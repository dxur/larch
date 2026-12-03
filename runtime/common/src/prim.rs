//! The closed primitive table, and the world it acts on.

use std::fs::{File, OpenOptions};
use std::io::{self, BufRead, BufReader, BufWriter, Read, Write};
use std::sync::{Arc, Mutex};

/// Every effect a program can ask for. Each one is a constructor of
/// `Lhc.Core.Prim` in the core library.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Prim {
    // Files and the standard streams (handles 0, 1, 2).
    OpenRead,
    OpenWrite,
    OpenAppend,
    Close,
    Write,
    PutChar,
    ReadLine,
    ReadAll,
    GetArgs,
}

/// Plain data crossing the boundary between program and runtime.
#[derive(Clone, Debug)]
pub enum Data {
    Unit,
    Str(String),
    StrList(Vec<String>),
    Handle(i64),
    Char(char),
    /// `Ok x` / `Err message`: expected failures are values.
    Ok(Box<Data>),
    Err(String),
}

/// The shape of a primitive's parameter, so the machine knows how to marshal it.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Kind {
    Str,
    /// `Handle n`: a constructor around an `Int`.
    Handle,
    Char,
}

impl Prim {
    /// Lang items: core-library constructor name ↦ primitive.
    pub const TABLE: &'static [(&'static str, Prim)] = &[
        ("Lhc.Core.OpenRead", Prim::OpenRead),
        ("Lhc.Core.OpenWrite", Prim::OpenWrite),
        ("Lhc.Core.OpenAppend", Prim::OpenAppend),
        ("Lhc.Core.Close", Prim::Close),
        ("Lhc.Core.Write", Prim::Write),
        ("Lhc.Core.PutChar", Prim::PutChar),
        ("Lhc.Core.ReadLine", Prim::ReadLine),
        ("Lhc.Core.ReadAll", Prim::ReadAll),
        ("Lhc.Core.GetArgs", Prim::GetArgs),
    ];

    pub fn from_lang_item(name: &str) -> Option<Prim> {
        Self::TABLE.iter().find(|(n, _)| *n == name).map(|&(_, p)| p)
    }

    pub fn params(self) -> &'static [Kind] {
        match self {
            Prim::OpenRead | Prim::OpenWrite | Prim::OpenAppend => &[Kind::Str],
            Prim::Close | Prim::ReadLine | Prim::ReadAll => &[Kind::Handle],
            Prim::Write => &[Kind::Handle, Kind::Str],
            Prim::PutChar => &[Kind::Handle, Kind::Char],
            Prim::GetArgs => &[],
        }
    }

    /// The symbol suffix of the native runtime's function for it.
    pub fn symbol(self) -> &'static str {
        match self {
            Prim::OpenRead => "open_read",
            Prim::OpenWrite => "open_write",
            Prim::OpenAppend => "open_append",
            Prim::Close => "close",
            Prim::Write => "write",
            Prim::PutChar => "put_char",
            Prim::ReadLine => "read_line",
            Prim::ReadAll => "read_all",
            Prim::GetArgs => "get_args",
        }
    }
}

enum Stream {
    Stdin,
    Stdout(BufWriter<io::Stdout>),
    Stderr,
    Reader(BufReader<File>),
    Writer(BufWriter<File>),
}

/// The real world, as seen by the runtime: the program's arguments and its
/// open handles.
pub struct World {
    args: Vec<String>,
    handles: Mutex<Vec<Option<Arc<Mutex<Stream>>>>>,
    /// A `PutChar` failure per handle, reported by the next `Write`.
    sticky: Mutex<Vec<(i64, String)>>,
}

pub const STDIN: i64 = 0;
pub const STDOUT: i64 = 1;
pub const STDERR: i64 = 2;

impl World {
    pub fn new(args: Vec<String>) -> World {
        let std = [Stream::Stdin, Stream::Stdout(BufWriter::new(io::stdout())), Stream::Stderr];
        World {
            args,
            handles: Mutex::new(std.into_iter().map(|s| Some(Arc::new(Mutex::new(s)))).collect()),
            sticky: Mutex::new(Vec::new()),
        }
    }

    fn handle(&self, h: i64) -> Option<Arc<Mutex<Stream>>> {
        let hs = self.handles.lock().unwrap();
        usize::try_from(h).ok().and_then(|i| hs.get(i).cloned().flatten())
    }

    fn add(&self, s: Stream) -> Data {
        let mut hs = self.handles.lock().unwrap();
        hs.push(Some(Arc::new(Mutex::new(s))));
        Data::Ok(Box::new(Data::Handle(hs.len() as i64 - 1)))
    }

    /// Flush standard output (before reading input, writing errors, exiting).
    pub fn flush(&self) {
        if let Some(h) = self.handle(STDOUT) {
            if let Stream::Stdout(w) = &mut *h.lock().unwrap() {
                let _ = w.flush();
            }
        }
    }

    /// Perform one primitive. I/O failures are
    /// `Data::Err` values; `Err` is a bug (arguments of the wrong shape).
    pub fn perform(&self, prim: Prim, args: Vec<Data>) -> Result<Data, String> {
        let mut args = args.into_iter();
        let bad = |what: &str| format!("internal error: bad argument to {prim:?} (expected {what})");
        let mut str_arg = || match args.next() {
            Some(Data::Str(s)) => Ok(s),
            _ => Err(bad("a string")),
        };
        let fail = |what: String, e: io::Error| Data::Err(format!("{what}: {e}"));
        let ok = |d: Data| Data::Ok(Box::new(d));
        Ok(match prim {
            Prim::OpenRead => {
                let p = str_arg()?;
                match File::open(&p) {
                    Ok(f) => self.add(Stream::Reader(BufReader::new(f))),
                    Err(e) => fail(p, e),
                }
            }
            Prim::OpenWrite | Prim::OpenAppend => {
                let p = str_arg()?;
                let mut o = OpenOptions::new();
                o.create(true);
                if prim == Prim::OpenAppend {
                    o.append(true);
                } else {
                    o.write(true).truncate(true);
                }
                match o.open(&p) {
                    Ok(f) => self.add(Stream::Writer(BufWriter::new(f))),
                    Err(e) => fail(p, e),
                }
            }
            Prim::Close => {
                let h = handle_arg(&mut args).ok_or_else(|| bad("a handle"))?;
                let s = {
                    let mut hs = self.handles.lock().unwrap();
                    usize::try_from(h).ok().and_then(|i| hs.get_mut(i)).and_then(Option::take)
                };
                match s {
                    None => Data::Err(format!("handle {h} is not open")),
                    Some(s) => match &mut *s.lock().unwrap() {
                        Stream::Writer(w) => w.flush().map_or_else(|e| fail("close".into(), e), |_| ok(Data::Unit)),
                        Stream::Stdout(w) => w.flush().map_or_else(|e| fail("close".into(), e), |_| ok(Data::Unit)),
                        _ => ok(Data::Unit),
                    },
                }
            }
            Prim::PutChar => {
                let h = handle_arg(&mut args).ok_or_else(|| bad("a handle"))?;
                let c = match args.next() {
                    Some(Data::Char(c)) => c,
                    _ => return Err(bad("a character")),
                };
                if let Err(e) = self.write_str(h, c.encode_utf8(&mut [0; 4])) {
                    let mut st = self.sticky.lock().unwrap();
                    if !st.iter().any(|(x, _)| *x == h) {
                        st.push((h, e));
                    }
                }
                Data::Unit
            }
            Prim::Write => {
                let h = handle_arg(&mut args).ok_or_else(|| bad("a handle"))?;
                let s = match args.next() {
                    Some(Data::Str(s)) => s,
                    _ => return Err(bad("a string")),
                };
                let earlier = {
                    let mut st = self.sticky.lock().unwrap();
                    st.iter().position(|(x, _)| *x == h).map(|i| st.remove(i).1)
                };
                if let Some(e) = earlier {
                    return Ok(Data::Err(e));
                }
                if h == STDERR {
                    self.flush();
                }
                match self.handle(h) {
                    None => Data::Err(format!("handle {h} is not open")),
                    Some(st) => {
                        let r = match &mut *st.lock().unwrap() {
                            Stream::Stdout(w) => w.write_all(s.as_bytes()),
                            Stream::Stderr => io::stderr().write_all(s.as_bytes()),
                            Stream::Writer(w) => w.write_all(s.as_bytes()),
                            _ => return Ok(Data::Err(format!("handle {h} is not open for writing"))),
                        };
                        r.map_or_else(|e| fail("write".into(), e), |_| ok(Data::Unit))
                    }
                }
            }
            Prim::ReadLine | Prim::ReadAll => {
                let h = handle_arg(&mut args).ok_or_else(|| bad("a handle"))?;
                if h == STDIN {
                    self.flush();
                }
                match self.handle(h) {
                    None => Data::Err(format!("handle {h} is not open")),
                    Some(st) => {
                        let mut guard = st.lock().unwrap();
                        let mut out = String::new();
                        let r = match (&mut *guard, prim) {
                            (Stream::Stdin, Prim::ReadLine) => io::stdin().lock().read_line(&mut out),
                            (Stream::Stdin, _) => io::stdin().lock().read_to_string(&mut out),
                            (Stream::Reader(r), Prim::ReadLine) => r.read_line(&mut out),
                            (Stream::Reader(r), _) => r.read_to_string(&mut out),
                            _ => return Ok(Data::Err(format!("handle {h} is not open for reading"))),
                        };
                        match r {
                            Err(e) => fail("read".into(), e),
                            Ok(0) if prim == Prim::ReadLine => Data::Err("end of file".into()),
                            Ok(_) => {
                                if prim == Prim::ReadLine && out.ends_with('\n') {
                                    out.pop();
                                    if out.ends_with('\r') {
                                        out.pop();
                                    }
                                }
                                ok(Data::Str(out))
                            }
                        }
                    }
                }
            }
            Prim::GetArgs => Data::StrList(self.args.clone()),
        })
    }
}

impl World {
    /// Write to a handle; the error message on failure.
    pub fn write_str(&self, h: i64, s: &str) -> Result<(), String> {
        if h == STDERR {
            self.flush();
        }
        let Some(st) = self.handle(h) else { return Err(format!("handle {h} is not open")) };
        let r = match &mut *st.lock().unwrap() {
            Stream::Stdout(w) => w.write_all(s.as_bytes()),
            Stream::Stderr => io::stderr().write_all(s.as_bytes()),
            Stream::Writer(w) => w.write_all(s.as_bytes()),
            _ => return Err(format!("handle {h} is not open for writing")),
        };
        r.map_err(|e| format!("write: {e}"))
    }
}

fn handle_arg(args: &mut impl Iterator<Item = Data>) -> Option<i64> {
    match args.next() {
        Some(Data::Handle(h)) => Some(h),
        _ => None,
    }
}

// The constructor table generated code provides has a slot per primitive.
const _: () = assert!(crate::layout::cons::LEN == crate::layout::cons::PRIMS + Prim::TABLE.len());
