//! The closed primitive table.

use std::fs;
use std::io::{self, BufRead, BufWriter, Stdout, Write};

/// Every effect a program can ask for. Each one is a constructor of
/// `Lhc.Core.Prim` in the core library.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Prim {
    PutStr,
    PutErr,
    GetLine,
    ReadFile,
    WriteFile,
    GetArgs,
}

/// Plain data crossing the boundary between program and runtime.
#[derive(Clone, Debug)]
pub enum Data {
    Unit,
    Str(String),
    StrList(Vec<String>),
}

/// The shape of a primitive's parameter, so the machine knows how to marshal it.
#[derive(Clone, Copy, Debug)]
pub enum Kind {
    Str,
}

impl Prim {
    /// Lang items: core-library constructor name ↦ primitive.
    pub const TABLE: &'static [(&'static str, Prim)] = &[
        ("Lhc.Core.PutStr", Prim::PutStr),
        ("Lhc.Core.PutErr", Prim::PutErr),
        ("Lhc.Core.GetLine", Prim::GetLine),
        ("Lhc.Core.ReadFile", Prim::ReadFile),
        ("Lhc.Core.WriteFile", Prim::WriteFile),
        ("Lhc.Core.GetArgs", Prim::GetArgs),
    ];

    pub fn from_lang_item(name: &str) -> Option<Prim> {
        Self::TABLE.iter().find(|(n, _)| *n == name).map(|&(_, p)| p)
    }

    pub fn params(self) -> &'static [Kind] {
        match self {
            Prim::PutStr | Prim::PutErr | Prim::ReadFile => &[Kind::Str],
            Prim::WriteFile => &[Kind::Str, Kind::Str],
            Prim::GetLine | Prim::GetArgs => &[],
        }
    }
}

/// The real world, as seen by the runtime.
pub struct World {
    args: Vec<String>,
    out: BufWriter<Stdout>,
}

impl World {
    pub fn new(args: Vec<String>) -> World {
        World { args, out: BufWriter::new(io::stdout()) }
    }

    pub fn flush(&mut self) {
        let _ = self.out.flush();
    }

    /// Perform one primitive. `Err` is a runtime failure (for M0 these are
    /// panics; M1 returns expected failures as values).
    pub fn perform(&mut self, prim: Prim, args: Vec<Data>) -> Result<Data, String> {
        let mut args = args.into_iter();
        let mut str_arg = || match args.next() {
            Some(Data::Str(s)) => Ok(s),
            other => Err(format!("bad argument to {prim:?}: {other:?}")),
        };
        let io_err = |e: io::Error| format!("{prim:?}: {e}");
        match prim {
            Prim::PutStr => {
                let s = str_arg()?;
                self.out.write_all(s.as_bytes()).map_err(io_err)?;
                Ok(Data::Unit)
            }
            Prim::PutErr => {
                let s = str_arg()?;
                self.flush();
                io::stderr().write_all(s.as_bytes()).map_err(io_err)?;
                Ok(Data::Unit)
            }
            Prim::GetLine => {
                self.flush();
                let mut line = String::new();
                io::stdin().lock().read_line(&mut line).map_err(io_err)?;
                if line.ends_with('\n') {
                    line.pop();
                    if line.ends_with('\r') {
                        line.pop();
                    }
                }
                Ok(Data::Str(line))
            }
            Prim::ReadFile => {
                let p = str_arg()?;
                fs::read_to_string(&p).map(Data::Str).map_err(|e| format!("readFile {p}: {e}"))
            }
            Prim::WriteFile => {
                let p = str_arg()?;
                let s = str_arg()?;
                fs::write(&p, s).map(|_| Data::Unit).map_err(|e| format!("writeFile {p}: {e}"))
            }
            Prim::GetArgs => Ok(Data::StrList(self.args.clone())),
        }
    }
}
