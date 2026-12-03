//! lhc's native runtime, linked into every compiled program.
//!
//! Generated code owns evaluation (`lhc_eval`, `lhc_apply_1`) and the
//! program (`lhc_main`); this crate owns memory, the primitive table, panics,
//! threads and the dynamic step loop for program steps that were not unrolled.
//!
//! Every function here that takes an object takes ownership of it (see
//! `layout.rs`); objects it returns are owned by the caller.
//!
//! Threads share nothing. Each OS thread has its own heap (bump region, free
//! lists and CAFs are thread-local in generated code), so reference counts
//! stay plain integers. A program given to `spawn` and a value given to
//! `send` are deep-copied into memory only the receiver will ever reach;
//! static data is immutable and shared.

use std::cell::RefCell;
use std::collections::{HashMap, VecDeque};
use std::ffi::{CStr, c_char};
use std::sync::atomic::{AtomicI64, Ordering};
use std::sync::{Arc, Condvar, Mutex, OnceLock};

use lhc_rt_common::layout::{self, RC_ONE, SIZE_CLASSES, cons, fresh};
use lhc_rt_common::{Data, Kind, Prim, World};

type Obj = *mut u64;

unsafe extern "C" {
    /// Evaluate to weak head normal form, borrowing `p`: the result lives as
    /// long as `p` does.
    fn lhc_eval(p: Obj) -> Obj;
    /// Evaluate to weak head normal form, consuming `p`: the result is owned.
    fn lhc_evo(p: Obj) -> Obj;
    /// Apply a function to an argument (both consumed).
    fn lhc_apply_1(f: Obj, x: Obj) -> Obj;
    static lhc_cons: [i64; cons::LEN];
    /// Constructor id ↦ number of fields.
    static lhc_con_arity: [u32; 0];
    /// 1 when built with `LHC_CHECK_RC=1`.
    static lhc_check_rc: u8;
    /// This thread's heap state (thread-local in generated code).
    fn lhc_tls_hp() -> *mut Obj;
    fn lhc_tls_lim() -> *mut Obj;
    fn lhc_tls_free() -> *mut [Obj; SIZE_CLASSES];
}

static WORLD: OnceLock<World> = OnceLock::new();

fn world() -> &'static World {
    WORLD.get().expect("runtime not started")
}

// Memory ----------------------------------------------------------------------
//
// There is no collector. Generated code allocates inline (free list for the
// size, else bump) and drops references explicitly; `rt_free` runs when a
// count reaches zero and returns the object (and any children that die with
// it) to this thread's free lists.

const CHUNK_WORDS: usize = 8 << 20; // 64 MiB

/// Bump allocation; called by generated code when the region is full.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_alloc(words: u64) -> Obj {
    unsafe {
        let (hp, lim) = (lhc_tls_hp(), lhc_tls_lim());
        let n = words as usize;
        if (*hp).is_null() || (*hp).add(n) > *lim {
            let size = CHUNK_WORDS.max(n);
            let chunk: &'static mut [u64] = Vec::leak(vec![0u64; size]);
            *hp = chunk.as_mut_ptr();
            *lim = (*hp).add(size);
        }
        let p = *hp;
        *hp = (*hp).add(n);
        p
    }
}

unsafe fn alloc(words: usize) -> Obj {
    unsafe {
        if checking() {
            LIVE.fetch_add(1, Ordering::Relaxed);
            return rt_alloc(words as u64);
        }
        if words < SIZE_CLASSES {
            let free = &mut *lhc_tls_free();
            let head = free[words];
            if !head.is_null() {
                free[words] = *head as Obj;
                return head;
            }
        }
        rt_alloc(words as u64)
    }
}

/// Size in words, and the range of fields that are references.
unsafe fn shape(h: u64) -> (usize, usize, usize) {
    let pl = layout::payload(h) as usize;
    match layout::kind(h) {
        layout::CON => {
            let n = unsafe { *(&raw const lhc_con_arity as *const u32).add(pl) } as usize;
            (1 + n, 1, n)
        }
        layout::FUN => (2 + (pl >> 8), 2, pl >> 8),
        layout::PAP => (2 + pl, 1, 1 + pl),
        layout::THUNK => (2 + pl, 2, pl),
        layout::IND => (2 + pl, 1, 1),
        _ => (2, 0, 0),
    }
}

thread_local! {
    static FREE_STACK: RefCell<Vec<Obj>> = const { RefCell::new(Vec::new()) };
}

/// Free an object whose last reference is being dropped, and everything
/// that dies with it.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_free(p: Obj) {
    FREE_STACK.with(|s| unsafe {
        let stack = &mut *s.borrow_mut();
        let free = &mut *lhc_tls_free();
        stack.push(p);
        while let Some(q) = stack.pop() {
            rt_check(q);
            let (size, first, n) = shape(*q);
            for i in first..first + n {
                let c = *q.add(i) as Obj;
                let h = *c;
                if h >= 2 * RC_ONE {
                    *c = h - RC_ONE;
                } else if h >= RC_ONE {
                    stack.push(c);
                }
            }
            if checking() {
                *q = POISON;
                LIVE.fetch_sub(1, Ordering::Relaxed);
            } else if size < SIZE_CLASSES {
                *q = free[size] as u64;
                free[size] = q;
            }
        }
    })
}

unsafe fn dup(p: Obj) {
    unsafe {
        rt_check(p);
        if *p >= RC_ONE {
            *p += RC_ONE;
        }
    }
}

unsafe fn drop_ref(p: Obj) {
    unsafe {
        rt_check(p);
        let h = *p;
        if h >= 2 * RC_ONE {
            *p = h - RC_ONE;
        } else if h >= RC_ONE {
            rt_free(p);
        }
    }
}

// Checking mode (`LHC_CHECK_RC=1`): poison instead of reuse, count objects.

const POISON: u64 = 0xEE;
static LIVE: AtomicI64 = AtomicI64::new(0);

fn checking() -> bool {
    unsafe { lhc_check_rc != 0 }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_check(p: Obj) {
    if unsafe { *p } == POISON {
        die("internal error: use of a freed object (lhc memory management bug)");
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn rt_count(d: i64) {
    LIVE.fetch_add(d, Ordering::Relaxed);
}

// Handing values to another thread ----------------------------------------

/// A deep copy of a value that nothing else references: what crosses
/// between threads. Sharing (and cycles) inside the value are kept. Static
/// objects are immutable and shared, except CAF cells (thread-local state):
/// an evaluated one is replaced by its value, a pending one by a fresh thunk
/// with the same code.
///
/// With `evaluate`, the value is first evaluated completely (constructors
/// all the way down; functions are values and are not entered), so the work
/// happens in the sending thread.
unsafe fn deep_copy(root: Obj, evaluate: bool) -> Obj {
    unsafe {
        let mut memo: HashMap<usize, Obj> = HashMap::new();
        let mut work: Vec<(Obj, Obj, bool)> = Vec::new();
        let r = copy_node(root, evaluate, &mut memo, &mut work);
        while let Some((src, dst, ev)) = work.pop() {
            let (_, first, n) = shape(*src);
            // Only constructor fields are data to evaluate.
            let ev = ev && layout::kind(*src) == layout::CON;
            for i in first..first + n {
                let c = copy_node(*src.add(i) as Obj, ev, &mut memo, &mut work);
                *dst.add(i) = c as u64;
            }
        }
        r
    }
}

unsafe fn copy_node(p: Obj, evaluate: bool, memo: &mut HashMap<usize, Obj>, work: &mut Vec<(Obj, Obj, bool)>) -> Obj {
    unsafe {
        if let Some(&n) = memo.get(&(p as usize)) {
            dup(n);
            return n;
        }
        let h = *p;
        let k = layout::kind(h);
        let n = if evaluate && (k == layout::THUNK || k == layout::IND) {
            copy_node(lhc_eval(p), true, memo, work)
        } else if k == layout::IND {
            copy_node(*p.add(1) as Obj, evaluate, memo, work)
        } else if h < RC_ONE && k == layout::THUNK {
            let t = alloc(2);
            *t = fresh(layout::THUNK, 0);
            *t.add(1) = *p.add(1);
            t
        } else if h < RC_ONE {
            return p;
        } else {
            let (size, _, _) = shape(h);
            let t = alloc(size);
            std::ptr::copy_nonoverlapping(p, t, size);
            *t = (h & (RC_ONE - 1)) | RC_ONE;
            work.push((p, t, evaluate));
            t
        };
        memo.insert(p as usize, n);
        n
    }
}

// Objects ---------------------------------------------------------------------

fn con_id(which: usize) -> u64 {
    let id = unsafe { lhc_cons[which] };
    if id < 0 {
        die("internal error: constructor not present in this program");
    }
    id as u64
}

unsafe fn field(p: Obj, i: usize) -> Obj {
    unsafe { *p.add(i) as Obj }
}

/// A new constructor; takes ownership of the fields.
unsafe fn con(which: usize, fields: &[Obj]) -> Obj {
    unsafe {
        let o = alloc(1 + fields.len());
        *o = fresh(layout::CON, con_id(which));
        for (i, f) in fields.iter().enumerate() {
            *o.add(1 + i) = *f as u64;
        }
        o
    }
}

/// The constructor id of an evaluated object, if it is a constructor.
unsafe fn con_of(p: Obj) -> Option<u64> {
    let h = unsafe { *p };
    (layout::kind(h) == layout::CON).then_some(layout::payload(h))
}

unsafe fn int_value(i: i64) -> Obj {
    unsafe {
        let o = alloc(2);
        *o = fresh(layout::INT, 0);
        *o.add(1) = i as u64;
        o
    }
}

unsafe fn char_value(c: char) -> Obj {
    unsafe {
        let ch = alloc(2);
        *ch = fresh(layout::CHAR, 0);
        *ch.add(1) = c as u64;
        con(cons::CHAR_BOX, &[ch])
    }
}

/// Build a list from values, ending in `tail` (or `[]`).
unsafe fn list(items: impl DoubleEndedIterator<Item = Obj>, tail: Obj) -> Obj {
    unsafe {
        let mut acc = if tail.is_null() { con(cons::NIL, &[]) } else { tail };
        for x in items.rev() {
            acc = con(cons::CONS, &[x, acc]);
        }
        acc
    }
}

unsafe fn string(s: &str) -> Obj {
    unsafe {
        let chars: Vec<Obj> = s.chars().map(|c| char_value(c)).collect();
        list(chars.into_iter(), std::ptr::null_mut())
    }
}

/// Force a `[Char]` completely, consuming it: cells are freed as they are
/// read, so a long lazy string never exists all at once.
unsafe fn read_string(mut p: Obj) -> String {
    unsafe {
        let mut out = String::new();
        loop {
            let cell = lhc_evo(p);
            match con_of(cell) {
                Some(c) if c == con_id(cons::NIL) => {
                    drop_ref(cell);
                    return out;
                }
                Some(c) if c == con_id(cons::CONS) => {
                    let boxed = lhc_eval(field(cell, 1));
                    let ch = lhc_eval(field(boxed, 1));
                    out.push(char::from_u32(*ch.add(1) as u32).unwrap_or('\u{fffd}'));
                    p = field(cell, 2);
                    dup(p);
                    drop_ref(cell);
                }
                _ => die("expected a String"),
            }
        }
    }
}

/// `Handle n` / `Chan n` (consumed): the `n`.
unsafe fn boxed_int(p: Obj) -> i64 {
    unsafe {
        let v = lhc_evo(p);
        let n = *lhc_eval(field(v, 1)).add(1) as i64;
        drop_ref(v);
        n
    }
}

unsafe fn from_data(d: Data) -> Obj {
    unsafe {
        match d {
            Data::Unit => con(cons::UNIT, &[]),
            Data::Str(s) => string(&s),
            Data::StrList(xs) => {
                let items: Vec<Obj> = xs.iter().map(|s| string(s)).collect();
                list(items.into_iter(), std::ptr::null_mut())
            }
            Data::Handle(h) => con(cons::HANDLE, &[int_value(h)]),
            Data::Chan(c) => con(cons::CHAN, &[int_value(c)]),
            Data::Ok(d) => con(cons::OK, &[from_data(*d)]),
            Data::Err(e) => con(cons::ERR, &[string(&e)]),
        }
    }
}

// Panics ----------------------------------------------------------------------

/// A bug: stop the whole program (every thread).
fn die(msg: &str) -> ! {
    if let Some(w) = WORLD.get() {
        w.flush();
    }
    eprintln!("panic: {msg}");
    std::process::exit(101)
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_panic_cstr(msg: *const c_char) -> Obj {
    die(&unsafe { CStr::from_ptr(msg) }.to_string_lossy())
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_panic_list(msg: Obj) -> Obj {
    die(&unsafe { read_string(msg) })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_panic_bytes(b: Obj) -> Obj {
    die(&String::from_utf8_lossy(unsafe { bytes(b) }))
}

#[unsafe(no_mangle)]
pub extern "C" fn rt_panic_nomatch() -> Obj {
    die("no case alternative matched")
}

// Builtins --------------------------------------------------------------------

unsafe fn bytes<'a>(b: Obj) -> &'a [u8] {
    unsafe {
        let b = lhc_eval(b);
        let len = layout::payload(*b) as usize;
        std::slice::from_raw_parts(field(b, 1) as *const u8, len)
    }
}

/// `unpackCString#` (`utf8 == 0`: one char per byte) and friends; `tail` is
/// the rest of the list for `unpackAppendCString#` (null for `[]`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_unpack(b: Obj, tail: Obj, utf8: i64) -> Obj {
    unsafe {
        let bs = bytes(b);
        let chars: Vec<Obj> = if utf8 != 0 {
            String::from_utf8_lossy(bs).chars().map(|c| char_value(c)).collect()
        } else {
            bs.iter().map(|&x| char_value(x as char)).collect()
        };
        drop_ref(b);
        list(chars.into_iter(), tail)
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_show_int(i: i64) -> Obj {
    unsafe { string(&i.to_string()) }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_chr(i: i64) -> Obj {
    match u32::try_from(i).ok().and_then(char::from_u32) {
        Some(c) => unsafe { char_value(c) },
        None => die(&format!("chr: {i} is not a character")),
    }
}

// Threads and channels --------------------------------------------------------

/// A value in transit between threads: reachable from nowhere else.
struct Msg(Obj);
unsafe impl Send for Msg {}

struct Chan {
    state: Mutex<ChanState>,
    ready: Condvar,
}

struct ChanState {
    queue: VecDeque<Msg>,
    /// Receivers waiting on this channel.
    waiters: usize,
}

static CHANS: Mutex<Vec<Arc<Chan>>> = Mutex::new(Vec::new());

/// Threads alive, and how many of them wait on a channel. When they all
/// wait and no waiter has a message about to wake it, nothing ever will.
static SCHED: Mutex<(usize, usize)> = Mutex::new((1, 0));

/// No channel has a waiting receiver with a message ready for it (`own` is
/// the caller's channel, already locked and known empty). A channel busy in
/// another thread counts as activity.
fn quiet(own: Option<&Arc<Chan>>) -> bool {
    let cs = CHANS.lock().unwrap();
    cs.iter().filter(|c| own.is_none_or(|o| !Arc::ptr_eq(c, o))).all(|c| match c.state.try_lock() {
        Ok(st) => st.queue.is_empty() || st.waiters == 0,
        Err(_) => false,
    })
}

fn chan(id: i64) -> Arc<Chan> {
    let cs = CHANS.lock().unwrap();
    usize::try_from(id).ok().and_then(|i| cs.get(i).cloned()).unwrap_or_else(|| die(&format!("unknown channel {id}")))
}

fn deadlock() -> ! {
    die("deadlock: every thread is waiting on a channel")
}

unsafe fn spawn(prog: Obj) -> Obj {
    unsafe {
        let m = Msg(deep_copy(prog, false));
        drop_ref(prog);
        SCHED.lock().unwrap().0 += 1;
        let t = std::thread::Builder::new().stack_size(256 << 20).spawn(move || {
            let m = m;
            rt_run_dynamic(m.0);
            let mut s = SCHED.lock().unwrap();
            s.0 -= 1;
            if s.0 > 0 && s.1 == s.0 && quiet(None) {
                deadlock();
            }
        });
        if t.is_err() {
            die("could not start a thread");
        }
        con(cons::UNIT, &[])
    }
}

unsafe fn new_chan() -> Obj {
    let id = {
        let mut cs = CHANS.lock().unwrap();
        cs.push(Arc::new(Chan { state: Mutex::new(ChanState { queue: VecDeque::new(), waiters: 0 }), ready: Condvar::new() }));
        cs.len() as i64 - 1
    };
    unsafe { from_data(Data::Chan(id)) }
}

unsafe fn send(c: Obj, v: Obj) -> Obj {
    unsafe {
        let ch = chan(boxed_int(c));
        let m = Msg(deep_copy(v, true));
        drop_ref(v);
        ch.state.lock().unwrap().queue.push_back(m);
        ch.ready.notify_one();
        con(cons::UNIT, &[])
    }
}

unsafe fn recv(c: Obj) -> Obj {
    unsafe {
        let ch = chan(boxed_int(c));
        let mut st = ch.state.lock().unwrap();
        loop {
            if let Some(m) = st.queue.pop_front() {
                return m.0;
            }
            st.waiters += 1;
            {
                let mut s = SCHED.lock().unwrap();
                s.1 += 1;
                if s.1 == s.0 && quiet(Some(&ch)) {
                    deadlock();
                }
            }
            st = ch.ready.wait(st).unwrap();
            st.waiters -= 1;
            SCHED.lock().unwrap().1 -= 1;
        }
    }
}

// Primitives ------------------------------------------------------------------

/// Perform a primitive on its argument objects (consumed).
unsafe fn perform(prim: Prim, args: &[Obj]) -> Obj {
    unsafe {
        match prim {
            Prim::Spawn => return spawn(args[0]),
            Prim::NewChan => return new_chan(),
            Prim::Send => return send(args[0], args[1]),
            Prim::Recv => return recv(args[0]),
            _ => {}
        }
        let data: Vec<Data> = prim
            .params()
            .iter()
            .zip(args)
            .map(|(k, &a)| match k {
                Kind::Str => Data::Str(read_string(a)),
                Kind::Handle => Data::Handle(boxed_int(a)),
                Kind::Chan => Data::Chan(boxed_int(a)),
                Kind::Value => die("internal error: value argument to an I/O primitive"),
            })
            .collect();
        match world().perform(prim, data) {
            Ok(d) => from_data(d),
            Err(e) => die(&e),
        }
    }
}

macro_rules! prims {
    ($($name:ident = $prim:ident ($($a:ident),*);)*) => {
        $(
            #[unsafe(no_mangle)]
            pub unsafe extern "C" fn $name($($a: Obj),*) -> Obj {
                unsafe { perform(Prim::$prim, &[$($a),*]) }
            }
        )*
    };
}

prims! {
    rt_prim_open_read = OpenRead(p);
    rt_prim_open_write = OpenWrite(p);
    rt_prim_open_append = OpenAppend(p);
    rt_prim_close = Close(h);
    rt_prim_write = Write(h, s);
    rt_prim_read_line = ReadLine(h);
    rt_prim_read_all = ReadAll(h);
    rt_prim_get_args = GetArgs();
    rt_prim_spawn = Spawn(p);
    rt_prim_new_chan = NewChan();
    rt_prim_send = Send(c, v);
    rt_prim_recv = Recv(c);
}

/// Perform a primitive only known at run time (an evaluated `Prim` value).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_perform_dyn(p: Obj) -> Obj {
    unsafe {
        let p = lhc_evo(p);
        let Some(c) = con_of(p) else { die("expected a primitive") };
        let Some(i) = (0..Prim::TABLE.len()).find(|&i| lhc_cons[cons::PRIMS + i] == c as i64) else {
            die("expected a primitive")
        };
        let prim = Prim::TABLE[i].1;
        let args: Vec<Obj> = (0..prim.params().len())
            .map(|j| {
                let x = field(p, 1 + j);
                dup(x);
                x
            })
            .collect();
        drop_ref(p);
        perform(prim, &args)
    }
}

/// The dynamic step loop, for program steps the compiler did not unroll (and
/// for spawned threads).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_run_dynamic(mut prog: Obj) {
    unsafe {
        loop {
            let v = lhc_evo(prog);
            match con_of(v) {
                Some(c) if c == con_id(cons::DONE) => {
                    drop_ref(v);
                    return;
                }
                Some(c) if c == con_id(cons::DO) => {
                    let (p, k) = (field(v, 1), field(v, 2));
                    dup(p);
                    dup(k);
                    drop_ref(v);
                    let r = rt_perform_dyn(p);
                    prog = lhc_apply_1(k, r);
                }
                _ => die("a thread's program did not evaluate to a Program step"),
            }
        }
    }
}

// Entry -----------------------------------------------------------------------

/// Called by the generated `main`: runs `lhc_main` on a large stack. The
/// program ends when the main thread does.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_start(argc: i32, argv: *const *const c_char, main: extern "C" fn()) -> i32 {
    let args: Vec<String> =
        (1..argc as usize).map(|i| unsafe { CStr::from_ptr(*argv.add(i)) }.to_string_lossy().into_owned()).collect();
    let _ = WORLD.set(World::new(args));
    let t = std::thread::Builder::new().stack_size(1 << 30).spawn(move || {
        main();
        world().flush();
        if checking() {
            eprintln!("lhc: {} objects live at exit", LIVE.load(Ordering::Relaxed));
        }
    });
    match t.map(|h| h.join()) {
        Ok(Ok(())) => 0,
        _ => 101,
    }
}
