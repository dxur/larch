//! lhc's native runtime, linked into every compiled program.
//!
//! Generated code owns evaluation (`lhc_eval`, `lhc_apply_1`) and the
//! program (`lhc_main`); this crate owns memory, the primitive table, panics
//! and the dynamic step loop for program steps that were not unrolled.
//!
//! Every function here that takes an object takes ownership of it (see
//! `layout.rs`); objects it returns are owned by the caller.

use std::cell::RefCell;
use std::ffi::{CStr, c_char};

use lhc_rt_common::layout::{self, RC_ONE, SIZE_CLASSES, cons, fresh};
use lhc_rt_common::{Data, Prim, World};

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
    /// 1 when built with `LHC_CHECK_RC=1`.
    static lhc_check_rc: u8;
    /// Constructor id ↦ number of fields.
    static lhc_con_arity: [u32; 0];
}

thread_local! {
    static WORLD: RefCell<Option<World>> = const { RefCell::new(None) };
}

// Memory ----------------------------------------------------------------------
//
// There is no collector. Generated code allocates inline (free list for the
// size, else bump) and drops references explicitly; `rt_free` runs when a
// count reaches zero and returns the object (and any children that die with
// it) to the free lists.

unsafe extern "C" {
    /// The bump region and the free lists, shared with generated code.
    static mut lhc_hp: *mut u64;
    static mut lhc_lim: *mut u64;
    static mut lhc_free: [*mut u64; SIZE_CLASSES];
}

const CHUNK_WORDS: usize = 8 << 20; // 64 MiB

/// Bump allocation; called by generated code when the region is full.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_alloc(words: u64) -> Obj {
    unsafe {
        let n = words as usize;
        if lhc_hp.is_null() || lhc_hp.add(n) > lhc_lim {
            let size = CHUNK_WORDS.max(n);
            let chunk: &'static mut [u64] = Vec::leak(vec![0u64; size]);
            lhc_hp = chunk.as_mut_ptr();
            lhc_lim = lhc_hp.add(size);
        }
        let p = lhc_hp;
        lhc_hp = lhc_hp.add(n);
        p
    }
}

// Checking mode (`LHC_CHECK_RC=1`): poison instead of reuse, count objects.

const POISON: u64 = 0xEE;
static mut LIVE: i64 = 0;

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
pub unsafe extern "C" fn rt_count(d: i64) {
    unsafe { LIVE += d };
}

unsafe fn alloc(words: usize) -> Obj {
    unsafe {
        if checking() {
            LIVE += 1;
            return rt_alloc(words as u64);
        }
        if words < SIZE_CLASSES {
            let head = lhc_free[words];
            if !head.is_null() {
                lhc_free[words] = *head as Obj;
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

static mut FREE_STACK: Vec<Obj> = Vec::new();

/// Free an object whose last reference is being dropped, and everything
/// that dies with it.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_free(p: Obj) {
    unsafe {
        let stack = &mut *(&raw mut FREE_STACK);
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
                LIVE -= 1;
            } else if size < SIZE_CLASSES {
                *q = lhc_free[size] as u64;
                lhc_free[size] = q;
            }
        }
    }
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

fn unit() -> Obj {
    unsafe { con(cons::UNIT, &[]) }
}

unsafe fn from_data(d: Data) -> Obj {
    unsafe {
        match d {
            Data::Unit => unit(),
            Data::Str(s) => string(&s),
            Data::StrList(xs) => {
                let items: Vec<Obj> = xs.iter().map(|s| string(s)).collect();
                list(items.into_iter(), std::ptr::null_mut())
            }
        }
    }
}

// Panics ----------------------------------------------------------------------

fn die(msg: &str) -> ! {
    WORLD.with(|w| {
        if let Some(w) = w.borrow_mut().as_mut() {
            w.flush();
        }
    });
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

// Primitives ------------------------------------------------------------------

fn perform(prim: Prim, args: Vec<Data>) -> Obj {
    let r = WORLD.with(|w| w.borrow_mut().as_mut().expect("runtime not started").perform(prim, args));
    match r {
        Ok(d) => unsafe { from_data(d) },
        Err(e) => die(&e),
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_prim_put_str(s: Obj) -> Obj {
    perform(Prim::PutStr, vec![Data::Str(unsafe { read_string(s) })])
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_prim_put_err(s: Obj) -> Obj {
    perform(Prim::PutErr, vec![Data::Str(unsafe { read_string(s) })])
}

#[unsafe(no_mangle)]
pub extern "C" fn rt_prim_get_line() -> Obj {
    perform(Prim::GetLine, Vec::new())
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_prim_read_file(p: Obj) -> Obj {
    perform(Prim::ReadFile, vec![Data::Str(unsafe { read_string(p) })])
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_prim_write_file(p: Obj, s: Obj) -> Obj {
    let args = unsafe { vec![Data::Str(read_string(p)), Data::Str(read_string(s))] };
    perform(Prim::WriteFile, args)
}

#[unsafe(no_mangle)]
pub extern "C" fn rt_prim_get_args() -> Obj {
    perform(Prim::GetArgs, Vec::new())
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
        let args = prim
            .params()
            .iter()
            .enumerate()
            .map(|(j, k)| match k {
                lhc_rt_common::Kind::Str => {
                    let x = field(p, 1 + j);
                    dup(x);
                    Data::Str(read_string(x))
                }
            })
            .collect();
        drop_ref(p);
        perform(prim, args)
    }
}

/// The dynamic step loop, for program steps the compiler did not unroll.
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
                _ => die("main did not evaluate to a Program step"),
            }
        }
    }
}

// Entry -----------------------------------------------------------------------

/// Called by the generated `main`: runs `lhc_main` on a large stack.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_start(argc: i32, argv: *const *const c_char, main: extern "C" fn()) -> i32 {
    let args: Vec<String> =
        (1..argc as usize).map(|i| unsafe { CStr::from_ptr(*argv.add(i)) }.to_string_lossy().into_owned()).collect();
    let t = std::thread::Builder::new().stack_size(1 << 30).spawn(move || {
        WORLD.with(|w| *w.borrow_mut() = Some(World::new(args)));
        main();
        WORLD.with(|w| {
            if let Some(w) = w.borrow_mut().as_mut() {
                w.flush();
            }
        });
        if checking() {
            eprintln!("lhc: {} objects live at exit", unsafe { LIVE });
        }
    });
    match t.map(|h| h.join()) {
        Ok(Ok(())) => 0,
        _ => 101,
    }
}
