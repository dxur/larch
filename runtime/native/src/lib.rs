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
use std::sync::OnceLock;
use std::sync::atomic::{AtomicI64, Ordering};

use lhc_rt_common::layout::{self, RC_ONE, SIZE_CLASSES, cons, fresh};
use lhc_rt_common::{Data, Kind, Prim, World};

type Obj = *mut u64;

/// Ints and Chars are immediates: `(v << 1) | 1` in the pointer itself.
fn is_imm(p: Obj) -> bool {
    p as usize & 1 != 0
}

fn imm(v: i64) -> Obj {
    ((v << 1) | 1) as usize as Obj
}

fn imm_value(p: Obj) -> i64 {
    (p as usize as i64) >> 1
}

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
    /// 1 when built with `LHC_STATS=1`, and the counters.
    static lhc_stats_on: u8;
    static mut lhc_stats: [i64; layout::stats::LEN];
    /// The heap: bump region and free lists (globals in generated code).
    static mut lhc_hp: Obj;
    static mut lhc_lim: Obj;
    static mut lhc_free: [Obj; SIZE_CLASSES];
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
// it) to the free lists.

const CHUNK_WORDS: usize = 8 << 20; // 64 MiB

/// Bump allocation; called by generated code when the region is full.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_alloc(words: u64) -> Obj {
    unsafe {
        let (hp, lim) = (&raw mut lhc_hp, &raw mut lhc_lim);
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
        if lhc_stats_on != 0 {
            use layout::stats::*;
            let s = &mut *(&raw mut lhc_stats);
            s[ALLOCS] += 1;
            s[ALLOC_WORDS] += words as i64;
            s[PEAK_WORDS] = s[PEAK_WORDS].max(s[ALLOC_WORDS] - s[FREED_WORDS]);
        }
        if checking() {
            LIVE.fetch_add(1, Ordering::Relaxed);
            return rt_alloc(words as u64);
        }
        if words < SIZE_CLASSES {
            let free = &mut *(&raw mut lhc_free);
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
        layout::ARRAY => (4, 0, 0),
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
        let free = &mut *(&raw mut lhc_free);
        stack.push(p);
        while let Some(q) = stack.pop() {
            rt_check(q);
            let (size, first, n) = shape(*q);
            // A buffer's values live in its data block.
            let (base, first, n) = if layout::kind(*q) == layout::ARRAY {
                (*q.add(3) as *mut u64, 0, *q.add(1) as usize)
            } else {
                (q, first, n)
            };
            for i in first..first + n {
                let c = *base.add(i) as Obj;
                if is_imm(c) {
                    continue;
                }
                let h = *c;
                if h >= 2 * RC_ONE {
                    *c = h - RC_ONE;
                } else if h >= RC_ONE {
                    stack.push(c);
                }
            }
            if layout::kind(*q) == layout::ARRAY {
                arr_release(q);
            }
            stat(layout::stats::FREES, 1);
            stat(layout::stats::FREED_WORDS, size as i64);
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
        if is_imm(p) {
            return;
        }
        rt_check(p);
        if *p >= RC_ONE {
            *p += RC_ONE;
        }
    }
}

unsafe fn drop_ref(p: Obj) {
    unsafe {
        if is_imm(p) {
            return;
        }
        rt_check(p);
        let h = *p;
        if h >= 2 * RC_ONE {
            *p = h - RC_ONE;
        } else if h >= RC_ONE {
            rt_free(p);
        }
    }
}

// Statistics (`LHC_STATS=1`) ------------------------------------------------

fn stat(slot: usize, by: i64) {
    unsafe {
        if lhc_stats_on != 0 {
            (*(&raw mut lhc_stats))[slot] += by;
        }
    }
}

fn print_stats() {
    use layout::stats::*;
    let s = unsafe { *(&raw const lhc_stats) };
    let mb = |w: i64| w as f64 * 8.0 / 1e6;
    eprintln!("lhc stats:");
    eprintln!("  allocs        {:>14}  ({:.1} MB)", s[ALLOCS], mb(s[ALLOC_WORDS]));
    eprintln!("  frees         {:>14}  ({:.1} MB)", s[FREES], mb(s[FREED_WORDS]));
    eprintln!("  peak heap     {:>14.1} MB", mb(s[PEAK_WORDS]));
    eprintln!("  dup           {:>14}", s[DUPS]);
    eprintln!("  drop          {:>14}", s[DROPS]);
    eprintln!("  thunks forced {:>14}", s[FORCED]);
    eprintln!("  unknown calls {:>14}", s[UNKNOWN_CALLS]);
    eprintln!("  dynamic steps {:>14}", s[DYNAMIC_STEPS]);
}

// Checking mode (`LHC_CHECK_RC=1`): poison instead of reuse, count objects.

const POISON: u64 = 0xEE;
static LIVE: AtomicI64 = AtomicI64::new(0);

fn checking() -> bool {
    unsafe { lhc_check_rc != 0 }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_check(p: Obj) {
    if !is_imm(p) && unsafe { *p } == POISON {
        die("internal error: use of a freed object (lhc memory management bug)");
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn rt_count(d: i64) {
    LIVE.fetch_add(d, Ordering::Relaxed);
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

/// Static nullary constructors (header only, no count), one per entry of
/// `lhc_cons`, filled in at start.
static mut NULLARY: [u64; cons::LEN] = [0; cons::LEN];

/// A new constructor; takes ownership of the fields. Nullary ones are static.
unsafe fn con(which: usize, fields: &[Obj]) -> Obj {
    unsafe {
        if fields.is_empty() {
            let slot = (&raw mut NULLARY).cast::<u64>().add(which);
            if *slot == 0 {
                *slot = layout::header(layout::CON, con_id(which));
            }
            return slot;
        }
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
    if is_imm(p) {
        return None;
    }
    let h = unsafe { *p };
    (layout::kind(h) == layout::CON).then_some(layout::payload(h))
}

unsafe fn int_value(i: i64) -> Obj {
    unsafe {
        if (i << 1) >> 1 == i {
            return imm(i);
        }
        let o = alloc(2);
        *o = fresh(layout::INT, 0);
        *o.add(1) = i as u64;
        o
    }
}

/// A `Char` (`C# c`) is the immediate `c`.
unsafe fn char_value(c: char) -> Obj {
    imm(c as i64)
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
                    let ch = lhc_eval(field(cell, 1));
                    out.push(char::from_u32(int_of(ch) as u32).unwrap_or('\u{fffd}'));
                    p = field(cell, 2);
                    dup(p);
                    drop_ref(cell);
                }
                _ => die("expected a String"),
            }
        }
    }
}

/// The value of an evaluated `Int` or `Char` (borrowed).
unsafe fn int_of(p: Obj) -> i64 {
    if is_imm(p) { imm_value(p) } else { unsafe { *p.add(1) as i64 } }
}

/// `Handle n` (consumed): the `n`.
unsafe fn boxed_int(p: Obj) -> i64 {
    unsafe {
        let v = lhc_evo(p);
        let n = int_of(lhc_eval(field(v, 1)));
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
            Data::Char(c) => char_value(c),
            Data::Ok(d) => con(cons::OK, &[from_data(*d)]),
            Data::Err(e) => con(cons::ERR, &[string(&e)]),
        }
    }
}

// Panics ----------------------------------------------------------------------

/// A bug: stop the program.
fn die(msg: &str) -> ! {
    if let Some(w) = WORLD.get() {
        flush_out();
        w.flush();
    }
    eprintln!("panic: {msg}");
    if unsafe { lhc_stats_on } != 0 {
        print_stats();
    }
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

// Standard output, a character at a time -------------------------------------
//
// `PutChar` to stdout appends to this buffer; it is handed to the world
// before any other primitive runs, when it fills, and at exit.

static mut OUT: Vec<u8> = Vec::new();

fn flush_out() {
    unsafe {
        let out = &mut *(&raw mut OUT);
        if !out.is_empty() {
            let _ = world().write_str(lhc_rt_common::STDOUT, std::str::from_utf8_unchecked(out));
            out.clear();
        }
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_prim_put_char(h: Obj, c: Obj) -> Obj {
    unsafe {
        let hn = boxed_int(h);
        let cv = lhc_evo(c);
        let ch = char::from_u32(int_of(cv) as u32).unwrap_or('\u{fffd}');
        drop_ref(cv);
        if hn == lhc_rt_common::STDOUT {
            let out = &mut *(&raw mut OUT);
            let mut b = [0; 4];
            out.extend_from_slice(ch.encode_utf8(&mut b).as_bytes());
            if out.len() >= 1 << 16 {
                flush_out();
            }
            return con(cons::UNIT, &[]);
        }
        flush_out();
        match world().perform(Prim::PutChar, vec![Data::Handle(hn), Data::Char(ch)]) {
            Ok(d) => from_data(d),
            Err(e) => die(&e),
        }
    }
}

/// `PutChar` with the handle known at compile time and the character raw:
/// no objects involved.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_put_char_raw(hn: i64, c: i64) {
    unsafe {
        if hn == lhc_rt_common::STDOUT {
            let out = &mut *(&raw mut OUT);
            if c < 0x80 {
                out.push(c as u8);
            } else {
                let ch = char::from_u32(c as u32).unwrap_or('\u{fffd}');
                let mut b = [0; 4];
                out.extend_from_slice(ch.encode_utf8(&mut b).as_bytes());
            }
            if out.len() >= 1 << 16 {
                flush_out();
            }
            return;
        }
        flush_out();
        let ch = char::from_u32(c as u32).unwrap_or('\u{fffd}');
        if let Err(e) = world().perform(Prim::PutChar, vec![Data::Handle(hn), Data::Char(ch)]) {
            die(&e);
        }
    }
}

// Buffers ---------------------------------------------------------------------
//
// A list the compiler proved is built by accumulation (`go (x : acc)`) and
// then only walked: `[hdr, len, cap, data]`, the values contiguous in a
// malloc'd block. Pushing onto the only reference writes in place.

#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_arr_new(hint: i64) -> Obj {
    unsafe {
        let cap = (hint.max(0) as usize).max(8);
        let data = Vec::<u64>::with_capacity(cap).leak().as_mut_ptr();
        let o = alloc(4);
        *o = fresh(layout::ARRAY, 0);
        *o.add(1) = 0;
        *o.add(2) = cap as u64;
        *o.add(3) = data as u64;
        o
    }
}

/// Push `x` (consumed) onto `a` (consumed); the result is the buffer.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_arr_push(a: Obj, x: Obj) -> Obj {
    unsafe {
        let a = if *a >= 2 * RC_ONE || *a < RC_ONE { arr_copy(a) } else { a };
        let (len, cap) = (*a.add(1) as usize, *a.add(2) as usize);
        let mut data = *a.add(3) as *mut u64;
        if len == cap {
            let mut v = Vec::from_raw_parts(data, len, cap);
            v.reserve(cap);
            *a.add(2) = v.capacity() as u64;
            data = v.leak().as_mut_ptr();
            *a.add(3) = data as u64;
        }
        *data.add(len) = x as u64;
        *a.add(1) = (len + 1) as u64;
        a
    }
}

/// A private copy of a shared buffer (its reference is given up).
unsafe fn arr_copy(a: Obj) -> Obj {
    unsafe {
        let len = *a.add(1) as usize;
        let b = rt_arr_new(len as i64 * 2);
        let (src, dst) = (*a.add(3) as *const u64, *b.add(3) as *mut u64);
        for i in 0..len {
            let x = *src.add(i) as Obj;
            dup(x);
            *dst.add(i) = x as u64;
        }
        *b.add(1) = len as u64;
        drop_ref(a);
        b
    }
}

/// Free a dead buffer's data block (its values were already dropped).
unsafe fn arr_release(a: Obj) {
    unsafe {
        let (cap, data) = (*a.add(2) as usize, *a.add(3) as *mut u64);
        drop(Vec::from_raw_parts(data, 0, cap));
    }
}

/// Perform a primitive on its argument objects (consumed).
unsafe fn perform(prim: Prim, args: &[Obj]) -> Obj {
    unsafe {
        flush_out();
        let data: Vec<Data> = prim
            .params()
            .iter()
            .zip(args)
            .map(|(k, &a)| match k {
                Kind::Str => Data::Str(read_string(a)),
                Kind::Handle => Data::Handle(boxed_int(a)),
                Kind::Char => Data::Char(char::from_u32(int_of(lhc_evo(a)) as u32).unwrap_or('\u{fffd}')),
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

/// The dynamic step loop, for program steps the compiler did not unroll.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_run_dynamic(mut prog: Obj) {
    unsafe {
        loop {
            stat(layout::stats::DYNAMIC_STEPS, 1);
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
                _ => die("the program did not evaluate to an IO step"),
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
    let _ = WORLD.set(World::new(args));
    let t = std::thread::Builder::new().stack_size(1 << 30).spawn(move || {
        main();
        flush_out();
        world().flush();
        if checking() {
            eprintln!("lhc: {} objects live at exit", LIVE.load(Ordering::Relaxed));
        }
        if unsafe { lhc_stats_on } != 0 {
            print_stats();
        }
    });
    match t.map(|h| h.join()) {
        Ok(Ok(())) => 0,
        _ => 101,
    }
}
