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
            if checking() {
                census_chunk(*hp, chunk.as_mut_ptr(), size);
            }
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

/// Words after `[hdr, code]` of a thunk (or the `IND` it became): the
/// captured values, and the selector ring if it has one.
fn lazy_words(pl: usize) -> usize {
    (pl & layout::LAZY_PAYLOAD as usize) + (pl & layout::RING as usize != 0) as usize
}

/// Size in words, and the range of fields that are references.
unsafe fn shape(h: u64) -> (usize, usize, usize) {
    let pl = layout::payload(h) as usize;
    match layout::kind(h) {
        layout::CON => {
            let n = unsafe { *(&raw const lhc_con_arity as *const u32).add(layout::con_id(h) as usize) } as usize;
            (1 + n + layout::con_slack(h) as usize, 1, n)
        }
        layout::FUN => (2 + (pl >> 8), 2, pl >> 8),
        layout::PAP => (2 + pl, 1, 1 + pl),
        layout::THUNK => (2 + lazy_words(pl), 2, pl & layout::LAZY_PAYLOAD as usize),
        layout::IND => (2 + lazy_words(pl), 1, 1),
        layout::SEL => (4, 1, 1),
        layout::ARRAY => (4, 0, 0),
        layout::PACK => (5, 3, 2),
        // The size depends on the length too: `rt_free` sizes blobs itself.
        layout::BLOB => (3, 0, 0),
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
            if layout::kind(*q) == layout::SEL {
                sel_unlink(q);
            }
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
            // `shape` reads the header: size it before releasing.
            let size = if layout::kind(*q) == layout::BLOB { 3 + blob_inline_words(*q, *q.add(1) as usize) } else { size };
            if layout::kind(*q) == layout::ARRAY {
                arr_release(q);
            }
            if layout::kind(*q) == layout::BLOB {
                blob_release(q);
            }
            stat(layout::stats::FREES, 1);
            stat(layout::stats::FREED_WORDS, size as i64);
            if checking() {
                *q = POISON | (size as u64) << 8;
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
    print_census();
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

/// A freed object's header in checking mode: `POISON | size << 8`.
const POISON: u64 = 0xEE;
static LIVE: AtomicI64 = AtomicI64::new(0);

fn checking() -> bool {
    unsafe { lhc_check_rc != 0 }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_check(p: Obj) {
    if !is_imm(p) && unsafe { *p } & 0xff == POISON {
        die("internal error: use of a freed object (lhc memory management bug)");
    }
}

// Heap census (`LHC_CENSUS=1` builds, which also check and count): what is
// live, by kind and constructor, at the allocation where the live heap
// peaked (or at allocation `LHC_CENSUS_AT`). Checking mode never reuses
// memory and keeps the size of freed objects, so the chunks can be walked.

/// The chunks so far: start, and end of what was used (the last one: `lhc_hp`).
static mut CHUNKS: Vec<(usize, usize)> = Vec::new();

unsafe fn census_chunk(old_hp: Obj, start: Obj, size: usize) {
    unsafe {
        let chunks = &mut *(&raw mut CHUNKS);
        if let Some(last) = chunks.last_mut() {
            last.1 = old_hp as usize;
        }
        chunks.push((start as usize, start.add(size) as usize));
    }
}

unsafe extern "C" {
    static lhc_con_names: [*const std::ffi::c_char; 0];
}

static mut CENSUS: (u64, i64, u64, String) = (0, 0, 0, String::new());

/// Called on every allocation in census builds.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_census_tick() {
    unsafe {
        let c = &mut *(&raw mut CENSUS);
        c.0 += 1;
        let at: Option<u64> = std::env::var("LHC_CENSUS_AT").ok().and_then(|v| v.parse().ok());
        let s = *(&raw const lhc_stats);
        let live = s[layout::stats::ALLOC_WORDS] - s[layout::stats::FREED_WORDS];
        // At a new peak, at most every 2^20 allocations (a walk is slow).
        let take = match at {
            Some(n) => c.0 == n,
            None => live > c.1 && c.0 >= c.2 + (1 << 20),
        };
        if live > c.1 {
            c.1 = live;
        }
        if take {
            c.2 = c.0;
            c.3 = census(c.0, live);
        }
    }
}

unsafe fn census(at: u64, live: i64) -> String {
    unsafe {
        let mut by: std::collections::HashMap<String, (u64, u64)> = Default::default();
        let chunks = &*(&raw const CHUNKS);
        for (i, &(start, end)) in chunks.iter().enumerate() {
            let end = if i + 1 == chunks.len() { lhc_hp as usize } else { end };
            let mut q = start as Obj;
            while (q as usize) < end {
                let h = *q;
                if h == 0 {
                    break;
                }
                if h & 0xff == POISON {
                    q = q.add((h >> 8) as usize);
                    continue;
                }
                let (size, _, _) = shape(h);
                let size = if layout::kind(h) == layout::BLOB { 3 + blob_inline_words(h, *q.add(1) as usize) } else { size };
                let name = match layout::kind(h) {
                    layout::CON => {
                        let n = *(&raw const lhc_con_names as *const *const std::ffi::c_char).add(layout::con_id(h) as usize);
                        std::ffi::CStr::from_ptr(n).to_string_lossy().into_owned()
                    }
                    k => ["CON", "FUN", "PAP", "THUNK", "IND", "PACK", "SEL", "INT", "CHAR", "BYTES", "DOUBLE", "ARRAY", "BLOB"]
                        .get(k as usize)
                        .unwrap_or(&"?")
                        .to_string(),
                };
                let e = by.entry(name).or_default();
                e.0 += 1;
                e.1 += size as u64;
                q = q.add(size.max(1));
            }
        }
        let mut rows: Vec<_> = by.into_iter().collect();
        rows.sort_by(|a, b| b.1.1.cmp(&a.1.1));
        let mut out = format!("lhc census at allocation {at}: {:.1} MB live\n", live as f64 * 8.0 / 1e6);
        for (name, (n, w)) in rows.iter().take(25) {
            out.push_str(&format!("  {:>12} objects {:>9.1} MB  {name}\n", n, *w as f64 * 8.0 / 1e6));
        }
        out
    }
}

fn print_census() {
    let c = unsafe { &*(&raw const CENSUS) };
    if !c.3.is_empty() {
        eprint!("{}", c.3);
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
    (layout::kind(h) == layout::CON).then_some(layout::con_id(h))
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

/// Below this many elements a list stays plain cells: walking a pack costs
/// a cell per element anyway, so packing pays only for long runs.
const PACK_MIN: usize = 32;

/// A string as a list in weak head normal form: plain cells when short, else
/// a `(:)` cell whose tail is the packed rest (see `layout::PACK`).
unsafe fn string(s: &str) -> Obj {
    unsafe {
        if s.len() < PACK_MIN {
            let chars: Vec<Obj> = s.chars().map(|c| char_value(c)).collect();
            return list(chars.into_iter(), std::ptr::null_mut());
        }
        whnf(pack_str(s, std::ptr::null_mut()))
    }
}

/// An owned `String` as a packed list ending in `tail` (null for `[]`),
/// unevaluated. ASCII text keeps its buffer: no copy.
unsafe fn pack_string(s: String, tail: Obj) -> Obj {
    unsafe {
        if s.len() < PACK_MIN {
            let chars: Vec<Obj> = s.chars().map(|c| char_value(c)).collect();
            return list(chars.into_iter(), tail);
        }
        if s.is_ascii() {
            let len = s.len();
            pack_bytes(BlobData::Owned(s.into_bytes()), len, tail)
        } else {
            pack_str(&s, tail)
        }
    }
}

unsafe fn pack_str(s: &str, tail: Obj) -> Obj {
    unsafe {
        if s.chars().all(|c| (c as u32) < 256) {
            let bytes: Vec<u8> = s.chars().map(|c| c as u32 as u8).collect();
            let len = bytes.len();
            pack_bytes(BlobData::Owned(bytes), len, tail)
        } else {
            let points: Vec<u32> = s.chars().map(|c| c as u32).collect();
            let len = points.len();
            let b = blob(layout::blob::W4, len, |dst| {
                std::ptr::copy_nonoverlapping(points.as_ptr() as *const u8, dst, len * 4)
            });
            pack(b, len, tail)
        }
    }
}

// Packed lists ----------------------------------------------------------------
//
// See `layout::PACK`. A blob holds the elements; a pack is a position in one,
// with the list that follows. Blobs up to `INLINE_BYTES` keep their elements
// in the object itself (small strings: one allocation, from the free lists).

const INLINE_BYTES: usize = 512;

enum BlobData<'a> {
    Owned(Vec<u8>),
    Static(&'a [u8]),
}

fn blob_inline_words(h: u64, len: usize) -> usize {
    let pl = layout::payload(h);
    if pl & (layout::blob::EXTERNAL | layout::blob::STATIC) != 0 {
        0
    } else {
        (len * layout::blob::bytes_per(pl)).div_ceil(8)
    }
}

/// A blob of `len` elements of width `w`, filled by `fill` (inline or in a
/// malloc'd block, by size).
unsafe fn blob(w: u64, len: usize, fill: impl FnOnce(*mut u8)) -> Obj {
    unsafe {
        let bytes = len * layout::blob::bytes_per(w);
        if bytes <= INLINE_BYTES {
            let words = bytes.div_ceil(8);
            let o = alloc(3 + words);
            *o = fresh(layout::BLOB, w);
            *o.add(1) = len as u64;
            *o.add(2) = o.add(3) as u64;
            fill(o.add(3) as *mut u8);
            o
        } else {
            let mut v = Vec::<u8>::with_capacity(bytes);
            fill(v.as_mut_ptr());
            v.set_len(bytes);
            blob_external(w, len, v)
        }
    }
}

unsafe fn blob_external(w: u64, len: usize, v: Vec<u8>) -> Obj {
    unsafe {
        let v = v.into_boxed_slice();
        let o = alloc(3);
        *o = fresh(layout::BLOB, w | layout::blob::EXTERNAL);
        *o.add(1) = len as u64;
        *o.add(2) = Box::leak(v).as_mut_ptr() as u64;
        o
    }
}

/// Bytes (one Char each) as a packed list ending in `tail`.
unsafe fn pack_bytes(d: BlobData, len: usize, tail: Obj) -> Obj {
    unsafe {
        if len == 0 {
            return if tail.is_null() { con(cons::NIL, &[]) } else { tail };
        }
        let b = match d {
            BlobData::Owned(v) if v.len() > INLINE_BYTES => blob_external(layout::blob::W1, len, v),
            BlobData::Owned(v) => blob(layout::blob::W1, len, |dst| std::ptr::copy_nonoverlapping(v.as_ptr(), dst, len)),
            BlobData::Static(s) => {
                let o = alloc(3);
                *o = fresh(layout::BLOB, layout::blob::W1 | layout::blob::STATIC);
                *o.add(1) = len as u64;
                *o.add(2) = s.as_ptr() as u64;
                o
            }
        };
        pack(b, len, tail)
    }
}

/// Elements `0..len` of `b` (consumed), then `tail` (consumed; null: `[]`).
unsafe fn pack(b: Obj, len: usize, tail: Obj) -> Obj {
    unsafe {
        let tail = if tail.is_null() { con(cons::NIL, &[]) } else { tail };
        if len == 0 {
            drop_ref(b);
            return tail;
        }
        let o = alloc(5);
        *o = fresh(layout::PACK, 0);
        *o.add(1) = 0;
        *o.add(2) = len as u64;
        *o.add(3) = b as u64;
        *o.add(4) = tail as u64;
        o
    }
}

/// Element `i` of a blob (an immediate Char).
unsafe fn blob_at(b: Obj, i: usize) -> Obj {
    unsafe {
        let data = *b.add(2) as *const u8;
        if layout::payload(*b) & layout::blob::WIDTH == layout::blob::W4 {
            imm(*(data as *const u32).add(i) as i64)
        } else {
            imm(*data.add(i) as i64)
        }
    }
}

unsafe fn blob_release(b: Obj) {
    unsafe {
        let pl = layout::payload(*b);
        if pl & layout::blob::EXTERNAL != 0 {
            let bytes = *b.add(1) as usize * layout::blob::bytes_per(pl);
            let data = *b.add(2) as *mut u8;
            drop(Box::from_raw(std::ptr::slice_from_raw_parts_mut(data, bytes)));
        }
    }
}

/// Weak head normal form of an owned list that may be a pack.
unsafe fn whnf(p: Obj) -> Obj {
    unsafe { if !is_imm(p) && layout::kind(*p) == layout::PACK { rt_pack_take(p) } else { p } }
}

/// Elements unpacked at once when a shared pack is forced.
const SHARED_CHUNK: usize = 32;

/// Force a pack, borrowing it (`lhc_eval`): it becomes an indirection to
/// its next elements as ordinary cells (up to `SHARED_CHUNK` of them), then
/// a pack over the same blob for the rest. Shared lists cost about what
/// plain lists cost; the cells live as long as the pack does.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_pack_force(p: Obj) -> Obj {
    unsafe {
        let (pos, end) = (*p.add(1) as usize, *p.add(2) as usize);
        let (b, tail) = (*p.add(3) as Obj, *p.add(4) as Obj);
        let stop = end.min(pos + SHARED_CHUNK);
        let mut rest = if stop == end {
            dup(tail);
            tail
        } else {
            dup(b);
            dup(tail);
            let o = alloc(5);
            *o = fresh(layout::PACK, 0);
            *o.add(1) = stop as u64;
            *o.add(2) = end as u64;
            *o.add(3) = b as u64;
            *o.add(4) = tail as u64;
            o
        };
        for i in (pos..stop).rev() {
            rest = con(cons::CONS, &[blob_at(b, i), rest]);
        }
        drop_ref(b);
        drop_ref(tail);
        // An IND of the pack's size: [hdr(ncap 3), value, dead...].
        let selected = *p & layout::SELECTED != 0;
        *p = (*p & !0xff_ffff_ffu64) | layout::header(layout::IND, 3);
        *p.add(1) = rest as u64;
        if selected {
            rt_sel_notify(p);
        }
        rest
    }
}

/// Force a pack, consuming it (`lhc_evo`): through the only reference the
/// pack advances in place and becomes the tail of the new cell. Through a
/// shared one, the pack is left as it is (a pack holding the start of a
/// list for later costs 5 words, not a cell per element read since) and the
/// consumer gets a cell and a pack of its own, which it then advances in
/// place. Reading a blob twice costs nothing: the elements are immutable.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_pack_take(p: Obj) -> Obj {
    unsafe {
        let (pos, end) = (*p.add(1) as usize, *p.add(2) as usize);
        let b = *p.add(3) as Obj;
        if *p >= 2 * RC_ONE || *p < RC_ONE {
            let tail = *p.add(4) as Obj;
            dup(tail);
            let rest = if pos + 1 == end {
                tail
            } else {
                dup(b);
                let o = alloc(5);
                *o = fresh(layout::PACK, 0);
                *o.add(1) = (pos + 1) as u64;
                *o.add(2) = end as u64;
                *o.add(3) = b as u64;
                *o.add(4) = tail as u64;
                o
            };
            let c = con(cons::CONS, &[blob_at(b, pos), rest]);
            drop_ref(p);
            return c;
        }
        let head = blob_at(b, pos);
        let rest = if pos + 1 == end {
            let tail = *p.add(4) as Obj;
            drop_ref(b);
            free_cell(p, 5);
            tail
        } else {
            *p.add(1) = (pos + 1) as u64;
            p
        };
        con(cons::CONS, &[head, rest])
    }
}

// Selector thunks (`layout::SEL`) -------------------------------------------
//
// `let (a, b) = e` makes `a` and `b` selectors on the thunk of `e`. They are
// registered on it (`SELS`: target address ↦ one selector of its ring), and
// resolved together the moment it is evaluated, whoever evaluates it.

/// A fast hash for addresses.
#[derive(Default)]
struct AddrHash(u64);

impl std::hash::Hasher for AddrHash {
    fn finish(&self) -> u64 {
        self.0
    }
    fn write(&mut self, _: &[u8]) {
        unreachable!()
    }
    fn write_usize(&mut self, n: usize) {
        self.0 = (n as u64 >> 3).wrapping_mul(0x9e37_79b9_7f4a_7c15);
    }
}

type Sels = std::collections::HashMap<usize, Obj, std::hash::BuildHasherDefault<AddrHash>>;
static mut SELS: Option<Sels> = None;

fn sels() -> &'static mut Sels {
    unsafe { (*(&raw mut SELS)).get_or_insert_with(Sels::default) }
}

/// Follow indirections to the object they lead to.
unsafe fn unind(mut p: Obj) -> Obj {
    unsafe {
        while !is_imm(p) && layout::kind(*p) == layout::IND {
            p = *p.add(1) as Obj;
        }
        p
    }
}

fn lazy_kind(k: u64) -> bool {
    k.wrapping_sub(layout::THUNK) < layout::LAZY_KINDS
}

/// The ring slot of a thunk allocated with one (`layout::RING`).
unsafe fn ring_slot(t: Obj) -> Option<*mut Obj> {
    unsafe {
        let h = *t;
        let k = layout::kind(h);
        let pl = layout::payload(h);
        ((k == layout::THUNK || k == layout::IND) && pl & layout::RING != 0)
            .then(|| t.add(2 + (pl & layout::LAZY_PAYLOAD) as usize) as *mut Obj)
    }
}

/// The selector ring registered on `t` (null if none).
unsafe fn ring_head(t: Obj) -> Obj {
    unsafe {
        if *t & layout::SELECTED == 0 {
            return std::ptr::null_mut();
        }
        match ring_slot(t) {
            Some(slot) => *slot,
            None => sels().get(&(t as usize)).copied().unwrap_or(std::ptr::null_mut()),
        }
    }
}

/// Make `s` the ring registered on `t`, or (null) register none.
unsafe fn set_ring_head(t: Obj, s: Obj) {
    unsafe {
        match ring_slot(t) {
            Some(slot) => *slot = s,
            None if s.is_null() => {
                sels().remove(&(t as usize));
            }
            None => {
                sels().insert(t as usize, s);
            }
        }
        if s.is_null() {
            *t &= !layout::SELECTED;
        } else {
            *t |= layout::SELECTED;
        }
    }
}

/// Put selector `s` into the ring of the (lazy, non-IND) target `t`.
unsafe fn sel_register(s: Obj, t: Obj) {
    unsafe {
        *s.add(1) = t as u64;
        let h = ring_head(t);
        if h.is_null() {
            *s.add(2) = s as u64;
            set_ring_head(t, s);
        } else {
            *s.add(2) = *h.add(2);
            *h.add(2) = s as u64;
        }
    }
}

/// Take selector `s` out of its target's ring (it is being freed or forced
/// on its own).
unsafe fn sel_unlink(s: Obj) {
    unsafe {
        let t = *s.add(1) as Obj;
        let next = *s.add(2) as Obj;
        let h = ring_head(t);
        if next == s {
            if h == s {
                set_ring_head(t, std::ptr::null_mut());
            }
            return;
        }
        let mut prev = next;
        while *prev.add(2) as Obj != s {
            prev = *prev.add(2) as Obj;
        }
        *prev.add(2) = next as u64;
        if h == s {
            set_ring_head(t, next);
        }
        *s.add(2) = s as u64;
    }
}

/// A selector on `t` for field `i` of constructor `c`: `case t of c .. -> x_i`
/// built lazily. Consumes `t`. An evaluated `t` gives the field now.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_sel(t: Obj, i: u64, c: u64) -> Obj {
    unsafe {
        let v = unind(t);
        if !is_imm(v) && !lazy_kind(layout::kind(*v)) {
            if con_of(v) != Some(c) {
                die("irrefutable pattern failed");
            }
            let x = field(v, 1 + i as usize);
            dup(x);
            drop_ref(t);
            return x;
        }
        if v != t {
            dup(v);
            drop_ref(t);
        }
        let s = alloc(4);
        *s = fresh(layout::SEL, i);
        *s.add(3) = c;
        sel_register(s, v);
        s
    }
}

/// Selector `s` (out of any ring) becomes an indirection to its field of
/// `v`, the evaluated target, and drops the target.
unsafe fn sel_resolve(s: Obj, v: Obj) {
    unsafe {
        if con_of(v) != Some(*s.add(3)) {
            // Left as is: forcing it reports the failed pattern.
            *s.add(2) = s as u64;
            return;
        }
        let x = field(v, 1 + layout::payload(*s) as usize);
        dup(x);
        let t = *s.add(1) as Obj;
        let selected = *s & layout::SELECTED != 0;
        *s = (*s & !0xffff_ffffu64) | layout::header(layout::IND, 2);
        *s.add(1) = x as u64;
        drop_ref(t);
        if selected {
            rt_sel_notify(s);
        }
    }
}

/// `t` was just updated to an indirection (its header has `SELECTED`):
/// resolve the selectors registered on it.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_sel_notify(t: Obj) {
    unsafe {
        let head = ring_head(t);
        if head.is_null() {
            *t &= !layout::SELECTED;
            return;
        }
        set_ring_head(t, std::ptr::null_mut());
        let v = unind(t);
        // An indirection to something still lazy (a resolved selector whose
        // field is a thunk): the selectors move to it.
        let moving = !is_imm(v) && lazy_kind(layout::kind(*v));
        // Keep `t` (and so `v`) alive while its selectors let go of it.
        dup(t);
        let mut s = head;
        loop {
            let next = *s.add(2) as Obj;
            if moving {
                dup(v);
                drop_ref(t);
                sel_register(s, v);
            } else {
                sel_resolve(s, v);
            }
            if next == head {
                break;
            }
            s = next;
        }
        drop_ref(t);
    }
}

/// Force selector `s`, borrowing it (`lhc_eval`): afterwards it is an
/// indirection to its field (still to be evaluated).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_sel_force(s: Obj) {
    unsafe {
        let t = *s.add(1) as Obj;
        let v = lhc_eval(t);
        if layout::kind(*s) != layout::SEL {
            return; // resolved when the target was updated
        }
        sel_unlink(s);
        if con_of(v) != Some(*s.add(3)) {
            die("irrefutable pattern failed");
        }
        sel_resolve(s, v);
    }
}

/// Thunk `p` evaluated to `r`, a constructor held only by the caller: if
/// it fits in `p`'s cell, `p` becomes a copy of it (keeping its own count,
/// and its size as the constructor's slack) and `r` is freed. Lists built
/// through thunks then cost one cell per element instead of a cell and an
/// indirection.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_become(p: Obj, r: Obj) -> bool {
    unsafe {
        let words = 2 + lazy_words(layout::payload(*p) as usize);
        let (size, _, n) = shape(*r);
        if 1 + n > words || words - 1 - n > layout::MAX_SLACK as usize || words >= SIZE_CLASSES || size >= SIZE_CLASSES {
            return false;
        }
        let slack = (words - 1 - n) as u64;
        *p = (*p & !0xffff_ffffu64) | layout::header(layout::CON, layout::con_id(*r) | slack << layout::SLACK_SHIFT);
        std::ptr::copy_nonoverlapping(r.add(1), p.add(1), n);
        free_cell(r, size);
        true
    }
}

/// Return a cell whose references were all taken to its free list.
unsafe fn free_cell(q: Obj, size: usize) {
    unsafe {
        stat(layout::stats::FREES, 1);
        stat(layout::stats::FREED_WORDS, size as i64);
        if checking() {
            *q = POISON | (size as u64) << 8;
            LIVE.fetch_sub(1, Ordering::Relaxed);
        } else {
            let free = &mut *(&raw mut lhc_free);
            *q = free[size] as u64;
            free[size] = q;
        }
    }
}

/// Force a `[Char]` completely, consuming it: cells are freed as they are
/// read, so a long lazy string never exists all at once.
unsafe fn read_string(mut p: Obj) -> String {
    unsafe {
        let mut out = String::new();
        loop {
            // A packed run is copied out whole.
            if !is_imm(p) && layout::kind(*p) == layout::PACK {
                let (pos, end) = (*p.add(1) as usize, *p.add(2) as usize);
                let (b, tail) = (*p.add(3) as Obj, *p.add(4) as Obj);
                if layout::payload(*b) & layout::blob::WIDTH == layout::blob::W1 {
                    let data = *b.add(2) as *const u8;
                    if out.is_empty() && pos == 0 && std::slice::from_raw_parts(data, end).is_ascii() {
                        out.reserve(end);
                    }
                    out.extend(std::slice::from_raw_parts(data.add(pos), end - pos).iter().map(|&c| c as char));
                } else {
                    (pos..end).for_each(|i| out.push(char::from_u32(imm_value(blob_at(b, i)) as u32).unwrap_or('\u{fffd}')));
                }
                dup(tail);
                drop_ref(p);
                p = tail;
                continue;
            }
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
            Data::Str(s) => whnf(pack_string(s, std::ptr::null_mut())),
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
        // Literals are static: an ASCII (or byte) literal is packed in place.
        let bs: &'static [u8] = bytes(b);
        let packed = if bs.len() < PACK_MIN {
            if utf8 != 0 {
                list(String::from_utf8_lossy(bs).chars().map(|c| char_value(c)).collect::<Vec<_>>().into_iter(), tail)
            } else {
                list(bs.iter().map(|&x| char_value(x as char)).collect::<Vec<_>>().into_iter(), tail)
            }
        } else if utf8 == 0 || bs.is_ascii() {
            pack_bytes(BlobData::Static(bs), bs.len(), tail)
        } else {
            pack_str(&String::from_utf8_lossy(bs), tail)
        };
        drop_ref(b);
        whnf(packed)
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
