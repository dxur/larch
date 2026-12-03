//! Heap object layout shared by generated code and the native runtime.
//!
//! A value is a word: an *immediate* or a pointer to an object.
//!
//! * Immediates (low bit 1) are `(v << 1) | 1`: every `Char`, and every `Int`
//!   that fits in 63 bits. They are never allocated, counted or freed. A
//!   `Char` is `C# c` in Core; the box is the identity, so `C# c` *is* `c`.
//! * Objects are made of 8-byte words. Word 0 is the header:
//!
//! ```text
//! bits 0..8    kind
//! bits 8..32   payload (see below)
//! bits 32..64  reference count; 0 = static (never counted, never freed)
//! ```
//!
//! ```text
//! CON    [hdr(con id | slack), field..., (spare)...]
//!                                         constructor; fields are values
//! FUN    [hdr(arity | ncap<<8), code, free...]
//!                                         code: tailcc ptr (ptr self, ptr x1..xn)
//! PAP    [hdr(nargs), fun, arg...]        partial application of a FUN
//! THUNK  [hdr(ncap), code, free..., (ring)] code: tailcc ptr (ptr self) -> WHNF
//! IND    [hdr(ncap), value, (dead)...]    a thunk after evaluation
//! PACK   [hdr, pos, end, blob, tail]      a packed list: elements pos..end
//!                                         of `blob`, then `tail` (pos < end)
//! SEL    [hdr(field), target, next, con] a selector thunk: field `field` of
//!                                         constructor `con`, once `target`
//!                                         is evaluated (see below)
//! INT    [hdr, i64]                      an Int too large for an immediate
//! CHAR   [hdr, i64 code point]           (unused: chars are immediates)
//! BYTES  [hdr(len), ptr]                  a byte-array literal (always static)
//! DOUBLE [hdr, f64 bits]
//! ARRAY  [hdr, len, cap, data]            a list built into a buffer: data
//!                                         points to `cap` words (malloc'd),
//!                                         the first `len` of them values
//! BLOB   [hdr(blob flags), len, data, inline...]
//!                                         contiguous immutable elements of a
//!                                         packed list: `data` points to the
//!                                         inline words, a malloc'd block or
//!                                         static bytes (see `blob`)
//! ```
//!
//! Lists of characters made by the runtime (input, `show`, string literals)
//! are packed: a `PACK` is one contiguous run of elements (one byte each for
//! Latin-1 text) in front of an ordinary list. It is *lazy* in the sense of
//! evaluation: forcing it yields a `(:)` cell. Forced through the only
//! reference (`evo`), the pack advances in place and becomes that cell's
//! tail, so a list consumed once is walked with no copying; forced while
//! shared (`ev`), it becomes an `IND` to a cell whose tail is a new pack
//! over the same blob. Generated code never looks inside a pack: every
//! `case` evaluates first.
//!
//! A selector thunk is what `let (a, b) = e` makes of `a` and `b`. Each
//! `SEL` is registered on its target (a side table keyed by the target's
//! address; `SELECTED` in the target's header says there is an entry), and
//! all selectors on a target sit in one ring through `next` (not counted).
//! When the target is evaluated, by whoever forces it, every selector on it
//! becomes an `IND` to its field and drops the target. So an unforced `a`
//! never keeps the rest of the pair, and what `b` evaluated to, alive: the
//! space leak a tracing collector avoids by short-cutting selectors as it
//! copies, avoided here without one.
//!
//! A thunk is the design's write-once cell: `THUNK` (pending code + captured
//! values) becomes `IND` (done) exactly once. There is no blackholing. The
//! code takes ownership of the captured values; the cell keeps its size so
//! it can be freed into the right size class.
//!
//! Memory is managed by the compiler, not by a collector: generated code
//! carries explicit `dup`/`drop` operations (see `codegen.rs`), and an object
//! is freed the moment its last reference is dropped.

pub const CON: u64 = 0;
pub const FUN: u64 = 1;
pub const PAP: u64 = 2;
pub const THUNK: u64 = 3;
pub const IND: u64 = 4;
/// Lazy kinds are contiguous, so `ev` tests them with one comparison.
pub const PACK: u64 = 5;
pub const SEL: u64 = 6;
pub const INT: u64 = 7;
pub const CHAR: u64 = 8;
pub const BYTES: u64 = 9;
pub const DOUBLE: u64 = 10;
pub const ARRAY: u64 = 11;
pub const BLOB: u64 = 12;

/// The kinds `ev` must call out for: `THUNK`, `IND`, `PACK`, `SEL`.
pub const LAZY_KINDS: u64 = 4;

/// Header bit (the top payload bit) of a lazy object that selector thunks
/// are registered on. Payloads of lazy kinds stay below it.
pub const SELECTED: u64 = 1 << 31;
/// Payload bit of a `THUNK` (and the `IND` it becomes) with one more word
/// after its captured values: the head of the ring of selectors registered
/// on it (null if none), not counted. Thunks the program selects from
/// lazily get one, so registering needs no side table.
pub const RING: u64 = 1 << 22;
/// The payload of a lazy object without `SELECTED` and `RING`.
pub const LAZY_PAYLOAD: u64 = 0x3f_ffff;

/// A blob's header payload: element width, and where its data lives.
pub mod blob {
    /// Bits 0..2: element width (`W1` bytes as Chars, `W4` u32 code points).
    pub const W1: u64 = 0;
    pub const W4: u64 = 1;
    pub const WIDTH: u64 = 3;
    /// The data is a malloc'd block owned by the blob (freed with it).
    pub const EXTERNAL: u64 = 1 << 2;
    /// The data is static (a literal): never freed.
    pub const STATIC: u64 = 1 << 3;

    pub const fn bytes_per(w: u64) -> usize {
        if w & WIDTH == W4 { 4 } else { 1 }
    }
}

/// A constructor's payload: its id (`CON_ID` bits), and above them the
/// cell's spare words after the fields (`SLACK_SHIFT`, at most `MAX_SLACK`):
/// a thunk that became its constructor (`rt_become`) keeps its own size, so
/// it is freed into the right class.
pub const CON_ID: u64 = 0xffff;
pub const SLACK_SHIFT: u64 = 16;
pub const MAX_SLACK: u64 = 0x7f;

pub const fn con_id(h: u64) -> u64 {
    payload(h) & CON_ID
}

pub const fn con_slack(h: u64) -> u64 {
    (payload(h) >> SLACK_SHIFT) & MAX_SLACK
}

/// One reference, in header units.
pub const RC_ONE: u64 = 1 << 32;

/// A static header (no reference count).
pub const fn header(kind: u64, payload: u64) -> u64 {
    kind | (payload << 8)
}

/// The header of a freshly allocated object: one reference.
pub const fn fresh(kind: u64, payload: u64) -> u64 {
    header(kind, payload) | RC_ONE
}

pub const fn kind(h: u64) -> u64 {
    h & 0xff
}

pub const fn payload(h: u64) -> u64 {
    (h >> 8) & 0xff_ffff
}

/// Free lists are kept per object size (in words) below this.
pub const SIZE_CLASSES: usize = 256;

/// Indices into the generated `lhc_cons` table: the constructor ids the
/// runtime needs (-1 when the program does not use one).
pub mod cons {
    pub const NIL: usize = 0;
    pub const CONS: usize = 1;
    pub const CHAR_BOX: usize = 2;
    pub const UNIT: usize = 3;
    pub const TRUE: usize = 4;
    pub const FALSE: usize = 5;
    pub const DONE: usize = 6;
    pub const DO: usize = 7;
    pub const INTEGER_SMALL: usize = 8;
    pub const OK: usize = 9;
    pub const ERR: usize = 10;
    pub const HANDLE: usize = 11;
    /// Followed by one entry per `Prim::TABLE` row, in order.
    pub const PRIMS: usize = 12;
    pub const LEN: usize = PRIMS + 9;
}

/// Slots of the generated `lhc_stats` table (`LHC_STATS=1` builds).
pub mod stats {
    pub const ALLOCS: usize = 0;
    pub const ALLOC_WORDS: usize = 1;
    pub const FREES: usize = 2;
    pub const FREED_WORDS: usize = 3;
    /// Highest `ALLOC_WORDS - FREED_WORDS` seen at an allocation.
    pub const PEAK_WORDS: usize = 4;
    pub const DUPS: usize = 5;
    /// `drop` and `decref`.
    pub const DROPS: usize = 6;
    /// Thunks whose code ran.
    pub const FORCED: usize = 7;
    /// Calls through the generic `apN` helpers.
    pub const UNKNOWN_CALLS: usize = 8;
    /// Steps of the dynamic loop (program steps not unrolled).
    pub const DYNAMIC_STEPS: usize = 9;
    pub const LEN: usize = 10;
}
