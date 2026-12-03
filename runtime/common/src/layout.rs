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
//! CON    [hdr(con id), field...]          constructor; fields are values
//! FUN    [hdr(arity | ncap<<8), code, free...]
//!                                         code: tailcc ptr (ptr self, ptr x1..xn)
//! PAP    [hdr(nargs), fun, arg...]        partial application of a FUN
//! THUNK  [hdr(ncap), code, free...]       code: tailcc ptr (ptr self) -> WHNF
//! IND    [hdr(ncap), value, (dead)...]    a thunk after evaluation
//! INT    [hdr, i64]                      an Int too large for an immediate
//! CHAR   [hdr, i64 code point]           (unused: chars are immediates)
//! BYTES  [hdr(len), ptr]                  a byte-array literal (always static)
//! DOUBLE [hdr, f64 bits]
//! ARRAY  [hdr, len, cap, data]            a list built into a buffer: data
//!                                         points to `cap` words (malloc'd),
//!                                         the first `len` of them values
//! ```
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
pub const INT: u64 = 5;
pub const CHAR: u64 = 6;
pub const BYTES: u64 = 7;
pub const DOUBLE: u64 = 8;
pub const ARRAY: u64 = 9;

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
