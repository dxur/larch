//! Pure builtins: the lang items whose meaning lhc supplies.
//!
//! This table (together with constructors and `Prim`) is the whole surface
//! lhc gives meaning to. A reference to anything else — a primop, a foreign
//! call, an `unsafe*` function — has nothing to lower to and does not compile.

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Builtin {
    IntegerToInt,
    AddInt,
    SubInt,
    MulInt,
    QuotInt,
    RemInt,
    NegateInt,
    EqInt,
    LtInt,
    LeInt,
    ShowInt,
    EqChar,
    LtChar,
    OrdChar,
    ChrInt,
    Panic,
    // Inserted by GHC's desugarer for string literals.
    UnpackCString,
    UnpackCStringUtf8,
    UnpackAppendCString,
    UnpackFoldrCString,
    // Inserted by GHC's desugarer for incomplete patterns and missing methods.
    RuntimeError,
    // Introduced by lhc (`buffers.rs`): a list built by accumulation, as a
    // contiguous buffer. `ArrNew hint` is empty; `ArrPush a x` pushes in
    // place when `a` is the only reference; `ArrLen a`; `ArrAt a i` is the
    // element at `i` (evaluated).
    ArrNew,
    ArrPush,
    ArrLen,
    ArrAt,
}

use Builtin::*;

const TABLE: &[(&str, Builtin, u32)] = &[
    ("Lhc.Core.integerToInt", IntegerToInt, 1),
    ("Lhc.Core.addInt", AddInt, 2),
    ("Lhc.Core.subInt", SubInt, 2),
    ("Lhc.Core.mulInt", MulInt, 2),
    ("Lhc.Core.quotInt", QuotInt, 2),
    ("Lhc.Core.remInt", RemInt, 2),
    ("Lhc.Core.negateInt", NegateInt, 1),
    ("Lhc.Core.eqInt", EqInt, 2),
    ("Lhc.Core.ltInt", LtInt, 2),
    ("Lhc.Core.leInt", LeInt, 2),
    ("Lhc.Core.showInt", ShowInt, 1),
    ("Lhc.Core.eqChar", EqChar, 2),
    ("Lhc.Core.ltChar", LtChar, 2),
    ("Lhc.Core.ordChar", OrdChar, 1),
    ("Lhc.Core.chrInt", ChrInt, 1),
    ("Lhc.Core.panic", Panic, 1),
    ("GHC.CString.unpackCString#", UnpackCString, 1),
    ("GHC.CString.unpackCStringUtf8#", UnpackCStringUtf8, 1),
    ("GHC.CString.unpackAppendCString#", UnpackAppendCString, 2),
    ("GHC.CString.unpackFoldrCString#", UnpackFoldrCString, 3),
    ("GHC.Internal.Control.Exception.Base.patError", RuntimeError, 1),
    ("GHC.Internal.Control.Exception.Base.recSelError", RuntimeError, 1),
    ("GHC.Internal.Control.Exception.Base.recConError", RuntimeError, 1),
    ("GHC.Internal.Control.Exception.Base.noMethodBindingError", RuntimeError, 1),
    ("GHC.Internal.Control.Exception.Base.nonExhaustiveGuardsError", RuntimeError, 1),
    // Not lang items: names no Haskell program can refer to.
    ("lhc#arrNew", ArrNew, 1),
    ("lhc#arrPush", ArrPush, 2),
    ("lhc#arrLen", ArrLen, 1),
    ("lhc#arrAt", ArrAt, 2),
];

impl Builtin {
    pub fn from_name(name: &str) -> Option<Builtin> {
        TABLE.iter().find(|(n, _, _)| *n == name).map(|&(_, b, _)| b)
    }

    pub fn arity(self) -> u32 {
        TABLE.iter().find(|(_, b, _)| *b == self).map(|&(_, _, a)| a).unwrap()
    }
}
