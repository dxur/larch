//! Strictness and representation analysis for global functions.
//!
//! * strictness: parameter `i` is strict if evaluating the body to weak head
//!   normal form definitely evaluates it (or the body diverges). Callers may
//!   then evaluate the argument first instead of building a thunk. Computed as
//!   a fixpoint over recursive calls, starting from "strict in everything".
//! * representation: a parameter used as an `Int` anywhere is an `Int` (the
//!   program is well typed), and a function whose result can be an `Int` is an
//!   `Int` function. Strict `Int` parameters and `Int` results are passed as raw
//!   machine integers.

use std::collections::HashSet;

use crate::builtins::Builtin;
use crate::core::*;

#[derive(Clone, Debug, PartialEq)]
pub struct Sig {
    pub params: Vec<VarId>,
    pub strict: Vec<bool>,
    pub int: Vec<bool>,
    pub ret_int: bool,
}

impl Sig {
    pub fn unboxed(&self, i: usize) -> bool {
        self.strict[i] && self.int[i]
    }
}

/// Builtins that evaluate all their arguments.
fn strict_builtin(b: Builtin) -> bool {
    use Builtin::*;
    matches!(
        b,
        IntegerToInt | AddInt | SubInt | MulInt | QuotInt | RemInt | NegateInt | EqInt | LtInt | LeInt | ShowInt | EqChar | LtChar | OrdChar | ChrInt
    )
}

/// Builtins whose arguments are `Int`s.
fn int_args(b: Builtin) -> bool {
    use Builtin::*;
    matches!(b, AddInt | SubInt | MulInt | QuotInt | RemInt | NegateInt | EqInt | LtInt | LeInt | ShowInt | ChrInt)
}

/// Builtins whose result is an `Int`.
pub fn int_result(b: Builtin) -> bool {
    use Builtin::*;
    matches!(b, IntegerToInt | AddInt | SubInt | MulInt | QuotInt | RemInt | NegateInt | OrdChar)
}

fn diverges(b: Builtin) -> bool {
    matches!(b, Builtin::Panic | Builtin::RuntimeError)
}

pub fn analyze(p: &Program, arity: &[Option<usize>]) -> Vec<Option<Sig>> {
    let mut sigs: Vec<Option<Sig>> = p
        .globals
        .iter()
        .zip(arity)
        .map(|(g, a)| match (&g.body, a) {
            (Expr::Lam(ps, _), Some(n)) => {
                Some(Sig { params: ps[..*n].to_vec(), strict: vec![true; *n], int: vec![false; *n], ret_int: false })
            }
            _ => None,
        })
        .collect();
    let body = |g: usize| -> &Expr {
        match &p.globals[g].body {
            Expr::Lam(ps, b) if ps.len() <= arity[g].unwrap_or(0) => b,
            // Curried remainder: the body is itself a function value.
            Expr::Lam(..) => &Expr::Erased,
            e => e,
        }
    };
    loop {
        let mut changed = false;
        for g in 0..sigs.len() {
            let Some(sig) = sigs[g].clone() else { continue };
            let b = body(g);
            let d = demand(b, &sigs);
            let strict: Vec<bool> = sig.params.iter().map(|v| d.as_ref().is_none_or(|s| s.contains(v))).collect();
            let mut int = sig.int.clone();
            int_uses(b, &sigs, &sig.params, &mut int);
            let ret_int = sig.ret_int || returns_int(b, &sigs, &sig.params, &int);
            let new = Sig { params: sig.params.clone(), strict, int, ret_int };
            if new != sig {
                sigs[g] = Some(new);
                changed = true;
            }
        }
        if !changed {
            return sigs;
        }
    }
}

/// Variables definitely evaluated when `e` is evaluated; `None` if `e`
/// diverges (which demands everything).
fn demand(e: &Expr, sigs: &[Option<Sig>]) -> Option<HashSet<VarId>> {
    fn union(a: Option<HashSet<VarId>>, b: Option<HashSet<VarId>>) -> Option<HashSet<VarId>> {
        let (mut a, b) = (a?, b?);
        a.extend(b);
        Some(a)
    }
    match e {
        Expr::Var(v) => Some(HashSet::from([*v])),
        Expr::App(h, args) => match &**h {
            Expr::Builtin(b) if args.len() >= b.arity() as usize => {
                if diverges(*b) {
                    None
                } else if strict_builtin(*b) {
                    args.iter().map(|a| demand(a, sigs)).fold(Some(HashSet::new()), union)
                } else {
                    Some(HashSet::new())
                }
            }
            Expr::Global(g) => match &sigs[*g as usize] {
                Some(sig) if args.len() >= sig.params.len() => args
                    .iter()
                    .zip(&sig.strict)
                    .filter(|(_, s)| **s)
                    .map(|(a, _)| demand(a, sigs))
                    .fold(Some(HashSet::new()), union),
                _ => Some(HashSet::new()),
            },
            Expr::Con(_) | Expr::Builtin(_) => Some(HashSet::new()),
            h => demand(h, sigs),
        },
        Expr::Let(x, r, b) => {
            let d = demand(b, sigs)?;
            if d.contains(x) { union(Some(d), demand(r, sigs)) } else { Some(d) }
        }
        Expr::LetRec(_, b) => demand(b, sigs),
        Expr::Case(s, _, alts) => {
            let ds = demand(s, sigs);
            let mut inter: Option<HashSet<VarId>> = None;
            let mut all_diverge = true;
            for a in alts {
                if let Some(d) = demand(&a.body, sigs) {
                    all_diverge = false;
                    inter = Some(match inter {
                        None => d,
                        Some(i) => i.intersection(&d).copied().collect(),
                    });
                }
            }
            if all_diverge { None } else { union(ds, inter) }
        }
        _ => Some(HashSet::new()),
    }
}

/// Mark parameters that are used as `Int`s.
fn int_uses(e: &Expr, sigs: &[Option<Sig>], ps: &[VarId], int: &mut [bool]) {
    let mark = |a: &Expr, int: &mut [bool]| {
        if let Expr::Var(v) = a {
            if let Some(i) = ps.iter().position(|p| p == v) {
                int[i] = true;
            }
        }
    };
    match e {
        Expr::App(h, args) => {
            match &**h {
                Expr::Builtin(b) if int_args(*b) => args.iter().for_each(|a| mark(a, int)),
                Expr::Global(g) => {
                    if let Some(sig) = &sigs[*g as usize] {
                        for (a, is_int) in args.iter().zip(&sig.int) {
                            if *is_int {
                                mark(a, int);
                            }
                        }
                    }
                }
                _ => {}
            }
            int_uses(h, sigs, ps, int);
            args.iter().for_each(|a| int_uses(a, sigs, ps, int));
        }
        Expr::Lam(_, b) => int_uses(b, sigs, ps, int),
        Expr::Let(_, r, b) => {
            int_uses(r, sigs, ps, int);
            int_uses(b, sigs, ps, int);
        }
        Expr::LetRec(bs, b) => {
            bs.iter().for_each(|(_, r)| int_uses(r, sigs, ps, int));
            int_uses(b, sigs, ps, int);
        }
        Expr::Case(s, _, alts) => {
            if alts.iter().any(|a| matches!(a.pat, Pat::Lit(Lit::Int(_)))) {
                mark(s, int);
            }
            int_uses(s, sigs, ps, int);
            alts.iter().for_each(|a| int_uses(&a.body, sigs, ps, int));
        }
        _ => {}
    }
}

/// Can the result of `e` be an `Int`? (Then, by typing, it always is.)
pub fn returns_int(e: &Expr, sigs: &[Option<Sig>], ps: &[VarId], int: &[bool]) -> bool {
    match e {
        Expr::Lit(Lit::Int(_)) => true,
        Expr::Var(v) => ps.iter().position(|p| p == v).is_some_and(|i| int[i]),
        Expr::App(h, args) => match &**h {
            Expr::Builtin(b) => int_result(*b) && args.len() == b.arity() as usize,
            Expr::Global(g) => sigs[*g as usize].as_ref().is_some_and(|s| s.ret_int && args.len() == s.params.len()),
            _ => false,
        },
        Expr::Let(_, _, b) | Expr::LetRec(_, b) => returns_int(b, sigs, ps, int),
        Expr::Case(_, _, alts) => alts.iter().any(|a| returns_int(&a.body, sigs, ps, int)),
        _ => false,
    }
}
