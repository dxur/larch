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
use crate::mir::{Mir, Stmt};

#[derive(Clone, Debug, PartialEq)]
pub struct Sig {
    pub params: Vec<VarId>,
    pub strict: Vec<bool>,
    /// Every call passes this argument evaluated (it is a value or cheap to
    /// compute, see [`cheap`]), so it is passed evaluated even if the body
    /// may not demand it.
    pub eval: Vec<bool>,
    pub int: Vec<bool>,
    pub ret_int: bool,
}

impl Sig {
    pub fn unboxed(&self, i: usize) -> bool {
        self.evaluated(i) && self.int[i]
    }

    /// Passed already evaluated.
    pub fn evaluated(&self, i: usize) -> bool {
        self.strict[i] || self.eval[i]
    }
}

/// Builtins that evaluate all their arguments.
fn strict_builtin(b: Builtin) -> bool {
    use Builtin::*;
    matches!(
        b,
        IntegerToInt
            | AddInt
            | SubInt
            | MulInt
            | QuotInt
            | RemInt
            | NegateInt
            | EqInt
            | LtInt
            | LeInt
            | ShowInt
            | EqChar
            | LtChar
            | OrdChar
            | ChrInt
            | ArrNew
            | ArrLen
            | ArrAt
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
    matches!(b, IntegerToInt | AddInt | SubInt | MulInt | QuotInt | RemInt | NegateInt | OrdChar | ArrLen)
}

/// Which arguments of a builtin are `Int`s.
fn int_arg(b: Builtin, i: usize) -> bool {
    match b {
        Builtin::ArrNew => true,
        Builtin::ArrAt => i == 1,
        b => int_args(b),
    }
}

fn diverges(b: Builtin) -> bool {
    matches!(b, Builtin::Panic | Builtin::RuntimeError)
}

pub fn strictness(p: &Program, arity: &[Option<usize>]) -> Vec<Option<Sig>> {
    let mut sigs: Vec<Option<Sig>> = p
        .globals
        .iter()
        .zip(arity)
        .map(|(g, a)| match (&g.body, a) {
            (Expr::Lam(ps, _), Some(n)) => {
                Some(Sig { params: ps[..*n].to_vec(), strict: vec![true; *n], eval: vec![false; *n], int: vec![false; *n], ret_int: false })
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
            let new = Sig { params: sig.params.clone(), strict, eval: sig.eval.clone(), int, ret_int };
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
pub fn demand(e: &Expr, sigs: &[Option<Sig>]) -> Option<HashSet<VarId>> {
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
                } else if *b == Builtin::ArrPush {
                    // The buffer, not the element.
                    demand(&args[0], sigs)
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
                Expr::Builtin(b) => args.iter().enumerate().filter(|(i, _)| int_arg(*b, *i)).for_each(|(_, a)| mark(a, int)),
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

// Evaluated values ------------------------------------------------------------
//
// Laziness costs a heap thunk per argument. Most of them are not needed: an
// argument that is cheap and safe to compute (arithmetic on values already
// evaluated) can be computed where it is passed, and a parameter that every
// call passes evaluated is then a plain machine value in the callee, even if
// the callee does not always demand it. The same holds for the states of the
// unrolled program, whose parameters are the loop variables.

/// What the code generator may assume about evaluation.
pub struct Analysis {
    pub sigs: Vec<Option<Sig>>,
    /// Per state of the unrolled program: parameters that arrive evaluated.
    pub state_eval: Vec<Vec<bool>>,
    /// Per state: parameters evaluated before its first effect.
    pub state_strict: Vec<Vec<bool>>,
}

/// Computing `e` now (instead of building a thunk) is safe and O(1): total
/// arithmetic and comparisons over evaluated variables. `ev` tells which
/// variables are evaluated, `nz` which are known not to be zero (divisors).
pub fn cheap(e: &Expr, ev: &dyn Fn(VarId) -> bool, nz: &dyn Fn(VarId) -> bool) -> bool {
    use Builtin::*;
    match e {
        Expr::Lit(Lit::Int(_) | Lit::Char(_)) => true,
        Expr::Var(v) => ev(*v),
        Expr::App(h, xs) => match **h {
            Expr::Builtin(b) if xs.len() == b.arity() as usize => match b {
                AddInt | SubInt | MulInt | NegateInt | EqInt | LtInt | LeInt | EqChar | LtChar | OrdChar | ArrLen => xs.iter().all(|x| cheap(x, ev, nz)),
                QuotInt | RemInt => {
                    cheap(&xs[0], ev, nz)
                        && match &xs[1] {
                            Expr::Lit(Lit::Int(n)) => *n != 0,
                            Expr::Var(v) => ev(*v) && nz(*v),
                            _ => false,
                        }
                }
                _ => false,
            },
            _ => false,
        },
        _ => false,
    }
}

/// `e` can be passed evaluated: it is a value already, or [`cheap`].
pub fn whnf_now(p: &Program, arity: &[Option<usize>], e: &Expr, ev: &dyn Fn(VarId) -> bool, nz: &dyn Fn(VarId) -> bool) -> bool {
    match e {
        Expr::Lit(_) | Expr::Con(_) | Expr::Lam(..) | Expr::Builtin(_) => true,
        Expr::Global(g) => arity[*g as usize].is_some(),
        Expr::App(h, xs) if matches!(**h, Expr::Con(c) if p.cons[c as usize].arity as usize == xs.len()) => true,
        _ => cheap(e, ev, nz),
    }
}

/// The variable a branch proves non-zero: the `False` side of `v == 0`.
pub fn nonzero(p: &Program, s: &Expr, pat: &Pat, alts: &[Pat]) -> Option<VarId> {
    let Expr::App(h, xs) = s else { return None };
    if !matches!(**h, Expr::Builtin(Builtin::EqInt)) || xs.len() != 2 {
        return None;
    }
    let v = match (&xs[0], &xs[1]) {
        (Expr::Var(v), Expr::Lit(Lit::Int(0))) | (Expr::Lit(Lit::Int(0)), Expr::Var(v)) => *v,
        _ => return None,
    };
    let (t, f) = (p.wired.true_, p.wired.false_);
    let false_side = match pat {
        Pat::Con(c) => *c == f,
        Pat::Default => alts.iter().any(|a| matches!(a, Pat::Con(c) if *c == t)),
        Pat::Lit(_) => false,
    };
    false_side.then_some(v)
}

pub fn analyze(p: &Program, arity: &[Option<usize>], m: &Mir) -> Analysis {
    let mut sigs = strictness(p, arity);
    // A function used as a value is called through its wrapper, by callers
    // that pass anything: only directly called functions get `eval`.
    let mut escapes = vec![false; p.globals.len()];
    for g in &p.globals {
        mark_escapes(&g.body, arity, &mut escapes);
    }
    for st in &m.states {
        st.body.exprs(&mut |e| mark_escapes(e, arity, &mut escapes));
    }
    for (g, sig) in sigs.iter_mut().enumerate() {
        if let Some(sig) = sig {
            sig.eval = vec![!escapes[g]; sig.params.len()];
        }
    }
    let state_strict = state_strictness(m, &sigs);
    let mut state_eval: Vec<Vec<bool>> = m.states.iter().map(|s| vec![true; s.params.len()]).collect();
    loop {
        let mut cx = Cx { p, arity, ev: HashSet::new(), nz: Vec::new(), changed: false };
        for (g, gl) in p.globals.iter().enumerate() {
            cx.ev.clear();
            let body = match (&gl.body, &sigs[g]) {
                (Expr::Lam(ps, b), Some(sig)) if ps.len() == sig.params.len() => {
                    for (i, v) in sig.params.iter().enumerate() {
                        if sig.evaluated(i) {
                            cx.ev.insert(*v);
                        }
                    }
                    &**b
                }
                (b, _) => b,
            };
            cx.expr(body, &mut sigs);
        }
        for (t, st) in m.states.iter().enumerate() {
            cx.ev.clear();
            for (i, v) in st.params.iter().enumerate() {
                if state_strict[t][i] || state_eval[t][i] {
                    cx.ev.insert(*v);
                }
            }
            cx.stmt(&st.body, &mut sigs, &state_strict, &mut state_eval);
        }
        if !cx.changed {
            break;
        }
    }
    for (e, s) in state_eval.iter_mut().zip(&state_strict) {
        for (e, s) in e.iter_mut().zip(s) {
            *e |= *s;
        }
    }
    if std::env::var_os("LHC_EVAL_DEBUG").is_some() {
        for (t, (e, s)) in state_eval.iter().zip(&state_strict).enumerate() {
            eprintln!("state {t}: eval {e:?} strict {s:?}");
        }
    }
    Analysis { sigs, state_eval, state_strict }
}

fn mark_escapes(e: &Expr, arity: &[Option<usize>], out: &mut [bool]) {
    match e {
        Expr::Global(g) => out[*g as usize] = true,
        Expr::App(h, xs) => {
            match **h {
                Expr::Global(g) if arity[g as usize].is_some_and(|n| xs.len() >= n) => {}
                _ => mark_escapes(h, arity, out),
            }
            xs.iter().for_each(|x| mark_escapes(x, arity, out));
        }
        Expr::Lam(_, b) => mark_escapes(b, arity, out),
        Expr::Let(_, r, b) => {
            mark_escapes(r, arity, out);
            mark_escapes(b, arity, out);
        }
        Expr::LetRec(bs, b) => {
            bs.iter().for_each(|(_, r)| mark_escapes(r, arity, out));
            mark_escapes(b, arity, out);
        }
        Expr::Case(s, _, alts) => {
            mark_escapes(s, arity, out);
            alts.iter().for_each(|a| mark_escapes(&a.body, arity, out));
        }
        _ => {}
    }
}

struct Cx<'a> {
    p: &'a Program,
    arity: &'a [Option<usize>],
    ev: HashSet<VarId>,
    nz: Vec<VarId>,
    changed: bool,
}

impl Cx<'_> {
    fn whnf(&self, e: &Expr) -> bool {
        whnf_now(self.p, self.arity, e, &|v| self.ev.contains(&v), &|v| self.nz.contains(&v))
    }

    fn expr(&mut self, e: &Expr, sigs: &mut [Option<Sig>]) {
        match e {
            Expr::App(h, xs) => {
                if let Expr::Global(g) = **h {
                    if let Some(sig) = &sigs[g as usize] {
                        if xs.len() >= sig.params.len() {
                            let bad: Vec<usize> = (0..sig.params.len()).filter(|&i| !sig.strict[i] && sig.eval[i] && !self.whnf(&xs[i])).collect();
                            if !bad.is_empty() {
                                let sig = sigs[g as usize].as_mut().unwrap();
                                bad.into_iter().for_each(|i| sig.eval[i] = false);
                                self.changed = true;
                            }
                        }
                    }
                }
                self.expr(h, sigs);
                xs.iter().for_each(|x| self.expr(x, sigs));
            }
            Expr::Lam(_, b) => self.expr(b, sigs),
            Expr::Let(x, r, b) => {
                self.expr(r, sigs);
                // Computed now when cheap or demanded (see codegen's `bind_let`).
                let w = self.whnf(r) || demand(b, sigs).is_some_and(|d| d.contains(x));
                if w {
                    self.ev.insert(*x);
                }
                self.expr(b, sigs);
                self.ev.remove(x);
            }
            Expr::LetRec(bs, b) => {
                bs.iter().for_each(|(_, r)| self.expr(r, sigs));
                self.expr(b, sigs);
            }
            Expr::Case(s, b, alts) => {
                self.expr(s, sigs);
                self.ev.insert(*b);
                let pats: Vec<Pat> = alts.iter().map(|a| a.pat.clone()).collect();
                for a in alts {
                    let nz = nonzero(self.p, s, &a.pat, &pats);
                    self.nz.extend(nz);
                    self.expr(&a.body, sigs);
                    if nz.is_some() {
                        self.nz.pop();
                    }
                }
            }
            _ => {}
        }
    }

    fn stmt(&mut self, s: &Stmt, sigs: &mut [Option<Sig>], strict: &[Vec<bool>], eval: &mut [Vec<bool>]) {
        match s {
            Stmt::Let(x, e, n) => {
                self.expr(e, sigs);
                let w = self.whnf(e) || stmt_demand(n, sigs, strict).contains(x);
                if w {
                    self.ev.insert(*x);
                }
                self.stmt(n, sigs, strict, eval);
                self.ev.remove(x);
            }
            Stmt::LetRec(bs, n) => {
                bs.iter().for_each(|(_, r)| self.expr(r, sigs));
                self.stmt(n, sigs, strict, eval);
            }
            Stmt::Effect { result, args, next, .. } => {
                args.iter().for_each(|a| self.expr(a, sigs));
                self.ev.insert(*result);
                self.stmt(next, sigs, strict, eval);
            }
            Stmt::EffectDyn { result, prim, next } => {
                self.expr(prim, sigs);
                self.ev.insert(*result);
                self.stmt(next, sigs, strict, eval);
            }
            Stmt::Case(e, b, alts) => {
                self.expr(e, sigs);
                self.ev.insert(*b);
                let pats: Vec<Pat> = alts.iter().map(|a| a.pat.clone()).collect();
                for a in alts {
                    let nz = nonzero(self.p, e, &a.pat, &pats);
                    self.nz.extend(nz);
                    self.stmt(&a.body, sigs, strict, eval);
                    if nz.is_some() {
                        self.nz.pop();
                    }
                }
            }
            Stmt::Jump(t, xs) => {
                let t = *t as usize;
                for (i, x) in xs.iter().enumerate() {
                    self.expr(x, sigs);
                    if !strict[t][i] && eval[t][i] && !self.whnf(x) {
                        eval[t][i] = false;
                        self.changed = true;
                    }
                }
            }
            Stmt::Return(e) | Stmt::Residual(e) => self.expr(e, sigs),
        }
    }
}

/// Parameters of each state that it evaluates before its first effect: the
/// jump may as well evaluate them (nothing observable happens in between).
fn state_strictness(m: &Mir, sigs: &[Option<Sig>]) -> Vec<Vec<bool>> {
    let mut strict: Vec<Vec<bool>> = m.states.iter().map(|s| vec![true; s.params.len()]).collect();
    loop {
        let mut changed = false;
        for (t, st) in m.states.iter().enumerate() {
            let d = stmt_demand(&st.body, sigs, &strict);
            for (i, v) in st.params.iter().enumerate() {
                if strict[t][i] && !d.contains(v) {
                    strict[t][i] = false;
                    changed = true;
                }
            }
        }
        if !changed {
            return strict;
        }
    }
}

/// Variables a statement evaluates before any effect (a primitive's arguments
/// are evaluated by the primitive, before it acts).
pub fn stmt_demand(s: &Stmt, sigs: &[Option<Sig>], strict: &[Vec<bool>]) -> HashSet<VarId> {
    let ex = |e: &Expr| demand(e, sigs).unwrap_or_default();
    match s {
        Stmt::Let(x, e, n) => {
            let mut d = stmt_demand(n, sigs, strict);
            if d.contains(x) {
                d.extend(ex(e));
            }
            d
        }
        Stmt::LetRec(_, n) => stmt_demand(n, sigs, strict),
        Stmt::Effect { args, .. } => args.iter().flat_map(ex).collect(),
        Stmt::EffectDyn { prim, .. } => ex(prim),
        Stmt::Case(e, _, alts) => {
            let mut d = ex(e);
            let mut inter: Option<HashSet<VarId>> = None;
            for a in alts {
                let da = stmt_demand(&a.body, sigs, strict);
                inter = Some(match inter {
                    None => da,
                    Some(i) => i.intersection(&da).copied().collect(),
                });
            }
            d.extend(inter.unwrap_or_default());
            d
        }
        Stmt::Jump(t, xs) => xs.iter().zip(&strict[*t as usize]).filter(|(_, s)| **s).flat_map(|(x, _)| ex(x)).collect(),
        Stmt::Return(_) | Stmt::Residual(_) => HashSet::new(),
    }
}
