//! The simplifier: makes a program's structure visible.
//!
//! Everything is pure, so these rewrites are always valid; laziness only
//! constrains *sharing* (never duplicate work that a thunk would share).
//!
//! * inlining: small non-recursive functions, single-use lets, atoms
//! * beta reduction
//! * case of known constructor / literal (selectors on known dictionaries,
//!   `ifThenElse` on folded comparisons, ...)
//! * constant folding of builtins
//! * one-step unrolling of recursive functions applied to a known constructor
//!   (`>>=` on a known `Do`/`Done` disappears, exposing the step chain)
//! * dead code elimination

use std::collections::{HashMap, HashSet};

use crate::builtins::Builtin;
use crate::core::*;

/// Functions up to this size are inlined at call sites.
const INLINE_SIZE: usize = 60;
const ROUNDS: usize = 12;
/// Unrollings of recursive functions per global per round.
const UNROLL_BUDGET: usize = 200;

#[derive(Clone)]
enum GInfo {
    Opaque,
    /// The global is an atom (another global, a constructor, ...).
    Alias(Expr),
    /// A saturated constructor of atoms (dictionaries, constant data).
    Known(ConId, Vec<Expr>),
    /// A small function: inline at call sites. `consumed[i]`: the function
    /// takes parameter i apart and does not pass it on unchanged to itself,
    /// so unrolling one step on a known argument there makes progress.
    Unfold { recursive: bool, consumed: Vec<bool> },
}

#[derive(Clone, Copy, PartialEq, Debug)]
enum Occ {
    /// Used once, not under a lambda: inlining it cannot duplicate work.
    Once,
    Many,
}

enum KnownValue {
    Con(ConId, Vec<Expr>),
    Lit(Lit),
    /// A function value (lambda, partial application): only `_` can match.
    Fun,
}

/// What the simplifier knows about globals (fixed while driving).
pub struct Info {
    g: Vec<GInfo>,
}

pub fn info(p: &Program) -> Info {
    Info { g: global_info(p, &recursive_globals(p)) }
}

/// Simplify one expression in the context of the program's globals.
pub fn simplify_expr(p: &mut Program, info: &Info, mut e: Expr) -> Expr {
    for _ in 0..4 {
        let Program { globals, cons, wired, vars } = p;
        let mut s = Simp {
            globals,
            cons,
            wired,
            info: &info.g,
            vars,
            me: GlobalId::MAX,
            occ: occurrences(&e),
            subst: HashMap::new(),
            once: HashMap::new(),
            unfold: HashMap::new(),
            known: HashMap::new(),
            budget: UNROLL_BUDGET,
            changed: false,
        };
        e = s.expr(e);
        if !s.changed {
            break;
        }
    }
    e
}

pub fn simplify(p: &mut Program) {
    for _ in 0..ROUNDS {
        let rec = recursive_globals(p);
        let info = global_info(p, &rec);
        let mut changed = false;
        for i in 0..p.globals.len() {
            let body = std::mem::replace(&mut p.globals[i].body, Expr::Erased);
            let mut s = Simp {
                globals: &p.globals,
                cons: &p.cons,
                wired: &p.wired,
                info: &info,
                vars: &mut p.vars,
                me: i as GlobalId,
                occ: occurrences(&body),
                subst: HashMap::new(),
                once: HashMap::new(),
                unfold: HashMap::new(),
                known: HashMap::new(),
                budget: UNROLL_BUDGET,
                changed: false,
            };
            let body = s.expr(body);
            changed |= s.changed;
            p.globals[i].body = body;
        }
        if !changed {
            break;
        }
    }
}

fn global_info(p: &Program, rec: &HashSet<GlobalId>) -> Vec<GInfo> {
    p.globals
        .iter()
        .enumerate()
        .map(|(i, g)| match &g.body {
            _ if g.spec.is_some() => GInfo::Opaque,
            Expr::Global(j) if *j as usize == i => GInfo::Opaque,
            e if e.is_atom() => GInfo::Alias(e.clone()),
            Expr::App(f, args) => match **f {
                Expr::Con(c) if p.cons[c as usize].arity as usize == args.len() && args.iter().all(Expr::is_atom) => {
                    GInfo::Known(c, args.clone())
                }
                _ => GInfo::Opaque,
            },
            e @ Expr::Lam(ps, b) if e.size() <= INLINE_SIZE => {
                GInfo::Unfold { recursive: rec.contains(&(i as GlobalId)), consumed: consumed_params(i as GlobalId, ps, b, rec) }
            }
            _ => GInfo::Opaque,
        })
        .collect()
}

///
/// A parameter handed unchanged to another recursive global counts as passed
/// on too: that global may lead back here (a class's instance function and
/// its methods), with the same argument, so unrolling would not shrink it.
pub(crate) fn consumed_params(me: GlobalId, ps: &[VarId], body: &Expr, rec: &HashSet<GlobalId>) -> Vec<bool> {
    struct Cx<'a> {
        me: GlobalId,
        ps: &'a [VarId],
        rec: &'a HashSet<GlobalId>,
        scrut: Vec<bool>,
        pass: Vec<bool>,
    }
    fn go(e: &Expr, cx: &mut Cx) {
        match e {
            Expr::App(f, args) => {
                match **f {
                    Expr::Global(g) if g == cx.me => {
                        for (i, a) in args.iter().enumerate() {
                            if i < cx.ps.len() && matches!(a, Expr::Var(v) if *v == cx.ps[i]) {
                                cx.pass[i] = true;
                            }
                        }
                    }
                    Expr::Global(g) if cx.rec.contains(&g) => {
                        for a in args {
                            if let Expr::Var(v) = a {
                                if let Some(i) = cx.ps.iter().position(|p| p == v) {
                                    cx.pass[i] = true;
                                }
                            }
                        }
                    }
                    _ => {}
                }
                go(f, cx);
                args.iter().for_each(|a| go(a, cx));
            }
            Expr::Lam(_, b) => go(b, cx),
            Expr::Let(_, r, b) => {
                go(r, cx);
                go(b, cx);
            }
            Expr::LetRec(bs, b) => {
                bs.iter().for_each(|(_, r)| go(r, cx));
                go(b, cx);
            }
            Expr::Case(s, _, alts) => {
                if let Expr::Var(v) = **s {
                    if let Some(i) = cx.ps.iter().position(|p| *p == v) {
                        cx.scrut[i] = true;
                    }
                }
                go(s, cx);
                alts.iter().for_each(|a| go(&a.body, cx));
            }
            _ => {}
        }
    }
    let mut cx = Cx { me, ps, rec, scrut: vec![false; ps.len()], pass: vec![false; ps.len()] };
    go(body, &mut cx);
    let Cx { scrut, pass, .. } = cx;
    scrut.iter().zip(&pass).map(|(s, p)| *s && !*p).collect()
}

/// Globals that can reach themselves (Tarjan's SCCs over global references).
pub(crate) fn recursive_globals(p: &Program) -> HashSet<GlobalId> {
    let n = p.globals.len();
    let edges: Vec<Vec<GlobalId>> = p
        .globals
        .iter()
        .map(|g| {
            let mut v = Vec::new();
            g.body.globals(&mut v);
            v
        })
        .collect();
    struct T<'a> {
        edges: &'a [Vec<GlobalId>],
        index: Vec<Option<u32>>,
        low: Vec<u32>,
        on: Vec<bool>,
        stack: Vec<GlobalId>,
        next: u32,
        rec: HashSet<GlobalId>,
    }
    fn visit(t: &mut T, v: GlobalId) {
        let vi = v as usize;
        t.index[vi] = Some(t.next);
        t.low[vi] = t.next;
        t.next += 1;
        t.stack.push(v);
        t.on[vi] = true;
        for &w in &t.edges[vi] {
            let wi = w as usize;
            match t.index[wi] {
                None => {
                    visit(t, w);
                    t.low[vi] = t.low[vi].min(t.low[wi]);
                }
                Some(ix) if t.on[wi] => t.low[vi] = t.low[vi].min(ix),
                _ => {}
            }
        }
        if Some(t.low[vi]) == t.index[vi] {
            let mut scc = Vec::new();
            loop {
                let w = t.stack.pop().unwrap();
                t.on[w as usize] = false;
                scc.push(w);
                if w == v {
                    break;
                }
            }
            if scc.len() > 1 || t.edges[vi].contains(&v) {
                t.rec.extend(scc);
            }
        }
    }
    let mut t = T { edges: &edges, index: vec![None; n], low: vec![0; n], on: vec![false; n], stack: Vec::new(), next: 0, rec: HashSet::new() };
    for v in 0..n {
        if t.index[v].is_none() {
            visit(&mut t, v as GlobalId);
        }
    }
    t.rec
}

/// Occurrence analysis for the binders of one expression.
fn occurrences(e: &Expr) -> HashMap<VarId, Occ> {
    fn go(e: &Expr, depth: u32, at: &mut HashMap<VarId, u32>, out: &mut HashMap<VarId, Occ>) {
        match e {
            Expr::Var(v) => {
                let d = at.get(v).copied().unwrap_or(0);
                let occ = if out.contains_key(v) || depth > d { Occ::Many } else { Occ::Once };
                out.insert(*v, occ);
            }
            Expr::App(f, args) => {
                go(f, depth, at, out);
                args.iter().for_each(|a| go(a, depth, at, out));
            }
            Expr::Lam(ps, b) => {
                ps.iter().for_each(|p| {
                    at.insert(*p, depth + 1);
                });
                go(b, depth + 1, at, out);
            }
            Expr::Let(x, r, b) => {
                go(r, depth, at, out);
                at.insert(*x, depth);
                go(b, depth, at, out);
            }
            Expr::LetRec(bs, b) => {
                bs.iter().for_each(|(x, _)| {
                    at.insert(*x, depth);
                });
                // A recursive right-hand side may run under its own unfoldings.
                bs.iter().for_each(|(_, r)| go(r, depth + 1, at, out));
                go(b, depth, at, out);
            }
            Expr::Case(s, b, alts) => {
                go(s, depth, at, out);
                at.insert(*b, depth);
                for a in alts {
                    a.binds.iter().for_each(|v| {
                        at.insert(*v, depth);
                    });
                    go(&a.body, depth, at, out);
                }
            }
            _ => {}
        }
    }
    let mut out = HashMap::new();
    go(e, 0, &mut HashMap::new(), &mut out);
    out
}

struct Simp<'a> {
    globals: &'a [Global],
    cons: &'a [ConInfo],
    wired: &'a Wired,
    info: &'a [GInfo],
    vars: &'a mut Vec<String>,
    me: GlobalId,
    occ: HashMap<VarId, Occ>,
    /// Variables replaced by atoms.
    subst: HashMap<VarId, Expr>,
    /// Single-use lets waiting for their one occurrence.
    once: HashMap<VarId, Expr>,
    /// Let-bound small lambdas, inlined at call sites.
    unfold: HashMap<VarId, Expr>,
    /// Variables known to be a constructor of atoms.
    known: HashMap<VarId, (ConId, Vec<Expr>)>,
    budget: usize,
    changed: bool,
}

impl Simp<'_> {
    fn arity(&self, c: ConId) -> usize {
        self.cons[c as usize].arity as usize
    }

    fn fresh(&mut self, name: &str) -> VarId {
        fresh(self.vars, name)
    }

    fn expr(&mut self, e: Expr) -> Expr {
        match e {
            Expr::Var(v) => {
                if let Some(a) = self.subst.get(&v) {
                    return a.clone();
                }
                if let Some(rhs) = self.once.remove(&v) {
                    self.changed = true;
                    return self.expr(rhs);
                }
                Expr::Var(v)
            }
            Expr::Global(g) => match &self.info[g as usize] {
                GInfo::Alias(a) => {
                    self.changed = true;
                    a.clone()
                }
                _ => Expr::Global(g),
            },
            Expr::App(f, args) => {
                let args: Vec<Expr> = args.into_iter().map(|a| self.expr(a)).collect();
                let f = self.head(*f, &args);
                self.apply(f, args)
            }
            Expr::Lam(ps, b) => match self.expr(*b) {
                Expr::Lam(qs, b2) => {
                    self.changed = true;
                    Expr::Lam(ps.into_iter().chain(qs).collect(), b2)
                }
                b => Expr::Lam(ps, Box::new(b)),
            },
            Expr::Let(x, r, b) => self.let_(x, *r, *b),
            Expr::LetRec(bs, b) => {
                let bs: Vec<(VarId, Expr)> = bs.into_iter().map(|(x, r)| (x, self.expr(r))).collect();
                let b = self.expr(*b);
                if bs.iter().any(|(x, _)| b.occurs(*x)) {
                    Expr::LetRec(bs, Box::new(b))
                } else {
                    self.changed = true;
                    b
                }
            }
            Expr::Case(s, b, alts) => self.case(*s, b, alts),
            e => e,
        }
    }

    /// Simplify the function position of a call, unfolding it if worthwhile.
    fn head(&mut self, f: Expr, args: &[Expr]) -> Expr {
        match f {
            Expr::Var(v) if self.unfold.contains_key(&v) => {
                self.changed = true;
                clone_fresh(&self.unfold[&v], self.vars)
            }
            Expr::Global(g) if g != self.me => match self.info[g as usize] {
                GInfo::Unfold { recursive, ref consumed } => {
                    // Unroll a recursive function one step only when a known
                    // constructor sits where the function takes it apart.
                    let ok = !recursive
                        || (self.budget > 0
                            && !self.globals[g as usize].lifted
                            && args.iter().enumerate().any(|(i, a)| {
                                consumed.get(i).copied().unwrap_or(false) && matches!(self.known_value(a), Some(KnownValue::Con(..)))
                            }));
                    if !ok {
                        return Expr::Global(g);
                    }
                    if recursive {
                        self.budget -= 1;
                    }
                    self.changed = true;
                    clone_fresh(&self.globals[g as usize].body, self.vars)
                }
                _ => self.expr(Expr::Global(g)),
            },
            f => self.expr(f),
        }
    }

    /// Rebuild an application of simplified parts.
    fn apply(&mut self, f: Expr, args: Vec<Expr>) -> Expr {
        if args.is_empty() {
            return f;
        }
        match f {
            Expr::App(g, mut a0) => {
                self.changed = true;
                a0.extend(args);
                self.apply(*g, a0)
            }
            // (let x = r in f) args  ==>  let x = r in f args
            Expr::Let(x, r, b) => {
                self.changed = true;
                let body = self.apply(*b, args);
                Expr::Let(x, r, Box::new(body))
            }
            Expr::LetRec(bs, b) => {
                self.changed = true;
                let body = self.apply(*b, args);
                Expr::LetRec(bs, Box::new(body))
            }
            // (case s of p -> f) args  ==>  case s of p -> f args
            Expr::Case(scrut, b, alts) => {
                self.changed = true;
                let mut lets = Vec::new();
                let args: Vec<Expr> = args
                    .into_iter()
                    .map(|a| {
                        if a.is_atom() {
                            a
                        } else {
                            let v = self.fresh("arg");
                            lets.push((v, a));
                            Expr::Var(v)
                        }
                    })
                    .collect();
                let alts = alts
                    .into_iter()
                    .map(|a| {
                        let body = self.apply(a.body, args.clone());
                        Alt { pat: a.pat, binds: a.binds, body }
                    })
                    .collect();
                lets.into_iter().rev().fold(Expr::Case(scrut, b, alts), |acc, (v, r)| Expr::Let(v, Box::new(r), Box::new(acc)))
            }
            Expr::Lam(ps, body) => {
                self.changed = true;
                let n = ps.len().min(args.len());
                let mut ps = ps;
                let rest_ps = ps.split_off(n);
                let mut args = args;
                let rest_args = args.split_off(n);
                let mut body = if rest_ps.is_empty() { *body } else { Expr::Lam(rest_ps, body) };
                // Count the parameters and what the body binds (a fresh copy
                // has no counts yet). Not the body's other free variables:
                // bound outside, they may occur outside too, and counting
                // only here could make one look used once.
                let free: HashSet<VarId> = free_vars(&body).into_iter().collect();
                let occ = occurrences(&body);
                self.occ.extend(occ.into_iter().filter(|(v, _)| ps.contains(v) || !free.contains(v)));
                for (p, a) in ps.into_iter().zip(args).rev() {
                    body = Expr::Let(p, Box::new(a), Box::new(body));
                }
                let e = self.expr(body);
                self.apply(e, rest_args)
            }
            Expr::Builtin(b) if args.len() == b.arity() as usize => match self.fold(b, &args) {
                Some(e) => {
                    self.changed = true;
                    e
                }
                None => Expr::App(Box::new(Expr::Builtin(b)), args),
            },
            // 'a' : "bc"  ==>  "abc": keep string constants packed.
            Expr::Con(c) if c == self.wired.cons && args.len() == 2 => match self.pack(&args) {
                Some(e) => {
                    self.changed = true;
                    e
                }
                None => Expr::App(Box::new(Expr::Con(c)), args),
            },
            f => Expr::App(Box::new(f), args),
        }
    }

    fn pack(&self, args: &[Expr]) -> Option<Expr> {
        let ch = match self.con_app(&args[0]) {
            Some((c, f)) if c == self.wired.char_box => match f.as_slice() {
                [Expr::Lit(Lit::Char(ch))] => *ch,
                _ => return None,
            },
            _ => return None,
        };
        if (ch as u32) >= 128 {
            return None;
        }
        // 'c' : "s"  /  'c' : ("s" ++ rest)  /  'c' : rest
        let (bytes, rest) = match &args[1] {
            Expr::App(f, tail) => match (&**f, tail.as_slice()) {
                (Expr::Builtin(Builtin::UnpackCString), [Expr::Lit(Lit::Bytes(s))]) => (s.clone(), None),
                (Expr::Builtin(Builtin::UnpackAppendCString), [Expr::Lit(Lit::Bytes(s)), r]) => (s.clone(), Some(r.clone())),
                _ => (Default::default(), Some(args[1].clone())),
            },
            other => (Default::default(), Some(other.clone())),
        };
        let mut packed = vec![ch as u8];
        packed.extend_from_slice(&bytes);
        let lit = Expr::Lit(Lit::Bytes(packed.into()));
        Some(match rest {
            None => Expr::App(Box::new(Expr::Builtin(Builtin::UnpackCString)), vec![lit]),
            Some(r) => Expr::App(Box::new(Expr::Builtin(Builtin::UnpackAppendCString)), vec![lit, r]),
        })
    }

    fn let_(&mut self, x: VarId, rhs: Expr, body: Expr) -> Expr {
        // No entry means either dead or created by the simplifier after the
        // analysis ran; both take the general path (dead lets go below).
        match self.occ.get(&x).copied() {
            Some(Occ::Once) if !rhs.is_constant() => {
                self.changed = true;
                self.once.insert(x, rhs);
                let b = self.expr(body);
                self.once.remove(&x);
                b
            }
            _ => {
                let rhs = self.expr(rhs);
                if rhs.is_constant() {
                    self.changed = true;
                    self.subst.insert(x, rhs);
                    return self.expr(body);
                }
                if matches!(rhs, Expr::Lam(..)) && rhs.size() <= INLINE_SIZE {
                    self.unfold.insert(x, rhs.clone());
                }
                if let Some((c, args)) = self.con_app(&rhs) {
                    if args.iter().all(Expr::is_atom) {
                        self.known.insert(x, (c, args));
                    }
                }
                let body = self.expr(body);
                if body.occurs(x) {
                    Expr::Let(x, Box::new(rhs), Box::new(body))
                } else {
                    self.changed = true;
                    body
                }
            }
        }
    }

    fn con_app(&self, e: &Expr) -> Option<(ConId, Vec<Expr>)> {
        match e {
            Expr::Con(c) if self.arity(*c) == 0 => Some((*c, Vec::new())),
            Expr::App(f, args) => match **f {
                Expr::Con(c) if self.arity(c) == args.len() => Some((c, args.clone())),
                _ => None,
            },
            _ => None,
        }
    }

    fn known_value(&self, e: &Expr) -> Option<KnownValue> {
        if let Some((c, args)) = self.con_app(e) {
            return Some(KnownValue::Con(c, args));
        }
        match e {
            Expr::Lit(l) => Some(KnownValue::Lit(l.clone())),
            Expr::Lam(..) | Expr::Con(_) | Expr::Builtin(_) => Some(KnownValue::Fun),
            // A string literal being taken apart: its first character and
            // the rest of the literal.
            Expr::App(f, args) if matches!(**f, Expr::Builtin(Builtin::UnpackCString | Builtin::UnpackCStringUtf8)) && args.len() == 1 => {
                let Expr::Lit(Lit::Bytes(bytes)) = &args[0] else { return None };
                let w = self.wired;
                if bytes.is_empty() {
                    return Some(KnownValue::Con(w.nil, Vec::new()));
                }
                let (c, len) = if matches!(**f, Expr::Builtin(Builtin::UnpackCString)) {
                    (bytes[0] as char, 1)
                } else {
                    let s = String::from_utf8_lossy(&bytes[..bytes.len().min(4)]).into_owned();
                    let c = s.chars().next()?;
                    (c, c.len_utf8().min(bytes.len()))
                };
                let head = Expr::App(Box::new(Expr::Con(w.char_box)), vec![Expr::Lit(Lit::Char(c))]);
                let rest = Expr::App(f.clone(), vec![Expr::Lit(Lit::Bytes(bytes[len..].into()))]);
                Some(KnownValue::Con(w.cons, vec![head, rest]))
            }
            // "s" ++ rest, being taken apart.
            Expr::App(f, args) if matches!(**f, Expr::Builtin(Builtin::UnpackAppendCString)) && args.len() == 2 => {
                let Expr::Lit(Lit::Bytes(bytes)) = &args[0] else { return None };
                let w = self.wired;
                if bytes.is_empty() {
                    return self.known_value(&args[1]);
                }
                let head = Expr::App(Box::new(Expr::Con(w.char_box)), vec![Expr::Lit(Lit::Char(bytes[0] as char))]);
                let rest = Expr::App(f.clone(), vec![Expr::Lit(Lit::Bytes(bytes[1..].into())), args[1].clone()]);
                Some(KnownValue::Con(w.cons, vec![head, rest]))
            }
            Expr::App(f, args) => match **f {
                Expr::Con(c) if args.len() < self.arity(c) => Some(KnownValue::Fun),
                Expr::Builtin(b) if args.len() < b.arity() as usize => Some(KnownValue::Fun),
                _ => None,
            },
            Expr::Var(v) => match self.known.get(v) {
                Some((c, args)) => Some(KnownValue::Con(*c, args.clone())),
                None if self.unfold.contains_key(v) => Some(KnownValue::Fun),
                None => None,
            },
            Expr::Global(g) => match &self.info[*g as usize] {
                GInfo::Known(c, args) => Some(KnownValue::Con(*c, args.clone())),
                GInfo::Unfold { .. } => Some(KnownValue::Fun),
                _ => None,
            },
            _ => None,
        }
    }

    fn case(&mut self, scrut: Expr, b: VarId, alts: Vec<Alt>) -> Expr {
        let scrut = self.expr(scrut);
        match self.known_value(&scrut) {
            Some(KnownValue::Con(c, fields)) => {
                let Some(i) = alts.iter().position(|a| a.pat == Pat::Con(c)).or_else(|| alts.iter().position(|a| a.pat == Pat::Default))
                else {
                    return self.unknown_case(scrut, b, alts);
                };
                self.changed = true;
                let alt = alts.into_iter().nth(i).unwrap();
                // Name non-trivial fields so they stay shared.
                let mut lets = Vec::new();
                let atoms: Vec<Expr> = fields
                    .into_iter()
                    .map(|f| {
                        if f.is_atom() {
                            f
                        } else {
                            let v = self.fresh("fld");
                            lets.push((v, f));
                            Expr::Var(v)
                        }
                    })
                    .collect();
                let mut body = alt.body;
                if alt.pat == Pat::Con(c) {
                    for (v, a) in alt.binds.iter().zip(&atoms).rev() {
                        body = Expr::Let(*v, Box::new(a.clone()), Box::new(body));
                    }
                }
                let value = if atoms.is_empty() { Expr::Con(c) } else { Expr::App(Box::new(Expr::Con(c)), atoms) };
                body = Expr::Let(b, Box::new(value), Box::new(body));
                for (v, f) in lets.into_iter().rev() {
                    body = Expr::Let(v, Box::new(f), Box::new(body));
                }
                self.expr(body)
            }
            Some(KnownValue::Lit(l)) => {
                let Some(i) = alts.iter().position(|a| a.pat == Pat::Lit(l.clone())).or_else(|| alts.iter().position(|a| a.pat == Pat::Default))
                else {
                    return self.unknown_case(scrut, b, alts);
                };
                self.changed = true;
                let alt = alts.into_iter().nth(i).unwrap();
                self.expr(Expr::Let(b, Box::new(Expr::Lit(l)), Box::new(alt.body)))
            }
            Some(KnownValue::Fun) if alts.len() == 1 && alts[0].pat == Pat::Default => {
                // Forcing a function value does nothing.
                self.changed = true;
                let alt = alts.into_iter().next().unwrap();
                self.expr(Expr::Let(b, Box::new(scrut), Box::new(alt.body)))
            }
            _ => self.unknown_case(scrut, b, alts),
        }
    }

    fn unknown_case(&mut self, scrut: Expr, b: VarId, alts: Vec<Alt>) -> Expr {
        let scrut_var = match scrut {
            Expr::Var(v) => Some(v),
            _ => None,
        };
        let alts = alts
            .into_iter()
            .map(|a| {
                // Inside an alternative we know what the scrutinee is.
                if let Pat::Con(c) = a.pat {
                    let fields: Vec<Expr> = a.binds.iter().map(|v| Expr::Var(*v)).collect();
                    if fields.len() == self.arity(c) {
                        self.known.insert(b, (c, fields.clone()));
                        if let Some(v) = scrut_var {
                            self.known.insert(v, (c, fields));
                        }
                    }
                }
                let body = self.expr(a.body);
                self.known.remove(&b);
                if let Some(v) = scrut_var {
                    self.known.remove(&v);
                }
                Alt { pat: a.pat, binds: a.binds, body }
            })
            .collect();
        Expr::Case(Box::new(scrut), b, alts)
    }

    fn fold(&self, b: Builtin, args: &[Expr]) -> Option<Expr> {
        fold(self.wired, b, args)
    }
}

/// Constant folding of a builtin applied to known arguments.
pub fn fold(w: &Wired, b: Builtin, args: &[Expr]) -> Option<Expr> {
    use Builtin::*;
    let int = |e: &Expr| match e {
        Expr::Lit(Lit::Int(i)) => Some(*i),
        _ => None,
    };
    let chr = |e: &Expr| match con_app(e) {
        Some((c, f)) if c == w.char_box => match f.as_slice() {
            [Expr::Lit(Lit::Char(ch))] => Some(*ch),
            _ => None,
        },
        _ => None,
    };
    let boolean = |v: bool| Expr::Con(if v { w.true_ } else { w.false_ });
    Some(match b {
        IntegerToInt => match con_app(&args[0]) {
            Some((c, f)) if c == w.integer_small => Expr::Lit(Lit::Int(int(f.first()?)?)),
            _ => return None,
        },
        AddInt => Expr::Lit(Lit::Int(int(&args[0])?.wrapping_add(int(&args[1])?))),
        SubInt => Expr::Lit(Lit::Int(int(&args[0])?.wrapping_sub(int(&args[1])?))),
        MulInt => Expr::Lit(Lit::Int(int(&args[0])?.wrapping_mul(int(&args[1])?))),
        QuotInt if int(&args[1])? != 0 => Expr::Lit(Lit::Int(int(&args[0])?.wrapping_div(int(&args[1])?))),
        RemInt if int(&args[1])? != 0 => Expr::Lit(Lit::Int(int(&args[0])?.wrapping_rem(int(&args[1])?))),
        NegateInt => Expr::Lit(Lit::Int(int(&args[0])?.wrapping_neg())),
        EqInt => boolean(int(&args[0])? == int(&args[1])?),
        LtInt => boolean(int(&args[0])? < int(&args[1])?),
        LeInt => boolean(int(&args[0])? <= int(&args[1])?),
        EqChar => boolean(chr(&args[0])? == chr(&args[1])?),
        LtChar => boolean(chr(&args[0])? < chr(&args[1])?),
        OrdChar => Expr::Lit(Lit::Int(chr(&args[0])? as i64)),
        // "a" ++ ("b" ++ r)  ==>  "ab" ++ r ;  "a" ++ "b"  ==>  "ab" ;  "" ++ r  ==>  r
        UnpackAppendCString => {
            let Expr::Lit(Lit::Bytes(s1)) = &args[0] else { return None };
            if s1.is_empty() {
                return Some(args[1].clone());
            }
            let Expr::App(f, tail) = &args[1] else { return None };
            let cat = |s2: &[u8]| Expr::Lit(Lit::Bytes([&s1[..], s2].concat().into()));
            match (&**f, tail.as_slice()) {
                (Expr::Builtin(UnpackCString), [Expr::Lit(Lit::Bytes(s2))]) => Expr::App(f.clone(), vec![cat(s2)]),
                (Expr::Builtin(UnpackAppendCString), [Expr::Lit(Lit::Bytes(s2)), r]) => Expr::App(f.clone(), vec![cat(s2), r.clone()]),
                _ => return None,
            }
        }
        _ => return None,
    })
}

/// A constructor applied to its fields, syntactically (arity not checked).
fn con_app(e: &Expr) -> Option<(ConId, Vec<Expr>)> {
    match e {
        Expr::Con(c) => Some((*c, Vec::new())),
        Expr::App(f, args) => match **f {
            Expr::Con(c) => Some((c, args.clone())),
            _ => None,
        },
        _ => None,
    }
}
