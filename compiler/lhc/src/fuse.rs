//! Fusion: compositions of recursive functions become single loops.
//!
//! The same technique as the unroller, applied to pure code: where a
//! consumer takes apart the result of a producer (`sumList (map f (upto a
//! b))`), the composition is *driven* — calls unfolded, case-of-case,
//! case-of-known-constructor — and every configuration seen before is folded
//! into a call to a new recursive function. The intermediate structure is
//! never built.
//!
//! A configuration is a call tree: a function applied to arguments, where an
//! argument the function takes apart may itself be a call to a producer. A
//! producer is only unfolded when its recursion is guarded by a constructor
//! (`x : f xs`), so each unfolding exposes a constructor or ends. Other
//! arguments are holes: closed functions and constants are part of the
//! configuration (so they get inlined); the rest become parameters of the new
//! function. Everything is pure, so these rewrites are valid; values are only
//! substituted where that cannot duplicate work.

use std::collections::HashMap;

use crate::core::*;
use crate::ir;
use crate::simplify::consumed_params;

/// New functions per fusion site, and driving depth: past these, give up on
/// the site and leave it as it was.
const MAX_FUNS: usize = 24;
const MAX_DEPTH: usize = 400;
/// Driving steps per site: case alternatives multiply the work, which the
/// depth bound alone does not catch.
const MAX_STEPS: usize = 20_000;
/// Case-of-case duplicates the outer alternatives; only when they are small.
const MAX_DUP: usize = 400;

pub fn fuse(p: &mut Program) -> usize {
    let arity: Vec<Option<usize>> = p.globals.iter().map(|g| if let Expr::Lam(ps, _) = &g.body { Some(ps.len()) } else { None }).collect();
    let sigs = crate::strict::strictness(p, &arity);
    let rec = crate::simplify::recursive_globals(p);
    let info: Vec<Option<Fun>> = p
        .globals
        .iter()
        .enumerate()
        .map(|(i, g)| match &g.body {
            Expr::Lam(ps, b) => Some(Fun {
                strict: sigs[i].as_ref().map_or(vec![false; ps.len()], |s| s.strict.clone()),
                params: ps.clone(),
                body: (**b).clone(),
                consumed: consumed_params(i as GlobalId, ps, b, &rec),
                // A builtin's specification is unfolded like a producer.
                guarded: p.globals[i].spec.is_some() || guarded(i as GlobalId, b, false),
            }),
            _ => None,
        })
        .collect();
    let mut fz = Fuser {
        info,
        names: p.globals.iter().map(|g| g.name.clone()).collect(),
        vars: std::mem::take(&mut p.vars),
        new: Vec::new(),
        memo: HashMap::new(),
        base: p.globals.len(),
        depth: 0,
        cons: p.cons.clone(),
        specs: p.globals.iter().enumerate().filter(|(_, g)| g.spec.is_some()).map(|(i, _)| i as GlobalId).collect(),
        char_box: p.wired.char_box,
        wired: p.wired.clone(),
        cons_con: p.wired.cons,
        site_funs: 0,
        site_steps: 0,
        driving: Vec::new(),
        fused: 0,
    };
    for g in 0..p.globals.len() {
        let mut body = std::mem::replace(&mut p.globals[g].body, Expr::Erased);
        fz.walk(&mut body);
        p.globals[g].body = body;
    }
    p.globals.extend(fz.new);
    p.vars = fz.vars;
    fz.fused
}

struct Fun {
    params: Vec<VarId>,
    /// Evaluating a call evaluates this argument (`strict.rs`).
    strict: Vec<bool>,
    body: Expr,
    consumed: Vec<bool>,
    /// Every recursive call is inside a constructor's field.
    guarded: bool,
}

#[derive(Clone)]
enum Tree {
    /// A call; `true` for a builtin's specification, which is unfolded
    /// below a consumer but never makes a fusion site by itself.
    Call(GlobalId, Vec<Tree>, bool),
    /// A string literal in front of a list: `unpackAppendCString# "lit" rest`.
    Lit(std::rc::Rc<[u8]>, Box<Tree>),
    Hole(Expr),
    /// A known value passed as an argument anyway: generalised, so a loop
    /// counter does not make a function per value.
    Dyn(Expr),
}

impl Tree {
    /// A producer call, possibly behind literals.
    fn produces(&self) -> bool {
        match self {
            Tree::Call(_, ks, spec) => !spec || ks.iter().any(Tree::produces),
            Tree::Lit(_, r) => r.produces(),
            Tree::Hole(_) | Tree::Dyn(_) => false,
        }
    }
}

/// `unpackAppendCString# "lit" rest` (one char per byte).
fn lit_append(e: &Expr) -> Option<(&std::rc::Rc<[u8]>, &Expr)> {
    match e {
        Expr::App(h, xs) => match (&**h, xs.as_slice()) {
            (Expr::Builtin(crate::builtins::Builtin::UnpackAppendCString), [Expr::Lit(Lit::Bytes(b)), rest]) => Some((b, rest)),
            _ => None,
        },
        _ => None,
    }
}

struct Abort;
type R<T> = Result<T, Abort>;

struct Fuser {
    info: Vec<Option<Fun>>,
    names: Vec<String>,
    vars: Vec<String>,
    new: Vec<Global>,
    memo: HashMap<String, GlobalId>,
    base: usize,
    depth: usize,
    cons: Vec<ConInfo>,
    /// Builtin specifications.
    specs: std::collections::HashSet<GlobalId>,
    char_box: ConId,
    wired: Wired,
    cons_con: ConId,
    site_funs: usize,
    site_steps: usize,
    /// Shape and key of the calls being driven, outermost first.
    driving: Vec<(String, String)>,
    fused: usize,
}

/// All calls to `g` in `e` are inside constructor fields.
fn guarded(g: GlobalId, e: &Expr, under_con: bool) -> bool {
    match e {
        Expr::Global(x) => *x != g || under_con,
        Expr::App(h, xs) => {
            let con = matches!(**h, Expr::Con(_));
            // A non-empty literal in front: the first cell is a constructor.
            let lit = matches!(lit_append(e), Some((b, _)) if !b.is_empty());
            guarded(g, h, under_con) && xs.iter().all(|x| guarded(g, x, under_con || con || lit))
        }
        Expr::Lam(_, b) => guarded(g, b, under_con),
        Expr::Let(_, r, b) => guarded(g, r, under_con) && guarded(g, b, under_con),
        Expr::LetRec(bs, b) => bs.iter().all(|(_, r)| guarded(g, r, under_con)) && guarded(g, b, under_con),
        Expr::Case(s, _, alts) => guarded(g, s, under_con) && alts.iter().all(|a| guarded(g, &a.body, under_con)),
        _ => true,
    }
}

/// Occurrences of `v` on one evaluation path of `e`: alternatives of a case
/// are exclusive, so the most in any one of them counts (substituting into
/// each alternative never duplicates work); under a lambda counts as many.
fn occurrences(e: &Expr, v: VarId) -> usize {
    match e {
        Expr::Var(x) => (*x == v) as usize,
        Expr::App(h, xs) => occurrences(h, v) + xs.iter().map(|x| occurrences(x, v)).sum::<usize>(),
        Expr::Lam(_, b) => {
            if b.occurs(v) {
                2
            } else {
                0
            }
        }
        Expr::Let(_, r, b) => occurrences(r, v) + occurrences(b, v),
        Expr::LetRec(bs, b) => bs.iter().map(|(_, r)| occurrences(r, v)).sum::<usize>() + occurrences(b, v),
        Expr::Case(s, _, alts) => occurrences(s, v) + alts.iter().map(|a| occurrences(&a.body, v)).max().unwrap_or(0),
        _ => 0,
    }
}

/// Replace `v` by `r` everywhere (a fresh copy of `r` per occurrence).
fn replace(e: &mut Expr, v: VarId, r: &Expr, vars: &mut Vec<String>, first: &mut bool) {
    match e {
        Expr::Var(x) if *x == v => {
            *e = if std::mem::take(first) { r.clone() } else { clone_fresh(r, vars) };
        }
        Expr::App(h, xs) => {
            replace(h, v, r, vars, first);
            xs.iter_mut().for_each(|x| replace(x, v, r, vars, first));
        }
        Expr::Lam(_, b) => replace(b, v, r, vars, first),
        Expr::Let(_, a, b) => {
            replace(a, v, r, vars, first);
            replace(b, v, r, vars, first);
        }
        Expr::LetRec(bs, b) => {
            bs.iter_mut().for_each(|(_, a)| replace(a, v, r, vars, first));
            replace(b, v, r, vars, first);
        }
        Expr::Case(s, _, alts) => {
            replace(s, v, r, vars, first);
            alts.iter_mut().for_each(|a| replace(&mut a.body, v, r, vars, first));
        }
        _ => {}
    }
}

fn is_value(e: &Expr) -> bool {
    e.is_atom() || matches!(e, Expr::Lam(..))
}

impl Fuser {
    fn walk(&mut self, e: &mut Expr) {
        if let Some(floated) = self.float(e) {
            *e = floated;
        }
        if let Some(t) = self.config(e) {
            let (n, memo) = (self.new.len(), self.memo.clone());
            self.site_funs = 0;
            self.site_steps = 0;
            self.depth = 0;
            match self.drive_call(t) {
                Ok(r) => {
                    *e = r;
                    self.fused += 1;
                    return;
                }
                Err(Abort) => {
                    if std::env::var_os("LHC_FUSE_DEBUG").is_some() {
                        eprintln!("fuse: gave up (functions {}, steps {}, depth {}) on {}", self.site_funs, self.site_steps, self.depth, self.show(&self.config(e).unwrap()));
                    }
                    self.new.truncate(n);
                    self.memo = memo;
                }
            }
        }
        match e {
            Expr::App(h, xs) => {
                self.walk(h);
                xs.iter_mut().for_each(|x| self.walk(x));
            }
            Expr::Lam(_, b) => self.walk(b),
            Expr::Let(_, r, b) => {
                self.walk(r);
                self.walk(b);
            }
            Expr::LetRec(bs, b) => {
                bs.iter_mut().for_each(|(_, r)| self.walk(r));
                self.walk(b);
            }
            Expr::Case(s, _, alts) => {
                self.walk(s);
                alts.iter_mut().for_each(|a| self.walk(&mut a.body));
            }
            _ => {}
        }
    }

    /// Bring a producer within reach of its consumer: in `f (let x = r in b)`
    /// the let moves out, and in `f (case s of p -> a)` (`f` strict there) the
    /// call moves into the alternatives. Only when a producer appears.
    fn float(&mut self, e: &Expr) -> Option<Expr> {
        let (g, xs) = self.call_of(e)?;
        let f = self.fun(g)?;
        let i = xs.iter().enumerate().position(|(i, x)| f.consumed[i] && matches!(x, Expr::Let(..) | Expr::Case(..)))?;
        let strict = f.strict[i];
        let mut lets = Vec::new();
        let mut arg = xs[i].clone();
        while let Expr::Let(x, r, b) = arg {
            lets.push((x, *r));
            arg = *b;
        }
        let rebuild = |arg: Expr| {
            let mut ys = xs.to_vec();
            ys[i] = arg;
            Expr::App(Box::new(Expr::Global(g)), ys)
        };
        let inner = match arg {
            Expr::Case(s, b, alts) if strict => {
                let alts: Vec<Alt> = alts.into_iter().map(|a| Alt { pat: a.pat, binds: a.binds, body: rebuild(a.body) }).collect();
                if !alts.iter().any(|a| self.config(&a.body).is_some()) {
                    return None;
                }
                Expr::Case(s, b, alts)
            }
            arg => {
                let c = rebuild(arg);
                if lets.is_empty() || self.config(&c).is_none() {
                    return None;
                }
                c
            }
        };
        // The other arguments may mention nothing bound here (variables are
        // globally unique), and only one copy of the call survives per path.
        let out = lets.into_iter().rev().fold(inner, |acc, (x, r)| Expr::Let(x, Box::new(r), Box::new(acc)));
        Some(clone_fresh(&out, &mut self.vars))
    }

    /// Following the arguments that are taken apart leads to a literal.
    fn at_literal(&self, t: &Tree) -> bool {
        match t {
            Tree::Lit(b, _) => !b.is_empty(),
            Tree::Call(g, ks, _) => ks.iter().zip(&self.fun(*g).unwrap().consumed).any(|(k, c)| *c && self.at_literal(k)),
            Tree::Hole(_) | Tree::Dyn(_) => false,
        }
    }

    fn fun(&self, g: GlobalId) -> Option<&Fun> {
        self.info.get(g as usize).and_then(|f| f.as_ref())
    }

    /// A saturated call to a known function.
    fn call_of<'e>(&self, e: &'e Expr) -> Option<(GlobalId, &'e [Expr])> {
        if let Expr::App(h, xs) = e {
            if let Expr::Global(g) = **h {
                if self.fun(g).is_some_and(|f| f.params.len() == xs.len()) {
                    return Some((g, xs));
                }
            }
        }
        None
    }

    fn tree(&self, e: &Expr, root: bool) -> Tree {
        if !root {
            if let Some((lit, rest)) = lit_append(e) {
                let rest = self.tree(rest, false);
                return if lit.is_empty() { rest } else { Tree::Lit(lit.clone(), Box::new(rest)) };
            }
        }
        if let Some((g, xs)) = self.call_of(e) {
            let f = self.fun(g).unwrap();
            if root || f.guarded {
                // Arguments taken apart, and producers passed through (the
                // `ys` of `xs ++ ys` becomes the rest of the result).
                let kids = xs
                    .iter()
                    .zip(&f.consumed)
                    .map(|(x, c)| {
                        let t = self.tree(x, false);
                        if *c || t.produces() { t } else { Tree::Hole(x.clone()) }
                    })
                    .collect();
                return Tree::Call(g, kids, self.specs.contains(&g));
            }
        }
        Tree::Hole(e.clone())
    }

    /// A fusion site: a call with a producer call where it takes apart.
    fn config(&self, e: &Expr) -> Option<Tree> {
        match self.tree(e, true) {
            // A producer where the root takes it apart (one only passed
            // through is merely copied: no site).
            Tree::Call(g, ks, false) if ks.iter().zip(&self.fun(g).unwrap().consumed).any(|(k, c)| *c && k.produces()) => {
                Some(Tree::Call(g, ks, false))
            }
            _ => None,
        }
    }

    fn is_static(&self, e: &Expr) -> bool {
        free_vars(e).is_empty() && (is_value(e) || crate::consteval::is_data(e, &self.cons))
    }

    fn key(&self, t: &Tree) -> String {
        match t {
            Tree::Call(g, ks, _) => format!("{g}({})", ks.iter().map(|k| self.key(k)).collect::<Vec<_>>().join(",")),
            Tree::Lit(b, r) => format!("L{:?}({})", b, self.key(r)),
            Tree::Hole(e) if self.is_static(e) => format!("S{:?}", ir::closed(e)),
            Tree::Hole(_) | Tree::Dyn(_) => "_".into(),
        }
    }

    /// The key with every Int literal left open: two calls with the same
    /// shape but different numbers are one loop.
    fn shape(&self, t: &Tree) -> String {
        match t {
            Tree::Call(g, ks, _) => format!("{g}({})", ks.iter().map(|k| self.shape(k)).collect::<Vec<_>>().join(",")),
            Tree::Lit(b, r) => format!("L{:?}({})", b, self.shape(r)),
            Tree::Hole(Expr::Lit(Lit::Int(_))) => "I".into(),
            Tree::Hole(e) if self.is_static(e) => format!("S{:?}", ir::closed(e)),
            Tree::Hole(_) | Tree::Dyn(_) => "_".into(),
        }
    }

    fn generalise(t: Tree) -> Tree {
        match t {
            Tree::Call(g, ks, s) => Tree::Call(g, ks.into_iter().map(Self::generalise).collect(), s),
            Tree::Lit(b, r) => Tree::Lit(b, Box::new(Self::generalise(*r))),
            Tree::Hole(e @ Expr::Lit(Lit::Int(_))) => Tree::Dyn(e),
            t => t,
        }
    }

    /// The key with names, for debugging.
    fn show(&self, t: &Tree) -> String {
        match t {
            Tree::Call(g, ks, _) => format!("{}({})", self.names[*g as usize], ks.iter().map(|k| self.show(k)).collect::<Vec<_>>().join(",")),
            Tree::Lit(b, r) => format!("{:?}++{}", String::from_utf8_lossy(b), self.show(r)),
            Tree::Hole(e) if self.is_static(e) => format!("{:?}", ir::closed(e)),
            Tree::Hole(_) | Tree::Dyn(_) => "_".into(),
        }
    }

    fn holes(&self, t: &Tree, out: &mut Vec<Expr>) {
        match t {
            Tree::Call(_, ks, _) => ks.iter().for_each(|k| self.holes(k, out)),
            Tree::Lit(_, r) => self.holes(r, out),
            Tree::Hole(e) if self.is_static(e) => {}
            Tree::Hole(e) | Tree::Dyn(e) => out.push(e.clone()),
        }
    }

    fn instantiate(&mut self, t: &Tree, params: &[VarId], i: &mut usize) -> Expr {
        match t {
            Tree::Call(g, ks, _) => {
                let xs = ks.iter().map(|k| self.instantiate(k, params, i)).collect();
                Expr::App(Box::new(Expr::Global(*g)), xs)
            }
            Tree::Lit(b, r) => {
                let rest = self.instantiate(r, params, i);
                Expr::App(Box::new(Expr::Builtin(crate::builtins::Builtin::UnpackAppendCString)), vec![Expr::Lit(Lit::Bytes(b.clone())), rest])
            }
            Tree::Hole(e) if self.is_static(e) => clone_fresh(e, &mut self.vars),
            Tree::Hole(_) | Tree::Dyn(_) => {
                *i += 1;
                Expr::Var(params[*i - 1])
            }
        }
    }

    /// Fold onto an existing specialisation, or make a new one.
    fn drive_call(&mut self, t: Tree) -> R<Expr> {
        let mut t = t;
        let mut key = self.key(&t);
        let shape = self.shape(&t);
        if !self.memo.contains_key(&key) && self.driving.iter().any(|(s, k)| *s == shape && *k != key) {
            t = Self::generalise(t);
            key = self.key(&t);
        }
        let mut args = Vec::new();
        self.holes(&t, &mut args);
        let call = |h: GlobalId, args: Vec<Expr>| {
            if args.is_empty() { Expr::Global(h) } else { Expr::App(Box::new(Expr::Global(h)), args) }
        };
        if let Some(&h) = self.memo.get(&key) {
            return Ok(call(h, args));
        }
        self.site_funs += 1;
        if self.site_funs > MAX_FUNS {
            if std::env::var_os("LHC_FUSE_DEBUG").is_some() {
                eprintln!("fuse:   function budget at {key}");
            }
            return Err(Abort);
        }
        let params: Vec<VarId> = (0..args.len()).map(|i| fresh(&mut self.vars, &format!("f{i}"))).collect();
        let h = (self.base + self.new.len()) as GlobalId;
        let Tree::Call(root, _, _) = t else { unreachable!() };
        self.new.push(Global { name: format!("{}.fused{}", self.names[root as usize], h), body: Expr::Erased, lifted: false, spec: None });
        self.memo.insert(key.clone(), h);
        if std::env::var_os("LHC_FUSE_DEBUG").is_some() {
            eprintln!("fuse:   {}new {}", "  ".repeat(self.driving.len()), self.show(&t));
        }
        let inst = self.instantiate(&t, &params, &mut 0);
        let Some((g, xs)) = self.call_of(&inst) else { unreachable!() };
        let unfolded = self.unfold(g, xs.to_vec());
        self.driving.push((shape, key));
        let body = self.drive(unfolded);
        self.driving.pop();
        let body = body?;
        // Driving can fold the whole body onto a call; still a function.
        self.new[h as usize - self.base].body = if params.is_empty() { body } else { Expr::Lam(params, Box::new(body)) };
        Ok(call(h, args))
    }

    /// The body of `g` applied to `xs`.
    fn unfold(&mut self, g: GlobalId, xs: Vec<Expr>) -> Expr {
        let f = self.fun(g).unwrap();
        let lam = Expr::Lam(f.params.clone(), Box::new(f.body.clone()));
        let Expr::Lam(ps, b) = clone_fresh(&lam, &mut self.vars) else { unreachable!() };
        self.beta(ps, *b, xs)
    }

    /// Bind parameters to arguments: substitute values and single uses, let
    /// the rest (so work is never duplicated).
    fn beta(&mut self, ps: Vec<VarId>, mut body: Expr, xs: Vec<Expr>) -> Expr {
        let mut lets = Vec::new();
        for (p, x) in ps.into_iter().zip(xs) {
            if is_value(&x) || self.small_data(&x) || occurrences(&body, p) <= 1 {
                replace(&mut body, p, &x, &mut self.vars, &mut true);
            } else {
                lets.push((p, x));
            }
        }
        for (p, x) in lets.into_iter().rev() {
            body = Expr::Let(p, Box::new(x), Box::new(body));
        }
        body
    }

    fn drive(&mut self, e: Expr) -> R<Expr> {
        self.depth += 1;
        self.site_steps += 1;
        if self.depth > MAX_DEPTH || self.site_steps > MAX_STEPS {
            if std::env::var_os("LHC_FUSE_DEBUG").is_some() && self.site_steps <= MAX_STEPS + 1 {
                eprintln!("fuse:   depth {} steps {} at {}", self.depth, self.site_steps, format!("{:?}", e).chars().take(400).collect::<String>());
            }
            return Err(Abort);
        }
        let r = self.drive_inner(e);
        self.depth -= 1;
        r
    }

    fn drive_inner(&mut self, e: Expr) -> R<Expr> {
        Ok(match e {
            Expr::App(h, xs) => {
                if let Some(t) = self.config(&Expr::App(h.clone(), xs.clone())) {
                    // In front of a literal, step through it inline: it only
                    // gets shorter, and a function per suffix is waste.
                    if let (Tree::Call(g, _, _), Expr::Global(_)) = (&t, &*h) {
                        if self.at_literal(&t) {
                            let u = self.unfold(*g, xs);
                            return self.drive(u);
                        }
                    }
                    return self.drive_call(t);
                }
                match *h {
                    Expr::Lam(ps, b) if xs.len() >= ps.len() => {
                        let mut xs = xs;
                        let rest = xs.split_off(ps.len());
                        let r = self.beta(ps, *b, xs);
                        let r = if rest.is_empty() { r } else { Expr::App(Box::new(r), rest) };
                        self.drive(r)?
                    }
                    Expr::Let(x, r, f) => self.drive(Expr::Let(x, r, Box::new(Expr::App(f, xs))))?,
                    h => {
                        let h = self.drive(h)?;
                        let xs = xs.into_iter().map(|x| self.drive(x)).collect::<R<Vec<_>>>()?;
                        if let Expr::Builtin(b) = h {
                            if let Some(v) = crate::simplify::fold(&self.wired, b, &xs) {
                                return Ok(v);
                            }
                        }
                        Expr::App(Box::new(h), xs)
                    }
                }
            }
            Expr::Case(s, b, alts) => self.drive_case(*s, b, alts)?,
            Expr::Let(x, r, body) => {
                // Static data (`C# 'a'`) is free to copy: no work, no allocation.
                if occurrences(&body, x) <= 1 || self.small_data(&r) {
                    let mut body = *body;
                    replace(&mut body, x, &r, &mut self.vars, &mut true);
                    self.drive(body)?
                } else {
                    Expr::Let(x, Box::new(self.drive(*r)?), Box::new(self.drive(*body)?))
                }
            }
            Expr::Lam(ps, b) => Expr::Lam(ps, Box::new(self.drive(*b)?)),
            Expr::LetRec(bs, b) => {
                let bs = bs.into_iter().map(|(x, r)| Ok((x, self.drive(r)?))).collect::<R<Vec<_>>>()?;
                Expr::LetRec(bs, Box::new(self.drive(*b)?))
            }
            e => e,
        })
    }

    fn drive_case(&mut self, s: Expr, b: VarId, alts: Vec<Alt>) -> R<Expr> {
        let b_ = b;
        match s {
            Expr::Let(x, r, s2) => self.drive(Expr::Let(x, r, Box::new(Expr::Case(s2, b, alts)))),
            Expr::Case(s2, b2, alts2) if alts.iter().map(|a| a.body.size()).sum::<usize>() * alts2.len() <= MAX_DUP => {
                // Case of case: the outer alternatives move into the inner ones.
                let outer = Expr::Case(Box::new(Expr::Erased), b, alts);
                let alts2 = alts2
                    .into_iter()
                    .enumerate()
                    .map(|(i, a)| {
                        let o = if i == 0 { outer.clone() } else { clone_fresh(&outer, &mut self.vars) };
                        let Expr::Case(_, ob, oalts) = o else { unreachable!() };
                        Alt { pat: a.pat, binds: a.binds, body: Expr::Case(Box::new(a.body), ob, oalts) }
                    })
                    .collect();
                self.drive(Expr::Case(s2, b2, alts2))
            }
            s if lit_append(&s).is_some() => {
                // "c..." ++ rest  ==>  c : ("..." ++ rest)
                let (b, rest) = lit_append(&s).unwrap();
                let u = match b.split_first() {
                    None => rest.clone(),
                    Some((c, tl)) => {
                        let ch = Expr::App(Box::new(Expr::Con(self.char_box)), vec![Expr::Lit(Lit::Char(*c as char))]);
                        let tail = Expr::App(
                            Box::new(Expr::Builtin(crate::builtins::Builtin::UnpackAppendCString)),
                            vec![Expr::Lit(Lit::Bytes(tl.into())), rest.clone()],
                        );
                        Expr::App(Box::new(Expr::Con(self.cons_con)), vec![ch, tail])
                    }
                };
                self.drive_case(u, b_, alts)
            }
            s if self.known(&s).is_some() => {
                let (pat, fields) = self.known(&s).unwrap();
                let alt = alts
                    .iter()
                    .position(|a| a.pat == pat)
                    .or_else(|| alts.iter().position(|a| a.pat == Pat::Default))
                    .ok_or(Abort)?;
                let alt = alts.into_iter().nth(alt).unwrap();
                let mut ps = vec![b];
                let mut xs = vec![s];
                if alt.pat != Pat::Default {
                    ps.extend(alt.binds);
                    xs.extend(fields);
                }
                let r = self.beta(ps, alt.body, xs);
                self.drive(r)
            }
            s if self.call_of(&s).is_some_and(|(g, _)| self.fun(g).unwrap().guarded) => {
                // Unfold a producer being taken apart.
                let (g, xs) = self.call_of(&s).unwrap();
                let u = self.unfold(g, xs.to_vec());
                self.drive_case(u, b, alts)
            }
            Expr::App(h, xs) if matches!(*h, Expr::Lam(ref ps, _) if ps.len() == xs.len()) => {
                let Expr::Lam(ps, body) = *h else { unreachable!() };
                let u = self.beta(ps, *body, xs);
                self.drive_case(u, b, alts)
            }
            s => {
                let s = self.drive(s)?;
                if self.known(&s).is_some() {
                    return self.drive_case(s, b, alts);
                }
                let alts = alts
                    .into_iter()
                    .map(|a| Ok(Alt { pat: a.pat, binds: a.binds, body: self.drive(a.body)? }))
                    .collect::<R<Vec<_>>>()?;
                Ok(Expr::Case(Box::new(s), b, alts))
            }
        }
    }

    /// A constructor applied to literals: static data.
    fn small_data(&self, e: &Expr) -> bool {
        match e {
            Expr::Lit(_) | Expr::Con(_) => true,
            Expr::App(h, xs) => matches!(**h, Expr::Con(_)) && xs.iter().all(|x| matches!(x, Expr::Lit(_))),
            _ => false,
        }
    }

    /// A scrutinee whose constructor or literal is known.
    fn known(&self, s: &Expr) -> Option<(Pat, Vec<Expr>)> {
        match s {
            Expr::Con(c) if self.cons[*c as usize].arity == 0 => Some((Pat::Con(*c), Vec::new())),
            Expr::Lit(l) => Some((Pat::Lit(l.clone()), Vec::new())),
            Expr::App(h, xs) => match **h {
                Expr::Con(c) if self.cons[c as usize].arity as usize == xs.len() => Some((Pat::Con(c), xs.clone())),
                _ => None,
            },
            _ => None,
        }
    }
}
