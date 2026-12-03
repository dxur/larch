//! The unroller: compiles a program by specialising the runtime loop to it.
//!
//! The runtime knows one thing about programs:
//!
//! ```text
//! loop { match f { Done x => return, Do p k => { a = effect(p); f = k a } } }
//! ```
//!
//! The unroller runs that loop symbolically (online partial evaluation, in
//! the style of a supercompiler). The state of the loop is a *configuration*:
//! the program expression about to be stepped, over unknown run-time values.
//!
//! * drive: reduce the configuration's head generically (unfold calls,
//!   case-of-case, float lets, case of known constructor via the simplifier)
//! * emit: `Done x` is a return, `Do p k` is `r <- p` followed by `k r`, and a
//!   case on an unknown value is a branch
//! * fold: a configuration equal to an earlier one up to its free variables is
//!   a jump to that state, passing the variables. Non-static arguments
//!   (literals, computations) are abstracted into parameters first, so loops
//!   fold instead of unrolling forever.
//! * specialisation budget: configurations that differ only in the values of
//!   their calls' arguments share a *skeleton*. Each skeleton gets a few
//!   specialised states; past that, every argument (constructor structure
//!   included) becomes a parameter, so the call folds into one generic
//!   state. Without it an interpreter over run-time data (`exec prog pc
//!   tape`) specialises on every combination of what it has learned about
//!   that data and never folds.
//! * whistle: past depth/size limits the configuration is left residual (run
//!   by the dynamic loop), which is always correct.
//!
//! Nothing here knows about `>>=`, monads or any library function.

use std::collections::HashMap;
use std::fmt::Write;

use lhc_rt_common::Prim;

use crate::core::*;
use crate::mir::*;
use crate::simplify::{self, Info};

/// Unfoldings along one path without folding.
const MAX_DEPTH: usize = 300;
/// Largest configuration we keep driving.
const MAX_CONFIG: usize = 3000;
const MAX_STATES: usize = 20_000;
/// Largest alternative in which a run-time case's variable is replaced by
/// the constructor it matched.
const KNOWN_SCOPE: usize = 400;
/// How deep known calls nest inside a configuration's static arguments.
const STATIC_NEST: usize = 2;
/// Specialised states per skeleton before its arguments are all abstracted.
const SPEC_BUDGET: usize = 16;

/// How much of a configuration's arguments stays static.
#[derive(Clone, Copy, PartialEq)]
enum Abstract {
    /// Literals and known structure stay static.
    None,
    /// Literals become parameters (an ancestor has the same shape).
    Literals,
    /// Every argument that is not a variable or a function becomes a
    /// parameter (the skeleton's budget is spent).
    All,
}

pub fn unroll(p: &mut Program) -> Mir {
    let info = simplify::info(p);
    let main = p.global("Main.main").expect("no Main.main");
    let mut d = Driver { p, info, memo: HashMap::new(), states: Vec::new(), defs: HashMap::new(), uses: HashMap::new(), path: Vec::new(), specs: HashMap::new() };
    d.states.push(None);
    let body = d.drive(Expr::Global(main), 0);
    d.states[0] = Some(State { params: Vec::new(), body });
    let d_wired = d.p.wired.clone();
    let mut mir = Mir { states: d.states.into_iter().map(|s| s.expect("unfinished state")).collect(), entry: 0 };
    mir.inline_single_use();
    mir.propagate_copies(&d_wired);
    mir.reuse_cons();
    mir.drop_dead_lets();
    mir
}

struct Driver<'a> {
    p: &'a mut Program,
    info: Info,
    memo: HashMap<String, StateId>,
    states: Vec<Option<State>>,
    /// Definitions already committed as `let`s on the current path.
    defs: HashMap<VarId, Expr>,
    /// How often committed code (lets, effect arguments, scrutinees) uses a
    /// variable: a computation used there must not be re-done elsewhere.
    uses: HashMap<VarId, usize>,
    /// Configurations being driven on the current path: (shape, measure).
    path: Vec<(String, usize)>,
    /// States made per skeleton (see `SPEC_BUDGET`).
    specs: HashMap<String, usize>,
}

impl Driver<'_> {
    fn fresh(&mut self, name: &str) -> VarId {
        fresh(&mut self.p.vars, name)
    }

    fn arity(&self, c: ConId) -> usize {
        self.p.cons[c as usize].arity as usize
    }

    /// A saturated constructor application.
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

    fn is_lam_global(&self, g: GlobalId) -> bool {
        matches!(self.p.globals[g as usize].body, Expr::Lam(..))
    }

    fn drive(&mut self, e: Expr, depth: usize) -> Stmt {
        let e = simplify::simplify_expr(self.p, &self.info, e);
        self.drive_simplified(e, depth)
    }

    /// Record that committed code uses these variables.
    fn commit(&mut self, e: &Expr) {
        let mut vs = Vec::new();
        free_occurrences(e, &mut vs);
        for v in vs {
            let n = self.uses.entry(v).or_insert(0);
            *n += 1;
            // A value's `let` is live from its first use on: only then does
            // it use what it captures.
            if *n == 1 {
                if let Some(d) = self.defs.get(&v).filter(|d| self.is_value(d)).cloned() {
                    self.commit(&d);
                }
            }
        }
    }

    fn drive_simplified(&mut self, e: Expr, depth: usize) -> Stmt {
        match e {
            Expr::Let(x, r, b) => {
                if !self.is_value(&r) {
                    self.commit(&r);
                }
                self.defs.insert(x, (*r).clone());
                Stmt::Let(x, *r, Box::new(self.drive_simplified(*b, depth)))
            }
            Expr::LetRec(bs, b) => {
                bs.iter().for_each(|(_, r)| self.commit(r));
                Stmt::LetRec(bs, Box::new(self.drive_simplified(*b, depth)))
            }
            Expr::Case(s, b, alts) => {
                if self.reducible(&s) {
                    return self.config(Expr::Case(s, b, alts), depth);
                }
                if std::env::var_os("LHC_UNROLL_DEBUG").is_some() {
                    if let Expr::Var(v) = &*s {
                        eprintln!("unroll: runtime case on {} def={} uses={:?}", self.p.vars[*v as usize], self.defs.contains_key(v), self.uses.get(v));
                    }
                }
                self.commit(&s);
                // A branch on a run-time value. Inside each alternative the
                // scrutinee is known to be that constructor.
                let scrut_var = match *s {
                    Expr::Var(v) => Some(v),
                    _ => None,
                };
                let alts = alts
                    .into_iter()
                    .map(|a| {
                        let mut body = a.body;
                        if let Pat::Con(c) = a.pat {
                            if a.binds.len() == self.arity(c) {
                                let value = if a.binds.is_empty() {
                                    Expr::Con(c)
                                } else {
                                    Expr::App(Box::new(Expr::Con(c)), a.binds.iter().map(|v| Expr::Var(*v)).collect())
                                };
                                subst(&mut body, &HashMap::from([(b, value.clone())]));
                                // What the variable is, for the rest of this
                                // path. Only where the rest is small: every
                                // alternative specialises its own copy of it,
                                // and a large rest (the remainder of a
                                // program) would be copied per outcome of
                                // every test on the variable.
                                if let Some(v) = scrut_var.filter(|_| path_size(&body) <= KNOWN_SCOPE) {
                                    body = know(body, v, &value);
                                }
                            }
                        }
                        SAlt { pat: a.pat, binds: a.binds, body: self.drive(body, depth) }
                    })
                    .collect();
                Stmt::Case(*s, b, alts)
            }
            e => {
                if let Some((c, mut args)) = self.con_app(&e) {
                    let w = &self.p.wired;
                    if c == w.done {
                        return Stmt::Return(args.pop().unwrap());
                    }
                    if c == w.do_ {
                        let k = args.pop().unwrap();
                        let prim = args.pop().unwrap();
                        return self.step(prim, k, depth);
                    }
                    if std::env::var_os("LHC_UNROLL_DEBUG").is_some() { eprintln!("unroll: residual (con): {}", self.p.pp_expr(&e, 0).chars().take(300).collect::<String>().replace('\n', " ")); }
                    return Stmt::Residual(e);
                }
                // A program known by name: a global, or a definition the
                // driver has already committed.
                let head = match &e {
                    Expr::App(f, _) => &**f,
                    e => e,
                };
                match head {
                    Expr::Global(_) => self.config(e, depth),
                    Expr::Var(v) if self.defs.contains_key(v) => self.config(e, depth),
                    _ => { if std::env::var_os("LHC_UNROLL_DEBUG").is_some() { eprintln!("unroll: residual (head): {}", self.p.pp_expr(&e, 0).chars().take(300).collect::<String>().replace('\n', " ")); } Stmt::Residual(e) }
                }
            }
        }
    }

    /// `Do prim k`: perform the primitive, continue with `k result`.
    fn step(&mut self, prim: Expr, k: Expr, depth: usize) -> Stmt {
        self.commit(&prim);
        let r = self.fresh("r");
        let next = Box::new(self.drive(Expr::App(Box::new(k), vec![Expr::Var(r)]), depth));
        match self.con_app(&prim) {
            Some((c, args)) => match Prim::from_lang_item(&self.p.cons[c as usize].name) {
                Some(prim) => Stmt::Effect { result: r, prim, args, next },
                None => Stmt::EffectDyn { result: r, prim: Expr::App(Box::new(Expr::Con(c)), args), next },
            },
            None => Stmt::EffectDyn { result: r, prim, next },
        }
    }

    /// Can the head of this scrutinee be reduced at compile time?
    fn reducible(&self, s: &Expr) -> bool {
        match s {
            Expr::Case(..) | Expr::Let(..) | Expr::LetRec(..) => true,
            Expr::Global(_) => true,
            // Folding bounds the unfolding of recursive calls.
            Expr::App(f, _) => matches!(**f, Expr::Global(_)) || self.propagatable(f),
            e => self.propagatable(e),
        }
    }

    /// A variable whose committed definition is a value (lambda,
    /// constructor): copying it into a configuration is free.
    fn propagatable(&self, e: &Expr) -> bool {
        match e {
            // A value, or a computation nothing committed uses: `propagate`
            // moves it to its use here.
            Expr::Var(v) => self.defs.get(v).is_some_and(|d| self.is_value(d) || self.uses.get(v).copied().unwrap_or(0) == 0),
            _ => false,
        }
    }

    fn is_value(&self, d: &Expr) -> bool {
        d.is_constant() || matches!(d, Expr::Lam(..)) || self.con_app(d).is_some_and(|(_, a)| a.iter().all(Expr::is_atom))
    }

    /// Copy committed definitions into a configuration: values always (no
    /// work is duplicated), computations only at their single use.
    fn propagate(&mut self, mut e: Expr) -> Expr {
        let mut budget = MAX_CONFIG;
        loop {
            let mut vs = Vec::new();
            free_occurrences(&e, &mut vs);
            let pick = vs.iter().copied().find(|v| match self.defs.get(v) {
                Some(d) => {
                    // Once per path: alternatives exclude each other.
                    self.is_value(d) || (path_occurrences(&e, *v) == 1 && self.uses.get(v).copied().unwrap_or(0) == 0)
                }
                None => false,
            });
            let Some(v) = pick else { return e };
            let def = self.defs[&v].clone();
            // Copies in alternatives that exclude each other cost code, not
            // work: charge the path that has the most.
            let copies = path_occurrences(&e, v);
            if def.size() * copies > budget {
                return e;
            }
            budget -= def.size() * copies;
            if !self.is_value(&def) {
                // Its `let` is dead now: what it used, it no longer uses.
                let mut ws = Vec::new();
                free_occurrences(&def, &mut ws);
                for w in ws {
                    if let Some(n) = self.uses.get_mut(&w) {
                        *n = n.saturating_sub(1);
                    }
                }
            }
            e = replace_var(e, v, &def, &mut self.p.vars);
        }
    }

    /// Fold against an earlier configuration, or unfold one step and drive.
    ///
    /// Arguments stay static (known) unless an ancestor on the current path
    /// has the same shape and this configuration is not strictly smaller:
    /// then the static parts are generalised into parameters, so it folds.
    fn config(&mut self, e: Expr, depth: usize) -> Stmt {
        let e = self.propagate(e);
        let e = simplify::simplify_expr(self.p, &self.info, e);
        // f (let x = r in b)  ==>  let x = r in f b  (lazy lets float freely):
        // the bindings become committed definitions, the argument static.
        let mut floated = Vec::new();
        let e = float_arg_lets(e, &mut floated);
        if !floated.is_empty() {
            let e = floated.into_iter().rev().fold(e, |acc, (x, r)| Expr::Let(x, Box::new(r), Box::new(acc)));
            return self.drive_simplified(e, depth);
        }
        let shape = alpha_key(&self.normalize(e.clone(), &mut Vec::new(), Abstract::Literals)).0;
        let skeleton = alpha_key(&self.normalize(e.clone(), &mut Vec::new(), Abstract::All)).0;
        let size = measure(&e);
        let level = if self.specs.get(&skeleton).copied().unwrap_or(0) >= SPEC_BUDGET {
            Abstract::All
        } else if self.path.iter().any(|(sh, m)| *sh == shape && size >= *m) {
            Abstract::Literals
        } else {
            Abstract::None
        };
        let mut lets = Vec::new();
        let e = self.normalize(e, &mut lets, level);
        let (key, fvs) = alpha_key(&e);
        let stmt = if let Some(&s) = self.memo.get(&key) {
            Stmt::Jump(s, fvs.iter().map(|v| Expr::Var(*v)).collect())
        } else if depth > MAX_DEPTH || path_size(&e) > MAX_CONFIG || self.states.len() > MAX_STATES {
            { if std::env::var_os("LHC_UNROLL_DEBUG").is_some() { eprintln!("unroll: residual (limit depth {depth} size {}): {}", e.size(), self.p.pp_expr(&e, 0).chars().take(300).collect::<String>().replace('\n', " ")); } Stmt::Residual(e) }
        } else {
            let s = self.states.len() as StateId;
            self.states.push(None);
            self.memo.insert(key, s);
            *self.specs.entry(skeleton).or_insert(0) += 1;
            if std::env::var_os("LHC_UNROLL_DEBUG").is_some() {
                for v in &fvs {
                    if let Some(d) = self.defs.get(v) {
                        let mut occ = Vec::new();
                        free_occurrences(&e, &mut occ);
                        eprintln!("unroll:   occurrences {} in {}", occ.iter().filter(|x| *x == v).count(), self.p.pp_expr(&e, 0).chars().take(1500).collect::<String>());
                        eprintln!("unroll: state {s} parameter {}_{v} has a definition (uses {:?}, size {}): {}", self.p.vars[*v as usize], self.uses.get(v), d.size(), self.p.pp_expr(d, 0).chars().take(150).collect::<String>().replace('\n', " "));
                    }
                }
            }
            // The state is closed over its free variables: they become parameters.
            let params: Vec<VarId> = fvs
                .iter()
                .map(|v| {
                    let name = self.p.vars[*v as usize].clone();
                    self.fresh(&name)
                })
                .collect();
            let mut body = e;
            subst(&mut body, &fvs.iter().zip(&params).map(|(v, p)| (*v, Expr::Var(*p))).collect());
            let body = self.reduce(body);
            self.path.push((shape, size));
            let body = self.drive(body, depth + 1);
            self.path.pop();
            self.states[s as usize] = Some(State { params, body });
            Stmt::Jump(s, fvs.iter().map(|v| Expr::Var(*v)).collect())
        };
        lets.into_iter().rev().fold(stmt, |acc, (x, r)| Stmt::Let(x, r, Box::new(acc)))
    }

    /// Abstract the non-static arguments of the head call into let-bound
    /// variables: they become state parameters, so loops can fold.
    fn normalize(&mut self, e: Expr, lets: &mut Vec<(VarId, Expr)>, level: Abstract) -> Expr {
        match e {
            Expr::App(f, args) if matches!(*f, Expr::Global(_)) => {
                let args = args.into_iter().map(|a| self.staticize(a, lets, 0, level)).collect();
                Expr::App(f, args)
            }
            Expr::Case(s, b, alts) => {
                let s = self.normalize(*s, lets, level);
                Expr::Case(Box::new(s), b, alts)
            }
            e => e,
        }
    }

    fn staticize(&mut self, a: Expr, lets: &mut Vec<(VarId, Expr)>, nest: usize, level: Abstract) -> Expr {
        let general = level != Abstract::None;
        let all = level == Abstract::All;
        let literal = |a: &Expr| match a {
            Expr::Lit(_) => true,
            Expr::App(f, args) => matches!(**f, Expr::Builtin(_)) && args.iter().all(|x| matches!(x, Expr::Lit(_))),
            _ => false,
        };
        match a {
            Expr::Var(_) | Expr::Global(_) | Expr::Con(_) | Expr::Builtin(_) | Expr::Erased | Expr::Lam(..) => a,
            ref l if !general && literal(l) => a,
            // `lit ++ xs` is list structure like a cons: its tail stays static.
            Expr::App(f, args)
                if !all
                    && nest < STATIC_NEST
                    && (matches!(*f, Expr::Con(_))
                        || matches!(*f, Expr::Global(g) if self.is_lam_global(g))
                        || (matches!(*f, Expr::Builtin(crate::builtins::Builtin::UnpackAppendCString)) && matches!(args[0], Expr::Lit(_)))) =>
            {
                // A literal prefix does not nest: the producer behind it stays
                // as known as the append itself. A chain of appends does nest,
                // so an accumulating loop still generalises.
                let lit_append = matches!(*f, Expr::Builtin(_))
                    && !matches!(&args[1], Expr::App(g, _) if matches!(**g, Expr::Builtin(crate::builtins::Builtin::UnpackAppendCString)));
                let args = args
                    .into_iter()
                    .enumerate()
                    .map(|(i, x)| match x {
                        // A string literal is static data, never a parameter.
                        Expr::Lit(_) if matches!(*f, Expr::Builtin(_)) => x,
                        x => self.staticize(x, lets, if lit_append && i == 1 { nest } else { nest + 1 }, level),
                    })
                    .collect();
                Expr::App(f, args)
            }
            other => {
                if std::env::var_os("LHC_UNROLL_DEBUG").is_some() && !matches!(other, Expr::Lit(_)) {
                    eprintln!("unroll: parameter (nest {nest}, general {general}): {}", self.p.pp_expr(&other, 0).chars().take(200).collect::<String>().replace('\n', " "));
                }
                let v = self.fresh("a");
                lets.push((v, other));
                Expr::Var(v)
            }
        }
    }

    /// One generic reduction step at the head of a configuration.
    fn reduce(&mut self, e: Expr) -> Expr {
        match e {
            Expr::Global(g) => clone_fresh(&self.p.globals[g as usize].body, &mut self.p.vars),
            Expr::App(f, args) => match *f {
                Expr::Global(g) => Expr::App(Box::new(clone_fresh(&self.p.globals[g as usize].body, &mut self.p.vars)), args),
                f => Expr::App(Box::new(f), args),
            },
            Expr::Case(s, b, alts) => match *s {
                // case (case s2 of p_i -> e_i) of alts  ==>  case s2 of p_i -> case e_i of alts
                Expr::Case(s2, b2, alts2) => {
                    let outer = Expr::Case(Box::new(Expr::Erased), b, alts);
                    let n = alts2.len();
                    let mut outer = Some(outer);
                    let alts2 = alts2
                        .into_iter()
                        .enumerate()
                        .map(|(i, a)| {
                            let template = if i + 1 == n { outer.take().unwrap() } else { clone_fresh(outer.as_ref().unwrap(), &mut self.p.vars) };
                            let Expr::Case(_, ob, oalts) = template else { unreachable!() };
                            Alt { pat: a.pat, binds: a.binds, body: Expr::Case(Box::new(a.body), ob, oalts) }
                        })
                        .collect();
                    Expr::Case(s2, b2, alts2)
                }
                Expr::Let(x, r, body) => Expr::Let(x, r, Box::new(Expr::Case(body, b, alts))),
                Expr::LetRec(bs, body) => Expr::LetRec(bs, Box::new(Expr::Case(body, b, alts))),
                s => Expr::Case(Box::new(self.reduce(s)), b, alts),
            },
            e => e,
        }
    }
}

/// Deepest nesting of constructor applications in `e`.
fn con_depth(e: &Expr) -> usize {
    match e {
        Expr::App(f, xs) if matches!(**f, Expr::Con(_)) => 1 + xs.iter().map(con_depth).max().unwrap_or(0),
        Expr::App(f, xs) => con_depth(f).max(xs.iter().map(con_depth).max().unwrap_or(0)),
        Expr::Lam(_, b) => con_depth(b),
        Expr::Let(_, r, b) => con_depth(r).max(con_depth(b)),
        Expr::LetRec(bs, b) => bs.iter().map(|(_, r)| con_depth(r)).max().unwrap_or(0).max(con_depth(b)),
        Expr::Case(s, _, alts) => con_depth(s).max(alts.iter().map(|a| con_depth(&a.body)).max().unwrap_or(0)),
        _ => 0,
    }
}

/// Deepest known structure a configuration keeps about run-time values.
const MAX_KNOWN_NEST: usize = 2;

/// The rest of a path, knowing that `v` is `value` (a constructor applied to
/// its pattern's variables).
///
/// Substituting everywhere lets the knowledge flow into calls, so they
/// specialise. But knowledge about a value found inside another known value
/// (an interpreter walking a run-time tree: `p = Br l i o r`, then
/// `r = Br l2 i2 o2 r2`, ...) would nest without bound: every step would be a
/// new configuration and nothing would fold. Past `MAX_KNOWN_NEST` levels the
/// value is only known where it is scrutinised, which is all that
/// case-of-known-constructor needs.
fn know(body: Expr, v: VarId, value: &Expr) -> Expr {
    let before = con_depth(&body);
    let mut all = body.clone();
    subst(&mut all, &HashMap::from([(v, value.clone())]));
    let after = con_depth(&all);
    if after <= MAX_KNOWN_NEST || after <= before {
        return all;
    }
    know_scrutinised(body, v, value)
}

fn know_scrutinised(e: Expr, v: VarId, value: &Expr) -> Expr {
    let r = |e: Expr| know_scrutinised(e, v, value);
    match e {
        Expr::Case(s, b, alts) => {
            let s = match *s {
                Expr::Var(x) if x == v => value.clone(),
                s => r(s),
            };
            Expr::Case(Box::new(s), b, alts.into_iter().map(|a| Alt { pat: a.pat, binds: a.binds, body: r(a.body) }).collect())
        }
        Expr::App(f, args) => Expr::App(Box::new(r(*f)), args.into_iter().map(r).collect()),
        Expr::Lam(ps, b) => Expr::Lam(ps, Box::new(r(*b))),
        Expr::Let(x, rhs, b) => Expr::Let(x, Box::new(r(*rhs)), Box::new(r(*b))),
        Expr::LetRec(bs, b) => Expr::LetRec(bs.into_iter().map(|(x, rhs)| (x, r(rhs))).collect(), Box::new(r(*b))),
        e => e,
    }
}

/// Size, with string literals weighted by length: unrolling that consumes a
/// literal makes the configuration strictly smaller.
/// Uses of `v` on the path through `e` that uses it most: alternatives
/// exclude each other. A lambda counts as its body (IO continuations run
/// once).
fn path_occurrences(e: &Expr, v: VarId) -> usize {
    match e {
        Expr::Var(x) => (*x == v) as usize,
        Expr::App(h, xs) => path_occurrences(h, v) + xs.iter().map(|x| path_occurrences(x, v)).sum::<usize>(),
        Expr::Lam(_, b) => path_occurrences(b, v),
        Expr::Let(_, r, b) => path_occurrences(r, v) + path_occurrences(b, v),
        Expr::LetRec(bs, b) => bs.iter().map(|(_, r)| path_occurrences(r, v)).sum::<usize>() + path_occurrences(b, v),
        Expr::Case(s, _, alts) => path_occurrences(s, v) + alts.iter().map(|a| path_occurrences(&a.body, v)).max().unwrap_or(0),
        _ => 0,
    }
}

/// Size of the largest path through `e`: of a case's alternatives only one
/// runs, and driving keeps only one once the scrutinee is known.
fn path_size(e: &Expr) -> usize {
    match e {
        Expr::App(h, xs) => 1 + path_size(h) + xs.iter().map(path_size).sum::<usize>(),
        Expr::Lam(_, b) => 1 + path_size(b),
        Expr::Let(_, r, b) => 1 + path_size(r) + path_size(b),
        Expr::LetRec(bs, b) => 1 + bs.iter().map(|(_, r)| path_size(r)).sum::<usize>() + path_size(b),
        Expr::Case(s, _, alts) => 1 + path_size(s) + alts.iter().map(|a| path_size(&a.body)).max().unwrap_or(0),
        _ => 1,
    }
}

fn measure(e: &Expr) -> usize {
    match e {
        Expr::Lit(Lit::Bytes(s)) => 1 + s.len(),
        Expr::App(f, args) => 1 + measure(f) + args.iter().map(measure).sum::<usize>(),
        Expr::Lam(_, b) => 1 + measure(b),
        Expr::Let(_, r, b) => 1 + measure(r) + measure(b),
        Expr::LetRec(bs, b) => 1 + bs.iter().map(|(_, r)| measure(r)).sum::<usize>() + measure(b),
        Expr::Case(s, _, alts) => 1 + measure(s) + alts.iter().map(|a| 1 + measure(&a.body)).sum::<usize>(),
        _ => 1,
    }
}

/// A key equal for configurations that differ only in free variables, plus
/// the free variables in order of first occurrence.
fn alpha_key(e: &Expr) -> (String, Vec<VarId>) {
    struct K {
        bound: HashMap<VarId, usize>,
        free: Vec<VarId>,
        out: String,
    }
    impl K {
        fn bind(&mut self, v: VarId) {
            let n = self.bound.len();
            self.bound.insert(v, n);
            let _ = write!(self.out, "b{n} ");
        }
        fn go(&mut self, e: &Expr) {
            match e {
                Expr::Var(v) => {
                    if let Some(n) = self.bound.get(v) {
                        let _ = write!(self.out, "v{n} ");
                    } else {
                        let i = match self.free.iter().position(|x| x == v) {
                            Some(i) => i,
                            None => {
                                self.free.push(*v);
                                self.free.len() - 1
                            }
                        };
                        let _ = write!(self.out, "f{i} ");
                    }
                }
                Expr::Global(g) => {
                    let _ = write!(self.out, "g{g} ");
                }
                Expr::Builtin(b) => {
                    let _ = write!(self.out, "{b:?} ");
                }
                Expr::Con(c) => {
                    let _ = write!(self.out, "c{c} ");
                }
                Expr::Lit(l) => {
                    let _ = write!(self.out, "{l:?} ");
                }
                Expr::App(f, args) => {
                    self.out.push_str("(@ ");
                    self.go(f);
                    args.iter().for_each(|a| self.go(a));
                    self.out.push_str(") ");
                }
                Expr::Lam(ps, b) => {
                    self.out.push_str("(\\ ");
                    ps.iter().for_each(|p| self.bind(*p));
                    self.go(b);
                    self.out.push_str(") ");
                }
                Expr::Let(x, r, b) => {
                    self.out.push_str("(let ");
                    self.go(r);
                    self.bind(*x);
                    self.go(b);
                    self.out.push_str(") ");
                }
                Expr::LetRec(bs, b) => {
                    self.out.push_str("(letrec ");
                    bs.iter().for_each(|(x, _)| self.bind(*x));
                    bs.iter().for_each(|(_, r)| self.go(r));
                    self.go(b);
                    self.out.push_str(") ");
                }
                Expr::Case(s, b, alts) => {
                    self.out.push_str("(case ");
                    self.go(s);
                    self.bind(*b);
                    for a in alts {
                        let _ = write!(self.out, "[{:?} ", a.pat);
                        a.binds.iter().for_each(|v| self.bind(*v));
                        self.go(&a.body);
                        self.out.push_str("] ");
                    }
                    self.out.push_str(") ");
                }
                Expr::Erased => self.out.push_str("_ "),
            }
        }
    }
    let mut k = K { bound: HashMap::new(), free: Vec::new(), out: String::new() };
    k.go(e);
    (k.out, k.free)
}

/// Replace every free occurrence of `v` with a fresh copy of `def`.
fn replace_var(e: Expr, v: VarId, def: &Expr, vars: &mut Vec<String>) -> Expr {
    let r = |e: Expr, vars: &mut Vec<String>| replace_var(e, v, def, vars);
    match e {
        Expr::Var(x) if x == v => clone_fresh(def, vars),
        Expr::App(f, args) => Expr::App(Box::new(r(*f, vars)), args.into_iter().map(|a| r(a, vars)).collect()),
        Expr::Lam(ps, b) => Expr::Lam(ps, Box::new(r(*b, vars))),
        Expr::Let(x, rhs, b) => Expr::Let(x, Box::new(r(*rhs, vars)), Box::new(r(*b, vars))),
        Expr::LetRec(bs, b) => Expr::LetRec(bs.into_iter().map(|(x, rhs)| (x, r(rhs, vars))).collect(), Box::new(r(*b, vars))),
        Expr::Case(s, b, alts) => Expr::Case(
            Box::new(r(*s, vars)),
            b,
            alts.into_iter().map(|a| Alt { pat: a.pat, binds: a.binds, body: r(a.body, vars) }).collect(),
        ),
        e => e,
    }
}

/// Move `let`s out of the arguments of the head call (and of the scrutinee
/// chain leading to it).
fn float_arg_lets(e: Expr, out: &mut Vec<(VarId, Expr)>) -> Expr {
    fn strip(mut a: Expr, out: &mut Vec<(VarId, Expr)>) -> Expr {
        loop {
            match a {
                Expr::Let(x, r, b) => {
                    out.push((x, *r));
                    a = *b;
                }
                a => return a,
            }
        }
    }
    match e {
        Expr::App(f, args) if matches!(*f, Expr::Global(_) | Expr::Var(_)) => {
            Expr::App(f, args.into_iter().map(|a| strip(a, out)).collect())
        }
        Expr::Case(s, b, alts) => Expr::Case(Box::new(float_arg_lets(*s, out)), b, alts),
        e => e,
    }
}
