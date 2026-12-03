//! Lambda lifting of local recursive functions.
//!
//! `letrec f = \xs -> body` becomes a new global `F = \fvs xs -> body` (with
//! `f` inside replaced by `F fvs`), so recursive calls are known calls to a
//! worker, and no closure ever captures itself. After this pass, the only
//! reference cycles left are recursive *data* (`let xs = 1 : xs`), which the
//! memory manager treats as permanent.

use std::collections::HashMap;

use crate::core::*;
use crate::mir::{Mir, Stmt};

/// Lift the local recursive functions of every global (before the unroller:
/// fusion only sees calls to globals, so a `where`-bound loop must be one).
pub fn lift_core(p: &mut Program) -> usize {
    let mut l = Lifter { new: Vec::new(), base: p.globals.len(), vars: std::mem::take(&mut p.vars) };
    for g in 0..p.globals.len() {
        let name = p.globals[g].name.clone();
        let mut body = std::mem::replace(&mut p.globals[g].body, Expr::Erased);
        l.expr(&mut body, &name);
        p.globals[g].body = body;
    }
    let n = l.new.len();
    p.globals.extend(l.new);
    p.vars = l.vars;
    n
}

pub fn lift(p: &mut Program, m: &mut Mir) {
    let mut l = Lifter { new: Vec::new(), base: p.globals.len(), vars: std::mem::take(&mut p.vars) };
    for g in 0..p.globals.len() {
        let name = p.globals[g].name.clone();
        let mut body = std::mem::replace(&mut p.globals[g].body, Expr::Erased);
        l.expr(&mut body, &name);
        p.globals[g].body = body;
    }
    for st in &mut m.states {
        l.stmt(&mut st.body);
    }
    p.globals.extend(l.new);
    p.vars = l.vars;
}

struct Lifter {
    new: Vec<Global>,
    base: usize,
    vars: Vec<String>,
}

impl Lifter {
    fn expr(&mut self, e: &mut Expr, owner: &str) {
        match e {
            Expr::App(h, xs) => {
                self.expr(h, owner);
                xs.iter_mut().for_each(|x| self.expr(x, owner));
            }
            Expr::Lam(_, b) => self.expr(b, owner),
            Expr::Let(_, r, b) => {
                self.expr(r, owner);
                self.expr(b, owner);
            }
            Expr::Case(s, _, alts) => {
                self.expr(s, owner);
                alts.iter_mut().for_each(|a| self.expr(&mut a.body, owner));
            }
            Expr::LetRec(bs, b) => {
                bs.iter_mut().for_each(|(_, r)| self.expr(r, owner));
                self.expr(b, owner);
                if let Some(m) = self.group(bs, owner) {
                    let mut body = std::mem::replace(&mut **b, Expr::Erased);
                    subst(&mut body, &m);
                    flatten(&mut body);
                    *e = body;
                }
            }
            _ => {}
        }
    }

    fn stmt(&mut self, s: &mut Stmt) {
        match s {
            Stmt::Let(_, e, n) => {
                self.expr(e, "main");
                self.stmt(n);
            }
            Stmt::LetRec(bs, n) => {
                bs.iter_mut().for_each(|(_, r)| self.expr(r, "main"));
                self.stmt(n);
                if let Some(m) = self.group(bs, "main") {
                    // Bind each function to its (partially applied) global.
                    let mut next = std::mem::replace(&mut **n, Stmt::Return(Expr::Erased));
                    for (x, _) in bs.iter().rev() {
                        next = Stmt::Let(*x, m[x].clone(), Box::new(next));
                    }
                    *s = next;
                }
            }
            Stmt::Effect { args, next, .. } => {
                args.iter_mut().for_each(|a| self.expr(a, "main"));
                self.stmt(next);
            }
            Stmt::EffectDyn { prim, next, .. } => {
                self.expr(prim, "main");
                self.stmt(next);
            }
            Stmt::Case(e, _, alts) => {
                self.expr(e, "main");
                alts.iter_mut().for_each(|a| self.stmt(&mut a.body));
            }
            Stmt::Jump(_, xs) => xs.iter_mut().for_each(|x| self.expr(x, "main")),
            Stmt::Return(e) | Stmt::Residual(e) => self.expr(e, "main"),
        }
    }

    /// Lift a group of functions; returns what each binder now stands for.
    fn group(&mut self, bs: &[(VarId, Expr)], owner: &str) -> Option<HashMap<VarId, Expr>> {
        if !bs.iter().all(|(_, r)| matches!(r, Expr::Lam(..))) {
            return None;
        }
        let names: Vec<VarId> = bs.iter().map(|(x, _)| *x).collect();
        let mut fvs: Vec<VarId> = Vec::new();
        for (_, r) in bs {
            for v in free_vars(r) {
                if !names.contains(&v) && !fvs.contains(&v) {
                    fvs.push(v);
                }
            }
        }
        let ids: Vec<GlobalId> = (0..bs.len()).map(|i| (self.base + self.new.len() + i) as GlobalId).collect();
        let call = |g: GlobalId, args: Vec<Expr>| if args.is_empty() { Expr::Global(g) } else { Expr::App(Box::new(Expr::Global(g)), args) };
        let outer: HashMap<VarId, Expr> =
            names.iter().zip(&ids).map(|(x, g)| (*x, call(*g, fvs.iter().map(|v| Expr::Var(*v)).collect()))).collect();
        for (i, (x, r)) in bs.iter().enumerate() {
            let Expr::Lam(ps, body) = r else { unreachable!() };
            // Fresh parameters for the captured variables.
            let fresh_fvs: Vec<VarId> = fvs.iter().map(|v| {
                let n = self.vars[*v as usize].clone();
                fresh(&mut self.vars, &n)
            }).collect();
            let mut m: HashMap<VarId, Expr> = fvs.iter().zip(&fresh_fvs).map(|(v, n)| (*v, Expr::Var(*n))).collect();
            for (y, g) in names.iter().zip(&ids) {
                m.insert(*y, call(*g, fresh_fvs.iter().map(|v| Expr::Var(*v)).collect()));
            }
            let mut body = (**body).clone();
            subst(&mut body, &m);
            flatten(&mut body);
            let mut params = fresh_fvs;
            params.extend(ps);
            let name = format!("{owner}.{}", self.vars[*x as usize]);
            let _ = i;
            self.new.push(Global { name, body: Expr::Lam(params, Box::new(body)), lifted: true, spec: None });
        }
        Some(outer)
    }
}

/// `(f a) b` ↦ `f a b`.
pub fn flatten(e: &mut Expr) {
    match e {
        Expr::App(h, xs) => {
            flatten(h);
            xs.iter_mut().for_each(flatten);
            if let Expr::App(h2, ys) = &mut **h {
                let mut all = std::mem::take(ys);
                all.append(xs);
                let h2 = std::mem::replace(&mut **h2, Expr::Erased);
                *e = Expr::App(Box::new(h2), all);
            }
        }
        Expr::Lam(_, b) => flatten(b),
        Expr::Let(_, r, b) => {
            flatten(r);
            flatten(b);
        }
        Expr::LetRec(bs, b) => {
            bs.iter_mut().for_each(|(_, r)| flatten(r));
            flatten(b);
        }
        Expr::Case(s, _, alts) => {
            flatten(s);
            alts.iter_mut().for_each(|a| flatten(&mut a.body));
        }
        _ => {}
    }
}
