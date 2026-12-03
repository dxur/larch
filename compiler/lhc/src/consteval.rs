//! Compile-time evaluation.
//!
//! Every expression is pure (the seal leaves nothing that could perform an
//! effect), so any *closed* expression — one that depends on no run-time
//! value — can be evaluated by the compiler and replaced by its value. The
//! interpreter does the evaluating, bounded by fuel; a result that is data
//! (constructors and literals all the way down) and small enough replaces the
//! expression, and the code generator emits it as static data, which is never
//! allocated, counted or freed.
//!
//! Laziness is preserved: evaluating something the program might never need
//! is harmless when it is pure and bounded. If it runs out of fuel, panics, or
//! produces a function or something too large, the expression is left alone
//! and its parts are tried instead.

use crate::core::*;
use crate::eval::Interp;
use crate::ir;
use crate::mir::{Mir, Stmt};

/// Steps per candidate, steps per program, nodes per result.
const FUEL: u64 = 20_000_000;
const BUDGET: u64 = 100_000_000;
const MAX_NODES: usize = 4096;

/// Evaluate closed expressions in every global.
pub fn run_core(p: &mut Program) -> usize {
    let mut cx = Cx::new(p);
    cx.globals(p);
    cx.folded
}

/// The same, after unrolling: globals and the program's states.
pub fn run(p: &mut Program, m: &mut Mir) -> usize {
    let mut cx = Cx::new(p);
    cx.globals(p);
    for st in &mut m.states {
        cx.stmt(&mut st.body);
        cx.env.clear();
    }
    if cx.folded > 0 {
        m.propagate_copies(&p.wired);
    }
    cx.folded
}

struct Cx {
    interp: Interp,
    spent: u64,
    folded: usize,
    p_cons: Vec<ConInfo>,
    /// Enclosing bindings to closed expressions: variables bound here do
    /// not make an expression depend on run-time values.
    env: Vec<(VarId, Expr)>,
}

impl Cx {
    fn new(p: &Program) -> Cx {
        Cx { interp: Interp::for_compiler(ir::from_core(p)), spent: 0, folded: 0, p_cons: p.cons.clone(), env: Vec::new() }
    }

    fn globals(&mut self, p: &mut Program) {
        for g in 0..p.globals.len() {
            let mut body = std::mem::replace(&mut p.globals[g].body, Expr::Erased);
            self.expr(&mut body);
            self.env.clear();
            p.globals[g].body = body;
        }
    }

    fn known(&self, v: VarId) -> bool {
        self.env.iter().any(|(x, _)| *x == v)
    }

    fn enter_let(&mut self, x: VarId, r: &Expr) -> bool {
        let closed = free_vars(r).iter().all(|v| self.known(*v));
        if closed {
            self.env.push((x, r.clone()));
        }
        closed
    }

    fn expr(&mut self, e: &mut Expr) {
        if self.candidate(e) {
            if let Some(v) = self.eval(e) {
                *e = v;
                self.folded += 1;
                return;
            }
        }
        match e {
            Expr::App(h, xs) => {
                self.expr(h);
                xs.iter_mut().for_each(|x| self.expr(x));
            }
            Expr::Lam(_, b) => self.expr(b),
            Expr::Let(x, r, b) => {
                self.expr(r);
                let pushed = self.enter_let(*x, r);
                self.expr(b);
                if pushed {
                    self.env.pop();
                }
            }
            Expr::LetRec(bs, b) => {
                bs.iter_mut().for_each(|(_, r)| self.expr(r));
                self.expr(b);
            }
            Expr::Case(s, _, alts) => {
                self.expr(s);
                alts.iter_mut().for_each(|a| self.expr(&mut a.body));
            }
            _ => {}
        }
    }

    fn stmt(&mut self, s: &mut Stmt) {
        match s {
            Stmt::Let(x, e, n) => {
                self.expr(e);
                let pushed = self.enter_let(*x, e);
                self.stmt(n);
                if pushed {
                    self.env.pop();
                }
            }
            Stmt::LetRec(bs, n) => {
                bs.iter_mut().for_each(|(_, r)| self.expr(r));
                self.stmt(n);
            }
            Stmt::Effect { args, next, .. } => {
                args.iter_mut().for_each(|a| self.expr(a));
                self.stmt(next);
            }
            Stmt::EffectDyn { prim, next, .. } => {
                self.expr(prim);
                self.stmt(next);
            }
            Stmt::Case(e, _, alts) => {
                self.expr(e);
                alts.iter_mut().for_each(|a| self.stmt(&mut a.body));
            }
            Stmt::Jump(_, xs) => xs.iter_mut().for_each(|x| self.expr(x)),
            Stmt::Return(_) => {}
            Stmt::Residual(e) => self.expr(e),
        }
    }

    /// Worth evaluating: does work, depends on nothing at run time.
    fn candidate(&self, e: &Expr) -> bool {
        matches!(e, Expr::App(..) | Expr::Let(..) | Expr::LetRec(..) | Expr::Case(..))
            && !is_data(e, &self.p_cons)
            && free_vars(e).iter().all(|v| self.known(*v))
    }

    fn eval(&mut self, e: &Expr) -> Option<Expr> {
        if self.spent >= BUDGET {
            return None;
        }
        // Close the expression over the bindings it needs.
        let mut need: Vec<VarId> = free_vars(e);
        let mut closed = e.clone();
        for (x, r) in self.env.iter().rev() {
            if need.contains(x) {
                need.extend(free_vars(r));
                closed = Expr::Let(*x, Box::new(r.clone()), Box::new(closed));
            }
        }
        let fuel = FUEL.min(BUDGET - self.spent);
        let r = self.interp.eval_closed(&ir::closed(&closed), fuel, MAX_NODES);
        self.spent += fuel - self.interp.fuel_left();
        r
    }
}

/// Constructors and literals all the way down.
pub fn is_data(e: &Expr, cons: &[ConInfo]) -> bool {
    match e {
        Expr::Lit(_) | Expr::Erased => true,
        Expr::Con(c) => cons[*c as usize].arity == 0,
        Expr::App(h, xs) => {
            matches!(**h, Expr::Con(c) if cons[c as usize].arity as usize == xs.len()) && xs.iter().all(|x| is_data(x, cons))
        }
        _ => false,
    }
}
