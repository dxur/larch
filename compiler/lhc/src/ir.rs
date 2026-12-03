//! The interpreter's form of a program: Core with locals as de Bruijn indices.

use std::rc::Rc;

use lhc_rt_common::Prim;

use crate::builtins::Builtin;
pub use crate::core::{ConId, Lit};
use crate::core::{self, ConInfo, VarId, Wired};
use crate::mir;

#[derive(Debug)]
pub enum Expr {
    /// De Bruijn index: 0 is the innermost binder.
    Local(u32),
    Global(u32),
    Builtin(Builtin),
    Con(ConId),
    Lit(Lit),
    App(Rc<Expr>, Vec<Rc<Expr>>),
    /// Binds `n` parameters (the last one is index 0 in the body).
    Lam(u32, Rc<Expr>),
    /// Non-recursive: the right-hand side does not see the binder.
    Let(Rc<Expr>, Rc<Expr>),
    LetRec(Vec<Rc<Expr>>, Rc<Expr>),
    /// Binds the case binder, then the matched constructor's fields.
    Case(Rc<Expr>, Vec<Alt>),
    Erased,
}

#[derive(Debug)]
pub struct Alt {
    pub pat: Pat,
    pub body: Rc<Expr>,
}

#[derive(Debug)]
pub enum Pat {
    Con(ConId),
    Lit(Lit),
    Default,
}

pub struct Program {
    pub cons: Vec<ConInfo>,
    pub globals: Vec<(String, Rc<Expr>)>,
    pub wired: Wired,
}

impl Program {
    pub fn global(&self, name: &str) -> Option<u32> {
        self.globals.iter().position(|(n, _)| n == name).map(|i| i as u32)
    }
}

pub fn from_core(p: &core::Program) -> Program {
    Program {
        cons: p.cons.clone(),
        globals: p.globals.iter().map(|g| (g.name.clone(), conv(&g.body, &mut Vec::new()))).collect(),
        wired: p.wired.clone(),
    }
}

/// A closed Core expression in interpreter form.
pub fn closed(e: &core::Expr) -> Rc<Expr> {
    conv(e, &mut Vec::new())
}

fn conv(e: &core::Expr, scope: &mut Vec<VarId>) -> Rc<Expr> {
    use core::Expr as C;
    Rc::new(match e {
        C::Var(v) => {
            let pos = scope.iter().rposition(|x| x == v).expect("unbound variable (run core lint)");
            Expr::Local((scope.len() - 1 - pos) as u32)
        }
        C::Global(g) => Expr::Global(*g),
        C::Builtin(b) => Expr::Builtin(*b),
        C::Con(c) => Expr::Con(*c),
        C::Lit(l) => Expr::Lit(l.clone()),
        C::App(f, args) => Expr::App(conv(f, scope), args.iter().map(|a| conv(a, scope)).collect()),
        C::Lam(ps, b) => {
            scope.extend(ps);
            let body = conv(b, scope);
            scope.truncate(scope.len() - ps.len());
            Expr::Lam(ps.len() as u32, body)
        }
        C::Let(x, r, b) => {
            let r = conv(r, scope);
            scope.push(*x);
            let body = conv(b, scope);
            scope.pop();
            Expr::Let(r, body)
        }
        C::LetRec(bs, b) => {
            scope.extend(bs.iter().map(|(x, _)| *x));
            let rs = bs.iter().map(|(_, r)| conv(r, scope)).collect();
            let body = conv(b, scope);
            scope.truncate(scope.len() - bs.len());
            Expr::LetRec(rs, body)
        }
        C::Case(s, b, alts) => {
            let s = conv(s, scope);
            scope.push(*b);
            let alts = alts
                .iter()
                .map(|a| {
                    scope.extend(&a.binds);
                    let body = conv(&a.body, scope);
                    scope.truncate(scope.len() - a.binds.len());
                    Alt { pat: conv_pat(&a.pat), body }
                })
                .collect();
            scope.pop();
            Expr::Case(s, alts)
        }
        C::Erased => Expr::Erased,
    })
}

fn conv_pat(p: &core::Pat) -> Pat {
    match p {
        core::Pat::Con(c) => Pat::Con(*c),
        core::Pat::Lit(l) => Pat::Lit(l.clone()),
        core::Pat::Default => Pat::Default,
    }
}

// MIR, executable form ------------------------------------------------------

#[derive(Debug)]
pub enum Stmt {
    Let(Rc<Expr>, Rc<Stmt>),
    LetRec(Vec<Rc<Expr>>, Rc<Stmt>),
    /// Pushes the result.
    Effect(Prim, Vec<Rc<Expr>>, Rc<Stmt>),
    EffectDyn(Rc<Expr>, Rc<Stmt>),
    /// Pushes the case binder, then the fields.
    Case(Rc<Expr>, Vec<SAlt>),
    /// The new state's environment is exactly its arguments.
    Jump(u32, Vec<Rc<Expr>>),
    Return,
    Residual(Rc<Expr>),
}

#[derive(Debug)]
pub struct SAlt {
    pub pat: Pat,
    pub body: Rc<Stmt>,
}

pub struct MirProgram {
    pub states: Vec<Rc<Stmt>>,
    pub entry: u32,
}

pub fn from_mir(m: &mir::Mir) -> MirProgram {
    MirProgram {
        states: m
            .states
            .iter()
            .map(|s| {
                let mut scope = s.params.clone();
                conv_stmt(&s.body, &mut scope)
            })
            .collect(),
        entry: m.entry,
    }
}

fn conv_stmt(s: &mir::Stmt, scope: &mut Vec<VarId>) -> Rc<Stmt> {
    use mir::Stmt as M;
    Rc::new(match s {
        M::Let(x, e, n) => {
            let e = conv(e, scope);
            scope.push(*x);
            let n = conv_stmt(n, scope);
            scope.pop();
            Stmt::Let(e, n)
        }
        M::LetRec(bs, n) => {
            scope.extend(bs.iter().map(|(x, _)| *x));
            let rs = bs.iter().map(|(_, r)| conv(r, scope)).collect();
            let n = conv_stmt(n, scope);
            scope.truncate(scope.len() - bs.len());
            Stmt::LetRec(rs, n)
        }
        M::Effect { result, prim, args, next } => {
            let args = args.iter().map(|a| conv(a, scope)).collect();
            scope.push(*result);
            let n = conv_stmt(next, scope);
            scope.pop();
            Stmt::Effect(*prim, args, n)
        }
        M::EffectDyn { result, prim, next } => {
            let p = conv(prim, scope);
            scope.push(*result);
            let n = conv_stmt(next, scope);
            scope.pop();
            Stmt::EffectDyn(p, n)
        }
        M::Case(e, b, alts) => {
            let e = conv(e, scope);
            scope.push(*b);
            let alts = alts
                .iter()
                .map(|a| {
                    scope.extend(&a.binds);
                    let body = conv_stmt(&a.body, scope);
                    scope.truncate(scope.len() - a.binds.len());
                    SAlt { pat: conv_pat(&a.pat), body }
                })
                .collect();
            scope.pop();
            Stmt::Case(e, alts)
        }
        M::Jump(t, args) => Stmt::Jump(*t, args.iter().map(|a| conv(a, scope)).collect()),
        M::Return(_) => Stmt::Return,
        M::Residual(e) => Stmt::Residual(conv(e, scope)),
    })
}
