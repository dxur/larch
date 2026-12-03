//! MIR: the imperative form of a program, produced by the unroller.
//!
//! A program is a set of states (basic blocks with parameters). Pure
//! computation stays as Core expressions (`let`, `case` scrutinees, effect
//! arguments); control is explicit: effects, branches and jumps.

use lhc_rt_common::Prim;

use crate::core::{ConId, Expr, Lit, Pat, Program, VarId, Wired};

pub type StateId = u32;

pub struct State {
    pub params: Vec<VarId>,
    pub body: Stmt,
}

pub enum Stmt {
    /// A pure (lazy) binding.
    Let(VarId, Expr, Box<Stmt>),
    LetRec(Vec<(VarId, Expr)>, Box<Stmt>),
    /// `result = prim(args)` against the real world.
    Effect { result: VarId, prim: Prim, args: Vec<Expr>, next: Box<Stmt> },
    /// A primitive only known at run time.
    EffectDyn { result: VarId, prim: Expr, next: Box<Stmt> },
    /// Branch on a run-time value.
    Case(Expr, VarId, Vec<SAlt>),
    Jump(StateId, Vec<Expr>),
    /// The program is done.
    Return(Expr),
    /// Not unrolled: evaluate to a program value and run it dynamically.
    Residual(Expr),
}

pub struct SAlt {
    pub pat: Pat,
    pub binds: Vec<VarId>,
    pub body: Stmt,
}

pub struct Mir {
    pub states: Vec<State>,
    pub entry: StateId,
}

impl Stmt {
    /// Visit every expression in the statement tree.
    pub fn exprs(&self, f: &mut dyn FnMut(&Expr)) {
        match self {
            Stmt::Let(_, e, n) => {
                f(e);
                n.exprs(f);
            }
            Stmt::LetRec(bs, n) => {
                bs.iter().for_each(|(_, e)| f(e));
                n.exprs(f);
            }
            Stmt::Effect { args, next, .. } => {
                args.iter().for_each(|e| f(e));
                next.exprs(f);
            }
            Stmt::EffectDyn { prim, next, .. } => {
                f(prim);
                next.exprs(f);
            }
            Stmt::Case(e, _, alts) => {
                f(e);
                alts.iter().for_each(|a| a.body.exprs(f));
            }
            Stmt::Jump(_, xs) => xs.iter().for_each(|e| f(e)),
            Stmt::Return(e) | Stmt::Residual(e) => f(e),
        }
    }

    fn jumps(&self, out: &mut Vec<StateId>) {
        match self {
            Stmt::Let(_, _, n) | Stmt::LetRec(_, n) => n.jumps(out),
            Stmt::Effect { next, .. } | Stmt::EffectDyn { next, .. } => next.jumps(out),
            Stmt::Case(_, _, alts) => alts.iter().for_each(|a| a.body.jumps(out)),
            Stmt::Jump(s, _) => out.push(*s),
            Stmt::Return(_) | Stmt::Residual(_) => {}
        }
    }

    /// Replace the jump to `target` with `body` (binding its parameters).
    fn inline(&mut self, target: StateId, st: &mut Option<State>) -> bool {
        match self {
            Stmt::Let(_, _, n) | Stmt::LetRec(_, n) => n.inline(target, st),
            Stmt::Effect { next, .. } | Stmt::EffectDyn { next, .. } => next.inline(target, st),
            Stmt::Case(_, _, alts) => alts.iter_mut().any(|a| a.body.inline(target, st)),
            Stmt::Jump(s, _) if *s == target => {
                let State { params, body } = st.take().expect("inlined twice");
                let Stmt::Jump(_, args) = std::mem::replace(self, Stmt::Return(Expr::Erased)) else { unreachable!() };
                let mut out = body;
                for (p, a) in params.into_iter().zip(args).rev() {
                    out = Stmt::Let(p, a, Box::new(out));
                }
                *self = out;
                true
            }
            _ => false,
        }
    }

    fn map_jumps(&mut self, f: &impl Fn(StateId) -> StateId) {
        match self {
            Stmt::Let(_, _, n) | Stmt::LetRec(_, n) => n.map_jumps(f),
            Stmt::Effect { next, .. } | Stmt::EffectDyn { next, .. } => next.map_jumps(f),
            Stmt::Case(_, _, alts) => alts.iter_mut().for_each(|a| a.body.map_jumps(f)),
            Stmt::Jump(s, _) => *s = f(*s),
            Stmt::Return(_) | Stmt::Residual(_) => {}
        }
    }
}

impl Stmt {
    fn uses(&self, v: VarId) -> bool {
        match self {
            Stmt::Let(_, e, n) => e.occurs(v) || n.uses(v),
            Stmt::LetRec(bs, n) => bs.iter().any(|(_, e)| e.occurs(v)) || n.uses(v),
            Stmt::Effect { args, next, .. } => args.iter().any(|a| a.occurs(v)) || next.uses(v),
            Stmt::EffectDyn { prim, next, .. } => prim.occurs(v) || next.uses(v),
            Stmt::Case(e, _, alts) => e.occurs(v) || alts.iter().any(|a| a.body.uses(v)),
            Stmt::Jump(_, args) => args.iter().any(|a| a.occurs(v)),
            Stmt::Return(e) | Stmt::Residual(e) => e.occurs(v),
        }
    }

    /// Substitute let-bound atoms (`let a = b`) into the rest.
    fn propagate_copies(&mut self, m: &mut std::collections::HashMap<VarId, Expr>, w: &Wired) {
        let sub = |e: &mut Expr, m: &std::collections::HashMap<VarId, Expr>| {
            crate::core::subst(e, m);
            fold_deep(e, w);
        };
        // A branch on a known value: take the alternative.
        if let Stmt::Case(e, b, alts) = self {
            sub(e, m);
            let pick = match &*e {
                Expr::Con(c) => alts.iter().position(|a| a.pat == Pat::Con(*c) && a.binds.is_empty()),
                Expr::Lit(l @ (Lit::Int(_) | Lit::Char(_))) => alts.iter().position(|a| matches!(&a.pat, Pat::Lit(k) if k == l)),
                _ => None,
            }
            .or_else(|| if matches!(&*e, Expr::Con(_) | Expr::Lit(Lit::Int(_) | Lit::Char(_))) { alts.iter().position(|a| a.pat == Pat::Default) } else { None });
            if let Some(i) = pick {
                let body = std::mem::replace(&mut alts[i].body, Stmt::Return(Expr::Erased));
                let (b, e) = (*b, std::mem::replace(e, Expr::Erased));
                *self = Stmt::Let(b, e, Box::new(body));
                return self.propagate_copies(m, w);
            }
        }
        match self {
            Stmt::Let(x, e, n) => {
                sub(e, m);
                if e.is_atom() {
                    m.insert(*x, e.clone());
                }
                n.propagate_copies(m, w);
            }
            Stmt::LetRec(bs, n) => {
                bs.iter_mut().for_each(|(_, e)| sub(e, m));
                n.propagate_copies(m, w);
            }
            Stmt::Effect { args, next, .. } => {
                args.iter_mut().for_each(|a| sub(a, m));
                next.propagate_copies(m, w);
            }
            Stmt::EffectDyn { prim, next, .. } => {
                sub(prim, m);
                next.propagate_copies(m, w);
            }
            Stmt::Case(e, _, alts) => {
                sub(e, m);
                alts.iter_mut().for_each(|a| a.body.propagate_copies(&mut m.clone(), w));
            }
            Stmt::Jump(_, args) => args.iter_mut().for_each(|a| sub(a, m)),
            Stmt::Return(e) | Stmt::Residual(e) => sub(e, m),
        }
    }

    /// Inside `case x of b { C ys -> .. }`, the value `C ys` is `b`: reuse
    /// it instead of allocating it again.
    fn reuse_cons(&mut self, known: &mut Vec<(ConId, Vec<VarId>, VarId)>) {
        let fix = |e: &mut Expr, known: &[(ConId, Vec<VarId>, VarId)]| reuse_in_expr(e, known);
        match self {
            Stmt::Let(_, e, n) => {
                fix(e, known);
                n.reuse_cons(known);
            }
            Stmt::LetRec(bs, n) => {
                bs.iter_mut().for_each(|(_, e)| fix(e, known));
                n.reuse_cons(known);
            }
            Stmt::Effect { args, next, .. } => {
                args.iter_mut().for_each(|a| fix(a, known));
                next.reuse_cons(known);
            }
            Stmt::EffectDyn { prim, next, .. } => {
                fix(prim, known);
                next.reuse_cons(known);
            }
            Stmt::Case(e, b, alts) => {
                fix(e, known);
                for a in alts {
                    let pushed = match a.pat {
                        Pat::Con(c) if !a.binds.is_empty() => {
                            known.push((c, a.binds.clone(), *b));
                            true
                        }
                        _ => false,
                    };
                    a.body.reuse_cons(known);
                    if pushed {
                        known.pop();
                    }
                }
            }
            Stmt::Jump(_, args) => args.iter_mut().for_each(|a| fix(a, known)),
            Stmt::Return(e) | Stmt::Residual(e) => fix(e, known),
        }
    }

    fn drop_dead_lets(&mut self) {
        loop {
            match self {
                Stmt::Let(x, _, n) if !n.uses(*x) => {
                    let n = std::mem::replace(&mut **n, Stmt::Return(Expr::Erased));
                    *self = n;
                }
                _ => break,
            }
        }
        match self {
            Stmt::Let(_, _, n) | Stmt::LetRec(_, n) => n.drop_dead_lets(),
            Stmt::Effect { next, .. } | Stmt::EffectDyn { next, .. } => next.drop_dead_lets(),
            Stmt::Case(_, _, alts) => alts.iter_mut().for_each(|a| a.body.drop_dead_lets()),
            _ => {}
        }
    }
}

fn reuse_in_expr(e: &mut Expr, known: &[(ConId, Vec<VarId>, VarId)]) {
    if known.is_empty() {
        return;
    }
    match e {
        Expr::App(f, args) => {
            reuse_in_expr(f, known);
            args.iter_mut().for_each(|a| reuse_in_expr(a, known));
            if let Expr::Con(c) = **f {
                let hit = known.iter().rev().find(|(kc, vs, _)| {
                    *kc == c && vs.len() == args.len() && vs.iter().zip(args.iter()).all(|(v, a)| matches!(a, Expr::Var(x) if x == v))
                });
                if let Some((_, _, b)) = hit {
                    *e = Expr::Var(*b);
                }
            }
        }
        Expr::Lam(_, b) => reuse_in_expr(b, known),
        Expr::Let(_, r, b) => {
            reuse_in_expr(r, known);
            reuse_in_expr(b, known);
        }
        Expr::LetRec(bs, b) => {
            bs.iter_mut().for_each(|(_, r)| reuse_in_expr(r, known));
            reuse_in_expr(b, known);
        }
        Expr::Case(s, _, alts) => {
            reuse_in_expr(s, known);
            alts.iter_mut().for_each(|a| reuse_in_expr(&mut a.body, known));
        }
        _ => {}
    }
}

impl Stmt {
    fn rewrite_exprs(&mut self, f: &impl Fn(&Expr) -> Option<Expr>) {
        match self {
            Stmt::Let(_, e, n) => {
                e.rewrite(f);
                n.rewrite_exprs(f);
            }
            Stmt::LetRec(bs, n) => {
                bs.iter_mut().for_each(|(_, e)| e.rewrite(f));
                n.rewrite_exprs(f);
            }
            Stmt::Effect { args, next, .. } => {
                args.iter_mut().for_each(|a| a.rewrite(f));
                next.rewrite_exprs(f);
            }
            Stmt::EffectDyn { prim, next, .. } => {
                prim.rewrite(f);
                next.rewrite_exprs(f);
            }
            Stmt::Case(e, _, alts) => {
                e.rewrite(f);
                alts.iter_mut().for_each(|a| a.body.rewrite_exprs(f));
            }
            Stmt::Jump(_, args) => args.iter_mut().for_each(|a| a.rewrite(f)),
            Stmt::Return(e) | Stmt::Residual(e) => e.rewrite(f),
        }
    }
}

impl Mir {
    pub fn rewrite_exprs(&mut self, f: &impl Fn(&Expr) -> Option<Expr>) {
        for s in &mut self.states {
            s.body.rewrite_exprs(f);
        }
    }

    pub fn reuse_cons(&mut self) {
        for s in &mut self.states {
            s.body.reuse_cons(&mut Vec::new());
        }
    }

    /// Substitute atoms bound by `let`, fold builtins over literals and take
    /// branches on known values.
    pub fn propagate_copies(&mut self, w: &Wired) {
        for s in &mut self.states {
            s.body.propagate_copies(&mut std::collections::HashMap::new(), w);
        }
    }

    /// Pure lets nothing reads are never forced: drop them.
    pub fn drop_dead_lets(&mut self) {
        for s in &mut self.states {
            s.body.drop_dead_lets();
        }
    }

    /// Inline states that are entered from exactly one place, then drop
    /// unreachable ones: what is left are real join points and loops.
    pub fn inline_single_use(&mut self) {
        let n = self.states.len();
        let mut slots: Vec<Option<State>> = std::mem::take(&mut self.states).into_iter().map(Some).collect();
        loop {
            let mut count = vec![0usize; n];
            count[self.entry as usize] += 1;
            let mut inside_self = vec![false; n];
            for (i, s) in slots.iter().enumerate() {
                if let Some(s) = s {
                    let mut js = Vec::new();
                    s.body.jumps(&mut js);
                    for j in js {
                        count[j as usize] += 1;
                        if j as usize == i {
                            inside_self[i] = true;
                        }
                    }
                }
            }
            let Some(t) = (0..n).find(|&t| slots[t].is_some() && count[t] == 1 && !inside_self[t] && t != self.entry as usize) else {
                break;
            };
            let mut st = slots[t].take();
            for i in 0..n {
                if let Some(s) = slots[i].as_mut() {
                    if s.body.inline(t as StateId, &mut st) {
                        break;
                    }
                }
            }
            assert!(st.is_none(), "state S{t} had a use but was not inlined");
        }
        // Drop unreachable states and renumber.
        let mut live = vec![false; n];
        let mut stack = vec![self.entry];
        while let Some(s) = stack.pop() {
            if std::mem::replace(&mut live[s as usize], true) {
                continue;
            }
            if let Some(st) = &slots[s as usize] {
                st.body.jumps(&mut stack);
            }
        }
        let mut new_ix = vec![u32::MAX; n];
        let mut k = 0;
        for i in 0..n {
            if live[i] {
                new_ix[i] = k;
                k += 1;
            }
        }
        for (i, s) in slots.into_iter().enumerate() {
            if live[i] {
                let mut s = s.unwrap();
                s.body.map_jumps(&|x| new_ix[x as usize]);
                self.states.push(s);
            }
        }
        self.entry = new_ix[self.entry as usize];
    }

    pub fn pretty(&self, p: &Program) -> String {
        let mut out = String::new();
        for (i, s) in self.states.iter().enumerate() {
            let params: Vec<String> = s.params.iter().map(|v| p.var_name(*v)).collect();
            out.push_str(&format!("S{i}({}){}:\n", params.join(", "), if i as u32 == self.entry { "  -- entry" } else { "" }));
            pp_stmt(&s.body, p, 1, &mut out);
            out.push('\n');
        }
        out
    }
}

fn pp_stmt(s: &Stmt, p: &Program, ind: usize, out: &mut String) {
    let pad = "  ".repeat(ind);
    match s {
        Stmt::Let(x, e, n) => {
            out.push_str(&format!("{pad}let {} = {}\n", p.var_name(*x), p.pp_expr(e, ind + 2)));
            pp_stmt(n, p, ind, out);
        }
        Stmt::LetRec(bs, n) => {
            for (x, e) in bs {
                out.push_str(&format!("{pad}letrec {} = {}\n", p.var_name(*x), p.pp_expr(e, ind + 2)));
            }
            pp_stmt(n, p, ind, out);
        }
        Stmt::Effect { result, prim, args, next } => {
            let args: Vec<String> = args.iter().map(|a| p.pp_expr(a, ind + 2)).collect();
            out.push_str(&format!("{pad}{} <- {prim:?}({})\n", p.var_name(*result), args.join(", ")));
            pp_stmt(next, p, ind, out);
        }
        Stmt::EffectDyn { result, prim, next } => {
            out.push_str(&format!("{pad}{} <- dynamic {}\n", p.var_name(*result), p.pp_expr(prim, ind + 2)));
            pp_stmt(next, p, ind, out);
        }
        Stmt::Case(e, b, alts) => {
            out.push_str(&format!("{pad}case {} of {}\n", p.pp_expr(e, ind + 2), p.var_name(*b)));
            for a in alts {
                let pat = p.pp_pat(&a.pat, &a.binds);
                out.push_str(&format!("{pad}  {pat} ->\n"));
                pp_stmt(&a.body, p, ind + 2, out);
            }
        }
        Stmt::Jump(t, args) => {
            let args: Vec<String> = args.iter().map(|a| p.pp_expr(a, ind + 2)).collect();
            out.push_str(&format!("{pad}goto S{t}({})\n", args.join(", ")));
        }
        Stmt::Return(e) => out.push_str(&format!("{pad}return {}\n", p.pp_expr(e, ind + 2))),
        Stmt::Residual(e) => out.push_str(&format!("{pad}residual {}\n", p.pp_expr(e, ind + 2))),
    }
}

/// Fold builtins applied to literals, innermost first.
fn fold_deep(e: &mut Expr, w: &Wired) {
    match e {
        Expr::App(h, xs) => {
            fold_deep(h, w);
            xs.iter_mut().for_each(|x| fold_deep(x, w));
            if let Expr::Builtin(b) = **h {
                if xs.len() == b.arity() as usize {
                    if let Some(v) = crate::simplify::fold(w, b, xs) {
                        *e = v;
                    }
                }
            }
        }
        Expr::Lam(_, b) => fold_deep(b, w),
        Expr::Let(_, r, b) => {
            fold_deep(r, w);
            fold_deep(b, w);
        }
        Expr::LetRec(bs, b) => {
            bs.iter_mut().for_each(|(_, r)| fold_deep(r, w));
            fold_deep(b, w);
        }
        Expr::Case(s, _, alts) => {
            fold_deep(s, w);
            alts.iter_mut().for_each(|a| fold_deep(&mut a.body, w));
        }
        _ => {}
    }
}
