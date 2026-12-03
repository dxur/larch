//! Specialisation on static function arguments.
//!
//! A call `f d xs` whose argument `d` is static — closed, made only of
//! globals and builtins, like a type class dictionary (`$fEqList #EqChar`) or
//! a known function (`map show`) — becomes a call to a copy of `f` with `d`
//! substituted: `f[d] xs`. Copies are memoised on `f` and the static
//! arguments, so a recursion that passes the same `d` along (directly, or
//! through a dictionary rebuilt from it) folds back onto the copy, and the
//! simplifier then sees a plain first-order loop: `==` on strings becomes
//! a direct recursion comparing characters with `#EqChar`.
//!
//! This is defunctionalisation at compile time: no closure, dictionary or
//! unknown call is left where the function was known.

use std::collections::HashMap;

use crate::core::*;

/// Nesting of a static argument (`f (g h)` is 2), copies per program, and
/// the largest body copied.
const MAX_NEST: usize = 3;
const MAX_COPIES: usize = 400;
const MAX_BODY: usize = 4000;

pub fn specialise(p: &mut Program) -> usize {
    let mut s = Spec { memo: HashMap::new(), copies: 0 };
    let n = p.globals.len();
    for g in 0..n {
        if p.globals[g].spec.is_some() {
            continue;
        }
        let mut body = std::mem::replace(&mut p.globals[g].body, Expr::Erased);
        s.expr(p, &mut body);
        p.globals[g].body = body;
    }
    s.copies
}

struct Spec {
    memo: HashMap<String, GlobalId>,
    copies: usize,
}

impl Spec {
    fn expr(&mut self, p: &mut Program, e: &mut Expr) {
        match e {
            Expr::App(h, xs) => {
                self.expr(p, h);
                xs.iter_mut().for_each(|x| self.expr(p, x));
            }
            Expr::Lam(_, b) => self.expr(p, b),
            Expr::Let(_, r, b) => {
                self.expr(p, r);
                self.expr(p, b);
            }
            Expr::LetRec(bs, b) => {
                bs.iter_mut().for_each(|(_, r)| self.expr(p, r));
                self.expr(p, b);
            }
            Expr::Case(s, _, alts) => {
                self.expr(p, s);
                alts.iter_mut().for_each(|a| self.expr(p, &mut a.body));
            }
            _ => {}
        }
        if let Some(r) = self.call(p, e) {
            *e = r;
        }
    }

    /// A call with static arguments, redirected to its copy.
    fn call(&mut self, p: &mut Program, e: &Expr) -> Option<Expr> {
        let Expr::App(h, xs) = e else { return None };
        let Expr::Global(f) = **h else { return None };
        let g = &p.globals[f as usize];
        if g.spec.is_some() {
            return None;
        }
        let Expr::Lam(ps, body) = &g.body else { return None };
        if xs.len() < ps.len() || body.size() > MAX_BODY {
            return None;
        }
        let fixed: Vec<bool> = xs[..ps.len()].iter().map(|x| is_static(p, x, 0)).collect();
        if !fixed.contains(&true) {
            return None;
        }
        let key = format!(
            "{f}[{}]",
            xs[..ps.len()].iter().zip(&fixed).map(|(x, s)| if *s { format!("{x:?}") } else { "_".into() }).collect::<Vec<_>>().join(",")
        );
        let h = match self.memo.get(&key) {
            Some(&h) => h,
            None => {
                if self.copies >= MAX_COPIES {
                    return None;
                }
                self.copies += 1;
                let h = p.globals.len() as GlobalId;
                self.memo.insert(key, h);
                let name = format!("{}.spec{h}", g.name);
                let lifted = g.lifted;
                let Expr::Lam(ps, body) = clone_fresh(&g.body, &mut p.vars) else { unreachable!() };
                let mut keep = Vec::new();
                let mut m = HashMap::new();
                for ((v, x), s) in ps.into_iter().zip(xs).zip(&fixed) {
                    if *s {
                        m.insert(v, x.clone());
                    } else {
                        keep.push(v);
                    }
                }
                let mut body = *body;
                subst(&mut body, &m);
                p.globals.push(Global { name, body: Expr::Erased, lifted, spec: None });
                // Calls inside the copy that pass the same arguments fold
                // onto it (the memo entry exists already).
                self.expr(p, &mut body);
                p.globals[h as usize].body = if keep.is_empty() { body } else { Expr::Lam(keep, Box::new(body)) };
                h
            }
        };
        let Expr::Lam(ps, _) = &p.globals[f as usize].body else { unreachable!() };
        let rest: Vec<Expr> = xs.iter().enumerate().filter(|(i, _)| *i >= ps.len() || !fixed[*i]).map(|(_, x)| x.clone()).collect();
        Some(if rest.is_empty() { Expr::Global(h) } else { Expr::App(Box::new(Expr::Global(h)), rest) })
    }
}

/// Closed, built from globals and builtins only, and a function or a
/// dictionary rather than data.
fn is_static(p: &Program, e: &Expr, nest: usize) -> bool {
    match e {
        Expr::Builtin(_) => true,
        Expr::Global(g) => match &p.globals[*g as usize].body {
            Expr::Lam(..) | Expr::Global(_) | Expr::Builtin(_) => true,
            Expr::App(h, _) => matches!(**h, Expr::Global(_) | Expr::Builtin(_)),
            _ => false,
        },
        Expr::App(h, xs) if nest < MAX_NEST => {
            matches!(**h, Expr::Global(_) | Expr::Builtin(_)) && is_static(p, h, nest + 1) && xs.iter().all(|x| is_static(p, x, nest + 1))
        }
        _ => false,
    }
}
