//! Lists built by accumulation become contiguous buffers.
//!
//! The commonest list that fusion cannot remove is the accumulated one:
//!
//! ```text
//! build i acc = if i <= 0 then acc else build (i - 1) (i : acc)
//! walk (x : xs) s = walk xs (s + x) ; walk [] s = s
//! main = ... walk (build n []) 0 ...
//! ```
//!
//! The producer conses onto an accumulator and returns it; the consumer only
//! takes the list apart and hands the tail to itself. Between the two the
//! list is a stack, so it is compiled as one, C style:
//!
//! * the producer gets a copy that pushes onto a growable buffer
//!   (`ArrPush acc x`; in place, since the accumulator is never shared: the
//!   runtime copies first if it ever is),
//! * the consumer gets a copy that walks the buffer by index: the list
//!   `xs` becomes the length `i` of the stack it still denotes, `case xs`
//!   becomes `case i == 0`, the head is `ArrAt buf (i - 1)` and the tail
//!   `i - 1`. The buffer is read only, so the index form is correct however
//!   the consumer uses the tail (strictly, lazily, more than once).
//!
//! One allocation (amortised) instead of one cell per element, values
//! contiguous in memory, and the whole buffer freed at once.

use std::collections::HashMap;

use crate::builtins::Builtin;
use crate::core::*;

pub fn run(p: &mut Program) -> usize {
    let mut b = Buffers { producers: HashMap::new(), consumers: HashMap::new(), sites: 0 };
    let n = p.globals.len();
    for g in 0..n {
        if p.globals[g].spec.is_some() {
            continue;
        }
        let mut body = std::mem::replace(&mut p.globals[g].body, Expr::Erased);
        b.expr(p, &mut body);
        p.globals[g].body = body;
    }
    b.sites
}

struct Buffers {
    /// (function, accumulator parameter) ↦ its pushing copy.
    producers: HashMap<(GlobalId, usize), Option<GlobalId>>,
    /// (function, list parameter) ↦ its indexing copy.
    consumers: HashMap<(GlobalId, usize), Option<GlobalId>>,
    sites: usize,
}

fn bi(b: Builtin, xs: Vec<Expr>) -> Expr {
    Expr::App(Box::new(Expr::Builtin(b)), xs)
}

fn params(p: &Program, g: GlobalId) -> Option<&[VarId]> {
    match &p.globals[g as usize].body {
        Expr::Lam(ps, _) => Some(ps),
        _ => None,
    }
}

impl Buffers {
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
        if let Some(r) = self.site(p, e) {
            *e = r;
            self.sites += 1;
        }
    }

    /// `walk .. (build .. [] ..) ..`  ==>
    /// `let buf = build' .. (ArrNew 0) .. in walk' .. (ArrLen buf) .. buf`
    fn site(&mut self, p: &mut Program, e: &Expr) -> Option<Expr> {
        let Expr::App(h, cargs) = e else { return None };
        let Expr::Global(c) = **h else { return None };
        let n = params(p, c)?.len();
        if cargs.len() < n {
            return None;
        }
        for j in 0..n {
            let Expr::App(ph, pargs) = &cargs[j] else { continue };
            let Expr::Global(g) = **ph else { continue };
            if params(p, g).is_none_or(|ps| ps.len() != pargs.len()) {
                continue;
            }
            for k in 0..pargs.len() {
                if !matches!(pargs[k], Expr::Con(nil) if nil == p.wired.nil) {
                    continue;
                }
                let Some(build) = self.producer(p, g, k) else { continue };
                let Some(walk) = self.consumer(p, c, j) else { continue };
                let buf = fresh(&mut p.vars, "buf");
                let mut pargs = pargs.clone();
                pargs[k] = bi(Builtin::ArrNew, vec![Expr::Lit(Lit::Int(0))]);
                let mut args = cargs[..n].to_vec();
                args[j] = bi(Builtin::ArrLen, vec![Expr::Var(buf)]);
                args.push(Expr::Var(buf));
                args.extend(cargs[n..].iter().cloned());
                let made = Expr::App(Box::new(Expr::Global(build)), pargs);
                return Some(Expr::Let(buf, Box::new(made), Box::new(Expr::App(Box::new(Expr::Global(walk)), args))));
            }
        }
        None
    }

    // Producers ------------------------------------------------------------

    fn producer(&mut self, p: &mut Program, g: GlobalId, k: usize) -> Option<GlobalId> {
        if let Some(r) = self.producers.get(&(g, k)) {
            return *r;
        }
        let r = self.make_producer(p, g, k);
        self.producers.insert((g, k), r);
        r
    }

    fn make_producer(&mut self, p: &mut Program, g: GlobalId, k: usize) -> Option<GlobalId> {
        let Expr::Lam(ps, body) = &p.globals[g as usize].body else { return None };
        let acc = Acc { g, n: ps.len(), k, xs: ps[k], cons: p.wired.cons };
        let mut pushes = 0;
        if !acc.ok(body, &mut pushes) || pushes == 0 {
            return None;
        }
        let h = p.globals.len() as GlobalId;
        let name = format!("{}.buf{h}", p.globals[g as usize].name);
        let lifted = p.globals[g as usize].lifted;
        let Expr::Lam(ps, body) = clone_fresh(&p.globals[g as usize].body, &mut p.vars) else { unreachable!() };
        let acc = Acc { xs: ps[k], ..acc };
        let body = acc.push(*body, h);
        p.globals.push(Global { name, body: Expr::Lam(ps, Box::new(body)), lifted, spec: None });
        Some(h)
    }

    // Consumers ------------------------------------------------------------

    fn consumer(&mut self, p: &mut Program, c: GlobalId, j: usize) -> Option<GlobalId> {
        if let Some(r) = self.consumers.get(&(c, j)) {
            return *r;
        }
        let r = self.make_consumer(p, c, j);
        self.consumers.insert((c, j), r);
        r
    }

    fn make_consumer(&mut self, p: &mut Program, c: GlobalId, j: usize) -> Option<GlobalId> {
        let Expr::Lam(ps, body) = &p.globals[c as usize].body else { return None };
        let w = Walk { c, n: ps.len(), j, ys: ps[j], nil: p.wired.nil, cons: p.wired.cons };
        if !w.ok(body, &mut Vec::new()) {
            return None;
        }
        let h = p.globals.len() as GlobalId;
        let name = format!("{}.walk{h}", p.globals[c as usize].name);
        let lifted = p.globals[c as usize].lifted;
        let Expr::Lam(mut ps, body) = clone_fresh(&p.globals[c as usize].body, &mut p.vars) else { unreachable!() };
        let w = Walk { ys: ps[j], ..w };
        let i = fresh(&mut p.vars, "i");
        let buf = fresh(&mut p.vars, "buf");
        let ix = Ix { i, buf, h, true_: p.wired.true_, false_: p.wired.false_ };
        let body = w.index(*body, &ix, &mut Vec::new());
        ps[j] = i;
        ps.push(buf);
        p.globals.push(Global { name, body: Expr::Lam(ps, Box::new(body)), lifted, spec: None });
        Some(h)
    }
}

/// A producer: function `g` of `n` parameters, accumulator `xs` at `k`.
#[derive(Clone, Copy)]
struct Acc {
    g: GlobalId,
    n: usize,
    k: usize,
    xs: VarId,
    cons: ConId,
}

impl Acc {
    fn self_call<'e>(&self, e: &'e Expr) -> Option<&'e [Expr]> {
        match e {
            Expr::App(h, args) if matches!(**h, Expr::Global(f) if f == self.g) && args.len() == self.n => Some(args),
            _ => None,
        }
    }

    /// `acc` as the pushed tail: `x : acc`.
    fn push_of<'e>(&self, e: &'e Expr) -> Option<&'e Expr> {
        match e {
            Expr::App(h, ys) if matches!(**h, Expr::Con(c) if c == self.cons) && ys.len() == 2 && matches!(ys[1], Expr::Var(v) if v == self.xs) => {
                (!ys[0].occurs(self.xs)).then_some(&ys[0])
            }
            _ => None,
        }
    }

    /// Every result of `e` (in tail position) is the accumulator, or a self
    /// call passing it on (pushed onto or not), or an error; the accumulator
    /// is used nowhere else.
    fn ok(&self, e: &Expr, pushes: &mut usize) -> bool {
        if let Some(args) = self.self_call(e) {
            return args.iter().enumerate().all(|(i, a)| {
                if i != self.k {
                    return !a.occurs(self.xs);
                }
                if matches!(a, Expr::Var(v) if *v == self.xs) {
                    return true;
                }
                let push = self.push_of(a).is_some();
                *pushes += push as usize;
                push
            });
        }
        match e {
            Expr::Var(v) => *v == self.xs,
            Expr::App(h, _) if matches!(**h, Expr::Builtin(Builtin::Panic | Builtin::RuntimeError)) => !e.occurs(self.xs),
            Expr::Case(s, _, alts) => !s.occurs(self.xs) && alts.iter().all(|a| self.ok(&a.body, pushes)),
            Expr::Let(_, r, b) => !r.occurs(self.xs) && self.ok(b, pushes),
            Expr::LetRec(bs, b) => bs.iter().all(|(_, r)| !r.occurs(self.xs)) && self.ok(b, pushes),
            _ => false,
        }
    }

    /// The copy: self calls go to `h`, and `x : acc` is `ArrPush acc x`.
    fn push(&self, e: Expr, h: GlobalId) -> Expr {
        if self.self_call(&e).is_some() {
            let Expr::App(_, mut args) = e else { unreachable!() };
            if let Some(x) = self.push_of(&args[self.k]) {
                args[self.k] = bi(Builtin::ArrPush, vec![Expr::Var(self.xs), x.clone()]);
            }
            return Expr::App(Box::new(Expr::Global(h)), args);
        }
        match e {
            Expr::Case(s, b, alts) => Expr::Case(s, b, alts.into_iter().map(|a| Alt { body: self.push(a.body, h), ..a }).collect()),
            Expr::Let(x, r, b) => Expr::Let(x, r, Box::new(self.push(*b, h))),
            Expr::LetRec(bs, b) => Expr::LetRec(bs, Box::new(self.push(*b, h))),
            e => e,
        }
    }
}

/// A consumer: function `c` of `n` parameters, list `ys` at `j`.
#[derive(Clone, Copy)]
struct Walk {
    c: GlobalId,
    n: usize,
    j: usize,
    ys: VarId,
    nil: ConId,
    cons: ConId,
}

/// The consumer's copy: index `i`, buffer `buf`, the copy itself `h`.
struct Ix {
    i: VarId,
    buf: VarId,
    h: GlobalId,
    true_: ConId,
    false_: ConId,
}

impl Walk {
    /// A self call passing a tail on (one of `tails`) as the list.
    fn tail_call<'e>(&self, e: &'e Expr, tails: &[VarId]) -> Option<&'e [Expr]> {
        match e {
            Expr::App(h, args)
                if matches!(**h, Expr::Global(f) if f == self.c)
                    && args.len() >= self.n
                    && matches!(args[self.j], Expr::Var(t) if tails.contains(&t)) =>
            {
                Some(args)
            }
            _ => None,
        }
    }

    /// The list is only taken apart (`case ys of [] -> ..; y : t -> ..`),
    /// and each tail `t` only passed back as the list of a self call.
    fn ok(&self, e: &Expr, tails: &mut Vec<VarId>) -> bool {
        if let Some(args) = self.tail_call(e, tails) {
            return args.iter().enumerate().all(|(i, a)| i == self.j || self.ok(a, tails));
        }
        match e {
            Expr::Var(v) => *v != self.ys && !tails.contains(v),
            Expr::Case(s, b, alts) if matches!(**s, Expr::Var(v) if v == self.ys) => {
                let before = tails.len();
                let ok = alts.iter().all(|a| {
                    if a.body.occurs(*b) {
                        return false;
                    }
                    match a.pat {
                        Pat::Con(c) if c == self.nil => {}
                        Pat::Con(c) if c == self.cons && a.binds.len() == 2 => tails.push(a.binds[1]),
                        Pat::Default => {}
                        _ => return false,
                    }
                    self.ok(&a.body, tails)
                });
                tails.truncate(before);
                ok
            }
            Expr::App(h, xs) => self.ok(h, tails) && xs.iter().all(|x| self.ok(x, tails)),
            Expr::Lam(_, b) => self.ok(b, tails),
            Expr::Let(_, r, b) => self.ok(r, tails) && self.ok(b, tails),
            Expr::LetRec(bs, b) => bs.iter().all(|(_, r)| self.ok(r, tails)) && self.ok(b, tails),
            Expr::Case(s, _, alts) => self.ok(s, tails) && alts.iter().all(|a| self.ok(&a.body, tails)),
            _ => true,
        }
    }

    fn index(&self, e: Expr, ix: &Ix, tails: &mut Vec<VarId>) -> Expr {
        if self.tail_call(&e, tails).is_some() {
            let Expr::App(_, args) = e else { unreachable!() };
            let mut args: Vec<Expr> = args.into_iter().map(|a| self.index(a, ix, tails)).collect();
            args.insert(self.n, Expr::Var(ix.buf));
            return Expr::App(Box::new(Expr::Global(ix.h)), args);
        }
        match e {
            Expr::Case(s, b, alts) if matches!(*s, Expr::Var(v) if v == self.ys) => {
                let test = bi(Builtin::EqInt, vec![Expr::Var(ix.i), Expr::Lit(Lit::Int(0))]);
                let alts = alts
                    .into_iter()
                    .map(|a| match a.pat {
                        Pat::Con(c) if c == self.nil => Alt { pat: Pat::Con(ix.true_), binds: Vec::new(), body: self.index(a.body, ix, tails) },
                        Pat::Con(_) => {
                            let (y, t) = (a.binds[0], a.binds[1]);
                            tails.push(t);
                            let body = self.index(a.body, ix, tails);
                            tails.pop();
                            let tail = bi(Builtin::SubInt, vec![Expr::Var(ix.i), Expr::Lit(Lit::Int(1))]);
                            let head = bi(Builtin::ArrAt, vec![Expr::Var(ix.buf), Expr::Var(t)]);
                            let body = Expr::Let(t, Box::new(tail), Box::new(Expr::Let(y, Box::new(head), Box::new(body))));
                            Alt { pat: Pat::Con(ix.false_), binds: Vec::new(), body }
                        }
                        _ => Alt { body: self.index(a.body, ix, tails), ..a },
                    })
                    .collect();
                Expr::Case(Box::new(test), b, alts)
            }
            Expr::App(h, xs) => Expr::App(Box::new(self.index(*h, ix, tails)), xs.into_iter().map(|x| self.index(x, ix, tails)).collect()),
            Expr::Lam(ps, b) => Expr::Lam(ps, Box::new(self.index(*b, ix, tails))),
            Expr::Let(x, r, b) => Expr::Let(x, Box::new(self.index(*r, ix, tails)), Box::new(self.index(*b, ix, tails))),
            Expr::LetRec(bs, b) => {
                Expr::LetRec(bs.into_iter().map(|(x, r)| (x, self.index(r, ix, tails))).collect(), Box::new(self.index(*b, ix, tails)))
            }
            Expr::Case(s, b, alts) => Expr::Case(
                Box::new(self.index(*s, ix, tails)),
                b,
                alts.into_iter().map(|a| Alt { body: self.index(a.body, ix, tails), ..a }).collect(),
            ),
            e => e,
        }
    }
}
