//! Closed forms: counting loops that accumulate polynomials become formulas.
//!
//! A self-recursive function of the shape
//!
//! ```text
//! h acc.. i n.. = case i `cmp` n of
//!     exit -> e                        -- no call to h
//!     loop -> h (acc + T(i)).. (i ± 1) n..
//! ```
//!
//! where each `T` is a polynomial of degree at most 2 in the counter `i`
//! (literal coefficients), runs `k` times for a `k` computable from `i` and
//! `n`, and each accumulator ends as `acc + Σ_{j<k} T(i ± j)`. With the
//! binomial sums `Σ j = C(k,2)` and `Σ j² = 2·C(k,3) + C(k,2)` this is a
//! formula. `Int` arithmetic wraps, and so do the formulas: `C(k,2)` halves
//! the even factor before multiplying, and `C(k,3)` divides by 3 through its
//! inverse modulo 2^64, so the result is exactly what the loop computes.
//!
//! The loop stays as the fallback for the cases where the formula would not
//! match it: a trip count beyond 2^63, or a bound of `maxBound` with `<=`
//! (which never terminates).

use crate::builtins::Builtin;
use crate::core::*;

pub fn run(p: &mut Program) -> usize {
    let mut n = 0;
    for g in 0..p.globals.len() {
        if let Some(body) = rewrite(p, g as GlobalId) {
            p.globals[g].body = body;
            n += 1;
        }
    }
    n
}

type Poly = [i64; 3];

fn padd(a: Poly, b: Poly) -> Poly {
    [a[0].wrapping_add(b[0]), a[1].wrapping_add(b[1]), a[2].wrapping_add(b[2])]
}

fn pneg(a: Poly) -> Poly {
    [a[0].wrapping_neg(), a[1].wrapping_neg(), a[2].wrapping_neg()]
}

fn pmul(a: Poly, b: Poly) -> Option<Poly> {
    let mut r = [0i64; 5];
    for i in 0..3 {
        for j in 0..3 {
            r[i + j] = r[i + j].wrapping_add(a[i].wrapping_mul(b[j]));
        }
    }
    (r[3] == 0 && r[4] == 0).then_some([r[0], r[1], r[2]])
}

/// `e` as a polynomial in `i`.
fn poly(e: &Expr, i: VarId) -> Option<Poly> {
    match e {
        Expr::Lit(Lit::Int(n)) => Some([*n, 0, 0]),
        Expr::Var(v) if *v == i => Some([0, 1, 0]),
        Expr::App(h, xs) => match (&**h, xs.as_slice()) {
            (Expr::Builtin(Builtin::AddInt), [a, b]) => Some(padd(poly(a, i)?, poly(b, i)?)),
            (Expr::Builtin(Builtin::SubInt), [a, b]) => Some(padd(poly(a, i)?, pneg(poly(b, i)?))),
            (Expr::Builtin(Builtin::MulInt), [a, b]) => pmul(poly(a, i)?, poly(b, i)?),
            (Expr::Builtin(Builtin::NegateInt), [a]) => Some(pneg(poly(a, i)?)),
            _ => None,
        },
        _ => None,
    }
}

/// `e` as `ca·acc + T(i)`.
fn lin(e: &Expr, acc: VarId, i: VarId) -> Option<(i64, Poly)> {
    match e {
        Expr::Var(v) if *v == acc => Some((1, [0, 0, 0])),
        Expr::App(h, xs) => match (&**h, xs.as_slice()) {
            (Expr::Builtin(Builtin::AddInt), [a, b]) => {
                let ((x, p), (y, q)) = (lin(a, acc, i)?, lin(b, acc, i)?);
                Some((x + y, padd(p, q)))
            }
            (Expr::Builtin(Builtin::SubInt), [a, b]) => {
                let ((x, p), (y, q)) = (lin(a, acc, i)?, lin(b, acc, i)?);
                Some((x - y, padd(p, pneg(q))))
            }
            (Expr::Builtin(Builtin::NegateInt), [a]) => {
                let (x, p) = lin(a, acc, i)?;
                Some((-x, pneg(p)))
            }
            _ if !e.occurs(acc) => Some((0, poly(e, i)?)),
            _ => None,
        },
        _ => Some((0, poly(e, i)?)),
    }
}

enum Param {
    Invariant,
    /// `p ± 1`.
    Counter(i64),
    /// Anything else: must be `p + T(i)` (checked once the counter is known).
    Acc(Expr),
}

fn bi(b: Builtin, xs: Vec<Expr>) -> Expr {
    Expr::App(Box::new(Expr::Builtin(b)), xs)
}

fn int(n: i64) -> Expr {
    Expr::Lit(Lit::Int(n))
}

fn rewrite(p: &mut Program, g: GlobalId) -> Option<Expr> {
    let gbody = p.globals[g as usize].body.clone();
    let Expr::Lam(ps, body) = &gbody else { return None };
    let Expr::Case(s, w, alts) = &**body else { return None };
    let Expr::App(h, cmp_args) = &**s else { return None };
    let Expr::Builtin(cmp) = **h else { return None };
    if !matches!(cmp, Builtin::LtInt | Builtin::LeInt | Builtin::EqInt) || cmp_args.len() != 2 {
        return None;
    }
    if alts.iter().any(|a| a.body.occurs(*w)) {
        return None;
    }
    let (t, f) = (p.wired.true_, p.wired.false_);
    let pick = |c: ConId| {
        alts.iter().find(|a| a.pat == Pat::Con(c)).or_else(|| alts.iter().find(|a| a.pat == Pat::Default)).map(|a| &a.body)
    };
    let (on_true, on_false) = (pick(t)?, pick(f)?);
    let calls_self = |e: &Expr| {
        let mut gs = Vec::new();
        e.globals(&mut gs);
        gs.contains(&g)
    };
    let is_loop = |e: &Expr| matches!(e, Expr::App(h, xs) if matches!(**h, Expr::Global(x) if x == g) && xs.len() == ps.len());
    let (loop_on_true, step, exit) = if is_loop(on_true) && !calls_self(on_false) {
        (true, on_true, on_false)
    } else if is_loop(on_false) && !calls_self(on_true) {
        (false, on_false, on_true)
    } else {
        return None;
    };
    let Expr::App(_, args) = step else { unreachable!() };

    // Classify parameters.
    let var = |e: &Expr, v: VarId| matches!(e, Expr::Var(x) if *x == v);
    let mut kinds = Vec::new();
    for (pv, a) in ps.iter().zip(args) {
        let k = if var(a, *pv) {
            Param::Invariant
        } else if let Expr::App(h, xs) = a {
            match (&**h, xs.as_slice()) {
                (Expr::Builtin(Builtin::AddInt), [x, Expr::Lit(Lit::Int(c))]) if var(x, *pv) && c.abs() == 1 => Param::Counter(*c),
                (Expr::Builtin(Builtin::AddInt), [Expr::Lit(Lit::Int(c)), x]) if var(x, *pv) && c.abs() == 1 => Param::Counter(*c),
                (Expr::Builtin(Builtin::SubInt), [x, Expr::Lit(Lit::Int(c))]) if var(x, *pv) && c.abs() == 1 => Param::Counter(-*c),
                _ => Param::Acc(a.clone()),
            }
        } else {
            return None;
        };
        kinds.push(k);
    }
    let counters: Vec<usize> = (0..ps.len()).filter(|&j| matches!(kinds[j], Param::Counter(_))).collect();
    let [ci] = counters.as_slice() else { return None };
    let Param::Counter(c) = kinds[*ci] else { unreachable!() };
    let i = ps[*ci];
    let mut accs: Vec<(usize, Poly)> = Vec::new();
    for (j, k) in kinds.iter().enumerate() {
        if let Param::Acc(t) = k {
            // `acc + T(i)` in any arrangement: linear in acc, coefficient 1.
            let (ca, pl) = lin(t, ps[j], i)?;
            if ca != 1 {
                return None;
            }
            accs.push((j, pl));
        }
    }
    if accs.is_empty() {
        return None;
    }

    // The loop condition, as "continue while lhs < rhs" (or <=, or !=).
    let invariant = |e: &Expr| match e {
        Expr::Lit(Lit::Int(_)) => true,
        Expr::Var(v) => ps.iter().position(|x| x == v).is_some_and(|j| matches!(kinds[j], Param::Invariant)),
        _ => false,
    };
    let (x, y) = (&cmp_args[0], &cmp_args[1]);
    #[derive(PartialEq)]
    enum Cond {
        Lt,
        Le,
        Ne,
    }
    let (cond, lhs, rhs) = match (cmp, loop_on_true) {
        (Builtin::LtInt, true) => (Cond::Lt, x, y),
        (Builtin::LeInt, true) => (Cond::Le, x, y),
        (Builtin::LtInt, false) => (Cond::Le, y, x),
        (Builtin::LeInt, false) => (Cond::Lt, y, x),
        (Builtin::EqInt, false) => (Cond::Ne, x, y),
        _ => return None,
    };
    let iv = Expr::Var(i);
    // n: the bound; up: the counter is on the left and counts up.
    let (n, up) = if var(lhs, i) && invariant(rhs) {
        (rhs.clone(), true)
    } else if var(rhs, i) && invariant(lhs) {
        (lhs.clone(), false)
    } else {
        return None;
    };
    if cond != Cond::Ne && up != (c == 1) {
        return None;
    }
    let dist = if c == 1 { bi(Builtin::SubInt, vec![n.clone(), iv.clone()]) } else { bi(Builtin::SubInt, vec![iv.clone(), n.clone()]) };

    let fresh_var = |p: &mut Program, s: &str| fresh(&mut p.vars, s);
    let k = fresh_var(p, "k");
    let c2 = fresh_var(p, "c2");
    let c3 = fresh_var(p, "c3");
    let (bt, bf) = (p.wired.true_, p.wired.false_);
    let if_ = |cnd: Expr, yes: Expr, no: Expr| {
        Expr::Case(
            Box::new(cnd),
            u32::MAX, // replaced below with a fresh binder
            vec![Alt { pat: Pat::Con(bt), binds: vec![], body: yes }, Alt { pat: Pat::Con(bf), binds: vec![], body: no }],
        )
    };
    // Trip count.
    let (lo, hi) = if c == 1 { (iv.clone(), n.clone()) } else { (n.clone(), iv.clone()) };
    let trip = match cond {
        Cond::Lt => if_(bi(Builtin::LtInt, vec![lo, hi]), dist.clone(), int(0)),
        Cond::Le => if_(bi(Builtin::LeInt, vec![lo, hi]), bi(Builtin::AddInt, vec![dist.clone(), int(1)]), int(0)),
        Cond::Ne => dist.clone(),
    };
    let kv = Expr::Var(k);
    // C(k,2), exact modulo 2^64.
    let half = |e: Expr| bi(Builtin::QuotInt, vec![e, int(2)]);
    let km1 = bi(Builtin::SubInt, vec![kv.clone(), int(1)]);
    let c2e = if_(
        bi(Builtin::EqInt, vec![bi(Builtin::RemInt, vec![kv.clone(), int(2)]), int(0)]),
        bi(Builtin::MulInt, vec![half(kv.clone()), km1.clone()]),
        bi(Builtin::MulInt, vec![kv.clone(), half(km1)]),
    );
    const INV3: i64 = -6148914691236517205; // 3 * INV3 == 1 (mod 2^64)
    let c3e = bi(
        Builtin::MulInt,
        vec![bi(Builtin::MulInt, vec![Expr::Var(c2), bi(Builtin::SubInt, vec![kv.clone(), int(2)])]), int(INV3)],
    );
    let mul = |a: Expr, b: Expr| bi(Builtin::MulInt, vec![a, b]);
    let add = |a: Expr, b: Expr| bi(Builtin::AddInt, vec![a, b]);
    let mut m = std::collections::HashMap::new();
    let mut need3 = false;
    for (j, [t0, t1, t2]) in &accs {
        // Σ_{j<k} T(i + c·j) = A·k + B·C(k,2) + t2·(2·C(k,3) + C(k,2))
        let a = add(add(int(*t0), mul(int(*t1), iv.clone())), mul(int(*t2), mul(iv.clone(), iv.clone())));
        let b = mul(int(c), add(int(*t1), mul(int(t2.wrapping_mul(2)), iv.clone())));
        let mut sum = add(mul(a, kv.clone()), mul(b, Expr::Var(c2)));
        if *t2 != 0 {
            need3 = true;
            sum = add(sum, mul(int(*t2), add(mul(int(2), Expr::Var(c3)), Expr::Var(c2))));
        }
        m.insert(ps[*j], add(Expr::Var(ps[*j]), sum));
    }
    m.insert(i, add(iv.clone(), mul(int(c), kv.clone())));
    let mut formula = exit.clone();
    subst(&mut formula, &m);
    // Strict bindings: `case e of v { _ -> body }`.
    let bind = |v: VarId, e: Expr, body: Expr| Expr::Case(Box::new(e), v, vec![Alt { pat: Pat::Default, binds: vec![], body }]);
    if need3 {
        formula = bind(c3, c3e, formula);
    }
    formula = bind(c2, c2e, formula);
    let orig = (**body).clone();
    let orig2 = clone_fresh(&orig, &mut p.vars);
    // Fallbacks: a trip count that does not fit, or a loop that never ends.
    let mut guarded = if_(bi(Builtin::LeInt, vec![int(0), kv.clone()]), formula, orig);
    if cond == Cond::Le {
        let edge = if up { i64::MAX } else { i64::MIN };
        guarded = if_(bi(Builtin::EqInt, vec![n.clone(), int(edge)]), orig2, guarded);
    }
    let mut out = bind(k, trip, guarded);
    fix_binders(&mut out, &mut p.vars);
    Some(Expr::Lam(ps.clone(), Box::new(out)))
}

/// Give the placeholder case binders fresh names.
fn fix_binders(e: &mut Expr, vars: &mut Vec<String>) {
    match e {
        Expr::Case(s, b, alts) => {
            if *b == u32::MAX {
                *b = fresh(vars, "w");
            }
            fix_binders(s, vars);
            alts.iter_mut().for_each(|a| fix_binders(&mut a.body, vars));
        }
        Expr::App(h, xs) => {
            fix_binders(h, vars);
            xs.iter_mut().for_each(|x| fix_binders(x, vars));
        }
        Expr::Lam(_, b) => fix_binders(b, vars),
        Expr::Let(_, r, b) => {
            fix_binders(r, vars);
            fix_binders(b, vars);
        }
        Expr::LetRec(bs, b) => {
            bs.iter_mut().for_each(|(_, r)| fix_binders(r, vars));
            fix_binders(b, vars);
        }
        _ => {}
    }
}
