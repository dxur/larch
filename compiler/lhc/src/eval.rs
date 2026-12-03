//! M0 interpreter: a lazy evaluator over the lowered IR, driven by the
//! runtime's step loop through [`lhc_rt_common::Machine`].
//!
//! Thunks follow the design: a write-once cell that goes from
//! `Pending(code, env)` to `Done(value)`. There is no blackholing; evaluating a
//! thunk twice gives the same answer. Completing a thunk drops its captured
//! environment.

use std::cell::RefCell;
use std::rc::Rc;

use lhc_rt_common::{Arg, Data, Kind, Machine, Panic, Prim, Reply, Step};

use crate::builtins::Builtin;
use crate::ir::{ConId, Expr, Lit, MirProgram, Pat, Program, Stmt};

type R<T> = Result<T, Panic>;

fn panic<T>(msg: impl Into<String>) -> R<T> {
    Err(Panic(msg.into()))
}

#[derive(Clone)]
pub enum Value {
    Int(i64),
    Big(Rc<str>),
    Char(char),
    Double(f64),
    Str(Rc<[u8]>),
    Con(ConId, Rc<[Thunk]>),
    Fun(Rc<Pap>),
    Erased,
}

/// A function value: a head applied to fewer arguments than its arity.
pub struct Pap {
    head: Head,
    arity: u32,
    args: Vec<Thunk>,
}

#[derive(Clone)]
enum Head {
    Closure(Rc<Expr>, Env),
    Con(ConId),
    Builtin(Builtin),
}

#[derive(Clone)]
pub struct Thunk(Rc<RefCell<State>>);

enum State {
    Pending(Rc<Expr>, Env),
    Done(Value),
}

impl Thunk {
    fn done(v: Value) -> Thunk {
        Thunk(Rc::new(RefCell::new(State::Done(v))))
    }
    fn pending(e: Rc<Expr>, env: Env) -> Thunk {
        Thunk(Rc::new(RefCell::new(State::Pending(e, env))))
    }
}

/// Persistent environment; index 0 is the innermost binder.
#[derive(Clone, Default)]
pub struct Env(Option<Rc<Node>>);

struct Node {
    v: Thunk,
    next: Env,
}

impl Env {
    fn push(&self, v: Thunk) -> Env {
        Env(Some(Rc::new(Node { v, next: self.clone() })))
    }

    fn get(&self, mut i: u32) -> &Thunk {
        let mut e = self;
        loop {
            let n = e.0.as_ref().expect("de Bruijn index out of range");
            if i == 0 {
                return &n.v;
            }
            i -= 1;
            e = &n.next;
        }
    }
}

pub struct Interp {
    prog: Program,
    globals: Vec<Thunk>,
    /// ConId ↦ primitive, for the constructors of `Lhc.Core.Prim`.
    prims: Vec<Option<Prim>>,
    main: u32,
    /// Evaluation steps left (compile-time evaluation is bounded).
    fuel: u64,
    /// Native recursion depth, and its limit.
    depth: u32,
    max_depth: u32,
}

const OUT_OF_FUEL: &str = "out of fuel";

impl Interp {
    pub fn new(prog: Program, main: &str) -> Result<Interp, String> {
        let main = prog.global(main).ok_or_else(|| format!("no `{main}` to run"))?;
        let globals = prog.globals.iter().map(|(_, e)| Thunk::pending(e.clone(), Env::default())).collect();
        let prims = prog.cons.iter().map(|c| Prim::from_lang_item(&c.name)).collect();
        Ok(Interp { prog, globals, prims, main, fuel: u64::MAX, depth: 0, max_depth: u32::MAX })
    }

    /// An interpreter for evaluating closed expressions of `prog` at compile
    /// time.
    pub fn for_compiler(prog: Program) -> Interp {
        let globals = prog.globals.iter().map(|(_, e)| Thunk::pending(e.clone(), Env::default())).collect();
        let prims = prog.cons.iter().map(|c| Prim::from_lang_item(&c.name)).collect();
        Interp { prog, globals, prims, main: 0, fuel: 0, depth: 0, max_depth: 1_000_000 }
    }

    /// Evaluate a closed expression completely (to data: constructors and
    /// literals all the way down) within `fuel` steps and `max_nodes` nodes
    /// of result. `None` if it runs out, panics, or contains a function.
    pub fn eval_closed(&mut self, e: &Rc<Expr>, fuel: u64, max_nodes: usize) -> Option<crate::core::Expr> {
        self.fuel = fuel;
        self.depth = 0;
        let v = self.eval(e, &Env::default());
        let v = v.ok()?;
        let mut nodes = 0;
        self.reify(v, &mut nodes, max_nodes)
    }

    pub fn fuel_left(&self) -> u64 {
        self.fuel
    }

    fn reify(&mut self, v: Value, nodes: &mut usize, max: usize) -> Option<crate::core::Expr> {
        use crate::core::Expr as C;
        *nodes += 1;
        if *nodes > max {
            return None;
        }
        Some(match v {
            Value::Int(i) => C::Lit(Lit::Int(i)),
            Value::Big(b) => C::Lit(Lit::Big(b)),
            Value::Char(c) => C::Lit(Lit::Char(c)),
            Value::Double(d) => C::Lit(Lit::Double(d)),
            Value::Str(s) => C::Lit(Lit::Bytes(s)),
            Value::Erased => C::Erased,
            Value::Fun(_) => return None,
            Value::Con(c, fields) if fields.is_empty() => C::Con(c),
            Value::Con(c, fields) => {
                let mut xs = Vec::with_capacity(fields.len());
                for t in fields.iter() {
                    let fv = self.force(t).ok()?;
                    xs.push(self.reify(fv, nodes, max)?);
                }
                C::App(Box::new(C::Con(c)), xs)
            }
        })
    }

    // Evaluation -------------------------------------------------------------

    fn force(&mut self, t: &Thunk) -> R<Value> {
        let (e, env) = match &*t.0.borrow() {
            State::Done(v) => return Ok(v.clone()),
            State::Pending(e, env) => (e.clone(), env.clone()),
        };
        let v = self.eval(&e, &env)?;
        *t.0.borrow_mut() = State::Done(v.clone());
        Ok(v)
    }

    fn fun(&self, head: Head, arity: u32) -> Value {
        Value::Fun(Rc::new(Pap { head, arity, args: Vec::new() }))
    }

    fn con_value(&self, c: ConId) -> Value {
        match self.prog.cons[c as usize].arity {
            0 => Value::Con(c, Rc::from([])),
            a => self.fun(Head::Con(c), a),
        }
    }

    /// Build a thunk for an argument. Cheap, total expressions (variables,
    /// literals, constructors, lambdas) are evaluated now instead of delayed.
    fn delay(&mut self, e: &Rc<Expr>, env: &Env) -> Thunk {
        match &**e {
            Expr::Local(i) => env.get(*i).clone(),
            Expr::Global(g) => self.globals[*g as usize].clone(),
            Expr::Lit(l) => Thunk::done(lit_value(l)),
            Expr::Con(c) => Thunk::done(self.con_value(*c)),
            Expr::Builtin(b) => Thunk::done(self.fun(Head::Builtin(*b), b.arity())),
            Expr::Lam(n, body) => Thunk::done(self.fun(Head::Closure(body.clone(), env.clone()), *n)),
            Expr::Erased => Thunk::done(Value::Erased),
            _ => Thunk::pending(e.clone(), env.clone()),
        }
    }

    fn eval(&mut self, e: &Rc<Expr>, env: &Env) -> R<Value> {
        if self.fuel == 0 || self.depth >= self.max_depth {
            return panic(OUT_OF_FUEL);
        }
        self.fuel -= 1;
        self.depth += 1;
        let r = self.eval_step(e, env);
        self.depth -= 1;
        r
    }

    fn eval_step(&mut self, e: &Rc<Expr>, env: &Env) -> R<Value> {
        match &**e {
            Expr::Local(i) => {
                let t = env.get(*i).clone();
                self.force(&t)
            }
            Expr::Global(g) => {
                let t = self.globals[*g as usize].clone();
                self.force(&t)
            }
            Expr::Builtin(b) => Ok(self.fun(Head::Builtin(*b), b.arity())),
            Expr::Con(c) => Ok(self.con_value(*c)),
            Expr::Lit(l) => Ok(lit_value(l)),
            Expr::App(f, args) => {
                let fv = self.eval(f, env)?;
                let ts = args.iter().map(|a| self.delay(a, env)).collect();
                self.apply(fv, ts)
            }
            Expr::Lam(n, body) => Ok(self.fun(Head::Closure(body.clone(), env.clone()), *n)),
            Expr::Let(rhs, body) => {
                let t = self.delay(rhs, env);
                self.eval(body, &env.push(t))
            }
            Expr::LetRec(rhss, body) => {
                let ts: Vec<Thunk> = rhss.iter().map(|_| Thunk::done(Value::Erased)).collect();
                let mut env2 = env.clone();
                for t in &ts {
                    env2 = env2.push(t.clone());
                }
                for (t, rhs) in ts.iter().zip(rhss) {
                    *t.0.borrow_mut() = State::Pending(rhs.clone(), env2.clone());
                }
                self.eval(body, &env2)
            }
            Expr::Case(scrut, alts) => {
                let v = self.eval(scrut, env)?;
                let env1 = env.push(Thunk::done(v.clone()));
                let mut default = None;
                for alt in alts {
                    match (&alt.pat, &v) {
                        (Pat::Default, _) => default = Some(&alt.body),
                        (Pat::Con(c), Value::Con(vc, fields)) if c == vc => {
                            let mut env2 = env1;
                            for f in fields.iter() {
                                env2 = env2.push(f.clone());
                            }
                            return self.eval(&alt.body, &env2);
                        }
                        (Pat::Lit(l), _) if lit_matches(l, &v) => return self.eval(&alt.body, &env1),
                        _ => {}
                    }
                }
                match default {
                    Some(body) => self.eval(body, &env1),
                    None => panic(format!("no case alternative matched {}", self.describe(&v))),
                }
            }
            Expr::Erased => Ok(Value::Erased),
        }
    }

    fn apply(&mut self, mut f: Value, mut args: Vec<Thunk>) -> R<Value> {
        while !args.is_empty() {
            let p = match &f {
                Value::Fun(p) => p.clone(),
                other => return panic(format!("applied a non-function: {}", self.describe(other))),
            };
            let arity = p.arity as usize;
            if p.args.len() + args.len() < arity {
                let mut all = p.args.clone();
                all.extend(args);
                return Ok(Value::Fun(Rc::new(Pap { head: p.head.clone(), arity: p.arity, args: all })));
            }
            let rest = args.split_off(arity - p.args.len());
            let mut all = p.args.clone();
            all.extend(args);
            f = self.call(&p.head, all)?;
            args = rest;
        }
        Ok(f)
    }

    fn call(&mut self, head: &Head, args: Vec<Thunk>) -> R<Value> {
        match head {
            Head::Closure(body, env) => {
                let mut env2 = env.clone();
                for a in args {
                    env2 = env2.push(a);
                }
                self.eval(body, &env2)
            }
            Head::Con(c) => Ok(Value::Con(*c, args.into())),
            Head::Builtin(b) => self.builtin(*b, &args),
        }
    }

    // Builtins -------------------------------------------------------------

    fn builtin(&mut self, b: Builtin, a: &[Thunk]) -> R<Value> {
        use Builtin::*;
        Ok(match b {
            IntegerToInt => match self.force(&a[0])? {
                Value::Con(c, f) if c == self.prog.wired.integer_small => Value::Int(self.int(&f[0])?),
                v => return panic(format!("integer literal out of Int range: {}", self.describe(&v))),
            },
            AddInt => Value::Int(self.int(&a[0])?.wrapping_add(self.int(&a[1])?)),
            SubInt => Value::Int(self.int(&a[0])?.wrapping_sub(self.int(&a[1])?)),
            MulInt => Value::Int(self.int(&a[0])?.wrapping_mul(self.int(&a[1])?)),
            QuotInt | RemInt => {
                let (x, y) = (self.int(&a[0])?, self.int(&a[1])?);
                if y == 0 {
                    return panic("division by zero");
                }
                Value::Int(if b == QuotInt { x.wrapping_div(y) } else { x.wrapping_rem(y) })
            }
            NegateInt => Value::Int(self.int(&a[0])?.wrapping_neg()),
            EqInt => {
                let (x, y) = (self.int(&a[0])?, self.int(&a[1])?);
                self.bool(x == y)
            }
            LtInt => {
                let (x, y) = (self.int(&a[0])?, self.int(&a[1])?);
                self.bool(x < y)
            }
            LeInt => {
                let (x, y) = (self.int(&a[0])?, self.int(&a[1])?);
                self.bool(x <= y)
            }
            ShowInt => {
                let i = self.int(&a[0])?;
                self.string_value(&i.to_string())
            }
            EqChar => {
                let (x, y) = (self.char(&a[0])?, self.char(&a[1])?);
                self.bool(x == y)
            }
            LtChar => {
                let (x, y) = (self.char(&a[0])?, self.char(&a[1])?);
                self.bool(x < y)
            }
            OrdChar => Value::Int(self.char(&a[0])? as i64),
            ChrInt => {
                let i = self.int(&a[0])?;
                match u32::try_from(i).ok().and_then(char::from_u32) {
                    Some(c) => self.char_value(c),
                    None => return panic(format!("chr: {i} is not a character")),
                }
            }
            Panic => return panic(self.string(&a[0])?),
            UnpackCString => {
                let bytes = self.addr(&a[0])?;
                self.list(bytes.iter().map(|&b| self.char_value(b as char)).collect(), None)
            }
            UnpackCStringUtf8 => {
                let bytes = self.addr(&a[0])?;
                let s = String::from_utf8_lossy(&bytes).into_owned();
                self.string_value(&s)
            }
            UnpackAppendCString => {
                let bytes = self.addr(&a[0])?;
                self.list(bytes.iter().map(|&b| self.char_value(b as char)).collect(), Some(a[1].clone()))
            }
            UnpackFoldrCString => {
                let bytes = self.addr(&a[0])?;
                let f = self.force(&a[1])?;
                let mut acc = a[2].clone();
                for &byte in bytes.iter().rev() {
                    let c = Thunk::done(self.char_value(byte as char));
                    acc = Thunk::done(self.apply(f.clone(), vec![c, acc])?);
                }
                return self.force(&acc);
            }
            RuntimeError => {
                let msg = self.addr(&a[0])?;
                return panic(String::from_utf8_lossy(&msg).into_owned());
            }
        })
    }

    fn int(&mut self, t: &Thunk) -> R<i64> {
        match self.force(t)? {
            Value::Int(i) => Ok(i),
            v => panic(format!("expected an Int, got {}", self.describe(&v))),
        }
    }

    fn char(&mut self, t: &Thunk) -> R<char> {
        match self.force(t)? {
            Value::Con(c, f) if c == self.prog.wired.char_box => match self.force(&f[0])? {
                Value::Char(ch) => Ok(ch),
                v => panic(format!("expected a Char#, got {}", self.describe(&v))),
            },
            v => panic(format!("expected a Char, got {}", self.describe(&v))),
        }
    }

    fn addr(&mut self, t: &Thunk) -> R<Rc<[u8]>> {
        match self.force(t)? {
            Value::Str(s) => Ok(s),
            v => panic(format!("expected a string literal, got {}", self.describe(&v))),
        }
    }

    /// Force a `[Char]` completely.
    fn string(&mut self, t: &Thunk) -> R<String> {
        let mut out = String::new();
        let mut t = t.clone();
        loop {
            match self.force(&t)? {
                Value::Con(c, _) if c == self.prog.wired.nil => return Ok(out),
                Value::Con(c, f) if c == self.prog.wired.cons => {
                    out.push(self.char(&f[0])?);
                    t = f[1].clone();
                }
                v => return panic(format!("expected a String, got {}", self.describe(&v))),
            }
        }
    }

    fn bool(&self, b: bool) -> Value {
        let w = &self.prog.wired;
        Value::Con(if b { w.true_ } else { w.false_ }, Rc::from([]))
    }

    fn char_value(&self, c: char) -> Value {
        Value::Con(self.prog.wired.char_box, Rc::from([Thunk::done(Value::Char(c))]))
    }

    fn list(&self, items: Vec<Value>, tail: Option<Thunk>) -> Value {
        let w = &self.prog.wired;
        let mut acc = tail.unwrap_or_else(|| Thunk::done(Value::Con(w.nil, Rc::from([]))));
        for v in items.into_iter().rev() {
            acc = Thunk::done(Value::Con(w.cons, Rc::from([Thunk::done(v), acc])));
        }
        match &*acc.0.borrow() {
            State::Done(v) => v.clone(),
            State::Pending(..) => unreachable!("list tail is forced by the caller"),
        }
    }

    fn string_value(&self, s: &str) -> Value {
        self.list(s.chars().map(|c| self.char_value(c)).collect(), None)
    }

    fn describe(&self, v: &Value) -> String {
        match v {
            Value::Int(i) => format!("Int {i}"),
            Value::Big(s) => format!("big literal {s}"),
            Value::Char(c) => format!("Char# {c:?}"),
            Value::Double(d) => format!("Double# {d}"),
            Value::Str(_) => "string literal".into(),
            Value::Con(c, _) => format!("constructor {}", self.prog.cons[*c as usize].name),
            Value::Fun(_) => "function".into(),
            Value::Erased => "erased value".into(),
        }
    }

    // The machine's side of the step loop ----------------------------------

    fn step(&mut self, v: Value) -> R<Step<Thunk, Thunk>> {
        let w = &self.prog.wired;
        match v {
            Value::Con(c, _) if c == w.done => Ok(Step::Done),
            Value::Con(c, f) if c == w.do_ => {
                let pv = self.force(&f[0])?;
                let (prim, args) = self.prim_of(pv)?;
                Ok(Step::Do { prim, args, k: f[1].clone() })
            }
            v => panic(format!("main did not evaluate to a Program step, got {}", self.describe(&v))),
        }
    }

    /// A `Prim` value: which primitive, and its marshalled arguments.
    fn prim_of(&mut self, pv: Value) -> R<(Prim, Vec<Arg<Thunk>>)> {
        let (prim, fields) = match pv {
            Value::Con(pc, pf) => match self.prims[pc as usize] {
                Some(p) => (p, pf),
                None => return panic(format!("`{}` is not a primitive", self.prog.cons[pc as usize].name)),
            },
            v => return panic(format!("expected a primitive, got {}", self.describe(&v))),
        };
        let thunks: Vec<Thunk> = fields.iter().cloned().collect();
        Ok((prim, self.marshal(prim, &thunks)?))
    }

    fn marshal(&mut self, prim: Prim, fields: &[Thunk]) -> R<Vec<Arg<Thunk>>> {
        let mut args = Vec::new();
        for (kind, t) in prim.params().iter().zip(fields) {
            args.push(match kind {
                Kind::Str => Arg::Data(Data::Str(self.string(t)?)),
                Kind::Handle => Arg::Data(Data::Handle(self.boxed_int(t)?)),
                Kind::Chan => Arg::Data(Data::Chan(self.boxed_int(t)?)),
                Kind::Value => Arg::Value(t.clone()),
            });
        }
        Ok(args)
    }

    /// `Handle n` / `Chan n`: the `n`.
    fn boxed_int(&mut self, t: &Thunk) -> R<i64> {
        match self.force(t)? {
            Value::Con(_, f) if f.len() == 1 => self.int(&f[0]),
            v => panic(format!("expected a handle or channel, got {}", self.describe(&v))),
        }
    }

    fn from_data(&self, d: Data) -> Value {
        let w = &self.prog.wired;
        let con1 = |c, v| Value::Con(c, Rc::from([Thunk::done(v)]));
        match d {
            Data::Unit => Value::Con(w.unit, Rc::from([])),
            Data::Str(s) => self.string_value(&s),
            Data::StrList(xs) => self.list(xs.iter().map(|s| self.string_value(s)).collect(), None),
            Data::Handle(h) => con1(w.handle, Value::Int(h)),
            Data::Chan(c) => con1(w.chan, Value::Int(c)),
            Data::Ok(d) => con1(w.ok, self.from_data(*d)),
            Data::Err(e) => con1(w.err, self.string_value(&e)),
        }
    }

    fn reply(&self, r: Reply<Thunk>) -> Thunk {
        match r {
            Reply::Data(d) => Thunk::done(self.from_data(d)),
            Reply::Value(t) => t,
        }
    }
}

impl Machine for Interp {
    type Cont = Thunk;
    type Val = Thunk;

    fn start(&mut self) -> R<Step<Thunk, Thunk>> {
        let t = self.globals[self.main as usize].clone();
        let v = self.force(&t)?;
        self.step(v)
    }

    fn resume(&mut self, k: Thunk, result: Reply<Thunk>) -> R<Step<Thunk, Thunk>> {
        let kv = self.force(&k)?;
        let r = self.reply(result);
        let v = self.apply(kv, vec![r])?;
        self.step(v)
    }

    fn spawn(&mut self, program: Thunk) -> R<Step<Thunk, Thunk>> {
        let v = self.force(&program)?;
        self.step(v)
    }

    fn evaluate(&mut self, value: &Thunk) -> R<()> {
        let mut seen = std::collections::HashSet::new();
        let mut stack = vec![value.clone()];
        while let Some(t) = stack.pop() {
            if !seen.insert(Rc::as_ptr(&t.0)) {
                continue;
            }
            if let Value::Con(_, fields) = self.force(&t)? {
                stack.extend(fields.iter().cloned());
            }
        }
        Ok(())
    }
}

fn lit_value(l: &Lit) -> Value {
    match l {
        Lit::Int(i) => Value::Int(*i),
        Lit::Big(s) => Value::Big(s.clone()),
        Lit::Char(c) => Value::Char(*c),
        Lit::Bytes(s) => Value::Str(s.clone()),
        Lit::Double(d) => Value::Double(*d),
    }
}

fn lit_matches(l: &Lit, v: &Value) -> bool {
    match (l, v) {
        (Lit::Int(a), Value::Int(b)) => a == b,
        (Lit::Char(a), Value::Char(b)) => a == b,
        (Lit::Double(a), Value::Double(b)) => a == b,
        (Lit::Bytes(a), Value::Str(b)) => a == b,
        _ => false,
    }
}

// The MIR machine ---------------------------------------------------------

/// Runs unrolled code; falls back to the dynamic loop for residual steps.
pub struct MirMachine {
    interp: Interp,
    mir: MirProgram,
}

pub enum MCont {
    Stmt(Rc<Stmt>, Env),
    Dyn(Thunk),
}

impl MirMachine {
    pub fn new(interp: Interp, mir: MirProgram) -> MirMachine {
        MirMachine { interp, mir }
    }

    fn exec(&mut self, mut stmt: Rc<Stmt>, mut env: Env) -> R<Step<MCont, Thunk>> {
        let it = &mut self.interp;
        loop {
            stmt = match &*stmt {
                Stmt::Let(e, next) => {
                    let t = it.delay(e, &env);
                    env = env.push(t);
                    next.clone()
                }
                Stmt::LetRec(rhss, next) => {
                    let ts: Vec<Thunk> = rhss.iter().map(|_| Thunk::done(Value::Erased)).collect();
                    for t in &ts {
                        env = env.push(t.clone());
                    }
                    for (t, rhs) in ts.iter().zip(rhss) {
                        *t.0.borrow_mut() = State::Pending(rhs.clone(), env.clone());
                    }
                    next.clone()
                }
                Stmt::Effect(prim, args, next) => {
                    let ts: Vec<Thunk> = args.iter().map(|a| it.delay(a, &env)).collect();
                    let args = it.marshal(*prim, &ts)?;
                    return Ok(Step::Do { prim: *prim, args, k: MCont::Stmt(next.clone(), env) });
                }
                Stmt::EffectDyn(p, next) => {
                    let pv = it.eval(p, &env)?;
                    let (prim, args) = it.prim_of(pv)?;
                    return Ok(Step::Do { prim, args, k: MCont::Stmt(next.clone(), env) });
                }
                Stmt::Case(scrut, alts) => {
                    let v = it.eval(scrut, &env)?;
                    let env1 = env.push(Thunk::done(v.clone()));
                    let mut chosen = None;
                    let mut default = None;
                    for alt in alts {
                        match (&alt.pat, &v) {
                            (Pat::Default, _) => default = Some((alt.body.clone(), env1.clone())),
                            (Pat::Con(c), Value::Con(vc, fields)) if c == vc => {
                                let mut e2 = env1.clone();
                                for f in fields.iter() {
                                    e2 = e2.push(f.clone());
                                }
                                chosen = Some((alt.body.clone(), e2));
                                break;
                            }
                            (Pat::Lit(l), _) if lit_matches(l, &v) => {
                                chosen = Some((alt.body.clone(), env1.clone()));
                                break;
                            }
                            _ => {}
                        }
                    }
                    let Some((body, e2)) = chosen.or(default) else {
                        return panic(format!("no case alternative matched {}", it.describe(&v)));
                    };
                    env = e2;
                    body
                }
                Stmt::Jump(target, args) => {
                    let ts: Vec<Thunk> = args.iter().map(|a| it.delay(a, &env)).collect();
                    env = Env::default();
                    for t in ts {
                        env = env.push(t);
                    }
                    self.mir.states[*target as usize].clone()
                }
                Stmt::Return => return Ok(Step::Done),
                Stmt::Residual(e) => {
                    let v = it.eval(e, &env)?;
                    return Ok(map_cont(it.step(v)?));
                }
            };
        }
    }
}

fn map_cont(s: Step<Thunk, Thunk>) -> Step<MCont, Thunk> {
    match s {
        Step::Done => Step::Done,
        Step::Do { prim, args, k } => Step::Do { prim, args, k: MCont::Dyn(k) },
    }
}

impl Machine for MirMachine {
    type Cont = MCont;
    type Val = Thunk;

    fn start(&mut self) -> R<Step<MCont, Thunk>> {
        let entry = self.mir.states[self.mir.entry as usize].clone();
        self.exec(entry, Env::default())
    }

    fn resume(&mut self, k: MCont, result: Reply<Thunk>) -> R<Step<MCont, Thunk>> {
        match k {
            MCont::Stmt(next, env) => {
                let r = self.interp.reply(result);
                self.exec(next, env.push(r))
            }
            MCont::Dyn(t) => Ok(map_cont(self.interp.resume(t, result)?)),
        }
    }

    /// Spawned threads run dynamically (only main is unrolled).
    fn spawn(&mut self, program: Thunk) -> R<Step<MCont, Thunk>> {
        Ok(map_cont(self.interp.spawn(program)?))
    }

    fn evaluate(&mut self, value: &Thunk) -> R<()> {
        self.interp.evaluate(value)
    }
}
