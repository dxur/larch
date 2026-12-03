//! lhc Core: the pure functional IR every pass works on.
//!
//! Variables are named by globally unique ids (no shadowing anywhere in a
//! program), so passes can inline, float and duplicate code freely; copies are
//! made with [`Program::clone_fresh`], which renames binders.
//!
//! Lowering from `.lhcir` is where the seal lives: every name must resolve to a
//! local, a global defined by some module, or a builtin. Anything else (a
//! primop, a foreign call, ...) has no meaning in lhc and is an error.

use std::collections::{BTreeMap, HashMap, HashSet};
use std::rc::Rc;

use crate::builtins::Builtin;
use crate::sexp::Sx;

pub type ConId = u32;
pub type VarId = u32;
pub type GlobalId = u32;

#[derive(Clone, Debug, PartialEq)]
pub enum Lit {
    Int(i64),
    /// An integer literal too large for 64 bits (only inside `Integer`).
    Big(Rc<str>),
    Char(char),
    /// A raw byte array (GHC's `Addr#` literal). Not a value of the
    /// language: only the string-literal lang items (`unpackCString#`, ...)
    /// consume it, producing an ordinary `[Char]` list. It is the compact
    /// encoding of a constant list, like `5#` is of a constant number.
    Bytes(Rc<[u8]>),
    Double(f64),
}

#[derive(Clone, Debug)]
pub enum Expr {
    Var(VarId),
    Global(GlobalId),
    Builtin(Builtin),
    Con(ConId),
    Lit(Lit),
    App(Box<Expr>, Vec<Expr>),
    Lam(Vec<VarId>, Box<Expr>),
    /// Non-recursive and lazy: the right-hand side is a thunk.
    Let(VarId, Box<Expr>, Box<Expr>),
    LetRec(Vec<(VarId, Expr)>, Box<Expr>),
    /// Evaluates the scrutinee, binds it to the case binder, picks an alt.
    Case(Box<Expr>, VarId, Vec<Alt>),
    Erased,
}

#[derive(Clone, Debug)]
pub struct Alt {
    pub pat: Pat,
    pub binds: Vec<VarId>,
    pub body: Expr,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Pat {
    Con(ConId),
    Lit(Lit),
    Default,
}

#[derive(Clone)]
pub struct ConInfo {
    pub name: String,
    pub arity: u32,
}

/// Constructors the compiler itself needs to build or recognise.
#[derive(Clone)]
pub struct Wired {
    pub true_: ConId,
    pub false_: ConId,
    pub nil: ConId,
    pub cons: ConId,
    pub char_box: ConId,
    pub unit: ConId,
    pub integer_small: ConId,
    pub done: ConId,
    pub do_: ConId,
    pub ok: ConId,
    pub err: ConId,
    pub handle: ConId,
}

pub struct Global {
    pub name: String,
    pub body: Expr,
    /// A local loop lifted to a global: the simplifier never unrolls it (a
    /// `letrec` was never unrolled either).
    pub lifted: bool,
    /// The Haskell definition of a builtin: the specification the fuser and
    /// the unroller unfold where a consumer takes the result apart. The
    /// simplifier never inlines it, and calls left at the end become the
    /// builtin again ([`Program::lower_specs`]).
    pub spec: Option<Builtin>,
}

pub struct Program {
    pub cons: Vec<ConInfo>,
    pub globals: Vec<Global>,
    pub wired: Wired,
    /// VarId ↦ source name (for printing).
    pub vars: Vec<String>,
}

impl Expr {
    /// Trivial expressions: free to duplicate, never worth a thunk.
    pub fn is_atom(&self) -> bool {
        matches!(self, Expr::Var(_) | Expr::Global(_) | Expr::Builtin(_) | Expr::Con(_) | Expr::Lit(_) | Expr::Erased)
    }

    /// A constant: an atom, or a string literal's characters. Free to copy.
    pub fn is_constant(&self) -> bool {
        self.is_atom()
            || matches!(self, Expr::App(f, args)
                if matches!(**f, Expr::Builtin(Builtin::UnpackCString | Builtin::UnpackCStringUtf8))
                    && matches!(args.as_slice(), [Expr::Lit(_)]))
    }

    pub fn size(&self) -> usize {
        match self {
            Expr::App(f, args) => 1 + f.size() + args.iter().map(Expr::size).sum::<usize>(),
            Expr::Lam(_, b) => 1 + b.size(),
            Expr::Let(_, r, b) => 1 + r.size() + b.size(),
            Expr::LetRec(bs, b) => 1 + bs.iter().map(|(_, r)| r.size()).sum::<usize>() + b.size(),
            Expr::Case(s, _, alts) => 1 + s.size() + alts.iter().map(|a| 1 + a.body.size()).sum::<usize>(),
            _ => 1,
        }
    }

    pub fn occurs(&self, v: VarId) -> bool {
        match self {
            Expr::Var(x) => *x == v,
            Expr::App(f, args) => f.occurs(v) || args.iter().any(|a| a.occurs(v)),
            Expr::Lam(_, b) => b.occurs(v),
            Expr::Let(_, r, b) => r.occurs(v) || b.occurs(v),
            Expr::LetRec(bs, b) => bs.iter().any(|(_, r)| r.occurs(v)) || b.occurs(v),
            Expr::Case(s, _, alts) => s.occurs(v) || alts.iter().any(|a| a.body.occurs(v)),
            _ => false,
        }
    }

    /// Every global this expression refers to.
    pub fn globals(&self, out: &mut Vec<GlobalId>) {
        match self {
            Expr::Global(g) => out.push(*g),
            Expr::App(f, args) => {
                f.globals(out);
                args.iter().for_each(|a| a.globals(out));
            }
            Expr::Lam(_, b) => b.globals(out),
            Expr::Let(_, r, b) => {
                r.globals(out);
                b.globals(out);
            }
            Expr::LetRec(bs, b) => {
                bs.iter().for_each(|(_, r)| r.globals(out));
                b.globals(out);
            }
            Expr::Case(s, _, alts) => {
                s.globals(out);
                alts.iter().for_each(|a| a.body.globals(out));
            }
            _ => {}
        }
    }

    /// Replace every subexpression for which `f` gives a replacement (the
    /// replacement is not visited).
    pub fn rewrite(&mut self, f: &impl Fn(&Expr) -> Option<Expr>) {
        if let Some(r) = f(self) {
            *self = r;
            return;
        }
        match self {
            Expr::App(h, args) => {
                h.rewrite(f);
                args.iter_mut().for_each(|a| a.rewrite(f));
            }
            Expr::Lam(_, b) => b.rewrite(f),
            Expr::Let(_, r, b) => {
                r.rewrite(f);
                b.rewrite(f);
            }
            Expr::LetRec(bs, b) => {
                bs.iter_mut().for_each(|(_, r)| r.rewrite(f));
                b.rewrite(f);
            }
            Expr::Case(s, _, alts) => {
                s.rewrite(f);
                alts.iter_mut().for_each(|a| a.body.rewrite(f));
            }
            _ => {}
        }
    }

    fn map_globals(&mut self, f: &impl Fn(GlobalId) -> GlobalId) {
        match self {
            Expr::Global(g) => *g = f(*g),
            Expr::App(h, args) => {
                h.map_globals(f);
                args.iter_mut().for_each(|a| a.map_globals(f));
            }
            Expr::Lam(_, b) => b.map_globals(f),
            Expr::Let(_, r, b) => {
                r.map_globals(f);
                b.map_globals(f);
            }
            Expr::LetRec(bs, b) => {
                bs.iter_mut().for_each(|(_, r)| r.map_globals(f));
                b.map_globals(f);
            }
            Expr::Case(s, _, alts) => {
                s.map_globals(f);
                alts.iter_mut().for_each(|a| a.body.map_globals(f));
            }
            _ => {}
        }
    }
}

impl Program {
    pub fn global(&self, name: &str) -> Option<GlobalId> {
        self.globals.iter().position(|g| g.name == name).map(|i| i as GlobalId)
    }

    /// Keep only globals reachable from `roots`, renumbering references.
    /// Calls to builtin specifications that are left become the builtins.
    pub fn lower_specs(&mut self, mir: Option<&mut crate::mir::Mir>) {
        let specs: HashMap<GlobalId, Builtin> =
            self.globals.iter().enumerate().filter_map(|(i, g)| g.spec.map(|b| (i as GlobalId, b))).collect();
        if specs.is_empty() {
            return;
        }
        let f = |e: &Expr| match e {
            Expr::Global(g) => specs.get(g).map(|b| Expr::Builtin(*b)),
            _ => None,
        };
        for g in &mut self.globals {
            g.body.rewrite(&f);
        }
        if let Some(m) = mir {
            m.rewrite_exprs(&f);
        }
    }

    pub fn retain_reachable(&mut self, roots: &[GlobalId]) {
        let mut live = vec![false; self.globals.len()];
        let mut stack: Vec<GlobalId> = roots.to_vec();
        while let Some(g) = stack.pop() {
            if std::mem::replace(&mut live[g as usize], true) {
                continue;
            }
            self.globals[g as usize].body.globals(&mut stack);
        }
        let mut new_ix = vec![u32::MAX; self.globals.len()];
        let mut n = 0;
        for (i, l) in live.iter().enumerate() {
            if *l {
                new_ix[i] = n;
                n += 1;
            }
        }
        let old = std::mem::take(&mut self.globals);
        for (i, mut g) in old.into_iter().enumerate() {
            if live[i] {
                g.body.map_globals(&|x| new_ix[x as usize]);
                self.globals.push(g);
            }
        }
    }

    /// Scoping check: every variable is bound, every binder is unique.
    pub fn lint(&self) -> Vec<String> {
        let mut errs = Vec::new();
        let mut seen = HashSet::new();
        for g in &self.globals {
            lint_expr(&g.body, &mut Vec::new(), &mut seen, &mut errs, &g.name, self);
        }
        errs
    }
}

/// Replace free occurrences of variables. Replacements must not contain
/// binders (atoms, or constructors applied to atoms).
pub fn subst(e: &mut Expr, m: &HashMap<VarId, Expr>) {
    match e {
        Expr::Var(v) => {
            if let Some(r) = m.get(v) {
                *e = r.clone();
            }
        }
        Expr::App(f, args) => {
            subst(f, m);
            args.iter_mut().for_each(|a| subst(a, m));
        }
        Expr::Lam(_, b) => subst(b, m),
        Expr::Let(_, r, b) => {
            subst(r, m);
            subst(b, m);
        }
        Expr::LetRec(bs, b) => {
            bs.iter_mut().for_each(|(_, r)| subst(r, m));
            subst(b, m);
        }
        Expr::Case(s, _, alts) => {
            subst(s, m);
            alts.iter_mut().for_each(|a| subst(&mut a.body, m));
        }
        _ => {}
    }
}

/// Every free variable occurrence (with repetition).
pub fn free_occurrences(e: &Expr, out: &mut Vec<VarId>) {
    fn go(e: &Expr, bound: &mut Vec<VarId>, out: &mut Vec<VarId>) {
        match e {
            Expr::Var(v) => {
                if !bound.contains(v) {
                    out.push(*v);
                }
            }
            Expr::App(f, args) => {
                go(f, bound, out);
                args.iter().for_each(|a| go(a, bound, out));
            }
            Expr::Lam(ps, b) => {
                let n = bound.len();
                bound.extend(ps);
                go(b, bound, out);
                bound.truncate(n);
            }
            Expr::Let(x, r, b) => {
                go(r, bound, out);
                bound.push(*x);
                go(b, bound, out);
                bound.pop();
            }
            Expr::LetRec(bs, b) => {
                let n = bound.len();
                bound.extend(bs.iter().map(|(x, _)| *x));
                bs.iter().for_each(|(_, r)| go(r, bound, out));
                go(b, bound, out);
                bound.truncate(n);
            }
            Expr::Case(s, b, alts) => {
                go(s, bound, out);
                bound.push(*b);
                for a in alts {
                    let n = bound.len();
                    bound.extend(&a.binds);
                    go(&a.body, bound, out);
                    bound.truncate(n);
                }
                bound.pop();
            }
            _ => {}
        }
    }
    go(e, &mut Vec::new(), out)
}

/// The free variables of an expression, each once, in order of occurrence.
pub fn free_vars(e: &Expr) -> Vec<VarId> {
    let mut all = Vec::new();
    free_occurrences(e, &mut all);
    let mut seen = HashSet::new();
    all.retain(|v| seen.insert(*v));
    all
}

pub fn fresh(vars: &mut Vec<String>, name: &str) -> VarId {
    vars.push(name.to_string());
    (vars.len() - 1) as VarId
}

/// Copy an expression, giving every binder inside it a fresh name.
pub fn clone_fresh(e: &Expr, vars: &mut Vec<String>) -> Expr {
    fn go(e: &Expr, vars: &mut Vec<String>, ren: &mut HashMap<VarId, VarId>) -> Expr {
        let bind = |v: &VarId, vars: &mut Vec<String>, ren: &mut HashMap<VarId, VarId>| {
            let name = vars[*v as usize].clone();
            let n = fresh(vars, &name);
            ren.insert(*v, n);
            n
        };
        match e {
            Expr::Var(v) => Expr::Var(*ren.get(v).unwrap_or(v)),
            Expr::App(f, args) => Expr::App(Box::new(go(f, vars, ren)), args.iter().map(|a| go(a, vars, ren)).collect()),
            Expr::Lam(ps, b) => {
                let ps = ps.iter().map(|p| bind(p, vars, ren)).collect();
                Expr::Lam(ps, Box::new(go(b, vars, ren)))
            }
            Expr::Let(x, r, b) => {
                let r = go(r, vars, ren);
                let x = bind(x, vars, ren);
                Expr::Let(x, Box::new(r), Box::new(go(b, vars, ren)))
            }
            Expr::LetRec(bs, b) => {
                let xs: Vec<VarId> = bs.iter().map(|(x, _)| bind(x, vars, ren)).collect();
                let rs: Vec<Expr> = bs.iter().map(|(_, r)| go(r, vars, ren)).collect();
                Expr::LetRec(xs.into_iter().zip(rs).collect(), Box::new(go(b, vars, ren)))
            }
            Expr::Case(s, b, alts) => {
                let s = go(s, vars, ren);
                let b = bind(b, vars, ren);
                let alts = alts
                    .iter()
                    .map(|a| {
                        let binds = a.binds.iter().map(|v| bind(v, vars, ren)).collect();
                        Alt { pat: a.pat.clone(), binds, body: go(&a.body, vars, ren) }
                    })
                    .collect();
                Expr::Case(Box::new(s), b, alts)
            }
            other => other.clone(),
        }
    }
    go(e, vars, &mut HashMap::new())
}

fn lint_expr(e: &Expr, scope: &mut Vec<VarId>, seen: &mut HashSet<VarId>, errs: &mut Vec<String>, at: &str, p: &Program) {
    let binder = |v: VarId, scope: &mut Vec<VarId>, seen: &mut HashSet<VarId>, errs: &mut Vec<String>| {
        if !seen.insert(v) {
            errs.push(format!("in `{at}`: binder {} bound twice", p.var_name(v)));
        }
        scope.push(v);
    };
    match e {
        Expr::Var(v) => {
            if !scope.contains(v) {
                errs.push(format!("in `{at}`: {} is not in scope", p.var_name(*v)));
            }
        }
        Expr::App(f, args) => {
            lint_expr(f, scope, seen, errs, at, p);
            for a in args {
                lint_expr(a, scope, seen, errs, at, p);
            }
        }
        Expr::Lam(ps, b) => {
            let n = scope.len();
            for v in ps {
                binder(*v, scope, seen, errs);
            }
            lint_expr(b, scope, seen, errs, at, p);
            scope.truncate(n);
        }
        Expr::Let(x, r, b) => {
            lint_expr(r, scope, seen, errs, at, p);
            binder(*x, scope, seen, errs);
            lint_expr(b, scope, seen, errs, at, p);
            scope.pop();
        }
        Expr::LetRec(bs, b) => {
            let n = scope.len();
            for (x, _) in bs {
                binder(*x, scope, seen, errs);
            }
            for (_, r) in bs {
                lint_expr(r, scope, seen, errs, at, p);
            }
            lint_expr(b, scope, seen, errs, at, p);
            scope.truncate(n);
        }
        Expr::Case(s, b, alts) => {
            lint_expr(s, scope, seen, errs, at, p);
            binder(*b, scope, seen, errs);
            for a in alts {
                let n = scope.len();
                for v in &a.binds {
                    binder(*v, scope, seen, errs);
                }
                lint_expr(&a.body, scope, seen, errs, at, p);
                scope.truncate(n);
            }
            scope.pop();
        }
        _ => {}
    }
}

// Printing --------------------------------------------------------------------

impl Program {
    pub fn var_name(&self, v: VarId) -> String {
        let n = &self.vars[v as usize];
        // GHC's local names carry their own unique (`n_a18q`); ours replaces it.
        let base = match n.rfind('_') {
            Some(i) if i > 0 => &n[..i],
            _ => n.as_str(),
        };
        format!("{base}_{v}")
    }

    fn con_name(&self, c: ConId) -> &str {
        let n = &self.cons[c as usize].name;
        // Strip the module, keeping operator names like `GHC.Types.:` whole.
        match n.char_indices().find(|&(i, ch)| ch == '.' && n[i + 1..].starts_with(|c: char| !c.is_ascii_uppercase())) {
            Some((i, _)) => &n[i + 1..],
            None => n.rsplit('.').next().unwrap_or(n),
        }
    }

    pub fn pp_expr(&self, e: &Expr, ind: usize) -> String {
        let mut out = String::new();
        self.pp(e, ind, &mut out);
        out
    }

    pub fn pp_pat(&self, pat: &Pat, binds: &[VarId]) -> String {
        let mut out = String::new();
        match pat {
            Pat::Con(c) => out.push_str(self.con_name(*c)),
            Pat::Lit(l) => self.pp(&Expr::Lit(l.clone()), 0, &mut out),
            Pat::Default => out.push('_'),
        }
        for v in binds {
            out.push(' ');
            out.push_str(&self.var_name(*v));
        }
        out
    }

    pub fn pretty(&self) -> String {
        let mut out = String::new();
        for g in &self.globals {
            out.push_str(&g.name);
            out.push_str(" =\n  ");
            self.pp(&g.body, 1, &mut out);
            out.push_str("\n\n");
        }
        out
    }

    fn pp(&self, e: &Expr, ind: usize, out: &mut String) {
        let nl = |out: &mut String, ind: usize| {
            out.push('\n');
            out.push_str(&"  ".repeat(ind));
        };
        match e {
            Expr::Var(v) => out.push_str(&self.var_name(*v)),
            Expr::Global(g) => out.push_str(&self.globals[*g as usize].name),
            Expr::Builtin(b) => out.push_str(&format!("#{b:?}")),
            Expr::Con(c) => out.push_str(self.con_name(*c)),
            Expr::Lit(l) => out.push_str(&match l {
                Lit::Int(i) => format!("{i}"),
                Lit::Big(s) => format!("{s}"),
                Lit::Char(c) => format!("{c:?}#"),
                Lit::Bytes(s) => format!("{:?}#", String::from_utf8_lossy(s)),
                Lit::Double(d) => format!("{d}##"),
            }),
            Expr::App(f, args) => {
                out.push('(');
                self.pp(f, ind, out);
                for a in args {
                    out.push(' ');
                    self.pp(a, ind + 1, out);
                }
                out.push(')');
            }
            Expr::Lam(ps, b) => {
                out.push('\\');
                out.push_str(&ps.iter().map(|p| self.var_name(*p)).collect::<Vec<_>>().join(" "));
                out.push_str(" ->");
                nl(out, ind + 1);
                self.pp(b, ind + 1, out);
            }
            Expr::Let(x, r, b) => {
                out.push_str(&format!("let {} = ", self.var_name(*x)));
                self.pp(r, ind + 2, out);
                nl(out, ind);
                out.push_str("in ");
                self.pp(b, ind, out);
            }
            Expr::LetRec(bs, b) => {
                out.push_str("letrec");
                for (x, r) in bs {
                    nl(out, ind + 1);
                    out.push_str(&format!("{} = ", self.var_name(*x)));
                    self.pp(r, ind + 2, out);
                }
                nl(out, ind);
                out.push_str("in ");
                self.pp(b, ind, out);
            }
            Expr::Case(s, b, alts) => {
                out.push_str("case ");
                self.pp(s, ind + 2, out);
                out.push_str(&format!(" of {} {{", self.var_name(*b)));
                for a in alts {
                    nl(out, ind + 1);
                    out.push_str(&self.pp_pat(&a.pat, &a.binds));
                    out.push_str(" ->");
                    nl(out, ind + 2);
                    self.pp(&a.body, ind + 2, out);
                }
                nl(out, ind);
                out.push('}');
            }
            Expr::Erased => out.push_str("<erased>"),
        }
    }
}

// Lowering from .lhcir ----------------------------------------------------------

struct Lower {
    cons: Vec<ConInfo>,
    con_ix: HashMap<String, ConId>,
    global_ix: HashMap<String, GlobalId>,
    vars: Vec<String>,
    /// Referenced names with no meaning ↦ the first global that used one.
    unknown: BTreeMap<String, String>,
    errors: Vec<String>,
    current: String,
}

/// Lower parsed `.lhcir` modules into Core.
pub fn lower(modules: &[Sx]) -> Result<Program, Vec<String>> {
    let mut l = Lower {
        cons: Vec::new(),
        con_ix: HashMap::new(),
        global_ix: HashMap::new(),
        vars: Vec::new(),
        unknown: BTreeMap::new(),
        errors: Vec::new(),
        current: String::new(),
    };

    let mut binds: Vec<(String, &Sx)> = Vec::new();
    for m in modules {
        let Some(("module", items)) = m.head() else {
            l.errors.push("expected (module ...)".into());
            continue;
        };
        for d in items.iter().skip(1) {
            match d.head() {
                Some(("bind", [name, e])) if name.bytes().is_some() => binds.push((name.string().unwrap(), e)),
                _ => l.errors.push(format!("malformed declaration: {d:?}")),
            }
        }
    }
    for (i, (n, _)) in binds.iter().enumerate() {
        if l.global_ix.insert(n.clone(), i as GlobalId).is_some() {
            l.errors.push(format!("`{n}` is defined twice"));
        }
    }

    let wired = Wired {
        true_: l.con("GHC.Types.True", 0),
        false_: l.con("GHC.Types.False", 0),
        nil: l.con("GHC.Types.[]", 0),
        cons: l.con("GHC.Types.:", 2),
        char_box: l.con("GHC.Types.C#", 1),
        unit: l.con("GHC.Tuple.()", 0),
        integer_small: l.con("GHC.Num.Integer.IS", 1),
        done: l.con("Lhc.Core.Done", 1),
        do_: l.con("Lhc.Core.Do", 2),
        ok: l.con("Lhc.Core.Ok", 1),
        err: l.con("Lhc.Core.Err", 1),
        handle: l.con("Lhc.Core.Handle", 1),
    };

    let mut globals = Vec::with_capacity(binds.len());
    for (name, e) in binds {
        l.current = name.clone();
        let body = l.expr(e, &mut Vec::new());
        globals.push(Global { name, body, lifted: false, spec: None });
    }

    // A builtin whose lang item has a real body (not the `builtin`
    // placeholder) gets that body as its specification, and references go
    // to it.
    let placeholder = l.global_ix.get("Lhc.Core.builtin").copied();
    let mut specs: HashMap<Builtin, GlobalId> = HashMap::new();
    for (i, g) in globals.iter_mut().enumerate() {
        if let Some(b) = Builtin::from_name(&g.name) {
            let is_placeholder = matches!(g.body, Expr::Global(x) if Some(x) == placeholder) || matches!(g.body, Expr::Erased);
            if !is_placeholder && matches!(g.body, Expr::Lam(..)) {
                g.spec = Some(b);
                specs.insert(b, i as GlobalId);
            }
        }
    }
    if !specs.is_empty() {
        for g in &mut globals {
            g.body.rewrite(&|e| match e {
                Expr::Builtin(b) => specs.get(b).map(|g| Expr::Global(*g)),
                _ => None,
            });
        }
    }

    for (name, user) in &l.unknown {
        l.errors.push(format!("`{name}` has no meaning in lhc (used by `{user}`)"));
    }
    if l.errors.is_empty() { Ok(Program { cons: l.cons, globals, wired, vars: l.vars }) } else { Err(l.errors) }
}

impl Lower {
    fn con(&mut self, name: &str, arity: u32) -> ConId {
        if let Some(&c) = self.con_ix.get(name) {
            if self.cons[c as usize].arity != arity {
                self.errors.push(format!("constructor `{name}` used with arities {} and {arity}", self.cons[c as usize].arity));
            }
            return c;
        }
        let c = self.cons.len() as ConId;
        self.cons.push(ConInfo { name: name.to_string(), arity });
        self.con_ix.insert(name.to_string(), c);
        c
    }

    fn bind(&mut self, name: String, scope: &mut Vec<(String, VarId)>) -> VarId {
        let v = fresh(&mut self.vars, &name);
        scope.push((name, v));
        v
    }

    fn bad(&mut self, what: &str, sx: &Sx) -> Expr {
        self.errors.push(format!("in `{}`: malformed {what}: {sx:?}", self.current));
        Expr::Erased
    }

    fn con_ref(&mut self, args: &[Sx]) -> Option<ConId> {
        match args {
            [name, _tag, arity] => {
                let arity = arity.atom()?.parse().ok()?;
                Some(self.con(&name.string()?, arity))
            }
            _ => None,
        }
    }

    fn lit(&mut self, args: &[Sx]) -> Option<Lit> {
        let [kind, v] = args else { return None };
        Some(match kind.atom()? {
            "int" => {
                let s = v.string()?;
                match s.parse() {
                    Ok(i) => Lit::Int(i),
                    Err(_) => Lit::Big(s.into()),
                }
            }
            "char" => Lit::Char(char::from_u32(v.atom()?.parse().ok()?)?),
            "str" => Lit::Bytes(v.bytes()?.into()),
            "double" => Lit::Double(v.string()?.parse().ok()?),
            _ => {
                let what = format!("literal {}", v.string().unwrap_or_default());
                self.unknown.entry(what).or_insert_with(|| self.current.clone());
                Lit::Int(0)
            }
        })
    }

    fn var(&mut self, name: &str, scope: &[(String, VarId)]) -> Expr {
        if let Some((_, v)) = scope.iter().rev().find(|(n, _)| n == name) {
            return Expr::Var(*v);
        }
        if let Some(b) = Builtin::from_name(name) {
            return Expr::Builtin(b);
        }
        if let Some(&g) = self.global_ix.get(name) {
            return Expr::Global(g);
        }
        self.unknown.entry(name.to_string()).or_insert_with(|| self.current.clone());
        Expr::Erased
    }

    fn names(sx: &Sx) -> Option<Vec<String>> {
        sx.list()?.iter().map(Sx::string).collect()
    }

    fn expr(&mut self, sx: &Sx, scope: &mut Vec<(String, VarId)>) -> Expr {
        let Some((head, args)) = sx.head() else { return self.bad("expression", sx) };
        match (head, args) {
            ("var", [name]) => match name.string() {
                Some(n) => self.var(&n, scope),
                None => self.bad("var", sx),
            },
            ("con", _) => match self.con_ref(args) {
                Some(c) => Expr::Con(c),
                None => self.bad("con", sx),
            },
            ("lit", _) => match self.lit(args) {
                Some(l) => Expr::Lit(l),
                None => self.bad("literal", sx),
            },
            ("app", [f, xs @ ..]) if !xs.is_empty() => {
                let f = self.expr(f, scope);
                Expr::App(Box::new(f), xs.iter().map(|x| self.expr(x, scope)).collect())
            }
            ("lam", [params, body]) => {
                let Some(ps) = Self::names(params) else { return self.bad("lam", sx) };
                let n = scope.len();
                let vs = ps.into_iter().map(|p| self.bind(p, scope)).collect();
                let body = self.expr(body, scope);
                scope.truncate(n);
                Expr::Lam(vs, Box::new(body))
            }
            ("let", [name, rhs, body]) => {
                let Some(x) = name.string() else { return self.bad("let", sx) };
                let rhs = self.expr(rhs, scope);
                let v = self.bind(x, scope);
                let body = self.expr(body, scope);
                scope.pop();
                Expr::Let(v, Box::new(rhs), Box::new(body))
            }
            ("letrec", [binds, body]) => {
                let Some(bs) = binds.list() else { return self.bad("letrec", sx) };
                let mut names = Vec::new();
                for b in bs {
                    match b.list() {
                        Some([n, _]) if n.bytes().is_some() => names.push(n.string().unwrap()),
                        _ => return self.bad("letrec binding", b),
                    }
                }
                let n = scope.len();
                let vs: Vec<VarId> = names.into_iter().map(|x| self.bind(x, scope)).collect();
                let rhss: Vec<Expr> = bs.iter().map(|b| self.expr(&b.list().unwrap()[1], scope)).collect();
                let body = self.expr(body, scope);
                scope.truncate(n);
                Expr::LetRec(vs.into_iter().zip(rhss).collect(), Box::new(body))
            }
            ("case", [scrut, binder, alts @ ..]) => {
                let scrut = self.expr(scrut, scope);
                let Some(b) = binder.string() else { return self.bad("case", sx) };
                let bv = self.bind(b, scope);
                let mut out = Vec::new();
                for alt in alts {
                    let Some(("alt", [pat, vars, body])) = alt.head() else { return self.bad("alt", alt) };
                    let Some(vs) = Self::names(vars) else { return self.bad("alt", alt) };
                    let pat = match pat {
                        Sx::Atom(a) if a == "default" => Pat::Default,
                        _ => match pat.head() {
                            Some(("con", a)) => match self.con_ref(a) {
                                Some(c) => Pat::Con(c),
                                None => return self.bad("pattern", pat),
                            },
                            Some(("lit", a)) => match self.lit(a) {
                                Some(l) => Pat::Lit(l),
                                None => return self.bad("pattern", pat),
                            },
                            _ => return self.bad("pattern", pat),
                        },
                    };
                    let n = scope.len();
                    let binds = vs.into_iter().map(|v| self.bind(v, scope)).collect();
                    let body = self.expr(body, scope);
                    scope.truncate(n);
                    out.push(Alt { pat, binds, body });
                }
                scope.pop();
                Expr::Case(Box::new(scrut), bv, out)
            }
            ("erased", []) => Expr::Erased,
            _ => self.bad("expression", sx),
        }
    }
}
