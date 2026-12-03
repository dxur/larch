//! lhc: the larch Haskell compiler.
//!
//! M0 pipeline: lhc-frontend (GHC) writes erased Core as `.lhcir`; lhc lowers
//! it and interprets `Main.main` through the runtime's step loop.

mod buffers;
mod builtins;
mod closed;
mod codegen;
mod consteval;
mod core;
mod eval;
mod fuse;
mod ir;
mod lift;
mod mir;
mod sexp;
mod simplify;
mod specialise;
mod strict;
mod unroll;

use std::path::{Path, PathBuf};
use std::process::Command;

const USAGE: &str = "\
usage: lhc run FILE.hs [-- ARGS...]      compile and run (--native: as a native binary)
       lhc build FILE.hs [-o OUT]        compile to a native executable (--emit-llvm: keep OUT.ll)
       lhc check FILE.hs                 compile only
       lhc core FILE.hs                  print the optimised Core
       lhc mir FILE.hs                   print the unrolled program
       lhc ir FILE.hs -o OUT.lhcir       write the front end's IR
       lhc exec FILE.lhcir [-- ARGS...]  run an IR file
       lhc ide-flags                     the GHC flags of lhc's language (for editors)

options: -O0 (no optimisation), -O1 (simplify only), default -O2 (simplify + unroll)
         -i DIR (also look for modules in DIR; repeatable)

env: LHC_FRONTEND (lhc-frontend binary), LHC_CORE (core library dir)
debug: LHC_PASSES=1 (size after each pass), LHC_LINT=1 (lint after each pass),
       LHC_FUSE_DEBUG=1 (fusion sites),
       LHC_UNROLL_DEBUG=1 (residuals and run-time cases left by the unroller),
       LHC_EVAL_DEBUG=1 (which state parameters arrive evaluated),
       LHC_STATS=1 (build with heap/refcount/residue counters)";

fn main() {
    // The M0 interpreter recurses on the native stack; give it plenty.
    let t = std::thread::Builder::new().stack_size(4 << 30).spawn(|| {
        let code = match cli(std::env::args().skip(1).collect()) {
            Ok(code) => code,
            Err(e) => {
                eprintln!("lhc: {e}");
                1
            }
        };
        // Exit without unwinding: dropping deep lazy structures is wasted work.
        std::process::exit(code)
    });
    let _ = t.expect("spawn interpreter thread").join();
    std::process::exit(101);
}

fn cli(args: Vec<String>) -> Result<i32, String> {
    let (ours, prog_args) = match args.iter().position(|a| a == "--") {
        Some(i) => (args[..i].to_vec(), args[i + 1..].to_vec()),
        None => (args, Vec::new()),
    };
    let level = if ours.iter().any(|a| a == "-O0") {
        0
    } else if ours.iter().any(|a| a == "-O1") {
        1
    } else {
        2
    };
    let opt = level > 0;
    // `-i DIR`: extra module directories, for every command.
    let mut ours = ours;
    let mut includes = Vec::new();
    while let Some(i) = ours.iter().position(|a| a == "-i") {
        if i + 1 >= ours.len() {
            return Err("-i needs a directory".into());
        }
        includes.push(ours.remove(i + 1));
        ours.remove(i);
    }
    let _ = INCLUDES.set(includes);
    let native = ours.iter().any(|a| a == "--native");
    let emit_llvm = ours.iter().any(|a| a == "--emit-llvm");
    let ours: Vec<&str> =
        ours.iter().map(String::as_str).filter(|a| !matches!(*a, "-O0" | "-O1" | "-O2" | "--native" | "--emit-llvm")).collect();
    match ours.as_slice() {
        ["run", file] if native => {
            let exe = std::env::temp_dir().join(format!("lhc-{}", std::process::id()));
            build(Path::new(file), &exe, false)?;
            let status = Command::new(&exe).args(&prog_args).status().map_err(|e| e.to_string())?;
            let _ = std::fs::remove_file(&exe);
            Ok(status.code().unwrap_or(101))
        }
        ["build", file] => {
            let out = Path::new(file).with_extension("");
            build(Path::new(file), &out, emit_llvm).map(|_| 0)
        }
        ["build", file, "-o", out] => build(Path::new(file), Path::new(out), emit_llvm).map(|_| 0),
        ["run", file] => {
            let prog = compile(Path::new(file), opt)?;
            Ok(if level >= 2 { run_unrolled(prog, prog_args) } else { run(prog, prog_args) })
        }
        ["mir", file] => {
            let mut prog = compile(Path::new(file), opt)?;
            let mut m = unroll::unroll(&mut prog);
            if opt {
                consteval::run(&mut prog, &mut m);
            }
            prog.lower_specs(Some(&mut m));
            print!("{}", m.pretty(&prog));
            Ok(0)
        }
        ["check", file] => compile(Path::new(file), opt).map(|_| 0),
        ["core", file] => {
            print!("{}", compile(Path::new(file), opt)?.pretty());
            Ok(0)
        }
        ["ide-flags"] => {
            let out = Command::new(frontend_exe()?)
                .arg("--core")
                .arg(core_dir())
                .args(INCLUDES.get().unwrap().iter().flat_map(|d| ["-i", d.as_str()]))
                .arg("--print-flags")
                .output()
                .map_err(|e| e.to_string())?;
            if !out.status.success() {
                return Err(String::from_utf8_lossy(&out.stderr).into_owned());
            }
            print!("{}", String::from_utf8_lossy(&out.stdout));
            Ok(0)
        }
        ["ir", file, "-o", out] => frontend(Path::new(file), Path::new(out)).map(|_| 0),
        ["exec", file] => {
            let prog = load(Path::new(file), opt)?;
            Ok(run(prog, prog_args))
        }
        _ => Err(USAGE.into()),
    }
}

fn run(prog: core::Program, args: Vec<String>) -> i32 {
    let mut interp = match eval::Interp::new(ir::from_core(&prog), "Main.main") {
        Ok(i) => i,
        Err(e) => {
            eprintln!("lhc: {e}");
            return 1;
        }
    };
    lhc_rt_common::run(&mut interp, &lhc_rt_common::World::new(args))
}

/// Compile to a native executable: Core → MIR → LLVM IR → clang, linked
/// with the native runtime.
fn build(file: &Path, out: &Path, keep_ll: bool) -> Result<(), String> {
    let mut prog = compile(file, true)?;
    let mut m = unroll::unroll(&mut prog);
    consteval::run(&mut prog, &mut m);
    lift::lift(&mut prog, &mut m);
    prog.lower_specs(Some(&mut m));
    let ll = codegen::generate(&prog, &m);
    let ll_path = out.with_extension("ll");
    std::fs::write(&ll_path, ll).map_err(|e| format!("{}: {e}", ll_path.display()))?;
    let rt = runtime_lib()?;
    let status = Command::new("clang")
        .args(["-O2", "-Wno-override-module", "-o"])
        .arg(out)
        .arg(&ll_path)
        .arg(&rt)
        .args(["-lgcc_s", "-lutil", "-lrt", "-lpthread", "-lm", "-ldl", "-lc"])
        .status()
        .map_err(|e| format!("running clang: {e}"))?;
    if !keep_ll {
        let _ = std::fs::remove_file(&ll_path);
    }
    if status.success() { Ok(()) } else { Err("clang failed".into()) }
}

/// liblhc_rt_native.a, built by cargo next to this lhc binary.
fn runtime_lib() -> Result<PathBuf, String> {
    let exe = std::env::current_exe().map_err(|e| e.to_string())?;
    let lib = exe.parent().unwrap().join("liblhc_rt_native.a");
    if lib.exists() { Ok(lib) } else { Err(format!("{} not found: run `cargo build` at the repository root", lib.display())) }
}

fn run_unrolled(mut prog: core::Program, args: Vec<String>) -> i32 {
    let mut m = unroll::unroll(&mut prog);
    prog.lower_specs(Some(&mut m));
    let interp = match eval::Interp::new(ir::from_core(&prog), "Main.main") {
        Ok(i) => i,
        Err(e) => {
            eprintln!("lhc: {e}");
            return 1;
        }
    };
    let mut machine = eval::MirMachine::new(interp, ir::from_mir(&m));
    lhc_rt_common::run(&mut machine, &lhc_rt_common::World::new(args))
}

fn compile(file: &Path, opt: bool) -> Result<core::Program, String> {
    let out = std::env::temp_dir().join(format!("lhc-{}.lhcir", std::process::id()));
    frontend(file, &out)?;
    let prog = load(&out, opt);
    let _ = std::fs::remove_file(&out);
    prog
}

/// Parse, lower to Core, optimise, and keep only what `Main.main` needs.
fn load(file: &Path, opt: bool) -> Result<core::Program, String> {
    let src = std::fs::read(file).map_err(|e| format!("{}: {e}", file.display()))?;
    let modules = sexp::parse_all(&src).map_err(|e| format!("{}: {e}", file.display()))?;
    let errors = |what: &str, errs: Vec<String>| {
        let mut msg = format!("{what}:");
        for e in errs {
            msg.push_str("\n  error: ");
            msg.push_str(&e);
        }
        msg
    };
    let mut prog = core::lower(&modules).map_err(|e| errors("could not lower the program", e))?;
    let main = prog.global("Main.main").ok_or("no `Main.main` to run")?;
    prog.retain_reachable(&[main]);
    // LHC_PASSES=1: the size of the program after each pass, on stderr.
    // LHC_LINT=1: lint the program after each pass (names the pass that
    // broke it).
    let trace = std::env::var_os("LHC_PASSES").is_some();
    let lint_each = std::env::var_os("LHC_LINT").is_some();
    let size = |p: &core::Program, what: &str| {
        if trace {
            eprintln!("{what:>12}: {} nodes", p.globals.iter().map(|g| g.body.size()).sum::<usize>());
        }
        if lint_each {
            let errs = p.lint();
            if !errs.is_empty() {
                eprintln!("{}", errors(&format!("Core lint failed after {what}"), errs.into_iter().take(10).collect()));
                if std::env::var("LHC_LINT").as_deref() == Ok("2") {
                    eprintln!("{}", p.pretty());
                }
                std::process::exit(1);
            }
        }
    };
    if opt {
        size(&prog, "lowered");
        simplify::simplify(&mut prog);
        size(&prog, "simplify");
        // Evaluate what can be evaluated now, then let the simplifier use it.
        if consteval::run_core(&mut prog) > 0 {
            size(&prog, "consteval");
            simplify::simplify(&mut prog);
            size(&prog, "simplify");
        }
        // Known dictionaries and functions passed to a function: a copy
        // of it per static argument, so no unknown call is left.
        if specialise::specialise(&mut prog) > 0 {
            size(&prog, "specialise");
            simplify::simplify(&mut prog);
            size(&prog, "simplify");
        }
        // Local loops become globals, so fusion sees them as calls.
        if lift::lift_core(&mut prog) > 0 {
            size(&prog, "lift");
            simplify::simplify(&mut prog);
            size(&prog, "simplify");
        }
        // Fuse producer/consumer compositions into loops. A fused producer
        // can make its consumer a fusion site: repeat while that happens.
        for _ in 0..4 {
            if fuse::fuse(&mut prog) == 0 {
                break;
            }
            size(&prog, "fuse");
            simplify::simplify(&mut prog);
            size(&prog, "simplify");
        }
        // Counting loops that sum polynomials become formulas.
        if closed::run(&mut prog) > 0 {
            size(&prog, "closed");
            simplify::simplify(&mut prog);
            size(&prog, "simplify");
        }
        // Lists built by accumulation and then walked become buffers.
        if buffers::run(&mut prog) > 0 {
            size(&prog, "buffers");
            simplify::simplify(&mut prog);
            size(&prog, "simplify");
        }
        let main = prog.global("Main.main").unwrap();
        prog.retain_reachable(&[main]);
    }
    let lint = prog.lint();
    if !lint.is_empty() {
        return Err(errors("internal error: Core lint failed", lint));
    }
    Ok(prog)
}

fn frontend(file: &Path, out: &Path) -> Result<(), String> {
    let exe = frontend_exe()?;
    let status = Command::new(&exe)
        .arg("--core")
        .arg(core_dir())
        .arg("--cache")
        .arg(repo().join("target/lhc-cache"))
        .args(INCLUDES.get().map(Vec::as_slice).unwrap_or_default().iter().flat_map(|d| ["-i", d.as_str()]))
        .arg("-o")
        .arg(out)
        .arg(file)
        .status()
        .map_err(|e| format!("running {}: {e}", exe.display()))?;
    if status.success() { Ok(()) } else { Err(format!("{} failed to compile", file.display())) }
}

static INCLUDES: std::sync::OnceLock<Vec<String>> = std::sync::OnceLock::new();

fn core_dir() -> PathBuf {
    let d = std::env::var_os("LHC_CORE").map(PathBuf::from).unwrap_or_else(|| repo().join("libs/core/src"));
    std::fs::canonicalize(&d).unwrap_or(d)
}

fn repo() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../..")
}

fn frontend_exe() -> Result<PathBuf, String> {
    if let Some(p) = std::env::var_os("LHC_FRONTEND") {
        return Ok(PathBuf::from(p));
    }
    // Built by `larch build` into the workspace's shared target/.
    let base = repo().join("target");
    ["release", "debug"]
        .iter()
        .map(|p| base.join(p).join("lhc-frontend"))
        .find(|p| p.exists())
        .ok_or_else(|| "lhc-frontend not built: run `larch build` at the repository root (or set LHC_FRONTEND)".into())
}
