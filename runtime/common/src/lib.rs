//! lhc-rt-common: the trusted runtime core, shared by the interpreter and the
//! native runtime.
//!
//!
//! A program is a pure value: `Done` or `Do(prim, k)`. This crate owns the
//! only loop that performs effects. It asks the machine (interpreter today,
//! compiled code later) for the next step, performs the primitive against the
//! real world, feeds the result to the continuation, and repeats.
//!
//! The primitive table ([`Prim`]) is closed: it is everything a program can do.
//! Panics stop at this boundary.

pub mod layout;
mod prim;

pub use prim::{Data, Kind, Prim, World};

/// A bug in the program (not an expected failure): stops the run.
#[derive(Debug)]
pub struct Panic(pub String);

/// One step of a program.
pub enum Step<K> {
    Done,
    Do { prim: Prim, args: Vec<Data>, k: K },
}

/// Something that can evaluate a program to its next step.
pub trait Machine {
    /// A continuation: what to do with a primitive's result.
    type Cont;
    fn start(&mut self) -> Result<Step<Self::Cont>, Panic>;
    fn resume(&mut self, k: Self::Cont, result: Data) -> Result<Step<Self::Cont>, Panic>;
}

/// Run a program to completion and return the process exit code.
pub fn run<M: Machine>(machine: &mut M, world: &mut World) -> i32 {
    let mut step = machine.start();
    loop {
        match step {
            Ok(Step::Done) => {
                world.flush();
                return 0;
            }
            Ok(Step::Do { prim, args, k }) => {
                step = match world.perform(prim, args) {
                    Ok(r) => machine.resume(k, r),
                    Err(e) => Err(Panic(e)),
                }
            }
            Err(Panic(msg)) => {
                world.flush();
                eprintln!("panic: {msg}");
                return 101;
            }
        }
    }
}
