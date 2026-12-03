//! lhc-rt-common: the trusted runtime core, shared by the interpreter and the
//! native runtime.
//!
//! A program is a pure value: `Done` or `Do(prim, k)`. This crate owns the
//! only loop that performs effects. It asks the machine for the next step,
//! performs the primitive against the real world, feeds the result to the
//! continuation, and repeats.
//!
//! The primitive table ([`Prim`]) is closed: it is everything a program can do.
//! Panics stop at this boundary.
//!
//! Threads are primitives too (`Spawn`, `NewChan`, `Send`, `Recv`). Here they
//! are green threads: the loop below is a round-robin scheduler that switches
//! threads at every effect. The program ends when the main thread does; if
//! every thread is waiting on a channel, that is a deadlock and a panic. (The
//! native runtime runs real OS threads with the same semantics.)

pub mod layout;
mod prim;

use std::collections::VecDeque;

pub use prim::{Data, Kind, Prim, STDERR, STDIN, STDOUT, World};

/// A bug in the program (not an expected failure): stops the run.
#[derive(Debug)]
pub struct Panic(pub String);

/// A primitive's argument: plain data, or a program value.
pub enum Arg<V> {
    Data(Data),
    Value(V),
}

/// What a primitive gives back.
pub enum Reply<V> {
    Data(Data),
    Value(V),
}

/// One step of a thread.
pub enum Step<K, V> {
    Done,
    Do { prim: Prim, args: Vec<Arg<V>>, k: K },
}

pub type StepOf<M> = Step<<M as Machine>::Cont, <M as Machine>::Val>;

/// Something that can evaluate a program to its next step.
pub trait Machine {
    /// A continuation: what to do with a primitive's result.
    type Cont;
    /// A program value (a message, or a program to spawn).
    type Val;
    fn start(&mut self) -> Result<StepOf<Self>, Panic>;
    fn resume(&mut self, k: Self::Cont, result: Reply<Self::Val>) -> Result<StepOf<Self>, Panic>;
    /// Start a new thread running a `Program` value.
    fn spawn(&mut self, program: Self::Val) -> Result<StepOf<Self>, Panic>;
    /// Evaluate a message completely before it is sent (constructors all
    /// the way down; functions are not entered): the work happens in the
    /// sender.
    fn evaluate(&mut self, value: &Self::Val) -> Result<(), Panic>;
}

struct Chan<K, V> {
    queue: VecDeque<V>,
    waiting: VecDeque<(usize, K)>,
}

/// Run a program to completion and return the process exit code.
pub fn run<M: Machine>(machine: &mut M, world: &World) -> i32 {
    let fail = |msg: String| {
        world.flush();
        eprintln!("panic: {msg}");
        101
    };
    // Runnable threads: (thread id, its next step). Thread 0 is main.
    let mut ready: VecDeque<(usize, StepOf<M>)> = VecDeque::new();
    let mut chans: Vec<Chan<M::Cont, M::Val>> = Vec::new();
    let mut threads = 1;
    match machine.start() {
        Ok(s) => ready.push_back((0, s)),
        Err(Panic(m)) => return fail(m),
    }
    loop {
        let Some((tid, step)) = ready.pop_front() else {
            return fail("deadlock: every thread is waiting on a channel".into());
        };
        let (prim, mut args, k) = match step {
            Step::Done if tid == 0 => {
                world.flush();
                return 0;
            }
            Step::Done => continue,
            Step::Do { prim, args, k } => (prim, args, k),
        };
        let next = match prim {
            Prim::Spawn => {
                let Some(Arg::Value(p)) = args.pop() else { return fail("internal error: bad spawn".into()) };
                match machine.spawn(p) {
                    Ok(s) => ready.push_back((threads, s)),
                    Err(Panic(m)) => return fail(m),
                }
                threads += 1;
                machine.resume(k, Reply::Data(Data::Unit))
            }
            Prim::NewChan => {
                chans.push(Chan { queue: VecDeque::new(), waiting: VecDeque::new() });
                machine.resume(k, Reply::Data(Data::Chan(chans.len() as i64 - 1)))
            }
            Prim::Send => {
                let (Some(Arg::Value(v)), Some(Arg::Data(Data::Chan(c)))) = (args.pop(), args.pop()) else {
                    return fail("internal error: bad send".into());
                };
                if let Err(Panic(m)) = machine.evaluate(&v) {
                    return fail(m);
                }
                let Some(ch) = chans.get_mut(c as usize) else { return fail(format!("send on unknown channel {c}")) };
                match ch.waiting.pop_front() {
                    Some((t, wk)) => match machine.resume(wk, Reply::Value(v)) {
                        Ok(s) => ready.push_back((t, s)),
                        Err(Panic(m)) => return fail(m),
                    },
                    None => ch.queue.push_back(v),
                }
                machine.resume(k, Reply::Data(Data::Unit))
            }
            Prim::Recv => {
                let Some(Arg::Data(Data::Chan(c))) = args.pop() else { return fail("internal error: bad recv".into()) };
                let Some(ch) = chans.get_mut(c as usize) else { return fail(format!("receive on unknown channel {c}")) };
                match ch.queue.pop_front() {
                    Some(v) => machine.resume(k, Reply::Value(v)),
                    None => {
                        ch.waiting.push_back((tid, k));
                        continue;
                    }
                }
            }
            _ => {
                let data = args
                    .into_iter()
                    .map(|a| match a {
                        Arg::Data(d) => Ok(d),
                        Arg::Value(_) => Err(()),
                    })
                    .collect::<Result<Vec<_>, _>>();
                let Ok(data) = data else { return fail(format!("internal error: bad arguments to {prim:?}")) };
                match world.perform(prim, data) {
                    Ok(r) => machine.resume(k, Reply::Data(r)),
                    Err(e) => return fail(e),
                }
            }
        };
        match next {
            Ok(s) => ready.push_back((tid, s)),
            Err(Panic(m)) => return fail(m),
        }
    }
}
