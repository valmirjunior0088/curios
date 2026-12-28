//! The threads a module is validated and compiled across: a pool of this crate's own.
//!
//! Wasmtime spreads its work over the pool whose thread calls it, and over the process's own where none does, which panics where the system refuses it one thread. Why the pool is this crate's, and what it is made of where threads are short, are `README.md`'s to say.

#[cfg(test)]
mod tests;

use {
    curios_common::Unstarted,
    curios_native::Stop,
    rayon::{ThreadBuilder, ThreadPool, ThreadPoolBuilder},
    std::{
        io,
        num::NonZero,
        sync::{
            Arc, Mutex,
            mpsc::{Sender, channel},
        },
        thread,
    },
};

/// What `work` answers, run on a thread of the pool, over which whatever of the engine it calls spreads what it does. Everything of the engine that does so is called through here, or it asks for the process's own pool.
///
/// The refusal is the machine's, where it starts not one thread, and the next call asks again.
pub fn across_threads<T: Send>(work: impl FnOnce() -> T + Send) -> Result<T, Stop> {
    Ok(pool()?.install(work))
}

/// The pool, made at the first ask and kept for the process.
fn pool() -> Result<Arc<ThreadPool>, Stop> {
    static POOL: Mutex<Option<Arc<ThreadPool>>> = Mutex::new(None);
    let mut kept = POOL.lock().expect("making the pool never panics");
    if let Some(pool) = &*kept {
        return Ok(Arc::clone(pool));
    }

    // A machine that does not say how many threads it gives this process is asked for one, the fewest a pool is made of.
    let asked = thread::available_parallelism().unwrap_or(NonZero::<usize>::MIN);
    let threads = as_many(asked, idle_thread).map_err(|error| {
        Stop::of(
            "host failure",
            format_args!(
                "the machine starts the compiler no thread to compile on: {}",
                Unstarted(&error)
            ),
        )
    })?;

    Ok(Arc::clone(kept.insert(Arc::new(pool_of(threads)))))
}

/// `asked` of what `start` starts, or, where it is refused one, half of those it was given, rounded up; the refusal where it was given none. The other half is let go, for what is started after.
fn as_many<T>(
    asked: NonZero<usize>,
    mut start: impl FnMut() -> io::Result<T>,
) -> io::Result<Vec<T>> {
    let mut given = Vec::new();
    while given.len() < asked.get() {
        match start() {
            Ok(one) => given.push(one),
            Err(error) if given.is_empty() => return Err(error),
            // Fewer threads make the same machine code, only later, so there is nothing to say of the one refused.
            Err(_) => {
                given.truncate(given.len().div_ceil(2));
                break;
            }
        }
    }

    Ok(given)
}

/// A thread that waits to be handed a worker of a pool, and ends where it is let go of without one.
fn idle_thread() -> io::Result<Sender<ThreadBuilder>> {
    let (hand, handed) = channel::<ThreadBuilder>();
    thread::Builder::new().spawn(move || {
        if let Ok(worker) = handed.recv() {
            worker.run();
        }
    })?;

    Ok(hand)
}

/// The pool whose workers run on `threads`, each already started, so that making it asks the system for nothing.
fn pool_of(threads: Vec<Sender<ThreadBuilder>>) -> ThreadPool {
    let workers = threads.len();
    let mut threads = threads.into_iter();

    ThreadPoolBuilder::new()
        .num_threads(workers)
        .spawn_handler(|worker| {
            threads
                .next()
                .expect("a pool has as many workers as it has threads")
                .send(worker)
                .expect("a thread waits until it is handed a worker");

            Ok(())
        })
        .build()
        .expect("a pool is refused by its threads alone, and each is started")
}
