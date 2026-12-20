//! Blocking work run off the thread that asks for it: [`blocking`], and the pool of threads it runs on.
//!
//! **A thread is started where none is idle, up to a bound, and ends once it has been idle a while.** A blocking call cannot be stopped, so one that never returns — a serial port's drain on a device that takes no output, a name lookup the system resolver never answers — holds its thread for good. A pool of a fixed few would let such calls hold all of it, and every other piece of blocking work would wait behind them; a pool that starts a thread where none is idle keeps them apart, and the bound keeps a flood of them from costing more threads than [`THREADS`].
//!
//! **Where the system refuses the pool its last thread, the work queued for one is refused, never run on the thread that asked.** That thread is the host's, which never waits on a peer, as the crate's `README.md` decides, and nothing else would ever take the work; so each piece answers the system's error, which its row answers in its failure lane.

use std::{
    collections::VecDeque,
    io, mem,
    panic::{self, AssertUnwindSafe},
    pin::Pin,
    sync::{Arc, Condvar, Mutex},
    task::{Context, Poll, Waker},
    thread,
    time::Duration,
};

/// The most threads the pool runs at once: past it, work waits for a thread to come free.
const THREADS: usize = 64;

/// How long a thread waits for work before it ends.
const KEEP_ALIVE: Duration = Duration::from_secs(10);

/// Run `work` on the runtime's pool of threads, off the thread that asks, and answer what it returns once it has: what a host or an embedder answers a row later with where the answer is a blocking call. The future only learns that `work` is done, so any executor may await it, the run's own among them; dropping it leaves `work` to finish, its answer unread. A panic in `work` is raised again where the future is polled. Where the system refuses the pool every thread, `work` never runs, and the future answers the error the system refused the last one with.
pub fn blocking<T: Send + 'static>(work: impl FnOnce() -> T + Send + 'static) -> Blocking<T> {
    let (job, answer) = handed(work);
    POOL.run(job);

    answer
}

/// The job that runs `work`, or is refused, and the future that answers what came of it.
fn handed<T: Send + 'static>(work: impl FnOnce() -> T + Send + 'static) -> (Job, Blocking<T>) {
    let outcome = Arc::new(Mutex::new(Outcome {
        value: None,
        waker: None,
    }));
    let delivered = Arc::clone(&outcome);

    let job: Job = Box::new(move |thread: io::Result<()>| {
        let value = thread.map(|()| panic::catch_unwind(AssertUnwindSafe(work)));
        let waker = {
            let mut outcome = delivered
                .lock()
                .expect("no thread panics while it holds a piece of work's outcome");
            outcome.value = Some(value);
            outcome.waker.take()
        };

        if let Some(waker) = waker {
            waker.wake();
        }
    });

    (job, Blocking(outcome))
}

/// What [`blocking`]'s work returns, once it has.
pub struct Blocking<T>(Arc<Mutex<Outcome<T>>>);

/// What a piece of blocking work came to, if it has, and the waker of whoever waits for it: what it returned or the panic it raised, or the error that left it no thread.
struct Outcome<T> {
    value: Option<io::Result<thread::Result<T>>>,
    waker: Option<Waker>,
}

impl<T> Future for Blocking<T> {
    type Output = io::Result<T>;

    fn poll(self: Pin<&mut Self>, context: &mut Context<'_>) -> Poll<io::Result<T>> {
        let mut outcome = self
            .0
            .lock()
            .expect("no thread panics while it holds a piece of work's outcome");

        match outcome.value.take() {
            Some(Ok(Ok(value))) => Poll::Ready(Ok(value)),
            // Let go before the panic is raised again, which would otherwise poison the outcome as it unwinds.
            Some(Ok(Err(payload))) => {
                drop(outcome);
                panic::resume_unwind(payload)
            }
            Some(Err(refused)) => Poll::Ready(Err(refused)),
            None => {
                outcome.waker = Some(context.waker().clone());

                Poll::Pending
            }
        }
    }
}

/// One piece of work a thread of the pool runs, handed `Ok` by the thread that runs it, or the error that left the pool no thread to run it on.
type Job = Box<dyn FnOnce(io::Result<()>) + Send>;

/// The pool's threads and the work waiting for one.
struct Pool {
    state: Mutex<State>,
    /// Signalled where work arrives for a thread that is idle.
    arrived: Condvar,
}

struct State {
    queue: VecDeque<Job>,
    /// The threads waiting for work.
    idle: usize,
    /// The threads running, idle ones among them.
    threads: usize,
}

static POOL: Pool = Pool::new();

impl Pool {
    const fn new() -> Self {
        Self {
            state: Mutex::new(State {
                queue: VecDeque::new(),
                idle: 0,
                threads: 0,
            }),
            arrived: Condvar::new(),
        }
    }

    /// Queue `job` for a thread: an idle one where the queue leaves one free, a new one where none is and the bound allows, and otherwise the next to come free. A system that refuses the new thread is answered by [`refused`](Self::refused).
    fn run(&'static self, job: Job) {
        if self.queued(job) {
            let started = thread::Builder::new()
                .name("curios-blocking".to_string())
                .spawn(move || self.serve());

            if let Err(error) = started {
                self.refused(&error);
            }
        }
    }

    /// Queue `job`, and answer whether a thread is to be started for it, counted among the pool's already: none where an idle one takes it or the pool is at its bound.
    fn queued(&self, job: Job) -> bool {
        let mut state = self
            .state
            .lock()
            .expect("no thread panics while it holds the pool's state");
        state.queue.push_back(job);

        if state.queue.len() <= state.idle {
            self.arrived.notify_one();
            return false;
        }
        if state.threads >= THREADS {
            return false;
        }

        state.threads += 1;

        true
    }

    /// Give up the thread [`queued`](Self::queued) counted, which the system refused with `error`, and where the pool has no other, refuse every job queued with that error: no thread would ever take them, and the thread that asked never waits on one.
    fn refused(&self, error: &io::Error) {
        let stranded = {
            let mut state = self
                .state
                .lock()
                .expect("no thread panics while it holds the pool's state");
            state.threads -= 1;

            if state.threads > 0 {
                return;
            }
            mem::take(&mut state.queue)
        };

        for job in stranded {
            job(Err(again(error)));
        }
    }

    /// A thread's life: run the work it is handed until it has waited [`KEEP_ALIVE`] for none.
    fn serve(&self) {
        loop {
            let job = {
                let mut state = self
                    .state
                    .lock()
                    .expect("no thread panics while it holds the pool's state");

                loop {
                    if let Some(job) = state.queue.pop_front() {
                        break job;
                    }

                    state.idle += 1;
                    let (waited, timeout) = self
                        .arrived
                        .wait_timeout(state, KEEP_ALIVE)
                        .expect("no thread panics while it holds the pool's state");
                    state = waited;
                    state.idle -= 1;

                    if timeout.timed_out() && state.queue.is_empty() {
                        state.threads -= 1;
                        return;
                    }
                }
            };

            job(Ok(()));
        }
    }
}

/// `error` once more, for each job it refuses: the system's by its code, any other by its kind and its words.
fn again(error: &io::Error) -> io::Error {
    match error.raw_os_error() {
        Some(code) => io::Error::from_raw_os_error(code),
        None => io::Error::new(error.kind(), error.to_string()),
    }
}

#[cfg(test)]
mod tests;
