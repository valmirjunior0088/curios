//! Blocking work run off the thread that asks for it, and the threads it runs on: what a cut waits for ([`worked`]), and what a cut leaves running ([`left`]).
//!
//! **A blocking call cannot be stopped, so its thread is held until it returns.** Work whose cut is over once it has ended has no more threads than there are branches of a program waiting for it, so nothing bounds them here: how many branches there are is the program's to say, and a bound would let that many stuck calls deny every other. A thread is started where none is idle, and ends once it has been idle a while.
//!
//! **What a cut leaves running is bounded, and apart.** A name lookup the resolver never answers and a serial port's drain on a device that takes no output are over for the program as they are cut, and their threads are not, so a program that asks again and again would pile them up. They have threads of their own, at most [`LEFT_THREADS`], past which such work waits for one to come free, and nothing else waits behind them.
//!
//! **Neither side sleeps at once.** Most of this work is over in microseconds, as a write the system takes into its memory is, and what a hand-over costs is then the two threads put to sleep and woken, each waiting its turn on a busy machine. So whoever asked looks for the answer for [`AWAKE`] before it waits to be woken, and a thread left without work looks for more as long, as [Go leaves a goroutine its processor](https://github.com/golang/go/blob/master/src/runtime/proc.go) for the first 20 µs of a system call.
//!
//! **Where the system refuses a pool its last thread, the work queued for one is refused, never run on the thread that asked.** That thread is the host's, which never waits on a peer, as the crate's `README.md` decides, and nothing else would ever take the work; so each piece answers the system's error, which its row answers in its failure lane, and an embedder's work, whose row may have none, ends the run with.

use {
    curios_abi::{Later, Told},
    std::{
        collections::VecDeque,
        hint, io, mem,
        panic::{self, AssertUnwindSafe},
        pin::Pin,
        sync::{Arc, Condvar, LazyLock, Mutex, MutexGuard},
        task::{Context, Poll, Waker},
        thread,
        time::{Duration, Instant},
    },
};

/// The most threads that run at once what a cut leaves running: past it, such work waits for a thread to come free.
const LEFT_THREADS: usize = 64;

/// Why the lock of a pool's state is never poisoned.
const HELD: &str = "no thread panics while it holds the pool's state";

/// Why the lock of a piece of work's outcome is never poisoned.
const OUTCOME: &str = "no thread panics while it holds a piece of work's outcome";

/// How long either side of a hand-over looks for the other before it sleeps. It is the longest that asking for such work holds up whoever asked.
const AWAKE: Duration = Duration::from_micros(20);

/// How long a thread waits for work before it ends.
const KEEP_ALIVE: Duration = Duration::from_secs(10);

/// Run `work` off the thread that asks, and answer later what it returns, or the error the system refused it a thread with, `work` never run then. A call cut meanwhile is over once `work` has returned. A panic in `work` is raised again where the reply is looked at.
pub fn worked<T: Send + 'static>(
    work: impl FnOnce() -> T + Send + 'static,
) -> Later<io::Result<T>> {
    Later::worked(WORKED.start(work))
}

/// [`worked`] for work that asks whether its call was cut, and comes to nothing where it stops short for that.
pub fn worked_until<T: Send + 'static>(
    work: impl FnOnce(&Told) -> Option<T> + Send + 'static,
) -> Later<io::Result<T>> {
    let told = Told::default();
    let asked = told.clone();
    let answer = WORKED.start(move || work(&asked));

    Later::told(told, async move { answer.await.transpose() })
}

/// [`worked`] for work that may never return, whose cut leaves it running, its answer unread: one of at most [`LEFT_THREADS`] at once.
pub fn left<T: Send + 'static>(work: impl FnOnce() -> T + Send + 'static) -> Later<io::Result<T>> {
    Later::new(LEFT.start(work))
}

/// Work asked for ahead of there being any, and its reply, which comes once [`Promised::kept`] has run it: for a reply one place hands over and another's work brings.
pub fn promised<T: Send + 'static>() -> (Promised<T>, Later<io::Result<T>>) {
    let outcome = Outcome::to_come();

    (
        Promised(Arc::clone(&outcome)),
        Later::worked(Blocking(outcome)),
    )
}

/// The place of the work [`promised`] is a reply of.
pub struct Promised<T>(Arc<Mutex<Outcome<T>>>);

impl<T: Send + 'static> Promised<T> {
    /// Run `work` off the thread that asks, as [`worked`] does: its reply is the one promised, whether or not anybody waits for it.
    pub fn kept(self, work: impl FnOnce() -> T + Send + 'static) {
        WORKED.run(delivering(self.0, work));
    }
}

/// The job that runs `work`, or is refused, and the future that answers what came of it.
fn handed<T: Send + 'static>(work: impl FnOnce() -> T + Send + 'static) -> (Job, Blocking<T>) {
    let outcome = Outcome::to_come();

    (delivering(Arc::clone(&outcome), work), Blocking(outcome))
}

/// The job that runs `work`, or is refused, and leaves what came of it in `outcome`.
fn delivering<T: Send + 'static>(
    outcome: Arc<Mutex<Outcome<T>>>,
    work: impl FnOnce() -> T + Send + 'static,
) -> Job {
    Box::new(move |thread: io::Result<()>| {
        let value = thread.map(|()| panic::catch_unwind(AssertUnwindSafe(work)));
        let mut outcome = outcome.lock().expect(OUTCOME);
        outcome.value = Some(value);

        outcome.waker.take()
    })
}

/// What a piece of blocking work returns, once it has: private, since dropping it does not end the work, which only the [`Later`] made of it says.
struct Blocking<T>(Arc<Mutex<Outcome<T>>>);

/// What a piece of blocking work came to, if it has, and the waker of whoever waits for it: what it returned or the panic it raised, or the error that left it no thread.
struct Outcome<T> {
    value: Option<io::Result<thread::Result<T>>>,
    waker: Option<Waker>,
}

impl<T> Outcome<T> {
    /// What nothing has come of yet, and nobody waits for.
    fn to_come() -> Arc<Mutex<Self>> {
        Arc::new(Mutex::new(Self {
            value: None,
            waker: None,
        }))
    }
}

impl<T> Future for Blocking<T> {
    type Output = io::Result<T>;

    fn poll(self: Pin<&mut Self>, context: &mut Context<'_>) -> Poll<io::Result<T>> {
        let mut outcome = self.0.lock().expect(OUTCOME);
        // Looked for the first time, since it is woken for every other.
        if outcome.value.is_none() && outcome.waker.is_none() {
            drop(outcome);
            awake_until(|| self.0.lock().expect(OUTCOME).value.is_some());
            outcome = self.0.lock().expect(OUTCOME);
        }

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

/// Look for [`AWAKE`] whether what another thread brings is `there`, and not at all where the machine runs one thread at a time, which would only keep the other from bringing it.
fn awake_until(there: impl Fn() -> bool) {
    static BESIDE_ANOTHER: LazyLock<bool> =
        LazyLock::new(|| thread::available_parallelism().is_ok_and(|threads| threads.get() > 1));

    if *BESIDE_ANOTHER {
        let sleeps = Instant::now() + AWAKE;
        while !there() && Instant::now() < sleeps {
            hint::spin_loop();
        }
    }
}

/// One piece of work a thread of the pool runs, handed `Ok` by the thread that runs it, or the error that left the pool no thread to run it on. It answers the waker of whoever waits for it, for whoever ran it to wake.
type Job = Box<dyn FnOnce(io::Result<()>) -> Option<Waker> + Send>;

/// Threads, and the work waiting for one.
struct Pool {
    /// The most threads that run at once, where anything bounds them.
    most: Option<usize>,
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

/// The threads of what a cut waits for.
static WORKED: Pool = Pool::new(None);

/// The threads of what a cut leaves running.
static LEFT: Pool = Pool::new(Some(LEFT_THREADS));

impl Pool {
    const fn new(most: Option<usize>) -> Self {
        Self {
            most,
            state: Mutex::new(State {
                queue: VecDeque::new(),
                idle: 0,
                threads: 0,
            }),
            arrived: Condvar::new(),
        }
    }

    /// Run `work` on a thread, and answer what it returns once it has.
    fn start<T: Send + 'static>(
        &'static self,
        work: impl FnOnce() -> T + Send + 'static,
    ) -> Blocking<T> {
        let (job, answer) = handed(work);
        self.run(job);

        answer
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
        let mut state = self.held();
        state.queue.push_back(job);

        if state.queue.len() <= state.idle {
            self.arrived.notify_one();
            return false;
        }
        if self.most.is_some_and(|most| state.threads >= most) {
            return false;
        }

        state.threads += 1;

        true
    }

    /// Give up the thread [`queued`](Self::queued) counted, which the system refused with `error`, and where the pool has no other, refuse every job queued with that error: no thread would ever take them, and the thread that asked never waits on one.
    fn refused(&self, error: &io::Error) {
        let stranded = {
            let mut state = self.held();
            state.threads -= 1;

            if state.threads > 0 {
                return;
            }
            mem::take(&mut state.queue)
        };

        for job in stranded {
            if let Some(waker) = job(Err(again(error))) {
                waker.wake();
            }
        }
    }

    /// A thread's life: run the work it is handed until it has waited [`KEEP_ALIVE`] for none. It is idle again before it wakes whoever waited for its work, so work asked for on hearing of it finds this thread, and none is started beside it.
    fn serve(&self) {
        let mut waiting: Option<Waker> = None;

        loop {
            self.held().idle += 1;
            if let Some(waker) = waiting.take() {
                waker.wake();
            }

            awake_until(|| !self.held().queue.is_empty());
            let Some(job) = self.taken() else {
                return;
            };
            waiting = job(Ok(()));
        }
    }

    /// The next piece of work for a thread that is idle, idle no longer, or none where it has waited [`KEEP_ALIVE`] for one, the thread then counted among the pool's no more.
    fn taken(&self) -> Option<Job> {
        let mut state = self.held();

        loop {
            if let Some(job) = state.queue.pop_front() {
                state.idle -= 1;

                return Some(job);
            }

            let (waited, timeout) = self.arrived.wait_timeout(state, KEEP_ALIVE).expect(HELD);
            state = waited;

            if timeout.timed_out() && state.queue.is_empty() {
                state.idle -= 1;
                state.threads -= 1;

                return None;
            }
        }
    }

    /// The pool's state, locked.
    fn held(&self) -> MutexGuard<'_, State> {
        self.state.lock().expect(HELD)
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
