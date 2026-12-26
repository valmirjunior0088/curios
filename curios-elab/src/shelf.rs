//! What helpers finish ahead of a walk, and what they take next.
//!
//! A walk makes tasks one after another, each after the ones it needs. Threads beside it, its *helpers*, make tasks ahead of it and leave them here, finished, for the walk to take instead of making them. The walk decides: a task no helper finished is the walk's to make, whatever the reason, so what a helper does moves when a task is made and never what the walk concludes.
//!
//! **A helper is handed what the walk asked for and nothing else** ([`Shelf::ask`]). A task somebody needs and nobody asked for may be one the walk finishes without making it.
//!
//! **No helper waits for a task.** A helper is handed one whose stated needs are all finished. Where making it shows another need, it says so ([`Claimed::needs`]) and the task waits here behind that one, held by nobody. So no wait can close a cycle. A walk that can cut a task short makes one a helper is making as well ([`Shelf::claim`]), and is told where the helper finishes it first ([`Claimed::overtaken`]): the first finished stands, and what no helper can finish costs the walk nothing beside its own making of it. A walk that cannot waits for the helper ([`Shelf::awaited`]), which waits for nobody.
//!
//! **A task claimed is always given back.** [`Claimed`] leaves its task to the walk where it is dropped before it is finished, a panic included.
//!
//! One lock, taken for the moments between tasks and never while one is made.

#[cfg(test)]
mod tests;

use std::{
    collections::BTreeSet,
    mem,
    sync::{
        Arc, Condvar, Mutex, MutexGuard, PoisonError,
        atomic::{AtomicBool, Ordering},
    },
};

/// How a task stands.
#[derive(Debug)]
enum Stand<T> {
    /// Nobody asked for it yet.
    Unasked,
    /// Asked for, and held back by this many needs that have not finished.
    Waiting(usize),
    /// Asked for, with everything it is known to need finished.
    Ready,
    /// Being made.
    Claimed,
    Finished(Arc<T>),
    /// The walk's alone: a helper could not finish it.
    Left,
}

#[derive(Debug)]
struct Task<T> {
    stand: Stand<T>,
    /// Raised as the task is finished, for whoever else is making it, and as the shelf is closed.
    over: Arc<AtomicBool>,
    /// What it is known to need, by the tasks' own numbers: what was stated of it, and what making it showed.
    needs: BTreeSet<usize>,
    /// The tasks held back by this one, each once however often it was asked for.
    behind: BTreeSet<usize>,
}

#[derive(Debug)]
struct State<T> {
    tasks: Vec<Task<T>>,
    /// The tasks that stand [`Stand::Ready`], the lowest number taken first.
    ready: BTreeSet<usize>,
    closed: bool,
}

/// The tasks of one walk, shared by the walk and its helpers. See the module documentation.
#[derive(Debug)]
pub struct Shelf<T> {
    state: Mutex<State<T>>,
    moved: Condvar,
}

/// How a task stands for a walk that may come to its tasks in more than one order, the best to come to first.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Prospect {
    Finished,
    /// Nobody is making it.
    Free,
    /// A helper is making it.
    Claimed,
}

/// What the walk is answered of a task it is about to make.
#[derive(Debug)]
pub enum Claim<'a, T> {
    /// A helper finished it.
    Finished(Arc<T>),
    /// The walk's to make.
    Yours(Claimed<'a, T>),
}

/// A task being made by whoever holds this.
#[derive(Debug)]
pub struct Claimed<'a, T> {
    shelf: &'a Shelf<T>,
    task: usize,
    settled: bool,
}

impl<T> Shelf<T> {
    /// A shelf of as many tasks as `needs` holds, each with the tasks it is known to need ahead of being made. None is asked for yet.
    pub fn new(needs: impl IntoIterator<Item = BTreeSet<usize>>) -> Self {
        Self {
            state: Mutex::new(State {
                tasks: needs
                    .into_iter()
                    .map(|needs| Task {
                        stand: Stand::Unasked,
                        over: Arc::default(),
                        needs,
                        behind: BTreeSet::new(),
                    })
                    .collect(),
                ready: BTreeSet::new(),
                closed: false,
            }),
            moved: Condvar::new(),
        }
    }

    /// Let helpers take `tasks`, each once everything it needs is finished. What they need is not asked for with them: a walk may yet find that it is not to be made.
    pub fn ask(&self, tasks: impl IntoIterator<Item = usize>) {
        let mut state = self.lock();
        for task in tasks {
            state.ask(task);
        }
        self.moved.notify_all();
    }

    /// A task for a helper to make, waited for where none is ready: `None` once the shelf is closed.
    pub fn next(&self) -> Option<Claimed<'_, T>> {
        let mut state = self.lock();
        loop {
            if state.closed {
                return None;
            }
            if let Some(task) = state.ready.pop_first() {
                state.tasks[task].stand = Stand::Claimed;
                return Some(self.claimed(task));
            }
            state = self.wait(state);
        }
    }

    /// `task` for the walk: finished, or the walk's to make, whether a helper is making it too or not.
    pub fn claim(&self, task: usize) -> Claim<'_, T> {
        let mut state = self.lock();
        if let Stand::Finished(made) = &state.tasks[task].stand {
            return Claim::Finished(Arc::clone(made));
        }
        state.ready.remove(&task);
        state.tasks[task].stand = Stand::Claimed;

        Claim::Yours(self.claimed(task))
    }

    /// [`Shelf::claim`], once no helper is making `task`: for a walk whose tasks are not cut short. A helper waits for nobody while it makes a task, so this ends.
    pub fn awaited(&self, task: usize) -> Claim<'_, T> {
        let mut state = self.lock();
        while matches!(state.tasks[task].stand, Stand::Claimed) {
            state = self.wait(state);
        }
        drop(state);

        self.claim(task)
    }

    /// What the walk would do best to come to `task` as things stand: at once where it is finished, last where a helper is making it.
    pub fn prospect(&self, task: usize) -> Prospect {
        match &self.lock().tasks[task].stand {
            Stand::Finished(_) => Prospect::Finished,
            Stand::Unasked | Stand::Waiting(_) | Stand::Ready | Stand::Left => Prospect::Free,
            Stand::Claimed => Prospect::Claimed,
        }
    }

    /// What `task` was finished as, where it is.
    pub fn finished(&self, task: usize) -> Option<Arc<T>> {
        match &self.lock().tasks[task].stand {
            Stand::Finished(made) => Some(Arc::clone(made)),
            Stand::Unasked | Stand::Waiting(_) | Stand::Ready | Stand::Claimed | Stand::Left => {
                None
            }
        }
    }

    /// Send every helper home, whatever it is making: the walk has ended, or goes on alone.
    pub fn close(&self) {
        let mut state = self.lock();
        state.closed = true;
        for task in &state.tasks {
            task.over.store(true, Ordering::Relaxed);
        }
        drop(state);
        self.moved.notify_all();
    }

    fn claimed(&self, task: usize) -> Claimed<'_, T> {
        Claimed {
            shelf: self,
            task,
            settled: false,
        }
    }

    /// A thread that panicked held the lock over no half-made change: each change below is whole before anything in it can fail.
    fn lock(&self) -> MutexGuard<'_, State<T>> {
        self.state.lock().unwrap_or_else(PoisonError::into_inner)
    }

    fn wait<'a>(&self, state: MutexGuard<'a, State<T>>) -> MutexGuard<'a, State<T>> {
        self.moved
            .wait(state)
            .unwrap_or_else(PoisonError::into_inner)
    }
}

impl<T> Claimed<'_, T> {
    /// The task's number.
    pub fn task(&self) -> usize {
        self.task
    }

    /// What the task is known to need, each finished where a helper was handed it.
    pub fn needed(&self) -> BTreeSet<usize> {
        self.shelf.lock().tasks[self.task].needs.clone()
    }

    /// What is raised once making the task is no more use: another who was making it finished it first, or the shelf was closed. `None` where it is closed already, when a helper has nothing to make and the walk makes what it makes alone.
    pub fn overtaken(&self) -> Option<Arc<AtomicBool>> {
        let state = self.shelf.lock();

        (!state.closed).then(|| Arc::clone(&state.tasks[self.task].over))
    }

    /// The task is finished as `made`.
    pub fn finish(mut self, made: impl Into<Arc<T>>) {
        let made = made.into();
        self.settle(|state, task| {
            // Another who was making it may have put it back.
            state.ready.remove(&task);
            state.tasks[task].stand = Stand::Finished(made);
            state.tasks[task].over.store(true, Ordering::Relaxed);
            state.release(task);
        });
    }

    /// Making the task showed that it needs `needs` too: it waits behind them, for whoever takes it next.
    pub fn needs(mut self, needs: impl IntoIterator<Item = usize>) {
        self.settle(|state, task| {
            state.tasks[task].needs.extend(needs);
            state.tasks[task].stand = Stand::Unasked;
            state.ask(task);
        });
    }

    /// Settle the task by `change`, unless another who was making it finished it first, which stands.
    fn settle(&mut self, change: impl FnOnce(&mut State<T>, usize)) {
        self.settled = true;
        let mut state = self.shelf.lock();
        if !matches!(state.tasks[self.task].stand, Stand::Finished(_)) {
            change(&mut state, self.task);
        }
        drop(state);
        self.shelf.moved.notify_all();
    }
}

/// Dropped before it was settled, the task is left to the walk.
impl<T> Drop for Claimed<'_, T> {
    fn drop(&mut self) {
        if !self.settled {
            self.settle(|state, task| state.tasks[task].stand = Stand::Left);
        }
    }
}

impl<T> State<T> {
    /// Ask for `task`, where nobody has.
    fn ask(&mut self, task: usize) {
        if !matches!(self.tasks[task].stand, Stand::Unasked) {
            return;
        }
        let held = self.tasks[task]
            .needs
            .iter()
            .copied()
            .filter(|need| !matches!(self.tasks[*need].stand, Stand::Finished(_)))
            .collect::<Vec<_>>();
        self.tasks[task].stand = Stand::Waiting(held.len());
        for need in &held {
            self.tasks[*need].behind.insert(task);
        }
        if held.is_empty() {
            self.make_ready(task);
        }
    }

    /// `task` has finished: whatever it alone held back is ready.
    fn release(&mut self, task: usize) {
        for behind in mem::take(&mut self.tasks[task].behind) {
            // One the walk claimed meanwhile, finished or left, waits for nothing.
            if let Stand::Waiting(held) = &mut self.tasks[behind].stand {
                *held -= 1;
                if *held == 0 {
                    self.make_ready(behind);
                }
            }
        }
    }

    fn make_ready(&mut self, task: usize) {
        self.tasks[task].stand = Stand::Ready;
        self.ready.insert(task);
    }
}
