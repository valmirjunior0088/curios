//! A reply that comes later: what a row's answerer hands over in its place ([`Later`]), and what a host files of it until the call that asked is answered ([`Awaited`]).
//!
//! **A cut asks, and the call answers once what it asked for has ended.** A program cuts a call it no longer waits for, a timeout the commonest of what does, and goes on once the call answers. What only waits ends as it is let go of, so its cut answers at once. Work does not: a system call on a thread runs on whatever becomes of who asked for it, so its cut answers once it has returned, and a scope that is over has nothing of its own still under way. Which of the two a reply is, only its answerer knows, so it is said where the reply is made ([`Later::new`], [`Later::worked`]) and carried by it from there; a `Later` is no future, since one awaited inside another would say nothing of it.
//!
//! **A reply that came is given or dropped.** One may come and its call be cut before it reads it, and what it brought is then nobody's, which some of it has to hear: a file read so has its place put back. So a reply comes as the step that gives it, run as its call reads it ([`Later::map`]) and dropped, with all it holds, where the call is cut.

use std::{
    any::Any,
    pin::Pin,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
    task::{Context, Poll},
};

/// A reply that comes later: what a row's host answers where the reply is not there yet. The host files it and polls it between a program's turns, the call that asked suspending meanwhile on the handle it is filed under ([`HostOps::later`](super::HostOps::later)), and it crosses as `R` does once it has come.
pub struct Later<R> {
    /// What it comes to, or nothing where the work that makes it stopped short, told that its call was cut.
    coming: Pin<Box<dyn Future<Output = Option<Given<R>>> + Send>>,
    ends: Ends,
}

/// The step that gives a reply that came.
type Given<R> = Box<dyn FnOnce() -> R + Send>;

/// What ends a reply still to come whose call is cut.
enum Ends {
    /// Letting go of it: it only waits.
    LetGo,
    /// Its coming: what makes it runs on until then, told of the cut meanwhile.
    Come(Told),
}

/// Whether the call a piece of work answers was cut, which the work asks where it can stop short, as the removal of a tree does between two entries: what it would go on to do is wanted by nobody.
#[derive(Clone, Default)]
pub struct Told(Arc<AtomicBool>);

impl Told {
    /// Whether the call was cut.
    pub fn cut(&self) -> bool {
        self.0.load(Ordering::Acquire)
    }

    fn tell(&self) {
        self.0.store(true, Ordering::Release);
    }
}

impl<R: Send + 'static> Later<R> {
    /// The reply `future` comes to, which only waits for it: a call cut meanwhile drops the future, and with it all that was asked for.
    pub fn new(future: impl Future<Output = R> + Send + 'static) -> Self {
        Self {
            coming: Box::pin(async move { Some(given(future.await)) }),
            ends: Ends::LetGo,
        }
    }

    /// The reply `future` comes to, made by work that dropping the future would leave running: a call cut meanwhile is over once the reply has come, which nobody reads.
    pub fn worked(future: impl Future<Output = R> + Send + 'static) -> Self {
        Self::told(Told::default(), async move { Some(future.await) })
    }

    /// [`worked`](Self::worked), by work that asks `told` whether to go on, and comes to nothing where it stopped short, as only a call that was cut has it do.
    pub fn told(told: Told, future: impl Future<Output = Option<R>> + Send + 'static) -> Self {
        Self {
            coming: Box::pin(async move { future.await.map(given) }),
            ends: Ends::Come(told),
        }
    }

    /// The reply `then` makes of what `first` comes to, once it has, cut as [`told`](Self::told) work is: where `first` comes to nothing, told of the cut, the call is over.
    pub fn after<T: Send + 'static>(
        told: Told,
        first: impl Future<Output = Option<T>> + Send + 'static,
        then: impl FnOnce(T) -> Later<R> + Send + 'static,
    ) -> Self {
        Self {
            coming: Box::pin(async move { then(first.await?).coming.await }),
            ends: Ends::Come(told),
        }
    }

    /// The reply `made` makes of this one as its call reads it, cut as this one is: a reply nobody reads is dropped, and `made` never run.
    pub fn map<T>(self, made: impl FnOnce(R) -> T + Send + 'static) -> Later<T> {
        let Self { coming, ends } = self;

        Later {
            coming: Box::pin(async move {
                let give = coming.await?;

                Some(Box::new(move || made(give())) as Given<T>)
            }),
            ends,
        }
    }

    /// This reply as a host files it, its type erased.
    pub fn erased(self) -> Later<Settled> {
        self.map(|reply| Box::new(reply) as Settled)
    }

    /// Look whether the reply has come, and read it where it has, waking `context`'s waker once it can come where it has not.
    pub fn poll(&mut self, context: &mut Context<'_>) -> Poll<R> {
        self.coming
            .as_mut()
            .poll(context)
            .map(|give| give.expect(STOPPED_SHORT)())
    }
}

/// The step that gives `reply`, which came as it is.
fn given<R: Send + 'static>(reply: R) -> Given<R> {
    Box::new(move || reply)
}

/// Why a reply that nobody cut has come to something.
const STOPPED_SHORT: &str = "work stops short only where it was told that its call was cut";

/// What a reply that comes later settles with, its type erased for the host that holds it: only the adapter that filed it reads it back, as the reply it was.
pub type Settled = Box<dyn Any + Send>;

/// A reply to come as a host files it: the reply, still to come or come and not read yet, and whether the call that asked for it was cut.
pub struct Awaited {
    reply: Reply,
    cut: bool,
}

enum Reply {
    Coming(Later<Settled>),
    Come(Option<Given<Settled>>),
}

/// How a call answered later is over.
pub enum Ended {
    /// Its reply came, and is the call's.
    Settled(Settled),
    /// It was cut, and what it asked for has ended: nobody reads what that came to.
    Cut,
}

impl Awaited {
    /// `later`, to be looked at until it has come.
    pub fn new(later: Later<Settled>) -> Self {
        Self {
            reply: Reply::Coming(later),
            cut: false,
        }
    }

    /// Whether the reply has come, by what the last look found.
    pub fn has_come(&self) -> bool {
        matches!(self.reply, Reply::Come(_))
    }

    /// Look whether the reply has come, where the last look found it still to come, and keep it once it has.
    pub fn look(&mut self, context: &mut Context<'_>) -> bool {
        if let Reply::Coming(later) = &mut self.reply
            && let Poll::Ready(give) = later.coming.as_mut().poll(context)
        {
            self.reply = Reply::Come(give);
        }

        self.has_come()
    }

    /// How the call is over, asked again, `cut` where it is cut by this asking; or this reply again where it is not over yet. A call once cut stays so.
    pub fn ended(mut self, cut: bool, context: &mut Context<'_>) -> Result<Ended, Self> {
        self.cut |= cut;

        if self.cut
            && let Reply::Coming(later) = &self.reply
        {
            match &later.ends {
                // Without a look: let go of, it is over whether or not it could have come.
                Ends::LetGo => return Ok(Ended::Cut),
                Ends::Come(told) => told.tell(),
            }
        }

        self.look(context);
        match self.reply {
            Reply::Come(_) if self.cut => Ok(Ended::Cut),
            Reply::Come(give) => Ok(Ended::Settled(give.expect(STOPPED_SHORT)())),
            Reply::Coming(_) => Err(self),
        }
    }
}

#[cfg(test)]
mod tests;
