//! A reply that comes later: what a row's answerer hands over in its place ([`Later`]), and what a host files of it until the call that asked is answered ([`Awaited`]).
//!
//! **A cut asks, and the call answers once what it asked for has ended.** A program cuts a call it no longer waits for, a timeout the commonest of what does, and goes on once the call answers. What only waits ends as it is let go of, so its cut answers at once. Work does not: a system call on a thread runs on whatever becomes of who asked for it, so its cut answers once it has returned, and a scope that is over has nothing of its own still under way. Which of the two a reply is, only its answerer knows, so it is said where the reply is made ([`Later::new`], [`Later::worked`]) and carried by it from there; a `Later` is no future, since one awaited inside another would say nothing of it.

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
    coming: Pin<Box<dyn Future<Output = Option<R>> + Send>>,
    ends: Ends,
}

/// What ends a reply still to come whose call is cut.
enum Ends {
    /// Letting go of it: it only waits.
    LetGo,
    /// Its coming: what makes it runs on until then, told of the cut meanwhile.
    Come(Told),
}

/// Whether the call a piece of work answers was cut, which the work asks where it can stop short, as a walk of a tree does between two entries: what it would go on to do is wanted by nobody.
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

impl<R: 'static> Later<R> {
    /// The reply `future` comes to, which only waits for it: a call cut meanwhile drops the future, and with it all that was asked for.
    pub fn new(future: impl Future<Output = R> + Send + 'static) -> Self {
        Self {
            coming: Box::pin(async move { Some(future.await) }),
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
            coming: Box::pin(future),
            ends: Ends::Come(told),
        }
    }

    /// The reply `made` makes of this one once it has come, cut as this one is.
    pub fn map<T>(self, made: impl FnOnce(R) -> T + Send + 'static) -> Later<T> {
        let Self { coming, ends } = self;

        Later {
            coming: Box::pin(async move { coming.await.map(made) }),
            ends,
        }
    }

    /// This reply as a host files it, its type erased.
    pub fn erased(self) -> Later<Settled>
    where
        R: Send,
    {
        self.map(|reply| Box::new(reply) as Settled)
    }

    /// Look whether the reply has come, waking `context`'s waker once it can where it has not.
    pub fn poll(&mut self, context: &mut Context<'_>) -> Poll<R> {
        self.coming
            .as_mut()
            .poll(context)
            .map(|reply| reply.expect(STOPPED_SHORT))
    }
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
    Come(Option<Settled>),
}

/// How a call answered later is over.
pub enum Ended {
    /// Its reply came, and is the call's.
    Settled(Settled),
    /// It was cut, and what it asked for has ended: nobody reads what that came to.
    Cut,
}

impl Awaited {
    /// `later`, looked at once already and still to come.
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
            && let Poll::Ready(settled) = later.coming.as_mut().poll(context)
        {
            self.reply = Reply::Come(settled);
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
            Reply::Come(settled) => Ok(Ended::Settled(settled.expect(STOPPED_SHORT))),
            Reply::Coming(_) => Err(self),
        }
    }
}

#[cfg(test)]
mod tests;
