//! A reply that comes later: what a row's answerer hands over in its place ([`Later`]), and what a host files of it until the call that asked is answered ([`Awaited`]).
//!
//! **A cut asks, and the call answers once what it asked for has ended.** A program cuts a call it no longer waits for, a timeout the commonest of what does, and goes on once the call answers. What only waits ends as it is let go of, so its cut answers at once. Work does not: a system call on a thread runs on whatever becomes of who asked for it, so its cut answers once it has returned, and a scope that is over has nothing of its own still under way. Which of the two a reply is, only its answerer knows, so it is said where the reply is made ([`Later::new`], [`Later::worked`]) and carried by it from there; a `Later` is no future, since one awaited inside another would say nothing of it.

use std::{
    any::Any,
    pin::Pin,
    task::{Context, Poll},
};

/// A reply that comes later: what a row's host answers where the reply is not there yet. The host files it and polls it between a program's turns, the call that asked suspending meanwhile on the handle it is filed under ([`HostOps::later`](super::HostOps::later)), and it crosses as `R` does once it has come.
pub struct Later<R> {
    coming: Pin<Box<dyn Future<Output = R> + Send>>,
    ends: Ends,
}

/// What ends a reply still to come whose call is cut.
#[derive(Clone, Copy)]
enum Ends {
    /// Letting go of it: it only waits.
    LetGo,
    /// Its coming: what makes it runs on until then.
    Come,
}

impl<R: 'static> Later<R> {
    /// The reply `future` comes to, which only waits for it: a call cut meanwhile drops the future, and with it all that was asked for.
    pub fn new(future: impl Future<Output = R> + Send + 'static) -> Self {
        Self {
            coming: Box::pin(future),
            ends: Ends::LetGo,
        }
    }

    /// The reply `future` comes to, made by work that dropping the future would leave running: a call cut meanwhile is over once the reply has come, which nobody reads.
    pub fn worked(future: impl Future<Output = R> + Send + 'static) -> Self {
        Self {
            coming: Box::pin(future),
            ends: Ends::Come,
        }
    }

    /// The reply `made` makes of this one once it has come, cut as this one is.
    pub fn map<T>(self, made: impl FnOnce(R) -> T + Send + 'static) -> Later<T> {
        let Self { coming, ends } = self;

        Later {
            coming: Box::pin(async move { made(coming.await) }),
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
        self.coming.as_mut().poll(context)
    }
}

/// What a reply that comes later settles with, its type erased for the host that holds it: only the adapter that filed it reads it back, as the reply it was.
pub type Settled = Box<dyn Any + Send>;

/// A reply to come as a host files it: the reply, still to come or come and not read yet, and whether the call that asked for it was cut.
pub struct Awaited {
    reply: Reply,
    cut: bool,
}

enum Reply {
    Coming(Later<Settled>),
    Come(Settled),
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
            && let Poll::Ready(settled) = later.poll(context)
        {
            self.reply = Reply::Come(settled);
        }

        self.has_come()
    }

    /// How the call is over, asked again, `cut` where it is cut by this asking; or this reply again where it is not over yet. A call once cut stays so.
    pub fn ended(mut self, cut: bool, context: &mut Context<'_>) -> Result<Ended, Self> {
        self.cut |= cut;

        // Let go of without a look: dropped, it is over whether or not it could have come.
        if self.cut
            && let Reply::Coming(Later {
                ends: Ends::LetGo, ..
            }) = self.reply
        {
            return Ok(Ended::Cut);
        }

        self.look(context);
        match self.reply {
            Reply::Come(_) if self.cut => Ok(Ended::Cut),
            Reply::Come(settled) => Ok(Ended::Settled(settled)),
            Reply::Coming(_) => Err(self),
        }
    }
}

#[cfg(test)]
mod tests;
