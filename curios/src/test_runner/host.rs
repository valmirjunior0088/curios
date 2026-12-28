//! The host a test runs under natively: the operating system's, with what a test writes on the standard streams relayed through the transcript on its way, a line each quoted beneath the test's node, so what a test wrote reads as the test's.

#[cfg(test)]
mod tests;

use {
    crate::{Opened, Quoted, Relayed, Taken, Wrote, relay, written_out, written_past},
    curios_abi::{Answered, ChildHandles, Failure, Handle, HostFront, HostOps, Later, StdioMode},
    std::sync::{Arc, Mutex, MutexGuard, PoisonError},
};

/// The test in hand, by the tree its node stands open on, and what it has written on the standard streams: shared by the host that relays each write and the runner that closes the test's node.
pub struct Frame {
    tree: Opened,
    relayed: Mutex<Relayed>,
}

impl Frame {
    /// The test whose node stands open on `tree`, before it writes anything.
    pub fn of(tree: Opened) -> Self {
        Self {
            tree,
            relayed: Mutex::default(),
        }
    }

    /// What the test has written, held. A writer that panicked left the column it reached, so its poison is passed over.
    fn relayed(&self) -> MutexGuard<'_, Relayed> {
        self.relayed.lock().unwrap_or_else(PoisonError::into_inner)
    }

    /// What the test wrote, as its node is closed by.
    pub fn wrote(&self) -> Wrote {
        self.relayed().wrote()
    }
}

/// Which of the standard streams a test writes `handle` is, where it is one.
fn quoted_of(handle: &Handle) -> Option<Quoted> {
    match handle {
        Handle::Stdout => Some(Quoted::Output),
        Handle::Stderr => Some(Quoted::Error),
        Handle::Stdin | Handle::Held(_) => None,
    }
}

/// A host in front of `host`, which answers every row: the test's own writes are never held back, and each line of them is written behind the frame.
pub struct TestHost<H> {
    host: H,
    frame: Arc<Frame>,
}

impl<H> TestHost<H> {
    /// `host`, with what the test writes through it framed, and told to `frame`.
    pub fn new(host: H, frame: Arc<Frame>) -> Self {
        Self { host, frame }
    }

    /// Note that the host holds nothing more of what the test wrote on the stream `quoted` names, where it is one.
    fn holds_none(&self, quoted: Option<Quoted>) {
        if let Some(quoted) = quoted {
            written_out(&mut self.frame.relayed(), quoted);
        }
    }
}

impl<H: HostOps> HostFront for TestHost<H> {
    type Behind = H;

    fn behind(&self) -> &H {
        &self.host
    }

    fn handle_write(&self, h: Handle, b: Box<[u8]>) -> Answered<Result<(), Failure>> {
        let Some(quoted) = quoted_of(&h).filter(|_| !b.is_empty()) else {
            return self.host.handle_write(h, b);
        };

        relay(
            self.frame.tree,
            &mut self.frame.relayed(),
            quoted,
            &b,
            |framed| match self.host.handle_write(h, framed.into()) {
                // Told to wait, the test has written all of it: the host holds what the stream has yet to take.
                reply @ Answered::Now(Err(Failure::WouldBlock)) => Ok(Taken { reply, held: true }),
                Answered::Now(Err(failure)) => Err(failure),
                // One answered later is written to a regular file, where no status is drawn: nothing of it is held that one could stand over.
                reply => Ok(Taken { reply, held: false }),
            },
        )
        .unwrap_or_else(|failure| Answered::Now(Err(failure)))
    }

    fn handle_flush(&self, h: Handle) -> Result<(), Failure> {
        let quoted = quoted_of(&h);
        let flushed = self.host.handle_flush(h);
        if flushed != Err(Failure::WouldBlock) {
            self.holds_none(quoted);
        }

        flushed
    }

    fn handle_finish(&self, h: Handle) -> Answered<Result<(), Failure>> {
        let quoted = quoted_of(&h);
        let finished = self.host.handle_finish(h);
        // What was held is handed on ahead of the end.
        if !matches!(finished, Answered::Now(Err(Failure::WouldBlock))) {
            self.holds_none(quoted);
        }

        finished
    }

    fn handle_close(&self, h: Handle) -> Answered<()> {
        let quoted = quoted_of(&h);
        let closed = self.host.handle_close(h);
        // What was held is dropped.
        self.holds_none(quoted);

        closed
    }

    fn proc_spawn(
        &self,
        argv: Vec<Box<[u8]>>,
        cwd: Option<Box<[u8]>>,
        env: Vec<Box<[u8]>>,
        stdin: StdioMode,
        stdout: StdioMode,
        stderr: StdioMode,
    ) -> Later<Result<ChildHandles, Failure>> {
        // A child that inherits an output writes past this host, so what it writes is not framed. Where it leaves the line is not seen, and is taken as where the test left it. Told as the child is asked for, since what it writes may come before its start is answered.
        if stdout == StdioMode::Inherit || stderr == StdioMode::Inherit {
            written_past(&mut self.frame.relayed());
        }

        self.host.proc_spawn(argv, cwd, env, stdin, stdout, stderr)
    }

    fn tty_take(&self, h: Handle, leave: Box<[u8]>) -> Result<(), Failure> {
        // A terminal taken is written to past this host, unframed: the host behind writes `leave` on it when it is given back.
        written_past(&mut self.frame.relayed());

        self.host.tty_take(h, leave)
    }
}
