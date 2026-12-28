//! What the scripted host's suites share: a wait driven to its answer, a watch on a handle, and a child spawned with its streams.

use {
    super::*,
    curios_abi::HostOps,
    std::{
        sync::{Arc, mpsc},
        thread,
        time::Duration,
    },
};

/// What `later` comes to, filed with `host` and waited for as a run waits for it.
pub fn come<R: Send + 'static>(host: &MockHost, later: Later<R>) -> R {
    let settled = match host.later(later.erased()) {
        Ok(settled) => settled,
        Err(token) => loop {
            host.wait(vec![token.clone()]).expect("the wait ends");

            if let Some(Ended::Settled(settled)) = host
                .settled(token.clone(), false)
                .expect("the token names a reply")
            {
                break settled;
            }
        },
    };

    *settled.downcast::<R>().expect("a reply settles as itself")
}

/// A reply that comes later, waited for: what a row answers that the disk may keep waiting.
pub trait Come<R> {
    /// [`come`], filed with `host`.
    fn come(self, host: &MockHost) -> R;
}

impl<R: Send + 'static> Come<R> for Later<R> {
    fn come(self, host: &MockHost) -> R {
        come(host, self)
    }
}

impl<R: Send + 'static> Come<R> for Answered<R> {
    fn come(self, host: &MockHost) -> R {
        match self {
            Answered::Now(reply) => reply,
            Answered::Later(later) => come(host, later),
        }
    }
}

/// The reply filed with `host` under `token`, which has come and is the call's.
pub fn read<R: 'static>(host: &MockHost, token: &Handle) -> R {
    let Ok(Some(Ended::Settled(settled))) = host.settled(token.clone(), false) else {
        panic!("the reply has come");
    };

    *settled.downcast::<R>().expect("a reply settles as itself")
}

/// Whether a watch of `handle`, asking to read or to write as said, is ready now; the watch is closed again.
pub fn watched(host: &MockHost, handle: &Handle, readable: bool, writable: bool) -> bool {
    let watch = host.handle_watch(handle.clone(), readable, writable);
    let ready = host.handle_ready(vec![watch.clone()]);
    host.handle_close(watch);

    ready == [0]
}

/// Spawn `program` with its standard output piped and the rest inherited.
pub fn spawned(host: &MockHost, program: &[u8]) -> ChildHandles {
    host.proc_spawn(
        vec![program.to_vec().into()],
        None,
        vec![],
        StdioMode::Inherit,
        StdioMode::Pipe,
        StdioMode::Inherit,
    )
    .come(host)
    .unwrap()
}

/// What `act` makes of `host` on a thread of its own, which it must within ten seconds: a host that locked a resource it holds already would never answer, and is failed here in its place.
pub fn in_time<R: Send + 'static>(
    host: &Arc<MockHost>,
    act: impl FnOnce(&MockHost) -> R + Send + 'static,
) -> R {
    let host = Arc::clone(host);
    let (answered, answer) = mpsc::channel();
    thread::spawn(move || answered.send(act(&host)));

    answer
        .recv_timeout(Duration::from_secs(10))
        .expect("the host answers in time")
}
