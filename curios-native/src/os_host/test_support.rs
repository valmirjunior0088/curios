//! What the native host's suites share: a wait driven to its answer, a pseudo-terminal, and the loopback endpoints and pipes they read and write.

pub use crate::test_support::{
    ended_within, far_end, lead_session_on, pseudo_terminal, read_until, written_to,
};

use {super::*, std::sync::mpsc};

/// What `later` comes to, filed with `host` and waited for as a run waits for it.
pub fn come<R: Send + 'static>(host: &OsHost, later: Later<R>) -> R {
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
    fn come(self, host: &OsHost) -> R;
}

impl<R: Send + 'static> Come<R> for Later<R> {
    fn come(self, host: &OsHost) -> R {
        come(host, self)
    }
}

impl<R: Send + 'static> Come<R> for Answered<R> {
    fn come(self, host: &OsHost) -> R {
        match self {
            Answered::Now(reply) => reply,
            Answered::Later(later) => come(host, later),
        }
    }
}

/// The reply filed with `host` under `token`, which has come and is the call's.
pub fn read<R: 'static>(host: &OsHost, token: &Handle) -> R {
    let Ok(Some(Ended::Settled(settled))) = host.settled(token.clone(), false) else {
        panic!("the reply has come");
    };

    *settled.downcast::<R>().expect("a reply settles as itself")
}

/// Whether a watch of `handle`, asking to read or to write as said, is ready now.
pub fn watched(host: &OsHost, handle: &Handle, readable: bool, writable: bool) -> bool {
    let watch = host.handle_watch(handle.clone(), readable, writable);
    let ready = host.handle_ready(vec![watch.clone()]);
    host.handle_close(watch);

    ready == [0]
}

/// Whether a watch of `handle`, asking to read or to write as said, is ready within five seconds: a program's wait, beside a deadline so that a handle never readied fails its test rather than holding it.
pub fn awaited(host: &OsHost, handle: &Handle, readable: bool, writable: bool) -> bool {
    any_awaited(
        host,
        vec![host.handle_watch(handle.clone(), readable, writable)],
    )
}

/// [`awaited`] for several watches at once, each let go of here: whether one of them is ready in the time.
pub fn any_awaited(host: &OsHost, watches: Vec<Handle>) -> bool {
    let now = host.clock_mono().unwrap();
    let deadline = host.clock_deadline(now.secs + 5, now.nanos);
    let on = watches.iter().chain([&deadline]).cloned().collect();
    host.wait(on).unwrap();
    let ready = host.handle_ready(watches.clone());
    for handle in watches.into_iter().chain([deadline]) {
        host.handle_close(handle);
    }

    !ready.is_empty()
}

/// A listener bound and listening through the host at a loopback port the kernel picked, with the canonical `ip:port` blob `dns_lookup` would answer for it.
///
/// Bound at port zero and read back, never probed and released: a released port is free only until the next probe takes it, and the two tests that need one run in parallel, so a probe-and-release helper would have the second test bind the port the first is about to.
pub fn loopback_listener(host: &OsHost) -> (Handle, Vec<u8>) {
    let listener = host.socket_listen(Box::from(*b"127.0.0.1:0")).unwrap();

    let port = locked(&listener, |held| match &held.resource {
        Some(OsResource::Listener(socket)) => socket
            .local_addr()
            .expect("a bound address")
            .as_socket()
            .expect("an IP address")
            .port(),
        _ => panic!("the listener is filed as one"),
    })
    .expect("the listener is filed");

    (listener, format!("127.0.0.1:{port}").into_bytes())
}

/// A connected loopback pair: a listener, a client settled through a watch and `socket_finish_connect` where the kernel made it pend, and the accepted server end.
pub fn loopback_pair(host: &OsHost) -> (Handle, Handle, Handle) {
    let (listener, blob) = loopback_listener(host);

    let client = host.socket_open(blob.clone().into()).unwrap();
    if host.socket_connect(client.clone(), blob.into()) == Err(Failure::WouldBlock) {
        assert!(awaited(host, &client, false, true));
        assert_eq!(host.socket_finish_connect(client.clone()), Ok(()));
    }
    assert!(awaited(host, &listener, true, false));
    let server = host.socket_accept(listener.clone()).unwrap();

    (listener, client, server)
}

/// What `act` makes of `host` on a thread of its own, which it must within ten seconds: a host that locked a resource it holds already would never answer, and is failed here in its place.
pub fn in_time<R: Send + 'static>(
    host: &Arc<OsHost>,
    act: impl FnOnce(&OsHost) -> R + Send + 'static,
) -> R {
    let host = Arc::clone(host);
    let (answered, answer) = mpsc::channel();
    std::thread::spawn(move || answered.send(act(&host)));

    answer
        .recv_timeout(std::time::Duration::from_secs(10))
        .expect("the host answers in time")
}
