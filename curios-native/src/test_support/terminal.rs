//! A pseudo-terminal as a test holds one: the near end it types on and reads, the far end a program takes, and a program that has it for its controlling terminal.

use {
    rustix::{
        event::{PollFd, PollFlags, Timespec, poll},
        process::{ioctl_tiocsctty, setsid},
        pty::{OpenptFlags, grantpt, openpt, ptsname, unlockpt},
    },
    std::{
        ffi::OsStr,
        fs::{File, OpenOptions},
        os::{
            fd::{AsFd, OwnedFd},
            unix::{ffi::OsStrExt, fs::OpenOptionsExt},
        },
        process::{Child, ExitStatus},
        thread::sleep,
        time::{Duration, Instant},
    },
};

/// A pseudo-terminal: its near end, and the name its far end opens by.
pub fn pseudo_terminal() -> (OwnedFd, Vec<u8>) {
    let near = openpt(OpenptFlags::RDWR | OpenptFlags::NOCTTY).expect("a pseudo-terminal");
    // Held by the test alone, so what runs on the terminal is hung up on where the test ends first.
    rustix::io::fcntl_setfd(&near, rustix::io::FdFlags::CLOEXEC).expect("the near end is kept");
    grantpt(&near).expect("its far end granted");
    unlockpt(&near).expect("its far end unlocked");
    let name = ptsname(&near, Vec::new()).expect("its far end's name");

    (near, name.into_bytes())
}

/// The far end of the pseudo-terminal named `name`, opened apart from any host. On macOS a terminal's last close discards what its near end has not read, so a test holds one, as a shell holds a program's terminal, to read what a host leaves.
pub fn far_end(name: &[u8]) -> File {
    OpenOptions::new()
        .read(true)
        .write(true)
        .custom_flags(rustix::fs::OFlags::NOCTTY.bits().cast_signed())
        .open(OsStr::from_bytes(name))
        .expect("the far end opens")
}

/// The far end of the pseudo-terminal named `name`, made the controlling terminal of the calling process, which leads a session of its own from here on, as a terminal's window starts a shell: a key that interrupts reaches the process and what it runs. For the child half of a test, since a process leaves its session for good.
pub fn lead_session_on(name: &[u8]) -> File {
    setsid().expect("a session of its own");
    let far = far_end(name);
    ioctl_tiocsctty(&far).expect("its controlling terminal");

    far
}

/// Everything the near end of a pseudo-terminal has to read now, its far end having written it already.
pub fn written_to(near: impl AsFd) -> Vec<u8> {
    let mut buffer = vec![0; 256];
    let read = rustix::io::read(near, &mut buffer).expect("the far end wrote");
    buffer.truncate(read);

    buffer
}

/// What the near end of a pseudo-terminal reads up to the read that brings `marker`, within two minutes, since a compiler may have a program to compile first; a program that never writes it, or a far end that ends before, fails the test rather than holding it.
pub fn read_until(near: impl AsFd, marker: &[u8]) -> Vec<u8> {
    let deadline = Instant::now() + Duration::from_secs(120);
    let mut seen = Vec::new();

    while !seen.windows(marker.len()).any(|bytes| bytes == marker) {
        let left = Timespec::try_from(deadline.saturating_duration_since(Instant::now()))
            .expect("two minutes are a wait a poll takes");
        let mut watched = [PollFd::new(&near, PollFlags::IN)];
        let ready = poll(&mut watched, Some(&left)).expect("the near end is waited on");
        assert_ne!(ready, 0, "nothing arrived in time; read {seen:?}");
        let read = written_to(&near);
        assert!(!read.is_empty(), "the far end ended first; read {seen:?}");
        seen.extend(read);
    }

    seen
}

/// How `child` ended within `wait`; a child still running then is killed, and fails the test rather than holding it: its end is not waited for, since a system may keep a killed process, as macOS does one whose terminal nobody reads.
pub fn ended_within(child: &mut Child, wait: Duration) -> ExitStatus {
    let deadline = Instant::now() + wait;

    while Instant::now() < deadline {
        if let Some(status) = child.try_wait().expect("the child is waited on") {
            return status;
        }
        sleep(Duration::from_millis(10));
    }
    let _ = child.kill();

    panic!("the child outlived its signal");
}
