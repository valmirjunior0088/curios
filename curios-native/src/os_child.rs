//! Children of the native host: spawning a program with each standard stream wired as the guest asked, reaping it on a thread that signals a pipe the scheduler polls, and killing it by pid only while that pid is still its own.
//!
//! A thread does the reaping's blocking wait, records the end, and writes one byte to a pipe whose read end is the child's handle, so a watch sees the exit as readiness and `proc_wait` reads the record at once. One thread per child is the native host's cost for observing an exit without a signal handler; the guest never sees it.
//!
//! **The pid is the one raw OS identity the host holds that the OS recycles**, so the reaper never frees it behind `kill`'s back. It waits with `waitid(WEXITED | WNOWAIT)`, which leaves the exited child a zombie whose pid stays reserved, and only then, holding the child's state, reaps it and records how it ended — or the errno that kept it from knowing. `kill` holds the same state, so it signals only a child with no recorded end, whose pid is still its own, and answers `ok` without signaling once an end is recorded. **Host assumption:** the embedding process leaves `SIGCHLD` at its default and reaps nothing itself. A process that auto-reaps lets the OS free a pid the moment its child exits, which only a pidfd could guard, and macOS has none.
//!
//! Every fallible step of spawning comes before the child exists: the arguments are checked, each piped stream's pipe is made with the parent's end non-blocking, the reaper's pipe is made, and the reaper thread is started, waiting for the child to be handed to it. Once the child exists nothing can fail, so there is no half-spawned state to unwind.

use {
    super::failure_from_error,
    curios_abi::{ChildExit, Failure, StdioMode},
    rustix::fd::{AsFd, BorrowedFd},
    std::{
        num::NonZeroU32,
        os::{
            fd::OwnedFd,
            unix::{ffi::OsStrExt, process::ExitStatusExt},
        },
        sync::{Arc, Mutex, mpsc},
    },
};

/// How a child ended, once the reaper has recorded it: its exit, or the failure that kept the reaper from observing one. `None` while it runs — and while it runs, its pid is its own.
type End = Option<Result<ChildExit, Failure>>;

/// A running child as the host files it: `done` is the read end of a pipe the reaper writes to once it has recorded the end, so a watch sees the exit; `end` then holds it; `pid` is what `proc_kill` addresses while no end is recorded. Dropping it closes the pipe's read end; the reaper's later write fails with `EPIPE` and is discarded, and the child is reaped regardless.
pub struct Running {
    done: OwnedFd,
    end: Arc<Mutex<End>>,
    pid: rustix::process::Pid,
}

impl Running {
    /// How the child ended, once the reaper has recorded it.
    pub fn end(&self) -> End {
        *self.end.lock().unwrap()
    }

    /// `SIGKILL` the child if no end is recorded, under the lock the reaper records one under — so a pid the reaper has reaped, and the OS may have handed to another process, is never signaled. An ended child answers `ok` unsignaled.
    pub fn kill(&self) -> Result<(), Failure> {
        let end = self.end.lock().unwrap();

        if end.is_some() {
            return Ok(());
        }

        rustix::process::kill_process(self.pid, rustix::process::Signal::KILL)
            .map_err(errno_failure)
    }
}

/// The read end of the pipe the reaper writes to once it has recorded the end: what a watch waits on to see the exit.
impl AsFd for Running {
    fn as_fd(&self) -> BorrowedFd<'_> {
        self.done.as_fd()
    }
}

/// Everything `proc_spawn` hands back: the running child and the parent's end of each piped stream, already non-blocking.
pub struct Spawned {
    pub child: Running,
    pub stdin: Option<OwnedFd>,
    pub stdout: Option<OwnedFd>,
    pub stderr: Option<OwnedFd>,
}

/// An OS errno as the failure the row reports.
fn errno_failure(errno: rustix::io::Errno) -> Failure {
    failure_from_error(std::io::Error::from(errno))
}

/// Whether `argv`, `cwd` and `env` can name a program at all: an empty `argv` names none, a NUL fits in no C string, and an environment entry needs a name before its `=`.
fn valid(argv: &[Box<[u8]>], cwd: Option<&[u8]>, env: &[Box<[u8]>]) -> bool {
    let no_nul = |bytes: &[u8]| !bytes.contains(&0);

    !argv.is_empty()
        && argv.iter().all(|arg| no_nul(arg))
        && cwd.is_none_or(no_nul)
        && env
            .iter()
            .all(|entry| no_nul(entry) && !entry.is_empty() && entry[0] != b'=')
}

/// One standard stream's wiring, and the parent's end of its pipe when it is piped. The parent's end is non-blocking, since its reader suspends on it and a read that blocked on one pipe while the child filled the other is the deadlock every process library documents; the child's end stays blocking, as a program expects its standard streams to be. Both ends are close-on-exec, so no other child inherits either.
fn wiring(
    mode: StdioMode,
    parent_reads: bool,
) -> Result<(std::process::Stdio, Option<OwnedFd>), Failure> {
    match mode {
        StdioMode::Inherit => Ok((std::process::Stdio::inherit(), None)),
        StdioMode::Null => Ok((std::process::Stdio::null(), None)),
        StdioMode::Pipe => {
            let (reader, writer) = std::io::pipe().map_err(failure_from_error)?;
            let (reader, writer) = (OwnedFd::from(reader), OwnedFd::from(writer));
            let (child, parent) = match parent_reads {
                true => (writer, reader),
                false => (reader, writer),
            };

            let flags = rustix::fs::fcntl_getfl(&parent).map_err(errno_failure)?;
            rustix::fs::fcntl_setfl(&parent, flags | rustix::fs::OFlags::NONBLOCK)
                .map_err(errno_failure)?;

            Ok((std::process::Stdio::from(child), Some(parent)))
        }
    }
}

/// How a reaped child ended. A signal that ended a child is never zero, and an exit code is `WEXITSTATUS`, a byte.
fn child_exit(status: std::process::ExitStatus) -> ChildExit {
    match status
        .signal()
        .and_then(|signal| NonZeroU32::new(signal.unsigned_abs()))
    {
        Some(signal) => ChildExit::Signal(signal),
        None => ChildExit::Code(status.code().map_or(0, |code| code as u8)),
    }
}

/// Wait for `child` to exit without reaping it, then reap it and record the end under the state `kill` reads, and only then signal `done`.
fn reap(mut child: std::process::Child, end: &Mutex<End>) {
    let pid = rustix::process::Pid::from_child(&child);

    // An interruption is not an exit, so the wait resumes; any other failure means the child cannot be waited on — something else reaped it — and is recorded as the end, which also keeps `kill` from a pid that may no longer be the child's.
    let exited = loop {
        match rustix::process::waitid(
            rustix::process::WaitId::Pid(pid),
            rustix::process::WaitIdOptions::EXITED | rustix::process::WaitIdOptions::NOWAIT,
        ) {
            Ok(_) => break Ok(()),
            Err(rustix::io::Errno::INTR) => continue,
            Err(errno) => break Err(errno_failure(errno)),
        }
    };

    let mut recorded = end.lock().unwrap();

    *recorded =
        Some(exited.and_then(|()| child.wait().map(child_exit).map_err(failure_from_error)));
}

/// Start the program `argv[0]` with the arguments after it, in `cwd` where there is one and in the parent's directory otherwise, with `env`'s `NAME=VALUE` entries laid over the inherited environment (an entry without `=` names a variable set to the empty string), and each standard stream wired as its mode says. Arguments no program can take are refused with `EINVAL` before anything is made, and a directory the system cannot enter, an empty path among them, fails as the system fails it.
pub fn spawn(
    argv: &[Box<[u8]>],
    cwd: Option<&[u8]>,
    env: &[Box<[u8]>],
    (stdin, stdout, stderr): (StdioMode, StdioMode, StdioMode),
) -> Result<Spawned, Failure> {
    if !valid(argv, cwd, env) {
        return Err(errno_failure(rustix::io::Errno::INVAL));
    }

    let (program, args) = argv.split_first().expect("a valid argv names a program");
    let mut command = std::process::Command::new(std::ffi::OsStr::from_bytes(program));

    command.args(args.iter().map(|arg| std::ffi::OsStr::from_bytes(arg)));

    if let Some(cwd) = cwd {
        command.current_dir(std::ffi::OsStr::from_bytes(cwd));
    }

    for entry in env {
        let split = entry.iter().position(|&byte| byte == b'=');
        let (name, value) = match split {
            Some(index) => (&entry[..index], &entry[index + 1..]),
            None => (&entry[..], &[][..]),
        };

        command.env(
            std::ffi::OsStr::from_bytes(name),
            std::ffi::OsStr::from_bytes(value),
        );
    }

    let (stdin_wiring, stdin) = wiring(stdin, false)?;
    let (stdout_wiring, stdout) = wiring(stdout, true)?;
    let (stderr_wiring, stderr) = wiring(stderr, true)?;

    command
        .stdin(stdin_wiring)
        .stdout(stdout_wiring)
        .stderr(stderr_wiring);

    let (done, signal) = std::io::pipe().map_err(failure_from_error)?;
    let end = Arc::new(Mutex::new(None));
    let (hand_off, handed) = mpsc::channel::<std::process::Child>();

    // The reaper is started before the child, waiting to be handed it, so starting it is a failure that leaves nothing behind. A child that does not start drops the sender, and the reaper ends without one.
    let recorded = end.clone();
    std::thread::Builder::new()
        .name("curios-reaper".to_string())
        .spawn(move || {
            if let Ok(child) = handed.recv() {
                reap(child, &recorded);

                let _ = rustix::io::write(OwnedFd::from(signal), &[1]);
            }
        })
        .map_err(failure_from_error)?;

    let child = command.spawn().map_err(failure_from_error)?;
    let pid = rustix::process::Pid::from_child(&child);

    hand_off
        .send(child)
        .expect("the reaper waits for its child");

    Ok(Spawned {
        child: Running {
            done: OwnedFd::from(done),
            end,
            pid,
        },
        stdin,
        stdout,
        stderr,
    })
}
