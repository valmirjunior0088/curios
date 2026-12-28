//! Children of the native host: spawning a program with each standard stream wired as the guest asked, reaping it on a thread that leaves a pipe the scheduler polls, and killing it by pid only while that pid is still its own.
//!
//! A thread does the reaping's blocking wait, records the end, and closes its end of a pipe whose read end is the child's handle, so a watch sees the exit as the pipe's end and `proc_wait` reads the record at once. The close is the whole signal: a byte written first would wake the watch while the reaper still held its end, and the program woken would hold a descriptor more of a child that has ended. One thread per child is the native host's cost for observing an exit without a signal handler; the guest never sees it.
//!
//! **The pid is the one raw OS identity the host holds that the OS recycles**, so the reaper never frees it behind `kill`'s back. It waits with `waitid(WEXITED | WNOWAIT)`, which leaves the exited child a zombie whose pid stays reserved, and only then, holding the child's state, reaps it and records how it ended — or the errno that kept it from knowing. `kill` holds the same state, so it signals only a child with no recorded end, whose pid is still its own, and answers `ok` without signaling once an end is recorded. **Host assumption:** the embedding process reaps nothing itself. A process that auto-reaps lets the OS free a pid the moment its child exits, which only a pidfd could guard, and macOS has none. The kernel is such a reaper for a process whose `SIGCHLD` is ignored, which whoever started it decides, so the host takes the signal before its first child, in `take_child_signal`.
//!
//! **A key that interrupts or quits is sent to every process of its terminal's foreground group**, so a child on the user's terminal hears it as this process does. Which keys were left to a child while the program waited for it ([`Running::leave`]) is kept beside how it ended, so the reaper reads the one against the other as it records the end ([`Known::ended_by_key`]).
//!
//! **What a start asks the disk for is asked for ahead of it, off the host's thread** ([`look`]). A child holds a copy of every descriptor of this process until its `exec`, and enters its directory and opens its program before that. Started off the thread, one the disk held up would keep a connection the program closed meanwhile open to its peer; so the disk is asked first, and the start is made on the host's thread, which closes nothing while it waits.
//!
//! Every fallible step of spawning comes before the child exists: the arguments are checked, each piped stream's pipe is made with the parent's end non-blocking, the reaper's pipe is made, and the reaper thread is started, which starts the child. Once the child exists nothing can fail, so there is no half-spawned state to unwind.

#[cfg(test)]
mod tests;

use {
    super::{a_program, failure_from_error, recording_an_end, start_failure},
    curios_abi::{ChildExit, Failure},
    rustix::fd::{AsFd, BorrowedFd},
    signal_hook::{consts::SIGCHLD, flag},
    std::{
        collections::BTreeSet,
        env,
        ffi::{OsStr, OsString},
        fs, io,
        io::Read,
        num::NonZeroU32,
        os::{
            fd::OwnedFd,
            unix::{ffi::OsStrExt, fs::PermissionsExt, process::ExitStatusExt},
        },
        path::{Path, PathBuf},
        sync::{Arc, Mutex, MutexGuard, OnceLock, atomic::AtomicBool, mpsc},
    },
};

/// How a child ended, once the reaper has recorded it: its exit, or the failure that kept the reaper from observing one. `None` while it runs — and while it runs, its pid is its own.
type End = Option<Result<ChildExit, Failure>>;

/// What is known of a child: read and written by its reaper, by the thread that meets a signal and by the host, under one lock.
#[derive(Default)]
struct Known {
    end: End,
    /// The signals of the keys left to it while it ran ([`Running::leave`]).
    left: BTreeSet<i32>,
}

impl Known {
    /// The signal of a key left to the child, where that signal is what ended it.
    fn ended_by_key(&self) -> Option<i32> {
        let Some(Ok(ChildExit::Signal(ended))) = self.end else {
            return None;
        };

        self.left
            .iter()
            .copied()
            .find(|signal| signal.unsigned_abs() == ended.get())
    }
}

/// What is known of a child, held.
fn known_of(child: &Mutex<Known>) -> MutexGuard<'_, Known> {
    child
        .lock()
        .expect("no thread panics while it holds what is known of a child")
}

/// A running child as the host files it: `done` is the read end of a pipe the reaper leaves once it has recorded the end, so a watch sees the exit; `known` then holds it; `pid` is what `proc_kill` addresses while no end is recorded. Dropping it closes the pipe's read end, and the child is reaped regardless.
pub struct Running {
    done: OwnedFd,
    known: Arc<Mutex<Known>>,
    pid: rustix::process::Pid,
    /// Whether it talks to its user ([`Running::talks_to_user`]).
    talks_to_user: bool,
}

impl Running {
    /// How the child ended, once the reaper has recorded it.
    pub fn end(&self) -> End {
        known_of(&self.known).end
    }

    /// Whether the child talks to its user, whose keys are then meant for it: it was handed the program's standard input, or it reads what the program feeds it and was handed the program's standard output, as a pager is. One with the null device for its input takes nothing from anybody, and one whose input and output are both the program's is a part of it.
    pub fn talks_to_user(&self) -> bool {
        self.talks_to_user
    }

    /// Leave `signal`, which a key has the terminal send to this process's group, to the child, and say whether it is the child's: where it has no end recorded and is of that group. Asked under the lock an end is recorded under ([`recording_an_end`]), so no key is left to a child whose end the program may have read.
    pub fn leave(&self, signal: i32) -> bool {
        let of_the_group = match rustix::process::getpgid(Some(self.pid)) {
            Ok(group) => group == rustix::process::getpgrp(),
            // It has ended and nobody has recorded it, which leaves macOS no group to read off it: it heard what this process did.
            Err(_) => true,
        };
        let mut known = known_of(&self.known);
        let left = known.end.is_none() && of_the_group;
        if left {
            known.left.insert(signal);
        }

        left
    }

    /// The signal of a key left to the child, where that signal is what ended it.
    pub fn ended_by_key(&self) -> Option<i32> {
        known_of(&self.known).ended_by_key()
    }

    /// `SIGKILL` the child if no end is recorded, under the lock the reaper records one under — so a pid the reaper has reaped, and the OS may have handed to another process, is never signaled. An ended child answers `ok` unsignaled.
    pub fn kill(&self) -> Result<(), Failure> {
        let known = known_of(&self.known);

        if known.end.is_some() {
            return Ok(());
        }

        rustix::process::kill_process(self.pid, rustix::process::Signal::KILL)
            .map_err(errno_failure)
    }
}

/// The read end of the pipe the reaper leaves once it has recorded the end: what a watch waits on to see the exit.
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

/// How one of a child's standard streams is wired, as the program that starts it asked.
pub enum Wiring {
    /// To the program's own stream of the same name, handed on.
    Handed(std::process::Stdio),
    /// To the program, by a pipe.
    Pipe,
    /// To the null device.
    Null,
}

/// One standard stream's wiring, and the parent's end of its pipe when it is piped. The parent's end is non-blocking, since its reader suspends on it and a read that blocked on one pipe while the child filled the other is the deadlock every process library documents; the child's end stays blocking, as a program expects its standard streams to be. Both ends are close-on-exec, so no other child inherits either.
fn wired(
    wiring: Wiring,
    parent_reads: bool,
) -> Result<(std::process::Stdio, Option<OwnedFd>), Failure> {
    match wiring {
        Wiring::Handed(stream) => Ok((stream, None)),
        Wiring::Null => Ok((std::process::Stdio::null(), None)),
        Wiring::Pipe => {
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

/// How a reaped child ended. A signal that ended a child is never zero, and an exit code is `WEXITSTATUS`, a byte. A child is reaped once it has ended, so its status holds one of the two.
fn child_exit(status: std::process::ExitStatus) -> ChildExit {
    match status
        .signal()
        .and_then(|signal| NonZeroU32::new(signal.unsigned_abs()))
    {
        Some(signal) => ChildExit::Signal(signal),
        None => ChildExit::Code(
            status
                .code()
                .expect("a reaped child ended by a signal or an exit") as u8,
        ),
    }
}

/// Take `SIGCHLD` for this process, once, by a handler that does nothing, or answer why it could not be taken.
///
/// **A process started with the signal ignored has its children reaped by the kernel**, so the reaper's wait answers that there is no child and no end is ever known; an ignored signal stays ignored across `exec`, so whoever started this process decided it. A signal that has a handler is not ignored, whatever the handler does, so the kernel keeps each child for the reaper, and `exec` returns a handled signal to its default, so a child starts as one started by hand does. Its arrival interrupts a call the system does not restart, a `poll` among them, as the handlers of the signals that end the process already do.
fn take_child_signal() -> Result<(), Failure> {
    static TAKEN: OnceLock<Result<(), Failure>> = OnceLock::new();

    *TAKEN.get_or_init(|| {
        // The flag is set at each arrival and read by nobody: the handler standing there is what is wanted of it.
        flag::register(SIGCHLD, Arc::new(AtomicBool::new(false)))
            .map(|_| ())
            .map_err(failure_from_error)
    })
}

/// Wait for `child` to exit without reaping it, then reap it and record the end under the state `kill` reads, once every signal that came while it ran has been met ([`recording_an_end`]), and only then signal `done`.
fn reap(mut child: std::process::Child, known: &Mutex<Known>) {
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

    recording_an_end(|| {
        let mut known = known_of(known);
        known.end =
            Some(exited.and_then(|()| child.wait().map(child_exit).map_err(failure_from_error)));

        known.ended_by_key()
    });
}

/// The variable `entry` sets and what to, written `NAME=VALUE`: one without `=` is set to the empty string.
fn variable(entry: &[u8]) -> (&OsStr, &OsStr) {
    let (name, value) = match entry.iter().position(|&byte| byte == b'=') {
        Some(end) => (&entry[..end], &entry[end + 1..]),
        None => (entry, &[][..]),
    };

    (OsStr::from_bytes(name), OsStr::from_bytes(value))
}

/// How much of a program its start reads to learn what kind it is.
const BEGINNING: u64 = 256;

/// Ask the disk for what the start of `argv[0]` in `cwd` with `env` asks of it first, so that the start finds it in memory: the directory, by its path, and the program, opened and its beginning read. It waits as long as the disk does, so it is run off the host's thread.
///
/// **It decides nothing, and says nothing of what it meets.** The start asks the same again and answers for itself: what is not there now may be by then, and a program may be there to be run and not to be read. So a miss here only ends the look, and the refusal a program reads is always the start's own.
pub fn look(argv: &[Box<[u8]>], cwd: Option<&[u8]>, env: &[Box<[u8]>]) {
    let Some(program) = argv.first() else {
        return;
    };
    let directory = cwd.map(|cwd| Path::new(OsStr::from_bytes(cwd)));
    if directory.is_some_and(|directory| fs::metadata(directory).is_err()) {
        return;
    }
    // The child's own search path, which is this process's where `env` says nothing of it.
    let search = env
        .iter()
        .rev()
        .map(|entry| variable(entry))
        .find(|(name, _)| *name == "PATH")
        .map(|(_, value)| value.to_os_string())
        .or_else(|| env::var_os("PATH"));

    for place in tried(program, directory.unwrap_or(Path::new("")), search) {
        if is_read_ahead(&place) {
            return;
        }
    }
}

/// The files a start tries for `program`, in its order: where its name holds a slash, the one it names from `directory`, and otherwise the one of that name in each directory of `search`, one with no name being the child's own. None where nothing says where to search: the system then has places of its own.
fn tried(program: &[u8], directory: &Path, search: Option<OsString>) -> Vec<PathBuf> {
    let name = OsStr::from_bytes(program);
    if program.contains(&b'/') {
        return vec![directory.join(name)];
    }

    search
        .iter()
        .flat_map(env::split_paths)
        .map(|searched| directory.join(searched).join(name))
        .collect()
}

/// Read the beginning of the program at `place`, and say whether one is there to be run, which is where a start looks no further. Anything but a regular file is passed over unopened, as a start refuses it: a FIFO would hold whoever opens it until its other end is.
fn is_read_ahead(place: &Path) -> bool {
    let is_program = fs::metadata(place)
        .is_ok_and(|found| found.is_file() && found.permissions().mode() & 0o111 != 0);

    if is_program && let Ok(program) = fs::File::open(place) {
        // What it holds is the start's to read: only that the disk was asked matters here.
        let _ = io::copy(&mut program.take(BEGINNING), &mut io::sink());
    }

    is_program
}

/// Start the program `argv[0]` with the arguments after it, in `cwd` where there is one and in the parent's directory otherwise, with `env`'s `NAME=VALUE` entries laid over the inherited environment (an entry without `=` names a variable set to the empty string), and each standard stream wired as `wirings` says, input, output and error in that order. What no program can be handed is refused before anything is made ([`a_program`]), and a directory the system cannot enter, an empty path among them, fails as the system fails it.
pub fn spawn(
    argv: &[Box<[u8]>],
    cwd: Option<&[u8]>,
    env: &[Box<[u8]>],
    wirings: [Wiring; 3],
) -> Result<Spawned, Failure> {
    a_program(argv, cwd, env)?;
    take_child_signal()?;

    let (program, args) = argv
        .split_first()
        .expect("an argv that names a program is not empty");
    let mut command = std::process::Command::new(OsStr::from_bytes(program));

    command.args(args.iter().map(|arg| OsStr::from_bytes(arg)));

    if let Some(cwd) = cwd {
        command.current_dir(OsStr::from_bytes(cwd));
    }

    command.envs(env.iter().map(|entry| variable(entry)));

    let talks_to_user = matches!(
        wirings,
        [Wiring::Handed(_), ..] | [Wiring::Pipe, Wiring::Handed(_), _]
    );
    let [stdin, stdout, stderr] = wirings;
    let (stdin_wiring, stdin) = wired(stdin, false)?;
    let (stdout_wiring, stdout) = wired(stdout, true)?;
    let (stderr_wiring, stderr) = wired(stderr, true)?;

    command
        .stdin(stdin_wiring)
        .stdout(stdout_wiring)
        .stderr(stderr_wiring);

    let (done, signal) = std::io::pipe().map_err(failure_from_error)?;
    let known = Arc::new(Mutex::new(Known::default()));
    let (tell, told) = mpsc::channel();

    // The reaper starts the child, so that starting the reaper is a failure that leaves nothing behind, and so that Linux wakes the reaper for the child's end, as it wakes the thread that started a child ([`recording_an_end`]).
    let recorded = known.clone();
    std::thread::Builder::new()
        .name("curios-reaper".to_string())
        .spawn(move || {
            let child = command.spawn().map_err(start_failure);
            // It holds the child's ends of the pipes, and a pipe ends only once this process holds none.
            drop(command);
            tell.send(
                child
                    .as_ref()
                    .map(rustix::process::Pid::from_child)
                    .map_err(|failure| *failure),
            )
            .expect("whoever asked for the child waits to be told of it");

            if let Ok(child) = child {
                reap(child, &recorded);
            }
            // Leaving the pipe is the signal, and nothing is written before it.
            drop(signal);
        })
        .map_err(start_failure)?;

    let pid = told
        .recv()
        .expect("the reaper tells how starting its child went")?;

    Ok(Spawned {
        child: Running {
            done: OwnedFd::from(done),
            known,
            pid,
            talks_to_user,
        },
        stdin,
        stdout,
        stderr,
    })
}
