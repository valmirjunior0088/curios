//! Terminals and serial ports: a terminal taken and given back with its settings, and a port opened raw, with its speed, frame and input modes, and its drain.

use {
    super::{test_support::*, *},
    curios_abi::ErrnoCodes,
    curios_common::test_support::*,
    rustix::{
        process::{Resource, Rlimit, getrlimit, setrlimit},
        termios::{ControlModes, InputModes},
    },
    std::{io::Read, os::unix},
};

/// A descriptor that is not a terminal refuses a take and a size as `NoTerminal`, which is how a program learns it has none, whichever errno the platform says it by — Linux answers `ENOTTY`, macOS `ENODEV` — and one never taken has nothing to give back. `/dev/null` rather than a standard stream, because under an interactive `cargo test` stdin *is* a terminal and a passing `tty_take` would leave it in raw mode.
#[test]
fn the_tty_rows_on_a_descriptor_that_is_not_a_terminal_say_there_is_none() {
    let host = OsHost::with_args(vec![]);
    let handle = host
        .file_open(Box::from(*b"/dev/null"), Mode::Read)
        .come(&host)
        .unwrap();

    assert_eq!(
        host.tty_take(handle.clone(), Box::from(*b"leave")),
        Err(Failure::NoTerminal)
    );
    assert_eq!(host.tty_size(handle.clone()), Err(Failure::NoTerminal));
    assert_eq!(host.tty_give(handle.clone()), Ok(()));

    host.handle_close(handle);
}

/// Whether the terminal behind `fd` reads lines and echoes them, as a terminal does before a program takes it.
fn cooked(fd: BorrowedFd<'_>) -> bool {
    tcgetattr(fd)
        .expect("its settings")
        .local_modes
        .contains(LocalModes::ICANON | LocalModes::ECHO)
}

/// A terminal opened read and write by path is taken raw, and given back writes the leave bytes its take recorded before restoring the settings it had: the take's own bytes, and the second take's, which replaced them.
#[test]
fn a_taken_terminal_is_given_back_with_its_leave_bytes_and_its_settings() {
    let (near, name) = pseudo_terminal();
    let host = OsHost::with_args(vec![]);
    let far = host
        .file_open(name.into(), Mode::ReadWrite)
        .come(&host)
        .unwrap();
    let is_cooked = |host: &OsHost| host.with_fd(&far, cooked).expect("a filed descriptor");

    assert!(is_cooked(&host));
    assert_eq!(host.tty_take(far.clone(), Box::from(*b"first")), Ok(()));
    assert!(!is_cooked(&host));
    assert_eq!(
        host.tty_take(far.clone(), Box::from(*b"\x1b[?1049l")),
        Ok(())
    );
    assert_eq!(host.tty_give(far.clone()), Ok(()));
    assert!(is_cooked(&host));
    assert_eq!(written_to(&near), b"\x1b[?1049l");
    assert_eq!(host.tty_give(far.clone()), Ok(()));

    host.handle_close(far);
}

/// Write to `far`, a kilobyte at a time, until the host holds some of it since nobody reads the terminal, and answer all that was written.
fn filled(host: &OsHost, far: &Handle) -> Vec<u8> {
    let mut written = Vec::new();

    for piece in (b'a'..=b'z').cycle() {
        let piece = [piece; 1024];
        written.extend(piece);
        match host.handle_write(far.clone(), Box::from(piece)).come(host) {
            Ok(()) => {}
            Err(Failure::WouldBlock) => break,
            Err(failure) => panic!("the terminal takes what it has room for: {failure}"),
        }
    }

    written
}

/// What the host still holds of a terminal's writes reaches it ahead of its leave bytes, so nothing of the program's comes after them.
#[test]
fn a_terminal_is_given_back_after_what_was_still_held_of_its_writes() {
    let (near, name) = pseudo_terminal();
    let host = OsHost::with_args(vec![]);
    let far = host
        .file_open(name.into(), Mode::ReadWrite)
        .come(&host)
        .unwrap();
    assert_eq!(
        host.tty_take(far.clone(), Box::from(*b"\x1b[?1049l")),
        Ok(())
    );

    let written = filled(&host, &far);
    // Read while it is given back, as a terminal's window reads: a system may take no more of a write until nearly all that came before it is read. The near end stays open to the end of the test.
    let reading = std::thread::spawn(move || {
        let seen = read_until(&near, b"\x1b[?1049l");

        (near, seen)
    });
    assert_eq!(host.tty_give(far.clone()), Ok(()));
    let (_near, seen) = reading.join().expect("the leave bytes are read");

    assert_eq!(seen, [written, b"\x1b[?1049l".to_vec()].concat());
    assert_eq!(host.handle_flush(far.clone()), Ok(()));
    host.handle_close(far);
}

/// A terminal that takes nothing more is given back with its settings and is not said to have had its leave bytes, and what was held of its writes is dropped, so none of it reaches the terminal once somebody else has it.
#[test]
fn a_terminal_that_does_not_take_its_leave_bytes_is_said_not_to_have() {
    let (_near, name) = pseudo_terminal();
    let host = OsHost::with_args(vec![]);
    let far = host
        .file_open(name.into(), Mode::ReadWrite)
        .come(&host)
        .unwrap();
    assert_eq!(
        host.tty_take(far.clone(), Box::from(*b"\x1b[?1049l")),
        Ok(())
    );

    // Its output stopped, as `Ctrl-S` stops it: one that is only full may be emptied by the system at any moment.
    host.with_fd(&far, |fd| tcflow(fd, Action::OOff))
        .expect("a filed descriptor")
        .expect("a terminal's output stops");
    filled(&host, &far);
    assert_eq!(host.tty_give(far.clone()), Err(Failure::TimedOut));
    assert!(host.with_fd(&far, cooked).expect("a filed descriptor"));
    assert_eq!(host.handle_flush(far.clone()), Ok(()));

    host.handle_close(far);
}

/// A taken terminal leaves the keys that interrupt and quit to the system, whichever they are, which discards nothing where one is pressed, and makes a key of the one that suspends.
#[test]
fn a_taken_terminal_leaves_the_interrupt_and_the_quit_to_the_system() {
    let (_near, name) = pseudo_terminal();
    let held = far_end(&name);
    let found = tcgetattr(&held).expect("its settings");
    let host = OsHost::with_args(vec![]);
    let far = host
        .file_open(name.into(), Mode::ReadWrite)
        .come(&host)
        .unwrap();
    assert_eq!(host.tty_take(far, Box::default()), Ok(()));
    let taken = tcgetattr(&held).expect("its settings");

    assert!(
        taken
            .local_modes
            .contains(LocalModes::ISIG | LocalModes::NOFLSH)
    );
    for key in [SpecialCodeIndex::VINTR, SpecialCodeIndex::VQUIT] {
        assert_eq!(taken.special_codes[key], found.special_codes[key]);
    }
    assert_eq!(taken.special_codes[SpecialCodeIndex::VSUSP], NO_KEY);
}

/// A terminal nobody would give back at a signal is not taken: where the system has no pipe left to hear one by, the take says so and the terminal is as it was, and one asked once there is room is given.
#[test]
fn a_terminal_no_signal_would_give_back_is_not_taken() {
    let (_near, name) = pseudo_terminal();
    let held = far_end(&name);
    let host = OsHost::with_args(vec![]);
    let far = host
        .file_open(name.into(), Mode::ReadWrite)
        .come(&host)
        .unwrap();

    let free = rustix::io::fcntl_dupfd_cloexec(&held, 0).expect("a number is free");
    let number = std::os::fd::AsRawFd::as_raw_fd(&free);
    drop(free);
    let room = getrlimit(Resource::Nofile);
    // Room for the one descriptor a take keeps, and for no pipe, which is two.
    let one = Rlimit {
        current: Some(u64::try_from(number).expect("a descriptor's number") + 1),
        maximum: room.maximum,
    };

    setrlimit(Resource::Nofile, one).expect("the limit is lowered");
    let refused = host.tty_take(far.clone(), Box::default());
    setrlimit(Resource::Nofile, room).expect("the limit is raised again");
    assert_eq!(refused, Err(Failure::TooManyFiles));
    assert!(cooked(held.as_fd()));

    assert_eq!(host.tty_take(far, Box::default()), Ok(()));
    assert!(!cooked(held.as_fd()));
}

/// The pseudo-terminal the child half of [`a_terminating_signal_gives_back_every_terminal_taken`] takes, named by the variable its parent sets.
const SIGNALLED_TERMINAL: &str = "CURIOS_TEST_SIGNALLED_TERMINAL";

/// Set beside it where the system is to refuse the wait of the thread that meets the signal.
const REFUSED_WAIT: &str = "CURIOS_TEST_REFUSED_WAIT";

/// A process ended by a terminating signal gives back every terminal it took first, then ends by that signal. A test cannot outlive the signal it sends itself, so its child is this test's own binary run again: given a pseudo-terminal by the variable above, it takes the terminal and waits, and the parent sends it SIGTERM and finds the terminal as the child found it, its leave bytes written. So it is where the system refuses the wait of the thread that meets the signal, every time it is asked.
///
/// The terminal is taken, and the signal caught, ahead of the write the parent waits to read. A child its parent never signals ends on its own, after the parent has given up on it.
#[test]
fn a_terminating_signal_gives_back_every_terminal_taken() {
    if let Some(name) = env::var_os(SIGNALLED_TERMINAL) {
        if env::var_os(REFUSED_WAIT).is_some() {
            watching_by(|_, _| Err(rustix::io::Errno::PERM)).expect("the thread is had");
        }
        let host = OsHost::with_args(vec![]);
        let far = host
            .file_open(name.into_vec().into(), Mode::ReadWrite)
            .come(&host)
            .unwrap();
        host.tty_take(far.clone(), Box::from(*b"\x1b[?1049l"))
            .unwrap();
        host.handle_write(far, Box::from(*b"taken"))
            .come(&host)
            .unwrap();
        std::thread::sleep(std::time::Duration::from_secs(30));

        return;
    }

    for refused in [false, true] {
        let (near, name) = pseudo_terminal();
        let held = far_end(&name);
        let mut command = std::process::Command::new(env::current_exe().unwrap());
        command
            .args([
                "--exact",
                "os_host::device_tests::a_terminating_signal_gives_back_every_terminal_taken",
                "--nocapture",
            ])
            .env(SIGNALLED_TERMINAL, std::ffi::OsStr::from_bytes(&name))
            .stdin(std::process::Stdio::null())
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null());
        if refused {
            command.env(REFUSED_WAIT, "1");
        }
        let mut child = command.spawn().expect("the test runs again as a child");

        read_until(&near, b"taken");
        rustix::process::kill_process(
            rustix::process::Pid::from_child(&child),
            rustix::process::Signal::TERM,
        )
        .expect("the child is signalled");
        let status = ended_within(&mut child, std::time::Duration::from_secs(10));

        assert_eq!(
            std::os::unix::process::ExitStatusExt::signal(&status),
            Some(SIGTERM),
            "refused: {refused}"
        );
        assert_eq!(read_until(&near, b"\x1b[?1049l"), b"\x1b[?1049l");
        assert!(cooked(held.as_fd()), "refused: {refused}");
    }
}

/// What the child half of [`a_terminating_signal_writes_what_was_left_for_standard_error`] leaves for standard error, named by the variable its parent sets.
const SIGNALLED_FAREWELL: &str = "CURIOS_TEST_SIGNALLED_FAREWELL";

/// A process ended by a terminating signal writes on standard error what the last write through [`standard_error_leaving`] left for it, after that write and before the signal ends it: what a live drawing's finish would write, so a status redrawn at the screen's foot is written for good however the command ends. Its child runs as [`a_terminating_signal_gives_back_every_terminal_taken`]'s does.
#[test]
fn a_terminating_signal_writes_what_was_left_for_standard_error() {
    if env::var_os(SIGNALLED_FAREWELL).is_some() {
        standard_error_leaving(b"shown\n", b"farewell\n".to_vec());
        // Read once the write above is over, the farewell left and its lock let go of.
        std::io::stderr()
            .write_all(b"left\n")
            .expect("the parent reads it");
        std::thread::sleep(std::time::Duration::from_secs(30));

        return;
    }

    let mut child = std::process::Command::new(env::current_exe().unwrap())
        .args([
            "--exact",
            "os_host::device_tests::a_terminating_signal_writes_what_was_left_for_standard_error",
            "--nocapture",
        ])
        .env(SIGNALLED_FAREWELL, "1")
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("the test runs again as a child");
    let mut stderr = child
        .stderr
        .take()
        .expect("the child's standard error is piped");
    let mut written = Vec::new();
    let mut chunk = [0; 256];
    while !written.ends_with(b"left\n") {
        let read = stderr.read(&mut chunk).expect("the child writes");
        assert!(read > 0, "the child ended before it wrote: {written:?}");
        written.extend_from_slice(&chunk[..read]);
    }
    rustix::process::kill_process(
        rustix::process::Pid::from_child(&child),
        rustix::process::Signal::TERM,
    )
    .expect("the child is signalled");
    let status = ended_within(&mut child, std::time::Duration::from_secs(10));
    stderr
        .read_to_end(&mut written)
        .expect("what the child wrote last");

    assert_eq!(
        std::os::unix::process::ExitStatusExt::signal(&status),
        Some(SIGTERM)
    );
    assert!(
        written.ends_with(b"shown\nleft\nfarewell\n"),
        "{}",
        String::from_utf8_lossy(&written)
    );
}

/// What the child half of [`nobody_writes_behind_a_farewell`] runs under, named by the variable its parent sets.
const FAREWELL_LAST: &str = "CURIOS_TEST_FAREWELL_LAST";

/// A farewell is the last thing on standard error, whoever else is writing there as the signal comes, and is written once. Whether a writer comes between the farewell and the end is a race, so the signal is sent to twenty children. One whose writers hold the lock for as long as a farewell waits for it ends with none, so what is held of each is that nothing stands behind one, and of them all that there was one.
#[test]
fn nobody_writes_behind_a_farewell() {
    if env::var_os(FAREWELL_LAST).is_some() {
        for _ in 0..4 {
            std::thread::spawn(|| {
                loop {
                    standard_error_leaving(b"shown\n", b"farewell\n".to_vec());
                    // So the farewell's own try finds the lock free.
                    std::thread::sleep(std::time::Duration::from_micros(100));
                }
            });
        }
        std::thread::sleep(std::time::Duration::from_secs(30));

        return;
    }

    let mut farewells = 0;
    for _ in 0..20 {
        let mut child = std::process::Command::new(env::current_exe().unwrap())
            .args([
                "--exact",
                "os_host::device_tests::nobody_writes_behind_a_farewell",
                "--nocapture",
            ])
            .env(FAREWELL_LAST, "1")
            .stdin(std::process::Stdio::null())
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::piped())
            .spawn()
            .expect("the test runs again as a child");
        let mut stderr = child
            .stderr
            .take()
            .expect("the child's standard error is piped");
        let mut written = vec![0; b"shown\n".len()];
        stderr.read_exact(&mut written).expect("the child writes");
        // Read all along, so no write waits for its reader.
        let reader = std::thread::spawn(move || {
            stderr
                .read_to_end(&mut written)
                .expect("what the child writes");

            written
        });
        std::thread::sleep(std::time::Duration::from_millis(20));
        rustix::process::kill_process(
            rustix::process::Pid::from_child(&child),
            rustix::process::Signal::TERM,
        )
        .expect("the child is signalled");
        let status = ended_within(&mut child, std::time::Duration::from_secs(10));
        let written = reader.join().expect("the reader ends with the child");
        let written = String::from_utf8_lossy(&written);

        assert_eq!(
            std::os::unix::process::ExitStatusExt::signal(&status),
            Some(SIGTERM)
        );
        let said = written.matches("farewell").count();
        assert!(
            said == 0 || said == 1 && written.ends_with("farewell\n"),
            "{}",
            &written[written.len().saturating_sub(200)..]
        );
        farewells += said;
    }
    assert!(farewells > 0, "no child wrote its farewell");
}

/// What the child half of [`a_write_nobody_takes_keeps_no_signal_from_ending_the_process`] runs under, named by the variable its parent sets: `true` where a thread meets the signal, `left` where the write leaves a farewell as well, and `farewell` where the farewell is what nobody takes.
const SIGNALLED_WRITING: &str = "CURIOS_TEST_SIGNALLED_WRITING";

/// A terminating signal ends a process whose write on standard error waits for a reader that takes no more: where the thread meets it, whether or not the write leaves a farewell, where it is the farewell that waits, and, which is the control, where the signal keeps its default action. No farewell lands inside the write it was left by.
#[test]
fn a_write_nobody_takes_keeps_no_signal_from_ending_the_process() {
    if let Some(met) = env::var_os(SIGNALLED_WRITING) {
        // More than a pipe holds.
        let long = vec![b'x'; 1 << 20];
        match met.to_str() {
            Some("left") => standard_error_leaving(&long, b"farewell".to_vec()),
            Some("farewell") => {
                // Left ahead of the byte its parent waits for, and again with it.
                standard_error_leaving(b"", long.clone());
                standard_error_leaving(b"x", long);
                std::thread::sleep(std::time::Duration::from_secs(30));
            }
            met => {
                if met == Some("true") {
                    watching().expect("the thread is had").catch(&REQUESTS);
                }
                standard_error_leaving(&long, Vec::new());
            }
        }

        return;
    }

    for met in ["false", "true", "left", "farewell"] {
        let mut child = std::process::Command::new(env::current_exe().unwrap())
            .args([
                "--exact",
                "os_host::device_tests::a_write_nobody_takes_keeps_no_signal_from_ending_the_process",
                "--nocapture",
            ])
            .env(SIGNALLED_WRITING, met)
            .stdin(std::process::Stdio::null())
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::piped())
            .spawn()
            .expect("the test runs again as a child");
        let mut stderr = child
            .stderr
            .take()
            .expect("the child's standard error is piped");
        // Its first byte says that the write is under way, and no more of it is read.
        stderr.read_exact(&mut [0]).expect("the child writes");
        rustix::process::kill_process(
            rustix::process::Pid::from_child(&child),
            rustix::process::Signal::TERM,
        )
        .expect("the child is signalled");
        let status = ended_within(&mut child, std::time::Duration::from_secs(5));

        assert_eq!(
            std::os::unix::process::ExitStatusExt::signal(&status),
            Some(SIGTERM),
            "{met}"
        );
        let mut rest = Vec::new();
        stderr.read_to_end(&mut rest).expect("what the child wrote");
        assert!(rest.iter().all(|&byte| byte == b'x'), "{met}");
    }
}

/// The pseudo-terminal the child half of [`a_farewell_waits_for_no_terminal`] has for its standard error, named by the variable its parent sets.
const FAREWELL_TERMINAL: &str = "CURIOS_TEST_FAREWELL_TERMINAL";

/// Set beside it where that terminal is the child's own, and where the farewell is longer than it holds.
const FAREWELL_OWN: &str = "CURIOS_TEST_FAREWELL_OWN";
const FAREWELL_LONG: &str = "CURIOS_TEST_FAREWELL_LONG";

/// A farewell is written to a terminal, the process's own or another, and one longer than the terminal holds, which nobody reads, keeps the signal from ending the process no longer than a farewell may: the terminal says it is ready while it has room for less than is written to it.
#[test]
fn a_farewell_waits_for_no_terminal() {
    if let Some(name) = env::var_os(FAREWELL_TERMINAL) {
        let far = match env::var_os(FAREWELL_OWN).is_some() {
            true => crate::test_support::lead_session_on(name.as_encoded_bytes()),
            false => far_end(name.as_encoded_bytes()),
        };
        dup2_stderr(&far).expect("the terminal is its standard error");
        drop(far);
        let farewell = match env::var_os(FAREWELL_LONG).is_some() {
            true => vec![b'f'; 1 << 20],
            false => b"farewell".to_vec(),
        };
        // Left ahead of what its parent waits for, and again with it.
        standard_error_leaving(b"", farewell.clone());
        standard_error_leaving(b"shown", farewell);
        std::thread::sleep(std::time::Duration::from_secs(30));

        return;
    }

    for own in [false, true] {
        for long in [false, true] {
            let (near, name) = pseudo_terminal();
            let _held = far_end(&name);
            let mut command = std::process::Command::new(env::current_exe().unwrap());
            command
                .args([
                    "--exact",
                    "os_host::device_tests::a_farewell_waits_for_no_terminal",
                    "--nocapture",
                ])
                .env(FAREWELL_TERMINAL, std::ffi::OsStr::from_bytes(&name))
                .stdin(std::process::Stdio::null())
                .stdout(std::process::Stdio::piped())
                .stderr(std::process::Stdio::null());
            for (set, name) in [(own, FAREWELL_OWN), (long, FAREWELL_LONG)] {
                if set {
                    command.env(name, "1");
                }
            }
            let mut child = command.spawn().expect("the test runs again as a child");

            read_until(&near, b"shown");
            rustix::process::kill_process(
                rustix::process::Pid::from_child(&child),
                rustix::process::Signal::TERM,
            )
            .expect("the child is signalled");
            // Its files are closed as it ends, and nobody has read the terminal by then. macOS keeps a process that leads a session until its terminal is read or closed, past any signal.
            let mut stdout = child.stdout.take().expect("piped");
            std::io::copy(&mut stdout, &mut std::io::sink()).expect("its output ends");
            if !long {
                assert_eq!(read_until(&near, b"farewell"), b"farewell", "own: {own}");
            }
            drop(near);
            let status = ended_within(&mut child, std::time::Duration::from_secs(5));

            assert_eq!(
                std::os::unix::process::ExitStatusExt::signal(&status),
                Some(SIGTERM),
                "own: {own}, long: {long}"
            );
        }
    }
}

/// What the child half of [`a_farewell_written_before_a_signal_leaves_nothing_for_it`] runs under, named by the variable its parent sets.
const FAREWELL_FIRST: &str = "CURIOS_TEST_FAREWELL_FIRST";

/// A farewell written by the command itself, as a panic writes it, is written once: the signal that ends the process after it writes nothing more. Its child signals itself, so nothing waits on its parent.
#[test]
fn a_farewell_written_before_a_signal_leaves_nothing_for_it() {
    if env::var_os(FAREWELL_FIRST).is_some() {
        standard_error_leaving(b"shown\n", b"farewell\n".to_vec());
        standard_error_farewell();
        rustix::process::kill_process(rustix::process::getpid(), rustix::process::Signal::TERM)
            .expect("the child signals itself");
        std::thread::sleep(std::time::Duration::from_secs(30));

        return;
    }

    let child = std::process::Command::new(env::current_exe().unwrap())
        .args([
            "--exact",
            "os_host::device_tests::a_farewell_written_before_a_signal_leaves_nothing_for_it",
            "--nocapture",
        ])
        .env(FAREWELL_FIRST, "1")
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("the test runs again as a child");
    let ended = child.wait_with_output().expect("the child ends");

    assert_eq!(
        std::os::unix::process::ExitStatusExt::signal(&ended.status),
        Some(SIGTERM)
    );
    assert!(
        ended.stderr.ends_with(b"shown\nfarewell\n"),
        "{}",
        String::from_utf8_lossy(&ended.stderr)
    );
}

/// What the child half of [`a_terminating_signal_nothing_waits_for_ends_the_process`] runs under, named by the variable its parent sets: `true` where nothing waits for the signal.
const UNWATCHED_SIGNAL: &str = "CURIOS_TEST_UNWATCHED_SIGNAL";

/// A terminating signal that no thread waits for any more ends the process by its default action, though its handler stands; the control, one a thread still waits for, is caught, and the process goes on to its end. The child raises the signal on its own thread, and a raise returns only once the handler has, so neither half waits on a clock.
#[test]
fn a_terminating_signal_nothing_waits_for_ends_the_process() {
    if let Some(unwatched) = env::var_os(UNWATCHED_SIGNAL) {
        let (_read, write) = std::io::pipe().unwrap();
        handle(
            SIGTERM,
            write,
            &Arc::new(AtomicBool::new(unwatched == "true")),
        );
        signal_hook::low_level::raise(SIGTERM).expect("the child signals itself");

        return;
    }

    for (unwatched, ending) in [("true", Some(SIGTERM)), ("false", None)] {
        let status = std::process::Command::new(env::current_exe().unwrap())
            .args([
                "--exact",
                "os_host::device_tests::a_terminating_signal_nothing_waits_for_ends_the_process",
                "--nocapture",
            ])
            .env(UNWATCHED_SIGNAL, unwatched)
            .stdin(std::process::Stdio::null())
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .status()
            .expect("the test runs again as a child");

        assert_eq!(
            std::os::unix::process::ExitStatusExt::signal(&status),
            ending,
            "unwatched: {unwatched}"
        );
        assert_eq!(status.success(), ending.is_none(), "unwatched: {unwatched}");
    }
}

/// A terminal taken twice, through two handles, as a question asked over a drawn screen takes it, is given back by the last take first: each take's leave bytes undo its own, and its settings end as they stood before either.
#[test]
fn a_dropped_host_gives_back_the_last_take_first() {
    let (near, name) = pseudo_terminal();
    let held = far_end(&name);
    let host = OsHost::with_args(vec![]);
    for leave in ["screen", "question"] {
        let far = host
            .file_open(name.clone().into(), Mode::ReadWrite)
            .come(&host)
            .unwrap();
        assert_eq!(host.tty_take(far, leave.as_bytes().into()), Ok(()));
    }

    drop(host);

    assert_eq!(read_until(&near, b"screen"), b"questionscreen");
    assert!(cooked(held.as_fd()));
}

/// A host is over, its terminal given back, while a write its caller holds the last writes for is under way, and the caller waits for that write as it lets go of them: what is said of a run is said between the two. The file written is a pipe's end, whose write lasts for as long as nobody reads the other.
#[test]
fn a_host_is_over_before_the_last_writes_its_caller_holds() {
    let long = std::time::Duration::from_secs(10);
    let (near, name) = pseudo_terminal();
    let held = far_end(&name);
    let (mut reader, writer) = std::io::pipe().expect("a pipe");
    let mut read = vec![0; 1 << 20];

    let host = OsHost::with_args(vec![]);
    let last_writes = host.last_writes();
    let far = host
        .file_open(name.into(), Mode::ReadWrite)
        .come(&host)
        .unwrap();
    assert_eq!(host.tty_take(far, Box::from(*b"screen")), Ok(()));
    let file = mint(OsResource::File(Arc::new(DiskFile::new(
        std::fs::File::from(OwnedFd::from(writer)),
        last_writes.counted(),
    ))));
    let Answered::Later(write) = host.handle_write(file, vec![b'x'; read.len()].into()) else {
        panic!("a write of a file is answered later");
    };
    let _under_way = host.later(write.erased());

    let (over, told) = std::sync::mpsc::channel();
    let host_over = over.clone();
    std::thread::spawn(move || {
        drop(host);
        host_over.send(())
    });
    assert_eq!(told.recv_timeout(long), Ok(()), "the host waits for nobody");
    assert_eq!(read_until(&near, b"screen"), b"screen");
    assert!(cooked(held.as_fd()));

    std::thread::spawn(move || {
        drop(last_writes);
        over.send(())
    });
    assert_eq!(
        told.recv_timeout(std::time::Duration::from_millis(50)),
        Err(std::sync::mpsc::RecvTimeoutError::Timeout),
        "the write is under way"
    );
    reader.read_exact(&mut read).expect("the write goes on");
    assert_eq!(told.recv_timeout(long), Ok(()), "the write is over");
}

/// A terminal two handles take stays the program's until both have given it back, in whichever order, and is then as it stood before either.
#[test]
fn a_terminal_taken_twice_is_given_back_by_the_last_give() {
    for first_given in [0, 1] {
        let (_near, name) = pseudo_terminal();
        let held = far_end(&name);
        let host = OsHost::with_args(vec![]);
        let mut handles = ["screen", "question"].map(|leave| {
            let far = host
                .file_open(name.clone().into(), Mode::ReadWrite)
                .come(&host)
                .expect("the terminal opens");
            assert_eq!(
                host.tty_take(far.clone(), leave.as_bytes().into()),
                Ok(()),
                "taken for {leave}"
            );

            far
        });
        handles.rotate_left(first_given);
        let [first, last] = handles;

        assert_eq!(host.tty_give(first), Ok(()));
        assert!(!cooked(held.as_fd()), "given {first_given} first");
        assert_eq!(host.tty_give(last), Ok(()));
        assert!(cooked(held.as_fd()), "given {first_given} first");
    }
}

/// What was typed and nobody has read stays for the take that still holds the terminal, where the last give drops it.
#[test]
fn a_give_that_is_not_the_last_drops_nothing_typed() {
    let (near, name) = pseudo_terminal();
    let held = far_end(&name);
    let host = OsHost::with_args(vec![]);
    let [_screen, question] = ["screen", "question"].map(|leave| {
        let far = host
            .file_open(name.clone().into(), Mode::ReadWrite)
            .come(&host)
            .expect("the terminal opens");
        assert_eq!(host.tty_take(far.clone(), leave.as_bytes().into()), Ok(()));

        far
    });

    rustix::io::write(&near, b"k").expect("a key is typed");
    let wait = Timespec::try_from(std::time::Duration::from_secs(10)).expect("a wait a poll takes");
    let arrived = poll(&mut [PollFd::new(&held, PollFlags::IN)], Some(&wait));
    assert_eq!(arrived, Ok(1), "the key arrives");

    assert_eq!(host.tty_give(question), Ok(()));
    let unread = poll(
        &mut [PollFd::new(&held, PollFlags::IN)],
        Some(&Timespec::default()),
    );
    assert_eq!(unread, Ok(1), "the key is still there to read");
}

/// What another program leaves a terminal as, while it is lent to it, is not what the terminal is given back as in the end.
#[test]
fn a_terminal_is_given_back_as_the_run_first_found_it() {
    let (_near, name) = pseudo_terminal();
    let held = far_end(&name);
    let host = OsHost::with_args(vec![]);
    let far = host
        .file_open(name.into(), Mode::ReadWrite)
        .come(&host)
        .unwrap();

    assert_eq!(host.tty_take(far.clone(), Box::default()), Ok(()));
    assert_eq!(host.tty_give(far.clone()), Ok(()));
    assert!(cooked(held.as_fd()));

    let mut left = tcgetattr(&held).unwrap();
    left.make_raw();
    tcsetattr(&held, OptionalActions::Now, &left).unwrap();

    assert_eq!(host.tty_take(far.clone(), Box::default()), Ok(()));
    assert_eq!(host.tty_give(far), Ok(()));
    assert!(cooked(held.as_fd()));
}

/// The descriptor a take keeps on its terminal is the host's own: a child started while the terminal is held inherits none of it.
#[test]
fn a_take_keeps_its_terminal_to_itself() {
    let (_near, name) = pseudo_terminal();
    let host = OsHost::with_args(vec![]);
    let far = host
        .file_open(name.into(), Mode::ReadWrite)
        .come(&host)
        .unwrap();
    assert_eq!(host.tty_take(far, Box::default()), Ok(()));

    let terminals = terminals(&host.terminals);
    let [record] = &terminals
        .values()
        .flat_map(|terminal| &terminal.taken)
        .collect::<Vec<_>>()[..]
    else {
        panic!("one terminal is taken");
    };
    let flags = rustix::io::fcntl_getfd(&record.fd).expect("its flags");
    assert!(flags.contains(rustix::io::FdFlags::CLOEXEC));
}

/// A host dropped with a terminal still taken gives it back, as a trap or an `exit` drops it: the leave bytes reach the terminal and its settings are the ones it had.
#[test]
fn a_dropped_host_gives_back_every_terminal_still_taken() {
    let (near, name) = pseudo_terminal();
    let held = far_end(&name);
    let host = OsHost::with_args(vec![]);
    let far = host
        .file_open(name.into(), Mode::ReadWrite)
        .come(&host)
        .unwrap();

    assert_eq!(host.tty_take(far, Box::from(*b"\x1b[?25h")), Ok(()));
    drop(host);

    assert_eq!(read_until(&near, b"\x1b[?25h"), b"\x1b[?25h");
    assert!(cooked(held.as_fd()));
}

/// The pseudo-terminal the child half of [`a_terminal_a_session_leader_opens_is_not_its_controlling_terminal`] opens, named by the variable its parent sets.
const LEADING_TERMINAL: &str = "CURIOS_TEST_LEADING_TERMINAL";

/// A terminal a program opens never becomes its controlling terminal, though the program leads its session and has none, so that terminal's hangup never ends the program. Only a process leading its session takes one by opening it, so the child is this test's own binary run again, starting a session of its own first.
#[test]
fn a_terminal_a_session_leader_opens_is_not_its_controlling_terminal() {
    if let Some(name) = env::var_os(LEADING_TERMINAL) {
        rustix::process::setsid().expect("a session of its own");
        let host = OsHost::with_args(vec![]);
        assert_eq!(
            host.file_open(CONTROLLING_TERMINAL.into(), Mode::ReadWrite)
                .come(&host),
            Err(Failure::NoTerminal)
        );
        let far = host
            .file_open(name.into_vec().into(), Mode::ReadWrite)
            .come(&host)
            .unwrap();
        let session = host
            .with_fd(&far, |fd| rustix::termios::tcgetsid(fd))
            .expect("a filed descriptor");
        assert_eq!(session, Err(rustix::io::Errno::NOTTY));

        return;
    }

    let (_near, name) = pseudo_terminal();
    let mut child = std::process::Command::new(env::current_exe().unwrap())
        .args([
            "--exact",
            "os_host::device_tests::a_terminal_a_session_leader_opens_is_not_its_controlling_terminal",
        ])
        .env(LEADING_TERMINAL, std::ffi::OsStr::from_bytes(&name))
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null())
        .spawn()
        .expect("the test runs again as a child");

    assert!(ended_within(&mut child, std::time::Duration::from_secs(10)).success());
}

/// A directory is opened from the one it was found in, by the handle a listing answers: its names sorted, the directories among them told apart, and a symbolic link no directory, whether it was listed as one or put where a directory was listed. A name that can be no entry's finds nothing, where a system would open the directory above and one it reaches through the link. A handle closed, and one of no directory, open nothing.
#[test]
fn a_directory_is_listed_from_the_one_it_was_found_in() {
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-open", "listed-tree");
    std::fs::create_dir_all(dir.join("tree/sub")).expect("a fresh tree");
    std::fs::create_dir_all(dir.join("outside/deep")).expect("a directory beside the tree");
    std::fs::write(dir.join("outside/secret"), b"x").expect("a file outside the tree");
    std::fs::write(dir.join("tree/f"), b"x").expect("a file in the tree");
    std::fs::write(dir.join("tree/sub/g"), b"x").expect("a file beneath a directory of the tree");
    unix::fs::symlink("../outside", dir.join("tree/link")).expect("a link out of the tree");
    let named =
        |names: &[&[u8]]| -> Vec<Box<[u8]>> { names.iter().map(|&name| Box::from(name)).collect() };

    let tree = host
        .dir_list(None, dir.join("tree").as_os_str().as_bytes().into())
        .come(&host)
        .unwrap();
    assert_eq!(tree.names, named(&[b"f", b"link", b"sub"]));
    assert_eq!(tree.directories, [2]);
    let held = tree
        .handle
        .clone()
        .expect("a directory with another in it is answered open");
    let within = |name: &[u8]| host.dir_list(Some(held.clone()), name.into()).come(&host);

    let sub = within(b"sub").unwrap();
    assert_eq!(sub.names, named(&[b"g"]));
    assert!(sub.directories.is_empty());
    assert_eq!(sub.handle, None);
    assert_eq!(within(b"f"), Err(Failure::NotDirectory));
    assert_eq!(within(b"link"), Err(Failure::NotDirectory));
    for name in ["", ".", "..", "sub/", "link/deep", "../outside"] {
        assert_eq!(within(name.as_bytes()), Err(Failure::NotFound), "{name:?}");
    }
    assert_eq!(
        host.dir_list(Some(Handle::Stdin), Box::from(*b"sub"))
            .come(&host),
        Err(Failure::NotFound)
    );

    std::fs::rename(dir.join("tree/sub"), dir.join("moved")).expect("the directory moves away");
    unix::fs::symlink("../outside", dir.join("tree/sub")).expect("a link where it was");
    assert_eq!(within(b"sub"), Err(Failure::NotDirectory));
    std::fs::remove_file(dir.join("tree/sub")).expect("nothing where it was");
    assert_eq!(within(b"sub"), Err(Failure::NotFound));

    host.handle_close(held.clone());
    assert_eq!(within(b"sub"), Err(Failure::Closed));
}

/// A removal of a tree says which entry stopped it, in the bytes its directories hold, and has removed what came before it; a listing of that entry is refused alike; a tree that is not there stops it at no entry, and is not listed either. The superuser is refused by no permission, so nothing is asked where it runs this.
#[test]
fn a_removal_that_is_stopped_says_at_which_entry() {
    #[cfg(target_os = "linux")]
    const LOCKED: &[u8] = b"\xfflocked";
    #[cfg(not(target_os = "linux"))]
    const LOCKED: &[u8] = "verrouillé".as_bytes();

    if rustix::process::geteuid().is_root() {
        return;
    }
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-open", "stopped-tree");
    let locked = dir.join("tree").join(std::ffi::OsStr::from_bytes(LOCKED));
    std::fs::create_dir_all(&locked).expect("a fresh tree");
    std::fs::write(dir.join("tree/first"), b"x").expect("a file in the tree");
    std::fs::write(locked.join("kept"), b"x").expect("a file beneath a directory of the tree");
    let tree = || Box::from(dir.join("tree").as_os_str().as_bytes());
    let allow = |mode| {
        std::fs::set_permissions(&locked, unix::fs::PermissionsExt::from_mode(mode))
            .expect("its owner says who may")
    };
    let refused = |entry: &[u8]| TreeFailure {
        failure: Failure::PermissionDenied,
        entry: Some(entry.into()),
    };

    allow(0o000);
    let listing = host.dir_list(None, tree()).come(&host).unwrap();
    assert_eq!(
        host.dir_list(listing.handle, Box::from(LOCKED)).come(&host),
        Err(Failure::PermissionDenied)
    );
    allow(0o555);
    assert_eq!(
        host.dir_remove(tree(), true).come(&host),
        Err(refused(&[LOCKED, b"/kept"].concat()))
    );
    assert!(!dir.join("tree/first").exists());
    allow(0o755);
    assert_eq!(host.dir_remove(tree(), true).come(&host), Ok(()));
    assert!(!dir.join("tree").exists());

    let gone = Failure::NotFound;
    assert_eq!(host.dir_list(None, tree()).come(&host).map(drop), Err(gone));
    assert_eq!(host.dir_remove(tree(), true).come(&host), Err(gone.into()));
}

/// A directory its owner may read and not search is listed, and an empty one nobody may read is removed, as itself and with its tree: a listing asks leave to read alone, and a removal of what holds nothing asks none of it.
#[test]
fn an_empty_directory_is_listed_and_removed_with_no_leave_to_search_it() {
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-open", "read-alone");
    let empty = dir.join("tree/empty");
    std::fs::create_dir_all(&empty).expect("a directory of the tree");
    let allow = |mode| {
        std::fs::set_permissions(&empty, unix::fs::PermissionsExt::from_mode(mode))
            .expect("its owner says who may")
    };
    let named = |name: &str| Box::from(dir.join(name).as_os_str().as_bytes());

    allow(0o400);
    assert_eq!(
        host.dir_list(None, named("tree/empty"))
            .come(&host)
            .map(|listing| listing.names),
        Ok(vec![])
    );
    allow(0o000);
    assert_eq!(host.dir_remove(named("tree"), true).come(&host), Ok(()));
    assert!(!dir.join("tree").exists());

    std::fs::create_dir_all(&empty).expect("the same again");
    allow(0o000);
    assert_eq!(
        host.dir_remove(named("tree/empty"), true).come(&host),
        Ok(())
    );
    assert!(!empty.exists());
}

/// A directory that stands where nobody may write cannot be removed, and is refused with all it holds still there, as the root of a removal and beneath one. The superuser is refused by no permission, so nothing is asked where it runs this.
#[test]
fn a_directory_that_cannot_go_keeps_what_it_holds() {
    if rustix::process::geteuid().is_root() {
        return;
    }
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-open", "kept-tree");
    let shut = dir.join("tree/shut");
    std::fs::create_dir_all(shut.join("full")).expect("a directory of the tree");
    std::fs::write(shut.join("full/kept"), b"x").expect("a file in it");
    let allow = |mode| {
        std::fs::set_permissions(&shut, unix::fs::PermissionsExt::from_mode(mode))
            .expect("its owner says who may")
    };
    let named = |name: &str| Box::from(dir.join(name).as_os_str().as_bytes());

    allow(0o555);
    let alone = host.dir_remove(named("tree/shut/full"), true).come(&host);
    let beneath = host.dir_remove(named("tree"), true).come(&host);
    let kept = shut.join("full/kept").exists();
    allow(0o755);

    assert_eq!(alone, Err(Failure::PermissionDenied.into()));
    assert_eq!(
        beneath,
        Err(TreeFailure {
            failure: Failure::PermissionDenied,
            entry: Some(Box::from(*b"shut/full")),
        })
    );
    assert!(kept);
    assert_eq!(host.dir_remove(named("tree"), true).come(&host), Ok(()));
}

/// A removal refused for any reason but a full directory's is told that reason, and nothing is walked: a path through two links that lead to each other names no tree, and is not said to be no directory.
#[test]
fn a_removal_refused_for_another_reason_says_which() {
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-open", "looped");
    std::fs::create_dir_all(dir.join("beside")).expect("a directory for the links");
    for (link, to) in [("one", "other"), ("other", "one")] {
        unix::fs::symlink(to, dir.join(link)).expect("a link of the loop");
    }

    assert_eq!(
        host.dir_remove(Box::from(dir.join("one/tree").as_os_str().as_bytes()), true)
            .come(&host),
        Err(Failure::LinksInACircle.into())
    );
}

/// A path that ends in `.` or `..` is refused whether the directory is to go whole or not, and what it leads to stands.
#[test]
fn a_directory_named_by_dots_is_not_removed() {
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-open", "dotted");
    std::fs::create_dir_all(dir.join("tree/empty")).expect("a directory of its own");
    std::fs::write(dir.join("tree/kept"), b"x").expect("a file beside it");

    for name in ["tree/.", "tree/./", "tree/empty/.", "tree/empty/.."] {
        for whole in [false, true] {
            assert_eq!(
                host.dir_remove(Box::from(dir.join(name).as_os_str().as_bytes()), whole)
                    .come(&host),
                Err(Failure::UnnamedDirectory.into()),
                "{name}"
            );
        }
    }
    assert!(dir.join("tree/empty").exists() && dir.join("tree/kept").exists());
}

/// An entry another process removes while a tree is removed is passed over, since it is gone, which is what was asked, and what comes after it is removed.
#[test]
fn an_entry_gone_meanwhile_stops_no_removal() {
    let dir = Temporary::new("runtime-open", "gone-meanwhile");
    std::fs::create_dir_all(dir.join("b")).expect("a directory of the tree");
    for file in ["a", "c"] {
        std::fs::write(dir.join(file), b"x").expect("a file in the tree");
    }
    let root = entered(rustix::fs::CWD, dir.as_os_str().as_bytes())
        .expect("the tree opens")
        .expect("it is a directory");
    std::fs::remove_dir(dir.join("b")).expect("removed by another once its name was read");

    assert_eq!(remove_beneath(root, &Told::default()), Ok(Some(())));
    let left = dir.read_dir().expect("the root is left to its caller");
    assert_eq!(left.count(), 0);
}

/// A symbolic link handed to a removal is removed as itself, whatever it leads to, and so is a file. Either written with a slash at its end is said to be no directory, and nothing goes: neither the link nor what the directory it leads to holds. A directory written so is removed as one written without. A removal of an empty directory alone refuses a link however it is written, one to an empty directory among them, which a system that follows the slash would remove in the link's place.
#[test]
fn a_removal_handed_a_link_removes_the_link_and_follows_it_by_no_spelling() {
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-open", "removed-link");
    std::fs::create_dir_all(dir.join("outside")).expect("a directory beside the link");
    std::fs::write(dir.join("outside/kept"), b"x").expect("a file in it");
    unix::fs::symlink("outside", dir.join("link")).expect("a link to it");
    std::fs::create_dir(dir.join("empty")).expect("an empty directory beside them");
    unix::fs::symlink("empty", dir.join("bare")).expect("a link to it");
    let removal = |name: &str, whole: bool| {
        let path = [dir.as_os_str().as_bytes(), b"/", name.as_bytes()].concat();
        host.dir_remove(path.into(), whole).come(&host)
    };
    let remove = |name: &str| removal(name, true);
    let refused = || Err(Failure::NotDirectory.into());

    for name in ["bare", "bare/", "bare//"] {
        assert_eq!(removal(name, false), refused(), "{name}");
    }
    assert!(dir.join("bare").is_symlink() && dir.join("empty").is_dir());
    assert_eq!(removal("empty/", false), Ok(()));
    assert!(!dir.join("empty").exists());

    assert_eq!(remove("link/"), refused());
    assert_eq!(remove("link//"), refused());
    assert_eq!(remove("outside/kept/"), refused());
    assert!(dir.join("link").is_symlink() && dir.join("outside/kept").exists());

    assert_eq!(remove("link"), Ok(()));
    assert!(!dir.join("link").is_symlink() && dir.join("outside/kept").exists());
    std::fs::write(dir.join("file"), b"x").expect("a file beside them");
    assert_eq!(remove("file"), Ok(()));
    assert!(!dir.join("file").exists());
    assert_eq!(remove("outside/"), Ok(()));
    assert!(!dir.join("outside").exists());
}

/// A path is the bytes the host holds, never decoded on the way: the name `dir_list` hands back opens as the file it names, exactly as `file_stat` finds it. The file is made with the standard library on the raw bytes, so the row under test is the only one asked to read them back. The name is the hardest one the filesystem takes — bytes that are not UTF-8 at all where they are allowed, and a non-ASCII name where they are not, since APFS refuses an undecodable one with `EILSEQ`.
#[test]
fn open_takes_a_listed_name_back_as_the_bytes_it_was_given() {
    #[cfg(target_os = "linux")]
    const NAME: &[u8] = b"\xffname.txt";
    #[cfg(not(target_os = "linux"))]
    const NAME: &[u8] = "café.txt".as_bytes();

    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-open", "listed-name");
    std::fs::create_dir(&dir).expect("a fresh temporary directory");
    let name = NAME;
    std::fs::write(dir.join(std::ffi::OsStr::from_bytes(name)), b"x")
        .expect("a file under the raw name");

    let names = host
        .dir_list(None, dir.as_os_str().as_bytes().into())
        .come(&host)
        .unwrap()
        .names;
    assert_eq!(names, vec![Box::<[u8]>::from(name)]);

    let path = dir.join(std::ffi::OsStr::from_bytes(&names[0]));
    let handle = host
        .file_open(path.into_os_string().into_vec().into(), Mode::Read)
        .come(&host)
        .unwrap();
    assert_eq!(
        host.handle_read(handle.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"x")))
    );

    host.handle_close(handle);
}

/// A serial port opened on the far end of a pseudo-terminal: a frame outside the row's ranges opens nothing, the open takes the raw frame, a byte the near end writes arrives through `handle_read` once a watch of it is ready, the input discard is served, and a closed port misses loudly. A pty forces its own character size and keeps no modem lines, so what is under test is the open's shape rather than a wire: Linux refuses the lines through the errno lane.
#[test]
fn a_serial_port_opens_raw_on_a_pseudo_terminal() {
    const EINVAL: u32 = 22;

    let (near, name) = pseudo_terminal();

    let host = OsHost::with_args(vec![]);
    let open = |data_bits| {
        host.serial_open(
            name.clone().into(),
            115_200,
            data_bits,
            SerialParity::None,
            1,
            SerialFlow::None,
        )
        .come(&host)
    };

    assert!(matches!(open(5), Err(Failure::Other(EINVAL))));

    let port = open(8).unwrap();

    let termios = host
        .with_fd(&port, |fd| tcgetattr(fd))
        .expect("a filed descriptor")
        .expect("its settings");
    assert!(
        termios
            .control_modes
            .contains(ControlModes::CS8 | ControlModes::CLOCAL | ControlModes::CREAD)
    );
    assert!(
        !termios
            .local_modes
            .intersects(LocalModes::ICANON | LocalModes::ECHO)
    );

    assert_eq!(
        host.handle_read(port.clone(), 8).come(&host),
        Err(Failure::WouldBlock)
    );
    rustix::io::write(&near, b"ok").expect("the near end writes");
    assert!(awaited(&host, &port, true, false));
    assert_eq!(
        host.handle_read(port.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"ok")))
    );

    assert_eq!(
        host.serial_control(port.clone(), SerialOp::DiscardInput, false),
        Ok(())
    );
    #[cfg(target_os = "linux")]
    assert_eq!(
        host.serial_control(port.clone(), SerialOp::Dtr, true),
        Err(Failure::Other(25))
    );

    host.handle_close(port.clone());
    assert_eq!(
        host.serial_control(port, SerialOp::DiscardInput, false),
        Err(Failure::Closed)
    );
}

/// The listing names devices an open could be handed: in byte order, each a path that is there. What a machine has is its own, so the list itself is not pinned.
#[test]
fn the_serial_devices_listed_are_sorted_paths_that_exist() {
    let host = OsHost::with_args(vec![]);
    let devices = host.serial_list().unwrap();

    assert!(devices.is_sorted());

    for device in devices {
        let path = std::path::Path::new(std::ffi::OsStr::from_bytes(&device));

        assert!(path.exists(), "{} is listed and absent", path.display());
    }
}

/// A speed no setting holds opens nothing, as a frame outside the row's ranges opens nothing: zero is how a terminal hangs the line up, and a setting is 32 bits wide.
#[test]
fn a_serial_open_refuses_a_speed_no_setting_holds() {
    let (_near, name) = pseudo_terminal();
    let host = OsHost::with_args(vec![]);

    for baud in [0, u64::from(u32::MAX) + 1] {
        assert_eq!(
            host.serial_open(
                name.clone().into(),
                baud,
                8,
                SerialParity::None,
                1,
                SerialFlow::None
            )
            .come(&host),
            Err(Failure::Other(ErrnoCodes::EINVAL))
        );
    }
}

/// What is at the path and is no terminal opens no port and is told as a terminal's rows tell it, whichever errno the platform says it by: the null device, and a plain file.
#[test]
fn a_serial_open_of_what_is_no_terminal_says_so() {
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("os-host", "no-port");
    std::fs::create_dir(&dir).expect("a fresh temporary directory");
    let plain = dir.join("f");
    std::fs::write(&plain, "").expect("a plain file");

    for path in [b"/dev/null".to_vec(), plain.into_os_string().into_vec()] {
        assert_eq!(
            host.serial_open(
                path.into(),
                9600,
                8,
                SerialParity::None,
                1,
                SerialFlow::None
            )
            .come(&host),
            Err(Failure::NoTerminal)
        );
    }
}

/// What the port's last user left in its input modes is gone after an open: software flow control and parity checking set beforehand are cleared, so what the device sends arrives as it was sent whichever program held the port before. The far end is held open across the open, since a pseudo-terminal keeps its settings only while it is.
#[test]
fn a_serial_open_clears_the_input_modes_it_finds() {
    let (_near, name) = pseudo_terminal();
    let far = rustix::fs::open(
        name.as_slice(),
        rustix::fs::OFlags::RDWR | rustix::fs::OFlags::NOCTTY,
        rustix::fs::Mode::empty(),
    )
    .expect("the far end");

    let mut left = tcgetattr(&far).expect("its settings");
    left.input_modes |= InputModes::IXOFF | InputModes::INPCK;
    tcsetattr(&far, OptionalActions::Now, &left).expect("its settings set");

    let host = OsHost::with_args(vec![]);
    let port = host
        .serial_open(
            name.into(),
            115_200,
            8,
            SerialParity::None,
            1,
            SerialFlow::None,
        )
        .come(&host)
        .unwrap();

    let termios = host
        .with_fd(&port, |fd| tcgetattr(fd))
        .expect("a filed descriptor")
        .expect("its settings");
    assert!(
        !termios
            .input_modes
            .intersects(InputModes::IXOFF | InputModes::INPCK)
    );
}

/// Only a serial port has lines to drive: a file and a standard stream are `NotFound` by the kind the host filed, whatever an `ioctl` on their descriptors would answer.
#[test]
fn a_control_on_a_handle_that_is_not_a_port_is_not_found() {
    let host = OsHost::with_args(vec![]);
    let file = host
        .file_open(Box::from(*b"/dev/null"), Mode::Read)
        .come(&host)
        .unwrap();

    for handle in [file, Handle::Stdin] {
        for op in [SerialOp::Dtr, SerialOp::Rts, SerialOp::DiscardInput] {
            assert_eq!(
                host.serial_control(handle.clone(), op, true),
                Err(Failure::NotFound)
            );
        }
    }
}

/// A terminal taken is kept by its host until it is given back, whatever the program lets go of, so what names it there is never another resource's.
#[test]
fn a_taken_terminal_is_kept_until_it_is_given_back() {
    let (_near, name) = pseudo_terminal();
    let host = OsHost::with_args(vec![]);
    let far = host
        .file_open(name.into(), Mode::ReadWrite)
        .come(&host)
        .unwrap();
    let Handle::Held(resource) = &far else {
        panic!("an open answers a resource");
    };
    let held = Arc::downgrade(resource);

    assert_eq!(host.tty_take(far.clone(), Box::default()), Ok(()));
    drop(far);
    assert!(held.upgrade().is_some());

    drop(host);
    assert!(held.upgrade().is_none());
}
