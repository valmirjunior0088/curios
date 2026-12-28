//! What a Linux pseudo-terminal alone answers for: a frame the device did not take refused at the open, a drain answered once the output has left, and a terminal taken by a job its shell started in the background. A macOS pseudo-terminal keeps no frame, and its `tcdrain` can wait for good.

use {
    super::{test_support::*, *},
    crate::test_support::lead_session_on,
    rustix::{
        process::{Pid, Signal, WaitOptions, kill_process_group, waitpid},
        termios::{ControlModes, tcsetpgrp},
    },
    std::{os::unix::process::CommandExt, process, time::Duration},
};

/// The terminal the shell of [`a_job_brought_forward_gives_back_what_its_shell_set`] leads its session on, named by the variable its parent sets.
const SHELL_TERMINAL: &str = "CURIOS_TEST_SHELL_TERMINAL";

/// What the job of [`a_job_brought_forward_gives_back_what_its_shell_set`] runs under, named by the variable its shell sets.
const BACKGROUND_JOB: &str = "CURIOS_TEST_BACKGROUND_JOB";

/// A program started in the background and brought forward, `program &` and then `fg`, gives its terminal back as its shell set it for the program, and not as the shell edits its own line, which is how the terminal stood when the program asked for it. The test's own binary runs again as the shell and once more as the job, since a process leads a session for good.
#[test]
fn a_job_brought_forward_gives_back_what_its_shell_set() {
    let again = |variable: &str, value: &std::ffi::OsStr| {
        let mut command = process::Command::new(env::current_exe().unwrap());
        command
            .args([
                "--exact",
                "os_host::linux_device_tests::a_job_brought_forward_gives_back_what_its_shell_set",
                "--nocapture",
            ])
            .env(variable, value)
            .stdin(process::Stdio::null())
            .stdout(process::Stdio::null())
            .stderr(process::Stdio::null());

        command
    };

    if env::var_os(BACKGROUND_JOB).is_some() {
        let host = OsHost::with_args(vec![]);
        let terminal = host
            .file_open(CONTROLLING_TERMINAL.into(), Mode::ReadWrite)
            .come(&host)
            .unwrap();
        host.tty_take(terminal.clone(), Box::default()).unwrap();
        host.tty_give(terminal).unwrap();

        return;
    }

    if let Some(name) = env::var_os(SHELL_TERMINAL) {
        let far = lead_session_on(name.as_bytes());
        let set = tcgetattr(&far).expect("its settings");
        let mut editing = set.clone();
        editing.local_modes -= LocalModes::ICANON | LocalModes::ECHO;
        tcsetattr(&far, OptionalActions::Now, &editing).expect("the shell edits its line");

        let mut job = again(BACKGROUND_JOB, &name)
            .process_group(0)
            .spawn()
            .expect("the job starts");
        let pid = Pid::from_child(&job);
        let (_, stopped) = waitpid(Some(pid), WaitOptions::UNTRACED)
            .expect("the job is waited on")
            .expect("a wait that may block answers");
        assert_eq!(stopped.stopping_signal(), Some(Signal::TTOU.as_raw()));

        tcsetattr(&far, OptionalActions::Now, &set).expect("the shell sets the terminal");
        tcsetpgrp(&far, pid).expect("the job is brought forward");
        kill_process_group(pid, Signal::CONT).expect("the job goes on");
        assert!(job.wait().expect("the job ends").success());
        assert_eq!(
            tcgetattr(&far).expect("its settings").local_modes,
            set.local_modes
        );

        return;
    }

    let (_near, name) = pseudo_terminal();
    let mut shell = again(SHELL_TERMINAL, std::ffi::OsStr::from_bytes(&name))
        .spawn()
        .expect("the test runs again as a shell");

    assert!(ended_within(&mut shell, Duration::from_secs(20)).success());
}

/// The open reads back what the device took. A Linux pseudo-terminal keeps two stop bits, hardware flow control and its speed, and forces eight data bits with no parity, so the first frame opens with its modes set and the second is refused as one the device did not take.
#[test]
fn a_serial_open_is_refused_a_frame_the_device_did_not_take() {
    let (_near, name) = pseudo_terminal();
    let host = OsHost::with_args(vec![]);

    let port = host
        .serial_open(
            name.clone().into(),
            9600,
            8,
            SerialParity::None,
            2,
            SerialFlow::Hardware,
        )
        .come(&host)
        .unwrap();

    let termios = host
        .with_fd(&port, |fd| tcgetattr(fd))
        .expect("a filed descriptor")
        .expect("its settings");
    assert!(
        termios
            .control_modes
            .contains(ControlModes::CSTOPB | ControlModes::CRTSCTS)
    );
    assert_eq!(termios.output_speed(), 9600);
    host.handle_close(port);

    assert_eq!(
        host.serial_open(
            name.into(),
            9600,
            7,
            SerialParity::Even,
            1,
            SerialFlow::None
        )
        .come(&host),
        Err(Failure::FrameNotTaken)
    );
}

/// A parity bit the port's last user held at one level is a counted one again after an open: `CMSPAR` left set would send every character of an even frame with a zero for its parity. The far end is held open across the open, since a pseudo-terminal keeps its settings only while it is.
#[test]
fn a_serial_open_clears_the_held_parity_it_finds() {
    let (_near, name) = pseudo_terminal();
    let far = rustix::fs::open(
        name.as_slice(),
        rustix::fs::OFlags::RDWR | rustix::fs::OFlags::NOCTTY,
        rustix::fs::Mode::empty(),
    )
    .expect("the far end");
    let held = || {
        tcgetattr(&far)
            .expect("its settings")
            .control_modes
            .contains(ControlModes::CMSPAR)
    };

    let mut left = tcgetattr(&far).expect("its settings");
    left.control_modes |= ControlModes::CMSPAR;
    tcsetattr(&far, OptionalActions::Now, &left).expect("the settings left behind");
    assert!(held());

    let host = OsHost::with_args(vec![]);
    host.serial_open(
        name.into(),
        9600,
        8,
        SerialParity::None,
        1,
        SerialFlow::None,
    )
    .come(&host)
    .unwrap();
    assert!(!held());
}

/// A drain answers once the port has sent what it accepted — at once on a pseudo-terminal, whose far end has no wire to wait on — with the output arrived rather than discarded. Only a port has output to wait for. Linux alone, since `tcdrain` on a macOS pseudo-terminal can wait for good.
#[test]
fn a_serial_drain_answers_once_the_output_has_left() {
    let (near, name) = pseudo_terminal();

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

    assert_eq!(
        host.handle_write(port.clone(), Box::from(*b"ok"))
            .come(&host),
        Ok(())
    );
    assert_eq!(come(&host, host.serial_drain(port.clone())), Ok(()));

    let mut arrived = [0; 8];
    assert_eq!(rustix::io::read(&near, &mut arrived), Ok(2));
    assert_eq!(&arrived[..2], b"ok");

    host.handle_close(port.clone());
    assert_eq!(come(&host, host.serial_drain(port)), Err(Failure::Closed));
    assert_eq!(
        come(&host, host.serial_drain(Handle::Stdin)),
        Err(Failure::NotFound)
    );
}

/// A drain answers the failure of a port that can no longer send: with the pseudo-terminal's near end gone, the kernel answers `tcdrain` `EIO`, and a program whose drain is its last call before the close is told so, where an `Ok` would tell it that output nothing took was sent.
#[test]
fn a_serial_drain_answers_the_failure_of_a_port_that_can_no_longer_send() {
    const EIO: u32 = 5;
    let (near, name) = pseudo_terminal();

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

    assert_eq!(
        host.handle_write(port.clone(), Box::from(*b"ok"))
            .come(&host),
        Ok(())
    );
    drop(near);

    assert_eq!(
        come(&host, host.serial_drain(port)),
        Err(Failure::Other(EIO))
    );
}
