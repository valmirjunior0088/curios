//! What a serial open takes before any device is touched, the control modes a frame is written in and the speeds a setting holds, and the failure an error of the system is answered as.

use {super::*, rustix::termios::ControlModes};

#[test]
fn a_serial_frame_is_the_control_modes_that_set_it() {
    assert_eq!(
        serial_frame(8, SerialParity::None, 1, SerialFlow::None),
        Some(ControlModes::CS8)
    );
    assert_eq!(
        serial_frame(8, SerialParity::Odd, 1, SerialFlow::None),
        Some(ControlModes::CS8 | ControlModes::PARENB | ControlModes::PARODD)
    );
    assert_eq!(
        serial_frame(7, SerialParity::Even, 2, SerialFlow::Hardware),
        Some(
            ControlModes::CS7 | ControlModes::PARENB | ControlModes::CSTOPB | ControlModes::CRTSCTS
        )
    );
}

#[test]
fn a_serial_frame_outside_the_row_s_ranges_is_refused() {
    for data_bits in [0, 5, 6, 9] {
        assert_eq!(
            serial_frame(data_bits, SerialParity::None, 1, SerialFlow::None),
            None
        );
    }

    for stop_bits in [0, 3] {
        assert_eq!(
            serial_frame(8, SerialParity::None, stop_bits, SerialFlow::None),
            None
        );
    }
}

// Zero is a terminal's word for hanging the line up, and a speed setting is 32 bits wide.
#[test]
fn a_serial_speed_is_neither_zero_nor_past_a_speed_setting() {
    assert_eq!(serial_speed(0), None);
    assert_eq!(serial_speed(1), Some(1));
    assert_eq!(serial_speed(115_200), Some(115_200));
    assert_eq!(serial_speed(u64::from(u32::MAX)), Some(u32::MAX));
    assert_eq!(serial_speed(u64::from(u32::MAX) + 1), None);
}

/// A speed a device makes by dividing its clock is the one asked, a little beside it as it is, and one it took in its place is not: what a CP2104 makes of 115,200, of 921,600 and of a rate of nobody's table, and what a device answers that has no 250,000 or falls back to 9,600.
#[test]
fn a_speed_a_device_makes_is_the_one_asked_and_another_is_not() {
    for (asked, made) in [
        (9600, 9600),
        (115_200, 115_384),
        (921_600, 923_076),
        (74_880, 74_766),
    ] {
        assert!(serial_speed_made(asked, made), "{asked} made as {made}");
    }
    for (asked, made) in [(250_000, 230_400), (250_000, 9600), (110, 115), (1, 2)] {
        assert!(!serial_speed_made(asked, made), "{asked} made as {made}");
    }
}

/// What a program's user meets is named whichever number this system gives it. A quota is no full disk, and the number of a missing terminal is one other opens answer, so each stays a number here, as `EINVAL` does, which a system says of much.
#[test]
fn an_errno_a_user_meets_is_named() {
    use rustix::io::Errno;

    let numbered = |errno: Errno| Failure::Other(errno.raw_os_error() as u32);

    for (errno, failure) in [
        (Errno::NOSPC, Failure::DiskFull),
        (Errno::MFILE, Failure::TooManyFiles),
        (Errno::NFILE, Failure::TooManyFiles),
        (Errno::ADDRINUSE, Failure::AddressInUse),
        (Errno::TIMEDOUT, Failure::TimedOut),
        (Errno::NETDOWN, Failure::Unreachable),
        (Errno::NETUNREACH, Failure::Unreachable),
        (Errno::HOSTUNREACH, Failure::Unreachable),
        (Errno::AFNOSUPPORT, Failure::Unreachable),
        (Errno::ROFS, Failure::ReadOnlyDisk),
        (Errno::BUSY, Failure::InUse),
        (Errno::TXTBSY, Failure::InUse),
        (Errno::XDEV, Failure::OnAnotherDisk),
        (Errno::NAMETOOLONG, Failure::NameTooLong),
        (Errno::LOOP, Failure::LinksInACircle),
        (Errno::ADDRNOTAVAIL, Failure::NoAddressFree),
        (Errno::DQUOT, numbered(Errno::DQUOT)),
        (Errno::NXIO, numbered(Errno::NXIO)),
        (Errno::INVAL, numbered(Errno::INVAL)),
        (Errno::NOTTY, numbered(Errno::NOTTY)),
        (Errno::AGAIN, numbered(Errno::AGAIN)),
    ] {
        assert_eq!(failure_from_error(std::io::Error::from(errno)), failure);
    }
}

/// `EAGAIN` is a wait where a stream answers it, a system that starts no more where a start does, and a number everywhere else; `ENOMEM` is the second where a start answers it; every other error is told alike by the three.
#[test]
fn an_errno_that_says_two_things_is_told_by_what_was_asked() {
    let told = |errno: rustix::io::Errno| {
        [stream_failure, start_failure, failure_from_error]
            .map(|told| told(std::io::Error::from(errno)))
    };
    let numbered = |errno: rustix::io::Errno| Failure::Other(errno.raw_os_error() as u32);

    assert_eq!(
        told(rustix::io::Errno::AGAIN),
        [
            Failure::WouldBlock,
            Failure::NoMoreProcesses,
            numbered(rustix::io::Errno::AGAIN),
        ]
    );
    assert_eq!(
        told(rustix::io::Errno::NOMEM),
        [
            numbered(rustix::io::Errno::NOMEM),
            Failure::NoMoreProcesses,
            numbered(rustix::io::Errno::NOMEM),
        ]
    );
    for (errno, failure) in [
        (rustix::io::Errno::PIPE, Failure::BrokenPipe),
        (rustix::io::Errno::NOTTY, numbered(rustix::io::Errno::NOTTY)),
    ] {
        assert_eq!(told(errno), [failure; 3]);
    }
}

/// An error the system gave no errno is `Unnumbered`, and a write that took nothing is `WroteNothing`: neither is an `Other` of a number no system gave, which one with an errno carries.
#[test]
fn an_error_with_no_errno_is_named_and_never_numbered() {
    assert_eq!(
        failure_from_error(std::io::Error::other("no errno")),
        Failure::Unnumbered
    );
    assert_eq!(
        failure_from_error(std::io::ErrorKind::WriteZero.into()),
        Failure::WroteNothing
    );
    assert_eq!(
        failure_from_error(std::io::Error::from_raw_os_error(5)),
        Failure::Other(5)
    );
}

/// A name's addresses are tried with its families in turn, beginning where the resolver does and each family in the order the resolver gave it, whatever is left of the longer one last.
#[test]
fn a_name_s_families_are_tried_in_turn() {
    let listed = |addresses: &'static str| addresses.split_whitespace().collect::<Vec<_>>();

    for (found, tried) in [
        ("", ""),
        ("6a 6b", "6a 6b"),
        ("4b 4a", "4b 4a"),
        ("6c 6b 6a 4a", "6c 4a 6b 6a"),
        ("4a 6a 4b 4c 6b", "4a 6a 4b 6b 4c"),
    ] {
        assert_eq!(
            in_turns(listed(found), |address| address.starts_with('6')),
            listed(tried)
        );
    }
}

/// What no system takes is refused by its own name before one is asked, and never by the number a system would give: a zero byte wherever it stands, a variable with no name, and a directory to remove that is named by none of its own. What a system may be asked passes, a value with an `=` in it among them, and a name that only begins with a dot.
#[test]
fn what_no_system_takes_is_refused_by_its_own_name() {
    let boxed = |parts: &[&[u8]]| {
        parts
            .iter()
            .map(|&part| Box::from(part))
            .collect::<Vec<Box<[u8]>>>()
    };
    let program = |argv: &[&[u8]], cwd: Option<&[u8]>, env: &[&[u8]]| {
        a_program(&boxed(argv), cwd, &boxed(env))
    };

    assert_eq!(a_path(b"ab"), Ok(()));
    assert_eq!(a_path(b"a\0b"), Err(Failure::ZeroByte));

    for (path, answer) in [
        ("a", Ok(())),
        ("/a/", Ok(())),
        ("../a", Ok(())),
        ("...", Ok(())),
        ("a/.b", Ok(())),
        ("", Ok(())),
        ("a\0b", Err(Failure::ZeroByte)),
        ("/", Err(Failure::UnnamedDirectory)),
        ("//", Err(Failure::UnnamedDirectory)),
        (".", Err(Failure::UnnamedDirectory)),
        ("a/.", Err(Failure::UnnamedDirectory)),
        ("..", Err(Failure::UnnamedDirectory)),
        ("a/..//", Err(Failure::UnnamedDirectory)),
    ] {
        assert_eq!(a_removal(path.as_bytes()), answer, "{path:?}");
    }

    for (name, answer) in [
        ("A", Ok(())),
        ("A\0B", Err(Failure::ZeroByte)),
        ("", Err(Failure::UnnamedVariable)),
        ("A=B", Err(Failure::UnnamedVariable)),
    ] {
        assert_eq!(a_variable(name.as_bytes()), answer, "{name:?}");
    }

    assert_eq!(program(&[b"cc", b"-c"], Some(b"/src"), &[b"A=b=c"]), Ok(()));
    assert_eq!(
        program(&[b"cc", b"a\0b"], None, &[]),
        Err(Failure::ZeroByte)
    );
    assert_eq!(
        program(&[b"cc"], Some(b"/s\0rc"), &[]),
        Err(Failure::ZeroByte)
    );
    assert_eq!(
        program(&[b"cc"], None, &[b"A=b\0c"]),
        Err(Failure::ZeroByte)
    );
    for entry in [&b"=b"[..], b""] {
        assert_eq!(
            program(&[b"cc"], None, &[entry]),
            Err(Failure::UnnamedVariable)
        );
    }
}

/// What is opened from a directory is named as a listing names an entry, by one name of its own. A system would take more, the directory above and a path through a link among it.
#[test]
fn an_entry_is_named_as_a_listing_names_one() {
    for (name, answer) in [
        ("a", Ok(())),
        (".a", Ok(())),
        ("...", Ok(())),
        ("a\0b", Err(Failure::ZeroByte)),
        ("", Err(Failure::NotFound)),
        (".", Err(Failure::NotFound)),
        ("..", Err(Failure::NotFound)),
        ("/", Err(Failure::NotFound)),
        ("a/", Err(Failure::NotFound)),
        ("a/b", Err(Failure::NotFound)),
        ("../a", Err(Failure::NotFound)),
    ] {
        assert_eq!(an_entry(name.as_bytes()), answer, "{name:?}");
    }
}
