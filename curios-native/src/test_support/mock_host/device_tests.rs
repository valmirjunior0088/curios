//! The scripted terminal and serial ports: sizes and keys as scripted, the devices listed, and a port's speed, discard and drain.

use {
    super::{test_support::*, *},
    curios_abi::{ErrnoCodes, HostOps},
};

/// The controlling terminal a scripted host answers at `/dev/tty`.
fn terminal(host: &MockHost) -> Handle {
    host.file_open(CONTROLLING_TERMINAL.to_vec().into(), Mode::ReadWrite)
        .come(host)
        .expect("a scripted terminal")
}

#[test]
fn terminal_sizes_advance_on_queries_and_repeat_the_last() {
    let (host, io) = MockHost::builder().tty_sizes([(12, 5), (16, 6)]).build();
    let tty = terminal(&host);

    assert_eq!(host.tty_take(tty.clone(), Box::from(*b"leave")), Ok(()));
    assert_eq!(
        host.tty_size(tty.clone()),
        Ok(TtySize { cols: 12, rows: 5 })
    );
    assert_eq!(host.tty_give(tty.clone()), Ok(()));
    for _ in 0..3 {
        assert_eq!(
            host.tty_size(tty.clone()),
            Ok(TtySize { cols: 16, rows: 6 })
        );
    }
    assert_eq!(io.raw_modes(), [true, false]);
    assert_eq!(io.output(), b"leave");
}

#[test]
fn a_fixed_terminal_size_repeats_and_an_empty_script_has_no_terminal() {
    let (host, _) = MockHost::builder().tty_size(20, 5).build();
    let tty = terminal(&host);
    for _ in 0..3 {
        assert_eq!(
            host.tty_size(tty.clone()),
            Ok(TtySize { cols: 20, rows: 5 })
        );
    }

    let (host, io) = MockHost::builder().tty_size(20, 5).tty_sizes([]).build();
    assert_eq!(
        host.file_open(CONTROLLING_TERMINAL.to_vec().into(), Mode::ReadWrite)
            .come(&host),
        Err(Failure::NoTerminal)
    );
    assert_eq!(host.tty_size(Handle::Stdin), Err(Failure::NoTerminal));
    assert_eq!(
        host.tty_take(Handle::Stdin, Vec::new().into()),
        Err(Failure::NoTerminal)
    );
    assert!(io.raw_modes().is_empty());
}

/// The scripted terminal is the device behind both standard streams: it reads the scripted keys and writes where standard output does, and a host dropped with it still taken gives it back, writing its leave bytes, as a trap or an `exit` drops the native host.
#[test]
fn the_terminal_reads_the_scripted_keys_and_a_dropped_host_gives_it_back() {
    let (host, io) = MockHost::builder()
        .tty_size(20, 5)
        .stdin_chunks(vec![b"q".to_vec()])
        .build();
    let tty = terminal(&host);

    assert_eq!(
        host.handle_read(tty.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"q")))
    );
    assert_eq!(
        host.handle_write(tty.clone(), Box::from(*b"frame"))
            .come(&host),
        Ok(())
    );
    assert_eq!(host.tty_take(tty, Box::from(*b"/leave")), Ok(()));
    drop(host);

    assert_eq!(io.output(), b"frame/leave");
    assert_eq!(io.raw_modes(), [true, false]);
}

// An input discard on a scripted serial port drops the chunk that has arrived, while the one still to come survives it.
#[test]
fn a_serial_discard_drops_only_what_arrived() {
    let (host, _io) = MockHost::builder()
        .serial([("/dev/ttyUSB0", vec!["banner", "ready"])])
        .build();

    let port = host
        .serial_open(
            Box::from(*b"/dev/ttyUSB0"),
            9600,
            8,
            SerialParity::None,
            1,
            SerialFlow::None,
        )
        .come(&host)
        .unwrap();

    assert_eq!(
        host.serial_control(port.clone(), SerialOp::DiscardInput, false),
        Ok(())
    );
    assert_eq!(
        host.handle_read(port.clone(), 16).come(&host),
        Err(Failure::WouldBlock)
    );
    assert!(watched(&host, &port, true, false));
    assert_eq!(
        host.handle_read(port.clone(), 16).come(&host),
        Ok(Some(Box::from(*b"ready")))
    );
    // A port that has said all it was scripted to is quiet, and has not ended.
    assert!(!watched(&host, &port, true, false));
    assert_eq!(
        host.handle_read(port, 16).come(&host),
        Err(Failure::WouldBlock)
    );
}

// The scripted devices are what the host has: listed in byte order, whatever order they were scripted in, and a host scripted with none lists none.
#[test]
fn the_serial_devices_listed_are_the_scripted_ones_in_byte_order() {
    let (host, _io) = MockHost::builder()
        .serial([
            ("/dev/ttyUSB1", Vec::<&str>::new()),
            ("/dev/ttyS0", Vec::<&str>::new()),
        ])
        .build();

    assert_eq!(
        host.serial_list(),
        Ok(vec![Box::from(*b"/dev/ttyS0"), Box::from(*b"/dev/ttyUSB1")])
    );

    let (bare, _io) = MockHost::builder().build();

    assert_eq!(bare.serial_list(), Ok(vec![]));
}

// A speed no setting holds is refused before the device is looked for, as the native host refuses it.
#[test]
fn a_serial_open_refuses_a_speed_no_setting_holds() {
    let (host, io) = MockHost::builder()
        .serial([("/dev/ttyUSB0", Vec::<&str>::new())])
        .build();

    for baud in [0, u64::from(u32::MAX) + 1] {
        assert_eq!(
            host.serial_open(
                Box::from(*b"/dev/ttyUSB0"),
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

    assert_eq!(io.serial_opens(), []);
}

// A scripted port takes every write whole, so its drain is over once looked at, and the port is recorded as drained. A handle that is not a port has nothing to drain.
#[test]
fn a_serial_drain_is_over_once_looked_at() {
    let (host, io) = MockHost::builder()
        .serial([("/dev/ttyUSB0", Vec::<&str>::new())])
        .build();

    let port = host
        .serial_open(
            Box::from(*b"/dev/ttyUSB0"),
            9600,
            8,
            SerialParity::None,
            1,
            SerialFlow::None,
        )
        .come(&host)
        .unwrap();

    assert_eq!(come(&host, host.serial_drain(port)), Ok(()));
    assert_eq!(io.serial_drains(), [b"/dev/ttyUSB0".to_vec()]);

    let file = host
        .file_open(Box::from(*b"f"), Mode::Write)
        .come(&host)
        .unwrap();
    assert_eq!(come(&host, host.serial_drain(file)), Err(Failure::NotFound));
    assert_eq!(
        come(&host, host.serial_drain(Handle::Stdin)),
        Err(Failure::NotFound)
    );
}

// A file and a standard stream have no lines to drive, and are `NotFound` as the native host answers them.
#[test]
fn a_control_on_a_handle_that_is_not_a_port_is_not_found() {
    let (host, io) = MockHost::builder().build();
    let file = host
        .file_open(Box::from(*b"f"), Mode::Write)
        .come(&host)
        .unwrap();

    for handle in [file, Handle::Stdin] {
        assert_eq!(
            host.serial_control(handle, SerialOp::Dtr, true),
            Err(Failure::NotFound)
        );
    }

    assert_eq!(io.serial_controls(), []);
}

/// Giving back what was never taken succeeds, a standard stream and a file among it, as on the native host: only a handle that is no descriptor is a fault.
#[test]
fn giving_back_what_was_never_taken_succeeds() {
    let (host, io) = MockHost::builder().files([("f", "x")]).build();
    let file = host
        .file_open(Box::from(*b"f"), Mode::Read)
        .come(&host)
        .expect("a seeded file opens");

    assert_eq!(host.tty_give(Handle::Stdin), Ok(()));
    assert_eq!(host.tty_give(file.clone()), Ok(()));
    assert!(io.raw_modes().is_empty());
    assert_eq!(
        host.tty_size(file),
        Err(Failure::NoTerminal),
        "a file is no terminal all the same"
    );
    assert_eq!(
        host.tty_give(host.clock_deadline(1, 0)),
        Err(Failure::NotFound)
    );
}

/// A terminal given back drops the keys it sent that nobody read, as the native host's does, so none typed to the program is read by whoever has the terminal next, and what comes after is read. While another handle holds it taken, nothing is dropped.
#[test]
fn a_give_drops_the_keys_nobody_read() {
    for (takes, read) in [
        (1, Err(Failure::WouldBlock)),
        (2, Ok(Some(Box::from(*b"q")))),
    ] {
        let (host, _io) = MockHost::builder()
            .tty_size(20, 5)
            .stdin_chunks(vec![b"q".to_vec(), b"r".to_vec()])
            .build();
        let taken = (0..takes)
            .map(|_| {
                let tty = terminal(&host);
                assert_eq!(host.tty_take(tty.clone(), Box::default()), Ok(()));

                tty
            })
            .collect::<Vec<_>>();

        assert_eq!(host.tty_give(taken[0].clone()), Ok(()));
        assert_eq!(host.handle_read(taken[0].clone(), 8).come(&host), read);
        assert!(watched(&host, &taken[0], true, false));
        assert_eq!(
            host.handle_read(taken[0].clone(), 8).come(&host),
            Ok(Some(Box::from(*b"r")))
        );
    }
}
