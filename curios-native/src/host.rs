//! The native adapter's own concerns, and the contract it speaks in.
//!
//! The wire contract — the [`Handle`](curios_abi::Handle)/[`Failure`]/[`Mode`](curios_abi::Mode) semantic types, the payloads and the [`HostOps`](curios_abi::HostOps) trait — is authored once in `curios-abi`, and every module of the runtime imports it from there. What lives here is only what is genuinely native: mapping an `io::Error` to a [`Failure`], and what a row's operands are held to before the system is asked — a serial line's frame and speed, the address a lookup names and the order its answers are tried in, the name of a variable, a path, the name of an entry, what a removal is named by, the way a stream row moves bytes — which the scripted host asks too, so that it refuses what the native one refuses. These are the adapter's job, not the contract's, so they stay free functions in the runtime rather than methods on the shared types.

use {
    curios_abi::{Failure, SerialFlow, SerialParity},
    rustix::termios::ControlModes,
};

/// The control-mode bits a serial frame sets, or `None` for a setting `serial_open` refuses: 7 or 8 data bits and 1 or 2 stop bits, beside the parity and flow control a closed code has already decided. Both hosts ask it and [`serial_speed`], so a setting the native host refuses before it opens anything is one the scripted host refuses too.
pub fn serial_frame(
    data_bits: u64,
    parity: SerialParity,
    stop_bits: u64,
    flow: SerialFlow,
) -> Option<ControlModes> {
    let size = match data_bits {
        7 => ControlModes::CS7,
        8 => ControlModes::CS8,
        _ => return None,
    };

    let parity = match parity {
        SerialParity::None => ControlModes::empty(),
        SerialParity::Even => ControlModes::PARENB,
        SerialParity::Odd => ControlModes::PARENB | ControlModes::PARODD,
    };

    let stop = match stop_bits {
        1 => ControlModes::empty(),
        2 => ControlModes::CSTOPB,
        _ => return None,
    };

    let flow = match flow {
        SerialFlow::None => ControlModes::empty(),
        SerialFlow::Hardware => ControlModes::CRTSCTS,
    };

    Some(size | parity | stop | flow)
}

/// The speed a serial open sets, or `None` for one `serial_open` refuses: zero, which a terminal reads as hanging the line up rather than as a speed, and anything past what a speed setting holds. Both hosts ask it, as they ask [`serial_frame`].
pub fn serial_speed(baud: u64) -> Option<u32> {
    u32::try_from(baud).ok().filter(|&speed| speed != 0)
}

/// Whether a device that runs at `made` took the speed `asked`: within a fiftieth of it.
///
/// A device makes its speeds by dividing a clock, and one whose clock does not divide into the speed asked runs beside it: 115,384 for 115,200, which Linux reports as the speed set. Each character is timed from its own start, so two ends a fiftieth apart read each other, and a fiftieth is what Linux too takes for a speed of its table (`tty_termios_encode_baud_rate`).
pub fn serial_speed_made(asked: u32, made: u32) -> bool {
    asked.abs_diff(made) <= asked / 50
}

/// Which way a stream row moves bytes: what a request of nothing is checked against without moving any, and what a stream open only the other way refuses with `EBADF`.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Direction {
    Read,
    Write,
}

/// The host and port a lookup asks for.
pub struct Lookup {
    pub host: String,
    pub port: u16,
}

/// The host and port a lookup asks for, or the failure that refuses it before any lookup starts: a host that holds a NUL is `ZeroByte`, one that is not UTF-8 names nothing a resolver can find, which is `NotFound`, and a port past 65535 is no port, which is `EINVAL`. Both hosts ask it, so a lookup the native host refuses is one the scripted host refuses too.
pub fn lookup_address(host: &[u8], port: u64) -> Result<Lookup, Failure> {
    without_zero_byte(host)?;
    let host = str::from_utf8(host).map_err(|_| Failure::NotFound)?;
    let port = u16::try_from(port)
        .map_err(|_| failure_from_error(std::io::Error::from(rustix::io::Errno::INVAL)))?;

    Ok(Lookup {
        host: host.to_owned(),
        port,
    })
}

/// The addresses of a name in the order to try them: IPv6 and IPv4 in turn from the one the resolver puts first, each in the resolver's own order. A network that drops what one of the two is sent then holds the other back by one attempt, and not by as many as that family has addresses. [RFC 8305](https://www.rfc-editor.org/rfc/rfc8305) recommends one address of the first family ahead of the other's (section 8), and the resolver to order them before that (section 4). Asked here because an address is opaque to the guest, which tells no family by one. Both hosts ask it, so a name is tried in one order whichever answers.
pub fn in_turns<A>(found: Vec<A>, is_ipv6: impl Fn(&A) -> bool) -> Vec<A> {
    let Some(first) = found.first().map(&is_ipv6) else {
        return found;
    };
    let (alike, others): (Vec<A>, Vec<A>) = found
        .into_iter()
        .partition(|address| is_ipv6(address) == first);
    let (mut alike, mut others) = (alike.into_iter(), others.into_iter());

    std::iter::from_fn(|| {
        Some([alike.next(), others.next()]).filter(|turn| turn.iter().any(Option::is_some))
    })
    .flat_map(|turn| turn.into_iter().flatten())
    .collect()
}

/// That `bytes` hold no NUL, or `ZeroByte`: a system takes what it is handed as a C string, which a NUL ends.
fn without_zero_byte(bytes: &[u8]) -> Result<(), Failure> {
    match bytes.contains(&0) {
        true => Err(Failure::ZeroByte),
        false => Ok(()),
    }
}

/// That `name` can name an environment variable, or why it cannot: `ZeroByte`, or `UnnamedVariable` for one that is empty or holds the `=` that ends a name in `NAME=VALUE`. Both hosts ask it, so such a name is absent from either.
pub fn a_variable(name: &[u8]) -> Result<(), Failure> {
    without_zero_byte(name)?;

    match name.is_empty() || name.contains(&b'=') {
        true => Err(Failure::UnnamedVariable),
        false => Ok(()),
    }
}

/// That `path` can name something, or `ZeroByte`. Asked before the system is, whose own answer would be `EINVAL` and say nothing of why. Both hosts ask it, so such a path is refused alike by either on every row that takes one.
pub fn a_path(path: &[u8]) -> Result<(), Failure> {
    without_zero_byte(path)
}

/// That `name` can be an entry's in a directory, or why it cannot: `ZeroByte`, or `NotFound` for one that is empty, `.` or `..`, or holds a slash, which no listing names an entry by. The system would open more: `..` is the directory above, and `link/a` is looked for through the link, since a system told to follow none looks at the last name alone. Both hosts ask it, so what either opens from a directory is an entry of that directory.
pub fn an_entry(name: &[u8]) -> Result<(), Failure> {
    a_path(name)?;

    match matches!(name, b"" | b"." | b"..") || name.contains(&b'/') {
        true => Err(Failure::NotFound),
        false => Ok(()),
    }
}

/// That `path` names what a removal takes, or why it does not: `ZeroByte`, or `UnnamedDirectory` for the root and for a path whose last name is `.` or `..`, whatever slashes follow it. POSIX has `rm` do nothing with such a path. The system would say of `..` that it is not empty, as it says of any directory that a removal then empties. An empty path is left to the system, which finds nothing there. Both hosts ask it, so such a path is refused alike by either.
pub fn a_removal(path: &[u8]) -> Result<(), Failure> {
    a_path(path)?;

    match path
        .split(|&byte| byte == b'/')
        .rfind(|name| !name.is_empty())
    {
        Some(b"." | b"..") => Err(Failure::UnnamedDirectory),
        None if !path.is_empty() => Err(Failure::UnnamedDirectory),
        _ => Ok(()),
    }
}

/// The path a process opens its controlling terminal by, on every system the native host runs on.
pub const CONTROLLING_TERMINAL: &[u8] = b"/dev/tty";

/// That `argv`, `cwd` and `env` can be handed to a program, or why the first of them that cannot is not: `ZeroByte`, `UnnamedVariable` for an entry with no name before its `=`, and `EINVAL` for an empty `argv`, which names no program. Both hosts ask it, so such a program is refused alike by either.
pub fn a_program(argv: &[Box<[u8]>], cwd: Option<&[u8]>, env: &[Box<[u8]>]) -> Result<(), Failure> {
    if argv.is_empty() {
        return Err(failure_from_error(std::io::Error::from(
            rustix::io::Errno::INVAL,
        )));
    }
    for part in argv.iter().map(|arg| &**arg).chain(cwd) {
        without_zero_byte(part)?;
    }
    for entry in env {
        without_zero_byte(entry)?;
        a_variable(match entry.iter().position(|&byte| byte == b'=') {
            Some(end) => &entry[..end],
            None => &entry[..],
        })?;
    }

    Ok(())
}

/// Map an `io::Error` to its [`Failure`]. The named kinds map to named failures, and so do the two errnos of too many open files, the one of an address of a family this machine does not speak and the one of too many links to follow, none of which has a stable kind; anything else with an errno surfaces raw through `Other(errno)`, and anything else without one is `Unnumbered`. A failure only its call site can name is mapped there. An operation that would have to wait is no failure, and a stream's row alone reads one so ([`stream_failure`]).
pub fn failure_from_error(error: std::io::Error) -> Failure {
    match error.kind() {
        std::io::ErrorKind::NotFound => Failure::NotFound,
        std::io::ErrorKind::PermissionDenied => Failure::PermissionDenied,
        std::io::ErrorKind::AlreadyExists => Failure::AlreadyExists,
        std::io::ErrorKind::ConnectionRefused => Failure::ConnectionRefused,
        std::io::ErrorKind::DirectoryNotEmpty => Failure::NotEmpty,
        std::io::ErrorKind::IsADirectory => Failure::IsDirectory,
        std::io::ErrorKind::NotADirectory => Failure::NotDirectory,
        std::io::ErrorKind::ConnectionReset => Failure::ConnectionReset,
        std::io::ErrorKind::BrokenPipe => Failure::BrokenPipe,
        std::io::ErrorKind::WriteZero => Failure::WroteNothing,
        std::io::ErrorKind::StorageFull => Failure::DiskFull,
        std::io::ErrorKind::AddrInUse => Failure::AddressInUse,
        std::io::ErrorKind::AddrNotAvailable => Failure::NoAddressFree,
        std::io::ErrorKind::TimedOut => Failure::TimedOut,
        std::io::ErrorKind::NetworkDown
        | std::io::ErrorKind::NetworkUnreachable
        | std::io::ErrorKind::HostUnreachable => Failure::Unreachable,
        std::io::ErrorKind::ReadOnlyFilesystem => Failure::ReadOnlyDisk,
        std::io::ErrorKind::ResourceBusy | std::io::ErrorKind::ExecutableFileBusy => Failure::InUse,
        std::io::ErrorKind::CrossesDevices => Failure::OnAnotherDisk,
        std::io::ErrorKind::InvalidFilename => Failure::NameTooLong,
        _ => match error.raw_os_error() {
            Some(errno)
                if [rustix::io::Errno::MFILE, rustix::io::Errno::NFILE]
                    .iter()
                    .any(|full| full.raw_os_error() == errno) =>
            {
                Failure::TooManyFiles
            }
            Some(errno) if errno == rustix::io::Errno::AFNOSUPPORT.raw_os_error() => {
                Failure::Unreachable
            }
            Some(errno) if errno == rustix::io::Errno::LOOP.raw_os_error() => {
                Failure::LinksInACircle
            }
            Some(errno) => Failure::Other(errno as u32),
            None => Failure::Unnumbered,
        },
    }
}

/// [`failure_from_error`] of a handle that never waits, whose `WouldBlock` says that it can go no further now and is to be asked again. Of anything else that error is a refusal, as of a thread or a process the system will not start ([`start_failure`]): read as a wait there, a write that was never made is told as held.
pub fn stream_failure(error: std::io::Error) -> Failure {
    match error.kind() {
        std::io::ErrorKind::WouldBlock => Failure::WouldBlock,
        _ => failure_from_error(error),
    }
}

/// [`failure_from_error`] of a thread or a process asked for, whose `WouldBlock` and `OutOfMemory` both say that the system will start no more of them: a limit is told by the first, and a want of memory by either.
pub fn start_failure(error: std::io::Error) -> Failure {
    match error.kind() {
        std::io::ErrorKind::WouldBlock | std::io::ErrorKind::OutOfMemory => {
            Failure::NoMoreProcesses
        }
        _ => failure_from_error(error),
    }
}

#[cfg(test)]
mod tests;
