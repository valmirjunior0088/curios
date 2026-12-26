//! The native adapter's own concerns, and the contract it speaks in.
//!
//! The wire contract — the [`Handle`](curios_abi::Handle)/[`Failure`]/[`Mode`](curios_abi::Mode) semantic types, the payloads and the [`HostOps`](curios_abi::HostOps) trait — is authored once in `curios-abi`, and every module of the runtime imports it from there. What lives here is only what is genuinely native: mapping an `io::Error` to a [`Failure`], and what a row's operands are held to before the system is asked — a serial line's frame and speed, the address a lookup names, the name of a variable, a path, the way a stream row moves bytes — which the scripted host asks too, so that it refuses what the native one refuses. These are the adapter's job, not the contract's, so they stay free functions in the runtime rather than methods on the shared types.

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

/// The host and port a lookup asks for, or the failure that refuses it before any lookup starts: a host that is not UTF-8, or holds the NUL that ends a C string, names nothing a resolver can find, which is `NotFound`, and a port past 65535 is no port, which is `EINVAL`. Both hosts ask it, so a lookup the native host refuses is one the scripted host refuses too.
pub fn lookup_address(host: &[u8], port: u64) -> Result<Lookup, Failure> {
    let host = str::from_utf8(host).map_err(|_| Failure::NotFound)?;
    if host.contains('\0') {
        return Err(Failure::NotFound);
    }
    let port = u16::try_from(port)
        .map_err(|_| failure_from_error(std::io::Error::from(rustix::io::Errno::INVAL)))?;

    Ok(Lookup {
        host: host.to_owned(),
        port,
    })
}

/// Whether `name` can name an environment variable at all: an empty name cannot, nor one holding the `=` that ends a name in `NAME=VALUE` or the NUL that ends a C string. Both hosts ask it, so such a name is absent from either.
pub fn names_a_variable(name: &[u8]) -> bool {
    !name.is_empty() && !name.contains(&b'=') && !name.contains(&0)
}

/// Whether `path` can name anything at all: a NUL fits in no C string, so a path holding one is refused as invalid before the system is asked, as `rustix` refuses it and [`names_a_program`] refuses a child's. Both hosts ask it, so such a path is refused by either on every row that takes one, the native serial open by `rustix`, which answers the same `EINVAL`.
pub fn names_a_path(path: &[u8]) -> bool {
    !path.contains(&0)
}

/// The path a process opens its controlling terminal by, on every system the native host runs on.
pub const CONTROLLING_TERMINAL: &[u8] = b"/dev/tty";

/// Whether `argv`, `cwd` and `env` can name a program to start at all: an empty `argv` names none, a NUL fits in no C string, and an environment entry needs a name before its `=`. Both hosts ask it, so such a program is refused as invalid by either.
pub fn names_a_program(argv: &[Box<[u8]>], cwd: Option<&[u8]>, env: &[Box<[u8]>]) -> bool {
    let no_nul = |bytes: &[u8]| !bytes.contains(&0);

    !argv.is_empty()
        && argv.iter().all(|arg| no_nul(arg))
        && cwd.is_none_or(no_nul)
        && env
            .iter()
            .all(|entry| no_nul(entry) && !entry.is_empty() && entry[0] != b'=')
}

/// Map an `io::Error` to its [`Failure`]. The named kinds map to named failures, and so do the two errnos of too many open files, whose kind is not stable; anything else with an errno surfaces raw through `Other(errno)`, and anything else without one is `Unnumbered`. A failure only its call site can name is mapped there.
pub fn failure_from_error(error: std::io::Error) -> Failure {
    match error.kind() {
        std::io::ErrorKind::NotFound => Failure::NotFound,
        std::io::ErrorKind::PermissionDenied => Failure::PermissionDenied,
        std::io::ErrorKind::AlreadyExists => Failure::AlreadyExists,
        std::io::ErrorKind::ConnectionRefused => Failure::ConnectionRefused,
        std::io::ErrorKind::WouldBlock => Failure::WouldBlock,
        std::io::ErrorKind::DirectoryNotEmpty => Failure::NotEmpty,
        std::io::ErrorKind::IsADirectory => Failure::IsDirectory,
        std::io::ErrorKind::NotADirectory => Failure::NotDirectory,
        std::io::ErrorKind::ConnectionReset => Failure::ConnectionReset,
        std::io::ErrorKind::BrokenPipe => Failure::BrokenPipe,
        std::io::ErrorKind::WriteZero => Failure::WroteNothing,
        std::io::ErrorKind::StorageFull => Failure::DiskFull,
        std::io::ErrorKind::AddrInUse => Failure::AddressInUse,
        std::io::ErrorKind::TimedOut => Failure::TimedOut,
        std::io::ErrorKind::NetworkDown
        | std::io::ErrorKind::NetworkUnreachable
        | std::io::ErrorKind::HostUnreachable => Failure::Unreachable,
        std::io::ErrorKind::ReadOnlyFilesystem => Failure::ReadOnlyDisk,
        _ => match error.raw_os_error() {
            Some(errno)
                if [rustix::io::Errno::MFILE, rustix::io::Errno::NFILE]
                    .iter()
                    .any(|full| full.raw_os_error() == errno) =>
            {
                Failure::TooManyFiles
            }
            Some(errno) => Failure::Other(errno as u32),
            None => Failure::Unnumbered,
        },
    }
}

#[cfg(test)]
mod tests;
