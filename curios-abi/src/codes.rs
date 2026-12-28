//! The numeric wire codes of the statuses, open modes, file kinds, stdio wirings, serial parities, flows and operations, and standard streams, each set a type of constants named by the tag it holds, and the errnos of [`ErrnoCodes`] named rather than passed through from an operating system. Each set the guest names a code of is mirrored by a `/sys` module named by its tag, and the standard streams' constants are `/sys/Handle`'s own; the host vocabulary's `Failure` and closed-code types cite these constants for the codes they cross as, and both ends cite [`StdioCodes`] for the standard streams.
//!
//! **The codes are one table, and every mirror of them is read off it.** A row is a code's constant, its value, the name the guest reads it by where the guest reads it at all, and, for a status that names a failure, the [`Failure`] it is the code of. The constants below, [`Failure::code`], the `/sys` modules the compiler mints ([`code_sets`]) and the browser's tables are each a projection of those rows, so a code cannot be given one value on one side of the wire and another on the other, a new status cannot go unnamed in the guest, and a failure cannot be left without a code.

use crate::Failure;

/// One code as the guest reads it: the constant it is here, the name `/sys` mints it under, and its value.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Code {
    pub constant: &'static str,
    pub guest: &'static str,
    pub value: u64,
}

/// One set of codes as the guest reads it, each a `Nat`: the `/sys` module that mirrors it, named as its module is here, and the codes that module holds. A constant the guest has no name for — a bound, a token minted elsewhere — is not among them.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CodeSet {
    pub name: &'static str,
    pub codes: Vec<Code>,
}

/// Project the table to a type of constants for each set, the sets as the guest reads them, and the code of every failure a status names.
macro_rules! code_sets {
    ($(
        $(#[doc = $set_doc:literal])*
        $set:ident as $codes:ident: $ty:ty {
            $(
                $(#[doc = $doc:literal])*
                $name:ident = $value:expr $(=> $guest:ident)? $(, $failure:ident)?;
            )*
        }
    )*) => {
        $(
            $(#[doc = $set_doc])*
            pub struct $codes;

            impl $codes {
                $($(#[doc = $doc])* pub const $name: $ty = $value;)*
            }
        )*

        /// Every set of the table, in its order, each with the codes the guest names, under the name `/sys` mints each by, and none where the guest names none: what the compiler's `/sys` and the browser's tables are built from.
        pub fn code_sets() -> Vec<CodeSet> {
            vec![$(
                CodeSet {
                    name: stringify!($set),
                    codes: vec![$($(
                        Code {
                            constant: stringify!($name),
                            guest: stringify!($guest),
                            value: u64::from($codes::$name),
                        },
                    )?)*],
                },
            )*]
        }

        impl Failure {
            /// Every named failure, in the table's order: each status the table names a failure by.
            pub const NAMED: &'static [Failure] = &[$($($(Failure::$failure,)?)*)*];

            /// The wire code the guest decodes. The named failures have fixed tags; `Other(errno)` lowers as [`OTHER_BASE`](StatusCodes::OTHER_BASE) plus its carried errno, keeping the errno lane disjoint from the named codes.
            pub fn code(self) -> u64 {
                match self {
                    $($($(Failure::$failure => u64::from($codes::$name),)?)*)*
                    Failure::Other(errno) => StatusCodes::OTHER_BASE + u64::from(errno),
                }
            }
        }
    };
}

code_sets! {
    /// Status codes of failable IO ops, mirrored by the guest's `/sys/status` and decoded into `/std/Io/Error/Reason`. `Other` has no fixed code here: it lowers its carried errno offset by `OTHER_BASE`, keeping the errno lane disjoint from the named codes.
    status as StatusCodes: u64 {
        /// The op succeeded — the reply's payload fields are meaningful only under this code.
        OK = 0 => ok;
        /// A `handle_read` reached the end of the stream and returned no bytes. Terminal but not a fault — the guest's stream consumers stop on it rather than erroring.
        EOF = 1 => eof;
        /// The named thing does not exist: a `file_open` path, a `proc_env` variable, or a name a `dns_lookup` finds nothing for (mapped at that call site, since the resolver gives no errno).
        NOT_FOUND = 2 => not_found, NotFound;
        /// The OS denied access to the path or socket op (`ErrorKind::PermissionDenied`).
        PERMISSION_DENIED = 3 => permission_denied, PermissionDenied;
        /// The target the op would create already exists (`ErrorKind::AlreadyExists`).
        ALREADY_EXISTS = 4 => exists, AlreadyExists;
        /// A `socket_connect` was actively refused — no listener at the target address.
        CONNECTION_REFUSED = 5 => refused, ConnectionRefused;
        /// A non-blocking op could not make progress right now. Retriable by design: `/std/internal/Status` decodes it as `blocked`, on which a waiter waits on a watch of the handle and retries instead of surfacing a failure.
        WOULD_BLOCK = 6 => would_block, WouldBlock;
        /// A TLS upgrade or server-config build failed, for a reason none of the certificate codes below names. `rustls` errors carry no OS errno, so none rides the errno passthrough.
        TLS_ERROR = 7 => tls, TlsError;
        /// A `dir_remove` on a directory that still has entries (`ErrorKind::DirectoryNotEmpty`). Named, with the two below, because a program removing a directory has to tell them apart portably and the browser has no errno to pass through.
        NOT_EMPTY = 8 => not_empty, NotEmpty;
        /// A file operation applied to a directory (`ErrorKind::IsADirectory`).
        IS_DIRECTORY = 9 => is_directory, IsDirectory;
        /// A directory operation applied to something that is not one (`ErrorKind::NotADirectory`).
        NOT_DIRECTORY = 10 => not_directory, NotDirectory;
        /// The peer reset the connection (`ErrorKind::ConnectionReset`). Named because the operating systems disagree on its errno — 104 on Linux, 54 on macOS — so a program telling a reset from any other failure could not spell it once.
        CONNECTION_RESET = 11 => reset, ConnectionReset;
        /// A write to a pipe or socket whose reader has gone (`ErrorKind::BrokenPipe`). Named because `/std/print` ends a program quietly on it and loudly on any other failure, and the browser has no errno to pass through.
        BROKEN_PIPE = 12 => broken_pipe, BrokenPipe;
        /// A handle used after it was let go of: closed by its own close or by the end of the scope it was opened into, or left by a connect that failed. Named apart from `NOT_FOUND` so a program tells a handle used past its scope from a path that names nothing.
        CLOSED = 13 => closed, Closed;
        /// A write the handle took nothing of: a nonempty buffer handed, no byte taken and no error reported (`ErrorKind::WriteZero`). Named because the system gave no errno for it, and a success would have its writer offer the same bytes again forever.
        WROTE_NOTHING = 14 => wrote_nothing, WroteNothing;
        /// A failure the system reported with no errno, of no kind a code above names. Named so that the errno lane carries only a number a system gave.
        UNNUMBERED = 15 => unnumbered, Unnumbered;
        /// A write the disk has no room for (`ErrorKind::StorageFull`).
        DISK_FULL = 16 => disk_full, DiskFull;
        /// This process, or the whole system, holds as many descriptors as it may: `EMFILE` and `ENFILE`, for which `ErrorKind` has no stable name.
        TOO_MANY_FILES = 17 => too_many_files, TooManyFiles;
        /// An address another socket holds (`ErrorKind::AddrInUse`).
        ADDRESS_IN_USE = 18 => address_in_use, AddressInUse;
        /// The other side did not answer in the time the system gives it (`ErrorKind::TimedOut`).
        TIMED_OUT = 19 => timed_out, TimedOut;
        /// The network is down, or has no way to the address: `ErrorKind::NetworkDown`, `ErrorKind::NetworkUnreachable` and `ErrorKind::HostUnreachable`, and `EAFNOSUPPORT`, which has no kind, for an IPv6 address on a machine that speaks none. One case, since Linux answers the last kind for a route this machine lacks as for a host that is down.
        UNREACHABLE = 20 => unreachable, Unreachable;
        /// A write to a disk that takes none (`ErrorKind::ReadOnlyFilesystem`).
        READ_ONLY_DISK = 21 => read_only_disk, ReadOnlyDisk;
        /// A `dns_lookup` the resolver could not make, so whether anything has the name is not known. Mapped at that call site, since the resolver gives no errno.
        LOOKUP_FAILED = 22 => lookup_failed, LookupFailed;
        /// The process has no controlling terminal, or a handle a terminal row was given is none. Mapped at those call sites, since the errnos that say it say something else of a FIFO or a serial port.
        NO_TERMINAL = 23 => no_terminal, NoTerminal;
        /// The peer's certificate is not valid at this time: it is over, or its time has not come. Named, with the two below, because each has a remedy of its own.
        CERTIFICATE_NOT_CURRENT = 24 => certificate_not_current, CertificateNotCurrent;
        /// The peer's certificate is for another name than the one the upgrade was asked for.
        CERTIFICATE_FOR_ANOTHER = 25 => certificate_for_another, CertificateForAnother;
        /// No authority the host trusts vouches for the peer's certificate, or it is an authority's own, which is no server's.
        CERTIFICATE_UNTRUSTED = 26 => certificate_untrusted, CertificateUntrusted;
        /// A name, a path or a value that holds a zero byte, which ends a C string and so fits in none. Mapped where a row refuses it, before the system is asked: no errno is its own, and the one a system would give, `EINVAL`, says it of much else.
        ZERO_BYTE = 27 => zero_byte, ZeroByte;
        /// An environment entry whose name is empty or holds the `=` that ends one. Mapped where the entry is refused, as `ZERO_BYTE` is.
        UNNAMED_VARIABLE = 28 => unnamed_variable, UnnamedVariable;
        /// A serial device that runs at another speed than the one it was set to. Mapped at the open, which reads back what the device took, since a system's own call succeeds where any part of what it was asked did.
        SPEED_NOT_TAKEN = 29 => speed_not_taken, SpeedNotTaken;
        /// A serial device that kept another frame, or another flow control, than it was set to. Mapped as `SPEED_NOT_TAKEN` is.
        FRAME_NOT_TAKEN = 30 => frame_not_taken, FrameNotTaken;
        /// A `dir_remove` of `/`, or of a path whose last name is `.` or `..`, none of which is a directory's own name. Mapped where the removal is refused, as `ZERO_BYTE` is: a system answers for each otherwise, and for `..` as for any directory that holds something.
        UNNAMED_DIRECTORY = 31 => unnamed_directory, UnnamedDirectory;
        /// An address to listen at that is no address of this machine's: `EADDRNOTAVAIL`, and `EAFNOSUPPORT` where it speaks no IPv6 at all. Mapped at that call site, since a connect answers the first where no port is free to connect from.
        ADDRESS_NOT_HERE = 32 => address_not_here, AddressNotHere;
        /// What was asked for is held by somebody who shares it with nobody, a device opened for one or a disk's mount point, or is a program that runs, which takes no write: `ErrorKind::ResourceBusy` and `ErrorKind::ExecutableFileBusy`. One case, since what ends either is that whoever holds it lets go.
        IN_USE = 33 => in_use, InUse;
        /// A move from one disk to another, which no system makes in one step (`ErrorKind::CrossesDevices`).
        ON_ANOTHER_DISK = 34 => on_another_disk, OnAnotherDisk;
        /// A path, or one name of it, longer than the system or its disk takes (`ErrorKind::InvalidFilename`).
        NAME_TOO_LONG = 35 => name_too_long, NameTooLong;
        /// A path through more symbolic links than the system follows, as where one leads back to itself (`ELOOP`, whose kind is not stable).
        LINKS_IN_A_CIRCLE = 36 => links_in_a_circle, LinksInACircle;
        /// Nothing of this machine's is free to connect from (`ErrorKind::AddrNotAvailable`): each port is taken by a connection to that address already, or the machine has no address of its family.
        NO_ADDRESS_FREE = 37 => no_address_free, NoAddressFree;
        /// The system will start no more threads or processes: `EAGAIN` of a start, which it answers at a limit met and for want of memory alike, and `ENOMEM`. Mapped where one is started, since of a stream the errno says that it would have to wait.
        NO_MORE_PROCESSES = 38 => no_more_processes, NoMoreProcesses;
        /// The errno passthrough lane: `Failure::Other(errno)` crosses as `OTHER_BASE + errno`, one past the last named code, so a raw OS errno — EIO is 5, ENXIO is 6 — can never masquerade as `OK` or a named failure. The guest's `/std/internal/Status` subtracts it back out.
        OTHER_BASE = Self::NO_MORE_PROCESSES + 1 => other_base;
        /// The largest errno the lane carries: an OS reports a positive `int`, so a code past `OTHER_BASE + ERRNO_MAX` is no failure any host can answer.
        ERRNO_MAX = i32::MAX as u64;
    }

    /// `file_open` modes, mirrored by `/sys/open_mode` and the guest's `/std/File/Mode`.
    open_mode as OpenModeCodes: u64 {
        /// Open an existing file read-only.
        READ = 0 => read;
        /// Open for writing: created if absent, truncated if present.
        WRITE = 1 => write;
        /// Open for appending: created if absent, every write lands at the end.
        APPEND = 2 => append;
        /// Open an existing file to read and to write, neither created nor truncated: how a terminal is opened, one handle for both directions.
        READ_WRITE = 3 => read_write;
        /// Open for writing a file this open creates: `AlreadyExists` where anything is at the path, so of two openers racing for it exactly one has it.
        CREATE = 4 => create;
        /// Open for writing a file this open creates, as `CREATE` does, readable and writable by its owner alone: a temporary file, which no other user of the machine reads.
        CREATE_PRIVATE = 5 => create_private;
    }

    /// What `file_stat` found at a path, mirrored by `/sys/file_kind` and the guest's `/std/fs/Kind`. `file_stat` follows symbolic links, so `SYMLINK` is reported only where the link's target is missing.
    file_kind as FileKindCodes: u64 {
        /// A regular file.
        FILE = 0 => file;
        /// A directory.
        DIRECTORY = 1 => directory;
        /// A symbolic link whose target is missing — the one case following the link finds nothing to report.
        SYMLINK = 2 => symlink;
        /// Anything else: a device, a socket, a pipe.
        OTHER = 3 => other;
    }

    /// How `proc_spawn` wires each of a child's standard streams, mirrored by `/sys/stdio_mode` and the guest's `/std/Proc/Stdio`: the shape Lean's `Stdio`, Haskell's `StdStream`, Rust's `Stdio` and Zig's `StdIo` share.
    stdio_mode as StdioModeCodes: u64 {
        /// The child shares the parent's stream.
        INHERIT = 0 => inherit;
        /// The stream is a pipe the parent holds the other end of, as a handle.
        PIPE = 1 => pipe;
        /// The stream is attached to the null device.
        NULL = 2 => null;
    }

    /// The parity `serial_open` frames a character with, mirrored by `/sys/serial_parity` and the guest's `/std/Serial/Parity`. Mark and space parity are deliberately absent: the one modern design that pruned by usage, Web Serial, ships exactly these three.
    serial_parity as SerialParityCodes: u64 {
        /// No parity bit.
        NONE = 0 => none;
        /// A parity bit making the count of one bits even.
        EVEN = 1 => even;
        /// A parity bit making the count of one bits odd.
        ODD = 2 => odd;
    }

    /// How `serial_open` paces the wire, mirrored by `/sys/serial_flow` and the guest's `/std/Serial/Flow`. Software (XON/XOFF) flow control is deliberately absent, as it is from Web Serial.
    serial_flow as SerialFlowCodes: u64 {
        /// No flow control.
        NONE = 0 => none;
        /// Hardware flow control over RTS and CTS.
        HARDWARE = 1 => hardware;
    }

    /// What `serial_control` does to a port, mirrored by `/sys/serial_op`. The two output lines a program drives to reset a board or enter its bootloader, and the one buffer it drops afterwards.
    serial_op as SerialOpCodes: u64 {
        /// Set the Data Terminal Ready line to the given level.
        DTR = 0 => dtr;
        /// Set the Request To Send line to the given level.
        RTS = 1 => rts;
        /// Drop what the device sent and the program has not read.
        DISCARD_INPUT = 2 => discard_input;
    }

    /// The constants the standard streams are in `/sys/Handle`, which a program holds and hands its host as the small numbers they are. A program may close one, and it then names nothing, as any closed handle does.
    stdio as StdioCodes: u32 {
        /// Standard input.
        STDIN = 0;
        /// Standard output.
        STDOUT = 1;
        /// Standard error.
        STDERR = 2;
    }

    /// The errnos named here rather than passed through from an operating system, each the value both release targets give it: what a host with no operating system of its own — the mock host, the browser — answers in one's place. The guest names none.
    errno as ErrnoCodes: u32 {
        /// A stream used in a direction it is not open for: reading `stdout` or `stderr`, writing `stdin`, or using a file against its open mode.
        EBADF = 9;
        /// An argument no host could act on: a serial frame outside the row's ranges, a port past sixteen bits, or a child of no arguments at all, its program's name among them.
        EINVAL = 22;
    }
}
