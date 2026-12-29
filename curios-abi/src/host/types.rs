//! The semantic Rust types a host operation speaks in — the pure halves, free of any native-platform dependency, that the [`HostOps`](super::HostOps) trait's signatures reference and every host adapter shares.
//!
//! [`ExitAsked`] is how the row that exits answers, [`Termination`] how an embedder answers a program's own row that does not return, and [`Failure`] how a fallible row says why it failed. The rest mirror guest-side notions: a [`Handle`] is a standard stream or a reference to what its host opened, a [`Mode`] its [`OpenModeCodes`] tag, and [`ClockReading`], [`TtySize`], [`FileStat`], [`ChildExit`], [`ChildHandles`] and [`CommandLine`] the payloads whose several fields the guest projects by label. How each crosses the wire is its [`WireOperand`](super::WireOperand), [`WirePayload`](super::WirePayload) or [`WireReply`](super::WireReply) impl's to say; the native adapter's own concerns — mapping an `io::Error` to a `Failure`, a wait on the platform's descriptors — live with the adapter (`curios-native`), not here.

use {
    crate::{
        FileKindCodes, OpenModeCodes, SerialFlowCodes, SerialOpCodes, SerialParityCodes,
        StdioCodes, StdioModeCodes,
    },
    std::{
        any::Any,
        fmt::{self, Debug, Formatter},
        num::NonZeroU32,
        sync::Arc,
    },
};

/// A handle the guest shuttles across the host boundary: one of the three standard streams, or a reference to a resource its host opened — a file, socket, TLS config, lookup, child or serial port. It names no wasm value, so the table of rows and every host stay free of the engine: an adapter lifts one from the guest's reference and lowers it to one.
///
/// Null is no handle: it is the padding a reply that carries none fills a handle's slot with ([`HandleSlot`](super::HandleSlot)), and never a `Handle`.
#[derive(Clone)]
pub enum Handle {
    Stdin,
    Stdout,
    Stderr,
    /// What a host opened, with its state: each host reads its own resource out of one and refuses another's.
    Held(Arc<dyn Any + Send + Sync>),
}

impl Handle {
    /// The standard stream whose constant in `/sys/Handle` is `constant` ([`StdioCodes`]), which is how the guest holds one, or none where it is no stream's.
    pub fn standard(constant: u32) -> Option<Self> {
        match constant {
            StdioCodes::STDIN => Some(Handle::Stdin),
            StdioCodes::STDOUT => Some(Handle::Stdout),
            StdioCodes::STDERR => Some(Handle::Stderr),
            _ => None,
        }
    }
}

/// Two handles are one exactly when they are one standard stream or references to one resource.
impl PartialEq for Handle {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Handle::Stdin, Handle::Stdin)
            | (Handle::Stdout, Handle::Stdout)
            | (Handle::Stderr, Handle::Stderr) => true,
            (Handle::Held(this), Handle::Held(that)) => Arc::ptr_eq(this, that),
            _ => false,
        }
    }
}

impl Eq for Handle {}

/// A held resource is its host's alone, so nothing of it is shown.
impl Debug for Handle {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        formatter.write_str(match self {
            Handle::Stdin => "Stdin",
            Handle::Stdout => "Stdout",
            Handle::Stderr => "Stderr",
            Handle::Held(_) => "Held(..)",
        })
    }
}

/// Why a fallible host operation failed, mirrored by `/std/Io/Error/Reason` and decoded into it by `/std/internal/Status`. It names failures only: success and a stream's end are the shape of the reply that carries it ([`WireReply`](super::WireReply)), so no host can answer a success beside a failure's padding. Each named failure has a fixed wire code, stated beside the status it names in the table of codes (`codes.rs`), which is where [`Failure::code`] is read off; `Other` is the catch-all carrying the OS errno of an otherwise-unrecognized failure, exactly like the guest's `Error/other(Nat)`, and is sent offset by [`OTHER_BASE`](crate::StatusCodes::OTHER_BASE) so an errno can never collide with a named code; a failure the system gave no errno is `Unnumbered`, never an `Other` of a number no system gave. The native adapter maps an `io::Error` to one of these (`curios-native`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Failure {
    NotFound,
    PermissionDenied,
    AlreadyExists,
    /// A `socket_connect` was actively refused — no listener at the target host:port.
    ConnectionRefused,
    /// A non-blocking op could not make progress (`ErrorKind::WouldBlock`). Every handle a peer decides on is non-blocking from the moment the host mints it, so this is the failure a read or a write waits on: `/std/internal/Status` decodes it as `blocked`, on which a waiter waits on a watch of the handle and retries, instead of treating it as a real failure.
    WouldBlock,
    /// A TLS upgrade (`tls_start`/`tls_start_server`) or server-config build failed: an unparseable certificate/key, an invalid SNI, or a handshake that failed for a reason none of the three certificate failures below names. These are `rustls`'s own errors, not OS errnos, so none passes through the errno mapping.
    TlsError,
    /// A directory removal refused because the directory still has entries (`ErrorKind::DirectoryNotEmpty`).
    NotEmpty,
    /// A file operation applied to a directory (`ErrorKind::IsADirectory`).
    IsDirectory,
    /// A directory operation applied to something that is not one (`ErrorKind::NotADirectory`).
    NotDirectory,
    /// The peer reset the connection (`ErrorKind::ConnectionReset`).
    ConnectionReset,
    /// A write to a pipe or socket whose reader has gone (`ErrorKind::BrokenPipe`).
    BrokenPipe,
    /// A handle whose resource was let go of: by its close, a standard stream's included, by the end of the scope it was opened into, or by a connect that failed. The handle stays a value of the program and names nothing from then on.
    Closed,
    /// A write the handle took nothing of: a nonempty buffer handed, no byte taken and no error reported (`ErrorKind::WriteZero`).
    WroteNothing,
    /// A failure the system reported with no errno, of no kind named above.
    Unnumbered,
    /// A write the disk has no room for (`ErrorKind::StorageFull`).
    DiskFull,
    /// This process, or the whole system, holds as many descriptors as it may: `EMFILE` and `ENFILE`, for which `ErrorKind` has no stable name.
    TooManyFiles,
    /// An address another socket holds (`ErrorKind::AddrInUse`).
    AddressInUse,
    /// The other side did not answer in the time the system gives it (`ErrorKind::TimedOut`).
    TimedOut,
    /// The network is down, or has no way to the address: `ErrorKind::NetworkDown`, `ErrorKind::NetworkUnreachable` and `ErrorKind::HostUnreachable`, and `EAFNOSUPPORT`, which has no kind, for an IPv6 address on a machine that speaks none. One case, since Linux answers the last kind for a route this machine lacks as for a host that is down.
    Unreachable,
    /// A write to a disk that takes none (`ErrorKind::ReadOnlyFilesystem`).
    ReadOnlyDisk,
    /// A `dns_lookup` the resolver could not make, so whether anything has the name is not known. Mapped at that call site, since the resolver gives no errno.
    LookupFailed,
    /// The process has no controlling terminal, or a handle a terminal row was given is none. Mapped at those call sites, since the errnos that say it say something else of a FIFO or a serial port.
    NoTerminal,
    /// The peer's certificate is not valid at this time: it is over, or its time has not come, as the host's clock has it.
    CertificateNotCurrent,
    /// The peer's certificate is for another name than the one the upgrade was asked for.
    CertificateForAnother,
    /// No authority the host trusts vouches for the peer's certificate, or it is an authority's own, which is no server's.
    CertificateUntrusted,
    /// What a row was handed for its system holds a zero byte, which ends a C string: a path, a child's argument, its working directory or an entry of its environment, or a host to look up. Refused before the system is asked.
    ZeroByte,
    /// An entry of a child's environment whose name is empty or holds the `=` that ends one. Refused before the system is asked.
    UnnamedVariable,
    /// A serial device runs at another speed than the one asked, as the open reads it back.
    SpeedNotTaken,
    /// A serial device kept another frame or flow control than the one asked, as the open reads it back.
    FrameNotTaken,
    /// A directory to remove, named by `/` or by a path that ends in `.` or `..`, which is no name of its own. Refused before the system is asked.
    UnnamedDirectory,
    /// An address to listen at that is no address of this machine's. Mapped at that call site, since a connect answers the same errno where no port is free to connect from.
    AddressNotHere,
    /// What was asked for is held by somebody who shares it with nobody, or is a program that runs, which takes no write (`ErrorKind::ResourceBusy`, `ErrorKind::ExecutableFileBusy`).
    InUse,
    /// A move from one disk to another, which no system makes in one step (`ErrorKind::CrossesDevices`).
    OnAnotherDisk,
    /// A path, or one name of it, longer than the system or its disk takes (`ErrorKind::InvalidFilename`).
    NameTooLong,
    /// A path through more symbolic links than the system follows, as where one leads back to itself (`ELOOP`).
    LinksInACircle,
    /// Nothing of this machine's is free to connect from (`ErrorKind::AddrNotAvailable`): each port is taken by a connection to that address already, or the machine has no address of its family. A listener is told [`AddressNotHere`](Self::AddressNotHere) of the same errno, which is then said of the address it was given.
    NoAddressFree,
    /// The system will start no more threads or processes, for a limit met or for want of memory. Mapped where one is started, since of a stream the same errno says that it would have to wait.
    NoMoreProcesses,
    /// An otherwise-unrecognized failure, carrying the OS errno that produced it.
    Other(u32),
}

impl fmt::Display for Failure {
    /// The words `/std/Show` gives the `/std/Io/Error/Reason` it decodes into, so a line the runtime says of a failure reads as one the library says. `WouldBlock` decodes into no error, being what is waited on, and has words of its own.
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        formatter.write_str(match self {
            Failure::NotFound => "nothing is there",
            Failure::PermissionDenied => "permission denied",
            Failure::AlreadyExists => "something is there already",
            Failure::ConnectionRefused => "the connection was refused",
            Failure::WouldBlock => "it would have to wait",
            Failure::TlsError => "TLS failed",
            Failure::NotEmpty => "the directory is not empty",
            Failure::IsDirectory => "it is a directory",
            Failure::NotDirectory => "it is not a directory",
            Failure::ConnectionReset => "the connection was reset",
            Failure::BrokenPipe => "the reader has gone",
            Failure::Closed => "it is closed",
            Failure::WroteNothing => "nothing was taken, and the system did not say why",
            Failure::Unnumbered => "the system did not say why",
            Failure::DiskFull => "the disk is full",
            Failure::TooManyFiles => "too many files are open",
            Failure::AddressInUse => "the address is in use",
            Failure::TimedOut => "no answer came in time",
            Failure::Unreachable => "the network does not reach it",
            Failure::ReadOnlyDisk => "the disk is read-only",
            Failure::LookupFailed => "the name could not be looked up",
            Failure::NoTerminal => "there is no terminal",
            Failure::CertificateNotCurrent => "the certificate is not valid at this time",
            Failure::CertificateForAnother => "the certificate is for another name",
            Failure::CertificateUntrusted => "no known authority vouches for the certificate",
            Failure::ZeroByte => "what was handed over holds a zero byte, which no system takes",
            Failure::UnnamedVariable => "an environment variable's name is empty or holds `=`",
            Failure::SpeedNotTaken => "the device does not run at the speed asked for",
            Failure::FrameNotTaken => {
                "the device refuses the data bits, parity, stop bits or flow control"
            }
            Failure::UnnamedDirectory => "no directory is removed as `/`, `.` or `..`",
            Failure::AddressNotHere => "this machine has no such address",
            Failure::InUse => "something else is using it",
            Failure::OnAnotherDisk => "it is on another disk",
            Failure::NameTooLong => "the name is longer than the disk takes",
            Failure::LinksInACircle => "its links lead back to themselves",
            Failure::NoAddressFree => "this machine has no address and port free to connect from",
            Failure::NoMoreProcesses => "the system will start no more threads or processes",
            Failure::Other(errno) => return write!(formatter, "the system's error {errno}"),
        })
    }
}

/// Why the removal of a tree failed, and at which entry of it: a directory with all it holds is refused something beneath it as often as itself, and what failed is said of that and of nothing else.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TreeFailure {
    pub failure: Failure,
    /// The entry's path beneath the directory the row was handed, in the bytes its directories hold, so never an empty one. `None` where what failed is the path the row was handed.
    pub entry: Option<Box<[u8]>>,
}

/// A failure of the path the row was handed.
impl From<Failure> for TreeFailure {
    fn from(failure: Failure) -> Self {
        Self {
            failure,
            entry: None,
        }
    }
}

/// Why a host cannot answer a row that has no failure lane — memory it cannot find, entropy it cannot draw, a poll the system refuses. The call is refused, naming this, rather than answered with a value the host does not have; a row whose failures a guest handles has [`Failure`] instead.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Refusal(pub String);

/// What ended a wait between a program's turns ([`HostOps::wait`](super::HostOps::wait)).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Waited {
    /// A handle of those waited on is ready.
    Ready,
    /// The run was asked, from outside the program, to end: it ends as an exit with this code ends it, its releases run. A host says so once a run, and its waits after it are for handles alone, so what those releases wait on is waited for.
    Ending(u8),
}

/// A clock reading, as `clock_wall` and `clock_mono` answer it: whole seconds from the clock's origin, signed, and the nanoseconds past them, below 10⁹. A moment before the origin is its seconds below zero and the nanoseconds counting forward, as WASI's `system-clock` instant is: one nanosecond before is `{ secs: -1, nanos: 999_999_999 }`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ClockReading {
    pub secs: i64,
    pub nanos: u64,
}

/// A terminal's dimensions, as `tty_size` answers them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TtySize {
    pub cols: u64,
    pub rows: u64,
}

/// What `file_stat` found at a path, its kind one of the closed `FileKindCodes` codes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FileKind {
    File,
    Directory,
    /// A symbolic link whose target is missing; a link that resolves reports what it resolves to.
    Symlink,
    Other,
}

impl FileKind {
    /// The `FileKindCodes` code the guest decodes.
    pub fn code(self) -> u64 {
        match self {
            FileKind::File => FileKindCodes::FILE,
            FileKind::Directory => FileKindCodes::DIRECTORY,
            FileKind::Symlink => FileKindCodes::SYMLINK,
            FileKind::Other => FileKindCodes::OTHER,
        }
    }
}

/// What `file_stat` answers: the kind, the size in bytes, and the modification time as a [`ClockReading`] of the wall clock.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FileStat {
    pub kind: FileKind,
    pub size: u64,
    pub mtime_secs: i64,
    pub mtime_nanos: u64,
}

/// What `dir_list` answers of a directory: the directory, open, where another is in it, its names, sorted, and the positions among them of the directories, ascending.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Listing {
    pub handle: Option<Handle>,
    pub names: Vec<Box<[u8]>>,
    pub directories: Vec<u64>,
}

/// How a child ended: the exit code it returned, or the signal that ended it — never both, which is what `proc_wait`'s pair of fields cannot say by itself.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ChildExit {
    Code(u8),
    Signal(NonZeroU32),
}

/// A closed code: an enum whose variants are exactly the codes a wire `Nat` may carry for it. An operand of one decodes through [`from_code`](Self::from_code), and a code outside the table is a malformed argument, which the adapter refuses rather than reading as some nearby variant.
pub trait ClosedCode: Copy + PartialEq + 'static {
    /// Every variant with its code.
    const CODES: &'static [(Self, u64)];

    /// The variant `code` names, if any.
    fn from_code(code: u64) -> Option<Self> {
        Self::CODES
            .iter()
            .find(|(_, known)| *known == code)
            .map(|(variant, _)| *variant)
    }

    /// The code the variant crosses as.
    fn code(self) -> u64 {
        Self::CODES
            .iter()
            .find(|(variant, _)| *variant == self)
            .map(|(_, code)| *code)
            .expect("every variant has a code")
    }
}

/// The open mode of `file_open`, mirrored by `/std/File`'s `Mode` inductive, its tags `OpenModeCodes`'s.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Mode {
    Read,
    Write,
    Append,
    ReadWrite,
    Create,
    CreatePrivate,
}

impl ClosedCode for Mode {
    const CODES: &'static [(Self, u64)] = &[
        (Mode::Read, OpenModeCodes::READ),
        (Mode::Write, OpenModeCodes::WRITE),
        (Mode::Append, OpenModeCodes::APPEND),
        (Mode::ReadWrite, OpenModeCodes::READ_WRITE),
        (Mode::Create, OpenModeCodes::CREATE),
        (Mode::CreatePrivate, OpenModeCodes::CREATE_PRIVATE),
    ];
}

/// How `proc_spawn` wires one of a child's standard streams, its tags `StdioModeCodes`'s.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StdioMode {
    Inherit,
    Pipe,
    Null,
}

impl ClosedCode for StdioMode {
    const CODES: &'static [(Self, u64)] = &[
        (StdioMode::Inherit, StdioModeCodes::INHERIT),
        (StdioMode::Pipe, StdioModeCodes::PIPE),
        (StdioMode::Null, StdioModeCodes::NULL),
    ];
}

/// What `proc_spawn` answers: the child's handle, and the parent's end of each standard stream the call piped — `None` for one it did not.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ChildHandles {
    pub child: Handle,
    pub stdin: Option<Handle>,
    pub stdout: Option<Handle>,
    pub stderr: Option<Handle>,
}

/// What `proc_args` answers: the name the program was started under, and the arguments after it, each the bytes it arrived as. The name is a field of its own and no member of the list, so a host with no name to give has no reply to give either.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CommandLine {
    pub program: Box<[u8]>,
    pub arguments: Vec<Box<[u8]>>,
}

/// The parity `serial_open` frames a character with, its tags `SerialParityCodes`'s.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SerialParity {
    None,
    Even,
    Odd,
}

impl ClosedCode for SerialParity {
    const CODES: &'static [(Self, u64)] = &[
        (SerialParity::None, SerialParityCodes::NONE),
        (SerialParity::Even, SerialParityCodes::EVEN),
        (SerialParity::Odd, SerialParityCodes::ODD),
    ];
}

/// How `serial_open` paces the wire, its tags `SerialFlowCodes`'s.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SerialFlow {
    None,
    Hardware,
}

impl ClosedCode for SerialFlow {
    const CODES: &'static [(Self, u64)] = &[
        (SerialFlow::None, SerialFlowCodes::NONE),
        (SerialFlow::Hardware, SerialFlowCodes::HARDWARE),
    ];
}

/// What `serial_control` does to a port, its tags `SerialOpCodes`'s.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SerialOp {
    Dtr,
    Rts,
    DiscardInput,
}

impl ClosedCode for SerialOp {
    const CODES: &'static [(Self, u64)] = &[
        (SerialOp::Dtr, SerialOpCodes::DTR),
        (SerialOp::Rts, SerialOpCodes::RTS),
        (SerialOp::DiscardInput, SerialOpCodes::DISCARD_INPUT),
    ];
}

/// How an embedder answers a program's own row that does not return: the code the instance ends with, which the native adapter carries out as its guest-exit trap. An answer that is one cannot return into the guest, because nothing but the trap is made of it. No row of the host's table answers one: its exit is asked ([`ExitAsked`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Termination(pub u8);

/// An exit asked of the run: the code it ends with where the program next waits, past the cancel of what it waits in, which runs the releases of every scope still open. The call returns, and the first code asked stands.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ExitAsked(pub u8);
