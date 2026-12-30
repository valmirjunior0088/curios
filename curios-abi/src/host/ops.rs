//! The single authored table of the host's operations, and what `curios-abi` derives from it.
//!
//! `for_each_host_op!` is the one place a host operation is written. A row is the operation's [`HostOp`] variant and its Rust signature — `HandleRead: fn handle_read(h: Handle, n: u64) -> Result<Option<Box<[u8]>>, Failure>` — then a brace group of what its types cannot say: `module`, the `/std` module that declares it, and `yields`, the label a lone value crosses under beside a status, which a row states exactly where its reply has one, since the reply's type takes the label or takes none ([`WireReply::Label`]). The types say the rest, and they are all a call is held to: no row asks of its operands what their types do not state. Each operand's type states the wire type it arrives as, the reply's payload the slots a success fills, and the reply's own shape what crosses beside them — [`WireOperand`], [`WirePayload`](super::WirePayload) and [`WireReply`] — so the table spells no second description of a type, and a row whose type has no crossing does not compile.
//!
//! **Every row shares four clauses beside its own.** A host that has no such operation, as a page has no filesystem, answers `PermissionDenied` ahead of the other three, whatever it is handed, and refuses the call where the reply holds no failure. A handle closed — by its close, a standard stream's included, or by a connect that failed and let its socket go — fails `Closed`, and one of another host, or a resource of a kind that cannot do the operation at all, fails `NotFound`, each leaving every resource as it was; a stream used in a direction it is not open for — reading `stdout` or `stderr`, writing `stdin`, or a file against its open mode — fails with `EBADF` through the errno lane, on every host. Every operand is copied in and every reply copied out, so no host keeps a reference to guest memory across a call. An operand that is no value of its type is refused by the host's adapter. A reply is lowered from its own type, which is what makes it a value of the row's wire types, and nothing checks it further: what a row's rustdoc promises beyond its types is its host's to keep, and the hosts' own tests hold them to it.
//!
//! The table is an exported X-macro: invoked with the name of a callback macro, it applies that callback to every row. `curios-abi` applies one, generating the [`HostOp`] enum, the roster its accessors read, the [`HostOps`] trait and [`HostFront`], a host that stands in front of another and answers the rows it writes; `curios-native` applies its own to bind every import to its method, so the bindings are read off the table too. A callback matches the row grammar and passes each type through untouched — none maps a type to anything — which keeps the table's vocabulary the type system's rather than a macro's.
//!
//! Every row returns. `proc_exit`'s reply is an [`ExitAsked`], which crosses nothing back: the run keeps its code and ends with it where the program next waits, past the cancel of what it waits in, so a host never ends the instance in the middle of a call.
//!
//! A row whose reply is a [`Later`] is answered later: the host's method hands back the reply to come, which the host files ([`HostOps::later`]) while the call suspends on it. It crosses as the reply inside does, since every row that returns carries the lane a call answered later travels in, so the table states only that the host's answer takes its time. Every row on what a path names in the file system is one, and so are `dns_lookup` and `serial_drain`: each is a blocking call run off the host's thread, since nothing says ahead of it whether it will wait. `proc_spawn` is one for what the disk is asked ahead of a child's start.
//!
//! **A row is a `foreign` declaration of the standard library.** `module` names the `/std` module that declares it, by the host's own method name, so `handle_read` in `internal/Handle` is `/std/internal/Handle/handle_read` ([`HostOp::declared`]): the name a program imports, and the name a host answers. It is a clause of the row rather than a lookup beside the table, so a new row cannot go without one, and `curios-prelude`'s `the_library_declares_every_row_a_host_answers` holds the library's declarations to the table, by name and by signature, in both directions. No program names a row any other way: what a term carries is the declaration ([`ForeignFunction`](super::ForeignFunction)), as it carries a package's.

use {
    super::{
        Answered, ChildExit, ChildHandles, ClockReading, CommandLine, Ended, ExitAsked, Failure,
        FileStat, Handle, Later, Listing, Mode, Refusal, RowReply, SerialFlow, SerialOp,
        SerialParity, Settled, StdioMode, TreeFailure, TtySize, Waited, WireOperand, WireReply,
        WireSignature,
    },
    std::sync::LazyLock,
};

/// The one authored table of the host's operations. Invoked with the name of a callback macro (`for_each_host_op!(my_callback)`), it applies that callback to the whole table, so every projection comes off this single source. Each row is `Variant: fn method(param: Type, …) -> Reply { module: path, yields: label }`, `yields` there where the reply's type takes a label: the variant is the row's [`HostOp`], the method name the [`HostOps`] method and the label `module` declares the row by, and the brace group holds what the types cannot say.
///
/// Exported so `curios-native` can generate its bindings from the rows it binds, and hidden because nothing else should read the table as tokens: every other consumer reads [`HostOp`] and [`HostOps`]. A callback must have in scope every type it expands, since the rows expand where the callback does.
#[doc(hidden)]
#[macro_export]
macro_rules! for_each_host_op {
    ($callback:ident) => {
        $callback! {
            /// Read up to `n` bytes from `h`: a success with between one and `n` bytes, or with none and no I/O at all when `n` is `0`; the end of the stream once it has ended; or a failure. A handle a peer decides on — a socket, a pipe to a child, standard input — answers `WouldBlock` rather than waiting, and what reads it waits on a watch of it; a regular file's is answered later, where the bytes are not in memory already, and one that is cut has taken nothing. A TLS stream ends only where its peer sent the closure alert: one closed without it fails with `TlsError`, since what arrived cannot be told from a stream cut short. The native host reads at most 64 KiB in one call, whatever `n` asks. Reading `stdout` or `stderr` fails with `EBADF`, as reading any descriptor opened only to write does.
            HandleRead: fn handle_read(h: Handle, n: u64) -> Answered<Result<Option<Box<[u8]>>, Failure>> { module: internal/Handle, yields: bytes }

            /// Take the whole of `b` into what the host holds of `h`'s writes, and hand on as much of what it holds as `h` takes now: a success once all of `b` is held and the host holds nothing more of `h`'s writes, `WouldBlock` once all of `b` is held and the host still holds some, a TLS stream's pending records included, and a failure otherwise; an empty `b` takes nothing, and answers the same of what is held already. `WouldBlock` is never a write to send again: what is held is `handle_flush`'s to hand on, a watch of the handle for writing ready meanwhile. What is held is handed on in the order it was written, by this write and by every later `handle_write`, `handle_flush` and `handle_finish` of `h`, so no message is ever cut by what a peer has not yet taken, and `handle_close` discards it. A failure met while handing on is answered by the row that meets it, and what was held is dropped. The contract is every handle's, the standard streams included. A regular file's is answered later, a standard output or error that is one included, once the whole of `b` is written, which it is whether or not anybody reads the reply and which a cut of it waits for, so the host never holds any of a file's writes. An interruption before any progress is retried rather than reported; a descriptor that accepts nothing and reports no error fails with the errno-less `Other(0)`; and a host that cannot hold `b` beside what it holds fails having taken nothing. Writing `stdin` fails with `EBADF`.
            HandleWrite: fn handle_write(h: Handle, b: Box<[u8]>) -> Answered<Result<(), Failure>> { module: internal/Handle }

            /// Hand on what the host still holds of `h`'s writes: `Ok` once it holds none, a TLS stream's pending records included, and `WouldBlock` until then, a watch of the handle for writing ready meanwhile. A failure met on the way is answered here, and what was held is dropped. It promises the host's own buffers are empty, not that a peer has received the bytes or a disk has stored them. `NotFound` for an unknown handle and for a kind no write reaches, as a listener, a watch or a deadline; standard input holds none of its own and answers `Ok`.
            HandleFlush: fn handle_flush(h: Handle) -> Result<(), Failure> { module: internal/Handle }

            /// End `h`'s sending half and leave its receiving half as it is: the peer reads the end of the stream, and `h` still reads what the peer sends. What the host still holds of `h`'s writes is handed on first, as `handle_flush` hands it on, answering `WouldBlock` until it is. A connected socket then shuts down its write side. A TLS stream makes its handshake where it has not, and sends its closure alert first — queued once, answering `WouldBlock` until `rustls` holds none of it, a watch of the handle for writing ready meanwhile — and shuts the socket's write side down after. Standard output and standard error read nothing, so each is ended by being closed, as `handle_close` closes it, and answers `Closed` from then on; where the system will not let go of it, the failure is answered and the stream is as it was. One that is a regular file is answered later, as its close is. It is how a stream tells its peer it has finished before `handle_close`, which tells it nothing and resets a connection that holds unread bytes. `NotFound` for an unknown handle and for a kind with no sending half of its own to end: standard input, a file, a listener, a pipe to a child, a serial port.
            HandleFinish: fn handle_finish(h: Handle) -> Answered<Result<(), Failure>> { module: internal/Handle }

            /// Open the file at `path` in `mode`, answered later, since the disk or whoever serves it may take its time, succeeding with its handle. A file another process holds a lease on is opened once it has given it up. What a regular file or a directory is asked is answered later too, one operation at a time in the order they are asked; anything else — a FIFO, a device — is opened without waiting for a peer and served as a stream is, a read or a write that cannot progress answering `WouldBlock`. A FIFO opened to read reads nothing, rather than its end, until a writer has opened it; one opened to write with no reader fails with `ENXIO` through the errno lane, as the system reports it. `/dev/tty`, opened by a process with no controlling terminal, fails `NoTerminal`.
            FileOpen: fn file_open(path: Box<[u8]>, mode: Mode) -> Later<Result<Handle, Failure>> { module: internal/Handle, yields: handle }

            /// Look up `host`:`port`, answered later: every address the resolver found, none included, in the order to try them, IPv6 and IPv4 in turn from the one it puts first, each an opaque blob in the host's private encoding, which the guest only hands back to `socket_open`/`socket_connect`/`socket_listen`. The blocking resolution runs off the host's thread, and the call suspends while it does. A name the resolver finds nothing for, no such name or no address, is `NotFound`; a lookup the resolver could not make, one that could not be reached among them, is `LookupFailed`; and one that failed otherwise is the errno the system gave, or `Unnumbered` where it gave none. A `host` that is not UTF-8 names nothing a resolver can find and is `NotFound`, one that holds a NUL is `ZeroByte`, and a `port` past 65535 is `EINVAL`, each before any lookup starts.
            DnsLookup: fn dns_lookup(host: Box<[u8]>, port: u64) -> Later<Result<Vec<Box<[u8]>>, Failure>> { module: tcp/resolve, yields: addresses }

            /// Create an unconnected, non-blocking socket for the address family encoded in `addr`, with `TCP_NODELAY` set, so each write is sent as it is made, succeeding with its handle; `socket_connect` is what makes it a stream.
            SocketOpen: fn socket_open(addr: Box<[u8]>) -> Result<Handle, Failure> { module: tcp/Socket, yields: handle }

            /// Start connecting socket `h` to the resolved address `addr`. `Ok` when the kernel completed it at once, on which the handle is an ordinary byte stream `handle_read`/`handle_write`/`handle_close` serve; `WouldBlock` while it is under way, on which a watch of `h` for writing is ready once it has settled and `socket_finish_connect` reads the outcome; a refusal otherwise, on which the socket drops.
            SocketConnect: fn socket_connect(h: Handle, addr: Box<[u8]>) -> Result<(), Failure> { module: tcp/Socket }

            /// Complete a `socket_connect` that answered `WouldBlock`, once a watch of `h` for writing is ready. `Ok` re-files `h` as a connected byte stream; a refusal or other failure reports its status and drops the socket; `WouldBlock` while the connect is still pending. `Ok` on a connect that never went pending.
            SocketFinishConnect: fn socket_finish_connect(h: Handle) -> Result<(), Failure> { module: tcp/Socket }

            /// A listener at the local address `addr`, succeeding with its handle: a non-blocking socket of the address's family with `SO_REUSEADDR` set, so a restart does not wait out the previous socket, and `TCP_NODELAY`, which what it accepts takes from it, bound to `addr` and listening with an accept queue the host chooses. `AddressNotHere` where `addr` is no address of this machine's, an IPv6 one among them where it speaks none. Whichever step fails is the row's failure, and it leaves no socket behind.
            SocketListen: fn socket_listen(addr: Box<[u8]>) -> Result<Handle, Failure> { module: tcp/Listener, yields: handle }

            /// Pull the next connection from listener `h`, past each one lost before it was taken: `WouldBlock` when none is pending, else a success with its handle, a non-blocking byte stream like a connected socket.
            SocketAccept: fn socket_accept(h: Handle) -> Result<Handle, Failure> { module: tcp/Listener, yields: handle }

            /// Upgrade connected socket `h` to a TLS client stream in place. `sni` is the server name to present and verify against. The handshake is driven by the reads and writes that follow, each answering `WouldBlock` while it waits on the peer; a certificate refused, as what is wrong with it, and a failed protocol, as `TlsError`, surface from the read or write that discovers them, with the handle still filed for `handle_close`. An upgrade that cannot start — an invalid server name among its reasons — fails `TlsError` and leaves the socket connected.
            TlsStart: fn tls_start(h: Handle, sni: Box<[u8]>) -> Result<(), Failure> { module: tcp/Socket }

            /// Build an opaque server-side TLS configuration from a PEM certificate chain and private key, succeeding with a handle that `tls_start_server` takes for each connection and `handle_close` lets go of.
            TlsServerConfig: fn tls_server_config(cert: Box<[u8]>, key: Box<[u8]>) -> Result<Handle, Failure> { module: tcp/Listener, yields: handle }

            /// Upgrade accepted socket `h` to a TLS server stream in place using configuration handle `cfg`; the handshake is driven by the reads and writes that follow, as `tls_start`'s is. The configuration stays filed for the next connection, and an upgrade that cannot start leaves the socket connected.
            TlsStartServer: fn tls_start_server(h: Handle, cfg: Handle) -> Result<(), Failure> { module: tcp/Listener }

            /// A handle that is ready once `h` is ready to read where `readable` asks, to write where `writable` asks, or has failed or hung up: what a description suspends on to wait for a stream. A watch of a handle that names nothing a wait can watch — closed, say — is ready at once, so its waiter wakes into the call that says why. Closing the watch leaves `h` as it is.
            HandleWatch: fn handle_watch(h: Handle, readable: bool, writable: bool) -> Handle { module: internal/Handle }

            /// The positions in `on` of the handles that are ready now, without waiting: each once, in ascending order, the first handle's zero, and none for a handle that is not ready, so the reply states no count for a reader to hold it to. A watch is ready as its handle is, a deadline once the monotonic clock has reached it, and any other handle at once, since nothing would hold a wait on it. While the run is asked to end and has not waited since, none is, and an accept, a read, a write and a flush answer `WouldBlock`, the last two having handed on what they could, so that each branch of a program comes to wait and the run is told.
            HandleReady: fn handle_ready(on: Vec<Handle>) -> Vec<u64> { module: internal/Handle }

            /// Close `h`, discarding what the host still holds of its writes, so a close never waits on the wire. A regular file's is answered later, a standard stream's that is one included, since its disk may be asked as it closes, and may have writes to take back. Closing an unknown handle is a no-op. A standard stream closes too: the process lets go of it, so the reader of an output reads its end, and the writer of an input meets a broken pipe, once nothing else holds the stream — a child that inherited it holds it until it ends — while its descriptor is kept by the null device, so nothing opened later is read or written through that number, and a child started afterwards inherits the null device. Where the system refuses the null device the process holds the stream until it exits, which this row, answering nothing, does not say. The standard handle then names nothing, as any closed handle does.
            HandleClose: fn handle_close(h: Handle) -> Answered<()> { module: internal/Handle }

            /// Read the wall clock: seconds since the Unix epoch, signed, and the nanoseconds past them, a moment before 1970 as itself. A host whose clock reads past a signed 64-bit count of seconds refuses the call rather than answer another reading.
            ClockWall: fn clock_wall() -> Result<ClockReading, Refusal> { module: time/Timestamp }

            /// Read the monotonic clock: seconds since a fixed origin and the nanoseconds past them; only readings of one run compare. Whether a suspended machine's time counts is the host's. Refused, as `clock_wall` is, past a signed 64-bit count of seconds.
            ClockMono: fn clock_mono() -> Result<ClockReading, Refusal> { module: time/Instant }

            /// A handle that is ready once the monotonic clock `clock_mono` reads is at `secs` seconds and `nanos` nanoseconds or past them: what a description suspends on to wait until a deadline. Nanoseconds past a second carry into the seconds. A deadline already past is ready at once, and one past what the host's clock can hold is never ready.
            ClockDeadline: fn clock_deadline(secs: i64, nanos: u64) -> Handle { module: Io }

            /// Tell the host whether a scope has a release pending: `true` as one is deferred to a scope that has none, and `false` once the last it has has run, or was dropped where it waited, as often as either happens. A program is asked to end from outside, at its next [`HostOps::wait`], only while it has one pending; one that has none is ended as whatever runs the host ends a process.
            ReleasesPending: fn releases_pending(pending: bool) -> () { module: Io }

            /// Sixty-four random bits, as the number they spell: a reply of one size, so no count is asked that a host could answer short of. A host that cannot find the entropy for them refuses the call, naming why.
            RandWord: fn rand_word() -> Result<u64, Refusal> { module: rand }

            /// The name the program was started under, and the arguments after it, each an opaque byte string. A host that runs a program under no name, or with no arguments it could call the program's, refuses the call, naming why, rather than answer a name or a list a program would read as a fact.
            ProcArgs: fn proc_args() -> Result<CommandLine, Refusal> { module: Proc }

            /// Look up the environment variable `name`: its value, possibly empty, or its absence. A name that is empty or holds `=` or NUL names no variable, and is absent.
            ProcEnv: fn proc_env(name: Box<[u8]>) -> Option<Box<[u8]>> { module: Proc }

            /// Ask the run to end with `code`, the status every host hands its parent whole. The call returns: the run keeps the first code asked, and where the program next waits, that suspension's cancel is run to its end and the run ends with the code, neither the native host nor the browser ending the embedding process.
            ProcExit: fn proc_exit(code: u8) -> ExitAsked { module: Proc }

            /// Take terminal `h`: record `leave`, the bytes that undo what the program will set on it, then put it in raw mode — no canonical mode, no echo, no output post-processing, `VMIN` 1, `VTIME` 0 — but for the keys that interrupt and quit, which stay the system's: they end the program as they end any, and discard nothing it wrote or was sent. The key that suspends is a key. What the program's first take of a terminal finds its settings as is what it is given back with, whatever a later take finds, so neither raw settings nor what a program it was lent to left stand for them. The `leave` of a handle taken again replaces the one before. `NoTerminal` is how a program learns `h` is none. Where the system gives the native host no thread or no pipe to hear a terminating signal by, the take fails with that refusal, the terminal as it was, since a signal would then leave it raw.
            TtyTake: fn tty_take(h: Handle, leave: Box<[u8]>) -> Result<(), Failure> { module: Tty }

            /// Give terminal `h` back: hand on what the host still holds of `h`'s writes, write the `leave` its take recorded, and then, where no other handle still holds the terminal taken, drop what it sent and nobody read and restore the settings the program first found it with. They are restored whatever became of the bytes, whose failure is then the answer: `TimedOut` where the terminal did not take them in the tenth of a second the native host gives it, what was left of them dropped. A terminal not taken has nothing to give back. The native host gives back every terminal still taken when it is dropped, so a trap or an `exit` leaves each as the program found it.
            TtyGive: fn tty_give(h: Handle) -> Result<(), Failure> { module: Tty }

            /// The terminal's dimensions (`TIOCGWINSZ`): a success with its `cols` and `rows`, and `NoTerminal` where `h` is none.
            TtySize: fn tty_size(h: Handle) -> Result<TtySize, Failure> { module: Tty }

            /// Open the serial device at `path`, answered later, since the disk its path lies on and its driver may each take their time: read-write, no controlling terminal and non-blocking, then raw termios with `CLOCAL` and `CREAD`, no input mode at all, `baud` as the speed (from 1 through 4294967295), and the frame `data_bits` (7 or 8), `parity` (a `SerialParityCodes` tag), `stop_bits` (1 or 2) and `flow` (a `SerialFlowCodes` tag). With no input mode set, whatever the port's last user left behind, the system sends no flow-control characters of its own, a character that fails its parity check arrives as it was received, and a break arrives as a zero byte. No exclusive hold is taken, so whether another open of the same device is refused is the device's to say, and one another program holds exclusively is refused as `InUse`. A success is a non-blocking byte stream `handle_read`, `handle_write`, `handle_watch` and `handle_close` serve as they serve a pipe to a child, except that closing it discards what it accepted and has not sent, so the close never waits on the wire; `serial_drain` is the wait. A setting outside those ranges answers `EINVAL` through the errno lane without opening, and a path that names no terminal, as every serial device is one, `NoTerminal`. The frame and the speed are read back once set, after the open: a device that took another frame or flow control answers `FrameNotTaken`, and one that runs further from the speed than a fiftieth of it `SpeedNotTaken`: on macOS a speed outside the driver's table is set by `IOSSIOSPEED`, and on Linux a speed the device cannot do is told where its driver reports having replaced it, as some do not. Opening asserts DTR whatever the program wants, so a board that resets on DTR resets on open — a program that cares discards the boot noise afterwards.
            SerialOpen: fn serial_open(path: Box<[u8]>, baud: u64, data_bits: u64, parity: SerialParity, stop_bits: u64, flow: SerialFlow) -> Later<Result<Handle, Failure>> { module: Serial, yields: handle }

            /// Drive serial port `h`: `op` is a `SerialOpCodes` tag — `DTR` or `RTS` set to the level `on`, or `DISCARD_INPUT`, which drops what the device sent and the program has not read (`on` ignored). A handle that is not a serial port — a standard stream, a file, a pipe, a socket — is `NotFound`. Break and the four status lines are deliberately absent until a program needs them.
            SerialControl: fn serial_control(h: Handle, op: SerialOp, on: bool) -> Result<(), Failure> { module: Serial }

            /// Wait for serial port `h` to send what it has accepted, answered later: `Ok` once the output has left the system, and the failure of a port that can no longer send it. The wait runs off the host's thread, and the call suspends while it does; a call cut meanwhile is over at once and abandons the wait without stopping it or the output, so what the wait holds, a thread and a copy of the descriptor on the native host, is held until the output has left or the port closes. Closing the port discards what is unsent, which ends a wait under way. `NotFound` for a handle that is not a serial port.
            SerialDrain: fn serial_drain(h: Handle) -> Later<Result<(), Failure>> { module: Serial }

            /// The serial devices the system has, each by a path `serial_open` takes, sorted so two listings agree; none is the empty list. On Linux, every terminal with a device behind it whose port the driver found, by its `/dev/serial/by-id` name where the system keeps one that can be read — a name that says what the device is and outlives the order it was plugged in — and by its node otherwise, as an onboard port is; on macOS, the callout devices, `/dev/cu.*`.
            SerialList: fn serial_list() -> Result<Vec<Box<[u8]>>, Failure> { module: Serial, yields: paths }

            /// What is at `path`, following symbolic links. `kind` is a `FileKindCodes` tag, `size` the size in bytes, and `mtime_secs` and `mtime_nanos` the modification time as `clock_wall` reads the clock, a moment before 1970 as itself. A dangling link reports the `SYMLINK` kind with what the link itself holds. A time a signed 64-bit count of seconds cannot carry fails with `EOVERFLOW`, as `stat(2)` does, and a platform that keeps no modification time fails as it reports.
            FileStat: fn file_stat(path: Box<[u8]>) -> Later<Result<FileStat, Failure>> { module: fs }

            /// What is at `path` itself, as `file_stat` answers but never following a symbolic link: a link is the `SYMLINK` kind with what the link holds, as `lstat(2)` reports it, so a walk of a tree can list a link without descending through it.
            FileLinkStat: fn file_link_stat(path: Box<[u8]>) -> Later<Result<FileStat, Failure>> { module: fs }

            /// Remove the file at `path`. `IsDirectory` on a directory.
            FileRemove: fn file_remove(path: Box<[u8]>) -> Later<Result<(), Failure>> { module: fs }

            /// Rename `from` to `to`, file or directory, replacing an existing `to` as `rename(2)` does.
            FileRename: fn file_rename(from: Box<[u8]>, to: Box<[u8]>) -> Later<Result<(), Failure>> { module: fs }

            /// Open the directory at `name`, or the one of that name in the directory `from` holds where there is one, and read it: a success with its names, as the bytes the directory holds — no `.` or `..`, sorted so two listings agree — and the positions among them of the directories, ascending, the first name's zero, and a handle of it where there is one, which they are opened from. One opened from another is `NotDirectory` where a symbolic link is there, as where a file is, so a name another process exchanges for a link once it was listed leads nowhere. A `name` that can be no entry's, an empty one, `.`, `..` or one with a slash in it, is `NotFound` there. A name whose kind the system will not tell is answered as a directory's, and opening it says why. A directory answered with a handle stays open until `handle_close`, and its handle is `from` to this row and nothing to any other.
            DirList: fn dir_list(from: Option<Handle>, name: Box<[u8]>) -> Later<Result<Listing, Failure>> { module: fs }

            /// Create the directory at `path`, its owner's alone where `private`, as a temporary directory is, and with every permission the umask leaves otherwise; its parent must exist. `AlreadyExists` when anything is there.
            DirCreate: fn dir_create(path: Box<[u8]>, private: bool) -> Later<Result<(), Failure>> { module: fs }

            /// Remove the empty directory at `path`; or, where `whole`, what is at `path`: a directory with everything it holds, each entry removed from the directory it was found in, and a file or a symbolic link as itself, so nothing a link names is removed. `UnnamedDirectory` where the last name of `path` is `.` or `..`, or where it has none, being the root. `NotEmpty` when it has entries and is not removed whole, and `NotDirectory` on a file or a link that is not, or that is written with a slash at its end. A directory the system says cannot go whatever it holds, since its own directory may not be written or a disk is mounted on it, is refused before any of it is removed. The first failure ends the removal, what was removed before it staying so, and one met at an entry beneath `path` crosses that entry, by its path beneath `path`; an entry another process removed meanwhile is gone, which is what was asked.
            DirRemove: fn dir_remove(path: Box<[u8]>, whole: bool) -> Later<Result<(), TreeFailure>> { module: fs }

            /// The process's working directory, as bytes. A browser has no such directory, so its host denies it.
            ProcCwd: fn proc_cwd() -> Result<Box<[u8]>, Failure> { module: Proc, yields: path }

            /// Start the program `argv[0]` with the arguments after it — `execve`'s own shape — in `cwd`, the parent's where it is `None`, and with `env`'s `NAME=VALUE` entries laid over the inherited environment, each standard stream wired by its `StdioModeCodes` tag. It is answered later, since the disk its directory and its program lie on may take its time, and the child is started as the call reads its reply, so one that is cut has started nothing. A directory that is given is the one the child starts in or the call's failure, an empty path among them, which names no directory and fails as the system fails it. A success is the child's handle, which becomes `READ`-ready when the child exits, which is when `proc_wait` answers, beside the parent's end of each stream the call piped: a non-blocking handle `handle_read`, `handle_write`, `handle_watch` and `handle_close` serve, and no handle for a stream that was not piped. Closing the child leaves its streams filed. A NUL in any argument, the working directory or an environment entry is `ZeroByte`, an entry with no name before its `=` is `UnnamedVariable`, and an empty `argv` is `EINVAL`, each without starting anything.
            ProcSpawn: fn proc_spawn(argv: Vec<Box<[u8]>>, cwd: Option<Box<[u8]>>, env: Vec<Box<[u8]>>, stdin: StdioMode, stdout: StdioMode, stderr: StdioMode) -> Later<Result<ChildHandles, Failure>> { module: Proc/Child }

            /// How `child` ended, once its handle is readable: a success with `code` and `signal`, `signal` nonzero when a signal ended it and `code` the exit code otherwise, the byte a parent is handed. `WouldBlock` while it still runs. An answer consumes the handle, and so does an end the host could not observe, which fails with the errno that kept it from knowing.
            ProcWait: fn proc_wait(child: Handle) -> Result<ChildExit, Failure> { module: Proc/Child }

            /// Send `child` `SIGKILL` if it still runs; `proc_wait` then reports the signal. A child whose end is already recorded is not signaled and answers `Ok`, since the host may have reaped its pid and the system handed it on.
            ProcKill: fn proc_kill(child: Handle) -> Result<(), Failure> { module: Proc/Child }
        }
    };
}

/// What a row's `yields` clause hands its reply: the label written, and nothing where the row has no clause. The reply's type takes one or the other ([`WireReply::Label`]).
macro_rules! yields_label {
    () => {
        ()
    };
    ($yields:ident) => {
        stringify!($yields)
    };
}

/// Project the table to the [`HostOp`] enum, the roster its accessors read, the typed host interface, and the host that stands in front of another.
macro_rules! declare_host_rows {
    ($(
        $(#[doc = $doc:literal])*
        $variant:ident: fn $name:ident($($p:ident: $t:ty),* $(,)?) -> $r:ty {
            module: $($module:ident)/+ $(,)?
            $(yields: $yields:ident $(,)?)?
        }
    )*) => {
        /// A host operation, one variant per row of the table, named as the row names it: the variant is the method name in CamelCase, and `a_variant_is_its_method_name_in_camel_case` holds the two spellings together.
        ///
        /// **No program carries one.** A program reaches a row through the `foreign` declaration of `/std` that states it, and what its terms carry is that declaration. A variant is how a host's side names a row: what [`HostOps`] implements, what an adapter admits a call's operands against, and what a test scripts a reply for.
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
        pub enum HostOp {
            $($(#[doc = $doc])* $variant,)*
        }

        impl HostOp {
            /// Every row, in the table's order.
            pub const ALL: &[HostOp] = &[$(HostOp::$variant),*];
        }

        /// Every row, in the table's order, indexed by [`HostOp`]'s discriminant.
        fn roster() -> &'static [Row] {
            static ROWS: LazyLock<Vec<Row>> = LazyLock::new(|| {
                vec![$(
                    Row {
                        name: stringify!($name),
                        module: concat!($(stringify!($module), "/"),+),
                        signature: WireSignature {
                            params: vec![$(<$t as WireOperand>::WIRE),*],
                            returns: <<$r as RowReply>::Reply as WireReply>::shape()
                                .returns(yields_label!($($yields)?)),
                        },
                    },
                )*]
            });

            &ROWS
        }

        /// The host's side of its rows: one method per row, typed as the row is written. Operands arrive owned, so a host may keep a buffer without copying it; a reply is its row's outcome, which the adapter encodes. One shared `Arc<H>` backs every import closure, so methods take `&self` and implementations synchronize internally. Implemented by `OsHost` over real OS resources and by `MockHost` over scripted in-memory ones.
        pub trait HostOps {
            $($(#[doc = $doc])* fn $name(&self, $($p: $t),*) -> $r;)*

            /// Wait until a handle of `on` is ready, as `handle_ready` would report it, or the run is asked to end — at once where either already is, and never before: a sleep the system ends early is slept again. No program calls it: a program suspends on `on`, and the host's loop waits here before advancing it, so the rest it advances finds what it waited for; once a program has returned, its run waits here for a standard stream to take what is still held of its writes. A system that refuses the wait refuses the run, naming why. `on` is never empty, which is a program waiting on nothing the host holds, and the loop's to report.
            fn wait(&self, on: Vec<Handle>) -> Result<Waited, Refusal>;

            /// File `reply`, one that comes later, looked at once here: what it settled with where that is at once, or else the handle it is filed under, which is ready once it has come. No program calls it, nor [`settled`](HostOps::settled): the run's adapter for a row files what the row's answerer hands it, the call suspends on the handle, and the call that asks again finds here how it is over.
            fn later(&self, reply: Later<Settled>) -> Result<Settled, Handle>;

            /// How the call whose reply is filed under `h` is over, which leaves it filed no longer, or `None` while it is not; `cut` where the call is cut by this asking. A cut is over once what the call asked for has ended ([`Awaited`](super::Awaited)), and the handle is ready then, as it is once a reply has come. A handle that names no reply refuses a call that asks for one, and a cut of it finds nothing left to end.
            fn settled(&self, h: Handle, cut: bool) -> Result<Option<Ended>, Refusal>;
        }

        /// A host standing in front of another: every row is the one behind's unless the front writes its own, and so are the three methods no row names. A front is a [`HostOps`] by what it writes and what it leaves, so a host that reads a few rows of the conversation a program has with another states those rows and nothing else.
        pub trait HostFront {
            /// The host behind, which answers every row the front leaves.
            type Behind: HostOps;

            /// The host behind.
            fn behind(&self) -> &Self::Behind;

            $(
                $(#[doc = $doc])*
                fn $name(&self, $($p: $t),*) -> $r {
                    self.behind().$name($($p),*)
                }
            )*

            /// [`HostOps::wait`], as the host behind waits.
            fn wait(&self, on: Vec<Handle>) -> Result<Waited, Refusal> {
                self.behind().wait(on)
            }

            /// [`HostOps::later`], filed with the host behind.
            fn later(&self, reply: Later<Settled>) -> Result<Settled, Handle> {
                self.behind().later(reply)
            }

            /// [`HostOps::settled`], asked of the host behind.
            fn settled(&self, h: Handle, cut: bool) -> Result<Option<Ended>, Refusal> {
                self.behind().settled(h, cut)
            }
        }

        impl<F: HostFront> HostOps for F {
            $(
                fn $name(&self, $($p: $t),*) -> $r {
                    HostFront::$name(self, $($p),*)
                }
            )*

            fn wait(&self, on: Vec<Handle>) -> Result<Waited, Refusal> {
                HostFront::wait(self, on)
            }

            fn later(&self, reply: Later<Settled>) -> Result<Settled, Handle> {
                HostFront::later(self, reply)
            }

            fn settled(&self, h: Handle, cut: bool) -> Result<Option<Ended>, Refusal> {
                HostFront::settled(self, h, cut)
            }
        }
    };
}

for_each_host_op!(declare_host_rows);

/// One row as the table states it. Private: a caller names a row by its [`HostOp`] and reads it through that, so the table has no second spelling outside this module.
struct Row {
    name: &'static str,
    /// The `/std` module that declares the row, each segment closed by its slash.
    module: &'static str,
    signature: WireSignature,
}

impl HostOp {
    fn row(self) -> &'static Row {
        &roster()[self as usize]
    }

    /// The [`HostOps`] method that answers the row, which is the label the standard library declares it by.
    pub fn name(self) -> &'static str {
        self.row().name
    }

    /// The name the standard library declares the row by, which is the name a program imports it under: its module, then the host's own method name, so `handle_read` is one spelling in `/std/internal/Handle` and in every host.
    pub fn declared(self) -> String {
        format!("/std/{}{}", self.row().module, self.name())
    }

    /// The row's operands and results, as they cross.
    pub fn signature(self) -> &'static WireSignature {
        &self.row().signature
    }
}

/// Whether the host answers the row declared as `name`: one of this table's rows, which are the standard library's. Every host answers every row, denying what it cannot do, so this is one question whatever a program is linked for.
pub fn host_answers(name: &str) -> bool {
    HostOp::ALL.iter().any(|op| op.declared() == name)
}
