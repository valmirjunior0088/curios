use {
    super::{
        DiskFile, LastWrites, Running, SerialPort, Spawned, os_child, serial_devices, wake_joining,
    },
    crate::{
        CONTROLLING_TERMINAL, Direction, a_path, a_removal, a_variable, an_entry,
        failure_from_error, in_turns, left, lookup_address, serial_frame, serial_speed,
        start_failure, stream_failure, worked, worked_until,
    },
    curios_abi::{
        Answered, Awaited, ChildExit, ChildHandles, ClockReading, CommandLine, Ended, ExitAsked,
        Failure, FileKind, FileStat, Handle, HostOps, Later, Listing, Mode, Refusal, SerialFlow,
        SerialOp, SerialParity, Settled, StdioMode, Told, TreeFailure, TtySize, Waited,
    },
    dns_lookup::{AddrInfoHints, LookupErrorKind, SockType, getaddrinfo},
    rustix::{
        event::{
            FdSetElement, FdSetIter, PollFd, PollFlags, Timespec, fd_set_insert,
            fd_set_num_elements, poll, select,
        },
        fs::{Dev, fstat},
        pipe::PIPE_BUF,
        stdio::{dup2_stderr, dup2_stdin, dup2_stdout, stderr, stdin, stdout},
        termios::{
            Action, LocalModes, OptionalActions, QueueSelector, SpecialCodeIndex, Termios, isatty,
            tcflow, tcflush, tcgetattr, tcgetpgrp, tcgetwinsize, tcsetattr, ttyname,
        },
    },
    rustls::{
        CertificateError, ClientConfig, ClientConnection, ConnectionCommon, OtherError,
        RootCertStore, ServerConfig, ServerConnection, SideData, Stream, crypto::aws_lc_rs,
        pki_types::ServerName,
    },
    signal_hook::{
        consts::{SIGHUP, SIGINT, SIGQUIT, SIGTERM},
        flag,
        low_level::{emulate_default_handler, pipe},
    },
    socket2::{Domain, SockAddr, Socket, Type},
    std::{
        collections::{BTreeMap, HashMap, VecDeque},
        env, future,
        io::{BufRead, Read, Write},
        mem,
        ops::{Deref, DerefMut},
        os::{
            fd::{AsFd, AsRawFd, BorrowedFd, OwnedFd, RawFd},
            unix::{
                ffi::{OsStrExt, OsStringExt},
                fs::{DirBuilderExt, FileTypeExt, OpenOptionsExt},
            },
        },
        slice, str,
        sync::{
            Arc, LazyLock, Mutex, MutexGuard, OnceLock, PoisonError, TryLockError, Weak,
            atomic::{AtomicBool, AtomicUsize, Ordering},
        },
        task::{Context, Poll, Wake, Waker},
    },
    webpki_roots::TLS_SERVER_ROOTS,
};

/// The kind `file_type` is: a link where it is one, which only what is read off the link itself, `symlink_metadata`, can be.
fn kind_of(file_type: std::fs::FileType) -> FileKind {
    match () {
        () if file_type.is_symlink() => FileKind::Symlink,
        () if file_type.is_dir() => FileKind::Directory,
        () if file_type.is_file() => FileKind::File,
        () => FileKind::Other,
    }
}

/// What `file_stat` answers of `metadata`, read as `kind`: its size and its modification time as the wall clock reads it. A platform that keeps no modification time fails as it reports, and one a signed 64-bit count of seconds cannot carry fails as `stat(2)` does, with `EOVERFLOW`.
fn stat(kind: FileKind, metadata: &std::fs::Metadata) -> Result<FileStat, Failure> {
    let modified = metadata.modified().map_err(failure_from_error)?;
    let mtime = since_epoch(modified)
        .ok_or_else(|| Failure::Other(rustix::io::Errno::OVERFLOW.raw_os_error() as u32))?;

    Ok(FileStat {
        kind,
        size: metadata.len(),
        mtime_secs: mtime.secs,
        mtime_nanos: mtime.nanos,
    })
}

/// `t` as a reading of the clock whose origin is the Unix epoch: a moment before it is its seconds below zero and its nanoseconds counting forward, as a reading crosses the wire. None past what a signed 64-bit count of seconds holds, which no platform's `SystemTime` reaches.
fn since_epoch(t: std::time::SystemTime) -> Option<ClockReading> {
    match t.duration_since(std::time::UNIX_EPOCH) {
        Ok(after) => reading_after(after),
        Err(before) => {
            let before = before.duration();
            let borrowed = before.subsec_nanos() != 0;
            let secs = i64::try_from(before.as_secs()).ok()?;

            Some(ClockReading {
                secs: secs.checked_neg()?.checked_sub(i64::from(borrowed))?,
                nanos: match borrowed {
                    true => u64::from(1_000_000_000 - before.subsec_nanos()),
                    false => 0,
                },
            })
        }
    }
}

/// `after` as a reading so long past its clock's origin; none past a signed 64-bit count of seconds.
fn reading_after(after: std::time::Duration) -> Option<ClockReading> {
    Some(ClockReading {
        secs: i64::try_from(after.as_secs()).ok()?,
        nanos: u64::from(after.subsec_nanos()),
    })
}

/// Why a clock row answers nothing: a reading the wire's signed 64-bit seconds cannot carry.
fn past_the_wire(clock: &str) -> Refusal {
    Refusal(format!(
        "{clock} reads past what a signed 64-bit count of seconds holds"
    ))
}

/// The accept queue `socket_listen` asks for: as many connections as the system lets wait for a `socket_accept`, its `somaxconn`, which it holds any larger number to. A peer past them is told nothing, and its system asks again a second later at the soonest. A waiting connection costs its memory as it comes, so the queue is its machine's to bound, 4,096 on Linux and 128 on macOS where nobody set another. No more than 16 bits hold with their sign, which is how macOS keeps the number: a `somaxconn` set past that would come out negative there, and the listener hear nobody.
const ACCEPT_QUEUE: i32 = 32_767;

/// A stream socket for `address`: non-blocking from birth, so a connect, an accept, a read and a write on it answer `WouldBlock` rather than wait, and sending each write as it is made. Left to itself the system holds a small write back until the peer has acknowledged the one before, which a peer waiting for the rest puts off by forty milliseconds. What a listener accepts has what the listener was given.
fn stream_socket(address: std::net::SocketAddr) -> std::io::Result<Socket> {
    let socket = Socket::new(Domain::for_address(address), Type::STREAM, None)?;
    socket.set_nonblocking(true)?;
    socket.set_tcp_nodelay(true)?;

    Ok(socket)
}

/// The errors an accept on a listening stream socket answers for the connection it has taken off the queue, which was lost while it waited there, and not for the listener.
///
/// **What tells them is that a connection has left the queue**, so the next call answers another. An error that leaves the queue as it was would be met again at once and for ever: a full table of descriptors, or the refusal of a policy, `EPERM`, which Linux asks before it takes a connection.
///
/// [Linux's manual](https://man7.org/linux/man-pages/man2/accept.2.html) says an accept answers "already-pending network errors on the new socket", to be treated "like EAGAIN by retrying", and names the eight for TCP beside `ECONNABORTED`, "A connection has been aborted". `EOPNOTSUPP` it names for a listener that is no stream as well, which no listener here is. [macOS's](https://github.com/apple-oss-distributions/xnu/blob/main/bsd/man/man2/accept.2) names `ECONNABORTED` alone, "The connection to socket has been aborted".
const LOST_IN_THE_QUEUE: &[rustix::io::Errno] = &[
    rustix::io::Errno::CONNABORTED,
    #[cfg(target_os = "linux")]
    rustix::io::Errno::NETDOWN,
    #[cfg(target_os = "linux")]
    rustix::io::Errno::PROTO,
    #[cfg(target_os = "linux")]
    rustix::io::Errno::NOPROTOOPT,
    #[cfg(target_os = "linux")]
    rustix::io::Errno::HOSTDOWN,
    #[cfg(target_os = "linux")]
    rustix::io::Errno::NONET,
    #[cfg(target_os = "linux")]
    rustix::io::Errno::HOSTUNREACH,
    #[cfg(target_os = "linux")]
    rustix::io::Errno::OPNOTSUPP,
    #[cfg(target_os = "linux")]
    rustix::io::Errno::NETUNREACH,
];

/// The most one `handle_read` reads, whatever it is asked. A request is a count the guest names and the buffer a read fills is allocated before anything arrives, so an uncapped one would let a request for more memory than the host has abort the process; a larger request is answered with the prefix one read takes, which the row allows. 64 KiB is a pipe's buffer, and four of the largest TLS record.
const READ_MAX: u64 = 64 * 1024;

/// The shared client TLS configuration: a bundled `webpki-roots` trust-anchor set with certificate verification on, built once and `Arc`-cloned by every `tls_start`.
static CLIENT_CONFIG: LazyLock<Arc<ClientConfig>> = LazyLock::new(|| {
    let mut roots = RootCertStore::empty();

    roots.extend(TLS_SERVER_ROOTS.iter().cloned());

    client_config(roots)
});

/// A client TLS configuration that trusts `roots` and verifies every certificate. An explicit `aws_lc_rs` crypto provider is wired in so the config never depends on a process-global default provider being installed.
fn client_config(roots: RootCertStore) -> Arc<ClientConfig> {
    Arc::new(
        ClientConfig::builder_with_provider(Arc::new(aws_lc_rs::default_provider()))
            .with_safe_default_protocol_versions()
            .expect("aws-lc-rs supports the default protocol versions")
            .with_root_certificates(roots)
            .with_no_client_auth(),
    )
}

/// Upgrade the socket `io` names to a TLS client stream in place, as `tls_start` promises, under `config` and to a peer whose certificate must be for `server_name`.
fn start_client_tls(
    io: &Handle,
    config: Arc<ClientConfig>,
    server_name: ServerName<'static>,
) -> Result<(), Failure> {
    // The connection is built before the socket is taken, so failing to build it leaves the socket connected, as the row promises.
    let conn = match ClientConnection::new(config, server_name) {
        Ok(conn) => conn,
        Err(_) => return Err(Failure::TlsError),
    };

    found(io, |held| {
        let Some(OsResource::Connected(socket)) = &held.resource else {
            return Err(Failure::NotFound);
        };

        // The stream is filed with its handshake still to run: the socket is non-blocking, so the handshake is driven by the reads and writes that follow — `rustls`'s stream completes prior IO before each — and waits on a watch like any other progress. A certificate refused or a protocol failure surfaces from the read or write that discovers it.
        held.resource = Some(OsResource::ClientTls {
            conn: Box::new(conn),
            socket: Arc::clone(socket),
        });

        Ok(())
    })
}

/// What a non-stdio handle of [`OsHost`]'s names, tracking the BSD lifecycle with one concrete type per state: `file_open` files a `File`; `socket_open` mints an `Unconnected` socket, `socket_connect` turns it into a `Connected` one at once or into a `Connecting` one that `socket_finish_connect` settles (`socket_accept` mints a `Connected` one directly), and `socket_listen` mints a `Listener`. `tls_start` / `tls_start_server` upgrade a `Connected` socket in place to a `ClientTls` / `ServerTls` stream; `tls_server_config` files a host-owned `TlsConfig`; `serial_open` files a `Serial` port, and `file_open` a `Fifo` or a `Descriptor` where the path names no regular file or directory. `handle_read`/`handle_write` serve `File`, `Connected`, both TLS streams, a `Descriptor`, a `Fifo` and a `Serial` port alike; `handle_close` drops any kind, releasing its descriptor.
///
/// Every kind on which a peer decides — a socket in any state, an accepted stream, a pipe to a child, a FIFO or a device opened by path, a serial port — is filed non-blocking at the moment it is minted, so no row waits on a peer: a `handle_read`, `handle_write`, `socket_connect` or `socket_accept` that cannot progress answers `WouldBlock` and the host's wait between turns is the one place it sleeps. A regular file is a `File`, whose operations wait for the disk off the host's thread ([`DiskFile`]).
enum OsResource {
    File(Arc<DiskFile>),
    /// A reply that comes later, filed by `later` with the [`Nudge`] that wakes it: looked at again once woken, and kept once it has come until `settled` takes it.
    Later {
        reply: Awaited,
        nudge: Arc<Nudge>,
    },
    /// A bare owned descriptor — the end a child's piped output is read through, filed by `proc_spawn`, or a device opened by path, filed by `file_open`. Named by what it holds, as `File` and `Listener` are, and the one thing separating it from `File` is that it is non-blocking for real: whoever files one makes it so first, so a reader suspends on `WouldBlock` instead of blocking the run, while `handle_read`, `handle_write`, `handle_watch` and `handle_close` serve it as they serve a file.
    Descriptor(Arc<OwnedFd>),
    /// The end a child's piped input is written through, filed by `proc_spawn` and served as a `Descriptor` is, beside the child, let go of once the program closed it: a wait to write it is a wait for that child to read. The end of an output is none: it ends as the child does, before how the child ended is known, so a program left to read it would take what a key cut short for the whole.
    Feed {
        end: Arc<OwnedFd>,
        child: Weak<Running>,
    },
    /// A FIFO opened by `file_open`, non-blocking from its open. It is served as a `Descriptor` is, except that a read waits for a writer: a FIFO no writer has opened reads as its end, so its read asks first whether anything is there.
    Fifo(Arc<OwnedFd>),
    /// A serial port filed by `serial_open`, non-blocking from its open. The stream rows serve it as they serve a `Descriptor`, it is the one kind `serial_control` and `serial_drain` serve, and dropping it discards its unsent output before its descriptor closes.
    Serial(Arc<SerialPort>),
    /// A directory filed by `dir_list`, which the directories in it are opened from: the stream it was read by, kept for its descriptor.
    Directory(Arc<rustix::fs::Dir>),
    /// A running child minted by `proc_spawn`: its `done` pipe end becomes `READ`-ready when the reaper has recorded the end, `proc_wait` answers it, and `proc_kill` addresses its pid while it runs. Its piped streams are `Descriptor`s of their own, handed back beside it, so closing the child leaves them filed, and the reaper still reaps the process.
    Child {
        running: Arc<Running>,
    },
    Connected(Arc<Socket>),
    Unconnected(Arc<Socket>),
    /// A non-blocking `socket_connect` under way: `EINPROGRESS` filed it, a watch waits on its descriptor for `WRITE`, and `socket_finish_connect` settles it into `Connected` or reports what refused it.
    Connecting(Arc<Socket>),
    /// A listening socket. It never blocks, so `socket_accept` runs under its lock like any other row.
    Listener(Arc<Socket>),
    /// A client-side TLS stream: the encrypted conduit a `Connected` socket became under `tls_start`, serving the same `handle_read`/`handle_write`/`handle_close`.
    ///
    /// The connection stands beside its socket and takes it at each use ([`Stream`]), so that a wait shares the socket as it shares any other's. It is boxed, and so is [`OsResource::ServerTls`]'s, because an enum is as large as its largest variant and a `rustls` connection carries its state inline, around a kilobyte of it. Unboxed they set the size of *every* resource, so an open file or a plain socket paid a kilobyte for TLS state it does not have.
    ClientTls {
        conn: Box<ClientConnection>,
        socket: Arc<Socket>,
    },
    /// A server-side TLS stream: the encrypted conduit an accepted socket became under `tls_start_server`.
    ServerTls {
        conn: Box<ServerConnection>,
        socket: Arc<Socket>,
    },
    /// An opaque server TLS configuration minted by `tls_server_config` and shared out to each `tls_start_server`, so one configuration serves every connection.
    TlsConfig(Arc<ServerConfig>),
    /// A watch minted by `handle_watch`: the handle it watches and the flags it asks of that handle's descriptor. It holds no descriptor of its own — the watched handle's is resolved wherever the watch is waited on — so a watched handle closed under it leaves a watch that is ready at once.
    Watch {
        target: Handle,
        asked: PollFlags,
    },
    /// A deadline minted by `clock_deadline`: the instant it is ready at on the clock `clock_mono` reads, or none for one past what an `Instant` holds, which never comes.
    Deadline(Option<std::time::Instant>),
}

/// Where a host's standard streams are: the process's own descriptors 0 to 2, which stay open as long as it runs, or the three its caller handed it, input, output and error, each held until the program closes it and shared out to a wait that polls it, as a held resource's descriptor is.
enum Streams {
    Process,
    Handed([Mutex<Option<Arc<OwnedFd>>>; 3]),
}

/// A standard stream the host was handed, held past a poison: the host's drop, which a panic's unwinding runs, reads it to hand on what the host holds of the program's output, and the slot is cloned or emptied in one step, so it is whole wherever a panic strikes.
fn held_stream(slot: &Mutex<Option<Arc<OwnedFd>>>) -> MutexGuard<'_, Option<Arc<OwnedFd>>> {
    slot.lock().unwrap_or_else(PoisonError::into_inner)
}

/// Why the lock of a standard stream's file is never poisoned.
const FILES: &str = "no thread panics while it holds a standard stream's file";

/// The number of one of the process's own standard streams, let go of as this is dropped, by the null device taking it: which may ask the disk, where the stream is a file.
struct Replaced {
    place: usize,
    null: OwnedFd,
}

impl Drop for Replaced {
    fn drop(&mut self) {
        // Both descriptors are open, which is all the system asks of the one and the other.
        let _ = match self.place {
            0 => dup2_stdin(&self.null),
            1 => dup2_stdout(&self.null),
            _ => dup2_stderr(&self.null),
        };
    }
}

/// A standard stream's place among input, output and error, or none for any other handle.
fn standard(handle: &Handle) -> Option<usize> {
    match handle {
        Handle::Stdin => Some(0),
        Handle::Stdout => Some(1),
        Handle::Stderr => Some(2),
        Handle::Held(_) => None,
    }
}

/// A resource as its handles reach it, behind the one lock that guards it.
///
/// **No two are locked at once.** A lock is taken by [`locked`] alone, for as long as one row needs that resource, and whatever the row needs of another is taken once it has let go. So a handle listed twice, or beside a watch of it, never waits on itself, and no order of locks has to be kept.
struct Held {
    /// What it is now: none once it has been let go of, as a failed connect leaves its socket, and it then names nothing.
    resource: Option<OsResource>,
    /// What the host still holds of its writes: a write takes its whole message here, and every write, flush and finish hands on what is here before anything else, so no message is cut by what a peer has not yet taken. A close drops it, as a close never waits on the wire.
    outbound: VecDeque<u8>,
}

impl Held {
    /// Hand on what is held of its writes as far as it takes it now: `Ok` once nothing is held, `WouldBlock` while it takes no more, and the stream's failure otherwise, on which what was held is dropped, so a failure is answered once, by the row that meets it. A TLS stream's records are pushed behind its plaintext, so `Ok` there means `rustls` holds none of them either.
    fn handed_on(&mut self) -> Result<(), Failure> {
        let held = &mut self.outbound;
        let handed = match &mut self.resource {
            // A write of a file is answered once it is written, so none of it is ever held.
            Some(OsResource::File(_)) => Ok(()),
            Some(OsResource::Connected(socket)) => drained(held, |bytes| (&**socket).write(bytes)),
            Some(OsResource::ClientTls { conn, socket }) => tls_drained(held, &mut **conn, socket),
            Some(OsResource::ServerTls { conn, socket }) => tls_drained(held, &mut **conn, socket),
            Some(
                OsResource::Descriptor(fd)
                | OsResource::Fifo(fd)
                | OsResource::Feed { end: fd, .. },
            ) => drained(held, |bytes| {
                rustix::io::write(&**fd, bytes).map_err(std::io::Error::from)
            }),
            Some(OsResource::Serial(port)) => drained(held, |bytes| {
                rustix::io::write(&**port, bytes).map_err(std::io::Error::from)
            }),
            // A kind no write reaches has none to hand on.
            Some(_) => Err(Failure::NotFound),
            None => Err(Failure::Closed),
        };
        if handed != Err(Failure::WouldBlock) {
            *held = VecDeque::new();
        }

        handed
    }
}

/// Run `apply` over what `handle` names, under its lock alone, or answer none where it names nothing of this host's: a standard stream, or a reference to what another host opened. `apply` takes no other resource's lock.
fn locked<R>(handle: &Handle, apply: impl FnOnce(&mut Held) -> R) -> Option<R> {
    let Handle::Held(held) = handle else {
        return None;
    };
    let mut held = held
        .downcast_ref::<Mutex<Held>>()?
        .lock()
        .expect("a resource is poisoned only by a panic that ended its host's run");

    Some(apply(&mut held))
}

/// [`locked`] for a row that fails where `handle` names nothing: `Closed` where what it named was let go of, so `apply` reads a resource that is there, and `NotFound` where it is none of this host's.
fn found<R>(
    handle: &Handle,
    apply: impl FnOnce(&mut Held) -> Result<R, Failure>,
) -> Result<R, Failure> {
    locked(handle, |held| match held.resource {
        None => Err(Failure::Closed),
        Some(_) => apply(held),
    })
    .unwrap_or(Err(Failure::NotFound))
}

/// The regular file `handle` names, where it names one.
fn disk_file(handle: &Handle) -> Option<Arc<DiskFile>> {
    locked(handle, |held| match &held.resource {
        Some(OsResource::File(file)) => Some(Arc::clone(file)),
        _ => None,
    })
    .flatten()
}

/// Let go of what `handle` names, at once, with what is held of its writes, and answer what it was: every reference to it names nothing from here.
fn let_go(handle: &Handle) -> Option<OsResource> {
    locked(handle, |held| {
        held.outbound = VecDeque::new();

        held.resource.take()
    })
    .flatten()
}

/// A fresh handle for `resource`, behind a lock of its own and with nothing held of its writes.
fn mint(resource: OsResource) -> Handle {
    Handle::Held(Arc::new(Mutex::new(Held {
        resource: Some(resource),
        outbound: VecDeque::new(),
    })))
}

/// Look at every reply of `on` that was woken since it was last looked at, under its own lock, which keeps what one has come to.
fn settle_woken(on: &[Handle]) {
    for handle in on {
        locked(handle, |held| {
            if let Some(OsResource::Later { reply, nudge }) = &mut held.resource
                && nudge.woken.swap(false, Ordering::AcqRel)
            {
                reply.look(&mut Context::from_waker(&nudge.waker()));
            }
        });
    }
}

/// Take the whole of `bytes` into `held`, behind what it holds already, or none of it: where the host cannot hold it beside that, the write fails having taken nothing. An empty write takes nothing: it hands on what is held already, as any write does.
fn taken_in(held: &mut VecDeque<u8>, bytes: Vec<u8>) -> Result<(), Failure> {
    if held.is_empty() {
        *held = VecDeque::from(bytes);

        return Ok(());
    }

    if held.try_reserve(bytes.len()).is_err() {
        return Err(Failure::Other(
            rustix::io::Errno::NOMEM.raw_os_error() as u32
        ));
    }
    held.extend(bytes);

    Ok(())
}

/// What keeps a descriptor open while it is read, written or polled with nothing locked.
enum Owner {
    /// One of the process's standard streams, which stays open as long as it runs.
    Standard(BorrowedFd<'static>),
    /// Any other's: its resource's own, or a standard stream's its caller handed the host, shared out from under its lock.
    Shared(Arc<dyn AsFd + Send + Sync>),
}

impl Owner {
    /// The descriptor, borrowed from its owner.
    fn fd(&self) -> BorrowedFd<'_> {
        match self {
            Owner::Standard(fd) => *fd,
            Owner::Shared(owner) => owner.as_fd(),
        }
    }
}

/// One descriptor a wait polls, kept open by its [`Owner`], with what is asked of it and whether it is a FIFO, as [`Watched`] says.
struct Polled {
    owner: Owner,
    asked: PollFlags,
    fifo: bool,
}

impl Polled {
    /// The descriptor to poll, borrowed from its owner.
    fn watched(&self) -> Watched<'_> {
        Watched {
            fd: self.owner.fd(),
            asked: self.asked,
            fifo: self.fifo,
        }
    }
}

impl OsResource {
    /// The descriptor a wait on this resource polls, shared, and the flags polled on its behalf for `asked`: none for one no poll can watch — a TLS configuration, a watch, a deadline or a reply — and for a TLS stream a read or a flush of which answers already ([`tls_watch`]), `holds` saying whether the host holds any of its writes.
    fn shared(&mut self, asked: PollFlags, holds: bool) -> Option<Polled> {
        let through = |owner: Arc<dyn AsFd + Send + Sync>, asked, fifo| {
            Some(Polled {
                owner: Owner::Shared(owner),
                asked,
                fifo,
            })
        };

        match self {
            OsResource::File(file) => through(Arc::clone(file) as _, asked, false),
            // A connecting socket is ready to write once the connect has settled either way, which is what the kernel reports.
            OsResource::Connected(socket)
            | OsResource::Connecting(socket)
            | OsResource::Unconnected(socket)
            | OsResource::Listener(socket) => through(Arc::clone(socket) as _, asked, false),
            // What a path opened is a FIFO or is none, told apart where it was opened.
            OsResource::Descriptor(fd) | OsResource::Feed { end: fd, .. } => {
                through(Arc::clone(fd) as _, asked, false)
            }
            OsResource::Fifo(fd) => through(Arc::clone(fd) as _, asked, true),
            OsResource::Serial(port) => through(Arc::clone(port) as _, asked, false),
            // The reaper's pipe read end: ready to read once the child's end is recorded, which is when `proc_wait` answers.
            OsResource::Child { running } => through(Arc::clone(running) as _, asked, true),
            // A TLS stream is watched through its socket, for what `rustls` itself needs while the handshake is under way and for the guest's own interest afterwards.
            OsResource::ClientTls { conn, socket } => through(
                Arc::clone(socket) as _,
                tls_watch(conn, asked, holds)?,
                false,
            ),
            OsResource::ServerTls { conn, socket } => through(
                Arc::clone(socket) as _,
                tls_watch(conn, asked, holds)?,
                false,
            ),
            OsResource::Directory(_)
            | OsResource::TlsConfig(_)
            | OsResource::Watch { .. }
            | OsResource::Deadline(_)
            | OsResource::Later { .. } => None,
        }
    }
}

/// What wakes a reply the host holds for later: the flag a wait reads to know the reply can be looked at again, and the host's wake pipe, written so a wait under way looks again.
struct Nudge {
    woken: AtomicBool,
    pipe: Option<Arc<OwnedFd>>,
}

impl Nudge {
    /// What wakes this one's reply.
    fn waker(self: &Arc<Self>) -> Waker {
        Waker::from(Arc::clone(self))
    }
}

impl Wake for Nudge {
    fn wake(self: Arc<Self>) {
        self.wake_by_ref();
    }

    fn wake_by_ref(self: &Arc<Self>) {
        self.woken.store(true, Ordering::Release);

        // A full pipe already holds a byte that wakes the wait, so a write it refuses loses nothing.
        if let Some(pipe) = &self.pipe {
            let _ = rustix::io::write(&**pipe, &[1]);
        }
    }
}

/// Every address the system's resolver finds for `host` at `port`, asked for stream sockets as `std` asks and answered in the order to try them ([`in_turns`]), each the canonical `ip:port` blob `socket_open` reads its family off; a lookup the resolver refuses is the failure it says it is ([`lookup_failure`]).
fn resolved(host: &str, port: u16) -> Result<Vec<Vec<u8>>, Failure> {
    let hints = AddrInfoHints {
        socktype: SockType::Stream.into(),
        ..AddrInfoHints::default()
    };
    let found = getaddrinfo(Some(host), Some(&port.to_string()), Some(hints))
        .map_err(|error| lookup_failure(error.kind(), std::io::Error::from(error)))?
        .map(|found| found.map(|found| found.sockaddr))
        .collect::<std::io::Result<Vec<_>>>()
        .map_err(failure_from_error)?;

    Ok(in_turns(found, std::net::SocketAddr::is_ipv6)
        .into_iter()
        .map(|address| address.to_string().into_bytes())
        .collect())
}

/// The failure a lookup the resolver refused is: a name it finds nothing for, no such name or no address, is `NotFound`; one the system failed with an errno is that errno's ([`failure_from_error`]), as is one the answer could not be read in; one the resolver could not make, because it could not be reached or gave up, is `LookupFailed`, so it is never read as a name that names nothing; and any other, a lookup asked for wrongly, is `Unnumbered`.
fn lookup_failure(kind: LookupErrorKind, error: std::io::Error) -> Failure {
    match kind {
        LookupErrorKind::NoName | LookupErrorKind::NoData => Failure::NotFound,
        LookupErrorKind::System | LookupErrorKind::IO => failure_from_error(error),
        LookupErrorKind::Again | LookupErrorKind::Fail => Failure::LookupFailed,
        LookupErrorKind::Badflags
        | LookupErrorKind::Family
        | LookupErrorKind::Socktype
        | LookupErrorKind::Service
        | LookupErrorKind::Memory
        | LookupErrorKind::Unknown => Failure::Unnumbered,
    }
}

/// Have no read or write of `end` wait.
fn unblocked(end: impl AsFd) -> Result<(), rustix::io::Errno> {
    let flags = rustix::fs::fcntl_getfl(&end)?;

    rustix::fs::fcntl_setfl(&end, flags | rustix::fs::OFlags::NONBLOCK)
}

/// The pipe every reply the host holds for later wakes it through: written by their wakers, and read empty before each look, so it is readable again only once a waker writes again. Both ends are non-blocking, so neither a waker nor a look ever waits on it.
struct WakePipe {
    read: Arc<OwnedFd>,
    write: Arc<OwnedFd>,
}

impl WakePipe {
    fn open() -> Result<Self, rustix::io::Errno> {
        let (read, write) = std::io::pipe().map_err(|error| {
            error
                .raw_os_error()
                .map_or(rustix::io::Errno::IO, rustix::io::Errno::from_raw_os_error)
        })?;
        let (read, write) = (OwnedFd::from(read), OwnedFd::from(write));

        for end in [&read, &write] {
            unblocked(end)?;
        }

        Ok(Self {
            read: Arc::new(read),
            write: Arc::new(write),
        })
    }

    /// Read every byte the wakers wrote.
    fn drain(&self) {
        let mut bytes = [0; 64];

        while matches!(rustix::io::read(&*self.read, &mut bytes), Ok(read) if read > 0) {}
    }
}

/// One descriptor a wait watches, what it asks of it, and whether it is a FIFO, which a wait is told and never asks: a descriptor's kind is found once, where the host opens or makes it, and a standard stream's the first time one is waited on ([`OsHost::standard_fifo`]).
struct Watched<'a> {
    fd: BorrowedFd<'a>,
    asked: PollFlags,
    fifo: bool,
}

/// Wait until a descriptor of `watched` is ready for what it asks, has failed or has hung up, or until `deadline` passes — at once where `deadline` is now — and say which by their places among `watched`.
///
/// The wait is a `poll(2)`. Where the poll answers that it cannot watch a descriptor the wait holds open, as macOS's does a character device that is no terminal, the wait is made again with `select(2)`, which watches every kind of descriptor, so the poll's own answer decides and no platform is named. A wait on a FIFO, named or a pipe, is a `select(2)` from the start: macOS's poll never reports a FIFO's last writer closing, where its select reports the end it leaves as readable, and on Linux the two read the same state. An interruption is not readiness, so either resumes for what is left of the wait; any other failure is the system refusing it, which the caller decides how to answer.
fn ready(
    watched: &[Watched<'_>],
    deadline: Option<std::time::Instant>,
) -> Result<Vec<usize>, rustix::io::Errno> {
    if watched.iter().any(|watched| watched.fifo) {
        return selected(watched, deadline);
    }

    // One entry a descriptor, asked what any of its watches asks: macOS's poll is built on kqueue, which keeps one registration a descriptor, and answers only the last of several entries for one.
    let mut entries = Vec::<(BorrowedFd<'_>, PollFlags)>::new();
    let mut entry_of_fd = HashMap::<RawFd, usize>::new();
    let entry_of = watched
        .iter()
        .map(|watched| {
            let entry = *entry_of_fd
                .entry(watched.fd.as_raw_fd())
                .or_insert_with(|| {
                    entries.push((watched.fd, PollFlags::empty()));
                    entries.len() - 1
                });
            entries[entry].1 |= watched.asked;
            entry
        })
        .collect::<Vec<_>>();
    let mut polls = entries
        .iter()
        .map(|(fd, asked)| PollFd::from_borrowed_fd(*fd, *asked))
        .collect::<Vec<_>>();

    if !polled_all(&mut polls, deadline)? {
        return selected(watched, deadline);
    }

    // A watch is ready for what it asked, or where its descriptor has failed or hung up, as a poll of it alone reports.
    Ok(watched
        .iter()
        .zip(entry_of)
        .enumerate()
        .filter(|(_, (watched, entry))| {
            polls[*entry]
                .revents()
                .intersects(watched.asked | PollFlags::ERR | PollFlags::HUP)
        })
        .map(|(place, _)| place)
        .collect())
}

/// Wait with `poll(2)` until one of `polls` is ready or `deadline` passes, and say whether the poll could watch them all: where it could not, what it answered says nothing.
fn polled_all(
    polls: &mut [PollFd<'_>],
    deadline: Option<std::time::Instant>,
) -> Result<bool, rustix::io::Errno> {
    retried(deadline, |timeout| poll(&mut *polls, timeout).map(drop))?;

    Ok(!polls
        .iter()
        .any(|poll| poll.revents().contains(PollFlags::NVAL)))
}

/// How long a wait the system had nothing to give is put off before it is asked again.
const SHORT: std::time::Duration = std::time::Duration::from_millis(1);

/// Run `wait` for what is left until `deadline`, and again after each interruption, and a moment after each time the system had nothing to give for it, as macOS answers where it is short of memory: neither says anything of what is waited for, so a wait past its deadline is asked again too.
fn retried(
    deadline: Option<std::time::Instant>,
    mut wait: impl FnMut(Option<&Timespec>) -> Result<(), rustix::io::Errno>,
) -> Result<(), rustix::io::Errno> {
    loop {
        let timeout = deadline.map(|deadline| {
            let left = deadline.saturating_duration_since(std::time::Instant::now());

            Timespec {
                tv_sec: left.as_secs() as _,
                tv_nsec: left.subsec_nanos() as _,
            }
        });

        match wait(timeout.as_ref()) {
            Err(rustix::io::Errno::INTR) => {}
            Err(rustix::io::Errno::AGAIN) => std::thread::sleep(SHORT),
            outcome => return outcome,
        }
    }
}

/// [`ready`]'s wait made with `select(2)`, for descriptors a poll cannot watch or does not report the end of. A descriptor that has failed or hung up is ready for what it was asked, as a poll reports it, since the call that follows says why.
fn selected(
    watched: &[Watched<'_>],
    deadline: Option<std::time::Instant>,
) -> Result<Vec<usize>, rustix::io::Errno> {
    let length = fd_set_num_elements(watched.len(), bound(watched));
    let mut readers = vec![FdSetElement::default(); length];
    let mut writers = vec![FdSetElement::default(); length];
    select_into(watched, &mut readers, &mut writers, deadline)?;

    Ok(watched
        .iter()
        .enumerate()
        .filter(|(_, watched)| is_selected(watched, &readers, &writers))
        .map(|(place, _)| place)
        .collect())
}

/// One past the greatest descriptor of `watched`: what a `select(2)` of them is told, and its sets hold.
fn bound(watched: &[Watched<'_>]) -> RawFd {
    watched
        .iter()
        .map(|watched| watched.fd.as_raw_fd() + 1)
        .max()
        .unwrap_or(0)
}

/// Wait with `select(2)` until one of `watched` is ready or `deadline` passes, leaving in `readers` and `writers`, each long enough for [`bound`], the descriptors ready to read and to write.
fn select_into(
    watched: &[Watched<'_>],
    readers: &mut [FdSetElement],
    writers: &mut [FdSetElement],
    deadline: Option<std::time::Instant>,
) -> Result<(), rustix::io::Errno> {
    retried(deadline, |timeout| {
        readers.fill(FdSetElement::default());
        writers.fill(FdSetElement::default());
        for watched in watched {
            if watched.asked.contains(PollFlags::IN) {
                fd_set_insert(readers, watched.fd.as_raw_fd());
            }
            if watched.asked.contains(PollFlags::OUT) {
                fd_set_insert(writers, watched.fd.as_raw_fd());
            }
        }

        // SAFETY: every descriptor in the two sets is one of `watched`'s `BorrowedFd`s, each open for as long as `watched` is borrowed, which outlasts this call.
        unsafe {
            select(
                bound(watched),
                Some(&mut *readers),
                Some(&mut *writers),
                None,
                timeout,
            )
        }
        .map(drop)
    })
}

/// Whether `watched` is ready for what it asks, by the descriptors [`select_into`] left in `readers` and `writers`.
fn is_selected(watched: &Watched<'_>, readers: &[FdSetElement], writers: &[FdSetElement]) -> bool {
    let holds = |set| FdSetIter::new(set).any(|fd| fd == watched.fd.as_raw_fd());

    watched.asked.contains(PollFlags::IN) && holds(readers)
        || watched.asked.contains(PollFlags::OUT) && holds(writers)
}

/// How many elements a set of every descriptor below 1024 takes: what [`ready_alone`] holds without a list.
const ALONE: usize = 1024 / (8 * size_of::<FdSetElement>());

/// Whether `watched` is ready now: [`ready`]'s wait on one descriptor, ended at once, in `ready`'s order and with no list. Only a `select(2)` of a descriptor past what [`ALONE`] holds makes one.
fn ready_alone(watched: &Watched<'_>) -> Result<bool, rustix::io::Errno> {
    let now = Some(std::time::Instant::now());

    if !watched.fifo {
        let mut polls = [PollFd::from_borrowed_fd(watched.fd, watched.asked)];
        if polled_all(&mut polls, now)? {
            return Ok(!polls[0].revents().is_empty());
        }
    }

    let alone = slice::from_ref(watched);
    if fd_set_num_elements(1, bound(alone)) > ALONE {
        return Ok(!selected(alone, now)?.is_empty());
    }

    let mut readers = [FdSetElement::default(); ALONE];
    let mut writers = [FdSetElement::default(); ALONE];
    select_into(alone, &mut readers, &mut writers, now)?;

    Ok(is_selected(watched, &readers, &writers))
}

/// What a wait on some handles holds out for: each watch's descriptor and what it asks of it, beside the watch's place among the handles, then the wake pipe where a reply to come is waited on, and the soonest of the deadlines. It holds what it polls, and no lock.
struct Waits {
    polled: Vec<Polled>,
    places: Vec<usize>,
    deadline: Option<std::time::Instant>,
    /// Whether a reply to come is waited on with no wake pipe to hear it come by, which no wait could end.
    stranded: bool,
    /// Whether a reply to come is waited on: work of the program's may be under way on a thread.
    later: bool,
    /// The children waited for that talk to their user ([`Listening`]).
    children: Vec<Arc<Running>>,
}

impl Waits {
    /// Wait on the watches until one is ready, the wake pipe is written or the deadline passes — at once where `deadline` is `now` — and say which watches are ready by their handles' places, as [`ready`] waits: none where only the pipe was written or the deadline passed.
    fn poll(&self, deadline: Option<std::time::Instant>) -> Result<Vec<usize>, rustix::io::Errno> {
        let watched = self.polled.iter().map(Polled::watched).collect::<Vec<_>>();

        Ok(ready(&watched, deadline)?
            .into_iter()
            .filter_map(|index| self.places.get(index).copied())
            .collect())
    }
}

/// Descriptors of their own on the process's standard streams, input, output and error in that order, for [`OsHost::with_streams`]: a program run over them reads and writes where the process does, and closes nothing of the process's.
pub fn standard_streams() -> std::io::Result<[OwnedFd; 3]> {
    Ok([
        stdin().try_clone_to_owned()?,
        stdout().try_clone_to_owned()?,
        stderr().try_clone_to_owned()?,
    ])
}

/// The native-OS `Host`: the standard streams pass straight through, the process's own unless its caller hands it others, and every other handle — files, plain and TLS sockets, listeners, replies to come, TLS configs — is a reference to what it names (`Held`), so the BSD-style lifecycle transitions a handle in place and the host keeps no list of what is open. This is the host the CLI's `run` and a bundled executable execute under; tests reach for `MockHost` instead. Each instance is self-contained: its own monotonic clock origin, `args`, and lazily-opened wake pipe. The signals are the process's: one that runs programs through a host has `SIGINT` and `SIGTERM` caught from the first release a run leaves pending, but one it was started ignoring where the system says so, and calls [`end_as_signalled`] after each run, since a run that follows a signal nobody answered ends at its first wait.
pub struct OsHost {
    /// Monotonic origin: `clock_mono` reports elapsed time since this.
    start: std::time::Instant,
    /// The process's arguments as the system hands them over, the program's name first: what `proc_args` answers as a name and the arguments after it, and refuses where the list is empty.
    args: Vec<Vec<u8>>,
    /// The standard streams the program reads and writes: the process's, or three its caller handed it.
    streams: Streams,
    /// The pipe the replies it holds for later wake it through, opened as the host is made, while the program has yet to take a descriptor of its own: opened at the first such reply, one that comes when the program holds all it may would be refused for good, whatever it let go of after. Or what the system refused it with, of a process handed no descriptor to spare, which the first wait on such a reply says. One wait reads it at a time, as a run makes one: a second on another thread would read the byte that was to wake the first.
    wake: Result<WakePipe, rustix::io::Errno>,
    /// Every terminal `tty_take` took and nothing has given back, with what the run first found each as, so `tty_give` and [`Drop`] undo exactly what the program set and restore that. Host state with an exit obligation: a terminal left raw, or on the alternate screen, outlives the process that switched it.
    terminals: Arc<Mutex<Terminals>>,
    /// Whether the thread that gives every terminal back at a terminating signal has been handed the terminals this host takes, at the first take.
    signals: OnceLock<()>,
    /// What the run over this host has to release, while which a terminating signal asks it to end.
    releases: Releases,
    /// Each standard stream as an open file, by its place among input, output and error, where it is a regular one, until the program closes it ([`OsHost::file_opened`]), or what the system refused it with, which every read or write of it then says. Ahead of the last writes, which wait for their closes.
    files: [Mutex<Result<Option<Arc<DiskFile>>, Failure>>; 3],
    /// The writes and the closes of its files that have begun, waited for as the last to hold this lets go of it, which is this host where nobody asked for it ([`OsHost::last_writes`]). A field, so it goes after everything [`Drop`] does.
    writes: Arc<LastWrites>,
    /// The children the run's last wait was for that talk to their user, whose the keys are while one runs.
    listening: Arc<Listening>,
    /// Whether the thread that meets a terminating signal has been handed those children, at the first wait for one.
    keys: OnceLock<()>,
    /// What each standard stream is, by its place among input, output and error, read the first time one is waited on, read or written. See [`OsHost::standard_kind`].
    kinds: [OnceLock<Option<rustix::fs::FileType>>; 3],
    /// Which standard streams the program closed, by their place among input, output and error: a closed one names nothing, as any closed handle does. See [`OsHost::close_standard`].
    closed: [AtomicBool; 3],
    /// What the host still holds of standard output's and standard error's writes, as [`Held`] holds any other handle's.
    outbound: [Mutex<VecDeque<u8>>; 2],
}

impl OsHost {
    fn new() -> Self {
        Self::with_args(env::args_os().map(|arg| arg.into_encoded_bytes()).collect())
    }

    /// Build a host whose `proc_args` answers the given byte strings, the program's name first and its arguments after it — used by the CLI to forward a program's own arguments instead of the `curios` process's. A host built with none has no name, and refuses the row. Its standard streams are the process's.
    pub fn with_args(args: Vec<Vec<u8>>) -> Self {
        Self::over(args, Streams::Process)
    }

    /// Build a host over the standard streams its caller hands it, input, output and error in that order, in place of the process's: what the program reads and writes, and what a child it starts inherits, moves through them and nothing of the process's own, and a stream the program closes is let go of. Its `proc_args` answers `args` as [`OsHost::with_args`]'s does.
    pub fn with_streams(args: Vec<Vec<u8>>, streams: [OwnedFd; 3]) -> Self {
        Self::over(
            args,
            Streams::Handed(streams.map(|fd| Mutex::new(Some(Arc::new(fd))))),
        )
    }

    /// The wait for the writes and the closes this host's files have begun, which whoever holds it last makes as they let go of it. Who has something to say of a run asks for it ahead of the run and lets go of it once that is said, so a disk that holds one up holds up nothing said of the run.
    pub fn last_writes(&self) -> Arc<LastWrites> {
        Arc::clone(&self.writes)
    }

    fn over(args: Vec<Vec<u8>>, streams: Streams) -> Self {
        let mut host = Self {
            start: std::time::Instant::now(),
            args,
            streams,
            wake: WakePipe::open(),
            terminals: Arc::default(),
            signals: OnceLock::new(),
            releases: Releases::default(),
            writes: Arc::default(),
            listening: Arc::new(Listening::default()),
            keys: OnceLock::new(),
            kinds: [OnceLock::new(), OnceLock::new(), OnceLock::new()],
            files: [
                Mutex::new(Ok(None)),
                Mutex::new(Ok(None)),
                Mutex::new(Ok(None)),
            ],
            closed: [
                AtomicBool::new(false),
                AtomicBool::new(false),
                AtomicBool::new(false),
            ],
            outbound: [Mutex::new(VecDeque::new()), Mutex::new(VecDeque::new())],
        };
        let [input, output, errors] = [0, 1, 2].map(|place| host.file_opened(place));
        // As in `program > file 2>&1`, whose lines stand in the order the program wrote them.
        let errors = match (&output, errors) {
            (Ok(Some(output)), Ok(Some(errors))) if is_one_file(output.as_fd(), errors.as_fd()) => {
                Ok(Some(errors.in_turn_with(output)))
            }
            (_, errors) => errors,
        };
        if let Ok(Some(errors)) = &errors {
            host.writes.errors_are(errors);
        }
        host.files =
            [input, output, errors].map(|opened| Mutex::new(opened.map(|file| file.map(Arc::new))));

        host
    }

    /// What the host still holds of the writes to standard output, at `stream` 0, or to standard error, at 1, held past a poison: the host's drop, which a panic's unwinding runs, hands it on, and bytes are appended to it and drained from it in whole steps, so it is whole wherever a panic strikes.
    fn outbound(&self, stream: usize) -> MutexGuard<'_, VecDeque<u8>> {
        self.outbound[stream]
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
    }

    /// What keeps the standard stream at `place` open while it is read, written or polled with nothing locked: none once the program closed one it was handed.
    fn standard_stream(&self, place: usize) -> Option<Owner> {
        match &self.streams {
            Streams::Process => Some(Owner::Standard(match place {
                0 => stdin(),
                1 => stdout(),
                _ => stderr(),
            })),
            Streams::Handed(handed) => held_stream(&handed[place])
                .clone()
                .map(|fd| Owner::Shared(fd)),
        }
    }

    /// How a child's standard stream at `place` is wired, `mode` being what the program asked: one it inherits is the program's own, and the null device where the program has closed it as it asks for the child. One the host was handed is held for the child from then on; the process's own is handed on as it stands where the child starts.
    fn wiring(&self, place: usize, mode: StdioMode) -> Result<os_child::Wiring, Failure> {
        Ok(match mode {
            StdioMode::Pipe => os_child::Wiring::Pipe,
            StdioMode::Null => os_child::Wiring::Null,
            StdioMode::Inherit => match self
                .standard_stream(place)
                .filter(|_| !self.closed[place].load(Ordering::Acquire))
            {
                Some(Owner::Standard(_)) => {
                    os_child::Wiring::Handed(std::process::Stdio::inherit())
                }
                Some(Owner::Shared(stream)) => {
                    let own = stream
                        .as_fd()
                        .try_clone_to_owned()
                        .map_err(failure_from_error)?;

                    os_child::Wiring::Handed(own.into())
                }
                None => os_child::Wiring::Null,
            },
        })
    }

    /// Whether `handle` is a standard stream the program closed.
    fn closed(&self, handle: &Handle) -> bool {
        standard(handle).is_some_and(|place| self.closed[place].load(Ordering::Acquire))
    }

    /// The descriptor a wait on `handle` polls for `asked`: a standard stream's own, a filed resource's, shared under its lock ([`OsResource::shared`]), and none for a handle that names nothing a poll can watch, a closed one and a closed standard stream included, so its waiter wakes at once into the call that says why.
    fn shared(&self, handle: &Handle, asked: PollFlags) -> Option<Polled> {
        let Some(place) = standard(handle) else {
            return locked(handle, |held| {
                let holds = !held.outbound.is_empty();

                held.resource.as_mut()?.shared(asked, holds)
            })
            .flatten();
        };
        if self.closed(handle) {
            return None;
        }

        let owner = self.standard_stream(place)?;
        let fifo = self.standard_fifo(place, owner.fd());

        Some(Polled { owner, asked, fifo })
    }

    /// The waits `on` holds out for at `now`, beside whether each handle is ready already, in the list's order: a deadline the clock has reached, a watch of a handle no poll can watch, a reply that has come, and every handle that is none of these, which nothing would hold. A reply still to come is waited on through `wake`, the pipe its waker writes. Each handle is looked at under its own lock, and a watch's target under its own once the watch's is let go of.
    fn waits(
        &self,
        on: &[Handle],
        now: std::time::Instant,
        wake: Option<&WakePipe>,
    ) -> (Waits, Vec<bool>) {
        let mut waits = Waits {
            polled: Vec::new(),
            places: Vec::new(),
            deadline: None,
            stranded: false,
            later: false,
            children: Vec::new(),
        };
        let mut ready = vec![true; on.len()];
        let mut later = false;

        for (place, handle) in on.iter().enumerate() {
            let watch = locked(handle, |held| {
                match &held.resource {
                    Some(OsResource::Later { reply, .. }) if !reply.has_come() => later = true,
                    Some(OsResource::Watch { target, asked }) => {
                        return Some((target.clone(), *asked));
                    }
                    Some(OsResource::Deadline(Some(at))) if *at <= now => return None,
                    Some(OsResource::Deadline(at)) => {
                        waits.deadline = waits.deadline.into_iter().chain(*at).min();
                    }
                    _ => return None,
                }
                ready[place] = false;

                None
            });

            if let Some((target, asked)) = watch.flatten()
                && let Some(polled) = self.shared(&target, asked)
            {
                ready[place] = false;
                let child = listener(&target);
                let by_key = child.as_ref().and_then(|child| child.ended_by_key());
                // The run a key ended the child of is asked to end, and is told so before it is told of the child: its next wait ends at that.
                if by_key.is_some() && !self.releases.told.load(Ordering::SeqCst) {
                    continue;
                }
                waits.polled.push(polled);
                waits.places.push(place);
                waits.children.extend(child);
            }
        }

        waits.later = later;

        // The wake pipe polled last and at no place: its byte says only to look again.
        match (later, wake) {
            (true, Some(wake)) => waits.polled.push(Polled {
                owner: Owner::Shared(Arc::clone(&wake.read) as _),
                asked: PollFlags::IN,
                fifo: true,
            }),
            (true, None) => waits.stranded = true,
            (false, _) => {}
        }

        (waits, ready)
    }

    /// What the standard stream at `place` is, read the first time a wait, a read or a write asks and kept: its descriptor is the one the host holds for its whole run.
    fn standard_kind(&self, place: usize, fd: BorrowedFd<'_>) -> Option<rustix::fs::FileType> {
        *self.kinds[place].get_or_init(|| kind(fd))
    }

    /// Whether the standard stream at `place` is a FIFO, named or a pipe: the descriptors [`ready`] waits on with `select(2)`. One whose kind cannot be told is taken to be none, and is polled.
    fn standard_fifo(&self, place: usize, fd: BorrowedFd<'_>) -> bool {
        self.standard_kind(place, fd) == Some(rustix::fs::FileType::Fifo)
    }

    /// The standard stream at `place` as an open file, where it is a regular one, as in `program < file > other`: read and written as any file the program opened is, since its disk may be as long in answering.
    ///
    /// It is reached through a descriptor of the host's own, taken as the host is made, while the program has yet to take one. That shares its place with whoever handed the stream over, so whoever reads or writes it next goes on where the program stopped, a child among them, and what is under way keeps it should the program close the stream meanwhile. Two things may leave the place of an input past bytes nobody took: a panic beside a read under way, and another process that reads the stream beside a read of ours that is cut, whose bytes are put back by their count.
    fn file_opened(&self, place: usize) -> Result<Option<DiskFile>, Failure> {
        let Some(stream) = self.standard_stream(place) else {
            return Ok(None);
        };
        if self.standard_kind(place, stream.fd()) != Some(rustix::fs::FileType::RegularFile) {
            return Ok(None);
        }
        let own = stream
            .fd()
            .try_clone_to_owned()
            .map_err(failure_from_error)?;

        Ok(Some(DiskFile::new(own.into(), self.writes.counted())))
    }

    /// The file the standard stream at `place` is ([`OsHost::file_opened`]), where it is one the program has not closed.
    fn standard_file(&self, place: usize) -> Result<Option<Arc<DiskFile>>, Failure> {
        self.files[place].lock().expect(FILES).clone()
    }

    /// Give back the terminal `io` names, what is `held` of its writes handed on ahead of its leave bytes, so none of it reaches a terminal already given back. Its record is held for as long, so a signal that ends the process meanwhile waits for it.
    fn give(&self, io: &Handle, held: &mut VecDeque<u8>) -> Result<(), Failure> {
        let mut terminals = terminals(&self.terminals);

        match terminals
            .values_mut()
            .find_map(|terminal| terminal.let_go(io))
        {
            Some((terminal, taken)) => {
                terminal.give_back(&taken, mem::take(held).make_contiguous())
            }
            // Never taken: there is nothing to give back, and what is held is still the program's to hand on.
            None => Ok(()),
        }
    }

    /// Close the standard stream at `place`, which `io` names, to the program: its handle names nothing from here on, and a terminal the program switched raw is restored, through the descriptor its record holds.
    fn close_standard(&self, io: &Handle, place: usize) {
        self.closed[place].store(true, Ordering::Release);

        let mut terminals = terminals(&self.terminals);
        if let Some((terminal, taken)) = terminals
            .values_mut()
            .find_map(|terminal| terminal.let_go(io))
        {
            let _ = terminal.give_back(&taken, &[]);
        }
    }

    /// What the standard stream at `place` is let go of by, as it is dropped: its reader reads the end, its writer meets a broken pipe, once nothing else holds it. One the host was handed goes itself, once every wait polling it has woken; the process's own is replaced by the null device at its number, which keeps the number from whatever is opened next, so nothing is ever read or written through it by mistake. Where the system refuses that, as it refuses the null device to a process that can open nothing more, the stream is as it was.
    fn let_go_standard(&self, place: usize) -> Result<Box<dyn Send>, rustix::io::Errno> {
        match &self.streams {
            Streams::Handed(handed) => Ok(Box::new(held_stream(&handed[place]).take())),
            Streams::Process => {
                let access = match place {
                    0 => rustix::fs::OFlags::RDONLY,
                    _ => rustix::fs::OFlags::WRONLY,
                };
                let null = rustix::fs::open(
                    "/dev/null",
                    access | rustix::fs::OFlags::CLOEXEC,
                    rustix::fs::Mode::empty(),
                )?;

                Ok(Box::new(Replaced { place, null }))
            }
        }
    }

    /// Close the standard stream at `place`, which `io` names, to the program, and let go of it by `leaving`, or keep it to the process's end where the system gave nothing to let go of it by. A file's is let go of once what was asked of it is over, off this thread, since its disk may be asked at every close.
    fn closed_standard(
        &self,
        io: &Handle,
        place: usize,
        leaving: Option<Box<dyn Send>>,
    ) -> Answered<()> {
        self.close_standard(io, place);

        // One the system refused as the host was made leaves no file to close.
        let file = mem::replace(&mut *self.files[place].lock().expect(FILES), Ok(None));
        let Ok(Some(file)) = file else {
            return Answered::Now(());
        };
        if let Some(leaving) = leaving {
            file.closing_with(leaving);
        }

        Answered::Later(file.close())
    }

    /// Hand on what is held of the standard output stream's writes, output's or error's as `stream` says, as [`Held::handed_on`] hands on any other's. It is written through its raw descriptor, never `std`'s own buffer, which would hold what the guest wrote where neither the other stream's writes nor a flush can reach it.
    fn standard_handed_on(&self, stream: usize, held: &mut VecDeque<u8>) -> Result<(), Failure> {
        let handed = match self.standard_stream(stream + 1) {
            Some(owner) => self.hand_on_standard(stream, owner.fd(), held),
            None => Err(Failure::Closed),
        };
        if handed != Err(Failure::WouldBlock) {
            *held = VecDeque::new();
        }

        handed
    }

    /// The writes of [`OsHost::standard_handed_on`], gated as standard input's read is.
    ///
    /// The descriptor is shared with whatever else writes to it, the process's own or what its caller handed, so its flags are never touched: a zero-timeout poll asks before each write whether it would take bytes now, and `WouldBlock` answers where it would not. A ready pipe or socket is only sure to take `PIPE_BUF` bytes without blocking, so each write to one hands it at most that; a terminal takes the whole. A regular file's writes are its own ([`OsHost::standard_file`]), and none are ever held here.
    fn hand_on_standard(
        &self,
        stream: usize,
        fd: BorrowedFd<'_>,
        held: &mut VecDeque<u8>,
    ) -> Result<(), Failure> {
        let bounded = pipe_or_socket(self.standard_kind(stream + 1, fd));

        while !held.is_empty() {
            if !writable_now(fd, self.standard_fifo(stream + 1, fd)) {
                return Err(Failure::WouldBlock);
            }
            let (front, _) = held.as_slices();
            let taken = match bounded {
                true => &front[..front.len().min(PIPE_BUF)],
                false => front,
            };
            let wrote = write_once(|| rustix::io::write(fd, taken).map_err(std::io::Error::from))
                .map_err(stream_failure)?;
            held.drain(..wrote);
        }

        Ok(())
    }

    /// Hand on what is still held of standard output's and standard error's writes, waiting on each stream's reader as a process's exit waits on it: what a write a `select` or `timeout` cut left held is written once nothing else will. A stream that fails drops the rest and nothing says so: a program that returned has had its streams flushed by `Compiled::run` and its loss told there, and what is left here is an exit's, a trap's, a test's, that of a run a signal ends ([`Releases::emptied`]), or the stream after the one that was lost.
    fn hand_on_standard_at_end(&self) {
        for stream in 0..2 {
            let Some(owner) = self.standard_stream(stream + 1) else {
                continue;
            };
            let fd = owner.fd();
            let mut held = self.outbound(stream);
            if held.is_empty() {
                continue;
            }
            while self.hand_on_standard(stream, fd, &mut held) == Err(Failure::WouldBlock) {
                let _ = ready(
                    &[Watched {
                        fd,
                        asked: PollFlags::OUT,
                        fifo: self.standard_fifo(stream + 1, fd),
                    }],
                    None,
                );
            }
        }
    }

    /// Hand the terminals this host takes to the thread that meets a terminating signal ([`watch_endings`]): the terminals once, at the first take, and the thread asked for at each, since the system may refuse it at one and not at the next. Its refusal is the take's, since a terminal nobody would give back is not to be taken.
    fn give_back_on_signals(&self) -> Result<(), Failure> {
        watch_endings().map_err(start_failure)?;
        self.signals.get_or_init(|| {
            ENDINGS
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .terminals
                .push(Arc::downgrade(&self.terminals));
        });

        Ok(())
    }

    /// Leave the keys to `children`, those the run waits for that talk to their user, until its next wait says whose they are then: the program computes between two waits of one branch while another still waits for its child. The keys are then met by the thread that meets a terminating signal, and where the system refuses the thread each keeps its default action, until the thread is had.
    fn listen(&self, children: &[Arc<Running>]) {
        *listeners(&self.listening) = children.iter().map(Arc::downgrade).collect();

        if !children.is_empty() {
            self.keys.get_or_init(|| {
                ENDINGS
                    .lock()
                    .unwrap_or_else(PoisonError::into_inner)
                    .listening
                    .push(Arc::downgrade(&self.listening));
                let _ = watching();
            });
            if let Some(watching) = WATCHING.get() {
                watching.catch(&KEYS);
            }
        }
    }

    /// Run `apply` over the descriptor behind `handle` — a standard stream's, or an open file's, pipe's or serial port's, under its lock. `Closed` for a handle closed, and `NotFound` for one with no descriptor a terminal `ioctl` could address.
    fn with_fd<R>(
        &self,
        handle: &Handle,
        apply: impl FnOnce(BorrowedFd<'_>) -> R,
    ) -> Result<R, Failure> {
        if self.closed(handle) {
            return Err(Failure::Closed);
        }

        match standard(handle) {
            Some(place) => {
                let owner = self.standard_stream(place).ok_or(Failure::Closed)?;

                Ok(apply(owner.fd()))
            }
            None => found(handle, |held| match &held.resource {
                Some(OsResource::File(file)) => Ok(apply(file.as_fd())),
                Some(
                    OsResource::Descriptor(fd)
                    | OsResource::Fifo(fd)
                    | OsResource::Feed { end: fd, .. },
                ) => Ok(apply(fd.as_fd())),
                Some(OsResource::Serial(port)) => Ok(apply(port.as_fd())),
                _ => Err(Failure::NotFound),
            }),
        }
    }

    /// What a write or a flush answers that `handed` on what it could: as one still held where the run is asked to end ([`Releases::ending`]) and its stream took everything, so that its caller comes to wait. A failure is told as it is.
    fn answered(&self, handed: Result<(), Failure>) -> Result<(), Failure> {
        match handed {
            Ok(()) if self.releases.ending() => Err(Failure::WouldBlock),
            handed => handed,
        }
    }

    /// Read up to `count` bytes of a stream that never waits, or ask nothing of one where `count` is none: every handle's but a regular file's, whose own read waits for the disk.
    fn stream_read(&self, io: Handle, count: u64) -> Result<Option<Box<[u8]>>, Failure> {
        if self.closed(&io) {
            return Err(Failure::Closed);
        }

        // A request for nothing reads nothing: it only asks whether the handle could be read, and never answers the end of a stream it did not look at.
        if count == 0 {
            return self
                .stream(&io, Direction::Read)
                .map(|()| Some(Box::default()));
        }

        if self.releases.ending() {
            return self
                .stream(&io, Direction::Read)
                .and(Err(Failure::WouldBlock));
        }

        let mut buffer = vec![0; count.min(READ_MAX) as usize];

        let result = match &io {
            // Standard input is shared with the terminal or the pipe that feeds it, the process's or its caller's, so its descriptor's flags are never touched; the read is gated by a zero-timeout poll instead, answering `WouldBlock` when nothing is there, which is how a shared descriptor keeps the rule that no row waits on a peer. On the raw descriptor, as the write below is, rather than through `std::io::Stdin`'s buffered reader: a request smaller than what arrived would leave the remainder in a buffer no watch can see, and a description waiting on fd 0 would stall with input already inside the process.
            Handle::Stdin => {
                let input = self.standard_stream(0).ok_or(Failure::Closed)?;
                let fd = input.fd();

                if !readable_now(fd, self.standard_fifo(0, fd)) {
                    return Err(Failure::WouldBlock);
                }

                rustix::io::read(fd, &mut buffer[..]).map_err(std::io::Error::from)
            }
            // The output streams are open to write only, as a descriptor opened to write is.
            Handle::Stdout | Handle::Stderr => return Err(bad_descriptor()),
            Handle::Held(_) => {
                return found(&io, |held| {
                    let result = match &mut held.resource {
                        Some(OsResource::Connected(socket)) => (&**socket).read(&mut buffer),
                        // A TLS read drives whatever handshake or record exchange is pending first, so its failures are `rustls`'s as well as the socket's.
                        Some(OsResource::ClientTls { conn, socket }) => {
                            let result = Stream::new(&mut **conn, &mut &**socket).read(&mut buffer);

                            return tls_read_outcome(result, buffer);
                        }
                        Some(OsResource::ServerTls { conn, socket }) => {
                            let result = Stream::new(&mut **conn, &mut &**socket).read(&mut buffer);

                            return tls_read_outcome(result, buffer);
                        }
                        Some(OsResource::Descriptor(fd) | OsResource::Feed { end: fd, .. }) => {
                            rustix::io::read(&**fd, &mut buffer[..]).map_err(std::io::Error::from)
                        }
                        // A FIFO no writer has opened reads as its end, so it is read only once a wait finds a writer's bytes or its close there.
                        Some(OsResource::Fifo(fd)) => {
                            if !readable_now(fd.as_fd(), true) {
                                return Err(Failure::WouldBlock);
                            }

                            rustix::io::read(&**fd, &mut buffer[..]).map_err(std::io::Error::from)
                        }
                        Some(OsResource::Serial(port)) => {
                            rustix::io::read(&**port, &mut buffer[..]).map_err(std::io::Error::from)
                        }
                        // A handle that is no stream is a fault, not an exhausted stream, as it is to a write.
                        _ => return Err(Failure::NotFound),
                    };

                    read_outcome(result, buffer).map_err(stream_failure)
                });
            }
        };

        read_outcome(result, buffer).map_err(stream_failure)
    }

    /// Take `bytes` for a stream that never waits and hand on what it takes now, or ask nothing of one where there are none.
    fn stream_write(&self, io: Handle, bytes: Box<[u8]>) -> Result<(), Failure> {
        let bytes = bytes.into_vec();
        // A write of nothing reaches no descriptor, so what one would answer is asked of it. One of something is answered as it is handed on, a standard stream's once it is known to be open for it.
        if bytes.is_empty() || standard(&io).is_some() {
            self.stream(&io, Direction::Write)?;
        }

        // The message is held, so a stream that takes no more of it now has taken it all the same, and the reply says so: `WouldBlock` is what is held waiting for a flush, never a write to send again.
        match standard(&io) {
            // Output's place is one and error's two: a write to input was refused above.
            Some(place) => {
                let stream = place - 1;
                let mut held = self.outbound(stream);
                taken_in(&mut held, bytes)?;

                self.answered(self.standard_handed_on(stream, &mut held))
            }
            None => self.answered(found(&io, |held| {
                taken_in(&mut held.outbound, bytes)?;

                held.handed_on()
            })),
        }
    }

    /// Whether `handle` names a stream that moves bytes in `direction` — the answer to a request of nothing, given without I/O. The standard streams are open one way each, and using one the other way is `EBADF`, as it is for a descriptor opened one way ([`open_for`]); a stream closed is `Closed`, and anything that is not a stream at all is `NotFound`.
    fn stream(&self, handle: &Handle, direction: Direction) -> Result<(), Failure> {
        if self.closed(handle) {
            return Err(Failure::Closed);
        }

        match (handle, direction) {
            (Handle::Stdin, Direction::Read)
            | (Handle::Stdout | Handle::Stderr, Direction::Write) => Ok(()),
            (Handle::Stdin | Handle::Stdout | Handle::Stderr, _) => Err(bad_descriptor()),
            (Handle::Held(_), _) => found(handle, |held| match &held.resource {
                Some(OsResource::File(file)) => open_for(&**file, direction),
                Some(
                    OsResource::Descriptor(fd)
                    | OsResource::Fifo(fd)
                    | OsResource::Feed { end: fd, .. },
                ) => open_for(fd, direction),
                // Open both ways, whatever they are.
                Some(
                    OsResource::Connected(_)
                    | OsResource::ClientTls { .. }
                    | OsResource::ServerTls { .. }
                    | OsResource::Serial(_),
                ) => Ok(()),
                _ => Err(Failure::NotFound),
            }),
        }
    }

    /// The wake pipe, read empty for a look at what it wakes, where the system gave one.
    fn looked(&self) -> Option<&WakePipe> {
        let wake = self.wake.as_ref().ok()?;
        wake.drain();

        Some(wake)
    }
}

impl Default for OsHost {
    fn default() -> Self {
        Self::new()
    }
}

/// The columns and rows of the terminal this process's standard error is, where it is one: what a drawing redrawn on it is cut to and capped by, read again whenever it draws, since a terminal is resized under it.
pub fn standard_error_size() -> Option<(u16, u16)> {
    tcgetwinsize(std::io::stderr().as_fd())
        .ok()
        .map(|size| (size.ws_col, size.ws_row))
}

/// Hand on what the host still holds of the standard streams' writes and give back every terminal still taken. The writes and the closes of files that have begun are waited for after, by whoever lets go of [`OsHost::last_writes`] last, which a disk may hold for as long as it likes: a signal ends the process there, nothing of the run being pending any more. A run drops the host after a trap is classified and before the process exits, so a program's end, by its answer, a trap or an `exit`, leaves no message it wrote to standard output or standard error unwritten that its reader would still take, and each terminal as the program found it, whether or not the program's own scope ran. What the run left unreleased is let go of first, since handing on may wait for a reader, and nothing is left to hear a signal that comes meanwhile.
impl Drop for OsHost {
    fn drop(&mut self) {
        self.releases.abandoned();
        self.listen(&[]);
        self.hand_on_standard_at_end();
        give_back_all(&self.terminals);

        // A stream the host was handed goes with the file it is, on the thread that closes that, since its disk may be asked at every close.
        if let Streams::Handed(handed) = &self.streams {
            for (file, stream) in self.files.iter().zip(handed) {
                if let Ok(Some(file)) = &*file.lock().expect(FILES) {
                    file.closing_with(Box::new(held_stream(stream).take()));
                }
            }
        }
    }
}

/// A terminal `tty_take` took: its handle, which keeps it open until it is given back, a descriptor of its own on the terminal, and the bytes that undo what the program set on it. The descriptor is the record's, so a terminal is given back however its handle went and from a thread that holds no host.
struct Taken {
    handle: Handle,
    fd: OwnedFd,
    leave: Vec<u8>,
}

/// A terminal of a run: what its first take found it as, and the takes nothing has given back, the last of them last.
///
/// **It is given back as the run first found it**, by the give that leaves it no take. What a later take finds is what another take set, or what a program the terminal was lent to left behind, an editor killed before it put its settings back among them, and neither is how its user had it. So what the first take found is kept for as long as the run lasts, and nothing read since stands for it; a setting its user changes meanwhile, through a shell the program lent the terminal to, ends with the program, as it does under Vim.
struct Terminal {
    found: Termios,
    taken: Vec<Taken>,
}

/// The terminals of a run by their devices. The name the library opens one by, `/dev/tty`, has a device of its own, so a terminal taken by it and by its path would be two here, which nothing the library offers does.
type Terminals = BTreeMap<Dev, Terminal>;

/// The signals whose default action ends the process, and which a terminal it took would outlive as the program left it.
const ENDING: [i32; 4] = [SIGTERM, SIGHUP, SIGQUIT, SIGINT];

/// The signals that ask a program to end, which a run with a release pending hears: Ctrl-C's, and what `kill`, a service manager and a system going down send.
const REQUESTS: [i32; 2] = [SIGINT, SIGTERM];

/// The signals of the keys that interrupt and quit, which a terminal sends to every process of the group in its foreground.
const KEYS: [i32; 2] = [SIGINT, SIGQUIT];

/// The children a run waits for that talk to their user ([`Running::talks_to_user`]), as its last wait stood. A key pressed while one runs is that child's ([`Endings::leave_to_children`]).
type Listening = Mutex<Vec<Weak<Running>>>;

/// The children a run waits for, held past a poison: the thread that meets a signal reads them however the program ended, and the list is replaced in one step, so it is whole wherever a panic strikes.
fn listeners(listening: &Listening) -> MutexGuard<'_, Vec<Weak<Running>>> {
    listening.lock().unwrap_or_else(PoisonError::into_inner)
}

/// The child a wait on `handle` waits for, to end or to read its input, where it is one that talks to its user.
fn listener(handle: &Handle) -> Option<Arc<Running>> {
    locked(handle, |held| match &held.resource {
        Some(OsResource::Child { running }) => Some(Arc::clone(running)),
        Some(OsResource::Feed { child, .. }) => child.upgrade(),
        _ => None,
    })
    .flatten()
    .filter(|child| child.talks_to_user())
}

/// Whether this process's group is in the foreground of its terminal, which sends its keys there and nowhere else: a signal that comes while it is not, or has no terminal, was sent by a process.
fn in_foreground() -> bool {
    std::fs::File::open(std::ffi::OsStr::from_bytes(CONTROLLING_TERMINAL)).is_ok_and(|terminal| {
        tcgetpgrp(&terminal).is_ok_and(|group| group == rustix::process::getpgrp())
    })
}

/// What a terminating signal is met with: how many runs have a release pending, which the first asks to end, the children each run waits for, whose a key is while they run, and what one that ends the process does before it, the terminals every host still holds given back, then what the last write through [`standard_error_leaving`] left written on standard error.
///
/// Its lock is taken past a poison: the thread that meets a signal reads it however the program ended, and each field is pushed to, counted or replaced in one step, so it is whole wherever a panic strikes.
struct Endings {
    pending: usize,
    listening: Vec<Weak<Listening>>,
    terminals: Vec<Weak<Mutex<Terminals>>>,
}

impl Endings {
    /// Leave `signal` to the children the runs wait for, and say whether it is theirs.
    ///
    /// **While a program waits for a child that talks to its user, or to write to one, the keys that interrupt and quit are the child's**, as a shell leaves them to the command it runs: `less` stops a search at the one that ends this program, and only the child knows what it means there. The program is asked to end where the child ended by the key ([`recording_an_end`]), so one that runs `make` stops with it. The keys stay the program's where it holds a terminal, being then what its user types to, where it waits for no such child, and once it was asked to end, when a second signal ends it whoever else hears it.
    fn leave_to_children(&self, signal: i32) -> bool {
        let theirs = KEYS.contains(&signal)
            && ASKED.get().is_none()
            && self.terminals.iter().filter_map(Weak::upgrade).all(|held| {
                terminals(&held)
                    .values()
                    .all(|terminal| terminal.taken.is_empty())
            });
        if !theirs {
            return false;
        }

        let children = self
            .listening
            .iter()
            .filter_map(Weak::upgrade)
            .flat_map(|listening| {
                listeners(&listening)
                    .iter()
                    .filter_map(Weak::upgrade)
                    .collect::<Vec<_>>()
            })
            .collect::<Vec<_>>();

        if children.is_empty() || !in_foreground() {
            return false;
        }

        // Each that hears it is told, however many there are.
        let mut left = false;
        for child in children {
            left |= child.leave(signal);
        }

        left
    }
}

/// **Nothing waits for a reader while it is held**, since a signal is met by whoever holds it next: a terminal given back is written to for [`LEAVE_WAIT`] at most, and the farewell for as long again. What the command writes on standard error is written under a lock of its own ([`FAREWELL`]).
static ENDINGS: Mutex<Endings> = Mutex::new(Endings {
    pending: 0,
    listening: Vec::new(),
    terminals: Vec::new(),
});

/// The terminating signal the runs with a release pending were asked to end by: the process's first that found one, set once.
static ASKED: OnceLock<i32> = OnceLock::new();

/// What a run has to release, as its scopes tell it ([`HostOps::releases_pending`]): while it has anything, a terminating signal asks it to end, once, where one that finds no run with anything ends the process.
#[derive(Default)]
struct Releases {
    /// How many of its scopes have a release pending.
    scopes: AtomicUsize,
    /// Whether this run has been told of the signal.
    told: AtomicBool,
    /// Whether the program asked to exit and has not waited since.
    leaving: AtomicBool,
}

impl Releases {
    /// Whether this run is asked to end, by a signal or by itself, and has not waited since, which is where it is told.
    ///
    /// **No handle answers meanwhile**: none is ready, no connection is there to accept, a read finds nothing, a write and a flush hand on what they can and answer as one still held, and a reply to come is filed though it may be there already ([`HostOps::later`]), so each caller has to wait. A driver passes over its branches again after each pass that moved one, and waits once none does, so a program whose peers always have more for it or always take more, a server under load, a copy of a long file, would otherwise be told once they are done and no sooner. What a program computes goes on.
    fn ending(&self) -> bool {
        self.leaving.load(Ordering::SeqCst)
            || (ASKED.get().is_some() && !self.told.load(Ordering::SeqCst))
    }

    /// One more scope has a release pending. The signals that ask a program to end are met by the thread from then on, and where the system refuses the thread each keeps its default action, until the release of a later scope, or a wait, finds it to be had.
    fn filed(&self) {
        if let Ok(watching) = watching() {
            watching.catch(&REQUESTS);
        }
        if self.scopes.fetch_add(1, Ordering::SeqCst) == 0 {
            ENDINGS
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .pending += 1;
        }
    }

    /// One scope fewer has one. Where that leaves no run with any, a signal this one was asked to end by and has not been told of, since it has not waited since, has nothing left to wait for, and ends the process, once `hand_on` has handed on what the host holds of the program's output, as the end of a run does.
    ///
    /// `hand_on` waits on whoever reads the output, so it is run with nothing locked and nothing pending: a signal that comes meanwhile ends the process at once. A run beside this one that came to have a release meanwhile is waited for, and this one goes on, to be told where it next waits.
    fn emptied(&self, hand_on: impl FnOnce()) {
        let before = self.scopes.fetch_sub(1, Ordering::SeqCst);
        assert_ne!(
            before, 0,
            "a scope tells that its releases have run after it told that one was pending"
        );

        if before > 1 {
            return;
        }

        let ending = |endings: &Endings| {
            ASKED
                .get()
                .copied()
                .filter(|_| endings.pending == 0 && !self.told.load(Ordering::SeqCst))
        };
        let asked = {
            let mut endings = ENDINGS.lock().unwrap_or_else(PoisonError::into_inner);
            endings.pending -= 1;

            ending(&endings)
        };
        if asked.is_none() {
            return;
        }

        hand_on();

        let endings = ENDINGS.lock().unwrap_or_else(PoisonError::into_inner);
        if let Some(signal) = ending(&endings) {
            end_by(&endings, signal);
        }
    }

    /// The run is over: what a trap left unreleased, or an embedder's row that ended the run where it was called, is pending no longer.
    fn abandoned(&self) {
        if self.scopes.swap(0, Ordering::SeqCst) > 0 {
            ENDINGS
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .pending -= 1;
        }
    }

    /// The signal this run is asked to end by, said once.
    fn asked(&self) -> Option<i32> {
        ASKED
            .get()
            .copied()
            .filter(|_| !self.told.swap(true, Ordering::SeqCst))
    }

    /// What a wait polls beside its handles while the run has something to release and has not been told. The pipe is written and never read, so it stays readable, and never closed, [`Asking`] holding both its ends, where a writer's closing is the one thing a poll of a pipe leaves out on macOS: a wait that watches it needs no `select(2)`.
    fn watched(&self, later: bool) -> Option<Polled> {
        if self.scopes.load(Ordering::SeqCst) == 0 || self.told.load(Ordering::SeqCst) {
            return None;
        }
        // Asked for here as well, since a program whose one scope waits, as a server's does, has no later release to ask at. Not beside work under way on a thread, which may be opening what the program asked for: asking takes every descriptor left for a moment, and the program would be refused its own.
        let watching = match later {
            true => WATCHING.get(),
            false => watching().ok(),
        }?;
        watching.catch(&REQUESTS);

        Some(Polled {
            owner: Owner::Shared(Arc::clone(&watching.arrivals.asking) as _),
            asked: PollFlags::IN,
            fifo: false,
        })
    }
}

/// The pipe a run hears a signal by, both its ends open for as long as the process runs.
struct Asking {
    read: std::io::PipeReader,
    write: std::io::PipeWriter,
}

impl Asking {
    /// Ask every run to end by `signal`, and say whether they are: the process asks once, and one asked by an earlier signal is asked by no other.
    fn ask(&self, signal: i32) -> bool {
        ASKED.set(signal).is_ok() && (&self.write).write_all(&[0]).is_ok()
    }
}

impl AsFd for Asking {
    fn as_fd(&self) -> BorrowedFd<'_> {
        self.read.as_fd()
    }
}

/// The code a run a signal asked to end ends with, unless the program asked one first: what a shell reports for a process the signal ended.
fn signalled(signal: i32) -> u8 {
    u8::try_from(128 + signal).expect("a terminating signal's number is below 128")
}

/// What the last write through [`standard_error_leaving`] left to be written on standard error, held by whoever of the command writes there for as long as the write goes on: a farewell is written behind a whole write or not at all, and never inside one. Taken past a poison, being replaced in one step.
static FAREWELL: Mutex<Vec<u8>> = Mutex::new(Vec::new());

/// Write `shown` on standard error and leave `farewell` as what a terminating signal arriving after it writes there (`say_farewell`).
pub fn standard_error_leaving(shown: &[u8], farewell: Vec<u8>) {
    // A write that leaves nothing needs no signal met. Where the system will not have one met, it ends the process with no farewell written.
    if !farewell.is_empty() {
        let _ = watch_endings();
    }
    let mut left = FAREWELL.lock().unwrap_or_else(PoisonError::into_inner);
    let _ = written_whole(stderr(), shown);
    *left = farewell;
}

/// Write on standard error, now, what the last write through [`standard_error_leaving`] left there, and leave nothing for a terminating signal after it: what an ending that is no signal, a panic, writes in its place.
pub fn standard_error_farewell() {
    let mut left = FAREWELL.lock().unwrap_or_else(PoisonError::into_inner);
    let _ = written_whole(stderr(), &mem::take(&mut *left));
}

/// Write the whole of `bytes` on standard error, waiting for its reader (`written_whole`), and leave the farewell as it stands.
pub fn write_standard_error(bytes: &[u8]) -> std::io::Result<()> {
    let _left = FAREWELL.lock().unwrap_or_else(PoisonError::into_inner);

    written_whole(stderr(), bytes)
}

/// Write the farewell, within [`LEAVE_WAIT`] in all: what is being written on standard error is waited for that long, and so is a reader that takes nothing, a terminal stopped by a key or a pipe nobody reads. Past it the process ends with none.
///
/// **What it holds is handed back, to be held until the process is gone**: let go sooner, whoever waits to write on standard error writes behind the farewell, a panic the farewell itself once more. `None` where the wait for it ran out.
///
/// Its descriptor's flags are another's, and a write to it may wait. A pipe is asked before each write whether it takes one, and handed no more than a ready one is sure to take. **A terminal is written to through a descriptor of the farewell's own**, opened again so that no write waits: it says it is ready with room for one byte, and a write of more would wait for the rest, with every other signal waiting behind it. One that does not open again is written none.
fn say_farewell() -> Option<MutexGuard<'static, Vec<u8>>> {
    let deadline = std::time::Instant::now() + LEAVE_WAIT;
    let left = loop {
        match FAREWELL.try_lock() {
            Ok(left) => break left,
            Err(TryLockError::Poisoned(poisoned)) => break poisoned.into_inner(),
            Err(TryLockError::WouldBlock) if std::time::Instant::now() >= deadline => return None,
            Err(TryLockError::WouldBlock) => std::thread::sleep(SHORT),
        }
    };
    if isatty(stderr()) {
        if let Ok(own) = opened_again(stderr()) {
            let _ = written_by(own.as_fd(), &left, deadline);
        }

        return Some(left);
    }
    let watched = [Watched {
        fd: stderr(),
        asked: PollFlags::OUT,
        fifo: kind(stderr()) == Some(rustix::fs::FileType::Fifo),
    }];
    let mut bytes = left.as_slice();
    while !bytes.is_empty() && ready(&watched, Some(deadline)).is_ok_and(|ready| !ready.is_empty())
    {
        let piece = &bytes[..bytes.len().min(PIPE_BUF)];
        let wrote = write_once(|| rustix::io::write(stderr(), piece).map_err(std::io::Error::from));
        let Ok(wrote) = wrote else {
            break;
        };
        bytes = &bytes[wrote..];
    }

    Some(left)
}

/// The terminal `fd` is of, opened again to be written to without waiting: a descriptor with flags of its own, where one cloned from `fd` would share them with whoever else holds it. This process's own terminal opens by the name every process has for its own, whoever it was handed by, as a user's other than its login's; another by the name the system tells.
fn opened_again(fd: BorrowedFd<'_>) -> Result<OwnedFd, rustix::io::Errno> {
    use rustix::fs::{Mode, OFlags};

    // Answered for the terminal of the process that asks. Its foreground group may be one this process cannot name, in a sandbox with a process list of its own, which `rustix` tells as `OPNOTSUPP`: the terminal is its own there too, and the name the system tells may be of no file there.
    let name = match tcgetpgrp(fd) {
        Ok(_) | Err(rustix::io::Errno::OPNOTSUPP) => CONTROLLING_TERMINAL.to_vec(),
        Err(_) => ttyname(fd, Vec::new())?.into_bytes(),
    };

    rustix::fs::open(
        name,
        OFlags::WRONLY | OFlags::NONBLOCK | OFlags::NOCTTY | OFlags::CLOEXEC,
        Mode::empty(),
    )
}

/// Standard output as the command itself writes there, its own words and no program's: nothing is buffered, and a write waits for its reader (`written_some`).
pub struct StandardOutput;

impl Write for StandardOutput {
    fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
        written_some(stdout(), bytes)
    }

    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}

/// Write what `fd` takes of `bytes`, waiting until it takes some.
///
/// **A descriptor somebody else made non-blocking is waited for.** Its flags are shared with whoever else holds it, so they are never touched, and it answers that it takes no more now, which a write of `std`'s hands on as a failure with part of the text written.
fn written_some(fd: BorrowedFd<'_>, bytes: &[u8]) -> std::io::Result<usize> {
    if bytes.is_empty() {
        return Ok(0);
    }

    loop {
        match write_once(|| rustix::io::write(fd, bytes).map_err(std::io::Error::from)) {
            Err(error) if error.kind() == std::io::ErrorKind::WouldBlock => {
                let watched = Watched {
                    fd,
                    asked: PollFlags::OUT,
                    fifo: kind(fd) == Some(rustix::fs::FileType::Fifo),
                };
                ready(&[watched], None)?;
            }
            wrote => return wrote,
        }
    }
}

/// Write the whole of `bytes` on `fd`, waiting for its reader ([`written_some`]).
fn written_whole(fd: BorrowedFd<'_>, mut bytes: &[u8]) -> std::io::Result<()> {
    while !bytes.is_empty() {
        bytes = &bytes[written_some(fd, bytes)?..];
    }

    Ok(())
}

/// Held by the thread that meets a terminating signal for as long as it runs: dropped, however the thread ends, a panic's unwinding included, it has each handler take its signal's default action itself ([`handle`]).
struct Watch(Arc<AtomicBool>);

impl Drop for Watch {
    fn drop(&mut self) {
        self.0.store(true, Ordering::SeqCst);
    }
}

/// End the process by the terminating signal its runs were asked to end by, where one came while a run had a release pending: what whoever ran a program calls once it has said how the run ended, so its parent sees the process end by that signal, and nothing the run had to say is lost. Without one it does nothing.
pub fn end_as_signalled() {
    let endings = ENDINGS.lock().unwrap_or_else(PoisonError::into_inner);
    if let Some(signal) = ASKED.get() {
        end_by(&endings, *signal);
    }
}

/// Give back every terminal a host still holds, write the farewell, and let `signal` end the process, so its parent sees it end by that signal. The first process of a container has no default action to die by, so it exits with the code a shell reports for one the signal ended.
fn end_by(endings: &Endings, signal: i32) {
    for held in endings.terminals.iter().filter_map(Weak::upgrade) {
        give_back_all(&held);
    }
    // Held until the process is gone, so nobody writes behind it.
    let _held = say_farewell();
    if rustix::process::getpid().is_init() {
        std::process::exit(i32::from(signalled(signal)));
    }
    // A signal whose default action ends the process ends it here, or aborts it.
    let _ = emulate_default_handler(signal);
}

/// How a thread waits on descriptors until one is ready or a deadline passes: [`ready`]'s signature.
type Wait = fn(&[Watched<'_>], Option<std::time::Instant>) -> Result<Vec<usize>, rustix::io::Errno>;

/// How long the thread that meets a signal lets pass before it looks again, where the system refuses its wait: soon enough for a key, and seldom enough to cost a program nothing it would notice.
const REFUSED: std::time::Duration = std::time::Duration::from_millis(20);

/// The signals that have come and nobody has met, and the pipe the runs hear by that they are asked to end.
struct Arrivals {
    /// The reading end of each signal's pipe, by the signal's place in [`ENDING`]: none blocks, so whoever looks first takes what has come.
    reads: Vec<std::io::PipeReader>,
    asking: Arc<Asking>,
}

impl Arrivals {
    /// Wait by `wait` until a signal has come.
    ///
    /// **A wait the system refuses is put off and not given up**, whatever it is refused for, memory it is short of or a sandbox that forbids the call: whoever took a terminal counts on this thread to give it back. The pipes are read all the same, since none of them blocks, so a signal is met [`REFUSED`] later at most.
    fn wait(&self, wait: Wait) {
        let watched = self
            .reads
            .iter()
            .map(|read| Watched {
                fd: read.as_fd(),
                asked: PollFlags::IN,
                fifo: true,
            })
            .collect::<Vec<_>>();
        if wait(&watched, None).is_err() {
            std::thread::sleep(REFUSED);
        }
    }

    /// Meet every signal that has come: a key's is left to the child a run waits for where it is that child's, the first that asks a program to end and finds a run with a release pending asks it, and any other ends the process.
    fn meet(&self, endings: &Endings) {
        for (signal, mut arrivals) in ENDING.into_iter().zip(&self.reads) {
            let mut byte = [0];
            // A handler writes one byte a signal, and a pipe left with no writer, its handler refused, reads as ended.
            while let Ok(read) = arrivals.read(&mut byte) {
                let met = read == 1
                    && (endings.leave_to_children(signal)
                        || REQUESTS.contains(&signal)
                            && endings.pending > 0
                            && self.asking.ask(signal));
                if !met {
                    end_by(endings, signal);
                }
            }
        }
    }
}

/// The thread that meets a terminating signal, as whoever has a signal caught reaches it.
struct Watching {
    arrivals: Arc<Arrivals>,
    /// Whether the thread has ended, and each handler takes its signal's default action itself.
    unwatched: Arc<AtomicBool>,
    /// The writing end of each signal's pipe, by the signal's place in [`ENDING`], until its handler is registered and takes it: held, since a pipe with no writer reads as one written.
    writes: Mutex<Vec<Option<std::io::PipeWriter>>>,
    /// The signals the process was started ignoring, where the system says ([`ignored`]).
    ignored: Option<u64>,
}

impl Watching {
    /// Have each of `signals` met by the thread from here on, where it is not already.
    ///
    /// **One the process was started ignoring is left ignored**, whoever would have it met. It ends nothing, so nothing has to be given back or released for it, and a child inherits that it is ignored, where it would have a handled one at its default.
    fn catch(&self, signals: &[i32]) {
        let mut writes = self.writes.lock().unwrap_or_else(PoisonError::into_inner);

        for (signal, write) in ENDING.into_iter().zip(writes.iter_mut()) {
            let ignored = self
                .ignored
                .is_some_and(|ignored| ignored & (1 << (signal - 1)) != 0);

            if signals.contains(&signal)
                && !ignored
                && let Some(write) = write.take()
            {
                handle(signal, write, &self.unwatched);
            }
        }
    }
}

/// The signals this process ignores, a bit for each from the first: asked before any handler of the host's stands, so as whoever started it left them. Linux says so among what it tells of a process in `/proc`. `None` where nothing says it, a system with no `/proc` or a sandbox that leaves it out, and each signal is then met as if it stood at its default: macOS answers `sigaction(2)` alone, which no crate the host takes asks by a safe call.
fn ignored() -> Option<u64> {
    let told = std::fs::read("/proc/self/status").ok()?;
    let ignored = told
        .split(|&byte| byte == b'\n')
        .find_map(|line| line.strip_prefix(b"SigIgn:"))?;

    u64::from_str_radix(str::from_utf8(ignored).ok()?.trim(), 16).ok()
}

/// The thread that meets a terminating signal, once somebody has asked for it and the system has given it.
static WATCHING: OnceLock<Watching> = OnceLock::new();

/// Held by whoever starts that thread, so that two who ask at once start one.
static STARTING: Mutex<()> = Mutex::new(());

/// Start, once in the process, the thread that meets a terminating signal, or answer its refusal where the system gives no thread or no pipe, which whoever asks next asks for again. A key left to a child ends nothing here ([`Endings::leave_to_children`]). Of the rest, the first `SIGINT` or `SIGTERM` that finds a run with a release pending asks it to end, as an exit does ([`HostOps::wait`]), and whoever ran it ends the process by that signal once it has ([`end_as_signalled`]). Any other the thread meets, the second among them, ends the process at once ([`end_by`]): one that comes while no run has any, or while the run asked to end computes without waiting or waits in a release. A run asked to end whose last release runs before it has waited is ended there, once what the host holds of its output is handed on ([`Releases::emptied`]).
///
/// **A signal is caught only by who needs it met, and none the process was started ignoring is** ([`Watching::catch`]). The system keeps one action a signal, and a handler replaces the one the process was started with. So a run has the two that ask a program to end caught from its first release on, [`REQUESTS`], and leaves `SIGHUP`, a terminal's closing and no request, and `SIGQUIT` as they stand; one that waits for a child that talks to its user has the two a key sends caught, [`KEYS`]; who takes a terminal, or draws a status on one, has them all caught, since it must be given back.
///
/// Each signal wakes the thread through a pipe of its own, which its handler writes with `write(2)`. A socket pair would be woken with `send(2)`, which a sandbox that forbids sending on sockets refuses, and the signal would be caught and never acted on. The thread is started before any handler is registered, a signal whose registration the system refuses, as none is known to refuse one of these, ends the process, its pipe left with no writer reading as written, and should the thread end by a panic and the process not, each handler takes that action itself ([`Watch`]), giving back no terminal and writing no farewell, so no signal is caught that nothing acts on, but one that arrives between the panic and the handlers' being told.
fn watching() -> std::io::Result<&'static Watching> {
    watching_by(ready)
}

/// [`watching`], the thread waiting by `wait`: [`ready`], and in a test a wait the system refuses.
fn watching_by(wait: Wait) -> std::io::Result<&'static Watching> {
    if let Some(started) = WATCHING.get() {
        return Ok(started);
    }
    let _starting = STARTING.lock().unwrap_or_else(PoisonError::into_inner);
    if let Some(started) = WATCHING.get() {
        return Ok(started);
    }

    let pipes = ENDING
        .iter()
        .map(|_| std::io::pipe())
        .collect::<Result<Vec<_>, _>>()?;
    let (reads, writes): (Vec<_>, Vec<_>) = pipes.into_iter().unzip();
    for read in &reads {
        unblocked(read)?;
    }
    let (read, write) = std::io::pipe()?;
    let arrivals = Arc::new(Arrivals {
        reads,
        asking: Arc::new(Asking { read, write }),
    });
    let met = Arc::clone(&arrivals);
    let ignored = ignored();
    let unwatched = Arc::new(AtomicBool::new(false));
    let watch = Watch(Arc::clone(&unwatched));

    std::thread::Builder::new().spawn(move || {
        let _watch = watch;

        loop {
            met.wait(wait);
            met.meet(&ENDINGS.lock().unwrap_or_else(PoisonError::into_inner));
        }
    })?;

    Ok(WATCHING.get_or_init(|| Watching {
        arrivals,
        unwatched,
        writes: Mutex::new(writes.into_iter().map(Some).collect()),
        ignored,
    }))
}

/// Run `record`, which records that a child has ended and answers the signal of a key left to it where that is what ended it, once every signal that came while it ran has been met, and before any that comes after is.
///
/// **A child ended by a key left to it has this process meet that key as its own**, here, where every such end passes: the run is asked to end, once however many children the key ended, and one with nothing to release is ended. Asked at the run's next wait instead, a run that computes beside the child, whose driver asks what is ready before it waits again, would be told how the child ended and never of the key.
///
/// A child that answers a key by exiting ends as the key's byte still stands in this process's pipe. Met once the end can be read, the key would be this program's, and end it for what its user meant for the child. The system signals the whole group before any of it can be seen to have ended, so what is left is for the thread of this process that was given the key to have run its handler, which a thread does before anything else once it wakes.
///
/// Both systems give a group's signal to the process's first thread where that can take it, and it waits for the guest, so it is had to wake ([`wake_joining`]), before the lock is taken. Linux lets any thread that wakes take a signal none has run yet, the lowest number first, and wakes for a child's end the thread that started the child, which is the one that calls this ([`os_child::spawn`]): it has then run the handler of a key still waiting. No standard says which thread is given a signal. Where another took the key, or a program was entered from a thread that is not the process's first, the byte may still be late, and the key ends the program, as one pressed a moment later does.
pub fn recording_an_end(record: impl FnOnce() -> Option<i32>) {
    wake_joining();

    let endings = ENDINGS.lock().unwrap_or_else(PoisonError::into_inner);
    let watching = WATCHING.get();
    if let Some(watching) = watching {
        watching.arrivals.meet(&endings);
    }

    if let (Some(key), Some(watching)) = (record(), watching)
        && ASKED.get().is_none()
        && !(endings.pending > 0 && watching.arrivals.asking.ask(key))
    {
        end_by(&endings, key);
    }
}

/// Have every terminating signal met ([`watching`]), for who leaves a terminal in a state it must be given back from, or answer why the system will not have them met.
fn watch_endings() -> std::io::Result<()> {
    watching()?.catch(&ENDING);

    Ok(())
}

/// Have `signal` write to `write`, and take its default action itself wherever `unwatched` holds. The write is registered first, so a signal the thread is not woken by is given no other action.
fn handle(signal: i32, write: std::io::PipeWriter, unwatched: &Arc<AtomicBool>) {
    if pipe::register(signal, write).is_ok() {
        flag::register_conditional_default(signal, Arc::clone(unwatched))
            .expect("a second action for a signal one is registered for takes no new handler, and the signal's name is known");
    }
}

/// The terminals of a host, held past a poison: the host's drop, which a panic's unwinding runs, and the thread that meets a terminating signal each give every one back whatever struck, and a record is pushed or removed in one step, so the list is whole wherever a panic strikes.
fn terminals(held: &Mutex<Terminals>) -> MutexGuard<'_, Terminals> {
    held.lock().unwrap_or_else(PoisonError::into_inner)
}

/// Give back every terminal still taken, the last taken first, so each take's leave bytes undo what was set over the one before it.
fn give_back_all(held: &Mutex<Terminals>) {
    let mut terminals = terminals(held);

    for terminal in terminals.values_mut() {
        while let Some(taken) = terminal.taken.pop() {
            let _ = terminal.give_back(&taken, &[]);
        }
    }
}

/// The special code that makes a key of what a terminal would act on, the platform's `_POSIX_VDISABLE`: zero on Linux, and all ones on macOS and the BSDs, where zero is the byte Ctrl with the space bar sends.
const NO_KEY: u8 = if cfg!(target_os = "linux") { 0 } else { 0xFF };

/// How long a give waits, in all, for a terminal to take what is written to it: a give runs where nothing may suspend, at a scope's release or as the process ends.
const LEAVE_WAIT: std::time::Duration = std::time::Duration::from_millis(100);

impl Terminal {
    /// Take the take `io` names off this terminal, where it is one of its own.
    fn let_go(&mut self, io: &Handle) -> Option<(&Self, Taken)> {
        let index = self.taken.iter().position(|taken| taken.handle == *io)?;
        let taken = self.taken.remove(index);

        Some((self, taken))
    }

    /// Write `held`, what the host still holds of the program's writes, and then `taken`'s leave bytes to its terminal, then, where no other take still holds that terminal, drop what it sent and nobody read and restore the settings the run found it with: the bytes go out while output processing is still off, so they reach the terminal as written. What is left unread was typed to the program, or pasted behind the key that interrupted it, and whoever reads the terminal next would take it for what its user types there, a shell for commands. A terminal that will not take them within [`LEAVE_WAIT`] keeps what it took, and its settings are restored all the same: the first thing that failed is the answer.
    fn give_back(&self, taken: &Taken, held: &[u8]) -> Result<(), Failure> {
        let fd = taken.fd.as_fd();
        let deadline = std::time::Instant::now() + LEAVE_WAIT;

        let handed_on = written_by(fd, held, deadline);
        let left = written_by(fd, &taken.leave, deadline);
        // Every take sets a terminal alike, so what the other needs of it is what it has, and what was typed is still the program's to read.
        if !self.taken.is_empty() {
            return handed_on.and(left);
        }
        let _ = tcflush(fd, QueueSelector::IFlush);
        let restored = tcsetattr(fd, OptionalActions::Now, &self.found)
            .map_err(|errno| failure_from_error(std::io::Error::from(errno)));

        handed_on.and(left).and(restored)
    }
}

/// Write the whole of `bytes` to the terminal `fd` is of: `TimedOut` where it takes no more by `deadline`, and its failure otherwise.
fn written_by(
    fd: BorrowedFd<'_>,
    mut bytes: &[u8],
    deadline: std::time::Instant,
) -> Result<(), Failure> {
    while !bytes.is_empty() {
        match write_once(|| rustix::io::write(fd, bytes).map_err(std::io::Error::from))
            .map_err(stream_failure)
        {
            Ok(taken) => bytes = &bytes[taken..],
            Err(Failure::WouldBlock) if writable_by(fd, deadline) => {}
            Err(Failure::WouldBlock) => return Err(Failure::TimedOut),
            Err(failure) => return Err(failure),
        }
    }

    Ok(())
}

/// Whether `fd` takes a write by `deadline`.
fn writable_by(fd: BorrowedFd<'_>, deadline: std::time::Instant) -> bool {
    // A terminal's descriptor, which is no FIFO.
    let watched = [Watched {
        fd,
        asked: PollFlags::OUT,
        fifo: false,
    }];

    ready(&watched, Some(deadline)).is_ok_and(|ready| !ready.is_empty())
}

/// `work`, which names a path and so waits for the disk or for whoever serves it, run off the host's thread. Nothing says ahead of it whether it will wait, so it always is.
fn on_a_path<T: Send + 'static>(
    work: impl FnOnce() -> Result<T, Failure> + Send + 'static,
) -> Later<Result<T, Failure>> {
    worked(work).map(Result::flatten)
}

/// [`on_a_path`] for work over what a directory holds, which stops short where its call is cut and answers nothing then.
fn over_a_tree<T: Send + 'static>(
    work: impl FnOnce(&Told) -> Option<Result<T, TreeFailure>> + Send + 'static,
) -> Later<Result<T, TreeFailure>> {
    worked_until(work).map(|worked| worked.map_err(TreeFailure::from).flatten())
}

/// The name a removal of `path` asks the system by, without the slashes behind it, or why `path` is not removed ([`a_removal`]).
///
/// **No link is followed, however it is written.** A system takes a link with a slash behind it for the directory it leads to: it opens that even where it is told to follow none, so a walk would empty it, and macOS removes it by that name where it is empty, and leaves the link. So what is at `path` is asked for without the slash, which says only that a directory is meant, and is refused where none is there.
fn removed_as(path: &[u8]) -> Result<&[u8], TreeFailure> {
    a_removal(path)?;

    let named = path
        .iter()
        .rposition(|&byte| byte != b'/')
        .map_or(path, |last| &path[..=last]);

    if named.len() < path.len() {
        let there = rustix::fs::statat(
            rustix::fs::CWD,
            named,
            rustix::fs::AtFlags::SYMLINK_NOFOLLOW,
        )
        .map_err(at_the_root)?;
        if rustix::fs::FileType::from_raw_mode(there.st_mode) != rustix::fs::FileType::Directory {
            return Err(Failure::NotDirectory.into());
        }
    }

    Ok(named)
}

/// Remove the directory at `path`, which holds nothing, by the name [`removed_as`] answers.
fn remove_empty(path: &[u8]) -> Result<(), TreeFailure> {
    let named = removed_as(path)?;

    Ok(std::fs::remove_dir(path_of(named)?).map_err(failure_from_error)?)
}

impl HostOps for OsHost {
    fn file_open(&self, path: Box<[u8]>, mode: Mode) -> Later<Result<Handle, Failure>> {
        let writes = self.writes.counted();

        on_a_path(move || {
            let path = path_of(&path)?;

            let mut options = std::fs::OpenOptions::new();

            match mode {
                Mode::Read => options.read(true),
                Mode::Write => options.write(true).create(true).truncate(true),
                Mode::Append => options.append(true).create(true),
                Mode::ReadWrite => options.read(true).write(true),
                Mode::Create => options.write(true).create_new(true),
                Mode::CreatePrivate => options.write(true).create_new(true).mode(0o600),
            };

            // Never as the controlling terminal, which a terminal a process leading its session opens would otherwise become, its hangup then ending the process.
            let mut open = |waiting: rustix::fs::OFlags| {
                let flags = waiting | rustix::fs::OFlags::NOCTTY;

                options.custom_flags(flags.bits().cast_signed()).open(path)
            };
            // Opened without blocking, so the open waits on no peer: a FIFO's other end, a device's carrier. What the path turns out to name decides how it is filed.
            let file = open(rustix::fs::OFlags::NONBLOCK)
                .or_else(|error| {
                    // A file somebody holds a lease on, as a file server does of one a client keeps, is refused where the open may not wait, its holder told to give it up. So it is asked again, and waits: until the holder has, or the system has taken the lease back, which it does in time.
                    let leased = error.kind() == std::io::ErrorKind::WouldBlock
                        && std::fs::metadata(path).is_ok_and(|named| named.is_file());

                    match leased {
                        true => open(rustix::fs::OFlags::empty()),
                        false => Err(error),
                    }
                })
                .map_err(|error| {
                    // Only this path's `ENXIO` says that the process has no terminal: a FIFO nobody reads answers it too.
                    match path.as_bytes() == CONTROLLING_TERMINAL
                        && is_errno(&error, rustix::io::Errno::NXIO)
                    {
                        true => Failure::NoTerminal,
                        false => failure_from_error(error),
                    }
                })?;
            let kind = file.metadata().map_err(failure_from_error)?.file_type();

            // A regular file's reads and writes are what waits for the disk: each is handed to a thread that may, so none is made not to.
            if kind.is_file() || kind.is_dir() {
                let flags = rustix::fs::fcntl_getfl(&file)
                    .map_err(std::io::Error::from)
                    .map_err(failure_from_error)?;
                rustix::fs::fcntl_setfl(&file, flags - rustix::fs::OFlags::NONBLOCK)
                    .map_err(std::io::Error::from)
                    .map_err(failure_from_error)?;

                return Ok(mint(OsResource::File(Arc::new(DiskFile::new(
                    file, writes,
                )))));
            }

            Ok(mint(match kind.is_fifo() {
                true => OsResource::Fifo(Arc::new(OwnedFd::from(file))),
                false => OsResource::Descriptor(Arc::new(OwnedFd::from(file))),
            }))
        })
    }

    fn dns_lookup(&self, host: Box<[u8]>, port: u64) -> Later<Result<Vec<Box<[u8]>>, Failure>> {
        match lookup_address(&host, port) {
            // The blocking `getaddrinfo`, run off the host's thread, and left running where the call is cut: how long it takes is a name server's to say.
            Ok(lookup) => left(move || resolved(&lookup.host, lookup.port)).map(|found| {
                found
                    .flatten()
                    .map(|found| found.into_iter().map(Vec::into_boxed_slice).collect())
            }),
            Err(failure) => Later::new(future::ready(Err(failure))),
        }
    }

    fn socket_open(&self, addr: Box<[u8]>) -> Result<Handle, Failure> {
        // The address blob is the canonical "ip:port" string `dns_lookup` answered.
        let address = match String::from_utf8_lossy(&addr).parse::<std::net::SocketAddr>() {
            Ok(address) => address,
            Err(_) => return Err(Failure::NotFound),
        };

        stream_socket(address)
            .map(|socket| mint(OsResource::Unconnected(Arc::new(socket))))
            .map_err(failure_from_error)
    }

    fn socket_connect(&self, io: Handle, addr: Box<[u8]>) -> Result<(), Failure> {
        // The address blob is the canonical "ip:port" string `dns_lookup` answered.
        let address = match String::from_utf8_lossy(&addr).parse::<std::net::SocketAddr>() {
            Ok(address) => address,
            Err(_) => return Err(Failure::NotFound),
        };

        found(&io, |held| {
            let Some(OsResource::Unconnected(socket)) = &held.resource else {
                return Err(Failure::NotFound);
            };
            let socket = Arc::clone(socket);

            // A non-blocking connect answers at once: `Ok` when the kernel completed it synchronously, as loopback often does, `EINPROGRESS` when it is under way — the socket is re-filed as connecting for a watch to wait on and `socket_finish_connect` to settle — and its refusal otherwise, on which the socket drops. `EINPROGRESS` and `EALREADY` have no `ErrorKind`, so they are matched by errno; an interrupted connect continues asynchronously by POSIX and is filed the same way.
            let (resource, answer) = match socket.connect(&SockAddr::from(address)) {
                Ok(()) => connected(socket),
                Err(error) if is_errno(&error, rustix::io::Errno::ISCONN) => connected(socket),
                Err(error)
                    if is_errno(&error, rustix::io::Errno::INVAL)
                        && stands_at(&socket, address) =>
                {
                    (None, Err(Failure::ConnectionRefused))
                }
                Err(error)
                    if is_errno(&error, rustix::io::Errno::INPROGRESS)
                        || is_errno(&error, rustix::io::Errno::ALREADY)
                        || error.kind() == std::io::ErrorKind::Interrupted =>
                {
                    (
                        Some(OsResource::Connecting(socket)),
                        Err(Failure::WouldBlock),
                    )
                }
                Err(error) => (None, Err(failure_from_error(error))),
            };
            held.resource = resource;

            answer
        })
    }

    fn socket_finish_connect(&self, io: Handle) -> Result<(), Failure> {
        found(&io, |held| {
            let socket = match &held.resource {
                Some(OsResource::Connecting(socket)) => Arc::clone(socket),
                // A connect that completed synchronously was never pending, so settling it is a no-op rather than a fault.
                Some(OsResource::Connected(_)) => return Ok(()),
                _ => return Err(Failure::NotFound),
            };

            // `SO_ERROR` is zero both while the connect is pending and after it succeeded, so a clean report is followed by asking for the peer: `ENOTCONN` is the pending answer, and the socket goes back as connecting for another poll. Neither call blocks, so the lock is held across them.
            let (resource, answer) = match socket.take_error() {
                Ok(Some(error)) | Err(error) => (None, Err(failure_from_error(error))),
                Ok(None) => match socket.peer_addr() {
                    Ok(_) => connected(socket),
                    Err(error) if is_errno(&error, rustix::io::Errno::NOTCONN) => (
                        Some(OsResource::Connecting(socket)),
                        Err(Failure::WouldBlock),
                    ),
                    Err(error) => (None, Err(failure_from_error(error))),
                },
            };
            held.resource = resource;

            answer
        })
    }

    fn tls_start(&self, io: Handle, sni: Box<[u8]>) -> Result<(), Failure> {
        let server_name = match str::from_utf8(&sni)
            .ok()
            .and_then(|name| ServerName::try_from(name.to_owned()).ok())
        {
            Some(name) => name,
            None => return Err(Failure::TlsError),
        };

        start_client_tls(&io, Arc::clone(&CLIENT_CONFIG), server_name)
    }

    fn tls_server_config(&self, cert: Box<[u8]>, key: Box<[u8]>) -> Result<Handle, Failure> {
        let certs = match rustls_pemfile::certs(&mut &cert[..]).collect::<Result<Vec<_>, _>>() {
            Ok(certs) if !certs.is_empty() => certs,
            _ => return Err(Failure::TlsError),
        };

        let key = match rustls_pemfile::private_key(&mut &key[..]) {
            Ok(Some(key)) => key,
            _ => return Err(Failure::TlsError),
        };

        let config =
            match ServerConfig::builder_with_provider(Arc::new(aws_lc_rs::default_provider()))
                .with_safe_default_protocol_versions()
                .expect("aws-lc-rs supports the default protocol versions")
                .with_no_client_auth()
                .with_single_cert(certs, key)
            {
                Ok(config) => Arc::new(config),
                Err(_) => return Err(Failure::TlsError),
            };

        Ok(mint(OsResource::TlsConfig(config)))
    }

    fn tls_start_server(&self, io: Handle, cfg: Handle) -> Result<(), Failure> {
        // The config is shared out under its own lock, let go of before the socket's is taken, and its handle keeps it for reuse.
        let config = found(&cfg, |held| match &held.resource {
            Some(OsResource::TlsConfig(config)) => Ok(Arc::clone(config)),
            _ => Err(Failure::NotFound),
        })?;

        // Built before the socket is taken, as `tls_start` builds its own, so a failure leaves the socket connected.
        let conn = match ServerConnection::new(config) {
            Ok(conn) => conn,
            Err(_) => return Err(Failure::TlsError),
        };

        found(&io, |held| {
            let Some(OsResource::Connected(socket)) = &held.resource else {
                return Err(Failure::NotFound);
            };

            // Filed with the handshake still to run, as `tls_start` files the client side.
            held.resource = Some(OsResource::ServerTls {
                conn: Box::new(conn),
                socket: Arc::clone(socket),
            });

            Ok(())
        })
    }

    fn socket_listen(&self, addr: Box<[u8]>) -> Result<Handle, Failure> {
        // The address blob is the canonical "ip:port" string `dns_lookup` answered.
        let address = match String::from_utf8_lossy(&addr).parse::<std::net::SocketAddr>() {
            Ok(address) => address,
            Err(_) => return Err(Failure::NotFound),
        };

        // The socket is filed only once it listens: a step that fails drops it, which is what leaves nothing behind.
        let listening = stream_socket(address).and_then(|socket| {
            socket.set_reuse_address(true)?;
            // Whom a listener at `::` hears is the program's to say by the address it gives, and never a setting of the machine's, which is what decides where nothing is said.
            if address.is_ipv6() {
                socket.set_only_v6(false)?;
            }
            socket.bind(&SockAddr::from(address))?;
            socket.listen(ACCEPT_QUEUE)?;

            Ok(socket)
        });

        listening
            .map(|socket| mint(OsResource::Listener(Arc::new(socket))))
            .map_err(|error| match rustix::io::Errno::from_io_error(&error) {
                // Said of the address here, and by a connect of what this machine has to connect from.
                Some(rustix::io::Errno::ADDRNOTAVAIL | rustix::io::Errno::AFNOSUPPORT) => {
                    Failure::AddressNotHere
                }
                _ => failure_from_error(error),
            })
    }

    fn socket_accept(&self, io: Handle) -> Result<Handle, Failure> {
        // The listener is non-blocking, so the accept answers at once under the lock: `WouldBlock` with nothing pending, else the stream. `accept4` hands the stream over blocking whatever the listener's flag, so it is switched here, since its reader suspends on it rather than block.
        let accepted = found(&io, |held| match &held.resource {
            Some(OsResource::Listener(_)) if self.releases.ending() => Err(Failure::WouldBlock),
            Some(OsResource::Listener(socket)) => Ok(next_connection(|| socket.accept())),
            _ => Err(Failure::NotFound),
        })?;

        accepted
            .and_then(|(stream, _)| stream.set_nonblocking(true).map(|()| stream))
            .map(|stream| mint(OsResource::Connected(Arc::new(stream))))
            .map_err(stream_failure)
    }

    fn handle_watch(&self, h: Handle, readable: bool, writable: bool) -> Handle {
        let mut asked = PollFlags::empty();
        asked.set(PollFlags::IN, readable);
        asked.set(PollFlags::OUT, writable);

        mint(OsResource::Watch { target: h, asked })
    }

    fn handle_ready(&self, on: Vec<Handle>) -> Vec<u64> {
        if self.releases.ending() {
            return Vec::new();
        }

        let wake = self.looked();
        settle_woken(&on);
        let (waits, mut ready) = self.waits(&on, std::time::Instant::now(), wake);

        // A poll the system refuses says nothing of any watch, so each reports ready, and its waiter wakes into the call that says why.
        let fired = waits
            .poll(Some(std::time::Instant::now()))
            .unwrap_or_else(|_| waits.places.clone());
        for place in fired {
            ready[place] = true;
        }

        (0..)
            .zip(ready)
            .filter_map(|(place, ready)| ready.then_some(place))
            .collect()
    }

    fn wait(&self, on: Vec<Handle>) -> Result<Waited, Refusal> {
        // Past an exit asked, what waits is a release, which hears its peers as it ever did.
        self.releases.leaving.store(false, Ordering::SeqCst);

        // A poll ends at a watch's event, at the soonest deadline, where a reply to come wakes or where a signal asks the run to end; one that ends with nothing of `on` ready looks again.
        loop {
            if let Some(signal) = self.releases.asked() {
                return Ok(Waited::Ending(signalled(signal)));
            }
            let wake = self.looked();
            settle_woken(&on);
            let (mut waits, ready) = self.waits(&on, std::time::Instant::now(), wake);
            self.listen(&waits.children);
            if ready.contains(&true) {
                return Ok(Waited::Ready);
            }
            if let (true, Err(errno)) = (waits.stranded, &self.wake) {
                return Err(Refusal(format!(
                    "the system refused the pipe that wakes a wait: {}",
                    std::io::Error::from(*errno)
                )));
            }

            waits.polled.extend(self.releases.watched(waits.later));
            let deadline = waits.deadline;
            let fired = waits.poll(deadline).map_err(|errno| {
                Refusal(format!(
                    "the system refused the wait: {}",
                    std::io::Error::from(errno)
                ))
            })?;
            if !fired.is_empty() {
                // What woke the wait may be a child a key ended, and the run is told of the key first.
                return Ok(match self.releases.asked() {
                    Some(signal) => Waited::Ending(signalled(signal)),
                    None => Waited::Ready,
                });
            }
        }
    }

    fn handle_close(&self, io: Handle) -> Answered<()> {
        match standard(&io) {
            Some(_) if self.closed(&io) => {}
            Some(place) => {
                if let Some(stream) = place.checked_sub(1) {
                    *self.outbound(stream) = VecDeque::new();
                }

                // A close answers no failure: a stream the system will not let go of is held until the process exits, its handle naming nothing all the same.
                return self.closed_standard(&io, place, self.let_go_standard(place).ok());
            }
            None => {
                // A terminal still taken is given back while its descriptor still reaches it, and what is held of its writes is dropped before, as a close drops any stream's.
                locked(&io, |held| held.outbound = VecDeque::new());
                let _ = self.tty_give(io.clone());
                if let Some(OsResource::File(file)) = let_go(&io) {
                    return Answered::Later(file.close());
                }
            }
        }

        Answered::Now(())
    }

    fn later(&self, mut reply: Later<Settled>) -> Result<Settled, Handle> {
        // Asked to end, the call waits whatever its reply, since a wait is where the run is told: filed as woken, to be looked at once it has been.
        let ending = self.releases.ending();
        let nudge = Arc::new(Nudge {
            woken: AtomicBool::new(ending),
            pipe: self.wake.as_ref().ok().map(|wake| Arc::clone(&wake.write)),
        });
        if ending {
            return Err(mint(OsResource::Later {
                reply: Awaited::new(reply),
                nudge,
            }));
        }

        match reply.poll(&mut Context::from_waker(&nudge.waker())) {
            Poll::Ready(settled) => Ok(settled),
            Poll::Pending => Err(mint(OsResource::Later {
                reply: Awaited::new(reply),
                nudge,
            })),
        }
    }

    fn settled(&self, h: Handle, cut: bool) -> Result<Option<Ended>, Refusal> {
        let filed = locked(&h, |held| {
            held.resource
                .take_if(|resource| matches!(resource, OsResource::Later { .. }))
        })
        .flatten();
        let Some(OsResource::Later { reply, nudge }) = filed else {
            return match cut {
                true => Ok(Some(Ended::Cut)),
                false => Err(Refusal(
                    "the call asks again for a reply this host does not hold".to_string(),
                )),
            };
        };

        // Looked at whether or not it was woken: a reply is free to be looked at early, and the call that asks again is the one place nothing else would. With nothing locked, since what gives the reply may reach another resource.
        nudge.woken.store(false, Ordering::Release);
        match reply.ended(cut, &mut Context::from_waker(&nudge.waker())) {
            Ok(ended) => Ok(Some(ended)),
            Err(reply) => {
                locked(&h, |held| {
                    held.resource = Some(OsResource::Later { reply, nudge });
                });

                Ok(None)
            }
        }
    }

    fn handle_read(&self, io: Handle, count: u64) -> Answered<Result<Option<Box<[u8]>>, Failure>> {
        let file = match &io {
            _ if count == 0 || self.releases.ending() => Ok(None),
            Handle::Stdin if self.closed(&io) => Ok(None),
            Handle::Stdin => self.standard_file(0),
            // Neither is open to be read, which its stream says.
            Handle::Stdout | Handle::Stderr => Ok(None),
            _ => Ok(disk_file(&io)),
        };

        match file {
            Ok(Some(file)) => file.read(count.min(READ_MAX) as usize),
            Ok(None) => Answered::Now(self.stream_read(io, count)),
            Err(failure) => Answered::Now(Err(failure)),
        }
    }

    fn handle_write(&self, io: Handle, bytes: Box<[u8]>) -> Answered<Result<(), Failure>> {
        let file = match &io {
            _ if bytes.is_empty() => Ok(None),
            // Not open to be written, which its stream says.
            Handle::Stdin => Ok(None),
            Handle::Stdout => self.standard_file(1),
            Handle::Stderr => self.standard_file(2),
            _ => Ok(disk_file(&io)),
        };

        match file {
            Ok(Some(file)) => Answered::Later(file.write(bytes)),
            Ok(None) => Answered::Now(self.stream_write(io, bytes)),
            Err(failure) => Answered::Now(Err(failure)),
        }
    }

    fn handle_flush(&self, io: Handle) -> Result<(), Failure> {
        match standard(&io) {
            Some(_) if self.closed(&io) => Err(Failure::Closed),
            // Nothing is held of input, which no write reaches.
            Some(0) => Ok(()),
            Some(place) => {
                let stream = place - 1;

                self.answered(self.standard_handed_on(stream, &mut self.outbound(stream)))
            }
            None => self.answered(found(&io, Held::handed_on)),
        }
    }

    fn handle_finish(&self, io: Handle) -> Answered<Result<(), Failure>> {
        match standard(&io) {
            Some(_) if self.closed(&io) => return Answered::Now(Err(Failure::Closed)),
            // Input has no sending half.
            Some(0) => return Answered::Now(Err(Failure::NotFound)),
            // What it is let go of by is had before it is closed to the program, so one the system refuses is still the program's to write and to finish again.
            Some(place) => {
                let stream = place - 1;
                let leaving = self
                    .standard_handed_on(stream, &mut self.outbound(stream))
                    .and_then(|()| {
                        self.let_go_standard(place)
                            .map_err(|errno| failure_from_error(std::io::Error::from(errno)))
                    });

                return match leaving {
                    Ok(leaving) => match self.closed_standard(&io, place, Some(leaving)) {
                        Answered::Now(()) => Answered::Now(Ok(())),
                        Answered::Later(closed) => Answered::Later(closed.map(Ok)),
                    },
                    Err(failure) => Answered::Now(Err(failure)),
                };
            }
            None => {}
        }

        Answered::Now(found(&io, |held| {
            // Only a connected stream has a sending half of its own, and only once what is held of its writes is handed on is it ended.
            let finishes = matches!(
                held.resource,
                Some(
                    OsResource::Connected(_)
                        | OsResource::ClientTls { .. }
                        | OsResource::ServerTls { .. }
                )
            );
            if !finishes {
                return Err(Failure::NotFound);
            }
            held.handed_on()?;

            match &mut held.resource {
                Some(OsResource::Connected(socket)) => finish(socket),
                Some(OsResource::ClientTls { conn, socket }) => finish_tls(conn, socket),
                Some(OsResource::ServerTls { conn, socket }) => finish_tls(conn, socket),
                _ => Err(Failure::NotFound),
            }
        }))
    }

    fn clock_wall(&self) -> Result<ClockReading, Refusal> {
        since_epoch(std::time::SystemTime::now()).ok_or_else(|| past_the_wire("the wall clock"))
    }

    fn clock_mono(&self) -> Result<ClockReading, Refusal> {
        reading_after(self.start.elapsed()).ok_or_else(|| past_the_wire("the monotonic clock"))
    }

    fn releases_pending(&self, pending: bool) {
        match pending {
            true => self.releases.filed(),
            // What was printed to a file is under way on a thread, which the signal would stop where it is.
            false => self.releases.emptied(|| {
                self.hand_on_standard_at_end();
                self.writes.ended();
            }),
        }
    }

    fn clock_deadline(&self, secs: i64, nanos: u64) -> Handle {
        const SECOND: u64 = 1_000_000_000;

        // Nanoseconds past a second carry into the seconds before the two are held to the clock's origin. A deadline before it has passed already, as the origin has; one past what an `Instant` holds never comes.
        let carried = i128::from(secs) + i128::from(nanos / SECOND);
        let at = match u64::try_from(carried) {
            Ok(secs) => {
                let after = std::time::Duration::from_secs(secs)
                    + std::time::Duration::from_nanos(nanos % SECOND);

                self.start.checked_add(after)
            }
            Err(_) => Some(self.start),
        };

        mint(OsResource::Deadline(at))
    }

    fn rand_word(&self) -> Result<u64, Refusal> {
        getrandom::u64().map_err(|error| Refusal(format!("the system gave no randomness: {error}")))
    }

    fn proc_args(&self) -> Result<CommandLine, Refusal> {
        // A process may be started with no argument at all, its name among them: there is then no name to answer, and none is made up.
        let (program, arguments) = self
            .args
            .split_first()
            .ok_or_else(|| Refusal("the program was started under no name".to_string()))?;

        Ok(CommandLine {
            program: program.as_slice().into(),
            arguments: arguments.iter().map(|arg| arg.as_slice().into()).collect(),
        })
    }

    fn proc_env(&self, name: Box<[u8]>) -> Option<Box<[u8]>> {
        if a_variable(&name).is_err() {
            return None;
        }

        env::var_os(std::ffi::OsStr::from_bytes(&name))
            .map(|value| value.into_encoded_bytes().into_boxed_slice())
    }

    fn proc_exit(&self, code: u8) -> ExitAsked {
        self.releases.leaving.store(true, Ordering::SeqCst);

        ExitAsked(code)
    }

    fn tty_take(&self, io: Handle, leave: Box<[u8]>) -> Result<(), Failure> {
        let leave = leave.into_vec();
        let outcome = self.with_fd(&io, |fd| {
            // Asked first, for what the system does of a process in its terminal's background that asks it: stop it until its shell brings it forward. A read stops nobody, and would find the settings the shell edits its own line with, given back later as the ones the program found. Nothing else comes of it where no output was stopped. A kernel may lack the call and still have the terminal, as gVisor's does, so whether there is one is for the read of its settings to say.
            match tcflow(fd, Action::OOn) {
                Ok(()) | Err(rustix::io::Errno::NOTTY) => {}
                Err(errno) => return Err(errno),
            }
            let current = tcgetattr(fd)?;
            let device = fstat(fd)?.st_rdev;
            // Before the terminal is changed, so no signal finds it raw with nobody to give it back, and before the records are held, which the thread that meets one takes after the lock this takes.
            if let Err(refused) = self.give_back_on_signals() {
                return Ok(Err(refused));
            }
            let mut terminals = terminals(&self.terminals);
            let terminal = terminals.entry(device).or_insert_with(|| Terminal {
                found: current,
                taken: Vec::new(),
            });
            let mut raw = terminal.found.clone();
            raw.make_raw();
            // The keys that interrupt and quit stay the system's, whichever its user set, and the system discards nothing at one: what it would drop of the program's writes is a part of a sequence or of a screen. A program suspended would leave the terminal set as the program needs it, so that key is a key.
            raw.local_modes |= LocalModes::ISIG | LocalModes::NOFLSH;
            raw.special_codes[SpecialCodeIndex::VSUSP] = NO_KEY;

            // Closed as a child starts, as every descriptor of the host's is: one held on the terminal would keep it from ending for as long as whatever the child leaves running does.
            let own = rustix::io::fcntl_dupfd_cloexec(fd, 0)?;
            tcsetattr(fd, OptionalActions::Now, &raw)?;

            // Recorded once nothing of the take can fail, since a record holds the terminal from being given back: one of a refused take would hold it until its handle closed.
            match terminal.taken.iter_mut().find(|taken| taken.handle == io) {
                Some(taken) => taken.leave = leave,
                None => terminal.taken.push(Taken {
                    handle: io.clone(),
                    fd: own,
                    leave,
                }),
            }

            Ok(Ok(()))
        });

        outcome?.map_err(terminal_failure)?
    }

    fn tty_give(&self, io: Handle) -> Result<(), Failure> {
        self.with_fd(&io, |_| ())?;

        match standard(&io) {
            // Nothing is held of input, which no write reaches.
            Some(0) => self.give(&io, &mut VecDeque::new()),
            Some(place) => self.give(&io, &mut self.outbound(place - 1)),
            None => found(&io, |held| self.give(&io, &mut held.outbound)),
        }
    }

    fn tty_size(&self, io: Handle) -> Result<TtySize, Failure> {
        match self.with_fd(&io, |fd| tcgetwinsize(fd))? {
            Ok(size) => Ok(TtySize {
                cols: size.ws_col.into(),
                rows: size.ws_row.into(),
            }),
            Err(errno) => Err(terminal_failure(errno)),
        }
    }

    fn serial_open(
        &self,
        path: Box<[u8]>,
        baud: u64,
        data_bits: u64,
        parity: SerialParity,
        stop_bits: u64,
        flow: SerialFlow,
    ) -> Later<Result<Handle, Failure>> {
        on_a_path(move || {
            // A frame or a speed outside the row's ranges is refused before the device is touched, so it can neither leave a half-configured port behind nor reset a board through the open's DTR.
            let (Some(frame), Some(speed)) = (
                serial_frame(data_bits, parity, stop_bits, flow),
                serial_speed(baud),
            ) else {
                return Err(failure_from_error(std::io::Error::from(
                    rustix::io::Errno::INVAL,
                )));
            };

            a_path(&path)?;

            SerialPort::open(&path, speed, frame)
                .map(|port| mint(OsResource::Serial(Arc::new(port))))
        })
    }

    fn serial_control(&self, io: Handle, op: SerialOp, on: bool) -> Result<(), Failure> {
        // Decided by the kind filed rather than by asking the kernel, so a handle that is not a port — a standard stream among them — is `NotFound` whatever its descriptor's driver would say.
        found(&io, |held| match &held.resource {
            Some(OsResource::Serial(port)) => port
                .control(op, on)
                .map_err(|errno| failure_from_error(std::io::Error::from(errno))),
            _ => Err(Failure::NotFound),
        })
    }

    fn serial_drain(&self, io: Handle) -> Later<Result<(), Failure>> {
        let drain = found(&io, |held| match &held.resource {
            Some(OsResource::Serial(port)) => port.drain(),
            _ => Err(Failure::NotFound),
        });

        match drain {
            // `tcdrain`, run off the host's thread, and left running where the call is cut: how long it takes is the device's to say.
            Ok(drain) => left(drain).map(|drained| {
                drained?.map_err(|errno| failure_from_error(std::io::Error::from(errno)))
            }),
            Err(failure) => Later::new(future::ready(Err(failure))),
        }
    }

    fn serial_list(&self) -> Result<Vec<Box<[u8]>>, Failure> {
        serial_devices()
            .map(|devices| devices.into_iter().map(Vec::into_boxed_slice).collect())
            .map_err(failure_from_error)
    }

    fn file_stat(&self, path: Box<[u8]>) -> Later<Result<FileStat, Failure>> {
        on_a_path(move || {
            let path = path_of(&path)?;

            let metadata = match std::fs::metadata(path) {
                Ok(metadata) => metadata,
                // Following the link found nothing, or led through a file. `symlink_metadata` tells a dangling link from a path with nothing at all, and it is the one case the `symlink` kind is reported.
                Err(error)
                    if matches!(
                        error.kind(),
                        std::io::ErrorKind::NotFound | std::io::ErrorKind::NotADirectory
                    ) =>
                {
                    return match std::fs::symlink_metadata(path) {
                        Ok(link) if link.file_type().is_symlink() => stat(FileKind::Symlink, &link),
                        _ => Err(failure_from_error(error)),
                    };
                }
                Err(error) => return Err(failure_from_error(error)),
            };

            stat(kind_of(metadata.file_type()), &metadata)
        })
    }

    fn file_link_stat(&self, path: Box<[u8]>) -> Later<Result<FileStat, Failure>> {
        on_a_path(move || {
            let metadata =
                std::fs::symlink_metadata(path_of(&path)?).map_err(failure_from_error)?;

            stat(kind_of(metadata.file_type()), &metadata)
        })
    }

    fn file_remove(&self, path: Box<[u8]>) -> Later<Result<(), Failure>> {
        on_a_path(move || std::fs::remove_file(path_of(&path)?).map_err(failure_from_error))
    }

    fn file_rename(&self, from: Box<[u8]>, to: Box<[u8]>) -> Later<Result<(), Failure>> {
        on_a_path(move || {
            std::fs::rename(path_of(&from)?, path_of(&to)?).map_err(failure_from_error)
        })
    }

    fn dir_list(&self, from: Option<Handle>, name: Box<[u8]>) -> Later<Result<Listing, Failure>> {
        // Shared out of its handle, so it stays open until what it is asked for is, whatever becomes of the handle.
        let from = from
            .map(|from| {
                found(&from, |held| match &held.resource {
                    Some(OsResource::Directory(directory)) => Ok(Arc::clone(directory)),
                    _ => Err(Failure::NotFound),
                })
            })
            .transpose();

        on_a_path(move || listing(from?.as_deref(), &name))
    }

    fn dir_create(&self, path: Box<[u8]>, private: bool) -> Later<Result<(), Failure>> {
        on_a_path(move || {
            // A private directory is its owner's alone, as a file a private create makes is; the umask narrows either further.
            let permissions = match private {
                true => 0o700,
                false => 0o777,
            };
            std::fs::DirBuilder::new()
                .mode(permissions)
                .create(path_of(&path)?)
                .map_err(failure_from_error)
        })
    }

    fn dir_remove(&self, path: Box<[u8]>, whole: bool) -> Later<Result<(), TreeFailure>> {
        over_a_tree(move |told| match whole {
            true => remove_tree(&path, told).transpose(),
            false => Some(remove_empty(&path)),
        })
    }

    fn proc_cwd(&self) -> Result<Box<[u8]>, Failure> {
        env::current_dir()
            .map(|path| path.into_os_string().into_vec().into_boxed_slice())
            .map_err(failure_from_error)
    }

    fn proc_spawn(
        &self,
        argv: Vec<Box<[u8]>>,
        cwd: Option<Box<[u8]>>,
        env: Vec<Box<[u8]>>,
        stdin: StdioMode,
        stdout: StdioMode,
        stderr: StdioMode,
    ) -> Later<Result<ChildHandles, Failure>> {
        let wirings = [stdin, stdout, stderr];
        let [stdin, stdout, stderr] = [0, 1, 2].map(|place| self.wiring(place, wirings[place]));
        let asked = Arc::new((argv, cwd, env));
        let looking = Arc::clone(&asked);

        worked(move || {
            let (argv, cwd, env) = &*looking;
            os_child::look(argv, cwd.as_deref(), env);
        })
        // Started here, as its call reads the reply: on this thread, which closes nothing until the child has let go of its copies of what this process holds, and never where the call was cut. Whatever came of the look, a thread the system refused it among it, the start answers for itself.
        .map(move |_looked| {
            let (argv, cwd, env) = &*asked;
            let Spawned {
                child,
                stdin,
                stdout,
                stderr,
            } = os_child::spawn(argv, cwd.as_deref(), env, [stdin?, stdout?, stderr?])?;

            let running = Arc::new(child);
            // Each piped stream's parent end, non-blocking already.
            let file =
                |end: Option<OwnedFd>| end.map(|end| mint(OsResource::Descriptor(Arc::new(end))));

            Ok(ChildHandles {
                stdin: stdin.map(|end| {
                    mint(OsResource::Feed {
                        end: Arc::new(end),
                        child: Arc::downgrade(&running),
                    })
                }),
                stdout: file(stdout),
                stderr: file(stderr),
                child: mint(OsResource::Child { running }),
            })
        })
    }

    fn proc_wait(&self, child: Handle) -> Result<ChildExit, Failure> {
        // Reached once a watch of the child's handle is ready, so the end is recorded; an early call leaves the handle intact and reports `WouldBlock`. Once answered — an exit, or the failure that kept the reaper from observing one — the handle is consumed.
        let end = found(&child, |held| match &held.resource {
            Some(OsResource::Child { running }) => Ok(running.end()),
            _ => Err(Failure::NotFound),
        })?;

        match end {
            Some(end) => {
                let_go(&child);

                end
            }
            None => Err(Failure::WouldBlock),
        }
    }

    fn proc_kill(&self, child: Handle) -> Result<(), Failure> {
        found(&child, |held| match &held.resource {
            Some(OsResource::Child { running }) => running.kill(),
            _ => Err(Failure::NotFound),
        })
    }
}

/// Whether `fd`, a FIFO or none as `fifo` says, would take a write now, as [`readable_now`] asks of a read; a wait the system refuses answers yes, so the write that follows says why.
fn writable_now(fd: BorrowedFd<'_>, fifo: bool) -> bool {
    ready_alone(&Watched {
        fd,
        asked: PollFlags::OUT,
        fifo,
    })
    .unwrap_or(true)
}

/// How a directory is opened to be read.
const DIRECTORY: rustix::fs::OFlags = rustix::fs::OFlags::RDONLY
    .union(rustix::fs::OFlags::DIRECTORY)
    .union(rustix::fs::OFlags::CLOEXEC);

/// An entry of a directory: its name there, and what the directory says it is, which some filesystems leave out.
struct Pending {
    name: Vec<u8>,
    kind: rustix::fs::FileType,
}

impl Pending {
    /// Whether its directory says that it is no directory itself. One it says nothing of is opened to tell.
    fn is_leaf(&self) -> bool {
        !matches!(
            self.kind,
            rustix::fs::FileType::Directory | rustix::fs::FileType::Unknown
        )
    }
}

/// A directory a walk stands in ([`walk_tree`]): the stream it was read by, whose descriptor its entries are opened and removed from, its own name in the directory above it, its path beneath the walk's root with the separator after it, and its entries not yet met, the next one last.
struct Walked {
    directory: rustix::fs::Dir,
    name: Vec<u8>,
    prefix: Vec<u8>,
    pending: Vec<Pending>,
}

/// The directory `opened` is open on, beside its entries, no `.` or `..`, sorted by name and the next one last. The directory's own order is whatever the filesystem keeps, and sorted, two listings of one agree.
///
/// It is read whole before anything in it is removed, which may have it pass over what it holds still, and by the descriptor it was opened with: a second one for the reading would be opened through the directory's `.`, which asks leave to search it, where a listing asks leave to read it alone.
fn pending_entries(opened: OwnedFd) -> rustix::io::Result<(rustix::fs::Dir, Vec<Pending>)> {
    let mut directory = rustix::fs::Dir::new(opened)?;
    let mut entries = Vec::new();

    for entry in &mut directory {
        let entry = entry?;
        let name = entry.file_name().to_bytes();
        if name != b"." && name != b".." {
            entries.push(Pending {
                name: name.to_vec(),
                kind: entry.file_type(),
            });
        }
    }
    entries.sort_by(|one, other| other.name.cmp(&one.name));

    Ok((directory, entries))
}

/// The directory `name` names in `directory`, opened to be walked, beside its entries, or `None` where it names something else. A symbolic link is something else whatever it leads to: Linux says so of one as it does of a file, and the BSDs with a code of their own.
fn entered(
    directory: impl AsFd,
    name: &[u8],
) -> rustix::io::Result<Option<(rustix::fs::Dir, Vec<Pending>)>> {
    let opened = rustix::io::retry_on_intr(|| {
        rustix::fs::openat(
            directory.as_fd(),
            name,
            DIRECTORY | rustix::fs::OFlags::NOFOLLOW,
            rustix::fs::Mode::empty(),
        )
    });

    match opened {
        Ok(beneath) => pending_entries(beneath).map(Some),
        Err(rustix::io::Errno::NOTDIR | rustix::io::Errno::LOOP | rustix::io::Errno::MLINK) => {
            Ok(None)
        }
        Err(errno) => Err(errno),
    }
}

/// Walk everything beneath a directory opened with its entries, each directory's sorted: `meet` is run at each entry with the directory it stands in, and answers whether the walk goes into it where it is a directory, and `leave` at each directory the walk went into, once all it held has been met, with the directory it stands in and its name there. A failure, either's or the walk's own, ends the walk and is answered with the path it was met at; an entry another process removed meanwhile is none, and is passed over. It answers nothing where `told` says the walk's call was cut, which it asks ahead of each entry.
///
/// Each directory is opened from the one it was found in and never through a symbolic link, and both are handed the one an entry was found in, so a name another process exchanges for a link while the walk runs leads to nothing outside the tree. A loop over the directories the walk stands in, one descriptor open for each, so the depth of a tree is its count of open descriptors and never of native frames.
fn walk_tree(
    (directory, pending): (rustix::fs::Dir, Vec<Pending>),
    told: &Told,
    mut meet: impl FnMut(BorrowedFd<'_>, &Pending) -> rustix::io::Result<bool>,
    mut leave: impl FnMut(BorrowedFd<'_>, &[u8]) -> rustix::io::Result<()>,
) -> Result<Option<()>, TreeFailure> {
    /// What came of the entry at `path`: `None` where it is gone and is passed over.
    fn came_of<T>(came: rustix::io::Result<T>, path: &[u8]) -> Result<Option<T>, TreeFailure> {
        match came {
            Ok(came) => Ok(Some(came)),
            Err(rustix::io::Errno::NOENT) => Ok(None),
            Err(errno) => Err(TreeFailure {
                failure: failure_from_error(errno.into()),
                entry: Some(path.into()),
            }),
        }
    }

    let mut walked = vec![Walked {
        directory,
        name: Vec::new(),
        prefix: Vec::new(),
        pending,
    }];

    while let Some(within) = walked.last_mut() {
        if told.cut() {
            return Ok(None);
        }

        let Some(entry) = within.pending.pop() else {
            let left = walked
                .pop()
                .expect("a walk leaves the directory it stands in");
            // Closed before it is removed, so no system is asked to remove a directory this walk holds open.
            drop(left.directory);
            // The root stands in no directory of the walk's, and is its caller's to leave.
            if let Some(above) = walked.last() {
                let path = &left.prefix[..left.prefix.len() - 1];
                let came = above
                    .directory
                    .fd()
                    .and_then(|directory| leave(directory, &left.name));
                came_of(came, path)?;
            }
            continue;
        };
        let mut path = [&within.prefix[..], &entry.name[..]].concat();
        let came = within.directory.fd().and_then(|directory| {
            match meet(directory, &entry)? && !entry.is_leaf() {
                true => entered(directory, &entry.name),
                false => Ok(None),
            }
        });
        if let Some(Some((directory, pending))) = came_of(came, &path)? {
            path.push(b'/');
            walked.push(Walked {
                directory,
                name: entry.name,
                prefix: path,
                pending,
            });
        }
    }

    Ok(Some(()))
}

/// A failure of the path a tree is named by, which is no entry of it.
fn at_the_root(errno: rustix::io::Errno) -> TreeFailure {
    failure_from_error(errno.into()).into()
}

/// The directory `name` names, opened from `from` where there is one and through no link then, as `dir_list` answers it.
fn listing(from: Option<&rustix::fs::Dir>, name: &[u8]) -> Result<Listing, Failure> {
    let failed = |errno: rustix::io::Errno| failure_from_error(errno.into());
    let (directory, entries) = match from {
        None => {
            let path = path_of(name)?;
            rustix::io::retry_on_intr(|| {
                rustix::fs::openat(rustix::fs::CWD, path, DIRECTORY, rustix::fs::Mode::empty())
            })
            .and_then(pending_entries)
            .map_err(failed)?
        }
        Some(from) => {
            an_entry(name)?;
            from.fd()
                .and_then(|from| entered(from, name))
                .map_err(failed)?
                .ok_or(Failure::NotDirectory)?
        }
    };
    let opened = directory.fd().map_err(failed)?;
    let mut names = Vec::with_capacity(entries.len());
    let mut directories = Vec::new();

    for (place, entry) in (0..).zip(entries.into_iter().rev()) {
        let is_directory = match entry.kind {
            // Where the system will not tell either, it is answered as one, and opening it says why.
            rustix::fs::FileType::Unknown => !rustix::fs::statat(
                opened,
                &entry.name[..],
                rustix::fs::AtFlags::SYMLINK_NOFOLLOW,
            )
            .is_ok_and(|stat| {
                rustix::fs::FileType::from_raw_mode(stat.st_mode) != rustix::fs::FileType::Directory
            }),
            kind => kind == rustix::fs::FileType::Directory,
        };
        if is_directory {
            directories.push(place);
        }
        names.push(entry.name.into_boxed_slice());
    }

    Ok(Listing {
        handle: (!directories.is_empty()).then(|| mint(OsResource::Directory(Arc::new(directory)))),
        names,
        directories,
    })
}

/// Remove what `name` names in `directory` where that takes no walk, and say whether it is gone: a directory that holds nothing, and what is no directory, a symbolic link among it, as itself.
///
/// **What cannot go is refused before anything it holds is removed.** A walk is for a directory that is full, which a system says by two numbers, `ENOTEMPTY` and `EEXIST`, and asks last. Whatever else it refuses, it refuses without asking what the directory holds, and that is answered as it is. `EPERM` is among them: Linux says it of another's directory in a shared one such as `/tmp`, and of one marked immutable, before it says that a disk is mounted there, so a walk would empty the disk. An old `sshfs` says it of a full directory too, which is then refused with nothing lost.
fn removed(directory: impl AsFd, name: &[u8]) -> rustix::io::Result<bool> {
    let directory = directory.as_fd();

    match rustix::fs::unlinkat(directory, name, rustix::fs::AtFlags::REMOVEDIR) {
        Ok(()) => Ok(true),
        Err(rustix::io::Errno::NOTDIR) => {
            rustix::fs::unlinkat(directory, name, rustix::fs::AtFlags::empty()).map(|()| true)
        }
        Err(rustix::io::Errno::NOTEMPTY | rustix::io::Errno::EXIST) => Ok(false),
        Err(errno) => Err(errno),
    }
}

/// Remove what is at `path`, by the name [`removed_as`] answers, a directory with everything it holds. Each entry is removed from the directory it was found in, where a removal by names would ask a name twice and another process could exchange it for a link in between. The standard library's `remove_dir_all` walks alike, and says nothing of the entry that stopped it.
fn remove_tree(path: &[u8], told: &Told) -> Result<Option<()>, TreeFailure> {
    let named = removed_as(path)?;

    if removed(rustix::fs::CWD, named).map_err(at_the_root)? {
        return Ok(Some(()));
    }
    let Some(root) = entered(rustix::fs::CWD, named).map_err(at_the_root)? else {
        return Err(Failure::NotDirectory.into());
    };

    let walked = walk_tree(
        root,
        told,
        |directory, entry| match entry.is_leaf() {
            true => rustix::fs::unlinkat(directory, &entry.name[..], rustix::fs::AtFlags::empty())
                .map(|()| false),
            false => removed(directory, &entry.name).map(|gone| !gone),
        },
        |directory, name| rustix::fs::unlinkat(directory, name, rustix::fs::AtFlags::REMOVEDIR),
    )?;
    if walked.is_none() {
        return Ok(None);
    }

    match rustix::fs::unlinkat(rustix::fs::CWD, named, rustix::fs::AtFlags::REMOVEDIR) {
        Ok(()) | Err(rustix::io::Errno::NOENT) => Ok(Some(())),
        Err(errno) => Err(at_the_root(errno)),
    }
}

/// What `fd` is, or nothing where it cannot be told. Asked once of a standard stream ([`OsHost::standard_kind`]) and of no other descriptor, whose kind the host knows where it opens or makes one. Linux answers by what it knows already, since the disk a file lies on may be long in answering, and one with no such question, as every other system, is asked the plain one.
fn kind(fd: BorrowedFd<'_>) -> Option<rustix::fs::FileType> {
    #[cfg(target_os = "linux")]
    {
        let known = rustix::fs::AtFlags::EMPTY_PATH | rustix::fs::AtFlags::STATX_DONT_SYNC;
        if let Ok(stat) = rustix::fs::statx(fd, c"", known, rustix::fs::StatxFlags::TYPE) {
            return Some(rustix::fs::FileType::from_raw_mode(stat.stx_mode.into()));
        }
    }

    fstat(fd)
        .ok()
        .map(|stat| rustix::fs::FileType::from_raw_mode(stat.st_mode))
}

/// Whether `one` and `other` are open on one file. Two whose file cannot be told are taken to be apart. Asked as [`kind`] asks, of what the system knows already.
fn is_one_file(one: BorrowedFd<'_>, other: BorrowedFd<'_>) -> bool {
    #[cfg(target_os = "linux")]
    {
        let known = |fd: BorrowedFd<'_>| {
            let known = rustix::fs::AtFlags::EMPTY_PATH | rustix::fs::AtFlags::STATX_DONT_SYNC;

            rustix::fs::statx(fd, c"", known, rustix::fs::StatxFlags::INO)
                .ok()
                .map(|stat| (stat.stx_dev_major, stat.stx_dev_minor, stat.stx_ino))
        };
        if let Some(one) = known(one) {
            return known(other) == Some(one);
        }
    }

    let told = |fd: BorrowedFd<'_>| fstat(fd).ok().map(|stat| (stat.st_dev, stat.st_ino));

    told(one).is_some_and(|one| told(other) == Some(one))
}

/// Whether a descriptor of this `kind` is a pipe or a socket, of which a ready poll promises only `PIPE_BUF` bytes of room; one whose kind cannot be told is taken to be one, which only bounds its writes.
fn pipe_or_socket(kind: Option<rustix::fs::FileType>) -> bool {
    matches!(
        kind,
        None | Some(rustix::fs::FileType::Fifo | rustix::fs::FileType::Socket)
    )
}

/// Whether `fd` has input to read right now: a wait for `IN` that ends at once ([`ready`]), with a hang-up or an error counting as readable, since a read then answers at once with the end of the stream or the fault. A wait the system refuses answers `true`, so the read runs and reports the fault itself.
fn readable_now(fd: BorrowedFd<'_>, fifo: bool) -> bool {
    ready_alone(&Watched {
        fd,
        asked: PollFlags::IN,
        fifo,
    })
    .unwrap_or(true)
}

/// Whether `error` carries the OS errno `errno` — the read for the connect statuses that have no `ErrorKind`.
fn is_errno(error: &std::io::Error, errno: rustix::io::Errno) -> bool {
    error.raw_os_error() == Some(errno.raw_os_error())
}

/// The failure `errno` is where a terminal was asked for its settings or its size: `NoTerminal` for a descriptor that is none, which Linux says by `ENOTTY` and macOS by that or `ENODEV`. A serial port answers `ENOTTY` of a line it does not have, so the number is read so by a terminal's rows and by a port's open alone, which asks its path the same.
pub fn terminal_failure(errno: rustix::io::Errno) -> Failure {
    match errno {
        rustix::io::Errno::NOTTY | rustix::io::Errno::NODEV => Failure::NoTerminal,
        _ => failure_from_error(std::io::Error::from(errno)),
    }
}

/// The failure a TLS stream's read or write reports: `rustls`'s own errors — a failed verification, a protocol violation, a plaintext peer — arrive wrapped in an `InvalidData` error and are read as [`refused_by_rustls`] reads them, and everything else is the socket's, mapped as every other stream maps it.
fn tls_failure(error: std::io::Error) -> Failure {
    match error
        .get_ref()
        .and_then(|inner| inner.downcast_ref::<rustls::Error>())
    {
        Some(refused) => refused_by_rustls(refused),
        None => stream_failure(error),
    }
}

/// The failure an error of `rustls`'s is: what is wrong with the peer's certificate where that is something its reader can mend or mistrust, and `TlsError` otherwise. An authority's certificate served as a server's, which `openssl req -x509` makes unless told not to, is refused before anyone is asked who vouches for it, and `rustls` hands that on as its verifier's own error.
fn refused_by_rustls(error: &rustls::Error) -> Failure {
    let rustls::Error::InvalidCertificate(why) = error else {
        return Failure::TlsError;
    };

    match why {
        CertificateError::Expired
        | CertificateError::ExpiredContext { .. }
        | CertificateError::NotValidYet
        | CertificateError::NotValidYetContext { .. } => Failure::CertificateNotCurrent,
        CertificateError::NotValidForName | CertificateError::NotValidForNameContext { .. } => {
            Failure::CertificateForAnother
        }
        CertificateError::UnknownIssuer => Failure::CertificateUntrusted,
        CertificateError::Other(OtherError(why))
            if why.downcast_ref::<webpki::Error>() == Some(&webpki::Error::CaUsedAsEndEntity) =>
        {
            Failure::CertificateUntrusted
        }
        _ => Failure::TlsError,
    }
}

/// A TLS read's outcome as the row's reply: a peer that closed without `close_notify`, inside the handshake or after it, is `TlsError` and not the end of the stream, since only the alert says the stream ended where its sender meant it to and a reader that ends with the stream would take what arrived for the whole (RFC 9112 §9.8); the rest as [`tls_failure`] maps it.
fn tls_read_outcome(
    result: std::io::Result<usize>,
    buffer: Vec<u8>,
) -> Result<Option<Box<[u8]>>, Failure> {
    match result {
        Err(error) if error.kind() == std::io::ErrorKind::UnexpectedEof => Err(Failure::TlsError),
        Err(error) => Err(tls_failure(error)),
        Ok(_) => read_outcome(result, buffer).map_err(stream_failure),
    }
}

/// The path `bytes` spell, or why they spell none ([`a_path`]).
fn path_of(bytes: &[u8]) -> Result<&std::ffi::OsStr, Failure> {
    a_path(bytes).map(|()| std::ffi::OsStr::from_bytes(bytes))
}

/// Whether `stream` is open to move bytes in `direction`, as the system holds it of the descriptor itself: `EBADF` where it is open the other way alone.
fn open_for(stream: impl AsFd, direction: Direction) -> Result<(), Failure> {
    let other = match direction {
        Direction::Read => rustix::fs::OFlags::WRONLY,
        Direction::Write => rustix::fs::OFlags::RDONLY,
    };
    let opened = rustix::fs::fcntl_getfl(stream)
        .map_err(std::io::Error::from)
        .map_err(failure_from_error)?;

    match opened & rustix::fs::OFlags::ACCMODE == other {
        true => Err(bad_descriptor()),
        false => Ok(()),
    }
}

/// `EBADF`: a stream used in a direction it is not open for.
fn bad_descriptor() -> Failure {
    failure_from_error(std::io::Error::from(rustix::io::Errno::BADF))
}

/// One write attempt's reply, how many bytes it took, retried while an interruption stops it before any progress. A descriptor that takes nothing of a nonempty buffer and reports nothing is an error, which is told as `WroteNothing`, never a success its caller would offer the same bytes again forever.
pub fn write_once(mut write: impl FnMut() -> std::io::Result<usize>) -> std::io::Result<usize> {
    loop {
        match write() {
            Ok(0) => return Err(std::io::ErrorKind::WriteZero.into()),
            Ok(accepted) => return Ok(accepted),
            Err(error) if error.kind() == std::io::ErrorKind::Interrupted => {}
            Err(error) => return Err(error),
        }
    }
}

/// The next connection `accept` answers, past each one lost in the queue ([`LOST_IN_THE_QUEUE`]) and each interruption. What the listener answers of itself, an empty queue among it, is the answer.
fn next_connection<C>(mut accept: impl FnMut() -> std::io::Result<C>) -> std::io::Result<C> {
    loop {
        let answer = accept();
        let passed = answer.as_ref().is_err_and(|error| {
            error.kind() == std::io::ErrorKind::Interrupted
                || LOST_IN_THE_QUEUE
                    .iter()
                    .any(|lost| error.raw_os_error() == Some(lost.raw_os_error()))
        });
        if !passed {
            return answer;
        }
    }
}

/// `held` written through `write`, a write attempt at a time, until nothing is held: `WouldBlock` where a descriptor takes no more now, and the failure of an attempt as [`write_once`] answers it.
fn drained(
    held: &mut VecDeque<u8>,
    mut write: impl FnMut(&[u8]) -> std::io::Result<usize>,
) -> Result<(), Failure> {
    while !held.is_empty() {
        let (front, _) = held.as_slices();
        let wrote = write_once(|| write(front)).map_err(stream_failure)?;
        held.drain(..wrote);
    }

    Ok(())
}

/// [`drained`] for a TLS stream: its plaintext taken into `rustls` as far as its buffer holds it, and the records then pushed to the socket as [`flush_tls`] pushes them, round after round while each takes something: `Ok` once nothing is held and `rustls` holds no record. A write completes a pending handshake first and takes no plaintext until it has, so a stream still shaking hands keeps its plaintext held.
fn tls_drained<C, Data>(
    held: &mut VecDeque<u8>,
    conn: &mut C,
    mut socket: &Socket,
) -> Result<(), Failure>
where
    C: DerefMut + Deref<Target = ConnectionCommon<Data>>,
    Data: SideData,
{
    loop {
        let before = held.len();
        // `rustls` takes plaintext while its handshake is under way and keeps it until a later call ends that, so none is handed to it before then: what it kept would be told as sent, and lost where the program closes.
        if !held.is_empty() {
            handshaken(conn, socket)?;
        }
        while !held.is_empty() {
            let (front, _) = held.as_slices();
            match Stream::new(&mut *conn, &mut socket).write(front) {
                // `rustls`'s buffer is full: its records go first.
                Ok(0) => break,
                Ok(taken) => {
                    held.drain(..taken);
                }
                Err(error) if error.kind() == std::io::ErrorKind::Interrupted => {}
                Err(error) if error.kind() == std::io::ErrorKind::WouldBlock => break,
                Err(error) => return Err(tls_failure(error)),
            }
        }
        flush_tls(conn, socket)?;

        if held.is_empty() {
            return Ok(());
        }
        if held.len() == before {
            return Err(Failure::WouldBlock);
        }
    }
}

/// Run a TLS stream's handshake as far as its socket carries it: `WouldBlock` while it is under way, which a watch of the stream wakes for, and `TlsError` where the peer ended inside it, as a read there answers.
///
/// `rustls` answers `Ok` for part of a handshake as well as for the whole, so it is asked until it says the handshake is over or the socket has nothing more.
fn handshaken<Data>(conn: &mut ConnectionCommon<Data>, mut socket: &Socket) -> Result<(), Failure> {
    while conn.is_handshaking() {
        match conn.complete_io(&mut socket) {
            Ok((0, 0)) => return Err(Failure::TlsError),
            Ok(_) => {}
            Err(error) => {
                return Err(match error.kind() {
                    std::io::ErrorKind::WouldBlock => Failure::WouldBlock,
                    std::io::ErrorKind::UnexpectedEof => Failure::TlsError,
                    _ => tls_failure(error),
                });
            }
        }
    }

    Ok(())
}

/// Push a TLS stream's pending records to its socket until `rustls` holds none: `WouldBlock` when the socket takes no more, which a watch finds writable once it can, and a failure as [`tls_failure`] maps it.
fn flush_tls<Data>(conn: &mut ConnectionCommon<Data>, mut socket: &Socket) -> Result<(), Failure> {
    while conn.wants_write() {
        match conn.write_tls(&mut socket) {
            Ok(_) => {}
            Err(error) if error.kind() == std::io::ErrorKind::Interrupted => {}
            Err(error) if error.kind() == std::io::ErrorKind::WouldBlock => {
                return Err(Failure::WouldBlock);
            }
            Err(error) => return Err(tls_failure(error)),
        }
    }

    Ok(())
}

/// Whether the port `socket` is connected from is the very one at `address`, on this machine: what macOS will not connect, and says with an errno that says nothing of it, where Linux connects the socket to itself ([`connected`]). The system has given the socket its port by then, and where the connect is refused, no address.
fn stands_at(socket: &Socket, address: std::net::SocketAddr) -> bool {
    socket
        .local_addr()
        .ok()
        .and_then(|here| here.as_socket())
        .is_some_and(|here| {
            here.port() == address.port()
                && (here.ip().is_unspecified() || here.ip() == address.ip())
        })
}

/// What a connect that was made comes to: the connected socket, or `ConnectionRefused` where the socket is its own peer, and is dropped.
///
/// The system picks the port a connect is made from, and may pick the very one it is made to, where nobody listens on this machine: the two openings then meet and the socket is connected to itself, reading back what it writes. A program that asks again until its server is up comes to that within some thousands of tries. Nobody listened, which is what a refusal says. It is closed by a reset, since the port it stands on is the one the server is to listen at: closed as any other, it would leave the system holding that port for a minute, and the server refused it.
fn connected(socket: Arc<Socket>) -> (Option<OsResource>, Result<(), Failure>) {
    // An end the system no longer names is of a connection already over, which its first read says.
    let itself = matches!(
        (socket.local_addr(), socket.peer_addr()),
        (Ok(here), Ok(there)) if here == there
    );

    match itself {
        true => {
            let refused = socket
                .set_linger(Some(std::time::Duration::ZERO))
                .map_or_else(failure_from_error, |()| Failure::ConnectionRefused);

            (None, Err(refused))
        }
        false => (Some(OsResource::Connected(socket)), Ok(())),
    }
}

/// End `socket`'s sending half, leaving it to read what its peer still sends. A connection that is over by then, as one its peer reset is, has nobody to be told of the end: the system answers `ENOTCONN`, which is said as `BrokenPipe`, what a write there comes to once the reset itself was told.
fn finish(socket: &Socket) -> Result<(), Failure> {
    socket
        .shutdown(std::net::Shutdown::Write)
        .map_err(|error| match error.kind() {
            std::io::ErrorKind::NotConnected => Failure::BrokenPipe,
            _ => failure_from_error(error),
        })
}

/// End a TLS stream's sending half, once its handshake is over, since neither end makes one with a socket that sends nothing more, and what the peer sends is still to be read: its closure alert, drained as [`flush_tls`] drains, and then the socket's own. `rustls` queues the alert once however often it is asked, so a call retried after `WouldBlock` drains what the first one left.
fn finish_tls<Data>(conn: &mut ConnectionCommon<Data>, socket: &Socket) -> Result<(), Failure> {
    handshaken(conn, socket)?;
    conn.send_close_notify();
    flush_tls(conn, socket)?;

    finish(socket)
}

/// Whether a read of a TLS stream answers with nothing of its socket. `rustls` reads the socket for a write too, one that ends the handshake or that the socket takes nothing of, so the words a reader waits for, the peer's end or the stream's failure may be in the stream with the socket quiet.
///
/// **Never of a read that would block**, which its waiter would make again at once, and again. Words are answered whatever else the stream holds. An end and a failure are answered once the records the stream still holds are pushed, or where the read goes past them to the socket, as it does while `rustls` wants more.
fn reads_at_once<Data>(conn: &mut ConnectionCommon<Data>) -> bool {
    if conn
        .reader()
        .fill_buf()
        .is_ok_and(|words| !words.is_empty())
    {
        return true;
    }

    // Nothing was read since the last call: it is asked for the state it keeps.
    let pushed = !conn.wants_write();
    match conn.process_new_packets() {
        Ok(state) => state.peer_has_closed() && pushed,
        Err(_) => conn.wants_read() || pushed,
    }
}

/// Whether a flush of a TLS stream whose writes the host still holds answers the failure a read of it met, with nothing of its socket. `rustls` is asked for the state it keeps, nothing having been read since.
///
/// **Never of a flush that would block**, as [`reads_at_once`] of a read: a flush its socket takes nothing of comes to the failure only where `rustls` would read past it, and otherwise waits for the socket like any other.
fn fails_at_once<Data>(conn: &mut ConnectionCommon<Data>) -> bool {
    conn.wants_read() && conn.process_new_packets().is_err()
}

/// What a TLS stream's socket is watched for on behalf of a standing that asked for `asked`. While the handshake is under way `rustls`'s own demand replaces the guest's: a socket is nearly always writable, so a description suspended to write its request would spin while `rustls` was in fact waiting to read the server's reply. Afterwards the guest's interest stands, beside readiness to write whenever `rustls` still holds records to push.
///
/// `None` for a read that answers with nothing of the socket ([`reads_at_once`]), and for a write whose flush does, `holds` saying that the host still holds some of it ([`fails_at_once`]): its waiter wakes into the call. Any other write is told of nothing but its socket, which is what takes it.
fn tls_watch<Data>(
    conn: &mut ConnectionCommon<Data>,
    asked: PollFlags,
    holds: bool,
) -> Option<PollFlags> {
    let answers = asked.contains(PollFlags::IN) && reads_at_once(conn)
        || asked.contains(PollFlags::OUT) && holds && fails_at_once(conn);
    if answers {
        return None;
    }

    let read = match conn.wants_read() {
        true => PollFlags::IN,
        false => PollFlags::empty(),
    };
    let write = match conn.wants_write() {
        true => PollFlags::OUT,
        false => PollFlags::empty(),
    };

    Some(match conn.is_handshaking() {
        true => read | write,
        false => asked | write,
    })
}

/// The reply of one `handle_read`: a zero count is end of stream, a positive one the prefix it filled, an error its failure. Shared by every descriptor `handle_read` serves, the raw ones and a regular file's included, each of which tells the error as its own does.
pub fn read_outcome(
    result: std::io::Result<usize>,
    mut buffer: Vec<u8>,
) -> std::io::Result<Option<Box<[u8]>>> {
    match result {
        Ok(0) => Ok(None),
        Ok(n) => {
            buffer.truncate(n);

            Ok(Some(buffer.into_boxed_slice()))
        }
        Err(error) => Err(error),
    }
}

#[cfg(test)]
mod test_support;

#[cfg(test)]
mod device_tests;
#[cfg(all(test, target_os = "linux"))]
mod linux_device_tests;
#[cfg(test)]
mod process_tests;
#[cfg(test)]
mod socket_tests;
#[cfg(test)]
mod stream_tests;
#[cfg(test)]
mod system_tests;
