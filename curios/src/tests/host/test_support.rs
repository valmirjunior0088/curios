//! The front a suite puts a host's failure before the program through: one row failing, every other answered as the mock host behind it answers, each at the row's own type, so a reply reaches the program through the adapter every host answers by.

use {
    curios_abi::{
        Answered, ChildExit, ChildHandles, Failure, FileStat, Handle, HostFront, HostOp, HostOps,
        Later, Listing, Mode, SerialFlow, SerialOp, SerialParity, StdioMode, TreeFailure, TtySize,
    },
    curios_native::test_support::*,
    std::future,
};

/// A host failing every call of `row` with `failure`, and answering every other row as `behind` does.
pub struct Failing {
    pub behind: MockHost,
    pub row: HostOp,
    pub failure: Failure,
}

/// A reply that can fail, at the type its row answers it by.
trait Failed {
    fn failed(failure: Failure) -> Self;
}

impl<T> Failed for Result<T, Failure> {
    fn failed(failure: Failure) -> Self {
        Err(failure)
    }
}

impl<T: Send + 'static, E: From<Failure> + Send + 'static> Failed for Later<Result<T, E>> {
    fn failed(failure: Failure) -> Self {
        Later::new(future::ready(Err(failure.into())))
    }
}

impl<T, E: From<Failure>> Failed for Answered<Result<T, E>> {
    fn failed(failure: Failure) -> Self {
        Answered::Now(Err(failure.into()))
    }
}

/// Each row a suite fails, its failure answered where it is the row failing and its arguments handed on to the host behind otherwise.
macro_rules! failing_rows {
    ($($row:ident: fn $name:ident($($param:ident: $type_:ty),*) -> $answer:ty;)*) => {
        $(
            fn $name(&self, $($param: $type_),*) -> $answer {
                match self.row {
                    HostOp::$row => <$answer>::failed(self.failure),
                    _ => self.behind.$name($($param),*),
                }
            }
        )*
    };
}

impl HostFront for Failing {
    type Behind = MockHost;

    fn behind(&self) -> &MockHost {
        &self.behind
    }

    failing_rows! {
        HandleRead: fn handle_read(h: Handle, n: u64) -> Answered<Result<Option<Box<[u8]>>, Failure>>;
        HandleWrite: fn handle_write(h: Handle, b: Box<[u8]>) -> Answered<Result<(), Failure>>;
        HandleFlush: fn handle_flush(h: Handle) -> Result<(), Failure>;
        HandleFinish: fn handle_finish(h: Handle) -> Answered<Result<(), Failure>>;
        FileOpen: fn file_open(path: Box<[u8]>, mode: Mode) -> Later<Result<Handle, Failure>>;
        FileStat: fn file_stat(path: Box<[u8]>) -> Later<Result<FileStat, Failure>>;
        FileRemove: fn file_remove(path: Box<[u8]>) -> Later<Result<(), Failure>>;
        FileRename: fn file_rename(from: Box<[u8]>, to: Box<[u8]>) -> Later<Result<(), Failure>>;
        DirCreate: fn dir_create(path: Box<[u8]>, private: bool) -> Later<Result<(), Failure>>;
        ProcCwd: fn proc_cwd() -> Result<Box<[u8]>, Failure>;
        TtyTake: fn tty_take(h: Handle, leave: Box<[u8]>) -> Result<(), Failure>;
        TtySize: fn tty_size(h: Handle) -> Result<TtySize, Failure>;
        SerialOpen: fn serial_open(path: Box<[u8]>, baud: u64, data_bits: u64, parity: SerialParity, stop_bits: u64, flow: SerialFlow) -> Later<Result<Handle, Failure>>;
        SerialList: fn serial_list() -> Result<Vec<Box<[u8]>>, Failure>;
        SerialControl: fn serial_control(h: Handle, op: SerialOp, on: bool) -> Result<(), Failure>;
        SocketOpen: fn socket_open(addr: Box<[u8]>) -> Result<Handle, Failure>;
        SocketConnect: fn socket_connect(h: Handle, addr: Box<[u8]>) -> Result<(), Failure>;
        SocketFinishConnect: fn socket_finish_connect(h: Handle) -> Result<(), Failure>;
        TlsStart: fn tls_start(h: Handle, sni: Box<[u8]>) -> Result<(), Failure>;
        SocketListen: fn socket_listen(addr: Box<[u8]>) -> Result<Handle, Failure>;
        SocketAccept: fn socket_accept(h: Handle) -> Result<Handle, Failure>;
        TlsServerConfig: fn tls_server_config(cert: Box<[u8]>, key: Box<[u8]>) -> Result<Handle, Failure>;
        ProcSpawn: fn proc_spawn(argv: Vec<Box<[u8]>>, cwd: Option<Box<[u8]>>, env: Vec<Box<[u8]>>, stdin: StdioMode, stdout: StdioMode, stderr: StdioMode) -> Later<Result<ChildHandles, Failure>>;
        ProcWait: fn proc_wait(child: Handle) -> Result<ChildExit, Failure>;
        ProcKill: fn proc_kill(child: Handle) -> Result<(), Failure>;
        FileLinkStat: fn file_link_stat(path: Box<[u8]>) -> Later<Result<FileStat, Failure>>;
        DirList: fn dir_list(from: Option<Handle>, name: Box<[u8]>) -> Later<Result<Listing, Failure>>;
        DirRemove: fn dir_remove(path: Box<[u8]>, whole: bool) -> Later<Result<(), TreeFailure>>;
        SerialDrain: fn serial_drain(h: Handle) -> Later<Result<(), Failure>>;
        DnsLookup: fn dns_lookup(host: Box<[u8]>, port: u64) -> Later<Result<Vec<Box<[u8]>>, Failure>>;
    }
}
