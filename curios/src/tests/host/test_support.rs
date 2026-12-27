//! The front a suite puts a host's failure before the program through: one row failing, every other answered as the mock host behind it answers, each at the row's own type, so a reply reaches the program through the adapter every host answers by.

use {
    curios_abi::{
        ChildExit, ChildHandles, Failure, FileStat, Handle, HostFront, HostOp, HostOps, Later,
        Mode, SerialFlow, SerialOp, SerialParity, StdioMode, TreeFailure, TtySize,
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

/// Each row a suite fails, its failure answered where it is the row failing and its arguments handed on to the host behind otherwise.
macro_rules! failing_rows {
    ($($row:ident: fn $name:ident($($param:ident: $type_:ty),*) -> $answer:ty;)*) => {
        $(
            fn $name(&self, $($param: $type_),*) -> Result<$answer, Failure> {
                match self.row {
                    HostOp::$row => Err(self.failure),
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
        HandleRead: fn handle_read(h: Handle, n: u64) -> Option<Box<[u8]>>;
        HandleWrite: fn handle_write(h: Handle, b: Box<[u8]>) -> ();
        HandleFlush: fn handle_flush(h: Handle) -> ();
        HandleFinish: fn handle_finish(h: Handle) -> ();
        FileOpen: fn file_open(path: Box<[u8]>, mode: Mode) -> Handle;
        FileStat: fn file_stat(path: Box<[u8]>) -> FileStat;
        FileRemove: fn file_remove(path: Box<[u8]>) -> ();
        FileRename: fn file_rename(from: Box<[u8]>, to: Box<[u8]>) -> ();
        DirCreate: fn dir_create(path: Box<[u8]>, private: bool) -> ();
        ProcCwd: fn proc_cwd() -> Box<[u8]>;
        TtyTake: fn tty_take(h: Handle, leave: Box<[u8]>) -> ();
        TtySize: fn tty_size(h: Handle) -> TtySize;
        SerialOpen: fn serial_open(path: Box<[u8]>, baud: u64, data_bits: u64, parity: SerialParity, stop_bits: u64, flow: SerialFlow) -> Handle;
        SerialList: fn serial_list() -> Vec<Box<[u8]>>;
        SerialControl: fn serial_control(h: Handle, op: SerialOp, on: bool) -> ();
        SocketOpen: fn socket_open(addr: Box<[u8]>) -> Handle;
        SocketConnect: fn socket_connect(h: Handle, addr: Box<[u8]>) -> ();
        SocketFinishConnect: fn socket_finish_connect(h: Handle) -> ();
        TlsStart: fn tls_start(h: Handle, sni: Box<[u8]>) -> ();
        SocketListen: fn socket_listen(addr: Box<[u8]>) -> Handle;
        SocketAccept: fn socket_accept(h: Handle) -> Handle;
        TlsServerConfig: fn tls_server_config(cert: Box<[u8]>, key: Box<[u8]>) -> Handle;
        ProcSpawn: fn proc_spawn(argv: Vec<Box<[u8]>>, cwd: Option<Box<[u8]>>, env: Vec<Box<[u8]>>, stdin: StdioMode, stdout: StdioMode, stderr: StdioMode) -> ChildHandles;
        ProcWait: fn proc_wait(child: Handle) -> ChildExit;
        ProcKill: fn proc_kill(child: Handle) -> ();
    }

    fn dir_list(&self, path: Box<[u8]>, whole: bool) -> Result<Vec<Box<[u8]>>, TreeFailure> {
        match self.row {
            HostOp::DirList => Err(self.failure.into()),
            _ => self.behind.dir_list(path, whole),
        }
    }

    fn dir_remove(&self, path: Box<[u8]>, whole: bool) -> Result<(), TreeFailure> {
        match self.row {
            HostOp::DirRemove => Err(self.failure.into()),
            _ => self.behind.dir_remove(path, whole),
        }
    }

    fn serial_drain(&self, h: Handle) -> Later<Result<(), Failure>> {
        match self.row {
            HostOp::SerialDrain => Later::new(future::ready(Err(self.failure))),
            _ => self.behind.serial_drain(h),
        }
    }

    fn dns_lookup(&self, host: Box<[u8]>, port: u64) -> Later<Result<Vec<Box<[u8]>>, Failure>> {
        match self.row {
            HostOp::DnsLookup => Later::new(future::ready(Err(self.failure))),
            _ => self.behind.dns_lookup(host, port),
        }
    }
}
