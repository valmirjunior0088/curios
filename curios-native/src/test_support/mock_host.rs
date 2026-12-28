use {
    crate::{
        CONTROLLING_TERMINAL, Direction, Turns, a_path, a_program, a_removal, a_variable, in_turns,
        lookup_address, serial_frame, serial_speed,
    },
    curios_abi::{
        Answered, Awaited, ChildExit, ChildHandles, ClockReading, ClosedCode, CommandLine, Ended,
        ErrnoCodes, ExitAsked, Failure, FileKind, FileStat, Handle, HostOps, Later, Mode, Refusal,
        SerialFlow, SerialOp, SerialParity, Settled, StdioMode, Told, TreeFailure, TtySize, Waited,
    },
    std::{
        collections::{BTreeSet, HashMap, VecDeque},
        future,
        num::NonZeroU32,
        pin::Pin,
        sync::{
            Arc, Condvar, Mutex,
            atomic::{AtomicBool, Ordering},
        },
        task::{Context, Poll, Wake, Waker},
        time::Duration,
    },
};

/// The in-memory disk: files as `path → contents` and the set of directories. Seeding a file implies every directory above it, so a seeded tree can be walked, listed and removed as a real one is. The root is not in the set: it always exists, spelled [`ROOT`] when named and as the empty parent `parent_of` gives an absolute path's first component, so an absolute path is filed and found as a relative one is.
///
/// **A path is the bytes it is spelled in.** The system reads `./x`, `a//x` and `x/` as the paths they mean, and this disk finds nothing at them that was not made by that spelling, so a program that writes one is run against the native host.
#[derive(Default)]
struct MockDisk {
    files: HashMap<Vec<u8>, Vec<u8>>,
    dirs: BTreeSet<Vec<u8>>,
}

/// A lock of the mock's is poisoned only by a panic of the test that holds it, which has failed, and nothing reads the mock after it.
const UNPOISONED: &str = "a lock of the mock's is poisoned only by a test that has failed";

/// The root directory as a path names it. Its children have the empty parent, since the separator before them is the whole of it.
const ROOT: &[u8] = b"/";

/// One serial open as the scripted host records it: the path and `[baud, data_bits, parity, stop_bits, flow]`.
type SerialOpen = (Vec<u8>, [u64; 5]);

/// The path above `path` — the bytes before its last `/` — or `None` for a bare name.
fn parent_of(path: &[u8]) -> Option<&[u8]> {
    path.iter()
        .rposition(|&byte| byte == b'/')
        .map(|slash| &path[..slash])
}

impl MockDisk {
    /// Record `path` and every directory above it as directories.
    fn imply_dirs(&mut self, mut path: &[u8]) {
        while let Some(parent) = parent_of(path) {
            if parent.is_empty() {
                break;
            }

            self.dirs.insert(parent.to_vec());
            path = parent;
        }
    }

    /// Whether `path` is a directory: the root, or one recorded.
    fn is_dir(&self, path: &[u8]) -> bool {
        path == ROOT || self.dirs.contains(path)
    }

    /// Refuse a `path` that leads through a file, as the system refuses it to every row alike, whatever is asked of it.
    fn led_to(&self, path: &[u8]) -> Result<(), Failure> {
        let mut above = std::iter::successors(parent_of(path), |path| parent_of(path));

        match above.any(|path| self.files.contains_key(path)) {
            true => Err(Failure::NotDirectory),
            false => Ok(()),
        }
    }

    /// Refuse a `path` nothing can be made at, as the OS refuses it to a writing `file_open`, a `file_rename` and a `dir_create` alike: `NotDirectory` beneath a file, and `NotFound` under a directory that is not there and at an empty path, which names nothing. A bare name has no parent to miss, and an empty parent is the root, which is always there.
    fn placed(&self, path: &[u8]) -> Result<(), Failure> {
        if path.is_empty() {
            return Err(Failure::NotFound);
        }
        let Some(parent) = parent_of(path).filter(|parent| !parent.is_empty()) else {
            return Ok(());
        };
        self.led_to(path)?;

        match self.dirs.contains(parent) {
            true => Ok(()),
            false => Err(Failure::NotFound),
        }
    }

    /// Refuse a `path` no file can be written at: one [`placed`](Self::placed) refuses, and a directory's own, which is `IsDirectory`.
    fn writable(&self, path: &[u8]) -> Result<(), Failure> {
        match self.is_dir(path) {
            true => Err(Failure::IsDirectory),
            false => self.placed(path),
        }
    }

    /// The names directly inside directory `dir`, files and directories alike, in byte order.
    fn children(&self, dir: &[u8]) -> Vec<Vec<u8>> {
        let dir = match dir == ROOT {
            true => &[][..],
            false => dir,
        };
        let name_in = |path: &[u8]| -> Option<Vec<u8>> {
            (parent_of(path) == Some(dir)).then(|| path[dir.len() + 1..].to_vec())
        };

        self.files
            .keys()
            .chain(self.dirs.iter())
            .filter_map(|path| name_in(path))
            .collect::<BTreeSet<_>>()
            .into_iter()
            .collect()
    }

    /// Every path beneath directory `dir`, relative to it: a directory before what it holds, and each directory's names in byte order, as [`children`](Self::children) gives them.
    fn tree(&self, dir: &[u8]) -> Vec<Vec<u8>> {
        let root = match dir == ROOT {
            true => &[][..],
            false => dir,
        };
        let mut paths = Vec::new();
        // The paths still to list, the next one last: a directory's names are put after it, so they come before its siblings.
        let mut pending = self.children(dir);
        pending.reverse();
        while let Some(relative) = pending.pop() {
            let whole = [root, b"/", &relative[..]].concat();
            if self.dirs.contains(&whole[..]) {
                pending.extend(
                    self.children(&whole)
                        .into_iter()
                        .rev()
                        .map(|name| [&relative[..], b"/", &name[..]].concat()),
                );
            }
            paths.push(relative);
        }

        paths
    }
}

/// The disk behind a shared lock. A live [`MockHost`] writes it during the run; the [`MockIo`] handle a test holds reads it back afterwards. `clone` shares the one underlying disk.
#[derive(Clone)]
struct MockFileSystem {
    inner: Arc<Mutex<MockDisk>>,
}

impl MockFileSystem {
    /// Wrap a seeded `path → contents` map and a set of directories, every ancestor of either implied.
    fn new(files: HashMap<Vec<u8>, Vec<u8>>, dirs: BTreeSet<Vec<u8>>) -> Self {
        let mut disk = MockDisk { files, dirs };

        for path in disk.files.keys().cloned().collect::<Vec<_>>() {
            disk.imply_dirs(&path);
        }

        for dir in disk.dirs.clone() {
            disk.imply_dirs(&dir);
        }

        Self {
            inner: Arc::new(Mutex::new(disk)),
        }
    }

    /// Reset `path` to empty, creating it if absent — `file_open` in write mode.
    fn truncate(&self, path: &[u8]) -> Result<(), Failure> {
        let mut disk = self.inner.lock().expect(UNPOISONED);
        disk.writable(path)?;
        disk.files.insert(path.to_vec(), vec![]);

        Ok(())
    }

    /// Create `path` empty if absent, leaving any existing contents — `file_open` in append mode.
    fn ensure(&self, path: &[u8]) -> Result<(), Failure> {
        let mut disk = self.inner.lock().expect(UNPOISONED);
        disk.writable(path)?;
        disk.files.entry(path.to_vec()).or_default();

        Ok(())
    }

    /// Append `bytes` to `path`, creating it if absent.
    fn append(&self, path: &[u8], bytes: &[u8]) {
        self.inner
            .lock()
            .expect(UNPOISONED)
            .files
            .entry(path.to_vec())
            .or_default()
            .extend_from_slice(bytes);
    }

    /// Write `bytes` over what `path` holds from `position` on, creating it if absent, and leave `position` past them: what a handle opened to write from the start, or to read and to write, does. A gap between the end and `position`, where another handle emptied the file meanwhile, reads as zeros.
    fn write_at(&self, path: &[u8], position: &mut usize, bytes: &[u8]) {
        let mut disk = self.inner.lock().expect(UNPOISONED);
        let contents = disk.files.entry(path.to_vec()).or_default();
        let end = *position + bytes.len();

        if contents.len() < end {
            contents.resize(end, 0);
        }
        contents[*position..end].copy_from_slice(bytes);
        *position = end;
    }

    /// Borrow `path`'s contents (empty if absent) under the lock, so a read can serve a slice without cloning the whole file. A directory opens to be read and then has nothing to read: `IsDirectory`, as `read(2)` answers.
    fn with<R>(
        &self,
        path: &[u8],
        serve: impl FnOnce(&[u8]) -> Result<R, Failure>,
    ) -> Result<R, Failure> {
        let disk = self.inner.lock().expect(UNPOISONED);

        match disk.is_dir(path) {
            true => Err(Failure::IsDirectory),
            false => serve(disk.files.get(path).map(Vec::as_slice).unwrap_or(&[])),
        }
    }

    /// A clone of `path`'s contents, or `None` if absent — post-run inspection.
    fn get(&self, path: &[u8]) -> Option<Vec<u8>> {
        self.inner
            .lock()
            .expect(UNPOISONED)
            .files
            .get(path)
            .cloned()
    }

    /// `file_stat`: the kind and the size of what is at `path`.
    fn stat(&self, path: &[u8]) -> Result<(FileKind, usize), Failure> {
        let disk = self.inner.lock().expect(UNPOISONED);
        disk.led_to(path)?;

        match disk.files.get(path) {
            Some(contents) => Ok((FileKind::File, contents.len())),
            None if disk.is_dir(path) => Ok((FileKind::Directory, 0)),
            None => Err(Failure::NotFound),
        }
    }

    fn remove_file(&self, path: &[u8]) -> Result<(), Failure> {
        let mut disk = self.inner.lock().expect(UNPOISONED);
        disk.led_to(path)?;

        match disk.files.remove(path) {
            Some(_) => Ok(()),
            None if disk.is_dir(path) => Err(Failure::IsDirectory),
            None => Err(Failure::NotFound),
        }
    }

    /// A file moves alone; a directory moves with everything beneath it, as `rename(2)` does, and refuses what `rename(2)` refuses: the root at either end, a destination nothing can be made at, a directory moved into itself, a file over a directory, and a directory over a file or over one that holds anything.
    fn rename(&self, from: &[u8], to: &[u8]) -> Result<(), Failure> {
        let mut disk = self.inner.lock().expect(UNPOISONED);
        let prefixed = |path: &[u8]| path.starts_with(from) && path.get(from.len()) == Some(&b'/');

        if from == ROOT || to == ROOT {
            return Err(Failure::InUse);
        }
        disk.led_to(from)?;
        disk.placed(to)?;

        if disk.files.contains_key(from) {
            if disk.is_dir(to) {
                return Err(Failure::IsDirectory);
            }
            if let Some(contents) = disk.files.remove(from) {
                disk.files.insert(to.to_vec(), contents);
            }

            return Ok(());
        }

        match () {
            () if !disk.is_dir(from) => return Err(Failure::NotFound),
            () if prefixed(to) => return Err(Failure::Other(ErrnoCodes::EINVAL)),
            () if disk.files.contains_key(to) => return Err(Failure::NotDirectory),
            () if from == to => return Ok(()),
            () if !disk.children(to).is_empty() => return Err(Failure::NotEmpty),
            () => {}
        }

        let rebased = |path: &[u8]| [to, &path[from.len()..]].concat();

        disk.dirs.remove(from);
        disk.dirs.insert(to.to_vec());
        disk.dirs = disk
            .dirs
            .iter()
            .map(|dir| match prefixed(dir) {
                true => rebased(dir),
                false => dir.clone(),
            })
            .collect();
        disk.files = disk
            .files
            .drain()
            .map(|(path, contents)| match prefixed(&path) {
                true => (rebased(&path), contents),
                false => (path, contents),
            })
            .collect();

        Ok(())
    }

    fn list(&self, path: &[u8]) -> Result<Vec<Vec<u8>>, Failure> {
        let disk = self.inner.lock().expect(UNPOISONED);
        disk.led_to(path)?;

        match () {
            () if disk.files.contains_key(path) => Err(Failure::NotDirectory),
            () if !disk.is_dir(path) => Err(Failure::NotFound),
            () => Ok(disk.children(path)),
        }
    }

    /// Every path beneath the directory at `path` ([`MockDisk::tree`]), refused where [`list`](Self::list) refuses one.
    fn walk(&self, path: &[u8]) -> Result<Vec<Vec<u8>>, Failure> {
        let disk = self.inner.lock().expect(UNPOISONED);
        disk.led_to(path)?;

        match () {
            () if disk.files.contains_key(path) => Err(Failure::NotDirectory),
            () if !disk.is_dir(path) => Err(Failure::NotFound),
            () => Ok(disk.tree(path)),
        }
    }

    fn create_dir(&self, path: &[u8]) -> Result<(), Failure> {
        let mut disk = self.inner.lock().expect(UNPOISONED);

        if disk.files.contains_key(path) || disk.is_dir(path) {
            return Err(Failure::AlreadyExists);
        }
        disk.placed(path)?;
        disk.dirs.insert(path.to_vec());

        Ok(())
    }

    fn remove_dir(&self, path: &[u8]) -> Result<(), Failure> {
        let mut disk = self.inner.lock().expect(UNPOISONED);
        disk.led_to(path)?;

        match () {
            () if disk.files.contains_key(path) => Err(Failure::NotDirectory),
            () if !disk.is_dir(path) => Err(Failure::NotFound),
            () if !disk.children(path).is_empty() => Err(Failure::NotEmpty),
            () => {
                disk.dirs.remove(path);

                Ok(())
            }
        }
    }

    /// What is at `path` removed, a directory with everything beneath it.
    fn remove_tree(&self, path: &[u8]) -> Result<(), Failure> {
        let mut disk = self.inner.lock().expect(UNPOISONED);
        let beneath =
            |entry: &[u8]| entry.starts_with(path) && entry.get(path.len()) == Some(&b'/');
        disk.led_to(path)?;

        if disk.files.remove(path).is_some() {
            return Ok(());
        }

        match disk.is_dir(path) {
            false => Err(Failure::NotFound),
            true => {
                disk.dirs.retain(|dir| dir != path && !beneath(dir));
                disk.files.retain(|file, _| !beneath(file));

                Ok(())
            }
        }
    }
}

/// A live file: where it is, how it was opened and where it stands, which its reads and its writes share. It is its path and nothing more, so one renamed or removed while it is open is gone from its handle, where the native host's goes on.
struct MockFile {
    path: Vec<u8>,
    mode: Mode,
    position: Mutex<usize>,
    /// What is asked of it is done in the order it is asked, as the native host does it.
    turns: Arc<Turns>,
}

impl MockFile {
    /// Write `bytes` into it on `files`: at the end where it was opened to append, and where it stands otherwise.
    fn write(&self, files: &MockFileSystem, bytes: &[u8]) {
        match self.mode {
            Mode::Append => files.append(&self.path, bytes),
            _ => files.write_at(
                &self.path,
                &mut self.position.lock().expect(UNPOISONED),
                bytes,
            ),
        }
    }
}

/// The scripted bytes a stream serves, chunk by chunk, as a peer would deliver them: a `handle_read` serves from the front chunk and, once that chunk is spent, answers `WouldBlock` until a watch of it arms the next one. A flat script is one chunk, armed from the start; a multi-chunk script is what puts a reader's wait-and-resume path under test, which a host that is always ready never could.
struct Chunked {
    chunks: VecDeque<Vec<u8>>,
    position: usize,
    due: bool,
    ending: Ending,
    /// Whether the peer has stopped reading: a write to it fails with a broken pipe, and what it sent is still served.
    deaf: bool,
    /// Whether this side has ended its sending half: a write fails with a broken pipe from then on.
    finished: bool,
}

/// Where scripted standard input pauses: nothing more is ready there until a wait has slept past a deadline, as a person who stops typing hands a program's deadlines their turn.
#[derive(Default)]
struct Pauses {
    /// Each pause, as how many chunks are left when it is met, in order.
    left: VecDeque<usize>,
    /// Where the clock stood when the front pause was met, so it ends where a wait begins past it.
    met_at: Option<i128>,
}

impl Pauses {
    /// Whether a pause holds back the next of `left` chunks, met here at `now` where this is the first look at it.
    fn holds(&mut self, left: usize, now: i128) -> bool {
        if self.left.front() != Some(&left) {
            return false;
        }
        self.met_at.get_or_insert(now);

        true
    }

    /// End the pause that was met before `now`, as a wait begins there, and say whether the next of `left` chunks, which it held back, has come with that: ready from this wait on, and not in the turn the deadline before it woke. Behind another pause it has not.
    fn end(&mut self, now: i128, left: usize) -> bool {
        if self.met_at.is_none_or(|at| now <= at) {
            return false;
        }
        self.left.pop_front();
        self.met_at = None;

        self.left.front() != Some(&left)
    }
}

/// What a scripted peer does once its chunks are spent.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Ending {
    /// It has closed: a read answers the end of the stream.
    Closed,
    /// It keeps its sending half open until this side finishes its own, as a peer waiting on a reply does: a read answers `WouldBlock` and no watch finds it readable until `handle_finish`, after which it has closed.
    Waiting,
    /// It keeps its sending half open whatever this side does, as a peer that never closes: a read answers `WouldBlock` and no watch finds it readable.
    Open,
    /// It resets the connection: a read answers `ConnectionReset`.
    Reset,
}

/// A scripted peer: the chunks it sends and what it does after them.
#[derive(Clone)]
struct Script {
    chunks: Vec<Vec<u8>>,
    ending: Ending,
    deaf: bool,
}

impl Chunked {
    fn new(chunks: Vec<Vec<u8>>) -> Self {
        Self::scripted(Script {
            chunks,
            ending: Ending::Closed,
            deaf: false,
        })
    }

    fn scripted(script: Script) -> Self {
        Self {
            chunks: script.chunks.into(),
            position: 0,
            due: true,
            ending: script.ending,
            deaf: script.deaf,
            finished: false,
        }
    }

    /// How many chunks are still to be served, empty ones included.
    fn left(&self) -> usize {
        self.chunks.len()
    }

    /// Serve up to `count` bytes of the front chunk: once no chunk is left, what the script's ending says; `WouldBlock` while the next chunk is not yet due; and the chunk's tail otherwise, disarming the stream when the chunk is spent. An empty chunk is skipped rather than served as a zero-byte read.
    fn read(&mut self, count: u64) -> Result<Option<Vec<u8>>, Failure> {
        while self.chunks.front().is_some_and(|chunk| chunk.is_empty()) {
            self.chunks.pop_front();
        }

        let Some(front) = self.chunks.front() else {
            return match self.ending {
                Ending::Closed => Ok(None),
                Ending::Waiting | Ending::Open => Err(Failure::WouldBlock),
                Ending::Reset => Err(Failure::ConnectionReset),
            };
        };

        if !self.due {
            return Err(Failure::WouldBlock);
        }

        let stop = front
            .len()
            .min(self.position.saturating_add(count as usize));
        let bytes = front[self.position..stop].to_vec();
        self.position = stop;

        if stop >= front.len() {
            self.chunks.pop_front();
            self.position = 0;
            self.due = false;
        }

        Ok(Some(bytes))
    }

    /// Make the next chunk due — what a watch finding the handle ready to read means — and say whether a read now answers anything but `WouldBlock`: a spent script whose peer waits or stays open has nothing to read.
    fn arm(&mut self) -> bool {
        self.due = true;

        !(matches!(self.ending, Ending::Waiting | Ending::Open)
            && self.chunks.iter().all(Vec::is_empty))
    }

    /// This side has ended its sending half: a peer that waited for that closes in answer.
    fn finish(&mut self) {
        self.finished = true;
        if self.ending == Ending::Waiting {
            self.ending = Ending::Closed;
        }
    }

    /// Drop what has arrived and not been read — the rest of the front chunk, when it is due — as a driver's input flush does. A chunk not yet due has not arrived, so it survives.
    fn discard(&mut self) {
        if self.due && self.chunks.pop_front().is_some() {
            self.position = 0;
            self.due = false;
        }
    }
}

/// A live in-memory *inbound* connection minted by `socket_accept`: `handle_read` serves the scripted request, and `handle_write` appends to `captures[capture]` so a test can inspect what the server sent back.
struct MockServer {
    bytes: Chunked,
    capture: usize,
}

/// A scripted child: what it writes on each stream and how it ends — or `None`, a child that runs until it is killed — keyed by program name in the builder.
#[derive(Clone)]
struct MockChildScript {
    stdout: Vec<u8>,
    stderr: Vec<u8>,
    exit: Option<ChildExit>,
}

/// A live scripted child, its piped streams filed beside it and handed back with it. A child scripted with an exit has ended the moment it was spawned, its handle ready and its exit waiting for `proc_wait`; one scripted without runs until `proc_kill` ends it by `SIGKILL`, and until then its handle is not ready and `proc_wait` answers `would_block`.
struct MockChild {
    program: Vec<u8>,
    exit: Option<ChildExit>,
}

/// A live scripted serial port minted by `serial_open`: `handle_read` serves the device's scripted chunks, and `handle_write` appends to the capture filed under `path`.
struct MockSerial {
    path: Vec<u8>,
    bytes: Chunked,
}

/// What a non-stdio handle of [`MockHost`]'s names — the scripted, in-memory mirror of `OsHost`'s `OsResource`. The BSD lifecycle moves a handle between states: `socket_open` mints a `Socket` that `socket_connect` turns into an `Outbound` stream, and `socket_listen` mints a `Listener` that `socket_accept` pulls `Inbound` streams from; `file_open` files a `File`; `proc_spawn` files a `Child` with a `Piped` stream per piped output and a `Sink` for a piped stdin; `serial_open` files a `Serial` port; `later` files a reply to come, a `Later` until the call that asked for it is over. `handle_close` drops any kind.
enum MockResource {
    File(Arc<MockFile>),
    Child(MockChild),
    /// A child's piped output as the parent reads it.
    Piped(Chunked),
    /// A piped stdin of a scripted child: writes are accepted and discarded.
    Sink,
    /// A reply that comes later, filed by `later` with the [`MockNudge`] that wakes it: looked at again once woken, and kept once it has come until `settled` takes it.
    Later {
        reply: Awaited,
        nudge: Arc<MockNudge>,
    },
    /// A scripted connect under way: what `socket_finish_connect` will answer — the response to serve, or the refusal — once a watch of it has marked it due, which one does from the instant `at` on the mock's one timeline, and never where nothing answers.
    Connecting {
        outcome: Result<Chunked, Failure>,
        at: Option<i128>,
        due: bool,
    },
    /// A live *outbound* connection: the scripted response. Writes to it are accepted and discarded.
    Outbound(Chunked),
    Inbound(MockServer),
    Socket,
    Listener,
    /// A server TLS configuration minted by `tls_server_config`. The scripted host runs cleartext, so it carries no real configuration — it only marks the handle so `tls_start_server` can recognise it.
    TlsConfig,
    Serial(MockSerial),
    /// The controlling terminal `file_open` answers at `/dev/tty`: it reads the scripted standard input and writes where standard output does, as a terminal behind both streams is one device with one queue of keys.
    Terminal,
    /// A watch minted by `handle_watch`: the handle it watches and what it asks of it.
    Watch {
        target: Handle,
        readable: bool,
        writable: bool,
    },
    /// A deadline minted by `clock_deadline`, at its instant on the mock's one timeline, in nanoseconds. Nothing but the program moves a script, so a wait that finds nothing ready sleeps until the soonest deadline it holds out for, and every deadline at or before that instant is due.
    Deadline {
        at: i128,
    },
}

impl MockResource {
    /// What this resource is called where a test is told the guest left it open ([`MockIo::held`]).
    fn kind(&self) -> &'static str {
        match self {
            MockResource::File(_) => "file",
            MockResource::Child(_) => "child",
            MockResource::Piped(_) => "pipe from a child",
            MockResource::Sink => "pipe to a child",
            MockResource::Later { .. } => "reply to come",
            MockResource::Connecting { .. }
            | MockResource::Outbound(_)
            | MockResource::Inbound(_)
            | MockResource::Socket => "socket",
            MockResource::Listener => "listener",
            MockResource::TlsConfig => "TLS configuration",
            MockResource::Serial(_) => "serial port",
            MockResource::Terminal => "terminal",
            MockResource::Watch { .. } => "watch",
            MockResource::Deadline { .. } => "deadline",
        }
    }
}

/// A resource as its handles reach it, behind the one lock that guards it: none once it has been let go of. As in the native host, no two are locked at once, each being locked by [`locked`] alone.
type Filed = Mutex<Option<MockResource>>;

/// Run `apply` over what `handle` names, under its lock alone, or answer none where it names nothing of a scripted host's. `apply` takes no other resource's lock.
fn locked<R>(handle: &Handle, apply: impl FnOnce(&mut Option<MockResource>) -> R) -> Option<R> {
    let Handle::Held(filed) = handle else {
        return None;
    };
    let mut resource = filed.downcast_ref::<Filed>()?.lock().expect(UNPOISONED);

    Some(apply(&mut resource))
}

/// [`locked`] for a row that fails where `handle` names nothing, as the native host's does: `Closed` where what it named was let go of, so `apply` reads a resource that is there, and `NotFound` where it is none of a scripted host's.
fn found<R>(
    handle: &Handle,
    apply: impl FnOnce(&mut Option<MockResource>) -> Result<R, Failure>,
) -> Result<R, Failure> {
    locked(handle, |resource| match resource {
        None => Err(Failure::Closed),
        Some(_) => apply(resource),
    })
    .unwrap_or(Err(Failure::NotFound))
}

/// Whether `handle` names a resource `kind` holds of, answered as [`found`] answers a handle that names none, and `NotFound` for a resource of another kind.
fn named(handle: &Handle, kind: impl FnOnce(&MockResource) -> bool) -> Result<(), Failure> {
    found(handle, |resource| match resource {
        Some(resource) if kind(resource) => Ok(()),
        _ => Err(Failure::NotFound),
    })
}

/// The file `handle` names, where it names one.
fn open_file(handle: &Handle) -> Option<Arc<MockFile>> {
    locked(handle, |resource| match resource {
        Some(MockResource::File(open)) => Some(Arc::clone(open)),
        _ => None,
    })
    .flatten()
}

/// A fresh handle for `resource`, behind a lock of its own, recorded among the handles `minted`.
fn minted_among(minted: &Mutex<Vec<Handle>>, resource: MockResource) -> Handle {
    let filed: Filed = Mutex::new(Some(resource));
    let handle = Handle::Held(Arc::new(filed));
    minted.lock().expect(UNPOISONED).push(handle.clone());

    handle
}

/// Let go of what `handle` names, answering what it was.
fn let_go(handle: &Handle) -> Option<MockResource> {
    locked(handle, Option::take).flatten()
}

/// Whether `handle` is one the native host holds a descriptor for that a terminal call can be asked of: a standard stream, and the terminal itself, a file, a child's pipe and a serial port. `Closed` where what it named was let go of, and `NotFound` for anything else.
fn descriptor(handle: &Handle) -> Result<(), Failure> {
    match handle {
        Handle::Stdin | Handle::Stdout | Handle::Stderr => Ok(()),
        Handle::Held(_) => named(handle, |resource| {
            matches!(
                resource,
                MockResource::Terminal
                    | MockResource::File(_)
                    | MockResource::Piped(_)
                    | MockResource::Sink
                    | MockResource::Serial(_)
            )
        }),
    }
}

/// Whether `handle` names the controlling terminal: `NoTerminal` for any other [`descriptor`], and what that answers for what is none.
fn terminal(handle: &Handle) -> Result<(), Failure> {
    descriptor(handle)?;

    named(handle, |resource| {
        matches!(resource, MockResource::Terminal)
    })
    .map_err(|_| Failure::NoTerminal)
}

/// Whether a watch of `handle` asking to write is ready at `now`.
fn write_ready(handle: &Handle, now: i128) -> bool {
    match handle {
        Handle::Stdin | Handle::Stdout | Handle::Stderr => true,
        Handle::Held(_) => locked(handle, |resource| match resource {
            // The connect is due once it has been waited on past the instant it is answered at: the next `socket_finish_connect` settles it.
            Some(MockResource::Connecting { at, due, .. }) => {
                *due = at.is_some_and(|at| at <= now);

                *due
            }
            // A child's handle is waited on for its end alone, and is never written.
            Some(MockResource::Child(_)) => false,
            // Nothing a script holds refuses a write for want of room.
            Some(_) | None => true,
        })
        .unwrap_or(true),
    }
}

/// The instant `handle` is ready at, where a script says one: a deadline's own, or, for a watch asking to write, that at which the connect it watches is answered.
fn due_at(handle: &Handle) -> Option<i128> {
    let (at, target) = locked(handle, |resource| match resource {
        Some(MockResource::Deadline { at }) => (Some(*at), None),
        Some(MockResource::Connecting { at, .. }) => (*at, None),
        Some(MockResource::Watch {
            target,
            writable: true,
            ..
        }) => (None, Some(target.clone())),
        _ => (None, None),
    })?;

    // A watch's target is looked at under its own lock, once the watch's is let go of.
    at.or_else(|| target.as_ref().and_then(due_at))
}

/// Whether the reply `resource` is has come, looked at again where it woke since it last was; what is no reply is ready.
fn has_come(resource: &mut Option<MockResource>) -> bool {
    match resource {
        Some(MockResource::Later { reply, nudge }) => {
            match nudge.woken.swap(false, Ordering::AcqRel) {
                true => reply.look(&mut Context::from_waker(&nudge.waker())),
                false => reply.has_come(),
            }
        }
        _ => true,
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

/// The scripted, in-memory `Host` used by the test suite — the mirror of `OsHost`. Build one with [`MockHost::builder`], move it into the runner, and read what the run produced through the [`MockIo`] handle `build` returns.
///
/// **Where it answers otherwise than the native host**, beside what each row's script says, so that no test is read as saying it:
/// - A run that asked to exit is told nothing until it waits: a read and an accept go on being served, where the native host answers `WouldBlock`.
/// - A read answers as much as it is asked for of what has come, where the native one stops at 64 KiB.
/// - An empty write answers `Ok` while a flush is still to wait.
/// - A reset is answered by every read after it, where a system tells it once.
/// - A child that has ended takes what is written to it, and so does a connection that was reset.
/// - An accept past the connections scripted answers `NotFound`, where the native host waits for the next.
/// - The disk holds no link and no permission, so what is at a path and what a link there leads to are one, and what is made private is made as anything else.
/// - A listener is refused no address, and a serial port no speed and no frame its row admits.
pub struct MockHost {
    /// Scripted stdin, served chunk by chunk as the terminal or the pipe behind it delivers: `handle_read(Handle::Stdin, …)` drains the front chunk, answers `Failure::WouldBlock` until a watch of it arms the next one, and reports the end of the stream once the script is spent. A script of lines is one chunk, armed from the start; a multi-chunk script is what puts a reader's wait-and-resume path over standard input under test, which a host that is always ready never could.
    input: Mutex<Chunked>,
    /// Where scripted standard input pauses.
    input_pauses: Mutex<Pauses>,
    /// Every byte written to stdout and stderr, concatenated in write order. Shared with [`MockIo::output`], which is what a fixture reads when it only cares that something was written.
    output: Arc<Mutex<Vec<u8>>>,
    /// The stderr half alone, written beside `output` rather than instead of it. Shared with [`MockIo::errors`]: a program that reports a failure on one stream and its result on the other is only pinned by a fixture that can tell them apart.
    errors: Arc<Mutex<Vec<u8>>>,
    /// Whether the two output streams are files, whose writes and closes are answered later.
    output_is_a_file: bool,
    /// The in-memory filesystem backing `file_open`/`handle_read`/`handle_write`/`handle_close`. Shared with [`MockIo::file`].
    files: MockFileSystem,
    /// Every handle the host has answered, in the order it made them. Shared with [`MockIo::held`], which reads which of them still name something.
    minted: Arc<Mutex<Vec<Handle>>>,
    /// Scripted network endpoints: `host:port` → the peer a connection reads from. Read-only during the run; connecting elsewhere is refused.
    endpoints: HashMap<Vec<u8>, Script>,
    /// The hosts a scripted name resolves to, in the order a resolver puts them ([`in_turns`]): a name that is none of them resolves to itself.
    resolving: HashMap<Vec<u8>, Vec<Vec<u8>>>,
    /// Scripted inbound peers, one served per `socket_accept` (FIFO).
    inbound: Mutex<VecDeque<Script>>,
    /// Whether `socket_connect` answers `WouldBlock` and settles through a watch and `socket_finish_connect`, as a connect to a remote peer does, rather than at once as loopback does.
    connect_pending: bool,
    /// How long an endpoint takes to answer a connect, in nanoseconds of the mock's one timeline, or none where it never does. One not held here answers as `connect_pending` says.
    connects: HashMap<Vec<u8>, Option<i128>>,
    /// Captured server responses: one entry per accepted connection, the concatenation of its writes. Shared with [`MockIo::captures`].
    captures: Arc<Mutex<Vec<Vec<u8>>>>,
    /// How many flushes are still to answer `WouldBlock` before one drains, as a TLS stream's do while its records wait for the socket.
    pending_flushes: Mutex<u64>,
    /// How many finishes are still to answer `WouldBlock` before one ends the sending half, as a TLS stream's do while its closure alert waits for the socket.
    pending_finishes: Mutex<u64>,
    /// What happened on the scripted connections, in order. Shared with [`MockIo::socket_events`], so a test can see that a stream was finished before it was closed, and read to its end between the two.
    socket_events: Arc<Mutex<Vec<SocketEvent>>>,
    /// Scripted wall-clock readings, served in order by `clock_wall`.
    clock_wall_seq: Mutex<VecDeque<(i64, u64)>>,
    /// Scripted monotonic readings, served in order by `clock_mono`, each moving the clock forward to it.
    clock_mono_seq: Mutex<VecDeque<(i64, u64)>>,
    /// The mock's one timeline, in nanoseconds: what `clock_mono` reads and deadlines are due on. A scripted reading moves it forward, and a wait moves it to the soonest deadline it holds out for, so no reading after a wait is before the deadline it woke for.
    clock: Mutex<i128>,
    /// Which standard streams the program closed, by their place among input, output and error: a closed one names nothing, as the native host answers it.
    closed: Mutex<[bool; 3]>,
    /// Deterministic xorshift64 state backing `rand_word`.
    rng: Mutex<u64>,
    /// The scripted process arguments, the program's name first: what `proc_args` answers as a name and the arguments after it, and refuses where the list is empty.
    args: Vec<Vec<u8>>,
    /// Scripted environment served by `proc_env`: name → value.
    env: HashMap<Vec<u8>, Vec<u8>>,
    /// Every switch of a terminal, in order: `true` where `tty_take` took one and `false` where it was given back. Shared with [`MockIo::raw_modes`], so a test can see that a scope took the terminal and gave it back.
    raw_modes: Arc<Mutex<Vec<bool>>>,
    /// Everything the program's scopes told of their releases, in order: `true` where one has its first pending and `false` where its last has run. Shared with [`MockIo::releases_pending`].
    releases_pending: Arc<Mutex<Vec<bool>>>,
    /// Every terminal taken and not yet given back, by its handle, with the leave bytes a give writes to it.
    taken: Mutex<Vec<(Handle, Vec<u8>)>>,
    /// Terminal sizes served in order, repeating the last; an empty script answers `NoTerminal` as a host with none does.
    tty_sizes: Mutex<VecDeque<(u64, u64)>>,
    /// The scripted working directory `proc_cwd` answers.
    cwd: Vec<u8>,
    /// Scripted children by program name: what `proc_spawn` finds.
    children: HashMap<Vec<u8>, MockChildScript>,
    /// The program names of every child `proc_kill` ended, in order — a child that had already ended is not signaled, so it is not recorded. Shared with [`MockIo::kills`], so a test can see that a cancelled task killed what it spawned.
    kills: Arc<Mutex<Vec<Vec<u8>>>>,
    /// Scripted serial devices by path: the chunks a port serves while it is open, and the paths `serial_list` names. Opening an unscripted path is `NotFound`.
    serial_devices: HashMap<Vec<u8>, Vec<Vec<u8>>>,
    /// Every serial open that reached a scripted device, in order: its path and `[baud, data_bits, parity, stop_bits, flow]`. Shared with [`MockIo::serial_opens`].
    serial_opens: Arc<Mutex<Vec<SerialOpen>>>,
    /// Every control applied to an open serial port, in order: the op tag and the level. Shared with [`MockIo::serial_controls`].
    serial_controls: Arc<Mutex<Vec<(u64, bool)>>>,
    /// What the program wrote to each serial port, by path. Shared with [`MockIo::serial_written`].
    serial_written: Arc<Mutex<HashMap<Vec<u8>, Vec<u8>>>>,
    /// Every drain started on an open serial port, in order, by the port's path. Shared with [`MockIo::serial_drains`].
    serial_drains: Arc<Mutex<Vec<Vec<u8>>>>,
    /// How often a reply filed for later has woken, which a wait on one sleeps until it changes.
    wakes: Arc<Wakes>,
    /// How many waits are still to come before one is ended by the run's being asked to end, with the code it is asked to end with, or none where nothing asks.
    asked: Mutex<Option<(u64, u8)>>,
}

/// How long a wait on replies to come, and on nothing else, sleeps for one to wake before it refuses the run: a reply the script gives wakes at once, so only one a real future gives — blocking work run elsewhere — is slept for at all.
const LATER_LIMIT: Duration = Duration::from_secs(10);

/// What a reply's waker counts, and the signal a wait sleeps on until it does.
#[derive(Default)]
struct Wakes {
    count: Mutex<u64>,
    rang: Condvar,
}

/// What wakes a reply the scripted host holds for later: the flag a look reads to know it can be looked at again, and the count a wait sleeps on.
struct MockNudge {
    woken: AtomicBool,
    wakes: Arc<Wakes>,
}

impl MockNudge {
    /// What wakes this one's reply.
    fn waker(self: &Arc<Self>) -> Waker {
        Waker::from(Arc::clone(self))
    }
}

impl Wake for MockNudge {
    fn wake(self: Arc<Self>) {
        self.wake_by_ref();
    }

    fn wake_by_ref(self: &Arc<Self>) {
        self.woken.store(true, Ordering::Release);
        *self.wakes.count.lock().expect(UNPOISONED) += 1;
        self.wakes.rang.notify_all();
    }
}

/// A reply the script gives later: pending on its first poll, which wakes it at once, and there on the next — the one look a call answered later suspends for, as a native reply that takes its time makes it.
struct Looked<T> {
    reply: Option<T>,
    looked: bool,
    /// What tells it of a cut, where a cut waits for it, and whether it was looked at since: it is still to come at that look too.
    told: Option<Told>,
    cut: bool,
}

impl<T> Looked<T> {
    fn later(reply: T) -> Later<T>
    where
        T: Send + Unpin + 'static,
    {
        Later::new(Self {
            reply: Some(reply),
            looked: false,
            told: None,
            cut: false,
        })
    }

    /// [`Looked::later`] for work a cut waits for, as the native host's on a thread is: cut, it is still to come at the next look, and the call is over at the one after.
    fn worked(told: &Told, reply: T) -> Later<T>
    where
        T: Send + Unpin + 'static,
    {
        let looked = Self {
            reply: Some(reply),
            looked: false,
            told: Some(told.clone()),
            cut: false,
        };

        Later::told(told.clone(), async move { Some(looked.await) })
    }
}

impl<T: Unpin> Future for Looked<T> {
    type Output = T;

    fn poll(mut self: Pin<&mut Self>, context: &mut Context<'_>) -> Poll<T> {
        let cut = self.told.as_ref().is_some_and(Told::cut);
        if !self.looked || cut && !self.cut {
            self.looked = true;
            self.cut = cut;
            context.waker().wake_by_ref();

            return Poll::Pending;
        }

        Poll::Ready(self.reply.take().expect("a reply is taken once"))
    }
}

/// `SIGKILL`, the signal a killed child ends by — `9` on both release targets, Linux and macOS.
const SIGKILL: NonZeroU32 = NonZeroU32::new(9).expect("9 is not zero");

/// The name a program runs under where its host is told no arguments: a name and nothing after it, so a program that reads its arguments reads none.
const PROGRAM: &[u8] = b"program";

impl MockHost {
    /// Start seeding a host. Chain the `stdin_lines`/`files`/`net`/… setters, then `build` for the `(host, io)` pair.
    pub fn builder() -> MockHostBuilder {
        MockHostBuilder::default()
    }

    /// Whether `handle` is a standard stream the program closed.
    fn closed(&self, handle: &Handle) -> bool {
        standard(handle).is_some_and(|place| self.closed.lock().expect(UNPOISONED)[place])
    }

    /// Whether `handle` names a stream that moves bytes in `direction`, as the native host answers it: a stream open only the other way — a standard stream, a file opened for the other, a child's pipe — is `EBADF`, a stream closed is `Closed`, and anything that is not a stream at all is `NotFound`.
    fn stream(&self, handle: &Handle, direction: Direction) -> Result<(), Failure> {
        let wrong_way = Err(Failure::Other(ErrnoCodes::EBADF));

        if self.closed(handle) {
            return Err(Failure::Closed);
        }

        match (handle, direction) {
            (Handle::Stdin, Direction::Read)
            | (Handle::Stdout | Handle::Stderr, Direction::Write) => Ok(()),
            (Handle::Stdin | Handle::Stdout | Handle::Stderr, _) => wrong_way,
            (Handle::Held(_), _) => found(handle, |resource| match (resource, direction) {
                (Some(MockResource::File(open)), Direction::Read)
                    if !matches!(open.mode, Mode::Read | Mode::ReadWrite) =>
                {
                    wrong_way
                }
                (Some(MockResource::File(open)), Direction::Write) if open.mode == Mode::Read => {
                    wrong_way
                }
                (Some(MockResource::Sink), Direction::Read)
                | (Some(MockResource::Piped(_)), Direction::Write) => wrong_way,
                (
                    Some(
                        MockResource::File(_)
                        | MockResource::Inbound(_)
                        | MockResource::Outbound(_)
                        | MockResource::Serial(_)
                        | MockResource::Piped(_)
                        | MockResource::Sink
                        | MockResource::Terminal,
                    ),
                    _,
                ) => Ok(()),
                _ => Err(Failure::NotFound),
            }),
        }
    }

    /// A scripted connection's read as it answered, recorded where it answered the end of the stream.
    fn ended(&self, read: Result<Option<Vec<u8>>, Failure>) -> Result<Option<Vec<u8>>, Failure> {
        if read == Ok(None) {
            self.socket_events
                .lock()
                .expect(UNPOISONED)
                .push(SocketEvent::Ended);
        }

        read
    }

    /// Record a write of `count` bytes to a scripted connection.
    fn wrote(&self, count: usize) {
        self.socket_events
            .lock()
            .expect(UNPOISONED)
            .push(SocketEvent::Wrote(count));
    }

    /// [`minted_among`] what this host has answered.
    fn mint(&self, resource: MockResource) -> Handle {
        minted_among(&self.minted, resource)
    }

    /// Whether a watch of `handle` asking to read is ready.
    fn read_ready(&self, handle: &Handle) -> bool {
        // A closed standard stream is ready, as an unknown handle is, so a waiter wakes into the call that reports why.
        if self.closed(handle) {
            return true;
        }

        match handle {
            Handle::Stdin => self.input_ready(),
            // The output streams answer a read at once, with the refusal a stream open only to write gives.
            Handle::Stdout | Handle::Stderr => true,
            Handle::Held(_) => locked(handle, |resource| match resource {
                Some(MockResource::Terminal) => self.input_ready(),
                Some(MockResource::Outbound(stream) | MockResource::Piped(stream)) => stream.arm(),
                Some(MockResource::Inbound(conn)) => conn.bytes.arm(),
                Some(MockResource::Serial(port)) => port.bytes.arm(),
                // A connect settles as readiness to write, and a socket still connecting has nothing to read.
                Some(MockResource::Connecting { .. }) => false,
                // A child is readable once it has ended, which is when `proc_wait` answers.
                Some(MockResource::Child(child)) => child.exit.is_some(),
                Some(_) | None => true,
            })
            // An unknown handle — closed, say — is ready, as the native host reports its failure, so a waiter wakes into the call that reports why.
            .unwrap_or(true),
        }
    }

    /// Whether scripted standard input is ready to read, as the stream or the terminal behind it. It is armed like a scripted stream, so one look of a watch is one chunk of progress and a reader waiting on `WouldBlock` resumes into the next chunk.
    fn input_ready(&self) -> bool {
        let mut input = self.input.lock().expect(UNPOISONED);
        let now = *self.clock.lock().expect(UNPOISONED);
        if self
            .input_pauses
            .lock()
            .expect(UNPOISONED)
            .holds(input.left(), now)
        {
            return false;
        }
        input.arm();

        true
    }

    /// [`HostOps::handle_read`] for every handle but a file's, or of nothing.
    fn stream_read(&self, io: Handle, count: u64) -> Result<Option<Box<[u8]>>, Failure> {
        // The direction and the kind first, as the native host checks them: a request for nothing reads nothing and never answers the end of a stream it did not look at.
        self.stream(&io, Direction::Read)?;

        if count == 0 {
            return Ok(Some(Box::default()));
        }

        // Standard input is a scripted stream like any other: the front chunk, `WouldBlock` between chunks, the end once the script is spent. `OsHost` gates its own stdin read by a zero-timeout poll and answers `WouldBlock` when nothing is there, so a script that hands the wait back is the faithful mirror rather than a convenience.
        if matches!(io, Handle::Stdin) {
            return self
                .input
                .lock()
                .expect(UNPOISONED)
                .read(count)
                .map(|read| read.map(Vec::into_boxed_slice));
        }

        found(&io, |resource| match resource {
            // Inbound (accepted) connection: serve the scripted request.
            Some(MockResource::Inbound(conn)) => self.ended(conn.bytes.read(count)),
            // A serial port: serve the device's scripted chunks.
            Some(MockResource::Serial(port)) => port.bytes.read(count),
            // The controlling terminal: its keys are the scripted standard input.
            Some(MockResource::Terminal) => self.input.lock().expect(UNPOISONED).read(count),
            // Outbound connection: serve the scripted reply.
            Some(MockResource::Outbound(stream)) => self.ended(stream.read(count)),
            // A child's piped output: serve the scripted chunks.
            Some(MockResource::Piped(stream)) => stream.read(count),
            // A handle that is no stream is a fault, not an exhausted stream, as it is to a write.
            _ => Err(Failure::NotFound),
        })
        .map(|read| read.map(Vec::into_boxed_slice))
    }

    /// [`HostOps::handle_write`] of anything but a file, done as it is asked.
    fn stream_write(&self, io: Handle, bytes: Box<[u8]>) -> Result<(), Failure> {
        // The direction and the kind first, as the native host checks them; an empty write takes nothing.
        self.stream(&io, Direction::Write)?;

        if bytes.is_empty() {
            return Ok(());
        }

        // The in-memory sink hands on every message whole as it takes it, so it holds nothing for a flush to hand on.
        if matches!(io, Handle::Stdout | Handle::Stderr) {
            self.output
                .lock()
                .expect(UNPOISONED)
                .extend_from_slice(&bytes);

            if matches!(io, Handle::Stderr) {
                self.errors
                    .lock()
                    .expect(UNPOISONED)
                    .extend_from_slice(&bytes);
            }

            return Ok(());
        }

        found(&io, |resource| match resource {
            // A connection whose sending half this side has ended takes nothing more.
            Some(MockResource::Inbound(conn)) if conn.bytes.finished => Err(Failure::BrokenPipe),
            // Inbound (accepted) connection: capture the response bytes so a test can inspect what the server wrote back.
            Some(MockResource::Inbound(conn)) => {
                self.captures.lock().expect(UNPOISONED)[conn.capture].extend_from_slice(&bytes);
                self.wrote(bytes.len());

                Ok(())
            }
            // Nor does one whose peer has stopped reading, as where its far end is closed.
            Some(MockResource::Outbound(stream)) if stream.finished || stream.deaf => {
                Err(Failure::BrokenPipe)
            }
            // Outbound connection: accept and discard (the in-memory test host does not capture request bytes).
            Some(MockResource::Outbound(_)) => {
                self.wrote(bytes.len());

                Ok(())
            }
            // A child's piped stdin: accepted and discarded too.
            Some(MockResource::Sink) => Ok(()),
            // A serial port: capture the bytes under its path, so a test can see the command the program sent the device.
            Some(MockResource::Serial(port)) => {
                self.serial_written
                    .lock()
                    .expect(UNPOISONED)
                    .entry(port.path.clone())
                    .or_default()
                    .extend_from_slice(&bytes);

                Ok(())
            }
            // The controlling terminal: written where standard output writes, as the terminal behind it.
            Some(MockResource::Terminal) => {
                self.output
                    .lock()
                    .expect(UNPOISONED)
                    .extend_from_slice(&bytes);

                Ok(())
            }
            _ => Err(Failure::NotFound),
        })?;

        // The scripted host holds nothing of what it accepted, so a write answers that nothing is held, unless the script says a flush waits: then the write says something is, as a TLS stream's does while its records wait for the socket.
        match *self.pending_flushes.lock().expect(UNPOISONED) {
            0 => Ok(()),
            _ => Err(Failure::WouldBlock),
        }
    }

    /// Give back the terminal `io` names where it is still taken: its leave bytes are written where the terminal writes, the switch is recorded, and, where no other handle still holds the terminal taken, what it sent and nobody read is dropped.
    fn give_back(&self, io: &Handle) {
        let mut taken = self.taken.lock().expect(UNPOISONED);

        if let Some(index) = taken.iter().position(|(held, _)| held == io) {
            let (_, leave) = taken.remove(index);
            self.output
                .lock()
                .expect(UNPOISONED)
                .extend_from_slice(&leave);
            self.raw_modes.lock().expect(UNPOISONED).push(false);
            if taken.is_empty() {
                self.input.lock().expect(UNPOISONED).discard();
            }
        }
    }

    /// Whether `handle` is ready now, as `handle_ready` reports it: a watch once its handle is ready for what it asks, a deadline once the clock has reached it, a reply filed for later once it has come, and anything else at once.
    fn ready(&self, handle: &Handle) -> bool {
        let watch = locked(handle, |resource| match resource {
            Some(MockResource::Watch {
                target,
                readable,
                writable,
            }) => Some((target.clone(), *readable, *writable)),
            _ => None,
        });

        // A watch's target is looked at under its own lock, once the watch's is let go of.
        if let Some((target, readable, writable)) = watch.flatten() {
            let now = *self.clock.lock().expect(UNPOISONED);

            return readable && self.read_ready(&target) || writable && write_ready(&target, now);
        }

        locked(handle, |resource| match resource {
            Some(MockResource::Deadline { at }) => *at <= *self.clock.lock().expect(UNPOISONED),
            resource => has_come(resource),
        })
        .unwrap_or(true)
    }
}

/// Give back every terminal still taken, as the native host does when it is dropped, so a trap or an `exit` writes the leave bytes a scope that never ended did not.
impl Drop for MockHost {
    fn drop(&mut self) {
        let taken = std::mem::take(&mut *self.taken.lock().expect(UNPOISONED));

        for (_, leave) in taken {
            self.output
                .lock()
                .expect(UNPOISONED)
                .extend_from_slice(&leave);
            self.raw_modes.lock().expect(UNPOISONED).push(false);
        }
    }
}

impl HostOps for MockHost {
    fn file_open(&self, path: Box<[u8]>, mode: Mode) -> Later<Result<Handle, Failure>> {
        let answer = || -> Result<Handle, Failure> {
            a_path(&path)?;
            let path = path.into_vec();
            // A host scripted with a terminal size has a controlling terminal; one with none answers as a process outside any session does.
            if path == CONTROLLING_TERMINAL {
                return match self.tty_sizes.lock().expect(UNPOISONED).is_empty() {
                    true => Err(Failure::NoTerminal),
                    false => Ok(self.mint(MockResource::Terminal)),
                };
            }

            match mode {
                // A directory opens to be read alone.
                Mode::Read | Mode::ReadWrite => match self.files.stat(&path)? {
                    (FileKind::Directory, _) if mode == Mode::ReadWrite => {
                        Err(Failure::IsDirectory)
                    }
                    _ => Ok(()),
                },
                Mode::Write => self.files.truncate(&path),
                Mode::Append => self.files.ensure(&path),
                Mode::Create | Mode::CreatePrivate => match self.files.stat(&path) {
                    Ok(_) => Err(Failure::AlreadyExists),
                    Err(_) => self.files.ensure(&path),
                },
            }?;

            Ok(self.mint(MockResource::File(Arc::new(MockFile {
                path,
                mode,
                position: Mutex::default(),
                turns: Arc::default(),
            }))))
        };

        Looked::worked(&Told::default(), answer())
    }

    fn dns_lookup(&self, host: Box<[u8]>, port: u64) -> Later<Result<Vec<Box<[u8]>>, Failure>> {
        // A synthetic address blob for each host the name resolves to, itself where it was scripted to no other: the `host:port` key `net` uses, so `socket_connect` can recover the scripted endpoint from the blob. A host that is an IPv6 address is of that family, and any other, a name among them, of the other.
        let hosts = match self.resolving.get(&host[..]) {
            Some(hosts) => hosts.clone(),
            None => vec![host.to_vec()],
        };
        let is_ipv6 = |host: &Vec<u8>| {
            str::from_utf8(host).is_ok_and(|host| host.parse::<std::net::Ipv6Addr>().is_ok())
        };
        Looked::later(
            in_turns(hosts, is_ipv6)
                .iter()
                .map(|host| {
                    lookup_address(host, port).map(|lookup| {
                        format!("{}:{}", lookup.host, lookup.port)
                            .into_bytes()
                            .into_boxed_slice()
                    })
                })
                .collect(),
        )
    }

    fn socket_open(&self, _addr: Box<[u8]>) -> Result<Handle, Failure> {
        Ok(self.mint(MockResource::Socket))
    }

    fn socket_connect(&self, io: Handle, addr: Box<[u8]>) -> Result<(), Failure> {
        found(&io, |resource| {
            // The handle must be an unconnected socket minted by `socket_open`; consume it up front so a refusal leaves no half-open handle behind.
            if !matches!(resource, Some(MockResource::Socket)) {
                return Err(Failure::NotFound);
            }
            *resource = None;

            let outcome = match self.endpoints.get(&addr[..]) {
                Some(peer) => Ok(Chunked::scripted(peer.clone())),
                None => Err(Failure::ConnectionRefused),
            };

            // A pending connect defers its outcome, refusal included, to `socket_finish_connect` after a watch, as the OS reports a refusal through `SO_ERROR`; a synchronous one answers here, as loopback does.
            let now = *self.clock.lock().expect(UNPOISONED);
            let at = match self.connects.get(&addr[..]) {
                Some(after) => after.map(|after| now + after),
                None if self.connect_pending => Some(now),
                None => {
                    *resource = Some(MockResource::Outbound(outcome?));

                    return Ok(());
                }
            };
            *resource = Some(MockResource::Connecting {
                outcome,
                at,
                due: false,
            });

            Err(Failure::WouldBlock)
        })
    }

    fn socket_finish_connect(&self, io: Handle) -> Result<(), Failure> {
        found(&io, |resource| match resource {
            Some(MockResource::Connecting { due: false, .. }) => Err(Failure::WouldBlock),
            Some(MockResource::Connecting { due: true, .. }) => {
                let Some(MockResource::Connecting { outcome, .. }) = resource.take() else {
                    unreachable!("the resource was just read");
                };

                *resource = Some(MockResource::Outbound(outcome?));

                Ok(())
            }
            Some(MockResource::Outbound(_)) => Ok(()),
            _ => Err(Failure::NotFound),
        })
    }

    fn tls_start(&self, io: Handle, _sni: Box<[u8]>) -> Result<(), Failure> {
        // The scripted host serves cleartext; a client TLS upgrade is a no-op identity over the existing outbound connection.
        named(&io, |resource| {
            matches!(resource, MockResource::Outbound(_))
        })
    }

    fn tls_server_config(&self, _cert: Box<[u8]>, _key: Box<[u8]>) -> Result<Handle, Failure> {
        // No real config under test — just mint a handle a program can hand back to `tls_start_server`.
        Ok(self.mint(MockResource::TlsConfig))
    }

    fn tls_start_server(&self, io: Handle, cfg: Handle) -> Result<(), Failure> {
        // A no-op identity over the accepted connection, given a configuration, each looked at under its own lock alone.
        named(&cfg, |resource| matches!(resource, MockResource::TlsConfig))?;
        named(&io, |resource| matches!(resource, MockResource::Inbound(_)))
    }

    fn socket_listen(&self, _addr: Box<[u8]>) -> Result<Handle, Failure> {
        Ok(self.mint(MockResource::Listener))
    }

    fn socket_accept(&self, io: Handle) -> Result<Handle, Failure> {
        named(&io, |resource| matches!(resource, MockResource::Listener))?;

        // Pull the next scripted request. An exhausted queue fails the accept, ending the serve loop, where a real one answers `WouldBlock` and the program waits on.
        let request = match self.inbound.lock().expect(UNPOISONED).pop_front() {
            Some(request) => request,
            None => return Err(Failure::NotFound),
        };

        let capture = {
            let mut captures = self.captures.lock().expect(UNPOISONED);
            let index = captures.len();
            captures.push(Vec::new());
            index
        };

        Ok(self.mint(MockResource::Inbound(MockServer {
            bytes: Chunked::scripted(request),
            capture,
        })))
    }

    fn handle_finish(&self, io: Handle) -> Answered<Result<(), Failure>> {
        match standard(&io) {
            Some(_) if self.closed(&io) => return Answered::Now(Err(Failure::Closed)),
            // Input has no sending half.
            Some(0) => return Answered::Now(Err(Failure::NotFound)),
            // An output is ended by being closed, as the native host ends one.
            Some(_) => {
                return match self.handle_close(io) {
                    Answered::Now(()) => Answered::Now(Ok(())),
                    Answered::Later(closed) => Answered::Later(closed.map(Ok)),
                };
            }
            None => {}
        }

        Answered::Now(found(&io, |resource| {
            let stream = match resource {
                Some(MockResource::Inbound(conn)) => &mut conn.bytes,
                Some(MockResource::Outbound(stream)) => stream,
                _ => return Err(Failure::NotFound),
            };

            // The scripted host ends a sending half at once — unless the script says a finish waits, as a TLS stream's does while its closure alert waits for the socket.
            let mut pending = self.pending_finishes.lock().expect(UNPOISONED);

            if *pending > 0 {
                *pending -= 1;

                return Err(Failure::WouldBlock);
            }

            stream.finish();
            self.socket_events
                .lock()
                .expect(UNPOISONED)
                .push(SocketEvent::Finished);

            Ok(())
        }))
    }

    fn handle_flush(&self, io: Handle) -> Result<(), Failure> {
        if matches!(io, Handle::Stdin | Handle::Stdout | Handle::Stderr) {
            return match self.closed(&io) {
                true => Err(Failure::Closed),
                false => Ok(()),
            };
        }

        named(&io, |resource| {
            matches!(
                resource,
                MockResource::File(_)
                    | MockResource::Inbound(_)
                    | MockResource::Outbound(_)
                    // The native host waits on either end of a child's pipe as on any descriptor, whichever way it is open.
                    | MockResource::Piped(_)
                    | MockResource::Sink
                    | MockResource::Serial(_)
                    | MockResource::Terminal
            )
        })?;

        self.socket_events
            .lock()
            .expect(UNPOISONED)
            .push(SocketEvent::Flushed);

        // The scripted host holds nothing of what it accepted, so a flush drains at once — unless the script says a flush waits, as a TLS stream's does while its records wait for the socket.
        let mut pending = self.pending_flushes.lock().expect(UNPOISONED);

        match *pending {
            0 => Ok(()),
            _ => {
                *pending -= 1;

                Err(Failure::WouldBlock)
            }
        }
    }

    fn handle_watch(&self, h: Handle, readable: bool, writable: bool) -> Handle {
        self.mint(MockResource::Watch {
            target: h,
            readable,
            writable,
        })
    }

    fn handle_ready(&self, on: Vec<Handle>) -> Vec<u64> {
        (0..)
            .zip(&on)
            .filter_map(|(place, handle)| self.ready(handle).then_some(place))
            .collect()
    }

    fn wait(&self, on: Vec<Handle>) -> Result<Waited, Refusal> {
        {
            let mut asked = self.asked.lock().expect(UNPOISONED);
            match *asked {
                Some((0, code)) => {
                    *asked = None;

                    return Ok(Waited::Ending(code));
                }
                Some((waits, code)) => *asked = Some((waits - 1, code)),
                None => {}
            }
        }

        let now = *self.clock.lock().expect(UNPOISONED);
        {
            // What a pause held back has come once it ends, whether or not this wait watches for it: a read after a wait on something else is served, as a terminal serves what was typed while its program slept.
            let mut input = self.input.lock().expect(UNPOISONED);
            let left = input.left();
            if self.input_pauses.lock().expect(UNPOISONED).end(now, left) {
                input.arm();
            }
        }

        loop {
            let seen = *self.wakes.count.lock().expect(UNPOISONED);

            if on.iter().any(|handle| self.ready(handle)) {
                return Ok(Waited::Ready);
            }

            // The wait sleeps until the soonest instant it holds out for, and everything due at or before it is ready.
            let soonest = on.iter().filter_map(due_at).min();

            if let Some(at) = soonest {
                let mut clock = self.clock.lock().expect(UNPOISONED);
                *clock = (*clock).max(at);

                return Ok(Waited::Ready);
            }

            // A native wait on watches alone sleeps until one is ready, and nothing moves a script but the program: one that readies none would be waited on without end, so the run is refused saying so. A reply to come is the one thing that moves elsewhere, so a wait that holds out for one sleeps until one wakes.
            if !on.iter().any(|handle| {
                named(handle, |resource| {
                    matches!(resource, MockResource::Later { .. })
                })
                .is_ok()
            }) {
                return Err(Refusal(
                    "the script readies none of the handles this wait holds out for".to_string(),
                ));
            }

            let count = self.wakes.count.lock().expect(UNPOISONED);
            let (count, waited) = self
                .wakes
                .rang
                .wait_timeout_while(count, LATER_LIMIT, |count| *count == seen)
                .expect(UNPOISONED);
            drop(count);

            if waited.timed_out() {
                return Err(Refusal(format!(
                    "no reply this wait holds out for came within {} seconds",
                    LATER_LIMIT.as_secs()
                )));
            }
        }
    }

    fn later(&self, mut reply: Later<Settled>) -> Result<Settled, Handle> {
        let nudge = Arc::new(MockNudge {
            woken: AtomicBool::new(false),
            wakes: Arc::clone(&self.wakes),
        });

        match reply.poll(&mut Context::from_waker(&nudge.waker())) {
            Poll::Ready(settled) => Ok(settled),
            Poll::Pending => Err(self.mint(MockResource::Later {
                reply: Awaited::new(reply),
                nudge,
            })),
        }
    }

    fn settled(&self, h: Handle, cut: bool) -> Result<Option<Ended>, Refusal> {
        let filed = locked(&h, |resource| {
            resource.take_if(|resource| matches!(resource, MockResource::Later { .. }))
        })
        .flatten();
        let Some(MockResource::Later { reply, nudge }) = filed else {
            return match cut {
                true => Ok(Some(Ended::Cut)),
                false => Err(Refusal(
                    "the call asks again with a handle that names no reply this host holds"
                        .to_string(),
                )),
            };
        };

        // With nothing locked, since what gives the reply may reach another resource.
        nudge.woken.store(false, Ordering::Release);
        match reply.ended(cut, &mut Context::from_waker(&nudge.waker())) {
            Ok(ended) => Ok(Some(ended)),
            Err(reply) => {
                locked(&h, |resource| {
                    *resource = Some(MockResource::Later { reply, nudge });
                });

                Ok(None)
            }
        }
    }

    fn handle_close(&self, io: Handle) -> Answered<()> {
        if let Some(place) = standard(&io) {
            let was_closed =
                std::mem::replace(&mut self.closed.lock().expect(UNPOISONED)[place], true);

            return match self.output_is_a_file && place > 0 && !was_closed {
                true => Answered::Later(Looked::worked(&Told::default(), ())),
                false => Answered::Now(()),
            };
        }

        // A terminal still taken is given back before its handle goes, as the native host gives it back while the descriptor still reaches it.
        self.give_back(&io);

        match let_go(&io) {
            // Closed once what was asked of it before is over, though its handle names nothing from here on.
            Some(MockResource::File(open)) => {
                let turn = open.turns.stand();
                let told = Told::default();
                let looking = told.clone();
                // A close that is cut is made all the same, so nothing tells its turn of one.
                let first =
                    async move { turn.comes_unless(&Told::default()).await.then_some(turn) };

                Answered::Later(Later::after(told, first, move |turn| {
                    Looked::worked(&looking, ()).map(move |()| drop(turn))
                }))
            }
            Some(
                MockResource::Inbound(_)
                | MockResource::Outbound(_)
                | MockResource::Connecting { .. },
            ) => {
                self.socket_events
                    .lock()
                    .expect(UNPOISONED)
                    .push(SocketEvent::Closed);

                Answered::Now(())
            }
            _ => Answered::Now(()),
        }
    }

    fn handle_read(&self, io: Handle, count: u64) -> Answered<Result<Option<Box<[u8]>>, Failure>> {
        let Some(open) = open_file(&io).filter(|_| count > 0) else {
            return Answered::Now(self.stream_read(io, count));
        };

        // One not open to be read says so in its turn, as the system says it to the read.
        let open_for = self.stream(&io, Direction::Read);
        let files = self.files.clone();
        let turn = open.turns.stand();
        let told = Told::default();
        let [waiting, looking] = [told.clone(), told.clone()];
        let first = async move { turn.comes_unless(&waiting).await.then_some(turn) };

        // Read as its call reads the reply, so a read that is cut takes nothing, as the native host's does.
        Answered::Later(Later::after(told, first, move |turn| {
            Looked::worked(&looking, ()).map(move |()| {
                let _over_with_this = turn;
                open_for?;
                let mut position = open.position.lock().expect(UNPOISONED);

                files
                    .with(&open.path, |contents| {
                        serve_from(contents, &mut position, count)
                    })
                    .map(|read| read.map(Vec::into_boxed_slice))
            })
        }))
    }

    fn handle_write(&self, io: Handle, bytes: Box<[u8]>) -> Answered<Result<(), Failure>> {
        let Some(open) = open_file(&io).filter(|_| !bytes.is_empty()) else {
            let is_filed = self.output_is_a_file
                && !bytes.is_empty()
                && matches!(io, Handle::Stdout | Handle::Stderr);
            let wrote = self.stream_write(io, bytes);

            return match is_filed {
                true => Answered::Later(Looked::worked(&Told::default(), wrote)),
                false => Answered::Now(wrote),
            };
        };

        let open_for = self.stream(&io, Direction::Write);
        let files = self.files.clone();
        let turn = open.turns.stand();
        let told = Told::default();
        let looking = told.clone();
        let first = async move { turn.comes_unless(&Told::default()).await.then_some(turn) };

        // Written as its turn comes, a cut or not, as the native host writes it; and the file is the next one's once it is written, whenever the reply is read.
        Answered::Later(Later::after(told, first, move |turn| {
            let wrote = open_for.map(|()| open.write(&files, &bytes));
            drop(turn);

            Looked::worked(&looking, wrote)
        }))
    }

    fn clock_wall(&self) -> Result<ClockReading, Refusal> {
        let scripted = self
            .clock_wall_seq
            .lock()
            .expect(UNPOISONED)
            .pop_front()
            .unwrap_or((0, 0));

        reading(nanoseconds(scripted)).ok_or_else(|| past_the_wire("the wall clock"))
    }

    fn releases_pending(&self, pending: bool) {
        self.releases_pending
            .lock()
            .expect(UNPOISONED)
            .push(pending);
    }

    fn clock_deadline(&self, secs: i64, nanos: u64) -> Handle {
        self.mint(MockResource::Deadline {
            at: nanoseconds((secs, nanos)),
        })
    }

    fn clock_mono(&self) -> Result<ClockReading, Refusal> {
        let mut clock = self.clock.lock().expect(UNPOISONED);
        if let Some(scripted) = self.clock_mono_seq.lock().expect(UNPOISONED).pop_front() {
            *clock = (*clock).max(nanoseconds(scripted));
        }

        reading(*clock).ok_or_else(|| past_the_wire("the monotonic clock"))
    }

    fn rand_word(&self) -> Result<u64, Refusal> {
        let mut state = self.rng.lock().expect(UNPOISONED);

        // xorshift64: deterministic and reproducible across runs.
        let mut x = *state;
        x ^= x << 13;
        x ^= x >> 7;
        x ^= x << 17;
        *state = x;

        Ok(x)
    }

    fn proc_args(&self) -> Result<CommandLine, Refusal> {
        let (program, arguments) = self
            .args
            .split_first()
            .ok_or_else(|| Refusal("the program was scripted under no name".to_string()))?;

        Ok(CommandLine {
            program: program.as_slice().into(),
            arguments: arguments.iter().map(|arg| arg.as_slice().into()).collect(),
        })
    }

    fn proc_env(&self, name: Box<[u8]>) -> Option<Box<[u8]>> {
        a_variable(&name).ok()?;

        self.env.get(&name[..]).map(|value| value.as_slice().into())
    }

    fn proc_exit(&self, code: u8) -> ExitAsked {
        ExitAsked(code)
    }

    fn tty_take(&self, io: Handle, leave: Box<[u8]>) -> Result<(), Failure> {
        let leave = leave.into_vec();
        terminal(&io)?;

        let mut taken = self.taken.lock().expect(UNPOISONED);

        match taken.iter_mut().find(|(held, _)| *held == io) {
            Some((_, held)) => *held = leave,
            None => taken.push((io, leave)),
        }
        self.raw_modes.lock().expect(UNPOISONED).push(true);

        Ok(())
    }

    fn tty_give(&self, io: Handle) -> Result<(), Failure> {
        // What was never taken, no terminal among it, has nothing to give back.
        descriptor(&io)?;

        self.give_back(&io);

        Ok(())
    }

    fn tty_size(&self, io: Handle) -> Result<TtySize, Failure> {
        terminal(&io)?;

        let mut sizes = self.tty_sizes.lock().expect(UNPOISONED);
        let size = if sizes.len() > 1 {
            sizes.pop_front()
        } else {
            sizes.front().copied()
        };

        match size {
            Some((cols, rows)) => Ok(TtySize { cols, rows }),
            None => Err(Failure::NoTerminal),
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
        let answer = || -> Result<Handle, Failure> {
            let path = path.into_vec();
            // Refused in the native host's order: a frame or a speed outside the row's ranges before the device is looked for.
            if serial_frame(data_bits, parity, stop_bits, flow).is_none()
                || serial_speed(baud).is_none()
            {
                return Err(Failure::Other(ErrnoCodes::EINVAL));
            }
            a_path(&path)?;

            let Some(chunks) = self.serial_devices.get(&path) else {
                return Err(Failure::NotFound);
            };

            self.serial_opens.lock().expect(UNPOISONED).push((
                path.clone(),
                [baud, data_bits, parity.code(), stop_bits, flow.code()],
            ));

            Ok(self.mint(MockResource::Serial(MockSerial {
                bytes: Chunked::scripted(script(chunks.clone(), Ending::Open)),
                path,
            })))
        };

        Looked::worked(&Told::default(), answer())
    }

    fn serial_control(&self, io: Handle, op: SerialOp, on: bool) -> Result<(), Failure> {
        found(&io, |resource| {
            // A handle that is not a port — a standard stream, or a file, a pipe or a socket — is `NotFound`, as the native host answers by the kind it filed.
            let Some(MockResource::Serial(port)) = resource else {
                return Err(Failure::NotFound);
            };

            if op == SerialOp::DiscardInput {
                port.bytes.discard();
            }

            self.serial_controls
                .lock()
                .expect(UNPOISONED)
                .push((op.code(), on));

            Ok(())
        })
    }

    fn serial_drain(&self, io: Handle) -> Later<Result<(), Failure>> {
        let path = found(&io, |resource| match resource {
            Some(MockResource::Serial(port)) => Ok(port.path.clone()),
            _ => Err(Failure::NotFound),
        });

        match path {
            Ok(path) => {
                self.serial_drains.lock().expect(UNPOISONED).push(path);

                // The in-memory port takes every write whole, so nothing is ever left to send: the wait is over once looked at.
                Looked::later(Ok(()))
            }
            Err(failure) => Later::new(future::ready(Err(failure))),
        }
    }

    fn serial_list(&self) -> Result<Vec<Box<[u8]>>, Failure> {
        // In byte order, as the native host sorts what the system has.
        let mut paths = self.serial_devices.keys().cloned().collect::<Vec<_>>();

        paths.sort();

        Ok(paths.into_iter().map(Vec::into_boxed_slice).collect())
    }

    fn file_link_stat(&self, path: Box<[u8]>) -> Later<Result<FileStat, Failure>> {
        // The scripted disk holds no links, so what is at a path is what `file_stat` finds there.
        self.file_stat(path)
    }

    fn file_stat(&self, path: Box<[u8]>) -> Later<Result<FileStat, Failure>> {
        let answer = || -> Result<FileStat, Failure> {
            a_path(&path)?;
            // The scripted disk keeps no timestamps, so a modification time is the epoch.
            let (kind, size) = self.files.stat(&path)?;

            Ok(FileStat {
                kind,
                size: size as u64,
                mtime_secs: 0,
                mtime_nanos: 0,
            })
        };

        Looked::worked(&Told::default(), answer())
    }

    fn file_remove(&self, path: Box<[u8]>) -> Later<Result<(), Failure>> {
        let answer = || -> Result<(), Failure> {
            a_path(&path)?;
            self.files.remove_file(&path)
        };

        Looked::worked(&Told::default(), answer())
    }

    fn file_rename(&self, from: Box<[u8]>, to: Box<[u8]>) -> Later<Result<(), Failure>> {
        let answer = || -> Result<(), Failure> {
            a_path(&from)?;
            a_path(&to)?;
            self.files.rename(&from, &to)
        };

        Looked::worked(&Told::default(), answer())
    }

    fn dir_list(&self, path: Box<[u8]>, whole: bool) -> Later<Result<Vec<Box<[u8]>>, TreeFailure>> {
        let answer = || -> Result<Vec<Box<[u8]>>, TreeFailure> {
            a_path(&path)?;
            // Nothing in the scripted disk is refused beneath a directory it lists, so what fails is the path handed over.
            let names = match whole {
                true => self.files.walk(&path),
                false => self.files.list(&path),
            }?;

            Ok(names.into_iter().map(Vec::into_boxed_slice).collect())
        };

        Looked::worked(&Told::default(), answer())
    }

    fn dir_create(&self, path: Box<[u8]>, _private: bool) -> Later<Result<(), Failure>> {
        let answer = || -> Result<(), Failure> {
            a_path(&path)?;
            self.files.create_dir(&path)
        };

        Looked::worked(&Told::default(), answer())
    }

    fn dir_remove(&self, path: Box<[u8]>, whole: bool) -> Later<Result<(), TreeFailure>> {
        let answer = || -> Result<(), TreeFailure> {
            a_removal(&path)?;
            match whole {
                true => self.files.remove_tree(&path),
                false => self.files.remove_dir(&path),
            }
            .map_err(TreeFailure::from)
        };

        Looked::worked(&Told::default(), answer())
    }

    fn proc_cwd(&self) -> Result<Box<[u8]>, Failure> {
        Ok(self.cwd.as_slice().into())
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
        let script = argv
            .first()
            .and_then(|program| self.children.get(&program[..]))
            .cloned();
        let minted = Arc::clone(&self.minted);

        // Started as its call reads the reply, as the native host starts it, so one that is cut has started nothing.
        Looked::worked(&Told::default(), ()).map(move |()| {
            a_program(&argv, cwd.as_deref(), &env)?;

            // An empty path names no directory, which the system fails as one it cannot find; any other is taken as given, a scripted child having no directory to be in.
            if cwd.is_some_and(|directory| directory.is_empty()) {
                return Err(Failure::NotFound);
            }

            // An unscripted program is one the host cannot find, as an unknown path is to `file_open`; the script is keyed by `argv[0]`.
            let script = script.ok_or(Failure::NotFound)?;

            // Each stream is filed only where the guest asked for a pipe; the scripted child has already written everything it ever will.
            let piped = |mode: StdioMode, bytes: Vec<u8>| {
                (mode == StdioMode::Pipe)
                    .then(|| minted_among(&minted, MockResource::Piped(Chunked::new(vec![bytes]))))
            };

            Ok(ChildHandles {
                stdin: (stdin == StdioMode::Pipe)
                    .then(|| minted_among(&minted, MockResource::Sink)),
                stdout: piped(stdout, script.stdout),
                stderr: piped(stderr, script.stderr),
                child: minted_among(
                    &minted,
                    MockResource::Child(MockChild {
                        program: argv[0].to_vec(),
                        exit: script.exit,
                    }),
                ),
            })
        })
    }

    fn proc_wait(&self, child: Handle) -> Result<ChildExit, Failure> {
        // Only an ended child is consumed: a running one answers `would_block`, and anything that is not a child stays filed.
        let exit = found(&child, |resource| match resource {
            Some(MockResource::Child(scripted)) => scripted.exit.ok_or(Failure::WouldBlock),
            _ => Err(Failure::NotFound),
        })?;

        let_go(&child);

        Ok(exit)
    }

    fn proc_kill(&self, child: Handle) -> Result<(), Failure> {
        found(&child, |resource| match resource {
            // A running child ends by the signal, which is recorded; an ended one is not signaled at all, as the native host never signals a pid it has reaped.
            Some(MockResource::Child(scripted)) => {
                if scripted.exit.is_none() {
                    self.kills
                        .lock()
                        .expect(UNPOISONED)
                        .push(scripted.program.clone());
                    scripted.exit = Some(ChildExit::Signal(SIGKILL));
                }

                Ok(())
            }
            _ => Err(Failure::NotFound),
        })
    }
}

/// A scripted `(secs, nanos)` as nanoseconds on the mock's timeline.
fn nanoseconds((secs, nanos): (i64, u64)) -> i128 {
    i128::from(secs) * NANOS_PER_SECOND + i128::from(nanos)
}

/// A point of the timeline as the reading the wire carries: the seconds floored and the nanoseconds past them. None past a signed 64-bit count of seconds, which the clock rows refuse.
fn reading(at: i128) -> Option<ClockReading> {
    Some(ClockReading {
        secs: i64::try_from(at.div_euclid(NANOS_PER_SECOND)).ok()?,
        nanos: u64::try_from(at.rem_euclid(NANOS_PER_SECOND)).ok()?,
    })
}

/// The nanoseconds of a second.
const NANOS_PER_SECOND: i128 = 1_000_000_000;

/// Why a mock clock row answers nothing: a reading the wire's signed 64-bit seconds cannot carry.
fn past_the_wire(clock: &str) -> Refusal {
    Refusal(format!(
        "{clock} reads past what a signed 64-bit count of seconds holds"
    ))
}

/// Serve up to `count` bytes of `contents` from `*position`, advancing the cursor; the end of the stream once it reaches the end. The shape of a file read, which is always ready; a stream reads through [`Chunked`] instead.
fn serve_from(
    contents: &[u8],
    position: &mut usize,
    count: u64,
) -> Result<Option<Vec<u8>>, Failure> {
    if *position >= contents.len() {
        return Ok(None);
    }

    let stop = contents.len().min(position.saturating_add(count as usize));
    let bytes = contents[*position..stop].to_vec();
    *position = stop;

    Ok(Some(bytes))
}

/// One step of a scripted connection's life, inbound or outbound: what a test reads the order of.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SocketEvent {
    /// A write, by the bytes it took.
    Wrote(usize),
    /// A flush of what the host holds of a handle it knows, whatever it answered.
    Flushed,
    /// A read that answered the end of the stream.
    Ended,
    /// The sending half was ended.
    Finished,
    /// The handle was closed.
    Closed,
}

/// The inspectable side of a [`MockHost`]: the shared buffers the run writes into. The host is moved into the runner, so a test holds this handle to read stdout, files, and server captures back out afterwards.
pub struct MockIo {
    output: Arc<Mutex<Vec<u8>>>,
    errors: Arc<Mutex<Vec<u8>>>,
    files: MockFileSystem,
    captures: Arc<Mutex<Vec<Vec<u8>>>>,
    socket_events: Arc<Mutex<Vec<SocketEvent>>>,
    raw_modes: Arc<Mutex<Vec<bool>>>,
    releases_pending: Arc<Mutex<Vec<bool>>>,
    kills: Arc<Mutex<Vec<Vec<u8>>>>,
    serial_opens: Arc<Mutex<Vec<SerialOpen>>>,
    serial_controls: Arc<Mutex<Vec<(u64, bool)>>>,
    serial_written: Arc<Mutex<HashMap<Vec<u8>, Vec<u8>>>>,
    serial_drains: Arc<Mutex<Vec<Vec<u8>>>>,
    minted: Arc<Mutex<Vec<Handle>>>,
}

impl MockIo {
    /// What the guest was answered a handle to and the host still files, each by its kind, in the order they were made: empty once a program has closed everything it opened. A standard stream is no such handle.
    pub fn held(&self) -> Vec<&'static str> {
        let minted = self.minted.lock().expect(UNPOISONED);

        minted
            .iter()
            .filter_map(|handle| {
                locked(handle, |resource| resource.as_ref().map(MockResource::kind)).flatten()
            })
            .collect()
    }

    /// Every byte the guest wrote to stdout and stderr, concatenated in write order.
    pub fn output(&self) -> Vec<u8> {
        self.output.lock().expect(UNPOISONED).clone()
    }

    /// The stderr half of [`output`](Self::output) alone, in write order. Reading both is how a fixture shows which stream a byte went to — a diagnostic belongs on this one and a result on the other, and the concatenation cannot tell them apart.
    pub fn errors(&self) -> Vec<u8> {
        self.errors.lock().expect(UNPOISONED).clone()
    }

    /// The contents of `path` in the in-memory filesystem after the run, or `None` if it was never seeded or written.
    pub fn file(&self, path: &[u8]) -> Option<Vec<u8>> {
        self.files.get(path)
    }

    /// The captured server responses: one entry per accepted connection, the concatenation of the bytes its handler wrote back.
    pub fn captures(&self) -> Vec<Vec<u8>> {
        self.captures.lock().expect(UNPOISONED).clone()
    }

    /// What happened on the scripted connections, in order: each write, each flush, each read that met the end of the stream, each finish and each close.
    pub fn socket_events(&self) -> Vec<SocketEvent> {
        self.socket_events.lock().expect(UNPOISONED).clone()
    }

    /// Every switch of the terminal, in order: `true` where the guest took it, `false` where it was given back, by the guest or as the host was dropped.
    pub fn raw_modes(&self) -> Vec<bool> {
        self.raw_modes.lock().expect(UNPOISONED).clone()
    }

    /// Everything the guest's scopes told of their releases, in order: `true` where one has its first pending, `false` where its last has run.
    pub fn releases_pending(&self) -> Vec<bool> {
        self.releases_pending.lock().expect(UNPOISONED).clone()
    }

    /// The program names of the children the guest killed, in order.
    pub fn kills(&self) -> Vec<Vec<u8>> {
        self.kills.lock().expect(UNPOISONED).clone()
    }

    /// Every serial port the guest opened, in order: its path and `[baud, data_bits, parity, stop_bits, flow]`.
    pub fn serial_opens(&self) -> Vec<(Vec<u8>, [u64; 5])> {
        self.serial_opens.lock().expect(UNPOISONED).clone()
    }

    /// Every control the guest applied to an open serial port, in order: the [`SerialOp`] code and the level.
    pub fn serial_controls(&self) -> Vec<(u64, bool)> {
        self.serial_controls.lock().expect(UNPOISONED).clone()
    }

    /// Every drain the guest started on an open serial port, in order, by the port's path.
    pub fn serial_drains(&self) -> Vec<Vec<u8>> {
        self.serial_drains.lock().expect(UNPOISONED).clone()
    }

    /// What the guest wrote to the serial port at `path`, concatenated in write order.
    pub fn serial_written(&self, path: &[u8]) -> Vec<u8> {
        self.serial_written
            .lock()
            .expect(UNPOISONED)
            .get(path)
            .cloned()
            .unwrap_or_default()
    }
}

/// Fluent seed for a [`MockHost`]: gather the scripted inputs (stdin, files, network endpoints, clocks, …) as plain values, then [`build`](Self::build) wraps them for the run and hands back the host and its [`MockIo`].
#[derive(Default)]
pub struct MockHostBuilder {
    input: Vec<u8>,
    input_chunks: Vec<Vec<u8>>,
    input_pauses: Vec<usize>,
    files: HashMap<Vec<u8>, Vec<u8>>,
    endpoints: HashMap<Vec<u8>, Script>,
    resolving: HashMap<Vec<u8>, Vec<Vec<u8>>>,
    inbound: VecDeque<Script>,
    connect_pending: bool,
    /// How long an endpoint takes to answer a connect, in nanoseconds of the mock's one timeline, or none where it never does. One not held here answers as `connect_pending` says.
    connects: HashMap<Vec<u8>, Option<i128>>,
    pending_flushes: u64,
    pending_finishes: u64,
    asked: Option<(u64, u8)>,
    clock_wall_seq: VecDeque<(i64, u64)>,
    clock_mono_seq: VecDeque<(i64, u64)>,
    args: Option<Vec<Vec<u8>>>,
    env: HashMap<Vec<u8>, Vec<u8>>,
    tty_sizes: VecDeque<(u64, u64)>,
    dirs: BTreeSet<Vec<u8>>,
    output_is_a_file: bool,
    cwd: Option<Vec<u8>>,
    children: HashMap<Vec<u8>, MockChildScript>,
    serial_devices: HashMap<Vec<u8>, Vec<Vec<u8>>>,
}

impl MockHostBuilder {
    /// Script standard output and standard error as one file, as `program > file 2>&1` makes them: each write is written as it is asked and answered later, as the native host answers a file's.
    pub fn output_is_a_file(mut self) -> Self {
        self.output_is_a_file = true;

        self
    }

    /// Script the children `proc_spawn` can start: `(program, stdout, stderr, exit)`. Spawning an unscripted program is `NotFound`.
    pub fn children<P, O, E, I>(mut self, children: I) -> Self
    where
        P: AsRef<[u8]>,
        O: AsRef<[u8]>,
        E: AsRef<[u8]>,
        I: IntoIterator<Item = (P, O, E, ChildExit)>,
    {
        self.children
            .extend(children.into_iter().map(|(program, stdout, stderr, exit)| {
                (
                    program.as_ref().to_vec(),
                    MockChildScript {
                        stdout: stdout.as_ref().to_vec(),
                        stderr: stderr.as_ref().to_vec(),
                        exit: Some(exit),
                    },
                )
            }));

        self
    }

    /// Script children `proc_spawn` can start that write nothing and run until `proc_kill` ends them.
    pub fn running_children<P: AsRef<[u8]>, I: IntoIterator<Item = P>>(
        mut self,
        programs: I,
    ) -> Self {
        self.children.extend(programs.into_iter().map(|program| {
            (
                program.as_ref().to_vec(),
                MockChildScript {
                    stdout: Vec::new(),
                    stderr: Vec::new(),
                    exit: None,
                },
            )
        }));

        self
    }

    /// Seed empty directories; the directories above every seeded file exist without being named here.
    pub fn dirs<P: AsRef<[u8]>, I: IntoIterator<Item = P>>(mut self, dirs: I) -> Self {
        self.dirs
            .extend(dirs.into_iter().map(|dir| dir.as_ref().to_vec()));

        self
    }

    /// Script the working directory `proc_cwd` answers; `/` when unset.
    pub fn cwd(mut self, path: impl AsRef<[u8]>) -> Self {
        self.cwd = Some(path.as_ref().to_vec());

        self
    }

    /// Give the host a controlling terminal of `cols` by `rows`: `file_open` answers it at `/dev/tty`, reading the scripted standard input and writing where standard output writes, `tty_size` answers its size and `tty_take` and `tty_give` record its switches. Without one, opening `/dev/tty` answers `ENXIO`, and `tty_take` and `tty_size` answer `ENOTTY` of any other handle.
    pub fn tty_size(self, cols: u64, rows: u64) -> Self {
        self.tty_sizes([(cols, rows)])
    }

    /// Set the terminal sizes served by successive `tty_size` calls, repeating the last after the script ends. An empty script gives the host no terminal. Raw-mode switches do not advance the script.
    pub fn tty_sizes(mut self, sizes: impl IntoIterator<Item = (u64, u64)>) -> Self {
        self.tty_sizes = sizes.into_iter().collect();

        self
    }

    /// Append one line to scripted stdin; the newline the terminal would deliver is appended for you.
    fn stdin_line(mut self, line: impl AsRef<[u8]>) -> Self {
        self.input.extend_from_slice(line.as_ref());
        self.input.push(b'\n');

        self
    }

    /// Append several newline-terminated lines to scripted stdin, in order. However many calls write them, the lines are one chunk and are due from the start, so a reader of them never waits.
    pub fn stdin_lines<L: AsRef<[u8]>, I: IntoIterator<Item = L>>(mut self, lines: I) -> Self {
        for line in lines {
            self = self.stdin_line(line);
        }

        self
    }

    /// Append the chunks standard input delivers, verbatim: nothing is terminated for you, and each chunk is served only once a watch has armed it, or the pause before it has ended, so a reader waits between them. This is how a raw-mode program's keystrokes are scripted — one chunk per burst, `0x[0x1b, 0x5b, 0x41]` for an arrow key — and the only way a read of standard input that waits is put under test. Whatever [`stdin_lines`](Self::stdin_lines) wrote precedes these, as the one chunk it is.
    pub fn stdin_chunks<C: AsRef<[u8]>>(mut self, chunks: Vec<C>) -> Self {
        self.input_chunks.extend(chunk_list(chunks));

        self
    }

    /// Pause standard input before the chunks appended after this: nothing more is ready until a wait has slept past a deadline, so a program that waits on its input and a deadline at once has the deadline come there, whichever it steps first, as it would where a person stops typing. The pause ends where the next wait begins, whatever that waits on, and what it held back has come then: a program that slept meanwhile reads it at once. Two with no chunk between them are two deadlines.
    pub fn stdin_pause(mut self) -> Self {
        self.input_pauses.push(self.input_chunks.len());

        self
    }

    /// Seed the in-memory filesystem with `(path, contents)` entries.
    pub fn files<P, C, I>(mut self, files: I) -> Self
    where
        P: AsRef<[u8]>,
        C: AsRef<[u8]>,
        I: IntoIterator<Item = (P, C)>,
    {
        self.files.extend(
            files
                .into_iter()
                .map(|(path, contents)| (path.as_ref().to_vec(), contents.as_ref().to_vec())),
        );

        self
    }

    /// Script the network endpoints served by `socket_connect`: `(host:port, response)` pairs, each response served whole and ready at once. Connecting to an unscripted endpoint is refused.
    pub fn net<E, R, I>(self, endpoints: I) -> Self
    where
        E: AsRef<[u8]>,
        R: AsRef<[u8]>,
        I: IntoIterator<Item = (E, R)>,
    {
        self.net_chunks(
            endpoints
                .into_iter()
                .map(|(endpoint, response)| (endpoint, vec![response])),
        )
    }

    /// Script the network endpoints served by `socket_connect` as `(host:port, chunks)` pairs: a read serves one chunk, and the next is served only after a watch has found the connection readable, so a reader that waits between chunks is exercised.
    pub fn net_chunks<E, C, I>(mut self, endpoints: I) -> Self
    where
        E: AsRef<[u8]>,
        C: AsRef<[u8]>,
        I: IntoIterator<Item = (E, Vec<C>)>,
    {
        self.endpoints
            .extend(endpoints.into_iter().map(|(endpoint, chunks)| {
                (endpoint.as_ref().to_vec(), script(chunks, Ending::Closed))
            }));

        self
    }

    /// Script network endpoints as `net_chunks` does, whose peer resets the connection once its chunks are read: the read after them answers `ConnectionReset`.
    pub fn net_reset<E, C, I>(mut self, endpoints: I) -> Self
    where
        E: AsRef<[u8]>,
        C: AsRef<[u8]>,
        I: IntoIterator<Item = (E, Vec<C>)>,
    {
        self.endpoints.extend(
            endpoints.into_iter().map(|(endpoint, chunks)| {
                (endpoint.as_ref().to_vec(), script(chunks, Ending::Reset))
            }),
        );

        self
    }

    /// Script network endpoints as `net_chunks` does, whose peer never closes: a read past its chunks answers `WouldBlock` whatever the client has finished, so a client that reads to the close is refused its wait, or waits out its own deadline.
    pub fn net_open<E, C, I>(mut self, endpoints: I) -> Self
    where
        E: AsRef<[u8]>,
        C: AsRef<[u8]>,
        I: IntoIterator<Item = (E, Vec<C>)>,
    {
        self.endpoints.extend(
            endpoints.into_iter().map(|(endpoint, chunks)| {
                (endpoint.as_ref().to_vec(), script(chunks, Ending::Open))
            }),
        );

        self
    }

    /// Script network endpoints as `net_chunks` does, whose peer answered and stopped reading before the client wrote: every write to it fails with a broken pipe, and its chunks are still there to read, as a reply sent ahead of a close is.
    pub fn net_deaf<E, C, I>(mut self, endpoints: I) -> Self
    where
        E: AsRef<[u8]>,
        C: AsRef<[u8]>,
        I: IntoIterator<Item = (E, Vec<C>)>,
    {
        self.endpoints
            .extend(endpoints.into_iter().map(|(endpoint, chunks)| {
                let peer = Script {
                    deaf: true,
                    ..script(chunks, Ending::Closed)
                };

                (endpoint.as_ref().to_vec(), peer)
            }));

        self
    }

    /// Script the serial devices `serial_list` names and `serial_open` finds: `(path, chunks)`, each port serving its chunks as `net_open` serves a response — the first arrived by the open, each later one once a watch arms it, and no end after them, since a port ends only where it hangs up. Opening an unscripted path is `NotFound`.
    pub fn serial<P, C, I>(mut self, devices: I) -> Self
    where
        P: AsRef<[u8]>,
        C: AsRef<[u8]>,
        I: IntoIterator<Item = (P, Vec<C>)>,
    {
        self.serial_devices.extend(
            devices
                .into_iter()
                .map(|(path, chunks)| (path.as_ref().to_vec(), chunk_list(chunks))),
        );

        self
    }

    /// Script `name` to resolve to `hosts`, in the order a resolver puts them, each an endpoint `net` scripts or one nothing listens at. A lookup answers them as the native host's does, with those that are IPv6 addresses and the others in turn.
    pub fn resolving<H: AsRef<[u8]>>(
        mut self,
        name: &str,
        hosts: impl IntoIterator<Item = H>,
    ) -> Self {
        self.resolving.insert(
            name.as_bytes().to_vec(),
            hosts
                .into_iter()
                .map(|host| host.as_ref().to_vec())
                .collect(),
        );

        self
    }

    /// Make every `socket_connect` pend: it answers `WouldBlock`, a watch marks the socket writable, and `socket_finish_connect` then answers what a synchronous connect would have — the way a connect to a remote peer settles.
    pub fn connect_pending(mut self) -> Self {
        self.connect_pending = true;

        self
    }

    /// Script how many milliseconds of the mock's one timeline each endpoint takes to answer a connect, or none where it never does: the connect answers `WouldBlock`, a wait sleeps until the instant it is answered, and `socket_finish_connect` then answers what a synchronous connect would have.
    pub fn connect_after<E: AsRef<[u8]>>(
        mut self,
        endpoints: impl IntoIterator<Item = (E, Option<u64>)>,
    ) -> Self {
        self.connects
            .extend(endpoints.into_iter().map(|(endpoint, after)| {
                (
                    endpoint.as_ref().to_vec(),
                    after.map(|after| i128::from(after) * (NANOS_PER_SECOND / 1_000)),
                )
            }));

        self
    }

    /// Make the first `count` flushes of a handle the host knows answer `WouldBlock`, as a TLS stream's do while its records wait for the socket, so a caller that retries a flush is exercised.
    pub fn pending_flushes(mut self, count: u64) -> Self {
        self.pending_flushes = count;

        self
    }

    /// Script the inbound requests served by `socket_accept`, one per accepted connection (FIFO), each served whole and ready at once. An exhausted queue makes `socket_accept` fail, which ends a `serve` loop, where a real one answers `WouldBlock` and the program waits on.
    pub fn inbound<R: AsRef<[u8]>, I: IntoIterator<Item = R>>(self, requests: I) -> Self {
        self.inbound_chunks(requests.into_iter().map(|request| vec![request]))
    }

    /// Script the inbound requests served by `socket_accept` as chunk lists, one list per accepted connection, served as `net_chunks` serves a response.
    pub fn inbound_chunks<C: AsRef<[u8]>, I: IntoIterator<Item = Vec<C>>>(
        mut self,
        requests: I,
    ) -> Self {
        self.inbound.extend(
            requests
                .into_iter()
                .map(|chunks| script(chunks, Ending::Closed)),
        );

        self
    }

    /// Script inbound requests as `inbound_chunks` does, whose peer keeps its sending half open after its chunks, as one waiting on a reply does, and closes once the server has finished its own: until then a read past the chunks answers `WouldBlock` and no watch finds the connection readable, so a server that reads past its request's end is refused its wait.
    pub fn inbound_waiting<C: AsRef<[u8]>, I: IntoIterator<Item = Vec<C>>>(
        mut self,
        requests: I,
    ) -> Self {
        self.inbound.extend(
            requests
                .into_iter()
                .map(|chunks| script(chunks, Ending::Waiting)),
        );

        self
    }

    /// Script inbound requests as `inbound_chunks` does, whose peer never closes: a read past its chunks answers `WouldBlock` whatever the server has finished, so a server that waits on the peer's close leaves only when its own patience ends.
    pub fn inbound_open<C: AsRef<[u8]>, I: IntoIterator<Item = Vec<C>>>(
        mut self,
        requests: I,
    ) -> Self {
        self.inbound.extend(
            requests
                .into_iter()
                .map(|chunks| script(chunks, Ending::Open)),
        );

        self
    }

    /// Make the first `count` finishes of a scripted connection answer `WouldBlock`, as a TLS stream's do while its closure alert waits for the socket, so a caller that retries a finish is exercised.
    pub fn pending_finishes(mut self, count: u64) -> Self {
        self.pending_finishes = count;

        self
    }

    /// Have the run asked to end from outside the program, with `code`, at the wait it makes after `waits` others, as the native host asks it where a terminating signal arrives. That one asks only a run with a release pending, and ends the process of any other: this one asks whichever it is, so what a test says of a run with none is what no process shows.
    pub fn asked_to_end(mut self, waits: u64, code: u8) -> Self {
        self.asked = Some((waits, code));

        self
    }

    /// Script the wall-clock readings served by `clock_wall`, in order, each `(secs, nanos)`. When the script is exhausted `clock_wall` falls back to `(0, 0)`.
    pub fn wall<I: IntoIterator<Item = (i64, u64)>>(mut self, readings: I) -> Self {
        self.clock_wall_seq.extend(readings);

        self
    }

    /// Script the monotonic readings served by `clock_mono`, in order, each `(secs, nanos)`: each moves the mock's one timeline forward to it, and one behind where a wait has slept reads where the wait left it. When the script is exhausted `clock_mono` reads the timeline.
    pub fn mono<I: IntoIterator<Item = (i64, u64)>>(mut self, readings: I) -> Self {
        self.clock_mono_seq.extend(readings);

        self
    }

    /// Set the process arguments `proc_args` answers, the program's name first and its arguments after it. A host that is not told runs its program under the name `program` with no arguments, and one told an empty list has no name and refuses the row.
    pub fn args<A: AsRef<[u8]>, I: IntoIterator<Item = A>>(mut self, args: I) -> Self {
        self.args = Some(args.into_iter().map(|a| a.as_ref().to_vec()).collect());

        self
    }

    /// Set the environment served by `proc_env`: `(name, value)` pairs.
    pub fn env<N, V, I>(mut self, vars: I) -> Self
    where
        N: AsRef<[u8]>,
        V: AsRef<[u8]>,
        I: IntoIterator<Item = (N, V)>,
    {
        self.env = vars
            .into_iter()
            .map(|(name, value)| (name.as_ref().to_vec(), value.as_ref().to_vec()))
            .collect();

        self
    }

    /// Wrap the seeded values into a live host and its [`MockIo`] inspection handle: the host is moved into the runner, the handle stays behind.
    pub fn build(self) -> (MockHost, MockIo) {
        let output = Arc::new(Mutex::new(Vec::new()));
        let errors = Arc::new(Mutex::new(Vec::new()));
        let files = MockFileSystem::new(self.files, self.dirs);
        let captures = Arc::new(Mutex::new(Vec::new()));
        let socket_events = Arc::new(Mutex::new(Vec::new()));
        let raw_modes = Arc::new(Mutex::new(Vec::new()));
        let releases_pending = Arc::new(Mutex::new(Vec::new()));
        let kills = Arc::new(Mutex::new(Vec::new()));
        let serial_opens = Arc::new(Mutex::new(Vec::new()));
        let serial_controls = Arc::new(Mutex::new(Vec::new()));
        let serial_written = Arc::new(Mutex::new(HashMap::new()));
        let serial_drains = Arc::new(Mutex::new(Vec::new()));
        let minted = Arc::new(Mutex::new(Vec::new()));

        let io = MockIo {
            output: output.clone(),
            errors: errors.clone(),
            files: files.clone(),
            captures: captures.clone(),
            socket_events: socket_events.clone(),
            raw_modes: raw_modes.clone(),
            releases_pending: releases_pending.clone(),
            kills: kills.clone(),
            serial_opens: serial_opens.clone(),
            serial_controls: serial_controls.clone(),
            serial_written: serial_written.clone(),
            serial_drains: serial_drains.clone(),
            minted: minted.clone(),
        };

        let host = MockHost {
            input_pauses: Mutex::new(Pauses {
                left: self
                    .input_pauses
                    .iter()
                    .map(|before| self.input_chunks.len() - before)
                    .collect(),
                met_at: None,
            }),
            input: Mutex::new(Chunked::new(stdin_script(self.input, self.input_chunks))),
            output,
            errors,
            output_is_a_file: self.output_is_a_file,
            files,
            minted,
            endpoints: self.endpoints,
            resolving: self.resolving,
            inbound: Mutex::new(self.inbound),
            connect_pending: self.connect_pending,
            connects: self.connects,
            pending_flushes: Mutex::new(self.pending_flushes),
            pending_finishes: Mutex::new(self.pending_finishes),
            asked: Mutex::new(self.asked),
            socket_events,
            captures,
            clock_wall_seq: Mutex::new(self.clock_wall_seq),
            clock_mono_seq: Mutex::new(self.clock_mono_seq),
            clock: Mutex::new(0),
            closed: Mutex::new([false; 3]),
            // A fixed non-zero xorshift64 seed: deterministic across runs.
            rng: Mutex::new(0x2545_F491_4F6C_DD1D),
            args: self.args.unwrap_or_else(|| vec![PROGRAM.to_vec()]),
            env: self.env,
            raw_modes,
            releases_pending,
            taken: Mutex::new(Vec::new()),
            tty_sizes: Mutex::new(self.tty_sizes),
            cwd: self.cwd.unwrap_or_else(|| b"/".to_vec()),
            children: self.children,
            kills,
            serial_devices: self.serial_devices,
            serial_opens,
            serial_controls,
            serial_written,
            serial_drains,
            wakes: Arc::new(Wakes::default()),
        };

        (host, io)
    }
}

/// The chunk script standard input serves: the newline-terminated lines first, as the single armed chunk they are, then each scripted chunk in its own right. An empty prefix contributes nothing, so a chunk script begins at its own first chunk.
fn stdin_script(lines: Vec<u8>, chunks: Vec<Vec<u8>>) -> Vec<Vec<u8>> {
    let mut script = Vec::with_capacity(chunks.len() + 1);

    if !lines.is_empty() {
        script.push(lines);
    }

    script.extend(chunks);

    script
}

/// The scripted peer that sends `chunks` and then ends as `ending` says.
fn script<C: AsRef<[u8]>>(chunks: Vec<C>, ending: Ending) -> Script {
    Script {
        chunks: chunk_list(chunks),
        ending,
        deaf: false,
    }
}

/// The owned chunk list a script's borrowed chunks become.
fn chunk_list<C: AsRef<[u8]>>(chunks: Vec<C>) -> Vec<Vec<u8>> {
    chunks
        .into_iter()
        .map(|chunk| chunk.as_ref().to_vec())
        .collect()
}

#[cfg(test)]
mod test_support;

#[cfg(test)]
mod device_tests;
#[cfg(test)]
mod stream_tests;
#[cfg(test)]
mod system_tests;
