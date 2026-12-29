//! A regular file or a directory, open: read, written and closed off the host's thread, since nothing says how long the disk, or whoever serves it, will take.
//!
//! **One operation at a time, in the order they are asked.** A file has one place its reads and its writes share, so each operation stands in a queue from where it is asked until its reply is its call's or its call is cut ([`Standing`]), and has the file while it stands first. What waits so holds no thread. A close stands last, its handle naming nothing from then on, and answers once the file is closed.
//!
//! **A write that was asked is written whole, unless a signal ends the process first.** It is handed to its thread as its turn comes, whether or not anybody looks at its reply ([`Turns::once_first`]). A cut waits for it, and so does the end of a run that stopped with no cancel, as by a panic ([`LastWrites`]), since a process that ends stops its threads where they are.
//!
//! **A file is closed on a thread however it is let go of**: by its close, as its handle is collected, or at the end of a run nothing cancelled. A file system a program answers is asked at every close, so whoever lets go of a file last never closes it itself (`Drop` for [`DiskFile`]), and the end of a run waits for that as for a write.
//!
//! **A read asks memory first.** The bytes of a file are most often in memory already, and Linux answers those without waiting (`preadv2` with `RWF_NOWAIT`), on the thread that asks. A file system that cannot promise it refuses to, as tmpfs does, so only what needs the disk is handed to a thread. A write has no such door that opens: `pwritev2` with the same flag was refused at every write on btrfs and is not known to tmpfs, on Linux 7.3.

use {
    super::{
        Promised, Turn, Turns, failure_from_error, promised, read_outcome, worked, write_once,
    },
    curios_abi::{Answered, Failure, Later, Told},
    rustix::io::Errno,
    std::{
        convert::Infallible,
        io::{Read, Write},
        os::fd::{AsFd, BorrowedFd},
        sync::{Arc, Condvar, Mutex, OnceLock, mpsc},
    },
};

/// What a read finds: at most as many bytes as it asked for, or none at the end of the file.
type Found = Option<Box<[u8]>>;

/// Ask the disk for `file`, all that was written to it, and answer what it could not keep, which `File` drops where it is told at the close. A file system that refuses at the close alone is not heard.
///
/// Asked by `fsync(2)`, on a Mac as anywhere else. `File::sync_all` asks a Mac by `F_FULLFSYNC`, which some shares refuse of a file they have kept.
///
/// **A file system that cannot be asked refuses nothing.** Linux answers `EINVAL` for a file whose file system has no such operation, and others `ENOTSUP`, whatever became of the bytes. Taken for a refusal, no command could write there; taken for none, a write is as it is anywhere the disk is not asked.
pub fn flush_to_disk(file: &std::fs::File) -> std::io::Result<()> {
    match rustix::io::retry_on_intr(|| rustix::fs::fsync(file)) {
        Ok(()) | Err(Errno::INVAL | Errno::NOTSUP) => Ok(()),
        Err(error) => Err(error.into()),
    }
}

/// A file open, with the operations asked of it that are not over.
pub struct DiskFile {
    /// There until this is dropped, which has it closed.
    open: Option<Open>,
    /// The reply that comes once the file is closed, until its close takes it.
    closed: Mutex<Option<Later<Result<(), Failure>>>>,
    /// What is let go of with the file, ahead of it.
    beside: Mutex<Option<Box<dyn Send>>>,
    turns: Arc<Turns>,
    writes: Arc<Writes>,
}

/// What a file is until it is closed: itself, and what closing it answers.
struct Open {
    file: std::fs::File,
    closing: Promised<()>,
}

/// Why a file is there wherever one is asked for.
const OPEN: &str = "a file is open until the last to hold it lets go";

/// Why the lock of what is let go of with a file is never poisoned.
const BESIDE: &str = "no thread panics while it holds what goes with a file";

/// How many writes were asked and closes have begun that are not over, among the files of one host.
#[derive(Default)]
pub struct Writes {
    begun: Mutex<usize>,
    /// Signalled as the last of them ends.
    ended: Condvar,
}

/// Why the lock of a host's count of writes is never poisoned.
const WRITES: &str = "no thread panics while it counts a write";

/// A write that was asked or a close that has begun, over as this is dropped.
struct Begun(Arc<Writes>);

impl Drop for Begun {
    fn drop(&mut self) {
        let mut begun = self.0.begun.lock().expect(WRITES);
        *begun -= 1;
        if *begun == 0 {
            self.0.ended.notify_all();
        }
    }
}

impl Writes {
    /// One more write, which was asked, or close, which has begun.
    fn begin(self: Arc<Self>) -> Begun {
        *self.begun.lock().expect(WRITES) += 1;

        Begun(self)
    }

    /// Wait until every write that was asked and every close that has begun is over. None comes meanwhile but the close of a file whose open or read is under way, which has nothing left to write: a write is counted where it is asked, and a close where a file is let go of, and the run that did either is over or waits here.
    fn ended(&self) {
        let begun = self.begun.lock().expect(WRITES);

        drop(
            self.ended
                .wait_while(begun, |begun| *begun > 0)
                .expect(WRITES),
        );
    }
}

/// The wait for the writes and the closes a host's files have begun, made as the last to hold this lets go of it: the host, or whoever ran it and asked for this first ([`OsHost::last_writes`](crate::OsHost::last_writes)). So nobody has to remember to wait.
#[derive(Default)]
pub struct LastWrites {
    writes: Arc<Writes>,
    /// The queue of standard error's file, where it is one.
    errors: OnceLock<Arc<Turns>>,
}

impl LastWrites {
    /// The count a file adds its writes to.
    pub(crate) fn counted(&self) -> Arc<Writes> {
        Arc::clone(&self.writes)
    }

    /// Wait for them now.
    pub(crate) fn ended(&self) {
        self.writes.ended();
    }

    /// Have `errors` be the file standard error is, which [`LastWrites::errors_written`] waits for.
    pub(crate) fn errors_are(&self, errors: &DiskFile) {
        let _ = self.errors.set(Arc::clone(&errors.turns));
    }

    /// Wait for what the run printed on standard error where that is a file, and for what it printed on standard output where that is the same one: what whoever ran it has to say of it there then stands behind that. No other file is waited for, so a disk that holds one up holds up nothing said of the run. Asked once the run is over.
    pub fn errors_written(&self) {
        let Some(errors) = self.errors.get() else {
            return;
        };
        let (tell, told) = mpsc::channel::<Infallible>();
        errors.once_first(move |turn| drop((turn, tell)));

        // Nothing is ever sent: the wait ends as the turn comes, and is let go of.
        let _ = told.recv();
    }
}

impl Drop for LastWrites {
    fn drop(&mut self) {
        self.ended();
    }
}

impl AsFd for DiskFile {
    fn as_fd(&self) -> BorrowedFd<'_> {
        self.file().as_fd()
    }
}

/// Have the file closed on a thread, whoever lets go of it last and wherever. The disk may have writes to take back, and a file system a program answers is asked and waited for whether or not the file was written. A system that gives no thread for it has it closed as the work is dropped, on this one.
impl Drop for DiskFile {
    fn drop(&mut self) {
        let Open { file, closing } = self.open.take().expect(OPEN);
        let beside = self.beside.get_mut().expect(BESIDE).take();
        let begun = Arc::clone(&self.writes).begin();

        closing.kept(move || {
            let _over_with_this = begun;

            drop(beside);
            drop(file);
        });
    }
}

/// An operation's place in its file's queue, left as this is dropped: the file is then the next one's, standing behind whatever this one read and nobody took.
struct Standing {
    /// Ahead of the file, so that the next has its turn before this one lets go of it.
    turn: Turn,
    file: Arc<DiskFile>,
    /// How many of the bytes behind the file's place this operation read, and are nobody's yet.
    untaken: i64,
}

impl Drop for Standing {
    fn drop(&mut self) {
        if self.untaken > 0 {
            // What has no place to go back to, as the kernel's log, hands its bytes over once, to whoever asked.
            let _ = rustix::fs::seek(
                self.file.file(),
                rustix::fs::SeekFrom::Current(-self.untaken),
            );
        }
    }
}

impl Standing {
    /// This operation once the file is its own, or nothing where `told` of a cut before then.
    async fn first_unless(self, told: Told) -> Option<Self> {
        self.turn.comes_unless(&told).await.then_some(self)
    }

    /// Up to `length` bytes from the file's place, waiting for the disk, beside this operation: what it read is nobody's until its call takes it.
    fn read(mut self, length: usize) -> (Self, std::io::Result<Found>) {
        let mut buffer = vec![0; length];
        let read = self.file.file().read(&mut buffer);
        if let Ok(read) = read {
            self.untaken =
                i64::try_from(read).expect("a buffer in memory has a length the system counts");
        }

        (self, read_outcome(read, buffer))
    }

    /// Write the whole of `bytes` at the file's place, or at its end where it was opened to append, waiting for the disk.
    fn write(self, bytes: &[u8]) -> std::io::Result<()> {
        let mut left = bytes;
        while !left.is_empty() {
            let wrote = write_once(|| self.file.file().write(left))?;
            left = &left[wrote..];
        }

        Ok(())
    }
}

/// Up to `length` bytes from the place of `file`, or its end, where the system answers without waiting for the disk, and nothing where it does not.
#[cfg(target_os = "linux")]
fn read_in_memory(file: &std::fs::File, length: usize) -> Option<Option<Box<[u8]>>> {
    /// The offset that asks for the file's own place, as a read asks for it.
    const ITS_PLACE: u64 = u64::MAX;

    let mut buffer = vec![0; length];
    let read = rustix::io::preadv2(
        file,
        &mut [std::io::IoSliceMut::new(&mut buffer)],
        ITS_PLACE,
        rustix::io::ReadWriteFlags::NOWAIT,
    )
    .ok()?;
    if read == 0 {
        // Linux 5.9 and 5.10 answer an end where the bytes are only not in memory, so it is held to the size the system knows, which is asked of nobody else.
        let place = rustix::fs::seek(file, rustix::fs::SeekFrom::Current(0)).ok()?;
        let known = rustix::fs::AtFlags::EMPTY_PATH | rustix::fs::AtFlags::STATX_DONT_SYNC;
        let size = rustix::fs::statx(file, c"", known, rustix::fs::StatxFlags::SIZE).ok()?;

        return (place >= size.stx_size).then_some(None);
    }
    buffer.truncate(read);

    Some(Some(buffer.into_boxed_slice()))
}

/// No system but Linux is known to answer a read from memory alone.
#[cfg(not(target_os = "linux"))]
fn read_in_memory(_file: &std::fs::File, _length: usize) -> Option<Option<Box<[u8]>>> {
    None
}

impl DiskFile {
    /// `file`, of which nothing has been asked, its writes and its close counted among `writes`.
    pub fn new(file: std::fs::File, writes: Arc<Writes>) -> Self {
        let (closing, closed) = promised();

        Self {
            open: Some(Open { file, closing }),
            closed: Mutex::new(Some(closed)),
            beside: Mutex::default(),
            turns: Arc::default(),
            writes,
        }
    }

    /// This file, what is asked of it standing in one queue with what is asked of `other`: two descriptors of one file are written in the order the program asked.
    pub fn in_turn_with(mut self, other: &Self) -> Self {
        self.turns = Arc::clone(&other.turns);

        self
    }

    /// Have `beside` let go of with this file, ahead of it and on the thread that closes it.
    pub fn closing_with(&self, beside: Box<dyn Send>) {
        *self.beside.lock().expect(BESIDE) = Some(beside);
    }

    /// The file itself.
    fn file(&self) -> &std::fs::File {
        &self.open.as_ref().expect(OPEN).file
    }

    /// The last place in the queue.
    fn stand(self: Arc<Self>) -> Standing {
        Standing {
            turn: self.turns.stand(),
            file: self,
            untaken: 0,
        }
    }

    /// Read up to `length` bytes, at once where they are in memory. A read that is cut has taken nothing, whether it waited for the file, was read, or had come: the next reads what it would have.
    pub fn read(self: Arc<Self>, length: usize) -> Answered<Result<Found, Failure>> {
        let standing = self.stand();
        if standing.turn.is_first()
            && let Some(read) = read_in_memory(standing.file.file(), length)
        {
            return Answered::Now(Ok(read));
        }

        let told = Told::default();
        let first = standing.first_unless(told.clone());

        Answered::Later(Later::after(told, first, move |standing| {
            worked(move || standing.read(length)).map(|read| {
                let (mut standing, found) = read?;
                standing.untaken = 0;

                found.map_err(failure_from_error)
            })
        }))
    }

    /// Write the whole of `bytes`, which a cut waits for, since a write that is cut has given the file all of them. They are written though the reply is let go of unread.
    pub fn write(self: Arc<Self>, bytes: Box<[u8]>) -> Later<Result<(), Failure>> {
        let (writing, written) = promised();
        let begun = Arc::clone(&self.writes).begin();
        let turns = Arc::clone(&self.turns);

        turns.once_first(move |turn| {
            let standing = Standing {
                turn,
                file: self,
                untaken: 0,
            };

            writing.kept(move || {
                let _over_with_this = begun;

                standing.write(&bytes)
            });
        });

        written.map(|wrote| wrote?.map_err(failure_from_error))
    }

    /// Let go of this file once what was asked of it is over, whether or not anybody looks, and answer once it is closed, whoever held it last. What stands behind it, as a print on the other of two streams that are one file, waits for nobody to look either.
    pub fn close(self: Arc<Self>) -> Later<()> {
        let closed = self
            .closed
            .lock()
            .expect("no thread panics while it holds a file's last reply")
            .take()
            .expect("a file is closed once, by what takes it from its handle");

        let turns = Arc::clone(&self.turns);

        turns.once_first(move |turn| {
            drop(Standing {
                turn,
                file: self,
                untaken: 0,
            });
        });

        closed.map(drop)
    }
}

#[cfg(test)]
mod tests;
