//! A regular file or a directory, open: read, written and closed off the host's thread, since nothing says how long the disk, or whoever serves it, will take.
//!
//! **One operation at a time, in the order they are asked.** A file has one place its reads and its writes share, so each operation stands in a queue from where it is asked until its reply is its call's or its call is cut ([`Standing`]), and has the file while it stands first. What waits so holds no thread. A close stands last, its handle naming nothing from then on, and answers once the file is closed.
//!
//! **A write that has begun is written whole, unless a signal ends the process first.** A cut waits for it, and so does the end of a run that stopped with no cancel, as by a panic ([`LastWrites`]), since a process that ends stops its threads where they are.
//!
//! **A file is closed on a thread however it is let go of**: by its close, as its handle is collected, or at the end of a run nothing cancelled. A file system a program answers is asked at every close, so whoever lets go of a file last never closes it itself (`Drop` for [`DiskFile`]), and the end of a run waits for that as for a write.
//!
//! **A read asks memory first.** The bytes of a file are most often in memory already, and Linux answers those without waiting (`preadv2` with `RWF_NOWAIT`), on the thread that asks. A file system that cannot promise it refuses to, as tmpfs does, so only what needs the disk is handed to a thread. A write has no such door that opens: `pwritev2` with the same flag was refused at every write on btrfs and is not known to tmpfs, on Linux 7.3.

use {
    super::{Promised, failure_from_error, promised, read_outcome, worked, write_once},
    curios_abi::{Answered, Failure, Later, Told},
    std::{
        collections::VecDeque,
        future,
        io::{Read, Write},
        os::fd::{AsFd, BorrowedFd},
        sync::{Arc, Condvar, Mutex},
        task::{Context, Poll, Waker},
    },
};

/// What a read finds: at most as many bytes as it asked for, or none at the end of the file.
type Found = Option<Box<[u8]>>;

/// A file open, with the operations asked of it that are not over.
pub struct DiskFile {
    /// There until this is dropped, which has it closed.
    open: Option<Open>,
    /// The reply that comes once the file is closed, until its close takes it.
    closed: Mutex<Option<Later<std::io::Result<()>>>>,
    queue: Mutex<Queue>,
    writes: Arc<Writes>,
}

/// What a file is until it is closed: itself, and what closing it answers.
struct Open {
    file: std::fs::File,
    closing: Promised<()>,
}

/// Why a file is there wherever one is asked for.
const OPEN: &str = "a file is open until the last to hold it lets go";

/// How many writes and closes have begun and are not over, among the files of one host.
#[derive(Default)]
pub struct Writes {
    begun: Mutex<usize>,
    /// Signalled as the last of them ends.
    ended: Condvar,
}

/// Why the lock of a host's count of writes is never poisoned.
const WRITES: &str = "no thread panics while it counts a write";

/// A write or a close that has begun, over as this is dropped.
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
    /// One more write or close, which has begun.
    fn begin(self: Arc<Self>) -> Begun {
        *self.begun.lock().expect(WRITES) += 1;

        Begun(self)
    }

    /// Wait until every write and every close that has begun is over. None begins meanwhile but the close of a file whose open or read is under way, which has nothing left to write: a write begins where its call is looked at, and a close where a file is let go of, and the run that did either is over.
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
pub struct LastWrites(Arc<Writes>);

impl LastWrites {
    /// The count a file adds its writes to.
    pub(crate) fn counted(&self) -> Arc<Writes> {
        Arc::clone(&self.0)
    }
}

impl Drop for LastWrites {
    fn drop(&mut self) {
        self.0.ended();
    }
}

/// The operations of a file that are not over, the first of them having it.
#[derive(Default)]
struct Queue {
    /// How many have ever been asked, which numbers the next.
    asked: u64,
    /// Each by its number, with who to wake once it is first.
    standing: VecDeque<(u64, Option<Waker>)>,
}

/// Why the lock of a file's queue is never poisoned.
const QUEUE: &str = "no thread panics while it holds a file's queue";

impl AsFd for DiskFile {
    fn as_fd(&self) -> BorrowedFd<'_> {
        self.file().as_fd()
    }
}

/// Have the file closed on a thread, whoever lets go of it last and wherever. The disk may have writes to take back, and a file system a program answers is asked and waited for whether or not the file was written. A system that gives no thread for it has it closed as the work is dropped, on this one.
impl Drop for DiskFile {
    fn drop(&mut self) {
        let Open { file, closing } = self.open.take().expect(OPEN);
        let begun = Arc::clone(&self.writes).begin();

        closing.kept(move || {
            let _over_with_this = begun;

            drop(file);
        });
    }
}

/// An operation's place in its file's queue, left as this is dropped: the file is then the next one's, standing behind whatever this one read and nobody took.
struct Standing {
    file: Arc<DiskFile>,
    number: u64,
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

        let next = {
            let mut queue = self.file.queue.lock().expect(QUEUE);
            queue.standing.retain(|(number, _)| *number != self.number);

            queue
                .standing
                .front_mut()
                .and_then(|(_, waker)| waker.take())
        };
        if let Some(next) = next {
            next.wake();
        }
    }
}

impl Standing {
    /// Whether the file is this operation's.
    fn is_first(&self) -> bool {
        let queue = self.file.queue.lock().expect(QUEUE);

        matches!(queue.standing.front(), Some((number, _)) if *number == self.number)
    }

    /// Whether the file is this operation's, `context`'s waker woken once it may be where it is not.
    fn poll_first(&self, context: &Context<'_>) -> Poll<()> {
        let mut queue = self.file.queue.lock().expect(QUEUE);
        for (place, (number, waker)) in queue.standing.iter_mut().enumerate() {
            if *number == self.number && place > 0 {
                *waker = Some(context.waker().clone());

                return Poll::Pending;
            }
        }

        Poll::Ready(())
    }

    /// This operation once the file is its own, or nothing where `told` of a cut before then.
    async fn first_unless(self, told: Told) -> Option<Self> {
        let first = future::poll_fn(|context| match told.cut() {
            true => Poll::Ready(false),
            false => self.poll_first(context).map(|()| true),
        })
        .await;

        first.then_some(self)
    }

    /// This operation once the file is its own, which a cut waits for.
    async fn first(self) -> Option<Self> {
        future::poll_fn(|context| self.poll_first(context)).await;

        Some(self)
    }

    /// Up to `length` bytes from the file's place, or its end, where the system answers without waiting for the disk, and nothing where it does not.
    #[cfg(target_os = "linux")]
    fn read_in_memory(&self, length: usize) -> Option<Option<Box<[u8]>>> {
        /// The offset that asks for the file's own place, as a read asks for it.
        const ITS_PLACE: u64 = u64::MAX;

        let file = self.file.file();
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
    fn read_in_memory(&self, _length: usize) -> Option<Option<Box<[u8]>>> {
        None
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

impl DiskFile {
    /// `file`, of which nothing has been asked, its writes and its close counted among `writes`.
    pub fn new(file: std::fs::File, writes: Arc<Writes>) -> Self {
        let (closing, closed) = promised();

        Self {
            open: Some(Open { file, closing }),
            closed: Mutex::new(Some(closed)),
            queue: Mutex::default(),
            writes,
        }
    }

    /// The file itself.
    fn file(&self) -> &std::fs::File {
        &self.open.as_ref().expect(OPEN).file
    }

    /// The last place in the queue.
    fn stand(self: Arc<Self>) -> Standing {
        let number = {
            let mut queue = self.queue.lock().expect(QUEUE);
            let number = queue.asked;
            queue.asked += 1;
            queue.standing.push_back((number, None));

            number
        };

        Standing {
            file: self,
            number,
            untaken: 0,
        }
    }

    /// Read up to `length` bytes, at once where they are in memory. A read that is cut has taken nothing, whether it waited for the file, was read, or had come: the next reads what it would have.
    pub fn read(self: Arc<Self>, length: usize) -> Answered<Result<Found, Failure>> {
        let standing = self.stand();
        if standing.is_first()
            && let Some(read) = standing.read_in_memory(length)
        {
            return Answered::Now(Ok(read));
        }

        let told = Told::default();
        let first = standing.first_unless(told.clone());

        Answered::Later(Later::after(told, first, move |standing| {
            worked(move || standing.read(length)).map(|read| {
                let (mut standing, found) = read.map_err(failure_from_error)?;
                standing.untaken = 0;

                found.map_err(failure_from_error)
            })
        }))
    }

    /// Write the whole of `bytes`, which a cut waits for, since a write that is cut has given the file all of them.
    pub fn write(self: Arc<Self>, bytes: Box<[u8]>) -> Later<Result<(), Failure>> {
        Later::after(Told::default(), self.stand().first(), move |standing| {
            let begun = Arc::clone(&standing.file.writes).begin();

            worked(move || {
                let _over_with_this = begun;

                standing.write(&bytes)
            })
            .map(|wrote| wrote.flatten().map_err(failure_from_error))
        })
    }

    /// Let go of this file once what was asked of it is over, and answer once it is closed, whoever held it last.
    pub fn close(self: Arc<Self>) -> Later<()> {
        let closed = self
            .closed
            .lock()
            .expect("no thread panics while it holds a file's last reply")
            .take()
            .expect("a file is closed once, by what takes it from its handle");

        Later::after(Told::default(), self.stand().first(), move |standing| {
            drop(standing);

            closed.map(drop)
        })
    }
}

#[cfg(test)]
mod tests;
