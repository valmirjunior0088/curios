use {
    super::*,
    curios_abi::{Awaited, Ended, Settled},
    curios_common::test_support::*,
    rustix::process::{Resource, Rlimit, getrlimit, setrlimit},
    std::{
        fs::OpenOptions,
        future,
        sync::mpsc,
        task::{Context, Wake, Waker},
        time::Duration,
    },
};

/// A file of its own holding `text`, open to read and to write.
fn holding(name: &str, text: &[u8]) -> (Temporary, Arc<DiskFile>) {
    let dir = Temporary::new("os-file", name);
    std::fs::create_dir_all(&dir).expect("a directory of its own");
    std::fs::write(dir.join("f"), text).expect("a file to open");
    let file = OpenOptions::new()
        .read(true)
        .write(true)
        .open(dir.join("f"))
        .expect("the file opens");

    (dir, Arc::new(DiskFile::new(file, Arc::default())))
}

/// What says that a reply can be looked at again.
struct Bell(mpsc::Sender<()>);

impl Wake for Bell {
    fn wake(self: Arc<Self>) {
        // A bell nobody waits for any more rings for nobody.
        let _ = self.0.send(());
    }
}

/// `reply` looked at until its call is over, `cut` where it is cut from the first look.
fn over<R: Send + 'static>(reply: Later<R>, cut: bool) -> Option<R> {
    let (ring, rung) = mpsc::channel();
    let waker = Waker::from(Arc::new(Bell(ring)));
    let mut filed = Awaited::new(reply.erased());

    loop {
        match filed.ended(cut, &mut Context::from_waker(&waker)) {
            Ok(Ended::Settled(settled)) => {
                let settled: Settled = settled;

                return Some(*settled.downcast::<R>().expect("a reply settles as itself"));
            }
            Ok(Ended::Cut) => return None,
            Err(reply) => filed = reply,
        }
        rung.recv_timeout(Duration::from_secs(10))
            .expect("the reply wakes whoever waits for it");
    }
}

/// What `reply` comes to, now or later.
fn come<R: Send + 'static>(reply: Answered<R>) -> R {
    match reply {
        Answered::Now(reply) => reply,
        Answered::Later(reply) => over(reply, false).expect("nobody cut it"),
    }
}

/// The next `length` bytes of `file` as text, read by a thread as a read of what is not in memory is.
fn off_thread(file: &Arc<DiskFile>, length: usize) -> Later<Result<Found, Failure>> {
    let (standing, outcome) = Arc::clone(file).stand().read(length);

    Later::worked(future::ready((standing, outcome))).map(|(mut standing, outcome)| {
        standing.untaken = 0;

        outcome.map_err(failure_from_error)
    })
}

/// A read is answered where it is asked wherever the system itself answers from memory alone, which some file systems never do, as tmpfs.
#[test]
fn a_read_of_what_is_in_memory_is_answered_where_it_is_asked() {
    let (_asked, asked) = holding("in-memory-asked", b"some text");
    let promised = read_in_memory(asked.file(), 4).is_some();
    let (_dir, file) = holding("in-memory", b"some text");
    let reply = Arc::clone(&file).read(4);

    assert_eq!(matches!(reply, Answered::Now(_)), promised);
    assert_eq!(come(reply), Ok(Some(Box::from(*b"some"))));
    assert_eq!(
        come(Arc::clone(&file).read(64)),
        Ok(Some(Box::from(*b" text")))
    );
    assert_eq!(come(Arc::clone(&file).read(64)), Ok(None));
}

/// A read whose bytes had come, and whose call was cut before it read them, took nothing: the next reads the same.
#[test]
fn a_read_that_is_cut_has_taken_nothing() {
    let (_dir, file) = holding("cut-read", b"some text");

    assert!(over(off_thread(&file, 4), true).is_none());
    assert_eq!(
        come(Arc::clone(&file).read(4)),
        Ok(Some(Box::from(*b"some")))
    );
    assert_eq!(
        over(off_thread(&file, 5), false),
        Some(Ok(Some(Box::from(*b" text"))))
    );
    assert_eq!(come(Arc::clone(&file).read(4)), Ok(None));
}

/// While one operation has the file the next waits, holding no thread, and has it once the first is over: a read that waits so and is cut is over at once, and a write is not, since a write that is cut has given the file its bytes.
#[test]
fn an_operation_waits_for_the_one_before_it() {
    let (dir, file) = holding("turn", b"some text");
    let first = Arc::clone(&file).stand();

    let Answered::Later(read) = Arc::clone(&file).read(4) else {
        panic!("the file is another's");
    };
    assert!(over(read, true).is_none());

    let mut write = Awaited::new(Arc::clone(&file).write(Box::from(*b"SOME")).erased());
    let mut context = Context::from_waker(Waker::noop());
    assert!(!write.look(&mut context));
    let Err(write) = write.ended(true, &mut context) else {
        panic!("the write has not begun");
    };
    assert_eq!(std::fs::read(dir.join("f")).unwrap(), b"some text");

    drop(first);
    let (ring, rung) = mpsc::channel();
    let waker = Waker::from(Arc::new(Bell(ring)));
    let mut filed = write;
    while let Err(reply) = filed.ended(false, &mut Context::from_waker(&waker)) {
        filed = reply;
        rung.recv_timeout(Duration::from_secs(10))
            .expect("the write ends once it has the file");
    }
    assert_eq!(std::fs::read(dir.join("f")).unwrap(), b"SOME text");
}

/// Two writes at once are each whole in the file, one behind the other, in the order they were asked.
#[test]
fn two_writes_of_one_file_are_each_whole() {
    let (dir, file) = holding("two-writes", b"");
    let long = 3 << 20;
    let write = |byte: u8| Arc::clone(&file).write(vec![byte; long].into());
    let (a, b) = (write(b'a'), write(b'b'));
    // Asked for second and waited for first: the order is the one they were asked in.

    let other = std::thread::spawn(move || over(b, false));
    std::thread::sleep(Duration::from_millis(20));
    assert_eq!(over(a, false), Some(Ok(())));
    assert_eq!(other.join().expect("the other write ends"), Some(Ok(())));

    let text = std::fs::read(dir.join("f")).unwrap();
    assert_eq!(text.len(), 2 * long);
    let (first, second) = text.split_at(long);
    assert!(first.iter().all(|byte| *byte == b'a'));
    assert!(second.iter().all(|byte| *byte == b'b'));
}

/// A close whose reply nobody has looked at holds up nothing behind it, as a print on standard error does behind the finish of a standard output that is the same file: the end of a run waits for the print, on the one thread that would look.
#[test]
fn a_close_nobody_looks_at_holds_up_no_write_behind_it() {
    let (dir, file) = holding("close-unlooked", b"");
    let own = file
        .as_fd()
        .try_clone_to_owned()
        .expect("a descriptor of it");
    let other = DiskFile::new(own.into(), Arc::clone(&file.writes)).in_turn_with(&file);
    let writes = Arc::clone(&file.writes);

    let closed = file.close();
    let wrote = Arc::new(other).write(Box::from(*b"behind"));
    let (tell, told) = mpsc::channel();
    std::thread::spawn(move || {
        writes.ended();
        tell.send(())
    });
    told.recv_timeout(Duration::from_secs(10))
        .expect("the writes end");

    assert_eq!(std::fs::read(dir.join("f")).unwrap(), b"behind");
    drop((closed, wrote));
}

/// A write is written though its reply is let go of before its turn comes, each in the order it was asked, and the end of a run waits for them all: a program that stops with two prints under way has printed both.
#[test]
fn a_write_nobody_waits_for_is_written_in_its_turn() {
    let (dir, file) = holding("left-behind", b"");
    let first = Arc::clone(&file).stand();
    let writes = Arc::clone(&file.writes);

    drop(Arc::clone(&file).write(Box::from(*b"one ")));
    drop(Arc::clone(&file).write(Box::from(*b"two")));
    drop(file);
    assert_eq!(std::fs::read(dir.join("f")).unwrap(), b"");

    drop(first);
    writes.ended();
    assert_eq!(std::fs::read(dir.join("f")).unwrap(), b"one two");
}

/// A close waits for what was asked of the file before it, and closes it itself: nothing that had it lets go of it later.
#[test]
fn a_file_is_closed_once_what_was_asked_of_it_is_over() {
    let (_dir, file) = holding("closed", b"some text");
    let open = Arc::downgrade(&file);
    let read = off_thread(&file, 4);

    let mut closing = Awaited::new(file.close().erased());
    let mut context = Context::from_waker(Waker::noop());
    assert!(!closing.look(&mut context));
    assert!(open.upgrade().is_some());
    assert_eq!(over(read, false), Some(Ok(Some(Box::from(*b"some")))));

    let (ring, rung) = mpsc::channel();
    let waker = Waker::from(Arc::new(Bell(ring)));
    while let Err(reply) = closing.ended(false, &mut Context::from_waker(&waker)) {
        closing = reply;
        rung.recv_timeout(Duration::from_secs(10))
            .expect("the close ends once it has the file");
    }
    assert!(open.upgrade().is_none());
}

/// A write the system gives no thread for was not made, and is told so: told as a wait, the program would take its bytes as held and never send them again. A read refused so is told too, and not asked again.
#[test]
fn an_operation_given_no_thread_is_refused_and_never_told_as_held() {
    // Linux alone counts a thread against the limit, and root is held to none.
    if !cfg!(target_os = "linux") || rustix::process::geteuid().is_root() {
        return;
    }
    let (dir, file) = holding("no-thread", b"some text");
    let refused = Failure::Other(rustix::io::Errno::AGAIN.raw_os_error() as u32);
    let whole = getrlimit(Resource::Nproc);
    let none = Rlimit {
        current: Some(0),
        maximum: whole.maximum,
    };

    setrlimit(Resource::Nproc, none).expect("the limit is lowered");
    let wrote = come(Answered::Later(
        Arc::clone(&file).write(Box::from(*b"SOME")),
    ));
    let promised = read_in_memory(file.file(), 4).is_some();
    let read = come(Arc::clone(&file).read(4));
    setrlimit(Resource::Nproc, whole).expect("the limit is raised again");

    assert_eq!(wrote, Err(refused));
    assert_eq!(read.is_err_and(|failure| failure == refused), !promised);
    assert_eq!(std::fs::read(dir.join("f")).unwrap(), b"some text");
}
