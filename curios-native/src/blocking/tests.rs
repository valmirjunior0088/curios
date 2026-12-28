use super::*;

/// Poll `answer` once, with a waker that wakes nothing.
fn polled(answer: &mut Blocking<u64>) -> Poll<Result<u64, Failure>> {
    Pin::new(answer).poll(&mut Context::from_waker(Waker::noop()))
}

// While another thread of the pool stands, a refused one leaves the work queued for it; once none does, each piece of work is refused for what refused the thread, and none runs on the thread that asked.
#[test]
fn work_is_refused_as_its_thread_was_once_none_is_left_to_take_it() {
    let pool = Pool::new(None);
    let (first, mut first_answer) = handed(|| 1);
    let (second, mut second_answer) = handed(|| 2);
    assert!(pool.queued(first));
    assert!(pool.queued(second));

    pool.refused(Failure::NoMoreProcesses);
    assert!(polled(&mut first_answer).is_pending());
    assert!(polled(&mut second_answer).is_pending());

    pool.refused(Failure::NoMoreProcesses);
    for answer in [&mut first_answer, &mut second_answer] {
        assert_eq!(polled(answer), Poll::Ready(Err(Failure::NoMoreProcesses)));
    }
}

// Work past a pool's bound waits for a thread to come free, and a pool with none starts a thread for each piece no idle one takes.
#[test]
fn a_bound_is_a_pool_s_own() {
    let queued = |pool: &Pool| pool.queued(handed(|| 0u64).0);

    let bounded = Pool::new(Some(2));
    assert_eq!([(); 3].map(|()| queued(&bounded)), [true, true, false]);

    let unbounded = Pool::new(None);
    assert!((0..=LEFT_THREADS).all(|_| queued(&unbounded)));
}
