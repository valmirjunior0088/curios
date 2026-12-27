use super::*;

/// Poll `answer` once, with a waker that wakes nothing.
fn polled(answer: &mut Blocking<u64>) -> Poll<std::io::Result<u64>> {
    Pin::new(answer).poll(&mut Context::from_waker(Waker::noop()))
}

// While another thread of the pool stands, a refused one leaves the work queued for it; once none does, each piece of work is refused with the system's error, and none runs on the thread that asked.
#[test]
fn work_is_refused_with_the_system_s_error_once_no_thread_is_left_to_take_it() {
    let pool = Pool::new(None);
    let (first, mut first_answer) = handed(|| 1);
    let (second, mut second_answer) = handed(|| 2);
    assert!(pool.queued(first));
    assert!(pool.queued(second));
    let refusal = std::io::Error::from_raw_os_error(rustix::io::Errno::AGAIN.raw_os_error());

    pool.refused(&refusal);
    assert!(polled(&mut first_answer).is_pending());
    assert!(polled(&mut second_answer).is_pending());

    pool.refused(&refusal);
    for answer in [&mut first_answer, &mut second_answer] {
        let Poll::Ready(Err(error)) = polled(answer) else {
            panic!("the work is refused");
        };
        assert_eq!(error.raw_os_error(), refusal.raw_os_error());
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
