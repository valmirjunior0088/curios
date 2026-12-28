//! How many threads the pool is made of where the system starts them all, some or none, and that it works on those.

use {super::*, rayon::prelude::*};

/// How many are kept of `asked`, where `room` are started and the next is refused.
fn kept(asked: usize, room: usize) -> io::Result<usize> {
    let mut started = 0..room;
    let asked = NonZero::new(asked).expect("a test asks for some");

    as_many(asked, || {
        started
            .next()
            .ok_or(io::Error::from(io::ErrorKind::WouldBlock))
    })
    .map(|threads| threads.len())
}

#[test]
fn half_of_what_was_started_is_kept_where_one_is_refused() {
    for (asked, room, expected) in [(1, 1, 1), (8, 8, 8), (8, 7, 4), (8, 2, 1), (8, 1, 1)] {
        assert_eq!(
            kept(asked, room).expect("some are started"),
            expected,
            "{asked} asked for, {room} started"
        );
    }
}

#[test]
fn none_started_is_the_refusal() {
    assert_eq!(
        kept(8, 0).expect_err("none is started").kind(),
        io::ErrorKind::WouldBlock
    );
}

/// What calls for threads inside the pool is given the pool's, as Wasmtime is.
#[test]
fn work_is_spread_over_the_threads_the_pool_was_made_of() {
    let threads = (0..3)
        .map(|_| idle_thread())
        .collect::<io::Result<Vec<_>>>()
        .expect("the system starts three threads");
    let pool = pool_of(threads);

    let (across, sum) = pool.install(|| {
        (
            rayon::current_num_threads(),
            (0..1000_u64).into_par_iter().sum::<u64>(),
        )
    });

    assert_eq!((across, sum), (3, 499_500));
}
