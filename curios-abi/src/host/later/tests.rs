use {
    super::*,
    std::{
        future,
        sync::{
            Arc,
            atomic::{AtomicBool, Ordering},
        },
        task::Waker,
    },
};

/// A future that comes to `7` once `open` is set.
fn opened(open: &Arc<AtomicBool>) -> impl Future<Output = u64> + Send + 'static {
    let open = Arc::clone(open);

    future::poll_fn(move |_| match open.load(Ordering::Acquire) {
        true => Poll::Ready(7),
        false => Poll::Pending,
    })
}

/// `filed` asked again, as a call asks, `cut` where it is cut by it.
fn asked_again(filed: Awaited, cut: bool) -> Result<Ended, Awaited> {
    filed.ended(cut, &mut Context::from_waker(Waker::noop()))
}

#[test]
fn what_only_waits_is_over_as_it_is_cut() {
    let filed = Awaited::new(Later::new(future::pending::<u64>()).erased());

    let Err(filed) = asked_again(filed, false) else {
        panic!("it never comes");
    };
    assert!(matches!(asked_again(filed, true), Ok(Ended::Cut)));
}

#[test]
fn work_that_is_cut_is_over_once_it_has_ended_and_its_reply_is_nobody_s() {
    let open = Arc::new(AtomicBool::new(false));
    // Mapped, so a reply made of another is seen to be cut as that one is.
    let filed = Awaited::new(Later::worked(opened(&open)).map(|n| n + 1).erased());

    let Err(filed) = asked_again(filed, true) else {
        panic!("the work is still under way");
    };
    let Err(filed) = asked_again(filed, false) else {
        panic!("the work is still under way");
    };
    open.store(true, Ordering::Release);
    assert!(matches!(asked_again(filed, false), Ok(Ended::Cut)));
}

#[test]
fn a_reply_that_came_is_the_call_s_unless_it_is_cut_before_it_is_read() {
    let come = || {
        let mut filed = Awaited::new(Later::new(future::ready(7u64)).erased());
        assert!(!filed.has_come());
        assert!(filed.look(&mut Context::from_waker(Waker::noop())));
        assert!(filed.has_come());

        filed
    };

    let Ok(Ended::Settled(settled)) = asked_again(come(), false) else {
        panic!("the reply has come");
    };
    assert_eq!(*settled.downcast::<u64>().unwrap(), 7);
    assert!(matches!(asked_again(come(), true), Ok(Ended::Cut)));
}

#[test]
fn work_is_told_of_the_cut_and_may_stop_short_for_it() {
    let told = Told::default();
    let asked = told.clone();
    let filed = Awaited::new(
        Later::<u64>::told(
            told.clone(),
            future::poll_fn(move |_| match asked.cut() {
                true => Poll::Ready(None),
                false => Poll::Pending,
            }),
        )
        .erased(),
    );

    let Err(filed) = asked_again(filed, false) else {
        panic!("nothing told the work to stop");
    };
    assert!(!told.cut());
    assert!(matches!(asked_again(filed, true), Ok(Ended::Cut)));
}

/// What a reply made of another does as it is made happens once its call reads it, and never where the call is cut, however long the reply has been there.
#[test]
fn a_reply_that_came_and_is_not_read_is_never_made() {
    let come = |made: &Arc<AtomicBool>| {
        let made = Arc::clone(made);
        let mut filed = Awaited::new(
            Later::worked(future::ready(7u64))
                .map(move |n| {
                    made.store(true, Ordering::Release);

                    n
                })
                .erased(),
        );
        assert!(filed.look(&mut Context::from_waker(Waker::noop())));

        filed
    };

    let (read, cut) = (Arc::default(), Arc::default());
    assert!(matches!(
        asked_again(come(&read), false),
        Ok(Ended::Settled(_))
    ));
    assert!(matches!(asked_again(come(&cut), true), Ok(Ended::Cut)));
    assert!(read.load(Ordering::Acquire));
    assert!(!cut.load(Ordering::Acquire));
}
