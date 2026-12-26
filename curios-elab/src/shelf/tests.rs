use {
    super::*,
    std::{
        panic::{AssertUnwindSafe, catch_unwind},
        thread,
    },
};

/// A shelf whose task `n` needs what `needs[n]` lists.
fn shelf(needs: &[&[usize]]) -> Shelf<usize> {
    Shelf::new(needs.iter().map(|needs| needs.iter().copied().collect()))
}

/// The walk's claim on a task that is its own to make.
fn yours<T>(claim: Claim<'_, T>) -> Claimed<'_, T> {
    match claim {
        Claim::Yours(claimed) => claimed,
        Claim::Finished(_) => panic!("no helper finished the task"),
    }
}

/// What a helper is handed, where something is ready: a helper that found nothing would wait.
fn ready<T>(shelf: &Shelf<T>) -> Option<Claimed<'_, T>> {
    let any = !shelf.lock().ready.is_empty();

    any.then(|| shelf.next()).flatten()
}

#[test]
fn a_helper_is_handed_a_task_after_everything_it_needs() {
    let shelf = shelf(&[&[1], &[2], &[]]);
    shelf.ask([0, 1, 2]);

    for expected in [2, 1, 0] {
        let claimed = ready(&shelf).expect("one task is ready at a time");
        assert_eq!(claimed.task(), expected);
        assert!(ready(&shelf).is_none(), "nothing else is ready meanwhile");
        claimed.finish(expected);
    }
    assert!(ready(&shelf).is_none());
}

#[test]
fn a_task_nobody_asked_for_is_handed_to_no_helper() {
    let shelf = shelf(&[&[], &[], &[0]]);
    shelf.ask([1, 2]);

    ready(&shelf).expect("the task asked for").finish(1);
    assert!(ready(&shelf).is_none(), "nor for another that needs it");
    yours(shelf.claim(0)).finish(0);
    assert_eq!(ready(&shelf).expect("what needed it").task(), 2);
}

#[test]
fn a_task_that_shows_another_need_waits_behind_it() {
    let shelf = shelf(&[&[], &[]]);
    shelf.ask([0]);

    ready(&shelf).expect("the task asked for").needs([1]);
    assert!(ready(&shelf).is_none(), "the need is not asked for with it");
    shelf.ask([1]);
    let needed = ready(&shelf).expect("the need");
    assert_eq!(needed.task(), 1);
    needed.finish(1);
    let again = ready(&shelf).expect("the task again");
    assert_eq!((again.task(), again.needed()), (0, BTreeSet::from([1])));
}

/// The walk took the task while it waited, and it is asked for again behind the same need: that need finishing releases it once.
#[test]
fn a_task_asked_for_again_waits_for_each_need_once() {
    let shelf = shelf(&[&[1, 2], &[], &[]]);
    shelf.ask([0, 1, 2]);

    yours(shelf.claim(0)).needs([]);
    ready(&shelf).expect("the first need").finish(1);
    let second = ready(&shelf).expect("the second need");
    assert_eq!(second.task(), 2, "the task still waits for it");
    second.finish(2);
    assert_eq!(ready(&shelf).expect("the task").task(), 0);
}

#[test]
fn a_task_left_is_the_walks_and_what_needs_it_waits_for_the_walk() {
    let shelf = shelf(&[&[1], &[]]);
    shelf.ask([0, 1]);

    drop(ready(&shelf).expect("the need"));
    assert!(ready(&shelf).is_none(), "no helper is handed it again");
    yours(shelf.claim(1)).finish(1);
    assert_eq!(ready(&shelf).expect("what needed it").task(), 0);
}

#[test]
fn a_helper_that_panics_leaves_its_task() {
    let shelf = shelf(&[&[]]);
    shelf.ask([0]);

    let panicked = catch_unwind(AssertUnwindSafe(|| {
        let _claimed = ready(&shelf).expect("the task asked for");
        panic!("a helper's own defect");
    }));
    assert!(panicked.is_err());
    assert!(matches!(shelf.claim(0), Claim::Yours(_)));
}

#[test]
fn tasks_that_need_each_other_are_the_walks() {
    let shelf = shelf(&[&[1], &[0]]);
    shelf.ask([0, 1]);

    assert!(ready(&shelf).is_none());
    assert!(matches!(shelf.claim(0), Claim::Yours(_)));
}

/// The walk waits for no helper: it makes the task too, and the one who finishes it second is told and changes nothing, whichever of the two it is.
#[test]
fn a_task_two_are_making_is_what_the_first_finished() {
    let told = |claimed: &Claimed<'_, usize>| {
        claimed
            .overtaken()
            .expect("the shelf is open")
            .load(Ordering::Relaxed)
    };
    for walk_first in [true, false] {
        let shelf = shelf(&[&[], &[0]]);
        shelf.ask([0, 1]);
        let helper = ready(&shelf).expect("what the other task needs");
        let walk = yours(shelf.claim(0));
        assert!(!told(&helper) && !told(&walk));

        let [first, second] = match walk_first {
            true => [walk, helper],
            false => [helper, walk],
        };
        first.finish(1);
        assert!(told(&second));
        second.finish(2);

        assert_eq!(shelf.finished(0).as_deref(), Some(&1));
        assert_eq!(ready(&shelf).expect("what needed it").task(), 1);
        assert!(ready(&shelf).is_none(), "it is released once");
    }
}

/// A helper that could not finish the task, or found another need, leaves the walk's making of it as it was, and one that comes late with either changes nothing finished.
#[test]
fn a_helper_that_gives_a_task_back_takes_nothing_from_the_walk() {
    for finds_a_need in [true, false] {
        for walk_first in [true, false] {
            let shelf = shelf(&[&[], &[]]);
            shelf.ask([0]);
            let helper = ready(&shelf).expect("the task asked for");
            let walk = yours(shelf.claim(0));
            let give_back = |helper: Claimed<'_, usize>| match finds_a_need {
                true => helper.needs([1]),
                false => drop(helper),
            };

            match walk_first {
                true => {
                    walk.finish(1);
                    give_back(helper);
                }
                false => {
                    give_back(helper);
                    walk.finish(1);
                }
            }

            assert_eq!(shelf.finished(0).as_deref(), Some(&1));
        }
    }
}

/// A walk that waits is handed what the helper finishes, or the task once the helper leaves it, and at once a task no helper is making.
#[test]
fn a_walk_that_waits_is_handed_what_the_helper_comes_to() {
    for finishes in [true, false] {
        let shelf = shelf(&[&[], &[]]);
        shelf.ask([0]);
        let helper = ready(&shelf).expect("the task asked for");
        assert!(matches!(shelf.awaited(1), Claim::Yours(_)));

        let handed = thread::scope(|scope| {
            let walk = scope.spawn(|| match shelf.awaited(0) {
                Claim::Finished(made) => Some(*made),
                Claim::Yours(_) => None,
            });
            match finishes {
                true => helper.finish(1),
                false => drop(helper),
            }

            walk.join().expect("the walk goes on")
        });

        assert_eq!(handed, finishes.then_some(1));
    }
}

/// Closing the shelf ends whatever a helper is making, and tells one that has yet to begin.
#[test]
fn a_closed_shelf_has_no_use_for_what_a_helper_makes() {
    let shelf = shelf(&[&[], &[]]);
    shelf.ask([0, 1]);
    let begun = ready(&shelf).expect("a task asked for");
    let yet = ready(&shelf).expect("the other");
    let overtaken = begun.overtaken().expect("the shelf is open");

    shelf.close();

    assert!(overtaken.load(Ordering::Relaxed));
    assert!(yet.overtaken().is_none());
    assert!(shelf.next().is_none());
}

/// However the threads interleave, the walk ends with every task finished, each made after what it needs.
#[test]
fn a_walk_with_helpers_makes_every_task_after_its_needs() {
    // Each task needs the ones at half and at a third of its number, and shows the second only once it is made.
    const TASKS: usize = 500;
    let shelf = Shelf::<usize>::new((0..TASKS).map(|task| match task {
        0 => BTreeSet::new(),
        task => BTreeSet::from([task / 2]),
    }));
    let depth = |task: usize| match task {
        0 => Ok(0_usize),
        task => match (shelf.finished(task / 2), shelf.finished(task / 3)) {
            (Some(half), Some(third)) => Ok(1 + *half.max(third)),
            (_, None) => Err(task / 3),
            (None, _) => panic!("a stated need is finished before its task is made"),
        },
    };

    thread::scope(|scope| {
        for _ in 0..4 {
            scope.spawn(|| {
                while let Some(claimed) = shelf.next() {
                    match depth(claimed.task()) {
                        Ok(made) => claimed.finish(made),
                        Err(need) => claimed.needs([need]),
                    }
                }
            });
        }
        shelf.ask(0..TASKS);
        for task in 0..TASKS {
            if let Claim::Yours(claimed) = shelf.claim(task) {
                let made = depth(task).expect("the walk took every task before this one");
                claimed.finish(made);
            }
        }
        shelf.close();
    });

    for task in 1..TASKS {
        let made = |task| *shelf.finished(task).expect("every task is finished");
        assert_eq!(made(task), 1 + made(task / 2).max(made(task / 3)));
    }
}

/// A walk that may come to its tasks in more than one order is told which to come to first: one that is finished, then one nobody is making, whether or not it was asked for, then one a helper is making.
#[test]
fn a_task_a_helper_is_making_is_the_walk_s_last_prospect() {
    let shelf = shelf(&[&[], &[], &[]]);
    shelf.ask([0, 1]);
    let first = ready(&shelf).expect("the first task");
    let second = ready(&shelf).expect("the second task");
    first.finish(0);

    assert_eq!(
        [0, 1, 2].map(|task| shelf.prospect(task)),
        [Prospect::Finished, Prospect::Claimed, Prospect::Free]
    );
    assert!(Prospect::Finished < Prospect::Free && Prospect::Free < Prospect::Claimed);
    drop(second);
    assert_eq!(shelf.prospect(1), Prospect::Free, "left to the walk");
}

/// A task somebody is making as well may be put back by a helper that found another need. Finished meanwhile, it is handed out to nobody again, whichever claim finished it.
#[test]
fn a_finished_task_is_handed_out_to_nobody() {
    let shelf = shelf(&[&[], &[]]);
    shelf.ask([0]);
    let helper = ready(&shelf).expect("the task asked for");
    let walk = yours(shelf.claim(0));
    helper.needs([1]);
    yours(shelf.claim(1)).finish(1);

    walk.finish(0);

    assert!(ready(&shelf).is_none());
    assert_eq!(shelf.finished(0).as_deref(), Some(&0));
}
