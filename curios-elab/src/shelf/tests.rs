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
    shelf.ask([0]);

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
    let shelf = shelf(&[&[], &[]]);
    shelf.ask([1]);

    ready(&shelf).expect("the task asked for").finish(1);
    assert!(ready(&shelf).is_none());
    assert!(matches!(shelf.claim(0), Claim::Yours(_)));
}

#[test]
fn a_task_that_shows_another_need_waits_behind_it() {
    let shelf = shelf(&[&[], &[]]);
    shelf.ask([0]);

    ready(&shelf).expect("the task asked for").needs([1]);
    let needed = ready(&shelf).expect("the need is asked for with it");
    assert_eq!(needed.task(), 1);
    needed.finish(1);
    let again = ready(&shelf).expect("the task again");
    assert_eq!((again.task(), again.needed()), (0, BTreeSet::from([1])));
}

/// The walk took the task while it waited, and it is asked for again behind the same need: that need finishing releases it once.
#[test]
fn a_task_asked_for_again_waits_for_each_need_once() {
    let shelf = shelf(&[&[1, 2], &[], &[]]);
    shelf.ask([0]);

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
    shelf.ask([0]);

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

#[test]
fn the_walk_waits_for_a_task_a_helper_is_making() {
    let shelf = shelf(&[&[]]);
    shelf.ask([0]);
    let claimed = shelf.next().expect("the task asked for");

    thread::scope(|scope| {
        let walk = scope.spawn(|| match shelf.claim(0) {
            Claim::Finished(made) => *made,
            Claim::Yours(_) => panic!("a helper is making it"),
        });
        claimed.finish(7);
        assert_eq!(walk.join().expect("the walk ends"), 7);
    });
}

/// However the threads interleave, the walk ends with every task made once and after what it needs.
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
