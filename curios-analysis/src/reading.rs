//! What a stuck `match` reduces to, which recursive groups are read by their unfolding, and the fixpoints such groups' unfoldings are read by, stated once for the walks that read a type through what it computes.
//!
//! Every instance of a `match` reduces it to one of its arms, whose binders the head supplies — or, where definitional K selects a proposition's sole arm, the instance the `match` states — so the arms opened against fresh binders, beside what supplies their binders, bound every reduct. The goal and a list's element type stand in no reduct: an instance that reduces the `match` drops both. Strict positivity and variance read the same parts and record different things of them, so the parts are told apart here and what each walk records stays in that walk.

use {
    crate::Driver,
    curios_core::{Arity, Build, Carrier, Cases, Match, Rec, Scope, Term},
    std::{collections::HashMap, hash::Hash},
};

/// `rec`'s tail opened over its members: a binder operation, which mints nothing and unfolds no fixed point. Forcing keeps a block whole only where its own tail is the stuck form, since a tail that reaches a call that sticks is that call, and a reader that meets one reads it by this, so a member's call in the tail meets the member as a folded call does, and a stuck `match` there is read as one.
pub fn opened_block(rec: &Rec) -> Term {
    let members = rec.group().members();
    let refs = members.iter().collect::<Vec<_>>();

    rec.tail().open(&refs)
}

/// A stuck `match` opened for reading: its arms, what supplies their binders, and what annotates it.
pub struct Opened {
    /// Every arm, a default among them, each opened against fresh binders.
    pub arms: Vec<Term>,
    /// Whether some arm reads one of its binders: where none does, what supplies them reaches no reduct and only selects an arm.
    pub reads_a_binder: bool,
    /// The terms an arm's binders are supplied by: the head, and the instance the `match` states.
    pub suppliers: Vec<Term>,
    /// What the `match` states of itself and no reduct holds: its goal, and a list's element type.
    pub annotations: Vec<Term>,
}

/// `matched`'s parts, each arm opened against binders minted by `driver`.
///
/// Read only where the `match` stands under no binder the walk has not opened, so what an arm holds can be forced: one with a dangling index is read as written, as every form that cannot be seen through is.
pub fn opened<D: Driver>(driver: &mut D, matched: &Match) -> Opened {
    let mut opened = Opened {
        arms: Vec::new(),
        reads_a_binder: false,
        suppliers: vec![matched.head.clone()],
        annotations: vec![matched.goal.clone()],
    };

    match &matched.cases {
        Cases::Bool {
            false_case,
            true_case,
        } => opened.arms.extend([false_case.clone(), true_case.clone()]),
        Cases::Switch { keys, default } => {
            opened.arms.extend(keys.bodies().cloned());
            opened.arms.push(default.clone());
        }
        Cases::Induct {
            family: _,
            cases,
            default,
            stated,
        } => {
            for (_, arm) in cases {
                opened.reads_a_binder |= (0..arm.arity()).any(|index| arm.body().uses(index));
                let binders = arm
                    .hint_iter()
                    .map(|hint| Term::free_var(&driver.fresh(hint)))
                    .collect::<Vec<_>>();
                opened
                    .arms
                    .push(arm.open(&binders.iter().collect::<Vec<_>>()));
            }
            opened.arms.extend(default.iter().cloned());
            opened.suppliers.extend(stated.iter().cloned());
        }
        Cases::FreeMonoid { carrier } => match carrier {
            Carrier::Nat {
                empty_case,
                cons_case,
            } => {
                opened.reads_a_binder |= cons_case.uses(0);
                let predecessor = fresh(driver, cons_case, 0);
                opened.arms.push(empty_case.clone());
                opened.arms.push(cons_case.open(&[&predecessor]));
            }
            Carrier::Bytes {
                empty_case,
                cons_case,
            } => {
                opened.reads_a_binder |= cons_case.uses(0) || cons_case.uses(1);
                let (head, tail) = (fresh(driver, cons_case, 0), fresh(driver, cons_case, 1));
                opened.arms.push(empty_case.clone());
                opened.arms.push(cons_case.open(&[&head, &tail]));
            }
            Carrier::List {
                elem,
                empty_case,
                cons_case,
            } => {
                opened.reads_a_binder |= cons_case.uses(0) || cons_case.uses(1);
                let (head, tail) = (fresh(driver, cons_case, 0), fresh(driver, cons_case, 1));
                opened.arms.push(empty_case.clone());
                opened.arms.push(cons_case.open(&[&head, &tail]));
                opened.annotations.push(elem.clone());
            }
        },
    }

    opened
}

/// A fresh binder for the scope's binder at `index`, rendering as the hint it was written under.
fn fresh<D: Driver, A: Arity>(driver: &mut D, scope: &Scope<A>, index: usize) -> Term {
    Term::free_var(&driver.fresh(scope.hint(index)))
}

/// The least fixpoint of `step` from `seed`: `step` applied to its own result until it hands back what it was given. A walk reading a recursive group by its unfolding climbs a finite lattice from its bottom, joining each step's reading with the estimate it read under, so the loop ends.
pub fn least_fixpoint<S: PartialEq>(seed: S, mut step: impl FnMut(&S) -> S) -> S {
    let mut current = seed;
    loop {
        let next = step(&current);
        if next == current {
            return current;
        }
        current = next;
    }
}

/// A reader whose reading of one key may lead into another's and back, and what holds the climbs it makes.
pub trait Climbing {
    /// What a reading is kept under.
    type Key: Eq + Hash;
    /// What is read of a key.
    type Found: Clone + PartialEq;

    fn climbs(&mut self) -> &mut Climbs<Self::Key, Self::Found>;
}

/// The least fixpoints one reading takes: the climbs in progress, and what is known of each key climbed so far.
///
/// The groups a reading meets are connected through reduction where no name connects them: a group's body forces to a call of another, minted anew by the substitution that opened it, whose body forces to a call of the first. A climb of a group already being climbed further out would climb it again, and that one the other again, without end, so a key met while it is climbed is read by that climb's estimate, however far out the climb is. That is the least fixpoint of the keys together taken one inside the other (Bekić): the inner climb settles under the outer's estimate, and the outer's next step climbs the inner again under its next.
///
/// So a finding that read no estimate but its own climb's, and those of climbs inside it, is settled for the reading, and one that read the estimate of a climb around it rests on it, and stands for the step that read it. The next step climbs its key again from that finding and not from the bottom: estimates only rise, so what was found under an earlier one is no more than what will be found under a later. A key is so climbed again only where an estimate rose, and keys that each lead to every other cost what their findings can rise by, not a climb of each inside each of the others'.
#[derive(Debug)]
pub struct Climbs<K, F> {
    /// The climbs in progress, outermost first.
    climbing: Vec<Climb<K, F>>,
    settled: HashMap<K, F>,
    /// What was found of a key under an estimate that has risen since: where its next climb begins.
    begun: HashMap<K, F>,
    /// The outermost climb whose estimate what is being read rests on, by its place in `climbing`.
    rests: Option<usize>,
}

/// A climb in progress.
#[derive(Debug)]
struct Climb<K, F> {
    key: K,
    estimate: F,
    /// Whether the step in progress read the estimate.
    read: bool,
    /// What the step in progress found that rests on an estimate, each beside the outermost climb it rests on.
    resting: HashMap<K, (F, usize)>,
}

impl<K, F> Default for Climbs<K, F> {
    fn default() -> Self {
        Self {
            climbing: Vec::new(),
            settled: HashMap::new(),
            begun: HashMap::new(),
            rests: None,
        }
    }
}

impl<K: Eq + Hash, F: Clone> Climbs<K, F> {
    /// What is known of `key` now: the estimate of the climb of it in progress, what was settled of it, or what a step in progress found of it. A `key` this answers nothing for is the reader's to [`climb`].
    pub fn known(&mut self, key: &K) -> Option<F> {
        if let Some(depth) = self.climbing.iter().position(|climb| climb.key == *key) {
            self.rest_on(depth);
            let climb = &mut self.climbing[depth];
            climb.read = true;
            return Some(climb.estimate.clone());
        }
        if let Some(found) = self.settled.get(key) {
            return Some(found.clone());
        }
        let (found, depth) = self
            .climbing
            .iter()
            .find_map(|climb| climb.resting.get(key))
            .cloned()?;
        self.rest_on(depth);
        Some(found)
    }

    /// What is being read rests on the estimate of the climb at `depth` too.
    fn rest_on(&mut self, depth: usize) {
        self.rests = Some(self.rests.map_or(depth, |rests| rests.min(depth)));
    }
}

/// The least fixpoint of `step` from `seed`, of a `key` nothing is known of ([`Climbs::known`]): `step` applied to its own finding until it hands back what it was given, a meeting of `key` meanwhile reading the estimate, and begun from what an earlier climb of `key` found where one rested on an estimate that has risen. A walk reading a recursive group by its unfolding climbs a finite lattice from its bottom, joining each step's reading with the estimate it read under, so the loop ends.
pub fn climb<R: Climbing>(
    reader: &mut R,
    key: R::Key,
    seed: R::Found,
    mut step: impl FnMut(&mut R, &R::Found) -> R::Found,
) -> R::Found {
    let climbs = reader.climbs();
    let depth = climbs.climbing.len();
    let around = climbs.rests.take();
    let mut estimate = climbs.begun.remove(&key).unwrap_or(seed);
    climbs.climbing.push(Climb {
        key,
        estimate: estimate.clone(),
        read: false,
        resting: HashMap::new(),
    });
    loop {
        let next = step(reader, &estimate);
        let climbs = reader.climbs();
        let climb = &mut climbs.climbing[depth];
        // A step that read no estimate of its own would find the same again.
        let ended = !climb.read || next == estimate;
        estimate = next;
        if ended {
            break;
        }
        climb.estimate = estimate.clone();
        climb.read = false;
        climbs
            .begun
            .extend(climb.resting.drain().map(|(key, (found, _))| (key, found)));
    }

    let climbs = reader.climbs();
    let Climb { key, resting, .. } = climbs.climbing.pop().expect("the climb pushed above");
    // This climb's own estimate is what it settles, and one from around it is that climb's to settle.
    match climbs.rests.take().filter(|rests| *rests < depth) {
        Some(rests) => {
            let innermost = climbs.climbing.last_mut().expect("the climb rested on");
            // What the last step found read this climb's estimate as it ends, so it rests where this climb does.
            innermost.resting.extend(
                resting
                    .into_iter()
                    .map(|(key, (found, on))| (key, (found, on.min(rests)))),
            );
            innermost.resting.insert(key, (estimate.clone(), rests));
            climbs.rest_on(rests);
        }
        None => {
            climbs
                .settled
                .extend(resting.into_iter().map(|(key, (found, _))| (key, found)));
            climbs.settled.insert(key, estimate.clone());
        }
    }
    if let Some(around) = around {
        climbs.rest_on(around);
    }

    estimate
}
