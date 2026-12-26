//! Threads that judge a unit's items ahead of the certifier's walk over them.
//!
//! **A helper judges as the walk does, and the walk takes nothing on its word.** It runs the certifier over the same module and scope, restored from their bytes into a heap of its own, one item at a time, each after what the item reaches. What it leaves of an item it accepted is the record a cabinet would hold of the judgment: what was concluded, and the digest of each part it read. The walk takes one only where each of those parts digests as the walk itself settled it, by the certifier's own digest, as it takes a cabinet's (`curios_cert::Alongside`). An item a helper refuses is left, and the walk judges it and says why.
//!
//! **The walk waits for a helper that is judging the item it has come to**, where the elaborator's makes the declaration itself beside it: an attempt of the certifier's is not cut short, since the certifier holds nothing that could cut one. A helper waits for nobody while it judges, so no wait closes a cycle, and what the walk waits for is what it would have spent.

use {
    super::{Joining, Module, joined},
    curios_cert::{Alongside, Filed, Globals, Settling, certify_ahead},
    curios_common::{Blob, Digest, Member, SyntaxRegistry},
    curios_core::{Certification, Definitions, Global, HeldReads, Order, Places, ReadTable},
    curios_elab::{Claim, Claimed, Shelf},
    curios_tracing::profile,
    std::{
        cell::{OnceCell, RefCell},
        collections::{BTreeSet, HashMap, VecDeque},
        iter,
    },
};

/// The records of one item's judgment, one for each name it declares, as a cabinet would hold them.
type Records = Vec<Blob>;

/// A unit in scope as a helper is handed it: what the certifier reads of one ([`Filed`]).
struct Handed {
    module: Module,
    certification: Vec<u8>,
    fixed: bool,
}

struct Restored {
    definitions: Definitions,
    places: Places,
    certification: Certification,
}

impl Handed {
    fn of(unit: Filed<'_>, fixed: bool) -> Result<Self, String> {
        Ok(Self {
            module: Module::of(unit.definitions)?,
            certification: curios_archive::to_bytes(unit.certification)?.to_vec(),
            fixed,
        })
    }

    fn restored(&self) -> Result<Restored, String> {
        let definitions = self.module.restored()?;

        Ok(Restored {
            places: Places::of(&definitions),
            definitions,
            certification: curios_archive::from_bytes::<Certification>(&self.certification)?,
        })
    }
}

/// Everything a helper begins from, and the shelf it leaves verdicts on.
///
/// **A task is an item, by where it stands in the module**, counted from the first: a unit compiled over a baseline numbers its items otherwise, and a helper's copy of any unit numbers them so.
struct Begun {
    scope: Vec<Handed>,
    module: Module,
    /// The task of each item, by its identity: what a record of a judgment is asked for by.
    identified: HashMap<Digest, usize>,
    /// The task of each item, by its place in the walk's module.
    placed: HashMap<usize, usize>,
    /// The tasks of the items each item reaches, itself left out.
    reached: Vec<BTreeSet<usize>>,
    shelf: Shelf<Records>,
    budget: u64,
    syntax: SyntaxRegistry,
}

impl Begun {
    fn of(
        globals: &Globals<'_>,
        definitions: &Definitions,
        order: &Order,
        (budget, syntax): (u64, SyntaxRegistry),
    ) -> Result<Self, String> {
        profile!("certifying::begun");
        let module = Module::of(definitions)?;
        let items = &definitions.items;
        let placed = items.places().zip(0..).collect::<HashMap<_, _>>();
        let named = items
            .places()
            .zip(0..)
            .flat_map(|(place, task)| items.names(place).into_iter().map(move |name| (name, task)))
            .collect::<HashMap<_, _>>();
        let reached = items
            .places()
            .zip(0..)
            .map(|(place, task)| {
                order
                    .reach(&items.names(place)[0])
                    .expect("a module's order holds every item it stores")
                    .names
                    .iter()
                    .filter_map(|name| named.get(name).copied())
                    .filter(|reached| *reached != task)
                    .collect::<BTreeSet<_>>()
            })
            .collect::<Vec<_>>();

        Ok(Self {
            scope: globals
                .units()
                .map(|(unit, fixed)| Handed::of(unit, fixed))
                .collect::<Result<_, _>>()?,
            identified: module
                .items
                .iter()
                .zip(0..)
                .map(|(item, task)| (item.digest, task))
                .collect(),
            module,
            placed,
            shelf: Shelf::new(reached.iter().cloned()),
            reached,
            budget,
            syntax,
        })
    }

    /// Judge items until the walk closes the shelf, on the thread this is called on.
    fn help(&self) -> Result<(), String> {
        let scope = self
            .scope
            .iter()
            .map(Handed::restored)
            .collect::<Result<Vec<_>, _>>()?;
        let definitions = self.module.restored()?;
        let mut globals = Globals::default();
        for unit in &scope {
            globals.mount(Filed {
                definitions: &unit.definitions,
                places: &unit.places,
                certification: &unit.certification,
            });
        }
        let fixed = self.scope.iter().map(|unit| unit.fixed).collect::<Vec<_>>();
        globals.standing(&fixed, &vec![true; fixed.len()]);

        let judging = Judging {
            claimed: RefCell::default(),
        };
        let mut settled = BTreeSet::new();
        let mut next = VecDeque::new();
        let mut order = iter::from_fn(|| {
            if next.is_empty() {
                // One it refused, or could make no record of, is the walk's from here on.
                judging.claimed.take();
                let claimed = self.shelf.next()?;
                next.extend(self.unsettled(claimed.task(), &mut settled));
                *judging.claimed.borrow_mut() = Some(claimed);
            }

            next.pop_front()
        });
        certify_ahead(
            &definitions,
            self.budget,
            &globals,
            Alongside {
                records: &[&|item| self.records(item)],
                settling: Some(&judging),
            },
            &mut order,
            self.syntax,
        );

        Ok(())
    }

    /// The records left of the item identified `item`, none where nobody finished it.
    fn records(&self, item: &Digest) -> Records {
        self.identified
            .get(item)
            .and_then(|task| self.shelf.finished(*task))
            .map_or_else(Records::new, |records| Records::clone(&records))
    }

    /// `task` and all it reaches that `settled` does not hold, `task`'s last and the others as the module stores them, each held by `settled` from here on.
    fn unsettled(&self, task: usize, settled: &mut BTreeSet<usize>) -> Vec<usize> {
        let mut found = BTreeSet::new();
        let mut asked = vec![task];
        while let Some(place) = asked.pop() {
            if settled.insert(place) {
                found.insert(place);
                asked.extend(&self.reached[place]);
            }
        }
        found.remove(&task);

        found.into_iter().chain([task]).collect()
    }
}

/// Who a helper's walk tells of what it judges.
struct Judging<'a> {
    /// The item it is judging for the walk.
    claimed: RefCell<Option<Claimed<'a, Records>>>,
}

impl Settling for Judging<'_> {
    fn listens(&self, _: usize, _: usize) -> bool {
        true
    }

    /// What a helper is to judge the shelf told it.
    fn judges(&self, _: usize) {}

    fn settled(&self, place: usize, records: Vec<(Global, HeldReads)>) {
        // An item on the way to the one claimed is here as the shelf holds it, or judged where the record left of it did not stand, which nobody asked for.
        if let Some(claimed) = self
            .claimed
            .borrow_mut()
            .take_if(|claimed| claimed.task() == place)
        {
            claimed.finish(written(&records));
        }
    }
}

/// `records` as a cabinet would hold them, each alone in its run.
fn written(records: &[(Global, HeldReads)]) -> Records {
    records
        .iter()
        .map(|(name, record)| {
            let digest = record.digest(name)?;
            let run = ReadTable::run([(name, &***record, record.made())])?;

            Ok(Blob {
                digest,
                member: Some(Member {
                    kind: ReadTable::KIND,
                    index: 0,
                }),
                ..Blob::of(run)
            })
        })
        .collect::<Result<_, String>>()
        .unwrap_or_else(|error| panic!("a record in hand is written for a helper: {error}"))
}

/// What the walk itself draws on and leaves, before helpers have joined it and after.
struct Walking<'a> {
    begun: &'a OnceCell<Begun>,
    joining: Joining<'a, Begun>,
    /// What makes everything a helper begins from.
    begin: &'a dyn Fn() -> Result<Begun, String>,
    /// The item the walk is judging itself.
    claimed: RefCell<Option<Claimed<'a, Records>>>,
}

/// What the walk tells of as it goes once helpers are beside it.
const LISTENED: &str = "a walk is listened to once helpers have begun";

impl<'a> Walking<'a> {
    /// The records left of the item the walk has come to, identified `item`, waiting for a helper that is judging it. None where the walk is to judge it.
    fn records(&self, item: &Digest) -> Records {
        // One the walk refused is nobody's from here on.
        self.claimed.take();
        let claim = self.begun.get().and_then(|begun| {
            begun
                .identified
                .get(item)
                .map(|task| begun.shelf.awaited(*task))
        });

        match claim {
            Some(Claim::Finished(records)) => Records::clone(&records),
            Some(Claim::Yours(claimed)) => {
                *self.claimed.borrow_mut() = Some(claimed);
                Records::new()
            }
            None => Records::new(),
        }
    }
}

impl Settling for Walking<'_> {
    fn listens(&self, judged: usize, of: usize) -> bool {
        (self.joining)(judged, of, self.begin)
    }

    fn judges(&self, place: usize) {
        let begun = self.begun.get().expect(LISTENED);
        begun.shelf.ask([begun.placed[&place]]);
    }

    fn settled(&self, place: usize, records: Vec<(Global, HeldReads)>) {
        let begun = self.begun.get().expect(LISTENED);
        let task = begun.placed[&place];
        // Claimed as the walk came to it, or by nobody, since it was settled before helpers joined or no helper was to judge it.
        let claimed = self
            .claimed
            .borrow_mut()
            .take_if(|claimed| claimed.task() == task)
            .or_else(|| match begun.shelf.claim(task) {
                Claim::Yours(claimed) => Some(claimed),
                // A helper's, which the walk took, or judged again where it did not stand.
                Claim::Finished(_) => None,
            });
        if let Some(claimed) = claimed {
            claimed.finish(written(&records));
        }
    }
}

/// What `walk`, the certifier's over `definitions`, stored in `order`, with `globals` in scope, answers with up to `helpers` threads judging items ahead of it, each on `budget` and `syntax`, the walk's own: `walk` is handed what they leave and who hears of what it judges itself. It is handed nothing where there are none.
///
/// Helpers join it as they join the elaborator's ([`elaborating_with_helpers`](super::elaborating_with_helpers)).
pub fn certifying_with_helpers<T>(
    helpers: usize,
    globals: &Globals<'_>,
    (definitions, order): (&Definitions, &Order),
    judged: (u64, SyntaxRegistry),
    walk: impl FnOnce(Alongside<'_>) -> T,
) -> T {
    if helpers == 0 {
        return walk(Alongside::default());
    }
    let begun = OnceCell::new();

    joined(
        (helpers, definitions.items.len()),
        &begun,
        Begun::help,
        |begun| begun.shelf.close(),
        |joining| {
            let walking = Walking {
                begun: &begun,
                joining,
                begin: &|| Begun::of(globals, definitions, order, judged),
                claimed: RefCell::default(),
            };

            walk(Alongside {
                records: &[&|item| walking.records(item)],
                settling: Some(&walking),
            })
        },
    )
}
