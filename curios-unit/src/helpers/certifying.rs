//! Threads that judge a unit's items ahead of the certifier's walk over them.
//!
//! **A helper judges as the walk does, and the walk takes nothing on its word.** It runs the certifier over the same module and scope, restored from their bytes into a heap of its own, one item at a time, each after what the item reaches. What it leaves of an item it accepted is the record a cabinet would hold of the judgment: what was concluded, and the digest of each part it read. The walk takes one only where each of those parts digests as the walk itself settled it, by the certifier's own digest, as it takes a cabinet's (`curios_cert::Alongside`). An item a helper refuses is left, and the walk judges it and says why.
//!
//! **The walk waits for a helper that is judging the item it has come to**, where the elaborator's makes the declaration itself beside it: an attempt of the certifier's is not cut short, since the certifier holds nothing that could cut one. A helper waits for nobody while it judges, so no wait closes a cycle, and what the walk waits for is what it would have spent.

use {
    super::{Joining, Module, joined},
    curios_cert::{Alongside, Filed, Globals, Settling, certify_ahead},
    curios_common::{Blob, Digest, Member, SyntaxRegistry},
    curios_core::{Certification, Definitions, Global, HeldReads, Places, ReadTable},
    curios_elab::{Claim, Claimed, Shelf},
    curios_tracing::profile,
    std::{
        cell::{Cell, OnceCell, RefCell},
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
struct Begun {
    scope: Vec<Handed>,
    module: Module,
    /// Where the module holds each item, by its identity: what a record of a judgment is asked for by.
    places: HashMap<Digest, usize>,
    /// The places of the items each item reaches ([`Item::reaches`](curios_core::Item::reaches)), itself left out: what the module's own order is made of.
    reached: Vec<BTreeSet<usize>>,
    shelf: Shelf<Records>,
    budget: u64,
    syntax: SyntaxRegistry,
}

impl Begun {
    fn of(
        globals: &Globals<'_>,
        definitions: &Definitions,
        (budget, syntax): (u64, SyntaxRegistry),
    ) -> Result<Self, String> {
        profile!("certifying::begun");
        let module = Module::of(definitions)?;
        let held = Places::of(definitions);
        let reached = definitions
            .items
            .places()
            .map(|place| {
                definitions.items[place]
                    .reaches()
                    .iter()
                    .filter_map(|name| held.place(name))
                    .map(|held| held.item())
                    .filter(|reached| *reached != place)
                    .collect::<BTreeSet<_>>()
            })
            .collect::<Vec<_>>();

        Ok(Self {
            scope: globals
                .units()
                .map(|(unit, fixed)| Handed::of(unit, fixed))
                .collect::<Result<_, _>>()?,
            places: module
                .items
                .iter()
                .zip(definitions.items.places())
                .map(|(item, place)| (item.digest, place))
                .collect(),
            module,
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
                records: Some(&|item| self.records(item)),
                settling: Some(&judging),
            },
            &mut order,
            self.syntax,
        );

        Ok(())
    }

    /// The records left of the item identified `item`, none where nobody finished it.
    fn records(&self, item: &Digest) -> Records {
        self.places
            .get(item)
            .and_then(|place| self.shelf.finished(*place))
            .map_or_else(Records::new, |records| Records::clone(&records))
    }

    /// The places of `task` and of all it reaches that `settled` does not hold, `task`'s last and the others as the module stores them, each held by `settled` from here on.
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
    fn listens(&self) -> bool {
        true
    }

    fn judged(&self, place: usize, records: Vec<(Global, HeldReads)>) {
        // An item on the way to the one claimed is judged here only where the record left of it did not stand, which nobody asked for.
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
    joining: Joining<'a>,
    /// How many items the walk has come to, of how many.
    met: Cell<usize>,
    of: usize,
    /// Whether helpers were let at the items yet: once everything judged before they joined is on the shelf.
    asked: Cell<bool>,
    /// The item the walk is judging itself.
    claimed: RefCell<Option<Claimed<'a, Records>>>,
}

impl<'a> Walking<'a> {
    /// The records left of the item the walk has come to, identified `item`, waiting for a helper that is judging it. None where the walk is to judge it.
    fn records(&self, item: &Digest) -> Records {
        self.met.set(self.met.get() + 1);
        // One the walk refused is nobody's from here on.
        self.claimed.take();
        let Some(begun) = self.begun.get() else {
            return Records::new();
        };
        if !self.asked.replace(true) {
            begun.shelf.ask(0..self.of);
        }

        match begun
            .places
            .get(item)
            .map(|place| begun.shelf.awaited(*place))
        {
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
    fn listens(&self) -> bool {
        (self.joining)(self.met.get(), self.of)
    }

    fn judged(&self, place: usize, records: Vec<(Global, HeldReads)>) {
        let begun = self
            .begun
            .get()
            .expect("a walk is listened to once helpers have begun");
        // Judged before helpers joined, and so claimed by nobody, or judged after and claimed as the walk came to it.
        let claimed = self
            .claimed
            .take()
            .or_else(|| match begun.shelf.claim(place) {
                Claim::Yours(claimed) => Some(claimed),
                // One whose record did not stand, which the walk judged again.
                Claim::Finished(_) => None,
            });
        if let Some(claimed) = claimed {
            claimed.finish(written(&records));
        }
    }
}

/// What `walk`, the certifier's over `definitions` with `globals` in scope, answers with up to `helpers` threads judging items ahead of it, each on `budget` and `syntax`, the walk's own: `walk` is handed what they leave and who hears of what it judges itself. It is handed nothing where there are none.
///
/// Helpers join it as they join the elaborator's ([`elaborating_with_helpers`](super::elaborating_with_helpers)).
pub fn certifying_with_helpers<T>(
    helpers: usize,
    globals: &Globals<'_>,
    definitions: &Definitions,
    judged: (u64, SyntaxRegistry),
    walk: impl FnOnce(Alongside<'_>) -> T,
) -> T {
    if helpers == 0 {
        return walk(Alongside::default());
    }
    let begun = OnceCell::new();

    joined(
        helpers,
        &begun,
        || Begun::of(globals, definitions, judged),
        Begun::help,
        || {
            if let Some(begun) = begun.get() {
                begun.shelf.close();
            }
        },
        |joining| {
            let walking = Walking {
                begun: &begun,
                joining,
                met: Cell::new(0),
                of: definitions.items.len(),
                asked: Cell::new(false),
                claimed: RefCell::default(),
            };

            walk(Alongside {
                records: Some(&|item| walking.records(item)),
                settling: Some(&walking),
            })
        },
    )
}
