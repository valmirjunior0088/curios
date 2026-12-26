//! Threads that finish a unit's declarations ahead of the walk over them.
//!
//! **A helper is handed bytes and shares nothing else but the shelf.** Every term is counted by one thread alone, so a helper restores the scope and the unit's lowering out of the bytes they are stored as, into a heap of its own, and what it finishes it leaves as bytes ([`Ahead`]). Which declarations a helper finished, and how many helpers there were, is no part of what the walk concludes: the walk makes whatever it does not find.
//!
//! The threads are here because a unit's stored form is, and both compiles that elaborate one stand on this crate: the pipeline's and the prelude's own.

mod certifying;
#[cfg(test)]
mod tests;

pub use certifying::certifying_with_helpers;

use {
    crate::Predecessors,
    curios_common::{Blob, Mount, Records, SyntaxRegistry, grown},
    curios_core::{Definitions, ItemRun, Places, WithoutItems},
    curios_elab::{
        Ahead, Classifications, Context, Established, Helping, Preceding, Walked, elaborate_ahead,
    },
    curios_module::PreparedText,
    curios_surface::{Islands, Lowered, Minted},
    curios_tracing::{heard, profile},
    std::{
        cell::OnceCell,
        rc::Rc,
        thread,
        time::{Duration, Instant},
    },
};

/// The span a helper runs inside, from its start to the walk's end.
pub const HELPER: &str = "helper";

/// The most threads one compile takes, the walk's own among them ([`helpers_here`]).
const THREADS: usize = 8;

/// About what starting helpers costs a walk: writing what they begin from, and waiting for the first of what they finish.
const JOINING: Duration = Duration::from_millis(50);

/// Whether helpers are worth starting for a walk that has finished `done` of its `of` declarations in `elapsed`: where it has gone on for as long as they cost, and what is left, at its pace so far, would take it twice that. A walk that ends sooner is never made slower by helpers, and any other goes on alone for no longer than it had to show.
fn is_worth_joining(elapsed: Duration, done: usize, of: usize) -> bool {
    let left = (of - done) as u128;

    elapsed >= JOINING
        && elapsed.as_micros() * left >= 2 * JOINING.as_micros() * done as u128
        && left > 1
}

/// How many helpers this machine has room for beside the walk, at most eight threads together. A machine that does not say how many threads it gives this process is asked for none.
pub fn helpers_here() -> usize {
    match thread::available_parallelism() {
        Ok(threads) => threads.get().min(THREADS) - 1,
        Err(_) => 0,
    }
}

/// What is said of bytes this process wrote and will not read back.
const WRITTEN: &str = "what a helper is handed is read back as it was written";

/// A module without its items, each of which crosses as bytes of its own.
#[curios_archive::archived]
struct Outlined {
    #[archived_with(WithoutItems)]
    module: Rc<Definitions>,
}

/// A module as a helper is handed it: without its items, and each of them.
struct Module {
    outlined: Vec<u8>,
    items: Vec<Blob>,
}

impl Module {
    fn of(definitions: &Definitions) -> Result<Self, String> {
        let items = &definitions.items;

        Ok(Self {
            outlined: curios_archive::to_bytes(&Outlined {
                module: Rc::new(definitions.clone()),
            })?
            .to_vec(),
            // One the module was restored with is the bytes it was read from, and one it was compiled with is written now.
            items: items
                .places()
                .map(|place| match items.part(place) {
                    Some(stored) => Ok(stored.clone()),
                    None => ItemRun::alone(&items[place]),
                })
                .collect::<Result<_, _>>()?,
        })
    }

    fn restored(&self) -> Result<Definitions, String> {
        let Outlined { module } = curios_archive::from_bytes::<Outlined>(&self.outlined)?;

        Rc::unwrap_or_clone(module).with_items(self.items.clone())
    }
}

/// [`Outlined`], of a lowered module.
#[curios_archive::archived]
struct OutlinedLowered {
    #[archived_with(WithoutItems)]
    module: Rc<Definitions<Lowered>>,
}

/// A unit in scope as a helper is handed it: what elaboration reads of one ([`Preceding`]) and nothing else a unit holds, so handing one over decodes no record of it.
struct Handed {
    module: Module,
    mounts: Vec<u8>,
    classifications: Vec<u8>,
    islands: Option<Vec<u8>>,
    /// Whether it is the compiler's own ([`Unit::fixed`](crate::Unit::fixed)), which the copy a helper restores does not say of itself.
    fixed: bool,
}

/// A unit in scope as a helper restored it.
struct Restored {
    definitions: Definitions,
    places: Places,
    mounts: Vec<Mount>,
    classifications: Classifications,
    islands: Option<Islands>,
}

impl Handed {
    fn of(preceding: &Preceding<'_>, fixed: bool) -> Result<Self, String> {
        Ok(Self {
            module: Module::of(preceding.definitions)?,
            mounts: curios_archive::to_bytes(&preceding.mounts.to_vec())?.to_vec(),
            classifications: curios_archive::to_bytes(preceding.classifications)?.to_vec(),
            islands: preceding
                .islands
                .map(|islands| curios_archive::to_bytes(islands).map(|written| written.to_vec()))
                .transpose()?,
            fixed,
        })
    }

    fn restored(&self) -> Result<Restored, String> {
        let definitions = self.module.restored()?;

        Ok(Restored {
            places: Places::of(&definitions),
            definitions,
            mounts: curios_archive::from_bytes::<Vec<Mount>>(&self.mounts)?,
            classifications: curios_archive::from_bytes::<Classifications>(&self.classifications)?,
            islands: self
                .islands
                .as_deref()
                .map(curios_archive::from_bytes::<Islands>)
                .transpose()?,
        })
    }
}

impl Restored {
    fn preceding(&self) -> Preceding<'_> {
        Preceding {
            definitions: &self.definitions,
            places: &self.places,
            mounts: &self.mounts,
            classifications: &self.classifications,
            islands: self.islands.as_ref(),
        }
    }
}

/// Everything a helper begins from.
struct Begun {
    scope: Vec<Handed>,
    /// The unit's lowered module, and each of its items' own bytes.
    outlined: Vec<u8>,
    items: Vec<Blob>,
    mounts: Vec<u8>,
    minted: Vec<u8>,
    mints: Vec<Blob>,
    budget: u64,
    syntax: SyntaxRegistry,
}

impl Begun {
    fn of(
        predecessors: Predecessors<'_>,
        lowered: &PreparedText,
        (budget, syntax): (u64, SyntaxRegistry),
    ) -> Result<Self, String> {
        profile!("helpers::begun");

        Ok(Self {
            scope: predecessors
                .placed()
                .iter()
                .zip(predecessors.fixed())
                .map(|(preceding, fixed)| Handed::of(preceding, fixed))
                .collect::<Result<_, _>>()?,
            outlined: curios_archive::to_bytes(&OutlinedLowered {
                module: Rc::new(lowered.core().clone()),
            })?
            .to_vec(),
            items: lowered.items_blobs()?,
            mounts: curios_archive::to_bytes(&lowered.mounts().to_vec())?.to_vec(),
            minted: lowered.minted().table()?,
            mints: lowered.minted().blobs(&|_| true)?,
            budget,
            syntax,
        })
    }

    /// Finish declarations until the walk closes `ahead`, on the thread this is called on.
    fn help(&self, ahead: &Ahead) -> Result<(), String> {
        let scope = self
            .scope
            .iter()
            .map(Handed::restored)
            .collect::<Result<Vec<_>, _>>()?;
        let fixed = self.scope.iter().map(|unit| unit.fixed).collect::<Vec<_>>();
        let OutlinedLowered { module } =
            curios_archive::from_bytes::<OutlinedLowered>(&self.outlined)?;
        let definitions = Rc::unwrap_or_clone(module).with_items(self.items.clone())?;
        let mounts = curios_archive::from_bytes::<Vec<Mount>>(&self.mounts)?;
        let minted = Rc::new(Minted::restored(&self.minted, &self.mints)?);

        let placed = scope.iter().map(Restored::preceding).collect::<Vec<_>>();
        let established = Established::placed(&placed).fixed(&fixed);
        let mut context = Context::new(self.budget, self.syntax);
        elaborate_ahead(
            &mut context,
            &established,
            &definitions,
            &mounts,
            &minted,
            ahead,
        );

        Ok(())
    }
}

/// Sends every helper home where the walk ends, a panic included: a helper waits for work until it is told there is none.
struct Closing<F: Fn()>(F);

impl<F: Fn()> Drop for Closing<F> {
    fn drop(&mut self) {
        self.0();
    }
}

/// What a walk asks as it goes, of how many of its tasks it has made and how many it has: whether helpers are beside it, who are started here where they are worth starting by then.
type Joining<'a> = &'a dyn Fn(usize, usize) -> bool;

/// What `walk` answers with up to `helpers` threads beside it, once it has shown that they are worth starting ([`is_worth_joining`]): each runs `help` over what `begin` makes for all of them, kept in `begun`, and `close` sends them home where the walk ends.
fn joined<B: Sync, T>(
    helpers: usize,
    begun: &OnceCell<B>,
    begin: impl Fn() -> Result<B, String>,
    help: impl Fn(&B) -> Result<(), String> + Sync,
    close: impl Fn(),
    walk: impl FnOnce(Joining<'_>) -> T,
) -> T {
    let started = Instant::now();
    let help = &help;

    thread::scope(|scope| {
        let _closing = Closing(close);
        let joining = |done, of| {
            if begun.get().is_some() {
                return true;
            }
            if !is_worth_joining(started.elapsed(), done, of) {
                return false;
            }
            let begun: &B = begun.get_or_init(|| {
                begin().unwrap_or_else(|error| {
                    panic!("a unit in hand is written for a helper: {error}")
                })
            });
            for helper in 0..helpers {
                let help = heard(move || {
                    profile!(HELPER);
                    // On a segment of its own, as each stage's walk is: a spawned thread's stack is smaller than what a walk may go down before it grows one.
                    grown(|| help(begun)).expect(WRITTEN);
                });
                // One the machine has no room for is work the walk does itself.
                if thread::Builder::new()
                    .name(format!("helper {helper}"))
                    .spawn_scoped(scope, help)
                    .is_err()
                {
                    break;
                }
            }

            true
        };

        walk(&joining)
    })
}

/// What `walk` answers of `lowered`'s declarations over `predecessors`, with up to `helpers` threads finishing them ahead of it, each on `budget` and `syntax`, the walk's own. With none, and for a unit with an item its parser could not read, which is refused whatever its other declarations are, `walk` is given no helpers.
///
/// **The walk starts alone, and helpers join it once it has shown that they are worth starting**: it has gone on for as long as they cost to start, and has twice that to go at its pace so far. So a small unit pays for no helper, and a unit of few declarations that are each long has them as a unit of many has. The clock decides when a helper starts, and what the walk concludes follows neither.
pub fn elaborating_with_helpers<T>(
    helpers: usize,
    predecessors: Predecessors<'_>,
    lowered: &PreparedText,
    judged: (u64, SyntaxRegistry),
    walk: impl FnOnce(Option<Helping<'_>>) -> T,
) -> T {
    if helpers == 0 || !lowered.broken().is_empty() {
        return walk(None);
    }
    let ahead = Ahead::of(lowered.core(), lowered.declarations());

    joined(
        helpers,
        &OnceCell::new(),
        || Begun::of(predecessors, lowered, judged),
        |begun| begun.help(&ahead),
        || ahead.close(),
        |joining| {
            walk(Some(Helping {
                ahead: &ahead,
                making: &|Walked { done, of, .. }| {
                    joining(done, of);
                },
            }))
        },
    )
}
