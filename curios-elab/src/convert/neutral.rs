//! Synthesizing the type of a neutral spine, and the universe-level identification that decides a problem whose sides differ in nothing else.
//!
//! Both are the *non*-structural half of conversion: [`synth_neutral`] answers what type a head-and-arguments term inhabits, which is what type-directed comparison needs before it can compare anything, and [`identify_universe_levels`] disposes of a problem by committing level equalities rather than by descending. The structural comparison that calls them lives with [`Convert`](super::Convert).

#[cfg(test)]
mod tests;

use {
    crate::{Context, EveryPosition, Structural, WriteStamp, reduce_forced},
    curios_analysis::{held_pairs, member_named},
    curios_common::{Keyed, recurse},
    curios_core::{
        Argument, Families, Field, Free, FuncType, Instance, Level, LevelDifferences, Match, Proj,
        Quality, ReduceError, Shaped, Sort, StructType, Subterm, Term, TupleType,
        UniverseConstraintOrigin, instantiate_universes,
    },
    curios_tracing::{profile, sample},
    std::{collections::HashMap, rc::Rc},
};

/// Decide a problem whose sides differ only in universe levels by *identifying* the levels: commit every differing pair as the same `Conversion` equality constraint the structural path emits for a type's vectors, and accept — after the commitment the two spellings are one term, which is the license the acceptance stands on. Neither side is reduced, which is the point: two spellings of one computation are identified without running it, so registering the fact does not cost the fact's own subject — a partial definition at two fresh instances, an accumulation under a strict operation.
///
/// Accepting the two sides as one up to their levels, whatever the levels are, would rest on the premise that a universe instance cannot affect computation, and that premise is false (see `documentation/design/soundness/case-equations-and-their-key.md`): `Type u` embeds a level *in a term*, so a definition carrying a level into a constructor payload reduces to genuinely different values at two instances, and such an acceptance would leave no residue for the declaration boundary to refuse. Identification leaves the residue.
///
/// What it answers is one of [`Identification`]'s verdicts. Declines — answering anything but `Identified`, with **nothing inserted**, so the structural path below judges the problem instead — on a pair of unequal ground levels, where there is nothing to identify and the problem may still hold by value, and on a pair a question asked with nothing committed withholds ([`Context::withholds`]), which is read by its value as two ground levels are. Every pair is checked before any is committed, because a decline that had already inserted would not be a fall-through.
///
/// A level a value does not hold is no difference to identify: the walk is handed the context's registries, a nominal family's vector and a definition's, and sets apart the pair at a position either calls irrelevant, so two instances apart in it alone are identified with nothing committed. Where the sides are identified, each pair set apart is recorded as a weak equation ([`UniverseSolver::add_weak_eq`](crate::UniverseSolver::add_weak_eq)), which the declaration's closing joins where it can.
///
/// A head short of its full application, apart in such a level, is one term where the pair meets at its function type and two at any other, which `curried` says how to read. [`Curried::Declined`] answers [`Identification::Curried`] with nothing inserted, for a caller that goes on to the pair's type: reduction and eta decide it there, as the certifier decides it, and the verdict hands back the pairs it left, which are a weak equation each once the caller holds the two sides one. [`Curried::Compared`] keeps every level of it, for a caller no type directs.
pub fn identify_universe_levels(
    context: &mut Context,
    this: &Term,
    that: &Term,
    curried: Curried,
) -> Result<Identification, ReduceError> {
    // Two instances of one member of a recursion are told apart only at the positions the least fixpoint of its unfolding holds ([`held_pairs`]), as the certifier's `rec_instances` compares them.
    let held = match (member_named(context, this), member_named(context, that)) {
        (Some(_), Some(_)) if this != that => held_pairs(context, this, that),
        _ => None,
    };
    let differences = match curried {
        Curried::Declined => universe_differences(context, this, that, &*context),
        Curried::Compared => universe_differences(context, this, that, &Structural(context)),
    };
    // Two sides apart in a sort are apart in more than their levels.
    let Some(differences) = differences.filter(|differences| differences.sorts.is_empty()) else {
        return Ok(Identification::Distinct);
    };
    let (compared, irrelevant) = match align_universe_levels(context, differences, held.as_deref())?
    {
        Alignment::Pending {
            compared,
            irrelevant,
            ..
        } => (compared, irrelevant),
        Alignment::GroundUnequal => return Ok(Identification::GroundUnequal),
        Alignment::Curried(apart) => {
            sample!("identify::curried", apart.len());

            return Ok(Identification::Curried(apart));
        }
    };

    // Every pair is asked before any is committed, as the walk checks them: a question asked with nothing committed joins none, and the pair is left to its value.
    for (this_level, that_level) in &compared {
        if context.withholds(this_level, that_level)? {
            return Ok(Identification::Withheld);
        }
    }

    // How many pairs an identification equates and how many it records weak, per call that identifies, and above how many it leaves to a curried head's type per call that declines for one: the magnitudes a change to what it commits moves.
    sample!("identify::equated", compared.len());
    sample!("identify::weak", irrelevant.len());

    for (this_level, that_level) in compared {
        context
            .universes_mut()
            .add_eq(this_level, that_level, UniverseConstraintOrigin::Converted)
            .map_err(ReduceError::Universe)?;
    }
    for (this_level, that_level) in irrelevant {
        context.universes_mut().add_weak_eq(this_level, that_level);
    }

    Ok(Identification::Identified)
}

/// Hold two spellings of one refinement key to one universe instance, answering whether they can be: every level the two differ in is committed equal, as [`identify_universe_levels`] commits two sides apart in levels alone, and every sort is held one ([`UniverseSolver::unify_qualities`](crate::UniverseSolver::unify_qualities)). Two unequal ground levels, two sorts that each state one and state two, two levels that what is required so far keeps apart, and two sides apart in more than their universes decline the key with nothing inserted. A hit's question — make them one — beside [`at_one_instance`], which asks whether they are one now, and [`may_be_at_one_instance`], whether they could be.
///
/// A key is found up to its universes, every occurrence of a polymorphic scrutinee minting an instance of its own and the key being found while they are open (`reduce`'s `key_spelling`). A hit then rests on the two instances being one: what it hands back is the arm's value for the scrutinee as the arm recorded it, and `Type u` embeds a level in a term, so two instances of one stuck call can be two values. Left unsaid, the two close wherever their own bounds put them, and where that is apart the elaborator has refined a term the certifier's key, which keeps its levels, does not answer. Committed, they close together, or, where a line below puts one over the other, the declaration is refused where its levels close.
///
/// **What the levels require is asked before anything is committed** ([`UniverseSolver::may_be_one`](crate::UniverseSolver::may_be_one)), since an equation is recorded without asking whether they still have a model. Two instances a line above has put one over the other are two calls, which reduction reads each by its own; committed and undone, they would leave a question in progress to answer no.
///
/// **A sort is part of the instance.** A stuck call reached through a definition that has closed holds every sort its instance states decided, while the key the arm records, written in the declaration still being checked, holds a metavariable for each sort nothing has yet decided: a proof written `Eq/refl()` at both is `Type` in the one and open in the other. Two spellings apart in that alone are one instance once it is solved, as two apart in an open level are, so the walk pairs sorts beside levels and the commitment solves them with the levels.
///
/// **The sorts are held first, so that a clash of two leaves the solver as it was.** A level held equal to another can be solved to it, which rewrites each constraint that names it; undoing that restores the constraints and not how many times any was rewritten, which is what a reader compares to ask whether the solver moved. Held after the levels, two sorts that clash would leave a question in progress to answer no, as if it had committed something, and a spelling filed beside the solver's state to be settled again.
///
/// It reads no family's variance: the certifier's key is the scrutinee compared with every level, so a key let through on an irrelevant one would answer a term the certifier reduces before it answers. Past a key the elaborator's conversion is asked, as the certifier's is.
///
/// A hit that holds the two at one instance writes to the solver, as a classing that joins two classes does, and a pair declined for its levels or its sorts is declined for what the solver holds of them. Either is noted as a question put to conversion is ([`Context::note_question`]): a scope rolled back past it withdraws the equations, or what kept the two apart, and with them every reduct taken meanwhile, a call left standing among them. A question asked with nothing committed that meets a hit answers no, as it does wherever answering yes would commit (`same_uncommitted`).
pub fn hold_at_one_instance(
    context: &mut Context,
    this: &Term,
    that: &Term,
) -> Result<bool, ReduceError> {
    let Some(differences) = universe_differences(context, this, that, &EveryPosition) else {
        return Ok(false);
    };
    let (compared, sorts) = match align_universe_levels(context, differences, None)? {
        Alignment::Pending {
            compared, sorts, ..
        } => (compared, sorts),
        Alignment::GroundUnequal | Alignment::Curried { .. } => {
            context.note_question();
            return Ok(false);
        }
    };
    if compared.is_empty() && sorts.is_empty() {
        // Two apart as written are one here by what the solver holds, which a rollback may withdraw.
        if this != that {
            context.note_question();
        }
        return Ok(true);
    }
    context.note_question();

    if !context
        .universes()
        .may_be_one(&compared)
        .map_err(ReduceError::Universe)?
    {
        return Ok(false);
    }

    // How many pairs a key's hit commits, per hit that commits any.
    sample!("identify::key", compared.len() + sorts.len());
    let held = context.kept_where(
        |context| {
            sorts.into_iter().all(|(this_sort, that_sort)| {
                context
                    .universes_mut()
                    .unify_qualities(this_sort, that_sort, None)
            }) && compared.into_iter().all(|(this_level, that_level)| {
                context
                    .universes_mut()
                    .add_eq(this_level, that_level, UniverseConstraintOrigin::Converted)
                    .is_ok()
            })
        },
        |held| *held,
    );

    Ok(held)
}

/// Whether two spellings are one universe instance now: apart in nothing but their levels and sorts, each level pair one as the universe solver reads it with nothing committed ([`UniverseSolver::reads_as_one`](crate::UniverseSolver::reads_as_one)) and each sort pair one as far as it is solved ([`UniverseSolver::quality`](crate::UniverseSolver::quality)). It commits nothing: the identity a frame asks of a key registered again and of a spelling an arm restates, and that two spellings of one guard ask before both are recorded, where [`hold_at_one_instance`] is a hit's and commits.
///
/// **It reads the solutions found so far and never the order between levels**, so two levels that order alone holds one, each at most the other, read as two until one is solved to the other. That keeps two entries where one would do, and never one where two are: an identity asked by holding the two one and taking it back would answer whether they could be, and a registration that committed would join levels no program asked to join.
///
/// **Their hashes up to levels and sorts are asked first**, which walks neither: an arm holds its equation against each one in force, and nearly all of them are of other terms.
pub fn at_one_instance(context: &Context, this: &Term, that: &Term) -> Result<bool, ReduceError> {
    if this.hash_up_to_universes() != that.hash_up_to_universes() {
        return Ok(false);
    }
    let Some(differences) = universe_differences(context, this, that, &EveryPosition)
        .filter(|differences| differences.sorts.is_empty())
    else {
        return Ok(false);
    };
    let Alignment::Pending { compared, .. } = align_universe_levels(context, differences, None)?
    else {
        return Ok(false);
    };
    let universes = context.universes();
    for (this_level, that_level) in &compared {
        if !universes
            .reads_as_one(this_level, that_level)
            .map_err(ReduceError::Universe)?
        {
            return Ok(false);
        }
    }

    Ok(true)
}

/// Whether two spellings could be held at one universe instance: apart in nothing but their levels and sorts, and in no pair of ground levels. It commits nothing and answers yes wherever [`hold_at_one_instance`] might: a pair of sorts, or two levels that what is required so far keeps apart, may still decline the hit. The question of a key a frame set aside, which a probe meets at instances of its own (`reduce`'s `refined_written`).
pub fn may_be_at_one_instance(
    context: &Context,
    this: &Term,
    that: &Term,
) -> Result<bool, ReduceError> {
    let Some(differences) = universe_differences(context, this, that, &EveryPosition) else {
        return Ok(false);
    };

    Ok(matches!(
        align_universe_levels(context, differences, None)?,
        Alignment::Pending { .. }
    ))
}

/// Where two spellings differ in nothing but their universes, what they differ in there, each sort read as far as it is solved: every written instance is minted a sort of its own, so two of one type spell two that are solved to one. `None` where they differ in anything else.
///
/// One walk over the pair, shared with the certifier: [`Term::level_differences`] answers whether the sides differ in nothing but levels and which level pairs they differ in, a ground `Type 0` counted as a level, and it walks the graph rather than the tree, so identifying two spellings costs what the spellings are and not what they unfold to.
///
/// `families` is the caller's reading of the vectors: conversion's, under which the pair at an irrelevant position is set apart, the structural arms', under which a curried head keeps every level, or [`EveryPosition`], under which every level is compared.
fn universe_differences(
    context: &Context,
    this: &Term,
    that: &Term,
    families: &impl Families,
) -> Option<LevelDifferences> {
    let universes = context.universes();
    let mut differences = this.level_differences(that, |_| false, families)?;
    differences.sorts.retain(|(this_sort, that_sort)| {
        universes.quality(*this_sort) != universes.quality(*that_sort)
    });

    Some(differences)
}

/// Read the level pairs two spellings differ in ([`universe_differences`]) and classify the first that decides the question, committing nothing.
///
/// Every pair is checked before any verdict that would insert, because a decline that had already inserted would not be a fall-through — which is why the commitment lives in [`identify_universe_levels`] and the walk here hands back what it *would* commit.
///
/// Every pair is the ambient declaration's to decide, a group binding no universe for a level to be read under.
///
/// A curried pair that still differs once zonked outranks a pending commitment, never a refusal: nothing can be committed for a pair whose question is still open, while two unequal ground levels at a compared position decide against the fast path whatever a curried head turns out to be.
///
/// `held`, where the caller has it, is the pairs two instances of one member of a recursion are told apart at ([`held_pairs`]): a compared pair outside it is set apart with the irrelevant ones, two instances apart there alone being one.
fn align_universe_levels(
    context: &Context,
    differences: LevelDifferences,
    held: Option<&[(Level, Level)]>,
) -> Result<Alignment, ReduceError> {
    let mut irrelevant = differences.irrelevant;
    let mut compared = Vec::new();
    for (this_level, that_level) in differences.compared {
        let unheld = held.is_some_and(|held| {
            !held
                .iter()
                .any(|pair| pair.0 == this_level && pair.1 == that_level)
        });
        let this_now = context
            .universes()
            .zonk(&this_level)
            .map_err(ReduceError::Universe)?;
        let that_now = context
            .universes()
            .zonk(&that_level)
            .map_err(ReduceError::Universe)?;
        if this_now == that_now {
            continue;
        }
        if unheld {
            irrelevant.push((this_level, that_level));
            continue;
        }
        if this_now.atoms.is_empty() && that_now.atoms.is_empty() {
            return Ok(Alignment::GroundUnequal);
        }

        // As it was written: a conflict is told by the levels an equation was asked of, which what stands for them no longer names.
        compared.push((this_level, that_level));
    }

    let mut apart = Vec::new();
    for (this_level, that_level) in differences.curried {
        let this_level = context
            .universes()
            .zonk(&this_level)
            .map_err(ReduceError::Universe)?;
        let that_level = context
            .universes()
            .zonk(&that_level)
            .map_err(ReduceError::Universe)?;
        if this_level == that_level {
            continue;
        }
        apart.push((this_level, that_level));
    }
    if !apart.is_empty() {
        return Ok(Alignment::Curried(apart));
    }

    Ok(Alignment::Pending {
        compared,
        irrelevant,
        sorts: differences.sorts,
    })
}

/// What [`align_universe_levels`] found, before anybody decides what to do about it.
enum Alignment {
    GroundUnequal,
    /// A head short of its full application is apart in levels that only its type can call a difference or none: the zonked pairs.
    Curried(Vec<(Level, Level)>),
    /// The sides differ in their universes alone: the zonked pairs a commitment would have to join, the pairs at irrelevant positions, which it may, and the sorts they differ in, where the reading pairs sorts.
    Pending {
        compared: Vec<(Level, Level)>,
        irrelevant: Vec<(Level, Level)>,
        sorts: Vec<(Quality, Quality)>,
    },
}

/// What [`identify_universe_levels`] found: the sides are one term now that their levels are committed equal; they differ in more than levels; a differing pair is two unequal ground levels, which no commitment can join; a differing pair is withheld, the question in hand committing nothing; or a differing pair sits at a curried head, which the pair's type decides, and these are the pairs left to it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Identification {
    Identified,
    Distinct,
    GroundUnequal,
    Withheld,
    Curried(Vec<(Level, Level)>),
}

/// How [`identify_universe_levels`] reads a head short of its full application that is apart in a level its vector calls irrelevant.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Curried {
    /// Left to the pair's type, nothing committed: the caller goes on to reduce the pair and to apply eta at it.
    Declined,
    /// Compared level by level: no type directs the caller, and two instances reduction leaves standing are one where every level is.
    Compared,
}

/// Binders opened locally by `sort_of` while walking a telescope, innermost last, each found by its name.
///
/// These deliberately do *not* go into the [`Context`]. `sort_of` runs on every conversion problem (through `is_prop`), and `Context::assume` bumps `mutation_stamp`, which is what validates the memoization caches — assuming here would invalidate them continuously and starve a comparison of its budget. Keeping the binders local also keeps `sort_of` observationally read-only: a label minted here is among no problem's `Binders`, so it must never reach one. It cannot, because `sort_of` returns a `Sort`.
///
/// **A binder is found by its name, and a type asked which it names by the names it holds.** A record's fields are each opened beside the ones before it, and each field's type is asked whether it names any of them: read off a list, field by field, that is the square of the fields.
///
/// **A sort read under an opened binder is kept while that binder stands.** A walk down a telescope asks the sort of what is left at each binder, and a type whose reduct is headed by a member of its own recursive family is read by descending the levels beneath it, which the [`Context`] keeps no sort of where they name a binder opened here: a spine of `k` levels would be read `k` times over. Such a sort is filed beside the innermost binder its type names, and dropped where that binder closes; and it answers only where nothing was written to the context since, as plain reduction or a judgment read it. A binder opened under a name already open forgets what was filed at the binder it shadows or within it, the only sorts whose types can name it, so every name in a remembered type stands for the binder it stood for when the sort was read.
#[derive(Debug, Clone, Default)]
pub struct Opened {
    /// Each binder at its type, innermost last, beside the position the name stood at before it where it shadows one.
    binders: Vec<(Free, Term, Option<usize>)>,
    positions: HashMap<Free, usize>,
    /// The sort read of each type that names an open binder, by the type and whether plain reduction read it.
    sorts: HashMap<Keyed<(Term, bool)>, RememberedSort>,
    /// The keys of `sorts` filed at each binder, by its position: what closing it forgets.
    filed: Vec<Vec<Keyed<(Term, bool)>>>,
}

/// A sort [`Opened`] remembers, beside the context's write stamps when it was read.
#[derive(Debug, Clone)]
struct RememberedSort {
    sort: Sort,
    stamp: WriteStamp,
}

impl Opened {
    /// How many binders are open: the mark [`Opened::truncate`] closes back to.
    pub fn len(&self) -> usize {
        self.binders.len()
    }

    /// Open `binder` at `type_`, innermost. Where it shadows an open binder, what was filed at that binder or within it is forgotten: a type naming the name now names this one.
    pub fn push(&mut self, binder: Free, type_: Term) {
        let shadowed = self.positions.insert(binder, self.binders.len());
        if let Some(position) = shadowed {
            for key in self.filed[position..]
                .iter_mut()
                .flat_map(|filed| filed.drain(..))
            {
                self.sorts.remove(&key);
            }
        }
        self.binders.push((binder, type_, shadowed));
        self.filed.push(Vec::new());
    }

    /// Close the innermost binder.
    pub fn pop(&mut self) {
        if let Some((binder, _, shadowed)) = self.binders.pop() {
            for key in self.filed.pop().into_iter().flatten() {
                self.sorts.remove(&key);
            }
            match shadowed {
                Some(position) => self.positions.insert(binder, position),
                None => self.positions.remove(&binder),
            };
        }
    }

    /// Close every binder opened past `mark`.
    pub fn truncate(&mut self, mark: usize) {
        while self.binders.len() > mark {
            self.pop();
        }
    }

    /// The type `name` was opened at, where it is open.
    pub fn type_of(&self, name: &Free) -> Option<&Term> {
        let position = *self.positions.get(name)?;

        Some(&self.binders[position].1)
    }

    /// Whether `name` is open.
    pub fn binds(&self, name: &Free) -> bool {
        self.positions.contains_key(name)
    }

    /// The position of the innermost open binder `term` names, where it names one.
    fn innermost_in(&self, term: &Term) -> Option<usize> {
        if self.binders.is_empty() || !term.has_local_free() {
            return None;
        }
        term.mentions()
            .locals()
            .filter_map(|name| self.positions.get(name).copied())
            .max()
    }

    /// The sort remembered of `type_`, read as `plain` says, where the context's write stamps are still `stamp`.
    pub fn remembered_sort(&self, type_: &Term, plain: bool, stamp: &WriteStamp) -> Option<Sort> {
        let remembered = self.sorts.get(&Keyed::new((type_.clone(), plain)))?;

        (remembered.stamp == *stamp).then(|| remembered.sort.clone())
    }

    /// Remember `type_`'s sort, read as `plain` says at the context's write stamps `stamp`, beside the innermost open binder it names. A type that names none is the context's to remember, and is not filed here.
    pub fn remember_sort(&mut self, type_: Term, plain: bool, sort: Sort, stamp: WriteStamp) {
        let Some(at) = self.innermost_in(&type_) else {
            return;
        };
        let key = Keyed::new((type_, plain));
        // An entry this replaces was filed at this binder too: while it stands, every name in its type stands for the binder it did.
        if self
            .sorts
            .insert(key.clone(), RememberedSort { sort, stamp })
            .is_none()
        {
            self.filed[at].push(key);
        }
    }

    /// Whether `term` names an open binder, read off the names it holds or the binders open, whichever are fewer.
    pub fn names_one_in(&self, term: &Term) -> bool {
        if self.binders.is_empty() || !term.has_local_free() {
            return false;
        }
        let frees = term.mentions();

        match frees.len() < self.binders.len() {
            true => frees.locals().any(|name| self.binds(name)),
            false => self
                .binders
                .iter()
                .any(|(binder, _, _)| frees.contains(binder)),
        }
    }
}

/// The binders a conversion problem is posed under, each at the type its position gave it, innermost first.
///
/// Conversion opens a binder at a fresh label and compares under it, and a lookup that meets the label reads its type here, as the certifier reads a binder it assumed. It is carried with the problem and installed nowhere. The elaborator's conversion is a worklist that parks what it cannot decide, so a problem outlives the step that opened its binders, and one retried later is retried under the binders it was posed under: no verdict follows whether a problem parked. A write to the [`Context`] would also invalidate its caches at every binder, which is why [`Opened`] is threaded too.
///
/// A label is fresh, so no binder here shadows another, or a name the context holds.
#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub struct Binders(Option<Rc<Binder>>);

#[derive(Debug, PartialEq, Eq, Hash)]
struct Binder {
    name: Free,
    type_: Term,
    outer: Binders,
}

impl Binders {
    /// These binders with `name` opened innermost at `type_`.
    pub(super) fn opening(&self, name: Free, type_: Term) -> Binders {
        Binders(Some(Rc::new(Binder {
            name,
            type_,
            outer: self.clone(),
        })))
    }

    /// These binders outward from the newest label `terms` name: what a judgment of `terms` can read of them. A label is minted after every binder it is opened inside, so each binder opened after the newest label they name is one none of them names.
    pub(super) fn named_by(&self, terms: &[&Term]) -> Binders {
        let Some(newest) = terms
            .iter()
            .filter_map(|term| Shaped::newest_local(*term))
            .max()
        else {
            return Binders::default();
        };
        let mut binders = self;
        while let Some(binder) = &binders.0
            && binder.name.index() > newest
        {
            binders = &binder.outer;
        }

        binders.clone()
    }

    /// Whether these are the very binders `other` are, one chain of openings.
    pub(super) fn same(&self, other: &Binders) -> bool {
        match (&self.0, &other.0) {
            (None, None) => true,
            (Some(this), Some(that)) => Rc::ptr_eq(this, that),
            _ => false,
        }
    }

    /// Whether `term` names one of these binders.
    pub fn names_one_in(&self, term: &Term) -> bool {
        let mut binders = self;
        while let Some(binder) = &binders.0 {
            if term.mentions_free(&binder.name) {
                return true;
            }
            binders = &binder.outer;
        }

        false
    }

    /// The type `name` was opened at, where it is one of these.
    fn type_of(&self, name: &Free) -> Option<&Term> {
        let mut binders = self;
        while let Some(binder) = &binders.0 {
            if binder.name == *name {
                return Some(&binder.type_);
            }
            binders = &binder.outer;
        }

        None
    }
}

/// Synthesize the type of a neutral (a `Var`/`Apply`/`Proj` spine over a variable or a metavariable, a stuck elimination, or an operation at a type its operands state) *without* validating its subterms. Returns `None` when the head is out of scope or the spine is not a typeable neutral — callers fall back conservatively. Built only from the same intrinsics `infer` uses (`Context::assumption`, `reduce_forced`, `Telescope::open`/`nth`), so there is no duplicated typing judgment to drift from `infer`: a head's type is forced as an application and a projection force it, so a recursive member's call it is reaches the type it unfolds to.
///
/// A variable is read off the binders a walk opened (`opened`), then the context, then the binders the problem in hand is posed under (`binders`).
pub fn synth_neutral(
    context: &mut Context,
    binders: &Binders,
    opened: &Opened,
    term: &Term,
) -> Result<Option<Term>, ReduceError> {
    match &**term {
        Subterm::Var(var) => {
            let Some(name) = var.as_free() else {
                return Ok(None);
            };
            // Locally opened binders shadow the context.
            if let Some(type_) = opened.type_of(name) {
                return Ok(Some(type_.clone()));
            }
            match context.assumption(name) {
                Some(type_) => Ok(Some(type_.clone())),
                None => Ok(binders.type_of(name).cloned()),
            }
        }
        // A declaration at the levels this reference chose: the scheme read uninstantiated and substituted at those levels.
        Subterm::Instance(Instance { name, universes }) => {
            let Some(scheme) = context.declared_type(name).cloned() else {
                return Ok(None);
            };
            instantiate_universes(&scheme, universes)
                .map(Some)
                .map_err(ReduceError::Universe)
        }

        Subterm::Apply(apply) => {
            let Some(head_type) = recurse(|| synth_neutral(context, binders, opened, &apply.head))?
            else {
                return Ok(None);
            };
            let params = apply.params().cloned().collect::<Vec<_>>();

            match &*reduce_forced(context, head_type)? {
                Subterm::FuncType(FuncType { telescope, .. })
                    if telescope.len() == params.len() =>
                {
                    let refs = params.iter().collect::<Vec<_>>();
                    Ok(Some(telescope.open(&refs)))
                }
                _ => Ok(None),
            }
        }
        // A slot read off what it is a slot of, as the certifier's lookup reads it: a written form and a slot of anything else have no type here.
        Subterm::Proj(Proj { head, field }) => {
            let Some(head_type) = recurse(|| synth_neutral(context, binders, opened, head))? else {
                return Ok(None);
            };

            match (&*reduce_forced(context, head_type)?, field) {
                (Subterm::TupleType(TupleType { telescope, .. }), Field::Tuple(_)) => {
                    Ok(telescope.field_type_from(head, field))
                }
                // A nominal structure's field types live on its declaration, instantiated at the head's universes and then at its parameters — the same two steps `elaborate_proj` takes. Concept dispatch is a projection out of a witness dictionary, so this arm is what types a method call.
                (
                    Subterm::StructType(StructType {
                        name,
                        universes,
                        params,
                    }),
                    Field::Struct(structure, _),
                ) if name == structure => {
                    if context
                        .struct_decl(name)
                        .is_none_or(|declaration| declaration.param_count() != params.len())
                    {
                        return Ok(None);
                    }
                    context
                        .struct_facet(name, universes, |at| at.field_type(params, head, field))
                        .expect("the declaration was read above")
                        .map_err(ReduceError::Universe)
                }
                _ => Ok(None),
            }
        }
        // A stuck elimination's type is its goal as written. The elimination was checked against it where it was typed, so this reads what typing established, as a variable's type is read off its binder; the certifier's lookup reads the same.
        Subterm::Match(Match { goal, .. }) => Ok(Some(goal.clone())),
        // A metavariable's type is the one it was born at, read where it stands, which no solution changes, so a neutral it heads is typed before it is solved: a method read off a witness resolution has not answered yet, whose bound is a proposition by the concept's word whichever witness arrives.
        Subterm::Metavar(metavar) => Ok(context.metavar_type_at(metavar)),
        // An operation stuck on its operands is a neutral of the type they state, which is its signature's, as typing read it.
        Subterm::Intrinsic(intrinsic) => Ok(intrinsic.stated_type()),
        _ => Ok(None),
    }
}

/// Recover the parameter types of an application from the head's function type, forced as [`synth_neutral`] forces it, opening each successive entry with the actual arguments (dependency). `None` when the head's type is unavailable or not a `FuncType` of matching arity — callers fall back to comparing arguments at `Term::type_ground()`.
pub fn apply_param_types(
    context: &mut Context,
    binders: &Binders,
    head: &Term,
    arguments: &[Argument],
) -> Result<Option<Vec<Term>>, ReduceError> {
    let Some(head_type) = synth_neutral(context, binders, &Opened::default(), head)? else {
        return Ok(None);
    };

    let telescope = match Term::unwrap_or_clone(reduce_forced(context, head_type)?) {
        Subterm::FuncType(FuncType { telescope, .. }) if telescope.len() == arguments.len() => {
            telescope
        }
        _ => return Ok(None),
    };

    let params = arguments
        .iter()
        .map(|argument| argument.term.clone())
        .collect::<Vec<_>>();
    let mut types = Vec::with_capacity(params.len());
    telescope.walk(&params, |_, _, ty| {
        types.push(ty.clone());
        Ok(())
    })?;

    Ok(Some(types))
}

/// A reader that answers for a sort its declaration may leave to a caller ([`UniverseSolver::left_to_caller`](crate::UniverseSolver::left_to_caller)), each in the direction it calls safe: what names the span its answers are counted by ([`SortReader::answering`]).
#[derive(Debug, Clone, Copy)]
pub enum SortReader {
    ConvertDrain,
    DeriveClassify,
    Directs,
    ElaborateInductMatch,
    HoldProp,
    IsProofIn,
    IsProp,
    IsProposition,
    OneInhabitant,
}

impl SortReader {
    /// Count, while a recorder listens, this reader answering for `quality` where it is a sort left to a caller: a span under the reader's name around the answer, whose slices a query of the stream counts, and which is what tells which readers meet one, and how often. It changes nothing.
    pub fn answering(self, context: &Context, quality: Quality) {
        if !context.universes().left_to_caller(quality) {
            return;
        }
        match self {
            SortReader::ConvertDrain => profile!("open_sort::convert_drain" => ()),
            SortReader::DeriveClassify => {
                profile!("open_sort::derive_classify" => ());
            }
            SortReader::Directs => profile!("open_sort::directs" => ()),
            SortReader::ElaborateInductMatch => {
                profile!("open_sort::elaborate_induct_match" => ());
            }
            SortReader::HoldProp => profile!("open_sort::hold_prop" => ()),
            SortReader::IsProofIn => profile!("open_sort::is_proof_in" => ()),
            SortReader::IsProp => profile!("open_sort::is_prop" => ()),
            SortReader::IsProposition => {
                profile!("open_sort::is_proposition" => ());
            }
            SortReader::OneInhabitant => {
                profile!("open_sort::one_inhabitant" => ());
            }
        }
    }
}
