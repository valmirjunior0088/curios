//! Type totality and proof totality: what the erased half of a program unfolds must be total — a proof reaching, as the checkers reduce it, nothing not known to terminate, a type no recursion of its own declaration that does not descend — decided here from the module alone.
//!
//! Erasure deletes proofs and types. A proof that may not terminate therefore proves anything, and a type that may not terminate reties the negative knot strict positivity exists to forbid — so both halves carry a termination obligation that the halves the machine actually runs do not.
//!
//! # Seeded from the certifier's own typing
//!
//! `curios-elab` seeds these from a hook its elaborator fires at every check site, on the argument that a later pass can only re-derive which terms are propositions incompletely. That argument is about a *syntactic walk*, and it does not reach this crate: the certifier is itself a typechecker, and it types every term in the module. So both positions come from one record kept during its own walk — a term checked against a `Prop`-sorted type is a proof, and a term checked against a sort is a type — and the coverage is exactly the coverage of the walk that produced it.
//!
//! Deciding it here rather than believing the elaborator is the point: taking this obligation on another crate's word would make an elaborator-only analysis the single defense for a whole class of `False`.
//!
//! # What is already in scope
//!
//! A compile judges only the unit's own items, so the classification of what is already in scope arrives rather than being recomputed — as the certifier's own record, filed with each unit by the walk that judged it ([`Certification`](curios_core::Certification)). Trusting it is trusting a verdict this crate already reached about those exact terms, the same structure as the rest of the archive-verdict pattern, and the record answers for every name its unit holds ([`Filed`](crate::Filed)). No [`Definition`](curios_core::Definition) carries elaboration's totality, judged or carried, so every verdict here is this crate's own.

use {
    super::{ByValue, Certifier, Error, Globals, ItemPositions, declared_into_prop},
    curios_analysis::{
        Erased, LocalHead, arm_heads, known_inhabited, local_heads, local_root,
        obtained_from_no_value, reached_as_reduced,
    },
    curios_core::{
        Enter, Entry, Foreign, FuncType, Global, Item, Reducer, Sharing, Subterm, Term, Totality,
    },
    curios_tracing::profile,
    std::collections::{BTreeMap, BTreeSet, HashMap, HashSet},
};

/// Whether a term calls a host row that diverges — partial in itself, with no name to blame.
///
/// Post-order over the term's DAG on the shared [`Term::walk`] driver. The memo is structural and caller-owned, carried across the whole module rather than per walk — definitions share subterms heavily, and a node settled for one is settled for all.
///
/// The other way a term is partial in itself, an inline group that does not descend, is not read here: the walk notes it where it typed the group, against the definition and the positions that enclosed it, because the group is typed with the binders around it opened and a term holds it closed — the two spellings meet in no lookup.
fn calls_a_diverging_row(term: &Term, memo: &mut HashMap<Term, bool>) -> bool {
    term.walk(
        memo,
        |memo, term| match memo.get(term) {
            Some(&diverges) => Enter::Skip(diverges),
            None => Enter::Descend,
        },
        |memo, term, mut children| {
            let diverges = matches!(&**term, Subterm::Foreign(Foreign { function, .. }) if function.diverges())
                || children.any(|child| child);
            memo.insert(term.clone(), diverges);
            diverges
        },
    )
}

/// The verdict on every name a walk reads, as it comes to know them: the environment's, then each item's as the walk settles it.
///
/// What an environment already answers for is read rather than recomputed: a name of a unit in scope is classified as the certifier's record of that unit classifies it, asked where a judgment reaches the name, and of a module's items only the judged ones are classified — the walk's own answer to which are new, the rest being the environment's own. That is what keeps a compile from re-analyzing the standard library, and from copying its classification.
///
/// **Reading the environment is load-bearing rather than an optimization.** A definition is partial where anything it *mentions* is, and the already-judged items are not carried inside the module, so nothing else in a walk knows that a partial definition, a parser of `/std/Json/decode`, is partial. A user proof reaching it would then be read against a set the name is absent from and pass as total, which is exactly the identification type totality and proof totality exist to prevent.
///
/// **No name is read here that nothing answers for.** Every name an item or the entry reaches is read for its verdict before it is judged ([`Totals::outside`]), and one with none refuses it there; an item so refused never enters the environment. So every name a position names or a reduction reaches afterwards is an item's own, settled before its positions are read, one an earlier item settled, or one a unit in scope holds, and a miss is a construction bug, read as one.
pub struct Totals<'g> {
    /// The units in scope, whose records answer for their own definitions.
    scope: &'g Globals<'g>,
    /// The verdict on every name this walk has settled, `Total` among them: what it judged, what it adopted and what it took from a cabinet.
    settled: BTreeMap<Global, Totality>,
    /// Which terms call a diverging host row, carried across every item the walk classifies: definitions share subterms heavily, and a node settled for one is settled for all.
    memo: HashMap<Term, bool>,
}

/// What a read of [`Totals`] that misses a name is.
const READ: &str =
    "every name a position or a reduction reaches was read where its item reached it";

impl<'g> Totals<'g> {
    /// What `globals` holds classified, read where it stands, every unit's record answering for each name it holds, and nothing this walk has settled yet.
    pub fn seeded(globals: &'g Globals<'g>) -> Self {
        Self {
            scope: globals,
            settled: BTreeMap::new(),
            memo: HashMap::new(),
        }
    }

    /// The verdict on `name`, a name a position names or a reduction reaches ([`Totals::verdict`]), which has one by the time it is read: see [`Totals`].
    pub fn totality(&self, certifier: &Certifier, name: &Global) -> Totality {
        self.verdict(certifier, name).expect(READ)
    }

    /// Whether `name` is not known to terminate ([`Totals::totality`]).
    pub fn partial(&self, certifier: &Certifier, name: &Global) -> bool {
        !self.totality(certifier, name).is_total()
    }

    /// The verdict on `name`, as far as the walk has come: its own, the baseline's record where `certifier` reads `name` as a declaration it does not visit, or the record of the unit in scope that holds it. `None` where none of them answers for it.
    fn verdict(&self, certifier: &Certifier, name: &Global) -> Option<Totality> {
        self.settled
            .get(name)
            .copied()
            .or_else(|| certifier.passed_totality(name))
            .or_else(|| self.scope.totality(name))
    }

    /// Take `totality` for `name` on the word of an earlier walk's record: a definition whose verdict this walk adopts.
    pub fn adopt(&mut self, name: Global, totality: Totality) {
        self.settled.insert(name, totality);
    }

    /// The declarations of `mentioned`, what an item's or the entry's terms mention, that are not its `own` and are not known to terminate, each read as a mention no rule may have typed is ([`Certifier::read_verdict`]). A declaration nothing answers for refuses it, as one no declaration is registered for: a rule refuses such a name where it types it, and only an arm no reduction takes, which no rule types, holds one past them. The name of a registry entry a construction heads is none of these: the walk registers every entry first, and no verdict is asked of one ([`Term::first_declaration`]).
    ///
    /// Asked before the item is judged, so one it refuses never enters the environment (see [`Totals`]).
    pub fn outside(
        &self,
        certifier: &Certifier,
        mentioned: &BTreeSet<Global>,
        own: &[Global],
    ) -> Result<BTreeSet<Global>, Error> {
        let mut partial = BTreeSet::new();
        for name in mentioned.iter().filter(|name| !own.contains(name)) {
            certifier.read_verdict(name);
            let verdict = self
                .verdict(certifier, name)
                .ok_or(Error::Undeclared(*name))?;
            if !verdict.is_total() {
                partial.insert(*name);
            }
        }

        Ok(partial)
    }

    /// Record `item`, which [`Totals::outside`] refused before it was judged, as not known to terminate: every name it declares `Partial`, as a definition whose classification is unknown is. A refused walk files no record, so the verdict reaches no further than what the walk reports.
    pub fn refused(&mut self, item: &Item) {
        for name in item.declared_names() {
            self.settled.insert(name, Totality::Partial);
        }
    }

    /// Classify a judged `item`, recording a verdict for every name it declares: what it reaches outside itself not known to terminate is `outside` ([`Totals::outside`]), and `unfounded` says whether its recursion does not descend — its group does not, or a definition it holds encloses a group that does not, as its check found.
    ///
    /// A former and a constructor are `Total`, each being made of an entry the walk accepted. A definition is `Unfounded` where the item's recursion is, a sibling reaching the loop through the group's own spelling as readily as by its name; `Partial` where it calls a host row that diverges, the row being no recursion a checker could unfold, or mentions a name of `outside`; and the item's definitions are then closed over one another.
    pub fn classify(&mut self, item: &Item, outside: &BTreeSet<Global>, unfounded: bool) {
        if let Item::Nominal(_) = item {
            for name in item.declared_names() {
                self.settled.insert(name, Totality::Total);
            }
            return;
        }

        let definitions = item.definitions();
        let names = definitions
            .iter()
            .map(|definition| definition.name)
            .collect::<Vec<_>>();
        let mut verdicts = Vec::with_capacity(definitions.len());
        let mut siblings = Vec::with_capacity(definitions.len());
        for definition in &definitions {
            let mentioned = definition.mentions();
            let verdict = if unfounded {
                Totality::Unfounded
            } else if calls_a_diverging_row(&definition.body, &mut self.memo)
                || calls_a_diverging_row(&definition.type_, &mut self.memo)
                || mentioned.iter().any(|name| outside.contains(name))
            {
                Totality::Partial
            } else {
                Totality::Total
            };
            verdicts.push(verdict);
            siblings.push(
                (0..names.len())
                    .filter(|index| mentioned.contains(&names[*index]))
                    .collect::<Vec<_>>(),
            );
        }
        close(&mut verdicts, &siblings);

        for (name, verdict) in names.into_iter().zip(verdicts) {
            self.settled.insert(name, verdict);
        }
    }
}

/// Close one item's `verdicts` over `siblings`, each definition's the places among them of the definitions it mentions: a definition that mentions a partial one is `Partial`, iterated until nothing joins.
fn close(verdicts: &mut [Totality], siblings: &[Vec<usize>]) {
    loop {
        let mut changed = false;
        for (index, mentioned) in siblings.iter().enumerate() {
            if verdicts[index].is_total()
                && mentioned.iter().any(|other| !verdicts[*other].is_total())
            {
                verdicts[index] = Totality::Partial;
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }
}

/// What [`calls_a_diverging_row`] found of each node of the positions a walk records, carried across the whole walk and keyed by the positions' canonical nodes: a position's term is recorded where it was typed, built there, so a type recorded at every level of a nesting is a copy at each, and two copies are compared node by node at every probe that finds one.
#[derive(Default)]
pub struct PositionVerdicts {
    keys: Sharing,
    verdicts: HashMap<Term, bool>,
}

/// Type totality and proof totality over the positions one item's check recorded: each must reach nothing its obligation holds partial, and must not be partial in itself — enclose no group that does not descend, as the walk noted where it typed one, and call no host row that diverges.
///
/// A proof reaches the definitions not known to terminate that it reaches as the checkers reduce it ([`reached_as_reduced`]), read so only where it names one, and a type only `own`'s, the names of the item whose check recorded it, where one does not descend: a finished declaration whose recursion does not descend unfolds to nothing ([`define_as_stated`](crate::define_as_stated)), so a type naming it reaches nothing that loops.
pub fn check_positions(
    certifier: &mut Certifier,
    recorded: &ItemPositions,
    totals: &Totals<'_>,
    own: &[Global],
    memo: &mut PositionVerdicts,
) -> Result<(), Error> {
    profile!("check_positions");
    let partial = |certifier: &Certifier, name: &Global| totals.partial(certifier, name);
    let positions = &recorded.positions;
    for position in positions {
        let written = position
            .term
            .first_declaration(|name| match position.erased {
                Erased::Type => {
                    own.contains(name) && totals.totality(certifier, name).is_unfounded()
                }
                Erased::Proof => partial(certifier, name),
            });
        let partial_in_itself = position.encloses_partial
            || calls_a_diverging_row(&memo.keys.share(&position.term), &mut memo.verdicts);
        // A proof is read as the checkers reduce it, where it names a definition not known to terminate, and by the first it names where it is partial in itself, a group it encloses that does not descend unfolding without end, or where the budget is spent reading it.
        let reached = match (position.erased, written) {
            (Erased::Proof, Some(written)) if !partial_in_itself => {
                reached_as_reduced(certifier, &position.term, &partial).unwrap_or(Some(written))
            }
            (_, written) => written,
        };
        if let Some(reached) = reached {
            return Err(Error::NotTotal {
                erased: position.erased,
                reached: Some(reached),
            });
        }
        if partial_in_itself {
            return Err(Error::NotTotal {
                erased: position.erased,
                reached: None,
            });
        }
    }

    // A proof obtains a proposition only from a value ([`obtained_from_no_value`]), and what is no value starts at a head rooted at a local that the item's typing found a function no checker judged, or found nothing of, which the reading takes as one: a proof naming the local of such a head is read, and a proof naming none is not, since every head it applies is a value's or a law's.
    let heads = |head: &Term| recorded.heads.get(head).copied().flatten();
    let proofs = positions
        .iter()
        .filter(|position| position.erased == Erased::Proof)
        .map(|position| &position.term);
    let suspects = local_heads(proofs)
        .iter()
        .filter(|head| matches!(heads(head), Some(LocalHead::Unjudged) | None))
        .filter_map(|head| local_root(head).copied())
        .collect::<HashSet<_>>();
    if suspects.is_empty() {
        return Ok(());
    }
    for position in positions {
        if position.erased != Erased::Proof
            || !suspects
                .iter()
                .any(|suspect| position.term.mentions_free(suspect))
        {
            continue;
        }
        if let Some(found) = obtained_from_no_value(certifier, &position.term, &heads)? {
            return Err(Error::FromNoValue {
                found: Box::new(found),
            });
        }
    }

    Ok(())
}

impl ByValue<'_, '_> {
    /// What a head of type `type_` is ([`LocalHead`]): a value's head where it is no function, or a function answering a type, or data a total term is known to inhabit ([`known_inhabited`]); a law where it answers a proposition; and otherwise a function no checker judged.
    pub(crate) fn local_head(&mut self, type_: &Term) -> Result<LocalHead, Error> {
        // A type no arm of which is a function is a value's, settled before anything is run ([`arm_heads`]).
        if arm_heads(&*self, type_).is_some_and(|heads| !heads.function) {
            return Ok(LocalHead::Value);
        }
        let reduced = self.reduce_forced(type_.clone())?;
        let Subterm::FuncType(FuncType { telescope }) = &*reduced else {
            return Ok(LocalHead::Value);
        };

        self.scoped(|certifier| {
            let mut cursor = telescope.cursor();
            while let Some(Entry { domain, .. }) = cursor.entry() {
                certifier.advance_assumed(&mut cursor, &domain);
            }
            let codomain = cursor.body().expect("a cursor past every entry");
            let answered = certifier.reduce_forced(codomain.clone())?;
            if let Subterm::FuncType(_) = &*answered {
                return certifier.local_head(&answered);
            }
            Ok(match certifier.erased_half(&codomain)? {
                Some(Erased::Proof) => LocalHead::Law,
                Some(Erased::Type) => LocalHead::Value,
                None => match known_inhabited(certifier, &answered)? {
                    true => LocalHead::Value,
                    false => LocalHead::Unjudged,
                },
            })
        })
    }

    /// Whether a value of `type_` is a proof: `type_` is a proposition, or a function that ultimately answers one. It is what this certifier states a binder binds where it marks one ([`curios_core::Scope::binds_proof`]), read of the binder's type by its own rules, and never what a module arriving says of it (`certifier::stating`). A sort is neither, so a binder at a type bears no mark: conversion reads a type's reduct, and a type is evaluated before it is bound.
    pub(crate) fn bears_proof(&mut self, type_: &Term) -> Result<bool, Error> {
        if matches!(self.erased_half(type_)?, Some(Erased::Proof)) {
            return Ok(true);
        }
        let reduced = self.reduce_forced(type_.clone())?;
        let Subterm::FuncType(FuncType { telescope }) = &*reduced else {
            return Ok(false);
        };

        self.scoped(|certifier| {
            let mut cursor = telescope.cursor();
            while let Some(Entry { domain, .. }) = cursor.entry() {
                certifier.advance_assumed(&mut cursor, &domain);
            }
            let codomain = cursor.body().expect("a cursor past every entry");

            certifier.bears_proof(&codomain)
        })
    }

    /// The erased half a term judged at `type_` belongs to, or `None` when the type is relevant and the obligations have nothing to say about it.
    ///
    /// Decided where the position is recorded, while the binders its type mentions are still assumed. A failure propagates rather than reading as "unconstrained": everywhere else in this crate an exhausted budget refuses the item, and this is not the place to make a resource limit read as a pass.
    pub(crate) fn erased_half(&mut self, type_: &Term) -> Result<Option<Erased>, Error> {
        // A proposition known by its head is recorded with nothing run ([`declared_into_prop`]); no proposition is a sort, so the test below has nothing to say about it.
        if declared_into_prop(self, type_)?.is_some() {
            return Ok(Some(Erased::Proof));
        }

        let reduced = self.reduce_forced(type_.clone())?;
        // A term at a sort is a type, and erasure deletes it wholesale. This is the one question the structural test answers — what the *runtime* observes — and it is not the question [`carries_information`](crate::carries_information) asks, which is what *conversion* observes and where a type counts in full. Reading the two as one predicate would certify a closed inhabitant of `False`.
        if matches!(&*reduced, Subterm::Sort(_)) {
            return Ok(Some(Erased::Type));
        }

        Ok(self.sort_of(type_)?.is_prop().then_some(Erased::Proof))
    }
}
