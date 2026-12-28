//! The verdict each definition is filed with, whether it is shown to end ([`Certifier::classify`]), and which half of a program a term at a type belongs to, by what erasure deletes ([`ByValue::erased_half`]).
//!
//! Nothing is asked of a proof or a type for what it reaches. A recursion not shown to end stands for nothing in every judgment and answers a type that has a value, both held where its group is checked (`check_group`), so a proof or a type may name one, or anything that reaches one (`documentation/design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md`). What reads a verdict is what outlives the judgment: a later unit, which defines an `Unfounded` definition with no value as this walk did, and the back end, which drops a call nothing uses where the function called is `Total`.
//!
//! Decided here rather than taken from the elaborator, whose word on what terminates would otherwise decide what unfolds in every unit built on this one.
//!
//! # What is already in scope
//!
//! A compile judges only the unit's own items, so the classification of what is already in scope arrives rather than being recomputed — as the certifier's own record, filed with each unit by the walk that judged it ([`Certification`](curios_core::Certification)). Trusting it is trusting a verdict this crate already reached about those exact terms, the same structure as the rest of the archive-verdict pattern, and the record answers for every name its unit holds ([`Filed`](crate::Filed)). No [`Definition`](curios_core::Definition) carries elaboration's totality, judged or carried, so every verdict here is this crate's own.

use {
    super::{ByValue, Certifier, Error},
    curios_analysis::{Erased, arm_heads},
    curios_core::{Global, Item, Reducer, Subterm, Term, Totality},
    std::collections::BTreeSet,
};

/// What a read that misses a verdict is ([`Certifier::totality`]).
const READ: &str = "every name an item declares has a verdict once the item is classified";

/// The verdict on every name a walk reads, as it comes to know them: the environment's, then each item's as the walk settles it, filed there too (`Certifier::file_totality`).
///
/// What an environment already answers for is read rather than recomputed: a name of a unit in scope is classified as the certifier's record of that unit classifies it, asked where a judgment reaches the name, and of a unit's declarations only the judged ones are classified — the walk's own answer to which are new, the rest being the environment's own. That is what keeps a compile from re-analyzing the standard library, and from copying its classification.
///
/// **Reading the environment is load-bearing rather than an optimization.** A definition is partial where anything it is closed over is ([`Definition::closed_over`](curios_core::Definition::closed_over)), and the already-judged items are not carried inside the module, so nothing else in a walk knows that a partial definition, a parser of `/std/Json/decode`, is partial. What calls it would then be read against a set the name is absent from and filed as total, and a call of it that never returns dropped as one that would have.
///
/// **No name is read here that nothing answers for.** Every name an item or the entry mentions is read for its verdict before it is judged (`Certifier::outside`), and one with none refuses it there; an item so refused never enters the environment. So every name asked for afterwards is one the walk settled or one a unit in scope holds, and a miss is a construction bug, read as one.
impl Certifier<'_> {
    /// The verdict on `name` ([`Certifier::verdict`]), which has one by the time it is read.
    pub(crate) fn totality(&self, name: &Global) -> Totality {
        self.verdict(name).expect(READ)
    }

    /// The declarations of `mentioned`, what an item's or the entry's terms mention, that are not its `own` and are not shown to end, each read as a mention no rule may have typed is ([`Certifier::read_verdict`]). A declaration nothing answers for refuses it, as one no declaration is registered for: a rule refuses such a name where it types it, and only an arm no reduction takes, which no rule types, holds one past them. The name of a registry entry a construction heads is none of these, no verdict being asked of one ([`Term::first_declaration`]): it is held to an entry once the item is judged.
    ///
    /// Asked before the item is judged, so one it refuses never enters the environment.
    pub(crate) fn outside(
        &self,
        mentioned: &BTreeSet<Global>,
        own: &[Global],
    ) -> Result<BTreeSet<Global>, Error> {
        let mut partial = BTreeSet::new();
        for name in mentioned.iter().filter(|name| !own.contains(name)) {
            self.read_verdict(name);
            let verdict = self.verdict(name).ok_or(Error::Undeclared(*name))?;
            if !verdict.is_total() {
                partial.insert(*name);
            }
        }

        Ok(partial)
    }

    /// Record `item`, which [`Certifier::outside`] refused before it was judged, as not shown to end: every name it declares `Partial`, as a definition whose classification is unknown is. A refused walk files no record, so the verdict reaches no further than what the walk reports.
    pub(crate) fn classify_unjudged(&mut self, item: &Item) {
        for name in item.declared_names() {
            self.file_totality(&name, Totality::Partial);
        }
    }

    /// Classify a judged `item`, recording a verdict for every name it declares: what it reaches outside itself not shown to end is `outside` ([`Certifier::outside`]), and `unfounded` says whether its recursion does not descend.
    ///
    /// A former and a constructor are `Total`, each being made of an entry the walk accepted. A `foreign` is so too, a call of it being a description whatever its host does, unless its type names one outside not shown to end. A definition is `Unfounded` where the item's recursion is, a sibling reaching the loop by the name of the member it calls; `Partial` where it is closed over a name of `outside` ([`Definition::closed_over`](curios_core::Definition::closed_over)); and the item's definitions are then closed over one another. `refused` says the item's check refused it, and a proof is then closed over what it mentions, no check vouching for it.
    pub(crate) fn classify(
        &mut self,
        item: &Item,
        outside: &BTreeSet<Global>,
        unfounded: bool,
        refused: bool,
    ) {
        match item {
            Item::Nominal(_) => {
                for name in item.declared_names() {
                    self.file_totality(&name, Totality::Total);
                }
                return;
            }
            Item::Foreign(foreign) => {
                let reached = foreign.mentions().iter().any(|name| outside.contains(name));
                let verdict = match reached {
                    true => Totality::Partial,
                    false => Totality::Total,
                };
                self.file_totality(&foreign.name, verdict);
                return;
            }
            Item::Def(_) | Item::Rec(_) => {}
        }

        let definitions = item.definitions();
        let names = definitions
            .iter()
            .map(|definition| definition.name)
            .collect::<Vec<_>>();
        let mut verdicts = Vec::with_capacity(definitions.len());
        let mut siblings = Vec::with_capacity(definitions.len());
        for definition in &definitions {
            let mentioned = match refused {
                true => definition.mentions(),
                false => definition.closed_over(),
            };
            let verdict = if unfounded {
                Totality::Unfounded
            } else if mentioned.iter().any(|name| outside.contains(name)) {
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
            self.file_totality(&name, verdict);
        }
    }
}

/// Close one item's `verdicts` over `siblings`, each definition's the places among them of the definitions it is closed over: a definition closed over a partial one is `Partial`, iterated until nothing joins.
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

impl ByValue<'_, '_> {
    /// The erased half a term judged at `type_` belongs to, or `None` when erasure keeps the term.
    ///
    /// **Read off the type's sort, which is remembered** ([`ByValue::sort_of`]): a proposition known by its head is answered with nothing run, and a type met again costs what looking its sort up does.
    ///
    /// **A type known by its head to be neither is answered so too.** Declared into `Type` it is no proposition ([`ByValue::declared_into_type`]), and none of its arms a sort ([`arm_heads`]) it is no sort: a term at it is kept whichever arm it is, so what tells which is left unrun.
    pub(crate) fn erased_half(&mut self, type_: &Term) -> Result<Option<Erased>, Error> {
        // A term at a sort is a type, and erasure deletes it wholesale. This is the one question the structural test answers — what the *runtime* observes — and it is not the question [`carries_information`](crate::carries_information) asks, which is what *conversion* observes and where a type counts in full. Reading the two as one predicate would certify a closed inhabitant of `False`.
        let is_a_sort = |type_: &Term| matches!(&**type_, Subterm::Sort(_));
        if is_a_sort(type_) {
            return Ok(Some(Erased::Type));
        }
        let no_sort = arm_heads(&**self, type_).is_some_and(|heads| !heads.sort);
        if no_sort && self.declared_into_type(type_)? {
            return Ok(None);
        }
        if self.sort_of(type_)?.is_prop() {
            return Ok(Some(Erased::Proof));
        }

        Ok(is_a_sort(&self.reduce_forced(type_.clone())?).then_some(Erased::Type))
    }
}
