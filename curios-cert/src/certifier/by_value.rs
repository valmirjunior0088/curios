//! The certifier as its readers hold it: reduction, conversion and classification each read their terms by value, every `let`-bound local unfolded, behind doors that unfold what they are handed.
//!
//! **A reading is made only here, at a door.** [`ByValue`] holds the certifier mutably borrowed, so nothing binds while it lives, and it offers no typing, no binding and no recording: the certifier's lookups by shared reference, and by name each capability a reading mutates — the budget, the memo tables, a case equation's settlement, a fresh binder opened, a bracket, plain reduction, the closed machine's runs. Its fields are this module's, and every door enters by one function, which unfolds the terms the door is handed before it makes one ([`Certifier::read_by_value`]), but the size order's, which unfolds them as a graded call reads them, a variable an arm's index inversion solved standing as written and a binder of a lambda applied on the spot read as its argument ([`Certifier::read_graded`]), or as itself in the type such a binder is written at (`reduce_written`); a bracket hands its walk the same reading. So a walk behind a door is handed only what its door unfolded, its own parts and reducts, binders it minted, and what the scope and the definitions hold, all by value but for such a variable, which reduction holds as it holds any other, and no binding can leave any of it naming a `let`-bound local while it reads.
//!
//! **A door keeps the name and the signature it had**, so typing, erasure's [`Reader`](super::Reader), the suites and the crates that call the certifier read the same functions. Where a door and its walk share a name, the walk's entry is the reading's method of that name.
//!
//! **`Reducer` is implemented on both sides of the doors, and `Driver` on the certifier's alone.** Shared reduction calls back through `Reducer`, `ClosedHost` and `IntrinsicDriver`: for a reading they trust what they are handed, which the walk that called them built from what it was handed; for the certifier `Reducer` is a door. Which applies is the receiver the shared code was handed. A shared analysis is handed the certifier wherever it starts, inside a reading too ([`ByValue::held_pairs`]), so none runs over a reading: the size order could not, a door having put its solution for each variable an arm's index inversion solved, which a graded call reads as written.
//!
//! Why the rule is held this way, and what the peers do, is the crate README's decision, *A `let` is bound for typing and read by value*.

#[cfg(any(test, feature = "test-support"))]
mod test_support;

use {
    super::{
        Again, Certifier, Converted, Error, Settled, kept_spelling, names_a_loop, proof_parts,
    },
    curios_analysis::{
        By, Driver, Erased, HeldHeads, ReadsProofs, Reducts, another_case, built_by_a_call,
        held_pairs, reduce_folded, resolved_spelling, unfold_kept_call,
    },
    curios_common::recurse,
    curios_core::{
        Advance, Applications, Build, ClosedMemo, Cost, Free, Global, GroundSort, Hearing,
        InductDecl, Intrinsic, Level, Member, Polarity, Probe, RecursionAt, ReduceError, Reducer,
        StructDecl, Subterm, Term, Universes, Variance,
    },
    curios_tracing::profile,
    std::{mem, ops::Deref, rc::Rc},
};

/// The certifier while it reads by value: what reduction, conversion and classification may ask of it, made only by the doors of this module.
pub struct ByValue<'b, 's> {
    certifier: &'b mut Certifier<'s>,
    /// Whether the reading's reduction is plain: it asks the certifier's conversion nothing ([`ByValue::plainly`]). A mode of the reading, and of nothing else, so typing, which runs over no reading, has none to be in.
    plain: bool,
}

impl<'s> Deref for ByValue<'_, 's> {
    type Target = Certifier<'s>;

    fn deref(&self) -> &Certifier<'s> {
        self.certifier
    }
}

impl<'s> Certifier<'s> {
    /// Read `terms` in a reading of this certifier, each unfolded first: the door every reading enters by but the size order's.
    fn read_by_value<const N: usize, T>(
        &mut self,
        terms: [&Term; N],
        read: impl FnOnce(&mut ByValue<'_, 's>, [Term; N]) -> T,
    ) -> T {
        let terms = terms.map(|term| self.scope.by_value(term));

        self.read_unfolded(terms, read)
    }

    /// Read `terms` as a graded call reads them ([`Certifier::graded`]): unfolded as [`Certifier::read_by_value`] unfolds them, but for a variable an arm's index inversion solved, which stands as written, so the size order reads nothing an inversion concluded, and for a binder of a lambda applied on the spot, which is read as its argument. The size order's door ([`Certifier::graded_plainly`]).
    fn read_graded<const N: usize, T>(
        &mut self,
        terms: [&Term; N],
        read: impl FnOnce(&mut ByValue<'_, 's>, [Term; N]) -> T,
    ) -> T {
        let terms = terms.map(|term| self.scope.graded(term));

        self.read_unfolded(terms, read)
    }

    /// Read `term` as a graded call reads it ([`Certifier::read_graded`]), by plain reduction and with every equation in force withheld (`ByValue::withholding`), so a guard's operand and a call's argument are read as they are written. What an arm establishes of a size reaches the size order through [`SizeContext`](curios_analysis::SizeContext) alone, as it does in the elaborator, which grades a finished body by a walk that assumes no arm's equation.
    fn graded_plainly<T>(
        &mut self,
        term: &Term,
        read: impl FnOnce(&mut ByValue<'_, 's>, Term) -> T,
    ) -> T {
        let equations = self.has_refinements();

        self.read_graded([term], |certifier, [term]| {
            certifier.under_no_equation(equations, |certifier| read(certifier, term))
        })
    }

    /// Read `terms`, which a door has unfolded, in a reading of this certifier: the one place a reading is made, which [`Certifier::read_by_value`], [`Certifier::read_graded`] and the seam's `reduce_written` alone enter.
    fn read_unfolded<const N: usize, T>(
        &mut self,
        terms: [Term; N],
        read: impl FnOnce(&mut ByValue<'_, 's>, [Term; N]) -> T,
    ) -> T {
        read(
            &mut ByValue {
                certifier: self,
                plain: false,
            },
            terms,
        )
    }

    /// Assume an arm's case equation: within the arm, `scrutinee` — as written, and as its dispatch resolves — is `value`, definitionally. Assumed inside the arm's [`Certifier::scoped`] bracket, which is what scopes it.
    ///
    /// **A door.** Both are unfolded first, so the equation is keyed by the spelling the readings inside the arm are handed, made where it is recorded.
    ///
    /// The resolved spelling is computed before the equation is pushed, so it rests only on the equations outside it, which retract no earlier than it does — the view [`ByValue::settle_refinement`] has to reconstruct by withholding, had for free here. Only a scrutinee that names a local or a loop is resolved, since any other is recorded under no spelling of its own, and only one with no head a probe presents already. The resolution is a [`Probe`], as a settlement is: a scrutinee with no value at the type level records the written spelling alone.
    pub(crate) fn refine(&mut self, scrutinee: Term, value: Term) -> Result<(), ReduceError> {
        let (scrutinee, value, resolved) =
            self.read_by_value([&scrutinee, &value], |certifier, [scrutinee, value]| {
                let recorded = scrutinee.has_local_free() || certifier.names_a_loop(&scrutinee);
                let resolved = match recorded && scrutinee.head_key().is_none() {
                    true => resolved_spelling(certifier, &scrutinee).probed()?.flatten(),
                    false => None,
                };

                Ok::<_, ReduceError>((scrutinee, value, resolved))
            })?;
        // What was read off the scope goes where the equations in force change, and an arm that records none — its scrutinee names neither a local nor a loop, a literal an outer arm substituted there among them — leaves them as they were.
        let Self {
            scope,
            globals,
            reads,
            ..
        } = self;
        let recorded = scope.refine(scrutinee, resolved, value, &|term: &Term| {
            names_a_loop(globals, reads, term)
        });
        if recorded {
            self.memos.begin_equations();
        }

        Ok(())
    }

    /// Whether the case equations in force contradict, so that no run comes where they all hold: the scrutinee of one, read with that equation alone withheld, computes to another case than the one it assumes.
    ///
    /// **No judgment asks it.** An arm whose equations contradict is checked as any other, each equation answering for its own scrutinee, so what is a type outside the arm may read as none within it. A reader of the finished term asks this where it met one ([`Reader::contradicts`](super::Reader::contradicts)).
    ///
    /// **An equation an arm set aside is read with every one in view.** Its instance is asked about in its own turn where it was recorded; where the arm's solution left its scrutinee no local none was, and what that scrutinee computes to is the answer.
    ///
    /// **The two are compared in the view the scrutinee was read in**, that equation withheld and every other in force. With it in force its own case answers what the others say, `k + 1` read as the `0` it assumes, and nothing contradicts; with the others withheld too, a part one of them computes is not read, `some(f(n))` against `some(0)` where `f(n)` is `3`.
    ///
    /// **Two values are put to each other both ways**, since [`another_case`] asks of the first alone whether it names its case: `n + 1` against `0` is no more than the second against the first.
    pub(crate) fn contradicts(&mut self) -> Result<bool, Error> {
        for (index, (scrutinee, case)) in self.scope.assumed() {
            let apart =
                self.read_by_value([&scrutinee, &case], |certifier, [scrutinee, case]| {
                    let read = |certifier: &mut ByValue| {
                        let Some(computed) = certifier.reduce_forced(scrutinee).probed()? else {
                            return Ok::<_, Error>(false);
                        };

                        Ok(another_case(certifier.certifier, &computed, &case, &[])?
                            || another_case(certifier.certifier, &case, &computed, &[])?)
                    };
                    match index {
                        Some(index) => {
                            let height = certifier.refinement_height();
                            certifier.settling(index, height, read)
                        }
                        None => read(certifier),
                    }
                })?;
            if apart {
                return Ok(true);
            }
        }

        Ok(false)
    }
}

/// Whether `this` and `that` are definitionally equal at `type_`, each read by value (`ByValue::convert`).
pub fn convert(
    certifier: &mut Certifier,
    type_: &Term,
    this: &Term,
    that: &Term,
) -> Result<bool, Error> {
    profile!("convert");
    certifier.read_by_value([type_, this, that], |certifier, [type_, this, that]| {
        certifier.convert(&type_, &this, &that)
    })
}

/// Whether `this` and `that`, each a family applied, are one instance of it, each read by value ([`ByValue::one_instance`]).
pub fn one_instance(certifier: &mut Certifier, this: &Term, that: &Term) -> Result<bool, Error> {
    certifier.read_by_value([this, that], |certifier, [this, that]| {
        certifier.one_instance(&this, &that)
    })
}

/// Classify `type_`, which the caller must already have checked to be a type, read by value ([`ByValue::sort_of`]).
pub fn sort_of(certifier: &mut Certifier, type_: &Term) -> Result<GroundSort, Error> {
    certifier.read_by_value([type_], |certifier, [type_]| certifier.sort_of(&type_))
}

/// The sort `universe` reduces to, read by value ([`ByValue::as_sort`]).
pub fn as_sort(certifier: &mut Certifier, universe: &Term) -> Result<GroundSort, Error> {
    certifier.read_by_value([universe], |certifier, [universe]| {
        certifier.as_sort(&universe)
    })
}

/// The type a lookup reads for `term` where conversion holds a literal to it, read by value ([`ByValue::looked_up`]).
pub fn looked_up(certifier: &mut Certifier, term: &Term) -> Result<Option<Term>, Error> {
    certifier.read_by_value([term], |certifier, [term]| certifier.looked_up(&term))
}

/// The type of a neutral spine, read by value ([`ByValue::synth_neutral`]).
pub fn synth_neutral(certifier: &mut Certifier, term: &Term) -> Result<Option<Term>, Error> {
    certifier.read_by_value([term], |certifier, [term]| certifier.synth_neutral(&term))
}

/// The sort of an intrinsic type former, its parts read by value ([`ByValue::sort_of_intrinsic`]).
pub fn sort_of_intrinsic(
    certifier: &mut Certifier,
    intrinsic: &Intrinsic,
) -> Result<GroundSort, Error> {
    let former = Term::intrinsic(intrinsic.clone());
    certifier.read_by_value([&former], |certifier, [former]| {
        let Subterm::Intrinsic(intrinsic) = &*former else {
            unreachable!("unfolding a former's parts leaves the former an intrinsic")
        };
        certifier.sort_of_intrinsic(intrinsic)
    })
}

/// Whether a value of this type can be distinguished from another of the same type — the question the `Prop`-field rule turns on — `type_` read by value (`ByValue::sort_of`).
///
/// Exactly one thing cannot be: a proof, because irrelevance makes any two inhabitants of a proposition interchangeable. Everything else can, **a type included**.
///
/// That a type is erased is not the criterion, and reading it as one would certify a closed inhabitant of `False`. Erasure governs what the *runtime* can observe; irrelevance is a claim about *definitional equality*, and conversion reads a type-valued position back in full. A proposition carrying `A : Type` is identified with one carrying `B`, so projecting it, which meets no elimination guard, makes `A` and `B` convertible, and transport does the rest. `crate::recheck::proposition_tests::a_derivation_through_a_type_carrying_proposition_is_refused` holds the same derivation shut where the type is taken out by a match, which the large-elimination guard refuses by asking whether an index pins the payload; `erased_half` asks the runtime question and is where the structural `Type(_) | Prop` test legitimately belongs.
///
/// **Its denial is what this certifier states of a binder** ([`curios_core::Scope::binds_proof`]) and of a member of a declared group ([`curios_core::Definition::proof`]), read of its type by its own rules, and never what a module arriving says of it (`certifier::stating`). A function into a proposition is a proposition, so the sort says it of a function's type as of any other. A type is no proof, so a binder at a sort bears no mark: conversion reads a type's reduct, and a type is evaluated before it is bound.
///
/// Public for one reason: `curios-elab` writes this rule a second time as `is_prop`, and a compile cannot observe the two disagreeing — the elaborator refuses such a declaration before the certifier is asked — so the two are compared directly by `curios-elab`'s `typing::tests::both_checkers_decide_non_informativeness_alike`, which needs to name this one. It answers a question about a type and admits nothing on its own, so exporting it widens what the trusted base can be *asked* without widening what it can be told.
pub fn carries_information(certifier: &mut Certifier, type_: &Term) -> Result<bool, Error> {
    Ok(!sort_of(certifier, type_)?.is_prop())
}

/// The erased half a term judged at `type_` belongs to, `type_` read by value ([`ByValue::erased_half`]): what erasure's [`Reader::erased`](super::Reader::erased) asks.
pub fn erased_half(certifier: &mut Certifier, type_: &Term) -> Result<Option<Erased>, Error> {
    certifier.read_by_value([type_], |certifier, [type_]| certifier.erased_half(&type_))
}

/// The doors to reduction, for typing and for a shared analysis typing started: each term read by value, then reduced in a reading, by [`ByValue`]'s `Reducer`.
impl Reducer for Certifier<'_> {
    fn member(&self, name: &Global, universes: &Universes) -> Option<Member> {
        self.member_at(name, universes)
    }

    fn unfold_kept(&mut self, term: Term) -> Result<Term, ReduceError> {
        self.read_by_value([&term], |certifier, [term]| {
            unfold_kept_call(certifier, term)
        })
    }

    fn reduce(&mut self, term: Term) -> Result<Term, ReduceError> {
        self.read_by_value([&term], |certifier, [term]| certifier.reduce(term))
    }

    fn reduce_forced(&mut self, term: Term) -> Result<Term, ReduceError> {
        self.read_by_value([&term], |certifier, [term]| certifier.reduce_forced(term))
    }

    fn spend(&mut self, cost: Cost) -> Result<(), ReduceError> {
        Certifier::spend(self, cost)
    }

    fn fresh_binder(&mut self, hint: Option<&str>) -> Free {
        self.fresh(hint)
    }

    fn hearing(&self) -> Option<Rc<Hearing>> {
        self.hearing
            .as_ref()
            .filter(|hearing| hearing.is_open())
            .cloned()
    }

    fn equations_in_force(&self) -> bool {
        self.has_refinements()
    }
}

impl ByValue<'_, '_> {
    /// Run `walk` with every binder it opened and every case equation it assumed closed again afterwards, over this reading, as [`Certifier::scoped`] runs a judgment.
    pub(crate) fn scoped<T>(&mut self, walk: impl FnOnce(&mut Self) -> T) -> T {
        let bracket = self.certifier.open_bracket();
        let outcome = walk(self);
        self.certifier.close_bracket(bracket);

        outcome
    }

    /// Run `read` with reduction plain: it asks the certifier's conversion nothing, at a missed equation or at a one-arm match of a proposition.
    ///
    /// **Two readers need it.** A question reduction puts to conversion is answered by plain reduction: conversion reduces, and left to ask again, a term that reaches itself through an unfolding would be asked about without end, so a question is a comparison the budget bounds, of the two terms and then of their types, over the reduction that stood before reduction asked anything. And a shared analysis reads a term by it (`Driver::force`): conversion's proof irrelevance is sound because acceptance waits on totality, which must therefore read terms on no verdict of conversion's.
    ///
    /// **Each of the two reductions keeps its own answers.** The reduct of a term of the scope's is remembered by the reduction that took it, and so are a sort and a comparison's verdict, which are read through reducts (`Memos`); an equation's reduced spelling is settled once for each. So what plain reduction made of a term never answers for a judgment's, nor the other way, and no answer depends on which of the two asked first.
    ///
    /// **Nothing is typed under it.** The mode is the reading's, and a reading offers no typing, so the types and the checks the certifier remembers, and the erased halves it classifies positions by, are a judgment's alone, and none is filed twice.
    pub(crate) fn plainly<T>(&mut self, read: impl FnOnce(&mut Self) -> T) -> T {
        let outer = mem::replace(&mut self.plain, true);
        let answer = read(self);
        self.plain = outer;

        answer
    }

    /// Run `read` by plain reduction with every equation in force withheld, `equations` saying whether any is.
    fn under_no_equation<T>(&mut self, equations: bool, read: impl FnOnce(&mut Self) -> T) -> T {
        match equations {
            true => self.withholding(0, |certifier| certifier.plainly(read)),
            false => self.plainly(read),
        }
    }

    /// Whether this reading's reduction is plain ([`ByValue::plainly`]).
    pub(crate) fn plain(&self) -> bool {
        self.plain
    }

    /// Run `read` with the equation at `index` and every equation inside it withheld: the view an equation's own spelling is settled in and asked about ([`ByValue::settling`]), and, from the first, the view a filter reads a form in with no equation in force.
    ///
    /// Withholding equations is a change to the set in force, and so is restoring them: what was read off the scope under the equations in force is set aside while `read` runs and handed back where they are restored, and what `read` read under the narrowed ones goes (`Memos::set_aside`). Withholding is `Scope::hide_refinements_from`'s to justify.
    pub(crate) fn withholding<T>(&mut self, index: usize, read: impl FnOnce(&mut Self) -> T) -> T {
        let outer = self.certifier.scope.hide_refinements_from(index);
        let aside = self.certifier.memos.set_aside(self.plain);
        let outcome = read(self);
        self.certifier.scope.show_refinements(outer);
        self.certifier.memos.hand_back(aside);

        outcome
    }

    /// Run `read` in the view the spelling of the equation at `index` is settled in at `height` ([`ByValue::settle_refinement`]) and asked about (`ByValue::asked_scrutinee`): up to its own height, that equation and every equation inside it withheld ([`ByValue::withholding`]); past it, that equation alone among those before `height`, and every equation from `height` inwards (`Scope::mask_refinement`). What was read off the scope is set aside and handed back as [`ByValue::withholding`] does it.
    pub(crate) fn settling<T>(
        &mut self,
        index: usize,
        height: usize,
        read: impl FnOnce(&mut Self) -> T,
    ) -> T {
        if height <= index + 1 {
            return self.withholding(index, read);
        }
        let outer = self.certifier.scope.mask_refinement(height, index);
        let aside = self.certifier.memos.set_aside(self.plain);
        let outcome = read(self);
        self.certifier.scope.show_refinements(outer);
        self.certifier.memos.hand_back(aside);

        outcome
    }

    /// Run `read` in the view [`ByValue::settling`] gives, the equations that speak of a loop withheld besides (`Scope::withhold_loops`).
    pub(crate) fn settling_without_loops<T>(
        &mut self,
        index: usize,
        height: usize,
        read: impl FnOnce(&mut Self) -> T,
    ) -> T {
        self.settling(index, height, |certifier| {
            certifier.certifier.scope.withhold_loops();
            read(certifier)
        })
    }

    /// The height the view in force reads a reduced spelling at (`Scope::height`).
    pub(crate) fn refinement_height(&self) -> usize {
        self.certifier.scope.height()
    }

    /// Settle the reduced spelling of the equation at `index` at the height in view (`Scope::height`), in the view [`ByValue::settling`] gives it. Its own spelling is `key` reduced; past its own height, its spelling is its own reduced on, its own settled first where no probe has asked for it.
    ///
    /// **The whole of what the two-tier key defers.** Recording an equation costs nothing; this is where the reduction happens — its key's at most once per equation, and only because a probe presented a term the written spelling did not answer.
    ///
    /// **Settled again from its own spelling, never from its key.** Its own spelling is what the key reduces to with nothing of the arms inside in view, so reducing it on with them in view is the key's settlement there, and where their equations answer no stuck part of it, one walk of a term already stuck. From the key, a proof would unfold every guard again at every arm inside it. **And kept, not reduced, one height up from a spelling again the height moves nothing of** ([`kept_spelling`]): a match settles each equation above its arms once past its own spelling, and again only where an arm's equation reaches it.
    ///
    /// An error settles the equation as having no reduced spelling at that height, so the attempt is paid once rather than repeated at every later probe; the settlement is a [`Probe`], so exhaustion settles it the same way and propagates besides.
    pub(crate) fn settle_refinement(&mut self, index: usize, key: Term) -> Result<(), ReduceError> {
        let height = self.certifier.scope.height();
        match height <= index + 1 {
            true => self.settle_own(index, key),
            false => self.settle_again(index, key, height),
        }
    }

    /// Settle the spelling of the equation at `index` at `height`, past its own: kept from the spelling one height down where the height moves nothing of it ([`kept_spelling`]), and otherwise its own spelling reduced on in the view of `height`, recording what that reduction puts to the equations.
    pub(crate) fn settle_again(
        &mut self,
        index: usize,
        key: Term,
        height: usize,
    ) -> Result<(), ReduceError> {
        recurse(|| {
            // What the test for keeping asks is no step of a settlement it is paid for inside, so it is recorded apart, as a settlement again records its own.
            self.certifier.scope.begin_probes();
            let kept = kept_spelling(self, index, height);
            self.certifier.scope.end_probes();
            if let Some(kept) = kept? {
                self.certifier
                    .scope
                    .settle_again(index, height, self.plain, kept);
                return Ok(());
            }
            if self.certifier.scope.own_reduct(index, self.plain).is_none() {
                self.settle_own(index, key)?;
            }
            let Some(Some(own)) = self.certifier.scope.own_reduct(index, self.plain) else {
                // Its own spelling refused, so there is nothing to reduce on from, and its spelling again refuses with it.
                let unchanged = self.spelled_below(index, height) == Some(None);
                self.certifier.scope.settle_again(
                    index,
                    height,
                    self.plain,
                    Again {
                        reduct: None,
                        probes: Rc::default(),
                        unchanged,
                    },
                );
                return Ok(());
            };
            profile!("whnf::settle");
            self.certifier.scope.begin_probes();
            let reduct = self.settling(index, height, |certifier| certifier.key_reduct(own));
            let probes = Rc::new(self.certifier.scope.end_probes());
            let (settled, outcome) = match reduct.probed() {
                Ok(settled) => (settled, Ok(())),
                Err(spent) => (None, Err(spent)),
            };
            let unchanged = self.spelled_below(index, height) == Some(settled.as_ref());
            self.certifier.scope.settle_again(
                index,
                height,
                self.plain,
                Again {
                    reduct: settled,
                    probes,
                    unchanged,
                },
            );

            outcome
        })
    }

    /// The spelling of the equation at `index` one height below `height`, past its own: its own spelling where that height is its own, and what was settled or kept there otherwise. `None` where no probe has asked for it there.
    fn spelled_below(&self, index: usize, height: usize) -> Option<Option<&Term>> {
        let below = height - 1;
        match below <= index + 1 {
            true => self.certifier.scope.own_spelling(index, self.plain),
            false => self
                .certifier
                .scope
                .again(index, below, self.plain)
                .map(|again| again.reduct.as_ref()),
        }
    }

    /// Settle the own spelling of the equation at `index`: `key` reduced with that equation and every equation inside it withheld. What it asks of the equations is recorded for no spelling again, which records its own, so a settlement again that pays for this one reads none of it.
    fn settle_own(&mut self, index: usize, key: Term) -> Result<(), ReduceError> {
        profile!("whnf::settle");
        self.certifier.scope.begin_probes();
        let reduct = self.settling(index, index, |certifier| certifier.key_reduct(key));
        self.certifier.scope.end_probes();

        let (settled, outcome) = match reduct.probed() {
            Ok(settled) => (settled, Ok(())),
            Err(spent) => (None, Err(spent)),
        };
        self.certifier.scope.settle_own(index, self.plain, settled);

        outcome
    }

    /// Record that the settlement in progress asked about `term` as it stands, where one records and an equation is in force for it to have met (`Scope::record_written`).
    pub(crate) fn record_written(&mut self, term: &Term) {
        if self.certifier.scope.has_refinements() {
            self.certifier.scope.record_written(term);
        }
    }

    /// Record that the settlement in progress put the stuck form `canonical` to the reduced spellings, its scan having read the equations at `read` (`Scope::record_stuck`).
    pub(crate) fn record_stuck(&mut self, canonical: &Term, read: &[usize]) {
        self.certifier.scope.record_stuck(canonical, read);
    }

    /// The equations among `admitted` whose reduced spelling this reading's reduction has asked for at the height in view (`Scope::asked_among`).
    pub(crate) fn asked_among(&self, admitted: &[usize]) -> Vec<usize> {
        self.certifier.scope.asked_among(admitted, self.plain)
    }

    /// The equations in force a stuck form may be put to, as their positions and keys (`Scope::keys_in_force`).
    pub(crate) fn keys_in_force(&self) -> Vec<(usize, Term)> {
        self.certifier.scope.keys_in_force()
    }

    /// The equation at `index` as this reading's reduction settled it at the height in view (`Scope::settled_refinement`).
    pub(crate) fn settled_refinement(&self, index: usize) -> Option<Option<Settled>> {
        self.certifier.scope.settled_refinement(index, self.plain)
    }

    /// The remembered weak-head reduct of `term` this reading's reduction took, per entry point, handed back for nothing.
    ///
    /// The one hit that cannot fail, because it spends no steps and mints no identity: the certifier did not perform this computation, and charging it what a memo-free evaluator would have spent, in units or in identities, would run a judgment out on work nobody did. `Spend`'s module documentation and `Memos` state the two halves of why that is safe.
    pub(crate) fn whnf_hit(&self, term: &Term, forced: bool) -> Option<Term> {
        let of_the_scope = self.certifier.of_the_scope(term);
        self.certifier
            .memos
            .whnf(term, forced, self.plain, of_the_scope)
    }

    /// The remembered sort of `type_`, read by this reading's reduction, with nothing spent and nothing minted, as every hit is. A local-free type's, read with no case equation in force, is the declaration's; one read off the scope, for a type naming a local or under an equation, is taken only while the binders it was read under stand.
    pub(crate) fn sort_hit(&self, type_: &Term) -> Option<GroundSort> {
        self.certifier.standing(self.certifier.memos.sort(
            type_,
            self.certifier.has_refinements(),
            self.plain,
        ))
    }

    /// The remembered verdict of comparing `this` with `that` by `by`, by this reading's reduction, under the lives a typing has, with the pairs of heads its derivation unfolded. Only a verdict reached with no pair of heads left apart is ever filed, so it is the verdict wherever none of those pairs is being unfolded.
    pub(crate) fn convert_hit(&self, by: &By, this: &Term, that: &Term) -> Option<Converted> {
        self.certifier.standing(self.certifier.memos.converted(
            by,
            this,
            that,
            self.certifier.has_refinements(),
            self.plain,
        ))
    }

    /// The binders `term` names that are themselves proofs: opened at a proposition, so conversion reads them nowhere, and a stuck form naming one the key of an equation does not may still be that key's term (`curios_analysis::could_answer`).
    ///
    /// **Each binder is asked by the sort of its type**, where a stuck form naming it reaches the equations in force. The sort is remembered as every sort is, for as long as what it was read under stands ([`ByValue::sort_hit`]), and the answer with no binder: a type may be a proposition in one arm and data in the next. It is asked by plain reduction, which no question interrupts, and counted not a proof while it is being asked, so a type whose classification comes back to its own binder ends there, toward refusal: that stands for the asking alone and is taken back however the question ends. One no sort is read of is not known to be a proof here.
    pub(crate) fn proofs_named(&mut self, term: &Term) -> Result<Vec<Free>, ReduceError> {
        let mut proofs = Vec::new();
        for name in term.mentions().locals() {
            if self.certifier.scope.is_asked(name) {
                continue;
            }
            let Some(type_) = self.certifier.scope.local_type(name).cloned() else {
                continue;
            };
            self.certifier.scope.ask(name, true);
            let sort = self.plainly(|certifier| certifier.sort_of(&type_));
            self.certifier.scope.ask(name, false);
            if sort.probed_refusal()?.is_some_and(|sort| sort.is_prop()) {
                proofs.push(*name);
            }
        }
        Ok(proofs)
    }

    /// Charge `cost` to the budget ([`Certifier::spend`]).
    pub(crate) fn spend(&mut self, cost: Cost) -> Result<(), ReduceError> {
        self.certifier.spend(cost)
    }

    /// Enter one more level of a walk's depth ([`Certifier::enter_level`]).
    pub(crate) fn enter_level(&mut self) -> Result<(), ReduceError> {
        self.certifier.enter_level()
    }

    /// Leave the level [`ByValue::enter_level`] entered.
    pub(crate) fn leave_level(&mut self) {
        self.certifier.leave_level();
    }

    /// Open a binder that stands for nothing at `type_` ([`Certifier::assume`]): a reading opens only binders it minted.
    pub(crate) fn assume(&mut self, name: &Free, type_: &Term) {
        self.certifier.assume(name, type_);
    }

    /// Step `walk` past its next binder, minted and opened at `domain` ([`Certifier::advance_assumed`]).
    pub(crate) fn advance_assumed(&mut self, walk: &mut impl Advance, domain: &Term) -> Free {
        self.certifier.advance_assumed(walk, domain)
    }

    /// Remember a `term`'s weak-head reduct, which [`ByValue::whnf_hit`] hands back.
    ///
    /// **Stored for nothing.** `Memos::begin_declaration` clears the table exactly where `Spend::restore_budget` fires, and every node it holds was built under that budget, which charges a construction what it builds — so the budget that built an entry is its bound. Charging it besides, against a compilation-wide allowance at the tree footprint of key and reduct, would bill entries that die with the declaration, and bill them by their trees where a reduct is a graph whose tree has `2^n` nodes.
    pub(crate) fn whnf_store(&mut self, term: Term, forced: bool, reduct: Term) {
        let of_the_scope = self.certifier.of_the_scope(&term);
        self.certifier
            .memos
            .store_whnf(term, forced, self.plain, of_the_scope, reduct);
    }

    /// Remember `type_`'s sort, beside the binders it rests on ([`Scope::sort_prefix`](super::scope::Scope::sort_prefix)).
    pub(crate) fn sort_store(&mut self, type_: Term, sort: GroundSort) {
        let plain = self.plain;
        let certifier = &mut *self.certifier;
        let prefix = certifier.scope.sort_prefix(&type_);
        certifier.memos.store_sort(
            type_,
            certifier.scope.has_refinements(),
            plain,
            prefix,
            sort,
        );
    }

    /// Remember the verdict of comparing `this` with `that` by `by`, with the pairs of heads its derivation unfolded.
    pub(crate) fn convert_store(
        &mut self,
        by: &By,
        this: &Term,
        that: &Term,
        converted: Converted,
    ) {
        let plain = self.plain;
        let certifier = &mut *self.certifier;
        certifier.memos.store_converted(
            (by.clone(), this.clone(), that.clone()),
            certifier.scope.has_refinements(),
            plain,
            certifier.scope.prefix(),
            converted,
        );
    }

    /// The closed machine's memo, which lives the declaration as the reducts of its terms do.
    pub(crate) fn closed_memo_mut(&mut self) -> &mut ClosedMemo {
        self.certifier.memos.closed()
    }

    /// Begin a run of the closed machine (`Memos::begin_closed_run`).
    pub(crate) fn begin_closed_run(&mut self) -> Option<ClosedMemo> {
        self.certifier.memos.begin_closed_run()
    }

    /// End the run [`ByValue::begin_closed_run`] began (`Memos::end_closed_run`).
    pub(crate) fn end_closed_run(&mut self, outer: Option<ClosedMemo>) {
        self.certifier.memos.end_closed_run(outer);
    }

    /// The level pairs two instances of one member of a recursion are told apart at ([`held_pairs`]), asked of the certifier: a shared analysis reads by a door wherever it started, and one finds a reading's terms unfolded already.
    pub(crate) fn held_pairs(&mut self, this: &Term, that: &Term) -> Option<Vec<(Level, Level)>> {
        held_pairs(self.certifier, this, that)
    }
}

/// Which parts of a stuck form the certifier's conversion reads nowhere (`proof_parts`), for the filter in front of an arm's equation. A refusal that is no exhaustion of the budget is that no part is known to be a proof.
impl ReadsProofs for ByValue<'_, '_> {
    fn proof_parts(&mut self, term: &Term) -> Result<Vec<usize>, ReduceError> {
        Ok(proof_parts(self, term)
            .probed_refusal()?
            .unwrap_or_default())
    }

    fn built_by_a_call(&self, term: &Term) -> Option<Term> {
        built_by_a_call(&**self, term)
    }

    fn names_a_loop(&self, term: &Term) -> bool {
        Certifier::names_a_loop(self, term)
    }
}

/// The certifier's side of the shared-analysis seam: its reduction a door ([`ByValue`]).
impl Driver for Certifier<'_> {
    fn member(&self, name: &Global, universes: &Universes) -> Option<Member> {
        self.member_at(name, universes)
    }

    type Error = Error;

    /// Plain reduction, as the seam asks: a shared analysis borrows no opinion of the certifier's conversion through the term it reads. A door, so the term is read by value, in a reading whose reduction is plain.
    fn force(&mut self, term: &Term) -> Result<Term, Self::Error> {
        Ok(self.read_by_value([term], |certifier, [term]| {
            certifier.plainly(|certifier| {
                let forced = certifier.reduce_forced(term)?;
                unfold_kept_call(certifier, forced)
            })
        })?)
    }

    fn force_graded(&mut self, term: &Term) -> Result<Term, Self::Error> {
        Ok(self.graded_plainly(term, |certifier, term| {
            let forced = certifier.reduce_forced(term)?;
            unfold_kept_call(certifier, forced)
        })?)
    }

    fn reduce_graded(&mut self, term: &Term, reducts: &mut Reducts) -> Result<Term, Self::Error> {
        Ok(self.graded_plainly(term, |certifier, term| {
            reduce_folded(certifier, reducts, term)
        })?)
    }

    /// As it is written (the scope's `written`): the size order reads nothing an inversion concluded, of a type as of an argument.
    fn reduce_written(&mut self, type_: &Term, reducts: &mut Reducts) -> Result<Term, Self::Error> {
        let equations = self.has_refinements();

        let type_ = self.scope.written(type_);

        Ok(self.read_unfolded([type_], |certifier, [type_]| {
            certifier.under_no_equation(equations, |certifier| {
                reduce_folded(certifier, reducts, type_)
            })
        })?)
    }

    fn assumption(&self, name: &Free) -> Option<&Term> {
        self.local_type(name)
    }

    fn is_local(&self, name: &Free) -> bool {
        self.local_type(name).is_some()
    }

    fn fresh(&mut self, hint: Option<&str>) -> Free {
        Certifier::fresh(self, hint)
    }

    /// None: what the certifier hands a shared analysis it reads by value already — a door unfolded it, or the scope holds it so — but for a graded call's arguments, whose variables an arm's index inversion solved the size order reads as written (`Certifier::graded`).
    fn unfold(&self, _: &Free) -> Option<&Term> {
        None
    }

    fn body(&self, name: &Global) -> Option<&Term> {
        Certifier::body(self, name)
    }

    fn induct_decl(&self, name: &Global) -> Option<&InductDecl> {
        Certifier::induct_decl(self, name)
    }

    fn struct_decl(&self, name: &Global) -> Option<&StructDecl> {
        Certifier::struct_decl(self, name)
    }

    fn polarity(&self, name: &Global, index: usize) -> Polarity {
        Certifier::polarity(self, name, index)
    }

    /// Whether a walk filed the family's vector: a family stored after the one judged has filed none, and the walk has not declared it yet. A family whose own positivity this walk refused filed none either, and its read is refused ([`Error::ReadsRefused`]): read at the answer a family not yet judged gets, its reader would be called not positive for the refusal of another.
    fn judged(&self, name: &Global) -> Result<bool, Self::Error> {
        match Certifier::positivity_refused(self, name) {
            true => Err(Error::ReadsRefused { family: *name }),
            false => Ok(Certifier::judged(self, name)),
        }
    }

    fn variance(&self, name: &Global, index: usize) -> Variance {
        Certifier::variance(self, name, index)
    }

    fn applications(&self, name: &Global) -> Option<Applications> {
        Certifier::applications(self, name)
    }

    /// The case equations of the arms in force, each keyed by value where it was recorded (`Certifier::refine`) and restated under an arm's solution (`Scope::restate`), so none names a `let`-bound local.
    fn refined(&self) -> Vec<(Term, Term)> {
        self.scope.refined()
    }

    fn universe_floor(&self) -> usize {
        self.universe_parameters
    }

    fn of_the_scope(&self, term: &Term) -> bool {
        Certifier::of_the_scope(self, term)
    }

    /// A climb this declaration made of the group, filed as the reduct of a term of the declaration's is (`Memos`).
    fn held_kept(&self, recursion: &RecursionAt) -> Option<HeldHeads> {
        self.memos.held(recursion)
    }

    fn keep_held(&mut self, recursion: RecursionAt, held: HeldHeads) {
        self.memos.store_held(recursion, held);
    }
}
