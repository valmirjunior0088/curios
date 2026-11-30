//! Definitional equality: whether two terms are interchangeable at a type.
//!
//! Conversion is the rule that decides which programs typecheck, so it is the most consequential thing in this crate. It is *type-directed*: the type drives eta-expansion and it is what makes proof irrelevance possible, so every goal carries what its two sides are compared by (`By`): the type both have, a lookup of it where their position states none, or their structure alone.
//!
//! The rules, in the order they are tried:
//!
//! 1. **Proof irrelevance.** A goal at a `Prop`-sorted type is discharged without looking at either side. Any two inhabitants of a proposition are definitionally equal, which is what lets erasure drop them wholesale. 2. **One definition's spines.** Two applications of one definition are compared argument by argument before either is unfolded; agreeing spines decide the goal and disagreeing ones decide nothing. 3. **Two groups as binders.** The same member of two recursive groups is one where the groups are: member for member their types and their bodies convert under one shared set of binders, with no member unfolded. 4. **Eta.** At a function type both sides are applied to fresh binders and compared at the codomain; at a Σ type and at a struct this certifier has judged both are projected and compared componentwise, so at the empty Σ nothing is left to compare and any two inhabitants convert. So `f` and `(x) => f(x)` convert, and so do `p` and `(p.0, p.1)`, without either side having to be in that shape. A struct not yet judged, met inside its own declaration, has no eta by its type — its literal opens one — so between two neutrals at one the goal is decided where the struct has one inhabitant by its shape (`one_inhabitant`). A verdict read off a shape a substitution made is as true as the substitution: what keeps one past an arm keeps it only while what it read stands (`Memos`, `Scope::restate`). 5. **Structure.** Both sides are reduced to weak-head normal form and their heads compared, recursing on the children. 6. **One unfolding.** Two folded calls structure leaves apart are opened one definitional step, both of them, and compared again, once for their two heads on a path.
//!
//! # Termination, and the pair unfolded once
//!
//! Two folded recursive calls can unfold forever without ever disagreeing. Conversion assumes nothing of them: no goal is taken as held for having been met before (`documentation/design/soundness/conversion-recurrence.md`). Three rules decide two recursive heads, and what they do not hold is apart. Two instances of one group are their levels (`rec_instances`). The same member of two groups is the two groups compared as binders, which unfolds nothing (`two_groups`). And a pair of heads is unfolded against itself once: the same two met again inside that unfolding are apart (`Pairs::unfold`). Each round of such a chain opens a binder no round has met, and a second unfolding decides nothing the first did not, so withholding it refuses only what an induction would hold. `curios-elab`'s conversion decides two recursive heads by the same three rules in the same order.
//!
//! # What is remembered
//!
//! A goal decided with no pair of heads left apart is a fact of every path that unfolds none of the pairs its derivation unfolded, and its verdict is kept, with those pairs, for as long as what it read of the scope stands (`Memos`): two terms that are equal graphs built apart reach each pair of their nodes along every path, and remembered by pair each is compared once. Inside the unfolding of a pair it unfolded, a derivation would meet that pair apart, so the verdict answers there no more than it answers a goal it was not reached for. A refusal that left a pair of heads apart inside its own unfolding is not kept, the pair being one, perhaps, where it is met outside it. `Pairs::apart` counts them, and a verdict is filed only where the count stood still across it. The sets are plain, with no closure taken over accepted pairs, for the reason Lean's kernel gives for its own: a closure's result would depend on the order goals were met in.
//!
//! # Where a child has no type of its own, and why refusing is the safe direction
//!
//! Some child positions are handed no type, and are told from two types, which are compared at a sort and ask no lookup (`two_types`). What an application or a projection takes apart, a head, is compared by its structure alone (`by_structure`): no type is asked of it, since where its type is a proposition or has one inhabitant so has the type of what is eliminated from it, which decided the goal before its head was reached. A value — a stuck elimination's scrutinee and its arms' bodies, and a body or a component of a pair compared at none — is compared by a lookup (`by_lookup`), as is one at a type still stuck once forced, and nothing a type directs is forfeited there. A lookup types every side but a literal of a function, a record or a struct — a neutral by its head, a stuck elimination by its goal, an operation by its signature, a local group by its stuck tail, a constructor's value by its declaration (`looked_up`) — and where the two types are one that directs a comparison, the pair is compared at it (`own_type`). A literal against a side a lookup types is compared at that side's type where it is the literal's own, and is apart from it otherwise; against a side none types, its eta is taken by its shape (`function_eta`, `tuple_eta`, `struct_eta`); and two literals are compared by their parts. What only an arm's case equation makes equal is apart there, conversion assuming none. And a binder an arm opens is opened at the type its position gives it, read off the scrutinee's looked-up type (`compare_cases`), so a lookup under it reads what the elimination's typing read. The stand-in `Type` is what such a binder keeps where no lookup types the scrutinee, which no checked term reaches and which can only refuse. Everything else is typed. An application spine's arguments compare at the telescope its head carries — a variable, a universe instance of one, a `rec` group or a projection of one, a stuck elimination or an operation, and an application or a record projection of one, each read by `synth_neutral` as a lookup rather than an inference (`compare_arguments`). An inductive type-former's arguments compare at the declaration's own index telescope (`induct_type_args`), which is what lets a family indexed by two proofs of a `P : Prop`, `Same(@P)(p, q)`, convert with `Same(@P)(p, p)`; a struct type's, a struct literal's and a constructor's parameters at the declaration's outer telescope (`params_at`); and a struct literal's fields and a constructor's payload at the declaration's telescope (`compare_fields_at`), which is what lets a proof field discharge without being read, so two `Str`s built from different proofs of the same bytes are one value. Two applications of one definition are compared by their spines *before* either is unfolded and ahead of eta by the goal's type, as the elaborator compares them (`one_definition_by_its_spines`), which keeps the two calls folded: unfolded first a proof argument lands in a stuck scrutinee, where the type a lookup gives it is what equates it, and after eta the pair is no application of the definition at its head. A nominal node, a type or a value of it, compares its levels where its family is invariant in them and at nothing where it is irrelevant (`Certifier::instances_eq`). Two instances of one `rec` group are decided by their levels under the item's hypotheses (`rec_instances`), every one of them, the equation a definition's instance takes, and the same member of two groups is decided by the groups compared as binders, before either is unfolded (`two_groups`).
//!
//! Where a lookup gives no type, the direction is deliberate. An incomplete conversion refuses programs; an unsound one admits them. A refusal is visible — it is a disagreement between the two checkers, which is precisely the signal this certifier exists to produce — whereas an over-eager acceptance is silent and is exactly what a second opinion is supposed to catch. A refusal can be strengthened later against a real program that needs it, and none can be strengthened back from having been wrong.

mod intrinsic;
use intrinsic::*;

#[cfg(test)]
mod test_support;
#[cfg(test)]
mod tests;

use {
    super::{ByValue, Certifier, Converted, Error, InductAt, restuck, unfold_spelling},
    curios_analysis::{
        By, Classes, Within, case_target_indices, held_pairs, holds_no_type, one_up_to_instances,
        pinned_instance,
    },
    curios_common::recurse,
    curios_core::{
        Apply, Atom, Bound, Carrier, Cases, Cost, Cursor, Func, FuncType, Global, InductType,
        Instance, Lockstep, Match, Operand, Paired, Probe, Proj, Quality, ReduceError, Reducer,
        Step, Struct, StructType, Subterm, Telescope, Term, Tuple, TupleType, Universes, Variant,
        instantiate_universes, keys_paired, paired,
    },
};

impl ByValue<'_, '_> {
    /// Whether `this` and `that` are definitionally equal at `type_`.
    ///
    /// **By value, as reduction reads and for its reason:** conversion compares spellings, keys its verdicts on them, and opens no `let` ([`ByValue`]).
    pub(crate) fn convert(
        &mut self,
        type_: &Term,
        this: &Term,
        that: &Term,
    ) -> Result<bool, Error> {
        at_type(self, &mut Pairs::default(), type_, this, that)
    }
}

/// The pairs of heads conversion is unfolding against each other on the way to the goal in hand.
#[derive(Default)]
struct Pairs {
    /// The pairs being unfolded on the current path, innermost last ([`Pairs::unfold`]).
    unfolding: Vec<(Term, Term)>,
    /// How many times a pair of heads was met inside its own unfolding and left apart. A verdict reached while this moved rests on what was being unfolded then, and is a fact about that path alone; one reached while it stood still is what [`compare`] remembers.
    apart: u64,
    /// For each comparison under way, innermost last, the pairs of heads its derivation has unfolded, each once: what a verdict it reaches rests on ([`Pairs::rested`]).
    unfolded: Vec<Vec<(Term, Term)>>,
}

impl Pairs {
    /// Record that the heads `this` and `that` are being unfolded against each other, until [`Pairs::refold`]: `false` where the pair is being unfolded already on this path, whichever side each was on.
    ///
    /// **A pair of calls that re-sticks is unfolded against itself once.** Two folded calls their heads and spines do not decide are opened one definitional step and compared again, and where that comparison poses the same two heads with both calls re-stuck ([`restuck`]), a second unfolding poses the first's question one binder further in. The pair is apart there: what it would take to hold it is an induction, which a lemma states. It only withholds an unfolding, so it accepts nothing. A pair met again where one call still takes its match apart is unfolded again by [`unfolded_retry`] without asking here, and what bounds it is the budget, as it bounds a partial recursion.
    ///
    /// **Apart there is a verdict of the path**, the pair being one, perhaps, where it is met outside its own unfolding. So it is counted, and [`compare`] files no verdict reached across it.
    fn unfold(&mut self, this: &Term, that: &Term) -> bool {
        let unfolding = self.unfolding.iter().any(|(held_this, held_that)| {
            (held_this == this && held_that == that) || (held_this == that && held_that == this)
        });
        if unfolding {
            self.apart += 1;

            return false;
        }
        self.unfolding.push((this.clone(), that.clone()));
        self.rest_on(&[(this.clone(), that.clone())]);

        true
    }

    /// Whether any of `pairs` is being unfolded on the current path, whichever side each head is on.
    fn unfolding_any(&self, pairs: &[(Term, Term)]) -> bool {
        pairs.iter().any(|(this, that)| {
            self.unfolding.iter().any(|(held_this, held_that)| {
                (held_this == this && held_that == that) || (held_this == that && held_that == this)
            })
        })
    }

    /// Record that the comparison in hand rests on `pairs` having been unfolded.
    fn rest_on(&mut self, pairs: &[(Term, Term)]) {
        let Some(rested) = self.unfolded.last_mut() else {
            return;
        };
        for pair in pairs {
            if !rested.contains(pair) {
                rested.push(pair.clone());
            }
        }
    }

    /// Run `compare` as a comparison of its own, handing back what it decided and the pairs its derivation unfolded, which the comparison around it rests on too.
    fn rested<T>(&mut self, compare: impl FnOnce(&mut Self) -> T) -> (T, Vec<(Term, Term)>) {
        self.unfolded.push(Vec::new());
        let decided = compare(self);
        let rested = self
            .unfolded
            .pop()
            .expect("every comparison pushed its own");
        self.rest_on(&rested);

        (decided, rested)
    }

    /// Release the pair the last [`Pairs::unfold`] recorded, its comparison having returned.
    fn refold(&mut self) {
        self.unfolding.pop();
    }
}

/// Compare `this` and `that` at `type_`, the type both have.
fn at_type(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    type_: &Term,
    this: &Term,
    that: &Term,
) -> Result<bool, Error> {
    compare(certifier, pairs, &By::Type(type_.clone()), this, that)
}

/// Compare `this` and `that`, two types.
fn two_types(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    this: &Term,
    that: &Term,
) -> Result<bool, Error> {
    compare(certifier, pairs, &By::sort(), this, that)
}

/// Compare `this` and `that`, two values their position hands no type.
fn by_lookup(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    this: &Term,
    that: &Term,
) -> Result<bool, Error> {
    compare(certifier, pairs, &By::Lookup, this, that)
}

/// Compare `this` and `that`, two heads: what an application or a projection takes apart.
fn by_structure(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    this: &Term,
    that: &Term,
) -> Result<bool, Error> {
    compare(certifier, pairs, &By::Structure, this, that)
}

/// Compare `this` and `that` by `by`, under the binders currently in scope.
///
/// A pair being unfolded stays recorded until the comparison of its two unfoldings returns ([`Pairs::refold`]), because retry *N+1* is reached from inside retry *N* and both are in progress at once. The call stack is what a path is, and unwinding it releases the innermost pair first.
///
/// An unfolding retry recurses back into here, and what bounds that chain is that a pair of heads re-stuck on both sides is unfolded against itself once ([`Pairs::unfold`]), the budget spent on entry standing behind it and bounding a pair that keeps computing — a constant standing in for the call stack is what [`recurse`] makes unnecessary. One chain is closed at its head instead: two instances of one recursive group at two universe instances reproduce themselves under every unfolding, and [`rec_instances`] makes such a pair a verdict before any retry is granted.
fn compare(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    by: &By,
    this: &Term,
    that: &Term,
) -> Result<bool, Error> {
    recurse(|| {
        certifier.spend(Cost::STEP)?;

        // Cheapest first: a term converts with itself at any type, and structural sharing makes this hit constantly on terms built by substitution.
        if this == that {
            return Ok(true);
        }

        // Proof irrelevance. Deliberately before reduction: the point is that neither side is examined, and reducing a proof in order to discover it equals another proof is work whose answer was already known.
        if let By::Type(type_) = by
            && certifier.sort_of(type_)?.is_prop()
        {
            return Ok(true);
        }

        // Snapshotted before any rule runs: a pair left apart inside `own_type`'s own unfolding is one this comparison rested on as much as one left apart below, and a verdict reached across either is a fact about this path alone.
        let apart = pairs.apart;
        let (decided, unfolded) = pairs.rested(|pairs| decide(certifier, pairs, by, this, that));

        // Remembered where the rules below reached it and deciding it left no pair apart inside its own unfolding, with the pairs it unfolded, and never where it ran the budget out, which is no verdict.
        match decided {
            Ok(Decided::Reached(verdict)) => {
                if pairs.apart == apart {
                    certifier.convert_store(
                        by,
                        this,
                        that,
                        Converted {
                            verdict,
                            unfolded: unfolded.into(),
                        },
                    );
                }
                Ok(verdict)
            }
            Ok(Decided::Answered(verdict)) => Ok(verdict),
            Err(error) => Err(error),
        }
    })
}

/// What [`decide`] made of a goal: a verdict its rules reached, which [`compare`] may remember, or one answered without them.
enum Decided {
    Reached(bool),
    Answered(bool),
}

/// The rules [`compare`] decides a goal it could not discharge at once by, in their order, inside the comparison of its own [`Pairs::rested`] runs it as.
fn decide(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    by: &By,
    this: &Term,
    that: &Term,
) -> Result<Decided, Error> {
    // Where nothing has typed this pair, it is compared at the type a lookup gives its sides, where that type directs a comparison.
    if *by == By::Lookup
        && let Some(type_) = own_type(certifier, pairs, this, that)?
    {
        return at_type(certifier, pairs, &type_, this, that).map(Decided::Answered);
    }

    // Two projections of one recursive group at two universe instances are a verdict, not a comparison: unfolding either reproduces the pair one level down, so their levels decide here, before `reduce_forced` opens a function member into its lambda.
    if let Some(verdict) = rec_instances(certifier, this, that) {
        return Ok(Decided::Answered(verdict));
    }

    // A verdict reached before with no pair left apart is the verdict here wherever none of the pairs its derivation unfolded is being unfolded: a derivation here would unfold each as that one did and reach what it reached, and this comparison rests on them as that one did.
    if let Some(remembered) = certifier.convert_hit(by, this, that)
        && !pairs.unfolding_any(&remembered.unfolded)
    {
        pairs.rest_on(&remembered.unfolded);
        return Ok(Decided::Answered(remembered.verdict));
    }

    // Two calls of one definition by their spines, on the pair as posed and ahead of eta by the goal's type. Eta hands on each call applied to a binder or projected, which is no call of a definition at its head, so tried after it the spines would never be compared at a function or a record type.
    // Then the same member of two recursive groups by the groups as binders, before `by_the_type` forces either into what it unfolds to.
    let verdict = match one_definition_by_its_spines(certifier, pairs, this, that)?
        || two_groups(certifier, pairs, this, that)?
    {
        true => true,
        false => directed(certifier, pairs, by, this, that)?,
    };

    Ok(Decided::Reached(verdict))
}

/// A goal the spines of one definition did not decide: eta where its type directs one, and the two sides' heads otherwise.
fn directed(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    by: &By,
    this: &Term,
    that: &Term,
) -> Result<bool, Error> {
    let by = match by {
        By::Type(type_) => {
            let at = certifier.reduce_forced(type_.clone())?;
            match at.is_type_former(&certifier.syntax()) || matches!(&*at, Subterm::Sort(_)) {
                true => By::Type(at),
                // A type still stuck once forced says nothing of the two sides, so they are compared as two whose position hands them none.
                false => match own_type(certifier, pairs, this, that)? {
                    Some(type_) => return at_type(certifier, pairs, &type_, this, that),
                    None => By::Lookup,
                },
            }
        }
        By::Lookup | By::Structure => by.clone(),
    };
    let at = match &by {
        By::Type(at) => Some(&**at),
        By::Lookup | By::Structure => None,
    };

    match at {
        Some(Subterm::FuncType(FuncType { telescope, .. })) => {
            eta_function(certifier, pairs, telescope.clone(), this, that)
        }
        Some(Subterm::TupleType(TupleType { telescope })) => {
            eta_tuple(certifier, pairs, telescope.clone(), this, that)
        }
        // A struct this certifier has judged reaches itself through no field, component or result, the formation rules refusing one that does, so projecting both sides ends; one not yet judged, met inside its own declaration, is read by its literal's eta and its shape (`forced`).
        Some(Subterm::StructType(StructType {
            name,
            universes,
            params,
        })) if certifier.judged(name) => match certifier
            .struct_at(name, universes, params)
            .and_then(|declared| declared.fields(certifier))
        {
            Ok(fields) => eta_struct(certifier, pairs, *name, fields, this, that),
            Err(_) => forced(certifier, pairs, &by, this, that),
        },
        // Two bare members are forced from here on, which unfolds them against each other: a pair, unfolded once as any other is.
        _ if this.as_rec_proj().is_some() && that.as_rec_proj().is_some() => {
            match pairs.unfold(this, that) {
                true => {
                    let outcome = forced(certifier, pairs, &by, this, that);
                    pairs.refold();
                    outcome
                }
                false => Ok(false),
            }
        }
        _ => forced(certifier, pairs, &by, this, that),
    }
}

/// A goal no eta directs, compared by `by`, its type in weak-head normal form where it has one: both sides forced, and their heads compared.
fn forced(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    by: &By,
    this: &Term,
    that: &Term,
) -> Result<bool, Error> {
    let forced_this = certifier.reduce_forced(this.clone())?;
    let forced_that = certifier.reduce_forced(that.clone())?;

    // A struct not yet judged, met inside its own declaration, has no eta by its type, the formation rules not having read it: a literal opens one, against a neutral (`struct_eta`) and field by field against another, and two neutrals have none to open. What eta would decide between them is read off the type instead, and they are left to their heads where it has more than one inhabitant.
    let literal = |term: &Term| matches!(&**term, Subterm::Struct(_));
    if let By::Type(at) = by
        && matches!(&**at, Subterm::StructType(StructType { name, .. }) if !certifier.judged(name))
        && !literal(&forced_this)
        && !literal(&forced_that)
        && one_inhabitant(certifier, at)?
    {
        return Ok(true);
    }

    if *by == By::Lookup {
        // A side that was a redex as posed is a neutral a lookup types only now.
        if (forced_this != *this || forced_that != *that)
            && let Some(type_) = own_type(certifier, pairs, &forced_this, &forced_that)?
        {
            return at_type(certifier, pairs, &type_, &forced_this, &forced_that);
        }
        // A literal against a side whose looked-up type is not the literal's: the two are of two types, or of one a case equation alone makes the literal's, which conversion does not assume. Asked of the two sides forced, so the refusal follows no spelling.
        let beside_a_literal = match (forced_this.is_literal(), forced_that.is_literal()) {
            (true, false) => Some(&forced_that),
            (false, true) => Some(&forced_this),
            (true, true) | (false, false) => None,
        };
        if let Some(beside) = beside_a_literal
            && looked_up(certifier, beside)?.is_some()
        {
            return Ok(false);
        }
    }

    structural(certifier, pairs, by, &forced_this, &forced_that)
}

/// The type a pair its position hands no type is compared at: the one a lookup gives both its sides, where it directs a comparison ([`directs`]), and the one a lookup gives one side where the other is a literal of it.
///
/// **It is the typed rule, with the type looked up.** Conversion is asked about two terms of one type, and here that is checked rather than assumed: each side's type is read by [`looked_up`], a lookup, a substitution and a reduction, and the two are compared. A literal's type is its parts', which no lookup reads, so it is held to the former of the other side's. Without it nothing reads what a stuck elimination's scrutinee is of, two eliminations of two proofs of one proposition stay apart, and two neutrals are told apart by their heads where guards fix what they hold.
///
/// **It ends, since a head is asked no type.** Eta at the type poses goals about the two sides applied or projected, each at the type its position then has; where one is left to its structure, its head is what the side applied or projected, a strictly smaller term no rule expands. Were a head looked up too, eta would project it again and pose the goal in hand, without end.
///
/// A lookup that fails for any reason but a spent budget is no answer, and the pair goes on untyped.
fn own_type(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    this: &Term,
    that: &Term,
) -> Result<Option<Term>, Error> {
    let (type_, literal) = match (looked_up(certifier, this)?, looked_up(certifier, that)?) {
        (Some(this_type), Some(that_type)) => {
            let one = directs(certifier, &this_type)?
                && two_types(certifier, pairs, &this_type, &that_type)?;
            return Ok(one.then_some(this_type));
        }
        (Some(type_), None) => (type_, that),
        (None, Some(type_)) => (type_, this),
        (None, None) => return Ok(None),
    };

    Ok(certifier
        .reduce_forced(type_)
        .probed()?
        .filter(|at| literal.is_literal_of(at)))
}

/// Whether `type_` directs a comparison of two terms at it: it has eta ([`Subterm::has_eta`]), or it is a proposition. A type still stuck once forced is neither, so a pair is never compared at one twice over.
fn directs(certifier: &mut ByValue, type_: &Term) -> Result<bool, Error> {
    let Some(at) = certifier.reduce_forced(type_.clone()).probed()? else {
        return Ok(false);
    };

    Ok(at.has_eta()
        || certifier
            .sort_of(&at)
            .probed()?
            .is_some_and(|sort| sort.is_prop()))
}

/// The type a lookup reads for one side of a pair its position handed no type: a neutral's, off its head's binder or declaration ([`ByValue::synth_neutral`]), and a constructor's value's off its declaration — the family at the value's parameters and at the index targets its constructor states for its payload. Each is a lookup and a substitution, and neither reaches conversion. `None` where the side is neither, or its declaration refuses the occurrence.
fn looked_up(certifier: &mut ByValue, term: &Term) -> Result<Option<Term>, Error> {
    match &**term {
        Subterm::Variant(Variant {
            name,
            universes,
            params,
            tag,
            payload,
        }) => {
            let Ok(at) = certifier.induct_at_params(name, universes, params) else {
                return Ok(None);
            };
            let Ok(Some(signature)) = at.signature(certifier, tag) else {
                return Ok(None);
            };
            if signature.len() != payload.len() {
                return Ok(None);
            }
            let targets = signature.open(&payload.iter().collect::<Vec<_>>());

            Ok(Some(Term::induct_type_at(
                *name,
                universes.clone(),
                params.clone(),
                targets,
            )))
        }
        _ if names_a_type(term) => Ok(certifier.synth_neutral(term).probed()?.flatten()),
        _ => Ok(None),
    }
}

/// Whether `type_` has one inhabitant by its shape: a proposition, the empty Σ, a Σ or a nominal struct whose every field's type has one, or a function type whose codomain has one.
///
/// **It is what the rules above derive, read off the type.** Any two inhabitants of such a type convert by them: irrelevance at the proposition, eta at the function, at the record and at a judged struct down to each field, and at a struct not yet judged the eta its literal has against a neutral, taken on both sides. Read off the type it poses no goal about the two sides, so it answers where eta cannot be fired, between two neutrals at a struct not yet judged.
///
/// **It ends at a struct not yet judged.** A struct met again while it is being read answers no where this certifier has not judged it ([`Certifier::judged`]): a struct whose own declaration is under way, which the formation rules have not read, so it may reach itself through the positions this walk opens, a declaration being opened by this walk and by no reduction, and the answer is the refusing one. One met again that is judged is read again: the formation rules refused every struct that reaches itself through a field, a tuple's component or a function's result, so it was met through a parameter it was instantiated at, and its declaration abbreviates a record of its fields, the parameter a part of the type the walk began at, or what a definition that ends made of one. Every other type is forced as eta by the goal's type forces it, a recursive definition's call unfolding as far as it computes, and is bounded as that walk is, by the budget.
///
/// A field's type is judged under the fields before it, opened at binders, so one that computes from an earlier field counts only where it reduces whatever that field is. A type no sort judgment classifies, and an occurrence its declaration refuses, answer no.
fn one_inhabitant(certifier: &mut ByValue, type_: &Term) -> Result<bool, Error> {
    curios_tracing::profile!("convert::one_inhabitant");
    inhabited_once(certifier, type_, &mut Vec::new())
}

/// [`one_inhabitant`], inside the structs in `entered`, whose fields this type was reached through.
///
/// A function type is a proposition where its codomain is one and a record where every field is, so each is read through to what it ends in, and a sort is asked only of what is neither: no part of the type is walked twice.
fn inhabited_once(
    certifier: &mut ByValue,
    type_: &Term,
    entered: &mut Vec<Global>,
) -> Result<bool, Error> {
    recurse(|| {
        certifier.spend(Cost::STEP)?;

        let Some(at) = certifier.reduce_forced(type_.clone()).probed()? else {
            return Ok(false);
        };
        let proposition = |certifier: &mut ByValue| -> Result<bool, Error> {
            Ok(certifier
                .sort_of(&at)
                .probed()?
                .is_some_and(|sort| sort.is_prop()))
        };

        match &*at {
            Subterm::FuncType(FuncType { telescope, .. }) => certifier.scoped(|certifier| {
                let mut cursor = telescope.cursor();
                while let Some((_, domain)) = cursor.entry() {
                    certifier.advance_assumed(&mut cursor, &domain);
                }
                let codomain = cursor.body().expect("a cursor past every entry");

                inhabited_once(certifier, &codomain, entered)
            }),
            Subterm::TupleType(TupleType { telescope }) => {
                fields_inhabited_once(certifier, telescope.clone(), entered)
            }
            Subterm::StructType(StructType {
                name,
                universes,
                params,
            }) => {
                if proposition(certifier)? {
                    return Ok(true);
                }
                if entered.contains(name) && !certifier.judged(name) {
                    return Ok(false);
                }
                let Ok(fields) = certifier
                    .struct_at(name, universes, params)
                    .and_then(|declared| declared.fields(certifier))
                else {
                    return Ok(false);
                };

                entered.push(*name);
                let verdict = fields_inhabited_once(certifier, fields, entered);
                entered.pop();

                verdict
            }
            _ => proposition(certifier),
        }
    })
}

/// Whether every field of `telescope` has one inhabitant, each judged under the fields before it.
fn fields_inhabited_once(
    certifier: &mut ByValue,
    telescope: Telescope<()>,
    entered: &mut Vec<Global>,
) -> Result<bool, Error> {
    certifier.scoped(|certifier| {
        let mut cursor = telescope.cursor();
        while let Some((_, field)) = cursor.entry() {
            if !inhabited_once(certifier, &field, entered)? {
                return Ok(false);
            }
            certifier.advance_assumed(&mut cursor, &field);
        }

        Ok(true)
    })
}

/// Two applications of one definition, decided by their spines before either is unfolded — congruence, which is sufficient and never necessary, so a mismatch decides nothing and the pair goes on to eta and to be forced.
///
/// It is tried on the pair as posed, at whatever type, which is where the elaborator tries it: congruence holds at every type, and eta by the goal's type would hand on a pair this rule no longer recognizes. A curried spine is one definition's too — `h(p)(x)` against `h(q)(x)`, two heads that are themselves two calls of one definition by this rule — as the elaborator's rule looks through one.
///
/// Forcing first would open two calls whose spines already say they are equal, as the elaborator, which compares the spines of one global or one `rec` member before it unfolds, does not. Unfolded, a proof lands in a stuck match's scrutinee, where the type a lookup gives it is what equates it ([`own_type`]), and two calls of a recursive function carrying two proofs would be unfolded once and left apart where the unfolding posed them again. The spine compares at the head's telescope through [`compare_arguments`], so the proof meets irrelevance at its own type. `tests::rules`'s `a_definition_applied_to_two_proofs_converts_before_unfolding` and `a_recursive_function_carrying_a_proof_converts_without_unfolding` are the programs; its `tests::irrelevance` and `tests::recursion` put the same two to this function directly.
///
/// Only heads that would unfold qualify, because a head with nothing to unfold reaches the same spine comparison in [`structural`] anyway, and asking twice would double the cost of every mismatch.
///
/// **A call's path is its spine** (`Subterm::inward`): a field read off a call is compared through the call, the slot one on both sides, since two calls that are one have one field at each slot, so a method read off a call of a witness and applied keeps the call folded. Two calls of a recursive witness apart in a level reach the head rule through it as two projections of one group, which [`rec_instances`] tells apart only at the levels the group's unfolding holds.
fn one_definition_by_its_spines(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    this: &Term,
    that: &Term,
) -> Result<bool, Error> {
    let (Subterm::Apply(left), Subterm::Apply(right)) = (&**this, &**that) else {
        return Ok(false);
    };
    if left.arguments.len() != right.arguments.len() {
        return Ok(false);
    }

    let one_head = match rec_instances(certifier, &left.head, &right.head) {
        Some(verdict) => verdict,
        None => match (&*left.head, &*right.head) {
            (
                Subterm::Instance(Instance {
                    name: left,
                    universes: left_universes,
                }),
                Subterm::Instance(Instance {
                    name: right,
                    universes: right_universes,
                }),
            ) => {
                left == right
                    && certifier.value_at(left, left_universes).is_some()
                    && certifier.universes_eq(left_universes, right_universes)
            }
            (Subterm::Apply(_), Subterm::Apply(_)) => {
                one_definition_by_its_spines(certifier, pairs, &left.head, &right.head)?
            }
            (Subterm::Proj(left), Subterm::Proj(right)) => {
                left.field.slot().is_some()
                    && left.field.slot() == right.field.slot()
                    && one_definition_by_its_spines(certifier, pairs, &left.head, &right.head)?
            }
            _ => false,
        },
    };

    Ok(one_head && compare_arguments(certifier, pairs, left, right)?)
}

/// Whether `this` and `that` are the same member of two recursive groups that are one as binders: the groups have one shape, and member for member their types convert and then their bodies at those types, every member of both opened at one shared binder.
///
/// **It is the congruence of a binder.** Two groups whose members convert under one set of binders are one group, as two lambdas whose bodies convert under one binder are one function. A member is an opaque local while the groups are compared, so none is unfolded and nothing recurs: the rule is sound alone, and a pair it does not hold is left to the rules after it, which unfold. Two calls of the pair reach it through their heads, which [`structural`] compares before their spines.
///
/// Groups are matched by position, which is what makes one index of two a pair. A group binds no universe, so both sides' members spell the levels of the declaration this comparison is judged in and the congruence reads them as it reads any other pair of terms — which is why no width is consulted here, where one once refused the pair outright.
fn two_groups(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    this: &Term,
    that: &Term,
) -> Result<bool, Error> {
    let (Some((left, left_index)), Some((right, right_index))) =
        (this.as_rec_proj(), that.as_rec_proj())
    else {
        return Ok(false);
    };
    if left_index != right_index || left.length() != right.length() {
        return Ok(false);
    }
    let (left, right) = (left.clone(), right.clone());

    certifier.scoped(|certifier| {
        let names = (0..left.length())
            .map(|_| certifier.fresh(None))
            .collect::<Vec<_>>();
        let members = names.iter().map(Term::free_var).collect::<Vec<_>>();
        let members = members.iter().collect::<Vec<_>>();

        // Every member is assumed before any type is compared, since one member's type may name any other, and at the left group's types: the right group's are held to them next.
        for (name, member) in names.iter().zip(left.iter()) {
            certifier.assume(name, &member.type_.open(&members));
        }
        for (left, right) in left.iter().zip(right.iter()) {
            if !two_types(
                certifier,
                pairs,
                &left.type_.open(&members),
                &right.type_.open(&members),
            )? {
                return Ok(false);
            }
        }
        for (left, right) in left.iter().zip(right.iter()) {
            if !at_type(
                certifier,
                pairs,
                &left.type_.open(&members),
                &left.body.open(&members),
                &right.body.open(&members),
            )? {
                return Ok(false);
            }
        }

        Ok(true)
    })
}

/// Eta at a function type: apply both sides to the same fresh binders and compare the results at the codomain.
///
/// This is why `f` converts with `(x) => f(x)` without either being reduced into the other's shape — the rule is stated once, here, instead of as a special case in every structural arm.
fn eta_function(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    telescope: Telescope<Term>,
    this: &Term,
    that: &Term,
) -> Result<bool, Error> {
    certifier.scoped(|certifier| {
        let mut cursor = telescope.cursor();
        while let Some((_, domain)) = cursor.entry() {
            certifier.advance_assumed(&mut cursor, &domain);
        }
        let codomain = cursor.body().expect("a cursor past every entry");
        let arguments = cursor.into_args();

        at_type(
            certifier,
            pairs,
            &codomain,
            &Term::apply(this.clone(), arguments.clone()),
            &Term::apply(that.clone(), arguments),
        )
    })
}

/// Eta at a Σ type: compare the two sides componentwise through projections.
///
/// A later field's type may mention an earlier one, and names it by a projection of the *left* side — sound because the earlier components have already been shown equal by the time that type is used.
///
/// **At the empty Σ this is unit eta.** No component is left to compare, so any two terms convert at `{}` without either being read: the type has one inhabitant, and conversion is asked about two terms of the goal's type, the invariant irrelevance discharges a proposition on. It composes with the rules above it — two terms at a record of units, or two functions into one, convert by the eta that reaches the unit — and a child compared by a lookup is compared at that type where a lookup gives it ([`own_type`]).
fn eta_tuple(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    telescope: Telescope<()>,
    this: &Term,
    that: &Term,
) -> Result<bool, Error> {
    let mut cursor = telescope.cursor();

    while let Some((_, field)) = cursor.entry() {
        let index = cursor.args().len();
        let left = Term::proj(this.clone(), index);
        let right = Term::proj(that.clone(), index);

        if !at_type(certifier, pairs, &field, &left, &right)? {
            return Ok(false);
        }

        cursor.advance(left);
    }

    Ok(true)
}

/// Eta at a struct this certifier has judged: both sides projected, field by field, and compared at the type the declaration gives each field, whatever their shapes, as [`eta_tuple`] compares a record's.
///
/// A later field's type is opened at the *left* side's projections before it, the earlier fields having been shown equal by the time it is used. A field at a proposition is compared by irrelevance, unread, so a struct whose every field has one inhabitant converts any two of its inhabitants, what [`one_inhabitant`] reads of one not yet judged. What licenses projecting two neutrals is the formation rules: a judged struct reaches itself through no field, component or function's result, so the goals this poses end, and two neutrals whose fields an arm's equations fix are one where projected they are, which keeps conversion transitive at the struct.
fn eta_struct(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    name: Global,
    fields: Telescope<()>,
    this: &Term,
    that: &Term,
) -> Result<bool, Error> {
    curios_tracing::profile!("convert::eta_struct");
    let mut cursor = fields.cursor();

    while let Some((_, field)) = cursor.entry() {
        let index = cursor.args().len();
        let left = Term::proj_struct(this.clone(), name, index);
        let right = Term::proj_struct(that.clone(), name, index);

        if !at_type(certifier, pairs, &field, &left, &right)? {
            return Ok(false);
        }

        cursor.advance(left);
    }

    Ok(true)
}

/// Compare two weak-head normal forms by their heads, the goal compared by `by`, its type in weak-head normal form where it has one.
///
/// A child with no type the head determines is compared by a lookup ([`by_lookup`]), and a head by its structure ([`by_structure`]). See the module documentation on a child with no type of its own.
///
/// The goal's type is read by one rule, a literal's eta, and only to refuse it ([`another_former`]).
fn structural(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    by: &By,
    this: &Term,
    that: &Term,
) -> Result<bool, Error> {
    match (&**this, &**that) {
        // Levels compare under the item's assumed constraints: two levels the hypotheses force equal are equal in every instance that satisfies them, which is what checking generically means.
        (
            Subterm::Sort(curios_core::Sort {
                quality: this,
                level: left,
            }),
            Subterm::Sort(curios_core::Sort {
                quality: that,
                level: right,
            }),
        ) => Ok(this == that && certifier.level_eq(left, right)),

        (Subterm::Intrinsic(left), Subterm::Intrinsic(right)) => {
            convert_intrinsic(certifier, pairs, left, right)
        }

        // A host call is its declaration and its operands, and reduction leaves both as they were posed.
        (Subterm::Foreign(_), Subterm::Foreign(_)) => convert_foreign(certifier, pairs, this, that),

        // Two variables are one only where both are free and the same: a bound index names no binder in scope, so it is apart from everything, another index included.
        (Subterm::Var(left), Subterm::Var(right)) => Ok(left
            .as_free()
            .is_some_and(|left| right.as_free() == Some(left))),

        // A metavariable is elaboration-only syntax, and refusing it *here* is what makes the exclusion the certifier's own rather than an inherited guarantee of the elaborator's strict zonk. `whnf` still treats one as a stuck neutral — a reduction stance, not an admission: the only ways a term is admitted are `infer` and this comparison, and both refuse. The syntactic fast path in `compare` does admit a metavariable against *itself*, and soundly: reflexivity decides nothing about the unknown, which is exactly what this arm exists to prevent.
        (Subterm::Metavar(_), _) | (_, Subterm::Metavar(_)) => Err(Error::NotCore(this.clone())),

        // Plicity is part of a function type's identity: `(A) -> A` and `(@A) -> A` have different calling conventions, and conflating them would let a value be applied through the wrong one.
        (Subterm::FuncType(left), Subterm::FuncType(right)) => {
            Ok(left.telescope.same_marks(&right.telescope)
                && compare_telescope(
                    certifier,
                    pairs,
                    left.telescope.clone(),
                    right.telescope.clone(),
                    &By::sort(),
                )?)
        }

        // Two lambdas with no expected type to eta against: compare their bodies under one shared set of binders.
        (Subterm::Func(left), Subterm::Func(right)) => {
            Ok(left.telescope.same_marks(&right.telescope)
                && compare_telescope(
                    certifier,
                    pairs,
                    left.telescope.clone(),
                    right.telescope.clone(),
                    &By::Lookup,
                )?)
        }

        (Subterm::TupleType(left), Subterm::TupleType(right)) => compare_field_telescope(
            certifier,
            pairs,
            left.telescope.clone(),
            right.telescope.clone(),
        ),
        (
            Subterm::Tuple(Tuple { fields: left, .. }),
            Subterm::Tuple(Tuple { fields: right, .. }),
        ) => compare_each(certifier, pairs, left.iter(), right.iter()),

        // A lambda or a tuple literal against a neutral at a type former: `compare` fires eta by a function and a record type before it comes here, so the former is not the literal's, the two sides are not of one type, and the literal's eta is refused.
        (Subterm::Func(_) | Subterm::Tuple(_), _)
            if neutral(certifier, that) && another_former(certifier, by) =>
        {
            Ok(false)
        }
        (_, Subterm::Func(_) | Subterm::Tuple(_))
            if neutral(certifier, this) && another_former(certifier, by) =>
        {
            Ok(false)
        }

        // Eta at a function and at a record, by the literal against a neutral inhabitant, where the goal's type did not direct it — see `function_eta` and `tuple_eta` for the rule, and `neutral` for the set. A neutral may still have a folded spelling to open, so a refusal falls through to the unfolding retry, which refuses where neither side has one.
        (Subterm::Func(function), _) if neutral(certifier, that) => {
            match function_eta(certifier, pairs, function, that)? {
                true => Ok(true),
                false => unfolded_retry(certifier, pairs, by, this, that),
            }
        }
        (_, Subterm::Func(function)) if neutral(certifier, this) => {
            match function_eta(certifier, pairs, function, this)? {
                true => Ok(true),
                false => unfolded_retry(certifier, pairs, by, this, that),
            }
        }
        (Subterm::Tuple(literal), _) if neutral(certifier, that) => {
            match tuple_eta(certifier, pairs, literal, that)? {
                true => Ok(true),
                false => unfolded_retry(certifier, pairs, by, this, that),
            }
        }
        (_, Subterm::Tuple(literal)) if neutral(certifier, this) => {
            match tuple_eta(certifier, pairs, literal, this)? {
                true => Ok(true),
                false => unfolded_retry(certifier, pairs, by, this, that),
            }
        }

        // Spine against spine, and when that fails, one definitional unfolding each: two applications of the same fold can differ in an argument position the fold discards — `is_trimmed(h ++ rest)` against `is_trimmed(rest)` — so a spine mismatch is not yet a verdict when either head is a folded recursive call. Two heads that are instances of one group are decided by their levels first: at unequal levels the pair is refused outright, because an unfolding reproduces the same two heads on the recursive call and would recurse until the host died; at equal levels the spines decide, and a mismatch there still earns the retry.
        (Subterm::Apply(left), Subterm::Apply(right)) => {
            // The arguments alone: each stands under its parameter's mark, which typing holds it to, so two spines of one head have one sequence of marks and comparing them would decide nothing.
            if left.arguments.len() == right.arguments.len() {
                let heads = match rec_instances(certifier, &left.head, &right.head) {
                    Some(false) => return Ok(false),
                    Some(true) => true,
                    None => by_structure(certifier, pairs, &left.head, &right.head)?,
                };

                if heads && compare_arguments(certifier, pairs, left, right)? {
                    return Ok(true);
                }
            }

            unfolded_retry(certifier, pairs, by, this, that)
        }

        (
            Subterm::Proj(Proj {
                head: left,
                field: left_field,
            }),
            Subterm::Proj(Proj {
                head: right,
                field: right_field,
            }),
        ) => Ok(left_field == right_field && by_structure(certifier, pairs, left, right)?),

        (
            Subterm::InductType(InductType {
                name: left_name,
                universes: left_universes,
                params: left_params,
                indices: left_indices,
            }),
            Subterm::InductType(InductType {
                name: right_name,
                universes: right_universes,
                params: right_params,
                indices: right_indices,
            }),
        ) => Ok(left_name == right_name
            && certifier.instances_eq(left_name, left_universes, right_universes)
            && induct_type_args(
                certifier,
                pairs,
                left_name,
                left_universes,
                (left_params, left_indices),
                (right_params, right_indices),
            )?),

        (
            Subterm::StructType(StructType {
                name: left_name,
                universes: left_universes,
                params: left_params,
            }),
            Subterm::StructType(StructType {
                name: right_name,
                universes: right_universes,
                params: right_params,
            }),
        ) => {
            if left_name != right_name
                || !certifier.instances_eq(left_name, left_universes, right_universes)
            {
                return Ok(false);
            }
            let telescope = struct_params(certifier, left_name, left_universes);
            params_at(certifier, pairs, telescope, left_params, right_params)
        }

        // The payload compares at the constructor's own telescope, opened at the left side's parameters and then at each preceding payload, so a `Prop`-sorted payload discharges by irrelevance without being read — the discipline `eta_tuple` follows at a Σ, and what the elaborator's `compare_variant` does. A tag the declaration does not carry leaves the telescope absent, and the payload is then compared by a lookup, which can only refuse more.
        (Subterm::Variant(left), Subterm::Variant(right)) => {
            if left.name != right.name
                || left.tag != right.tag
                || !certifier.instances_eq(&left.name, &left.universes, &right.universes)
            {
                return Ok(false);
            }
            let params = induct_params(certifier, &left.name, &left.universes);
            if !params_at(certifier, pairs, params, &left.params, &right.params)? {
                return Ok(false);
            }
            let telescope = certifier
                .induct_at_params(&left.name, &left.universes, &left.params)
                .ok()
                .and_then(|at| at.signature(certifier, &left.tag).ok().flatten());
            compare_fields_at(certifier, pairs, telescope, &left.payload, &right.payload)
        }

        // A struct literal's fields compare at the declaration's field telescope, as the variant's payload does above — the typed half of what `struct_eta` reads the same telescope for.
        (
            Subterm::Struct(Struct {
                name: left_name,
                universes: left_universes,
                params: left_params,
                fields: left_fields,
                ..
            }),
            Subterm::Struct(Struct {
                name: right_name,
                universes: right_universes,
                params: right_params,
                fields: right_fields,
                ..
            }),
        ) => {
            if left_name != right_name
                || !certifier.instances_eq(left_name, left_universes, right_universes)
            {
                return Ok(false);
            }
            let params = struct_params(certifier, left_name, left_universes);
            if !params_at(certifier, pairs, params, left_params, right_params)? {
                return Ok(false);
            }
            let telescope = certifier
                .struct_at(left_name, left_universes, left_params)
                .ok()
                .and_then(|at| at.fields(certifier).ok());
            compare_fields_at(certifier, pairs, telescope, left_fields, right_fields)
        }

        // A struct literal against a neutral at a type former that is not the literal's own struct: refused, as a lambda's and a tuple's is above.
        (Subterm::Struct(literal), _)
            if neutral(certifier, that) && another_struct(certifier, by, literal) =>
        {
            Ok(false)
        }
        (_, Subterm::Struct(literal))
            if neutral(certifier, this) && another_struct(certifier, by, literal) =>
        {
            Ok(false)
        }

        // Eta by a struct literal, against a neutral inhabitant, where no type projects both sides first — compared by a lookup or by structure, and at a struct not yet judged — see `struct_eta` for the rule and `neutral` for the set. A stuck application is the shape a standard-library law meets: `State`'s left identity sets `State/bind`'s literal against the neutral `f(a)`. A neutral may still have a folded spelling to open, so a refusal falls through to the unfolding retry.
        (Subterm::Struct(literal), _) if neutral(certifier, that) => {
            match struct_eta(certifier, pairs, literal, that)? {
                true => Ok(true),
                false => unfolded_retry(certifier, pairs, by, this, that),
            }
        }
        (_, Subterm::Struct(literal)) if neutral(certifier, this) => {
            match struct_eta(certifier, pairs, literal, this)? {
                true => Ok(true),
                false => unfolded_retry(certifier, pairs, by, this, that),
            }
        }

        (
            Subterm::Instance(Instance {
                name: left,
                universes: left_universes,
            }),
            Subterm::Instance(Instance {
                name: right,
                universes: right_universes,
            }),
            // Forced, so each is stuck: one declaration at one instance.
        ) => Ok(left == right && certifier.universes_eq(left_universes, right_universes)),

        // A stuck elimination. Everything is compared up to conversion: the scrutinee because that is the position an unfolding cycle travels through, and the goal and arms because a delta-unfolded caller and its spelled-out twin differ exactly there — `step(c, st)` against `step(at(cons(c, t), 0, _), st)` reduces to two stuck matches whose arms are convertible but not identical. The shape is compared case by case ([`compare_cases`]): at each case the two arms agree in arity, a catch-all standing for every case its own arms do not write, and a case one side takes an arm at and the other has neither an arm nor a catch-all for parts them, because two eliminations that take different arms at a case compute differently on some input even where they agree on this one.
        (Subterm::Match(left), Subterm::Match(right)) => {
            // The two scrutinees are one term past this, so one type is theirs: what the arms' binders are opened at. Where the matches state the instance they eliminate, the two instances are compared, the scrutinees at the instance, a typed position where two proofs are one unread, and the instance is that type with no lookup. One that states an instance and one that states none are two terms.
            let scrutinee = match (left.cases.stated(), right.cases.stated()) {
                (Some(this), Some(that)) => {
                    if !two_types(certifier, pairs, this, that)?
                        || !at_type(certifier, pairs, this, &left.head, &right.head)?
                    {
                        return Ok(false);
                    }

                    Some(certifier.reduce_forced(this.clone())?)
                }
                (None, None) => {
                    if !by_lookup(certifier, pairs, &left.head, &right.head)? {
                        return Ok(false);
                    }

                    scrutinee_type(certifier, &left.head)?
                }
                _ => return Ok(false),
            };

            Ok(two_types(certifier, pairs, &left.goal, &right.goal)?
                && compare_cases(certifier, pairs, left, scrutinee.as_ref(), &right.cases)?)
        }

        // A folded recursive call, and a `rec` that forcing declined to unfold. Two projections of one group are compared up to their universe instance, the levels decided by entailment; two different groups are refused here without a retry: whether they are one as binders was asked before either was forced ([`two_groups`]). A `rec` whose tail computes something is *not* this case, and falls through to the delta step below.
        (Subterm::Rec(_), Subterm::Rec(_))
            if this.as_rec_proj().is_some() && that.as_rec_proj().is_some() =>
        {
            Ok(rec_instances(certifier, this, that) == Some(true))
        }

        // A `Bool` connective against a term that is no intrinsic at all — absorption's shape, `b || (b && c)` against the bare `b` — which the intrinsic congruence never sees: `curios-analysis`'s `connectives_agree` decides it equal or says nothing, and saying nothing leaves the pair where it was.
        //
        // Then two spellings of one recursive call: `force` keeps the folded application as a recursive call's normal form, while the same call reached by unfolding is the member's body at the argument, a match stuck where the argument is a variable. When the heads disagree, grant each side the one definitional unfolding `force` withheld and compare what results.
        _ => match connectives_convert(certifier, pairs, this, that)? {
            true => Ok(true),
            false => unfolded_retry(certifier, pairs, by, this, that),
        },
    }
}

/// Two parameter vectors at the types a declaration's outer telescope assigns them, each opened at the left side's preceding actuals because a later domain may name an earlier parameter.
///
/// `None` for the telescope leaves each pair to a lookup: a declaration the registry seeding refused has no types to compare at, and inventing some would be worse than the concession. Shared by the three nominal shapes that carry parameters — a struct type, a struct literal and a constructor value — which reach it from `StructDecl::arity`'s outer half and `InductDecl::arity`'s, the same halves `induct_type_args` walks for a family.
fn params_at<B: Bound>(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    telescope: Option<Telescope<B>>,
    this: &[Term],
    that: &[Term],
) -> Result<bool, Error> {
    if this.len() != that.len() {
        return Ok(false);
    }

    let Some(telescope) = telescope else {
        return compare_each(certifier, pairs, this.iter(), that.iter());
    };

    let mut cursor = telescope.cursor();
    for (left, right) in this.iter().zip(that) {
        let Some((_, type_)) = cursor.entry() else {
            return Ok(false);
        };
        if !at_type(certifier, pairs, &type_, left, right)? {
            return Ok(false);
        }
        cursor.advance(left.clone());
    }

    Ok(true)
}

/// A struct declaration's parameter telescope at `universes`, or `None` where the declaration is absent or its levels do not instantiate.
fn struct_params(
    certifier: &Certifier,
    name: &Global,
    universes: &Universes,
) -> Option<Telescope<()>> {
    certifier.struct_decl(name)?.at(universes).parameters().ok()
}

/// The same for an inductive family, which a constructor value's parameters are the family's.
fn induct_params(
    certifier: &Certifier,
    name: &Global,
    universes: &Universes,
) -> Option<Telescope<Telescope<()>>> {
    let arity = certifier.induct_decl(name)?.arity().clone();

    instantiate_universes(&arity, universes).ok()
}

/// Argument-wise comparison of two instances of one inductive family, each pair at the type the declaration's full index telescope assigns, opened at the left instance's preceding actuals — the typed context no lookup states. Irrelevance at a `Prop`-typed index is the observable difference: `Same(@P)(p, q)`, a family indexed by two proofs of a `P : Prop`, converts with `Same(@P)(p, p)`, because no proof of a proposition is distinguishable from another. The struct and constructor analogs are [`params_at`]'s, which reads the same outer telescope this does.
fn induct_type_args(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    name: &Global,
    universes: &Universes,
    (left_params, left_indices): (&[Term], &[Term]),
    (right_params, right_indices): (&[Term], &[Term]),
) -> Result<bool, Error> {
    if left_params.len() != right_params.len() || left_indices.len() != right_indices.len() {
        return Ok(false);
    }

    let arity = match certifier.induct_decl(name) {
        Some(declaration) => declaration.arity().clone(),
        // A declaration the registry seeding refused: compare by a lookup rather than inventing types.
        None => {
            return Ok(
                compare_each(certifier, pairs, left_params.iter(), right_params.iter())?
                    && compare_each(certifier, pairs, left_indices.iter(), right_indices.iter())?,
            );
        }
    };
    let arity = instantiate_universes(&arity, universes)?;

    // The parameters, against the outer telescope; each one opens what follows, because a later domain may name it.
    let mut cursor = arity.cursor();
    for (left, right) in left_params.iter().zip(right_params) {
        let Some((_, type_)) = cursor.entry() else {
            return Ok(false);
        };
        if !at_type(certifier, pairs, &type_, left, right)? {
            return Ok(false);
        }
        cursor.advance(left.clone());
    }

    // Then the indices, which the parameter telescope terminates in — opened at the parameters just compared.
    let Some(indices) = cursor.body() else {
        return Ok(false);
    };

    let mut cursor = indices.cursor();
    for (left, right) in left_indices.iter().zip(right_indices) {
        let Some((_, type_)) = cursor.entry() else {
            return Ok(false);
        };
        if !at_type(certifier, pairs, &type_, left, right)? {
            return Ok(false);
        }
        cursor.advance(left.clone());
    }

    Ok(true)
}

/// Whether `term`, in weak-head normal form, is a neutral inhabitant, which is all an eta fired by a literal's shape is taken against: every term whose head does not show its type — a variable, a projection, a stuck application or elimination, a `rec` block, a universe instance, an intrinsic operation at a type its operands state ([`Subterm::shows_its_type`], `curios-core`, which the elaborator reads too).
///
/// Neutrality is no part of eta, which holds for every inhabitant of the type. It is a proxy for the invariant the rule stands on where nothing checks it, that the two sides have one type ([`struct_eta`]): a head that shows its type and is not the literal's former is a term of another type, and every other head says nothing either way. So the set is every head that says nothing; a narrower one refuses equations that hold and guards nothing the wider one admits.
fn neutral(certifier: &Certifier, term: &Term) -> bool {
    !term.shows_its_type(&certifier.syntax())
}

/// Whether the type a goal is compared at, in weak-head normal form, is a type former a literal met in [`structural`] cannot inhabit. Conversion is asked about two terms of one type, and a literal's eta stands on it: where the goal states a type that is not the literal's, the invariant is broken at this goal and the rule is refused, where the neutral restriction alone would let a literal with no field convert with any neutral.
///
/// A goal compared by no type says nothing, and neither does a neutral type. There the rule stands on its callers, as [`struct_eta`] says.
fn another_former(certifier: &Certifier, by: &By) -> bool {
    match by {
        By::Type(at) => at.is_type_former(&certifier.syntax()),
        By::Lookup | By::Structure => false,
    }
}

/// [`another_former`] for a struct literal, whose own type [`compare`] leaves to [`structural`]: a struct type of the literal's name is the literal's, and any other former is not.
fn another_struct(certifier: &Certifier, by: &By, literal: &Struct) -> bool {
    match by {
        By::Type(at) if let Subterm::StructType(StructType { name, .. }) = &**at => {
            *name != literal.name
        }
        _ => another_former(certifier, by),
    }
}

/// Eta at a function, by the lambda: a lambda against a *neutral* inhabitant, where the goal's type did not direct the comparison. The lambda's own telescope is opened at the domains it is annotated with, the neutral is applied to the same binders at the lambda's plicities, and the two are compared by a lookup, the codomain being stated nowhere.
///
/// [`compare`] fires this rule by the goal's type wherever that is a function type ([`eta_function`]); here the type is not at hand — a child compared by a lookup, as a stuck elimination's arm is — and the lambda says what the type would have. Without it conversion is no congruence there: an expansion equal to its neutral at the goal is refused once both sit under a stuck `match`, and the elaborator, which fires eta by the lambda at every goal, has accepted the pair by then.
///
/// **The invariant and the restriction are [`struct_eta`]'s.** Conversion is asked about two terms of one type, so `other` is a function of the lambda's type and applying it is typed; and the walk is taken against a neutral alone, the proxy for that invariant where nothing checks it.
fn function_eta(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    function: &Func,
    other: &Term,
) -> Result<bool, Error> {
    certifier.scoped(|certifier| {
        let mut cursor = function.telescope.cursor();
        while let Some((_, domain)) = cursor.entry() {
            certifier.advance_assumed(&mut cursor, &domain);
        }
        let body = cursor.body().expect("a cursor past every entry");
        let applied = Term::apply_marked(
            other.clone(),
            function.plicities().iter().copied().zip(cursor.into_args()),
        );

        by_lookup(certifier, pairs, &body, &applied)
    })
}

/// Eta at a record, by the literal: a tuple literal against a *neutral* inhabitant, each field compared by a lookup with the neutral's projection, under the invariant and the restriction [`function_eta`] has. [`compare`] fires the rule by the goal's type at a Σ ([`eta_tuple`]), and this is the same rule where no such type is at hand.
///
/// A literal with no field compares nothing and answers `true`, as an empty struct's does at [`struct_eta`]: `{}` has one inhabitant, and a neutral of the literal's type is it.
fn tuple_eta(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    literal: &Tuple,
    other: &Term,
) -> Result<bool, Error> {
    for (index, field) in literal.fields.iter().enumerate() {
        if !by_lookup(certifier, pairs, field, &Term::proj(other.clone(), index))? {
            return Ok(false);
        }
    }

    Ok(true)
}

/// Eta by a struct literal, where the goal's type does not project both sides first: a literal against a *neutral* inhabitant ([`neutral`]), projected field-wise and compared at the type the declaration gives each field. A `Prop`-sorted field converts by irrelevance without being compared at all, which the same telescope decides.
///
/// **What licenses the projection is an invariant about the callers, not the shape of `other`.** Conversion is only ever asked whether two terms *of one type* are equal: the entry point carries the type, every typed recursion passes the one its position assigns — a field's from this telescope, an argument's from its head's, an index's from the family's — and [`by_lookup`] discards the certifier's *knowledge* of that type without changing the fact. So `other` inhabits the struct type the literal is a value of, and eta for a single-constructor record — every inhabitant `x` equals `S { x.0, …, x.(n-1) }` — is what decides the pair.
///
/// That invariant is checked where the goal states a type and nowhere else. At a goal whose type is a former other than the literal's own struct, [`structural`] refuses the rule before it reaches here ([`another_struct`]). A goal compared by a lookup or by structure states none, and there the walk is restricted to neutrals as a proxy, not a second guarantee: a `Var` is as arbitrary a term as any other, so what the restriction buys is that a pair arriving from a caller that broke the invariant is unlikely to be *shaped* like an inhabitant — thin, and worth knowing it is thin, because an all-`Prop` or empty struct's field walk compares nothing and answers `true`.
fn struct_eta(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    literal: &Struct,
    other: &Term,
) -> Result<bool, Error> {
    // Through the checked handle: a literal at the wrong parameter count would otherwise reach `fields_at`, which opens the arity and asserts. Declining is conversion's own answer for a shape it cannot decide, and it is the right one here too.
    let Ok(at) = certifier.struct_at(&literal.name, &literal.universes, &literal.params) else {
        return Ok(false);
    };

    let fields = at.fields(certifier)?;
    let mut cursor = fields.cursor();
    for (index, field) in literal.fields.iter().enumerate() {
        let Some((_, type_)) = cursor.entry() else {
            return Ok(false);
        };
        cursor.advance(field.clone());

        if certifier.sort_of(&type_)?.is_prop() {
            continue;
        }

        let projection = Term::proj_struct(other.clone(), literal.name, index);
        // At the field's own declared type, which this walk is already holding: the declaration says what the field is, so comparing there is what lets eta fire on a *function*-typed field — a literal's lambda against the neutral's projection, which no head makes one. `/std/State`'s monad laws are the shape that needs it, `State/bind` building a literal whose one field is a lambda and the law's other side being a neutral `State`.
        if !at_type(certifier, pairs, &type_, field, &projection)? {
            return Ok(false);
        }
    }

    // The walk is driven by the literal's fields, so a literal shorter than the declaration ends it early; whether the telescope was consumed is what says the walk covered the type. Anything left standing is a field the neutral was never asked about, and accepting there would equate a malformed literal with any neutral at all.
    Ok(cursor.is_done())
}

/// The last chance before a structural refusal: grant each side the one definitional unfolding `force` withheld, and compare the results. A refusal when neither side has a folded recursive spelling to open.
///
/// The unfoldings are compared untyped, by a lookup, and by their structure where the two calls are heads, which an unfolding leaves them. Each retry opens a spelling whose spine may have *grown*; what stops an unproductive pair is that a pair of heads is unfolded against itself once ([`Pairs::unfold`]): where both sides are opened, the two heads are recorded for as long as the unfoldings are compared, and the same two met again there are apart where both re-stick ([`restuck`]), and unfolded again where one still takes its match apart. One pair is refused at the door: two instances of one group at unequal levels unfold to the same two instances, and [`rec_instances`] answers them before and after the unfolding, so a retry is granted only to heads it does not decide.
fn unfolded_retry(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    by: &By,
    this: &Term,
    that: &Term,
) -> Result<bool, Error> {
    curios_tracing::profile!("convert::unfolded_retry");
    if rec_instances(certifier, this.call_root(), that.call_root()) == Some(false) {
        return Ok(false);
    }
    let by = match by {
        By::Structure => By::Structure,
        By::Type(_) | By::Lookup => By::Lookup,
    };

    let left = unfold_spelling(certifier, this)?;
    let right = unfold_spelling(certifier, that)?;

    match (left, right) {
        (None, None) => Ok(false),
        (left, right) => {
            // Both sides opened is a pair unfolded against itself; one side opened against a term that has nothing to open is no pair, and ends where that term does.
            let pair = left.is_some() && right.is_some();
            let left = left.unwrap_or_else(|| this.clone());
            let right = right.unwrap_or_else(|| that.clone());

            // A `rec` block whose tail applies one of its members reaches `Apply(rec_proj)` only once that tail is opened, which is the unfolding just taken, so the guard is asked again of what it produced.
            if rec_instances(certifier, left.call_root(), right.call_root()) == Some(false) {
                return Ok(false);
            }

            if !pair {
                return compare(certifier, pairs, &by, &left, &right);
            }
            // Met again inside its own unfolding, the pair is apart where both unfoldings re-stick ([`restuck`]): the second unfolding poses what the first posed one binder further in. Where one takes its match apart, its unfolding is compared as the first was.
            let held = [(this.call_root().clone(), that.call_root().clone())];
            if pairs.unfolding_any(&held)
                && !(restuck(certifier, this, &left)? && restuck(certifier, that, &right)?)
            {
                return compare(certifier, pairs, &by, &left, &right);
            }
            if !pairs.unfold(this.call_root(), that.call_root()) {
                return Ok(false);
            }
            let outcome = compare(certifier, pairs, &by, &left, &right);
            pairs.refold();

            outcome
        }
    }
}

/// `Some(verdict)` when `this` and `that` are projections of one recursive group at the same member, differing in nothing but universe levels — the verdict is whether those levels are equal under the item's hypotheses. `None` for any other pair, which the structural rules judge.
///
/// This is the equation the `Instance` arm applies to its head, reaching one more head kind; a nominal node's levels compare by its family's variance instead (`Certifier::instances_eq`), and a projection keeps every level its group's unfolding holds here. Terms that differ in nothing but levels — [`Term::level_differences`], which counts a ground `Type 0` as a level and walks the pair's graph rather than its tree — denote one term in every instance satisfying the assumed constraints when each differing pair sits at depth zero and is mutually entailed under them. Nothing is erased: `wrap(Type 1)` against `wrap(Type 2)` refuses on the levels, `wrap(Type 0)` against `wrap(Type 1)` on the skeletons. What it does not decide is refused, the safe direction: `Type 0` against a `Type u` the hypotheses force to zero has two skeletons.
///
/// **Only the positions the group's unfolding holds tell two instances apart.** Two instances apart at a position no unfolding of the group holds — the least fixpoint of what its members' unfoldings hold ([`held_pairs`]) — unfold to terms apart only there, again and again, so they are one, and only the pairs at held positions are compared. That fixpoint is read only where a pair is apart under the hypotheses: equal pairs need no reading.
fn rec_instances(certifier: &mut ByValue, this: &Term, that: &Term) -> Option<bool> {
    let (Some((_, left)), Some((_, right))) = (this.as_rec_proj(), that.as_rec_proj()) else {
        return None;
    };

    if left != right {
        return None;
    }

    if this == that {
        return Some(true);
    }

    let differences = this.level_differences(that, |_| false, &())?;
    if differences
        .compared
        .iter()
        .all(|(this_level, that_level)| certifier.level_eq(this_level, that_level))
    {
        return Some(true);
    }

    let held = held_pairs(certifier, this, that)?;
    Some(
        held.iter()
            .all(|(this_level, that_level)| certifier.level_eq(this_level, that_level)),
    )
}

/// The type of two eliminations' scrutinee, in weak-head normal form, read by a lookup once the two are one term. `None` where no lookup types it, which leaves the arms' binders at the stand-in.
fn scrutinee_type(certifier: &mut ByValue, head: &Term) -> Result<Option<Term>, Error> {
    let Some(type_) = looked_up(certifier, head)? else {
        return Ok(None);
    };

    Ok(certifier.reduce_forced(type_).probed()?)
}

/// A binder opened at `type_`.
fn assumed(certifier: &mut ByValue, type_: &Term) -> Term {
    let binder = certifier.fresh(None);
    certifier.assume(&binder, type_);

    Term::free_var(&binder)
}

/// A cons arm's binders: the carrier's own domains.
fn cons_binders(certifier: &mut ByValue, carrier: &Carrier) -> Vec<Term> {
    carrier
        .cons_domains()
        .iter()
        .map(|domain| assumed(certifier, domain))
        .collect()
}

/// What `compare` reads of an arm of `tag`'s case opened at its payload: the payload at the constructor's telescope over the scrutinee's parameters, where a lookup typed the scrutinee as `family` and the family states a constructor of the arm's `arity`, and opaque binders otherwise. Those are assumed at the stand-in `Type`, which `Sort::of` reads like any recorded type: it is the least informative answer it can give a binder, so the stand-in can only lose an accepting rule, never gain one — `tests::irrelevance`'s `a_binders_stand_in_type_decides_a_goal_the_way_a_relevant_type_does` holds that, and the one exception it records.
fn compare_arm(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    family: Option<&InductAt>,
    tag: &Atom,
    arity: usize,
    compare: impl FnOnce(&mut ByValue, &mut Pairs, &[&Term]) -> Result<bool, Error>,
) -> Result<bool, Error> {
    let signature = family
        .and_then(|at| at.signature(certifier, tag).ok().flatten())
        .filter(|signature| signature.len() == arity);

    certifier.scoped(|certifier| {
        let payload = match signature {
            Some(signature) => {
                let mut cursor = signature.cursor();
                while let Some((_, field)) = cursor.entry() {
                    certifier.advance_assumed(&mut cursor, &field);
                }
                cursor.into_args()
            }
            None => opaque_binders(certifier, arity),
        };
        let refs = payload.iter().collect::<Vec<_>>();

        compare(certifier, pairs, &refs)
    })
}

fn opaque_binders(certifier: &mut ByValue, arity: usize) -> Vec<Term> {
    (0..arity)
        .map(|_| assumed(certifier, &Term::type_ground()))
        .collect()
}

/// Compare two stuck eliminations' arm sets up to conversion: matching variants and, case by case, the arm each takes there, a catch-all standing for every case its own arms do not write ([`paired`]).
///
/// Each arm's binders are opened at the types its position gives them, read off the left elimination, whose scrutinee and result the right one's have just been compared with: a constructor's arm at its telescope over the scrutinee's parameters, and a cons arm at its carrier's domains ([`cons_binders`]). So a proof an arm binds is one where the arm's body is compared, as it is where the arm was typed. Where no lookup typed the scrutinee, or its family states no constructor of the arm's arity, the arm keeps the stand-in ([`compare_arm`]). An arm's body is compared by a lookup: with its binders typed, a lookup reads what a type directs between two neutrals in it, a literal opens its own eta, and two literals are compared by their parts.
fn compare_cases(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    left: &Match,
    scrutinee: Option<&Term>,
    that: &Cases,
) -> Result<bool, Error> {
    match (&left.cases, that) {
        (
            Cases::Bool {
                false_case: this_false,
                true_case: this_true,
            },
            Cases::Bool {
                false_case: that_false,
                true_case: that_true,
            },
        ) => Ok(by_lookup(certifier, pairs, this_false, that_false)?
            && by_lookup(certifier, pairs, this_true, that_true)?),

        // A key one side writes no arm for is its catch-all's there, and every key neither writes is both catch-alls' ([`keys_paired`]).
        (
            Cases::Switch {
                keys: this_keys,
                default: this_default,
            },
            Cases::Switch {
                keys: that_keys,
                default: that_default,
            },
        ) => {
            let Some(compared) = keys_paired((this_keys, this_default), (that_keys, that_default))
            else {
                return Ok(false);
            };
            for (this, that) in compared {
                if !by_lookup(certifier, pairs, this, that)? {
                    return Ok(false);
                }
            }

            Ok(true)
        }

        // A catch-all stands for each constructor its own arms do not name, so it is compared with the arm the other writes for it ([`paired`]).
        (
            Cases::Induct {
                cases: this_cases,
                default: this_default,
                ..
            },
            Cases::Induct {
                cases: that_cases,
                default: that_default,
                ..
            },
        ) => {
            let family = match scrutinee.map(|type_| &**type_) {
                Some(Subterm::InductType(family)) => certifier.induct_at(family).ok(),
                _ => None,
            };
            let Some(compared) = paired(
                (this_cases, this_default.as_ref()),
                (that_cases, that_default.as_ref()),
                || Some(family.as_ref()?.tags(certifier).len()),
            ) else {
                return Ok(false);
            };
            for pair in compared {
                let family = family.as_ref();
                let converge = match pair {
                    Paired::Arms(tag, this_arm, that_arm) => {
                        let (this, that) = (this_arm.body(), that_arm.body());
                        if this.arity() != that.arity() {
                            return Ok(false);
                        }
                        compare_arm(
                            certifier,
                            pairs,
                            family,
                            tag,
                            this.arity(),
                            |c, p, payload| {
                                by_lookup(c, p, &this.open(payload), &that.open(payload))
                            },
                        )?
                    }
                    Paired::ArmAndDefault(tag, arm, default) => {
                        let arm = arm.body();
                        compare_arm(
                            certifier,
                            pairs,
                            family,
                            tag,
                            arm.arity(),
                            |c, p, payload| by_lookup(c, p, &arm.open(payload), default),
                        )?
                    }
                    Paired::DefaultAndArm(tag, default, arm) => {
                        let arm = arm.body();
                        compare_arm(
                            certifier,
                            pairs,
                            family,
                            tag,
                            arm.arity(),
                            |c, p, payload| by_lookup(c, p, default, &arm.open(payload)),
                        )?
                    }
                    Paired::Defaults(this, that) => by_lookup(certifier, pairs, this, that)?,
                };
                if !converge {
                    return Ok(false);
                }
            }

            Ok(true)
        }

        (Cases::FreeMonoid { carrier: this }, Cases::FreeMonoid { carrier: that }) => {
            match (this, that) {
                (
                    Carrier::Nat {
                        empty_case: this_empty,
                        cons_case: this_cons,
                    },
                    Carrier::Nat {
                        empty_case: that_empty,
                        cons_case: that_cons,
                    },
                ) => Ok(by_lookup(certifier, pairs, this_empty, that_empty)?
                    && certifier.scoped(|certifier| {
                        let o = cons_binders(certifier, this);
                        by_lookup(
                            certifier,
                            pairs,
                            &this_cons.open(&[&o[0]]),
                            &that_cons.open(&[&o[0]]),
                        )
                    })?),
                (
                    Carrier::Bytes {
                        empty_case: this_empty,
                        cons_case: this_cons,
                    },
                    Carrier::Bytes {
                        empty_case: that_empty,
                        cons_case: that_cons,
                    },
                ) => Ok(by_lookup(certifier, pairs, this_empty, that_empty)?
                    && certifier.scoped(|certifier| {
                        let o = cons_binders(certifier, this);
                        by_lookup(
                            certifier,
                            pairs,
                            &this_cons.open(&[&o[0], &o[1]]),
                            &that_cons.open(&[&o[0], &o[1]]),
                        )
                    })?),
                (
                    Carrier::List {
                        elem: this_elem,
                        empty_case: this_empty,
                        cons_case: this_cons,
                    },
                    Carrier::List {
                        elem: that_elem,
                        empty_case: that_empty,
                        cons_case: that_cons,
                    },
                ) => Ok(two_types(certifier, pairs, this_elem, that_elem)?
                    && by_lookup(certifier, pairs, this_empty, that_empty)?
                    && certifier.scoped(|certifier| {
                        let o = cons_binders(certifier, this);
                        by_lookup(
                            certifier,
                            pairs,
                            &this_cons.open(&[&o[0], &o[1]]),
                            &that_cons.open(&[&o[0], &o[1]]),
                        )
                    })?),
                _ => Ok(false),
            }
        }

        _ => Ok(false),
    }
}

/// Compare two telescopes: domains pairwise, opening one shared binder per position so both dependent tails speak of the same variable, then whatever the terminal clause decides.
///
/// Π and Σ differ *only* there — a function type's terminal is its codomain and must be compared, a record type's carries nothing — so the terminal clause is the only thing either caller states, and the shared-binder discipline every dependent comparison rests on is written once.
fn compare_binders<B: Bound>(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    this: Telescope<B>,
    that: Telescope<B>,
    terminal: impl FnOnce(&mut ByValue, &mut Pairs, B, B) -> Result<bool, Error>,
) -> Result<bool, Error> {
    certifier.scoped(|certifier| {
        let mut walk = Lockstep::new(&this, &that);

        loop {
            match walk.step() {
                Step::Entries { left, right, .. } => {
                    if !two_types(certifier, pairs, &left, &right)? {
                        return Ok(false);
                    }
                    certifier.advance_assumed(&mut walk, &left);
                }
                Step::Bodies(left, right) => return terminal(certifier, pairs, left, right),
                // Different arities. A function type is not curried in this representation, so this is a real mismatch rather than a shape to normalize.
                Step::Mismatch => return Ok(false),
            }
        }
    })
}

/// [`compare_binders`] for a Π or a λ, whose terminal is compared by `terminal`: a codomain as a type, and a body whose type nothing states by a lookup.
fn compare_telescope(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    this: Telescope<Term>,
    that: Telescope<Term>,
    terminal: &By,
) -> Result<bool, Error> {
    compare_binders(
        certifier,
        pairs,
        this,
        that,
        |certifier, pairs, left, right| compare(certifier, pairs, terminal, &left, &right),
    )
}

/// [`compare_binders`] for a Σ, whose terminal carries nothing.
fn compare_field_telescope(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    this: Telescope<()>,
    that: Telescope<()>,
) -> Result<bool, Error> {
    compare_binders(certifier, pairs, this, that, |_, _, (), ()| Ok(true))
}

/// A spine's arguments at the types its head assigns them, and by a lookup where it assigns none.
///
/// **The head's type is the typed context this position was said to lack.** A variable head carries one — it was assumed or declared at it — so the domains of its function type are what an argument inhabits, exactly as a struct's field telescope is what a field inhabits ([`compare_fields_at`]). Comparing there is what lets eta and irrelevance fire: `f(p)` against `f(q)` for two proofs of one proposition is discharged without reading either.
///
/// **What is left to a lookup.** A universe instance of a variable, a `rec` member and a stuck elimination carry a telescope as a variable does, and so does an application or a projection of one, whose type is the head's opened at its arguments or read off at its field (see [`spine_telescope`]). A head whose looked-up type is no function of this arity hands back none, and its arguments are compared by a lookup, which reads what their own types direct. Reading the type is a lookup rather than an inference, so a spine costs what it did.
///
/// The justification is the callers': every pair compared here is the corresponding children of two parents already shown convertible, so the two heads have one type and one telescope to assign.
fn compare_arguments(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    left: &Apply,
    right: &Apply,
) -> Result<bool, Error> {
    let Some(telescope) = spine_telescope(certifier, &left.head, left.arguments.len())? else {
        return compare_each(certifier, pairs, left.params(), right.params());
    };

    let this = left.params().cloned().collect::<Vec<_>>();
    let that = right.params().cloned().collect::<Vec<_>>();

    compare_fields_at(certifier, pairs, Some(telescope), &this, &that)
}

/// The function type a head was bound or declared at, opened for `arity` arguments — or `None` where the head names no type, or names one that is not a function of that arity.
///
/// The heads that name one are a variable, a universe instance of one, a projection of a `rec` group, whose member type the group carries, any other group, by its tail, a stuck elimination, whose result states it, and an operation, whose operands may, and an application or a record projection of such a head ([`names_a_type`]) — each read by [`ByValue::synth_neutral`], which is a lookup, a substitution and a reduction, and never reaches conversion. They are the heads the elaborator types a spine under, so `f(n)(p)` against `f(n)(q)` for two proofs meets irrelevance in both checkers or in neither.
fn spine_telescope(
    certifier: &mut ByValue,
    head: &Term,
    arity: usize,
) -> Result<Option<Telescope<Term>>, Error> {
    if !names_a_type(head) {
        return Ok(None);
    }
    let Some(type_) = certifier.synth_neutral(head)? else {
        return Ok(None);
    };

    let Subterm::FuncType(FuncType { telescope, .. }) =
        Term::unwrap_or_clone(certifier.reduce_forced(type_)?)
    else {
        return Ok(None);
    };

    match telescope.len() == arity {
        true => Ok(Some(telescope)),
        false => Ok(None),
    }
}

/// Whether `head` is a spine [`ByValue::synth_neutral`] may read a type for: a variable, a universe instance of one, a `rec` group or a projection of one, a stuck elimination or an operation, under any run of applications and projections.
fn names_a_type(head: &Term) -> bool {
    match &**head {
        Subterm::Var(var) => var.as_free().is_some(),
        Subterm::Instance(_) | Subterm::Match(_) | Subterm::Rec(_) | Subterm::Intrinsic(_) => true,
        Subterm::Apply(apply) => names_a_type(&apply.head),
        Subterm::Proj(proj) => names_a_type(&proj.head),
        _ => false,
    }
}

/// Compare two term sequences pairwise by a lookup. Length is part of the shape.
fn compare_each<'a>(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    this: impl ExactSizeIterator<Item = &'a Term>,
    that: impl ExactSizeIterator<Item = &'a Term>,
) -> Result<bool, Error> {
    if this.len() != that.len() {
        return Ok(false);
    }

    for (left, right) in this.zip(that) {
        if !by_lookup(certifier, pairs, left, right)? {
            return Ok(false);
        }
    }

    Ok(true)
}

/// Compare two field sequences at the types `telescope` assigns them, each `rest` opened at the left field's value — so a field at a proposition is discharged by irrelevance without being read, and a dependent field is compared at the type its predecessors determine. A telescope shorter than the fields, or none at all, leaves the remainder to a lookup, which can only refuse more. Length is part of the shape.
fn compare_fields_at<B: Bound>(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    telescope: Option<Telescope<B>>,
    this: &[Term],
    that: &[Term],
) -> Result<bool, Error> {
    if this.len() != that.len() {
        return Ok(false);
    }

    let mut cursor = telescope.as_ref().map(Telescope::cursor);
    for (left, right) in this.iter().zip(that) {
        let entry = cursor.as_ref().and_then(Cursor::entry);
        let by = match (entry, cursor.as_mut()) {
            (Some((_, type_)), Some(cursor)) => {
                cursor.advance(left.clone());
                By::Type(type_)
            }
            _ => By::Lookup,
        };
        if !compare(certifier, pairs, &by, left, right)? {
            return Ok(false);
        }
    }

    Ok(true)
}

/// The parts of `term` this checker's conversion compares at a proposition, by their identities (`curios_analysis::ReadsProofs`): an application's arguments at its head's telescope ([`spine_telescope`]), a constructor's parameters at its family's and its payload at its signature, a type former's parameters and indices at its arity and a struct literal's fields at the declaration's field telescope, each opened at the parts before it, and an operation's operands at its signature — the types [`compare_arguments`], [`induct_type_args`], [`params_at`], the literals' arms of [`compare`] and the shared congruence compare each at, where irrelevance discharges a part unread. Empty where no lookup types the parts.
pub fn proof_parts(certifier: &mut ByValue, term: &Term) -> Result<Vec<usize>, Error> {
    match &**term {
        Subterm::Apply(apply) => {
            let telescope = spine_telescope(certifier, &apply.head, apply.arguments.len())?;
            let arguments = apply.params().cloned().collect::<Vec<_>>();
            at_a_proposition(certifier, telescope, &arguments)
        }
        Subterm::Variant(variant) => {
            let params = induct_params(certifier, &variant.name, &variant.universes);
            let mut proofs = at_a_proposition(certifier, params, &variant.params)?;
            let telescope = certifier
                .induct_at_params(&variant.name, &variant.universes, &variant.params)
                .ok()
                .and_then(|at| at.signature(certifier, &variant.tag).ok().flatten());
            proofs.extend(at_a_proposition(certifier, telescope, &variant.payload)?);
            Ok(proofs)
        }
        // The parameters at the family's arity, then the indices at the telescope it terminates in, opened at the parameters: the types `induct_type_args` compares each at.
        Subterm::InductType(family) => {
            let Some(arity) = induct_params(certifier, &family.name, &family.universes) else {
                return Ok(Vec::new());
            };
            let mut cursor = arity.cursor();
            let mut proofs = Vec::new();
            for param in &family.params {
                let Some((_, type_)) = cursor.entry() else {
                    return Ok(proofs);
                };
                cursor.advance(param.clone());
                if certifier.sort_of(&type_)?.is_prop() {
                    proofs.push(param.identity());
                }
            }
            proofs.extend(at_a_proposition(certifier, cursor.body(), &family.indices)?);
            Ok(proofs)
        }
        Subterm::StructType(structure) => {
            let params = struct_params(certifier, &structure.name, &structure.universes);
            at_a_proposition(certifier, params, &structure.params)
        }
        Subterm::Struct(record) => {
            let telescope = certifier
                .struct_at(&record.name, &record.universes, &record.params)
                .ok()
                .and_then(|at| at.fields(certifier).ok());
            at_a_proposition(certifier, telescope, &record.fields)
        }
        Subterm::Intrinsic(operation) => {
            let signature = operation.signature(&certifier.syntax());
            let mut proofs = Vec::new();
            for (operand, typed) in operation.operands().into_iter().zip(&signature.operands) {
                if let Operand::At(type_) = typed
                    && certifier.sort_of(type_)?.is_prop()
                {
                    proofs.push(operand.identity());
                }
            }
            Ok(proofs)
        }
        _ => Ok(Vec::new()),
    }
}

/// Which of `parts` `telescope` types at a proposition, each entry opened at the parts before it, by their identities.
fn at_a_proposition<B: Bound>(
    certifier: &mut ByValue,
    telescope: Option<Telescope<B>>,
    parts: &[Term],
) -> Result<Vec<usize>, Error> {
    let Some(telescope) = telescope else {
        return Ok(Vec::new());
    };
    let mut cursor = telescope.cursor();
    let mut proofs = Vec::new();
    for part in parts {
        let Some((_, type_)) = cursor.entry() else {
            break;
        };
        cursor.advance(part.clone());
        if certifier.sort_of(&type_)?.is_prop() {
            proofs.push(part.identity());
        }
    }

    Ok(proofs)
}

/// Whether `this` and `that` convert, compared by a lookup, as reduction asks of two terms it holds stuck: a comparison of its own, inside no unfolding of the goal reduction was serving. A refusal that is no exhaustion of the budget — a term the certifier cannot compare — is that they are not known to: a question only widens what reduction sees.
pub fn held_one(certifier: &mut ByValue, this: &Term, that: &Term) -> Result<bool, ReduceError> {
    Ok(by_lookup(certifier, &mut Pairs::default(), this, that)
        .probed_refusal()?
        .unwrap_or(false))
}

impl ByValue<'_, '_> {
    /// Whether `term` is the scrutinee of the equation at `index`, whose reduced spelling is `key` and whose case value is `value`, as reduction asks conversion of two stuck forms that are no operations of the algebra: the second of the four questions a judgment's reduction asks (`documentation/design/soundness/a-question-reduction-asks-is-answered-by-plain-reduction.md`), beside [`asked_classes`], [`asked_within`] and [`unread_payload`].
    ///
    /// Compared in the view the spelling was settled in ([`ByValue::settling`]): under its own equation the key reduces to the case value, and nothing would convert with it.
    ///
    /// **Two calls apart in their head's instance alone are asked about by their arguments** where the case value holds no type, as the elaborator asks them (`curios_analysis::one_up_to_instances`): an instance is no part of such a value. Where the value may hold a type, the elaborator committed the two instances one, and they are compared whole at the levels they closed at.
    pub(crate) fn asked_scrutinee(
        &mut self,
        index: usize,
        term: &Term,
        key: &Term,
        value: &Term,
    ) -> Result<bool, ReduceError> {
        curios_tracing::profile!("certifier::asked_scrutinee");
        let height = self.refinement_height();
        self.plainly(|certifier| {
            certifier.settling(index, height, |certifier| match holds_no_type(value) {
                true => one_up_to_instances(term, key, &mut |this, that| {
                    held_one(certifier, this, that)
                }),
                false => held_one(certifier, term, key),
            })
        })
    }
}

/// Which of `atoms` are one, as reduction asks of a stuck form beside an equation's scrutinee: each compared with the representative of every class opened before it, by plain reduction ([`ByValue::plainly`]).
pub fn asked_classes(certifier: &mut ByValue, atoms: &[Term]) -> Result<Classes, ReduceError> {
    curios_tracing::profile!("convert::asked_classes");
    certifier.plainly(|certifier| Classes::of(atoms, |this, that| held_one(certifier, this, that)))
}

/// The atoms a stuck fold still has to class, classed among what its operands' classifications kept, as [`asked_classes`] classes a stuck fold's atoms.
pub fn asked_within(certifier: &mut ByValue, within: &mut Within) -> Result<(), ReduceError> {
    curios_tracing::profile!("convert::asked_classes");
    certifier.plainly(|certifier| within.class(|this, that| held_one(certifier, this, that)))
}

/// What the instance a match states says of a match with one arm: the instance, the one the arm's constructor builds at the payload its indices state, and that payload.
struct Stated {
    type_: Term,
    built: Term,
    payload: Vec<Term>,
}

/// What `stated`, the instance a match states that it eliminates ([`Cases::stated`]), says of `tag`'s payload: the payload its indices state, where it is an instance of a proposition whose indices pin every component. `None` where it is no such instance.
///
/// **Nothing is read but the match.** The instance is the term's own, so what it says moves with a substitution into the term and with nothing else: no binder is looked up, and a scrutinee an arm re-types under its own name is a match that states another instance. Typing holds the instance to the scrutinee's own type where it types the match (`infer`), and a match no judgment typed is, by this reading, a spelling of its arm at the payload it states, as any term standing unchecked in a type position is what it reduces to.
fn stated(
    certifier: &mut ByValue,
    stated: &Term,
    tag: &Atom,
) -> Result<Option<Stated>, ReduceError> {
    let type_ = certifier.reduce_forced(stated.clone())?;
    let Subterm::InductType(family) = &*type_ else {
        return Ok(None);
    };
    let Ok(at) = certifier.induct_at(family) else {
        return Ok(None);
    };
    if !matches!(
        &**at.result_sort(),
        Subterm::Sort(curios_core::Sort {
            quality: Quality::Prop,
            level: _
        })
    ) {
        return Ok(None);
    }
    let Ok(Some(signature)) = at.signature(certifier, tag) else {
        return Ok(None);
    };

    let binders = (0..signature.len())
        .map(|_| certifier.fresh(None))
        .collect::<Vec<_>>();
    let opened = binders.iter().map(Term::free_var).collect::<Vec<_>>();
    let targets = case_target_indices(signature, &opened);
    let Some((payload, indices)) = pinned_instance(&binders, &targets, &family.indices) else {
        return Ok(None);
    };
    let built = Term::induct_type_at(
        family.name,
        family.universes.clone(),
        family.params.clone(),
        indices,
    );

    Ok(Some(Stated {
        type_,
        built,
        payload,
    }))
}

/// What a match with one arm and no catch-all ([`Cases::sole_arm`]) binds, its scrutinee not reduced: `None` where the rule does not speak and the scrutinee is reduced as for any other match, the payload where the match fires, and no payload where it stands.
///
/// The instance the match states says the payload ([`stated`]), and the instance the constructor builds at it is put beside the stated one: where the two are one the proof can be no other value, and the match is its arm at that payload. The certifier's conversion decides it, as reduction asks of a missed equation; plain reduction asks nothing and holds the two to one spelling.
pub fn unread_payload(
    certifier: &mut ByValue,
    instance: &Term,
    tag: &Atom,
) -> Result<Option<Option<Vec<Term>>>, ReduceError> {
    let Some(Stated {
        type_,
        built,
        payload,
    }) = stated(certifier, instance, tag)?
    else {
        return Ok(None);
    };

    let fires = match certifier.plain() {
        true => built == type_,
        false => certifier.plainly(|certifier| held_one(certifier, &type_, &built))?,
    };

    Ok(Some(fires.then_some(payload)))
}

/// [`unread_payload`] for a closed match, which is asked nothing: a closed proof of a family with one constructor is that constructor, so the stated instance's indices are the constructor's. What the closed machine binds an arm's payload to ([`ClosedHost::stated_payload`](curios_core::ClosedHost::stated_payload)).
pub fn stated_payload(
    certifier: &mut ByValue,
    instance: &Term,
    tag: &Atom,
) -> Result<Option<Vec<Term>>, ReduceError> {
    Ok(stated(certifier, instance, tag)?.map(|stated| stated.payload))
}
