//! Checking a whole program: definitions in order, each brought into scope for the ones that follow.
//!
//! A module is a sequence of top-level items, and a certifier run over one is just that sequence walked in order. Each item's type is checked to be a type, its body checked against that type, and only then is the name defined — so an item can never depend on itself except as a recursion, and a later item sees exactly the earlier ones.
//!
//! The order is load-bearing and it is the module's, not a convenience. A definition placed after its use would go unnoticed by a checker that seeded every name up front; here it is an [`Unbound`](crate::Error::Unbound).
//!
//! # This module does not know what a module is
//!
//! `Module` is `curios-core`'s, and nothing here names it: what lives here is the *rule* for an item — check, then define — while `recheck.rs` walks the representation and hands each item's parts down. That keeps the rule free of the elaborator's export metadata, islands, and roots, none of which bear on whether a term is well-typed. The totality an item carries does bear on it, but not here — `obligation.rs` is where it is read.

#[cfg(test)]
mod definition_tests;
#[cfg(test)]
mod induct_tests;
#[cfg(test)]
mod struct_tests;
#[cfg(test)]
mod test_support;
#[cfg(test)]
mod walk_tests;

use {
    super::{Certifier, Counted, Error, Sort, carries_information, check, infer_type, witness},
    crate::bears_proof,
    curios_analysis::{blocker, group_totality, yields_a_sort_where},
    curios_core::{
        Bound, Build, DefinitionKind, Entry, Free, Global, InductDecl, Probe, Quality, RecGroup,
        Recursion, RecursionAt, Reducer, StructDecl, Subterm, Telescope, Term, UniverseContext,
        Universes, instantiate_qualities,
    },
    curios_tracing::profile,
};

/// Judge a declaration at every assignment of the sorts `universes` leaves to its caller, the budget restored and the declaration's constraints assumed for each.
///
/// **A declaration generic in a sort is judged at each sort a use can state, and never at the parameter.** Every rule that reads a sort reads which of `Prop` and `Type` it is — irrelevance, the elimination guard, eta, the obligation an erased position carries — and each has its own safe answer for a sort that states neither. So `judge` is handed the assignment and reads the declaration's terms at it ([`at_sorts`]): what it judges holds no parameter, a store keyed by a term holds each term at one sort, and a use at any instance stands at an assignment that was judged. That is two to the count judgments, which [`UniverseContext::QUALITY_LIMIT`] bounds.
///
/// A refusal names the assignment it was reached at. A declaration that leaves no sort open is judged once, as it stands, and its refusal is its own.
fn at_every_sort(
    certifier: &mut Certifier,
    universes: &UniverseContext,
    mut judge: impl FnMut(&mut Certifier, &[Quality]) -> Result<(), Error>,
) -> Result<(), Error> {
    if universes.quality_count > UniverseContext::QUALITY_LIMIT {
        return Err(Error::TooManySorts {
            stated: universes.quality_count,
        });
    }

    for sorts in Quality::assignments(universes.quality_count) {
        certifier.restore_budget();
        certifier.assume_universes(universes);

        judge(certifier, &sorts).map_err(|refusal| match sorts.is_empty() {
            true => refusal,
            false => Error::AtSorts {
                sorts: sorts.clone(),
                refusal: Box::new(refusal),
            },
        })?;
    }

    Ok(())
}

/// `value` at one assignment of the sorts its declaration leaves open: as it stands where the declaration leaves none.
pub fn at_sorts<B: Bound>(value: &B, sorts: &[Quality]) -> B {
    match sorts.is_empty() {
        true => value.clone(),
        false => instantiate_qualities(value, sorts),
    }
}

/// Check `name : type_ = body`, then bring it into scope.
///
/// The budget is restored first: each item gets the whole of it, so one expensive definition cannot starve the next.
///
/// A definition polymorphic in a level is checked *generically*, at its own parameters rather than at any instance. That is the right reading — a scheme is valid exactly when its body checks with its parameters held abstract — and it is also the only one available, since the certifier sees no use sites. One that leaves a sort to its caller is checked at every assignment of them ([`at_every_sort`]), and stored as it is stated: an occurrence states the sorts with the levels, and reads the type and the body at them.
///
/// What this check states of the definition, by its own reading, and defines it by ([`Stated`]): whether it is a proof a declaration wrote — one introduced as [`DefinitionKind::Authored`] whose type is a proposition at every assignment of its sorts, which the sort this check types the statement at answers with nothing run — and the sort its value inhabits, where its type is written as a sort, its value is no proof, and every assignment reaches one sort.
pub fn check_definition(
    certifier: &mut Certifier,
    name: &Global,
    kind: &DefinitionKind,
    type_: &Term,
    body: &Term,
    universes: &UniverseContext,
) -> Result<Stated, Error> {
    let stated = stating(certifier, kind, type_, body, true, universes)?;
    define_as_stated(
        certifier,
        name,
        type_,
        body,
        stated.proof,
        stated.value_sort.as_ref(),
        universes,
    )?;

    Ok(stated)
}

/// [`check_definition`]'s statements of a definition whose verdict a record vouches for, the walk judging nothing of it: the same questions, its body not checked, and the name defined by them. The positions typing its type recorded are dropped, the record vouching for them, and one the budget left unclassified refuses the statement, as it refuses a judgment.
pub fn state_definition(
    certifier: &mut Certifier,
    name: &Global,
    kind: &DefinitionKind,
    type_: &Term,
    body: &Term,
    universes: &UniverseContext,
) -> Result<Stated, Error> {
    let stated = stating(certifier, kind, type_, body, false, universes);
    let recorded = certifier.take_checked();
    let stated = stated?;
    if let Some(error) = recorded.failure {
        return Err(error);
    }
    define_as_stated(
        certifier,
        name,
        type_,
        body,
        stated.proof,
        stated.value_sort.as_ref(),
        universes,
    )?;

    Ok(stated)
}

/// What a definition of `kind` at `type_` and of `body` is stated, at every assignment of its sorts, its body checked against its type there where `checking`.
fn stating(
    certifier: &mut Certifier,
    kind: &DefinitionKind,
    type_: &Term,
    body: &Term,
    checking: bool,
    universes: &UniverseContext,
) -> Result<Stated, Error> {
    let mut proof = matches!(kind, DefinitionKind::Authored);
    let sorted = matches!(&**type_, Subterm::Sort(_));
    let mut reached = Vec::new();
    at_every_sort(certifier, universes, |certifier, sorts| {
        let (type_, body) = (at_sorts(type_, sorts), at_sorts(body, sorts));
        proof &= infer_type(certifier, &type_)?.is_prop();
        if checking {
            check(certifier, &body, &type_)?;
        }
        if sorted {
            reached.push(Sort::of(certifier, &body).probed()?.map(Sort::term));
        }

        Ok(())
    })?;
    let value_sort = match proof {
        true => None,
        false => agreed(reached),
    };

    Ok(Stated { proof, value_sort })
}

/// What the certifier states of a definition it judged beside its terms ([`check_definition`]): whether it is a proof, whose body no judgment after its own check unfolds, and the sort its value inhabits, which a judgment asking a binder of the name its sort reads unreduced.
pub struct Stated {
    pub proof: bool,
    pub value_sort: Option<Term>,
}

/// The one sort every assignment reached, where each reached one and they are one: a sort stated generically holds at every assignment only where none of them moves it.
fn agreed(reached: Vec<Option<Term>>) -> Option<Term> {
    let mut reached = reached.into_iter();
    let first = reached.next()??;

    reached
        .all(|sort| sort.as_ref() == Some(&first))
        .then_some(first)
}

/// Bring `name : type_` into scope as its definition states it: unfolding to `body`, with the sort its value inhabits where it states one, or to nothing where it is `withheld` — a proof, whose body its own check read and no judgment after it does, or a definition whose item's recursion does not descend, which no checker unfolds. A refused definition stands the same way, so what a name is to the rest of a walk is what it is to a walk over a unit that mounts this one.
pub fn define_as_stated(
    certifier: &mut Certifier,
    name: &Global,
    type_: &Term,
    body: &Term,
    withheld: bool,
    value_sort: Option<&Term>,
    universes: &UniverseContext,
) -> Result<(), Error> {
    match withheld {
        true => certifier.declare(name, type_, universes),
        false => certifier.define_sorted(name, type_, body, value_sort, universes),
    }
}

/// Bring member `index` of `recursion` into scope under its name, as what its check stated of it has it read: `withheld`, a proof's or a member's of a recursion that does not descend, it has a type and nothing to unfold to.
pub fn define_member(
    certifier: &mut Certifier,
    recursion: &Recursion,
    index: usize,
    withheld: bool,
    universes: &UniverseContext,
) -> Result<(), Error> {
    let member = recursion.definition(index, universes.identity_instance());
    match withheld {
        true => certifier.declare(&recursion.names()[index], &member.type_, universes),
        false => certifier.define_member(member, universes),
    }
}

/// The recursion `group` is, its members declared under the names `members` gives them.
pub fn recursion_of(members: &[(Global, &DefinitionKind)], group: &RecGroup) -> Recursion {
    Recursion::new(
        members.iter().map(|(name, _)| *name).collect(),
        group.clone(),
    )
}

/// What [`check_rec_group`] decided of a top-level group: which members are proofs, and whether its recursion does not descend, for which every member unfolds to nothing.
pub struct CheckedGroup {
    pub proofs: Vec<bool>,
    pub unfounded: bool,
}

/// Check every member of `group` against its declared type, and what the group states of its own descent.
///
/// Each member is assumed under a *fresh binder identity* rather than opened over the group's own folded spelling. A member occurrence inside a body is then an ordinary local, gated by the scope stack like every other binder — which is what stops a body from naming a group nothing ever checked, and what stops checking a body from re-entering the check it is already inside.
///
/// Member *signatures* are checked at that opaque spelling too, and bodies at the folded one. See the note in the body for what each phase needs and what goes wrong when either takes the other's.
///
/// **What a group states is what its reductions read.** A group states whether it descends ([`RecGroup::descends`]), reduction unfolds the members of one that does and of no other, and this is the one place the statement is held to the group: a group that states a descent its calls do not close to is refused, so a group past its check unfolds only where it terminates, wherever its node is carried. Stating nothing is no fault: recursion is general by design, and the obligation that keeps it sound is positional and whole-module — see `documentation/design/soundness/totality-of-the-erased-program.md`. What *is* asked here is the local gate: a member whose type yields a sort must be of a group that states its descent, since typing reads a type's value; a proof's descent is proof totality's, whose obligation refuses `let f : False = f`.
fn check_group(
    certifier: &mut Certifier,
    group: &RecGroup,
    recursion: &Recursion,
    universes: &UniverseContext,
    sorts: &[Quality],
) -> Result<(), Error> {
    // The members' names, at the item's own levels: at the sorts it is checked at where a body reads a member by value, and at its sort parameters where a position is recorded, which stands for every assignment.
    let named = recursion.at(Universes {
        qualities: sorts.to_vec(),
        ..universes.identity_instance()
    });
    let stated = recursion.at(universes.identity_instance());
    // The group binds its members, so a term of its own that names one as a declaration names what nothing has declared yet. Refused before any is typed: the names stand for the members while the bodies are ([`Certifier::open_recursion`]), and a call made through one, no binder's, would be recorded nowhere, so a proof calling itself so would be one that ends.
    for member in group.iter() {
        for written in [member.type_.body(), member.body.body()] {
            if let Some(name) = written.first_declaration(|name| recursion.names().contains(name)) {
                return Err(Error::Undeclared(name));
            }
        }
    }
    // A group carries no universe context of its own, so there is nothing to decide here and nothing to assume: its members' level and quality parameters are the enclosing declaration's, whose context `certify_definitions` decided closed and satisfiable before this walk assumed it, and whose sorts `at_every_sort` judges this group at every assignment of.
    certifier.scoped(|certifier| {
        // Typed as written, so a `let` around the group is a local at its stated type, as it is anywhere else, and what the group's own record, its descent, its members' values and its refusals read of it is read by value.
        let read = group.map_members(|member| certifier.by_value(member));

        // Signatures first, then what the group states, then bodies, and no member is read by value before the statement is held to.
        //
        // A member's *type* may name the group: in `T(n : Nat) -> Type …` beside `val : T(2)`, a sibling computes `val`'s type. [`RecGroup::member_type`] hands that type back opened over the group's own folded spelling, so inferring its sort unfolds `T`, walks back into the group, and re-enters this very check without bound — aborting the process rather than refusing a term. Opened over the assumptions minted here instead, `T` is opaque and `T(2)` is a stuck neutral whose type is `Type`, which is all a sort check needs. Each member is assumed at its type so opened, and its body is checked at it.
        //
        // A body needs a sibling's value: `val = 3` type-checks only because `T(2)` *reduces* to `Nat`. So once every signature is checked, a group that states it descends is graded whole (`group_totality`), and from then on a member's local unfolds in reduction to its declaration's name (`Calls::member_value`), held provisionally ([`Certifier::open_recursion`]). It is graded before any body is typed, so a body reads a sibling written after it; a member unfolds before its own body is typed, and the group's acceptance waits on typing it. The locals keep their names, so a call is recorded and kept from the memo as it was, and only a reduct spells the declarations.
        //
        // Agda type-checks a mutual block reading its siblings' definitions before its termination check runs, and may loop there; the grading is a termination check taken first. Coq forbids the question outright — its `Fix` rule checks each `A_i` in a context without the fixpoint names — which is a language restriction rather than a rule this certifier could adopt while a recursion may be inductive-recursive.
        let names = (0..group.length())
            .map(|_| certifier.fresh(None))
            .collect::<Vec<_>>();

        let members = names.iter().map(Term::free_var).collect::<Vec<_>>();
        let refs = members.iter().collect::<Vec<_>>();
        let types = group
            .iter()
            .map(|member| member.type_.open(&refs))
            .collect::<Vec<_>>();
        let bodies = group
            .iter()
            .map(|member| member.body.open(&refs))
            .collect::<Vec<_>>();
        // Where the positions the signatures and bodies record begin, each holding a member as the local it is assumed at.
        let since = certifier.positions_recorded();

        // Assumed before any signature is checked, because one member's type may name any other. A type not yet known to be a type is assumed only for the span of this scope: an ill-sorted one refuses the group below, and `scoped` retracts every assumption on the way out.
        for (name, type_) in names.iter().zip(&types) {
            certifier.assume(name, type_);
        }

        for type_ in &types {
            infer_type(certifier, type_)?;
        }

        // The statement is held to twice: here, before anything reads a member by value, by the walk both checkers find a group's calls by; and once the bodies are typed, by the calls typing found (`Certifier::close_group`).
        //
        // The bodies are where the group's calls are: each one the walk types is recorded, graded under the arms around it, against the parameters the body's leading lambdas bind (see `certifier::calls`).
        certifier.open_group(&read, &names);
        let overstated = || Error::StatesDescent {
            type_: Box::new(named.member_type(0)),
        };
        if group.descends() {
            if !group_totality(certifier, &read)?.is_total() {
                return Err(overstated());
            }
            certifier.open_recursion(recursion, universes);
            certifier.read_members((0..named.length()).map(|index| named.name(index)).collect());
        } else {
            // A group owes descent where a member's type yields a sort: a proof's is proof totality's, the obligation's alone. A type stuck on a member may be a sort once that member's value is, which nothing will read, so it owes descent as well.
            let names_a_member = |reduced: Option<&Term>| {
                reduced.is_none_or(|reduced| {
                    blocker(reduced)
                        .is_some_and(|leaf| names.iter().any(|name| leaf.mentions_free(name)))
                })
            };
            let types = read
                .iter()
                .map(|member| member.type_.open(&refs))
                .collect::<Vec<_>>();
            for (index, type_) in types.iter().enumerate() {
                if yields_a_sort_where(certifier, type_, &names_a_member)? {
                    // Named as the rest of the certifier spells the member.
                    return Err(Error::NotDescending {
                        type_: Box::new(named.member_type(index)),
                    });
                }
            }
            // What a proof concludes of a member it concludes of any function of its type, since no reduction opens it: where the type has a value, of one that returns.
            for (index, type_) in types.iter().enumerate() {
                if witness(certifier, type_)?.is_none() {
                    return Err(Error::NoValue {
                        member: named.names()[index],
                        type_: Box::new(named.member_type(index)),
                    });
                }
            }
        }

        for (index, (body, type_)) in bodies.iter().zip(&types).enumerate() {
            certifier.begin_member(index);
            check(certifier, body, type_)?;
        }
        if !certifier.close_group(&read) {
            return Err(overstated());
        }
        // A member stands in its recursion's own signatures and bodies as a local, which names nothing, so a position there is read as it stands outside the recursion, as the elaborator's positions spell it: by its declaration, which a proof reaches only where its reduct still names it and whose call it reads by what the item files of it.
        let outside = (0..stated.length())
            .map(|index| stated.name(index))
            .collect::<Vec<_>>();
        certifier.close_over_group(since, &names, &outside);

        Ok(())
    })
}

/// Run `judge` over one assignment of a recursion's sorts and then hold its members under their names no longer ([`Certifier::open_recursion`]), on every path out: past its judgment a refused recursion is held under no name its check gave it.
fn holding_a_recursion<T>(
    certifier: &mut Certifier,
    judge: impl FnOnce(&mut Certifier) -> Result<T, Error>,
) -> Result<T, Error> {
    let judged = judge(certifier);
    certifier.close_recursion();

    judged
}

/// Whether each member of `recursion` is a proof at the assignment `sorts`, joined to what `proofs` says of the assignments before it. Asked while the members stand under their names, since the type of one may be a sibling's call.
fn state_proofs(
    certifier: &mut Certifier,
    recursion: &RecursionAt,
    sorts: &[Quality],
    proofs: &mut [bool],
) -> Result<(), Error> {
    for (index, proof) in proofs.iter_mut().enumerate() {
        *proof = *proof && bears_proof(certifier, &at_sorts(&recursion.member_type(index), sorts))?;
    }

    Ok(())
}

/// Check a top-level recursive group, then bring every member into scope under the name it is exported as.
///
/// Each member is assumed at its declared type while every body is checked, so a member may call itself and its siblings. `members` parallels the group's members positionally, each the name it is exported as with the kind it was introduced as; an export is defined as the member it names, which is what a later item's occurrence of it reduces through, and one this check states a proof — introduced as [`DefinitionKind::Authored`], at a type that is a proposition at every assignment of its sorts — reduces through nothing. What it states of each member is handed back, in member order.
///
/// Totality is not decided here. Recursion is general by design, and the obligation that keeps it sound is positional and whole-module — see `documentation/design/soundness/totality-of-the-erased-program.md`.
///
/// A group that leaves a sort to its caller is judged at every assignment of them ([`at_every_sort`]), the group read at each, and defined as it is stated. What it states of its descent is held to at each.
pub fn check_rec_group(
    certifier: &mut Certifier,
    members: &[(Global, &DefinitionKind)],
    group: &RecGroup,
    universes: &UniverseContext,
) -> Result<CheckedGroup, Error> {
    let mut proofs = members
        .iter()
        .map(|(_, kind)| matches!(kind, DefinitionKind::Authored))
        .collect::<Vec<_>>();
    let recursion = recursion_of(members, group);
    let stated = recursion.at(universes.identity_instance());
    at_every_sort(certifier, universes, |certifier, sorts| {
        let at;
        let group = match sorts.is_empty() {
            true => group,
            false => {
                // A member's quality parameters are the declaration's, so an assignment reaches them as it reaches every other term of the item.
                at = group.map_members(|body| instantiate_qualities(body, sorts));
                &at
            }
        };

        holding_a_recursion(certifier, |certifier| {
            check_group(certifier, group, &recursion, universes, sorts)?;

            state_proofs(certifier, &stated, sorts, &mut proofs)
        })
    })?;
    // An item whose recursion does not descend is `Unfounded` whole (`Totals::locally`), every member unfolding to nothing from here on: a sibling's body reaches a looping member through the group's own spelling.
    let unfounded = !group.descends();

    for (index, proof) in proofs.iter().enumerate() {
        define_member(certifier, &recursion, index, *proof || unfounded, universes)?;
    }

    Ok(CheckedGroup { proofs, unfounded })
}

/// [`check_rec_group`]'s statements of a group whose verdict a record vouches for, the walk judging nothing of it: which members are proofs, at every assignment of its sorts, and each export defined by them, with no value where the record calls the group `unfounded`.
pub fn state_rec_group(
    certifier: &mut Certifier,
    members: &[(Global, &DefinitionKind)],
    group: &RecGroup,
    universes: &UniverseContext,
    unfounded: bool,
) -> Result<Vec<bool>, Error> {
    let recursion = recursion_of(members, group);
    let stated = recursion.at(universes.identity_instance());
    let mut proofs = members
        .iter()
        .map(|(_, kind)| matches!(kind, DefinitionKind::Authored))
        .collect::<Vec<_>>();
    at_every_sort(certifier, universes, |certifier, sorts| {
        holding_a_recursion(certifier, |certifier| {
            if !unfounded {
                certifier.open_recursion(&recursion, universes);
            }

            state_proofs(certifier, &stated, sorts, &mut proofs)
        })
    })?;
    for (index, proof) in proofs.iter().enumerate() {
        define_member(certifier, &recursion, index, *proof || unfounded, universes)?;
    }

    Ok(proofs)
}

/// What a well-formed `induct` registry entry asserts — the whole statement, under the declaration's own universe hypotheses.
///
/// A registry entry is not an ordinary term. The typing rules consult it as an *oracle*: `Sort::of` reads `result_sort` and that decides irrelevance, `infer` on a `Variant` reads a constructor's signature, and the arm rule and index inversion read its targets. So the entry is a premise of judgments rather than an object of one, and what it asserts has to be written down somewhere. This is that place.
///
/// # The clauses
///
/// 1. Its universe context is closed and satisfiable — `universe_verdict`, run before anything is assumed.
/// 2. It carries no elaboration residue: no `Metavar` node, no level holding an unsolved universe metavariable — `induct_residue`.
/// 3. Its `result_sort` is a *literal* sort — `check_declared_sort`. See the note below on why literal, and not merely something that reduces to one.
/// 4. Every domain of its arity is a type — `check_arity`, which reaches the parameters as well as the indices, and so covers a family with no constructors at all.
/// 6. Every constructor domain is well-sorted and sits at or below the family's declared level, with one rung of slack for the parameters — `check_signature`. This is the clause that keeps an inductive from containing the universe it lives in.
/// 7. Every constructor states as many index targets as the family declares indices — `check_case_counts`.
/// 8. Every index target inhabits the index telescope at the family's parameters — `check_constructed`. A target is read by inversion and by the arm rule, so this is the judgment that types it.
/// 10. The declaration is strictly positive modulo polarity. That one is *deliberately* not here: the occurrence relation closes transitively across declarations, so it is decided over the whole set at once by [`positivity_vectors`](curios_analysis::positivity_vectors) rather than per entry.
/// 11. Its variance vector calls no universe level irrelevant that a constructor payload, index target or index type mentions, except through a position itself irrelevant. Not here either, and for clause 10's reason: a level's variance composes through the families a telescope reaches, so a declaration's vectors are computed together by [`variance_vectors`](curios_analysis::variance_vectors) in `recheck`, which files them, compares two instances by them from then on, and refuses a carried vector that claims an irrelevance past them.
///
/// # What is unspellable rather than checked
///
/// The agreements here need no clause because they cannot be violated. The indices are the terminal of the parameter telescope, so "the index telescope leads with the parameters" cannot fail. A family's cases are under distinct tags, which its sequence of cases holds where it is made ([`Constructors`](curios_core::Constructors)), so a repeated tag, which would hide the case behind it from every reader, cannot be written. And a constructor's signature terminates in its index targets alone, so a terminal naming another family, or standing at parameters other than the declaration's own, cannot be written. And a constructor's marks are its signature's entries' own, so a signature a mark short of its binders cannot be written. A variance vector's length needs no clause either: a position it does not reach reads invariant, which is equality, and an entry past the declaration's parameter count has no recomputed counterpart, so the reconciliation denies it if it claims irrelevance and nothing reads it if it does not.
///
/// # How a case is closed without repeating its parameters
///
/// A case's payload types mention the family's parameters, so the parameters are bound around it for the case to be a self-contained value: a scope binds them, under the arity's types and marks, and states nothing of them but their count, which the entry's doors hold to the arity's ([`InductDecl::new`]). Nesting the cases under the arity instead would bury tags, declaration order and plicities under binders they do not depend on, and context-relative terms would be `curios-core`'s whole binder discipline rather than this type. So a case standing at other parameters than its family's is unspellable, which is why no clause compares a case's parameters with the arity.
///
/// # A declaration that leaves a sort to its caller
///
/// Clause 3 is read off the entry as it is stated, so the family's own sort is one sort whatever a use states: the readers that take it literally read the entry, and an entry at an assignment would hand them a literal the entry does not hold. Every clause that types a telescope is judged at every assignment of the declaration's open sorts ([`at_every_sort`]), the entry read at each ([`InductDecl::at_qualities`](curios_core::InductDecl::at_qualities)).
///
/// Call once the item's own entries are declared: a signature may name its own family, and any declaration stored before it.
pub fn check_induct_decl(certifier: &mut Certifier, declaration: &InductDecl) -> Result<(), Error> {
    profile!("check_induct_decl");
    check_case_counts(declaration)?;
    check_declared_sort(declaration.result_sort())?;

    at_every_sort(
        certifier,
        declaration.universe_context(),
        |certifier, sorts| {
            let at;
            let declaration = match sorts.is_empty() {
                true => declaration,
                false => {
                    at = declaration.at_qualities(sorts);
                    &at
                }
            };

            check_arity(certifier, declaration)?;

            for constructor in declaration.signatures() {
                check_signature(
                    certifier,
                    &declaration.signature(constructor),
                    declaration.param_count(),
                    declaration.result_sort(),
                    |certifier, entries, targets| {
                        check_constructed(certifier, declaration, entries, targets)
                    },
                )?;
            }

            Ok(())
        },
    )
}

/// The declared result sort is a *literal* sort, not a term that reduces to one.
///
/// Every other consumer of this field reduces before reading it — `Sort::of` through `as_sort`, `check_signature` and `check_non_informative` through `Reducer::reduce_forced` — and exactly one does not: the `Prop`-valued index guard in [`invert_indices`](curios_analysis::invert_indices) matches `Subterm::Sort(curios_core::Sort { quality: Quality::Prop, level: _ })` on the nose. So a `result_sort` that unfolds to `Prop` would make the family a proposition to every reader but that one, which is the reader whose silence is unsound: inversion would tell a proposition's constructors apart, and the arm it excused as impossible would be reachable. Requiring the field to be literal is what makes that syntactic match correct rather than lucky; teaching each reader to reduce would instead leave the next syntactic reader to rediscover the same hole.
///
/// Nothing legitimate is refused: the surface grammar admits only the keywords `Type` and `Prop` after a declaration's `:`, so an entry the elaborator builds satisfies this by construction.
fn check_declared_sort(result_sort: &Term) -> Result<(), Error> {
    match &**result_sort {
        Subterm::Sort(curios_core::Sort {
            quality: Quality::Prop | Quality::Type,
            level: _,
        }) => Ok(()),
        Subterm::Sort(curios_core::Sort {
            quality: Quality::Param(_) | Quality::Meta(_),
            level: _,
        }) => Err(Error::OpenSort(result_sort.clone())),
        // A node only elaboration builds is elaboration's before it is anything else, as inference refuses it.
        Subterm::Metavar(_) => Err(Error::NotCore(result_sort.clone())),
        _ => Err(Error::NotASort(result_sort.clone())),
    }
}

/// Every domain of the declaration's arity is a type: its parameters, and the index telescope they terminate in.
///
/// One walk, because the indices are scoped under the parameters by construction. It reaches the parameter domains as well, which matters for a family with no constructors — nothing else would present them for sorting.
fn check_arity(certifier: &mut Certifier, declaration: &InductDecl) -> Result<(), Error> {
    walk_arity(
        certifier,
        declaration.arity(),
        |certifier, domain| infer_type(certifier, domain).map(|_| ()),
        |certifier, domain| infer_type(certifier, domain).map(|_| ()),
    )
}

/// Walk a declaration's arity: its parameter binders, then the telescope they terminate in — an `induct`'s indices, a `struct`'s fields — handing each domain to the clause that owns it.
///
/// One walk rather than two, because the two halves *are* one telescope: the terminal is scoped under the parameters by construction, so an index or field domain sees every parameter without the caller reopening anything. Each domain is assumed before the walk descends past it, which is what lets a later one mention an earlier one; the whole walk runs inside [`Certifier::scoped`], so none of those binders outlives the clause that needed them.
fn walk_arity<B: Bound>(
    certifier: &mut Certifier,
    arity: &Telescope<Telescope<B>>,
    mut parameter: impl FnMut(&mut Certifier, &Term) -> Result<(), Error>,
    mut terminal: impl FnMut(&mut Certifier, &Term) -> Result<(), Error>,
) -> Result<(), Error> {
    certifier.scoped(|certifier| {
        let mut cursor = arity.cursor();
        while let Some(Entry { domain, .. }) = cursor.entry() {
            parameter(certifier, &domain)?;
            certifier.advance_assumed(&mut cursor, &domain);
        }

        let inner = cursor.body().expect("a cursor past every entry");
        let mut cursor = inner.cursor();
        while let Some(Entry { domain, .. }) = cursor.entry() {
            terminal(certifier, &domain)?;
            certifier.advance_assumed(&mut cursor, &domain);
        }

        Ok(())
    })
}

/// Each case of `declaration` ends in as many index targets as its family has indices, read off it as it stands: a reader of a case's targets reads one per index, so a walk that judges anything of a module counts its cases first (`recheck`). A case's parameters are its family's by construction ([`InductDecl::new`]).
pub fn check_case_counts(declaration: &InductDecl) -> Result<(), Error> {
    let indices = declaration.index_count();
    for constructor in declaration.signatures() {
        let targets = constructor.payload().body().terminal().len();
        if targets != indices {
            return Err(Error::Arity {
                counted: Counted::Indices,
                expected: indices,
                actual: targets,
            });
        }
    }

    Ok(())
}

/// A constructor's index targets must inhabit the family's index telescope.
///
/// The terminal carries the targets and nothing else, and a case holds its payload under its family's parameters, whose types are the arity's — so a terminal naming another family, or a case standing at other parameters, is unspellable rather than refused. What remains is one typing clause: the targets are checked here, because index inversion and the arm rule both read them.
fn check_constructed(
    certifier: &mut Certifier,
    declaration: &InductDecl,
    entries: &[(Free, Term)],
    targets: &[Term],
) -> Result<(), Error> {
    // The counts are [`check_case_counts`]'s, so the leading entries are the parameters and `indices_at` finds as many targets as the family has indices.
    let declared = entries
        .iter()
        .take(declaration.param_count())
        .map(|(binder, _)| Term::free_var(binder))
        .collect::<Vec<_>>();

    let telescope = declaration.indices_at(&declared);
    let mut cursor = telescope.cursor();
    for target in targets {
        // Loud rather than a `break`, because the quiet exit fails open: every target past it would stand unchecked, and inversion and the arm rule read them.
        let Entry { domain, .. } = cursor
            .entry()
            .expect("the index telescope holds exactly `index_count` binders");

        check(certifier, target, &domain)?;
        cursor.advance(target.clone());
    }

    Ok(())
}

/// What a well-formed `struct` registry entry asserts: its universe context (clause 1), its absence of residue (clause 2), that its `result_sort` is a literal sort (clause 3), the size condition over its field telescope (clause 6), and that a `Prop`-sorted structure carries only proofs — see `check_non_informative`. Positivity and variance are decided over the whole set as they are for an `induct`, a field read as a payload is.
///
/// A `struct` has no constructors and no index targets, so clauses 5, 7 and 8 have nothing to range over, and its fields are the terminal of its own `arity`, under its parameters by construction as a case's payload is.
///
/// One that leaves a sort to its caller is read as [`check_induct_decl`] reads an `induct`'s: its own sort off the entry as stated, and its telescopes at every assignment.
pub fn check_struct_decl(certifier: &mut Certifier, declaration: &StructDecl) -> Result<(), Error> {
    profile!("check_struct_decl");
    check_declared_sort(&declaration.result_sort)?;

    at_every_sort(
        certifier,
        &declaration.universe_context,
        |certifier, sorts| {
            let at;
            let declaration = match sorts.is_empty() {
                true => declaration,
                false => {
                    at = declaration.at_qualities(sorts);
                    &at
                }
            };

            check_non_informative(certifier, declaration)?;

            // The parameters, then the fields they terminate in — the second walk runs inside the first's scope, so a field domain sees every parameter. Parameters get the extra rung of slack; fields do not.
            check_signature(
                certifier,
                &declaration.arity,
                declaration.param_count(),
                &declaration.result_sort,
                |certifier, _, fields| {
                    check_signature(certifier, fields, 0, &declaration.result_sort, |_, _, _| {
                        Ok(())
                    })
                },
            )
        },
    )
}

/// A `Prop`-sorted structure's fields must all be non-informative, which means every one of them is a proof.
///
/// Proof irrelevance makes any two inhabitants of a proposition definitionally equal, and a structure's payload is read back by *projection*, which is not an elimination and so meets no large-elimination guard. A `Prop` structure carrying a `Nat` therefore hands the same field two convertible inhabitants with different values, and `Eq` plus congruence turns that into `False`. A field carrying a *type* does the same thing one level up — the two convertible inhabitants hand the projection two different types — so being erased buys it no exemption; see [`carries_information`].
///
/// Parameters are skipped: they are the family's arguments rather than stored payload, so a proposition may be indexed by data without carrying any. Inductives are deliberately not subject to this — `induct Box : Prop | mk(n : Nat)` is a legal declaration whose *elimination* the singleton rung guards instead.
fn check_non_informative(certifier: &mut Certifier, declaration: &StructDecl) -> Result<(), Error> {
    if !matches!(
        &*certifier.reduce_forced(declaration.result_sort.clone())?,
        Subterm::Sort(curios_core::Sort {
            quality: Quality::Prop,
            level: _
        })
    ) {
        return Ok(());
    }

    // The parameters are skipped rather than counted past: they are the arity's own binders, and the fields it terminates in are exactly the stored payload this rule is about.
    walk_arity(
        certifier,
        &declaration.arity,
        |_, _| Ok(()),
        |certifier, type_| match carries_information(certifier, type_)? {
            true => Err(Error::Informative {
                field: Box::new(type_.clone()),
            }),
            false => Ok(()),
        },
    )
}

/// Walk one declaration telescope, typing each domain and requiring each to sit at or below the declared result level — one rung higher for the leading `uniform` binders, which are the declaration's parameters.
///
/// A `Prop`-sorted result bounds its telescope as a `Type`-sorted one does, and a `Prop`-sorted domain counts at its own level, whichever sort the result is. The size order reads an application of a payload as a child of its constructor, which holds only of a payload that cannot be applied at the family holding it: a payload quantifying over the sort its family sits in can, and hands back the value it was given.
///
/// **Typing the domain is a separate clause from sizing it.** The size test reads a domain only where the result reduces to a sort, and nothing else covers the domains: `check_arity` reaches an `induct`'s parameters and indices but not its constructor telescopes, a `struct` has no `check_arity`, and `check_non_informative` only *classifies* each field with `Sort::of`, so a field type that lies about its own sort would stand unexamined; see `recheck::proposition_tests::a_proposition_may_not_carry_a_computed_relevant_field`.
fn check_signature<B: Bound + Clone>(
    certifier: &mut Certifier,
    telescope: &Telescope<B>,
    uniform: usize,
    result_sort: &Term,
    terminal: impl FnOnce(&mut Certifier, &[(Free, Term)], &B) -> Result<(), Error>,
) -> Result<(), Error> {
    certifier.scoped(|certifier| {
        let result = certifier.reduce_forced(result_sort.clone())?;
        // A result that is no sort imposes no size condition, but the walk still runs: the terminal clause below is owed whatever the result is.
        let sized = match &*result {
            Subterm::Sort(curios_core::Sort {
                quality: _,
                level: bound,
            }) => Some((bound.clone(), bound.checked_add(1)?)),
            _ => None,
        };

        let mut entries: Vec<(Free, Term)> = Vec::new();
        let mut cursor = telescope.cursor();

        while let Some(Entry { domain, .. }) = cursor.entry() {
            let sort = infer_type(certifier, &domain)?;

            if let Some((bound, raised)) = &sized {
                let (Sort::Type(level) | Sort::Prop(level)) = sort;
                let upper = if entries.len() < uniform {
                    raised
                } else {
                    bound
                };

                if !certifier.level_leq(&level, upper) {
                    return Err(Error::Oversized {
                        domain: level,
                        bound: upper.clone(),
                    });
                }
            }

            let binder = certifier.advance_assumed(&mut cursor, &domain);
            entries.push((binder, domain));
        }

        let body = cursor.body().expect("the loop exits only at the terminal");

        terminal(certifier, &entries, &body)
    })
}

/// Check a term that closes the program — an entrypoint body, with no name to export — against the type its entry states: the program contract a compile supplies, or whatever the builder of the entry stated instead, so the certifier holds a program to its contract itself rather than taking elaboration's word that it was.
pub fn check_entrypoint(certifier: &mut Certifier, body: &Term, type_: &Term) -> Result<(), Error> {
    profile!("check_entrypoint");
    certifier.restore_budget();
    certifier.assume_universes(&UniverseContext::empty());

    infer_type(certifier, type_)?;
    check(certifier, body, type_)
}
