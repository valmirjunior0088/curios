//! Scaffolding for tests that print a finished term as a report does, and the discharged bound a fold's suite stands in.
//!
//! Behind the `test-support` feature, so no build that ships holds it, and compiled for this crate's own tests, which share it.

use {
    crate::*,
    curios_common::SyntaxRegistry,
    curios_core::{Build, Free, Term},
    curios_surface::Lowered,
};

#[cfg(test)]
use {
    curios_common::Qualifier,
    curios_core::{
        DefinitionKind, Global, RecMember, Recursion, Totality, Trace, UniverseContext,
        test_support::recursing,
    },
    std::rc::Rc,
};

/// `tail` over the recursion of `members`, declared to `context` as its elaboration declares one, which it unfolds where it `ends`: each member's label in `tail` is the name it is declared under, in a module no recursion declared before it stands in.
#[cfg(test)]
pub fn recursion(
    context: &mut Context,
    ends: bool,
    members: impl IntoIterator<Item = RecMember<Free, Term>>,
    tail: impl Into<Term>,
) -> Term {
    let members = members.into_iter().collect::<Vec<_>>();
    let hint = members[0]
        .label
        .hint()
        .expect("a member's label hints its name");
    let module = (0..)
        .map(|at| format!("recursion{at}"))
        .find(|module| {
            context
                .declared_type(&Global::Authored(Qualifier::from([module.as_str(), hint])))
                .is_none()
        })
        .expect("some module holds none");
    let (recursion, tail) = recursing(&module, members, tail);
    hold(context, &recursion, ends);

    tail
}

/// Declare the members of `recursion` to `context` under their names, as the elaboration of its declarations does, unfolding where it `ends`.
#[cfg(test)]
pub fn hold(context: &mut Context, recursion: &Recursion, ends: bool) {
    let universes = UniverseContext::default();
    for (index, name) in recursion.names().iter().enumerate() {
        context.define_member(
            recursion.definition(index, universes.identity_instance()),
            &DefinitionKind::Authored,
            !ends,
        );
        context.set_universe_context(name, universes.clone());
    }
}

/// `term`, read over the units `established` holds, as a report spells it for a reader standing at the top of the declaration it belongs to: each witness resolution would put back there left as an open slot, each method projected off one called as a program calls it (`written`). What a report settles where it is made, a test that prints a finished declaration settles here.
pub fn written_for_reader(
    established: &Established<'_>,
    syntax: SyntaxRegistry,
    term: &Term,
) -> Lowered {
    let mut context = Context::with_default_budget(syntax);
    context.read_through(established);

    crate::written(&mut context, term)
}

/// A stand-in for a discharged bound. Reduction never inspects one — proof irrelevance makes its value unobservable, and the suites that take it are about the fold laws rather than the obligation.
pub fn qed() -> Term {
    Term::free_var(&Free::local(9_999, Some("qed")))
}

/// What elaboration concludes of a definition known to terminate, of which there is nothing else to say.
#[cfg(test)]
pub fn total() -> Classified {
    Classified {
        totality: Some(Totality::Total),
        ..Classified::default()
    }
}

/// What a unit in scope files of its definitions, each at the totality `verdicts` gives it and nothing else concluded of it.
#[cfg(test)]
pub fn filed(verdicts: &[(Global, Totality)]) -> Classifications {
    let mut traces = Traces::default();
    for (name, totality) in verdicts {
        let classified = Classified {
            totality: Some(*totality),
            ..Classified::default()
        };
        traces.share(
            *name,
            Rc::new(TraceRecord::new(Traced::new(
                Trace::default(),
                Concluded {
                    classified: vec![(*name, classified)],
                    ..Concluded::default()
                },
            ))),
        );
    }

    traces.classifications()
}
