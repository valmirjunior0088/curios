//! Index targets the walk checks rather than believes, and the scheme a registry may declare apart from its type former.

use {super::test_support::*, crate::*, curios_common::fill};

/// `Indexed(i : Nat) : Type`, whose one case, not defined, targets `${target}`.
const INDEXED: &str = r#"
induct /Indexed: (i: #NatType) -> pub Type
| mk(): (${target})
end
"#;

/// `Held`, a proposition, `p : Held = ${proof}`, declared under `${node}`, and `Indexed(i : Held) : Type`, whose one case targets `p`; neither family's cases are defined.
const INDEXED_BY_PROOF: &str = r#"
induct /Held: pub Prop
| qed()
end

${node}let /p: #{node = InductType} /Held() = ${proof};

induct /Indexed: (i: #{node = InductType} /Held()) -> pub Type
| mk(): (/p)
end
"#;

/// A constructor's *index target* is registry data, which the walk checks rather than believes.
///
/// The sizing check walks a constructor telescope's **domains** — each must sit at or below the family's declared level — and stops there, so the terminal the telescope ends in, `Family(params, indices)`, is typed by clause 8 of [`check_induct_decl`](crate::check_induct_decl). A constructor's declared type ends in that terminal too, but a constructor is made of the entry where it is read and judged by nothing apart from it, so no other judgment types the targets.
///
/// The module below carries the registry entry and no items at all, and its index target is an unsolved metavariable — precisely what the elaborator's strict zonk promises has been eliminated. Relying on the lowering to type it would make the guarantee the elaborator's word rather than the certifier's, which is the dependency the two-checker split exists to remove.
///
/// It is reachable from no surface program — the elaborator builds registry and bindings from one declaration — which is why it belongs here rather than in `curios/src/tests`. The diagnostic is asserted rather than bare failure, since a module this small could fail for unrelated reasons and still look guarded.
///
/// The control is [`a_registry_index_target_of_a_real_term_is_accepted`], which is the same module with the metavariable replaced by a literal: the pass must refuse an elaboration-only node, not every registry entry.
#[test]
fn a_registry_index_target_is_checked_rather_than_believed() {
    let target = "#{id = 7, origin = Hole} ?";
    let verdicts = text_refusals(&fill!(INDEXED, target));

    assert!(
        refuses(&verdicts, Some("Indexed"), |error| matches!(
            error,
            Error::NotCore(_)
        )),
        "the certifier accepted a module carrying an unsolved metavariable: {verdicts:?}",
    );
}

/// The control for the fixture above: a registry entry whose index target is a real term stays accepted.
#[test]
fn a_registry_index_target_of_a_real_term_is_accepted() {
    let target = "0";

    assert_eq!(
        text_refusals(&fill!(INDEXED, target)),
        Vec::new(),
        "the boundary pass refused a registry entry that carries nothing elaboration-only",
    );
}

/// A constructor's index target may be a *proof*, checked at the index telescope as any target is ([`a_registry_index_target_is_checked_rather_than_believed`]), and a loop is one where its proposition has a value: `p : Held = p` stands for nothing, and irrelevance holds it equal to any other proof of `Held`, as it would the value. Reachable from no surface program, since the elaborator builds registry and bindings from one declaration and types the targets through the constructor wrappers it lowers. The other target is a proof written out.
#[test]
fn a_proof_in_a_registry_index_target_may_be_a_loop() {
    for (node, proof) in [
        (
            "#{rec = /p, inhabitant = () => #{node = Variant} /Held/qed()}\n",
            "/p",
        ),
        ("", "#{node = Variant} /Held/qed()"),
    ] {
        assert_eq!(
            text_refusals(&fill!(INDEXED_BY_PROOF, node, proof)),
            Vec::new(),
            "{proof}"
        );
    }
}

/// A family takes its sort from its entry at the levels an occurrence supplies: `Foo` at instance `[u, u]` claimed to inhabit the sort its entry gives instance `[u, v]` is refused with a `Mismatch` of `Type u` against `Type v`.
#[test]
fn a_family_takes_the_sort_its_registry_gives_the_levels_supplied() {
    // The sort is the *second* parameter, so an occurrence's second level decides it: `Foo.{u, u}` claimed at `Type v`, whose sort is `Type u`, and nothing may conflate the two.
    let verdicts = text_refusals(
        r#"
#{universe_context = {parameter_count = 2}}
induct /Foo: pub #{level = v} Type
end

#{universe_context = {parameter_count = 2}}
let /held: #{level = v} Type =
    #{node = InductType, universes = {levels = [u, u]}} /Foo();
"#,
    );

    assert!(
        refuses(&verdicts, Some("held"), |error| matches!(
            error,
            Error::Mismatch { .. }
        )),
        "the registry's result sort was not applied to the levels the occurrence supplied: {verdicts:?}",
    );
}
