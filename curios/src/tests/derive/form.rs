//! The derived witness's form: the transient it lowers to and its expansion, and what the compiler refuses in its place, as it refuses a written witness.

use crate::test_support::*;

#[test]
fn the_stages_show_the_transient_and_its_expansion() {
    let source = r#"
        use /std/{Nat, Str, Spell, print}
        induct Tree: pub Type | leaf(Nat) | node(Tree, Tree) end
        satisfy Spell(Tree) { .. }
        print(Spell/spell(Tree/leaf(1)))
        "#;

    let lowered = core(source);
    assert!(unlaid(&lowered).contains("=derive;"), "{lowered}");
    let elaborated = core_elab(source);
    assert!(!unlaid(&elaborated).contains("=derive;"), "{elaborated}");
    assert!(elaborated.contains("Spell/call"), "{elaborated}");
}

// --- Refusals, each at the declaration and naming what to write instead. ---

// A derived body is a term judged as an authored one is, its termination included: over a recursive family it reaches its own entry through its method, as the body written out does, each call on a child below its argument, so a proof that reads either is admitted alike; and the written body that hands its method back its own argument is `Unfounded`, so its witness unfolds to nothing and the comparison of two leaves' encodings stays as written, no `False` for `h` to be, a refusal that stops at the witness. No derivation is a recursion graded total that a written one is not. The concept is `Hash`, which carries no law, so the body that loops is one a witness may write.
#[test]
fn a_derived_body_reaching_a_proof_is_held_to_termination_as_its_written_body_is() {
    let derived = r#"
        use /std/{Nat, Hash}
        use /std/Bool/{False, Holds}
        induct Tree: Type | leaf(Nat) | node(Tree, Tree) end
        satisfy Hash(Tree) { .. }
        def _apart(h: Holds(Hash/hash(Tree/leaf(1)) == Hash/hash(Tree/leaf(2)))) -> False => h;
        /std/print("")
        "#;
    let written = r#"
        use /std/{Nat, Hash}
        use /std/Bool/{False, Holds}
        induct Tree: Type | leaf(Nat) | node(Tree, Tree) end
        satisfy Hash(Tree) {
            hash(t) => match t
                | leaf(x) => 0x[..Nat/hash(0), ..Hash/hash(x)]
                | node(l, r) => 0x[..Nat/hash(1), ..Hash/delimited(Hash/hash(l)), ..Hash/hash(r)]
                end,
        }
        def _apart(h: Holds(Hash/hash(Tree/leaf(1)) == Hash/hash(Tree/leaf(2)))) -> False => h;
        /std/print("")
        "#;

    for source in [derived, written] {
        assert_eq!(run(source), b"", "{source}");
    }

    let looping = written.replace(
        "Hash/delimited(Hash/hash(l))",
        "Hash/delimited(Hash/hash(t))",
    );
    let report = error(&looping);
    assert!(
        report.contains("expected: `False`")
            && report.contains("the witness of `Hash` for head `Tree` is not shown to end"),
        "{report}"
    );
}

// A proposition is no key: every derivable concept is over a `Type`, so the signature is refused before a body is written, and no derived body takes a proof apart into data.
#[test]
fn a_proposition_is_no_key_of_a_derived_witness() {
    let source = r#"
        use /std/ops/{Eql}
        induct Two: Prop | a() | b() end
        satisfy Eql(Two) { .. }
        /std/print("")
        "#;

    let report = error(source);
    assert!(
        report.contains("type mismatch\n│  inferred: `Prop`\n│  expected: `Type`"),
        "{report}"
    );
}

#[test]
fn an_ineligible_key_is_refused_by_its_shape() {
    let concept = r#"
        use /std/{Nat, Str, Spell}
        pub concept Tag(A: Type): pub Type {
            tag(A) -> Str,
        }
        satisfy Spell(Tag(Nat)) { .. }
        /std/print("")
        "#;
    let report = error(concept);
    assert!(
        report.contains(
            "`Spell` cannot be derived for Tag(Nat)\n│  Tag(Nat) is a concept's record\n│  write the body"
        ),
        "{report}"
    );

    let type_valued = r#"
        use /std/{Str, Spell}
        induct Holder: pub Type | holds(Prop) end
        satisfy Spell(Holder) { .. }
        /std/print("")
        "#;
    let report = error(type_valued);
    assert!(
        report.contains("`Spell` cannot be derived for Holder\n│  the 1st payload of `Holder/holds` is a type, which no value spells\n│  write the body"),
        "{report}"
    );

    // A key the refusal must *name* where it is a family with no parameter, whose own constructors mention it, as it names the structure's and the parameterized family's above.
    let recursive = r#"
        use /std/{Str, Spell}
        induct R: pub Type | node(R, Type) | leaf() end
        satisfy Spell(R) { .. }
        /std/print("")
        "#;
    let report = error(recursive);
    assert!(
        report.contains("`Spell` cannot be derived for R\n│  the 2nd payload of `R/node` is a type, which no value spells\n│  write the body"),
        "{report}"
    );
}

#[test]
fn a_private_representation_refuses_the_derivation_outside_its_module() {
    let source = r#"
        use /std/{Nat, Str, Spell}
        mod Guard {
            use /std/{Nat}
            pub induct Secret: Type | s(Nat) end
        }
        use Guard/{Secret}
        satisfy Spell(Secret) { .. }
        /std/print("")
        "#;

    let report = error(source);
    assert!(
        report.contains("only the module of `Secret` and those below may see inside it"),
        "{report}"
    );
}

// The premise to add is spelled as its reader writes the concept where the witness stands: `Spell` is in scope here by its path alone, and the advice pasted into the telescope derives the witness.
#[test]
fn a_missing_premise_is_advised_as_its_reader_spells_the_concept() {
    let advised = r#"
        induct Tree(A: Type): pub Type | leaf(A) | node(Tree(A), Tree(A)) end
        satisfy (@A: Type) -> /std/Spell(Tree(A)) { .. }
        /std/print("")
        "#;
    let report = error(advised);
    assert!(
        report.contains(
            "needed by `Tree/leaf` for the 1st payload — add `use /std/Spell(A)` to the telescope"
        ),
        "{report}"
    );

    let pasted = r#"
        induct Tree(A: Type): pub Type | leaf(A) | node(Tree(A), Tree(A)) end
        satisfy (@A: Type, use /std/Spell(A)) -> /std/Spell(Tree(A)) { .. }
        /std/print("ok")
        "#;
    assert_eq!(run(pasted), b"ok");
}

#[test]
fn a_missing_payload_witness_names_the_payload_and_the_premise_to_add() {
    let premise = r#"
        use /std/{Str, Spell}
        induct Box(A: Type): pub Type | boxed(A) end
        satisfy (@A: Type) -> Spell(Box(A)) { .. }
        /std/print("")
        "#;
    let report = error(premise);
    assert!(
        report.contains("wanted: `Spell(A)`\n│  needed by `Box/boxed` for the 1st payload — add `use Spell(A)` to the telescope"),
        "{report}"
    );

    let unwitnessed = r#"
        use /std/{Str, Spell}
        induct Opaque: pub Type | o() end
        induct Holder: pub Type | holds(inner: Opaque) end
        satisfy Spell(Holder) { .. }
        /std/print("")
        "#;
    // The goal's spelling is the deferred-goal report's, rendered as every report renders a type — the nominal name; the derivation's contribution is the provenance line, located at the declaration.
    let report = error(unwitnessed);
    assert!(
        report
            .contains("wanted: `Spell(Opaque)`\n│  needed by `Holder/holds` for payload `inner`\n"),
        "{report}"
    );
    assert!(report.contains("satisfy Spell(Holder) { .. }"), "{report}");
}

/// A witness missed at a type the program declares is told how it is derived: whole where the type takes no argument, and by its body's form where it takes one, since the witness is stated at variables of its own. A type another package declares and a concept nothing derives are told of none.
#[test]
fn a_missing_witness_the_compiler_writes_is_offered() {
    let refused = |goal: &str| {
        error(&format!(
            "use /std/{{Nat, List, Io}}\nuse /std/ops/{{Eql, Add}}\nstruct Point: Type {{ x: Nat }}\ninduct Held(A: Type): Type | held(A) end\ndef needs(use {goal}) -> Nat => 1;\ndef asked: Nat = needs();\n/std/print(\"\")\n"
        ))
    };
    let whole = "derive one with `satisfy Eql(Point) { .. }`";
    let applied = "derive one with a `satisfy` whose body is `{ .. }`";

    for (goal, told) in [
        ("Eql(Point)", Some(whole)),
        ("Eql(Held(Nat))", Some(applied)),
        ("Eql(/std/Serial/Parity)", None),
        ("Eql(Io(Nat))", None),
        ("Add(Point)", None),
    ] {
        let report = refused(goal);
        assert!(report.contains("no witness"), "{goal}: {report}");
        match told {
            Some(told) => assert!(report.contains(told), "{goal}: {report}"),
            None => assert!(!report.contains("derive one"), "{goal}: {report}"),
        }
    }
}

// The lowered module carries the declaration as the same anonymous definition a written witness produces, with the `derive` transient in body position — under the telescope where it has one, so the premises are in scope when the body is checked.
#[test]
fn a_derived_witness_lowers_to_the_derive_transient() {
    let source = r#"
        use /std/{Str, Show}
        induct Point: pub Type | origin() end
        induct Wrap(A: Type): pub Type | wrap(A) end
        satisfy Show(Point) { .. }
        satisfy (@A: Type, use Show(A)) -> Show(Wrap(A)) { .. }
        /std/print("")
        "#;

    let lowered = core(source);
    assert_eq!(unlaid(&lowered).matches("derive;").count(), 2, "{lowered}");
}

// `Show` is deliberately underivable — the human-facing display is written by hand — so a standard concept refuses exactly as a user's own does, and a telescope changes nothing: the body is checked under it and refused there.
#[test]
fn a_concept_without_a_derivation_is_refused_by_name() {
    let standard = r#"
        use /std/{Str, Show}
        induct Point: pub Type | origin() end
        satisfy Show(Point) { .. }
        /std/print("")
        "#;
    assert!(
        error(standard).contains("`Show` is not registered as derivable"),
        "{}",
        error(standard)
    );

    let own = r#"
        use /std/{Nat, Str}
        pub concept Tag(A: Type): pub Type {
            tag(A) -> Str,
        }
        satisfy Tag(Nat) { .. }
        /std/print("")
        "#;
    assert!(
        error(own).contains("`Tag` is not registered as derivable"),
        "{}",
        error(own)
    );

    let premised = r#"
        use /std/{Str, Show}
        induct Wrap(A: Type): pub Type | wrap(A) end
        satisfy (@A: Type, use Show(A)) -> Show(Wrap(A)) { .. }
        /std/print("")
        "#;
    assert!(
        error(premised).contains("`Show` is not registered as derivable"),
        "{}",
        error(premised)
    );
}

// Registration reads the signature alone, so the orphan rule and the one-witness-per-key rule refuse a derived declaration with the written form's exact reports (`rules/coherence.rs`).
#[test]
fn the_signature_refusals_fire_on_a_derived_witness_as_on_a_written_one() {
    let orphan = r#"
        use /std/{Bool} use /std/ops/{Ord}
        satisfy Ord(Bool) { .. }
        /std/print("")
        "#;
    let rendered = error(orphan);
    assert!(
        rendered.contains(
            "a witness of `Ord` for the head `Bool` is declared in the entry module\n│  a witness is declared where its concept is\n│  or where a type in its head is"
        ),
        "{rendered}"
    );
    // Located at the written concept application, exactly as the written form is: a derived declaration has the same declared type.
    assert!(rendered.contains("satisfy Ord(Bool) { .. }"), "{rendered}");

    let duplicate = r#"
        use /std/{Nat, Str}
        pub concept Show(A : Type) : pub Type {
            show(A) -> Str
        }
        satisfy Show(Nat) {
            show(n) => Nat/to_str(n)
        }
        satisfy Show(Nat) { .. }
        /std/print("")
        "#;
    let rendered = error(duplicate);
    assert!(
        rendered.contains(
            "duplicate witness\n│  `Show` has two witnesses for the head `Nat`\n│  both are declared in the entry module\n│  every concept-head pair has at most one witness, program-wide"
        ),
        "{rendered}"
    );
    assert!(rendered.contains("satisfy Show(Nat) { .. }"), "{rendered}");
}

// A parameterized family is a type constructor, not a type, and the head refuses before any body is reached — with the written form's exact report, the telescope form `(@A: Type, …) => C(Tree(A))` being what to write instead.
#[test]
fn a_parameterized_head_is_refused_as_a_written_witness_is() {
    let written = r#"
        use /std/{Str, Show}
        induct Tree(A: Type): pub Type | leaf(A) end
        satisfy Show(Tree) {
            show(t) => "",
        }
        /std/print("")
        "#;
    let derived = r#"
        use /std/{Str, Show}
        induct Tree(A: Type): pub Type | leaf(A) end
        satisfy Show(Tree) { .. }
        /std/print("")
        "#;

    let report = error(derived);
    let written = error(written);
    assert!(
        report.contains("type mismatch\n│  inferred: `(A: Type) -> Type`\n│  expected: `Type`"),
        "{report}"
    );
    // Identical but for the quoted source line: the same frame, message and caret column, because the body is not where the refusal comes from.
    fn frame(report: &str) -> Vec<&str> {
        report.lines().take(4).collect()
    }
    assert_eq!(frame(&report), frame(&written));
    assert_eq!(report.lines().last(), written.lines().last());
}

// Sealing is decided at the declaration, before the derivation lookup: the refusal is the written form's (`concepts/sealed.rs`), so no derivation could become a door through representation privacy.
#[test]
fn a_sealed_concept_refuses_a_derived_witness_outside_its_module() {
    let source = r#"
        use /std/{Nat, Str}
        mod Guard {
            use /std/{Nat, Str}
            pub concept Tag(A : Type) : Type {
                tag(A) -> Str
            }
            satisfy Tag(Nat) {
                tag(n) => Nat/to_str(n)
            }
        }
        use Guard/{Tag}
        satisfy Tag(Str) { .. }
        /std/print("no")
        "#;

    let report = error(source);
    assert!(
        report.contains("and those below may see inside it"),
        "{report}"
    );
    assert!(!report.contains("no derivation"), "{report}");
}
