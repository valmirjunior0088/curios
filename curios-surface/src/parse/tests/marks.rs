//! What a mark is followed by at each kind of site, and the rule each refused form is reported by.

use {crate::*, curios_common::Plicity, curios_module::SYNTAX};

/// Every form a signature takes — a function type, a definition telescope, a payload, an index, a type parameter — parses and prints back as written: a plain member named, or as its type alone where nothing after it reads the name, an `@` member under its name, `_` where a binder is read by nothing, under either mark, a structure's field under a name of its own, and a `use` premise as its type.
#[test]
fn a_signature_member_is_a_type_under_its_mark() {
    for source in [
        "(n : Nat, Nat, @m : Nat, @_ : Holds(0 < n), use Show(Nat)) -> Nat",
        "(_ : Nat, Nat) -> Nat",
        "induct Pos : Type | at(_ : Nat, Nat) end u",
        "induct Fin : (_ : Nat, Nat) -> Type | zero() : (1, 2) end u",
        "let f(n : Nat, _ : Nat, @m : Nat, @_ : Holds(0 < n), use Show(Nat)) -> Nat => n; f",
        "satisfy (@A : Type, @_ : Holds(0 < 1), use Show(A)) -> Show(List(A)) { show = f } u",
        "induct Pos : Type | at(n : Nat, Nat, @m : Nat, @_ : Holds(0 < n)) end u",
        "struct Slot(K : Type, @V : Type, use Key(K)) : Type { key : K } u",
        "struct Slot(_ : Type, @_ : Type) : Type { key : Nat } u",
        "induct Fin : (Nat) -> Type | zero() : (1) end u",
        "struct At : Type { n : Nat, @ok : Holds(0 < n), @pos : Holds(0 < n) } u",
        "concept Fm(A : Type) : Type { use Show(A), fm(@B : Type, use Show(B), A, B) -> Str } u",
    ] {
        let entrypoint = source.parse::<Entrypoint>().unwrap();
        assert_eq!(
            entrypoint
                .printed(&SYNTAX)
                .to_string()
                .parse::<Entrypoint>()
                .unwrap(),
            entrypoint,
            "round-trip failed for {source:?}"
        );
    }
}

/// A member nothing names holds no name: `_` written in the name's place is held as the wildcard it is, under either mark, and a member written as its type alone holds nothing there.
#[test]
fn a_member_nothing_names_holds_no_name() {
    let term = "(@_ : Holds(0 < 1), _ : Nat, Nat) -> Nat"
        .parse::<Term>()
        .unwrap();
    let Subterm::FuncType(FuncType { params, .. }) = &*term else {
        panic!("a function type reads as one: {term:?}");
    };
    assert!(
        params.iter().all(|param| param.label().is_none()),
        "{params:?}"
    );
    assert!(matches!(params[0].binder, Some(Slot::Wildcard(_))));
    assert!(matches!(params[1].binder, Some(Slot::Wildcard(_))));
    assert_eq!(params[2].binder, None);
}

/// A definition's premise has no binder in the tree and its plain and `@` members each have one: a `_` the author wrote is a binder that binds nothing.
#[test]
fn a_definitions_member_is_a_premise_or_has_a_binder() {
    let TopItem::Let(definition) =
        &"let f(n : Nat, @_ : Holds(0 < n), use Show(Nat)) -> Nat => n; u"
            .parse::<Entrypoint>()
            .unwrap()
            .module
            .items[0]
    else {
        panic!("expected a let");
    };
    let LetSignature::Func(FuncSignature { params, .. }) = &definition.signature else {
        panic!("expected function sugar");
    };

    assert!(
        matches!(&params[0], FuncSugarParam::Bound { implicit: false, binder: Pattern::Binder(name), .. } if name.as_str() == "n")
    );
    assert!(matches!(
        &params[1],
        FuncSugarParam::Bound {
            implicit: true,
            binder: Pattern::Wildcard(_),
            ..
        }
    ));
    assert!(matches!(&params[2], FuncSugarParam::Premise(_)));
}

/// Every form a lambda and the definition sugar bind parses and prints back as written: a binder under `@` or no mark, annotated or not, and `use _`.
#[test]
fn a_binding_member_is_a_binder_under_its_mark() {
    for source in [
        "(n, m : Nat, _, @a, @b : Nat, @_, @_ : Holds(0 < n), use _) => n",
        "((lo, hi), @Pair { fst, snd }, use _) => lo",
        "Fm { fm(@B, use _, a, b : Nat) => b }",
        "(fm(@B, use _, a) => a,)",
    ] {
        let term = source.parse::<Term>().unwrap();
        assert_eq!(
            term.printed(&SYNTAX).to_string().parse::<Term>().unwrap(),
            term,
            "round-trip failed for {source:?}"
        );
    }

    let term = "(@a, use _, n) => n".parse::<Term>().unwrap();
    let Subterm::Func(func) = term.as_subterm() else {
        panic!("expected a lambda");
    };
    assert_eq!(func.params[1].plicity, Plicity::Witness);
    assert!(matches!(&func.params[1].pattern, Pattern::Wildcard(_)));
    assert_eq!(func.params[1].annotation, None);
}

/// A parameter list is a function type's and a lambda's as far as its closing parenthesis, so a member one of them refuses is held until the arrow says which it is: each of these parses, whichever alternative reads the list first.
#[test]
fn a_list_two_grammars_share_is_refused_by_neither_before_its_arrow() {
    for source in [
        "(@A : Type, use Show(A), x : A) -> A",
        "(@A, use _, x) => x",
        "(f(@A, use dict, x), 2)",
        "f(@_, use _, x)",
    ] {
        assert!(source.parse::<Term>().is_ok(), "{source:?} stopped parsing");
    }
}

/// A structure's field is declared under `@` with its name, and a literal writes it named, alone in its run, or its place held.
#[test]
fn a_structures_field_and_its_entry_are_written_under_their_mark() {
    let TopItem::Struct(structure) =
        &"struct At : Type { n : Nat, @ok : Holds(0 < n), @pos : Holds(0 < n) } u"
            .parse::<Entrypoint>()
            .unwrap()
            .module
            .items[0]
    else {
        panic!("expected a struct");
    };
    let fields = &structure.fields;
    assert_eq!(
        fields.iter().map(|field| field.plicity).collect::<Vec<_>>(),
        [Plicity::Explicit, Plicity::Implicit, Plicity::Implicit]
    );
    assert!(fields[1].param.label().is_some());
    assert_eq!(
        fields[2].param.label().map(|label| label.as_str()),
        Some("pos")
    );

    for source in [
        "At { n = 1, @ok = p }",
        "At { 1, @p }",
        "At { @_, n = 1 }",
        "At { ..base, n = 2, @ok = p }",
    ] {
        let term = source.parse::<Term>().unwrap();
        assert_eq!(
            term.printed(&SYNTAX).to_string().parse::<Term>().unwrap(),
            term,
            "round-trip failed for {source:?}"
        );
    }

    let term = "At { 1, @ok = p, @_ }".parse::<Term>().unwrap();
    let Subterm::StructLit(literal) = term.as_subterm() else {
        panic!("expected a literal");
    };
    assert!(matches!(&literal.entries[0], StructLitEntry::Field(field) if field.label.is_none()));
    assert!(
        matches!(&literal.entries[1], StructLitEntry::Implicit(field) if field.label.as_deref() == Some("ok"))
    );
    assert!(
        matches!(&literal.entries[2], StructLitEntry::Implicit(field) if field.label.is_none())
    );
}

/// A structure's pattern writes a hidden field under its mark, as its literal does, named or alone, in a `let` and in an arm, and prints back as written.
#[test]
fn a_structures_pattern_writes_a_hidden_field_under_its_mark() {
    let Subterm::Let(let_) = "let At { n, @ok = p } = a; u"
        .parse::<Term>()
        .unwrap()
        .as_subterm()
        .clone()
    else {
        panic!("expected a let");
    };
    let Pattern::Struct(StructPattern { fields, .. }) = &let_.bindings[0].binder else {
        panic!("expected a struct pattern");
    };
    assert_eq!(
        fields.iter().map(|(mark, _)| *mark).collect::<Vec<_>>(),
        [Plicity::Explicit, Plicity::Implicit]
    );
    assert_eq!(fields[1].1.label.as_deref(), Some("ok"));

    for source in [
        "let At { n, @ok = p } = a; u",
        "let At { @p, n } = a; u",
        "match a | At { n, @ok = p } => n end",
        "match a | At { @p, n } => n end",
    ] {
        let term = source.parse::<Term>().unwrap();
        assert_eq!(
            term.printed(&SYNTAX).to_string().parse::<Term>().unwrap(),
            term,
            "round-trip failed for {source:?}"
        );
    }
}

/// Each form a site refuses is reported by the rule it breaks, never by the token a later alternative expected.
#[test]
fn a_refused_form_names_its_rule() {
    for (source, rule) in [
        // Where the site declares.
        (
            "let f(use d : Show(A), x : A) -> Str => x; u",
            "a `use` member has no binder",
        ),
        (
            "(use d : Show(A), A) -> Str",
            "a `use` member has no binder",
        ),
        (
            "let f(@A : Type, use _, x : A) -> Str => x; u",
            "`use _` holds a place and states no type",
        ),
        (
            "concept C(A : Type) : Type { use e : E(A), c : Nat } u",
            "a `use` member has no binder",
        ),
        (
            "struct S(K : Type, use k : Key(K)) : Type { key : K } u",
            "a `use` member has no binder",
        ),
        (
            "satisfy (@A : Type, use s : Show(A)) -> Show(List(A)) { show = f } u",
            "a `use` member has no binder",
        ),
        (
            "concept Fm(A : Type) : Type { fm(use s : Show(A), A) -> Str } u",
            "a `use` member has no binder",
        ),
        (
            "let f(x) -> Nat => x; u",
            "a definition names its plain and `@` parameters",
        ),
        (
            "let f(n : Nat, Nat) -> Nat => n; u",
            "a definition names its plain and `@` parameters",
        ),
        (
            "let f(@A, x : A) -> A => x; u",
            "a definition names its plain and `@` parameters",
        ),
        (
            "let f(n : Nat, @Holds(0 < n)) -> Nat => n; u",
            "a definition names its plain and `@` parameters",
        ),
        (
            "let f(@_, n : Nat) -> Nat => n; u",
            "a definition names its plain and `@` parameters",
        ),
        (
            "(n : Nat, @Holds(0 < n)) -> Nat",
            "an `@` member is written with its name",
        ),
        (
            "induct Pos : Type | at(n : Nat, @Holds(0 < n)) end u",
            "an `@` member is written with its name",
        ),
        (
            "struct At : Type { n : Nat, @Holds(0 < n) } u",
            "a structure's `@` field is written with its name",
        ),
        (
            "struct At : Type { n : Nat, @_ : Holds(0 < n) } u",
            "`_` is no field's name",
        ),
        ("struct At : Type { _ : Nat } u", "`_` is no field's name"),
        ("{_ : Nat, Nat}", "`_` is no field's name"),
        (
            "satisfy (@A, use Show(A)) -> Show(List(A)) { show = f } u",
            "a definition names its plain and `@` parameters",
        ),
        // Where the site binds.
        ("(@A, use d, x) => x", "write the member as `use _`"),
        (
            "(@A, use Show(A), x) => x",
            "a `use` member is written `use _` here",
        ),
        (
            "(@A, use _ : Show(A), x) => x",
            "a `use` member is written `use _` here",
        ),
        (
            "let f(n, use Show(n)) => n; f(1)",
            "a `use` member is written `use _` here",
        ),
        (
            "(n, @Holds(0 < n)) => n",
            "after `@` a binder is read here, not a type",
        ),
        (
            "Fm { fm(@B, use d, a, b) => b }",
            "write the member as `use _`",
        ),
        (
            "Fm { fm(@B, use Show(B), a, b) => b }",
            "a `use` member is written `use _` here",
        ),
        // Where no mark, or not this one, is taken.
        (
            "induct P : Type | pack(@A : Type, use Show(A), value : A) end u",
            "a constructor's payload takes no `use` member",
        ),
        (
            "induct Fin : (@n : Nat) -> Type | zero() : (1) end u",
            "an index takes no mark",
        ),
        (
            "struct Has(A : Type) : Type { use Show(A), value : A } u",
            "a structure's field takes no `use` member",
        ),
        ("{use Show(Nat), Nat}", "a tuple type's field takes no mark"),
        ("{@n : Nat, Nat}", "a tuple type's field takes no mark"),
        (
            "concept C(A : Type) : Type { @c : Nat } u",
            "a concept's field takes no `@`",
        ),
        (
            "let Over { use _, over } = d; u",
            "a pattern takes no `use` member",
        ),
        (
            "match d | Over { use _, over } => over end",
            "a pattern takes no `use` member",
        ),
        (
            "match t | two(use n, m) => m end",
            "a pattern takes no `use` member",
        ),
    ] {
        let report = source
            .parse::<Entrypoint>()
            .expect_err("the form is refused")
            .format();
        assert!(report.contains(rule), "{source:?} reported {report}");
        assert!(
            !report.contains("expected: `"),
            "{source:?} reported {report}"
        );
    }
}

/// A declaration's parameter list is its own past the `(`, so a plain or `@` member written without its type is reported where its `:` is missing. Left recoverable, the list was dropped and the head read on as one with no parameters, which reported the `:` it wanted at the parenthesis.
#[test]
fn a_declarations_member_written_alone_is_reported_where_it_stands() {
    for source in [
        "induct Box(@A) : Type | box(x : A) end u",
        "struct Box(A) : Type { x : A } u",
        "concept Box(A) : Type { x : A } u",
    ] {
        let error = source
            .parse::<Entrypoint>()
            .expect_err("the member is no parameter");
        let report = error.format();
        assert!(
            report.contains("obtained: `)`\n│  expected: `:`"),
            "{source:?} reported {report}"
        );
        assert_eq!(
            error.report().span().map(|span| span.start),
            source.find(')'),
            "{source:?} reported {report}"
        );
    }
}

/// Under a mark `_` holds a hidden member's place, as a call's argument and as a literal's entry, and it is read as that held place and as no name; written plain, or anywhere else a term is read, it is no term.
#[test]
fn a_held_place_is_written_under_a_mark_alone() {
    let held = |term: &Term| matches!(term.as_subterm(), Subterm::Held(()));

    let call = "f(@_, use _, x)".parse::<Term>().expect("a call parses");
    let Subterm::Apply(apply) = call.as_subterm() else {
        panic!("{call:?} is no call");
    };
    let marked = apply
        .arguments
        .iter()
        .map(|argument| (argument.plicity, held(&argument.term)))
        .collect::<Vec<_>>();
    assert_eq!(
        marked,
        [
            (Plicity::Implicit, true),
            (Plicity::Witness, true),
            (Plicity::Explicit, false)
        ]
    );

    let literal = "S { @_, use _, x = 1 }"
        .parse::<Term>()
        .expect("a literal parses");
    let Subterm::StructLit(literal) = literal.as_subterm() else {
        panic!("{literal:?} is no literal");
    };
    let entries = literal
        .entries
        .iter()
        .map(|entry| match entry {
            StructLitEntry::Implicit(field) => held(&field.value),
            StructLitEntry::Use(term) => held(term),
            _ => false,
        })
        .collect::<Vec<_>>();
    assert_eq!(entries, [true, true, false]);

    for (source, told) in [
        ("f(_, x)", "obtained: `_`\n│  expected: `)`"),
        ("_", "obtained: `_`\n│  expected: a term"),
        ("(_)", "obtained: the end of the file\n│  expected: `=>`"),
    ] {
        let report = source.parse::<Term>().unwrap_err().format();
        assert!(report.contains(told), "{report}");
    }
}
