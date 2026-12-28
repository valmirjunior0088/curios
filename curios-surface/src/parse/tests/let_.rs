//! `def` and `test` declarations, the span each declaration's label takes, and what a `let` binds in a block.

use {crate::*, curios_common::Plicity, curios_module::SYNTAX};

#[test]
fn def_without_pub() {
    assert_eq!(
        "def x : Type = Type;".parse::<Module>().unwrap().items,
        vec![TopItem::Def(TopDef {
            core: (),
            doc: None,
            vis_pub: false,
            label: "x".into(),
            signature: DefSignature::Name {
                type_: Subterm::Type.into(),
                body: Subterm::Type.into(),
            },
        })]
    );
}

#[test]
fn def_with_pub() {
    assert_eq!(
        "pub def x : Type = Type;".parse::<Module>().unwrap().items,
        vec![TopItem::Def(TopDef {
            core: (),
            doc: None,
            vis_pub: true,
            label: "x".into(),
            signature: DefSignature::Name {
                type_: Subterm::Type.into(),
                body: Subterm::Type.into(),
            },
        })]
    );
}

/// Only a `let` may leave its type out: a definition without one is refused by the rule, with the caret on the `=`, rather than by the sugar's `expected: `(``, which named one of the two tokens that would have served.
#[test]
fn a_definition_states_its_type() {
    let report = "def x = Type;".parse::<Module>().unwrap_err().format();
    assert!(
        report.contains("this definition states no type")
            && report.contains("only a `let` may leave its type out"),
        "reported {report}"
    );
    assert!(
        report.contains("│  1 │ def x = Type;\n│    │       ^\n"),
        "reported {report}"
    );
    assert!(!report.contains("expected: `(`"), "reported {report}");
}

/// What the text of `signature` is refused at, and why: in a private definition, in a public one, and in a `let` of a function's body.
fn refusals(signature: &str) -> [(String, String); 3] {
    [
        format!("def {signature};"),
        format!("pub def {signature};"),
        format!("pub def f() -> Nat =>\n    let {signature};\n    1;"),
    ]
    .map(|source| {
        let report = source.parse::<Module>().expect_err(&source).report();
        let span = report.span().expect("a syntax error is located");

        (
            source[span.start..span.end].to_string(),
            report.message().to_string(),
        )
    })
}

/// A name followed by none of what may follow one is told each thing that may, under the name that was read, a definition's type among them and a `let`'s value besides: a type left without its colon, and a word, a part of a word or an arrow another language writes there, are each told what is true of them.
#[test]
fn a_binding_is_told_what_may_follow_the_name_it_was_read_by() {
    for (signature, at, name) in [
        ("b Nat = 1", "Nat", "b"),
        ("mut b = 1", "b", "mut"),
        ("my-b: Nat = 1", "-", "my"),
        ("b <- read()", "<-", "b"),
        ("add x y = x", "x", "add"),
    ] {
        let defined = "`:` and a type, or `(` and parameters";
        let bound = "`:` and a type, `(` and parameters, or `=` and a value";
        for ((refused, said), due) in refusals(signature)
            .into_iter()
            .zip([defined, defined, bound])
        {
            assert_eq!(refused, at, "{signature}: {said}");
            assert!(
                said.contains(&format!("expected: {due}, after the name `{name}`")),
                "{signature}: {said}"
            );
        }
    }
}

/// A parameter another language writes in brackets of its own is refused by where this one writes it. A struct pattern whose field was given a `:` opens no list past its brace, and is told of the pattern.
#[test]
fn a_parameter_outside_the_one_list_is_told_where_it_stands() {
    for (signature, at) in [
        ("id{A: Type}(a: A) -> A => a", "A: Type"),
        ("id {A B : Type} (a : A) : A := a", "A B : Type"),
        ("id[A](a: A) -> A => a", "["),
        ("id<A>(a: A) -> A => a", "<"),
    ] {
        for (refused, said) in refusals(signature) {
            assert_eq!(refused, at, "{signature}: {said}");
            assert!(
                said.contains("as in `(@A: Type, a: A)`"),
                "{signature}: {said}"
            );
        }
    }

    let [.., (_, said)] = refusals("P { x: a } = p");
    assert!(said.contains("a struct pattern closes with `}`"), "{said}");
}

#[test]
fn a_test_declaration_parses_and_round_trips() {
    let source = "test the_answer_holds => Test/assert(42 == 42);";
    let module = source.parse::<Module>().unwrap();
    let [TopItem::Test(test)] = module.items.as_slice() else {
        panic!("expected one test item, got {:?}", module.items);
    };
    assert_eq!(test.label, "the_answer_holds");
    let printed = module.printed(&SYNTAX).to_string();
    assert_eq!(
        printed.trim(),
        "test the_answer_holds =>\n    Test/assert(42 == 42);"
    );
    assert_eq!(printed.parse::<Module>().unwrap().items, module.items);
}

#[test]
fn a_test_takes_no_parameters() {
    // A name and a description, with nothing between them. A telescope would say the claim holds of every instantiation, which nothing but a proof decides — that is a `def` whose type states the claim — so parentheses are not part of this form, empty ones included.
    for source in [
        "test add_commutes(n: Nat, m: Nat) => Test/assert(true);",
        "test empty() => Test/assert(true);",
    ] {
        let report = source.parse::<Module>().unwrap_err().format();
        assert!(
            report.contains("obtained: `(`\n│  expected: `=>`"),
            "{report}"
        );
    }
}

/// A program's `test` item reports its own fault rather than becoming the program's tail.
#[test]
fn a_malformed_test_in_a_program_reports_its_own_fault() {
    // The fall-through a contextual word needs ends at the label, so each of these commits and names what it wanted. Falling through instead, the report would land on `ok`, where the tail the item became ran out.
    for (source, expected) in [
        ("test ok(n: Nat) => Test/assert(true);", "expected: `=>`"),
        ("test ok Test/assert(true);", "expected: `=>`"),
        ("test ok => Test/assert(true)", "expected: `;`"),
    ] {
        let error = source.parse::<Entrypoint>().unwrap_err().format();
        assert!(error.contains(expected), "{source}\n{error}");
    }
}

/// A declaration's label is spanned over the word alone, whatever whitespace follows it: the span is what a report about the declaration underlines.
#[test]
fn every_declaration_label_spans_its_word_alone() {
    let module = "pub def  x  : Type = Type;\nmod  Inner\ninduct  Foo  : Type | bar() end\nstruct  Pt  : Type { }\nconcept  Sh (A : Type) : Type { }\ntest  it  => Type;\nforeign  clock() -> Nat;"
        .parse::<Module>()
        .unwrap();
    let spelled = module
        .items
        .iter()
        .map(|item| match item {
            TopItem::Def(definition) => crate::parse::test_support::spelled(&definition.label),
            TopItem::Mod(item) => crate::parse::test_support::spelled(&item.label),
            TopItem::Induct(family) => crate::parse::test_support::spelled(&family.label),
            TopItem::Struct(structure) => crate::parse::test_support::spelled(&structure.label),
            TopItem::Concept(concept) => crate::parse::test_support::spelled(&concept.label),
            TopItem::Test(item) => crate::parse::test_support::spelled(&item.label),
            TopItem::Foreign(item) => crate::parse::test_support::spelled(&item.label),
            other => panic!("unexpected item {other:?}"),
        })
        .collect::<Vec<_>>();
    assert_eq!(spelled, ["x", "Inner", "Foo", "Pt", "Sh", "it", "clock"]);
}

// A `let` chain stands only as a body, so a value, an argument, a list element, a field's value and a parenthesized term each refuse one, naming the rule at its `let`.
#[test]
fn a_chain_where_a_term_is_read_is_refused_naming_the_rule() {
    for source in [
        "def f() -> Nat => let x = let y = 1; y; x;",
        "def f() -> Nat => g(1, let y = 1; y);",
        "def f() -> List(Nat) => [let y = 1; y];",
        "def f() -> P => P { x = let y = 1; y };",
        "def f() -> Nat => 1 + (let y = 1; y);",
    ] {
        let report = source.parse::<Module>().unwrap_err().format();
        assert!(
            report.contains("a `let` chain stands only as a body"),
            "{source:?} reported {report}"
        );
    }
}

// A chain is read where a body is: a function's and a top-level value's, a lambda's, an arm's, a test's, a function field's and a chain's own tail.
#[test]
fn a_chain_is_read_wherever_a_body_is() {
    for source in [
        "def f() -> Nat => let y = 1; y;",
        "def v : Nat = let y = 1; y;",
        "def f() -> (Nat) -> Nat => (n) => let y = n; y;",
        "def f(b: Bool) -> Nat => match b | true => let y = 1; y | false => 0 end;",
        "test t => let y = 1; Test/pass();",
        "def f() -> P => P { g(n) => let y = n; y };",
        "def f() -> Nat => let y = 1; let z = y; z;",
    ] {
        if let Err(error) = source.parse::<Module>() {
            panic!("{source:?} refused: {}", error.format());
        }
    }
}

/// A constructor pattern nests in a binder pattern whatever its own payloads are, a `_` among them, which no argument of the call it reads as is; and it is a local function's parameter wherever it stands among them.
#[test]
fn a_constructor_pattern_nests_with_a_blank_within_it() {
    for source in [
        "let cons(a, cons(b, _)) = v; b",
        "let cons(cons(_, a), b) = v; b",
        "let some(P { a = _ }) = p; x",
        "let some((a = _, b)) = p; b",
        "let some(@cons(_, @(a, _))) = p; a",
        "let f(some(_), n: Nat) => n; f",
        "let f(n: Nat, some(_)) => n; f",
    ] {
        let term = source
            .parse::<Term>()
            .unwrap_or_else(|error| panic!("{source}\n{}", error.format()));

        assert!(matches!(term.as_subterm(), Subterm::Let(_)), "{source}");
    }

    // The control: a definition names its parameters, so a pattern stands for none, with a blank in it or not.
    for source in [
        "let f(some(_)) -> Nat => 1; f",
        "let f(some(n)) -> Nat => 1; f",
    ] {
        let refusal = source.parse::<Term>().unwrap_err().format();

        assert!(
            refusal.contains("a definition names its plain"),
            "{source}\n{refusal}"
        );
    }
}

/// A `let` written `name(…) =` holds its value to the case `name`, its payloads binder patterns under their marks, and prints back as written; written with `=>`, as a lambda's body is, it defines a local function, its types left out where a lambda's may be, and a result in parentheses is the result and never a lambda's parameters.
#[test]
fn a_let_tells_a_constructor_pattern_from_a_local_function_at_its_arrow() {
    let first = |source: &str| {
        let Subterm::Let(let_) = source.parse::<Term>().unwrap().as_subterm().clone() else {
            panic!("expected a let");
        };
        let_.bindings[0].clone()
    };

    let held = first("let cons(head, @_, (a, b)) = whole; head");
    let Pattern::Variant(VariantPattern { tag, args }) = &held.binder else {
        panic!("expected a constructor pattern, got {:?}", held.binder);
    };
    assert_eq!(tag.as_str(), "cons");
    assert_eq!(
        args.iter().map(|(mark, _)| *mark).collect::<Vec<_>>(),
        [Plicity::Explicit, Plicity::Implicit, Plicity::Explicit]
    );
    assert!(matches!(held.signature, LetSignature::Value(_)));
    assert!(matches!(
        first("let refl() = p; u").binder,
        Pattern::Variant { .. }
    ));

    let defined = first("let one() -> Nat => 1; one()");
    assert!(matches!(defined.binder, Pattern::Binder(_)));
    assert!(matches!(
        defined.signature,
        LetSignature::Stated(DefSignature::Func(_))
    ));

    let untyped = first("let increment(n) => n + 1; increment(1)");
    assert!(matches!(untyped.binder, Pattern::Binder(_)));
    assert!(matches!(
        &untyped.signature,
        LetSignature::Lambda(Func { params, .. }) if params.len() == 1
    ));

    let parenthesized = first("let wrap(n: Nat) -> (Nat) => n; wrap(1)");
    let LetSignature::Stated(DefSignature::Func(FuncSignature { output, body, .. })) =
        &parenthesized.signature
    else {
        panic!("expected a function, got {:?}", parenthesized.signature);
    };
    assert!(
        !matches!(output.as_subterm(), Subterm::Func(_)),
        "the result read as a lambda: {output:?}"
    );
    assert!(
        matches!(body.as_subterm(), Subterm::Name(_)),
        "the body is {body:?}"
    );

    for source in [
        "let cons(head, @_, (a, b)) = whole; head",
        "let refl() = p; u",
        "let increment(n) => n + 1; increment(1)",
        "let wrap(n: Nat) -> (Nat) => n; wrap(1)",
    ] {
        let term = source.parse::<Term>().unwrap();
        assert_eq!(
            term.printed(&SYNTAX).to_string().parse::<Term>().unwrap(),
            term,
            "round-trip failed for {source:?}"
        );
    }
}
