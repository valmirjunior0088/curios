//! What Curios/Core reads back: every node and module as itself, a member, a local and a node met again, and the forms refused where they stand.

use {
    super::test_support::*,
    crate::{
        CoreFile, CoreText, Faithful, FormScope, Refusal, SYNTAX, Spellable, Spelling,
        parse_whole_term, to_core,
    },
    curios_common::{Authored, Plicity, Qualifier, Source},
    curios_core::{
        Build, CalleeId, Cases, Declarations, Definition, DefinitionKind, Field, Foreign, Free,
        Global, GroundSort, HeadKey, Intrinsic, Item, Level, Match, MetavarId, MetavarOrigin, Nat,
        Nominal, Nominals, Proj, Quality, QualityParam, RecItem, Sort, StructDecl, Subterm,
        Telescope, Term, UniverseContext, UniverseParam, Universes, Var, WitnessId, WitnessKey,
        WitnessOrigin,
    },
    curios_num::Floating,
    std::rc::Rc,
};

/// The module `declarations`' Curios/Core reads back as.
fn module_read_back(declarations: &Declarations) -> Declarations {
    let text = declarations.faithful(&SYNTAX).to_string();
    let file = text
        .parse::<CoreFile>()
        .unwrap_or_else(|error| panic!("{text}\n{}", error.format()));
    let (read, entry) = to_core(&file, &FormScope::over(SYNTAX, []))
        .unwrap_or_else(|error| panic!("{text}\n{error}"));
    assert!(entry.is_none(), "{text}");

    read
}

/// A constructor is its family's, made of the family's entry, and no kind a definition states: a definition stating itself one is refused where Curios/Core reads it, by the kinds a definition does state.
#[test]
fn a_definition_stating_itself_a_constructor_is_refused_where_it_is_read() {
    let text = "induct /Bit: pub Type\n| one()\nend\n#{kind = InductiveConstructor { owner = /Bit, tag = two }} def /Bit/two: /Bit = 1;\n";
    let file = text.parse::<CoreFile>().unwrap();
    let error = to_core(&file, &FormScope::over(SYNTAX, []))
        .map(|_| ())
        .expect_err(text);

    assert!(
        matches!(&error.refusal, Refusal::Malformed(what) if what.contains("`Witness` or `Test`")),
        "{:?}",
        error.refusal
    );
}

/// Every node a test above writes reads back as itself: closed under a function where it names a local, since a reader mints a local of its own for a word no binder binds.
#[test]
fn every_node_written_reads_back_as_itself() {
    let n = Free::local(0, Some("n"));
    let three = Term::intrinsic(Intrinsic::Nat(Nat::new(3usize)));
    let one = || Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
    let over = |binder: Free, term: Term| Term::func([(binder, nat_type())], term);
    let at = Universes {
        levels: vec![Level::param(UniverseParam(0))],
        qualities: vec![Quality::Type],
    };
    let instance = Term::instance(global(&["f"]), at);
    let witness = Global::Witness(WitnessId::Spelled {
        concept: Authored::from(["std", "Show"]),
        key: WitnessKey::from([HeadKey::Nat]),
        module: Qualifier::from(["std", "Nat"]),
        place: 0,
    });
    let show = global(&["std", "Show", "Show"]);
    let terms = [
        Term::type_ground(),
        Term::prop(),
        Term::type_at(Level::zero().succ().expect("level zero has a successor")),
        Term::from(Subterm::Sort(Sort {
            quality: Quality::Param(QualityParam(1)),
            level: Level::zero(),
        })),
        instance.clone(),
        Term::apply(instance, [nat_type()]),
        over(
            n,
            Term::intrinsic(Intrinsic::nat_add(Term::free_var(&n), three.clone())),
        ),
        three,
        Term::intrinsic(Intrinsic::Bool(true)),
        Term::intrinsic(Intrinsic::Flt(Floating::infinite(true))),
        Term::induct_type(global(&["Eq"]), [nat_type()], [one(), one()]),
        Term::variant(global(&["Result"]), [nat_type()], "success", [one()]),
        Term::var(Var::bound(2)),
        Term::hole(7),
        over(
            n,
            Term::from(Subterm::Proj(Proj {
                head: Term::free_var(&n),
                field: Field::Struct(global(&["Pair"]), 0),
            })),
        ),
        over(
            n,
            Term::from(Subterm::Match(Match {
                head: Term::free_var(&n),
                goal: nat_type(),
                cases: Cases::Bool {
                    false_case: one(),
                    true_case: one(),
                },
            })),
        ),
        over(
            n,
            Term::induct_type(global(&["Sign"]), Vec::<Term>::new(), [Term::free_var(&n)]),
        ),
        Term::instance(witness, Universes::default()),
        Term::metavar_birthed(
            MetavarId(3),
            MetavarOrigin::Witness(WitnessOrigin {
                func: CalleeId::Method {
                    concept: show,
                    field: "show".into(),
                },
                role: None,
            }),
            Vec::new(),
        ),
    ];

    for term in terms {
        assert_eq!(read_back(&term), term, "{}", written(&term));
    }
}

/// Every module a test above writes reads back as itself: a family from its form, and a record from its form.
#[test]
fn every_module_written_reads_back_as_itself() {
    let (a, b) = (Free::local(0, Some("A")), Free::local(1, Some("B")));
    let (fst, snd) = (Free::local(2, Some("fst")), Free::local(3, Some("snd")));
    let record = Nominals::new(vec![(
        global(&["Pair"]),
        Nominal::Struct(StructDecl {
            universe_context: UniverseContext::empty(),
            arity: Telescope::build(
                [(a, Term::type_ground()), (b, Term::type_ground())],
                Telescope::build([(fst, Term::free_var(&a)), (snd, Term::free_var(&b))], ()),
            ),
            result_sort: GroundSort::Type(Level::zero()),
            rep_public: true,
            polarities: Vec::new(),
            variances: Vec::new(),
        }),
    )]);
    let modules = [
        module(bit(), Vec::new()),
        Declarations {
            items: vec![Item::Nominal(record)].into(),
        },
    ];

    for declarations in modules {
        assert_eq!(
            module_read_back(&declarations),
            declarations,
            "{}",
            declarations.faithful(&SYNTAX)
        );
    }
}

/// A group's member is named two ways inside its group, and each reads back as itself: by its path, which is what the group binds, and as an instance of it, a global the group binds nothing of, which is written under `#{node = Instance}`.
#[test]
fn a_member_named_at_its_instance_inside_its_group_reads_back_apart_from_its_binder() {
    let name = global(&["loop"]);
    let local = Free::local(905, Some("loop"));
    let grouped = |body: Term| {
        let definition = Definition {
            name,
            kind: DefinitionKind::Authored,
            universe_context: UniverseContext::empty(),
            proof: false,
            value_sort: None,
            type_: nat_type(),
            body,
        };
        Declarations {
            items: vec![Item::Rec(RecItem::new(vec![(local, definition)]))].into(),
        }
    };
    let by_its_binder = grouped(Term::free_var(&local));
    let at_its_instance = grouped(Term::instance(name, Universes::default()));

    assert_ne!(by_its_binder, at_its_instance);
    for declarations in [by_its_binder, at_its_instance] {
        assert_eq!(
            module_read_back(&declarations),
            declarations,
            "{}",
            declarations.faithful(&SYNTAX)
        );
    }
}

/// A recursion is named as its first member is, so one a witness leads is named by the witness's identity, which no path of words spells, and its text reads back.
#[test]
fn a_recursion_a_witness_leads_is_named_by_the_witness_and_reads_back() {
    let text = "\
#{rec = /m/witness~/C(/m/T), kind = Witness}
def /m/witness~/C(/m/T): (n: #NatType) -> #NatType =
    (n: #NatType) => /m/f(n);

#{rec = /m/witness~/C(/m/T)}
def /m/f: (n: #NatType) -> #NatType =
    (n: #NatType) => /m/witness~/C(/m/T)(n);
";
    let file = text.parse::<CoreFile>().expect("the text parses");
    let (declarations, _) = to_core(&file, &FormScope::over(SYNTAX, [])).expect("the text reads");

    assert!(
        declarations
            .faithful(&SYNTAX)
            .to_string()
            .contains("#{rec = /m/witness~/C(/m/T)}"),
        "{}",
        declarations.faithful(&SYNTAX)
    );
    assert_eq!(module_read_back(&declarations), declarations);
}

/// A recursion's member states its inhabitant as a term over the group, a member it names by its path being the group's own, and its text reads back; one that states none reads back stating none, and a definition by itself has none to state.
#[test]
fn a_member_states_its_inhabitant_and_reads_back() {
    let text = "\
#{rec = /f, inhabitant = (c: #IoType(#NatType)) => (k: #NatType) => c}
def /f: (k: #NatType) -> #IoType(#NatType) =
    (k: #NatType) => /g(k);

#{rec = /f, inhabitant = () => /f}
def /g: (k: #NatType) -> #IoType(#NatType) =
    (k: #NatType) => /h(k);

#{rec = /f}
def /h: (k: #NatType) -> #IoType(#NatType) =
    (k: #NatType) => /f(k);
";
    let read = |text: &str| {
        let file = text.parse::<CoreFile>().expect("the text parses");
        to_core(&file, &FormScope::over(SYNTAX, [])).map(|(declarations, _)| declarations)
    };
    let declarations = read(text).expect("the text reads");
    let [Item::Rec(rec)] = declarations.items.iter().collect::<Vec<_>>()[..] else {
        panic!("one recursion");
    };
    let members = ["f", "g", "h"].map(|name| {
        Term::instance(
            global(&[name]),
            UniverseContext::empty().identity_instance(),
        )
    });
    let inhabitants = rec.inhabitants(&members);

    assert!(inhabitants[0].is_some());
    assert_eq!(
        inhabitants[1..],
        [
            Some(Term::func(Vec::<(Free, Term)>::new(), members[0].clone())),
            None
        ]
    );
    assert_eq!(module_read_back(&declarations), declarations);

    let refused = read("#{inhabitant = () => 0}\ndef /a: #NatType = 1;\n")
        .expect_err("a definition by itself states no inhabitant");
    assert_eq!(
        refused.refusal,
        Refusal::UnknownField("inhabitant".to_string())
    );
}

/// A local no binder in the text binds is written whole by its identity and read back as that local, which a reader's own binders are minted apart from; a report names it by its word alone.
#[test]
fn a_local_no_binder_binds_reads_back_as_itself() {
    let stray = Free::local(0, Some("stray"));
    let term = Term::func(
        [(Free::local(1, Some("x")), nat_type())],
        Term::free_var(&stray),
    );
    let whole = Rc::new(Spelling::core_text(&SYNTAX).written_whole());
    let text = term.spelled(&whole).to_string();
    let parsed = parse_whole_term::<CoreText>(&Source::inline(&text))
        .unwrap_or_else(|error| panic!("{text}\n{}", error.format()));

    assert_eq!(text, "(x: #NatType) => #{binding = Free(0)} stray");
    let read = term_to_core(&parsed).unwrap_or_else(|error| panic!("{text}\n{error}"));
    assert_eq!(read, term, "{text}");
    assert_eq!(written(&term), "(x: #NatType) => stray");
}

/// A text names a node once, `#{share = k}` before its form, and stands it again as `#{share = k} _`, which reads back as that one node: a tuple type whose two fields are one pair type holds four nodes, its own, the pair's and the pair's two fields', where seven would stand had each field been written out.
#[test]
fn a_node_a_text_names_is_that_one_node_wherever_it_stands_again() {
    let text = "{first: #{share = 0} ({a: #NatType, b: #NatType}), second: #{share = 0} _}";
    let parsed = parse_whole_term::<CoreText>(&Source::inline(text))
        .unwrap_or_else(|error| panic!("{}", error.format()));
    let read = term_to_core(&parsed).unwrap_or_else(|error| panic!("{error}"));
    let pair = Term::tuple_type([
        (Free::local(0, Some("a")), nat_type()),
        (Free::local(1, Some("b")), nat_type()),
    ]);

    assert_eq!(
        read,
        Term::tuple_type([
            (Free::local(2, Some("first")), pair.clone()),
            (Free::local(3, Some("second")), pair),
        ])
    );
    assert_eq!(read.distinct_nodes(), 4);
}

/// A family's match names the family it takes apart, `#{cases = {family = /F}}`, which a reading with no types reads its arms' payloads off: one naming none is refused where it stands, and so is a split of a boolean naming one, since it takes no family apart.
#[test]
fn a_familys_match_names_its_family_and_no_other_match_names_one() {
    for (text, what) in [
        (
            "(x: #NatType) => #{goal = #NatType} match x | a() => 0 end",
            "a family's match's family, `#{cases = {family = /F}}`",
        ),
        (
            "#{goal = #NatType, cases = {family = /F}} match true | false => 0 | true => 1 end",
            "`cases` fields this match's cases hold",
        ),
    ] {
        assert_eq!(refused(text).0, Refusal::Malformed(what), "{text}");
    }
}

/// A constructor is named in its family, so a value written as the call of a name that stands in none is refused where the call is.
#[test]
fn a_constructors_value_is_the_call_of_a_name_in_a_family() {
    let text = "#{node = Variant} /some(@#NatType, 3)";

    assert_eq!(
        refused(text),
        (
            Refusal::Malformed("a constructor's call, `/F/tag(@params, payload)`"),
            text.find("/some"),
        )
    );
}

/// The sort a definition states its value inhabits is written as a sort: a type is refused where the field holds it, and so is a term that comes to one.
#[test]
fn a_value_sort_that_is_no_sort_is_refused_where_it_is_read() {
    let read = |sort: &str| {
        let text = format!("#{{value_sort = {sort}}}\ndef /T: Type = #NatType;\n");
        let file = text.parse::<CoreFile>().unwrap();

        to_core(&file, &FormScope::over(SYNTAX, [])).map(|_| ())
    };

    for sort in ["Type", "Prop", "#{level = 2} Type"] {
        read(sort).unwrap_or_else(|error| panic!("{sort}: {error}"));
    }
    for sort in ["#NatType", "((y: #NatType) => Type)(0)"] {
        assert_eq!(
            read(sort).expect_err(sort).refusal,
            Refusal::Malformed("a sort, `Type` or `Prop`"),
            "{sort}"
        );
    }
}

/// A family, a structure and a concept are each declared into `Type` or `Prop`: a type is refused where a header holds it, and so are a term that comes to a sort and a sort left to a caller.
#[test]
fn a_declaration_into_no_ground_sort_is_refused_where_it_is_read() {
    let read = |form: &str, sort: &str| {
        let text = form.replace("SORT", sort);
        let file = text
            .parse::<CoreFile>()
            .unwrap_or_else(|error| panic!("{text}\n{}", error.format()));

        to_core(&file, &FormScope::over(SYNTAX, [])).map(|_| ())
    };

    for form in [
        "induct /T: pub SORT\nend\n",
        "struct /T: pub SORT { x: #NatType }\n",
        "concept /T(A: Type): pub SORT { x: #NatType }\n",
    ] {
        for sort in ["Type", "Prop", "#{level = 2} Type"] {
            read(form, sort).unwrap_or_else(|error| panic!("{form}{sort}: {error}"));
        }
        for sort in ["(#NatType)", "(((s: Type) => s)(Prop))", "(Sort)"] {
            assert_eq!(
                read(form, sort).expect_err(sort).refusal,
                Refusal::Malformed("a sort, `Type` or `Prop`"),
                "{form}{sort}"
            );
        }
    }
}

/// A family's cases are under distinct tags ([`curios_core::Constructors`]), so a case whose tag a case before it has is refused by name where it stands rather than read hidden behind the earlier one, which every reader of the family would resolve the tag to.
#[test]
fn a_family_naming_one_case_twice_is_refused_where_the_repeat_stands() {
    let text = "induct /Two: pub Type\n| a()\n| a()\nend\n";
    let file = text.parse::<CoreFile>().unwrap();
    let error = to_core(&file, &FormScope::over(SYNTAX, []))
        .map(|_| ())
        .expect_err(text);

    assert_eq!(
        (error.refusal, error.span.map(|span| span.start)),
        (Refusal::RepeatedCase("a".to_string()), Some(30)),
    );
}

/// A level's `max` holds one part a head and one constant, as the printer writes it, so a `max` naming one twice is refused by name where the repeat stands rather than read as one of the two: `max(u + 1, u)` would otherwise be `u`, a level below the one written, and `max(5, 0)` would be `0`.
#[test]
fn a_max_naming_one_part_twice_is_refused_where_the_repeat_stands() {
    for (text, part, at) in [
        ("#{level = max(u + 1, u)} Type", "`u`", 21),
        ("#{level = max(5, 0)} Type", "a constant", 17),
    ] {
        assert_eq!(
            refused(text),
            (Refusal::RepeatedLevelPart(part.to_string()), Some(at)),
            "{text}"
        );
    }
}

/// A dispatch's keys are written ascending, each once, as the switch they read as holds them ([`curios_core::Keyed`]), so a key at or below one before it is refused where its arm stands rather than read as a switch other than the one written.
#[test]
fn a_dispatch_key_out_of_order_is_refused_where_its_arm_stands() {
    for text in [
        "#{goal = #NatType} match 5 | 3 => 0 | 1 => 1 | _ => 2 end",
        "#{goal = #NatType} match 5 | 1 => 0 | 1 => 1 | _ => 2 end",
    ] {
        assert_eq!(
            refused(text),
            (Refusal::DisorderedKey("1".to_string()), Some(43)),
            "{text}"
        );
    }
}

/// A declaration that names a recursion in its decorator is a member of it, alone or beside the others: the members stand together under their first's name, each a declaration of one kind under one scheme, and each way a text departs from that is refused where it does.
#[test]
fn a_recursion_is_the_declarations_that_name_it_together() {
    let read = |text: &str| {
        let file = text
            .parse::<CoreFile>()
            .unwrap_or_else(|error| panic!("{text}\n{}", error.format()));
        to_core(&file, &FormScope::over(SYNTAX, []))
            .map(|(declarations, _)| {
                declarations
                    .items
                    .iter()
                    .map(|item| (matches!(item, Item::Rec(_)), item.declared_names().len()))
                    .collect::<Vec<_>>()
            })
            .map_err(|error| {
                let at = error
                    .span
                    .map(|span| text[span.start..span.end].to_string());
                (error.refusal, at)
            })
    };
    let f = "#{rec = /f}\ndef /f: #NatType = 1;\n";
    let g = "#{rec = /f}\ndef /g: #NatType = 2;\n";
    let h = "def /h: #NatType = 3;\n";

    assert_eq!(read(h), Ok(vec![(false, 1)]));
    assert_eq!(read(f), Ok(vec![(true, 1)]));
    assert_eq!(read(&[f, g, h].concat()), Ok(vec![(true, 2), (false, 1)]));
    assert_eq!(
        read("#{rec = /A}\ninduct /A: Type\nend\n#{rec = /A}\ninduct /B: Type\nend\n"),
        Ok(vec![(false, 2)])
    );

    assert_eq!(
        read(&[f, h, g].concat()),
        Err((
            Refusal::PartedRecursion("/f".to_string()),
            Some("/f".to_string())
        ))
    );
    assert_eq!(
        read(g),
        Err((
            Refusal::Malformed("a recursion's name, its first member's"),
            Some("/f".to_string())
        ))
    );
    assert_eq!(
        read("#{rec = /A}\ninduct /A: Type\nend\n#{rec = /A}\ndef /b: #NatType = 1;\n"),
        Err((Refusal::MixedRecursion, Some("/b".to_string())))
    );
    assert_eq!(
        read("#{rec = /b}\ndef /b: #NatType = 1;\n#{rec = /b}\ninduct /A: Type\nend\n"),
        Err((Refusal::MixedRecursion, Some("/A".to_string())))
    );
    assert_eq!(
        read(
            &[
                f,
                "#{rec = /f, universe_context = {parameter_count = 1}}\ndef /g: #NatType = 2;\n"
            ]
            .concat()
        ),
        Err((
            Refusal::Malformed("one scheme over a recursion, which each of its members states"),
            Some("/g".to_string())
        ))
    );
    assert_eq!(
        read("#{node = Foo}\ndef /f: #NatType = 1;\n"),
        Err((
            Refusal::UnknownField("node".to_string()),
            Some("node".to_string())
        ))
    );
}

/// A declaration that names itself is a recursion, and one whose text does not say so is refused at its name: a definition by its value, in an arm no value takes as anywhere else, or by its type, and a `foreign` by its type. Stated, it is read, and a family binds its own name.
#[test]
fn a_declaration_that_names_itself_states_its_recursion() {
    let read = |text: &str| {
        let file = text
            .parse::<CoreFile>()
            .unwrap_or_else(|error| panic!("{text}\n{}", error.format()));
        to_core(&file, &FormScope::over(SYNTAX, []))
            .map(|_| ())
            .map_err(|error| {
                let at = error
                    .span
                    .map(|span| text[span.start..span.end].to_string());
                (error.refusal, at)
            })
    };
    let refused = Err((
        Refusal::UnstatedRecursion("/f".to_string()),
        Some("/f".to_string()),
    ));
    let untaken = "def /f: (n: #NatType) -> #NatType = (n: #NatType) => #{goal = #NatType} match 0 | 0 => n | k + 1 => /f(k) end;\n";

    for text in [
        untaken,
        "def /f: #NatType = /f;\n",
        "def /f: /h(/f) = 1;\n",
        "foreign /f(/h(/f)) -> #NatType;\n",
    ] {
        assert_eq!(read(text), refused, "{text}");
    }
    assert_eq!(read(&["#{rec = /f}\n", untaken].concat()), Ok(()));
    assert_eq!(read("induct /T: Type\n| more(rest: /T)\nend\n"), Ok(()));
}

/// A `foreign` is what a call of it takes and answers, under its scheme, and reads back as itself; it holds no host's name, and a witness's identity, which spells no path a host could be asked for, is no name of one.
#[test]
fn a_foreign_reads_back_as_what_a_call_takes_and_answers() {
    let (wanted, count) = (Free::local(0, None), Free::local(1, None));
    let foreign = |name: &str, parameters: usize, operands, answer: &Term| {
        Item::Foreign(Box::new(Foreign {
            name: global(&["a", name]),
            universe_context: UniverseContext {
                parameter_count: parameters,
                ..UniverseContext::empty()
            },
            signature: Telescope::<Term>::build_marked::<Vec<(Plicity, Free, Term)>, _, _>(
                operands,
                answer.clone(),
            ),
        }))
    };
    let declarations = Declarations {
        items: vec![
            foreign("clock", 0, Vec::new(), &nat_type()),
            foreign(
                "exit",
                1,
                vec![
                    (
                        Plicity::Implicit,
                        wanted,
                        Term::type_at(Level::param(UniverseParam(0))),
                    ),
                    (Plicity::Explicit, count, nat_type()),
                ],
                &Term::free_var(&wanted),
            ),
        ]
        .into(),
    };
    assert_eq!(module_read_back(&declarations), declarations);

    let refused = |text: &str| {
        let file = text
            .parse::<CoreFile>()
            .unwrap_or_else(|error| panic!("{text}\n{}", error.format()));

        to_core(&file, &FormScope::over(SYNTAX, []))
            .map(|_| ())
            .expect_err(text)
            .refusal
    };
    assert_eq!(
        refused("#{name = \"x\"}\nforeign /a/h(#NatType) -> #NatType;\n"),
        Refusal::UnknownField("name".to_string())
    );
    "foreign /witness~3(#NatType) -> #NatType;\n"
        .parse::<CoreFile>()
        .expect_err("a witness's identity names no `foreign`");
}

/// A scheme's count is a numeral that stands for that many levels or sorts, and a group is read at its scheme's own instance, made of each: a count past the length of its text, which could mention no more, is refused at the numeral, for levels and for sorts, before anything is made that many times.
#[test]
fn a_scheme_counting_more_than_its_text_is_long_is_refused_at_the_count() {
    let refused = |text: &str| {
        let file = text
            .parse::<CoreFile>()
            .unwrap_or_else(|error| panic!("{text}\n{}", error.format()));
        let error = to_core(&file, &FormScope::over(SYNTAX, []))
            .map(|_| ())
            .expect_err(text);

        (error.refusal, error.span.map(|span| span.start))
    };
    let count = 9_000_000_000_000_000_000;

    assert_eq!(
        refused(
            "#{rec = /a, universe_context = {parameter_count = 9000000000000000000}}\ndef /a: #NatType = 1;\n#{rec = /a, universe_context = {parameter_count = 9000000000000000000}}\ndef /b: #NatType = 2;\n"
        ),
        (Refusal::CountPastText(count), Some(50)),
    );
    assert_eq!(
        refused(
            "#{rec = /a, universe_context = {quality_count = 9000000000000000000}}\ndef /a: #NatType = 1;\n#{rec = /a, universe_context = {quality_count = 9000000000000000000}}\ndef /b: #NatType = 2;\n"
        ),
        (Refusal::CountPastText(count), Some(48)),
    );
}

/// The bound is the text's own length and no figure beside it: a count of as many as the text has bytes is read as stated, and one more is refused.
#[test]
fn a_scheme_counting_as_many_as_its_text_is_long_is_read() {
    let read = |text: &str| {
        let file = text
            .parse::<CoreFile>()
            .unwrap_or_else(|error| panic!("{text}\n{}", error.format()));
        to_core(&file, &FormScope::over(SYNTAX, []))
            .map(|(declarations, _)| {
                declarations.items[0].definitions()[0]
                    .universe_context
                    .parameter_count
            })
            .map_err(|error| error.refusal)
    };
    let at = "#{rec = /a, universe_context = {parameter_count = 156}}\ndef /a: #NatType = 1;\n#{rec = /a, universe_context = {parameter_count = 156}}\ndef /b: #NatType = 2;\n";
    let past = "#{rec = /a, universe_context = {parameter_count = 157}}\ndef /a: #NatType = 1;\n#{rec = /a, universe_context = {parameter_count = 157}}\ndef /b: #NatType = 2;\n";

    assert_eq!((at.len(), past.len()), (156, 156));
    assert_eq!(read(at), Ok(156));
    assert_eq!(read(past), Err(Refusal::CountPastText(157)));
}
