//! The forms a print writes: a foreign call, a tuple type, a successor and a numeral operand, a family's parameters and indices, a lambda and its body, a non-finite float, an append, the bound a print keeps, and a match's guards.

use {
    super::test_support::*,
    super::*,
    crate::{
        Arm, ELIDED, LoweredGuard, LoweredNumLit, LoweredPattern, Matrix, Numeral, Row, WrittenAt,
        WrittenPlace, embed,
    },
    curios_abi::{ForeignFunction, WireResults, WireReturn, WireSignature, WireType},
    curios_core::{Many, Scope, Telescope, TupleType, UniverseMetaId, UniverseParam},
    curios_module::SYNTAX,
    std::sync::Arc,
};

/// A call of a row prints as a call of the declaration that states it: with its list where it takes no operand, a `foreign` being a function of none and never a constant, and with the type a row that does not return is handed under its mark.
#[test]
fn a_foreign_call_prints_as_a_call_of_its_declaration() {
    let call = |label: &str, params: Vec<WireType>, returns: WireReturn, operands: Vec<Term>| {
        Term::foreign(
            Arc::new(ForeignFunction {
                name: format!("/host/{label}"),
                signature: WireSignature { params, returns },
            }),
            Global::Authored(Qualifier::from(["host", label])),
            operands,
        )
        .faithful(&SYNTAX)
        .to_string()
    };

    assert_eq!(
        call(
            "clock",
            Vec::new(),
            WireReturn::Answers(WireResults::single(WireType::Nat)),
            Vec::new(),
        ),
        "/host/clock()"
    );
    assert_eq!(
        call(
            "exit",
            vec![WireType::Byte],
            WireReturn::Never,
            vec![Term::tuple_type_unit(), Term::intrinsic(Intrinsic::Byte(3))],
        ),
        "/host/exit(@{}, 0x03)"
    );
}

/// A sequence appended to an element at a time is as many links as it holds elements, and its written run is read a link at a time: read at a depth where each link's frame, held, is more than a test's stack.
#[test]
fn a_run_of_many_appends_is_read_without_overflowing() {
    const DEEP: usize = 100_000;

    let item = Term::free_var(&Free::local(0, None));
    let mut run = Term::intrinsic(Intrinsic::Bytes(Binary::empty()));
    for _ in 0..DEEP {
        run = Term::intrinsic(Intrinsic::BytesAppend {
            bytes: run,
            element: item.clone(),
        });
    }

    assert_eq!(packed_run(&run).map(|run| run.len()), Some(DEEP));
}

/// Building a document descends once per link, so this is what [`sub`]'s guard is for — and the depth a diagnostic's term can reach is the elaborator's, not the writer's. Deep enough that a regression is a stack overflow rather than a slow test. The other two walks over a document, running and freeing it, are fixtured in `curios-print` at the same depth.
#[test]
fn a_deep_term_is_printed_without_overflowing() {
    const DEEP: usize = 100_000;

    let argument = Term::free_var(&Free::local(0, None));
    let mut term = Term::free_var(&Free::local(0, None));
    for _ in 0..DEEP {
        term = Term::apply(term, [argument.clone()]);
    }

    assert_eq!(
        term.faithful(&SYNTAX).to_string().matches('(').count(),
        DEEP
    );
}

/// A tuple type's unlabeled positions print as source writes them.
///
/// The rebuild that restores source labels reads them from [`Telescope::labels`], which renders a hintless binder as `""`. Restoring that as a *hint* would make every unlabeled position look labeled to this printer, and the rename map would then disambiguate the shared empty spelling into `2`, `3` — so `{Nat, Bool, Str}` printed as `{: Nat, 2: Bool, 3: Str}` in every report that named one.
#[test]
fn an_unlabeled_tuple_type_prints_without_labels() {
    let telescope = Telescope::build(
        [
            (Free::local(0, None), Term::intrinsic(Intrinsic::NatType)),
            (Free::local(1, None), Term::intrinsic(Intrinsic::BoolType)),
            (Free::local(2, None), Term::intrinsic(Intrinsic::ByteType)),
        ],
        (),
    );
    let labels = telescope.labels();
    let relabelled = telescope.clone().relabel(&labels);

    let tuple: Term = Subterm::TupleType(TupleType {
        telescope: relabelled,
    })
    .into();
    assert_eq!(tuple.faithful(&SYNTAX).to_string(), "{Nat, Bool, Byte}");
}

/// The other half of the same rule: a position the source *did* label keeps it through the identical rebuild.
#[test]
fn a_labeled_tuple_type_keeps_its_labels_through_a_rebuild() {
    let telescope = Telescope::build(
        [
            (
                Free::local(0, Some("fst")),
                Term::intrinsic(Intrinsic::NatType),
            ),
            (Free::local(1, None), Term::intrinsic(Intrinsic::BoolType)),
        ],
        (),
    );
    let labels = telescope.labels();
    let relabelled = telescope.clone().relabel(&labels);

    let tuple: Term = Subterm::TupleType(TupleType {
        telescope: relabelled,
    })
    .into();
    assert_eq!(tuple.faithful(&SYNTAX).to_string(), "{fst: Nat, Bool}");
}

/// A successor over a symbolic tail prints as `k + 1` without being an operator intrinsic, so as an operand it takes the parentheses an addition would. Printed bare, `n - (k + 1)` read as `n - k + 1`, which is `(n - k) + 1`.
#[test]
fn a_symbolic_successor_is_parenthesized_as_an_operand() {
    let n = Term::free_var(&Free::local(0, Some("n")));
    let successor = || {
        Term::intrinsic(Intrinsic::Nat(Nat::Succ(
            1usize.into(),
            Term::free_var(&Free::local(1, Some("k"))),
        )))
    };

    let difference = Term::intrinsic(Intrinsic::nat_sub(n.clone(), successor()));
    assert_eq!(difference.faithful(&SYNTAX).to_string(), "n - (k + 1)");

    let product = Term::intrinsic(Intrinsic::nat_mul(successor(), n));
    assert_eq!(product.faithful(&SYNTAX).to_string(), "(k + 1) * n");
}

/// A successor over zero is a numeral, which delimits itself.
#[test]
fn a_numeral_operand_prints_bare() {
    let n = Term::free_var(&Free::local(0, Some("n")));
    let difference = Term::intrinsic(Intrinsic::nat_sub(
        n,
        Term::intrinsic(Intrinsic::Nat(Nat::new(3usize))),
    ));
    assert_eq!(difference.faithful(&SYNTAX).to_string(), "n - 3");
}

/// A spelling that shortens `names` to their last segment and marks each as `marks` says, as a diagnostic's would.
fn spelling_of(names: &[(Global, Vec<Plicity>)]) -> Rc<Spelling> {
    let globals = names.iter().map(|(name, _)| *name).collect::<Vec<_>>();
    let mut plicities = Marks::new();
    for (name, marks) in names {
        plicities.insert(*name, Rc::new(marks.clone()));
    }
    Rc::new(
        Spelling::new(&SYNTAX)
            .with_short_names(Rc::new(build_shorten(&[], &globals)))
            .with_nominal_plicities(Rc::new(plicities)),
    )
}

fn numeral(value: usize) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(value)))
}

/// A family with parameters and indices prints the way its type-constructor function is applied — the parameters, then the indices, one call each — with the parameters marked as declared.
#[test]
fn an_indexed_family_prints_its_parameters_and_its_indices_in_two_calls() {
    let eq = Global::Authored(Qualifier::from(["std", "Eq"]));
    let spelling = spelling_of(&[(
        eq,
        vec![Plicity::Implicit, Plicity::Explicit, Plicity::Explicit],
    )]);

    let family = Term::induct_type(
        eq,
        [Term::intrinsic(Intrinsic::NatType)],
        [numeral(1), numeral(2)],
    );
    assert_eq!(family.spelled(&spelling).to_string(), "Eq(@Nat)(1, 2)");
}

/// A family with only parameters, or only indices, takes them in its one call.
#[test]
fn a_family_with_one_kind_of_argument_prints_in_one_call() {
    let option = Global::Authored(Qualifier::from(["std", "Option"]));
    let sign = Global::Authored(Qualifier::from(["std", "Sign"]));
    let spelling = spelling_of(&[
        (option, vec![Plicity::Explicit]),
        (sign, vec![Plicity::Explicit]),
    ]);

    let parameters = Term::induct_type(
        option,
        [Term::intrinsic(Intrinsic::NatType)],
        Vec::<Term>::new(),
    );
    assert_eq!(parameters.spelled(&spelling).to_string(), "Option(Nat)");

    let indices = Term::induct_type(sign, Vec::<Term>::new(), [numeral(7)]);
    assert_eq!(indices.spelled(&spelling).to_string(), "Sign(7)");
}

/// A lambda over exactly an indexed family's indices is the family at its parameters, which is writable because the family takes its indices in a call of their own.
#[test]
fn a_lambda_over_a_familys_indices_prints_as_the_family_at_its_parameters() {
    let accessible = Global::Authored(Qualifier::from(["std", "WellFounded", "Accessible"]));
    let spelling = spelling_of(&[(
        accessible,
        vec![Plicity::Implicit, Plicity::Explicit, Plicity::Explicit],
    )]);
    let a = Free::local(0, Some("A"));
    let r = Free::local(1, Some("R"));
    let x = Free::local(2, Some("x"));

    let lambda = Term::func(
        [(x, Term::free_var(&a))],
        Term::induct_type(
            accessible,
            [Term::free_var(&a), Term::free_var(&r)],
            [Term::free_var(&x)],
        ),
    );
    assert_eq!(lambda.spelled(&spelling).to_string(), "Accessible(@A, R)");
}

/// A family with no parameters contracts to its bare name.
#[test]
fn a_lambda_over_a_parameterless_familys_indices_prints_as_its_name() {
    let sign = Global::Authored(Qualifier::from(["std", "Sign"]));
    let spelling = spelling_of(&[(sign, vec![Plicity::Explicit])]);
    let i = Free::local(0, Some("i"));

    let lambda = Term::func(
        [(i, Term::intrinsic(Intrinsic::IntType))],
        Term::induct_type(sign, Vec::<Term>::new(), [Term::free_var(&i)]),
    );
    assert_eq!(lambda.spelled(&spelling).to_string(), "Sign");
}

/// A lambda over only some of the indices is no family at its parameters, and prints as the lambda it is.
#[test]
fn a_lambda_over_some_of_a_familys_indices_stays_a_lambda() {
    let eq = Global::Authored(Qualifier::from(["std", "Eq"]));
    let spelling = spelling_of(&[(
        eq,
        vec![Plicity::Implicit, Plicity::Explicit, Plicity::Explicit],
    )]);
    let y = Free::local(0, Some("y"));

    let lambda = Term::func(
        [(y, Term::intrinsic(Intrinsic::NatType))],
        Term::induct_type(
            eq,
            [Term::intrinsic(Intrinsic::NatType)],
            [numeral(1), Term::free_var(&y)],
        ),
    );
    assert_eq!(
        lambda.spelled(&spelling).to_string(),
        "(y) => Eq(@Nat)(1, y)"
    );
}

/// A lambda whose body fits stays on the arrow's line, so a diagnostic naming `(x) => x` does not split it in two. Its one parameter is parenthesized: a lambda's parameter list always is, and the parser refuses a bare `x => x`.
#[test]
fn a_short_lambda_body_stays_on_the_arrows_line() {
    let x = Free::local(0, Some("x"));
    let identity = Term::func(
        [(x, Term::intrinsic(Intrinsic::NatType))],
        Term::free_var(&x),
    );
    assert_eq!(identity.faithful(&SYNTAX).to_string(), "(x) => x");
}

/// A lambda applied where it stands is written in parentheses, the one spelling that reads back as the application: bare, `(x) => x(3)` is a lambda whose body applies `x`.
#[test]
fn an_applied_lambda_is_parenthesized() {
    let x = Free::local(0, Some("x"));
    let identity = Term::func(
        [(x, Term::intrinsic(Intrinsic::NatType))],
        Term::free_var(&x),
    );
    let applied = Term::apply(
        identity,
        [Term::intrinsic(Intrinsic::Nat(Nat::new(3usize)))],
    );
    assert_eq!(applied.faithful(&SYNTAX).to_string(), "((x) => x)(3)");
}

/// A `Flt` prints as what reads back as it, bit for bit: the infinities and the default NaN of either sign as their literals, and any other NaN, which no literal spells, as the call building it from its bytes.
#[test]
fn a_non_finite_flt_prints_as_what_reads_back_as_it() {
    let printed = |value: Floating| {
        Term::intrinsic(Intrinsic::Flt(value))
            .faithful(&SYNTAX)
            .to_string()
    };
    let negative = |value: Floating| value.copysign(Floating::infinite(true));

    assert_eq!(printed(Floating::infinite(false)), "+inf.0");
    assert_eq!(printed(Floating::infinite(true)), "-inf.0");
    assert_eq!(printed(Floating::nan()), "+nan.0");
    assert_eq!(printed(negative(Floating::nan())), "-nan.0");

    let payload = printed(Floating::from_bits(0x7ff8_0000_0000_0001));
    assert!(payload.contains("of_le_bytes(0x["), "{payload}");
}

/// An append prints as the literal a program writes it with, `0x[..acc, b]`, since the surface has no named form for one, and each append of a chain as its own: `0x[..acc, b, c]` appends its atoms to the empty value and concatenates them after `acc`, which conversion holds apart from appending them to `acc`. A list append prints the same way over `[…]`.
#[test]
fn an_append_prints_as_the_literal_that_writes_it() {
    let var = |index, hint| Term::free_var(&Free::local(index, Some(hint)));
    let append =
        |bytes: Term, element: Term| Term::intrinsic(Intrinsic::BytesAppend { bytes, element });

    assert_eq!(
        append(var(0, "acc"), var(1, "b"))
            .faithful(&SYNTAX)
            .to_string(),
        "0x[..acc, b]"
    );
    assert_eq!(
        append(append(var(0, "acc"), var(1, "b")), var(2, "c"))
            .faithful(&SYNTAX)
            .to_string(),
        "0x[..0x[..acc, b], c]"
    );

    let list = Term::intrinsic(Intrinsic::ListAppend {
        element: Term::intrinsic(Intrinsic::NatType),
        list: var(0, "xs"),
        item: var(1, "x"),
    });
    assert_eq!(list.faithful(&SYNTAX).to_string(), "[..xs, x]");
}

/// An empty operand of a concatenation prints as the operand it is, `[..xs, ..[]]`: conversion computes a concatenation on its first operand, so behind one that stands an empty operand is no unit it reads away, and a print that dropped it would show `[..xs]` for a term that is not `xs`. An atom appended to the empty value is that atom alone.
#[test]
fn an_empty_operand_of_a_concatenation_is_printed() {
    let var = |index, hint| Term::free_var(&Free::local(index, Some(hint)));
    let nat = || Term::intrinsic(Intrinsic::NatType);
    let no_items = || {
        Term::intrinsic(Intrinsic::List {
            element: nat(),
            items: Vec::new().into(),
        })
    };
    let no_bytes = || Term::intrinsic(Intrinsic::Bytes(Binary::empty()));

    let list = Term::intrinsic(Intrinsic::ListConcat {
        element: nat(),
        operands: vec![var(0, "xs"), no_items()],
    });
    assert_eq!(list.faithful(&SYNTAX).to_string(), "[..xs, ..[]]");

    let bytes = Term::intrinsic(Intrinsic::BytesConcat {
        operands: vec![var(0, "bs"), no_bytes()],
    });
    assert_eq!(bytes.faithful(&SYNTAX).to_string(), "0x[..bs, ..0x[]]");

    let atom = Term::intrinsic(Intrinsic::BytesAppend {
        bytes: no_bytes(),
        element: var(1, "b"),
    });
    assert_eq!(atom.faithful(&SYNTAX).to_string(), "0x[b]");

    let item = Term::intrinsic(Intrinsic::ListAppend {
        element: nat(),
        list: no_items(),
        item: var(1, "x"),
    });
    assert_eq!(item.faithful(&SYNTAX).to_string(), "[x]");
}

/// `base` paired with itself `depth` times over: a graph of `depth + 1` nodes whose print is a tree of `2^depth` leaves.
fn paired(base: Term, depth: usize) -> Term {
    let mut term = base;
    for _ in 0..depth {
        term = Term::tuple([term.clone(), term]);
    }
    term
}

/// A print is bounded by its term's graph and not by its tree: sixty levels of a pair naming the level below twice are sixty-one nodes and a print of 2⁶⁰ leaves, which renders its beginning and elides the rest. Both the render and the dry run a rename is built from are bounded, and they elide at the same subterms. A term with no subterm met after the allowance is spent still prints, since naming it costs what eliding it would.
#[test]
fn a_print_is_bounded_by_its_terms_graph() {
    let term = Term::tuple([paired(numeral(7), 60), numeral(0)]);

    let spelling = Spelling::new(&SYNTAX);
    let rename = Rc::new(build_rename(&display_names(&term), &spelling));
    let rendered = term
        .spelled(&Rc::new(spelling.with_pretty_names(rename)))
        .to_string();

    assert!(rendered.contains(ELIDED));
    assert!(
        rendered.ends_with(", 0)"),
        "{}",
        &rendered[rendered.len() - 40..]
    );
    assert!(rendered.len() < 400_000, "{} bytes", rendered.len());
}

/// And a term whose tree is within its allowance prints whole, however large: six thousand pairs that share nothing between them are past the floor three times over, and their tree is hardly more than their graph. Nothing below the floor is elided either, shared or not.
#[test]
fn a_print_within_its_allowance_is_whole() {
    let wide = Term::tuple((0..6_000).map(|index| Term::tuple([numeral(index), numeral(index)])))
        .faithful(&SYNTAX)
        .to_string();
    assert!(!wide.contains(ELIDED));
    assert!(
        wide.ends_with("(5999, 5999))"),
        "{}",
        &wide[wide.len() - 40..]
    );

    let shared = paired(numeral(7), 3).faithful(&SYNTAX).to_string();
    assert!(!shared.contains(ELIDED));
    assert_eq!(shared.matches('7').count(), 8);
}

/// A binder and an argument a declaration marks print under their marks, as source writes them.
#[test]
fn an_implicit_binder_and_argument_print_under_their_mark() {
    let binder_0 = Free::local(0, Some("T"));
    let x = Free::local(1, Some("x"));
    let foo = Free::local(2, Some("foo"));
    let binder_3 = Free::local(3, Some("Nat"));
    let function_type = Term::func_type_marked(
        [
            (Plicity::Implicit, binder_0, Term::type_ground()),
            (Plicity::Explicit, x, Term::free_var(&binder_0)),
        ],
        Term::free_var(&binder_0),
    );
    assert_eq!(
        function_type.faithful(&SYNTAX).to_string(),
        "(@T: Type, x: T) -> T"
    );

    let call = Term::apply_marked(
        Term::free_var(&foo),
        [
            (Plicity::Implicit, Term::free_var(&binder_3)),
            (Plicity::Explicit, Term::free_var(&x)),
        ],
    );
    assert_eq!(call.faithful(&SYNTAX).to_string(), "foo(@Nat, x)");
}

/// A match's default prints as a trailing `| _ =>` arm, after the enumerated constructors, as `Cases::Switch`'s default does.
#[test]
fn a_match_with_a_default_prints_its_catch_all_last() {
    let r = Free::local(0, Some("r"));
    let a = Free::local(1, Some("a"));
    let b = Free::local(2, Some("b"));
    let term = Term::induct_match_default(
        Global::Authored(Qualifier::from(["Option"])),
        Term::free_var(&r),
        Term::type_ground(),
        [("none", Vec::<Free>::new(), Term::free_var(&a))],
        Term::free_var(&b),
    );

    let printed = term.faithful(&SYNTAX).to_string();
    assert!(
        printed.contains("| none() =>") && printed.contains("| _ =>"),
        "expected an enumerated arm and a catch-all, got:\n{printed}"
    );
}

/// A metavariable prints as its id, and a constructor's value and its family's type as calls of their names.
#[test]
fn a_metavariable_prints_as_its_id_and_a_variant_as_a_call() {
    let result = Global::Authored(Qualifier::from(["Result"]));
    assert_eq!(Term::hole(7).faithful(&SYNTAX).to_string(), "?7");

    let value = Term::variant(result, [Term::hole(1)], "success", [Term::hole(2)]);
    assert_eq!(value.faithful(&SYNTAX).to_string(), "/Result/success(?2)");

    let type_ = Term::induct_type(
        result,
        [Term::intrinsic(Intrinsic::NatType), Term::hole(3)],
        Vec::<Term>::new(),
    );
    assert_eq!(type_.faithful(&SYNTAX).to_string(), "/Result(Nat, ?3)");
}

/// A level prints its normal form: the `max` of its atoms, each under its offset.
#[test]
fn a_level_prints_as_the_max_of_its_atoms() {
    let u = Level::meta(UniverseMetaId(0));
    let v = Level::meta(UniverseMetaId(1));
    let level = Level::max([
        Level::zero(),
        u.clone(),
        v.succ().unwrap(),
        u.checked_add(3).unwrap(),
    ]);

    assert_eq!(level.faithful().to_string(), "max(?u0+3,?u1+1)");
}

#[test]
fn level_parameter_names_stay_alphabetic_past_the_sixth() {
    let name = |index: usize| Level::param(UniverseParam(index)).faithful().to_string();
    assert_eq!(name(0), "u");
    assert_eq!(name(5), "z");
    // `u + 6` is `{` in ASCII; a stepping scheme that runs off `z` prints punctuation where a level name belongs.
    assert_eq!(name(6), "u1");
    assert_eq!(name(8), "w1");
    assert_eq!(name(12), "u2");
    for index in 0..64 {
        assert!(
            name(index).chars().all(|c| c.is_ascii_alphanumeric()),
            "level parameter {index} printed as {}",
            name(index)
        );
    }
}

/// A row's guards print after its pattern, each under the names written before it, a bind as its pattern and its value; and a matrix over `()` whose rows all write the wildcard `_`, which is what a match with no head lowers to, prints as one, its rows' guards alone and its last row the default.
#[test]
fn a_rows_guards_print_after_its_pattern_and_a_match_over_the_unit_value_prints_with_no_head() {
    let numeral = |n: usize| embed(&Term::intrinsic(Intrinsic::Nat(Nat::new(n))));
    let over = |binder: Free, term: Lowered| Scope::close(Many(1), &[&binder], term);
    let nothing = |term: Lowered| Scope::constant(Many(0), term);
    let row = |pattern: LoweredPattern,
               guards: Vec<LoweredGuard>,
               body: Scope<Many, Lowered, WrittenPlace>| Arm {
        alternatives: vec![Row::new(pattern, guards, body, WrittenAt::default())],
    };
    let x = Free::local(0, Some("x"));
    let flag = Lowered::intrinsic(Intrinsic::<Lowered>::Bool(true));
    let spelling = Rc::new(Spelling::new(&SYNTAX));

    let headed = Lowered::matrix(Matrix {
        head: numeral(1),
        arms: vec![
            row(
                LoweredPattern::Binder,
                vec![
                    LoweredGuard::Holds(over(x, flag.clone())),
                    LoweredGuard::Binds {
                        pattern: LoweredPattern::Literal(LoweredNumLit::Number(Numeral::Natural(
                            Natural::zero(),
                        ))),
                        value: over(x, Lowered::free_var(&x)),
                    },
                ],
                over(x, Lowered::free_var(&x)),
            ),
            row(LoweredPattern::WILDCARD, Vec::new(), nothing(numeral(1))),
        ],
    });
    assert_eq!(
        headed.spelled(&spelling).to_string(),
        "match 1 | x, true, let 0 = x => x | _ => 1 end"
    );

    let headless = Lowered::matrix(Matrix {
        head: Lowered::tuple(Vec::<Lowered>::new()),
        arms: vec![
            row(
                LoweredPattern::WILDCARD,
                vec![LoweredGuard::Holds(nothing(flag))],
                nothing(numeral(1)),
            ),
            row(LoweredPattern::WILDCARD, Vec::new(), nothing(numeral(0))),
        ],
    });
    assert_eq!(
        headless.spelled(&spelling).to_string(),
        "match | true => 1 | _ => 0 end"
    );
}

/// A concatenation's operands are spliced into the enclosing literal only where the literal reads back as the same value: a concatenation standing last is read after the operands before it, so `[..a, ..[..b, ..c]]` is `[..a, ..b, ..c]`, while one standing first is no part of a flat run, `[..[..a, ..b], ..c]`, and neither is the base of an element appended to a value that stands, `[..[..a, ..b], x]`. A run whose elements are all written splices wherever it stands.
#[test]
fn a_nesting_is_spliced_only_where_the_literal_reads_back_as_it() {
    let var = |index, hint| Term::free_var(&Free::local(index, Some(hint)));
    let nat = || Term::intrinsic(Intrinsic::NatType);
    let concat = |operands: Vec<Term>| {
        Term::intrinsic(Intrinsic::ListConcat {
            element: nat(),
            operands,
        })
    };
    let (a, b, c) = (|| var(0, "a"), || var(1, "b"), || var(2, "c"));

    let last = concat(vec![a(), concat(vec![b(), c()])]);
    assert_eq!(last.faithful(&SYNTAX).to_string(), "[..a, ..b, ..c]");

    let first = concat(vec![concat(vec![a(), b()]), c()]);
    assert_eq!(first.faithful(&SYNTAX).to_string(), "[..[..a, ..b], ..c]");

    let appended = Term::intrinsic(Intrinsic::ListAppend {
        element: nat(),
        list: concat(vec![a(), b()]),
        item: var(3, "x"),
    });
    assert_eq!(appended.faithful(&SYNTAX).to_string(), "[..[..a, ..b], x]");

    let written = concat(vec![
        a(),
        Term::intrinsic(Intrinsic::List {
            element: nat(),
            items: vec![var(3, "x")].into(),
        }),
        b(),
    ]);
    assert_eq!(written.faithful(&SYNTAX).to_string(), "[..a, x, ..b]");
}
