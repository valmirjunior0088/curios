//! A structure's hidden fields: a position counts the plain ones, a literal writes one under its mark and its name or leaves it out, and a spread never copies one.

use {
    crate::elaborate::test_support::*,
    crate::*,
    curios_common::Plicity,
    curios_core::{
        Build, Free, GroundSort, Level, Struct, StructDecl, StructType, Subterm, Telescope, Term,
        UniverseContext, Universes,
    },
    curios_surface::{EntryLabel, Lowered, StructEntry, embed},
};

// `label = …`, a plain field's entry.
fn plain(label: &str) -> StructEntry {
    StructEntry::Field(EntryLabel::Stated(label.into()))
}

// `@label = …`, a hidden field's entry.
fn hidden(label: &str) -> StructEntry {
    StructEntry::Implicit(EntryLabel::Stated(label.into()))
}

// A structure of the fields `{ @n : Nat, x : Nat }` — a hidden field ahead of a plain one, the least telescope a written position is counted over. A concept's edge ahead of its first method is the same shape.
fn register_marked(context: &mut Context) -> Term {
    let hidden = context.fresh(Some("n"));
    let plain = context.fresh(Some("x"));
    context
        .register_struct(
            &nominal("Marked"),
            StructDecl {
                universe_context: UniverseContext::empty(),
                arity: Telescope::done(Telescope::build_marked(
                    [
                        (Plicity::Implicit, hidden, nat()),
                        (Plicity::Explicit, plain, nat()),
                    ],
                    (),
                )),
                result_sort: GroundSort::Type(Level::zero()),
                rep_public: true,
                polarities: Vec::new(),
                variances: Vec::new(),
            },
        )
        .unwrap();

    Term::from(Subterm::StructType(StructType {
        name: nominal("Marked"),
        universes: Universes::default(),
        params: Vec::new(),
    }))
}

// A written position counts the plain fields, so `v.0` is the first of them and the hidden field ahead of it is reached by its label. The projection is rebuilt as the slot of the structure its head is a value of, which is what it reads as when elaborated again.
#[test]
fn a_written_position_counts_the_plain_fields() {
    let mut context = context();
    let marked = register_marked(&mut context);
    let value = context.fresh(Some("v"));
    context.assume(&value, &marked);
    let written = |position| Lowered::proj_position(Lowered::free_var(&value), position);
    let slot = |index| Term::proj_struct(Term::free_var(&value), nominal("Marked"), index);

    let (elaborated, type_) = elaborate(&mut context, &written(0), Mode::Infer).unwrap();
    assert_eq!((&elaborated, &type_), (&slot(1), &nat()));
    let (again, _) = elaborate(&mut context, &embed(&elaborated), Mode::Infer).unwrap();
    assert_eq!(again, slot(1));

    let labelled = Lowered::proj_label(Lowered::free_var(&value), "n");
    let (elaborated, _) = elaborate(&mut context, &labelled, Mode::Infer).unwrap();
    assert_eq!(elaborated, slot(0));

    // Past the plain fields, counted as a reader counts them.
    assert!(matches!(
        elaborate(&mut context, &written(1), Mode::Infer),
        Err(Error::TupleIndexOutOfBounds { index: 1, arity: 1 })
    ));
}

// A slot elaborated again is held to what its head is a value of, as the certifier holds it: a structure's slot is read off a value of that structure alone, and a tuple's off a tuple.
#[test]
fn a_slot_is_read_off_a_value_of_what_it_names() {
    let mut context = context();
    let marked = register_marked(&mut context);
    let value = context.fresh(Some("v"));
    context.assume(&value, &marked);

    let own = Term::proj_struct(Term::free_var(&value), nominal("Marked"), 1);
    let (elaborated, _) = elaborate(&mut context, &embed(&own), Mode::Infer).unwrap();
    assert_eq!(elaborated, own);

    let tuples = Term::proj(Term::free_var(&value), 1);
    assert!(matches!(
        elaborate(&mut context, &embed(&tuples), Mode::Infer),
        Err(Error::NotASlotOf { named: None, .. })
    ));
    let another = Term::proj_struct(Term::free_var(&value), nominal("Other"), 1);
    assert!(matches!(
        elaborate(&mut context, &embed(&another), Mode::Infer),
        Err(Error::NotASlotOf { named: Some(named), .. }) if named == nominal("Other")
    ));
    let off_a_tuple =
        Term::proj_struct(Term::tuple([nat_lit(3), nat_lit(5)]), nominal("Marked"), 1);
    assert!(matches!(
        elaborate(&mut context, &embed(&off_a_tuple), Mode::Infer),
        Err(Error::NotASlotOf { named: Some(named), .. }) if named == nominal("Marked")
    ));
}

// A structure value with a field per slot and no entries is the normal form: every slot in order, the hidden one included, read as the literal written in full and so elaborated again unchanged. A literal as written carries its entries, and a plain one never fills a hidden slot.
#[test]
fn a_structure_value_in_normal_form_is_elaborated_again_unchanged() {
    let mut context = context();
    let marked = register_marked(&mut context);
    let whole = Term::struct_(
        nominal("Marked"),
        Vec::<Term>::new(),
        [nat_lit(3), nat_lit(5)],
    );

    let (elaborated, type_) = elaborate(&mut context, &embed(&whole), Mode::Infer).unwrap();
    assert_eq!((&elaborated, &type_), (&whole, &marked));
    let (again, _) = elaborate(&mut context, &embed(&elaborated), Mode::Infer).unwrap();
    assert_eq!(again, whole);

    let written = marked_literal([]);
    assert!(matches!(
        elaborate(&mut context, &written, Mode::Infer),
        Err(Error::WrongNumberOfFields { expected: 1, got: 0, missing, .. }) if missing[..] == ["x"]
    ));
}

// `Marked { <entries> }`, as lowering hands a written literal over.
fn marked_literal<const N: usize>(entries: [(StructEntry, Term); N]) -> Lowered {
    Lowered::struct_written(
        nominal("Marked"),
        Vec::<Lowered>::new(),
        None,
        entries.map(|(entry, value)| (entry, embed(&value))),
    )
}

// `Marked { ..base, <entries> }`, as lowering hands a written literal with a spread over.
fn spread_literal<const N: usize>(base: &Free, entries: [(StructEntry, Term); N]) -> Lowered {
    Lowered::struct_written(
        nominal("Marked"),
        Vec::<Lowered>::new(),
        Some(Lowered::free_var(base)),
        entries.map(|(entry, value)| (entry, embed(&value))),
    )
}

// A literal writes a hidden field under `@` and its name, `@n` alone standing for `@n = n`, and the value it builds is the normal form, every slot in order.
#[test]
fn a_literal_writes_a_hidden_field_under_its_mark() {
    let mut context = context();
    register_marked(&mut context);
    let whole = Term::struct_(
        nominal("Marked"),
        Vec::<Term>::new(),
        [nat_lit(3), nat_lit(5)],
    );

    for entry in [
        hidden("n"),
        StructEntry::Implicit(EntryLabel::Bare("n".into())),
    ] {
        let literal = marked_literal([(entry, nat_lit(3)), (plain("x"), nat_lit(5))]);
        let (elaborated, _) = elaborate(&mut context, &literal, Mode::Infer).unwrap();
        assert_eq!(elaborated, whole);
    }
}

// A hidden field left out is no entry the literal lacks: its slot is filled as a call's omitted `@` argument is — here by a metavariable, nothing having determined it — and the plain field is counted against the plain fields alone.
#[test]
fn a_literal_leaves_a_hidden_field_out() {
    let mut context = context();
    register_marked(&mut context);
    let literal = marked_literal([(plain("x"), nat_lit(5))]);

    let (elaborated, _) = elaborate(&mut context, &literal, Mode::Infer).unwrap();
    let Subterm::Struct(Struct { fields, .. }) = &*elaborated else {
        panic!("expected a structure value, got {elaborated:?}");
    };
    assert!(matches!(&*fields[0], Subterm::Metavar(_)));
    assert_eq!(fields[1], nat_lit(5));
}

// A hidden entry is held to its field's place among the fields and to its name, and `use` is a concept's mark alone.
#[test]
fn a_hidden_entry_that_names_no_field_in_its_order_is_refused() {
    let mut context = context();
    register_marked(&mut context);
    let mut refusal = |entries: [(StructEntry, Term); 2]| {
        elaborate(&mut context, &marked_literal(entries), Mode::Infer).unwrap_err()
    };

    assert!(matches!(
        refusal([(plain("x"), nat_lit(5)), (hidden("n"), nat_lit(3))]),
        Error::FieldOutOfOrder { label: Some(label), repeated: false, .. } if label == "@n"
    ));
    assert!(matches!(
        refusal([(hidden("m"), nat_lit(3)), (plain("x"), nat_lit(5))]),
        Error::UnknownStructField { label, .. } if label == "@m"
    ));
    assert!(matches!(
        refusal([
            (StructEntry::Implicit(EntryLabel::Absent), nat_lit(3)),
            (plain("x"), nat_lit(5)),
        ]),
        Error::UnnamedField {
            mark: Plicity::Implicit,
            ..
        }
    ));
    assert!(matches!(
        refusal([(StructEntry::Use, nat_lit(3)), (plain("x"), nat_lit(5))]),
        Error::UseEntryOutsideConcept { .. }
    ));
}

// A hidden field written by its label as a plain one is that field unmarked, and no field the structure lacks.
#[test]
fn a_hidden_field_written_as_a_plain_one_is_refused_as_unmarked() {
    let mut context = context();
    register_marked(&mut context);
    let labelled = marked_literal([(plain("n"), nat_lit(3)), (plain("x"), nat_lit(5))]);

    assert!(matches!(
        elaborate(&mut context, &labelled, Mode::Infer),
        Err(Error::HiddenFieldUnmarked { label, .. }) if label == "n"
    ));
}

// An override after a spread is held to the same rule: a hidden field written as a plain one is that field unmarked.
#[test]
fn a_hidden_field_overridden_as_a_plain_one_is_refused_as_unmarked() {
    let mut context = context();
    let marked = register_marked(&mut context);
    let value = context.fresh(Some("v"));
    context.assume(&value, &marked);
    let spread = spread_literal(&value, [(plain("n"), nat_lit(7))]);

    assert!(matches!(
        elaborate(&mut context, &spread, Mode::Infer),
        Err(Error::HiddenFieldUnmarked { label, .. }) if label == "n"
    ));
}

// A value written under no name names no field, whichever is left to write, so the refusal lists the fields there are, a hidden one under its mark.
#[test]
fn a_value_under_no_name_is_refused_with_the_fields_there_are() {
    let mut context = context();
    register_marked(&mut context);
    let unnamed = marked_literal([(StructEntry::Field(EntryLabel::Absent), nat_lit(5))]);

    assert!(matches!(
        elaborate(&mut context, &unnamed, Mode::Infer),
        Err(Error::UnnamedField { mark: Plicity::Explicit, available, .. })
            if available == ["@n", "x"]
    ));
}

// A spread copies the plain fields and never a hidden one: left out it is inferred anew, and written it is held to its field as in any literal.
#[test]
fn a_spread_never_copies_a_hidden_field() {
    let mut context = context();
    let marked = register_marked(&mut context);
    let value = context.fresh(Some("v"));
    context.assume(&value, &marked);

    for literal in [
        spread_literal(&value, []),
        spread_literal(&value, [(hidden("n"), nat_lit(7))]),
    ] {
        let (_, type_) = elaborate(&mut context, &literal, Mode::Infer).unwrap();
        assert_eq!(type_, marked);
    }

    let misnamed = spread_literal(&value, [(hidden("m"), nat_lit(7))]);
    assert!(matches!(
        elaborate(&mut context, &misnamed, Mode::Infer),
        Err(Error::UnknownStructField { label, .. }) if label == "@m"
    ));
}

// A literal wrong twice over is refused for the entry written first, and one that lacks a field only once every entry has met its own.
#[test]
fn a_literal_wrong_twice_is_refused_for_the_entry_written_first() {
    let mut context = context();
    register_marked(&mut context);
    let mut refusal = |entries: [(StructEntry, Term); 2]| {
        elaborate(&mut context, &marked_literal(entries), Mode::Infer).unwrap_err()
    };

    assert!(matches!(
        refusal([(plain("y"), nat_lit(5)), (hidden("m"), nat_lit(3))]),
        Error::UnknownStructField { label, .. } if label == "y"
    ));
    assert!(matches!(
        refusal([(hidden("n"), nat_lit(3)), (hidden("n"), nat_lit(4))]),
        Error::FieldOutOfOrder { label: Some(label), repeated: true, .. } if label == "@n"
    ));
}

// The entries after a spread name their fields as a literal's do, in the declared order.
#[test]
fn an_entry_after_a_spread_is_held_to_the_declared_order() {
    let mut context = context();
    let marked = register_marked(&mut context);
    let value = context.fresh(Some("v"));
    context.assume(&value, &marked);

    let ordered = spread_literal(
        &value,
        [(hidden("n"), nat_lit(3)), (plain("x"), nat_lit(7))],
    );
    let (_, type_) = elaborate(&mut context, &ordered, Mode::Infer).unwrap();
    assert_eq!(type_, marked);

    let reversed = spread_literal(
        &value,
        [(plain("x"), nat_lit(7)), (hidden("n"), nat_lit(3))],
    );
    assert!(matches!(
        elaborate(&mut context, &reversed, Mode::Infer),
        Err(Error::FieldOutOfOrder { label: Some(label), repeated: false, .. }) if label == "@n"
    ));

    let repeated = spread_literal(&value, [(plain("x"), nat_lit(7)), (plain("x"), nat_lit(8))]);
    assert!(matches!(
        elaborate(&mut context, &repeated, Mode::Infer),
        Err(Error::FieldOutOfOrder { label: Some(label), repeated: true, .. }) if label == "x"
    ));
}
