//! One unit compiled over a baseline, what an edit reaches: what is elaborated or lowered again, where that stops, and what is reused untouched.
//!
//! Reuse is observed by allocation identity: a reused item carries the very terms the baseline holds, which no elaboration could produce twice.

use {super::test_support::*, crate::test_support::*, curios_common::fill, curios_core::Variance};

#[test]
fn an_unchanged_text_reuses_every_item() {
    let baseline = unit_of(BASE);

    let again = recompile_over(BASE, &baseline).unwrap();

    for name in ["double", "twice", "unrelated"] {
        assert!(
            reuses_body(&baseline, &again, name),
            "{name} was re-elaborated"
        );
    }
    assert_declarations_agree(baseline.core(), again.core());
    assert_stored_alike(&baseline, &again);
}

/// An edited body is elaborated again, and a declaration that read its signature alone is reused: what `twice` asked of `double` is answered as it was.
#[test]
fn an_edited_body_is_elaborated_again_and_what_read_its_signature_alone_is_reused() {
    let edited = BASE.replace("n + n", "n + n + 0");
    let baseline = unit_of(BASE);

    let incremental = recompile_over(&edited, &baseline).unwrap();

    assert!(!reuses_body(&baseline, &incremental, "double"));
    assert!(
        reuses_body(&baseline, &incremental, "twice"),
        "a declaration that read the signature alone was elaborated again"
    );
    assert!(reuses_body(&baseline, &incremental, "unrelated"));
    assert_declarations_agree(unit_of(&edited).core(), incremental.core());
    assert_stored_alike(&unit_of(&edited), &incremental);
}

/// An edited body reaches the value computed over it. `twice` is elaborated from `double`'s signature alone and stays the declaration it was; what it erased to is `double(2)` computed where the unit was erased, over the erased form of `double` whole, so it is computed again, and the unit is the one a whole compile of the edited text stores.
#[test]
fn an_edited_body_reaches_the_value_computed_over_it() {
    let edited = BASE.replace("n + n", "n + n + 1");
    let baseline = unit_of(BASE);

    let incremental = recompile_over(&edited, &baseline).unwrap();

    assert!(
        reuses_body(&baseline, &incremental, "twice"),
        "a declaration that read the signature alone was elaborated again"
    );
    assert_stored_alike(&unit_of(&edited), &incremental);
}

/// An edited value reaches a value computed over one computed over it: `b` is computed from `a` where the unit is erased, and `c` from `b`, so `a` respelled is erased again, `b` with it, and `c`, which ran what `b` erased to, with that. Each reads the one before it by its signature alone, so each is the declaration it was.
#[test]
fn an_edited_value_reaches_a_value_computed_over_one_computed_over_it() {
    let base = "use /std/{Nat}

pub def a: Nat = 1;

pub def b: Nat = a + 1;

pub def c: Nat = b + 1;

pub def unrelated: Nat = 7;
";
    let edited = base.replace("a: Nat = 1", "a: Nat = 2");
    let baseline = unit_of(base);

    let incremental = recompile_over(&edited, &baseline).unwrap();

    for name in ["b", "c", "unrelated"] {
        assert!(
            reuses_body(&baseline, &incremental, name),
            "{name} was elaborated again"
        );
    }
    assert_stored_alike(&unit_of(&edited), &incremental);
}

/// A value elaborated again to the declaration it was still hands what erasure finds of it on to what was computed over it. `held` is checked by computing `double(2)`, so it is elaborated again where `double`'s body is edited, and comes out the declaration it was; what it erased to is `double(3)` computed where the unit is erased, which is another value now, and `over`, computed over it and elaborated from its signature alone, is erased again with it.
#[test]
fn a_value_elaborated_again_to_what_it_was_reaches_the_value_computed_over_it() {
    let base = "use /std/{Nat, Eq}

pub def double(n: Nat) -> Nat => n + n;

pub def proved(n: Nat, same: Eq()(double(2), 4)) -> Nat => double(n);

pub def held: Nat = proved(3, Eq/refl());

pub def over: Nat = held + 1;

pub def unrelated: Nat = 7;
";
    let edited = base.replace("n + n", "n * n");
    let baseline = unit_of(base);

    let incremental = recompile_over(&edited, &baseline).unwrap();

    assert!(
        !reuses_body(&baseline, &incremental, "held"),
        "a declaration that unfolded the edited body was reused"
    );
    assert!(
        reuses_body(&baseline, &incremental, "over"),
        "a declaration that read the signature alone was elaborated again"
    );
    assert_declarations_agree(unit_of(&edited).core(), incremental.core());
    assert_stored_alike(&unit_of(&edited), &incremental);
}

/// An edited body reaches the declaration that unfolded it: `two` is checked by computing `double(1)`, so what it asked of `double`'s body is answered another way, and it is elaborated again. `four` reads `two` by its signature, which came out as it was, and is reused: the edit stops where what it changed was read.
#[test]
fn an_edited_body_reaches_the_declaration_that_unfolded_it_and_stops_there() {
    let base = "use /std/{Nat, Eq}

pub def double(n: Nat) -> Nat => n + n;

pub def two: Eq()(double(1), 2) = Eq/refl();

pub def four: Eq()(double(1), 2) = two;

pub def unrelated: Nat = 7;
";
    let edited = base.replace("n + n", "n + n + 0");
    let baseline = unit_of(base);

    let incremental = recompile_over(&edited, &baseline).unwrap();

    assert!(!reuses_body(&baseline, &incremental, "double"));
    assert!(
        !reuses_body(&baseline, &incremental, "two"),
        "a declaration that unfolded the edited body was reused"
    );
    assert!(reuses_body(&baseline, &incremental, "unrelated"));
    assert_declarations_agree(unit_of(&edited).core(), incremental.core());
    assert_stored_alike(&unit_of(&edited), &incremental);
}

/// A renamed parameter is a change, to its item and to every item that read its signature: a binder's name is in what is stored, the item's own and a dependent's that was handed its signature.
#[test]
fn a_renamed_parameter_is_elaborated_again_with_its_dependents() {
    let edited = BASE.replace(
        "double(n: Nat) -> Nat => n + n",
        "double(m: Nat) -> Nat => m + m",
    );
    let baseline = unit_of(BASE);

    let incremental = recompile_over(&edited, &baseline).unwrap();

    assert!(!reuses_body(&baseline, &incremental, "double"));
    assert!(
        !reuses_body(&baseline, &incremental, "twice"),
        "a dependent of a renamed item is re-elaborated"
    );
    assert!(reuses_body(&baseline, &incremental, "unrelated"));
    assert_stored_alike(&unit_of(&edited), &incremental);
}

/// A signature handed to a dependent carries its binders' names into the dependent's own term — `same(f)` is elaborated to `same(@(base: Nat, exp: Nat) -> Nat, f)` — so the dependent is stored anew when they are renamed.
#[test]
fn a_renamed_parameter_reaches_the_dependent_that_was_handed_its_signature() {
    let base = "use /std/{Nat}

pub def f(base: Nat, exp: Nat) -> Nat => base;

pub def same(@A: Type, x: A) -> A => x;

pub def g(n: Nat) -> Nat => same(f)(n, n);
";
    let edited = base.replace(
        "f(base: Nat, exp: Nat) -> Nat => base",
        "f(b: Nat, e: Nat) -> Nat => b",
    );
    let baseline = unit_of(base);

    let incremental = recompile_over(&edited, &baseline).unwrap();

    assert!(!reuses_body(&baseline, &incremental, "g"));
    assert_stored_alike(&unit_of(&edited), &incremental);
}

#[test]
fn a_removed_item_is_gone_and_the_rest_is_reused() {
    let edited = BASE.replace("pub def unrelated: Nat = 7;\n", "");
    let baseline = unit_of(BASE);

    let incremental = recompile_over(&edited, &baseline).unwrap();

    assert_eq!(incremental.core().items.len(), 2);
    assert!(reuses_body(&baseline, &incremental, "double"));
    assert!(reuses_body(&baseline, &incremental, "twice"));
    assert_declarations_agree(unit_of(&edited).core(), incremental.core());
    assert_stored_alike(&unit_of(&edited), &incremental);
    assert!(
        incremental.certification() == unit_of(&edited).certification(),
        "the record keeps an entry for a declaration the text no longer holds"
    );
}

/// A declaration renamed is one removed and one added: the record a recompile joins holds an entry under the new name and none under the old.
#[test]
fn a_renamed_item_leaves_no_entry_under_its_old_name() {
    let edited = BASE.replace("pub def unrelated: Nat = 7;", "pub def apart: Nat = 7;");
    let baseline = unit_of(BASE);

    let incremental = recompile_over(&edited, &baseline).unwrap();

    assert!(reuses_body(&baseline, &incremental, "double"));
    assert!(
        incremental.certification() == unit_of(&edited).certification(),
        "the record differs from a whole compile's"
    );
}

/// A moved declaration changes the lowering's order and nothing about any item, so everything is reused: one moved past a declaration that has nothing to do with it, and one moved past its own reader, which is stored after it wherever the two are written.
#[test]
fn an_item_moved_past_another_reuses_every_item() {
    let past_another = "use /std/{Nat}

pub def unrelated: Nat = 7;

pub def double(n: Nat) -> Nat => n + n;

pub def twice: Nat = double(2);
";
    let past_its_reader = "use /std/{Nat}

pub def twice: Nat = double(2);

pub def double(n: Nat) -> Nat => n + n;

pub def unrelated: Nat = 7;
";
    let baseline = unit_of(BASE);

    for moved in [past_another, past_its_reader] {
        let incremental = recompile_over(moved, &baseline).unwrap();

        for name in ["double", "twice", "unrelated"] {
            assert!(
                reuses_body(&baseline, &incremental, name),
                "{name} was re-elaborated over:\n{moved}"
            );
        }
        assert_declarations_agree(unit_of(moved).core(), incremental.core());
        assert_stored_alike(&unit_of(moved), &incremental);
    }
}

/// A witness is named by what it witnesses, so one written ahead of another renames nothing: the witness after it and the declaration that resolves through that one are reused. Named by its place among its module's witnesses, the second would be another name once one is written ahead of it, and `measured`, whose term names it, would be elaborated again.
#[test]
fn a_witness_written_ahead_of_another_leaves_its_dependents_reused() {
    let base = "use /std/{Nat}

pub concept Measured(A: Type): pub Type {
    measure(A) -> Nat,
}

satisfy Measured(Nat) {
    measure(n) => n,
}

pub def measured: Nat = Measured/measure(2);
";
    let inserted = base.replace(
        "satisfy Measured(Nat)",
        "satisfy Measured(/std/Bool) {\n    measure(_) => 1,\n}\n\nsatisfy Measured(Nat)",
    );
    let baseline = unit_of(base);

    let incremental = recompile_over(&inserted, &baseline).unwrap();

    assert!(
        reuses_body(&baseline, &incremental, "measured"),
        "a declaration that resolves through a witness was elaborated again when another was written ahead of it"
    );
    assert_eq!(
        incremental.core().witnesses().len(),
        2,
        "the unit declares both witnesses"
    );
    assert_declarations_agree(unit_of(&inserted).core(), incremental.core());
    assert_stored_alike(&unit_of(&inserted), &incremental);
}

/// What an edit adds finds a kept witness it does not name: `measured` calls the method, and only its goal says which witness the baseline holds answers it. It is attempted once.
#[test]
fn an_added_declaration_finds_a_kept_witness_it_does_not_name() {
    let base = "use /std/{Nat}

pub concept Measured(A: Type): pub Type {
    measure(A) -> Nat,
}

satisfy Measured(Nat) {
    measure(n) => n,
}
";
    let edited = fill!(
        "${base}\npub def measured: Nat = Measured/measure(2);\n",
        base
    );

    let baseline = unit_of(base);
    let (incremental, voids) = with_voids(|| recompile_over(&edited, &baseline).unwrap());

    assert_eq!(voids, 0);
    assert_stored_alike(&unit_of(&edited), &incremental);
}

/// What an edit adds is attempted once, however many kept declarations what it computes unfolds through: `p` names `given` alone, whose bound comes to its value through `outer` and then `inner`.
#[test]
fn a_declaration_that_computes_through_kept_ones_is_attempted_once() {
    let base = "use /std/{Nat, Bool, Option}
use /std/Bool/{Holds}

pub def inner(n: Nat) -> Option(Nat) => match n | 0 => Option/none() | k + 1 => Option/some(k) end;

pub def outer(n: Nat) -> Option(Nat) => inner(n);

pub def full(o: Option(Nat)) -> Bool => match o | some(_) => true | none() => false end;

pub def given(n: Nat, @_: Holds(full(outer(n)))) -> Nat => n;
";
    let edited = fill!("${base}\npub def p: Nat = given(3);\n", base);
    let baseline = unit_of(base);

    let (incremental, voids) = with_voids(|| recompile_over(&edited, &baseline).unwrap());

    assert_eq!(voids, 0);
    assert_stored_alike(&unit_of(&edited), &incremental);
}

/// A kept declaration hands on a name the edit made again, and what reads through it reads what was made: nothing `size` read moved, so it is kept, and it comes to the new measure of the witness it names, as in a whole compile, and to the old one no longer.
#[test]
fn a_kept_declaration_is_read_through_to_what_the_edit_made_again() {
    let text = |measure: &str, shown: &str| {
        fill!(
            "use /std/{Nat, Eq}

pub concept Measured(A: Type): pub Type {
    measure(A) -> Nat,
}

satisfy Measured(Nat) {
    measure(n) => ${measure},
}

pub def size: Nat = Measured/measure(2);
${shown}",
            measure,
            shown
        )
    };
    let edited = |value: &str| {
        let shown = fill!(
            "\npub def shown: Eq()(size, ${value}) = Eq/refl();\n",
            value
        );

        text("n + 1", &shown)
    };
    let baseline = unit_of(&text("n", ""));

    let incremental = recompile_over(&edited("3"), &baseline).unwrap();
    let refused = recompile_over(&edited("2"), &baseline).err();

    assert!(
        reuses_body(&baseline, &incremental, "size"),
        "a declaration nothing of which moved was elaborated again"
    );
    assert_stored_alike(&unit_of(&edited("3")), &incremental);
    assert!(refused.is_some(), "`size` is measured 2 no longer");
    assert_eq!(
        refused,
        compile_modules(&mounted("lib", &edited("2"))).err()
    );
}

/// A struct literal names its declaration in the registry rather than by a variable, so an item building one asked for the declaration's entry, and is elaborated again where the entry came out another way.
#[test]
fn an_edited_struct_recompiles_the_items_that_construct_it() {
    let base = "use /std/{Nat}

pub struct Box: pub Type { value: Nat }

pub def unbox(b: Box) -> Nat => b.value;

pub def value_of_boxed: Nat = (Box { value = 1 }).value;

pub def unrelated: Nat = 7;
";
    let sealed = base.replace("Box: pub Type", "Box: Type");
    let baseline = unit_of(base);

    let incremental = recompile_over(&sealed, &baseline).unwrap();

    assert!(!reuses_body(&baseline, &incremental, "unbox"));
    assert!(
        !reuses_body(&baseline, &incremental, "value_of_boxed"),
        "an item constructing the struct was reused"
    );
    assert!(reuses_body(&baseline, &incremental, "unrelated"));
    assert_declarations_agree(unit_of(&sealed).core(), incremental.core());
    assert_stored_alike(&unit_of(&sealed), &incremental);
}

/// A type former elaborated again that comes out as it was moves nothing: `Chain` holds itself through `Wrapped`, which strict positivity unfolds, so respelling `Wrapped`'s body elaborates `Chain` again, to the former and the entry the baseline holds, and `length`, which read its signature, is reused. A former carries its entry, and what it is declared as is compared with the entry left out, an entry being a part of its own.
#[test]
fn a_type_former_elaborated_again_to_what_it_was_keeps_what_read_it() {
    let base = "use /std/{Nat, Option}

pub def Same(T: Type) -> Type => T;

pub def Wrapped(T: Type) -> Type => T;

pub struct Chain: pub Type { next: Wrapped(Option(Chain)) }

pub def length(_chain: Chain) -> Nat => 0;
";
    let edited = base.replace(
        "Wrapped(T: Type) -> Type => T",
        "Wrapped(T: Type) -> Type => Same(T)",
    );
    let baseline = unit_of(base);

    let incremental = recompile_over(&edited, &baseline).unwrap();

    assert!(!reuses_body(&baseline, &incremental, "Wrapped"));
    assert!(
        !reuses_body(&baseline, &incremental, "Chain"),
        "the control stopped holding: a former that unfolded the edited body was reused"
    );
    assert!(
        reuses_body(&baseline, &incremental, "length"),
        "a declaration that read a former elaborated again to what it was was elaborated again"
    );
    assert_declarations_agree(unit_of(&edited).core(), incremental.core());
    assert_stored_alike(&unit_of(&edited), &incremental);
}

/// A family elaborated again to the entry it had keeps what read its constructors: `Chain` holds itself through `Wrapped`, so respelling `Wrapped`'s body elaborates `Chain` again, to the entry the baseline holds, and `first`, which reads its constructor `stop`, and `count`, which matches on `link`, are reused, a constructor being its family's by construction and every part of it read off the entry. A reader whose term writes `link`'s payload, by its own type or an argument solved to `link`'s type, reads `Wrapped` itself. Its twin edits `link`'s payload, which moves the family's entry, and `first` is elaborated again: a reader of a constructor reads its family too, so a moved entry reaches it whatever the constructor's note says.
#[test]
fn a_family_elaborated_again_to_its_entry_keeps_what_read_its_constructors() {
    let base = "use /std/{Nat, Bool, Option}

pub def Same(T: Type) -> Type => T;

pub def Wrapped(T: Type) -> Type => T;

pub induct Chain: pub Type
| stop()
| link(Wrapped(Option(Chain)), Nat)
end

pub def first: Chain = Chain/stop();

pub def count(c: Chain) -> Nat =>
    match c | stop() => 0 | link(_, _) => 1 end;
";
    let respelled = base.replace(
        "Wrapped(T: Type) -> Type => T",
        "Wrapped(T: Type) -> Type => Same(T)",
    );
    let repaid = base.replace(
        "Wrapped(Option(Chain)), Nat)",
        "Wrapped(Option(Chain)), Bool)",
    );
    let baseline = unit_of(base);

    let kept = recompile_over(&respelled, &baseline).unwrap();

    assert!(
        !reuses_body(&baseline, &kept, "Chain"),
        "the control stopped holding: a family that unfolded the edited body was reused"
    );
    for reader in ["first", "count"] {
        assert!(
            reuses_body(&baseline, &kept, reader),
            "`{reader}`, a reader of a constructor whose family came out as it was, was elaborated again"
        );
    }
    assert_declarations_agree(unit_of(&respelled).core(), kept.core());

    let moved = recompile_over(&repaid, &baseline).unwrap();

    assert!(
        !reuses_body(&baseline, &moved, "first"),
        "a reader of a constructor whose family's entry moved was reused"
    );
    assert_declarations_agree(unit_of(&repaid).core(), moved.core());
}

/// A field's mark is part of its declaration: hiding a field changes what a literal of the structure writes and what a position counts. An edit that moves the mark and nothing else therefore recompiles the items that read the structure, against the declaration as it now stands.
#[test]
fn an_edit_that_moves_a_fields_mark_alone_recompiles_the_items_that_read_the_struct() {
    let base = "use /std/{Nat}
use /std/Bool/{Holds}

pub struct Positive: pub Type { n: Nat, ok: Holds(0 < n) }

pub def n_of(p: Positive) -> Nat => p.n;

pub def unrelated: Nat = 7;
";
    let hidden = base.replace("ok: Holds", "@ok: Holds");
    let baseline = unit_of(base);

    let incremental = recompile_over(&hidden, &baseline).unwrap();

    assert!(
        !reuses_body(&baseline, &incremental, "n_of"),
        "an item reading the struct was reused"
    );
    assert!(reuses_body(&baseline, &incremental, "unrelated"));
    assert_declarations_agree(unit_of(&hidden).core(), incremental.core());
    assert_stored_alike(&unit_of(&hidden), &incremental);
}

// A family's variance composes through the families it holds, so an edit that turns one of their levels invariant moves the vector of every family that reaches it. Such a family mentions the edited declaration, so it is elaborated again with the items that read its entry, and the recompile carries the vector a whole compile does.
#[test]
fn an_edit_that_moves_a_familys_variance_recompiles_the_families_that_hold_it() {
    let base = "use /std/{Nat, Eq}

pub induct Wrap(A: Type): pub Type
| wrap(a: A)
end

pub induct Held(A: Type): pub Type
| held(w: Wrap(A))
end

pub def reader(@A: Type, h: Held(A)) -> Held(A) => h;

pub def unrelated: Nat = 7;
";
    // `Eq()(A, A)` holds `A` as a value of its own `Type`, so `A`'s level reaches a `Type` and is invariant in `Wrap`. An instance of `Held` then holds the level of the `Wrap` in its payload, which is `Held`'s to its callers beside the level its parameter is typed at: two levels where the baseline's `Held`, holding none, takes one.
    let pinned = base.replace("| wrap(a: A)", "| wrap(a: A, same: Eq()(A, A))");
    let baseline = unit_of(base);

    let incremental = recompile_over(&pinned, &baseline).unwrap();

    assert!(!reuses_body(&baseline, &incremental, "reader"));
    assert!(reuses_body(&baseline, &incremental, "unrelated"));
    assert_eq!(carried_variances(&baseline, "Held"), [Variance::Irrelevant]);
    assert_eq!(
        carried_variances(&incremental, "Held"),
        [Variance::Irrelevant, Variance::Invariant]
    );
    assert_declarations_agree(unit_of(&pinned).core(), incremental.core());
    assert_stored_alike(&unit_of(&pinned), &incremental);
}

/// A witness declared where none stood reaches the declaration that asked: `boxed` drops a `Box(Nat)` in a region headed by `Box`, so the lint on its `let _` asked whether `Box` is a monad's head, to tell an action it never runs from a value, and was told no. It is elaborated again once the unit declares `Monad(Box)`, and a declaration that never asked is reused.
#[test]
fn a_witness_declared_where_none_stood_reaches_the_declaration_that_asked() {
    let base = "use /std/{Nat}
    use /std/ops/{Monad}

pub struct Box(A: Type): pub Type { value: A }

pub def make(n: Nat) -> Box(Nat) => Box { value = n };

pub def boxed() -> Box(Nat) =>
    let _ = make(0);
    make(1);

pub def unrelated: Nat = 7;
";
    let witnessed = fill!(
        "${base}\nsatisfy Monad(Box) { pure(@_, a) => Box { value = a }, bind(@_, @_, m, f) => f(m.value) }\n",
        base
    );
    let baseline = unit_of(base);

    let incremental = recompile_over(&witnessed, &baseline).unwrap();

    assert!(
        !reuses_body(&baseline, &incremental, "boxed"),
        "a declaration told no witness stood at a key was reused once one did"
    );
    assert!(reuses_body(&baseline, &incremental, "unrelated"));
    assert_declarations_agree(unit_of(&witnessed).core(), incremental.core());
    assert_stored_alike(&unit_of(&witnessed), &incremental);
}

/// Two modules each declaring `x`, a declaration reading the one a `use` above it brings in, and one that reads neither.
const SHADOWED: &str = "pub mod a {
    pub def x: /std/Nat = 1;
}

pub mod b {
    pub def x: /std/Nat = 2;
}

use /lib/a/{x}

pub def y: /std/Nat = x;

pub def z: /std/Nat = 3;
";

/// A declaration's lowered form is the baseline's where its text stands and every name it resolved resolves as it did, and is lowered again where one does not: an edit to the `use` above `y` touches no character of `y`, and the `x` it names is another declaration.
#[test]
fn a_declaration_is_lowered_again_where_a_name_it_wrote_resolves_elsewhere() {
    let edited = SHADOWED.replace("use /lib/a/{x}", "use /lib/b/{x}");
    let baseline = unit_of(SHADOWED);

    let incremental = recompile_over(&edited, &baseline).unwrap();

    assert!(
        !keeps_lowered(&baseline, &incremental, "y"),
        "a declaration whose name resolves elsewhere kept the lowering that named the other"
    );
    assert!(
        keeps_lowered(&baseline, &incremental, "z"),
        "a declaration that read nothing the edit moved was lowered again"
    );
    assert_declarations_agree(unit_of(&edited).core(), incremental.core());
    assert_stored_alike(&unit_of(&edited), &incremental);
}

/// A declaration written between two others is lowered, and the ones around it are not: nothing a declaration lowers to says where it stands among the others.
#[test]
fn a_declaration_written_between_two_others_leaves_their_lowerings_kept() {
    let edited = BASE.replace(
        "pub def twice",
        "pub def thrice: Nat = double(3);\n\npub def twice",
    );
    let baseline = unit_of(BASE);

    let incremental = recompile_over(&edited, &baseline).unwrap();

    for name in ["double", "twice", "unrelated"] {
        assert!(
            keeps_lowered(&baseline, &incremental, name),
            "{name} was lowered again"
        );
    }
    assert_declarations_agree(unit_of(&edited).core(), incremental.core());
    assert_stored_alike(&unit_of(&edited), &incremental);
}

/// `longs` reads `Row`'s field types and `item`'s signature, both of which name `Item`, in a list literal whose element type is still to be solved.
const TWO_NEIGHBOURS: &str = "use /std/{Str, List}

pub struct Item: pub Type {
    name: Str,
}

pub def item(s: Str) -> Item => Item { name = s };

pub struct Row: pub Type {
    long: Item,
    aliases: List(Item),
}

pub def longs(r: Row, s: Str) -> Row => Row { ..r, aliases = [..r.aliases, item(s)] };
";

/// A declaration reads its neighbours as their unit stores them, elaborated beside them or again over them restored: the `Item` that `Row`'s fields and `item`'s signature both name is one node of the table the unit's declarations are published through, as it is one node of the run a stored unit restores them from, so `longs` elaborated again asks what its whole compile asks.
#[test]
fn a_reader_of_two_neighbours_asks_what_its_whole_compile_asks() {
    let edited = TWO_NEIGHBOURS.replace("item(s)] }", "item(s), r.long] }");
    let baseline = restored(&unit_of(TWO_NEIGHBOURS));

    let incremental = recompile_over(&edited, &baseline).unwrap();

    assert!(
        !reuses_body(&baseline, &incremental, "longs"),
        "the edited declaration was kept"
    );
    assert!(
        reuses_body(&baseline, &incremental, "item"),
        "a declaration no edit reached was elaborated again"
    );
    assert_stored_alike(&unit_of(&edited), &incremental);
}

/// A declaration reads a neighbour kept and one made again as their unit stores them, the baseline held as it was compiled or restored: with `from_bad` and `stuck` respelled, the two are made again and `Scan` and `interrupted` are kept, each kept one read where the baseline holds it and consed as it is first read, so the `Scan/bad()` that `interrupted`'s signature and `from_bad`'s both name is one node of the table the compile publishes through, as in a whole compile, and `stuck` asks no more of `bad` than its whole compile asks.
#[test]
fn a_reader_of_a_kept_neighbour_and_a_made_one_asks_what_its_whole_compile_asks() {
    let edited = A_BAD_SCAN
        .replace("| m + 1 => from_bad(@m, w)", "| k + 1 => from_bad(@k, w)")
        .replace("(sc: Scan) => from(sc, n)", "(t: Scan) => from(t, n)");
    let compiled = unit_of(A_BAD_SCAN);
    let whole = unit_of(&edited);

    for baseline in [restored(&compiled), compiled] {
        let incremental = recompile_over(&edited, &baseline).unwrap();

        assert!(
            !reuses_body(&baseline, &incremental, "stuck"),
            "the edited declaration was kept"
        );
        assert!(
            reuses_body(&baseline, &incremental, "interrupted"),
            "a declaration no edit reached was elaborated again"
        );
        assert_stored_alike(&whole, &incremental);
    }
}

const OVER_A_PAIR: &str = "use /std/{Nat}\n\npub struct Pair: pub Type { fst: Nat, snd: Nat }\n\npub def made: Pair = Pair { fst = 1, snd = 2 };\n";

/// A kept definition's signature hands a kept structure's former on with nothing read of its record: what is edited to take such a value apart, naming the structure in a pattern alone, finds the record.
#[test]
fn a_declaration_edited_to_take_apart_a_kept_structure_is_compiled_as_whole() {
    let source = |read: &str| {
        fill!(
            "${header}\npub def read: Nat = ${read};\n",
            header = OVER_A_PAIR,
            read
        )
    };
    let baseline = unit_of(&source("7"));

    for read in [
        "match made | Pair { fst, snd } => fst + snd end",
        "let Pair { fst, snd } = made; fst + snd",
    ] {
        let incremental = recompile_over(&source(read), &baseline).unwrap();

        assert_stored_alike(&unit_of(&source(read)), &incremental);
    }
}

/// A closing term edited to take a kept definition's value apart finds the structure's record, as a declaration does.
#[test]
fn a_closing_term_edited_to_take_apart_a_kept_structure_is_checked() {
    let source = |closing: &str| fill!("${header}\n${closing}\n", header = OVER_A_PAIR, closing);
    let cache = Keeping::default();

    assert!(
        checked_through(&source("/std/print(\"x\")"), &cache)
            .verdict
            .is_ok()
    );
    assert!(
        checked_through(
            &source("match made | Pair { fst, snd } => /std/print(\"x\") end"),
            &cache
        )
        .verdict
        .is_ok()
    );
}
