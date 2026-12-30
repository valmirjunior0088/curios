//! One unit compiled over a baseline answers as a whole compile of the same text does: its refusals, its totality, and its lints, which a reused item's record holds as they were decided.
//!
//! Agreement is the differential predicate in `test_support`. Resource verdicts are deliberately outside it: a reused declaration stands on the verdict its baseline reached, under whatever budget that was, as `documentation/design/compilation/a-stored-unit-is-a-baseline-for-an-item-level-recompile.md` states.

use {super::test_support::*, curios_common::fill, curios_unit::Unit};

/// A baseline from unrelated text keeps nothing, and the recompile is then a whole compile by another route.
#[test]
fn a_baseline_of_another_text_keeps_nothing_and_equals_the_whole_compile() {
    let baseline = unit_of("use /std/{Nat}\n\npub def other: Nat = 1;\n");

    let incremental = recompile_over(BASE, &baseline).unwrap();

    assert_eq!(incremental.core().items.len(), 3);
    assert_declarations_agree(unit_of(BASE).core(), incremental.core());
    assert_stored_alike(&unit_of(BASE), &incremental);
}

/// An item the parser could not read withholds its dependents, which report nothing and leave no refusal behind them — so a unit compiled over a baseline holds declarations its walk made no item for. It leaves them out, exactly as a whole compile of the same text does, and answers with the parse error either way.
#[test]
fn a_broken_item_withholds_its_dependents_and_reports_as_the_whole_compile_does() {
    let baseline = unit_of(BASE);
    let (_guard, edited) = written("lib", &BASE.replace("n + n", ""));

    let Err(incremental) = recompile_modules(&edited, &baseline) else {
        panic!("a unit holding a broken item does not compile");
    };
    let Err(whole) = compile_modules(&edited) else {
        panic!("a unit holding a broken item does not compile");
    };

    assert!(
        incremental.contains("expected: a term"),
        "the parse error is the answer: {incremental}"
    );
    assert_eq!(
        incremental, whole,
        "a recompile answers what the whole compile of the same text answers"
    );
}

/// A module, one that re-exports all it holds, and one that reads it through that.
const RE_EXPORTED: &str = "use /std/{Nat}

pub mod held {
    pub struct Pair: pub Type { a: /std/Nat, b: /std/Nat }
    pub def one: /std/Nat = 1;
    pub def two: /std/Nat = one;
}

pub mod passing {
    pub use /lib/held/*
}

pub mod reading {
    use /lib/passing/*
    pub def first(p: Pair) -> /std/Nat => p.a;
    pub def sum: /std/Nat = /lib/held/two;
}

pub def last: Nat = reading/sum;
";

/// What an edit may have taken with an item the parser could not read is withheld as in a whole compile, whichever module the edit reached and whichever reads it: a name whose declaration was not read, one skipped beside a broken item, a `use` line's and a re-export's, and a name first read in the edit that took its declaration.
#[test]
fn a_name_an_edit_may_have_taken_is_withheld_as_in_a_whole_compile() {
    let baseline = unit_of(RE_EXPORTED);

    for (from, to) in [
        ("struct Pair:", "struct :"),
        ("def one:", "let :"),
        ("= 1;\n   ", "= 1 1;"),
        ("pub use /lib/held/*", "pub use /lib/held/{"),
        ("use /std/{Nat}", "use /std/{Nat"),
        (
            "def two: /std/Nat = one;\n}",
            "def : /std/Nat = one;\n}\npub def more: Nat = passing/three;",
        ),
    ] {
        let edited = RE_EXPORTED.replacen(from, to, 1);
        assert_ne!(edited, RE_EXPORTED, "`{from}` is written");
        let (_guard, edited) = written("lib", &edited);

        let Err(incremental) = recompile_modules(&edited, &baseline) else {
            panic!("a unit holding a broken item does not compile");
        };
        let Err(whole) = compile_modules(&edited) else {
            panic!("a unit holding a broken item does not compile");
        };

        assert_eq!(whole.matches("└─").count(), 1, "`{to}`: {whole}");
        assert_eq!(incremental, whole, "`{to}`");
    }
}

/// A hypothesis only a proof the elaborator writes reads, in `below`, beside one nothing reads, in `idle`.
const CREDITED: &str = "use /std/{Nat, prove}
use /std/Bool/{Holds}

pub def below(i: Nat, n: Nat, p: Holds(i < n)) -> Holds(i <= n) => prove();

pub def idle(i: Nat, q: Holds(i < 3)) -> Nat => i;

pub def unrelated: Nat = 7;
";

#[test]
fn a_binder_a_reused_items_proof_reads_stays_credited_as_in_a_whole_compile() {
    let baseline = unit_of(CREDITED);
    assert_eq!(
        unused_binders(&baseline),
        ["unused binder\n  `q` is never used\n  write `_` in its name's place"],
        "`p` is read by the proof `prove` stands for, and `q` by nothing"
    );

    let edited = CREDITED.replace("= 7", "= 8");
    let incremental = recompile_over(&edited, &baseline).unwrap();

    assert!(reuses_body(&baseline, &incremental, "below"));
    assert_eq!(
        unused_binders(&incremental),
        unused_binders(&unit_of(&edited))
    );
}

/// A hypothesis a proof reads in `below`, and one in `above` under it, whose statement reaches `limit`; and in each a binder nothing reads.
const CREDITED_TWICE: &str = "use /std/{Nat, prove}
use /std/Bool/{Holds}

pub def limit: Nat = 7;

pub def below(i: Nat, n: Nat, p: Holds(i < n), spare: Nat) -> Holds(i <= n) => prove();

pub def above(i: Nat, q: Holds(limit < i), spare: Nat) -> Holds(limit <= i) => prove();
";

/// A unit's binder lints are held alike in its declarations' records whichever pass decided them, and a hypothesis a proof reads is in none.
///
/// A recompile files the lints of each declaration it elaborates again in that declaration's record, and keeps the baseline's record of each it reused, where a whole compile files every record as it elaborates in reading order: `above` is elaborated again and `below`, over it in the text, is reused, so the two passes run in the other order than the text.
#[test]
fn binder_lints_are_stored_alike_whichever_pass_decided_them() {
    let baseline = unit_of(CREDITED_TWICE);
    let edited = CREDITED_TWICE.replace("= 7", "= 8");

    let incremental = recompile_over(&edited, &baseline).unwrap();
    let whole = unit_of(&edited);

    assert!(reuses_body(&baseline, &incremental, "below"));
    assert!(!reuses_body(&baseline, &incremental, "above"));
    let decided = |unit: &Unit| {
        unit.traces()
            .declarations()
            .map(|(name, record)| (*name, record.concluded().lints.clone()))
            .collect::<Vec<_>>()
    };
    assert_eq!(
        decided(&incremental),
        decided(&whole),
        "a record holds other lints over a baseline"
    );
    assert_eq!(
        unused_binders(&incremental),
        ["unused binder\n  `spare` is never used\n  write `_` in its name's place"; 2],
        "the records of `below` and `above` each hold their own lint and none of what their proof read"
    );
}

/// A lint on a `use` or a `mod` line stands in a text of its module's namespace: placed over a baseline where the whole compile places it, and with the line gone, gone with it — a recompile keeps no line a lint no longer stands in, so it stores what the whole compile stores.
#[test]
fn a_lint_on_a_use_or_a_mod_line_is_placed_as_the_whole_compile_places_it() {
    const LINES: &str = "use /std/{Nat}\nuse /std/{Bool}\n\nmod Dead {\n    def hidden: /std/Nat = 0;\n}\n\npub def one: Nat = 1;\n";
    let baseline = unit_of(LINES);

    for edited in [
        LINES.replace("= 1;", "= 2;"),
        LINES.replace("use /std/{Bool}\n", ""),
        LINES.replace("mod Dead {\n    def hidden: /std/Nat = 0;\n}\n\n", ""),
    ] {
        answers_as_the_whole_compile_does(&edited, &baseline);
    }
}

/// `edited` compiled over `baseline` answers what compiling it whole answers: the same unit, stored alike, or the same refusal.
fn answers_as_the_whole_compile_does(edited: &str, baseline: &Unit) {
    let whole = compile_modules(&mounted("lib", edited));
    let incremental = recompile_over(edited, baseline);

    match (whole, incremental) {
        (Ok(whole), Ok(incremental)) => {
            assert_declarations_agree(whole.core(), incremental.core());
            assert_stored_alike(&whole, &incremental);
        }
        (Err(whole), Err(incremental)) => assert_eq!(
            incremental, whole,
            "a recompile refuses as the whole compile of the same text refuses"
        ),
        (whole, incremental) => panic!(
            "one compiles and the other does not: whole {:?}, over the baseline {:?}",
            whole.map(|_| ()),
            incremental.map(|_| ())
        ),
    }
}

/// A definition partial only through a name in an arm no reduction takes turns total with that name: `spin` made total leaves `f` total in a whole compile, and the recompile answers the same.
#[test]
fn a_definition_partial_only_through_an_untaken_arm_turns_total_with_it_as_the_whole_compile_does()
{
    let baseline = unit_of(UNTAKEN);

    answers_as_the_whole_compile_does(
        &UNTAKEN.replace(
            "spin(n: Nat) -> Nat => spin(n);",
            "spin(n: Nat) -> Nat => n;",
        ),
        &baseline,
    );
}

/// The converse: `spin` made partial makes `f` partial in a whole compile, and the recompile records it so.
#[test]
fn a_definition_total_through_an_untaken_arm_turns_partial_with_it_as_the_whole_compile_does() {
    let total = UNTAKEN.replace(
        "spin(n: Nat) -> Nat => spin(n);",
        "spin(n: Nat) -> Nat => n;",
    );
    let baseline = unit_of(&total);

    answers_as_the_whole_compile_does(UNTAKEN, &baseline);
}

/// A module a glob imports gains a member under a name the scope already holds: `y` wrote that name and no character of it changed, and what the recompile makes of it is what the whole compile does.
#[test]
fn a_globbed_module_gaining_a_member_is_answered_as_the_whole_compile_answers() {
    let base = "use /std/{Nat}

pub mod a {
    pub def one: /std/Nat = 1;
}

pub mod b {
    pub def two: /std/Nat = 2;
}

use /lib/b/{two}
use /lib/a/*

pub def y: Nat = one + two;
";
    let edited = base.replace(
        "    pub def one: /std/Nat = 1;\n",
        "    pub def one: /std/Nat = 1;\n    pub def two: /std/Nat = 22;\n",
    );
    let baseline = unit_of(base);

    answers_as_the_whole_compile_does(&edited, &baseline);
}

/// An export moves from one module to another, and a declaration that wrote the path through the first is untouched: its lowering is not kept, and the refusal is the whole compile's.
#[test]
fn a_path_through_an_export_that_moved_is_refused_as_the_whole_compile_refuses_it() {
    let base = "pub mod a {
    pub def x: /std/Nat = 1;
}

pub mod b {
    pub use /lib/a/{x}

    pub def w: /std/Nat = 0;
}

pub mod c {
    pub def v: /std/Nat = 0;
}

pub def y: /std/Nat = /lib/b/x;
";
    let edited = base.replace("    pub use /lib/a/{x}\n\n", "").replace(
        "    pub def v: /std/Nat = 0;\n",
        "    pub use /lib/a/{x}\n\n    pub def v: /std/Nat = 0;\n",
    );
    let baseline = unit_of(base);

    let refusal = recompile_over(&edited, &baseline)
        .map(drop)
        .expect_err("a path through an export that is gone still resolved");
    assert!(refusal.contains("`/lib/b` has no `x`"), "{refusal}");
    answers_as_the_whole_compile_does(&edited, &baseline);
}

/// An edit closes a cycle no recursion holds, of a type and a definition, through a declaration its baseline trace read nothing of: `Alias` is made first, as nothing it read is marked, and asks for `Tree`, which asks for `Alias` again. The two are refused and `h`, which reads `Alias`, is withheld, as the whole compile refuses and withholds them.
#[test]
fn an_edit_closing_a_cycle_no_recursion_holds_is_refused_as_the_whole_compile_refuses_it() {
    let base = "use /std/{Nat}

pub def Alias: Type = Nat;

pub induct Tree: pub Type | leaf() | node(Alias) end

pub def h: Alias = 1;

pub def unrelated: Nat = 7;
";
    let edited = base.replace("Alias: Type = Nat;", "Alias: Type = Tree;");
    let baseline = unit_of(base);

    let refusal = recompile_over(&edited, &baseline)
        .map(drop)
        .expect_err("a cycle the edit closed was compiled");
    assert!(
        refusal.contains("`Alias` and `Tree` need one another"),
        "{refusal}"
    );
    answers_as_the_whole_compile_does(&edited, &baseline);
}

/// An edit closes a cycle through a declaration the baseline holds a trace of, which says what it read and not why: the report says what each member needs of the other as the whole compile's does.
#[test]
fn an_edit_closing_a_cycle_through_a_witness_says_what_each_needs_as_the_whole_compile_does() {
    let base = "use /std/{Nat}

pub struct Key: pub Type {}

pub concept Named(K: Type): pub Type { of: Type }

pub struct Tree: pub Type { held: Named/of(@Key) }

satisfy Named(Key) { of = Nat }
";
    let edited = base.replace("of = Nat", "of = Tree");
    let baseline = unit_of(base);

    let Err(report) = recompile_over(&edited, &baseline) else {
        panic!("a cycle the edit closed was compiled");
    };
    assert!(
        report.contains("`Tree` needs `Named(Key)`, needed by `Named/of`"),
        "{report}"
    );
    answers_as_the_whole_compile_does(&edited, &baseline);
}

/// An edit closes such a cycle through either of two types its reader names: the members refused are the whole compile's, whichever of the two the reader's elaboration read first.
#[test]
fn an_edit_closing_two_such_cycles_refuses_what_the_whole_compile_does() {
    for read in ["{P, Q}", "{Q, P}"] {
        let base = fill!(
            "use /std/{Nat}

pub induct P: pub Type | p(E) end

pub induct Q: pub Type | q(E) end

pub def A: Type = ${read};

pub def E: Type = Nat;
",
            read
        );
        let edited = base.replace("E: Type = Nat;", "E: Type = A;");
        let baseline = unit_of(&base);

        let refusal = recompile_over(&edited, &baseline)
            .map(drop)
            .expect_err("a cycle the edit closed was compiled");
        assert!(
            refusal.contains("`P`, `A` and `E` need one another"),
            "{refusal}"
        );
        answers_as_the_whole_compile_does(&edited, &baseline);
    }
}

/// A new declaration reads a structure the baseline keeps through an alias alone, so its fields are the first thing asked of the structure. They are read where the baseline holds it, and the unit is the whole compile's.
#[test]
fn a_kept_structure_read_through_an_alias_alone_answers_as_the_whole_compile_does() {
    let base = "use /std/{Nat}
use /std/Bool/{Holds}

pub struct Positive: pub Type { n: Nat, ok: Holds(0 < n) }

pub def Alias: Type = Positive;

pub def below(a: Nat, @_: Holds(a < 10)) -> Nat => a;
";
    let edited = fill!(
        "${base}\npub def reader(n: Nat, s: Alias, p: Holds(n < 5)) -> Nat => below(n);\n",
        base
    );

    answers_as_the_whole_compile_does(&edited, &unit_of(base));
}

/// A kept definition calls a method on a known witness, so it names the concept by the field it reads and by nothing else. A new declaration's proof reads that field, and the unit is the whole compile's.
#[test]
fn a_kept_concept_named_by_its_method_alone_answers_as_the_whole_compile_does() {
    let base = "use /std/{Nat}
use /std/Bool/{Holds}

pub struct Low: pub Type { n: Nat, m: Nat }

pub concept Size(A: Type): pub Type { size(A) -> Nat }

satisfy Size(Low) { size(p) => p.n + p.m }

pub def span(p: Low) -> Nat => Size/size(p);

pub def need(k: Nat, n: Nat, @_: Holds(k <= n)) -> Nat => k;
";
    let edited = fill!(
        "${base}\npub def reader(p: Low) -> Nat => need(p.n, span(p));\n",
        base
    );

    let over = recompile_over(&edited, &unit_of(base)).expect("the added declaration compiles");

    assert_stored_alike(&unit_of(&edited), &over);
}

/// A mismatch whose report names a structure the baseline keeps and the refused declaration read nothing of: it is refused in the whole compile's words.
#[test]
fn a_refusal_naming_a_kept_structure_answers_as_the_whole_compile_does() {
    let base = "use /std/{Nat}

pub struct Pair: pub Type { n: Nat }

pub def make(n: Nat) -> Pair => Pair { n = n };
";
    let edited = fill!("${base}\npub def wrong(n: Nat) -> Nat => make(n);\n", base);
    let baseline = unit_of(base);

    let refusal = recompile_over(&edited, &baseline)
        .map(drop)
        .expect_err("a mismatch was compiled");
    assert!(refusal.contains("type mismatch"), "{refusal}");
    answers_as_the_whole_compile_does(&edited, &baseline);
}

/// A refusal for the budget holds its terms from the start, so only its report reads the structure they name: the structure's hidden parameter is left out, as the whole compile leaves it out.
#[test]
fn a_budget_refusal_naming_a_kept_structure_answers_as_the_whole_compile_does() {
    let base = "use /std/{Nat, Show}

pub struct Box(A: Type, use Show(A)): pub Type { value: A }

pub def Slow(n: Nat, A: Type) -> Type => match n | 0 => A | m + 1 => Slow(m, A) end;

pub def weigh(n: Nat, _x: Slow(n, Box(Nat))) -> Nat => n;
";
    let edited = fill!(
        "${base}\npub def wrong: Nat = weigh(100000000000, true);\n",
        base
    );
    let baseline = unit_of(base);

    let refusal = recompile_over(&edited, &baseline)
        .map(drop)
        .expect_err("a comparison past the budget was compiled");
    assert!(refusal.contains("budget spent"), "{refusal}");
    answers_as_the_whole_compile_does(&edited, &baseline);
}

/// A refusal names one chain of embeddings where two are as short, whichever of their edges had elaborated: a whole compile refuses `bad` with the edges written after it still to come, and a recompile has every edge, being kept.
#[test]
fn a_chain_of_embeddings_named_by_a_refusal_is_the_whole_compiles() {
    let base = |added: &str| {
        fill!(
            "use /std/{Nat}
use /std/ops/{Monad}
use /std/ops/Monad/{Lift}

pub struct From(A: Type): pub Type { value: A }
pub struct Left(A: Type): pub Type { value: A }
pub struct Right(A: Type): pub Type { value: A }
pub struct To(A: Type): pub Type { value: A }

satisfy Monad(From) { pure(@_, a) => From { value = a }, bind(@_, @_, m, f) => f(m.value) }
satisfy Monad(Left) { pure(@_, a) => Left { value = a }, bind(@_, @_, m, f) => f(m.value) }
satisfy Monad(Right) { pure(@_, a) => Right { value = a }, bind(@_, @_, m, f) => f(m.value) }
satisfy Monad(To) { pure(@_, a) => To { value = a }, bind(@_, @_, m, f) => f(m.value) }

satisfy Lift(From, Right) { lift(@_, m) => Right { value = m.value } }
satisfy Lift(Right, To) { lift(@_, m) => To { value = m.value } }
${added}
satisfy Lift(From, Left) { lift(@_, m) => Left { value = m.value } }
satisfy Lift(Left, To) { lift(@_, m) => To { value = m.value } }
",
            added
        )
    };
    let edited = base("pub def bad(m: From(Nat)) -> To(Nat) => let n = m!; To { value = n };");
    let baseline = unit_of(&base(""));

    let refused = recompile_over(&edited, &baseline)
        .map(|_| ())
        .expect_err("no embedding of `From` in `To` is declared");
    assert!(refused.contains("declared embeddings chain"), "{refused}");
    answers_as_the_whole_compile_does(&edited, &baseline);
}

/// A binder nothing reads is worded by what its value is, read off a structure the baseline keeps and the declaration's judgment read nothing of: the lint is the whole compile's.
#[test]
fn a_lint_reading_a_kept_structure_alone_is_the_whole_compiles() {
    let base = "use /std/{Io}
use /std/ops/{Monad}

pub struct Inner(A: Type): pub Type { run: Io(A) }

pub struct Outer(A: Type): pub Type { inner: Inner(A) }

satisfy Monad(Outer) {
    pure(@_, a) => Outer { inner = Inner { run = Io/pure(a) } },
    bind(@_, @_, m, f) =>
        Outer { inner = Inner { run = Io/bind(m.inner.run, (a) => f(a).inner.run) } },
}

pub def make() -> Outer({}) => Outer { inner = Inner { run = Io/pure(()) } };
";
    let edited = fill!(
        "${base}\npub def quiet() -> Io({}) =>\n    let dropped = make();\n    Io/pure(());\n",
        base
    );

    let whole = compile_modules(&mounted("lib", &edited)).expect("the edit compiles whole");
    let over =
        recompile_over(&edited, &unit_of(base)).expect("the edit compiles over the baseline");

    assert_eq!(
        lints_of(&whole),
        [
            "unused-let: unused let\n  `dropped` is an action this program never runs\n  no `!` runs it here, so delete it\n  or bind it in a function that answers an action"
        ]
    );
    assert_eq!(lints_of(&over), lints_of(&whole));
}

/// A side with an equality of its own, whose laws an edit is to state.
const COMPARED: &str = "use /std/{prove}
use /std/Bool/{Holds}
use /std/ops/{Eql}

pub induct Side: pub Type
| left()
| right()
end

satisfy Eql(Side) { .. }
";

/// The laws of the equality of [`COMPARED`]'s side. No text names them: a proof that asks for them ahead of their elaboration goes on without them, in an attempt their need makes void.
const LAWS: &str = "satisfy Eql/Lawful(Side) { .. }";

/// A binder a proof read in an attempt a need made void, and no proof of the attempt that stands, is told unused as the whole compile tells it: `a == a` is what `q` says until the laws have elaborated, and theirs to say from then on.
#[test]
fn a_binder_only_a_void_attempts_proof_read_is_told_as_the_whole_compile_tells_it() {
    let edited = fill!(
        "${COMPARED}\npub def itself(a: Side, q: Holds(a == a)) -> Holds(a == a) => prove();\n\n${LAWS}\n",
        COMPARED,
        LAWS
    );

    let baseline = unit_of(COMPARED);
    let whole = unit_of(&edited);
    let (over, voids) = with_voids(|| {
        recompile_over(&edited, &baseline).expect("the edit compiles over the baseline")
    });

    assert!(voids > 0, "a need makes an attempt of the recompile void");
    assert_eq!(
        lints_of(&whole),
        ["unused-binder: unused binder\n  `q` is never used\n  write `_` in its name's place"]
    );
    assert_eq!(lints_of(&over), lints_of(&whole));
}

/// A claim refused in an attempt that waits for a declaration is searched no further there, neither for facts that contradict one another nor by cases: written ahead of the laws it is proved by, `one` is attempted once more than written after them, and its facts are asked whether they contradict one another no more often.
#[test]
fn a_claim_refused_by_a_void_attempt_is_searched_no_further() {
    let baseline = unit_of(COMPARED);
    let searched = |added: [&str; 2]| {
        let added = added.join("\n\n");
        let edited = fill!("${COMPARED}\n${added}\n", COMPARED, added);
        let (_, voids, searches) = with_voids_and("entailment::contradiction", || {
            recompile_over(&edited, &baseline).expect("the edit compiles over the baseline")
        });

        (voids, searches)
    };
    let one = "pub def one(a: Side, b: Side, q: Holds(a == b)) -> /std/Eq()(a, b) => prove();";

    let (ahead, searched_ahead) = searched([one, LAWS]);
    let (after, searched_after) = searched([LAWS, one]);
    assert_eq!(ahead, after + 1, "one attempt waits for the laws");
    assert_eq!(searched_ahead, searched_after);

    // An attempt that stands makes the search, its facts contradicting one another.
    let (voids, searches) = searched([
        "pub def any(b: /std/Bool, n: /std/Nat, q: Holds(n < 3), r: Holds(5 < n)) -> Holds(b) => prove();",
        "",
    ]);
    assert_eq!(voids, 0);
    assert!(searches > 0);
}

/// `f` holds an arm the certifier refuses and withdraws, `either(true, e)` being `true` where the row `(_, false)` is copied to the leaf at `false`, and `plain` holds none and matches on the same function. Each names `one`, which only erasure reads the value of.
const A_WITHDRAWN_ARM: &str = r#"use /std/{Nat, Bool}

def one: Nat = ${one};
pub def F(c: Bool) -> Type => match c | true => (Nat) -> Nat | false => Nat end;
pub def either(b: Bool, e: Bool) -> Bool => match b | true => ${kept} | false => e end;
pub def f(b: Bool, e: Bool, d: Bool, x: F(either(b, e))) -> Nat =>
    match (either(b, e), d)
    | (false, true) => one
    | (_, false) => match b | true => x(1) | false => 2 end
    | (true, true) => 3
    end;
pub def plain(e: Bool) -> Nat => match either(e, true) | true => one | false => 2 end;
"#;

/// A unit that holds an arm the certifier withdrew is stored as the whole compile stores it, whichever way each item came to be erased: over an edit to `either` that keeps what it means, where `f` is judged again, and over one to `one`, where `f` and `plain` take the baseline's verdict and are erased again.
#[test]
fn a_unit_with_a_withdrawn_arm_is_stored_alike_over_a_baseline() {
    let written = |one: &str, kept: &str| fill!(A_WITHDRAWN_ARM, one, kept);
    let baseline = unit_of(&written("1", "true"));

    for edited in [written("1", "let t: Bool = true; t"), written("5", "true")] {
        let over = recompile_over(&edited, &baseline).expect("the edit compiles");

        assert_stored_alike(&unit_of(&edited), &over);
    }
}

/// A type's name is given another body that is the same type once reduced and spells none, so the witness keyed through it spells no key: it is refused in the whole compile's words, though it is kept and the key it registers under is the one it had.
#[test]
fn a_witness_whose_key_is_spelled_no_longer_is_refused_as_the_whole_compile_refuses_it() {
    let base = "use /std/{Nat, Int, Str}

pub concept Named(A: Type): pub Type {
    name(A) -> Str,
}

pub def Key: Type = Nat;

satisfy Named(Key) {
    name(_) => \"key\",
}
";
    let edited = base.replace(
        "Key: Type = Nat;",
        "Key: Type = match true | true => Nat | false => Int end;",
    );
    let baseline = unit_of(base);

    let refusal = recompile_over(&edited, &baseline)
        .map(drop)
        .expect_err("a witness whose signature spells no key was registered under the one it had");
    assert!(refusal.contains("key not spelled"), "{refusal}");
    answers_as_the_whole_compile_does(&edited, &baseline);
}

/// `loop` answers `S`, whose one field is at `F`, of which `base` alone gives a value that ends.
const VALUED: &str = "use /std/{Nat}

pub induct F: pub Type
| up(f: F)
| base()
end

pub struct S: pub Type { x: F }

pub def loop(n: Nat) -> S => loop(n);
";

/// The value a loop owes is asked for again where what gave it goes. With `base` taken out nothing is a value of `F`, nor of `S`, whose own text stands, so `loop`, whose text stands too, is refused over the baseline as it is from nothing. The control renames `base`, and `loop` is accepted both ways.
#[test]
fn a_loop_whose_type_lost_its_value_is_refused_over_a_baseline() {
    let baseline = unit_of(VALUED);

    let lost = VALUED.replace("| base()\n", "");
    let Err(refused) = recompile_over(&lost, &baseline) else {
        panic!("a loop at a type with no value was kept as the baseline held it");
    };
    assert!(
        refused.contains("no value was found of the type it answers: `S`"),
        "{refused}"
    );
    answers_as_the_whole_compile_does(&lost, &baseline);

    let renamed = VALUED.replace("base()", "ground()");
    assert!(recompile_over(&renamed, &baseline).is_ok());
    answers_as_the_whole_compile_does(&renamed, &baseline);
}

/// `count` calls itself at the number it was handed, so nothing unfolds it, and `row` is accepted by what each arm of its guard knows of the call.
const GUARDED: &str = "use /std/{Nat, Eq, Bool}
use /std/Bool/{Holds}

pub def count(n: Nat) -> Nat => match n | 0 => 3 | k + 1 => count(k + 1) end;
pub def need(n: Nat, @_: Holds(n < 9)) -> Nat => n;
pub def failed(b: Bool, e: Eq()(b, false)) -> Nat => 0;
pub def row: Nat = match count(5) < 9 | true => need(count(5)) | false => 0 end;
";

/// What an arm knows of a recursion goes with the recursion's verdict, which an edit of its body moves and the reader's text does not show. Where `count` comes to end, its call computes to `3`, and `row` stands on that; where it ceases to, `row` stands on its guard again. A claim the arm of `false` makes is refused once the call computes to a number below `9`, where the baseline had accepted it.
#[test]
fn a_guard_on_a_recursion_an_edit_makes_end_or_not_is_judged_again() {
    let ends = GUARDED.replace("count(k + 1)", "count(k)");
    answers_as_the_whole_compile_does(&ends, &unit_of(GUARDED));
    answers_as_the_whole_compile_does(GUARDED, &unit_of(&ends));

    let claimed = GUARDED.replace(
        "| false => 0 end;",
        "| false => failed(count(5) < 9, Eq/refl()) end;",
    );
    let baseline = unit_of(&claimed);
    let ends = claimed.replace("count(k + 1)", "count(k)");
    let refusal = recompile_over(&ends, &baseline)
        .map(drop)
        .expect_err("a claim of an arm no value reaches was kept as the baseline held it");
    assert!(refusal.contains("this arm is never taken"), "{refusal}");
    answers_as_the_whole_compile_does(&ends, &baseline);
}

/// What a declaration rests on is asked again when an edit moves it, however far from the declaration it stands: each edit leaves `row`'s text alone and takes away what it was accepted by, and an edit beside it leaves `row` as it was.
#[test]
fn what_an_edit_takes_from_a_kept_declaration_is_refused_as_the_whole_compile_refuses_it() {
    for (base, stood, moved, told) in [
        // A field's own bound, beneath a name.
        (
            "use /std/{Nat}
use /std/Bool/{Holds}
pub struct Port: pub Type { number: Nat, @ok: Holds(number < 10) }
pub struct Server: pub Type { port: Port }
pub def ask(n: Nat, @_: Holds(n < 10)) -> Nat => n;
pub def row(s: Server) -> Nat => let p = s.port.number; ask(p);
",
            "number < 10",
            "number < 20",
            "nothing discharged `Holds(p < 10)`",
        ),
        // Whether the reader may open the structure.
        (
            "use /std/{Nat, prove}
use /std/Bool/{Holds}
pub mod Box {
    use /std/{Nat}
    pub struct Box: pub Type { limit: (Nat) -> Nat/Below(10) }
    pub def at(b: Box, n: Nat) -> Nat => b.limit(n).number;
}
pub def row(b: Box/Box, n: Nat) -> Holds(Box/at(b, n) < 10) => prove();
",
            "Box: pub Type",
            "Box: Type",
            "nothing discharged `Holds(Box/at(b, n) < 10)`",
        ),
        // One of two decisions, under a name.
        (
            "use /std/{Nat, Bool, prove}
use /std/Bool/{Holds}
pub def allowed(b: Nat) -> Bool => b == 9600 || b == 115200;
pub def row(b: Nat, p: Holds(allowed(b))) -> Holds(0 < b) => prove();
",
            "b == 9600",
            "b == 0",
            "nothing discharged `Holds(0 < b)`",
        ),
        // One side of them, under a name of its own.
        (
            "use /std/{Nat, Bool, prove}
use /std/Bool/{Holds}
pub def low(b: Nat) -> Bool => b < 3;
pub def allowed(b: Nat) -> Bool => low(b) || b == 8;
pub def row(b: Nat, p: Holds(allowed(b))) -> Holds(b < 9) => prove();
",
            "b < 3",
            "b < 30",
            "nothing discharged `Holds(b < 9)`",
        ),
        // What a candidate asked again with no guard in sight computes to.
        (
            "use /std/{Nat, Bytes}
pub def next(n: Nat) -> Nat => n + 1;
pub def Slot(n: Nat) -> Type => match n | 0 => {} | _ + 1 => Nat end;
pub def sized(@n: Nat, b: Bytes/Sized(n)) -> Nat => n;
pub def row(n: Nat, size: Slot(next(n)), b: Bytes/Sized(size)) -> Nat =>
    sized(match next(n) | 0 => b | _ + 1 => b end);
",
            "=> n + 1;",
            "=> n;",
            "`Slot(next(n))` depends on `n`",
        ),
        // The type of an arm of a match that waited.
        (
            "use /std/{Nat, Str, Bool, Option}
pub induct Kind: pub Type | ask() | tell() end
pub def Reply(k: Kind) -> Type => match k | ask() => Str | tell() => Nat end;
pub def row(k: Kind, x: Reply(k)) -> Option(Str) =>
    Option/some(match k | tell() => Nat/to_str(x) | ask() => x end);
",
            "tell() => Nat end",
            "tell() => Bool end",
            "`Bool` and `Nat` differ",
        ),
    ] {
        let baseline = unit_of(base);
        let beside = recompile_over(&format!("{base}pub def other: Nat = 7;\n"), &baseline)
            .expect("an edit beside it compiles");
        assert!(reuses_body(&baseline, &beside, "row"), "{base}");

        let edited = base.replace(stood, moved);
        let refusal = recompile_over(&edited, &baseline)
            .map(drop)
            .expect_err(&edited);
        assert!(refusal.contains(told), "{refusal}");
        answers_as_the_whole_compile_does(&edited, &baseline);
    }
}

/// A field a signature reads is exposed by an edit elsewhere, a `pub` written on the signature's module or one taken from the structure's representation, and is refused over the baseline as it is whole.
#[test]
fn a_field_exposed_by_a_pub_elsewhere_is_refused_over_a_baseline() {
    let edited = "
mod Box {
    use /std/{Nat}
    pub struct Box: Type { port: Nat/Below(10) }
    pub mod Within {
        use /std/{Nat}
        use /std/Bool/{Holds}
        pub def need(b: /lib/Box/Box, @_: Holds(b.port.number < 10)) -> Nat => 0;
    }
}
";
    let Err(whole) = compile_modules(&mounted("lib", edited)) else {
        panic!("the field is exposed");
    };
    assert!(whole.contains("private field exposed"), "{whole}");

    for (moved, stood) in [
        ("pub mod Within", "mod Within"),
        ("Box: Type", "Box: pub Type"),
    ] {
        let baseline = unit_of(&edited.replace(moved, stood));
        let Err(over) = recompile_over(edited, &baseline) else {
            panic!("over `{stood}` the field is exposed");
        };
        assert_eq!(over, whole, "{stood}");
    }
}

/// `shape` recurs through the callback it hands `relay`, so whether it descends is `relay`'s to say, and `Held` reads a field's type through it.
const SHAPED: &str = "use /std/{Nat}

pub def relay(f: (Nat) -> Type, below: Nat, same: Nat) -> Type => f(${applied});

pub def shape(n: Nat) -> Type => match n | 0 => Nat | k + 1 => relay((j) => shape(j), k, n) end;

pub struct Held: pub Type { first: shape(0), second: Nat }

pub def second(h: Held) -> Nat => h.second;
";

/// A recursion an edit elsewhere shows to end, or no longer does, is read by what erases over it as a whole compile reads it, its own text standing.
#[test]
fn a_recursion_whose_verdict_an_edit_elsewhere_moves_is_erased_over_as_the_whole_compile_does() {
    let ends = fill!(SHAPED, applied = "below");
    let loops = fill!(SHAPED, applied = "same");

    for (base, edited) in [(&loops, &ends), (&ends, &loops)] {
        answers_as_the_whole_compile_does(edited, &unit_of(base));
    }
}

const ROWS: &str = "use /std/{Nat}
use /std/Bool/{Holds}

pub struct Row: pub Type { kept: Nat, other: Nat }

pub def first(r: Row) -> Nat => r.kept;

pub def through(r: Row) -> Nat => first(r) + 1;
";

/// A structure laid out another way beneath readers whose text stands: a field turned a proof, which leaves the row its one other field, and two fields exchanged.
#[test]
fn a_row_laid_out_another_way_is_erased_over_as_the_whole_compile_does() {
    let baseline = unit_of(ROWS);

    for fields in ["kept: Nat, other: Holds(0 < 1)", "other: Nat, kept: Nat"] {
        let edited = ROWS.replace("kept: Nat, other: Nat", fields);
        assert!(recompile_over(&edited, &baseline).is_ok());
        answers_as_the_whole_compile_does(&edited, &baseline);
    }
}

/// A public name of a private structure shows what the structure holds, so an edit to the structure alone, which opens it or gives a field a private type, is refused over the baseline as it is whole, the public name's own text standing.
#[test]
fn a_private_type_an_edit_puts_behind_a_public_name_is_refused_over_a_baseline() {
    let edited = "use /std/{Nat}

struct Key: pub Type { n: Nat }

struct Open: pub Type { key: Key }

pub def Alias: Type = Open;
";
    let Err(whole) = compile_modules(&mounted("lib", edited)) else {
        panic!("the private type is exposed");
    };
    assert!(whole.contains("names the private `Key`"), "{whole}");

    for (moved, stood) in [("key: Key", "key: Nat"), ("Open: pub Type", "Open: Type")] {
        let baseline = unit_of(&edited.replace(moved, stood));
        let Err(over) = recompile_over(edited, &baseline) else {
            panic!("over `{stood}` the private type is exposed");
        };
        assert_eq!(over, whole, "{stood}");
    }
}
