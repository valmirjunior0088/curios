//! A text of Curios/Core read through the product's door, and a unit read from Curios/Core: compiled where a program's unit is lowered and elaborated, judged and erased as any unit is, holding no lowering, and placed where its text writes each declaration.

use {
    crate::{
        After, CompileError, Earlier, Judging, Read, Unmade, Unread, compile_read, read_core_text,
        test_support::*,
    },
    curios_cert::Error,
    curios_common::{About, Authored, Mount, Qualifier, RootKind, Source, Style, fill},
    curios_core::{
        Build, DEFAULT_BUDGET, Declared, Entrypoint, Global, Intrinsic, Program, ReduceError, Term,
        Universes,
    },
    curios_prelude::with_prelude,
    curios_surface::{Anchors, CoreFile, FormScope, Refusal, SYNTAX, to_core},
    curios_unit::{Predecessors, Unit},
};

/// The type a program's closing term is put at: `Io({})`.
fn contract() -> Term {
    Term::intrinsic(Intrinsic::io_type(Term::tuple_type_unit()))
}

/// What the text `text` reads to over the prelude, a closing term put at the program contract.
fn reading(text: &str) -> Result<Read, Unread> {
    read_core_text(&Source::inline(text), &prelude_form_scope(), &contract())
}

/// What the text `text` reads to over the prelude, closing with no term.
fn read(text: &str) -> Read {
    let read = reading(text).expect("the text reads");
    assert!(read.entry.is_none(), "a unit's text closes with no term");

    read
}

/// The unit `read` is, claiming `/lib` over the prelude, over `baseline` where one is handed.
fn compiled_read(read: &Read, baseline: Option<&Earlier>) -> Result<Unit, Unmade> {
    compiled_within(DEFAULT_BUDGET, read, baseline)
}

/// [`compiled_read`], each declaration judged on `budget`.
fn compiled_within(budget: u64, read: &Read, baseline: Option<&Earlier>) -> Result<Unit, Unmade> {
    with_prelude(|prelude| {
        let judging = Judging {
            budget,
            ..Judging::default()
        };
        let predecessors = Predecessors::over(prelude);
        let mounts = vec![Mount::new(Qualifier::from(["lib"]), RootKind::Ordinary)];

        match baseline {
            Some(earlier) => {
                compiled_read_over(&judging, predecessors, &SYNTAX, mounts, read, earlier)
            }
            None => compile_read(&judging, predecessors, &SYNTAX, mounts, read),
        }
    })
}

/// The unit `text` reads to, claiming `/lib` over the prelude, over `baseline` where one is handed.
fn compiled(text: &str, baseline: Option<&Earlier>) -> Result<Unit, Unmade> {
    compiled_read(&read(text), baseline)
}

/// The line `name` is written on, as the anchors a text was read with place it, counted from one.
fn line_of(anchors: &Anchors, name: &str) -> Option<usize> {
    let name = Global::Authored(
        Authored::read(Qualifier::from(name.split('/').collect::<Vec<_>>()))
            .expect("a declaration's path"),
    );
    let span = Anchors::label(&[anchors], &name)?;

    Some(span.source.text()[..span.start].matches('\n').count() + 1)
}

/// Each declaration a text writes is anchored where its name is written, and the term it closes with where that term is: what a report about the module is placed by.
#[test]
fn a_text_is_anchored_where_it_writes_each_declaration() {
    let read = reading("def /lib/one : #NatType = 1;\n\ndef /lib/two : #NatType = 2;\n/lib/two\n")
        .expect("the text reads");

    assert_eq!(line_of(&read.anchors, "lib/one"), Some(1));
    assert_eq!(line_of(&read.anchors, "lib/two"), Some(3));
    let entry = read
        .anchors
        .texts_of(curios_core::Anchor::of(curios_core::Anchored::Entry));
    assert!(
        matches!(&entry[..], [(_, span)] if span.source.text()[span.start..span.end] == *"/lib/two"),
        "{entry:?}"
    );
}

/// A closing term is put at the type its question puts it at: a text stating none and one stating that type are read alike, and one stating another is refused where it states it.
#[test]
fn a_closing_term_is_put_at_its_questions_type_and_no_other() {
    for text in ["0\n", "0\n: #IoType({})\n"] {
        let read = reading(text).expect("the text reads");
        assert_eq!(
            read.entry.and_then(|entry| entry.type_),
            Some(contract()),
            "{text}"
        );
    }

    let Err(Unread::Read(error)) = reading("0\n: #NatType\n") else {
        panic!("a type other than the program contract is refused");
    };
    assert!(
        matches!(error.refusal, Refusal::PutElsewhere(_)),
        "{error:?}"
    );
    let span = error
        .span
        .expect("the refusal stands where the type is written");
    assert_eq!(&span.source.text()[span.start..span.end], "#NatType");
}

/// A `foreign` a text writes is a name with a type, judged and erased as any declaration is: the function that calls its row is made where it is erased, so one whose type no word of the wire writes is certified, proving nothing, and refused there.
#[test]
fn a_texts_foreign_is_called_as_what_its_type_is() {
    let unit = compiled("foreign /lib/host_echo(#BytesType) -> #BytesType;\n", None)
        .expect("a type that crosses");
    let declared = unit.core().items.declared(0);
    assert_eq!(
        declared,
        [(
            Global::Authored(Authored::from(["lib", "host_echo"])),
            Declared::Foreign
        )]
    );

    let Err(refused) = compiled(
        "foreign /lib/odd(#BytesType) -> #ListType(#ListType(#NatType));\n",
        None,
    ) else {
        panic!("no word of the wire writes a list of lists");
    };
    assert!(matches!(refused, Unmade::Erased(_)), "{refused:?}");
}

/// A declaration the certifier refuses is reported where the text writes its name, as a lowered unit's refusal is placed where its lowering wrote it.
#[test]
fn a_refusal_of_a_unit_read_from_core_text_stands_at_the_declaration_it_refuses() {
    let read = read("def /lib/one : #NatType = 1;\ndef /lib/bad : #NatType = #BoolType;\n");
    let Err(refused) = compiled_read(&read, None) else {
        panic!("the certifier refuses a type standing where a number does");
    };
    let reported =
        with_prelude(|prelude| refused.reported(&read, Predecessors::over(prelude), &SYNTAX));

    let CompileError::Failure(reports) = &reported else {
        panic!("a refusal is a failure: {reported:?}");
    };
    let Some(About::Place(span)) = &reports[0].about else {
        panic!("the refusal is placed: {reports:?}");
    };
    let place = span.place(&Style::plain());
    assert!(place.ends_with("2:5"), "{place}");
}

#[test]
fn a_unit_read_from_core_text_holds_no_lowering_and_restores_as_it_was_stored() {
    let unit = compiled("def /lib/one : #NatType = 1;\n", None).expect("the unit is made");
    let mounts = |unit: &Unit| {
        unit.mounts()
            .iter()
            .map(|mount| mount.prefix)
            .collect::<Vec<_>>()
    };
    let lib = [Qualifier::from(["lib"])];

    assert!(unit.text().is_none());
    assert_eq!(mounts(&unit), lib);
    assert_eq!(unit.core().items.len(), 1);

    let restored = restored(&unit);
    assert!(restored.text().is_none());
    assert_eq!(mounts(&restored), lib);
    assert_eq!(
        curios_archive::to_bytes(restored.core()).expect("a module serializes")[..],
        curios_archive::to_bytes(unit.core()).expect("a module serializes")[..]
    );
}

#[test]
fn a_unit_read_from_core_text_is_refused_by_the_certifiers_own_verdict() {
    let Err(refused) = compiled("def /lib/bad : #NatType = #BoolType;\n", None) else {
        panic!("the certifier refuses a type standing where a number does");
    };

    assert!(
        matches!(&refused, Unmade::Certifier(verdict) if matches!(verdict.error, curios_cert::Error::Mismatch { .. })),
        "{refused:?}"
    );
}

/// The certifier decides over a baseline what it adopts, so a text read again over its earlier reading is the unit a whole compile of it is.
#[test]
fn a_unit_read_over_its_earlier_reading_is_the_unit_read_whole() {
    let text = "def /lib/one : #NatType = 1;\ndef /lib/two : #NatType = 2;\n";
    let first = compiled(text, None).expect("the unit is made");
    let earlier = Earlier {
        unit: first.clone(),
        after: After::Scope,
        candidates: None,
    };
    let again = compiled(text, Some(&earlier)).expect("the unit is made over its baseline");

    assert_eq!(
        curios_archive::to_bytes(again.core()).expect("a module serializes")[..],
        curios_archive::to_bytes(first.core()).expect("a module serializes")[..]
    );
}

/// `/lib/T` is `Bool`, written with a decorator stating that its value is a proposition, and `/lib/H` a predicate over it.
const FORGED: &str = "#{value_sort = Prop}\ndef /lib/T : Type = #BoolType;\ndef /lib/H : (x: /lib/T) -> Prop = (x: /lib/T) => /sys/Bool/Holds(x);\n";

/// A term at `/lib/H(false)` built from one at `/lib/H(true)`: it stands at `Holds(false)`, which is `False`, wherever `true` and `false` are one at `/lib/T`, as irrelevance makes them where `/lib/T` is a proposition by its publication.
const CROSSED: &str = "((h: /lib/H(false)) => h)(((k: /lib/H(true)) => k)(/sys/Bool/True/qed()))\n";

/// What the certifier says of the term `text` closes with, read as Curios/Core over the prelude and `units` and put at `False` as a module built by hand is.
fn closing_over(units: &[&Unit], text: &str) -> Vec<curios_cert::Refusal> {
    with_prelude(|prelude| {
        let scope = prelude
            .iter()
            .copied()
            .chain(units.iter().copied())
            .collect::<Vec<_>>();
        let predecessors = Predecessors::over(&scope);
        let file = text.parse::<CoreFile>().expect("the text parses");
        let (declarations, entry) =
            to_core(&file, &FormScope::over(SYNTAX, predecessors.cores())).expect("the text reads");
        let program = Program {
            declarations,
            entrypoint: Entrypoint {
                body: entry.expect("the text closes with its term").body,
                type_: Some(Term::instance(
                    Global::Authored(SYNTAX.proof.false_type.authored()),
                    Universes::default(),
                )),
            },
        };
        recheck(&program, &Judging::default(), predecessors, &SYNTAX)
    })
}

// A unit stores the module its certifier's walk handed back, so a unit after it reads `/lib/T` by the sort the walk stated its value inhabits, `Type`, and not by the decorator the unit's text arrived with: the two calls of `/lib/H` stay apart.
#[test]
fn a_value_sort_a_unit_arrives_with_is_not_what_a_unit_after_it_reads() {
    let unit = compiled(FORGED, None).expect("the unit is made");

    let verdicts = closing_over(&[&restored(&unit)], CROSSED);

    assert!(
        matches!(
            &verdicts[..],
            [curios_cert::Refusal {
                name: None,
                error: Error::Mismatch { .. }
            }]
        ),
        "{verdicts:?}"
    );
}

// `/lib/T`'s terms are its baseline's, so the walk over the baseline does not judge it again and hands it back with what the baseline's walk stated of it, `Type`, whatever its decorator says now; a unit after it reads that, and the two calls of `/lib/H` stay apart.
#[test]
fn a_value_sort_an_item_its_baseline_holds_arrives_with_is_the_baselines() {
    let first = compiled("def /lib/T : Type = #BoolType;\n", None).expect("the unit is made");
    let earlier = Earlier {
        unit: restored(&first),
        after: After::Scope,
        candidates: None,
    };
    let again = compiled(FORGED, Some(&earlier)).expect("the unit is made over its baseline");

    let verdicts = closing_over(&[&restored(&again)], CROSSED);

    assert!(
        matches!(
            &verdicts[..],
            [curios_cert::Refusal {
                name: None,
                error: Error::Mismatch { .. }
            }]
        ),
        "{verdicts:?}"
    );
}

/// A budget a text that goes round spends at once.
const SMALL: u64 = 100_000;

/// Assert that the certifier refuses `text` for its budget, a small one, and takes `ends`.
fn assert_spends_its_budget(text: &str, ends: &str) {
    compiled_within(SMALL, &read(ends), None).expect("the control is taken on the small budget");
    let Err(refused) = compiled_within(SMALL, &read(text), None) else {
        panic!("a value without an end is read to no answer");
    };
    assert!(
        matches!(&refused, Unmade::Certifier(verdict) if matches!(verdict.error, Error::Reduce(ReduceError::Exhausted { .. }))),
        "{refused:?}"
    );
}

/// A variable solved to a constructor over itself is a value with no end: `b` is two `node`s over `/lib/un(/lib/l(1))`, which is `b`, since the arm reads `/lib/l(1)` as `node(b)`. An equation of it with another such is read a pair of parts at a time, each pair once, so the reading ends where it comes round, and the certifier takes the text on a small budget: no value reaches the arm, which answers a number. One that answers a `/lib/T` is refused for that.
#[test]
fn a_value_that_holds_itself_is_taken_on_a_small_budget() {
    let taken = |right: &str, answer: &str| {
        let text = fill!(
            r#"induct /lib/T: pub Type
| leaf()
| node(t: #{node = InductType} /lib/T())
end
#{rec = /lib/l, inhabitant = () => (n: #NatType) => #{node = Variant} /lib/T/leaf()}
def /lib/l: (n: #NatType) -> #{node = InductType} /lib/T() =
    (n: #NatType) => #{goal = #{node = InductType} /lib/T()} match n | 0 => #{node = Variant} /lib/T/leaf() | k + 1 => /lib/l(#NatAdd(k, 1)) end;
def /lib/un: (t: #{node = InductType} /lib/T()) -> #{node = InductType} /lib/T() =
    (t: #{node = InductType} /lib/T()) => #{goal = #{node = InductType} /lib/T(), cases = {family = /lib/T}} match t | leaf() => #{node = Variant} /lib/T/leaf() | node(u) => u end;
induct /lib/Is: (a: #{node = InductType} /lib/T(), b: #{node = InductType} /lib/T()) -> pub Type
| is(x: #{node = InductType} /lib/T()): (x, x)
end
def /lib/f: (e: (b: #{node = InductType} /lib/T()) -> #{node = InductType} /lib/Is()(b, #{node = Variant} /lib/T/node(#{node = Variant} /lib/T/node(/lib/un(/lib/l(1))))), h: (b: #{node = InductType} /lib/T()) -> #{node = InductType} /lib/Is()(b, ${right})) -> #NatType =
    (e: (b: #{node = InductType} /lib/T()) -> #{node = InductType} /lib/Is()(b, #{node = Variant} /lib/T/node(#{node = Variant} /lib/T/node(/lib/un(/lib/l(1))))), h: (b: #{node = InductType} /lib/T()) -> #{node = InductType} /lib/Is()(b, ${right})) =>
        #{goal = #NatType, cases = {family = /lib/T}} match /lib/l(1)
        | leaf() => 0
        | node(b) => #{goal = #NatType, cases = {family = /lib/Is}} match e(b)
            | is(x) => #{goal = #NatType, cases = {family = /lib/Is}} match h(b) | is(y) => ${answer} end
            end
        end;
"#,
            right,
            answer
        );

        compiled_within(SMALL, &read(&text), None)
    };

    for right in ["#{node = Variant} /lib/T/node(b)", "b"] {
        taken(right, "0").expect("a value without an end is taken on the small budget");
        let Err(refused) = taken(right, "b") else {
            panic!("an arm that answers no number is taken");
        };
        assert!(
            matches!(&refused, Unmade::Certifier(verdict) if matches!(verdict.error, Error::Mismatch { .. })),
            "{refused:?}"
        );
    }
}

/// Two values without an end that go round at two lengths make as many pairs as the lengths multiplied, and a judge may remember what it reads of each. A pair is charged as it is read, so the certifier says that its budget is spent at three hundred beside three hundred and one, and takes two of three hundred on the small budget.
#[test]
fn two_circles_of_two_lengths_are_read_within_the_budget() {
    let text = |second: &str| {
        fill!(
            r#"induct /lib/T: pub Type
| leaf()
| node(t: #{node = InductType} /lib/T())
end
#{rec = /lib/l, inhabitant = () => (n: #NatType) => #{node = Variant} /lib/T/leaf()}
def /lib/l: (n: #NatType) -> #{node = InductType} /lib/T() =
    (n: #NatType) => #{goal = #{node = InductType} /lib/T()} match n | 0 => #{node = Variant} /lib/T/leaf() | k + 1 => /lib/l(#NatAdd(k, 1)) end;
def /lib/un: (t: #{node = InductType} /lib/T()) -> #{node = InductType} /lib/T() =
    (t: #{node = InductType} /lib/T()) => #{goal = #{node = InductType} /lib/T(), cases = {family = /lib/T}} match t | leaf() => #{node = Variant} /lib/T/leaf() | node(u) => u end;
induct /lib/Is: (a: #{node = InductType} /lib/T(), b: #{node = InductType} /lib/T()) -> pub Type
| is(x: #{node = InductType} /lib/T()): (x, x)
end
def /lib/n10: (t: #{node = InductType} /lib/T()) -> #{node = InductType} /lib/T() = (t: #{node = InductType} /lib/T()) => #{node = Variant} /lib/T/node(#{node = Variant} /lib/T/node(#{node = Variant} /lib/T/node(#{node = Variant} /lib/T/node(#{node = Variant} /lib/T/node(#{node = Variant} /lib/T/node(#{node = Variant} /lib/T/node(#{node = Variant} /lib/T/node(#{node = Variant} /lib/T/node(#{node = Variant} /lib/T/node(t))))))))));
def /lib/n100: (t: #{node = InductType} /lib/T()) -> #{node = InductType} /lib/T() = (t: #{node = InductType} /lib/T()) => /lib/n10(/lib/n10(/lib/n10(/lib/n10(/lib/n10(/lib/n10(/lib/n10(/lib/n10(/lib/n10(/lib/n10(t))))))))));
def /lib/f: (e: (b: #{node = InductType} /lib/T()) -> #{node = InductType} /lib/Is()(b, /lib/n100(/lib/n100(/lib/n100(/lib/un(/lib/l(1)))))), d: (c: #{node = InductType} /lib/T()) -> #{node = InductType} /lib/Is()(c, ${second}), h: (b: #{node = InductType} /lib/T(), c: #{node = InductType} /lib/T()) -> #{node = InductType} /lib/Is()(b, c)) -> #NatType =
    (e: (b: #{node = InductType} /lib/T()) -> #{node = InductType} /lib/Is()(b, /lib/n100(/lib/n100(/lib/n100(/lib/un(/lib/l(1)))))), d: (c: #{node = InductType} /lib/T()) -> #{node = InductType} /lib/Is()(c, ${second}), h: (b: #{node = InductType} /lib/T(), c: #{node = InductType} /lib/T()) -> #{node = InductType} /lib/Is()(b, c)) =>
        #{goal = #NatType, cases = {family = /lib/T}} match /lib/l(1)
        | leaf() => 0
        | node(b) => #{goal = #NatType, cases = {family = /lib/T}} match /lib/l(2)
            | leaf() => 0
            | node(c) => #{goal = #NatType, cases = {family = /lib/Is}} match e(b)
                | is(x) => #{goal = #NatType, cases = {family = /lib/Is}} match d(c)
                    | is(y) => #{goal = #NatType, cases = {family = /lib/Is}} match h(b, c) | is(z) => 0 end
                    end
                end
            end
        end;
"#,
            second
        )
    };
    let alike = "/lib/n100(/lib/n100(/lib/n100(/lib/un(/lib/l(2)))))";

    assert_spends_its_budget(
        &text(&fill!("#{node = Variant} /lib/T/node(${alike})", alike)),
        &text(alike),
    );
}

/// A proposition solved to the functions into itself is a type with no end, and a solution is held to its variable's type one function type after another: `/lib/El(/lib/l(1))` is `A`, which `e(A)` says is `(Nat) -> /lib/El(/lib/l(1))`. Each level is charged as one that stands while the next is read, so the certifier says that its budget is spent before its memory is.
#[test]
fn a_type_that_is_its_own_answer_is_gone_under_within_the_budget() {
    let text = |right: &str| {
        fill!(
            r#"induct /lib/Yes: pub Prop
| yes()
end
induct /lib/Code: pub #{level = 1} Type
| none()
| code(A: Prop)
end
#{rec = /lib/l, inhabitant = () => (n: #NatType) => #{node = Variant} /lib/Code/none()}
def /lib/l: (n: #NatType) -> #{node = InductType} /lib/Code() =
    (n: #NatType) => #{goal = #{node = InductType} /lib/Code()} match n | 0 => #{node = Variant} /lib/Code/none() | k + 1 => /lib/l(#NatAdd(k, 1)) end;
def /lib/El: (c: #{node = InductType} /lib/Code()) -> Prop =
    (c: #{node = InductType} /lib/Code()) => #{goal = Prop, cases = {family = /lib/Code}} match c | none() => #{node = InductType} /lib/Yes() | code(A) => A end;
induct /lib/Both: (A: Prop, B: Prop) -> pub #{level = 1} Type
| both(X: Prop): (X, X)
end
induct /lib/At(A: Prop): (x: A, y: A) -> pub Type
| at(z: A): (z, z)
end
def /lib/f: (v: /lib/El(/lib/l(1)), w: /lib/El(/lib/l(1)), e: (A: Prop) -> #{node = InductType} /lib/Both()(A, ${right}), h: #{node = InductType} /lib/At(/lib/El(/lib/l(1)))(v, w)) -> #NatType =
    (v: /lib/El(/lib/l(1)), w: /lib/El(/lib/l(1)), e: (A: Prop) -> #{node = InductType} /lib/Both()(A, ${right}), h: #{node = InductType} /lib/At(/lib/El(/lib/l(1)))(v, w)) =>
        #{goal = #NatType, cases = {family = /lib/Code}} match /lib/l(1)
        | none() => 0
        | code(A) => #{goal = #NatType, cases = {family = /lib/Both}} match e(A)
            | both(X) => #{goal = #NatType, cases = {family = /lib/At}} match h | at(z) => 0 end
            end
        end;
"#,
            right
        )
    };

    assert_spends_its_budget(
        &text("(n: #NatType) -> /lib/El(/lib/l(1))"),
        &text("#{node = InductType} /lib/Yes()"),
    );
}

/// A solution an arm finds may lead back to its own variable through a call the arm answers, which shares no name with what the variable was solved to: `b` is `/lib/pick(m, /lib/g(1)).0`, which at `m = 0` comes to the number under `/lib/g(1)`, `b` itself. The certifier follows each solution once, so it takes the text, and takes it where nothing reads `b` again.
#[test]
fn a_solution_that_leads_back_to_its_own_variable_is_followed_once() {
    let text = |last: &str| {
        fill!(
            r#"#{rec = /lib/g, inhabitant = () => (n: #NatType) => 0}
def /lib/g: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | k + 1 => /lib/g(#NatAdd(k, 1)) end;
def /lib/pred: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | k + 1 => k end;
def /lib/pick: (m: #NatType, n: #NatType) -> {a: #NatType, b: #NatType} =
    (m: #NatType, n: #NatType) => #{goal = {a: #NatType, b: #NatType}} match m | 0 => (/lib/pred(n), 0) | k + 1 => (0, 0) end;
induct /lib/Same: (a: #NatType, b: #NatType, c: #NatType, d: #NatType, e: #NatType, f: #NatType) -> pub Type
| same(x: #NatType, y: #NatType, z: #NatType): (x, x, y, y, z, z)
end
def /lib/f: (m: #NatType, c: #NatType, e: (b: #NatType) -> #{node = InductType} /lib/Same()(b, /lib/pick(m, /lib/g(1)).0, m, 0, c, ${last})) -> #NatType =
    (m: #NatType, c: #NatType, e: (b: #NatType) -> #{node = InductType} /lib/Same()(b, /lib/pick(m, /lib/g(1)).0, m, 0, c, ${last})) =>
        #{goal = #NatType} match /lib/g(1)
        | 0 => 0
        | b + 1 => #{goal = #NatType, cases = {family = /lib/Same}} match e(b) | same(x, y, z) => 0 end
        end;
"#,
            last
        )
    };

    compiled(&text("c"), None).expect("nothing reads the solved variable again");
    compiled(&text("b"), None)
        .expect("the solved variable is read as itself where it is met again");
}
