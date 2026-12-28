//! A recursion found over a baseline is the one a whole compile finds: an edit that makes one, breaks it, adds a member to it or takes one from it answers as the whole compile of the edited text does, and one that touches no member keeps it.

use {
    super::test_support::*,
    crate::test_support::*,
    curios_common::fill,
    curios_core::{Item, RecMemberScopes},
    curios_unit::Unit,
    std::ptr,
};

/// Compile each of `texts` over each that compiles, and hold every answer to the whole compile's: the same definitions stored alike, or the same refusal.
fn answers_alike_over_each_other(texts: &[(&str, String)]) {
    let whole = texts
        .iter()
        .map(|(version, text)| (*version, text, compile_modules(&mounted("lib", text))))
        .collect::<Vec<_>>();

    for (from, _, baseline) in &whole {
        let Ok(baseline) = baseline else {
            continue;
        };
        for (to, text, expected) in &whole {
            match (expected, recompile_over(text, baseline)) {
                (Ok(expected), Ok(answered)) => {
                    assert_declarations_agree(expected.core(), answered.core());
                    assert_stored_alike(expected, &answered);
                }
                (Err(expected), Err(answered)) => {
                    assert_eq!(*expected, answered, "`{to}` over `{from}`");
                }
                (expected, answered) => panic!(
                    "`{to}` over `{from}`: the whole compile answers {:?}, and the recompile {:?}",
                    expected.as_ref().err(),
                    answered.err()
                ),
            }
        }
    }
}

/// `even`, `odd` and `third`, each returning what is given where its argument is a successor `p + 1`, beside a reader of `even`.
fn three(even: &str, odd: &str, third: &str) -> String {
    fill!(
        "use /std/{Nat, Bool}

pub def outside(n: Nat) -> Bool => even(n);

pub def even(n: Nat) -> Bool => match n | 0 => true | p + 1 => ${even} end;

pub def odd(n: Nat) -> Bool => match n | 0 => false | p + 1 => ${odd} end;

pub def third(n: Nat) -> Bool => match n | 0 => false | p + 1 => ${third} end;
",
        even,
        odd,
        third
    )
}

/// `text` with its declarations, each a paragraph, in the opposite order.
fn turned(text: &str) -> String {
    let (imports, declared) = text
        .split_once("\n\n")
        .expect("a text opens on its imports");
    let mut paragraphs = declared.trim_end().split("\n\n").collect::<Vec<_>>();
    paragraphs.reverse();

    fill!(
        "${imports}\n\n${declared}\n",
        imports,
        declared = paragraphs.join("\n\n")
    )
}

#[test]
fn definitions_whose_calls_an_edit_changes_answer_as_the_whole_compile_does() {
    let pair = three("odd(p)", "even(p)", "true");

    answers_alike_over_each_other(&[
        ("apart", three("p == p", "p == p", "p == p")),
        ("a chain", three("odd(p)", "third(p)", "p == p")),
        ("a pair turned", turned(&pair)),
        ("a pair", pair),
        ("another pair", three("p == p", "third(p)", "odd(p)")),
        ("all three", three("odd(p)", "third(p)", "even(p)")),
        ("each its own", three("even(p)", "odd(p)", "third(p)")),
        (
            "a member refused",
            three("odd(p)", "even(p) && 4", "even(p)"),
        ),
    ]);
}

#[test]
fn types_whose_cases_an_edit_changes_answer_as_the_whole_compile_does() {
    let two = |tree: &str, forest: &str| {
        fill!(
            "use /std/{Nat}

pub def holds(t: Tree) -> Nat => 1;

pub induct Tree: pub Type | leaf() | node(${tree}) end

pub induct Forest: pub Type | none() | more(${forest}) end
",
            tree,
            forest
        )
    };
    let pair = two("Forest", "Tree, Forest");

    answers_alike_over_each_other(&[
        ("apart", two("Nat", "Nat")),
        ("a chain", two("Forest", "Nat")),
        ("a pair turned", turned(&pair)),
        ("a pair", pair),
        ("each its own", two("Tree", "Forest")),
    ]);
}

/// A definition and the witness it reads through an operator become one recursion, and stop being one, as the definition is written to add by name and through the witness.
#[test]
fn a_definition_and_the_witness_it_reads_answer_as_the_whole_compile_does() {
    let num = |step: &str, method: &str| {
        fill!(
            "use /std/ops/{Add}

pub induct Num: pub Type | zero() | succ(Num) end

pub def two: Num = Num/succ(Num/zero()) + Num/succ(Num/zero());

pub def add(a: Num, b: Num) -> Num => match a | zero() => b | succ(n) => ${step} end;

satisfy Add(Num) { ${method} }
",
            step,
            method
        )
    };
    let through = num("Num/succ(n + b)", "add = add");

    answers_alike_over_each_other(&[
        ("by name", num("Num/succ(add(n, b))", "add = add")),
        ("through the witness, turned", turned(&through)),
        ("through the witness", through),
        ("apart", num("b", "add(a, b) => a")),
    ]);
}

/// The recursion `unit` holds the pair of `three` as, by where its first member lies.
fn pair_of(unit: &Unit) -> *const RecMemberScopes {
    unit.core()
        .items
        .iter()
        .find_map(|item| match item {
            Item::Rec(rec) if rec.exports().len() == 2 => {
                rec.group().iter().next().map(ptr::from_ref)
            }
            _ => None,
        })
        .expect("the unit holds the pair as one recursion")
}

/// A sibling renamed is another recursion to whoever reads the member beside it, though its own text names no sibling: `measured` reads `T` alone, and what `T` answers names the sibling.
#[test]
fn a_renamed_sibling_reaches_what_reads_the_member_beside_it() {
    let text = |sibling: &str| {
        fill!(
            "use /std/{Nat, List}

pub def T(n: Nat) -> Type => match n | 0 => Nat | k + 1 => List(${sibling}(k)) end;

pub def ${sibling}(n: Nat) -> Type => match n | 0 => Nat | k + 1 => List(T(k)) end;

pub def measured(n: Nat, x: T(n + 1)) -> Nat => List/length(x);
",
            sibling
        )
    };

    answers_alike_over_each_other(&[("U", text("U")), ("V", text("V"))]);
}

/// An edit beside a recursion keeps the item the baseline holds, and one inside it makes the item again.
#[test]
fn an_edit_beside_a_recursion_keeps_it() {
    let baseline = unit_of(&three("odd(p)", "even(p)", "true"));

    let beside = recompile_over(&three("odd(p)", "even(p)", "false"), &baseline).unwrap();
    let inside = recompile_over(&three("odd(p)", "even(p) && true", "true"), &baseline).unwrap();

    assert_eq!(pair_of(&baseline), pair_of(&beside));
    assert_ne!(pair_of(&baseline), pair_of(&inside));
}

/// A refusal in a declaration an edit reaches says why a recursion the baseline keeps is not shown to end, each call that goes round it placed where the edited text writes it, as the whole compile says it: over a baseline in hand and over one restored from what a store holds of it, and where the edit moved the recursion down its text.
#[test]
fn a_kept_recursion_is_told_with_the_calls_that_go_round_it() {
    let text = |above: &str, value: &str| {
        fill!(
            "use /std/{Nat, Eq}

${above}pub def g(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => g(k + 1) end;

pub def used() -> Eq()(g(${value}), g(0)) => Eq/refl();
",
            above,
            value,
        )
    };
    let baseline = unit_of(&text("", "0"));

    for (above, line) in [("", "; 3:"), ("pub def other: Nat = 1;\n\n", "; 5:")] {
        let edited = text(above, "1");
        let Err(whole) = compile_modules(&mounted("lib", &edited)) else {
            panic!("`g` at two numbers is not one term");
        };
        let call = whole
            .lines()
            .find(|line| line.contains("`g` calls `g` here"))
            .unwrap_or_else(|| panic!("the call that goes round `g` is told: {whole}"));

        assert!(call.contains(line), "{whole}");
        for baseline in [&baseline, &restored(&baseline)] {
            assert_eq!(
                Some(&whole),
                recompile_over(&edited, baseline).err().as_ref()
            );
        }
    }
}

/// A recursion of a unit in scope is told of with no reason, its calls being written in a text its reader does not have.
#[test]
fn a_recursion_of_a_unit_in_scope_is_told_with_no_reason() {
    let looping =
        "pub def g(n: /std/Nat) -> /std/Nat => match n | 0 => 0 | k + 1 => g(k + 1) end;\n";
    let unit = unit_of(looping);
    let checked = checked_after(
        "def _used: /std/Eq()(/lib/g(1), /lib/g(0)) = /std/Eq/refl();\n\n/std/Io/pure(())",
        &[&unit],
    );
    let Err(refused) = checked.verdict else {
        panic!("`g` at two numbers is not one term");
    };
    let report = String::from(refused);

    assert!(
        report.contains("`/lib/g` is not shown to end, so nothing unfolds it"),
        "{report}"
    );
    assert!(!report.contains("around the calls below"), "{report}");
}

/// A recursion not shown to end is attempted again with its second matches written otherwise, and the attempt that stands may never have read what decided that it does: with `pick` answering its first, `count` is not shown to end either way, and what stands is its first form, which reads no body of `pick`. An edit of that body is answered as the whole compile answers it.
#[test]
fn a_recursion_whose_attempts_an_edit_decides_answers_as_the_whole_compile_does() {
    let text = |answered: &str| {
        fill!(
            "use /std/{Nat, Option}

pub def outside(n: Nat) -> Nat => count(n);

pub def pick(a: Nat, b: Nat) -> Option(Nat) => ${answered};

pub def count(n: Nat) -> Nat =>
    match n | 0 => 0 | k + 1 => match pick(n, k) | none() => 0 | some(j) => count(j) + 1 end end;
",
            answered
        )
    };

    answers_alike_over_each_other(&[
        ("at the predecessor", text("Option/some(b)")),
        ("at the number itself", text("Option/some(a)")),
        ("at none", text("Option/none()")),
        (
            "at what nothing computes",
            text("match a < 3 | true => Option/some(b) | false => Option/none() end"),
        ),
    ]);
}
