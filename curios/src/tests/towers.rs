//! What a tower costs to compile.
//!
//! A tower is a chain of `let`s in which each line names the line before it twice: `n` lines are a graph of `n` nodes whose tree has `2ⁿ`. A stage that walks the graph pays a line for a line; one that walks it once per path doubles with every line, and at sixty lines does not answer. Every tower here is an ordinary program that reduces nothing, so what it costs is what the stages other than reduction cost — the half of `documentation/design/soundness/a-reduction-step-costs-what-it-builds.md`'s premise a budget cannot hold, and the subject of `documentation/design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md`.
//!
//! A shape that compiles at sixty lines is a fixture here; the bench's `tower_measurements` (`xbench/src/measurements/towers.rs`) counts what every shape costs each checker at two heights. What a tower's type costs to *show* is held here too: its print is its tree, and both a rung and a report end.

use {
    crate::test_support::*,
    curios_pipeline::Judging,
    curios_pipeline::compile_with_prelude,
    curios_surface::{Entrypoint, RootSource},
};

/// Whether `source` compiles, with what it is refused for where it does not.
fn compiles(source: &str) -> Result<(), String> {
    let entrypoint = source.parse::<Entrypoint>().expect("a tower parses");

    compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    )
    .map(|_| ())
    .map_err(|error| error.to_string())
}

/// The chain every tower is read against: sixty lines each naming the one before it once, in a function's body and in a recursive member's.
#[test]
fn a_sixty_line_chain_compiles() {
    for stands in [Stands::Function, Stands::Member] {
        assert_eq!(compiles(&tower(Shape::Chain(stands), 60)), Ok(()));
    }
}

/// The towers both checkers walk in their size, at sixty lines: calls, pairs over a closed type and over a parameter's, lists, arms on a variable and arms on an expression in a function's body and in a recursive member's, lines that each call their member, pairs handed to their member, both aliases, a structure's field type, the two towers claimed equal, and the two chains of calls built apart.
#[test]
fn a_sixty_line_tower_compiles() {
    for shape in [
        Shape::Calls(Stands::Function),
        Shape::Calls(Stands::Member),
        Shape::Pairs(Stands::Function),
        Shape::Pairs(Stands::Member),
        Shape::Open(Stands::Function),
        Shape::Open(Stands::Member),
        Shape::Lists(Stands::Function),
        Shape::Lists(Stands::Member),
        Shape::Arms(Stands::Function),
        Shape::Arms(Stands::Member),
        Shape::Guards(Stands::Function),
        Shape::Guards(Stands::Member),
        Shape::Recursions,
        Shape::Handed,
        Shape::Aliases,
        Shape::Arrows,
        Shape::Fields,
        Shape::TwoTowers,
        Shape::Apart,
    ] {
        assert_eq!(compiles(&tower(shape, 60)), Ok(()));
    }
}

/// A tower of bounded lines compiles at sixty lines: each line names the one before three times, and the proof bounding the last is checked by folding comparisons over the whole tower, each side read for what it is at least and what bounds it, while the certifier remembers each line's reduct.
#[test]
fn a_sixty_line_bounded_tower_compiles() {
    assert_eq!(compiles(&tower(Shape::Bounded, 60)), Ok(()));
}

/// The length of a byte string and of a list that each hold the line before them twice is read in the lines' own number: `65 · 2⁶⁰` generators, more than a machine word counts, off sixty-one lines. The control claims one more.
#[test]
fn a_sixty_line_doubled_value_is_measured() {
    let run = |written: &str| vec![written; 65].join(", ");
    let tower = |type_: &str, first: String, line: fn(usize) -> String, length: u128| {
        let mut source =
            format!("use /std/{{Bytes, Eq, List, Nat}}\n\npub def b0: {type_} = {first};\n");
        for below in 0..60 {
            source.push_str(&format!(
                "pub def b{}: {type_} = {};\n",
                below + 1,
                line(below)
            ));
        }
        let subject = type_.split('(').next().expect("a type has a head");
        source.push_str(&format!(
            "def counted: Eq()({subject}/length(b60), {length}) = Eq/refl();\n\n/std/print(\"ok\")\n"
        ));
        source
    };
    let bytes = |length| {
        tower(
            "Bytes",
            format!("0x[{}]", run("0x07")),
            |below| format!("0x[..b{below}, ..b{below}]"),
            length,
        )
    };
    let list = |length| {
        tower(
            "List(Nat)",
            format!("[{}]", run("7")),
            |below| format!("[..b{below}, ..b{below}]"),
            length,
        )
    };

    assert_eq!(compiles(&bytes(65 << 60)), Ok(()));
    assert_eq!(compiles(&list(65 << 60)), Ok(()));
    let refusal = compiles(&bytes((65 << 60) + 1)).unwrap_err();
    assert!(
        refusal.contains("`74939897799445053440` and `74939897799445053441` differ"),
        "{refusal}"
    );
}

/// Two values that each hold the line before them twice, sixty lines built apart, are compared in the lines' own number: by `Bytes/eql`, and by conversion where only their last bytes part them.
#[test]
fn a_sixty_line_doubled_value_is_compared() {
    let program = |claim: &str| {
        let run = vec!["0x07"; 65].join(", ");
        let mut source = String::from("use /std/{Bytes, Eq}\n\n");
        for name in ["b", "c"] {
            source.push_str(&format!("pub def {name}0: Bytes = 0x[{run}];\n"));
            for below in 0..60 {
                source.push_str(&format!(
                    "pub def {name}{}: Bytes = 0x[..{name}{below}, ..{name}{below}];\n",
                    below + 1
                ));
            }
        }
        source.push_str(&format!("{claim}\n\n/std/print(\"ok\")\n"));
        compiles(&source)
    };

    assert_eq!(
        program("def same: Eq()(Bytes/eql(b60, c60), true) = Eq/refl();"),
        Ok(())
    );
    for (claim, told) in [
        (
            "def same: Eq()(Bytes/eql(b60, c59), true) = Eq/refl();",
            "`false` and `true` differ",
        ),
        (
            "def same: Eq()(0x[..b60, 0x01], 0x[..c60, 0x02]) = Eq/refl();",
            "`0x[..b60, 0x1]` and `0x[..c60, 0x2]` differ",
        ),
    ] {
        let refusal = program(claim).unwrap_err();
        assert!(refusal.contains(told), "{refusal}");
    }
}

/// `a0` to `a${lines}`, each line holding the one before it twice over a run of sixty-five bytes, and `claim` after them, under a budget far below the default one.
fn doubled_bytes(lines: usize, claim: &str) -> Result<(), String> {
    let run = vec!["0x07"; 65].join(", ");
    let mut source = format!("use /std/{{Bytes, Eq, Nat}}\n\ndef a0: Bytes = 0x[{run}];\n");
    for below in 0..lines {
        source.push_str(&format!(
            "def a{}: Bytes = 0x[..a{below}, ..a{below}];\n",
            below + 1
        ));
    }
    source.push_str(&format!("{claim}\n\n/std/print(\"ok\")\n"));

    typecheck_within(1_000_000, &source)
}

/// A byte moved from one end of a doubled value to the other leaves no part the two hold at one place, so they are read generator by generator, by conversion and by `Bytes/eql` alike: at ten lines they are one, and at sixty, more than any budget reads, the claim is refused for its budget and never as two values apart.
#[test]
fn a_byte_moved_past_a_sixty_line_doubled_value_is_refused_for_its_budget() {
    let claims = |last: usize| {
        let (left, right) = (
            format!("0x[0x07, ..a{last}]"),
            format!("0x[..a{last}, 0x07]"),
        );
        [
            format!("def moved: Eq()({left}, {right}) = Eq/refl();"),
            format!("def moved: Eq()(Bytes/eql({left}, {right}), true) = Eq/refl();"),
        ]
    };

    for claim in claims(10) {
        assert_eq!(doubled_bytes(10, &claim), Ok(()));
    }
    for claim in claims(60) {
        let refusal = doubled_bytes(60, &claim).expect_err("no budget reads sixty lines");
        assert!(refusal.contains("budget spent"), "{refusal}");
    }
}

/// A literal is cut against a doubled value by a length counted a line at a time, so one byte against sixty lines beside an open value, whichever of the two stands first, is refused as two values apart, and no budget is spent on it.
#[test]
fn a_literal_is_told_apart_from_a_sixty_line_doubled_value() {
    for doubled in ["0x[..x, ..a60]", "0x[..a60, ..x]"] {
        let refusal = doubled_bytes(
            60,
            &format!("def take(@x: Bytes, _e: Eq()({doubled}, 0x[0x07])) -> Nat => 0;\nlet taken = take(Eq/refl());"),
        )
        .expect_err("one byte is no doubled value");

        assert!(
            refusal.contains("type mismatch") && !refusal.contains("budget spent"),
            "{doubled}: {refusal}"
        );
    }
}

/// Inversion takes two doubled lists apart an element at a time and pays for each: a match whose case is met only by comparing them is checked at six lines, and refused for its budget at sixty.
#[test]
fn a_match_at_a_sixty_line_doubled_list_is_refused_for_its_budget() {
    let program = |lines: usize| {
        let mut source =
            String::from("use /std/{List, Nat}\n\ndef l0(v: Nat) -> List(Nat) => [v];\n");
        for below in 0..lines {
            source.push_str(&format!(
                "def l{}(v: Nat) -> List(Nat) => [..l{below}(v), ..l{below}(v)];\n",
                below + 1
            ));
        }
        source.push_str(&format!(
            "induct At: (l: List(Nat)) -> Type\n| at(g: (Nat) -> Nat, y: Nat): (l{lines}(g(y)))\nend\npub def f(h: (Nat) -> Nat, x: Nat, e: At(l{lines}(h(x)))) -> Nat => match e | at(g, y) => 0 end;\n\n/std/print(\"ok\")\n"
        ));

        typecheck_within(200_000, &source)
    };

    assert_eq!(program(6), Ok(()));
    let refusal = program(60).expect_err("no budget reads sixty lines");
    assert!(refusal.contains("budget spent"), "{refusal}");
}

/// A fold over a list that holds the line before it twice, sixty lines, has a step for each element, and is refused for its budget before they are gathered.
#[test]
fn a_fold_over_a_sixty_line_doubled_list_is_refused_for_its_budget() {
    let run = vec!["7"; 65].join(", ");
    let mut source = format!("use /std/{{Eq, List, Nat}}\n\npub def l0: List(Nat) = [{run}];\n");
    for below in 0..60 {
        source.push_str(&format!(
            "pub def l{}: List(Nat) = [..l{below}, ..l{below}];\n",
            below + 1
        ));
    }
    source.push_str("def folded: Eq()(List/fold(l60, 0, (_: Nat, n: Nat) => n), 0) = Eq/refl();\n\n/std/print(\"ok\")\n");

    let refusal = compiles(&source).expect_err("a fold takes a step an element");
    assert!(refusal.contains("budget spent"), "{refusal}");
}

/// A closed call whose value shares its parts is compiled in its size. The optimizer asks of each value that it would write out whether a description stands in it, and a tree of sixty-four levels that each hold the one below twice has 2⁶⁴ paths to ask along and sixty-four parts: built by a recursion and matched once, built so and handed to a recursion beside a value the program reads as it runs, which each stage past the optimizer then holds, and written a line a level and handed on alike.
#[test]
fn a_closed_value_of_shared_parts_compiles_in_its_size() {
    let tree = "use /std/{Nat, List, Io, Proc, print}
        induct Tree: pub Type | leaf() | node(left: Tree, right: Tree) end
        def first(tree: Tree) -> Nat => match tree | leaf() => 0 | node(_, _) => 1 end;
        def tower(n: Nat) -> Tree =>
            match n | 0 => Tree/leaf() | k + 1 => let below = tower(k); Tree/node(below, below) end;
        def walk(tree: Tree, n: Nat) -> Nat =>
            match n | 0 => first(tree) | m + 1 => walk(tree, m) end;";

    let built = format!(
        "{tree}
        print(Nat/to_str(first(tower(64))))"
    );
    assert_eq!(run(&built), b"1");

    let handed = format!(
        "{tree}
        def entry() -> Io({{}}) =>
            let arguments = Proc/args()!;
            print(Nat/to_str(walk(tower(64), List/length(arguments))));
        entry()"
    );
    assert_eq!(run(&handed), b"1");

    let mut written = format!(
        "{tree}
        def entry() -> Io({{}}) =>
            let arguments = Proc/args()!;
            let tree0 = Tree/leaf();\n"
    );
    for level in 1..=64 {
        let below = level - 1;
        written.push_str(&format!(
            "            let tree{level} = Tree/node(tree{below}, tree{below});\n"
        ));
    }
    written.push_str(
        "            print(Nat/to_str(walk(tree64, List/length(arguments))));\n        entry()",
    );
    assert_eq!(run(&written), b"1");
}

/// A tower in a callback of the action a `!` runs compiles at sixty lines: the action is elaborated ahead of the `bind` it is handed to, which reads its type and not the block again, whose lines hold types that double.
#[test]
fn a_sixty_line_tower_in_an_action_compiles() {
    let mut source = String::from(
        "use /std/{Io, Nat, print}\n\ndef run(@A: Type, body: () -> Io(A)) -> Io(A) => body();\ndef go() -> Io({}) =>\n    let n = run(() =>\n",
    );
    chain(&mut source, "        ", "x", 60, "(1, 1)", |before| {
        format!("({before}, {before})")
    });
    source.push_str("        Io/pure(1))!;\n    print(Nat/to_str(n));\n\ngo()\n");

    assert_eq!(compiles(&source), Ok(()));
}

/// A tower of hidden values runs at sixty calls: each call's `@s` holds the one before it twice and is kept, erasure binds each value once, and the last is handed to a loop whose length is known at run time alone, so every stage to the running module holds it.
#[test]
fn a_sixty_call_tower_of_hidden_values_runs() {
    let mut source = String::from(
        "use /std/{Nat, List, Io, Proc, print}\n\ninduct Shape: pub Type\n| tip()\n| fork(Shape, Shape)\nend\nstruct On(s: Shape): pub Type { it: Nat }\ndef seed: On(Shape/tip()) = On { it = 1 };\ndef twice(@s: Shape, x: On(s)) -> On(Shape/fork(s, s)) => On { it = x.it };\ndef top(s: Shape) -> Nat => match s | tip() => 1 | fork(_, _) => 2 end;\ndef walk(s: Shape, n: Nat) -> Nat => match n | 0 => top(s) | m + 1 => walk(s, m) end;\ndef held(@s: Shape, x: On(s), n: Nat) -> Nat => walk(s, n);\ndef entry() -> Io({}) =>\n    let arguments = Proc/args()!;\n",
    );
    chain(&mut source, "    ", "x", 60, "seed", |before| {
        format!("twice({before})")
    });
    source.push_str("    print(Nat/to_str(held(x60, List/length(arguments))));\n\nentry()\n");

    assert_eq!(run(&source), b"2");
}

/// A tower's `core-elab` rung prints. The type each `let` was elaborated at is a graph the rung prints as its tree — sixty lines of pairs are a type of 2⁶⁰ leaves — and a print bounded by its term's graph shows its beginning and elides the rest.
#[test]
fn a_towers_elaborated_rung_prints() {
    let printed = core_elab(&tower(Shape::Pairs(Stands::Function), 60));

    assert!(printed.contains('…'));
}

/// A mismatch over a tower reports: the type a sixty-line tower of pairs has is shown elided, where its print whole is one no report survives writing.
#[test]
fn a_mismatch_over_a_tower_reports() {
    let mut source = String::from("use /std/{Nat}\n\ndef tower(n: Nat) -> Nat =>\n");
    chain(&mut source, "    ", "x", 60, "(n, n)", |before| {
        format!("({before}, {before})")
    });
    source.push_str("    x60;\n\n/std/print(\"ok\\n\")\n");

    let report = compiles(&source).expect_err("a pair is no `Nat`");

    assert!(report.contains('…'), "{report}");
}
