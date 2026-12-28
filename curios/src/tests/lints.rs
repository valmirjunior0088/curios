//! A lint's way out is one to follow: each is written here beside the program it is told of, which is accepted without it told and prints what it printed. That is what makes a lint exact, as `documentation/design/tooling/a-lint-is-an-exact-finding-read-off-the-compilation.md` decides, so a way out a lint gains takes a row. The one lint of a package, `unused-dependency`, is followed where a package stands, in `tests/process/check.rs`.

use {
    crate::test_support::*,
    curios_common::fill,
    curios_module::RootSource,
    curios_pipeline::{EntryTail, Fold, Judging},
    curios_surface::Entrypoint,
};

/// A program told one lint, and the same program with its way out followed.
struct Row {
    /// What the lint says, each line after its first a way out or what leads to it.
    told: &'static str,
    /// The program, over the text the way out rewrites.
    program: fn(&str) -> String,
    before: &'static str,
    after: &'static str,
    /// What both print.
    prints: &'static str,
}

/// Every lint of the program `source`, which is accepted.
#[track_caller]
fn told(source: &str) -> Vec<String> {
    let entrypoint = source.parse::<Entrypoint>().expect("the program parses");
    let checked = Fold::new(&Judging::default(), &[], None)
        .check(
            &entrypoint,
            &RootSource::none(),
            EntryTail::Program,
            &mut |_| {},
            &mut |_| {},
        )
        .expect("the program lowers");
    if let Err(refused) = checked.verdict {
        panic!("{source}\n{refused}");
    }

    checked
        .entry
        .lints
        .iter()
        .map(|lint| lint.report(&[&checked.entry.anchors]).message())
        .collect()
}

/// `!` beside a deletion is no row: it is for an action its author meant to run, and does more.
#[test]
fn the_way_out_of_a_lint_leaves_a_program_that_does_the_same() {
    for row in ROWS {
        let before = (row.program)(row.before);
        let after = (row.program)(row.after);

        assert_eq!(told(&before), [row.told], "{before}");
        assert_eq!(told(&after), Vec::<String>::new(), "{after}");
        for source in [&before, &after] {
            assert_eq!(run(source), row.prints.as_bytes(), "{source}");
        }
    }
}

/// The ways out of all a program is told are taken together: a module deleted leaves an import of it naming nothing, so the import is told beside it, whoever reads it.
#[test]
fn the_ways_out_told_together_leave_a_program_that_does_the_same() {
    let inner = "mod inner {\n    pub def x(n: /std/Nat) -> /std/Nat => n;\n}\n\n";
    let print = "/std/print(\"1\")\n";

    for (before, after, count) in [
        (
            "use /inner/{x}\n\ndef spare(n: /std/Nat) -> /std/Nat => x(n);\n\n",
            "",
            3,
        ),
        (
            "mod face {\n    pub use /inner/{x}\n}\n\n",
            "mod face {}\n\n",
            2,
        ),
    ] {
        let before = [inner, before, print].concat();
        let after = [after, print].concat();
        let lints = told(&before);

        assert_eq!(lints.len(), count, "{lints:?}");
        assert!(
            lints.contains(&"unused import\n  `x` is never used\n  delete it".to_string()),
            "{lints:?}"
        );
        assert_eq!(told(&after), Vec::<String>::new(), "{after}");
        for source in [&before, &after] {
            assert_eq!(run(source), b"1", "{source}");
        }
    }
}

const ROWS: &[Row] = &[
    Row {
        told: "unused import\n  `Nat` is never used\n  delete it",
        program: |text| {
            fill!(
                r#"use /std/{${text}print}

print("1")
"#,
                text
            )
        },
        before: "Nat, ",
        after: "",
        prints: "1",
    },
    Row {
        told: "unused import\n  `/std/Nat/*` is never used\n  delete it",
        program: |text| {
            fill!(
                r#"${text}/std/print("1")
"#,
                text
            )
        },
        before: "use /std/Nat/*\n\n",
        after: "",
        prints: "1",
    },
    Row {
        told: "unused binder\n  `b` is never used\n  write `_` in its name's place",
        program: |text| {
            fill!(
                r#"use /std/{Nat, print}

def first(a: Nat, ${text}: Nat) -> Nat => a;

print(Nat/to_str(first(1, 2)))
"#,
                text
            )
        },
        before: "b",
        after: "_",
        prints: "1",
    },
    Row {
        told: "unused binder\n  `done` is never used\n  write `()` in its name's place",
        program: |text| {
            fill!(
                r#"use /std/{Nat, print}

def one(${text}: {}) -> Nat => 1;

print(Nat/to_str(one(())))
"#,
                text
            )
        },
        before: "done",
        after: "()",
        prints: "1",
    },
    Row {
        told: "unused binder\n  `y` is never used\n  leave the field out of the pattern",
        program: |text| {
            fill!(
                r#"use /std/{Nat, print}

struct Point: Type { x: Nat, y: Nat }

def first(p: Point) -> Nat =>
    let Point { x${text} } = p;
    x;

print(Nat/to_str(first(Point { x = 1, y = 2 })))
"#,
                text
            )
        },
        before: ", y",
        after: "",
        prints: "1",
    },
    Row {
        told: "unused let\n  `x` is never used, and its value runs no action\n  delete it",
        program: |text| {
            fill!(
                r#"use /std/{Nat, print}

def f(n: Nat) -> Nat =>
    ${text}n;

print(Nat/to_str(f(1)))
"#,
                text
            )
        },
        before: "let x = n + 1;\n    ",
        after: "",
        prints: "1",
    },
    Row {
        told: "unused let\n  nothing reads this `let`, and its value runs no action\n  delete it",
        program: |text| {
            fill!(
                r#"use /std/{Nat, print}

def f(n: Nat) -> Nat =>
    ${text}n;

print(Nat/to_str(f(1)))
"#,
                text
            )
        },
        before: "let (a, b) = (n, n);\n    ",
        after: "",
        prints: "1",
    },
    Row {
        told: "unused let\n  `said` is an action this program never runs\n  run it with `!`, or delete it",
        program: |text| {
            fill!(
                r#"use /std/{Io, print}

def f() -> Io({}) =>
    ${text}print("1");

f()
"#,
                text
            )
        },
        before: "let said = print(\"2\");\n    ",
        after: "",
        prints: "1",
    },
    Row {
        told: "unused let\n  nothing reads this `let`, and its value runs no action\n  delete it",
        program: |text| {
            fill!(
                r#"use /std/{Nat, print}

induct Held: Type | held(Nat) end

def number(h: Held) -> Nat => match h | held(n) => n end;

def f(h: Held) -> Nat =>
    let n = number(h);
    ${text};

print(Nat/to_str(f(Held/held(1))))
"#,
                text
            )
        },
        before: "let held(_) = h;\n    n",
        after: "n",
        prints: "1",
    },
    Row {
        told: "unit wildcard\n  this `_` binds `{}`\n  write `()`, which refuses a value that stops being `{}`",
        program: |text| {
            fill!(
                r#"use /std/{Io, print}

def f() -> Io({}) =>
    let ${text} = print("1")!;
    print("2");

f()
"#,
                text
            )
        },
        before: "_",
        after: "()",
        prints: "12",
    },
    Row {
        told: "unit wildcard\n  this `_` binds `{}`\n  write `()`, which refuses a value that stops being `{}`",
        program: |text| {
            fill!(
                r#"use /std/{Nat, print}

def one(${text}: {}) -> Nat => 1;

print(Nat/to_str(one(())))
"#,
                text
            )
        },
        before: "_",
        after: "()",
        prints: "1",
    },
    Row {
        told: "unit wildcard\n  this `_` binds `{}`\n  write `()`, which refuses a value that stops being `{}`",
        program: |text| {
            fill!(
                r#"use /std/{Nat, Result, Str, print}

def one(r: Result(Str, {})) -> Nat =>
    match r
    | success(${text}) => 1
    | failure(_) => 0
    end;

print(Nat/to_str(one(Result/success(()))))
"#,
                text
            )
        },
        before: "_",
        after: "()",
        prints: "1",
    },
    Row {
        told: "used wildcard\n  a proof the compiler wrote reads what this `_` binds\n  give it a name: `_` says that nothing reads it",
        program: |text| {
            fill!(
                r#"use /std/{Nat, print}
use /std/Bool/{Holds}

def halved(n: Nat, k: Nat, @${text}: Holds(0 < k)) -> Nat => n / k;

print(Nat/to_str(halved(4, 2)))
"#,
                text
            )
        },
        before: "_",
        after: "positive",
        prints: "2",
    },
    Row {
        told: "used wildcard\n  a proof the compiler wrote reads what this `_` binds\n  give it a name: `_` says that nothing reads it",
        program: |text| {
            fill!(
                r#"use /std/{Bytes, Nat, print, prove}
use /std/Bool/{Holds}

def _bounded(t: Bytes) -> Holds(Bytes/to_nat(t) < Nat/pow(256, Bytes/length(t))) =>
    let ${text} = Bytes/to_nat/below(t);
    prove();

print("1")
"#,
                text
            )
        },
        before: "_",
        after: "fits",
        prints: "1",
    },
    Row {
        told: "used wildcard\n  a proof the compiler wrote reads what this `_` binds\n  give it a name: `_` says that nothing reads it\n  each alternative of an arm binds the same names: bind it in every one, or write this one as an arm of its own",
        program: |text| {
            fill!(
                r#"use /std/{Nat, print}
use /std/Bool/{Holds}

induct Small(n: Nat): Type
| yes(below: Holds(n < 10))
| no()
end

def needs(n: Nat, @_: Holds(n < 10)) -> Nat => n;

def pick(n: Nat, s: Small(n)) -> Nat =>
    match (n, s)
    ${text}
    | _ => 0
    end;

print(Nat/to_str(pick(3, Small/no())))
"#,
                text
            )
        },
        before: "| (3, no()) | (_, yes(_)) => needs(n)",
        after: "| (3, no()) => needs(n)\n    | (_, yes(low)) => needs(n)",
        prints: "3",
    },
    Row {
        told: "unused declaration\n  `spare` is never used\n  delete it, make it `pub`, or name it `_spare` to keep it unused",
        program: |text| {
            fill!(
                r#"${text}/std/print("1")
"#,
                text
            )
        },
        before: "def spare: /std/Nat = 2;\n\n",
        after: "",
        prints: "1",
    },
    Row {
        told: "unused declaration\n  `spare` is never used\n  delete it, make it `pub`, or name it `_spare` to keep it unused",
        program: |text| {
            fill!(
                r#"def ${text}: /std/Nat = 2;

/std/print("1")
"#,
                text
            )
        },
        before: "spare",
        after: "_spare",
        prints: "1",
    },
    Row {
        told: "unused declaration\n  `spare` is never used\n  delete it, make it `pub`, or name it `_spare` to keep it unused",
        program: |text| {
            fill!(
                r#"${text} spare: /std/Nat = 2;

/std/print("1")
"#,
                text
            )
        },
        before: "def",
        after: "pub def",
        prints: "1",
    },
    Row {
        told: "unused declaration\n  `spare` is never used\n  delete it, or name it `_spare` to keep it unused",
        program: |text| {
            fill!(
                r#"use /std/{Nat, print}

mod inner {
    use /std/{Nat}

    pub def one: Nat = 1;
${text}}

print(Nat/to_str(inner/one))
"#,
                text
            )
        },
        before: "    def spare: Nat = 2;\n",
        after: "",
        prints: "1",
    },
    Row {
        told: "unused module\n  `inner` is never used\n  delete it or make it `pub`",
        program: |text| {
            fill!(
                r#"${text}/std/print("1")
"#,
                text
            )
        },
        before: "mod inner {\n    pub def spare: /std/Nat = 2;\n}\n\n",
        after: "",
        prints: "1",
    },
    Row {
        told: "unused module\n  `inner` is never used\n  delete it or make it `pub`",
        program: |text| {
            fill!(
                r#"${text} inner {
    pub def spare: /std/Nat = 2;
}

/std/print("1")
"#,
                text
            )
        },
        before: "mod",
        after: "pub mod",
        prints: "1",
    },
    Row {
        told: "renaming binder\n  `m` renames `n`, which this match takes apart\n  read `n`, or write `_`",
        program: |text| {
            fill!(
                r#"use /std/{Nat, print}

def f(n: Nat) -> Nat =>
    match n
    | 0 => 1
    | ${text}
    end;

print(Nat/to_str(f(3)))
"#,
                text
            )
        },
        before: "m => m + 1",
        after: "_ => n + 1",
        prints: "4",
    },
    Row {
        told: "renaming binder\n  `m` renames `n`, and this match takes nothing apart\n  read `n` where `m` stands",
        program: |text| {
            fill!(
                r#"use /std/{Nat, print}

def f(n: Nat) -> Nat =>
    ${text};

print(Nat/to_str(f(1)))
"#,
                text
            )
        },
        before: "match n | m => m + 1 end",
        after: "n + 1",
        prints: "2",
    },
    Row {
        told: "unused case\n  this match decides nothing its body reads\n  write the body without the match",
        program: |text| {
            fill!(
                r#"use /std/{Nat, print}

induct Held: Type | held(Nat) end

def number(h: Held) -> Nat => match h | held(n) => n end;

def f(h: Held) -> Nat =>
    let n = number(h);
    ${text};

print(Nat/to_str(f(Held/held(1))))
"#,
                text
            )
        },
        before: "match h | held(_) => n end",
        after: "n",
        prints: "1",
    },
];
