//! The lints elaboration decides as it files a declaration's record: `unused-binder` and `unused-let` once it has credited them — a binder only a proof the elaborator writes reads is used wherever that proof is written, `_` among them, and a credit names the declaration whose binder was read and no other — and `unused-case`, a match of one arm whose body reads nothing its case states.

use {
    super::test_support::*,
    crate::*,
    curios_common::{About, fill},
    curios_surface::LintKind,
};

/// The bound of `/` in the result type is discharged from `ok`, which nothing names: the proof is written while the type elaborates, under the type's own binder.
#[test]
fn a_hypothesis_only_a_proof_in_the_result_type_reads_is_used() {
    let unit = unit_of(
        "use /std/{Nat, Eq}
use /std/Bool/{Holds}

pub def halves(n: Nat, ok: Holds(0 < n)) -> Eq()(10 / n, 10 / n) => Eq/refl();
",
    );

    assert_eq!(unused_binders(&unit), Vec::<String>::new());
}

/// The bound of `alike` is proved by crossing `p`'s decided equality, whose law is cited with its witness left to resolution: the slot stands in the proof over every binder in scope until its solution is written into it, and reads none of them. `p` is what the proof reads, and `spare` the one binder nothing does.
#[test]
fn a_proof_crossing_an_equality_reads_its_hypothesis_and_no_binder_beside_it() {
    let unit = unit_of(
        "use /std/{Nat, prove}
use /std/Bool/{Holds}

pub def alike(i: Nat, n: Nat, p: Holds(i == n), spare: Nat) -> Holds(i <= n) => prove();
",
    );

    assert_eq!(
        unused_binders(&unit),
        ["unused binder\n  `spare` is never used\n  write `_` in its name's place"]
    );
}

/// A program checked again over the unit kept of it, refused for `_other`, keeps `_halves` as it was elaborated, and the proof of `/`'s bound that reads `ok` stands in the record kept with it: what the refusal reports reads that proof as the accepted check did, and `_other`, which does not stand, is told of no binder.
#[test]
fn a_kept_declarations_proof_reads_its_hypothesis_beside_a_refusal() {
    let accepted = "use /std/{Nat, Eq}
use /std/Bool/{Holds}

def _halves(n: Nat, ok: Holds(0 < n)) -> Eq()(10 / n, 10 / n) => Eq/refl();

def _other(n: Nat) -> Nat => n;

/std/print(\"x\")
";
    let refused = accepted.replace("-> Nat => n;", "-> Nat => \"s\";");
    let cache = Keeping::default();

    assert!(checked_through(accepted, &cache).verdict.is_ok());
    assert!(cache.kept.borrow().is_some(), "the accepted unit was kept");
    let Checked { entry, verdict } = checked_through(&refused, &cache);

    let refusal = verdict.expect_err("`_other` is refused").to_string();
    assert!(refusal.contains("type mismatch"), "{refusal}");
    assert_eq!(
        entry
            .lints
            .iter()
            .filter(|lint| lint.kind == LintKind::UnusedBinder)
            .map(|lint| lint.report(&[&entry.anchors]).message())
            .collect::<Vec<_>>(),
        Vec::<String>::new()
    );
}

/// `_user` reads a refused `lemma`, so it is withheld and never elaborated: the `let` that holds the lemma's proof is read by `prove()` once the lemma stands, and no lint says to delete it. Neither is the refused `lemma` told of the binders its body `3` does not read.
#[test]
fn a_declaration_that_does_not_stand_is_told_of_no_binder() {
    let source = "use /std/{Nat, prove}
use /std/Bool/{Holds}

def lemma(f: (Nat) -> Nat, up: (x: Nat) -> Holds(f(x) < f(x + 1)), x: Nat) -> Holds(f(x) < f(x + 1)) => 3;

def _user(f: (Nat) -> Nat, up: (x: Nat) -> Holds(f(x) < f(x + 1)), x: Nat) -> Holds(f(x) <= f(x + 1)) =>
    let step = lemma(f, up, x);
    prove();

/std/print(\"x\")
";
    let mended = source.replace("=> 3;", "=> up(x);");

    for (source, stands) in [(source, false), (mended.as_str(), true)] {
        let Checked { entry, verdict } = checked_through(source, &Keeping::default());

        assert_eq!(verdict.is_ok(), stands);
        assert_eq!(
            entry
                .lints
                .iter()
                .map(|lint| lint.report(&[&entry.anchors]).message())
                .collect::<Vec<_>>(),
            Vec::<String>::new()
        );
    }
}

/// A closing term refused, for an argument nothing inferred, beside a goal another declaration wrote or not, or for a mismatch, or withheld for the refused `drop` it reads, or closed by a goal, is told of no binder, where the one that stands is told its unread `unrun` is an action.
#[test]
fn a_closing_term_that_does_not_stand_is_told_of_no_binder() {
    let stands = "use /std/{Io, Nat, print}

def drop(@A: Type, n: Nat) -> Nat => n;

let unrun = print(\"never\\n\");
print(Nat/to_str(drop(@Nat, 0)))
";
    let told = "unused let\n  `unrun` is an action this program never runs\n  run it with `!`, or delete it";

    for (source, lints) in [
        (stands.to_string(), vec![told]),
        (stands.replace("drop(@Nat, 0)", "drop(0)"), vec![]),
        (
            stands.replace("Nat/to_str(drop(@Nat, 0))", "drop(@Nat, 0)"),
            vec![],
        ),
        (stands.replace("-> Nat => n;", "-> Nat => \"s\";"), vec![]),
        (stands.replace("Nat/to_str(drop(@Nat, 0))", "?"), vec![]),
        (
            stands.replace("drop(@Nat, 0)", "drop(0)").replace(
                "\nlet unrun",
                "\ndef _open(n: Nat) -> Nat => ?;\n\nlet unrun",
            ),
            vec![],
        ),
    ] {
        let Checked { entry, verdict } = checked_through(&source, &Keeping::default());

        assert_eq!(verdict.is_ok(), !lints.is_empty(), "{source}");
        assert_eq!(
            entry
                .lints
                .iter()
                .filter(|lint| lint.kind == LintKind::UnusedLet)
                .map(|lint| lint.report(&[&entry.anchors]).message())
                .collect::<Vec<_>>(),
            lints,
            "{source}"
        );
    }
}

/// A program refused for `_bad` reports what the record of each declaration it filed holds, worded as an accepted check words it: `_one`'s `_` binds `{}`, which its record's class says.
#[test]
fn a_refused_program_words_its_declarations_sites_by_what_they_bind() {
    let source = "use /std/{Nat}

def _one(_: {}) -> Nat => 1;

def _bad: Nat = \"s\";

/std/print(\"x\")
";
    let Checked { entry, verdict } = checked_through(source, &Keeping::default());

    let refusal = verdict.expect_err("`_bad` is refused").to_string();
    assert!(refusal.contains("type mismatch"), "{refusal}");
    assert_eq!(
        entry
            .lints
            .iter()
            .filter(|lint| lint.kind == LintKind::UnitWildcard)
            .map(|lint| lint.report(&[&entry.anchors]).message())
            .collect::<Vec<_>>(),
        [
            "unit wildcard\n  this `_` binds `{}`\n  write `()`, which refuses a value that stops being `{}`"
        ]
    );
}

/// `idle` and `ok` sit at one place among their own declarations' written binders, so a credit keyed by the wrong member would spare the first and report the second.
#[test]
fn a_proof_in_a_recursion_members_type_credits_that_member() {
    let unit = unit_of(
        "use /std/{Nat, Eq}
use /std/Bool/{Holds}

pub def first(n: Nat, idle: Nat) -> Nat =>
    let _ = second;
    n;
pub def second(n: Nat, ok: Holds(0 < n)) -> {Nat, Eq()(10 / n, 10 / n)} => (first(n, n), Eq/refl());
",
    );

    assert_eq!(
        unused_binders(&unit),
        ["unused binder\n  `idle` is never used\n  write `_` in its name's place"]
    );
}

/// `holder` binds a local at `lemma`'s type, whose hypothesis sits at the place `idle` has in `holder`: a type that travels carries no credit with it.
#[test]
fn a_declaration_holding_anothers_type_is_credited_nothing_by_it() {
    let unit = unit_of(
        "use /std/{Nat, Eq}
use /std/Bool/{Holds}

pub def lemma(n: Nat, ok: Holds(0 < n)) -> Eq()(10 / n, 10 / n) => Eq/refl();

pub def holder(m: Nat, idle: Nat) -> Nat =>
    let _ = lemma;
    m;
",
    );

    assert_eq!(
        unused_binders(&unit),
        ["unused binder\n  `idle` is never used\n  write `_` in its name's place"]
    );
}

/// A fact bound to `_` that a proof the elaborator wrote reads is asked for a name, wherever it is bound: `_` says that nothing reads what it binds. With a name the `let` does something and no lint stands, and a fact no proof reads keeps its `_` where a shape needs the slot.
#[test]
fn a_wildcard_a_proof_reads_is_asked_for_a_name() {
    let over = |fact: &str, below: &str| {
        unit_of(&fill!(
            "use /std/{Bytes, Nat, prove}
use /std/Bool/{Holds}

pub def bounded(t: Bytes) -> Holds(Bytes/to_nat(t) < Nat/pow(256, Bytes/length(t))) =>
    let ${fact} = Bytes/to_nat/below(t);
    prove();

pub def halved(n: Nat, k: Nat, @${below}: Holds(0 < k)) -> Nat => n / k;

pub def slot(n: Nat, @_: Holds(0 < n)) -> Nat => 1;
",
            fact,
            below
        ))
    };

    assert_eq!(lints_of(&over("fits", "positive")), Vec::<String>::new());

    let nameless = over("_", "_");
    assert_eq!(
        lints_of(&nameless),
        vec![
            "used-wildcard: used wildcard\n  a proof the compiler wrote reads what this `_` binds\n  give it a name: `_` says that nothing reads it";
            2
        ]
    );
    assert_eq!(
        placed_lints(&nameless, LintKind::UsedWildcard),
        [(5, 9), (8, 33)]
    );
}

/// The `_` of a case's part is asked for a name where a proof reads it, in a match of one arm as well, and the match itself is kept; and a name bound after it that states the same fact is read ahead of it, so neither is told.
#[test]
fn a_payload_a_proof_reads_is_asked_for_a_name_and_a_named_fact_is_read_ahead_of_it() {
    let over = |arms: &str| {
        lints_of(&unit_of(&fill!(
            "use /std/{Nat}
use /std/Bool/{Holds}

pub induct Box(n: Nat): pub Type
| box(below: Holds(n < 10))
end

def needs(n: Nat, @_: Holds(n < 10)) -> Nat => n;

pub def opened(n: Nat, b: Box(n), fact: (n: Nat) -> Holds(n < 10)) -> Nat =>
    match b
    | box(${arms}
    end;
",
            arms
        )))
    };
    let told = "used-wildcard: used wildcard\n  a proof the compiler wrote reads what this `_` binds\n  give it a name: `_` says that nothing reads it";
    let idle =
        "unused-binder: unused binder\n  `fact` is never used\n  write `_` in its name's place";

    assert_eq!(over("_) => needs(n)"), [idle, told]);
    assert_eq!(over("below) => needs(n)"), [idle]);
    assert_eq!(
        over("_) => let low = fact(n); needs(n)"),
        Vec::<String>::new()
    );
}

/// A `_` written in a type is asked for a name where a proof of that type reads it, a function type's and a constructor's payload alike. One nothing reads is how a type is written, and one of `{}` is asked for nothing, `()` being no word there.
#[test]
fn a_wildcard_of_a_type_is_asked_for_a_name_where_a_proof_of_the_type_reads_it() {
    let over = |declaration: &str| {
        unit_of(&fill!(
            "use /std/{Nat}
use /std/Bool/{Holds}

${declaration}
",
            declaration
        ))
    };
    let told = "used-wildcard: used wildcard\n  a proof the compiler wrote reads what this `_` binds\n  give it a name: `_` says that nothing reads it";

    for (declaration, at) in [
        (
            "pub def call(_: (n: Nat, @_: Holds(0 < n)) -> Holds(10 / n <= 10)) -> Nat => 0;",
            (4, 27),
        ),
        (
            "pub induct Share(n: Nat): pub Type
| share(_: Holds(0 < n), part: Holds(10 / n <= 10))
end",
            (5, 9),
        ),
    ] {
        let unit = over(declaration);
        assert_eq!(lints_of(&unit), [told], "{declaration}");
        assert_eq!(placed_lints(&unit, LintKind::UsedWildcard), [at]);

        let named = declaration.replace("_: Holds", "positive: Holds");
        assert_eq!(lints_of(&over(&named)), Vec::<String>::new(), "{named}");
    }
    for unread in [
        "pub def call(_: (n: Nat, @_: Holds(0 < n)) -> Nat) -> Nat => 0;",
        "pub def call(_: (_: {}) -> Holds(0 < 1)) -> Nat => 0;",
    ] {
        assert_eq!(lints_of(&over(unread)), Vec::<String>::new(), "{unread}");
    }
}

/// A `_` a proof reads in one of several alternatives is told what a name asks there, since every alternative binds the names the others do: the alternative beside it, which proves the bound by its case, has nothing to bind. Written as an arm of its own it is asked for a name as any other, and takes one.
#[test]
fn a_wildcard_of_an_alternative_is_told_what_a_name_asks_there() {
    let over = |arms: &str| {
        lints_of(&unit_of(&fill!(
            "use /std/{Nat}
use /std/Bool/{Holds}

pub induct Small(n: Nat): pub Type
| yes(below: Holds(n < 10))
| no()
end

def needs(n: Nat, @_: Holds(n < 10)) -> Nat => n;

pub def pick(n: Nat, s: Small(n)) -> Nat =>
    match (n, s)
    ${arms}
    | _ => 0
    end;
",
            arms
        )))
    };
    let told = "used-wildcard: used wildcard\n  a proof the compiler wrote reads what this `_` binds\n  give it a name: `_` says that nothing reads it";

    assert_eq!(
        over("| (3, no()) | (_, yes(_)) => needs(n)"),
        [format!(
            "{told}\n  the alternatives of an arm bind the same names\n  bind it in every one\n  or write this one as an arm of its own"
        )]
    );
    assert_eq!(
        over("| (3, no()) => needs(n)\n    | (_, yes(_)) => needs(n)"),
        [told]
    );
    assert_eq!(
        over("| (3, no()) => needs(n)\n    | (_, yes(low)) => needs(n)"),
        Vec::<String>::new()
    );
}

/// A `_` a proof reads is shown with the call that proof was written for, which names it nowhere, the first of them where several proofs read it: a bound's own call, or the `prove()` that asks for one.
#[test]
fn a_used_wildcard_shows_the_call_whose_proof_reads_it() {
    let unit = unit_of(
        "use /std/{Nat, Byte, prove}
use /std/Bool/{Holds}

pub def digit(n: Nat) -> Byte =>
    let _ = Nat/DivMod/of(n, 256);
    Byte/of_nat(n % 256);

pub def twice(n: Nat) -> {Byte, Byte} =>
    let _ = Nat/DivMod/of(n, 256);
    (Byte/of_nat(n % 256), Byte/of_nat(n % 256));

pub def stated(n: Nat, @_: Holds(3 < n)) -> Holds(1 < n) => prove();
",
    );
    let anchors = unit
        .text()
        .expect("a program's unit holds its lowering")
        .anchors();
    let noted = unit
        .lints()
        .iter()
        .flat_map(|lint| lint.report(&[anchors]).notes)
        .map(|note| {
            let span = &note.span;
            (
                span.line_column(),
                span.source.text()[span.start..span.end].to_string(),
                note.message,
            )
        })
        .collect::<Vec<_>>();
    let here = "read by the proof the compiler wrote here".to_string();

    assert_eq!(
        noted,
        [
            ((6, 5), "Byte/of_nat(n % 256)".to_string(), here.clone()),
            (
                (10, 6),
                "Byte/of_nat(n % 256)".to_string(),
                format!("{here}, and by 1 more")
            ),
            ((12, 61), "prove()".to_string(), here),
        ]
    );
}

/// A `_` that is why a case may be left out is shown with the match that leaves it out, where no call asks for a proof: with the case written, nothing reads the `_`.
#[test]
fn a_used_wildcard_shows_the_match_whose_left_out_case_it_rules_out() {
    let noted = |zero: &str| {
        let unit = unit_of(&fill!(
            "use /std/{Nat}
use /std/Bool/{Holds}

pub def first(n: Nat, @_: Holds(0 < n)) -> Nat =>
    match n
    ${zero}
    | p + 1 => p
    end;
",
            zero
        ));
        let anchors = unit
            .text()
            .expect("a program's unit holds its lowering")
            .anchors();

        unit.lints()
            .iter()
            .flat_map(|lint| lint.report(&[anchors]).notes)
            .map(|note| (note.span.line_column(), note.message))
            .collect::<Vec<_>>()
    };

    assert_eq!(
        noted(""),
        [(
            (5, 5),
            "read by the proof that a case left out here cannot occur".to_string()
        )]
    );
    assert_eq!(noted("| 0 => 0"), []);
}

/// A `_` is asked for a name where a proof reads a fact through it, whether what it binds is the fact, as `some(_)` of a decision is, or holds it in a field, as what `Nat/DivMod/of` answers does. The parts of a value a proof only writes again are no fact: `leaf(_, _)`, whose arm the proof is of, keeps its `_`s.
#[test]
fn a_wildcard_is_told_for_a_fact_and_not_for_a_part_of_a_value() {
    let unit = unit_of(
        "use /std/{Nat, Bool, Byte, prove}
use /std/Bool/{Holds}

pub induct Node: pub Type
| leaf(Nat, Nat)
| branch(Nat, Nat)
end

pub def doubled(n: Node, f: (Node) -> Nat, positive: (m: Node) -> Holds(0 < f(m))) -> Holds(1 < 2 * f(n)) =>
    match n
    | leaf(_, _) | branch(_, _) =>
        let above = positive(n);
        prove()
    end;

pub def digit(n: Nat) -> Byte =>
    let _ = Nat/DivMod/of(n, 256);
    Byte/of_nat(n % 256);

pub def share(n: Nat, weight: Nat) -> Nat =>
    match Bool/holds(0 < weight)
    | none() => 0
    | some(_) => n / weight
    end;
",
    );

    assert_eq!(
        placed_lints(&unit, LintKind::UsedWildcard),
        [(17, 9), (23, 12)]
    );
    assert_eq!(lints_of(&unit).len(), 2);
}

/// A pattern's name for a proof the value it takes apart holds is used where `prove` reads that proof: the value is held under a local of its own, ahead of the pattern's names, and the proof is read by the name someone wrote. A `let` that names the value stands ahead of the pattern's names and is read in their place.
#[test]
fn a_pattern_s_name_for_a_proof_is_used_by_the_proof_that_reads_it() {
    let over = |matched: &str| {
        unused_binders(&unit_of(&fill!(
            "use /std/{Nat, prove}
use /std/Bool/{Holds}

pub def kept(f: (Nat) -> {value: Nat, below: Holds(value < 3)}, n: Nat) -> {value: Nat, below: Holds(value < 3)} =>
    ${matched}
    | (k, p) => (value = k, below = prove())
    end;
",
            matched
        )))
    };

    assert_eq!(over("match f(n)"), Vec::<String>::new());
    assert_eq!(
        over("let q = f(n);\n    match q"),
        ["unused binder\n  `p` is never used\n  write `_` in its name's place"]
    );
}

/// An action bound to `_` and never run is a description nothing performs: the `let` does nothing, and running it is as likely the way out as deleting it.
#[test]
fn an_action_bound_and_never_run_is_reported() {
    let unit = unit_of(
        "use /std/{Io, print}

pub def greet() -> Io({}) =>
    let _ = print(\"never printed\\n\");
    print(\"ran\\n\");
",
    );

    assert_eq!(
        lints_of(&unit),
        [
            "unused-let: unused let\n  this `_` is an action this program never runs\n  run it with `!`, or delete it"
        ]
    );
}

/// An action is told of the `!` where one runs it, and that none does everywhere else: in a function that answers no action, in one that answers an action nothing embeds it in, and in a top-level value, which is no function's body. A `Test` and a `Try` take an `Io` by the edge the library declares, and an `Option` by the one its function takes as a premise.
#[test]
fn an_action_bound_where_no_bang_stands_is_told_so() {
    let run = "run it with `!`, or delete it";
    let stranded =
        "no `!` runs it here, so delete it\n  or bind it in a function that answers an action";

    for (declared, tail, way_out) in [
        (
            "(n: /std/Nat) -> /std/Io(/std/Nat) =>",
            "/std/Io/pure(n)",
            run,
        ),
        (
            "(n: /std/Nat) -> /std/Test(/std/Nat) =>",
            "/std/Test/pure(n)",
            run,
        ),
        (
            "(n: /std/Nat) -> /std/Io/Try(/std/Str, /std/Nat) =>",
            "/std/Io/Try/pure(n)",
            run,
        ),
        (
            "(n: /std/Nat, use /std/ops/Monad/Lift(/std/Io, /std/Option)) -> /std/Option(/std/Nat) =>",
            "/std/Option/some(n)",
            run,
        ),
        ("(n: /std/Nat) -> /std/Nat =>", "n", stranded),
        (
            "(n: /std/Nat) -> /std/Option(/std/Nat) =>",
            "/std/Option/some(n)",
            stranded,
        ),
        (": /std/Io({}) =", "/std/print(\"b\")", stranded),
    ] {
        let unit = unit_of(&fill!(
            "pub def kept${declared}
    let said = /std/print(\"a\");
    ${tail};
",
            declared,
            tail
        ));

        assert_eq!(
            lints_of(&unit),
            [format!(
                "unused-let: unused let\n  `said` is an action this program never runs\n  {way_out}"
            )],
            "{declared}"
        );
    }
}

/// In a region whose monad is a variable, what a `!` runs is what the function's premises say: an `Io` where one of them embeds it, itself or through a superclass, and none where none does, and an action of the variable's own monad wherever that is known to be one.
#[test]
fn an_action_bound_in_a_region_of_a_variable_is_told_by_its_premises() {
    let run = "run it with `!`, or delete it";
    let stranded =
        "no `!` runs it here, so delete it\n  or bind it in a function that answers an action";

    for (premises, bound, way_out) in [
        (
            "use Monad(M), use Monad/Lift(Io, M)",
            "/std/print(\"a\")",
            run,
        ),
        ("use Carries(M)", "/std/print(\"a\")", run),
        ("use Monad(M)", "/std/print(\"a\")", stranded),
        ("use Monad(M)", "m", run),
    ] {
        let unit = unit_of(&fill!(
            "use /std/{Nat, Str, Io}
use /std/ops/{Monad}

pub concept Carries(M: (Type) -> Type): pub Type {
    use Monad(M),
    use Monad/Lift(Io, M),
    named: Str,
}

pub def kept(@M: (Type) -> Type, ${premises}, m: M(Nat)) -> M(Nat) =>
    let said = ${bound};
    m;
",
            premises,
            bound
        ));

        assert_eq!(
            lints_of(&unit),
            [format!(
                "unused-let: unused let\n  `said` is an action this program never runs\n  {way_out}"
            )],
            "{premises}: {bound}"
        );
    }
}

/// A premise names the monad of a variable at two arguments by a function of its value, and a `!` runs an action of it.
#[test]
fn an_action_of_a_variable_at_two_arguments_is_told_of_the_bang() {
    let unit = unit_of(
        "use /std/{Nat, Str}
use /std/ops/{Monad}

pub def kept(@M: (Type, Type) -> Type, use Monad((A: Type) => M(Str, A)), m: M(Str, Nat)) -> M(Str, Nat) =>
    let said = m;
    m;
",
    );

    assert_eq!(
        lints_of(&unit),
        [
            "unused-let: unused let\n  `said` is an action this program never runs\n  run it with `!`, or delete it"
        ]
    );
}

/// A premise names the monad a variable is by whatever hands the variable its value, an alias among them.
#[test]
fn an_action_of_a_variable_a_premise_names_through_an_alias_is_told_of_the_bang() {
    for monad in ["M", "(A: Type) => M(A)", "(A: Type) => Via(M, A)"] {
        let unit = unit_of(&fill!(
            "use /std/{Nat}
use /std/ops/{Monad}

pub def Via(M: (Type) -> Type, A: Type) -> Type => M(A);

pub def kept(@M: (Type) -> Type, use Monad(${monad}), m: M(Nat)) -> M(Nat) =>
    let said = m;
    m;
",
            monad
        ));

        assert_eq!(
            lints_of(&unit),
            [
                "unused-let: unused let\n  `said` is an action this program never runs\n  run it with `!`, or delete it"
            ],
            "{monad}"
        );
    }
}

/// A value at a variable applied is an action where a premise calls the variable a monad. Where none does it is a value like another, whatever else its function takes as a premise.
#[test]
fn a_value_at_a_variable_no_premise_calls_a_monad_is_no_action() {
    for (imported, premise) in [("", ""), ("use /std/ops/{Eql}\n", "use Eql(Nat), ")] {
        let unit = unit_of(&fill!(
            "use /std/{Nat}
${imported}
pub def kept(@F: (Type) -> Type, ${premise}x: F(Nat)) -> F(Nat) =>
    let said = x;
    x;
",
            imported,
            premise
        ));

        assert_eq!(
            lints_of(&unit),
            [
                "unused-let: unused let\n  `said` is never used, and its value runs no action\n  delete it"
            ],
            "{premise}"
        );
    }
}

/// An action a pattern takes out of a value is no action of its `let`, however few its binders: a `!` would run the tuple, which is none.
#[test]
fn an_action_taken_out_of_a_value_is_not_its_lets_to_run() {
    for (bound, told) in [
        (
            "said = print(\"a\")",
            "`said` is an action this program never runs\n  run it with `!`, or delete it",
        ),
        (
            "(said,) = (print(\"a\"),)",
            "nothing reads this `let`, and its value runs no action\n  delete it",
        ),
    ] {
        let unit = unit_of(&fill!(
            "use /std/{Io, print}

pub def greet() -> Io({}) =>
    let ${bound};
    print(\"ran\\n\");
",
            bound
        ));

        assert_eq!(
            lints_of(&unit),
            [format!("unused-let: unused let\n  {told}")],
            "{bound}"
        );
    }
}

/// A `Test` bound and never run is reported as an `Io` is: no list of types decides it, and an assertion dropped this way would let its test pass. It is an action of the region it stands in, whose monad `Test` is.
#[test]
fn a_test_bound_and_never_run_is_reported() {
    let unit = unit_of(
        "use /std/{Test}

pub def dropped() -> Test({}) =>
    let failed = Test/assert(\"it fails\", false);
    Test/pure(());
",
    );

    assert_eq!(
        lints_of(&unit),
        [
            "unused-let: unused let\n  `failed` is an action this program never runs\n  run it with `!`, or delete it"
        ]
    );
}

/// A fallible operation answers a `Try` over `Io`, a struct of one field holding an action, and is one. Nothing embeds it in an `Io`, which would lose its failure, so no `!` runs it in a function that answers one.
#[test]
fn a_fallible_action_bound_and_never_run_is_an_action() {
    let unit = unit_of(
        "use /std/{Io, File, Path, print}

pub def greet() -> Io({}) =>
    let read = File/read_all_text(Path/of_str(\"notes.txt\"));
    print(\"ran\\n\");
",
    );

    assert_eq!(
        lints_of(&unit),
        [
            "unused-let: unused let\n  `read` is an action this program never runs\n  no `!` runs it here, so delete it\n  or bind it in a function that answers an action"
        ]
    );
}

/// A structure over an `Io` is an action where a `Monad` is declared of it, whose `bind` is what would run it. With none it is a value like another, and is deleted.
#[test]
fn a_structure_over_an_action_is_one_where_a_monad_is_declared_of_it() {
    let monad = "use /std/ops/{Monad}

satisfy Monad(Job) {
    pure(@_, a) => Job { run = Io/pure(a) },
    bind(@_, @_, m, f) => Job { run = Io/bind(m.run, (a) => f(a).run) },
}
";
    for (witness, told) in [
        (
            "",
            "`said` is never used, and its value runs no action\n  delete it",
        ),
        (monad, "`said` is an action this program never runs"),
    ] {
        let lints = lints_of(&unit_of(&fill!(
            "use /std/{Io, print}

pub struct Job(A: Type): pub Type { run: Io(A) }

pub def job() -> Job({}) => Job { run = print(\"never printed\\n\") };

pub def kept() -> Io({}) =>
    let said = job();
    print(\"ran\\n\");

${witness}",
            witness
        )));

        assert!(
            matches!(lints.as_slice(), [lint] if lint.contains(told)),
            "{lints:?}"
        );
    }
}

/// Whether a region's monad is one asks whether a witness is declared at its head, which is answered alike whichever witnesses have elaborated: a description of the unit's own monad, bound in a function written before its witness and elaborated before it, is an action.
#[test]
fn a_description_of_the_units_own_monad_bound_before_its_witness_is_an_action() {
    let unit = unit_of(
        "use /std/{Nat}
        use /std/ops/{Monad}

pub struct Steps(A: Type): pub Type {
    value: A,
}

pub def run() -> Steps(Nat) =>
    let skipped = Steps { value = 1 };
    Steps { value = 2 };

satisfy Monad(Steps) {
    pure(a) => Steps { value = a },
    bind(m, f) => f(m.value),
}
",
    );

    assert_eq!(
        lints_of(&unit),
        [
            "unused-let: unused let\n  `skipped` is an action this program never runs\n  run it with `!`, or delete it"
        ]
    );
}

/// A value of no action's type is deleted: it runs nothing whatever it is.
#[test]
fn a_value_bound_and_never_read_is_deleted() {
    let unit = unit_of(
        "use /std/{Nat}

pub def count() -> Nat =>
    let unread = [1, 2, 3];
    3;
",
    );

    assert_eq!(
        lints_of(&unit),
        [
            "unused-let: unused let\n  `unread` is never used, and its value runs no action\n  delete it"
        ]
    );
}

/// A binder of `{}` nothing reads gives its name up to `()`, which checks the value is `{}`, rather than to `_`, which takes whatever a result becomes.
#[test]
fn a_binder_of_unit_nothing_reads_is_told_to_write_unit() {
    let unit = unit_of(
        "use /std/{Nat}

pub def one(done: {}) -> Nat => 1;
",
    );

    assert_eq!(
        lints_of(&unit),
        ["unused-binder: unused binder\n  `done` is never used\n  write `()` in its name's place"]
    );
}

/// A `_` of `{}` is told to be `()`, which refuses a value that stops being `{}`, wherever it is written: a `let` that runs an action, a part of a `let`'s pattern, a lambda's and a definition's parameter, a variant's payload and a match tuple's component.
#[test]
fn a_wildcard_of_unit_is_told_to_write_unit_wherever_it_stands() {
    let unit = unit_of(
        "use /std/{Io, Nat, Result, Str, print}

pub def run() -> Io({}) =>
    let _ = print(\"one\\n\")!;
    let (line, _) = (\"two\\n\", ());
    Io/bind(print(line), (_) => print(\"three\\n\"));

pub def one(_: {}) -> Nat => 1;

pub def succeeded(r: Result(Str, {})) -> Nat =>
    match r
    | success(_) => 1
    | failure(_) => 0
    end;

pub def first(p: {Nat, {}}) -> Nat =>
    match p
    | (k, _) => k
    end;
",
    );

    assert_eq!(
        lints_of(&unit),
        vec![
            "unit-wildcard: unit wildcard\n  this `_` binds `{}`\n  write `()`, which refuses a value that stops being `{}`";
            6
        ]
    );
    assert_eq!(
        placed_lints(&unit, LintKind::UnitWildcard),
        [(4, 9), (5, 16), (6, 27), (8, 13), (12, 15), (18, 11)]
    );
}

/// A `_` of anything but `{}` is the slot it should be, and an arm's whole `_` takes what the arms before it left rather than a part of a value, whatever its type: neither is reported.
#[test]
fn a_wildcard_of_anything_else_is_never_reported() {
    let unit = unit_of(
        "use /std/{Nat, Option}

pub def second(p: {Nat, Nat}) -> Nat =>
    let (_, b) = p;
    b;

pub def fallback(o: Option(Nat)) -> Nat =>
    match o
    | some(_) => 1
    | none() => 0
    end;

pub def whole(u: {}) -> Nat =>
    match u
    | _ => 1
    end;
",
    );

    assert_eq!(lints_of(&unit), Vec::<String>::new());
}

/// A default renaming the name its match's head is, `| m =>` under `match n`, is reported where it is written, by the head it renames, and so is a match's one arm binding the whole value, which takes nothing apart; both are checked again over the unit the first check kept, from the record its declaration was filed with: the lowering decides it, and the declaration's record holds it. A default under a head that is an expression is the one name of the value it binds, and no rename.
#[test]
fn a_default_renaming_its_head_is_reported_and_one_naming_a_value_is_not() {
    let source = "use /std/{Nat}

def _renamed(n: Nat) -> Nat =>
    match n
    | 0 => 1
    | m => m
    end;

def _named(n: Nat) -> Nat =>
    match n + 1
    | 0 => 1
    | m => m
    end;

def _lone(n: Nat) -> Nat =>
    match n
    | m => m
    end;

/std/print(\"x\")
";
    let cache = Keeping::default();
    for round in ["first", "over the kept unit"] {
        let Checked { entry, verdict } = checked_through(source, &cache);

        assert!(verdict.is_ok(), "{round}");
        assert_eq!(
            entry
                .lints
                .iter()
                .filter(|lint| lint.kind == LintKind::RenamingBinder)
                .map(|lint| lint.report(&[&entry.anchors]).message())
                .collect::<Vec<_>>(),
            [
                "renaming binder\n  `m` renames `n`, which this match takes apart\n  read `n`, or write `_`",
                "renaming binder\n  `m` renames `n`, and this match takes nothing apart\n  read `n` where `m` stands",
            ],
            "{round}"
        );
    }
}

/// A `let` nothing reads that settles the type of what stands before it gives up its name and stays: deleted, it leaves that type open. Where the type is written, the same `let` settles nothing.
#[test]
fn a_let_that_settles_a_type_outside_it_gives_up_its_name_alone() {
    let told = |empty: &str, bound: &str| {
        lints_of(&unit_of(&fill!(
            "use /std/{Nat, List}

pub def f(n: Nat) -> Nat =>
    let ${empty} = [];
    let ${bound} = xs;
    n + List/length(xs);
",
            empty,
            bound
        )))
    };

    assert_eq!(
        told("xs", "ys: List(Nat)"),
        ["unused-binder: unused binder\n  `ys` is never used\n  write `_` in its name's place"]
    );
    assert_eq!(told("xs", "_: List(Nat)"), Vec::<String>::new());
    assert_eq!(
        told("xs: List(Nat)", "ys: List(Nat)"),
        ["unused-let: unused let\n  `ys` is never used, and its value runs no action\n  delete it"]
    );
}

/// A `let` that makes two `Sort`s of its declaration's signature one is kept: without it they are two, and a record over both has no sort. One that names a single `Sort` twice settles nothing.
#[test]
fn a_let_that_makes_two_written_sorts_one_is_kept() {
    let unit = unit_of(
        "use /std/{Nat}

def joined(@T: Type, _: T, _: T) -> Nat => 0;

pub def pair(A: Sort, B: Sort, x: A, y: B) -> {left: A, right: B} =>
    let _ = joined(A, B);
    (left = x, right = y);

pub def alone(A: Sort, x: A) -> A =>
    let _ = joined(A, A);
    x;
",
    );

    assert_eq!(placed_lints(&unit, LintKind::UnusedLet), [(10, 9)]);
}

/// A `let` that hands a value of an open type to a function of any type says nothing of that type, though the two wait on each other while the call is read. One that holds two open types alike does, where the second is what says the first.
#[test]
fn a_let_that_only_reads_an_open_type_is_deleted() {
    let unit = unit_of(
        "use /std/{Nat, List}

def alike(@T: Type, _: T, _: T) -> Nat => 0;

pub induct Slot(A: Type): pub Type
| empty()
end

def seen(@T: Type, _: Slot(T)) -> Nat => 0;

pub def f(n: Nat) -> Slot(Nat) =>
    let held = Slot/empty();
    let count = seen(held);
    let kept: Slot(Nat) = held;
    kept;

pub def g(n: Nat) -> Nat =>
    let xs = [];
    let ws = [];
    let _ = alike(xs, ws);
    let ys: List(Nat) = ws;
    n + List/length(xs) + List/length(ys);
",
    );

    assert_eq!(placed_lints(&unit, LintKind::UnusedLet), [(13, 9)]);
}

/// Of two `let`s the second of which alone reads the first, the second is told, and the first once it is gone: each report can be followed by itself.
#[test]
fn a_chain_of_dead_lets_is_told_from_its_end() {
    let told = |second: &str| {
        placed_lints(
            &unit_of(&fill!(
                "use /std/{Nat}

pub def f(n: Nat) -> Nat =>
    let a = n + 1;
    ${second}
    n;
",
                second
            )),
            LintKind::UnusedLet,
        )
    };

    assert_eq!(told("let b = a + 1;"), [(5, 9)]);
    assert_eq!(told(""), [(4, 9)]);
}

/// What a `let` inside a value settles of that value's own keeps the inner `let`, and says nothing of the one around it.
#[test]
fn a_let_around_one_that_settles_a_type_of_its_own_is_deleted() {
    let unit = unit_of(
        "use /std/{Nat, List}

pub def f(n: Nat) -> Nat =>
    let count =
        match n
        | 0 => 0
        | _ + 1 =>
            let xs = [];
            let _: List(Nat) = xs;
            List/length(xs)
        end;
    n;
",
    );

    assert_eq!(
        lints_of(&unit),
        [
            "unused-let: unused let\n  `count` is never used, and its value runs no action\n  delete it"
        ]
    );
}

/// A body that rests on a guard around its match reads nothing of a case that leaves the guard as it was, and a guard nothing rests on is told whatever a match beneath it solves.
#[test]
fn a_lone_arm_is_reported_past_an_equation_a_case_restated_unchanged() {
    let unit = unit_of(
        "use /std/{Nat, Bool}
use /std/Bool/{Holds}

def told(b: Bool, @ok: Holds(b)) -> Nat => match b | true => 1 | false => 0 end;

pub def under(n: Nat, m: Nat, @ok: Holds(0 < m)) -> Nat =>
    match n < 5 | true => match m | _ + 1 => told(n < 5) end | false => 0 end;

pub def outer(a: Nat, b: Nat, m: Nat, @lt: Holds(a < b)) -> Nat =>
    match a < b | true => match m | 0 => 0 | k + 1 => k end end;
",
    );

    assert_eq!(
        placed_lints(&unit, LintKind::UnusedCase),
        [(7, 33), (10, 11)]
    );
}

/// A case its body needs is no idle one, however it is read: through the value it gave a call a guard around it speaks of, alone or ahead of a case that leaves that be, through what it made of the guard's own comparison, and through a type read before the body was.
#[test]
fn a_lone_arm_whose_case_changed_what_its_body_reads_is_kept() {
    let unit = unit_of(
        "use /std/{Nat, Bool, Eq, Option}
use /std/Bool/{Holds}

def told(b: Bool, @ok: Holds(b)) -> Nat => match b | true => 1 | false => 0 end;
def three(o: Option(Nat)) -> Bool => match o | some(v) => v == 3 | none() => false end;
def P(n: Nat) -> Type => match n | 0 => Nat | _ + 1 => {Nat, Nat} end;
def pair(n: Nat) -> P(n) => match n | 0 => 0 | _ + 1 => (1, 2) end;

pub def valued(g: (Nat) -> Option(Nat), n: Nat, k: (x: Nat) -> Eq()(x, 3)) -> Nat =>
    match g(n) | some(x) => match k(x) | refl() => told(three(g(n))) end | none() => 0 end;

pub def ahead(
    g: (Nat) -> Option(Nat),
    n: Nat,
    m: Nat,
    k: (x: Nat) -> Eq()(x, 3),
    @ok: Holds(0 < m),
) -> Nat =>
    match g(n)
    | some(x) => match (k(x), m) | (refl(), _ + 1) => told(three(g(n))) end
    | none() => 0
    end;

pub def compared(n: Nat, m: Nat, k: (x: Nat) -> Eq()(x, 3)) -> Nat =>
    match n < m | true => match k(m) | refl() => told(n < 3) end | false => 0 end;

pub def early(m: Nat, @ok: Holds(0 < m)) -> Nat =>
    match (m, pair(m)) | (_ + 1, (_, _)) => pair(m).0 end;

pub def W(b: Bool) -> Type => match b | true => {Nat, Nat} | false => Nat end;

pub def settled(
    f: (Bool) -> Bool,
    g: (Nat) -> Option(Nat),
    n: Nat,
    k: (x: Nat) -> Eq()(x, 3),
    d: W(f(true)),
) -> Nat =>
    match f(three(g(n)))
    | true =>
        match g(n)
        | some(x) => match (k(x), d) | (refl(), (_, _)) => told(f(true)) end
        | none() => 0
        end
    | false => 0
    end;

pub induct Three: (Nat) -> Type | it(): (3) end
pub struct Vec(n: Nat): pub Type { at: Nat }
pub concept Named(A: Type): pub Type { name: Nat }
def named(A: Type, use Named(A)) -> Nat => 1;

pub def premised(m: Nat, k: Three(m), use Named(Vec(m))) -> Nat =>
    match k | it() => named(Vec(3)) end;
",
    );

    let told = placed_lints(&unit, LintKind::UnusedCase);
    assert!(told.is_empty(), "{told:?}");
}

/// A match of one arm whose head settles the type of what stands before it is kept, whatever its body reads.
#[test]
fn a_lone_arm_whose_head_settles_a_type_outside_it_is_kept() {
    let told = |empty: &str| {
        lints_of(&unit_of(&fill!(
            "use /std/{Nat, List}

pub induct Done: pub Type | done() end

pub def seen(_: List(Nat)) -> Done => Done/done();

pub def f(n: Nat) -> Nat =>
    let ${empty} = [];
    match seen(xs)
    | done() => n + List/length(xs)
    end;
",
            empty
        )))
    };

    assert_eq!(told("xs"), Vec::<String>::new());
    assert_eq!(
        told("xs: List(Nat)"),
        [
            "unused-case: unused case\n  this match decides nothing its body reads\n  write the body without the match"
        ]
    );
}

/// A structure pattern's field written by its label alone has no name to give up, `_` being no label: it is left out. Under a label of its own its name is `_`.
#[test]
fn an_unread_field_written_by_its_label_is_left_out() {
    for (pattern, way_out) in [
        ("Point { x, y }", "leave the field out of the pattern"),
        ("Point { x, y = y }", "write `_` in its name's place"),
    ] {
        for body in [
            format!("let {pattern} = p; x"),
            format!("match p | {pattern} => x end"),
        ] {
            let unit = unit_of(&fill!(
                "use /std/{Nat}

pub struct Point: pub Type { x: Nat, y: Nat }

pub def first(p: Point) -> Nat => ${body};
",
                body
            ));

            assert_eq!(
                lints_of(&unit),
                [format!(
                    "unused-binder: unused binder\n  `y` is never used\n  {way_out}"
                )],
                "{body}"
            );
        }
    }
}

/// An arm's name that renames its match's head is told only where the head's name would do at every read of it: not where one stands under another binder of that name, nor in the value of one.
#[test]
fn a_renaming_read_where_its_head_is_hidden_is_not_told() {
    for (arm, told) in [
        ("m => let n = 10; m + n", 0),
        ("m => let n = m + 1; n", 0),
        ("m => let k = 10; m + k", 1),
        ("n => n + 1", 1),
    ] {
        let unit = unit_of(&fill!(
            "use /std/{Nat}

pub def f(n: Nat) -> Nat =>
    match n
    | 0 => 0
    | ${arm}
    end;
",
            arm
        ));

        assert_eq!(
            placed_lints(&unit, LintKind::RenamingBinder).len(),
            told,
            "{arm}"
        );
    }
}

/// A private module is told whole only where nothing it holds is read: a witness is, by what resolves to it, and so is a name it hands on, by what imports it.
#[test]
fn a_private_module_holding_a_witness_or_handing_a_name_on_is_not_told_whole() {
    let spare = "unused-declaration: unused declaration\n  `spare` is never used\n  delete it, or name it `_spare` to keep it unused";

    for source in [
        "use /std/{Spell}

pub induct Colour: pub Type | red() end

mod shown {
    use /std/{Nat, Spell}
    use /lib/{Colour}

    satisfy Spell(Colour) { spell(_) => \"red\", }

    def spare(n: Nat) -> Nat => n;
}
",
        "mod names {
    pub use /std/{Nat}

    def spare: Nat = 1;
}

use names/{Nat}

pub def one(n: Nat) -> Nat => n;
",
    ] {
        assert!(
            lints_of(&unit_of(source)).contains(&spare.to_string()),
            "{source}"
        );
        assert!(
            !lints_of(&unit_of(source))
                .iter()
                .any(|lint| lint.contains("unused module")),
            "{source}"
        );
    }
}

/// A private module nothing reads is told whole, its way out by what stands there: `pub` is one only where the module would hand something out, and what a private module of its own hands on is read from within it.
#[test]
fn a_private_module_told_whole_is_offered_pub_only_where_it_hands_something_out() {
    let whole =
        |way: &str| format!("unused-declaration: unused module\n  `old` is never used\n  {way}");

    for (body, way) in [
        ("    pub def one: Nat = 1;", "delete it or make it `pub`"),
        ("    def one: Nat = 1;", "delete it"),
        (
            "    mod parts {\n        pub use /std/{Nat}\n        pub def one: Nat = 1;\n    }\n    def two: Nat = parts/one;",
            "delete it",
        ),
    ] {
        let source = format!("mod old {{\n    use /std/{{Nat}}\n\n{body}\n}}\n");

        assert_eq!(lints_of(&unit_of(&source)), [whole(way)], "{source}");
    }
}

/// A default named as a constructor is refused at the binder it is about.
#[test]
fn a_default_named_as_a_constructor_is_refused_at_its_binder() {
    let source = "use /std/{Nat, Option}

def pick(o: Option(Nat)) -> Nat =>
    match o | some(x) => x | none => 0 end;

/std/print(\"x\")
";
    let Checked { verdict, .. } = checked_through(source, &Keeping::default());

    let Err(CompileError::Failure(reports)) = verdict else {
        panic!("the default is refused");
    };
    let Some(About::Place(span)) = &reports[0].about else {
        panic!("the refusal is placed: {reports:?}");
    };
    assert_eq!(span.line_column(), (4, 30));
}

/// A match of one arm the facts left of `n > 20`, the `true` case refuted, whose body reads nothing the `false` case states: reported at its head, in a record a check over the kept unit reuses.
#[test]
fn a_match_whose_one_arm_reads_nothing_its_case_states_is_reported_at_its_head() {
    let source = "use /std/{Nat}
use /std/Bool/{Holds}

pub def capped(n: Nat, ok: Holds(n <= 10)) -> Nat =>
    match n > 20
    | false => n
    end;

/std/print(\"x\")
";
    let cache = Keeping::default();
    for round in ["first", "over the kept unit"] {
        let Checked { entry, verdict } = checked_through(source, &cache);
        let reports = entry
            .lints
            .iter()
            .map(|lint| lint.report(&[&entry.anchors]))
            .collect::<Vec<_>>();

        assert!(verdict.is_ok(), "{round}");
        assert_eq!(
            reports
                .iter()
                .map(|report| report.message())
                .collect::<Vec<_>>(),
            [
                "unused case\n  this match decides nothing its body reads\n  write the body without the match"
            ],
            "{round}"
        );
        assert_eq!(
            reports
                .iter()
                .map(|report| report.span().expect("a lint is placed").line_column())
                .collect::<Vec<_>>(),
            [(5, 11)],
            "{round}"
        );
    }
}

/// A match of one arm is no `unused-case` where its body reads what its case states: a type that rests on the case, as `/std/Nat/ord`'s does, or the binder the case binds.
#[test]
fn a_lone_arm_whose_body_rests_on_its_case_or_reads_its_binder_is_kept() {
    let unit = unit_of(
        "use /std/{Nat, Eq}
use /std/Bool/{Holds}

pub def less(a: Nat, b: Nat, ok: Holds(a < b)) -> Eq()(a < b, true) =>
    match a < b
    | true => Eq/refl()
    end;

pub def pred(n: Nat, ok: Holds(0 < n)) -> Nat =>
    match n
    | m + 1 => m
    end;
",
    );

    assert_eq!(lints_of(&unit), Vec::<String>::new());
}

/// A body that solves an argument left out asks where the hole was born, which reads no case: a match whose arm reads nothing else of its case is reported. One whose solution rests on the case is kept.
#[test]
fn a_lone_arm_whose_body_solves_a_hole_is_reported_where_nothing_rests_on_its_case() {
    let unit = unit_of(
        "use /std/{Nat, Eq, Option}
use /std/Bool/{Holds}

pub def solved(n: Nat, ok: Holds(0 < n)) -> Option(Nat) =>
    match n
    | _ + 1 => Option/some(1)
    end;

pub def rests(a: Nat, b: Nat, ok: Holds(a < b)) -> Option(Eq()(a < b, true)) =>
    match a < b
    | true => Option/some(Eq/refl())
    end;
",
    );

    assert_eq!(
        lints_of(&unit),
        [
            "unused-case: unused case\n  this match decides nothing its body reads\n  write the body without the match"
        ]
    );
}

/// A case written into a goal that names its scrutinee moves the goal, which its body is typed at and reads by no lookup, so its match is no `unused-case`, whatever it takes apart.
#[test]
fn a_lone_arm_typed_at_a_goal_that_names_its_scrutinee_is_kept() {
    let unit = unit_of(
        "use /std/{Nat, Bool, List, Eq}
use /std/Bool/{Holds}

pub def nat(m: Nat, long: Eq()(0, m)) -> Eq()(0, m) =>
    match m | 0 => Eq/refl() end;

pub def bool(b: Bool, holds: Holds(b)) -> Eq()(b, true) =>
    match b | true => Eq/refl() end;

pub def list(A: Type, l: List(A), long: Eq()(0, List/length(l))) -> Eq()([], l) =>
    match l | [] => Eq/refl() end;
",
    );

    assert_eq!(lints_of(&unit), Vec::<String>::new());
}

/// A match on an equation whose goal names its right side moves that goal, which its body is typed at and reads by no lookup, so it is no `unused-case`. One whose goal names neither side decides nothing its body reads, as any other.
#[test]
fn a_lone_arm_typed_at_the_goal_its_equation_moved_is_kept() {
    let unit = unit_of(
        "use /std/{Nat, Eq}

pub def moved(f: (Nat) -> Nat, g: (Nat) -> Nat, F: (Nat) -> Type, n: Nat, e: Eq()(f(n), g(n)), d: F(f(n))) -> F(g(n)) =>
    match e | refl() => d end;

pub def after(f: (Nat) -> Nat, g: (Nat) -> Nat, F: (Nat) -> Type, n: Nat, e: Eq()(f(n), g(n)), d: F(f(n))) -> F(g(n)) =>
    let refl() = e;
    d;

pub def idle(f: (Nat) -> Nat, g: (Nat) -> Nat, F: (Nat) -> Type, n: Nat, e: Eq()(f(n), g(n)), d: F(n)) -> F(n) =>
    match e | refl() => d end;
",
    );

    assert_eq!(
        lints_of(&unit),
        [
            "unused-case: unused case\n  this match decides nothing its body reads\n  write the body without the match"
        ]
    );
}

/// A bound that the matched value itself states is proved by that value, which the match alone puts in scope, so the match is no `unused-case`: a proposition of an index computed by a call, and an equation. Where the body asks for no bound the match decides nothing.
#[test]
fn a_lone_arm_a_bound_needs_the_value_of_is_kept() {
    let over = |body: &str| {
        fill!(
            "use /std/{Nat, Eq}

pub induct Fits: (Nat) -> pub Prop | fits(): (3) end

pub def held(n: Nat, @_: Fits(n)) -> Nat => n;

pub def same(@A: Type, x: A, y: A, @_: Eq()(x, y)) -> Nat => 1;

pub def told(@A: Type, a: (Nat) -> A, b: (Nat) -> A, c: (Nat) -> Nat, n: Nat, e: (n: Nat) -> Eq()(a(n), b(n)), k: (n: Nat) -> Fits(c(n))) -> Nat =>
    ${body};
",
            body,
        )
    };

    for (body, told) in [
        ("match k(n) | fits() => held(c(n)) end", 0),
        ("match e(n) | refl() => same(a(n), b(n)) end", 0),
        ("match k(n) | fits() => n end", 1),
        ("match e(n) | refl() => n end", 1),
    ] {
        assert_eq!(
            placed_lints(&unit_of(&over(body)), LintKind::UnusedCase).len(),
            told,
            "{body}"
        );
    }
}

/// An equation of a term with itself states nothing of an argument's size, so a call of the function itself after it reads nothing of its case.
#[test]
fn a_lone_arm_on_an_idle_equation_is_reported_before_a_call_of_the_function() {
    let unit = unit_of(
        "use /std/{Nat, Eq}

pub def down(n: Nat, e: Eq()(n, n)) -> Nat =>
    match n
    | 0 => 0
    | k + 1 => match e | refl() => down(k, Eq/refl()) end
    end;
",
    );

    assert_eq!(placed_lints(&unit, LintKind::UnusedCase), [(6, 22)]);
}

/// A match on an equation of a term with itself decides nothing, though its body stands at the goal the equation moves, and so does one whose two sides the arm around it makes one. Where nothing makes them one the match is kept.
#[test]
fn a_lone_arm_on_an_equation_of_a_term_with_itself_is_reported() {
    let unit = unit_of(
        "use /std/{Nat, Bool, Eq}

pub def same(f: (Nat) -> Nat, F: (Nat) -> Type, n: Nat, e: Eq()(f(n), f(n + 0)), d: F(f(n))) -> F(f(n + 0)) =>
    match e | refl() => d end;

pub def inside(a: Nat, b: Nat, F: (Bool) -> Type, e: Eq()(true, a < b), d: F(true), other: F(false)) -> F(a < b) =>
    match a < b
    | true => match e | refl() => d end
    | false => other
    end;

pub def apart(a: Nat, b: Nat, F: (Bool) -> Type, e: Eq()(true, a < b), d: F(true)) -> F(a < b) =>
    match e | refl() => d end;
",
    );

    assert_eq!(
        lints_of(&unit),
        [
            "unused-case: unused case\n  this match decides nothing its body reads\n  write the body without the match",
            "unused-case: unused case\n  this match decides nothing its body reads\n  write the body without the match"
        ]
    );
}

/// One rule for every pattern: a `let` nothing reads is told, whether its pattern is a `_`, a tuple's, a structure's or a constructor's, and told once.
#[test]
fn a_let_nothing_reads_is_told_whatever_its_pattern() {
    for (pattern, value) in [
        ("_", "n + 1"),
        ("(a, b)", "t"),
        ("(_, _)", "t"),
        ("Point { x, y }", "p"),
        ("Point { }", "p"),
        ("()", "u"),
        ("one(k)", "o"),
        ("one(_)", "o"),
        ("refl()", "e"),
        ("(a, refl())", "(n, e)"),
    ] {
        let source = fill!(
            "use /std/{Nat, Eq}

pub struct Point: pub Type { x: Nat, y: Nat }

pub induct One: pub Type
| one(Nat)
end

pub def f(n: Nat, t: {Nat, Nat}, p: Point, u: {}, o: One, e: Eq()(n, n)) -> Nat =>
    let ${pattern} = ${value};
    n;
",
            pattern,
            value
        );

        assert_eq!(
            lints_of(&unit_of(&source))
                .into_iter()
                .filter(|lint| lint.starts_with("unused-let"))
                .collect::<Vec<_>>(),
            [
                "unused-let: unused let\n  nothing reads this `let`, and its value runs no action\n  delete it"
            ],
            "{source}"
        );
    }
}

/// A `let` that holds its value to a case nothing after it reads is an unused `let`, told once at the constructor, and neither its case nor the binder it writes is told beside it.
#[test]
fn a_let_whose_case_nothing_reads_is_reported_at_its_constructor() {
    let source = "use /std/{Nat, Eq}

pub induct Held: pub Type
| held(Nat)
end

pub def same(F: (Nat) -> Type, n: Nat, e: Eq()(n, n), d: F(n)) -> F(n) =>
    let refl() = e;
    d;

pub def opened(h: Held, n: Nat) -> Nat =>
    let held(kept) = h;
    n;

/std/print(\"x\")
";
    let Checked { entry, verdict } = checked_through(source, &Keeping::default());
    let reports = entry
        .lints
        .iter()
        .map(|lint| lint.report(&[&entry.anchors]))
        .collect::<Vec<_>>();

    assert!(verdict.is_ok());
    assert_eq!(
        reports
            .iter()
            .map(|report| (
                report.message(),
                report.span().expect("a lint is placed").line_column()
            ))
            .collect::<Vec<_>>(),
        [(8, 9), (12, 9)].map(|place| (
            "unused let\n  nothing reads this `let`, and its value runs no action\n  delete it"
                .to_string(),
            place
        ))
    );
}

/// A `let` that holds its value to a case is kept where a name beside the case is read, and where its value runs an action; and a parameter's pattern is no `let`.
#[test]
fn a_let_of_a_case_is_kept_where_something_else_reads_it() {
    let unit = unit_of(
        "use /std/{Io, Nat, print}

pub induct Done: pub Type
| done()
end

pub def beside(p: {Nat, Done}) -> Nat =>
    let (a, done()) = p;
    a;

pub def runs(step: Io(Done)) -> Io({}) =>
    let done() = step!;
    print(\"end\");

pub def parameter: (Done) -> Nat = (done()) => 1;
",
    );

    assert_eq!(lints_of(&unit), Vec::<String>::new());
}

/// An equation that types a local again is kept where a match beneath it types that local once more: what the body reads was typed by both.
#[test]
fn a_let_of_an_equation_is_kept_beneath_a_match_that_types_the_same_local() {
    for (held, wanted) in [("F(a, h)", "F(b, h)"), ("F(b, h)", "F(a, h)")] {
        for body in [
            "let refl() = e;\n    match h | true => d | false => d end",
            "match e | refl() => match h | true => d | false => d end end",
        ] {
            let source = fill!(
                "use /std/{Nat, Bool, Eq}

pub def moved(F: (Nat, Bool) -> Type, a: Nat, b: Nat, h: Bool, e: Eq()(a, b), d: ${held}) -> ${wanted} =>
    ${body};
",
                held, wanted, body
            );

            assert_eq!(
                lints_of(&unit_of(&source)),
                Vec::<String>::new(),
                "{source}"
            );
        }
    }
}

/// A `let` and a match whose value settles the type of a list written above them are read by it, whatever their case says; over a list that states its type each does nothing.
#[test]
fn a_case_whose_value_settles_a_type_above_it_is_kept() {
    let program = |list: &str| {
        format!(
            "use /std/{{Nat, List, Eq}}

def seen(l: List(Nat)) -> Eq()(List/length(l), List/length(l)) => Eq/refl();

pub def bound(n: Nat) -> Nat =>
    {list}
    let refl() = seen(xs);
    n + List/length(xs);

pub def matched(n: Nat) -> Nat =>
    {list}
    match seen(xs) | refl() => n + List/length(xs) end;
"
        )
    };

    assert_eq!(
        lints_of(&unit_of(&program("let xs = [];"))),
        Vec::<String>::new()
    );
    assert_eq!(
        lints_of(&unit_of(&program("let xs: List(Nat) = [];"))),
        [
            "unused-let: unused let\n  nothing reads this `let`, and its value runs no action\n  delete it",
            "unused-case: unused case\n  this match decides nothing its body reads\n  write the body without the match"
        ]
    );
}

/// A head that runs an action keeps its match, whose way out would not run it; the same match over a value is reported.
#[test]
fn a_lone_arm_whose_head_runs_an_action_is_kept() {
    let unit = unit_of(
        "use /std/{Io, print}

pub induct Done: pub Type
| done()
end

def step() -> Io(Done) => Io/pure(Done/done());

pub def runs() -> Io({}) =>
    match step()! | done() => print(\"end\") end;

pub def idle(d: Done) -> Io({}) =>
    match d | done() => print(\"end\") end;
",
    );

    assert_eq!(
        lints_of(&unit),
        [
            "unused-case: unused case\n  this match decides nothing its body reads\n  write the body without the match"
        ]
    );
}

/// A body that calls the recursion it is part of keeps its match: that `n - 1` is below `n` is read off the case, once the body is typed. The same match over a body that calls none is reported.
#[test]
fn a_lone_arm_whose_body_calls_its_own_recursion_is_kept() {
    let unit = unit_of(
        "use /std/{Nat}
use /std/Bool/{Holds}

pub def drain(n: Nat, @ok: Holds(0 < n)) -> Nat =>
    match n | _ + 1 => rest(n - 1) end;

pub def rest(n: Nat) -> Nat =>
    match 0 < n | true => drain(n) | false => 0 end;

pub def idle(n: Nat, @ok: Holds(0 < n)) -> Nat =>
    match n | _ + 1 => n - 1 end;
",
    );

    assert_eq!(
        lints_of(&unit),
        [
            "unused-case: unused case\n  this match decides nothing its body reads\n  write the body without the match"
        ]
    );
}

/// The binder of a lone arm reported is none of `unused-binder`'s: the way out deletes the match, and the binder with it.
#[test]
fn a_lone_arm_reported_reports_none_of_its_binders() {
    let unit = unit_of(
        "use /std/{Nat}
use /std/Bool/{Holds}

pub def one(n: Nat, ok: Holds(0 < n)) -> Nat =>
    match n
    | m + 1 => 1
    end;
",
    );

    assert_eq!(
        lints_of(&unit),
        [
            "unused-case: unused case\n  this match decides nothing its body reads\n  write the body without the match"
        ]
    );
}
