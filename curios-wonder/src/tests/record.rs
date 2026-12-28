//! Which records one program yields: every refusal, goal and lint it holds, each located at its own term, a lint after the verdict it stands beside, and nothing for a declaration whose only fault is reaching a refused one.

use {
    super::test_support::*,
    crate::*,
    curios_common::{Source, SourceName, Style},
    curios_module::Overlay,
    curios_pipeline::Judging,
    curios_surface::WrittenIn,
};

fn of(text: &str) -> Vec<crate::Diagnosis> {
    diagnostics(
        &Judging::default(),
        Subject::Entry {
            units: Vec::new(),
            declares: None,
            package: None,
            origin: Origin::Text {
                source: Source::named(SourceName::stdin(), text),
                written: WrittenIn::Program,
            },
        },
        &Overlay::default(),
        None,
        &mut |_| {},
    )
    .diagnostics
}

#[test]
fn a_program_that_compiles_reports_nothing() {
    assert!(of("/std/print(\"hi\\n\")").is_empty());
}

#[test]
fn a_parse_failure_is_one_error_at_the_offset_the_parser_stopped() {
    let reports = of("/std/print(\n");
    let [report] = reports.as_slice() else {
        panic!("one diagnostic, got {reports:?}");
    };

    assert_eq!(report.severity, Severity::Error);
    let span = report.report.span().expect("a parse failure is located");
    assert_eq!(span.line_column(), (2, 1));
    assert!(
        report.rendered(&Style::plain()).contains("<stdin>:2:1"),
        "{}",
        report.rendered(&Style::plain())
    );
}

#[test]
fn a_refused_type_is_one_error_at_the_term_refused() {
    let reports = of("def _bad : /std/Nat = true;\n/std/print(\"\")");
    let [report] = reports.as_slice() else {
        panic!("one diagnostic, got {reports:?}");
    };

    assert_eq!(report.severity, Severity::Error);
    let span = report.report.span().expect("a type error is located");
    assert_eq!(span.line_column(), (1, 23));
    // The record renders as the compile path prints: message, then the snippet the span draws.
    assert!(
        report.rendered(&Style::plain()).contains("<stdin>:1:23"),
        "{}",
        report.rendered(&Style::plain())
    );
}

/// A refusal from *below* the certifier is still a diagnostic: this query answers what `run` would say, and erasure is the last stage that says anything.
///
/// The stages under the certifier do more than build the program: erasure hands the module to the erased verifier, which rejects a value that evaluates itself. A check path that stopped at the certifier would report the program below clean where `run` refuses it.
#[test]
fn a_refusal_below_the_certifier_is_still_reported() {
    // Two values that name each other with no lambda between them: no forcing order satisfies them, and the erased verifier is what says so.
    let knotted = of("def _a : /std/Nat = _b;\ndef _b : /std/Nat = _a;\n/std/print(\"\")");
    let [report] = knotted.as_slice() else {
        panic!("one diagnostic, got {knotted:?}");
    };
    assert_eq!(report.severity, Severity::Error);
    assert!(
        report
            .rendered(&Style::plain())
            .contains("evaluate each other"),
        "{}",
        report.rendered(&Style::plain())
    );
}

#[test]
fn every_goal_is_its_own_record_at_its_own_occurrence() {
    let reports = of("def _m : /std/Nat = ?;\ndef _n : /std/Nat = ?;\n/std/print(\"\")");
    let [first, second] = reports.as_slice() else {
        panic!("two goals, got {reports:?}");
    };

    assert_eq!(first.severity, Severity::Goal);
    assert_eq!(second.severity, Severity::Goal);
    assert_eq!(first.report.span().unwrap().line_column(), (1, 21));
    assert_eq!(second.report.span().unwrap().line_column(), (2, 21));
    // What the report says carries no pane — the span is the record's, and the transport draws or does not draw it.
    assert_eq!(first.report.message(), "`/std/Nat` expected");
}

/// A lint is a record of its own severity, located at the word it is about, rendered as any report is.
#[test]
fn a_lint_is_its_own_record_at_the_word() {
    let reports = of("use /std/{Bool}\n/std/print(\"\")");
    let [report] = reports.as_slice() else {
        panic!("one lint, got {reports:?}");
    };

    assert_eq!(report.severity, Severity::Lint);
    assert_eq!(
        report.report.message(),
        "unused import\n  `Bool` is never used\n  delete it"
    );
    assert_eq!(report.report.span().unwrap().line_column(), (1, 11));
    assert!(
        report.rendered(&Style::plain()).contains("<stdin>:1:11"),
        "{}",
        report.rendered(&Style::plain())
    );
}

/// The lowering decides a lint, so a program that lowers reports its lints beside whatever elaboration then said — after it, since the verdict is what a reader acts on first.
#[test]
fn lints_are_reported_after_a_goal_and_after_an_error() {
    let reports = of("use /std/{Bool}\ndef _m : /std/Nat = ?;\n/std/print(\"\")");
    let severities = reports.iter().map(|r| r.severity).collect::<Vec<_>>();
    assert_eq!(severities, [Severity::Goal, Severity::Lint]);

    let reports = of("use /std/{Bool}\ndef _m : /std/Nat = true;\n/std/print(\"\")");
    let severities = reports.iter().map(|r| r.severity).collect::<Vec<_>>();
    assert_eq!(severities, [Severity::Error, Severity::Lint]);
}

/// A binder only a proof the elaborator wrote reads is used: `p` is read by the proof `prove` stands for and `q` by nothing, and that holds beside an error elsewhere as beside none.
#[test]
fn a_binder_only_a_proof_the_elaborator_wrote_reads_is_not_reported() {
    let credited = "use /std/{Nat, prove} use /std/Bool/{Holds}\ndef _f(i: Nat, n: Nat, p: Holds(i < n), q: Holds(i < 3)) -> Holds(i <= n) => prove();\n";
    let lints = |source: &str| {
        of(source)
            .into_iter()
            .filter(|report| report.severity == Severity::Lint)
            .map(|report| report.report.message())
            .collect::<Vec<_>>()
    };
    let only_q = ["unused binder\n  `q` is never used\n  write `_` in its name's place"];

    assert_eq!(lints(&format!("{credited}/std/print(\"\")")), only_q);
    assert_eq!(
        lints(&format!("{credited}def _m : Nat = true;\n/std/print(\"\")")),
        only_q
    );
}

/// A telescope's binder nothing reads is no unused binder, though it is kept where it stands: a family's parameter, a payload's binder and a function type's parameter.
#[test]
fn a_telescopes_binder_nothing_reads_is_not_reported() {
    let telescopes = "induct _Shape(A: Type, Spare: Type): Type\n| dot(size: /std/Nat)\nend\ndef _apply(f: (x: /std/Nat) -> /std/Nat) -> /std/Nat => f(1);\n/std/print(\"\")";

    let reports = of(telescopes);
    assert!(reports.is_empty(), "{reports:?}");
}

/// A program that does not lower has nothing to read lints off: the error alone.
#[test]
fn a_program_that_does_not_lower_reports_the_error_alone() {
    let reports = of("use /std/{Nope}\ndef x : /std/Nat = 1;\n/std/print(\"\")");
    let severities = reports.iter().map(|r| r.severity).collect::<Vec<_>>();
    assert_eq!(severities, [Severity::Error]);
}

/// A library's lints are the unit's own, read off the unit the fold placed last.
#[test]
fn a_library_reports_its_own_lints() {
    let root = mounted_project("library-lints");
    write(
        &root,
        "b/lib.crs",
        "use /std/{Nat, Bool}\n\npub def one : Nat = 1;\n",
    );
    let diagnostics = diagnostics(
        &Judging::default(),
        Subject::Unit {
            scoped: mounted(&root),
        },
        &Overlay::default(),
        None,
        &mut |_| {},
    )
    .diagnostics;
    let [report] = diagnostics.as_slice() else {
        panic!("one lint, got {diagnostics:?}");
    };
    assert_eq!(report.severity, Severity::Lint);
    assert!(
        report.rendered(&Style::plain()).contains("lib.crs:1:16"),
        "{}",
        report.rendered(&Style::plain())
    );
}

/// A refused library reports its lints beside its refusal, as a refused program does: the lowering's own, here an import nothing resolved through, stand whatever elaboration says.
#[test]
fn a_refused_library_reports_its_lints_beside_the_refusal() {
    let root = mounted_project("refused-library-lints");
    write(
        &root,
        "b/lib.crs",
        "use /std/{Nat, Bool}\n\npub def one : Nat = \"a\";\n",
    );
    let diagnostics = diagnostics(
        &Judging::default(),
        Subject::Unit {
            scoped: mounted(&root),
        },
        &Overlay::default(),
        None,
        &mut |_| {},
    )
    .diagnostics;

    let severities = diagnostics
        .iter()
        .map(|diagnosis| diagnosis.severity)
        .collect::<Vec<_>>();
    assert_eq!(severities, [Severity::Error, Severity::Lint]);
    assert!(
        diagnostics[1]
            .rendered(&Style::plain())
            .contains("lib.crs:1:16"),
        "{}",
        diagnostics[1].rendered(&Style::plain())
    );
}

/// A library's ill-typed test is its own record, though no tail is compiled over the library's tests.
///
/// **The premise a question about a library rests on.** `curios test` compiles a library under a tail synthesized over its tests, and a question compiles no entry at all — which is sound only because that tail raises nothing of its own: a test's body is an item checked at `/std/Test` like any other, so a fault in one is the unit's refusal.
#[test]
fn a_library_reports_an_ill_typed_test_without_compiling_a_tail() {
    let root = mounted_project("library-test");
    write(
        &root,
        "b/lib.crs",
        "use /std/{Test}\n\ntest broken =>\n    Test/assert(\"it holds\", \"no\");\n",
    );
    let diagnostics = diagnostics(
        &Judging::default(),
        Subject::Unit {
            scoped: mounted(&root),
        },
        &Overlay::default(),
        None,
        &mut |_| {},
    )
    .diagnostics;

    let [report] = diagnostics.as_slice() else {
        panic!("one refusal, got {diagnostics:?}");
    };
    assert_eq!(report.severity, Severity::Error);
    assert!(
        report.rendered(&Style::plain()).contains("lib.crs:4:29"),
        "{}",
        report.rendered(&Style::plain())
    );
}

/// Elaboration recovers past a refusal, so a file with two answers with two — each an error at its own term — and a declaration reaching a refused one is not in the answer.
#[test]
fn every_refusal_in_a_broken_file_is_listed() {
    let reports = of(
        "def _a : /std/Nat = true;\ndef _b : /std/Nat = _a;\ndef _c : /std/Nat = false;\n/std/print(\"\")",
    );
    let [first, second] = reports.as_slice() else {
        panic!("two refusals, got {reports:?}");
    };

    assert_eq!(first.severity, Severity::Error);
    assert_eq!(second.severity, Severity::Error);
    assert_eq!(first.report.span().unwrap().line_column(), (1, 21));
    assert_eq!(second.report.span().unwrap().line_column(), (3, 21));
}

#[test]
fn a_goal_beside_a_refusal_keeps_its_goal_severity() {
    let reports = of("def _a : /std/Nat = true;\ndef _m : /std/Nat = ?;\n/std/print(\"\")");
    let [refusal, goal] = reports.as_slice() else {
        panic!("a refusal and a goal, got {reports:?}");
    };

    assert_eq!(refusal.severity, Severity::Error);
    assert_eq!(refusal.report.span().unwrap().line_column(), (1, 21));
    assert_eq!(goal.severity, Severity::Goal);
    assert_eq!(goal.report.span().unwrap().line_column(), (2, 21));
}

/// A withheld witness declaration reports nothing of its own, and neither do its consumers: the miss they would report is the withholding's consequence, and the withholding's cause is already in the answer.
///
/// **A withheld witness's key is poisoned as a refused one's is.** A *refused* witness registers before its body fails, so undoing it poisons its key in place and a consumer meeting the poison stays silent. A withheld one never registers, so unless its key is read and poisoned, one unreadable declaration answers with two records — the second at a declaration with nothing wrong with it, pointing away from the one that has.
#[test]
fn a_withheld_witness_leaves_its_consumers_silent() {
    let reports = of(concat!(
        "use /std/{Nat, Show, Str}\n\n",
        "pub struct Meters: pub Type { Nat }\n\n",
        "pub def label(m: Meters) -> Str => ;\n\n",
        "satisfy Show(Meters) {\n    show(m) => label(m),\n}\n\n",
        "pub def render(m: Meters) -> Str => Show/show(m);\n\n",
        "/std/print(\"\")\n",
    ));

    let [record] = reports.as_slice() else {
        panic!("one record, got {reports:?}");
    };
    assert_eq!(record.severity, Severity::Error);
    assert!(
        record.report.message().contains("expected: a term"),
        "{}",
        record.report.render()
    );
}

/// A parse failure inside one declaration is that declaration's record, and the file is read past it: the refusal after it is reported beside it, at its own term.
#[test]
fn a_broken_declaration_is_reported_beside_the_declarations_after_it() {
    let reports = of("def _a : /std/Nat = ;\ndef _c : /std/Nat = true;\n/std/print(\"\")");
    let [first, second] = reports.as_slice() else {
        panic!("two records, got {reports:?}");
    };

    assert_eq!(first.severity, Severity::Error);
    assert_eq!(first.report.span().unwrap().line_column().0, 1);
    assert_eq!(second.severity, Severity::Error);
    assert_eq!(second.report.span().unwrap().line_column(), (2, 21));
}
