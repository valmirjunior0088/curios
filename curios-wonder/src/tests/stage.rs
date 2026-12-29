//! What `wonder --stage` answers: a rung the driver reached is an answer whatever stopped the program after it, and a rung it never reached is a refusal carrying what stopped it; beside `--name`, the declaration's part of a rung a unit has and nothing else.

use {
    crate::*,
    curios_common::{Authored, Qualifier, RootKind, Source, SourceName},
    curios_core::Global,
    curios_pipeline::{Judging, PartRung, Rung, UnitRung},
    curios_surface::{Overlay, RootSource, ScopedUnit, WrittenIn},
    std::path::Path,
};

/// One rung of `program`, asked for the way the one-shot transport asks: what the asker was handed, beside what the query answered.
fn rung(asked: Rung, text: &str) -> Result<(String, crate::Rendering), crate::Refusal> {
    let mut handed = String::new();
    let reached = crate::stage(
        &Judging::default(),
        Subject::Entry {
            units: Vec::new(),
            origin: Origin::Text {
                source: Source::named(SourceName::stdin(), text),
                written: WrittenIn::Program,
            },
            declares: None,
            package: None,
        },
        &Overlay::default(),
        None,
        asked,
        |rung| handed.push_str(rung),
        &mut |_| {},
    );

    reached.map(|rendering| (handed, rendering))
}

const REFUSED_LATER: &str = "use /std/{Nat}\ndef x : Nat = true;\n/std/print(\"ok\\n\")";

/// A rung the driver emitted is an answer, and a failure *after* it does not unmake one. Asking for `core` on a program that fails to elaborate is asking what the lowering produced, which is most of the reason to ask at all.
#[test]
fn a_rung_reached_before_the_failure_is_still_answered() {
    for asked in [UnitRung::Text, UnitRung::Core] {
        let name = Rung::Unit(asked).name();
        let (handed, rendering) = rung(Rung::Unit(asked), REFUSED_LATER)
            .unwrap_or_else(|_| panic!("{name} was observed before the refusal"));
        assert!(!handed.is_empty(), "{name} rendered nothing");
        assert!(
            !rendering.diagnostics.is_empty(),
            "{name} lost the diagnostics that stopped the compilation"
        );
    }
}

/// The other side of the same boundary: a rung the program never reached has not been answered, and stays a refusal. `anf` sits past elaboration, which is where this program stops.
#[test]
fn a_rung_the_program_never_reached_is_refused() {
    let refusal = rung(Rung::Part(PartRung::Anf), REFUSED_LATER).expect_err("anf is never reached");
    assert!(
        matches!(refusal, crate::Refusal::Unanswered(crate::Unanswered::Diagnostics(diagnostics)) if !diagnostics.is_empty()),
        "expected the refusal to carry what stopped the program"
    );
}

/// A program that compiles answers with nothing beside the rendering, so the added channel stays empty on the ordinary path.
#[test]
fn a_rung_of_a_program_that_compiles_carries_no_diagnostics() {
    let (_, rendering) =
        rung(Rung::Unit(UnitRung::Core), "/std/print(\"hi\\n\")").expect("core is reached");
    assert!(rendering.diagnostics.is_empty());
}

/// A library has the rungs a unit has, each reprinting what the unit holds of it. A rung past them is no unit's, since from `anf` on a program's entry roots what is rendered, so none is asked of a library ([`UnitRung`]).
#[test]
fn a_library_is_reprinted_at_each_rung_a_unit_has() {
    const LIBRARY: &str = "use /std/{Nat}\npub def answer: Nat = 42;\n";
    let file = Path::new("answers.crs");
    let overlay = Overlay::of([(file.to_path_buf(), LIBRARY.to_string())]);
    let rung = |asked: UnitRung| {
        let library = RootSource::supplied_module("answers", &Source::held("answers.crs", LIBRARY))
            .expect("the text is written as a module");

        crate::unit_stage(
            &Judging::default(),
            ScopedUnit {
                scope: Vec::new(),
                unit: library,
            },
            &Origin::File(file.to_path_buf()),
            &overlay,
            None,
            asked,
            &mut |_| {},
        )
    };

    for asked in [UnitRung::Text, UnitRung::Core, UnitRung::CoreElab] {
        let name = Rung::Unit(asked).name();
        let reprinted = rung(asked).unwrap_or_else(|_| panic!("{name} is a unit's rung"));
        let text = reprinted.text;
        assert!(text.contains("answer"), "{name} reprinted {text:?}");
        assert!(reprinted.diagnostics.is_empty(), "{name}");
    }
}

/// An item the parser could not read is told beside each rung reached with it, as what stops a program is told beside a program's: `text` prints it as written, `core` holds nothing of it, and the rung elaboration makes is refused with it. `text` reprints one file, and tells the items of that file.
#[test]
fn an_item_that_was_not_read_is_told_beside_a_units_rungs() {
    const HEADER: &str =
        "pub mod area\npub def broken: /std/Nat = ;\npub def answer: /std/Nat = 42;\n";
    const AREA: &str = "pub mod inner { pub def lost: /std/Nat = ; }\npub def one: /std/Nat = 1;\n";
    let directory = Path::new("answers");
    let overlay = Overlay::of([
        (directory.join("lib.crs"), HEADER.to_string()),
        (directory.join("area.crs"), AREA.to_string()),
    ]);
    let rung = |asked: UnitRung, file: &str| {
        crate::unit_stage(
            &Judging::default(),
            ScopedUnit {
                scope: Vec::new(),
                unit: RootSource::mounted(
                    "answers",
                    RootKind::Ordinary,
                    directory.join("lib.crs"),
                    directory.to_path_buf(),
                ),
            },
            &Origin::File(directory.join(file)),
            &overlay,
            None,
            asked,
            &mut |_| {},
        )
    };
    let reached = |asked, file: &str| {
        let reprinted = rung(asked, file).unwrap_or_else(|_| panic!("{file} is reprinted"));

        (reprinted.text, reprinted.diagnostics.len())
    };

    let (header, told) = reached(UnitRung::Text, "lib.crs");
    assert!(header.contains("pub def broken: /std/Nat = ;"), "{header}");
    assert_eq!(told, 1);
    let (area, told) = reached(UnitRung::Text, "area.crs");
    assert!(area.contains("pub def lost: /std/Nat = ;"), "{area}");
    assert_eq!(told, 1);
    let (core, told) = reached(UnitRung::Core, "lib.crs");
    assert!(core.contains("/answers/answer"), "{core}");
    assert!(core.contains("/answers/area/one"), "{core}");
    assert!(!core.contains("broken") && !core.contains("lost"), "{core}");
    assert_eq!(told, 2);

    let Err(Unanswered::Diagnostics(told)) = rung(UnitRung::CoreElab, "lib.crs") else {
        panic!("a unit holding an unread item is compiled to no module");
    };
    assert_eq!(told.len(), 2);
}

/// A library's `core` rung is its lowering, made over the units before it: the library is lowered and compiled nowhere, and what is printed is the lowering, what only lowering writes in the program's spelling.
#[test]
fn a_librarys_core_rung_lowers_it_and_compiles_nothing() {
    const LIBRARY: &str = "use /std/{Nat}\npub def answer: Nat = 40 + 2;\n";
    let file = Path::new("answers.crs");
    let overlay = Overlay::of([(file.to_path_buf(), LIBRARY.to_string())]);
    let library = RootSource::supplied_module("answers", &Source::held("answers.crs", LIBRARY))
        .expect("the text is written as a module");
    let mut compiled = Vec::new();

    let printed = crate::unit_stage(
        &Judging::default(),
        ScopedUnit {
            scope: Vec::new(),
            unit: library,
        },
        &Origin::File(file.to_path_buf()),
        &overlay,
        None,
        UnitRung::Core,
        &mut |progress| {
            if let curios_pipeline::Progress::Compiling { unit: prefix, .. } = progress {
                compiled.push(prefix.join());
            }
        },
    )
    .unwrap_or_else(|_| panic!("core is a unit's rung"));

    let printed = printed.text;
    assert!(compiled.is_empty(), "{compiled:?}");
    assert!(printed.contains("answer"), "{printed}");
    assert!(printed.contains("40 + 2"), "{printed}");
}

/// A program of two declarations, `twice` holding a lambda and `other` beside it.
const TWO: &str = "use /std/{Nat}\n\ndef twice(n: Nat) -> Nat =>\n    let step = (k: Nat) => k + n;\n    step(step(n));\n\ndef other(n: Nat) -> Nat => n + 1;\n\n/std/print(\"ok\\n\")\n";

/// `program`, asked about as the one-shot transport asks.
fn subject(program: &str) -> Subject {
    Subject::Entry {
        units: Vec::new(),
        origin: Origin::Text {
            source: Source::named(SourceName::stdin(), program),
            written: WrittenIn::Program,
        },
        declares: None,
        package: None,
    }
}

/// The declaration at `path`'s part of the unit's rung `rung` of `program`, asked the way the one-shot transport asks.
fn unit_part(
    rung: UnitRung,
    program: &str,
    path: &[&str],
) -> Result<String, crate::UnitPartRefusal> {
    crate::named_unit_stage(
        &Judging::default(),
        subject(program),
        &Global::Authored(
            Authored::read(Qualifier::from(path.to_vec())).expect("a declaration's path"),
        ),
        rung,
        &Overlay::default(),
        None,
        &mut |_| {},
    )
    .map(|described| described.expect("the path names a declaration").1)
}

/// The declaration at `path`'s part of the rung past a unit's `rung` of `program`, asked the way the one-shot transport asks.
fn part(rung: PartRung, program: &str, path: &[&str]) -> Result<String, crate::PartRefusal> {
    crate::named_part(
        &Judging::default(),
        subject(program),
        &Global::Authored(
            Authored::read(Qualifier::from(path.to_vec())).expect("a declaration's path"),
        ),
        rung,
        &Overlay::default(),
        None,
        &mut |_| {},
    )
    .map(|described| described.expect("the path names a declaration").1)
}

/// At each of a unit's rungs, the program's own declaration is printed and its neighbour is not.
#[test]
fn a_programs_own_declaration_is_its_part_of_each_rung_a_unit_has() {
    for asked in [UnitRung::Text, UnitRung::Core, UnitRung::CoreElab] {
        let name = Rung::Unit(asked).name();
        let printed =
            unit_part(asked, TWO, &["twice"]).unwrap_or_else(|_| panic!("{name} is answered"));

        assert!(printed.contains("twice"), "{name}: {printed}");
        assert!(!printed.contains("other"), "{name}: {printed}");
    }
}

/// The declaration at `path`'s part of the unit's rung `rung` of the library `text`, mounted at `answers`, asked the way the one-shot transport asks.
fn library_part(
    rung: UnitRung,
    text: &str,
    path: &[&str],
) -> Result<String, crate::UnitPartRefusal> {
    let unit = RootSource::supplied_module("answers", &Source::held("answers.crs", text))
        .expect("the text is written as a module");

    crate::named_unit_stage(
        &Judging::default(),
        Subject::Unit {
            scoped: ScopedUnit {
                scope: Vec::new(),
                unit,
            },
        },
        &Global::Authored(
            Authored::read(Qualifier::from(path.to_vec())).expect("a declaration's path"),
        ),
        rung,
        &Overlay::default(),
        None,
        &mut |_| {},
    )
    .map(|described| described.expect("the path names a declaration").1)
}

/// A library's own declaration answers as a program's does, off the library's lowering and its elaborated module.
#[test]
fn a_librarys_own_declaration_is_its_part_of_each_rung_a_unit_has() {
    const LIBRARY: &str = "use /std/{Nat}\npub def answer: Nat = 42;\npub def other: Nat = 7;\n";
    for asked in [UnitRung::Text, UnitRung::Core, UnitRung::CoreElab] {
        let name = Rung::Unit(asked).name();
        let printed = library_part(asked, LIBRARY, &["answers", "answer"])
            .unwrap_or_else(|_| panic!("{name} is answered"));

        assert!(printed.contains("answer"), "{name}: {printed}");
        assert!(!printed.contains("other"), "{name}: {printed}");
    }
}

/// A declaration of a unit in scope is answered at `core-elab` off that unit, whatever state the subject is in: over a library, and over a program, that does not check. The control is the subject's own declaration, which only its check elaborates.
#[test]
fn a_declaration_in_scope_is_answered_over_a_subject_that_does_not_check() {
    const LIBRARY: &str = "pub def answer: /std/Nat = true;\n";
    let program = format!("{LIBRARY}\n/std/print(\"ok\")\n");
    let not = ["std", "Bool", "not"];

    for (part, own) in [
        (
            library_part(UnitRung::CoreElab, LIBRARY, &not),
            library_part(UnitRung::CoreElab, LIBRARY, &["answers", "answer"]),
        ),
        (
            unit_part(UnitRung::CoreElab, &program, &not),
            unit_part(UnitRung::CoreElab, &program, &["answer"]),
        ),
    ] {
        let part = part.expect("a unit in scope answers for its own");
        assert!(part.contains("/std/Bool/not"), "{part}");
        assert!(matches!(own, Err(crate::UnitPartRefusal::Unanswered(_))));
    }
}

/// A declaration of a unit in scope is printed as that unit was elaborated, and refused at `core`, which is the subject's own lowering: a unit in scope keeps none.
#[test]
fn a_declaration_in_scope_is_its_units_elaborated_part_and_has_no_core() {
    let elaborated =
        unit_part(UnitRung::CoreElab, TWO, &["std", "Bool", "not"]).expect("core-elab is answered");
    assert!(elaborated.contains("/std/Bool/not"), "{elaborated}");
    assert!(!elaborated.contains("/std/Bool/and"), "{elaborated}");

    assert!(matches!(
        unit_part(UnitRung::Core, TWO, &["std", "Bool", "not"]),
        Err(crate::UnitPartRefusal::Kept { .. })
    ));
}

/// A program reading `n` from its arguments, so nothing folds away: `count` a tail recursion the optimizer makes a loop of in its caller, and `fib` a recursion of two calls, which stays a function of its own.
const RECURSIONS: &str = "use /std/{Str, Nat, List, Option, Result, Io, Proc, Fmt}

def count(k: Nat, acc: Nat) -> Nat =>
    match k | 0 => acc | p + 1 => count(p, acc + p) end;

def fib(n: Nat) -> Nat =>
    match n | 0 => 0 | p + 1 => match p | 0 => 1 | q + 1 => fib(p) + fib(q) end end;

def execute() -> Io/Try(Str, {}) =>
    let arguments = Proc/args()!;
    let bytes = Option/to_result(List/first(arguments), \"no input\")!;
    let s = Result/map_failure(Str/try_of_bytes(bytes), (_) => \"invalid utf-8\")!;
    let n = Option/to_result(Nat/try_of_str(Str/trim(s)), \"bad input\")!;
    let () = Fmt/print(\"%\\n\")(count(n, 0))!;
    let () = Fmt/print(\"%\\n\")(fib(n))!;
    Io/Try/pure(());

execute()
";

/// Past a unit's rungs, a declaration's part is what the rung holds of its lineages: a function kept on every rung prints on each, and a neighbour's code does not.
#[test]
fn each_rung_past_core_prints_the_declarations_part_and_nothing_else() {
    for asked in [
        PartRung::Anf,
        PartRung::AnfOptm,
        PartRung::Cps,
        PartRung::CpsOptm,
        PartRung::Wasm,
    ] {
        let name = Rung::Part(asked).name();
        let printed =
            part(asked, RECURSIONS, &["fib"]).unwrap_or_else(|_| panic!("{name} is answered"));

        assert!(printed.contains("/fib"), "{name}: {printed}");
        assert!(!printed.contains("/count"), "{name}: {printed}");
    }
}

/// A declaration the optimizer made a loop of in its caller is answered at `cps-optm` with that loop, under the header of the function it stands in, and `…` for what that function's body holds besides.
#[test]
fn a_loop_made_of_a_declaration_is_answered_under_the_function_it_stands_in() {
    let printed = part(PartRung::CpsOptm, RECURSIONS, &["count"]).expect("cps-optm is answered");

    assert!(printed.contains("cont ~k"), "{printed}");
    assert!(printed.contains("$/count("), "{printed}");
    assert!(printed.contains("…"), "{printed}");
}
