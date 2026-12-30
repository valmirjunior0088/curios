//! A closing term put at `False`, through the real checkers, over the prelude: a program to both, Curios/Core to the certifier alone, and a subject that does not read put to neither.

use {super::*, curios_common::Source, curios_prelude::with_prelude, curios_surface::SYNTAX};

/// A recursion graded below its argument by what a payload returns of its scrutinee: the program witness of a fixed ticket, which the elaborator refuses while it builds the module.
const PAYLOAD_RETURNS: &str = "use /std/Bool/{False}

induct Bad: Prop
| c(f: (A: Prop) -> (A) -> A)
end

def bad(b: Bad) -> False =>
    match b | c(f) => bad(f(Bad)(b)) end;

bad(Bad/c((A) => (x) => x))
";

/// A recursion handing its own proof back below the index its target refined: the Curios/Core witness of a fixed ticket, which the certifier refuses.
const REFINED_INDEX: &str = "induct /Wit: pub Prop
| base()
| w(inner: #{node = InductType} /Wit())
end

induct /Q: (i: #{node = InductType} /Wit()) -> pub Prop
| c(v: #{node = InductType} /Wit()): (#{node = Variant} /Wit/w(v))
end

#{rec = /f}
def /f: (w0: #{node = InductType} /Wit(), q: #{node = InductType} /Q()(w0)) -> /std/Bool/False =
    (w02: #{node = InductType} /Wit(), q2: #{node = InductType} /Q()(w02)) =>
        #{goal = /std/Bool/False, cases = {family = /Q}} match q2 | c(v) => /f(v, q2) end;
/f(#{node = Variant} /Wit/base(), #{node = Variant} /Q/c(#{node = Variant} /Wit/base()))
";

/// The program `text` put at `False` over the prelude.
fn program(text: &str) -> Result<Put, CompileError> {
    let entrypoint = text.parse::<Entrypoint>().expect("the program parses");
    with_prelude(|prelude| {
        put_program(
            &Judging::default(),
            Predecessors::over(prelude),
            &SYNTAX,
            &entrypoint,
            &RootSource::none(),
        )
    })
}

/// The Curios/Core `text` put at `False` over the prelude.
fn core_text(text: &str) -> Result<Option<Put>, CompileError> {
    with_prelude(|prelude| {
        put_core_text(
            &Judging::default(),
            Predecessors::over(prelude),
            &SYNTAX,
            &Source::inline(text),
        )
    })
}

/// A program the elaborator built a module of, which the certifier refuses, is told as the certifier's refusal alone, by its own error. A program is one by a proof it takes at another instance than the one its size is of (`curios_cert::Error::SizeMoved`), or by a fault of a checker's; a text the certifier refuses stands here for the module of one.
#[test]
fn a_program_the_certifier_alone_refuses_names_its_refusal() {
    let put = Put {
        asked: Checker::PROGRAM,
        ..core_text(REFINED_INDEX)
            .expect("the text reads")
            .expect("the text closes with a term")
    };
    let said = put.to_string();

    assert_eq!(put.said(Checker::Elaborator), "admitted");
    assert_eq!(put.said(Checker::Certifier), "refused");
    assert!(
        said.starts_with("refused at `False`\n")
            && said.contains("└─ [refused] by certifier `NoValue` in `/f`"),
        "{said}"
    );
}

/// A program the elaborator refuses while it builds the module reaches no certifier, and says so.
#[test]
fn a_program_refused_while_it_is_built_reaches_no_certifier() {
    let put = program(PAYLOAD_RETURNS).expect("the program lowers");

    assert_eq!(put.said(Checker::Elaborator), "refused");
    assert_eq!(put.said(Checker::Certifier), "not asked");
    assert!(
        put.to_string()
            .contains("└─ [refused] by elaborator `UniverseInconsistency` in `/bad`"),
        "{put}"
    );
}

/// Curios/Core is put to the certifier alone, which names its refusal.
#[test]
fn core_text_is_put_to_the_certifier_alone() {
    let put = core_text(REFINED_INDEX)
        .expect("the text reads")
        .expect("the text closes with a term");

    assert_eq!(put.asked, Checker::CORE_TEXT);
    assert_eq!(put.said(Checker::Certifier), "refused");
    assert!(
        put.to_string()
            .contains("└─ [refused] by certifier `NoValue` in `/f`"),
        "{put}"
    );
    let said = put.to_string();
    assert!(
        said.contains("a recursion not shown to end states no value of")
            && said.contains("-> False`"),
        "{put}"
    );
}

/// A subject that does not lower or read is put to no checker, and a text closing with no term is no proof.
#[test]
fn a_subject_that_does_not_read_is_put_to_no_checker() {
    let refusal = program("use /std/{Nope}\n0\n").unwrap_err().to_string();
    assert!(refusal.contains("`/std` has no `Nope`"), "{refusal}");
    let refusal = core_text("let").unwrap_err().to_string();
    assert!(refusal.contains("syntax error"), "{refusal}");
    assert!(matches!(core_text("def /m/x : #NatType = 0;\n"), Ok(None)));
}
