use super::*;

/// A text's form is read off the text in its dialect: declarations alone are a module, a final term after them makes a program, and a text that does not parse is a program, whose own reading reports what is wrong with it. A Curios text is read past its broken items, as its compilation reads it, so one of them between whole declarations leaves a module a module; one that stands last leaves a program, since the text it skipped may hold the final term.
#[test]
fn a_text_is_a_module_when_no_final_term_follows_its_declarations() {
    let form = |text: &str, written| Form::of(&Source::held(Path::new("probe"), text), written);

    assert_eq!(
        form("pub def w : /std/Str = \"a\";\n", WrittenIn::Program),
        Form::Module
    );
    assert_eq!(form("", WrittenIn::Program), Form::Module);
    assert_eq!(
        form(
            "pub def w : /std/Str = \"a\";\n/std/print(w)\n",
            WrittenIn::Program
        ),
        Form::Program
    );
    assert_eq!(form("def w : = ;\n", WrittenIn::Program), Form::Program);
    for (text, expected) in [
        (
            "def a : /std/Nat = (1 +;\npub def w : /std/Str = \"a\";\n",
            Form::Module,
        ),
        (
            "def a : /std/Nat = (1 +;\npub def w : /std/Str = \"a\";\ndef c : /std/Nat = );\npub def d : /std/Nat = 4;\n",
            Form::Module,
        ),
        (
            "pub def w : /std/Str = \"a\";\ndef a : /std/Nat = (1 +;\n",
            Form::Program,
        ),
        (
            "pub def w : /std/Str = \"a\";\ndef a : /std/Nat = (1 +;\n/std/print(w)\n",
            Form::Program,
        ),
        (
            "def a : /std/Nat = (1 +;\npub def w : /std/Str = \"a\";\n/std/print(w)\n",
            Form::Program,
        ),
    ] {
        assert_eq!(form(text, WrittenIn::Program), expected, "{text}");
    }

    // As `--stage core-elab` prints a declaration of a program.
    let declared = "def /double: (n: #NatType) -> #NatType =\n    (n: #NatType) =>\n        (#{field = Struct(/std/ops/Add, 0)} /std/Nat/witness~/std/ops/Add(Nat).0)(n, n);\n";
    assert_eq!(form(declared, WrittenIn::CoreText), Form::Module);
    assert_eq!(
        form(
            &format!("{declared}\n/std/Bool/True/True()\n"),
            WrittenIn::CoreText
        ),
        Form::Program
    );
    assert_eq!(form("", WrittenIn::CoreText), Form::Module);
    assert_eq!(
        form("/std/Bool/True/True()\n", WrittenIn::CoreText),
        Form::Program
    );
    assert_eq!(
        form("pub def w : /std/Str = \"a\";\n", WrittenIn::CoreText),
        Form::Program
    );
}
