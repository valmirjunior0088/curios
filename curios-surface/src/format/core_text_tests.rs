//! A file of Curios/Core formatted: laid out by the program's printer, its comments kept where they were written, and read without being checked.

use {
    super::{test_support::*, *},
    crate::{CoreFile, FormScope, ReadError, Refusal, to_core},
    curios_common::Source,
    curios_module::SYNTAX,
    std::path::{Path, PathBuf},
};

/// The canonical text of `text` read as a `.crsc`.
fn core_formatted(text: &str) -> String {
    match Formatted::from_source(
        &Source::held("a.crsc", text),
        WrittenIn::CoreText,
        Format::default(),
        &SYNTAX,
    )
    .expect("the file formats")
    {
        Formatted::Unchanged(text) | Formatted::Changed(text) => text,
    }
}

#[test]
fn every_form_of_core_text_is_laid_out_by_the_programs_printer() {
    let written = "\
#{rec = /Box}
induct /Box(A: Type): pub Type
| mk(x: A)
end
#{rec = /Box, polarities = [Pos]}
induct /Crate(A: Type): pub Type
| crate(x: A)
end
struct /Pair(A: Type): pub Type { fst: A, snd: A }
#{rec = /f}
def /f : (n: #NatType) -> #NatType = (n: #NatType) => #NatAdd(n, 1);
#{rec = /f}
def /g : #NatType = /f(0);
#{universe_context = {parameter_count = 1, constraints = [u + 1 <= w]}}
def /p : #{level = u} Type = (#{universes = {levels = [u]}} /f)(2);
test /held => 1;
def /m/witness~/std/ops/Add(Nat)#1 : (use w: /C()) -> #BoolType = /m/witness~3;
/Wit/w(#NatAdd(n, 1), #IoSuspend(T, #List(#HandleType, []), #List(#LatchType, []), cancel, rest), (#BoolType)(x), #{a = (x: T) => x} ((y: T) => y))
: Prop
";

    assert_eq!(core_formatted(written), EVERY_FORM);
    assert_eq!(
        Formatted::from_source(
            &Source::held("a.crsc", EVERY_FORM),
            WrittenIn::CoreText,
            Format::default(),
            &SYNTAX,
        ),
        Ok(Formatted::Unchanged(EVERY_FORM.to_string()))
    );
}

/// An entry that is a block opens on its own `let`, with no parentheses about it: no declaration begins so, which one written past a `def` shows.
#[test]
fn an_entry_that_opens_on_a_let_is_laid_out_as_the_block_it_is() {
    for declared in ["", "def /f: #NatType =\n    1;\n\n"] {
        assert_eq!(
            core_formatted(&format!("{declared}(let x: #NatType = 2; #NatAdd(x, 1))\n")),
            format!("{declared}let x: #NatType = 2;\n#NatAdd(x, 1)\n")
        );
    }
}

/// `_` under a decorator stands where a field or a concept's edge has no label and its binder states something, and formats as it was written: the tree holds the wildcard, and the printer writes what the tree holds.
#[test]
fn a_wildcard_under_a_decorator_is_written_back() {
    let written = "\
struct /Pair(A: Type): pub Type {
    fst: A,
    #{proof = true} _: A,
}

concept /Shown(A: Type): pub Type {
    use #{proof = true} _: /Eq(A),
    show: A,
}
";

    assert_eq!(core_formatted(written), written);
}

/// A decorator states the fields of the operand it is written before, a primary with its call chain: under a call the head is parenthesized, and a larger term under the decorator, so neither reads back as another node's fields.
#[test]
fn a_decorators_operand_keeps_the_parentheses_that_bound_it() {
    for text in [
        "(#{a = 1} /f)(x)\n",
        "#{a = 1} /f(x)\n",
        "#{a = 1} ((x: T) => x)\n",
        "(#BoolType)(x)\n",
        "#{a = 1} (#{b = 2} x)\n",
    ] {
        assert_eq!(core_formatted(text), text);
    }
}

/// A comment is placed by the source text, as a program's is: one above an item stays above it, one riding a line stays on it, and one before the entry stays before it.
#[test]
fn a_comment_keeps_its_place_in_core_text() {
    let written = "\
-- Before the first item.
induct /Box(A: Type): pub Type
| mk(x: A) -- riding a case
end
def /p : Prop = /q; -- riding a definition
-- Before the entry.
/p
";

    assert_eq!(
        core_formatted(written),
        "\
-- Before the first item.
induct /Box(A: Type): pub Type
| mk(x: A) -- riding a case
end

def /p: Prop =
    /q; -- riding a definition

-- Before the entry.
/p
"
    );
}

/// The formatter reads a `.crsc` and checks nothing: a decorator setting a field no node holds is refused by the reader and laid out all the same.
#[test]
fn a_file_its_reader_refuses_is_formatted_all_the_same() {
    let written = "#{surplus = 1} def /x : Type = Type;\n";
    let file = written.parse::<CoreFile>().expect("the file parses");

    assert!(matches!(
        to_core(&file, &FormScope::over(SYNTAX, [])),
        Err(ReadError { refusal: Refusal::UnknownField(field), .. }) if field == "surplus"
    ));
    assert_eq!(
        core_formatted(written),
        "#{surplus = 1}\ndef /x: Type =\n    Type;\n"
    );
}

/// Curios/Core is told from a program by the path it was read from: the same text read from a `.crs` is a program, which writes no decorator.
#[test]
fn core_text_is_read_where_the_path_says_so() {
    let refusal = Formatted::from_source(
        &Source::held("a.crs", "#{a = 1} x\n"),
        WrittenIn::Program,
        Format::default(),
        &SYNTAX,
    )
    .expect_err("a program writes no decorator")
    .render();

    assert!(refusal.contains("obtained: `#`"), "{refusal}");
}

/// Every `.crsc` under `directory`, skipping the directories [`skipped`] names, as [`collect_sources`] skips them.
fn core_text_files(directory: &Path, files: &mut Vec<PathBuf>) {
    for entry in std::fs::read_dir(directory).expect("the tree is readable") {
        let path = entry.expect("a readable entry").path();
        if path.is_dir() {
            if !skipped(&path) {
                core_text_files(&path, files);
            }
        } else if path
            .extension()
            .is_some_and(|extension| extension == "crsc")
        {
            files.push(path);
        }
    }
}

/// **The Curios/Core the tree holds is written as `curios format` writes it**, as its programs are: the board's witnesses.
#[test]
fn every_file_of_core_text_the_tree_holds_is_canonically_formatted() {
    let mut files = Vec::new();
    core_text_files(
        &Path::new(env!("CARGO_MANIFEST_DIR")).join(".."),
        &mut files,
    );
    let wrong = files
        .iter()
        .filter_map(
            |path| match Formatted::from_path(path, Format::default(), &SYNTAX) {
                Ok((_, Formatted::Unchanged(_))) => None,
                Ok((_, Formatted::Changed(_))) => {
                    Some(format!("{}: not canonical", path.display()))
                }
                Err(refusal) => Some(format!(
                    "{}: {refusal}",
                    path.display(),
                    refusal = refusal.render()
                )),
            },
        )
        .collect::<Vec<_>>();

    assert!(!files.is_empty(), "the tree holds Curios/Core");
    assert!(
        wrong.is_empty(),
        "{} of these files are not as `curios format` writes them:\n  {}\n\nrun `cargo curios format <file>` on each",
        wrong.len(),
        wrong.join("\n  ")
    );
}

/// A block that ends in a block is two of Core's nodes, and the parentheses around the second are all that tells them from one run of statements, so they are written back.
#[test]
fn a_block_that_ends_in_a_block_keeps_its_parentheses() {
    let once = core_formatted("def /f: #NatType = let x: #NatType = 1; (let y: #NatType = 2; y);");

    assert!(once.contains("(\n"), "{once}");
    assert_eq!(core_formatted(&once), once);
}
