//! The words a declaration may not take as its name, a keyword, one that begins with a digit or `_`, the ones the grammar spells itself, and the contextual and retired words that stay identifiers.

use {
    crate::*,
    curios_common::{Keyword, Standing},
};

// The declaring and the referring side agree on what a name is: `parse_name` refuses a keyword segment in a path, so a declaration may not bind one either — bound, it names something no later reference can spell.
//
// The refusal is committed at a declaration's own name, which is what makes it the report. Uncommitted it is a word another reading may take, and the first form that tried it is told instead.
#[test]
fn a_reserved_keyword_cannot_name_a_declaration() {
    let error = "let match : Nat = 1;".parse::<Module>().unwrap_err();
    assert!(
        error.format().contains("`match` is a reserved keyword"),
        "{}",
        error.format()
    );
}

#[test]
fn a_reserved_keyword_cannot_name_a_use_selector() {
    let error = "use /std/{end}".parse::<Module>().unwrap_err();
    assert!(
        error.format().contains("`end` is a reserved keyword"),
        "{}",
        error.format()
    );
}

// The refusal reaches every declaring form, not only the one it was found through.
#[test]
fn a_reserved_keyword_cannot_name_an_induct_a_struct_or_a_module() {
    for source in [
        "induct end : Type\nend",
        "struct use : Type { n : Type }",
        "mod true {\n}",
    ] {
        let error = source.parse::<Module>().unwrap_err();
        assert!(
            error.format().contains("is a reserved keyword"),
            "{source}: {}",
            error.format()
        );
    }
}

// A word that begins with a digit is read as a number wherever a term stands, so a declaration of one binds what no reference can spell, as a keyword's would.
#[test]
fn a_word_that_begins_with_a_digit_cannot_name_a_declaration() {
    for (source, word) in [
        ("let 5 = 3;", "5"),
        ("let 2x : Nat = 4;", "2x"),
        ("let 0x10 = 1;", "0x10"),
        ("induct 3d : Type\nend", "3d"),
        ("struct 1st : Type { n : Type }", "1st"),
        ("mod 2d\nend", "2d"),
        ("use /std/{5}", "5"),
    ] {
        let error = source.parse::<Module>().unwrap_err();
        assert!(
            error.format().contains(&format!(
                "`{word}` begins with a digit, so it cannot be a name"
            )),
            "{source}: {}",
            error.format()
        );
    }
}

// A binder is a name too, and so are a field's label and a constructor's: the refusal stands where each is read, a lambda's parameter held until its arrow says the list is one.
#[test]
fn a_word_that_begins_with_a_digit_cannot_be_a_binder_or_a_label() {
    for (source, word) in [
        ("let f : (Nat) -> Nat = (7) => 7 + 1;", "7"),
        ("let f : (Nat) -> Nat = (7: Nat) => 7 + 1;", "7"),
        ("let f : (Nat, Nat) -> Nat = (a, 2b) => a;", "2b"),
        ("let f(9: Nat) -> Nat => 9;", "9"),
        ("struct P : Type { 1st : Nat }", "1st"),
        ("induct T : Type | 2nd(Nat) end", "2nd"),
        ("let g : Nat = let 3 = 1; 2;", "3"),
    ] {
        let error = source.parse::<Module>().unwrap_err();
        assert!(
            error.format().contains(&format!(
                "`{word}` begins with a digit, so it cannot be a name"
            )),
            "{source}: {}",
            error.format()
        );
    }
}

// `_` stands where a name would and is none, so nothing is declared by it and no field labelled with it, whatever is declared and whether or not it is `pub`: a name bound by it is one its writer meant for nothing, and another could write. The refusal says what the word would have named.
#[test]
fn an_underscore_names_no_declaration_and_labels_no_field() {
    let definition = "`_` is no definition's name";
    let declaration = "`_` is no declaration's name";
    let field = "`_` is no field's name";
    let constructor = "`_` is no constructor's name";
    for (source, refusal) in [
        ("let _ : Nat = 4;", definition),
        ("pub let _ : Nat = 4;", definition),
        ("--- A claim.\nlet _ : Nat = 4;", definition),
        ("let _(n : Nat) -> Nat => n;", definition),
        ("mod m { let _ : Nat = 4; }", definition),
        ("struct _ : Type { n : Nat }", declaration),
        ("pub struct _ : pub Type { n : Nat }", declaration),
        ("induct _ : Type\nend", declaration),
        ("induct T : Type | _(Nat) end", declaration),
        ("concept _(A : Type) : Type { show : A }", declaration),
        ("concept Show(A : Type) : Type { _ : A }", declaration),
        ("mod _ { let a : Nat = 1; }", declaration),
        ("foreign _(Nat) -> Nat;", declaration),
        ("test _ => Test/assert(true);", declaration),
        ("use m/{_}", declaration),
        ("satisfy Show(Nat) { _ = 1 }", "`_` is no method's name"),
        ("satisfy Show(Nat) { _(n) => n }", "`_` is no method's name"),
        ("struct P : Type { _ : Nat }", field),
        ("struct P : Type { _(n : Nat) -> Nat }", field),
        ("let P : Type = {_ : Nat, x : Nat};", field),
        ("let p : P = (_ = 1, x = 2);", field),
        ("let p : P = (_(n) => n, 2);", field),
        ("let p : P = P { _ = 1 };", field),
        ("let f(p : P) -> Nat => let (_ = a, x = b) = p; a;", field),
        (
            "let f(p : P) -> Nat => match p | P { _ = a } => a end;",
            field,
        ),
        (
            "let f(t : T) -> Nat => match t | _(n) => n end;",
            constructor,
        ),
    ] {
        let error = source.parse::<Module>().unwrap_err();
        assert!(
            error.format().contains(refusal),
            "{source}: {}",
            error.format()
        );
    }
}

// `_` stays what binds nothing, in a parameter, a payload, a pattern and a local `let`, and begins a name as any letter does.
#[test]
fn an_underscore_still_stands_where_nothing_is_bound() {
    for source in [
        "let f(_ : Nat, @_ : Nat) -> Nat => let _ = 1; let _ : Nat = 2; 3;",
        "let f : (_ : Nat) -> Nat = (_) => 1;",
        "let f(p : P) -> Nat => let (_, x) = p; x;",
        "let f(p : P) -> Nat => let (a = _, b = x) = p; x;",
        "let f(t : T) -> Nat => match t | mk(_, n) => n | _ => 0 end;",
        "induct T : Type | mk(_ : Nat, @_ : Nat) end",
        "let _held : Nat = 1;",
        "let __ : Nat = 1;",
        "struct P : Type { _x : Nat }",
        "let p : P = (_x = 1, 2);",
    ] {
        if let Err(error) = source.parse::<Module>() {
            panic!("{source}\n{}", error.format());
        }
    }
}

// A program's final term may open with a `let` that binds nothing, one that states its type among them, so there `_` ends the items, where a module, which holds no term, refuses it.
#[test]
fn a_let_on_an_underscore_opens_a_programs_final_term() {
    for source in [
        "let _ = f(1); 2",
        "let _ : Nat = f(1); 2",
        "let _(n : Nat) -> Nat => n; 2",
        "let x : Nat = 1; let _ : Nat = x; let y : Nat = 2; y",
    ] {
        let entrypoint = match source.parse::<Entrypoint>() {
            Ok(entrypoint) => entrypoint,
            Err(error) => panic!("{source}\n{}", error.format()),
        };
        assert_eq!(
            entrypoint.module.items.len(),
            source.matches("let x").count(),
            "{source}"
        );
    }
    let report = "pub let _ : Nat = 1; 2"
        .parse::<Entrypoint>()
        .unwrap_err()
        .format();
    assert!(report.contains("`_` is no definition's name"), "{report}");
}

// A parenthesized number is a term where no arrow follows it, which the held refusal of a lambda's parameter leaves alone.
#[test]
fn a_parenthesized_number_is_a_term_where_no_arrow_follows() {
    for source in ["let n : Nat = (7);", "let p : {Nat, Nat} = (7, 8);"] {
        if let Err(error) = source.parse::<Module>() {
            panic!("{source}\n{}", error.format());
        }
    }
}

#[test]
fn a_path_takes_no_segment_that_begins_with_a_digit() {
    for (source, path) in [
        ("let x : Nat = Shapes/2d/area;", "Shapes/2d/area"),
        ("use /std/2d/{x}", "std/2d"),
    ] {
        let error = source.parse::<Module>().unwrap_err();
        assert!(
            error.format().contains(&format!(
                "the path `{path}` contains a segment that begins with a digit"
            )),
            "{source}: {}",
            error.format()
        );
    }
}

// A path's refusal is the report wherever the path stands, a list's item included: past its second segment the text is only ever a path, so the list does not take the refused item for its end and name its bracket.
#[test]
fn a_path_refused_in_a_list_is_reported_as_the_path() {
    for (source, refusal) in [
        (
            "let a : Bool = f(Bool/true);",
            "the path `Bool/true` contains a reserved keyword",
        ),
        (
            "let b : {Nat, Bool} = (1, Bool/true);",
            "the path `Bool/true` contains a reserved keyword",
        ),
        (
            "induct G : (b : Bool) -> Type | mk(u : Nat) : (Bool/true) end",
            "the path `Bool/true` contains a reserved keyword",
        ),
        (
            "let c : Nat = f(Shapes/2d/area);",
            "the path `Shapes/2d/area` contains a segment that begins with a digit",
        ),
    ] {
        let error = source.parse::<Module>().unwrap_err();
        assert!(
            error.format().contains(refusal),
            "{source}: {}",
            error.format()
        );
    }
}

// A digit inside a name, a number where a term or a dispatch pattern stands and a projection by index are what they were.
#[test]
fn a_digit_past_a_names_first_character_and_a_number_still_parse() {
    for source in [
        "let x1 : Nat = 5;",
        "let _1 : Nat = 0x10;",
        "let f : (Nat) -> Nat = (n2) => match n2 | 5 => 1 | _ => 0 end;",
        "let g : ({Nat, Nat}) -> Nat = (p) => p.0;",
        "let h : Nat = Shapes/d2/area;",
    ] {
        if let Err(error) = source.parse::<Module>() {
            panic!("{source}\n{}", error.format());
        }
    }
}

// Every keyword-valued spelling the grammar does admit is parsed by an alternative earlier than the binder the refusal sits in, so it still parses.
#[test]
fn the_keywords_the_grammar_spells_itself_still_parse() {
    for source in [
        "let f : (Bool) -> Nat = (b) => match b | true => 1 | false => 0 end;",
        "let g : (Nat) -> Nat = (n) => match n | 0 => 0 | p + 1 => g(p) end;",
    ] {
        if let Err(error) = source.parse::<Module>() {
            panic!("{source}\n{}", error.format());
        }
    }
}

#[test]
fn record_is_an_identifier_and_legacy_declarations_are_not_grammar() {
    "let record : Type = Type; record"
        .parse::<Entrypoint>()
        .expect("record should be an ordinary identifier");
    let report = "record R : Type { Type } r"
        .parse::<Entrypoint>()
        .unwrap_err()
        .format();
    assert!(report.contains("two terms stand side by side"), "{report}");
}

#[test]
fn rec_is_an_ordinary_identifier() {
    // `rec` is no keyword, so it names a binding like any other word.
    let entrypoint = "let rec : Type = Type;\nrec".parse::<Entrypoint>().unwrap();
    assert!(
        matches!(&entrypoint.module.items[0], TopItem::Let(definition) if definition.label == "rec")
    );
}

/// A letter is a letter of the database the toolchain pins: U+0558, which Unicode 18.0.0 adds, names a binding and reads it back as any letter does.
#[test]
fn a_letter_the_pinned_database_adds_names_a_binding() {
    let entrypoint = "let a\u{558} : Type = Type;\na\u{558}"
        .parse::<Entrypoint>()
        .expect("U+0558 is a letter");
    assert!(
        matches!(&entrypoint.module.items[0], TopItem::Let(definition) if definition.label == "a\u{558}")
    );
}

#[test]
fn a_test_takes_no_pub_and_stays_a_contextual_word() {
    // The name is a report line, not an export.
    let report = "pub test t => Test/assert(true);"
        .parse::<Module>()
        .unwrap_err()
        .format();
    assert!(report.contains("a test is never `pub`"), "{report}");
    // `test` stays a contextual word everywhere else.
    assert!("let test : Type = Type;".parse::<Module>().is_ok());
    assert!("test(1)".parse::<Entrypoint>().is_ok());
    assert!(
        "let test : Nat = 1;\ntest(test)"
            .parse::<Entrypoint>()
            .is_ok()
    );
}

// A binder is read only by the terms in its scope, and every term reads a sort's word as the sort, so a binder spelled as one binds what nothing reads: it is refused at the word, wherever a binder is written.
#[test]
fn a_sort_cannot_name_a_binder() {
    for (source, word) in [
        ("let f(Type: Nat) -> Nat => 0;", "Type"),
        ("let f: (Nat) -> Nat = (Prop: Nat) => 0;", "Prop"),
        ("let f: (Sort: Nat) -> Nat = (x) => x;", "Sort"),
        ("let f: Nat = match 1 | Type => 0 end;", "Type"),
        ("let f: Nat = let Prop: Nat = 2; 1;", "Prop"),
        ("induct Box: Type | box(Prop: Nat)\nend", "Prop"),
        ("induct Box(@Type: Type): Type | box()\nend", "Type"),
        (
            "induct Box: (Sort: Nat) -> Type | box(): Box(0)\nend",
            "Sort",
        ),
    ] {
        let error = source.parse::<Module>().unwrap_err();
        assert!(
            error.format().contains(&format!(
                "`{word}` is a sort wherever a term stands, so it cannot name a binder"
            )),
            "{source}: {}",
            error.format()
        );
    }
}

// The positions that read a binder's name through its `:` refuse a reserved word too, as a pattern's binder always has.
#[test]
fn a_reserved_keyword_cannot_name_a_binder_written_with_its_type() {
    for (source, word) in [
        ("let f: (match: Nat) -> Nat = (x) => x;", "match"),
        ("induct Box: Type | box(match: Nat)\nend", "match"),
        ("induct Box(@end: Type): Type | box()\nend", "end"),
    ] {
        let error = source.parse::<Module>().unwrap_err();
        assert!(
            error.format().contains(&format!(
                "`{word}` is a reserved keyword, so it cannot be a name"
            )),
            "{source}: {}",
            error.format()
        );
    }
}

/// Each place a field is declared under a label, and each a label or a constructor's tag is written again, `WORD` standing where it is.
fn labelled() -> Vec<String> {
    let bodies = [
        "f({WORD: Nat, x: Nat})",
        "f({Nat, WORD: Nat})",
        "f({WORD(n: Nat) -> Nat})",
        "(WORD = 1, 2)",
        "(1, WORD = 2)",
        "(WORD(x) => x, 2)",
        "P { WORD = 1 }",
        "P { @WORD = 1 }",
        "P { WORD(x) => x }",
        "p.WORD",
        "p.WORD.x",
        "let (WORD = a, b) = p; a",
        "let P { WORD = a } = p; a",
        "let WORD(a) = p; a",
        "let (WORD(a), b) = p; a",
        "((WORD = a, b)) => a",
        "match p | (WORD = a, b) => a end",
        "match p | P { WORD = a } => a end",
        "match p | WORD(a) => a end",
    ];
    let items = [
        "struct S: Type { WORD: Nat }",
        "struct S: Type { @WORD: Nat }",
        "struct S: Type { WORD(n: Nat) -> Nat }",
        "satisfy C(Nat) { WORD = 1 }",
        "satisfy C(Nat) { WORD(x) => x }",
    ];

    bodies
        .iter()
        .map(|body| format!("let f() -> T => {body};\nf()"))
        .chain(items.iter().map(|item| format!("{item}\n0")))
        .collect()
}

// A label and a tag are names where they are written again as where they are declared, so a reserved word is refused at each with one sentence, at the word. A tuple declares its labels nowhere but in its literal: accepted there, `(end = 1, 2)` is of a type no program can write.
#[test]
fn a_reserved_keyword_cannot_be_a_label_or_a_tag() {
    // `use` is a mark ahead of a structure's entry and of a payload, and is read as one.
    let words = Keyword::ALL
        .into_iter()
        .filter(|word| word.standing() == Standing::Reserved && *word != Keyword::Use)
        .map(Keyword::spelling)
        .collect::<Vec<_>>();
    for written in labelled() {
        let at = written
            .find("WORD")
            .expect("each names where the word stands");
        for word in &words {
            let source = written.replace("WORD", word);
            let error = source.parse::<Entrypoint>().expect_err(&source);
            let report = error.report();
            let span = report.span().expect("a refusal is located");
            assert_eq!(
                (span.start, span.end),
                (at, at + word.len()),
                "{source}\n{}",
                error.format()
            );
            assert!(
                error.format().contains(&format!(
                    "`{word}` is a reserved keyword, so it cannot be a name"
                )),
                "{source}\n{}",
                error.format()
            );
        }

        for name in ["last", "Type", "test"] {
            let source = written.replace("WORD", name);
            if let Err(error) = source.parse::<Entrypoint>() {
                panic!("{source}\n{}", error.format());
            }
        }
    }
}

// A field with no label is a term, which may open with a reserved word: only what makes the word a label refuses it.
#[test]
fn a_field_that_opens_with_a_reserved_keyword_is_still_a_term() {
    for source in [
        "(match b | true => 1 | false => 2 end, 2)",
        "(match (b) | true => 1 | false => 2 end, 2)",
        "(true, false)",
        "f({match (b) | true => Nat | false => Nat end, Nat})",
        "(true == b, 2)",
        "P { match (b) | true => 1 | false => 2 end }",
        "(match (b) | true => 1 | false => 2 end)",
        "match p | (true, x) => x | (false, x) => x end",
    ] {
        if let Err(error) = source.parse::<Entrypoint>() {
            panic!("{source}\n{}", error.format());
        }
    }
}

// What a later read can still reach keeps a sort's word: a declaration's name by its path, and a field's label by its projection.
#[test]
fn a_sort_still_names_a_declaration_and_a_field() {
    for source in [
        "let Sort: Nat = 1;",
        "struct S: Type { Type: Nat }",
        "let s: Nat = /Sort;",
    ] {
        assert!(source.parse::<Module>().is_ok(), "{source}");
    }
}
