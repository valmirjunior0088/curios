//! What `wonder --at` and the server's requests answer at a place of a file: a name with the declaration it names, a local where it is bound, a segment of a path, or the narrowest term, read off the subject as its check's fold left it.

use {
    super::test_support::*,
    crate::*,
    curios_common::{Source, SourceName, test_support::*},
    curios_core::{Declared, Totality},
    curios_pipeline::Judging,
    curios_surface::{Overlay, RootSource, ScopedUnit, WrittenIn},
    std::{
        fs,
        path::{Path, PathBuf},
    },
};

/// What a field's label answers ([`Stands::Field`]), where the structure writes it held as its line and column.
#[derive(Debug, PartialEq)]
struct Fielded {
    label: String,
    of: Option<String>,
    bound: Option<(usize, usize)>,
    type_: Option<String>,
}

/// What the field's label written at `written`, `within` bytes into it, answers.
fn field(written: &str, within: usize) -> Fielded {
    match at(LABELLED, written, 0, within).map(|answer| answer.stands) {
        Some(Stands::Field {
            label,
            of,
            bound,
            type_,
            ..
        }) => Fielded {
            label,
            of,
            bound: bound.map(|bound| bound.line_column()),
            type_,
        },
        stands => panic!("no field stands at `{written}`: {stands:?}"),
    }
}

const REFUSED: &str = "def one: /std/Nat = true;\ndef two: /std/Nat = one;\n/std/print(\"\")";

/// The declaration named at `written`'s first occurrence in `program`, `within` bytes into it.
fn declared_at(program: &str, written: &str, within: usize) -> Described {
    match at(program, written, 0, within).map(|answer| answer.stands) {
        Some(Stands::Declaration { described, .. }) => described,
        stands => panic!("no name stands at `{written}`: {stands:?}"),
    }
}

const TYPED: &str = "def one: /std/Nat = true;\ndef two: /std/Nat = one;\n/std/print(\"\")";

const LOCAL: &str = "def twice(n: /std/Nat) -> /std/Nat => n + n;\ndef four: /std/Nat = twice(/std/Nat/add(1, 1));\n/std/print(\"\")";

/// A program whose closing term binds, takes apart and applies, and whose tail is no `Io({})` until it is executed.
const CLOSING: &str = "def one: /std/Nat = 1;\nlet count = /std/Nat/add(one, 2);\nlet held = match /std/Option/some(count) | some(v) => v | none() => 0 end;\nlet _ = /std/print(/std/Nat/to_str(held))!;\n()";

const NAMED: &str = "def outer(given: /std/Nat) -> /std/Nat =>\n    let inner(taken: /std/Nat) -> /std/Nat => taken;\n    inner(given);\n/std/print(\"\")";

const TWO_OF_ONE_NAME: &str = "def outer(n: /std/Nat, v: /std/List/Sized(/std/Nat, n)) -> /std/Nat =>\n    let inner(n: /std/Nat, w: /std/List/Sized(/std/Nat, n)) -> /std/Nat =>\n        let both = (v, w);\n        n;\n    inner(n, v);\n/std/print(\"\")";

const SIBLINGS: &str = "def outer(given: /std/Nat) -> /std/Nat =>\n    let right(m: /std/Nat) -> /std/Nat => m;\n    let left(k: /std/Nat) -> /std/Nat => right(k);\n    left(given);\n/std/print(\"\")";

const TELESCOPE: &str = "induct Shape(A: Type): Type\n| circle(radius: A)\nend\ndef apply(f: (x: /std/Nat) -> /std/Nat) -> /std/Nat => f(1);\n/std/print(\"\")";

const MEMBERS: &str = "struct Sized(n: /std/Nat): Type {\n    size: /std/Nat,\n    count: /std/Eq()(size, n),\n}\nconcept Shown(T: Type): Type {\n    shown: (value: T) -> /std/Nat,\n    again: (value: T) -> /std/Eq()(shown(value), shown(value)),\n}\ndef pairs: Type = {n: /std/Nat, p: /std/Eq()(n, n)};\n/std/print(\"\")";

const WITNESSED: &str = "\
concept Painted(Canvas: Type): pub Type {
    paint(Canvas) -> Canvas,
}

induct Colour: pub Type
| red()
end

satisfy Painted(Colour) {
    paint(shown) => shown,
}

/std/print(\"\")";

/// A program writing a module's `mod` line, and a `use` line through it.
const LINES: &str = "\
pub mod Shapes {
    pub induct Colour: pub Type
    | red()
    end
}
use /Shapes/{Colour}
def picked: Colour = Colour/red();
/std/print(\"\")";

/// What a module answers: its path, and the line and column its `mod` line names it at.
fn moduled(answer: Answer) -> (String, Option<(usize, usize)>) {
    match answer.stands {
        Stands::Module { path, place } => (path, place.map(|place| place.line_column())),
        stands => panic!("no module stands there: {stands:?}"),
    }
}

/// A written name is resolved where it is lowered, so a program elaboration refuses answers as one it accepts: the first declaration here is a type mismatch.
#[test]
fn a_program_that_does_not_check_answers_what_it_writes() {
    let named = at(REFUSED, "one", 1, 0).expect("a name stands at the use");

    assert_eq!(said(&named), ("/one", Declared::Value, false, Some((1, 5))));
}

/// A declaration's own name answers the declaration, as a use of it does.
#[test]
fn a_declarations_own_name_answers_itself() {
    let named = at(REFUSED, "two", 0, 1).expect("a name stands at the label");

    assert_eq!(said(&named), ("/two", Declared::Value, true, Some((2, 5))));
}

/// An offset at a name's end is at the name, and one where nothing is named answers nothing.
#[test]
fn a_name_is_answered_through_its_end_and_no_further() {
    let ended = at(REFUSED, "one", 1, 3).expect("the offset after a name's last byte is at it");
    assert_eq!(said(&ended).0, "/one");

    assert_eq!(at(REFUSED, "def", 0, 1), None);
}

/// A place no name stands at answers the narrowest term written there, as it is written: the literal a refusal stands at.
#[test]
fn a_place_no_name_stands_at_answers_the_narrowest_term() {
    let literal = at(REFUSED, "true", 0, 1).expect("a term stands there");

    assert_eq!(
        (literal.stands, literal.range.line_column()),
        (
            Stands::Term {
                written: "true".to_string(),
                type_: None
            },
            (1, 21)
        )
    );
}

/// A local answers where it is bound and its type, at each use and where it is bound alike: the type a use settled at, and the one its binder was opened at. A second read answers as the first does, at its own place.
#[test]
fn a_local_answers_where_it_is_bound_and_its_type() {
    let local = |nth| match at(LOCAL, "n", nth, 0).map(|answer| answer.stands) {
        Some(Stands::Local {
            declares,
            name,
            bound,
            type_,
            ..
        }) => (
            declares,
            name,
            bound.map(|bound| bound.line_column()),
            type_,
        ),
        stands => panic!("no local stands there: {stands:?}"),
    };
    let typed = |declares| {
        (
            declares,
            "n".to_string(),
            Some((1, 11)),
            Some("/std/Nat".to_string()),
        )
    };

    assert_eq!(local(0), typed(true));
    assert_eq!(local(1), typed(false));
    assert_eq!(local(2), typed(false));
}

/// A local's type is spelled with the names its own binders were written with: a local function read under a declaration whose type differs from its own by a parameter's name alone answers its own.
#[test]
fn a_locals_type_is_spelled_with_its_own_binders_names() {
    let read = match at(NAMED, "inner", 1, 0).map(|answer| answer.stands) {
        Some(Stands::Local { type_, .. }) => type_,
        stands => panic!("no local stands there: {stands:?}"),
    };

    assert_eq!(read, Some("(taken: /std/Nat) -> /std/Nat".to_string()));
}

/// A type that names two locals of one name spells them apart, though each declaration's record numbers a type's locals anew: the numbers are what tells the two apart.
#[test]
fn a_type_that_names_two_locals_of_one_name_spells_them_apart() {
    let both = match at(TWO_OF_ONE_NAME, "both", 0, 0).map(|answer| answer.stands) {
        Some(Stands::Local { type_, .. }) => type_,
        stands => panic!("no local stands there: {stands:?}"),
    };

    assert_eq!(
        both,
        Some("{/std/List/Sized(/std/Nat, n), /std/List/Sized(/std/Nat, n2)}".to_string())
    );
}

/// A local function answers where its `let` binds it, where a later `let` of the block reads it and where the block's tail reads it, each with where it is bound and the type it was opened at.
#[test]
fn a_local_function_answers_where_a_later_let_and_the_tail_read_it() {
    let local = |written, nth| match at(SIBLINGS, written, nth, 0).map(|answer| answer.stands) {
        Some(Stands::Local {
            declares,
            bound,
            type_,
            ..
        }) => (declares, bound.map(|bound| bound.line_column()), type_),
        stands => panic!("no local stands at `{written}`: {stands:?}"),
    };
    let left = |declares| {
        (
            declares,
            Some((3, 9)),
            Some("(k: /std/Nat) -> /std/Nat".to_string()),
        )
    };
    let right = |declares| {
        (
            declares,
            Some((2, 9)),
            Some("(m: /std/Nat) -> /std/Nat".to_string()),
        )
    };

    assert_eq!(local("left", 0), left(true));
    assert_eq!(local("left", 1), left(false));
    assert_eq!(local("right", 0), right(true));
    assert_eq!(local("right", 1), right(false));
}

/// A telescope's binder answers where it is bound and where it is read, as a function's parameter does: a family's parameter, a constructor's payload binder and a function type's parameter.
#[test]
fn a_telescopes_binder_answers_where_it_is_bound_and_read() {
    let local = |written, nth| match at(TELESCOPE, written, nth, 0).map(|answer| answer.stands) {
        Some(Stands::Local {
            declares, bound, ..
        }) => (declares, bound.map(|bound| bound.line_column())),
        stands => panic!("no local stands at `{written}`: {stands:?}"),
    };

    assert_eq!(local("A", 0), (true, Some((1, 14))));
    assert_eq!(local("A", 1), (false, Some((1, 14))));
    assert_eq!(local("radius", 0), (true, Some((2, 10))));
    assert_eq!(local("x", 0), (true, Some((4, 15))));
}

/// A binder that declares a member answers as the member, where it is written and where a later member reads it: a structure's field as the field of its structure, a tuple type's field as a field of none, and a concept's method as the method.
#[test]
fn a_members_binder_answers_as_the_member() {
    let field = |written, within| match at(MEMBERS, written, 0, within).map(|answer| answer.stands)
    {
        Some(Stands::Field {
            label, of, bound, ..
        }) => (label, of, bound.map(|bound| bound.line_column())),
        stands => panic!("no field stands at `{written}`: {stands:?}"),
    };
    let sized = |line_column| {
        (
            "size".to_string(),
            Some("/Sized".to_string()),
            Some(line_column),
        )
    };
    let tupled = |line_column| ("n".to_string(), None, Some(line_column));

    assert_eq!(field("size: ", 0), sized((2, 5)));
    assert_eq!(field("(size, n)", 1), sized((2, 5)));
    assert_eq!(field("{n: ", 1), tupled((9, 20)));
    assert_eq!(field("(n, n)", 1), tupled((9, 20)));
    match at(MEMBERS, "Eq()(shown", 0, 5).map(|answer| answer.stands) {
        Some(Stands::Declaration {
            declares: false,
            described,
            ..
        }) => assert_eq!(
            (described.asked.as_str(), described.declared),
            ("/Shown/shown", Declared::Method)
        ),
        stands => panic!("no method stands at its later field's read: {stands:?}"),
    }
}

/// A term no name stands at answers the type it settled at, spelled where it is written: an application, where the offset stands between its arguments.
#[test]
fn a_term_answers_the_type_it_settled_at() {
    let applied = at(LOCAL, ", 1)", 0, 1).expect("a term stands there");

    assert_eq!(
        applied.stands,
        Stands::Term {
            written: "/std/Nat/add(1, 1)".to_string(),
            type_: Some("/std/Nat".to_string())
        }
    );
}

/// The term a program closes with answers as a declaration's text does: a local where it is bound and where it is read, a term, the constructor a pattern names, and the term's own tail, at the type it is written at and not at the one executing it has.
#[test]
fn a_closing_term_answers_what_it_settled_at() {
    let local = |nth| match at(CLOSING, "count", nth, 0).map(|answer| answer.stands) {
        Some(Stands::Local {
            declares, type_, ..
        }) => (declares, type_),
        stands => panic!("no local stands there: {stands:?}"),
    };
    let term = |written, nth| at(CLOSING, written, nth, 1).map(|answer| answer.stands);
    let nat = || Some("/std/Nat".to_string());

    assert_eq!([local(0), local(1)], [(true, nat()), (false, nat())]);
    assert_eq!(
        term(", 2)", 0),
        Some(Stands::Term {
            written: "/std/Nat/add(one, 2)".to_string(),
            type_: nat(),
        })
    );
    assert_eq!(declared_at(CLOSING, "some(v)", 0).asked, "/std/Option/some");
    assert_eq!(
        term("()", 1),
        Some(Stands::Term {
            written: "()".to_string(),
            type_: Some("{}".to_string()),
        })
    );
}

/// A `!` answers the type of the value it gives, and the action it runs its own, whether the action is of the region's monad or lifted into it: neither answers the region's, which is the type of a call nobody wrote. A method's call a text writes answers its own type.
#[test]
fn a_bang_answers_the_type_of_the_value_it_gives() {
    const RUNS: &str = "def act() -> /std/Io(/std/Nat) => /std/Io/pure(1);\ndef run() -> /std/Io(/std/Str) =>\n    let first = act()!;\n    let second = act()!;\n    /std/Io/pure(\"\");\ndef tried() -> /std/Io/Try(/std/Nat, /std/Str) =>\n    let lifted = act()!;\n    /std/Io/Try/pure(\"\");\ndef shown(n: /std/Nat) -> /std/Str => /std/Show/show(n);\n/std/print(\"\")";
    let stands = |written, nth, within| at(RUNS, written, nth, within).map(|answer| answer.stands);
    let term = |written: &str, type_: &str| {
        Some(Stands::Term {
            written: written.to_string(),
            type_: Some(type_.to_string()),
        })
    };

    for nth in 0..3 {
        assert_eq!(stands("act()!", nth, 6), term("act()!", "/std/Nat"));
        assert_eq!(stands("act()!", nth, 4), term("act()", "/std/Io(/std/Nat)"));
    }
    assert_eq!(stands("(n);", 0, 3), term("/std/Show/show(n)", "/std/Str"));
}

/// A form around the tails of a closing term answers the type it has as it is written: its tails', where they are one. Arms of two types have none together, and neither has a region whose rest is an action only once it is executed.
#[test]
fn a_form_around_a_closing_tail_answers_as_it_is_written() {
    const ACTION: &str = "let count = /std/Nat/add(1, 2);\n/std/print(\"\")";
    let type_ = |program: &str, written, nth, within| match at(program, written, nth, within)
        .map(|answer| answer.stands)
    {
        Some(Stands::Term { type_, .. }) => type_,
        stands => panic!("no term stands there: {stands:?}"),
    };
    let matched = |other| {
        let program =
            format!("def yes: /std/Bool = true;\nmatch yes | true => () | false => {other} end");
        type_(&program, "match", 0, 0)
    };
    let unit = || Some("{}".to_string());

    assert_eq!(
        type_("let count = /std/Nat/add(1, 2);\n()", "let", 0, 0),
        unit()
    );
    assert_eq!(matched("()"), unit());
    assert_eq!(matched("/std/print(\"\")"), None);
    let sequenced = |rest| {
        let program = format!("let held: /std/Nat = 1;\nlet _ = /std/print(\"\")!;\n{rest}");
        type_(&program, "let", 0, 0)
    };
    assert_eq!(sequenced("()"), None);
    assert!(sequenced("/std/print(\"\")").is_some());

    // The block answers what the call it ends in does.
    let action = type_(ACTION, "let", 0, 0);
    assert!(action.is_some());
    assert_eq!(action, type_(ACTION, ")", 1, 1));
}

/// A goal leaves the places around it their types, in the declaration that wrote it, in a declaration beside it and in a closing term, and is itself a place of the type wanted there. A place whose type waits on a goal answers none.
#[test]
fn the_places_around_a_goal_answer_their_types() {
    const HELD: &str = "def one(k: /std/Nat) -> /std/Nat => k;\ndef held(n: /std/Nat) -> /std/Nat =>\n    let twice = /std/Nat/add(n, n);\n    let open = ?;\n    ?;\nlet count = one(2);\n?";
    let type_ = |written, nth| match at(HELD, written, nth, 0).map(|answer| answer.stands) {
        Some(Stands::Local { type_, .. } | Stands::Term { type_, .. }) => type_,
        stands => panic!("neither a local nor a term stands there: {stands:?}"),
    };
    let nat = || Some("/std/Nat".to_string());

    assert_eq!(type_("k;", 0), nat());
    assert_eq!(type_("twice", 0), nat());
    assert_eq!(type_("n);", 0), nat());
    assert_eq!(type_("?;", 1), nat());
    assert_eq!(type_("count", 0), nat());
    assert_eq!(type_("open", 0), None);
}

/// A witness, a family and a definition whose own type holds a goal answer at the places around it as they do once it is filled, though nothing reads the declaration until then.
#[test]
fn the_places_around_a_goal_answer_where_its_declaration_is_taken_out() {
    const WITNESS: &str = "concept Painted(A: Type): pub Type { paint(A) -> /std/Str, twice(A) -> /std/Str }\nsatisfy Painted(/std/Nat) { paint(shown) => ?, twice(again) => \"twice\" }\n/std/print(\"\")";
    const FAMILY: &str = "induct Tree: Type | leaf(k: ?) | node(n: /std/Nat, trees: /std/List/Sized(Tree, n)) end\n/std/print(\"\")";
    const DEFINITION: &str = "def f(n: /std/Nat) -> ? => n;\n/std/print(\"\")";
    let type_ = |program: &str, written: &str| match at(program, written, 0, 0)
        .map(|answer| answer.stands)
    {
        Some(Stands::Local { type_, .. }) => type_,
        stands => panic!("no local stands at `{written}`: {stands:?}"),
    };

    for (program, filled, written) in [
        (WITNESS, "\"\"", "shown)"),
        (WITNESS, "\"\"", "again)"),
        (FAMILY, "/std/Nat", "n))"),
        (DEFINITION, "/std/Nat", "n:"),
    ] {
        let told = type_(program, written);
        assert!(told.is_some(), "`{written}`");
        assert_eq!(told, type_(&program.replace('?', filled), written));
    }
}

/// A recursion that holds a goal names its members as a finished one does, by the paths their reader finds them by, where a binder is bound and where it is read: here one across two modules, since a member of the reader's own module is spelled as its bare name is.
#[test]
fn a_recursion_that_holds_a_goal_names_its_members_by_path() {
    const HELD: &str = "def f(n: /std/Nat) -> /std/Nat =>\n    match n\n    | 0 => 0\n    | k + 1 =>\n        let p: /std/Eq()(m/g(k), m/g(k)) = /std/Eq/refl();\n        let _again = p;\n        ?\n    end;\npub mod m { pub def g(n: /std/Nat) -> /std/Nat => match n | 0 => 0 | k + 1 => /f(k) end; }\n/std/print(\"\")";
    let types = |program: &str| {
        ["p:", "p;"].map(
            |written| match at(program, written, 0, 0).map(|answer| answer.stands) {
                Some(Stands::Local { type_, .. }) => type_.expect("the local's type is known"),
                stands => panic!("no local stands there: {stands:?}"),
            },
        )
    };
    let held = types(HELD);

    assert!(
        held.iter().all(|type_| type_.contains("(m/g(k), m/g(k))")),
        "{held:?}"
    );
    assert_eq!(held, types(&HELD.replace('?', "0")));
}

/// A refused declaration answers what the lowering says of it and no totality, and so does one reaching it, which elaboration withheld.
#[test]
fn a_refused_declaration_and_one_reaching_it_answer_the_lowerings_facts() {
    let one = declared_at(TYPED, "one", 0);
    let two = declared_at(TYPED, "two", 0);

    assert_eq!(
        (one.declared, one.totality, two.declared, two.totality),
        (Declared::Value, None, Declared::Value, None)
    );
}

/// A segment of a path that reaches what an item the parser could not read may have declared names no module: the term it stands in answers, as at any place no name stands. A segment that reaches a module answers it beside such an item.
#[test]
fn a_segment_no_declaration_that_was_read_makes_answers_no_module() {
    let program = "mod held {\n    pub struct : pub Type { a: /std/Nat }\n    pub induct Tree: pub Type | leaf( end\n    pub def one: /std/Nat = 1;\n}\nuse held/{Lost}\ndef lost: /std/Nat = held/Pair/of;\ndef leaf: held/Tree = held/Tree/leaf();\ndef one: /std/Nat = held/one;\n/std/print(\"\")";
    let module = |written: &str, within: usize| {
        at(program, written, 0, within)
            .is_some_and(|answer| matches!(answer.stands, Stands::Module { .. }))
    };

    assert!(module("held/one", 0));
    assert!(module("held/Pair/of", 0));
    for (written, segment) in [
        ("held/Pair/of", "Pair"),
        ("held/Tree/leaf", "Tree"),
        ("held/{Lost}", "Lost"),
    ] {
        let within = written.find(segment).expect("the path writes it");
        assert!(!module(written, within), "`{segment}` of `{written}`");
    }
}

/// Once the file checks, a declaration of its own answers the totality the certifier recorded.
#[test]
fn a_declaration_of_the_files_own_answers_its_totality_once_the_file_checks() {
    let checked = TYPED.replace("= true;", "= 1;");
    let one = declared_at(&checked, "one", 0);

    assert_eq!(one.totality, Some(Totality::Total));
}

/// A witness is named by its head, which names its concept and its type inside it: the narrowest name holding an offset is the one that stands there, so the concept answers at its own name and the witness where the head names nothing else.
#[test]
fn the_narrowest_name_stands_at_an_offset() {
    let concept = at(WITNESSED, "Painted(Colour)", 0, 2).expect("the concept's name");
    assert_eq!(
        said(&concept),
        ("/Painted", Declared::Concept, false, Some((1, 9)))
    );

    let family = at(WITNESSED, "Painted(Colour)", 0, 9).expect("the type's name");
    assert_eq!(
        said(&family),
        ("/Colour", Declared::Inductive, false, Some((5, 8)))
    );

    let witness = at(WITNESSED, "Painted(Colour)", 0, 15).expect("the head's end");
    assert_eq!(
        said(&witness),
        ("Painted(Colour)", Declared::Witness, true, Some((9, 9)))
    );
}

/// What a file declares is each definition its texts name, in the order they are written: a type with its constructors, a concept with its methods, a witness by its head.
#[test]
fn a_files_declarations_are_listed_in_the_order_they_are_written() {
    let placed = asked(WITNESSED, &Overlay::default());
    let declared = placed
        .texts
        .iter()
        .flat_map(|text| &text.names)
        .filter(|named| named.declares)
        .map(|named| row(&placed.declarations[&named.named], true))
        .collect::<Vec<_>>();

    assert_eq!(
        declared,
        [
            ("/Painted", Declared::Concept, true, Some((1, 9))),
            ("/Painted/paint", Declared::Method, true, Some((2, 5))),
            ("/Colour", Declared::Inductive, true, Some((5, 8))),
            ("/Colour/red", Declared::Constructor, true, Some((6, 3))),
            ("Painted(Colour)", Declared::Witness, true, Some((9, 9))),
        ]
    );
}

/// A place answers the declaration its name names as a path does, but for its type, which the head it is shown by states: a use of `/std/Bool/not` answers the library's definition, which the library's check judged total.
#[test]
fn a_place_answers_the_declaration_its_name_names() {
    const PROGRAM: &str =
        "use /std/{Bool, print}\ndef flipped: Bool = Bool/not(true);\nprint(\"\")";
    let offset = PROGRAM.find("not").expect("the program writes it");
    let column = offset - PROGRAM[..offset].rfind('\n').expect("on the second line");
    let answer = crate::placed(
        &Judging::default(),
        Subject::Entry {
            units: Vec::new(),
            origin: Origin::Text {
                source: Source::named(SourceName::stdin(), PROGRAM),
                written: WrittenIn::Program,
            },
            declares: None,
            package: None,
        },
        Path::new("<stdin>"),
        (2, column),
        &Overlay::default(),
        None,
        &mut |_| {},
    )
    .expect("the program lowers")
    .answer
    .expect("a name stands there");
    let Stands::Declaration { described, .. } = answer.stands else {
        panic!("a name stands there");
    };

    assert_eq!(
        (
            described.path().as_str(),
            described.declared,
            described.public,
            described.totality,
            described.witnesses,
        ),
        (
            "/std/Bool/not",
            Declared::Function,
            Some(true),
            Some(Totality::Total),
            None
        ),
    );
}

/// A module of the library the compiler was built with answers its path and no place, no file holding its `mod` line, as a declaration of that library answers none.
#[test]
fn a_library_modules_segment_answers_no_place() {
    const PROGRAM: &str = "def three: /std/Nat = /std/Nat/succ(2);\n/std/print(\"\")";
    let module = at(PROGRAM, "Nat/succ", 0, 0).expect("a module stands there");

    assert_eq!(moduled(module), ("/std/Nat".to_string(), None));
}

/// A structure's field answers itself wherever its label is written — in a literal, a projection and a pattern — with where the structure writes it and its type as the structure declares it.
#[test]
fn a_fields_label_answers_the_field() {
    let declared = |label: &str, line, type_: &str| Fielded {
        label: label.to_string(),
        of: Some("/Pair".to_string()),
        bound: Some((line, 5)),
        type_: Some(type_.to_string()),
    };
    let (first, second) = (declared("first", 3, "Left"), declared("second", 4, "Nat"));

    assert_eq!(field("first = 1", 0), first);
    assert_eq!(field("second = 2", 0), second);
    assert_eq!(field(".second", 1), second);
    assert_eq!(field("first = inner", 0), first);
}

/// A field read twice in one declaration answers at each of its places: what elaboration says of a place is said of the one asked about, and not of the first written like it.
#[test]
fn a_term_written_twice_answers_at_each_of_its_places() {
    const TWICE: &str = "struct Pair: pub Type { port: /std/Nat, other: /std/Nat }\nstruct Outer: pub Type { within: Pair }\ndef outer: Outer = Outer { within = Pair { port = 3, other = 4 } };\ndef twice: {/std/Nat, /std/Nat} = (outer.within.port, outer.within.port);\n/std/print(\"\")";

    for (within, label) in [("outer.".len(), "within"), ("outer.within.".len(), "port")] {
        for occurrence in [0, 1] {
            let answer =
                at(TWICE, "outer.within.port", occurrence, within).map(|answer| answer.stands);
            assert!(
                matches!(&answer, Some(Stands::Field { label: read, .. }) if read == label),
                "`{label}`, occurrence {occurrence}: {answer:?}"
            );
        }
    }
}

/// The scrutinee of a match no arm names is bound under no name ahead of the first row: its inner places answer the types they settled at.
#[test]
fn a_term_inside_a_scrutinee_nothing_names_answers_its_type() {
    const PASSED_OVER: &str = "def none: /std/Nat = match /std/Nat/add(/std/Nat/add(1, 1), 1) | _ => 0 end;\n/std/print(\"\")";
    let applied = at(PASSED_OVER, ", 1)", 0, 1).expect("a term stands there");

    assert_eq!(
        applied.stands,
        Stands::Term {
            written: "/std/Nat/add(1, 1)".to_string(),
            type_: Some("/std/Nat".to_string())
        }
    );
}

/// A word elaboration resolves to a declaration answers the declaration: a constructor a pattern names, and a method a witness defines.
#[test]
fn a_constructor_and_a_method_elaboration_resolves_answer_their_declarations() {
    let dark = at(LABELLED, "dark(depth)", 0, 0).expect("a name stands there");
    let show = at(LABELLED, "show(_)", 0, 0).expect("a name stands there");

    assert_eq!(
        said(&dark),
        ("/Shade/dark", Declared::Constructor, false, Some((8, 3)))
    );
    assert_eq!(said(&show).1, Declared::Method);
    assert!(said(&show).0.ends_with("/show"), "{:?}", said(&show));
}

/// A literal's head and a structure pattern's, which the lowering resolves into the node, answer the structure they name.
#[test]
fn a_heads_structure_is_answered() {
    let literal = at(LABELLED, "Pair {", 0, 0).expect("a name stands there");
    let pattern = at(LABELLED, "Pair {", 1, 0).expect("a name stands there");

    assert_eq!(
        said(&literal),
        ("/Pair", Declared::Struct, false, Some((2, 8)))
    );
    assert_eq!(said(&pattern), said(&literal));
}

/// A field of a structure a unit in scope declares answers where that unit writes it, read off the unit's own table of where its definitions are named.
#[test]
fn a_field_of_a_structure_in_scope_answers_where_its_unit_writes_it() {
    const SHAPES: &str = "use /std/{Nat}\npub struct Pair: pub Type {\n    first: Nat,\n}\n";
    const READS: &str =
        "use /std/{Nat}\nuse /shapes/{Pair}\npub def read(held: Pair) -> Nat => held.first;\n";
    let library = |mount, file, text| {
        RootSource::supplied_module(mount, &Source::held(file, text))
            .expect("the text is written as a module")
    };
    let file = Path::new("reads.crs");
    let overlay = Overlay::of([
        (PathBuf::from("shapes.crs"), SHAPES.to_string()),
        (file.to_path_buf(), READS.to_string()),
    ]);

    let placed = crate::checked(
        &Judging::default(),
        Subject::Unit {
            scoped: ScopedUnit {
                scope: vec![library("shapes", "shapes.crs", SHAPES)],
                unit: library("reads", "reads.crs", READS),
            },
        },
        &overlay,
        None,
        file,
        &mut |_| {},
    )
    .placed
    .expect("the library lowers");
    let offset = READS.rfind("first").expect("the library writes it");

    match placed.at(offset).map(|answer| answer.stands) {
        Some(Stands::Field {
            label,
            of,
            bound: Some(bound),
            ..
        }) => {
            assert_eq!(
                (label.as_str(), of.as_deref()),
                ("first", Some("/shapes/Pair"))
            );
            assert_eq!((bound.source.text(), bound.line_column()), (SHAPES, (3, 5)));
        }
        stands => panic!("no placed field stands at the projection: {stands:?}"),
    }
}

/// A segment of a path answers what it reaches: a module a `mod` line declares, as a module placed at that line, and a family's namespace, as the family.
#[test]
fn a_paths_segment_answers_the_module_or_the_family_it_reaches() {
    const PROGRAM: &str = "\
pub mod Shapes {
    pub induct Colour: pub Type
    | red()
    end
}
def picked: /Shapes/Colour = /Shapes/Colour/red();
/std/print(\"\")";
    let module = at(PROGRAM, "Shapes/Colour/red", 0, 0).expect("a module stands there");
    let family = at(PROGRAM, "Colour/red", 0, 0).expect("a name stands there");

    assert_eq!(moduled(module), ("/Shapes".to_string(), Some((1, 9))));
    assert_eq!(
        said(&family),
        ("/Shapes/Colour", Declared::Inductive, false, Some((2, 16)))
    );
}

/// A `use` or a `mod` line of a body that writes no declaration answers what it names, as one beside a declaration does: the selector of a program that is an import and a closing term, and a `mod` line alone in its body, at the root and inside another module.
#[test]
fn a_line_of_a_body_that_declares_nothing_answers_what_it_names() {
    let selector =
        at("use /std/{print}\nprint(\"\")", "print}", 0, 0).expect("a name stands there");
    assert_eq!(said(&selector).0, "/std/print");

    const ALONE: &str = "mod helpers {\n    pub def one: /std/Nat = 1;\n}\n/std/print(\"\")";
    let declared = at(ALONE, "helpers", 0, 0).expect("a module stands there");
    assert_eq!(moduled(declared), ("/helpers".to_string(), Some((1, 5))));

    const NESTED: &str = "mod outer {\n    mod inner {\n        pub def one: /std/Nat = 1;\n    }\n}\n/std/print(\"\")";
    let inner = at(NESTED, "inner", 0, 0).expect("a module stands there");
    assert_eq!(moduled(inner), ("/outer/inner".to_string(), Some((2, 9))));
    // The body around it writes a line and nothing else too, and is read as well.
    let outer = at(NESTED, "outer", 0, 0).expect("a module stands there");
    assert_eq!(moduled(outer), ("/outer".to_string(), Some((1, 5))));
}

/// A `use` line answers what it names, and a `mod` line the module it declares: a segment its module, placed at its `mod` line, a selector the declaration it imports.
#[test]
fn a_use_and_a_mod_lines_names_answer_what_they_name() {
    let shapes = ("/Shapes".to_string(), Some((1, 9)));
    let segment = at(LINES, "Shapes/{", 0, 0).expect("a module stands there");
    let declared = at(LINES, "Shapes {", 0, 0).expect("a module stands there");
    let selector = at(LINES, "Colour}", 0, 0).expect("a name stands there");

    assert_eq!(moduled(segment), shapes);
    assert_eq!(moduled(declared), shapes);
    assert_eq!(
        said(&selector),
        ("/Shapes/Colour", Declared::Inductive, false, Some((2, 16)))
    );
}

const TAKEN_APART: &str = "use /std/{Nat, prove}\nuse /std/Bool/{Holds}\ndef f(n: Nat) -> {k: Nat, Holds(k < 10)} =>\n    match n | 0 => (k = 1, prove()) | _ => (k = 2, prove()) end;\ndef keep(@m: Nat, x: Holds(m < 10)) -> Nat => m;\ndef a(n: Nat) -> Nat => match f(n) | (k, taken) => keep(taken) end;\n/std/print(\"\")";

/// A binder of a pattern whose scrutinee is computed ahead of the match answers its type over the expression the program writes, where it is bound and where it is read alike.
#[test]
fn a_type_over_a_computed_scrutinee_names_the_expression() {
    for nth in [0, 1] {
        let Some(Stands::Local {
            type_: Some(type_), ..
        }) = at(TAKEN_APART, "taken", nth, 0).map(|answer| answer.stands)
        else {
            panic!("no local stands there");
        };

        assert!(type_.contains("f(n)"), "{type_}");
    }
}

/// A file whose `mod` line could not be read is its library's, which holds nothing of it: a place in it and its words are answered by the line's report, never as a file that writes nothing. Beside a line that was read, and beside an item that is no `mod` line, the file answers.
#[test]
fn a_file_whose_mod_line_was_not_read_is_answered_by_the_lines_report() {
    let asked = |name: &str, header: &str| {
        let root = Temporary::new("wonder-place", name);
        fs::create_dir_all(&root).unwrap();
        fs::write(
            root.join("curios.toml"),
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"shapes\"\n"
            ),
        )
        .unwrap();
        fs::write(root.join("lib.crs"), header).unwrap();
        let file = root.join("area.crs");
        fs::write(&file, "pub def one: /std/Nat = 1;\n").unwrap();
        let overlay = Overlay::default();
        let subject = || crate::test_support::file_subject(&file, &root, &overlay);
        let judging = Judging::default();
        let told = |diagnostics: Vec<Diagnosis>| {
            diagnostics
                .into_iter()
                .map(|diagnosis| diagnosis.report.headline)
                .collect::<Vec<_>>()
        };

        (
            placed(
                &judging,
                subject(),
                &file,
                (1, 9),
                &overlay,
                None,
                &mut |_| {},
            )
            .map(|answered| answered.answer.is_some())
            .map_err(told),
            classed(&judging, subject(), &file, &overlay, None, &mut |_| {})
                .map(|answered| !answered.answer.is_empty())
                .map_err(told),
        )
    };
    let refused = || Err(vec!["syntax error".to_string()]);

    assert_eq!(
        asked("unread-line", "pub mod = area;\n"),
        (refused(), refused())
    );
    assert_eq!(asked("read-line", "pub mod area\n"), (Ok(true), Ok(true)));
    assert_eq!(
        asked(
            "unread-let",
            "pub mod area\npub def : /std/Nat = 1;\npub mod = other;\n"
        ),
        (Ok(true), Ok(true))
    );
}
