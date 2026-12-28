//! Where a comment lands. The law is that one stays where it was written — on a line of its own between the two tokens it stood between, or on the line of the token it followed — and that a second run changes nothing. It is put to every position a comment can be written in.

use {
    super::{test_support::*, *},
    curios_common::Source,
    curios_module::SYNTAX,
    std::path::PathBuf,
};

/// The comment a position is tried with.
const MARKER: &str = "-- MARK";

/// Every syntactic position a comment can be written in, one fixture each: a `let` signature over a match with no head, documentation comments, an `induct` and a `struct`, a `match` with a local `let`, an `induct` of bare cases, a `concept` body, a `satisfy` body, the expressions that break over lines, and the declarations that do.
///
/// Unbound names are deliberate — formatting is syntax-only, so these need to parse and nothing more.
const POSITIONS: [&str; 12] = [
    "use /std/{Bool, Str, Option}\n\npub def of_str(s: Str) -> Option(Bool) =>\n    match\n    | s == \"true\" => Option/some(true)\n    | _ => Option/none()\n    end;\n",
    "use /std/{Nat}\n\n--- Doubles.\npub def double(n: Nat) -> Nat =>\n    n + n;\n\n--- Nothing.\ndef zero: Nat =\n    0;\n\n--- One more.\ndef one: Nat =\n    1;\n",
    "--- Shapes.\npub induct Shape: pub Type\n--- Round.\n| circle(Nat)\n| square(Nat)\nend\n\n--- A point.\nstruct Point: pub Type {\n    --- Across.\n    x: Nat,\n    y: Nat,\n}\n",
    "use /std/{Bool, Str}\n\npub def to_str(b: Bool) -> Str =>\n    let x: Str = \"y\";\n    match b | true => x | false => \"false\" end;\n",
    "pub induct Ordering: pub Type\n| lt()\n| eq()\n| gt()\nend\n",
    "use /std/{Equal, Ordering}\n\npub concept Ordered(A: Type): pub Type {\n    use Equal(A),\n    cmp(A, A) -> Ordering,\n}\n",
    "use /std/{Equal, Bool}\n\nsatisfy Equal(Bool) {\n    eql = eql,\n    neq = xor,\n}\n",
    concat!(
        "use /std/{Io, Nat}\n",
        "\n",
        "def pair: Shape =\n",
        "    (\n",
        "        first_field_name = some_long_function_name(argument_one, argument_two),\n",
        "        second_field_name = another_long_function_name(argument_three, argument_four));\n",
        "\n",
        "def listed: Shape =\n",
        "    [\n",
        "        some_long_function_name(argument_one, argument_two),\n",
        "        another_long_function_name(argument_three, argument_four),\n",
        "        third_one(argument_five)];\n",
        "\n",
        "def Record: Type =\n",
        "    {\n",
        "        first_field_name: Some/Long/Type/Name(argument_one, argument_two),\n",
        "        second_field_name: Another/Long/Type/Name(argument_three, argument_four)};\n",
        "\n",
        "def point: Point =\n",
        "    Point {\n",
        "        first_field_name = some_long_function_name(argument_one, argument_two),\n",
        "        second_field_name = another_long_function_name(argument_three, argument_four) };\n",
        "\n",
        "def run(queue: Queue, resumed: Job) -> Io(Queue) =>\n",
        "    let widened = (queue + resumed) * some_long_function_name(argument_one, argument_two);\n",
        "    Io/pure(\n",
        "        enqueue(\n",
        "            enqueue(queue, Job { resume = resumed, token = widened, guards = [] }),\n",
        "            List/map(names, (name) => Str/concat(name, another_long_function_name(suffix)))));\n",
    ),
    concat!(
        "use /std/{Io}\nuse /std/ops/{Monad}\n",
        "\n",
        "pub mod Inner {\n",
        "    use /std/{Nat}\n",
        "\n",
        "    pub def one: Nat =\n",
        "        1;\n",
        "\n",
        "    pub def two: Nat =\n",
        "        2;\n",
        "}\n",
        "\n",
        "pub def fold(\n",
        "    first_parameter_name: Some/Long/Type/Name(Nat),\n",
        "    second_parameter_name: Another/Long/Type/Name(Nat),\n",
        "    step: (Nat, Nat) -> Nat,\n",
        ") -> Nat =>\n",
        "    step(first_parameter_name, second_parameter_name);\n",
        "\n",
        "satisfy (\n",
        "    @M: (Type) -> Type,\n",
        "    @E: Type,\n",
        "    use Monad(M),\n",
        "    use Monad/Lift(Io, M),\n",
        ") -> Monad/Lift(Io, (A: Type) => Carrier(M, E, A)) {\n",
        "    lift(@A, m) => m,\n",
        "}\n",
        "\n",
        "satisfy Spell(Inner/Marker) {\n",
        "    ..\n",
        "}\n",
        "\n",
        "concept Marker(A: Type): Type {}\n",
    ),
    "def packed: Bytes =\n    0x[\n        1, 2,\n        ..build(first_long_argument, second_long_argument, third_long_argument, fourth_long_argument),\n        3, 4,\n        ..tail];\n",
    "def applied: Output =\n    match a\n    | true => (_) => True/qed()\n    | false => (h) => h\n    end\n    (\n        @A,\n        use witness,\n        argument)\n    (next)\n    .field\n    !;\n",
    "def applied: Output =\n    match\n    | a => (_) => first_long_function_name()\n    | _ => (h) => second_long_function_name(h)\n    end\n    (\n        @A,\n        use witness,\n        argument)\n    (next)\n    .field\n    !;\n",
];

/// What `text` holds ahead of its marker, blanks and commas dropped: the tokens a comment written there stands after. A comma is dropped because a list's last one is the printer's to write or leave out.
fn ahead_of_marker(text: &str) -> String {
    text[..text.find(MARKER).expect("the marker is in the text")]
        .chars()
        .filter(|char| !char.is_whitespace() && *char != ',')
        .collect()
}

/// The lines of `source`, which is what a position is counted in.
fn lines(source: &str) -> Vec<&str> {
    source.trim_end_matches('\n').split('\n').collect()
}

/// Every position a writer has in `lines`, as a line and whether the comment rides it: on a line of its own above each line, and riding the end of each line that holds anything.
///
/// A position inside a documentation block is left out: a comment there splits the block, which is a refusal by design rather than a formatting question, and one riding a `---` line is that line's text.
fn positions(lines: &[&str]) -> Vec<(usize, bool)> {
    let documents = |index: usize| lines[index].trim_start().starts_with("---");
    let mut found = Vec::new();

    for (index, line) in lines.iter().enumerate() {
        if !(documents(index) && index > 0 && documents(index - 1)) {
            found.push((index, false));
        }
        if !line.trim().is_empty() && !documents(index) {
            found.push((index, true));
        }
    }

    found
}

/// What goes wrong with the marker written at one position of `lines` — riding the line's end, or above it at its indentation — or `None` where it keeps its place and a second run within `format` agrees. `file` is the path the text is read as held at, which says whether it is a program or Curios/Core.
fn misplaced(
    file: &str,
    lines: &[&str],
    (index, rides): (usize, bool),
    format: Format,
) -> Option<String> {
    let line = lines[index];
    let marked = match rides {
        true => format!("{line} {MARKER}"),
        false => format!(
            "{}{MARKER}\n{line}",
            &line[..line.len() - line.trim_start().len()]
        ),
    };
    let mut written = lines.to_vec();
    written[index] = &marked;
    let perturbed = &format!("{}\n", written.join("\n"));

    let once = match Formatted::from_source(
        &Source::held(file, perturbed.as_str()),
        WrittenIn::of(Path::new(file)),
        format,
        &SYNTAX,
    ) {
        Ok(Formatted::Unchanged(text) | Formatted::Changed(text)) => text,
        Err(refusal) => {
            return Some(format!(
                "refused: {refusal}\n--- written ---\n{perturbed}",
                refusal = refusal.render()
            ));
        }
    };

    let (written, placed) = (ahead_of_marker(perturbed), ahead_of_marker(&once));
    let kept = match rides {
        // What closes the token it followed may slide under a comment riding that token's line.
        true => placed.strip_prefix(&*written).is_some_and(|slid| {
            slid.chars()
                .all(|char| matches!(char, ')' | ']' | '}' | ';'))
        }),
        false => written == placed,
    };
    if !kept {
        return Some(format!(
            "moved\n--- written ---\n{perturbed}--- formatted ---\n{once}"
        ));
    }

    match Formatted::from_source(
        &Source::held(file, once.as_str()),
        WrittenIn::of(Path::new(file)),
        format,
        &SYNTAX,
    ) {
        Ok(Formatted::Unchanged(_)) => None,
        Ok(Formatted::Changed(twice)) => Some(format!(
            "moved again\n--- once ---\n{once}--- twice ---\n{twice}"
        )),
        Err(refusal) => Some(format!(
            "its own output was refused: {refusal}\n--- once ---\n{once}",
            refusal = refusal.render()
        )),
    }
}

/// **A comment keeps its place, and a second run over the first run's output changes nothing.**
///
/// The two properties the formatter's own verification cannot check, and the reason it cannot is structural. [`verify`](super::verify) compares *programs* — comments are not part of one — and counts comments, so a comment that merely *moves* passes both halves. One that moves to a position the next parse reads differently moves again, and a single `curios format` then leaves a file that no later run agrees with.
///
/// Every line of every fixture is tried twice, once with a comment on its own line above it and once riding its end, which is the whole space of positions a writer has.
#[test]
fn a_comment_keeps_its_place_from_every_position() {
    let mut wandering = Vec::new();

    for (fixture, source) in POSITIONS.iter().enumerate() {
        let lines = lines(source);

        for position in positions(&lines) {
            if let Some(fault) = misplaced("a.crs", &lines, position, Format::default()) {
                wandering.push(format!("fixture {fixture}: {fault}"));
            }
        }
    }

    assert!(
        wandering.is_empty(),
        "{} positions do not keep their comment:\n\n{}",
        wandering.len(),
        wandering.join("\n\n")
    );
}

/// The same law over Curios/Core, put to every position of a file that writes every form Curios/Core writes beyond a program's.
#[test]
fn a_comment_keeps_its_place_in_core_text_from_every_position() {
    let lines = lines(EVERY_FORM);
    let wandering = positions(&lines)
        .into_iter()
        .filter_map(|position| misplaced("a.crsc", &lines, position, Format::default()))
        .collect::<Vec<_>>();

    assert!(
        wandering.is_empty(),
        "{} positions do not keep their comment:\n\n{}",
        wandering.len(),
        wandering.join("\n\n")
    );
}

/// A line that ends in an opener the tree records, behind another opener: of a lambda or a tuple type's function in a call, a list and a tuple type, of a list in a tuple, and of a lambda behind the parenthesis the grammar asks for around what a call, a projection and an operator begin with, alone, in a call, and one inside another. A canonical file breaks after few of these, so each is written broken.
const OPENINGS: [&str; 9] = [
    "def opened: Shape =\n    f((\n        x: Nat) => x);\n",
    "def opened: Shape =\n    [(\n        x: Nat) => x];\n",
    "def opened: Type =\n    {(\n        Nat) -> Nat, Nat};\n",
    "def opened: Shape =\n    ([\n        first], second);\n",
    "def opened: Shape =\n    ((\n        x: Nat) => x)(second);\n",
    "def opened: Shape =\n    ((\n        x: Nat) => x)(second)(third);\n",
    "def opened: Shape =\n    ((\n        x: Nat) => x).field;\n",
    "def opened: Shape =\n    f(((\n        x: Nat) => x)(second));\n",
    "def opened: Shape =\n    (((\n        x: Nat) => x)(second) + third) * fourth;\n",
];

/// A comment written after the last of the openers a line ends in stays after it, riding the line or on the next, whatever parentheses stand before it: it belongs to what that opener opens.
#[test]
fn a_comment_after_an_opener_stays_after_it_whatever_the_openers_open() {
    let wandering = OPENINGS
        .iter()
        .flat_map(|source| {
            let lines = lines(source);
            [(1, true), (2, false)]
                .into_iter()
                .filter_map(|position| misplaced("a.crs", &lines, position, Format::default()))
                .collect::<Vec<_>>()
        })
        .collect::<Vec<_>>();

    assert!(
        wandering.is_empty(),
        "{} openings do not keep their comment:\n\n{}",
        wandering.len(),
        wandering.join("\n\n")
    );
}

/// A comment written after a parenthesis that only groups goes ahead of the term that begins with it: the tree records no such parenthesis, so nothing says that the comment stood inside. A second run leaves it there.
#[test]
fn a_comment_after_a_parenthesis_that_only_groups_goes_ahead_of_the_term() {
    for (held, after) in [
        ("first + second", " * third"),
        ("first + second", "!"),
        ("1", ".0"),
    ] {
        let written = format!("def opened: Shape =\n    ( -- why\n        {held}){after};\n");
        let placed = format!("def opened: Shape =\n    -- why\n    ({held}){after};\n");

        assert_eq!(formatted(&written), placed);
        assert_eq!(formatted(&placed), placed);
    }
}

/// How many positions the sweep below steps over between two it tries. The whole of the tree is some ninety thousand positions, tried again at every admitted format, which is an acceptance measurement rather than a test; a stride prime to every line count walks a different residue through every file.
const STRIDE: usize = 251;

/// Whether `line` opens a top-level item as a canonical source writes one: a head word at column zero.
fn opens_item(line: &str) -> bool {
    [
        "use ", "mod ", "def ", "pub ", "induct ", "struct ", "concept ", "satisfy ", "foreign ",
        "test ",
    ]
    .iter()
    .any(|head| line.starts_with(head))
}

/// The item of `lines` that holds line `index`, with the comments written above it, and `index` counted within it. A comment's place is decided inside the item it is written in, and formatting an item costs its own length where formatting its file costs the file's.
fn item_at<'a>(lines: &[&'a str], index: usize) -> (Vec<&'a str>, usize) {
    // Where an item's own lines begin: its head, or the first of the comment lines standing on it.
    let begins = |head: usize| {
        (0..head)
            .rev()
            .take_while(|above| lines[*above].starts_with("--"))
            .last()
            .unwrap_or(head)
    };
    let starts = (0..lines.len())
        .filter(|line| opens_item(lines[*line]))
        .map(begins)
        .collect::<Vec<_>>();

    let start = starts
        .iter()
        .rev()
        .find(|start| **start <= index)
        .copied()
        .unwrap_or(0);
    let end = starts
        .iter()
        .find(|start| **start > index)
        .copied()
        .unwrap_or(lines.len());

    (lines[start..end].to_vec(), index - start)
}

/// The law over `sources`, each canonical within `format`: every [`STRIDE`]-th position of every source, tried within the item that holds it.
fn assert_every_comment_keeps_its_place(sources: &[(PathBuf, String)], format: Format) {
    let tried = sources
        .iter()
        .enumerate()
        .flat_map(|(file, (_, source))| {
            positions(&lines(source))
                .into_iter()
                .map(move |position| (file, position))
        })
        .step_by(STRIDE)
        .collect::<Vec<_>>();
    assert!(tried.len() > 100, "only {} positions tried", tried.len());

    let wandering = tried
        .into_iter()
        .filter_map(|(file, (index, rides))| {
            let (path, source) = &sources[file];
            let whole = lines(source);
            let (item, within) = item_at(&whole, index);
            // An item cut where the source does not divide is tried in its whole file instead.
            let alone = format!("{}\n", item.join("\n").trim_end());
            let divides = Formatted::from_source(
                &Source::inline(&alone),
                WrittenIn::Program,
                format,
                &SYNTAX,
            ) == Ok(Formatted::Unchanged(alone.clone()));
            let fault = match divides {
                true => misplaced("a.crs", &item, (within, rides), format),
                false => misplaced("a.crs", &whole, (index, rides), format),
            };

            fault.map(|fault| format!("{}: {fault}", path.display()))
        })
        .collect::<Vec<_>>();

    assert!(
        wandering.is_empty(),
        "{} positions do not keep their comment:\n\n{}",
        wandering.len(),
        wandering.join("\n\n")
    );
}

/// The same law over the sources of the tree, which hold the shapes no fixture thought of, as the formatter writes them at every line width and indentation a file may be formatted within, where at the narrowest far more of their lines break: a match kept on one line by the defaults and at each extreme the settings admit.
#[test]
fn a_comment_keeps_its_place_in_the_sources_of_the_tree_at_every_width() {
    at_every_admitted_format(|format| {
        let written = sources_of_the_tree()
            .into_iter()
            .map(|(path, source)| {
                let held = Source::held(path.clone(), source.as_str());
                match Formatted::from_source(&held, WrittenIn::of(&path), format, &SYNTAX) {
                    Ok(Formatted::Unchanged(text) | Formatted::Changed(text)) => (path, text),
                    Err(refusal) => {
                        panic!("{}: {refusal}", path.display(), refusal = refusal.render())
                    }
                }
            })
            .collect::<Vec<_>>();

        assert_every_comment_keeps_its_place(&written, format);
    });
}

/// A comment written under an arm's arrow, on a line of its own, stays there: between `=>` and the body it leads.
#[test]
fn a_comment_under_an_arms_arrow_stays_under_it() {
    let source = "def f(n: /std/Nat) -> /std/Nat =>\n    match n\n    | 0 => 1\n    | p + 1 =>\n        -- what the successor case does\n        p\n    end;\n\nf(1)\n";
    assert_eq!(formatted(source), source);
}

/// A comment riding an arm's arrow stays on the arm it was written on, and the body it pushed down goes one level in.
#[test]
fn a_comment_riding_an_arms_arrow_stays_on_its_arm() {
    let source = "def f(o: /std/Option(/std/Nat)) -> /std/Nat =>\n    match o\n    | some(x) => -- the value\n        x\n    | none() => -- nothing\n        0\n    end;\n\nf(o)\n";
    assert_eq!(formatted(source), source);
}

/// A witness block that holds no entry keeps the comments written in and after it, where the next declaration used to take them.
#[test]
fn a_comment_in_or_after_a_witness_block_with_no_entry_stays_with_it() {
    let source = concat!(
        "satisfy Spell(Point) {\n",
        "    -- above\n",
        "    .. -- beside\n",
        "} -- after\n",
        "\n",
        "satisfy Marker(Nat) {} -- after the empty one\n",
        "\n",
        "concept Marker(A: Type): Type {}\n",
    );
    assert_eq!(formatted(source), source);
}

/// A comment riding an opener and one leading the first member are two lines of output, where one line holding both would read back as a single comment and be refused.
#[test]
fn a_comment_riding_an_opener_and_one_leading_the_first_member_keep_their_lines() {
    let source = concat!(
        "def build: Shape =\n",
        "    some_long_function_name( -- opener\n",
        "        -- leads the first\n",
        "        argument_one,\n",
        "        argument_two);\n",
    );
    assert_eq!(formatted(source), source);
}

/// A record's closer rides its last field after a space, and a comment riding that field rides on past the closer, as it does past a list's — whether the closer was written riding or on a line of its own.
#[test]
fn a_comment_riding_a_records_last_field_follows_the_closer() {
    let canonical = concat!(
        "def point: Point =\n",
        "    Point {\n",
        "        first = some_long_function_name(argument_one, argument_two), -- rides the first\n",
        "        second = another_long_function_name(argument_three, argument_four) }; -- rides the last\n",
    );
    let written = concat!(
        "def point: Point =\n",
        "    Point {\n",
        "        first = some_long_function_name(argument_one, argument_two), -- rides the first\n",
        "        second = another_long_function_name(argument_three, argument_four), -- rides the last\n",
        "    };\n",
    );

    assert_eq!(formatted(canonical), canonical);
    assert_eq!(formatted(written), canonical);
}

/// A comment written before a closer stays in its block, at the members' column, with the closer on the line below: one fixture for every shape that closes — a `use` group, an inline module, the three declaration bodies, a telescope and its item's terminator, a tuple, a list, a packed literal, a tuple type, a struct literal, a call in both layouts, a parenthesized operand, a tuple of one, an empty call and a ladder.
#[test]
fn a_comment_before_a_closer_stays_at_its_members_column() {
    let source = concat!(
        "use /std/{Nat, Bool\n",
        "    -- Str,\n",
        "}\n",
        "\n",
        "pub mod Inner {\n",
        "    pub def one: Nat =\n",
        "        1;\n",
        "    -- pub def two: Nat = 2;\n",
        "}\n",
        "\n",
        "struct Point: pub Type {\n",
        "    x: Nat,\n",
        "    -- y: Nat,\n",
        "}\n",
        "\n",
        "concept Marker(A: Type): Type {\n",
        "    -- nothing yet\n",
        "}\n",
        "\n",
        "satisfy Spell(Point) {\n",
        "    ..\n",
        "    -- after the dots\n",
        "}\n",
        "\n",
        "def fold(\n",
        "    first: Nat,\n",
        "    -- second: Nat,\n",
        ") -> Nat =>\n",
        "    first\n",
        "    -- before the terminator\n",
        ";\n",
        "\n",
        "def pair: Shape =\n",
        "    (\n",
        "        first,\n",
        "        second\n",
        "        -- third,\n",
        "    );\n",
        "\n",
        "def listed: Shape =\n",
        "    [first, second\n",
        "        -- third,\n",
        "    ];\n",
        "\n",
        "def packed: Bytes =\n",
        "    0x[\n",
        "        1, 2\n",
        "        -- 3,\n",
        "    ];\n",
        "\n",
        "def Record: Type =\n",
        "    {\n",
        "        first: Nat\n",
        "        -- second: Nat,\n",
        "    };\n",
        "\n",
        "def point: Point =\n",
        "    Point {\n",
        "        first = 1\n",
        "        -- second = 2,\n",
        "    };\n",
        "\n",
        "def called: Shape =\n",
        "    some_function(\n",
        "        first,\n",
        "        second\n",
        "        -- third,\n",
        "    );\n",
        "\n",
        "def hugged: Shape =\n",
        "    List/map(names, (name) => name\n",
        "        -- the body's last word\n",
        "    );\n",
        "\n",
        "def grouped: Nat =\n",
        "    (first + second\n",
        "        -- + third\n",
        "    )\n",
        "        * fourth;\n",
        "\n",
        "def single: Shape =\n",
        "    (first,\n",
        "        -- nothing more\n",
        "    );\n",
        "\n",
        "def empty: Shape =\n",
        "    some_function(\n",
        "        -- no arguments yet\n",
        "    );\n",
        "\n",
        "def matched(o: Option(Nat)) -> Nat =>\n",
        "    match o\n",
        "    | some(x) => x\n",
        "    | none() => 0\n",
        "    -- | other() => 1\n",
        "    end;\n",
    );
    assert_eq!(formatted(source), source);
}

/// A comment beside what the printer leaves out or spells another way keeps its line: behind the parentheses the tree does not record, riding the arrow after a pattern whose numeral changes the case of its digits or whose character, typed raw where no reader sees it, takes its escape, and before a closer behind a parenthesis. A numeral pattern keeps the radix and the width it was written with.
#[test]
fn a_comment_beside_what_the_printer_respells_or_leaves_out_keeps_its_line() {
    let written = concat!(
        "def grouped: Nat =\n",
        "    ((first + second)) -- after the redundant pair\n",
        "        * third;\n",
        "\n",
        "def dispatched(c: Nat) -> Nat =>\n",
        "    match c\n",
        "    | 0x3e => -- after a numeral\n",
        "        1\n",
        "    | '\u{200B}' => -- after a character\n",
        "        2\n",
        "    | 0x10 => 3\n",
        "    | 0b0101 => 4\n",
        "    | 007 => 5\n",
        "    | _ => 0\n",
        "    end;\n",
        "\n",
        "def tuple: Shape =\n",
        "    ((first), -- after a parenthesized member\n",
        "     (second));\n",
        "\n",
        "def listed: Shape =\n",
        "    [\n",
        "        first,\n",
        "        (second)\n",
        "        -- before the closer, behind a parenthesis\n",
        "    ];\n",
    );
    let canonical = concat!(
        "def grouped: Nat =\n",
        "    (first + second) -- after the redundant pair\n",
        "        * third;\n",
        "\n",
        "def dispatched(c: Nat) -> Nat =>\n",
        "    match c\n",
        "    | 0x3E => -- after a numeral\n",
        "        1\n",
        "    | '\\u{200B}' => -- after a character\n",
        "        2\n",
        "    | 0x10 => 3\n",
        "    | 0b0101 => 4\n",
        "    | 007 => 5\n",
        "    | _ => 0\n",
        "    end;\n",
        "\n",
        "def tuple: Shape =\n",
        "    (\n",
        "        first, -- after a parenthesized member\n",
        "        second);\n",
        "\n",
        "def listed: Shape =\n",
        "    [first, second\n",
        "        -- before the closer, behind a parenthesis\n",
        "    ];\n",
    );

    assert_eq!(formatted(written), canonical);
    assert_eq!(formatted(canonical), canonical);
}
