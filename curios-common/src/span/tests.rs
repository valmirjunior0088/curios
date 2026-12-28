use {
    super::*,
    crate::runs,
    std::{env, ptr},
};

/// The line of `span`'s pane, and its marks behind the padding that stands them under what they mark.
fn paned(span: &Span) -> (String, String) {
    let pane = span.pane();

    (pane.line, format!("{}{}", pane.indent, pane.marks))
}

/// A pane's line and its padded marks, as [`paned`] gives them.
fn paned_as(line: &str, marks: &str) -> (String, String) {
    (line.to_string(), marks.to_string())
}

#[test]
fn line_column_is_one_based_and_counts_scalars() {
    let source = Source::inline("first\nsécond line\n");

    // `l` of "line": line 2, after "sécond " — seven scalars in, so column 8 despite the two-byte `é`.
    let offset = source.text.find("line").unwrap();
    let span = Span::new(Arc::clone(&source), offset, offset + 4);
    assert_eq!(span.line_column(), (2, 8));

    // The very first byte.
    let span = Span::new(source, 0, 1);
    assert_eq!(span.line_column(), (1, 1));
}

#[test]
fn an_offset_is_found_by_the_line_and_column_it_is_named_by() {
    let source = Source::inline("first\nsécond line\n\nlast");

    for offset in (0..=source.text.len()).filter(|offset| source.text.is_char_boundary(*offset)) {
        let (line, column) = Span::new(Arc::clone(&source), offset, offset).line_column();
        assert_eq!(source.offset_of(line, column), Some(offset));
    }

    // A column past a line's end, a line past the last and a count from zero name nothing.
    assert_eq!(source.offset_of(1, 7), None);
    assert_eq!(source.offset_of(5, 1), None);
    assert_eq!(source.offset_of(0, 1), None);
    assert_eq!(source.offset_of(1, 0), None);
}

#[test]
fn caret_aligns_by_columns_on_non_ascii_lines() {
    let source = Source::inline("sécond line\n");

    // "line" starts at byte 8 but after seven columns — seven spaces of padding, four carets.
    let offset = source.text.find("line").unwrap();
    let span = Span::new(Arc::clone(&source), offset, offset + 4);
    assert_eq!(paned(&span), paned_as("sécond line", "       ^^^^"));

    // A span covering the two-byte `é` is one column wide — one caret, one space of padding.
    let offset = source.text.find('é').unwrap();
    let span = Span::new(source, offset, offset + 'é'.len_utf8());
    assert_eq!(paned(&span), paned_as("sécond line", " ^"));
}

// A wide character takes two columns on a terminal and a combining mark none, so the caret stands under what it underlines: after `日本 ` the padding is five spaces, an ideograph is two carets, and an `e` with its accent written as two scalars pads as the one column it is drawn in.
#[test]
fn caret_stands_under_wide_characters_and_combined_marks() {
    let source = Source::inline("日本 = e\u{301}x\n");

    let offset = source.text.find('=').unwrap();
    let span = Span::new(Arc::clone(&source), offset, offset + 1);
    assert_eq!(paned(&span), paned_as("日本 = e\u{301}x", "     ^"));

    let offset = source.text.find('本').unwrap();
    let span = Span::new(Arc::clone(&source), offset, offset + '本'.len_utf8());
    assert_eq!(paned(&span), paned_as("日本 = e\u{301}x", "  ^^"));

    let offset = source.text.find('x').unwrap();
    let span = Span::new(source, offset, offset + 1);
    assert_eq!(paned(&span), paned_as("日本 = e\u{301}x", "        ^"));
}

#[test]
fn caret_padding_reproduces_the_tabs_the_printed_line_keeps() {
    let source = Source::inline("\t\tvalue\n");

    // The line is printed verbatim, so the padding carries the same two tabs rather than two spaces: a space each would move the caret one column where the text moves eight.
    let offset = source.text.find("value").unwrap();
    let span = Span::new(Arc::clone(&source), offset, offset + 5);
    assert_eq!(paned(&span), paned_as("\t\tvalue", "\t\t^^^^^"));
}

// A terminal obeys what a comment may hold, so a pane draws none of it: an escape sequence would clear the screen the report is read on, and a turned direction would show a line other than the one written. Each stands as one column, which the marks count.
#[test]
fn a_pane_draws_a_character_a_terminal_obeys_as_what_stands_in_for_it() {
    for (written, shown) in [
        ('\0', '␀'),
        ('\u{1B}', '␛'),
        ('\u{7F}', '␡'),
        ('\u{9B}', '\u{FFFD}'),
        ('\u{202E}', '\u{FFFD}'),
        ('\u{2066}', '\u{FFFD}'),
    ] {
        let source = Source::inline(format!("a {written}[2J x\n"));
        let line = format!("a {shown}[2J x");

        let offset = source.text.find('x').unwrap();
        let span = Span::new(Arc::clone(&source), offset, offset + 1);
        assert_eq!(paned(&span), paned_as(&line, "       ^"));

        let span = Span::new(source, 2, offset - 1);
        assert_eq!(paned(&span), paned_as(&line, "  ^^^^"));
    }
}

// A line ended by a carriage return and a line feed is drawn as one ended by the line feed alone, its marks too, where what they mark runs past the line's end.
#[test]
fn a_carriage_return_before_a_lines_break_is_not_drawn() {
    let source = Source::inline("first\r\nsecond\r\n");

    let span = Span::new(Arc::clone(&source), 2, 9);
    assert_eq!(paned(&span), paned_as("first", "  ^^^"));

    let span = Span::new(source, 5, 7);
    assert_eq!(paned(&span), paned_as("first", "     ^"));
}

/// A report is a block: what it says, what that rests on along a trunk, each further place closed by what stands there, and its own place closing it under the word of what it is, an empty line of the trunk above and below each pane of code.
#[test]
fn a_report_is_a_block_closed_by_its_own_place() {
    let source = Source::held("lib.crs", "let a = 1;\nlet a = 2;\n");
    let first = Span::new(Arc::clone(&source), 4, 5);
    let second = Span::new(source, 15, 16);

    let report = Report::at(second, "`a` is already declared")
        .stating("a name is declared once in its module")
        .noting(first, "first declared here");

    assert_eq!(
        report.rendered(Kind::Error, &Style::plain()),
        concat!(
            "`a` is already declared\n",
            "│  a name is declared once in its module\n",
            "│\n",
            "│  1 │ let a = 1;\n",
            "│    │     ^\n",
            "│\n",
            "├─ first declared here; lib.crs:1:5\n",
            "│\n",
            "│  2 │ let a = 2;\n",
            "│    │     ^\n",
            "│\n",
            "└─ [error] lib.crs:2:5",
        )
    );
}

/// A declaration's block closes on its place and shows none of its code, which follows the block whole; its ways out stand above the close as every report's do.
#[test]
fn a_declarations_block_closes_on_its_place_with_no_pane() {
    let source = Source::held("lib.crs", "pub def a = 1;\n");
    let label = Span::new(source, 8, 9);

    let report = Report::at(label, "/lib/a")
        .stating("public definition")
        .trying("curios wonder --witnesses /lib/a");

    assert_eq!(
        report.rendered(Kind::Declaration, &Style::plain()),
        concat!(
            "/lib/a\n",
            "│  public definition\n",
            "├─ try; curios wonder --witnesses /lib/a\n",
            "└─ [declaration] lib.crs:1:9",
        )
    );
}

/// A listing's block hangs each entry on its trunk above its ways out: an entry's first line behind a `├─`, and the rest of it beneath on the trunk.
#[test]
fn a_listings_block_hangs_each_entry_on_its_trunk() {
    let report = Report::about(
        About::Named("/lib/shapes".to_string()),
        Said::line("/lib/shapes"),
    )
    .stating("public module, exposing 2 names and 0 modules")
    .trying("curios wonder --name /lib/shapes/area");
    let entries = [
        "pub induct Shape: pub Type\n| circle(Nat)\nend".to_string(),
        "pub def area(shape: Shape) -> Nat".to_string(),
    ];

    assert_eq!(
        report.listing(Kind::Module, &Style::plain(), &entries),
        concat!(
            "/lib/shapes\n",
            "│  public module, exposing 2 names and 0 modules\n",
            "├─ pub induct Shape: pub Type\n",
            "│  | circle(Nat)\n",
            "│  end\n",
            "├─ pub def area(shape: Shape) -> Nat\n",
            "├─ try; curios wonder --name /lib/shapes/area\n",
            "└─ [module] /lib/shapes",
        )
    );
}

/// A block whose entries show what it is about quotes no code at its own place, and the same block with none quotes it.
#[test]
fn a_block_quotes_its_place_only_where_no_entry_shows_it() {
    let text = "def point: {along: Nat};\n";
    let at = text.find("along").unwrap();
    let place = Span::new(Source::held("lib.crs", text), at, at + 5);
    let report = Report::about(About::Place(place), Said::line("along")).stating("a field");
    let entry = "struct Point: pub Type {\n    along: Nat,\n}".to_string();

    assert_eq!(
        report.listing(Kind::Field, &Style::plain(), &[entry]),
        concat!(
            "along\n",
            "│  a field\n",
            "├─ struct Point: pub Type {\n",
            "│      along: Nat,\n",
            "│  }\n",
            "└─ [field] lib.crs:1:13",
        )
    );
    assert_eq!(
        report.listing(Kind::Field, &Style::plain(), &[]),
        concat!(
            "along\n",
            "│  a field\n",
            "│\n",
            "│  1 │ def point: {along: Nat};\n",
            "│    │             ^^^^^\n",
            "│\n",
            "└─ [field] lib.crs:1:13",
        )
    );
}

/// Every pane of one report shares a gutter: a line's number ends in the column the widest ends in, so the code of each begins in one column.
#[test]
fn the_panes_of_a_report_share_one_gutter() {
    let text = format!("{}let a = b;\nlet b = a;\n", "\n".repeat(8));
    let source = Source::held("lib.crs", text.clone());
    let ninth = text.find("a =").unwrap();
    let tenth = text.find("b =").unwrap();
    let report = Report::at(
        Span::new(Arc::clone(&source), ninth, ninth + 1),
        "`a` and `b` need one another",
    )
    .noting(Span::new(source, tenth, tenth + 1), "`b` is declared here");

    assert_eq!(
        report.rendered(Kind::Error, &Style::plain()),
        concat!(
            "`a` and `b` need one another\n",
            "│\n",
            "│  10 │ let b = a;\n",
            "│     │     ^\n",
            "│\n",
            "├─ `b` is declared here; lib.crs:10:5\n",
            "│\n",
            "│   9 │ let a = b;\n",
            "│     │     ^\n",
            "│\n",
            "└─ [error] lib.crs:9:5",
        )
    );
}

/// A report about a file as a whole, or a thing by its name, closes on it with no code shown, and each way out is a branch above that line, behind `try`.
#[test]
fn a_report_about_a_file_or_a_name_closes_on_it_under_its_ways_out() {
    let said = || {
        let mut said = Said::line("not read here");
        said.stating("`run` reads no Curios/Core");
        said
    };
    let reader = Style {
        here: Some("/work/app".into()),
        ..Style::plain()
    };

    assert_eq!(
        Report::about(About::Path("/work/app/src/lib.crsc".into()), said())
            .trying("curios wonder src/lib.crsc")
            .rendered(Kind::Error, &reader),
        concat!(
            "not read here\n",
            "│  `run` reads no Curios/Core\n",
            "├─ try; curios wonder src/lib.crsc\n",
            "└─ [error] src/lib.crsc",
        )
    );
    assert_eq!(
        Report::about(About::Named("<stdin>".into()), said())
            .trying("curios wonder --core -")
            .rendered(Kind::Error, &reader),
        concat!(
            "not read here\n",
            "│  `run` reads no Curios/Core\n",
            "├─ try; curios wonder --core -\n",
            "└─ [error] <stdin>",
        )
    );
}

/// A reader who lists reports by their first line is shown the message alone, so the message holds each way out as well, beneath the facts; what the report is about is asked for apart, since a place may stand beside the message already.
#[test]
fn a_listed_report_holds_its_ways_out() {
    let mut said = Said::line("not fetched");
    said.stating("`json` is fetched from `https://example.org/json` at `v1`");
    said.stating("nothing has materialized it");
    let report =
        Report::about(About::Path("/work/curios.toml".into()), said).trying("curios curate");

    assert_eq!(
        report.listed(),
        concat!(
            "not fetched: `json` is fetched from `https://example.org/json` at `v1`\n",
            "  nothing has materialized it\n",
            "  try `curios curate`",
        )
    );
    assert_eq!(
        report.closes_on(&Style::plain()).as_deref(),
        Some("/work/curios.toml")
    );
    assert_eq!(
        Report::unlocated("not fetched").closes_on(&Style::plain()),
        None
    );
}

/// What a report quotes is drawn as a pane's line is, in every part of its block: a manifest's URL quoted in a fact, a note, a way out and the name it closes on each show the escape they hold as its picture, and the block holds no escape a terminal would obey.
#[test]
fn a_report_draws_what_it_quotes_as_a_pane_draws_its_line() {
    let quoted = "file:///x/\u{1B}[2J";
    let shown = "file:///x/␛[2J";
    let source = Source::inline("a\n");
    let mut said = Said::line(format!("fetch of {quoted} failed"));
    said.stating(format!("`git fetch {quoted}` failed"));

    let rendered = Report::about(About::Named(quoted.into()), said)
        .noting(Span::new(source, 0, 1), format!("fetched from {quoted}"))
        .trying(format!("git clone {quoted}"))
        .rendered(Kind::Error, &Style::plain());

    assert!(!rendered.contains('\u{1B}'), "{rendered:?}");
    assert_eq!(rendered.matches(shown).count(), 5, "{rendered}");
}

/// A report about no place closes on its word alone, and one about text no file holds on the line and the column.
#[test]
fn a_report_closes_on_what_it_has_of_a_place() {
    assert_eq!(
        Report::unlocated("unused dependency").rendered(Kind::Lint, &Style::plain()),
        "unused dependency\n└─ [lint]"
    );

    let span = Span::new(Source::inline("x\n"), 0, 1);
    assert_eq!(
        Report::at(span, "`x` is not in scope").rendered(Kind::Error, &Style::plain()),
        "`x` is not in scope\n│\n│  1 │ x\n│    │ ^\n│\n└─ [error] 1:1"
    );
}

// What paints a page reads a report's roles back out of its codes, so one the quoted line holds would be taken for the report's own.
#[test]
fn a_painted_report_over_a_line_that_holds_a_code_reads_back_as_the_plain_one() {
    let source = Source::inline("let a = 1; -- \u{1B}[31m and \u{1B}[\n");
    let report = Report::at(Span::new(source, 4, 5), "a headline");
    let painted = Style {
        painted: true,
        ..Style::plain()
    };

    let read = runs(&report.rendered(Kind::Error, &painted))
        .into_iter()
        .map(|(_, text)| text)
        .collect::<String>();

    assert_eq!(read, report.rendered(Kind::Error, &Style::plain()));
}

/// Colour is a layer: what a reader who sees it is written, stripped of its codes, is what one who does not is written, and only what went wrong is painted as trouble.
#[test]
fn a_painted_report_stripped_of_its_codes_is_the_plain_one() {
    let stripped = |text: &str| {
        let mut plain = String::new();
        let mut rest = text;
        while let Some((before, coded)) = rest.split_once("\x1b[") {
            plain.push_str(before);
            rest = coded.split_once('m').map_or("", |(_, after)| after);
        }
        plain + rest
    };
    let painted = Style {
        here: None,
        painted: true,
    };
    let report = Report::at(
        Span::new(Source::held("lib.crs", "let a = 2;\n"), 4, 5),
        "`a` is already declared",
    )
    .stating("delete one");

    for kind in [Kind::Error, Kind::Goal, Kind::Lint] {
        let seen = report.rendered(kind, &painted);
        assert_eq!(stripped(&seen), report.rendered(kind, &Style::plain()));
        assert_eq!(
            seen.contains("\x1b[31m"),
            kind == Kind::Error,
            "{kind:?}: {seen:?}"
        );
    }
}

#[test]
fn a_line_within_the_width_is_quoted_whole() {
    let line = "x".repeat(MAX_LINE_WIDTH);
    let source = Source::inline(format!("{line}\n"));
    let span = Span::new(Arc::clone(&source), 50, 51);

    let (quoted, _) = paned(&span);
    assert_eq!(quoted, line);
}

#[test]
fn a_line_past_the_width_is_quoted_as_a_window_around_its_mark() {
    let line = format!("{}mark{}", "a".repeat(500), "b".repeat(500));
    let source = Source::inline(format!("{line}\n"));
    let offset = line.find("mark").unwrap();
    let span = Span::new(Arc::clone(&source), offset, offset + 4);

    // A third of the window stands before the mark, the rest after it, and each cut end is marked; the caret stands under the mark as the window draws it.
    let before = MAX_LINE_WIDTH / 3;
    let shown = format!(
        "…{}mark{}…",
        "a".repeat(before),
        "b".repeat(MAX_LINE_WIDTH - before - 4)
    );
    assert_eq!(
        paned(&span),
        (shown, format!("{}^^^^", " ".repeat(1 + before)))
    );
    assert_eq!(span.line_column(), (1, 501));
}

#[test]
fn a_mark_near_a_long_line_s_end_is_quoted_with_the_end() {
    let line = format!("{}end", "a".repeat(500));
    let source = Source::inline(line.clone());
    let span = Span::new(Arc::clone(&source), 500, 503);

    // Fewer scalars stand after the mark than the window holds, so the window ends where the line does, cut at its start alone.
    let shown = format!("…{}end", "a".repeat(MAX_LINE_WIDTH - 3));
    assert_eq!(
        paned(&span),
        (shown, format!("{}^^^", " ".repeat(1 + MAX_LINE_WIDTH - 3)))
    );
}

#[test]
fn a_span_wider_than_the_window_is_underlined_to_its_edge() {
    let line = "c".repeat(1_000);
    let source = Source::inline(line);
    let span = Span::new(Arc::clone(&source), 0, 1_000);

    let (_, marks) = paned(&span);
    assert_eq!(marks, "^".repeat(MAX_LINE_WIDTH));
}

#[test]
fn a_place_is_named_on_every_line_of_a_text_without_a_final_break() {
    let source = Source::inline("one\ntwo\nthree");
    let last = source.text.find("three").unwrap();

    assert_eq!(
        Span::new(Arc::clone(&source), last, last).line_column(),
        (3, 1)
    );
    assert_eq!(source.offset_of(3, 6), Some(source.text.len()));
    assert_eq!(source.offset_of(4, 1), None);
}

/// A place is spelled by its file where one holds the text, and by its source's name, as it is held, where none does: whoever reads it, wherever they stand, a name is no path of theirs.
#[test]
fn a_place_no_file_holds_is_spelled_by_its_name_wherever_its_reader_stands() {
    let name = SourceName::of("std", Path::new("List.crs")).expect("a plain path");
    let text = "let a = 1;\n";
    let anywhere = Style {
        here: Some(PathBuf::from("/std")),
        painted: false,
    };

    let named = Span::new(Source::named(name.clone(), text), 4, 5);
    assert_eq!(named.place(&Style::plain()), "/std/List.crs:1:5");
    assert_eq!(named.place(&anywhere), "/std/List.crs:1:5");

    let filed = Span::new(
        Arc::new(Source::of(
            Some(name),
            Some(PathBuf::from("List.crs")),
            text,
        )),
        4,
        5,
    );
    assert_eq!(filed.place(&Style::plain()), "List.crs:1:5");
}

/// What is said is built a line at a time: the first line begun is what is said and every one begun after it a fact, and written out as one text each fact stands beneath, indented, a fact that runs over lines keeping its own.
#[test]
fn what_is_said_is_a_line_and_the_facts_begun_after_it() {
    let mut said = Said::default();
    said.text("type ");
    said.text("mismatch");
    said.fact();
    said.text("inferred: `Nat`");
    said.stating("expected: List(\n  Str)");

    assert_eq!(
        said.to_string(),
        "type mismatch\n  inferred: `Nat`\n  expected: List(\n    Str)"
    );
    let report = Report::of(None, said);
    assert_eq!(report.headline, "type mismatch");
    assert_eq!(report.facts, ["inferred: `Nat`", "expected: List(\n  Str)"]);
    assert_eq!(
        report.rendered(Kind::Error, &Style::plain()),
        "type mismatch\n│  inferred: `Nat`\n│  expected: List(\n│    Str)\n└─ [error]"
    );
}

/// What the system says of a refusal is worded in lower case: the kinds a reader acts on the same on every system, and any other in the system's words without its number.
#[test]
fn an_os_error_is_worded_without_its_number() {
    assert_eq!(
        OsError(&io::Error::from_raw_os_error(2)).to_string(),
        "no such file or directory"
    );
    assert_eq!(
        OsError(&io::Error::from(io::ErrorKind::PermissionDenied)).to_string(),
        "permission denied"
    );
    assert_eq!(
        OsError(&io::Error::other(
            "Stream did not contain valid UTF-8 (os error 92)"
        ))
        .to_string(),
        "stream did not contain valid UTF-8"
    );
}

/// A limit and a want of memory are one refusal to whoever asked for a thread or a process, and any other is worded as an operation's is.
#[test]
fn a_start_the_system_refuses_is_told_as_no_more_to_be_had() {
    for kind in [io::ErrorKind::WouldBlock, io::ErrorKind::OutOfMemory] {
        assert_eq!(
            Unstarted(&io::Error::from(kind)).to_string(),
            "the system will start no more threads or processes, since a limit on them is met or no memory is left"
        );
    }
    assert_eq!(
        Unstarted(&io::Error::from(io::ErrorKind::NotFound)).to_string(),
        "no such file or directory"
    );
}

/// A file that does not exist is spelled by its canonical parent and its name, and a bare name's parent is the current directory — not the empty path, which canonicalizes to nothing and left the relative name as given, so every caller read it as a path with no directory at all.
#[test]
fn a_bare_name_the_disk_does_not_hold_is_spelled_under_the_current_directory() {
    let here = env::current_dir().unwrap().canonicalize().unwrap();

    assert_eq!(
        identity(Path::new("curios-does-not-exist.crs")),
        here.join("curios-does-not-exist.crs")
    );
    assert_eq!(
        identity(Path::new("src/curios-does-not-exist.crs")),
        here.join("src").join("curios-does-not-exist.crs")
    );
}

/// A source spells its file once: asked again it hands back the spelling it found, the same allocation, which is what a reader telling many sources' files apart at every check pays once a source; text no file holds spells none, and a source held as another file's spells that file.
#[test]
fn a_source_spells_its_file_once() {
    let file = Path::new("src/curios-does-not-exist.crs");
    let source = Source::held(file, "");
    let first = source
        .identity()
        .expect("a source held as a file's spells it");

    assert_eq!(first, identity(file));
    assert!(ptr::eq(first, source.identity().expect("spelled again")));
    assert_eq!(Source::inline("").identity(), None);

    let moved = Source::of(None, Some(file.to_path_buf()), "")
        .with_file(Some("src/curios-is-elsewhere.crs".into()));
    assert_eq!(
        moved.identity(),
        Some(identity(Path::new("src/curios-is-elsewhere.crs")).as_path())
    );
}
