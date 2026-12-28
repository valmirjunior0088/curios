//! `/std/Tui`, for the claims its own tests cannot make.
//!
//! Everything the library *computes* is a `test` declaration in `curios-prelude-build/std/Tui/tests/`, where one compile serves every test of the library. What stays here is what needs the compiler's own answer rather than a program's — a spelling that must be refused, which a test could only express by failing to compile and taking the library's every other test with it — and what needs a terminal: the session bracket and the loop run against the scripted host, whose standard input arrives in chunks a reader suspends between, exactly as a terminal delivers keystrokes.

use {
    crate::test_support::*,
    curios_abi::{Answered, Failure, HostOp, TtySize},
    curios_common::fill,
    curios_native::{ForeignBindings, test_support::*},
};

// The palette bound is a decided proposition, so an index past the sixteen is refused where it is written rather than clamped or wrapped at runtime.
#[test]
fn a_palette_index_past_the_sixteen_is_refused() {
    let source = r#"
        use /std/{Tui}
        use /std/Tui/{Color}
        let picked: Color = Color/ansi(16);
        /std/print("unreachable")
        "#;

    let report = typecheck(source).expect_err("16 is not one of the sixteen");
    assert!(
        report.contains("nothing discharged `/std/Bool/Holds(16 < 16)`"),
        "the refusal should name the bound it could not discharge, got: {report}"
    );
}

/// What standard input delivers, a read's worth at a time.
type Chunks = &'static [&'static [u8]];

// The alternate screen, which a session enters each time it takes the terminal, before anything else it writes: what a terminal prints of a question it does not know is then cleared by the first draw, and not left on the screen the program was started from.
const SCREEN: &str = "\x1b[?1049h";

// What a session asks the terminal where it opens: the three modes it uses where the terminal supports them, and the device attributes last.
const ASKED: &str = "\x1b[?2026$p\x1b[?2027$p\x1b[?2048$p\x1b[c";

// Every mode a session may set, undone in reverse after the update a draw may have left open, which the host writes as it gives the terminal back.
const LEAVE: &str = "\x1b[?2026l\x1b[?2048l\x1b[?2027l\x1b[?1004l\x1b[?2004l\x1b[?25h\x1b[?1049l";

// The answer of a terminal that supports synchronized output and nothing else the session asks after: a chunk scripted first, so the session opens on it and leaves the keys after it to the program.
const SYNCHRONIZED: &[u8] = b"\x1b[?2026;2$y\x1b[?62c";

// The session's scope, both ways round: raw mode on, the alternate screen, the questions, then the three modes a terminal that answered none of them is set up with, in order; and as the scope ends every mode the session may set undone in reverse, then raw mode off — whichever way the body ended.
#[test]
fn a_session_switches_the_terminal_and_restores_it_in_reverse() {
    let (system, io) = MockHost::builder().tty_size(20, 5).build();
    run_text(
        r#"
        use /std/{Str, Io, Show, Tui}
        use /std/Tui/{Session}
        let program() -> Io({}) =>
            let outcome = Io/Try/run(Io/Try/scope((scope) => let s = Session/open(scope)!; Io/Try/pure("inside")))!;
            match outcome
            | success(s) => /std/print(s)
            | failure(e) => /std/print(Show/show(e))
            end;
        program()
        "#,
        system,
    )
    .expect("expected result");
    let output = String::from_utf8_lossy(&io.output()).into_owned();
    let enter = "\x1b[?25l\x1b[?2004h\x1b[?1004h";
    assert_eq!(
        output,
        format!("{SCREEN}{ASKED}{enter}{LEAVE}inside"),
        "{output:?}"
    );
    assert_eq!(io.raw_modes(), vec![true, false]);
}

// A terminal that answers every mode supported is set up with all of them, grapheme clusters and in-band resize set.
#[test]
fn a_session_sets_up_what_the_terminal_confirmed() {
    let (system, io) = MockHost::builder()
        .tty_size(20, 5)
        .stdin_chunks(vec![
            b"\x1b[?2026;2$y\x1b[?2027;2$y\x1b[?2048;2$y\x1b[?62c".to_vec(),
        ])
        .build();
    run_text(
        r#"
        use /std/{Str, Io, Show, Tui}
        use /std/Tui/{Session}
        let program() -> Io({}) =>
            let outcome = Io/Try/run(Io/Try/scope((scope) => let s = Session/open(scope)!; Io/Try/pure("inside")))!;
            match outcome
            | success(s) => /std/print(s)
            | failure(e) => /std/print(Show/show(e))
            end;
        program()
        "#,
        system,
    )
    .expect("expected result");
    let output = String::from_utf8_lossy(&io.output()).into_owned();
    let enter = "\x1b[?25l\x1b[?2004h\x1b[?1004h\x1b[?2027h\x1b[?2048h";
    assert_eq!(
        output,
        format!("{SCREEN}{ASKED}{enter}{LEAVE}inside"),
        "{output:?}"
    );
}

// Without a terminal entering the session fails where it starts, as the `Try` it is, and switches nothing.
#[test]
fn a_session_without_a_terminal_is_refused_before_anything_is_written() {
    let (system, io) = MockHost::builder().build();
    run_text(
        r#"
        use /std/{Str, Io, Show, Tui}
        use /std/Tui/{Session}
        let program() -> Io({}) =>
            let outcome = Io/Try/run(Io/Try/scope((scope) => let s = Session/open(scope)!; Io/Try/pure("inside")))!;
            match outcome
            | success(s) => /std/print(s)
            | failure(e) => /std/print(Show/show(e))
            end;
        program()
        "#,
        system,
    )
    .expect("expected result");
    let output = String::from_utf8_lossy(&io.output()).into_owned();
    assert!(
        !output.contains("inside") && !output.contains("\x1b["),
        "{output:?}"
    );
    assert!(io.raw_modes().is_empty());
}

// The whole path as one program: a listing in a border, driven by scripted keystrokes that arrive one chunk per burst — so the reader waits between them. `down` moves the selection, `q` quits, and the model `run` answers is printed after the session ends. The first frame is written whole; the second is the diff that moved the highlight.
#[test]
fn a_program_runs_against_scripted_keystrokes_and_answers_its_model() {
    let (system, io) = MockHost::builder()
        .tty_size(12, 5)
        .stdin_chunks(vec![
            SYNCHRONIZED.to_vec(),
            b"\x1b[B".to_vec(),
            b"q".to_vec(),
        ])
        .build();
    run_text(LISTING_PROGRAM, system).expect("expected result");
    let output = String::from_utf8_lossy(&io.output()).into_owned();
    assert!(
        output.starts_with(&format!("{SCREEN}{ASKED}")),
        "{output:?}"
    );
    assert!(output.ends_with("\x1b[?1049ltwo"), "{output:?}");
    // The first frame is the whole screen: a clear, the border's corner, the title. The second is a diff: no clear, and the two rows whose highlight moved.
    assert_eq!(output.matches("\x1b[2J").count(), 1, "{output:?}");
    assert_eq!(output.matches("\x1b[?2026h").count(), 2, "{output:?}");
    assert!(output.contains("┌\x1b[1;2Hpick"), "{output:?}");
    assert_eq!(io.raw_modes(), vec![true, false]);
}

// A pause in the keys lets the loop's deadline for the size pass: it asks the terminal's size there and finds it new, so the frame after it is drawn whole, a second clear, where keys that never pause leave it unasked. A key follows the pause before `q`, since a burst that quits draws nothing.
#[test]
fn a_pause_in_the_keys_lets_the_loop_ask_the_size_and_read_a_resize() {
    let (system, io) = MockHost::builder()
        .tty_sizes([(12, 5), (16, 6)])
        .stdin_chunks(vec![SYNCHRONIZED.to_vec(), b"\x1b[B".to_vec()])
        .stdin_pause()
        .stdin_chunks(vec![b"\x1b[A".to_vec(), b"q".to_vec()])
        .mono(
            (0..1_000i64)
                .map(|millis| (millis / 1_000, (millis % 1_000 * 1_000_000).unsigned_abs())),
        )
        .build();
    run_text(LISTING_PROGRAM, system).expect("expected result");
    let output = String::from_utf8_lossy(&io.output()).into_owned();
    assert!(output.ends_with("\x1b[?1049lone"), "{output:?}");
    assert_eq!(output.matches("\x1b[2J").count(), 2, "{output:?}");
}

// What each read of a session answers until its input ends: a space a read, and a word an input.
const READING_PROGRAM: &str = r#"
    use /std/{Str, List, Io, print}
    use /std/ops/{Monad}
    use /std/Tui/{Session, Input}
    let told(event: Input) -> Str =>
        match event
        | paste(told) =>
            match told
            | begun() => "begun"
            | piece(bytes) => Str/of_bytes_lossy(bytes)
            | ended() => "ended"
            | cut() => "cut"
            end
        | key(k), k.alt => "alt"
        | key(k) => match k.code | escape() => "escape" | up() => "up" | _ => "key" end
        | _ => "other"
        end;
    let reads(s: Session) -> Io/Try(Io/Error, {}) =>
        let read = Session/read(s)!;
        match read
        | none() => Monad/lift(print(" closed"))
        | some(events) =>
            let _ = print(Str/concat(" ", Str/join(List/map(events, told), ",")))!;
            reads(s)
        end;
    let program() -> Io({}) =>
        let _ = Io/Try/run(Io/Try/scope((scope) =>
            let s = Session/open(scope)!;
            let _ = print("reads")!;
            reads(s)))!;
        Io/pure(());
    program()
    "#;

// A paste is told as it arrives and nothing waits for its end, its line break never an Enter, after a key as well, and where its opener is cut and the wait for the rest of a key meets it. Where the end never comes, what is typed is told still, a control byte among it, only what may be the end's own beginning is held, and the paste is cut where the input ends.
#[test]
fn a_paste_is_told_as_it_arrives() {
    let cases: [(Chunks, &str); 8] = [
        (
            &[b"\x1b[200~r", b"m", b"\r", b"\x1b[2", b"01~"],
            "reads begun,r m \r ended closed",
        ),
        (
            &[b"a\x1b", b"[200~r", b"m\x1b[201~q"],
            "reads key,begun,r m,ended,key closed",
        ),
        (
            &[b"\x1b", b"[200~r", b"\x1b[201~"],
            "reads begun,r ended closed",
        ),
        (&[b"\x1b[200~r", b"\x03"], "reads begun,r \x03 cut closed"),
        (&[b"\x1b[200~r\x1b[2"], "reads begun,r cut closed"),
        (
            &[b"\x1bO\x1b[200~rm\r\x1b[201~"],
            "reads alt,begun,rm\r,ended closed",
        ),
        (
            &[b"\x1bo\x1b[200~rm\r\x1b[201~"],
            "reads alt,begun,rm\r,ended closed",
        ),
        (
            &[b"\x1b[20", b"0~rm\r\x1b[201~"],
            "reads begun,rm\r,ended closed",
        ),
    ];
    let reading = compile(READING_PROGRAM).expect("the program compiles");
    for (pieces, expected) in cases {
        let chunks = [SYNCHRONIZED]
            .into_iter()
            .chain(pieces.iter().copied())
            .collect();
        let (host, io) = MockHost::builder()
            .tty_size(4, 2)
            .stdin_chunks(chunks)
            .build();
        reading
            .run(host, ForeignBindings::empty())
            .expect("the input ends");
        let output = String::from_utf8_lossy(&io.output()).into_owned();
        assert!(output.contains(expected), "{expected}: {output:?}");
    }
}

// A terminal that answers nothing it is asked has its session opened once it has kept it waiting a second, however long its user types on: with a key every four tenths of a second, the three of that second are the first read's, and each one after them is a read of its own.
#[test]
fn a_terminal_that_answers_nothing_is_waited_on_for_a_second_whoever_types() {
    let (host, io) = MockHost::builder()
        .tty_size(4, 2)
        .stdin_chunks(vec![b"a"; 6])
        // When the session began to wait, and then twice for each arrival it waits for: once for what is left of the second, and once as its wait begins.
        .mono(
            [0, 0, 0, 400, 400, 800, 800, 1_200, 1_200]
                .map(|millis: i64| (millis / 1_000, (millis % 1_000 * 1_000_000).unsigned_abs())),
        )
        .build();
    run_text(READING_PROGRAM, host).expect("the input ends");
    let output = String::from_utf8_lossy(&io.output()).into_owned();

    assert!(
        output.contains("reads key,key,key key key key closed"),
        "{output:?}"
    );
}

// What was read and is no input yet is dropped where the terminal is handed over: a paste left open is told as cut, and one cut past its opening marker's second byte, which no wait ends, is not told at all. The key after the session has the terminal back is that key. The control holds nothing.
#[test]
fn a_release_drops_what_no_read_has_decoded() {
    const RELEASING_PROGRAM: &str = r#"
        use /std/{Str, List, Io, print}
        use /std/ops/{Monad}
        use /std/Tui/{Session, Input}
        let told(event: Input) -> Str =>
            match event
            | paste(begun()) => "begun"
            | paste(piece(_)) => "piece"
            | paste(ended()) => "ended"
            | paste(cut()) => "cut"
            | key(_) => "key"
            | _ => "other"
            end;
        let reads(s: Session) -> Io/Try(Io/Error, {}) =>
            let read = Session/read(s)!;
            match read
            | none() => Monad/lift(print("{closed}"))
            | some(events) =>
                let _ = print(Str/flatten(["{", Str/join(List/map(events, told), ","), "}"]))!;
                let () = Session/release(s, Io/pure(()))!;
                reads(s)
            end;
        let program() -> Io({}) =>
            let _ = Io/Try/run(Io/Try/scope((scope) =>
                let s = Session/open(scope)!;
                reads(s)))!;
            Io/pure(());
        program()
    "#;
    let releasing = compile(RELEASING_PROGRAM).expect("the program compiles");
    for (first, expected) in [
        (&b"a\x1b[200~r"[..], "key,begun,piece|cut|key|closed"),
        (b"a\x1b[20", "key|key|closed"),
        (b"a", "key|key|closed"),
    ] {
        let (host, io) = MockHost::builder()
            .tty_size(4, 2)
            .stdin_chunks(vec![SYNCHRONIZED, first, b"q"])
            .build();
        releasing
            .run(host, ForeignBindings::empty())
            .expect("the input ends");
        let output = String::from_utf8_lossy(&io.output()).into_owned();
        // What the session writes to the terminal stands between two reads' answers.
        let told = output
            .split(['{', '}'])
            .skip(1)
            .step_by(2)
            .collect::<Vec<_>>()
            .join("|");
        assert_eq!(told, expected, "{first:?}: {output:?}");
    }
}

// The start of a key is given its wait by whichever read finds it held, so an Escape is told with nothing typed after it: one that arrives while a key begun before it is waited out, and one pressed while the session opens. A key cut in pieces is one key and no empty read, and an input already decoded is answered after one wait, not held until the key after it is whole. An Escape with a `[` or an `O` alone after it is that key with Alt held. What stands after the pause is typed once a deadline has passed.
#[test]
fn the_start_of_a_key_is_waited_on_by_whichever_read_finds_it() {
    const ESCAPED: &[u8] = b"\x1b[?2026;2$y\x1b[?62c\x1b";
    let cases: [(&[u8], Chunks, Chunks, &str); 7] = [
        (
            SYNCHRONIZED,
            &[b"\x1b", b"a\x1b"],
            &[b"b"],
            "reads alt escape key closed",
        ),
        (
            SYNCHRONIZED,
            &[b"\x1b", b"a\x1b"],
            &[],
            "reads alt escape closed",
        ),
        (ESCAPED, &[], &[b"b"], "reads escape key closed"),
        (SYNCHRONIZED, &[b"\x1b", b"[", b"A"], &[], "reads up closed"),
        (
            SYNCHRONIZED,
            &[b"a\x1b", b"[", b"A"],
            &[],
            "reads key up closed",
        ),
        (SYNCHRONIZED, &[b"\x1b["], &[b"b"], "reads alt key closed"),
        (SYNCHRONIZED, &[b"\x1bO"], &[b"b"], "reads alt key closed"),
    ];
    let reading = compile(READING_PROGRAM).expect("the program compiles");
    for (opening, before, after, expected) in cases {
        let chunks = [opening]
            .into_iter()
            .chain(before.iter().copied())
            .collect();
        let mut host = MockHost::builder().tty_size(4, 2).stdin_chunks(chunks);
        if !after.is_empty() {
            host = host.stdin_pause().stdin_chunks(after.to_vec());
        }
        let (host, io) = host.build();
        reading
            .run(host, ForeignBindings::empty())
            .expect("the input ends");
        let output = String::from_utf8_lossy(&io.output()).into_owned();
        assert!(output.contains(expected), "{expected}: {output:?}");
    }
}

// What each read answers in a program whose own work is ready every sixteen milliseconds and drops the read that waits then, `dropped` for each; the work takes `WORK` milliseconds.
const DROPPING_PROGRAM: &str = r#"
    use /std/{Str, List, Io, print}
    use /std/ops/{Monad}
    use /std/time/{Duration}
    use /std/Tui/{Session, Input}
    let told(event: Input) -> Str =>
        match event
        | paste(told) =>
            match told
            | begun() => "begun"
            | piece(bytes) => Str/of_bytes_lossy(bytes)
            | ended() => "ended"
            | cut() => "cut"
            end
        | key(k) => match k.code | escape() => "escape" | up() => "up" | _ => "key" end
        | _ => "other"
        end;
    let reads(s: Session) -> Io/Try(Io/Error, {}) =>
        let next = Io/timeout(Duration/of_millis(16), Io/Try/run(Session/read(s)))!;
        match next
        | none() =>
            let _ = print(" dropped")!;
            let () = Io/sleep(Duration/of_millis(WORK))!;
            reads(s)
        | some(failure(why)) => Io/Try/raise(why)
        | some(success(none())) => Monad/lift(print(" closed"))
        | some(success(some(events))) =>
            let _ = print(Str/concat(" ", Str/join(List/map(events, told), ",")))!;
            reads(s)
        end;
    let program() -> Io({}) =>
        let _ = Io/Try/run(Io/Try/scope((scope) =>
            let s = Session/open(scope)!;
            let _ = print("reads")!;
            reads(s)))!;
        Io/pure(());
    program()
    "#;

// A read dropped where it waits has lost nothing, and the wait for the rest of a key is the key's and not the read's. In order: an input decoded before the drop is the next read's, and the arrow cut behind it is one arrow; an Escape is told thirty milliseconds after it was found, though no read waits that long; an arrow whose rest arrived while the program was at work is read whole, with nothing left of its wait; a paste, begun in the session or while it opened, stays open through any number of drops; a character cut between its bytes is never taken for a key; and a sequence cut past its second byte, a paste's opening mark among them, waits for its rest however long that takes. Each group of chunks stands behind a pause, and an empty group makes the pause two deadlines long.
#[test]
fn a_dropped_read_loses_nothing_and_starts_no_wait_again() {
    const PASTING: &[u8] = b"\x1b[?2026;2$y\x1b[?62c\x1b[200~r";
    let cases: [(&[Chunks], &str, &str); 8] = [
        (
            &[&[SYNCHRONIZED, b"a\x1b"], &[b"[A"]],
            "0",
            "reads dropped key up closed",
        ),
        (
            &[&[SYNCHRONIZED, b"\x1b"], &[], &[b"q"]],
            "0",
            "reads dropped escape key closed",
        ),
        (
            &[&[SYNCHRONIZED, b"\x1b"], &[b"[A"]],
            "20",
            "reads dropped up closed",
        ),
        (
            &[&[SYNCHRONIZED, b"\x1b[200~r"], &[], &[b"m\r", b"\x1b[201~"]],
            "0",
            "reads begun,r dropped dropped m\r ended closed",
        ),
        (
            &[&[PASTING], &[], &[b"m\r", b"\x1b[201~"]],
            "0",
            "reads begun,r dropped dropped m\r ended closed",
        ),
        (
            &[&[SYNCHRONIZED, b"\xc3"], &[], &[b"\xa9"]],
            "0",
            "reads dropped dropped key closed",
        ),
        (
            &[&[SYNCHRONIZED, b"\x1b[1"], &[], &[b";5A"]],
            "0",
            "reads dropped dropped up closed",
        ),
        (
            &[&[SYNCHRONIZED, b"\x1b[20"], &[], &[b"0~rm\r\x1b[201~"]],
            "0",
            "reads dropped dropped begun,rm\r,ended closed",
        ),
    ];
    // One program for each time a case works between two reads.
    let dropping = ["0", "20"].map(|work| {
        let program = DROPPING_PROGRAM.replace("WORK", work);
        (work, compile(&program).expect("the program compiles"))
    });
    for (groups, work, expected) in cases {
        let mut host = MockHost::builder().tty_size(4, 2);
        for (place, group) in groups.iter().enumerate() {
            if place > 0 {
                host = host.stdin_pause();
            }
            host = host.stdin_chunks(group.to_vec());
        }
        let (host, io) = host.build();
        let (_, dropping) = dropping
            .iter()
            .find(|(made, _)| *made == work)
            .expect("a program is compiled for each case's work");
        dropping
            .run(host, ForeignBindings::empty())
            .expect("the input ends");
        let output = String::from_utf8_lossy(&io.output()).into_owned();
        assert!(output.contains(expected), "{expected}: {output:?}");
    }
}

// A session is a handle: a draw diffs against the frame the last one wrote, and a size asked is the size it knows from then on, so a frame of another size is written whole.
#[test]
fn a_session_remembers_what_it_drew_and_the_size_it_was_told() {
    let (host, io) = MockHost::builder().tty_sizes([(4, 2), (6, 3)]).build();
    run_text(
        r#"
        use /std/{Nat, Io, print}
        use /std/Tui/{Session, View}
        let program() -> Io({}) =>
            let outcome = Io/Try/run(Io/Try/scope((scope) =>
                let s = Session/open(scope)!;
                let _ = Session/draw(s, View/fit(View/blank(4, 2), 4, 2))!;
                let _ = Session/draw(s, View/fit(View/blank(4, 2), 4, 2))!;
                let original = Session/size(s)!;
                let now = Session/measure(s)!;
                let _ = Session/draw(s, View/fit(View/blank(6, 3), 6, 3))!;
                let known = Session/size(s)!;
                let _ = print(Nat/to_str(original.w))!;
                let _ = print("/")!;
                let _ = print(Nat/to_str(now.w))!;
                let _ = print("/")!;
                let _ = print(Nat/to_str(known.w))!;
                Io/Try/pure(())))!;
            Io/pure(());
        program()
    "#,
        host,
    )
    .expect("threaded frames and dimensions");
    let output = String::from_utf8_lossy(&io.output()).into_owned();
    assert_eq!(output.matches("\x1b[2J").count(), 2, "{output:?}");
    assert!(output.contains("4/6/6"), "{output:?}");
    assert_eq!(io.raw_modes(), vec![true, false]);
}

#[test]
fn resize_events_update_the_drawing_session_before_rendering() {
    let (host, io) = MockHost::builder()
        .tty_sizes([(4, 2), (6, 3), (8, 4)])
        .mono((0..40).map(|second| (second, 0)))
        .build();
    run_text(
        r#"
        use /std/{Nat, Tui, Io, print}
        use /std/Tui/{View, Directive}
        let app: Tui(Nat, Nat) = Tui {
            init = (0, Directive/none()),
            update(model, event) => match event
                | input(resize(size)) => match size.w == 8
                    | true => (model + 1, Directive/quit())
                    | false => (model + 1, Directive/none())
                    end
                | _ => (model, Directive/none())
                end,
            view(model) => (w, h) => View/fit(View/blank(w, h), w, h),
        };
        let program() -> Io({}) =>
            let result = Io/Try/run(Tui/main(app))!;
            print(match result | success(n) => Nat/to_str(n) | failure(_) => "failed" end);
        program()
    "#,
        host,
    )
    .expect("resize event loop");
    let output = String::from_utf8_lossy(&io.output()).into_owned();
    assert_eq!(output.matches("\x1b[2J").count(), 2, "{output:?}");
    assert!(output.ends_with("\x1b[?1049l2"), "{output:?}");
    assert_eq!(io.raw_modes(), vec![true, false]);
}

// A program that never quits by itself, so what ends its run is its terminal: a failure is printed by its name, and a run that ended any other way prints that it did.
const IDLE_PROGRAM: &str = r#"
    use /std/{Nat, Show, Tui, Io, print}
    use /std/Tui/{View, Directive}
    let app: Tui(Nat, Nat) = Tui {
        init = (0, Directive/none()),
        update(model, event) => (model, Directive/none()),
        view(model) => (w, h) => View/fit(View/blank(w, h), w, h),
    };
    let program() -> Io({}) =>
        let result = Io/Try/run(Tui/main(app))!;
        print(match result | success(_) => "quit" | failure(e) => Show/show(e) end);
    program()
    "#;

// A read of the terminal that fails ends the run with the read's error, the bracket undone on the way out: a program whose terminal has failed does not run on without input and without a reason.
#[test]
fn a_failed_read_ends_the_run_with_its_error() {
    let (host, io) = MockHost::builder().tty_size(4, 2).build();
    let failing = Lying::new(
        host,
        HostOp::HandleRead,
        Answered::Now(Err::<Option<Box<[u8]>>, Failure>(Failure::PermissionDenied)),
    );
    run_text(IDLE_PROGRAM, failing).expect("the run ends");
    let output = String::from_utf8_lossy(&io.output()).into_owned();
    assert!(
        output.ends_with("\x1b[?1049lpermission denied"),
        "{output:?}"
    );
    assert_eq!(io.raw_modes(), vec![true, false]);
}

// The size is asked once where the session opens and again at each tick, and the tick's query failing ends the run as a failed read does. Standard input has ended by then, which ends the reading alone.
#[test]
fn a_failed_size_query_ends_the_run_with_its_error() {
    let (host, io) = MockHost::builder()
        .tty_size(4, 2)
        .mono((0..40).map(|second| (second, 0)))
        .build();
    let failing = Lying::after(
        host,
        HostOp::TtySize,
        1,
        Err::<TtySize, Failure>(Failure::PermissionDenied),
    );
    run_text(IDLE_PROGRAM, failing).expect("the run ends");
    let output = String::from_utf8_lossy(&io.output()).into_owned();
    assert!(
        output.ends_with("\x1b[?1049lpermission denied"),
        "{output:?}"
    );
    assert_eq!(io.raw_modes(), vec![true, false]);
}

// The end of standard input is no failure: the reading stops and the program runs on, here until the answer of its own directive, which arrives after the input has ended, has it quit.
#[test]
fn a_program_outlives_the_end_of_its_input() {
    let (host, io) = MockHost::builder()
        .tty_size(4, 2)
        .mono((0..40).map(|second| (second, 0)))
        .build();
    run_text(
        r#"
        use /std/{Nat, Tui, Io, print}
        use /std/time/{Duration}
        use /std/Tui/{View, Directive}
        let later() -> Io(Nat) =>
            let _ = Io/sleep(Duration/of_millis(300))!;
            Io/pure(7);
        let app: Tui(Nat, Nat) = Tui {
            init = (0, Directive/perform(later())),
            update(model, event) => match event
                | custom(n) => (n, Directive/quit())
                | _ => (model, Directive/none())
                end,
            view(model) => (w, h) => View/fit(View/blank(w, h), w, h),
        };
        let program() -> Io({}) =>
            let result = Io/Try/run(Tui/main(app))!;
            print(match result | success(n) => Nat/to_str(n) | failure(_) => "failed" end);
        program()
    "#,
        host,
    )
    .expect("the run ends");
    let output = String::from_utf8_lossy(&io.output()).into_owned();
    assert!(output.ends_with("\x1b[?1049l7"), "{output:?}");
    assert_eq!(io.raw_modes(), vec![true, false]);
}

// Saving and quitting in one update: the quit waits for the save its update asked for, which runs to its end before the program does.
#[test]
fn a_quit_waits_for_the_work_its_update_asked_for() {
    let (host, io) = MockHost::builder()
        .tty_size(4, 2)
        .stdin_chunks(vec![SYNCHRONIZED.to_vec(), b"q".to_vec()])
        .build();
    run_text(
        r#"
        use /std/{Nat, Tui, Io, print}
        use /std/Tui/{View, Directive}
        let save() -> Io(Nat) =>
            let _ = print("saved")!;
            Io/pure(1);
        let app: Tui(Nat, Nat) = Tui {
            init = (0, Directive/none()),
            update(model, event) => match event
                | input(key(_)) => (model, Directive/batch([Directive/perform(save()), Directive/quit()]))
                | _ => (model, Directive/none())
                end,
            view(model) => (w, h) => View/fit(View/blank(w, h), w, h),
        };
        let program() -> Io({}) =>
            let result = Io/Try/run(Tui/main(app))!;
            print(match result | success(_) => "/quit" | failure(_) => "/failed" end);
        program()
    "#,
        host,
    )
    .expect("the run ends");
    let output = String::from_utf8_lossy(&io.output()).into_owned();
    assert!(output.contains("saved"), "{output:?}");
    assert!(output.ends_with("\x1b[?1049l/quit"), "{output:?}");
}

// The work a directive asks for uses what the program holds open around the loop: it writes to a file of the scope the loop runs in.
#[test]
fn a_directive_s_work_writes_to_a_file_open_around_the_loop() {
    let (host, io) = MockHost::builder().tty_size(4, 2).build();
    run_text(
        r#"
        use /std/{File, Path, Str, Nat, Tui, Io}
        use /std/Tui/{View, Directive}
        use /std/ops/{Monad}
        let program() -> Io/Try(Io/Error, Nat) =>
            Io/Try/scope((s) =>
                let log = File/open(s, Path/of_str("log.txt"), File/Mode/write())!;
                let save() -> Io(Nat) =>
                    let _ = Io/Try/run(Io/write(log, Str/to_bytes("saved")))!;
                    Monad/pure(1);
                let app: Tui(Nat, Nat) = Tui {
                    init = (0, Directive/batch([Directive/perform(save()), Directive/quit()])),
                    update(model, _) => (model, Directive/none()),
                    view(_) => (w, h) => View/fit(View/blank(w, h), w, h),
                };
                Tui/main(app));
        Io/bind(Io/Try/run(program()), (_) => Io/pure(()))
    "#,
        host,
    )
    .expect("the run ends");
    assert_eq!(io.file(b"log.txt"), Some(b"saved".to_vec()));
}

// A draw whose write fails ends the run with the write's error, the terminal given back on the way out.
#[test]
fn a_failed_draw_ends_the_run_with_its_error() {
    let (host, io) = MockHost::builder().tty_size(4, 2).build();
    // The session's questions and its set-up are the first two writes; the first frame is the third.
    let failing = Lying::after(
        host,
        HostOp::HandleWrite,
        2,
        Answered::Now(Err::<(), Failure>(Failure::PermissionDenied)),
    );
    run_text(IDLE_PROGRAM, failing).expect("the run ends");
    let output = String::from_utf8_lossy(&io.output()).into_owned();
    assert!(
        output.ends_with("\x1b[?1049lpermission denied"),
        "{output:?}"
    );
    assert_eq!(io.raw_modes(), vec![true, false]);
}

// A release gives the terminal back around its action — the modes undone and raw mode off while the action runs — and takes it again after, set up as before; its answer reaches `update`.
#[test]
fn a_release_gives_the_terminal_back_around_its_action() {
    let (host, io) = MockHost::builder()
        .tty_size(4, 2)
        .stdin_chunks(vec![SYNCHRONIZED.to_vec(), b"r".to_vec(), b"q".to_vec()])
        .build();
    run_text(
        r#"
        use /std/{Nat, Tui, Io, print}
        use /std/Tui/{View, Directive}
        let outside() -> Io(Nat) =>
            let _ = print("outside")!;
            Io/pure(5);
        let app: Tui(Nat, Nat) = Tui {
            init = (0, Directive/none()),
            update(model, event) => match event
                | input(key(k)) => match k.code
                    | char(c) => match c == 'r'
                        | true => (model, Directive/release(outside()))
                        | false => (model, Directive/quit())
                        end
                    | _ => (model, Directive/none())
                    end
                | custom(n) => (model + n, Directive/none())
                | _ => (model, Directive/none())
                end,
            view(model) => (w, h) => View/fit(View/blank(w, h), w, h),
        };
        let program() -> Io({}) =>
            let result = Io/Try/run(Tui/main(app))!;
            print(match result | success(n) => Nat/to_str(n) | failure(_) => "failed" end);
        program()
    "#,
        host,
    )
    .expect("the run ends");
    let output = String::from_utf8_lossy(&io.output()).into_owned();
    let outside = output.find("outside").expect("the action ran");
    let given = output[..outside]
        .rfind("\x1b[?1049l")
        .expect("the terminal was given back first");
    let taken = output[outside..]
        .find(&format!("{SCREEN}\x1b[?25l"))
        .expect("and taken again after");
    assert!(given < outside && taken > 0, "{output:?}");
    // Once where the session opened and once where the terminal was taken again.
    assert_eq!(output.matches(SCREEN).count(), 2, "{output:?}");
    assert!(output.ends_with("\x1b[?1049l5"), "{output:?}");
    assert_eq!(io.raw_modes(), vec![true, false, true, false]);
}

// A borrowing cut where its action waits leaves the session as one whose action answered does, the control: the terminal is given back and taken again, set up as it was, and the draw after it is whole, though the view is the one drawn before.
#[test]
fn a_release_cut_where_its_action_waits_takes_the_terminal_again() {
    let borrowed = |action: &str| {
        let (host, io) = MockHost::builder()
            .tty_size(4, 2)
            .stdin_chunks(vec![SYNCHRONIZED])
            .build();
        let program = fill!(
            r#"
        use /std/{Io, Show, print}
        use /std/time/{Duration}
        use /std/Tui/{Session, Style, View}
        let session(scope: Io/Scope) -> Io/Try(Io/Error, {}) =>
            let s = Session/open(scope)!;
            let view = View/fit(View/text(Style/plain, "ab"), 4, 2);
            let () = Session/draw(s, view)!;
            let _ = Io/timeout(Duration/of_secs(1), Io/Try/run(Session/release(s, ${action})))!;
            Session/draw(s, view);
        let program() -> Io({}) =>
            match Io/Try/run(Io/Try/scope(session))!
            | success(()) => Io/pure(())
            | failure(e) => print(Show/show(e))
            end;
        program()
        "#,
            action
        );
        run_text(&program, host).expect("the run ends");

        (
            String::from_utf8_lossy(&io.output()).into_owned(),
            io.raw_modes(),
        )
    };
    let (output, raw_modes) = borrowed("Io/pure(())");

    assert_eq!(raw_modes, vec![true, false, true, false]);
    assert_eq!(output.matches(SCREEN).count(), 2, "{output:?}");
    assert_eq!(output.matches("ab").count(), 2, "{output:?}");
    assert_eq!(borrowed("Io/never(@{})"), (output, raw_modes));
}

// A directive may release more actions than the loop's queue of answers holds: the loop runs each itself, and their answers reach `update` in their order, past the queue, so the run ends on the last.
#[test]
fn every_answer_of_three_hundred_released_actions_reaches_update_in_order() {
    let (host, io) = MockHost::builder()
        .tty_size(4, 2)
        .stdin_chunks(vec![SYNCHRONIZED.to_vec()])
        .build();
    run_text(
        r#"
        use /std/{Nat, List, Tui, Io, print}
        use /std/Tui/{View, Directive}
        let count: Nat = 300;
        let app: Tui(Nat, Nat) = Tui {
            init = (0, Directive/batch(List/map(List/range(0, count), (i) => Directive/release(Io/pure(i))))),
            update(model, event) => match event
                | custom(n) => match n == model
                    | true => (model + 1, match model + 1 == count | true => Directive/quit() | false => Directive/none() end)
                    | false => (model, Directive/quit())
                    end
                | _ => (model, Directive/none())
                end,
            view(model) => (w, h) => View/fit(View/blank(w, h), w, h),
        };
        let program() -> Io({}) =>
            let result = Io/Try/run(Tui/main(app))!;
            print(match result | success(n) => Nat/to_str(n) | failure(_) => "failed" end);
        program()
    "#,
        host,
    )
    .expect("the run ends");
    let output = String::from_utf8_lossy(&io.output()).into_owned();
    assert!(output.ends_with("\x1b[?1049l300"), "{output:?}");
}

// A terminal that reports its size in band is never asked it: the report is an input, and the run ends on it with no clock to tick.
#[test]
fn a_size_the_terminal_reports_reaches_update_as_an_input() {
    let (host, io) = MockHost::builder()
        .tty_size(4, 2)
        .stdin_chunks(vec![
            b"\x1b[?2048;2$y\x1b[?62c".to_vec(),
            b"\x1b[48;3;8;0;0t".to_vec(),
        ])
        .build();
    run_text(
        r#"
        use /std/{Nat, Tui, Io, print}
        use /std/Tui/{View, Directive}
        let app: Tui(Nat, Nat) = Tui {
            init = (0, Directive/none()),
            update(model, event) => match event
                | input(resize(size)) => (size.w, Directive/quit())
                | _ => (model, Directive/none())
                end,
            view(model) => (w, h) => View/fit(View/blank(w, h), w, h),
        };
        let program() -> Io({}) =>
            let result = Io/Try/run(Tui/main(app))!;
            print(match result | success(n) => Nat/to_str(n) | failure(_) => "failed" end);
        program()
    "#,
        host,
    )
    .expect("the run ends");
    let output = String::from_utf8_lossy(&io.output()).into_owned();
    assert!(output.contains("\x1b[?2048h"), "{output:?}");
    assert!(output.ends_with("\x1b[?1049l8"), "{output:?}");
}

// A whole program of the widgets: a field that filters a listing, each in a bordered pane under `Pane/rows`, the keys going to whichever the focus holds. It types a letter, sits through a resize, moves the focus to the listing and down it, and saves the selection and quits in one update.
const PICKER_PROGRAM: &str = r#"
    use /std/{Nat, Str, List, Option, Tui, Io, print}
    use /std/ops/{Eql}
    use /std/Tui/{Style, View, Pane, Key, Input, Event, Directive, Listing, Field, Focus}

    induct Part: Type
    | filter()
    | items()
    end

    satisfy Eql(Part) {
        ..
    }

    struct Model: Type {
        field: Field,
        listing: Listing(Str),
        focus: Focus(Part),
    }

    let fruit: List(Str) = ["apple", "banana", "blueberry", "cherry"];

    let matching(f: Field) -> Listing(Str) =>
        Listing/new(List/filter(fruit, (s: Str) => Str/starts_with(s, f.text)));

    let save(chosen: Option(Str)) -> Io(Nat) =>
        let _ = print(Str/concat("saved ", Option/unwrap_or(chosen, "nothing")))!;
        Io/pure(0);

    let reacted(m: Model, k: Key) -> {Model, Directive(Nat)} =>
        match
        | k.code == Key/Code/tab() => (Model { ..m, focus = Focus/handle(m.focus, k) }, Directive/none())
        | k.ctrl && k.code == Key/Code/char('s') =>
            (m, Directive/batch([Directive/perform(save(Listing/selected(m.listing))), Directive/quit()]))
        | Focus/holds(m.focus, Part/filter()) =>
            let field = Field/handle(m.field, k);
            (Model { ..m, field = field, listing = matching(field) }, Directive/none())
        | _ => (Model { ..m, listing = Listing/handle(m.listing, k, 3) }, Directive/none())
        end;

    let marked: Style = Style { ..Style/plain, reverse = true };

    let app: Tui(Model, Nat) =
        Tui {
            init = (
                Model { field = Field/empty, listing = matching(Field/empty), focus = Focus/new(Part/filter(), [Part/items()]) },
                Directive/none()),
            update(model, event) =>
                match event
                | input(key(k)) => reacted(model, k)
                | _ => (model, Directive/none())
                end,
            view(model) =>
                Pane/rows([
                    (Pane/Constraint/length(3), Pane/border(Style/plain, "find", Field/view(model.field, Style/plain))),
                    (Pane/Constraint/fill(1), Pane/border(Style/plain, "fruit", Listing/view(model.listing, (s: Str) => s, Style/plain, marked)))]),
        };

    let program() -> Io({}) =>
        let result = Io/Try/run(Tui/main(app))!;
        print(match result | success(m) => Str/concat(" with ", m.field.text) | failure(_) => " failed" end);
    program()
    "#;

// The program's frames, its cursor and its answer: the first frame whole and the resize's whole again, the terminal's cursor in the field past the letter typed, the save run with the selection the keys moved to, and the field's text answered.
#[test]
fn a_whole_program_of_widgets_runs_against_the_scripted_terminal() {
    let (host, io) = MockHost::builder()
        .tty_sizes([(20, 10), (24, 10)])
        .stdin_chunks(vec![SYNCHRONIZED.to_vec(), b"b".to_vec()])
        .stdin_pause()
        .stdin_chunks(vec![b"\t".to_vec(), b"\x1b[B".to_vec(), b"\x13".to_vec()])
        .mono(
            (0..1_000i64)
                .map(|millis| (millis / 1_000, (millis % 1_000 * 1_000_000).unsigned_abs())),
        )
        .build();
    run_text(PICKER_PROGRAM, host).expect("the run ends");
    let output = String::from_utf8_lossy(&io.output()).into_owned();
    assert_eq!(output.matches("\x1b[2J").count(), 2, "{output:?}");
    assert!(output.contains("┌\x1b[1;2Hfind"), "{output:?}");
    assert!(output.contains("\x1b[2;3H\x1b[?25h"), "{output:?}");
    assert!(output.contains("saved blueberry"), "{output:?}");
    assert!(output.ends_with("\x1b[?1049l with b"), "{output:?}");
    assert_eq!(io.raw_modes(), vec![true, false]);
}
