//! A stream's reader: its named reads over every way an input may arrive, a read a deadline abandons, a refusal past the bound, and one reader read by two branches.

use {
    crate::test_support::*,
    curios_common::fill,
    curios_native::{ForeignBindings, test_support::*},
};

/// Two lines, the bytes before a comma, two bytes, a line, what is left, and a line of a stream that has ended, read in that order through one reader and joined by bars, and then `tail`.
fn reads(tail: &str) -> String {
    fill!(
        r#"
        use /std/{Str, Bytes, Option, Result, Show, Io, print, Proc}
        def text(b: Bytes) -> Str => Result/unwrap_or(Str/try_of_bytes(b), "?");
        def line(found: Option(Bytes)) -> Str =>
            match found | some(b) => text(b) | none() => "<end>" end;
        def reads(input: Io/Reader(Proc/Input)) -> Io/Try(Io/Error, Str) =>
            let a = Io/Reader/line(input)!;
            let b = Io/Reader/line(input)!;
            let c = Io/Reader/until(input, ',')!;
            let d = Io/Reader/exactly(input, 2)!;
            let e = Io/Reader/line(input)!;
            let f = Io/Reader/rest(input)!;
            let g = Io/Reader/line(input)!;
            Io/Try/pure(
                Str/join(
                    [line(a), line(b), text(c.bytes), text(d.bytes), line(e), text(f), line(g)],
                    "|"));
        def said(outcome: Result(Io/Error, Str)) -> Io({}) =>
            match outcome | success(read) => print(read) | failure(why) => print(Show/show(why)) end;
        def main() -> Io({}) =>
            ${tail};
        main()
        "#,
        tail
    )
}

/// A stream of a program's own, whose chunks are what the program sends on its channel: a read of it waits until the program sends more, and ends once the channel is finished.
const WIRE: &str = r#"
    use /std/{Str, Bytes, Bool, Option, Result, Show, Io, print, Channel}
    use /std/time/{Duration}
    use /std/ops/{Monad}
    struct Wire: Type { Channel(Bytes) }
    def next(w: Wire) -> Io/Try(Io/Error, Io/Chunk) =>
        let got = Channel/take(w.0)!;
        match got
        | none() => Io/Try/pure(Io/Chunk/ended())
        | some(bytes) =>
            match Bool/holds(0 < Bytes/length(bytes))
            | some(held) => Io/Try/pure(Io/Chunk/bytes(bytes, @held))
            | none() => next(w)
            end
        end;
    satisfy Io/Read(Wire) {
        read(w, n) => next(w),
    }
    def text(b: Bytes) -> Str => Result/unwrap_or(Str/try_of_bytes(b), "?");
    def line(read: Result(Io/Error, Option(Bytes))) -> Str =>
        match read
        | success(some(b)) => text(b)
        | success(none()) => "<end>"
        | failure(why) => Show/show(why)
        end;
"#;

/// A stream of a program's own that fails where the program says: a read of it takes the next of what was sent on its channel, bytes or a failure, and it ends once the channel is finished.
const BROKEN: &str = r#"
    struct Broken: Type { Channel(Result(Io/Error, Bytes)) }
    def after(b: Broken) -> Io/Try(Io/Error, Io/Chunk) =>
        let got = Channel/take(b.0)!;
        match got
        | none() => Io/Try/pure(Io/Chunk/ended())
        | some(failure(why)) => Io/Try/raise(why)
        | some(success(bytes)) =>
            match Bool/holds(0 < Bytes/length(bytes))
            | some(held) => Io/Try/pure(Io/Chunk/bytes(bytes, @held))
            | none() => after(b)
            end
        end;
    satisfy Io/Read(Broken) {
        read(b, n) => after(b),
    }
"#;

/// The failure a test sends on the channel of a `Broken`.
const FAULT: &str =
    "let _ = Channel/try_push(sent, Result/failure(Io/Error/of(Io/Error/other(247))))!;";

/// What a stream sends on after a failure, or without one.
const MORE: &str = r#"let _ = Channel/try_push(sent, Result/success(Str/to_bytes("tial\n")))!;"#;

/// A failure with bytes right behind it, sent in one step.
const FAULT_THEN_MORE: &str = r#"let _ = Channel/try_push(sent, Result/failure(Io/Error/of(Io/Error/other(247))))!;
                    let _ = Channel/try_push(sent, Result/success(Str/to_bytes("tial\n")))!;"#;

/// The reads answer alike however their input is cut in two: a line ends at its newline whichever chunk holds it, a carriage return before the newline goes with it, and each read begins where the one before it stopped.
#[test]
fn the_named_reads_answer_alike_over_every_cut_of_their_input() {
    let input: &[u8] = b"ab\ncd\r\nef,ghi\nrest";
    let source = reads(
        "let input = Io/Reader/new(/std/Proc/stdin)!;
         let outcome = Io/Try/run(reads(input))!;
         said(outcome)",
    );

    let program = compile(&source).expect("the reads compile");

    for cut in 0..=input.len() {
        let chunks = [&input[..cut], &input[cut..]]
            .into_iter()
            .filter(|chunk| !chunk.is_empty())
            .collect::<Vec<_>>();
        let (system, io) = MockHost::builder().stdin_chunks(chunks).build();

        program
            .run(system, ForeignBindings::empty())
            .expect("the reads run");
        assert_eq!(
            String::from_utf8_lossy(&io.output()),
            "ab|cd|ef|gh|i|rest|<end>",
            "cut at {cut}"
        );
    }
}

/// A read a deadline abandons has taken nothing: the reader holds the bytes that had arrived, and the read after it answers the whole line. The clock climbs a second a reading, so the two-second deadline passes while the stream is quiet.
#[test]
fn a_line_a_deadline_abandons_is_read_whole_by_the_next_read() {
    let source = fill!(
        r#"${WIRE}
        def program() -> Io({}) =>
            let sent = Channel/new(@Bytes, 4)!;
            let input = Io/Reader/new(Wire { sent })!;
            let _ = Channel/try_push(sent, Str/to_bytes("ab"))!;
            let hurried = Io/timeout(Duration/of_secs(2), Io/Try/run(Io/Reader/line(input)))!;
            let _ = print(match hurried | some(read) => line(read) | none() => "<deadline>" end)!;
            let held = Io/Reader/held(input)!;
            let _ = print(Str/concat("|", text(held)))!;
            let _ = Channel/try_push(sent, Str/to_bytes("cd\nef"))!;
            let patient = Io/Try/run(Io/Reader/line(input))!;
            print(Str/concat("|", line(patient)));
        program()
        "#,
        WIRE
    );
    let (system, io) = MockHost::builder()
        .mono((0..40i64).map(|second| (second, 0)))
        .build();

    run_text(&source, system).expect("the reads run");
    assert_eq!(String::from_utf8_lossy(&io.output()), "<deadline>|ab|abcd");
}

/// A read a deadline finds already answered gives its line: the bytes are held, so the read never waits, and the line it took is neither dropped nor read twice.
#[test]
fn a_line_read_past_its_deadline_without_waiting_is_answered() {
    let source = fill!(
        r#"${WIRE}
        def program() -> Io({}) =>
            let sent = Channel/new(@Bytes, 4)!;
            let input = Io/Reader/new(Wire { sent })!;
            let _ = Channel/try_push(sent, Str/to_bytes("ab\ncd\n"))!;
            let hurried = Io/timeout(Duration/zero, Io/Try/run(Io/Reader/line(input)))!;
            let _ = print(match hurried | some(read) => line(read) | none() => "<deadline>" end)!;
            let patient = Io/Try/run(Io/Reader/line(input))!;
            print(Str/concat("|", line(patient)));
        program()
        "#,
        WIRE
    );
    let (system, io) = MockHost::builder()
        .mono((0..40i64).map(|second| (second, 0)))
        .build();

    run_text(&source, system).expect("the reads run");
    assert_eq!(String::from_utf8_lossy(&io.output()), "ab|cd");
}

/// A line past its reader's bound is `too_long`, and the bytes stay held: a read that fits the bound takes them.
#[test]
fn a_refusal_past_the_bound_leaves_the_bytes_held() {
    let source = r#"
        use /std/{Str, Bytes, Option, Result, Show, Io, print, Proc}
        def text(b: Bytes) -> Str => Result/unwrap_or(Str/try_of_bytes(b), "?");
        def entry() -> /std/Io({}) =>
            let input = Io/Reader/within(Proc/stdin, 4)!;
            let refused = Io/Try/run(Io/Reader/line(input))!;
            let _ = print(match refused | success(_) => "read" | failure(why) => Show/show(why) end)!;
            let held = Io/Reader/held(input)!;
            let _ = print(Str/concat("|", text(held)))!;
            let two = Io/Try/run(Io/Reader/exactly(input, 2))!;
            print(
                match two
                | success(found) => Str/concat("|", text(found.bytes))
                | failure(why) => Show/show(why)
                end);
        entry()
    "#;
    let (system, io) = MockHost::builder().stdin_chunks(vec!["abcdef"]).build();

    run_text(source, system).expect("the reads run");
    assert_eq!(
        String::from_utf8_lossy(&io.output()),
        "it is longer than the limit|abcdef|ab"
    );
}

/// Everything a stream yields is read whole through a reader without a bound, however much it is, where one made with the bound of `new` refuses it.
#[test]
fn everything_past_the_usual_bound_is_read_by_a_reader_without_one() {
    let chunk = "a".repeat(700_000);
    for (reader, expected) in [
        ("Io/Reader/unbounded", "1400000"),
        ("Io/Reader/new", "it is longer than the limit"),
    ] {
        let source = fill!(
            r#"
            use /std/{Bytes, Nat, Show, Io, print, Proc}
            def entry() -> /std/Io({}) =>
                let input = ${reader}(Proc/stdin)!;
                match Io/Try/run(Io/Reader/rest(input))!
                | success(all) => print(Nat/to_str(Bytes/length(all)))
                | failure(why) => print(Show/show(why))
                end;
            entry()
            "#,
            reader
        );
        let (system, io) = MockHost::builder()
            .stdin_chunks(vec![chunk.as_str(), chunk.as_str()])
            .build();

        run_text(&source, system).expect("the read runs");
        assert_eq!(String::from_utf8_lossy(&io.output()), expected, "{reader}");
    }
}

/// Two branches that read one reader each get a whole line, though one arrival held both and nothing follows it: the branch that takes the arrival cuts its line and leaves the other's held, which wakes the other. In the first row both have searched six bytes for a newline by then, and the second line is searched from its start, where the search made so far would pass its newline by. The program yields twice before the arrival, so both branches wait when it comes: the scope takes them up at the first yield and starts them in the pass after it.
#[test]
fn two_branches_on_one_reader_each_get_a_whole_line() {
    for (before, arrival, expected) in [
        ("aaaaaa", r"\nb\n", ["<aaaaaa>", "<b>"]),
        ("", r"x\ny\n", ["<x>", "<y>"]),
    ] {
        let source = fill!(
            r#"${WIRE}
            def reading(input: Io/Reader(Wire)) -> Io({}) =>
                let read = Io/Try/run(Io/Reader/line(input))!;
                print(Str/flatten(["<", line(read), ">"]));
            def both_read(s: Io/Scope) -> Io({}) =>
                let sent = Channel/new(@Bytes, 4)!;
                let input = Io/Reader/new(Wire { sent })!;
                let _ = Channel/try_push(sent, Str/to_bytes("${before}"))!;
                let first = Io/spawn(s, reading(input))!;
                let second = Io/spawn(s, reading(input))!;
                let _ = Io/yield()!;
                let _ = Io/yield()!;
                let _ = Channel/try_push(sent, Str/to_bytes("${arrival}"))!;
                let _ = Io/Task/join(first)!;
                let _ = Io/Task/join(second)!;
                Monad/pure(());
            Io/scope(both_read)
            "#,
            WIRE,
            before,
            arrival
        );
        let (system, io) = MockHost::builder().build();

        run_text(&source, system).expect("the reads run");

        let output = String::from_utf8_lossy(&io.output()).into_owned();
        let mut lines = output
            .split_inclusive('>')
            .map(str::to_owned)
            .collect::<Vec<_>>();
        lines.sort();

        assert_eq!(lines, expected, "{output:?}");
    }
}

/// Bytes a piece leaves wake a branch as an arrival does: `led` wants a `b` at the front and waits while `ab` is held, and the read that takes the `a` leaves it one. The stream sends nothing after `ab`.
#[test]
fn bytes_left_by_a_piece_wake_a_branch_waiting_on_the_reader() {
    let source = fill!(
        r#"${WIRE}
        def led((): {}, held: Bytes) -> Io/Reader/Step(held, {}, {}, Bytes) =>
            match held
            | 0x['b', .._] => Io/Reader/Step/took(0x['b'], 1)
            | _ => Io/Reader/Step/more(())
            end;
        def reading(input: Io/Reader(Wire)) -> Io({}) =>
            let read = Io/Try/run(Io/Reader/take(input, led, ()))!;
            print(match read | success(found) => text(found) | failure(_) => "unread" end);
        def one_cut(input: Io/Reader(Wire)) -> Io({}) =>
            let _ = Io/Try/run(Io/Reader/exactly(input, 1))!;
            Io/pure(());
        def both_read(s: Io/Scope) -> Io({}) =>
            let sent = Channel/new(@Bytes, 4)!;
            let input = Io/Reader/new(Wire { sent })!;
            let _ = Channel/try_push(sent, Str/to_bytes("ab"))!;
            let waiting = Io/spawn(s, reading(input))!;
            let _ = Io/yield()!;
            let _ = Io/yield()!;
            let _ = one_cut(input)!;
            let _ = Io/Task/join(waiting)!;
            Monad/pure(());
        Io/scope(both_read)
        "#,
        WIRE
    );
    let (system, io) = MockHost::builder().build();

    run_text(&source, system).expect("the reads run");
    assert_eq!(String::from_utf8_lossy(&io.output()), "b");
}

/// A line read as text is the text of its bytes, `none` once the input has ended, and a refusal where the bytes are not text, with the length of their longest prefix that is: the line is taken all the same, so the read after it is of the next.
#[test]
fn a_line_is_read_as_text_or_refused_where_it_is_none() {
    let (system, io) = MockHost::builder()
        .stdin_chunks(vec![&b"h\xc3\xa9llo\nab\xff\xfecd\nlast"[..]])
        .build();
    run_text(
        r#"
        use /std/{Str, Option, Result, Show, Io, print, Proc}
        def said(read: Result(Io/Error, Option(Str))) -> Str =>
            match read
            | success(some(text)) => text
            | success(none()) => "<end>"
            | failure(why) => Show/show(why)
            end;
        def entry() -> /std/Io({}) =>
            let input = Io/Reader/new(Proc/stdin)!;
            let a = Io/Try/run(Io/Reader/line_text(input))!;
            let b = Io/Try/run(Io/Reader/line_text(input))!;
            let c = Io/Try/run(Io/Reader/line_text(input))!;
            let d = Io/Try/run(Io/Reader/line_text(input))!;
            print(Str/join([said(a), said(b), said(c), said(d)], "|"));
        entry()
        "#,
        system,
    )
    .expect("the program runs");

    assert_eq!(
        String::from_utf8_lossy(&io.output()),
        "h\u{e9}llo|it is not text from byte offset 2|last|<end>"
    );
}

/// A stream that fails and then ends hands no branch a piece cut short: each of two branches on one reader answers a whole line or the failure, whichever met it, and none joins what came before the failure to what the stream sends on after it. With no failure sent, the same bytes end in a last line, and `<end>` where nothing is left.
#[test]
fn a_failure_reaches_every_branch_on_a_reader() {
    for (arrival, fault, expected) in [
        (
            "par",
            FAULT,
            ["<the system's error 247>", "<the system's error 247>"],
        ),
        ("par", "", ["<end>", "<par>"]),
        (r"x\n", FAULT, ["<the system's error 247>", "<x>"]),
        (r"x\n", "", ["<end>", "<x>"]),
        (r"x\npar", FAULT, ["<the system's error 247>", "<x>"]),
        (r"x\npar", "", ["<par>", "<x>"]),
        (
            "par",
            FAULT_THEN_MORE,
            ["<the system's error 247>", "<the system's error 247>"],
        ),
        ("par", MORE, ["<end>", "<partial>"]),
    ] {
        let source = fill!(
            r#"${WIRE}
            ${BROKEN}
            def named(read: Result(Io/Error, Option(Bytes))) -> Str =>
                match read | success(none()) => "end" | _ => line(read) end;
            def reading(input: Io/Reader(Broken)) -> Io({}) =>
                let read = Io/Try/run(Io/Reader/line(input))!;
                print(Str/flatten(["<", named(read), ">"]));
            def program() -> Io({}) =>
                let sent = Channel/new(@Result(Io/Error, Bytes), 4)!;
                let input = Io/Reader/new(Broken { sent })!;
                let feed() -> Io({}) =>
                    let _ = Channel/try_push(sent, Result/success(Str/to_bytes("${arrival}")))!;
                    let _ = Io/yield()!;
                    let _ = Io/yield()!;
                    ${fault}
                    Channel/finish(sent);
                let _ = Io/both(Io/both(reading(input), reading(input)), feed())!;
                Io/pure(());
            program()
            "#,
            WIRE,
            BROKEN,
            arrival,
            fault
        );
        let (system, io) = MockHost::builder().build();

        run_text(&source, system).expect("the reads run");

        let output = String::from_utf8_lossy(&io.output()).into_owned();
        let mut lines = output
            .split_inclusive('>')
            .map(str::to_owned)
            .collect::<Vec<_>>();
        lines.sort();

        assert_eq!(lines, expected, "{arrival:?} {fault:?}: {output:?}");
    }
}

/// A branch woken by another's failure alone is answered the failure, and its piece is not asked again of the bytes it was asked of already: one that takes whatever has come since its first look would answer no bytes at all as an arrival. With no failure sent, each branch meets the end.
#[test]
fn a_branch_woken_by_a_failure_answers_it_and_asks_its_piece_nothing() {
    for (fault, expected) in [(FAULT, "<failed><failed>"), ("", "<end><end>")] {
        let source = fill!(
            r#"${WIRE}
            ${BROKEN}
            def arrived(come: Bool, held: Bytes) -> Io/Reader/Step(held, Bool, {}, Bytes) =>
                match come
                | false => Io/Reader/Step/more(true)
                | true => Io/Reader/Step/took(held, Bytes/length(held))
                end;
            def reading(input: Io/Reader(Broken)) -> Io({}) =>
                let read = Io/Try/run(Io/Reader/take(input, arrived, false))!;
                print(
                    match read
                    | success(b) => match Bytes/is_empty(b) | true => "<nothing>" | false => "<bytes>" end
                    | failure(ended(_)) => "<end>"
                    | failure(failed(_, _)) => "<failed>"
                    | failure(refused(_)) => "<refused>"
                    end);
            def program() -> Io({}) =>
                let sent = Channel/new(@Result(Io/Error, Bytes), 4)!;
                let input = Io/Reader/new(Broken { sent })!;
                let feed() -> Io({}) =>
                    let _ = Io/yield()!;
                    let _ = Io/yield()!;
                    ${fault}
                    Channel/finish(sent);
                let _ = Io/both(Io/both(reading(input), reading(input)), feed())!;
                Io/pure(());
            program()
            "#,
            WIRE,
            BROKEN,
            fault
        );
        let (system, io) = MockHost::builder().build();

        run_text(&source, system).expect("the reads run");
        assert_eq!(String::from_utf8_lossy(&io.output()), expected, "{fault:?}");
    }
}

/// A reader whose stream failed answers the failure again, though the stream then ends, and still cuts a piece out of the bytes it holds. With no failure sent, the held bytes are the last line.
#[test]
fn a_failure_is_answered_by_every_later_read() {
    for (fault, expected) in [
        (FAULT, "the system's error 247|the system's error 247|p"),
        ("", "par|<end>|"),
    ] {
        let source = fill!(
            r#"${WIRE}
            ${BROKEN}
            def program() -> Io({}) =>
                let sent = Channel/new(@Result(Io/Error, Bytes), 4)!;
                let input = Io/Reader/new(Broken { sent })!;
                let _ = Channel/try_push(sent, Result/success(Str/to_bytes("par")))!;
                ${fault}
                let _ = Channel/finish(sent)!;
                let a = Io/Try/run(Io/Reader/line(input))!;
                let b = Io/Try/run(Io/Reader/line(input))!;
                let c = Io/Try/run(Io/Reader/exactly(input, 1))!;
                let one = match c | success(found) => text(found.bytes) | failure(why) => Show/show(why) end;
                print(Str/join([line(a), line(b), one], "|"));
            program()
            "#,
            WIRE,
            BROKEN,
            fault
        );
        let (system, io) = MockHost::builder().build();

        run_text(&source, system).expect("the reads run");
        assert_eq!(String::from_utf8_lossy(&io.output()), expected, "{fault:?}");
    }
}

/// A stream that goes on after a failure is read on through another reader: the first keeps what came before the failure, and answers the failure still.
#[test]
fn a_stream_is_read_on_after_a_failure_through_another_reader() {
    let source = fill!(
        r#"${WIRE}
        ${BROKEN}
        def program() -> Io({}) =>
            let sent = Channel/new(@Result(Io/Error, Bytes), 4)!;
            let stream = Broken { sent };
            let input = Io/Reader/new(stream)!;
            let _ = Channel/try_push(sent, Result/success(Str/to_bytes("par")))!;
            ${FAULT}
            let _ = Channel/try_push(sent, Result/success(Str/to_bytes("tial\n")))!;
            let _ = Channel/finish(sent)!;
            let first = Io/Try/run(Io/Reader/line(input))!;
            let before = Io/Reader/held(input)!;
            let again = Io/Reader/new(stream)!;
            let after = Io/Try/run(Io/Reader/line(again))!;
            let still = Io/Try/run(Io/Reader/line(input))!;
            print(Str/join([line(first), text(before), line(after), line(still)], "|"));
        program()
        "#,
        WIRE,
        BROKEN,
        FAULT
    );
    let (system, io) = MockHost::builder().build();

    run_text(&source, system).expect("the reads run");
    assert_eq!(
        String::from_utf8_lossy(&io.output()),
        "the system's error 247|par|tial|the system's error 247"
    );
}
