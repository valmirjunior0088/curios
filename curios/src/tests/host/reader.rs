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
        use /std/{Str, Bytes, Option, Result, Show, Try, Io, print, Proc}
        let text(b: Bytes) -> Str => Result/unwrap_or(Str/try_of_bytes(b), "?");
        let line(found: Option(Bytes)) -> Str =>
            match found | some(b) => text(b) | none() => "<end>" end;
        let reads(input: Io/Reader(Proc/Input)) -> Try(Io, Io/Error, Str) =>
            let a = Io/Reader/line(input)!;
            let b = Io/Reader/line(input)!;
            let c = Io/Reader/until(input, ',')!;
            let d = Io/Reader/exactly(input, 2)!;
            let e = Io/Reader/line(input)!;
            let f = Io/Reader/rest(input)!;
            let g = Io/Reader/line(input)!;
            Try/pure(
                Str/join(
                    [line(a), line(b), text(c.bytes), text(d.bytes), line(e), text(f), line(g)],
                    "|"));
        let said(outcome: Result(Io/Error, Str)) -> Io({}) =>
            match outcome | success(read) => print(read) | failure(why) => print(Show/show(why)) end;
        let main() -> Io({}) =>
            ${tail};
        main()
        "#,
        tail
    )
}

/// A stream of a program's own, whose chunks are what the program sends on its channel: a read of it waits until the program sends more, and ends once the channel is finished.
const WIRE: &str = r#"
    use /std/{Str, Bytes, Bool, Option, Result, Show, Try, Io, print, Channel}
    use /std/time/{Duration}
    use /std/ops/{Monad}
    struct Wire: Type { Channel(Bytes) }
    let next(w: Wire) -> Try(Io, Io/Error, Io/Chunk) =>
        let got = Channel/take(w.0)!;
        match got
        | none() => Try/pure(Io/Chunk/ended())
        | some(bytes) =>
            match Bool/holds(0 < Bytes/length(bytes))
            | some(held) => Try/pure(Io/Chunk/bytes(bytes, @held))
            | none() => next(w)
            end
        end;
    satisfy Io/Read(Wire) {
        On(A) => Io(A),
        read(w, n) => next(w),
    }
    let text(b: Bytes) -> Str => Result/unwrap_or(Str/try_of_bytes(b), "?");
    let line(read: Result(Io/Error, Option(Bytes))) -> Str =>
        match read
        | success(some(b)) => text(b)
        | success(none()) => "<end>"
        | failure(why) => Show/show(why)
        end;
"#;

/// The reads answer alike however their input is cut in two: a line ends at its newline whichever chunk holds it, a carriage return before the newline goes with it, and each read begins where the one before it stopped.
#[test]
fn the_named_reads_answer_alike_over_every_cut_of_their_input() {
    let input: &[u8] = b"ab\ncd\r\nef,ghi\nrest";
    let source = reads(
        "let input = Io/Reader/new(/std/Proc/stdin)!;
         let outcome = Try/run(reads(input))!;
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

/// A read a deadline abandons has put back what it took: the reader holds the bytes that had arrived, and the read after it answers the whole line. The clock climbs a second a reading, so the two-second deadline passes while the stream is quiet.
#[test]
fn a_line_a_deadline_abandons_is_read_whole_by_the_next_read() {
    let source = fill!(
        r#"${WIRE}
        let program() -> Io({}) =>
            let sent = Channel/new(@Bytes, 4)!;
            let input = Io/Reader/new(Wire { sent })!;
            let _ = Channel/try_push(sent, Str/to_bytes("ab"))!;
            let hurried = Io/timeout(Duration/of_secs(2), Try/run(Io/Reader/line(input)))!;
            let _ = print(match hurried | some(read) => line(read) | none() => "<deadline>" end)!;
            let held = Io/Reader/held(input)!;
            let _ = print(Str/concat("|", text(held)))!;
            let _ = Channel/try_push(sent, Str/to_bytes("cd\nef"))!;
            let patient = Try/run(Io/Reader/line(input))!;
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
        let program() -> Io({}) =>
            let sent = Channel/new(@Bytes, 4)!;
            let input = Io/Reader/new(Wire { sent })!;
            let _ = Channel/try_push(sent, Str/to_bytes("ab\ncd\n"))!;
            let hurried = Io/timeout(Duration/zero, Try/run(Io/Reader/line(input)))!;
            let _ = print(match hurried | some(read) => line(read) | none() => "<deadline>" end)!;
            let patient = Try/run(Io/Reader/line(input))!;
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
        use /std/{Str, Bytes, Option, Result, Show, Try, Io, print, Proc}
        let text(b: Bytes) -> Str => Result/unwrap_or(Str/try_of_bytes(b), "?");
        let entry() -> /std/Io({}) =>
            let input = Io/Reader/within(Proc/stdin, 4)!;
            let refused = Try/run(Io/Reader/line(input))!;
            let _ = print(match refused | success(_) => "read" | failure(why) => Show/show(why) end)!;
            let held = Io/Reader/held(input)!;
            let _ = print(Str/concat("|", text(held)))!;
            let two = Try/run(Io/Reader/exactly(input, 2))!;
            print(
                match two
                | success(found) => Str/concat("|", text(found.bytes))
                | failure(why) => Show/show(why)
                end);
        entry()
    "#;
    let (system, io) = MockHost::builder().stdin_chunks(vec!["abcdef"]).build();

    run_text(source, system).expect("the reads run");
    assert_eq!(String::from_utf8_lossy(&io.output()), "too_long|abcdef|ab");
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
            let reading(input: Io/Reader(Wire)) -> Io({}) =>
                let read = Try/run(Io/Reader/line(input))!;
                print(Str/flatten(["<", line(read), ">"]));
            let both_read(s: Io/Scope) -> Io/Within(s, {}) =>
                let sent = Channel/new(@Bytes, 4)!;
                let input = Io/Reader/new(Wire { sent })!;
                let _ = Channel/try_push(sent, Str/to_bytes("${before}"))!;
                let first = Io/Scope/spawn(s, reading(input))!;
                let second = Io/Scope/spawn(s, reading(input))!;
                let _ = Io/yield()!;
                let _ = Io/yield()!;
                let _ = Channel/try_push(sent, Str/to_bytes("${arrival}"))!;
                let _ = Io/Scope/Task/join(first)!;
                let _ = Io/Scope/Task/join(second)!;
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
        let led(_: {}, held: Bytes) -> Io/Reader/Step({}, {}, Bytes) =>
            match held
            | 0x[] => Io/Reader/Step/more((), held)
            | 0x[first, ..rest] =>
                match first == 'b'
                | true => Io/Reader/Step/took(0x[first], rest)
                | false => Io/Reader/Step/more((), held)
                end
            end;
        let reading(input: Io/Reader(Wire)) -> Io({}) =>
            let read = Try/run(Io/Reader/take(input, led, ()))!;
            print(match read | success(found) => text(found) | failure(_) => "unread" end);
        let one_cut(input: Io/Reader(Wire)) -> Io({}) =>
            let _ = Try/run(Io/Reader/exactly(input, 1))!;
            Io/pure(());
        let both_read(s: Io/Scope) -> Io/Within(s, {}) =>
            let sent = Channel/new(@Bytes, 4)!;
            let input = Io/Reader/new(Wire { sent })!;
            let _ = Channel/try_push(sent, Str/to_bytes("ab"))!;
            let waiting = Io/Scope/spawn(s, reading(input))!;
            let _ = Io/yield()!;
            let _ = Io/yield()!;
            let _ = one_cut(input)!;
            let _ = Io/Scope/Task/join(waiting)!;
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
        use /std/{Str, Option, Result, Show, Try, Io, print, Proc}
        let said(read: Result(Io/Error, Option(Str))) -> Str =>
            match read
            | success(some(text)) => text
            | success(none()) => "<end>"
            | failure(why) => Show/show(why)
            end;
        let entry() -> /std/Io({}) =>
            let input = Io/Reader/new(Proc/stdin)!;
            let a = Try/run(Io/Reader/line_text(input))!;
            let b = Try/run(Io/Reader/line_text(input))!;
            let c = Try/run(Io/Reader/line_text(input))!;
            let d = Try/run(Io/Reader/line_text(input))!;
            print(Str/join([said(a), said(b), said(c), said(d)], "|"));
        entry()
        "#,
        system,
    )
    .expect("the program runs");

    assert_eq!(
        String::from_utf8_lossy(&io.output()),
        "h\u{e9}llo|not_text(2)|last|<end>"
    );
}
