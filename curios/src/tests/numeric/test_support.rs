//! Programs the numeric suites compile and run.
//!
//! The differential harness: each scalar expression runs twice — fully constant (folded at compile time) and with a runtime-zero perturbation (executed by the emitted Wasm) — and the two answers must be identical, pinning the folders and the backend to one semantics.
//!
//! The grids: operations over every pair of their operands, each answer held to `curios-num` by every way it is come to, the two checkers' evaluation among them ([`answer_alike`]).

use {
    crate::test_support::*,
    curios_common::fill,
    curios_native::{Compiled, ForeignBindings, test_support::*},
    curios_num::{Floating, Integer, Natural},
};

/// One program holding every row of a table, the row chosen by the host: its stdin line is two bytes, the first read as the runtime zero `n` (`'A' − 65`) with its `Int` twin `i`, which is what keeps every row out of the folder's reach, and the second naming the row. One compile therefore serves the whole table, and a run costs milliseconds — the reason this is a selector rather than one program per row. With `taint` false, `n` and `i` are literal zeros instead, so every row folds to a literal while the selection alone stays runtime, which is what "folded" asserts.
pub fn table(rows: &[&str], taint: bool) -> String {
    let zero = if taint {
        "Nat/sub(Byte/to_nat(Option/unwrap_or(Bytes/try_get(bytes, 0), 0)), 65)"
    } else {
        "0"
    };
    let arms = rows
        .iter()
        .enumerate()
        .map(|(index, row)| format!("| {index} => /std/print({row})"))
        .collect::<Vec<_>>()
        .join("\n        ");
    fill!(
        r#"
        use /std/{Nat, Int, Flt, Byte, Bytes, Str, Option, Io, Proc}
        def entry() -> /std/Io({}) =>
        let bytes = match Io/Try/run(Io/read(Proc/stdin, 16))!
            | success(bytes(b, @_)) => b
            | success(ended()) => 0x[]
            | failure(_) => 0x[]
            end;
        let n = ${zero};
        let i = Int/of_nat(n);
        let to_nat_or(x : Int, d : Nat) -> Nat =>
            match x >= +0 | true => Int/to_nat(x) | false => d end;
        let row = Nat/sub(Byte/to_nat(Option/unwrap_or(Bytes/try_get(bytes, 1), 0)), 32);
        match row
        ${arms}
        | _ => /std/print("no such row")
        end;
        entry()
        "#,
        zero,
        arms
    )
}

/// Run row `index` of a compiled table: the taint byte, then the row byte, printable so the line stays one.
pub fn run_row(compiled: &Compiled, index: usize) -> Result<Vec<u8>, String> {
    let row = u8::try_from(index).expect("a table of under 95 rows") + b' ';
    let (system, io) = MockHost::builder().stdin_lines([[b'A', row]]).build();
    compiled
        .run(system, ForeignBindings::empty())
        .map_err(|stop| stop.to_string())?;
    Ok(io.output())
}

/// Compile `rows` closed and tainted — two compiles for the table — and assert each row's folded and executed answers agree byte-for-byte. The executed answers are returned, for a fixture that also pins what they are.
pub fn folded_matches_runtime(rows: &[&str]) -> Vec<Vec<u8>> {
    let folded = compile(&table(rows, false)).expect("the closed table compiles");
    let executed = compile(&table(rows, true)).expect("the tainted table compiles");
    rows.iter()
        .enumerate()
        .map(|(index, row)| {
            let folded = run_row(&folded, index).expect("a folded row runs");
            let executed = run_row(&executed, index).expect("an executed row runs");
            assert_eq!(folded, executed, "fold/runtime disagreement on: {row}");
            executed
        })
        .collect()
}

/// What a grid hands an operation: its type in Curios and a value of it as Curios spells it. `HIDDEN` is `value` again, made with `zero`, a nought the program reads as it runs, so no pass of the compiler knows what it is.
pub trait Operand {
    const TYPE: &'static str;
    const HIDDEN: &'static str;

    fn spelled(&self) -> String;
}

impl Operand for Natural {
    const TYPE: &'static str = "Nat";
    const HIDDEN: &'static str = "value + zero";

    fn spelled(&self) -> String {
        self.to_string()
    }
}

impl Operand for Integer {
    const TYPE: &'static str = "Int";
    const HIDDEN: &'static str = "value + Int/of_nat(zero)";

    fn spelled(&self) -> String {
        format!("{self:+}")
    }
}

/// Spelled and hidden by its pattern, as a number, so a signaling NaN and a zero's sign come through as they are.
impl Operand for Floating {
    const TYPE: &'static str = "Flt";
    const HIDDEN: &'static str = "flt(bits(value) + zero)";

    fn spelled(&self) -> String {
        format!("flt({})", self.to_bits())
    }
}

/// An operation over two operands as Curios spells it, answering an `Int`, and what `curios-num` answers. It is spelled over names and over literals alike.
pub type Operation<X, Y> = (fn(&str, &str) -> String, fn(&X, &Y) -> Integer);

/// Operations over every pair of a grid's operands: what the program holding them declares, what it hides as it runs, and each line it prints.
pub struct Grid {
    declared: String,
    hidden: String,
    lines: Vec<Line>,
}

/// One line: the call whose answers it holds, and for each of them the case it is of and what `curios-num` answers there.
struct Line {
    call: String,
    answers: Vec<(String, String)>,
}

/// `operations` over every `x` of `xs` with every `y` of `ys`, declared under `name`.
pub fn grid<X: Operand, Y: Operand>(
    name: &str,
    xs: &[X],
    ys: &[Y],
    operations: &[Operation<X, Y>],
) -> Grid {
    let written_xs = xs.iter().map(X::spelled).collect::<Vec<_>>();
    let written_ys = ys.iter().map(Y::spelled).collect::<Vec<_>>();
    let mut grid = Grid {
        declared: fill!(
            r#"
            def ${name}_xs: List(${x}) = [${xs}];
            def ${name}_ys: List(${y}) = [${ys}];
            "#,
            name,
            x = X::TYPE,
            xs = written_xs.join(", "),
            y = Y::TYPE,
            ys = written_ys.join(", "),
        ),
        hidden: fill!(
            r#"
            let hidden_${name}_xs = List/map(${name}_xs, (value) => ${x});
            let hidden_${name}_ys = List/map(${name}_ys, (value) => ${y});
            "#,
            name,
            x = X::HIDDEN,
            y = Y::HIDDEN,
        ),
        lines: Vec::new(),
    };

    for (index, (spelled, answer)) in operations.iter().enumerate() {
        let operation = format!("{name}{index}");
        let answers = xs
            .iter()
            .zip(&written_xs)
            .flat_map(|(x, written_x)| {
                ys.iter().zip(&written_ys).map(move |(y, written_y)| {
                    (spelled(written_x, written_y), format!("{:+}", answer(x, y)))
                })
            })
            .collect::<Vec<_>>();
        grid.declared.push_str(&fill!(
            r#"
            def ${operation}(xs: List(${x}), ys: List(${y})) -> List(Int) =>
                List/concat_map(xs, (x) => List/map(ys, (y) => ${both}));
            def _${operation}: Eq()(${operation}(${name}_xs, ${name}_ys), [${answers}]) = Eq/refl();
            def ${operation}_first(ys: List(${y})) -> List(Int) => [${first}];
            def ${operation}_second(xs: List(${x})) -> List(Int) =>
                List/concat_map(xs, (x) => [${second}]);
            "#,
            operation,
            name,
            x = X::TYPE,
            y = Y::TYPE,
            both = spelled("x", "y"),
            answers = answers
                .iter()
                .map(|(_, answer)| answer.as_str())
                .collect::<Vec<_>>()
                .join(", "),
            first = written_xs
                .iter()
                .map(|x| format!("..List/map(ys, (y) => {})", spelled(x, "y")))
                .collect::<Vec<_>>()
                .join(", "),
            second = written_ys
                .iter()
                .map(|y| spelled("x", y))
                .collect::<Vec<_>>()
                .join(", "),
        ));
        for call in [
            format!("{operation}({name}_xs, {name}_ys)"),
            format!("{operation}(hidden_{name}_xs, hidden_{name}_ys)"),
            format!("{operation}_first(hidden_{name}_ys)"),
            format!("{operation}_second(hidden_{name}_xs)"),
        ] {
            grid.lines.push(Line {
                call,
                answers: answers.clone(),
            });
        }
    }

    grid
}

/// Hold every answer of `grids` to `curios-num`'s by each way it is come to, in one program. Both checkers evaluate an operation over its whole grid, its answers stated as an equation `Eq/refl()` proves, so a program that compiles is one where they agree. The program then prints them as it runs: over the values as written, which the optimizer is free to fold; over the values hidden; and with the first operand, then the second, written in the operation beside the other hidden, where the emitted code takes a literal's own path.
pub fn answer_alike(grids: &[Grid]) {
    let lines = grids
        .iter()
        .flat_map(|grid| &grid.lines)
        .collect::<Vec<_>>();
    let source = fill!(
        r#"
        use /std/{Nat, Int, Flt, Byte, Bytes, List, Str, Option, Bool, Eq, Proc, print}

        def bit(b: Bool) -> Int => match b | true => +1 | false => +0 end;
        def bits(f: Flt) -> Nat => Bytes/to_nat(Flt/to_le_bytes(f));
        def flt(pattern: Nat) -> Flt =>
            Flt/of_le_bytes(0x[
                Byte/low(pattern),
                Byte/low(Nat/shr(pattern, 8)),
                Byte/low(Nat/shr(pattern, 16)),
                Byte/low(Nat/shr(pattern, 24)),
                Byte/low(Nat/shr(pattern, 32)),
                Byte/low(Nat/shr(pattern, 40)),
                Byte/low(Nat/shr(pattern, 48)),
                Byte/low(Nat/shr(pattern, 56))]);
        ${declared}
        def line(answers: List(Int)) -> Str => Str/join(List/map(answers, Int/to_str), " ");
        def entry() -> /std/Io({}) =>
            let zero = List/length(Proc/args()!);
            ${hidden}
            print(Str/join([${lines}], "\n"));
        entry()
        "#,
        declared = grids
            .iter()
            .map(|grid| grid.declared.as_str())
            .collect::<String>(),
        hidden = grids
            .iter()
            .map(|grid| grid.hidden.as_str())
            .collect::<String>(),
        lines = lines
            .iter()
            .map(|line| format!("line({})", line.call))
            .collect::<Vec<_>>()
            .join(", "),
    );

    let output = String::from_utf8(run(&source)).expect("the grids print text");
    let printed = output.split('\n').collect::<Vec<_>>();
    assert_eq!(printed.len(), lines.len(), "one line per call");
    for (line, printed) in lines.iter().zip(printed) {
        let printed = printed.split(' ').collect::<Vec<_>>();
        assert_eq!(
            printed.len(),
            line.answers.len(),
            "one answer per case of `{}`",
            line.call
        );
        for (got, (case, want)) in printed.iter().zip(&line.answers) {
            assert_eq!(got, want, "`{case}`, by `{}`", line.call);
        }
    }
}
