//! The tables of a program's dispatch under an envelope small enough to cross: what each index reaches through the tables one is split into.

use super::*;

/// An envelope a jump table of a handful of entries crosses, and a handful of tables.
const SMALL: curios_wasm::Envelope = curios_wasm::Envelope {
    branches: 3,
    tables: 3,
    ..curios_wasm::Envelope::ENGINES
};

/// The longest jump table among `instrs` and every block they nest.
fn longest(instrs: &[curios_wasm::Instr]) -> usize {
    let lengths = instrs.iter().map(|instr| match instr {
        curios_wasm::Instr::BrTable { label_names, .. } => label_names.len(),
        curios_wasm::Instr::Block { instructions, .. } => longest(instructions),
        curios_wasm::Instr::If {
            then_instructions,
            else_instructions,
            ..
        } => longest(then_instructions).max(longest(else_instructions)),
        _ => 0,
    });

    lengths.max().unwrap_or(0)
}

/// The label `instrs` branch to, run from `index` on the stack: the instructions a jump is split into, and no others.
fn reached(instrs: &[curios_wasm::Instr], stack: &mut Vec<u32>, local: &mut u32) -> Option<String> {
    for instr in instrs {
        match instr {
            curios_wasm::Instr::LocalSet { .. } => *local = stack.pop().expect("a value to set"),
            curios_wasm::Instr::LocalGet { .. } => stack.push(*local),
            curios_wasm::Instr::I32Const { value } => stack.push(value.cast_unsigned()),
            curios_wasm::Instr::I32LtU => {
                let (right, left) = (stack.pop().expect("a right"), stack.pop().expect("a left"));
                stack.push(u32::from(left < right));
            }
            curios_wasm::Instr::I32Sub => {
                let (right, left) = (stack.pop().expect("a right"), stack.pop().expect("a left"));
                stack.push(left.wrapping_sub(right));
            }
            curios_wasm::Instr::If {
                then_instructions,
                else_instructions,
                ..
            } => {
                let taken = match stack.pop().expect("a condition") {
                    0 => else_instructions,
                    _ => then_instructions,
                };
                if let Some(label) = reached(taken, stack, local) {
                    return Some(label);
                }
            }
            curios_wasm::Instr::BrTable {
                label_names,
                label_name,
            } => {
                let index = stack.pop().expect("an index");
                let label = usize::try_from(index)
                    .ok()
                    .and_then(|index| label_names.get(index))
                    .unwrap_or(label_name);

                return Some(label.as_str().to_string());
            }
            other => panic!("a jump is split into no {other:?}"),
        }
    }

    None
}

/// A module of one function that jumps by its parameter through a table of `entries`, in the block of its default.
fn jumping(entries: usize) -> curios_wasm::Module {
    let labels = (0..entries).map(|entry| format!("$case{entry}"));
    let opened = labels
        .clone()
        .map(|label| format!("block {label}"))
        .collect::<Vec<_>>();
    let labels = labels.collect::<Vec<_>>();
    let text = format!(
        "(module $m (type $t (func (param i32))) (func $f (type $t) (param $p i32) block $tail {} local.get $p br_table {} $tail {} end))",
        opened.join(" "),
        labels.join(" "),
        "end ".repeat(entries),
    );

    text.parse().expect("the fixture parses")
}

/// The instructions of the innermost block of `instrs`.
fn innermost(instrs: &[curios_wasm::Instr]) -> &[curios_wasm::Instr] {
    match instrs {
        [curios_wasm::Instr::Block { instructions, .. }] => innermost(instructions),
        _ => instrs,
    }
}

/// Split into two tables, and into three or more where it is several limits long, a jump still takes each index to its own arm and every index past them to the default, the greatest word among them.
#[test]
fn each_index_reaches_its_arm_through_the_tables_one_is_split_into() {
    for entries in [4, 6, 7, 11] {
        let mut module = jumping(entries);
        split_jump_tables(&mut module, SMALL);

        let (_, func) = module.funcs_mut().next().expect("the fixture's function");
        assert_eq!(longest(&func.expr.instrs), 3, "{entries} entries");
        assert_eq!(func.locals.len(), 1, "{entries} entries");

        let jump = innermost(&func.expr.instrs);
        let past = u32::try_from(entries).expect("a few entries");
        for index in (0..past + 3).chain([u32::MAX]) {
            let expected = match index < past {
                true => format!("case{index}"),
                false => "tail".to_string(),
            };
            // The parameter the jump reads is the first local it reads.
            let reached = reached(jump, &mut Vec::new(), &mut { index });
            assert_eq!(reached, Some(expected), "index {index} of {entries}");
        }
    }
}

/// Four dispatch tables, each of a null slot and one function, typed at signatures of one, three, two and three parameters in the order they are declared, and a function calling through each at the index it is handed.
const CALLING: &str = r#"
    (module $m
        (type $one (func (param i32)))
        (type $two (func (param i32 i32)))
        (type $three (func (param i32 i32 i32)))
        (func $a (type $one) (param $p i32))
        (func $b (type $three) (param $p i32) (param $q i32) (param $r i32))
        (func $c (type $two) (param $p i32) (param $q i32))
        (func $d (type $three) (param $p i32) (param $q i32) (param $r i32))
        (func $f (type $one) (param $p i32)
            i32.const 0
            local.get $p
            call_indirect $ta (type $one)
            block $inner
                i32.const 0
                i32.const 0
                i32.const 0
                local.get $p
                call_indirect $tb (type $three)
            end
            i32.const 0
            i32.const 0
            local.get $p
            call_indirect $tc (type $two)
            i32.const 0
            i32.const 0
            i32.const 0
            local.get $p
            return_call_indirect $td (type $three))
        (table $ta i32 2 2 (ref null $one))
        (table $tb i32 2 2 (ref null $three))
        (table $tc i32 2 2 (ref null $two))
        (table $td i32 2 2 (ref null $three))
        (elem $ea (table $ta) (offset i32.const 1) func $a)
        (elem $eb (table $tb) (offset i32.const 1) func $b)
        (elem $ec (table $tc) (offset i32.const 1) func $c)
        (elem $ed (table $td) (offset i32.const 1) func $d))
"#;

/// Past the limit the tables of the widest signatures share one, laid in the order they were declared: each keeps its null slot, its segment fills it from where it now begins, and each call through it, nested and in tail position alike, reaches its own functions. Every other table is left as it was.
#[test]
fn tables_past_the_limit_are_shared_from_the_widest_signature_down() {
    let mut module = CALLING
        .parse::<curios_wasm::Module>()
        .expect("the fixture parses");
    share_tables(&mut module, SMALL);
    let text = module.to_string();

    let lines = |opening: &str| {
        text.lines()
            .map(str::trim)
            .filter(|line| line.starts_with(opening))
            .map(str::to_string)
            .collect::<Vec<_>>()
    };
    assert_eq!(
        lines("(table $"),
        [
            "(table $ta i32 2 2 (ref null $one))",
            "(table $tc i32 2 2 (ref null $two))",
            "(table $shared i32 4 4 (ref null func))",
        ]
    );
    assert_eq!(
        lines("(elem $"),
        [
            "(elem $ea (table $ta) (offset i32.const 1) func $a)",
            "(elem $eb (table $shared) (offset i32.const 1) func $b)",
            "(elem $ec (table $tc) (offset i32.const 1) func $c)",
            "(elem $ed (table $shared) (offset i32.const 3) func $d))",
        ]
    );

    let words = text.split_whitespace().collect::<Vec<_>>().join(" ");
    for call in [
        "local.get $p call_indirect $ta (type $one)",
        "local.get $p i32.const 0 i32.add call_indirect $shared (type $three)",
        "local.get $p call_indirect $tc (type $two)",
        "local.get $p i32.const 2 i32.add return_call_indirect $shared (type $three)",
    ] {
        assert!(words.contains(call), "`{call}` is not in {text}");
    }
}

/// Tables at the limit are left as they are.
#[test]
fn tables_at_the_limit_are_left_their_own() {
    let mut module = CALLING
        .parse::<curios_wasm::Module>()
        .expect("the fixture parses");
    let before = module.to_string();
    share_tables(&mut module, curios_wasm::Envelope { tables: 4, ..SMALL });

    assert_eq!(module.to_string(), before);
}

/// A table at the limit is left as it is, and takes no local.
#[test]
fn a_jump_table_at_the_limit_is_left_whole() {
    let mut module = jumping(3);
    let before = module.to_string();
    split_jump_tables(&mut module, SMALL);

    assert_eq!(module.to_string(), before);
}
