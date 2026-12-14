//! The tables of a program's dispatch under an envelope small enough to cross: what each index reaches through the tables one is split into.

use super::*;

/// An envelope a jump table of a handful of entries crosses.
const SMALL: curios_wasm::Envelope = curios_wasm::Envelope {
    branches: 3,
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

/// A table at the limit is left as it is, and takes no local.
#[test]
fn a_jump_table_at_the_limit_is_left_whole() {
    let mut module = jumping(3);
    let before = module.to_string();
    split_jump_tables(&mut module, SMALL);

    assert_eq!(module.to_string(), before);
}
