//! The tables a program's dispatch is emitted as, fitted to the engines' limits once the module is emitted.
//!
//! **A jump table past the limit is several.** A `br_table` has an entry for each arm of the `match` it was emitted from, so its length is the program's. One past the limit keeps its first entries, as many as the limit, and a comparison sends every index past them to a table of the rest, counted from there, split again where it is itself past the limit. The default is the last table's, which every index past them all reaches.
//!
//! Where a table stands is no part of the rule: an arm's dispatch and an irreducible loop's are both a `br_table`, whose labels the emitter gives no value, and both are split here.

#[cfg(test)]
mod tests;

use {curios_tracing::profile, std::mem};

/// Split every jump table of `module` past `envelope`. See the module documentation.
pub fn split_jump_tables(module: &mut curios_wasm::Module, envelope: curios_wasm::Envelope) {
    profile!("split_jump_tables");
    for (_, func) in module.funcs_mut() {
        let index = curios_wasm::LocalName::from("jump/index");
        let mut split = false;
        rewrite(&mut func.expr.instrs, &mut |instr, output| match instr {
            curios_wasm::Instr::BrTable {
                label_names,
                label_name,
            } if label_names.len() > envelope.branches => {
                split = true;
                output.extend(split_jump_table(
                    label_names,
                    label_name,
                    &index,
                    envelope.branches,
                ));
            }
            instr => output.push(instr),
        });
        if split {
            func.locals
                .push((index, curios_wasm::ValType::Num(curios_wasm::NumType::I32)));
        }
    }
}

/// A jump through `label_names`, or to `label_name` past them, by the index on the stack, as a table of the first `most` and one of the rest. `index` holds it across the comparison.
fn split_jump_table(
    mut label_names: Vec<curios_wasm::LabelName>,
    label_name: curios_wasm::LabelName,
    index: &curios_wasm::LocalName,
    most: usize,
) -> [curios_wasm::Instr; 6] {
    let rest = label_names.split_off(most);
    let most = i32::try_from(most).expect("the engines' limit on a jump table is a word");
    let get = || curios_wasm::Instr::LocalGet {
        local_name: index.clone(),
    };

    [
        curios_wasm::Instr::LocalSet {
            local_name: index.clone(),
        },
        get(),
        curios_wasm::Instr::I32Const { value: most },
        curios_wasm::Instr::I32LtU,
        curios_wasm::Instr::If {
            label_name: curios_wasm::LabelName::from("jump"),
            block_type: curios_wasm::BlockType::Empty,
            then_instructions: vec![
                get(),
                curios_wasm::Instr::BrTable {
                    label_names,
                    label_name: label_name.clone(),
                },
            ],
            else_instructions: vec![
                get(),
                curios_wasm::Instr::I32Const { value: most },
                curios_wasm::Instr::I32Sub,
                curios_wasm::Instr::BrTable {
                    label_names: rest,
                    label_name,
                },
            ],
        },
        // Both tables leave, as the one they replace did, and what follows is typed as what follows it was.
        curios_wasm::Instr::Unreachable,
    ]
}

/// Rewrite `instrs` to what `each` writes for each of them, in place, and then the instructions of every block among what it wrote.
fn rewrite(
    instrs: &mut Vec<curios_wasm::Instr>,
    each: &mut impl FnMut(curios_wasm::Instr, &mut Vec<curios_wasm::Instr>),
) {
    let mut pending = vec![instrs];
    while let Some(instrs) = pending.pop() {
        for instr in mem::take(instrs) {
            each(instr, instrs);
        }
        for instr in instrs {
            match instr {
                curios_wasm::Instr::Block { instructions, .. }
                | curios_wasm::Instr::Loop { instructions, .. } => pending.push(instructions),
                curios_wasm::Instr::If {
                    then_instructions,
                    else_instructions,
                    ..
                } => pending.extend([then_instructions, else_instructions]),
                // An instruction holding no other was rewritten where it stood.
                _ => {}
            }
        }
    }
}
