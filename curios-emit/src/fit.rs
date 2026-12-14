//! The tables a program's dispatch is emitted as, fitted to the engines' limits once the module is emitted.
//!
//! **A jump table past the limit is several.** A `br_table` has an entry for each arm of the `match` it was emitted from, so its length is the program's. One past the limit keeps its first entries, as many as the limit, and a comparison sends every index past them to a table of the rest, counted from there, split again where it is itself past the limit. The default is the last table's, which every index past them all reaches.
//!
//! **Closure tables past the limit share one.** A module has a table for each arity its closures are called at, and another for each a heap calls at, so how many is the program's. Past the limit, those of the widest signatures are laid end to end in one table of `funcref`, and every other keeps its own: a call through the shared one adds its own table's first slot to the index its closure holds, so no closure knows where its table lies, and each table's null first slot is still the one a zeroed index reaches. The engine checks the signature at each call through the shared table, which a table typed at one signature spares it, so it is paid for at the widest alone.
//!
//! Where a table stands is no part of the rule: an arm's dispatch and an irreducible loop's are both a `br_table`, whose labels the emitter gives no value, and both are split here.

#[cfg(test)]
mod tests;

use {
    super::i32_const,
    curios_tracing::profile,
    std::{
        collections::{HashMap, HashSet},
        mem,
    },
};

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

/// Lay the tables of `module` past `envelope`, those of the widest signatures, end to end in one. See the module documentation.
pub fn share_tables(module: &mut curios_wasm::Module, envelope: curios_wasm::Envelope) {
    profile!("share_tables");
    if module.tables_mut().len() <= envelope.tables {
        return;
    }

    let signatures = module
        .tables_mut()
        .iter()
        .map(|(name, table)| (name.clone(), table.table_type.ref_type.heap_type.clone()))
        .collect::<Vec<_>>();
    let mut widths = signatures
        .into_iter()
        .map(|(name, heap_type)| (width(module, &heap_type), name))
        .collect::<Vec<_>>();
    // One place is the shared table's own.
    let kept = envelope.tables - 1;
    widths.sort_by_key(|(width, _)| *width);
    let widest = widths
        .split_off(kept)
        .into_iter()
        .map(|(_, name)| name)
        .collect::<HashSet<_>>();

    // Each shared table's first slot, its null one, in the table they are laid in.
    let shared = curios_wasm::TableName::from("shared");
    let mut bases = HashMap::new();
    let mut slots = 0;
    module.tables_mut().retain(|(name, table)| {
        if !widest.contains(name) {
            return true;
        }
        let base = i32::try_from(slots).expect("the engines' limit on a table's slots is a word");
        bases.insert(name.clone(), base);
        slots += table.table_type.limits.min;

        false
    });
    module.add_table(
        shared.clone(),
        curios_wasm::Table {
            table_type: curios_wasm::TableType {
                address_type: curios_wasm::AddressType::I32,
                ref_type: curios_wasm::RefType {
                    is_nullable: true,
                    heap_type: curios_wasm::HeapType::Abstract(curios_wasm::AbsHeapType::Func),
                },
                limits: curios_wasm::Limits {
                    min: slots,
                    max: Some(slots),
                },
            },
            expr: None,
        },
    );

    for (_, elem) in module.elems_mut() {
        if let curios_wasm::ElemMode::Active { table_name, offset } = &mut elem.mode
            && let Some(base) = bases.get(table_name)
        {
            let [curios_wasm::Instr::I32Const { value }] = offset.instrs.as_mut_slice() else {
                panic!("the dispatch table `{table_name}` is filled from a constant slot");
            };
            *value += base;
            *table_name = shared.clone();
        }
    }
    for (_, func) in module.funcs_mut() {
        rewrite(&mut func.expr.instrs, &mut |mut instr, output| {
            if let curios_wasm::Instr::CallIndirect { table_name, .. }
            | curios_wasm::Instr::ReturnCallIndirect { table_name, .. } = &mut instr
                && let Some(base) = bases.get(table_name)
            {
                *table_name = shared.clone();
                output.extend([i32_const(*base), curios_wasm::Instr::I32Add]);
            }
            output.push(instr);
        });
    }
}

/// How many parameters the signature a dispatch table is typed at takes.
fn width(module: &curios_wasm::Module, heap_type: &curios_wasm::HeapType) -> usize {
    let curios_wasm::HeapType::Concrete(type_name) = heap_type else {
        panic!("a dispatch table is typed at its arity's signature");
    };
    match module
        .get_type(type_name)
        .map(|declared| &declared.comp_type)
    {
        Some(curios_wasm::CompType::Func(signature)) => signature.inputs().len(),
        other => panic!("a dispatch table is typed at `{type_name}`, which is {other:?}"),
    }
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
