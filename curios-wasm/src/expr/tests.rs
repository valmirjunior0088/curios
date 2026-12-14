//! An expression as a value: what freeing one takes.

use crate::*;

/// Blocks nest as deep as the program asks, and an expression of them is freed on whatever thread holds it, through each form that holds instructions.
#[test]
fn an_expression_nested_eighty_thousand_deep_is_freed_on_a_test_thread() {
    let label_name = LabelName::from("b");
    let instrs = (0..80_000).fold(Vec::new(), |instructions, depth| {
        let label_name = label_name.clone();
        let block_type = BlockType::Empty;
        vec![match depth % 4 {
            0 => Instr::Block {
                label_name,
                block_type,
                instructions,
            },
            1 => Instr::Loop {
                label_name,
                block_type,
                instructions,
            },
            2 => Instr::If {
                label_name,
                block_type,
                then_instructions: instructions,
                else_instructions: vec![],
            },
            _ => Instr::If {
                label_name,
                block_type,
                then_instructions: vec![],
                else_instructions: instructions,
            },
        }]
    });

    drop(Expr::from(instrs));
}
