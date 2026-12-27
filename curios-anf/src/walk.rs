//! Structural traversal intrinsics shared by the derived analyses (and any later pass that walks the graph without caring which form it visits).
//!
//! Each accessor enumerates one structural dimension of a right-hand side — its atom operands, its owned sub-blocks, the values its sub-blocks bind — in deterministic evaluation order. Consumers drive their own worklists over these.

use {
    super::{Atom, Block, BlockId, FunctionId, Module, Rhs, Statement, Terminator, ValueId},
    std::collections::BTreeSet,
};

impl Rhs {
    /// Every atom operand this right-hand side evaluates or references, in evaluation order — including callees and scrutinees.
    pub fn operands(&self) -> Vec<Atom> {
        match self {
            Self::Alias(atom) => vec![*atom],
            Self::Apply { callee, arguments } => {
                let mut atoms = Vec::with_capacity(arguments.len() + 1);
                atoms.push(*callee);
                atoms.extend(arguments);
                atoms
            }
            Self::Operation { operands, .. }
            | Self::Sequence { operands, .. }
            | Self::Cell { operands, .. }
            | Self::Box { operands, .. }
            | Self::Foreign { operands, .. }
            | Self::Intrinsic { operands, .. }
            | Self::Suspension { operands, .. } => operands.clone(),
            Self::Product { fields, .. } | Self::Construct { fields, .. } => fields.clone(),
            Self::Project { product, .. } => vec![*product],
            Self::MatchVariant { scrutinee, .. }
            | Self::SwitchBool { scrutinee, .. }
            | Self::Switch { scrutinee, .. }
            | Self::UnconsSequence { scrutinee, .. } => vec![*scrutinee],
        }
    }

    /// Every block this right-hand side owns, in evaluation order.
    pub fn sub_blocks(&self) -> Vec<BlockId> {
        match self {
            Self::Alias(_)
            | Self::Apply { .. }
            | Self::Operation { .. }
            | Self::Sequence { .. }
            | Self::Product { .. }
            | Self::Construct { .. }
            | Self::Project { .. }
            | Self::Cell { .. }
            | Self::Box { .. }
            | Self::Foreign { .. }
            | Self::Intrinsic { .. }
            | Self::Suspension { .. } => Vec::new(),
            Self::MatchVariant { arms, default, .. } => {
                arms.iter().map(|arm| arm.block).chain(*default).collect()
            }
            Self::SwitchBool {
                if_false, if_true, ..
            } => vec![*if_false, *if_true],
            Self::Switch { keys, default, .. } => keys.blocks().chain([*default]).collect(),
            Self::UnconsSequence { empty, cons, .. } => vec![*empty, cons.block],
        }
    }

    /// Every value the sub-blocks of this right-hand side bind — arm payload binders and a peel's element and suffix.
    pub fn binders(&self) -> Vec<ValueId> {
        match self {
            Self::MatchVariant { arms, .. } => {
                arms.iter().flat_map(|arm| arm.bindings.clone()).collect()
            }
            Self::UnconsSequence { cons, .. } => vec![cons.element, cons.suffix],
            _ => Vec::new(),
        }
    }
}

impl Terminator {
    /// The atoms this terminator reads: the one it yields, or a halting call's operands.
    pub fn atoms(&self) -> Vec<Atom> {
        match self {
            Self::Return(atom) => vec![*atom],
            Self::Halt { operands, .. } => operands.clone(),
            Self::Unreachable => Vec::new(),
        }
    }
}

/// Every control block reachable from `root` — the block itself and the sub-blocks of its statements, transitively — without entering a nested function's body. Iterative, deterministic order.
///
/// A recursive group's *value* members are reached, its *function* members are not, and the asymmetry is the same one the sentence above draws. A computed member's `init` is an inline block of this function, run where the group is entered; a function member has a body of its own, which a caller walks by following the group's functions. Omitting an init block makes it invisible to every consumer here — and to a deep copy that decides what it owns by this walk, invisible reads as *outward*, so the copy keeps pointing at the original's block and the two come to own it jointly.
pub fn control_blocks(module: &Module, root: BlockId) -> Vec<BlockId> {
    let mut blocks = Vec::new();
    let mut seen = BTreeSet::new();
    let mut work = vec![root];
    while let Some(block) = work.pop() {
        if !seen.insert(block) {
            continue;
        }
        blocks.push(block);
        let Some(definition) = module.block(block) else {
            continue;
        };
        for &statement in &definition.statements {
            match module.statement(statement) {
                Some(Statement::Let { rhs, .. }) => work.extend(rhs.sub_blocks()),
                Some(Statement::Rec { group }) => {
                    if let Some(group) = module.rec_group(*group) {
                        work.extend(group.values.iter().map(|member| member.init));
                    }
                }
                Some(Statement::Functions { .. }) | None => {}
            }
        }
    }
    blocks
}

/// How many dispatches and calls [`only_chooses`] reads before it answers no. A dispatch is two nodes to the CPS optimizer, a branch and the binding of its arms, so four stay within what its inliner copies into every call however many there are (`MULTI_SITE_INLINE_FLOOR`). `Bool/xor` called through its witness is four.
const CHOICES: usize = 4;

/// Whether `function` computes nothing and only chooses, as `&&`, `||` and a program's own conjunction do: its body, and each arm of what it dispatches on, holds at most one statement, another name for a value, a dispatch on a truth value or a call of a function that only chooses, and answers what that answers, or what it was handed; and it is small ([`CHOICES`]). Such a function is copied into each call of it, so an argument one of its arms leaves unread is one the CPS optimizer places in the arm that reads it.
pub fn only_chooses(module: &Module, function: FunctionId) -> bool {
    let mut choices = 0;
    let Some(definition) = module.function(function) else {
        return false;
    };
    let mut blocks = vec![definition.body];
    while let Some(block) = blocks.pop() {
        let Some(Block {
            statements,
            terminator: Terminator::Return(answered),
        }) = module.block(block)
        else {
            return false;
        };
        let statement = match statements.as_slice() {
            [] => continue,
            [statement] => module.statement(*statement),
            _ => return false,
        };
        let Some(Statement::Let { result, rhs }) = statement else {
            return false;
        };
        if *answered != Atom::Value(*result) {
            return false;
        }
        match rhs {
            Rhs::Alias(_) => continue,
            Rhs::SwitchBool {
                if_false, if_true, ..
            } => blocks.extend([*if_false, *if_true]),
            Rhs::Apply {
                callee: Atom::Function(callee),
                ..
            } => {
                let Some(callee) = module.function(*callee) else {
                    return false;
                };
                blocks.push(callee.body);
            }
            Rhs::Apply { .. }
            | Rhs::Operation { .. }
            | Rhs::Sequence { .. }
            | Rhs::Product { .. }
            | Rhs::Construct { .. }
            | Rhs::Project { .. }
            | Rhs::MatchVariant { .. }
            | Rhs::Switch { .. }
            | Rhs::UnconsSequence { .. }
            | Rhs::Cell { .. }
            | Rhs::Box { .. }
            | Rhs::Foreign { .. }
            | Rhs::Intrinsic { .. }
            | Rhs::Suspension { .. } => return false,
        }
        choices += 1;
        if choices > CHOICES {
            return false;
        }
    }

    true
}

/// Count every reference to `function` inside its own region, including nested function bodies.
pub fn self_references(module: &Module, function: FunctionId) -> usize {
    let mut count = 0usize;
    let mut functions = vec![function];
    let mut seen = BTreeSet::new();
    while let Some(current) = functions.pop() {
        if !seen.insert(current) {
            continue;
        }
        let Some(definition) = module.function(current) else {
            continue;
        };
        for block in control_blocks(module, definition.body) {
            let Some(block) = module.block(block) else {
                continue;
            };
            for &statement in &block.statements {
                match module.statement(statement) {
                    Some(Statement::Let { rhs, .. }) => {
                        for atom in rhs.operands() {
                            if atom == Atom::Function(function) {
                                count += 1;
                            }
                        }
                    }
                    Some(Statement::Functions {
                        functions: nested, ..
                    }) => functions.extend(nested),
                    Some(Statement::Rec { group }) => {
                        if let Some(group) = module.rec_group(*group) {
                            functions.extend(&group.functions);
                        }
                    }
                    None => {}
                }
            }
            if block.terminator.atoms().contains(&Atom::Function(function)) {
                count += 1;
            }
        }
    }
    count
}

#[cfg(test)]
mod tests;
