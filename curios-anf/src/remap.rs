//! Rewriting every identity a node holds, through old→new maps.
//!
//! Deep-copying a region mints fresh identities for what it duplicates and rewrites references into them, leaving what is outside the region as it is. Compaction moves *every* live identity at once. Linking lands a fragment at fresh identities in every arena, and at whatever its constants, foreign rows and schemas intern to in the tables beside them, which neither of the other two ever moves: those are a separate set of maps ([`Tables`]), absent for a copy and for compaction. One traversal serves the three because the shape being walked is the same.
//!
//! **What an identity no map holds means is the pass's to say** ([`Unmapped`]). To a copy it names what lies outside the region, and stays. To compaction and to linking it is a fault, and stops the pass: left as it is it would name some other entity of the module written into, one the verifier cannot tell from the one meant.

use {
    crate::{
        Atom, Block, BlockId, CellOperation, ConstantId, ConstructorId, FamilyId, ForeignId,
        Function, FunctionId, ProductId, RecGroup, RecGroupId, RecValue, Rhs, Statement,
        StatementId, Terminator, UnconsSequenceStep, ValueId, VariantArm,
    },
    std::{collections::BTreeMap, fmt::Display},
};

/// Where `map`, which holds every identity it is asked for, sends `id`.
pub fn moved<I: Ord + Copy + Display>(map: &BTreeMap<I, I>, id: I) -> I {
    *map.get(&id)
        .unwrap_or_else(|| panic!("{id} has no place in the module it is written into"))
}

/// What becomes of an identity none of a [`Remap`]'s maps holds.
#[derive(Debug, Clone, Copy)]
pub enum Unmapped {
    /// It stays: the maps cover one region of the module written into, and it names what lies outside.
    Stays,
    /// It stops the pass: the maps hold every identity the source names.
    Faults,
}

/// Where the identities a module keeps outside its arenas go: constants, foreign rows and schemas, which only linking moves.
#[derive(Default)]
pub struct Tables {
    pub constants: BTreeMap<ConstantId, ConstantId>,
    pub foreigns: BTreeMap<ForeignId, ForeignId>,
    pub products: BTreeMap<ProductId, ProductId>,
    pub families: BTreeMap<FamilyId, FamilyId>,
    pub constructors: BTreeMap<ConstructorId, ConstructorId>,
}

pub struct Remap<'a> {
    pub values: &'a BTreeMap<ValueId, ValueId>,
    pub blocks: &'a BTreeMap<BlockId, BlockId>,
    pub functions: &'a BTreeMap<FunctionId, FunctionId>,
    pub rec_groups: &'a BTreeMap<RecGroupId, RecGroupId>,
    /// Statement identities, which a copier never renumbers and compaction always does.
    pub statements: &'a BTreeMap<StatementId, StatementId>,
    pub substitution: &'a BTreeMap<ValueId, Atom>,
    /// When set, a `Function` atom that would remap to `from` (the copy of the region's root) is kept as `to` (the original) instead. Structural bindings are never redirected.
    pub redirect: Option<(FunctionId, FunctionId)>,
    /// The tables' identities, where the rewrite moves them: `None` for a copy within one module and for compaction, which leave every one where it is.
    pub tables: Option<&'a Tables>,
    /// What becomes of an identity of the arenas that no map holds. The tables' maps hold every identity they are asked for.
    pub unmapped: Unmapped,
}

impl Remap<'_> {
    fn mapped<I: Ord + Copy + Display>(&self, map: &BTreeMap<I, I>, id: I) -> I {
        match self.unmapped {
            Unmapped::Stays => map.get(&id).copied().unwrap_or(id),
            Unmapped::Faults => moved(map, id),
        }
    }

    pub fn atom(&self, atom: Atom) -> Atom {
        match atom {
            Atom::Value(value) => match self.substitution.get(&value) {
                Some(&replacement) if !self.values.contains_key(&value) => replacement,
                _ => Atom::Value(self.value(value)),
            },
            Atom::Function(function) => {
                let mapped = self.mapped(self.functions, function);
                let mapped = match self.redirect {
                    Some((from, to)) if mapped == from => to,
                    _ => mapped,
                };
                Atom::Function(mapped)
            }
            Atom::Constant(constant) => Atom::Constant(self.constant(constant)),
        }
    }

    fn constant(&self, constant: ConstantId) -> ConstantId {
        self.tables
            .map_or(constant, |tables| moved(&tables.constants, constant))
    }

    fn foreign(&self, foreign: ForeignId) -> ForeignId {
        self.tables
            .map_or(foreign, |tables| moved(&tables.foreigns, foreign))
    }

    pub fn product(&self, product: ProductId) -> ProductId {
        self.tables
            .map_or(product, |tables| moved(&tables.products, product))
    }

    pub fn family(&self, family: FamilyId) -> FamilyId {
        self.tables
            .map_or(family, |tables| moved(&tables.families, family))
    }

    fn constructor(&self, constructor: ConstructorId) -> ConstructorId {
        self.tables.map_or(constructor, |tables| {
            moved(&tables.constructors, constructor)
        })
    }

    pub fn value(&self, value: ValueId) -> ValueId {
        self.mapped(self.values, value)
    }

    pub fn block(&self, block: BlockId) -> BlockId {
        self.mapped(self.blocks, block)
    }

    pub fn statement(&self, statement: &Statement) -> Statement {
        match statement {
            Statement::Let { result, rhs } => Statement::Let {
                result: self.value(*result),
                rhs: self.rhs(rhs),
            },
            Statement::Functions { functions } => Statement::Functions {
                functions: functions
                    .iter()
                    .map(|&function| self.mapped(self.functions, function))
                    .collect(),
            },
            Statement::Rec { group } => Statement::Rec {
                group: self.mapped(self.rec_groups, *group),
            },
        }
    }

    pub fn terminator(&self, terminator: &Terminator) -> Terminator {
        match terminator {
            Terminator::Return(atom) => Terminator::Return(self.atom(*atom)),
            Terminator::Halt { foreign, operands } => Terminator::Halt {
                foreign: self.foreign(*foreign),
                operands: operands.iter().map(|&atom| self.atom(atom)).collect(),
            },
            Terminator::Unreachable => Terminator::Unreachable,
        }
    }

    pub fn rhs(&self, rhs: &Rhs) -> Rhs {
        let atoms = |operands: &[Atom]| operands.iter().map(|&atom| self.atom(atom)).collect();
        match rhs {
            Rhs::Alias(atom) => Rhs::Alias(self.atom(*atom)),
            Rhs::Apply { callee, arguments } => Rhs::Apply {
                callee: self.atom(*callee),
                arguments: atoms(arguments),
            },
            Rhs::Operation {
                operation,
                operands,
            } => Rhs::Operation {
                operation: *operation,
                operands: atoms(operands),
            },
            Rhs::Sequence {
                operation,
                operands,
            } => Rhs::Sequence {
                operation: *operation,
                operands: atoms(operands),
            },
            Rhs::Product { schema, fields } => Rhs::Product {
                schema: self.product(*schema),
                fields: atoms(fields),
            },
            Rhs::Construct {
                constructor,
                fields,
            } => Rhs::Construct {
                constructor: self.constructor(*constructor),
                fields: atoms(fields),
            },
            Rhs::Project {
                schema,
                product,
                field,
            } => Rhs::Project {
                schema: self.product(*schema),
                product: self.atom(*product),
                field: *field,
            },
            Rhs::MatchVariant {
                family,
                scrutinee,
                arms,
                default,
            } => Rhs::MatchVariant {
                family: self.family(*family),
                scrutinee: self.atom(*scrutinee),
                arms: arms
                    .iter()
                    .map(|arm| VariantArm {
                        constructor: self.constructor(arm.constructor),
                        bindings: arm.bindings.iter().map(|&b| self.value(b)).collect(),
                        block: self.block(arm.block),
                    })
                    .collect(),
                default: default.map(|block| self.block(block)),
            },
            Rhs::SwitchBool {
                scrutinee,
                if_false,
                if_true,
            } => Rhs::SwitchBool {
                scrutinee: self.atom(*scrutinee),
                if_false: self.block(*if_false),
                if_true: self.block(*if_true),
            },
            Rhs::Switch {
                scrutinee,
                keys,
                default,
            } => Rhs::Switch {
                scrutinee: self.atom(*scrutinee),
                keys: keys.with_blocks(|block| self.block(block)),
                default: self.block(*default),
            },
            Rhs::UnconsSequence {
                grain,
                scrutinee,
                empty,
                cons,
            } => Rhs::UnconsSequence {
                grain: *grain,
                scrutinee: self.atom(*scrutinee),
                empty: self.block(*empty),
                cons: UnconsSequenceStep {
                    element: self.value(cons.element),
                    suffix: self.value(cons.suffix),
                    block: self.block(cons.block),
                },
            },
            Rhs::Cell {
                operation,
                operands,
            } => Rhs::Cell {
                operation: match *operation {
                    CellOperation::Poll { some, none } => CellOperation::Poll {
                        some: self.constructor(some),
                        none: self.constructor(none),
                    },
                    operation @ (CellOperation::New | CellOperation::Fill) => operation,
                },
                operands: atoms(operands),
            },
            Rhs::Box {
                operation,
                operands,
            } => Rhs::Box {
                operation: *operation,
                operands: atoms(operands),
            },
            Rhs::Foreign { foreign, operands } => Rhs::Foreign {
                foreign: self.foreign(*foreign),
                operands: atoms(operands),
            },
            Rhs::Intrinsic {
                intrinsic,
                operands,
            } => Rhs::Intrinsic {
                intrinsic: *intrinsic,
                operands: atoms(operands),
            },
            Rhs::Suspension {
                operation,
                operands,
            } => Rhs::Suspension {
                operation: *operation,
                operands: atoms(operands),
            },
        }
    }

    pub fn statement_id(&self, statement: StatementId) -> StatementId {
        self.mapped(self.statements, statement)
    }

    /// A block's own contents — the statement list a copier rebuilds itself, and the terminator.
    pub fn block_body(&self, block: &Block) -> Block {
        Block {
            statements: block
                .statements
                .iter()
                .map(|&statement| self.statement_id(statement))
                .collect(),
            terminator: self.terminator(&block.terminator),
        }
    }

    pub fn function(&self, function: &Function) -> Function {
        Function {
            lineage: function.lineage,
            debug_name: function.debug_name.clone(),
            params: function.params.iter().map(|&p| self.value(p)).collect(),
            body: self.block(function.body),
            role: function.role,
            total: function.total,
        }
    }

    pub fn rec_group(&self, group: &RecGroup) -> RecGroup {
        RecGroup {
            functions: group
                .functions
                .iter()
                .map(|&function| self.mapped(self.functions, function))
                .collect(),
            values: group
                .values
                .iter()
                .map(|member| RecValue {
                    value: self.value(member.value),
                    init: self.block(member.init),
                })
                .collect(),
        }
    }
}
