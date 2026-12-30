//! The monoid worker/wrapper: a recursion, of one function or of several that call one another, whose answer is its call's answer combined under a monoid becomes a loop over accumulators — tail recursion modulo a monoid context, as Leijen and Lorenzen derive it (*Tail Recursion Modulo Context*, POPL 2023, §4.4–4.5). Why, and what it rejects, is [`curios-anf`'s README](../../README.md#a-recursion-closed-by-a-monoid-is-a-loop).
//!
//! A recursion whose result feeds a monoid combine (`count(t) + 1`, `Bool/and(x == y, eql(xs, ys))`, `[h, ..take(t, k)]`) is no tail call: the combine runs after the recursion returns, so every level keeps a frame and pays a return. But a worker that folds the combine's other operands into an accumulator ahead of the call is a loop:
//!
//! ```text
//!   rec f(x) = … l ⊕ f(t) ⊕ r …
//!   ⟶  f(x)          = w(x, e, e)                  (the thin wrapper, e the identity)
//!      rec w(x, a, b) = … w(t, a ⊕ l, r ⊕ b) …     (base arms return a ⊕ v ⊕ b)
//! ```
//!
//! A cost transform, on every target: a recursion left as written is as deep as the heap allows, its frames past a budget run on the heap ([A recursion is as deep as the heap allows](../../../documentation/design/compilation/a-recursion-is-as-deep-as-the-heap-allows.md)), so what the rewrite removes is a frame and a return an element, and past the budget a heap frame. It is sound-but-incomplete: outside the recognized envelope it is a no-op, never a miscompile.
//!
//! **The envelope, structural in ANF.** A leaf tail block ends in a call of the recursion, of the function itself or of one bound with it, followed by a chain of combines of one monoid — each reading the answer of the one before it, the call's first, exactly once and in a place the monoid's product takes, every other operand a value from before the call — and returns the chain's last answer; or it ends in a bare tail call of it; or it is a base. The chain is one word `l ⊕ □ ⊕ r` of the monoid, its later links wrapping the earlier: `l₂ ⊕ (l₁ ⊕ □ ⊕ r₁) ⊕ r₂`. Only the combines move across the call, so nothing observable is reordered: Koka's liberal context, whose operands after the hole are values. Every combine leaf of the functions that call one another shares one monoid, and every reference among them stands on a spine.
//!
//! **The answer is of the monoid's carrier, and the type says so.** A combine reads as one only in the arm it stands in, and a base in another arm may answer something else: where a match computes the answer's type, `count(b, n) : Held(b)` adds to a number at `true` and answers a text at `false`, and the worker would combine that text with its sum. So each body's own dispatch, whose result is the function's answer, must state the row's carrier ([`BinderShape`]), as erasure does wherever that type is settled, and a recursion whose dispatch does not is left as written.
//!
//! **The placement rule.** A monoid that commutes folds both sides of every leaf into one accumulator, `a ⊕ l ⊕ r`. One that does not — a sequence's concatenation — threads the left side's accumulator where a leaf has a left side, the right side's where one has a right side, and both where both occur, as Koka's product context does: a builder written `[h, ..f(t)]` takes `a ++ [h]`, and one written `[..f(t), x]` takes `[x] ++ b`.
//!
//! **A function of two truth values is asked what it answers.** A conjunction, `/std`'s or a program's own, is a `match`, and no operation names its monoid: the evaluator of closed calls answers its four pairs, and the function is a monoid where the four are associative, commute and have an identity ([`Answers`]). Its accumulator is combined by calls of it. A carrier of two values is what makes the question finite, so no other carrier's function is asked.
//!
//! **Which operation is a monoid is the oracle's** ([`Semantics::monoid_identity`], [`Semantics::free_monoid_part`]): every scalar monoid commutes, and a sequence's concatenation, with an append as its product by one generator, does not. The licence is associativity and an erasure-stable identity, because nothing here is partial. The rewrite reverses the order the operands are combined in — the written recursion folds them innermost-out, `((v ⊕ kₙ) ⊕ …) ⊕ k₁`, and the worker threads them `k₁` first — so the *partial* results differ even though the total does not. A bounded carrier would need a third condition, monotone definedness, since a reversed order could refuse where the written one computes — a multiplication would turn `((1 * 0) * 2¹⁶) * 2¹⁶` into a trap. `Nat` and `Int` are unbounded at run time ([Nat and Int are an i31 until they outgrow it](../../../documentation/design/arithmetic/nat-and-int-are-an-i31-until-they-outgrow-it.md)), and the `Bool` operations and the concatenations total, so every partial of every order is defined, and a reversed order costs at most the size of what its partials build.

#[cfg(test)]
mod tests;

use {
    super::Evaluator,
    crate::{
        Atom, BinderShape, Block, BlockId, Constant, FreeMonoidPart, Function, FunctionId, Module,
        Operation, Rhs, Semantics, SequenceGrain, SequenceOp, Statement, StatementId, Terminator,
        ValueId, droppable_functions, only_chooses, references,
    },
    curios_common::strongly_connected,
    curios_num::Binary,
    curios_tracing::profile,
    std::collections::{BTreeMap, BTreeSet},
};

/// The monoid a recursion's combines share.
#[derive(Clone, PartialEq, Eq)]
enum Row {
    /// A scalar operation the oracle names a monoid, with its identity. It commutes.
    Scalar {
        operation: Operation,
        identity: Constant,
    },
    /// A function of two truth values whose answers are a commutative monoid's ([`Answers`]), with its identity.
    Answered { by: FunctionId, identity: Constant },
    /// A sequence grain's free monoid: concatenation over the empty sequence. It does not commute.
    Sequence(SequenceGrain),
}

/// One operand of a context's side: a value of the monoid's carrier, or, at a sequence, one element of it.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Piece {
    Whole(Atom),
    Element(Atom),
}

/// The context a chain of combines puts around its hole, `left ⊕ □ ⊕ right`, each side in order.
#[derive(Default)]
struct Context {
    left: Vec<Piece>,
    right: Vec<Piece>,
    /// Whether every link reads the hole as the second argument of a function that only chooses ([`only_chooses`]) and that its first can decide ([`Answers::decided_by_first`]), as `a && □` does: placement below runs the recursion only where that first does not decide, as a tail call. A function that computes may be called and not copied, and its argument is then run whatever its first is.
    decided: bool,
}

/// What a right-hand side computes, read through forwarders.
enum Combination {
    Scalar(Operation),
    /// A call of a function that forwards to no operation, read by what it answers at two truth values.
    Answered(FunctionId),
    Sequence(SequenceOp),
}

/// What a function of two truth values answers, at `false` and `true` of its first and then of its second.
#[derive(Clone, Copy)]
struct Answers([[bool; 2]; 2]);

impl Answers {
    fn of(module: &Module, function: FunctionId) -> Option<Self> {
        let mut evaluator = Evaluator::new(module);
        let mut at = |first, second| evaluator.answers(function, [first, second]);
        Some(Self([
            [at(false, false)?, at(false, true)?],
            [at(true, false)?, at(true, true)?],
        ]))
    }

    fn at(&self, first: bool, second: bool) -> bool {
        self.0[usize::from(first)][usize::from(second)]
    }

    /// The identity, where the answers are a commutative monoid's.
    fn identity(&self) -> Option<bool> {
        const BOTH: [bool; 2] = [false, true];
        let commutes = self.at(false, true) == self.at(true, false);
        let associates = BOTH.iter().all(|&a| {
            BOTH.iter().all(|&b| {
                BOTH.iter()
                    .all(|&c| self.at(self.at(a, b), c) == self.at(a, self.at(b, c)))
            })
        });
        BOTH.into_iter()
            .find(|&unit| BOTH.iter().all(|&a| self.at(unit, a) == a))
            .filter(|_| commutes && associates)
    }

    /// Whether one value of the first decides the answer.
    fn decided_by_first(&self) -> bool {
        self.0.iter().any(|[at_false, at_true]| at_false == at_true)
    }
}

/// What the pass asks of a function or of the module, each asked once and only where a recursion needs it: a rewrite changes no function's answers.
#[derive(Default)]
struct Asked {
    answers: BTreeMap<FunctionId, Option<Answers>>,
    droppable: Option<BTreeMap<FunctionId, Option<BTreeSet<ValueId>>>>,
}

impl Asked {
    fn answers(&mut self, module: &Module, function: FunctionId) -> Option<Answers> {
        *self
            .answers
            .entry(function)
            .or_insert_with(|| Answers::of(module, function))
    }

    /// Whether every call of `function` may be dropped, whatever it is handed.
    fn droppable(&mut self, module: &Module, function: FunctionId) -> bool {
        self.droppable
            .get_or_insert_with(|| droppable_functions(module))
            .get(&function)
            .is_some_and(|given| given.as_ref().is_some_and(BTreeSet::is_empty))
    }
}

impl Row {
    /// The monoid a right-hand side combines in and the context it puts around `hole`, where it is one: a combine of a monoid the oracle names that reads `hole` exactly once, in a place the monoid's product takes, and nothing else in `computed`.
    ///
    /// The corpus combines through concept witnesses and `/sys` (`a + b` is `Add/add(a, b)`, a forwarder onto `Nat/add`, a forwarder onto the intrinsic; `Str/concat` forwards onto `Bytes/concat`), so the resolver is what makes the envelope reach idiomatic code at all; unfolding a pure forwarder chain preserves meaning exactly.
    fn link(
        module: &Module,
        asked: &mut Asked,
        rhs: &Rhs,
        hole: Atom,
        computed: &[Atom],
    ) -> Option<(Row, Context)> {
        let (combination, operands) = match rhs {
            Rhs::Operation {
                operation,
                operands,
            } => (Combination::Scalar(*operation), operands.as_slice()),
            Rhs::Sequence {
                operation,
                operands,
            } => (Combination::Sequence(*operation), operands.as_slice()),
            Rhs::Apply {
                callee: Atom::Function(callee),
                arguments,
            } if arguments.len() == 2 => {
                let combination = match resolve_forwarder(module, *callee, 8) {
                    Some(combination) => combination,
                    None => Combination::Answered(*callee),
                };
                (combination, arguments.as_slice())
            }
            _ => return None,
        };
        let mut holes = operands
            .iter()
            .enumerate()
            .filter(|(_, operand)| **operand == hole)
            .map(|(index, _)| index);
        let (Some(at), None) = (holes.next(), holes.next()) else {
            return None;
        };
        let (before, after) = (&operands[..at], &operands[at + 1..]);
        if before
            .iter()
            .chain(after)
            .any(|operand| computed.contains(operand))
        {
            return None;
        }
        let wholes = |operands: &[Atom]| operands.iter().map(|&k| Piece::Whole(k)).collect();
        match combination {
            Combination::Scalar(operation) => {
                let identity = Semantics::monoid_identity(operation)?;
                let context = Context {
                    left: before
                        .iter()
                        .chain(after)
                        .map(|&k| Piece::Whole(k))
                        .collect(),
                    right: Vec::new(),
                    decided: false,
                };
                Some((
                    Row::Scalar {
                        operation,
                        identity,
                    },
                    context,
                ))
            }
            Combination::Answered(by) => {
                let answers = asked.answers(module, by)?;
                let identity = Constant::Bool(answers.identity()?);
                let context = Context {
                    left: before
                        .iter()
                        .chain(after)
                        .map(|&k| Piece::Whole(k))
                        .collect(),
                    right: Vec::new(),
                    decided: at == 1 && answers.decided_by_first() && only_chooses(module, by),
                };
                Some((Row::Answered { by, identity }, context))
            }
            Combination::Sequence(operation) => {
                let (grain, part) = Semantics::free_monoid_part(operation)?;
                let context = match (part, before, after) {
                    (FreeMonoidPart::Product, _, _) => Context {
                        left: wholes(before),
                        right: wholes(after),
                        decided: false,
                    },
                    (FreeMonoidPart::Append, [], [element]) => Context {
                        left: Vec::new(),
                        right: vec![Piece::Element(*element)],
                        decided: false,
                    },
                    // An append's element is no place the product takes: a hole there keeps the recursion's answer whole, a constructor's context.
                    (FreeMonoidPart::Append, _, _) => return None,
                };
                Some((Row::Sequence(grain), context))
            }
        }
    }

    /// What a binder states where its type is the monoid's carrier. A scalar's is its identity's, and no constant but a truth value and a number is the identity of one ([`Semantics::monoid_identity`]). The shape is not the carrier's alone, a byte and a family that carries nothing being words as a truth value is: a shape is stated of a settled type, one for every arm, which a combine in one arm makes the carrier, and a type a match computes states none.
    fn carrier(&self) -> Option<BinderShape> {
        match self {
            Row::Scalar { identity, .. } | Row::Answered { identity, .. } => match identity {
                Constant::Bool(_) => Some(BinderShape::Immediate),
                Constant::Nat(_) | Constant::Int(_) => Some(BinderShape::Number),
                Constant::Unit
                | Constant::Flt(_)
                | Constant::Byte(_)
                | Constant::Bytes(_)
                | Constant::Handle(_) => None,
            },
            Row::Sequence(SequenceGrain::Bytes) => Some(BinderShape::Bytes),
            Row::Sequence(SequenceGrain::List) => Some(BinderShape::List),
        }
    }

    /// Whether the monoid's operands may be exchanged, so that one accumulator takes both sides.
    fn commutes(&self) -> bool {
        matches!(self, Row::Scalar { .. } | Row::Answered { .. })
    }

    /// The identity, bound by a statement appended to `statements` where it has no constant, as a list has none.
    fn identity(&self, module: &mut Module, statements: &mut Vec<StatementId>) -> Atom {
        match self {
            Row::Scalar { identity, .. } | Row::Answered { identity, .. } => {
                Atom::Constant(module.intern_constant(identity.clone()))
            }
            Row::Sequence(SequenceGrain::Bytes) => {
                Atom::Constant(module.intern_constant(Constant::Bytes(Binary::empty())))
            }
            Row::Sequence(SequenceGrain::List) => {
                sequence(module, statements, SequenceOp::ListBuild, Vec::new())
            }
        }
    }

    /// Whether `atom`, what a base arm answers, is the identity, which the arm's combine drops: a constant equal to it, or an empty list `block` builds.
    fn is_identity(&self, module: &Module, block: &Block, atom: Atom) -> bool {
        match (self, atom) {
            (
                Row::Scalar { identity, .. } | Row::Answered { identity, .. },
                Atom::Constant(constant),
            ) => module.constant(constant) == Some(identity),
            (Row::Sequence(SequenceGrain::Bytes), Atom::Constant(constant)) => matches!(
                module.constant(constant),
                Some(Constant::Bytes( run)) if *run == Binary::empty()
            ),
            (Row::Sequence(SequenceGrain::List), Atom::Value(value)) => {
                block.statements.iter().any(|&statement| {
                    matches!(
                        module.statement(statement),
                        Some(Statement::Let {
                            result,
                            rhs: Rhs::Sequence {
                                operation: SequenceOp::ListBuild,
                                operands,
                            },
                        }) if *result == value && operands.is_empty()
                    )
                })
            }
            _ => false,
        }
    }

    /// The pieces as values of the carrier, in order, each run of consecutive elements built into one sequence by statements appended to `statements`.
    fn values(
        &self,
        module: &mut Module,
        statements: &mut Vec<StatementId>,
        pieces: &[Piece],
    ) -> Vec<Atom> {
        pieces
            .chunk_by(|a, b| matches!((a, b), (Piece::Element(_), Piece::Element(_))))
            .map(|run| match run {
                [Piece::Whole(whole)] => *whole,
                elements => {
                    let elements = elements.iter().map(|piece| match piece {
                        Piece::Element(element) | Piece::Whole(element) => *element,
                    });
                    match self {
                        Row::Sequence(SequenceGrain::List) => sequence(
                            module,
                            statements,
                            SequenceOp::ListBuild,
                            elements.collect(),
                        ),
                        Row::Sequence(SequenceGrain::Bytes) => elements.fold(
                            Atom::Constant(
                                module.intern_constant(Constant::Bytes(Binary::empty())),
                            ),
                            |run, element| {
                                sequence(
                                    module,
                                    statements,
                                    SequenceOp::BytesAppend,
                                    vec![run, element],
                                )
                            },
                        ),
                        Row::Scalar { .. } | Row::Answered { .. } => {
                            unreachable!("a scalar context holds no element")
                        }
                    }
                }
            })
            .collect()
    }

    /// `operands` combined in order by statements appended to `statements`: a chain of the operation at a scalar, one concatenation at a sequence, and the operand itself where there is one.
    fn combine(
        &self,
        module: &mut Module,
        statements: &mut Vec<StatementId>,
        operands: Vec<Atom>,
    ) -> Atom {
        if let [only] = operands.as_slice() {
            return *only;
        }
        match self {
            Row::Scalar { operation, .. } => {
                let mut operands = operands.into_iter();
                let first = operands
                    .next()
                    .expect("a combine has an accumulator to fold into");
                operands.fold(first, |left, right| {
                    let (folded, statement) = module.let_value(
                        None,
                        Rhs::Operation {
                            operation: *operation,
                            operands: vec![left, right],
                        },
                    );
                    statements.push(statement);
                    Atom::Value(folded)
                })
            }
            Row::Answered { by, .. } => {
                let mut operands = operands.into_iter();
                let first = operands
                    .next()
                    .expect("a combine has an accumulator to fold into");
                operands.fold(first, |left, right| {
                    let (folded, statement) = module.let_value(
                        None,
                        Rhs::Apply {
                            callee: Atom::Function(*by),
                            arguments: vec![left, right],
                        },
                    );
                    statements.push(statement);
                    Atom::Value(folded)
                })
            }
            Row::Sequence(SequenceGrain::List) => {
                sequence(module, statements, SequenceOp::ListConcat, operands)
            }
            Row::Sequence(SequenceGrain::Bytes) => {
                sequence(module, statements, SequenceOp::BytesConcat, operands)
            }
        }
    }
}

/// A sequence operation over `operands`, bound by a statement appended to `statements`.
fn sequence(
    module: &mut Module,
    statements: &mut Vec<StatementId>,
    operation: SequenceOp,
    operands: Vec<Atom>,
) -> Atom {
    let (result, statement) = module.let_value(
        None,
        Rhs::Sequence {
            operation,
            operands,
        },
    );
    statements.push(statement);
    Atom::Value(result)
}

/// The operation a binary forwarder chain bottoms out in: a function whose body is exactly one statement over its two parameters in order — the operation itself, or a saturated call to the next forwarder.
fn resolve_forwarder(module: &Module, function: FunctionId, budget: usize) -> Option<Combination> {
    if budget == 0 {
        return None;
    }
    let definition = module.function(function)?;
    let [p0, p1] = definition.params.as_slice() else {
        return None;
    };
    let block = module.block(definition.body)?;
    let [statement] = block.statements.as_slice() else {
        return None;
    };
    let Some(Statement::Let { result, rhs }) = module.statement(*statement) else {
        return None;
    };
    if !matches!(block.terminator, Terminator::Return(atom) if atom == Atom::Value(*result)) {
        return None;
    }
    let forwards = |operands: &[Atom]| operands == [Atom::Value(*p0), Atom::Value(*p1)];
    match rhs {
        Rhs::Operation {
            operation,
            operands,
        } if forwards(operands) => Some(Combination::Scalar(*operation)),
        Rhs::Sequence {
            operation,
            operands,
        } if forwards(operands) => Some(Combination::Sequence(*operation)),
        Rhs::Apply {
            callee: Atom::Function(next),
            arguments,
        } if forwards(arguments) => resolve_forwarder(module, *next, budget - 1),
        _ => None,
    }
}

/// How one leaf tail block ends.
enum Leaf {
    /// `…, a = g(args), b₁ = C₁[a], …, bₙ = Cₙ[bₙ₋₁]; return bₙ` — a call of the recursion closed by a chain of combines, read as one context.
    Combine {
        block: BlockId,
        call: StatementId,
        context: Context,
    },
    /// `a = g(args); return a`.
    Bare { call: StatementId },
    /// Any other returning leaf: its answer goes between the accumulators.
    Base { block: BlockId },
}

/// The accumulators one worker threads, its last parameters: what goes before the answer and what goes after it, each where a leaf of the recursion has that side.
#[derive(Clone, Copy)]
struct Accumulators {
    left: Option<ValueId>,
    right: Option<ValueId>,
}

impl Accumulators {
    fn values(self) -> impl Iterator<Item = ValueId> {
        self.left.into_iter().chain(self.right)
    }
}

/// Rebase every recognized recursion, module-wide.
pub fn rebase_monoid_recursion(module: &mut Module) {
    profile!("rebase_monoid_recursion");
    // Targets: the functions a `Functions` statement binds together (anywhere — item or block), recognized one statement at a time. Collect first; rewriting appends statements and functions but never disturbs another target's blocks.
    let targets: Vec<(StatementId, Vec<FunctionId>)> = module
        .statements()
        .iter()
        .enumerate()
        .filter_map(|(index, slot)| match slot {
            Some(Statement::Functions { functions }) => {
                Some((StatementId(index as u32), functions.clone()))
            }
            _ => None,
        })
        .collect();

    let mut asked = Asked::default();
    for (binding, members) in targets {
        let named: BTreeMap<FunctionId, Vec<FunctionId>> = members
            .iter()
            .map(|&member| (member, references(module, member)))
            .collect();
        // The recursions among them, by what each names as it runs: functions a proof or a type alone tied together are bound together, and what the one answers says nothing of what the other does.
        let recursions = strongly_connected(members.iter().copied(), |member| {
            named[&member]
                .iter()
                .copied()
                .filter(|callee| named.contains_key(callee))
        });
        for recursion in recursions {
            rebase_group(module, binding, &recursion, &named, &mut asked);
        }
    }
}

fn rebase_group(
    module: &mut Module,
    binding: StatementId,
    members: &[FunctionId],
    named: &BTreeMap<FunctionId, Vec<FunctionId>>,
    asked: &mut Asked,
) {
    // Recognize every member's tail spine.
    let Some((row, spines)) = recognize(module, asked, members, named) else {
        return;
    };

    // A recursion every leaf closes under a deciding first operand, `a && f(t)`, is left as written where it may be dropped: placement runs it only where that first does not decide, as a tail call, and the loop that makes ends at the first operand that decides it, where an accumulator would carry the answer to the end.
    let decided = spines.iter().flatten().all(|leaf| match leaf {
        Leaf::Combine { context, .. } => context.decided,
        Leaf::Bare { .. } | Leaf::Base { .. } => true,
    });
    // Its own calls hand what they were handed, so placement runs each as a tail call only where its callee is droppable whatever it is handed.
    if decided
        && members
            .iter()
            .all(|&member| asked.droppable(module, member))
    {
        return;
    }

    // The accumulators every worker threads: one for a monoid that commutes, and for one that does not, the left side's where a leaf has a left side and the right side's where one has a right side.
    let sided = |side: fn(&Context) -> &Vec<Piece>| {
        spines
            .iter()
            .flatten()
            .any(|leaf| matches!(leaf, Leaf::Combine { context, .. } if !side(context).is_empty()))
    };
    let threads = match row.commutes() {
        true => (true, false),
        false => (
            sided(|context| &context.left),
            sided(|context| &context.right),
        ),
    };

    // Every worker is reserved before a body is rewritten, since a member's leaf may call another's.
    let workers: BTreeMap<FunctionId, FunctionId> = members
        .iter()
        .map(|&member| (member, module.reserve_function()))
        .collect();
    for (&member, leaves) in members.iter().zip(spines) {
        let accumulators = split(module, &row, member, workers[&member], threads);
        for leaf in leaves {
            rewrite(module, &row, &workers, accumulators, leaf);
        }
    }

    // Bind the workers beside what is bound there, another recursion's among it.
    let Some(Statement::Functions { functions }) = module.statement(binding) else {
        unreachable!("a recursion's binding is a `Functions` statement")
    };
    let functions = functions.iter().chain(workers.values()).copied().collect();
    module.set_statement(binding, Statement::Functions { functions });
}

/// Split `member` in two. Its wrapper keeps the function's identity: fresh parameters, a new body that seeds each accumulator with the monoid's identity. `worker` takes the original parameters plus the accumulators, which are answered, and the original body.
fn split(
    module: &mut Module,
    row: &Row,
    member: FunctionId,
    worker: FunctionId,
    (threads_left, threads_right): (bool, bool),
) -> Accumulators {
    let accumulators = Accumulators {
        left: threads_left.then(|| module.add_value(Some("acc".into()))),
        right: threads_right.then(|| module.add_value(Some("acc_after".into()))),
    };
    let definition = module.function(member).expect("a split function is live");
    let (body, params) = (definition.body, definition.params.clone());
    let debug_name = definition.debug_name.clone();
    // Both halves are what the split function was, and the termination verdict is the split definition's: re-basing a recursion moves where the accumulators live, never what the recursion is part of or whether it descends.
    let (role, total, lineage) = (definition.role, definition.total, definition.lineage);

    let wrapper_params: Vec<_> = params
        .iter()
        .map(|&param| {
            let name = module
                .value(param)
                .and_then(|value| value.debug_name.clone());
            module.add_value(name)
        })
        .collect();
    let mut wrapper_statements = Vec::new();
    let seed = row.identity(module, &mut wrapper_statements);
    let (call_result, calling) = module.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(worker),
            arguments: wrapper_params
                .iter()
                .map(|&param| Atom::Value(param))
                .chain(accumulators.values().map(|_| seed))
                .collect(),
        },
    );
    wrapper_statements.push(calling);
    let wrapper_body = module.add_block(Block {
        statements: wrapper_statements,
        terminator: Terminator::Return(Atom::Value(call_result)),
    });

    let mut worker_params = params;
    worker_params.extend(accumulators.values());
    let worker_name = debug_name.as_ref().map(|name| format!("{name}@w"));
    module.define_function(
        worker,
        Function {
            lineage,
            debug_name: worker_name,
            params: worker_params,
            body,
            role,
            total,
        },
    );
    module.set_function(
        member,
        Function {
            lineage,
            debug_name,
            params: wrapper_params,
            body: wrapper_body,
            role,
            total,
        },
    );

    accumulators
}

/// Rewrite one leaf of a body its worker now owns, over the accumulators that worker threads.
fn rewrite(
    module: &mut Module,
    row: &Row,
    workers: &BTreeMap<FunctionId, FunctionId>,
    accumulators: Accumulators,
    leaf: Leaf,
) {
    let Accumulators { left, right } = accumulators;
    match leaf {
        Leaf::Combine {
            block,
            call,
            context,
        } => {
            let ahead = module.block(block).and_then(|definition| {
                let position = definition.statements.iter().position(|&s| s == call)?;
                Some(definition.statements[..position].to_vec())
            });
            let mut statements = ahead.expect("a recognized leaf's block holds its call");
            // The context folds into the accumulators ahead of the call, which becomes a tail call to its callee's worker threading them: `a ⊕ l` on the left and `r ⊕ b` on the right, or, where the monoid commutes, `a ⊕ l ⊕ r` in its one accumulator. The chain's own statements are left in no block, and the prune after the rebase drops them.
            let mut threaded = Vec::new();
            if let Some(left) = left {
                let pieces: Vec<Piece> = match row.commutes() {
                    true => context.left.iter().chain(&context.right).copied().collect(),
                    false => context.left,
                };
                let mut operands = vec![Atom::Value(left)];
                operands.extend(row.values(module, &mut statements, &pieces));
                threaded.push(row.combine(module, &mut statements, operands));
            }
            if let Some(right) = right {
                let mut operands = row.values(module, &mut statements, &context.right);
                operands.push(Atom::Value(right));
                threaded.push(row.combine(module, &mut statements, operands));
            }
            let answer = hand(module, workers, call, threaded);
            statements.push(call);
            module.set_block_statements(block, statements);
            module.set_block_terminator(block, Terminator::Return(Atom::Value(answer)));
        }
        Leaf::Bare { call } => {
            hand(
                module,
                workers,
                call,
                accumulators.values().map(Atom::Value).collect(),
            );
        }
        Leaf::Base { block } => {
            let definition = module.block(block).expect("a recognized leaf is a block");
            let Terminator::Return(returned) = definition.terminator else {
                unreachable!("a recognized base returns")
            };
            // The answer goes between the accumulators, `a ⊕ v ⊕ b`, and drops out where it is the identity.
            let answer = (!row.is_identity(module, definition, returned)).then_some(returned);
            let operands: Vec<Atom> = left
                .map(Atom::Value)
                .into_iter()
                .chain(answer)
                .chain(right.map(Atom::Value))
                .collect();
            if operands.is_empty() || operands == [returned] {
                return;
            }
            let mut statements = definition.statements.clone();
            let combined = row.combine(module, &mut statements, operands);
            module.set_block_statements(block, statements);
            module.set_block_terminator(block, Terminator::Return(combined));
        }
    }
}

/// Make `call`, a recognized leaf's, a call of its callee's worker, handed `threaded` after what it hands, and answer what it binds.
fn hand(
    module: &mut Module,
    workers: &BTreeMap<FunctionId, FunctionId>,
    call: StatementId,
    threaded: Vec<Atom>,
) -> ValueId {
    let Some(Statement::Let {
        result,
        rhs:
            Rhs::Apply {
                callee: Atom::Function(callee),
                mut arguments,
            },
    }) = module.statement(call).cloned()
    else {
        unreachable!("a recognized leaf's call is one of a member")
    };
    arguments.extend(threaded);
    module.set_statement(
        call,
        Statement::Let {
            result,
            rhs: Rhs::Apply {
                callee: Atom::Function(workers[&callee]),
                arguments,
            },
        },
    );

    result
}

/// Recognize a recursion's tail spines, one for each of `members`, the functions that call one another, `named` holding what each names: one uniform monoid whose carrier every member answers, and at least one combine leaf among them all.
fn recognize(
    module: &Module,
    asked: &mut Asked,
    members: &[FunctionId],
    named: &BTreeMap<FunctionId, Vec<FunctionId>>,
) -> Option<(Row, Vec<Vec<Leaf>>)> {
    let mut row = None;
    let (spines, answered): (Vec<_>, Vec<_>) = members
        .iter()
        .map(|&member| spine(module, asked, members, (member, &named[&member]), &mut row))
        .collect::<Option<Vec<_>>>()?
        .into_iter()
        .unzip();
    let row = row?;

    // An arm of another type would have its answer combined as one of the carrier's.
    let carrier = row.carrier()?;
    answered
        .iter()
        .all(|&shape| shape == Some(carrier))
        .then_some((row, spines))
}

/// The leaves of the tail spine of `member`, whose region names `named`, and the shape its body's own dispatch is stated at. `row` is the monoid the leaves read so far share. `None` where a leaf closes by another, or where a member is named off the spine.
fn spine(
    module: &Module,
    asked: &mut Asked,
    members: &[FunctionId],
    (member, named): (FunctionId, &[FunctionId]),
    row: &mut Option<Row>,
) -> Option<(Vec<Leaf>, Option<BinderShape>)> {
    let body = module.function(member)?.body;
    let mut leaves = Vec::new();
    let mut spine_calls = 0usize;
    let mut answered = None;

    // Walk the tail chain: a block whose return is the result of a trailing dispatch recurses into its arms; anything else is a leaf.
    let mut work = vec![body];
    let mut seen = BTreeSet::new();
    while let Some(block) = work.pop() {
        if !seen.insert(block) {
            continue;
        }
        let definition = module.block(block)?;
        let Terminator::Return(returned) = definition.terminator else {
            // An exiting or unreachable leaf carries no result to combine.
            continue;
        };

        let last = definition
            .statements
            .last()
            .and_then(|&statement| module.statement(statement).map(|s| (statement, s)));

        // A trailing dispatch whose result the block returns, a right-hand side that owns blocks, each of which answers its result: its arms are tail positions.
        if let Some((_, Statement::Let { result, rhs })) = last
            && returned == Atom::Value(*result)
            && !rhs.sub_blocks().is_empty()
        {
            // The body's own dispatch binds the function's answer, whichever arm gives it.
            if block == body {
                answered = module.value(*result).and_then(|answer| answer.shape);
            }
            work.extend(rhs.sub_blocks());
            continue;
        }

        // Leaf: classify its ending.
        match ending(module, asked, members, definition, returned) {
            Ending::Combine {
                call,
                row: found,
                context,
            } => {
                if *row.get_or_insert_with(|| found.clone()) != found {
                    return None;
                }
                spine_calls += 1;
                leaves.push(Leaf::Combine {
                    block,
                    call,
                    context,
                });
            }
            Ending::Bare { call } => {
                spine_calls += 1;
                leaves.push(Leaf::Bare { call });
            }
            Ending::Base => leaves.push(Leaf::Base { block }),
        }
    }

    // Every reference to a member in the function's whole region must be one of the spine calls: a call off the spine (or a member escaping as a value) declines the transform.
    let recursing = named.iter().filter(|callee| members.contains(callee));
    (recursing.count() == spine_calls).then_some((leaves, answered))
}

/// How a leaf block that returns `returned` ends.
enum Ending {
    Combine {
        call: StatementId,
        row: Row,
        context: Context,
    },
    Bare {
        call: StatementId,
    },
    Base,
}

/// Read a leaf's ending: its last call of a member, and every statement after it a combine of one monoid that reads the answer before it exactly once and nothing else the call or the chain computed. Anything else is a base, and a call of a member it holds is then off the spine, which declines them all.
fn ending(
    module: &Module,
    asked: &mut Asked,
    members: &[FunctionId],
    block: &Block,
    returned: Atom,
) -> Ending {
    let calls_a_member = |&statement: &StatementId| {
        matches!(
            module.statement(statement),
            Some(Statement::Let {
                rhs: Rhs::Apply {
                    callee: Atom::Function(callee),
                    ..
                },
                ..
            }) if members.contains(callee)
        )
    };
    let Some(position) = block.statements.iter().rposition(calls_a_member) else {
        return Ending::Base;
    };
    let call = block.statements[position];
    let Some(Statement::Let { result, .. }) = module.statement(call) else {
        return Ending::Base;
    };

    // The answer each link of the chain reads, and every answer the call and the chain computed, none of which a link may read but the one it is handed.
    let mut hole = Atom::Value(*result);
    let mut computed = vec![hole];
    let mut row: Option<Row> = None;
    let mut context = Context {
        decided: true,
        ..Context::default()
    };
    for statement in &block.statements[position + 1..] {
        let Some(Statement::Let { result, rhs }) = module.statement(*statement) else {
            return Ending::Base;
        };
        let Some((found, link)) = Row::link(module, asked, rhs, hole, &computed) else {
            return Ending::Base;
        };
        if row.as_ref().is_some_and(|row| *row != found) {
            return Ending::Base;
        }
        row = Some(found);
        // A later link wraps the earlier: its left side goes before what the chain has gathered, and its right side after.
        context.left.splice(0..0, link.left);
        context.right.extend(link.right);
        context.decided &= link.decided;
        hole = Atom::Value(*result);
        computed.push(hole);
    }
    if returned != hole {
        return Ending::Base;
    }
    match row {
        Some(row) => Ending::Combine { call, row, context },
        None => Ending::Bare { call },
    }
}
