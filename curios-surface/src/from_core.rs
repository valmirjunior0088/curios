//! The translation of a lowered term back to the surface tree: what a report's term is printed through.
//!
//! The inverse of lowering and elaboration, for a reader standing at one place. A term a report shows is translated here and printed by `print_term`, the printer that formats source, so what a reader is shown is a form the grammar produces: a match as its patterns, a projection by its label, a witness as resolution would restore it. This crate's `core_text` writes what is read about the compiler, a dump and a certifier's refusal, and the term a translation declines.
//!
//! **A translation is whole or it is none.** [`from_core`] hands back a surface term, or `None`: the term is past what a report prints ([`Minting::elides`]), or holds a form no program spells where its reader stands — a declaration the reader reaches by no name, a witness resolution would not put back, a hidden member with no label read off a value, a handle the host minted. The surface tree gains no node for what is left out, and a report that is handed `None` shows the term as the compiler holds it and says so.
//!
//! **Which witnesses a term leaves out is settled before it reaches here.** The elaborator writes a report's term as a program writes it where the reader stands (`curios-elab`'s `written`): a witness resolution puts back there becomes an open slot, and a method projected off one becomes its operator or its call by its path. This walk leaves an open slot out, and declines a witness still standing — a global one, a binder's reference, the reader's own binders among them — since the grammar spells neither. Whether resolution restores a witness is resolution's to say, under the binders, the arms and the definitions it answers by, so nothing here models it.
//!
//! **It reads what the Core printer reads**: the reader's [`Spelling`], which names each global as resolution finds it from where the reader stands ([`Spelling::reached`]) and each binder as the report's rename spells it, and the lexicons of the units in scope, for a nominal family's marks, a structure's fields and a constructor's payload. Binders are labelled through the render's [`Minting`] in the order this walk opens them, which is the order its dry run opened them in.

use {
    super::{
        ELIDED_LITERAL_CHARACTERS, IntrinsicForm, IntrinsicOperand, LiteralEntry, Minting,
        Spelling, intrinsic_form, intrinsic_global, is_literal_one,
    },
    crate::{
        Alternative, Apply, Argument, Arm, Blank, BytesSegment, DefSignature, Dialect, Elements,
        EntryLabel, Field, FieldLabel, Func, FuncParam, FuncType, FuncTypeParam, Guard,
        HeadlessMatch, Infix, Label, Let, LetBinding, LetSignature, ListEntry, Literal, Lowered,
        LoweredElements, LoweredGuard, LoweredInfix, LoweredNumLit, LoweredPattern, LoweredSlot,
        Match, MatchPattern, MatchPatternField, Matrix, MatrixArm, Method, Name, NatLiteral,
        Nested, Node, NumLit, Numeral, Pattern, Printable, Program, Proj, ProofLiteral, Radix, Row,
        Slot, StrLit, StructEntry, StructLit, StructLitEntry, StructMatchPattern, Subterm, Term,
        Transient, Tuple, TupleField, TupleType, TupleTypeParam, WrittenField, WrittenPlace,
        WrittenProj, WrittenStruct, WrittenTuple, member_binder,
    },
    curios_common::{InfixOp, Plicity, Qualifier, recurse, slot_position},
    curios_core::{Bound, Build, Shaped},
    curios_num::{Floating, Natural},
    std::{cell::Cell, rc::Rc},
};

/// `term` as a reader standing where `spelling` does writes it, its binders labelled through `mint`, or `None` where it cannot be written.
pub fn from_core(term: &Lowered, spelling: &Rc<Spelling>, mint: &Minting) -> Option<Term> {
    // A level is no part of what a program writes, so a render asked to show the instances is the compiler's own: the report that asks has found two terms no source tells apart.
    if !spelling.erases_universes() {
        return None;
    }
    let frame = Frame {
        spelling,
        mint,
        witnesses: None,
        inferred: false,
    };

    within_reader(term.clone(), frame, &spelling.reader().witnesses)
}

/// The state the walk threads: the render-constant spelling, the render's mint, and the witness binders in scope.
#[derive(Clone, Copy)]
struct Frame<'a> {
    spelling: &'a Rc<Spelling>,
    mint: &'a Minting,
    /// The innermost witness binder in scope, chained outward. Each node lives on the stack of the arm that opened its binder.
    witnesses: Option<&'a WitnessNode<'a>>,
    /// Whether the term this frame is handed stands where no expected type reaches it: the head of a call or of a projection, a scrutinee. What a checked position would supply is then written, a lambda's parameter types. Read by the node the frame is handed to and by none below it ([`sub`], [`unchecked`]).
    inferred: bool,
}

impl<'a> Frame<'a> {
    /// This frame with `node` innermost in its witness scope.
    fn with_witness<'b>(self, node: &'b WitnessNode<'b>) -> Frame<'b>
    where
        'a: 'b,
    {
        Frame {
            spelling: self.spelling,
            mint: self.mint,
            witnesses: Some(node),
            inferred: self.inferred,
        }
    }

    /// The word a binder or a reference to one is written as.
    fn word(&self, label: &curios_core::Free) -> String {
        self.spelling.label(label)
    }
}

/// How a form of core's one table of intrinsics ([`intrinsic_form`]) has its pieces written, as a tree of the dialect `D`: each term it holds, and each declaration of `/sys` it names. A report writes a Core term's for its reader ([`Frame`]); the printer writes the surface tree `/sys` is built as, each piece as it stands.
pub trait Writer<T, D: Dialect = Program> {
    fn operand(&self, operand: T) -> Option<Term<D>>;

    /// The leave `operand` is written under as a place held for elaboration to fill, where, standing at a hidden position under `mark`, it is one, which a reader leaves out ([`hidden_run`]). Only the program's writer holds one: Curios/Core and a quoted term write every operand as it stands.
    fn held(&self, _mark: Plicity, _operand: &T) -> Option<D::Leave> {
        None
    }

    /// The declaration of `/sys` at `path` ([`intrinsic_global`]), as a name.
    fn sys(&self, path: &str) -> Option<Term<D>>;
}

impl Writer<Lowered> for Frame<'_> {
    fn operand(&self, operand: Lowered) -> Option<Term> {
        sub(operand, *self)
    }

    fn held(&self, mark: Plicity, operand: &Lowered) -> Option<()> {
        restorable(mark, operand).then_some(())
    }

    fn sys(&self, path: &str) -> Option<Term> {
        global(&intrinsic_global(self.spelling.sys(), path), *self)
    }
}

/// One witness binder in scope: its label, whether a reference to it reached the tree, and the binder outside it.
struct WitnessNode<'a> {
    label: curios_core::Free,
    used: Cell<bool>,
    parent: Option<&'a WitnessNode<'a>>,
}

impl<'a> WitnessNode<'a> {
    fn new(label: curios_core::Free, frame: Frame<'a>) -> Self {
        Self {
            label,
            used: Cell::new(false),
            parent: frame.witnesses,
        }
    }
}

/// The witness binders in scope, innermost first.
fn chain<'a>(first: Option<&'a WitnessNode<'a>>) -> impl Iterator<Item = &'a WitnessNode<'a>> {
    std::iter::successors(first, |node| node.parent)
}

/// [`tree`] under the reader's witness binders, outermost first, each node on this stack while the rest of the walk borrows it. A term that refers to one of them is declined, as one referring to a binder the walk opens is: the grammar writes no name beside the witness mark.
fn within_reader(term: Lowered, frame: Frame, binders: &[curios_core::Free]) -> Option<Term> {
    match binders.split_first() {
        None => sub(term, frame),
        Some((label, rest)) => {
            let node = WitnessNode::new(*label, frame);
            let written = within_reader(term, frame.with_witness(&node), rest)?;

            (!node.used.get()).then_some(written)
        }
    }
}

/// A child of the tree, standing where its type is expected, or `None` past what a report prints: the one place the walk is bounded, and the one place its depth is guarded.
fn sub(term: Lowered, frame: Frame) -> Option<Term> {
    placed(term, frame, false)
}

/// [`sub`] for a child no expected type reaches: the head of a call or of a projection, a scrutinee.
fn unchecked(term: Lowered, frame: Frame) -> Option<Term> {
    placed(term, frame, true)
}

fn placed(term: Lowered, frame: Frame, inferred: bool) -> Option<Term> {
    if frame.mint.elides(&term) {
        return None;
    }

    recurse(|| tree(term, Frame { inferred, ..frame }))
}

/// A name as it is written: a path from the root where it leads with a slash, a path from the scope otherwise.
fn named(spelled: &str) -> Term {
    Subterm::Name(name_of(spelled)).into()
}

/// [`named`], as the name itself.
pub fn name_of(spelled: &str) -> Name {
    let (absolute, path) = match spelled.strip_prefix('/') {
        Some(path) => (true, path),
        None => (false, spelled),
    };

    Name::new(absolute, Qualifier::from(path.split('/')))
}

/// A declaration as the reader writes it, or `None` where they write it by no name: one their module cannot reach, or a witness, which has no name a program writes, so one reaching here is one resolution would not put back.
fn global(name: &curios_core::Global, frame: Frame) -> Option<Term> {
    match name {
        curios_core::Global::Authored(_) => Some(named(&frame.spelling.reached(name)?)),
        _ => None,
    }
}

/// A numeral nobody wrote, at its natural width.
fn numeral<D: Dialect>(value: Numeral) -> Term<D> {
    Subterm::NumLit(NumLit {
        value,
        radix: Radix::Dec(0),
    })
    .into()
}

/// A key as the pattern a reader writes it as: the numeral nobody wrote that spells it, at its natural width.
pub fn numeral_pattern<D: Dialect>(value: Numeral) -> MatchPattern<D> {
    MatchPattern::Numeral(NumLit {
        value,
        radix: Radix::Dec(0),
    })
}

/// The two sides of the `a != b` a reader writes, where `term` is one: `Bool/not(a == b)`, which is what the operator elaborates to, or the match that unfolds to, over an `a == b` a report writes by its operator.
fn written_disequality(term: &Lowered, spelling: &Spelling) -> Option<(Lowered, Lowered)> {
    let Node::Core(shape) = &**term else {
        return None;
    };
    let compared = match shape {
        curios_core::Subterm::Apply(curios_core::Apply { head, arguments })
            if named_by(head) == Some(spelling.not()) =>
        {
            let [compared] = &arguments[..] else {
                return None;
            };
            &compared.term
        }
        curios_core::Subterm::Match(curios_core::Match {
            head,
            cases:
                curios_core::Cases::Bool {
                    false_case,
                    true_case,
                },
            ..
        }) if [false_case, true_case].map(literal_bool) == [Some(true), Some(false)] => head,
        _ => return None,
    };
    match &**compared {
        Node::Transient(Transient::Infix(LoweredInfix {
            op: InfixOp::Eql,
            left,
            right,
        })) => Some((left.clone(), right.clone())),
        // An equality holds no proof, so whether its reader states one is never asked.
        Node::Core(curios_core::Subterm::Intrinsic(equality)) => {
            match intrinsic_form(equality.clone(), |_| false) {
                IntrinsicForm::Infix(InfixOp::Eql, left, right) => Some((left, right)),
                _ => None,
            }
        }
        _ => None,
    }
}

/// The operator `&&` or `||` and its two sides, where `term` is the match one unfolds to and its second side is written the same outside the arm it stands in ([`stands_outside`]). One that is not says more than the operator, whose sides know nothing of each other, and is written as the match it is.
fn written_connective(term: &Lowered) -> Option<(InfixOp, &Lowered, &Lowered)> {
    let Node::Core(curios_core::Subterm::Match(curios_core::Match {
        head,
        cases: curios_core::Cases::Bool {
            false_case,
            true_case,
        },
        ..
    })) = &**term
    else {
        return None;
    };
    let (op, second) = match [false_case, true_case].map(literal_bool) {
        [Some(false), None] => (InfixOp::And, true_case),
        [None, Some(true)] => (InfixOp::Or, false_case),
        _ => return None,
    };

    stands_outside(second, head).then_some((op, head, second))
}

/// Whether `side`, an arm of a match on `head`, reads the same outside it: a term `head` holds as an operand, a variable, or a call, a field or an operation over those that leaves no proof out. A proof the reader is not shown may rest on the case the arm is of.
fn stands_outside(side: &Lowered, head: &Lowered) -> bool {
    if head
        .as_intrinsic()
        .is_some_and(|scrutinee| scrutinee.operands().contains(&side))
    {
        return true;
    }
    let stands = |part: &Lowered| recurse(|| stands_outside(part, head));
    match &**side {
        Node::Core(curios_core::Subterm::Var(_)) => true,
        Node::Core(curios_core::Subterm::Intrinsic(operation)) => {
            operation.bound().is_none() && operation.operands().into_iter().all(stands)
        }
        Node::Core(curios_core::Subterm::Proj(projection)) => stands(&projection.head),
        Node::Core(curios_core::Subterm::Apply(call)) => {
            (named_by(&call.head).is_some() || stands(&call.head))
                && call
                    .arguments
                    .iter()
                    .all(|argument| argument.plicity == Plicity::Explicit && stands(&argument.term))
        }
        Node::Core(curios_core::Subterm::Match(_)) => written_connective(side)
            .is_some_and(|(_, first, second)| stands(first) && stands(second)),
        // A quotient and a remainder leave the proof of their divisor to the reader's scope.
        Node::Transient(Transient::Infix(LoweredInfix { op, left, right })) => {
            !matches!(op, InfixOp::Div | InfixOp::Rem) && stands(left) && stands(right)
        }
        _ => false,
    }
}

/// The literal of `Bool` that `term` is.
fn literal_bool(term: &Lowered) -> Option<bool> {
    match term.as_intrinsic() {
        Some(curios_core::Intrinsic::Bool(value)) => Some(*value),
        _ => None,
    }
}

/// The declaration `head` names.
fn named_by(head: &Lowered) -> Option<&curios_core::Global> {
    match &**head {
        Node::Core(curios_core::Subterm::Instance(instance)) => Some(&instance.name),
        Node::Transient(Transient::Name(name)) => Some(name),
        _ => None,
    }
}

fn apply<D: Dialect>(head: Term<D>, arguments: Vec<Argument<D>>) -> Term<D> {
    Subterm::Apply(Apply { head, arguments }).into()
}

fn argument<D: Dialect>(plicity: Plicity, term: Term<D>) -> Argument<D> {
    Argument { term, plicity }
}

/// The form that holds a hidden member's place: `use _`, `@_`.
fn placeholder<D: Dialect>(leave: D::Leave) -> Term<D> {
    Subterm::Held(D::sugar(leave, ())).into()
}

/// One node of the tree: one of Core's shapes, or a form only lowering writes, as the surface writes it.
fn tree(term: Lowered, frame: Frame) -> Option<Term> {
    if let Some((left, right)) = written_disequality(&term, frame.spelling) {
        return Some(infix(
            (),
            InfixOp::Neq,
            sub(left, frame)?,
            sub(right, frame)?,
        ));
    }
    if let Some((op, first, second)) = written_connective(&term) {
        let (first, second) = (first.clone(), second.clone());
        return Some(infix((), op, sub(first, frame)?, sub(second, frame)?));
    }
    match term.into_node() {
        Node::Core(subterm) => written_shape(subterm, frame),
        Node::Transient(transient) => written_transient(transient, frame),
    }
}

/// One of Core's shapes as the surface writes it.
fn written_shape(subterm: curios_core::Subterm<Lowered>, frame: Frame) -> Option<Term> {
    Some(match subterm {
        // A level is implicit in the surface and settles by where the word stands, so a sort is its word.
        curios_core::Subterm::Sort(curios_core::Sort { quality, .. }) => match quality {
            curios_core::Quality::Type => Subterm::Type.into(),
            curios_core::Quality::Prop => Subterm::Prop.into(),
            curios_core::Quality::Param(_) | curios_core::Quality::Meta(_) => Subterm::Sort.into(),
        },
        // An instance is the name it is of, since no source states the levels.
        curios_core::Subterm::Instance(curios_core::Instance { name, .. }) => global(&name, frame)?,
        curios_core::Subterm::Intrinsic(intrinsic) => {
            if let Some(written) = written_strict_order(&intrinsic, frame) {
                return Some(written);
            }
            let form = intrinsic_form(intrinsic, |proof| states(frame.spelling, proof));

            recurse(|| written_intrinsic((), form, &frame))?
        }
        curios_core::Subterm::FuncType(curios_core::FuncType { telescope }) => {
            let marks = telescope.marks();
            let mut params = Vec::with_capacity(telescope.len());
            let output = parameter_types(telescope.cursor(), &marks, frame, &mut params)?;

            Subterm::FuncType(FuncType {
                params: params
                    .into_iter()
                    .map(|param| param.expect("every slot is filled"))
                    .collect(),
                output,
            })
            .into()
        }
        curios_core::Subterm::Func(curios_core::Func { telescope }) => {
            let marks = telescope.marks();
            // A type-former lambda reads as the former it eta-expands, where a program writes that former.
            if let Some(former) = curios_core::former_eta(&telescope)
                && writable_former(&former, telescope.terminal())
            {
                return written_former(former, frame);
            }
            let mut params = Vec::with_capacity(telescope.len());
            let body = lambda_parameters(
                telescope.cursor(),
                &marks,
                frame,
                frame.inferred,
                &mut params,
            )?;

            Subterm::Func(Func {
                params: params
                    .into_iter()
                    .map(|param| param.expect("every slot is filled"))
                    .collect(),
                body,
            })
            .into()
        }
        curios_core::Subterm::Apply(curios_core::Apply { head, arguments }) => {
            apply(unchecked(head, frame)?, call_arguments(arguments, frame)?)
        }
        curios_core::Subterm::TupleType(curios_core::TupleType { telescope }) => {
            let mut fields = Vec::with_capacity(telescope.len());
            let mut labels = Vec::with_capacity(telescope.len());
            let mut cursor = telescope.cursor();
            while let Some(curios_core::Entry {
                hint,
                domain: type_,
                ..
            }) = cursor.entry()
            {
                let label = frame.mint.cursor_label(&cursor);
                labels.push((label, type_.clone()));
                // An unnameable label nothing references is left out, so the field reads the way source wrote it.
                let named = hint.is_some() || cursor.binder_used();
                let word = named.then(|| Label::from(frame.word(&label)));
                fields.push(TupleTypeParam {
                    binder: member_binder(Plicity::Explicit, (), word),
                    func_params: None,
                    type_: sub(type_, frame)?,
                });
                cursor.advance(Lowered::free_var(&label));
            }
            frame.mint.note_tuple_labels(&labels);

            Subterm::TupleType(TupleType { fields }).into()
        }
        curios_core::Subterm::Tuple(curios_core::Tuple { fields }) => {
            labelled_tuple(fields, std::iter::repeat(None), frame)?
        }
        curios_core::Subterm::Proj(curios_core::Proj { head, field }) => {
            let field = written_field(&field, frame)?;

            Subterm::Proj(Proj {
                head: unchecked(head, frame)?,
                field,
            })
            .into()
        }
        // The parameters, then the indices, one call each where the family has both, as its type former is applied at a use site: `Sized(Nat)(1)`.
        curios_core::Subterm::InductType(curios_core::InductType {
            name,
            params,
            indices,
            ..
        }) => {
            let marks = frame
                .spelling
                .nominal_marks(&name, params.len() + indices.len());
            let offset = params.len();
            let mut written = global(&name, frame)?;
            for (group, offset) in [(params, 0), (indices, offset)] {
                if !group.is_empty() {
                    written = apply(written, nominal_arguments(group, marks, offset, frame)?);
                }
            }

            written
        }
        // The constructor called, the type's parameters left to where it stands: `Result/success(42)`.
        curios_core::Subterm::Variant(curios_core::Variant {
            name,
            params,
            tag,
            payload,
            ..
        }) => {
            let constructor = name
                .qualifier()
                .map(|path| curios_core::Global::Authored(path.with(&tag.as_string())))?;
            // The marks a constructor is called by lead with the family's parameters, every one hidden, and end with its payload's.
            let called = frame.spelling.payload_marks(&name, &tag);
            let leading = called.map_or(0, |marks| marks.len().saturating_sub(payload.len()));
            let mark = |slot: usize, otherwise: Plicity| {
                called
                    .and_then(|marks| marks.get(slot))
                    .copied()
                    .unwrap_or(otherwise)
            };
            // Called with no argument where it has no payload, as a program writes one: the bare name is the constructor, and `Option/none()` its value.
            let head = global(&constructor, frame)?;
            // The family's parameters are left to where the value stands, and written where nothing there states them, and where the payload opens with a hidden member: that one stands in the parameters' run, and written alone it would be read as the first of them.
            let opens_hidden =
                !payload.is_empty() && mark(leading, Plicity::Explicit) != Plicity::Explicit;
            let stated = match (frame.inferred || opens_hidden) && params.len() == leading {
                true => params,
                false => Vec::new(),
            };
            let members = stated
                .into_iter()
                .enumerate()
                .map(|(slot, parameter)| (mark(slot, Plicity::Implicit), parameter))
                .chain(
                    payload
                        .into_iter()
                        .enumerate()
                        .map(|(slot, member)| (mark(leading + slot, Plicity::Explicit), member)),
                )
                .collect();

            apply(head, hidden_run(members, &frame)?)
        }
        curios_core::Subterm::StructType(curios_core::StructType { name, params, .. }) => {
            let marks = frame.spelling.nominal_marks(&name, params.len());
            let head = global(&name, frame)?;
            match params.is_empty() {
                true => head,
                false => apply(head, nominal_arguments(params, marks, 0, frame)?),
            }
        }
        curios_core::Subterm::Struct(literal) => written_struct(literal, frame)?,
        curios_core::Subterm::Match(elimination) => written_match(elimination, frame)?,
        curios_core::Subterm::Let(block) => {
            let (bindings, tail) = (block.bindings(), block.tail());
            let labels = frame.mint.scope_labels(tail);
            let terms = labels.iter().map(Lowered::free_var).collect::<Vec<_>>();
            let refs = terms.iter().collect::<Vec<_>>();
            let mut written = Vec::with_capacity(bindings.len());
            for (index, binding) in bindings.iter().enumerate() {
                let type_ = binding.type_().instantiate(&refs[..index]);
                let value = binding.value().instantiate(&refs[..index]);
                written.push(LetBinding {
                    binder: Pattern::Binder(Label::from(frame.word(&labels[index])).into()),
                    signature: LetSignature::Stated(DefSignature::Name {
                        type_: sub(type_, frame)?,
                        body: sub(value, frame)?,
                    }),
                });
            }

            // A program writes a block in a block's tail as its statements continuing.
            Subterm::Let(Let::over(written, sub(tail.open(&refs), frame)?, |_| true)).into()
        }
        curios_core::Subterm::Var(var) => {
            let name = var.as_free()?;
            // A local that stands for a declaration is written as one, or by no name where its reader reaches it by none.
            if let Some(member) = frame.spelling.group_member(name) {
                return global(&member.name, frame);
            }
            // A reference reaching the tree is what keeps a witness binder's name.
            if let Some(node) = chain(frame.witnesses).find(|node| &node.label == name) {
                node.used.set(true);
            }
            named(&frame.word(name))
        }
        // A goal is what a program writes for a term it leaves open, whatever elaboration knows of it.
        curios_core::Subterm::Metavar(_) => Subterm::Goal(()).into(),
    })
}

/// A form only lowering writes as the surface writes it: the form it was lowered from.
fn written_transient(transient: Transient, frame: Frame) -> Option<Term> {
    Some(match transient {
        Transient::Sort(sort) => match sort.form {
            curios_core::SortForm::Type => Subterm::Type.into(),
            curios_core::SortForm::Prop => Subterm::Prop.into(),
            curios_core::SortForm::Sort => Subterm::Sort.into(),
        },
        Transient::Name(name) => global(&name, frame)?,
        // A method named by its path is that path: its concept's, extended by the field's label.
        Transient::Method(Method { concept, field }) => global(
            &curios_core::Global::Authored(concept.qualifier()?.with(&field)),
            frame,
        )?,
        Transient::Tuple(WrittenTuple { fields, names }) => labelled_tuple(fields, names, frame)?,
        Transient::Proj(WrittenProj { head, field }) => Subterm::Proj(Proj {
            head: unchecked(head, frame)?,
            field: match field {
                WrittenField::Label(label) => Field::Label(label.as_str().into()),
                WrittenField::Position(index) => Field::Index(index),
            },
        })
        .into(),
        Transient::Struct(literal) => written_literal(literal, frame)?,
        Transient::NumLit(LoweredNumLit::Number(value)) => numeral(value),
        Transient::NumLit(LoweredNumLit::Character(character)) => {
            Subterm::ProofLiteral(ProofLiteral::Char(character.into())).into()
        }
        Transient::Infix(LoweredInfix { op, left, right }) => {
            infix((), op, sub(left, frame)?, sub(right, frame)?)
        }
        Transient::Derive => Subterm::Derive(()).into(),
        // A sequencing site holds its continuation hoisted and an ascription a type beside a term: no source spells either.
        Transient::Bang(_) | Transient::Ascribed(_) => {
            return None;
        }
        Transient::Matrix(matrix) => written_matrix(matrix, frame)?,
        Transient::Goal(_) => Subterm::Goal(()).into(),
        Transient::Hole(_) => Subterm::Hole(()).into(),
    })
}

/// A match whose patterns are not yet compiled, as the `match` it was lowered from: each arm as its alternatives, each pattern over the names its own row's body binds, beside the guards and the body the first row's opening reads back as — the ones the arm was written with. A match over `()` whose rows write `_`, every one but the last guarded, reads back as the match with no head it was lowered from.
fn written_matrix(matrix: Matrix, frame: Frame) -> Option<Term> {
    let Matrix { head, arms } = matrix;

    let unheaded =
        matches!(&*head, Node::Core(curios_core::Subterm::Tuple(tuple)) if tuple.fields.is_empty());
    let head = unchecked(head, frame)?;
    let arms = arms
        .into_iter()
        .map(|Arm { alternatives }| {
            let mut opening = None;
            let mut alternatives = alternatives
                .iter()
                .map(|row| {
                    let (pattern, guards, opened) = written_row(row, frame)?;
                    opening.get_or_insert((guards, opened));

                    Some(Alternative {
                        pattern,
                        span: None,
                    })
                })
                .collect::<Option<Vec<_>>>()?
                .into_iter();
            let first = alternatives.next()?;
            let (guards, body) = opening?;

            Some(MatrixArm {
                first,
                others: alternatives.collect(),
                guards,
                body,
            })
        })
        .collect::<Option<Vec<_>>>()?;

    if unheaded && let Some(headless) = HeadlessMatch::of_arms(&arms) {
        return Some(Subterm::HeadlessMatch(headless).into());
    }

    Some(Subterm::Match(Match { head, arms }).into())
}

/// A row as a program writes it: its pattern over the names its body binds, each guard over the names written before it, and the body under them all. Every binder is opened once, under one label, so a guard and the body read one name alike.
fn written_row(row: &Row, frame: Frame) -> Option<(MatchPattern, Vec<Guard>, Term)> {
    let scope = row.body();
    let labels = frame.mint.scope_labels(scope);
    let names = labels
        .iter()
        .enumerate()
        .map(
            |(index, label)| match scope.hint(index).is_some() || scope.uses(index) {
                true => Slot::Binder(Label::from(frame.word(label)).into()),
                false => Slot::Wildcard(Blank::default()),
            },
        )
        .collect::<Vec<_>>();
    let opened = labels.iter().map(Lowered::free_var).collect::<Vec<_>>();
    let at = |scope: &curios_core::Scope<curios_core::Many, Lowered, WrittenPlace>,
              place: usize| {
        sub(
            scope.open(&opened[..place].iter().collect::<Vec<_>>()),
            frame,
        )
    };
    let body = at(scope, opened.len())?;

    let mut names = names.into_iter();
    let mut place = row.pattern().binders();
    let wraps = |structure: &curios_core::Mention| frame.spelling.wrapped(structure);
    let written = written_pattern((), row.pattern(), &wraps, &mut names);
    let mut read = Vec::with_capacity(row.guards().len());
    for guard in row.guards() {
        read.push(match guard {
            LoweredGuard::Holds(condition) => Guard::Holds(at(condition, place)?),
            LoweredGuard::Binds { pattern, value, .. } => {
                let value = at(value, place)?;
                place += pattern.binders();

                Guard::Binds {
                    pattern: Box::new(Alternative {
                        pattern: written_pattern((), pattern, &wraps, &mut names),
                        span: None,
                    }),
                    value,
                }
            }
        });
    }

    Some((written, read, body))
}

/// A row's pattern as a program writes it, under `leave`: each binder under the next of `names`, which holds one for each, a wildcard as `_`, and a structure's entries as `wraps` says, whether its one plain field has no name ([`Spelling::wraps`]). What a report names an arm by, and what a reader is shown of a match not yet compiled.
pub fn written_pattern<D: Dialect>(
    leave: D::Leave,
    pattern: &LoweredPattern,
    wraps: &dyn Fn(&curios_core::Mention) -> bool,
    names: &mut dyn Iterator<Item = Slot<D>>,
) -> MatchPattern<D> {
    recurse(|| match pattern {
        LoweredPattern::Binder => next_name(names).into(),
        LoweredPattern::Wildcard(_) => MatchPattern::Wildcard(Blank::default()),
        LoweredPattern::Variant { tag, args, .. } => MatchPattern::Variant {
            tag: tag.as_string().into(),
            args: args
                .iter()
                .map(|(plicity, arg)| (*plicity, written_nested(leave, arg, wraps, names)))
                .collect(),
        },
        LoweredPattern::Tuple(fields) => MatchPattern::Tuple(D::sugar(
            leave,
            fields
                .iter()
                .map(|(label, field)| {
                    written_pattern_field(leave, label.as_ref(), field, wraps, names)
                })
                .collect(),
        )),
        LoweredPattern::Struct {
            head,
            structure,
            fields,
        } => MatchPattern::Struct(D::sugar(
            leave,
            StructMatchPattern {
                head: name_of(head),
                fields: fields
                    .iter()
                    .map(|(plicity, label, field)| {
                        let value = written_pattern(leave, field, wraps, names);
                        let unnamed = *plicity == Plicity::Explicit && wraps(structure);

                        (*plicity, written_pattern_entry(label, unnamed, value))
                    })
                    .collect(),
            },
        )),
        LoweredPattern::Bool(value) => MatchPattern::Bool(*value),
        LoweredPattern::Succ { predecessor, step } => MatchPattern::Successor {
            predecessor: written_slot(*predecessor, names),
            step: NatLiteral(step.clone(), Radix::Dec(0)),
        },
        LoweredPattern::Literal(LoweredNumLit::Number(value)) => MatchPattern::Numeral(NumLit {
            value: value.clone(),
            radix: Radix::Dec(0),
        }),
        LoweredPattern::Literal(LoweredNumLit::Character(character)) => {
            MatchPattern::Char(D::sugar(leave, (*character).into()))
        }
        LoweredPattern::Str(value) => {
            MatchPattern::Str(D::sugar(leave, StrLit::line(value.clone())))
        }
        LoweredPattern::List(elements) => {
            MatchPattern::List(written_elements(leave, elements, wraps, names))
        }
        LoweredPattern::Bytes(elements) => {
            MatchPattern::Bytes(written_elements(leave, elements, wraps, names))
        }
    })
}

/// A pattern where it nests in another, as [`written_pattern`] writes it.
fn written_nested<D: Dialect>(
    leave: D::Leave,
    pattern: &LoweredPattern,
    wraps: &dyn Fn(&curios_core::Mention) -> bool,
    names: &mut dyn Iterator<Item = Slot<D>>,
) -> Nested<D> {
    Nested::of(D::sugar(
        leave,
        written_pattern(leave, pattern, wraps, names).into(),
    ))
}

/// A run's elements as [`written_pattern`] writes each, then its rest where it is open, in the order its binders are counted.
fn written_elements<D: Dialect>(
    leave: D::Leave,
    elements: &LoweredElements,
    wraps: &dyn Fn(&curios_core::Mention) -> bool,
    names: &mut dyn Iterator<Item = Slot<D>>,
) -> Elements<D> {
    match elements {
        LoweredElements::Closed(elements) => Elements::Closed(
            elements
                .iter()
                .map(|element| written_nested(leave, element, wraps, names))
                .collect(),
        ),
        LoweredElements::Open { first, then, rest } => {
            let first = written_nested(leave, first, wraps, names);
            let then = then
                .iter()
                .map(|element| written_nested(leave, element, wraps, names))
                .collect();
            let rest = written_slot(*rest, names);

            Elements::Open { first, then, rest }
        }
    }
}

/// A successor's predecessor or an open run's rest: the next of `names` where it is a binder, and `_` where it is a wildcard.
fn written_slot<D: Dialect>(
    slot: LoweredSlot,
    names: &mut dyn Iterator<Item = Slot<D>>,
) -> Slot<D> {
    match slot {
        LoweredSlot::Binder => next_name(names),
        LoweredSlot::Wildcard => Slot::Wildcard(Blank::default()),
    }
}

/// The next of a row's names: a row's body binds one name for each binder its pattern writes.
fn next_name<D: Dialect>(names: &mut dyn Iterator<Item = Slot<D>>) -> Slot<D> {
    names
        .next()
        .expect("a row binds one name for each binder of its pattern")
}

/// One entry of a structure's pattern as a program writes it, under the label it is written with ([`EntryLabel::beside`]), its field one that has no name where `unnamed`.
fn written_pattern_entry<D: Dialect>(
    label: &EntryLabel,
    unnamed: bool,
    value: MatchPattern<D>,
) -> MatchPatternField<D> {
    let printed = match &value {
        MatchPattern::Binder(binder) => Some(binder.label.as_str()),
        _ => None,
    };
    let label = label.beside(printed, unnamed);

    MatchPatternField {
        label: label.map(|label| Label::from(label.as_str())),
        value: value.into(),
    }
}

/// One field of a tuple's pattern as a program writes it, under the label it is written with.
fn written_pattern_field<D: Dialect>(
    leave: D::Leave,
    label: Option<&FieldLabel>,
    field: &LoweredPattern,
    wraps: &dyn Fn(&curios_core::Mention) -> bool,
    names: &mut dyn Iterator<Item = Slot<D>>,
) -> MatchPatternField<D> {
    MatchPatternField {
        label: label.map(|label| Label::from(label.as_str())),
        value: written_pattern(leave, field, wraps, names).into(),
    }
}

fn infix<D: Dialect>(leave: D::Leave, op: InfixOp, left: Term<D>, right: Term<D>) -> Term<D> {
    Subterm::Infix(D::sugar(leave, Infix { op, left, right })).into()
}

/// The arguments of a call of a `/sys` declaration: the type arguments under their mark, then the written ones.
fn marked<T, D: Dialect>(
    implicits: Vec<T>,
    explicits: Vec<T>,
    writer: &impl Writer<T, D>,
) -> Option<Vec<Argument<D>>> {
    let members = implicits
        .into_iter()
        .map(|term| (Plicity::Implicit, term))
        .chain(explicits.into_iter().map(|term| (Plicity::Explicit, term)))
        .collect();

    hidden_run(members, writer)
}

/// A function type's parameters from `cursor` on, each written into `params` in order, then its output: every entry type under the binders before it, and a witness binder's node in scope for everything after it.
fn parameter_types(
    mut cursor: curios_core::Cursor<'_, Lowered, Lowered>,
    marks: &[Plicity],
    frame: Frame,
    params: &mut Vec<Option<FuncTypeParam>>,
) -> Option<Term> {
    let Some(curios_core::Entry {
        hint,
        domain: type_,
        ..
    }) = cursor.entry()
    else {
        return sub(cursor.body().expect("a cursor past every entry"), frame);
    };
    let label = frame.mint.cursor_label(&cursor);
    let plicity = *marks.get(cursor.args().len())?;
    // A hintless binder is one the compiler minted, so its label is written only where the rest of the telescope refers to it: `(B) -> C` reads as written.
    let named = hint.is_some() || cursor.binder_used();
    let written = sub(type_.clone(), frame)?;
    let slot = params.len();
    params.push(None);
    cursor.advance(Lowered::free_var(&label));

    let (output, named) = match plicity == Plicity::Witness {
        true => {
            let node = WitnessNode::new(label, frame);
            let output =
                recurse(|| parameter_types(cursor, marks, frame.with_witness(&node), params))?;
            // The grammar writes no name beside the witness mark, so a reference resolution would not restore has nothing to refer to.
            if node.used.get() {
                return None;
            }

            (output, false)
        }
        false => (
            recurse(|| parameter_types(cursor, marks, frame, params))?,
            named,
        ),
    };

    params[slot] = Some(FuncTypeParam {
        plicity,
        binder: member_binder(plicity, (), named.then(|| frame.word(&label).into())),
        type_: written,
    });
    Some(output)
}

/// A lambda's parameters from `cursor` on, written into `params`, then its body, a witness binder's node in scope for it. A lambda's witness member is `use _`, as the surface writes it: one the body still refers to by a name resolution would not restore is a term no source spells.
///
/// `annotated` writes each parameter's type beside it: what a lambda needs where no expected type states them. The grammar writes none beside a witness, so a lambda taking one is written only where its type is expected.
fn lambda_parameters(
    mut cursor: curios_core::Cursor<'_, Lowered, Lowered>,
    marks: &[Plicity],
    frame: Frame,
    annotated: bool,
    params: &mut Vec<Option<FuncParam>>,
) -> Option<Term> {
    let Some(curios_core::Entry {
        hint,
        domain: type_,
        ..
    }) = cursor.entry()
    else {
        return sub(cursor.body().expect("a cursor past every entry"), frame);
    };
    let label = frame.mint.cursor_label(&cursor);
    let plicity = *marks.get(cursor.args().len())?;
    // Asked before the cursor moves past the binder it asks about.
    let named = hint.is_some() || cursor.binder_used();
    let word = frame.word(&label);
    let annotation = match (annotated, plicity) {
        (false, _) => None,
        (true, Plicity::Witness) => return None,
        (true, _) => Some(sub(type_.clone(), frame)?),
    };
    let slot = params.len();
    params.push(None);
    cursor.advance(Lowered::free_var(&label));

    let (body, named) = match plicity == Plicity::Witness {
        true => {
            let node = WitnessNode::new(label, frame);
            let body = recurse(|| {
                lambda_parameters(cursor, marks, frame.with_witness(&node), annotated, params)
            })?;
            if node.used.get() {
                return None;
            }

            (body, false)
        }
        false => (
            recurse(|| lambda_parameters(cursor, marks, frame, annotated, params))?,
            named,
        ),
    };

    params[slot] = Some(FuncParam {
        plicity,
        pattern: match named {
            true => Pattern::Binder(Label::from(word).into()),
            false => Pattern::Wildcard(Blank::default()),
        },
        annotation,
    });
    Some(body)
}

/// A call's arguments as a reader writes them, each under its mark: a hidden argument elaboration fills where the reader stands ([`restorable`]) is left out where nothing hidden is written after it in its run, and holds its place as `use _` or `@_` where something is, since hidden members are written in order from the first of their run and a later one written past a slot left out would be read at that slot.
fn call_arguments(
    arguments: Vec<curios_core::Argument<Lowered>>,
    frame: Frame,
) -> Option<Vec<Argument>> {
    let members = arguments
        .into_iter()
        .map(|argument| (argument.plicity, argument.term))
        .collect();

    hidden_run(members, &frame)
}

/// The members of one telescope filled at a site — a call's arguments, an intrinsic's operands — each under its mark as `writer` writes it, by the rule [`call_arguments`] states, a member it holds for elaboration ([`Writer::held`]) left out or holding its place.
fn hidden_run<T, D: Dialect>(
    members: Vec<(Plicity, T)>,
    writer: &impl Writer<T, D>,
) -> Option<Vec<Argument<D>>> {
    let restored = members
        .iter()
        .map(|(plicity, term)| writer.held(*plicity, term))
        .collect::<Vec<_>>();

    // Read from the back: whether a hidden member is written later in the run a position stands in.
    let mut written_after = vec![false; members.len()];
    let mut later = false;
    for (index, (plicity, _)) in members.iter().enumerate().rev() {
        written_after[index] = later;
        later = *plicity != Plicity::Explicit && (later || restored[index].is_none());
    }

    let mut written = Vec::with_capacity(members.len());
    for (((plicity, term), restored), written_after) in
        members.into_iter().zip(restored).zip(written_after)
    {
        match (restored, written_after) {
            (Some(_), false) => {}
            (Some(leave), true) => written.push(argument(plicity, placeholder(leave))),
            (None, _) => written.push(argument(plicity, writer.operand(term)?)),
        }
    }

    Some(written)
}

/// A nominal type's arguments from position `offset` of its declaration on, each marked as the declaration marks it, and a place held for elaboration to fill left out ([`call_arguments`]).
fn nominal_arguments(
    group: Vec<Lowered>,
    marks: Option<&[Plicity]>,
    offset: usize,
    frame: Frame,
) -> Option<Vec<Argument>> {
    let members = group
        .into_iter()
        .enumerate()
        .map(|(index, term)| {
            let mark = match marks {
                Some(marks) => *marks.get(offset + index)?,
                None => Plicity::Explicit,
            };

            Some((mark, term))
        })
        .collect::<Option<Vec<_>>>()?;

    hidden_run(members, &frame)
}

/// Whether a program writes the former a lambda eta-expands: its bare name, where the binders took every argument, or an indexed family at its parameters, which takes its indices in a call of their own. A family at some of its parameters is no call the grammar has — `Result(Error)` for `(A) => Result(Error, A)` — and the lambda is written as it stands. `terminal` is the lambda's body, read through the lambdas a family's other call nests in it.
fn writable_former(former: &curios_core::FormerEta<Lowered>, terminal: &Lowered) -> bool {
    let mut terminal = terminal;
    while let Some(curios_core::Subterm::Func(curios_core::Func { telescope })) = terminal.shape() {
        terminal = telescope.terminal();
    }
    match former {
        curios_core::FormerEta::Intrinsic(_) => true,
        curios_core::FormerEta::Nominal(_, prefix, _) => {
            prefix.is_empty()
                || matches!(
                    terminal.shape(),
                    Some(curios_core::Subterm::InductType(curios_core::InductType { params, indices, .. }))
                        if !indices.is_empty() && prefix.len() == params.len()
                )
        }
    }
}

/// A type former a lambda eta-expands: the name alone where the binders took every argument, the application to what they left otherwise, each argument under the mark the declaration gives it.
fn written_former(former: curios_core::FormerEta<Lowered>, frame: Frame) -> Option<Term> {
    match former {
        curios_core::FormerEta::Intrinsic(path) => {
            global(&intrinsic_global(frame.spelling.sys(), path), frame)
        }
        curios_core::FormerEta::Nominal(name, prefix, arity) => {
            let marks = frame.spelling.nominal_marks(&name, arity);
            let head = global(&name, frame)?;
            match prefix.is_empty() {
                true => Some(head),
                false => Some(apply(head, nominal_arguments(prefix, marks, 0, frame)?)),
            }
        }
    }
}

/// A tuple over `fields`, each under the label `names` gives it in turn where it gives one.
fn labelled_tuple(
    fields: Vec<Lowered>,
    names: impl IntoIterator<Item = Option<String>>,
    frame: Frame,
) -> Option<Term> {
    let fields = fields
        .into_iter()
        .zip(names)
        .map(|(field, name)| {
            Some(TupleField {
                label: name.map(Label::from),
                func_params: None,
                value: sub(field, frame)?,
            })
        })
        .collect::<Option<Vec<_>>>()?;

    Some(Subterm::Tuple(Tuple { fields }).into())
}

/// The field a projection reads, as it is written: a tuple's by its place, and a structure's by its label, or by its place among the plain fields where it has none. A hidden field with no label has no spelling: a position counts the plain ones.
fn written_field(field: &curios_core::Field, frame: Frame) -> Option<Field> {
    match field {
        curios_core::Field::Tuple(index) => Some(Field::Index(*index)),
        curios_core::Field::Struct(structure, slot) => {
            let fields = frame.spelling.structure_fields(structure)?;
            match &fields.get(*slot)?.1 {
                Some(label) => Some(Field::Label(label.as_str().into())),
                None => {
                    slot_position(fields.iter().map(|(mark, _)| *mark), *slot).map(Field::Index)
                }
            }
        }
    }
}

/// An intrinsic as its one table writes it ([`intrinsic_form`]): a declaration of `/sys` named as `writer` names it, a literal as the grammar spells it, an operator and a list under `leave`.
pub fn written_intrinsic<T, D: Dialect>(
    leave: D::Leave,
    form: IntrinsicForm<T>,
    writer: &impl Writer<T, D>,
) -> Option<Term<D>> {
    Some(match form {
        IntrinsicForm::Named(path) => writer.sys(path)?,
        IntrinsicForm::Call {
            path,
            implicits,
            explicits,
        } => {
            let arguments = marked(implicits, explicits, writer)?;
            // A row with no parameters is a constant in `/sys`, named the way a constant is.
            match arguments.is_empty() {
                true => writer.sys(&path)?,
                false => apply(writer.sys(&path)?, arguments),
            }
        }
        IntrinsicForm::Proved {
            path,
            implicits,
            explicits,
            proof,
        } => {
            let mut arguments = marked(implicits, explicits, writer)?;
            arguments.push(argument(Plicity::Implicit, writer.operand(proof)?));

            apply(writer.sys(&path)?, arguments)
        }
        IntrinsicForm::Infix(op, left, right) => {
            infix(leave, op, writer.operand(left)?, writer.operand(right)?)
        }
        IntrinsicForm::Bool(value) => Subterm::Literal(Literal::Bool(value)).into(),
        IntrinsicForm::Nat(value) => numeral(Numeral::Natural(value)),
        IntrinsicForm::NatAbove { tail, floor } => infix(
            leave,
            InfixOp::Add,
            writer.operand(tail)?,
            numeral(Numeral::Natural(floor)),
        ),
        IntrinsicForm::Byte(value) => Subterm::NumLit(NumLit {
            value: Numeral::Natural(Natural::from(value)),
            radix: Radix::Hex(2),
        })
        .into(),
        IntrinsicForm::Int(value) => numeral(Numeral::Integer(value)),
        IntrinsicForm::Flt(value) => written_flt(value, writer)?,
        IntrinsicForm::Bytes(entries) => {
            let segments = entries
                .into_iter()
                .map(|entry| written_segment(leave, entry, writer))
                .collect::<Option<Vec<_>>>()?;

            Subterm::Literal(Literal::Bytes(segments)).into()
        }
        IntrinsicForm::List(entries) => {
            let entries = entries
                .into_iter()
                .map(|entry| {
                    Some(match entry {
                        LiteralEntry::Spread(run) => ListEntry::Spread(writer.operand(run)?),
                        LiteralEntry::Item(item) => ListEntry::Elem(writer.operand(item)?),
                        // A list holds no packed atom.
                        LiteralEntry::Byte(_) => {
                            return None;
                        }
                    })
                })
                .collect::<Option<Vec<_>>>()?;

            Subterm::Literal(Literal::List(D::sugar(leave, entries))).into()
        }
        // A token the host minted, which no source spells.
        IntrinsicForm::Handle(_) => return None,
    })
}

/// One entry of a packed literal: a constant atom as the numeral it is written by, a term's atom, or a spread.
fn written_segment<T, D: Dialect>(
    leave: D::Leave,
    entry: LiteralEntry<T>,
    writer: &impl Writer<T, D>,
) -> Option<BytesSegment<D>> {
    Some(match entry {
        LiteralEntry::Byte(byte) => written_byte(byte),
        LiteralEntry::Item(item) => BytesSegment::Atom(writer.operand(item)?),
        LiteralEntry::Spread(run) => BytesSegment::Spread(D::sugar(leave, writer.operand(run)?)),
    })
}

/// A constant byte of a packed literal, as the numeral it is written by.
fn written_byte<D: Dialect>(byte: u8) -> BytesSegment<D> {
    BytesSegment::Atom(
        Subterm::NumLit(NumLit {
            value: Numeral::Natural(Natural::from(byte)),
            radix: Radix::Hex(0),
        })
        .into(),
    )
}

/// A `Flt` as what reads back as it, bit for bit: the literal where one spells it, and any other NaN as the call building it from its bytes.
fn written_flt<T, D: Dialect>(value: Floating, writer: &impl Writer<T, D>) -> Option<Term<D>> {
    let spelled =
        value.is_finite() || !value.is_nan() || value.abs().to_bits() == Floating::nan().to_bits();
    if spelled {
        return Some(Subterm::Literal(Literal::Flt(value.into())).into());
    }

    let bytes = value
        .to_le_bytes()
        .as_bytes()
        .iter()
        .map(|byte| written_byte(*byte))
        .collect();

    Some(apply(
        writer.sys("Flt/of_le_bytes")?,
        vec![argument(
            Plicity::Explicit,
            Subterm::Literal(Literal::Bytes(bytes)).into(),
        )],
    ))
}

/// Whether a reader of `spelling` must write `proof`, the proof an intrinsic holds of its bound, to write the intrinsic: where the spelling states proofs (axis (i)) and the proof is no place left to elaboration ([`left_to_elaboration`]).
pub fn states<T: Printable>(spelling: &Spelling, proof: &T) -> bool {
    spelling.states_proofs() && !left_to_elaboration(proof)
}

/// Whether `proof`, the proof an intrinsic holds of its bound, is a place left to elaboration: a held place, which a proof elaboration proves again where the reader stands was settled into, or the slot of an argument left out that elaboration never filled, which the program left to it as the operator and the bare call do; a goal the program wrote there is stated, as it was written.
pub fn left_to_elaboration<T: Printable>(proof: &T) -> bool {
    proof.is_lowered_hole()
        || matches!(
            proof.shape(),
            Some(curios_core::Subterm::Metavar(curios_core::Metavar {
                origin: curios_core::MetavarOrigin::Hole | curios_core::MetavarOrigin::Implicit(_),
                ..
            }))
        )
}

/// `a + 1 <= b` as the `a < b` a reader writes, where `a + 1` is written by the operator ([`written_successor_bound`]). `None` for any other comparison, which the table writes.
fn written_strict_order(intrinsic: &curios_core::Intrinsic<Lowered>, frame: Frame) -> Option<Term> {
    let (below, bound) = written_successor_bound(intrinsic)?;
    Some(infix(
        (),
        InfixOp::Lt,
        sub(below.clone(), frame)?,
        sub(bound.clone(), frame)?,
    ))
}

/// The two sides of `a + 1 <= b` at `Nat` or `Int` where `a + 1` is written by the operator: the one strict order the table ([`intrinsic_form`]) cannot read, since the operator is a node of lowering's alone. `/std/Nat/lt` and `/std/Int/lt` write their successor so, and a fact read off one is stated through it.
fn written_successor_bound(
    intrinsic: &curios_core::Intrinsic<Lowered>,
) -> Option<(&Lowered, &Lowered)> {
    let (curios_core::Intrinsic::NatLe(left, bound) | curios_core::Intrinsic::IntLe(left, bound)) =
        intrinsic
    else {
        return None;
    };
    let Node::Transient(Transient::Infix(LoweredInfix {
        op: InfixOp::Add,
        left: below,
        right: step,
    })) = &**left
    else {
        return None;
    };
    is_literal_one(step).then_some((below, bound))
}

/// The operator a reader of `spelling` reads at the head of `term`, as a report writes it: lowering's own, the `!=` over lowering's `==` and the `<` over its `+ 1`, which a report writes where the table cannot read them, or the one the table writes an intrinsic by ([`intrinsic_form`]). `None` where the head is no operator.
pub fn written_operator(term: &Lowered, spelling: &Spelling) -> Option<InfixOp> {
    if written_disequality(term, spelling).is_some() {
        return Some(InfixOp::Neq);
    }
    if let Some((op, ..)) = written_connective(term) {
        return Some(op);
    }
    match &**term {
        Node::Transient(Transient::Infix(LoweredInfix { op, .. })) => Some(*op),
        Node::Core(curios_core::Subterm::Intrinsic(intrinsic)) => {
            if written_successor_bound(intrinsic).is_some() {
                return Some(InfixOp::Lt);
            }
            match intrinsic_form(intrinsic.clone(), |proof| states(spelling, proof)) {
                IntrinsicForm::Infix(op, ..) => Some(op),
                _ => None,
            }
        }
        _ => None,
    }
}

/// Whether `member`, standing at a hidden position under `mark`, is a place held for elaboration to fill. At a `use` position it is an open witness slot, which is what a witness resolution puts back where the reader stands was settled into before the term reached here, and what a goal still open is; at an `@` position it is a hole, which is what `@_` lowers to and what a proof elaboration fills again where the reader stands was settled into.
fn restorable(mark: Plicity, member: &Lowered) -> bool {
    let origin = match &**member {
        Node::Core(curios_core::Subterm::Metavar(curios_core::Metavar { origin, .. })) => origin,
        Node::Transient(Transient::Hole(_)) => &curios_core::MetavarOrigin::Hole,
        _ => return false,
    };
    matches!(
        (mark, origin),
        (Plicity::Witness, curios_core::MetavarOrigin::Witness(_))
            | (Plicity::Implicit, curios_core::MetavarOrigin::Hole)
    )
}

/// A structure's literal as it was written: its head, its spread, and each entry as it was written. One whose head was applied holds the arguments with no mark, which is no form to write back.
fn written_literal(literal: WrittenStruct, frame: Frame) -> Option<Term> {
    let WrittenStruct {
        name,
        params,
        spread,
        entries,
    } = literal;
    if !params.is_empty() {
        return None;
    }
    let Subterm::Name(head) = global(&name, frame)?.into_subterm() else {
        unreachable!("a declaration is written as a name");
    };
    let spread = match spread {
        Some(base) => Some(sub(base, frame)?),
        None => None,
    };
    let wraps = frame.spelling.wraps(&name);
    let entries = entries
        .into_iter()
        .map(|(entry, value)| {
            let value = sub(value, frame)?;
            let labelled = |label: EntryLabel, unnamed: bool| TupleField {
                label: label
                    .beside(value.bare_name().map(Name::last), unnamed)
                    .map(|label| Label::from(label.as_str())),
                func_params: None,
                value: value.clone(),
            };

            Some(match entry {
                StructEntry::Field(label) => StructLitEntry::Field(labelled(label, wraps)),
                StructEntry::Implicit(label) => StructLitEntry::Implicit(labelled(label, false)),
                StructEntry::Use => StructLitEntry::Use(value),
            })
        })
        .collect::<Option<Vec<_>>>()?;

    Some(
        Subterm::StructLit(StructLit {
            head,
            params: None,
            spread,
            entries,
        })
        .into(),
    )
}

/// A structure's literal: its head, then every field under the mark and the name its declaration gives it, a plain field that has none as its value alone, and a `use` field as a call's witness argument is written — except a text or a character, which is the literal it stands for.
fn written_struct(literal: curios_core::Struct<Lowered>, frame: Frame) -> Option<Term> {
    let curios_core::Struct {
        name,
        params,
        fields,
        ..
    } = literal;
    if let Some(literal) = frame.spelling.certified_literal(&name, &fields) {
        // A report quotes a text past what it prints whole by its head and counts the rest, which no literal spells.
        let elided = match &literal {
            ProofLiteral::Str(text) => text.value.chars().count() > ELIDED_LITERAL_CHARACTERS,
            ProofLiteral::Char(_) => false,
        };

        return (!elided).then(|| Subterm::ProofLiteral(literal).into());
    }
    let Subterm::Name(head) = global(&name, frame)?.into_subterm() else {
        unreachable!("a declaration is written as a name");
    };

    let declared = frame.spelling.structure_fields(&name);
    let slot = |slot: usize| declared.and_then(|declared| declared.get(slot));
    let label = |index: usize| slot(index).and_then(|(_, label)| label.clone());
    let marks = (0..fields.len())
        .map(|index| slot(index).map_or(Plicity::Explicit, |(mark, _)| *mark))
        .collect::<Vec<_>>();
    let restored = fields
        .iter()
        .zip(&marks)
        .map(|(field, mark)| restorable(*mark, field))
        .collect::<Vec<_>>();
    // Which `use` entries are written is the rule a call's arguments follow ([`call_arguments`]), since they have no name; an `@` one names its field and holds no other's place.
    let mut written_after = vec![false; fields.len()];
    let mut later = false;
    for index in (0..fields.len()).rev() {
        written_after[index] = later && marks[index] == Plicity::Witness;
        later = match marks[index] {
            Plicity::Explicit => false,
            Plicity::Implicit => later,
            Plicity::Witness => later || !restored[index],
        };
    }

    let mut entries = Vec::with_capacity(fields.len());
    for (index, field) in fields.into_iter().enumerate() {
        let entry = |label: Option<String>, value: Term| TupleField {
            label: label.map(Label::from),
            func_params: None,
            value,
        };
        match (marks[index], restored[index], written_after[index]) {
            (_, true, false) => {}
            (Plicity::Witness, true, true) => entries.push(StructLitEntry::Use(placeholder(()))),
            (Plicity::Witness, false, _) => {
                entries.push(StructLitEntry::Use(sub(field, frame)?));
            }
            (Plicity::Implicit, ..) => {
                entries.push(StructLitEntry::Implicit(entry(
                    label(index),
                    sub(field, frame)?,
                )));
            }
            (Plicity::Explicit, ..) => {
                entries.push(StructLitEntry::Field(entry(
                    label(index),
                    sub(field, frame)?,
                )));
            }
        }
    }

    // Where no expected type states the structure's parameters the head is applied to them, as a program pins them: `Gcd(a, b) { … }`.
    let params = match frame.inferred && !params.is_empty() {
        true => {
            let marks = frame.spelling.nominal_marks(&name, params.len());

            Some(nominal_arguments(params, marks, 0, frame)?)
        }
        false => None,
    };

    Some(
        Subterm::StructLit(StructLit {
            head,
            params,
            spread: None,
            entries,
        })
        .into(),
    )
}

/// What a binder a scope opened is written as: its name, or `_` where the compiler minted it with none and `body` never refers to it.
fn binder(label: &curios_core::Free, body: &Lowered, frame: Frame) -> Slot {
    match label.hint().is_some() || body.mentions_free(label) {
        true => Slot::Binder(Label::from(frame.word(label)).into()),
        false => Slot::Wildcard(Blank::default()),
    }
}

/// An elimination as the `match` that lowers to it: each case as the pattern a program writes it by. Its goal is what the position it stands in supplies, so it is not written.
fn written_match(elimination: curios_core::Match<Lowered>, frame: Frame) -> Option<Term> {
    use curios_core::{Carrier, Cases, Keys};

    let curios_core::Match { head, cases, .. } = elimination;
    let open =
        |labels: &[curios_core::Free]| labels.iter().map(Lowered::free_var).collect::<Vec<_>>();

    let head = unchecked(head, frame)?;
    let arms = match cases {
        Cases::Bool {
            false_case,
            true_case,
        } => vec![
            MatrixArm::of(MatchPattern::Bool(true), sub(true_case, frame)?),
            MatrixArm::of(MatchPattern::Bool(false), sub(false_case, frame)?),
        ],
        // A dispatch by value: a numeral an arm, and the fallthrough it is required to have.
        Cases::Switch { keys, default } => {
            // A byte's key is written as a program writes a byte, in hexadecimal.
            let radix = match keys {
                Keys::Byte(_) => Radix::Hex(2),
                Keys::Nat(_) | Keys::Int(_) => Radix::Dec(0),
            };
            let mut arms = Vec::new();
            for (value, body) in Numeral::of_keys(&keys) {
                arms.push(MatrixArm::of(
                    MatchPattern::Numeral(NumLit { value, radix }),
                    sub(body.clone(), frame)?,
                ));
            }
            arms.push(MatrixArm::of(
                MatchPattern::Wildcard(Blank::default()),
                sub(default, frame)?,
            ));

            arms
        }
        Cases::Induct { cases, default, .. } => {
            let mut arms = Vec::with_capacity(cases.len());
            for (tag, case) in cases {
                let labels = frame.mint.arm_labels(&case);
                let terms = open(&labels);
                let body = case.open(&terms.iter().collect::<Vec<_>>());
                let args = labels
                    .iter()
                    .enumerate()
                    .map(|(slot, label)| {
                        let mark = *case.plicities().get(slot)?;

                        Some((mark, Nested::Slot(binder(label, &body, frame))))
                    })
                    .collect::<Option<Vec<_>>>()?;
                arms.push(MatrixArm::of(
                    MatchPattern::Variant {
                        tag: tag.as_string().into(),
                        args,
                    },
                    sub(body, frame)?,
                ));
            }
            // The fallthrough a match may end in, standing for every constructor it does not name.
            if let Some(default) = default {
                arms.push(MatrixArm::of(
                    MatchPattern::Wildcard(Blank::default()),
                    sub(default, frame)?,
                ));
            }

            arms
        }
        Cases::FreeMonoid { carrier } => match carrier {
            Carrier::Nat {
                empty_case,
                cons_case,
            } => {
                let labels = frame.mint.scope_labels(&cons_case);
                let terms = open(&labels);
                let ([predecessor], [opened]) = (&labels[..], &terms[..]) else {
                    return None;
                };
                let body = cons_case.open(&[opened]);
                let succ = MatchPattern::Successor {
                    predecessor: binder(predecessor, &body, frame),
                    step: NatLiteral(Natural::one(), Radix::Dec(0)),
                };

                vec![
                    MatrixArm::of(
                        numeral_pattern(Numeral::Natural(Natural::zero())),
                        sub(empty_case, frame)?,
                    ),
                    MatrixArm::of(succ, sub(body, frame)?),
                ]
            }
            Carrier::Bytes {
                empty_case,
                cons_case,
            } => {
                let labels = frame.mint.scope_labels(&cons_case);
                let terms = open(&labels);
                let ([first, rest], [peeled, remaining]) = (&labels[..], &terms[..]) else {
                    return None;
                };
                let body = cons_case.open(&[peeled, remaining]);
                let atom = Elements::cons(binder(first, &body, frame), binder(rest, &body, frame));

                vec![
                    MatrixArm::of(
                        MatchPattern::Bytes(Elements::Closed(Vec::new())),
                        sub(empty_case, frame)?,
                    ),
                    MatrixArm::of(MatchPattern::Bytes(atom), sub(body, frame)?),
                ]
            }
            Carrier::List {
                empty_case,
                cons_case,
                ..
            } => {
                let labels = frame.mint.scope_labels(&cons_case);
                let terms = open(&labels);
                let ([first, rest], [peeled, remaining]) = (&labels[..], &terms[..]) else {
                    return None;
                };
                let body = cons_case.open(&[peeled, remaining]);
                let cons = Elements::cons(binder(first, &body, frame), binder(rest, &body, frame));

                vec![
                    MatrixArm::of(
                        MatchPattern::List(Elements::Closed(Vec::new())),
                        sub(empty_case, frame)?,
                    ),
                    MatrixArm::of(MatchPattern::List(cons), sub(body, frame)?),
                ]
            }
        },
    };

    Some(Subterm::Match(Match { head, arms }).into())
}
