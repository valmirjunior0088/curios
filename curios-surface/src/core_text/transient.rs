//! The forms only lowering writes, as a reader is shown them: each in the program's spelling it was read from, which a shown tree holds under its leave. Curios/Core spells Core alone, and a whole write is of Core, whose term holds none of them, so Curios/Core's own tree is never handed one.
//!
//! An operator is its operator, a numeral elaboration has not settled its numeral, a `!` site the rest of its region called over the action's result, `k(action!)`, an ascription the term and its type bracketed, the body a derived witness asks for `derive`, a hole and a goal `?`, a written sort its word, a name resolution has not settled the name, and a concept's method named by its path that path. A match before its patterns are compiled is the match it was written as, each pattern over the names its row's body binds, and a match over `()` whose rows write `_`, every one but the last guarded, the match with no head it was lowered from. The written states are the forms they were written as: a projection by its label or its place, a tuple under its labels, a structure's literal with its spread and its entries.

use {
    super::{call, nominal_arguments, tree, word, written_numeral},
    crate::{
        Alternative, Ascribed, Bang, EntryLabel, Frame, Lowered, LoweredGuard, LoweredInfix,
        LoweredNumLit, Matrix, MatrixArm, Method, Node, ProofLiteral, Rendered, Row, StructEntry,
        StructLit, StructLitEntry, Transient, TupleField, WrittenField, WrittenPlace, WrittenProj,
        WrittenStruct, WrittenTuple, name_of, sub, written_pattern,
    },
    curios_common::Plicity,
    curios_core::{Build, Global, Many, Mention, Scope, SortForm, Subterm},
};

/// A form only lowering writes, as a reader is shown it.
pub fn transient_written<D: Rendered>(transient: Transient, frame: Frame<'_, D>) -> crate::Term<D> {
    let Some(leave) = D::leave() else {
        unreachable!(
            "Curios/Core's own tree is written of Core, whose term holds no form only lowering writes"
        );
    };
    match transient {
        Transient::Infix(LoweredInfix { op, left, right }) => {
            tree(crate::Subterm::Infix(D::sugar(
                leave,
                crate::Infix {
                    op,
                    left: sub(left, frame),
                    right: sub(right, frame),
                },
            )))
        }
        Transient::NumLit(LoweredNumLit::Number(value)) => written_numeral(value),
        Transient::NumLit(LoweredNumLit::Character(character)) => tree(
            crate::Subterm::ProofLiteral(D::sugar(leave, ProofLiteral::Char(character.into()))),
        ),
        // The rest of the region called over the action's result, as the `!` it is: `k(action!)`.
        Transient::Bang(Bang {
            action,
            continuation,
        }) => call(
            sub(continuation, frame),
            vec![crate::Argument {
                term: tree(crate::Subterm::Bang(D::sugar(leave, sub(action, frame)))),
                plicity: Plicity::Explicit,
            }],
        ),
        // No surface form states a type beside a bare term, so a reader is shown the pair bracketed.
        Transient::Ascribed(Ascribed { term, type_ }) => tree(crate::Subterm::Form(D::ascribed(
            leave,
            sub(term, frame),
            sub(type_, frame),
        ))),
        Transient::Derive => tree(crate::Subterm::Derive(D::sugar(leave, ()))),
        Transient::Hole(_) => tree(crate::Subterm::Hole(D::sugar(leave, ()))),
        Transient::Goal(_) => tree(crate::Subterm::Goal(D::sugar(leave, ()))),
        Transient::Sort(sort) => tree(sort_word(sort.form)),
        Transient::Name(name) => frame.global(&name),
        Transient::Method(Method { concept, field }) => word(match concept.qualifier() {
            Some(concept) => frame
                .spelling
                .symbol(&Global::Authored(concept.with(&field))),
            None => format!("{}/{field}", frame.spelling.symbol(&concept)),
        }),
        Transient::Matrix(matrix) => matrix_written(matrix, frame, leave),
        Transient::Proj(projection) => written_projection(projection, frame, leave),
        Transient::Tuple(tuple) => written_tuple(tuple, frame, leave),
        Transient::Struct(literal) => written_literal(literal, frame, leave),
    }
}

/// A match as it was written: its head, then each arm as its alternatives over the names their rows' bodies bind, and the guards and the body the first row's opening is. A match over `()` whose rows write an unnamed `_`, every one but the last guarded, is the match with no head it was lowered from.
fn matrix_written<D: Rendered>(
    Matrix { head, arms }: Matrix,
    frame: Frame<'_, D>,
    leave: D::Leave,
) -> crate::Term<D> {
    let unheaded = matches!(&*head, Node::Core(Subterm::Tuple(tuple)) if tuple.fields.is_empty());
    let arms = arms
        .iter()
        .map(|arm| {
            let mut opening = None;
            let mut alternatives = arm
                .alternatives
                .iter()
                .map(|row| {
                    let (pattern, guards, body) = row_read_back(row, frame, leave);
                    opening.get_or_insert((guards, body));

                    Alternative {
                        pattern,
                        span: None,
                    }
                })
                .collect::<Vec<_>>()
                .into_iter();
            let first = alternatives
                .next()
                .expect("an arm writes at least one alternative");
            let (guards, body) = opening.expect("an arm writes at least one alternative");

            MatrixArm {
                first,
                others: alternatives
                    .map(|alternative| D::sugar(leave, alternative))
                    .collect(),
                guards: guards
                    .into_iter()
                    .map(|guard| D::sugar(leave, guard))
                    .collect(),
                body,
            }
        })
        .collect::<Vec<_>>();

    if unheaded && let Some(headless) = crate::HeadlessMatch::of_arms(&arms) {
        return tree(crate::Subterm::HeadlessMatch(D::sugar(leave, headless)));
    }

    tree(crate::Subterm::Match(crate::Match {
        head: sub(head, frame),
        arms,
    }))
}

/// The labels of a row's binders, as a reader is shown them: each binder's word where its label hints one or `scope` reads it, `_` otherwise.
fn row_binders<D: Rendered>(
    scope: &Scope<Many, Lowered, WrittenPlace>,
    labels: &[curios_core::Free],
    frame: Frame<'_, D>,
) -> Vec<crate::Slot<D>> {
    labels
        .iter()
        .enumerate()
        .map(|(index, label)| {
            let named = label.hint().is_some() || scope.uses(index);
            crate::Slot::of(
                Vec::new(),
                named.then(|| crate::Label::from(frame.spelling.label(label))),
            )
        })
        .collect()
}

/// A row as a reader is shown it: its pattern over the names its body binds, each guard over the names written before it, and the body under them all — every binder opened once, under one label, as [`row_binders`] names them, so a guard and the body read one name alike.
fn row_read_back<D: Rendered>(
    row: &Row,
    frame: Frame<'_, D>,
    leave: D::Leave,
) -> (crate::MatchPattern<D>, Vec<crate::Guard<D>>, crate::Term<D>) {
    let labels = frame.labels(row.body().label_iter());
    let mut names = row_binders(row.body(), &labels, frame).into_iter();
    let opened = labels.iter().map(Lowered::free_var).collect::<Vec<_>>();
    let at = |scope: &Scope<Many, Lowered, WrittenPlace>, place: usize| {
        sub(
            scope.open(&opened[..place].iter().collect::<Vec<_>>()),
            frame,
        )
    };
    let body = at(row.body(), opened.len());

    let mut place = row.pattern().binders();
    let wraps = |structure: &Mention| frame.spelling.wrapped(structure);
    let written = written_pattern(leave, row.pattern(), &wraps, &mut names);
    let guards = row
        .guards()
        .iter()
        .map(|guard| match guard {
            LoweredGuard::Holds(condition) => crate::Guard::Holds(at(condition, place)),
            LoweredGuard::Binds { pattern, value, .. } => {
                let value = at(value, place);
                place += pattern.binders();

                crate::Guard::Binds {
                    pattern: Box::new(Alternative {
                        pattern: written_pattern(leave, pattern, &wraps, &mut names),
                        span: None,
                    }),
                    value,
                }
            }
        })
        .collect();

    (written, guards, body)
}

/// A projection as it was written: by its label, or by its place among the plain fields.
fn written_projection<D: Rendered>(
    WrittenProj { head, field }: WrittenProj,
    frame: Frame<'_, D>,
    leave: D::Leave,
) -> crate::Term<D> {
    tree(crate::Subterm::Proj(crate::Proj {
        head: sub(head, frame),
        field: match field {
            WrittenField::Label(label) => {
                crate::Field::Label(D::sugar(leave, crate::Label::from(label.as_str())))
            }
            WrittenField::Position(index) => crate::Field::Index(index),
        },
    }))
}

/// A tuple as it was written: each field's value, under its label where it was written with one.
fn written_tuple<D: Rendered>(
    WrittenTuple { fields, names }: WrittenTuple,
    frame: Frame<'_, D>,
    leave: D::Leave,
) -> crate::Term<D> {
    let fields = fields
        .into_iter()
        .zip(names)
        .map(|(field, name)| TupleField {
            label: name.map(|name| D::sugar(leave, crate::Label::from(name))),
            func_params: None,
            value: sub(field, frame),
        })
        .collect();

    tree(crate::Subterm::Tuple(crate::Tuple { fields }))
}

/// A structure's literal as it was written: its head, its arguments where it was applied, its spread, and each entry under the mark and the label it was written with.
fn written_literal<D: Rendered>(
    WrittenStruct {
        name,
        params,
        spread,
        entries,
    }: WrittenStruct,
    frame: Frame<'_, D>,
    leave: D::Leave,
) -> crate::Term<D> {
    let head = match frame.global(&name).as_subterm() {
        crate::Subterm::Name(head) => head.clone(),
        // A head the shown spelling writes as a token is a literal's head no grammar reads, written as that token.
        _ => name_of(&frame.spelling.symbol(&name)),
    };
    let marks = frame.spelling.nominal_marks(&name, params.len());
    let params = (!params.is_empty()).then(|| nominal_arguments(params, marks, 0, frame));
    let wraps = frame.spelling.wraps(&name);
    let field = |label: EntryLabel, unnamed: bool, value: Lowered| {
        let value = sub(value, frame);

        TupleField {
            label: label
                .beside(value.bare_name().map(crate::Name::last), unnamed)
                .map(|label| D::sugar(leave, crate::Label::from(label.as_str()))),
            func_params: None,
            value,
        }
    };

    tree(crate::Subterm::StructLit(StructLit {
        head,
        params,
        spread: spread.map(|base| D::sugar(leave, sub(base, frame))),
        entries: entries
            .into_iter()
            .map(|(entry, value)| match entry {
                StructEntry::Field(label) => StructLitEntry::Field(field(label, wraps, value)),
                StructEntry::Implicit(label) => {
                    StructLitEntry::Implicit(D::sugar(leave, field(label, false, value)))
                }
                StructEntry::Use => StructLitEntry::Use(D::sugar(leave, sub(value, frame))),
            })
            .collect(),
    }))
}

/// The word a sort of `form` is written by.
fn sort_word<D: Rendered>(form: SortForm) -> crate::Subterm<D> {
    match form {
        SortForm::Type => crate::Subterm::Type,
        SortForm::Prop => crate::Subterm::Prop,
        SortForm::Sort => crate::Subterm::Sort,
    }
}
