//! The forms only elaboration builds, each in the surface spelling it was read from under the node it is.
//!
//! An operator is `#{node = Infix} (a + b)`, a numeral elaboration has not settled `#{node = NumLit} 3`, a `!` site the rest of its region called over the action's result, `#{node = Bang} (k)((action)!)`, an ascription `#{node = Ascribed, type_ = T} e`, the body a derived witness asks for `#{node = Derive} ?`, a hole and a goal lowering keys `#{node = Hole, key = 3} ?` and `#{node = Goal, key = 4} ?`, a written sort the role its level is minted under and where it was written, `#{node = Sort, key = 0, role = Generalizable, written = TopLevel} Type`, `written` left out where the lowering built it, a name resolution has not settled `#{node = Name} /path`, a concept's method named by its path `#{node = Method} /Show/show`, and a match before its patterns are compiled `#{node = Matrix} match head | pattern => body … end`, each row's body the function over its pattern's binders it is and each place of the pattern written by the word that function gives its binder, a bare `_` a wildcard, which is no place, and `#{node = Binder} _` a nameless place, each row an arm of its own and `#{node = Matrix, arms = [2, 1]}` counting the rows of each arm where one holds more than one. The written states — a tuple's labels, a projection by a label or a place, a literal's entries — are spelled as the forms they are written of ([`super::tuple`], [`super::family`]). A program writes none of them in Curios/Core, which no elaborator reads; a witness writes one to see it refused. A reader is shown each as it was written, an operator with its operands parenthesized as a reader reads them, an ascription as the term and its type bracketed, the derived body as `derive`, a hole as `_`, a goal as `?` and a sort as its word.

use {
    super::{
        Decoration, Fields, LabelRead, ReadError, Reader, Refusal, bracketed, call, core_read,
        decoration_fields, many_read, numeral, term_global, tree, value, value_list, value_number,
        value_term, value_word, word, word_value, written_literal_written, written_numeral,
        written_projection_written, written_tuple_written,
    },
    crate::{
        Alternative, CoreText, Frame, MatchPattern, MatrixArm, ProofLiteral, Rendered, sub,
        written_pattern,
    },
    curios_common::{Plicity, Span},
    curios_core::{
        Arm, Ascribed, Atom, Bang, Build, Elements, FieldLabel, Global, HoleKey, Infix,
        LoweredSort, Many, Matrix, Method, NumLit, Pattern, Row, Scope, Slot, SortForm, SortKey,
        SortPlace, Subterm, Term, Transient, UniverseRole, WrittenAt,
    },
};

/// An elaboration-only form under the node it is.
pub fn transient_written<D: Rendered>(transient: Transient, frame: Frame<'_, D>) -> crate::Term<D> {
    let node = |name: &'static str| vec![("node", word_value(name))];
    if let Some(leave) = frame.reader() {
        match transient {
            Transient::Infix(Infix { op, left, right }) => {
                return tree(crate::Subterm::Infix(crate::Infix {
                    op,
                    left: sub(left, frame),
                    right: sub(right, frame),
                }));
            }
            // No surface form states a type beside a bare term, so a reader is shown the pair bracketed.
            Transient::Ascribed(Ascribed { term, type_ }) => {
                return tree(crate::Subterm::Core(D::ascribed(
                    leave,
                    sub(term, frame),
                    sub(type_, frame),
                )));
            }
            Transient::Derive => return tree(crate::Subterm::Derive),
            Transient::Hole(_) => return tree(crate::Subterm::Hole),
            Transient::Goal(_) => return tree(crate::Subterm::Goal),
            Transient::Sort(sort) => return tree(sort_word(sort.form)),
            transient => return transient_written_as_core(transient, frame, node),
        }
    }

    transient_written_as_core(transient, frame, node)
}

/// [`transient_written`] for every form whose reader's spelling is its Curios/Core's without the decorator.
fn transient_written_as_core<D: Rendered>(
    transient: Transient,
    frame: Frame<'_, D>,
    node: impl Fn(&'static str) -> Vec<Decoration<D>>,
) -> crate::Term<D> {
    match transient {
        Transient::Infix(Infix { op, left, right }) => frame.decorated(
            node("Infix"),
            tree(crate::Subterm::Infix(crate::Infix {
                op,
                left: sub(left, frame),
                right: sub(right, frame),
            })),
        ),
        Transient::NumLit(NumLit::Number(value)) => {
            frame.decorated(node("NumLit"), written_numeral(value))
        }
        Transient::NumLit(NumLit::Character(character)) => frame.decorated(
            node("NumLit"),
            tree(crate::Subterm::ProofLiteral(ProofLiteral::Char(
                character.into(),
            ))),
        ),
        // The rest of the region called over the action's result, as the `!` it is: `k(action!)`.
        Transient::Bang(Bang {
            action,
            continuation,
        }) => frame.decorated(
            node("Bang"),
            call(
                sub(continuation, frame),
                vec![crate::Argument {
                    term: tree(crate::Subterm::Bang(sub(action, frame))),
                    plicity: Plicity::Explicit,
                }],
            ),
        ),
        Transient::Ascribed(Ascribed { term, type_ }) => {
            let mut fields = node("Ascribed");
            fields.push(("type_", value(sub(type_, frame))));
            frame.decorated(fields, sub(term, frame))
        }
        Transient::Derive => frame.decorated(node("Derive"), tree(crate::Subterm::Goal)),
        Transient::Hole(HoleKey(key)) => {
            let mut fields = node("Hole");
            fields.push(("key", value(numeral(key))));
            frame.decorated(fields, tree(crate::Subterm::Goal))
        }
        Transient::Goal(HoleKey(key)) => {
            let mut fields = node("Goal");
            fields.push(("key", value(numeral(key))));
            frame.decorated(fields, tree(crate::Subterm::Goal))
        }
        Transient::Sort(LoweredSort {
            key: SortKey(key),
            form,
            role,
            written,
        }) => {
            let mut fields = node("Sort");
            fields.push(("key", value(numeral(key))));
            let role = match role {
                UniverseRole::Generalizable => "Generalizable",
                UniverseRole::Flexible => "Flexible",
            };
            fields.push(("role", word_value(role)));
            if let Some(place) = written {
                let written = match place {
                    SortPlace::Local => "Local",
                    SortPlace::TopLevel => "TopLevel",
                };
                fields.push(("written", word_value(written)));
            }
            frame.decorated(fields, tree(sort_word(form)))
        }
        Transient::Name(name) => frame.decorated(node("Name"), frame.global(&name)),
        Transient::Method(Method { concept, field }) => {
            let path = match concept.qualifier() {
                Some(concept) => frame
                    .spelling
                    .symbol(&Global::Authored(concept.with(&field))),
                None => format!("{}/{field}", frame.spelling.symbol(&concept)),
            };
            frame.decorated(node("Method"), word(path))
        }
        Transient::Matrix(matrix) => {
            let mut fields = node("Matrix");
            // An arm of one alternative is what the form builds, each arm Curios/Core writes being one row.
            if matrix.arms.iter().any(|arm| arm.alternatives.len() > 1) {
                let counts = matrix
                    .arms
                    .iter()
                    .map(|arm| value(numeral(arm.alternatives.len())))
                    .collect();
                fields.push(("arms", bracketed(counts)));
            }
            frame.decorated(fields, matrix_written(matrix, frame))
        }
        // The written states are spelled as the forms they are written of, which say they are written by what a Core form never holds: a label, a place no declaration resolved, the entries.
        Transient::Proj(proj) => written_projection_written(proj, frame),
        Transient::Tuple(tuple) => written_tuple_written(tuple, frame),
        Transient::Struct(literal) => written_literal_written(literal, frame),
    }
}

/// A match as it was written: its head, then each arm as its alternatives over the names their rows' bodies bind, and the guards and the body the first row's opening is — in Curios/Core, each row an arm of its own, its pattern over places and each guard and its body as the function over the binders written before it, none with a type written, the field `arms` saying how many rows each arm holds where one holds more than one. A reader is shown a match over `()` whose rows write an unnamed `_`, every one but the last guarded, as the match with no head it was lowered from.
fn matrix_written<D: Rendered>(
    Matrix { head, arms }: Matrix,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    let unheaded = matches!(&*head, Subterm::Tuple(tuple) if tuple.fields.is_empty());
    let arms = match frame.core_text() {
        true => arms
            .iter()
            .flat_map(|arm| &arm.alternatives)
            .map(|row| {
                let guards = row
                    .guards()
                    .iter()
                    .map(|guard| match guard {
                        curios_core::Guard::Holds(condition) => {
                            (None, scope_function(condition, frame))
                        }
                        curios_core::Guard::Binds { pattern, value } => {
                            (Some(pattern), scope_function(value, frame))
                        }
                    })
                    .collect::<Vec<_>>();
                let body = scope_function(row.body(), frame);
                let places = &mut row_places(&body).into_iter();

                MatrixArm {
                    alternatives: vec![Alternative {
                        pattern: written_pattern(row.pattern(), places, place),
                        span: None,
                    }],
                    guards: guards
                        .into_iter()
                        .map(|(pattern, term)| match pattern {
                            None => crate::Guard::Holds(term),
                            Some(pattern) => crate::Guard::Binds {
                                pattern: Box::new(Alternative {
                                    pattern: written_pattern(pattern, places, place),
                                    span: None,
                                }),
                                value: term,
                            },
                        })
                        .collect(),
                    body,
                }
            })
            .collect::<Vec<_>>(),
        false => arms
            .iter()
            .map(|arm| {
                let mut first = None;
                let alternatives = arm
                    .alternatives
                    .iter()
                    .map(|row| {
                        let (pattern, guards, body) = row_read_back(row, frame);
                        first.get_or_insert((guards, body));

                        Alternative {
                            pattern,
                            span: None,
                        }
                    })
                    .collect::<Vec<_>>();
                let (guards, body) = first.expect("an arm writes at least one alternative");

                MatrixArm {
                    alternatives,
                    guards,
                    body,
                }
            })
            .collect::<Vec<_>>(),
    };

    if unheaded
        && !frame.core_text()
        && let Some(headless) = crate::HeadlessMatch::of_arms(&arms)
    {
        return tree(crate::Subterm::HeadlessMatch(headless));
    }

    tree(crate::Subterm::Match(crate::Match {
        head: sub(head, frame),
        arms,
    }))
}

/// The labels of a row's binders, as a reader is shown them: each binder's word where its label hints one or `scope` reads it, `_` otherwise, under the decorator Curios/Core writes it with.
fn row_binders<D: Rendered>(
    scope: &Scope<Many>,
    labels: &[curios_core::Free],
    frame: Frame<'_, D>,
) -> Vec<crate::Slot<D>> {
    labels
        .iter()
        .zip(scope.label_iter())
        .enumerate()
        .map(|(index, (label, written))| {
            let named = label.hint().is_some() || scope.uses(index);
            crate::Slot::of(
                frame.label_fields(written),
                named.then(|| crate::Label::from(frame.spelling.label(label))),
            )
        })
        .collect()
}

/// A row's guard or body as Curios/Core writes it: the function over the binders written before it, each with no type written, since the scrutinee's gives one where the pattern is compiled.
fn scope_function<D: Rendered>(scope: &Scope<Many>, frame: Frame<'_, D>) -> crate::Term<D> {
    let labels = frame.labels(scope.label_iter());
    let params = row_binders(scope, &labels, frame)
        .into_iter()
        .map(|binder| crate::FuncParam {
            plicity: Plicity::Explicit,
            pattern: binder.into(),
            annotation: None,
        })
        .collect();
    let opened = labels.iter().map(Term::free_var).collect::<Vec<_>>();
    let body = sub(scope.open(&opened.iter().collect::<Vec<_>>()), frame);

    tree(crate::Subterm::Func(crate::Func { params, body }))
}

/// The words a row's places are written by in Curios/Core: its body's function's as the function is written, each parameter's word without its decorator, and `_` where it has none.
fn row_places<D: Rendered>(body: &crate::Term<D>) -> Vec<crate::Slot<D>> {
    match body.as_subterm() {
        crate::Subterm::Func(crate::Func { params, .. }) => params
            .iter()
            .map(|param| match &param.pattern {
                crate::Pattern::Binder(binder) => crate::Slot::Binder(binder.label.clone().into()),
                crate::Pattern::Wildcard(_)
                | crate::Pattern::Tuple(_)
                | crate::Pattern::Struct { .. }
                | crate::Pattern::Variant { .. } => crate::Slot::Wildcard(crate::Blank::default()),
            })
            .collect(),
        _ => Vec::new(),
    }
}

/// A pattern's own binder as Curios/Core writes its place: by its word, and a nameless one as `_` under `#{node = Binder}`, since a bare `_` there is a wildcard.
fn place<D: Rendered>(slot: crate::Slot<D>) -> crate::Slot<D> {
    match slot {
        crate::Slot::Binder(binder) => crate::Slot::Binder(binder),
        crate::Slot::Wildcard(blank) => crate::Slot::Wildcard(crate::Blank {
            core: decoration_fields(vec![("node", word_value("Binder"))]),
            span: blank.span,
        }),
    }
}

/// A row as a reader is shown it: its pattern over the names its body binds, each guard over the names written before it, and the body under them all — every binder opened once, under one label, as [`row_binders`] names them, so a guard and the body read one name alike.
fn row_read_back<D: Rendered>(
    row: &Row,
    frame: Frame<'_, D>,
) -> (crate::MatchPattern<D>, Vec<crate::Guard<D>>, crate::Term<D>) {
    let labels = frame.labels(row.body().label_iter());
    let mut names = row_binders(row.body(), &labels, frame).into_iter();
    let opened = labels.iter().map(Term::free_var).collect::<Vec<_>>();
    let at = |scope: &Scope<Many>, place: usize| {
        sub(
            scope.open(&opened[..place].iter().collect::<Vec<_>>()),
            frame,
        )
    };
    let body = at(row.body(), opened.len());

    let mut place = row.pattern().binders();
    let written = written_pattern(row.pattern(), &mut names, std::convert::identity);
    let guards = row
        .guards()
        .iter()
        .map(|guard| match guard {
            curios_core::Guard::Holds(condition) => crate::Guard::Holds(at(condition, place)),
            curios_core::Guard::Binds { pattern, value } => {
                let value = at(value, place);
                place += pattern.binders();

                crate::Guard::Binds {
                    pattern: Box::new(Alternative {
                        pattern: written_pattern(pattern, &mut names, std::convert::identity),
                        span: None,
                    }),
                    value,
                }
            }
        })
        .collect();

    (written, guards, body)
}

/// An operator, `#{node = Infix} (a + b)`: its operands, each a term of Curios/Core.
pub fn infix_read(
    operand: &crate::Term<CoreText>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    let crate::Subterm::Infix(crate::Infix { op, left, right }) = operand.as_subterm() else {
        return Err(ReadError::at(
            Refusal::Malformed("an operator, `(a + b)`"),
            operand.span(),
        ));
    };

    Ok(Term::from(Subterm::Transient(Transient::Infix(Infix {
        op: *op,
        left: core_read(left, reader)?,
        right: core_read(right, reader)?,
    }))))
}

/// An elaboration-only form other than an operator under the node `node` names, in the spelling it was read from.
pub fn node_transient_read(
    node: &str,
    operand: &crate::Term<CoreText>,
    fields: &mut Fields<'_>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    let refused = |what: &'static str| ReadError::at(Refusal::Malformed(what), operand.span());
    let transient = match (node, operand.as_subterm()) {
        ("NumLit", crate::Subterm::NumLit(crate::NumLit { value, .. })) => {
            Transient::NumLit(NumLit::Number(value.clone()))
        }
        ("NumLit", crate::Subterm::ProofLiteral(ProofLiteral::Char(character))) => {
            Transient::NumLit(NumLit::Character(character.value))
        }
        ("NumLit", _) => return Err(refused("a numeral or a character")),
        ("Bang", crate::Subterm::Apply(crate::Apply { head, arguments })) => {
            match arguments.as_slice() {
                [action] => match action.term.as_subterm() {
                    crate::Subterm::Bang(action) => Transient::Bang(Bang {
                        action: core_read(action, reader)?,
                        continuation: core_read(head, reader)?,
                    }),
                    _ => return Err(refused("a `!` site, `(k)((action)!)`")),
                },
                _ => return Err(refused("a `!` site, `(k)((action)!)`")),
            }
        }
        ("Bang", _) => return Err(refused("a `!` site, `(k)((action)!)`")),
        ("Ascribed", _) => {
            let type_ = fields
                .take("type_")
                .ok_or_else(|| refused("an ascription's type, `#{type_ = T}`"))?;
            Transient::Ascribed(Ascribed {
                term: core_read(operand, reader)?,
                type_: core_read(&value_term(type_)?, reader)?,
            })
        }
        ("Derive", crate::Subterm::Goal) => Transient::Derive,
        ("Hole", crate::Subterm::Goal) => Transient::Hole(HoleKey(key_read(fields, operand)?)),
        ("Goal", crate::Subterm::Goal) => Transient::Goal(HoleKey(key_read(fields, operand)?)),
        ("Hole" | "Goal", _) => return Err(refused("`?`, the place lowering left open")),
        ("Sort", sort) => {
            let form = match sort {
                crate::Subterm::Type => SortForm::Type,
                crate::Subterm::Prop => SortForm::Prop,
                crate::Subterm::Sort => SortForm::Sort,
                _ => return Err(refused("a sort's word, `Type`, `Prop` or `Sort`")),
            };
            let key = SortKey(key_read(fields, operand)?);
            let role = match fields.take("role").map(value_word).transpose()? {
                Some("Generalizable") => UniverseRole::Generalizable,
                Some("Flexible") => UniverseRole::Flexible,
                _ => return Err(refused("a sort's role, `Generalizable` or `Flexible`")),
            };
            let written = match fields.take("written").map(value_word).transpose()? {
                None => None,
                Some("Local") => Some(SortPlace::Local),
                Some("TopLevel") => Some(SortPlace::TopLevel),
                Some(_) => return Err(refused("where a sort was written, `Local` or `TopLevel`")),
            };
            Transient::Sort(LoweredSort {
                key,
                form,
                role,
                written,
            })
        }
        ("Derive", _) => return Err(refused("`?`, the body a derived witness asks for")),
        ("Name", _) => Transient::Name(
            term_global(operand).ok_or_else(|| refused("a name by its absolute path"))?,
        ),
        ("Method", crate::Subterm::Name(name)) if name.is_abs() && !name.is_single() => {
            Transient::Method(Method {
                concept: Global::Authored(name.qualifier().without_last()),
                field: name.last().to_string(),
            })
        }
        ("Method", _) => return Err(refused("a method by its path, `/C/field`")),
        ("Matrix", crate::Subterm::Match(crate::Match { head, arms })) => {
            let rows = arms
                .iter()
                .map(|arm| {
                    let [alternative] = arm.alternatives.as_slice() else {
                        return Err(refused(
                            "an arm of one pattern, the rows an arm holds stated by `arms`",
                        ));
                    };
                    let mut places = Vec::new();
                    let pattern = pattern_read(&alternative.pattern, operand, &mut places)?;
                    let mut over =
                        |term: &crate::Term<CoreText>, binders: usize, what: &'static str| {
                            let crate::Subterm::Func(crate::Func { params, body }) =
                                term.as_subterm()
                            else {
                                return Err(refused(what));
                            };
                            let labels = params
                                .iter()
                                .map(|param| match param {
                                    crate::FuncParam {
                                        plicity: Plicity::Explicit,
                                        pattern: crate::Pattern::Binder(binder),
                                        annotation: None,
                                    } => LabelRead::binder(binder),
                                    crate::FuncParam {
                                        plicity: Plicity::Explicit,
                                        pattern: crate::Pattern::Wildcard(blank),
                                        annotation: None,
                                    } => LabelRead::blank(blank),
                                    _ => Err(refused(what)),
                                })
                                .collect::<Result<Vec<_>, ReadError>>()?;
                            if labels.len() != binders {
                                return Err(refused(what));
                            }
                            many_read(&labels, body, reader)
                        };
                    let mut binders = pattern.binders();
                    let guards = arm
                        .guards
                        .iter()
                        .map(|guard| match guard {
                            crate::Guard::Holds(condition) => Ok(curios_core::Guard::Holds(over(
                                condition,
                                binders,
                                "a guard, the function over the binders written before it, none with a type written",
                            )?)),
                            crate::Guard::Binds { pattern, value } => {
                                let value = over(
                                    value,
                                    binders,
                                    "a guard, the function over the binders written before it, none with a type written",
                                )?;
                                let pattern = pattern_read(&pattern.pattern, operand, &mut places)?;
                                binders += pattern.binders();

                                Ok(curios_core::Guard::Binds { pattern, value })
                            }
                        })
                        .collect::<Result<Vec<_>, ReadError>>()?;
                    let body = over(
                        &arm.body,
                        binders,
                        "a row's body, the function over its pattern's and its guards' binders, none with a type written",
                    )?;
                    if function_words(&arm.body).is_some_and(|words| words != places) {
                        return Err(refused(
                            "a row's places, each written as the word the row's function gives its binder",
                        ));
                    }

                    Ok(Row::new(pattern, guards, body, WrittenAt::default()))
                })
                .collect::<Result<Vec<_>, ReadError>>()?;
            let counts = match fields.take("arms") {
                Some(counts) => value_list(counts)?
                    .iter()
                    .map(|count| match value_number(count)? {
                        0 => Err(refused("an arm of at least one row")),
                        count => usize::try_from(count)
                            .map_err(|_| refused("an arm of at least one row")),
                    })
                    .collect::<Result<Vec<_>, ReadError>>()?,
                None => vec![1; rows.len()],
            };
            if counts.iter().sum::<usize>() != rows.len() {
                return Err(refused("as many rows as `arms` counts"));
            }
            let mut rows = rows.into_iter();
            let arms = counts
                .into_iter()
                .map(|count| Arm {
                    alternatives: rows.by_ref().take(count).collect(),
                })
                .collect();

            Transient::Matrix(Matrix {
                head: core_read(head, reader)?,
                arms,
            })
        }
        ("Matrix", _) => return Err(refused("a match")),
        _ => unreachable!("the node names an elaboration-only form"),
    };

    Ok(Term::from(Subterm::Transient(transient)))
}

/// A row's pattern as Core holds it, each binder a place among the row's whose word `places` gathers in the order the pattern writes them, and a bare `_` a wildcard, which is no place.
fn pattern_read(
    pattern: &MatchPattern<CoreText>,
    at: &crate::Term<CoreText>,
    places: &mut Vec<Option<String>>,
) -> Result<Pattern, ReadError> {
    let own = |slot| match slot {
        Slot::Binder => Pattern::Binder,
        Slot::Wildcard => Pattern::WILDCARD,
    };
    Ok(match pattern {
        MatchPattern::Binder(binder) => own(binder_place(binder, at, places)?),
        MatchPattern::Wildcard(blank) => own(blank_place(blank, at, places)?),
        MatchPattern::Variant { tag, args } => Pattern::Variant {
            tag: Atom::from(tag.as_str()),
            at: WrittenAt::default(),
            args: args
                .iter()
                .map(|(mark, arg)| Ok((*mark, pattern_read(arg, at, places)?)))
                .collect::<Result<_, ReadError>>()?,
        },
        MatchPattern::Tuple(fields) => Pattern::Tuple(
            fields
                .iter()
                .map(|field| {
                    Ok((
                        field
                            .label
                            .as_ref()
                            .map(|label| FieldLabel::from(label.as_str())),
                        pattern_read(&field.value, at, places)?,
                    ))
                })
                .collect::<Result<_, ReadError>>()?,
        ),
        MatchPattern::Struct { .. } => return Err(unresolved(at)),
        MatchPattern::Bool(value) => Pattern::Bool(*value),
        MatchPattern::Char(character) => Pattern::Literal(NumLit::Character(character.value)),
        MatchPattern::Str(literal) => Pattern::Str(literal.value.clone()),
        MatchPattern::Numeral(numeral) => Pattern::Literal(NumLit::Number(numeral.value.clone())),
        // A row writes a byte's literal as a program does, a numeral its column realizes.
        MatchPattern::Form(_) => {
            return Err(ReadError::at(
                Refusal::Malformed("a row's literal, which a row writes as a program does"),
                at.span(),
            ));
        }
        MatchPattern::Successor { predecessor, step } => Pattern::Succ {
            predecessor: slot_read(predecessor, at, places)?,
            step: step.0.clone(),
        },
        MatchPattern::List(elements) => Pattern::List(elements_read(elements, at, places)?),
        MatchPattern::Bytes(elements) => Pattern::Bytes(elements_read(elements, at, places)?),
    })
}

/// A run's elements, each read as [`pattern_read`] reads a pattern, then its rest where it is open, in the order the run writes them.
fn elements_read(
    elements: &crate::Elements<CoreText>,
    at: &crate::Term<CoreText>,
    places: &mut Vec<Option<String>>,
) -> Result<Elements, ReadError> {
    Ok(match elements {
        crate::Elements::Closed(elements) => Elements::Closed(
            elements
                .iter()
                .map(|element| pattern_read(element, at, places))
                .collect::<Result<_, ReadError>>()?,
        ),
        crate::Elements::Open { first, then, rest } => {
            let first = Box::new(pattern_read(first, at, places)?);
            let then = then
                .iter()
                .map(|element| pattern_read(element, at, places))
                .collect::<Result<_, ReadError>>()?;
            let rest = slot_read(rest, at, places)?;

            Elements::Open { first, then, rest }
        }
    })
}

/// A pattern's own binder, or a successor's predecessor or an open run's rest, written as a word: a place, whose word `places` gathers. A decorator states nothing of a place, whose label is the row's function's.
fn binder_place(
    binder: &crate::Binder<CoreText>,
    at: &crate::Term<CoreText>,
    places: &mut Vec<Option<String>>,
) -> Result<Slot, ReadError> {
    if !binder.core.is_empty() {
        return Err(misplaced(binder.label.span(), at));
    }
    places.push(Some(binder.label.to_string()));

    Ok(Slot::Binder)
}

/// A pattern's own binder, or a successor's predecessor or an open run's rest, written as `_`: a wildcard, which is no place, where it is bare, and a nameless place under `#{node = Binder}`.
fn blank_place(
    blank: &crate::Blank<CoreText>,
    at: &crate::Term<CoreText>,
    places: &mut Vec<Option<String>>,
) -> Result<Slot, ReadError> {
    if blank.core.is_empty() {
        return Ok(Slot::Wildcard);
    }
    let mut fields = Fields::of(&blank.core, blank.span.as_ref())?;
    let node = fields.take("node").map(value_word).transpose()?;
    fields.finish()?;

    match node {
        Some("Binder") => {
            places.push(None);

            Ok(Slot::Binder)
        }
        _ => Err(misplaced(blank.span.as_ref(), at)),
    }
}

/// A successor's predecessor or an open run's rest, read as a pattern's own binder is: a place whose word `places` gathers, or a wildcard.
fn slot_read(
    slot: &crate::Slot<CoreText>,
    at: &crate::Term<CoreText>,
    places: &mut Vec<Option<String>>,
) -> Result<Slot, ReadError> {
    match slot {
        crate::Slot::Binder(binder) => binder_place(binder, at, places),
        crate::Slot::Wildcard(blank) => blank_place(blank, at, places),
    }
}

/// The refusal of a decorator before a place, which states nothing the pattern holds: a place's label is the row's function's.
fn misplaced(span: Option<&Span>, at: &crate::Term<CoreText>) -> ReadError {
    ReadError::at(
        Refusal::Malformed("a row's place, whose label the row's body states"),
        span.or(at.span()),
    )
}

/// The words a row's function, as written, gives its binders, none where it writes `_`: `None` where it is written as no lambda, as a node met again under sharing is.
fn function_words(body: &crate::Term<CoreText>) -> Option<Vec<Option<String>>> {
    match body.as_subterm() {
        crate::Subterm::Func(crate::Func { params, .. }) => Some(
            params
                .iter()
                .map(|param| match &param.pattern {
                    crate::Pattern::Binder(binder) => Some(binder.label.to_string()),
                    crate::Pattern::Wildcard(_)
                    | crate::Pattern::Tuple(_)
                    | crate::Pattern::Struct { .. }
                    | crate::Pattern::Variant { .. } => None,
                })
                .collect(),
        ),
        _ => None,
    }
}

/// The refusal of a struct pattern in a row: what its head resolved to is Core's and no form of Curios/Core's.
fn unresolved(at: &crate::Term<CoreText>) -> ReadError {
    ReadError::at(
        Refusal::Malformed(
            "a row's pattern other than a struct's, whose resolution Curios/Core writes no form of",
        ),
        at.span(),
    )
}

/// The word a sort of `form` is written by.
fn sort_word<D: Rendered>(form: SortForm) -> crate::Subterm<D> {
    match form {
        SortForm::Type => crate::Subterm::Type,
        SortForm::Prop => crate::Subterm::Prop,
        SortForm::Sort => crate::Subterm::Sort,
    }
}

/// The key a hole, a goal or a sort lowering left open states, `#{key = n}`.
fn key_read(fields: &mut Fields<'_>, operand: &crate::Term<CoreText>) -> Result<usize, ReadError> {
    fields
        .take("key")
        .map(value_number)
        .transpose()?
        .and_then(|key| usize::try_from(key).ok())
        .ok_or_else(|| ReadError::at(Refusal::Malformed("a key, `#{key = n}`"), operand.span()))
}
