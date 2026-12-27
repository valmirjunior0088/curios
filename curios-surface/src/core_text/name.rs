//! A global named at an instance, a variable, and a metavariable.
//!
//! **A path builds an instance at no universe**, and `#{universes = …}` states the one it is at. **A word an enclosing binder binds is its variable**, a bound index no scope in the text binds is `#{binding = Bound(n)} _`, and a local no binder in the text binds is, written whole, `#{binding = Free(k)} word`, the local whose identity is `k`: a module that holds one is told from a module holding another by that identity alone, which a reader mints its own binders apart from. **`?` builds a goal over no binder**, and a metavariable states its id, its origin where it is no goal, and its spine where it has one: `#{id = 7, origin = Hole, spine = [x, y]} ?`. A diagnostic spells every metavariable as a bare `?`, its id being elaboration state a reader cannot decode.

use {
    super::{
        Decoration, Fields, READ_MINTED, ReadError, Reader, Refusal, bracketed, called, core_read,
        decorated_operand, malformed, record, term_global, term_number, term_word, text_value,
        universe_suffix, universes_read, universes_written, value, value_global, value_list,
        value_number, value_record, value_term, value_text, value_variant, value_word, verbatim,
        word, word_value,
    },
    crate::{Apply, CoreText, CoreValue, Frame, Minting, Operand, Rendered, sub},
    curios_common::{InfixOp, Plicity, Span, Symbol},
    curios_core::{
        ArgumentSite, Binding, Build, CalleeId, Free, Global, Instance, LawAsked, LawOrigin,
        Mention, Metavar, MetavarId, MetavarOrigin, Subterm, Term, Universes, Var, WantedPremise,
        WitnessOrigin, WitnessRole,
    },
    std::{iter, rc::Rc},
};

/// A global at an instance: its name, under a decorator stating the instance where it states one.
pub fn instance_written<D: Rendered>(instance: Instance, frame: Frame<'_, D>) -> crate::Term<D> {
    // A member of the group being written is what the group binds wherever it is written at the group's own instance, so an instance of one says it is the global.
    let genuine = frame.spelling.groups(&instance.name);

    instance_spelled(instance, genuine, frame)
}

/// `Instance` as Curios/Core writes it, under `#{node = Instance}` where it is `genuine`: a member of the group being written that the group does not bind.
fn instance_spelled<D: Rendered>(
    Instance { name, universes }: Instance,
    genuine: bool,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    if let Some(leave) = frame.reader() {
        return match universe_suffix(&universes, frame) {
            suffix if suffix.is_empty() => frame.global(&name),
            suffix => verbatim(leave, format!("{}{suffix}", frame.spelling.symbol(&name))),
        };
    }
    let fields = genuine
        .then(|| ("node", word_value("Instance")))
        .into_iter()
        .chain(universes_written(&universes, frame).map(|universes| ("universes", universes)))
        .collect();

    frame.decorated(fields, frame.global(&name))
}

/// A variable: a free one by the word its binder is printed under, a bound one by its index.
pub fn var_written<D: Rendered>(var: Var, frame: Frame<'_, D>) -> crate::Term<D> {
    match var.binding() {
        // A reader is shown the `_` a program holds a place with, which writes no decorator.
        Binding::Bound(index) => match frame.reader() {
            Some(leave) => super::tree(crate::Subterm::Held(D::sugar(leave, ()))),
            None => decorated_operand(
                vec![(
                    "binding",
                    value(called(word("Bound"), vec![super::numeral(*index)])),
                )],
                Operand::Placeholder,
            ),
        },
        // What the group being written binds is its member at the group's own instance.
        Binding::Free(free) if frame.spelling.group_member(free).is_some() => {
            let member = frame
                .spelling
                .group_member(free)
                .expect("a member of the group")
                .clone();
            instance_spelled(member, false, frame)
        }
        // A local the render did not open is the term's own, and only its identity tells it from another; a whole write states it, and a report, read about the term, names it by its word.
        Binding::Free(free) if frame.spelling.writes_whole() && !Minting::opened(free) => frame
            .decorated(
                vec![(
                    "binding",
                    value(called(word("Free"), vec![super::numeral(free.index())])),
                )],
                frame.variable(free),
            ),
        Binding::Free(free) => frame.variable(free),
    }
}

/// A metavariable as `?` under what states it, or as a reader is shown it: by its id, or as the bare `?` a program writes where the spelling anonymizes it.
pub fn metavar_written<D: Rendered>(metavar: Metavar, frame: Frame<'_, D>) -> crate::Term<D> {
    if let Some(leave) = frame.reader() {
        return match frame.spelling.anonymizes_metavariables() {
            true => super::tree(crate::Subterm::Goal(D::sugar(leave, ()))),
            false => reader_metavar(metavar, frame, leave),
        };
    }
    let mut fields = Vec::<Decoration<D>>::from([("id", value(super::numeral(metavar.id.0)))]);
    if metavar.origin != MetavarOrigin::Goal {
        fields.push(("origin", origin_written(&metavar.origin, frame)));
    }
    if !metavar.spine.is_empty() {
        fields.push((
            "spine",
            bracketed(
                metavar
                    .spine
                    .iter()
                    .map(|entry| value(sub(entry.clone(), frame)))
                    .collect(),
            ),
        ));
    }

    decorated_operand(fields, Operand::Metavar)
}

/// A metavariable as a reader is shown it: its id, and its spine after it where an entry is other than a variable, the case worth seeing.
fn reader_metavar<D: Rendered>(
    metavar: Metavar,
    frame: Frame<'_, D>,
    leave: D::Leave,
) -> crate::Term<D> {
    let renaming = metavar.spine.is_identity()
        || metavar
            .spine
            .iter()
            .all(|entry| matches!(&**entry, Subterm::Var(_)));
    let spine = match renaming {
        true => Vec::new(),
        false => metavar
            .spine
            .iter()
            .map(|entry| sub(entry.clone(), frame))
            .collect(),
    };

    super::tree(crate::Subterm::Form(D::metavar(
        leave,
        metavar.id.to_string(),
        spine,
    )))
}

/// Why a metavariable was made, as Core names it: a word, or a variant over the fields it states, each optional one stated where Core holds it.
fn origin_written<D: Rendered>(origin: &MetavarOrigin, frame: Frame<'_, D>) -> CoreValue<D> {
    match origin {
        MetavarOrigin::Hole => word_value("Hole"),
        MetavarOrigin::Goal => word_value("Goal"),
        MetavarOrigin::Domain(binder) => record(
            "Domain",
            binder
                .iter()
                .map(|binder| ("binder", text_value(binder.as_str())))
                .collect(),
        ),
        MetavarOrigin::Implicit(site) => record(
            "Implicit",
            iter::once(("callee", callee_written(&site.callee, frame)))
                .chain(
                    site.parameter
                        .map(|parameter| ("parameter", text_value(parameter.as_str()))),
                )
                .chain([
                    ("plicity", word_value(plicity_word(site.plicity))),
                    ("position", value(super::numeral(site.position))),
                ])
                .collect(),
        ),
        MetavarOrigin::Law(law) => law_written(law, frame),
        MetavarOrigin::Witness(witness) => record(
            "Witness",
            iter::once(("func", callee_written(&witness.func, frame)))
                .chain(
                    witness
                        .role
                        .as_ref()
                        .map(|role| ("role", role_written(role, frame))),
                )
                .collect(),
        ),
    }
}

/// What a derived law asks, as Core names it.
fn law_written<D: Rendered>(law: &LawOrigin, frame: Frame<'_, D>) -> CoreValue<D> {
    let asked = match &law.asked {
        LawAsked::Parts { of, parts } => record(
            "Parts",
            vec![
                ("of", text_value(of)),
                (
                    "parts",
                    bracketed(parts.iter().map(|part| text_value(part)).collect()),
                ),
            ],
        ),
        LawAsked::Apart { one, other } => record(
            "Apart",
            vec![("one", text_value(one)), ("other", text_value(other))],
        ),
        LawAsked::Itself { of } => record("Itself", vec![("of", text_value(of))]),
    };

    record(
        "Law",
        vec![
            ("concept", value(frame.global(&law.concept))),
            ("key", value(sub(law.key.clone(), frame))),
            ("of", value(frame.global(&law.of))),
            ("asked", asked),
        ],
    )
}

/// A slot's mark, as Core names it.
fn plicity_word(plicity: Plicity) -> &'static str {
    match plicity {
        Plicity::Explicit => "Explicit",
        Plicity::Implicit => "Implicit",
        Plicity::Witness => "Witness",
    }
}

/// What a witness slot is to its callee, as Core names it.
fn role_written<D: Rendered>(role: &WitnessRole, frame: Frame<'_, D>) -> CoreValue<D> {
    match role {
        WitnessRole::Premise(position) => {
            value(called(word("Premise"), vec![super::numeral(*position)]))
        }
        WitnessRole::Argument(position) => {
            value(called(word("Argument"), vec![super::numeral(*position)]))
        }
        WitnessRole::Superclass(concept) => {
            value(called(word("Superclass"), vec![frame.global(concept)]))
        }
        WitnessRole::Implementation(field) => record(
            "Implementation",
            vec![("field", text_value(field.as_str()))],
        ),
        WitnessRole::Payload {
            label,
            ordinal,
            premise,
        } => record(
            "Payload",
            label
                .map(|label| ("label", text_value(label.as_str())))
                .into_iter()
                .chain([("ordinal", value(super::numeral(*ordinal)))])
                .chain(premise.as_ref().map(|premise| {
                    (
                        "premise",
                        record(
                            "WantedPremise",
                            vec![
                                ("concept", value(frame.global(&premise.concept))),
                                ("variable", value(sub(premise.variable.clone(), frame))),
                            ],
                        ),
                    )
                }))
                .collect(),
        ),
        WitnessRole::Read { concept, field } => record(
            "Read",
            vec![
                ("concept", value(frame.global(concept))),
                ("field", text_value(field.as_str())),
            ],
        ),
    }
}

/// The callee an implicit or a witness slot belongs to, as Core names it.
fn callee_written<D: Rendered>(callee: &CalleeId, frame: Frame<'_, D>) -> CoreValue<D> {
    let named = |variant: &str, name: crate::Term<D>| called(word(variant), vec![name]);
    match callee {
        CalleeId::Function(Mention::Declaration(name)) => {
            value(named("Function", named("Declaration", frame.global(name))))
        }
        CalleeId::Function(Mention::Local(local)) => {
            value(named("Function", named("Local", frame.variable(local))))
        }
        CalleeId::Constructor { owner, tag } => record(
            "Constructor",
            vec![
                ("owner", value(frame.global(owner))),
                ("tag", text_value(tag.as_str())),
            ],
        ),
        CalleeId::Method { concept, field } => record(
            "Method",
            vec![
                ("concept", value(frame.global(concept))),
                ("field", text_value(field.as_str())),
            ],
        ),
        CalleeId::Witness(name) => value(named("Witness", frame.global(name))),
        CalleeId::Operator(op) => value(named("Operator", word(format!("{op:?}")))),
        CalleeId::Anonymous => word_value("Anonymous"),
        CalleeId::Structure(name) => value(named("Structure", frame.global(name))),
    }
}

/// A global named at an instance: at none, and at the one `universes` states where the decorator states one.
pub fn instance_read(name: Global, fields: &mut Fields<'_>) -> Result<Term, ReadError> {
    let universes = match fields.take("universes") {
        Some(value) => universes_read(value)?,
        None => Universes::default(),
    };

    Ok(Term::instance(name, universes))
}

/// An instance of a group's member written inside the group, `#{node = Instance} /f`: the global, which the group's reader would otherwise read as what the group binds. Read inside a group it is held apart under a local of its own until the group has bound its members ([`Reader::grouped`]).
pub fn group_instance_read(
    operand: &crate::Term<CoreText>,
    fields: &mut Fields<'_>,
    reader: &mut Reader<'_>,
) -> Result<Term, ReadError> {
    let Some(name) = term_global(operand) else {
        return Err(ReadError::at(
            Refusal::Malformed("a member's path under `#{node = Instance}`"),
            operand.span(),
        ));
    };
    let instance = instance_read(name, fields)?;

    Ok(reader.held_apart(instance))
}

/// A local no binder in the text binds, `#{binding = Free(k)} word`: the local whose identity is `k`, under `word`. An identity a reader mints its own binders at is refused, since the two would be one local.
pub fn free_read(value: &CoreValue, word: &str) -> Result<Term, ReadError> {
    let malformed = || malformed("a local's identity below a reader's own, `Free(k)`", value);
    match value_variant(value)? {
        ("Free", held) => match held.as_slice() {
            [index] => term_number(index)
                .filter(|index| *index < READ_MINTED)
                .map(|index| Term::free_var(&Free::local(index, Some(word))))
                .ok_or_else(malformed),
            _ => Err(malformed()),
        },
        _ => Err(malformed()),
    }
}

/// A variable no binder in the text binds, `#{binding = Bound(n)} _`: the loose index it is.
pub fn bound_read(fields: &mut Fields<'_>, span: Option<&Span>) -> Result<Term, ReadError> {
    let Some(value) = fields.take("binding") else {
        return Err(ReadError::at(
            Refusal::Malformed("a bound index, `#{binding = Bound(n)} _`, or a shared node"),
            span,
        ));
    };
    match value_variant(value)? {
        ("Bound", held) => match held.as_slice() {
            [index] => term_number(index)
                .and_then(|index| usize::try_from(index).ok())
                .map(|index| Term::var(Var::bound(index)))
                .ok_or_else(|| malformed("a bound index", value)),
            _ => Err(malformed("a bound index, `Bound(n)`", value)),
        },
        _ => Err(malformed("`Bound(n)`", value)),
    }
}

/// A metavariable: its id, its origin where it is no goal, and its spine.
pub fn metavar_read(
    fields: &mut Fields<'_>,
    reader: &mut Reader<'_>,
    span: Option<&Span>,
) -> Result<Term, ReadError> {
    let Some(id) = fields.take("id") else {
        return Err(ReadError::at(
            Refusal::Malformed("a metavariable's id, `#{id = n} ?`"),
            span,
        ));
    };
    let id = value_number(id).and_then(|value| {
        usize::try_from(value).map_err(|_| malformed("a metavariable's id", id))
    })?;
    let origin = match fields.take("origin") {
        Some(value) => origin_read(value, reader)?,
        None => MetavarOrigin::Goal,
    };
    let spine = match fields.take("spine") {
        Some(value) => value_list(value)?
            .iter()
            .map(|entry| core_read(&value_term(entry)?, reader))
            .collect::<Result<Vec<_>, _>>()?,
        None => Vec::new(),
    };

    Ok(Term::from(Subterm::Metavar(Metavar {
        id: MetavarId(id),
        spine: spine.into(),
        origin,
    })))
}

/// Why a metavariable was made, as Core names it ([`origin_written`]).
fn origin_read(value: &CoreValue, reader: &mut Reader<'_>) -> Result<MetavarOrigin, ReadError> {
    let (name, mut fields) = value_record(value)?;
    let origin = match name {
        "Hole" => MetavarOrigin::Hole,
        "Goal" => MetavarOrigin::Goal,
        "Domain" => MetavarOrigin::Domain(fields.take("binder").map(value_text).transpose()?),
        "Implicit" => MetavarOrigin::Implicit(ArgumentSite {
            callee: callee_read(fields.required("callee")?, reader)?,
            parameter: fields
                .take("parameter")
                .map(value_text)
                .transpose()?
                .map(|name| Symbol::new(&name)),
            plicity: plicity_read(fields.required("plicity")?)?,
            position: count_read(fields.required("position")?, "a slot's position")?,
        }),
        "Law" => MetavarOrigin::Law(Rc::new(LawOrigin {
            concept: value_global(fields.required("concept")?)?,
            key: core_read(&value_term(fields.required("key")?)?, reader)?,
            of: value_global(fields.required("of")?)?,
            asked: law_read(fields.required("asked")?)?,
        })),
        "Witness" => MetavarOrigin::Witness(WitnessOrigin {
            func: callee_read(fields.required("func")?, reader)?,
            role: fields
                .take("role")
                .map(|role| role_read(role, reader))
                .transpose()?,
        }),
        _ => return Err(malformed("a metavariable's origin", value)),
    };
    fields.finish()?;

    Ok(origin)
}

/// What a derived law asks, as Core names it ([`law_written`]).
fn law_read(value: &CoreValue) -> Result<LawAsked, ReadError> {
    let (name, mut fields) = value_record(value)?;
    let asked = match name {
        "Parts" => LawAsked::Parts {
            of: value_text(fields.required("of")?)?,
            parts: value_list(fields.required("parts")?)?
                .iter()
                .map(value_text)
                .collect::<Result<_, _>>()?,
        },
        "Apart" => LawAsked::Apart {
            one: value_text(fields.required("one")?)?,
            other: value_text(fields.required("other")?)?,
        },
        "Itself" => LawAsked::Itself {
            of: value_text(fields.required("of")?)?,
        },
        _ => return Err(malformed("what a derived law asks", value)),
    };
    fields.finish()?;

    Ok(asked)
}

/// A slot's mark, as Core names it ([`plicity_word`]).
fn plicity_read(value: &CoreValue) -> Result<Plicity, ReadError> {
    match value_word(value)? {
        "Explicit" => Ok(Plicity::Explicit),
        "Implicit" => Ok(Plicity::Implicit),
        "Witness" => Ok(Plicity::Witness),
        _ => Err(malformed("`Explicit`, `Implicit` or `Witness`", value)),
    }
}

/// A count Core writes as a numeral, `what` naming it in a refusal.
fn count_read(value: &CoreValue, what: &'static str) -> Result<usize, ReadError> {
    let CoreValue::Term(term) = value else {
        return Err(malformed(what, value));
    };
    term_count(term).ok_or_else(|| malformed(what, value))
}

/// The count `term` is, where it is a numeral a `usize` holds.
fn term_count(term: &crate::Term<CoreText>) -> Option<usize> {
    term_number(term).and_then(|number| usize::try_from(number).ok())
}

/// What a witness slot is to its callee, as Core names it ([`role_written`]).
fn role_read(value: &CoreValue, reader: &mut Reader<'_>) -> Result<WitnessRole, ReadError> {
    let refused = || malformed("a witness slot's role", value);
    if let CoreValue::Variant { .. } = value {
        let (name, mut fields) = value_record(value)?;
        let role = match name {
            "Implementation" => {
                WitnessRole::Implementation(Symbol::new(&value_text(fields.required("field")?)?))
            }
            "Payload" => WitnessRole::Payload {
                label: fields
                    .take("label")
                    .map(value_text)
                    .transpose()?
                    .map(|label| Symbol::new(&label)),
                ordinal: count_read(fields.required("ordinal")?, "a payload's ordinal")?,
                premise: fields
                    .take("premise")
                    .map(|premise| premise_read(premise, reader))
                    .transpose()?,
            },
            "Read" => WitnessRole::Read {
                concept: value_global(fields.required("concept")?)?,
                field: Symbol::new(&value_text(fields.required("field")?)?),
            },
            _ => return Err(refused()),
        };
        fields.finish()?;
        return Ok(role);
    }
    match value_variant(value)? {
        ("Premise", held) => match held.as_slice() {
            [position] => Ok(WitnessRole::Premise(
                term_count(position).ok_or_else(refused)?,
            )),
            _ => Err(refused()),
        },
        ("Argument", held) => match held.as_slice() {
            [position] => Ok(WitnessRole::Argument(
                term_count(position).ok_or_else(refused)?,
            )),
            _ => Err(refused()),
        },
        ("Superclass", held) => match held.as_slice() {
            [concept] => Ok(WitnessRole::Superclass(
                term_global(concept).ok_or_else(refused)?,
            )),
            _ => Err(refused()),
        },
        _ => Err(refused()),
    }
}

/// The premise a payload's witness is wanted at, `WantedPremise { concept = /C, variable = x }`.
fn premise_read(
    value: &CoreValue,
    reader: &mut Reader<'_>,
) -> Result<Rc<WantedPremise>, ReadError> {
    let (name, mut fields) = value_record(value)?;
    if name != "WantedPremise" {
        return Err(malformed(
            "a wanted premise, `WantedPremise { concept = …, variable = … }`",
            value,
        ));
    }
    let premise = WantedPremise {
        concept: value_global(fields.required("concept")?)?,
        variable: core_read(&value_term(fields.required("variable")?)?, reader)?,
    };
    fields.finish()?;

    Ok(Rc::new(premise))
}

/// The callee an implicit or a witness slot belongs to, as Core names it ([`callee_written`]).
fn callee_read(value: &CoreValue, reader: &mut Reader<'_>) -> Result<CalleeId, ReadError> {
    let refused = || malformed("a callee, as Core names one", value);
    if let CoreValue::Variant { .. } = value {
        let (name, mut fields) = value_record(value)?;
        let callee = match name {
            "Constructor" => CalleeId::Constructor {
                owner: value_global(fields.required("owner")?)?,
                tag: value_text(fields.required("tag")?)?,
            },
            "Method" => CalleeId::Method {
                concept: value_global(fields.required("concept")?)?,
                field: value_text(fields.required("field")?)?,
            },
            _ => return Err(refused()),
        };
        fields.finish()?;
        return Ok(callee);
    }
    let (name, held) = value_variant(value)?;
    match (name, held.as_slice()) {
        ("Anonymous", []) => Ok(CalleeId::Anonymous),
        ("Function", [named]) => {
            let crate::Subterm::Apply(Apply { head, arguments }) = named.as_subterm() else {
                return Err(refused());
            };
            let [named] = arguments.as_slice() else {
                return Err(refused());
            };
            match term_word(head).ok_or_else(refused)? {
                "Declaration" => Ok(CalleeId::Function(Mention::Declaration(
                    term_global(&named.term).ok_or_else(refused)?,
                ))),
                "Local" => Ok(CalleeId::Function(Mention::Local(
                    reader.word(term_word(&named.term).ok_or_else(refused)?),
                ))),
                _ => Err(refused()),
            }
        }
        ("Witness", [held]) => Ok(CalleeId::Witness(term_global(held).ok_or_else(refused)?)),
        ("Structure", [held]) => Ok(CalleeId::Structure(term_global(held).ok_or_else(refused)?)),
        ("Operator", [held]) => {
            let word = term_word(held).ok_or_else(refused)?;
            InfixOp::ALL
                .iter()
                .find(|op| format!("{op:?}") == word)
                .map(|op| CalleeId::Operator(*op))
                .ok_or_else(refused)
        }
        _ => Err(refused()),
    }
}
