//! What a value known to be at a case says of its indices.
//!
//! A local held at an indexed family's type, `s : Vect(List/length(xs))`, may compute to a constructor, `cons(k, r)`, where an arm says so: its type states one index and the case another, and the two are one. Inversion solves what it can of that and both checkers forget the rest, so it is derived here where a refused bound asks for it, one equation for each index the two leave apart:
//!
//! ```text
//! ((n: Nat, v: Vect(n)) => match v | nil() => Eq/refl() | cons(k, _) => Eq/refl() end)(List/length(xs), s) : Eq()(List/length(xs), k + 1)
//! ```
//!
//! The function proves it of any index, by a match on the value, whose arms solve the index and answer by reflexivity. In the arm an arm's own scrutinee is typed as its case, so a match on a value of an indexed family binds a second name for it at the type it has there (`Scrutinee::named_above`, `elaborate/match_/named_above.rs`); a local a program wrote so is read alike.

use {
    super::{Layout, converted, field_read, in_scope, layout},
    crate::{Context, Equated, Error, is_prop, reduce_with, stating},
    curios_common::Plicity,
    curios_core::{Atom, Build, Entry, Free, InductType, Subterm, Telescope, Term, Variant},
};

/// An index of a family, or a field of one, by the slots that lead to it.
struct Place {
    index: usize,
    slots: Vec<usize>,
}

impl Place {
    /// What stands there in `indices`.
    fn of(&self, indices: &[Term]) -> Term {
        self.slots
            .iter()
            .fold(indices[self.index].clone(), |term, slot| match &*term {
                Subterm::Tuple(tuple) => tuple.fields[*slot].clone(),
                _ => Term::proj(term, *slot),
            })
    }

    /// The type of what stands there in a value `side` of type `type_`, the place's own index, or `None` where that is a field of what is a record by another field's word alone, `a` of a `{A: Type, a: A}`.
    fn type_in(
        &self,
        context: &mut Context,
        type_: Term,
        side: &Term,
    ) -> Result<Option<Term>, Error> {
        let mut value = side.clone();
        let mut type_ = type_;
        for slot in &self.slots {
            let reduced = reduce_with(context, &type_)?;
            let Layout::Fields(fields, structure) = layout(context, &reduced)? else {
                return Ok(None);
            };
            let mut cursor = fields.cursor();
            for before in 0..*slot {
                cursor.advance(field_read(value.clone(), structure.as_ref(), before));
            }
            type_ = cursor
                .entry()
                .expect("a tuple's type has an entry for each of its slots")
                .domain;
            value = field_read(value, structure.as_ref(), *slot);
        }

        Ok(Some(type_))
    }
}

/// A case of a family: the binders of its payload, and its indices over them.
struct Case {
    tag: Atom,
    binders: Vec<(Plicity, Free)>,
    targets: Vec<Term>,
}

/// Each index of a family with `cases`, but for one every case writes a record of, which is each field of it: an equation of two records says of a field nothing the prover reads, and one of the field does.
fn places(cases: &[Case], indices: usize) -> Vec<Place> {
    let mut places = Vec::new();
    let mut pending = (0..indices)
        .rev()
        .map(|index| Place {
            index,
            slots: Vec::new(),
        })
        .collect::<Vec<_>>();
    while let Some(place) = pending.pop() {
        let mut widths = cases.iter().map(|case| match &*place.of(&case.targets) {
            Subterm::Tuple(tuple) => Some(tuple.fields.len()),
            _ => None,
        });
        match widths.next().flatten() {
            Some(width) if widths.all(|other| other == Some(width)) => {
                pending.extend((0..width).rev().map(|slot| Place {
                    index: place.index,
                    slots: place.slots.iter().copied().chain([slot]).collect(),
                }));
            }
            _ => places.push(place),
        }
    }

    places
}

/// Each equation the scope's values say of their indices, with its proof where the context stands. `bound` is what they are asked for.
pub fn said_of_indices(context: &mut Context, bound: &Term) -> Result<Vec<(Term, Term)>, Error> {
    let equality = context.syntax().equality;
    if !in_scope(context, &[equality.family, equality.refl]) {
        return Ok(Vec::new());
    }
    let scope = context
        .birth_telescope()
        .iter()
        .map(|(name, type_)| (*name, type_.clone()))
        .collect::<Vec<_>>();
    let mut said = Vec::new();
    for (name, type_) in scope {
        let value = Term::free_var(&name);
        // Each on what a guard may spend the first time it is read: a value that takes more says nothing here, and nothing of the others is lost by it.
        let read = context.within_first_allowance(&value, |context| {
            let type_ = reduce_with(context, &type_)?;
            let indexed =
                matches!(&*type_, Subterm::InductType(family) if !family.indices.is_empty());
            // A match on a proof answers no statement, and an equation's own index is what the proof says.
            if !indexed || is_prop(context, &type_)? {
                return Ok(None);
            }

            Ok(Some((type_, reduce_with(context, &value)?)))
        })?;
        if let Some(Some((type_, case))) = read
            && let (Subterm::InductType(family), Subterm::Variant(case)) = (&*type_, &*case)
        {
            for equated in said_by(context, family, case, &value, bound)? {
                said.push(equated.into_stated(context));
            }
        }
    }

    Ok(said)
}

/// The cases of `family`, each opened over a payload of its own.
fn cases(context: &mut Context, family: &InductType) -> Result<Vec<Case>, Error> {
    let tags = context
        .induct_decl(&family.name)
        .expect("a type the scope holds is of a declared family")
        .constructor_order()
        .cloned()
        .collect::<Vec<_>>();
    let mut cases = Vec::with_capacity(tags.len());
    for tag in tags {
        let payload = payload(context, family, &tag)?;
        let marks = payload.marks();
        let (labels, targets) = context.with_frame(|context| {
            let mut labels = Vec::new();
            let targets = opened(payload, |domain, mark| {
                let label = context.fresh(None);
                context.enter(&label, domain, mark);
                labels.push(label);

                Term::free_var(&label)
            });

            (labels, targets)
        });
        cases.push(Case {
            tag,
            binders: marks.into_iter().zip(labels).collect(),
            targets,
        });
    }

    Ok(cases)
}

/// What `value`, held at `family` and at `case`, says of its indices: the equation of the two at each place where they are not one. `bound` is what they are asked for.
pub fn said_by(
    context: &mut Context,
    family: &InductType,
    case: &Variant,
    value: &Term,
    bound: &Term,
) -> Result<Vec<Equated>, Error> {
    let cases = cases(context, family)?;
    let mut parts = case.payload.iter();
    let targets = opened(payload(context, family, &case.tag)?, |_, _| {
        parts
            .next()
            .expect("a constructor holds each part of its payload")
            .clone()
    });

    let mut said = Vec::new();
    for place in places(&cases, family.indices.len()) {
        let [here, there] = [&family.indices, &targets].map(|indices| place.of(indices));
        if context.any_unsolved([&here, &there]) || converted(context, &here, &there, bound)? {
            continue;
        }
        let of = Held {
            family,
            cases: &cases,
            value,
        };
        said.extend(of.equation(context, &place, [here, there])?);
    }

    Ok(said)
}

/// `tag`'s payload at the parameters and the universes `family` is at.
fn payload(
    context: &Context,
    family: &InductType,
    tag: &Atom,
) -> Result<Telescope<Vec<Term>>, Error> {
    context
        .induct_decl(&family.name)
        .expect("a type the scope holds is of a declared family")
        .at(&family.universes)
        .payload(tag, &family.params)
        .expect("a constructor of a family is one of its cases")
        .map_err(Error::from)
}

/// The indices a payload ends in, each of its parts what `part` makes of its type and its mark.
fn opened(
    payload: Telescope<Vec<Term>>,
    mut part: impl FnMut(&Term, Plicity) -> Term,
) -> Vec<Term> {
    let mut cursor = payload.cursor();
    while let Some(Entry { mark, domain, .. }) = cursor.entry() {
        let part = part(&domain, mark);
        cursor.advance(part);
    }

    cursor.body().expect("a cursor past every entry")
}

/// A value held at `family`, whose every case is one of `cases`.
struct Held<'v> {
    family: &'v InductType,
    cases: &'v [Case],
    value: &'v Term,
}

impl Held<'_> {
    /// The equation of `here` and `there`, what stands at `place` of the type the value is held at and of its case. `None` where it has no statement of any indices, as of a field whose type another decides, or where the sort of what stands there is not decided yet.
    fn equation(
        &self,
        context: &mut Context,
        place: &Place,
        sides: [Term; 2],
    ) -> Result<Option<Equated>, Error> {
        let Self {
            family,
            cases,
            value,
        } = self;
        // The function's own parameters: any indices, and any value at them.
        let telescope = context
            .induct_decl(&family.name)
            .expect("a type the scope holds is of a declared family")
            .at(&family.universes)
            .indices_at(&family.params)
            .map_err(Error::from)?;
        let mut cursor = telescope.cursor();
        let mut parameters = Vec::new();
        while let Some(Entry { domain, .. }) = cursor.entry() {
            let side = context.fresh(None);
            cursor.advance(Term::free_var(&side));
            parameters.push((side, domain));
        }
        let any_indices = parameters
            .iter()
            .map(|(side, _)| Term::free_var(side))
            .collect::<Vec<_>>();
        let index = parameters[place.index].1.clone();
        let Some(type_) = place.type_in(context, index, &any_indices[place.index])? else {
            return Ok(None);
        };
        if parameters.iter().any(|(side, _)| type_.mentions_free(side)) {
            return Ok(None);
        }

        let any = context.fresh(None);
        let of_any = Term::induct_type_at(
            family.name,
            family.universes.clone(),
            family.params.clone(),
            any_indices.clone(),
        );
        let side = place.of(&any_indices);

        Equated::of(context, &type_, sides, |context, universes| {
            let at = (universes, &type_);
            // The match on the value, at each case what `answer` makes of what stands there.
            let by_case = |goal: Term, answer: &dyn Fn(&Term) -> Term| {
                Term::induct_match_marked(
                    family.name,
                    Term::free_var(&any),
                    goal,
                    cases.iter().map(|case| {
                        (
                            case.tag.clone(),
                            case.binders.clone(),
                            answer(&place.of(&case.targets)),
                        )
                    }),
                    None,
                )
            };
            let stated = by_case(Equated::sort_at(universes), &|target| {
                Equated::stating_at(context, at, [&side, target])
            });
            let proof = by_case(stated.clone(), &|target| {
                Equated::reflexive_at(context, at, target)
            });

            Term::apply(
                Term::func(
                    parameters.into_iter().chain([(any, of_any)]),
                    stating(context, stated, proof),
                ),
                family.indices.iter().chain([*value]).cloned(),
            )
        })
    }
}
