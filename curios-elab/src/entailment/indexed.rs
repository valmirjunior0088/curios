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
    super::{converted, in_scope, stated, submit},
    crate::{
        Context, Error, Mode, check_is_sort, elaborate, is_prop, reduce_with,
        zonk_solved_term_metas,
    },
    curios_common::Plicity,
    curios_core::{
        Atom, Build, Entry, Free, Global, InductType, Probe, Subterm, Telescope, Term, Variant,
    },
    curios_surface::{Lowered, SyntaxName, embed},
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
            said.extend(said_by(context, family, case, &value, bound)?);
        }
    }

    Ok(said)
}

/// What `value`, held at `family` and at `case`, says of its indices.
fn said_by(
    context: &mut Context,
    family: &InductType,
    case: &Variant,
    value: &Term,
    bound: &Term,
) -> Result<Vec<(Term, Term)>, Error> {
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
        said.extend(equation(
            context,
            family,
            &cases,
            &place,
            value,
            [here, there],
        )?);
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

/// The equation of `here` and `there`, what stands at `place` of the type `value` is held at and of its case, with its proof. `None` where it has no statement: of any indices, as of a field whose type another decides, or of these, as of `x : a` beside a case's `0`.
fn equation(
    context: &mut Context,
    family: &InductType,
    cases: &[Case],
    place: &Place,
    value: &Term,
    [here, there]: [Term; 2],
) -> Result<Option<(Term, Term)>, Error> {
    let equality = context.syntax().equality;
    let named = |name: SyntaxName| {
        Lowered::apply(
            Lowered::written(Global::Authored(name.qualifier())),
            Vec::<Lowered>::new(),
        )
    };
    let equal = |sides: [Lowered; 2]| Lowered::apply(named(equality.family), sides);
    let Some(statement) = stated(context, &equal([embed(&here), embed(&there)]))? else {
        return Ok(None);
    };

    // The function's own parameters: any indices, and any value at them.
    let telescope = context
        .induct_decl(&family.name)
        .expect("a type the scope holds is of a declared family")
        .at(&family.universes)
        .indices_at(&family.params)
        .map_err(Error::from)?;
    let mut cursor = telescope.cursor();
    let mut parameters = Vec::new();
    let mut sides = Vec::new();
    while let Some(Entry { domain, .. }) = cursor.entry() {
        let side = context.fresh(None);
        parameters.push((side, embed(&domain)));
        sides.push(Term::free_var(&side));
        cursor.advance(Term::free_var(&side));
    }
    let any = context.fresh(None);
    let held = Term::induct_type_at(
        family.name,
        family.universes.clone(),
        family.params.clone(),
        sides.clone(),
    );
    parameters.push((any, embed(&held)));

    let side = embed(&place.of(&sides));
    let of_each = Lowered::induct_match_marked(
        family.name,
        Lowered::free_var(&any),
        embed(&Term::prop()),
        cases.iter().map(|case| {
            let target = embed(&place.of(&case.targets));
            (
                case.tag.clone(),
                case.binders.clone(),
                equal([side.clone(), target]),
            )
        }),
        None,
    );
    let of_any = context.with_frame(|context| {
        context.with_oracle(|context| {
            for (name, type_) in &parameters {
                let (type_, _) = check_is_sort(context, type_)?;
                context.assume(name, &type_);
            }

            elaborate(context, &of_each, Mode::Infer)
        })
    });
    let Some((of_any, _)) = of_any.probed()? else {
        return Ok(None);
    };
    let of_any = zonk_solved_term_metas(context, &of_any);

    let proof = Lowered::induct_match_marked(
        family.name,
        Lowered::free_var(&any),
        embed(&of_any),
        cases
            .iter()
            .map(|case| (case.tag.clone(), case.binders.clone(), named(equality.refl))),
        None,
    );
    let at_these = Lowered::apply(
        Lowered::func(parameters, proof),
        family.indices.iter().chain([value]).map(embed),
    );

    Ok(submit(context, &at_these, &statement)?.map(|proof| (statement, proof)))
}
