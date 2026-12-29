//! What a match on a value of an indexed family names above itself, for an arm to read where it no longer says it: a bound's proof, or a step its equations come to (`elaborate/match_/steps.rs`).
//!
//! An author who needs either writes the `let`, and it is that `let` which is written, only where something of an arm names it: both are read by the prover's last step (`entailment/hypotheses.rs`), as whatever the scope holds is.

use {
    super::{Scrutinee, SecondName},
    crate::{
        Context, Error, check, elaborate::leaving, equal_by_computing, equates_proofs,
        locals_outside_spines, places, read_by_value, zonk_solved_term_metas,
    },
    curios_core::{Build, Free, Subterm, Term},
    curios_surface::embed,
    std::{
        collections::{BTreeSet, HashSet},
        mem,
    },
};

/// What a match names above itself.
#[derive(Default)]
pub struct NamedAbove {
    /// The scrutinee, where it is a term that computes: the match stands on this name of it and so does its second one, so it runs once.
    pub computed: Option<SecondName>,
    /// What an arm may read, each named above the match only where something in it does.
    pub read: Vec<SecondName>,
}

/// What a finished part of a program names, or may once a proof it awaits is found: what a line above it is written for.
pub struct NamesRead {
    names: BTreeSet<Free>,
    waits: bool,
}

/// What `part` names. It is asked with its filled holes put in it: a hole's scope names all that stood there, whether or not what filled it reads any.
pub fn names_read(context: &Context, part: &Term) -> NamesRead {
    let filled = zonk_solved_term_metas(context, part);

    NamesRead {
        names: locals_outside_spines(&filled),
        waits: filled
            .metavars()
            .into_iter()
            .any(|id| context.awaits_a_proof(id)),
    }
}

/// Whether `part` reads `name` at more places than one.
fn is_read_again(context: &Context, part: &Term, name: &Free) -> bool {
    places(
        &zonk_solved_term_metas(context, part),
        &Term::free_var(name),
    ) > 1
}

impl NamesRead {
    pub fn holds(&self, name: &Free) -> bool {
        self.waits || self.names.contains(name)
    }
}

impl NamedAbove {
    /// `read`, a match with its type, where each of these names stands above it, beneath a line for each it reads, checked there as a line of the program.
    pub fn around(
        self,
        context: &mut Context,
        read: impl FnOnce(&mut Context) -> Result<(Term, Term), Error>,
    ) -> Result<(Term, Term), Error> {
        if self.read.is_empty() {
            return read(context);
        }

        context.with_frame(|context| {
            context.open_above_a_match();
            let named = self.computed.iter().chain(&self.read);
            for named in named.clone() {
                context.define_assuming(&named.binder, &named.type_, &named.value);
            }
            let (rebuilt, type_) = read(context)?;
            let values = named
                .clone()
                .map(|named| (named.binder, named.value.clone()))
                .collect::<Vec<_>>();
            let type_ = leaving(context, type_, &values);
            for named in named {
                let by_value = context.by_value(&Term::free_var(&named.binder));
                context.record_label(named.binder, by_value);
            }

            let names = names_read(context, &rebuilt);
            let lines = self
                .read
                .into_iter()
                .filter(|named| names.holds(&named.binder))
                .map(|named| {
                    let value = embed(&named.value);
                    context.with_oracle(|context| check(context, &value, named.type_.clone()))?;

                    Ok((named.binder, named.type_, named.value))
                })
                .collect::<Result<Vec<_>, Error>>()?;
            let rebuilt = match lines.is_empty() {
                true => rebuilt,
                false => Term::let_block(lines, rebuilt),
            };
            let rebuilt = match self.computed {
                None => rebuilt,
                // **Written once, it is checked once, where its author wrote it.** Each step ahead of the match reads it, inside the arm of the step before, where a variable it names may be solved: `e(b, refl())` proves of `b` what no line there says of what `b` came to.
                Some(computed) if is_read_again(context, &rebuilt, &computed.binder) => {
                    Term::let_block(
                        vec![(computed.binder, computed.type_, computed.value)],
                        rebuilt,
                    )
                }
                // Read at one place the match stands on it as it is written, and so does a proof that read what it came to, in a hole's scope as well.
                Some(computed) => read_by_value(rebuilt, &[(computed.binder, computed.value)]),
            };

            Ok((rebuilt, type_))
        })
    }
}

impl Scrutinee {
    /// The scrutinee at the type it has where the match stands, under a second name where its family is indexed, and under a first where it is a term that computes.
    pub fn kept_above(mut self, context: &mut Context) -> (Self, NamedAbove) {
        let mut above = NamedAbove::default();
        let indexed =
            matches!(&*self.type_, Subterm::InductType(family) if !family.indices.is_empty());
        if !indexed {
            return (self, above);
        }
        if !matches!(&*self.stands, Subterm::Var(_)) {
            let binder = context.fresh(None);
            let value = mem::replace(&mut self.stands, Term::free_var(&binder));
            above.computed = Some(SecondName {
                binder,
                type_: self.written.clone(),
                value,
            });
        }
        let kept = context.fresh(None);
        self.kept = Some(Term::free_var(&kept));
        above.read.push(SecondName {
            binder: kept,
            type_: self.written.clone(),
            value: self.stands.clone(),
        });

        (self, above)
    }

    /// The scrutinee under its names ([`Scrutinee::kept_above`]), and the equation of each arm around it that a case may hide.
    ///
    /// **An arm types the scrutinee as its case**, so what its declared type says of an index, `List/length(xs)` against the case's `k + 1`, no local states there. A second name keeps that type and computes to the case, which says the two are one. An equation matched on is such a value too: its declared type is what the arm `refl()` has lost where neither side is solved.
    ///
    /// **A case that solves a variable may make two scrutinees one**, `g(n)` and `g(m)` in the arm `refl()` of a match at `Eq()(n, m)`, and one spelling is answered by one equation, the inner. The outer's holds by computing where this match stands, whichever variables a case solves: those its indices name, or the scrutinee. An arm on a proof says that two proofs are one, which rewrites nothing.
    pub fn named_above(self, context: &mut Context) -> Result<(Self, NamedAbove), Error> {
        let solvable = match &*self.type_ {
            Subterm::InductType(family) if !family.indices.is_empty() => family
                .indices
                .iter()
                .chain([&self.term])
                .flat_map(|term| term.mentions().locals().copied().collect::<Vec<_>>())
                .collect::<HashSet<_>>(),
            _ => return Ok((self, NamedAbove::default())),
        };
        let (this, mut above) = self.kept_above(context);
        let around = context
            .visible_scrutinee_entries()
            .filter(|(_, entry)| !entry.alias && !entry.withheld)
            .map(|(_, entry)| (entry.original.clone(), entry.value.clone()))
            .collect::<Vec<_>>();
        for (scrutinee, case) in around {
            let [scrutinee, case] =
                [scrutinee, case].map(|side| zonk_solved_term_metas(context, &side));
            if matches!(&*scrutinee, Subterm::Var(_))
                || !scrutinee
                    .mentions()
                    .locals()
                    .any(|local| solvable.contains(local))
            {
                continue;
            }
            // What it records is no part of the program unless a proof names it, and then it is checked as one ([`Compiler::variants`]).
            let recorded = context.checked_mark();
            let equation = equal_by_computing(context, embed(&scrutinee), &case)?;
            context.truncate_checked(recorded);
            if let Some((type_, value)) = equation
                && !equates_proofs(context, &type_)?
            {
                // Its author wrote the arm and no such line, so a report names none.
                let binder = context.fresh(None);
                context.note_repeating(binder);
                above.read.push(SecondName {
                    binder,
                    type_: zonk_solved_term_metas(context, &type_),
                    value: zonk_solved_term_metas(context, &value),
                });
            }
        }

        Ok((this, above))
    }
}
