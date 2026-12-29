//! What a match on a value of an indexed family names above itself, for a bound of an arm to read where the arm no longer says it.
//!
//! An author who needs either writes the `let`, and it is that `let` which is written, only where a proof of an arm names it: both are read by the prover's last step (`entailment/hypotheses.rs`), as whatever the scope holds is.

use {
    super::{Scrutinee, SecondName},
    crate::{Context, Error, equal_by_computing, equates_proofs, zonk_solved_term_metas},
    curios_core::{Build, Subterm, Term},
    curios_surface::embed,
    std::{collections::HashSet, mem},
};

/// What a match names above itself.
#[derive(Default)]
pub struct NamedAbove {
    /// The scrutinee, where it is a term that computes: the match stands on this name of it and so does its second one, so it runs once.
    pub computed: Option<SecondName>,
    /// What a bound of an arm may read, each named above the match only where a proof names it.
    pub read: Vec<SecondName>,
}

impl Scrutinee {
    /// The scrutinee at the type it has where the match stands, and the equation of each arm around it that a case may hide.
    ///
    /// **An arm types the scrutinee as its case**, so what its declared type says of an index, `List/length(xs)` against the case's `k + 1`, no local states there. A second name keeps that type and computes to the case, which says the two are one. An equation matched on is such a value too: its declared type is what the arm `refl()` has lost where neither side is solved.
    ///
    /// **A case that solves a variable may make two scrutinees one**, `g(n)` and `g(m)` in the arm `refl()` of a match at `Eq()(n, m)`, and one spelling is answered by one equation, the inner. The outer's holds by computing where this match stands, whichever variables a case solves: those its indices name, or the scrutinee. An arm on a proof says that two proofs are one, which rewrites nothing.
    pub fn named_above(mut self, context: &mut Context) -> Result<(Self, NamedAbove), Error> {
        let mut above = NamedAbove::default();
        let Subterm::InductType(family) = &*self.type_ else {
            return Ok((self, above));
        };
        if family.indices.is_empty() {
            return Ok((self, above));
        }
        let solvable = family
            .indices
            .iter()
            .chain([&self.term])
            .flat_map(|term| term.mentions().locals().copied().collect::<Vec<_>>())
            .collect::<HashSet<_>>();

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

        Ok((self, above))
    }
}
