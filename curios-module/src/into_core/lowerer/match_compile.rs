#[cfg(test)]
mod tests;

use {
    super::{Binder, Lowerer, RegionFrame},
    crate::Error,
    curios_common::{Said, Span, recurse},
    curios_core::Build,
    curios_surface::{
        Alternative, Arm, Elements, FieldLabel, Guard, HeadlessArm, HeadlessMatch, Lint, LintKind,
        Lowered, LoweredElements, LoweredGuard, LoweredNumLit, LoweredPattern, LoweredSlot, Match,
        MatchPattern, MatchPatternField, Matrix, MatrixArm, Row, Slot, StructMatchPattern,
        Subpattern, Subterm, Term, WrittenAt, WrittenPlace,
    },
    std::collections::BTreeSet,
};

/// One unit of match lowering: borrows the [`Lowerer`] doing the surrounding term lowering — for name resolution, scoping, and recursing back into [`Lowerer::term`] or [`Lowerer::region`] at each arm's body — and writes a match as the matrix it is written as ([`Matrix`]). The patterns are compiled where the scrutinee's type is known, by elaboration; what is decided here is what the syntax alone says.
pub struct MatchCompiler<'l, 'a, 'b> {
    lowerer: &'l Lowerer<'a, 'b>,
}

impl<'l, 'a, 'b> MatchCompiler<'l, 'a, 'b> {
    pub fn new(lowerer: &'l Lowerer<'a, 'b>) -> Self {
        Self { lowerer }
    }

    /// Leaf shim for the plain (non-region) lowering path — matches [`Self::headed`]'s `leaf: fn(&Self, &Term)` shape. Also passed as a bare function pointer from [`Lowerer::subterm`], so it needs to be visible there too.
    pub fn term(&self, term: &Term) -> Result<Lowered, Error> {
        self.lowerer.term(term)
    }

    /// Leaf shim for the region (bang-hoisting) lowering path.
    fn region(&self, term: &Term) -> Result<Lowered, Error> {
        self.lowerer.region(term)
    }

    /// Desugars a `match` inside a region: the scrutinee's bangs are collected into `binds` (hoisted out — the scrutinee runs unconditionally), while each arm is desugared as its own region (branch-local effects). This mirrors the `Match` arm of `subterm`, swapping `self.term` for `collect` on the head and `region` on arm bodies.
    pub fn match_region(
        &self,
        match_: &Match,
        binds: &mut Vec<RegionFrame>,
    ) -> Result<Lowered, Error> {
        let head = self.collect(&match_.head, binds)?;
        self.headed(&match_.head, head, &match_.arms, Self::region)
    }

    /// A match with no head inside a region: there is no scrutinee to run ahead of the arms, so nothing hoists, and each guard and each body is a region of its own.
    pub fn headless_region(&self, headless: &HeadlessMatch) -> Result<Lowered, Error> {
        self.headless(headless, Self::region)
    }

    /// A match with no head as the match of no columns: a match over `()` whose rows write `_`, each with its arm's guards and body, the default last. `leaf` lowers each guard and each body, as [`Self::headed`]'s does.
    pub fn headless(
        &self,
        HeadlessMatch { arms, default }: &HeadlessMatch,
        leaf: fn(&Self, &Term) -> Result<Lowered, Error>,
    ) -> Result<Lowered, Error> {
        let mut rows = arms
            .iter()
            .map(|HeadlessArm { guards, body }| self.unheaded(guards, body, leaf))
            .collect::<Result<Vec<_>, Error>>()?;
        rows.push(self.unheaded(&[], default, leaf)?);

        Ok(Lowered::matrix(Matrix {
            head: Lowered::tuple(Vec::<Lowered>::new()),
            arms: rows
                .into_iter()
                .map(|row| Arm {
                    alternatives: vec![row],
                })
                .collect(),
        }))
    }

    /// One arm of a match with no head as its row: `_` over the `()` the match is over, which binds nothing.
    fn unheaded(
        &self,
        guards: &[Guard],
        body: &Term,
        leaf: fn(&Self, &Term) -> Result<Lowered, Error>,
    ) -> Result<Row, Error> {
        self.row(
            LoweredPattern::WILDCARD,
            Vec::new(),
            guards,
            body,
            None,
            leaf,
        )
    }

    /// Lowers a headed match — its scrutinee already lowered, `written` the head as it is written — as the matrix of its arms, each as it is written. `leaf` is the per-body lowering — [`Self::term`] on the plain path, [`Self::region`] on the region path — so both share this, mirroring every other `Match` arm's `term`/`region` split.
    ///
    /// A final arm that binds a name after arms that dispatch takes every value they leave under that name, and where the head is a name it renames what the head already names, which `renaming-binder` reports ([`Self::renaming`]), as it does a lone arm that binds the whole value under a head that is a name. Whether the name is a constructor of what the arms dispatch over is elaboration's to say, which reads the scrutinee's family.
    pub fn headed(
        &self,
        written: &Term,
        head: Lowered,
        arms: &[MatrixArm],
        leaf: fn(&Self, &Term) -> Result<Lowered, Error>,
    ) -> Result<Lowered, Error> {
        if let Some(lint) = self.renaming(written, arms) {
            self.lowerer.context.lint(lint);
        }

        let arms = arms
            .iter()
            .map(|arm| self.arm(arm, leaf))
            .collect::<Result<Vec<_>, Error>>()?;

        Ok(Lowered::matrix(Matrix { head, arms }))
    }

    /// The `renaming-binder` lint of a match whose head is written as a name and whose final arm binds the default its arms leave ([`default_binder`]), or whose one arm binds the whole value ([`lone_binder`]): the arm's name is the head's again, so it reads under a second name what the first already names. Decided here, where the text as written is the last fact it needs.
    fn renaming(&self, written: &Term, arms: &[MatrixArm]) -> Option<Lint> {
        let Subterm::Name(head) = written.as_subterm() else {
            return None;
        };
        let head = head.join();
        let mut said = Said::line("renaming binder");
        let span = match default_binder(arms) {
            Some((binder, span)) => {
                said.stating(format_args!(
                    "`{binder}` renames `{head}`, which this match takes apart"
                ));
                said.stating(format_args!("read `{head}`, or write `_`"));
                span
            }
            None => {
                let (binder, span) = lone_binder(arms)?;
                said.stating(format_args!(
                    "`{binder}` renames `{head}`, and this match takes nothing apart"
                ));
                said.stating(format_args!("read `{head}` where `{binder}` stands"));
                span
            }
        };

        Some(Lint {
            kind: LintKind::RenamingBinder,
            said,
            at: span.and_then(|span| self.lowerer.context.extent(span)),
        })
    }

    /// One arm: a row for each alternative, each its pattern and the guards and body lowered again under that pattern's names, so that each is typed apart with metavariables of its own. Every alternative binds the names the first does, since the guards and the body read each name of the arm in each of them, and a name an alternative lacks would read whatever else it names there ([`Error::MatchAlternativeNames`]).
    fn arm(
        &self,
        arm: &MatrixArm,
        leaf: fn(&Self, &Term) -> Result<Lowered, Error>,
    ) -> Result<Arm, Error> {
        let mut names = None;
        let alternatives = arm
            .alternatives()
            .map(|alternative| {
                let mut binders = Vec::new();
                let pattern = self.whole(&alternative.pattern, &mut binders)?;
                let written = binders
                    .iter()
                    .filter_map(|(name, _)| name.clone())
                    .collect::<BTreeSet<_>>();
                let first = names.get_or_insert_with(|| written.clone());
                if let Some(name) = first.symmetric_difference(&written).next() {
                    return Err(placed(
                        Error::MatchAlternativeNames { name: name.clone() },
                        alternative.span.as_ref(),
                    ));
                }

                self.row(
                    pattern,
                    binders,
                    &arm.guards,
                    &arm.body,
                    alternative.span.as_ref(),
                    leaf,
                )
            })
            .collect::<Result<Vec<_>, Error>>()?;

        Ok(Arm { alternatives })
    }

    /// One alternative as a row: its pattern, each guard lowered under the names written before it, and the body under all of them, each as the scope over those binders — the row placed where the pattern is written, which is where a row no value reaches is reported. A bind guard's pattern binds its names after the ones before it, and is refused where it cannot fail ([`Error::BindCannotFail`]).
    fn row(
        &self,
        pattern: LoweredPattern,
        mut binders: Vec<Binder>,
        guards: &[Guard],
        body: &Term,
        span: Option<&Span>,
        leaf: fn(&Self, &Term) -> Result<Lowered, Error>,
    ) -> Result<Row, Error> {
        let mut lowered = Vec::with_capacity(guards.len());
        for guard in guards {
            lowered.push(match guard {
                Guard::Holds(condition) => LoweredGuard::Holds(
                    self.lowerer
                        .guard(|| self.scope(&binders, condition, leaf))?,
                ),
                Guard::Binds { pattern, value } => {
                    if !takes_apart(&pattern.pattern) {
                        return Err(placed(Error::BindCannotFail, pattern.span.as_ref()));
                    }
                    let value = self.lowerer.guard(|| self.scope(&binders, value, leaf))?;
                    let pattern = self.whole(&pattern.pattern, &mut binders)?;

                    LoweredGuard::Binds { pattern, value }
                }
            });
        }
        let body = self.scope(&binders, body, leaf)?;
        let at = WrittenAt(span.and_then(|span| self.context.extent(span)));

        Ok(Row::new(pattern, lowered, body, at))
    }

    /// `term` lowered under `binders` as the scope over them.
    fn scope(
        &self,
        binders: &[Binder],
        term: &Term,
        leaf: fn(&Self, &Term) -> Result<Lowered, Error>,
    ) -> Result<curios_core::Scope<curios_core::Many, Lowered, WrittenPlace>, Error> {
        let body = self.bound(binders, || leaf(self, term))?;
        let placed = binders
            .iter()
            .map(|(_, binder)| self.lowerer.placed(*binder))
            .collect::<Vec<_>>();

        Ok(curios_core::Scope::close(
            curios_core::Many(placed.len()),
            &placed.iter().collect::<Vec<_>>(),
            body,
        ))
    }

    /// [`Self::pattern`] for an arm's or a bind guard's whole pattern, where a `_` takes whatever the patterns before it left rather than a part of a value: no place is given it.
    fn whole(
        &self,
        pattern: &MatchPattern,
        binders: &mut Vec<Binder>,
    ) -> Result<LoweredPattern, Error> {
        match pattern {
            MatchPattern::Wildcard(_) => Ok(LoweredPattern::WILDCARD),
            _ => self.pattern(pattern, binders),
        }
    }

    /// A pattern as Core holds it, with every name it binds minted onto `binders` in the order it writes them. A struct pattern's head is resolved as a struct literal's is ([`Lowerer::resolve_nominal`]): the scrutinee's type is held to the structure it names where the pattern is compiled.
    fn pattern(
        &self,
        pattern: &MatchPattern,
        binders: &mut Vec<Binder>,
    ) -> Result<LoweredPattern, Error> {
        recurse(|| {
            Ok(match pattern {
                // A `_` inside a pattern takes its place among the declaration's written binders: a payload or a component it leaves is one a lint may ask the class of.
                MatchPattern::Wildcard(blank) => {
                    LoweredPattern::Wildcard(WrittenPlace(self.wildcard_place(blank)))
                }
                MatchPattern::Binder(name) => {
                    binders.push(self.pattern_binder(name));

                    LoweredPattern::Binder
                }
                MatchPattern::Variant { tag, args } => LoweredPattern::Variant {
                    tag: curios_core::Atom::from(tag.as_str()),
                    at: self.written_at(tag),
                    args: args
                        .iter()
                        .map(|(plicity, arg)| {
                            Ok((
                                *plicity,
                                Subpattern::from(self.pattern(&arg.pattern(), binders)?),
                            ))
                        })
                        .collect::<Result<_, Error>>()?,
                },
                MatchPattern::Tuple(fields) => LoweredPattern::Tuple(self.fields(fields, binders)?),
                MatchPattern::Struct(StructMatchPattern { head, fields }) => {
                    LoweredPattern::Struct {
                        head: head.join(),
                        structure: match self.resolve_nominal(head)? {
                            Ok(structure) => curios_core::Mention::Declaration(structure),
                            Err(unbound) => curios_core::Mention::Local(unbound),
                        },
                        fields: fields
                            .iter()
                            .map(|(plicity, field)| {
                                let bare = match &*field.value {
                                    MatchPattern::Binder(name) => Some(self.field_label(name)),
                                    _ => None,
                                };

                                Ok((
                                    *plicity,
                                    self.entry_label(field.label.as_ref(), bare),
                                    Subpattern::from(self.pattern(&field.value, binders)?),
                                ))
                            })
                            .collect::<Result<_, Error>>()?,
                    }
                }
                MatchPattern::Bool(value) => LoweredPattern::Bool(*value),
                MatchPattern::Char(character) => {
                    LoweredPattern::Literal(LoweredNumLit::Character(character.value))
                }
                MatchPattern::Str(literal) => LoweredPattern::Str(literal.value.clone()),
                MatchPattern::Numeral(numeral) => {
                    LoweredPattern::Literal(LoweredNumLit::Number(numeral.value.clone()))
                }
                MatchPattern::Form(form) => match *form {},
                MatchPattern::Successor { predecessor, step } => LoweredPattern::Succ {
                    predecessor: self.slot(predecessor, binders),
                    step: step.0.clone(),
                },
                MatchPattern::List(elements) => {
                    LoweredPattern::List(self.elements(elements, binders)?)
                }
                MatchPattern::Bytes(elements) => {
                    LoweredPattern::Bytes(self.elements(elements, binders)?)
                }
            })
        })
    }

    /// A run's elements as Core holds them, each a pattern, then its rest where it is open, every name minted in the order the run writes it.
    fn elements(
        &self,
        elements: &Elements,
        binders: &mut Vec<Binder>,
    ) -> Result<LoweredElements, Error> {
        Ok(match elements {
            Elements::Closed(elements) => LoweredElements::Closed(
                elements
                    .iter()
                    .map(|element| {
                        self.pattern(&element.pattern(), binders)
                            .map(Subpattern::from)
                    })
                    .collect::<Result<_, Error>>()?,
            ),
            Elements::Open { first, then, rest } => {
                let first = Box::new(Subpattern::from(self.pattern(&first.pattern(), binders)?));
                let then = then
                    .iter()
                    .map(|element| {
                        self.pattern(&element.pattern(), binders)
                            .map(Subpattern::from)
                    })
                    .collect::<Result<_, Error>>()?;
                let rest = self.slot(rest, binders);

                LoweredElements::Open { first, then, rest }
            }
        })
    }

    /// A successor's predecessor or an open run's rest, its name minted onto `binders` where it writes one: a `_` binds nothing.
    fn slot(&self, slot: &Slot, binders: &mut Vec<Binder>) -> LoweredSlot {
        match slot {
            Slot::Binder(name) => {
                binders.push(self.pattern_binder(name));

                LoweredSlot::Binder
            }
            Slot::Wildcard(_) => LoweredSlot::Wildcard,
        }
    }

    /// The fields of a tuple pattern, each under the label it is written with.
    fn fields(
        &self,
        fields: &[MatchPatternField],
        binders: &mut Vec<Binder>,
    ) -> Result<Vec<(Option<FieldLabel>, Subpattern)>, Error> {
        fields
            .iter()
            .map(|field| {
                Ok((
                    field.label.as_ref().map(|label| self.field_label(label)),
                    Subpattern::from(self.pattern(&field.value, binders)?),
                ))
            })
            .collect()
    }
}

/// The name a headed match's final arm binds where it is the default its arms leave: one binder, no guard, after arms that each dispatch — a constructor tag or any of the hardcoded-carrier leaves ([`MatchPattern::is_dispatchable`]), in each of their alternatives — with where it is written. None for a `_`, which binds nothing, for a lone binder with no arm before it, which is the whole match's binding, and for one after tuple or struct arms, which project exhaustively and leave nothing.
fn default_binder(arms: &[MatrixArm]) -> Option<(&str, Option<&Span>)> {
    let dispatches = |arm: &MatrixArm| {
        arm.alternatives()
            .all(|alternative| alternative.pattern.is_dispatchable())
    };
    let (last, init) = arms.split_last()?;
    if init.is_empty() || !init.iter().all(dispatches) {
        return None;
    }
    lone(last)
}

/// The name a headed match's one arm binds where that arm is a lone binder with no guard, with where it is written: the whole match's binding, which takes nothing apart. None for a `_`, which binds nothing.
fn lone_binder(arms: &[MatrixArm]) -> Option<(&str, Option<&Span>)> {
    let [arm] = arms else {
        return None;
    };
    lone(arm)
}

/// The name `arm` binds where it is one binder with no guard, with where it is written.
fn lone(arm: &MatrixArm) -> Option<(&str, Option<&Span>)> {
    match arm {
        MatrixArm {
            first:
                Alternative {
                    pattern: MatchPattern::Binder(name),
                    span,
                },
            others,
            guards,
            ..
        } if others.is_empty() && guards.is_empty() => {
            Some((name.as_str(), name.span().or(span.as_ref())))
        }
        _ => None,
    }
}

/// `error` at `span`, where the tree holds one: a refusal about a binder stands on it and not on the match around it, which is where an enclosing lowering places whatever reaches it bare.
fn placed(error: Error, span: Option<&Span>) -> Error {
    match span {
        Some(span) => error.at(span.clone()),
        None => error,
    }
}

/// Whether `pattern` takes some part of a value apart, and so can fail: a binder or `_` takes nothing apart, and a tuple or a structure takes apart what one of its fields does.
fn takes_apart(pattern: &MatchPattern) -> bool {
    recurse(|| match pattern {
        MatchPattern::Binder(_) | MatchPattern::Wildcard(_) => false,
        MatchPattern::Tuple(fields) => fields.iter().any(|field| takes_apart(&field.value)),
        MatchPattern::Struct(StructMatchPattern { fields, .. }) => {
            fields.iter().any(|(_, field)| takes_apart(&field.value))
        }
        MatchPattern::Variant { .. }
        | MatchPattern::Bool(_)
        | MatchPattern::Char(_)
        | MatchPattern::Str(_)
        | MatchPattern::Numeral(_)
        | MatchPattern::Successor { .. }
        | MatchPattern::List(_)
        | MatchPattern::Bytes(_) => true,
        MatchPattern::Form(form) => match *form {},
    })
}

impl<'l, 'a, 'b> std::ops::Deref for MatchCompiler<'l, 'a, 'b> {
    type Target = Lowerer<'a, 'b>;

    fn deref(&self) -> &Lowerer<'a, 'b> {
        self.lowerer
    }
}
