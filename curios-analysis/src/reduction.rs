//! The steps both checkers' reductions take alike on a folded recursive call, each stated once behind [`ReductionDriver`].
//!
//! Each checker keeps its own strategy: the loop that decides what it reduces and in what order, and what it reads of its metavariables, its refinements and its case equations. A step the two loops take alike is no part of that difference, and written in each it was one text to keep in step with itself. A step here re-enters the strategy that called it, so what it costs, what it remembers and how deep it stands are its checker's.

use curios_core::{
    Apply, Cost, Func, Proj, Rec, RecGroup, ReduceError, Reducer, Subterm, Term, project_literal,
};

/// What a step here asks its checker beyond the reduction it hands a rule ([`Reducer`]): its own strategy, entered again where the step stands, with nothing [`Reducer::reduce`] does for a reader outside the reduction.
pub trait ReductionDriver: Reducer {
    /// `term` reduced to weak-head normal form by the reduction in progress.
    fn whnf(&mut self, term: Term) -> Result<Term, ReduceError>;

    /// The weak-head form `term` with a folded recursive call at its head unfolded, until it is a value an eliminator reads or a form that sticks again.
    fn force_rec(&mut self, term: Term) -> Result<Term, ReduceError>;
}

/// Open a `rec` group's tail over its members. A pure binder operation: it mints nothing and unfolds no fixed point, and it is charged [`Cost::unfolding`].
pub fn unfold_rec(reducer: &mut impl Reducer, rec: Rec) -> Result<Term, ReduceError> {
    let members = rec.group().members();
    reducer.spend(Cost::unfolding(members.len() as u64))?;
    let refs = members.iter().collect::<Vec<_>>();

    Ok(rec.tail().open(&refs))
}

/// Strip `rec` binding syntax without unfolding a member's fixed point, leaving the projection that `rec f = ...; f` denotes, so a folded recursive call stays the canonical neutral.
pub fn expose_rec_tail(driver: &mut impl ReductionDriver, term: Term) -> Result<Term, ReduceError> {
    let mut term = term;

    loop {
        // A projection already *is* the member it denotes: opening its tail over the group yields the same term, so this is where stripping stops rather than a step it could take.
        if term.as_rec_proj().is_some() {
            return Ok(term);
        }

        match Term::unwrap_or_clone(term) {
            Subterm::Rec(rec) => {
                let tail = unfold_rec(driver, rec)?;
                term = driver.whnf(tail)?;
            }
            other => return Ok(other.into()),
        }
    }
}

/// Unfold one folded recursive application. A reduction's loop does not call it: an eliminator and conversion do, where the folded call's result shape is demanded or is compared with a term of another shape. `None` where the application is of no folded call, of one whose group does not state that it descends, or of one applied to another number of arguments than it binds.
pub fn unfold_rec_apply(
    driver: &mut impl ReductionDriver,
    apply: Apply,
) -> Result<Option<Term>, ReduceError> {
    let Apply { head, arguments } = apply;

    let head = driver.whnf(head)?;
    let head = expose_rec_tail(driver, head)?;

    // A projection is the shape a *recursive* member keeps: opening the group's tail over its own members reproduces it, which is where `expose_rec_tail` stops. A member that does not occur in its own body has no fixed point to keep, so the same opening reduces past the projection to the member's value, and the applicable term is then the exposed head itself. Both are the one beta step this function exists to take, and the elaborator's twin takes them the same way — an `induct`'s type constructor lowers into a `rec` whatever its arity, since otherwise a caller reaching the unfolded spelling would see a nominal type where one reaching the folded spelling sees a stuck application.
    let body = match head.as_rec_proj() {
        Some((group, index)) => {
            let Some(body) = group.member_unfolding(index) else {
                return Ok(None);
            };
            let body = driver.whnf(body)?;

            driver.force_rec(body)?
        }
        None => head,
    };

    let telescope = match Term::unwrap_or_clone(body) {
        Subterm::Func(Func { telescope, .. }) => telescope,
        // The head is itself a folded call: a member whose result is a function, applied past its own parameters. Unfolding that call one step and applying what it becomes to what is left is this application's one step: read one level deep, `f(a)(b)` would be a neutral no demand unfolds.
        Subterm::Apply(inner) => {
            return Ok(unfold_rec_apply(driver, inner)?.map(|unfolded| {
                Subterm::Apply(Apply {
                    head: unfolded,
                    arguments,
                })
                .into()
            }));
        }
        // The head is a folded call projected by a field: a member whose result is a record, its field applied, as a recursive witness's method is called. Unfolding the projected call one step and applying what the field becomes is this application's one step, as the elaborator's twin takes it.
        Subterm::Proj(inner) => {
            return Ok(unfold_rec_proj(driver, inner)?.map(|unfolded| {
                Subterm::Apply(Apply {
                    head: unfolded,
                    arguments,
                })
                .into()
            }));
        }
        _ => return Ok(None),
    };
    // Saturation: this is the recursive twin of the β step, and `Telescope::open` asserts. An application that does not saturate its member declines to unfold rather than aborting the walk.
    if telescope.len() != arguments.len() {
        return Ok(None);
    }

    driver.spend(Cost::beta(arguments.len() as u64))?;
    let refs = arguments
        .iter()
        .map(|argument| &argument.term)
        .collect::<Vec<_>>();
    Ok(Some(telescope.open(&refs)))
}

/// Unfold one folded call projected by a field: the call unfolded one step, and the field of the record it becomes. `None` where the projection is of no folded call, of one whose group does not state that it descends, or the step exposes no record that holds the field.
pub fn unfold_rec_proj(
    driver: &mut impl ReductionDriver,
    proj: Proj,
) -> Result<Option<Term>, ReduceError> {
    let Proj { head, field } = proj;
    let head = driver.whnf(head)?;
    let head = expose_rec_tail(driver, head)?;

    let unfolded = match head.as_rec_proj() {
        Some((group, index)) => match group.member_unfolding(index) {
            Some(body) => driver.whnf(body)?,
            None => return Ok(None),
        },
        None => {
            let step = match Term::unwrap_or_clone(head) {
                Subterm::Apply(inner) => unfold_rec_apply(driver, inner)?,
                Subterm::Proj(inner) => unfold_rec_proj(driver, inner)?,
                _ => None,
            };
            match step {
                Some(step) => driver.whnf(step)?,
                None => return Ok(None),
            }
        }
    };

    Ok(project_literal(&field, driver.force_rec(unfolded)?).ok())
}

/// Whether one unfolding of the folded call `folded`, at its weak-head form `reduct`, re-sticks: a stuck form, no folded call, that still mentions the group `folded` is a call on. It is what [`ReductionDriver::force_rec`] asks of where its chain ends, asked of one step. A head constructor, a reduct free of the group, or another folded call is an unfolding that took its match apart.
pub fn restuck(
    driver: &mut impl ReductionDriver,
    folded: &Term,
    reduct: &Term,
) -> Result<bool, ReduceError> {
    Ok(forced_group(driver, folded)?.is_some_and(|group| stuck_naming(reduct, &group)))
}

/// Whether `reduct` is stuck, no folded call, and still names a member of `group`: an unfolding of a call on `group` that re-sticks ([`restuck`]).
fn stuck_naming(reduct: &Term, group: &RecGroup) -> bool {
    // An application or a projection no unfolding opens is stuck as a `match` on a variable is, as a forcing reads one.
    let stuck = !reduct.is_folded()
        && matches!(
            &**reduct,
            Subterm::Match(_)
                | Subterm::Var(_)
                | Subterm::Metavar(_)
                | Subterm::Proj(_)
                | Subterm::Apply(_)
        );

    stuck && reduct.mentions_rec_member(group)
}

/// The group `folded` denotes a call on, which is the first a forcing enters and the one [`restuck`] asks about.
///
/// Read off the term three ways because a folded call has three spellings: a member selection carries the group on the projection, a `rec` value carries it directly, and an application or a field's projection carries it at the root of its call's path, the same place [`unfold_rec_apply`] and [`unfold_rec_proj`] read it, reached again through the checker's memo and not by a fresh walk. A term that denotes no recursive call answers `None`, and nothing can restick in it.
pub fn forced_group(
    driver: &mut impl ReductionDriver,
    folded: &Term,
) -> Result<Option<RecGroup>, ReduceError> {
    // A path whose root is reduced already names its group: a projection's head reduced further would be forced to the record the call answers, and name none.
    if let Some((group, _)) = folded.called_member() {
        return Ok(Some(group.clone()));
    }

    let head = match &**folded {
        Subterm::Rec(rec) => return Ok(Some(rec.group().clone())),
        Subterm::Apply(Apply { head, .. }) => head,
        Subterm::Proj(Proj { head, .. }) => head,
        _ => return Ok(None),
    };
    let head = driver.whnf(head.clone())?;
    let head = expose_rec_tail(driver, head)?;

    Ok(head.called_member().map(|(group, _)| group.clone()))
}
