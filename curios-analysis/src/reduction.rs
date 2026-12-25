//! The steps both checkers' reductions take alike on a folded recursive call, each stated once behind [`ReductionDriver`].
//!
//! The loop that decides what is reduced and in what order is stated once too ([`weak_head`](crate::weak_head())); what each checker keeps is the door it enters it by, its tables, and what it reads of its metavariables, its refinements and its case equations. A step here re-enters the reduction that called it through that door, so what it costs, what it remembers and how deep it stands are its checker's.

use {
    curios_common::recurse,
    curios_core::{
        Apply, Cost, Func, Instance, Member, Proj, ReduceError, Reducer, Subterm, Term,
        project_literal,
    },
};

/// What a step here asks its checker beyond the reduction it hands a rule ([`Reducer`]): its own strategy, entered again where the step stands, with nothing [`Reducer::reduce`] does for a reader outside the reduction.
pub trait ReductionDriver: Reducer {
    /// `term` reduced to weak-head normal form by the reduction in progress.
    fn whnf(&mut self, term: Term) -> Result<Term, ReduceError>;

    /// The weak-head form `term` with a folded recursive call at its head unfolded, until it is a value an eliminator reads or a form that sticks again.
    fn force_rec(&mut self, term: Term) -> Result<Term, ReduceError>;
}

/// Unfold one folded recursive application. A reduction's loop does not call it: an eliminator and conversion do, where the folded call's result shape is demanded or is compared with a term of another shape. `None` where the application is of no folded call, of one whose group does not state that it descends, or of one applied to another number of arguments than it binds.
pub fn unfold_rec_apply(
    driver: &mut impl ReductionDriver,
    apply: Apply,
) -> Result<Option<Term>, ReduceError> {
    let Apply { head, arguments } = apply;

    let head = driver.whnf(head)?;

    // A member's name stands in plain reduction, so its body is what it unfolds to; a head of any other kind is reduced already.
    let body = match member_named(driver, &head) {
        Some(member) => {
            let Some(body) = member.unfolding() else {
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
            return Ok(
                recurse(|| unfold_rec_apply(driver, inner))?.map(|unfolded| {
                    Subterm::Apply(Apply {
                        head: unfolded,
                        arguments,
                    })
                    .into()
                }),
            );
        }
        // The head is a folded call projected by a field: a member whose result is a record, its field applied, as a recursive witness's method is called. Unfolding the projected call one step and applying what the field becomes is this application's one step.
        Subterm::Proj(inner) => {
            return Ok(recurse(|| unfold_rec_proj(driver, inner))?.map(|unfolded| {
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

    let unfolded = match member_named(driver, &head) {
        Some(member) => match member.unfolding() {
            Some(body) => driver.whnf(body)?,
            None => return Ok(None),
        },
        None => {
            let step = match Term::unwrap_or_clone(head) {
                Subterm::Apply(inner) => recurse(|| unfold_rec_apply(driver, inner))?,
                Subterm::Proj(inner) => recurse(|| unfold_rec_proj(driver, inner))?,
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
    Ok(forced_member(driver, folded)?.is_some_and(|member| stuck_naming(driver, reduct, &member)))
}

/// Whether `reduct` is stuck, no folded call, and still names a member of `member`'s recursion: an unfolding of a call of it that re-sticks ([`restuck`]).
fn stuck_naming(driver: &impl ReductionDriver, reduct: &Term, member: &Member) -> bool {
    // An application or a projection no unfolding opens is stuck as a `match` on a variable is, as a forcing reads one.
    let stuck = matches!(
        &**reduct,
        Subterm::Match(_)
            | Subterm::Var(_)
            | Subterm::Metavar(_)
            | Subterm::Proj(_)
            | Subterm::Apply(_)
    ) && driver.called_member(reduct).is_none();

    stuck && member.recursion().is_named_by(reduct)
}

/// The member of a declared recursion `term` is, where it is the bare name of one.
pub fn member_named(driver: &impl Reducer, term: &Term) -> Option<Member> {
    match &**term {
        Subterm::Instance(Instance { name, universes }) => driver.member(name, universes),
        _ => None,
    }
}

/// The member `folded` denotes a call of, whose recursion is the first a forcing enters and the one [`restuck`] asks about: at the root of its call's path, the same place [`unfold_rec_apply`] and [`unfold_rec_proj`] take it from, or, where another head stands there, at the root of what that head reduces to.
pub fn forced_member(
    driver: &mut impl ReductionDriver,
    folded: &Term,
) -> Result<Option<Member>, ReduceError> {
    // A path whose root is reduced already names its member: a projection's head reduced further would be forced to the record the call answers, and name none.
    if let Some(member) = driver.called_member(folded) {
        return Ok(Some(member));
    }

    let head = match &**folded {
        Subterm::Apply(Apply { head, .. }) => head,
        Subterm::Proj(Proj { head, .. }) => head,
        _ => return Ok(None),
    };
    let head = driver.whnf(head.clone())?;

    Ok(driver.called_member(&head))
}
