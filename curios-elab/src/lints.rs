//! What elaboration decides of a declaration's binder lints ([`binder_lints`]) where it files its record: every binder a proof it wrote read, what each site binds ([`SiteClass`]), and `unused-case`, from the rows of matches of one arm, by whether their bodies read what their cases state ([`LoneArm`]). Each lint is decided by the stage that establishes its last fact, and what a proof reads is elaboration's: the decision is `documentation/design/tooling/a-lint-is-an-exact-finding-read-off-the-compilation.md`.

use {
    crate::{LoneArm, LonePlace},
    curios_common::Said,
    curios_core::{Extent, Unread, WrittenBinder},
    curios_surface::{Lint, LintKind, ProofAsked, SiteClass, binder_lints},
    std::collections::BTreeSet,
};

/// The binder lints `sites` come to, `read`, `class` and `fact` answering as [`binder_lints`] asks them, and the matches of `lone` that decide nothing.
///
/// A row of `lone` decides nothing where its body rests on its cases in no way of its own (`LoneArm::rests`), `case_read` says that nothing else read them and no binder it writes is read: its match is reported, once wherever it was elaborated more than once and every elaboration read nothing, and its binders are none of the binder lints'. One a `let` holds its value by is told by the `let`, which rests on nothing where each of its cases is held by such a row.
pub fn site_lints<'s, 'f>(
    sites: impl IntoIterator<Item = &'s Unread>,
    lone: &[LoneArm],
    case_read: impl Fn(&LoneArm) -> bool,
    read: impl Fn(&WrittenBinder) -> bool,
    class: impl Fn(&WrittenBinder) -> Option<SiteClass>,
    fact: impl Fn(&WrittenBinder) -> Option<&'f [ProofAsked]>,
) -> Vec<Lint> {
    let sites = sites.into_iter().collect::<Vec<_>>();
    // A binder no written name references is among the sites; one a proof read is read all the same.
    let unread = sites
        .iter()
        .filter(|site| !matches!(site, Unread::Let { .. }))
        .flat_map(|site| site.binders())
        .filter(|binder| !read(binder))
        .copied()
        .collect::<BTreeSet<_>>();
    let decides_nothing = |arm: &LoneArm| {
        !arm.rests && !case_read(arm) && arm.binders.iter().all(|binder| unread.contains(binder))
    };
    // Whether a row told at `at` was read at all, and every one of them decided nothing.
    let idle = |at: LonePlace| {
        let mut rows = lone.iter().filter(|arm| arm.at == at).peekable();

        rows.peek().is_some() && rows.all(&decides_nothing)
    };
    let mut unused_cases = Vec::<(Extent, &LoneArm)>::new();
    for arm in lone {
        if let LonePlace::Head(head) = arm.at
            && idle(arm.at)
            && unused_cases.iter().all(|(reported, _)| *reported != head)
        {
            unused_cases.push((head, arm));
        }
    }
    let in_unused_case = unused_cases
        .iter()
        .flat_map(|(_, arm)| arm.binders.iter().copied())
        .collect::<BTreeSet<_>>();

    // What rests on a `let` in a way no binder of it says: a case it holds its value to, where what follows reads it.
    let rests = |site: &Unread| match site {
        Unread::Let { cases, .. } => !cases
            .iter()
            .all(|case| case.is_some_and(|at| idle(LonePlace::Held(at)))),
        Unread::Binder { .. } | Unread::Wildcard { .. } => false,
    };

    binder_lints(sites, &in_unused_case, rests, read, class, fact)
        .into_iter()
        .chain(unused_cases.iter().map(|(head, _)| unused_case(*head)))
        .collect()
}

/// A match of one arm whose body reads nothing its case states, underlined at its head: the match decides nothing the body reads, so the body stands without it.
fn unused_case(at: Extent) -> Lint {
    let mut said = Said::line("unused case");
    said.stating("this match decides nothing its body reads");
    said.stating("write the body without the match");

    Lint {
        kind: LintKind::UnusedCase,
        said,
        at: Some(at),
        note: None,
    }
}
