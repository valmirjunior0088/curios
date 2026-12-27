//! What elaboration decides of a declaration's binder lints ([`binder_lints`]) where it files its record: every binder a proof it wrote read, what each site binds ([`SiteClass`]), and `unused-case`, from the rows of matches of one arm, by whether their bodies read what their cases state ([`LoneArm`]). Each lint is decided by the stage that establishes its last fact, and what a proof reads is elaboration's: the decision is `documentation/design/tooling/a-lint-is-an-exact-finding-read-off-the-compilation.md`.

use {
    crate::LoneArm,
    curios_common::Said,
    curios_core::{Extent, Unread, WrittenBinder},
    curios_surface::{Lint, LintKind, SiteClass, binder_lints},
    std::collections::BTreeSet,
};

/// The binder lints `sites` come to, `read`, `class` and `fact` answering as [`binder_lints`] asks them, and the matches of `lone` that decide nothing.
///
/// A row of `lone` decides nothing where its body rests on its cases in no way of its own (`LoneArm::rests`), `case_read` says that nothing else read them and no binder it writes is read: its match is reported, once wherever it was elaborated more than once and every elaboration read nothing, and its binders are none of the binder lints'.
pub fn site_lints<'s>(
    sites: impl IntoIterator<Item = &'s Unread>,
    lone: &[LoneArm],
    case_read: impl Fn(&LoneArm) -> bool,
    read: impl Fn(&WrittenBinder) -> bool,
    class: impl Fn(&WrittenBinder) -> Option<SiteClass>,
    fact: impl Fn(&WrittenBinder) -> bool,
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
    let mut unused_cases = Vec::<&LoneArm>::new();
    for arm in lone {
        if lone
            .iter()
            .filter(|other| other.at == arm.at)
            .all(&decides_nothing)
            && unused_cases.iter().all(|reported| reported.at != arm.at)
        {
            unused_cases.push(arm);
        }
    }
    let in_unused_case = unused_cases
        .iter()
        .flat_map(|arm| arm.binders.iter().copied())
        .collect::<BTreeSet<_>>();

    binder_lints(sites, &in_unused_case, read, class, fact)
        .into_iter()
        .chain(unused_cases.iter().map(|arm| unused_case(arm.at)))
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
    }
}
