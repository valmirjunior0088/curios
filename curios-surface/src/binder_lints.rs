//! The binder lints: `unused-binder`, `unused-let`, `unit-wildcard` and `used-wildcard`, from the sites the lowering found no written name reads ([`curios_core::Unread`]), worded by what each site binds ([`SiteClass`]). What else reads a binder, and what a site binds, is elaboration's to say, which decides them where it files a declaration's record: the decision is `documentation/design/tooling/a-lint-is-an-exact-finding-read-off-the-compilation.md`.

use {
    crate::{Lint, LintKind, LintNote},
    curios_common::Said,
    curios_core::{Extent, Unread, WrittenBinder},
    std::collections::BTreeSet,
};

/// What a written site binds, as far as a lint's wording reads it: decided off the type the site was opened at, reduced at its declaration's close, and absent where that type was left a metavariable, the reduction ran out of its allowance, or it is neither.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[curios_archive::archived]
pub enum SiteClass {
    /// `{}`, which `()` names and checks.
    Unit,
    /// An action: a value a `!` would run where the site stands — one whose type reduces to `Io`, to a struct that wraps one in one field and has a `Monad` of its own, or to an application of the monad of the region a `let` stands in.
    Action,
    /// An action no `!` runs where it is bound, as far as that is known there: outside a function's body, or where the region is no monad's or is of one nothing embeds the action in.
    Stranded,
}

/// The term a proof the elaborator wrote was written for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ProofAsked {
    pub at: Extent,
    /// Whether the proof is that a case the match at `at` leaves out cannot occur, where its reader wrote nothing that asks for one. It is a bound's otherwise.
    pub case: bool,
}

/// The lints `sites` come to: each reported, a `_` only where it binds `{}` or a proof the elaborator wrote reads a fact through it, where `fact` says, less every named binder `read` holds of — one such a proof reads, which is used though no written name reaches it — and every one of `cases`, the binders of the rows `unused-case` reports whole. A `let` none of whose binders is read either way does nothing, whatever its value, unless `rests` says that something rests on it in a way no binder of it does: it is reported whole, once, and its binders are none of `unused-binder`'s. `class` says what a binder binds where elaboration decided it, which words the way out.
pub fn binder_lints<'s, 'f>(
    sites: impl IntoIterator<Item = &'s Unread>,
    cases: &BTreeSet<WrittenBinder>,
    rests: impl Fn(&Unread) -> bool,
    read: impl Fn(&WrittenBinder) -> bool,
    class: impl Fn(&WrittenBinder) -> Option<SiteClass>,
    fact: impl Fn(&WrittenBinder) -> Option<&'f [ProofAsked]>,
) -> Vec<Lint> {
    let sites = sites.into_iter().collect::<Vec<_>>();
    let does_nothing = |site: &Unread| {
        matches!(site, Unread::Let { .. }) && !site.binders().iter().any(&read) && !rests(site)
    };
    let in_dead_let = sites
        .iter()
        .filter(|site| does_nothing(site))
        .flat_map(|site| site.binders())
        .copied()
        .collect::<BTreeSet<_>>();
    let reported = |binder: &WrittenBinder| {
        !read(binder) && !in_dead_let.contains(binder) && !cases.contains(binder)
    };

    sites
        .into_iter()
        .filter(|site| match site {
            Unread::Binder { binder, .. } => reported(binder),
            // A `_` a proof reads a fact through is asked for a name, and one of `{}` to be `()`, which refuses a value that stops being one; a `_` of anything else is the slot it should be.
            Unread::Wildcard {
                binder, in_type, ..
            } => {
                fact(binder).is_some()
                    || !in_type && reported(binder) && class(binder) == Some(SiteClass::Unit)
            }
            Unread::Let { .. } => does_nothing(site),
        })
        .map(|site| match site {
            Unread::Wildcard {
                at,
                binder,
                alternative,
                ..
            } => match fact(binder) {
                Some(read) => used_wildcard(*at, *alternative, read),
                None => worded(site, &class),
            },
            _ => worded(site, &class),
        })
        .collect()
}

/// A `_` a proof the elaborator wrote reads a fact through, underlined at it: `_` says that nothing reads what it binds, and a name is what tells a reader, and a report of the facts in scope, which fact it is. The note stands at the first of `read`, the places the proofs were written for: nothing the reader wrote there names the `_`.
fn used_wildcard(at: Option<Extent>, alternative: bool, read: &[ProofAsked]) -> Lint {
    let mut said = Said::line("used wildcard");
    said.stating("a proof the compiler wrote reads what this `_` binds");
    said.stating("give it a name: `_` says that nothing reads it");
    if alternative {
        said.stating("the alternatives of an arm bind the same names");
        said.stating("bind it in every one");
        said.stating("or write this one as an arm of its own");
    }

    let note = read.split_first().map(|(first, others)| {
        let here = match first.case {
            true => "read by the proof that a case left out here cannot occur",
            false => "read by the proof the compiler wrote here",
        };

        LintNote {
            at: first.at,
            message: match others.len() {
                0 => here.to_string(),
                others => format!("{here}, and by {others} more"),
            },
        }
    });

    Lint {
        kind: LintKind::UsedWildcard,
        said,
        at,
        note,
    }
}

/// What `site` is reported as, where it stands, its way out worded by what `class` says a binder binds.
fn worded(site: &Unread, class: impl Fn(&WrittenBinder) -> Option<SiteClass>) -> Lint {
    match site {
        // A binder nothing referenced, underlined at the word. The binder stays where the shape it fills needs a slot, and the name goes: `()` takes the place of one of `{}`, which refuses a value that stops being one, and `_` the place of any other.
        Unread::Binder {
            name,
            at,
            binder,
            field,
        } => {
            let way_out = match class(binder) {
                // The name is the field's label too, which neither `_` nor `()` is.
                _ if *field => "leave the field out of the pattern",
                Some(SiteClass::Unit) => "write `()` in its name's place",
                Some(SiteClass::Action | SiteClass::Stranded) | None => {
                    "write `_` in its name's place"
                }
            };
            let mut lint = Lint::unused(LintKind::UnusedBinder, *at, "binder", name, way_out);
            // A `_` before a name keeps a declaration unused and no binder, which `_` alone does: what another language's habit expects is said where it fails.
            if name.to_string().starts_with('_') {
                lint.said
                    .stating("a `_` before a name keeps a declaration unused, and no binder");
            }
            lint
        }
        // A `_` that binds `{}`, underlined at it: `()` checks what `_` discards.
        Unread::Wildcard { at, .. } => {
            let mut said = Said::line("unit wildcard");
            said.stating("this `_` binds `{}`");
            said.stating("write `()`, which refuses a value that stops being `{}`");
            Lint {
                kind: LintKind::UnitWildcard,
                said,
                at: *at,
                note: None,
            }
        }
        // A `let` that does nothing, underlined at its pattern: its value runs no action, so it is deleted with nothing lost — or, where it holds an action, run as was likely meant.
        Unread::Let {
            name,
            at,
            binders,
            bare,
            ..
        } => {
            let class = match binders.as_slice() {
                // What a pattern takes out of the value is a part of it, and not what the `let` would run.
                [binder] if *bare => class(binder),
                _ => None,
            };
            let action = matches!(class, Some(SiteClass::Action | SiteClass::Stranded));
            let mut said = Said::line("unused let");
            match (name, action) {
                (Some(name), true) => {
                    said.stating(format_args!(
                        "`{name}` is an action this program never runs"
                    ));
                }
                (None, true) => {
                    said.stating("this `_` is an action this program never runs");
                }
                (Some(name), false) => {
                    said.stating(format_args!(
                        "`{name}` is never used, and its value runs no action"
                    ));
                }
                (None, false) => {
                    said.stating("nothing reads this `let`, and its value runs no action");
                }
            }
            match class {
                Some(SiteClass::Action) => said.stating("run it with `!`, or delete it"),
                Some(SiteClass::Stranded) => {
                    said.stating("no `!` runs it here, so delete it");
                    said.stating("or bind it in a function that answers an action");
                }
                Some(SiteClass::Unit) | None => said.stating("delete it"),
            }
            Lint {
                kind: LintKind::UnusedLet,
                said,
                at: *at,
                note: None,
            }
        }
    }
}
