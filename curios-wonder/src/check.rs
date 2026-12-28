//! `curios check`: the one command that checks.
//!
//! The same subjects, the same records, the same rendering: a lint is a diagnostic the compilation reports and nothing stops on, and this subcommand is where it turns into an exit code. What it adds is the one lint no unit can decide alone — a declared dependency nothing in the package wrote, decided here off the union of the prefixes every unit spelled ([`unused_dependencies`]) — and it asks only when the subject is the package entire, because a dependency is a fact of the package and a file asked about alone reaches what it reaches.

#[cfg(test)]
mod tests;

use {
    crate::{Answering, Asked, Diagnosed, Severity},
    curios_common::{Kind, Qualifier, Report},
    curios_module::Overlay,
    curios_package::{Selection, standing_in},
    curios_pipeline::Judging,
    curios_surface::{Lint, LintKind},
    std::collections::BTreeSet,
};

/// What `curios check` found, each distinct fact counted once: its lints, an unused dependency among them, the errors beside them, and the written goals. A lint or an error is exit 1, goals and nothing else the incomplete state `run` exits 2 on, and none of the three exit 0.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub struct Checked {
    pub lints: usize,
    pub errors: usize,
    pub goals: usize,
}

/// `curios check [SUBJECT]...`: every diagnostic, goal and lint of what each of `selections` selects, in their order, rendered to stdout as one report, each distinct fact once, and for the package entire every dependency nothing reached. `telling` is told of each subject's compile as it goes and why, where a cabinet took nothing of what the check compiled, which changes neither the report nor what is returned.
pub fn check(
    judging: &Judging,
    selections: Vec<Selection>,
    telling: &mut dyn Answering,
) -> Result<Checked, Box<Report>> {
    let overlay = Overlay::default();
    let mut seen = Renderings::default();
    let reader = telling.reader();
    let mut checked = Checked::default();

    for selection in selections {
        // A dependency is a fact of the package, so only the package entire is asked which of its dependencies nothing reached. One whose row says where a delivered package's own dependency is fetched from is of use unreached.
        let dependencies = match &selection {
            Selection::Entire(entire) => {
                let standing = standing_in(&entire.governing)?;
                let declared = entire.governing.package.dependencies.keys();

                Some(
                    declared
                        .filter(|name| !standing.contains(*name))
                        .cloned()
                        .collect::<Vec<_>>(),
                )
            }
            Selection::Library(_) | Selection::Program(_) | Selection::Module(_) => None,
        };

        // Known where every subject's is: one that did not lower, or that holds an item the parser could not read, may reach any of them.
        let mut reached = Some(BTreeSet::new());
        for asked in Asked::every(selection)? {
            let Diagnosed {
                diagnostics,
                reached: unit_reached,
                ..
            } = asked.diagnosed(judging, &overlay, telling);
            reached = reached.zip(unit_reached).map(|(mut reached, unit)| {
                reached.extend(unit);
                reached
            });
            for diagnostic in diagnostics {
                if seen.insert_rendered(diagnostic.rendered(&reader)) {
                    match diagnostic.severity {
                        Severity::Lint => checked.lints += 1,
                        Severity::Error => checked.errors += 1,
                        Severity::Goal => checked.goals += 1,
                    }
                }
            }
        }

        if let (Some(dependencies), Some(reached)) = (dependencies, reached) {
            for lint in unused_dependencies(&dependencies, &reached) {
                let rendered = lint.report(&[]).rendered(Kind::Lint, &reader);
                if seen.insert_rendered(rendered) {
                    checked.lints += 1;
                }
            }
        }
    }

    if !seen.rendered.is_empty() {
        let answer = telling.answering();
        answer(format_args!("{}\n", seen.rendered.join("\n\n")));
    }
    Ok(checked)
}

/// Renderings in the order they arrived, each distinct one once, since the subjects of a package overlap on their library.
#[derive(Default)]
struct Renderings {
    rendered: Vec<String>,
    distinct: BTreeSet<String>,
}

impl Renderings {
    /// Keep `rendering` where it is the first of its text, answering whether it is.
    fn insert_rendered(&mut self, rendering: String) -> bool {
        let first = self.distinct.insert(rendering.clone());
        if first {
            self.rendered.push(rendering);
        }

        first
    }
}

/// The `unused-dependency` lints of a package: each dependency `declared` names whose prefix nothing in the package *wrote* (`reached`), standing in no text, since its row is the package's manifest's. Exact, where a language with externals could only guess: a dependency mounts at its name and is reached only by a reference that names it.
///
/// Spelling rather than resolution, which is the same basis the refusal uses — one rule enforced one way. Resolution would report almost nothing unused: a re-export means the path a reference resolves to need not be the path it was written under, so a program naming `/std/Nat` resolves into `/sys` without having spelled it.
fn unused_dependencies<'a>(
    declared: impl IntoIterator<Item = &'a String>,
    reached: &BTreeSet<Qualifier>,
) -> Vec<Lint> {
    declared
        .into_iter()
        .filter(|name| !reached.contains(&Qualifier::from([name.as_str()])))
        .map(|name| {
            Lint::unused(
                LintKind::UnusedDependency,
                None,
                "dependency",
                name,
                "delete its row",
            )
        })
        .collect()
}
