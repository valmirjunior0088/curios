//! The `tests` query: every test a subject declares, as `{ path }` records — read off its lowered module's tests (`curios_core::Definitions::tests`) by the compilation that would build the subject, executing nothing. A rung is a constructor the body builds at run time, so a record deliberately does not name one.

use {
    crate::{DeclaredTest, Overlaid, Subject, open, overlaid},
    curios_module::{Overlay, PreparedText},
    curios_pipeline::{
        Cache, CompileError, EntryTail, Fold, Judging, Progress, declared_test_paths,
    },
    curios_surface::Lowered,
    curios_unit::Unit,
    curios_verdict::Verdicts,
    std::cell::RefCell,
};

/// Every test `subject` declares, in the order its test program schedules them — a library's own for a unit subject, the entry's own for a program. `overlay` and `cache` behave exactly as they do for `diagnostics`: unsaved text wins over the disk, and the cabinet is read, and filed into where a question may.
pub fn declared_tests(
    judging: &Judging,
    subject: Subject,
    overlay: &Overlay,
    cache: Option<&Verdicts>,
    progress: &mut dyn FnMut(Progress<'_>),
) -> Result<Vec<DeclaredTest>, CompileError> {
    let reached = cache.map(|cache| Overlaid::over(cache, overlay));
    let cache = reached.as_ref().map(|cache| cache as &dyn Cache);

    let paths = match subject {
        Subject::Unit { scoped } => {
            let scoped = scoped.with_overlay(overlay).tested();
            Fold::new(judging, &scoped.scope, cache).test_paths(&scoped.unit, &mut *progress)?
        }
        Subject::Entry {
            units,
            origin,
            declares,
            package,
        } => {
            let (entrypoint, loader) =
                open(origin, declares, package.as_ref(), overlay).map_err(|refusal| {
                    CompileError::Failure(
                        refusal
                            .into_iter()
                            .map(|diagnostic| diagnostic.report)
                            .collect(),
                    )
                })?;
            let units = overlaid(units, overlay);
            // Read off the program's lowering, as its test program schedules them: its elaborated module stores its items in dependency order.
            let lowered = RefCell::new(Vec::new());
            let read =
                |_: &[&Unit], text: &PreparedText, _: Option<&curios_core::Entrypoint<Lowered>>| {
                    *lowered.borrow_mut() = declared_test_paths(text.core());
                };
            Fold::new(judging, &units, cache)
                .reading(&read)
                .check(
                    &entrypoint,
                    &loader.tested(),
                    EntryTail::Program,
                    |_| {},
                    &mut *progress,
                )?
                .verdict?;

            lowered.into_inner()
        }
        // Read off the unit the text reads to, which holds its tests as the text writes them.
        Subject::CoreText { origin } => {
            let (source, module) = origin
                .read(overlay)
                .map_err(|refusal| CompileError::Failure(vec![refusal.report]))?;
            Fold::new(judging, &[], cache).core_text_unit(
                &source,
                module,
                &mut *progress,
                |_, unit| declared_test_paths(unit.core()),
            )?
        }
    };

    Ok(paths
        .into_iter()
        .map(|path| DeclaredTest { path })
        .collect())
}
