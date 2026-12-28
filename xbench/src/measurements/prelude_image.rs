//! What the stored prelude costs to restore and to certify again, and what its images hold.

use {
    super::Heaviest,
    crate::{Measure, phase, read},
    curios_cert::{Alongside, certify_declarations},
    curios_core::{Cost, DEFAULT_BUDGET, Item},
    curios_erase::{Erasures, erase_unit},
    curios_prelude::{test_support::*, with_prelude},
    curios_surface::SYNTAX,
    std::thread,
};

/// The costs of the stored prelude, taken over the image: the figures `curios-package`'s README and `curios-elab`'s budget floors cite.
///
/// # How to read it
///
/// `cargo xbench measure stored_prelude_measurements` takes it: `cold restore`, both roots restored on a thread that had restored neither, and for each root `<root>/re-erasing` and `<root>/certifying`, each step's time, `<root>/refusals`, `<root>/heaviest declaration/units`, the units its heaviest declaration spent, `<root>/deepest declaration/depth` and `/frame units`, the deepest level any declaration of it reached and what the frame row charged for that, and `<root>/items`, `/definitions`, `/witnesses`, `/inductives`, `/structures` and `/concepts`.
///
/// It judges no figure, and stops only where a root does not restore, certify or erase again. What it does not cover: what elaborating the roots costs is `prelude_build_measurements`', and what each declaration costs the trace `cargo xbench sit prelude_build_measurements --profile <PATH>` writes.
///
/// # Its records
///
/// `cargo xbench report stored_prelude_measurements` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn stored_prelude_measurements() {
    // A restore happens once per thread, so a *cold* one needs a thread that has not had one — measuring it on this thread would measure a thread-local read. The thread is handed the taking's recorder, which a phase records under.
    let cold = thread::spawn(curios_tracing::heard(|| {
        phase(&[], || with_prelude(|_| ()))
    }))
    .join()
    .expect("the restoring thread");

    with_prelude(|prelude| {
        cold.read("cold restore", None);

        // Per root, against the roots before it: the figures are per *unit*, and the prelude is two of them, so summing them would report a cost no single operation has.
        let mut cores = Vec::new();
        let mut places = Vec::new();
        let mut records = Vec::new();
        let mut units = Vec::new();

        for (index, root) in prelude.iter().enumerate() {
            let core = root.core();
            let name = root
                .mounts()
                .first()
                .map(|mount| mount.prefix.join())
                .unwrap_or_else(|| "?".to_string());
            // Certified, then erased through the certifier that accepted it, as the build makes the root.
            let globals = certified(&prelude[..index]);
            let certification = phase(&[], || {
                certify_declarations(
                    core,
                    DEFAULT_BUDGET,
                    None,
                    &globals,
                    None,
                    Alongside::default(),
                )
            });
            certification.read(&format!("{name}/certifying"), None);
            let heaviest = Heaviest::of(&certification.profile, "curios_cert");
            let (rechecked, mut certifier) = certification.answer;
            let accepted = rechecked
                .accepted()
                .expect("a stored prelude root is certified");

            phase(&[], || {
                erase_unit(
                    &mut certifier,
                    Erasures::of(&cores, &places, &records, &units),
                    accepted,
                    None,
                    SYNTAX,
                )
                .expect("a stored prelude root re-erases")
            })
            .read(&format!("{name}/re-erasing"), None);

            let definitions: usize = core
                .items
                .iter()
                .map(|item| match item {
                    Item::Def(_) | Item::Foreign(_) => 1,
                    Item::Rec(rec) => rec.definitions().len(),
                    Item::Nominal(nominals) => nominals.entries().len(),
                })
                .sum();

            for (figure, count) in [
                ("refusals", rechecked.refusals().len() as u64),
                (
                    "heaviest declaration/units",
                    heaviest.as_ref().map_or(0, |heaviest| heaviest.units),
                ),
                (
                    "deepest declaration/depth",
                    heaviest.as_ref().map_or(0, |heaviest| heaviest.depth),
                ),
                (
                    "deepest declaration/frame units",
                    heaviest.as_ref().map_or(0, |heaviest| {
                        heaviest.depth.saturating_mul(Cost::FRAME.get())
                    }),
                ),
                ("items", core.items.len() as u64),
                ("definitions", definitions as u64),
                ("witnesses", core.witnesses().len() as u64),
                ("inductives", core.induct_decls().len() as u64),
                ("structures", core.struct_decls().len() as u64),
                ("concepts", core.concepts().len() as u64),
            ] {
                read(&format!("{name}/{figure}"), Measure::Count, None, count);
            }

            cores.push(core);
            places.push(root.places());
            records.push(root.certification());
            units.push(root.erased());
        }
    });
}
