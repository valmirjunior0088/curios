//! The inventories of the restored prelude, read and never asserted: where the certifier disagrees with the elaborator, the universe parameters its definitions take, which of them a family's and a definition's values hold, and how a family uses its parameters. A change to how a walk reads a type moves a scheme or a vector without refusing anything, and the archive's build reports only refusals, so each is read name by name and two records compare it member by member.

use {
    crate::{Measure, read},
    curios_cert::{Alongside, Error, certify_definitions},
    curios_core::{DEFAULT_BUDGET, Global, Item, Polarity, Term, Variance},
    curios_module::SYNTAX,
    curios_prelude::{test_support::*, with_prelude},
    curios_surface::{Faithful, FaithfulUniverse},
    std::collections::BTreeMap,
};

/// A term's printed head, clipped: enough to tell one refusal's shape from another's without a standard-library type in a figure's name.
fn head(term: &Term) -> String {
    let rendered = term.faithful(&SYNTAX).to_string();
    let rendered = rendered.split_whitespace().collect::<Vec<_>>().join(" ");

    match rendered.char_indices().nth(44) {
        Some((cut, _)) => format!("{}…", &rendered[..cut]),
        None => rendered,
    }
}

/// The class a refusal is tallied under.
///
/// Deliberately mechanical: the variant, plus for a mismatch the two sides' printed heads. Naming classes like "index inversion" here would be inventing categories from a heuristic; the point of the tally is to let the categories fall out of it.
fn class(error: &Error) -> String {
    match error {
        Error::Mismatch { inferred, expected } => {
            format!("Mismatch  {}  vs  {}", head(inferred), head(expected))
        }
        other => {
            let rendered = format!("{other:?}");

            rendered
                .split(['(', ' ', '{'])
                .next()
                .unwrap_or("?")
                .to_string()
        }
    }
}

/// Every item the certifier refuses across the whole fixed prelude, by class: the inventory beside the build's own walk, which panics on the first refusal. A walk that stopped at the first refusal would say nothing of what lies past it; this one walks to the end with each verdict independent of the others (`curios_cert::certify_definitions`), each root against the roots before it, the environment it was elaborated in, so the classes are counted rather than met one build at a time.
///
/// The restored image is the subject, named directly: a compiled module carries only its own items, so no program reaches the standard library by compiling. An abort rather than a tally is a finding: nothing here is wrapped in a catch, a certifier that aborts being one to fix.
///
/// # How to take it
///
/// `cargo xbench measure certifier_disagreements` takes it: `items`, how many the prelude holds, `refusals`, how many of them the certifier refuses, `class/<class>`, how many of each class, and a figure of one for each item refused, `refused/<name>`, its class written to standard error beside it.
///
/// # Its records
///
/// `cargo xbench report certifier_disagreements` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn certifier_disagreements() {
    with_prelude(|prelude| {
        let mut verdicts = Vec::new();

        // Each root against the roots before it, which is the environment it was elaborated in: walking `/std` from an empty one would tally a refusal per intrinsic carrier it wraps and say nothing about the certifier.
        for (index, root) in prelude.iter().enumerate() {
            let globals = certified(&prelude[..index]);
            let (rechecked, _) = certify_definitions(
                root.core(),
                DEFAULT_BUDGET,
                None,
                &globals,
                None,
                Alongside::default(),
                SYNTAX,
            );
            verdicts.extend(rechecked.into_refusals());
        }

        let mut tally = BTreeMap::<String, usize>::new();
        for verdict in &verdicts {
            *tally.entry(class(&verdict.error)).or_default() += 1;
        }

        for (figure, count) in [
            ("items", items(prelude).count()),
            ("refusals", verdicts.len()),
        ] {
            read(figure, Measure::Count, None, count as u64);
        }
        for (class, count) in &tally {
            read(
                &format!("class/{class}"),
                Measure::Count,
                None,
                *count as u64,
            );
        }
        for verdict in &verdicts {
            let name = match &verdict.name {
                Some(name) => name.faithful().to_string(),
                None => "<entrypoint>".to_string(),
            };
            read(&format!("refused/{name}"), Measure::Count, None, 1);
            eprintln!("{name}  —  {}", class(&verdict.error));
        }
    });
}

/// The finalized universe scheme of every definition and `foreign` of the prelude: how many parameters it takes and the constraints among them. A change to how conversion identifies levels, or to where a level settles, moves a signature without refusing anything, and the archive's build reports only refusals. A count alone hides a move that keeps it, two parameters merged where a third appears, so each definition is read by its name and two records compare it.
///
/// # How to take it
///
/// `cargo xbench measure universe_parameter_census` takes it: `definitions`, how many the prelude holds, a `foreign` counted as one, `definitions taking a universe parameter` and `universe parameters`, how many they take together, and for each definition taking one, `<definition>/parameters`, how many, and a figure of one for each constraint its scheme holds, `<definition>/constraint/<lower> ≤ <upper>`; its type is written to standard error beside its name and its count.
///
/// # Its records
///
/// `cargo xbench report universe_parameter_census` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn universe_parameter_census() {
    with_prelude(|prelude| {
        let (mut definitions, mut polymorphic, mut parameters) = (0, 0, 0);
        for (name, context, stated) in items(prelude).flat_map(Item::schemes) {
            definitions += 1;
            if context.parameter_count == 0 {
                continue;
            }
            polymorphic += 1;
            parameters += context.parameter_count;

            let name = name.faithful();
            read(
                &format!("{name}/parameters"),
                Measure::Count,
                None,
                context.parameter_count as u64,
            );
            for constraint in &context.constraints {
                read(
                    &format!(
                        "{name}/constraint/{} ≤ {}",
                        constraint.lower.faithful(),
                        constraint.upper.faithful()
                    ),
                    Measure::Count,
                    None,
                    1,
                );
            }
            // The type is the first of the terms a scheme generalizes.
            let type_ = stated[0].faithful(&SYNTAX).to_string().replace('\n', " ");
            eprintln!("{name}\t{}\t{type_}", context.parameter_count);
        }

        for (figure, count) in [
            ("definitions", definitions),
            ("definitions taking a universe parameter", polymorphic),
            ("universe parameters", parameters),
        ] {
            read(figure, Measure::Count, None, count as u64);
        }
    });
}

/// Which universe parameters of the prelude's families are irrelevant: each family's vector as the archive carries the one `curios-analysis`'s `variance_vectors` computed, a level either irrelevant or invariant. A change to how the walk reads a type moves a vector without refusing anything, so each family is read by its name and two records compare it.
///
/// # How to take it
///
/// `cargo xbench measure family_variance_inventory` takes it: `families`, how many the prelude declares, `families with no universe parameter`, `levels`, how many the others carry together, and `irrelevant` and `invariant`, how many of those are each; and for each family carrying one, `<family>/levels`, how many, and a figure of one for each irrelevant level, `<family>/irrelevant/<level>`, a level named by its place from nought.
///
/// # Its records
///
/// `cargo xbench report family_variance_inventory` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn family_variance_inventory() {
    with_prelude(|prelude| {
        let families = prelude
            .iter()
            .flat_map(|root| {
                let core = root.core();
                let inducts = core.induct_decls().into_iter().map(|(name, declaration)| {
                    let count = declaration.universe_context().parameter_count;
                    (name, (0..count).map(|i| declaration.variance(i)).collect())
                });
                let structs = core.struct_decls().into_iter().map(|(name, declaration)| {
                    let count = declaration.universe_context.parameter_count;
                    (name, (0..count).map(|i| declaration.variance(i)).collect())
                });
                inducts.chain(structs).collect::<Vec<_>>()
            })
            .collect::<BTreeMap<Global, Vec<Variance>>>();

        for (name, vector) in families.iter().filter(|(_, vector)| !vector.is_empty()) {
            let name = name.faithful();
            read(
                &format!("{name}/levels"),
                Measure::Count,
                None,
                vector.len() as u64,
            );
            for (level, variance) in vector.iter().enumerate() {
                if *variance == Variance::Irrelevant {
                    read(
                        &format!("{name}/irrelevant/{level}"),
                        Measure::Count,
                        None,
                        1,
                    );
                }
            }
        }

        let levels = families.values().map(Vec::len).sum::<usize>();
        let irrelevant = families
            .values()
            .flatten()
            .filter(|variance| **variance == Variance::Irrelevant)
            .count();
        for (figure, count) in [
            ("families", families.len()),
            (
                "families with no universe parameter",
                families.values().filter(|vector| vector.is_empty()).count(),
            ),
            ("levels", levels),
            ("irrelevant", irrelevant),
            ("invariant", levels - irrelevant),
        ] {
            read(figure, Measure::Count, None, count as u64);
        }
    });
}

/// How each of the prelude's families uses its parameters: each family's vector as the archive carries the one `curios-analysis`'s `positivity_vectors` computed, and a tally of the polarities over every parameter. A change to how the walk reads a type moves a vector without refusing anything, so each family is read by its name and two records compare it.
///
/// # How to take it
///
/// `cargo xbench measure polarity_census` takes it: `families`, how many the prelude declares, `families with no parameter`, and `parameters/<polarity>`, how many parameters of the others stand at each polarity; and a figure of one for each parameter of each family taking one, `<family>/<parameter>/<polarity>`, a parameter named by its place from nought.
///
/// # Its records
///
/// `cargo xbench report polarity_census` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn polarity_census() {
    with_prelude(|prelude| {
        let families = prelude
            .iter()
            .flat_map(|root| {
                let core = root.core();
                let inducts = core
                    .induct_decls()
                    .into_iter()
                    .map(|(name, declaration)| (name, declaration.polarities().to_vec()));
                let structs = core
                    .struct_decls()
                    .into_iter()
                    .map(|(name, declaration)| (name, declaration.polarities.clone()));
                inducts.chain(structs).collect::<Vec<_>>()
            })
            .collect::<BTreeMap<Global, Vec<Polarity>>>();

        let mut tally = BTreeMap::<String, usize>::new();
        for (name, vector) in &families {
            for (parameter, polarity) in vector.iter().enumerate() {
                read(
                    &format!("{}/{parameter}/{polarity:?}", name.faithful()),
                    Measure::Count,
                    None,
                    1,
                );
                *tally.entry(format!("{polarity:?}")).or_default() += 1;
            }
        }

        for (figure, count) in [
            ("families", families.len()),
            (
                "families with no parameter",
                families.values().filter(|vector| vector.is_empty()).count(),
            ),
        ] {
            read(figure, Measure::Count, None, count as u64);
        }
        for (polarity, count) in tally {
            read(
                &format!("parameters/{polarity}"),
                Measure::Count,
                None,
                count as u64,
            );
        }
    });
}

/// Which universe parameters of the prelude's definitions their values hold: each definition outside a recursive group that takes one, a level either irrelevant or invariant, as its unit files the vector `curios-elab`'s `definition_variances` read where the definition's levels closed, a vector holding no irrelevant level filed as none. A recursive member files none and is counted apart.
///
/// # How to take it
///
/// `cargo xbench measure definition_variance_inventory` takes it: `definitions outside a group`, a `foreign` counted as one, `definitions outside a group taking a universe parameter`, `universe parameters`, how many those take together, `irrelevant` and `invariant`, how many of those are each, and `recursive members taking a universe parameter`, which carry no vector; and for each definition taking one, `<definition>/levels`, how many, and a figure of one for each irrelevant level, `<definition>/irrelevant/<level>`, a level named by its place from nought.
///
/// # Its records
///
/// `cargo xbench report definition_variance_inventory` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn definition_variance_inventory() {
    with_prelude(|prelude| {
        let mut definitions = 0;
        let mut polymorphic = 0;
        let mut recursive = 0;
        let mut parameters = 0;
        let mut irrelevant = 0;
        let filed = prelude
            .iter()
            .flat_map(|root| root.core().items.iter().map(move |item| (root, item)));
        for (root, item) in filed {
            let (name, context) = match item {
                Item::Let(definition) => (definition.name, &definition.universe_context),
                Item::Foreign(foreign) => (foreign.name, &foreign.universe_context),
                Item::Rec(_) | Item::Nominal(_) => {
                    recursive += item
                        .definitions()
                        .iter()
                        .filter(|definition| definition.universe_context.parameter_count > 0)
                        .count();
                    continue;
                }
            };
            definitions += 1;
            let count = context.parameter_count;
            if count == 0 {
                continue;
            }
            polymorphic += 1;
            parameters += count;

            let variances = root
                .traces()
                .classified(&name)
                .map(|classified| classified.vectors.variances.as_slice())
                .unwrap_or_default();
            let name = name.faithful();
            read(
                &format!("{name}/levels"),
                Measure::Count,
                None,
                count as u64,
            );
            for (level, variance) in variances.iter().enumerate() {
                if *variance == Variance::Irrelevant {
                    irrelevant += 1;
                    read(
                        &format!("{name}/irrelevant/{level}"),
                        Measure::Count,
                        None,
                        1,
                    );
                }
            }
        }

        for (figure, count) in [
            ("definitions outside a group", definitions),
            (
                "definitions outside a group taking a universe parameter",
                polymorphic,
            ),
            ("universe parameters", parameters),
            ("irrelevant", irrelevant),
            ("invariant", parameters - irrelevant),
            ("recursive members taking a universe parameter", recursive),
        ] {
            read(figure, Measure::Count, None, count as u64);
        }
    });
}
