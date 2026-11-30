//! The rows where a law stops: each row a checker puts on the other side than its seed derives, with what each checker says and the finding or specification that holds why.
//!
//! One table, held equal to what each audit finds: a row that starts parting fails its audit until it is listed, and a listed row that stops parting fails it until the entry is deleted, which is what the commit that closes its finding, or that stage of its specification, does. A row both checkers refuse is no disagreement between them and is listed all the same, since its seed derives that it holds.

use super::*;

/// The audit that states a row.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Audit {
    Seeds,
    Typed,
    Arms,
    Heads,
    Types,
    Reversed,
    Chained,
    ChainedTyped,
    ChainedArms,
    ChainedHeads,
    ChainedTypes,
    Substituted,
    Guarded,
}

/// One row a checker puts on the other side than derived: the audit that states it, its name as that audit spells it, what each checker says, and the finding or specification that holds why, by its heading under `documentation/roadmap/`.
pub type Parted = (Audit, String, Answers, &'static str);

const THROUGH_AN_ARM: &str = "Conversion is transitive through an arm compared with no type";

/// Every row listed.
pub fn parted() -> Vec<Parted> {
    let mut parted = Vec::new();
    let mut list = |audit, row: String, answers| {
        parted.push((audit, row, answers, THROUGH_AN_ARM));
    };

    // At every place a seed is put. A literal's eta is taken by its shape against a neutral of any type, in both.
    for (seed, type_) in [
        (
            "unit eta at a type only an arm's case reveals, the literal",
            "Sel({}, opt)",
        ),
        (
            "unit eta at an argument's type only an arm's case reveals, the literal",
            "Nat",
        ),
    ] {
        let answers = Answers::both(true);
        list(Audit::Seeds, seed.to_owned(), answers);
        list(Audit::Reversed, format!("{seed}, reversed"), answers);
        for audit in [Audit::Typed, Audit::Arms, Audit::Heads, Audit::Types] {
            for context in names_under(audit, type_) {
                list(audit, format!("{seed} under {context}"), answers);
            }
        }
    }

    // Two neutrals in an arm, at a looked-up type with more than one inhabitant, are told apart by their heads.
    for fixed in [
        "a record whose components guards fix",
        "a struct whose fields guards fix",
        "a call whose components guards fix",
        "a function of a proof a guard on its call fixes",
    ] {
        for context in names_under(Audit::Guarded, "") {
            list(
                Audit::Guarded,
                format!("{fixed}, the chain under {context}"),
                Answers::both(false),
            );
        }
    }

    parted
}

/// Hold what `audit` found — each row a checker put on the other side than derived, with what each said — equal to the rows the table lists for it.
pub fn hold_to_the_table(audit: Audit, found: &[(String, Answers)]) {
    let listed = parted()
        .into_iter()
        .filter(|(stated_by, ..)| *stated_by == audit)
        .collect::<Vec<_>>();
    let mut failures = Vec::new();
    for (row, answers) in found {
        match listed.iter().find(|(_, listed, ..)| listed == row) {
            Some((_, _, listed, _)) if listed == answers => {}
            Some((_, _, listed, _)) => failures.push(format!(
                "`{row}` is listed as {listed}, and is now {answers}"
            )),
            None => failures.push(format!("`{row}` is {answers}, and is not listed")),
        }
    }
    for (_, row, _, finding) in &listed {
        if !found.iter().any(|(found, _)| found == row) {
            failures.push(format!(
                "`{row}` is listed under \"{finding}\", and both checkers now put it where its seed derives"
            ));
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}
