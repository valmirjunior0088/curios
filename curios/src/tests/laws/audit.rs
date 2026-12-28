//! The audit of the seeds: the conditions a theory kept in conversion must meet — Coq Modulo Theory's, whose metatheory with strong elimination is Jouannaud and Strub's (2017) — put to both checkers at every rule they convert by.
//!
//! Conversion stays symmetric (each seed reversed), transitive (two seeds chained through a side they share) and closed under substitution (each seed at a compound term), with each checker asked alone, and a seed a checker lets go under one of them is a row of the table of parted rows; and constructors stay free, which is what inversion reads when it concludes a clash (a case split on an equation between distinct constructors needs no arm).

use super::*;

/// A case split on an equation between two distinct constructors needs no arm, at every intrinsic case inversion distinguishes: two literals, a successor against zero, a cons against the empty word, and two packed heads. The control is an equation inversion cannot refute, which still demands its arm.
#[test]
fn distinct_constructors_stay_distinct() {
    let refuted = [
        "x: Nat",
        "Eq()(0, 1)",
        "Eq()(x + 1, 0)",
        "Eq()(+0, +1)",
        "Eq()(true, false)",
    ]
    .to_vec();
    let (binders, equations) = refuted.split_first().unwrap();
    let words = [
        ("a: Nat, xs: List(Nat)", "Eq()([a, ..xs], [])"),
        ("k: Byte, bs: Bytes", "Eq()(0x[k, ..bs], 0x[])"),
        ("bs: Bytes, cs: Bytes", "Eq()(0x[0, ..bs], 0x[1, ..cs])"),
    ];
    let items = equations
        .iter()
        .map(|equation| (binders.to_string(), equation.to_string()))
        .chain(
            words
                .iter()
                .map(|(binders, equation)| (binders.to_string(), equation.to_string())),
        )
        .enumerate()
        .map(|(index, (binders, equation))| {
            format!("let absurd{index}({binders}, p: {equation}) -> Nat => match p end;")
        })
        .collect::<Vec<_>>();
    let source = format!("{IMPORTS}\n{}\nIo/pure(())", items.join("\n"));
    if let Err(error) = typecheck(&source) {
        let failures = items
            .iter()
            .filter(|item| typecheck(&format!("{IMPORTS}\n{item}\nIo/pure(())")).is_err())
            .cloned()
            .collect::<Vec<_>>();
        panic!("{}\n{error}", failures.join("\n"));
    }

    let control = format!(
        "{IMPORTS}\nlet unrefuted(x: Nat, p: Eq()(x, 1)) -> Nat => match p end;\nIo/pure(())"
    );
    let refusal = typecheck(&control).expect_err("an equation that may hold still demands its arm");
    assert!(refusal.contains("no arm matches `refl()`"), "{refusal}");
}

/// Hold `rows` — each a name, a row and whether its seeds derive that it holds — to their derived sides in both checkers asked alone, but for the rows the table lists.
fn seeds_keep_their_side(audit: Audit, name: &str, rows: Vec<(String, (String, String), bool)>) {
    // An audit that generated nothing would pass having asked nothing.
    assert!(!rows.is_empty());
    let stated = rows
        .iter()
        .map(|(_, row, _)| row.clone())
        .collect::<Vec<_>>();
    let answers = asked_alone(STRUCTURAL, name, &stated);
    let found = rows
        .into_iter()
        .zip(answers)
        .filter(|((_, _, holds), answers)| *answers != Answers::both(*holds))
        .map(|((name, _, _), answers)| (name, answers))
        .collect::<Vec<_>>();
    hold_to_the_table(audit, &found);
}

/// Every seed with its sides swapped: a relation a checker decided in one direction alone would follow which side a walk happens to hold.
#[test]
fn every_seed_keeps_its_side_reversed() {
    let rows = SEEDS
        .iter()
        .flat_map(|seeds| {
            seeds.seeds.iter().map(|seed| {
                (
                    format!("{}, reversed", seed.rule),
                    (
                        seeds.binders.to_owned(),
                        claim(seeds.type_, seed.right, seed.left),
                    ),
                    seed.holds,
                )
            })
        })
        .collect();
    seeds_keep_their_side(Audit::Reversed, "seeds reversed", rows);
}

/// Every two held seeds of one type that share their right side, chained through it: `a = n` and `b = n` give `a = b`. That is two rules composed, and the step one checker takes through an annotation where the other compares the first type with the last.
#[test]
fn every_two_seeds_sharing_a_side_chain() {
    let rows = SEEDS
        .iter()
        .flat_map(|seeds| {
            seeds.chained().into_iter().map(|(name, left, right)| {
                (
                    name,
                    (seeds.binders.to_owned(), claim(seeds.type_, left, right)),
                    true,
                )
            })
        })
        .collect();
    seeds_keep_their_side(Audit::Chained, "seeds chained", rows);
}

/// Every seed with its neutral replaced by a compound term of its type, which changes what each rule meets: a literal where it met a binder, a redex where it met a head.
#[test]
fn every_seed_keeps_its_side_at_a_compound_term() {
    let rows = SEEDS
        .iter()
        .filter_map(|seeds| Some((seeds, seeds.compound.as_ref()?)))
        .flat_map(|(seeds, compound)| {
            let binders = top_level(seeds.binders)
                .into_iter()
                .filter(|binder| *binder != compound.binder)
                .chain(top_level(compound.binders))
                .collect::<Vec<_>>()
                .join(", ");
            let neutral = compound.binder.split(':').next().unwrap_or_default().trim();
            let term = format!("({})", compound.term);
            seeds
                .seeds
                .iter()
                .map(|seed| {
                    (
                        format!("{}, at a compound term", seed.rule),
                        (
                            binders.clone(),
                            claim(
                                seeds.type_,
                                &replace_word(seed.left, neutral, &term),
                                &replace_word(seed.right, neutral, &term),
                            ),
                        ),
                        seed.holds,
                    )
                })
                .collect::<Vec<_>>()
        })
        .collect();
    seeds_keep_their_side(Audit::Substituted, "seeds at compound terms", rows);
}

/// `text` with every occurrence of the identifier `name` replaced, an occurrence being one no letter, digit or underscore stands beside.
fn replace_word(text: &str, name: &str, with: &str) -> String {
    let word = |character: char| character.is_alphanumeric() || character == '_';
    let mut replaced = String::new();
    let mut rest = text;
    while let Some(at) = rest.find(name) {
        let within = rest[..at].chars().next_back().is_some_and(word)
            || rest[at + name.len()..].chars().next().is_some_and(word);
        replaced.push_str(&rest[..at]);
        replaced.push_str(match within {
            true => name,
            false => with,
        });
        rest = &rest[at + name.len()..];
    }
    replaced.push_str(rest);
    replaced
}
