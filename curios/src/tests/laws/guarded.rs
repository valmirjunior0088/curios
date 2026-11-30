//! The rows under guards: equations that hold only where guards around them fix what two neutrals' parts are, each step of a chain and the chain itself, stated bare and in every arm a context places a hole in, beside the chain with one guard dropped.
//!
//! **A guard fixes a part, and eta is what reads it.** Under `a.0` and `a.1` a record `a` is the literal `(true, true)` by its parts and by nothing else, and so is `b` under its own, so `a` is `b` only where both are projected. No seed's binders are fixed by anything, so no row of theirs asks for that, bare or under a context. The same holds of a struct's fields, of a call's, and of a function of a proof, whose one value a guard on a call of it states.
//!
//! **Each checker is asked under the guards.** The elaborator's answer is the claim's proof, bound in the guarded arm. The certifier's is a call of the statement's, made where the guards stand: the call is given a `let` in front of it whose type is the call's claim and whose value its proof, the two halves the other audits take off a bare call, so the certifier judges the claim under the equations its arm assumes. A guard is a `Bool`, which an arm binds nothing for, so the call names no binder the replacement would leave loose.

use {
    super::*,
    curios_common::recurse,
    curios_core::{Apply, Instance},
    std::iter,
};

/// Two neutrals of one type, each the literal between them under `guards`, and apart under `dropped`, the same guards without the last.
struct Fixed {
    what: &'static str,
    type_: &'static str,
    binders: &'static str,
    guards: &'static str,
    dropped: &'static str,
    left: &'static str,
    literal: &'static str,
    right: &'static str,
}

const FIXED: &[Fixed] = &[
    Fixed {
        what: "a record whose components guards fix",
        type_: "{Bool, Bool}",
        binders: "a: {Bool, Bool}, b: {Bool, Bool}",
        guards: "a.0, a.1, b.0, b.1",
        dropped: "a.0, a.1, b.0",
        left: "a",
        literal: "(true, true)",
        right: "b",
    },
    Fixed {
        what: "a struct whose fields guards fix",
        type_: "Flags",
        binders: "a: Flags, b: Flags",
        guards: "a.x, a.y, b.x, b.y",
        dropped: "a.x, a.y, b.x",
        left: "a",
        literal: "Flags { x = true, y = true }",
        right: "b",
    },
    Fixed {
        what: "a call whose components guards fix",
        type_: "{Bool, Bool}",
        binders: "r: (Bool) -> {Bool, Bool}, s: (Bool) -> {Bool, Bool}",
        guards: "(r(true)).0, (r(true)).1, (s(true)).0, (s(true)).1",
        dropped: "(r(true)).0, (r(true)).1, (s(true)).0",
        left: "r(true)",
        literal: "(true, true)",
        right: "s(true)",
    },
    // A function's one argument is a proof, so a guard on one call of it states what it is at every argument.
    Fixed {
        what: "a function of a proof a guard on its call fixes",
        type_: "(Holds(0 < 1)) -> Bool",
        binders: "f: (Holds(0 < 1)) -> Bool, h: (Holds(0 < 1)) -> Bool, p: Holds(0 < 1)",
        guards: "f(p), h(p)",
        dropped: "f(p)",
        left: "f",
        literal: "(x: Holds(0 < 1)) => true",
        right: "h",
    },
];

/// One row: its name, its binders, the guards its claim stands under, the claim, and whether it holds.
struct Guarded {
    name: String,
    binders: String,
    guards: &'static str,
    claim: String,
    holds: bool,
}

/// Every row: each step, the chain and the chain with a guard dropped, bare and in every arm.
fn rows() -> Vec<Guarded> {
    FIXED
        .iter()
        .flat_map(|fixed| {
            [
                (
                    "the first step",
                    fixed.guards,
                    fixed.left,
                    fixed.literal,
                    true,
                ),
                (
                    "the second step",
                    fixed.guards,
                    fixed.literal,
                    fixed.right,
                    true,
                ),
                ("the chain", fixed.guards, fixed.left, fixed.right, true),
                (
                    "the chain, a guard dropped",
                    fixed.dropped,
                    fixed.left,
                    fixed.right,
                    false,
                ),
            ]
            .into_iter()
            .flat_map(move |(which, guards, left, right, holds)| {
                let name = format!("{}, {which}", fixed.what);
                let bare = (
                    name.clone(),
                    (fixed.binders.to_owned(), claim(fixed.type_, left, right)),
                );
                let in_arms = placed_in_arms(fixed.binders, fixed.type_, left, right)
                    .into_iter()
                    .map(move |(context, row)| (format!("{name} under {context}"), row));

                iter::once(bare)
                    .chain(in_arms)
                    .map(move |(name, (binders, claim))| Guarded {
                        name,
                        binders,
                        guards,
                        claim,
                        holds,
                    })
            })
        })
        .collect()
}

/// Every call of [`claimed`] `term` holds, each once.
fn calls_of(term: &Term, calls: &mut Vec<Term>) {
    recurse(|| {
        let called = matches!(
            &**term,
            Subterm::Apply(Apply { head, .. })
                if matches!(&**head, Subterm::Instance(Instance { name, .. }) if *name == named("claimed".to_owned()))
        );
        if called {
            if !calls.contains(term) {
                calls.push(term.clone());
            }
            return;
        }
        for child in children_of(term) {
            calls_of(&child, calls);
        }
    })
}

/// What each checker says of each row when it alone is asked, under the row's guards.
fn asked_under_guards(rows: &[Guarded]) -> Vec<Answers> {
    let name = "rows under guards";
    let claims = rows
        .iter()
        .map(|row| row.claim.as_str())
        .collect::<Vec<_>>();

    let laws = rows
        .iter()
        .enumerate()
        .map(|(index, row)| {
            format!(
                "let law{index}({}) -> Bool => match | {} => let _: {} = Eq/refl(); true | _ => false end;",
                row.binders, row.guards, row.claim
            )
        })
        .collect::<Vec<_>>()
        .join("\n");
    let elaborator = elaborated(name, &format!("{STRUCTURAL}\n{laws}\nIo/pure(())"), &claims);

    let statements = rows
        .iter()
        .enumerate()
        .map(|(index, row)| {
            format!(
                "let stated{index}({}) -> {PACKED} => match | {} => {} | _ => claimed(0, 0) end;",
                row.binders,
                row.guards,
                stating(&row.claim)
            )
        })
        .collect::<Vec<_>>();
    let certifier = certified(STRUCTURAL, &statements, |stated, binders, body| {
        let mut calls = Vec::new();
        calls_of(&body, &mut calls);
        // The guarded arm's and the default's: one call alone would be judged under no guard, or be the default's.
        assert_eq!(
            calls.len(),
            2,
            "a guarded statement calls `claimed` in two arms: {body:?}"
        );
        let proof = Free::local(binders.len() as u64, Some("proof"));
        let judged = calls.into_iter().fold(body, |body, call| {
            let bound = Term::let_(
                &proof,
                Term::proj(call.clone(), CLAIM),
                Term::proj(call.clone(), PROOF),
                call.clone(),
            );
            body.replace_term(&call, &bound)
        });

        (stated.type_.clone(), Term::func_marked(binders, judged))
    });

    answered(name, &claims, elaborator, certifier)
}

#[test]
fn every_chain_guards_fix_holds_under_them_and_none_with_one_dropped() {
    // Mutation-checked: with the last guard hidden from the certifier's statement alone, it refuses every second step and every bare chain, which the elaborator holds.
    let rows = rows();
    let found = rows
        .iter()
        .zip(asked_under_guards(&rows))
        .filter(|(row, answers)| *answers != Answers::both(row.holds))
        .map(|(row, answers)| (row.name.clone(), answers))
        .collect::<Vec<_>>();
    hold_to_the_table(Audit::Guarded, &found);
}
