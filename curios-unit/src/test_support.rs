//! What another crate's suite, or the bench, reads of this one that no build does: what the prelude's image stores of its certifier's keys and verdicts, what the walk concluded of a program it refused, a chosen share of a unit judged alone, and a record doctored at one name.

use {
    crate::{
        Alongside, Certification, Certified, Filed, Globals, KeyTable, Lender,
        certify::refusals_from, digests,
    },
    curios_cert::{Making, Refusal, Refused, Standing},
    curios_common::{Recorded, grown},
    curios_core::{Declarations, Global, Places, Program},
    std::collections::BTreeSet,
};

/// The bytes a stored record files apart from itself: its keys, the name of each verdict, and the run the verdicts are the members of. `Err` is a record no unit stored.
pub fn keys_filed(recorded: &Recorded<KeyTable>) -> Result<Vec<u8>, String> {
    let (table, verdicts) = recorded
        .as_stored()
        .ok_or("the record is not a stored one")?;
    let named = digests(verdicts.iter().map(|blob| &blob.digest));
    let run = verdicts.first().map(|member| member.bytes.as_slice());

    Ok(curios_archive::joined(
        &[table.as_slice(), &named]
            .into_iter()
            .chain(run)
            .collect::<Vec<_>>(),
    ))
}

/// Every refusal a walk over `program` reached, beside what it concluded of each definition, which a walk that refused anything files nowhere ([`Rechecked::Refused`](crate::Rechecked::Refused)): where a suite reads the verdict on a recursion of a program refused for reaching it.
pub fn concluded<'s>(
    program: &Program,
    budget: u64,
    globals: &'s Globals<'s>,
) -> (Vec<Refusal>, Certification) {
    refusals_from(
        Making::within(budget),
        &program.declarations,
        Some(&program.entrypoint),
        globals,
        None,
        Alongside::default(),
    )
    .0
    .concluded()
}

/// The certifier's verdicts on the items of `declarations` at `chosen` alone, with its evaluation memos on or off (`memoized`), every other item standing on `baseline`'s record of it as a walk over a baseline leaves what it does not visit: a whole unit's walk made a share at a time, each share judged in the environment the whole walk gives it. An item outside the share that read one refused here is not kept over it, which says nothing of the share and is left out.
///
/// For `curios-prelude`'s `memo_parity_in`, which puts the prelude to the certifier both ways, a share to a test.
pub fn refusals_of_chosen<'s>(
    declarations: &Declarations,
    chosen: &BTreeSet<usize>,
    memoized: bool,
    budget: u64,
    globals: &'s Globals<'s>,
    (baseline, places): (Filed<'s>, &'s Places),
) -> Vec<Refusal> {
    let making = match memoized {
        true => Making::within(budget),
        false => Making::forgetful(budget),
    };

    grown(|| {
        let mut standing = Standing::default();
        let mut lender = Lender::over(declarations, globals, Some((baseline, places)));
        let mut refused = Vec::new();
        for place in declarations.items.places() {
            if !chosen.contains(&place) {
                if standing.keep(&declarations.items, place, &lender).is_ok() {
                    lender.adopt(&declarations.items.names(place));
                }
                continue;
            }
            match standing.judge(&declarations.items[place], &lender, making) {
                Ok(judged) => lender.settle(place, judged.declared),
                Err(Refused { refusals, stands }) => {
                    refused.extend(refusals);
                    if let Some(stands) = stands {
                        lender.settle(place, stands.declared);
                    }
                }
            }
        }

        refused
    })
}

/// `certification` with what it says of `name` replaced by what `entry` makes of that, and every other name's verdict, vectors and reads as they were.
pub fn doctored(
    certification: &Certification,
    name: &Global,
    entry: impl Fn(Certified) -> Certified,
) -> Certification {
    Certification::of(certification.iter().map(|(held, _)| {
        let certified = certification
            .certified(held)
            .expect("a record holds all it classifies");

        match held == name {
            true => (*held, entry(certified)),
            false => (*held, certified),
        }
    }))
}
