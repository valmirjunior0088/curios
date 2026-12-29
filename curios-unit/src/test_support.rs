//! What another crate's suite, or the bench, reads of this one that no build does: how the prelude's image stores a record of what was read, what the walk concluded of a program it refused, a chosen share of a unit judged alone, and a record doctored at one name.

use {
    crate::{
        Alongside, Certification, Certified, CertifiedBaseline, Filed, Globals, Read,
        certify::{Changed, Visiting, refusals_from, verdicts_visiting},
        digests, reads_indexed,
    },
    curios_cert::{Making, Refusal},
    curios_common::{Recorded, grown},
    curios_core::{Declarations, Global, Places, Program, Visited},
    std::collections::BTreeSet,
};

/// The bytes a record of what was read is filed as where it is a constant of the executable, as the prelude's certification files it: its own part, the digest of each definition's reads and the one run holding them all, behind their lengths, so it is restored as a cabinet's is and nothing of it is read until a walk asks.
pub fn reads_filed(recorded: &Recorded<Read>) -> Result<Vec<u8>, String> {
    let (table, kind) = reads_indexed(recorded)?;
    let digests = digests(kind.digests());
    let run = kind
        .blobs(&|_| true)?
        .first()
        .map(|member| member.bytes.as_slice().to_vec())
        .unwrap_or_default();

    Ok(curios_archive::joined(&[
        &table[..],
        &digests[..],
        &run[..],
    ]))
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
    let changed = Changed {
        items: chosen.clone(),
        lost: Vec::new(),
        visited: Visited::of(chosen.clone()),
    };
    let making = match memoized {
        true => Making::within(budget),
        false => Making::forgetful(budget),
    };
    let over = CertifiedBaseline { baseline, places };
    let visiting = Visiting {
        changed: Some(changed),
        ..Visiting::default()
    };

    grown(|| {
        verdicts_visiting(
            making,
            declarations,
            None,
            globals,
            Some(over),
            Alongside::default(),
            visiting,
        )
    })
    .0
    .module()
    .into_refusals()
    .into_iter()
    .filter(|refusal| {
        let place = refusal.name.and_then(|name| places.place(&name));

        place.is_none_or(|place| chosen.contains(&place.item()))
    })
    .collect()
}

/// `certification` with what it says of `name` replaced by what `entry` makes of that, and every other name's verdict, vectors and reads as they were.
pub fn doctored(
    certification: &Certification,
    name: &Global,
    entry: impl Fn(Certified) -> Certified,
) -> Certification {
    let polarities = certification
        .iter()
        .filter_map(|(name, _)| Some((*name, certification.polarities(name)?.to_vec())));
    let variances = certification
        .iter()
        .filter_map(|(name, _)| Some((*name, certification.variances(name)?.to_vec())));

    Certification::of(
        certification.iter().map(|(held, totality)| {
            let certified = Certified {
                totality,
                // Filed only of a name that applies something.
                applications: certification
                    .applications(held)
                    .cloned()
                    .unwrap_or_default(),
                withdrew: certification.withdrew(held),
                reads: certification
                    .reads(held)
                    .cloned()
                    .expect("a record holds the reads of every definition it classifies"),
            };

            match held == name {
                true => (*held, entry(certified)),
                false => (*held, certified),
            }
        }),
        polarities,
        variances,
        certification.abroad().clone(),
    )
}
