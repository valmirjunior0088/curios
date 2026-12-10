//! The programs the reduction suites build a sequence or a literal at the type level in, and what a program costs each checker, which the bench's measurements of reduction read too.

use {
    crate::TALLIES,
    curios_common::fill,
    curios_core::{BUDGET_CONSUMED, BUDGET_DEPTH, Consumption},
    curios_module::RootSource,
    curios_pipeline::{Judging, test_support::*},
    curios_profile::{Recorded, test_support::*, trace},
    curios_surface::Entrypoint,
};

/// Both: the same transitions as the arm above, over an accumulator that grows by ten bytes a step. Its excess over that arm is constructed payload and nothing else.
pub fn bytes_growing(n: usize) -> String {
    fill!(
        r#"
        use /std/{Bytes, Nat, Str}
        let go(i : Nat, acc : Bytes) -> Bytes =>
            match i | 0 => acc | k + 1 => go(k, 0x[..acc, ..Str/to_bytes("0123456789")]) end;
        let built = go(${n}, 0x[]);
        let head = Bytes/slice(built, 0, 10);
        /std/print("ok")
        "#,
        n
    )
}

/// [`bytes_growing`] over the `List` carrier.
pub fn list_growing(n: usize) -> String {
    fill!(
        r#"
        use /std/{List, Nat, Str}
        let go(i : Nat, acc : List(Nat)) -> List(Nat) =>
            match i | 0 => acc | k + 1 => go(k, [..acc, ..[0, 1, 2, 3, 4, 5, 6, 7, 8, 9]]) end;
        let built = go(${n}, []);
        let head = List/slice(built, 0, 10);
        /std/print("ok")
        "#,
        n
    )
}

/// A `Str` literal of `n` identical ASCII characters, bound and used `uses` times.
///
/// The literal lowers to `Str { bytes = <Bytes>, @valid = True/qed() }`, and checking that proof makes conversion decide `True ≡ Valid(b)` — `Valid`'s unfolding once, then a `rec` unfold, a `Bytes` peel, a `Byte/to_nat`, `classify`'s ladder and an inductive match, per byte. Nothing else in the program costs anything, so what a floor over this reports is the check.
pub fn str_literal(n: usize, uses: usize) -> String {
    let literal = "0123456789".repeat(n.div_ceil(10))[..n].to_string();
    let used = (0..uses)
        .map(|index| format!("let use{index} = Str/to_bytes(s);\n"))
        .collect::<String>();

    fill!(
        r#"
        use /std/{Str, Bytes}
        let s : Str = "${literal}";
        ${used}
        /std/print("ok")
        "#,
        literal,
        used
    )
}

/// The module the elaborator's samples are filed under, which a reading of what it consumed asks for.
pub const ELABORATOR: &str = "curios_elab";

/// The module the certifier's samples are filed under.
pub const CERTIFIER: &str = "curios_cert";

/// What both checkers spend on `source`, each reporting its own heaviest declaration.
///
/// Reported rather than bisected. A budget floor found from outside costs one whole compile per probe, reports only the larger of the two checkers, and cannot separate depth from the rest at all — and the figure it would find is one each checker samples where it restores its budget, which a recording of the check hands back.
pub fn declaration_cost(source: &str) -> (Consumption, Consumption) {
    let entrypoint = source.parse::<Entrypoint>().expect("the program parses");
    let (checked, elaborator) = heaviest_within(ELABORATOR, || {
        typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
    });
    let checked = checked.expect("the program elaborates within the default budget");
    let (verdicts, certifier) = heaviest_within(CERTIFIER, || {
        recheck_with_prelude(&checked.program, &Judging::default())
    });

    assert!(
        verdicts.is_empty(),
        "the certifier accepts it: {verdicts:?}"
    );

    (elaborator, certifier)
}

/// `work` run under a recording of its own, beside what the heaviest judgment `checker` made in it consumed, read off what the recording kept (`heaviest_judgment`): nothing spent and no depth reached, where it judged nothing.
pub fn heaviest_within<T>(checker: &str, work: impl FnOnce() -> T) -> (T, Consumption) {
    let capture = Capture::default();
    let answer = trace(capture.clone(), Recorded::Costs(TALLIES), work);
    let heaviest =
        heaviest_judgment(&capture.timeline(), checker).unwrap_or(Consumption::new(0, 0));

    (answer, heaviest)
}

/// What the heaviest judgment `checker` made consumed, read off what a recording of its work kept: of the declarations whose close it sampled, the one that spent the most units, with the depth it reached there, the two samples of one close being filed together. `None` where it sampled none.
fn heaviest_judgment(timeline: &Timeline, checker: &str) -> Option<Consumption> {
    let observed = |name: &'static str| {
        timeline
            .instants
            .iter()
            .filter(move |instant| instant.target.starts_with(checker) && instant.name == name)
            .filter_map(|instant| instant.field("value")?.parse::<u64>().ok())
    };

    observed(BUDGET_CONSUMED)
        .zip(observed(BUDGET_DEPTH))
        .map(|(units, depth)| Consumption::new(units, usize::try_from(depth).unwrap_or(usize::MAX)))
        // The first of the heaviest: a tie keeps the earlier declaration, so the reading follows the walk's order.
        .fold(None, |heaviest: Option<Consumption>, consumed| {
            Some(match heaviest {
                Some(heaviest) if heaviest.units() >= consumed.units() => heaviest,
                _ => consumed,
            })
        })
}
