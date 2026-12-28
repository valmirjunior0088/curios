//! A keystroke after the first spends alike over a warm opening and a cold one: what `xbench`'s keystroke measurement reads of a session it opened over a cabinet stands for a session that checked its package whole.

use {
    crate::*,
    curios_cert::CERTIFY_DECLARATION,
    curios_common::test_support::*,
    curios_core::BUDGET_CONSUMED,
    curios_elab::DECLARATION,
    curios_profile::{Recorded, test_support::*, trace},
    curios_surface::Overlay,
    curios_verdict::Session,
    curios_wonder::{Diagnosed, Severity, test_support::editor_checked},
    std::{collections::BTreeMap, fs, path::Path, thread},
};

/// The spans of one declaration's judgment, the elaborator's and the certifier's, each grouped by the declaration it judges.
const JUDGMENTS: [&str; 2] = [DECLARATION, CERTIFY_DECLARATION];

/// A package of one module, its library, laid out under a directory of its own.
fn package(name: &str) -> Temporary {
    let root = Temporary::new("instrumented", name);
    fs::create_dir_all(&root).expect("the package's directory is made");
    fs::write(
        root.join("curios.toml"),
        format!(
            "compiler = \"{}\"\nname = \"counted\"\n",
            env!("CARGO_PKG_VERSION")
        ),
    )
    .expect("the manifest is written");
    fs::write(
        root.join("lib.crs"),
        "use /std/{Nat}\n\npub def one: Nat =\n    1;\n",
    )
    .expect("the library is written");

    root
}

/// `text` held open at `document` with `count` keystrokes' declarations after it, as the keystroke measurement makes them.
fn keyed(document: &Path, text: &str, count: u32) -> Overlay {
    let keystrokes = (0..count)
        .map(|keystroke| format!("\npub def _probe_{keystroke}(a: Nat) -> Nat =>\n    a;\n"))
        .collect::<String>();

    Overlay::of(BTreeMap::from([(
        document.to_path_buf(),
        format!("{text}{keystrokes}"),
    )]))
}

/// [`editor_checked`], of a text nothing refuses: keystrokes refused alike would spend alike over any opening.
fn accepted(root: &Path, document: &Path, overlay: &Overlay, session: &Session) {
    let Diagnosed { diagnostics, .. } = editor_checked(root, document, overlay, session);
    assert!(
        diagnostics
            .iter()
            .all(|diagnosis| diagnosis.severity != Severity::Error),
        "{diagnostics:?}"
    );
}

/// What the check of the second keystroke a session makes over `root` spends, after it opened `root` and checked one keystroke: the budget each checker's judgments consumed, and the terms each declaration's judgment looked at, by its span and group.
///
/// The spans that lower, revise the order of and place the unit look at a carried declaration's source extents, which a unit compiled whole keeps on its terms and one restored from the cabinet does not, so they are no figure of a judgment.
///
/// On a thread of its own, as each of a sitting's sessions is a process of its own: what a thread memoizes of the prelude, which the first session on it fills, is no part of a keystroke.
fn second_keystroke(root: &Path) -> (BTreeMap<String, u64>, BTreeMap<String, u64>) {
    let root = root.to_path_buf();

    thread::spawn(move || spent(&root))
        .join()
        .expect("the session's thread ends")
}

/// [`second_keystroke`], on the calling thread.
fn spent(root: &Path) -> (BTreeMap<String, u64>, BTreeMap<String, u64>) {
    let document = root.join("lib.crs");
    let text = fs::read_to_string(&document).expect("the library is read");
    let session = Session::default();
    accepted(root, &document, &Overlay::default(), &session);
    accepted(root, &document, &keyed(&document, &text, 1), &session);

    let capture = Capture::default();
    trace(capture.clone(), Recorded::Costs(TALLIES), || {
        accepted(root, &document, &keyed(&document, &text, 2), &session)
    });
    let timeline = capture.timeline();
    let mut consumed = BTreeMap::<String, u64>::new();
    for sample in timeline
        .instants
        .iter()
        .filter(|instant| instant.name == BUDGET_CONSUMED)
    {
        let value = sample
            .field("value")
            .and_then(|value| value.parse::<u64>().ok())
            .expect("a sample carries its value");
        *consumed.entry(sample.target.clone()).or_default() += value;
    }
    let mut looks = BTreeMap::<String, u64>::new();
    for slice in &timeline.slices {
        let Some(looked) = slice
            .added(LOOKS)
            .filter(|_| JUDGMENTS.contains(&slice.name.as_str()))
        else {
            continue;
        };
        let span = match slice.field("group") {
            Some(group) => format!("{} {group}", slice.name),
            None => slice.name.clone(),
        };
        *looks.entry(span).or_default() += looked;
    }

    (consumed, looks)
}

// The first check after an opening reads what the opening left it: a warm session's opening restored the package from its cabinet, which the check reads again, where a cold one's checked it. The keystroke after it is what an editor pays for, and its judgments spend alike over either.
#[test]
fn a_keystroke_after_the_first_spends_alike_over_a_warm_opening_and_a_cold_one() {
    let cold = package("keystroke-cold");
    let warm = package("keystroke-warm");
    accepted(
        &warm,
        &warm.join("lib.crs"),
        &Overlay::default(),
        &Session::default(),
    );

    let (cold_consumed, cold_looks) = second_keystroke(&cold);
    let (warm_consumed, warm_looks) = second_keystroke(&warm);

    assert!(
        !cold_consumed.is_empty() && cold_looks.iter().any(|(_, looked)| *looked > 0),
        "the keystroke's check judged nothing"
    );
    assert_eq!(
        warm_consumed, cold_consumed,
        "the budget its judgments consumed"
    );
    assert_eq!(warm_looks, cold_looks, "the terms each judgment looked at");
}
