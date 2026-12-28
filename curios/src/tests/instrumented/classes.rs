//! What classing a document restores of the library: nothing of its documentation, which the answer shown at one place alone reads.

use {
    crate::*,
    curios_common::test_support::*,
    curios_profile::{Recorded, test_support::*, trace},
    curios_surface::Overlay,
    curios_verdict::Session,
    curios_wonder::{Answer, test_support::editor_checked},
    std::fs,
};

/// How many times `read` restored the documentation of the library.
fn restored(read: impl FnOnce()) -> usize {
    let capture = Capture::default();
    trace(capture.clone(), Recorded::Costs(TALLIES), read);

    capture
        .timeline()
        .slices
        .iter()
        .filter(|slice| slice.name == "restore::documentation")
        .count()
}

// An editor asks for the classes of a whole document after every check, and a type the compiler provides holds no text of its own, so a class that read the library's documentation would restore it at every mention of `Nat`. The hover that shows the same type does, which is the control.
#[test]
fn a_documents_classes_restore_no_documentation_and_the_answer_shown_at_one_place_does() {
    const LIBRARY: &str = "pub def one: /std/Nat =\n    1;\n";
    let root = Temporary::new("instrumented", "classes");
    fs::create_dir_all(&root).expect("the package's directory is made");
    fs::write(
        root.join("curios.toml"),
        format!(
            "compiler = \"{}\"\nname = \"classed\"\n",
            env!("CARGO_PKG_VERSION")
        ),
    )
    .expect("the manifest is written");
    let document = root.join("lib.crs");
    fs::write(&document, LIBRARY).expect("the library is written");
    let placed = editor_checked(&root, &document, &Overlay::default(), &Session::default())
        .placed
        .expect("the library lowers");
    let offset = LIBRARY.find("Nat").expect("the library names it");

    assert_eq!(restored(|| drop(placed.classes())), 0);
    assert_eq!(restored(|| drop(placed.at(offset).map(Answer::shown))), 1);
}
