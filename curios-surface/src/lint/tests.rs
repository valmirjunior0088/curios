use {
    super::*,
    curios_common::{Qualifier, Source, SourceName, Span},
    curios_core::{Anchor, Anchored},
    std::{
        path::{Path, PathBuf},
        sync::Arc,
    },
};

/// The lints of one source are in the order they stand in it, whichever copy of the source holds each: one a unit was restored with, whose file nothing said, or one read from its file since.
#[test]
fn the_lints_of_one_source_are_in_reading_order_whichever_copy_holds_each() {
    const TEXT: &str = "mod below\n\nuse /std/{Test}\n";
    let copy = |file: Option<&str>| {
        let name = SourceName::of("std", Path::new("Nat/tests.crs"));
        Arc::new(Source::of(name, file.map(PathBuf::from), TEXT))
    };
    let (read, restored) = (copy(Some("/library/Nat/tests.crs")), copy(None));
    let namespace = Anchor::of(Anchored::Namespace(Qualifier::from([
        "std", "Nat", "tests",
    ])));

    for (first, second) in [
        (&read, &read),
        (&restored, &restored),
        (&restored, &read),
        (&read, &restored),
    ] {
        let mut anchors = Anchors::default();
        let lints = [(second, "use /std/{Test}"), (first, "mod below")].map(|(source, written)| {
            let start = TEXT.find(written).expect("the text writes the line");
            let line = Span::new(Arc::clone(source), start, start + written.len());
            let at = anchors.site(namespace, &line).extent(&line);

            Lint::unused(LintKind::UnusedImport, at, "import", written, "delete it")
        });

        let starts = Lint::ordered(lints.to_vec(), &anchors)
            .iter()
            .map(|lint| {
                let at = lint.at.expect("the lint is placed");
                anchors.resolve(&at).expect("its text is held").start
            })
            .collect::<Vec<_>>();
        assert_eq!(starts, [0, 11]);
    }
}
