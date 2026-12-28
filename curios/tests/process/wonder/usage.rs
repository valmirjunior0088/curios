//! The examples of `documentation/usage.md` that ask `curios wonder` show what it prints: each `sh` block of one such command, with the `text` block right after it, is run over the last `crs` block above it, held in the file the command names last.

use {
    super::test_support::*,
    curios::test_support::fenced,
    std::{fs, path::Path},
};

/// A block that ends on a line of `…` shows the beginning of the answer.
#[test]
fn each_answer_shown_is_what_the_command_prints() {
    let path = Path::new(env!("CARGO_MANIFEST_DIR")).join("../documentation/usage.md");
    let page = fs::read_to_string(&path).expect("the page is readable");
    let mut blocks = ["crs", "sh", "text"]
        .into_iter()
        .flat_map(|language| {
            fenced(&page, language)
                .into_iter()
                .map(move |(line, body)| (line, language, body))
        })
        .collect::<Vec<_>>();
    blocks.sort();

    let root = temporary("usage");
    let (mut program, mut held) = (String::new(), 0);
    for (at, (line, language, body)) in blocks.iter().enumerate() {
        if *language == "crs" {
            program.clone_from(body);
        }
        // The answer's fence opens one blank line past the command's.
        let Some((_, "text", shown)) = blocks.get(at + 1).filter(|next| next.0 == line + 4) else {
            continue;
        };
        let Some(asked) = body
            .strip_prefix("curios ")
            .filter(|asked| asked.starts_with("wonder "))
        else {
            continue;
        };

        let words = asked.split_whitespace().collect::<Vec<_>>();
        let named = words.last().and_then(|last| last.split(':').next());
        write(&root, named.expect("a command names its file"), &program);
        let printed = stdout(&curios(&root, &words, ""));
        match shown.strip_suffix("…\n") {
            Some(opening) => assert!(printed.starts_with(opening), "usage.md:{line}\n{printed}"),
            None => assert_eq!(printed, *shown, "usage.md:{line}"),
        }
        held += 1;
    }

    assert!(held > 0, "the page shows answers");
}
