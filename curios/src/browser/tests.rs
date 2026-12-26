//! Where a page is written.

use {super::*, curios_common::test_support::*, std::os::unix};

/// A page is written through no link beneath the directory named, and one on the way to none of its files holds nothing up.
#[test]
fn a_page_goes_through_no_link_beneath_the_directory_named() {
    let root = Temporary::new("browser", "linked");
    let (site, theirs) = (root.join("site"), root.join("elsewhere/dom.js"));
    fs::create_dir_all(&site).unwrap();
    fs::create_dir_all(root.join("elsewhere")).unwrap();
    fs::write(&theirs, "mine").unwrap();
    unix::fs::symlink("../elsewhere", site.join("web")).unwrap();
    let files = BTreeMap::from([
        ("index.html".to_string(), b"page".to_vec()),
        ("web/dom.js".to_string(), b"page".to_vec()),
    ]);

    let refusal = emit_page(&site, &files, false).unwrap_err().render();

    assert!(
        refusal.contains("symbolic link") && refusal.contains("site/web"),
        "{refusal}"
    );
    assert!(!site.join("index.html").exists());

    fs::rename(site.join("web"), site.join("kept")).unwrap();
    emit_page(&site, &files, false).unwrap();

    assert_eq!(fs::read_to_string(site.join("web/dom.js")).unwrap(), "page");
    assert_eq!(fs::read_to_string(&theirs).unwrap(), "mine");
}
