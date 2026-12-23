//! A path and the address it goes out at, each read back as the other.

use super::*;

/// A project may stand in a directory whose name is not UTF-8, and its files go out and come in by the bytes of that name, beside one whose name is UTF-8 and one that holds what an address reserves. A module's own name is held to UTF-8 elsewhere, where its source is named.
#[test]
fn a_file_goes_out_and_comes_in_by_the_bytes_of_the_directories_above_it() {
    let folders = Folders(Vec::new());

    for (name, address) in [
        (
            &b"/scratch/caf\xE9/main.crs"[..],
            "file:///scratch/caf%E9/main.crs",
        ),
        (
            &b"/scratch/caf\xC3\xA9/main.crs"[..],
            "file:///scratch/caf%C3%A9/main.crs",
        ),
        (
            &b"/scratch/a b%41?#/main.crs"[..],
            "file:///scratch/a%20b%2541%3F%23/main.crs",
        ),
    ] {
        let path = Path::new(OsStr::from_bytes(name));
        let sent = folders.address(path, None).expect("a path has an address");

        assert_eq!(sent.as_str(), address);
        assert_eq!(path_of(&sent).as_deref(), Some(path));
    }
}
