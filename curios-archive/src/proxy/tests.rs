//! A path archived as its text, in the bytes rkyv's own adapter writes.

use {
    super::*,
    crate::{from_bytes, to_bytes},
    rkyv::{Archive, Deserialize, Serialize},
};

#[derive(Archive, Serialize, Deserialize, Debug, PartialEq)]
struct Ours(#[rkyv(with = PathText)] PathBuf);

#[derive(Archive, Serialize)]
struct Theirs(#[rkyv(with = AsString)] PathBuf);

#[test]
fn a_path_is_written_as_the_bytes_rkyv_writes_its_text_in_and_read_back() {
    let path = PathBuf::from("package/source/Module.crs");
    let ours = to_bytes(&Ours(path.clone())).expect("a path that is text is written");
    let theirs = to_bytes(&Theirs(path.clone())).expect("a path that is text is written");

    assert_eq!(&*ours, &*theirs);
    assert_eq!(from_bytes::<Ours>(&ours), Ok(Ours(path)));
}
