use {
    super::*,
    crate::*,
    curios_common::{Blob, Facet, Member, Qualifier, candidate_prefix},
    curios_core::ItemRun,
};

/// The name `name`.
fn named(name: &str) -> Global {
    Global::Authored(Qualifier::from([name]))
}

/// What judging a definition reads when it reads the signatures of `signatures` and the bodies of `bodies`.
fn reads(signatures: &[&str], bodies: &[&str]) -> Reads {
    Reads {
        signatures: signatures.iter().map(|name| named(name)).collect(),
        bodies: bodies.iter().map(|name| named(name)).collect(),
    }
}

/// What a filing completes a judgment of the item `input` with, reading one signature.
fn judged(input: &[u8]) -> Concluded {
    Concluded {
        input: Digest::of(input),
        signatures: vec![Some(Some([7; 32]))],
        bodies: Vec::new(),
        totality: Totality::Total,
        applications: Applications::default(),
        withdrew: true,
        vectors: None,
    }
}

/// A run of reads reads back as the entries it was made of, in their order, each name it holds written once however many read it, and what completed an entry with it.
#[test]
fn a_run_of_reads_reads_back_as_its_entries() {
    let entries = [
        (named("b"), reads(&["shared", "x"], &["shared"]), None),
        (named("a"), reads(&["shared"], &[]), Some(judged(b"a"))),
    ];
    let run = ReadTable::run(
        entries
            .iter()
            .map(|(name, reads, made)| (name, reads, made.as_ref())),
    )
    .expect("a run archives");

    assert_eq!(ReadTable::read(&run).expect("a run reads back"), entries);
    assert_eq!(
        ReadTable::member(&run, 1).expect("a member reads alone"),
        entries[1]
    );
    assert_eq!(
        run.windows(b"shared".len())
            .filter(|window| *window == b"shared")
            .count(),
        1,
        "a name is written once"
    );
}

/// `entries` as the members of one run, each a blob under a digest of its own.
fn members(entries: &[ReadEntry]) -> Vec<Blob> {
    let run = ReadTable::run(
        entries
            .iter()
            .map(|(name, reads, made)| (name, reads, made.as_ref())),
    )
    .expect("a run archives");
    let run = Blob::of(run);

    (0u8..)
        .zip(entries)
        .map(|(index, _)| Blob {
            digest: Digest::of(&[index]),
            member: Some(Member {
                kind: ReadTable::KIND,
                index: u32::from(index),
            }),
            ..run.clone()
        })
        .collect()
}

/// What a unit stores of its records comes back beside the name of each, a completed one under the digest it was found by; and a member named twice, or a blob that is no member of a run, is no record.
#[test]
fn stored_records_come_back_beside_their_names_and_digests() {
    let entries = [
        (named("b"), reads(&["shared", "x"], &["shared"]), None),
        (named("a"), reads(&["shared"], &[]), Some(judged(b"a"))),
    ];
    let blobs = members(&entries);
    let restored = ReadRecord::stored(&blobs).expect("the records restore");

    for ((name, record), (entered, read, made)) in restored.iter().zip(&entries) {
        assert_eq!(name, entered);
        assert_eq!(record.signatures, read.signatures);
        assert_eq!(record.bodies, read.bodies);
        assert_eq!(record.made(), made.as_ref());
    }
    assert_eq!(restored.len(), entries.len());
    assert_eq!(restored[1].1.digest(&named("a")), Ok(blobs[1].digest));

    let twice = [blobs[0].clone(), blobs[0].clone()];
    assert_eq!(
        ReadRecord::stored(&twice).err().as_deref(),
        Some("a run of records holds no member 0 to read")
    );
    let alone = Blob {
        member: None,
        ..blobs[0].clone()
    };
    assert_eq!(
        ReadRecord::stored(&[alone]).err().as_deref(),
        Some("a task's record is stored as a member of a run")
    );
}

/// A record a cabinet holds is asked whether it stands only where it was completed of the input looked for and its completion answers each read: one a read longer than its completion would have that read go unasked, and stand by the others.
#[test]
fn a_record_is_a_candidate_only_of_its_input_and_where_its_completion_answers_each_read() {
    let input = Digest::of(b"a");
    let stored = |read: Reads, made: Option<Concluded>| {
        members(&[(named("a"), read, made)])
            .pop()
            .expect("a run of one holds one")
    };
    let whole = stored(reads(&["x"], &[]), Some(judged(b"a")));

    let (name, record) = ReadRecord::candidate(&whole, &input).expect("the record is one");
    assert_eq!(name, named("a"));
    assert_eq!(record.made(), Some(&judged(b"a")));

    assert!(ReadRecord::candidate(&whole, &Digest::of(b"b")).is_none());
    for other in [
        stored(reads(&["x"], &[]), None),
        stored(reads(&["x", "y"], &[]), Some(judged(b"a"))),
        stored(reads(&["x"], &["x"]), Some(judged(b"a"))),
        Blob {
            member: Some(Member {
                kind: ItemRun::KIND,
                index: 0,
            }),
            ..whole
        },
    ] {
        assert!(ReadRecord::candidate(&other, &input).is_none());
    }
}

/// What a definition read is named by alone, whatever it was stored beside, and once a filing completes it, by the item it judged before what it holds.
#[test]
fn reads_are_named_by_their_definition_and_what_it_read() {
    let (name, read) = (named("a"), reads(&["x"], &[]));
    let digest =
        |record: ReadRecord, name: &Global| record.digest(name).expect("a record archives");

    assert_eq!(
        digest(ReadRecord::new(read.clone()), &name),
        digest(ReadRecord::new(read.clone()), &name)
    );
    assert_ne!(
        digest(ReadRecord::new(read.clone()), &name),
        digest(ReadRecord::new(read.clone()), &named("b"))
    );
    let completed = ReadRecord::new(read);
    completed.complete(Some(judged(b"a")));
    assert!(
        digest(completed, &name)
            .as_bytes()
            .starts_with(&candidate_prefix(Facet::Judgment, &Digest::of(b"a")))
    );
}
