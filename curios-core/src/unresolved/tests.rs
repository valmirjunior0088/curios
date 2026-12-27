use super::*;

fn failed(
    segment: &str,
    sought: Sought,
    within: Option<Qualifier>,
    missing: Missing,
) -> Unresolved {
    Unresolved {
        segment: segment.to_string(),
        sought,
        within,
        missing,
        unlinked: None,
        meant: Vec::new(),
        elsewhere: Vec::new(),
    }
}

#[test]
fn a_name_the_scope_does_not_hold_is_not_in_scope() {
    let unresolved = failed("coutn", Sought::Binding, None, Missing::Absent);

    assert_eq!(
        unresolved.to_string(),
        "unknown name\n  `coutn` is not in scope"
    );
}

#[test]
fn a_step_a_module_does_not_hold_names_the_module_it_stopped_in() {
    let binding = failed(
        "to_srt",
        Sought::Binding,
        Some(Qualifier::from(["std", "Nat"])),
        Missing::Absent,
    );
    let module = failed(
        "el",
        Sought::Module,
        Some(Qualifier::from(["std", "Nat"])),
        Missing::Absent,
    );

    assert_eq!(
        binding.to_string(),
        "unknown name\n  `/std/Nat` has no `to_srt`"
    );
    assert_eq!(
        module.to_string(),
        "unknown module\n  `/std/Nat` has no module `el`"
    );
}

#[test]
fn a_step_from_the_root_names_the_path_it_would_have_been() {
    let unresolved = failed(
        "Nope",
        Sought::Module,
        Some(Qualifier::empty()),
        Missing::Absent,
    );

    assert_eq!(
        unresolved.to_string(),
        "unknown module\n  `/Nope` names no module"
    );
}

#[test]
fn a_private_step_names_the_module_it_is_private_to() {
    let unresolved = failed(
        "Sealed",
        Sought::Module,
        Some(Qualifier::from(["A"])),
        Missing::Private,
    );

    assert_eq!(
        unresolved.to_string(),
        "private name\n  `Sealed` is private to `/A`"
    );
}

// A root the unit may not name is the step that failed, and what it is offered are the paths that carry the name it reached for under that root: each is shown by its own last segment, not by the root's.
#[test]
fn a_root_out_of_reach_is_refused_with_what_carries_the_name_reached_for() {
    let unresolved = Unresolved {
        elsewhere: vec![Qualifier::from(["std", "Nat"])],
        ..failed(
            "sys",
            Sought::Module,
            Some(Qualifier::empty()),
            Missing::Internal,
        )
    };

    assert_eq!(
        unresolved.to_string(),
        "internal name\n  `sys` is internal to the standard library\n  `Nat` is `/std/Nat`\n  write it absolute, or `use /std/{Nat}`"
    );
}

#[test]
fn a_root_the_unit_did_not_declare_is_told_to_declare_it() {
    let unresolved = failed(
        "geometry",
        Sought::Module,
        Some(Qualifier::empty()),
        Missing::Undeclared,
    );

    assert_eq!(
        unresolved.to_string(),
        "undeclared dependency\n  `geometry` is mounted by this compilation\n  it is no declared dependency of this unit\n  a `[dependencies]` row for it in this package's `curios.toml` lets it be named"
    );
}

#[test]
fn a_literals_head_is_said_to_name_no_structure() {
    let unresolved = failed("Piar", Sought::Structure, None, Missing::Absent);

    assert_eq!(
        unresolved.to_string(),
        "unknown name\n  `Piar` names no structure in scope"
    );
}

#[test]
fn what_may_have_been_meant_is_asked_in_one_line() {
    let unresolved = Unresolved {
        meant: ["List/length", "Str/length"].map(str::to_string).to_vec(),
        ..failed("length", Sought::Binding, None, Missing::Absent)
    };

    assert_eq!(
        unresolved.to_string(),
        "unknown name\n  `length` is not in scope\n  did you mean `List/length` or `Str/length`?"
    );
}

/// A file no `mod` line declares is told with the line that would and where it goes: in the reader's own module, at the root, or in the module the step stopped in, `pub` where its reader stands outside.
#[test]
fn a_file_nothing_declares_is_told_with_the_line_that_would() {
    let told = |within: Option<Qualifier>, public: bool| {
        Unresolved {
            unlinked: Some(Unlinked {
                file: "util.crs".to_string(),
                public,
            }),
            ..failed("util", Sought::Module, within, Missing::Absent)
        }
        .to_string()
    };

    assert_eq!(
        told(None, false),
        "unknown name\n  `util` is not in scope\n  `util.crs` is there, and no `mod` line in this module declares it\n  write `mod util` in this module"
    );
    assert_eq!(
        told(Some(Qualifier::empty()), false),
        "unknown module\n  `/util` names no module\n  `util.crs` is there, and no `mod` line at the root declares it\n  write `mod util` at the root"
    );
    assert_eq!(
        told(Some(Qualifier::from(["app"])), true),
        "unknown module\n  `/app` has no module `util`\n  `util.crs` is there, and no `mod` line in `/app` declares it\n  write `pub mod util` in `/app`"
    );
}

#[test]
fn the_nearest_name_and_each_way_to_reach_one_elsewhere_follow_the_refusal() {
    let unresolved = Unresolved {
        meant: vec!["Bol".to_string()],
        elsewhere: vec![Qualifier::from(["std", "Bool"])],
        ..failed("Bool", Sought::Binding, None, Missing::Absent)
    };

    assert_eq!(
        unresolved.to_string(),
        "unknown name\n  `Bool` is not in scope\n  did you mean `Bol`?\n  `Bool` is `/std/Bool`\n  write it absolute, or `use /std/{Bool}`"
    );
}
