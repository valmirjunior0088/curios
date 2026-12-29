//! How a reply encodes: the status first, a payload's values or the padding in their place, and an exit asked or a refusal in place of any value.

use {
    super::*,
    crate::*,
    std::{num::NonZeroU32, sync::Arc},
};

/// The reply of `payload`'s values behind `status`.
fn behind<V>(status: u64, payload: V) -> Encoded<AfterStatus<V>> {
    Encoded::Reply(AfterStatus { status, payload })
}

#[test]
fn a_failure_pads_the_payload_it_does_not_carry() {
    assert_eq!(
        Err::<Handle, _>(Failure::WouldBlock).encode(),
        behind(StatusCodes::WOULD_BLOCK, HandleSlot(None))
    );
    assert_eq!(
        Err::<TtySize, _>(Failure::Other(25)).encode(),
        behind(StatusCodes::OTHER_BASE + 25, (0, 0))
    );
}

#[test]
fn a_stream_answers_its_bytes_or_its_end() {
    assert_eq!(
        Ok::<_, Failure>(Some(Box::<[u8]>::from(*b"ab"))).encode(),
        behind(StatusCodes::OK, Box::from(*b"ab"))
    );
    assert_eq!(
        Ok::<Option<Box<[u8]>>, Failure>(None).encode(),
        behind(StatusCodes::EOF, Box::default())
    );
}

#[test]
fn an_absence_crosses_as_itself() {
    let empty = Box::<[u8]>::default();

    assert_eq!(None::<Box<[u8]>>.encode(), Encoded::Reply(None));
    assert_eq!(
        Some(empty.clone()).encode(),
        Encoded::Reply(Some(empty)),
        "a value of no bytes is a value"
    );
}

/// A walk of a tree crosses the entry it stopped at beside its status, and none where it stopped at its root or went through: no empty path stands for either.
#[test]
fn a_walk_crosses_the_entry_it_stopped_at_and_none_elsewhere() {
    let at = |entry: Option<&[u8]>| TreeFailure {
        failure: Failure::PermissionDenied,
        entry: entry.map(Box::from),
    };
    let beneath = || Some(Box::from(*b"locked/kept"));
    let names: Vec<Box<[u8]>> = vec![Box::from(*b"a")];

    assert_eq!(
        Err::<(), _>(at(Some(b"locked/kept"))).encode(),
        behind(StatusCodes::PERMISSION_DENIED, beneath())
    );
    assert_eq!(
        Err::<(), TreeFailure>(Failure::PermissionDenied.into()).encode(),
        behind(StatusCodes::PERMISSION_DENIED, None)
    );
    assert_eq!(
        Ok::<(), TreeFailure>(()).encode(),
        behind(StatusCodes::OK, None)
    );
    assert_eq!(
        Err::<Vec<Box<[u8]>>, _>(at(Some(b"locked/kept"))).encode(),
        behind(StatusCodes::PERMISSION_DENIED, (beneath(), Vec::new()))
    );
    assert_eq!(
        Ok::<_, TreeFailure>(names.clone()).encode(),
        behind(StatusCodes::OK, (None, names))
    );
}

/// A list of naturals is one value, as long as the list is: an empty one crosses as the list it is.
#[test]
fn a_list_of_naturals_crosses_as_one_value() {
    assert_eq!(vec![0u64, 4].encode(), Encoded::Reply(vec![0, 4]));
    assert_eq!(Vec::<u64>::new().encode(), Encoded::Reply(vec![]));
}

/// The pair `(code, signal)` has one field that applies, and the other crosses as zero: the code as the byte it is, and a failure's padding a byte too.
#[test]
fn a_child_exit_fills_the_field_that_applies() {
    assert_eq!(
        Ok::<_, Failure>(ChildExit::Code(3)).encode(),
        behind(StatusCodes::OK, (3, 0))
    );
    assert_eq!(
        Ok::<_, Failure>(ChildExit::Signal(NonZeroU32::new(9).unwrap())).encode(),
        behind(StatusCodes::OK, (0, 9))
    );
    assert_eq!(
        Err::<ChildExit, _>(Failure::WouldBlock).encode(),
        behind(StatusCodes::WOULD_BLOCK, (0, 0))
    );
}

/// A stream the call did not pipe is `none`, as is every stream of a failed spawn, whose child is no handle.
#[test]
fn a_spawn_answers_none_for_a_stream_it_did_not_pipe() {
    let (child, stdout) = (Handle::Held(Arc::new(7)), Handle::Held(Arc::new(8)));

    assert_eq!(
        Ok::<_, Failure>(ChildHandles {
            child: child.clone(),
            stdin: None,
            stdout: Some(stdout.clone()),
            stderr: None,
        })
        .encode(),
        behind(
            StatusCodes::OK,
            (HandleSlot(Some(child)), None, Some(stdout), None)
        )
    );
    assert_eq!(
        Err::<ChildHandles, _>(Failure::NotFound).encode(),
        behind(StatusCodes::NOT_FOUND, (HandleSlot(None), None, None, None))
    );
}

/// A command line crosses its name beside the list of its arguments, an empty argument among them, and the name is no member of the list.
#[test]
fn a_command_line_crosses_its_name_beside_its_arguments() {
    let arguments = vec![Box::from(*b"--port"), Box::default()];

    assert_eq!(
        Ok::<_, Refusal>(CommandLine {
            program: Box::from(*b"serve"),
            arguments: arguments.clone(),
        })
        .encode(),
        Encoded::Reply((Box::from(*b"serve"), arguments))
    );
}

/// A row with no failure lane answers its value, or refuses the call in its place rather than answer something its host does not have.
#[test]
fn a_refusal_stands_in_place_of_any_value() {
    assert_eq!(
        Ok::<_, Refusal>(Box::<[u8]>::from([7u8])).encode(),
        Encoded::Reply(Box::from([7]))
    );
    assert_eq!(
        Err::<Box<[u8]>, _>(Refusal("no entropy".to_string())).encode(),
        Encoded::Refused("no entropy".to_string())
    );
}

#[test]
fn an_exit_asked_crosses_its_code_beside_no_value() {
    assert_eq!(ExitAsked(7).encode(), Encoded::Exit(7, ()));
}
