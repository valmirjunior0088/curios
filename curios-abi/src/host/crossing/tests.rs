//! How a reply encodes: the status first, a payload's values or the padding in their place, and a termination or a refusal in place of any value.

use {
    super::*,
    crate::*,
    std::{convert::Infallible, num::NonZeroU32, sync::Arc},
};

/// What `reply` crosses as: its values in the order it hands them on, and how it was encoded.
fn crossed(reply: impl WireReply) -> (Vec<WireValue>, Encoded) {
    let mut values = Vec::new();
    let Ok(encoded) = reply.encode(&mut |value| {
        values.push(value);

        Ok::<_, Infallible>(())
    });

    (values, encoded)
}

#[test]
fn a_failure_pads_the_payload_it_does_not_carry() {
    assert_eq!(
        crossed(Err::<Handle, _>(Failure::WouldBlock)),
        (
            vec![
                WireValue::Nat(StatusCodes::WOULD_BLOCK),
                WireValue::Handle(None)
            ],
            Encoded::Reply
        )
    );
    assert_eq!(
        crossed(Err::<TtySize, _>(Failure::Other(25))),
        (
            vec![
                WireValue::Nat(StatusCodes::OTHER_BASE + 25),
                WireValue::Nat(0),
                WireValue::Nat(0)
            ],
            Encoded::Reply
        )
    );
}

#[test]
fn a_stream_answers_its_bytes_or_its_end() {
    assert_eq!(
        crossed(Ok::<_, Failure>(Some(Box::<[u8]>::from(*b"ab")))),
        (
            vec![
                WireValue::Nat(StatusCodes::OK),
                WireValue::Bytes(Box::from(*b"ab"))
            ],
            Encoded::Reply
        )
    );
    assert_eq!(
        crossed(Ok::<Option<Box<[u8]>>, Failure>(None)),
        (
            vec![
                WireValue::Nat(StatusCodes::EOF),
                WireValue::Bytes(Box::default())
            ],
            Encoded::Reply
        )
    );
}

#[test]
fn an_absence_crosses_as_not_found() {
    assert_eq!(
        crossed(None::<Box<[u8]>>),
        (
            vec![
                WireValue::Nat(StatusCodes::NOT_FOUND),
                WireValue::Bytes(Box::default())
            ],
            Encoded::Reply
        )
    );
}

/// A list of naturals is one value, as long as the list is: an empty one crosses as the list it is.
#[test]
fn a_list_of_naturals_crosses_as_one_value() {
    assert_eq!(
        crossed(vec![0u64, 4]),
        (vec![WireValue::NatList(vec![0, 4])], Encoded::Reply)
    );
    assert_eq!(
        crossed(Vec::<u64>::new()),
        (vec![WireValue::NatList(vec![])], Encoded::Reply)
    );
}

/// The pair `(code, signal)` has one field that applies, and the other crosses as zero: the code as the byte it is, and a failure's padding a byte too.
#[test]
fn a_child_exit_fills_the_field_that_applies() {
    assert_eq!(
        crossed(Ok::<_, Failure>(ChildExit::Code(3))),
        (
            vec![
                WireValue::Nat(StatusCodes::OK),
                WireValue::Byte(3),
                WireValue::Nat(0)
            ],
            Encoded::Reply
        )
    );
    assert_eq!(
        crossed(Ok::<_, Failure>(ChildExit::Signal(
            NonZeroU32::new(9).unwrap()
        ))),
        (
            vec![
                WireValue::Nat(StatusCodes::OK),
                WireValue::Byte(0),
                WireValue::Nat(9)
            ],
            Encoded::Reply
        )
    );
    assert_eq!(
        crossed(Err::<ChildExit, _>(Failure::WouldBlock)),
        (
            vec![
                WireValue::Nat(StatusCodes::WOULD_BLOCK),
                WireValue::Byte(0),
                WireValue::Nat(0)
            ],
            Encoded::Reply
        )
    );
}

/// A stream the call did not pipe crosses as null, which is also what every slot of a failed spawn crosses as.
#[test]
fn a_spawn_answers_null_for_a_stream_it_did_not_pipe() {
    let none = || WireValue::Handle(None);
    let (child, stdout) = (Handle::Held(Arc::new(7)), Handle::Held(Arc::new(8)));

    assert_eq!(
        crossed(Ok::<_, Failure>(ChildHandles {
            child: child.clone(),
            stdin: None,
            stdout: Some(stdout.clone()),
            stderr: None,
        })),
        (
            vec![
                WireValue::Nat(StatusCodes::OK),
                WireValue::Handle(Some(child)),
                none(),
                WireValue::Handle(Some(stdout)),
                none()
            ],
            Encoded::Reply
        )
    );
    assert_eq!(
        crossed(Err::<ChildHandles, _>(Failure::NotFound)),
        (
            vec![
                WireValue::Nat(StatusCodes::NOT_FOUND),
                none(),
                none(),
                none(),
                none()
            ],
            Encoded::Reply
        )
    );
}

/// A command line crosses its name beside the list of its arguments, an empty argument among them, and the name is no member of the list.
#[test]
fn a_command_line_crosses_its_name_beside_its_arguments() {
    let arguments = vec![Box::from(*b"--port"), Box::default()];

    assert_eq!(
        crossed(Ok::<_, Refusal>(CommandLine {
            program: Box::from(*b"serve"),
            arguments: arguments.clone(),
        })),
        (
            vec![
                WireValue::Bytes(Box::from(*b"serve")),
                WireValue::BytesList(arguments)
            ],
            Encoded::Reply
        )
    );
}

/// A row with no failure lane answers its value, or refuses the call in its place rather than answer something its host does not have.
#[test]
fn a_refusal_stands_in_place_of_any_value() {
    assert_eq!(
        crossed(Ok::<_, Refusal>(Box::<[u8]>::from([7u8]))),
        (vec![WireValue::Bytes(Box::from([7]))], Encoded::Reply)
    );
    assert_eq!(
        crossed(Err::<Box<[u8]>, _>(Refusal("no entropy".to_string()))),
        (vec![], Encoded::Refused("no entropy".to_string()))
    );
}

#[test]
fn a_termination_ends_the_instance_in_place_of_any_value() {
    assert_eq!(crossed(Termination(7)), (vec![], Encoded::Terminate(7)));
}

/// A value that could not be written ends the reply there, with what the writer failed with and nothing handed on after it.
#[test]
fn a_reply_stops_at_the_first_value_its_writer_fails_on() {
    for refused in 0..3 {
        let mut written = 0;
        let encoded = Ok::<_, Failure>(TtySize { cols: 80, rows: 24 }).encode(&mut |_| {
            written += 1;

            match written > refused {
                true => Err(refused),
                false => Ok(()),
            }
        });

        assert_eq!(encoded, Err(refused));
        assert_eq!(written, refused + 1);
    }
}
