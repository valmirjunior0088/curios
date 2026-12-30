//! A call's path, and the parts of its member it calls.

use {
    super::*,
    curios_core::{Free, Term},
};

fn var(index: u64, hint: &str) -> Term {
    Term::free_var(&Free::local(index, Some(hint)))
}

/// The parts of one member whose leading lambdas take one parameter and answer a record: at slot `0` a record holding a lambda of one more parameter at its own slot `0`, and at slot `1` a lambda of one more.
fn parts() -> Vec<PartShape> {
    vec![
        PartShape {
            member: 0,
            path: Vec::new(),
            arity: 1,
        },
        PartShape {
            member: 0,
            path: vec![0, 0],
            arity: 2,
        },
        PartShape {
            member: 0,
            path: vec![1],
            arity: 2,
        },
    ]
}

#[test]
fn a_path_is_its_root_and_its_steps_in_order() {
    let (w, a, x) = (var(0, "w"), var(1, "a"), var(2, "x"));
    let term = Term::apply(
        Term::proj(Term::apply(w.clone(), [a.clone()]), 1),
        [x.clone()],
    );

    let (root, steps) = call_path(&term);

    assert_eq!(root, w);
    assert!(
        matches!(
            &steps[..],
            [Segment::Arguments(first), Segment::Field(1), Segment::Arguments(second)]
                if *first == [a.clone()] && *second == [x.clone()]
        ),
        "{steps:?}"
    );
}

// A field is followed where the arguments before it fill the part it projects out of, through a record holding the part as well as to the part itself, and the path calls the leading lambdas it answered the record by too; a field reached too early, or one no part lies at, ends the path, and the call is the part reached so far with the arguments handed it.
#[test]
fn a_path_calls_the_part_its_fields_reach_where_its_arguments_fill_each() {
    let (a, x) = (var(1, "a"), var(2, "x"));
    let arguments =
        |terms: &[&Term]| Segment::Arguments(terms.iter().map(|term| (*term).clone()).collect());

    assert_eq!(
        part_calls(
            &parts(),
            0,
            &[arguments(&[&a]), Segment::Field(1), arguments(&[&x])]
        ),
        [(2, vec![a.clone(), x.clone()]), (0, vec![a.clone()])]
    );
    assert_eq!(
        part_calls(
            &parts(),
            0,
            &[
                arguments(&[&a]),
                Segment::Field(0),
                Segment::Field(0),
                arguments(&[&x])
            ]
        ),
        [(1, vec![a.clone(), x.clone()]), (0, vec![a.clone()])]
    );
    assert_eq!(
        part_calls(&parts(), 0, &[Segment::Field(1), arguments(&[&x])]),
        [(0, Vec::new())]
    );
    assert_eq!(
        part_calls(
            &parts(),
            0,
            &[arguments(&[&a]), Segment::Field(2), arguments(&[&x])]
        ),
        [(0, vec![a.clone()])]
    );
}

// A path that reaches no field lambda lets the record it stands at escape, so it calls every part under it with the arguments it handed: the member named bare, the member applied, and a record literal held at a field.
#[test]
fn a_path_short_of_a_field_lambda_calls_every_part_under_where_it_stands() {
    let a = var(1, "a");

    assert_eq!(
        part_calls(&parts(), 0, &[]),
        [(0, Vec::new()), (1, Vec::new()), (2, Vec::new())]
    );
    assert_eq!(
        part_calls(&parts(), 0, &[Segment::Arguments(vec![a.clone()])]),
        [
            (0, vec![a.clone()]),
            (1, vec![a.clone()]),
            (2, vec![a.clone()])
        ]
    );
    assert_eq!(
        part_calls(
            &parts(),
            0,
            &[Segment::Arguments(vec![a.clone()]), Segment::Field(0)]
        ),
        [(1, vec![a.clone()]), (0, vec![a.clone()])]
    );
}

// A field that stores a member calls its leading lambdas from its holder's, as the record is answered, and nothing else there. Each part the field makes calls the part it is, at what the field hands the member and its own argument after it, and the member's leading lambdas, which answer the record that part is read from. Here the holder's second parameter is the member's first, and its first is handed nowhere.
#[test]
fn a_stored_member_is_called_where_its_record_is_answered_and_by_each_part_it_makes() {
    let shape = |member, path: &[usize], arity| PartShape {
        member,
        path: path.to_vec(),
        arity,
    };
    let parts = [
        shape(0, &[], 2),
        shape(1, &[], 1),
        shape(1, &[1], 2),
        shape(0, &[0, 1], 3),
    ];
    let stored = Stored {
        place: FieldPlace {
            member: 0,
            path: vec![0],
        },
        holder: 0,
        named: 1,
        given: vec![var(1, "e")],
        filled: true,
        parts: vec![(3, 2)],
        at: None,
    };
    let matrix = |rows, columns, same: &[(usize, usize)]| {
        let mut matrix = CallMatrix::unknown(rows, columns);
        for (row, column) in same {
            matrix.set(*row, *column, Size::Same);
        }
        matrix
    };

    assert_eq!(
        stored_calls(&parts, &stored, &matrix(2, 1, &[(1, 0)])),
        [
            Call {
                caller: 0,
                callee: 1,
                matrix: matrix(2, 1, &[(1, 0)]),
            },
            Call {
                caller: 3,
                callee: 2,
                matrix: matrix(3, 2, &[(1, 0), (2, 1)]),
            },
            Call {
                caller: 3,
                callee: 1,
                matrix: matrix(3, 1, &[(1, 0)]),
            },
        ]
    );
}

// A field that names a member short of its leading lambdas stores a function, whose one part is those lambdas, taking what they are not handed: answering the record calls nothing, and the part, applied, answers what escapes, so it calls each of the member's parts, claiming nothing past what the lambdas take. Here the holder's one parameter, graded below it, is the member's first, and the part's own is the member's second.
#[test]
fn a_stored_function_calls_each_part_of_its_member_where_it_is_applied() {
    let shape = |member, path: &[usize], arity| PartShape {
        member,
        path: path.to_vec(),
        arity,
    };
    let parts = [
        shape(0, &[], 1),
        shape(1, &[], 2),
        shape(1, &[0], 4),
        shape(0, &[0], 2),
    ];
    let stored = Stored {
        place: FieldPlace {
            member: 0,
            path: vec![0],
        },
        holder: 0,
        named: 1,
        given: vec![var(1, "e")],
        filled: false,
        parts: vec![(3, 1)],
        at: None,
    };
    let mut given = CallMatrix::unknown(1, 1);
    given.set(0, 0, Size::Less);
    let through = |columns| {
        let mut matrix = CallMatrix::unknown(2, columns);
        matrix.set(0, 0, Size::Less);
        matrix.set(1, 1, Size::Same);
        matrix
    };

    assert_eq!(
        stored_calls(&parts, &stored, &given),
        [(1, through(2)), (2, through(4))].map(|(callee, matrix)| Call {
            caller: 3,
            callee,
            matrix,
        })
    );
}
