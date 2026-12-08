//! Why a group is not known to terminate, as the totality walk through a real checker names it: the calls that go round without descending, by the names its group writes, and what going round hands each parameter back.

use {
    super::test_support::*,
    curios_analysis::{Circuit, CircuitCall, CircuitParam, CircuitPart, Undescended, undescended},
    curios_core::{Build, CallMatrix, Free, Intrinsic, RecGroup, RecMember, Size, Subterm, Term},
};

/// A member of a group a test binds, its parameters all at `Nat` and so its result.
struct Member {
    name: Free,
    params: Vec<Free>,
    body: Term,
}

/// The group `rec` binds `members` in.
fn group_of(members: Vec<Member>) -> RecGroup {
    let nat = || Term::intrinsic(Intrinsic::NatType);
    let tail = Term::free_var(&members[0].name);
    let members = members
        .into_iter()
        .map(|Member { name, params, body }| {
            let telescope = params
                .iter()
                .map(|param| (*param, nat()))
                .collect::<Vec<_>>();
            RecMember {
                label: name,
                type_: Term::func_type(telescope.clone(), nat()),
                body: Term::func(telescope, body),
            }
        })
        .collect::<Vec<_>>();
    let Subterm::Rec(block) = &*Term::rec(members, tail) else {
        panic!("the fixture changed shape");
    };
    block.group().clone()
}

/// The part of `member` whose parameters are `params`, as a circuit names it.
fn named(member: &str, params: &[&str]) -> CircuitPart {
    CircuitPart {
        member: Some(member.to_string()),
        path: Vec::new(),
        params: params
            .iter()
            .map(|param| CircuitParam {
                name: Some(param.to_string()),
                hidden: false,
            })
            .collect(),
    }
}

/// A matrix over `rows` parameters and `columns` arguments, each argument at `(row, column)` in `same` no larger than the parameter, and nothing else claimed.
fn handing(rows: usize, columns: usize, same: &[(usize, usize)]) -> CallMatrix {
    let mut matrix = CallMatrix::unknown(rows, columns);
    for &(row, column) in same {
        matrix.set(row, column, Size::Same);
    }
    matrix
}

/// `f(n)` calling itself with `n` is a circuit of that call alone, named by the member and parameter the group writes, `n` handed back no smaller; a member that calls nothing is none.
#[test]
fn a_call_handing_its_parameter_on_is_named_as_written() {
    let (f, n) = (Free::local(1, Some("f")), Free::local(2, Some("n")));
    let spin = group_of(vec![Member {
        name: f,
        params: vec![n],
        body: Term::apply(Term::free_var(&f), [Term::free_var(&n)]),
    }]);
    let call = CircuitCall {
        caller: named("f", &["n"]),
        callee: named("f", &["n"]),
        matrix: handing(1, 1, &[(0, 0)]),
        at: None,
    };

    assert_eq!(
        undescended(&mut certifier(), &spin, &[Some(0)]),
        Ok(Some(vec![Undescended::Circuit(Circuit {
            calls: vec![call],
            round: handing(1, 1, &[(0, 0)]),
        })]))
    );
    let still = group_of(vec![Member {
        name: f,
        params: vec![n],
        body: Term::free_var(&n),
    }]);
    assert_eq!(undescended(&mut certifier(), &still, &[Some(0)]), Ok(None));
}

/// `ping(n, m)` calling `pong(m, n)` and `pong(a, b)` calling `ping(b, a)` go round through both, `ping`'s call first where the circuit is asked through `ping` and `pong`'s first where through `pong`, each parameter handed back no smaller.
#[test]
fn a_circuit_through_two_members_starts_at_the_member_asked_through() {
    let (ping, pong) = (Free::local(1, Some("ping")), Free::local(2, Some("pong")));
    let (n, m) = (Free::local(3, Some("n")), Free::local(4, Some("m")));
    let (a, b) = (Free::local(5, Some("a")), Free::local(6, Some("b")));
    let call = |callee: &Free, arguments: [&Free; 2]| {
        Term::apply(Term::free_var(callee), arguments.map(Term::free_var))
    };
    let pair = || {
        group_of(vec![
            Member {
                name: ping,
                params: vec![n, m],
                body: call(&pong, [&m, &n]),
            },
            Member {
                name: pong,
                params: vec![a, b],
                body: call(&ping, [&b, &a]),
            },
        ])
    };
    let ping_calls = CircuitCall {
        caller: named("ping", &["n", "m"]),
        callee: named("pong", &["a", "b"]),
        matrix: handing(2, 2, &[(1, 0), (0, 1)]),
        at: None,
    };
    let pong_calls = CircuitCall {
        caller: named("pong", &["a", "b"]),
        callee: named("ping", &["n", "m"]),
        matrix: handing(2, 2, &[(1, 0), (0, 1)]),
        at: None,
    };
    let round = handing(2, 2, &[(0, 0), (1, 1)]);

    assert_eq!(
        undescended(&mut certifier(), &pair(), &[Some(0), Some(1)]),
        Ok(Some(vec![
            Undescended::Circuit(Circuit {
                calls: vec![ping_calls.clone(), pong_calls.clone()],
                round: round.clone(),
            }),
            Undescended::Circuit(Circuit {
                calls: vec![pong_calls, ping_calls],
                round,
            }),
        ]))
    );
}
