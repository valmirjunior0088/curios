//! Each type that crosses, sent across and back through calls the engine types as it types an import of its wire types: a value comes back as it was sent at the edges of its range, a value its type does not admit and a value of another kind are refused with no panic, and a reply to come is filled as its carrier says.

use {
    super::*,
    crate::{test_support::*, *},
    curios_abi::{Carrier, WireLeaf, WireType},
    std::{
        fmt::Debug,
        sync::{Arc, Mutex},
    },
    wasmtime::{Func, Store, Val},
};

/// A store as a program runs in.
fn store() -> Store<Guest> {
    start_test_engine();

    guest_store(shared_engine(), GUEST_HEAP)
}

/// A function of `params` to `results`, typed as an import of those wire types is.
fn typed(
    store: &mut Store<Guest>,
    params: &[WireType],
    results: &[WireType],
    body: impl Fn(&mut Caller<'_, Guest>, &[Val], &mut [Val]) -> Result<(), wasmtime::Error>
    + Send
    + Sync
    + 'static,
) -> Func {
    let type_ = wire_func_type(shared_engine(), params, results);

    Func::new(&mut *store, type_, move |mut caller, params, results| {
        body(&mut caller, params, results)
    })
}

/// `value` written by one call, read and written again by a second, and read by a third: what the third reads.
fn round_trip<T>(value: T) -> T
where
    T: Lift + Lower + Clone + Send + Sync + 'static,
{
    let mut store = store();
    let wire = <T as Lift>::shape();
    let sent = value.clone();
    let made = typed(&mut store, &[], &wire, move |caller, _, results| {
        sent.clone().lower(caller, results)
    });
    let echoed = typed(&mut store, &wire, &wire, |caller, params, results| {
        T::lift(caller, params)?.lower(caller, results)
    });
    let seen = Arc::new(Mutex::new(None));
    let into = Arc::clone(&seen);
    let taken = typed(&mut store, &wire, &[], move |caller, params, _| {
        *into.lock().unwrap() = Some(T::lift(caller, params)?);

        Ok(())
    });

    let mut first = [Val::I32(0)];
    made.call(&mut store, &[], &mut first).expect("written");
    let mut second = [Val::I32(0)];
    echoed
        .call(&mut store, &first, &mut second)
        .expect("read and written again");
    taken.call(&mut store, &second, &mut []).expect("read");

    let taken = seen.lock().unwrap().take();
    taken.expect("the third call ran")
}

/// Each value comes back as it was sent.
fn each_comes_back<T>(values: impl IntoIterator<Item = T>)
where
    T: Lift + Lower + Clone + PartialEq + Debug + Send + Sync + 'static,
{
    for value in values {
        assert_eq!(round_trip(value.clone()), value);
    }
}

/// A number comes back as it was sent at each edge of its range: a `Nat` past the largest `Int`, a negative `Int`, a `Byte` at its top, and an `Flt` with its sign on zero and infinity.
#[test]
fn a_number_crosses_both_ways_at_the_edges_of_its_range() {
    each_comes_back([0u64, 1, u64::MAX]);
    each_comes_back([i64::MIN, -1, 0, i64::MAX]);
    each_comes_back([false, true]);
    each_comes_back([0u8, 255]);
    for float in [-0.0f64, f64::MIN_POSITIVE, f64::INFINITY, f64::NEG_INFINITY] {
        assert_eq!(round_trip(float).to_bits(), float.to_bits());
    }
}

/// A byte string, a handle and a closed code come back as they were sent.
#[test]
fn a_reference_and_a_code_cross_both_ways() {
    each_comes_back([Box::<[u8]>::default(), Box::from(*b"\x00\xff\x7f")]);
    each_comes_back([Handle::Stdin, Handle::Stdout, Handle::Stderr]);
    each_comes_back(curios_abi::Mode::CODES.iter().map(|(mode, _)| *mode));
}

/// A list and an option of each type they hold come back as they were sent, an empty list and `none` among them.
#[test]
fn a_list_and_an_option_cross_both_ways() {
    each_comes_back([vec![], vec![0u64, u64::MAX]]);
    each_comes_back([vec![i64::MIN, 0, i64::MAX]]);
    each_comes_back([vec![true, false, true]]);
    each_comes_back([vec![Box::<[u8]>::default(), Box::from(*b"ab")]]);
    each_comes_back([vec![Handle::Stdin, Handle::Stderr]]);
    each_comes_back([None, Some(u64::MAX)]);
    each_comes_back([None, Some(i64::MIN)]);
    each_comes_back([None, Some(true)]);
    each_comes_back([None, Some(Box::<[u8]>::from(*b"ab"))]);
    each_comes_back([None, Some(Handle::Stdout)]);
}

/// What one call refuses where it reads `T` out of `value`, handed over as an import of `wire` is: the refusal it answers with, the embedding process going on.
fn refused<T: Lift + Send + Sync + 'static>(wire: WireType, value: Val) -> String {
    let mut store = store();
    let reads = typed(&mut store, &[wire], &[], |caller, params, _| {
        T::lift(caller, params).map(drop)
    });

    let refusal = reads
        .call(&mut store, &[value], &mut [])
        .expect_err("refused");

    format!("{refusal:?}")
}

/// A word past a `Bool`'s and past a `Byte`'s, and a closed code outside its table, are refused rather than read as something nearby.
#[test]
fn a_value_its_type_does_not_admit_is_refused() {
    assert!(refused::<bool>(WireType::Bool, Val::I32(2)).contains("2 is not a Bool"));
    assert!(refused::<u8>(WireType::Byte, Val::I32(256)).contains("256 is not a byte"));
    assert!(
        refused::<curios_abi::Mode>(WireType::Nat, Val::I64(99)).contains("99 is not an open mode")
    );
}

/// A value of another kind than the type reads is refused as a compiler fault, where reading it as its kind would panic inside the call.
#[test]
fn a_value_of_another_kind_is_refused_with_no_panic() {
    assert!(refused::<u64>(WireType::Bool, Val::I32(1)).contains("a value is no i64"));
    assert!(refused::<f64>(WireType::Nat, Val::I64(1)).contains("a value is no f64"));
}

/// An option of a scalar holds one value, so its list of two is refused.
#[test]
fn an_option_of_two_values_is_refused() {
    let mut store = store();
    let two = typed(
        &mut store,
        &[],
        &[WireType::List(WireLeaf::Nat)],
        |caller, _, results| vec![1u64, 2].lower(caller, results),
    );
    let mut made = [Val::I32(0)];
    two.call(&mut store, &[], &mut made).expect("a list of two");
    let reads = typed(
        &mut store,
        &[WireType::Option(WireLeaf::Nat)],
        &[],
        |caller, params, _| Option::<u64>::lift(caller, params).map(drop),
    );

    let refusal = reads.call(&mut store, &made, &mut []).expect_err("refused");

    assert!(
        format!("{refusal:?}").contains("this one holds 2"),
        "{refusal:?}"
    );
}

/// Every wire type: those taking no element, and a list and an option of each leaf.
fn every_wire_type() -> Vec<WireType> {
    [
        WireType::Nat,
        WireType::Int,
        WireType::Bool,
        WireType::Byte,
        WireType::Flt,
        WireType::Bytes,
        WireType::Handle,
    ]
    .into_iter()
    .chain(
        WireLeaf::ALL
            .into_iter()
            .flat_map(|leaf| [WireType::List(leaf), WireType::Option(leaf)]),
    )
    .collect()
}

/// A reply to come is filled as it was before its carrier was read for it: a zero for a number, null for a handle and for an option, and an empty array of its kind for any other reference.
#[test]
fn a_reply_to_come_is_filled_by_its_carrier() {
    let mut store = store();

    for wire in every_wire_type() {
        let fills = typed(&mut store, &[], &[wire], move |caller, _, results| {
            filled(caller, &[wire], results)
        });
        let mut reply = [Val::I32(7)];
        fills.call(&mut store, &[], &mut reply).expect("filled");

        let empty = |reply: &Val, store: &mut Store<Guest>| {
            let array = reply
                .unwrap_anyref()
                .expect("an array")
                .as_array(&*store)
                .unwrap()
                .expect("an array");

            array.len(&*store).unwrap() == 0
        };
        let held = match (wire.carrier(), wire.admits_null()) {
            (Carrier::I64, _) => matches!(reply[0], Val::I64(0)),
            (Carrier::I32, _) => matches!(reply[0], Val::I32(0)),
            (Carrier::F64, _) => matches!(reply[0], Val::F64(bits) if bits == 0f64.to_bits()),
            (Carrier::Any, _) | (_, true) => matches!(reply[0], Val::AnyRef(None)),
            (Carrier::Bytes | Carrier::Longs | Carrier::Words | Carrier::Elems, false) => {
                empty(&reply[0], &mut store)
            }
        };
        assert!(held, "{wire}: {:?}", reply[0]);
    }
}
