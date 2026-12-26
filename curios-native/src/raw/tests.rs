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
    guest_store(test_engine(), GUEST_HEAP)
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
    let type_ = wire_func_type(store.engine(), params, results);

    Func::new(&mut *store, type_, move |mut caller, params, results| {
        body(&mut caller, params, results)
    })
}

/// What `call` answers `params` with, one value, rooted so that another call takes it.
fn answered(store: &mut Store<Guest>, call: Func, params: &[Val]) -> Result<Val, wasmtime::Error> {
    let mut answer = [Val::I32(0)];
    call.call(&mut *store, params, &mut answer)?;

    answer[0].to_rooted(store)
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

    let first = answered(&mut store, made, &[]).expect("written");
    let second = answered(&mut store, echoed, &[first]).expect("read and written again");
    taken.call(&mut store, &[second], &mut []).expect("read");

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

/// A word past a `Bool`'s and past a `Byte`'s, and a closed code outside its table, are refused rather than read as something nearby: the run stops as a defect of Curios's own, saying whose it is.
#[test]
fn a_value_its_type_does_not_admit_is_refused() {
    assert!(
        refused::<bool>(WireType::Bool, Val::I32(2))
            .contains("runtime refusal: 2 is not a Bool; a bug in Curios: report it at ")
    );
    assert!(refused::<u8>(WireType::Byte, Val::I32(256)).contains("256 is not a byte"));
    assert!(
        refused::<curios_abi::Mode>(WireType::Nat, Val::I64(99)).contains("99 is not an open mode")
    );
}

/// A value of another kind than its carrier reads is the host's own defect, since the engine hands a host each value at the type its import states: it panics, out of the call that met it.
#[test]
#[should_panic(
    expected = "the engine hands a host a value of the type its import or its array states"
)]
fn a_value_of_another_kind_than_its_carrier_panics() {
    refused::<u64>(WireType::Bool, Val::I32(1));
}

/// An element of a list of byte strings is a reference the program chose, so an array of another element standing there is refused, saying whose the defect is, rather than read at its own element type.
#[test]
fn an_array_of_another_element_where_a_byte_string_stands_is_refused() {
    let mut store = store();
    let arrays = store.data().arrays();
    let longs = ArrayRef::new_fixed(&mut store, &arrays.longs, &[Val::I64(1)])
        .expect("an array of one i64");
    let list =
        ArrayRef::new_fixed(&mut store, &arrays.elems, &[longs.into()]).expect("a list holding it");
    let reads = typed(
        &mut store,
        &[WireType::List(WireLeaf::Bytes)],
        &[],
        |caller, params, _| Vec::<Box<[u8]>>::lift(caller, params).map(drop),
    );

    let refusal = reads
        .call(&mut store, &[list.into()], &mut [])
        .expect_err("refused");

    assert!(
        format!("{refusal:?}")
            .contains("runtime refusal: an array of another element is no byte string"),
        "{refusal:?}"
    );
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
    let made = answered(&mut store, two, &[]).expect("a list of two");
    let reads = typed(
        &mut store,
        &[WireType::Option(WireLeaf::Nat)],
        &[],
        |caller, params, _| Option::<u64>::lift(caller, params).map(drop),
    );

    let refusal = reads
        .call(&mut store, &[made], &mut [])
        .expect_err("refused");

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

/// What fills a reply to come: a zero for a number, null for a handle and for an option, and an empty array of its kind for any other reference.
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
                .to_rooted(&mut *store)
                .unwrap()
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
