//! What a reply that does not fit its own type meets.

use {
    super::*,
    crate::{test_support::*, *},
    curios_abi::{PayloadSlots, WirePayload},
    std::convert::identity,
    wasmtime::{Func, FuncType, ValType},
};

/// A payload that hands on one value more than the one slot it states.
struct Overlong;

impl WirePayload for Overlong {
    type Label = &'static str;

    fn slots() -> PayloadSlots<&'static str> {
        PayloadSlots::Value(WireType::Nat, identity)
    }

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        write(WireValue::Nat(1))?;
        write(WireValue::Nat(2))
    }

    fn pad<E>(write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        write(WireValue::Nat(0))
    }
}

/// A reply with more values than its type states is the host's own defect, since the program hands no reply: it panics, out of the call that met it.
#[test]
#[should_panic(expected = "a reply has more values than its type states")]
fn a_reply_with_more_values_than_its_type_states_panics() {
    start_test_engine();
    let mut store = guest_store(shared_engine(), GUEST_HEAP);
    let call = Func::new(
        &mut store,
        FuncType::new(shared_engine(), [], [ValType::I64]),
        |mut caller, _, results| {
            Replied {
                op: HostOp::ClockMono,
                reply: Overlong,
            }
            .reply(&mut caller, results)
        },
    );

    call.call(&mut store, &[], &mut [Val::I64(0)])
        .expect_err("the call panics before it answers");
}
