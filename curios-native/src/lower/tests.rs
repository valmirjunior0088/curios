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

/// A reply with more values than its type states refuses the call, naming its row, and panics nothing: the process that embeds the program goes on.
#[test]
fn a_reply_with_more_values_than_its_type_states_refuses_the_call() {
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

    let refused = call
        .call(&mut store, &[], &mut [Val::I64(0)])
        .expect_err("a value with no slot is refused");
    let said = format!("{refused:?}");

    assert!(
        said.contains(&HostOp::ClockMono.declared())
            && said.contains("a reply has more values than its type states"),
        "{said}"
    );
}
