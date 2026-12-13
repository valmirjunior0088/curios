//! What each [`curios_cps::Panic`] says, and the names of the function that says it and of the data segment it reads.
//!
//! A refusal is a call to the class's `$refuse/<class>` helper, followed by the `unreachable` that keeps the block's type — [`Table::refuse_instrs`](super::Table::refuse_instrs) is the one spelling of that sequence, whether the class arrived as a `curios_cps::Node::Panic` or was decided while lowering an intrinsic. The helper builds the sentence from a passive data segment and hands it to the `sys.panic` import, so a message exists only once a refusal fires: a module declares the helpers its code can reach and allocates nothing for them at start-up. The vocabulary is the IR's ([`curios_cps::Panic`]); the text is this module's, so a sentence is spelled once and the IR never carries prose. Each names what was broken, and a remedy where the program has one, never the operation, because by the time a refusal is emitted `x * 2` may be a shift and a folded literal is no operation at all.

/// The sentence `class` reaches the user as, a cycle's naming the member `named` spells.
pub fn refusal_message(
    class: curios_cps::Panic,
    named: impl Fn(curios_cps::MemberId) -> String,
) -> String {
    let sentence = match class {
        curios_cps::Panic::Cycle(Some(member)) => {
            return format!(
                "the recursive value `{}` was read while its own initializer was still running: the group's members form a cycle no forcing order can satisfy",
                named(member)
            );
        }
        curios_cps::Panic::NatWire => {
            "a Nat argument to a foreign function is past what the wire carries: a Nat crosses below 2^64, and inside the program it is unbounded"
        }
        curios_cps::Panic::IntWire => {
            "an Int argument to a foreign function is outside what the wire carries: an Int crosses between -2^63 and 2^63 - 1, and inside the program it is unbounded"
        }
        curios_cps::Panic::Capacity => {
            "a value is past what the runtime can hold: a length or capacity exceeds 2^32 - 1 elements; use a smaller value"
        }
        curios_cps::Panic::OutOfBounds => "a read reached past the end of a Bytes or List value",
        curios_cps::Panic::FltDecode => {
            "a Flt was decoded from a byte string that is not eight bytes long"
        }
        curios_cps::Panic::Cycle(None) => {
            "a recursive value was read while its own initializer was still running: the group's members form a cycle no forcing order can satisfy"
        }
        curios_cps::Panic::Invariant => {
            "the program reached an arm the compiler had proved unreachable; this is a compiler bug, please report the program"
        }
    };
    sentence.to_owned()
}

/// The helper that refuses with `class`'s sentence, named by the class's own spelling.
pub fn refuse_func_name(class: curios_cps::Panic) -> curios_wasm::FuncName {
    curios_wasm::FuncName::from(format!("refuse/{class}"))
}

/// The passive data segment holding `class`'s sentence, which its helper alone reads.
pub fn refusal_data_name(class: curios_cps::Panic) -> curios_wasm::DataName {
    curios_wasm::DataName::from(format!("refusal/{class}"))
}
