//! What each [`curios_cps::Panic`] says, and the names of the function that says it and of the data segment it reads.
//!
//! A refusal is a call to the class's `$refuse/<class>` helper, followed by the `unreachable` that keeps the block's type — [`Table::refuse_instrs`](super::Table::refuse_instrs) is the one spelling of that sequence, whether the class arrived as a `curios_cps::Node::Panic` or was decided while emitting an intrinsic. The helper builds the sentence from a passive data segment and hands it to the `sys.panic` import, so a message exists only once a refusal fires: a module declares the helpers its code can reach and allocates nothing for them at start-up. The vocabulary is the IR's ([`curios_cps::Panic`]); the text is this module's, so a sentence is spelled once and the IR never carries prose. Each names what was broken, never the operation, because by the time a refusal is emitted `x * 2` may be a shift and a folded literal is no operation at all.

use curios_common::DEFECT_LINE;

/// The sentence `class` reaches the user as, a cycle's naming the member `named` spells.
pub fn refusal_message(
    class: curios_cps::Panic,
    named: impl Fn(curios_cps::MemberId) -> String,
) -> String {
    let sentence = match class {
        curios_cps::Panic::Cycle(Some(member)) => {
            return format!(
                "a value was read while it was still being computed: `{}`",
                named(member)
            );
        }
        curios_cps::Panic::NatWire => "a foreign function takes a Nat below 2^64 only",
        curios_cps::Panic::IntWire => "a foreign function takes an Int from -2^63 to 2^63 - 1 only",
        curios_cps::Panic::Capacity => "a length or a capacity is past the most, 2^32 - 1 elements",
        curios_cps::Panic::OutOfBounds => "a read reached past the end of a Bytes or List value",
        curios_cps::Panic::FltDecode => "a Flt was decoded from a byte string not eight bytes long",
        curios_cps::Panic::Cycle(None) => "a value was read while it was still being computed",
        curios_cps::Panic::Invariant => {
            return format!("the program reached an arm proved unreachable; {DEFECT_LINE}");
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
