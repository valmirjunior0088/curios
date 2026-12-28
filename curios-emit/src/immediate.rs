//! The small-canonical immediate layout: how a packed value short enough to ride an `i31` lays its length and payload out in that i31's thirty-one bits.
//!
//! One representation contract, read in four modules — `rope_emitter`'s box, join and norm helpers, `code_emitter`'s length, element, append and chunk emissions, and the two compile-time packers in `module_emitter` and `expr_emitter`. They must agree exactly: a site that packed a small value differently would mint the one non-canonical small value in the program, and the immediate equality — one instruction, on the promise that a given packed value has one representation — would answer false against it.
//!
//! **Two constants are free; the rest are consequences.** `envelope` and `len_shift` are decided, and the payload mask, the payload byte count and the element mask follow from them and a byte's eight bits. Deriving them is what makes a disagreement unspellable rather than merely unlikely, and [`ImmediateLayout::new`] asserts the two invariants that relate the free pair: the payload fits below the length field, and the length field is wide enough to count the envelope.

use super::{get, i32_const};

/// The immediate layout. Every quantity is in the units a Wasm instruction takes them in, so a caller reads fields rather than converting.
pub struct ImmediateLayout {
    /// The longest value, in bytes, that still fits an immediate. A value past it is a rope.
    pub envelope: i32,
    /// Where the length field starts. The payload occupies the bits below it, the length those from it up to bit 30 — the top of the `i31`.
    pub len_shift: i32,
}

impl ImmediateLayout {
    pub fn new() -> Self {
        // The length rides the top 2 payload bits over up to 3 bytes, LSB-first.
        let (envelope, len_shift) = (3, 29);
        let layout = Self {
            envelope,
            len_shift,
        };
        assert!(
            layout.payload_bits() <= len_shift,
            "the payload must fit below the length field"
        );
        assert!(
            envelope < (1 << (31 - len_shift)),
            "the length field must count the whole envelope"
        );
        layout
    }

    /// Bits per element: the distance between one element's slot and the next.
    pub const STRIDE: i32 = 8;

    /// One element's mask, for the wrap an element is written through.
    pub const ELEM_MASK: i32 = (1 << Self::STRIDE) - 1;

    /// The whole payload's mask, which is what keeps the length field from bleeding into an extracted byte.
    pub fn payload_mask(&self) -> i32 {
        (1 << self.payload_bits()) - 1
    }

    /// The payload byte at `index` of the immediate whose word is in `word`, an i32 on the stack.
    pub fn byte_instrs(
        &self,
        word: &curios_wasm::LocalName,
        index: i32,
    ) -> Vec<curios_wasm::Instr> {
        assert!(index < self.slots(), "the immediate holds the byte");
        vec![
            get(word),
            i32_const(Self::STRIDE * index),
            curios_wasm::Instr::I32ShrU,
            i32_const(Self::ELEM_MASK),
            curios_wasm::Instr::I32And,
        ]
    }

    /// How many payload bytes the immediate can occupy.
    pub fn slots(&self) -> i32 {
        (self.payload_bits() as u32).div_ceil(8) as i32
    }

    fn payload_bits(&self) -> i32 {
        self.envelope * Self::STRIDE
    }

    /// Pack a whole constant value, known at compile time, into its immediate: the length in its field, the packed bytes LSB-first below it.
    ///
    /// The compile-time twin of `rope_emitter`'s `norm` helper, and the reason the two compile-time packers do not each spell the fold: they are one instruction sequence apart — a global initializer against an inline literal — and identical in what they compute.
    pub fn pack(&self, length: usize, bytes: &[u8]) -> i32 {
        assert!(length <= self.envelope as usize, "the value must fit");
        bytes.iter().enumerate().fold(
            (length as i32) << self.len_shift,
            |packed, (index, &byte)| packed | (byte as i32) << (8 * index),
        )
    }

    /// Whether a value of this length rides an immediate rather than a rope.
    pub fn holds(&self, length: usize) -> bool {
        length <= self.envelope as usize
    }
}

#[cfg(test)]
mod tests;
