//! The float model held to the host's over every low mantissa: a sweep of minutes on every core, read by the bench where the suite could only leave it ignored.

use {
    crate::{Measure, read},
    curios_num::test_support::*,
};

/// Every unary operation of the model at every exponent field, over all 2¹⁶ low mantissa bits at each, the high bits taken from the mantissa corners, of either sign, each answer held to the host's `f64` ([`sweep_low_mantissas`]). `cargo xbench measure low_mantissa_sweep` takes it: `inputs`, how many values the model was held at. A value the two answer apart stops the sitting, naming the operation and the value, so a record filed is a sweep that agreed throughout.
///
/// # Its records
///
/// `cargo xbench report low_mantissa_sweep` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn low_mantissa_sweep() {
    read("inputs", Measure::Count, None, sweep_low_mantissas());
}
