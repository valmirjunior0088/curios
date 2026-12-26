//! The model against two oracles — never against itself.
//!
//! The first is the host's `f64`, which is right about binary64 on the machines this runs on: every case computes one operation twice and demands the same bits from a number, and a NaN from a NaN. The host is no oracle for *which* NaN, since hardware answers its own, so the NaN rule is held to a table of its own instead. The ordinary suite runs the edge grid with all its pairs, an exponent-complete corner sweep, a cancellation sweep, and a seeded sample; the exhaustive sweep of the low mantissa bits, [`sweep_low_mantissas`], is the bench's measurement `low_mantissa_sweep`, whose records hold what it read.
//!
//! The second is no machine's. It computes the exact value an operation would answer with unbounded precision and range, as an [`Exact`] rational, and checks the result against what *defines* a rounding to nearest, ties to even — it lies within the midpoints to its two neighbors, and on one only where it is even — which reads no line of `round`, so the two cannot share a mistake.

use {super::*, crate::test_support::*};

/// A seeded stream, so a failure names a case that can be re-run. `xorshift64*`, written out rather than depended on: what is under test is arithmetic, and a generator is not worth a crate.
struct Stream {
    state: u64,
}

impl Stream {
    fn new(seed: u64) -> Self {
        Self { state: seed }
    }

    fn next(&mut self) -> u64 {
        self.state ^= self.state >> 12;
        self.state ^= self.state << 25;
        self.state ^= self.state >> 27;

        self.state.wrapping_mul(0x2545_f491_4f6c_dd1d)
    }
}

/// The IEEE corners: both zeros, both infinities, a NaN, the subnormal ends, the normal ends, the values either side of where consecutive integers stop being representable, and decimal fractions no binary64 holds exactly.
fn edges() -> Vec<f64> {
    vec![
        0.0,
        -0.0,
        f64::INFINITY,
        f64::NEG_INFINITY,
        f64::NAN,
        f64::from_bits(1),
        f64::from_bits(2),
        f64::from_bits(0x000f_ffff_ffff_ffff),
        f64::MIN_POSITIVE,
        -f64::MIN_POSITIVE,
        f64::MAX,
        f64::MIN,
        1.0,
        -1.0,
        0.5,
        2.0,
        3.0,
        -3.0,
        0.1,
        0.2,
        0.3,
        1.5,
        2.5,
        -2.5,
        9_007_199_254_740_991.0,
        9_007_199_254_740_992.0,
        9_007_199_254_740_993.0,
        1.0e-30,
        1.0e30,
        123.456,
        -987.654_3,
    ]
}

fn check_binary(left: f64, right: f64) {
    let case = || format!("{:#018x}, {:#018x}", left.to_bits(), right.to_bits());
    let a = floating(left);
    let b = floating(right);

    agrees("add", case, left + right, a + b);
    agrees("sub", case, left - right, a - b);
    agrees("mul", case, left * right, a * b);
    agrees("div", case, left / right, a / b);
    agrees("rem", case, left % right, a % b);

    // `f64::min`/`f64::max` are not 754-2019's `minimum`/`maximum`: they answer the non-NaN operand, and leave an equal pair's sign to the lowering. The model and Wasm both answer a NaN and the signed one, so this oracle is spelled out rather than borrowed.
    let ordered = |negative_wins: bool| match left.is_nan() || right.is_nan() {
        true => f64::NAN,
        false if left == right => match left.is_sign_negative() == negative_wins {
            true => left,
            false => right,
        },
        false if (left < right) == negative_wins => left,
        false => right,
    };

    agrees("min", case, ordered(true), a.min(b));
    agrees("max", case, ordered(false), a.max(b));
    agrees_bitwise("copysign", case, left.copysign(right), a.copysign(b));

    assert_eq!(a.eql(b), left == right, "eql on {}", case());
    assert_eq!(a.neq(b), left != right, "neq on {}", case());
    assert_eq!(a.lt(b), left < right, "lt on {}", case());
    assert_eq!(a.le(b), left <= right, "le on {}", case());
    // The model has no `gt`/`ge`: `a > b` is spelled `b < a` from the `/sys` row on (`documentation/design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md`), so what the grid closes is the mirror itself, at every instantiation the NaN rows included.
    assert_eq!(b.lt(a), left > right, "gt as the lt mirror on {}", case());
    assert_eq!(b.le(a), left >= right, "ge as the le mirror on {}", case());
}

#[test]
fn every_operation_agrees_with_the_host_on_the_edge_grid() {
    for left in edges() {
        check_unary(left);

        for right in edges() {
            check_binary(left, right);
        }
    }
}

/// Exponent differences from zero to past the significand's width, which is the range where a subtraction cancels and the sticky bit alone decides the answer.
#[test]
fn a_cancelling_pair_agrees_with_the_host() {
    let mut stream = Stream::new(0x5eed_1234_5678_9abc);

    for _ in 0..2_000 {
        let left = f64::from_bits(stream.next());

        if !left.is_finite() || left == 0.0 {
            continue;
        }

        for step in 0..56u32 {
            let scale = f64::from_bits(u64::from(1023 - step) << 52);
            let right = left * scale;

            if right != 0.0 {
                check_binary(left, right);
                check_binary(left, -right);
            }
        }
    }
}

#[test]
fn a_seeded_sample_agrees_with_the_host() {
    let mut stream = Stream::new(0x1234_5678_9abc_def0);

    for _ in 0..50_000 {
        let left = f64::from_bits(stream.next());
        let right = f64::from_bits(stream.next());

        check_unary(left);
        check_binary(left, right);
    }
}

#[test]
fn a_conversion_agrees_with_the_host() {
    let mut stream = Stream::new(0x0fed_cba9_8765_4321);

    // Every tie at a 53-bit boundary, from where consecutive integers stop being representable to the top of the range, approached from both sides.
    for power in 53..1024u32 {
        let base = Natural::from(1u32)
            .shl_within(&Natural::from(power), u64::MAX)
            .unwrap();

        for offset in [0u32, 1, 2, 3] {
            let value = &base + &Natural::from(offset);
            let expected = value
                .to_string()
                .parse::<f64>()
                .expect("a parsable numeral");

            agrees(
                "of_natural",
                || format!("2^{power} + {offset}"),
                expected,
                Floating::of_natural(&value),
            );
        }
    }

    for _ in 0..20_000 {
        let value = Natural::from(stream.next());
        let expected = value
            .to_string()
            .parse::<f64>()
            .expect("a parsable numeral");

        agrees(
            "of_natural",
            || value.to_string(),
            expected,
            Floating::of_natural(&value),
        );
    }

    // The narrowings answer the exact integer part on their domain and refuse outside it. `to_natural(3.0e9)` is exact and unbounded, as the running program holds it.
    assert_eq!(
        floating(3.0e9).to_natural().map(|value| value.to_string()),
        Ok("3000000000".to_string()),
    );
    assert_eq!(floating(-0.0).to_natural(), Ok(Natural::zero()));
    assert_eq!(
        floating(-0.5).to_natural(),
        Err(ScalarTrap::ConversionRange)
    );
    assert_eq!(
        floating(f64::NAN).to_natural(),
        Err(ScalarTrap::ConversionRange)
    );
    assert_eq!(
        floating(f64::INFINITY).to_integer(),
        Err(ScalarTrap::ConversionRange)
    );
    assert_eq!(
        floating(-2.5).to_integer().map(|value| value.to_string()),
        Ok("-2".to_string()),
    );
}

#[test]
fn a_literal_narrows_the_way_the_host_parses_it() {
    let cases = [
        ("0", 0i32),
        ("1", 0),
        ("5", -1),
        ("123456789", -3),
        // Above the largest finite value yet below the rounding threshold, so it is that value and not an infinity — and the numeral one step up, which is.
        ("17976931348623157", 292),
        ("17976931348623159", 292),
        // The subnormal floor: a representable subnormal, a numeral under half the least one so it rounds away, and one above half so it rounds up to it.
        ("1", -323),
        ("1", -324),
        ("5", -324),
        ("999999999999999999999", -20),
        ("1", 309),
        ("1", -309),
        ("31415926535897932", -16),
        // The exponent ceiling and floor the lexer admits: the overflow clamp decides both, and must not overflow itself at the ceiling.
        ("1", i32::MAX),
        ("123456789", i32::MAX - 7),
        ("1", i32::MIN),
    ];

    for (digits, exponent) in cases {
        let value = Natural::parse_bytes(digits.as_bytes(), 10).expect("a numeral");
        let spelled = format!("{digits}e{exponent}");
        let expected = spelled.parse::<f64>().expect("a parsable literal");

        agrees(
            "of_decimal",
            || spelled.clone(),
            expected,
            Floating::of_decimal(false, &value, exponent),
        );
        agrees(
            "of_decimal",
            || format!("-{spelled}"),
            -expected,
            Floating::of_decimal(true, &value, exponent),
        );
    }
}

/// Every unary operation at **every one of the 2048 exponent fields**, over both signs and a fixed set of mantissa corners.
///
/// Deliberately a weaker claim than an exhaustive sweep, honestly stated: 2⁶⁴ inputs cannot be enumerated, so completeness moves to the axis that decides an answer's *shape*: the exponent field selects zero, subnormal, normal, infinity or NaN, and picks the subnormal grid a result is rounded on. Sweeping it whole covers every one of those cases at every scale, including all 2046 normal exponents and the two special fields, where a sample would visit a handful. The mantissa is then covered by corners rather than exhaustively — the ends, the carry boundary at `2^51`, and the low bits `round` actually reads — with [`sweep_low_mantissas`], which the bench takes as `low_mantissa_sweep`, taking the low sixteen bits whole.
///
/// Cheap enough for the ordinary suite: 2048 × 14 × 2 inputs.
#[test]
fn every_exponent_agrees_with_the_host_at_the_mantissa_corners() {
    for field in 0..=INFINITE_FIELD as u64 {
        for mantissa in MANTISSA_CORNERS {
            let bits = (field << MANTISSA_BITS) | mantissa;

            check_unary(f64::from_bits(bits));
            check_unary(f64::from_bits(bits | SIGN_MASK));
        }
    }
}

/// A float's bytes are the host's `to_le_bytes`, and the decode is the host's `from_le_bytes`, bit for bit over the corners and NaNs of either sign, kind and payload — every pattern is a value, so the bytes invert from both sides. A binary of any width but eight bytes has no host counterpart and is refused, the precondition's own statement, which only an unsound proof reaches.
#[test]
fn a_float_crosses_into_its_bytes_as_the_host_writes_them() {
    for value in [
        1.0,
        -0.0,
        f64::MIN_POSITIVE,
        f64::MAX,
        f64::INFINITY,
        f64::NAN,
        f64::from_bits(0xfff8_0000_0000_0000),
        f64::from_bits(0x7ff0_0000_0000_0001),
        f64::from_bits(0xfff4_0000_0000_1234),
    ] {
        let bytes = floating(value).to_le_bytes();

        assert_eq!(bytes.as_bytes(), &value.to_le_bytes()[..], "{value}");
        assert_eq!(
            Floating::of_le_bytes(&bytes).map(Floating::to_bits),
            Ok(value.to_bits()),
            "{value}"
        );
    }

    assert_eq!(
        Floating::of_le_bytes(&Binary::from_bytes(vec![0; 7])),
        Err(ScalarTrap::Malformed)
    );
}

/// NaN patterns of both signs and both kinds, with and without a payload.
const NANS: [u64; 6] = [
    NAN_BITS,
    NAN_BITS | SIGN_MASK,
    0x7ff0_0000_0000_0001,
    0xfff4_0000_0000_1234,
    0x7fff_ffff_ffff_ffff,
    0x7ff8_0000_0000_0042,
];

/// The NaN rule, stated as a table because the host is no oracle for it: a NaN operand answers itself made quiet, several answer the greatest of their quieted patterns whatever their order, an invalid operation with none answers the default NaN, and the bit operations never quiet.
#[test]
fn a_nan_result_is_the_greatest_quieted_nan_operand_or_the_default() {
    let one = floating(1.0);

    for left in NANS {
        let a = Floating::from_bits(left);

        for (label, result) in [
            ("sum", a + one),
            ("sum swapped", one + a),
            ("product", one * a),
            ("quotient", a / one),
            ("sqrt", a.sqrt()),
            ("nearest", a.round_integral(Whole::Nearest)),
            ("floor", a.round_integral(Whole::Floor)),
            ("ceil", a.round_integral(Whole::Ceil)),
            ("trunc", a.round_integral(Whole::Trunc)),
            ("min", a.min(one)),
            ("max", one.max(a)),
            ("rem", a % one),
        ] {
            assert_eq!(
                result.to_bits(),
                left | QUIET_BIT,
                "{label} of {left:#018x}"
            );
        }

        // A difference is the sum with the subtrahend negated, the NaN's sign included.
        assert_eq!(
            (one - a).to_bits(),
            (left ^ SIGN_MASK) | QUIET_BIT,
            "difference of {left:#018x}"
        );

        for right in NANS {
            let b = Floating::from_bits(right);
            let expected = (left | QUIET_BIT).max(right | QUIET_BIT);

            for (label, result) in [
                ("sum", a + b),
                ("sum swapped", b + a),
                ("product", a * b),
                ("product swapped", b * a),
                ("quotient", a / b),
                ("min", a.min(b)),
                ("max", b.max(a)),
                ("rem", a % b),
            ] {
                assert_eq!(
                    result.to_bits(),
                    expected,
                    "{label} of {left:#018x} and {right:#018x}"
                );
            }
        }
    }

    let zero = floating(0.0);
    let infinity = floating(f64::INFINITY);

    for (label, result) in [
        ("0 / 0", zero / zero),
        ("inf / inf", infinity / infinity),
        ("inf - inf", infinity - infinity),
        ("0 * inf", zero * infinity),
        ("sqrt(-1)", floating(-1.0).sqrt()),
        ("sqrt(-inf)", (-infinity).sqrt()),
        ("inf % 1", infinity % one),
        ("1 % 0", one % zero),
    ] {
        assert_eq!(result.to_bits(), NAN_BITS, "{label}");
    }

    for pattern in NANS {
        let nan = Floating::from_bits(pattern);

        assert_eq!(Floating::from_bits(pattern).to_bits(), pattern);
        assert_eq!((-nan).to_bits(), pattern ^ SIGN_MASK);
        assert_eq!(nan.abs().to_bits(), pattern & !SIGN_MASK);
        assert_eq!(nan.copysign(floating(-1.0)).to_bits(), pattern | SIGN_MASK);
        assert_eq!(
            floating(1.0).copysign(nan).to_bits(),
            1.0f64.copysign(f64::from_bits(pattern)).to_bits()
        );
        assert!(nan.is_nan() && !nan.is_finite());
    }
}

/// The signs and values an operation answers where no rounding happens and where it runs out: an exact zero sum is `+0.0` unless both its operands are `-0.0` (§6.3), an overflow is the infinity of its sign (§7.4), half the least subnormal is a tie its even neighbor takes, the zero of its sign, and a rounding to a whole number keeps the operand's sign on a zero.
#[test]
fn an_exact_zero_an_overflow_and_a_tie_answer_what_ieee_names() {
    let value = |v: f64| floating(v);
    let whole = |v: f64, whole: Whole| floating(v).round_integral(whole);
    let largest = f64::MAX;
    let least = f64::from_bits(1);

    for (label, result, expected) in [
        ("+0 + -0", value(0.0) + value(-0.0), 0.0),
        ("-0 + +0", value(-0.0) + value(0.0), 0.0),
        ("-0 + -0", value(-0.0) + value(-0.0), -0.0),
        ("+0 + +0", value(0.0) + value(0.0), 0.0),
        ("1 + -1", value(1.0) + value(-1.0), 0.0),
        ("2.5 - 2.5", value(2.5) - value(2.5), 0.0),
        ("-0 * 5", value(-0.0) * value(5.0), -0.0),
        ("max * 2", value(largest) * value(2.0), f64::INFINITY),
        ("-max * 2", value(-largest) * value(2.0), f64::NEG_INFINITY),
        ("max + max", value(largest) + value(largest), f64::INFINITY),
        ("least * 0.5", value(least) * value(0.5), 0.0),
        ("-least * 0.5", value(-least) * value(0.5), -0.0),
        ("ceil(-0.5)", whole(-0.5, Whole::Ceil), -0.0),
        ("floor(0.5)", whole(0.5, Whole::Floor), 0.0),
        ("floor(-1.5)", whole(-1.5, Whole::Floor), -2.0),
        ("trunc(-0.5)", whole(-0.5, Whole::Trunc), -0.0),
        ("nearest(2.5)", whole(2.5, Whole::Nearest), 2.0),
        ("nearest(0.5)", whole(0.5, Whole::Nearest), 0.0),
    ] {
        assert_eq!(result.to_bits(), expected.to_bits(), "{label}");
    }
}

/// An exact rational: the value an operation would answer with unbounded precision and range, and the second oracle's number.
#[derive(Clone, Debug)]
struct Exact {
    numerator: Integer,
    denominator: Natural,
}

impl Exact {
    fn integer(value: Integer) -> Self {
        Self {
            numerator: value,
            denominator: Natural::one(),
        }
    }

    fn zero() -> Self {
        Self::integer(Integer::from(0u32))
    }

    /// `2^1024`, where the grid would put the value past the largest finite one if the exponent went on: the oracle's stand-in for an infinity as a neighbor, which makes an overflow a tie that ties-to-even breaks toward the infinity, as IEEE does.
    fn past_largest(negative: bool) -> Self {
        let magnitude = Integer::from(shift_left(&Natural::one(), 1024));

        Self::integer(match negative {
            true => -magnitude,
            false => magnitude,
        })
    }

    /// A finite float's exact value, or the stand-in for an infinity.
    fn of(value: Floating) -> Self {
        match value.unpack() {
            Unpacked::Zero { .. } => Self::zero(),
            Unpacked::Infinite { negative } => Self::past_largest(negative),
            Unpacked::Nan(_) => panic!("a NaN has no value"),
            Unpacked::Finite {
                negative,
                magnitude,
                exponent,
            } => {
                let signed = |magnitude: Natural| {
                    let magnitude = Integer::from(magnitude);
                    match negative {
                        true => -magnitude,
                        false => magnitude,
                    }
                };

                match u32::try_from(exponent) {
                    Ok(exponent) => Self::integer(signed(shift_left(&magnitude, exponent))),
                    Err(_) => Self {
                        numerator: signed(magnitude),
                        denominator: shift_left(&Natural::one(), exponent.unsigned_abs()),
                    },
                }
            }
        }
    }

    fn cmp(&self, other: &Self) -> Ordering {
        let left = self.numerator.clone() * Integer::from(other.denominator.clone());
        let right = other.numerator.clone() * Integer::from(self.denominator.clone());

        left.cmp(&right)
    }

    fn add(&self, other: &Self) -> Self {
        Self {
            numerator: self.numerator.clone() * Integer::from(other.denominator.clone())
                + other.numerator.clone() * Integer::from(self.denominator.clone()),
            denominator: &self.denominator * &other.denominator,
        }
    }

    fn negate(&self) -> Self {
        Self {
            numerator: -self.numerator.clone(),
            denominator: self.denominator.clone(),
        }
    }

    fn mul(&self, other: &Self) -> Self {
        Self {
            numerator: self.numerator.clone() * other.numerator.clone(),
            denominator: &self.denominator * &other.denominator,
        }
    }

    /// `self / other`, `other` nonzero.
    fn div(&self, other: &Self) -> Self {
        let numerator = self.numerator.clone() * Integer::from(other.denominator.clone());
        let numerator = match other.numerator < Integer::from(0u32) {
            true => -numerator,
            false => numerator,
        };

        Self {
            numerator,
            denominator: &self.denominator * &other.numerator.magnitude(),
        }
    }

    fn half(&self) -> Self {
        Self {
            numerator: self.numerator.clone(),
            denominator: &self.denominator * &Natural::from(2u32),
        }
    }

    /// Whether this is a whole number, whatever the fraction's spelling: a float's exact value comes unreduced, `1.0` as `2^52 / 2^52`.
    fn is_integer(&self) -> bool {
        (self.numerator.magnitude() % &self.denominator).is_zero()
    }

    fn magnitude(&self) -> Self {
        Self {
            numerator: Integer::from(self.numerator.magnitude()),
            denominator: self.denominator.clone(),
        }
    }
}

/// The next float up from a finite or infinite one, `+inf` past the largest finite value: the integer successor of the pattern, read through the sign.
fn next_up(value: Floating) -> Floating {
    let bits = value.to_bits();

    match (value.is_negative(), bits & !SIGN_MASK == 0) {
        (_, true) => Floating::from_bits(1),
        (false, false) => Floating::from_bits(bits + 1),
        (true, false) => Floating::from_bits(bits - 1),
    }
}

fn next_down(value: Floating) -> Floating {
    -next_up(-value)
}

/// Whether `result` is the float nearest the exact value `place` locates, the even one where that value falls halfway. `place(v)` says how `v` stands against it — `Less` below it, `Equal` on it, `Greater` above — which is all the oracle asks, so an irrational square root is located by squaring rather than represented.
fn nearest(
    label: &str,
    case: impl Fn() -> String,
    place: impl Fn(&Exact) -> Ordering,
    result: Floating,
) {
    assert!(
        !result.is_nan(),
        "{label} on {}: a NaN from finite operands",
        case()
    );

    let r = Exact::of(result);

    let holds = match result.is_finite() {
        // An infinity from finite operands is an overflow: at the midpoint to `2^1024` or past it.
        false => {
            let negative = result.is_negative();
            let largest = Exact::of(Floating::from_bits(
                Floating::sign_bit(negative) | f64::MAX.to_bits(),
            ));

            matches!(
                (
                    negative,
                    place(&largest.add(&Exact::past_largest(negative)).half())
                ),
                (_, Ordering::Equal) | (false, Ordering::Less) | (true, Ordering::Greater)
            )
        }
        true => {
            let below = Exact::of(next_down(result)).add(&r).half();
            let above = r.add(&Exact::of(next_up(result))).half();
            let placed = match (place(&below), place(&above)) {
                (Ordering::Greater, _) | (_, Ordering::Less) => false,
                (Ordering::Equal, _) | (_, Ordering::Equal) => result.to_bits() & 1 == 0,
                _ => true,
            };

            // A zero that stands for a nonzero value carries its sign.
            let exact_sign = place(&Exact::zero()).reverse();
            let signed = !(r.cmp(&Exact::zero()) == Ordering::Equal
                && exact_sign != Ordering::Equal)
                || result.is_negative() == (exact_sign == Ordering::Less);

            placed && signed
        }
    };

    assert!(
        holds,
        "{label} on {}: answered {:#018x}",
        case(),
        result.to_bits()
    );
}

/// Every operation that rounds, over finite operands, each held to the exact value it rounds.
fn check_nearest(left: f64, right: f64) {
    let (a, b) = (floating(left), floating(right));

    if !(a.is_finite() && b.is_finite()) {
        return;
    }

    let case = || format!("{:#018x}, {:#018x}", left.to_bits(), right.to_bits());
    let (x, y) = (Exact::of(a), Exact::of(b));
    let at = |exact: Exact| move |v: &Exact| v.cmp(&exact);

    nearest("sum", case, at(x.add(&y)), a + b);
    nearest("difference", case, at(x.add(&y.negate())), a - b);
    nearest("product", case, at(x.mul(&y)), a * b);

    if y.cmp(&Exact::zero()) != Ordering::Equal {
        nearest("quotient", case, at(x.div(&y)), a / b);
    }

    if x.cmp(&Exact::zero()) == Ordering::Greater {
        let root = |v: &Exact| match v.cmp(&Exact::zero()) {
            Ordering::Less => Ordering::Less,
            _ => v.mul(v).cmp(&x),
        };

        nearest("sqrt", case, root, a.sqrt());
    }

    for whole in Whole::ALL {
        check_integral(a, whole);
    }
}

/// `round_integral` held to its own definition, since its answer is an integer rather than the nearest float: an integer, within one of the operand on the side `whole` names, or at most half away for the nearest, the even one at a tie.
fn check_integral(value: Floating, whole: Whole) {
    let answer = value.round_integral(whole);
    let exact = Exact::of(value);
    let result = Exact::of(answer);
    let one = Exact::integer(Integer::from(1u32));

    assert!(
        result.is_integer(),
        "{whole:?} of {value} is not an integer: {answer}"
    );

    let below =
        result.cmp(&exact) != Ordering::Greater && exact.cmp(&result.add(&one)) == Ordering::Less;
    let above = result.cmp(&exact) != Ordering::Less
        && exact.cmp(&result.add(&one.negate())) == Ordering::Greater;
    let holds = match whole {
        Whole::Floor => below,
        Whole::Ceil => above,
        Whole::Trunc => match exact.cmp(&Exact::zero()) {
            Ordering::Less => above,
            _ => below,
        },
        Whole::Nearest => match exact.add(&result.negate()).magnitude().cmp(&one.half()) {
            Ordering::Less => true,
            Ordering::Greater => false,
            Ordering::Equal => result.half().is_integer(),
        },
    };

    // A zero answer keeps the operand's sign.
    let signed = !answer.eql(Floating::zero(false)) || answer.is_negative() == value.is_negative();

    assert!(holds && signed, "{whole:?} of {value}: answered {answer}");
}

#[test]
fn every_operation_rounds_the_edge_grid_to_the_nearest() {
    let finite: Vec<f64> = edges().into_iter().filter(|v| v.is_finite()).collect();

    for &left in &finite {
        for &right in &finite {
            check_nearest(left, right);
        }
    }
}

/// A seeded sample of finite pairs, with a band of operands drawn near one another so sums cancel and quotients and roots carry long residues.
#[test]
fn every_operation_rounds_a_seeded_sample_to_the_nearest() {
    let mut stream = Stream::new(0xd1ec_7ed5_eed0_0001);

    for round in 0..4_000 {
        let left = f64::from_bits(stream.next());
        let right = match round % 2 {
            0 => f64::from_bits(stream.next()),
            _ => -left * f64::from_bits(0x3ff0_0000_0000_0000 | (stream.next() & 0xfff)),
        };

        check_nearest(left, right);
    }
}

/// The conversions from an unbounded integer: the ties at each 53-bit boundary up the range, a value past the largest finite one, and a seeded sample of both signs.
#[test]
fn a_conversion_rounds_an_integer_to_the_nearest() {
    let mut stream = Stream::new(0x7e57_c0de_0000_0002);
    let mut values = Vec::new();

    for power in (53..1030u32).step_by(7) {
        let base = shift_left(&Natural::one(), power);

        for offset in [0u32, 1, 2, 3, 5] {
            values.push(&base + &Natural::from(offset));
        }
    }

    for _ in 0..2_000 {
        values.push(Natural::from(stream.next()) * Natural::from(stream.next()));
    }

    for value in values {
        let exact = Exact::integer(Integer::from(value.clone()));

        nearest(
            "of_natural",
            || value.to_string(),
            |v: &Exact| v.cmp(&exact),
            Floating::of_natural(&value),
        );

        let negative = -Integer::from(value.clone());
        let exact = Exact::integer(negative.clone());

        nearest(
            "of_integer",
            || format!("-{value}"),
            |v: &Exact| v.cmp(&exact),
            Floating::of_integer(&negative),
        );
    }
}
