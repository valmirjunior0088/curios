//! The rows: at each carrier, what `Eq/refl()` closes because it computes, the laws no computation closes, each a lemma of `/std`'s or a `prove()`, and the controls, which are no laws.

use {super::*, curios_common::fill};

/// One carrier's rows: the binders every claim is stated under, the laws `Eq/refl()` closes, and the laws it refuses.
struct Carrier {
    name: &'static str,
    binders: &'static str,
    held: &'static [&'static str],
    refused: &'static [&'static str],
}

/// The binders every operand row is stated under: functions to call, so an operand is a call no rule reads into, two proofs of each of two bounds, and numbers.
const OPERAND_BINDERS: &str = "a: Nat, b: Nat, c: Nat, n: Nat, m: Nat, f: (Nat) -> Nat, g: (Nat) -> Nat, i: Int, j: Int, h: (Int) -> Int, e: (Int) -> Int, p: (Nat) -> Bool, q: (Nat) -> Bool, r: (Nat) -> Flt, s: (Nat) -> Flt, u: ((Nat) -> Nat) -> Nat, w: (n: Nat, at: Holds(n < 10)) -> Nat, p1: Holds(a < 10), p2: Holds(a < 10), q1: Holds(b < 10), q2: Holds(b < 10)";

/// What the operand rows are stated under: a sum by another name, so a call of `f` at `plus(a, b)` and one at `a + b` are two terms as written and one as they compute, in an argument no reduction of the call reaches.
const RESPELLED: &str =
    "def plus(m: Nat, n: Nat) -> Nat => m + n;\ndef added(i: Int, j: Int) -> Int => i + j;";

/// Two applications of one operation whose operands convert, each in its place: under every operation of a number, a truth value and a float, at every depth, and where the operands are one by a proof's irrelevance, by an arm or under a binder.
const OPERANDS_HELD: &[&str] = &[
    // Each operation of a natural.
    "Eq()(f(a + b) + g(b + c), f(plus(a, b)) + g(plus(b, c)))",
    "Eq()(f(a + b) * g(b + c), f(plus(a, b)) * g(plus(b, c)))",
    "Eq()(f(a + b) - g(b + c), f(plus(a, b)) - g(plus(b, c)))",
    "Eq()(Nat/pow(f(a + b), g(b + c)), Nat/pow(f(plus(a, b)), g(plus(b, c))))",
    "Eq()(Nat/and(f(a + b), g(b + c)), Nat/and(f(plus(a, b)), g(plus(b, c))))",
    "Eq()(f(a + b) <= g(b + c), f(plus(a, b)) <= g(plus(b, c)))",
    "Eq()(f(a + b) == g(b + c), f(plus(a, b)) == g(plus(b, c)))",
    "Eq()(f(a + b) != g(b + c), f(plus(a, b)) != g(plus(b, c)))",
    // Each of an integer.
    "Eq()(h(i + j) + e(j + i), h(added(i, j)) + e(added(j, i)))",
    "Eq()(h(i + j) * e(j + i), h(added(i, j)) * e(added(j, i)))",
    "Eq()(h(i + j) - e(j + i), h(added(i, j)) - e(added(j, i)))",
    "Eq()(Int/abs(h(i + j)), Int/abs(h(added(i, j))))",
    "Eq()(Int/and(h(i + j), e(j + i)), Int/and(h(added(i, j)), e(added(j, i))))",
    "Eq()(Int/xor(h(i + j), e(j + i)), Int/xor(h(added(i, j)), e(added(j, i))))",
    "Eq()(h(i + j) <= e(j + i), h(added(i, j)) <= e(added(j, i)))",
    "Eq()(h(i + j) == e(j + i), h(added(i, j)) == e(added(j, i)))",
    // Each of a truth value and of a float.
    "Eq()(p(a + b) && q(b + c), p(plus(a, b)) && q(plus(b, c)))",
    "Eq()(p(a + b) || q(b + c), p(plus(a, b)) || q(plus(b, c)))",
    "Eq()(Bool/xor(p(a + b), q(b + c)), Bool/xor(p(plus(a, b)), q(plus(b, c))))",
    "Eq()(r(a + b) + s(b + c), r(plus(a, b)) + s(plus(b, c)))",
    "Eq()(r(a + b) * s(b + c), r(plus(a, b)) * s(plus(b, c)))",
    "Eq()(Flt/min(r(a + b), s(b + c)), Flt/min(r(plus(a, b)), s(plus(b, c))))",
    "Eq()(Flt/copysign(r(a + b), Flt/neg(s(b + c))), Flt/copysign(r(plus(a, b)), Flt/neg(s(plus(b, c)))))",
    // An operation under another, and under a comparison under a connective.
    "Eq()(f(a + b) * g(b + c) + f(g(a + b)), f(plus(a, b)) * g(plus(b, c)) + f(g(plus(a, b))))",
    "Eq()(Int/and(h(i + j) * e(j), Int/xor(i, e(j + i))), Int/and(h(added(i, j)) * e(j), Int/xor(i, e(added(j, i)))))",
    "Eq()((f(a + b) < c) && (g(b + c) < n), (f(plus(a, b)) < c) && (g(plus(b, c)) < n))",
    // One call under two proofs of its bound, in each place and in both at once.
    "Eq()(w(a, p1) * w(b, q1), w(a, p2) * w(b, q1))",
    "Eq()(w(a, p1) * w(b, q1), w(a, p2) * w(b, q2))",
    "Eq()(w(a, p1) + w(b, q1), w(a, p2) + w(b, q2))",
    "Eq()(w(a, p1) == w(b, q1), w(a, p2) == w(b, q2))",
    // Two functions one under a binder, and two stuck `match`es one in an arm.
    "Eq()(u((x) => x + a) + u((x) => x + b), u((x) => plus(x, a)) + u((x) => plus(x, b)))",
    "Eq()((match n | 0 => a + b | _ => c end) * (match m | 0 => b + c | _ => a end), (match n | 0 => plus(a, b) | _ => c end) * (match m | 0 => plus(b, c) | _ => a end))",
    // Two arms that each hold a quotient or a remainder. A written `/` takes a universe level of its own, the level of the precondition its concept states, which the quotient's value does not read.
    "Eq()((match n | 0 => a + b | _ => c / 2 end) + (match m | 0 => b + c | _ => a % 2 end), (match n | 0 => plus(a, b) | _ => c / 2 end) + (match m | 0 => plus(b, c) | _ => a % 2 end))",
];

/// The controls beside them. Each holds every operand of the other side and in another place: exchanged under an operation whose two operands commute, which is that operation's lemma, crossed between two operations of one kind, or moved across the operation above. The rest are apart in the operation, in a head, or in an operand a proof's irrelevance does not reach.
const OPERANDS_REFUSED: &[&str] = &[
    // Exchanged, under every operation that commutes.
    "Eq()(f(a) + g(b), g(b) + f(a))",
    "Eq()(f(a) * g(b), g(b) * f(a))",
    "Eq()(f(a) == g(b), g(b) == f(a))",
    "Eq()(f(a) != g(b), g(b) != f(a))",
    "Eq()(Nat/and(f(a), g(b)), Nat/and(g(b), f(a)))",
    "Eq()(h(i) + e(j), e(j) + h(i))",
    "Eq()(h(i) * e(j), e(j) * h(i))",
    "Eq()(h(i) == e(j), e(j) == h(i))",
    "Eq()(Int/and(h(i), e(j)), Int/and(e(j), h(i)))",
    "Eq()(Int/or(h(i), e(j)), Int/or(e(j), h(i)))",
    "Eq()(Int/xor(h(i), e(j)), Int/xor(e(j), h(i)))",
    "Eq()(p(a) && q(b), q(b) && p(a))",
    "Eq()(p(a) || q(b), q(b) || p(a))",
    "Eq()(r(a) + s(b), s(b) + r(a))",
    "Eq()(r(a) * s(b), s(b) * r(a))",
    "Eq()(w(a, p1) * w(b, q1), w(b, q2) * w(a, p2))",
    // Exchanged under a call, which reads its argument by its place too.
    "Eq()(f(a + b), f(b + a))",
    "Eq()(u((x) => x + a), u((x) => a + x))",
    "Eq()((match n | 0 => a + b | _ => c end) + m, (match n | 0 => b + a | _ => c end) + m)",
    // Crossed between two operations of one kind, or moved across the operation above.
    "Eq()(Int/and(h(i), e(j)) + Int/and(i, j), Int/and(h(i), j) + Int/and(i, e(j)))",
    "Eq()((a < b) && (b < c), (b < a) && (c < b))",
    "Eq()(Int/and(i + j, h(i)), Int/and(i, j + h(i)))",
    "Eq()((r(a) + r(b)) + r(c), r(a) + (r(b) + r(c)))",
    // Another operation, another head and another argument.
    "Eq()(Int/or(i, j), Int/and(i, j))",
    "Eq()(f(a + b) + g(b), g(a + b) + g(b))",
    "Eq()(w(a, p1) * w(b, q1), w(a, p2) * w(a, p1))",
];

const CARRIERS: &[Carrier] = &[
    Carrier {
        // The defining equations, taken wherever a literal nought or a successor stands: a sum steps on either operand, a product on its first and at a nought on either side, and a difference takes off the successors both sides have. Every other law of the ring is a lemma of `/std`, by induction.
        name: "Nat under +, * and -",
        binders: "x: Nat, y: Nat, z: Nat, f: (Nat) -> Nat, g: (Nat) -> Nat",
        held: &[
            // A nought is no summand, and a successor on either side comes out in front.
            "Eq()(x + 0, x)",
            "Eq()(0 + x, x)",
            "Eq()((x + 1) + y, (x + y) + 1)",
            "Eq()(x + (y + 1), (x + y) + 1)",
            "Eq()((x + 2) + (y + 3), (x + y) + 5)",
            // A product by a nought is nought, and of a successor one more of its second operand.
            "Eq()(x * 0, 0)",
            "Eq()(0 * x, 0)",
            "Eq()(1 * x, x)",
            "Eq()((x + 1) * y, y + x * y)",
            "Eq()((x + 1) * (y + 1), y + x * (y + 1) + 1)",
            "Eq()((x + 1) * 2, x * 2 + 2)",
            "Eq()(3 * (x + 2), 3 * x + 6)",
            "Eq()(2 * x, x + x)",
            // Of a literal however large: one step tells `1000001 * x` from the product before it, and none writes it out.
            "Eq()(1000001 * x, x + 1000000 * x)",
            // The successors both sides have come off, and what is left is the difference of what is under them.
            "Eq()(x - 0, x)",
            "Eq()((x + 3) - (y + 1), (x + 2) - y)",
            "Eq()((x + 5) - 3, x + 2)",
        ],
        refused: &[
            // Commutativity and associativity, on their own and under a call or a comparison.
            "Eq()(x + y, y + x)",
            "Eq()((x + y) + z, x + (y + z))",
            "Eq()(x * y, y * x)",
            "Eq()((x * y) * z, x * (y * z))",
            "Eq()(f(x + y), f(y + x))",
            "Eq()(f(x + 1) + f(y + 1), f(y + 1) + f(x + 1))",
            "Eq()(f(x + y) + g(y + z), g(z + y) + f(y + x))",
            "Eq()(x == y, y == x)",
            "Eq()(x != y, y != x)",
            "Eq()(x + y == y + x, true)",
            // Units and noughts on the side no step reads.
            "Eq()(x * 1, x)",
            "Eq()(0 - x, 0)",
            // Distribution, on either side, and like summands gathered under one factor.
            "Eq()(x * (y + z), x * y + x * z)",
            "Eq()((x + y) * z, x * z + y * z)",
            "Eq()((x + 1) * y, x * y + y)",
            "Eq()((x + 1) * (y + 2), x * y + 2 * x + y + 2)",
            "Eq()(x * 2, 2 * x)",
            "Eq()(x + x, x * 2)",
            "Eq()(x * (y + 1), x + x * y)",
            "Eq()(2 * (3 * x), 6 * x)",
            "Eq()((x * 2) * 3, x * 6)",
            "Eq()(x * 2 + x * 3, x * 5)",
            "Eq()((x + y) * 2, x * 2 + y * 2)",
            "Eq()((x + y + 1) + (x + 2), 2 * x + y + 3)",
            "Eq()(x * y + y * x, 2 * (x * y))",
            // A difference of a number with itself, of a sum with a summand, and of a difference.
            "Eq()(x - x, 0)",
            "Eq()((x + y) - y, x)",
            "Eq()((x + y) - x, y)",
            "Eq()((x - y) - z, x - (y + z))",
            // Controls, and neither is a law: a sum is not its summand, and a difference truncates, so adding back what it took off fails at `x = 0, y = 1`.
            "Eq()(x + y, x)",
            "Eq()((x - y) + y, x)",
        ],
    },
    Carrier {
        // An operation of an integer steps where the form of each operand is seen, `Int/of_nat(n)` or `-1 - Int/of_nat(n)`, and is `Nat`'s of what they hold. At a variable it stands, and every law of the ring is a lemma of `/std`, by the two forms.
        name: "Int under +, * and -",
        binders: "i: Int, j: Int, k: Int, h: (Int) -> Int, m: Nat, n: Nat",
        held: &[
            "Eq()(Int/of_nat(m) + Int/of_nat(n), Int/of_nat(m + n))",
            "Eq()(Int/of_nat(m) * Int/of_nat(n), Int/of_nat(m * n))",
            "Eq()((-1 - Int/of_nat(m)) + (-1 - Int/of_nat(n)), -1 - Int/of_nat(m + n + 1))",
            "Eq()((-1 - Int/of_nat(m)) * (-1 - Int/of_nat(n)), Int/of_nat((m + 1) * (n + 1)))",
            // The successors both widened naturals have come off a difference of them, which is no form until one side is nought.
            "Eq()(Int/of_nat(m + 1) - Int/of_nat(n + 1), Int/of_nat(m) - Int/of_nat(n))",
            "Eq()(Int/of_nat(m + 3) - +1, Int/of_nat(m + 2))",
        ],
        refused: &[
            // Units and noughts, which no step reads beside a variable.
            "Eq()(i + +0, i)",
            "Eq()(+0 + i, i)",
            "Eq()(i * +0, +0)",
            "Eq()(+0 * i, +0)",
            "Eq()(i * +1, i)",
            "Eq()(+1 * i, i)",
            "Eq()(i - +0, i)",
            // Commutativity, associativity and distribution.
            "Eq()(i + j, j + i)",
            "Eq()((i + j) + k, i + (j + k))",
            "Eq()(i * j, j * i)",
            "Eq()((i * j) * k, i * (j * k))",
            "Eq()(i * (j + k), i * j + i * k)",
            "Eq()((i + j) * k, i * k + j * k)",
            "Eq()(i * (j - k), i * j - i * k)",
            "Eq()(i == j, j == i)",
            "Eq()(i != j, j != i)",
            "Eq()(h(i + 1) + h(j + 1), h(j + 1) + h(i + 1))",
            // A difference as a group's: cancelled, and as the sum of a negation.
            "Eq()(i - i, +0)",
            "Eq()((i + j) - j, i)",
            "Eq()((i + j) - i, j)",
            "Eq()((i - j) + j, i)",
            "Eq()(i - (i + 1), -1)",
            "Eq()(i - j, i + j * -1)",
            // What an order keeps under a sum.
            "Eq()(i + 1 <= j + 1, i <= j)",
            // The control: a sum is not its summand.
            "Eq()(i + j, i)",
        ],
    },
    Carrier {
        // `-1 - i` takes each form of an integer to the other, and two rules say so of one whose form is not seen: a complement undoes a complement, and its sign test is the other answer where its operand's is decided. `/std/Int/view` rests on them.
        name: "Int, the complement",
        binders: "i: Int, j: Int, n: Nat",
        held: &[
            "Eq()(-1 - (-1 - i), i)",
            "Eq()(-1 - (-1 - Int/of_nat(n)), Int/of_nat(n))",
            "Eq()(-1 - (-1 - (i + j)), i + j)",
            "Eq()(+0 <= -1 - Int/of_nat(n), false)",
            "Eq()(+0 <= -1 - (-1 - Int/of_nat(n)), true)",
        ],
        refused: &[
            // The sign test at a variable, where its operand's is stuck: an arm on `+0 <= i` decides it (`a_complements_sign_test_is_decided_by_an_arm_on_its_operands`).
            "Eq()(+0 <= -1 - i, Bool/not(+0 <= i))",
            // Another integer than `-1` undoes itself by the ring, and another bound than nought is the order's.
            "Eq()(-2 - (-2 - i), i)",
            "Eq()(-1 - i, -1 * i - 1)",
            "Eq()(+1 <= -1 - i, i <= -2)",
            // The control: the two sign tests are never one.
            "Eq()(+0 <= -1 - i, +0 <= i)",
        ],
    },
    Carrier {
        // The bitwise operations of an integer are `Nat`'s over its two forms, a negative's by its two's complement, so at a variable every law of theirs is a lemma.
        name: "Int, bitwise",
        binders: "i: Int, j: Int, m: Nat, n: Nat",
        held: &[
            "Eq()(Int/and(Int/of_nat(m), Int/of_nat(n)), Int/of_nat(Nat/and(m, n)))",
            "Eq()(Int/and(-1 - Int/of_nat(m), -1 - Int/of_nat(n)), -1 - Int/of_nat(Nat/or(m, n)))",
            "Eq()(Int/or(Int/of_nat(m), Int/of_nat(n)), Int/of_nat(Nat/or(m, n)))",
            "Eq()(Int/or(-1 - Int/of_nat(m), -1 - Int/of_nat(n)), -1 - Int/of_nat(Nat/and(m, n)))",
            "Eq()(Int/xor(-1 - Int/of_nat(m), -1 - Int/of_nat(n)), Int/of_nat(Nat/xor(m, n)))",
            "Eq()(Int/xor(-1 - Int/of_nat(m), Int/of_nat(n)), -1 - Int/of_nat(Nat/xor(m, n)))",
            "Eq()(Int/shl(+0, n), +0)",
        ],
        refused: &[
            // Units and absorbers, `-1` having every bit set.
            "Eq()(Int/and(i, -1), i)",
            "Eq()(Int/and(-1, i), i)",
            "Eq()(Int/and(i, +0), +0)",
            "Eq()(Int/and(+0, i), +0)",
            "Eq()(Int/or(i, +0), i)",
            "Eq()(Int/or(+0, i), i)",
            "Eq()(Int/or(i, -1), -1)",
            "Eq()(Int/or(-1, i), -1)",
            "Eq()(Int/xor(i, +0), i)",
            "Eq()(Int/xor(+0, i), i)",
            "Eq()(Int/xor(i, -1), -1 - i)",
            // One operand twice, and two exchanged.
            "Eq()(Int/and(i, i), i)",
            "Eq()(Int/or(i, i), i)",
            "Eq()(Int/xor(i, i), +0)",
            "Eq()(Int/and(i, j), Int/and(j, i))",
            "Eq()(Int/or(i, j), Int/or(j, i))",
            "Eq()(Int/xor(i, j), Int/xor(j, i))",
            // A shift by no bits, a product by one.
            "Eq()(Int/shl(i, 0), i)",
        ],
    },
    Carrier {
        // Each is one case, whether the divisor fits the dividend, so a row is held where that test reduces as often as the row takes it, and everything else of the two is a lemma over Euclid's two facts, `/std/Nat/DivMod`'s.
        name: "Nat under / and %",
        binders: "x: Nat, y: Nat, d: Nat, p: Nat/NonZero(d), q: Nat/NonZero(d)",
        held: &[
            // A nought over a divisor seen to be more: no whole one, and nothing left.
            "Eq()(0 / (x + 1), 0)",
            "Eq()(0 % (x + 1), 0)",
            // A literal divisor a floor holds: one whole one more, and what is left without it, as often as the floor holds it.
            "Eq()((x + 5) / 3, (x + 2) / 3 + 1)",
            "Eq()((x + 5) % 3, (x + 2) % 3)",
            "Eq()((x + 8) / 3, (x + 2) / 3 + 2)",
            "Eq()(37 / 5 + 37 % 5, 9)",
            // A quotient and a remainder under two proofs of their divisor: one where their dividends and their divisors are, the proof each carries being of a proposition those two state.
            "Eq()(Nat/div(x, d, @p) + Nat/rem(x, d, @p), Nat/div(x, d, @q) + Nat/rem(x, d, @q))",
        ],
        refused: &[
            // Two summands exchanged, whatever proof of its divisor each carries.
            "Eq()(Nat/div(x, d, @p) + Nat/rem(x, d, @q), Nat/rem(x, d, @p) + Nat/div(x, d, @q))",
            // Lemmas, each over an open test: a dividend below its divisor, a symbolic divisor a floor or a multiple holds, a multiple divided, a nought, a divisor and a unit where nothing says which side of the test they are on, a nest of two quotients, and each half's bound.
            "Eq()(x / (x + y + 1), 0)",
            "Eq()(x % (x + y + 1), x)",
            "Eq()((x + 1) / (x + 1), 1)",
            "Eq()((x + 1) % (x + 1), 0)",
            "Eq()((2 * x + 3) / (x + 1), 1 / (x + 1) + 2)",
            "Eq()((2 * x + 3) % (x + 1), 1 % (x + 1))",
            "Eq()((x * 2) / 2, x)",
            "Eq()((x * 2) % 2, 0)",
            "Eq()((x * 2 + 1) % 2, 1)",
            "Eq()(Nat/div(0, d, @p), 0)",
            "Eq()(Nat/div(d, d, @p), 1)",
            "Eq()(x / 1, x)",
            "Eq()(x % 1, 0)",
            "Eq()(x / 2 / 2, x / 4)",
            "Eq()(Nat/rem(x, d, @p) < d, true)",
            "Eq()(Nat/div(x, d, @p) <= x, true)",
            // Euclid's identity, a lemma too, at a literal divisor and at a symbolic one.
            "Eq()((x / 10) * 10 + x % 10, x)",
            "Eq()(Nat/div(x, d, @p) * d + Nat/rem(x, d, @p), x)",
            // Controls, and none is a law: the multiple without its remainder, the wrong multiple of the quotient, a remainder of another dividend, and a step past the last the test gives (`x = 0`).
            "Eq()((x / 3) * 3, x)",
            "Eq()((x / 3) * 2 + x % 3, x)",
            "Eq()((x / 3) * 3 + y % 3, x)",
            "Eq()((x + 2) / 3, x / 3 + 1)",
        ],
    },
    Carrier {
        // `<=` and `==` compute on their two forms, zero and a successor, and `<` is `<=` of the successor: a literal both sides hold is taken off, and a side that is zero, or a literal beside a floor past it, decides. What the order says past that is a proof (`order`).
        name: "Nat comparisons",
        binders: "x: Nat, y: Nat",
        held: &[
            // Zero against any natural, and a successor against zero.
            "Eq()(0 <= x, true)",
            "Eq()(x < 0, false)",
            "Eq()(0 < x + 1, true)",
            "Eq()(x + 1 > 0, true)",
            "Eq()(0 < x + y + 1, true)",
            "Eq()(x + 1 <= 0, false)",
            "Eq()(x + 1 == 0, false)",
            // A successor on each side.
            "Eq()(x + 1 <= y + 1, x <= y)",
            "Eq()(x + 3 == y + 1, x + 2 == y)",
            // `<` as `<=` of its successor, whichever side a floor stands on.
            "Eq()(x < y, x + 1 <= y)",
            "Eq()(x <= y, x < y + 1)",
            "Eq()(x >= y, y < x + 1)",
            "Eq()(x <= 3, x < 4)",
            "Eq()((7 - x) <= y + 7, (7 - x) < y + 8)",
        ],
        refused: &[
            // Controls for the successor, and neither is a law: a floor of two is one step past it, and `x + 1 <= y` against `x <= y` differs at `x = y`.
            "Eq()(x + 2 <= y, x < y)",
            "Eq()(x + 1 <= y, x <= y)",
            // Laws no reading of a term gives, each a lemma over Euclid's facts: a natural's remainder below its divisor, literal and symbolic, and a quotient at most its dividend.
            "Eq()(x % 7 < 7, true)",
            "Eq()(x % (y + 1) <= y, true)",
            "Eq()(x / (y + 1) <= x, true)",
            // Laws of `Bool`'s over comparisons, `/std`'s to prove: a negation undone, and a comparison beside its dual or its negation, which computes the complementary truth value at every pair.
            "Eq()(Bool/not(Bool/not(x < y)), x < y)",
            "Eq()(x < y && y <= x, false)",
            "Eq()(x < y || y <= x, true)",
            "Eq()(x == y && x != y, false)",
            "Eq()(x == y || x != y, true)",
        ],
    },
    Carrier {
        name: "Nat bitwise and shifts",
        binders: "x: Nat, y: Nat, z: Nat, p: Nat/NonZero(Nat/pow(2, x))",
        held: &[
            // A left shift is the power of two at its count times its value, on the unbounded ℕ the type level folds and at run time alike, since the running program grows a shifted value into a boxed magnitude rather than truncating it. The power at a literal count is charged before it is built.
            "Eq()(Nat/shl(x, 0), x)",
            "Eq()(Nat/shl(x, 1), x + x)",
            "Eq()(Nat/shl(x, 3), 8 * x)",
            "Eq()(Nat/shl(x + 1, 2), 4 * x + 4)",
            "Eq()(Nat/shl(x, y), Nat/pow(2, y) * x)",
            "Eq()(Nat/shl(x, y + 1), (2 * Nat/pow(2, y)) * x)",
            // A right shift steps as its defining equation does and by nothing else: by no bits it is the value, and by a count with a successor it is one more than the shift of what is left once the power of two at the count is taken off, for each time that power is seen to fit — twice under a floor that holds two of it.
            "Eq()(Nat/shr(x, 0), x)",
            "Eq()(Nat/shr(37, 3), 4)",
            "Eq()(Nat/shr(x + 9, 2), Nat/shr(x + 1, 2) + 2)",
            // A bitwise operation steps as its defining equation does and by nothing else: at a first operand that is nought, at a second that is where the first is seen not to be, and between two seen not to be it is twice the operation of their halves and the bit their low bits make.
            "Eq()(Nat/and(0, x), 0)",
            "Eq()(Nat/or(0, x), x)",
            "Eq()(Nat/xor(0, x), x)",
            "Eq()(Nat/and(x + 1, 0), 0)",
            "Eq()(Nat/or(x + 1, 0), x + 1)",
            "Eq()(Nat/xor(x + 1, 0), x + 1)",
            "Eq()(Nat/and(12, 10), 8)",
            "Eq()(Nat/or(12, 10), 14)",
            "Eq()(Nat/xor(12, 10), 6)",
            "Eq()(Nat/and(x + 1, y + 1), 2 * Nat/and(Nat/shr(x + 1, 1), Nat/shr(y + 1, 1)) + (x + 1 - 2 * Nat/shr(x + 1, 1)) * (y + 1 - 2 * Nat/shr(y + 1, 1)))",
        ],
        refused: &[
            // A left shift is its product by a power, and what relates two of them is the ring's: a factor moved, distributed or taken in two, and a product in the count written out as a sum.
            "Eq()(Nat/shl(1, x + y + 1), 2 * Nat/shl(1, x + y))",
            "Eq()(Nat/shl(x, 3), x * 8)",
            "Eq()(Nat/shl(x + 1, 2), x * 4 + 4)",
            "Eq()(Nat/shl(x, 1) + Nat/shl(y, 1), 2 * (x + y))",
            "Eq()(Nat/shl(y, x + 1), 2 * Nat/shl(y, x))",
            "Eq()(Nat/shl(y, x + 3), 8 * Nat/shl(y, x))",
            "Eq()(Nat/shl(2, x), Nat/shl(1, x + 1))",
            "Eq()(Nat/shl(y + 1, x), Nat/shl(y, x) + Nat/shl(1, x))",
            "Eq()(Nat/shl(1, (x + 1) * (y + 2)), 4 * Nat/shl(1, x * y + 2 * x + y))",
            "Eq()(Nat/shl(Nat/shl(z, x), y), Nat/shl(Nat/shl(z, y), x))",
            // A candidate no stage moves: a value is at most itself shifted, a product by a factor that is at least one.
            "Eq()(x <= Nat/shl(x, y), true)",
            // The laws of a left shift its one equation does not give, each the power's: two counts summed (`Nat/pow/of_add`), in every place a sum stands, and a shift of a positive value positive (`Nat/pow/positive`).
            "Eq()(Nat/shl(1, x + y), Nat/shl(1, x) * Nat/shl(1, y))",
            "Eq()(Nat/shl(1, 2 * x), Nat/shl(1, x) * Nat/shl(1, x))",
            "Eq()(Nat/shl(Nat/shl(x, y), x), Nat/shl(x, y + x))",
            "Eq()(Nat/shl(1, x * (y + 1)), Nat/shl(1, x * y) * Nat/shl(1, x))",
            "Eq()(0 < Nat/shl(1, x), true)",
            "Eq()(Nat/shl(1, x) == 0, false)",
            "Eq()(0 < Nat/shl(x + 1, y), true)",
            "Eq()(1 <= Nat/shl(1, x) * Nat/shl(1, y), true)",
            // The controls, and neither is a law: a product in the count is no product of powers, `2¹` against `2 · 2` at `x = y = 1`; and a factor nothing is known of takes a product over a power to zero.
            "Eq()(Nat/shl(1, x * y), Nat/shl(1, x) * Nat/shl(1, y))",
            "Eq()(0 < x * Nat/shl(1, y), true)",
            // The controls beside the recombination, and none is a law: a remainder by another power (`y = 8`), another dividend (`x = 0, y = 16`), a shift one past the power its remainder is by (`x = 0, y = 1`), and a right shift's low bit, which a left shift does not restore (`x = 1`).
            "Eq()(16 * Nat/shr(y, 4) + y % 8, y)",
            "Eq()(16 * Nat/shr(y, 4) + x % 16, x)",
            "Eq()(Nat/pow(2, x) * Nat/shr(y, x + 1) + y % Nat/pow(2, x), y)",
            "Eq()(Nat/shl(Nat/shr(x, 1), 1), x)",
            // The controls beside the mask, and none is a law: a mask that is no power less one (`y = 1`), one of another width (`y = 8`), and a mask of another value (`x = 1, y = 0`).
            "Eq()(16 * Nat/shr(y, 4) + Nat/and(y, 14), y)",
            "Eq()(16 * Nat/shr(y, 4) + Nat/and(y, 7), y)",
            "Eq()(16 * Nat/shr(y, 4) + Nat/and(x, 15), y)",
            // The laws of a right shift no step of its equation takes, each a lemma of `/std/Nat/shr` or one `/std` has yet to prove: a shifted nought, a count taken in two steps, a multiple shifted back, the bound a shift keeps (`Nat/shr/at_most`), and the quotient a shift is (`Nat/shr/quotient`), alone and in Euclid's recombination.
            "Eq()(Nat/shr(0, x), 0)",
            "Eq()(Nat/shr(y, x + 1), Nat/shr(Nat/shr(y, x), 1))",
            "Eq()(Nat/shr(x * 4, 2), x)",
            "Eq()(Nat/shr(4 * x + 3, 2), x)",
            "Eq()(Nat/shr(x, y) <= x, true)",
            "Eq()(Nat/shr(x, 2), x / 4)",
            "Eq()(16 * Nat/shr(y, 4) + y % 16, y)",
            "Eq()(Nat/pow(2, x) * Nat/shr(y, x) + y % Nat/pow(2, x), y)",
            // The laws of the bitwise operations no step takes, each a lemma of its subject or one `/std` has yet to prove: a second operand that is nought under a first nothing is known of (`Nat/and/zero_r`), two operands swapped, one operand twice, the bounds an `and` keeps (`Nat/and/at_most_l`), and the remainder a mask is (`Nat/and/remainder`), alone, under a floor and in Euclid's recombination.
            "Eq()(Nat/and(x, 0), 0)",
            "Eq()(Nat/or(x, 0), x)",
            "Eq()(Nat/xor(x, 0), x)",
            "Eq()(Nat/and(x, y), Nat/and(y, x))",
            "Eq()(Nat/or(x, y), Nat/or(y, x))",
            "Eq()(Nat/xor(x, y), Nat/xor(y, x))",
            "Eq()(Nat/and(x, x), x)",
            "Eq()(Nat/or(x, x), x)",
            "Eq()(Nat/xor(x, x), 0)",
            "Eq()(Nat/and(x, y) <= x, true)",
            "Eq()(Nat/and(x, y) <= y, true)",
            "Eq()(Nat/and(x, 7) - y <= 7, true)",
            "Eq()(Nat/and(x, 15), x % 16)",
            "Eq()(Nat/and(4 * y + 3, 3), 3)",
            "Eq()(Nat/and(y + 17, 15), Nat/and(y + 1, 15))",
            "Eq()(16 * Nat/shr(y, 4) + Nat/and(y, 15), y)",
            "Eq()(16 * (y / 16) + Nat/and(y, 15), y)",
        ],
    },
    Carrier {
        // Every subject here is bounded below 256 where a `Byte` is built from a `Nat`, never a bare binder: the narrowing states that domain, so an unbounded subject would stop the row elaborating rather than move it between the halves.
        name: "Byte against Nat",
        binders: "b: Byte, q: Nat, x: Nat",
        held: &[
            // The transparency pair. `Byte/of_nat` states `nat < 256`, so the constructor is invertible and `Byte/to_nat` reduces back through it, and a byte is the byte of its own number under the bound it hands back, `Byte/below`.
            "Eq()(Byte/of_nat(Byte/to_nat(b), @Byte/below(b)), b)",
            "Eq()(Byte/to_nat(Byte/low(x)), x % 256)",
        ],
        refused: &[
            // The carrier's own bound, which no step of conversion answers: it is the proof `Byte/below` hands back, cited where it is read.
            "Eq()(Byte/to_nat(b) < 256, true)",
            "Eq()(Byte/to_nat(b) <= 255, true)",
            "Eq()(Byte/to_nat(b) + 1 <= 256, true)",
            "Eq()(Byte/to_nat(b) > 255, false)",
            "Eq()(256 >= Byte/to_nat(b) + 1, true)",
            "Eq()(Byte/to_nat(b) <= q + 255, true)",
            // And what follows from it by Euclid's lemma: a number below the divisor beside a multiple of it is the remainder, and the multiplier the quotient.
            "Eq()((256 * q + Byte/to_nat(b)) / 256, q)",
            "Eq()((256 * q + Byte/to_nat(b)) % 256, Byte/to_nat(b))",
            // The control for the carrier's bound, and not a law: one below it fails at the byte `255`.
            "Eq()(Byte/to_nat(b) < 255, true)",
        ],
    },
    Carrier {
        name: "Int, its order, shifts and division",
        binders: "i: Int, j: Int, n: Nat",
        held: &[
            // `<` as `<=` of its successor, as on `Nat`.
            "Eq()(i < j, i + 1 <= j)",
            // A left shift is the power of two at its count times its value, as on `Nat`, and below zero too.
            "Eq()(Int/shl(i, 1), 2 * i)",
            "Eq()(Int/shl(i, 3), 8 * i)",
            // A right shift by no bits is the value, whatever its sign.
            "Eq()(Int/shr(i, 0), i)",
        ],
        refused: &[
            // What relates two left shifts is the ring's, as on `Nat`: a factor moved or distributed, and a power's step taken out of its product.
            "Eq()(Int/shl(i, 3), i * 8)",
            "Eq()(Int/shl(i + j, 1), 2 * i + 2 * j)",
            "Eq()(Int/shl(i, n + 1), 2 * Int/shl(i, n))",
            // Laws of a quotient, a remainder and a right shift, each a lemma over the cases of a sign `i` does not show, and refused at `i := Int/of_nat(n)`, where `Nat` leaves it to its own lemma, as at `i`: Euclid's identity, a multiple beside what is below the divisor, a floor's whole divisors, a divisor of one, a nought shifted, and a count in two steps; and a mask as the remainder by the power past it.
            "Eq()((i / 3) * 3 + i % 3, i)",
            "Eq()(i % -3 + (i / -3) * -3, i)",
            "Eq()((2 * i + 1) / 2, i)",
            "Eq()((4 * i + 3) % 4, +3)",
            "Eq()((i + 5) / 2, (i + 1) / 2 + 2)",
            "Eq()(i / 1, i)",
            "Eq()(i / -1, +0 - i)",
            "Eq()(Int/shr(+2 * i + +1, 1), i)",
            "Eq()(Int/shr(+0, n), +0)",
            "Eq()(Int/shr(i, n + 1), Int/shr(Int/shr(i, n), 1))",
            "Eq()(Int/and(i, 3), i % 4)",
            "Eq()(Int/rem(i, 7) < 7, true)",
            // The control, and not a law: a remainder taken off its multiple, `-1` at `i = +1`.
            "Eq()(+2 * (i / +2) - i % +2, i)",
            // Laws of `Bool`'s over comparisons, as on `Nat`.
            "Eq()(i < j && j <= i, false)",
            "Eq()(i <= j || j < i, true)",
        ],
    },
    Carrier {
        name: "Int against Nat",
        binders: "m: Nat, n: Nat, i: Int, p: Int/NonNeg(Int/of_nat(n)), q: Int/NonNeg(i), r: Int/NonNeg(Int/of_nat(m) + Int/of_nat(n)), s: Int/NonNeg(+2 * ((Int/of_nat(m) + +1) * (Int/of_nat(n) + +1)))",
        held: &[
            // The transparency pair, as `Byte against Nat` states its own: `Int/to_nat` states `0 <= int`, so each conversion reduces back through the other, and a widened natural narrows back whatever proof it was handed.
            "Eq()(Int/to_nat(Int/of_nat(n), @p), n)",
            "Eq()(Int/of_nat(Int/to_nat(i, @q)), i)",
            // `Int/of_nat` goes through a sum, a product and a floor, a sum of widened naturals narrows back to its preimage, and comparing two widened naturals is comparing them, which is what makes a widened natural's floor the one `Nat` already has.
            "Eq()(Int/of_nat(m + n), Int/of_nat(m) + Int/of_nat(n))",
            "Eq()(Int/of_nat(m * n), Int/of_nat(m) * Int/of_nat(n))",
            "Eq()(Int/of_nat(m + 3), Int/of_nat(m) + 3)",
            "Eq()(Int/to_nat(Int/of_nat(m) + Int/of_nat(n), @r), m + n)",
            // And a literal over a product of two widened sums narrows to the natural the same product is, step for step.
            "Eq()(Int/to_nat(+2 * ((Int/of_nat(m) + +1) * (Int/of_nat(n) + +1)), @s), 2 * ((m + 1) * (n + 1)))",
            // And a stuck comparison of widened naturals is the `Nat` comparison of the same relation.
            "Eq()(Int/of_nat(m) < Int/of_nat(n), m < n)",
            "Eq()(Int/of_nat(m) == Int/of_nat(n), m == n)",
            // And across the `<`/`<=` seam, a literal beside a widened natural being a widened natural: `a + 1 <= b` is `a < b` over ℤ.
            "Eq()(Int/of_nat(m) + 1 <= Int/of_nat(n), m < n)",
            "Eq()(Int/of_nat(m) < Int/of_nat(n) + 1, m <= n)",
            // A left shift is `Nat`'s power of two widened times its value, at a count and at a sum of two alike, so the embedding goes through a shift.
            "Eq()(Int/shl(i, n), Int/of_nat(Nat/pow(2, n)) * i)",
            "Eq()(Int/shl(i, n + m), Int/of_nat(Nat/pow(2, n + m)) * i)",
            "Eq()(Int/of_nat(Nat/shl(m, n)), Int/shl(Int/of_nat(m), n))",
            "Eq()(Int/of_nat(Nat/shl(m, n + m)), Int/shl(Int/of_nat(m), n + m))",
            "Eq()(Int/shl(+1, n), Int/of_nat(Nat/shl(1, n)))",
            // A quotient, a remainder and a right shift are `Nat`'s at either form of what they are taken of and by.
            "Eq()(Int/of_nat(m) / Int/of_nat(n + 1), Int/of_nat(m / (n + 1)))",
            "Eq()(Int/rem(Int/of_nat(m), Int/of_nat(n + 1)), m % (n + 1))",
            "Eq()(Int/of_nat(m) / (-1 - Int/of_nat(n)), +0 - Int/of_nat(m / (n + 1)))",
            "Eq()(Int/rem(Int/of_nat(m), -1 - Int/of_nat(n)), m % (n + 1))",
            "Eq()((-1 - Int/of_nat(m)) / Int/of_nat(n + 1), -1 - Int/of_nat(m / (n + 1)))",
            "Eq()(Int/rem(-1 - Int/of_nat(m), Int/of_nat(n + 1)), n + 1 - (m % (n + 1) + 1))",
            "Eq()((-1 - Int/of_nat(m)) / (-1 - Int/of_nat(n)), Int/of_nat(m / (n + 1)) + 1)",
            "Eq()(Int/rem(-1 - Int/of_nat(m), -1 - Int/of_nat(n)), n + 1 - (m % (n + 1) + 1))",
            "Eq()(Int/shr(Int/of_nat(m), n), Int/of_nat(Nat/shr(m, n)))",
            "Eq()(Int/shr(-1 - Int/of_nat(m), n), -1 - Int/of_nat(Nat/shr(m, n)))",
            // So a step `Nat` takes is taken at `Int`, on a natural and below zero.
            "Eq()((Int/of_nat(m) + 5) / 3, Int/of_nat((m + 2) / 3) + 1)",
            "Eq()(Int/shr(Int/of_nat(m) + 9, 2), Int/of_nat(Nat/shr(m + 1, 2)) + 2)",
        ],
        refused: &[
            // The ring's: a product written out over its two sums, two factors exchanged, and what a number taken off nought comes to, which is no form until that number is seen to be more than nought.
            "Eq()(Int/to_nat(+2 * ((Int/of_nat(m) + +1) * (Int/of_nat(n) + +1)), @s), 2 * (m * n) + 2 * m + 2 * n + 2)",
            "Eq()(Int/shl(Int/shl(i, n), m), Int/shl(Int/shl(i, m), n))",
            "Eq()((+0 - Int/of_nat(m) - 5) / 3, -2 - Int/of_nat((m + 1) / 3))",
            // Controls, and none is a law: a widened natural against an integer that may be negative, truncated subtraction as though it were the group's, and a difference of widened naturals as though it were one.
            "Eq()(Int/of_nat(n) <= i, true)",
            "Eq()(Int/of_nat(m - n), Int/of_nat(m) - Int/of_nat(n))",
            "Eq()(Int/of_nat(m) - Int/of_nat(n) >= +0, true)",
            // The laws of a left shift its equation does not give, as on `Nat`: two counts summed, and a power of two positive.
            "Eq()(Int/shl(i, n + m), Int/shl(Int/shl(i, n), m))",
            "Eq()(Int/shl(+1, n + m), Int/shl(+1, n) * Int/shl(+1, m))",
            "Eq()(+0 < Int/shl(+1, n), true)",
        ],
    },
    Carrier {
        // A sum of widened naturals is at least zero, and so is one shifted. Apart from the rows above, whose binders hold proofs: a decision that comes to `true` is what each of those proves, and a goal offers what is in scope before it offers `Eq/refl()`.
        name: "Int against Nat, with no proof in scope",
        binders: "m: Nat, n: Nat, i: Int",
        held: &[
            "Eq()(Int/of_nat(n) >= +0, true)",
            "Eq()(Int/of_nat(m) + Int/of_nat(n) + 1 > +0, true)",
            "Eq()(+0 <= Int/shl(Int/of_nat(m), n), true)",
        ],
        refused: &["Eq()(+0 <= Int/shl(i, n), true)"],
    },
    Carrier {
        // `/std/Nat`'s `min` and `max` are definitions, each a `match` on `a <= b`: a row is held where that comparison reduces, and every law of the lattice is a lemma.
        name: "Nat min and max",
        binders: "x: Nat, y: Nat, z: Nat",
        held: &[
            // Two literals, and a nought beside any natural.
            "Eq()(Nat/min(3, 5), 3)",
            "Eq()(Nat/max(3, 5), 5)",
            "Eq()(Nat/min(0, x), 0)",
            "Eq()(Nat/max(0, x), x)",
        ],
        refused: &[
            // Lemmas, each by a split on the comparison its match is stuck on, or by `of_le` where that comparison is a fact of the order: an operand at most the other, a literal added to both operands, what each is at most or at least, absorption, commutation and association.
            "Eq()(Nat/min(x, x + 1), x)",
            "Eq()(Nat/max(x, x + 1), x + 1)",
            "Eq()(Nat/max(x + 3, x + 1), x + 3)",
            "Eq()(Nat/min(x + y + 1, y + x), x + y)",
            "Eq()(Nat/min(8 - z, 8), 8 - z)",
            "Eq()(Nat/min(Nat/min(x, x + 1), y), Nat/min(x, y))",
            "Eq()(Nat/max(x, x + y), x + y)",
            "Eq()(Nat/min(x - y, x), x - y)",
            "Eq()(Nat/max(Nat/max(7 - z, 7), y + 7), Nat/max(7 - z, Nat/max(7, y + 7)))",
            "Eq()(Nat/min(x + 1, y + 1), Nat/min(x, y) + 1)",
            "Eq()(Nat/max(x + 2, y + 3), Nat/max(x, y + 1) + 2)",
            "Eq()(Nat/min(Nat/min(x, y) + 1, z), Nat/min(x + 1, Nat/min(y + 1, z)))",
            "Eq()(Nat/min(x, y) <= x, true)",
            "Eq()(Nat/min(x, y) <= y, true)",
            "Eq()(x <= Nat/max(x, y), true)",
            "Eq()(y <= Nat/max(x, y), true)",
            "Eq()(Nat/min(x, y) <= Nat/max(x, y), true)",
            "Eq()(Nat/max(x, y) <= x + y, true)",
            "Eq()(z <= Nat/min(z + x, z + y), true)",
            "Eq()(Nat/min(x, Nat/max(x, y)), x)",
            "Eq()(Nat/max(x, Nat/min(x, y)), x)",
            "Eq()(Nat/min(x, y) + 1, Nat/min(y, x) + 1)",
            "Eq()(Nat/min(z, Nat/min(y, x)), Nat/min(Nat/min(x, z), y))",
            "Eq()(Nat/min(x, y) == Nat/min(y, x), true)",
            "Eq()(Nat/min(x, y) + Nat/max(x, y), x + y)",
            "Eq()((x - y) + y, Nat/max(x, y))",
            "Eq()(Nat/min(x + z, y + z), Nat/min(x, y) + z)",
            // Controls, and none is a law: each fails at `x = 1, y = 0`.
            "Eq()(Nat/min(x, y), x)",
            "Eq()(Nat/max(x, y) <= y, true)",
            "Eq()(Nat/min(x, y) + 1, Nat/min(x + 1, y))",
            "Eq()(Nat/min(x, y), Nat/max(x, y))",
        ],
    },
    Carrier {
        // As `Nat`'s, at either sign.
        name: "Int min and max",
        binders: "i: Int, j: Int, k: Int, n: Nat",
        held: &["Eq()(Int/min(-3, +2), -3)"],
        refused: &[
            // Lemmas: an operand at most the other, a literal on both operands of either sign, what each is at most or at least, absorption, a case split, and a negation, which turns one operation into the other.
            "Eq()(Int/min(i, i + 1), i)",
            "Eq()(Int/max(i, i - 1), i)",
            "Eq()(Int/max(i, i + Int/of_nat(n)), i + Int/of_nat(n))",
            "Eq()(Int/min(i + 1, j + 1), Int/min(i, j) + 1)",
            "Eq()(Int/max(i - 2, j + 3), Int/max(i, j + 5) - 2)",
            "Eq()(Int/min(i, -5), Int/min(i + 5, +0) - 5)",
            "Eq()(Int/min(i, j) <= i, true)",
            "Eq()(j <= Int/max(i, j), true)",
            "Eq()(Int/min(i, j) <= Int/max(i, j), true)",
            "Eq()(Int/min(i, Int/max(i, j)), i)",
            "Eq()(k <= Int/min(k + Int/of_nat(n), k), true)",
            "Eq()(Int/min(i, j) + Int/max(i, j), i + j)",
            "Eq()(+0 - Int/min(i, j), Int/max(+0 - i, +0 - j))",
            // The control: it fails at `i = +1, j = +0`.
            "Eq()(Int/min(i, j), i)",
        ],
    },
    Carrier {
        // `abs` steps on its operand's form, a natural's being that natural and `-1 - Int/of_nat(n)`'s one more than `n`. `sign` is `/std`'s definition, a match on `+0 <= a` and then on `a <= +0`, which steps where those comparisons reduce.
        name: "Int abs and sign",
        binders: "i: Int, j: Int, n: Nat, m: Nat",
        held: &[
            "Eq()(Int/abs(-3), 3)",
            "Eq()(Int/abs(Int/of_nat(n)), n)",
            "Eq()(Int/abs(-1 - Int/of_nat(n)), n + 1)",
            // Through a sum, a product and a floor of widened naturals, each a widened natural.
            "Eq()(Int/abs(Int/of_nat(n) + 1), n + 1)",
            "Eq()(Int/abs(Int/of_nat(n) + Int/of_nat(m)), n + m)",
            "Eq()(Int/abs(Int/of_nat(n) * Int/of_nat(m)), n * m)",
            "Eq()(Int/abs(Int/of_nat(Int/abs(i))), Int/abs(i))",
            "Eq()(Int/of_nat(Int/abs(Int/of_nat(n))), Int/of_nat(n))",
            "Eq()(Int/sign(-3), -1)",
            "Eq()(Int/sign(+0), +0)",
            "Eq()(Int/sign(Int/of_nat(n) + 1), +1)",
            "Eq()(Int/sign(-1 - Int/of_nat(n)), -1)",
        ],
        refused: &[
            // What a negation, a factor or a sum's two ends come to is a lemma over the two forms: `Int/abs(+0 - i)`, a literal factor or a power taken out, and an operand the ring respells.
            "Eq()(Int/abs(+0 - Int/of_nat(n) - 1), n + 1)",
            "Eq()(Int/sign(+0 - Int/of_nat(n) - 1), -1)",
            "Eq()(Int/abs(+0 - i), Int/abs(i))",
            "Eq()(Int/abs(+0 - Int/of_nat(n)), n)",
            "Eq()(Int/abs(i - j), Int/abs(j - i))",
            "Eq()(Int/abs(i - j) + 1, Int/abs(j - i) + 1)",
            "Eq()(Int/abs(8 * i), 8 * Int/abs(i))",
            "Eq()(Int/abs(-8 * i), 8 * Int/abs(i))",
            "Eq()(Int/abs(2 * i - 2 * j), 2 * Int/abs(i - j))",
            "Eq()(Int/abs(6 * i + 9), 3 * Int/abs(2 * i + 3))",
            "Eq()(Int/abs(Int/shl(i, n)), Nat/shl(Int/abs(i), n))",
            "Eq()(Int/abs(Int/of_nat(Nat/pow(3, n)) * i), Nat/pow(3, n) * Int/abs(i))",
            "Eq()(Int/abs(+0 - (i + 1) * (j + 1)), Int/abs((i + 1) * (j + 1)))",
            "Eq()(Int/abs(8 * ((i + 1) * (j + 1))), 8 * Int/abs((i + 1) * (j + 1)))",
            "Eq()(Int/abs(Int/shl((i + 1) * (j + 1), n)), Nat/shl(Int/abs((i + 1) * (j + 1)), n))",
            "Eq()(Int/abs((i + 1) * (j + 1)), Int/abs(i * j + i + j + 1))",
            // Lemmas, which no stage moves: a product reaches `abs` distributed and `sign`'s comparisons whole, so deciding these takes factoring it; the decomposition is a product of the two; a comparison of an `abs` with zero is a case split; and an operand that is non-negative by a fact of the order is one `of_non_neg` reads.
            "Eq()(Int/abs(i * j), Int/abs(i) * Int/abs(j))",
            "Eq()(Int/sign(i * j), Int/sign(i) * Int/sign(j))",
            "Eq()(Int/sign(i) * Int/of_nat(Int/abs(i)), i)",
            "Eq()(Int/abs(i) == 0, i == +0)",
            "Eq()(Int/of_nat(Int/abs(Int/of_nat(n) - Int/of_nat(n - m))), Int/of_nat(n) - Int/of_nat(n - m))",
            // Lemmas of `sign`: a negation or a factor moves the operand's order to zero, which no step of its matches reads through.
            "Eq()(Int/sign(+0 - i), +0 - Int/sign(i))",
            "Eq()(Int/sign(i - j), +0 - Int/sign(j - i))",
            "Eq()(Int/sign(8 * i), Int/sign(i))",
            "Eq()(Int/sign(-8 * i), +0 - Int/sign(i))",
            "Eq()(Int/sign(Int/shl(i, n)), Int/sign(i))",
            "Eq()(Int/sign(Int/of_nat(Nat/pow(3, n)) * i), Int/sign(i))",
            "Eq()(Int/sign(+0 - (i + 1) * (j + 1)), +0 - Int/sign((i + 1) * (j + 1)))",
            // Nor is a power seen positive, which is a lemma, so its sign is the match it is.
            "Eq()(Int/sign(Int/of_nat(Nat/shl(1, n))), +1)",
            "Eq()(Int/sign(Int/shl(+1, n)), +1)",
            // And a sign of a sign: the outer match asks its comparison of the inner one, a match stuck on its own.
            "Eq()(Int/sign(Int/sign(i)), Int/sign(i))",
            // A power of a symbolic base does not leave as one of a literal base does: at a literal exponent it is so many plain factors, which stay inside, so a rule that took it out would fail there.
            "Eq()(Int/abs(Int/of_nat(Nat/pow(m, n)) * i), Nat/pow(m, n) * Int/abs(i))",
            // Nor does it leave a sign: a symbolic base may be zero, which takes the sign to zero at `m = 0, n = 1, i = +1`.
            "Eq()(Int/sign(Int/of_nat(Nat/pow(m, n)) * i), Int/sign(i))",
            // Controls, and none is a law: the first fails at `i = +1, j = -1`, the second at `i = +1, j = +1`, and the third at `i = -1`.
            "Eq()(Int/abs(i + j), Int/abs(i) + Int/abs(j))",
            "Eq()(Int/sign(i + j), Int/sign(i) + Int/sign(j))",
            "Eq()(Int/of_nat(Int/abs(i)), i)",
        ],
    },
    Carrier {
        // `pow` is the recursion on its exponent, and nothing past its two steps is read of it.
        name: "Nat powers",
        binders: "x: Nat, y: Nat, z: Nat",
        held: &[
            "Eq()(Nat/pow(x, 0), 1)",
            "Eq()(Nat/pow(x, 1), x * 1)",
            "Eq()(Nat/pow(x, 3), x * (x * (x * 1)))",
            "Eq()(Nat/pow(2, y + 3), 2 * (2 * (2 * Nat/pow(2, y))))",
            "Eq()(Nat/pow(2, 10), 1024)",
            "Eq()(Nat/pow(0, 3), 0)",
            "Eq()(Nat/pow(0, 0), 1)",
            "Eq()(Nat/pow(1, 5), 1)",
            // The step at a successor: one factor for each the floor of the exponent holds, over the power to what is under it, and at a base of nought, where the factor answers the product whatever is under the floor.
            "Eq()(Nat/pow(x, y + 1), x * Nat/pow(x, y))",
            "Eq()(Nat/pow(x, y + z + 1), x * Nat/pow(x, y + z))",
            "Eq()(Nat/pow(0, y + 1), 0)",
            "Eq()(Nat/pow(1, y + 1), Nat/pow(1, y))",
            "Eq()(Nat/shl(x, y), Nat/pow(2, y) * x)",
            // A base is compared by conversion: two spellings of one base that compute to one are one power.
            "Eq()(Nat/pow((x + 1) * (z + 1), y + 1), (x + 1) * (z + 1) * Nat/pow((x + 1) * (z + 1), y))",
        ],
        refused: &[
            // The ring's, under a power's own steps: the one its recursion ends on, which a product by it keeps, a factor moved or a product written out, and a base respelled.
            "Eq()(Nat/pow(x, 1), x)",
            "Eq()(Nat/pow(x, 2), x * x)",
            "Eq()(Nat/pow(x, 3), x * x * x)",
            "Eq()(Nat/pow(2 * x, 2), 4 * x * x)",
            "Eq()(Nat/pow(x + 1, 2), x * x + 2 * x + 1)",
            "Eq()(Nat/pow(2, y + 3), 8 * Nat/pow(2, y))",
            "Eq()(Nat/pow(x, (y + 1) * (z + 1)), x * Nat/pow(x, y * z + y + z))",
            "Eq()(Nat/shl(1, y), Nat/pow(2, y))",
            "Eq()(Nat/pow(x + z, y), Nat/pow(z + x, y))",
            "Eq()(Nat/pow((x + 1) * (z + 1), y), Nat/pow(x * z + x + z + 1, y))",
            // The laws of a power no step takes, each a lemma of `/std/Nat/pow` by induction on an exponent: a power of a sum (`of_add`), in every place a sum stands, a power of one (`one`) and a power of a positive base being positive (`positive`).
            "Eq()(Nat/pow(x, y + z), Nat/pow(x, y) * Nat/pow(x, z))",
            "Eq()(Nat/pow(x, 2 * y), Nat/pow(x, y) * Nat/pow(x, y))",
            "Eq()(Nat/pow(x, y * (z + 1)), Nat/pow(x, y * z) * Nat/pow(x, y))",
            "Eq()(Nat/pow(1, y), 1)",
            "Eq()(0 < Nat/pow(2, y), true)",
            "Eq()(0 < Nat/pow(x + 1, y), true)",
            // Lemmas, which no stage moves: a power of a power beside `pow(x, 2) = x * x` gives a power of a product, which at two literals factors a base, and no finite set of identities is complete for exponentiation. The last compares two powers of one base, a product by a factor that is at least one.
            "Eq()(Nat/pow(Nat/pow(x, y), z), Nat/pow(x, y * z))",
            "Eq()(Nat/pow(x * y, z), Nat/pow(x, z) * Nat/pow(y, z))",
            "Eq()(Nat/pow(6, y), Nat/pow(2, y) * Nat/pow(3, y))",
            "Eq()(Nat/pow(4, y), Nat/pow(2, 2 * y))",
            "Eq()(Nat/pow(2, y) <= Nat/pow(2, y + z), true)",
            // Controls, and none is a law: `2³` is not `3²`; a square of a sum has its cross term; a sum in the exponent is no sum of powers; and `0¹` is zero.
            "Eq()(Nat/pow(x, y), Nat/pow(y, x))",
            "Eq()(Nat/pow(x + y, 2), x * x + y * y)",
            "Eq()(Nat/pow(x, y + z), Nat/pow(x, y) + Nat/pow(x, z))",
            "Eq()(0 < Nat/pow(x, y), true)",
            // A base of zero answers zero only over an exponent above zero: `0⁰` is one.
            "Eq()(Nat/pow(0, y), 0)",
        ],
    },
    Carrier {
        // What `Int` shares with `Nat`, and what it does not: `Int` divides as Euclid does, its remainder a natural, and shifts right arithmetically.
        name: "Int, the families it shares with Nat",
        binders: "i: Int, j: Int, k: Int, n: Nat, p: Int/NonZero(j)",
        held: &[
            // A remainder is a natural, so it is at least nought as any is.
            "Eq()(+0 <= i % 3, true)",
        ],
        refused: &[
            // Laws of a division that read no sign, each a lemma over the cases all the same: by one and by `-1`, of nought, of the divisor itself, and of an exact multiple, whatever the signs of the coefficient and the divisor.
            "Eq()(i % +1, +0)",
            "Eq()(i % -1, +0)",
            "Eq()(Int/div(+0, j, @p), +0)",
            "Eq()(Int/rem(+0, j, @p), 0)",
            "Eq()(Int/div(j, j, @p), +1)",
            "Eq()(Int/rem(j, j, @p), 0)",
            "Eq()((i * 2) / 2, i)",
            "Eq()((i * 2) % 2, +0)",
            "Eq()((i * -6) / 2, i * -3)",
            "Eq()((i * 2) / -2, +0 - i)",
            "Eq()((i * 4 + k * 6 + 8) / 2, i * 2 + k * 3 + 4)",
            "Eq()((i * 4 + k * 6 + 8) % -2, +0)",
            // What `/std/Int/DivMod/of` states of a remainder, and what follows from it: below its divisor's magnitude, an odd number's `1`, and a floor's whole divisors counted at either sign of the divisor.
            "Eq()(i % 3 < +3, true)",
            "Eq()(i % -3 < +3, true)",
            "Eq()((i * 2 + 1) % 2, +1)",
            "Eq()((i + 2) / 2, 1 + i / 2)",
            "Eq()((i + 5) / -2, (i + 1) / -2 - 2)",
            // A right shift and a mask as the quotient and the remainder by a power of two: the split, the floor, and a value put together from the two in each spelling of either half.
            "Eq()(Int/shr(4 * i + 3, 2), i)",
            "Eq()(Int/shr(i + 9, 2), Int/shr(i + 1, 2) + 2)",
            "Eq()(Int/and(4 * i + 3, 3), +3)",
            "Eq()(16 * Int/shr(i, 4) + Int/and(i, 15), i)",
            "Eq()(Int/and(15, i) + 16 * (i / 16), i)",
            "Eq()(4 * Int/shr(i, 2) + i % 4, i)",
            "Eq()(8 * Int/shr(i / 4, 1) + i % 8, i)",
            // Controls, each a law of `Nat` and none of `Int`, failing at an operand below zero, where nothing dominates: a difference, a bitwise `and`, an arithmetic shift and a quotient each pass their operand (`k = -1`; `i = -2, k = +1`; `i = -3, n = 1`; `i = -3`).
            "Eq()(i - k <= i, true)",
            "Eq()(Int/and(i, k) <= i, true)",
            "Eq()(Int/shr(i, n) <= i, true)",
            "Eq()(i / 2 <= i, true)",
            // The controls beside the recombination, and neither is a law: a mask of another width (`i = 8`), and a shift of another value (`i = 1, j = 16`).
            "Eq()(16 * Int/shr(i, 4) + Int/and(i, 7), i)",
            "Eq()(16 * Int/shr(j, 4) + Int/and(i, 15), i)",
            // And the complement is not the negation: `not(i)` is `-1 - i`.
            "Eq()(Int/xor(i, -1), +0 - i)",
        ],
    },
    Carrier {
        // A widened natural divides at `Int` as it does at `Nat`, Euclid's division of a dividend that is no negative number being the natural's: the remainder at either sign of the divisor, the quotient at a positive one, by a literal and by a widened natural, over a widened sum, and inside a sum.
        name: "Int's division of a widened natural",
        binders: "i: Int, n: Nat, k: Nat, m: Nat, q: Holds(0 < m)",
        held: &[
            "Eq()(Int/of_nat(n) % +3, Int/of_nat(n % 3))",
            "Eq()(Int/of_nat(n) % -3, Int/of_nat(n % 3))",
            "Eq()(Int/of_nat(n) / +3, Int/of_nat(n / 3))",
            "Eq()(Int/of_nat(n + 1) % +3, Int/of_nat((n + 1) % 3))",
            "Eq()(Int/of_nat(n) % Int/of_nat(m), Int/of_nat(n % m))",
            "Eq()(Int/of_nat(n) / Int/of_nat(m), Int/of_nat(n / m))",
            "Eq()(i + Int/of_nat(n) / +3, i + Int/of_nat(n / 3))",
        ],
        refused: &[
            // Controls, and none is a law: another divisor (`n = 3`); a quotient by a negative divisor, the natural's negated (`n = 3`); another dividend (`n = 3, k = 0`); and a dividend that is no image of a natural, whose remainder is `2` where the natural's is `0` (`n = 0`).
            "Eq()(Int/of_nat(n) % +3, Int/of_nat(n % 4))",
            "Eq()(Int/of_nat(n) / -3, Int/of_nat(n / 3))",
            "Eq()(Int/of_nat(n) / +3, Int/of_nat(k / 3))",
            "Eq()((Int/of_nat(n) - 1) % +3, Int/of_nat((n - 1) % 3))",
        ],
    },
    Carrier {
        name: "Bool",
        binders: "b: Bool, c: Bool, d: Bool, x: Nat, y: Nat, p: (Nat) -> Bool",
        // `==` and `Bool/not` are each a match on their first operand, so two of them are one where the arms are: `true != b` steps to `Bool/not(b)`, and `b == false` answers in each arm what `Bool/not(b)` does.
        held: &[
            "Eq()(true != b, Bool/not(b))",
            "Eq()(b == false, Bool/not(b))",
        ],
        refused: &[
            // Each connective is a match on its first operand and steps as its definition does, so every law past that is `/std`'s to prove and neither conversion holds it: a leaf beside its own spelling, a disequality against a literal on the right, a negation undone, commuted, reassociated and repeated leaves, the laws that relate one connective to another, and a comparison beside its dual negated.
            "Eq()(p(x + 1) && p(y + 1), p(y + 1) && p(x + 1))",
            "Eq()(b != true, Bool/not(b))",
            "Eq()(Bool/not(Bool/not(b)), b)",
            "Eq()((b && c) && b, c && b)",
            "Eq()(Bool/not(b && c), Bool/not(b) || Bool/not(c))",
            "Eq()(Bool/not(b || c), Bool/not(b) && Bool/not(c))",
            "Eq()(b || (b && c), b)",
            "Eq()(b && (b || c), b)",
            "Eq()(b, b || (b && c))",
            "Eq()(Bool/xor(b, c), (b || c) && Bool/not(b && c))",
            "Eq()((b && c) || Bool/not(b) || Bool/not(c), true)",
            "Eq()(Bool/not(x < y && c), y <= x || Bool/not(c))",
            // Controls, and none is a law: each pair differs at an assignment, the last by reading a comparison and its dual at one polarity.
            "Eq()(b || c, b)",
            "Eq()(b && c, b || c)",
            "Eq()(x < y && c, y <= x && c)",
        ],
    },
    Carrier {
        name: "Bool, comparisons by what they state",
        binders: "x: Nat, y: Nat, n: Nat, m: Nat, i: Int, j: Int, c: Bool, d: Bool",
        // Two comparisons that state one proposition are one value of `Bool`, so a connective over one is the connective over the other.
        held: &["Eq()((x < y) && (y < x + 1), (x < y) && (y <= x))"],
        refused: &[
            // A law of `Bool`'s over comparisons is `/std`'s to prove as it is over variables: absorption across the `<`/`<=` seam, a contradiction and a tautology across it, an equality either way round, a sum of naturals against zero, a comparison of widened naturals, and commuted leaves.
            "Eq()((x < y) || ((x + 1 <= y) && c), x < y)",
            "Eq()((i < j) || ((i + 1 <= j) && c), i < j)",
            "Eq()((x < y) && (y < x + 1), false)",
            "Eq()((x < y) || (y < x + 1), true)",
            "Eq()((i < j) && (j < i + 1), false)",
            "Eq()((i == j) && (j != i), false)",
            "Eq()((x == y) || (y != x), true)",
            "Eq()((n == 0) || (0 < n), true)",
            "Eq()((n != 0) && Bool/not(0 < n), false)",
            "Eq()((m < n) && (Int/of_nat(n) <= Int/of_nat(m)), false)",
            "Eq()(Bool/xor(x < y, x + 1 <= y), false)",
            "Eq()((x + 1 <= y) && c && d, d && c && (x < y))",
            // Controls: a comparison beside its dual read at one polarity, and a comparison beside one that states no negation of it, `y < x + 2` holding with `x < y` at `y = x + 1`.
            "Eq()((x < y) && c, (y <= x) && c)",
            "Eq()((x < y) && (y < x + 2), false)",
        ],
    },
    Carrier {
        name: "List, the free monoid",
        binders: "xs: List(Nat), ys: List(Nat), zs: List(Nat), a: Nat, f: (Nat) -> Nat, s: Nat, l: Nat, ok: Holds(s + l <= List/length(xs)), at: Holds(s < List/length(xs)), mapped: Holds(s < List/length(List/map(xs, f))), z: Nat, g: (Nat, Nat) -> Nat, h: (Nat) -> Nat",
        held: &[
            // A concatenation computes on its first operand: the empty list before a list is the list, and a concatenation standing last is read as its operands in turn, `xs ++ (ys ++ zs)` being what three operands in a row are.
            "Eq()([..[], ..xs], xs)",
            "Eq()([..xs, ..[..ys, ..zs]], [..xs, ..ys, ..zs])",
            // Each operation's own equations at a list that opens: the empty list and a cons.
            "Eq()(List/length([a, ..xs]), List/length(xs) + 1)",
            "Eq()(List/length([1, 2, ..xs]), List/length(xs) + 2)",
            "Eq()(List/map(@Nat, @Nat, [], f), [])",
            "Eq()(List/map([a, ..xs], f), [f(a), ..List/map(xs, f)])",
            "Eq()(List/slice(xs, 0, 0), [])",
            "Eq()(List/get([a, ..xs], 0), a)",
            // A left fold reduces over the shape: the empty run is the seed, and a cons steps once and folds the tail from there.
            "Eq()(List/fold(@Nat, @Nat, [], z, g), z)",
            "Eq()(List/fold([a], z, g), g(a, z))",
            "Eq()(List/fold([a, ..xs], z, g), List/fold(xs, g(a, z), g))",
        ],
        refused: &[
            // The monoid's laws past an operand that stands, each true and each `/std`'s by induction on that operand, `List/concat/assoc` and `List/concat/empty_r`: a step reads the first operand's generators and no more, and a symbolic one shows none.
            "Eq()([..[..xs, ..ys], ..zs], [..xs, ..ys, ..zs])",
            "Eq()([..xs, ..[]], xs)",
            // What an operation is of a list that stands, each `/std`'s by induction on the list: `List/map/identity`, `List/map/length`, `List/map/at`, `List/map/concat`, `List/slice/whole`, `List/slice/length` and `List/fold/concat`, the last at a one-element operand too.
            "Eq()(List/map(xs, (v) => v), xs)",
            "Eq()(List/length(List/map(xs, f)), List/length(xs))",
            "Eq()(List/get(@Nat, List/map(xs, f), s, @mapped), f(List/get(@Nat, xs, s, @at)))",
            "Eq()(List/map([..xs, ..ys], f), [..List/map(xs, f), ..List/map(ys, f)])",
            "Eq()(List/slice(xs, 0, List/length(xs)), xs)",
            "Eq()(List/length(List/slice(@Nat, xs, s, l, @ok)), l)",
            "Eq()(List/fold([..xs, ..ys], z, g), List/fold(ys, List/fold(xs, z, g), g))",
            "Eq()(List/fold([..xs, a], z, g), g(a, List/fold(xs, z, g)))",
            // Function extensionality, and not one to take: a function that is the identity only pointwise has a stuck match for a body, which reduces to no binder, and nothing short of induction on every element says otherwise.
            "Eq()(List/map(xs, (v) => match v | 0 => 0 | k + 1 => k + 1 end), xs)",
            // Fusion: a map of a map is one map by the composite, a law of the functor and not of the monoid, which no consumer has asked `/std` for.
            "Eq()(List/map(List/map(xs, f), h), List/map(xs, (v) => h(f(v))))",
            // Fusion's other half: a fold over a map is one fold whose step applies the function first, as little asked for.
            "Eq()(List/fold(List/map(xs, f), z, g), List/fold(xs, z, (v, acc) => g(f(v), acc)))",
        ],
    },
    Carrier {
        name: "Bytes, the free monoid",
        binders: "bs: Bytes, cs: Bytes, ds: Bytes, h: Byte, k: Byte, s: Nat, l: Nat, ok: Holds(s + l <= Bytes/length(bs))",
        held: &[
            // The `List` rows, over `Bytes`: a concatenation computes on its first operand, and each operation at a run that opens with a byte.
            "Eq()(0x[..0x[], ..bs], bs)",
            "Eq()(0x[..bs, ..0x[..cs, ..ds]], 0x[..bs, ..cs, ..ds])",
            "Eq()(Bytes/length(0x[k, ..bs]), Bytes/length(bs) + 1)",
            "Eq()(Bytes/length(0x[1, 2, ..bs]), Bytes/length(bs) + 2)",
            "Eq()(Bytes/slice(bs, 0, 0), 0x[])",
            "Eq()(Bytes/get(0x[k, ..bs], 0), k)",
            // Equality is read from the two fronts: two runs that each open with a byte are equal exactly when the bytes and the rest are, which is what lets `Bytes`'s proof of `Eql/Lawful`'s law take an equality apart a byte at a time, and a literal byte two runs share is read past.
            "Eq()(0x[1, ..bs] == 0x[1, ..cs], bs == cs)",
            "Eq()(0x[h, ..bs] == 0x[k, ..cs], h == k && bs == cs)",
            "Eq()(0x[2, 3, ..bs] == 0x[k, ..cs], 2 == Byte/to_nat(k) && 0x[3, ..bs] == cs)",
            // A fill of a successor count is its generator consed onto the shorter fill, which is how two fills meet without either being unrolled, and a positive fill is not the empty run.
            "Eq()(Bytes/replicate(l + 1, k), 0x[k, ..Bytes/replicate(l, k)])",
            "Eq()(Bytes/replicate(l + 1, k) == 0x[], false)",
            // The same equation at a literal count of a byte that is none: a fill of one is its byte, a fill of two that byte twice, and a fill of nought the empty run, which is no part of the run it stands before.
            "Eq()(Bytes/replicate(1, k), 0x[k])",
            "Eq()(Bytes/replicate(2, k), 0x[k, k])",
            "Eq()(Bytes/replicate(0, k), 0x[])",
            "Eq()(0x[..Bytes/replicate(0, k), ..bs], bs)",
        ],
        refused: &[
            // The monoid's laws past an operand that stands, `/std`'s `Bytes/concat/assoc` and `Bytes/concat/empty_r`, and what an operation is of a run that stands, `Bytes/slice/whole`, `Bytes/slice/length`, `Bytes/replicate/length` and `Bytes/eql/refl`: each true, and each by induction on the run or the count.
            "Eq()(0x[..0x[..bs, ..cs], ..ds], 0x[..bs, ..cs, ..ds])",
            "Eq()(0x[..bs, ..0x[]], bs)",
            "Eq()(Bytes/slice(bs, 0, Bytes/length(bs)), bs)",
            "Eq()(Bytes/length(Bytes/slice(bs, s, l, @ok)), l)",
            "Eq()(Bytes/length(Bytes/replicate(l, k)), l)",
            "Eq()(Bytes/eql(bs, bs), true)",
            // A byte after a run that stands: the value is empty nowhere and is no run it extends, each true by cases of the run, and an equality reads two fronts, of which a run that stands shows none.
            "Eq()(0x[..bs, k] == 0x[], false)",
            "Eq()(0x[..bs, k] == bs, false)",
            // Controls, and neither is a law: a count carrying no floor may be zero, where the fill is empty. The first is the peel's side of that line and the second the equality fold's.
            "Eq()(Bytes/replicate(l, k), 0x[k, ..Bytes/replicate(l - 1, k)])",
            "Eq()(Bytes/replicate(l, k) == 0x[], false)",
            // Controls, and neither is a law: two runs that open with two bytes are not equal for their tails alone, and a run that shows no byte may be the cons it is compared with.
            "Eq()(0x[h, ..bs] == 0x[k, ..cs], bs == cs)",
            "Eq()(bs == 0x[k, ..cs], false)",
            // A fill of a successor count ends in its generator as surely as it begins with one, a law by induction on the count that no consumer has asked `/std` for.
            "Eq()(Bytes/replicate(l + 1, k), 0x[..Bytes/replicate(l, k), k])",
        ],
    },
    Carrier {
        name: "List, through a concatenation",
        binders: "xs: List(Nat), ys: List(Nat), i: Nat, s: Nat, l: Nat, joined: Holds(i < List/length([..xs, ..ys])), left: Holds(i < List/length(xs)), right: Holds(i < List/length(ys)), spans: Holds(s + l <= List/length([..xs, ..ys])), inside: Holds(s + l <= List/length(xs))",
        held: &[],
        refused: &[
            // A position inside the first operand of a concatenation is that operand's position, `/std`'s `List/get/left`, and so is a window inside it: each true by induction on the operand, which a read past a list that stands takes no step into.
            "Eq()(List/get(@Nat, [..xs, ..ys], i, @joined), List/get(@Nat, xs, i, @left))",
            "Eq()(List/slice(@Nat, [..xs, ..ys], s, l, @spans), List/slice(@Nat, xs, s, l, @inside))",
            // Control, and no law: the other operand at the same offset, which begins at `len(xs)` rather than at `0`.
            "Eq()(List/get(@Nat, [..xs, ..ys], i, @joined), List/get(@Nat, ys, i, @right))",
        ],
    },
    Carrier {
        name: "Bytes, through a concatenation",
        binders: "bs: Bytes, cs: Bytes, i: Nat, s: Nat, l: Nat, joined: Holds(i < Bytes/length(0x[..bs, ..cs])), left: Holds(i < Bytes/length(bs)), right: Holds(i < Bytes/length(cs)), spans: Holds(s + l <= Bytes/length(0x[..bs, ..cs])), inside: Holds(s + l <= Bytes/length(bs))",
        held: &[],
        refused: &[
            // The `List` rows, over `Bytes`.
            "Eq()(Bytes/get(0x[..bs, ..cs], i, @joined), Bytes/get(bs, i, @left))",
            "Eq()(Bytes/slice(0x[..bs, ..cs], s, l, @spans), Bytes/slice(bs, s, l, @inside))",
            // The `List` control, over `Bytes`.
            "Eq()(Bytes/get(0x[..bs, ..cs], i, @joined), Bytes/get(cs, i, @right))",
        ],
    },
    Carrier {
        name: "Flt against Bytes",
        binders: "f: Flt",
        held: &[
            // Decoding what `to_le_bytes` wrote is the float it was given. The decoding owes an eight-byte bound, discharged by the length the second row states; the law table's rows state each direction under a bound handed in.
            "Eq()(Flt/of_le_bytes(Flt/to_le_bytes(f)), f)",
            "Eq()(Bytes/length(Flt/to_le_bytes(f)), 8)",
        ],
        refused: &[],
    },
    Carrier {
        name: "Flt, what its model fixes",
        binders: "a: Flt, b: Flt, c: Flt",
        held: &[],
        // Each is true of every bit pattern under the model, NaNs included, and is no step of either checker: the model computes over patterns and states no equation a proof could start from, so conversion holds of an operation what it computes and what a congruence gives, and none of these is stated anywhere.
        refused: &[
            // A sum, a product, `min`, `max` and IEEE's equality stand with their operands in either order: the NaN rule reads no operand's position.
            "Eq()(a + b, b + a)",
            "Eq()(a * b, b * a)",
            "Eq()(Flt/min(a, b), Flt/min(b, a))",
            "Eq()(Flt/max(a, b), Flt/max(b, a))",
            "Eq()(a == b, b == a)",
            // `min` and `max` are associative on every pattern, the greatest quieted NaN being the one either association meets.
            "Eq()(Flt/min(Flt/min(a, b), c), Flt/min(a, Flt/min(b, c)))",
            "Eq()(Flt/max(Flt/max(a, b), c), Flt/max(a, Flt/max(b, c)))",
            // The model defines a difference as the sum with its subtrahend negated.
            "Eq()(a - b, a + Flt/neg(b))",
            "Eq()(a - Flt/neg(b), a + b)",
            // Each rounding to a whole number leaves a whole number as it is.
            "Eq()(Flt/floor(Flt/ceil(a)), Flt/ceil(a))",
            "Eq()(Flt/nearest(Flt/trunc(a)), Flt/trunc(a))",
            // The sign operations move one bit and read no other, so a composition of them is a magnitude under a sign bit that is clear, set, another value's, or that flipped.
            "Eq()(Flt/neg(Flt/neg(a)), a)",
            "Eq()(Flt/abs(Flt/abs(a)), Flt/abs(a))",
            "Eq()(Flt/abs(Flt/neg(a)), Flt/abs(a))",
            "Eq()(Flt/copysign(Flt/copysign(a, b), c), Flt/copysign(a, c))",
            "Eq()(Flt/neg(Flt/copysign(a, b)), Flt/copysign(a, Flt/neg(b)))",
            "Eq()(Flt/abs(Flt/copysign(a, b)), Flt/abs(a))",
            "Eq()(Flt/copysign(a, a), a)",
            "Eq()(Flt/copysign(a, Flt/abs(b)), Flt/abs(a))",
            "Eq()(Flt/copysign(a, 1.0), Flt/abs(a))",
            "Eq()(Flt/copysign(-2.0, b), Flt/copysign(2.0, b))",
            "Eq()(Flt/copysign(a, -0.0), Flt/neg(Flt/abs(a)))",
        ],
    },
    Carrier {
        name: "Flt, controls",
        binders: "a: Flt, b: Flt, c: Flt",
        held: &[],
        // Controls, none a law, each beside its counterexample: a rule that took one would be unsound.
        refused: &[
            // Rounding.
            "Eq()((a + b) + c, a + (b + c))",
            "Eq()((a * b) * c, a * (b * c))",
            "Eq()(a * (b + c), a * b + a * c)",
            // `-0.0 + 0.0` is `+0.0`.
            "Eq()(a + 0.0, a)",
            // A signaling NaN is quieted.
            "Eq()(a * 1.0, a)",
            // An infinity or a NaN.
            "Eq()(a - a, 0.0)",
            // An infinity, a NaN, or a negative `a`'s sign.
            "Eq()(a * 0.0, 0.0)",
            // A NaN, which no order relates to itself.
            "Eq()(Flt/eql(a, a), true)",
            "Eq()(Flt/le(a, a), true)",
            // A NaN on either side.
            "Eq()(Flt/lt(a, b), Bool/not(Flt/ge(a, b)))",
            // A signaling NaN is quieted, so `min` is not idempotent.
            "Eq()(Flt/min(a, a), a)",
            // Two roundings to a whole number are two operations, apart at every number that is not whole.
            "Eq()(Flt/floor(a), Flt/ceil(a))",
            // A sign operation is not the identity, and `copysign` reads its sign from its second operand alone.
            "Eq()(Flt/neg(a), a)",
            "Eq()(Flt/abs(Flt/neg(a)), a)",
            "Eq()(Flt/copysign(a, b), Flt/copysign(b, a))",
            // A sign is not read through an operation that rounds. `0.0 - 0.0` is `+0.0` where the negation is `-0.0`, and `1.0 + -1.0` is `+0.0` in either order where its negation is `-0.0`.
            "Eq()(Flt/neg(a), 0.0 - a)",
            "Eq()(Flt/neg(a + b), Flt/neg(a) + Flt/neg(b))",
            // Of two NaNs a product answers the greater pattern, read with its sign, so clearing the signs first can change which payload it carries.
            "Eq()(Flt/abs(a * b), Flt/abs(a) * Flt/abs(b))",
        ],
    },
    Carrier {
        name: "Char, over Nat",
        binders: "c: Char, d: Char",
        held: &[
            // An order on characters is the order on their code points once unfolded, so it is read the other way about as one.
            "Eq()(Char/lt(c, d), Char/gt(d, c))",
            "Eq()(Char/le(c, d), Char/ge(d, c))",
        ],
        // A comparison beside its dual is a law of `Bool`'s, `/std`'s to prove.
        refused: &[
            "Eq()(Char/lt(c, d) && Char/ge(c, d), false)",
            // An equality is its two code points', compared each in its place.
            "Eq()(Char/eql(c, d), Char/eql(d, c))",
        ],
    },
    Carrier {
        name: "Str, over Bytes",
        binders: "s: Str",
        held: &[
            // A string computes as its bytes do, on the operand that stands first.
            "Eq()(Str/concat(\"\", s), s)",
            "Eq()(Str/length(\"\"), 0)",
            "Eq()(Str/concat(\"a\", s) == \"\", false)",
        ],
        refused: &[
            // The bytes' laws past a string that stands: the right unit, reflexivity, and a character appended, each `/std`'s to prove over the bytes.
            "Eq()(Str/concat(s, \"\"), s)",
            "Eq()(s == s, true)",
            "Eq()(Str/concat(s, \"a\") == \"\", false)",
        ],
    },
];

impl Carrier {
    /// This carrier's rows, each under its binders: the held ones first, then the refused.
    fn rows(&self) -> Vec<(String, String)> {
        self.held
            .iter()
            .chain(self.refused)
            .map(|claim| (self.binders.to_owned(), (*claim).to_owned()))
            .collect()
    }
}

#[test]
fn every_held_law_closes_by_refl() {
    // The admitting direction, stated where both checkers see it: one program per carrier, every held row an `Eq/refl()` proof.
    for carrier in CARRIERS {
        if carrier.held.is_empty() {
            continue;
        }
        let held = &carrier.rows()[..carrier.held.len()];
        if let Err(failures) = closes(IMPORTS, held) {
            panic!(
                "a held law of {} no longer closes:\n{}",
                carrier.name,
                failures.join("\n")
            );
        }
    }
}

#[test]
fn every_row_is_on_the_side_the_compiler_puts_it() {
    // Every row — held, then refused, then the sentinel — as a written goal, read back through the compiler's own refl-fit line. A held row without the line is a regression in the normalizer; a refused row with it is a law that has been taken and must move to the held rows, which is how the refused half stays a record. Every misplaced row is reported at once, since a change to one rule can move several.
    let found = CARRIERS
        .iter()
        .flat_map(|carrier| misplaced(IMPORTS, carrier.name, &carrier.rows(), carrier.held.len()))
        .collect::<Vec<_>>();
    assert!(found.is_empty(), "{}", found.join("\n"));
}

#[test]
fn every_row_is_on_the_side_the_certifier_puts_it_asked_alone() {
    // The same rows put to the certifier with the elaborator's verdict left out: a held row it refuses is the reader's fault, and a refused row it holds is an equation the trusted checker believes and the elaborator has been keeping from every program.
    let found = CARRIERS
        .iter()
        .flat_map(|carrier| {
            misplaced_by_the_certifier(IMPORTS, carrier.name, &carrier.rows(), carrier.held.len())
        })
        .collect::<Vec<_>>();
    assert!(found.is_empty(), "{}", found.join("\n"));
}

/// The operand rows and their controls, each on the side stated: closed by `Eq/refl()` through both checkers, read back as a written goal, and put to the certifier asked alone. A control either checker holds is a law one of them takes past computation and a congruence.
#[test]
fn every_operation_compares_its_operands_each_in_its_place() {
    let header = format!("{IMPORTS}\n{RESPELLED}");
    let rows = OPERANDS_HELD
        .iter()
        .chain(OPERANDS_REFUSED)
        .map(|claim| (OPERAND_BINDERS.to_owned(), (*claim).to_owned()))
        .collect::<Vec<_>>();
    if let Err(failures) = closes(&header, &rows[..OPERANDS_HELD.len()]) {
        panic!("{}", failures.join("\n"));
    }
    let name = "operands";
    let mut found = misplaced(&header, name, &rows, OPERANDS_HELD.len());
    found.extend(misplaced_by_the_certifier(
        &header,
        name,
        &rows,
        OPERANDS_HELD.len(),
    ));
    assert!(found.is_empty(), "{}", found.join("\n"));
}

/// What the rows over calls apart in a universe instance are stated under: a family whose level only sizes its parameter, and three recursive definitions over it. Every written call of one takes a level of its own, which nothing ties to another call's and no unfolding settles, a member reproducing its levels at every step.
const INSTANCES: &str = "use /std/Bool/{True}
induct Tree(K: Type): Type | tip(K) | join(Tree(K), Tree(K)) end
def even(@K: Type, t: Tree(K)) -> Bool => match t | tip(_) => true | join(l, r) => even(l) && even(r) end;
def size(@K: Type, t: Tree(K)) -> Nat => match t | tip(_) => 1 | join(l, r) => size(l) + size(r) end;
def heft(@K: Type, t: Tree(K)) -> Flt => match t | tip(_) => 1.0 | join(l, r) => heft(l) + heft(r) end;
def span(@K: Type, t: Tree(K)) -> Nat => match t | tip(_) => 2 | join(l, r) => span(l) + span(r) end;
def plus(m: Nat, n: Nat) -> Nat => m + n;";

/// The binders every instance row is stated under.
const INSTANCE_BINDERS: &str = "@K: Type, l: Tree(K), r: Tree(K), t: Tree(K)";

/// Equations over calls apart in a universe instance, each closed by `Eq/refl()`: a statement written again, each call at a level of its own, under a connective, a natural's and an integer's bitwise operation and a float's operations. Each written call of a universe-polymorphic definition takes a level of its own, and the elaborator's conversion joins two open levels where that makes the two calls one. A row is stated in a signature, where each call's level is its declaration's to close, so the certifier is handed the levels joined.
const INSTANCES_HELD: &[&str] = &[
    "Eq()(even(l) && even(r), even(l) && even(r))",
    "Eq()(Int/and(Int/of_nat(size(l)), Int/of_nat(size(r))), Int/and(Int/of_nat(size(l)), Int/of_nat(size(r))))",
    "Eq()(Nat/and(size(l), size(r)), Nat/and(size(l), size(r)))",
    "Eq()(size(l) + size(r), size(l) + size(r))",
    "Eq()(heft(l) + heft(r), heft(l) + heft(r))",
    "Eq()(Flt/min(heft(l), heft(r)), Flt/min(heft(l), heft(r)))",
];

/// The controls beside them: calls at other arguments, under other operations and exchanged, and one call written twice under a difference, an exclusive or, an idempotent operation and a least, each a law of the operation's and none of conversion's.
const INSTANCES_REFUSED: &[&str] = &[
    "Eq()(even(l) && even(r), even(l) && even(t))",
    "Eq()(even(l) && even(r), even(l) || even(r))",
    "Eq()(Bool/xor(even(l), even(r)), false)",
    "Eq()(Int/and(Int/of_nat(size(l)), Int/of_nat(size(r))), Int/and(Int/of_nat(size(l)), Int/of_nat(size(t))))",
    "Eq()(heft(l) + heft(r), heft(l) + heft(t))",
    "Eq()(size(l) + size(r), size(r) + size(l))",
    "Eq()(heft(l) + heft(r), heft(r) + heft(l))",
    "Eq()(match size(l) - size(l) | 0 => 0 | _ => 1 end, 0)",
    "Eq()(Int/xor(Int/of_nat(size(l)), Int/of_nat(size(l))), +0)",
    "Eq()(Int/and(Int/of_nat(size(l)), Int/of_nat(size(l))), Int/of_nat(size(l)))",
    "Eq()(Nat/min(size(l), size(l)), size(l))",
];

/// What the rows over calls apart in an instance and in an argument are stated under: two functions into the family, so a call's argument is itself a call over a sum.
const ARGUMENT_BINDERS: &str =
    "@K: Type, f: (Nat) -> Tree(K), g: (Nat) -> Tree(K), x: Nat, y: Nat, z: Nat, w: Nat";

/// Equations over calls apart in a universe instance and in an argument that converts, each closed by `Eq/refl()`: two calls of one name are put to conversion whole, their open levels joined where that makes them one, and are one where their arguments convert.
const ARGUMENTS_HELD: &[&str] = &[
    "Eq()(size(f(x + y)) + size(f(z + w)), size(f(plus(x, y))) + size(f(plus(z, w))))",
    "Eq()(size(f(x + y)) == size(f(z + w)), size(f(plus(x, y))) == size(f(plus(z, w))))",
    "Eq()(even(f(x + y)) && even(f(z + w)), even(f(plus(x, y))) && even(f(plus(z, w))))",
    "Eq()(Int/and(Int/of_nat(size(f(x + y))), Int/of_nat(size(f(z + w)))), Int/and(Int/of_nat(size(f(plus(x, y)))), Int/of_nat(size(f(plus(z, w))))))",
    "Eq()(heft(f(x + y)) + heft(f(z + w)), heft(f(plus(x, y))) + heft(f(plus(z, w))))",
];

/// The controls beside them: an argument that does not convert, an argument under another function, and two names over one argument.
const ARGUMENTS_REFUSED: &[&str] = &[
    "Eq()(size(f(x + y)) + size(f(z + w)), size(f(plus(x, y))) + size(f(plus(z, z))))",
    "Eq()(size(f(x + y)) + size(f(z + w)), size(f(y + x)) + size(f(z + w)))",
    "Eq()(size(f(x + y)) + size(f(z + w)), size(f(plus(x, y))) + size(g(plus(z, w))))",
    "Eq()(even(f(x + y)) && even(f(z + w)), even(f(plus(x, y))) && even(g(plus(z, w))))",
    "Eq()(size(f(x + y)) + 1, span(f(plus(x, y))) + 1)",
];

/// The rows of `held` and then `refused` under `binders` and [`INSTANCES`]: through both checkers, then each side read back off the compiler's own refl-fit line.
fn instances_on_their_side(name: &str, binders: &str, held: &[&str], refused: &[&str]) {
    let header = format!("{IMPORTS}\n{INSTANCES}");
    let rows = held
        .iter()
        .chain(refused)
        .map(|claim| (binders.to_owned(), (*claim).to_owned()))
        .collect::<Vec<_>>();
    if let Err(failures) = closes(&header, &rows[..held.len()]) {
        panic!(
            "a law over {name} no longer closes:\n{}",
            failures.join("\n")
        );
    }
    let found = misplaced(&header, name, &rows, held.len());
    assert!(found.is_empty(), "{}", found.join("\n"));
}

#[test]
fn every_law_over_calls_apart_in_a_universe_instance_is_on_the_side_stated() {
    instances_on_their_side(
        "calls apart in an instance",
        INSTANCE_BINDERS,
        INSTANCES_HELD,
        INSTANCES_REFUSED,
    );
}

#[test]
fn every_law_over_calls_apart_in_an_instance_and_an_argument_is_on_the_side_stated() {
    instances_on_their_side(
        "calls apart in an instance and an argument",
        ARGUMENT_BINDERS,
        ARGUMENTS_HELD,
        ARGUMENTS_REFUSED,
    );
}

/// A hypothesis over two calls is handed on where each call is written again over an argument that converts, each written call at a level of its own.
#[test]
fn a_hypothesis_over_two_calls_is_handed_on_at_arguments_that_convert() {
    let held = "held: Eq()(size(f(x + y)) + size(f(z + w)), n)";
    let source = |stepped: &str| {
        format!(
            "{IMPORTS}\n{INSTANCES}\ndef stepped({ARGUMENT_BINDERS}, n: Nat, {held}) -> {stepped} => held;\nIo/pure(())"
        )
    };
    let handed = source("Eq()(size(f(plus(x, y))) + size(f(plus(z, w))), n)");
    typecheck(&handed).unwrap_or_else(|error| panic!("{error}"));
    let refusal = typecheck(&source(
        "Eq()(size(f(plus(x, y))) + size(f(plus(z, z))), n)",
    ))
    .unwrap_err();
    assert!(
        refusal.contains("`size(f(z + w))` and `size(f(plus(z, z)))` differ"),
        "{refusal}"
    );
}

#[test]
fn a_guard_over_two_calls_states_its_fact_where_they_are_written_again() {
    // An arm's equation answers the terms conversion holds one with its scrutinee: an equality of two calls written again is one, each call at a level of its own, and with its sides exchanged it is another proposition, which `prove()` closes from the guard.
    let source = |fact: &str, proof: &str| {
        format!(
            "{IMPORTS}\nuse /std/{{prove}}\n{INSTANCES}\ndef guarded({INSTANCE_BINDERS}) -> Nat =>\n    match size(l) == size(r)\n    | true =>\n        let fact: Holds({fact}) = {proof};\n        0\n    | false => 1\n    end;\nIo/pure(())"
        )
    };
    for (fact, proof) in [
        ("size(l) == size(r)", "True/qed()"),
        ("size(r) == size(l)", "prove()"),
    ] {
        typecheck(&source(fact, proof)).unwrap_or_else(|error| panic!("`{fact}`: {error}"));
    }
    let refusal = typecheck(&source("size(r) == size(l)", "True/qed()")).unwrap_err();
    assert!(
        refusal.contains("`true` and `size(r) == size(l)` differ"),
        "{refusal}"
    );
}

#[test]
fn the_float_round_trip_carried_to_where_it_is_most_fragile_carries_only_true() {
    // The one law conversion takes of a float, proved by `refl` over a symbol, instantiated at the pattern it is most fragile at and carried along the bytes of its two sides: were the fold to compute the sides apart there, what is carried would be `False`. A signaling NaN with a payload of one, positive: decoding what encoding wrote canonicalizes no NaN.
    let signaling = "Flt/of_le_bytes(0x[1, 0, 0, 0, 0, 0, 0xf0, 0x7f])";
    let program = |carried: &str| {
        fill!(
            r#"
        use /std/{Flt, Bytes, Eq, Io}
        use /std/Bool/{True, False, Holds}

        def left(a: Flt) -> Flt => Flt/of_le_bytes(Flt/to_le_bytes(a));
        def law(a: Flt) -> Eq()(left(a), a) => Eq/refl();

        def at(f: Flt) -> Prop => Holds(Bytes/eql(Flt/to_le_bytes(f), Flt/to_le_bytes(left(${signaling}))));
        def _carried: ${carried} = Eq/subst(at, law(${signaling}), True/qed());

        Io/pure(())
        "#,
            signaling,
            carried,
        )
    };
    if let Err(error) = typecheck(&program("True")) {
        panic!("the round trip at `{signaling}` does not carry `True`:\n{error}");
    }
    typecheck(&program("False")).expect_err("a law carried to a pattern proves `False`");
}

/// What the rows over a recursive function are stated under: one whose body multiplies two of its own calls, so two calls that differ unfold to two products whose operands are the same two calls one step on.
const RECURSIVE: &str = "use /std/{Nat, Eq, Io}\ndef twice(c: Nat, n: Nat) -> Nat => match n == 0 | true => c | false => twice(c, n / 2) * twice(c, n / 2) end;";

#[test]
fn two_calls_of_a_recursive_function_that_differ_are_refused() {
    // Each row compares two calls that differ in an argument, and the last two are each a candidate for the other's goal, which compares them through an implicit. A pair of calls is unfolded against itself once, so no comparison follows the function down its own unfolding, in either checker.
    let name = "two calls of a recursive function";
    let rows = [
        "Eq()(twice(x, y), twice(2, y))",
        "Eq()(twice(x, y) * x, x * twice(2, y))",
        "Eq()(Nat/shl(x, y), x * twice(2, y))",
        "Eq()(twice(x, y + 1), twice(x, y) * x)",
    ]
    .map(|claim| ("x: Nat, y: Nat".to_owned(), claim.to_owned()));
    let mut found = misplaced(RECURSIVE, name, &rows, 0);
    found.extend(misplaced_by_the_certifier(RECURSIVE, name, &rows, 0));
    assert!(found.is_empty(), "{}", found.join("\n"));

    // The same comparison where the second call's argument is an implicit to solve.
    let solved = format!(
        "{RECURSIVE}\ndef solved(x: Nat, y: Nat, lemma: (@b: Nat, n: Nat, e: Eq()(n, twice(2, b))) -> Nat) -> Nat => lemma(twice(x, y), Eq/refl());\nIo/pure(())"
    );
    let refusal = typecheck(&solved).unwrap_err();
    assert!(
        refusal.contains("`twice(x, y)` and `twice(2, ?)` differ"),
        "{refusal}"
    );
}

/// What the rows over calls met unfolded are stated under: `g`, `k` and `step` unfold to stuck `match`es, `k` and `step` holding their argument in an arm, `weigh` folds a list of a family, and two pairs of functions differ in how a sum is spelled and in whether `List/map`'s result type is written or solved for, which a family's name and the type it unfolds to spell two ways.
const UNFOLDED: &str = "use /std/{Nat, Int, Bool, List, Eq, Io}
induct T: Type | b(n: Nat) end
induct Mode: Type | near() | far() end
def g(n: Nat) -> Nat => match n == 3 | true => 7 | false => n end;
def k(n: Nat, s: Bool) -> Nat => match s | true => n + 1 | false => 0 end;
def weigh(ts: List(T)) -> Nat => List/fold(ts, 0, (t, acc) => match t | b(n) => acc + n end);
def step(m: Nat, mode: Mode) -> Int => let up = match mode | near() => m * m > 5 | far() => false end; Int/of_nat(match up | true => 1 | false => 0 end);
def plus(m: Nat, n: Nat) -> Nat => m + n;
def summed(a: Nat, c: Nat, mode: Mode) -> Int => step(g(a + c), mode);
def respelled(a: Nat, c: Nat, mode: Mode) -> Int => step(g(plus(a, c)), mode);
def given(ps: List(Nat), mode: Mode) -> Int => step(weigh(List/map(@_, @T, ps, (n) => T/b(n))), mode);
def solved(ps: List(Nat), mode: Mode) -> Int => step(weigh(List/map(ps, (n) => T/b(n))), mode);";

/// The rows over calls met unfolded, each one value spelled two ways under calls the walk unfolds before it compares their operands.
const UNFOLDED_HELD: &[&str] = &[
    // Compared through the congruence of `Int/of_nat`, under which the two stuck `match`es stand.
    "Eq()(summed(a, c, mode), respelled(a, c, mode))",
    "Eq()(given(ps, mode), solved(ps, mode))",
    // Under a sum, each call of `step` in its place, whose arms hold a call met unfolded in turn.
    "Eq()(step(g(a + c), mode) + step(g(a + c) + 1, mode), step(g(plus(a, c)), mode) + step(g(plus(a, c)) + 1, mode))",
    "Eq()(step(weigh(List/map(@_, @T, ps, (n) => T/b(n))), mode) + step(weigh(List/map(@_, @T, ps, (n) => T/b(n))) + 1, mode), step(weigh(List/map(ps, (n) => T/b(n))), mode) + step(weigh(List/map(ps, (n) => T/b(n))) + 1, mode))",
    // Products of products, three deep.
    "Eq()(k(k(k(a + b, s) * k(c + d, s), s) * k(k(c + d, s) * k(a + b, s), s), s), k(k(k(plus(a, b), s) * k(plus(c, d), s), s) * k(k(plus(c, d), s) * k(plus(a, b), s), s), s))",
];

#[test]
fn a_call_met_unfolded_is_compared_by_what_it_unfolds_to() {
    let rows = UNFOLDED_HELD
        .iter()
        .map(|claim| {
            (
                "a: Nat, b: Nat, c: Nat, d: Nat, s: Bool, mode: Mode, ps: List(Nat)".to_owned(),
                (*claim).to_owned(),
            )
        })
        .collect::<Vec<_>>();
    if let Err(failures) = closes(UNFOLDED, &rows) {
        panic!("{}", failures.join("\n"));
    }
    let name = "calls met unfolded";
    let mut found = misplaced(UNFOLDED, name, &rows, rows.len());
    found.extend(misplaced_by_the_certifier(
        UNFOLDED,
        name,
        &rows,
        rows.len(),
    ));
    assert!(found.is_empty(), "{}", found.join("\n"));
}

#[test]
fn a_goal_under_binders_of_another_type_is_compared() {
    // Each side is a tuple of two functions whose bodies are `h(x)` on one side and `h(y)` on the other: under binders at a proposition the two calls are one unread, and under binders at `Nat` they are two. The body under `Nat` is compared whichever component comes first, so each order is refused, by each checker asked alone: assumed as the goal the other component had posed, it would be held where the proposition comes first.
    let name = "a goal under binders of another type";
    let proofs =
        |body: &str| format!("(h: (Holds(true)) -> Nat, x: Holds(true), y: Holds(true)) => {body}");
    let numbers = |body: &str| format!("(h: (Nat) -> Nat, x: Nat, y: Nat) => {body}");
    let rows = [
        format!(
            "Eq()(({}, {}), ({}, {}))",
            proofs("h(x)"),
            numbers("h(x)"),
            proofs("h(y)"),
            numbers("h(y)")
        ),
        format!(
            "Eq()(({}, {}), ({}, {}))",
            numbers("h(x)"),
            proofs("h(x)"),
            numbers("h(y)"),
            proofs("h(y)")
        ),
    ]
    .map(|claim| (String::new(), claim));
    let mut found = misplaced(IMPORTS, name, &rows, 0);
    found.extend(misplaced_by_the_certifier(IMPORTS, name, &rows, 0));
    assert!(found.is_empty(), "{}", found.join("\n"));
}

/// What the rows over two recursions are stated under: one recursion written with its step's sum both ways; the second spelling again from another base case, by another step, and in a recursion with a member more; one recursion over two orders of its arguments; and one whose first argument every call hands on.
const TWO_RECURSIONS: &str = "use /std/{Nat, Eq, Io}\ndef f(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => f(k) + 2 end;\ndef h(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => 2 + h(k) end;\ndef based(n: Nat) -> Nat => match n | 0 => 1 | k + 1 => 2 + based(k) end;\ndef stepped(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => 3 + stepped(k) end;\ndef paired(n: Nat) -> Nat => match n | 0 => _spare(0) | k + 1 => 2 + paired(k) end;\ndef _spare(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => paired(k) end;\ndef over(n: Nat, x: Nat) -> Nat => match n | 0 => x | k + 1 => over(k, x) + 1 end;\ndef flipped(x: Nat, n: Nat) -> Nat => match n | 0 => x | k + 1 => 1 + flipped(x, k) end;\ndef halving(c: Nat, n: Nat) -> Nat => match n == 0 | true => 0 | false => halving(c, n / 2) end;";

#[test]
fn two_recursive_functions_whose_bodies_convert_are_one() {
    // `f` and `h` are one recursion whose step no spelling relates, `f(k) + 2` against `2 + h(k)`, and an unfolding of both poses the same two calls again under fresh binders. Each checker compares the two groups as the binders they are, at the head of two calls and bare, and unfolds neither. `based` parts from them in its base case, where the same comparison refuses it and the unfolding it is left to meets the two base cases.
    //
    // The rows after it are pairs the comparison does not hold and whose unfolding poses their two heads again: each checker unfolds the pair once and leaves it apart where it meets it inside that unfolding. `stepped` parts from `f` in its step. `paired` is `h` again in a recursion with a member more, its base case read through that member, and no position pairs the group with `f`'s. `over` and `flipped` are one recursion over two orders of its arguments, one binder standing for both members where their calls take their arguments in two orders. And two calls of `halving` part in an argument every call hands on.
    let name = "two recursive functions";
    let rows = [
        ("n: Nat", "Eq()(f(n), h(n))"),
        ("", "Eq()(f, h)"),
        ("n: Nat", "Eq()(f(n), based(n))"),
        ("", "Eq()(f, based)"),
        ("n: Nat", "Eq()(f(n), stepped(n))"),
        ("n: Nat", "Eq()(f(n), paired(n))"),
        ("n: Nat, x: Nat", "Eq()(over(n, x), flipped(x, n))"),
        ("x: Nat, y: Nat", "Eq()(halving(x, y), halving(2, y))"),
    ]
    .map(|(binders, claim)| (binders.to_owned(), claim.to_owned()));
    if let Err(failures) = closes(TWO_RECURSIONS, &rows[..2]) {
        panic!("{}", failures.join("\n"));
    }
    let mut found = misplaced(TWO_RECURSIONS, name, &rows, 2);
    found.extend(misplaced_by_the_certifier(TWO_RECURSIONS, name, &rows, 2));
    assert!(found.is_empty(), "{}", found.join("\n"));
}

/// Two functions over `Bool` whose bodies convert, `small` and `tiny`, a function that only calls `small`, and two over `Nat` whose bodies convert, `big` and `huge`; beside each a function whose body differs, `large` and `other`.
const TWO_HEADS: &str = "use /std/{Bool, Nat, Eq, Io}
def small(n: Nat) -> Bool => match n | 0 => true | _ + 1 => false end;
def tiny(n: Nat) -> Bool => match n | 0 => true | _ + 1 => false end;
def calls(n: Nat) -> Bool => small(n);
def large(n: Nat) -> Bool => match n | 0 => false | _ + 1 => true end;
def big(n: Nat) -> Nat => match n | 0 => 1 | _ + 1 => 2 end;
def huge(n: Nat) -> Nat => match n | 0 => 1 | _ + 1 => 2 end;
def other(n: Nat) -> Nat => match n | 0 => 1 | _ + 1 => 3 end;
def plus(m: Nat, n: Nat) -> Nat => m + n;";

#[test]
fn calls_of_two_functions_whose_bodies_convert_are_one_inside_an_operation() {
    // Each call is an operand of the operation around it, put to conversion whatever its head: under `||`, through a caller and in a sum, as it stands alone. The rows after them differ in a body, and stay apart.
    let name = "two heads";
    let rows = [
        ("x: Nat, y: Nat", "Eq()(small(x + y), tiny(plus(x, y)))"),
        (
            "x: Nat, y: Nat, z: Nat, w: Nat",
            "Eq()(small(x + y) || small(z + w), tiny(plus(x, y)) || tiny(plus(z, w)))",
        ),
        (
            "x: Nat, y: Nat, z: Nat, w: Nat",
            "Eq()(small(x + y) || small(z + w), calls(plus(x, y)) || calls(plus(z, w)))",
        ),
        (
            "x: Nat, y: Nat, z: Nat, w: Nat",
            "Eq()(big(x + y) + big(z + w), huge(plus(x, y)) + huge(plus(z, w)))",
        ),
        (
            "x: Nat, y: Nat, z: Nat, w: Nat",
            "Eq()(small(x + y) || small(z + w), large(plus(x, y)) || large(plus(z, w)))",
        ),
        (
            "x: Nat, y: Nat, z: Nat, w: Nat",
            "Eq()(big(x + y) + big(z + w), other(plus(x, y)) + other(plus(z, w)))",
        ),
    ]
    .map(|(binders, claim)| (binders.to_owned(), claim.to_owned()));
    if let Err(failures) = closes(TWO_HEADS, &rows[..4]) {
        panic!("{}", failures.join("\n"));
    }
    let mut found = misplaced(TWO_HEADS, name, &rows, 4);
    found.extend(misplaced_by_the_certifier(TWO_HEADS, name, &rows, 4));
    assert!(found.is_empty(), "{}", found.join("\n"));
}

#[test]
fn a_step_taken_through_an_annotation_is_one_the_certifier_takes_in_one() {
    // The elaborator compares a value's type with a `let`'s annotation and the annotation with the result type, each pair apart in one bound's proof; the certifier compares the first type with the last, apart in both. Both accept only where conversion is transitive over them.
    let source = "use /std/{Nat, List, Io} use /std/Bool/{Holds}
pub def stepped(a: Nat, b: Nat, w: (n: Nat, at: Holds(n < 10)) -> Nat, p1: Holds(a < 10), p2: Holds(a < 10), q1: Holds(b < 10), q2: Holds(b < 10), v: List/Sized(Nat, w(a, p1) * w(b, q1))) -> List/Sized(Nat, w(a, p2) * w(b, q2)) =>
    let through: List/Sized(Nat, w(a, p2) * w(b, q1)) = v;
    through;
Io/pure(())";
    if let Err(error) = typecheck(source) {
        panic!("{error}");
    }
}

/// A hypothesis over two operations is handed on at another spelling of their operands in one step, as it is through an annotation that respells one of them: conversion is transitive over an operation under an operation, whichever spelling a fact was stated in. And an arm of a guard over such an operation states its fact at another spelling of it, the equation answering what conversion holds one with its scrutinee.
#[test]
fn a_fact_over_an_operation_is_one_over_its_other_spelling() {
    let source = "use /std/{Nat, Int, Io} use /std/Bool/{True, Holds}
def or(i: Int, j: Int) -> Int => Int/or(i, j);
def xor(i: Int, j: Int) -> Int => Int/xor(i, j);
def same(i: Int) -> Int => i;
def direct(x: Int, y: Int, z: Int, w: Int, f: (Int) -> Int, held: Holds(Int/or(f(x), y) + Int/xor(z, f(w)) == +7)) -> Holds(or(f(same(x)), y) + xor(z, f(same(w))) == +7) => held;
def through(x: Int, y: Int, z: Int, w: Int, f: (Int) -> Int, held: Holds(Int/or(f(x), y) + Int/xor(z, f(w)) == +7)) -> Holds(or(f(same(x)), y) + xor(z, f(same(w))) == +7) =>
    let step: Holds(or(f(same(x)), y) + Int/xor(z, f(w)) == +7) = held;
    step;
def armed(x: Int, y: Int, n: Int, f: (Int) -> Int) -> Nat =>
    match Int/and(f(x), y) + n == +3
    | true =>
        let fact: Holds(Int/and(f(same(x)), y) + n == +3) = True/qed();
        0
    | false => 1
    end;
Io/pure(())";
    if let Err(error) = typecheck(source) {
        panic!("{error}");
    }
}

#[test]
fn an_implicit_under_an_operation_is_the_operand_in_its_place() {
    // `?x ⋆ ?y` against `a ⋆ b` is solved operand by operand, `a` and `b`, whatever order the telescope declares them in, and `?y` alone the same way where `x` is written.
    let item = |operation: &str, declared: &str, result: &str, body: &str| {
        fill!(
            "use /std/{Nat, List, Io}\npub def item(${declared}, g: (@x: Nat, @y: Nat, v: List/Sized(Nat, x ${operation} y)) -> List/Sized(Nat, x), w: List/Sized(Nat, a ${operation} b)) -> ${result} =>\n    ${body};\nIo/pure(())",
            declared,
            operation,
            result,
            body
        )
    };
    for operation in ["*", "+", "-"] {
        for declared in ["a: Nat, b: Nat", "b: Nat, a: Nat"] {
            // No expected type reaches the call, so nothing but the argument says what `x` is.
            let source = item(operation, declared, "{}", "let r = g(w); let t: ? = r; ()");
            let report = typecheck(&source).expect_err("a program holding a goal never compiles");
            assert!(
                report.contains("r : List/Sized(Nat, a)"),
                "{source}\nsolved, but not as the call is written:\n{report}"
            );

            let source = item(operation, declared, "List/Sized(Nat, a)", "g(@a, w)");
            if let Err(error) = typecheck(&source) {
                panic!("{source}\n{error}");
            }
        }
    }
}

// No metavariable is solved through a sum: what `w` is in `w * (y + z)` against `x * y + x * z` is the ring's to say, and no step of a comparison, though one term alone satisfies it. The call is refused as a conversion left undecided and not as a mismatch, and accepted where its author writes the argument and the step that joins the two types.
#[test]
fn a_metavariable_under_a_sum_is_left_to_its_author() {
    let applied = |call: &str| {
        fill!(
            "use /std/{Nat, List, Eq, Io, prove}\npub def item(x: Nat, y: Nat, z: Nat, g: (@w: Nat, v: List/Sized(Nat, w * (y + z))) -> List/Sized(Nat, w), v: List/Sized(Nat, x * y + x * z)) -> {} =>\n    let r = ${call};\n    ();\nIo/pure(())",
            call
        )
    };
    let source = applied("g(v)");
    let error = typecheck(&source).expect_err("an argument no comparison finds is accepted");
    assert!(
        error.contains("undecided conversion"),
        "{source}\nrefused, but not as a conversion left undecided:\n{error}"
    );

    let given = applied(
        "g(@x, Eq/subst((n: Nat) => List/Sized(Nat, n), prove(@Eq()(x * y + x * z, x * (y + z))), v))",
    );
    if let Err(error) = typecheck(&given) {
        panic!("{given}\n{error}");
    }
}

// `-1 - i` is at least nought exactly where `i` is not, and the test of the one is decided by the other's: under a guard on `+0 <= i`, `Eq/refl()` closes `+0 <= -1 - i` against `false` where it holds and against `true` where it fails, in both checkers, and narrowing `-1 - i` in the second arm is allowed by it. The controls are the answers exchanged, which are the route to `False` were either taken, and the test with no guard, which decides nothing.
#[test]
fn a_complements_sign_test_is_decided_by_an_arm_on_its_operands() {
    let header = "use /std/{Nat, Int, Eq, Io} use /std/Bool/{True}";
    let guarded = |holds: &str, fails: &str| {
        format!(
            "{header}\npub def row(i: Int) -> Nat => match +0 <= i | true => let _: Eq()(+0 <= -1 - i, {holds}) = Eq/refl(); 0 | false => let _: Eq()(+0 <= -1 - i, {fails}) = Eq/refl(); Int/to_nat(-1 - i, @True/qed()) end;\nIo/pure(())"
        )
    };
    if let Err(error) = typecheck(&guarded("false", "true")) {
        panic!("a complement's sign test is not decided by its operand's:\n{error}");
    }
    for (holds, fails) in [("true", "true"), ("false", "false")] {
        let refused = typecheck(&guarded(holds, fails))
            .expect_err("a complement of its operand's sign was accepted");
        assert!(refused.contains("type mismatch"), "{refused}");
    }
    for answer in ["true", "false"] {
        let bare = format!(
            "{header}\npub def row(i: Int) -> Eq()(+0 <= -1 - i, {answer}) => Eq/refl();\nIo/pure(())"
        );
        let refused = typecheck(&bare).expect_err("a sign test was decided at a variable");
        assert!(refused.contains("type mismatch"), "{refused}");
    }
}

// What a widened magnitude is of its operand is a lemma, whichever sign a guard or a hypothesis gives that: `Eq/refl()` is refused, and `Int/abs/of_non_neg` and `Int/abs/of_neg` each take the fact.
#[test]
fn a_widened_magnitude_is_its_operand_by_a_lemma() {
    let header = "use /std/{Nat, Int, Eq, Io} use /std/Bool/{Holds}";
    for (fact, signed, lemma) in [
        ("+0 <= i", "i", "of_non_neg"),
        ("i < +0", "+0 - i", "of_neg"),
    ] {
        let stated = |proof: &str| {
            format!(
                "{header}\npub def row(i: Int, p: Holds({fact})) -> Eq()(Int/of_nat(Int/abs(i)), {signed}) => {proof};\nIo/pure(())"
            )
        };
        let refused =
            typecheck(&stated("Eq/refl()")).expect_err("a widened magnitude read a hypothesis");
        assert!(refused.contains("type mismatch"), "{refused}");
        if let Err(error) = typecheck(&stated(&format!("Int/abs/{lemma}(i, p)"))) {
            panic!("`Int/abs/{lemma}` does not convert it under the hypothesis:\n{error}");
        }
    }
}

// A `min` or a `max` is `/std`'s definition, a match on `a <= b`, so it steps wherever that comparison reduces, an arm's equation included: under a guard on `a <= b`, `Eq/refl()` closes `Nat/min(a, b)` against `a` where it holds and against `b` where it fails. It is decided no further: with its operands exchanged it asks `b <= a`, which the arm does not state, so `Eq/refl()` is refused of the two and `Nat/min/symmetric` is the step. A hypothesis is no equation reduction reads, so under one the call stays as it was and `Nat/min/of_le` over the fact converts it. The same at `Int`, and for a `max`.
#[test]
fn a_min_or_a_max_steps_by_its_guard_and_a_lemma_converts_it_past_that() {
    let header = "use /std/{Nat, Int, Eq, Io} use /std/Bool/{Holds}";
    for (carrier, operation, holds, fails) in [
        ("Nat", "min", "a", "b"),
        ("Nat", "max", "b", "a"),
        ("Int", "min", "a", "b"),
        ("Int", "max", "b", "a"),
    ] {
        let call = format!("{carrier}/{operation}(a, b)");
        let commuted = format!("{carrier}/{operation}(b, a)");
        let guarded = |exchanged: &str| {
            format!(
                "{header}\npub def row(a: {carrier}, b: {carrier}) -> Nat => match a <= b | true => let _: Eq()({call}, {holds}) = Eq/refl();{exchanged} 0 | false => let _: Eq()({call}, {fails}) = Eq/refl();{exchanged} 1 end;\nIo/pure(())"
            )
        };
        if let Err(error) = typecheck(&guarded("")) {
            panic!("{carrier}/{operation} does not step by its guard:\n{error}");
        }
        let exchanged = |proof: &str| format!(" let _: Eq()({call}, {commuted}) = {proof};");
        let refused = typecheck(&guarded(&exchanged("Eq/refl()")))
            .expect_err("a `min` or a `max` that conversion commuted");
        assert!(refused.contains("type mismatch"), "{refused}");
        let lemma = format!("{carrier}/{operation}/symmetric(a, b)");
        if let Err(error) = typecheck(&guarded(&exchanged(&lemma))) {
            panic!("{lemma} does not commute it under the guard:\n{error}");
        }

        let stated = |proof: &str| {
            format!(
                "{header}\npub def row(a: {carrier}, b: {carrier}, p: Holds(a <= b)) -> Eq()({call}, {holds}) => {proof};\nIo/pure(())"
            )
        };
        let refused =
            typecheck(&stated("Eq/refl()")).expect_err("a `min` or a `max` that read a hypothesis");
        assert!(refused.contains("type mismatch"), "{refused}");
        let lemma = format!("{carrier}/{operation}/of_le(a, b, p)");
        if let Err(error) = typecheck(&stated(&lemma)) {
            panic!("{lemma} does not convert it under the hypothesis:\n{error}");
        }
    }

    let header = "use /std/{Nat, Int, Eq, Io, prove}";

    // A `sign` is `/std`'s definition too, a match on `+0 <= a` and then on `a <= +0`, so it steps in each arm of those two guards, and `Int/sign/of_neg` over a fact is the step under any other.
    let signed = format!(
        "{header}\npub def row(a: Int) -> Nat => match +0 <= a | true => match a <= +0 | true => let _: Eq()(Int/sign(a), +0) = Eq/refl(); 0 | false => let _: Eq()(Int/sign(a), +1) = Eq/refl(); 1 end | false => let _: Eq()(Int/sign(a), -1) = Eq/refl(); 2 end;\nIo/pure(())"
    );
    if let Err(error) = typecheck(&signed) {
        panic!("a `sign` does not step by its two guards:\n{error}");
    }
    let below = format!(
        "{header}\npub def row(a: Int) -> Nat => match a < -3 | true => let _: Eq()(Int/sign(a), -1) = Int/sign/of_neg(a, prove()); 0 | false => 1 end;\nIo/pure(())"
    );
    if let Err(error) = typecheck(&below) {
        panic!("Int/sign/of_neg does not convert a `sign` under a guard below zero:\n{error}");
    }
}
