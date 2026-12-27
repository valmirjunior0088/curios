mod compare;
use compare::*;

mod cost;
use cost::*;

mod free_monoid;
use free_monoid::*;

mod nat;
pub use nat::nat_product_step;
use nat::*;

mod int;
use int::*;

mod scalar;
use scalar::*;

use {
    super::{ReduceError, Reducer},
    crate::{
        Build, Cost, FUSION_CAP, FreeMonoid, Fronts, Intrinsic, ListItems, Nat, Sequence, Subterm,
        Term, fronts, normalize_concat, peel_first_atom, peel_first_elem,
    },
    curios_num::{Binary, Floating},
};

pub fn reduce_intrinsic(
    reducer: &mut impl Reducer,
    intrinsic: &Intrinsic,
) -> Result<Subterm, ReduceError> {
    match intrinsic {
        Intrinsic::BoolType => Ok(Subterm::Intrinsic(Intrinsic::BoolType)),
        Intrinsic::Bool(value) => Ok(Subterm::Intrinsic(Intrinsic::Bool(*value))),
        Intrinsic::NatType => Ok(Subterm::Intrinsic(Intrinsic::NatType)),
        Intrinsic::Nat(Nat::Zero) => Ok(Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero))),
        Intrinsic::Nat(Nat::Succ(spine, inner)) => {
            let (floor, tail) = Nat::decompose(&reducer.reduce_forced(inner.clone())?);

            Ok(Term::unwrap_or_clone(Nat::rebuild(
                spine.clone() + floor,
                tail,
            )))
        }
        Intrinsic::ByteType => Ok(Subterm::Intrinsic(Intrinsic::ByteType)),
        Intrinsic::Byte(value) => Ok(Subterm::Intrinsic(Intrinsic::Byte(*value))),
        // A round trip through `Byte/of_nat` is the number it was handed — `Intrinsic::undone`, so a bound established in `Nat` survives the trip.
        Intrinsic::ByteToNat(inner) => {
            let inner = reducer.reduce_forced(inner.clone())?;
            if let Some(operand) = intrinsic.undone(&inner) {
                return reducer.reduce(operand.clone()).map(Term::unwrap_or_clone);
            }
            Ok(Subterm::Intrinsic(match &*inner {
                Subterm::Intrinsic(Intrinsic::Byte(value)) => {
                    Intrinsic::Nat(Nat::new(usize::from(*value)))
                }
                _ => Intrinsic::ByteToNat(inner),
            }))
        }
        // A proof unfolds to nothing, so nothing is folded: the byte reduces and the node stands, its type the whole of what it gives.
        Intrinsic::ByteBelow(byte) => Ok(Subterm::Intrinsic(Intrinsic::ByteBelow(
            reducer.reduce(byte.clone())?,
        ))),
        // A closed operand past the carrier is *left stuck* rather than masked. Masking would make this total by changing a value, which is the one thing a narrowing may not do; the `below` field states the domain instead, so a program that cannot prove its operand small does not compile rather than silently computing a different byte, and one that reaches a closed operand past it does so under a hypothesis stating the impossible, where no byte answers the narrowing.
        Intrinsic::NatToByte { nat, below } => {
            let nat = reducer.reduce_forced(nat.clone())?;
            if let Some(operand) = intrinsic.undone(&nat) {
                return reducer.reduce(operand.clone()).map(Term::unwrap_or_clone);
            }

            let byte = nat
                .as_nat()
                .and_then(|value| value.to_natural())
                .and_then(|value| u32::try_from(&value).ok())
                .and_then(|value| u8::try_from(value).ok());
            Ok(Subterm::Intrinsic(match byte {
                Some(value) => Intrinsic::Byte(value),
                None => Intrinsic::NatToByte {
                    nat,
                    below: below.clone(),
                },
            }))
        }
        Intrinsic::NatEql(left, right) => reduce_nat_compare(reducer, Relation::Equal, left, right),
        Intrinsic::NatAdd(left, right) => reduce_nat_sum(reducer, left, right),
        Intrinsic::NatSub(left, right) => reduce_nat_difference(reducer, left, right),
        Intrinsic::NatMul(left, right) => reduce_nat_product(reducer, left, right),
        Intrinsic::NatDiv {
            dividend,
            divisor,
            non_zero,
        } => reduce_nat_division(
            reducer,
            dividend,
            divisor,
            Half::Quotient,
            |dividend, divisor| Intrinsic::NatDiv {
                dividend,
                divisor,
                non_zero: non_zero.clone(),
            },
        ),
        Intrinsic::NatRem {
            dividend,
            divisor,
            non_zero,
        } => reduce_nat_division(
            reducer,
            dividend,
            divisor,
            Half::Remainder,
            |dividend, divisor| Intrinsic::NatRem {
                dividend,
                divisor,
                non_zero: non_zero.clone(),
            },
        ),
        Intrinsic::NatLe(left, right) => reduce_nat_compare(reducer, Relation::AtMost, left, right),
        // The bitwise operations and the shifts compute on unbounded ℕ, as the running program does: `and`, `or`, `xor` on the infinite binary expansion, `shl` as `· 2^n` and `shr` as `⌊·/2^n⌋`. The backend's i31 is a fast path that grows into a boxed magnitude, never a width that truncates. Past two literals each steps as its defining equation does and by nothing else, a law of one being a lemma of its subject in `/std`.
        Intrinsic::NatAnd(left, right) => reduce_nat_bitwise(reducer, Bitwise::And, left, right),
        Intrinsic::NatOr(left, right) => reduce_nat_bitwise(reducer, Bitwise::Or, left, right),
        Intrinsic::NatXor(left, right) => reduce_nat_bitwise(reducer, Bitwise::Xor, left, right),
        Intrinsic::NatPow(left, right) => reduce_nat_pow(reducer, left, right),
        Intrinsic::NatShl(left, right) => reduce_nat_shl(reducer, left, right),
        Intrinsic::NatShr(left, right) => reduce_nat_shr(reducer, left, right),
        Intrinsic::IntType => Ok(Subterm::Intrinsic(Intrinsic::IntType)),
        Intrinsic::Int(value) => Ok(Subterm::Intrinsic(Intrinsic::Int(value.clone()))),
        Intrinsic::IntEql(left, right) => reduce_int_compare(reducer, Relation::Equal, left, right),
        Intrinsic::IntAdd(left, right) => reduce_int_sum(reducer, left, right),
        Intrinsic::IntSub(left, right) => reduce_int_difference(reducer, left, right),
        Intrinsic::IntMul(left, right) => reduce_int_product(reducer, left, right),
        Intrinsic::IntDiv {
            dividend,
            divisor,
            non_zero,
        } => reduce_int_division(reducer, dividend, divisor, non_zero, Half::Quotient),
        Intrinsic::IntRem {
            dividend,
            divisor,
            non_zero,
        } => reduce_int_division(reducer, dividend, divisor, non_zero, Half::Remainder),
        Intrinsic::IntLe(left, right) => reduce_int_compare(reducer, Relation::AtMost, left, right),
        // The bitwise operations and the shifts compute on unbounded ℤ, as the running program does: `and`, `or`, `xor` on the infinite two's-complement expansion, `shl` as `· 2^n` and `shr` as the floor of a quotient by `2^n`. The backend's signed i31 is a fast path that grows into a boxed magnitude, never a width that truncates.
        Intrinsic::IntAnd(left, right) => reduce_int_bitwise(reducer, Bitwise::And, left, right),
        Intrinsic::IntOr(left, right) => reduce_int_bitwise(reducer, Bitwise::Or, left, right),
        Intrinsic::IntXor(left, right) => reduce_int_bitwise(reducer, Bitwise::Xor, left, right),
        Intrinsic::IntAbs(operand) => reduce_int_abs(reducer, operand),
        Intrinsic::IntShl(left, right) => reduce_int_shl(reducer, left, right),
        Intrinsic::IntShr(left, right) => reduce_int_shr(reducer, left, right),
        Intrinsic::FltType => Ok(Subterm::Intrinsic(Intrinsic::FltType)),
        Intrinsic::Flt(flt) => Ok(Subterm::Intrinsic(Intrinsic::Flt(*flt))),
        Intrinsic::FltAdd(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Flt(l + r),
            Intrinsic::FltAdd,
        ),
        Intrinsic::FltSub(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Flt(l - r),
            Intrinsic::FltSub,
        ),
        Intrinsic::FltMul(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Flt(l * r),
            Intrinsic::FltMul,
        ),
        Intrinsic::FltDiv(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Flt(l / r),
            Intrinsic::FltDiv,
        ),
        // `%` is C's `fmod` over binary64: the exact remainder `x - trunc(x / y) * y`, sign of the dividend, never a rounding — the value `curios-emit`'s `$flt/rem` helper computes.
        Intrinsic::FltRem(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Flt(l % r),
            Intrinsic::FltRem,
        ),
        Intrinsic::FltMin(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Flt(l.min(r)),
            Intrinsic::FltMin,
        ),
        Intrinsic::FltMax(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Flt(l.max(r)),
            Intrinsic::FltMax,
        ),
        Intrinsic::FltCopysign(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Flt(l.copysign(r)),
            Intrinsic::FltCopysign,
        ),
        Intrinsic::FltEql(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Bool(l.eql(r)),
            Intrinsic::FltEql,
        ),
        Intrinsic::FltLt(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Bool(l.lt(r)),
            Intrinsic::FltLt,
        ),
        Intrinsic::FltLe(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Bool(l.le(r)),
            Intrinsic::FltLe,
        ),
        Intrinsic::FltNeg(inner) => reduce_flt_unary(
            reducer,
            inner,
            |v| Some(Intrinsic::Flt(-v)),
            Intrinsic::FltNeg,
        ),
        Intrinsic::FltAbs(inner) => reduce_flt_unary(
            reducer,
            inner,
            |v| Some(Intrinsic::Flt(v.abs())),
            Intrinsic::FltAbs,
        ),
        Intrinsic::FltSqrt(inner) => reduce_flt_unary(
            reducer,
            inner,
            |v| Some(Intrinsic::Flt(v.sqrt())),
            Intrinsic::FltSqrt,
        ),
        Intrinsic::FltRoundIntegral(whole, inner) => reduce_flt_unary(
            reducer,
            inner,
            |v| Some(Intrinsic::Flt(v.round_integral(*whole))),
            |inner| Intrinsic::FltRoundIntegral(*whole, inner),
        ),
        // The two reinterpretations, whose round-trip laws are theorems of the model rather than a postulate: every one of the 2⁶⁴ bit patterns is a distinct float, so `of_le_bytes(to_le_bytes(x))` is `x` for every `x` and `to_le_bytes(of_le_bytes(b))` is `b` for every eight-byte `b`. Each reduces back through the other — `Intrinsic::undone` — the decoding's own bound stating the eight bytes.
        Intrinsic::FltToLeBytes(inner) => {
            let inner = reducer.reduce_forced(inner.clone())?;
            if let Some(operand) = intrinsic.undone(&inner) {
                return reducer.reduce(operand.clone()).map(Term::unwrap_or_clone);
            }

            Ok(Subterm::Intrinsic(match inner.as_flt() {
                Some(value) => Intrinsic::Bytes(value.to_le_bytes()),
                None => Intrinsic::FltToLeBytes(inner),
            }))
        }
        Intrinsic::FltOfLeBytes { bytes, eight_bytes } => {
            let bytes = reducer.reduce_forced(bytes.clone())?;

            // Decoding what `Flt/to_le_bytes` wrote is the float it was given — `Intrinsic::undone`.
            if let Some(operand) = intrinsic.undone(&bytes) {
                return reducer.reduce(operand.clone()).map(Term::unwrap_or_clone);
            }

            let folded = match &*bytes {
                Subterm::Intrinsic(Intrinsic::Bytes(packed)) => {
                    Floating::of_le_bytes(packed).ok().map(Intrinsic::Flt)
                }
                _ => None,
            };

            Ok(Subterm::Intrinsic(match folded {
                Some(intrinsic) => intrinsic,
                None => Intrinsic::FltOfLeBytes {
                    bytes,
                    eight_bytes: eight_bytes.clone(),
                },
            }))
        }
        // The conversions preserve the number, never the bits — a bit view belongs to explicit `Bytes` casts. `Int/of_nat` is total: ℕ embeds in ℤ, and both are unbounded here and at run time.
        Intrinsic::NatToInt(inner) => reduce_nat_to_int(reducer, inner),
        // Into `Flt` the conversions are total and take no proof: rounding is the canonical extension of the embedding, forced by the structure the way monus is for `Nat/sub`, and a magnitude past the largest finite value answers the infinity.
        Intrinsic::NatToFlt(inner) => reduce_nat_unary(
            reducer,
            inner,
            |v| Some(Intrinsic::Flt(Floating::of_natural(&v.to_natural()?))),
            Intrinsic::NatToFlt,
        ),
        Intrinsic::IntToNat { int, non_neg } => reduce_int_to_nat(reducer, int, non_neg),
        Intrinsic::IntToFlt(inner) => reduce_int_unary(
            reducer,
            inner,
            |v| Some(Intrinsic::Flt(Floating::of_integer(&v))),
            Intrinsic::IntToFlt,
        ),
        // The two narrowings truncate toward zero and answer the *exact* unbounded natural or integer: `to_nat(3.0e9)` is `3000000000`, which the running program holds as a boxed magnitude. Outside the domain each bound states, the model declines and the neutral is rebuilt, carrying the proof it was handed.
        Intrinsic::FltToNat { flt, non_neg } => reduce_flt_unary(
            reducer,
            flt,
            |v| Some(Intrinsic::Nat(Nat::new(v.to_natural().ok()?))),
            |flt| Intrinsic::FltToNat {
                flt,
                non_neg: non_neg.clone(),
            },
        ),
        Intrinsic::FltToInt { flt, finite } => reduce_flt_unary(
            reducer,
            flt,
            |v| Some(Intrinsic::Int(v.to_integer().ok()?)),
            |flt| Intrinsic::FltToInt {
                flt,
                finite: finite.clone(),
            },
        ),
        Intrinsic::BytesType => Ok(Subterm::Intrinsic(Intrinsic::BytesType)),
        Intrinsic::Bytes(run) => Ok(Subterm::Intrinsic(Intrinsic::Bytes(run.clone()))),
        Intrinsic::BytesLen(bytes) => {
            let bytes = reducer.reduce_forced(bytes.clone())?;
            // A value read whole is counted by folding its spine, without a `Bytes/length` rebuilt per operand and handed back to the reducer, which would re-walk every sub-spine of a deep concatenation.
            if let Some(total) = FreeMonoid::Bytes.measure(&bytes) {
                return Ok(Subterm::Intrinsic(Intrinsic::Nat(Nat::new(total))));
            }
            // `length`'s own steps, `length([h, ..t])` being `length(t) + 1`, taken together over the generators the value opens with. Past them it is stuck: that a length is a sum over a concatenation, and what a fill's or a window's is, are lemmas of `/std`'s `Bytes`.
            match Sequence::Bytes.counted(&bytes) {
                Some((count, rest)) => reducer
                    .reduce(Term::intrinsic(Intrinsic::nat_add(
                        Term::intrinsic(Intrinsic::bytes_len(rest)),
                        Term::intrinsic(Intrinsic::Nat(Nat::new(count))),
                    )))
                    .map(Term::unwrap_or_clone),
                None => Ok(Subterm::Intrinsic(Intrinsic::bytes_len(bytes))),
            }
        }
        Intrinsic::BytesEql(left, right) => {
            let left = reducer.reduce_forced(left.clone())?;
            let right = reducer.reduce_forced(right.clone())?;

            // Equality's own steps over two values read together from their fronts: two ends are equal, a generator and an end are not, and two generators are the bytes' own comparison before that of what follows them, `eql([h, ..a], [k, ..b])` being `h == k && eql(a, b)`, two literal bytes compared here. Where neither a generator nor an end is read off both it is stuck, a value against itself as any other: that every run equals itself is a lemma of `/std`'s `Bytes`, by induction.
            let read = fronts(&Sequence::Bytes, &left, &right, false, &mut |cost| {
                reducer.spend(cost)
            })?;
            match read {
                Fronts::Equal => Ok(Subterm::Intrinsic(Intrinsic::Bool(true))),
                Fronts::Apart => Ok(Subterm::Intrinsic(Intrinsic::Bool(false))),
                Fronts::Rest(left, right) => reducer
                    .reduce(Term::intrinsic(Intrinsic::bytes_eql(left, right)))
                    .map(Term::unwrap_or_clone),
                Fronts::Heads { heads, tails } => {
                    let heads = Intrinsic::nat_eql(
                        Term::intrinsic(Intrinsic::ByteToNat(heads.0)),
                        Term::intrinsic(Intrinsic::ByteToNat(heads.1)),
                    );
                    let tails = Intrinsic::bytes_eql(tails.0, tails.1);
                    reducer
                        .reduce(Term::conjoined(
                            Term::intrinsic(heads),
                            Term::intrinsic(tails),
                        ))
                        .map(Term::unwrap_or_clone)
                }
                Fronts::Operands { .. } | Fronts::Undecided => {
                    Ok(Subterm::Intrinsic(Intrinsic::BytesEql(left, right)))
                }
            }
        }
        Intrinsic::BytesGet {
            bytes,
            index,
            in_range,
        } => {
            let bytes = reducer.reduce_forced(bytes.clone())?;
            let index_reduced = reducer.reduce_forced(index.clone())?;
            let i = as_index(&index_reduced);
            // A concrete index into a literal run. One past its end is past the domain `in_range` states, which only a hypothesis stating the impossible reaches, and no byte answers it: the read stays stuck.
            if let (Subterm::Intrinsic(Intrinsic::Bytes(run)), Some(i)) = (&*bytes, i) {
                return Ok(element_of_run(run, i).unwrap_or_else(|| {
                    Subterm::Intrinsic(Intrinsic::bytes_get(
                        bytes.clone(),
                        index_reduced.clone(),
                        in_range.clone(),
                    ))
                }));
            }
            // The cons head's generator: `get(append(0x[], k), 0) = k` — the base case of the cons-peel below, and the partner of `BytesSlice`'s rules. Without it the peel's symbolic head chunk is this same `append(0x[], k)`, so the `0`-index step would rebuild the redex it came from until the budget exhausted.
            if let Subterm::Intrinsic(Intrinsic::BytesAppend {
                bytes: base,
                element,
            }) = &*bytes
                && let Subterm::Intrinsic(Intrinsic::Bytes(b)) = &**base
                && b.is_empty()
                && let Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)) = &*index_reduced
            {
                return reducer.reduce(element.clone()).map(Term::unwrap_or_clone);
            }
            // An index into a value measured whole is a window of one, placed by counting: the run holding it narrowed to that generator.
            match FreeMonoid::Bytes.window(
                reducer,
                &bytes,
                &index_reduced,
                &Term::intrinsic(Intrinsic::Nat(Nat::new(1usize))),
                bytes_piece,
            )? {
                Some(Windowed::Parts(parts)) => {
                    if let [only] = parts.as_slice()
                        && let Some(generator) = FreeMonoid::Bytes.single_generator(only)
                    {
                        return reducer.reduce(generator).map(Term::unwrap_or_clone);
                    }
                }
                // Past the operand's end: as a literal run's, stuck.
                Some(Windowed::Past) => {
                    return Ok(Subterm::Intrinsic(Intrinsic::bytes_get(
                        bytes.clone(),
                        index_reduced.clone(),
                        in_range.clone(),
                    )));
                }
                None => {}
            }
            // A get over a cons spine peels one generator per `0`/`succ` index step: `get(cons(h, t), 0) = h` and `get(cons(h, t), succ k) = get(t, k)`.
            if let Some((head, tail)) = peel_first_atom(&bytes) {
                match &*index_reduced {
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)) => {
                        let zero = Term::intrinsic(Intrinsic::Nat(Nat::Zero));
                        return reducer
                            .reduce(Term::intrinsic(Intrinsic::bytes_get(
                                head,
                                zero,
                                in_range.clone(),
                            )))
                            .map(Term::unwrap_or_clone);
                    }
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(..))) => {
                        let one = Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
                        let prev = Term::intrinsic(Intrinsic::nat_sub(index_reduced.clone(), one));
                        return reducer
                            .reduce(Term::intrinsic(Intrinsic::bytes_get(
                                tail,
                                prev,
                                in_range.clone(),
                            )))
                            .map(Term::unwrap_or_clone);
                    }
                    _ => {}
                }
            }
            Ok(Subterm::Intrinsic(Intrinsic::bytes_get(
                bytes,
                index_reduced,
                in_range.clone(),
            )))
        }
        Intrinsic::BytesSlice {
            bytes,
            start,
            length,
            within,
        } => {
            let bytes = reducer.reduce_forced(bytes.clone())?;
            let start_reduced = reducer.reduce_forced(start.clone())?;
            let length_reduced = reducer.reduce_forced(length.clone())?;
            // A window past the operand's end is past the domain `within` states, which only a hypothesis stating the impossible reaches, and no run answers it: the slice stays stuck.
            let stuck = |bytes: &Term, start: &Term, length: &Term| {
                Subterm::Intrinsic(Intrinsic::bytes_slice(
                    bytes.clone(),
                    start.clone(),
                    length.clone(),
                    within.clone(),
                ))
            };
            // A window of no generators is the empty run, whatever it is cut from and wherever: `slice`'s own step on its count, taken before the value is read. It lets a codepoint take collapse its zero-width base (`take 0`) to the empty string even over a symbolic cons. That the window of a whole value is the value is a lemma of `/std`'s `Bytes`, by induction.
            if Nat::is_zero(&length_reduced) {
                return Ok(Subterm::Intrinsic(Intrinsic::Bytes(Binary::empty())));
            }
            let s = as_index(&start_reduced);
            let n = as_index(&length_reduced);
            // A concrete slice of a literal run.
            if let (Subterm::Intrinsic(Intrinsic::Bytes(run)), Some(s), Some(n)) = (&*bytes, s, n) {
                return Ok(match s.checked_add(n).and_then(|e| run.slice(s, e)) {
                    Some(slice) => Subterm::Intrinsic(Intrinsic::Bytes(slice)),
                    None => stuck(&bytes, &start_reduced, &length_reduced),
                });
            }
            // A window over a value measured whole, placed by counting.
            match FreeMonoid::Bytes.window(
                reducer,
                &bytes,
                &start_reduced,
                &length_reduced,
                bytes_piece,
            )? {
                Some(Windowed::Parts(parts)) => {
                    return reducer
                        .reduce(Term::intrinsic(Intrinsic::bytes_concat(parts)))
                        .map(Term::unwrap_or_clone);
                }
                Some(Windowed::Past) => {
                    return Ok(stuck(&bytes, &start_reduced, &length_reduced));
                }
                None => {}
            }
            // A slice over a cons spine peels one generator per `0`/`succ` boundary step — the reduction partner of the `0x[c, ..t]` cons `/std/Str/Valid`'s proofs walk:  `slice(cons(h, t), 0, succ n) = h ++ slice(t, 0, n)`  and  `slice(cons(h, t), succ s, n) = slice(t, s, n)`.
            //
            // Advancing the start leaves the length alone: the count is invariant under peeling the base, so nothing about the window has to be recomputed to move it.
            if let Some((head, tail)) = peel_first_atom(&bytes) {
                let dec = |n: &Term| {
                    let one = Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
                    Term::intrinsic(Intrinsic::nat_sub(n.clone(), one))
                };
                match (&*start_reduced, &*length_reduced) {
                    (
                        Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)),
                        Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(..))),
                    ) => {
                        let zero = Term::intrinsic(Intrinsic::Nat(Nat::Zero));
                        let rest = Term::intrinsic(Intrinsic::bytes_slice(
                            tail,
                            zero,
                            dec(&length_reduced),
                            within.clone(),
                        ));
                        let consed = Term::intrinsic(Intrinsic::bytes_concat([head, rest]));
                        return reducer.reduce(consed).map(Term::unwrap_or_clone);
                    }
                    (Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(..))), _) => {
                        let sliced = Term::intrinsic(Intrinsic::bytes_slice(
                            tail,
                            dec(&start_reduced),
                            length_reduced.clone(),
                            within.clone(),
                        ));
                        return reducer.reduce(sliced).map(Term::unwrap_or_clone);
                    }
                    _ => {}
                }
            }
            Ok(Subterm::Intrinsic(Intrinsic::bytes_slice(
                bytes,
                start_reduced,
                length_reduced,
                within.clone(),
            )))
        }
        Intrinsic::BytesAppend { bytes, element } => {
            let bytes = reducer.reduce_forced(bytes.clone())?;
            // A concrete generator is a literal `Byte`, taken as the runtime's packed-`i8` store and the optimizer's `as u8` take it. A symbolic operand reads as no generator, so it is never truncated into a run.
            let element = reducer.reduce_forced(element.clone())?;
            if let Subterm::Intrinsic(Intrinsic::Bytes(run)) = &*bytes {
                if let Some(generator) = Generator::read(&element) {
                    // Twice the whole rebuilt value: an append copies the packed payload out and then copies the extended run into a fresh buffer. Appending one generator therefore costs the length of everything appended so far, twice — which is the shape that makes a naive accumulation quadratic, and the reason it is charged rather than treated as an increment. Charged before the copy, which is why the generator is read first.
                    reducer.spend(Cost::packed_bytes(run.len() as u64 + 1).saturating_mul(2))?;

                    return Ok(Subterm::Intrinsic(Intrinsic::Bytes(
                        generator.appended_to(run),
                    )));
                }
                // A symbolic byte after nothing is the value of that one generator, which no literal spells.
                if run.is_empty() {
                    return Ok(Subterm::Intrinsic(Intrinsic::bytes_append(bytes, element)));
                }
            }

            // `append(b, k)` is `b` before the one generator `k`, by its definition, so an append is no form of its own past the one above.
            let one = Term::intrinsic(Intrinsic::bytes_append(
                Term::intrinsic(Intrinsic::Bytes(Binary::empty())),
                element,
            ));
            reducer
                .reduce(Term::intrinsic(Intrinsic::bytes_concat([bytes, one])))
                .map(Term::unwrap_or_clone)
        }
        Intrinsic::BytesConcat { operands } => {
            let reduced: Vec<Term> = operands
                .iter()
                .map(|e| reducer.reduce_forced(e.clone()))
                .collect::<Result<_, _>>()?;
            // Normalise as the definition on the first operand computes — read away the empty operands it reads away (so `concat(0x[], a)` is `a`, and `concat(a, 0x[])` where `a` is read whole), fuse an all-literal survivor set with `Binary::concat`, collapse a lone operand; see `normalize_concat`.
            //
            // A run past `FUSION_CAP` declines to lend itself, so the concatenation keeps its node instead of copying both operands into a third.
            // The reduced operand vector, and the survivor vector the normalizer filters out of it — two collections whose length is the operand count, charged together before either exists.
            reducer.spend(Cost::collection(reduced.len() as u64).saturating_mul(2))?;

            normalize_concat(
                reduced,
                |operand: &Term| match &**operand {
                    Subterm::Intrinsic(Intrinsic::Bytes(bytes)) if bytes.len() <= FUSION_CAP => {
                        Some(bytes)
                    }
                    _ => None,
                },
                |operand| FreeMonoid::Bytes.whole(operand),
                |runs| {
                    Ok(Subterm::Intrinsic(Intrinsic::Bytes(bytes_fused(
                        reducer, &runs,
                    )?)))
                },
                |kept| Subterm::Intrinsic(Intrinsic::BytesConcat { operands: kept }),
            )
        }
        Intrinsic::BytesReplicate { count, atom } => {
            let count = reducer.reduce_forced(count.clone())?;
            let atom = reducer.reduce_forced(atom.clone())?;

            // A fill of nought is the empty run whatever its byte, which nothing of it reads: `replicate`'s first equation, as a successor count's, `replicate(n + 1, a)` being `[a, ..replicate(n, a)]`, is the second, which the readers of a front take.
            if Nat::is_zero(&count) {
                return Ok(Subterm::Intrinsic(Intrinsic::Bytes(Binary::empty())));
            }
            if let Some(n) = as_index(&count)
                && let Some(generator) = Generator::read(&atom)
            {
                // The payload the fill materializes, charged before it exists. This is the one construction here whose size an *operand names* rather than an operand carrying it, so a count the program computed is exactly what has to be priced — the budget is the whole of what stands between a fill and the machine.
                reducer.spend(Cost::packed_bytes(n as u64))?;

                return Ok(Subterm::Intrinsic(Intrinsic::Bytes(
                    generator.replicated(n),
                )));
            }

            Ok(Subterm::Intrinsic(Intrinsic::bytes_replicate(count, atom)))
        }
        // A type former is its own weak-head form, as a nominal family's application is: its operand is a term of its own, reduced where something reads it, so a type is held as it was written, `List(Names())`.
        Intrinsic::ListType(elem) => Ok(Subterm::Intrinsic(Intrinsic::ListType(elem.clone()))),
        Intrinsic::List {
            element: elem,
            items: elems,
        } => {
            let elem = reducer.reduce(elem.clone())?;
            // Items each their own weak-head form by their shape are what reducing them hands back, so the window is kept and nothing is built.
            if elems.is_settled() {
                reducer.spend(Cost::NOTHING)?;
                return Ok(Subterm::Intrinsic(Intrinsic::List {
                    element: elem,
                    items: elems.clone(),
                }));
            }
            reducer.spend(Cost::collection(elems.len() as u64))?;
            let elems = elems
                .iter()
                .map(|e| reducer.reduce(e.clone()))
                .collect::<Result<Vec<_>, _>>()?;
            Ok(Subterm::Intrinsic(Intrinsic::List {
                element: elem,
                items: elems.into(),
            }))
        }
        Intrinsic::ListLen {
            element: type_,
            list,
        } => {
            let type_ = reducer.reduce(type_.clone())?;
            let list = reducer.reduce_forced(list.clone())?;
            if let Some(total) = FreeMonoid::List.measure(&list) {
                return Ok(Subterm::Intrinsic(Intrinsic::Nat(Nat::new(total))));
            }
            // `length`'s own steps over the elements the list opens with, as `BytesLen`'s. Past them it is stuck: that a length is a sum over a concatenation, and that a map, an update and a window keep or state one, are lemmas of `/std`'s `List`.
            match Sequence::List(type_.clone()).counted(&list) {
                Some((count, rest)) => reducer
                    .reduce(Term::intrinsic(Intrinsic::nat_add(
                        Term::intrinsic(Intrinsic::list_len(type_, rest)),
                        Term::intrinsic(Intrinsic::Nat(Nat::new(count))),
                    )))
                    .map(Term::unwrap_or_clone),
                None => Ok(Subterm::Intrinsic(Intrinsic::list_len(type_, list))),
            }
        }
        Intrinsic::ListGet {
            element: type_,
            list,
            index,
            in_range,
        } => {
            let type_ = reducer.reduce(type_.clone())?;
            let list = reducer.reduce_forced(list.clone())?;
            let index_reduced = reducer.reduce_forced(index.clone())?;
            let i = as_index(&index_reduced);
            // A concrete index into a literal run, and one past its end stuck, as `BytesGet`'s is.
            if let (
                Subterm::Intrinsic(Intrinsic::List {
                    element: _,
                    items: elems,
                }),
                Some(i),
            ) = (&*list, i)
            {
                return Ok(match elems.get(i).cloned().map(Term::unwrap_or_clone) {
                    Some(elem) => elem,
                    None => Subterm::Intrinsic(Intrinsic::list_get(
                        type_.clone(),
                        list.clone(),
                        index_reduced.clone(),
                        in_range.clone(),
                    )),
                });
            }
            // An index into a value measured whole is a window of one, placed by counting, as `BytesGet`'s is.
            match FreeMonoid::List.window(
                reducer,
                &list,
                &index_reduced,
                &Term::intrinsic(Intrinsic::Nat(Nat::new(1usize))),
                |piece| list_piece(&type_, piece),
            )? {
                Some(Windowed::Parts(parts)) => {
                    if let [only] = parts.as_slice()
                        && let Some(generator) = FreeMonoid::List.single_generator(only)
                    {
                        return reducer.reduce(generator).map(Term::unwrap_or_clone);
                    }
                }
                Some(Windowed::Past) => {
                    return Ok(Subterm::Intrinsic(Intrinsic::list_get(
                        type_.clone(),
                        list.clone(),
                        index_reduced.clone(),
                        in_range.clone(),
                    )));
                }
                None => {}
            }
            if let Some((head, tail)) = peel_first_elem(&list) {
                match &*index_reduced {
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)) => {
                        return Ok(Term::unwrap_or_clone(head));
                    }
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(..))) => {
                        let one = Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
                        let prev = Term::intrinsic(Intrinsic::nat_sub(index_reduced.clone(), one));
                        return reducer
                            .reduce(Term::intrinsic(Intrinsic::list_get(
                                type_,
                                tail,
                                prev,
                                in_range.clone(),
                            )))
                            .map(Term::unwrap_or_clone);
                    }
                    _ => {}
                }
            }
            Ok(Subterm::Intrinsic(Intrinsic::list_get(
                type_,
                list,
                index_reduced,
                in_range.clone(),
            )))
        }
        Intrinsic::ListSet {
            element: type_,
            list,
            index,
            item,
            in_range,
        } => {
            let type_ = reducer.reduce(type_.clone())?;
            let list = reducer.reduce_forced(list.clone())?;
            let index_reduced = reducer.reduce_forced(index.clone())?;
            let i = as_index(&index_reduced);
            // A concrete index into a literal run writes the element there, and one past its end is stuck, as `get`'s read is.
            if let (
                Subterm::Intrinsic(Intrinsic::List {
                    element: list_elem,
                    items: elems,
                }),
                Some(i),
            ) = (&*list, i)
            {
                if i < elems.len() {
                    // A rebuilt run is charged whole, as an append's is.
                    reducer.spend(Cost::collection(elems.len() as u64))?;
                    let mut elems = elems.to_vec();
                    elems[i] = item.clone();
                    return reducer
                        .reduce(Term::intrinsic(Intrinsic::List {
                            element: list_elem.clone(),
                            items: elems.into(),
                        }))
                        .map(Term::unwrap_or_clone);
                }
                return Ok(Subterm::Intrinsic(Intrinsic::list_set(
                    type_,
                    list,
                    index_reduced,
                    item.clone(),
                    in_range.clone(),
                )));
            }
            // An index into a value measured whole is written into the run that holds it, found by counting, and each concatenation that run stands in is rebuilt around it, its other operands kept.
            match as_natural(&index_reduced)
                .and_then(|index| FreeMonoid::List.holding(&list, &index))
            {
                Some(Ok(held)) => {
                    let mut rebuilt = Term::intrinsic(Intrinsic::list_set(
                        type_.clone(),
                        held.run.clone(),
                        Term::intrinsic(Intrinsic::Nat(Nat::new(held.at))),
                        item.clone(),
                        in_range.clone(),
                    ));
                    for (operands, at) in held.levels.into_iter().rev() {
                        reducer.spend(Cost::collection(operands.len() as u64))?;
                        let mut operands = operands.to_vec();
                        operands[at] = rebuilt;
                        rebuilt = Term::intrinsic(Intrinsic::list_concat(type_.clone(), operands));
                    }
                    return reducer.reduce(rebuilt).map(Term::unwrap_or_clone);
                }
                // Past its end, stuck, as a literal run's is.
                Some(Err(_)) => {
                    return Ok(Subterm::Intrinsic(Intrinsic::list_set(
                        type_,
                        list,
                        index_reduced,
                        item.clone(),
                        in_range.clone(),
                    )));
                }
                None => {}
            }
            // A cons is written by its index's form, `set([h, ..t], 0, x) = [x, ..t]` and `set([h, ..t], i + 1, x) = [h, ..set(t, i, x)]`, under the same bound, so an induction over the list reduces through an update as it does through a read.
            if let Some((head, tail)) = peel_first_elem(&list) {
                let rebuilt = match &*index_reduced {
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)) => Some(Intrinsic::list_concat(
                        type_.clone(),
                        [
                            Term::intrinsic(Intrinsic::List {
                                element: type_.clone(),
                                items: vec![item.clone()].into(),
                            }),
                            tail,
                        ],
                    )),
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(..))) => {
                        let one = Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
                        let prev = Term::intrinsic(Intrinsic::nat_sub(index_reduced.clone(), one));
                        Some(Intrinsic::list_concat(
                            type_.clone(),
                            [
                                Term::intrinsic(Intrinsic::List {
                                    element: type_.clone(),
                                    items: vec![head].into(),
                                }),
                                Term::intrinsic(Intrinsic::list_set(
                                    type_.clone(),
                                    tail,
                                    prev,
                                    item.clone(),
                                    in_range.clone(),
                                )),
                            ],
                        ))
                    }
                    _ => None,
                };
                if let Some(rebuilt) = rebuilt {
                    return reducer
                        .reduce(Term::intrinsic(rebuilt))
                        .map(Term::unwrap_or_clone);
                }
            }
            Ok(Subterm::Intrinsic(Intrinsic::list_set(
                type_,
                list,
                index_reduced,
                item.clone(),
                in_range.clone(),
            )))
        }
        Intrinsic::ListSlice {
            element: type_,
            list,
            start,
            length,
            within,
        } => {
            let type_ = reducer.reduce(type_.clone())?;
            let list = reducer.reduce_forced(list.clone())?;
            let start_reduced = reducer.reduce_forced(start.clone())?;
            let length_reduced = reducer.reduce_forced(length.clone())?;
            // A window of no elements is the empty list, whatever it is cut from and wherever: `slice`'s own step on its count, and the base case the cons peel below bottoms out on. That the window of a whole list is the list is a lemma of `/std`'s `List`, by induction.
            if Nat::is_zero(&length_reduced) {
                return Ok(Subterm::Intrinsic(Intrinsic::List {
                    element: type_.clone(),
                    items: Vec::new().into(),
                }));
            }
            let s = as_index(&start_reduced);
            let n = as_index(&length_reduced);
            // A concrete slice of a literal run.
            if let (
                Subterm::Intrinsic(Intrinsic::List {
                    element: _,
                    items: elems,
                }),
                Some(s),
                Some(n),
            ) = (&*list, s, n)
            {
                return match s.checked_add(n).and_then(|e| elems.get(s..e)) {
                    Some(slice) => {
                        reducer.spend(Cost::collection(slice.len() as u64))?;

                        Ok(Subterm::Intrinsic(Intrinsic::List {
                            element: type_.clone(),
                            items: slice.to_vec().into(),
                        }))
                    }
                    // Past its end, stuck, as `BytesSlice`'s is.
                    None => Ok(Subterm::Intrinsic(Intrinsic::list_slice(
                        type_.clone(),
                        list.clone(),
                        start_reduced.clone(),
                        length_reduced.clone(),
                        within.clone(),
                    ))),
                };
            }
            // A window over a value measured whole, placed by counting.
            match FreeMonoid::List.window(
                reducer,
                &list,
                &start_reduced,
                &length_reduced,
                |piece| list_piece(&type_, piece),
            )? {
                Some(Windowed::Parts(parts)) => {
                    return reducer
                        .reduce(Term::intrinsic(Intrinsic::list_concat(type_, parts)))
                        .map(Term::unwrap_or_clone);
                }
                Some(Windowed::Past) => {
                    return Ok(Subterm::Intrinsic(Intrinsic::list_slice(
                        type_.clone(),
                        list.clone(),
                        start_reduced.clone(),
                        length_reduced.clone(),
                        within.clone(),
                    )));
                }
                None => {}
            }
            // A slice over a cons spine peels one element per `0`/`succ` boundary step, the `List` twin of `BytesSlice`'s element peel: `slice(cons(h, t), 0, succ n) = [h] ++ slice(t, 0, n)`  and  `slice(cons(h, t), succ s, n) = slice(t, s, n)` — the count riding through the second untouched.
            if let Some((head, tail)) = peel_first_elem(&list) {
                let dec = |n: &Term| {
                    let one = Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
                    Term::intrinsic(Intrinsic::nat_sub(n.clone(), one))
                };
                match (&*start_reduced, &*length_reduced) {
                    (
                        Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)),
                        Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(..))),
                    ) => {
                        let zero = Term::intrinsic(Intrinsic::Nat(Nat::Zero));
                        let rest = Term::intrinsic(Intrinsic::list_slice(
                            type_.clone(),
                            tail,
                            zero,
                            dec(&length_reduced),
                            within.clone(),
                        ));
                        let head_singleton: Term = Subterm::Intrinsic(Intrinsic::List {
                            element: type_.clone(),
                            items: vec![head].into(),
                        })
                        .into();
                        let consed =
                            Term::intrinsic(Intrinsic::list_concat(type_, [head_singleton, rest]));
                        return reducer.reduce(consed).map(Term::unwrap_or_clone);
                    }
                    (Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(..))), _) => {
                        let sliced = Term::intrinsic(Intrinsic::list_slice(
                            type_,
                            tail,
                            dec(&start_reduced),
                            length_reduced.clone(),
                            within.clone(),
                        ));
                        return reducer.reduce(sliced).map(Term::unwrap_or_clone);
                    }
                    _ => {}
                }
            }
            Ok(Subterm::Intrinsic(Intrinsic::list_slice(
                type_,
                list,
                start_reduced,
                length_reduced,
                within.clone(),
            )))
        }
        Intrinsic::ListAppend {
            element: type_,
            list,
            item: elem,
        } => {
            let type_ = reducer.reduce(type_.clone())?;
            let list = reducer.reduce_forced(list.clone())?;
            let elem = reducer.reduce(elem.clone())?;
            match Term::unwrap_or_clone(list) {
                Subterm::Intrinsic(Intrinsic::List {
                    element: list_elem,
                    items: elems,
                }) => {
                    // Growing a vector reallocates it, so the whole extended run is charged rather than the one slot appended — the same reason `BytesAppend` charges its whole rebuilt value.
                    reducer.spend(Cost::collection(elems.len() as u64 + 1))?;
                    let mut grown = elems.to_vec();
                    grown.push(elem);

                    Ok(Subterm::Intrinsic(Intrinsic::List {
                        element: list_elem,
                        items: grown.into(),
                    }))
                }
                // `append(l, x)` is `l` before the one element `x`, by its definition, so an append over anything but a literal is that concatenation.
                list => {
                    let one = Term::intrinsic(Intrinsic::List {
                        element: type_.clone(),
                        items: vec![elem].into(),
                    });
                    reducer
                        .reduce(Term::intrinsic(Intrinsic::list_concat(
                            type_,
                            [Term::from(list), one],
                        )))
                        .map(Term::unwrap_or_clone)
                }
            }
        }
        Intrinsic::ListConcat {
            element: type_,
            operands,
        } => {
            let type_ = reducer.reduce(type_.clone())?;
            let reduced: Vec<Term> = operands
                .iter()
                .map(|e| reducer.reduce_forced(e.clone()))
                .collect::<Result<_, _>>()?;
            // The `List` twin of `BytesConcat` normalisation: read away the empty lists the definition on the first operand reads away, fuse an all-literal survivor set into one flattened literal, collapse a lone operand; see `normalize_concat`.
            // A run past `FUSION_CAP` declines to lend itself, exactly as on the `Bytes` side, so a growing accumulation stops flattening its element vector into a longer one every step.
            fn literal(operand: &Term) -> Option<&ListItems<Term>> {
                match &**operand {
                    Subterm::Intrinsic(Intrinsic::List {
                        element: _,
                        items: elems,
                    }) if elems.len() <= FUSION_CAP => Some(elems),
                    _ => None,
                }
            }
            reducer.spend(Cost::collection(reduced.len() as u64).saturating_mul(2))?;

            normalize_concat(
                reduced,
                literal,
                |operand| FreeMonoid::List.whole(operand),
                |runs| {
                    // One flattened vector of every operand's elements, each a retained reference rather than a rebuilt term — so this is the collection row and not the term row, and the elements it clones are reference-count bumps.
                    let slots = runs
                        .iter()
                        .map(|run| run.len() as u64)
                        .fold(0u64, u64::saturating_add);
                    reducer.spend(Cost::collection(slots))?;

                    Ok(Subterm::Intrinsic(Intrinsic::List {
                        element: type_.clone(),
                        items: runs.into_iter().flatten().cloned().collect(),
                    }))
                },
                |kept| Subterm::Intrinsic(Intrinsic::list_concat(type_.clone(), kept)),
            )
        }
        // `map` by its own steps: a literal run is its elements each through `f`, and a list that opens with elements is their images before the image of what follows them, `map([h, ..t], f)` being `[f(h), ..map(t, f)]`. Past them it is stuck, so there is no unfold of a variable: that a map distributes over a concatenation whose first operand is standing, and that mapping the identity changes nothing, are lemmas of `/std`'s `List`.
        Intrinsic::ListMap {
            from: a,
            to: b,
            list,
            function: f,
        } => {
            let a = reducer.reduce(a.clone())?;
            let b = reducer.reduce(b.clone())?;
            let list = reducer.reduce_forced(list.clone())?;
            let f = reducer.reduce(f.clone())?;
            let image = |items: Vec<Term>| {
                Term::intrinsic(Intrinsic::List {
                    element: b.clone(),
                    items: items
                        .into_iter()
                        .map(|item| Term::apply(f.clone(), [item]))
                        .collect(),
                })
            };
            if let Subterm::Intrinsic(Intrinsic::List { items, .. }) = &*list {
                return reducer
                    .reduce(image(items.to_vec()))
                    .map(Term::unwrap_or_clone);
            }
            match Sequence::List(a.clone()).counted(&list) {
                Some((count, rest)) => {
                    // The image of the elements read, one term each beside the node that holds them.
                    charge_items(reducer, &count)?;
                    let items = Sequence::items(&list);
                    let rest =
                        Term::intrinsic(Intrinsic::list_map(a.clone(), b.clone(), rest, f.clone()));
                    reducer
                        .reduce(Term::intrinsic(Intrinsic::list_concat(
                            b.clone(),
                            [image(items), rest],
                        )))
                        .map(Term::unwrap_or_clone)
                }
                None => Ok(Subterm::Intrinsic(Intrinsic::list_map(a, b, list, f))),
            }
        }
        // A left fold by its own steps: a literal run applies `f` element by element from the left, and a list that opens with elements folds them into the accumulator before what follows them, `fold([h, ..t], z, f)` being `fold(t, f(h, z), f)`. Past them it is stuck: that a fold threads through a concatenation whose first operand is standing is a lemma of `/std`'s `List`.
        Intrinsic::ListFold {
            element,
            result,
            list,
            init,
            function,
        } => {
            let element = reducer.reduce(element.clone())?;
            let result = reducer.reduce(result.clone())?;
            let list = reducer.reduce_forced(list.clone())?;
            let init = reducer.reduce(init.clone())?;
            let function = reducer.reduce(function.clone())?;
            let step = |item: Term, acc: Term| Term::apply(function.clone(), [item, acc]);
            if let Subterm::Intrinsic(Intrinsic::List { items, .. }) = &*list {
                reducer.spend(Cost::collection(items.len() as u64))?;
                let folded = items
                    .iter()
                    .cloned()
                    .fold(init, |acc, item| step(item, acc));
                return reducer.reduce(folded).map(Term::unwrap_or_clone);
            }
            match Sequence::List(element.clone()).counted(&list) {
                Some((count, rest)) => {
                    charge_items(reducer, &count)?;
                    let folded = Sequence::items(&list)
                        .into_iter()
                        .fold(init, |acc, item| step(item, acc));
                    reducer
                        .reduce(Term::intrinsic(Intrinsic::list_fold(
                            element.clone(),
                            result.clone(),
                            rest,
                            folded,
                            function.clone(),
                        )))
                        .map(Term::unwrap_or_clone)
                }
                None => Ok(Subterm::Intrinsic(Intrinsic::list_fold(
                    element.clone(),
                    result.clone(),
                    list,
                    init,
                    function.clone(),
                ))),
            }
        }
        // The handle type and handle tokens are inert values, like `Nat`/`Nat(_)`.
        Intrinsic::HandleType => Ok(Subterm::Intrinsic(Intrinsic::HandleType)),
        Intrinsic::Handle(token) => Ok(Subterm::Intrinsic(Intrinsic::Handle(*token))),
        // Every operation the host performs is an `Io`, which is to say a *description*: it denotes one inert value here and becomes a host call only at erasure, where the entrypoint boundary forces the program's description exactly once.
        //
        // These arms do not refuse: a spelling that does not fix a value must not reach a type, and it is the typing that keeps them out — a term of non-`Io` type cannot perform an effect, and an `Io` supports no elimination through which one could reach a type position. So the operands reduce, the node rebuilds, and nothing else follows; a type former, `Box` and `Io` as `List`, is its own weak-head form and reduces nothing.
        Intrinsic::LatchType => Ok(Subterm::Intrinsic(Intrinsic::LatchType)),
        Intrinsic::BoxType(element) => Ok(Subterm::Intrinsic(Intrinsic::BoxType(element.clone()))),
        Intrinsic::Latch => Ok(Subterm::Intrinsic(Intrinsic::Latch)),
        Intrinsic::LatchTrip { latch } => Ok(Subterm::Intrinsic(Intrinsic::LatchTrip {
            latch: reducer.reduce(latch.clone())?,
        })),
        Intrinsic::LatchTripped { latch } => Ok(Subterm::Intrinsic(Intrinsic::LatchTripped {
            latch: reducer.reduce(latch.clone())?,
        })),
        Intrinsic::Box { element, value } => Ok(Subterm::Intrinsic(Intrinsic::Box {
            element: reducer.reduce(element.clone())?,
            value: reducer.reduce(value.clone())?,
        })),
        Intrinsic::BoxGet { element, target } => Ok(Subterm::Intrinsic(Intrinsic::BoxGet {
            element: reducer.reduce(element.clone())?,
            target: reducer.reduce(target.clone())?,
        })),
        Intrinsic::BoxSet {
            element,
            target,
            value,
        } => Ok(Subterm::Intrinsic(Intrinsic::BoxSet {
            element: reducer.reduce(element.clone())?,
            target: reducer.reduce(target.clone())?,
            value: reducer.reduce(value.clone())?,
        })),
        Intrinsic::IoType(result) => Ok(Subterm::Intrinsic(Intrinsic::IoType(result.clone()))),
        // A description is an inert value: its operands reduce and the node rebuilds, and no monad law fires. `bind(pure(x), f)` is deliberately *not* definitionally `f(x)` — an `Io` supports no proof for a law to be useful about, and admitting one would make conversion decide when an effect happens.
        Intrinsic::IoPure {
            result: type_,
            value,
        } => {
            let type_ = reducer.reduce(type_.clone())?;
            let value = reducer.reduce(value.clone())?;
            Ok(Subterm::Intrinsic(Intrinsic::io_pure(type_, value)))
        }
        Intrinsic::IoBind {
            from,
            to,
            action,
            continuation: f,
        } => {
            let from = reducer.reduce(from.clone())?;
            let to = reducer.reduce(to.clone())?;
            let action = reducer.reduce(action.clone())?;
            let f = reducer.reduce(f.clone())?;
            Ok(Subterm::Intrinsic(Intrinsic::io_bind(from, to, action, f)))
        }
        // Inert as `IoPure` and `IoBind` are: no type ever advances a description, so a suspension and its handler only rebuild.
        Intrinsic::IoSuspend {
            result,
            on,
            tripped,
            cancel,
            rest,
        } => {
            let result = reducer.reduce(result.clone())?;
            let on = reducer.reduce(on.clone())?;
            let tripped = reducer.reduce(tripped.clone())?;
            let cancel = reducer.reduce(cancel.clone())?;
            let rest = reducer.reduce(rest.clone())?;
            Ok(Subterm::Intrinsic(Intrinsic::io_suspend(
                result, on, tripped, cancel, rest,
            )))
        }
        Intrinsic::IoAdvance {
            from,
            to,
            action,
            done,
            suspended,
        } => {
            let from = reducer.reduce(from.clone())?;
            let to = reducer.reduce(to.clone())?;
            let action = reducer.reduce(action.clone())?;
            let done = reducer.reduce(done.clone())?;
            let suspended = reducer.reduce(suspended.clone())?;
            Ok(Subterm::Intrinsic(Intrinsic::io_advance(
                from, to, action, done, suspended,
            )))
        }
    }
}

#[cfg(test)]
mod tests;

#[cfg(test)]
mod test_support;
