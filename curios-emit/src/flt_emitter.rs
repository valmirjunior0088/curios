//! The float helper functions: what the running program computes where WebAssembly's own `f64` instructions do not compute the model's answer.
//!
//! Three gaps. Wasm computes every result the model does bit for bit except a NaN's, whose sign and payload it leaves to the engine — x86's default NaN is negative where aarch64's is positive. The inline code keeps the hardware instruction and tests its result with `r != r`, which reads no bits; only a NaN takes the call into `flt/nan`, which recomputes the answer the model's NaN rule gives from the operands alone. Wasm has no remainder of two floats, which `flt/rem` computes exactly. And it converts no integer wider than its own, so `big/to_f64` reduces one to a 64-bit significand, an exponent and a sticky bit, and `flt/pack` rounds that once, as [`curios_num::Floating`]'s `round` does.
//!
//! Emitted on demand in the `big_emitter` pattern: a call site names a helper through the table, which marks it used, and the module emitter adds the marked set in [`FltHelper::ALL`]'s order.

use super::{
    Chunk, Scope, branch, declare_helper, either, f64_type, get, i32_const, i32_type, i64_const,
    i64_type, set, when,
};

/// The bit that makes a NaN quiet, the first of the trailing significand.
const QUIET_BIT: i64 = 1 << 51;
/// The default NaN: positive, quiet and without a payload.
const DEFAULT_NAN: i64 = 0x7ff8_0000_0000_0000;
/// The infinity's pattern, less its sign.
const INFINITY_BITS: i64 = 0x7ff0_0000_0000_0000;
/// The hidden bit's weight.
const HIDDEN_BIT: i64 = 1 << 52;
/// The exponent every subnormal has, and the grid no result goes below.
const MIN_EXPONENT: i32 = -1074;
/// What a significand's exponent gains to reach its stored field.
const EXPONENT_BIAS: i32 = 1075;
/// The field an infinity and a NaN share.
const INFINITE_FIELD: i32 = 2047;

/// Every float helper, named by what it computes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FltHelper {
    /// `(f64, f64) -> f64`: the exact `fmod`, the dividend's sign on the answer — `%` on `Flt`, which WebAssembly has no instruction for. An inline `x - trunc(x / y) * y` would round at each step and disagree with `fmod` on roughly half of all finite operand pairs — `1e16 % 3` would come out `0` at runtime against the folded `1`.
    Rem,
    /// `(i32 negative, i64 significand, i32 exponent, i32 sticky) -> f64`: the binary64 `(-1)^negative · (significand + ε) · 2^exponent` rounds to, `ε` in `(0, 1)` when `sticky` is `1` and zero when it is `0`. The model's `round`, over a 64-bit significand.
    Pack,
    /// `(f64, f64) -> f64`: the NaN the model answers for an operation over these operands whose result is a NaN — the greatest of the NaN operands' quieted patterns, or the default NaN when neither is one. A unary operation passes its operand twice.
    Nan,
}

impl FltHelper {
    /// Every helper, none of which calls another.
    pub const ALL: [FltHelper; 3] = [FltHelper::Rem, FltHelper::Pack, FltHelper::Nan];

    /// This helper's position in [`FltHelper::ALL`], which is its slot in the table's roster.
    pub fn slot(self) -> usize {
        FltHelper::ALL
            .iter()
            .position(|helper| *helper == self)
            .expect("`FltHelper::ALL` holds every helper")
    }

    pub fn func_name(self) -> curios_wasm::FuncName {
        curios_wasm::FuncName::from(match self {
            FltHelper::Rem => "flt/rem",
            FltHelper::Pack => "flt/pack",
            FltHelper::Nan => "flt/nan",
        })
    }
}

type Local = curios_wasm::LocalName;
type Instrs = Vec<curios_wasm::Instr>;

/// A float's bit pattern.
fn bits(value: &Local) -> Instrs {
    wasm![get(value), curios_wasm::Instr::I64ReinterpretF64]
}

/// Whether `value` is a NaN.
fn is_nan(value: &Local) -> Instrs {
    wasm![get(value), get(value), curios_wasm::Instr::F64Ne]
}

/// The `i32` on the stack, moved to the sign bit of an `i64` pattern.
fn sign_bit() -> Instrs {
    wasm![
        curios_wasm::Instr::I64ExtendI32U,
        i64_const(63),
        curios_wasm::Instr::I64Shl,
    ]
}

/// The zero whose sign the `i32` on the stack names.
fn signed_zero() -> Instrs {
    wasm![sign_bit(), curios_wasm::Instr::F64ReinterpretI64]
}

/// `condition ? then : otherwise` over three `i32` sequences.
fn pick(then: Instrs, otherwise: Instrs, condition: Instrs) -> Instrs {
    wasm![
        then,
        otherwise,
        condition,
        curios_wasm::Instr::Select { val_types: vec![] }
    ]
}

/// `max(x, y)` over two signed `i32` locals.
fn max_signed(x: &Local, y: &Local) -> Instrs {
    pick(
        vec![get(x)],
        vec![get(y)],
        wasm![get(x), get(y), curios_wasm::Instr::I32GtS],
    )
}

/// `min(x, y)` over two signed `i32` locals.
fn min_signed(x: &Local, y: &Local) -> Instrs {
    pick(
        vec![get(x)],
        vec![get(y)],
        wasm![get(x), get(y), curios_wasm::Instr::I32LtS],
    )
}

/// `local += amount` over `i32`s.
fn bump(local: &Local, amount: Instrs) -> Instrs {
    wasm![get(local), amount, curios_wasm::Instr::I32Add, set(local)]
}

pub struct FltEmitter<'a> {
    module: &'a mut curios_wasm::Module,
}

impl<'a> FltEmitter<'a> {
    pub fn new(module: &'a mut curios_wasm::Module) -> Self {
        Self { module }
    }

    /// Build `helper` and add it to the module.
    pub fn emit_func(&mut self, helper: FltHelper) {
        match helper {
            FltHelper::Rem => self.emit_flt_rem(),
            FltHelper::Pack => self.emit_flt_pack(),
            FltHelper::Nan => self.emit_flt_nan(),
        }
    }

    fn declare(&mut self, helper: FltHelper, scope: Scope, instrs: Instrs) {
        declare_helper(self.module, helper.func_name(), scope, [f64_type()], instrs);
    }

    /// `$flt/rem (f64, f64) -> f64`: exact `fmod` over binary64, which WebAssembly has no instruction for. Long division by exponent-scaled subtraction, in f64 instructions alone: `t` starts at `|y|` and doubles while `2t ≤ |x|` (past the largest finite value the doubling gives `inf`, which fails the test and stops); then while `|x| ≥ |y|`, `t` halves until it no longer exceeds `|x|` and is subtracted. Each halving stays at or above `|y|`, so it is exact even in the subnormal range, and each subtraction has `t ≤ |x| < 2t`, which is Sterbenz's condition for exactness — so the result is the exact remainder `fmod` computes. The sign is the dividend's, as C defines it. The worst case, the largest finite value against a divisor near the smallest subnormal, doubles `t` about 2 100 times and halves it as often.
    fn emit_flt_rem(&mut self) {
        let mut scope = Scope::default();
        let x = scope.param("x", f64_type());
        let y = scope.param("y", f64_type());
        let ax = scope.local("ax", f64_type());
        let ay = scope.local("ay", f64_type());
        let t = scope.local("t", f64_type());
        fn label(name: &str) -> curios_wasm::LabelName {
            curios_wasm::LabelName::from(name)
        }
        let f64_const = |value: f64| curios_wasm::Instr::F64Const { value };
        let not = || curios_wasm::Instr::I32Eqz;
        let br_if = |name: &str| curios_wasm::Instr::BrIf {
            label_name: label(name),
        };
        let br = |name: &str| curios_wasm::Instr::Br {
            label_name: label(name),
        };
        let return_if = |condition: Vec<curios_wasm::Instr>, result: Vec<curios_wasm::Instr>| {
            let mut instrs = condition;
            instrs.push(curios_wasm::Instr::If {
                label_name: label("return"),
                block_type: curios_wasm::BlockType::Empty,
                then_instructions: result
                    .into_iter()
                    .chain([curios_wasm::Instr::Return])
                    .collect(),
                else_instructions: vec![],
            });
            instrs
        };

        let mut instrs = Vec::new();
        // A NaN operand, an infinite dividend or a zero divisor has no remainder: NaN.
        instrs.extend(return_if(
            vec![
                get(&x),
                get(&x),
                curios_wasm::Instr::F64Ne,
                get(&y),
                get(&y),
                curios_wasm::Instr::F64Ne,
                curios_wasm::Instr::I32Or,
                get(&x),
                curios_wasm::Instr::F64Abs,
                f64_const(f64::INFINITY),
                curios_wasm::Instr::F64Eq,
                curios_wasm::Instr::I32Or,
                get(&y),
                f64_const(0.0),
                curios_wasm::Instr::F64Eq,
                curios_wasm::Instr::I32Or,
            ],
            vec![f64_const(f64::NAN)],
        ));
        // An infinite divisor or a zero dividend leaves the dividend as it is, its sign included.
        instrs.extend(return_if(
            vec![
                get(&y),
                curios_wasm::Instr::F64Abs,
                f64_const(f64::INFINITY),
                curios_wasm::Instr::F64Eq,
                get(&x),
                f64_const(0.0),
                curios_wasm::Instr::F64Eq,
                curios_wasm::Instr::I32Or,
            ],
            vec![get(&x)],
        ));
        instrs.extend([
            get(&x),
            curios_wasm::Instr::F64Abs,
            set(&ax),
            get(&y),
            curios_wasm::Instr::F64Abs,
            set(&ay),
        ]);
        // A dividend below the divisor is its own remainder.
        instrs.extend(return_if(
            vec![get(&ax), get(&ay), curios_wasm::Instr::F64Lt],
            vec![get(&x)],
        ));
        // t = |y| · 2^k, the largest such at or below |x|.
        instrs.extend([
            get(&ay),
            set(&t),
            curios_wasm::Instr::Block {
                label_name: label("scaled"),
                block_type: curios_wasm::BlockType::Empty,
                instructions: vec![curios_wasm::Instr::Loop {
                    label_name: label("double"),
                    block_type: curios_wasm::BlockType::Empty,
                    instructions: vec![
                        get(&t),
                        f64_const(2.0),
                        curios_wasm::Instr::F64Mul,
                        get(&ax),
                        curios_wasm::Instr::F64Le,
                        not(),
                        br_if("scaled"),
                        get(&t),
                        f64_const(2.0),
                        curios_wasm::Instr::F64Mul,
                        set(&t),
                        br("double"),
                    ],
                }],
            },
        ]);
        // while |x| ≥ |y| { while t > |x| { t /= 2 }; |x| -= t }
        instrs.push(curios_wasm::Instr::Block {
            label_name: label("reduced"),
            block_type: curios_wasm::BlockType::Empty,
            instructions: vec![curios_wasm::Instr::Loop {
                label_name: label("subtract"),
                block_type: curios_wasm::BlockType::Empty,
                instructions: vec![
                    get(&ax),
                    get(&ay),
                    curios_wasm::Instr::F64Ge,
                    not(),
                    br_if("reduced"),
                    curios_wasm::Instr::Block {
                        label_name: label("aligned"),
                        block_type: curios_wasm::BlockType::Empty,
                        instructions: vec![curios_wasm::Instr::Loop {
                            label_name: label("halve"),
                            block_type: curios_wasm::BlockType::Empty,
                            instructions: vec![
                                get(&t),
                                get(&ax),
                                curios_wasm::Instr::F64Gt,
                                not(),
                                br_if("aligned"),
                                get(&t),
                                f64_const(0.5),
                                curios_wasm::Instr::F64Mul,
                                set(&t),
                                br("halve"),
                            ],
                        }],
                    },
                    get(&ax),
                    get(&t),
                    curios_wasm::Instr::F64Sub,
                    set(&ax),
                    br("subtract"),
                ],
            }],
        });
        instrs.extend([get(&ax), get(&x), curios_wasm::Instr::F64Copysign]);

        self.declare(FltHelper::Rem, scope, instrs);
    }

    /// `flt/pack`, the model's `round` line for line: a value under half the least subnormal the zero of its sign; one that loses no bit normalized and encoded; otherwise the kept significand stepped up past the midpoint, and at it where it is odd, and the carry out of the top renormalized.
    fn emit_flt_pack(&mut self) {
        let mut scope = Scope::default();
        let negative = scope.param("negative", i32_type());
        let significand = scope.param("significand", i64_type());
        let exponent = scope.param("exponent", i32_type());
        let sticky = scope.param("sticky", i32_type());
        let width = scope.local("width", i32_type());
        let grid = scope.local("grid", i32_type());
        let shift = scope.local("shift", i32_type());
        let left = scope.local("left", i32_type());
        let room = scope.local("room", i32_type());
        let dropped = scope.local("dropped", i64_type());
        let half = scope.local("half", i64_type());

        let shift64 = || wasm![get(&shift), curios_wasm::Instr::I64ExtendI32U];
        let encode = || encode(&negative, &significand, &exponent);

        let instrs = wasm![
            get(&significand),
            curios_wasm::Instr::I64Eqz,
            get(&sticky),
            curios_wasm::Instr::I32Eqz,
            curios_wasm::Instr::I32And,
            when(wasm![
                get(&negative),
                signed_zero(),
                curios_wasm::Instr::Return
            ]),
            i32_const(64),
            get(&significand),
            curios_wasm::Instr::I64Clz,
            curios_wasm::Instr::I32WrapI64,
            curios_wasm::Instr::I32Sub,
            set(&width),
            i32_const(MIN_EXPONENT),
            get(&exponent),
            curios_wasm::Instr::I32Sub,
            set(&grid),
            // The whole value, a residue included, lies under half the least subnormal.
            get(&grid),
            get(&width),
            curios_wasm::Instr::I32GtS,
            when(wasm![
                get(&negative),
                signed_zero(),
                curios_wasm::Instr::Return
            ]),
            get(&width),
            i32_const(53),
            curios_wasm::Instr::I32Sub,
            set(&shift),
            max_signed(&shift, &grid),
            set(&shift),
            // Nothing dropped: normalize left until the significand is full or the exponent reaches the grid.
            get(&shift),
            i32_const(0),
            curios_wasm::Instr::I32LeS,
            when(wasm![
                i32_const(0),
                get(&shift),
                curios_wasm::Instr::I32Sub,
                set(&left),
                get(&exponent),
                i32_const(-MIN_EXPONENT),
                curios_wasm::Instr::I32Add,
                set(&room),
                min_signed(&left, &room),
                set(&left),
                get(&significand),
                get(&left),
                curios_wasm::Instr::I64ExtendI32U,
                curios_wasm::Instr::I64Shl,
                set(&significand),
                get(&exponent),
                get(&left),
                curios_wasm::Instr::I32Sub,
                set(&exponent),
                encode(),
                curios_wasm::Instr::Return,
            ]),
            // A shift of 64 drops the whole significand, which Wasm's shifts, reduced modulo 64, cannot say.
            get(&shift),
            i32_const(64),
            curios_wasm::Instr::I32GeU,
            branch(
                wasm![
                    get(&significand),
                    set(&dropped),
                    i64_const(0),
                    set(&significand),
                    i64_const(i64::MIN),
                    set(&half),
                ],
                wasm![
                    get(&significand),
                    i64_const(1),
                    shift64(),
                    curios_wasm::Instr::I64Shl,
                    i64_const(1),
                    curios_wasm::Instr::I64Sub,
                    curios_wasm::Instr::I64And,
                    set(&dropped),
                    get(&significand),
                    shift64(),
                    curios_wasm::Instr::I64ShrU,
                    set(&significand),
                    i64_const(1),
                    shift64(),
                    i64_const(1),
                    curios_wasm::Instr::I64Sub,
                    curios_wasm::Instr::I64Shl,
                    set(&half),
                ],
            ),
            // One more past the midpoint, and at it where a residue puts the value past it or the significand is odd.
            get(&significand),
            get(&dropped),
            get(&half),
            curios_wasm::Instr::I64GtU,
            get(&dropped),
            get(&half),
            curios_wasm::Instr::I64Eq,
            get(&sticky),
            get(&significand),
            curios_wasm::Instr::I32WrapI64,
            i32_const(1),
            curios_wasm::Instr::I32And,
            curios_wasm::Instr::I32Or,
            curios_wasm::Instr::I32And,
            curios_wasm::Instr::I32Or,
            curios_wasm::Instr::I64ExtendI32U,
            curios_wasm::Instr::I64Add,
            set(&significand),
            bump(&exponent, vec![get(&shift)]),
            // Rounding up can carry out of the significand, one bit wider.
            get(&significand),
            i64_const(HIDDEN_BIT << 1),
            curios_wasm::Instr::I64Eq,
            when(wasm![
                i64_const(HIDDEN_BIT),
                set(&significand),
                bump(&exponent, vec![i32_const(1)]),
            ]),
            encode(),
        ];

        self.declare(FltHelper::Pack, scope, instrs);
    }

    /// `flt/nan`: each operand's pattern quieted when it is a NaN and `0` when it is not — no quieted NaN is `0` — then the greater of the two read unsigned, and the default NaN when both were `0`. Unsigned, so the choice does not read the operands' order and a negative NaN outranks every positive one, as [`curios_num::Floating`] chooses.
    fn emit_flt_nan(&mut self) {
        let mut scope = Scope::default();
        let x = scope.param("x", f64_type());
        let y = scope.param("y", f64_type());
        let qx = scope.local("qx", i64_type());
        let qy = scope.local("qy", i64_type());

        let quieted = |operand: &Local, into: &Local| {
            wasm![
                bits(operand),
                i64_const(QUIET_BIT),
                curios_wasm::Instr::I64Or,
                i64_const(0),
                is_nan(operand),
                curios_wasm::Instr::Select { val_types: vec![] },
                set(into),
            ]
        };

        let instrs = wasm![
            quieted(&x, &qx),
            quieted(&y, &qy),
            i64_const(DEFAULT_NAN),
            get(&qx),
            get(&qy),
            get(&qx),
            get(&qy),
            curios_wasm::Instr::I64GtU,
            curios_wasm::Instr::Select { val_types: vec![] },
            set(&qx),
            get(&qx),
            get(&qx),
            curios_wasm::Instr::I64Eqz,
            curios_wasm::Instr::Select { val_types: vec![] },
            curios_wasm::Instr::F64ReinterpretI64,
        ];

        self.declare(FltHelper::Nan, scope, instrs);
    }
}

/// The infinity whose sign the `i32` in `negative` names.
pub fn signed_infinity(negative: &Local) -> Instrs {
    wasm![
        get(negative),
        sign_bit(),
        i64_const(INFINITY_BITS),
        curios_wasm::Instr::I64Or,
        curios_wasm::Instr::F64ReinterpretI64,
    ]
}

/// The float a significand under `2^53` and its exponent encode: a subnormal when the hidden bit is clear, which leaves the exponent at the grid; otherwise the biased field, past the largest of which it is the infinity (§7.4).
fn encode(negative: &Local, significand: &Local, exponent: &Local) -> Instrs {
    let field = || {
        wasm![
            get(exponent),
            i32_const(EXPONENT_BIAS),
            curios_wasm::Instr::I32Add
        ]
    };
    wasm![
        get(negative),
        sign_bit(),
        get(significand),
        i64_const(HIDDEN_BIT),
        curios_wasm::Instr::I64LtU,
        either(
            i64_type(),
            vec![get(significand)],
            wasm![
                field(),
                i32_const(INFINITE_FIELD),
                curios_wasm::Instr::I32GeS,
                either(
                    i64_type(),
                    vec![i64_const(INFINITY_BITS)],
                    wasm![
                        field(),
                        curios_wasm::Instr::I64ExtendI32U,
                        i64_const(52),
                        curios_wasm::Instr::I64Shl,
                        get(significand),
                        i64_const(HIDDEN_BIT),
                        curios_wasm::Instr::I64Sub,
                        curios_wasm::Instr::I64Or,
                    ],
                ),
            ],
        ),
        curios_wasm::Instr::I64Or,
        curios_wasm::Instr::F64ReinterpretI64,
    ]
}
