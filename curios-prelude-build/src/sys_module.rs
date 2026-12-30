//! The roster of `/sys`: every intrinsic type and operation the language provides, built directly as `text` AST and compiled as the prelude's `/sys` unit, so intrinsics participate in the module system like any other binding.
//!
//! Bodies bake `Intrinsic` nodes in directly, so the roster needs no internal name resolution — but for `Eq` and the propositions of `/sys/Bool` over it, each named absolutely so a declaration resolves wherever the roster puts it.
//!
//! `Eq` is parsed from its declaration so a repeated lowering of each written `Type` or `Prop` retains its universe identity. Intrinsic bodies have no surface spelling and are built structurally; their declarations are assembled beside them.
//!
//! **An entry states its name, its parameters' names and its node; its types are `Intrinsic::signature`'s.** The table is `curios-core`'s and both checkers type a node by it, and a declaration here is that row read into a signature (`projected.rs`), so the roster cannot disagree with the checkers and there is no second statement to keep in step. What is the roster's own is which node a name builds: `gt` is `lt` with its operands the other way round, and `Flt/of_nat` rounds ties to even.
//!
//! This file holds the roster alone. How a declaration is built is `constructors.rs`, how a node's row is read into its types is `projected.rs`, and how a term is built is `helpers.rs`.

mod constructors;
use constructors::*;

mod helpers;
use helpers::*;

mod projected;
use projected::*;

#[cfg(test)]
mod test_support;
#[cfg(test)]
use test_support::*;

#[cfg(test)]
mod tests;

use {
    curios_abi::{Failure, StdioCodes, code_sets},
    curios_common::{Authored, RootKind},
    curios_num::{Natural, Whole},
    curios_surface::{
        Intrinsic, Module, Name, RootSource, SYNTAX, Subterm, SyntaxRegistry, Term, TopItem,
    },
    curios_unicode::{
        PACKED_COMPOSITE, PACKED_CONJUNCT, PACKED_ENTRY, PACKED_PAGE, PACKED_PICTOGRAPHIC,
        PACKED_RECORD, PACKED_RUN, class_codes, packed_mappings, packed_normalization,
        packed_tables,
    },
};

// What the propositions of `/sys/Bool` are made of. Parsed, as an ordinary declaration is, for the parser's source identities: every repeated lowering of a written `Type` must share its universe seed, including the family and constructor signatures synthesized from it.
fn eq_decl() -> TopItem {
    let module: Module = r#"
        --- Propositional equality: `x` and `y` are one value.
        pub induct Eq(@A: Sort): (A, A) -> pub Prop
        --- A value equals itself, which is the only way an equality is made.
        | refl(@z: A): (z, z)
        end
    "#
    .parse()
    .expect("the ordinary Eq declaration parses");
    module.items.into_iter().next().expect("one declaration")
}

fn absolute(name: &Authored) -> Term {
    Subterm::Name(Name::naming(name)).into()
}

/// `Eq()(b, true)`: that the decision `b` holds.
fn holding(syntax: &SyntaxRegistry, b: Term) -> Term {
    let equality = applied(absolute(&syntax.equality.family.authored()), Vec::new());

    applied(equality, vec![b, intrinsic(Intrinsic::Bool(true))])
}

/// The propositions a decision is stated by, each the one equation at a side of its own, so a decision that holds has one statement: `True` at `true` beside the module of its proof, `False` at `false`, and `Holds` at whatever it is handed.
fn propositions(syntax: &SyntaxRegistry) -> Vec<TopItem> {
    let qed = pub_fn(
        "qed",
        vec![],
        absolute(&syntax.proof.true_type.authored()),
        applied(absolute(&syntax.equality.refl.authored()), Vec::new()),
    );

    vec![
        documented(
            &["The proposition that always holds."],
            pub_def(
                "True",
                prop(),
                holding(syntax, intrinsic(Intrinsic::Bool(true))),
            ),
        )
        .into_item(),
        pub_mod(
            "True",
            items(vec![documented(
                &["Its proof, which anything may produce."],
                qed,
            )]),
        ),
        documented(
            &["The proposition with no proof, which anything may be concluded from."],
            pub_def(
                "False",
                prop(),
                holding(syntax, intrinsic(Intrinsic::Bool(false))),
            ),
        )
        .into_item(),
        documented(
            &[
                "That `b` is `true`, as a proposition: the equation `Eq()(b, true)`, which is `True` where it is and `False` where it is not.",
                "",
                "The claim a decision makes, which is what every decided bound is made of. A literal operand discharges the bound of an operation because the decision reduces, and the equation then has one side twice.",
            ],
            pub_fn(
                "Holds",
                vec![("b", bool_())],
                prop(),
                holding(syntax, name("b")),
            ),
        )
        .into_item(),
    ]
}

fn nat_succ() -> Decl {
    operation(
        "succ",
        &["a"],
        Intrinsic::Nat(curios_core::Nat::Succ(Natural::from(1usize), name("a"))),
    )
}

fn nat_ops() -> Vec<Decl> {
    vec![
        documented(&["One more than `a`."], nat_succ()),
        documented(
            &["Whether the two are equal."],
            binary("eql", Intrinsic::NatEql),
        ),
        documented(&["Their sum."], binary("add", Intrinsic::NatAdd)),
        documented(
            &[
                "`b` taken from `a`, and zero where `b` is the larger — a natural is never negative.",
            ],
            binary("sub", Intrinsic::NatSub),
        ),
        documented(&["Their product."], binary("mul", Intrinsic::NatMul)),
        documented(
            &["`a` divided by `b`, rounded down, under the evidence that `b` is not zero."],
            guarded_binary("div", |dividend, divisor, non_zero| Intrinsic::NatDiv {
                dividend,
                divisor,
                non_zero,
            }),
        ),
        documented(
            &["What `a` leaves after dividing by `b`, under the evidence that `b` is not zero."],
            guarded_binary("rem", |dividend, divisor, non_zero| Intrinsic::NatRem {
                dividend,
                divisor,
                non_zero,
            }),
        ),
        // **A mirror is built as the comparison it mirrors, on every carrier: `ge` as `le`, and `Flt`'s `gt` as its `lt`.** A comparison is spelled one way from the moment it enters Core, so a case equation recorded on a guard as written and the same guard met reduced inside a proposition are one term — the reducer's own mirror covers an intrinsic built by hand, but a spelling that never exists cannot be keyed on. See `documentation/design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md`.
        documented(
            &["Whether `a` is below `b` or equal to it."],
            binary("le", Intrinsic::NatLe),
        ),
        documented(
            &["Whether `a` is above `b` or equal to it."],
            binary("ge", |a, b| Intrinsic::NatLe(b, a)),
        ),
        documented(
            &["Their bits, kept where both have one."],
            binary("and", Intrinsic::NatAnd),
        ),
        documented(
            &["Their bits, kept where either has one."],
            binary("or", Intrinsic::NatOr),
        ),
        documented(
            &["Their bits, kept where exactly one has one."],
            binary("xor", Intrinsic::NatXor),
        ),
        documented(
            &["`a` doubled `b` times."],
            binary("shl", Intrinsic::NatShl),
        ),
        documented(
            &[
                "`base` to the power `exp`, and `1` where `exp` is zero.",
                "",
                "Conversion takes it by recursion on its exponent: at zero it is `1`, and at a successor `base` times the power before it, so a literal in the exponent is that many factors of `base`; and `shl(1, exp)` is `pow(2, exp)`. Its other laws are lemmas, a power of a sum among them.",
            ],
            operation(
                "pow",
                &["base", "exp"],
                Intrinsic::NatPow(name("base"), name("exp")),
            ),
        ),
        documented(
            &["`a` halved `b` times, rounded down each time."],
            binary("shr", Intrinsic::NatShr),
        ),
    ]
}

fn byte_ops() -> Vec<Decl> {
    vec![
        documented(
            &["The same number as a `Byte`, under the evidence that it is below `256`."],
            guarded_unary("of_nat", |nat, below| Intrinsic::NatToByte { nat, below }),
        ),
        documented(
            &["The same number as a `Nat`."],
            unary("to_nat", Intrinsic::ByteToNat),
        ),
        documented(
            &["That a byte's number is below `256`: the evidence `of_nat` takes, of any byte."],
            unary("below", Intrinsic::ByteBelow),
        ),
    ]
}

fn int_ops() -> Vec<Decl> {
    vec![
        documented(
            &["Whether the two are equal."],
            binary("eql", Intrinsic::IntEql),
        ),
        documented(&["Their sum."], binary("add", Intrinsic::IntAdd)),
        documented(&["`b` taken from `a`."], binary("sub", Intrinsic::IntSub)),
        documented(&["Their product."], binary("mul", Intrinsic::IntMul)),
        documented(
            &[
                "`a` divided by `b`, Euclid's quotient: the one whose remainder `rem(a, b)` lies in `[0, |b|)`, which rounds down where `b` is positive and up where it is negative, under the evidence that `b` is not zero.",
            ],
            guarded_binary("div", |dividend, divisor, non_zero| Intrinsic::IntDiv {
                dividend,
                divisor,
                non_zero,
            }),
        ),
        documented(
            &[
                "What `a` leaves after dividing by `b`, Euclid's remainder: a natural below `b`'s magnitude whatever either sign, under the evidence that `b` is not zero.",
            ],
            guarded_binary("rem", |dividend, divisor, non_zero| Intrinsic::IntRem {
                dividend,
                divisor,
                non_zero,
            }),
        ),
        documented(
            &["Whether `a` is below `b` or equal to it."],
            binary("le", Intrinsic::IntLe),
        ),
        documented(
            &["Whether `a` is above `b` or equal to it."],
            binary("ge", |a, b| Intrinsic::IntLe(b, a)),
        ),
        // Bitwise ops on unbounded two's complement. `and`/`or`/`xor` are exact bit ops; `shl` is `· 2ⁿ` like `Nat/shl`; `shr` is arithmetic (sign-preserving). Both shifts count in `Nat`, as `Nat/shl` does, so a negative count — which the theory never defined — cannot be written. `not` is `/std/Int`'s `xor(x, -1)`.
        documented(
            &["Their bits, kept where both have one."],
            binary("and", Intrinsic::IntAnd),
        ),
        documented(
            &["Their bits, kept where either has one."],
            binary("or", Intrinsic::IntOr),
        ),
        documented(
            &["Their bits, kept where exactly one has one."],
            binary("xor", Intrinsic::IntXor),
        ),
        documented(
            &["The magnitude, as a `Nat`."],
            unary("abs", Intrinsic::IntAbs),
        ),
        documented(
            &["`a` doubled `b` times."],
            operation("shl", &["a", "b"], Intrinsic::IntShl(name("a"), name("b"))),
        ),
        documented(
            &["`a` halved `b` times, rounded toward negative — the sign is kept."],
            operation("shr", &["a", "b"], Intrinsic::IntShr(name("a"), name("b"))),
        ),
        documented(
            &["The same number as an `Int`."],
            unary("of_nat", Intrinsic::NatToInt),
        ),
        documented(
            &["The same number as a `Nat`, under the evidence that it is not negative."],
            guarded_unary("to_nat", |int, non_neg| Intrinsic::IntToNat {
                int,
                non_neg,
            }),
        ),
    ]
}

fn flt_ops() -> Vec<Decl> {
    vec![
        documented(&["Their sum."], binary("add", Intrinsic::FltAdd)),
        documented(&["`b` taken from `a`."], binary("sub", Intrinsic::FltSub)),
        documented(&["Their product."], binary("mul", Intrinsic::FltMul)),
        documented(&["`a` divided by `b`."], binary("div", Intrinsic::FltDiv)),
        documented(
            &["The square root of `a`."],
            unary("sqrt", Intrinsic::FltSqrt),
        ),
        documented(
            &["The `Flt` a `Nat` rounds to."],
            unary("of_nat", Intrinsic::NatToFlt),
        ),
        documented(
            &["The `Flt` an `Int` rounds to."],
            unary("of_int", Intrinsic::IntToFlt),
        ),
        documented(
            &["What `a` leaves after dividing by `b`."],
            binary("rem", Intrinsic::FltRem),
        ),
        documented(
            &["The smaller of the two."],
            binary("min", Intrinsic::FltMin),
        ),
        documented(
            &["The larger of the two."],
            binary("max", Intrinsic::FltMax),
        ),
        documented(
            &["Whether the two are equal."],
            binary("eql", Intrinsic::FltEql),
        ),
        documented(
            &["Whether `a` is below `b`."],
            binary("lt", Intrinsic::FltLt),
        ),
        documented(
            &["Whether `a` is above `b`."],
            binary("gt", |a, b| Intrinsic::FltLt(b, a)),
        ),
        documented(
            &["Whether `a` is below `b` or equal to it."],
            binary("le", Intrinsic::FltLe),
        ),
        documented(
            &["Whether `a` is above `b` or equal to it."],
            binary("ge", |a, b| Intrinsic::FltLe(b, a)),
        ),
        documented(
            &["`a` with its sign flipped."],
            unary("neg", Intrinsic::FltNeg),
        ),
        documented(&["`a` without its sign."], unary("abs", Intrinsic::FltAbs)),
        documented(
            &["The greatest whole number at or below `a`."],
            unary("floor", |a| Intrinsic::FltRoundIntegral(Whole::Floor, a)),
        ),
        documented(
            &["The least whole number at or above `a`."],
            unary("ceil", |a| Intrinsic::FltRoundIntegral(Whole::Ceil, a)),
        ),
        documented(
            &["`a` with its fraction dropped, toward zero."],
            unary("trunc", |a| Intrinsic::FltRoundIntegral(Whole::Trunc, a)),
        ),
        documented(
            &["The whole number nearest `a`, and the even one where it falls halfway."],
            unary("nearest", |a| {
                Intrinsic::FltRoundIntegral(Whole::Nearest, a)
            }),
        ),
        documented(
            &["`a` carrying `b`'s sign."],
            binary("copysign", Intrinsic::FltCopysign),
        ),
        documented(
            &["The whole part of `a` as a `Nat`, under the evidence that it is not negative."],
            guarded_unary("to_nat", |flt, non_neg| Intrinsic::FltToNat {
                flt,
                non_neg,
            }),
        ),
        documented(
            &["The whole part of `a` as an `Int`, under the evidence that it is finite."],
            guarded_unary("to_int", |flt, finite| Intrinsic::FltToInt { flt, finite }),
        ),
        documented(
            &["Its eight bytes, least significant first."],
            unary("to_le_bytes", Intrinsic::FltToLeBytes),
        ),
        documented(
            &["The number those eight bytes spell, least significant first."],
            guarded_unary("of_le_bytes", |bytes, eight_bytes| {
                Intrinsic::FltOfLeBytes { bytes, eight_bytes }
            }),
        ),
    ]
}

fn bytes_ops() -> Vec<Decl> {
    vec![
        documented(
            &["How many it holds."],
            operation("length", &["b"], Intrinsic::BytesLen(name("b"))),
        ),
        documented(
            &["Whether the two hold the same, in the same order."],
            operation(
                "eql",
                &["a", "b"],
                Intrinsic::BytesEql(name("a"), name("b")),
            ),
        ),
        documented(
            &["The element at `i`, under the evidence that `i` is within the length."],
            operation(
                "get",
                &["b", "i", "ok"],
                Intrinsic::BytesGet {
                    bytes: name("b"),
                    index: name("i"),
                    in_range: name("ok"),
                },
            ),
        ),
        // A window is a start and a *count*, so a reversed one cannot be spelled and an ordering bound has no proposition to state. What survives is that the window ends inside the value.
        documented(
            &["The `l` bytes from `s` on, under the evidence that they end within the length."],
            operation(
                "slice",
                &["b", "s", "l", "within"],
                Intrinsic::BytesSlice {
                    bytes: name("b"),
                    start: name("s"),
                    length: name("l"),
                    within: name("within"),
                },
            ),
        ),
        documented(
            &["`count` copies of `x`."],
            operation(
                "replicate",
                &["count", "x"],
                Intrinsic::BytesReplicate {
                    count: name("count"),
                    atom: name("x"),
                },
            ),
        ),
        documented(
            &["`b` with `x` added after its last element."],
            operation(
                "append",
                &["b", "x"],
                Intrinsic::BytesAppend {
                    bytes: name("b"),
                    element: name("x"),
                },
            ),
        ),
        documented(
            &["The elements of `a`, then those of `b`."],
            operation(
                "concat",
                &["a", "b"],
                Intrinsic::BytesConcat {
                    operands: vec![name("a"), name("b")],
                },
            ),
        ),
    ]
}

fn list_ops() -> Vec<Decl> {
    vec![
        documented(
            &["How many it holds."],
            operation(
                "length",
                &["T", "a"],
                Intrinsic::ListLen {
                    element: name("T"),
                    list: name("a"),
                },
            ),
        ),
        documented(
            &["The element at `i`, under the evidence that `i` is within the length."],
            operation(
                "get",
                &["T", "a", "i", "ok"],
                Intrinsic::ListGet {
                    element: name("T"),
                    list: name("a"),
                    index: name("i"),
                    in_range: name("ok"),
                },
            ),
        ),
        // The `List` twin of `Bytes/slice`'s window bound; see the comment there for why only one half survives the count.
        documented(
            &["The `l` elements from `s` on, under the evidence that they end within the length."],
            operation(
                "slice",
                &["T", "a", "s", "l", "within"],
                Intrinsic::ListSlice {
                    element: name("T"),
                    list: name("a"),
                    start: name("s"),
                    length: name("l"),
                    within: name("within"),
                },
            ),
        ),
        documented(
            &["`a` with `x` at `i`, under the evidence that `i` is within the length."],
            operation(
                "set",
                &["T", "a", "i", "x", "ok"],
                Intrinsic::ListSet {
                    element: name("T"),
                    list: name("a"),
                    index: name("i"),
                    item: name("x"),
                    in_range: name("ok"),
                },
            ),
        ),
        documented(
            &["`a` with `x` added after its last element."],
            operation(
                "append",
                &["T", "a", "x"],
                Intrinsic::ListAppend {
                    element: name("T"),
                    list: name("a"),
                    item: name("x"),
                },
            ),
        ),
        documented(
            &["The elements of `a`, then those of `b`."],
            operation(
                "concat",
                &["T", "a", "b"],
                Intrinsic::ListConcat {
                    element: name("T"),
                    operands: vec![name("a"), name("b")],
                },
            ),
        ),
        documented(
            &["Each element with `f` applied to it, in order."],
            operation(
                "map",
                &["A", "B", "a", "f"],
                Intrinsic::ListMap {
                    from: name("A"),
                    to: name("B"),
                    list: name("a"),
                    function: name("f"),
                },
            ),
        ),
        documented(
            &[
                "Left to right with `f(elem, acc)`: `f(x_n, … f(x_1, init))`.",
                "",
                "The element comes first, and where it and what is gathered are of one type nothing refuses the two exchanged: texts are joined in their order by `(x, acc) => Str/concat(acc, x)`, and by `Str/concat` itself they are joined backwards.",
            ],
            operation(
                "fold",
                &["T", "A", "l", "init", "f"],
                Intrinsic::ListFold {
                    element: name("T"),
                    result: name("A"),
                    list: name("l"),
                    init: name("init"),
                    function: name("f"),
                },
            ),
        ),
    ]
}

// A latch is made untripped, tripped once and asked whether it is: it holds no value. The cell that holds one, a knot's memo, is introduced only below erasure.
fn latch_ops() -> Vec<Decl> {
    vec![
        documented(
            &["A new latch, not yet tripped."],
            operation("new", &[], Intrinsic::Latch),
        ),
        documented(
            &["Trip `l`: it is tripped from then on, and tripping it again changes nothing."],
            operation("trip", &["l"], Intrinsic::LatchTrip { latch: name("l") }),
        ),
        documented(
            &["Whether `l` is tripped."],
            operation(
                "tripped",
                &["l"],
                Intrinsic::LatchTripped { latch: name("l") },
            ),
        ),
    ]
}

// A box always holds one value. `/std/Box` re-exports the three, and writes its `change` and its `update` over `get` and `set` with no wait between.
fn box_ops() -> Vec<Decl> {
    vec![
        documented(
            &["A new box holding `v`."],
            operation(
                "new",
                &["T", "v"],
                Intrinsic::Box {
                    element: name("T"),
                    value: name("v"),
                },
            ),
        ),
        documented(
            &[
                "The value `b` holds now: an observation, which a wait may leave stale, where a change computed from the value `change` hands its function is not.",
            ],
            operation(
                "get",
                &["T", "b"],
                Intrinsic::BoxGet {
                    element: name("T"),
                    target: name("b"),
                },
            ),
        ),
        documented(
            &[
                "Make `b` hold `v` from now on. A `v` computed from a value `get` read before a wait may overwrite what another branch changed meanwhile: `change` reads and writes with no wait between.",
            ],
            operation(
                "set",
                &["T", "b", "v"],
                Intrinsic::BoxSet {
                    element: name("T"),
                    target: name("b"),
                    value: name("v"),
                },
            ),
        ),
    ]
}

// The monad of the `/sys/Io` type, and nothing else: `Io` owns the sequencing, never the operations. An operation belongs with its subject, not with the type its result wears: what the host performs is a `foreign` declaration of `/std`.
fn io_ops() -> Vec<Decl> {
    vec![
        documented(
            &["The description that performs nothing and yields `x`."],
            operation(
                "pure",
                &["T", "x"],
                Intrinsic::IoPure {
                    result: name("T"),
                    value: name("x"),
                },
            ),
        ),
        documented(
            &["The description that performs `m`, then whatever `f` makes of its result."],
            operation(
                "bind",
                &["A", "B", "m", "f"],
                Intrinsic::IoBind {
                    from: name("A"),
                    to: name("B"),
                    action: name("m"),
                    continuation: name("f"),
                },
            ),
        ),
        documented(
            &[
                "The description that suspends until a handle of `on` may be ready or a latch of `tripped` is tripped, then goes on as `rest`; whoever drops it instead performs `cancel`. A host that ends a program goes on as `rest` with nothing moved, where `on` is empty, to say that nothing ever will.",
                "",
                "It waits on nothing itself: whoever advances it decides what a suspension means. The host waits on `on` and advances `rest`; a combinator runs something else first, or drops it after performing `cancel`. A latch is tripped by the program alone, so the host, which waits while nothing of the program runs, never reads one: a suspension on no handle that reaches it is a deadlock.",
            ],
            operation(
                "suspend",
                &["T", "on", "tripped", "cancel", "rest"],
                Intrinsic::IoSuspend {
                    result: name("T"),
                    on: name("on"),
                    tripped: name("tripped"),
                    cancel: name("cancel"),
                    rest: name("rest"),
                },
            ),
        ),
        documented(
            &[
                "The description that performs `m` and hands its value to `done`, or, where `m` suspends, its `on`, `tripped`, `cancel` and `rest` to `suspended`: the one place a suspension is caught rather than passed out.",
            ],
            operation(
                "advance",
                &["A", "R", "m", "done", "suspended"],
                Intrinsic::IoAdvance {
                    from: name("A"),
                    to: name("R"),
                    action: name("m"),
                    done: name("done"),
                    suspended: name("suspended"),
                },
            ),
        ),
    ]
}

// The values of the `/sys/Handle` type: the three standard streams.
fn handle_ops() -> Vec<Decl> {
    vec![
        documented(
            &["The stream the host feeds the program."],
            constant("stdin", Intrinsic::Handle(StdioCodes::STDIN)),
        ),
        documented(
            &["The stream the program writes its output to."],
            constant("stdout", Intrinsic::Handle(StdioCodes::STDOUT)),
        ),
        documented(
            &["The stream the program writes its diagnostics to."],
            constant("stderr", Intrinsic::Handle(StdioCodes::STDERR)),
        ),
    ]
}

/// The wire-code mirror: the guest counterpart of ABI wire codes, so the standard library compares against named constants the host derives from the same source. Each module is one set of `curios-abi`'s table of codes (`code_sets`), named as the set is, and holds each code the table gives a name the guest reads it by, at that name: nothing here spells a code or its name a second time. A set whose codes the guest reads by no name mints no module.
///
/// `/sys/status` holds one value more, `failures`: the code of every failure the table names, in its order. The standard library names each as a case of `/std/Io/Error/Reason`, and its own test holds it to the list, so a status the table gains is a case the library is refused until it has.
fn code_modules() -> Vec<SysModule> {
    code_sets()
        .into_iter()
        .filter(|set| !set.codes.is_empty())
        .map(|set| {
            let minted = set
                .codes
                .iter()
                .map(|code| pub_def(code.guest, nat(), nat_lit(code.value)));
            let failures = (set.name == "status").then(|| {
                pub_def(
                    "failures",
                    intrinsic(Intrinsic::ListType(nat())),
                    intrinsic(Intrinsic::List {
                        element: nat(),
                        items: Failure::NAMED
                            .iter()
                            .map(|failure| nat_lit(failure.code()))
                            .collect(),
                    }),
                )
            });

            SysModule::ops(set.name, minted.chain(failures).collect())
        })
        .collect()
}

/// The Unicode Character Database `curios-unicode` pins, as `/std/Char` reads it: `/sys/unicode` holds each property's table as `Bytes`, a byte for each of its first `page` scalars as [`PACKED_PAGE`] states them and then runs of `run` bytes as [`PACKED_RUN`] states them, the three a grapheme cluster reads as one table whose code counts the second's classes in `conjunct` and the third in `pictographic`, as [`PACKED_CONJUNCT`] and [`PACKED_PICTOGRAPHIC`] state them, each mapping's as a page of what as many scalars become, three bytes each, beside records of `record` bytes as [`PACKED_RECORD`] states them, each decomposition's in entries of `entry` bytes as [`PACKED_ENTRY`] states them beside the scalars they name, and the composites in records of `composite` bytes as [`PACKED_COMPOSITE`] states them; each class set's codes are a module of their own, named for the property, holding each class's code at its name, the code of the class a scalar no run names as `missing`, and every code as `codes` — what the standard library's cases are held to, as `/sys/status/failures` holds `/std/Io/Error`'s. Nothing here spells a class, a run or a record.
fn unicode_modules() -> Vec<SysModule> {
    let run = u64::try_from(PACKED_RUN).expect("a run's size fits a natural");
    let record = u64::try_from(PACKED_RECORD).expect("a record's size fits a natural");
    let entry = u64::try_from(PACKED_ENTRY).expect("an entry's size fits a natural");
    let composite = u64::try_from(PACKED_COMPOSITE).expect("a composite's size fits a natural");
    let tables = packed_tables()
        .into_iter()
        .chain(packed_mappings())
        .chain(packed_normalization())
        .map(|table| pub_def(table.name, bytes(), bytes_lit(table.bytes)))
        .chain([
            pub_def("page", nat(), nat_lit(u64::from(PACKED_PAGE))),
            pub_def("run", nat(), nat_lit(run)),
            pub_def("conjunct", nat(), nat_lit(u64::from(PACKED_CONJUNCT))),
            pub_def(
                "pictographic",
                nat(),
                nat_lit(u64::from(PACKED_PICTOGRAPHIC)),
            ),
            pub_def("record", nat(), nat_lit(record)),
            pub_def("entry", nat(), nat_lit(entry)),
            pub_def("composite", nat(), nat_lit(composite)),
        ])
        .collect();
    let codes = class_codes().into_iter().map(|set| {
        let named = set
            .codes
            .iter()
            .map(|&(name, code)| pub_def(name, nat(), nat_lit(u64::from(code))));
        let missing = pub_def("missing", nat(), nat_lit(u64::from(set.missing)));
        let every = pub_def(
            "codes",
            intrinsic(Intrinsic::ListType(nat())),
            intrinsic(Intrinsic::List {
                element: nat(),
                items: set
                    .codes
                    .iter()
                    .map(|&(_, code)| nat_lit(u64::from(code)))
                    .collect(),
            }),
        );

        SysModule::ops(set.property, named.chain([missing, every]).collect())
    });

    std::iter::once(SysModule::ops("unicode", tables))
        .chain(codes)
        .collect()
}

/// The carriers' modules: the carriers in the order the root lists them, each holding its type former and the intrinsic operations over it, and hoisting the type to the root.
fn declared(syntax: &SyntaxRegistry) -> Vec<SysModule> {
    vec![
        SysModule::carrier(
            "Nat",
            &["The whole numbers from zero up, with no highest."],
            constant("Nat", Intrinsic::NatType),
            items(nat_ops()),
        ),
        SysModule::carrier(
            "Byte",
            &["A single byte, from zero through 255."],
            constant("Byte", Intrinsic::ByteType),
            items(byte_ops()),
        ),
        SysModule::carrier(
            "Int",
            &["The whole numbers, negative and not, with no least and no greatest."],
            constant("Int", Intrinsic::IntType),
            items(int_ops()),
        ),
        SysModule::carrier(
            "Flt",
            &["A binary64 floating-point number."],
            constant("Flt", Intrinsic::FltType),
            items(flt_ops()),
        ),
        SysModule::carrier(
            "Bytes",
            &["A packed run of bytes, written `0x[…]`."],
            constant("Bytes", Intrinsic::BytesType),
            items(bytes_ops()),
        ),
        // The propositions sit beside the decision they reflect: `Holds` at whatever it is handed, and `True` and `False` at each decision.
        SysModule::carrier(
            "Bool",
            &["The two truth values, `true` and `false`."],
            constant("Bool", Intrinsic::BoolType),
            propositions(syntax),
        ),
        SysModule::carrier(
            "Handle",
            &[
                "Something the host opened for the program and holds: a file, a socket, a listener, a child process or another of its resources, or one of the three standard streams.",
            ],
            constant("Handle", Intrinsic::HandleType),
            items(handle_ops()),
        ),
        SysModule::carrier(
            "List",
            &["A run of values of one type, written `[…]`."],
            operation("List", &["T"], Intrinsic::ListType(name("T"))),
            items(list_ops()),
        ),
        SysModule::carrier(
            "Box",
            &[
                "One value kept for whoever holds the box: read with `get`, written with `set`, and changed with `change` by a pure function of what it holds. Nothing waits inside a change, so no branch sees a change half made, and no cancellation leaves one.",
                "",
                "A box is shared, not copied: every copy of a value holding it holds the one box. A change is one box's: two boxes are two places, and changes to them one after the other are seen apart by any branch that runs between them. A value read with `get` and kept across a wait may be stale by the time it is used; a change computed from the value `change` hands its function is not.",
            ],
            operation("Box", &["T"], Intrinsic::BoxType(name("T"))),
            items(box_ops()),
        ),
        SysModule::carrier(
            "Io",
            &[
                "A description of something the host does, yielding a `T`.",
                "",
                "Holding one performs nothing: a description runs by being the program's tail, so forcing the same one twice does the work twice, and there is no operation taking an `Io(T)` back to a `T`.",
            ],
            operation("Io", &["T"], Intrinsic::IoType(name("T"))),
            // The latch is declared here in place, its type beside the module of its operations, as `True` and `False` are in `Bool`: what a wait waits on that the program itself moves is `Io`'s.
            [
                items(io_ops()),
                vec![
                    documented(
                        &["A mark tripped once that stays tripped: what a wait waits on that the program itself moves."],
                        constant("Latch", Intrinsic::LatchType),
                    )
                    .into_item(),
                    pub_mod("Latch", items(latch_ops())),
                ],
            ]
            .concat(),
        ),
    ]
}

/// Construct the generated `/sys` surface module.
///
/// **One declared roster.** Every `/sys` module is a `SysModule` with a label: the carriers, written here from the intrinsic table, then the wire-code mirror and the Unicode tables. `Eq` stands beside them at the root. No host operation is declared here: a host's rows are `foreign` declarations of `/std`, in the module that reads each.
///
/// Public for `curios-prelude`'s suite, which asks what the roster declares; the prelude's build takes it through [`sys_source`].
pub fn sys_module(syntax: &SyntaxRegistry) -> Module {
    let items = declared(syntax)
        .into_iter()
        .chain(code_modules())
        .chain(unicode_modules())
        .flat_map(SysModule::into_items)
        .chain([eq_decl()])
        .collect();

    Module::built(items)
}

/// What `/sys` is, for its record. No consumer reads this page — `curios document --std` renders `/std`'s — but the record is what `/std` adopts its declarations out of, and a record states what it is about.
const SYS_DESCRIPTION: &str = "The compiler's own root: every intrinsic type former with the operations over it, and the propositions those operations state their preconditions in.";

/// The `/sys` root, supplied whole by `sys_module` — the first unit of the prelude fold, which nothing precedes.
///
/// **It documents itself, and that is what makes `/std`'s pages possible.** A declaration `/std` re-exports out of `/sys` is rendered from `/sys`'s *surface tree*, which no unit keeps — a `PreparedText` carries resolution tables and a lowered module, never the items they were read from. So `/sys`'s record is made from this source, and `/std`'s adopts declarations out of it rather than re-deriving them from items it cannot reach.
pub fn sys_source() -> RootSource {
    let mut modules = RootSource::supplied();
    modules.insert_root(SYNTAX.roots.sys, RootKind::Internal, sys_module(&SYNTAX));

    modules.documented(SYNTAX.roots.sys, Some(SYS_DESCRIPTION))
}
