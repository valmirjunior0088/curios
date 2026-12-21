//! A growth: an ordinary program written along one axis an author grows — longer, wider, deeper, under more binders, or holding a larger literal — which the growth suites compile and the bench's measurement of growth counts.

use {
    super::guard_chain,
    curios_common::fill,
    std::{fmt::Write, iter},
};

/// One axis a program grows along. Each writes a whole program whose result reads the process's argument count, so no stage can compute it ahead of the run.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Growth {
    /// `let x{i} = x{i-1} + 1;`, each operator minting the metavariables of its witness, in one function's body.
    LetPlus,
    /// `let x{i} = Nat/add(x{i-1}, 1);`, the same chain written as calls, which mint nothing.
    LetCall,
    /// `let _ = /std/print("x")!;` in one `Io` block: each statement binds its continuation's parameter.
    Statements,
    /// Top-level definitions, each one more than the last.
    Definitions,
    /// Top-level functions, each calling the last.
    Functions,
    /// Top-level string definitions.
    Strings,
    /// A list literal of numerals.
    List,
    /// A list literal of elements computed from the argument count.
    ListOpen,
    /// A match of numeral arms.
    Arms,
    /// A function of so many parameters, adding its first and its last.
    Parameters,
    /// A function of so many parameters, adding them all: every operator stands under every parameter.
    ParametersSummed,
    /// A function of so many parameters whose codomain claims their sum equal to itself: every operator's metavariables are born under every parameter, sharing one spine, and closing the parameters over the codomain captures it.
    CodomainSummed,
    /// `let x{i} = n + i;` in one function's body, then a lambda adding them all, applied once: the lambda's body names every binding, and every operator in it stands under the lambda's binder.
    LetsSummed,
    /// A function of so many parameters, each the summand of a call nested over the one before, claiming by `Eq/refl()` that the spine's product with the same spine over one more parameter commutes: two factors of one shape, parted at their innermost leaf, which the fold orders by rank.
    ProductCommuted,
    /// An anonymous tuple of so many members.
    Tuple,
    /// A structure of so many fields, built and read.
    Fields,
    /// A structure of so many fields and so many functions, each reading the last field of the one it takes.
    StructReaders,
    /// An inductive type of so many constructors, matched once.
    Constructors,
    /// An inductive type of so many constructors and so many top-level values, each one of its constructors: each value is evaluated where its unit is erased.
    Values,
    /// An inductive type of so many constructors and so many functions, each matching it with one arm and a catch-all.
    DefaultedMatches,
    /// A parameterized inductive type of so many constructors and so many proofs, each that two constructions of its last constructor are one.
    ComparedConstructions,
    /// A closed tuple alias of so many fields and so many functions, each projecting the first field of the parameter it types.
    AliasReaders,
    /// A closed function-type alias of so many domains and so many functions, each taking a parameter it types and leaving it unread.
    ArrowAliasReaders,
    /// A concept of so many methods, each a wrapper of its own, satisfied once and called once.
    Methods,
    /// Calls of an identity function, each the argument of the next.
    Calls,
    /// Parentheses, each around the next.
    Parentheses,
    /// `1 + (1 + (… + a))`, nested to the right.
    RightPlus,
    /// `a + 1 + … + 1`, one left-leaning chain.
    LeftPlus,
    /// Matches, each the last arm of the one around it.
    Matches,
    /// Matches, each on the option the `let` before it binds and binding the next.
    ChainedMatches,
    /// Self-tail loops, each called once from the entry: each a continuation jumps enter once contified into it.
    Loops,
    /// Lambdas, each the body of the one around it, applied in turn.
    Lambdas,
    /// Singleton list literals, each the element of the next.
    Lists,
    /// Parenthesized `let`s, each the tail of the one around it.
    Lets,
    /// One curried arrow type of so many parameters.
    Arrow,
    /// Arrow types, each the domain of the next.
    ArrowDomains,
    /// Tuple types, each the first field of the next, typing a top-level function's parameter.
    TupleTypes,
    /// Tuple types of one function field, each the type of the next's parameter.
    TupleTypeSignatures,
    /// Pairs, each the first field of the next, bound by a local `let` that states their type.
    Tuples,
    /// Projections, each of the first field of what the next reads, through [`Growth::Tuples`]'s pairs.
    Projections,
    /// Structure literals, each the field of the next, read back through every field.
    StructLiterals,
    /// Structure literals, each spreading the next.
    Spreads,
    /// List literals, each spreading the next.
    ListSpreads,
    /// Byte literals, each spreading the next.
    BytesSpreads,
    /// One byte literal whose byte is calls of an identity function, each the argument of the next.
    ByteAtoms,
    /// Lambdas, each annotating its parameter by an application of the next.
    Annotations,
    /// Matches, each the scrutinee of the next.
    MatchHeads,
    /// Matches, each the guard of the next's one guarded arm.
    Guards,
    /// Matches, each the value the next's bind guard takes apart.
    BindGuards,
    /// Headless matches, each the guarded arm's body or the default of the next, by turns.
    HeadlessMatches,
    /// Parenthesized `let`s, each the value the next binds.
    LetValues,
    /// Local functions, each defined in the body of the next.
    LocalFunctions,
    /// Actions, each the result of the next, each run by a `!`.
    Bangs,
    /// Tuple patterns, each the first field of the next, taking apart a parameter in a `let`.
    TuplePatterns,
    /// Structure patterns, each the field of the next, as a top-level function's parameter.
    StructPatterns,
    /// Constructor patterns, each the argument of the next, taking apart a parameter in a `let`.
    VariantPatterns,
    /// Tuple patterns, each the first field of the next, as a match arm's.
    TupleMatchPatterns,
    /// Structure patterns, each the field of the next, as a match arm's.
    StructMatchPatterns,
    /// Constructor patterns, each the argument of the next, as a bind guard's.
    VariantMatchPatterns,
    /// List patterns, each the element of the next, as a match arm's.
    ListMatchPatterns,
    /// Modules, each declared in the next.
    Modules,
    /// An inductive type, a structure, a concept and its witness, each holding [`Growth::TupleTypes`]'s nest.
    Declarations,
    /// A test whose claim is calls of an identity function, each the argument of the next.
    Tests,
    /// One string literal of so many characters.
    StringLiteral,
    /// Recursive families, each holding the one before it, each spelt by its derived `Spell` witness, the last compared through a definition that spells as it does: the comparison decides two instances of each link's spelling by what its unfolding holds, and reads every link below.
    WitnessChain,
    /// Recursive functions, each spelling a family that holds the one before it through `Spell/call` and calling the function before it by name, the last compared through a definition that spells as it does.
    FunctionChain,
    /// A match of so many guards over one number, each arm discharging two bounds over it from its own guard ([`guard_chain`]): each stuck form is put to every guard above it.
    GuardChain,
}

impl Growth {
    /// Every growth, in the order a table lists them.
    pub const ALL: [Growth; 67] = [
        Growth::LetPlus,
        Growth::LetCall,
        Growth::Statements,
        Growth::Definitions,
        Growth::Functions,
        Growth::Strings,
        Growth::List,
        Growth::ListOpen,
        Growth::Arms,
        Growth::Parameters,
        Growth::ParametersSummed,
        Growth::CodomainSummed,
        Growth::LetsSummed,
        Growth::ProductCommuted,
        Growth::Tuple,
        Growth::Fields,
        Growth::StructReaders,
        Growth::Constructors,
        Growth::Values,
        Growth::DefaultedMatches,
        Growth::ComparedConstructions,
        Growth::AliasReaders,
        Growth::ArrowAliasReaders,
        Growth::Methods,
        Growth::Calls,
        Growth::Parentheses,
        Growth::RightPlus,
        Growth::LeftPlus,
        Growth::Matches,
        Growth::ChainedMatches,
        Growth::Loops,
        Growth::Lambdas,
        Growth::Lists,
        Growth::Lets,
        Growth::Arrow,
        Growth::ArrowDomains,
        Growth::TupleTypes,
        Growth::TupleTypeSignatures,
        Growth::Tuples,
        Growth::Projections,
        Growth::StructLiterals,
        Growth::Spreads,
        Growth::ListSpreads,
        Growth::BytesSpreads,
        Growth::ByteAtoms,
        Growth::Annotations,
        Growth::MatchHeads,
        Growth::Guards,
        Growth::BindGuards,
        Growth::HeadlessMatches,
        Growth::LetValues,
        Growth::LocalFunctions,
        Growth::Bangs,
        Growth::TuplePatterns,
        Growth::StructPatterns,
        Growth::VariantPatterns,
        Growth::TupleMatchPatterns,
        Growth::StructMatchPatterns,
        Growth::VariantMatchPatterns,
        Growth::ListMatchPatterns,
        Growth::Modules,
        Growth::Declarations,
        Growth::Tests,
        Growth::StringLiteral,
        Growth::WitnessChain,
        Growth::FunctionChain,
        Growth::GuardChain,
    ];
}

// The entries of compilation's findings that hold a cost of growths, each by its title, named by the sweep where a growth is compiled below its depth and by the bench where a stage of one grows past its slope.

/// The entry that holds [`Growth::Modules`]' cost.
pub const MODULES_NEST: &str =
    "compilation's findings, Modules nested n deep are read in about the square of n";

/// The entry that holds the cost of a nest of arms.
pub const MATCHES_NEST: &str = "compilation's findings, Matches nested n deep on a local are checked in about the square of n, or the cube on a term over one";

/// The decision that holds the price of a signature nested deep: each level of its classification is paid for from the budget, by both checkers.
pub const LEVELS_ARE_PAID: &str = "soundness's decisions, A reduction step costs what it builds";

/// The entry that holds the cost of a term whose type nests with it.
pub const TYPES_NEST: &str = "compilation's findings, A term whose type nests as deep as the term does is checked in about the cube of its depth, and erased in about its square";

/// The entries that hold the cost of a pattern tree: the one the lowering reads again at each level, and the one the parser copies at each level it tries one, a nest of tuples of names among them.
pub const PATTERNS_NEST: &str = "compilation's findings, A tuple pattern a `let` takes apart, nested n deep, is lowered in about the cube of n and reads Core nodes in its square, and A pattern nested n deep is parsed holding about the square of n nodes";

/// The entry that holds the cost of a tuple pattern a `let` or a parameter takes apart level by level, and the certifier's over every nested pattern.
pub const PATTERNS_TAKEN_APART: &str = "compilation's findings, Uncertain: a tuple pattern nested n deep under a `let` or a parameter is elaborated past the slope, and the certifier is read past it over every nested pattern";

/// The specification that holds the cost of a constructor pattern whose arm solves a variable at each level.
pub const CONSTRUCTOR_PATTERNS_NEST: &str =
    "compilation/204, A binder opened again moves only what reads it";

/// The entry that holds [`Growth::LocalFunctions`]' cost.
pub const LOCAL_FUNCTIONS_CHAIN: &str = "compilation's findings, An item whose local functions each call the one before is erased in about the cube of their count";

/// The entry that holds the cost of a nest of list literals in the code generators.
pub const LISTS_GENERATED: &str = "compilation's findings, A list literal nested n deep takes Binaryen and Cranelift about the square of n";

/// The entry that holds the cost of a nest of list literals in elaboration.
pub const LISTS_ELABORATED: &str = "compilation's findings, Uncertain: a list literal nested n deep is elaborated in about the square of n, by a walk other than re-validation";

/// The entry that holds the cost of a sum over a value read at run time, Binaryen's.
pub const PRODUCTS_ADD: &str = "compilation's findings, One expression adding a few hundred products takes Binaryen a time that grows faster than its length, nearly all in one pass";

/// The program `growth` writes at `size`.
pub fn grown(growth: Growth, size: usize) -> String {
    let last = size - 1;
    match growth {
        Growth::LetPlus => chain(size, |previous| format!("{previous} + 1")),
        Growth::LetCall => chain(size, |previous| format!("Nat/add({previous}, 1)")),
        Growth::Statements => {
            let statements = "    let _ = /std/print(\"x\")!;\n".repeat(size);
            fill!(
                "let entry() -> /std/Io({}) =>\n${statements}    /std/print(\"\\n\");\n\nentry()\n",
                statements,
            )
        }
        Growth::Definitions => {
            let mut definitions = "let c0: Nat = 0;\n".to_string();
            for index in 1..size {
                writeln!(definitions, "let c{index}: Nat = c{} + 1;", index - 1)
                    .expect("a string takes a line");
            }
            program(&definitions, &format!("c{last} + a"))
        }
        Growth::Functions => {
            let mut definitions = "let g0(x: Nat) -> Nat => x;\n".to_string();
            for index in 1..size {
                writeln!(
                    definitions,
                    "let g{index}(x: Nat) -> Nat => g{}(x) + 1;",
                    index - 1
                )
                .expect("a string takes a line");
            }
            program(&definitions, &format!("g{last}(a)"))
        }
        Growth::Strings => {
            let definitions = (0..size)
                .map(|index| format!("let s{index}: Str = \"s{index}\";\n"))
                .collect::<String>();
            program(&definitions, &format!("Str/length(s{last}) + a"))
        }
        Growth::List => {
            let elements = joined((0..size).map(|index| index.to_string()), ", ");
            program(
                &format!("let xs: /std/List(Nat) = [{elements}];\n"),
                "/std/List/length(xs) + a",
            )
        }
        Growth::ListOpen => {
            let elements = joined(
                (0..size).map(|index| match index % 2 {
                    0 => "a".to_string(),
                    _ => format!("a + {index}"),
                }),
                ", ",
            );
            program(
                &format!("let f(a: Nat) -> /std/List(Nat) => [{elements}];\n"),
                "/std/List/length(f(a))",
            )
        }
        Growth::Arms => {
            let arms = (0..size)
                .map(|index| format!("    | {index} => {}\n", index + 1))
                .collect::<String>();
            program(
                &format!("let f(k: Nat) -> Nat =>\n    match k\n{arms}    | _ => 0\n    end;\n"),
                "f(a)",
            )
        }
        Growth::Parameters => program(
            &format!("let f({}) -> Nat => x0 + x{last};\n", parameters(size)),
            &format!("f({})", repeated("a", size, ", ")),
        ),
        Growth::ParametersSummed => program(
            &format!(
                "let f({}) -> Nat => {};\n",
                parameters(size),
                joined((0..size).map(|index| format!("x{index}")), " + ")
            ),
            &format!("f({})", repeated("a", size, ", ")),
        ),
        Growth::CodomainSummed => {
            let sum = joined((0..size).map(|index| format!("x{index}")), " + ");
            program(
                &format!(
                    "let _claim({}) -> /std/Eq()({sum}, {sum}) => /std/Eq/refl();\n",
                    parameters(size)
                ),
                "a",
            )
        }
        Growth::LetsSummed => {
            let mut body = "let f(n: Nat) -> Nat =>\n".to_string();
            for index in 0..size {
                writeln!(body, "    let x{index} = n + {index};").expect("a string takes a line");
            }
            writeln!(
                body,
                "    let g = (m: Nat) => m + {};\n    g(1);",
                joined((0..size).map(|index| format!("x{index}")), " + ")
            )
            .expect("a string takes a line");
            program(&body, "f(a)")
        }
        Growth::ProductCommuted => {
            // `g(x{size} + g(… g(x1 + leaf)))`: over `x0` and over `u`, two factors of one shape.
            let spine = |leaf: &str| {
                (1..=size).fold(leaf.to_string(), |inner, index| {
                    format!("g(x{index} + {inner})")
                })
            };
            let (over_x0, over_u) = (spine("x0"), spine("u"));
            program(
                &format!(
                    "let f(g: (Nat) -> Nat, u: Nat, {}) -> Nat =>\n    let _commuted: /std/Eq()({over_x0} * {over_u}, {over_u} * {over_x0}) = /std/Eq/refl();\n    x0;\n",
                    parameters(size + 1)
                ),
                &format!("f((v: Nat) => v, a, {})", repeated("a", size + 1, ", ")),
            )
        }
        Growth::Tuple => program(
            &format!(
                "let f(a: Nat) -> Nat =>\n    let t = ({});\n    a;\n",
                repeated("a", size, ", ")
            ),
            "f(a)",
        ),
        Growth::Fields => {
            let fields = joined((0..size).map(|index| format!("f{index}: Nat")), ", ");
            let values = joined((0..size).map(|index| format!("f{index} = a")), ", ");
            program(
                &fill!(
                    "struct S: Type { ${fields} }\n\nlet f(a: Nat) -> Nat =>\n    let s = S { ${values} };\n    s.f${last};\n",
                    fields,
                    values,
                    last,
                ),
                "f(a)",
            )
        }
        Growth::StructReaders => {
            let fields = joined((0..size).map(|index| format!("f{index}: Nat")), ", ");
            let readers = (0..size)
                .map(|index| format!("let g{index}(s: S) -> Nat => s.f{last};\n"))
                .collect::<String>();
            program(
                &fill!(
                    "struct S: Type { ${fields} }\n\n${readers}",
                    fields,
                    readers
                ),
                "a",
            )
        }
        Growth::Constructors => {
            let constructors = (0..size)
                .map(|index| format!("| k{index}()\n"))
                .collect::<String>();
            let arms = (0..size)
                .map(|index| format!("    | k{index}() => {index}\n"))
                .collect::<String>();
            program(
                &format!(
                    "induct K: Type\n{constructors}end\n\nlet f(k: K) -> Nat =>\n    match k\n{arms}    end;\n"
                ),
                &format!("f(K/k{last}()) + a"),
            )
        }
        Growth::Values => {
            let constructors = (0..size)
                .map(|index| format!("| k{index}()\n"))
                .collect::<String>();
            let values = (0..size)
                .map(|index| format!("let v{index}: K = K/k{index}();\n"))
                .collect::<String>();
            program(
                &format!("induct K: Type\n{constructors}end\n\n{values}"),
                &format!("match v{last} | k0() => 0 | _ => a end"),
            )
        }
        Growth::DefaultedMatches => {
            let constructors = (0..size)
                .map(|index| format!("| k{index}()\n"))
                .collect::<String>();
            let matches = (0..size)
                .map(|index| {
                    format!(
                        "let g{index}(k: K) -> Nat => match k | k{last}() => {index} | _ => 0 end;\n"
                    )
                })
                .collect::<String>();
            program(
                &format!("induct K: Type\n{constructors}end\n\n{matches}"),
                "a",
            )
        }
        Growth::ComparedConstructions => {
            let constructors = (0..size)
                .map(|index| format!("| k{index}(A)\n"))
                .collect::<String>();
            let proofs = (0..size)
                .map(|index| {
                    format!(
                        "let e{index}: /std/Eq()(W/k{last}(Nat/add({index}, 1)), W/k{last}({index} + 1)) = /std/Eq/refl();\n"
                    )
                })
                .collect::<String>();
            program(
                &format!("induct W(A: Type): Type\n{constructors}end\n\n{proofs}"),
                "a",
            )
        }
        Growth::AliasReaders => {
            let readers = (0..size)
                .map(|index| format!("let f{index}(x: T) -> Nat => x.0;\n"))
                .collect::<String>();
            program(
                &format!(
                    "let T: Type = {{{}}};\n{readers}",
                    repeated("Nat", size, ", ")
                ),
                "a",
            )
        }
        Growth::ArrowAliasReaders => {
            let readers = (0..size)
                .map(|index| format!("let g{index}(_f: F) -> Nat => {index};\n"))
                .collect::<String>();
            program(
                &format!(
                    "let F: Type = ({}) -> Nat;\n{readers}",
                    repeated("Nat", size, ", ")
                ),
                "a",
            )
        }
        Growth::Methods => {
            let methods = (0..size)
                .map(|index| format!("    m{index}(A) -> A,\n"))
                .collect::<String>();
            let fields = (0..size)
                .map(|index| format!("    m{index}(x) => x,\n"))
                .collect::<String>();
            program(
                &fill!(
                    "concept C(A: Type): pub Type {\n${methods}}\n\nsatisfy C(Nat) {\n${fields}}\n",
                    methods,
                    fields,
                ),
                &format!("C/m{last}(a)"),
            )
        }
        Growth::Calls => program(
            "let f(n: Nat) -> Nat => n;\n",
            &format!("{}a{}", "f(".repeat(size), ")".repeat(size)),
        ),
        Growth::Parentheses => program("", &format!("{}a{}", "(".repeat(size), ")".repeat(size))),
        Growth::RightPlus => program(
            "",
            &format!("{}a{}", "1 + (".repeat(size), ")".repeat(size)),
        ),
        Growth::LeftPlus => program("", &format!("a{}", " + 1".repeat(size))),
        Growth::Matches => {
            let term = (0..size).fold("a".to_string(), |inner, index| {
                format!("match a | 0 => {index} | _ => {inner} end")
            });
            program(&format!("let f(a: Nat) -> Nat => {term};\n"), "f(a)")
        }
        Growth::Loops => {
            let mut definitions = String::new();
            for index in 0..size {
                writeln!(
                    definitions,
                    "let loop{index}(n: Nat, acc: Nat) -> Nat => match n | 0 => acc | p + 1 => loop{index}(p, acc + {}) end;",
                    index + 1
                )
                .expect("a string takes a line");
            }
            let result = joined((0..size).map(|index| format!("loop{index}(a, 0)")), " + ");
            program(&definitions, &result)
        }
        Growth::ChainedMatches => {
            let mut body =
                "let f(a: Nat) -> Nat =>\n    let o0: /std/Option(Nat) = /std/Option/some(a);\n"
                    .to_string();
            for index in 1..size {
                writeln!(
                    body,
                    "    let o{index}: /std/Option(Nat) = match o{} | some(x) => /std/Option/some(x + 1) | none() => /std/Option/none() end;",
                    index - 1
                )
                .expect("a string takes a line");
            }
            writeln!(body, "    match o{last} | some(x) => x | none() => 0 end;")
                .expect("a string takes a line");
            program(&body, "f(a)")
        }
        Growth::Lambdas => {
            let lambdas = (0..size)
                .map(|index| format!("(x{index}) => "))
                .collect::<String>();
            program(
                &format!("let g: {}Nat = {lambdas}x0;\n", "(Nat) -> ".repeat(size)),
                &format!("g{}", "(a)".repeat(size)),
            )
        }
        Growth::Lists => {
            let type_ = (0..size).fold("Nat".to_string(), |inner, _| format!("/std/List({inner})"));
            program(
                &format!(
                    "let f(a: Nat) -> {type_} => {}a{};\n",
                    "[".repeat(size),
                    "]".repeat(size)
                ),
                "/std/List/length(f(a))",
            )
        }
        Growth::Lets => {
            let term = (0..size).rev().fold(format!("x{last}"), |tail, index| {
                let value = match index {
                    0 => "a".to_string(),
                    _ => format!("x{}", index - 1),
                };
                format!("(() => let x{index} = {value}; {tail})()")
            });
            program(&format!("let f(a: Nat) -> Nat => {term};\n"), "f(a)")
        }
        Growth::Arrow => program(
            &format!("let T: Type = {}Nat;\n", "(Nat) -> ".repeat(size)),
            "a",
        ),
        Growth::ArrowDomains => program(
            &format!(
                "pub let T: Type = {};\n",
                nest(size, "Nat", |inner, _| format!("({inner}) -> Nat"))
            ),
            "a",
        ),
        Growth::TupleTypes => program(
            &format!("pub let g(t: {}) -> Nat => t.1;\n", tuple_type(size)),
            "a",
        ),
        Growth::TupleTypeSignatures => program(
            &format!(
                "pub let T: Type = {};\n",
                nest(size, "Nat", |inner, _| fill!(
                    "{m(x: ${inner}) -> Nat}",
                    inner
                ))
            ),
            "a",
        ),
        Growth::Tuples => program(
            &format!(
                "let f(a: Nat) -> Nat =>\n    let t: {} = {};\n    t.1;\n",
                tuple_type(size),
                tuple_value(size, "a")
            ),
            "f(a)",
        ),
        Growth::Projections => program(
            &format!(
                "let f(a: Nat) -> Nat =>\n    let t: {} = {};\n    t{};\n",
                tuple_type(size),
                tuple_value(size, "a"),
                ".0".repeat(size)
            ),
            "f(a)",
        ),
        Growth::StructLiterals => program(
            &fill!(
                "pub struct Box(A: Type): pub Type { value: A }\n\nlet f(a: Nat) -> Nat =>\n    let b: ${type_} = ${value};\n    b${reads};\n",
                type_ = nest(size, "Nat", |inner, _| format!("Box({inner})")),
                value = nest(size, "a", |inner, _| fill!(
                    "Box { value = ${inner} }",
                    inner
                )),
                reads = ".value".repeat(size),
            ),
            "f(a)",
        ),
        Growth::Spreads => program(
            &fill!(
                "pub struct Box: pub Type { value: Nat }\n\nlet f(a: Nat) -> Nat =>\n    let b = ${value};\n    b.value;\n",
                value = nest(size, "Box { value = a }", |inner, _| fill!(
                    "Box { ..${inner} }",
                    inner
                )),
            ),
            "f(a)",
        ),
        Growth::ListSpreads => program(
            &format!(
                "let f(a: Nat) -> /std/List(Nat) => {};\n",
                nest(size, "[a]", |inner, _| format!("[..{inner}]"))
            ),
            "/std/List/length(f(a))",
        ),
        Growth::BytesSpreads => program(
            &format!(
                "let f(_: Nat) -> /std/Bytes => {};\n",
                nest(size, "0x[]", |inner, _| format!("0x[..{inner}]"))
            ),
            "/std/Bytes/length(f(a))",
        ),
        Growth::ByteAtoms => program(
            &format!(
                "let id(b: /std/Byte) -> /std/Byte => b;\n\nlet f(_: Nat) -> /std/Bytes => 0x[{}0{}];\n",
                "id(".repeat(size),
                ")".repeat(size)
            ),
            "/std/Bytes/length(f(a))",
        ),
        Growth::Annotations => program(
            &format!(
                "let f(a: Nat) -> Nat => ((x: {}) => x)(a);\n",
                nest(size, "Nat", |inner, _| format!("((_: {inner}) => Nat)(0)"))
            ),
            "f(a)",
        ),
        Growth::MatchHeads => program(
            &format!(
                "let f(a: Nat) -> Nat => {};\n",
                nest(size, "a", |inner, index| format!(
                    "match {inner} | 0 => {index} | _ => 1 end"
                ))
            ),
            "f(a)",
        ),
        Growth::Guards => program(
            &format!(
                "let f(a: Nat) -> Nat => match a | _, {} => 1 | _ => 0 end;\n",
                nest(size, "true", |inner, _| format!(
                    "(match a | _, {inner} => true | _ => false end)"
                ))
            ),
            "f(a)",
        ),
        Growth::BindGuards => program(
            &format!(
                "let f(a: Nat) -> Nat => {};\n",
                nest(size, "a", |inner, index| format!(
                    "match a | _, let some(x{index}) = /std/Option/some({inner}) => x{index} | _ => 0 end"
                ))
            ),
            "f(a)",
        ),
        Growth::HeadlessMatches => program(
            &format!(
                "let f(a: Nat) -> Nat => {};\n",
                nest(size, "a", |inner, index| match index % 2 {
                    0 => format!("match | a == {index} => {inner} | _ => 0 end"),
                    _ => format!("match | a == {index} => 0 | _ => {inner} end"),
                })
            ),
            "f(a)",
        ),
        Growth::LetValues => program(
            &format!(
                "let f(a: Nat) -> Nat => {};\n",
                nest(size, "a", |inner, index| format!(
                    "(() => let x{index} = {inner}; x{index})()"
                ))
            ),
            "f(a)",
        ),
        Growth::LocalFunctions => program(
            &format!(
                "let f(a: Nat) -> Nat =>\n    {};\n",
                nest(size, "a", |inner, index| format!(
                    "let g{index}(_: Nat) -> Nat => {inner}; g{index}(a)"
                ))
            ),
            "f(a)",
        ),
        Growth::Bangs => program(
            &format!(
                "pub let g(a: Nat) -> /std/Io(Nat) => {}{};\n",
                nest(size, "/std/Io/pure(a)", |inner, _| format!(
                    "/std/Io/pure({inner})"
                )),
                "!".repeat(size)
            ),
            "a",
        ),
        Growth::TuplePatterns => program(
            &format!(
                "pub let g(t: {}) -> Nat =>\n    let {} = t;\n    x;\n",
                tuple_type(size),
                nest(size, "x", |inner, _| format!("({inner}, _)"))
            ),
            "a",
        ),
        Growth::StructPatterns => program(
            &fill!(
                "pub struct Box(A: Type): pub Type { value: A }\n\npub let g(${pattern}: ${type_}) -> Nat => x;\n",
                pattern = nest(size, "x", |inner, _| fill!(
                    "Box { value = ${inner} }",
                    inner
                )),
                type_ = nest(size, "Nat", |inner, _| format!("Box({inner})")),
            ),
            "a",
        ),
        Growth::VariantPatterns => program(
            &format!(
                "pub induct Wrap(A: Type): pub Type\n| wrap(A)\nend\n\npub let g(w: {}) -> Nat =>\n    let {} = w;\n    x;\n",
                nest(size, "Nat", |inner, _| format!("Wrap({inner})")),
                nest(size, "x", |inner, _| format!("wrap({inner})"))
            ),
            "a",
        ),
        Growth::TupleMatchPatterns => program(
            &format!(
                "pub let g(t: {}) -> Nat =>\n    match t | {} => x end;\n",
                tuple_type(size),
                nest(size, "x", |inner, _| format!("({inner}, _)"))
            ),
            "a",
        ),
        Growth::StructMatchPatterns => program(
            &fill!(
                "pub struct Box(A: Type): pub Type { value: A }\n\npub let g(b: ${type_}) -> Nat =>\n    match b | ${pattern} => x end;\n",
                type_ = nest(size, "Nat", |inner, _| format!("Box({inner})")),
                pattern = nest(size, "x", |inner, _| fill!(
                    "Box { value = ${inner} }",
                    inner
                )),
            ),
            "a",
        ),
        Growth::VariantMatchPatterns => program(
            &format!(
                "pub let g(a: Nat, o: {}) -> Nat =>\n    match a | _, let {} = o => 1 | _ => 0 end;\n",
                nest(size, "Nat", |inner, _| format!("/std/Option({inner})")),
                nest(size, "0", |inner, _| format!("some({inner})"))
            ),
            "a",
        ),
        Growth::ListMatchPatterns => program(
            &format!(
                "pub let g(t: {}) -> Nat =>\n    match t | {} => 1 | _ => 0 end;\n",
                nest(size, "Nat", |inner, _| format!("/std/List({inner})")),
                nest(size, "0", |inner, _| format!("[{inner}]"))
            ),
            "a",
        ),
        Growth::Modules => program(
            &format!(
                "{}\n",
                nest(size, "pub let v: /std/Nat = 1;", |inner, index| fill!(
                    "pub mod m${index} { ${inner} }",
                    index,
                    inner,
                ))
            ),
            "a",
        ),
        Growth::Declarations => program(
            &fill!(
                "pub induct F: pub Type\n| mk(${type_})\nend\n\npub struct S: pub Type { f: ${type_} }\n\npub concept C(A: Type): pub Type { m: ${type_} }\n\nsatisfy C(Nat) { m = ${value} }\n",
                type_ = tuple_type(size),
                value = tuple_value(size, "1"),
            ),
            "a",
        ),
        Growth::Tests => program(
            &format!(
                "pub let id(b: /std/Bool) -> /std/Bool => b;\n\ntest deep => /std/Test/assert(\"holds\", {}true{});\n",
                "id(".repeat(size),
                ")".repeat(size)
            ),
            "a",
        ),
        Growth::StringLiteral => program(
            &format!("let s: Str = \"{}\";\n", "ab".repeat(size / 2)),
            "Str/length(s) + a",
        ),
        Growth::WitnessChain => {
            let mut definitions = families(size);
            for link in 1..=size {
                definitions.push_str(&fill!(
                    "satisfy (@A: Type, use Spell(A)) -> Spell(T${link}(A)) { .. }\n",
                    link
                ));
            }
            writeln!(
                definitions,
                "let shown(@A: Type, use Spell(A), t: T{size}(A)) -> Str => Spell/spell(t);\npub let same(@A: Type, use Spell(A), t: T{size}(A)) -> Eq()(shown(t), Spell/spell(t)) =>\n    Eq/refl();"
            )
            .expect("a string takes a line");
            program(
                &definitions,
                &format!("Str/length(shown({}))", leaves(size)),
            )
        }
        Growth::FunctionChain => {
            let mut definitions = families(size);
            for link in 1..=size {
                let inner = match link {
                    1 => "s(a)".to_string(),
                    _ => format!("f{}(s, a)", link - 1),
                };
                writeln!(
                    definitions,
                    "let f{link}(@A: Type, s: (A) -> Str, t: T{link}(A)) -> Str =>\n    match t\n    | leaf(a) => Spell/call(\"leaf\", [{inner}])\n    | node(l, r) => Spell/call(\"node\", [f{link}(s, l), f{link}(s, r)])\n    end;"
                )
                .expect("a string takes a line");
            }
            writeln!(
                definitions,
                "let shown(@A: Type, s: (A) -> Str, t: T{size}(A)) -> Str => f{size}(s, t);\npub let same(@A: Type, s: (A) -> Str, t: T{size}(A)) -> Eq()(shown(s, t), f{size}(s, t)) =>\n    Eq/refl();"
            )
            .expect("a string takes a line");
            program(
                &definitions,
                &format!("Str/length(shown(Nat/to_str, {}))", leaves(size)),
            )
        }
        Growth::GuardChain => guard_chain(size),
    }
}

/// `size` recursive families after the imports a chain spells through, `T1(A)` holding an `A` at its leaves and each `T{k}(A)` a `T{k - 1}(A)`.
fn families(size: usize) -> String {
    let mut families =
        "use /std/{Eq, Spell}\n\ninduct T1(A: Type): pub Type | leaf(A) | node(T1(A), T1(A)) end\n"
            .to_string();
    for link in 2..=size {
        writeln!(
            families,
            "induct T{link}(A: Type): pub Type | leaf(T{}(A)) | node(T{link}(A), T{link}(A)) end",
            link - 1
        )
        .expect("a string takes a line");
    }
    families
}

/// A value of `T{size}(Nat)`, a leaf at every link down to the argument count.
fn leaves(size: usize) -> String {
    (1..=size).fold("a".to_string(), |inner, link| {
        format!("T{link}/leaf({inner})")
    })
}

/// `step` written `size` times around `seed`, each around the last, handed what it is written around and how many stand inside it.
fn nest(size: usize, seed: &str, step: impl Fn(&str, usize) -> String) -> String {
    (0..size).fold(seed.to_string(), |inner, index| step(&inner, index))
}

/// The tuple type `{{Nat, Nat}, Nat}`, nested `size` deep through its first field.
fn tuple_type(size: usize) -> String {
    nest(size, "Nat", |inner, _| fill!("{${inner}, Nat}", inner))
}

/// A value of [`tuple_type`] at `size`, `leaf` at every place.
fn tuple_value(size: usize, leaf: &str) -> String {
    nest(size, leaf, |inner, _| format!("({inner}, {leaf})"))
}

/// A whole program: `definitions`, then an entry printing `result` over `a`, the argument count.
pub fn program(definitions: &str, result: &str) -> String {
    fill!(
        "use /std/{Nat, Str}\n\n${definitions}\nlet entry() -> /std/Io({}) =>\n    let a = /std/List/length(/std/Proc/args()!);\n    /std/print(Str/concat(Nat/to_str(${result}), \"\\n\"));\n\nentry()\n",
        definitions,
        result,
    )
}

/// `f(n)`, a chain of `size` `let`s in its body, each `line` of the one before.
fn chain(size: usize, line: impl Fn(&str) -> String) -> String {
    let mut body = "let f(n: Nat) -> Nat =>\n    let x0 = n;\n".to_string();
    for index in 1..=size {
        writeln!(
            body,
            "    let x{index} = {};",
            line(&format!("x{}", index - 1))
        )
        .expect("a string takes a line");
    }
    writeln!(body, "    x{size};").expect("a string takes a line");
    program(&body, "f(a)")
}

/// `x0: Nat, …`, `size` of them.
fn parameters(size: usize) -> String {
    joined((0..size).map(|index| format!("x{index}: Nat")), ", ")
}

pub fn repeated(item: &str, size: usize, separator: &str) -> String {
    joined(iter::repeat_n(item.to_string(), size), separator)
}

pub fn joined(items: impl Iterator<Item = String>, separator: &str) -> String {
    items.collect::<Vec<_>>().join(separator)
}
