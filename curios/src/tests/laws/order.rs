//! The order stays out of conversion: what a comparison of `Nat`, `Int` or `Char` says past its defining equations is a step neither checker takes, and a proof the elaborator writes from the facts in scope.

use {super::*, curios_common::fill};

/// A fact of the order: the comparison a reader is handed, `true` where nothing is, and the one that says the same of every value of `binders`.
struct Fact {
    binders: &'static str,
    given: &'static str,
    follows: &'static str,
}

impl Fact {
    /// The step conversion would take to spare the proof: the two comparisons as one.
    fn step(&self) -> (String, String) {
        let claim = fill!(
            "Eq()(${follows}, ${given})",
            follows = self.follows,
            given = self.given
        );
        (self.binders.to_owned(), claim)
    }

    /// The fact proved by `proof`, from the comparison handed to the one that follows and, where one is handed, back.
    fn proofs(&self, proof: &str) -> Vec<(String, String)> {
        let proved = |given: &str, follows: &str| {
            let binders = fill!(
                "${binders}, given: Holds(${given})",
                binders = self.binders,
                given
            );
            (
                binders,
                fill!("Holds(${follows}) => ${proof}", follows, proof),
            )
        };
        match self.given {
            "true" => vec![proved(self.given, self.follows)],
            given => vec![proved(given, self.follows), proved(self.follows, given)],
        }
    }
}

/// One way conversion is made to decide an order, and the facts it would decide.
struct Way {
    name: &'static str,
    facts: &'static [Fact],
}

const WAYS: &[Way] = &[
    Way {
        name: "A term compared with itself",
        facts: &[
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "x <= x",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "x == x",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "Bool/not(x < x)",
            },
            Fact {
                binders: "i: Int, j: Int",
                given: "true",
                follows: "i <= i",
            },
            Fact {
                binders: "i: Int, j: Int",
                given: "true",
                follows: "i == i",
            },
            Fact {
                binders: "c: Char, d: Char",
                given: "true",
                follows: "Char/le(c, c)",
            },
            Fact {
                binders: "c: Char, d: Char",
                given: "true",
                follows: "Bool/not(Char/lt(c, c))",
            },
        ],
    },
    Way {
        name: "A bound read off a sum, whose naturals are each at least zero",
        facts: &[
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "x < x + 1",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "x <= x + y",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "Bool/not(x + y < x)",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "x + y + 2 <= y + x + 3",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "2 * x + y == y + x + x",
            },
            Fact {
                binders: "i: Int, j: Int",
                given: "true",
                follows: "i < i + 1",
            },
            Fact {
                binders: "i: Int, j: Int",
                given: "true",
                follows: "Bool/not(i == i + 1)",
            },
            Fact {
                binders: "i: Int, j: Int",
                given: "true",
                follows: "i + j - i < j + 1",
            },
            Fact {
                binders: "i: Int, m: Nat, n: Nat",
                given: "true",
                follows: "Int/of_nat(m) + i <= i + Int/of_nat(m)",
            },
            Fact {
                binders: "i: Int, m: Nat, n: Nat",
                given: "true",
                follows: "Int/of_nat(m) <= Int/of_nat(m * n + m)",
            },
        ],
    },
    Way {
        name: "A bound read off a truncated difference, which is at most its minuend",
        facts: &[
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "x - y <= x",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "Bool/not(x < x - y)",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "x - y <= x + 3",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "6 - x <= 6",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "15 - x - 10 < 6",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "7 - x - y <= 7",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "7 - x <= y + 7",
            },
        ],
    },
    Way {
        name: "A summand on both sides, cancelled",
        facts: &[
            Fact {
                binders: "x: Nat, y: Nat, m: Nat",
                given: "x + m <= y + m",
                follows: "x <= y",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "x + y + 1 <= y + y",
                follows: "x < y",
            },
            Fact {
                binders: "i: Int, j: Int, k: Int",
                given: "i + j < i + k",
                follows: "j < k",
            },
            Fact {
                binders: "i: Int, j: Int",
                given: "i < j + 1",
                follows: "i <= j",
            },
        ],
    },
    Way {
        name: "A comparison that fails, read as the one the other way",
        facts: &[
            Fact {
                binders: "x: Nat, y: Nat",
                given: "Bool/not(x <= y)",
                follows: "y < x",
            },
            Fact {
                binders: "i: Int, j: Int",
                given: "Bool/not(i <= j)",
                follows: "j < i",
            },
            Fact {
                binders: "c: Char, d: Char",
                given: "Bool/not(Char/lt(c, d))",
                follows: "Char/ge(c, d)",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "Bool/not(x < y) && Bool/not(y < x)",
                follows: "y <= x && x <= y",
            },
        ],
    },
    Way {
        name: "A natural against zero, which it is at least",
        facts: &[
            Fact {
                binders: "x: Nat, y: Nat",
                given: "x != 0",
                follows: "0 < x",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "x == 0",
                follows: "x <= 0",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "x == 0",
                follows: "x < 1",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "x + y == 0",
                follows: "x + y <= 0",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "x * y != 0",
                follows: "0 < x * y",
            },
            Fact {
                binders: "i: Int, m: Nat, n: Nat",
                given: "Int/of_nat(m) != +0",
                follows: "+0 < Int/of_nat(m)",
            },
        ],
    },
    Way {
        name: "A truncated difference moved across its comparison",
        facts: &[
            Fact {
                binders: "x: Nat, y: Nat, m: Nat",
                given: "x - y <= m",
                follows: "x <= y + m",
            },
            Fact {
                binders: "x: Nat, y: Nat, m: Nat",
                given: "m < x - y",
                follows: "y + m < x",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "x - y == 0",
                follows: "x <= y",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "x - y != 0",
                follows: "y < x",
            },
            Fact {
                binders: "x: Nat, y: Nat, m: Nat",
                given: "x - y == m + 1",
                follows: "x == y + m + 1",
            },
            Fact {
                binders: "x: Nat, y: Nat, m: Nat",
                given: "x - y != m + 1",
                follows: "x != y + m + 1",
            },
            Fact {
                binders: "x: Nat, y: Nat, m: Nat",
                given: "Int/of_nat(x - y) <= Int/of_nat(m)",
                follows: "Int/of_nat(x) <= Int/of_nat(y) + Int/of_nat(m)",
            },
        ],
    },
    Way {
        name: "Two integers read through their difference",
        facts: &[
            Fact {
                binders: "i: Int, j: Int",
                given: "i < j",
                follows: "+0 < j - i",
            },
            Fact {
                binders: "i: Int, j: Int",
                given: "i < j",
                follows: "j - i - 1 >= +0",
            },
            Fact {
                binders: "i: Int, j: Int",
                given: "+0 - i < +0 - j",
                follows: "j < i",
            },
            Fact {
                binders: "i: Int, j: Int",
                given: "i == j",
                follows: "i - j == +0",
            },
        ],
    },
    Way {
        name: "Two sides apart by what divides every coefficient",
        facts: &[
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "x * 2 + 1 != y * 2",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "x * 4 + 6 != y * 2 + 1",
            },
            Fact {
                binders: "i: Int, j: Int",
                given: "true",
                follows: "i * 2 + 1 != j * 2",
            },
            Fact {
                binders: "i: Int, j: Int",
                given: "true",
                follows: "i != -3 - i",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "true",
                follows: "Nat/shl(x, 2) != 3",
            },
            Fact {
                binders: "x: Nat, y: Nat",
                given: "2 * x <= 2 * y + 1",
                follows: "x <= y",
            },
        ],
    },
];

/// What `rows` are refused for: a row of `name` either checker takes as a step.
fn taken(name: &str, facts: &[&Fact]) -> Vec<String> {
    let rows = facts.iter().map(|fact| fact.step()).collect::<Vec<_>>();
    let mut taken = misplaced(IMPORTS, name, &rows, 0);
    taken.extend(misplaced_by_the_certifier(IMPORTS, name, &rows, 0));
    taken
}

#[test]
fn a_fact_of_the_order_is_a_step_neither_checker_takes() {
    let mut found = Vec::new();
    for Way { name, facts } in WAYS {
        found.extend(taken(name, &facts.iter().collect::<Vec<_>>()));
    }
    assert!(found.is_empty(), "{}", found.join("\n"));
}

/// A program stating each proof as an item, after the prover's door.
fn proves(proofs: &[(String, String)]) -> Result<(), String> {
    let items = proofs
        .iter()
        .enumerate()
        .map(|(index, (binders, proved))| {
            fill!(
                "let fact_${index}(${binders}) -> ${proved};\n",
                index,
                binders,
                proved
            )
        })
        .collect::<String>();
    typecheck(&fill!(
        "${IMPORTS}\nuse /std/{prove}\n${items}Io/pure(())",
        IMPORTS,
        items
    ))
    .map(drop)
}

#[test]
fn a_fact_of_the_order_is_proved_from_what_is_handed() {
    let proofs = WAYS
        .iter()
        .flat_map(|way| way.facts)
        .flat_map(|fact| fact.proofs("prove()"))
        .collect::<Vec<_>>();
    if let Err(error) = proves(&proofs) {
        panic!("{error}");
    }
}

/// Three equations that each hold by `Eq/refl()`, and the two a step between them would need: a sum of widened naturals is their sum widened, and `Int`'s comparison of two widened naturals is `Nat`'s. A summand cancelled at one carrier alone leaves the chain held at each link and apart at its ends, so conversion is transitive only where it is cancelled at both or at neither.
#[test]
fn the_chain_across_the_two_carriers_is_held_at_each_link_and_refused_at_its_ends() {
    let widened = "Int/of_nat(a) + Int/of_nat(c) <= Int/of_nat(b) + Int/of_nat(c)";
    let rows = [
        "Eq()(a + c <= b + c, Int/of_nat(a + c) <= Int/of_nat(b + c))".to_owned(),
        fill!(
            "Eq()(Int/of_nat(a + c) <= Int/of_nat(b + c), ${widened})",
            widened
        ),
        "Eq()(Int/of_nat(a) <= Int/of_nat(b), a <= b)".to_owned(),
        fill!("Eq()(${widened}, Int/of_nat(a) <= Int/of_nat(b))", widened),
        "Eq()(a + c <= b + c, a <= b)".to_owned(),
    ]
    .map(|claim| ("a: Nat, b: Nat, c: Nat".to_owned(), claim));
    let mut found = misplaced(IMPORTS, "The chain", &rows, 3);
    found.extend(misplaced_by_the_certifier(IMPORTS, "The chain", &rows, 3));
    assert!(found.is_empty(), "{}", found.join("\n"));
}

/// What reads a comparison and asks for no proof of it: a witness looked up by its key, an argument by its type's index, a function by the case it takes.
const READERS: &str = r#"
use /std/{Show, prove}
use /std/Bool/{False}
use /std/ops/{Cmp}

induct Chosen(b: Bool): pub Type
| chosen()
end

satisfy Show(Chosen(true)) {
    show(_) => "chosen",
}

let taken(_: Chosen(true)) -> Nat =>
    1;

let least(@A: Type, use Cmp(A), a: A, b: A) -> A =>
    match a <= b | true => a | false => b end;
"#;

/// Each reader over a fact of the order is stuck, since it computes the comparison and no proof stands where one could be written. A written match records the case it is in, the other ruled out by the facts in scope.
#[test]
fn a_reader_of_a_comparison_takes_a_fact_of_the_order_in_a_written_match_alone() {
    let readers = [
        (
            "n: ${carrier}, c: Chosen(n <= n)",
            "Str => Show/show(c)",
            "n <= n",
            "wanted: `Show(Chosen(n <= n))`",
        ),
        (
            "a: ${carrier}, b: ${carrier}, p: Holds(a < b), c: Chosen(a <= b)",
            "Str => Show/show(c)",
            "a <= b",
            "wanted: `Show(Chosen(a <= b))`",
        ),
        (
            "n: ${carrier}, c: Chosen(n <= n)",
            "Nat => taken(c)",
            "n <= n",
            "`n <= n` and `true` differ",
        ),
        (
            "n: ${carrier}",
            "Eq()(least(n, n), n) => Eq/refl()",
            "n <= n",
            "`least(n, n)` and `n` differ",
        ),
        (
            "a: ${carrier}, b: ${carrier}, p: Holds(a < b)",
            "Eq()(least(a, b), a) => Eq/refl()",
            "a <= b",
            "`least(a, b)` and `a` differ",
        ),
    ];
    for carrier in ["Nat", "Int"] {
        for (binders, reader, guard, told) in readers {
            let binders = binders.replace("${carrier}", carrier);
            let (answer, body) = reader.split_once(" => ").expect("a type and a body");
            let item = |body: &str| {
                typecheck(&fill!(
                    "${IMPORTS}\n${READERS}\nlet read(${binders}) -> ${answer} => ${body};\nIo/pure(())",
                    IMPORTS,
                    READERS,
                    binders,
                    answer,
                    body
                ))
                .map(drop)
            };
            let refusal = item(body).expect_err(reader);
            assert!(refusal.contains(told), "{binders}: {reader}: {refusal}");
            let written = fill!(
                "match ${guard} | true => ${body} | false => match prove(@False) end end",
                guard,
                body
            );
            if let Err(error) = item(&written) {
                panic!("{binders}: {reader}: {error}");
            }
        }
    }
}
