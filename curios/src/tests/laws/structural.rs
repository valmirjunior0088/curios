//! The seeds: one equation for each rule of conversion no law table states — beta, delta, zeta, iota at each elimination, a catch-all against the arms it stands for, eta at a function, a record, a struct and a unit, irrelevance, and the classing that asks whether two atoms are one, at two values apart in a level, a sort, a definition, a spelling or a literal — and the near miss beside it.
//!
//! A seed is two sides at one type, under one list of binders. A held seed's right side is a neutral of that type, a binder or a call of one, so two held seeds at one type meet at it and chain, and a seed placed under a context keeps a side the context cannot reduce. A near miss differs from the held seed beside it in the one thing its rule must not let pass: a binder dropped, two components swapped, the other arm taken.
//!
//! No seed states a verdict. Which side a checker puts it on is read from each checker asked by itself, and a seed a checker puts on the other side is listed in the table of parted rows with the finding that holds why.

use super::*;

/// What a seed's program states ahead of its rows: its imports, the declarations the seeds are stated over, and the ones a context places a seed under — a struct over any type, and a definition and a recursive function that each hand an argument back from a match stuck on a count. `through`, `into` and `pair` eliminate a proof of `Zero`, so unfolding one leaves its proof a stuck elimination's scrutinee: what comparing two calls by their spines first is for.
///
/// The atoms' seeds are over recursive functions a call of which stays stuck on a tree or a count. `size`, `measure`, `weight` and `whole` are polymorphic in the tree's level, so each written call takes a level of its own; `measure` is `size` under another name and `weight` is not. `tally` is over any sort and reads nothing of its first argument, and `spent` is over a function at any sort and hands it on to its last call.
pub const STRUCTURAL: &str = "use /std/{Eq, Nat, Bool, List, Option, Io} use /std/Bool/{Holds}
struct Record: pub Type { a: Nat, b: Nat }
struct Empty: pub Type {}
struct Unital: pub Type { unit: {}, proof: Holds(0 < 10) }
struct Bounded: pub Type { n: Nat, ok: Holds(n < 10) }
struct Flags: pub Type { x: Bool, y: Bool }
struct Box(A: Type): pub Type { held: A }
struct Holder: pub Type { member: Member, unit: {} }
and Member: pub Type { unit: {}, holders: List(Holder) }
induct Zero: (Nat) -> pub Prop
| zero(): (0)
end
induct Both: pub Type
| both(first: Holds(0 < 10), second: Holds(0 < 10))
end
let through(n: Nat, e: Zero(n)) -> Nat => match e | zero() => 1 end;
let into(n: Nat, e: Zero(n)) -> (Nat) -> Nat => match e | zero() => (x: Nat) => x end;
let pair(n: Nat, e: Zero(n)) -> {Nat, Nat} => match e | zero() => (1, 2) end;
let forward(h: (Nat) -> Nat) -> (Nat) -> Nat => h;
let shifted(h: (Nat) -> Nat) -> (Nat) -> Nat => (x: Nat) => h(x + 1);
let hold(@A: Type, a: A, count: Nat) -> A => match count | 0 => a | pred + 1 => a end;
let carry(@A: Type, count: Nat, a: A) -> A => match count | 0 => a | pred + 1 => carry(pred, a) end;
let Sel(A: Type, maybe: Option(Nat)) -> Type => match maybe | some(_) => A | none() => Nat end;
induct Tree(K: Type): pub Type | tip(K) | join(Tree(K), Tree(K)) end
let size(@K: Type, t: Tree(K)) -> Nat => match t | tip(_) => 1 | join(l, r) => size(l) + size(r) end;
let measure(@K: Type, t: Tree(K)) -> Nat => match t | tip(_) => 1 | join(l, r) => measure(l) + measure(r) end;
let weight(@K: Type, t: Tree(K)) -> Nat => match t | tip(_) => 2 | join(l, r) => weight(l) + weight(r) end;
let whole(@K: Type, t: Tree(K)) -> Bool => match t | tip(_) => true | join(l, r) => whole(l) && whole(r) end;
let tally(@A: Sort, _: A, n: Nat) -> Nat => match n | 0 => 0 | pred + 1 => pred end;
let spent(x: (A: Sort, a: A) -> A, n: Nat) -> Nat => match n | 0 => 0 | pred + 1 => spent(x, pred) end;";

/// The seeds at one type, under the binders they share.
pub struct Seeds {
    pub type_: &'static str,
    pub binders: &'static str,
    /// What the audit puts in place of these seeds' neutral to state them closed under substitution, where the neutral is a binder no other binder's type names.
    pub compound: Option<Compound>,
    pub seeds: &'static [Seed],
}

/// A compound term for a neutral: the binder it replaces, as declared, the term, and the binders the term is over.
pub struct Compound {
    pub binder: &'static str,
    pub term: &'static str,
    pub binders: &'static str,
}

/// One equation: the rule it is a seed of, its two sides, and whether the rule holds it.
pub struct Seed {
    pub rule: &'static str,
    pub left: &'static str,
    pub right: &'static str,
    pub holds: bool,
}

const fn held(rule: &'static str, left: &'static str, right: &'static str) -> Seed {
    Seed {
        rule,
        left,
        right,
        holds: true,
    }
}

const fn miss(rule: &'static str, left: &'static str, right: &'static str) -> Seed {
    Seed {
        rule,
        left,
        right,
        holds: false,
    }
}

pub const SEEDS: &[Seeds] = &[
    Seeds {
        type_: "(Nat) -> Nat",
        binders: "g: (Nat) -> Nat, k: (Nat) -> Nat",
        compound: Some(Compound {
            binder: "g: (Nat) -> Nat",
            term: "(z: Nat) => k(z + 1)",
            binders: "",
        }),
        seeds: &[
            held("function eta", "(x: Nat) => g(x)", "g"),
            held("function eta past a fold", "(x: Nat) => g(x + 0)", "g"),
            miss("function eta, its binder dropped", "(x: Nat) => g(0)", "g"),
            held("beta", "((h: (Nat) -> Nat) => h)(g)", "g"),
            miss(
                "beta, its argument dropped",
                "((h: (Nat) -> Nat) => k)(g)",
                "g",
            ),
            held("delta", "forward(g)", "g"),
            miss("delta, another definition", "shifted(g)", "g"),
            held("zeta", "(() => let h = g; h)()", "g"),
            miss("zeta, another value", "(() => let h = k; h)()", "g"),
            held(
                "iota at Bool",
                "match true | true => g | false => k end",
                "g",
            ),
            miss(
                "iota at Bool, the other arm",
                "match false | true => g | false => k end",
                "g",
            ),
            held("iota at Nat", "match 0 | 0 => g | m + 1 => k end", "g"),
            miss(
                "iota at Nat, the other arm",
                "match 1 | 0 => g | m + 1 => k end",
                "g",
            ),
            held("iota at a literal", "match 3 | 3 => g | _ => k end", "g"),
            miss(
                "iota at a literal, the default",
                "match 4 | 3 => g | _ => k end",
                "g",
            ),
            held(
                "iota at List",
                "match [1] | [] => k | [h, ..t] => g end",
                "g",
            ),
            miss(
                "iota at List, the other arm",
                "match [1] | [] => g | [h, ..t] => k end",
                "g",
            ),
            held(
                "iota at a family",
                "match Option/some(0) | some(v) => g | none() => k end",
                "g",
            ),
            miss(
                "iota at a family, the other arm",
                "match Option/none(@Nat) | some(v) => g | none() => k end",
                "g",
            ),
        ],
    },
    // Iota modulo the theory: a scrutinee the carriers' algebra holds equal to a literal or a successor where the fold leaves it standing — a connective's right operand as written under a stuck left, a product of two symbolic sums undistributed — is that value where a match takes it apart, two calls under two proofs of one bound being one atom where each checker classes them. Each near miss is a scrutinee the theory leaves open.
    Seeds {
        type_: "(Nat) -> Nat",
        binders: "g: (Nat) -> Nat, k: (Nat) -> Nat, b: Bool, c: Bool, x: Nat, y: Nat, h: (v: Nat, @_: Holds(0 < v)) -> Bool, n: Nat, p: Holds(0 < n), q: Holds(0 < n)",
        compound: Some(Compound {
            binder: "g: (Nat) -> Nat",
            term: "(z: Nat) => k(z + 1)",
            binders: "",
        }),
        seeds: &[
            held(
                "iota at Bool over a contradiction",
                "match b && Bool/not(b) | true => k | false => g end",
                "g",
            ),
            held(
                "iota at Bool over a contradiction across connectives",
                "match (b || c) && Bool/not(b) && Bool/not(c) | true => k | false => g end",
                "g",
            ),
            held(
                "iota at Bool over a tautology",
                "match b || Bool/not(b) | true => g | false => k end",
                "g",
            ),
            held(
                "iota at Bool over comparisons by what they state",
                "match (x < y) && (y <= x) | true => k | false => g end",
                "g",
            ),
            held(
                "iota at Bool over atoms conversion classes one",
                "match h(n, @p) && Bool/not(h(n, @q)) | true => k | false => g end",
                "g",
            ),
            miss(
                "iota at Bool over a connective the theory leaves open",
                "match b && c | true => k | false => g end",
                "g",
            ),
            held(
                "iota at Nat over a product of two sums",
                "match (x + y + 1) * (y + x + 1) | 0 => k | m + 1 => g end",
                "g",
            ),
            miss(
                "iota at Nat over a product of two sums with no floor",
                "match (x + y) * (y + x) | 0 => k | m + 1 => g end",
                "g",
            ),
        ],
    },
    Seeds {
        type_: "{Nat, Nat}",
        binders: "p: {Nat, Nat}",
        compound: Some(Compound {
            binder: "p: {Nat, Nat}",
            term: "(a, b)",
            binders: "a: Nat, b: Nat",
        }),
        seeds: &[
            held("record eta", "(p.0, p.1)", "p"),
            miss("record eta, its components swapped", "(p.1, p.0)", "p"),
        ],
    },
    Seeds {
        type_: "Record",
        binders: "s: Record",
        compound: Some(Compound {
            binder: "s: Record",
            term: "Record { a = m, b = n }",
            binders: "m: Nat, n: Nat",
        }),
        seeds: &[
            held("struct eta", "Record { a = s.a, b = s.b }", "s"),
            miss(
                "struct eta, its fields swapped",
                "Record { a = s.b, b = s.a }",
                "s",
            ),
        ],
    },
    // Two eliminations of one stuck scrutinee, case by case: a catch-all is the arm of every case its own arms do not write, so it meets the arm the other writes there, and two catch-alls meet each other only where a case neither writes is left. Each near miss takes another arm at one case.
    Seeds {
        type_: "(Nat) -> Nat",
        binders: "o: Option(Nat), n: Nat, g: (Nat) -> Nat, k: (Nat) -> Nat",
        compound: None,
        seeds: &[
            held(
                "a catch-all as a constructor's arm",
                "match o | some(v) => g | _ => k end",
                "match o | some(v) => g | none() => k end",
            ),
            miss(
                "a catch-all as a constructor's arm, the other arm",
                "match o | some(v) => g | _ => g end",
                "match o | some(v) => g | none() => k end",
            ),
            held(
                "two catch-alls, each the arm of the constructor the other names",
                "match o | some(v) => g | _ => k end",
                "match o | none() => k | _ => g end",
            ),
            miss(
                "two catch-alls, each the arm of the constructor the other names, the other arm",
                "match o | some(v) => g | _ => k end",
                "match o | none() => g | _ => g end",
            ),
            held(
                "a catch-all as a key's arm",
                "match n | 3 => g | 4 => k | _ => k end",
                "match n | 3 => g | _ => k end",
            ),
            miss(
                "a catch-all as a key's arm, the other arm",
                "match n | 3 => g | 4 => g | _ => k end",
                "match n | 3 => g | _ => k end",
            ),
        ],
    },
    // A literal's eta against a neutral that is a stuck elimination, which says no more of its type than a variable does.
    Seeds {
        type_: "{Nat, Nat}",
        binders: "which: Bool, p: {Nat, Nat}, q: {Nat, Nat}",
        compound: None,
        seeds: &[
            held(
                "record eta against a stuck elimination",
                "((match which | true => p | false => q end).0, (match which | true => p | false => q end).1)",
                "match which | true => p | false => q end",
            ),
            miss(
                "record eta against a stuck elimination, its components swapped",
                "((match which | true => p | false => q end).1, (match which | true => p | false => q end).0)",
                "match which | true => p | false => q end",
            ),
        ],
    },
    Seeds {
        type_: "(Nat) -> Nat",
        binders: "which: Bool, g: (Nat) -> Nat, k: (Nat) -> Nat",
        compound: None,
        seeds: &[
            held(
                "function eta against a stuck elimination",
                "(x: Nat) => (match which | true => g | false => k end)(x)",
                "match which | true => g | false => k end",
            ),
            miss(
                "function eta against a stuck elimination, its binder dropped",
                "(x: Nat) => (match which | true => g | false => k end)(0)",
                "match which | true => g | false => k end",
            ),
        ],
    },
    Seeds {
        type_: "Record",
        binders: "which: Bool, s: Record, r: Record",
        compound: None,
        seeds: &[
            held(
                "struct eta against a stuck elimination",
                "Record { a = (match which | true => s | false => r end).a, b = (match which | true => s | false => r end).b }",
                "match which | true => s | false => r end",
            ),
            miss(
                "struct eta against a stuck elimination, its fields swapped",
                "Record { a = (match which | true => s | false => r end).b, b = (match which | true => s | false => r end).a }",
                "match which | true => s | false => r end",
            ),
        ],
    },
    Seeds {
        type_: "{}",
        binders: "u: {}, v: {}, f: (Nat) -> {}, e: (Nat) -> {}, n: Nat",
        compound: Some(Compound {
            binder: "u: {}",
            term: "()",
            binders: "",
        }),
        seeds: &[
            held("unit eta, the literal", "()", "u"),
            held("unit eta, two neutrals", "v", "u"),
            // Two sides of one shape, which a structural rule compares head against head: the type decides them, and no shape does.
            held("unit eta, two applications", "f(n)", "e(n)"),
        ],
    },
    // A function into a unit has one inhabitant too, and no rule says so but two composed: eta at the function carries the goal to the unit, whose type decides it.
    Seeds {
        type_: "(Nat) -> {}",
        binders: "f: (Nat) -> {}, e: (Nat) -> {}",
        compound: Some(Compound {
            binder: "f: (Nat) -> {}",
            term: "(x: Nat) => ()",
            binders: "",
        }),
        seeds: &[
            held(
                "unit eta at a function into a unit, the literal",
                "(x: Nat) => ()",
                "f",
            ),
            held("unit eta at a function into a unit, two neutrals", "e", "f"),
        ],
    },
    // A record whose fields each have one inhabitant has one too. The literal meets a neutral by the type's eta and two neutrals meet by it too, so a checker that takes the first and not the second holds `r` and `s` each equal to the literal and not to each other.
    Seeds {
        type_: "{{}, {}}",
        binders: "r: {{}, {}}, s: {{}, {}}",
        compound: Some(Compound {
            binder: "r: {{}, {}}",
            term: "((), ())",
            binders: "",
        }),
        seeds: &[
            held(
                "unit eta at a record of units, the literal",
                "((), ())",
                "r",
            ),
            held("unit eta at a record of units, two neutrals", "s", "r"),
        ],
    },
    Seeds {
        type_: "Empty",
        binders: "u: Empty, v: Empty",
        compound: Some(Compound {
            binder: "u: Empty",
            term: "Empty {}",
            binders: "",
        }),
        seeds: &[
            held("unit eta at a struct, the literal", "Empty {}", "u"),
            held("unit eta at a struct, two neutrals", "v", "u"),
        ],
    },
    // A struct whose fields each have one inhabitant has one too: the literal meets a neutral, and two neutrals meet, by eta at the struct, which projects both sides.
    Seeds {
        type_: "Unital",
        binders: "u: Unital, v: Unital, f: (Nat) -> Unital, e: (Nat) -> Unital, n: Nat, p: Holds(0 < 10)",
        compound: None,
        seeds: &[
            held(
                "one inhabitant at a struct, the literal",
                "Unital { unit = (), proof = p }",
                "u",
            ),
            held("one inhabitant at a struct, two neutrals", "v", "u"),
            held(
                "one inhabitant at a struct, two applications",
                "f(n)",
                "e(n)",
            ),
        ],
    },
    // A struct nested in its own parameter is met again while its inhabitants are read, and is judged again: its declaration names no struct.
    Seeds {
        type_: "Box(Box(Empty))",
        binders: "u: Box(Box(Empty)), v: Box(Box(Empty)), f: (Nat) -> Box(Box(Empty)), e: (Nat) -> Box(Box(Empty)), n: Nat",
        compound: None,
        seeds: &[
            held(
                "one inhabitant at a struct nested in its own parameter, the literal",
                "Box { held = Box { held = Empty {} } }",
                "u",
            ),
            held(
                "one inhabitant at a struct nested in its own parameter, two neutrals",
                "v",
                "u",
            ),
            held(
                "one inhabitant at a struct nested in its own parameter, two applications",
                "f(n)",
                "e(n)",
            ),
        ],
    },
    // Two calls of one recursive definition at a type that leaves the definition's level open, one argument the other's eta: a claim whose statement named a side would put the two calls at two instances.
    Seeds {
        type_: "Box(Box(Nat))",
        binders: "u: Box(Box(Nat)), count: Nat",
        compound: None,
        seeds: &[held(
            "two calls of a recursive definition, one argument the other's eta",
            "carry(count, Box { held = Box { held = u.held.held } })",
            "carry(count, u)",
        )],
    },
    // A struct declared in a group is referred to through the group, which weak-head reduction leaves folded: each checker reads a goal's type forced, and reads its inhabitants there as anywhere. A group is a cycle, and a struct that reaches itself is not read as having one inhabitant, so its neutrals stay apart.
    Seeds {
        type_: "Holder",
        binders: "u: Holder, v: Holder, f: (Nat) -> Holder, e: (Nat) -> Holder, n: Nat",
        compound: None,
        seeds: &[
            miss(
                "a neutral at a struct declared in a group, against the literal",
                "Holder { member = Member { unit = (), holders = [] }, unit = () }",
                "u",
            ),
            miss("two neutrals at a struct declared in a group", "v", "u"),
            miss(
                "two applications at a struct declared in a group",
                "f(n)",
                "e(n)",
            ),
        ],
    },
    Seeds {
        type_: "Nat",
        binders: "a: Nat, b: Nat, f: (Holds(a < 10)) -> Nat, c: (Nat) -> Nat, p1: Holds(a < 10), p2: Holds(a < 10)",
        compound: None,
        seeds: &[
            held("irrelevance through a variable head", "f(p1)", "f(p2)"),
            miss("relevance through a variable head", "c(a)", "c(b)"),
        ],
    },
    // A spine's arguments are typed under whatever head a lookup types, and two calls of one definition are compared by their spines before either unfolds, at whatever type and through a curried spine. Each right side is the same spine at another proof, so no seed here chains with another.
    Seeds {
        type_: "Nat",
        binders: "n: Nat, m: Nat, p: Zero(n), q: Zero(n), f: (Nat) -> (Zero(n)) -> Nat, r: {(Zero(n)) -> Nat, Nat}, c: (Nat) -> (Nat) -> Nat",
        compound: None,
        seeds: &[
            held("irrelevance past a curried head", "f(n)(p)", "f(n)(q)"),
            held("irrelevance past a projected head", "r.0(p)", "r.0(q)"),
            miss("relevance past a curried head", "c(n)(n)", "c(n)(m)"),
            held(
                "irrelevance through a definition",
                "through(n, p)",
                "through(n, q)",
            ),
            held(
                "irrelevance through a definition's curried call",
                "into(n, p)(3)",
                "into(n, q)(3)",
            ),
        ],
    },
    Seeds {
        type_: "(Nat) -> Nat",
        binders: "n: Nat, p: Zero(n), q: Zero(n)",
        compound: None,
        seeds: &[held(
            "irrelevance through a definition, at a function type",
            "into(n, p)",
            "into(n, q)",
        )],
    },
    Seeds {
        type_: "{Nat, Nat}",
        binders: "n: Nat, p: Zero(n), q: Zero(n)",
        compound: None,
        seeds: &[held(
            "irrelevance through a definition, at a record type",
            "pair(n, p)",
            "pair(n, q)",
        )],
    },
    // A tuple literal's component in a stuck elimination's arm is a child no type reaches, and what a type directs there is read off the type a lookup gives both sides: a stuck elimination's by its result, a constructor's value's by its declaration, and a binder the arm opened by its constructor's field. Each seed sets its pair there, and projects the two eliminations at the number beside it.
    Seeds {
        type_: "Nat",
        binders: "c: Bool, d: Bool, t: Both, p: Holds(0 < 10), q: Holds(0 < 10), e: Eq()(0, 0), m: Nat, n: Nat",
        compound: None,
        seeds: &[
            held(
                "irrelevance where a lookup types a stuck elimination",
                "(match c | true => (match d | true => p | false => q end, 1) | false => (p, 2) end).1",
                "(match c | true => (p, 1) | false => (p, 2) end).1",
            ),
            held(
                "irrelevance where a lookup types a constructor's value",
                "(match c | true => (Eq/refl(), 1) | false => (e, 2) end).1",
                "(match c | true => (e, 1) | false => (e, 2) end).1",
            ),
            held(
                "irrelevance between two proofs an arm binds",
                "(match t | both(x, y) => (x, 1) end).1",
                "(match t | both(x, y) => (y, 1) end).1",
            ),
            miss(
                "relevance at an arm's tuple component",
                "(match c | true => (m, 1) | false => (m, 2) end).1",
                "(match c | true => (n, 1) | false => (m, 2) end).1",
            ),
        ],
    },
    // An operation at a type its operands state is a neutral of that type, as a variable is: a list's read and its fold. Each meets the literal, and two meet by nothing but the type.
    Seeds {
        type_: "{}",
        binders: "xs: List({}), ys: List({}), ks: List(Nat), ls: List(Nat), i: Nat, p: Holds(i < List/length(xs)), q: Holds(i < List/length(ys))",
        compound: None,
        seeds: &[
            held(
                "unit eta at a list read, the literal",
                "()",
                "List/get(xs, i, @p)",
            ),
            held(
                "unit eta at a list read, two reads",
                "List/get(ys, i, @q)",
                "List/get(xs, i, @p)",
            ),
            // Written as a call, a read is typed by its definition, and as what a redex reduces to it is the operation alone. Mutation-checked: with no lookup of an operation, this row alone is the certifier's to refuse, and the elaborator refuses each two reads and two folds.
            held(
                "unit eta at a list read, two reads, one behind a redex",
                "(() => List/get(ys, i, @q))()",
                "List/get(xs, i, @p)",
            ),
            held(
                "unit eta at a fold, the literal",
                "()",
                "List/fold(ks, (), (_: Nat, unit: {}) => unit)",
            ),
            held(
                "unit eta at a fold, two folds",
                "List/fold(ls, (), (_: Nat, unit: {}) => unit)",
                "List/fold(ks, (), (_: Nat, unit: {}) => unit)",
            ),
        ],
    },
    // A read and a fold at a relevant type are told apart by their lists, and a read at an application's head types its spine as any head does.
    Seeds {
        type_: "Nat",
        binders: "ks: List(Nat), ls: List(Nat), fs: List(({}) -> Nat), gs: List((Nat) -> Nat), xs: List({}), i: Nat, m: Nat, n: Nat, v: {}, p: Holds(i < List/length(ks)), q: Holds(i < List/length(ls)), r: Holds(i < List/length(fs)), s: Holds(i < List/length(gs)), t: Holds(i < List/length(xs))",
        compound: None,
        seeds: &[
            miss(
                "two list reads at a relevant type",
                "List/get(ks, i, @p)",
                "List/get(ls, i, @q)",
            ),
            miss(
                "two folds at a relevant type",
                "List/fold(ks, 0, (k: Nat, sum: Nat) => k + sum)",
                "List/fold(ls, 0, (k: Nat, sum: Nat) => k + sum)",
            ),
            held(
                "unit eta past a list read at a head",
                "(List/get(fs, i, @r))(List/get(xs, i, @t))",
                "(List/get(fs, i, @r))(v)",
            ),
            miss(
                "relevance past a list read at a head",
                "(List/get(gs, i, @s))(m)",
                "(List/get(gs, i, @s))(n)",
            ),
        ],
    },
    // A local recursion's call stuck on a variable is a neutral too, which its group's tail types.
    Seeds {
        type_: "{Nat, Nat}",
        binders: "n: Nat",
        compound: None,
        seeds: &[
            held(
                "record eta against a local recursion's stuck call",
                "((() => let f(k: Nat) -> {Nat, Nat} => match k | 0 => (0, 0) | j + 1 => f(j) end; f(n))().0, (() => let f(k: Nat) -> {Nat, Nat} => match k | 0 => (0, 0) | j + 1 => f(j) end; f(n))().1)",
                "(() => let f(k: Nat) -> {Nat, Nat} => match k | 0 => (0, 0) | j + 1 => f(j) end; f(n))()",
            ),
            miss(
                "record eta against a local recursion's stuck call, its components swapped",
                "((() => let f(k: Nat) -> {Nat, Nat} => match k | 0 => (0, 0) | j + 1 => f(j) end; f(n))().1, (() => let f(k: Nat) -> {Nat, Nat} => match k | 0 => (0, 0) | j + 1 => f(j) end; f(n))().0)",
                "(() => let f(k: Nat) -> {Nat, Nat} => match k | 0 => (0, 0) | j + 1 => f(j) end; f(n))()",
            ),
        ],
    },
    // Each side states its type, which a context that leaves it to inference would otherwise read off the first arm. Conversion assumes no case equation, so `x`, a unit in the `some` arm alone, is neither the literal nor `u` where the two matches are compared, though it is both inside the arm. A seed of these that held the literal and not `u` would be no transitive relation.
    Seeds {
        type_: "Sel({}, opt)",
        binders: "opt: Option(Nat), x: Sel({}, opt), u: {}",
        compound: None,
        seeds: &[
            miss(
                "unit eta at a type only an arm's case reveals, the literal",
                "((z: Sel({}, opt)) => z)(match opt | some(_) => x | none() => 0 end)",
                "((z: Sel({}, opt)) => z)(match opt | some(_) => () | none() => 0 end)",
            ),
            held(
                "unit eta in an arm whose case reveals its type, the literal",
                "((z: Sel({}, opt)) => z)(match opt | some(_) => () | none() => 0 end)",
                "((z: Sel({}, opt)) => z)(match opt | some(_) => u | none() => 0 end)",
            ),
            miss(
                "unit eta at a type only an arm's case reveals, two neutrals",
                "((z: Sel({}, opt)) => z)(match opt | some(_) => x | none() => 0 end)",
                "((z: Sel({}, opt)) => z)(match opt | some(_) => u | none() => 0 end)",
            ),
        ],
    },
    // Two calls apart in a proof at a record only the arm's case reveals are one by their spines, whatever the record: projected at it, a field whose type is another field would be at a type no lookup reads outside the arm.
    Seeds {
        type_: "Sel({A: Type, held: A}, opt)",
        binders: "opt: Option(Nat), f: (Holds(0 < 1)) -> Sel({A: Type, held: A}, opt), k: (Nat) -> Sel({A: Type, held: A}, opt), p: Holds(0 < 1), q: Holds(0 < 1), m: Nat, n: Nat",
        compound: None,
        seeds: &[
            held(
                "irrelevance at a record only an arm's case reveals",
                "((z: Sel({A: Type, held: A}, opt)) => z)(match opt | some(_) => f(p) | none() => 0 end)",
                "((z: Sel({A: Type, held: A}, opt)) => z)(match opt | some(_) => f(q) | none() => 0 end)",
            ),
            miss(
                "relevance at a record only an arm's case reveals",
                "((z: Sel({A: Type, held: A}, opt)) => z)(match opt | some(_) => k(m) | none() => 0 end)",
                "((z: Sel({A: Type, held: A}, opt)) => z)(match opt | some(_) => k(n) | none() => 0 end)",
            ),
        ],
    },
    // `x` and `u` again, as an argument: the position has a type, which is stuck outside the arm.
    Seeds {
        type_: "Nat",
        binders: "opt: Option(Nat), x: Sel({}, opt), u: {}, g: (Sel({}, opt)) -> Nat",
        compound: None,
        seeds: &[
            miss(
                "unit eta at an argument's type only an arm's case reveals, the literal",
                "match opt | some(_) => g(x) | none() => 0 end",
                "match opt | some(_) => g(()) | none() => 0 end",
            ),
            held(
                "unit eta at an argument in an arm whose case reveals its type, the literal",
                "match opt | some(_) => g(()) | none() => 0 end",
                "match opt | some(_) => g(u) | none() => 0 end",
            ),
            miss(
                "unit eta at an argument's type only an arm's case reveals, two neutrals",
                "match opt | some(_) => g(x) | none() => 0 end",
                "match opt | some(_) => g(u) | none() => 0 end",
            ),
        ],
    },
    Seeds {
        type_: "Bounded",
        binders: "a: Nat, b: Nat, p1: Holds(a < 10), p2: Holds(a < 10), q: Holds(b < 10)",
        compound: None,
        seeds: &[
            held(
                "irrelevance in a proof field",
                "Bounded { n = a, ok = p1 }",
                "Bounded { n = a, ok = p2 }",
            ),
            miss(
                "relevance beside a proof field",
                "Bounded { n = a, ok = p1 }",
                "Bounded { n = b, ok = q }",
            ),
        ],
    },
    // Two values a program writes, apart in what the classing asks of two atoms: the elaborator joins two calls' open levels where that makes them one, and the certifier compares the calls at the levels joined. The held seeds' right side is one call, through which they chain.
    Seeds {
        type_: "Nat",
        binders: "@K: Type, t: Tree(K), u: Tree(K)",
        compound: Some(Compound {
            binder: "t: Tree(K)",
            term: "Tree/join(u, v)",
            binders: "v: Tree(K)",
        }),
        seeds: &[
            held("two calls apart in a level", "size(t)", "size(t)"),
            miss(
                "two calls apart in a level and an argument",
                "size(u)",
                "size(t)",
            ),
            held(
                "two definitions whose bodies convert",
                "measure(t)",
                "size(t)",
            ),
            miss(
                "two definitions whose bodies differ",
                "weight(t)",
                "size(t)",
            ),
            held(
                "a literal that leaves a call alone",
                "size(t) + 0",
                "size(t)",
            ),
            miss("a literal that moves a call", "size(t) + 1", "size(t)"),
        ],
    },
    Seeds {
        type_: "Nat",
        binders: "@K: Type, t: Tree(K), x: Nat, y: Nat",
        compound: Some(Compound {
            binder: "x: Nat",
            term: "y + 1",
            binders: "",
        }),
        seeds: &[
            held("a call commuted in a sum", "x + size(t)", "size(t) + x"),
            held(
                "a call commuted in a sum, at another definition",
                "x + measure(t)",
                "size(t) + x",
            ),
            miss(
                "a call commuted in a sum, beside another operand",
                "y + size(t)",
                "size(t) + x",
            ),
        ],
    },
    Seeds {
        type_: "Bool",
        binders: "@K: Type, t: Tree(K), u: Tree(K)",
        compound: Some(Compound {
            binder: "t: Tree(K)",
            term: "Tree/join(u, v)",
            binders: "v: Tree(K)",
        }),
        seeds: &[
            held("two truth values apart in a level", "whole(t)", "whole(t)"),
            held(
                "a literal that leaves a truth value alone",
                "whole(t) && true",
                "whole(t)",
            ),
            miss(
                "a literal that moves a truth value",
                "whole(t) && false",
                "whole(t)",
            ),
            miss(
                "two truth values apart in a level and an argument",
                "whole(u)",
                "whole(t)",
            ),
        ],
    },
    // A call's sort is its argument's, so no program writes two values apart in a sort alone: both checkers' convert suites state that pair in Curios/Core. Here a call over a proof and one over a number are one by unfolding, which reads neither, and a call over a lambda at `Type` and one over a proof at `Prop` are two, which a reader leaving the sort out would make one, any two proofs being one.
    Seeds {
        type_: "Nat",
        binders: "p: (A: Prop, a: A) -> A, n: Nat, m: Nat",
        compound: Some(Compound {
            binder: "n: Nat",
            term: "m + 1",
            binders: "",
        }),
        seeds: &[
            held(
                "two calls apart in a sort, one by unfolding",
                "tally(p, n)",
                "tally(m, n)",
            ),
            held(
                "two calls apart in a sort, commuted in a sum",
                "spent((A: Type, a: A) => a, n) + spent(p, n)",
                "spent(p, n) + spent((A: Type, a: A) => a, n)",
            ),
            miss(
                "two calls apart in a sort",
                "spent((A: Type, a: A) => a, n)",
                "spent(p, n)",
            ),
        ],
    },
    // One call under two proofs of its bound, in a comparison whose sum cancels around a truncated difference: the classing spells the two calls alike, and the view reads the difference left alone across its comparison as it reads one written alone. The near miss leaves a summand beside the difference, across which no move is exact.
    Seeds {
        type_: "Bool",
        binders: "a: Nat, n: Nat, f: (Holds(a < 10)) -> Nat, p1: Holds(a < 10), p2: Holds(a < 10)",
        compound: None,
        seeds: &[
            held(
                "one call under two proofs, alone once its sum cancels",
                "f(p1) + 1 <= f(p2) + (n - f(p2))",
                "0 < n - f(p2)",
            ),
            held(
                "one call under two proofs, its difference written alone",
                "1 <= n - f(p1)",
                "0 < n - f(p2)",
            ),
            miss(
                "one call under two proofs, a summand beside its difference",
                "f(p1) + 1 <= f(p2) + (n - f(p2)) + a",
                "0 < n - f(p2)",
            ),
        ],
    },
];

impl Seeds {
    /// One seed as a row, under the binders these seeds share.
    pub fn row(&self, seed: &Seed) -> (String, String) {
        (
            self.binders.to_owned(),
            claim(self.type_, seed.left, seed.right),
        )
    }

    /// These seeds as rows.
    pub fn rows(&self) -> Vec<(String, String)> {
        self.seeds.iter().map(|seed| self.row(seed)).collect()
    }

    /// Every two of these seeds that hold and share their right side, chained through it: the chain's name and its two sides.
    pub fn chained(&self) -> Vec<(String, &'static str, &'static str)> {
        let held = self
            .seeds
            .iter()
            .filter(|seed| seed.holds)
            .collect::<Vec<_>>();

        held.iter()
            .enumerate()
            .flat_map(|(at, seed)| {
                held[at + 1..]
                    .iter()
                    .filter(|other| seed.right == other.right)
                    .map(|other| {
                        (
                            format!("{} chained with {}", seed.rule, other.rule),
                            seed.left,
                            other.left,
                        )
                    })
            })
            .collect()
    }
}

/// The claim that `left` and `right` are equal at `type_`. It states the type, where a carrier's row leaves it to inference: a row that left the type out would ask the elaborator for a solution as well, `Eq/refl()`'s implicit against a lambda whose type the item's drain settles, and what a seed asks for is a comparison.
pub fn claim(type_: &str, left: &str, right: &str) -> String {
    format!("Eq(@({type_}))({left}, {right})")
}

#[test]
fn every_seed_is_on_the_side_each_checker_puts_it() {
    // Mutation-checked both ways: a near miss stated as held is named as refused by both and unlisted, and a row taken off the table is named as parting and unlisted.
    let found = SEEDS
        .iter()
        .flat_map(|seeds| {
            let answers = asked_alone(STRUCTURAL, seeds.type_, &seeds.rows());
            seeds
                .seeds
                .iter()
                .zip(answers)
                .filter(|(seed, answers)| *answers != Answers::both(seed.holds))
                .map(|(seed, answers)| (seed.rule.to_owned(), answers))
                .collect::<Vec<_>>()
        })
        .collect::<Vec<_>>();
    hold_to_the_table(Audit::Seeds, &found);
}

#[test]
fn every_held_seed_the_table_does_not_list_closes_by_refl() {
    // The admitting direction as an author meets it: a compilation, the elaborator and then the certifier over the proof it built.
    let listed = parted();
    for seeds in SEEDS {
        let rows = seeds
            .seeds
            .iter()
            .filter(|seed| seed.holds)
            .filter(|seed| {
                !listed
                    .iter()
                    .any(|(audit, row, ..)| *audit == Audit::Seeds && row == seed.rule)
            })
            .map(|seed| seeds.row(seed))
            .collect::<Vec<_>>();
        if let Err(failures) = closes(STRUCTURAL, &rows) {
            panic!(
                "a held seed at `{}` no longer closes:\n{}",
                seeds.type_,
                failures.join("\n")
            );
        }
    }
}
