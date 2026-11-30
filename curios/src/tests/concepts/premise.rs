//! A type declared under a `use` premise, and the heads that take a call's marks.

use crate::test_support::*;

// A struct over `use Key(K)` is built, read and witnessed at the registered dictionary: the bare literal takes it from its expected type, the applied head and the signatures resolve it, a field's type resolves through the premise, and the witness over the type states the premise it is keyed under.
#[test]
fn a_struct_under_a_premise_is_built_read_and_witnessed() {
    let source = r#"
        use /std/{Nat, Bool, Str, Show, print};
        pub concept Key(K: Type): pub Type {
            same(K, K) -> Bool
        }
        satisfy Key(Nat) {
            same(a, b) => a == b
        }
        pub struct Slot(K: Type, use Key(K), V: Type): pub Type {
            key: K,
            value: V,
            agrees: (K) -> Bool
        }
        let slot(@K: Type, use Key(K), @V: Type, key: K, value: V) -> Slot(K, V) =>
            Slot { key = key, value = value, agrees = (other) => Key/same(key, other) };
        let holds(@K: Type, use Key(K), @V: Type, at: Slot(K, V), key: K) -> Bool =>
            Key/same(at.key, key);
        satisfy (@K: Type, use Key(K), @V: Type, use Show(V)) -> Show(Slot(K, V)) {
            show(at) => Show/show(at.value)
        }
        let one: Slot(Nat, Str) = slot(1, "one");
        let written: Slot(Nat, Str) = Slot { key = 2, value = "two", agrees = (other) => false };
        let headed = Slot(Nat, Str) { key = 3, value = "three", agrees = (other) => true };
        print(Str/concat(
            Str/concat(Bool/to_str(holds(one, 1)), Bool/to_str(holds(written, 1))),
            Str/concat(Show/show(one), Show/show(headed))))
        "#;

    assert_eq!(run(source), b"truefalseonethree");
}

// An inductive's `use` parameter is a witness slot of its value constructors too: each resolves the dictionary the expected type names, and the recursive payload's type, which leaves the slot out, resolves to the constructor's own premise.
#[test]
fn an_inductive_under_a_premise_is_built_and_matched() {
    let source = r#"
        use /std/{Nat, Bool, Str, print};
        pub concept Key(K: Type): pub Type {
            same(K, K) -> Bool
        }
        satisfy Key(Nat) {
            same(a, b) => a == b
        }
        pub induct Chain(K: Type, use Key(K), V: Type): pub Type
        | done()
        | link(K, V, Chain(K, V))
        end
        let find(@K: Type, use Key(K), @V: Type, chain: Chain(K, V), key: K, otherwise: V) -> V =>
            match chain
            | done() => otherwise
            | link(at, value, rest) => match
                | Key/same(at, key) => value
                | _ => find(rest, key, otherwise)
                end
            end;
        let chain: Chain(Nat, Str) = Chain/link(1, "one", Chain/link(2, "two", Chain/done()));
        print(Str/concat(find(chain, 2, "none"), find(chain, 3, "none")))
        "#;

    assert_eq!(run(source), b"twonone");
}

// Reading a value leaves the dictionary where it is: a struct pattern's head infers it from the scrutinee's type, and a spread copies the fields under the parameters its expected type states.
#[test]
fn a_struct_under_a_premise_is_destructured_and_updated() {
    let source = r#"
        use /std/{Nat, Bool, Str, print};
        pub concept Key(K: Type): pub Type {
            same(K, K) -> Bool
        }
        satisfy Key(Nat) {
            same(a, b) => a == b
        }
        pub struct Slot(K: Type, use Key(K), V: Type): pub Type {
            key: K,
            value: V
        }
        let value_of(@K: Type, use Key(K), @V: Type, at: Slot(K, V)) -> V =>
            let Slot { key = key, value = value } = at;
            value;
        let swap(@K: Type, use Key(K), @V: Type, at: Slot(K, V), value: V) -> Slot(K, V) =>
            Slot { ..at, value = value };
        let one: Slot(Nat, Str) = Slot { key = 1, value = "one" };
        print(Str/concat(value_of(one), value_of(swap(one, "uno"))))
        "#;

    assert_eq!(run(source), b"oneuno");
}

// A derivation reads the fields and the payloads, which a premise is not among, so a derived witness over such a type states the premise in its telescope and is otherwise the one any type gets.
#[test]
fn a_type_under_a_premise_derives() {
    let source = r#"
        use /std/{Nat, Bool, Str, Spell, print};
        use /std/ops/{Eql};
        pub concept Key(K: Type): pub Type {
            same(K, K) -> Bool
        }
        satisfy Key(Nat) {
            same(a, b) => a == b
        }
        pub struct Slot(K: Type, use Key(K), V: Type): pub Type {
            key: K,
            value: V
        }
        pub induct Chain(K: Type, use Key(K), V: Type): pub Type
        | done()
        | link(K, V, Chain(K, V))
        end
        satisfy (@K: Type, use Key(K), @V: Type, use Eql(K), use Eql(V)) -> Eql(Slot(K, V)) { .. }
        satisfy (@K: Type, use Key(K), @V: Type, use Spell(K), use Spell(V)) -> Spell(Slot(K, V)) { .. }
        satisfy (@K: Type, use Key(K), @V: Type, use Spell(K), use Spell(V)) -> Spell(Chain(K, V)) { .. }
        let one: Slot(Nat, Str) = Slot { key = 1, value = "one" };
        let chain: Chain(Nat, Str) = Chain/link(1, "one", Chain/done());
        print(Str/concat(Bool/to_str(one == one), Str/concat(Spell/spell(one), Spell/spell(chain))))
        "#;

    assert_eq!(
        run(source),
        b"trueSlot { key = 1, value = \"one\" }Chain/link(1, \"one\", Chain/done())"
    );
}

// The dictionary is an argument of the type, compared as any argument is: a value under the registered one is not a value under another, and the report writes each under its mark.
#[test]
fn two_dictionaries_make_two_types() {
    let source = r#"
        use /std/{Nat, Bool, Str, print};
        pub concept Key(K: Type): pub Type {
            same(K, K) -> Bool
        }
        satisfy Key(Nat) {
            same(a, b) => a == b
        }
        pub struct Slot(K: Type, use Key(K), V: Type): pub Type {
            key: K,
            value: V
        }
        let other: Key(Nat) = Key { same(a, b) => false };
        let one: Slot(Nat, Str) = Slot { key = 1, value = "one" };
        let wrong: Slot(Nat, use other, Str) = one;
        print("no")
        "#;

    // `one`'s dictionary is the one resolution puts back where the report is read, so it is left out; `other` is not, so it is written.
    let message = error(source);
    assert!(message.contains("type mismatch"), "got: {message}");
    assert!(
        message.contains("inferred: `Slot(Nat, Str)`"),
        "got: {message}"
    );
    assert!(
        message.contains("expected: `Slot(Nat, use Key { (a, b) => false }, Str)`"),
        "got: {message}"
    );
}

// A type is printed with its dictionary only where resolution would not restore it, so at the registered one it reads as it was written.
#[test]
fn a_type_at_the_registered_dictionary_prints_as_written() {
    let source = r#"
        use /std/{Nat, Bool, Str, print};
        pub concept Key(K: Type): pub Type {
            same(K, K) -> Bool
        }
        satisfy Key(Nat) {
            same(a, b) => a == b
        }
        pub struct Slot(K: Type, use Key(K), V: Type): pub Type {
            key: K,
            value: V
        }
        let one: Slot(Nat, Str) = Slot { key = 1, value = "one" };
        let seen: ? = one;
        print("no")
        "#;

    let message = error(source);
    assert!(
        message.contains("`Slot(Nat, Str)` inferred"),
        "got: {message}"
    );
}

// A concept's premise is a superclass field. A `use` parameter would index the concept by a dictionary, which no witness key reads, and the refusal names the rule.
#[test]
fn a_concept_takes_no_use_parameter() {
    let source = r#"
        use /std/{Nat, Bool, Str, print};
        pub concept Key(K: Type): pub Type {
            same(K, K) -> Bool
        }
        pub concept Keyed(K: Type, use Key(K)): pub Type {
            label(K) -> Str
        }
        print("no")
        "#;

    let message = error(source);
    assert!(
        message.contains(
            "the concept `Keyed` takes a `use` parameter\n│  a concept states a premise as a superclass field"
        ),
        "got: {message}"
    );
}

// A literal's applied head and a witness's concept application are calls of the type former, so a declaration over an `@` parameter has a literal and a witness: `Box(@Nat) { … }` is the type `Box(@Nat)` written before its fields, and `satisfy Named(@Nat)` registers at `Nat`.
#[test]
fn a_literal_head_and_a_witness_head_take_a_calls_marks() {
    let source = r#"
        use /std/{Nat, Str, print};
        pub struct Box(@A: Type): pub Type {
            value: A
        }
        pub concept Named(@A: Type): pub Type {
            name: Str
        }
        satisfy Named(@Nat) {
            name = "nat"
        }
        let box = Box(@Nat) { value = 1 };
        let bare: Box(@Nat) = Box { value = 2 };
        print(Str/concat(Named/name(@Nat), Nat/to_str(Nat/add(box.value, bare.value))))
        "#;

    assert_eq!(run(source), b"nat3");
}

// A head is checked as the application it is: a plain argument where the former declares an implicit parameter is one argument too many, as it is in a signature.
#[test]
fn a_literal_head_is_held_to_the_formers_marks() {
    let source = r#"
        use /std/{Nat, Str, print};
        pub struct Box(@A: Type): pub Type {
            value: A
        }
        let box = Box(Nat) { value = 1 };
        print("no")
        "#;

    let message = error(source);
    assert!(
        message.contains("argument count mismatch"),
        "got: {message}"
    );
}

// A type naming a dictionary other than the registered one is read under the one it names. Each of these leaves its `use` slot to the elaborator while the key type is still open, so the slot is solved by unification — against the expected type, or against the argument's — and resolution, which would write the registered `Key(Nat)` over it, finds the slot taken: the bare literal, the applied head, a constructor its expected type fixes, the operation and the witness over the type all answer through `never`. `a_call_runs_under_the_dictionary_an_argument_names_wherever_its_key_is_fixed` holds the same where the key type is fixed first.
#[test]
fn a_type_naming_another_dictionary_is_read_under_it() {
    let source = r#"
        use /std/{Nat, Bool, Str, Show, print};
        pub concept Key(K: Type): pub Type {
            same(K, K) -> Bool
        }
        satisfy Key(Nat) {
            same(a, b) => a == b
        }
        pub struct Slot(K: Type, use Key(K), V: Type): pub Type {
            key: K,
            value: V
        }
        let never: Key(Nat) = Key { same(a, b) => false };
        pub induct Chain(K: Type, use Key(K), V: Type): pub Type
        | done()
        | link(K, V, Chain(K, V))
        end
        let holds(@K: Type, use Key(K), @V: Type, at: Slot(K, V), key: K) -> Bool =>
            Key/same(at.key, key);
        let find(@K: Type, use Key(K), @V: Type, chain: Chain(K, V), key: K, otherwise: V) -> V =>
            match chain
            | done() => otherwise
            | link(at, value, rest) => match
                | Key/same(at, key) => value
                | _ => find(rest, key, otherwise)
                end
            end;
        satisfy (@K: Type, use Key(K), @V: Type) -> Show(Slot(K, V)) {
            show(at) => Bool/to_str(Key/same(at.key, at.key))
        }
        let plain: Slot(Nat, Str) = Slot { key = 2, value = "two" };
        let bare: Slot(Nat, use never, Str) = Slot { key = 2, value = "two" };
        let headed = Slot(Nat, use never, Str) { key = 2, value = "two" };
        let chain: Chain(Nat, use never, Str) = Chain/link(@_, use never, 2, "two", Chain/done());
        print(Str/concat(
            Str/concat(
                Str/concat(Bool/to_str(holds(plain, 2)), Bool/to_str(holds(bare, 2))),
                Str/concat(Bool/to_str(holds(headed, 2)), find(chain, 2, "none"))),
            Str/concat(Show/show(plain), Show/show(bare))))
        "#;

    assert_eq!(run(source), b"truefalsefalsenonetruefalse");
}

// A witness's head may name a dictionary another witness builds from its premise: `Slot(Option(A))` under `use Key(A)` holds `Key(Option(A))`'s witness applied to the premise. Applied to a premise yet to be found that witness is stuck where the goal's computes, so no unification names the premise, and the goal's dictionary names it through the witness both apply: one level down and two at the registered dictionaries, and in a function whose own premise is the dictionary, a hand-written one among them, which the last digit reads.
#[test]
fn a_premise_is_named_through_the_witness_that_builds_a_dictionary() {
    let source = r#"
        use /std/{Nat, Bool, Str, Option, print};
        pub concept Key(K: Type): pub Type {
            same(K, K) -> Bool
        }
        pub struct Slot(K: Type, use Key(K)): pub Type {
            key: K
        }
        pub concept Sized(T: Type): pub Type {
            size(T) -> Nat
        }
        satisfy Key(Nat) {
            same(a, b) => a == b
        }
        satisfy (@A: Type, use Key(A)) -> Key(Option(A)) {
            same(a, b) =>
                match a
                | some(x) => match b | some(y) => Key/same(x, y) | none() => false end
                | none() => match b | some(_) => false | none() => true end
                end
        }
        satisfy (@A: Type, use Key(A)) -> Sized(Slot(Option(A))) {
            size(at) => match Key/same(at.key, at.key) | true => 1 | false => 0 end
        }
        let never: Key(Nat) = Key { same(a, b) => false };
        let made(@A: Type, use Key(A), key: A) -> Slot(Option(A)) =>
            Slot { key = Option/some(key) };
        let through(@A: Type, use Key(A), at: Slot(Option(A))) -> Nat =>
            Sized/size(at);
        let one: Slot(Option(Nat)) = Slot { key = Option/some(1) };
        let two: Slot(Option(Option(Nat))) = Slot { key = Option/some(Option/some(1)) };
        print(Str/concat(
            Str/concat(Nat/to_str(Sized/size(one)), Nat/to_str(Sized/size(two))),
            Str/concat(
                Nat/to_str(through(made(1))),
                Nat/to_str(through(@Nat, use never, made(@Nat, use never, 1))))))
        "#;

    assert_eq!(run(source), b"1110");
}

// The control: a dictionary that is no witness applied names no premise, so the type under a hand-written one has no witness, and the report says which was wanted.
#[test]
fn a_dictionary_no_witness_builds_names_no_premise() {
    let source = r#"
        use /std/{Nat, Bool, Option, print};
        pub concept Key(K: Type): pub Type {
            same(K, K) -> Bool
        }
        pub struct Slot(K: Type, use Key(K)): pub Type {
            key: K
        }
        pub concept Sized(T: Type): pub Type {
            size(T) -> Nat
        }
        satisfy Key(Nat) {
            same(a, b) => a == b
        }
        satisfy (@A: Type, use Key(A)) -> Key(Option(A)) {
            same(a, b) =>
                match a
                | some(x) => match b | some(y) => Key/same(x, y) | none() => false end
                | none() => match b | some(_) => false | none() => true end
                end
        }
        satisfy (@A: Type, use Key(A)) -> Sized(Slot(Option(A))) {
            size(at) => 1
        }
        let flat: Key(Option(Nat)) = Key { same(a, b) => true };
        let odd: Slot(Option(Nat), use flat) = Slot { key = Option/some(1) };
        print(Nat/to_str(Sized/size(odd)))
        "#;

    let message = error(source);
    assert!(message.contains("no witness"), "got: {message}");
    assert!(
        message.contains("wanted: `Sized(Slot(Option(Nat), use Key { (a, b) => true }))`"),
        "got: {message}"
    );
}

// One premise is one dictionary: two values under different ones cannot both be the arguments of an operation whose signature names the dictionary once, and the elaborator says so rather than choosing.
#[test]
fn two_dictionaries_in_one_call_are_refused() {
    let source = r#"
        use /std/{Nat, Bool, Str, Show, print};
        pub concept Key(K: Type): pub Type {
            same(K, K) -> Bool
        }
        satisfy Key(Nat) {
            same(a, b) => a == b
        }
        pub struct Slot(K: Type, use Key(K), V: Type): pub Type {
            key: K,
            value: V
        }
        let never: Key(Nat) = Key { same(a, b) => false };
        let alike(@K: Type, use Key(K), @V: Type, left: Slot(K, V), right: Slot(K, V)) -> Bool =>
            Key/same(left.key, right.key);
        let plain: Slot(Nat, Str) = Slot { key = 2, value = "two" };
        let bare: Slot(Nat, use never, Str) = Slot { key = 2, value = "two" };
        print(Bool/to_str(alike(plain, bare)))
        "#;

    let message = error(source);
    assert!(message.contains("type mismatch"), "got: {message}");
    assert!(
        message.contains("use Key { (a, b) => false }"),
        "got: {message}"
    );
}

// A premise whose key is a reduction waiting on an implicit waits for the argument that gives it, as one whose key is the implicit itself does: `Pick(b)` is stuck on `b` where the walk reaches the premise, and `at` gives `b` one argument later, whichever of the two is declared first. And a slot left open that long is still resolution's: where an argument's type names another dictionary under a definition that drops its premise, the call runs under the registered one, with its implicit written or left out.
#[test]
fn a_premise_over_a_stuck_key_waits_for_the_argument_that_gives_it() {
    let source = r#"
        use /std/{Nat, Bool, Str, List, print};
        pub concept Key(K: Type): pub Type {
            same(K, K) -> Bool
        }
        satisfy Key(Nat) {
            same(a, b) => a == b
        }
        let never: Key(Nat) = Key { same(a, b) => false };
        let Pick(b: Bool) -> Type => match b | true => Nat | false => Str end;
        induct Flag: (Bool) -> Type | flag(b: Bool): (b) end
        let same_at(@b: Bool, use Key(Pick(b)), at: Flag(b), key: Pick(b)) -> Bool =>
            Key/same(key, key);
        let same_after(@b: Bool, at: Flag(b), use Key(Pick(b)), key: Pick(b)) -> Bool =>
            Key/same(key, key);
        let Shelf(b: Bool, use Key(Pick(b))) -> Type => List(Pick(b));
        let on_shelf(@b: Bool, use Key(Pick(b)), at: Shelf(b), key: Pick(b)) -> Bool =>
            Key/same(key, key);
        let shelved: Shelf(true, use never) = [1, 2];
        print(Str/join(" ", [
            Bool/to_str(same_at(Flag/flag(true), 2)),
            Bool/to_str(same_at(@true, Flag/flag(true), 2)),
            Bool/to_str(same_after(Flag/flag(true), 2)),
            Bool/to_str(on_shelf(shelved, 2)),
            Bool/to_str(on_shelf(@true, shelved, 2)),
        ]))
        "#;

    assert_eq!(run(source), b"true true true true true");
}

// A slot is answered where its call completes, so the dictionary an argument's type names is the call's wherever the key type was fixed: left to inference, written as an implicit, written ahead of the premise, given by an earlier argument, or fixed by a constructor's payload ahead of its expected type. Where no argument names one the call takes the registered dictionary, and one written at the slot is the one meant.
#[test]
fn a_call_runs_under_the_dictionary_an_argument_names_wherever_its_key_is_fixed() {
    let source = r#"
        use /std/{Nat, Bool, Str, print};
        pub concept Key(K: Type): pub Type {
            same(K, K) -> Bool
        }
        satisfy Key(Nat) {
            same(a, b) => a == b
        }
        pub struct Slot(K: Type, use Key(K), V: Type): pub Type {
            key: K,
            value: V
        }
        pub induct Chain(K: Type, use Key(K), V: Type): pub Type
        | done()
        | link(K, V, Chain(K, V))
        end
        let never: Key(Nat) = Key { same(a, b) => false };
        let holds(@K: Type, use Key(K), @V: Type, at: Slot(K, V), key: K) -> Bool =>
            Key/same(at.key, key);
        let holds_at(K: Type, use Key(K), @V: Type, at: Slot(K, V), key: K) -> Bool =>
            Key/same(at.key, key);
        let holds_after(@K: Type, key: K, use Key(K), @V: Type, at: Slot(K, V)) -> Bool =>
            Key/same(at.key, key);
        let heads(@K: Type, use Key(K), @V: Type, chain: Chain(K, V), key: K) -> Bool =>
            match chain | done() => false | link(at, _, _) => Key/same(at, key) end;
        let plain: Slot(Nat, Str) = Slot { key = 2, value = "two" };
        let bare: Slot(Nat, use never, Str) = Slot { key = 2, value = "two" };
        let chain: Chain(Nat, use never, Str) = Chain/link(2, "two", Chain/done());
        let two: Nat = 2;
        print(Str/join(" ", [
            Bool/to_str(holds(bare, 2)),
            Bool/to_str(holds(@Nat, bare, 2)),
            Bool/to_str(holds_at(Nat, bare, 2)),
            Bool/to_str(holds_after(two, bare)),
            Bool/to_str(heads(chain, 2)),
            Bool/to_str(holds(@Nat, plain, 2)),
            Bool/to_str(holds_at(Nat, plain, 2)),
            Bool/to_str(holds_after(two, plain)),
            Bool/to_str(holds_at(Nat, use never, bare, 2)),
        ]))
        "#;

    assert_eq!(
        run(source),
        b"false false false false false true true true false"
    );
}

// A dictionary's superclass is the table's entry at its key, whatever its other fields say: a field whose type names another dictionary is a mismatch, where a call's slot would have taken the one named. Answered with the literal's other slots, the superclass of `Keyed(Nat)` would be `other`, and `Hashy/code` would answer through the table and through `Keyed(Nat)` differently.
#[test]
fn a_superclass_is_the_registered_dictionary_whatever_a_field_names() {
    let source = r#"
        use /std/{Nat, Str, print};
        pub concept Hashy(K: Type): pub Type {
            code(K) -> Nat
        }
        satisfy Hashy(Nat) {
            code(n) => n
        }
        let other: Hashy(Nat) = Hashy { code(n) => 0 };
        pub struct Slot(K: Type, use Hashy(K), V: Type): pub Type {
            key: K,
            value: V
        }
        pub concept Keyed(K: Type): pub Type {
            use Hashy(K),
            sample: Slot(K, Nat),
        }
        let odd: Slot(Nat, use other, Nat) = Slot { key = 1, value = 1 };
        satisfy Keyed(Nat) {
            sample = odd
        }
        print("unreachable")
        "#;

    let message = error(source);
    assert!(message.contains("type mismatch"), "got: {message}");
    assert!(
        message.contains("inferred: `Slot(Nat, use Hashy { (n) => 0 }, Nat)`"),
        "got: {message}"
    );
}
