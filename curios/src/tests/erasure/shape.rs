//! A structural type's runtime shape is read off its telescope: a function takes a parameter for each binder, and an anonymous tuple holds a field for each member that is no proof. Each program makes a value at one reading of its type and uses it at another, a substitution or a refinement apart, where one reads a binder as a type and the other as a variable, or where both read a proof, which is one at every reading. With a type dropped where a reading shows it, a function is called with an argument it has no parameter for, and a tuple is read at a field it was built without.
//!
//! A nominal type's runtime shape is its declaration's row at the sorts its instance states, read by every site that builds or reads a value of it: a use at `Prop` of a declaration that leaves its sort to its caller reads the row at `Prop`, which keeps no field for a proof, and a body generic in that sort is linked at the sort each use states.

use {
    crate::test_support::*,
    curios_common::fill,
    curios_cps::{Node, ValueExpr},
};

// The lambda is written at `(Type, Nat) -> Nat`, with `A` the caller's `Type`, and called at `(A, Nat) -> Nat`.
#[test]
fn a_function_written_at_a_universe_is_called_at_a_variable() {
    let source = r#"
        use /std/{Nat}
        def apply(@A: Type, h: (A, Nat) -> Nat, a: A) -> Nat => h(a, 41);
        /std/print(Nat/to_str(apply((t, n) => n + 1, Nat)))
        "#;
    assert_eq!(run(source), b"42");
}

// The same with a proposition where the type went, the callee leaving its variable's sort to the caller: a proof is a value of that variable to the callee, and fills the parameter a type's value would.
#[test]
fn a_function_written_at_a_proposition_is_called_at_a_variable() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{True}
        def apply(@A: Sort, h: (A, Nat) -> Nat, a: A) -> Nat => h(a, 41);
        /std/print(Nat/to_str(apply((p, n) => n + 1, True/qed())))
        "#;
    assert_eq!(run(source), b"42");
}

// The other way about: the function is written at a variable, inside the definition that hands it back, and called at the universe the caller put there.
#[test]
fn a_function_written_at_a_variable_is_called_at_a_universe() {
    let source = r#"
        use /std/{Nat}
        def make(@A: Type, a: A) -> (A, Nat) -> Nat => (b, n) => n + 1;
        /std/print(Nat/to_str(make(Nat)(Nat, 41)))
        "#;
    assert_eq!(run(source), b"42");
}

// A domain a type-level `match` computes is a universe at one argument and stuck at a variable.
#[test]
fn a_function_typed_by_a_computed_domain_is_called_at_its_stuck_form() {
    let source = r#"
        use /std/{Nat}
        def Sel(n: Nat) -> Type =>
            match n | 0 => Nat | k + 1 => Type end;
        def f(x: Nat, keep: (b: Sel(x), n: Nat) -> Nat, a: Sel(x)) -> Nat => keep(a, 41);
        /std/print(Nat/to_str(f(1, (b, n) => n + 1, Nat)))
        "#;
    assert_eq!(run(source), b"42");
}

// The same domain read under an arm's refinement, which makes it a universe at the call and leaves it stuck where the function is written.
#[test]
fn a_function_written_outside_an_arm_is_called_under_its_refinement() {
    let source = r#"
        use /std/{Nat}
        def Sel(n: Nat) -> Type =>
            match n | 0 => Nat | k + 1 => Type end;
        def f(x: Nat, keep: (b: Sel(x), n: Nat) -> Nat, a: Sel(x)) -> Nat =>
            match x | 0 => 0 | xp + 1 => keep(a, 41) end;
        def outer(x: Nat, a: Sel(x)) -> Nat => f(x, (b, n) => n + 1, a);
        /std/print(Nat/to_str(outer(1, Nat)))
        "#;
    assert_eq!(run(source), b"42");
}

// A tuple built at `{Type, Nat}` and read at `{A, Nat}`: its second field is its second field at both.
#[test]
fn a_tuple_built_at_a_universe_is_read_at_a_variable() {
    let source = r#"
        use /std/{Nat}
        def second(@A: Type, p: {A, Nat}) -> Nat => p.1;
        /std/print(Nat/to_str(second((Nat, 41))))
        "#;
    assert_eq!(run(source), b"41");
}

// The form of `second` a proof is handed to is the one at `Prop`, which reads the pair as it was built: a proof that is no field, and the number the pair is.
#[test]
fn a_tuple_built_at_a_proposition_is_read_at_a_variable() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{True}
        def second(@A: Sort, p: {A, Nat}) -> Nat => p.1;
        /std/print(Nat/to_str(second((True/qed(), 41))))
        "#;
    assert_eq!(run(source), b"41");
}

// The proof stands between the two numbers, so the second is the third member of the type and the second field of the value, in the form at `Prop` as where the tuple is built. The form at `Type` reads three fields.
#[test]
fn a_member_after_a_proof_is_read_at_a_variable() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{True}
        def ends(@A: Sort, p: {Nat, A, Nat}) -> Nat => p.0 + p.2;
        /std/print(Nat/to_str(ends((1, True/qed(), 41)) + ends((100, 7, 200))))
        "#;
    assert_eq!(run(source), b"342");
}

// A type keeps its field where the proof beside it has none: the tuple is built at `{Type, True, Nat}` and read at `{A, True, Nat}`.
#[test]
fn a_tuple_keeps_a_type_and_not_the_proof_beside_it() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{True}
        def third(@A: Type, p: {A, True, Nat}) -> Nat => p.2;
        /std/print(Nat/to_str(third((Nat, True/qed(), 41))))
        "#;
    assert_eq!(run(source), b"41");
}

// A pair beside its proof is the pair, so a read of the one inside is a read of the whole.
#[test]
fn a_pair_beside_its_proof_is_the_pair() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{True}
        def sum(p: {{Nat, Nat}, True}) -> Nat => p.0.0 + p.0.1;
        /std/print(Nat/to_str(sum(((1, 41), True/qed()))))
        "#;
    assert_eq!(run(source), b"42");
}

// `D` has a sort in no scope but an arm's, `Prop` in one and `Type` in the other, and `{D, Nat}` is spelled alike in both: a mask one arm read, kept for the other, reads the number at a place it is not at.
#[test]
fn a_tuple_over_a_sort_an_arm_states_is_read_at_each_arms_own() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{True}
        induct At: (Type) -> Type | proof(): (Prop) | data(): (Type) end
        def Pair(S: Type, D: S, at: At(S)) -> Type =>
            match at | proof() => {D, Nat} | data() => {D, Nat} end;
        def second(S: Type, D: S, at: At(S), pair: Pair(S, D, at)) -> Nat =>
            match at | proof() => pair.1 | data() => pair.1 end;
        let proven = second(Prop, True, At/proof(), (True/qed(), 41));
        let held = second(Type, Nat, At/data(), (7, 1));
        /std/print(Nat/to_str(proven + held))
        "#;
    assert_eq!(run(source), b"42");
}

// What a structure's one kept field is, is read with the type the structure drops in scope: whether `x` is a proof is a question about `A`, asked where `kept`'s parameter states its shape.
#[test]
fn a_pair_over_a_type_its_structure_drops_is_read_with_the_type_in_scope() {
    let source = r#"
        use /std/{Nat, Eq}
        struct Held: pub Type { A: Type, held: {x: A, same: Eq()(x, x)} }
        def kept(h: Held, n: Nat) -> Nat => n;
        /std/print(Nat/to_str(kept(Held { A = Nat, held = (x = 1, same = Eq/refl()) }, 42)))
        "#;
    assert_eq!(run(source), b"42");
}

// A search that answers a number beside the proof that it is within its list builds what one answering a structure of the two builds, the number alone. The answers are held in a list, so what each is built as outlives the optimizer.
#[test]
fn an_answer_beside_its_proof_is_built_as_a_structure_of_the_two_is() {
    let program = |answer: &str, made: &str| {
        fill!(
            r#"
        use /std/{Nat, List, Option, Proc, Io, print}
        use /std/Bool/{Holds}
        struct At(xs: List(Nat)): Type { at: Nat, within: Holds(at < List/length(xs)) }
        def search(xs: List(Nat), n: Nat) -> Option(${answer}) =>
            match /std/Bool/holds(n < List/length(xs))
            | none() => Option/none()
            | some(within) => Option/some(${made})
            end;
        def entry() -> Io({}) =>
            let args = Proc/args()!;
            let xs = [1, 2, 3, List/length(args)];
            let found = List/map(xs, (n) => search(xs, n));
            print(Nat/to_str(List/fold(found, 0, (answer, total) =>
                match answer | some(hit) => hit.at + total | none() => total end)));
        entry()
        "#,
            answer,
            made
        )
    };
    let pair = program(
        "{at: Nat, within: Holds(at < List/length(xs))}",
        "(at = n, within = within)",
    );
    let structure = program("At(xs)", "At(xs) { at = n, within = within }");
    let rows = |source: &str| {
        cps_optm_module(source)
            .nodes()
            .iter()
            .flatten()
            .filter(|node| {
                matches!(
                    node,
                    Node::LetValue {
                        value: ValueExpr::Tuple(_) | ValueExpr::Row(..),
                        ..
                    }
                )
            })
            .count()
    };

    assert_eq!(run(&pair), b"6");
    assert_eq!(run(&structure), b"6");
    assert_eq!(rows(&pair), rows(&structure));
}

// A structure's layout is its declaration's, which every site reads; a function it holds is a structural value all the same.
#[test]
fn a_function_held_in_a_structure_is_called_at_a_variable() {
    let source = r#"
        use /std/{Nat}
        struct Runner(A: Type): Type { run: (A, Nat) -> Nat }
        def call(@A: Type, runner: Runner(A), a: A) -> Nat => runner.run(a, 41);
        /std/print(Nat/to_str(call(Runner { run = (t, n) => n + 1 }, Nat)))
        "#;
    assert_eq!(run(source), b"42");
}

// `S(P)` is `S` at `Prop`, `A` being the proposition `P` there, so its row keeps `y` alone, and the family `U` holding one reads that row, as the site building it does. A row read by one of them at another sort, or off the reading rather than the declaration, would be a value of `S` built at one row and read at another.
#[test]
fn a_structure_is_its_declarations_row_where_a_reading_erases_a_field() {
    let source = r#"
        use /std/{Nat, List, Proc}
        struct S(A: Sort): Type {
            x: A,
            y: Nat,
        }
        induct P: Prop
        | p()
        end
        induct U: Type
        | a(s: S(P))
        | b()
        end
        def pick(u: U) -> Nat =>
            match u
            | a(s) => s.y
            | b() => 7
            end;
        def entry() -> /std/Io({}) =>
            let n = List/length(Proc/args()!);
            /std/print(Nat/to_str(pick(U/a(S(P) { x = P/p(), y = n + 40 }))));
        entry()
        "#;
    assert_eq!(run(source), b"40");
}

// `count` leaves its sort to its caller and matches into data, so it erases to a form at each sort: at `Type` its `some` arm reads a payload, at `Prop` none, `holds` building its options at `Prop`. A use linked at the other sort's form would read a value built at one row at the other.
#[test]
fn a_body_generic_in_a_sort_is_linked_at_the_sort_each_use_states() {
    let source = r#"
        use /std/{Nat, Bool, Option, print}
        def count(@A: Sort, o: Option(A)) -> Nat => match o | some(_) => 1 | none() => 0 end;
        print(Nat/to_str(count(Option/some(4)) + count(Bool/holds(true)) + count(Bool/holds(false))))
        "#;
    assert_eq!(run(source), b"2");
}

// A tuple over the sort is a pair of values at `Type` and one proposition, which holds nothing, at `Prop`: `total` erases to a form that projects both fields and to one that reads none of its tuple. A use at `Prop` linked to the form that projects would read the fields of a value that has none.
#[test]
fn a_body_that_reads_a_tuple_over_a_sort_is_linked_at_the_sort_each_use_states() {
    let source = r#"
        use /std/{Nat, print}
        use /std/Bool/{True}
        def total(@A: Sort, x: {A, A}, f: (A) -> Nat) -> Nat => f(x.0) + f(x.1);
        print(Nat/to_str(total((1, 2), (n) => n) + total((True/qed(), True/qed()), (_) => 10)))
        "#;
    assert_eq!(run(source), b"23");
}

// An arm answers a function into the types, and what the match answers is applied outside it: at `K(true)`, which is `Type`, the arm holds a function of the one parameter its reader applies, whatever `g(0)` is.
#[test]
fn a_function_into_the_types_an_arm_answers_is_applied_outside_its_match() {
    let source = r#"
        use /std/{Nat, Bool, List}
        def K(b: Bool) -> Type => match b | true => Type | false => Nat end;
        def pick(b: Bool, g: (Nat) -> (Nat) -> Type) -> (Nat) -> K(b) =>
            match b | true => g(0) | false => (n) => n end;
        def read(b: Bool, x: K(b)) -> Nat => match b | true => 4 | false => x end;
        def at(b: Bool, g: (Nat) -> (Nat) -> Type) -> Nat => read(b, pick(b, g)(3));
        def family(_: Nat) -> (Nat) -> Type => (_) => Nat;
        def entry() -> /std/Io({}) =>
            let n = List/length(/std/Proc/args()!);
            /std/print(Nat/to_str(at(n < 100, family) + at(100 < n, family)));
        entry()
        "#;
    assert_eq!(run(source), b"7");
}

// The same function held in a list, whose reader knows what its elements answer as a variable and applies the first.
#[test]
fn a_function_into_the_types_a_list_holds_is_applied_at_a_variable() {
    let source = r#"
        use /std/{Nat, List}
        def called(@X: Type, fs: List((Nat) -> X)) -> Nat =>
            match fs | [] => 0 | [f, ..rest] => List/length([f(3)]) + List/length(rest) end;
        def at(g: (Nat) -> (Nat) -> Type) -> Nat => called([g(0)]);
        def family(_: Nat) -> (Nat) -> Type => (_) => Nat;
        /std/print(Nat/to_str(at(family)))
        "#;
    assert_eq!(run(source), b"1");
}

// Whether a latch is tripped is a `Bool`, which names no family: a program that asks, and reads an option of its own, holds each family it uses once, as the item declaring it registers the row.
#[test]
fn a_program_that_asks_a_latch_holds_each_family_once() {
    let module = anf(r#"
        use /std/{Io, Nat, Option}
        def first(o: Option(Nat)) -> Nat => match o | some(n) => n | none() => 0 end;
        def entry() -> Io({}) =>
            let l = Io/Latch/new()!;
            let tripped = Io/Latch/tripped(l)!;
            let o = match tripped | true => Option/some(1) | false => Option/none() end;
            /std/print(Nat/to_str(first(o)));
        entry()
        "#);
    let named = |name: &str| {
        module
            .families()
            .iter()
            .filter(|family| family.debug_name.as_deref() == Some(name))
            .count()
    };

    for family in module.families() {
        let name = family
            .debug_name
            .as_deref()
            .expect("a declared family is named");
        assert_eq!(named(name), 1, "`{name}` is held more than once");
    }
    assert_eq!(named("/std/Option/Option{Type}"), 1);
}
