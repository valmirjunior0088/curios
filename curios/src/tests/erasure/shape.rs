//! A structural type's runtime shape is its telescope's: a function takes a parameter for each binder and an anonymous tuple holds a field for each member, whatever a binder's type is read as. Each program makes a value at one reading of its type and uses it at another, a substitution or a refinement apart, where one reads a binder as a type and the other as a variable. With a binder dropped by either reading, the first three print `1`, the fourth stops the compiler in `curios-cps`'s verifier, and the tuple traps.
//!
//! A nominal type's runtime shape is its declaration's row at the sorts its instance states, read by every site that builds or reads a value of it: a use at `Prop` of a declaration that leaves its sort to its caller reads the row at `Prop`, which keeps no field for a proof, and a body generic in that sort is linked at the sort each use states.

use crate::test_support::*;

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

// A tuple holding a proof beside a number is two fields to a reader that knows the first only as a variable at a sort its caller states.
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
    assert_eq!(named("/sys/Option{Type}"), 1);
}
