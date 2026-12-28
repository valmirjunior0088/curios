//! The bound behind `curios-emit/README.md`'s decision "A flattening extends the payload its first piece wrote last", whose figures the bench's `rope_alternation_collections` reads: a list grown an element a step and read in turn: at its first element (`rope_push_first.crs`) or by a window past it (`rope_push_drop.crs`), each of which a flattening reaches, against `rope_push_peek.crs`, which grows it alike and reads only the element it has just appended. Collections are counted from the engine's own records through `curios_native::test_support::collected`, as `churn.rs` counts them.

use {
    crate::test_support::*,
    curios_common::fill,
    curios_native::{Compiled, test_support::*},
};

/// Collections during one run at `n`, from the engine's own records.
fn collections(compiled: &Compiled, n: u64) -> usize {
    collected(|| run_at(compiled, n)).1.collections
}

/// An alternation of appends with reads of what a flattening reaches copies each element a bounded number of times, so at the largest size it collects about as rarely as its control, which flattens nothing — where one whose flattenings copied the whole run collected hundreds of times. Collection counts are deterministic, which is what makes the bound assertable.
#[test]
fn an_alternation_collects_about_as_rarely_as_its_control() {
    let [first, past, control] = alternation_programs();
    let largest = SIZES[SIZES.len() - 1];
    let floor = collections(&control.1, largest);

    for (label, compiled) in [first, past] {
        let count = collections(&compiled, largest);
        assert!(
            count <= floor + 4,
            "{label}: {count} collections at N = {largest}, its control {floor}"
        );
    }
}

/// A loop that prepends to a list and looks at its head at each turn, twice or more at one list, as one that drops adjacent duplicates does. A flattening of the list is wasted at the next prepend, so it is made only once the looks have paid for it, and the loop collects about as rarely as its control, which looks at each list once.
#[test]
fn a_look_at_the_head_of_a_list_prepended_to_copies_no_more_than_it_reads() {
    let [looked, control] = ["m / 4", "m"].map(|kept| {
        compiled_of(&fill!(
            r#"
            use /std/{Str, Nat, List, Option, Result, Proc, Fmt, Io}
            def squeezed(i: Nat, acc: List(Nat)) -> List(Nat) =>
                match i
                | 0 => acc
                | m + 1 =>
                    match acc
                    | [] => squeezed(m, [${kept}])
                    | [h, .._] =>
                        match h == ${kept}
                        | true => squeezed(m, acc)
                        | false => squeezed(m, [${kept}, ..acc])
                        end
                    end
                end;
            def execute() -> Io/Try(Str, {}) =>
                let arguments = Proc/args()!;
                let bytes = Option/to_result(List/first(arguments), "no input")!;
                let s = Result/map_failure(Str/try_of_bytes(bytes), (_) => "invalid utf-8")!;
                let n = Option/to_result(Nat/try_of_str(Str/trim(s)), "bad input")!;
                let () = Fmt/print("%\n")(List/length(squeezed(n, [])))!;
                Io/Try/pure(());
            execute()
            "#,
            kept
        ))
    });
    assert_eq!(run_at(&looked, 8), b"2\n");
    assert_eq!(run_at(&control, 8), b"8\n");

    let largest = SIZES[SIZES.len() - 1];
    let [count, floor] = [&looked, &control].map(|compiled| collections(compiled, largest));
    assert!(
        count <= floor + 4,
        "{count} collections at N = {largest}, its control {floor}"
    );
}
