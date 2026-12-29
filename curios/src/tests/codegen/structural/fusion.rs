//! Packed literals and field stores fusing to a flat build, and the regrown store that stays lazy.

use crate::test_support::*;

/// A packed literal's non-constant atoms fuse into one flat chunk build (`fuse_append_chains` in `curios-cps`): the byte literal's two runtime atoms become a `BytesChunk(X, 2)`, in place of the append-per-atom chains the lowering honestly writes, and the program still prints what the chains would. The taint keeps every atom out of constant folding, so the chunks survive to emission and the equality runs over runtime-built values.
#[test]
fn tainted_packed_literals_fuse_to_flat_chunks() {
    let source = r#"
        use /std/{Nat, List, Byte, Bytes, Str, Proc}
        def entry() -> /std/Io({}) =>
            let taint = List/length(Proc/args()!);
            let a: Byte = match taint | 0 => 7 | _ => 9 end;
            let y: Byte = match taint | 0 => 8 | _ => 10 end;
            let bytes = 0x[a, y, 0x21];
            match bytes == 0x[7, 8, 0x21]
            | true => /std/print("ok\n")
            | false => /std/print("bad\n")
            end;
        entry()
        "#;

    let module = cps_optm_module(source);
    assert!(
        emits(&module, |op| *op == curios_cps::Intrinsic::BytesChunk(2)),
        "the byte atoms fuse into one chunk: {module}"
    );

    assert_eq!(run(source), b"ok\n");
}

/// A list stored into a field the ANF census marks indexed-only settles at the store, and the settle over the literal's unshared construction tree fuses into one exact flat build (`flatten_indexed_lists` in `curios-cps`): the spliced rebuild becomes a `ListFlat` in place of the concat-of-rope-nodes the lowering honestly writes, and the read answers the same element. The reads reach the census through `/std/List/try_get`, so the fixture also pins the census's deferral through saturated known calls — the shape every real read has at the arena.
#[test]
fn indexed_field_store_fuses_to_flat_build() {
    let source = r#"
        use /std/{Nat, List, Str, Option, Proc}

        induct Box: Type
        | pack(items: List(Nat))
        end

        def entry() -> /std/Io({}) =>
            let taint = List/length(Proc/args()!);
            let pre = [taint + 1, taint + 2];
            let post = [taint + 3, taint + 4];
            let boxed = Box/pack([..pre, taint + 9, ..post]);
            match boxed
            | pack(items) =>
                match List/try_get(items, 2)
                | some(v) => /std/print(Str/concat(Nat/to_str(v), "\n"))
                | none() => /std/print("none\n")
                end
            end;
        entry()
        "#;

    // The named verdict first — the assertion surface — then the fused op it becomes, then the behavior.
    assert!(
        census_settles(source, "/Box", "pack", "items"),
        "the census marks the stored field indexed-only"
    );
    let module = cps_optm_module(source);
    assert!(
        emits(&module, |op| *op == curios_cps::Intrinsic::ListFlat(3)),
        "the spliced store flattens to one exact build: {module}"
    );

    assert_eq!(run(source), b"9\n");
}

/// A field read by position through a function of the program's own settles as one read directly does, and does not where what the function answers is grown.
#[test]
fn a_field_read_through_a_function_settles_where_its_answer_is_indexed() {
    for (read, settles) in [
        ("List/try_get(items(boxed), 2)", true),
        ("List/try_get([..items(boxed), taint], 2)", false),
    ] {
        let source = format!(
            r#"
            use /std/{{Nat, List, Str, Option, Proc}}

            induct Box: Type
            | pack(items: List(Nat))
            end

            def items(boxed: Box) -> List(Nat) => match boxed | pack(held) => held end;

            def entry() -> /std/Io({{}}) =>
                let taint = List/length(Proc/args()!);
                let pre = [taint + 1, taint + 2];
                let boxed = Box/pack([..pre, ..pre, taint + 9]);
                match {read}
                | some(v) => /std/print(Str/concat(Nat/to_str(v), "\n"))
                | none() => /std/print("none\n")
                end;
            entry()
            "#
        );

        assert_eq!(
            census_settles(&source, "/Box", "pack", "items"),
            settles,
            "{read}"
        );
        assert_eq!(run(&source), b"1\n", "{read}");
    }
}

/// An anonymous tuple's row is shared by every tuple of its width, so the census keys none of its fields: the list in one triple's first field is measured by index, the scalar in another's is never read, and the scalar is stored as it is rather than settled as a list, which would trap, `wasm unreachable`, where the program has an answer.
#[test]
fn a_shared_tuple_field_settles_nothing() {
    let source = r#"
        use /std/{Nat, List, Proc}

        def entry() -> /std/Io({}) =>
            let n = List/length(Proc/args()!);
            let a: {List(Nat), Nat, Nat} = ([n, 2, 3], 0, 0);
            let b: {Nat, Nat, Nat} = (7, n, 0);
            /std/print(Nat/to_str(List/length(a.0) + b.1));
        entry()
        "#;

    let module = cps_optm_module(source);
    assert!(
        !emits(&module, |op| *op == curios_cps::Intrinsic::ListSettle),
        "{module}"
    );

    assert_eq!(run(source), b"3");
}

/// A field at a type parameter holds bytes in one tree and a list in another. The list's reads only index it, and they say nothing of the bytes stored beside them, so neither store is settled as a list, which would trap at the bytes.
#[test]
fn a_field_that_is_a_list_at_one_type_alone_settles_nothing() {
    let source = r#"
        use /std/{Bytes, List, Nat, Proc}

        induct Tree(A: Type): Type
        | leaf()
        | node(value: A, rest: Tree(A))
        end

        def bytes_sum(t: Tree(Bytes)) -> Nat =>
            match t | leaf() => 0 | node(v, r) => Bytes/length(v) + bytes_sum(r) end;
        def lists_sum(t: Tree(List(Nat))) -> Nat =>
            match t | leaf() => 0 | node(v, r) => List/length(v) + lists_sum(r) end;
        def bytes(n: Nat) -> Tree(Bytes) =>
            match n | 0 => Tree/leaf() | m + 1 => Tree/node(0x[1, 2, 3], bytes(m)) end;
        def lists(n: Nat) -> Tree(List(Nat)) =>
            match n | 0 => Tree/leaf() | m + 1 => Tree/node([m, m], lists(m)) end;

        def entry() -> /std/Io({}) =>
            let n = List/length(Proc/args()!) + 2;
            /std/print(Nat/to_str(bytes_sum(bytes(n)) * 10 + lists_sum(lists(n))));
        entry()
        "#;

    assert!(!census_settles(source, "/Tree", "node", "value"));
    assert_eq!(run(source), b"64");
}

/// A field whose type another field decides holds a list or bytes by that field's value, so a read of the list settles no store of it.
#[test]
fn a_field_whose_type_another_decides_settles_nothing() {
    let source = r#"
        use /std/{Bool, Bytes, List, Nat, Proc}

        def Held(tag: Bool) -> Type => match tag | true => List(Nat) | false => Bytes end;

        struct Slot: Type { tag: Bool, held: Held(tag) }

        def size(s: Slot) -> Nat =>
            match s
            | Slot{ tag = tag, held = held } =>
                match tag | true => List/length(held) | false => Bytes/length(held) end
            end;

        def build(n: Nat) -> Slot =>
            match n == 0
            | true => Slot{ tag = false, held = 0x[1, 2, 3] }
            | false => Slot{ tag = true, held = [n, n] }
            end;

        def entry() -> /std/Io({}) =>
            /std/print(Nat/to_str(size(build(List/length(Proc/args()!)))));
        entry()
        "#;

    assert_eq!(run(source), b"3");
}

/// The builder idiom is protected: a field whose values are re-grown — the accumulator spelling `[..items, x]` — is poisoned by the census, so no settle is inserted and no flat build fires, and the loop keeps its O(1) append steps.
#[test]
fn regrown_field_store_stays_lazy() {
    let source = r#"
        use /std/{Nat, List, Str, Proc}

        induct Acc: Type
        | keep(items: List(Nat))
        end

        def grow(taint: Nat, n: Nat, acc: Acc) -> Acc =>
            match n
            | 0 => acc
            | m + 1 =>
                match acc
                | keep(items) => grow(taint, m, Acc/keep([..items, m + taint]))
                end
            end;
        def entry() -> /std/Io({}) =>
            let taint = List/length(Proc/args()!);
            let result = grow(taint, 3, Acc/keep([]));
            match result
            | keep(items) => /std/print(Str/concat(Nat/to_str(List/length(items)), "\n"))
            end;
        entry()
        "#;

    assert!(
        !census_settles(source, "/Acc", "keep", "items"),
        "a re-grown field is never marked"
    );
    let module = cps_optm_module(source);
    assert!(
        !emits(&module, |op| matches!(
            op,
            curios_cps::Intrinsic::ListSettle | curios_cps::Intrinsic::ListFlat(_)
        )),
        "a re-grown field is never settled: {module}"
    );

    assert_eq!(run(source), b"3\n");
}

/// The demand rule stands alone: a local concatenation whose every use is indexing-shaped — here through `try_get`'s parameter, so the fact is interprocedural — builds flat with no field store involved.
#[test]
fn indexed_local_concat_fuses_to_flat_build() {
    let source = r#"
        use /std/{Nat, List, Str, Option, Proc}
        def entry() -> /std/Io({}) =>
            let taint = List/length(Proc/args()!);
            let a = [taint + 1, taint + 2];
            let b = [taint + 3, taint + 4];
            let joined = [..a, ..b];
            match List/try_get(joined, 3)
            | some(v) => /std/print(Str/concat(Nat/to_str(v), "\n"))
            | none() => /std/print("none\n")
            end;
        entry()
        "#;

    let module = cps_optm_module(source);
    assert!(
        emits(&module, |op| *op == curios_cps::Intrinsic::ListFlat(2)),
        "the indexed concat flattens: {module}"
    );

    assert_eq!(run(source), b"4\n");
}
