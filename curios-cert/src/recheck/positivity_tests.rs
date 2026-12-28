//! Strict positivity as the certifier judges it, and the premise it rests on, of families the elaborator refuses before a module exists: a family nested in itself through an intrinsic carrier, a family indexed by a declaration that holds it, a family counting its own children, a recursion rotating its parameters, a definition before its family naming it in its own recursive call's argument, and a summary read under a declaration pair's vectors as they climb, written in Curios/Core and put to the certifier with nothing in scope, declaring the propositions it uses.

use {super::test_support::*, crate::*, curios_common::fill, curios_core::Global};

/// `induct Bad : (n: Nat) -> Type | c(fs: List((p: {m: Nat, x: Bad(m), h: Holds(0 < m)}) -> False)) : Bad(len(fs)) end`, closed with `w(1, c([w]), qed)`, where `w` reads the head of the list its argument was built from, the head there because the index says so: Curry's paradox through a list.
const CURRY_THROUGH_A_LIST: &str = r#"
induct /Bad: (n: #NatType) -> pub Type
| c(
    fs: #ListType(
        (
            x2: {
                    m: #NatType,
                    x:
                        #{node = InductType}
                        /Bad()(m),
                    h: /sys/Bool/Holds(#NatLe(1, m))
            }
        ) -> /sys/Bool/False
    )
): (
    #ListLen(
        (
            x3: {
                    m: #NatType,
                    x:
                        #{node = InductType}
                        /Bad()(m),
                    h: /sys/Bool/Holds(#NatLe(1, m))
            }
        ) -> /sys/Bool/False,
        fs
    )
)
end

((
    p: {
            m: #NatType,
            x:
                #{node = InductType}
                /Bad()(m),
            h: /sys/Bool/Holds(#NatLe(1, m))
    }
) =>
    ((mp: #NatType, xp: #{node = InductType} /Bad()(mp), hp: /sys/Bool/Holds(#NatLe(1, mp))) => (#{goal = (h2: /sys/Bool/Holds(#NatLe(1, mp))) -> /sys/Bool/False, cases = {family = /Bad}} match xp
    | c(payload) =>
        (
            h3: /sys/Bool/Holds(
                #NatLe(
                    1,
                    #ListLen(
                        (
                            x2: {
                                    m: #NatType,
                                    x:
                                        #{node = InductType}
                                        /Bad()(m),
                                    h: /sys/Bool/Holds(#NatLe(1, m))
                            }
                        ) -> /sys/Bool/False,
                        payload
                    )
                )
            )
        ) =>
            #ListGet(
                (
                    x3: {
                            m: #NatType,
                            x:
                                #{node = InductType}
                                /Bad()(m),
                            h: /sys/Bool/Holds(#NatLe(1, m))
                    }
                ) -> /sys/Bool/False,
                payload,
                0,
                /known(#NatLe(1, #ListLen((refuted: {m: #NatType, x: #{node = InductType} /Bad()(m), h: /sys/Bool/Holds(#NatLe(1, m))}) -> /sys/Bool/False, payload)), h3)
            )(p)
    end)(hp))((p).0, (p).1, (p).2))(
    (
        1,
        #{node = Variant}
        /Bad/c(
            #List(
                (
                    x4: {
                            m: #NatType,
                            x:
                                #{node = InductType}
                                /Bad()(m),
                            h: /sys/Bool/Holds(#NatLe(1, m))
                    }
                ) -> /sys/Bool/False,
                [
                    (
                        p2: {
                                m: #NatType,
                                x:
                                    #{node = InductType}
                                    /Bad()(m),
                                h: /sys/Bool/Holds(#NatLe(1, m))
                        }
                    ) =>
                        ((mp2: #NatType, xp2: #{node = InductType} /Bad()(mp2), hp2: /sys/Bool/Holds(#NatLe(1, mp2))) => (#{goal = (h4: /sys/Bool/Holds(#NatLe(1, mp2))) -> /sys/Bool/False, cases = {family = /Bad}} match xp2
                        | c(payload2) =>
                            (
                                h5: /sys/Bool/Holds(
                                    #NatLe(
                                        1,
                                        #ListLen(
                                            (
                                                x5: {
                                                        m: #NatType,
                                                        x:
                                                            #{node = InductType}
                                                            /Bad()(m),
                                                        h: /sys/Bool/Holds(#NatLe(1, m))
                                                }
                                            ) -> /sys/Bool/False,
                                            payload2
                                        )
                                    )
                                )
                            ) =>
                                #ListGet(
                                    (
                                        x6: {
                                                m: #NatType,
                                                x:
                                                    #{node = InductType}
                                                    /Bad()(m),
                                                h: /sys/Bool/Holds(#NatLe(1, m))
                                        }
                                    ) -> /sys/Bool/False,
                                    payload2,
                                    0,
                                    /known(#NatLe(1, #ListLen((refuted: {m: #NatType, x: #{node = InductType} /Bad()(m), h: /sys/Bool/Holds(#NatLe(1, m))}) -> /sys/Bool/False, payload2)), h5)
                                )(p2)
                        end)(hp2))((p2).0, (p2).1, (p2).2)]
            )
        ),
        #{node = Variant}
        /sys/Bool/True/qed()
    )
)
"#;

// `Bad` reaches itself only through the list, its index carrying the length a read at the head needs, and the term it closes with types at `False` once the family is admitted. `List` is covariant, so the arrow inside it counts where it stands, and the certifier's refusal of the family is the only one.
#[test]
fn curry_through_a_list_is_refused_at_the_family_alone() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${KNOWN_OF_HOLDS}\n${CURRY_THROUGH_A_LIST}",
        PROPOSITIONS,
        KNOWN_OF_HOLDS,
        CURRY_THROUGH_A_LIST
    ));

    assert!(
        matches!(
            &verdicts[..],
            [Refusal { name: Some(name), error: Error::NotPositive { .. } }] if *name == global("Bad")
        ),
        "{verdicts:?}"
    );
}

// A family that reads one whose own positivity was refused is refused for the read, and named beside it. `Bad` holds its own refutation and is not positive; `Holder`, a record of a `Bad`, is strictly positive in itself. `Bad` filed no vector, and read at the answer a family with none gets, as one not yet judged is (`unjudged_tests`), `Holder` would be called not positive for the refusal of another.
#[test]
fn a_family_that_reads_a_refused_one_is_refused_for_the_read() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\nstruct /Bad: pub Type { held: (x: #{node = StructType} /Bad()) -> /sys/Bool/False }\n\nstruct /Holder: pub Type { held: #{node = StructType} /Bad() }\n\n/sys/Bool/False",
        PROPOSITIONS
    ));

    assert!(
        refuses(&verdicts, Some("Bad"), |error| matches!(
            error,
            Error::NotPositive { .. }
        )),
        "{verdicts:?}"
    );
    assert!(
        refuses(&verdicts, Some("Holder"), |error| matches!(
            error,
            Error::ReadsRefused { family } if *family == global("Bad")
        )),
        "{verdicts:?}"
    );
    assert!(
        !refuses(&verdicts, Some("Holder"), |error| matches!(
            error,
            Error::NotPositive { .. }
        )),
        "{verdicts:?}"
    );
}

// A record held by a carrier no value hands it back through: `struct Bad { held: Io((Bad) -> False) }`, a description of its own refutation, and `struct Bad { held: Box(Bad) }`, which holds it as a plain payload would. `Io` is covariant, so the arrow inside it counts where it stands, and a box is read and written, so it is invariant: each is refused, the shapes a carrier with an eliminator would turn into Curry's paradox.
#[test]
fn a_record_held_by_an_effectful_carrier_is_refused() {
    for (carrier, held) in [
        (
            "a description of its refutation",
            "#IoType((x: #{node = StructType} /Bad()) -> /sys/Bool/False)",
        ),
        ("a box", "#BoxType(#{node = StructType} /Bad())"),
    ] {
        let verdicts = core_text_refusals(&fill!(
            "${PROPOSITIONS}\nstruct /Bad: pub Type { held: ${held} }\n\n/sys/Bool/False",
            PROPOSITIONS,
            held
        ));

        assert!(
            verdicts
                .iter()
                .any(|verdict| verdict.name == Some(global("Bad"))
                    && matches!(verdict.error, Error::NotPositive { .. })),
            "a record held in {carrier} was not refused as not positive: {verdicts:?}",
        );
    }
}

/// `struct S(G: (Type) -> Type) { f: (G(S(G))) -> False }`, closed at `G` the identity with `s.f(s)` over `s = S { (x) => x.f(x) }`: Curry's paradox with no recursion, the record reaching itself only as the argument of its own parameter, a function of types no vector speaks for.
const CURRY_THROUGH_A_PARAMETER: &str = r#"
struct /S(G: (A: Type) -> Type): pub Type {
    f: (
        x: G(
            #{node = StructType}
            /S(G)
        )
    ) -> /sys/Bool/False
}
((
    s:
        #{node = StructType}
        /S((A2: Type) => A2)
) =>
    (#{field = Struct(/S, 0)} s.0)(s))(
    /S((A3: Type) => A3) {
        (
            x2:
                #{node = StructType}
                /S((A4: Type) => A4)
        ) =>
            (#{field = Struct(/S, 0)} x2.0)(x2)
    }
)
"#;

// Nothing says how a parameter uses its argument, so the record reaching itself as one is read as reaching itself at `Mixed`: the record is refused, and the closing term, which types once it is admitted, is refused for nothing of its own.
#[test]
fn a_record_reaching_itself_through_its_own_parameter_is_refused() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${CURRY_THROUGH_A_PARAMETER}",
        PROPOSITIONS,
        CURRY_THROUGH_A_PARAMETER
    ));

    assert!(
        matches!(
            &verdicts[..],
            [Refusal { name: Some(name), error: Error::NotPositive { .. } }] if *name == global("S")
        ),
        "{verdicts:?}"
    );
}

/// `/S` is indexed by `/W`, whose `wrap` holds an `/S`, the two declared as one group; `/A` and `/Z` are the same pair declared apart, `/A` before the family that holds it and `/Z` after; `/Box`'s parameter is a `/Tag`, whose `boxed` holds a `/Box`. `/Is`, indexed by `/Two`, which names nothing of it, is the control.
const INDEXED_BY_WHAT_HOLDS_IT: &str = r#"
#{rec = /W}
induct /W: pub Prop
| base()
| wrap(x: #{node = InductType} /W(), s: #{node = InductType} /S()(x))
end
#{rec = /W}
induct /S: (w: #{node = InductType} /W()) -> pub Prop
| mk(v: #{node = InductType} /W()): (v)
end
induct /A: (v: #{node = InductType} /V()) -> pub Prop
| mk(): (#{node = Variant} /V/base())
end
induct /V: pub Prop
| base()
| wrap(x: #{node = InductType} /V(), s: #{node = InductType} /A()(x))
end
induct /U: pub Prop
| base()
| wrap(x: #{node = InductType} /U(), s: #{node = InductType} /Z()(x))
end
induct /Z: (u: #{node = InductType} /U()) -> pub Prop
| mk(): (#{node = Variant} /U/base())
end
struct /Box(t: #{node = InductType} /Tag()): pub Type { n: #NatType }
induct /Tag: pub Type
| none()
| boxed(b: #{node = StructType} /Box(#{node = Variant} /Tag/none()))
end
induct /Two: pub Prop
| a()
| b()
end
induct /Is(c: #{node = InductType} /Two()): (x: #{node = InductType} /Two()) -> pub Type
| yes(): (c)
end
/sys/Bool/True/qed()
"#;

// Positivity walks no index binder type, which is sound only because a former's domains name nothing that holds the declaration: a family indexed by a family that holds it is induction-induction, which no decision admits. Each is refused under the declaration whose former names the other, declared in one group or apart, before or after the family that holds it, and a record's parameter alike, where positivity, which reads a family not yet judged at `Mixed`, refuses only the order that walks the holder first. `curios`'s `tests::rules::positivity_index` puts the grouped shape to the elaborator under this name.
#[test]
fn a_family_is_indexed_by_nothing_that_holds_it() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${INDEXED_BY_WHAT_HOLDS_IT}",
        PROPOSITIONS,
        INDEXED_BY_WHAT_HOLDS_IT
    ));

    for (declaration, holder) in [("S", "W"), ("A", "V"), ("Z", "U"), ("Box", "Tag")] {
        assert!(
            verdicts
                .iter()
                .any(|verdict| verdict.name == Some(global(declaration))
                    && verdict.error
                        == Error::IndexedByItsGroup {
                            member: global(holder)
                        }),
            "{declaration}: {verdicts:?}"
        );
    }
    for control in ["Two", "Is"] {
        assert!(
            verdicts
                .iter()
                .all(|verdict| verdict.name != Some(global(control))),
            "{control}: {verdicts:?}"
        );
    }
}

/// A former whose index is told by an arm no reduction takes, which no rule types: `/Part`'s dead arm reads a field of `/Whole`, which holds a `/Part`, and `/Piece`'s matches at `/Sum`, whose case holds a `/Piece`, each the one node of the arm that names the holder. `/Named`'s names the former of its own, `/Holder`, and `/Plain`'s names nothing of `/Beside`, which is the control.
const INDEXED_IN_A_DEAD_ARM: &str = r#"
#{rec = /Whole}
struct /Whole: pub Type { n: #NatType, t: #{node = StructType} /Part(0, 0) }
#{rec = /Whole}
struct /Part(
    k: #NatType,
    i: #{goal = Type} match true | false => #{field = Struct(/Whole, 0)} k.0 | true => #NatType end
): pub Type { z: #NatType }
#{rec = /Sum}
induct /Sum: pub Type
| s(t: #{node = InductType} /Piece()(0, 0))
end
#{rec = /Sum}
induct /Piece: (
    k: #NatType,
    i: #{goal = Type} match true | false => #{goal = Type, cases = {family = /Sum}} match k end | true => #NatType end
) -> pub Type
| mk(): (0, 0)
end
#{rec = /Holder}
struct /Holder: pub Type { n: #NatType, t: #{node = StructType} /Named(0, 0) }
#{rec = /Holder}
struct /Named(
    k: #NatType,
    i: #{goal = Type} match true | false => #{node = StructType} /Holder() | true => #NatType end
): pub Type { z: #NatType }
#{rec = /Beside}
struct /Beside: pub Type { n: #NatType, t: #{node = StructType} /Plain(0, 0) }
#{rec = /Beside}
struct /Plain(
    k: #NatType,
    i: #{goal = Type} match true | false => #NatType | true => #NatType end
): pub Type { z: #NatType }
/sys/Bool/True/qed()
"#;

/// What holds a former may be named by a field read or by a match and by nothing else, as in an arm no reduction takes, and is found there as it is by its former: which declarations a term reaches is one answer, whatever asks it.
#[test]
fn a_former_is_indexed_by_nothing_that_holds_it_in_a_dead_arm_either() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${INDEXED_IN_A_DEAD_ARM}",
        PROPOSITIONS,
        INDEXED_IN_A_DEAD_ARM
    ));

    for (declaration, holder) in [("Part", "Whole"), ("Piece", "Sum"), ("Named", "Holder")] {
        assert!(
            verdicts
                .iter()
                .any(|verdict| verdict.name == Some(global(declaration))
                    && verdict.error
                        == Error::IndexedByItsGroup {
                            member: global(holder)
                        }),
            "{declaration}: {verdicts:?}"
        );
    }
    for control in ["Beside", "Plain"] {
        assert!(
            verdicts
                .iter()
                .all(|verdict| verdict.name != Some(global(control))),
            "{control}: {verdicts:?}"
        );
    }
}

/// `/S` holds itself through its own field, `/Tup` through a component of a tuple, `/U` through the field `/Pair` holds its parameter at, `/Grow` through its own declaration at an argument its field grows, and `/Stuck` through an arm of the `match` its field's type is stuck on; `/T`, `/V` and `/Shrink` hold themselves through the family `/Opt` at the same places.
const HOLDING_ITSELF: &str = r#"
induct /Opt(A: Type): pub Type
| none()
| some(a: A)
end
struct /Pair(A: Type): pub Type { first: A, second: A }
struct /S: pub Type { next: #{node = StructType} /S() }
struct /Tup: pub Type { next: {#NatType, #{node = StructType} /Tup()} }
struct /U: pub Type { pair: #{node = StructType} /Pair(#{node = StructType} /U()) }
struct /Grow(A: Type): pub Type { next: #{node = StructType} /Grow({A, A}) }
struct /Stuck(b: #BoolType): pub Type {
    next:
        #{goal = Type}
        match b
        | false => {}
        | true => #{node = StructType} /Stuck(b)
        end,
}
struct /T: pub Type { next: #{node = InductType} /Opt(#{node = StructType} /T()) }
struct /V: pub Type { pair: #{node = StructType} /Pair(#{node = InductType} /Opt(#{node = StructType} /V())) }
struct /Shrink(A: Type): pub Type { next: #{node = InductType} /Opt(#{node = StructType} /Shrink({A, A})) }
/sys/Bool/True/qed()
"#;

// A record that holds itself through its fields alone has no finite value, and the size order reads a field strictly below its record, so it is refused where it is declared, whichever way the path back is spelled; a family between ends the path, and the records holding themselves through one stand. `curios`'s `tests::rules::totality_projection` puts the same records to the elaborator under this name.
#[test]
fn a_record_holding_itself_through_fields_alone_is_refused() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${HOLDING_ITSELF}",
        PROPOSITIONS,
        HOLDING_ITSELF
    ));

    // The closing term is put to `False` and refused as any proof of it is; what the declarations are refused with is the question.
    let refused = verdicts
        .iter()
        .filter(|verdict| verdict.name.is_some())
        .map(|verdict| match verdict {
            Refusal {
                name: Some(name),
                error: Error::HoldsItself { .. },
            } => Some(*name),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(
        refused,
        ["S", "Tup", "U", "Grow", "Stuck"].map(|name| Some(global(name))),
        "{verdicts:?}"
    );
}

/// `/Stream` holds itself through a function's result, and `/L` through the result `/Lazy` holds its parameter at; `/Ends` holds itself through the family `/Opt` beneath a result, and `/Acc`, a proposition, through a result, which no eta is asked at.
const HOLDING_ITSELF_THROUGH_A_RESULT: &str = r#"
induct /Opt(A: Type): pub Type
| none()
| some(a: A)
end
struct /Lazy(A: Type): pub Type { get: (n: #NatType) -> A }
struct /Stream: pub Type { head: #NatType, tail: (n: #NatType) -> #{node = StructType} /Stream() }
struct /L: pub Type { lazy: #{node = StructType} /Lazy(#{node = StructType} /L()) }
struct /Ends: pub Type { head: #NatType, tail: (n: #NatType) -> #{node = InductType} /Opt(#{node = StructType} /Ends()) }
struct /Acc(n: #NatType): pub Prop { step: (m: #NatType) -> #{node = StructType} /Acc(m) }
/sys/Bool/True/qed()
"#;

// A record at `Type` that holds itself through a function's result has values that end, and eta by the goal's type, which applies a function and projects a record, would pose a goal at two of its neutrals again without end, so it is refused where it is declared, through its own result and through the one another structure holds its parameter at; a family beneath the result ends the path, and a proposition, compared unread, stands. `curios`'s `tests::rules::eta` puts the same records to the elaborator under this name.
#[test]
fn a_record_holding_itself_through_a_functions_result_is_refused() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${HOLDING_ITSELF_THROUGH_A_RESULT}",
        PROPOSITIONS,
        HOLDING_ITSELF_THROUGH_A_RESULT
    ));

    // The closing term is put to `False` and refused as any proof of it is; what the declarations are refused with is the question.
    let refused = verdicts
        .iter()
        .filter(|verdict| verdict.name.is_some())
        .map(|verdict| match verdict {
            Refusal {
                name: Some(name),
                error: Error::HoldsItself { .. },
            } => Some(*name),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(
        refused,
        ["Stream", "L"].map(|name| Some(global(name))),
        "{verdicts:?}"
    );
}

/// `D(r : Opt(Type)) | c(f : match r | none() => {} | some(X) => (X) -> Void end)` beside `G | g(D(some(G)))`: the head of a stuck `match` carries a type into the arm that puts it left of an arrow.
const A_HEAD_CARRYING_A_TYPE: &str = r#"
induct /Void: pub Type
end

induct /Opt(A: #{level = 1} Type): pub #{level = 1} Type
| none()
| some(x: A)
end

induct /D(r: #{node = InductType} /Opt(Type)): pub Type
| c(
    f:
        #{goal = Type, cases = {family = /Opt}}
        match r
        | none() => {}
        | some(X) => (x: X) -> #{node = InductType} /Void()
        end
)
end

induct /G: pub Type
| g(d: #{node = InductType} /D(#{node = Variant} /Opt/some(@Type, #{node = InductType} /G())))
end

/sys/Bool/False
"#;

// The arm reads the binder its head supplies, so the head is read at `Mixed` and `/G`, holding a `/D` whose head holds `/G`, reaches itself both ways. `curios`'s `tests::rules::positivity_computed_type` puts the same declarations to the elaborator under this name. Rename both or neither.
#[test]
fn a_head_carrying_a_type_into_an_arm_is_read_at_mixed() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_HEAD_CARRYING_A_TYPE}",
        PROPOSITIONS,
        A_HEAD_CARRYING_A_TYPE
    ));

    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("G"))
                && matches!(verdict.error, Error::NotPositive { .. })),
        "{verdicts:?}"
    );
}

/// `/size` takes a `/T` apart and is placed before it, and `/T`'s `node` holds a `/Zero` indexed by `/size(u)`: a datum computed by taking apart a value of the family that holds it.
const A_DATUM_TAKING_ITS_FAMILY_APART: &str = r#"
#{rec = /size}
def /size : (t: #{node = InductType} /T()) -> #NatType =
    (t: #{node = InductType} /T()) =>
        #{goal = #NatType, cases = {family = /T}}
        match t
        | leaf() => 0
        | node(u, ok) => /size(u)
        end;
induct /Zero: (n: #NatType) -> pub Type
| here(): (0)
end
induct /T: pub Type
| leaf()
| node(u: #{node = InductType} /T(), ok: #{node = InductType} /Zero()(/size(u)))
end
/sys/Bool/True/qed()
"#;

/// As [`A_DATUM_TAKING_ITS_FAMILY_APART`], the datum a length: `/kept` answers the list a `/T` holds, and `/T`'s `node` holds a `/Zero` indexed by how long that list is.
const A_LENGTH_TAKING_ITS_FAMILY_APART: &str = r#"
def /kept: (t: #{node = InductType} /T()) -> #ListType(#{node = InductType} /T()) =
    (t: #{node = InductType} /T()) =>
        #{goal = #ListType(#{node = InductType} /T()), cases = {family = /T}}
        match t
        | leaf() => #List(#{node = InductType} /T(), [])
        | node(us, u, ok) => us
        end;
induct /Zero: (n: #NatType) -> pub Type
| here(): (0)
end
induct /T: pub Type
| leaf()
| node(
    us: #ListType(#{node = InductType} /T()),
    u: #{node = InductType} /T(),
    ok: #{node = InductType} /Zero()(#ListLen(#{node = InductType} /T(), /kept(u))))
end
/sys/Bool/True/qed()
"#;

// An index at `Nat` is a datum, which no type parameter of the family reaches, but a declaration it names may take a value of the family apart, and to do so names the family: stored ahead of it, the declaration finds no entry, and the family reads its own item back through it, refused before the walk. A length whose list is made so is refused there too, and the walk would refuse it as well, reading the list, whose `match` names the family in its goal.
#[test]
fn a_datum_taking_its_family_apart_reaches_the_family() {
    for (declared, through) in [
        (A_DATUM_TAKING_ITS_FAMILY_APART, "size"),
        (A_LENGTH_TAKING_ITS_FAMILY_APART, "kept"),
    ] {
        let verdicts = core_text_refusals(&fill!(
            "${PROPOSITIONS}\n${declared}",
            PROPOSITIONS,
            declared
        ));

        assert!(
            refuses(&verdicts, Some(through), |error| *error
                == Error::Undeclared(global("T"))),
            "{verdicts:?}"
        );
        assert!(
            refuses(&verdicts, Some("T"), |error| *error
                == Error::ReadsItsGroup {
                    through: global(through)
                }),
            "{verdicts:?}"
        );
    }
}

/// `/R(X, k)` is `X` at zero and `(/R(X, k')) -> Void` past it, and `/S(X)` holds an `/Opt(/R(X, n))` beside `/G`, which holds an `/S` of itself: a recursion handed the declaration's parameter, met first as `/Opt`'s argument, so it is unfolded once before its call is met again under itself.
const A_RECURSION_HANDED_THE_PARAMETER: &str = r#"
induct /Void: pub Type
end

induct /Opt(A: Type): pub Type
| none()
| some(x: A)
end

#{rec = /R}
def /R: (X: Type, k: #NatType) -> Type =
    (X: Type, k2: #NatType) =>
        #{goal = Type}
        match k2
        | 0 => X
        | x0 + 1 => (x: /R(X, x0)) -> #{node = InductType} /Void()
        end;
struct /S(X: Type): pub Type {
    n: #NatType,
    f:
        #{node = InductType} /Opt(/R(X, n)),
}

induct /G: pub Type
| g(s: #{node = StructType} /S(#{node = InductType} /G()))
end

/sys/Bool/False
"#;

// What the group's body names other than through its own parameters is read through its summary too: `X`, closed over, stands strictly in the first arm and left of an arrow one unfolding down, so `/S` is mixed in it and `/G` is refused. `curios`'s `tests::rules::positivity_recursion` puts the same declarations to the elaborator under this name. Rename both or neither.
#[test]
fn a_recursion_handed_the_declarations_parameter_is_read_by_its_unfolding() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_RECURSION_HANDED_THE_PARAMETER}",
        PROPOSITIONS,
        A_RECURSION_HANDED_THE_PARAMETER
    ));

    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("G"))
                && matches!(verdict.error, Error::NotPositive { .. })),
        "{verdicts:?}"
    );
}

/// `/D(n)` is `{}` at zero and `(x: /B) -> /D(k)` past it, a recursive definition placed before both families; `/A` holds a `/D(n)` and `/B` holds an `/A`. Each unfolding of `/D` puts `/B` left of an arrow, so `/A` reaches `/B` negatively, and the two, declared apart, reach each other through a definition neither declares.
const A_DEFINITION_BEFORE_BOTH: &str = r#"
#{rec = /D}
def /D : (n: #NatType) -> Type =
    (n: #NatType) =>
        #{goal = Type}
        match n
        | 0 => {}
        | k + 1 => (x: #{node = InductType} /B()) -> /D(k)
        end;
induct /A: pub Type
| a(n: #NatType, f: /D(n))
end
induct /B: pub Type
| b(x: #{node = InductType} /A())
end
/sys/Bool/True/qed()
"#;

// The definition names `/B` ahead of the item that declares it, and finds no entry for it.
#[test]
fn a_recursive_definition_before_two_families_finds_no_entry() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_DEFINITION_BEFORE_BOTH}",
        PROPOSITIONS,
        A_DEFINITION_BEFORE_BOTH
    ));

    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("D"))
                && verdict.error == Error::Undeclared(global("B"))),
        "{verdicts:?}"
    );
}

/// `G(x: F(0), A: Type) -> Type = match x | c() => A end` beside a `/loop` at `F(0)` that does not descend, and `/B` holding a function from `G(loop(()), held)`: a family behind an application a folded loop leaves stuck.
fn a_family_behind_a_stuck_loop(held: &str) -> String {
    fill!(
        r#"
induct /F: (n: #NatType) -> Type
| c(): (0)
end

def /G: (x: #{node = InductType} /F()(0), A: Type) -> Type =
    (x: #{node = InductType} /F()(0), A: Type) =>
        #{goal = Type, cases = {family = /F}} match x | c() => A end;

#{rec = /loop, inhabitant = () => (u: {}) => /F/c()}
def /loop: (u: {}) -> #{node = InductType} /F()(0) =
    (u: {}) => /loop(u);

induct /B: Type
| mk(f: (h: /G(/loop(()), ${held})) -> #{node = InductType} /sys/Bool/False())
end

/sys/Bool/True/qed()
"#,
        held
    )
}

// A type naming a loop is no fault once the loop is withheld, so what keeps a family from holding itself negatively behind one is positivity alone: `/loop` unfolds to nothing, so `/G(/loop(()), /B())` unfolds to a match stuck on it, and positivity reads a stuck match as every arm it could reduce to, so `/B`, which the arm puts left of the arrow, is refused. The control hands `/G` a type that is not `/B`. `curios`'s `tests::rules::totality_partiality` puts the same declarations to the elaborator under this name. Rename both or neither.
#[test]
fn a_family_behind_a_stuck_loop_is_held_to_positivity() {
    let refusals = |held: &str| {
        let module = a_family_behind_a_stuck_loop(held);
        core_text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module))
    };

    // The closing term proves `True` and not `False`, so it is all the control has refused.
    let control = refusals("#NatType");
    assert!(
        control.iter().all(|verdict| verdict.name.is_none()),
        "{control:?}"
    );

    let verdicts = refusals("#{node = InductType} /B()");
    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("B"))
                && matches!(verdict.error, Error::NotPositive { .. })),
        "{verdicts:?}"
    );
}

/// `/Mix` holds a type in `ty` and an `/Other` in `hold`, and `/Other` holds a `/Mix`, so a value of either holds a type. `/G` takes one of each, written as `parameters` orders them, and holds a function out of the type its `/Other` holds; `/W` puts its `T` inside the `/Other` it hands `/G`, as `arguments` orders the two, and nowhere else; `/Bad` holds a `/W` of itself.
fn a_group_one_family_of_which_holds_a_type(parameters: &str, arguments: &str) -> String {
    fill!(
        r#"
induct /E: pub Type
end

#{rec = /Mix}
induct /Mix(T: Type): pub #{level = 1} Type
| base(x: T)
| hold(o: #{node = InductType} /Other(T))
| ty(t: Type)
end
#{rec = /Mix}
induct /Other(U: Type): pub #{level = 1} Type
| wrap(m: #{node = InductType} /Mix(U))
end

def /Ex: (d: #{node = InductType} /Other(#NatType)) -> Type =
    (d2: #{node = InductType} /Other(#NatType)) =>
        #{goal = Type, cases = {family = /Other}}
        match d2
        | wrap(m) =>
            #{goal = Type, cases = {family = /Mix}}
            match m
            | base(x) => {}
            | hold(o) => {}
            | ty(t) => t
            end
        end;

induct /G(${parameters}): pub Type
| mk(f: (x: /Ex(d)) -> #{node = InductType} /E())
end

induct /W(T: Type): pub Type
| mk(g: #{node = InductType} /G(${arguments}))
end

induct /Bad: pub Type
| c(w: #{node = InductType} /W(#{node = InductType} /Bad()))
end

/sys/Bool/True/qed()
"#,
        parameters,
        arguments
    )
}

// A family classified while another of its group is answers on what that one is taken to need, every parameter, and the answer does not outlive the assumption: `/Mix` holds a type, so `/Other`, holding a `/Mix`, is no datum whichever of the two `/G`'s parameters put first, `/W`'s `T` inside a value of it is read where it stands, and `/Bad` reaches itself left of `/G`'s arrow.
#[test]
fn a_family_classified_while_another_of_its_group_is_holds_what_that_one_holds() {
    let mix = "#{node = InductType} /Mix(#NatType)";
    let other = "#{node = InductType} /Other(#NatType)";
    let a_mix = "#{node = Variant} /Mix/base(@#NatType, 0)";
    let an_other =
        "#{node = Variant} /Other/wrap(@#NatType, #{node = Variant} /Mix/ty(@#NatType, T))";

    for (parameters, arguments) in [
        (
            format!("a: {mix}, d: {other}"),
            format!("{a_mix}, {an_other}"),
        ),
        (
            format!("d: {other}, a: {mix}"),
            format!("{an_other}, {a_mix}"),
        ),
    ] {
        let module = a_group_one_family_of_which_holds_a_type(&parameters, &arguments);
        let verdicts =
            core_text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module));

        assert!(
            verdicts
                .iter()
                .any(|verdict| verdict.name == Some(global("Bad"))
                    && matches!(verdict.error, Error::NotPositive { .. })),
            "with `/G({parameters})`: {verdicts:?}"
        );
    }
}

/// `/G` takes a value of two families of `group`, written as `parameters` orders them, and holds a function out of a family indexed by its `d`, a `datum`; `/W` hands `/G` the one its parameter `h` makes of `T`, as `arguments` orders the two; `/Good` holds a `/W` of itself, whose `h` makes `held` of anything.
fn a_datum_made_of_a_parameter(
    group: &str,
    [datum, held]: [&str; 2],
    parameters: &str,
    arguments: &str,
) -> String {
    fill!(
        r#"
${group}

induct /Ix: (d: ${datum}) -> pub Type
| at(): (${held})
end

induct /G(${parameters}): pub Type
| mk(f: (x: #{node = InductType} /Ix()(d)) -> #NatType)
end

induct /W(T: Type, h: (X: Type) -> ${datum}): pub Type
| mk(g: #{node = InductType} /G(${arguments}))
end

induct /Good: pub Type
| c(
    w: #{node = InductType} /W(
        #{node = InductType} /Good(),
        (X: Type) => ${held}))
end

/sys/Bool/True/qed()
"#,
        group,
        datum,
        held,
        parameters,
        arguments
    )
}

// A family's answer does not turn on which of its group is classified first, so `d` is a datum whichever of the two `/G`'s parameters put first, `/W`'s `T` inside the one `h` makes of it is read past, and `/Good` is admitted. `/Rose` and `/Forest` hold each other and no type. `/A` and `/B` hold each other too, and hold a `T` alone: `/B` meets `/A` at `#NatType` in place of `U`, so neither needs `U`, and `d` is an `/A` whose `U` is a universe.
#[test]
fn a_datum_is_one_whichever_family_of_its_group_is_classified_first() {
    let trees = r#"
#{rec = /Rose}
induct /Rose(T: Type): pub Type
| node(x: T, kids: #{node = InductType} /Forest(T))
end
#{rec = /Rose}
induct /Forest(U: Type): pub Type
| nil()
| cons(r: #{node = InductType} /Rose(U), rest: #{node = InductType} /Forest(U))
end
"#;
    let unneeded = r#"
#{rec = /A}
induct /A(T: Type, U: #{level = 1} Type): pub #{level = 1} Type
| a(x: #{node = InductType} /B(T, U))
| z()
end
#{rec = /A}
induct /B(T: Type, U: #{level = 1} Type): pub #{level = 1} Type
| b(x: T)
| c(y: #{node = InductType} /A(T, #NatType))
| e()
end
"#;

    for (group, datum, held, [beside, a_beside]) in [
        (
            trees,
            "#{node = InductType} /Forest(#NatType)",
            "#{node = Variant} /Forest/nil(@#NatType)",
            [
                "#{node = InductType} /Rose(#NatType)",
                "#{node = Variant} /Rose/node(@#NatType, 0, #{node = Variant} /Forest/nil(@#NatType))",
            ],
        ),
        (
            unneeded,
            "#{node = InductType} /A(#NatType, Type)",
            "#{node = Variant} /A/z(@#NatType, @Type)",
            [
                "#{node = InductType} /B(#NatType, #NatType)",
                "#{node = Variant} /B/e(@#NatType, @#NatType)",
            ],
        ),
    ] {
        for (parameters, arguments) in [
            (
                format!("a: {beside}, d: {datum}"),
                format!("{a_beside}, h(T)"),
            ),
            (
                format!("d: {datum}, a: {beside}"),
                format!("h(T), {a_beside}"),
            ),
        ] {
            let module = a_datum_made_of_a_parameter(group, [datum, held], &parameters, &arguments);
            let verdicts =
                core_text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module));

            // The closing term proves `True` and not `False`, so it is all that is refused.
            assert!(
                verdicts.iter().all(|verdict| verdict.name.is_none()),
                "with `/G({parameters})`: {verdicts:?}"
            );
        }
    }
}

/// `/D(X, Y, h)` holds a function out of what definitional K reads off the instance its match on the proof `h` states, `TEq(X, Y)`, its arm `${arm}`, beside `/G` holding a `/D(G, G, pf)` whose proof, published before `/G`, unfolds to nothing: closed with Curry's paradox through `/G`, which types once `/G` is admitted.
fn a_type_a_stated_instance_supplies(arm: &str) -> String {
    fill!(
        r#"
induct /Void: pub Type
end

induct /TEq: (a: Type, b: Type) -> pub #{level = 1} Prop
| trefl(@c: Type): (c, c)
end

induct /D(X: Type, Y: Type, h: #{node = InductType} /TEq()(X, Y)): pub Type
| c(
    f:
        #{goal = Type, cases = {family = /TEq, stated = #{node = InductType} /TEq()(X, Y)}}
        match h
        | trefl(@C) => ${arm}
        end
)
end

def /pf: #{node = InductType} /TEq()(#{node = InductType} /G(), #{node = InductType} /G()) =
    /TEq/trefl(@#{node = InductType} /G());

induct /G: pub Type
| g(d: #{node = InductType} /D(#{node = InductType} /G(), #{node = InductType} /G(), /pf))
end

(let sa: (x: #{node = InductType} /G()) -> #{node = InductType} /Void() =
    (x2: #{node = InductType} /G()) =>
        #{goal = #{node = InductType} /Void(), cases = {family = /G}}
        match x2
        | g(d) => #{goal = #{node = InductType} /Void(), cases = {family = /D}} match d | c(f) => f(x2) end
        end;
    #{goal = /sys/Bool/False, cases = {family = /Void}}
    match sa(
        #{node = Variant}
        /G/g(
            #{node = Variant}
            /D/c(@#{node = InductType} /G(), @#{node = InductType} /G(), @/pf, sa)))
    end)
"#,
        arm
    )
}

// Definitional K reads the arm's binder off the instance the match states, so the instance supplies it as a head does: read at `Mixed` where an arm reads what it supplies, `/D` is mixed in `X` and `Y`, and `/G`, holding a `/D` at itself whose proof names nothing of it, is refused, the closing term refused for nothing of its own, and `/pf`, naming `/G` ahead of it, finds no entry for it. Read as an annotation, the instance would leave `X` and `Y` unused, and at `pf` the match, closed, is its arm at `G`. The control's arm reads nothing the instance supplies, so the instance only selects it and `/G` stands, the closing term refused as a term that does not type.
#[test]
fn a_type_a_stated_instance_supplies_to_an_arm_is_read_at_mixed() {
    let refusals = |arm: &str| {
        let module = a_type_a_stated_instance_supplies(arm);
        core_text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module))
    };

    let control = refusals("(x: #{node = InductType} /Void()) -> #{node = InductType} /Void()");
    assert!(
        control
            .iter()
            .all(|verdict| verdict.name != Some(global("G"))),
        "{control:?}"
    );

    let verdicts = refusals("(x: C) -> #{node = InductType} /Void()");
    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("pf"))
                && verdict.error == Error::Undeclared(global("G"))),
        "{verdicts:?}"
    );
    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("G"))
                && matches!(verdict.error, Error::NotPositive { .. })),
        "{verdicts:?}"
    );
}

/// `/D(X, w)` holds a function out of the type its match on `w` reads off `w`'s payload, a binder the scrutinee's index pins to `X`, beside `/G` holding a `/D(G, mk(@G))`: closed with Curry's paradox through `/G`, which types once `/G` is admitted.
const A_BINDER_PINNED_TO_A_PARAMETER: &str = r#"
induct /Void: pub Type
end

induct /W3: (a: Type) -> pub #{level = 1} Type
| mk(@c: Type): (c)
end

induct /D(X: Type, w: #{node = InductType} /W3()(X)): pub Type
| c(
    f:
        #{goal = Type, cases = {family = /W3}}
        match w
        | mk(@C) => (x: C) -> #{node = InductType} /Void()
        end
)
end

induct /G: pub Type
| g(
    d:
        #{node = InductType}
        /D(#{node = InductType} /G(), /W3/mk(@#{node = InductType} /G()))
)
end

(let sa: (x: #{node = InductType} /G()) -> #{node = InductType} /Void() =
    (x2: #{node = InductType} /G()) =>
        #{goal = #{node = InductType} /Void(), cases = {family = /G}}
        match x2
        | g(d) => #{goal = #{node = InductType} /Void(), cases = {family = /D}} match d | c(f) => f(x2) end
        end;
    #{goal = /sys/Bool/False, cases = {family = /Void}}
    match sa(
        #{node = Variant}
        /G/g(
            #{node = Variant}
            /D/c(@#{node = InductType} /G(), @/W3/mk(@#{node = InductType} /G()), sa)))
    end)
"#;

// The arm reads its binder, which index inversion solves to `/D`'s parameter `X`, a parameter the walk reads nowhere: what supplies the binder is the head, read at `Mixed`, so `/G`, whose `mk(@G)` the head is handed, reaches itself at `Mixed` and is refused, and the closing term, which types once it is admitted, is refused for nothing of its own. Read as an annotation, as a head no arm reads is, `/G` is admitted.
#[test]
fn a_binder_index_inversion_solves_to_a_parameter_is_read_through_its_head() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_BINDER_PINNED_TO_A_PARAMETER}",
        PROPOSITIONS,
        A_BINDER_PINNED_TO_A_PARAMETER
    ));

    assert!(
        matches!(
            &verdicts[..],
            [Refusal { name: Some(name), error: Error::NotPositive { .. } }] if *name == global("G")
        ),
        "{verdicts:?}"
    );
}

/// `/D(X, l)` holds a function out of the head element of a list match stuck on `l ++ [X]`, a list of types, the match stating its element type `Nat`, beside `/G` holding a `/D(G, [])`.
const A_LIST_MATCH_MISSTATING_ITS_ELEMENT: &str = r#"
induct /Void: pub Type
end

induct /D(X: Type, l: #ListType(Type)): pub Type
| c(
    f:
        #{goal = Type, cases = {carrier = {elem = #NatType}}}
        match #ListConcat(Type, [l, #List(Type, [X])])
        | [] => {}
        | [h, ..t] => (x: h) -> #{node = InductType} /Void()
        end
)
end

induct /G: pub Type
| g(d: #{node = InductType} /D(#{node = InductType} /G(), #List(Type, [])))
end

/sys/Bool/True/qed()
"#;

// Positivity reads a list match's head as a datum where the element type the match states is data, so the element `X` the arm puts left of an arrow is passed over there, and `/G` reaches itself nowhere the walk reads: what holds the reading to the head is typing, which holds the stated element type to the head's, and refuses `/D`.
#[test]
fn a_list_matchs_stated_element_type_is_held_to_its_heads() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_LIST_MATCH_MISSTATING_ITS_ELEMENT}",
        PROPOSITIONS,
        A_LIST_MATCH_MISSTATING_ITS_ELEMENT
    ));

    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("D"))
                && matches!(verdict.error, Error::Mismatch { .. })),
        "{verdicts:?}"
    );
}

/// `/R(A, B, C, n)` is `A` at zero and `/R(B, C, moved, k)` past it, a top-level group placed before `/Bad`, which holds an `/R(Nat, Nat, /Bad, n)`: with `moved` the negation of `A`, `/Bad`, entering third, stands first two unfoldings down and left of an arrow five down.
fn a_rotating_recursion(moved: &str) -> String {
    fill!(
        r#"
induct /Void: pub Type
end

#{rec = /R}
def /R: (A: Type, B: Type, C: Type, n: #NatType) -> Type =
    (A: Type, B: Type, C: Type, n: #NatType) =>
        #{goal = Type}
        match n | 0 => A | k + 1 => /R(B, C, ${moved}, k) end;

induct /Bad: pub Type
| leaf()
| c(n: #NatType, f: /R(#NatType, #NatType, #{node = InductType} /Bad(), n))
end

/sys/Bool/True/qed()
"#,
        moved
    )
}

// The summary reads `/Bad` both ways only once its fixpoint has climbed past a second step, each parameter's polarity reaching the next through the call. The control hands `A` on unnegated, which holds `/Bad` strictly at every depth. `curios`'s `tests::rules::positivity_recursion` puts the same declarations to the elaborator under this name. Rename both or neither.
#[test]
fn a_recursion_rotating_its_parameters_reaches_the_family_negatively_several_unfoldings_down() {
    let refusals = |moved: &str| {
        let module = a_rotating_recursion(moved);
        core_text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module))
    };

    // The closing term proves `True` and not `False`, so it is all the control has refused.
    let control = refusals("A");
    assert!(
        control.iter().all(|verdict| verdict.name.is_none()),
        "{control:?}"
    );

    let verdicts = refusals("(x: A) -> #{node = InductType} /Void()");
    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("Bad"))
                && matches!(verdict.error, Error::NotPositive { .. })),
        "{verdicts:?}"
    );
}

/// `/Outer(X, n)` is `answered` at zero, and past it a call of `/Inner`, which answers `/Outer(X, m)` at its own zero, the two one recursion, and `/Good` holds an `/Outer` of itself.
fn a_recursion_leading_back(answered: &str) -> String {
    fill!(
        r#"
induct /Void: pub Type
end

#{rec = /Outer}
def /Outer: (X: Type, n: #NatType) -> Type =
    (X: Type, n: #NatType) =>
        #{goal = Type}
        match n
        | 0 => ${answered}
        | m + 1 => {#NatType, /Inner(X, m, m)}
        end;
#{rec = /Outer}
def /Inner: (X: Type, m: #NatType, k: #NatType) -> Type =
    (X: Type, m: #NatType, k2: #NatType) =>
        #{goal = Type}
        match k2 | 0 => /Outer(X, m) | j + 1 => {#NatType, /Inner(X, m, j)} end;

induct /Good: pub Type
| leaf()
| c(n: #NatType, f: /Outer(#{node = InductType} /Good(), n))
end

/sys/Bool/True/qed()
"#,
        answered
    )
}

// Each recursion leads back to the other, so the summary of the inner one is climbed inside the outer's and reads what the outer holds so far: `/Good` stands in a tuple at every depth, and left of an arrow where the outer recursion negates what it is handed. `curios`'s `tests::rules::positivity_recursion` puts the same declarations to the elaborator under this name. Rename both or neither.
#[test]
fn two_recursions_that_lead_back_to_each_other_are_read_by_the_two_unfoldings() {
    let refusals = |answered: &str| {
        let module = a_recursion_leading_back(answered);
        core_text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module))
    };

    // The closing term proves `True` and not `False`, so it is all the control has refused.
    let control = refusals("X");
    assert!(
        control.iter().all(|verdict| verdict.name.is_none()),
        "{control:?}"
    );

    let verdicts = refusals("(x: X) -> #{node = InductType} /Void()");
    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("Good"))
                && matches!(verdict.error, Error::NotPositive { .. })),
        "{verdicts:?}"
    );
}

/// What the certifier refuses of `declared` beside `/Sized(T, n)`, a list and the equation with `true` of the decision that it is `n` long, and `/Node(T)`, a list of `T` and a `/Sized` of as many numbers.
fn beside_a_sized_list(declared: &str) -> Vec<Refusal> {
    text_refusals(&fill!(
        r#"
induct /Eq(A: Type): (x: A, y: A) -> pub Prop
| refl(z: A): (z, z)
end

struct /Sized(T: Type, n: #NatType): pub Type {
    list: #ListType(T),
    counted: #{node = InductType} /Eq(#BoolType)(#NatEql(#ListLen(T, list), n), true),
}

struct /Node(T: Type): pub Type {
    kids: #ListType(T),
    weights: #{node = StructType} /Sized(#NatType, #ListLen(T, kids)),
}

${declared}
"#,
        declared
    ))
}

/// Whether `verdicts` refuse `family` for reaching itself through a path that is not strict.
fn not_positive(verdicts: &[Refusal], family: &str) -> bool {
    refuses(verdicts, Some(family), |error| {
        matches!(error, Error::NotPositive { .. })
    })
}

// `/Sized` states its count in an index, and an index is read both ways, but a length is one number whatever a map makes of the items, so the walk reads the list it is asked of and not what its items are, and `/Tree` counts its own children, at a type parameter of `/Node` or by itself. The rule is the length's alone: a fold names `/Tree` as its items' type. A list of functions from `/Tree` is refused where it is stored. `curios`'s `tests::rules::positivity_datum` puts the same declarations to the elaborator under this name. Rename both or neither.
#[test]
fn a_family_counts_its_own_children() {
    let tree = "#{node = InductType} /Tree()";
    let holding = |payload: &str| {
        beside_a_sized_list(&fill!(
            "induct /Tree: pub Type\n| node(${payload})\nend",
            payload
        ))
    };
    let counting = |item: &str, count: &str| {
        holding(&fill!(
            "kids: #ListType(${item}), weights: #{node = StructType} /Sized(#NatType, ${count})",
            item,
            count
        ))
    };

    assert_eq!(
        holding(&fill!("n: #{node = StructType} /Node(${tree})", tree)),
        Vec::new()
    );
    assert_eq!(
        counting(tree, &fill!("#ListLen(${tree}, kids)", tree)),
        Vec::new()
    );

    let folded = counting(
        tree,
        &fill!(
            "#ListFold(${tree}, #NatType, kids, 0, (kid: ${tree}, n: #NatType) => #NatAdd(n, 1))",
            tree
        ),
    );
    assert!(not_positive(&folded, "Tree"), "{folded:?}");

    let from_tree = fill!("(x: ${tree}) -> #NatType", tree);
    let stored = counting(
        &from_tree,
        &fill!("#ListLen(${from_tree}, kids)", from_tree),
    );
    assert!(not_positive(&stored, "Tree"), "{stored:?}");
}

// `/Rose` stands at the count of its own children, which says nothing of what they are, and is refused at any other number computed from them. `curios`'s `tests::rules::positivity_index` puts the same declaration to the elaborator under this name. Rename both or neither.
#[test]
fn a_family_is_indexed_by_how_many_children_it_has() {
    let item = "{m: #NatType, kid: #{node = InductType} /Rose()(m)}";
    let indexed = |count: &str| {
        text_refusals(&fill!(
            "induct /Rose: (n: #NatType) -> pub Type\n| node(kids: #ListType(${item})): (${count})\nend",
            item,
            count
        ))
    };

    assert_eq!(indexed(&fill!("#ListLen(${item}, kids)", item)), Vec::new());
    let folded = indexed(&fill!(
        "#ListFold(${item}, #NatType, kids, 0, (kid: ${item}, n: #NatType) => #NatAdd(n, 1))",
        item
    ));
    assert!(not_positive(&folded, "Rose"), "{folded:?}");
}

// The list a length is asked of is read whole: `/Keep` stores the list its length is read of, and is refused for storing functions from the family; `pick` could answer by the type it is handed, so a number it settles is no count of what the family holds. `curios`'s `tests::rules::positivity_datum` puts the same declarations to the elaborator under this name. Rename both or neither.
#[test]
fn the_list_a_length_is_asked_of_is_read_whole() {
    let kept = |item: &str, held: &str| {
        beside_a_sized_list(&fill!(
            r#"struct /Keep(T: Type): pub Type { fs: #ListType(${item}) }

induct /Bad: pub Type
| tip()
| c(
    k: #{node = StructType} /Keep(#{node = InductType} /Bad()),
    w: #{node = StructType} /Sized(#NatType, #ListLen(${held}, #{field = Struct(/Keep, 0)} k.0)))
end"#,
            item,
            held
        ))
    };
    let picked = |item: &str| {
        beside_a_sized_list(&fill!(
            r#"induct /Bad(pick: (T: Type) -> #ListType(T)): pub Type
| c(w: #{node = StructType} /Sized(#NatType, #ListLen(${item}, pick(${item}))))
end"#,
            item
        ))
    };

    assert_eq!(kept("T", "#{node = InductType} /Bad()"), Vec::new());
    let stored = kept(
        "(x: T) -> #NatType",
        "(x: #{node = InductType} /Bad()) -> #NatType",
    );
    assert!(not_positive(&stored, "Bad"), "{stored:?}");

    assert_eq!(picked("#NatType"), Vec::new());
    let settled = picked("#{node = InductType} /Bad(pick)");
    assert!(not_positive(&settled, "Bad"), "{settled:?}");
}

/// `/D(Z, n)` is `Z` at zero and `/D((x: /A) -> /Void, k)` past it, placed before `/A`, which holds a `/D(Nat, n)`: `/A` stands in no arm, only in the argument the recursive call is handed, which lands in the first arm one unfolding down, left of an arrow.
const A_DEFINITION_NAMING_ITS_FAMILY_IN_ITS_OWN_CALL: &str = r#"
induct /Void: pub Type
end

#{rec = /D}
def /D: (Z: Type, n: #NatType) -> Type =
    (Z: Type, n: #NatType) =>
        #{goal = Type}
        match n
        | 0 => Z
        | k + 1 =>
            /D(
                (x: #{node = InductType} /A()) -> #{node = InductType} /Void(),
                k
            )
        end;

induct /A: pub Type
| a(n: #NatType, f: /D(#NatType, n))
end

/sys/Bool/True/qed()
"#;

// The definition names `/A` ahead of the item that declares it, inside the argument its own call is handed, and finds no entry for it.
#[test]
fn a_definition_before_its_family_naming_it_in_its_own_recursive_calls_argument_finds_no_entry() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_DEFINITION_NAMING_ITS_FAMILY_IN_ITS_OWN_CALL}",
        PROPOSITIONS,
        A_DEFINITION_NAMING_ITS_FAMILY_IN_ITS_OWN_CALL
    ));

    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("D"))
                && verdict.error == Error::Undeclared(global("A"))),
        "{verdicts:?}"
    );
}

/// `/Outer(X, n)` hands its parameters to `/Inner`, a recursion that answers `X`, and `/Good` holds an `/Outer` of itself, which the recursion puts under tuples alone.
const A_DEFINITION_HANDING_ITS_PARAMETER_ON: &str = r#"
#{rec = /Inner}
def /Inner: (X: Type, k: #NatType) -> Type =
    (X: Type, k2: #NatType) =>
        #{goal = Type}
        match k2 | 0 => X | j + 1 => {#NatType, /Inner(X, j)} end;
def /Outer: (X: Type, n: #NatType) -> Type =
    (X: Type, n: #NatType) =>
        /Inner(X, n);

induct /Good: pub Type
| c(n: #NatType, f: /Outer(#{node = InductType} /Good(), n))
| z()
end

/sys/Bool/True/qed()
"#;

// A definition that hands its parameter to a recursion is read through that recursion's summary, and `/Good`, held strictly, stands: read at `Mixed`, as a form the walk cannot see through, it would be refused. `curios`'s `tests::rules::positivity_recursion` puts the same declarations to the elaborator under this name. Rename both or neither.
#[test]
fn a_definition_that_hands_its_parameter_to_a_recursion_is_read_through_it() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_DEFINITION_HANDING_ITS_PARAMETER_ON}",
        PROPOSITIONS,
        A_DEFINITION_HANDING_ITS_PARAMETER_ON
    ));

    // The closing term proves `True` and not `False`, so it is all that is refused.
    assert!(
        verdicts.iter().all(|verdict| verdict.name.is_none()),
        "{verdicts:?}"
    );
}

/// `Wit`, whose one case targets its parameter as its index, and `Dom`, whose case keeps a `Wit(${filled})(${index})` beside a function from the type `E` it stores.
const A_PARAMETER_A_CASE_TARGETS: &str = r#"
induct /Never: Type
end

#{universe_context = {parameter_count = 1}}
induct /Wit(A: #{level = u} Type): (#{level = u} Type) -> #{level = u} Prop
| wit(): (A)
end

#{universe_context = {parameter_count = 2, constraints = [u <= v, u + 1 <= v]}}
induct /Dom: #{level = v} Type
| abs(
    E: #{level = u} Type,
    e: #{node = InductType, universes = {levels = [v]}} /Wit(${filled})(${index}),
    f: (E) -> #{node = InductType} /Never())
end
"#;

// A parameter a case targets as an index is an index at every occurrence of the family, a match on a `Wit(D)(E)` holding `E` to be `D`: `Dom` filling it is `Dom` to the left of `abs`'s arrow under the name `E`, and is refused as `Dom` at the index itself is. A type that names no `Dom` there is admitted.
#[test]
fn what_fills_a_parameter_a_case_targets_is_read_as_an_index() {
    let dom = "#{node = InductType, universes = {levels = [u, v]}} /Dom()";
    for (filled, index, positive) in [
        ("#NatType", "E", true),
        (dom, "E", false),
        ("E", dom, false),
    ] {
        let verdicts = text_refusals(&fill!(A_PARAMETER_A_CASE_TARGETS, filled, index));

        match positive {
            true => assert!(verdicts.is_empty(), "`{filled}` at `{index}`: {verdicts:?}"),
            false => assert!(
                matches!(
                    &verdicts[..],
                    [Refusal { name: Some(name), error: Error::NotPositive { .. } }] if *name == global("Dom")
                ),
                "`{filled}` at `{index}`: {verdicts:?}"
            ),
        }
    }
}

/// `/Aimed`, whose one case targets the type of a function from `${from}`.
const A_TARGET_THAT_NAMES_A_TYPE: &str = r#"
induct /Never: Type
end

induct /Aimed: (t: Type) -> Type
| c(): ((${from}) -> #{node = InductType} /Never())
end
"#;

// A target that names the family it constructs is an equation the family stands inside, and is refused as an occurrence at an index is; a target that names another type is admitted.
#[test]
fn a_family_its_own_target_names_is_refused() {
    for (from, positive) in [
        ("#NatType", true),
        ("#{node = InductType} /Aimed()(#NatType)", false),
    ] {
        let verdicts = text_refusals(&fill!(A_TARGET_THAT_NAMES_A_TYPE, from));

        match positive {
            true => assert!(verdicts.is_empty(), "from `{from}`: {verdicts:?}"),
            false => assert!(
                matches!(
                    &verdicts[..],
                    [Refusal { name: Some(name), error: Error::NotPositive { .. } }] if *name == global("Aimed")
                ),
                "from `{from}`: {verdicts:?}"
            ),
        }
    }
}

/// `/Aimed`, whose one case targets the bare name of `/Held`, a member of its group whose case holds `${held}`.
const A_TARGET_THAT_NAMES_A_FAMILY_BARE: &str = r#"
induct /Never: pub Prop
end

#{rec = /Aimed}
induct /Aimed: (f: (t: Prop) -> Prop) -> pub Prop
| c(): (/Held)
end
#{rec = /Aimed}
induct /Held: (t: Prop) -> pub Prop
| held(held: ${held}): (${held})
end
"#;

// A family's bare name is the family at every index, so a target that is one names it: no surface program writes it, elaboration handing on a function that applies it.
#[test]
fn a_family_a_target_names_bare_is_an_occurrence() {
    let aimed = "#{node = InductType} /Aimed()((t: Prop) => t)";
    for (held, positive) in [("#{node = InductType} /Never()", true), (aimed, false)] {
        let verdicts = text_refusals(&fill!(A_TARGET_THAT_NAMES_A_FAMILY_BARE, held));
        assert_eq!(verdicts.is_empty(), positive, "`{held}`: {verdicts:?}");
    }
}

/// `/S`, whose field is a call of `/Wind` stuck on `/S`'s parameter and handed `/S` itself, where `/Wind` recurs down to `${answer}`.
const HELD_THROUGH_A_RECURSIVE_FUNCTION: &str = r#"
#{rec = /Wind, universe_context = {parameter_count = 1}}
def /Wind: (n: #NatType, X: #{level = u} Type) -> #{level = u} Type =
    (n: #NatType, X: #{level = u} Type) =>
        #{goal = #{level = u} Type}
        match n
        | 0 => ${answer}
        | k + 1 => (#{universes = {levels = [u]}} /Wind)(k, X)
        end;

#{universe_context = {parameter_count = 1}}
struct /S(n: #NatType): pub #{level = u} Type {
    next: (#{universes = {levels = [u]}} /Wind)(
        n,
        #{node = StructType, universes = {levels = [u]}} /S(n)),
}
"#;

// A recursive call reduction leaves folded answers what its body answers at some instance, so a record handed to one that answers its argument, bare or as a component of a tuple, holds itself there, and is refused as one that names itself in its field is. One that answers a family of its argument, or nothing of it, holds nothing.
#[test]
fn a_record_held_through_a_recursive_function_of_types_is_refused() {
    for (answer, holds) in [
        ("X", true),
        ("{X, #NatType}", true),
        ("#ListType(X)", false),
        ("#NatType", false),
    ] {
        let verdicts = text_refusals(&fill!(HELD_THROUGH_A_RECURSIVE_FUNCTION, answer));

        match holds {
            true => assert!(
                matches!(
                    &verdicts[..],
                    [Refusal { name: Some(name), error: Error::HoldsItself { .. } }] if *name == global("S")
                ),
                "`{answer}`: {verdicts:?}"
            ),
            false => assert!(verdicts.is_empty(), "`{answer}`: {verdicts:?}"),
        }
    }
}

/// `/S`, whose field is a call of `/Turn` stuck on `/S`'s parameter and handed a list of `/S` second and `/S` itself third, where `/Turn` answers its second argument at nought and hands `${passed}` on to its own call.
const HELD_THROUGH_A_MEMBERS_OWN_CALL: &str = r#"
#{rec = /Turn, universe_context = {parameter_count = 1}}
def /Turn: (n: #NatType, X: #{level = u} Type, Y: #{level = u} Type) -> #{level = u} Type =
    (n: #NatType, X: #{level = u} Type, Y: #{level = u} Type) =>
        #{goal = #{level = u} Type}
        match n
        | 0 => X
        | k + 1 => (#{universes = {levels = [u]}} /Turn)(k, ${passed})
        end;

#{universe_context = {parameter_count = 1}}
struct /S(n: #NatType): pub #{level = u} Type {
    next: (#{universes = {levels = [u]}} /Turn)(
        n,
        #ListType(#{node = StructType, universes = {levels = [u]}} /S(n)),
        #{node = StructType, universes = {levels = [u]}} /S(n)),
}
"#;

// What a member's body holds of a parameter is found over its unfolding, as a group's polarities are: `/Turn` answers its second argument at nought, and at one what its own call was handed second. Where that call exchanges the two, `/Turn(1, …)` answers its third argument, the record itself, which is refused; where it hands each on in its place the third is never answered, and the record holds nothing.
#[test]
fn a_record_held_through_a_members_own_call_is_refused() {
    for (passed, holds) in [("Y, X", true), ("X, Y", false)] {
        let verdicts = text_refusals(&fill!(HELD_THROUGH_A_MEMBERS_OWN_CALL, passed));

        match holds {
            true => assert!(
                matches!(
                    &verdicts[..],
                    [Refusal { name: Some(name), error: Error::HoldsItself { .. } }] if *name == global("S")
                ),
                "`{passed}`: {verdicts:?}"
            ),
            false => assert!(verdicts.is_empty(), "`{passed}`: {verdicts:?}"),
        }
    }
}

/// The family that ends a path through fields, and the declarations of `records` before a closing term.
fn records_beside_an_option(records: &str) -> String {
    fill!(
        r#"
induct /Opt(A: Type): pub Type
| none()
| some(a: A)
end
${records}
/sys/Bool/True/qed()
"#,
        records
    )
}

/// The records of `records` the certifier refuses as holding themselves, each other refusal of a declaration being a failure.
fn holding_themselves(records: &str) -> Vec<Global> {
    let module = records_beside_an_option(records);
    let verdicts = core_text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module));

    // The closing term is put to `False` and refused as any proof of it is; what the declarations are refused with is the question.
    verdicts
        .iter()
        .filter_map(|verdict| match (&verdict.name, &verdict.error) {
            (Some(name), Error::HoldsItself { .. }) => Some(*name),
            (Some(_), _) => panic!("{verdicts:?}"),
            (None, _) => None,
        })
        .collect()
}

/// `/S`'s field is a call of `/R`, handed `/S`'s parameter, which answers `${answered}` at nought, naming what it is handed or not, and `/T` hands `/S` itself there.
const HELD_THROUGH_A_PARAMETER: &str = r#"
#{rec = /R}
def /R: (X: Type, k: #NatType) -> Type =
    (X: Type, k2: #NatType) =>
        #{goal = Type} match k2 | 0 => ${answered} | j + 1 => {#NatType, /R(X, j)} end;
struct /S(X: Type, n: #NatType): pub Type { f: /R(X, n) }
struct /T: pub Type { s: #{node = StructType} /S(#{node = StructType} /T(), 3) }
"#;

// What a member's body holds is said of its own parameters, and a call holds what it hands one that is held: `/R` answers `X`, so `/S` holds its own first parameter and `/T` holds itself. Under a family, or nowhere, `X` is held by nothing. `curios`'s `tests::rules::eta` puts the same records to the elaborator under this name. Rename both or neither.
#[test]
fn a_record_holding_itself_through_a_parameter_a_recursion_hands_on_is_refused() {
    for (answered, refused) in [
        ("X", vec![global("T")]),
        ("#{node = InductType} /Opt(X)", vec![]),
        ("#NatType", vec![]),
    ] {
        assert_eq!(
            holding_themselves(&fill!(HELD_THROUGH_A_PARAMETER, answered)),
            refused,
            "{answered}"
        );
    }
}

/// `/${other}` and `/B`, one recursion, each holding a call of `/R`, which answers what it is handed at nought: `/B`, and in `/B` itself `${handed}`.
const HELD_THROUGH_ONE_RECURSION: &str = r#"
#{rec = /R}
def /R: (X: Type, k: #NatType) -> Type =
    (X: Type, k2: #NatType) => #{goal = Type} match k2 | 0 => X | j + 1 => /R(X, j) end;
#{rec = /${other}}
struct /${other}: pub Type {
    n: #NatType,
    f: /R(#{node = StructType} /B(), n),
}
#{rec = /${other}}
struct /B: pub Type {
    n: #NatType,
    back: #{node = InductType} /Opt(#{node = StructType} /${other}()),
    g: /R(${handed}, n),
}
"#;

// What a call reaches is said of it and not of the record it was first met in, so `/B` is refused under its own name whichever record of the two is walked first. `curios`'s `tests::rules::eta` puts the same records to the elaborator under this name. Rename both or neither.
#[test]
fn a_record_holding_itself_through_a_call_another_record_holds_is_refused() {
    for other in ["A", "Z"] {
        for (handed, refused) in [
            ("#{node = StructType} /B()", vec![global("B")]),
            (
                "#{node = InductType} /Opt(#{node = StructType} /B())",
                vec![],
            ),
        ] {
            assert_eq!(
                holding_themselves(&fill!(HELD_THROUGH_ONE_RECURSION, other, handed)),
                refused,
                "{other}: {handed}"
            );
        }
    }
}

// A record is held to what the member it calls reaches, and to nothing another member of the group does. `curios`'s `tests::rules::eta` puts the same records to the elaborator under this name. Rename both or neither.
#[test]
fn a_record_holding_one_member_of_a_recursion_is_read_by_that_member() {
    for (held, refused) in [("R1", vec![global("B")]), ("R2", vec![])] {
        assert_eq!(
            holding_themselves(&fill!(
                "${recursion}struct /B: pub Type { n: #NatType, g: /${held}(#{node = StructType} /B(), n) }",
                recursion = fill!(TWO_MEMBERS, answered = "{X, /R2(X, j)}"),
                held
            )),
            refused,
            "{held}"
        );
    }
}

/// `/R1(X, k)` and `/R2(X, k)`: `/R1` answers `${answered}` past nought, `X` what it is handed, and `/R2` answers `/R1` under a family alone.
const TWO_MEMBERS: &str = r#"
#{rec = /R1}
def /R1: (X: Type, k: #NatType) -> Type =
    (X: Type, k2: #NatType) =>
        #{goal = Type} match k2 | 0 => {} | j + 1 => ${answered} end;
#{rec = /R1}
def /R2: (X: Type, k3: #NatType) -> Type =
    (X: Type, k4: #NatType) =>
        #{goal = Type} match k4 | 0 => {} | j2 + 1 => #{node = InductType} /Opt(/R1(X, j2)) end;
"#;

/// `count` records of one recursion over a type parameter, each holding a call of `/${held}` handed every other record at the parameter.
fn holding_calls_that_name_each_other(count: usize, held: &str) -> String {
    (0..count)
        .map(|own| {
            let others = (0..count)
                .filter(|other| *other != own)
                .map(|other| fill!("#{node = StructType} /S${other}(X)", other))
                .collect::<Vec<_>>()
                .join(", ");
            fill!(
                "#{rec = /S0}\nstruct /S${own}(X: Type): pub Type {\n    n: #NatType,\n    g: /${held}({${others}}, n),\n}",
                own,
                held,
                others
            )
        })
        .collect::<Vec<_>>()
        .join("\n")
}

// Records that each lead to every other are read together, each climbed again only where what is known of another rose, and not once inside each climb of each other: twenty are judged, held to nothing where what they call names no record, and refused where it names them all. `curios`'s `tests::rules::eta` puts the same records to the elaborator under this name. Rename both or neither.
#[test]
fn records_that_each_name_every_other_are_judged_together() {
    let recursion = fill!(TWO_MEMBERS, answered = "{X, /R2(X, j)}");
    for (held, refused) in [("R2", vec![]), ("R1", vec![global("S0")])] {
        let records = holding_calls_that_name_each_other(20, held);
        assert_eq!(
            holding_themselves(&fill!("${recursion}${records}", recursion, records)),
            refused,
            "{held}"
        );
    }
}
