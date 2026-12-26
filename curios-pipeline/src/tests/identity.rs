//! A unit elaborates to one module however far its declarations' binder counters had run when they started: an order the elaborator puts atoms in, and a spelling it writes from that order, read an identity by its age and never by its value. And it elaborates to the module the certifier states, which a later walk knows its items by.

use {
    super::test_support::*,
    crate::{Judging, test_support::*},
    curios_core::{Item, ItemRun, Subterm},
    curios_module::UnitSource,
    curios_prelude::with_prelude,
    curios_unit::Predecessors,
};

/// How far above its lowering each declaration's binders are counted from in the second elaboration.
const RAISED: u64 = 1_000;

/// The magnitude of a product, case by case: each arm's `Eq/refl()` solves the equality's implicits through the products of the two binders, spelled in the order the fold puts their factors in. `/std`'s own declarations are held so by the bench's `std_identity_census`.
#[test]
fn a_solution_through_a_product_is_spelled_alike_from_any_floor() {
    let modules = mounted(
        "lib",
        "use /std/{Int, Eq}

pub let magnitude_of_product(a: Int, b: Int) -> Eq()(Int/abs(a * b), Int/abs(a) * Int/abs(b)) =>
    match Int/view(a)
    | nonneg(_) => match Int/view(b) | nonneg(_) => Eq/refl() | neg(_) => Eq/refl() end
    | neg(_) => match Int/view(b) | nonneg(_) => Eq/refl() | neg(_) => Eq/refl() end
    end;",
    );
    with_prelude(|prelude| {
        let source = UnitSource::mounted(&modules);
        let elaborated = |floor| elaborated_above(&source, Predecessors::over(prelude), floor);
        assert!(elaborated(0) == elaborated(RAISED));
    });
}

/// A unit with something of each kind the certifier states: a type-valued name's sort; a name that is a proof, whose function and whose `let` each bind one; a recursion that is a proof; and a family and a structure over a type, a proof among what each holds.
const STATED: &str = "use /std/{Nat}
use /std/Bool/{True, Holds}

pub let Count: Type = Nat;

pub let kept(n: Nat, h: Holds(n < 3)) -> Holds(n < 3) =>
    let again = h;
    again;

pub let always(n: Nat) -> True =>
    match n | 0 => True/qed() | k + 1 => always(k) end;

pub induct Below(A: Type): (Nat) -> pub Type
| below(n: Nat, value: A, small: Holds(n < 3)): (n)
end

pub struct Small(A: Type): pub Type { at: Nat, held: A, @small: Holds(at < 3) }
";

/// An item is elaborated as the certifier states it, mark for mark. A later walk knows an item an earlier one judged by what it is stored as, the certifier's marks among it, so one elaborated otherwise is judged at every recompile and answered for by no record: nothing is accepted for it, and nothing says that it is slow. The library's `let`s are held so where they are read back (`standard::tests`), and this holds what that leaves out, a recursion and the registry's entries.
#[test]
fn a_unit_is_elaborated_as_the_certifier_states_it() {
    let modules = mounted("lib", STATED);
    with_prelude(|prelude| {
        let source = UnitSource::mounted(&modules);
        let predecessors = || Predecessors::over(prelude);
        let elaborated = elaborated_above(&source, predecessors(), 0);
        let unit = compiled_whole(&Judging::default(), predecessors(), &source)
            .expect("the unit compiles");
        let stated = unit.core();

        // The unit says something of each kind, or the comparison below is of nothing.
        let (mut sort, mut proof, mut binder, mut member, mut payload) =
            (false, false, false, false, false);
        for item in &stated.items {
            match item {
                Item::Let(definition) => {
                    sort |= definition.value_sort.is_some();
                    proof |= definition.proof;
                    binder |= matches!(
                        &*definition.body,
                        Subterm::Func(function) if function.telescope.proofs().contains(&true)
                    );
                }
                Item::Rec(group) => member |= group.exports().iter().any(|export| export.proof),
                Item::Foreign(_) => {}
                Item::Nominal(_) => {
                    payload |= item
                        .declared_names()
                        .iter()
                        .filter_map(|name| item.nominal(name)?.inductive())
                        .any(|family| {
                            !family.variances().is_empty()
                                && family
                                    .signatures()
                                    .any(|case| case.proofs().contains(&true))
                        });
                }
            }
        }
        assert_eq!(
            [sort, proof, binder, member, payload],
            [true; 5],
            "a sort, a proof, a binder, a member and a payload with its family's vector",
        );

        assert_eq!(elaborated.items.len(), stated.items.len());
        let otherwise = elaborated
            .items
            .iter()
            .zip(stated.items.iter())
            .filter(|(arrived, stated)| ItemRun::identity(arrived) != ItemRun::identity(stated))
            .map(|(arrived, _)| arrived.describe())
            .collect::<Vec<_>>();
        assert!(
            otherwise.is_empty(),
            "the certifier states otherwise than elaboration {otherwise:?}"
        );
    });
}
