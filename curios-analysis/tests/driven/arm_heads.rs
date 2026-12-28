//! What a type's weak-head form can be, read off its arms with nothing run, through a real certifier: the scrutinee left unrun, every arm joined, and what stops the reading.

use {
    super::test_support::*,
    curios_analysis::{ArmHeads, Driver, arm_heads},
    curios_cert::{Certifier, test_support::*},
    curios_core::Subterm,
};

/// `/Holds` is `/Top` or `/Bottom` by its argument, `/Pick` is a function type in one arm alone, `/Pair` a tuple type in one, `/Kind` is a number's type or a list's, `/Alias` is one type alone, and `/Id` is whatever it is handed; `/far` walks two hundred thousand steps, past what a certifier here is given.
const DECLARATIONS: &str = r#"
induct /Top: Prop
| qed()
end

induct /Bottom: Prop
end

def /Holds : (b: #BoolType) -> Prop =
    (b: #BoolType) => #{goal = Prop} match b | false => #{node = InductType} /Bottom() | true => #{node = InductType} /Top() end;

def /Pick : (b: #BoolType) -> Prop =
    (b: #BoolType) => #{goal = Prop} match b | false => #{node = InductType} /Top() | true => (k: #NatType) -> #{node = InductType} /Top() end;

def /Pair : (b: #BoolType) -> Type =
    (b: #BoolType) => #{goal = Type} match b | false => #{node = InductType} /Top() | true => {#NatType, #NatType} end;

def /Kind : (b: #BoolType) -> Type =
    (b: #BoolType) => #{goal = Type} match b | false => #NatType | true => #ListType(#NatType) end;

def /Alias : Type = #NatType;

def /Id : (P: Prop) -> Prop = (P: Prop) => P;

#{rec = /walk}
def /walk : (n: #NatType) -> #BoolType =
    (n: #NatType) => #{goal = #BoolType} match n | 0 => true | k + 1 => /walk(k) end;

def /far : #BoolType = /walk(200000);
"#;

fn over_declarations() -> Certifier<'static> {
    let mut certifier = certifier();
    declared(&mut certifier, DECLARATIONS);

    certifier
}

/// One of two formers, neither of them a kind that is told apart.
const NEITHER: ArmHeads = ArmHeads {
    function: false,
    product: false,
    sort: false,
    several: true,
};

/// `/Holds(/far)` is one of two families whichever way `/far` goes, so the reading answers where reduction, which runs `/far` first, spends the certifier's budget.
#[test]
fn a_type_decided_by_a_computation_is_read_with_the_computation_unrun() {
    let mut certifier = over_declarations();
    let type_ = term("/Holds(/far)");

    assert_eq!(arm_heads(&certifier, &type_), Some(NEITHER));
    assert!(
        certifier.force(&type_).is_err(),
        "the fixture's walk fits the budget, so the reading spares nothing"
    );
}

/// A type `/sys` forms is a former like any other, whatever it is over: `/Kind(/far)` is neither applied nor projected whichever way `/far` goes, and is read so where reduction spends the budget.
#[test]
fn a_type_sys_forms_is_read_as_a_former() {
    let mut certifier = over_declarations();
    let type_ = term("/Kind(/far)");

    assert_eq!(arm_heads(&certifier, &type_), Some(NEITHER));
    assert!(
        certifier.force(&type_).is_err(),
        "the fixture's walk fits the budget, so the reading spares nothing"
    );
}

/// One former read is not several, through a definition or not, and a sort is told from a family.
#[test]
fn a_type_of_one_former_is_told_from_one_of_several() {
    let certifier = over_declarations();

    assert_eq!(
        arm_heads(&certifier, &term("/Alias")),
        Some(ArmHeads::default())
    );
    assert_eq!(
        arm_heads(&certifier, &term("Type")),
        Some(ArmHeads {
            sort: true,
            ..ArmHeads::default()
        })
    );
}

/// A kind any arm is, is answered whichever arm the scrutinee selects: `/Pick(false)` reduces to a family and is read as what may be a function.
#[test]
fn a_kind_one_arm_is_is_answered_whatever_the_scrutinee_selects() {
    let mut certifier = over_declarations();
    let type_ = term("/Pick(false)");
    let reduced = certifier.force(&type_).expect("the type reduces");

    assert!(matches!(&*reduced, Subterm::InductType(_)));
    assert_eq!(
        arm_heads(&certifier, &type_),
        Some(ArmHeads {
            function: true,
            ..NEITHER
        })
    );
    assert_eq!(
        arm_heads(&certifier, &term("/Pair(false)")),
        Some(ArmHeads {
            product: true,
            ..NEITHER
        })
    );
}

/// The reading answers nothing where an arm ends at no former: `/Id` hands back its argument, which the reading does not follow, and `/Holds` short of its argument is no type. The caller then reduces, as it would have.
#[test]
fn a_type_with_an_arm_that_is_no_former_is_not_read() {
    let certifier = over_declarations();

    assert_eq!(
        arm_heads(&certifier, &term("/Id(#{node = InductType} /Top())")),
        None
    );
    assert_eq!(arm_heads(&certifier, &term("/Holds")), None);
}
