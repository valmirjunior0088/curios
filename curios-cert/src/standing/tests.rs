//! The order of what stands, put to a lender that holds every declaration from the start and says of none that it does not stand: what is refused here is refused by the names the certifier holds and by nothing the lender knew.

use {
    crate::{recheck::test_support::*, *},
    curios_common::fill,
    curios_core::{Declarations, Global, Item},
    std::{cell::RefCell, collections::BTreeSet},
};

/// `P : Prop | qed(u : {})`, `b : P = ${b}` and `a : P = ${a}`, the second of the two after the first.
const PROVING: &str = r#"
induct /P: pub Prop
| qed(u: {})
end

def /b: #{node = InductType} /P() =
    ${b};

def /a: #{node = InductType} /P() =
    ${a};
"#;

const QED: &str = "#{node = Variant} /P/qed(())";

/// `qed(())` reached through a redex: another proof of `P`.
const PROVED_OTHERWISE: &str = "((u: {}) => #{node = Variant} /P/qed(u))(())";

/// A lender that holds every declaration of a module judged before, whatever stands: of a unit in scope where `scope` says so, and of the module being judged otherwise.
struct Earlier<'g> {
    held: &'g Recheck,
    scope: bool,
    /// Every name it was asked of.
    asked: RefCell<BTreeSet<Global>>,
    /// A name it says nothing comes to, whatever reaches it.
    unsaid: Option<Global>,
}

impl<'g> Earlier<'g> {
    fn new(held: &'g Recheck, scope: bool) -> Self {
        Self {
            held,
            scope,
            asked: RefCell::new(BTreeSet::new()),
            unsaid: None,
        }
    }
}

impl Environment for Earlier<'_> {
    fn signature(&self, name: &Global) -> Option<Signature<'_>> {
        self.asked.borrow_mut().insert(*name);

        self.held.signature(name)
    }

    fn body(&self, name: &Global) -> Option<Body<'_>> {
        self.asked.borrow_mut().insert(*name);

        self.held.body(name)
    }

    fn believed(&self, name: &Global) -> bool {
        self.scope && self.held.signature(name).is_some()
    }

    fn reached(&self, name: &Global) -> Vec<Global> {
        let mut reached = self.held.reached(name);
        reached.retain(|reached| Some(*reached) != self.unsaid);

        reached
    }
}

/// [`PROVING`]'s module, `b` proved by `b` and `a` by `a`.
fn proving(b: &str, a: &str) -> Declarations {
    core_text_module(&fill!(PROVING, b, a))
}

/// The item of `declarations` that declares `symbol`.
fn item<'d>(declarations: &'d Declarations, symbol: &str) -> &'d Item {
    declarations
        .items
        .iter()
        .find(|item| item.declared_names().contains(&global(symbol)))
        .expect("the fixture declares it")
}

/// `module` judged whole and accepted: what an earlier build held of it.
fn accepted(module: &Declarations) -> Recheck {
    let mut recheck = Recheck::default();
    recheck
        .judge(module, Making::within(BUDGET))
        .unwrap_or_else(|refused| panic!("the fixture is accepted: {refused:?}"));

    recheck
}

/// A module judged from nothing is answered item for item: each stands where the module stores it, and none twice.
#[test]
fn a_module_judged_from_nothing_is_stated_item_for_item() {
    let module = proving(QED, "/b");
    let stated = Recheck::default()
        .judge(&module, Making::within(BUDGET))
        .unwrap_or_else(|refused| panic!("the fixture is accepted: {refused:?}"));
    let names = |module: &Declarations| {
        module
            .items
            .places()
            .map(|place| (place, module.items.names(place)))
            .collect::<Vec<_>>()
    };

    assert_eq!(names(&stated), names(&module));
}

/// The refusals of `item`, none where it is accepted.
fn judged(standing: &mut Standing, item: &Item, lent: &dyn Environment) -> Vec<Refusal> {
    match standing.judge(item, lent, Making::within(BUDGET)) {
        Ok(_) => Vec::new(),
        Err(refused) => refused.refusals,
    }
}

/// Keep the verdict an earlier judgment made of the item of `module` that declares `symbol`.
fn kept(
    standing: &mut Standing,
    module: &Declarations,
    symbol: &str,
    lent: &dyn Environment,
) -> Result<(), Box<Refusal>> {
    let place = module
        .items
        .places()
        .find(|place| module.items.names(*place).contains(&global(symbol)))
        .expect("the fixture declares it");

    standing.keep(&module.items, place, lent)
}

fn undeclared(name: &str, read: &str) -> Refusal {
    Refusal {
        name: Some(global(name)),
        error: Error::Undeclared(global(read)),
    }
}

/// `a : P = b`, judged where `b` was `qed(())`, is kept over an edit that makes `b : P = a`: each would be right of the other's word, and nothing would prove `P`. Whichever is stored first finds the other not standing, so both are refused, where the lender holds both throughout. With `b` proved another way instead, `b` is accepted and `a` kept after it, and not before.
#[test]
fn a_verdict_kept_and_one_made_anew_never_rest_on_each_other() {
    let earlier = proving(QED, "/b");
    let held = accepted(&earlier);
    let lent = Earlier::new(&held, false);
    let answers = |edited: &Declarations, a_first: bool| {
        let mut standing = Standing::default();
        assert_eq!(judged(&mut standing, item(edited, "P"), &lent), Vec::new());
        let mut a = Ok(());
        if a_first {
            a = kept(&mut standing, edited, "a", &lent);
        }
        let b = judged(&mut standing, item(edited, "b"), &lent);
        if !a_first {
            a = kept(&mut standing, edited, "a", &lent);
        }

        (a, b)
    };

    let ring = proving("/a", "/b");
    for a_first in [true, false] {
        assert_eq!(
            answers(&ring, a_first),
            (
                Err(Box::new(undeclared("a", "b"))),
                vec![undeclared("b", "a")]
            ),
            "`a` first: {a_first}",
        );
    }

    let honest = proving(PROVED_OTHERWISE, "/b");
    assert_eq!(answers(&honest, false), (Ok(()), Vec::new()));
    assert_eq!(
        answers(&honest, true),
        (Err(Box::new(undeclared("a", "b"))), Vec::new()),
    );
}

/// A ring of three: `b : P`, `c : P = b` and `a : P = c`, where `b` was `qed(())` and an edit makes it `a`. `a` names `b` nowhere, and comes to it through `c`. Whichever is put first finds what it names not standing. With `b` proved another way instead, all three stand.
#[test]
fn verdicts_that_come_round_through_a_third_item_are_kept_in_no_order() {
    let ring = |b: &str| {
        core_text_module(&fill!(
            r#"
induct /P: pub Prop
| qed(u: {})
end

def /b: #{node = InductType} /P() =
    ${b};

def /c: #{node = InductType} /P() =
    /b;

def /a: #{node = InductType} /P() =
    /c;
"#,
            b
        ))
    };
    let earlier = ring(QED);
    let held = accepted(&earlier);
    let lent = Earlier::new(&held, false);
    let after_the_type = |edited: &Declarations| {
        let mut standing = Standing::default();
        assert_eq!(judged(&mut standing, item(edited, "P"), &lent), Vec::new());

        standing
    };

    let edited = ring("/a");
    for (name, reached) in [("c", "b"), ("a", "c")] {
        assert_eq!(
            kept(&mut after_the_type(&edited), &edited, name, &lent),
            Err(Box::new(undeclared(name, reached))),
        );
    }
    assert_eq!(
        judged(&mut after_the_type(&edited), item(&edited, "b"), &lent),
        vec![undeclared("b", "a")],
    );

    let otherwise = ring(PROVED_OTHERWISE);
    let mut standing = after_the_type(&otherwise);
    assert_eq!(
        judged(&mut standing, item(&otherwise, "b"), &lent),
        Vec::new()
    );
    assert_eq!(kept(&mut standing, &otherwise, "c", &lent), Ok(()));
    assert_eq!(kept(&mut standing, &otherwise, "a", &lent), Ok(()));
}

/// What an item reaches is read off it whole, the types it names as well as the declarations: `b : P = qed(())` refers to nothing and names `P`, by its type and by its value, so its verdict is kept where `P` stands and not before.
#[test]
fn a_verdict_is_kept_only_where_the_types_its_item_names_stand() {
    let module = proving(QED, "/b");
    let held = accepted(&module);
    let lent = Earlier::new(&held, false);
    let mut standing = Standing::default();

    assert_eq!(
        kept(&mut standing, &module, "b", &lent),
        Err(Box::new(undeclared("b", "P"))),
    );
    assert_eq!(judged(&mut standing, item(&module, "P"), &lent), Vec::new());
    assert_eq!(kept(&mut standing, &module, "b", &lent), Ok(()));
}

/// A declaration the lender holds and nothing has judged or kept is undeclared to every judgment, however the lender would answer for it. The lender is asked of it all the same, so what it notes leaves out no question.
#[test]
fn a_judgment_is_answered_nothing_of_a_name_that_does_not_stand() {
    let module = proving(QED, "/b");
    let held = accepted(&module);
    let lent = Earlier::new(&held, false);
    let mut standing = Standing::default();

    assert_eq!(judged(&mut standing, item(&module, "P"), &lent), Vec::new());
    assert_eq!(
        judged(&mut standing, item(&module, "a"), &lent),
        vec![undeclared("a", "b")],
    );
    assert!(lent.asked.borrow().contains(&global("b")));
}

/// A name of a unit in scope stands on the word of the walk that accepted the unit: a verdict whose item reaches one is kept, and a judgment is answered of it, with nothing of the unit judged here.
#[test]
fn a_name_of_a_unit_in_scope_stands_on_the_environments_word() {
    let held = accepted(&proving(QED, QED));
    let later = core_text_module(
        "def /c: #{node = InductType} /P() =\n    /b;\n\ndef /d: #{node = InductType} /P() =\n    /b;\n",
    );
    let lent = Earlier::new(&held, true);
    let mut standing = Standing::default();

    assert_eq!(judged(&mut standing, item(&later, "c"), &lent), Vec::new());
    assert_eq!(kept(&mut standing, &later, "d", &lent), Ok(()));
}

/// A name that stands is declared by nothing after it, whether what declares it again is judged or kept, and whether it stood here, refused or not, or in a unit in scope.
#[test]
fn a_name_that_stands_is_declared_once() {
    let module = proving(QED, "/b");
    let held = accepted(&module);
    let redeclared = |symbol: &str| Refusal {
        name: Some(global(symbol)),
        error: Error::Redeclared(global(symbol)),
    };

    let here = Earlier::new(&held, false);
    let mut standing = Standing::default();
    assert_eq!(judged(&mut standing, item(&module, "P"), &here), Vec::new());
    assert_eq!(judged(&mut standing, item(&module, "b"), &here), Vec::new());
    assert_eq!(
        judged(&mut standing, item(&module, "b"), &here),
        vec![redeclared("b")],
    );
    assert_eq!(
        kept(&mut standing, &module, "b", &here),
        Err(Box::new(redeclared("b"))),
    );

    let believed = Earlier::new(&held, true);
    let mut standing = Standing::default();
    assert_eq!(
        judged(&mut standing, item(&module, "b"), &believed),
        vec![redeclared("b")],
    );
    assert_eq!(
        kept(&mut standing, &module, "b", &believed),
        Err(Box::new(redeclared("b"))),
    );
}

/// `b : P = 0` is refused and stands at `P` all the same, so `a : P = b` is judged against it and accepted, as it would be were `b` proved. The verdict on an item that reaches `b` is not kept. One on `c : P = a`, which comes to `b` through `a` alone, is: `a` was judged since and stands, and the module is refused for `b`.
#[test]
fn a_refused_item_is_read_by_what_is_judged_after_it_and_reached_by_no_verdict_kept() {
    let earlier = proving(QED, "/b");
    let held = accepted(&earlier);
    let lent = Earlier::new(&held, false);
    let later = core_text_module("def /c: #{node = InductType} /P() =\n    /a;\n");
    let refused = proving("0", "/b");
    let mut standing = Standing::default();
    assert_eq!(
        judged(&mut standing, item(&refused, "P"), &lent),
        Vec::new()
    );

    let Err(Refused { refusals, stands }) =
        standing.judge(item(&refused, "b"), &lent, Making::within(BUDGET))
    else {
        panic!("`0` is no proof of `P`");
    };
    assert!(refuses(&refusals, Some("b"), |error| {
        matches!(error, Error::Mismatch { .. })
    }));
    assert!(stands.is_some());
    assert_eq!(
        kept(&mut standing, &refused, "a", &lent),
        Err(Box::new(undeclared("a", "b"))),
    );
    assert_eq!(
        judged(&mut standing, item(&refused, "a"), &lent),
        Vec::new()
    );
    assert_eq!(kept(&mut standing, &later, "c", &lent), Ok(()));
}

/// `Inner : Type = Nat` and `Outer : Type = Inner`.
const COMING_TO: &str = r#"
def /Inner: Type =
    #NatType;

def /Outer: Type =
    /Inner;
"#;

/// A judgment is answered of what its item reaches and of what each answer opens: `four` unfolds `Outer` and then `Inner`, which it does not name.
#[test]
fn a_judgment_comes_to_a_name_through_what_it_was_answered_of() {
    let held = accepted(&core_text_module(COMING_TO));
    let lent = Earlier::new(&held, true);

    assert!(!item(&later(), "four").reaches().contains(&global("Inner")));
    assert_eq!(
        judged(&mut Standing::default(), item(&later(), "four"), &lent),
        Vec::new()
    );
    assert!(lent.asked.borrow().contains(&global("Inner")));
}

/// `four : Outer = 4`, a unit after [`COMING_TO`]'s.
fn later() -> Declarations {
    core_text_module("def /four: /Outer = 4;")
}

/// A lender that answers of a name and does not say what was come to through it is caught by the first judgment that asks: `Outer` opens `Inner`, which this one leaves unsaid.
#[test]
#[should_panic(
    expected = "the judgment of `/four` asks for `/Inner`, which nothing it was answered of reaches"
)]
fn a_judgment_that_asks_past_what_it_has_come_to_ends_the_walk() {
    let held = accepted(&core_text_module(COMING_TO));
    let lent = Earlier {
        unsaid: Some(global("Inner")),
        ..Earlier::new(&held, true)
    };

    judged(&mut Standing::default(), item(&later(), "four"), &lent);
}
