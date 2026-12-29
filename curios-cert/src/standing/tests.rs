//! The order of what stands, put to a lender that holds every declaration from the start and says of none that it does not stand: what is refused here is refused by the names the certifier holds and by nothing the lender knew.

use {
    crate::{recheck::test_support::*, *},
    curios_common::fill,
    curios_core::{Certification, Declarations, Global, Item},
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
    held: Globals<'g>,
    scope: bool,
    /// Every name it was asked of.
    asked: RefCell<BTreeSet<Global>>,
}

impl<'g> Earlier<'g> {
    fn new(held: Globals<'g>, scope: bool) -> Self {
        Self {
            held,
            scope,
            asked: RefCell::new(BTreeSet::new()),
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
        self.scope && self.held.in_scope(name)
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

/// Keep the verdict `certification` holds of `item`.
fn kept(
    standing: &mut Standing,
    item: &Item,
    certification: &Certification,
    lent: &dyn Environment,
) -> Result<(), Box<Refusal>> {
    let kept = item
        .declared_names()
        .into_iter()
        .map(|name| {
            (
                name,
                certification.reads(&name).expect("a walk files every name"),
            )
        })
        .collect::<Vec<_>>();

    standing.keep(&kept, lent)
}

/// The refusals of `item`, none where it is accepted.
fn judged(standing: &mut Standing, item: &Item, lent: &dyn Environment) -> Vec<Refusal> {
    match standing.judge(item, lent, Making::within(BUDGET)) {
        Ok(_) => Vec::new(),
        Err(refused) => refused.refusals,
    }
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
    let certification = walked(&earlier).certification().clone();
    let scope = already_judged(&earlier);
    let lent = Earlier::new(scope.globals(), false);
    let answers = |edited: &Declarations, a_first: bool| {
        let mut standing = Standing::default();
        assert_eq!(judged(&mut standing, item(edited, "P"), &lent), Vec::new());
        let mut a = Ok(());
        if a_first {
            a = kept(&mut standing, item(edited, "a"), &certification, &lent);
        }
        let b = judged(&mut standing, item(edited, "b"), &lent);
        if !a_first {
            a = kept(&mut standing, item(edited, "a"), &certification, &lent);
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

/// A declaration the lender holds and nothing has judged or kept is undeclared to every judgment, however the lender would answer for it. The lender is asked of it all the same, so what it notes leaves out no question.
#[test]
fn a_judgment_is_answered_nothing_of_a_name_that_does_not_stand() {
    let module = proving(QED, "/b");
    let scope = already_judged(&module);
    let lent = Earlier::new(scope.globals(), false);
    let mut standing = Standing::default();

    assert_eq!(judged(&mut standing, item(&module, "P"), &lent), Vec::new());
    assert_eq!(
        judged(&mut standing, item(&module, "a"), &lent),
        vec![undeclared("a", "b")],
    );
    assert!(lent.asked.borrow().contains(&global("b")));
}

/// A name of a unit in scope stands on the word of the walk that accepted the unit: a verdict that read one is kept, and a judgment is answered of it, with nothing of the unit judged here.
#[test]
fn a_name_of_a_unit_in_scope_stands_on_the_environments_word() {
    let module = proving(QED, "/b");
    let certification = walked(&module).certification().clone();
    let scope = already_judged(&proving(QED, QED));
    let later = core_text_module("def /c: #{node = InductType} /P() =\n    /b;\n");
    let lent = Earlier::new(scope.globals(), true);
    let mut standing = Standing::default();

    assert_eq!(judged(&mut standing, item(&later, "c"), &lent), Vec::new());
    assert_eq!(
        standing.keep(
            &[(
                global("d"),
                certification.reads(&global("a")).expect("filed")
            )],
            &lent,
        ),
        Ok(()),
    );
}

/// A name that stands is declared by nothing after it, whether what declares it again is judged or kept, and whether it stood here, refused or not, or in a unit in scope.
#[test]
fn a_name_that_stands_is_declared_once() {
    let module = proving(QED, "/b");
    let certification = walked(&module).certification().clone();
    let scope = already_judged(&module);
    let redeclared = |symbol: &str| Refusal {
        name: Some(global(symbol)),
        error: Error::Redeclared(global(symbol)),
    };

    let here = Earlier::new(scope.globals(), false);
    let mut standing = Standing::default();
    assert_eq!(judged(&mut standing, item(&module, "P"), &here), Vec::new());
    assert_eq!(judged(&mut standing, item(&module, "b"), &here), Vec::new());
    assert_eq!(
        judged(&mut standing, item(&module, "b"), &here),
        vec![redeclared("b")],
    );
    assert_eq!(
        kept(&mut standing, item(&module, "b"), &certification, &here),
        Err(Box::new(redeclared("b"))),
    );

    let believed = Earlier::new(scope.globals(), true);
    let mut standing = Standing::default();
    assert_eq!(
        judged(&mut standing, item(&module, "b"), &believed),
        vec![redeclared("b")],
    );
    assert_eq!(
        kept(&mut standing, item(&module, "b"), &certification, &believed),
        Err(Box::new(redeclared("b"))),
    );
}

/// `b : P = 0` is refused and stands at `P` all the same, so `a : P = b` is judged against it and accepted, as it would be were `b` proved. A verdict that read `b` is not kept.
#[test]
fn a_refused_item_is_read_by_what_is_judged_after_it_and_by_no_verdict_kept() {
    let earlier = proving(QED, "/b");
    let certification = walked(&earlier).certification().clone();
    let scope = already_judged(&earlier);
    let lent = Earlier::new(scope.globals(), false);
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
        kept(&mut standing, item(&refused, "a"), &certification, &lent),
        Err(Box::new(undeclared("a", "b"))),
    );
    assert_eq!(
        judged(&mut standing, item(&refused, "a"), &lent),
        Vec::new()
    );
}
