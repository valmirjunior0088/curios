//! What the suites of `calls` share: the groups they type and the calls read off them.

use {
    crate::{test_support::*, *},
    curios_common::fill,
    curios_core::{Build, Item, RecItem, Term},
};

pub fn certifier() -> Certifier<'static> {
    Certifier::new(100_000)
}

/// `/f(n: Nat) -> Type = ${body}`, the recursion every fixture declares.
pub const GROUP: &str = "#{rec = /f, inhabitant = () => (n: #NatType) => {}}\ndef /f: (n: #NatType) -> Type = (n: #NatType) => ${body};";

/// [`GROUP`] at `body`.
pub fn group(body: &str) -> String {
    fill!(GROUP, body)
}

/// The one recursion `text` writes, unjudged, for a test that opens its group itself.
pub fn written(text: &str) -> RecItem {
    let declarations = read_module(text);
    let Some(Item::Rec(rec)) = declarations.items.iter().next() else {
        panic!("a recursion")
    };

    rec.clone()
}

/// The two-arm split of `${scrutinee}` at `Type`: `Nat` when it is zero, `${cons}` when it is `pred + 1`.
pub const SPLIT: &str =
    "#{goal = Type} match ${scrutinee} | 0 => #NatType | pred + 1 => ${cons} end";

/// [`SPLIT`] of `scrutinee` with `cons` in its successor arm.
pub fn split(scrutinee: &str, cons: &str) -> String {
    fill!(SPLIT, scrutinee, cons)
}

/// Whether the calls of the one recursion `text` writes descend, as typing its bodies records them and as the walk before any body is typed finds them, which are held to one answer.
pub fn descends(certifier: &mut Certifier, text: &str) -> bool {
    let rec = written(text);
    let group = rec.group();
    // In a scope of their own: a member left standing is a value of its type to whoever builds one, and what is asked next is the recursion as it stands alone.
    let recorded = certifier.scoped(|certifier| {
        let members = group
            .iter()
            .map(|_| certifier.fresh(None))
            .collect::<Vec<_>>();
        let locals = members.iter().map(Term::free_var).collect::<Vec<_>>();
        let locals = locals.iter().collect::<Vec<_>>();
        for (member, name) in group.iter().zip(&members) {
            certifier.assume(name, &member.type_.open(&locals));
        }
        certifier
            .open_group(group, &members)
            .unwrap_or_else(|refused| panic!("{text}: {refused:?}"));
        for (index, member) in group.iter().enumerate() {
            certifier.begin_member(index);
            check(
                certifier,
                &member.body.open(&locals),
                &member.type_.open(&locals),
            )
            .unwrap_or_else(|refused| panic!("{text}: {refused:?}"));
        }

        certifier.close_group()
    });
    assert_eq!(checked(certifier, text), Ok(recorded), "{text}");

    recorded
}
