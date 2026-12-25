//! What the suites of `calls` share: the groups they type and the calls read off them.

use {
    crate::{test_support::*, *},
    curios_common::{fill, test_support::*},
    curios_core::{Item, RecItem},
};

pub fn certifier() -> Certifier<'static> {
    Certifier::new(100_000, SYNTAX)
}

/// `/f(n: Nat) -> Type = ${body}`, the recursion every fixture declares.
pub const GROUP: &str =
    "#{node = Rec, descends = true}\nlet /f: (n: #NatType) -> Type = (n: #NatType) => ${body};";

/// [`GROUP`] at `body`.
pub fn group(body: &str) -> String {
    fill!(GROUP, body)
}

/// The one recursion `text` writes, unjudged, for a test that opens its group itself.
pub fn written(text: &str) -> RecItem {
    let definitions = read_module(text);
    let Some(Item::Rec(rec)) = definitions.items.iter().next() else {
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
