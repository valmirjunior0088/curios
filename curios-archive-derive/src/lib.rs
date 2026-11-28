//! The attribute macro behind `curios-archive`. Depend on that crate, never on this one.
//!
//! Why this is a crate of its own, why it depends on nothing, and why the field markers are inert are `README.md`'s decisions.

use proc_macro::{Delimiter, Group, TokenStream, TokenTree};

/// Mark a type as archived: derive rkyv's three traits on it, and redirect the paths they expand to.
///
/// ```text
/// #[curios_archive::archived]
/// pub struct Qualifier { … }
/// ```
///
/// Arguments are forwarded into the same `rkyv(…)` clause as the crate redirect, so anything rkyv's derive accepts is written where it would be otherwise:
///
/// ```text
/// #[curios_archive::archived(derive(PartialEq, Eq, Hash))]
/// pub struct Atom(String);
/// ```
///
/// # Field markers
///
/// A field says `#[archived_with(SomeAdapter)]`, `#[archived_skip]`, which leaves it out of the archive and restores its default, or `#[archived_omit_bounds]`, and this rewrites it into the `rkyv(…)` helper. Each is inert: nothing declares them, so a field carrying one outside an `#[archived]` item is an unresolved-attribute error rather than a silently ignored line.
///
/// Recognizing a marker needs no grammar — it is `#`, a bracket group, and one of three idents — so the walk is over token trees and this crate depends on nothing.
#[proc_macro_attribute]
pub fn archived(args: TokenStream, item: TokenStream) -> TokenStream {
    let arguments = args.to_string();
    let (recursive, arguments) = match take_keyword(arguments.trim(), "recursive") {
        Some(rest) => (true, rest),
        None => (false, arguments.trim()),
    };

    let clauses = [recursive.then_some(RECURSIVE_BOUNDS), Some(arguments)]
        .into_iter()
        .flatten()
        .filter(|clause| !clause.is_empty())
        .collect::<Vec<_>>()
        .join(", ");
    let forwarded = match clauses.is_empty() {
        true => String::new(),
        false => format!(", {clauses}"),
    };

    let derives = "derive(\
        ::curios_archive::rkyv::Archive, \
        ::curios_archive::rkyv::Serialize, \
        ::curios_archive::rkyv::Deserialize\
    )";
    let redirect = format!("rkyv(crate = ::curios_archive::rkyv{forwarded})");

    let mut expanded: TokenStream = format!("#[{derives}] #[{redirect}]")
        .parse()
        .expect("the generated attributes are well-formed");
    expanded.extend(rewrite_markers(item));
    expanded
}

/// The rkyv helper clause an inert field marker stands for, or `None` if this attribute is not one of ours.
///
/// `group` is the bracketed body of a `#[…]`, so its first token is the attribute's name.
fn field_clause(group: &Group) -> Option<String> {
    if group.delimiter() != Delimiter::Bracket {
        return None;
    }

    let mut inner = group.stream().into_iter();
    let TokenTree::Ident(name) = inner.next()? else {
        return None;
    };

    match name.to_string().as_str() {
        "archived_omit_bounds" => Some("omit_bounds".to_string()),
        "archived_skip" => Some("with = ::curios_archive::rkyv::with::Skip".to_string()),
        "archived_with" => match inner.next()? {
            TokenTree::Group(argument) if argument.delimiter() == Delimiter::Parenthesis => {
                Some(format!("with = {}", argument.stream()))
            }
            _ => None,
        },
        _ => None,
    }
}

/// Rewrite this crate's inert field markers into the rkyv helper attributes they stand for, everywhere in `stream`.
///
/// The walk is over token trees rather than a parsed item, which is what keeps this crate free of `syn`. It can afford to be: a marker is `#` followed by a bracket group whose first token is one of three idents, and recognizing that needs no grammar. Anything else is copied through untouched, so a form this does not know is a form it cannot damage.
fn rewrite_markers(stream: TokenStream) -> TokenStream {
    let mut rewritten = Vec::new();
    let mut trees = stream.into_iter().peekable();

    while let Some(tree) = trees.next() {
        // A marker is two trees — `#` and the bracket group — so it is recognized from the first and consumed as a pair.
        if let TokenTree::Punct(ref punct) = tree
            && punct.as_char() == '#'
            && let Some(TokenTree::Group(group)) = trees.peek()
            && let Some(clause) = field_clause(group)
        {
            trees.next();

            rewritten.extend(
                format!("#[rkyv({clause})]")
                    .parse::<TokenStream>()
                    .expect("the generated field attribute is well-formed"),
            );

            continue;
        }

        // Fields live inside the item's brace group, so the walk has to descend.
        match tree {
            TokenTree::Group(group) => {
                let mut rebuilt = Group::new(group.delimiter(), rewrite_markers(group.stream()));
                rebuilt.set_span(group.span());
                rewritten.push(TokenTree::Group(rebuilt));
            }
            other => rewritten.push(other),
        }
    }

    rewritten.into_iter().collect()
}

/// The bounds a *recursive* archived type needs, spelled once.
///
/// rkyv cannot infer these for a type that reaches itself, and a copy per type would drift — into two spellings of `SharedContext`, say, the re-export and its defining module — so every recursive type takes them from here.
const RECURSIVE_BOUNDS: &str = "serialize_bounds(\
        __S: ::curios_archive::rkyv::ser::Writer \
            + ::curios_archive::rkyv::ser::Allocator \
            + ::curios_archive::rkyv::ser::Sharing, \
        __S::Error: ::curios_archive::rkyv::rancor::Source\
    ), \
    deserialize_bounds(\
        __D: ::curios_archive::rkyv::de::Pooling, \
        __D::Error: ::curios_archive::rkyv::rancor::Source\
    ), \
    bytecheck(bounds(\
        __C: ::curios_archive::rkyv::validation::ArchiveContext \
            + ::curios_archive::rkyv::validation::SharedContext, \
        __C::Error: ::curios_archive::rkyv::rancor::Source\
    ))";

/// Strip a leading bare `keyword` from an argument list, returning what follows.
///
/// Matches only a whole argument — `recursive` and `recursive, …`, never the prefix of a longer name — so a future `recursive_something` passed through to rkyv is untouched.
fn take_keyword<'a>(arguments: &'a str, keyword: &str) -> Option<&'a str> {
    let rest = arguments.strip_prefix(keyword)?.trim_start();

    match rest.strip_prefix(',') {
        Some(rest) => Some(rest.trim_start()),
        None if rest.is_empty() => Some(rest),
        None => None,
    }
}
