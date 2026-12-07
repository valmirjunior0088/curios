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
/// # `recursive`
///
/// A type that reaches itself says `recursive`, first among its arguments, and takes the bounds rkyv cannot infer for one. Where the field that omits its bounds also holds a type the item's own parameters do not bound — an associated type of one — the keyword names it, and each type named is bounded as archived beside them:
///
/// ```text
/// #[curios_archive::archived(recursive(T::Place))]
/// pub enum Telescope<B, T: Shaped = Term> { … }
/// ```
///
/// # Field markers
///
/// A field says `#[archived_with(SomeAdapter)]`, `#[archived_skip]`, which leaves it out of the archive and restores its default, or `#[archived_omit_bounds]`, and this rewrites it into the `rkyv(…)` helper. Each is inert: nothing declares them, so a field carrying one outside an `#[archived]` item is an unresolved-attribute error rather than a silently ignored line.
///
/// Recognizing a marker needs no grammar — it is `#`, a bracket group, and one of three idents — so the walk is over token trees and this crate depends on nothing.
#[proc_macro_attribute]
pub fn archived(args: TokenStream, item: TokenStream) -> TokenStream {
    let (recursive, arguments) = match take_recursive(args.clone()) {
        Some((reached, rest)) => (Some(recursive_bounds(&reached)), rest),
        None => (None, args.to_string()),
    };

    let clauses = [recursive.as_deref(), Some(arguments.trim())]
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

/// The bounds a *recursive* archived type needs, spelled once, with those of each type of `reached` beside them.
///
/// rkyv cannot infer these for a type that reaches itself, and a copy per type would drift — into two spellings of `SharedContext`, say, the re-export and its defining module — so every recursive type takes them from here. A type the field omitting its bounds holds, and no parameter of the item bounds, is bounded here too: archived, and written, read and checked by what the recursive bounds name.
fn recursive_bounds(reached: &[String]) -> String {
    let each = |bound: &dyn Fn(&str) -> String| {
        reached
            .iter()
            .map(|reached| format!(", {}", bound(reached)))
            .collect::<String>()
    };
    let archived =
        |reached: &str| format!("<{reached} as ::curios_archive::rkyv::Archive>::Archived");
    let archive = match reached.is_empty() {
        true => String::new(),
        false => format!(
            "archive_bounds({}), ",
            reached
                .iter()
                .map(|reached| format!("{reached}: ::curios_archive::rkyv::Archive"))
                .collect::<Vec<_>>()
                .join(", "),
        ),
    };
    let serialize = each(&|reached| format!("{reached}: ::curios_archive::rkyv::Serialize<__S>"));
    let deserialize = each(&|reached| {
        format!(
            "{}: ::curios_archive::rkyv::Deserialize<{reached}, __D>",
            archived(reached),
        )
    });
    let check = each(&|reached| {
        format!(
            "{}: ::curios_archive::rkyv::bytecheck::CheckBytes<__C>",
            archived(reached),
        )
    });

    format!(
        "{archive}serialize_bounds(\
            __S: ::curios_archive::rkyv::ser::Writer \
                + ::curios_archive::rkyv::ser::Allocator \
                + ::curios_archive::rkyv::ser::Sharing, \
            __S::Error: ::curios_archive::rkyv::rancor::Source{serialize}\
        ), \
        deserialize_bounds(\
            __D: ::curios_archive::rkyv::de::Pooling, \
            __D::Error: ::curios_archive::rkyv::rancor::Source{deserialize}\
        ), \
        bytecheck(bounds(\
            __C: ::curios_archive::rkyv::validation::ArchiveContext \
                + ::curios_archive::rkyv::validation::SharedContext, \
            __C::Error: ::curios_archive::rkyv::rancor::Source{check}\
        ))"
    )
}

/// Strip a leading `recursive` from an argument list, returning the types it names and what follows it.
///
/// Matches only a whole argument — `recursive`, `recursive(…)` and either before a comma, never the prefix of a longer name — so a future `recursive_something` passed through to rkyv is untouched. The types are split at the commas outside angle brackets, which is as much of a type's grammar as telling one from the next needs.
fn take_recursive(arguments: TokenStream) -> Option<(Vec<String>, String)> {
    let mut trees = arguments.into_iter().peekable();
    match trees.next()? {
        TokenTree::Ident(word) if word.to_string() == "recursive" => {}
        _ => return None,
    }

    let mut reached = Vec::new();
    if let Some(TokenTree::Group(group)) = trees.peek()
        && group.delimiter() == Delimiter::Parenthesis
    {
        let mut depth = 0usize;
        let mut named = Vec::new();
        for tree in group.stream() {
            match &tree {
                TokenTree::Punct(punct) if punct.as_char() == '<' => depth += 1,
                TokenTree::Punct(punct) if punct.as_char() == '>' => {
                    depth = depth.saturating_sub(1)
                }
                TokenTree::Punct(punct) if punct.as_char() == ',' && depth == 0 => {
                    reached.push(named.drain(..).collect::<TokenStream>().to_string());
                    continue;
                }
                _ => {}
            }
            named.push(tree);
        }
        if !named.is_empty() {
            reached.push(named.into_iter().collect::<TokenStream>().to_string());
        }
        trees.next();
    }

    match trees.next() {
        None => Some((reached, String::new())),
        Some(TokenTree::Punct(punct)) if punct.as_char() == ',' => {
            Some((reached, trees.collect::<TokenStream>().to_string()))
        }
        Some(_) => None,
    }
}
