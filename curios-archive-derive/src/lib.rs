//! The attribute macro behind `curios-archive`. Depend on that crate, never on this one.
//!
//! Why this is a crate of its own, why it depends on nothing, why the field markers are inert and why the attribute takes words of its own are `README.md`'s decisions.

use proc_macro::{Delimiter, Group, Ident, Literal, Punct, Spacing, Span, TokenStream, TokenTree};

/// Mark a type as archived: derive rkyv's three traits on it, and redirect the paths they expand to.
///
/// ```text
/// #[curios_archive::archived]
/// pub struct Qualifier { … }
/// ```
///
/// # `key`
///
/// A type a stored table is keyed by says `key`: its archived form compares, orders and hashes as the value does.
///
/// ```text
/// #[curios_archive::archived(key)]
/// pub struct Atom(String);
/// ```
///
/// # A type that reaches itself
///
/// The field through which a type reaches itself is marked `#[archived_recursive]`, and the type takes the bounds rkyv cannot infer for one, with no word of its own. Where that field also holds a type the item's own parameters do not bound — an associated type of one — the type names it, `recursive(T::Place)`, and each type named is bounded as archived beside them:
///
/// ```text
/// #[curios_archive::archived(recursive(T::Place))]
/// pub enum Telescope<B, T: Shaped = Term> { … }
/// ```
///
/// Any other word is refused where it is written, and so is `recursive(…)` on a type no field of which is marked.
///
/// # Field markers
///
/// A field says `#[archived_with(SomeAdapter)]`, `#[archived_skip]`, which leaves it out of the archive and restores its default, or `#[archived_recursive]`, and this rewrites it into the `rkyv(…)` helper; a marker written otherwise, on the type itself, or beside another on one field is refused where it is written. Each is inert: nothing declares them, so a field carrying one outside an `#[archived]` item is an unresolved-attribute error rather than a silently ignored line.
#[proc_macro_attribute]
pub fn archived(args: TokenStream, item: TokenStream) -> TokenStream {
    let (words, mut refusals) = words(args);
    let Rewritten {
        item,
        recursive,
        refusals: marked,
    } = rewrite_markers(item);
    refusals.extend(marked);
    if let Some(span) = words.reaching
        && !recursive
    {
        refusals.push(Refusal {
            span,
            reason: "`recursive(…)` names what a field marked `#[archived_recursive]` holds, and no field of this type is marked",
        });
    }

    let clauses = [
        words.key.then(|| KEY.to_string()),
        recursive.then(|| recursive_bounds(&words.reached)),
    ]
    .into_iter()
    .flatten()
    .map(|clause| format!(", {clause}"))
    .collect::<String>();

    let derives = "derive(\
        ::curios_archive::rkyv::Archive, \
        ::curios_archive::rkyv::Serialize, \
        ::curios_archive::rkyv::Deserialize\
    )";
    let redirect = format!("rkyv(crate = ::curios_archive::rkyv{clauses})");

    let mut expanded = refusals
        .iter()
        .map(Refusal::expanded)
        .collect::<TokenStream>();
    expanded.extend(
        format!("#[{derives}] #[{redirect}]")
            .parse::<TokenStream>()
            .expect("the generated attributes are well-formed"),
    );
    expanded.extend(item);
    expanded
}

/// What `key` stands for: the comparisons a stored table's key is read by, derived on the archived form.
const KEY: &str = "derive(PartialEq, Eq, PartialOrd, Ord, Hash)";

/// What `#[archived_recursive]` stands for at its field: the field's bounds left out, which the type's own bounds, spelled once, stand in for, and the field walked with room for the levels beneath it.
const RECURSIVE: &str = "omit_bounds, with = ::curios_archive::Roomed<::curios_common::Recursing>";

/// The words an `archived` attribute was written with.
#[derive(Default)]
struct Words {
    key: bool,
    /// Where `recursive(…)` was written, and the types it names.
    reaching: Option<Span>,
    reached: Vec<String>,
}

/// A word or a marker the attribute does not take, refused where it was written.
struct Refusal {
    span: Span,
    reason: &'static str,
}

impl Refusal {
    /// `compile_error!("…");`, spanned where the refused word stands.
    fn expanded(&self) -> TokenStream {
        let spanned = |mut tree: TokenTree| {
            tree.set_span(self.span);
            tree
        };
        let message = TokenTree::Literal(Literal::string(self.reason));

        [
            spanned(TokenTree::Ident(Ident::new("compile_error", self.span))),
            spanned(TokenTree::Punct(Punct::new('!', Spacing::Alone))),
            spanned(TokenTree::Group(Group::new(
                Delimiter::Parenthesis,
                [spanned(message)].into_iter().collect(),
            ))),
            spanned(TokenTree::Punct(Punct::new(';', Spacing::Alone))),
        ]
        .into_iter()
        .collect()
    }
}

/// The words of `arguments`, split at their commas, and each one the attribute does not take, refused: `key`, and `recursive(…)` naming at least one type, each once.
fn words(arguments: TokenStream) -> (Words, Vec<Refusal>) {
    let mut words = Words::default();
    let mut refusals = Vec::new();
    for argument in split(arguments, ',') {
        let mut trees = argument.into_iter();
        let Some(first) = trees.next() else {
            continue;
        };
        let span = first.span();
        let refused = |reason| Refusal { span, reason };
        match (&first, trees.next(), trees.next()) {
            (TokenTree::Ident(word), None, _) if word.to_string() == "key" => match words.key {
                true => refusals.push(refused("`key` is written once")),
                false => words.key = true,
            },
            (TokenTree::Ident(word), Some(TokenTree::Group(named)), None)
                if word.to_string() == "recursive" && named.delimiter() == Delimiter::Parenthesis =>
            {
                let reached = split(named.stream(), ',')
                    .into_iter()
                    .filter(|named| !named.is_empty())
                    .map(|named| named.into_iter().collect::<TokenStream>().to_string())
                    .collect::<Vec<_>>();
                match (words.reaching, reached.is_empty()) {
                    (Some(_), _) => refusals.push(refused("`recursive(…)` is written once")),
                    (None, true) => refusals.push(refused(
                        "`recursive(…)` names the types a field marked `#[archived_recursive]` holds that no parameter of the type bounds; a type that reaches itself needs no word of its own",
                    )),
                    (None, false) => {
                        words.reaching = Some(span);
                        words.reached = reached;
                    }
                }
            }
            _ => refusals.push(refused(
                "`archived` takes `key` and `recursive(…)` alone: a type a stored table is keyed by, and the types a field marked `#[archived_recursive]` holds that no parameter bounds",
            )),
        }
    }

    (words, refusals)
}

/// `stream` cut at each `separator` outside angle brackets, which is as much of a type's grammar as telling one from the next needs.
fn split(stream: TokenStream, separator: char) -> Vec<Vec<TokenTree>> {
    let mut parts = vec![Vec::new()];
    let mut depth = 0_usize;
    for tree in stream {
        match &tree {
            TokenTree::Punct(punct) if punct.as_char() == '<' => depth += 1,
            TokenTree::Punct(punct) if punct.as_char() == '>' && depth > 0 => depth -= 1,
            TokenTree::Punct(punct) if punct.as_char() == separator && depth == 0 => {
                parts.push(Vec::new());
                continue;
            }
            _ => {}
        }
        parts
            .last_mut()
            .expect("a split holds the part it is filling")
            .push(tree);
    }

    parts
}

/// The rkyv helper clause an inert field marker stands for, `None` if this attribute is not one of ours, and its refusal where it is written otherwise than its marker takes, or where it stands on the item itself, `outermost`, and not on a field.
///
/// `group` is the bracketed body of a `#[…]`, so its first token is the attribute's name.
fn field_clause(group: &Group, outermost: bool) -> Option<Result<String, Refusal>> {
    if group.delimiter() != Delimiter::Bracket {
        return None;
    }

    let mut inner = group.stream().into_iter();
    let TokenTree::Ident(name) = inner.next()? else {
        return None;
    };
    let span = name.span();
    let refused = |reason| Some(Err(Refusal { span, reason }));

    let clause = match (name.to_string().as_str(), inner.next(), inner.next()) {
        ("archived_recursive", None, _) => RECURSIVE.to_string(),
        ("archived_skip", None, _) => "with = ::curios_archive::rkyv::with::Skip".to_string(),
        ("archived_with", Some(TokenTree::Group(adapter)), None)
            if adapter.delimiter() == Delimiter::Parenthesis && !adapter.stream().is_empty() =>
        {
            format!("with = {}", adapter.stream())
        }
        ("archived_recursive", ..) => {
            return refused("`#[archived_recursive]` takes nothing after its name");
        }
        ("archived_skip", ..) => return refused("`#[archived_skip]` takes nothing after its name"),
        ("archived_with", ..) => {
            return refused(
                "`#[archived_with(…)]` names its adapter in parentheses, and nothing after them",
            );
        }
        _ => return None,
    };

    match outermost {
        true => {
            refused("a field marker marks a field of an `archived` type, never the type itself")
        }
        false => Some(Ok(clause)),
    }
}

/// An item with this crate's field markers rewritten: whether one marked a field `archived_recursive`, and each marker refused.
struct Rewritten {
    item: TokenStream,
    recursive: bool,
    refusals: Vec<Refusal>,
}

/// Rewrite this crate's inert field markers into the rkyv helper attributes they stand for, everywhere in `item`, refusing each written otherwise than its marker takes or on the item itself.
///
/// The walk is over token trees rather than a parsed item, which is what keeps this crate free of `syn`. It can afford to be: a marker is `#` followed by a bracket group whose first token is one of three idents, and recognizing that needs no grammar. Anything else is copied through untouched, so a form this does not know is a form it cannot damage.
fn rewrite_markers(item: TokenStream) -> Rewritten {
    let mut rewritten = Rewritten {
        item: TokenStream::new(),
        recursive: false,
        refusals: Vec::new(),
    };
    rewritten.item = rewrite(item, true, &mut rewritten);

    rewritten
}

/// `stream` with each marker rewritten, what a marker marks and refuses kept in `rewritten`: `outermost` where `stream` is the item's own trees, those of its attributes and its header, outside every field.
fn rewrite(stream: TokenStream, outermost: bool, rewritten: &mut Rewritten) -> TokenStream {
    let mut trees = stream.into_iter().peekable();
    let mut kept = Vec::new();
    // Whether the field whose attributes are being read has its marker: they stand together, so anything else ends them.
    let mut marked = false;

    while let Some(tree) = trees.next() {
        // A marker is two trees — `#` and the bracket group — so it is recognized from the first and consumed as a pair.
        if let TokenTree::Punct(ref punct) = tree
            && punct.as_char() == '#'
            && let Some(TokenTree::Group(group)) = trees.peek()
            && let Some((span, clause)) =
                field_clause(group, outermost).map(|clause| (group.span(), clause))
        {
            trees.next();
            match clause {
                Ok(_) if marked => rewritten.refusals.push(Refusal {
                    span,
                    reason: "a field takes one marker, since each is an adapter and rkyv reads one at a field",
                }),
                Ok(clause) => {
                    marked = true;
                    rewritten.recursive |= clause == RECURSIVE;
                    kept.extend(
                        format!("#[rkyv({clause})]")
                            .parse::<TokenStream>()
                            .expect("the generated field attribute is well-formed"),
                    );
                }
                Err(refusal) => rewritten.refusals.push(refusal),
            }

            continue;
        }

        marked &= match &tree {
            TokenTree::Punct(punct) => punct.as_char() == '#',
            TokenTree::Group(group) => group.delimiter() == Delimiter::Bracket,
            _ => false,
        };

        // Fields live inside the item's brace group, so the walk has to descend.
        match tree {
            TokenTree::Group(group) => {
                let inner = rewrite(group.stream(), false, rewritten);
                let mut rebuilt = Group::new(group.delimiter(), inner);
                rebuilt.set_span(group.span());
                kept.push(TokenTree::Group(rebuilt));
            }
            other => kept.push(other),
        }
    }

    kept.into_iter().collect()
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
