//! The document type: what to emit, as data, plus the iterative destructor its depth demands.

use std::{mem, ops::Range};

/// How a wrapping sequence lays out each item after choosing its gap.
#[derive(Clone, Copy)]
pub enum FillStyle {
    /// Items are indivisible and render flat.
    Atomic,
    /// Items retain their own layout choices.
    Structural,
}

/// One item of a wrapping sequence, with its boundary policy in a broken layout.
pub struct FillItem {
    pub printer: Printer,
    /// Adjacent compact items may share a line; a noncompact item stands apart when its enclosing group breaks.
    pub compact: bool,
}

/// A pretty-printing document: what to emit, as data.
///
/// # Why this is an enum and not a closure
///
/// A document made of nested closures would run each child inside its parent's stack frame, so printing would recurse as deep as the document nests and a deep enough term would abort the compiler instead of printing. A diagnostic that cannot be printed is worse than no diagnostic, and no reduction budget can prevent it, because depth is not steps.
///
/// As data, the document is walked by [`run_printer`](crate::run_printer)'s explicit stack and nests without bound. No derives: `Debug`, `Clone`, and `PartialEq` would each walk the tree recursively and overflow on the documents this type exists to print.
pub enum Printer {
    /// Literal text. Newlines inside it arm the pending-indent logic, so a multi-line literal indents correctly under [`indent`](crate::indent).
    Text(String),
    /// Literal text that names something: emitted exactly as [`Printer::Text`], and additionally reported — with the output range it landed on — to a renderer collecting names through [`render_annotated`](crate::render_annotated), so a consumer can attach a link to a name without re-lexing the text. Every other renderer treats it as text, and it measures as text.
    ///
    /// `written` is the byte range of the original the name was read from, where it was read from one: what tells a consumer which written name this is, so it can ask the compilation what that name resolved to rather than resolve the text again.
    Named {
        text: String,
        written: Option<Range<usize>>,
    },
    /// Literal text that is one of the language's words: emitted exactly as [`Printer::Text`], and reported as a word to a renderer collecting annotations through [`render_annotated`](crate::render_annotated), so a consumer paints the words a printer wrote by what the printer knew of them — a name spelled as a word stays a name — without re-lexing the text. Every other renderer treats it as text, and it measures as text.
    Word(String),
    /// Emitted in order.
    Concat(Vec<Printer>),
    /// Emitted one indentation level deeper.
    Indent(Box<Printer>),
    /// A hanging block: its lines after its first one indentation level deeper where something is already written on the line it is reached on, and at that line's indentation where it begins the line.
    Hang(Box<Printer>),
    /// Emitted flat on the line it is reached on where the whole of its flat form fits the room left there, and otherwise broken on a line of its own: where something is already written on the line, a newline and the document one indentation level deeper; at the start of a line, the document as it stands. Whole is what sets it apart from a [`Printer::Group`], which asks of its first line alone: a newline it writes or a mandatory break breaks it at any width. The fits scan measures it as a nested group, so a group holding one renders flat only where it fits flat too, and one holding a mandatory break never does.
    OwnLineIfBroken(Box<Printer>),
    /// A layout choice point: `flat` when the enclosing [`Printer::Group`] renders on one line, a newline (plus pending indentation) when it breaks — or unconditionally when no group encloses it, since the top of a document is broken context. `hard` marks a mandatory break: it always emits a newline, and the fits scan fails on it, so no group containing one ever renders flat.
    Line { flat: String, hard: bool },
    /// The width-adaptive *sequence*: its items are laid out left to right, and each gap independently becomes a space or a newline according to whether the item after it still fits the line.
    ///
    /// A [`Printer::Group`] is all-or-nothing — when its flat form does not fit, every [`Printer::Line`] inside it breaks — which is right for a structure whose parts belong on separate lines once any of them does. It is wrong for a run of short interchangeable items: a twenty-name import does not fit on one line, so a group puts each name on a line of its own and spends twenty lines on what two would hold. Each item carries its own separator, so this variant inserts only the gap and never invents punctuation. Its style decides whether items render flat or retain their own layout choices.
    ///
    /// The gaps are decided while printing. An atomic fill can wrap under a flat group; a structural fill must fit in full for that group to stay flat, so its enclosing expression can break when the run needs more than one line. In a broken layout, structural items share a line only when both are compact.
    Fill {
        items: Vec<FillItem>,
        style: FillStyle,
    },
    /// The width-adaptive unit: renders flat — every enclosed [`Printer::Line`] as its flat spelling — when its flat form fits the room left on the line, and broken otherwise. Nested groups measured inside a fitting parent render flat with it; under a broken parent each decides for itself. With no width configured every group fits.
    ///
    /// `within` holds the group to a span of columns, where it is held to one: its line's text, from where it begins past the indentation to the group's end. Past that span it renders broken however much room the line has left, and so does the group nearest around it, which puts it on a line of its own where it is measured again; a group around that one is decided by the room alone. A width-free rendering holds nothing to it, as it holds every group flat.
    Group {
        inner: Box<Printer>,
        within: Option<usize>,
    },
    /// Mode-dependent text that is *not* itself a break point: `flat` under a fitting group, `broken` under a broken one. The formatter's broken-only trailing comma is `IfBreak { flat: "", broken: "," }`. Measured at its flat spelling, so it never breaks a group by itself.
    IfBreak { flat: String, broken: String },
    /// A zero-width note that the document holds its original up to this offset, for a renderer following that text — see [`Original`](crate::Original).
    ///
    /// The renderer finds its own way through the original, a character at a time, and needs no note to do it. This is for the one place it cannot: where the document spells something another way than it was written — a literal respelled from its value — the characters stop agreeing and the renderer waits, and the note at the far end of what was respelled is where it picks the text up again. Emits nothing and measures as nothing, so a document carrying none renders as it would without them.
    Mark(usize),
    /// A zero-width note that a part a renderer reports begins here, closed by the next [`Printer::Closes`] not closing one opened inside it: [`render_annotated`](crate::render_annotated) reports what lies between as an [`Annotated::Part`](crate::Annotated::Part), from its first character written, so the indentation of the line it opens on is no part of it. Every other renderer passes over it.
    Opens,
    /// A zero-width note that the part the innermost [`Printer::Opens`] still open began ends here.
    Closes,
    /// A zero-width note that the members of a block end here, for a renderer following an original — see [`Original`](crate::Original). A comment written past the last member and before the closer is due by now, and takes its line here, at the members' indentation, where it would otherwise wait for the closer and take the closer's. Emits nothing and measures as nothing.
    Ends,
}

impl Printer {
    /// This document, taken out, an empty text left in its place.
    ///
    /// Shared by [`run_printer`](crate::run_printer) and [`Drop`], which both need to descend without moving a field out of a type that has a destructor.
    pub(crate) fn take(&mut self) -> Printer {
        mem::replace(self, Printer::Text(String::new()))
    }

    /// Whether this node's children are already gone, so dropping it cannot reach another node.
    fn is_dismantled(&self) -> bool {
        match self {
            Printer::Text(_)
            | Printer::Named { .. }
            | Printer::Word(_)
            | Printer::Mark(_)
            | Printer::Opens
            | Printer::Closes
            | Printer::Ends => true,
            Printer::Concat(parts) => parts.is_empty(),
            Printer::Fill { items, .. } => items.is_empty(),
            Printer::Indent(inner)
            | Printer::Hang(inner)
            | Printer::OwnLineIfBroken(inner)
            | Printer::Group { inner, .. } => matches!(**inner, Printer::Text(_)),
            Printer::Line { .. } => true,
            Printer::IfBreak { .. } => true,
        }
    }
}

/// Dismantled with an explicit stack, for the reason the type exists.
///
/// A document nests as deep as the term it prints, and the *derived* drop recurses one native frame per level — so a document deep enough to need an iterative [`run_printer`](crate::run_printer) would abort while being freed instead; `a_deep_document_is_freed_without_recursing` drops one 100 000 deep.
impl Drop for Printer {
    fn drop(&mut self) {
        // The base case is "already dismantled", not "is a leaf", and the difference is not cosmetic: taking a node's children leaves a husk that is still a `Concat` or an `Indent`, so a check for `Text` alone sends every husk back through here to make another husk, forever.
        if self.is_dismantled() {
            return;
        }

        let mut pending = Vec::from([self.take()]);

        while let Some(mut printer) = pending.pop() {
            match &mut printer {
                Printer::Text(_) | Printer::Named { .. } | Printer::Word(_) => {}
                Printer::Concat(parts) => {
                    pending.extend(mem::take(parts));
                }
                Printer::Fill { items, .. } => {
                    pending.extend(mem::take(items).into_iter().map(|item| item.printer));
                }
                Printer::Indent(inner)
                | Printer::Hang(inner)
                | Printer::OwnLineIfBroken(inner)
                | Printer::Group { inner, .. } => pending.push(inner.take()),
                Printer::Line { .. } => {}
                Printer::IfBreak { .. } => {}
                Printer::Mark(_) | Printer::Opens | Printer::Closes | Printer::Ends => {}
            }
            // `printer` is dismantled now, so its own drop returns at once.
        }
    }
}
