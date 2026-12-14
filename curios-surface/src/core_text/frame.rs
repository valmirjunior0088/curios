//! The frame a render threads, and the pieces every node's writer is written with: a child term behind the one guarded door, the shown tree's own nodes, a call's and a family's arguments under their marks, a telescope's parameters, a literal's text.

use {
    crate::{
        Blank, CoreForm, CoreValue, Decorated, DecoratorField, ELIDED_LITERAL_CHARACTERS,
        FuncParam, FuncTypeParam, Literal, Minting, Name, Numeral, Occurrence, Operand, Pattern,
        Printable, ProofLiteral, Radix, Rendered, Shown, Slot, Spelling, StrLit, core_written,
        member_binder,
    },
    curios_common::{Plicity, Qualifier, is_identifier_char, recurse},
    curios_core::{Argument, Cursor, Free, Global, Intrinsic, Label, One, Scope, Subterm, Two},
    curios_num::Natural,
    std::{marker::PhantomData, rc::Rc},
};

/// What an elided subterm prints as: no token of the language, so no reader takes an elided print for the term.
pub const ELIDED: &str = "…";

/// The state a recursive print call threads: the render-constant [`Spelling`] and the render's [`Minting`], and the dialect of the tree it builds — a shown one, or Curios/Core's own where a reader reads the tree back.
pub struct Frame<'a, D: Rendered = Shown> {
    pub spelling: &'a Rc<Spelling>,
    pub mint: &'a Minting,
    /// The dialect of the tree the render builds; [`Frame::new`] makes a frame, holding Curios/Core's own tree to Curios/Core proper.
    pub dialect: PhantomData<fn() -> D>,
}

impl<D: Rendered> Clone for Frame<'_, D> {
    fn clone(&self) -> Self {
        *self
    }
}

impl<D: Rendered> Copy for Frame<'_, D> {}

impl<'a, D: Rendered> Frame<'a, D> {
    /// A render's frame over `spelling` and `mint`. Curios/Core's own tree is written in Curios/Core proper, which is all it holds.
    pub fn new(spelling: &'a Rc<Spelling>, mint: &'a Minting) -> Self {
        assert!(
            D::leave().is_some() || spelling.writes_core_text(),
            "Curios/Core's own tree is written in Curios/Core proper"
        );
        Self {
            spelling,
            mint,
            dialect: PhantomData,
        }
    }

    /// The label the next binder this render opens is printed under ([`Minting::label`]).
    pub fn label<P: Copy>(&self, label: Option<&Label<P>>) -> Free {
        self.mint.label(label)
    }

    /// Every binder of a scope, labelled in order.
    pub fn labels<'b, P: Copy + 'b>(
        &self,
        binders: impl Iterator<Item = Option<&'b Label<P>>>,
    ) -> Vec<Free> {
        binders.map(|label| self.label(label)).collect()
    }

    /// Open a one-binder scope under a minted label.
    pub fn open_one<T: Printable>(&self, scope: Scope<One, T, T::Place>) -> (Free, T) {
        let only = self.label(scope.label(0));
        let body = scope.open(&[&T::free_var(&only)]);

        (only, body)
    }

    /// Open a two-binder scope under minted labels.
    pub fn open_two<T: Printable>(&self, scope: Scope<Two, T, T::Place>) -> ((Free, Free), T) {
        let fst = self.label(scope.label(0));
        let snd = self.label(scope.label(1));
        let body = scope.open(&[&T::free_var(&fst), &T::free_var(&snd)]);

        ((fst, snd), body)
    }

    /// A declaration as this render names it ([`Spelling::symbol`]): a witness by its identity where it is spelled so, and every other name as the path it is spelled by.
    pub fn global(&self, name: &Global) -> crate::Term<D> {
        let spelled = self.spelling.symbol(name);
        match name {
            Global::Witness(id) if spelled == id.to_string() => core_form(CoreForm::Witness(*id)),
            _ => word(spelled),
        }
    }

    /// A variable by the word its binder is printed under.
    pub fn variable(&self, label: &Free) -> crate::Term<D> {
        word(self.spelling.label(label))
    }

    /// The leave to write a reader's spelling, where this render writes one: Curios/Core proper holds none, and neither does a tree a reader reads back, whatever spelling it is handed.
    pub fn reader(&self) -> Option<D::Leave> {
        match self.spelling.writes_core_text() {
            true => None,
            false => D::leave(),
        }
    }
}

/// A child tree.
///
/// Every recursive call of the modules that write a node goes through here, which is what makes this the one place the descent needs guarding: building a term's tree is a recursive function over a recursive structure, so it descends as deep as the term — and a diagnostic that cannot be printed is worse than no diagnostic, since it aborts the compiler while it is trying to *report* something else. [`recurse`] is what makes that depth affordable. Laying the tree out and running the document stay iterative in the printer, for the same reason at a different layer.
///
/// **And the one place a render is bounded.** A term is a graph and its print is that graph's tree: a type sixty lines of `let` built, each naming the one before it twice, has sixty-one nodes and a print no report survives writing. So a report builds a bounded number of children, the bound its [`Minting`] sets, and shows what is left as `…`: an elided report is still a report. Curios/Core a reader reads back is written whole, as Curios/Core's own tree ([`Spelling::written_whole`](crate::Spelling::written_whole)), which has no `…` to write: an elided text reads back as no term. The shown tree a rename's dry run builds for it elides nothing either, so the two meet the same binders.
///
/// **And the one place a node met again is named**, under [`Spelling::with_sharing`]: its first occurrence under `#{share = k}` and each later one as `#{shared = k} _`, which is not descended into ([`Occurrence`]).
pub fn sub<T: Printable, D: Rendered>(term: T, frame: Frame<'_, D>) -> crate::Term<D> {
    if let Some(leave) = D::leave()
        && !frame.spelling.writes_whole()
        && frame.mint.elides(&term)
    {
        return tree(crate::Subterm::Form(D::elided(leave)));
    }

    match frame.mint.occurrence(&term, frame.spelling) {
        Occurrence::Written => recurse(|| core_written(term, frame)),
        Occurrence::Named(key) => named(key, recurse(|| core_written(term, frame))),
        Occurrence::Again(key) => {
            decorated_operand(vec![("shared", shared_key(key))], Operand::Placeholder)
        }
    }
}

/// `written` named `key`: the field joins the decorator `written` is under, where it is under one, since a node's fields are stated together.
fn named<D: Rendered>(key: u64, written: crate::Term<D>) -> crate::Term<D> {
    if let crate::Subterm::Form(form) = written.as_subterm()
        && let Some(CoreForm::Decorated(Decorated { fields, operand })) = D::form_core(form)
    {
        let mut fields = fields.clone();
        fields.extend(decoration_fields(vec![("share", shared_key(key))]));
        return core_form(CoreForm::Decorated(Decorated {
            fields,
            operand: operand.clone(),
        }));
    }

    decorated(vec![("share", shared_key(key))], written)
}

/// A shared node's key, as a decorator writes it.
fn shared_key<D: Rendered>(key: u64) -> CoreValue<D> {
    value(numeral(key))
}

/// `node` as a tree.
pub fn tree<D: Rendered>(node: crate::Subterm<D>) -> crate::Term<D> {
    crate::Term::from(node)
}

/// A form of Curios/Core, as a tree.
pub fn core_form<D: Rendered>(form: CoreForm<D>) -> crate::Term<D> {
    tree(crate::Subterm::Form(D::core(form)))
}

/// A token as the shown spelling writes it, which no grammar reads.
pub fn verbatim<D: Rendered>(leave: D::Leave, text: impl Into<String>) -> crate::Term<D> {
    tree(crate::Subterm::Form(D::spelled(leave, text.into())))
}

/// The name `text` spells: a path where every segment of it is a word, absolute where it leads with `/`, and a spelled token where it is not one. A tree a reader reads back holds no such token, so a text that is no path of words is refused there as the compiler's own fault.
pub fn word<D: Rendered>(text: impl Into<String>) -> crate::Term<D> {
    let text = text.into();
    let absolute = text.starts_with('/');
    let segments = text
        .trim_start_matches('/')
        .split('/')
        .map(str::to_string)
        .collect::<Vec<_>>();
    let words = segments.iter().all(|segment| {
        !segment.is_empty()
            && segment != "_"
            && !segment.starts_with(|character: char| character.is_ascii_digit())
            && segment.chars().all(is_identifier_char)
    });
    match words {
        true => tree(crate::Subterm::Name(Name::new(
            absolute,
            Qualifier::from(segments),
        ))),
        false => match D::leave() {
            Some(leave) => verbatim(leave, text),
            None => panic!("Curios/Core names `{text}`, which no reader reads as a name"),
        },
    }
}

/// The unsigned numeral nobody wrote that spells `magnitude`, at its natural width.
pub fn numeral<D: Rendered>(magnitude: impl Into<Natural>) -> crate::Term<D> {
    written_numeral(Numeral::Natural(magnitude.into()))
}

/// The numeral nobody wrote that spells `value`, at its natural width: unsigned for a natural, and signed for an integer.
pub fn written_numeral<D: Rendered>(value: Numeral) -> crate::Term<D> {
    tree(crate::Subterm::NumLit(crate::NumLit {
        value,
        radix: Radix::Dec(0),
    }))
}

/// A numeral in hexadecimal, at `digits` digits.
pub fn hexadecimal<D: Rendered>(magnitude: impl Into<Natural>, digits: usize) -> crate::Term<D> {
    tree(crate::Subterm::NumLit(crate::NumLit {
        value: Numeral::Natural(magnitude.into()),
        radix: Radix::Hex(digits),
    }))
}

/// A string literal of `text`, a program's sugar.
pub fn string<D: Rendered>(leave: D::Leave, text: impl Into<String>) -> crate::Term<D> {
    tree(crate::Subterm::ProofLiteral(D::sugar(
        leave,
        ProofLiteral::Str(StrLit::line(text)),
    )))
}

/// `head` called over `arguments`.
pub fn call<D: Rendered>(
    head: crate::Term<D>,
    arguments: Vec<crate::Argument<D>>,
) -> crate::Term<D> {
    tree(crate::Subterm::Apply(crate::Apply { head, arguments }))
}

/// One argument under `plicity`.
pub fn argument<D: Rendered>(plicity: Plicity, term: crate::Term<D>) -> crate::Argument<D> {
    crate::Argument { term, plicity }
}

/// Each of `terms` as an argument under no mark.
pub fn explicit<D: Rendered>(terms: Vec<crate::Term<D>>) -> Vec<crate::Argument<D>> {
    terms
        .into_iter()
        .map(|term| argument(Plicity::Explicit, term))
        .collect()
}

/// `head` called over `terms`, each under no mark.
pub fn called<D: Rendered>(head: crate::Term<D>, terms: Vec<crate::Term<D>>) -> crate::Term<D> {
    call(head, explicit(terms))
}

/// One field a decorator sets: its Core label and the value it is set to.
pub type Decoration<D = Shown> = (&'static str, CoreValue<D>);

/// A term as a decorator's field holds one.
pub fn value<D: Rendered>(term: crate::Term<D>) -> CoreValue<D> {
    CoreValue::Term(term)
}

/// A word as a decorator's field holds one, `Hole`.
pub fn word_value<D: Rendered>(text: impl Into<String>) -> CoreValue<D> {
    value(word(text))
}

/// A truth value as a decorator's field holds one, `true`.
pub fn truth_value<D: Rendered>(truth: bool) -> CoreValue<D> {
    value(tree(crate::Subterm::Literal(Literal::Bool(truth))))
}

/// A text as a decorator's field holds one, `"x"`: a binder's or a field's name, a host's function.
pub fn text_value<D: Rendered>(text: impl Into<String>) -> CoreValue<D> {
    CoreValue::Text(StrLit::line(text))
}

/// A variant of Core's that holds fields, as a decorator's field holds one: its word where it states none, and each it states between braces after it otherwise, `Implicit { callee = …, position = 0 }`.
pub fn record<D: Rendered>(name: &str, fields: Vec<Decoration<D>>) -> CoreValue<D> {
    match fields.is_empty() {
        true => word_value(name),
        false => CoreValue::Variant {
            name: crate::Label::from(name),
            fields: decoration_fields(fields),
        },
    }
}

/// A struct-valued field's value: the fields of it that differ from the template's, between braces.
pub fn nested<D: Rendered>(fields: Vec<Decoration<D>>) -> CoreValue<D> {
    CoreValue::Fields(decoration_fields(fields))
}

/// A list-valued field's value: its entries between brackets.
pub fn bracketed<D: Rendered>(entries: Vec<CoreValue<D>>) -> CoreValue<D> {
    CoreValue::List(entries)
}

/// The fields a decorator states, each by its label.
pub fn decoration_fields<D: Rendered>(fields: Vec<Decoration<D>>) -> Vec<DecoratorField<D>> {
    fields
        .into_iter()
        .map(|(label, value)| DecoratorField {
            label: crate::Label::from(label),
            value,
        })
        .collect()
}

impl<D: Rendered> Frame<'_, D> {
    /// Whether this render writes Curios/Core proper, every field stated, or its reader's spelling.
    pub fn core_text(&self) -> bool {
        self.reader().is_none()
    }

    /// What a whole write states beside a binder's word of the label Core keeps for it, by the name the label gives it: that it binds a proof, each where the label says so. Nothing in any other render, which names a binder by its word alone.
    pub fn label_fields<P: Copy>(&self, label: Option<&Label<P>>) -> Vec<DecoratorField<D>> {
        let Some(label) = label.filter(|_| self.spelling.writes_whole()) else {
            return Vec::new();
        };
        let mut fields = Vec::new();
        if label.binds_proof() {
            fields.push(("proof", truth_value(true)));
        }

        decoration_fields(fields)
    }

    /// `node` under a decorator setting each of `fields` in Curios/Core proper, and `node` as it stands in a reader's spelling, which writes no decorator, or where it sets none.
    pub fn decorated(&self, fields: Vec<Decoration<D>>, node: crate::Term<D>) -> crate::Term<D> {
        match self.core_text() && !fields.is_empty() {
            true => decorated(fields, node),
            false => node,
        }
    }
}

/// `node` under a decorator setting each of `fields`.
pub fn decorated<D: Rendered>(fields: Vec<Decoration<D>>, node: crate::Term<D>) -> crate::Term<D> {
    decorated_operand(fields, Operand::Term(node))
}

/// `operand` under a decorator setting each of `fields`: a term, or `_` or `?`, which stand nowhere else.
pub fn decorated_operand<D: Rendered>(
    fields: Vec<Decoration<D>>,
    operand: Operand<D>,
) -> crate::Term<D> {
    core_form(CoreForm::Decorated(Decorated {
        fields: decoration_fields(fields),
        operand,
    }))
}

pub fn label_terms<T: Printable>(binders: &[Free]) -> Vec<T> {
    binders.iter().map(T::free_var).collect()
}

/// A call's arguments, each under its mark.
pub fn call_arguments<T: Printable, D: Rendered>(
    arguments: Vec<Argument<T>>,
    frame: Frame<'_, D>,
) -> Vec<crate::Argument<D>> {
    arguments
        .into_iter()
        .map(|each| argument(each.plicity, sub(each.term, frame)))
        .collect()
}

/// The arguments of a call as the surface writes them: the implicit ones under their mark, then the written ones.
pub fn marked_arguments<T: Printable, D: Rendered>(
    implicits: Vec<T>,
    explicits: Vec<T>,
    frame: Frame<'_, D>,
) -> Vec<crate::Argument<D>> {
    implicits
        .into_iter()
        .map(|term| argument(Plicity::Implicit, sub(term, frame)))
        .chain(
            explicits
                .into_iter()
                .map(|term| argument(Plicity::Explicit, sub(term, frame))),
        )
        .collect()
}

/// A nominal type's arguments from position `offset` of its declaration on, each marked as the declaration marks it.
pub fn nominal_arguments<T: Printable, D: Rendered>(
    group: Vec<T>,
    marks: Option<&[Plicity]>,
    offset: usize,
    frame: Frame<'_, D>,
) -> Vec<crate::Argument<D>> {
    group
        .into_iter()
        .enumerate()
        .map(|(index, each)| {
            let mark = match marks {
                Some(marks) => *marks
                    .get(offset + index)
                    .expect("a declaration marks every argument of its former"),
                None => Plicity::Explicit,
            };

            argument(mark, sub(each, frame))
        })
        .collect()
}

/// A function type's parameters from `cursor` on, each written into `params` in order, then its output — every entry type under the binders before it, and a witness binder's node in scope for everything after it (axis (h)).
pub fn parameter_types<T: Printable, D: Rendered>(
    mut cursor: Cursor<'_, T, T>,
    plicities: &[Plicity],
    frame: Frame<'_, D>,
    params: &mut Vec<FuncTypeParam<D>>,
) -> crate::Term<D> {
    let Some(curios_core::Entry { domain: ty, .. }) = cursor.entry() else {
        return sub(cursor.body().expect("a cursor past every entry"), frame);
    };
    let raw = cursor.label();
    let label = frame.label(raw);
    let core = frame.label_fields(raw);
    let plicity = *plicities
        .get(cursor.args().len())
        .expect("a telescope marks every binder");
    // A hintless binder is compiler-minted (an anonymous parameter), so its label appears only when the rest of the telescope references it — `(B) -> C` renders as written, not `(#6577: B) -> C`.
    let named = match raw {
        Some(name) => name.hint().is_some() || cursor.binder_used(),
        None => false,
    };
    let typed = sub(ty.clone(), frame);
    let slot = params.len();
    params.push(FuncTypeParam {
        plicity,
        binder: None,
        type_: typed,
    });
    cursor.advance(T::free_var(&label));

    let output = parameter_types(cursor, plicities, frame, params);

    let word = named.then(|| frame.spelling.label(&label).into());
    params[slot].binder = member_binder(plicity, core, word);
    output
}

/// A lambda's parameters from `cursor` on, each written into `params`, then its body — a witness binder's node in scope for the body (axis (h)). A lambda's witness member is `use _`, as the surface writes it, and keeps a name only where the body still refers to it by one resolution would not restore: a term no source spells, shown as it is rather than with a reference to nothing. In Curios/Core proper each parameter states its domain, under the parameters before it: a reader leaves a lambda's domains to its type, and Curios/Core leaves nothing to an elaborator.
pub fn lambda_parameters<T: Printable, D: Rendered>(
    mut cursor: Cursor<'_, T, T>,
    plicities: &[Plicity],
    minting: Frame<'_, D>,
    params: &mut Vec<FuncParam<D>>,
) -> crate::Term<D> {
    let Some(entry) = cursor.entry() else {
        return sub(cursor.body().expect("a cursor past every entry"), minting);
    };
    let label = minting.label(cursor.label());
    let core = minting.label_fields(cursor.label());
    let plicity = *plicities
        .get(cursor.args().len())
        .expect("a telescope marks every binder");
    let annotation = match minting.reader() {
        Some(leave) => D::omitted(leave),
        None => D::stated(sub(entry.domain, minting)),
    };
    // Asked before the cursor moves past the binder it asks about.
    let used = cursor.binder_used();
    let named = label.hint().is_some() || used;
    let spelled = minting.spelling.label(&label);
    let slot = params.len();
    params.push(FuncParam {
        plicity,
        pattern: Pattern::Wildcard(Blank::default()),
        annotation,
    });
    cursor.advance(T::free_var(&label));

    let output = lambda_parameters(cursor, plicities, minting, params);
    let named = match plicity == Plicity::Witness {
        true => used,
        false => named,
    };

    params[slot].pattern = Slot::of(core, named.then(|| crate::Label::from(spelled))).into();
    output
}

/// A certified string as the literal it stands for — `"body"` in place of the struct over its bytes and the proof certifying them (axis (f)). `None` unless the spelling was told which declaration that is and the head is it, and `None` for a `Str` whose bytes are not one constant — a concatenation, a slice, a binder's — or are not text, each of which has nothing shorter to say than its own spelling.
pub fn string_literal<T: Printable, D: Rendered>(
    name: &Global,
    fields: &[T],
    spelling: &Rc<Spelling>,
) -> Option<crate::Term<D>> {
    // Curios/Core writes the structure, a string being a program's sugar.
    let leave = D::leave()?;
    if spelling.string_declaration() != Some(name) {
        return None;
    }

    let Some(Subterm::Intrinsic(Intrinsic::Bytes(packed))) = fields.first()?.shape() else {
        return None;
    };

    let text = String::from_utf8(packed.to_bytes()).ok()?;

    // A diagnostic quoting a page of text whole says nothing a prefix does not, and a report is where this spelling is read: the rest is counted rather than shown.
    let shown = text.chars().count();
    if shown > ELIDED_LITERAL_CHARACTERS {
        let head: String = text.chars().take(ELIDED_LITERAL_CHARACTERS).collect();
        return Some(verbatim(
            leave,
            format!(
                "\"{}…\" ({} more characters)",
                escaped(&head),
                shown - ELIDED_LITERAL_CHARACTERS
            ),
        ));
    }

    Some(string(leave, text))
}

/// A string's characters under the surface's escapes, so a rendered literal reads back as the one it came from.
pub fn escaped(text: &str) -> String {
    text.chars()
        .map(|character| match character {
            '\\' => "\\\\".to_string(),
            '"' => "\\\"".to_string(),
            '\n' => "\\n".to_string(),
            '\t' => "\\t".to_string(),
            '\r' => "\\r".to_string(),
            other => other.to_string(),
        })
        .collect()
}
