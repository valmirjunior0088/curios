//! [`Telescope`], the dependent context function types, function literals and tuple types share, and the [`Cursor`] every walk that opens one entry by entry reads it through.

use {
    crate::{
        Bound, Field, Free, Label, Labelled, Mentions, MetavarId, One, Proj, Scope, Shaped,
        Subterm, Term, Traverse, Visitor,
    },
    curios_common::Plicity,
    std::{collections::HashMap, convert::Infallible, fmt, hash::Hash, iter},
};

/// A dependent context: a chain of entries, each a type under a mark, where each `Cons` tail is a one-binder [`Scope`], so every later entry — and the final `Done` payload — may mention the binders before it. Function types, function literals, and tuple types all reuse it and differ only in the payload: a `Term` (the return type or body) for Π/λ, `()` for Σ, where the fields themselves are the point.
///
/// **A member's mark is its entry's.** How a member binds — plain, implicit or witness — is stated here and nowhere beside the telescope, so no walk can pair a member with another's mark. The mark is part of the telescope's identity, compared and hashed with the entry's type: two function types differing in a mark alone are two types. A tuple type and an index telescope are built all-plain ([`Telescope::build`]), since their members are always written.
///
/// **A telescope states its width.** Each `Cons` carries how many entries the telescope it heads holds ([`Width`]), stated as it is built out of the width of the telescope it holds, so [`Telescope::len`] reads it, and no telescope states a width its spine does not have: a `Cons` is built here alone ([`Telescope::cons`]), and a reader elsewhere passes over the count. It stands on the telescope and not on the formers that hold one, so every reader of a width reads it, and no sequence's length is stated beside the sequence.
#[curios_archive::archived(recursive(T::Place))]
pub enum Telescope<B, T: Shaped = Term> {
    Done(Box<B>),
    Cons(
        Plicity,
        T,
        #[archived_recursive] Scope<One, Telescope<B, T>, T::Place>,
        Width,
    ),
}

/// How many entries a telescope holds from the `Cons` that carries it: built only beside the `Cons` it counts ([`Telescope::cons`]), out of the count of the telescope that `Cons` holds.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Width(u32);

impl<T: Shaped, B: Bound<T>> Telescope<B, T> {
    /// Build an all-plain telescope from `(binder, type)` entries in written order: [`Telescope::build_marked`] with every member explicit, which is what a tuple type, an index telescope and a function over written arguments alone are.
    pub fn build<I, E, N>(entries: I, body: B) -> Self
    where
        I: IntoIterator<Item = (N, E)>,
        E: Into<T>,
        N: Labelled<T::Place>,
    {
        Self::build_marked(
            entries
                .into_iter()
                .map(|(binder, ty)| (Plicity::Explicit, binder, ty)),
            body,
        )
    }

    /// Build a telescope from `(mark, binder, type)` entries in written order — written order mirrors telescope order — closing each entry once over the binders before it and the payload over all of them.
    ///
    /// This is the telescope a right fold reaches by closing each entry's scope over everything after it, reached in one walk per entry. The fold closes everything after an entry at every entry, so it walks the tail once per binder: quadratic in a telescope's length, and cubic in the elaborator's, whose entry types carry metavariable spines as long as the binders before them.
    pub fn build_marked<I, E, N>(entries: I, body: B) -> Self
    where
        I: IntoIterator<Item = (Plicity, N, E)>,
        E: Into<T>,
        N: Labelled<T::Place>,
    {
        let entries = entries
            .into_iter()
            .map(|(mark, binder, ty)| (mark, binder, ty.into()))
            .collect::<Vec<(Plicity, N, T)>>();
        // Each entry closes over the binders before it, a prefix of one list, so a name's places in it are looked up once for all of them where a capture would search each prefix at each occurrence. Beneath `count` one-binder scopes the nearest binder is index 0, so a name stands for the last of its places before the entry, at that many binders from it.
        let mut places = HashMap::<Free, Vec<usize>>::new();
        for (place, (_, binder, _)) in entries.iter().enumerate() {
            places.entry(binder.local()).or_default().push(place);
        }
        let place = |count: usize| {
            let places = &places;
            move |name: &Free| {
                let places = places.get(name)?;
                let nearest = places[..places.partition_point(|&place| place < count)].last()?;
                Some(count - 1 - nearest)
            }
        };
        let mut oldest = vec![u64::MAX];
        for (_, binder, _) in &entries {
            let before = *oldest.last().expect("seeded with the oldest of no binder");
            oldest.push(before.min(binder.local().index()));
        }
        let closed =
            |value: &T, count: usize| T::captured(value, count, oldest[count], place(count));

        let mut telescope = Telescope::done(T::captured(
            &body,
            entries.len(),
            oldest[entries.len()],
            place(entries.len()),
        ));

        for (index, (mark, binder, ty)) in entries.iter().enumerate().rev() {
            let ty = match index {
                0 => ty.clone(),
                _ => closed(ty, index),
            };

            telescope = Telescope::cons(
                *mark,
                ty,
                Scope {
                    arity: One,
                    labels: Some(vec![Label::of(binder)]),
                    body: Box::new(telescope),
                },
            );
        }

        telescope
    }

    /// A [`Cursor`] at this telescope's first entry: how every walk that opens a telescope entry by entry reads it.
    pub fn cursor(&self) -> Cursor<'_, B, T> {
        Cursor {
            at: self,
            args: Vec::new(),
        }
    }

    /// Each entry's type, opened at every argument before it, handed to `visit`, and then the payload opened at all of them.
    ///
    /// `visit` is handed the entry's position, its binder's hint and its type, and returns the argument that binder opens at: what a caller elaborated against the type — a dependent tuple, a telescope of arguments whose later types name earlier ones — or a fresh variable it minted from the hint to walk under the binder.
    pub fn walk_producing<F, E>(&self, mut visit: F) -> Result<(Vec<T>, B), E>
    where
        F: FnMut(usize, Option<&str>, T) -> Result<T, E>,
    {
        let mut cursor = self.cursor();

        while let Some(Entry {
            hint, domain: ty, ..
        }) = cursor.entry()
        {
            let arg = visit(cursor.args().len(), hint, ty)?;
            cursor.advance(arg);
        }

        let body = cursor.body().expect("a cursor past every entry");
        Ok((cursor.into_args(), body))
    }

    /// This telescope with `f` applied to its final payload, every binder as it stands. The payload keeps its de Bruijn structure, so `f` must not disturb loose indices ([`Scope::map_body`]).
    pub fn map_terminal(&self, f: impl FnOnce(&B) -> B) -> Self {
        self.rebuilt(f)
    }

    /// The type of the entry at `index` as written, beneath the binders of the entries before it, which it is not opened at: for a reader that instantiates or opens that entry alone. `None` past the last entry.
    pub fn entry_type(&self, index: usize) -> Option<&T> {
        let mut at = self;
        for _ in 0..index {
            match at {
                Telescope::Cons(_, _, rest, ..) => at = &rest.body,
                Telescope::Done(_) => return None,
            }
        }
        match at {
            Telescope::Cons(_, ty, ..) => Some(ty),
            Telescope::Done(_) => None,
        }
    }

    /// The entries alone, ending in nothing: what a reader of the binders takes, the payload beneath them left unread.
    pub fn prefix(&self) -> Telescope<(), T> {
        self.rebuilt(|_| ())
    }
}

impl<B, T: Shaped> Telescope<B, T> {
    pub fn done(body: B) -> Self {
        Telescope::Done(body.into())
    }

    /// The entry `type_` under `mark` ahead of `rest`, counting one more entry than `rest` holds.
    pub fn cons(mark: Plicity, type_: T, rest: Scope<One, Telescope<B, T>, T::Place>) -> Self {
        let width = u32::try_from(rest.body.len() + 1).expect("telescope width exhausted");
        Telescope::Cons(mark, type_, rest, Width(width))
    }

    /// This telescope with each entry's type through `entry`, in order, and then its payload through `terminal`, every mark and label as it stands: down the spine in a loop and back up it in another, so its length is no depth. Neither is opened, so each must leave loose indices as they are ([`Scope::map_body`]).
    pub fn try_rebuilt<C, E>(
        &self,
        mut entry: impl FnMut(&T) -> Result<T, E>,
        terminal: impl FnOnce(&B) -> Result<C, E>,
    ) -> Result<Telescope<C, T>, E> {
        let mut entries = Vec::with_capacity(self.len());
        let mut current = self;
        let body = loop {
            match current {
                Telescope::Done(body) => break terminal(body)?,
                Telescope::Cons(mark, ty, rest, ..) => {
                    entries.push((*mark, entry(ty)?, rest.labels.clone()));
                    current = &rest.body;
                }
            }
        };

        Ok(entries
            .into_iter()
            .rev()
            .fold(Telescope::done(body), |rest, (mark, ty, labels)| {
                Telescope::cons(
                    mark,
                    ty,
                    Scope {
                        arity: One,
                        labels,
                        body: Box::new(rest),
                    },
                )
            }))
    }

    /// [`Telescope::try_rebuilt`] with every entry as it stands and a payload nothing refuses.
    fn rebuilt<C>(&self, terminal: impl FnOnce(&B) -> C) -> Telescope<C, T> {
        let Ok(rebuilt) = self.try_rebuilt(
            |ty| Ok::<_, Infallible>(ty.clone()),
            |body| Ok(terminal(body)),
        );

        rebuilt
    }

    /// How many entries it holds, as its head states ([`Width`]).
    pub fn len(&self) -> usize {
        match self {
            Telescope::Done(_) => 0,
            Telescope::Cons(.., Width(width)) => *width as usize,
        }
    }

    pub fn is_empty(&self) -> bool {
        matches!(self, Telescope::Done(_))
    }

    /// The final payload beneath every binder, without opening the telescope or substituting for any of its bound variables.
    pub fn terminal(&self) -> &B {
        let mut current = self;
        loop {
            match current {
                Telescope::Done(body) => return body,
                Telescope::Cons(_, _, rest, ..) => current = &rest.body,
            }
        }
    }

    /// The binder hint at each position (`""` when unnamed), walking the spine without opening — names are structural, no substitution needed. The labels a tuple type's fields compare by; a report naming a binder reads [`Telescope::hints`].
    pub fn labels(&self) -> Vec<&str> {
        self.hints()
            .into_iter()
            .map(Option::unwrap_or_default)
            .collect()
    }

    /// Each member's mark and binder hint, in order, read off the spine where it stands: what a reader that looks for one member walks, where listing them all would cost every member.
    pub fn members(&self) -> impl Iterator<Item = (Plicity, Option<&'static str>)> + '_ {
        let mut current = self;
        iter::from_fn(move || match current {
            Telescope::Cons(mark, _, rest, ..) => {
                current = &rest.body;
                Some((*mark, rest.first_hint()))
            }
            Telescope::Done(_) => None,
        })
    }

    /// The binder hint at each position, `None` where the binder has no name.
    pub fn hints(&self) -> Vec<Option<&str>> {
        let mut out = Vec::new();
        let mut cur = self;
        while let Telescope::Cons(_, _, rest, ..) = cur {
            out.push(rest.first_hint());
            cur = &rest.body;
        }
        out
    }

    /// Each member's mark, in order, walking the spine without opening.
    pub fn marks(&self) -> Vec<Plicity> {
        let mut out = Vec::new();
        let mut cur = self;
        while let Telescope::Cons(mark, _, rest, ..) = cur {
            out.push(*mark);
            cur = &rest.body;
        }
        out
    }

    /// Whether each member binds a proof, in order, as the telescope's declaration stated when it was published ([`Scope::binds_proof`]).
    pub fn proofs(&self) -> Vec<bool> {
        let mut out = Vec::new();
        let mut cur = self;
        while let Telescope::Cons(_, _, rest, ..) = cur {
            out.push(rest.binds_proof(0));
            cur = &rest.body;
        }
        out
    }

    /// This telescope with each member stating whether it binds a proof, one answer per member in order, every type, mark and hint left as it is.
    pub fn with_proofs(self, proofs: &[bool]) -> Self {
        assert_eq!(
            proofs.len(),
            self.len(),
            "one answer per member of the telescope"
        );
        let mut entries = Vec::with_capacity(proofs.len());
        let mut current = self;
        let body = loop {
            match current {
                Telescope::Done(body) => break body,
                Telescope::Cons(mark, ty, rest, ..) => {
                    let Scope {
                        arity,
                        labels,
                        body,
                    } = rest;
                    entries.push((mark, ty, arity, labels));
                    current = *body;
                }
            }
        };

        entries.into_iter().zip(proofs).rev().fold(
            Telescope::Done(body),
            |rest, ((mark, ty, arity, labels), proof)| {
                let scope = Scope {
                    arity,
                    labels,
                    body: Box::new(rest),
                };

                Telescope::cons(mark, ty, scope.with_proofs(&[*proof]))
            },
        )
    }

    /// Whether `other` states the same marks in the same order, read off the two spines: what a function type's identity asks of two telescopes before a domain is compared.
    pub fn same_marks(&self, other: &Self) -> bool {
        let (mut this, mut that) = (self, other);
        loop {
            match (this, that) {
                (Telescope::Cons(left, _, rest, ..), Telescope::Cons(right, _, others, ..)) => {
                    if left != right {
                        return false;
                    }
                    this = &rest.body;
                    that = &others.body;
                }
                (Telescope::Done(_), Telescope::Done(_)) => return true,
                _ => return false,
            }
        }
    }

    /// The mark of the member at `index`, or `None` past the last.
    pub fn mark(&self, index: usize) -> Option<Plicity> {
        let mut cur = self;
        for _ in 0..index {
            match cur {
                Telescope::Cons(_, _, rest, ..) => cur = &rest.body,
                Telescope::Done(_) => return None,
            }
        }
        match cur {
            Telescope::Cons(mark, ..) => Some(*mark),
            Telescope::Done(_) => None,
        }
    }

    /// This telescope under `marks`, one per member in order, every type and binder left as it is: how a caller that built its entries plain states what each binds as.
    pub fn with_marks(self, marks: &[Plicity]) -> Self {
        assert_eq!(
            marks.len(),
            self.len(),
            "one mark per member of the telescope"
        );
        let mut entries = Vec::with_capacity(marks.len());
        let mut current = self;
        let body = loop {
            match current {
                Telescope::Done(body) => break body,
                Telescope::Cons(_, ty, rest, ..) => {
                    entries.push((ty, rest.labels));
                    current = *rest.body;
                }
            }
        };

        entries.into_iter().zip(marks).rev().fold(
            Telescope::Done(body),
            |rest, ((ty, labels), mark)| {
                Telescope::cons(
                    *mark,
                    ty,
                    Scope {
                        arity: One,
                        labels,
                        body: Box::new(rest),
                    },
                )
            },
        )
    }

    /// Replace the display hints along the spine, leaving each binder's identity alone. Pure metadata: the de Bruijn structure is untouched and no occurrence changes what it refers to — this restores source labels after a rebuild that had to re-mint its binders (tuple-type labels are part of the type's identity and the target of `.label` resolution, so they must survive elaboration verbatim).
    pub fn relabel(self, labels: &[&str]) -> Self {
        let mut entries = Vec::new();
        let mut labels = labels.iter();
        let mut current = self;
        let body = loop {
            match current {
                Telescope::Done(body) => break body,
                Telescope::Cons(mark, ty, rest, ..) => {
                    let label = labels.next().expect("relabel arity");
                    let labels = rest
                        .labels
                        .as_ref()
                        .map(|labels| labels.iter().map(|each| each.relabelled(label)).collect());
                    entries.push((mark, ty, labels));
                    current = *rest.body;
                }
            }
        };

        entries
            .into_iter()
            .rev()
            .fold(Telescope::Done(body), |rest, (mark, ty, labels)| {
                Telescope::cons(
                    mark,
                    ty,
                    Scope {
                        arity: One,
                        labels,
                        body: Box::new(rest),
                    },
                )
            })
    }
}

impl<T: Shaped, B: Bound<T>> Telescope<B, T> {
    pub fn open(&self, args: &[&T]) -> B {
        assert!(
            self.len() == args.len(),
            "telescope arity mismatch in `open`: expected {}, got {}",
            self.len(),
            args.len()
        );

        let mut cursor = self.cursor();
        for &arg in args {
            cursor.advance(arg.clone());
        }
        cursor.body().expect("a cursor past every entry")
    }

    /// Open the leading binders at successive `params` — one binder per param — returning the residual telescope. Every caller's telescope leads with the type parameters (struct fields and inductive indices follow them), so a telescope that runs out early is an invariant violation.
    pub fn open_params(self, params: &[T]) -> Telescope<B, T> {
        let mut cursor = self.cursor();
        for param in params {
            assert!(
                cursor.entry().is_some(),
                "telescope must lead with its parameters"
            );
            cursor.advance(param.clone());
        }
        cursor.rest()
    }

    /// Open the telescope across `args`, invoking `f(arg, ty)` at each binder with its type opened at the args before it, and return the final `Done` body. The walk is infallible; the error type `E` belongs to the callback.
    pub fn walk<F, E>(self, args: &[T], mut f: F) -> Result<B, E>
    where
        F: FnMut(usize, &T, &T) -> Result<(), E>,
    {
        assert!(
            self.len() == args.len(),
            "telescope arity mismatch in `walk`: expected {}, got {}",
            self.len(),
            args.len()
        );

        self.walk_producing(|index, _, ty| {
            f(index, &args[index], &ty)?;
            Ok(args[index].clone())
        })
        .map(|(_, body)| body)
    }

    /// The type at `index`, with each preceding binder opened at `sub` of its position. The general form; a field telescope read from a value wants [`Telescope::field_type_from`] instead.
    ///
    /// Only the type read is opened, and `sub` is asked only of a binder it names, where it names it: the entries before it are stepped past unread, so reading one entry costs that entry and the walk to it, whatever the telescope holds before it.
    pub fn nth<F>(&self, index: usize, mut sub: F) -> Option<T>
    where
        F: FnMut(usize) -> T,
    {
        Some(
            self.entry_type(index)?
                .instantiate_by(index, |delta| sub(index - 1 - delta)),
        )
    }
}

impl<B: Bound> Telescope<B> {
    /// The type of the slot `field` reads off `value`: every field before it is opened at its own projection off `value`, read as `field` reads its own — a tuple's slot, or the same structure's — so a field type that names an earlier field names *that value's* earlier field rather than a loose binder, and names it as a projection written there is elaborated. `None` for a slot past the telescope, and for a written form, which reads none yet.
    ///
    /// This is the one answer to "what type does this projection of `value` have", and every site that asks — inference, sorting, conversion, witness resolution, a method's elaboration and erasure — reaches it through here. Re-deriving it anywhere else is how two readings drift: one restating a field's written type in a scope binding no sibling is well-formed only while no field telescope is dependent.
    pub fn field_type_from(&self, value: &Term, field: &Field) -> Option<Term> {
        self.field_type_beneath(&[], value, field)
    }

    /// [`Telescope::field_type_from`] for a field telescope standing beneath `outer` binders more, opened at `outer`, outermost first: a structure's fields read off its arity's payload at its parameters, the one field read opened and no other.
    pub fn field_type_beneath(&self, outer: &[Term], value: &Term, field: &Field) -> Option<Term> {
        let index = field.slot();

        Some(open_field(
            self.entry_type(index)?,
            index,
            outer,
            value,
            field,
        ))
    }
}

/// `written`, the type of the field at `index` of a field telescope beneath `outer` binders, opened: each field before it at its projection off `value`, read as `field` reads its own, and each outer binder at `outer`, outermost first. A field type that names an earlier field names *that value's* earlier field rather than a loose binder, and the projection is asked of a field only where the type names it.
pub fn open_field(
    written: &Term,
    index: usize,
    outer: &[Term],
    value: &Term,
    field: &Field,
) -> Term {
    let count = outer.len();

    written.instantiate_by(index + count, |delta| match delta.checked_sub(index) {
        None => Term::from(Subterm::Proj(Proj {
            head: value.clone(),
            field: field.beside(index - 1 - delta),
        })),
        Some(beyond) => outer[count - 1 - beyond].clone(),
    })
}

/// A position inside a [`Telescope`]: every entry before it opened at the argument its binder was given, and everything from it on left untouched until it is read.
///
/// Opening a telescope a binder at a time rewrites everything after that binder at each step, which is quadratic in its length, and cubic in the elaborator's, whose entry types carry metavariable spines naming every binder before them. A cursor remembers the arguments instead and opens only what is read: an entry's type at every argument so far, in one walk of that entry, and the payload once, at the end. Every walk that opens a telescope entry by entry reads it through one, which is what keeps a telescope's cost its size rather than its size times its binders.
pub struct Cursor<'a, B: Bound<T>, T: Shaped = Term> {
    at: &'a Telescope<B, T>,
    /// The arguments opened so far, outermost first.
    args: Vec<T>,
}

impl<'a, T: Shaped, B: Bound<T>> Cursor<'a, B, T> {
    /// The arguments opened so far, outermost first.
    pub fn args(&self) -> &[T] {
        &self.args
    }

    pub fn into_args(self) -> Vec<T> {
        self.args
    }

    /// Whether every entry has been passed.
    pub fn is_done(&self) -> bool {
        matches!(self.at, Telescope::Done(_))
    }

    /// The entry at this position, read whole off the one `Cons` that holds it; `None` once every entry is passed.
    pub fn entry(&self) -> Option<Entry<'_, 'a, B, T>> {
        match self.at {
            Telescope::Done(_) => None,
            Telescope::Cons(mark, ty, rest, ..) => Some(Entry {
                mark: *mark,
                hint: rest.first_hint(),
                domain: self.opened(ty),
                link: Link {
                    link: rest,
                    args: &self.args,
                },
            }),
        }
    }

    /// What the scope remembers of the binder at this position, for a caller that renders it; `None` at the end, or for a scope built without labels.
    pub fn label(&self) -> Option<&'a Label<T::Place>> {
        match self.at {
            Telescope::Cons(_, _, rest, ..) => rest.label(0),
            Telescope::Done(_) => None,
        }
    }

    /// Whether the binder at this position binds a proof — see [`Scope::binds_proof`]; `false` once every entry is passed.
    pub fn binds_proof(&self) -> bool {
        self.label().is_some_and(Label::binds_proof)
    }

    /// Step past the entry at this position, opening its binder at `arg`. Stepping past the end is a caller's arity bug.
    pub fn advance(&mut self, arg: T) {
        match self.at {
            Telescope::Cons(_, _, rest, ..) => {
                self.at = &rest.body;
                self.args.push(arg);
            }
            Telescope::Done(_) => panic!("a cursor advanced past the end of its telescope"),
        }
    }

    /// The payload opened at every argument, once every entry is passed; `None` before.
    pub fn body(&self) -> Option<B> {
        match self.at {
            Telescope::Done(body) => Some(self.opened(body)),
            Telescope::Cons(..) => None,
        }
    }

    /// What remains from this position, as a telescope opened at every argument so far — for a caller that hands the rest on rather than reading it entry by entry. It costs the remainder's whole size, which is why reading through [`Cursor::entry`] is preferred.
    pub fn rest(&self) -> Telescope<B, T> {
        self.opened(self.at)
    }

    /// `value` opened at every argument so far.
    fn opened<V: Bound<T>>(&self, value: &V) -> V {
        opened_at(&self.args, value)
    }

    /// Whether anything after the entry at this position names its binder. Read off the unopened remainder, which opening earlier binders does not change.
    pub fn binder_used(&self) -> bool {
        match self.at {
            Telescope::Cons(_, _, rest, ..) => rest.uses(0),
            Telescope::Done(_) => false,
        }
    }
}

/// `value` opened at every one of `args`, a cursor's, kept outermost first. Beneath `j` one-binder scopes the nearest binder is index 0, so the instantiation reads the arguments innermost first, off the list as it is kept rather than off a copy of it, which would cost every argument at every entry read.
fn opened_at<T: Shaped, V: Bound<T>>(args: &[T], value: &V) -> V {
    let count = args.len();
    value.instantiate_by(count, |delta| args[count - 1 - delta].clone())
}

/// The entry at a [`Cursor`]'s position, read whole: every reader takes the parts it wants of the one answer, so none reads two and holds that the second is there.
pub struct Entry<'c, 'a, B: Bound<T>, T: Shaped = Term> {
    pub mark: Plicity,
    /// The hint of the entry's binder.
    pub hint: Option<&'a str>,
    /// The entry's type, opened at every argument so far.
    pub domain: T,
    /// What follows the entry beneath its binder.
    pub link: Link<'c, 'a, B, T>,
}

/// What follows an entry beneath its binder, as the entry's cursor holds it: opened where it is asked for, since opening it costs the remainder's whole size.
pub struct Link<'c, 'a, B: Bound<T>, T: Shaped = Term> {
    link: &'a Scope<One, Telescope<B, T>, T::Place>,
    args: &'c [T],
}

impl<T: Shaped, B: Bound<T>> Link<'_, '_, B, T> {
    /// The link opened at every argument its cursor was given so far: what a reader takes where a later domain's shape depends on an earlier argument.
    pub fn opened(&self) -> Scope<One, Telescope<B, T>, T::Place> {
        opened_at(self.args, self.link)
    }
}
/// A walk that can step past its current binder at a fresh variable: a [`Cursor`], or two cursors in [`Lockstep`]. What a checker's "mint the binder, assume it, step past it" encapsulates, so one helper serves both shapes.
pub trait Advance<T: Shaped = Term> {
    /// The hint of the binder about to be stepped past, which a fresh binder is named after.
    fn hint(&self) -> Option<&str>;

    /// What the scope remembers of the binder about to be stepped past — its hint, and where its declaration wrote it — or `None` for a scope built without labels.
    fn label(&self) -> Option<&Label<T::Place>>;

    /// Step past the current binder, opening it at `arg`.
    fn advance(&mut self, arg: T);

    /// Step past the current binder at a fresh one `fresh` mints from its hint, and hand that binder back — so a binder is always named after the entry it stands for.
    fn advance_fresh(&mut self, fresh: impl FnOnce(Option<&str>) -> Free) -> Free {
        let binder = fresh(self.hint());
        self.advance(T::binder(&binder));
        binder
    }

    /// [`Advance::advance_fresh`] handing `fresh` the binder's label whole, so a binder opened from a written one is minted from its hint and its place together, and never from one without the other.
    fn advance_labelled(&mut self, fresh: impl FnOnce(Option<&Label<T::Place>>) -> Free) -> Free {
        let binder = fresh(self.label());
        self.advance(T::binder(&binder));
        binder
    }
}

impl<T: Shaped, B: Bound<T>> Advance<T> for Cursor<'_, B, T> {
    fn hint(&self) -> Option<&str> {
        match self.at {
            Telescope::Cons(_, _, rest, ..) => rest.first_hint(),
            Telescope::Done(_) => None,
        }
    }

    fn label(&self) -> Option<&Label<T::Place>> {
        Cursor::label(self)
    }

    fn advance(&mut self, arg: T) {
        Cursor::advance(self, arg);
    }
}

/// Two telescopes walked binder for binder at one shared argument per position, so both dependent tails speak of the same variable — how a comparison or a check lines a telescope up against another. The left one names the binders.
pub struct Lockstep<'a, B: Bound<T>, T: Shaped = Term> {
    left: Cursor<'a, B, T>,
    right: Cursor<'a, B, T>,
}

/// Where a [`Lockstep`] stands: at a pair of entries, past both telescopes with their payloads, or at a length mismatch.
pub enum Step<'a, B, T: Shaped = Term> {
    Entries {
        hint: Option<&'a str>,
        left: T,
        right: T,
    },
    Bodies(B, B),
    Mismatch,
}

impl<'a, T: Shaped, B: Bound<T>> Lockstep<'a, B, T> {
    pub fn new(left: &'a Telescope<B, T>, right: &'a Telescope<B, T>) -> Self {
        Self {
            left: left.cursor(),
            right: right.cursor(),
        }
    }

    /// Both entry types at this position, each opened at every shared argument so far, or both payloads once both telescopes are passed, or `Mismatch` when one ends first.
    pub fn step(&self) -> Step<'a, B, T> {
        match (self.left.entry(), self.right.entry()) {
            (
                Some(Entry {
                    hint, domain: left, ..
                }),
                Some(Entry { domain: right, .. }),
            ) => Step::Entries { hint, left, right },
            (None, None) => Step::Bodies(
                self.left.body().expect("a cursor past every entry"),
                self.right.body().expect("a cursor past every entry"),
            ),
            _ => Step::Mismatch,
        }
    }

    /// Whether the left binder at this position binds a proof, the left one naming the binders ([`Cursor::binds_proof`]).
    pub fn binds_proof(&self) -> bool {
        self.left.binds_proof()
    }
}

impl<T: Shaped, B: Bound<T>> Advance<T> for Lockstep<'_, B, T> {
    fn hint(&self) -> Option<&str> {
        Advance::hint(&self.left)
    }

    fn label(&self) -> Option<&Label<T::Place>> {
        Advance::label(&self.left)
    }

    fn advance(&mut self, arg: T) {
        self.left.advance(arg.clone());
        self.right.advance(arg);
    }
}

impl<B: Bound> Telescope<B> {
    /// Whether any metavariable in this telescope — its entries' types and whatever its terminal holds ([`Bound::any_term`]) — satisfies `pred`, short-circuiting on the first hit.
    pub fn any_metavar<F: FnMut(MetavarId) -> bool>(&self, pred: &mut F) -> bool {
        self.any_term(&mut |term| term.any_metavar(pred))
    }
}

impl<B: fmt::Debug, T: Shaped + fmt::Debug> fmt::Debug for Telescope<B, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Telescope::Done(body) => f.debug_tuple("Done").field(body).finish(),
            Telescope::Cons(mark, ty, rest, ..) => f
                .debug_tuple("Cons")
                .field(mark)
                .field(ty)
                .field(rest)
                .finish(),
        }
    }
}

impl<B: Clone, T: Shaped + Clone> Clone for Telescope<B, T> {
    fn clone(&self) -> Self {
        self.rebuilt(B::clone)
    }
}

impl<B: PartialEq, T: Shaped + PartialEq> PartialEq for Telescope<B, T> {
    fn eq(&self, other: &Self) -> bool {
        let (mut this, mut that) = (self, other);
        loop {
            match (this, that) {
                (Telescope::Cons(ma, ta, ra, ..), Telescope::Cons(mb, tb, rb, ..)) => {
                    if ma != mb || ta != tb {
                        return false;
                    }
                    this = &ra.body;
                    that = &rb.body;
                }
                (Telescope::Done(a), Telescope::Done(b)) => return a == b,
                _ => return false,
            }
        }
    }
}

impl<B: Eq, T: Shaped + Eq> Eq for Telescope<B, T> {}

impl<B: Hash, T: Shaped + Hash> Hash for Telescope<B, T> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        let mut current = self;
        loop {
            match current {
                Telescope::Done(body) => {
                    state.write_u8(0);
                    return body.hash(state);
                }
                Telescope::Cons(mark, ty, rest, ..) => {
                    state.write_u8(1);
                    mark.hash(state);
                    ty.hash(state);
                    rest.arity.hash(state);
                    current = &rest.body;
                }
            }
        }
    }
}

/// All three derivations walk the spine in a loop rather than one native frame per parameter.
///
/// A telescope's length is its written arity, and "written depth is a bound the default stack tolerates" is an assumption this crate does not make for `Let` spines either — `Visit::enter_scope`/`Visit::leave_scope` exist for exactly this shape. Recursion here would be invisible in authored signatures and unbounded in generated ones.
impl<T: Shaped, U: Shaped, B: Traverse<T, U>> Traverse<T, U> for Telescope<B, T> {
    type Into = Telescope<B::Into, U>;

    fn traverse<V: Visitor<T, U>>(&self, visit: &mut V) -> Telescope<B::Into, U> {
        // Each entry type is visited under the binders declared *before* it, so a link's own binders are entered after its type and retracted in the reverse order on the way back up — which is the bracket [`Visitor::scope`] keeps, without its native frame.
        let mut entries = Vec::new();
        let mut current = self;
        let body = loop {
            match current {
                Telescope::Cons(mark, ty, rest, ..) => {
                    visit.cross(&rest.labels);
                    entries.push((
                        *mark,
                        visit.term(ty),
                        visit.labels(&rest.labels),
                        rest.arity(),
                    ));
                    visit.enter_scope(rest.arity());
                    current = rest.body();
                }
                Telescope::Done(body) => break body.traverse(visit),
            }
        };

        entries.into_iter().rev().fold(
            Telescope::Done(body.into()),
            |rest, (mark, ty, labels, arity)| {
                visit.leave_scope(arity);
                Telescope::cons(
                    mark,
                    ty,
                    Scope {
                        arity: One,
                        labels,
                        body: Box::new(rest),
                    },
                )
            },
        )
    }
}

impl<T: Shaped, B: Bound<T>> Bound<T> for Telescope<B, T> {
    /// Each entry's type, then what the terminal holds: a loop down the chain rather than a native frame per link.
    fn any_term(&self, pred: &mut dyn FnMut(&T) -> bool) -> bool {
        let mut current = self;
        loop {
            match current {
                Telescope::Cons(_, ty, rest, ..) => {
                    if pred(ty) {
                        return true;
                    }
                    current = rest.body();
                }
                Telescope::Done(body) => return body.any_term(pred),
            }
        }
    }

    /// `saturating_sub` is monotone, so it distributes over `max` — which is what lets the nested `max(ty.reach(), rest.reach())` be flattened into one pass that discounts each entry by the binders standing before it.
    fn reach(&self) -> usize {
        let (mut reach, mut depth) = (0, 0);
        let mut current = self;
        loop {
            match current {
                Telescope::Cons(_, ty, rest, ..) => {
                    reach = reach.max(ty.reach().saturating_sub(depth));
                    depth += rest.arity();
                    current = rest.body();
                }
                Telescope::Done(body) => {
                    return reach.max(body.reach().saturating_sub(depth));
                }
            }
        }
    }

    fn mentions(&self) -> Mentions {
        let mut sets = Vec::new();
        let mut current = self;
        loop {
            match current {
                Telescope::Cons(_, ty, rest, ..) => {
                    sets.push(ty.mentions());
                    current = rest.body();
                }
                Telescope::Done(body) => {
                    sets.push(body.mentions());
                    return Mentions::union(sets);
                }
            }
        }
    }

    fn has_metavar(&self) -> bool {
        let mut current = self;
        loop {
            match current {
                Telescope::Cons(_, ty, rest, ..) => match ty.has_metavar() {
                    true => return true,
                    false => current = rest.body(),
                },
                Telescope::Done(body) => return body.has_metavar(),
            }
        }
    }

    fn has_universe_meta(&self) -> bool {
        let mut current = self;
        loop {
            match current {
                Telescope::Cons(_, ty, rest, ..) => match ty.has_universe_meta() {
                    true => return true,
                    false => current = rest.body(),
                },
                Telescope::Done(body) => return body.has_universe_meta(),
            }
        }
    }
}
