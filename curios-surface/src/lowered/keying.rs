//! The key a witness's signature is spelled at, read off how the declaration is written, before anything elaborates: what lets the lowering name a witness, and a question about a concept be answered the same whichever witnesses have elaborated.
//!
//! Registration reads the key again off the elaborated signature ([`HeadKey::spelled_beneath`]) and refuses a witness the two disagree on, so the reading decides only what it is certain of, and everything else is no key at all.

#[cfg(test)]
mod tests;

use {
    crate::{Lowered, Node, Transient},
    curios_common::{Plicity, recurse},
    curios_core::{Declared, Func, Global, HeadKey, Shaped, Subterm, WitnessKey},
};

/// What a name is declared as, as far as a key reads it.
pub enum KeyedAs {
    /// A type former: an inductive type, a struct or a concept.
    Former,
    /// A definition, with the body it is bound to.
    Defined(Lowered),
    /// Anything a key is not read through.
    Opaque,
}

impl KeyedAs {
    /// What a name declared as `declared` is, `body` being its body where it is a definition written on its own: a member of a recursive group is closed over its group, which a key is not read through.
    pub fn of(declared: Declared, body: Option<&Lowered>) -> Self {
        match (declared, body) {
            (declared, _) if declared.is_former() => KeyedAs::Former,
            (declared, Some(body)) if declared.is_defined() => KeyedAs::Defined(body.clone()),
            _ => KeyedAs::Opaque,
        }
    }
}

/// The reading of one unit's witness signatures.
pub struct Keying<'a> {
    /// What each name is declared as: the unit's own by its lowered form, another unit's by what it published.
    pub written: &'a dyn Fn(&Global) -> KeyedAs,
    /// The marks the concept `name` declares its parameters under, where it is one.
    pub marks: &'a dyn Fn(&Global) -> Option<Vec<Plicity>>,
}

impl Keying<'_> {
    /// The concept and the key the witness declared at `type_` is spelled at: the application its signature ends in, behind its premise telescope, read parameter by parameter. `None` where the spelling decides either of them no further than elaboration would.
    pub fn key(&self, type_: &Lowered) -> Option<(Global, WitnessKey)> {
        let Node::Core(Subterm::Apply(apply)) = &**terminal(type_) else {
            return None;
        };
        let concept = self.concept(&apply.head, &mut Vec::new())?;
        // Every parameter a key reads written, each under the mark the concept declares it by: the arguments are then those parameters in order, and nothing is left for elaboration to place or to infer. A dictionary the concept takes is no such parameter: it has no head, and a witness is declared at the one resolution finds, which its signature leaves out.
        let keyed = (self.marks)(&concept)?
            .into_iter()
            .filter(|mark| *mark != Plicity::Witness);
        if !apply.plicities().eq(keyed) {
            return None;
        }
        let heads = apply
            .params()
            .map(|param| self.head(param))
            .collect::<Option<Vec<_>>>()?;

        Some((concept, WitnessKey::from(heads)))
    }

    /// The concept `head` names: a concept's own name, or a definition bound to one and to nothing more.
    fn concept(&self, head: &Lowered, seen: &mut Vec<Global>) -> Option<Global> {
        let name = named(head)?;
        match (self.written)(&name) {
            KeyedAs::Former => (self.marks)(&name).map(|_| name),
            KeyedAs::Defined(body) if !seen.contains(&name) => {
                seen.push(name);
                self.concept(&body, seen)
            }
            KeyedAs::Defined(_) | KeyedAs::Opaque => None,
        }
    }

    /// The head `term` is spelled by: a key's, one parameter at a time. `None` where the spelling decides it no further than reduction would.
    pub fn head(&self, term: &Lowered) -> Option<HeadKey> {
        self.applied(term, 0, &mut Vec::new())
    }

    /// The head `term` is spelled by where it stands applied to `applied` arguments.
    fn applied(
        &self,
        mut term: &Lowered,
        mut applied: usize,
        seen: &mut Vec<Global>,
    ) -> Option<HeadKey> {
        loop {
            let subterm = match &**term {
                Node::Transient(Transient::Name(_)) => return self.named(term, applied, seen),
                Node::Transient(_) => return None,
                Node::Core(subterm) => subterm,
            };
            return match subterm {
                Subterm::Apply(apply) => {
                    applied += apply.arguments.len();
                    term = &apply.head;
                    continue;
                }
                Subterm::Var(_) | Subterm::Instance(_) => self.named(term, applied, seen),
                // A function applied to none of its parameters is read under its binders. Applied to every one, each written out, it is its body, read as the body stands with what is left of the arguments; applied to some of them, or past a parameter the call leaves to be inferred, it is not read.
                Subterm::Func(func) => match applied {
                    0 => self.under_binders(func),
                    _ if applied >= func.telescope.len()
                        && func
                            .plicities()
                            .iter()
                            .all(|plicity| matches!(plicity, Plicity::Explicit)) =>
                    {
                        applied -= func.telescope.len();
                        term = func.telescope.terminal();
                        continue;
                    }
                    _ => None,
                },
                _ if applied > 0 => None,
                Subterm::InductType(induct_type) => Some(HeadKey::Nominal(induct_type.name)),
                Subterm::StructType(struct_type) => Some(HeadKey::Nominal(struct_type.name)),
                Subterm::Intrinsic(intrinsic) => HeadKey::of_intrinsic(intrinsic),
                Subterm::TupleType(tuple_type) => Some(HeadKey::of_tuple_type(tuple_type)),
                _ => None,
            };
        }
    }

    /// The head the name `term` is spelled by where it stands applied to `applied` arguments: a former's own, or what the definition it is bound to is spelled by there.
    fn named(&self, term: &Lowered, applied: usize, seen: &mut Vec<Global>) -> Option<HeadKey> {
        let name = named(term)?;
        match (self.written)(&name) {
            KeyedAs::Former => Some(HeadKey::Nominal(name)),
            KeyedAs::Defined(body) if !seen.contains(&name) => {
                seen.push(name);
                recurse(|| self.applied(&body, applied, seen))
            }
            KeyedAs::Defined(_) | KeyedAs::Opaque => None,
        }
    }

    /// The head a function's body names: a type's own node, the former it applies, or the intrinsic former a definition it applies is a name for. Reduction does not descend under a binder, so a body is read as it is written, and any other definition applied there is not read through.
    fn under_binders(&self, func: &Func<Lowered>) -> Option<HeadKey> {
        let body = innermost(func);
        match body.shape()? {
            Subterm::InductType(induct_type) => Some(HeadKey::Nominal(induct_type.name)),
            Subterm::StructType(struct_type) => Some(HeadKey::Nominal(struct_type.name)),
            Subterm::Intrinsic(intrinsic) => HeadKey::of_intrinsic(intrinsic),
            Subterm::TupleType(tuple_type) => Some(HeadKey::of_tuple_type(tuple_type)),
            Subterm::Apply(_) => {
                let name = body
                    .head_name()
                    .and_then(|name| name.as_declaration().copied())?;
                match (self.written)(&name) {
                    KeyedAs::Former => Some(HeadKey::Nominal(name)),
                    KeyedAs::Defined(defined) => match defined.shape() {
                        Some(Subterm::Func(former)) => match innermost(former).shape() {
                            Some(Subterm::Intrinsic(intrinsic)) => HeadKey::of_intrinsic(intrinsic),
                            _ => None,
                        },
                        _ => None,
                    },
                    KeyedAs::Opaque => None,
                }
            }
            _ => None,
        }
    }
}

/// The body under every binder `func` and the functions it returns take.
fn innermost(func: &Func<Lowered>) -> &Lowered {
    let mut body = func.telescope.terminal();
    while let Node::Core(Subterm::Func(inner)) = &**body {
        body = inner.telescope.terminal();
    }

    body
}

/// The application a witness's lowered type ends in, behind its premise telescope.
fn terminal(mut type_: &Lowered) -> &Lowered {
    while let Node::Core(Subterm::FuncType(func_type)) = &**type_ {
        type_ = func_type.telescope.terminal();
    }

    type_
}

/// The top-level name `term` is, the universes it is instantiated at left aside.
fn named(term: &Lowered) -> Option<Global> {
    match &**term {
        Node::Core(Subterm::Var(_) | Subterm::Instance(_))
        | Node::Transient(Transient::Name(_)) => term
            .head_name()
            .and_then(|name| name.as_declaration().copied()),
        _ => None,
    }
}
