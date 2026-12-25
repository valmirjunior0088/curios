//! A declared recursion as terms name it, and the member a folded call is a call of.

use {
    crate::{
        Build, Global, Many, RecGroup, RecMemberScopes, Scope, Term, Universes,
        instantiate_universes,
    },
    std::{
        hash::{Hash, Hasher},
        ops::ControlFlow,
        rc::Rc,
    },
};

/// A declared recursion: its group, under the universe parameters of its declaration, and the names its members are declared under, in member order.
#[derive(Debug, Clone)]
pub struct Recursion {
    names: Rc<[Global]>,
    group: RecGroup,
}

impl Recursion {
    pub fn new(names: Rc<[Global]>, group: RecGroup) -> Self {
        assert_eq!(
            names.len(),
            group.length(),
            "each member is declared under a name"
        );
        Self { names, group }
    }

    /// The names its members are declared under, in member order.
    pub fn names(&self) -> &[Global] {
        &self.names
    }

    /// Its members in order, each the name it is declared under and its scopes, a reference to a member bound and not named.
    pub fn members(&self) -> impl Iterator<Item = (&Global, &RecMemberScopes)> {
        self.names.iter().zip(self.group.iter())
    }

    /// Member `index` as its name is read, `identity` stating the declaration's own universe parameters.
    pub fn definition(&self, index: usize, identity: Universes) -> MemberDefinition {
        let named = self.at(identity);

        MemberDefinition {
            type_: named.member_type(index),
            body: named.member_body(index),
            recursion: self.clone(),
            index,
        }
    }

    /// This recursion as a term names it at `universes`, which state its declaration's scheme whole.
    pub fn at(&self, universes: Universes) -> RecursionAt {
        RecursionAt {
            recursion: self.clone(),
            universes,
        }
    }
}

/// What a member's name is read by, under its declaration's own universe parameters.
#[derive(Debug, Clone)]
pub struct MemberDefinition {
    /// Its type and its body, each reference to a member that member's name.
    pub type_: Term,
    pub body: Term,
    /// The recursion it is a member of, and its position there.
    pub recursion: Recursion,
    pub index: usize,
}

/// A declared recursion at the levels a term names it at.
///
/// **Two are one where they are named alike**: a declaration's name stands for one recursion, so the first of its names and the levels say which this is, and nothing of what it holds is compared.
#[derive(Debug, Clone)]
pub struct RecursionAt {
    recursion: Recursion,
    universes: Universes,
}

impl PartialEq for RecursionAt {
    fn eq(&self, other: &Self) -> bool {
        self.first() == other.first() && self.universes == other.universes
    }
}

impl Eq for RecursionAt {}

impl Hash for RecursionAt {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.first().hash(state);
        self.universes.hash(state);
    }
}

impl RecursionAt {
    fn first(&self) -> &Global {
        &self.recursion.names[0]
    }

    /// The names its members are declared under, in member order.
    pub fn names(&self) -> &[Global] {
        &self.recursion.names
    }

    /// The levels it is named at.
    pub fn universes(&self) -> &Universes {
        &self.universes
    }

    /// The same recursion named at `universes`.
    pub fn renamed(&self, universes: &Universes) -> Self {
        self.recursion.at(universes.clone())
    }

    /// How many members it has.
    pub fn length(&self) -> usize {
        self.recursion.names.len()
    }

    /// Whether its group states that it descends, and a call of it unfolds.
    pub fn descends(&self) -> bool {
        self.recursion.group.descends()
    }

    /// Its member `index`.
    pub fn member(&self, index: usize) -> Member {
        assert!(index < self.length(), "recursive member index in bounds");
        Member {
            recursion: self.clone(),
            index,
        }
    }

    /// Member `index`'s name at these levels: what stands for the member wherever the group binds it.
    pub fn name(&self, index: usize) -> Term {
        Term::instance(self.names()[index], self.universes.clone())
    }

    /// Member `index`'s type, each reference to a member that member's name.
    pub fn member_type(&self, index: usize) -> Term {
        self.opened(index, |member| &member.type_)
    }

    /// Member `index`'s body, each reference to a member that member's name, for a walk that reads what the bodies hold. A reduction takes [`Member::unfolding`].
    pub fn member_body(&self, index: usize) -> Term {
        self.opened(index, |member| &member.body)
    }

    /// The group at these levels, its members bound and not named, for a comparison of two of them.
    pub fn group(&self) -> RecGroup {
        self.recursion
            .group
            .try_map_members(|body| instantiate_universes(body, &self.universes))
            .expect(STATED_WHOLE)
    }

    /// Whether `term` names a member at these levels, anywhere and at any depth.
    pub fn is_named_by(&self, term: &Term) -> bool {
        term.try_instances(|instance| {
            match instance.universes == self.universes && self.names().contains(&instance.name) {
                true => ControlFlow::Break(()),
                false => ControlFlow::Continue(()),
            }
        })
        .is_break()
    }

    fn opened(&self, index: usize, part: impl FnOnce(&RecMemberScopes) -> &Scope<Many>) -> Term {
        let names = (0..self.length())
            .map(|member| self.name(member))
            .collect::<Vec<_>>();
        let refs = names.iter().collect::<Vec<_>>();
        let member = self
            .recursion
            .group
            .iter()
            .nth(index)
            .expect("recursive member index in bounds");

        part(member)
            .try_map_body(|body| instantiate_universes(body, &self.universes))
            .expect(STATED_WHOLE)
            .open(&refs)
    }
}

/// What every [`RecursionAt`] is made under ([`Recursion::at`]).
const STATED_WHOLE: &str = "a recursion is named at levels that state its scheme whole";

/// A member of a declared recursion at the levels a term names it at.
///
/// A call of one is its own weak-head normal form, whatever its arguments: plain reduction leaves it under its name, and only a demand for its value opens it ([`Member::unfolding`]). What it opens to calls the members by their names, so no reduct holds a copy of the recursion.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Member {
    recursion: RecursionAt,
    index: usize,
}

impl Member {
    /// The recursion it is a member of.
    pub fn recursion(&self) -> &RecursionAt {
        &self.recursion
    }

    /// Its position among the members.
    pub fn index(&self) -> usize {
        self.index
    }

    /// What it unfolds to: its body, where the group states that it descends, and nothing otherwise.
    pub fn unfolding(&self) -> Option<Term> {
        self.recursion
            .descends()
            .then(|| self.recursion.member_body(self.index))
    }

    /// Its type.
    pub fn type_(&self) -> Term {
        self.recursion.member_type(self.index)
    }
}
