//! Which of the terms a bound is read over are one number: each class a place, named by the first term met of it.

use {
    super::{Atom, Integral},
    crate::{ClassAsked, ClassFound, Context, Error, asked_of_atoms},
    curios_analysis::{Pairing, may_be_one},
    curios_common::recurse,
    curios_core::{Probe, Reducer, Term},
    curios_tracing::profile,
    std::collections::{BTreeSet, HashMap},
};

/// The classes a bound's atoms fall in.
#[derive(Default)]
pub struct Classes {
    /// Each class opened, at its place: the carrier and the first term met of it. One joined to a class before it keeps its place, which no atom names.
    opened: Vec<(Integral, Term)>,
    /// The class each was joined to, by their places, where it was.
    joined: HashMap<usize, usize>,
    /// The place each term was classed at.
    places: HashMap<Term, usize>,
    /// The classes a term of each key may be one with, in the order they were opened.
    keyed: HashMap<Pairing, Vec<usize>>,
}

impl Classes {
    /// The first term met of `atom`'s class.
    pub fn term(&self, atom: Atom) -> &Term {
        let (_, term) = &self.opened[atom.place()];
        term
    }

    /// The atom each of `terms` is, each beside the carrier it was read at: a term joins the first class whose first term the elaborator's conversion holds it one with, nothing committed, and otherwise opens one. A pair is asked unless the forms of the two say conversion answers no of it ([`may_be_one`]), so two quotients by two literals are never compared.
    ///
    /// **Classes an open level or sort stood between are joined in groups, whole or not at all.** Each written use of a universe-polymorphic definition takes a level of its own, so `size(xs)` written twice is two calls at two open levels, which a comparison that commits nothing holds apart ([`ClassFound::Withheld`]). Once every term is classed as it stands, each two classes withheld from each other are asked whether they would be one once their levels are joined, and those that would be link their classes into groups. A group every two of whose classes would be one is joined, and any other is left as it stands, since which of its pairs to join would be a choice. So the classes depend on no order `terms` stand in, but for which term names each.
    ///
    /// **What an earlier reading joined, and what it left apart, stands**: the groups are of the classes `terms` opened with the ones before them.
    pub fn join(
        &mut self,
        context: &mut Context,
        terms: &[(Integral, Term)],
    ) -> Result<Vec<Atom>, Error> {
        profile!("linear::classes");
        let mut withheld = Vec::new();
        for (carrier, term) in terms {
            if self.places.contains_key(term) {
                continue;
            }
            let key = Pairing::of(term);
            let mut joined = None;
            let mut beside = Vec::new();
            for place in self.candidates(key.as_ref(), *carrier) {
                let (_, first) = &self.opened[place];
                if !may_be_one(first, term) {
                    continue;
                }
                match asked(context, ClassAsked::One(first, term), term)? {
                    ClassFound::One => {
                        joined = Some(place);
                        break;
                    }
                    ClassFound::Withheld => beside.push(place),
                    ClassFound::Apart => {}
                }
            }
            let place = match joined {
                Some(place) => place,
                None => {
                    let place = self.opened.len();
                    self.opened.push((*carrier, term.clone()));
                    if let Some(key) = key {
                        self.keyed.entry(key).or_default().push(place);
                    }
                    withheld.extend(beside.into_iter().map(|before| [before, place]));
                    place
                }
            };
            self.places.insert(term.clone(), place);
        }
        self.join_groups(context, withheld)?;

        Ok(terms
            .iter()
            .map(|(carrier, term)| Atom::new(self.standing(self.places[term]), *carrier))
            .collect())
    }

    /// The place of the class the one opened at `place` stands for: its own, or the one it was joined to.
    fn standing(&self, place: usize) -> usize {
        match self.joined.get(&place) {
            Some(first) => self.standing(*first),
            None => place,
        }
    }

    /// The classes a term of `key` at `carrier` may be one with, in the order they were opened.
    fn candidates(&self, key: Option<&Pairing>, carrier: Integral) -> Vec<usize> {
        key.and_then(|key| self.keyed.get(key))
            .into_iter()
            .flatten()
            .copied()
            .filter(|place| self.opened[*place].0 == carrier && !self.joined.contains_key(place))
            .collect()
    }

    /// The classes `withheld` links two at a time joined in groups, by the rule [`Classes::join`] states.
    fn join_groups(
        &mut self,
        context: &mut Context,
        withheld: Vec<[usize; 2]>,
    ) -> Result<(), Error> {
        for links in linked(withheld) {
            let joinable = match &links[..] {
                [_] => links,
                _ => {
                    let mut joinable = Vec::new();
                    for [this, that] in links {
                        let [(_, first), (_, second)] = [&self.opened[this], &self.opened[that]];
                        let found = asked(context, ClassAsked::OnceJoined(first, second), second)?;
                        if found == ClassFound::One {
                            joinable.push([this, that]);
                        }
                    }
                    joinable
                }
            };
            for group in linked(joinable) {
                let members = group.iter().flatten().copied().collect::<BTreeSet<_>>();
                // Every two of the group's classes would be one once joined: as many links as pairs.
                if group.len() * 2 != members.len() * (members.len() - 1) {
                    continue;
                }
                let members = members.into_iter().collect::<Vec<_>>();
                let Some((&first, later)) = members.split_first() else {
                    continue;
                };
                let others = later
                    .iter()
                    .map(|&place| self.opened[place].1.clone())
                    .collect::<Vec<_>>();
                let (_, named) = &self.opened[first];
                if asked(context, ClassAsked::Joined(named, &others), named)? == ClassFound::One {
                    self.joined
                        .extend(later.iter().map(|&place| (place, first)));
                }
            }
        }
        Ok(())
    }
}

/// What the elaborator's conversion answers `question`, a judgment its hearing writes. A comparison with no value at the type level is that the two are not known to be one, and a budget that runs out refuses the declaration for `term`.
fn asked(
    context: &mut Context,
    question: ClassAsked<'_>,
    term: &Term,
) -> Result<ClassFound, Error> {
    let hearing = context.hearing();
    let found = question.put(hearing.as_deref(), &mut |question| {
        recurse(|| asked_of_atoms(context, question))
    });
    match found.probed() {
        Ok(found) => Ok(found.unwrap_or(ClassFound::Apart)),
        Err(error) => Err(Error::from_reduce(error, |refusal| {
            Error::reduce_exhausted(term.clone(), refusal)
        })),
    }
}

/// `links`, each two classes, in the groups they link: two links are in one group where a chain of links, each sharing a class with the next, runs between them.
fn linked(links: Vec<[usize; 2]>) -> Vec<Vec<[usize; 2]>> {
    let mut groups: Vec<Vec<[usize; 2]>> = Vec::new();
    for link in links {
        let (touching, apart): (Vec<_>, Vec<_>) = groups
            .into_iter()
            .partition(|group| group.iter().flatten().any(|place| link.contains(place)));
        let mut group = touching.into_iter().flatten().collect::<Vec<_>>();
        group.push(link);
        groups = apart;
        groups.push(group);
    }
    groups
}
