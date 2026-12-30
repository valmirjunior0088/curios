//! One item at a time judged over the environment it is lent, and the names that stand so far.
//!
//! This is the whole of what the certifier is asked. Whoever has a module hands its items here in an order, each to be judged ([`Standing::judge`]) or kept on the word of an earlier judgment ([`Standing::keep`]), and lends what the judged and the kept ones stand at ([`Environment`]). What a declaration is stored as, that an earlier build judged one, and what was read of which are the lender's to know, and nothing here asks.
//!
//! # What stands is held in one order
//!
//! **Every name an item reaches stood before it, whether its verdict is made or kept.** A judgment is answered nothing of a name that does not stand, whatever the environment would say of it, and a verdict is kept only where each name its item reaches stands, read off the item ([`Items::reached`]). What a judgment reads it comes to through what its item reaches, and through what that reached in its turn. So no two declarations rest on each other: `a : P := b` kept and `b : P := a` made anew would each be right of the other's word, and `P` may since have become `False`. The names are all that is held for it, by this module alone, and nobody is asked what was read.
//!
//! A name of a unit in scope stands on the word of the walk that accepted the unit whole, which the environment gives ([`Environment::believed`]), asked of the names a judgment meets and of no other, so a program does not pay for the library's names.
//!
//! # A name is one declaration
//!
//! A judgment is about what a name means when it is made, and every pass files a declaration under its name. So an item that declares a name that stands is refused for it and judged no further, whatever it declares there: no comparison decides that two declarations under one name are one. What names it is judged against the declaration that stood first.
//!
//! # A refused item is read on, and rests nothing
//!
//! An item its judgment refuses stands at its declared type with its real body, so each item after it is judged against exactly what it would have been judged against had nothing been refused, and the refusals of a module are every item's own. It vouches for nothing: no verdict on an item that reaches one is kept. One may be kept that comes to it through an item judged since, and the module is refused all the same. An item refused before it is judged, for a name declared twice, for what its own terms say ([`at_the_boundary`]) or for a name nothing answers for, stands at nothing, and what names it is refused in turn.

#[cfg(test)]
mod tests;

use {
    super::{
        Body, Certifier, CheckedGroup, Declared, Environment, Error, Signature, Stated,
        check_case_counts, check_definition, check_entrypoint, check_foreign, check_induct_decl,
        check_rec_group, check_struct_decl, define_as_stated, define_member, recursion_of,
        stated_entrypoint, stated_marks, universe_verdict, unstated_entry,
    },
    curios_core::{
        Bound, Build, Cases, Declarations, Definition, Enter, Entrypoint, Field, Foreign, Global,
        InductDecl, InductType, Instance, Item, Items, Level, Made, Match, Notation, Probe, Proj,
        StructDecl, StructType, Subterm, Term, Unfinished, Variance, open_quality,
        rewrite_universe_levels, unfinished_of, universe_metas,
    },
    curios_rules::{
        Analyzed, PositivityRefusal, definition_applications, group_applications,
        positivity_vectors, variance_vectors,
    },
    curios_tracing::profile,
    std::collections::{BTreeMap, BTreeSet, HashSet},
};

/// The span the certifier opens over each item it judges, grouped by the item.
pub const CERTIFY_DECLARATION: &str = "certify_declaration";

/// One refusal the certifier reached.
///
/// **Not one per item, and not always an item.** A declaration is judged several ways, so one failing two of them yields two verdicts; and a registry entry is refused under its own name, which is no item of [`Declarations::items`]. A caller counting these against `items.len()` is comparing two different rosters.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Refusal {
    /// What failed: an item, or the registry entry a declaration pass refused — a recursive group is named by its first member, since a group is checked and refused as a unit. `None` is the entrypoint expression, which has no name to export.
    pub name: Option<Global>,
    pub error: Error,
}

impl Refusal {
    /// The refusal as a reader is told it, written by `notation` ([`Error::rendered`]), and, where the declaration was refused at one assignment of the sorts it leaves to its caller, the type `declarations` holds under the verdict's name restated at that assignment.
    pub fn rendered(&self, declarations: &Declarations, notation: &dyn Notation) -> String {
        let stated = match (&self.error, self.name) {
            (Error::AtSorts { .. }, Some(name)) => declared_type(declarations, name),
            _ => None,
        };

        self.error.rendered_stating(stated.as_ref(), notation)
    }

    /// What the refusal is about, as a reader names it, or `None` where it is about no declaration: a declaration by its path, and a witness, which has none a program writes, by the type it is declared at, written by `notation` as the elaborator's refusals name one.
    pub fn named(&self, declarations: &Declarations, notation: &dyn Notation) -> Option<String> {
        let name = self.name?;
        let witness = match name {
            Global::Witness(_) => declared_type(declarations, name),
            Global::Authored(_) => None,
        };

        Some(match witness {
            Some(type_) => format!("the witness of `{}`", notation.term(&type_)),
            None => format!("`{}`", name.faithful()),
        })
    }
}

/// The type `name` is declared at among `declarations`' items.
fn declared_type(declarations: &Declarations, name: Global) -> Option<Term> {
    declarations
        .items
        .iter()
        .flat_map(Item::definitions)
        .find(|definition| definition.name == name)
        .map(|definition| definition.type_)
}

/// How a judgment is made: what it may spend, and by which certifier.
#[derive(Clone, Copy)]
pub struct Making<'m> {
    /// The reduction allowance each judgment gets.
    pub budget: u64,
    /// The certifier one judgment is made by, over the budget and the environment it is handed: one to an item, so nothing a judgment remembers outlives it.
    pub certifier: &'m dyn for<'e> Fn(u64, &'e dyn Environment) -> Certifier<'e>,
}

impl Making<'static> {
    /// Each judgment within `budget`, heard by nobody.
    pub fn within(budget: u64) -> Self {
        Self {
            budget,
            certifier: &|budget, lent| Certifier::over(budget, lent),
        }
    }
}

/// The names that stand so far. See the module documentation.
#[derive(Default)]
pub struct Standing {
    /// The names of each item accepted or kept, and each name of a unit in scope a kept verdict read.
    accepted: HashSet<Global>,
    /// The names of each item its judgment refused: read by the items after it, and reached by none whose verdict is kept.
    refused: HashSet<Global>,
}

/// An item as the certifier judged it.
pub struct Judged {
    /// The item, with what the certifier states of it in place of what it said (`certifier::stating`): which binders and payloads bind a proof, which names are proofs, and the sort a type-valued definition's value inhabits.
    pub item: Item,
    /// What each name it declares stands at.
    pub declared: BTreeMap<Global, Declared>,
    /// Whether its judgment withdrew a refused arm, of a member or of any reading beside it: a reader of the item asks its arms where it did.
    pub withdrew: bool,
}

/// Why an item is not accepted.
pub struct Refused {
    pub refusals: Vec<Refusal>,
    /// What the item stands at all the same, for the items after it: `None` where it was refused before it was judged, and stands at nothing.
    pub stands: Option<Box<Judged>>,
}

/// The term a program closes with, as the certifier judged it.
pub struct Closed {
    /// The term and its type, with what the certifier states of their binders.
    pub entrypoint: Entrypoint,
    /// Whether judging it withdrew a refused arm.
    pub withdrew: bool,
}

impl Closed {
    /// The term, and the type it was judged at.
    pub fn stated(&self) -> (&Term, &Term) {
        let type_ = self
            .entrypoint
            .type_
            .as_ref()
            .expect("a closing term that states no type is refused");

        (&self.entrypoint.body, type_)
    }
}

impl Standing {
    /// Judge `item` over `environment`, each judgment made as `how` says, and hold its names as standing from here on.
    ///
    /// Several judgments are made of one item, each on a budget of its own: its typing, its classification, and, where it declares registry entries, their sizing, their strict positivity and their variance.
    pub fn judge(
        &mut self,
        item: &Item,
        environment: &dyn Environment,
        how: Making<'_>,
    ) -> Result<Judged, Refused> {
        let names = item.declared_names();
        if let Some(redeclared) = self.redeclared(&names, environment) {
            return Err(Refused {
                refusals: vec![redeclared],
                stands: None,
            });
        }
        let Boundary {
            mut stops,
            judged: mut refusals,
        } = at_the_boundary(item);
        if !stops.is_empty() {
            stops.extend(refusals);
            return Err(Refused {
                refusals: stops,
                stands: None,
            });
        }

        // One span per judged item, grouped as the elaborator's `declaration` span is, so an item's cost in the certifier is read beside its cost in the elaborator by the same key.
        profile!(CERTIFY_DECLARATION, group = &item.keyed());
        let stands = {
            let stood = Stood {
                standing: self,
                environment,
            };
            let mut certifier = (how.certifier)(how.budget, &stood);
            certifier.judging(&names, item.reaches());
            let (refused, stands) = judged(&mut certifier, item);
            // This certifier judges nothing more, and what a judgment spent is sampled where it is closed.
            certifier.restore_budget();
            refusals.extend(refused);

            stands
        };

        match stands {
            Some(judged) if refusals.is_empty() => {
                self.accepted.extend(names);

                Ok(judged)
            }
            stands => {
                if stands.is_some() {
                    self.refused.extend(names);
                }

                Err(Refused {
                    refusals,
                    stands: stands.map(Box::new),
                })
            }
        }
    }

    /// Keep the verdict an earlier judgment made of the item at `place` of `items`, on the word of whoever hands it over. Refused for a name it declares that stands already, and for one it reaches that does not, under the first name it declares, and the item then stands at nothing.
    ///
    /// **What it says is believed, and that it stands is not.** That the item is the one judged, and that what it read is what was read then, is the lender's to have found. The order is held here, over every verdict kept and off the item itself, so it does not rest on the lender having found every reader of what an edit moved.
    pub fn keep(
        &mut self,
        items: &Items,
        place: usize,
        environment: &dyn Environment,
    ) -> Result<(), Box<Refusal>> {
        let names = items[place].declared_names();
        if let Some(redeclared) = self.redeclared(&names, environment) {
            return Err(Box::new(redeclared));
        }
        for reached in items.reached(place).iter().copied() {
            if self.accepted.contains(&reached) || names.contains(&reached) {
                continue;
            }
            if !environment.believed(&reached) {
                return Err(Box::new(Refusal {
                    name: names.first().copied(),
                    error: Error::Undeclared(reached),
                }));
            }
            self.accepted.insert(reached);
        }
        self.accepted.extend(names);

        Ok(())
    }

    /// Judge the term a program closes with over `environment`, every item before it standing: it declares no name, so nothing reads it.
    pub fn close(
        &self,
        entry: &Entrypoint,
        environment: &dyn Environment,
        how: Making<'_>,
    ) -> Result<Closed, Vec<Refusal>> {
        let refused = entry_at_the_boundary(entry);
        if !refused.is_empty() {
            return Err(refused);
        }

        let stood = Stood {
            standing: self,
            environment,
        };
        let mut certifier = (how.certifier)(how.budget, &stood);
        certifier.judging(&[], entry.reaches());
        let entrypoint = stated_entrypoint(&mut certifier, entry);
        judge_entry(&mut certifier, &entrypoint)
            .map_err(|error| vec![Refusal { name: None, error }])?;

        Ok(Closed {
            entrypoint,
            withdrew: certifier.withdrew(),
        })
    }

    /// Whether `name` stands, in `environment` or here.
    fn holds(&self, name: &Global, environment: &dyn Environment) -> bool {
        self.accepted.contains(name) || self.refused.contains(name) || environment.believed(name)
    }

    /// The refusal of an item declaring `names`, where one of them is declared before it or declared by it twice.
    fn redeclared(&self, names: &[Global], environment: &dyn Environment) -> Option<Refusal> {
        let mut declared = HashSet::new();

        names
            .iter()
            .find(|name| !declared.insert(**name) || self.holds(name, environment))
            .map(|name| Refusal {
                name: Some(*name),
                error: Error::Redeclared(*name),
            })
    }
}

/// What a judgment is answered by: `environment`, of the names that stand and of no other.
struct Stood<'e> {
    standing: &'e Standing,
    environment: &'e dyn Environment,
}

impl Environment for Stood<'_> {
    fn signature(&self, name: &Global) -> Option<Signature<'_>> {
        match self.standing.holds(name, self.environment) {
            true => self.environment.signature(name),
            false => None,
        }
    }

    fn body(&self, name: &Global) -> Option<Body<'_>> {
        match self.standing.holds(name, self.environment) {
            true => self.environment.body(name),
            false => None,
        }
    }

    fn believed(&self, name: &Global) -> bool {
        self.environment.believed(name)
    }

    fn reached(&self, name: &Global) -> Vec<Global> {
        match self.standing.holds(name, self.environment) {
            true => self.environment.reached(name),
            false => Vec::new(),
        }
    }
}

/// The first unsolved *universe* metavariable one of `value`'s levels holds.
///
/// A level holding one is elaboration residue exactly as a `Metavar` node is, and no judgment refuses it: `sort_of` reads `Type(?u)` and answers `Type(?u + 1)` without ever asking whether the level is ground, and [`closed`](curios_core::UniverseContext::is_closed) inspects a `UniverseContext`'s *constraints*, never a level sitting inside a term. So this is not a question of which terms the walk reaches; it is the level algebra having no opinion about an unsolved level, which is why the refusal belongs at the boundary rather than inside a judgment.
///
/// `sorts` is how many sorts `value`'s declaration leaves to its caller, which [`open_sort`] reads.
fn universe_residue<B: Bound>(value: &B, sorts: usize) -> Option<Error> {
    universe_metas(value)
        .into_iter()
        .next()
        .map(|meta| Error::NotCore(Term::type_at(Level::meta(meta))))
        .or_else(|| open_sort(value, sorts))
}

/// The first sort or instance of `value` stating a quality its declaration, which leaves `sorts` to its caller, does not bind, as the refusal of it.
///
/// A quality metavariable is residue as a level's is. A quality parameter at or past the declaration's count is one nothing binds: no assignment the declaration is judged at reaches it, so the term would be judged, and used, at a sort that states neither `Prop` nor `Type`.
fn open_sort<B: Bound>(value: &B, sorts: usize) -> Option<Error> {
    open_quality(value, sorts).map(|quality| Error::OpenSort(Term::sort_at(quality, Level::zero())))
}

/// The first universe parameter one of `value`'s levels names that a scheme of `parameter_count` parameters does not have.
///
/// A declaration's universe scheme promises that every level it mentions is ground or one of the parameters it declares, so a use site fully determines it. [`universe_residue`] above checks half of that promise — no unsolved metavariable — and this checks the other half: no parameter index past the declaration's own count. `closed` sees a `UniverseContext`'s constraints and not a level sitting in a term, so the two are the same omission at different depths.
///
/// Asked where the declaration stands and not left to its readers: `instantiate_universes` refuses a parameter the instance states no level for, since left as it stands it would name the reader's own parameter of that index. So a declaration naming one past its scheme would be accepted where it is written and refused wherever it is read.
///
/// Flat: a level names only the parameters of the declaration it stands in, so the bound is that declaration's count wherever the level stands. Metavariables are left to [`universe_residue`] so the two diagnostics stay distinct.
fn universe_escape<B: Bound>(value: &B, parameter_count: usize) -> Option<Error> {
    rewrite_universe_levels(value, move |level| {
        match level.params().any(|param| param.0 >= parameter_count) {
            true => Err(()),
            false => Ok(level.clone()),
        }
    })
    .err()
    .map(|()| Error::UnclosedUniverses)
}

/// For each former `item` carries, the first name its domains reach that the item declares: what the former is indexed by that does not stand before it.
///
/// **Of the item alone.** A name another item declares stands before this one or refuses it ([`Certifier::outside`], [`entries_stand`]), so in a module nothing is refused of no item reaches one that reaches it back.
fn indexed_by_itself(item: &Item) -> Vec<(Global, Global)> {
    let own = item.declared_names();
    let mut indexed = Vec::new();
    for (name, nominal) in item.nominals() {
        let member = nominal
            .former_domains()
            .into_iter()
            .flat_map(Term::reaches)
            .find(|reached| own.contains(reached));
        if let Some(member) = member {
            indexed.push((*name, member));
        }
    }

    indexed
}

/// For each entry `item` holds, the first member of the item that what it holds past its former's domains names at another instance than the item's own, a level or a sort away: a member is monomorphic in the item's universes, as a recursion's is, so what is decided of the item once, or at one assignment of its sorts, is decided of every member it names.
fn named_at_another_instance(item: &Item) -> Vec<(Global, Global)> {
    let own = item.declared_names();
    let mut elsewhere = Vec::new();
    for (name, nominal) in item.nominals() {
        let instance = nominal.universe_context().identity_instance();
        let mut state = (HashSet::new(), None);
        for term in nominal.held_terms() {
            term.walk(
                &mut state,
                |(entered, member): &mut (HashSet<Term>, Option<Global>), term| {
                    if member.is_some() || !entered.insert(term.clone()) {
                        return Enter::Skip(());
                    }
                    if let Subterm::InductType(InductType {
                        name, universes, ..
                    })
                    | Subterm::StructType(StructType {
                        name, universes, ..
                    })
                    | Subterm::Instance(Instance { name, universes }) = &**term
                        && own.contains(name)
                        && *universes != instance
                    {
                        *member = Some(*name);
                    }

                    Enter::Descend
                },
                |_, _, _| (),
            );
        }
        if let (_, Some(member)) = state {
            elsewhere.push((*name, member));
        }
    }

    elsewhere
}

/// For each entry `item` holds, the first name through which what it holds past its former's domains reads the item's entries: a member it takes apart, builds a case or a literal of or projects off, or a case of the item it names. A member's former is no read of it: inside its item a member is its signature, and a declaration that names only formers reads nothing the item is making.
///
/// Every read of a member's entry while its item is judged is one of these. One through a declaration of another item would be that declaration's, which names this item ahead of it and is refused for that.
fn reads_itself(item: &Item) -> Vec<(Global, Global)> {
    let entries = Entries::of(item);
    let mut reading = Vec::new();
    for (name, nominal) in item.nominals() {
        let through = nominal
            .held_terms()
            .into_iter()
            .find_map(|term| entries.first_read(&Read::of(term)));
        if let Some(through) = through {
            reading.push((*name, through));
        }
    }

    reading
}

/// What a nominal item's entries are read by: its members, which a term reads by taking one apart, building a case or a literal of one or projecting off one, and its cases, which a term reads by naming one.
struct Entries {
    members: BTreeSet<Global>,
    cases: BTreeSet<Global>,
}

impl Entries {
    fn of(item: &Item) -> Self {
        let members = item
            .nominals()
            .into_iter()
            .map(|(name, _)| *name)
            .collect::<BTreeSet<_>>();
        let cases = item
            .declared_names()
            .into_iter()
            .filter(|name| !members.contains(name))
            .collect();

        Self { members, cases }
    }

    /// The first member whose entry `read` reads, or the first case it names.
    fn first_read(&self, read: &Read) -> Option<Global> {
        read.entries
            .iter()
            .find(|name| self.members.contains(name))
            .or_else(|| read.names.iter().find(|name| self.cases.contains(name)))
            .copied()
    }
}

/// What a term reads of the declarations it names: those whose registry entry it reads ([`entry_reads`]), and every one it names.
struct Read {
    entries: BTreeSet<Global>,
    names: BTreeSet<Global>,
}

impl Read {
    fn of(term: &Term) -> Self {
        Self {
            entries: entry_reads(term),
            names: term.reaches(),
        }
    }
}

/// The declarations `term` names by a registry entry, from one visit of it.
struct Named {
    /// Those whose entry it reads ([`entry_reads`]).
    read: BTreeSet<Global>,
    /// Those it names the former of, whose entry nothing of the term reads.
    formers: BTreeSet<Global>,
}

impl Named {
    fn of(term: &Term) -> Self {
        let mut state = (
            HashSet::new(),
            Named {
                read: BTreeSet::new(),
                formers: BTreeSet::new(),
            },
        );
        term.walk(
            &mut state,
            |state: &mut (HashSet<Term>, Named), term| {
                if !state.0.insert(term.clone()) {
                    return Enter::Skip(());
                }
                match &**term {
                    Subterm::Match(Match {
                        cases: Cases::Induct { family, .. },
                        ..
                    }) => {
                        state.1.read.insert(*family);
                    }
                    Subterm::Variant(node) => {
                        state.1.read.insert(node.name);
                    }
                    Subterm::Struct(node) => {
                        state.1.read.insert(node.name);
                    }
                    Subterm::Proj(Proj {
                        field: Field::Struct(name, _),
                        ..
                    }) => {
                        state.1.read.insert(*name);
                    }
                    Subterm::InductType(node) => {
                        state.1.formers.insert(node.name);
                    }
                    Subterm::StructType(node) => {
                        state.1.formers.insert(node.name);
                    }
                    _ => {}
                }
                Enter::Descend
            },
            |_, _, _| (),
        );

        state.1
    }
}

/// The declarations whose registry entry `term` reads: the family a match takes apart, the family a case it builds is of, and the structure a literal it builds or a field it projects is of. A former names its declaration and reads nothing of its entry.
fn entry_reads(term: &Term) -> BTreeSet<Global> {
    Named::of(term).read
}

/// Hold each declaration `term` names by a registry entry to an entry that stands where the walk is: a family or a record nothing has declared yet, or nothing declares, is [`Error::Undeclared`]. A rule refuses such a name where it types it, and an arm no reduction takes, which no rule types, holds one past them, so it is asked of every term of an item its judgment accepted.
fn entries_stand(certifier: &Certifier, term: &Term) -> Result<(), Error> {
    let Named { read, formers } = Named::of(term);
    for name in read.iter().chain(&formers) {
        if certifier.induct_decl(name).is_none() && certifier.struct_decl(name).is_none() {
            return Err(Error::Undeclared(*name));
        }
    }

    Ok(())
}

/// Every kind of elaboration residue an `induct` registry entry can carry.
fn induct_residue(declaration: &InductDecl) -> Option<Error> {
    let sorts = declaration.universe_context().quality_count;
    // As a term, whose level the readers below reach.
    let landing = declaration.result_sort().clone().term();
    universe_residue(declaration.arity(), sorts)
        .or_else(|| universe_residue(&landing, sorts))
        .or_else(|| {
            declaration
                .signatures()
                .find_map(|constructor| universe_residue(constructor.payload(), sorts))
        })
        .or_else(|| {
            let count = declaration.universe_context().parameter_count;
            universe_escape(declaration.arity(), count)
                .or_else(|| universe_escape(&landing, count))
                .or_else(|| {
                    declaration
                        .signatures()
                        .find_map(|constructor| universe_escape(constructor.payload(), count))
                })
        })
}

/// [`induct_residue`] for a `struct` registry entry.
fn struct_residue(declaration: &StructDecl) -> Option<Error> {
    let sorts = declaration.universe_context.quality_count;
    let landing = declaration.result_sort.clone().term();
    universe_residue(&declaration.arity, sorts)
        .or_else(|| universe_residue(&landing, sorts))
        .or_else(|| {
            let count = declaration.universe_context.parameter_count;
            universe_escape(&declaration.arity, count).or_else(|| universe_escape(&landing, count))
        })
}

/// What is refused of an item for its own terms, before it is judged.
#[derive(Default)]
struct Boundary {
    /// What leaves the item unjudged. It never enters the environment, so whatever names it finds the name undeclared.
    stops: Vec<Refusal>,
    /// What is refused of an item that is judged all the same, and stands as any refused item does.
    judged: Vec<Refusal>,
}

/// What is refused of `item` for its own terms.
///
/// **It stops at what a rule meets only where it reads it, and then answers wrongly or not at all.** A metavariable in an arm no reduction takes is read by none; a local is captured by the next binder a comparison mints, the certifier minting its own from zero; an index no scope binds denotes whatever depth a reader meets it at; and a declaration is read at each assignment of its own sorts and at its own levels, which only one that names none past them can be (`instantiate_qualities`). And a payload that reads its own item's entries is typed by what the item has not shown yet.
///
/// **The counts are asked first, and alone where one is wrong**: every reader of a case opens its parameters at the family's, the questions after it among them.
fn at_the_boundary(item: &Item) -> Boundary {
    let refusal = |name: Global, error| Refusal {
        name: Some(name),
        error,
    };
    let nominals = item.nominals();
    let miscounted = nominals
        .iter()
        .filter_map(|(name, nominal)| Some((**name, nominal.inductive()?)))
        .filter_map(|(name, declaration)| {
            check_case_counts(declaration)
                .err()
                .map(|error| refusal(name, error))
        })
        .collect::<Vec<_>>();
    if !miscounted.is_empty() {
        return Boundary {
            stops: miscounted,
            judged: Vec::new(),
        };
    }

    let mut stops = unfinished_of([item])
        .into_iter()
        .map(|(name, held)| Refusal {
            name,
            error: unfinished(held),
        })
        .collect::<Vec<_>>();
    // A registry entry is data; what it declares — sized constructors, and each index target typed against the arity at the constructor's own parameters — is `check_induct_decl`'s to check. An unsolved level in one is refused here, since no judgment objects to one.
    for (name, nominal) in &nominals {
        let residue = nominal
            .inductive()
            .and_then(induct_residue)
            .or_else(|| nominal.record().and_then(struct_residue));
        stops.extend(residue.map(|error| refusal(**name, error)));
    }
    let schemes = item.schemes();
    // An unsolved level in an item's own terms is refused for the same reason: the walk types `Type(?u)` without objecting.
    for (name, scheme, stated) in &schemes {
        let residue = stated
            .iter()
            .find_map(|term| universe_residue(term, scheme.quality_count));
        let escape = || {
            stated
                .iter()
                .find_map(|term| universe_escape(term, scheme.parameter_count))
        };
        stops.extend(residue.or_else(escape).map(|error| refusal(*name, error)));
    }

    // Every universe context the judgment will assume, decided before any of it is assumed: an unsatisfiable one makes `entails` answer anything, so a refusal reached under it would be reported against whatever happened to ask a level question first rather than against the contradiction.
    let mut judged = Vec::new();
    let contexts = nominals
        .iter()
        .map(|(name, nominal)| (**name, nominal.universe_context()))
        .chain(schemes.iter().map(|(name, scheme, _)| (*name, scheme)));
    for (name, context) in contexts {
        judged.extend(universe_verdict(context).map(|error| refusal(name, error)));
    }
    // A former's domains, a family's parameters and indices and a record's or a concept's parameters, name no declaration that reaches it back, itself included: positivity walks no index binder type, which is sound only because nothing a declaration's own cycle declares is in scope there, and a family indexed by a family that holds it is induction-induction, which no decision admits. Termination rests on it as well: a match of a proof into data hands out a proof only where an index is that proof, so such matches go from a family to its index's type and never come round.
    for (name, member) in indexed_by_itself(item) {
        judged.push(refusal(name, Error::IndexedByItsGroup { member }));
    }
    // What an entry holds past those domains, a case's payload and targets and a record's or a concept's fields, reads no entry of its own item: inside its item a member is its signature, and the item's entries are in the registry while it is judged, so a read of one there would read what the item is still making. The item is not judged: an arm takes the indices of its scrutinee's type as typed where that type was formed (`bind_solutions`, `curios-cert/src/certifier/infer/eliminate.rs`), and those of a type read off this item's entries are not typed yet.
    for (name, through) in reads_itself(item) {
        stops.push(refusal(name, Error::ReadsItsGroup { through }));
    }
    // An entry names its item's members at the item's own levels and sorts: at others each would be a declaration beside this one, which every judgment of the item, made of its members by name, would have to be shown to answer for.
    for (name, member) in named_at_another_instance(item) {
        judged.push(refusal(name, Error::NamedAtAnotherInstance { member }));
    }

    Boundary { stops, judged }
}

/// [`at_the_boundary`] of the term a program closes with, which stands under no scheme: every parameter index in it escapes, and every sort it states is one.
fn entry_at_the_boundary(entry: &Entrypoint) -> Vec<Refusal> {
    let terms = || entry.type_.iter().chain([&entry.body]);
    let residue = terms()
        .find_map(|term| universe_residue(term, 0))
        .or_else(|| terms().find_map(|term| universe_escape(term, 0)));

    entry
        .unfinished()
        .into_iter()
        .map(unfinished)
        .chain(residue)
        .map(|error| Refusal { name: None, error })
        .collect()
}

/// The refusal of what no finished module holds.
fn unfinished(held: Unfinished) -> Error {
    match held {
        Unfinished::Metavar(id) => Error::NotCore(Term::hole(id)),
        Unfinished::FreeLocal(local) => Error::Unbound(local),
        Unfinished::LooseIndex { reach } => Error::NotClosed { reach },
    }
}

/// Judge `item`, which `certifier`, made for it, was told it judges ([`Certifier::judging`]): every refusal of it, and what it stands at from there on, refused or not. `None` where it is refused before it is judged, for a name nothing answers for.
fn judged(certifier: &mut Certifier<'_>, item: &Item) -> (Vec<Refusal>, Option<Judged>) {
    let item_name = item.declared_names().first().copied();

    // What the item mentions outside itself, each declaration read for its verdict before the item is judged: one that mentions a name nothing answers for is refused here, and never enters the environment.
    let own = item.declared_names();
    let mut mentioned = BTreeSet::new();
    item.each_term(|term| mentioned.extend(term.mentions().declarations().copied()));
    let outside = match certifier.outside(&mentioned, &own) {
        Ok(outside) => outside,
        Err(error) => {
            let refusal = Refusal {
                name: item_name,
                error,
            };

            return (vec![refusal], None);
        }
    };

    // The nominal registry as the walk reaches each item, as a definition's name is bound: an item is stored after every declaration it reaches (`Declarations::ordered`), so an entry stands before any item that reads it is judged, and one stored ahead of the family or record it reads finds no entry.
    // Each family stating no payload a proof, until its item is judged and states its own (`certifier::stating`): the walk reads nothing a module says of a mark.
    let (inducts, structs) = carried(item);
    let unstated = inducts
        .iter()
        .map(|(name, declaration)| (*name, unstated_entry(declaration)))
        .collect::<BTreeMap<_, _>>();
    let mut verdicts = declare_entries(certifier, &unstated, &structs);

    // What the certifier states of the item's binders and of its families' payloads, before the closed machine runs on any of its terms; its families are held as stated from here on.
    let marked = stated_marks(certifier, item);
    for (name, declaration) in carried(&marked).0 {
        certifier.restate_induct(&name, &declaration);
    }

    // How each name the item declares beside its constructors applies its parameters, stated where its judgment reads it: a former and a refused definition state nothing.
    let (item, unfounded) = match marked {
        Item::Def(definition) => {
            let outcome = check_definition(
                certifier,
                &definition.name,
                &definition.kind,
                &definition.type_,
                &definition.body,
                &definition.universe_context,
            );

            let (proof, value_sort) = match outcome {
                Ok(Stated { proof, value_sort }) => {
                    // How it applies its parameters, read off the body as checked, within the item's judgment, as a group's members are: a body that states nothing of any, or a reading that fails, leaves it stating nothing, and a budget that runs out refuses the definition for it.
                    match definition_applications(certifier, &definition.body).probed() {
                        Ok(Some(Some(applied))) => {
                            certifier.file_applications(&definition.name, applied);
                        }
                        Ok(Some(None) | None) => {}
                        Err(error) => verdicts.push(Refusal {
                            name: Some(definition.name),
                            error,
                        }),
                    }

                    (proof, value_sort)
                }
                Err(error) => {
                    verdicts.push(Refusal {
                        name: Some(definition.name),
                        error,
                    });
                    // A refused definition stands at its type with its body, and unfolds.
                    if let Err(error) = define_as_stated(
                        certifier,
                        &definition.name,
                        &definition.type_,
                        &definition.body,
                        false,
                        None,
                        &definition.universe_context,
                    ) {
                        verdicts.push(Refusal {
                            name: Some(definition.name),
                            error,
                        });
                    }

                    (false, None)
                }
            };

            let item = Item::Def(Box::new(Definition {
                proof,
                value_sort,
                ..*definition
            }));

            (item, false)
        }
        Item::Rec(mut rec) => {
            let members = rec
                .exports()
                .iter()
                .map(|definition| (definition.name, &definition.kind))
                .collect::<Vec<_>>();
            let universes = rec.universe_context().clone();

            let (proofs, unfounded) =
                match check_rec_group(certifier, &members, rec.group(), &universes) {
                    Ok(CheckedGroup { proofs, unfounded }) => {
                        // How each member applies its parameters, read off the group as checked, within the item's judgment: what it reads is the item's. A reading that fails leaves the group summarizing nothing, which grades a call through it as no summary does, and a budget that runs out refuses the group for it.
                        // One that does not descend states nothing: the value it stands on may apply a parameter its text never does.
                        let read = match unfounded {
                            true => Ok(None),
                            false => group_applications(certifier, rec.group()).probed(),
                        };
                        match read {
                            Ok(Some(applied)) => {
                                for ((name, _), applied) in members.iter().zip(applied) {
                                    if !applied.states_nothing() {
                                        certifier.file_applications(name, applied);
                                    }
                                }
                            }
                            Ok(None) => {}
                            Err(error) => verdicts.push(Refusal {
                                name: item_name,
                                error,
                            }),
                        }

                        (proofs, unfounded)
                    }
                    Err(error) => {
                        verdicts.push(Refusal {
                            name: item_name,
                            error,
                        });
                        // A group whose check refused reached no verdict the walk could vouch for, and is taken as not shown to end: each export is the member it names, with no value.
                        let unfounded = true;
                        let recursion = recursion_of(&members, rec.group());
                        for member in 0..members.len() {
                            if let Err(error) =
                                define_member(certifier, &recursion, member, unfounded, &universes)
                            {
                                verdicts.push(Refusal {
                                    name: item_name,
                                    error,
                                });
                            }
                        }

                        (vec![false; members.len()], unfounded)
                    }
                };
            for (definition, proof) in rec.exports_mut().iter_mut().zip(proofs) {
                definition.proof = proof;
            }

            (Item::Rec(rec), unfounded)
        }
        // A nominal declaration defines nothing to judge: each former is made of its entry, which is judged below, and defined as made ahead of the entries that may name it.
        Item::Nominal(nominals) => {
            let item = Item::Nominal(nominals);
            verdicts.extend(define_made(certifier, &item.formers(), item_name));

            (item, false)
        }
        // A name with a type and no body: its type is all there is to judge, and it stands at it whatever was said of it, as a refused definition does.
        Item::Foreign(foreign) => {
            if let Err(error) = check_foreign(certifier, &foreign) {
                verdicts.push(Refusal {
                    name: Some(foreign.name),
                    error,
                });
            }
            if let Err(error) = declare_foreign(certifier, &foreign) {
                verdicts.push(Refusal {
                    name: Some(foreign.name),
                    error,
                });
            }

            (Item::Foreign(foreign), false)
        }
    };

    // The item's classification, what it reaches outside itself read before it was judged.
    certifier.classify(&item, &outside, unfounded, false);

    // The registry entries the item holds, accepted with it: an item follows every name its entries' telescopes mention, so each is defined by now.
    let (inducts, structs) = carried(&item);
    accept(certifier, &inducts, &structs, &mut verdicts);

    // A family's constructors are names the item declares beside its definitions, each defined as its family's entry makes it, once the entry it is made of is accepted: nothing judges one apart from that entry.
    verdicts.extend(define_made(certifier, &item.constructors(), item_name));

    // A refused judgment stands by its refusal alone.
    if verdicts.is_empty()
        && let Err(error) = {
            let mut stand = Ok(());
            item.each_term(|term| {
                if stand.is_ok() {
                    stand = entries_stand(certifier, term);
                }
            });
            stand
        }
    {
        verdicts.push(Refusal {
            name: item_name,
            error,
        });
    }
    // A refused item vouches for no proof of its own, so what names one is told of it as of any definition.
    if !verdicts.is_empty() {
        certifier.classify(&item, &outside, unfounded, true);
    }

    let judged = Judged {
        withdrew: certifier.withdrew(),
        declared: certifier.declared(&item),
        item,
    };

    (verdicts, Some(judged))
}

/// Judge the term a program closes with, which `certifier` stated the binders of.
fn judge_entry(certifier: &mut Certifier, entry: &Entrypoint) -> Result<(), Error> {
    let terms = || entry.type_.iter().chain([&entry.body]);
    // What the entry mentions is read as an item's is, before it is judged.
    let mut mentioned = BTreeSet::new();
    for term in terms() {
        mentioned.extend(term.mentions().declarations().copied());
    }
    certifier.outside(&mentioned, &[])?;
    match &entry.type_ {
        Some(type_) => check_entrypoint(certifier, &entry.body, type_)?,
        None => return Err(Error::UntypedEntry),
    }

    terms().try_for_each(|term| entries_stand(certifier, term))
}

/// Register the entries one item holds, beside what registering any is refused for: the environment refuses a name it holds, which the refusal of a redeclaration rules out for every write the walk makes, and a refusal is reported all the same, being the one thing a walk makes of a write it cannot perform.
fn declare_entries(
    certifier: &mut Certifier,
    inducts: &BTreeMap<Global, InductDecl>,
    structs: &BTreeMap<Global, StructDecl>,
) -> Vec<Refusal> {
    let mut refused = Vec::new();
    for (name, declaration) in inducts {
        refused.push((*name, certifier.declare_induct(name, declaration)));
    }
    for (name, declaration) in structs {
        refused.push((*name, certifier.declare_struct(name, declaration)));
    }

    refused
        .into_iter()
        .filter_map(|(name, declared)| Some((name, declared.err()?)))
        .map(|(name, error)| Refusal {
            name: Some(name),
            error,
        })
        .collect()
}

/// Bring `foreign` into scope at the type it states, with nothing to unfold to.
fn declare_foreign(certifier: &mut Certifier, foreign: &Foreign) -> Result<(), Error> {
    certifier.declare(&foreign.name, &foreign.type_(), &foreign.universe_context)
}

/// Define each of `made`, the formers or the constructors of a declaration, as its entry makes it, beside what any is refused for, told under `item`. Nothing judges one apart from its entry.
fn define_made(certifier: &mut Certifier, made: &[Made], item: Option<Global>) -> Vec<Refusal> {
    made.iter()
        .filter_map(|made| {
            define_as_stated(
                certifier,
                &made.name,
                &made.type_,
                &made.body,
                false,
                made.value_sort.as_ref(),
                &made.universe_context,
            )
            .err()
        })
        .map(|error| Refusal { name: item, error })
        .collect()
}

/// The registry entries `item` holds, as the two maps a set of declarations is accepted as: a family's, and a record's, a structure's or the one a concept's witnesses are values of.
fn carried(item: &Item) -> (BTreeMap<Global, InductDecl>, BTreeMap<Global, StructDecl>) {
    let mut inducts = BTreeMap::new();
    let mut structs = BTreeMap::new();
    for (name, nominal) in item.nominals() {
        if let Some(declaration) = nominal.inductive() {
            inducts.insert(*name, declaration.clone());
        }
        if let Some(record) = nominal.record() {
            structs.insert(*name, record.clone());
        }
    }

    (inducts, structs)
}

/// The verdict a refused positivity analysis is reported as.
fn positivity_refusal(refusal: PositivityRefusal<Error>) -> Refusal {
    match refusal {
        PositivityRefusal::NotPositive(refusal) => Refusal {
            name: Some(refusal.name),
            error: Error::NotPositive {
                name: refusal.name,
                part: refusal.part,
                polarity: refusal.polarity,
            },
        },
        PositivityRefusal::HoldsItself(refusal) => Refusal {
            name: Some(refusal.name),
            error: Error::HoldsItself {
                name: refusal.name,
                part: refusal.part,
            },
        },
        PositivityRefusal::Unfinished { name, error } => Refusal {
            name: Some(name),
            error,
        },
    }
}

/// Accept the registry entries one declaration declares: their strict positivity, their variance and their sizing, each a judgment of its own on a budget restored for it, so whether one fits is a fact about these entries and never about what the module's others cost.
///
/// **Over these entries alone.** A group's formers are one item, so the families that mention one another arrive together; every other family the telescopes mention belongs to a declaration judged before this one — the item follows what its entries reach — or to a unit in scope, and answers from what the certifier holds of it: the vectors it filed for strict positivity and for variance.
///
/// **Strict positivity** is recomputed here and filed in the environment, for the declarations judged after this one and for the walk's record; the vector an entry carries is elaboration's and is read by nothing. An entry the analysis refuses is filed no vector, and answers `Mixed` from then on.
///
/// **Variance** is computed here and filed as strict positivity is, where every comparison of two instances judged after this one reads it. The vector an entry carries is elaboration's, which the elaborator of a later unit compares by, so an irrelevance it claims past the computed one refuses the entry, and a carried invariance the walk would have granted is denied nothing. A walk the budget cut short files nothing and is reported as the budget's. A family of a unit in scope answers from the vector its unit's record files.
///
/// **Sizing** — sized constructors, each index target typed against the arity — is the clause the item's typing cannot supply, because it computes each signature's sort and compares it to nothing.
fn accept(
    certifier: &mut Certifier,
    inducts: &BTreeMap<Global, InductDecl>,
    structs: &BTreeMap<Global, StructDecl>,
    verdicts: &mut Vec<Refusal>,
) {
    if inducts.is_empty() && structs.is_empty() {
        return;
    }

    certifier.restore_budget();
    match positivity_vectors(certifier, Analyzed::of(inducts, structs)) {
        Ok(vectors) => {
            for (name, vector) in vectors {
                certifier.file_polarities(&name, vector);
            }
        }
        Err(refusal) => {
            // No vector is filed of a declaration refused here, and what reads one of its families is told so.
            for name in inducts.keys().chain(structs.keys()) {
                certifier.refuse_positivity(name);
            }
            verdicts.push(positivity_refusal(refusal));
        }
    }

    certifier.restore_budget();
    let recomputed = variance_vectors(certifier, Analyzed::of(inducts, structs));
    match recomputed.exhausted {
        // A refused reduction read its term as invariant throughout, so what the walk computed past it may be the budget's: nothing is filed, the entries answer invariant from then on, and the budget is what is reported.
        Some((walked, error)) => verdicts.push(Refusal {
            name: Some(walked),
            error,
        }),
        None => {
            let carried = inducts
                .iter()
                .map(|(name, declaration)| (name, declaration.variances()))
                .chain(
                    structs
                        .iter()
                        .map(|(name, declaration)| (name, declaration.variances.as_slice())),
                );
            // The carried vector is the one the elaborator of a later unit reads, so an irrelevance it claims past the walk's own is refused where it is declared.
            for (name, carried) in carried {
                let granted = recomputed.vectors.get(name);
                let denied = carried.iter().enumerate().find(|(level, variance)| {
                    **variance == Variance::Irrelevant
                        && granted.and_then(|vector| vector.get(*level))
                            != Some(&Variance::Irrelevant)
                });
                if let Some((level, _)) = denied {
                    verdicts.push(Refusal {
                        name: Some(*name),
                        error: Error::VarianceDenied { name: *name, level },
                    });
                }
            }
            for (name, vector) in recomputed.vectors {
                certifier.file_variances(&name, vector);
            }
        }
    }

    certifier.restore_budget();
    for (name, declaration) in inducts {
        if let Err(error) = check_induct_decl(certifier, declaration) {
            verdicts.push(Refusal {
                name: Some(*name),
                error,
            });
        }
    }
    for (name, declaration) in structs {
        if let Err(error) = check_struct_decl(certifier, declaration) {
            verdicts.push(Refusal {
                name: Some(*name),
                error,
            });
        }
    }
}
