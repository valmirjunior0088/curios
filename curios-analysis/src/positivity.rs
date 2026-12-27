//! Strict positivity modulo polarity: the declaration-time gate that makes `induct` and `struct` sound.
//!
//! An `induct` declaration is a claim that a functor has an initial algebra, and the eliminator it hands back is the statement that the algebra is initial. Strict positivity is a syntactic sufficient condition for that functor being polynomial, hence accessible, hence for the initial algebra existing. Without it, `induct Bad | c(f : (Bad) -> False) end` yields a closed inhabitant of `False` in four lines with no recursion at all.
//!
//! "Modulo polarity" is load-bearing, not a refinement. A check that only recognizes recursive occurrences in immediate payload positions rejects `/std/Toml`, whose recursion travels `Toml → Map(Str, Toml) → struct field → Node → leaf`. Polarity does not weaken the rule — every functor it admits was polynomial already; it only lets the checker recognize that fact through abstraction.
//!
//! The pass computes two facts over the same walk (`occurrences`). The **parameter polarities** — how each type former uses its *i*th parameter — are what composition consumes, and they persist on [`curios_core::InductDecl`] and [`curios_core::StructDecl`] so the prelude's are computed once at archive-build time rather than re-derived per compilation. The **occurrence relation** — at what polarity declaration `D` appears inside declaration `E` — is transient; it exists to answer the acceptance test and is discarded.
//!
//! Acceptance is one predicate: the diagonal of the occurrence relation, closed under composition, must be [`Polarity::Strict`] or [`Polarity::Unused`] for every declaration — no declaration reaches itself through a non-strict path. It is read off the relation's strongly connected components, and the relation is never closed (`unaccepted`). That predicate does not change. Every future improvement to the analysis changes how precisely `occurrences` computes, never what the test admits.
//!
//! A structure meets a second rule once it is strictly positive: it reaches itself through no path of record fields and function results alone, a field of a structure, a component of a tuple or, at `Type`, the result of a function at every step ([`Holding`]). Held through fields alone, such a structure has no finite value, and the size order reads a field strictly below its record, so a recursion on one would descend without end on the open value a checker reduces a type under; held through a function's result as well, eta by the goal's type, which projects a structure's fields and applies a function, would pose a goal at it again without end. A struct its checker has not judged yet ([`Driver::judged`]), one whose own declaration is under way, is one this rule has not read, so conversion's reading of its inhabitants ends where it meets one again.
//!
//! # Read through what a type computes
//!
//! A type-level definition is forced to the form it reduces to, and a `match` that form is stuck on is read as the arms it reduces to at every instance ([`crate::opened`]): each at the polarity the `match` stands at, and what supplies an arm's binders, the head or the instance definitional K fires on, at `Mixed` where an arm reads one. Its annotations — the goal, a list's element type, and a supplier no arm reads — stand in no reduct, so no parameter is read in them; a declaration they name is read at `Mixed`, as caution, since each checker refuses a payload that takes apart a value of a family of its own item. Every other form the walk cannot see through is read whole at `Mixed` ([`Walk::opaque`]).
//!
//! A value standing where data is expected is a datum ([`crate::Data`]): an index of a family occurrence, or one a constructor targets, at its index telescope's type, a value parameter of a family or record occurrence at its parameter telescope's, the head of a `match` whose cases state a data carrier, and a `match` whose goal is data. A datum is the same value at every instance of the declaration's type parameters — no part of it is a type, and no term computes on one — so no type parameter is read inside it ([`answers_a_type`]); a value parameter and a declaration are read there as anywhere, the one since a datum is free to compute on it, the other as caution, as in an annotation. One operation is read short there, and in an annotation: a list's length, at the list and not at the element type it carries, since it is one number whatever a map makes of the items.
//!
//! A recursive call reduction leaves folded — stuck, no unfolding of it getting anywhere — and a member the walk meets again on its own path, a call read as reduction reads one ([`curios_core::Reducer::called_member`]), are not forced further, which would expose the same node one level deeper forever. Each is read by the least fixpoint of its group's unfolding ([`Summary`]): the polarity each of its parameters stands at in its body, and every other target the body reaches, its type read as an annotation, computed for the group's members together from `Unused` ([`crate::Climbs`]) and kept for the reading of one declaration, since what it says of the set is an estimate until the set's fixpoint closes. Only a group that terminates is read so, a driver answering for no member of another ([`curios_core::Reducer::member`]): one that may not is read as written, at `Mixed`, its unfolding being one neither checker makes.
//!
//! A term that names nothing a verdict reads is not walked ([`Walk::names_a_target`]): no parameter or local of the walk, no metavariable, no family of the set or one its driver has not judged, and no declaration or local definition reaching one through what it unfolds to, read off the bodies the driver holds without reducing them. A declaration judged before the set cannot mention it, so forcing such a term exposes sinks alone, which record nothing the diagonal reads, while it would spend what every definition it unfolds holds: `Holds(ok(s))` over `Str/to_lower` forces each case of the library's tables.
//!
//! # Shared, not duplicated
//!
//! Both checkers run *this* analysis, through [`Driver`]. It is a total function of post-zonk declarations, so a second implementation would be a second run of the same function on the same input rather than a second opinion; what each side supplies for itself is reduction, unfolding, and the registry fallback for declarations outside the analyzed set. A reduction the driver refuses does not stop the walk — the term is read as opaque, which is the conservative direction — but it is kept, and the set is refused for it: reading the term at `Mixed` may be all that refuses a declaration, and all that puts a `Mixed` in a vector the analysis would hand back, which a family declared later would then be refused by with no word of the budget. So the analysis fails in exactly two ways, the refusal it exists to produce and a budget that ran out before it could decide.
//!
//! Two obligations are deliberately out of scope. A declaration that takes a *type-former* parameter — `induct Mu(F : (Type) -> Type) | fix(F(Mu(F))) end` — is refused, because `F` is a binder with no known polarity, so what it is applied to is read at `Mixed`; admitting one needs an inferred per-binder obligation in a side store, never a field on `FuncType`. One that applies `F` to anything but itself is admitted, as `/std/Io/Try` and the concepts over a type former are. And whether a recursion terminates is size-change totality's question (`totality`), a separate mechanism rather than a refinement of this one.

#[cfg(test)]
mod tests;

use {
    crate::{
        Climbing, Climbs, Data, Driver, Peeled, Segment, call_path, climb, codomain, forceable,
        opened, peel,
    },
    curios_common::{Keyed, recurse, strongly_connected},
    curios_core::{
        Advance, Atom, Bound, Build, Carrier, Cases, Enter, Entry, Free, FuncType, Global,
        InductDecl, InductType, Intrinsic, Match, Member, Mention, Polarity, RecursionAt,
        StructDecl, StructType, Subterm, Telescope, Term, TupleType,
    },
    curios_tracing::profile,
    std::{
        collections::{BTreeMap, BTreeSet, HashMap, HashSet},
        hash::{Hash, Hasher},
        mem,
        rc::Rc,
    },
};

/// Why a declaration set was refused.
#[derive(Debug, Clone, PartialEq)]
pub enum PositivityRefusal<D> {
    /// A declaration reaches itself through a non-strict path.
    NotPositive(NotPositive),
    /// A structure reaches itself through record fields and function results alone, so it has no finite value or no end to its eta.
    HoldsItself(HoldsItself),
    /// The driver refused what the walk asked of it while `name` was being walked — a reduction, its budget run out, or the read of a family whose own judgment it refused — and the set is refused for it.
    ///
    /// Reported instead of what the analysis computed past it, which may be the refusal's own doing: the term the driver could not reduce was read at `Mixed`, so a recursion through it that would have read `Strict` reads as a non-strict path back, and a vector that would have read `Strict` holds a `Mixed` no declaration put there. `name` is where the budget went, not necessarily a declaration a verdict would have fallen on, since a `Mixed` vector reaches every declaration that composes through it.
    Unfinished { name: Global, error: D },
}

/// A member of a telescope as its declaration names it: by the label it was written under, or by its place among the members where it was written with none.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MemberLabel {
    Written(String),
    Place(usize),
}

/// The piece of a declaration a refused path starts from. An identity, which each driver words for its own reader.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DeclaredPart {
    /// A payload of the constructor `constructor`.
    Payload {
        constructor: Atom,
        member: MemberLabel,
    },
    /// A structure's field.
    Field(MemberLabel),
    /// An index the constructor `constructor` targets.
    Target { constructor: Atom },
    /// The declaration as a whole, where no one piece reproduces the path.
    Whole,
}

/// A declaration refused by the rule itself: `name`'s `part` reaches back to `name` at a non-accepting `polarity`. The driver owns the rendering; `type_` is the offending part's type, or the index itself where the part is a target, for a diagnostic that points at real source.
#[derive(Debug, Clone, PartialEq)]
pub struct NotPositive {
    pub name: Global,
    pub part: DeclaredPart,
    pub type_: Term,
    pub polarity: Polarity,
}

/// A structure refused by the second formation rule: `name`'s `part` leads back to `name` through a field of a structure, a component of a tuple or a function's result at every step, so `name` has no finite value or no end to its eta. The driver owns the rendering; `type_` is the part's type, for a diagnostic that points at real source.
#[derive(Debug, Clone, PartialEq)]
pub struct HoldsItself {
    pub name: Global,
    pub part: DeclaredPart,
    pub type_: Term,
}

/// The declaration set an analysis runs over: the `induct` and `struct` entries of one declaration, a group's taken together.
///
/// **These are analyzed; every other is consulted.** A family the walk meets outside the set answers from its driver's registry ([`Driver::induct_decl`], [`Driver::struct_decl`]), by the vector the entry held there carries. Which vector that is is the driver's to say, and each checker reads only its own: the elaborator's entry carries the vector it wrote as that declaration was published, and the certifier's the vector its own walk computed and filed, never the one elaboration stamped on the entry a module carries. An entry with no vector answers `Mixed`.
///
/// A name is one declaration, and the set is read by name. A name in both registries would be read as the inductive wherever it is asked for, the record never analysed, so the certifier refuses a module that holds one, and lowering refuses the declaration that would produce one.
#[derive(Clone, Copy)]
pub struct Declarations<'a> {
    inducts: &'a BTreeMap<Global, InductDecl>,
    structs: &'a BTreeMap<Global, StructDecl>,
}

impl<'a> Declarations<'a> {
    /// These declarations.
    pub fn of(
        inducts: &'a BTreeMap<Global, InductDecl>,
        structs: &'a BTreeMap<Global, StructDecl>,
    ) -> Self {
        Self { inducts, structs }
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.inducts.is_empty() && self.structs.is_empty()
    }

    /// Every name to analyze: the inductives in name order, then the structs. Grouped that way rather than globally sorted because the refusal reported is the first in this order.
    pub(crate) fn names(&self) -> Vec<Global> {
        self.inducts
            .keys()
            .chain(self.structs.keys())
            .cloned()
            .collect()
    }

    pub(crate) fn induct(&self, name: &Global) -> Option<&InductDecl> {
        self.inducts.get(name)
    }

    pub(crate) fn struct_(&self, name: &Global) -> Option<&StructDecl> {
        self.structs.get(name)
    }
}

/// Analyze every declaration in `declarations` for strict positivity modulo polarity, returning each declaration's parameter-polarity vector, or the first refusal in name order — and [`PositivityRefusal::Unfinished`] wherever the driver refused a reduction, so that a vector handed back is the declarations' own.
///
/// The set is exactly what to analyze: the entries one declaration declares, in either checker. Anything the walk reaches outside it answers from the driver's registry ([`Driver::induct_decl`] / [`Driver::struct_decl`]), whose vector was computed when that declaration was judged — sound because a declaration judged before the one analysed cannot mention it, so every out-of-set declaration the driver judged ([`Driver::judged`]) is a sink of the occurrence relation. One it has not judged is none: a family stored after the one analysed and outside its declaration may reach it again through what nothing has read, and its occurrence is read as reaching the declaration walked at [`Polarity::Mixed`]. The elaborator never meets one, refusing a declaration that reaches one stored after it outside its group.
pub fn positivity_vectors<D: Driver>(
    driver: &mut D,
    declarations: Declarations<'_>,
) -> Result<BTreeMap<Global, Vec<Polarity>>, PositivityRefusal<D::Error>> {
    profile!("positivity_vectors");
    if declarations.is_empty() {
        return Ok(BTreeMap::new());
    }

    // Opening a telescope mints binders and is the expensive half of the pass, while the fixpoint below re-walks the same pieces several times — so split every declaration exactly once, up front.
    let names = declarations.names();
    let mut split = BTreeMap::new();
    for name in &names {
        // Which parameters are type parameters is read by reduction, so a refused one is reported as every other is.
        match Split::of(driver, declarations, name) {
            Ok(opened) => split.insert(*name, opened),
            Err(error) => {
                return Err(PositivityRefusal::Unfinished { name: *name, error });
            }
        };
    }

    let mut consulted = Consulted::of(declarations);
    let (vectors, occurrences, exhausted) = fixpoint(driver, &mut consulted, &split);

    // Nothing computed past a refused reduction is handed back: an acceptance would file a vector that may hold the budget's `Mixed`, and a refusal may be that reading's alone.
    if let Some((walked, error)) = exhausted {
        return Err(PositivityRefusal::Unfinished {
            name: walked,
            error,
        });
    }

    if let Some(name) = unaccepted(&occurrences, &names) {
        return Err(PositivityRefusal::NotPositive(refusal(
            driver,
            &mut consulted,
            &split,
            &vectors,
            &occurrences,
            name,
        )));
    }

    // A structure strictly positive in itself may still hold itself through its fields alone, which no finite value does.
    let mut holding = Holding {
        driver,
        declarations,
        climbs: Climbs::default(),
        structures: BTreeMap::new(),
        members: HashMap::new(),
        forms: HashMap::new(),
        forcing: Vec::new(),
        ahead_of_an_arm: 0,
        refused: None,
    };
    for name in names
        .iter()
        .filter(|name| declarations.struct_(name).is_some())
    {
        let holds = holding.holds_itself(name);
        if let Some(error) = holding.refused.take() {
            return Err(PositivityRefusal::Unfinished { name: *name, error });
        }
        if let Some(holds) = holds {
            return Err(PositivityRefusal::HoldsItself(holds));
        }
    }

    Ok(vectors.computed)
}

/// What each structure holds through record fields and function results alone, read off its declaration where the walk first meets it: the second formation rule, that no structure reaches itself so.
///
/// A position is field-only where every step to it is a field of a structure, a component of a tuple, or, in the walk of a structure declared at `Type`, the result of a function. A parameter at one is held; a structure at one is met, and an argument it is given at a parameter it holds continues the position; a recursive call reduction left folded is read by what its member's body holds, an argument at a parameter held there continuing the position, and a structure the body meets being met here; anything else — a family, a function's domain, an intrinsic, another stuck form — ends it. A family between ends a path because a case of a variable is stuck where a projection of one reduces, and an applied field is read no further (the `Subterm::Proj` arm of totality's `Grader::shape_read`), so it is fields alone that the size order reads below a binder without end. A function's result continues one because eta by the goal's type projects a structure's fields and applies a function, so two neutrals at a structure that reaches itself through those positions pose their goal again without end; a family ends that too, conversion comparing two neutrals at one by their heads. The step is taken at `Type` alone, where eta is asked: at a proposition two terms convert unread, and a path out of a structure declared at `Type` never comes back through one, every field of a `Prop` structure being a proposition.
///
/// A structure is climbed as a recursive group is ([`climb`]), each of its fields and each of the group's members finding what it holds under what the others are known to hold so far, which is nothing at first: so a structure holds itself where the structures its finding names lead back to it, each by its own finding, whichever of the set is read first and whatever a member no field calls would hold. What a finding names is finite, a structure of the program or a binder that stands for the whole climb, a parameter of the structure or of the member read; an arm's binder is its `match`'s own, which nothing is handed an argument at, and is none. A structure outside the set is read off its declaration as the driver holds it. One judged earlier names none of the set but in the arguments it is handed, so it is read for the parameters it holds alone, and not at all where it is handed none; one not judged yet ([`Driver::judged`]) the strict walk has refused already.
///
/// A node one field's walk has entered is not entered again, told apart by its address and held so the address stays the node's, as the strict-positivity walk's [`Entered`] is. On one path it may be a call read by its member's body and on another one unfolded, and either way what it holds was read, so a second path has nothing to add; and a field typed by a tower of tuples, each level naming the one below twice, is walked in its size and not in its paths.
struct Holding<'d, 'e, D: Driver> {
    driver: &'e mut D,
    declarations: Declarations<'d>,
    /// What each structure's fields hold, and each group's members, in declaration order.
    climbs: Climbs<Holder, Vec<Held>>,
    /// Each structure climbed, opened once, as is each recursion's members and each form a position reads as: each step of a climb walks the same nodes, so what a position reads as is forced once and not at every step.
    structures: BTreeMap<Global, Rc<OpenedStructure>>,
    members: HashMap<Keyed<RecursionAt>, Rc<Vec<Peeled>>>,
    forms: HashMap<Term, Rc<Form>>,
    /// The members of a recursion the walk is already inside, innermost last, from the field or the body it began at.
    forcing: Vec<Member>,
    /// How many of `forcing` the walk entered ahead of the last arm it opened: those whose call is read by the member's body where it is met again ([`Holding::position_within`]).
    ahead_of_an_arm: usize,
    /// The first reduction the driver refused, kept for [`positivity_vectors`] to report.
    refused: Option<D::Error>,
}

/// What is climbed for what it holds: a structure, by its fields, or a recursive group, by its members, a function's result being a position where it is `relevant`.
#[derive(Debug, PartialEq, Eq, Hash)]
enum Holder {
    Structure(Global),
    Group {
        recursion: RecursionAt,
        relevant: bool,
    },
}

/// What a structure's field or a recursive member's body holds at a field-only position.
#[derive(Debug, Clone, PartialEq)]
struct Held {
    /// Which of the structure's parameters, or of the member's leading lambdas'.
    params: Vec<bool>,
    /// The structures of the set met: what each leads to is its own fields' to say.
    structures: BTreeSet<Global>,
}

impl Held {
    /// Nothing, of `params` parameters.
    fn nothing(params: usize) -> Self {
        Self {
            params: vec![false; params],
            structures: BTreeSet::new(),
        }
    }

    /// Join in what `reach` found, each of `params` it met. Each step joins what it reads with the estimate it read under, so the estimates only climb.
    fn join(&mut self, reach: Reach, params: &[Free]) {
        for (held, param) in self.params.iter_mut().zip(params) {
            *held |= reach.held.contains(param);
        }
        self.structures.extend(reach.structures);
    }
}

/// One walk of a field's type or a member's body ([`Holding::position`]).
struct Reach {
    /// The parameters it records where they stand.
    binders: Vec<Free>,
    /// Whether a function's result is a position: what is walked is held by a structure declared at `Type`.
    relevant: bool,
    /// Which of `binders` it met.
    held: BTreeSet<Free>,
    structures: BTreeSet<Global>,
    /// The nodes it entered, by address.
    entered: HashMap<usize, Term>,
}

impl Reach {
    fn over(binders: Vec<Free>, relevant: bool) -> Self {
        Self {
            binders,
            relevant,
            held: BTreeSet::new(),
            structures: BTreeSet::new(),
            entered: HashMap::new(),
        }
    }
}

/// What a position reads as.
struct Form {
    /// The position, forced.
    type_: Term,
    /// The positions the path continues through where the form alone says so, opened: a tuple's components, a function's result, a stuck `match`'s arms, a block's tail.
    parts: Vec<Term>,
}

/// A structure opened at its parameters.
struct OpenedStructure {
    params: Vec<Free>,
    /// Whether it is declared at `Type`.
    relevant: bool,
    fields: Vec<(MemberLabel, Term)>,
}

impl<D: Driver> Climbing for Holding<'_, '_, D> {
    type Key = Holder;
    type Found = Vec<Held>;

    fn climbs(&mut self) -> &mut Climbs<Holder, Vec<Held>> {
        &mut self.climbs
    }
}

impl<D: Driver> Holding<'_, '_, D> {
    /// The first field the structure `name` holds itself through, if one does.
    fn holds_itself(&mut self, name: &Global) -> Option<HoldsItself> {
        let mut seen = BTreeSet::new();
        for (place, field) in self.fields_hold(name).into_iter().enumerate() {
            if self.leads_to(field.structures, name, &mut seen) {
                let structure = self
                    .opened(name)
                    .expect("a structure whose fields were read is declared");
                let (member, type_) = structure.fields[place].clone();
                return Some(HoldsItself {
                    name: *name,
                    part: DeclaredPart::Field(member),
                    type_,
                });
            }
        }

        None
    }

    /// Whether one of `structures` is `name` or holds it, past those `seen` holds, none of which does.
    fn leads_to(
        &mut self,
        structures: BTreeSet<Global>,
        name: &Global,
        seen: &mut BTreeSet<Global>,
    ) -> bool {
        let mut pending = structures.into_iter().collect::<Vec<_>>();
        while let Some(next) = pending.pop() {
            if next == *name {
                return true;
            }
            if seen.insert(next) {
                for field in self.fields_hold(&next) {
                    pending.extend(field.structures);
                }
            }
        }

        false
    }

    /// The structure `name` opened, where the set or the driver holds one.
    fn opened(&mut self, name: &Global) -> Option<Rc<OpenedStructure>> {
        if let Some(opened) = self.structures.get(name) {
            return Some(opened.clone());
        }
        let declaration = self
            .declarations
            .struct_(name)
            .or_else(|| self.driver.struct_decl(name))?
            .clone();
        let params = binders(self.driver, &declaration.arity);
        let arguments = params.iter().map(Term::free_var).collect::<Vec<_>>();
        let relevant = !declaration.result_sort.is_prop();
        let fields = labelled(self.driver, &declaration.fields_at(&arguments));

        let opened = Rc::new(OpenedStructure {
            params,
            relevant,
            fields,
        });
        self.structures.insert(*name, opened.clone());

        Some(opened)
    }

    /// What each field of the structure `name` holds. A name the driver holds no structure for has no field.
    fn fields_hold(&mut self, name: &Global) -> Vec<Held> {
        let key = Keyed::new(Holder::Structure(*name));
        if let Some(fields) = self.climbs.known(&key) {
            return fields;
        }
        let Some(structure) = self.opened(name) else {
            return Vec::new();
        };
        let OpenedStructure {
            params,
            relevant,
            fields,
        } = &*structure;
        let seed = vec![Held::nothing(params.len()); fields.len()];

        climb(self, key, seed, |holding, estimates| {
            let mut climbed = estimates.clone();
            for ((_, type_), field) in fields.iter().zip(&mut climbed) {
                let mut reach = Reach::over(params.clone(), *relevant);
                holding.outset(type_, &mut reach);
                field.join(reach, params);
            }
            climbed
        })
    }

    /// What each member of `recursion` holds, met where a function's result is a position if it is `relevant`: each body walked as a structure's field is, under what the others are known to hold, recording the member's own leading lambdas' parameters.
    fn members_hold(&mut self, recursion: &RecursionAt, relevant: bool) -> Vec<Held> {
        let key = Keyed::new(Holder::Group {
            recursion: recursion.clone(),
            relevant,
        });
        if let Some(members) = self.climbs.known(&key) {
            return members;
        }
        let unfolded = Keyed::new(recursion.clone());
        let members = match self.members.get(&unfolded) {
            Some(members) => members.clone(),
            None => {
                let members = (0..recursion.length())
                    .map(|member| peel(self.driver, recursion.member_body(member)))
                    .collect::<Vec<_>>();
                self.members
                    .entry(unfolded)
                    .or_insert(Rc::new(members))
                    .clone()
            }
        };
        let seed = members
            .iter()
            .map(|Peeled { params, .. }| Held::nothing(params.len()))
            .collect();

        climb(self, key, seed, |holding, estimates: &Vec<Held>| {
            let mut climbed = estimates.clone();
            for (Peeled { params, body, .. }, member) in members.iter().zip(&mut climbed) {
                let mut reach = Reach::over(params.clone(), relevant);
                holding.outset(body, &mut reach);
                member.join(reach, params);
            }
            climbed
        })
    }

    /// What the position `type_` reads as, a reduction the driver refuses kept and answered by nothing.
    fn form(&mut self, type_: &Term) -> Option<Rc<Form>> {
        if let Some(form) = self.forms.get(type_) {
            return Some(form.clone());
        }
        let forced = match forceable(type_) {
            true => match self.driver.force(type_) {
                Ok(reduced) => reduced,
                Err(error) => {
                    self.refused.get_or_insert(error);
                    return None;
                }
            },
            false => type_.clone(),
        };
        let parts = match &*forced {
            Subterm::TupleType(TupleType { telescope }) => {
                let mut components = Vec::new();
                let mut cursor = telescope.cursor();
                while let Some(Entry {
                    domain: component, ..
                }) = cursor.entry()
                {
                    components.push(component);
                    cursor.advance_fresh(|hint| self.driver.fresh(hint));
                }
                components
            }
            Subterm::FuncType(FuncType { telescope }) => {
                let mut cursor = telescope.cursor();
                while !cursor.is_done() {
                    cursor.advance_fresh(|hint| self.driver.fresh(hint));
                }
                vec![cursor.body().expect("a cursor past every entry")]
            }
            Subterm::Match(matched) if forced.reach() == 0 => opened(self.driver, matched).arms,
            _ => Vec::new(),
        };
        let form = Rc::new(Form {
            type_: forced,
            parts,
        });
        self.forms.insert(type_.clone(), form.clone());

        Some(form)
    }

    /// Walk `type_`, a field's type or a member's body, into `reach` on a path of its own: what it holds is kept for whoever asks it, so it rests on no member the asking walk is inside.
    fn outset(&mut self, type_: &Term, reach: &mut Reach) {
        let path = mem::take(&mut self.forcing);
        let ahead_of_an_arm = mem::take(&mut self.ahead_of_an_arm);
        self.position(type_, reach);
        self.forcing = path;
        self.ahead_of_an_arm = ahead_of_an_arm;
    }

    /// Walk the field-only position `type_` into `reach`, past every node it entered.
    fn position(&mut self, type_: &Term, reach: &mut Reach) {
        recurse(|| self.position_within(type_, reach))
    }

    fn positions(&mut self, types: &[Term], reach: &mut Reach) {
        for type_ in types {
            self.position(type_, reach);
        }
    }

    fn position_within(&mut self, type_: &Term, reach: &mut Reach) {
        if reach
            .entered
            .insert(type_.identity(), type_.clone())
            .is_some()
        {
            return;
        }
        // A member the path entered ahead of an arm it opened is not forced again: a call in an arm may be at what the arm took apart, so each turn may open an arm of its own and uncover the call one level deeper. With no arm opened since, the call computes at what it is handed, as a type a program writes out does, and a recursion that ends has an end there.
        let member = rec_member(self.driver, type_);
        if let Some(called) = member
            .as_ref()
            .filter(|member| self.forcing[..self.ahead_of_an_arm].contains(member))
        {
            self.meet(type_, called, reach);
            return;
        }
        let Some(form) = self.form(type_) else {
            return;
        };
        if let Some(called) = rec_member(self.driver, &form.type_) {
            self.meet(&form.type_, &called, reach);
            return;
        }
        let entered = member.is_some();
        self.forcing.extend(member);
        self.read(&form, reach);
        if entered {
            self.forcing.pop();
        }
    }

    /// Read `type_`, a call of the member `called`, by what the member's body holds.
    fn meet(&mut self, type_: &Term, called: &Member, reach: &mut Reach) {
        // A recursive call reduction left folded, stuck on what it is handed, answers what its body answers at some instance: a structure the body meets is met here, and an argument at a parameter the body holds continues the path, as an argument at a parameter a structure holds does. An argument past the member's leading lambdas, or a field's own past a field ([`placed`]), is read as held, nothing stating what is made of it, as positivity's walk reads it at `Mixed`.
        //
        // What a parameter is applied to, or taken apart into, is not recorded: the strict walk met this call, or one it is an unfolding of, by a summary that bounds every unfolding ([`Summary`]), so it read such an argument at `Mixed` and refused the set.
        let members = self.members_hold(called.recursion(), reach.relevant);
        let member = &members[called.index()];
        reach.structures.extend(&member.structures);
        let (_, steps) = call_path(type_);
        for (place, argument) in placed(&steps) {
            let continues = place
                .and_then(|place| member.params.get(place).copied())
                .unwrap_or(true);
            if continues {
                self.position(argument, reach);
            }
        }
    }

    /// Read a position by its form, which is no call of a member.
    fn read(&mut self, Form { type_, parts }: &Form, reach: &mut Reach) {
        match &**type_ {
            Subterm::Var(var) => {
                if let Some(free) = var.as_free()
                    && reach.binders.contains(free)
                {
                    reach.held.insert(*free);
                }
            }
            // Of a function, the result eta applies both sides to fresh binders at, its domain no part of either. A stuck `match` is the arms it reduces to, as the walk for positivity reads one: every instance of the record's parameters takes one of them.
            Subterm::TupleType(_) => self.positions(parts, reach),
            Subterm::FuncType(_) if reach.relevant => self.positions(parts, reach),
            Subterm::Match(_) if type_.reach() == 0 => {
                let outside = mem::replace(&mut self.ahead_of_an_arm, self.forcing.len());
                self.positions(parts, reach);
                self.ahead_of_an_arm = outside;
            }
            Subterm::StructType(StructType {
                name,
                params: arguments,
                ..
            }) => {
                // One outside the set is judged: the strict walk refused what reaches one that is not.
                if self.declarations.struct_(name).is_some() {
                    reach.structures.insert(*name);
                }
                if arguments.is_empty() {
                    return;
                }
                let fields = self.fields_hold(name);
                for (place, argument) in arguments.iter().enumerate() {
                    if fields
                        .iter()
                        .any(|field| field.params.get(place) == Some(&true))
                    {
                        self.position(argument, reach);
                    }
                }
            }
            // Sorts name nothing, and an instance names a declaration, which no parameter is.
            Subterm::Sort(_) | Subterm::Instance(_) => {}
            // A function's result at a proposition is compared unread, so eta applies nothing there.
            Subterm::FuncType(_) => {}
            // Two values of an inductive or of a carrier are compared by their own forms, and eta projects nothing out of one: the path ends.
            Subterm::InductType(_) | Subterm::Intrinsic(_) => {}
            // The forms the walk for positivity cannot see through, which it reads at `Mixed`: a structure standing under one is refused there, as not strictly positive.
            Subterm::Apply(_)
            | Subterm::Func(_)
            | Subterm::Tuple(_)
            | Subterm::Variant(_)
            | Subterm::Match(_)
            | Subterm::Struct(_)
            | Subterm::Proj(_)
            | Subterm::Let(_)
            | Subterm::Metavar(_) => {}
        }
    }
}

/// A declaration opened for analysis: its parameter binders, and every piece of it the walk consumes.
#[derive(Debug)]
struct Split {
    params: Vec<Free>,
    /// Which of `params` is a type parameter ([`answers_a_type`]), which a datum carries none of.
    type_params: Vec<bool>,
    parts: Vec<Piece>,
}

/// One walkable piece of a declaration: a constructor payload binder, a struct field or an index a constructor targets, named so a rejection can point at it.
#[derive(Debug)]
struct Piece {
    part: DeclaredPart,
    /// The payload's type or the field's, or the index itself.
    term: Term,
    stands: Stands,
}

/// How a piece stands in its declaration, which decides what it is read at ([`Walk::piece`]).
#[derive(Debug)]
enum Stands {
    /// Held by a value of the declaration.
    Held,
    /// An index a constructor targets, beside the type its position states.
    Targeted(Option<Term>),
}

impl Split {
    fn of<D: Driver>(
        driver: &mut D,
        declarations: Declarations<'_>,
        name: &Global,
    ) -> Result<Self, D::Error> {
        if let Some(declaration) = declarations.induct(name) {
            let params = binders(driver, declaration.arity());
            let type_params = type_parameters(driver, declaration.arity())?;
            let arguments = params.iter().map(Term::free_var).collect::<Vec<_>>();
            let mut parts = Vec::new();

            // The index *binder types* are deliberately not walked. They describe the family's arity, not its carrier: they exist to typecheck the index arguments a constructor targets and store nothing, so what a declaration contains is witnessed by its constructors' payloads and targets. `Eq(@A : Type) : (x : A, y : A)` is `Strict` in `A` because `refl(@z : A)` has an `A` payload, and walking `x : A` on top of that would only cost the vector its precision — enough to reject the sound `induct Wit | tied(a : Wit, b : Wit, p : Eq()(a, b)) end`.
            //
            // Nor do they need to guard a self-reference. `induct Foo : (x : Foo) -> Type` does not elaborate: `x : Foo` requires `Foo` to already be a type, and it is a family until applied to the very index being declared. The elaborator rejects it on kinding before positivity ever runs.
            //
            // Index *arguments* at an occurrence site are a different position that shares the word, and stay `Mixed` — see `walk`.
            for (tag, constructor) in declaration.constructors() {
                // The terminal is the constructed type, not a payload: the family there is *always* a recursive occurrence and is skipped, which `labelled` does by ignoring the telescope's `Done`.
                let payload = constructor.open(&arguments);
                for (member, type_) in labelled(driver, &payload) {
                    parts.push(Piece {
                        part: DeclaredPart::Payload {
                            constructor: tag.clone(),
                            member,
                        },
                        term: type_,
                        stands: Stands::Held,
                    });
                }
                // The terminal's indices are what an occurrence's index is equated with. A match on the family holds the two equal, so `wit(): (A)` makes whatever fills `A` an index of every `Wit(…)(E)` matched on, and `c(): ((Bad(True)) -> False)` makes a `Bad(P)` a proof that `P` is `(Bad(True)) -> False`: each is read as an occurrence's index is.
                let indices = terminal(driver, &payload);
                let types = along(&declaration.indices_at(&arguments), &indices);
                parts.extend(indices.into_iter().zip(types).map(|(index, type_)| Piece {
                    part: DeclaredPart::Target {
                        constructor: tag.clone(),
                    },
                    term: index,
                    stands: Stands::Targeted(type_),
                }));
            }

            return Ok(Self {
                params,
                type_params,
                parts,
            });
        }

        let declaration = declarations
            .struct_(name)
            .expect("every analyzed name is an inductive or a struct");
        let params = binders(driver, &declaration.arity);
        let type_params = type_parameters(driver, &declaration.arity)?;
        let arguments = params.iter().map(Term::free_var).collect::<Vec<_>>();
        let parts = labelled(driver, &declaration.fields_at(&arguments))
            .into_iter()
            .map(|(member, type_)| Piece {
                part: DeclaredPart::Field(member),
                term: type_,
                stands: Stands::Held,
            })
            .collect();

        Ok(Self {
            params,
            type_params,
            parts,
        })
    }
}

/// One fresh binder per entry of a parameter telescope, carrying the declared hints so a diagnostic reads in the user's own names.
pub fn binders<D: Driver, B: Bound>(driver: &mut D, params: &Telescope<B>) -> Vec<Free> {
    params
        .labels()
        .into_iter()
        .map(|label| {
            let hint = (!label.is_empty()).then_some(label);
            driver.fresh(hint)
        })
        .collect::<Vec<_>>()
}

/// Split an opened telescope into `(label, type)` entries, minting a fresh binder per entry so each later type holds free occurrences rather than dangling de Bruijn indices — the precondition for reducing it at all.
pub fn labelled<D: Driver, B: Bound>(
    driver: &mut D,
    telescope: &Telescope<B>,
) -> Vec<(MemberLabel, Term)> {
    let mut entries = Vec::new();
    let mut cursor = telescope.cursor();
    while let Some(Entry {
        hint,
        domain: type_,
        ..
    }) = cursor.entry()
    {
        let label = match hint.filter(|hint| !hint.is_empty()) {
            Some(hint) => MemberLabel::Written(hint.to_string()),
            None => MemberLabel::Place(cursor.args().len()),
        };
        entries.push((label, type_));
        cursor.advance_fresh(|hint| driver.fresh(hint.filter(|hint| !hint.is_empty())));
    }
    entries
}

/// Each argument a path's steps apply, with its place among the member's own, the path's before its first field: none for a field's own, past it.
fn placed(steps: &[Segment]) -> impl Iterator<Item = (Option<usize>, &Term)> {
    let own = steps
        .iter()
        .position(|step| matches!(step, Segment::Field(_)))
        .unwrap_or(steps.len());

    steps
        .iter()
        .enumerate()
        .flat_map(move |(step, segment)| {
            segment
                .arguments()
                .iter()
                .map(move |argument| (step < own, argument))
        })
        .enumerate()
        .map(|(place, (own, argument))| (own.then_some(place), argument))
}

/// What stands past a telescope's last entry, each entry opened at a fresh binder.
fn terminal<D: Driver, B: Bound>(driver: &mut D, telescope: &Telescope<B>) -> B {
    let mut cursor = telescope.cursor();
    while !cursor.is_done() {
        cursor.advance_fresh(|hint| driver.fresh(hint.filter(|hint| !hint.is_empty())));
    }
    cursor.body().expect("a cursor past every entry")
}

/// One declaration's occurrences under the current parameter estimates, and the first reduction the driver refused while finding them.
fn sweep<D: Driver>(
    driver: &mut D,
    consulted: &mut Consulted<'_>,
    vectors: &Vectors,
    split: &Split,
) -> (BTreeMap<Target, Polarity>, Option<D::Error>) {
    let mut climbs = Climbs::default();
    let mut found = BTreeMap::new();
    let mut refused = None;
    for part in &split.parts {
        let mut walk = Walk::over(driver, consulted, &mut climbs, vectors, split);
        walk.piece(part);
        for (target, polarity) in walk.found {
            found
                .entry(target)
                .and_modify(|entry: &mut Polarity| *entry = entry.join(polarity))
                .or_insert(polarity);
        }
        refused = refused.or(walk.refused);
    }
    (found, refused)
}

/// How a family a declaration's reduct names bears on the occurrence relation, which the fixpoint reads and the walk's skip reads by the same rule ([`Walk::names_a_target`]).
enum Bearing {
    /// One of the set: its occurrence is an edge a path may take.
    Member,
    /// One outside the set its driver has judged: no path through it returns to the set.
    Sink,
    /// One outside the set its driver has not judged: what it reaches is unread, so the fixpoint reads it as reaching the declaration walked.
    Unjudged,
}

/// How the family `name` bears on the occurrence relation over the set `vectors` computes, or the driver's refusal to read it.
fn bearing<D: Driver>(driver: &D, vectors: &Vectors, name: &Global) -> Result<Bearing, D::Error> {
    match vectors.computed.contains_key(name) {
        true => Ok(Bearing::Member),
        false => Ok(match driver.judged(name)? {
            true => Bearing::Sink,
            false => Bearing::Unjudged,
        }),
    }
}

/// The two fixpoints, run together over the whole declaration set to stability, beside the first reduction the driver refused, and the declaration whose walk it was.
///
/// Whole-set rather than declaration-by-declaration because a single ordered pass gets the wrong answer twice over. `Node(V)` mentions itself, so its own vector is an input to computing it; and in the mutual pair `A(X) | a(B(X))` / `B(X) | b(f : (X) -> Nat)`, `A` only learns that it is negative in `X` on the round after `B` does. Seeding at `Unused` and joining upward computes the least fixpoint, which is the right one: an inductive declaration *is* the least fixpoint of its own unfolding.
///
/// **A declaration is read again only where a vector it read has moved.** A walk reads the vector of a family where it meets an occurrence of it, and each occurrence it meets is an edge, so what a declaration names is all its reading can rest on. The rounds take the declarations in name order, one whose vector moved sending back the ones that read it before.
fn fixpoint<D: Driver>(
    driver: &mut D,
    consulted: &mut Consulted<'_>,
    split: &BTreeMap<Global, Split>,
) -> (Vectors, Occurrences, Option<(Global, D::Error)>) {
    let mut vectors = Vectors {
        computed: split
            .iter()
            .map(|(name, entry)| (*name, vec![Polarity::Unused; entry.params.len()]))
            .collect(),
    };
    let mut occurrences: Occurrences = BTreeMap::new();
    let mut exhausted = None;
    // Which declarations named each when they were last read, or before.
    let mut readers: BTreeMap<Global, BTreeSet<Global>> = BTreeMap::new();
    let mut due = split.keys().copied().collect::<BTreeSet<_>>();

    while !due.is_empty() {
        let mut round = mem::take(&mut due);
        while let Some(name) = round.pop_first() {
            let entry = &split[&name];
            let (found, refused) = sweep(driver, consulted, &vectors, entry);
            if exhausted.is_none()
                && let Some(error) = refused
            {
                exhausted = Some((name, error));
            }

            let mut vector = vec![Polarity::Unused; entry.params.len()];
            let mut edges: BTreeMap<Global, Polarity> = BTreeMap::new();
            for (target, polarity) in found {
                match target {
                    Target::Param(index) => vector[index] = vector[index].join(polarity),
                    // A member's binder is tracked only inside a summary, which records it under the member.
                    Target::Local(_) | Target::PassedOver(_) => {}
                    Target::Decl(other) => {
                        // A family outside the set its driver has not judged is no sink: what it reaches is unread, so it is read as reaching this declaration again, at `Mixed`. One whose read the driver refuses leaves the walk unfinished, as a reduction it refuses does.
                        let (other, polarity) = match bearing(driver, &vectors, &other) {
                            Ok(Bearing::Member | Bearing::Sink) => (other, polarity),
                            Ok(Bearing::Unjudged) => (name, polarity.compose(Polarity::Mixed)),
                            Err(error) => {
                                exhausted.get_or_insert((name, error));
                                (name, polarity.compose(Polarity::Mixed))
                            }
                        };
                        edges
                            .entry(other)
                            .and_modify(|entry| *entry = entry.join(polarity))
                            .or_insert(polarity);
                    }
                }
            }

            for other in edges.keys() {
                readers.entry(*other).or_default().insert(name);
            }
            occurrences.insert(name, edges);
            if vectors.computed.get(&name) != Some(&vector) {
                vectors.computed.insert(name, vector);
                // One still to come this round reads the vector as it stands now.
                let read = readers.get(&name).into_iter().flatten().copied();
                due.extend(read.filter(|reader| !round.contains(reader)));
            }
        }
    }

    (vectors, occurrences, exhausted)
}

/// The first of `names` that reaches itself through a path that is not strict, where one does: the acceptance test, read off the strongly connected components of `occurrences` ([`strongly_connected()`]).
///
/// **A declaration is refused where an occurrence inside its component is not strict.** What it reaches itself at is the join, over every path back to it, of what the path's occurrences compose to. Such a path stays in its component, and one passes by any occurrence there. A composition no part of which is [`Polarity::Unused`] is strict where every part is and nowhere else, and so is a join. So one search answers for every declaration, in the size of the relation, where closing it would find at what polarity each declaration reaches each other: a table of all of them by all of them, filled a step of a path at a time.
///
/// This is what removes any need for the check to know which declarations were declared as one mutually recursive group. That grouping lives on the item holding the entries (`Item::Nominal`) and not on an entry, so asking "who else is in my group" would mean reaching outside the registry; a component holds every member of every cycle by construction.
fn unaccepted<'n>(occurrences: &Occurrences, names: &'n [Global]) -> Option<&'n Global> {
    let named = |owner: &Global| {
        let edges = occurrences.get(owner).into_iter().flatten();
        edges.filter(|(_, polarity)| **polarity != Polarity::Unused)
    };
    let components = strongly_connected(names.iter().copied(), |owner| {
        named(&owner).map(|(other, _)| *other).collect::<Vec<_>>()
    });
    let refused = components
        .iter()
        .filter(|members| {
            members.iter().flat_map(named).any(|(other, polarity)| {
                !polarity.accepting() && members.binary_search(other).is_ok()
            })
        })
        .flatten()
        .collect::<BTreeSet<_>>();

    names.iter().find(|name| refused.contains(name))
}

/// At what polarity `target` occurs in each declaration that reaches it, itself among them where it does: the join, over every path from the declaration to `target`, of what the path's occurrences compose to. Climbed back from `target`, a declaration read again where one it names is found higher.
fn reaching(occurrences: &Occurrences, target: &Global) -> BTreeMap<Global, Polarity> {
    let mut owners: BTreeMap<Global, Vec<(Global, Polarity)>> = BTreeMap::new();
    for (owner, edges) in occurrences {
        for (other, polarity) in edges {
            owners.entry(*other).or_default().push((*owner, *polarity));
        }
    }

    let mut reached = BTreeMap::new();
    let mut climbed = vec![(*target, Polarity::Strict)];
    while let Some((other, back)) = climbed.pop() {
        for (owner, polarity) in owners.get(&other).into_iter().flatten() {
            let found = reached.entry(*owner).or_insert(Polarity::Unused);
            let joined = found.join(polarity.compose(back));
            if *found != joined {
                *found = joined;
                climbed.push((*owner, joined));
            }
        }
    }

    reached
}

/// Name the piece of `name` that a non-strict path back to `name` starts from.
///
/// Runs only on the error path, which is why the fixpoint above can stay a plain polarity join with no provenance threaded through it. Re-walking one declaration part by part is cheap here and gives a message that points at real source: `Toml`, rejected through `Toml → Map → Node → Toml`, still names the `table` payload the path leaves from.
///
/// Reached only when the fixpoint refused no reduction, so the verdict is the rule's. A reduction this re-walk has refused can only cost the message its part, which the fallback below covers.
fn refusal<D: Driver>(
    driver: &mut D,
    consulted: &mut Consulted<'_>,
    split: &BTreeMap<Global, Split>,
    vectors: &Vectors,
    occurrences: &Occurrences,
    name: &Global,
) -> NotPositive {
    let entry = &split[name];
    let reached = reaching(occurrences, name);
    let mut climbs = Climbs::default();
    for part in &entry.parts {
        let mut walk = Walk::over(driver, consulted, &mut climbs, vectors, entry);
        walk.piece(part);

        for (target, polarity) in walk.found {
            let Target::Decl(other) = target else {
                continue;
            };
            // A direct self-occurrence stands on its own; anything else has to find its way back, and `reached` says how.
            let back = match other == *name {
                true => Polarity::Strict,
                // A family outside the set its driver has not judged reaches back as the fixpoint read it.
                false
                    if !split.contains_key(&other)
                        && !matches!(driver.judged(&other), Ok(true)) =>
                {
                    Polarity::Mixed
                }
                false => match reached.get(&other) {
                    Some(back) => *back,
                    None => continue,
                },
            };
            let through = polarity.compose(back);
            if !through.accepting() {
                return NotPositive {
                    name: *name,
                    part: part.part.clone(),
                    type_: part.term.clone(),
                    polarity: through,
                };
            }
        }
    }

    // The parts were re-walked under the final vectors, so one of them always reproduces the offending path. Fall back to the declaration alone rather than panicking on a diagnostic.
    NotPositive {
        name: *name,
        part: DeclaredPart::Whole,
        type_: Term::type_ground(),
        polarity: *reached
            .get(name)
            .expect("a declaration is refused for reaching itself"),
    }
}

/// What an occurrence the walk found refers to.
///
/// The two live in one relation because they come from one traversal: the parameter fixpoint consumes the `Param` entries and the occurrence relation consumes the `Decl` entries, so there is exactly one place in the compiler that knows the per-`Subterm` polarity rules.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
enum Target {
    /// The `index`th parameter binder of the declaration being walked.
    Param(usize),
    /// Another declaration, by qualified name — including the walked declaration itself, which is how a recursive occurrence is recorded.
    Decl(Global),
    /// A parameter of a recursive member whose unfolding a walk summarizes, by the binder it was opened at ([`Summary`]): no declaration's target, recorded only inside a summary.
    Local(Free),
    /// Such a parameter standing where a parameter is passed over — an annotation, or a datum where it is a type parameter — which a declaration standing there is not ([`Summary::passed_over`]). Its polarity says nothing; that it was met does.
    PassedOver(Free),
}

/// A recursive member opened for summarizing: its parameters' binders, which of them is a type parameter, its body at those binders, and its type.
struct OpenedMember {
    params: Vec<Free>,
    type_params: Vec<bool>,
    body: Term,
    type_: Term,
}

/// What a recursive member's unfolding holds, read where a walk meets the member again on its own path: the polarity each of its parameters stands at in its body, which of them stand where a parameter is passed over, and every other target it reaches, a declaration, the declaration's parameter or an enclosing member's, its type read as an annotation. The least fixpoint over its group's members, so it bounds every finite unfolding.
#[derive(Debug, Clone, PartialEq)]
struct Summary {
    params: Vec<Polarity>,
    /// Which parameters stand in an annotation, or as a type parameter in a datum, where a parameter is passed over and a declaration is read: an argument for one is read as an annotation, as its unfolding would read what the argument names there.
    passed_over: Vec<bool>,
    found: BTreeMap<Target, Polarity>,
}

/// At what polarity each declaration occurs inside each other declaration — `relation[owner][mentioned]`. Transient: it exists to answer the acceptance test and is discarded, which is why nothing persists it the way parameter polarities are persisted.
type Occurrences = BTreeMap<Global, BTreeMap<Global, Polarity>>;

/// Each analyzed declaration's parameter polarities as the fixpoint currently estimates them.
///
/// A name absent from the map is outside the set under analysis, and answers as its driver holds it ([`Driver::polarity`]): [`Polarity::Mixed`], never `Unused`, where the driver holds no vector for it.
#[derive(Debug)]
struct Vectors {
    computed: BTreeMap<Global, Vec<Polarity>>,
}

impl Vectors {
    fn at<D: Driver>(&self, driver: &D, name: &Global, index: usize) -> Polarity {
        match self.computed.get(name) {
            Some(vector) => vector.get(index).copied().unwrap_or(Polarity::Mixed),
            None => driver.polarity(name, index),
        }
    }
}

/// One declaration's traversal: where it mentions its own parameters, and where it mentions other declarations.
struct Walk<'a, 'd, D: Driver> {
    driver: &'a mut D,
    /// The declaration's parameter binders as this traversal opened them, in declaration order. `Target::Param(i)` is a free occurrence of `params[i]`.
    params: Vec<Free>,
    vectors: &'a Vectors,
    /// Which of `params` is a type parameter, which a datum carries none of.
    type_params: Vec<bool>,
    /// What the analysis this traversal is part of has read of each declaration.
    consulted: &'a mut Consulted<'d>,
    /// The parameters of the recursive members whose unfoldings this traversal summarizes, as their bodies were opened: what [`Target::Local`] records.
    locals: Vec<Free>,
    /// Which of `locals` is a type parameter, which a datum carries none of.
    type_locals: BTreeSet<Free>,
    /// The climbs this traversal is a step of, and what the reading of the declaration has found of each group's members ([`Summary`]).
    climbs: &'a mut Climbs<RecursionAt, Vec<Summary>>,
    /// Definitions already unfolded on this traversal. A type-level `let` can be mentioned from many positions, and a recursive group can mention itself; without this the sweep in `blocked` would not terminate.
    unfolded: BTreeSet<Mention>,
    /// The members of a recursion this walk is already inside, innermost last — the path, not the traversal.
    ///
    /// [`Self::unfolded`] cannot serve, since it is never popped. A stack rather than a set because it is popped on the way out: two *sibling* occurrences of one member sit on different paths and must each still force, or an occurrence that is `Strict` would read `Mixed` and the declaration holding it would be refused.
    forcing: Vec<Member>,
    /// The nodes this traversal has entered. A node entered again at the same polarity inside the same members, read the same way, records what it recorded, so a node a reduct shares is walked once however many paths reach it — where [`Self::forcing`]'s sibling occurrences, on paths inside different members, are each still walked.
    entered: HashSet<Keyed<Entered>>,
    /// How what is walked now is read: as what a type holds, or as an annotation no reduct holds.
    reading: Reading,
    found: BTreeMap<Target, Polarity>,
    /// The first reduction the driver refused on this traversal, kept for [`positivity_vectors`] to report.
    refused: Option<D::Error>,
    /// Whether each node this traversal asked of names what a verdict reads ([`Walk::names_a_target`]), held so the address stays the node's.
    naming: HashMap<Addressed, bool>,
}

/// What one call of [`positivity_vectors`] has read of the declarations, each read once: it follows from the names of the set, from what the driver judged and from the bodies it holds, none of which a traversal, a summary's estimate or a round of the vectors changes.
struct Consulted<'d> {
    /// The classification of data, and the declarations analysed.
    data: Data<'d>,
    /// Whether each declaration reaches what a verdict reads through what it unfolds to ([`Walk::reaches_a_target`]).
    reaching: HashMap<Global, bool>,
    /// What each declaration names of its own ([`Walk::named`]).
    named: HashMap<Global, Named>,
}

impl<'d> Consulted<'d> {
    /// Nothing read yet of `declarations`.
    fn of(declarations: Declarations<'d>) -> Self {
        Self {
            data: Data::new(declarations),
            reaching: HashMap::new(),
            named: HashMap::new(),
        }
    }
}

/// A node told apart by its address, and held so the address stays the node's.
struct Addressed(Term);

impl PartialEq for Addressed {
    fn eq(&self, other: &Self) -> bool {
        self.0.identity() == other.0.identity()
    }
}

impl Eq for Addressed {}

impl Hash for Addressed {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.0.identity().hash(state);
    }
}

/// What a declaration names of its own: whether it is a family that is no sink, or a body holding a free variable or a metavariable; the families it names; and the declarations it refers to.
#[derive(Clone, Default)]
struct Named {
    open: bool,
    families: BTreeSet<Global>,
    refers: BTreeSet<Global>,
}

/// The type each of `arguments` stands at in `telescope`, each entry instantiated at the arguments before it; `None` past the telescope's last entry.
fn along<B: Bound>(telescope: &Telescope<B>, arguments: &[Term]) -> Vec<Option<Term>> {
    let mut types = Vec::with_capacity(arguments.len());
    let mut cursor = telescope.cursor();
    for argument in arguments {
        let type_ = cursor.entry().map(|entry| entry.domain);
        // Past the last entry there is nothing to step over: an argument the telescope does not take stands at no type, and typing refuses the count.
        if type_.is_some() {
            cursor.advance(argument.clone());
        }
        types.push(type_);
    }
    types
}

/// Whether a binder at `type_` is a type parameter, and a definition at it stands for a type: every value of it a type, or a function answering one once applied to everything it takes (`codomain`). A datum can apply such a value but never take apart what it answers. A tuple holding a type is none: a datum can project its other components and compute on them, as it can on a value parameter.
pub fn answers_a_type<D: Driver>(driver: &mut D, type_: &Term) -> Result<bool, D::Error> {
    Ok(matches!(
        codomain(driver, type_)?.as_deref(),
        Some(Subterm::Sort(_))
    ))
}

/// Which of a telescope's entries is a type parameter ([`answers_a_type`]): what a datum carries none of.
fn type_parameters<D: Driver, B: Bound>(
    driver: &mut D,
    params: &Telescope<B>,
) -> Result<Vec<bool>, D::Error> {
    labelled(driver, params)
        .into_iter()
        .map(|(_, type_)| answers_a_type(driver, &type_))
        .collect()
}

/// How a walk reads what it is walking, each reading reading less than the one after it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
enum Reading {
    /// What a type holds: every target where it stands.
    Content,
    /// A value standing where data is expected ([`Data`]): one value at every instance of the declaration's type parameters, so none of them is recorded; a value parameter and a declaration are, where they stand. The element type a list's length carries is not read, here or in an annotation.
    Datum,
    /// What annotates a term and stands in none of its reducts — a stuck `match`'s goal and a list's element type, and a head no arm reads a binder of. No parameter reaches a type through it, so none is recorded; a declaration is, at `Mixed`, as caution, no payload taking apart a value of a family of its own item.
    Annotation,
}

/// What `body` names of its own ([`Named`]), each node read once.
fn body_names(body: &Term) -> Named {
    let mut state = (HashSet::new(), Named::default());
    body.walk(
        &mut state,
        |(seen, named), node| {
            if !seen.insert(Addressed(node.clone())) {
                return Enter::Skip(());
            }
            match &**node {
                Subterm::Var(var) => named.open |= var.as_free().is_some(),
                Subterm::Metavar(_) => named.open = true,
                Subterm::Instance(instance) => {
                    named.refers.insert(instance.name);
                }
                Subterm::InductType(InductType { name, .. })
                | Subterm::StructType(StructType { name, .. }) => {
                    named.families.insert(*name);
                }
                Subterm::Variant(variant) => {
                    named.families.insert(variant.name);
                }
                Subterm::Struct(record) => {
                    named.families.insert(record.name);
                }
                Subterm::Match(matched) => {
                    if let Cases::Induct { family, .. } = &matched.cases {
                        named.families.insert(*family);
                    }
                }
                _ => {}
            }
            Enter::Descend
        },
        |_, _, _| (),
    );
    state.1
}

/// The member of a recursion `term` is a folded call to, if it is one, as its checker tells it ([`Driver::member`]).
///
/// These are the shapes a member's unfolding reproduces, so they are the shapes a cycle in the walk is built from, and the call is the one reduction, conversion and totality read: a member applied past its own parameters, or called through a field of the record it answers, `W(x).0(l)`, is one call. A head that has yet to unfold to one — a definition's name, a function applied that answers one — carries no key and forces unguarded.
pub fn rec_member(driver: &impl Driver, term: &Term) -> Option<Member> {
    let called = term.called()?;

    driver.member(&called.name, &called.universes)
}

/// A node as a walk entered it, at a polarity, read a way, inside the recursive members of its path. Told apart by the node's address, and holding the node, so the address is the node's for as long as the walk keys by it: the walk forces and opens what it reads and drops what it made, and a node met later could take a freed one's address.
struct Entered {
    node: Term,
    polarity: Polarity,
    reading: Reading,
    inside: Vec<Member>,
}

impl PartialEq for Entered {
    fn eq(&self, other: &Self) -> bool {
        self.node.identity() == other.node.identity()
            && self.polarity == other.polarity
            && self.reading == other.reading
            && self.inside == other.inside
    }
}

impl Eq for Entered {}

impl Hash for Entered {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.node.identity().hash(state);
        self.polarity.hash(state);
        self.reading.hash(state);
        self.inside.hash(state);
    }
}

impl<D: Driver> Climbing for Walk<'_, '_, D> {
    type Key = RecursionAt;
    type Found = Vec<Summary>;

    fn climbs(&mut self) -> &mut Climbs<RecursionAt, Vec<Summary>> {
        self.climbs
    }
}

impl<'a, 'd, D: Driver> Walk<'a, 'd, D> {
    /// A traversal of one of `split`'s parts, with nothing found yet.
    fn over(
        driver: &'a mut D,
        consulted: &'a mut Consulted<'d>,
        climbs: &'a mut Climbs<RecursionAt, Vec<Summary>>,
        vectors: &'a Vectors,
        split: &Split,
    ) -> Self {
        Self {
            driver,
            params: split.params.clone(),
            vectors,
            type_params: split.type_params.clone(),
            consulted,
            locals: Vec::new(),
            type_locals: BTreeSet::new(),
            climbs,
            unfolded: BTreeSet::new(),
            forcing: Vec::new(),
            entered: HashSet::new(),
            reading: Reading::Content,
            found: BTreeMap::new(),
            refused: None,
            naming: HashMap::new(),
        }
    }

    fn record(&mut self, target: Target, polarity: Polarity) {
        let skipped = match (&target, self.reading) {
            (Target::Decl(_) | Target::PassedOver(_), _) | (_, Reading::Content) => false,
            (_, Reading::Annotation) => true,
            (Target::Param(index), Reading::Datum) => {
                self.type_params.get(*index).copied().unwrap_or(false)
            }
            (Target::Local(free), Reading::Datum) => self.type_locals.contains(free),
        };
        if skipped {
            // A member's parameter passed over here names, at a meet, whatever its argument is, and a declaration the argument names would be read here: the meet reads that off this ([`Summary::passed_over`]).
            if let Target::Local(free) = target {
                self.record(Target::PassedOver(free), Polarity::Mixed);
            }
            return;
        }
        self.found
            .entry(target)
            .and_modify(|found| *found = found.join(polarity))
            .or_insert(polarity);
    }

    /// Weak-head-reduce `term` when its head could reduce, which is what unfolds a type-level `let` — `Valid(bytes)` inside `struct Str` — into the type former it actually names.
    ///
    /// Forces a recursive call rather than leaving it stuck, because a type may be computed by a recursive definition: what it holds is read off what it unfolds to, and left stuck it would read as `Mixed`.
    ///
    /// Declines in two cases, both of which leave the term to be treated as opaque, which is conservative. [`forceable`] owns the first — a head that cannot move, or a term still under enclosing binders. And a reduction the driver refuses (an exhausted budget on a type-level recursion that will not converge) does not stop the walk: the refusal is kept in [`Walk::refused`], and the flag says so, because [`Walk::walk`] then follows the term's definitions at `Mixed` itself — a refused name would otherwise stand as a bare `Var` that records nothing, and a payload type the driver could not read would be admitted through.
    fn forced(&mut self, term: &Term) -> (Term, bool) {
        if !forceable(term) {
            return (term.clone(), false);
        }
        match self.driver.force(term) {
            Ok(reduced) => (reduced, false),
            Err(error) => {
                if self.refused.is_none() {
                    self.refused = Some(error);
                }
                (term.clone(), true)
            }
        }
    }

    /// A function type: each domain flips, the terminal keeps its polarity.
    ///
    /// A nullary `() -> X` is `Done(X)` — an *empty* domain telescope — so this loop never runs and `X` keeps the polarity it arrived with. That is not an edge case to tolerate but the rule that admits `later(next : () -> Susp(A))`: a zero-argument function is a thunk of its result, so `Susp(A) = now(A) | later(X)` is the polynomial functor it looks like.
    fn arrow(&mut self, telescope: &Telescope<Term>, polarity: Polarity) {
        let flipped = polarity.flip();
        let mut cursor = telescope.cursor();
        // Each binder is fresh so what follows holds free occurrences rather than dangling indices and can be reduced; it is never assumed a type, since the walk reads structure, not sorts.
        while let Some(Entry { domain, .. }) = cursor.entry() {
            self.walk(&domain, flipped);
            cursor.advance_fresh(|hint| self.driver.fresh(hint));
        }
        let terminal = cursor.body().expect("a cursor past every entry");
        self.walk(&terminal, polarity)
    }

    /// A field telescope — a tuple type, a struct's fields, a constructor's payload. Every component keeps the polarity it arrived with: a product is as positive as its factors.
    fn fields(&mut self, telescope: &Telescope<()>, polarity: Polarity) {
        let mut cursor = telescope.cursor();
        while let Some(Entry { domain: field, .. }) = cursor.entry() {
            self.walk(&field, polarity);
            cursor.advance_fresh(|hint| self.driver.fresh(hint));
        }
    }

    /// A nominal type former's arguments, composed against how that former uses each one, each a datum where the parameter it fills is typed at data. `Toml/table(Map(Str, Toml))` is admitted here and nowhere else: `Map` is `Strict` in its value parameter, so the `Toml` inside stays strict.
    fn arguments(
        &mut self,
        name: &Global,
        arguments: &[Term],
        types: &[Option<Term>],
        polarity: Polarity,
    ) {
        for (index, argument) in arguments.iter().enumerate() {
            let used = self.vectors.at(self.driver, name, index);
            let type_ = types.get(index).and_then(Option::as_ref);
            self.value_at(argument, type_, polarity.compose(used));
        }
    }

    /// A stuck `match`, read as what it reduces to: every instance reduces it to one arm, its binders supplied by the head or by the instance the `match` states, so each arm is read at the polarity the `match` stands at, opened against fresh binders, and the suppliers at `Mixed` where an arm reads one of its binders. Where none does they only select an arm, whose reading the arms' join bounds, and are read as annotations, as the goal and a list's element type are.
    ///
    /// A `match` whose goal is data is a datum whole, and a head whose cases state a data carrier — a `Bool`, a `Nat`, `Bytes`, a list of data — is one.
    fn stuck(&mut self, matched: &Match, polarity: Polarity) {
        let reading = match self.is_data(&matched.goal) {
            true => Reading::Datum,
            false => Reading::Content,
        };
        let head_type = match &matched.cases {
            Cases::Bool { .. } => Some(Term::intrinsic(Intrinsic::BoolType)),
            Cases::Switch { keys, .. } => Some(keys.carrier()),
            Cases::FreeMonoid { carrier } => Some(match carrier {
                Carrier::Nat { .. } => Term::intrinsic(Intrinsic::NatType),
                Carrier::Bytes { .. } => Term::intrinsic(Intrinsic::BytesType),
                Carrier::List { elem, .. } => Term::intrinsic(Intrinsic::ListType(elem.clone())),
            }),
            Cases::Induct { .. } => None,
        };

        self.within(reading, |walk| {
            let opened = opened(walk.driver, matched);
            for arm in &opened.arms {
                walk.walk(arm, polarity);
            }
            for (position, supplier) in opened.suppliers.iter().enumerate() {
                match opened.reads_a_binder {
                    // The head is the first supplier, and the one its cases type.
                    true => {
                        let type_ = head_type.as_ref().filter(|_| position == 0);
                        walk.value_at(supplier, type_, Polarity::Mixed);
                    }
                    false => walk.annotation(supplier),
                }
            }
            for annotation in &opened.annotations {
                walk.annotation(annotation);
            }
        });
    }

    /// Walk a piece of the declaration: what a value of it holds at `Strict`, and an index a constructor targets as an occurrence's index is, at `Mixed` and as a datum where its type is data. The index's type is read only where the index names what a verdict reads.
    fn piece(&mut self, piece: &Piece) {
        match &piece.stands {
            Stands::Held => self.walk(&piece.term, Polarity::Strict),
            Stands::Targeted(type_) => {
                if self.names_a_target(&piece.term) {
                    self.value_at(&piece.term, type_.as_ref(), Polarity::Mixed);
                }
            }
        }
    }

    /// Walk `term` as an annotation ([`Reading::Annotation`]), at `Mixed`.
    fn annotation(&mut self, term: &Term) {
        self.within(Reading::Annotation, |walk| walk.walk(term, Polarity::Mixed));
    }

    /// Walk `term` at `polarity`, as a datum ([`Reading::Datum`]) where `type_` is data, the type its position states.
    fn value_at(&mut self, term: &Term, type_: Option<&Term>, polarity: Polarity) {
        match type_.is_some_and(|type_| self.is_data(type_)) {
            true => self.within(Reading::Datum, |walk| walk.walk(term, polarity)),
            false => self.walk(term, polarity),
        }
    }

    /// Whether `term` names what a verdict reads: a parameter or a local of this traversal, a family of the set or one its driver has not judged, a metavariable, or a declaration or a local's definition that reaches one. A term that names none of these records nothing but families the driver judged, each a sink of the occurrence relation, so walking it decides nothing.
    fn names_a_target(&mut self, term: &Term) -> bool {
        term.walk(
            self,
            |walk, node| {
                if let Some(known) = walk.naming.get(&Addressed(node.clone())) {
                    return Enter::Skip(*known);
                }
                match walk.names_itself(node) {
                    true => {
                        walk.naming.insert(Addressed(node.clone()), true);
                        Enter::Skip(true)
                    }
                    false => Enter::Descend,
                }
            },
            |walk, node, mut children| {
                let named = children.any(|named| named);
                walk.naming.insert(Addressed(node.clone()), named);
                named
            },
        )
    }

    /// Whether the node itself, apart from its children, names what a verdict reads ([`Walk::names_a_target`]).
    fn names_itself(&mut self, node: &Term) -> bool {
        match &**node {
            Subterm::Var(var) => match var.as_free() {
                Some(free) if self.params.contains(free) || self.locals.contains(free) => true,
                Some(free) => match self.driver.unfold(free).cloned() {
                    Some(definition) => recurse(|| self.names_a_target(&definition)),
                    None => false,
                },
                None => false,
            },
            Subterm::Metavar(_) => true,
            Subterm::Instance(instance) => self.reaches_a_target(&instance.name),
            Subterm::InductType(InductType { name, .. })
            | Subterm::StructType(StructType { name, .. }) => self.is_no_sink(name),
            Subterm::Variant(variant) => self.is_no_sink(&variant.name),
            Subterm::Struct(record) => self.is_no_sink(&record.name),
            Subterm::Match(matched) => match &matched.cases {
                Cases::Induct { family, .. } => self.is_no_sink(family),
                _ => false,
            },
            _ => false,
        }
    }

    /// Whether the declaration `name` reaches what a verdict reads through what it unfolds to, at any depth of the declarations it refers to: a family that is no sink, or a body holding a free variable or a metavariable.
    fn reaches_a_target(&mut self, name: &Global) -> bool {
        if let Some(known) = self.consulted.reaching.get(name) {
            return *known;
        }
        let mut seen = BTreeSet::from([*name]);
        let mut pending = vec![*name];
        while let Some(next) = pending.pop() {
            if let Some(known) = self.consulted.reaching.get(&next) {
                match known {
                    true => {
                        self.consulted.reaching.insert(*name, true);
                        return true;
                    }
                    false => continue,
                }
            }
            let named = self.named(&next);
            if named.open || named.families.iter().any(|family| self.is_no_sink(family)) {
                self.consulted.reaching.insert(*name, true);
                return true;
            }
            for referred in named.refers {
                if seen.insert(referred) {
                    pending.push(referred);
                }
            }
        }
        // Everything the declaration reaches was seen and none reaches a target, so none of them does.
        for each in seen {
            self.consulted.reaching.insert(each, false);
        }
        false
    }

    /// What the declaration `name` names of its own ([`Named`]): a family, whether it is no sink; a definition, what its body names; a declaration the driver holds no body of, nothing: reduction unfolds it to nothing either, so the walk reads it as written, where an instance names no parameter.
    fn named(&mut self, name: &Global) -> Named {
        if let Some(known) = self.consulted.named.get(name) {
            return known.clone();
        }
        let family = self.vectors.computed.contains_key(name)
            || self.driver.induct_decl(name).is_some()
            || self.driver.struct_decl(name).is_some();
        let named = match family {
            true => Named {
                open: self.is_no_sink(name),
                ..Named::default()
            },
            false => match self.driver.body(name).cloned() {
                Some(body) => body_names(&body),
                None => Named::default(),
            },
        };
        self.consulted.named.insert(*name, named.clone());
        named
    }

    /// Whether the family `name` is no sink of the occurrence relation ([`bearing`]): one of the set, or one its driver has not judged or whose read it refuses, which the fixpoint reads as reaching the declaration walked.
    fn is_no_sink(&mut self, name: &Global) -> bool {
        !matches!(bearing(self.driver, self.vectors, name), Ok(Bearing::Sink))
    }

    /// Run `read` reading no more than `reading` reads: a reading entered inside another that reads less keeps the outer one.
    fn within(&mut self, reading: Reading, read: impl FnOnce(&mut Self)) {
        let outer = self.reading;
        self.reading = outer.max(reading);
        read(self);
        self.reading = outer;
    }

    /// Whether `type_` is data, a reduction the classification refuses kept as the walk keeps its own.
    fn is_data(&mut self, type_: &Term) -> bool {
        self.consulted
            .data
            .is_data(self.driver, type_, &mut self.refused)
    }

    /// The type each of a family's or record's parameters and indices stands at in this occurrence, by position, each instantiated at the arguments before it; `None` past what the entry states, or for a name with no entry. Read off the entry where it is held, the declarations analysed first.
    fn argument_types(
        &self,
        name: &Global,
        params: &[Term],
        indices: &[Term],
    ) -> (Vec<Option<Term>>, Vec<Option<Term>>) {
        let declarations = self.consulted.data.declarations();
        let induct = declarations
            .induct(name)
            .or_else(|| self.driver.induct_decl(name));
        if let Some(declaration) = induct {
            // A family's indices are stated at its parameters, so an occurrence handing it another count of them states no index's type.
            let indices = match params.len() == declaration.arity().len() {
                true => along(&declaration.indices_at(params), indices),
                false => vec![None; indices.len()],
            };
            return (along(declaration.arity(), params), indices);
        }
        let record = declarations
            .struct_(name)
            .or_else(|| self.driver.struct_decl(name));
        match record {
            Some(declaration) => (along(&declaration.arity, params), Vec::new()),
            None => (vec![None; params.len()], vec![None; indices.len()]),
        }
    }

    /// A recursive member met again on its own path, read through its [`Summary`]: each argument at the polarity its parameter stands at in the member's body composed with where the call stands, and as an annotation too where that parameter stands where a parameter is passed over, as the unfolding would read what the argument names there; an argument past the member's parameters at `Mixed`, and every other target its unfolding reaches at where the call stands composed with its own.
    fn meet(&mut self, term: &Term, member: &Member, polarity: Polarity) {
        let summaries = self.summaries(member.recursion());
        let summary = &summaries[member.index()];
        // The member's own arguments are the path's before its first field; a field's own, past it, are read at `Mixed`, as an argument past the member's parameters is.
        let (_, steps) = call_path(term);
        for (place, argument) in placed(&steps) {
            let used = place
                .and_then(|place| summary.params.get(place).copied())
                .unwrap_or(Polarity::Mixed);
            let passed_over = place
                .and_then(|place| summary.passed_over.get(place).copied())
                .unwrap_or(false);
            self.walk(argument, polarity.compose(used));
            if passed_over {
                self.annotation(argument);
            }
        }
        for (target, found) in &summary.found {
            self.record(target.clone(), polarity.compose(*found));
        }
    }

    /// The summary of each of `group`'s members, as the reading of the declaration knows them ([`Climbs::known`]) or by a climb of the group: every member's body walked at `Strict` under the others' current summaries, from every parameter `Unused` and nothing found, each step's reading joined with the estimate it read under, so the estimates only climb.
    fn summaries(&mut self, recursion: &RecursionAt) -> Vec<Summary> {
        let key = Keyed::new(recursion.clone());
        if let Some(summaries) = self.climbs.known(&key) {
            return summaries;
        }
        let members = (0..recursion.length())
            .map(|index| self.opened_member(recursion, index))
            .collect::<Vec<_>>();
        let seed = members
            .iter()
            .map(|member| Summary {
                params: vec![Polarity::Unused; member.params.len()],
                passed_over: vec![false; member.params.len()],
                found: BTreeMap::new(),
            })
            .collect::<Vec<_>>();

        climb(self, key, seed, |walk, estimates| {
            let mut climbed = estimates.clone();
            for (member, summary) in members.iter().zip(&mut climbed) {
                walk.summarize(recursion, member, summary);
            }
            climbed
        })
    }

    /// `group`'s member at `index`, opened at its parameters: its leading lambdas', as totality counts them ([`peel`]).
    fn opened_member(&mut self, recursion: &RecursionAt, index: usize) -> OpenedMember {
        let Peeled {
            params,
            types: domains,
            body,
            ..
        } = peel(self.driver, recursion.member_body(index));
        // A refused reduction reads the binder as a value, and is kept for the analysis to report.
        let type_params = domains
            .iter()
            .map(|domain| {
                answers_a_type(self.driver, domain).unwrap_or_else(|error| {
                    self.refused.get_or_insert(error);
                    false
                })
            })
            .collect::<Vec<_>>();

        OpenedMember {
            params,
            type_params,
            body,
            type_: recursion.member_type(index),
        }
    }

    /// Join into `summary` what one walk of `group`'s `member` finds, its type read as an annotation. The walk is a traversal of its own, with every member of the group on its path, so a member it meets is read by the estimate; it tracks the member's parameters beside this traversal's targets.
    fn summarize(&mut self, recursion: &RecursionAt, member: &OpenedMember, summary: &mut Summary) {
        let mut locals = self.locals.clone();
        locals.extend(&member.params);
        let mut type_locals = self.type_locals.clone();
        type_locals.extend(
            member
                .params
                .iter()
                .zip(&member.type_params)
                .filter(|(_, type_param)| **type_param)
                .map(|(param, _)| *param),
        );
        let mut step = Walk {
            driver: &mut *self.driver,
            params: self.params.clone(),
            vectors: self.vectors,
            type_params: self.type_params.clone(),
            consulted: &mut *self.consulted,
            locals,
            type_locals,
            climbs: &mut *self.climbs,
            unfolded: BTreeSet::new(),
            forcing: (0..recursion.length())
                .map(|member| recursion.member(member))
                .collect(),
            entered: HashSet::new(),
            reading: Reading::Content,
            found: BTreeMap::new(),
            refused: None,
            // What a node names depends on the locals, which the step extends.
            naming: HashMap::new(),
        };
        step.walk(&member.body, Polarity::Strict);
        step.annotation(&member.type_);
        let (mut found, refused) = (step.found, step.refused);
        if self.refused.is_none() {
            self.refused = refused;
        }

        for (position, param) in member.params.iter().enumerate() {
            summary.passed_over[position] |= found.remove(&Target::PassedOver(*param)).is_some();
            let read = found
                .remove(&Target::Local(*param))
                .unwrap_or(Polarity::Unused);
            summary.params[position] = summary.params[position].join(read);
        }
        for (target, polarity) in found {
            summary
                .found
                .entry(target)
                .and_modify(|entry| *entry = entry.join(polarity))
                .or_insert(polarity);
        }
    }

    /// A form the walk cannot see through: descend into every direct child at `Mixed`.
    ///
    /// `Mixed` is a *result*, never a stop. Halting here would let a recursive occurrence hidden inside a stuck `match` arm or a lambda body pass unseen, which is a soundness hole rather than a missed refinement. The descent reuses `Subterm::any_child_term` so a new term former cannot be added without this walk following it.
    fn opaque(&mut self, term: &Term) {
        let subterm: &Subterm = term;
        subterm.any_child_term(&mut |child| {
            self.walk(child, Polarity::Mixed);
            false
        });
        self.blocked(term);
    }

    /// Follow the definitions of an unreducible term's free variables.
    ///
    /// `any_child_term` visits scope bodies closed, so a child that still sits under a binder is one `forced` refused to reduce — and a definition mentioned there would otherwise hide whatever its body names. Walking each such definition's body (which is closed, hence safe to reduce) at `Mixed` closes that gap. A term under no binder was forced, so it needs no following here; the one that was forced and refused is [`Walk::definitions`]'s, from `walk`.
    fn blocked(&mut self, term: &Term) {
        if term.reach() == 0 {
            return;
        }
        self.definitions(term);
    }

    /// Walk the body of every definition `term` names, at `Mixed`. `unfolded` keeps a definition that is mentioned many times, or that mentions itself, from being followed twice.
    fn definitions(&mut self, term: &Term) {
        for name in term.mentions().iter().copied() {
            if !self.unfolded.insert(name) {
                continue;
            }
            let body = match &name {
                Mention::Local(local) => self.driver.unfold(local),
                Mention::Declaration(declaration) => self.driver.body(declaration),
            };
            let Some(body) = body.cloned() else {
                continue;
            };
            self.walk(&body, Polarity::Mixed);
        }
    }

    /// Where `term` mentions this walk's targets, given that `term` itself sits at `polarity`.
    ///
    /// Depth is bought with stack, as every walk over data-shaped depth buys it: a part's reduct is descended into one level per arrow, nothing between the levels is a loop, and the budget is spent only through [`Driver::force`], where a `FuncType` is already a weak-head value. Without the bracket the native stack goes first and the process dies, which is no refusal ([The soundness board](../../documentation/design/soundness/the-soundness-board.md)).
    fn walk(&mut self, term: &Term, polarity: Polarity) {
        recurse(|| self.walk_within(term, polarity));
    }

    fn walk_within(&mut self, term: &Term, polarity: Polarity) {
        // Nothing inside a position the enclosing former never inspects can occur at all — `Unused` composes to `Unused` however deep the walk would go.
        if polarity == Polarity::Unused {
            return;
        }
        if !self.names_a_target(term) {
            return;
        }
        if !self.entered.insert(Keyed::new(Entered {
            node: term.clone(),
            polarity,
            reading: self.reading,
            inside: self.forcing.clone(),
        })) {
            return;
        }

        // A recursive member this path is already inside is not forced again. Forcing it exposes its call one level deeper, every turn under a fresh binder, so no memo on *terms* would ever see a repeat and the descent would not terminate. It is read by the least fixpoint of its unfolding instead ([`Summary`]), which bounds every finite unfolding.
        let member = rec_member(self.driver, term);
        if let Some(met) = member
            .as_ref()
            .filter(|member| self.forcing.contains(member))
        {
            self.meet(term, met, polarity);
            return;
        }
        let (term, refused) = self.forced(term);

        // A recursive call reduction left folded is one no unfolding of gets anywhere, the canonical normal form of a recursion stuck on what it is handed: it is read by the least fixpoint of its group's unfolding, as a call met again on its own path is, and never forced further.
        if !refused && let Some(met) = rec_member(self.driver, &term) {
            self.meet(&term, &met, polarity);
            return;
        }

        // A reduction the driver refused leaves the term as written, and what it names is then read here rather than lost: a bare name would fall to the `Var` arm below and record nothing, which would admit `c(f : D)` with `D` an alias of `(Bad) -> False` whenever unfolding `D` ran out of budget. Following its definitions at `Mixed` is what `opaque` does for every other stuck shape, and it keeps a refusal in the refusing direction.
        if refused {
            self.definitions(&term);
        }
        let entered = match member {
            Some(member) => {
                self.forcing.push(member);
                true
            }
            None => false,
        };

        match &*term {
            // Sorts name nothing, and an instance names a declaration, which no parameter is.
            Subterm::Sort(_) | Subterm::Instance(_) => {}

            // A variable is the occurrence itself, and the one place `opaque` cannot serve: `any_child_term` reports no child here, a `Var`'s identity being the node's own data, so the descent would find nothing and a parameter named this way would keep the `Unused` the fixpoint seeds it at.
            Subterm::Var(var) => {
                if let Some(free) = var.as_free() {
                    if let Some(index) = self.params.iter().position(|param| param == free) {
                        self.record(Target::Param(index), polarity);
                    } else if self.locals.contains(free) {
                        self.record(Target::Local(*free), polarity);
                    }
                }
            }

            Subterm::FuncType(FuncType { telescope, .. }) => self.arrow(telescope, polarity),
            Subterm::TupleType(TupleType { telescope }) => self.fields(telescope, polarity),

            // A nominal occurrence is recorded at the polarity it stands at — `Strict` at the top of a payload, but `Neg` for the `Bad` in `c((Bad) -> False)`. Its arguments are walked *as well*, not instead: `Vec(T, n)` inside `Vec`'s own payload is both a recursive occurrence and a use of `T`.
            Subterm::InductType(InductType {
                name,
                params,
                indices,
                ..
            }) => {
                self.record(Target::Decl(*name), polarity);
                let (param_types, index_types) = self.argument_types(name, params, indices);
                self.arguments(name, params, &param_types, polarity);
                // Indices are not parameters: an inductive is not uniform in them, so nothing can be composed and they stay opaque. The corpus never recurses through one. An index at a data type is a datum.
                for (index, type_) in indices.iter().zip(&index_types) {
                    self.value_at(index, type_.as_ref(), Polarity::Mixed);
                }
            }

            Subterm::StructType(StructType { name, params, .. }) => {
                self.record(Target::Decl(*name), polarity);
                let (param_types, _) = self.argument_types(name, params, &[]);
                self.arguments(name, params, &param_types, polarity);
            }

            Subterm::Intrinsic(intrinsic) => self.intrinsic(intrinsic, polarity, &term),

            // A `match` the reduction left stuck, under no binder this walk has not opened, is read as the arms it reduces to at every instance.
            Subterm::Match(matched) if term.reach() == 0 => self.stuck(matched, polarity),

            Subterm::Apply(_)
            | Subterm::Func(_)
            | Subterm::Tuple(_)
            | Subterm::Variant(_)
            | Subterm::Match(_)
            | Subterm::Struct(_)
            | Subterm::Proj(_)
            | Subterm::Let(_)
            | Subterm::Metavar(_) => self.opaque(&term),
        }

        // Every arm above falls through — the match holds no early return — so the path is popped however the walk leaves it.
        if entered {
            self.forcing.pop();
        }
    }

    /// Intrinsic type formers, matched exhaustively rather than consulted through a side table — so adding an intrinsic forces a polarity decision at compile time instead of inheriting a default.
    fn intrinsic(&mut self, intrinsic: &Intrinsic, polarity: Polarity, term: &Term) {
        match intrinsic {
            // The nullary type formers name nothing.
            Intrinsic::BoolType
            | Intrinsic::NatType
            | Intrinsic::ByteType
            | Intrinsic::IntType
            | Intrinsic::FltType
            | Intrinsic::BytesType
            | Intrinsic::HandleType
            | Intrinsic::LatchType => {}

            // `List` is covariant: a list of `T`s is a finite product of `T`s, so a strict occurrence in the element stays strict. This is the rule that admits `Json/arr(List(Json))` and `Toml/arr(List(Toml))`.
            Intrinsic::ListType(element) => self.walk(element, polarity),

            // A box is read *and* written, so it is invariant in its element.
            Intrinsic::BoxType(element) => self.walk(element, Polarity::Mixed),

            // `Io` is covariant, and by the same reading as `List` rather than by analogy to `Box`.
            //
            // A description of a `T` is operationally the delayed `T` its thunk erasure makes it — `{} -> T`, whose codomain is a strictly positive position. What decides the polarity is what the eliminations can extract, and `Io`'s are *weaker* than `List`'s: `List/get` hands back a `T` outright, while `bind` never exposes the `A` except inside another `Io`, and there is no `Io(T) -> T` for any other rule to lean on. A carrier whose only reader is stricter than a covariant carrier's cannot be less positive than it.
            //
            // This is the rule that admits a step whose continuation is computed by performing an effect — `Step(A) | step(next: Io(Step(A)))`.
            Intrinsic::IoType(result) => self.walk(result, polarity),

            // A length is one number whatever a map makes of the items, so inside a datum or an annotation what the items are is not read. The list is, whole, and says itself what of a declaration it rests on. This is the one operation on a list that answers neither an item nor a list and is handed no function, and the one read so.
            Intrinsic::ListLen { list, .. } if self.reading != Reading::Content => {
                self.walk(list, Polarity::Mixed)
            }

            // Everything remaining is a value or an operation over values, not a type former. Its operands are terms; whatever they mention, they mention at `Mixed`.
            Intrinsic::Bool(_)
            | Intrinsic::Nat(_)
            | Intrinsic::NatEql(..)
            | Intrinsic::NatAdd(..)
            | Intrinsic::NatSub(..)
            | Intrinsic::NatMul(..)
            | Intrinsic::NatDiv { .. }
            | Intrinsic::NatRem { .. }
            | Intrinsic::NatLe(..)
            | Intrinsic::NatAnd(..)
            | Intrinsic::NatOr(..)
            | Intrinsic::NatXor(..)
            | Intrinsic::NatShl(..)
            | Intrinsic::NatPow(..)
            | Intrinsic::NatShr(..)
            | Intrinsic::Byte(_)
            | Intrinsic::ByteToNat(..)
            | Intrinsic::ByteBelow(..)
            | Intrinsic::NatToByte { .. }
            | Intrinsic::Int(_)
            | Intrinsic::IntEql(..)
            | Intrinsic::IntAdd(..)
            | Intrinsic::IntSub(..)
            | Intrinsic::IntMul(..)
            | Intrinsic::IntDiv { .. }
            | Intrinsic::IntRem { .. }
            | Intrinsic::IntLe(..)
            | Intrinsic::IntAnd(..)
            | Intrinsic::IntOr(..)
            | Intrinsic::IntXor(..)
            | Intrinsic::IntShl(..)
            | Intrinsic::IntShr(..)
            | Intrinsic::Flt(_)
            | Intrinsic::FltAdd(..)
            | Intrinsic::FltSub(..)
            | Intrinsic::FltMul(..)
            | Intrinsic::FltDiv(..)
            | Intrinsic::FltRem(..)
            | Intrinsic::FltEql(..)
            | Intrinsic::FltLt(..)
            | Intrinsic::FltLe(..)
            | Intrinsic::FltMin(..)
            | Intrinsic::FltMax(..)
            | Intrinsic::FltNeg(..)
            | Intrinsic::FltAbs(..)
            | Intrinsic::FltSqrt(..)
            | Intrinsic::FltRoundIntegral(..)
            | Intrinsic::FltCopysign(..)
            | Intrinsic::NatToInt(..)
            | Intrinsic::IntAbs(..)
            | Intrinsic::NatToFlt(..)
            | Intrinsic::IntToNat { .. }
            | Intrinsic::IntToFlt(..)
            | Intrinsic::FltToNat { .. }
            | Intrinsic::FltToLeBytes(..)
            | Intrinsic::FltOfLeBytes { .. }
            | Intrinsic::FltToInt { .. }
            | Intrinsic::Bytes(..)
            | Intrinsic::BytesLen(..)
            | Intrinsic::BytesEql(..)
            | Intrinsic::BytesGet { .. }
            | Intrinsic::BytesSlice { .. }
            | Intrinsic::BytesAppend { .. }
            | Intrinsic::BytesConcat { .. }
            | Intrinsic::BytesReplicate { .. }
            | Intrinsic::List { .. }
            | Intrinsic::ListLen { .. }
            | Intrinsic::ListGet { .. }
            | Intrinsic::ListSlice { .. }
            | Intrinsic::ListSet { .. }
            | Intrinsic::ListAppend { .. }
            | Intrinsic::ListConcat { .. }
            | Intrinsic::ListMap { .. }
            | Intrinsic::ListFold { .. }
            | Intrinsic::Handle(_)
            | Intrinsic::Latch
            | Intrinsic::LatchTrip { .. }
            | Intrinsic::LatchTripped { .. }
            | Intrinsic::Box { .. }
            | Intrinsic::BoxGet { .. }
            | Intrinsic::BoxSet { .. }
            | Intrinsic::IoPure { .. }
            | Intrinsic::IoBind { .. }
            | Intrinsic::IoSuspend { .. }
            | Intrinsic::IoAdvance { .. } => self.opaque(term),
        }
    }
}
