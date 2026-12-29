//! The lexical half of the elaborator's state: the declarations made so far, and the assumptions, local definitions, counterfactual refinements and witness scope of a stack of frames ([`Frame`]) bracket-disciplined by `enter`/`leave`.
//!
//! Everything here lives and dies with binder frames — the opposite lifetime from the flat stores in [`Program`](crate::context::Program) and [`Solutions`](crate::context::Solutions). Cache coordination stays with the `Context` façade: a frame write that must clear or stamp the caches does so there, so this type's methods are pure store operations.
//!
//! **A question costs what it asks, not the depth of the scope.** The innermost frame carries the scope through it ([`Frame`]), so a lookup asks it and the base frame; the gates the reducer puts at every step read counts and links the frames keep; what walks the refinements in view walks only the frames that register one, and reads whether an arm inside a frame set one of its entries aside off the keys the innermost frame carries; and holding the scope takes the innermost frame.
//!
//! Two brackets narrow what a lookup reads: a settlement's hides the refinements of its entry's own frame and of every frame inside it, and the filter's hides every equation and no variable an arm refines.
//!
//! **A settlement is kept for as long as what it read stands.** While one is under way, every lookup that answers from a frame counts that frame's depth ([`Frames::begin_reads`]): a binding and a definition the frame they were made in, a question put to the refinements in view the innermost frame in view that registers one, and a read of the whole scope the innermost frame. What it remembered is kept by the frame whose refinements it read under, the nearest one beneath its entry that registers any, or the base frame, for the next settlement made under the same refinements, wherever its entry stands; it answers while the deepest frame it read still stands, of the frames that stand where it ends: one it opened and left itself holds nothing it kept. A chain of matches, each on the `let` before it, is settled once a link that way, where kept by the entry's own frame it was settled again from its start at every link. What the filter in front of the entries remembers is kept the same way, by the innermost frame in view that refines a variable, since it reads with every equation withheld.
//!
//! **A frame is shared, and copied for a writer.** What waits takes the frames above the base as they stand ([`HeldFrames`]), a parked problem where it parks and a metavariable where it is born, and a write to a frame something holds copies the frame first, so a holder has what stood and nothing written since. A judgment made away from the live context stands on the frames held ([`Frames::stand_on`]), a retry on its problem's and what is judged of a metavariable on its birth's: the live ones above the base are set aside, the held ones stand in their place, and nothing is assumed, defined or registered again, so the frame an entry stands in is the frame it was registered in.

use {
    super::{
        Binding, DefEntry, EntryAt, EntryName, Frame, HeldFrames, KeptView, KeptWindow, KeyHead,
        MemberUnderway, OneOfSeveral, Passed, Prefix, Probes, RanOut, Refined, ScrutineeEntry,
        Settled, SpelledAgain, Spelling, at, refined_apart, refined_through, stand,
    },
    crate::{
        BirthTelescope, DeadArm, Defined, Established,
        context::{Footing, SharedSpine, Window},
        locals_outside_spines, read_outside_spines,
    },
    curios_common::{InfixOp, Persistent},
    curios_core::{
        Atom, Free, Global, Member, Mention, Recursion, ReduceError, Term, UniverseContext,
        Universes,
    },
    curios_surface::WrittenAt,
    std::{
        cell::RefCell,
        cmp::Reverse,
        collections::{BTreeMap, HashMap},
        mem,
        rc::Rc,
    },
};

/// The frame-scoped lexical stores. `Context` holds exactly one of these; see the module documentation for the cache-coordination contract.
#[derive(Debug)]
pub struct Frames<'s> {
    /// The units in scope, beneath the declarations: asked where the elaboration has declared no name, and never written.
    scope: Option<&'s Established<'s>>,
    /// The declarations the elaboration has made: they persist for the whole elaboration, beneath every frame.
    top_level: TopLevel,
    /// The base frame: it persists for the whole elaboration, beneath every frame entered.
    base: Frame,
    /// The innermost local frame, which holds every local frame beneath it: `None` where none stands.
    top: Option<Rc<Frame>>,
    /// The innermost local frame of the frames each judgment standing on held frames set aside, the outermost stand first ([`Frames::stand_on`]): no lookup reads them, and the questions put to every refinement are put to theirs too.
    aside: Vec<Option<Rc<Frame>>>,
    /// The number each of those stands took, the outermost first: what a [`Prefix`] names the stand by.
    stands: Vec<u64>,
    /// How many judgments have stood on held frames: the number the next stand takes. The live frames stand in none, numbered zero.
    stood: u64,
    /// How much of the refinement stack a settlement withholds from the inside, as the depth of the frame the entry being settled was registered in — `None` for none of it.
    ///
    /// The bracket the certifier has. A refinement key's *reduced* spelling must rest only on equations that outlive it, which are the frames outside its own: an inner arm's equation retracts first, and the entry's own frame is the equation itself, which a reduction of the key would otherwise meet at its first probe and answer with the case value it is assuming. `curios-cert`'s `Scope::hide_refinements_from` withholds the same span for the same two reasons.
    withhold_refinements_from: Option<usize>,
    /// The frame a settlement withholds from whose equations numbered below the second are in view all the same, as its depth and that number — `None` where the frames it withholds are withheld whole ([`Frames::withhold_from_equation`], [`Height`]).
    upto: Option<(usize, usize)>,
    /// The one equation withheld alone among those a settlement's view shows, as the depth of the frame that registers it and its number there ([`ScrutineeEntry::equation`]) — `None` outside the settlement of an entry's spelling again past its own height, and outside a question asked in that view ([`Frames::withhold_equation`]).
    masked: Option<(usize, usize)>,
    /// Whether the view in force withholds every equation, and no variable an arm refines ([`Frames::withhold_every_equation`]).
    equations_withheld: bool,
    /// Whether the equations that speak of a loop are withheld ([`Frames::withhold_loops`]).
    loops_withheld: bool,
    /// How many frames have been entered: the number the next one takes ([`Frame::number`]).
    entered: u64,
    /// The deepest frame each settlement under way has read, the innermost settlement last ([`Frames::begin_reads`]).
    reads: RefCell<Vec<usize>>,
    /// What each settlement of a spelling again under way has put to the entries in view, the innermost last ([`Frames::begin_probes`]): settlements nest, a probe inside one settling another, and each records its own.
    probing: Vec<Probes>,
    /// The frames whose reads a lint watches, each beside whether a lookup has answered from it since ([`Frames::watch_above`]).
    watched: RefCell<Vec<Watched>>,
}

/// A frame whose reads a lint watches: the depth it stands at and the number it was entered as, beside whether a lookup has answered from it since it was watched.
#[derive(Debug, Clone, Copy)]
struct Watched {
    depth: usize,
    number: u64,
    read: bool,
}

impl<'s> Frames<'s> {
    /// `term` with every variable an arm in force refined spelled as the value it was refined to, outside a metavariable's occurrence, which is kept as it stands as [`Context::by_value`](crate::Context::by_value) keeps it: how the certifier, which substitutes a case's solution through the arm it checks, spells a term of that arm. A refinement's value may name a variable an arm inside refined in turn, so the substitution is taken until the term names no refined variable outside an occurrence.
    ///
    /// A term that names none is returned as it is, for a walk over its free variables outside its occurrences: this is read at every probe of a refined head and at every stuck form put to the reduced spellings.
    pub fn spelled_as_refined(&self, term: &Term) -> Term {
        if !term.has_local_free() || !self.refines_a_variable() {
            return term.clone();
        }
        let refined_in = |spelled: &Term| {
            locals_outside_spines(spelled)
                .into_iter()
                .filter_map(|name| Some((name, self.refinement_of(&name)?.clone())))
                .collect::<Vec<_>>()
        };
        let mut refined = refined_in(term);
        if refined.is_empty() {
            return term.clone();
        }
        let mut spelled = term.clone();
        // Each round substitutes at least one refined variable away, so a chain of them is no longer than the variables refined.
        for _ in 0..self.refined_variables().len() {
            spelled = read_outside_spines(&spelled, &refined);
            refined = refined_in(&spelled);
            if refined.is_empty() {
                break;
            }
        }
        spelled
    }

    /// `term` with each local definition it names outside a metavariable's occurrence replaced by what the definition is by value.
    pub fn substituted_by_value(&self, term: &Term) -> Term {
        if !term.has_local_free() {
            return term.clone();
        }
        let values = locals_outside_spines(term)
            .into_iter()
            .filter_map(|name| {
                let entry = self.definition(&name)?;
                entry.reduct()?;
                Some((name, entry.by_value()?.clone()))
            })
            .collect::<Vec<_>>();
        read_outside_spines(term, &values)
    }

    pub fn new() -> Self {
        Self {
            scope: None,
            top_level: TopLevel::default(),
            base: Frame::base(),
            top: None,
            aside: Vec::new(),
            stands: Vec::new(),
            stood: 0,
            withhold_refinements_from: None,
            upto: None,
            masked: None,
            equations_withheld: false,
            loops_withheld: false,
            entered: 0,
            reads: RefCell::new(Vec::new()),
            probing: Vec::new(),
            watched: RefCell::new(Vec::new()),
        }
    }

    /// Begin recording what a settlement puts to the entries in view, inside any settlement already recording: one of a spelling again keeps what it records beside the spelling, and one of an entry's own spelling records so that what it asks is no settlement's again it was made inside.
    pub fn begin_probes(&mut self) {
        self.probing.push(Probes::default());
    }

    /// End the innermost recording, handing back what it recorded.
    pub fn end_probes(&mut self) -> Probes {
        self.probing
            .pop()
            .expect("a recording ends only where one began")
    }

    /// The innermost recording under way, where a settlement records.
    pub fn probes(&mut self) -> Option<&mut Probes> {
        self.probing.last_mut()
    }

    /// Begin counting the frames a settlement reads, from `from`, the deepest frame what it starts from read. Until [`Frames::end_reads`], every lookup that answers from a frame raises the count to that frame's depth, and a read of the whole scope to the innermost frame's; a gate that only tells whether a question is worth asking counts nothing, since asking finds the same either way.
    pub fn begin_reads(&self, from: usize) {
        self.reads.borrow_mut().push(from);
    }

    /// Stop counting for the settlement [`Frames::begin_reads`] began last, answering the deepest frame it read that still stands: what it remembered rests on that frame and the frames beneath it. A frame the settlement opened and has left is none of it: what read the frame's refinements went at its exit, and what read its bindings names its locals, which nothing asks again. A settlement made inside another counts for the other too.
    pub fn end_reads(&self) -> usize {
        let mut reads = self.reads.borrow_mut();
        let read = reads.pop().expect("a settlement's reads were begun");
        let deepest = read.min(self.top.as_ref().map_or(0, |top| top.depth));
        if let Some(outer) = reads.last_mut() {
            *outer = (*outer).max(deepest);
        }
        deepest
    }

    /// Count a read of the frame at `depth` for the settlement under way, where one is, and mark the frame read where it is watched ([`Frames::watch_above`]), but for one that holds the names a match binds above itself, which a proof alone reads ([`Frames::mark_named`]).
    fn read(&self, depth: usize) {
        self.count(depth);
        let watched = self
            .watched
            .borrow()
            .iter()
            .any(|watched| watched.depth == depth && !watched.read);
        if watched
            && let Some(frame) = self.frame_at(depth)
            && !frame.above_a_match
        {
            self.mark(frame.number);
        }
    }

    /// Count a read of the frame at `depth` for the settlement under way, where one is.
    fn count(&self, depth: usize) {
        if let Some(deepest) = self.reads.borrow_mut().last_mut() {
            *deepest = (*deepest).max(depth);
        }
    }

    /// Count a read of the whole scope: the innermost frame. A question put to the scope as a whole reads nothing a watched frame holds, so it marks none.
    fn read_scope(&self) {
        self.count(self.top.as_ref().map_or(0, |top| top.depth));
    }

    /// Watch the frames that stand above `held`, the frames a match was entered under, answering their numbers: from here on, a lookup answered from a binding, a definition or a refinement one of them holds marks it read ([`Frames::read_any`]). A question nothing there answers marks none.
    ///
    /// **An equation's answer marks the frame that last said something of it** ([`ScrutineeEntry::said_by`]): every arm that solves a variable holds every equation in force in its own frame, and one it changed nothing of is none of its own.
    pub fn watch_above(&self, held: &HeldFrames) -> Vec<u64> {
        let floor = held.innermost().map_or(0, |frame| frame.depth);
        let mut watched = self.watched.borrow_mut();
        let mut numbers = Vec::new();
        let mut frame = self.top.as_ref();
        while let Some(standing) = frame.filter(|standing| standing.depth > floor) {
            if !watched
                .iter()
                .any(|watched| watched.number == standing.number)
            {
                watched.push(Watched {
                    depth: standing.depth,
                    number: standing.number,
                    read: false,
                });
            }
            numbers.push(standing.number);
            frame = standing.beneath.as_ref();
        }

        numbers
    }

    /// Whether a lookup has answered from one of the frames numbered `numbers` since [`Frames::watch_above`] watched them.
    pub fn read_any(&self, numbers: &[u64]) -> bool {
        self.watched
            .borrow()
            .iter()
            .any(|watched| watched.read && numbers.contains(&watched.number))
    }

    /// Watch no frame from here on.
    pub fn forget_watched(&mut self) {
        self.watched.get_mut().clear();
    }

    /// Mark the frame numbered `number` read, where it is watched.
    fn mark(&self, number: u64) {
        if let Some(watched) = self
            .watched
            .borrow_mut()
            .iter_mut()
            .find(|watched| watched.number == number)
        {
            watched.read = true;
        }
    }

    /// Mark the frame that last said something of the equation `entry` spells read, where it is watched.
    pub fn mark_entry(&self, entry: &ScrutineeEntry) {
        self.mark(entry.said_by);
    }

    /// Mark each watched frame read that holds the names a match binds above itself, one of which `proof` names.
    ///
    /// **The match alone puts such a name in scope**, so a proof found in its arm rests on the match by it, whatever the type it states says of the case: of `match k(n) | fits() => …`, a bound that `k(n)` states is proved by the name of `k(n)`, and by nothing without the match. No other read of one is the body's: the match reads each back as it ends.
    pub fn mark_named(&self, proof: &Term) {
        let named = self
            .watched
            .borrow()
            .iter()
            .filter(|watched| !watched.read)
            .filter_map(|watched| {
                self.frame_at(watched.depth)
                    .filter(|frame| frame.number == watched.number && frame.above_a_match)
            })
            .filter(|frame| {
                proof
                    .mentions()
                    .locals()
                    .any(|local| frame.binds_itself(local))
            })
            .map(|frame| frame.number)
            .collect::<Vec<_>>();
        for number in named {
            self.mark(number);
        }
    }

    /// Read through to `scope` where no frame holds a name.
    pub fn read_through(&mut self, scope: &'s Established<'s>) {
        self.scope = Some(scope);
    }

    /// What a unit in scope declares under `name`.
    fn in_scope(&self, name: &Global) -> Option<Defined<'s>> {
        self.scope?.definition(name)
    }

    /// The innermost frame, to write to: where a binding, a definition and a refinement land. Copied first where something holds it, so a holder keeps what stood.
    fn innermost(&mut self) -> &mut Frame {
        match &mut self.top {
            Some(top) => Rc::make_mut(top),
            None => &mut self.base,
        }
    }

    /// The frame holding `name`'s innermost binding, to write to: the innermost frame or the base frame, the two a write reaches. Panics where a frame between them holds it.
    fn binder_of(&mut self, name: &Free) -> Option<&mut Frame> {
        if let Some(top) = &mut self.top
            && top.assumptions.contains_key(name)
        {
            assert!(
                top.binds_itself(name),
                "'{}' is bound in a frame beneath the innermost, which no write reaches",
                name.faithful()
            );
            return Some(Rc::make_mut(top));
        }

        self.base
            .assumptions
            .contains_key(name)
            .then_some(&mut self.base)
    }

    /// The frame at `depth` among the frames that stand, the base frame at nought.
    fn frame_at(&self, depth: usize) -> Option<&Frame> {
        match depth {
            0 => Some(&self.base),
            _ => at(self.top.as_ref()?, depth).map(|frame| &**frame),
        }
    }

    /// The frame that registers `entry`: the one at its depth, which bears its number and holds an entry of its equation at its place. The one lookup from a name to what it is of.
    ///
    /// **A miss is refused, where an answer would be made up.** A name is made of an entry in view and read while the frame that registers it stands as it stood. Another frame at the depth, or an entry the frame has set aside since, is a name whose entry has left, and a reader that went on would answer for an entry that is not there: a spelling nobody asked for, a bound taken off the frame's first equation, a frame withheld whole. It is no `ReduceError`, which a report takes for no answer and would keep quiet; and no position among the entries, as the certifier's is, since frames are set aside and stood on again whole.
    fn registering(&self, entry: &EntryName) -> &Frame {
        self.frame_at(entry.depth)
            .filter(|frame| {
                frame.number == entry.number
                    && frame
                        .refinement_scrutinees
                        .at(entry.place)
                        .is_some_and(|held| held.equation == entry.equation && !held.withheld)
            })
            .expect("an entry is read while the frame that registers it holds it as it was named")
    }

    /// The frame at `depth`, which a height names: one that stands while the height is read.
    fn named_by_height(&self, depth: usize) -> &Frame {
        self.frame_at(depth)
            .expect("a frame a height names stands while the height is read")
    }

    pub fn enter(&mut self) {
        self.entered += 1;
        let frame = Frame::entered(self.entered, self.top.as_ref());
        self.top = Some(Rc::new(frame));
    }

    /// Pop one frame, reporting whether it refined anything or bound a local of a frame outside it again at another type, and whether it defined anything, so the façade can run the matching cache protocol.
    pub fn leave(&mut self) -> (bool, bool) {
        let frame = self.top.take().expect("a local frame stands to leave");
        self.top = at(&frame, frame.depth - 1).cloned();

        (frame.refined() || frame.retypes(), frame.defines)
    }

    /// Say that the frame being elaborated is an arm that is never taken, for `dead`. The reason leaves with the frame.
    pub fn rule_out(&mut self, dead: Rc<DeadArm>) {
        let frame = self.innermost();
        frame.dead_arm = Some((frame.depth, dead));
    }

    /// Say that the frame being elaborated is an arm that holds the value matched to a case at another type ([`Frame::case_apart`]).
    pub fn hold_case_apart(&mut self) {
        self.innermost().case_apart = true;
    }

    /// Say that the frame being elaborated is where the body of an arm of several alternatives is typed for one of them, its match entered over `entered` (`OneOfSeveral`). It leaves with the frame.
    pub fn open_one_of_several(&mut self, entered: &HeldFrames, at: WrittenAt) {
        let entered = entered.depth();
        let frame = self.innermost();
        frame.alternatives = Some(Rc::new(OneOfSeveral {
            at,
            entered,
            body: frame.depth,
            around: frame.alternatives.take(),
        }));
    }

    /// Whether an arm of the frames being elaborated holds a value to a case at another type.
    pub fn holds_a_case_apart(&self) -> bool {
        self.innermost_frame().case_apart
    }

    /// Say that the frame being elaborated is the arm at `case` of a match on `guard`. It leaves with the frame.
    pub fn open_arm(&mut self, guard: Term, case: Term) {
        self.innermost().arm = Some((guard, case));
    }

    /// [`Frames::open_arm`] for an arm whose match is written at the parts its scrutinee is known to hold, `case` being its case at them.
    pub fn open_arm_at_parts(&mut self, guard: Term, case: Term) {
        self.open_arm(guard, case);
        self.innermost().at_parts = true;
    }

    /// Say that the frame being elaborated holds the names a match binds above itself, and none of its cases. It leaves with the frame.
    pub fn open_above_a_match(&mut self) {
        self.innermost().above_a_match = true;
    }

    /// Say what `name`, which a function elaboration writes takes, stands for: the argument the function is applied to, which its reader wrote and the name they did not.
    pub fn hand(&mut self, name: Free, stands_for: Term) {
        self.innermost().handed.insert(name, stands_for);
    }

    /// What `name` stands for as its reader writes it, where a function elaboration wrote takes it ([`Frames::hand`]).
    pub fn handed(&self, name: &Free) -> Option<&Term> {
        self.top
            .as_ref()
            .and_then(|top| top.handed.get(name))
            .or_else(|| self.base.handed.get(name))
    }

    /// Say that the frame being elaborated is the right side of `op`, a `&&` or a `||`, read in an arm of the match on the left. It leaves with the frame, and every frame inside it stands in it.
    pub fn open_right_side(&mut self, op: InfixOp) {
        let frame = self.innermost();
        frame.right_side_of = Some(op);
        if frame.outside_right_sides.is_none() {
            frame.outside_right_sides = Some(HeldFrames::of(frame.beneath.as_ref()));
        }
    }

    /// The frames outside every right side of a `&&` or a `||` the frame being elaborated stands in, where it stands in one.
    pub fn outside_right_sides(&self) -> Option<&HeldFrames> {
        self.innermost_frame().outside_right_sides.as_ref()
    }

    /// Say that the frame being elaborated is a function's body, and `result` what its author wrote that it answers, where they did. Both leave with the frame.
    pub fn open_body(&mut self, result: Option<Term>) {
        let frame = self.innermost();
        frame.body = true;
        frame.result = result;
    }

    /// What the function whose body is being elaborated answers, where its author wrote it beside the function.
    pub fn stated_result(&self) -> Option<&Term> {
        self.innermost_frame().result.as_ref()
    }

    /// Say that the frame being elaborated is `member`'s, and so is every frame inside it. It leaves with the frame.
    pub fn open_member(&mut self, member: MemberUnderway) {
        self.innermost().member = Some(member);
    }

    /// The member of a group whose frame stands, where one does.
    pub fn member(&self) -> Option<&MemberUnderway> {
        self.top.as_ref().and_then(|top| top.member.as_ref())
    }

    /// Whether a frame that stands is a function's body.
    pub fn in_body(&self) -> bool {
        self.read_scope();
        self.base.body || self.top.as_ref().is_some_and(|top| top.body)
    }

    /// Assume `label : type_`. Erasure is sort-driven (a proof or a type erases), so a binder carries no runtime-multiplicity mark.
    pub fn assume(&mut self, name: &Free, type_: &Term) {
        self.innermost().bind(*name, type_.clone());
    }

    /// Declare `name : type_`, generalized over no universe yet: what the name is read at from here on, replacing whatever it was declared at before.
    pub fn declare(&mut self, name: &Global, type_: &Term) {
        self.top_level.assumptions.insert(
            *name,
            Declared {
                type_: type_.clone(),
                universes: UniverseContext::empty(),
            },
        );
    }

    /// Replace the type `name` is declared at, its universe context kept: a declaration's signature upgraded to its rebuilt form, as [`Frames::reassume_all`] upgrades a binder's. Panics where `name` is not declared.
    pub fn redeclare(&mut self, name: &Global, type_: &Term) {
        self.top_level
            .assumptions
            .get_mut(name)
            .unwrap_or_else(|| panic!("redeclare: '{}' is not declared", name.faithful()))
            .type_ = type_.clone();
    }

    /// The type the declaration `name` is read at: as declared here, or as a unit in scope declares it.
    pub fn declared_type(&self, name: &Global) -> Option<&Term> {
        self.top_level
            .assumptions
            .get(name)
            .map(|declared| &declared.type_)
            .or_else(|| self.in_scope(name).map(|defined| defined.type_))
    }

    /// [`Frames::assume`] of each of `bindings` in order, those bound already taken out of the innermost frame's scope together ([`Frame::bind_all`]).
    pub fn assume_all(&mut self, bindings: Vec<(Free, Term)>) {
        match &mut self.top {
            Some(top) => Rc::make_mut(top).bind_all(bindings),
            None => {
                for (name, type_) in &bindings {
                    self.assume(name, type_);
                }
            }
        }
    }

    /// Join `name` to the witness scope (it must already be assumed).
    pub fn push_witness_binder(&mut self, name: &Free, type_: &Term) {
        self.innermost().witness(*name, type_.clone());
    }

    /// The `use`-plicity binders in scope, in binding order (innermost last).
    pub fn witness_scope(&self) -> impl Iterator<Item = &(Free, Term)> {
        self.read_scope();
        self.base
            .witnesses
            .iter()
            .chain(self.top.iter().flat_map(|top| top.witnesses.iter()))
            .map(|(_, witness)| witness)
    }

    /// The binder of the innermost `use` member in scope, which tells one witness scope from another. It answers for no member, so it counts as no read of the scope, as [`Frames::witness_scope`] does.
    pub fn innermost_witness(&self) -> Option<Free> {
        [self.top.as_deref(), Some(&self.base)]
            .into_iter()
            .flatten()
            .find_map(|frame| frame.witnesses.before(i64::MAX))
            .map(|(_, (name, _))| *name)
    }

    /// Replace the type of each of `bindings`, existing assumptions of one frame, in place: the innermost binding of each name. Used where a recursion elaborates: a member is assumed at the type its signature elaborated to, then held at that type reading the group through its slots while the bodies are checked. Panics if a name has no prior assumption: the caller has assumed each earlier in the same frame.
    pub fn reassume_all(&mut self, bindings: Vec<(Free, Term)>) {
        let Some(&(first, _)) = bindings.first() else {
            return;
        };

        self.binder_of(&first)
            .unwrap_or_else(|| {
                panic!(
                    "reassume_all: '{}' has no local binding to replace",
                    first.faithful()
                )
            })
            .rebind_all(bindings);
    }

    pub fn assumption(&self, name: &Free) -> Option<&Term> {
        self.binding(name).map(|binding| &binding.type_)
    }

    /// The innermost binding of `name` a frame holds.
    fn binding(&self, name: &Free) -> Option<&Binding> {
        let binding = self
            .top
            .as_ref()
            .and_then(|top| top.assumptions.get(name))
            .or_else(|| self.base.assumptions.get(name));
        if let Some(binding) = binding {
            self.read(binding.depth);
        }
        binding
    }

    /// The frames that register a refinement, innermost first, among those that stand — the base frame last.
    fn refined_standing(&self) -> impl Iterator<Item = &Frame> {
        refined_through(self.top.as_ref())
            .map(|frame| &**frame)
            .chain(self.base.refined().then_some(&self.base))
    }

    /// The frames that register a refinement among those every judgment standing on held frames set aside.
    fn refined_aside(&self) -> impl Iterator<Item = &Frame> {
        self.aside
            .iter()
            .flat_map(|top| refined_through(top.as_ref()))
            .map(|frame| &**frame)
    }

    /// Every frame that registers a refinement, those a judgment standing on held frames set aside among them. A guard set aside still stands in the program, so the gates in front of the reducer's probe of a guard's key and of the closed machine are asked of each; beside them only [`Frames::is_key_set_aside`] reads a frame set aside.
    fn refined_everywhere(&self) -> impl Iterator<Item = &Frame> {
        self.refined_standing().chain(self.refined_aside())
    }

    /// The frames above the base as they stand, shared: what a parked problem takes where it parks and a metavariable where it is born, and a judgment standing on held frames takes them with the frame it runs in. The base frame is the elaboration's and is never held, so what waits with no local frame standing holds none. Taking them is taking the innermost. Never inside a view: what is judged later on the frames held reads every equation they register, those a view withheld among them.
    pub fn hold(&self) -> HeldFrames {
        assert!(
            !self.in_a_view(),
            "frames are held where no view withholds what they register, since what holds them keeps no view"
        );
        self.read_scope();
        HeldFrames::of(self.top.as_ref())
    }

    /// Whether a view is in force, a settlement's or the filter's, which withholds from a lookup some of what the frames register. A bound on equations and an equation withheld alone are set beside a frame withheld from, so two fields answer for the four.
    fn in_a_view(&self) -> bool {
        self.withhold_refinements_from.is_some() || self.equations_withheld
    }

    /// Whether `held`, the frames a metavariable was born under, are where a lookup reads now: they still stand, outermost first, the frames that stand register no refinement they do not, and no view withholds any. The live context is then the birth's with binders and definitions added, and what is judged of the metavariable names none of them.
    pub fn stands_on(&self, held: &HeldFrames) -> bool {
        self.read_scope();
        !self.in_a_view()
            && stand(self.top.as_ref(), held.innermost())
            && self.reads_the_refinements_of(held)
    }

    /// Whether the refinements a lookup reads now are the ones `held` registers, as sets: two frames may have recorded the same refinements in different orders. What the solver asks before it commits a spelling reduced where it stands: one that rests on a guard the metavariable's birth lacks is not the metavariable's.
    ///
    /// **Compared by whole frames, where a view may show a frame in part.** The frame of an equation masked alone ([`Frames::withhold_equation`]) is counted with it, so what is committed there rests on no more than the birth holds. A frame shown up to one of its equations ([`Frames::withhold_from_equation`]) is left out, with the equations of it a lookup still reads. Comparing what a lookup reads would hold a masked view to be the birth's, and what is judged at the birth would then read the equation inside its own settlement.
    ///
    /// It marks no case read, comparing what the two sides register and answering nothing of either: where they differ, what is judged is judged again at the birth, and an answer that rests on a case is a lookup's, which marks it.
    pub fn reads_the_refinements_of(&self, held: &HeldFrames) -> bool {
        self.read_scope();
        // A frame the two share answers for itself, so what is compared is what either side registers apart from the other, the base frame, which is never held, among the live side's.
        let [read, born] = refined_apart(self.local_in_view(), held.innermost());

        read.into_iter()
            .chain(self.refined_base_in_view())
            .all(|frame| frame.within(held.refined_frames()))
            && born
                .into_iter()
                .all(|frame| frame.within(self.registering_in_view()))
    }

    /// Whether a lookup reads every name `held` binds as `held` binds it: no local frame in view bound one again or replaced its type since it was held. Asked of frames that stand over `held`, as a judgment made for what holds them stands ([`Context::at_birth`](crate::Context::at_birth)), where the local frames through the innermost count every such rebinding.
    pub fn binds_as(&self, held: &HeldFrames) -> bool {
        self.read_scope();
        let rebound = |frame: Option<&Rc<Frame>>| frame.map_or(0, |frame| frame.rebound);

        rebound(self.top.as_ref()) == rebound(held.innermost())
    }

    /// The innermost frame as it stands: the frame a block's end leaves.
    pub fn innermost_frame(&self) -> &Frame {
        self.read_scope();
        self.top.as_deref().unwrap_or(&self.base)
    }

    /// Whether a local frame registers a refinement of any kind: what standing on held frames sets aside, which the caches are told of.
    pub fn locally_refined(&self) -> bool {
        refined_through(self.top.as_ref()).next().is_some()
    }

    /// The innermost definition a frame in view holds of `name`, where one does: what a held frame's definition of the name is compared with before a judgment stands on it.
    pub fn definition(&self, name: &Free) -> Option<&DefEntry> {
        self.defined(name)
    }

    /// The definitions `held` holds that the frames in view may hold otherwise or not at all, each name's innermost: every one `held` holds, less those the innermost frame in view holds as `held` does, passed over unread where the two share them. What a judgment standing on `held` compares with [`Frames::definition`] before it stands.
    pub fn held_definitions_apart(&self, held: &HeldFrames) -> Vec<(Free, DefEntry)> {
        self.read_scope();
        let Some(held) = held.innermost() else {
            return Vec::new();
        };
        match &self.top {
            Some(top) => held.definitions.apart_from(&top.definitions),
            None => held
                .definitions
                .iter()
                .map(|(name, entry)| (*name, entry.clone()))
                .collect(),
        }
    }

    /// Set the local frames aside and stand on `held` in their place, with the withholding in force among them, a depth in the frames that stood where it began, and with the recordings under way, which name entries of those frames: nothing is withheld on the frames held, so what is asked there is answered alike at every height, and no equation a height adds changes it ([`Probes`]). Nothing is assumed, defined or registered: a held frame is the frame its entries were registered in. Answers what [`Frames::stand_back`] gives back.
    pub fn stand_on(&mut self, held: &HeldFrames) -> SetAside {
        let aside = mem::replace(&mut self.top, held.innermost().cloned());
        self.aside.push(aside);
        self.stood += 1;
        self.stands.push(self.stood);

        SetAside {
            withheld: self.install(None, None, None),
            probing: mem::take(&mut self.probing),
        }
    }

    /// Leave the frames a judgment stood on and take back the ones it set aside, with their withholding ([`Frames::stand_on`]). The frame the judgment ran in has left already.
    pub fn stand_back(&mut self, aside: SetAside) {
        self.top = self.aside.pop().expect("a stand set its frames aside");
        self.stands.pop();
        self.restore_withheld_refinements(aside.withheld);
        self.probing = aside.probing;
    }

    /// Take the frames every stand set aside out of sight, so that no question put to every refinement is put to theirs, answering them for [`Frames::show_aside`].
    pub fn hide_aside(&mut self) -> Vec<Option<Rc<Frame>>> {
        mem::take(&mut self.aside)
    }

    /// Put back the frames [`Frames::hide_aside`] took out of sight.
    pub fn show_aside(&mut self, aside: Vec<Option<Rc<Frame>>>) {
        self.aside = aside;
    }

    /// Drop the declaration `name`: its type, its universe context and its definition, undone when its item is refused.
    pub fn forget(&mut self, name: &Global) {
        self.top_level.assumptions.remove(name);
        self.top_level.definitions.remove(name);
    }

    /// The universe context the declaration `name` is generalized over, where it is declared.
    pub fn universe_context(&self, name: &Global) -> Option<UniverseContext> {
        self.scheme(name).cloned()
    }

    /// Overwrite the universe context the declaration `name` is generalized over. Panics where `name` is not declared.
    pub fn set_universe_context(&mut self, name: &Global, universe_context: UniverseContext) {
        self.top_level
            .assumptions
            .get_mut(name)
            .unwrap_or_else(|| panic!("'{}' has no universe context to replace", name.faithful()))
            .universes = universe_context;
    }

    /// Whether `name` has a definition entry in some frame. Defining one that has is a redefinition, which clears the tables wholesale, and defining one that has none is fresh.
    pub fn is_defined(&self, name: &Free) -> bool {
        self.defined(name).is_some()
    }

    /// Whether the declaration `name` is defined, here or in a unit in scope, read as [`Frames::is_defined`] is of a local.
    pub fn is_declaration_defined(&self, name: &Global) -> bool {
        self.top_level.definitions.contains_key(name) || self.in_scope(name).is_some()
    }

    /// The locals of the frames past the base, in scope order: the binders a term stands under, which no declaration is, so a question about them costs the scope a judgment stands in and not the program's size.
    pub fn local_binders(&self) -> impl Iterator<Item = &(Free, Term)> {
        self.read_scope();
        self.top
            .iter()
            .flat_map(|top| top.locals.iter())
            .map(|(_, local)| local)
    }

    /// Insert `name`'s definition into the innermost frame. The façade decides the cache protocol from [`Frames::is_defined`] first.
    pub fn define(&mut self, name: Free, entry: DefEntry) {
        let frame = self.innermost();
        let depth = frame.depth;
        frame.definitions.insert(name, entry.defined_at(depth));
        frame.defines = true;
    }

    /// Define the declaration `name` as `entry`, beneath every frame. The façade decides the cache protocol from [`Frames::is_declaration_defined`] first.
    pub fn define_declaration(&mut self, name: &Global, entry: DefEntry) {
        self.top_level
            .definitions
            .insert(*name, entry.defined_at(0));
    }

    /// The innermost definition of `name` a frame holds.
    fn defined(&self, name: &Free) -> Option<&DefEntry> {
        let entry = self
            .top
            .as_ref()
            .and_then(|top| top.definitions.get(name))
            .or_else(|| self.base.definitions.get(name));
        if let Some(entry) = entry {
            self.read(entry.depth());
        }
        entry
    }

    /// What the local `name` unfolds to through its *definition* alone — never through a refinement. The shared analyses read through this: a definitions-only lookup needs no invariant about when the refinement store happens to be empty, where [`Frames::var_reduct`] would silently mean something else inside a match arm.
    pub fn definition_body(&self, name: &Free) -> Option<&Term> {
        self.defined(name).and_then(DefEntry::reduct)
    }

    /// What the declaration `name` is defined as, here or in a unit in scope, under its own universe parameters.
    ///
    /// A proof a declaration published unfolds to nothing, here as in a unit in scope: this is the one place a declaration's body is handed out, so no reader of one is handed a proof's.
    pub fn declaration_body(&self, name: &Global) -> Option<&Term> {
        match self.top_level.definitions.get(name) {
            Some(entry) => entry.reduct(),
            None => self.in_scope(name).and_then(|defined| defined.body),
        }
    }

    /// What the declaration `name` is written as, here or in a unit in scope, whether or not reduction may unfold it: what binds the name again with its body withheld. Nothing unfolds it through here; reduction reads [`Frames::declaration_body`], which withholds it.
    pub fn declaration_term(&self, name: &Global) -> Option<&Term> {
        match self.top_level.definitions.get(name) {
            Some(entry) => Some(entry.body()),
            None => self.in_scope(name).and_then(|defined| defined.body),
        }
    }

    /// What the local `name` reduces to: its definition, or — from the frames no settlement withholds — its counterfactual refinement. A name never appears in both stores (definitions name `let` binders and recursive members; refinements name assumed scrutinee heads), so the order between them is immaterial.
    pub fn var_reduct(&self, name: &Free) -> Option<&Term> {
        if let Some(term) = self.refinement_of(name) {
            return Some(term);
        }

        self.definition_body(name)
    }

    /// What the declaration `name` unfolds to at the universe instance `universes`, where that instance states its scheme ([`Frames::states_scheme`]). An instance short of its scheme denotes none of the scheme's instances, and unfolding it would leak the scheme's parameters into the ambient solver.
    pub fn value_at(&self, name: &Global, universes: &Universes) -> Option<&Term> {
        (self.recursion_of(name).is_none() && self.states_scheme(name, universes))
            .then(|| self.declaration_body(name))
            .flatten()
    }

    /// The member of a recursion the declaration `name` is at the universe instance `universes`, under the condition [`Frames::value_at`] unfolds a definition of any other kind.
    pub fn member_at(&self, name: &Global, universes: &Universes) -> Option<Member> {
        let (recursion, index) = self.recursion_of(name)?;

        self.states_scheme(name, universes)
            .then(|| recursion.at(universes.clone()).member(index))
    }

    /// The recursion the declaration `name` is a member of and its position there, here or in a unit in scope, where it is one that unfolds.
    fn recursion_of(&self, name: &Global) -> Option<(&Recursion, usize)> {
        match self.top_level.definitions.get(name) {
            Some(entry) => entry.member(),
            None => self.in_scope(name).and_then(|defined| defined.recursion),
        }
    }

    /// Whether `universes` states the scheme the declaration `name` is generalized over whole ([`UniverseContext::stated_by`]), a name declared under none by an instance stating nothing: what an instance must do to be read at `name`'s body or sort.
    pub fn states_scheme(&self, name: &Global, universes: &Universes) -> bool {
        self.scheme(name)
            .map_or(universes.is_empty(), |scheme| scheme.stated_by(universes))
    }

    /// The universe scheme the declaration `name` is generalized over: as declared here, or as a unit in scope declares it.
    fn scheme(&self, name: &Global) -> Option<&UniverseContext> {
        self.top_level
            .assumptions
            .get(name)
            .map(|declared| &declared.universes)
            .or_else(|| self.in_scope(name).map(|defined| defined.universe_context))
    }

    /// Register a counterfactual match-arm refinement of a variable. Unlike a definition, this is the arm's alone: a judgment made for a metavariable born outside the arm stands on frames that hold none of it. The façade clears the caches first.
    pub fn refine(&mut self, name: &Free, term: &Term) {
        let frame = self.innermost();
        frame.refine(*name, term.clone());
        forget_settled_windows(frame);
        // What the filter remembered here was read without this variable refined. An equation registered changes nothing it reads, so this alone forgets it.
        *frame.filter_windows.borrow_mut() = Default::default();
    }

    /// Register a counterfactual refinement of a scrutinee that is no variable (`refine_head`). The entry's `key` is the cheap key (by value, nothing of it reduced), which a settlement reduces; `original` is the scrutinee as written; `value` is what the key stands for. Sound for the same reason `refine` is — the arm is reached only when the scrutinee equals `value` — and non-cyclic because an equation is recorded between the ends of its two sides (`curios_rules::recorded_equation`). The façade clears the caches first.
    pub fn refine_scrutinee(&mut self, entry: ScrutineeEntry) {
        let frame = self.innermost();
        let place = register(frame, entry);
        // Another spelling of its equation may have held the place, and what that one settled to is not its spelling.
        for spellings in frame.scrutinee_spellings.get_mut() {
            spellings.remove(&place);
        }
    }

    /// Name the equation the innermost frame registered as `equation` by the key whose test it is ([`ScrutineeEntry::passed`]), under every spelling it registered it by. No spelling moves with it, so nothing kept of one is forgotten.
    pub fn name_equation(&mut self, equation: usize, passed: &Passed) {
        let frame = self.innermost();
        let passed = (frame.depth, passed.clone());
        frame.refinement_scrutinees.name(equation, &passed);
    }

    /// Keep `written`, a scrutinee and its case that recorded nothing, for as long as the current frame stands.
    pub fn leave_unrecorded(&mut self, written: (Term, Term)) {
        let unrecorded = &mut self.innermost().unrecorded;
        let place = unrecorded.len() as i64;
        unrecorded.insert(place, written);
    }

    /// Keep `on`, what a catch-all is past the constructors `named` of, for as long as the current frame stands.
    pub fn pass_over(&mut self, on: Term, named: Rc<[Atom]>) {
        let passed_over = &mut self.innermost().passed_over;
        let place = passed_over.len() as i64;
        passed_over.insert(place, (on, named));
    }

    /// What the catch-alls the context stands in are past constructors of, each beside which.
    pub fn passed_over(&self) -> impl Iterator<Item = &(Term, Rc<[Atom]>)> {
        self.innermost_frame()
            .passed_over
            .iter()
            .map(|(_, passed)| passed)
    }

    /// The entries of the one equation the step from one equation short of `height` up to it brings into view, each by its name beside what it holds: `None` where the step brings more, a frame shown whole that refines a variable besides, or none ([`Frames::one_short`]).
    pub fn added_alone(&self, height: Height) -> Option<Vec<(EntryName, ScrutineeEntry)>> {
        let (frame, equation) = match height.below {
            0 => {
                let frame = height.frame.checked_sub(1)?;
                let registering = self.named_by_height(frame);
                if !registering.refinements.is_empty() {
                    return None;
                }
                (frame, equations_held(registering).checked_sub(1)?)
            }
            below => (height.frame, below - 1),
        };
        let registering = self.named_by_height(frame);
        let added = registering
            .refinement_scrutinees
            .iter()
            .filter(|(_, entry)| entry.equation == equation && !entry.withheld)
            .inspect(|(_, entry)| self.mark_entry(entry))
            .map(|(place, entry)| (EntryName::of(registering, place, entry), entry.clone()))
            .collect::<Vec<_>>();

        (!added.is_empty()).then_some(added)
    }

    /// What `entry` settled to under the reduction `plain` names, where a probe has asked for it, beside what it rests on: the context reads whether that still stands (`Context::settled_own_key`). The entry's own spelling, kept by its frame.
    pub fn spelling(&self, entry: &EntryName, plain: bool) -> Option<Spelling> {
        self.count(entry.depth());
        self.registering(entry).scrutinee_spellings.borrow()[usize::from(plain)]
            .get(&entry.place)
            .cloned()
    }
    /// What `entry` settled to again at `height`, past its own, under the reduction `plain` names, where a probe has asked for it there: kept by the frame the height's view ends at ([`Frame::spellings_again`](super::Frame)). The context reads whether it still stands (`Context::settled_key`).
    pub fn spelling_again(
        &self,
        entry: &EntryName,
        plain: bool,
        height: Height,
    ) -> Option<SpelledAgain> {
        let ends = height.ends_at()?;
        self.count(ends);
        self.named_by_height(ends).spellings_again.borrow()[usize::from(plain)]
            .get(&EntryAt {
                entry: entry.clone(),
                height,
            })
            .cloned()
    }
    /// File what `entry` settled to under the reduction `plain` names, on what it rests on. Filed in the frame's own memo, which every holder of the frame reads: the live context and a judgment standing on the frame settle a key once between them.
    pub fn settle_spelling(
        &mut self,
        entry: &EntryName,
        plain: bool,
        settled: Option<Settled>,
        footing: Footing,
    ) {
        self.registering(entry).scrutinee_spellings.borrow_mut()[usize::from(plain)]
            .insert(entry.place, Spelling { settled, footing });
    }
    /// File what `entry` settled to again at `height`, past its own, under the reduction `plain` names: `again`, beside the own spelling it was reduced on from. Filed in the memo of the frame the height's view ends at, which every holder of that frame reads.
    pub fn settle_spelling_again(
        &mut self,
        entry: EntryName,
        plain: bool,
        height: Height,
        again: SpelledAgain,
    ) {
        if let Some(ends) = height.ends_at() {
            self.named_by_height(ends).spellings_again.borrow_mut()[usize::from(plain)]
                .insert(EntryAt { entry, height }, again);
        }
    }
    /// The refusal the reading `at` ended in, `heads` where it opened the guard's heads alone, where it was of the guard as it is now `read`, had as much to spend as there is now to `spend`, or more, and rests on what `stands` says still does.
    pub fn ran_out(
        &self,
        at: EntryAt,
        heads: bool,
        read: &Term,
        spend: u64,
        stands: impl FnOnce(&Footing) -> bool,
    ) -> Option<ReduceError> {
        let ends = at.height.ends_at()?;
        self.count(ends);
        self.named_by_height(ends)
            .ran_out
            .borrow()
            .get(&(at, heads))
            .filter(|ran_out| ran_out.spent >= spend && ran_out.read == *read)
            .filter(|ran_out| stands(&ran_out.footing))
            .map(|ran_out| ran_out.refusal.clone())
    }

    /// Note that the reading `at` ran out, `heads` where it opened the guard's heads alone: on the frame its view ends at, which every holder of that frame reads.
    pub fn note_ran_out(&mut self, at: EntryAt, heads: bool, ran_out: RanOut) {
        if let Some(ends) = at.height.ends_at() {
            self.named_by_height(ends)
                .ran_out
                .borrow_mut()
                .insert((at, heads), ran_out);
        }
    }

    /// Forget the settled spellings a fresh definition of `name` can change: the ones naming it, which were stuck on its absence, and the ones that refused. Asked of the frames that stand and of those set aside, where a frame that registers a scrutinee entry is one that registers a refinement: a frame that has left the context names no binder defined since.
    pub fn forget_spellings_naming(&mut self, name: &Mention) {
        for frame in self.refined_everywhere() {
            for spellings in frame.scrutinee_spellings.borrow_mut().iter_mut() {
                spellings.retain(|_, spelling| {
                    spelling
                        .settled
                        .as_ref()
                        .is_some_and(|settled| !settled.reduct.mentions_name(name))
                });
            }
            for spellings in frame.spellings_again.borrow_mut().iter_mut() {
                spellings.retain(|_, again| {
                    again
                        .spelling
                        .settled
                        .as_ref()
                        .is_some_and(|settled| !settled.reduct.mentions_name(name))
                });
            }
            // A guard is read with its locals by value, so one naming no local `name` read nothing of it. What a declaration's name unfolds to may be met through any other.
            frame.ran_out.borrow_mut().retain(|_, ran_out| {
                matches!(name, Mention::Local(_)) && !ran_out.read.mentions_name(name)
            });
            forget_in_windows(frame, name);
        }
        forget_in_windows(&self.base, name);
    }

    /// The frame whose refinements a settlement of an entry registered in the frame at depth `frame` reads innermost: the nearest frame beneath that registers one, or the base frame. Settlements under one such frame read the same refinements, wherever their entries stand.
    fn settled_under(&self, frame: usize) -> Option<&Frame> {
        let entry = self.frame_at(frame)?;

        Some(
            entry
                .refined_beneath()
                .map_or(&self.base, |beneath| &**beneath),
        )
    }

    /// The innermost frame in view that refines a variable, or the base frame where none does: what tells the filter's view apart, every equation being withheld in it.
    ///
    /// **Found past no other frame that registers a refinement.** The innermost frame in view is reached by its depth, whatever a settlement withholds inside it, and is linked to the nearest beneath that refines a variable. It says where what the filter remembers is kept and nothing the filter answers by, so it counts no read, as [`Frames::settled_under`] counts none: what the filter reads of the refinements is counted where it reads them.
    fn refining_a_variable(&self) -> &Frame {
        self.refinement_ceiling()
            .checked_sub(1)
            .and_then(|depth| self.frame_at(depth))
            .and_then(Frame::refining)
            .unwrap_or(&self.base)
    }

    /// The windows kept for `view`, one of each of the two reductions.
    fn windows(&self, view: KeptView) -> Option<&RefCell<[Option<KeptWindow>; 2]>> {
        match view {
            KeptView::Settlement(frame) => Some(&*self.settled_under(frame)?.settled_windows),
            KeptView::Filter => Some(&*self.refining_a_variable().filter_windows),
        }
    }

    /// What the last reading of `view` remembered, under the reduction `plain` names, taken for this one to start from, where the deepest frame it read still stands ([`Frame::settled_windows`](super::Frame), [`Frame::filter_windows`](super::Frame)): the context reads whether the rest of what it rests on does.
    pub fn take_window(&self, view: KeptView, plain: bool) -> Option<KeptWindow> {
        let kept = self.windows(view)?.borrow_mut()[usize::from(plain)].take()?;

        self.still_stand(kept.stood).then_some(kept)
    }

    /// File what a reading of `view` remembered under the reduction `plain` names, on what it rests on: `read`, the deepest frame it read ([`Frames::end_reads`]), and `footing`. Kept for the next reading of the view.
    pub fn keep_window(
        &self,
        view: KeptView,
        plain: bool,
        window: Window,
        footing: Footing,
        read: usize,
    ) {
        let stood = Prefix {
            stand: self.stand_number(),
            depth: read + 1,
            innermost: self.frame_at(read).map_or(0, |frame| frame.number),
        };
        if let Some(windows) = self.windows(view) {
            windows.borrow_mut()[usize::from(plain)] = Some(KeptWindow {
                window,
                stood,
                footing,
            });
        }
    }

    /// Whether every frame that stood at `prefix` still stands, in the stand it stood in.
    fn still_stand(&self, prefix: Prefix) -> bool {
        self.stand_number() == prefix.stand
            && self
                .frame_at(prefix.depth - 1)
                .is_some_and(|frame| frame.number == prefix.innermost)
    }

    /// The number of the stand the frames stand in: zero for the live ones.
    fn stand_number(&self) -> u64 {
        self.stands.last().copied().unwrap_or(0)
    }
    /// Whether any scrutinee refinement is registered, in a frame that stands or in one set aside. The cheap outer gate for the reducer probe — skipped on the common refinement-free reduction without hashing anything, and read off the counts the frames keep.
    pub fn has_scrutinee_refinements(&self) -> bool {
        !self.base.refinement_scrutinees.is_empty()
            || self
                .top
                .iter()
                .chain(self.aside.iter().flatten())
                .any(|top| top.scrutinees_through() > 0)
    }
    /// Whether some registered scrutinee key is told apart as `head` is ([`KeyHead`]). The second gate: only a head that is actually refined justifies building the candidate's key.
    ///
    /// **Asked of no key.** Each frame carries what the keys registered through it are told apart by ([`Frame`]'s `heads`), so this is a lookup in the base frame, in the innermost that stands, and in the innermost of those each judgment standing on held frames set aside, however many keys are in force.
    pub fn scrutinee_head_refined(&self, head: KeyHead) -> bool {
        self.base.heads.get(&head).is_some()
            || self
                .top
                .iter()
                .chain(self.aside.iter().flatten())
                .any(|top| top.heads.get(&head).is_some())
    }

    /// The entries in force a probe keyed `key` may hit, each as its key beside its arm's value: those held under a key of `key`'s hash up to its levels ([`Equations::candidates`](super::Equations::candidates)), from the frames no settlement withholds, innermost frame first and, within a frame, newest equation first, an entry that withholds one outside or that an arm inside sets aside passed over.
    ///
    /// Candidates and never an answer: the hash is blind to the levels and sorts a hit turns on, so [`Context::scrutinee_reduct`](crate::Context) holds each candidate's spelling and the probe's to one instance in turn, and takes the first that can be.
    pub fn scrutinee_candidates(&self, key: &Term) -> Vec<(Term, Term)> {
        self.scrutinee_frames_in_view()
            .flat_map(|frame| {
                let mut entries = frame
                    .refinement_scrutinees
                    .candidates(key)
                    .filter(|(_, entry)| {
                        !entry.withheld
                            && !self.withholds(frame.depth, entry)
                            && !self.withheld_inside(frame.depth, &entry.key)
                    })
                    .collect::<Vec<_>>();
                entries.sort_by_key(|(_, entry)| Reverse(entry.equation));

                entries.into_iter().map(|(_, entry)| {
                    self.mark_entry(entry);
                    (entry.key.clone(), entry.value.clone())
                })
            })
            .collect()
    }

    /// Every scrutinee entry the window leaves visible, by its name, innermost frame first and, within a frame, newest equation first, since an arm that solves a variable holds every equation in force in its own — what a stuck reduct is compared against once its written spelling missed, and the frame each must be settled from. Each entry is borrowed and none copied: `reduce::refined_reduct` walks this at every stuck form under a live guard, and a copy per walk was most of what that cost.
    pub fn visible_scrutinee_entries(&self) -> impl Iterator<Item = (EntryName, &ScrutineeEntry)> {
        self.scrutinee_frames_in_view().flat_map(move |frame| {
            let mut entries = self.shown(frame).collect::<Vec<_>>();
            // Stable, so one equation's spellings keep the order they were registered in.
            entries.sort_by_key(|(_, entry)| Reverse(entry.equation));

            entries.into_iter().map(move |(place, entry)| {
                self.mark_entry(entry);
                (EntryName::of(frame, place, entry), entry)
            })
        })
    }

    /// The entries of the one equation the view in force withholds alone ([`Frames::withhold_equation`]), each the depth of its frame and its equation beside its key and its value: what a view at its height counts and does not ask. No alias, and none that withholds an equation of a frame outside.
    pub fn withheld_alone(&self) -> Vec<([usize; 2], &ScrutineeEntry)> {
        let Some((depth, equation)) = self.masked else {
            return Vec::new();
        };

        self.frame_at(depth)
            .into_iter()
            .flat_map(|frame| frame.refinement_scrutinees.iter())
            .filter(|(_, entry)| entry.equation == equation && !entry.alias && !entry.withheld)
            .map(|(_, entry)| ([depth, equation], entry))
            .collect()
    }

    /// The entries of `frame` a scan reads, in the order they were registered: no alias, and none withheld or set aside.
    fn shown<'a>(&'a self, frame: &'a Frame) -> impl Iterator<Item = (i64, &'a ScrutineeEntry)> {
        self.answering(frame).filter(|(_, entry)| !entry.alias)
    }

    /// The entries of `frame` a probe may be answered by, an alias among them, in the order they were registered: none withheld or set aside.
    fn answering<'a>(
        &'a self,
        frame: &'a Frame,
    ) -> impl Iterator<Item = (i64, &'a ScrutineeEntry)> {
        frame.refinement_scrutinees.iter().filter(|(_, entry)| {
            !entry.withheld
                && !(self.loops_withheld && entry.of_a_loop)
                && !self.withholds(frame.depth, entry)
                && !self.withheld_inside(frame.depth, &entry.key)
        })
    }

    /// The depth of the innermost frame whose equations in view one that speaks of a loop is among ([`ScrutineeEntry::of_a_loop`]), where one is.
    ///
    /// **To ask counts no read.** It is asked of every term reduction looks up, and what it answers is nothing to one that names no loop: counted here, a settlement would rest on each frame in view whatever it reduced. A term it decides something of reads that frame, which its asker counts ([`Frames::read_frame`]).
    pub fn speaks_of_a_loop(&self) -> Option<usize> {
        if self.equations_withheld || !self.has_scrutinee_refinements() {
            return None;
        }
        let partly = self.upto.and_then(|(frame, _)| self.frame_at(frame));

        partly
            .into_iter()
            .chain(self.registering_in_view())
            .filter(|frame| frame.refinement_scrutinees.speaks_of_a_loop())
            .find(|frame| self.answering(frame).any(|(_, entry)| entry.of_a_loop))
            .map(|frame| frame.depth)
    }

    /// Count a read of the frame at `depth`, whose equations decided an answer.
    pub fn read_frame(&self, depth: usize) {
        self.count(depth);
    }

    /// Whether [`Frames::visible_scrutinee_entries`] lists any entry, with none put in order: asked at every stuck form under a live guard.
    pub fn shows_an_equation(&self) -> bool {
        self.scrutinee_frames_in_view()
            .any(|frame| self.shown(frame).next().is_some())
    }

    /// Every equation the window leaves in force with the depth of the frame that registers it, aliases among them, innermost frame first: what an arm that solves a variable restates or withholds. Listed so, none is read: what the arm's solution changes of one is, where it is restated.
    pub fn scrutinee_equations(&self) -> Vec<(usize, ScrutineeEntry)> {
        self.equations_in_force()
            .map(|(depth, entry)| (depth, entry.clone()))
            .collect()
    }

    /// [`Frames::scrutinee_equations`], each read, those `may` admits alone: one it leaves out is not copied.
    pub fn scrutinee_equations_that(
        &self,
        may: impl Fn(&ScrutineeEntry) -> bool,
    ) -> Vec<(usize, ScrutineeEntry)> {
        self.equations_in_force()
            .inspect(|(_, entry)| self.mark_entry(entry))
            .filter(|(_, entry)| may(entry))
            .map(|(depth, entry)| (depth, entry.clone()))
            .collect()
    }

    /// Each equation the window leaves in force, beside the depth of the frame that registers it.
    fn equations_in_force(&self) -> impl Iterator<Item = (usize, &ScrutineeEntry)> {
        self.refined_in_view().flat_map(move |frame| {
            frame
                .refinement_scrutinees
                .iter()
                .filter(move |(_, entry)| {
                    !entry.withheld && !self.withheld_inside(frame.depth, &entry.key)
                })
                .map(move |(_, entry)| (frame.depth, entry))
        })
    }

    /// Withhold, for as long as the current frame stands, the equation `entry` holds, under its own key: one a frame outside registers, or one the current frame does, which steps aside at the place it held. The façade clears the caches first.
    pub fn withhold_scrutinee(&mut self, entry: ScrutineeEntry) {
        let frame = self.innermost();
        let entry = ScrutineeEntry {
            withheld: true,
            ..entry
        };
        register(frame, entry);
    }

    /// Whether a frame that stands inside the one at depth `frame` withholds the equation `key` holds there, or holds an entry standing in for it.
    ///
    /// **Past a settlement's ceiling too.** A settlement withholds the refinements of the frames from its own inwards, and an arm's step-aside is no refinement: the recorded equation steps aside in the arm that restated or withheld it from every lookup and every settlement made while the arm stands, as the certifier's `Scope::restate` has it, so a restatement settled with its own frame withheld settles under the arm's re-typing and goes with it, and the recorded equation settles only where the arm does not stand.
    ///
    /// **Asked of no frame.** The innermost frame carries the keys the frames that stand set aside, each with the depth of the innermost that does ([`Frame`]'s `entries_aside`), so a pass over the entries in view asks one lookup an entry, and none where no arm set any aside: a walk of the frames inside each entry cost a pass its entries times its frames.
    fn withheld_inside(&self, frame: usize, key: &Term) -> bool {
        self.top.as_ref().is_some_and(|top| {
            top.retyped_at.is_some_and(|at| frame < at)
                || top
                    .entries_aside
                    .get(key)
                    .is_some_and(|inside| frame < *inside)
        })
    }

    /// The value the innermost arm in the window refines `name` to, where one refines it: one lookup in what the innermost local frame in view carries and one in the base frame's own, whatever the depth of the scope.
    pub fn refinement_of(&self, name: &Free) -> Option<&Term> {
        let refined = self
            .variables_in_view()
            .find_map(|variables| variables.get(name))?;
        self.mark(refined.number);

        Some(&refined.value)
    }

    /// Whether an arm in the window refines any variable.
    pub fn refines_a_variable(&self) -> bool {
        self.variables_in_view()
            .any(|variables| !variables.is_empty())
    }

    /// The variables the arms in the window refine, each with the value its innermost arm gives it. Each value marks the frame it came from, as a lookup of its variable does: a refinement an inner arm's stands in place of answers nothing, and is not marked.
    pub fn refined_variables(&self) -> Vec<(Free, Term)> {
        let mut variables = BTreeMap::new();
        for carried in self.variables_in_view() {
            for (name, refined) in carried.iter() {
                variables.entry(*name).or_insert(refined);
            }
        }
        for refined in variables.values() {
            self.mark(refined.number);
        }

        variables
            .into_iter()
            .map(|(name, refined)| (name, refined.value.clone()))
            .collect()
    }

    /// What carries the variables the window leaves refined, innermost first: the innermost local frame in view, which carries those of every local frame through it ([`Frame`]'s `refined_variables`), then the base frame, which holds its own. Read as every question put to the refinements in view is.
    fn variables_in_view(&self) -> impl Iterator<Item = &Persistent<Free, Refined>> {
        self.read_refinements();
        let local = self.local_in_view().map(|frame| &frame.refined_variables);
        let base = self.base_in_view().then_some(&self.base.refined_variables);

        local.into_iter().chain(base)
    }

    /// Whether `key` may be a scrutinee key registered in a frame a judgment standing on held frames set aside, and in none that stands: a guard the judgment's own frames register is its own, whether or not a settlement withholds it, and unfolds where it does not answer as it would with nothing set aside. A `Var`/`Proj` key stays neutral there for free (its refinement is not in view, so it does not unfold); an application key would otherwise unfold to its definition body and stop being a key. The reducer consults this to keep such a key neutral, so a solution committed where a guard is not in view stays a term the guard can still fire on where it is.
    ///
    /// **A may, asked of each candidate by `may_be`**: a probe meets a key at instances of its own, so a frame registers `key` where it holds a candidate the two could be one with ([`may_be_at_one_instance`](crate::may_be_at_one_instance)), which commits nothing. Read so, a key stands as it is spelled where it may be the guard's, and reduction goes on where it cannot be.
    pub fn is_key_set_aside(&self, key: &Term, may_be: impl Fn(&Term) -> bool) -> bool {
        if !self.aside.is_empty() {
            self.read_scope();
        }
        let registers = |frame: &Frame| {
            frame
                .refinement_scrutinees
                .candidates(key)
                .any(|(_, entry)| may_be(&entry.key))
        };

        self.refined_aside().any(registers) && !self.refined_standing().any(registers)
    }

    /// The depth past the frames no settlement withholds: the depth of the frame a settlement withholds from, or past the innermost. Clamped, so a frame popped past that point withholds everything rather than reaching past the frames that stand.
    fn refinement_ceiling(&self) -> usize {
        let standing = self.top.as_ref().map_or(1, |top| top.depth + 1);
        self.withhold_refinements_from
            .unwrap_or(standing)
            .min(standing)
    }

    /// The innermost local frame the window leaves in view, where it leaves one: the one a depth under the ceiling, reached in a logarithm of what a settlement withholds.
    fn local_in_view(&self) -> Option<&Rc<Frame>> {
        self.refinement_ceiling()
            .checked_sub(1)
            .and_then(|depth| at(self.top.as_ref()?, depth))
    }

    /// Whether the window leaves the base frame in view: it does but where a settlement withholds from the base frame itself.
    fn base_in_view(&self) -> bool {
        self.refinement_ceiling() > 0
    }

    /// The frames the window leaves visible that register a refinement, innermost first, with no read counted: those of the local frames in view, then the base frame.
    fn registering_in_view(&self) -> impl Iterator<Item = &Frame> + Clone {
        refined_through(self.local_in_view())
            .map(|frame| &**frame)
            .chain(self.refined_base_in_view())
    }

    /// The base frame, where the window leaves it in view and it registers a refinement.
    fn refined_base_in_view(&self) -> Option<&Frame> {
        (self.base_in_view() && self.base.refined()).then_some(&self.base)
    }

    /// Count the read a question put to the refinements in view makes: of the innermost frame in view that registers one, the frames beneath it holding their refinements still while it stands. It marks none: what answers the question marks its own frame.
    fn read_refinements(&self) {
        if let Some(innermost) = self.registering_in_view().next() {
            self.count(innermost.depth);
        }
    }

    /// The frames the window leaves visible that register a refinement, innermost first: those whose refinements a lookup reads.
    fn refined_in_view(&self) -> impl Iterator<Item = &Frame> {
        self.read_refinements();
        self.registering_in_view()
    }

    /// Begin withholding the refinements of the frame at depth `frame` and every frame inside it, returning the previous limit — the bracket intrinsic for `Context::with_refinements_withheld_from`.
    ///
    /// Always at or outside the current limit, since a settlement is only ever asked for an entry the window already shows, so nesting narrows the window and restoring widens it back.
    pub fn withhold_refinements_from(&mut self, frame: usize) -> Withheld {
        self.install(Some(frame), None, None)
    }

    /// Begin withholding the refinements of the frame at depth `frame` and every frame inside it, but for the equations that frame registered before the one numbered `equation`, returning what was withheld before: the bracket intrinsic for `Context::with_equations_withheld_from`, the view the entry of that equation settles its own spelling in where its frame registered one before it — the view of its own height ([`Frames::own_bound`]).
    ///
    /// The certifier's `Scope::hide_refinements_from`, which withholds from a position: an equation an arm registers beside another — the instances its solution restates, a catch-all's tests — is settled with the ones registered before it in view and the ones after it withheld, as the certifier settles it. The frame's refinements of variables stay withheld, as they are where its frame is withheld whole.
    pub fn withhold_from_equation(&mut self, frame: usize, equation: usize) -> Withheld {
        self.install(Some(frame), Some((frame, equation)), None)
    }

    /// Begin withholding the entries of one equation alone — the one numbered `equation` among those the frame at depth `frame` registers — in the view of `height`, returning what was withheld before: the bracket intrinsic for `Context::with_equation_withheld`, the view an entry's spelling is settled again in at a height past its own, and asked about.
    ///
    /// The certifier's `Scope::mask_refinement`. The equations registered since the entry's are in view, which is what the spelling is settled again for; the equation itself is withheld for the reason its own settlement withholds it. One equation and not its frame: the equations an arm registers together — the instances its solution restates, a catch-all's tests — stay in view while one of them is settled again.
    pub fn withhold_equation(&mut self, height: Height, frame: usize, equation: usize) -> Withheld {
        let upto = (height.below > 0).then_some((height.frame, height.below));
        self.install(Some(height.frame), upto, Some((frame, equation)))
    }

    /// Install a view, answering the one it replaces.
    fn install(
        &mut self,
        from: Option<usize>,
        upto: Option<(usize, usize)>,
        masked: Option<(usize, usize)>,
    ) -> Withheld {
        Withheld {
            from: mem::replace(&mut self.withhold_refinements_from, from),
            upto: mem::replace(&mut self.upto, upto),
            masked: mem::replace(&mut self.masked, masked),
            equations_withheld: mem::replace(&mut self.equations_withheld, false),
            loops_withheld: mem::replace(&mut self.loops_withheld, false),
        }
    }

    /// Begin withholding every equation the view in force shows, and no variable its arms refine, returning what was withheld before: the bracket intrinsic for `Context::with_every_equation_withheld`, the view the filter reads in.
    ///
    /// The certifier's filter, which withholds its equations from position nought: a variable a case solves is bound to its solution there, as a `let` binds a local, and is no equation. Here both are a frame's refinements, so the two are told apart. The filter spells the form and its keys with refined variables substituted, and not the types it looks up, so a local bound in an arm at a type that names a variable the arm refines is typed only with that variable in view. A variable the view in force withholds, as a settlement's does, stays withheld.
    pub fn withhold_every_equation(&mut self) -> Withheld {
        Withheld {
            from: self.withhold_refinements_from,
            upto: self.upto,
            masked: self.masked,
            equations_withheld: mem::replace(&mut self.equations_withheld, true),
            loops_withheld: self.loops_withheld,
        }
    }

    /// Begin withholding the equations that speak of a loop besides what the view in force withholds, returning what was withheld before: the view a question is asked in again (`Context::settling_without_loops`).
    pub fn withhold_loops(&mut self) -> Withheld {
        Withheld {
            from: self.withhold_refinements_from,
            upto: self.upto,
            masked: self.masked,
            equations_withheld: self.equations_withheld,
            loops_withheld: mem::replace(&mut self.loops_withheld, true),
        }
    }

    /// Whether the view in force withholds the equations that speak of a loop.
    pub fn withholds_loops(&self) -> bool {
        self.loops_withheld
    }

    /// Restore what [`withhold_refinements_from`](Self::withhold_refinements_from), [`withhold_from_equation`](Self::withhold_from_equation), [`withhold_equation`](Self::withhold_equation) or [`withhold_every_equation`](Self::withhold_every_equation) replaced.
    pub fn restore_withheld_refinements(&mut self, previous: Withheld) {
        self.withhold_refinements_from = previous.from;
        self.upto = previous.upto;
        self.masked = previous.masked;
        self.equations_withheld = previous.equations_withheld;
        self.loops_withheld = previous.loops_withheld;
    }

    /// The height the view in force reads a reduced spelling at ([`Height`]): past every equation it shows. With one equation withheld alone, whose spelling is being settled again or asked about, it is read one equation short: the others answer as they did before the innermost of them was registered.
    ///
    /// The certifier's `Scope::height`, over the equations of frames, counted alike: an entry's spelling at a height is a function of the spellings at the heights beneath it, so which of two entries a probe asked first moves neither, and a nest of settlements asks at heights that only fall.
    pub fn height(&self) -> Height {
        let shown = match self.upto {
            Some((frame, below)) if below > 0 => Height { frame, below },
            _ => self.whole_below(self.refinement_ceiling()),
        };
        match self.masked {
            Some(_) => self.one_short(shown),
            None => shown,
        }
    }

    /// The height of every frame before `ceiling` whole: past the innermost of them that registers a refinement, or of none where none does.
    fn whole_below(&self, ceiling: usize) -> Height {
        Height::whole(
            self.refined_standing()
                .map(|frame| frame.depth)
                .find(|depth| *depth < ceiling)
                .map_or(0, |depth| depth + 1),
        )
    }

    /// The height one equation short of `height`: its view without the innermost equation it shows, and without that equation's frame where it is the frame's only one shown.
    pub fn one_short(&self, height: Height) -> Height {
        let (frame, shown) = match (height.below, height.frame.checked_sub(1)) {
            (0, Some(frame)) => (frame, equations_held(self.named_by_height(frame))),
            (0, None) => return height,
            (below, _) => (height.frame, below),
        };
        match shown {
            0 | 1 => self.whole_below(frame),
            shown => Height {
                frame,
                below: shown - 1,
            },
        }
    }

    /// The height up to which `entry` reads its own spelling: the one past it, or past its frame where it is the last its frame holds. At a height past that one, a probe reads its spelling settled again ([`Frames::withhold_equation`]); the equations its frame registers after it, and the frame's refinements of variables, are what such a height adds to its own.
    pub fn own_bound(&self, entry: &EntryName) -> Height {
        match entry.equation() + 1 >= equations_held(self.registering(entry)) {
            true => Height::whole(entry.depth() + 1),
            false => Height {
                frame: entry.depth(),
                below: entry.equation() + 1,
            },
        }
    }

    /// Whether the view in force withholds `entry`, registered in the frame at depth `frame`, past the frames it withholds whole: as the one equation withheld alone, or as one past those it shows of its frame.
    fn withholds(&self, frame: usize, entry: &ScrutineeEntry) -> bool {
        self.masked == Some((frame, entry.equation))
            || self
                .upto
                .is_some_and(|(upto, below)| upto == frame && entry.equation >= below)
    }

    /// The frames whose scrutinee entries the view in force reads, innermost first: those in view, and inside them the frame whose earlier equations alone it shows. None where the view withholds every equation.
    fn scrutinee_frames_in_view(&self) -> impl Iterator<Item = &Frame> {
        let partly = self.upto.and_then(|(frame, _)| self.frame_at(frame));
        let shown = !self.equations_withheld;

        partly
            .into_iter()
            .chain(self.refined_in_view())
            .filter(move |_| shown)
    }

    /// Whether the frame that registers `entry` registered an equation in force before the entry's own: where it did, that equation's own spelling is settled with those in view ([`Frames::withhold_from_equation`]).
    pub fn registers_before(&self, entry: &EntryName) -> bool {
        self.registering(entry)
            .refinement_scrutinees
            .iter()
            .any(|(_, held)| !held.withheld && held.equation < entry.equation())
    }

    /// Whether the frame that registers `entry` reads what stands outside it otherwise than the frames outside do: it sets one of their equations aside, or binds one of their locals again at another type. What a settlement of its entries remembers is then no table's that a frame outside keeps.
    pub fn stands_apart(&self, entry: &EntryName) -> bool {
        let frame = self.registering(entry);

        frame.retypes()
            || frame
                .entries_aside
                .iter()
                .any(|(_, depth)| *depth == frame.depth)
    }

    /// The keys the innermost frame holds an entry in force of the equation numbered `equation` under that a spelling of `key` may be one with ([`Equations::candidates`](super::Equations::candidates)): what a key registered there is identified among.
    pub fn innermost_keys(&self, key: &Term, equation: usize) -> impl Iterator<Item = &Term> {
        self.innermost_frame()
            .refinement_scrutinees
            .candidates(key)
            .filter(move |(_, entry)| !entry.withheld && entry.equation == equation)
            .map(|(_, entry)| &entry.key)
    }

    /// The depth of the innermost frame: what tells an equation it registers from one a frame outside does.
    pub fn innermost_depth(&self) -> usize {
        self.innermost_frame().depth
    }

    /// The number the innermost frame took where it was entered: what an equation it registers or changes is said by ([`ScrutineeEntry::said_by`]).
    pub fn innermost_number(&self) -> u64 {
        self.innermost_frame().number
    }

    /// The number the next equation the innermost frame registers takes ([`ScrutineeEntry::equation`]): one past the greatest it holds.
    pub fn next_equation(&self) -> usize {
        self.innermost_frame()
            .refinement_scrutinees
            .iter()
            .map(|(_, entry)| entry.equation + 1)
            .max()
            .unwrap_or(0)
    }

    /// The frozen telescope and identity spine for the *current* Γ, shared: the innermost frame's, which the frames extend a binder at a time ([`Frame`]), so minting a metavariable costs nothing more than the one before it, whatever the scope.
    ///
    /// Γ is the *local* binders only — the locals of the frames past the base, each name once at its innermost binding. Declarations are no binders, so an item's elaboration is independent of how much else is in scope: a metavariable born deep in a proof carries just its enclosing binders, not the whole prelude, keeping the contextual solve's spine a small pattern (and the prelude cacheable).
    pub fn identity_snapshot(&self) -> (BirthTelescope, SharedSpine) {
        self.read_scope();
        match &self.top {
            Some(top) => (top.telescope.clone(), top.spine.clone()),
            None => (BirthTelescope::default(), SharedSpine::new()),
        }
    }

    /// The current Γ's telescope alone: each local of the frames past the base once, at its innermost binding, in binding order, as [`Frames::identity_snapshot`] hands it to a metavariable.
    pub fn birth_telescope(&self) -> BirthTelescope {
        self.read_scope();
        self.top
            .as_ref()
            .map(|top| top.telescope.clone())
            .unwrap_or_default()
    }
}

/// Keep in `frame` what `entry`, which it is about to register under its key, makes of the keys set aside ([`Frame`]'s `entries_aside`): the key at the frame's own depth where the entry withholds or restates the equation the key holds outside.
///
/// **Set aside for as long as the frame stands**, whatever the frame registers under the key afterwards: an arm's solution can spell another equation's instance as a key the arm has set aside, and that instance answers in the arm while the recorded equation stays out of it. In view again, the recorded one would be settled at the types the arm re-types its locals at, and keep that spelling past the arm.
fn set_entry_aside(frame: &mut Frame, entry: &ScrutineeEntry) {
    if entry.withheld || entry.restates {
        frame.entries_aside.insert(entry.key.clone(), frame.depth);
    }
}

/// Forget what the settlements made under `frame`'s refinements remembered: the frame registers another, which they were not made under.
fn forget_settled_windows(frame: &Frame) {
    *frame.settled_windows.borrow_mut() = Default::default();
    // A spelling settled again with this frame innermost in view read what the frame registered then.
    *frame.spellings_again.borrow_mut() = Default::default();
    // So did a reading of a guard that ran out.
    *frame.ran_out.borrow_mut() = Default::default();
}

/// Register `entry` in `frame` under its key, keeping what the frame carries of the keys registered through it: which are set aside, and what each is told apart by. What was settled under its refinements goes. The place it takes.
fn register(frame: &mut Frame, entry: ScrutineeEntry) -> i64 {
    set_entry_aside(frame, &entry);
    if let Some(head) = KeyHead::of(&entry.key) {
        frame.heads.insert(head, ());
    }
    let place = frame.refinement_scrutinees.insert(entry);
    forget_settled_windows(frame);

    place
}

/// Forget what the windows kept on `frame` hold of the name `name`, which a fresh definition can unstick a reduct on.
fn forget_in_windows(frame: &Frame, name: &Mention) {
    for windows in frame.kept_windows() {
        for kept in windows.borrow_mut().iter_mut().flatten() {
            kept.window.retain_without(name);
        }
    }
}

/// What a judgment standing on held frames set aside beside the frames themselves ([`Frames::stand_on`]): the withholding in force among them, and what the settlements under way have recorded of them.
#[derive(Debug)]
pub struct SetAside {
    withheld: Withheld,
    probing: Vec<Probes>,
}

/// What a settlement, or a question asked in a settlement's view, withholds of the refinement stack, as [`Frames::restore_withheld_refinements`] puts it back: the frame it withholds from, the equations it shows of that frame all the same, the one equation it withholds alone, and whether it withholds every equation.
#[derive(Debug, Clone, Copy)]
pub struct Withheld {
    from: Option<usize>,
    upto: Option<(usize, usize)>,
    masked: Option<(usize, usize)>,
    equations_withheld: bool,
    /// Whether the equations that speak of a loop are withheld ([`Frames::withhold_loops`]).
    loops_withheld: bool,
}

/// A height: how much of the equations in force a view shows, as the certifier counts its equations, ordered frame first. It shows every frame before `frame` whole and, past them, the equations `frame` registers numbered below `below` ([`ScrutineeEntry::equation`]) and none of its refinements of variables; at `below` zero it shows nothing of `frame`.
///
/// **A frame's equations are heights of their own.** An arm registers several where its solution restates the equations in force, or where a catch-all passes several keys, and the certifier records each at a position of its own: a frame counted whole would read an equation registered before another at its own height, where the certifier settles it again with the later one in view.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Height {
    frame: usize,
    below: usize,
}

impl Height {
    /// The height of every frame before `frame` whole.
    fn whole(frame: usize) -> Self {
        Self { frame, below: 0 }
    }

    /// The frame whose memo a spelling settled again at this height is kept in: the innermost one its view shows any of, or `None` where it shows none ([`Frame::spellings_again`](super::Frame)).
    pub fn ends_at(self) -> Option<usize> {
        match self.below {
            0 => self.frame.checked_sub(1),
            _ => Some(self.frame),
        }
    }
}

/// What the elaboration holds of the declarations it has made: each top-level name's type and universe scheme, and its definition where it has one. Beneath every frame and never inside one, since a declaration stands for the whole elaboration: only one whose item is refused is forgotten ([`Frames::forget`]).
#[derive(Debug, Default)]
struct TopLevel {
    assumptions: HashMap<Global, Declared>,
    definitions: HashMap<Global, DefEntry>,
}

/// The type a declaration is read at, under the universe context it is generalized over.
#[derive(Debug)]
struct Declared {
    type_: Term,
    universes: UniverseContext,
}

/// How many equations `frame` holds in force, counted by their numbers: one past the greatest.
fn equations_held(frame: &Frame) -> usize {
    frame
        .refinement_scrutinees
        .iter()
        .filter(|(_, entry)| !entry.withheld)
        .map(|(_, entry)| entry.equation + 1)
        .max()
        .unwrap_or(0)
}
