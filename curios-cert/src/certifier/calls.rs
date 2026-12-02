//! The recursive calls one walk typed — the call sites a group's descent is decided from.
//!
//! Like the erased positions, this is the certifier's *output*, collected during the typing walk because that is the only place the answer is available. A group's members are assumed under fresh locals while its bodies are checked (`check_group`), so a recursive call, as the certifier types it, is an application whose spine head is one of those locals, and every such application the walk types is a call it records. What the walk types is every position it accepts, which is what makes the set fail closed where a separate traversal fails open: a position that traversal never visits contributes no edge, and a group with no edges is accepted. A field that stores a member is the one path whose calls its check records rather than its typing, whatever the typing recorded ([`Certifier::record_stored`]), so it fails closed as the rest does.
//!
//! **Graded when recorded.** A call is graded by the shared [`grade`] once its arguments are typed, against every parameter of the caller's part as the member's leading lambdas bind them — one typed in a binder's type, before the binders after it, hands those nothing it is graded against, so the shared walk's grading of the call is its own — under a [`SizeContext`] the arms enclosing the call built: each arm's own case, where it scrutinizes a binder, its binders below the value it scrutinizes, where it scrutinizes an expression, and nothing its index inversion solved ([`Certifier::assume_arm`]), whose solutions are typed recording no call ([`Certifier::unrecorded`]) — its payload binders, the nonzero facts a boolean or switch arm establishes, and, where a lambda is applied on the spot, each of its binders standing for its argument. The context lives in the certifier's scope brackets: `Certifier::scoped` marks it and retracts it with the binders, so an arm's knowledge leaves with the arm on every path.
//!
//! **Closed per group.** When `check_group` has checked every body, the group's calls close to a verdict through the shared [`decide`] — the local gate's, and the one type totality and proof totality read for the group, an inline one included. A group the walk never typed has no verdict, and a reader takes that as `Partial`.

#[cfg(test)]
mod tests;

use {
    super::{Certifier, Error},
    curios_analysis::{
        Answer, Applied, Call, FieldPlace, GroupParts, PartShape, Segment, SizeContext, Standing,
        Stored, base_part, binder_bounds, call_path, decide, grade, group_parts, handed,
        handed_member, handed_within, nonzero_by, part_calls, refined_by_arm, ruled_out,
        stored_calls,
    },
    curios_common::Keyed,
    curios_core::{Free, Global, Intrinsic, RecGroup, Subterm, Term, Totality},
    std::{
        collections::{HashMap, HashSet},
        iter, mem,
    },
};

#[derive(Default)]
pub struct Calls {
    /// What the arms enclosing the position being typed have established.
    context: SizeContext,
    /// The groups whose bodies are being checked, innermost last.
    frames: Vec<Frame>,
    /// Each group this walk checked, with what its typed calls closed to; a group filed as it is stated ([`Certifier::file_group`]), with what every assignment's verdict said.
    verdicts: HashMap<Keyed<RecGroup>, Totality>,
    /// The groups a turn withheld a member of: those whose calls, as the walk both checkers take a turn by finds them, do not descend. Kept apart from what the typed calls closed to, a group's verdict being the worse of the two ([`Certifier::group_verdict`]).
    withheld: HashSet<Keyed<RecGroup>>,
    /// How many groups that do not descend this walk has closed — or met again through a memo hit on a typing that closed one. A judgment compares it before and after to learn whether such a group was typed inside it, which is how a verdict reaches what encloses the group without anything looking the group up: the group is typed with its enclosing binders opened, and a term that holds it holds it closed.
    partial: usize,
    /// For each group checked, whether each member's signature or body enclosed a group of its own that does not descend.
    members_enclosing: HashMap<Keyed<RecGroup>, Vec<bool>>,
    /// The definitions whose check enclosed a group that does not descend.
    definitions_enclosing: HashSet<Global>,
    /// Whether the next judgment types the head of an application spine, which is part of the call the spine makes rather than a call of its own.
    spine_head: bool,
    /// Whether the lambdas the next check opens are a member body's leading lambdas, whose binders are the member's parameters.
    parameters: bool,
    /// What the lambda or the record literal the next check opens is handed where its callee applies it ([`handed`]): taken by that check alone, as `parameters` is.
    assumed: Option<Handed>,
    /// The path rooted at a member local the next typing of that term is handed where its callee applies it — the member bare, applied to its own arguments, or a field projected after them — with what the callee hands it ([`handed`]): calls graded through each in place of ones claiming nothing. Keyed by the term, as `within` is, so no other typing takes it: a call of the same member among the path's own arguments is another term.
    handed: Option<(Term, Handed)>,
    /// The application of a definition to its leading lambdas' arguments the next typing of that term is handed where its callee applies it ([`handed`]): what its own arguments are handed in turn ([`handed_within`]). Keyed by the term, so no other application's typing takes it.
    within: Option<(Term, Handed)>,
    /// What the record literal the next judgment types is handed, which its rule hands each field by its slot. Taken by that judgment alone, as `record` is.
    literal: Option<Handed>,
    /// The steps after the application whose head the next judgment types, nearest first — the argument lists of a curried spine, and the fields a path projects between them — which its head reads whole, as the elaborator's walk does. Taken by that judgment alone, as `spine_head` is.
    later: Vec<Segment>,
    /// What a spine's head handed the argument lists after its own, nearest first, left for the application around it to take its share of once its head is typed.
    rest_handed: Vec<Option<Handed>>,
    /// Whether the record literal the next judgment types is what a member's leading lambdas answer, or a record held at a field of one, so its fields are checked as the parts they are ([`Certifier::enter_field`]). Taken by that judgment alone, as `parameters` is.
    record: bool,
    /// How many judgments under way type a term no body states, whose calls are none a group makes ([`Certifier::unrecorded`]).
    unrecorded: usize,
    /// The definition applied at a field of the record a part answers that the next typing of that term types, which answers it held ([`GroupParts`]). Keyed by the term, so no other application's typing takes it.
    held: Option<Term>,
    /// The field that stores a member whose typing is about to run, which records no call of its own path: its check records the calls it makes ([`Certifier::record_stored`]). Keyed by the term, so no other path's typing takes it, and a typing that takes no mark records the path as it records any other, beside them.
    stored: Option<Term>,
}

/// What a call hands one argument where its callee applies it ([`handed`]), once for each frame whose body is being checked: the frame, and the callee's applications of the argument and of its fields graded against that frame's caller. A lambda handed inside an inner group's body runs within the enclosing member's invocation too, so its binders stand to every caller whose body holds it, as a call of an enclosing member is graded against that member's parameters ([`Certifier::record_call`]).
pub type Handed = Vec<(usize, Applied)>;

/// What the field at `slot` of a record literal handed `handed` is handed: each frame's applications of that field and of each path under it.
pub fn field_handed(handed: &Handed, slot: usize) -> Handed {
    handed
        .iter()
        .map(|(frame, applied)| (*frame, applied.field(slot)))
        .collect()
}

/// What [`Certifier::enter_field`] replaced, for [`Certifier::leave_field`] to put back: the part whose body was being checked, with its parameters, and where in its member's record the check stood.
pub(super) struct Entered {
    caller: Option<(usize, Vec<Free>)>,
    path: Vec<usize>,
}

/// One group whose bodies are being checked.
struct Frame {
    /// The locals its members are assumed under while the bodies are checked.
    members: Vec<Free>,
    /// The group's parts ([`PartShape`]): each member's leading lambdas and each field lambda of the record under them, with the arity a call to it is graded over.
    parts: Vec<PartShape>,
    /// The fields of its members' records that hold a definition ([`GroupParts`]).
    held: Vec<FieldPlace>,
    /// The fields of its members' records that store a member ([`GroupParts`]).
    stored: Vec<Stored>,
    /// The part whose body is being checked, and the parameters its lambdas have bound so far. `None` before the bodies and after them: a member named in a signature or in the group's tail is not a call from a body.
    caller: Option<(usize, Vec<Free>)>,
    /// Where in the record its member's leading lambdas answer the check stands: empty but while a field of it is checked.
    path: Vec<usize>,
    calls: Vec<Call>,
    /// What reduction unfolds each member's local to while the group's bodies are checked: its selection out of the members known to terminate, for each of those, and nothing for one withheld ([`Calls::member_value`]).
    values: Vec<Option<Term>>,
}

/// Where the recorder stood when a scope bracket opened, for [`Calls::retract`] to return to.
pub struct CallsMark {
    context: usize,
    frames: usize,
}

/// What the recorder held when a walk that may be refused began, for [`Calls::take_back`] to return to.
pub struct Recorded {
    /// For each frame open then, how many calls it held and how many parameters its caller had bound.
    frames: Vec<(usize, usize)>,
    partial: usize,
    spine_head: bool,
    parameters: bool,
}

impl Calls {
    /// The verdict of `group` whose typed calls closed to `typed`: unfounded where a turn withheld a member of it.
    fn verdict(&self, group: &Keyed<RecGroup>, typed: Totality) -> Totality {
        match self.withheld.contains(group) {
            true => Totality::Unfounded,
            false => typed,
        }
    }

    pub fn mark(&self) -> CallsMark {
        CallsMark {
            context: self.context.depth(),
            frames: self.frames.len(),
        }
    }

    /// Close whatever the bracket `mark` opened — the arm knowledge entered and the groups opened within it — answering whether any knowledge was closed.
    pub fn retract(&mut self, mark: CallsMark) -> bool {
        let established = self.context.depth() > mark.context;
        self.context.exit_to(mark.context);
        self.frames.truncate(mark.frames);

        established
    }

    /// What the recorder holds now, for a walk that may be refused to be taken back to.
    pub fn recorded(&self) -> Recorded {
        Recorded {
            frames: self
                .frames
                .iter()
                .map(|frame| {
                    let bound = frame.caller.as_ref().map_or(0, |(_, bound)| bound.len());
                    (frame.calls.len(), bound)
                })
                .collect(),
            partial: self.partial,
            spine_head: self.spine_head,
            parameters: self.parameters,
        }
    }

    /// Take back what a refused walk recorded since `recorded`: the calls it added to the frames that stood open, the parameters it bound, the groups it counted as not descending, and the two flags, which a refusal leaves as the judgment it interrupted had set them. Asked once the walk's bracket has closed the frames the walk opened ([`Calls::retract`]), so the frames left are the ones `recorded` counted.
    ///
    /// A group's verdict, and the terms whose typing closed a group that does not descend, stay: each is filed under what it is about and is true of it however the walk around it ended.
    pub fn take_back(&mut self, recorded: Recorded) {
        for (frame, (calls, bound)) in self.frames.iter_mut().zip(recorded.frames) {
            frame.calls.truncate(calls);
            if let Some((_, parameters)) = &mut frame.caller {
                parameters.truncate(bound);
            }
        }
        self.partial = recorded.partial;
        self.spine_head = recorded.spine_head;
        self.parameters = recorded.parameters;
    }

    /// Whether the judgment about to run types a spine head, clearing the flag for the ones after it.
    pub fn take_spine_head(&mut self) -> bool {
        mem::take(&mut self.spine_head)
    }

    /// Mark the next judgment as typing the head of an application spine.
    pub fn set_spine_head(&mut self) {
        self.spine_head = true;
    }

    /// Mark the record literal the next judgment types as what a member's leading lambdas answer, or a record held at a field of one.
    pub fn mark_record(&mut self) {
        self.record = true;
    }

    /// Whether what the body being checked answers is its member's record, or a record held at a field of one: the body is the leading lambdas', where a field lambda answers a record of its own call, whose fields are no parts.
    pub fn answers_member_record(&self) -> bool {
        self.frames.last().is_some_and(|frame| {
            frame
                .caller
                .as_ref()
                .is_some_and(|(caller, _)| frame.parts[*caller].path.is_empty())
        })
    }

    /// Whether the record literal about to be typed is one [`Calls::mark_record`] marked, clearing the mark for the judgments after it.
    pub fn take_record(&mut self) -> bool {
        mem::take(&mut self.record)
    }

    /// The steps after the application or projection about to be typed, clearing them for the judgments after it: empty but where it heads a spine.
    pub fn take_later(&mut self) -> Vec<Segment> {
        mem::take(&mut self.later)
    }

    /// Hand the head about to be typed the steps after it, `later`, nearest first.
    pub fn set_later(&mut self, later: Vec<Segment>) {
        self.later = later;
    }

    /// What the head just typed handed the argument lists after its own, clearing it: empty where it handed nothing, a memo's answer among them.
    pub fn take_rest_handed(&mut self) -> Vec<Option<Handed>> {
        mem::take(&mut self.rest_handed)
    }

    /// Leave the application around the one just typed what its spine's head handed the lists after this one.
    pub fn leave_rest_handed(&mut self, rest: Vec<Option<Handed>>) {
        self.rest_handed = rest;
    }

    /// Whether the check about to run opens a member's leading lambdas, clearing the flag for the ones after it.
    pub fn take_parameters(&mut self) -> bool {
        mem::take(&mut self.parameters)
    }

    /// Mark the next check as still opening a member's leading lambdas — the body of one that was.
    pub fn continue_parameters(&mut self) {
        self.parameters = true;
    }

    /// What the lambda the check about to run opens is handed, clearing it for the ones after it.
    pub fn take_assumed(&mut self) -> Option<Handed> {
        self.assumed.take()
    }

    /// The calls the typing of `term`, a path rooted at a member, makes where its callee applies it, clearing them: `None` for any other term.
    pub fn take_handed(&mut self, term: &Term) -> Option<Handed> {
        match &self.handed {
            Some((path, _)) if path == term => self.handed.take().map(|(_, handed)| handed),
            _ => None,
        }
    }

    /// The applications the typing of the application `term` about to run is handed where its callee applies it, clearing them: `None` for any other term.
    pub fn take_within(&mut self, term: &Term) -> Option<Handed> {
        match &self.within {
            Some((application, _)) if application == term => {
                self.within.take().map(|(_, handed)| handed)
            }
            _ => None,
        }
    }

    /// Hand the argument whose check is about to run what its callee applies it with, `handed`: a lambda takes it as its binders' bounds, a record literal hands each field its own, a member local, bare or applied to its own arguments, takes it as the calls it makes, and a definition applied to one list of arguments hands them what its parts apply of them.
    pub fn hand(&mut self, argument: &Term, handed: Handed) {
        match &**argument {
            Subterm::Func(_) | Subterm::Struct(_) | Subterm::Tuple(_) => {
                self.assumed = Some(handed)
            }
            _ => {
                let (root, steps) = call_path(argument);
                // A local's own arguments, then the fields projected after them: a member's field handed on is the member at the longer path, what the callee applies of it applied of that path.
                let called = steps
                    .iter()
                    .take_while(|step| matches!(step, Segment::Arguments(_)))
                    .count();
                let path = steps[called..]
                    .iter()
                    .map(|step| match step {
                        Segment::Field(slot) => Some(*slot),
                        Segment::Arguments(_) => None,
                    })
                    .collect::<Option<Vec<_>>>();
                match (&*root, steps.as_slice(), path) {
                    (Subterm::Var(var), _, Some(path)) => {
                        let handed = handed
                            .into_iter()
                            .map(|(frame, applied)| (frame, applied.under(&path)))
                            .collect();
                        self.handed = var.as_free().map(|_| (argument.clone(), handed));
                    }
                    (Subterm::Instance(_), [Segment::Arguments(_)], _) => {
                        self.within = Some((argument.clone(), handed));
                    }
                    _ => {}
                }
            }
        }
    }

    /// Clear whatever the check of an argument left of what was handed to it, whether or not it took it.
    pub fn clear_handed(&mut self) {
        self.assumed = None;
        self.handed = None;
        self.within = None;
        self.literal = None;
        self.held = None;
        self.stored = None;
    }

    /// The field at `slot` of the record being checked, its member's or one held at a field of it, among those the group's parts say store a member ([`GroupParts`]), by its place there.
    pub fn stores_member(&self, slot: usize) -> Option<usize> {
        let frame = self.frames.last()?;
        let (caller, _) = frame.caller.as_ref()?;
        frame.stored.iter().position(|stored| {
            stored.holder == *caller
                && stored.place.path.split_last() == Some((&slot, frame.path.as_slice()))
        })
    }

    /// Mark `term`, a field that stores a member, as one whose check records its path's calls.
    pub fn store(&mut self, term: &Term) {
        self.stored = Some(term.clone());
    }

    /// Whether the check of the path `term` about to be typed records its calls, clearing the mark: `false` for any other term.
    pub fn take_stored(&mut self, term: &Term) -> bool {
        match &self.stored {
            Some(stored) if stored == term => self.stored.take().is_some(),
            _ => false,
        }
    }

    /// Whether the field at `slot` of the record being checked, its member's or one held at a field of it, holds a definition, as the group's parts say ([`GroupParts`]).
    pub fn holds_definition(&self, slot: usize) -> bool {
        self.frames.last().is_some_and(|frame| {
            frame.caller.as_ref().is_some_and(|(caller, _)| {
                let member = frame.parts[*caller].member;
                frame.held.iter().any(|field| {
                    field.member == member
                        && field.path.split_last() == Some((&slot, frame.path.as_slice()))
                })
            })
        })
    }

    /// Mark `term`, a definition applied at a field of the record a part answers, as answered held by the typing about to run.
    pub fn hold(&mut self, term: &Term) {
        self.held = Some(term.clone());
    }

    /// Whether the typing of the application `term` about to run answers it held, clearing the mark: `false` for any other term.
    pub fn take_held(&mut self, term: &Term) -> bool {
        match &self.held {
            Some(held) if held == term => self.held.take().is_some(),
            _ => false,
        }
    }

    /// Hand the record literal the next judgment types what `handed` says its callee applies it with.
    pub fn set_literal(&mut self, handed: Handed) {
        self.literal = Some(handed);
    }

    /// What the record literal about to be typed is handed, clearing it for the judgments after it.
    pub fn take_literal(&mut self) -> Option<Handed> {
        self.literal.take()
    }

    /// What the local `name` unfolds to in reduction: where it names a member known to terminate of a group whose bodies are being checked, its selection out of the members known to terminate ([`Certifier::read_known`]), and nothing otherwise. A member withheld stands for nothing in its group's bodies.
    pub fn member_value(&self, name: &Free) -> Option<Term> {
        self.frames.iter().rev().find_map(|frame| {
            let index = frame.members.iter().position(|member| member == name)?;
            frame.values.get(index).cloned().flatten()
        })
    }

    /// Whether `term` names a member of a group whose body is being checked. Such a term may hold a call, which is recorded where it is typed and graded against the member whose body states it, so no judgment about it is remembered: [`Certifier::infer_hit`](super::Certifier::infer_hit).
    pub fn names_member(&self, term: &Term) -> bool {
        term.has_local_free()
            && self.frames.iter().any(|frame| {
                frame.caller.is_some()
                    && frame
                        .members
                        .iter()
                        .any(|member| term.mentions_free(member))
            })
    }

    /// A memo hit on a typing that closed a group that does not descend: count the group again, as the typing it stands for did.
    pub fn recall_partial(&mut self) {
        self.partial += 1;
    }
}

impl Certifier<'_> {
    /// Open `group` for recording, its members assumed under `members`, each standing for nothing until [`Certifier::read_known`] reads it by value.
    pub(super) fn open_group(&mut self, group: &RecGroup, members: &[Free]) {
        let GroupParts {
            shapes,
            held,
            stored,
        } = group_parts(self, group);
        self.calls.frames.push(Frame {
            members: members.to_vec(),
            parts: shapes,
            held,
            stored,
            caller: None,
            path: Vec::new(),
            calls: Vec::new(),
            values: vec![None; members.len()],
        });
    }

    /// Read the innermost group's members by value in its bodies, each to what `values` holds for it: the members known to terminate to their selections, and the others to nothing ([`Calls::member_value`]).
    ///
    /// What the scope's tables hold of a term naming a member was read while it stood for nothing, so reading it by value discards them, as a local re-typed does; [`Certifier::close_group`] discards them again where the reading ends.
    pub(super) fn read_known(&mut self, values: Vec<Option<Term>>) {
        let Some(frame) = self.calls.frames.last_mut() else {
            return;
        };
        if values.iter().any(Option::is_some) {
            self.memos.begin_equations();
        }
        frame.values = values;
    }

    /// Begin checking member `index`'s body: its leading lambdas bind its parameters, and the calls inside are its own.
    pub(super) fn begin_member(&mut self, index: usize) {
        if let Some(frame) = self.calls.frames.last_mut() {
            frame.caller = Some((base_part(&frame.parts, index), Vec::new()));
            frame.path = Vec::new();
        }
        self.calls.parameters = true;
    }

    /// Begin checking field `slot` of the record a member's leading lambdas answer, or of a record held at the field being checked: where a part lies there, the calls the field's lambda makes are that part's, graded against the member's parameters and the lambda's after them, which the lambda binds as the member's leading lambdas bind theirs. What it replaces, for [`Certifier::leave_field`] to put back.
    pub(super) fn enter_field(&mut self, slot: usize) -> Option<Entered> {
        let frame = self.calls.frames.last_mut()?;
        let (current, params) = frame.caller.clone()?;
        let member = frame.parts[current].member;
        let mut path = frame.path.clone();
        path.push(slot);
        let saved = Entered {
            caller: frame.caller.clone(),
            path: mem::replace(&mut frame.path, path.clone()),
        };
        match frame
            .parts
            .iter()
            .position(|part| part.member == member && part.path == path)
        {
            Some(part) => {
                let base = frame.parts[base_part(&frame.parts, member)].arity;
                frame.caller = Some((part, params[..base.min(params.len())].to_vec()));
                self.calls.parameters = true;
            }
            None if frame
                .parts
                .iter()
                .any(|part| part.member == member && part.path.starts_with(&path)) =>
            {
                self.calls.parameters = true;
            }
            None => {
                frame.caller = saved.caller;
                frame.path = saved.path;
                return None;
            }
        }
        Some(saved)
    }

    /// End checking the field [`Certifier::enter_field`] began, putting back what it replaced.
    pub(super) fn leave_field(&mut self, saved: Option<Entered>) {
        if let (Some(saved), Some(frame)) = (saved, self.calls.frames.last_mut()) {
            frame.caller = saved.caller;
            frame.path = saved.path;
        }
    }

    /// One more parameter of the member whose body is being checked.
    pub(super) fn bind_parameter(&mut self, binder: &Free) {
        if let Some(Frame {
            caller: Some((_, params)),
            ..
        }) = self.calls.frames.last_mut()
        {
            params.push(*binder);
        }
    }

    /// Close the innermost group to its verdict ([`Certifier::group_verdict`]), and remember for the rest of the walk what it rests on — what the group's recorded calls close to; `known`, whether the turns found every member known to terminate; and `enclosing`, whether each member's signature or body enclosed a group of its own that does not descend.
    pub(super) fn close_group(
        &mut self,
        group: &RecGroup,
        enclosing: Vec<bool>,
        known: bool,
    ) -> Totality {
        let Some(frame) = self.calls.frames.last_mut() else {
            return Totality::Unfounded;
        };
        frame.caller = None;
        let read_by_value = mem::take(&mut frame.values).iter().any(Option::is_some);
        let typed = decide(mem::take(&mut frame.calls));
        // Past its bodies a member stands for nothing again until the tail binds it, so what the scope's tables read through its value goes.
        if read_by_value {
            self.memos.begin_equations();
        }
        let group = Keyed::new(group.clone());
        self.calls.verdicts.insert(group.clone(), typed);
        match known {
            true => self.calls.withheld.remove(&group),
            false => self.calls.withheld.insert(group.clone()),
        };
        let totality = self.calls.verdict(&group, typed);
        self.calls.members_enclosing.insert(group, enclosing);
        // Not while a reader reads: its judgments are no item's check, deciding a position's erased half among them, and a group it types is not one the position's term holds.
        if totality != Totality::Total && !self.positions.suppressed() {
            self.calls.partial += 1;
        }

        totality
    }

    /// Record the call a path rooted at `head` makes, its `steps` read as [`part_calls`] reads them, when `head` is a member of a group whose body is being checked: each part the path reaches, with the arguments it hands that part.
    ///
    /// Not while a reader reads: its judgments are no item's check, deciding a position's erased half among them, which may read a member — `T(n)`, a sibling computing the type — without that being a call any body makes. Nor while a term no body states is typed ([`Certifier::unrecorded`]).
    pub(super) fn record_call(&mut self, head: &Free, steps: &[Segment]) -> Result<(), Error> {
        if self.calls.frames.is_empty() || self.positions.suppressed() || self.calls.unrecorded > 0
        {
            return Ok(());
        }
        let Some((frame, callee)) =
            self.calls
                .frames
                .iter()
                .enumerate()
                .rev()
                .find_map(|(frame, open)| {
                    let callee = open.members.iter().position(|member| member == head)?;
                    Some((frame, callee))
                })
        else {
            return Ok(());
        };
        let Some((caller, params)) = self.calls.frames[frame].caller.clone() else {
            return Ok(());
        };
        let rows = self.calls.frames[frame].parts[caller].arity;
        for (callee, arguments) in part_calls(&self.calls.frames[frame].parts, callee, steps) {
            let arity = self.calls.frames[frame].parts[callee].arity;
            // A call is graded on what it passes, and a `let`-bound local passes what it stands for; a variable an arm's index inversion solved passes itself, since the size order reads nothing an inversion concluded, as the elaborator's discovery walk grades it.
            let arguments = arguments
                .iter()
                .map(|argument| self.graded(argument))
                .collect::<Vec<_>>();

            // Taken out for the grading and put back: the grader reads the context while reducing through this certifier, and nothing it reduces opens an arm.
            let context = mem::take(&mut self.calls.context);
            let call = grade(self, &context, caller, &params, callee, arity, &arguments);
            self.calls.context = context;
            let call = call?;
            // Graded against the parameters the caller part had bound where the call stands, and read over every parameter of the part: a call typed in the type of one of the part's own binders stands before the binders after it, which it hands nothing it is graded against, and the shared walk grades it against all of them, so the two checkers close one set of calls and the closure composes it with the part's other calls.
            self.calls.frames[frame].calls.push(Call {
                matrix: call.matrix.over(rows),
                ..call
            });
        }
        Ok(())
    }

    /// What a call of `callee` along `steps`, typed in a body being checked, hands each argument the steps apply, in order, for every member whose body holds it: what the parts the call runs apply of the argument as their summaries state, graded against that member's parameters ([`Certifier::handed_for`]). `None` at every position outside a body, and at a position where any of those members is handed nothing, so a slot speaks for every one of them or for none.
    ///
    /// `within` is the call's first list of arguments with what the definition the application is handed to applies of it, for each member, where it is handed to one ([`Calls::hand`]).
    pub(super) fn handed_to(
        &mut self,
        callee: &Global,
        steps: &[Segment],
        within: Option<(&[Term], &Handed)>,
    ) -> Result<Vec<Option<Handed>>, Error> {
        let count = steps.iter().flat_map(Segment::arguments).count();
        let callers = self
            .calls
            .frames
            .iter()
            .enumerate()
            .filter_map(|(frame, open)| Some((frame, open.caller.clone()?.1)))
            .collect::<Vec<_>>();
        if callers.is_empty() || self.positions.suppressed() {
            return Ok(vec![None; count]);
        }
        // Asked first and of the record alone, since grading what a call hands reads each argument whole, and most calls are of a definition that summarizes nothing.
        let summarized = self
            .globals
            .applications(callee)
            .is_some_and(|applications| !applications.states_nothing());
        if !summarized {
            return Ok(vec![None; count]);
        }
        // Graded on what each argument passes, as a call is ([`Certifier::record_call`]).
        let steps = steps
            .iter()
            .map(|step| match step {
                Segment::Arguments(arguments) => Segment::Arguments(
                    arguments
                        .iter()
                        .map(|argument| self.graded(argument))
                        .collect(),
                ),
                Segment::Field(slot) => Segment::Field(*slot),
            })
            .collect::<Vec<_>>();
        let within = within.map(|(given, handed)| {
            let given = given
                .iter()
                .map(|argument| self.graded(argument))
                .collect::<Vec<_>>();
            (given, handed)
        });
        let context = mem::take(&mut self.calls.context);
        let mut by_position = vec![Some(Handed::new()); count];
        let mut graded = Ok(());
        for (frame, params) in &callers {
            let stated = within.as_ref().and_then(|(given, handed)| {
                let (_, applied) = handed.iter().find(|(graded, _)| graded == frame)?;
                Some((given.as_slice(), applied))
            });
            match self.handed_for(&context, params, callee, &steps, stated) {
                Ok(positions) => {
                    for (slot, applied) in by_position.iter_mut().zip(positions) {
                        match (slot.as_mut(), applied) {
                            (Some(held), Some(applied)) => held.push((*frame, applied)),
                            _ => *slot = None,
                        }
                    }
                }
                Err(error) => {
                    graded = Err(error);
                    break;
                }
            }
        }
        self.calls.context = context;
        graded.map(|()| by_position)
    }

    /// What a call of `callee` along `steps` hands each argument for the one member whose parameters are `params`.
    ///
    /// **What the call answers escapes, unless something states which of its parts are called.** `stated` is the call's first list of arguments with what the definition the application is handed to applies of it for this member. Where that states the parts the application reaches ([`handed_within`]), each of those arguments is handed the leading lambdas' own applications beside those parts' ([`Applied::by_both`]), and a later list's nothing. Anywhere else the call is read with its answer escaping, any part of it called at anything ([`Answer::Escapes`]), as the elaborator's walk reads an application nothing speaks of: where the application is handed to nothing, and where what it is handed to says nothing of its parts, as one that applies the answer itself does.
    fn handed_for(
        &mut self,
        context: &SizeContext,
        params: &[Free],
        callee: &Global,
        steps: &[Segment],
        stated: Option<(&[Term], &Applied)>,
    ) -> Result<Vec<Option<Applied>>, Error> {
        if let Some((given, applied)) = stated
            && let Some(through) = handed_within(self, context, params, callee, given, applied)?
        {
            let own = handed(self, context, params, callee, steps, Answer::Held)?;
            let through = through.into_iter().map(Some).chain(iter::repeat(None));

            return Ok(own
                .into_iter()
                .zip(through)
                .map(|(own, through)| Applied::by_both(own, through?))
                .collect());
        }

        handed(self, context, params, callee, steps, Answer::Escapes)
    }

    /// Within the current bracket, each of `binders`, a lambda's handed where its callee applies it as `handed` grades, stands to the parameters of each member whose body holds it as [`binder_bounds`] reads them, one standing naming them all.
    pub(super) fn assume_handed(&mut self, binders: &[Free], handed: &Handed) {
        if !self.recording() {
            return;
        }
        let mut bounds: Vec<(Free, Standing)> = Vec::new();
        for (frame, applied) in handed {
            let Some((_, params)) = self
                .calls
                .frames
                .get(*frame)
                .and_then(|open| open.caller.clone())
            else {
                continue;
            };
            for (binder, standing) in binder_bounds(&applied.itself, &params, binders) {
                match bounds.iter_mut().find(|(seen, _)| *seen == binder) {
                    Some((_, merged)) => merged.extend(standing),
                    None => bounds.push((binder, standing)),
                }
            }
        }
        if bounds.is_empty() {
            return;
        }
        self.calls.context.assume(bounds);
        // A typing remembered outside the lambda does not answer inside it, where its binders stand below what the caller was handed.
        self.memos.begin_sizes();
    }

    /// Record the calls a `member` local makes where its callee applies it as `handed` grades, named bare where `given` is `None` and applied to its own arguments `given` otherwise: the calls of its parts each application reaches ([`handed_member`]), graded against the caller of the member's own group as a call of it is ([`Certifier::record_call`]).
    pub(super) fn record_handed(
        &mut self,
        member: &Free,
        given: Option<&[Term]>,
        handed: &Handed,
    ) -> Result<(), Error> {
        let steps = given
            .map(|given| vec![Segment::Arguments(given.to_vec())])
            .unwrap_or_default();
        let callee = self
            .calls
            .frames
            .iter()
            .enumerate()
            .rev()
            .find_map(|(frame, open)| {
                let callee = open
                    .members
                    .iter()
                    .position(|candidate| candidate == member)?;
                Some((frame, callee))
            });
        let Some((frame, callee)) =
            callee.filter(|_| !self.positions.suppressed() && self.calls.unrecorded == 0)
        else {
            return self.record_call(member, &steps);
        };
        let Some((caller, params)) = self.calls.frames[frame].caller.clone() else {
            return self.record_call(member, &steps);
        };
        let Some((_, applied)) = handed.iter().find(|(graded, _)| *graded == frame) else {
            return self.record_call(member, &steps);
        };
        let base = base_part(&self.calls.frames[frame].parts, callee);
        let arity = self.calls.frames[frame].parts[base].arity;
        let rows = self.calls.frames[frame].parts[caller].arity;
        let graded = match given {
            None => None,
            Some(given) if given.len() == arity => {
                // Graded on what each argument passes, as a call is.
                let arguments = given
                    .iter()
                    .map(|argument| self.graded(argument))
                    .collect::<Vec<_>>();
                let context = mem::take(&mut self.calls.context);
                let call = grade(self, &context, caller, &params, base, arity, &arguments);
                self.calls.context = context;
                Some(call?.matrix.over(rows))
            }
            Some(_) => return self.record_call(member, &steps),
        };
        let open = &mut self.calls.frames[frame];
        let calls = handed_member(&open.parts, callee, rows, graded.as_ref(), applied);
        open.calls
            .extend(calls.into_iter().map(|(part, matrix)| Call {
                caller,
                callee: part,
                matrix,
            }));
        Ok(())
    }

    /// Record the calls the field at `place` among the innermost group's that store a member makes ([`stored_calls`]), once `field` is checked, what it applies the member to graded as a call's arguments are ([`Certifier::record_call`]).
    ///
    /// Asked by the field's check whatever its typing recorded, so no field that stores a member goes unrecorded: its typing leaves out its path's own call only where it takes the mark ([`Calls::take_stored`]), and records it beside these where it does not, a call of each of the member's parts claiming nothing.
    pub(super) fn record_stored(&mut self, place: usize, field: &Term) -> Result<(), Error> {
        if self.positions.suppressed() || self.calls.unrecorded > 0 {
            return Ok(());
        }
        let frame = self.calls.frames.len() - 1;
        let stored = self.calls.frames[frame].stored[place].clone();
        let Some((caller, params)) = self.calls.frames[frame].caller.clone() else {
            return Ok(());
        };
        let (_, steps) = call_path(field);
        // Graded on what each argument passes, as a call is.
        let arguments = steps
            .iter()
            .flat_map(Segment::arguments)
            .map(|argument| self.graded(argument))
            .collect::<Vec<_>>();
        let columns = stored.given.len();
        let rows = self.calls.frames[frame].parts[caller].arity;
        let context = mem::take(&mut self.calls.context);
        let call = grade(
            self,
            &context,
            caller,
            &params,
            stored.named,
            columns,
            &arguments,
        );
        self.calls.context = context;
        let given = call?.matrix.over(rows);
        let open = &mut self.calls.frames[frame];
        let calls = stored_calls(&open.parts, &stored, &given);
        open.calls.extend(calls);
        Ok(())
    }

    /// Whether some group's body is being checked, so that what an arm establishes may grade a call — and is worth reading.
    ///
    /// Outside every body there is no call to grade, and reading an arm's value or a comparison as a size forces it, and typing a lambda applied on the spot through its binders passes the memo by — which an ordinary match elsewhere in a program should not pay for. That includes the tail a group scopes over, typed while its frame is still open: a recursive `let` opens one over the whole rest of a program, whose own dispatch would otherwise have every arm read as a size.
    pub(super) fn recording(&self) -> bool {
        self.calls.frames.iter().any(|frame| frame.caller.is_some())
    }

    /// Run `judge` recording no call: what it types is a term no body of a group states, an arm's index solution, which the size order reads nothing of, as the shared walk reads the arm as written and its solved variable as a binder. The members it names still keep its typing out of the memo ([`Calls::names_member`]), so a body's own typing of the same term records its calls.
    pub(super) fn unrecorded<T>(&mut self, judge: impl FnOnce(&mut Self) -> T) -> T {
        self.calls.unrecorded += 1;
        let judged = judge(self);
        self.calls.unrecorded -= 1;
        judged
    }

    /// Type an arm at `value` of a match on `scrutinee`, read as a graded call reads it, by `judge`: recording no call where the arm is one no reduction takes where it stands ([`ruled_out`]), as the shared walk leaves it unwalked. The scrutinee is read as the size context holds it, so a lambda's binder applied on the spot stands for its argument there as it does for the walk, where typing reads the binder as a binder.
    pub(super) fn arm_typed<T>(
        &mut self,
        scrutinee: &Term,
        value: &Term,
        judge: impl FnOnce(&mut Self) -> T,
    ) -> T {
        match self.recording() && ruled_out(&*self, &self.calls.context, scrutinee, value) {
            true => self.unrecorded(judge),
            false => judge(self),
        }
    }

    /// Enter what one arm establishes into the size context, within the current bracket — which `Certifier::scoped` retracts it with.
    ///
    /// The context is taken out for the entry and put back: reading `value` as a shape reduces through this certifier, which must not see the context mid-change.
    fn enter_size(
        &mut self,
        refine: Option<(Free, &Term)>,
        nonzero: Option<Free>,
        payloads: Vec<Free>,
    ) -> Result<(), Error> {
        if !self.recording() {
            return Ok(());
        }
        let mut context = mem::take(&mut self.calls.context);
        let entered = context.enter(self, refine, nonzero, payloads);
        self.calls.context = context;
        // A group typed inside a term closes under what the arms around it established, so a typing remembered outside this one does not answer inside it. Most arms assume an equation beside what they establish, which clears as much; the default arm of a `switch` assumes none.
        self.memos.begin_sizes();
        entered
    }

    /// Within the current bracket, `binder` stands for `value`.
    pub(super) fn refine_size(&mut self, binder: &Free, value: &Term) -> Result<(), Error> {
        self.enter_size(Some((*binder, value)), None, Vec::new())
    }

    /// Within the current bracket, `binder`, a lambda's applied on the spot, stands for `argument`, as a graded call reads it and as a nominal match reads its scrutinee ([`SizeContext::stand`]).
    pub(super) fn stand_for(&mut self, binder: &Free, argument: &Term) -> Result<(), Error> {
        if !self.recording() {
            return Ok(());
        }
        let mut context = mem::take(&mut self.calls.context);
        let entered = context.stand(self, *binder, argument);
        self.calls.context = context;
        self.memos.begin_sizes();
        entered
    }

    /// What an arm that scrutinizes `scrutinee` at `value`, opening `binders`, establishes, within its bracket: the scrutinee, where it is a binder, stands for `value`, the arm's own spelling of the case, and where it is an expression, each of `binders` stands below the expression's value ([`SizeContext::enter_below`]).
    ///
    /// Nothing the arm's index inversion solved enters the size order, for the reason [`refined_by_arm`] states; what it solves still specializes the arm for typing, which `bind_solutions` binds.
    pub(super) fn assume_arm(
        &mut self,
        scrutinee: &Term,
        value: &Term,
        binders: &[Free],
    ) -> Result<(), Error> {
        if !self.recording() {
            return Ok(());
        }
        match refined_by_arm(scrutinee) {
            Some(binder) => self.refine_size(&binder, value),
            None if binders.is_empty() => Ok(()),
            None => self.below_size(scrutinee, binders),
        }
    }

    /// Within the current bracket, each of `binders` stands below the value the expression `scrutinee` reads at, as [`Certifier::enter_size`] enters a refinement.
    fn below_size(&mut self, scrutinee: &Term, binders: &[Free]) -> Result<(), Error> {
        let mut context = mem::take(&mut self.calls.context);
        let entered = context.enter_below(self, scrutinee, binders);
        self.calls.context = context;
        self.memos.begin_sizes();
        entered
    }

    /// What a boolean arm taken at `value` establishes about the comparison `scrutinee` makes, within its bracket: the binder it rules zero out for. The comparison is handed as a graded call reads it, as [`Certifier::assume_arm`]'s scrutinee is: a binder an index inversion solved stands as written, so zero is ruled out of the binder a call names, and nothing an inversion concluded enters the size order.
    ///
    /// Read before the arm assumes its case equation, and it must be: that equation makes `scrutinee` reduce to `value` itself, and a comparison read through it is a literal with nothing left to compare.
    pub(super) fn assume_guard(&mut self, scrutinee: &Term, value: &Term) -> Result<(), Error> {
        if !self.recording() {
            return Ok(());
        }
        if let Subterm::Intrinsic(Intrinsic::Bool(taken)) = &**value
            && let Some(atom) = nonzero_by(self, scrutinee, *taken)?
        {
            self.assume_nonzero(atom)?;
        }
        Ok(())
    }

    /// Within the current bracket, `binder` is not zero.
    pub(super) fn assume_nonzero(&mut self, binder: Free) -> Result<(), Error> {
        self.enter_size(None, Some(binder), Vec::new())
    }

    /// Within the current bracket, `binders` are a constructor's payloads.
    pub(super) fn assume_payloads(&mut self, binders: &[Free]) -> Result<(), Error> {
        self.enter_size(None, None, binders.to_vec())
    }

    /// File what the walk decided of `group` as it is stated, over every assignment of the sorts its declaration leaves: the verdict and the members' enclosures the obligations read under the group's own spelling, each assignment's being filed under the group at that assignment.
    pub(super) fn file_group(
        &mut self,
        group: &RecGroup,
        totality: Totality,
        enclosing: Vec<bool>,
    ) {
        let group = Keyed::new(group.clone());
        self.calls.verdicts.insert(group.clone(), totality);
        self.calls.members_enclosing.insert(group, enclosing);
    }

    /// The verdict of `group`, when this walk checked it.
    ///
    /// **The worse of two answers.** A group's calls are found twice: by typing, whose recorded calls are closed once every body is checked, and by the turns, off the walk both checkers share, which withhold a member whose calls do not descend. The group is total only where the typed calls close to a descent and no member was withheld, so a call either discovery misses is one the other still grades.
    pub(crate) fn group_verdict(&self, group: &RecGroup) -> Option<Totality> {
        let group = Keyed::new(group.clone());
        let typed = self.calls.verdicts.get(&group).copied()?;

        Some(self.calls.verdict(&group, typed))
    }

    /// Whether member `index` of `group` enclosed a group of its own that does not descend — true for a group this walk never checked, which is the refusing direction.
    pub(crate) fn member_encloses_partial(&self, group: &RecGroup, index: usize) -> bool {
        self.calls
            .members_enclosing
            .get(&Keyed::new(group.clone()))
            .and_then(|enclosing| enclosing.get(index).copied())
            .unwrap_or(true)
    }

    /// Whether the definition `name`'s check enclosed a group that does not descend.
    pub(crate) fn definition_encloses_partial(&self, name: &Global) -> bool {
        self.calls.definitions_enclosing.contains(name)
    }

    /// How many groups that do not descend this walk has typed so far — compared before and after a check to learn whether it enclosed one.
    pub(crate) fn partial_groups(&self) -> usize {
        self.calls.partial
    }

    /// The definition `name`'s check enclosed a group that does not descend.
    pub(crate) fn note_enclosing_partial(&mut self, name: &Global) {
        self.calls.definitions_enclosing.insert(*name);
    }
}
