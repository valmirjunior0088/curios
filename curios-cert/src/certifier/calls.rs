//! The recursive calls one walk typed — the call sites a group's descent is decided from.
//!
//! This is the certifier's *output*, collected during the typing walk because that is the only place the answer is available. A group's members are assumed under fresh locals while its bodies are checked (`check_group`), so a recursive call, as the certifier types it, is an application whose spine head is one of those locals, and every such application the walk types is a call it records. What the walk types is every position it accepts, which is what makes the set fail closed where a separate traversal fails open: a position that traversal never visits contributes no edge, and a group with no edges is accepted. A field that stores a member is the one path whose calls its check records rather than its typing, whatever the typing recorded ([`Certifier::record_stored`]), so it fails closed as the rest does.
//!
//! **Graded when recorded.** A call is graded by the shared [`grade`] once its arguments are typed, against every parameter of the caller's part as the member's leading lambdas bind them — one typed in a binder's type, before the binders after it, hands those nothing it is graded against, so the shared walk's grading of the call is its own — under a [`SizeContext`] the arms enclosing the call built: each arm's own case, where it scrutinizes a binder, its binders below the parameters the value it scrutinizes is at most, where it scrutinizes an expression, and nothing its index inversion solved ([`Certifier::assume_arm`]), whose solutions are typed recording no call ([`Certifier::unrecorded`]) — its payload binders, the scrutinee a boolean arm took with its case, and the nonzero fact a switch's default arm establishes. A binder of a lambda applied on the spot is no part of it: a graded call reads the binder as its argument ([`Certifier::graded`]). The context lives in the certifier's scope brackets: `Certifier::scoped` marks it and retracts it with the binders, so an arm's knowledge leaves with the arm on every path.
//!
//! **A proof has a size only by name**, and which call keeps one is the shared [`Measures`]', told each name as typing opens it: read when a call is graded, a name's type may be one an arm's inversion solved.
//!
//! **And only at the instance it is of**, which is asked here and nowhere in the shared walk ([`Certifier::sized_at`]). An arm's equations may make a proof of `Deep(n)` read as one of `Deep(n + 1)`, and what is taken out of it there is no smaller than it. So where a match takes a proof apart and where a call hands one on, the instance its size is kept at is compared with the one it is taken at. The comparison can only take a size away.
//!
//! **Closed per group.** When `check_group` has checked every body, the group's calls close to an answer through the shared [`decide`], beside the one the shared walk gave before any was checked: a group that walk shows to end and whose typed calls do not close to a descent is refused (`Certifier::close_group`). So a group whose members unfold past its check is one both show to end.

#[cfg(test)]
mod tests;

use {
    super::{Arm, Certifier, Error, convert, one_instance},
    curios_analysis::{
        Answer, Applied, Call, FieldPlace, GroupParts, Measures, PartShape, Segment, SizeContext,
        Stored, base_part, binder_bounds, call_path, decide, grade, group_parts, handed,
        handed_member, handed_within, part_calls, refined_by_arm, relevance, ruled_out,
        stored_calls,
    },
    curios_core::{
        Build, Carrier, Free, Global, Intrinsic, Names, Nat, RecGroup, Reducer, Subterm, Term,
    },
    curios_num::Natural,
    std::{collections::BTreeSet, iter, mem},
};

#[derive(Default)]
pub struct Calls {
    /// What the arms enclosing the position being typed have established.
    context: SizeContext,
    /// The recursion whose bodies are being checked. One at a time, since only a declaration recurses.
    frame: Option<Frame>,
    /// Whether the next judgment types the head of an application spine, which is part of the call the spine makes rather than a call of its own.
    spine_head: bool,
    /// Whether the lambdas the next check opens are a member body's leading lambdas, whose binders are the member's parameters.
    parameters: bool,
    /// What the lambda or the record literal the next check opens is handed where its callee applies it ([`handed`]): taken by that check alone, as `parameters` is.
    assumed: Option<Applied>,
    /// The path rooted at a member local the next typing of that term is handed where its callee applies it — the member bare, applied to its own arguments, or a field projected after them — with what the callee hands it ([`handed`]): calls graded through each in place of ones claiming nothing. Keyed by the term, as `within` is, so no other typing takes it: a call of the same member among the path's own arguments is another term.
    handed: Option<(Term, Applied)>,
    /// The application of a definition to its leading lambdas' arguments the next typing of that term is handed where its callee applies it ([`handed`]): what its own arguments are handed in turn ([`handed_within`]). Keyed by the term, so no other application's typing takes it.
    within: Option<(Term, Applied)>,
    /// What the record literal the next judgment types is handed, which its rule hands each field by its slot. Taken by that judgment alone, as `record` is.
    literal: Option<Applied>,
    /// The steps after the application whose head the next judgment types, nearest first — the argument lists of a curried spine, and the fields a path projects between them — which its head reads whole, as the elaborator's walk does. Taken by that judgment alone, as `spine_head` is.
    later: Vec<Segment>,
    /// What a spine's head handed the argument lists after its own, nearest first, left for the application around it to take its share of once its head is typed.
    rest_handed: Vec<Option<Applied>>,
    /// Whether the record literal the next judgment types is what a member's leading lambdas answer, or a record held at a field of one, so its fields are checked as the parts they are ([`Certifier::enter_field`]). Taken by that judgment alone, as `parameters` is.
    record: bool,
    /// How many judgments under way type a term no body states, whose calls are none a group makes ([`Certifier::unrecorded`]).
    unrecorded: usize,
    /// Whether a reader reads ([`Certifier::read`]), whose judgments are no item's check and make no call.
    reading: bool,
    /// The definition applied at a field of the record a part answers that the next typing of that term types, which answers it held ([`GroupParts`]). Keyed by the term, so no other application's typing takes it.
    held: Option<Term>,
    /// The field that stores a member whose typing is about to run, which records no call of its own path: its check records the calls it makes ([`Certifier::record_stored`]). Keyed by the term, so no other path's typing takes it, and a typing that takes no mark records the path as it records any other, beside them.
    stored: Option<Term>,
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
    /// The same locals, as a term is asked whether it names any.
    names: Names,
    /// The group's parts ([`PartShape`]): each member's leading lambdas and each field lambda of the record under them, with the arity a call to it is graded over.
    parts: Vec<PartShape>,
    /// The fields of its members' records that hold a definition ([`GroupParts`]).
    held: Vec<FieldPlace>,
    /// The fields of its members' records that store a member ([`GroupParts`]).
    stored: Vec<Stored>,
    /// What a call keeps a size of ([`Measures`]), told each name as typing opens it.
    measures: Measures,
    /// The part whose body is being checked, and the parameters its lambdas have bound so far. `None` before the bodies and after them: a member named in a signature is not a call from a body.
    caller: Option<(usize, Vec<Free>)>,
    /// Where in the record its member's leading lambdas answer the check stands: empty but while a field of it is checked.
    path: Vec<usize>,
    calls: Vec<Call>,
    /// The first proof its bodies take at another instance than the one its size is kept at, as [`Error::SizeMoved`] tells it, where they take one.
    moved: Option<Error>,
    /// What reduction unfolds each member's local to while the bodies of a group that descends are checked, its name ([`Calls::member_value`]). Empty for any other group, whose members stand for nothing.
    values: Vec<Term>,
}

/// Where the recorder stood when a scope bracket opened, for [`Calls::retract`] to return to.
pub struct CallsMark {
    context: usize,
    /// Whether a recursion's bodies were being checked.
    open: bool,
}

/// What the recorder held when a walk that may be refused began, for [`Calls::take_back`] to return to.
pub struct Recorded {
    /// How many calls the open frame held and how many parameters its caller had bound, where one was open.
    frame: Option<(usize, usize)>,
    spine_head: bool,
    parameters: bool,
}

impl Calls {
    /// Record no call while `reading`, handing back whether a reader was reading already.
    pub fn hold_for_reading(&mut self, reading: bool) -> bool {
        mem::replace(&mut self.reading, reading)
    }

    pub fn mark(&self) -> CallsMark {
        CallsMark {
            context: self.context.depth(),
            open: self.frame.is_some(),
        }
    }

    /// Close whatever the bracket `mark` opened: the arm knowledge entered and the group opened within it.
    pub fn retract(&mut self, mark: CallsMark) {
        self.context.exit_to(mark.context);
        if !mark.open {
            self.frame = None;
        }
    }

    /// What the recorder holds now, for a walk that may be taken back.
    pub fn recorded(&self) -> Recorded {
        Recorded {
            frame: self.frame.as_ref().map(|frame| {
                let bound = frame.caller.as_ref().map_or(0, |(_, bound)| bound.len());
                (frame.calls.len(), bound)
            }),
            spine_head: self.spine_head,
            parameters: self.parameters,
        }
    }

    /// Take back what a walk recorded since `recorded`: the calls it added to the frame that stood open, the parameters it bound, and the two flags, which a refusal leaves as the judgment it interrupted had set them. Asked once the walk's bracket has closed a frame the walk opened ([`Calls::retract`]), so a frame left is the one `recorded` counted.
    pub fn take_back(&mut self, recorded: Recorded) {
        if let Some((frame, (calls, bound))) = self.frame.as_mut().zip(recorded.frame) {
            frame.calls.truncate(calls);
            if let Some((_, parameters)) = &mut frame.caller {
                parameters.truncate(bound);
            }
        }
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
        self.frame.as_ref().is_some_and(|frame| {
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
    pub fn take_rest_handed(&mut self) -> Vec<Option<Applied>> {
        mem::take(&mut self.rest_handed)
    }

    /// Leave the application around the one just typed what its spine's head handed the lists after this one.
    pub fn leave_rest_handed(&mut self, rest: Vec<Option<Applied>>) {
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
    pub fn take_assumed(&mut self) -> Option<Applied> {
        self.assumed.take()
    }

    /// The calls the typing of `term`, a path rooted at a member, makes where its callee applies it, clearing them: `None` for any other term.
    pub fn take_handed(&mut self, term: &Term) -> Option<Applied> {
        match &self.handed {
            Some((path, _)) if path == term => self.handed.take().map(|(_, handed)| handed),
            _ => None,
        }
    }

    /// The applications the typing of the application `term` about to run is handed where its callee applies it, clearing them: `None` for any other term.
    pub fn take_within(&mut self, term: &Term) -> Option<Applied> {
        match &self.within {
            Some((application, _)) if application == term => {
                self.within.take().map(|(_, handed)| handed)
            }
            _ => None,
        }
    }

    /// Hand the argument whose check is about to run what its callee applies it with, `handed`: a lambda takes it as its binders' bounds, a record literal hands each field its own, a member local, bare or applied to its own arguments, takes it as the calls it makes, and a definition applied to one list of arguments hands them what its parts apply of them.
    pub fn hand(&mut self, argument: &Term, handed: Applied) {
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
                        self.handed = var
                            .as_free()
                            .map(|_| (argument.clone(), handed.under(&path)));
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
        let frame = self.frame.as_ref()?;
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
        self.frame.as_ref().is_some_and(|frame| {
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
    pub fn set_literal(&mut self, handed: Applied) {
        self.literal = Some(handed);
    }

    /// What the record literal about to be typed is handed, clearing it for the judgments after it.
    pub fn take_literal(&mut self) -> Option<Applied> {
        self.literal.take()
    }

    /// What the local `name` unfolds to in reduction: where it names a member of a group that descends, whose bodies are being checked, its declaration's name ([`Certifier::read_members`]), and nothing otherwise.
    pub fn member_value(&self, name: &Free) -> Option<Term> {
        let frame = self.frame.as_ref()?;
        let index = frame.members.iter().position(|member| member == name)?;

        frame.values.get(index).cloned()
    }

    /// Add `calls` to those the group being checked makes.
    fn record(&mut self, calls: impl IntoIterator<Item = Call>) {
        self.frame
            .as_mut()
            .expect("a call is recorded of the group open")
            .calls
            .extend(calls);
    }

    /// Whether `term` names a member of a group whose body is being checked. Such a term may hold a call, which is recorded where it is typed and graded against the member whose body states it, so no judgment about it is remembered: [`Certifier::infer_hit`](super::Certifier::infer_hit).
    pub fn names_member(&self, term: &Term) -> bool {
        term.has_local_free()
            && self
                .frame
                .as_ref()
                .is_some_and(|frame| frame.caller.is_some() && term.mentions_any(&frame.names))
    }
}

impl Certifier<'_> {
    /// The group being checked, of a judgment only its bodies reach.
    fn frame(&self) -> &Frame {
        self.calls.frame.as_ref().expect("a group is open")
    }

    /// Run `read` over what the group being checked keeps a size of, taken out while `read` reduces through this certifier and put back.
    fn measuring<T>(
        &mut self,
        read: impl FnOnce(&mut Self, &mut Measures) -> Result<T, Error>,
    ) -> Result<T, Error> {
        let mut measures = mem::take(self.measures());
        let read = read(self, &mut measures);
        *self.measures() = measures;

        read
    }

    /// What the group being checked keeps a size of.
    fn measures(&mut self) -> &mut Measures {
        &mut self.calls.frame.as_mut().expect("a group is open").measures
    }

    /// Whether the proof `term`, as it is written, has a size where typing takes it at `taken`, a family applied: one is kept of it, at that instance.
    ///
    /// **Asked under the equations `term` was typed under**, so of a match before an arm is entered: an arm's own equations may change what a type reads as, and typing took the proof without them.
    fn sized_at(&mut self, term: &Term, taken: &Term) -> Result<bool, Error> {
        if !self.applied_as_kept(term)? {
            return Ok(false);
        }
        let Some(kept) = self.frame().measures.proves(term) else {
            return Ok(false);
        };
        let one = one_instance(self, &kept, taken)?;
        if !one {
            self.move_size(term.clone(), kept, taken.clone());
        }

        Ok(one)
    }

    /// Whether the function `term` applies is typed, where it is applied, as its size is kept: true of a term that applies none.
    ///
    /// **Its domains are part of what its size is of.** `(Never) -> Loop(n)` holds a proof of nothing, and is one proposition with `({}) -> Loop(n)`, at which it is applied: what that application answers is below no proof the function came out of. So the type is forced as the application's typing forces it, and compared whole, its answer the instance [`Certifier::sized_at`] compares again by its parts.
    fn applied_as_kept(&mut self, term: &Term) -> Result<bool, Error> {
        let Some((function, kept)) = self.frame().measures.applies(term) else {
            return Ok(true);
        };
        let type_ = self
            .local_type(&function)
            .cloned()
            .ok_or(Error::Unbound(function))?;
        let typed = self.reduce_forced(type_)?;
        let one = convert(self, &Term::type_ground(), &kept, &typed)?;
        if !one {
            self.move_size(Term::free_var(&function), kept, typed);
        }

        Ok(one)
    }

    /// Remember that `proof`, its size kept at `kept`, is taken at `taken`, where nothing in the group was so before it.
    fn move_size(&mut self, proof: Term, kept: Term, taken: Term) {
        if let Some(frame) = &mut self.calls.frame {
            frame.moved.get_or_insert_with(|| Error::SizeMoved {
                proof: Box::new(proof),
                kept: Box::new(kept),
                taken: Box::new(taken),
            });
        }
    }

    /// The first proof the group's bodies took at another instance than the one its size is kept at, as its refusal, for a group whose calls do not close to a descent.
    pub(super) fn moved(&mut self) -> Option<Error> {
        self.calls.frame.as_mut()?.moved.take()
    }

    /// Whether a match on `written`, typed at `type_`, may establish a size: of a datum always, and of a proof where it has one at `type_`. Asked before an arm is entered ([`Certifier::sized_at`]), and true where nothing is graded.
    pub(super) fn sized_where_matched(
        &mut self,
        written: &Term,
        type_: &Term,
    ) -> Result<bool, Error> {
        match &**type_ {
            Subterm::InductType(family)
                if self.recording() && relevance(&*self, &family.name) == Some(false) =>
            {
                self.sized_at(written, type_)
            }
            _ => Ok(true),
        }
    }

    /// `binder`, a `let`'s, stands for `value`, which is typed already: it keeps the size of the proof `value` is as it is written, and the instance that size is of, whatever type the `let` writes.
    pub(super) fn stand_for_value(&mut self, binder: &Free, value: &Term) -> Result<(), Error> {
        if self.recording() && self.applied_as_kept(value)? {
            self.measures().bind_value(*binder, value);
        }

        Ok(())
    }

    /// `call`, which hands `arguments`, claiming what a size is kept of ([`Measures::kept`]), and of a proof only where it has one at the instance the callee's parameter takes it at.
    ///
    /// **The parameter's own instance at the arguments**, and never its type read again there, which the equations in force may answer: `Row(n + 1)(())` may read as `Deep(n)` where the call stands, while the callee holds a proof of `Deep(n + 1)`.
    fn kept_call(&mut self, call: Call, arguments: &[Term]) -> Result<Call, Error> {
        let call = self.frame().measures.kept(call, arguments);
        let columns = call
            .matrix
            .claimed()
            .map(|(_, column, _)| column)
            .collect::<BTreeSet<_>>();
        let mut moved = BTreeSet::new();
        for column in columns {
            let taken = self.frame().measures.takes(call.callee, column, arguments);
            if let Some(taken) = taken
                && !self.sized_at(&arguments[column], &taken)?
            {
                moved.insert(column);
            }
        }
        let matrix = call.matrix.retained(|_, column| !moved.contains(&column));

        Ok(Call { matrix, ..call })
    }

    /// Open `group` for recording, its members assumed under `members`, each standing for nothing until [`Certifier::read_members`] reads it by value.
    pub(super) fn open_group(&mut self, group: &RecGroup, members: &[Free]) -> Result<(), Error> {
        let GroupParts {
            shapes,
            held,
            stored,
            measures,
        } = group_parts(self, group, members)?;
        assert!(
            self.calls.frame.is_none(),
            "no recursion is checked inside another's bodies"
        );
        // What the last recursion's calls were read over goes with it: what is remembered is free, so none of it may answer past the budget it was reduced under.
        self.calls.context = SizeContext::default();
        self.calls.frame = Some(Frame {
            members: members.to_vec(),
            names: Names::new(members.iter().copied()),
            parts: shapes,
            held,
            stored,
            measures,
            caller: None,
            path: Vec::new(),
            calls: Vec::new(),
            moved: None,
            values: Vec::new(),
        });

        Ok(())
    }

    /// Read the group's members by value in its bodies, each as its declaration's name in `values` ([`Calls::member_value`]), the group having been shown to end.
    ///
    /// What the scope's tables hold of a term naming a member was read while it stood for nothing, so reading it by value discards them, as a local re-typed does. The reading ends with the scope the members were assumed in, past which nothing names them.
    pub(super) fn read_members(&mut self, values: Vec<Term>) {
        let Some(frame) = self.calls.frame.as_mut() else {
            return;
        };
        frame.values = values;
        self.memos.begin_equations();
    }

    /// Begin checking member `index`'s body: its leading lambdas bind its parameters, and the calls inside are its own.
    pub(super) fn begin_member(&mut self, index: usize) {
        if let Some(frame) = self.calls.frame.as_mut() {
            frame.caller = Some((base_part(&frame.parts, index), Vec::new()));
            frame.path = Vec::new();
        }
        self.calls.parameters = true;
    }

    /// Begin checking field `slot` of the record a member's leading lambdas answer, or of a record held at the field being checked: where a part lies there, the calls the field's lambda makes are that part's, graded against the member's parameters and the lambda's after them, which the lambda binds as the member's leading lambdas bind theirs. What it replaces, for [`Certifier::leave_field`] to put back.
    pub(super) fn enter_field(&mut self, slot: usize) -> Option<Entered> {
        let frame = self.calls.frame.as_mut()?;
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
        if let (Some(saved), Some(frame)) = (saved, self.calls.frame.as_mut()) {
            frame.caller = saved.caller;
            frame.path = saved.path;
        }
    }

    /// One more parameter of the member whose body is being checked.
    pub(super) fn bind_parameter(&mut self, binder: &Free) {
        if let Some(Frame {
            caller: Some((part, params)),
            measures,
            ..
        }) = self.calls.frame.as_mut()
        {
            measures.bind(*part, params, *binder);
            params.push(*binder);
        }
    }

    /// Close the group, answering whether the calls typing recorded close to a descent.
    ///
    /// A group's calls are found twice: by typing, here, and by the walk both checkers share, which its check asks before it types a body. A group unfolds past its check only where both close to a descent, so a call either discovery misses is one the other still grades.
    pub(super) fn close_group(&mut self) -> bool {
        let frame = self.calls.frame.take().expect("a group is open");

        decide(frame.calls).is_total()
    }

    /// Record the call a path rooted at `head` makes, its `steps` read as [`part_calls`] reads them, when `head` is a member of a group whose body is being checked: each part the path reaches, with the arguments it hands that part.
    ///
    /// Not while a reader reads: its judgments are no item's check, and may read a member without that being a call any body makes. Nor while a term no body states is typed ([`Certifier::unrecorded`]).
    pub(super) fn record_call(&mut self, head: &Free, steps: &[Segment]) -> Result<(), Error> {
        if self.calls.reading || self.calls.unrecorded > 0 {
            return Ok(());
        }
        let Some(frame) = &self.calls.frame else {
            return Ok(());
        };
        let (Some(callee), Some((caller, params))) = (
            frame.members.iter().position(|member| member == head),
            frame.caller.clone(),
        ) else {
            return Ok(());
        };
        let rows = frame.parts[caller].arity;
        let calls = part_calls(&frame.parts, callee, steps)
            .into_iter()
            .map(|(callee, arguments)| (callee, frame.parts[callee].arity, arguments))
            .collect::<Vec<_>>();
        for (callee, arity, arguments) in calls {
            // A call is graded on what it passes, and a `let`-bound local passes what it stands for; a variable an arm's index inversion solved passes itself, since the size order reads nothing an inversion concluded, as the elaborator's discovery walk grades it.
            let sizes = arguments
                .iter()
                .map(|argument| self.graded(argument))
                .collect::<Vec<_>>();

            // Taken out for the grading and put back: the grader reads the context while reducing through this certifier, and nothing it reduces opens an arm.
            let mut context = mem::take(&mut self.calls.context);
            let call = grade(self, &mut context, caller, &params, callee, arity, &sizes);
            self.calls.context = context;
            let call = self.kept_call(call?, &arguments)?;
            // Graded against the parameters the caller part had bound where the call stands, and read over every parameter of the part: a call typed in the type of one of the part's own binders stands before the binders after it, which it hands nothing it is graded against, and the shared walk grades it against all of them, so the two checkers close one set of calls and the closure composes it with the part's other calls.
            self.calls.record([Call {
                matrix: call.matrix.over(rows),
                ..call
            }]);
        }
        Ok(())
    }

    /// What a call of `callee` along `steps`, typed in a body being checked, hands each argument the steps apply, in order: what the parts the call runs apply of the argument as their summaries state, graded against the parameters of the member whose body holds it ([`Certifier::handed_for`]). `None` at every position outside a body, and at a position handed nothing.
    ///
    /// `within` is the call's first list of arguments with what the definition the application is handed to applies of it, where it is handed to one ([`Calls::hand`]).
    pub(super) fn handed_to(
        &mut self,
        callee: &Global,
        steps: &[Segment],
        within: Option<(&[Term], &Applied)>,
    ) -> Result<Vec<Option<Applied>>, Error> {
        let count = steps.iter().flat_map(Segment::arguments).count();
        let caller = self
            .calls
            .frame
            .as_ref()
            .and_then(|frame| frame.caller.clone())
            .filter(|_| !self.calls.reading);
        let Some((_, params)) = caller else {
            return Ok(vec![None; count]);
        };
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
        let within = within.map(|(given, applied)| {
            let given = given
                .iter()
                .map(|argument| self.graded(argument))
                .collect::<Vec<_>>();
            (given, applied)
        });
        let stated = within
            .as_ref()
            .map(|(given, applied)| (given.as_slice(), *applied));
        let mut context = mem::take(&mut self.calls.context);
        let handed = self.handed_for(&mut context, &params, callee, &steps, stated);
        self.calls.context = context;

        handed
    }

    /// What a call of `callee` along `steps` hands each argument, graded against `params`, the parameters of the member whose body holds it.
    ///
    /// **What the call answers escapes, unless something states which of its parts are called.** `stated` is the call's first list of arguments with what the definition the application is handed to applies of it for this member. Where that states the parts the application reaches ([`handed_within`]), each of those arguments is handed the leading lambdas' own applications beside those parts' ([`Applied::by_both`]), and a later list's nothing. Anywhere else the call is read with its answer escaping, any part of it called at anything ([`Answer::Escapes`]), as the elaborator's walk reads an application nothing speaks of: where the application is handed to nothing, and where what it is handed to says nothing of its parts, as one that applies the answer itself does.
    fn handed_for(
        &mut self,
        context: &mut SizeContext,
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

    /// Within the current bracket, each of `binders`, a lambda's handed where its callee applies it as `handed` grades, stands to the parameters of the member whose body holds it as [`binder_bounds`] reads them.
    pub(super) fn assume_handed(&mut self, binders: &[Free], handed: &Applied) {
        let Some((_, params)) = self
            .calls
            .frame
            .as_ref()
            .and_then(|frame| frame.caller.as_ref())
        else {
            return;
        };
        let bounds = binder_bounds(&handed.itself, params, binders);
        if bounds.is_empty() {
            return;
        }
        self.calls.context.assume(bounds);
    }

    /// Record the calls a `member` local makes where its callee applies it as `handed` grades, named bare where `given` is `None` and applied to its own arguments `given` otherwise: the calls of its parts each application reaches ([`handed_member`]), graded against the group's caller as a call of the member is ([`Certifier::record_call`]).
    pub(super) fn record_handed(
        &mut self,
        member: &Free,
        given: Option<&[Term]>,
        handed: &Applied,
    ) -> Result<(), Error> {
        let steps = given
            .map(|given| vec![Segment::Arguments(given.to_vec())])
            .unwrap_or_default();
        let frame = self
            .calls
            .frame
            .as_ref()
            .filter(|_| !self.calls.reading && self.calls.unrecorded == 0);
        let Some(frame) = frame else {
            return self.record_call(member, &steps);
        };
        let (Some(callee), Some((caller, params))) = (
            frame
                .members
                .iter()
                .position(|candidate| candidate == member),
            frame.caller.clone(),
        ) else {
            return self.record_call(member, &steps);
        };
        let base = base_part(&frame.parts, callee);
        let arity = frame.parts[base].arity;
        let rows = frame.parts[caller].arity;
        let graded = match given {
            None => None,
            Some(given) if given.len() == arity => {
                // Graded on what each argument passes, as a call is.
                let arguments = given
                    .iter()
                    .map(|argument| self.graded(argument))
                    .collect::<Vec<_>>();
                let mut context = mem::take(&mut self.calls.context);
                let call = grade(self, &mut context, caller, &params, base, arity, &arguments);
                self.calls.context = context;
                Some(call?.matrix.over(rows))
            }
            Some(_) => return self.record_call(member, &steps),
        };
        // What the callee applies is graded against the parameters bound where the call stands, as the member's own arguments are, and read over every parameter of the part.
        let handed = handed.clone().over(rows);
        let parts = handed_member(&self.frame().parts, callee, rows, graded.as_ref(), &handed);
        let mut calls = Vec::with_capacity(parts.len());
        for (part, matrix) in parts {
            let call = Call {
                caller,
                callee: part,
                matrix,
            };
            calls.push(self.kept_call(call, given.unwrap_or_default())?);
        }
        self.calls.record(calls);
        Ok(())
    }

    /// Record the calls the field at `place` among the group's that store a member makes ([`stored_calls`]), once `field` is checked, what it applies the member to graded as a call's arguments are ([`Certifier::record_call`]).
    ///
    /// Asked by the field's check whatever its typing recorded, so no field that stores a member goes unrecorded: its typing leaves out its path's own call only where it takes the mark ([`Calls::take_stored`]), and records it beside these where it does not, a call of each of the member's parts claiming nothing.
    pub(super) fn record_stored(&mut self, place: usize, field: &Term) -> Result<(), Error> {
        if self.calls.reading || self.calls.unrecorded > 0 {
            return Ok(());
        }
        let frame = self.frame();
        let stored = frame.stored[place].clone();
        let Some((caller, params)) = frame.caller.clone() else {
            return Ok(());
        };
        let rows = frame.parts[caller].arity;
        let (_, steps) = call_path(field);
        let arguments = steps
            .iter()
            .flat_map(Segment::arguments)
            .cloned()
            .collect::<Vec<_>>();
        // Graded on what each argument passes, as a call is.
        let sizes = arguments
            .iter()
            .map(|argument| self.graded(argument))
            .collect::<Vec<_>>();
        let columns = stored.given.len();
        let mut context = mem::take(&mut self.calls.context);
        let call = grade(
            self,
            &mut context,
            caller,
            &params,
            stored.named,
            columns,
            &sizes,
        );
        self.calls.context = context;
        let given = call?.matrix.over(rows);
        let mut calls = Vec::new();
        for call in stored_calls(&self.frame().parts, &stored, &given) {
            calls.push(self.kept_call(call, &arguments)?);
        }
        self.calls.record(calls);
        Ok(())
    }

    /// Whether some group's body is being checked, so that what an arm establishes may grade a call.
    ///
    /// **Outside every body it decides nothing, so it is not read there.** What an arm establishes of a size compares an argument with a parameter of the caller, and a frame has a caller only while one of its bodies is checked.
    ///
    /// What is left out is work: reading an arm's value or a comparison as a size forces it, and typing a lambda applied on the spot through its binders passes the memo by.
    pub(super) fn recording(&self) -> bool {
        self.calls
            .frame
            .as_ref()
            .is_some_and(|frame| frame.caller.is_some())
    }

    /// Run `judge` recording no call: what it types is a term no body of a group states, an arm's index solution, which the size order reads nothing of, as the shared walk reads the arm as written and its solved variable as a binder. The members it names still keep its typing out of the memo ([`Calls::names_member`]), so a body's own typing of the same term records its calls.
    pub(super) fn unrecorded<T>(&mut self, judge: impl FnOnce(&mut Self) -> T) -> T {
        self.calls.unrecorded += 1;
        let judged = judge(self);
        self.calls.unrecorded -= 1;
        judged
    }

    /// Run `judge` over `arm` of a match on `written`, which a graded call reads as `scrutinee`, with what the arm establishes of a size in force: the case the arm names, its guard, what its `binders` stand below, and past a dispatch's zero that the scrutinee is none. Records no call where the arm is one no reduction takes where it stands ([`ruled_out`]), as the shared walk leaves it.
    ///
    /// Asked within the arm, once it is entered ([`enter`](super::enter)), and closed before it is: a size is read with every equation in force withheld and a solved variable as written (`Driver::reduce_graded`), so what the arm put in force for typing changes none of these.
    ///
    /// A case of a proof with no size establishes none, of the proof or of what it hands out ([`Measures::takes_apart`]), and `kept` says whether it has one at the instance the match takes it at ([`Certifier::sized_where_matched`]). On a proposition the payload binders are entered too: an application of one reads as the payload it came from. A datum's payload may be one general recursion built under a lambda, so an application of it reads as any other.
    pub(super) fn arm_graded<T>(
        &mut self,
        written: &Term,
        scrutinee: &Term,
        kept: bool,
        arm: Arm<'_>,
        binders: &[Free],
        judge: impl FnOnce(&mut Self) -> Result<T, Error>,
    ) -> Result<T, Error> {
        if !self.recording() {
            return judge(self);
        }
        let size = match arm {
            // `rest + 1` as one successor layer over the rest, which is how the size order reads a `Nat`.
            Arm::Generated(Carrier::Nat { .. }) => binders.first().map(|rest| {
                Term::intrinsic(Intrinsic::Nat(Nat::Succ(
                    Natural::from(1usize),
                    Term::free_var(rest),
                )))
            }),
            arm => arm.value(binders),
        };
        let taken = !size
            .as_ref()
            .is_some_and(|size| ruled_out(&*self, &self.calls.context, scrutinee, size));
        let sized = match arm {
            Arm::Constructor { .. } if !kept => false,
            Arm::Constructor { family, tag } => self.measuring(|certifier, measures| {
                measures.takes_apart(certifier, &family.name, tag, written, binders)
            })?,
            _ => true,
        };
        let size = size.filter(|_| sized);
        let proof = sized
            && matches!(arm, Arm::Constructor { family, .. } if relevance(&*self, &family.name) == Some(false));

        let graded = |certifier: &mut Self| {
            certifier.scoped(|certifier| {
                if let Some(size) = &size {
                    certifier.assume_guard(scrutinee, size);
                    certifier.assume_arm(scrutinee, size, binders)?;
                }
                if proof {
                    certifier.assume_payloads(binders)?;
                }
                if let Arm::PastKeys(keys) = arm
                    && let Subterm::Var(var) = &**scrutinee
                    && let Some(binder) = var.as_free()
                    && keys.names_zero()
                {
                    certifier.assume_nonzero(*binder)?;
                }

                judge(certifier)
            })
        };
        match taken {
            true => graded(self),
            false => self.unrecorded(graded),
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
        entered
    }

    /// Within the current bracket, `binder` stands for `value`.
    pub(super) fn refine_size(&mut self, binder: &Free, value: &Term) -> Result<(), Error> {
        self.enter_size(Some((*binder, value)), None, Vec::new())
    }

    /// Within the current bracket, `binder`, a lambda's applied on the spot, whose type is written `type_`, stands for `argument` wherever a graded call reads it ([`Certifier::graded`]), `before` pairing with their arguments the binders opened before it in the same application.
    pub(super) fn stand_for(
        &mut self,
        binder: &Free,
        type_: &Term,
        argument: &Term,
        before: &[(Free, Term)],
    ) -> Result<(), Error> {
        if self.recording() {
            if self.handed_as_kept(type_, argument, before)? {
                self.measuring(|certifier, measures| {
                    measures.stand_for(certifier, *binder, type_, argument)
                })?;
            }
            self.scope.apply(binder, argument);
        }

        Ok(())
    }

    /// Whether `argument`, handed to a binder of a lambda applied on the spot, is taken there at the instance its size is of, `type_` being what the binder is written at: true of one that has none.
    ///
    /// **Asked as a call asks it of a parameter** ([`Certifier::kept_call`]): of the binder's own instance, the arguments put for the binders before it. Typing takes the binder at `Br(x)` where the argument proves `Br(m)`, and that the two are one is said by what `x` is applied to, here and nowhere in the body. So the binder keeps its own instance, and what the body takes it at is compared with that. The binders of this application alone are put so: one of an application around it is a name on both sides, which an arm may have solved, and the argument is kept over it as it stands.
    fn handed_as_kept(
        &mut self,
        type_: &Term,
        argument: &Term,
        before: &[(Free, Term)],
    ) -> Result<bool, Error> {
        if !self.applied_as_kept(argument)? {
            return Ok(false);
        }
        let handed =
            self.measuring(|certifier, measures| measures.handed(certifier, type_, argument))?;
        let Some((kept, own)) = handed else {
            return Ok(true);
        };
        let taken = own.substitute(before);
        let one = match &*kept {
            Subterm::FuncType(_) => convert(self, &Term::type_ground(), &kept, &taken)?,
            _ => one_instance(self, &kept, &taken)?,
        };
        if !one {
            self.move_size(argument.clone(), kept, taken);
        }

        Ok(one)
    }

    /// What an arm that scrutinizes `scrutinee` at `value`, opening `binders`, establishes, within its bracket: the scrutinee, where it is a binder, stands for `value`, the arm's own spelling of the case, and where it is an expression, each of `binders` stands below the parameters the expression is at most ([`SizeContext::enter_below`]).
    ///
    /// Nothing the arm's index inversion solved enters the size order, for the reason [`refined_by_arm`] states; what it solves still specializes the arm for typing, which `bind_solutions` binds.
    ///
    /// The expression is read with no equation in force, the arm's own among them, as a graded call is (`Driver::reduce_graded`): under that equation it would reduce to `value` itself, and the case's binders, read below their own case, stand below nothing a call is made at.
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
            None => self.below_size(scrutinee, binders),
        }
    }

    /// Within the current bracket, each of `binders` stands below every parameter the part being checked has bound so far that the expression `scrutinee` is at most, as [`Certifier::enter_size`] enters a refinement.
    fn below_size(&mut self, scrutinee: &Term, binders: &[Free]) -> Result<(), Error> {
        let Some((_, params)) = self.frame().caller.clone() else {
            return Ok(());
        };
        let mut context = mem::take(&mut self.calls.context);
        let entered = context.enter_below(self, &params, scrutinee, binders);
        self.calls.context = context;
        entered
    }

    /// Within the current bracket, a boolean arm of `scrutinee` took `value`: what a decrease under it asks of whether its operand can be zero ([`SizeContext::guard`]). The scrutinee is handed as a graded call reads it, as [`Certifier::assume_arm`]'s is: a binder an index inversion solved stands as written, so zero is ruled out of the binder a call names, and nothing an inversion concluded enters the size order.
    ///
    /// Asked where a decrease needs it, of the scrutinee with zero put for a binder it names, and with no equation in force (`Driver::force_graded`): the scrutinee computes what it is at zero, and never the case the arm assumes of it.
    pub(super) fn assume_guard(&mut self, scrutinee: &Term, value: &Term) {
        if !self.recording() {
            return;
        }
        if let Subterm::Intrinsic(Intrinsic::Bool(taken)) = &**value {
            self.calls.context.guard(scrutinee, *taken);
        }
    }

    /// Within the current bracket, `binder` is not zero.
    pub(super) fn assume_nonzero(&mut self, binder: Free) -> Result<(), Error> {
        self.enter_size(None, Some(binder), Vec::new())
    }

    /// Within the current bracket, `binders` are a constructor's payloads.
    pub(super) fn assume_payloads(&mut self, binders: &[Free]) -> Result<(), Error> {
        self.enter_size(None, None, binders.to_vec())
    }
}
