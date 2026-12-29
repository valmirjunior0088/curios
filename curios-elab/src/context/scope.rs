//! The context's doors to the frames: binders entered and left, arms opened and ruled out, what is assumed and defined in scope, and the refinements an arm installs.

use {
    super::{
        Bracket, DefEntry, EntryName, Frames, Height, KeptView, KeptWindow, Loop, MemberUnderway,
        Stating, Withheld,
    },
    crate::{
        Context, DeadArm, Error, HeldFrames, KeyHead, Passed, Question, ScrutineeEntry, Whose,
        at_one_instance, hold_at_one_instance, key_spelling, may_be_at_one_instance, never_asked,
        zonk_solved_term_metas,
    },
    curios_common::{InfixOp, Plicity, Qualifier, recurse},
    curios_core::{
        Advance, Atom, Bound, Build, DefinitionKind, Free, Global, Label, Member, MemberDefinition,
        Mention, Recursion, Subterm, Term, Universes,
    },
    curios_rules::{
        Graded, recorded_as_written, recorded_equation, records_case_equation, retyped,
    },
    curios_surface::{WrittenAt, WrittenPlace},
    std::{
        collections::{HashMap, HashSet},
        mem,
        rc::Rc,
    },
};

impl<'s> Context<'s> {
    /// Mint a binder nothing else can name, rendering as `hint`.
    ///
    /// The counter starts above every index the declaration's lowering minted ([`Context::seed`]), so a lowered binder and an elaborated one can never be the same identity.
    pub(crate) fn fresh(&mut self, hint: Option<&str>) -> Free {
        Free::local(self.typing.fresh_names.fresh(), hint)
    }

    /// A local opened from the scope's binder `label` states, named after its hint, recording where the lowering wrote that binder among its declaration's written binders, where it did: so a place reading the local answers the binder, and a proof that reads it credits the binder a lint names ([`Context::credit`]).
    ///
    /// **The label is taken whole**, so a binder's place reaches the local with its hint and never apart from it. What every walk elaborating written terms under a scope opens its binders by — a function type's, a lambda's, a `let`'s, a match's arms and rows, a declaration's telescope — where a walk that compares, reduces or types under a scope opens them by [`Context::fresh`], recording nothing a proof could credit.
    pub(crate) fn fresh_from(&mut self, label: Option<&Label<WrittenPlace>>) -> Free {
        let local = self.fresh(label.and_then(Label::hint));
        if let Some(written) = written_place(label) {
            self.underway
                .credits
                .open(local, self.declaration(), written);
        }
        local
    }

    /// A local for the part of a case that a `_` written at `place` among its declaration's written binders stands at: it has no name, and a proof that reads it credits the `_`, as [`Context::fresh_from`] has one credit a name.
    pub(crate) fn fresh_blank(&mut self, place: u32) -> Free {
        let local = self.fresh(None);
        self.underway.credits.open(local, self.declaration(), place);

        local
    }

    /// [`Context::fresh_from`] for a binder a scope is closed over before anything reads it, as the binder of a `let` the matrix compiler writes ahead of a row's body is: the binder is handed with where the lowering wrote it, as a lowered one is closed over, so the scope closed over it keeps the place, and the local opened from that scope is the one a proof credits.
    pub(crate) fn fresh_written(
        &mut self,
        label: Option<&Label<WrittenPlace>>,
    ) -> (Free, WrittenPlace) {
        let local = self.fresh(label.and_then(Label::hint));

        (local, label.map(Label::place).unwrap_or_default())
    }

    /// Whether a `!` may sequence here: in a function's body, where a frame that stands opened one, or in a test's body or a program's final term, each a function of none the runner calls. A top-level value and a witness's value hold none, so a function's body is the one region a `!` sequences in.
    pub(crate) fn sequences(&self) -> bool {
        self.typing.frames.in_body() || self.underway.performed
    }

    pub(super) fn enter_frame(&mut self) {
        self.typing.frames.enter();
    }

    pub(super) fn leave_frame(&mut self) {
        let (dropped_refinements, dropped_definitions) = self.typing.frames.leave();
        self.typing
            .caches
            .invalidate_frame_exit(dropped_refinements, dropped_definitions);
    }

    /// Run `elaborate` with `members` the group being elaborated, each named by its local: inside, a reference to one of them is that local ([`Context::group_member`]); the group it stood in before is restored after, however `elaborate` ends.
    pub(crate) fn within_group<R>(
        &mut self,
        members: Vec<(Global, Free)>,
        elaborate: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let named = members.iter().map(|(name, local)| (*local, *name));
        let attempt = &mut self.underway.attempt;
        attempt.members = attempt.members.iter().copied().chain(named).collect();
        let enclosing = std::mem::replace(&mut self.underway.group, members);
        let result = elaborate(self);
        self.underway.group = enclosing;

        result
    }

    /// Record that the group whose members `names` name, each the declaration at its place in `declared`, does not descend, as it was `graded` once it closed.
    pub(crate) fn withhold_group(&mut self, names: &[Free], declared: &[Global], graded: Graded) {
        let graded = Rc::new(graded);
        let members = names.iter().zip(declared).enumerate();
        self.underway
            .attempt
            .loops
            .extend(members.map(|(place, (local, name))| Loop {
                local: *local,
                name: *name,
                place,
                graded: Rc::clone(&graded),
            }));
    }

    /// The member `local` names, where the attempt found its recursion not shown to end ([`Context::withhold_group`]).
    pub(crate) fn looping(&self, local: &Free) -> Option<&Loop> {
        self.underway
            .attempt
            .loops
            .iter()
            .find(|member| member.local == *local)
    }

    /// The local the group being elaborated names `name` by, where `name` is one of its members.
    pub(crate) fn group_member(&self, name: &Global) -> Option<Free> {
        self.underway
            .group
            .iter()
            .find(|(member, _)| member == name)
            .map(|(_, local)| *local)
    }

    /// Whether what is elaborated is of a member of the group being elaborated, and `name` is another of them.
    pub(crate) fn settles_another(&self, name: &Global) -> bool {
        let underway = self.typing.frames.member();

        self.group_member(name).is_some()
            && underway.is_some_and(|member| member.declaration != *name)
    }

    /// A call of a member of the group being elaborated that two equations in force say something of: the case it was itself matched at, and another in whose scrutinee it stands, as a guard on it. Told by the equations as they are written, with nothing reduced.
    ///
    /// Of `reached` alone, a set of locals: a call that names one, or whose own case does, as `size(t)` under `match size(t) | w + 1` is reached from `w`.
    pub(crate) fn call_in_two_equations(&self, reached: &HashSet<Free>) -> Option<Term> {
        let equations = self
            .visible_scrutinee_entries()
            .map(|(name, entry)| {
                let equation = (name.depth(), name.equation());

                (
                    equation,
                    zonk_solved_term_metas(self, &entry.original),
                    zonk_solved_term_metas(self, &entry.value),
                )
            })
            .collect::<Vec<_>>();

        equations
            .iter()
            .filter(|(_, matched, _)| member_applied(self.group_members(), matched).is_some())
            .filter(|(_, matched, case)| {
                [matched, case].iter().any(|side| {
                    side.mentions()
                        .locals()
                        .any(|local| reached.contains(local))
                })
            })
            .find(|(own, matched, _)| {
                equations
                    .iter()
                    .any(|(other, scrutinee, _)| other != own && scrutinee.mentions_term(matched))
            })
            .map(|(_, call, _)| call.clone())
    }

    /// The members of the group being elaborated, each beside the local it is named by ([`Context::within_group`]). Empty outside one.
    pub(crate) fn group_members(&self) -> &[(Global, Free)] {
        &self.underway.group
    }

    /// The locals in scope a fact may be read off, in scope order, each at its innermost binding beside its type: every one but a member of a recursion this attempt elaborates ([`Context::within_group`]).
    ///
    /// **A member states no fact.** What it claims is what is under way, so a proof by one may be the proof being written, and no text asked for it: outside a recursion a declaration is no fact either, until one cites it. Read off the attempt and not off the group being elaborated, since a report asks what the facts prove once the group has closed.
    pub(crate) fn locals_past_its_group(&self) -> Vec<(Free, Term)> {
        let members = &self.underway.attempt.members;

        self.birth_telescope()
            .iter()
            .filter(|(name, _)| members.iter().all(|(member, _)| member != name))
            .cloned()
            .collect()
    }

    /// The declaration each local this attempt named a member of a group by stands for, whether or not the group has closed: what a report writes the local as. A witness is not among them: no program writes a name for one.
    pub(crate) fn members_named(&self) -> Rc<[(Free, Global)]> {
        self.underway
            .attempt
            .members
            .iter()
            .filter(|(_, name)| matches!(name, Global::Authored(_)))
            .copied()
            .collect()
    }

    /// The declaration the local `name` stands for, where this attempt named a member of a group by it and a program names the declaration ([`Context::members_named`]).
    pub(crate) fn member_named(&self, name: &Free) -> Option<&Global> {
        self.underway
            .attempt
            .members
            .iter()
            .find(|(member, _)| member == name)
            .map(|(_, declaration)| declaration)
            .filter(|declaration| matches!(declaration, Global::Authored(_)))
    }

    /// The type the declaration `name`, written where the context stands, is read at before an instance of it is chosen: a member of the group being elaborated at its local's, any other at its scheme's.
    pub(crate) fn written_assumption(&self, name: &Global) -> Option<&Term> {
        match self.group_member(name) {
            Some(local) => self.assumption(&local),
            None => self.declared_type(name),
        }
    }

    pub(crate) fn with_frame<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        self.enter_frame();
        let result = f(self);
        self.leave_frame();

        result
    }

    /// Run `f` in a frame of `name`'s, a member of the group being elaborated ([`Frames::open_member`](super::Frames::open_member)): what it elaborates, and what it leaves to be resumed later, is that member's, standing in the module the member is declared in, and so is a refusal of it.
    pub(crate) fn within_member<R>(
        &mut self,
        name: &Global,
        f: impl FnOnce(&mut Self) -> Result<R, Error>,
    ) -> Result<R, Error> {
        self.as_member(name, None, f)
    }

    /// [`Context::within_member`], where `f` elaborates the type `name` states to whoever sees it, or a method of the concept `name` is. What opens a kept representation there is recorded ([`Context::opens`]).
    pub(crate) fn within_signature<R>(
        &mut self,
        name: &Global,
        f: impl FnOnce(&mut Self) -> Result<R, Error>,
    ) -> Result<R, Error> {
        self.as_member(name, Some(Stating::Type), f)
    }

    /// [`Context::within_signature`], where `f` elaborates the fields or constructors of a representation `name` opens.
    pub(crate) fn within_representation<R>(
        &mut self,
        name: &Global,
        f: impl FnOnce(&mut Self) -> Result<R, Error>,
    ) -> Result<R, Error> {
        self.as_member(name, Some(Stating::Representation), f)
    }

    /// Run `f` in a frame of `name`'s, `stating` being what it elaborates of what `name` states.
    fn as_member<R>(
        &mut self,
        name: &Global,
        stating: Option<Stating>,
        f: impl FnOnce(&mut Self) -> Result<R, Error>,
    ) -> Result<R, Error> {
        let member = MemberUnderway {
            declaration: *name,
            island: self.own_island(name),
            stating,
        };
        let enclosing = self.island().copied();
        let (result, stood) = self.with_frame(|context| {
            context.typing.frames.open_member(member);
            context.stood_elsewhere(enclosing);

            (f(context), context.island().copied())
        });
        self.stood_elsewhere(stood);

        result.map_err(|error| error.in_declaration([*name]))
    }

    /// Say that the module stood in was `before`: what was elaborated in it answers nothing where another is stood in now.
    pub(super) fn stood_elsewhere(&mut self, before: Option<Qualifier>) {
        if self.island().copied() != before {
            self.typing.caches.invalidate_for_island_change();
        }
    }

    /// Say that the arm whose frame is being elaborated is never taken: its case is of type `case` and its scrutinee of type `scrutinee`, one family at indices that clash. The reason stands for that frame and every frame inside it, and an error raised there is reported with it: by the arm where the error propagates ([`Error::in_dead_arm`](crate::Error::in_dead_arm)), and by the record of an implicit minted there where one nothing solved is reported once the arm has closed.
    pub(crate) fn rule_out_arm(&mut self, case: Term, scrutinee: Term) -> Rc<DeadArm> {
        let dead = Rc::new(DeadArm::Indices {
            case: case.into(),
            scrutinee: scrutinee.into(),
        });
        self.typing.frames.rule_out(Rc::clone(&dead));

        dead
    }

    /// Say that the arm whose frame is being elaborated holds the value matched to a case at another type than the value's own, an index equation being left standing.
    pub(crate) fn hold_case_apart(&mut self) {
        self.typing.frames.hold_case_apart();
    }

    /// Whether an arm in scope holds a value to a case at another type than the value's own. A term that names the value may be none as the certifier reads it, the case in the value's place, so whoever builds on such a term asks this first, and where it is so asks the term itself, read so.
    pub(crate) fn holds_a_case_apart(&self) -> bool {
        self.typing.frames.holds_a_case_apart()
    }

    /// Say that the arm whose frame is being elaborated is never taken, its case `asked`, the scrutinee `guard` being read as `value`, of another: the match is that value's arm, so this one may be left out. What the value is, a number past a name or a list ahead of one, is known where the arm is entered and decided by no reduction, so the arm is told of here and not where a refusal asks.
    pub(crate) fn known_elsewhere(&mut self, [guard, value, asked]: [&Term; 3]) -> Rc<DeadArm> {
        let dead = Rc::new(never_asked(
            self,
            Whose::Own,
            [guard, value, asked],
            Vec::new(),
        ));
        self.typing.frames.rule_out(Rc::clone(&dead));

        dead
    }

    /// [`Frames::open_arm`](super::Frames::open_arm): say that the frame being elaborated is the arm at `case` of a match on `guard`, so that a bound given up under it is told whether a value reaches the arm.
    pub(crate) fn open_arm(&mut self, guard: &Term, case: &Term) {
        self.typing.frames.open_arm(guard.clone(), case.clone());
    }

    /// [`Frames::open_arm_at_parts`](super::Frames::open_arm_at_parts): [`Context::open_arm`] for an arm written at the parts its scrutinee is known to hold, so that it names none of them.
    pub(crate) fn open_arm_at_parts(&mut self, guard: &Term, case: &Term) {
        self.typing
            .frames
            .open_arm_at_parts(guard.clone(), case.clone());
    }

    /// [`Frames::open_one_of_several`](super::Frames::open_one_of_several).
    pub(crate) fn open_one_of_several(&mut self, entered: &HeldFrames, at: WrittenAt) {
        self.typing.frames.open_one_of_several(entered, at);
    }

    /// [`Frames::open_above_a_match`](super::Frames::open_above_a_match).
    pub(crate) fn open_above_a_match(&mut self) {
        self.typing.frames.open_above_a_match();
    }

    /// [`Frames::hand`](super::Frames::hand).
    pub(crate) fn hand(&mut self, name: Free, stands_for: Term) {
        self.typing.frames.hand(name, stands_for);
    }

    /// [`Frames::handed`](super::Frames::handed).
    pub(crate) fn handed(&self, name: &Free) -> Option<&Term> {
        self.typing.frames.handed(name)
    }

    /// [`Frames::open_right_side`](super::Frames::open_right_side).
    pub(crate) fn open_right_side(&mut self, op: InfixOp) {
        self.typing.frames.open_right_side(op);
    }

    /// [`Frames::outside_right_sides`](super::Frames::outside_right_sides).
    pub(crate) fn outside_right_sides(&self) -> Option<HeldFrames> {
        self.typing.frames.outside_right_sides().cloned()
    }

    /// [`Frames::open_body`](super::Frames::open_body): say that the frame being elaborated is a function's body, whose result type is the region a `!` there sequences in.
    pub(crate) fn open_body(&mut self, result: Option<Term>) {
        self.typing.frames.open_body(result);
    }

    /// [`Frames::stated_result`](super::Frames::stated_result).
    pub(crate) fn stated_result(&self) -> Option<&Term> {
        self.typing.frames.stated_result()
    }

    /// [`Frames::assume`](super::Frames::assume), stamping the write.
    pub(crate) fn assume(&mut self, name: &Free, type_: &Term) {
        self.typing.caches.note_write();
        self.typing.frames.assume(name, type_);
    }

    /// [`Frames::declare`](super::Frames::declare), stamping the write.
    pub(crate) fn declare(&mut self, name: &Global, type_: &Term) {
        self.typing.caches.note_write();
        self.typing.frames.declare(name, type_);
    }

    /// [`Context::assume`] of each of `bindings` in order, those bound already taken out of the scope together: an arm's retyped locals, so an elaboration that read one at the type it had goes.
    pub(crate) fn assume_all(&mut self, bindings: Vec<(Free, Term)>) {
        if bindings.is_empty() {
            return;
        }
        self.typing.caches.invalidate_for_reassumption();
        self.typing.frames.assume_all(bindings);
    }

    /// Step `walk` past its next binder: mint one from the entry's hint, assume it at `domain`, and hand it back for the caller's own capture.
    pub(crate) fn advance_assumed(&mut self, walk: &mut impl Advance, domain: &Term) -> Free {
        let binder = walk.advance_fresh(|hint| self.fresh(hint));
        self.assume(&binder, domain);
        binder
    }

    /// Assume `label : type_` as a `use`-plicity binder: an ordinary assumption that additionally joins the witness scope, where resolution finds it (innermost-first).
    pub(crate) fn assume_witness(&mut self, name: &Free, type_: &Term) {
        self.assume(name, type_);
        self.typing.frames.push_witness_binder(name, type_);
    }

    /// Enter a telescope's member into scope under its mark: assumed at its type, and, where the mark is `use`, in the witness scope as well, so resolution in what follows finds it.
    ///
    /// **The one way a walk enters a member it opens**, whatever the telescope — a function type's, a lambda's, a declaration's parameters, a constructor's payload in a signature or in an arm, a structure's fields — so what a mark means where a telescope is opened is said here and at no site.
    pub(crate) fn enter(&mut self, name: &Free, type_: &Term, mark: Plicity) {
        match mark {
            Plicity::Witness => self.assume_witness(name, type_),
            Plicity::Explicit | Plicity::Implicit => self.assume(name, type_),
        }
    }

    /// [`Frames::witness_scope`](super::Frames::witness_scope).
    pub(crate) fn witness_scope(&self) -> impl Iterator<Item = &(Free, Term)> {
        self.typing.frames.witness_scope()
    }

    /// [`Frames::reassume_all`](super::Frames::reassume_all), invalidating what an oracle remembers — an entry elaborated between a recursion's lowered `assume` and this upgrade could embed the lowered signature.
    pub(crate) fn reassume_all(&mut self, bindings: Vec<(Free, Term)>) {
        self.typing.caches.invalidate_for_reassumption();
        self.typing.frames.reassume_all(bindings);
    }

    /// [`Frames::redeclare`](super::Frames::redeclare), invalidating what an oracle remembers as [`Context::reassume_all`] does.
    pub(crate) fn redeclare(&mut self, name: &Global, type_: &Term) {
        self.typing.caches.invalidate_for_reassumption();
        self.typing.frames.redeclare(name, type_);
    }

    /// The type the local `name` is assumed at.
    pub(crate) fn assumption(&self, name: &Free) -> Option<&Term> {
        self.typing.frames.assumption(name)
    }

    /// The type the declaration `name` is read at, before an instance of it is chosen. A miss on a name whose declaration has not finished is recorded as what the attempt needs ([`Context::need`]).
    pub(crate) fn declared_type(&self, name: &Global) -> Option<&Term> {
        self.asks(name, Question::Signature);
        let declared = self.typing.frames.declared_type(name);
        if declared.is_none() {
            self.reads_entry(name);
        }

        declared
    }

    /// [`Frames::local_binders`](super::Frames::local_binders).
    pub(crate) fn local_binders(&self) -> impl Iterator<Item = &(Free, Term)> {
        self.typing.frames.local_binders()
    }

    fn define_entry(&mut self, name: Free, entry: DefEntry) {
        self.fresh_or_redefined(self.typing.frames.is_defined(&name), Mention::Local(name));
        let zonked = zonk_solved_term_metas(self, entry.body());
        let by_value = self.by_value(&zonked);
        self.typing
            .frames
            .define(name, entry.read_by_value(by_value));
    }

    /// [`Context::define_entry`] for the declaration `name`, which is never read by value.
    fn define_declaration_entry(&mut self, name: &Global, entry: DefEntry) {
        self.fresh_or_redefined(
            self.typing.frames.is_declaration_defined(name),
            Mention::Declaration(*name),
        );
        self.typing.frames.define_declaration(name, entry);
    }

    /// The cache protocol of a definition of `name`, `defined` saying whether it is defined already.
    fn fresh_or_redefined(&mut self, defined: bool, name: Mention) {
        // A *fresh* definition can only unstick reductions that read this name's absence, and a stuck read always leaves the name free in the WHNF (the name analogue of the unsolved-metavariable argument in `Context::reduce`) — so the reduction cache retains every entry whose result does not mention it instead of clearing wholesale. This keeps reducts warm across the definitions one declaration mints, and across erasure's items, which erasure walks under one budget: it re-derives an item right after its `define`, and a cold re-reduction of a deep closed spine would repeat all of its work.
        //
        // A *redefinition* voids that argument — the frame elaborators define under labels that can rebind or shadow, and the old value may sit consumed inside a reduct or an elaboration result that no longer mentions the label — so there the reducts and the elaborations clear wholesale.
        if defined {
            self.typing.caches.invalidate_for_redefinition();
        } else {
            self.typing.caches.retain_reductions_without(&name);
            self.typing.frames.forget_spellings_naming(&name);
        }
    }

    /// `term` by value: each local definition it names outside a metavariable's occurrence replaced by what that definition is by value, which it was read as where it was defined ([`DefEntry::by_value`](super::DefEntry::by_value)), and each occurrence kept as it stands, as conversion reads a block's locals ([`read_outside_spines`](crate::read_outside_spines)): a spine is the scope its occurrence was born in, which no reading here changes, so reading into it would cost each spelling the scope. One substitution over what `term` holds, as the certifier reads a term through the values its `let`s were bound to (`curios-cert`'s `Scope::by_value`), where unfolding each definition in turn would read a chain of them again at every spelling.
    pub(crate) fn by_value(&self, term: &Term) -> Term {
        self.typing.frames.substituted_by_value(term)
    }

    /// Define `name`. `kind` is the declaring module item's [`DefinitionKind`], or `None` for a local binding no item declared.
    pub(crate) fn define(&mut self, name: &Free, term: &Term, kind: Option<&DefinitionKind>) {
        self.define_entry(*name, DefEntry::new(term.clone(), kind.cloned()));
    }

    /// Define `name` as a published item binds it: [`Context::define`], under the kind it is written as, which a name its item makes rather than holds has none of, and where `withheld`, to a term no reduction unfolds it to — a proof's ([`curios_core::Definition::proof`]), or an `Unfounded` item's name's ([`Context::withhold_unfounded`]). Until its item is published a proof unfolds as any definition does, which is what its own check reads it by.
    pub(super) fn define_published(
        &mut self,
        name: &Global,
        term: &Term,
        member: Option<(Recursion, usize)>,
        kind: Option<&DefinitionKind>,
        withheld: bool,
    ) {
        self.define_declaration_entry(
            name,
            DefEntry::published(term.clone(), kind.cloned(), withheld).of_member(member),
        );
    }

    /// Define `name`, a member of a group whose bodies are being checked, as its slot, which is what reduction reads it as. By value it is its name, as the bodies hold it and as the certifier, which assumes each member there, reads it: spelled as the slot, a guard on a recursive call would be a key with no head, which no lookup asks for.
    pub(crate) fn define_slot(&mut self, name: &Free, slot: &Term, kind: Option<&DefinitionKind>) {
        self.fresh_or_redefined(self.typing.frames.is_defined(name), Mention::Local(*name));
        self.typing
            .frames
            .define(*name, DefEntry::new(slot.clone(), kind.cloned()));
    }

    /// Define the declaration `name` as `term`, as it is defined while its item elaborates: [`Context::define`] for a declaration.
    pub(crate) fn define_declaration(&mut self, name: &Global, term: &Term, kind: &DefinitionKind) {
        self.define_declaration_entry(name, DefEntry::new(term.clone(), Some(kind.clone())));
    }

    pub(crate) fn define_assuming(&mut self, name: &Free, type_: &Term, term: &Term) {
        self.assume(name, type_);
        self.define(name, term, None);
    }

    /// [`Context::define_assuming`] for a declaration: declared at `type_` and defined as `term`.
    pub(crate) fn define_declaring(
        &mut self,
        name: &Global,
        type_: &Term,
        term: &Term,
        kind: &DefinitionKind,
    ) {
        self.declare(name, type_);
        self.define_declaration(name, term, kind);
    }

    /// Declare and define `member` under the name its recursion gives it, as it is defined while its item elaborates: with nothing to unfold to where it is `withheld`, a member of a recursion not shown to end.
    pub(crate) fn define_member(
        &mut self,
        member: MemberDefinition,
        kind: &DefinitionKind,
        withheld: bool,
    ) {
        let MemberDefinition {
            type_,
            body,
            recursion,
            index,
        } = member;
        let name = recursion.names()[index];
        self.declare(&name, &type_);
        self.define_declaration_entry(
            &name,
            match withheld {
                true => DefEntry::published(body, Some(kind.clone()), true),
                false => {
                    DefEntry::new(body, Some(kind.clone())).of_member(Some((recursion, index)))
                }
            },
        );
    }

    /// Bind the made name `name` — a former or a constructor, which no definition holds and its entry makes — to `term`, which it unfolds to.
    pub(crate) fn define_made(&mut self, name: &Global, term: &Term) {
        self.define_declaration_entry(name, DefEntry::new(term.clone(), None));
    }

    /// Undo a top-level declaration's bindings ([`Frames::forget`](super::Frames::forget)) — a refused item's, so the scope holds what elaborated and nothing of what did not. The caches clear as for a redefinition: an entry may have consumed the binding.
    pub(crate) fn forget(&mut self, name: &Global) {
        self.typing.frames.forget(name);
        self.typing.caches.invalidate_for_redefinition();
    }

    /// [`Context::refine_solved`] of the one variable `name`.
    #[cfg(test)]
    pub(crate) fn refine(&mut self, name: &Free, term: &Term) {
        self.refine_solved(&[(*name, term.clone())]);
    }

    /// [`Frames::refine`](super::Frames::refine) for every variable one case solves, with the refinement cache protocol — each variable now reduces differently — with every equation in force restated under the solution ([`Context::restate_equations`]), and with every equation the refinement closes withheld ([`Context::withhold_closed_equations`]).
    ///
    /// **The solution is taken whole, as the certifier takes it.** The equations restated keep the order they were assumed in, so of two the solution makes one the inner answers. Restated a variable at a time, the one naming the variable solved last would.
    pub(crate) fn refine_solved(&mut self, solutions: &[(Free, Term)]) {
        self.solve(solutions, solutions);
    }

    /// Enter what a case solves: refine each variable of `refined`, assume again every local whose type names one of `moving`, and restate every equation in force under `refined`. The two lists differ by the scrutinee's own name, where an arm outside solved it to the variable solved here.
    ///
    /// **One step, with nothing reduced inside it.** An equation settled between the re-typing and the restating would read the arm's types and outlive the arm.
    pub(crate) fn solve(&mut self, refined: &[(Free, Term)], moving: &[(Free, Term)]) {
        if refined.is_empty() && moving.is_empty() {
            return;
        }
        self.typing.caches.invalidate_for_refinement();
        // Read before the locals are re-typed, past which none of them answers ([`Frames::withheld_inside`](super::Frames)).
        let standing = self.typing.frames.scrutinee_equations();
        for (name, value) in refined {
            self.typing.frames.refine(name, value);
        }
        self.retype_locals(moving);
        self.restate_equations(standing, refined);
        self.withhold_closed_equations();
    }

    /// Re-assume every local a case's solution re-types, at its specialized type: `curios_rules::retyped` over `solutions` joined by the scrutinee's own (`curios_rules::scrutinee_solution`), which is the list and the rule the certifier's arm applies. The arm's refinements make such a type *reduce* at the case, which is enough for the body's own conversions, but not for a metavariable born in the arm: it keeps the types of its birth context and checks its solution against them, retried outside the frame — `z : Sizes(s)` used as `(z).0` under `s := node(a, b)` has to be a tuple there, which the re-typed entry states outright.
    fn retype_locals(&mut self, moving: &[(Free, Term)]) {
        // An arm that solves nothing re-types nothing, and the scope is not read to learn so.
        if moving.is_empty() {
            return;
        }

        // The binders past the base frame alone: a declaration's type is closed, so no solution of an arm's locals retypes one, and reading them all would cost every arm the program's size. Each type is read with its committed solutions substituted: a local `let`'s type stays as written, a solved metavariable whose spine names every local before it, which is no mention of the variable the case solves.
        let locals = self.local_binders().cloned().collect::<Vec<_>>();
        let locals = locals
            .into_iter()
            .map(|(name, type_)| (name, zonk_solved_term_metas(self, &type_)))
            .collect::<Vec<_>>();
        let retyped = retyped(&*self, &locals, moving);
        // A type names what its definitions stand for once they are inlined: a name that keeps a matched value's declared type stands behind the locals the value stood ahead of, and is typed again beside them.
        self.assume_all(each_behind_what_it_names(retyped));
    }

    /// Restate, for as long as the current frame stands, every equation in force, under the values an arm has just refined them to: the equation is withheld, and its instance there recorded in its place.
    ///
    /// **The certifier's `Scope::restate`, in the elaborator's store.** The certifier reads the arm it checks with a case's solution substituted and assumes each equation in force again at that instance, the recorded one stepping aside. The elaborator keeps the variable spelled and refines it, so an equation recorded outside the arm still names it, and a fact written at the case value — `0 < List/length(xs)` under `match i < List/length(xs)` and then `match i | 0` — meets no key: the entry's reduced spelling is settled with the arm's frame withheld, and names the variable still. The instance is the same hypothesis read where the arm reads it, since what holds of the scrutinee at every value of the variable holds at the one the case fixes.
    ///
    /// **The recorded equation steps aside, as the certifier's does**, so an equation stands once however deep the arms go: kept beside its instance it would double at every nested match on a variable it names. A term in the arm that still names the variable meets the instance because a key and a probe are spelled as the certifier spells them ([`key_spelling`]).
    ///
    /// **Every equation, as the certifier's**, and not those that would read the solution. The arm re-types locals, and what an equation settles to may read any of them: through its scrutinee, a type, a definition, or the value another equation answers it with. Settled in the arm and kept past it, such a spelling is false outside. An equation the solution changes nothing of is restated as it stands: its instance at the solution is its own spelling, one with its key now ([`at_one_instance`]), so it is registered under that key in the arm's frame, standing in for the recorded entry there ([`ScrutineeEntry::restates`]) rather than withholding it under a key it would share.
    ///
    /// **From what the arm wrote, in two passes.** Which term an equation is recorded under is read through the others in force ([`Context::recorded_among`]), and each of those is another at the solution, so the first pass asks it of each in turn over those before it, and the second registers them.
    ///
    /// An instance that names neither a local nor a loop is recorded under itself by neither checker. A further spelling that alone names neither is withheld by [`Context::withhold_closed_equations`], which a refinement runs next.
    fn restate_equations(
        &mut self,
        mut standing: Vec<(usize, ScrutineeEntry)>,
        solutions: &[(Free, Term)],
    ) {
        // Outermost frame first, each frame's in the order they were assumed: the order the certifier restates them in (`Scope::restate`), so both number an arm's instances alike.
        standing.sort_by_key(|(frame, entry)| (*frame, entry.equation));

        // Every recorded equation steps aside before an instance is registered, so each instance takes a number past theirs and the place of none.
        let own = self.typing.frames.innermost_depth();
        let said_by = self.typing.frames.innermost_number();
        let mut recorded = Vec::new();
        let mut instances = Vec::new();
        for spellings in standing.chunk_by(|(this_frame, this), (that_frame, that)| {
            (this_frame, this.equation) == (that_frame, that.equation)
        }) {
            let written = self.at_solution(&spellings[0].1.written, solutions);
            let key = self.certifier_spelling(&written.0);
            let case = self.certifier_spelling(&written.1);
            let ends = self.recorded_among(|term| self.stands_among(&recorded, term), &key, &case);
            let as_written = ends
                .as_ref()
                .is_some_and(|(at, to)| *at == key && *to == case);
            recorded.extend(ends.clone());
            // What it is recorded under now was read through the others, whichever of them answered.
            if !as_written {
                for (_, read) in &standing {
                    self.typing.frames.mark_entry(read);
                }
            }
            if !as_written && let Some((_, value)) = &ends {
                let beside = self.scrutinee_beside(&written.0, value);
                recorded.extend(beside.map(|scrutinee| (scrutinee, value.clone())));
            }

            let mut held = Vec::new();
            for (frame, entry) in spellings {
                // The value is read through the solution as the key is: the instance's own spelling is settled with the arm's variables out of view.
                let (original, value) = self.at_solution(&entry.written, solutions);
                let key = key_spelling(self, &original);
                let restates =
                    as_written && at_one_instance(self, &key, &entry.key).unwrap_or(false);
                // One the arm's own frame registers steps aside under its key as well: its instance is another entry there, and takes no place of it.
                if !restates || *frame == own {
                    self.typing.frames.withhold_scrutinee(entry.clone());
                }
                let unchanged = restates
                    && self.at_solution(&entry.written, &[]) == (original.clone(), value.clone());
                // Changed, it rests on what it was and on this arm's solution, so the frame that said it last is read here and this one where it answers.
                if !unchanged {
                    self.typing.frames.mark_entry(entry);
                }
                if as_written {
                    recorded.push((
                        self.certifier_spelling(&original),
                        self.certifier_spelling(&value),
                    ));
                    held.push(ScrutineeEntry {
                        key: match restates {
                            true => entry.key.clone(),
                            false => key,
                        },
                        written: (original.clone(), value.clone()),
                        original,
                        value,
                        restates,
                        said_by: match unchanged {
                            true => entry.said_by,
                            false => said_by,
                        },
                        passed: entry.passed.as_ref().map(|(depth, passed)| {
                            let subject = self.term_at_solution(&passed.subject, solutions);

                            (
                                *depth,
                                Passed {
                                    subject,
                                    ..passed.clone()
                                },
                            )
                        }),
                        ..entry.clone()
                    });
                }
            }
            instances.push((written, ends.filter(|_| !as_written), held));
        }

        for (written, turned, held) in instances {
            if let Some(turned) = turned {
                self.register_turned(turned, written);
                continue;
            }
            if held.is_empty() {
                self.typing.frames.leave_unrecorded(written);
                continue;
            }
            // Each equation restated is one equation in the arm's frame, all its spellings one number, as they were one where it was registered: the view an equation's spelling is settled again in withholds every spelling of it.
            let equation = self.typing.frames.next_equation();
            let of_a_loop = held
                .iter()
                .any(|entry| self.is_of_a_loop([&entry.key], &entry.value));
            for entry in held {
                let key = match entry.restates {
                    true => entry.key.clone(),
                    false => self.registered_key(entry.key.clone(), equation),
                };
                self.typing.frames.refine_scrutinee(ScrutineeEntry {
                    key,
                    equation,
                    of_a_loop,
                    ..entry
                });
            }
        }
    }

    /// `written`, a scrutinee and its case, with its solved metavariables materialized and `solutions` substituted.
    fn at_solution(
        &self,
        (scrutinee, case): &(Term, Term),
        solutions: &[(Free, Term)],
    ) -> (Term, Term) {
        let at = |term: &Term| self.term_at_solution(term, solutions);

        (at(scrutinee), at(case))
    }

    /// `term` with its solved metavariables materialized and `solutions` substituted.
    fn term_at_solution(&self, term: &Term, solutions: &[(Free, Term)]) -> Term {
        zonk_solved_term_metas(self, term).substitute(solutions)
    }

    /// What is recorded of a scrutinee and its case, each as the certifier spells it, `stands` answering what an equation in force gives a term so spelled: `curios_rules::recorded_equation`, two spellings the same where they are one now ([`at_one_instance`]), which joins no level.
    fn recorded_among(
        &self,
        stands: impl Fn(&Term) -> Option<Term>,
        scrutinee: &Term,
        case: &Term,
    ) -> Option<(Term, Term)> {
        let same = |this: &Term, that: &Term| at_one_instance(self, this, that).unwrap_or(false);

        recorded_equation(scrutinee, case, stands, same, |term| {
            self.names_a_loop(term)
        })
    }

    /// What the newest of `standing` that is on `term` gives it, `standing` being equations as the certifier spells them, the newest last.
    fn stands_among(&self, standing: &[(Term, Term)], term: &Term) -> Option<Term> {
        standing
            .iter()
            .rev()
            .find(|(key, _)| at_one_instance(self, key, term).unwrap_or(false))
            .map(|(_, value)| value.clone())
    }

    /// What the newest equation in force on `term` gives it, `term` and the equation each as the certifier spells it.
    ///
    /// **An equation is spelled again only where it may be on `term`.** Its key is its scrutinee as the certifier spelled it where it was registered, and an arm that refines a variable registers every equation again at the solution ([`Context::restate_equations`]): so a key that holds no metavariable is its scrutinee's spelling still, up to its levels, and one apart from `term` in more than those is of another term. A key that held one is spelled again, a solution found since having said what stands there. Spelling every one of them at each equation recorded costs the square of a match's numerals, whose catch-all is typed past one failed test for each.
    fn standing_for(&self, term: &Term) -> Option<Term> {
        let asked = term.hash_up_to_universes();
        let mut standing = self.typing.frames.scrutinee_equations_that(|entry| {
            entry.key.has_metavar() || entry.key.hash_up_to_universes() == asked
        });
        standing.sort_by_key(|(frame, entry)| (*frame, entry.equation));

        standing
            .into_iter()
            .rev()
            .find(|(_, entry)| {
                let spelled = self.certifier_spelling(&entry.original);

                at_one_instance(self, &spelled, term).unwrap_or(false)
            })
            .map(|(_, entry)| self.certifier_spelling(&entry.value))
    }

    /// Record an arm's equation where it is recorded under another term than its `scrutinee`, and keep the two for a report on an arm where nothing is recorded (`Frames::leave_unrecorded`), answering that it is seen to. `false` where the scrutinee is recorded as it is written, which the caller then does under every spelling it is met by.
    ///
    /// **Asked on the certifier's spellings**, of the scrutinee, its case and every equation in force: which term an equation is recorded under is read through the others, and read off another spelling it could be another term in each checker.
    pub(crate) fn record_unless_as_written(&mut self, scrutinee: &Term, case: &Term) -> bool {
        let key = self.certifier_spelling(scrutinee);
        let value = self.certifier_spelling(case);
        let written = (scrutinee.clone(), case.clone());
        match self.recorded_among(|term| self.standing_for(term), &key, &value) {
            Some((at, to)) if at == key && to == value => return false,
            Some(turned) => {
                self.typing.caches.invalidate_for_refinement();
                self.register_turned(turned, written);
            }
            None => self.typing.frames.leave_unrecorded(written),
        }

        true
    }

    /// The scrutinee of an equation recorded under another term, as the certifier spells it, where it stands for `value` beside that term: where the certifier's `Scope::refine` records it so.
    fn scrutinee_beside(&self, scrutinee: &Term, value: &Term) -> Option<Term> {
        let scrutinee = self.certifier_spelling(scrutinee);
        let same = |this: &Term, that: &Term| at_one_instance(self, this, that).unwrap_or(false);

        recorded_as_written(&scrutinee, value, same, |term| self.names_a_loop(term))
            .then_some(scrutinee)
    }

    /// Register an equation the arm wrote as `written` under the term it is recorded under instead, a spelling of the certifier's, and beside it under the scrutinee ([`Context::scrutinee_beside`]), an alias, so a settlement reads the first alone. The caller clears the caches first.
    fn register_turned(&mut self, (original, value): (Term, Term), written: (Term, Term)) {
        let mut spellings = vec![(original, false)];
        if self.scrutinee_beside(&written.0, &value).is_some() {
            spellings.push((written.0.clone(), true));
        }

        let equation = self.typing.frames.next_equation();
        let spellings = spellings
            .into_iter()
            .map(|(original, alias)| (key_spelling(self, &original), original, alias))
            .collect::<Vec<_>>();
        let of_a_loop = self.is_of_a_loop(spellings.iter().map(|(key, ..)| key), &value);
        for (key, original, alias) in spellings {
            let key = self.registered_key(key, equation);
            self.typing.frames.refine_scrutinee(ScrutineeEntry {
                key,
                original,
                value: value.clone(),
                written: written.clone(),
                alias,
                withheld: false,
                restates: false,
                said_by: self.typing.frames.innermost_number(),
                equation,
                of_a_loop,
                passed: None,
            });
        }
    }

    /// Whether an equation met by `keys` and standing for `value` speaks of a loop ([`ScrutineeEntry::of_a_loop`]), each read as the certifier spells it, as a key is already.
    ///
    /// **A value counts.** Under `g(n)` held `found`, a guard on `f(g(n))` is spelled `f(found)`, which that equation alone leads to.
    fn is_of_a_loop<'t>(&self, keys: impl IntoIterator<Item = &'t Term>, value: &Term) -> bool {
        keys.into_iter().any(|key| self.names_a_loop(key))
            || self.names_a_loop(&self.certifier_spelling(value))
    }

    /// The key `key` is registered under in the innermost frame: the key of an entry of its own equation the frame holds that `key` is one with now ([`at_one_instance`]), so the two are one entry, as they were where a key was its spelling with its levels left out; and `key` where it holds none, a universe error reading as two.
    ///
    /// **One now, and never could be.** Two spellings the solver has not made one stay two entries, each answering a probe it can be held one with: an identity read off a hit's commitment would join levels no program asked to join.
    fn registered_key(&self, key: Term, equation: usize) -> Term {
        let held = self
            .typing
            .frames
            .innermost_keys(&key, equation)
            .find(|held| at_one_instance(self, held, &key).unwrap_or(false))
            .cloned();

        held.unwrap_or(key)
    }

    /// [`Frames::spelled_as_refined`](super::Frames::spelled_as_refined).
    pub(crate) fn spelled_as_refined(&self, term: &Term) -> Term {
        self.typing.frames.spelled_as_refined(term)
    }

    /// `term` as the certifier is handed it under the arms in force: its solved metavariables materialized, its local definitions substituted by value ([`Context::by_value`]), and every variable an arm refined spelled as the value it was refined to. The certifier reads the arm it checks with a case's solution substituted, where the elaborator records it and keeps the variable spelled, so this is the reading a rule shared with the certifier is judged on.
    ///
    /// A solved metavariable is materialized first because it stands over a spine of the locals in scope where it was born, and would read as naming them: a guard written through a concept holds its witness as one, and names no local of its own once the witness is the global it resolved to. A definition's value was materialized where it was defined, and is again here for what has been solved since. An unsolved one is kept as it stands, its spine the scope it was born in: the certifier is handed none.
    pub(crate) fn certifier_spelling(&self, term: &Term) -> Term {
        let by_value = self.by_value(&zonk_solved_term_metas(self, term));
        self.spelled_as_refined(&zonk_solved_term_metas(self, &by_value))
    }

    /// Whether an arm's equation is recorded under `spelling`, one of the certifier's ([`Context::certifier_spelling`]) or one a dispatch of it resolves to: the shared rule (`curios_rules::records_case_equation`), asked of this checker's verdicts ([`Context::names_a_loop`]).
    pub(crate) fn records_of(&self, spelling: &Term) -> bool {
        records_case_equation(spelling, |term| self.names_a_loop(term))
    }

    /// Withhold, for as long as the current frame stands, every equation in force whose scrutinee names neither a local nor a loop as the certifier spells it now ([`Context::certifier_spelling`]).
    ///
    /// **The recording rule, read where the certifier reads it.** No checker records an equation under a spelling that names neither (`curios_rules::records_case_equation`). The certifier restates the equations in force under an arm's solution, so a guard over a variable an arm inside refines to a closed value is, to the certifier, an equation about a term that computes, which it does not record; the elaborator's key still names the variable, and left answering it would accept in that arm a proof the certifier refuses. Such a scrutinee computes, so nothing is lost where the arm is one a value reaches: the fact holds by reduction. Where it computes to another case than its guard assumed the arm is dead, and a proof resting on the guard is refused where it is written.
    fn withhold_closed_equations(&mut self) {
        if !self.typing.frames.has_scrutinee_refinements() {
            return;
        }
        let closed = self
            .typing
            .frames
            .scrutinee_equations()
            .into_iter()
            .filter(|(_, entry)| !self.records_of(&self.certifier_spelling(&entry.original)))
            .collect::<Vec<_>>();
        for (_, entry) in closed {
            self.typing.frames.withhold_scrutinee(entry);
        }
    }

    /// [`Frames::definition_body`](super::Frames::definition_body), and a name a fresh definition can unstick a reduct on where there is none ([`Context::absent`]).
    pub(crate) fn definition_body(&self, name: &Free) -> Option<&Term> {
        let body = self.typing.frames.definition_body(name);
        if body.is_none() {
            self.absent(&Mention::Local(*name));
        }

        body
    }

    /// Whether the local `name` is a member of a recursive group whose check is not over, what it is defined as being its slot.
    pub(crate) fn is_recursive_member(&self, name: &Free) -> bool {
        self.typing.frames.definition_body(name).is_some_and(
            |value| matches!(&**value, Subterm::Metavar(metavar) if self.is_rec_slot(metavar.id)),
        )
    }

    /// [`Frames::refinement_of`](super::Frames::refinement_of).
    pub(crate) fn refinement_of(&self, name: &Free) -> Option<&Term> {
        self.typing.frames.refinement_of(name)
    }

    /// [`Frames::declaration_body`](super::Frames::declaration_body), and a need where the body is missing because its declaration has not finished ([`Context::absent`]): a reduction that asks for one would otherwise go stuck on a name that only has no body yet, and the attempt would be judged on a term it could have reduced.
    pub(crate) fn declaration_body(&self, name: &Global) -> Option<&Term> {
        self.asks(name, Question::Body);
        let body = self.typing.frames.declaration_body(name);
        match body {
            Some(_) => {}
            None => self.absent(&Mention::Declaration(*name)),
        }

        body
    }

    /// [`Frames::var_reduct`](super::Frames::var_reduct), and a name to unstick as [`Context::definition_body`] records one.
    pub(crate) fn var_reduct(&self, name: &Free) -> Option<&Term> {
        let reduct = self.typing.frames.var_reduct(name);
        if reduct.is_none() {
            self.absent(&Mention::Local(*name));
        }

        reduct
    }

    /// `name` has no definition to unfold to: a need where it is a declaration that has not finished ([`Context::reads_entry`]), and a name a fresh definition can unstick a reduct on ([`Caches::note_absent`](super::Caches::note_absent)).
    fn absent(&self, name: &Mention) {
        if let Mention::Declaration(declaration) = name {
            self.reads_entry(declaration);
        }
        self.typing.caches.note_absent(name);
    }

    /// [`Frames::states_scheme`](super::Frames::states_scheme).
    pub(crate) fn states_scheme(&self, name: &Global, universes: &Universes) -> bool {
        self.typing.frames.states_scheme(name, universes)
    }

    /// [`Frames::value_at`](super::Frames::value_at), and a need as [`Context::declaration_body`] records one.
    pub(crate) fn value_at(&self, name: &Global, universes: &Universes) -> Option<&Term> {
        self.asks(name, Question::Body);
        let reduct = self.typing.frames.value_at(name, universes);
        match reduct {
            Some(_) => {}
            None => self.absent(&Mention::Declaration(*name)),
        }

        reduct
    }

    /// [`Frames::member_at`](super::Frames::member_at), and a need as [`Context::declaration_body`] records one.
    pub(crate) fn member_at(&self, name: &Global, universes: &Universes) -> Option<Member> {
        self.asks(name, Question::Body);

        self.typing.frames.member_at(name, universes)
    }

    /// Record one guard's equation under every spelling it is met by — each `(key, original)` — with the refinement cache protocol run once for all of them rather than once per spelling. Each is registered under the key of an entry of the same equation the frame holds that it is one with now, where it holds one ([`Context::registered_key`]).
    pub(crate) fn refine_scrutinee_spellings(
        &mut self,
        spellings: Vec<(Term, Term)>,
        value: &Term,
    ) {
        self.typing.caches.invalidate_for_refinement();
        // One equation under every spelling: the view its spelling is settled again in withholds them all.
        let equation = self.typing.frames.next_equation();
        let of_a_loop = self.is_of_a_loop(spellings.iter().map(|(key, _)| key), value);
        for (key, original) in spellings {
            let key = self.registered_key(key, equation);
            self.typing.frames.refine_scrutinee(ScrutineeEntry {
                key,
                written: (original.clone(), value.clone()),
                original,
                value: value.clone(),
                alias: false,
                withheld: false,
                restates: false,
                said_by: self.typing.frames.innermost_number(),
                equation,
                of_a_loop,
                passed: None,
            });
        }
    }

    /// Run `register`, which records the failed test of a key a catch-all passed, and name the equation it registers by that key ([`ScrutineeEntry::passed`]).
    pub(crate) fn naming<E>(
        &mut self,
        passed: &Passed,
        register: impl FnOnce(&mut Self) -> Result<(), E>,
    ) -> Result<(), E> {
        let equation = self.typing.frames.next_equation();
        register(self)?;
        self.typing.frames.name_equation(equation, passed);

        Ok(())
    }

    pub(crate) fn has_scrutinee_refinements(&self) -> bool {
        self.typing.frames.has_scrutinee_refinements()
    }

    pub(crate) fn scrutinee_head_refined(&self, head: KeyHead) -> bool {
        self.typing.frames.scrutinee_head_refined(head)
    }

    /// The value an equation in force gives `key`, a probe as its key spells it ([`key_spelling`]): the first of the candidates in force ([`Frames::scrutinee_candidates`](super::Frames::scrutinee_candidates)) whose spelling and `key` can be held to one universe instance ([`hold_at_one_instance`]), the two read as their key spells them, so they differ in levels alone; none where no candidate can be.
    ///
    /// **The commitment is in the accessor, so no read of the store rests on an instance it has not held.** The key cannot carry this: it is computed when an arm is entered, which is before the levels in it are solved, and it is then found for as long as the arm stands. The certifier needs none of it because it is handed a zonked module, where every instance is already ground and keying on the scrutinee itself is exact ([Case equations and their key](../../../documentation/design/soundness/case-equations-and-their-key.md)). A candidate that declines commits nothing, so the next is asked as if it had not been, and one the probe is held to is the one the certifier's key meets once the levels close: no candidate before it can be one with the probe at any instance.
    ///
    /// A universe error declines. That is the direction the whole read moves in — fewer refinements fire, never more — so it can cost a reduction and never admit one.
    pub(crate) fn scrutinee_reduct(&mut self, key: &Term) -> Option<Term> {
        for (held, value) in self.typing.frames.scrutinee_candidates(key) {
            if hold_at_one_instance(self, key, &held).unwrap_or(false) {
                return Some(value);
            }
        }

        None
    }

    /// What the arms in force refine, each as a term naming the refined term's locals beside its value: each variable an arm refines, and each scrutinee equation in force under its key ([`curios_rules::Driver::refined`]).
    pub(crate) fn in_force_refinements(&self) -> Vec<(Term, Term)> {
        let frames = &self.typing.frames;
        let variables = frames
            .refined_variables()
            .into_iter()
            .map(|(name, value)| (Term::free_var(&name), value));
        let scrutinees = frames
            .scrutinee_equations_that(|_| true)
            .into_iter()
            .map(|(_, entry)| (entry.key, entry.value));

        variables.chain(scrutinees).collect()
    }

    /// [`Frames::shows_an_equation`](super::Frames::shows_an_equation).
    pub(crate) fn shows_an_equation(&self) -> bool {
        self.typing.frames.shows_an_equation()
    }

    /// The entries of the one equation the view in force withholds alone (`Frames::withheld_alone`).
    pub(crate) fn withheld_alone(&self) -> Vec<([usize; 2], &ScrutineeEntry)> {
        self.typing.frames.withheld_alone()
    }

    pub(crate) fn visible_scrutinee_entries(
        &self,
    ) -> impl Iterator<Item = (EntryName, &ScrutineeEntry)> {
        self.typing.frames.visible_scrutinee_entries()
    }

    /// Keep `on`, what a catch-all is past the constructors `named` of and records nothing of, for as long as the current frame stands.
    pub(crate) fn pass_over(&mut self, on: Term, named: Rc<[Atom]>) {
        self.typing.frames.pass_over(on, named);
    }

    /// What the catch-alls the context stands in are past constructors of, each beside which.
    pub(crate) fn passed_over(&self) -> impl Iterator<Item = &(Term, Rc<[Atom]>)> {
        self.typing.frames.passed_over()
    }

    /// [`Frames::is_key_set_aside`](super::Frames::is_key_set_aside), of `key`, a probe as its key spells it ([`key_spelling`]), a candidate being registered under `key` where the two could be held at one instance ([`may_be_at_one_instance`]). A universe error reads as two.
    pub(crate) fn is_key_set_aside(&self, key: &Term) -> bool {
        self.typing.frames.is_key_set_aside(key, |held| {
            may_be_at_one_instance(self, key, held).unwrap_or(false)
        })
    }

    /// [`Frames::reads_the_refinements_of`](super::Frames::reads_the_refinements_of): whether the refinements a lookup reads now are the ones the frames `born` register, so that a spelling reduced where the solver stands rests on nothing the metavariable's birth lacks.
    pub(crate) fn reads_the_refinements_of(&self, born: &HeldFrames) -> bool {
        self.typing.frames.reads_the_refinements_of(born)
    }

    /// Run `f`, a judgment of a metavariable, where the metavariable was born: `born` are the frames its birth holds. At once where they are the ones a lookup reads already ([`Frames::stands_on`](super::Frames::stands_on)), the common case of a term judged in the arm it was born in: the live context is then the birth's with binders and definitions added, and what is judged names none of them. Standing on the frames otherwise ([`Context::standing_on`]), so a solution's check, two answers' comparison, a bound's discharge, the solver's reading of a candidate and a goal's candidates each read the birth's guards in the frames they stood in, its definitions and its witness binders, and nothing of the arm the judgment happens to be made in.
    pub(crate) fn at_birth<R>(&mut self, born: &HeldFrames, f: impl FnOnce(&mut Self) -> R) -> R {
        match self.typing.frames.stands_on(born) {
            true => f(self),
            false => self.standing_on(born, f),
        }
    }

    /// Run `f` with the refinements of `frame` and every frame inside it withheld — the bracket a scrutinee entry's reduced spelling is settled under, so it rests only on the equations that outlive it. [`Frames::withhold_refinements_from`](super::Frames::withhold_refinements_from) carries the rule, and the caches set the live window's scoped answers aside for the bracket and hand them back where it ends ([`Caches::enter_window`](super::Caches::enter_window)). What the settlement remembers is kept under the refinements it read, for the next settlement made under them, for as long as the deepest frame it read stands ([`Frames::take_window`](super::Frames::take_window), [`Frames::begin_reads`](super::Frames::begin_reads)). Asked for by [`Context::settling`] alone: an arm's frame holds every equation in force where the arm solves a variable, so whoever reads one equation asks in that equation's view, and whoever asks outside an arm stands on the frames beneath it.
    pub(crate) fn with_refinements_withheld_from<R>(
        &mut self,
        frame: usize,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        self.in_kept_view(
            KeptView::Settlement(frame),
            |frames| frames.withhold_refinements_from(frame),
            f,
        )
    }

    /// Run `f` with every equation in view withheld and the variables its arms refine left in view: the bracket the filter in front of the entries reads in, as the certifier's reads ([`Frames::withhold_every_equation`](super::Frames::withhold_every_equation)). What it remembers is kept for the next reading under the same refined variables, as a settlement's is for the next under the same refinements.
    pub(crate) fn with_every_equation_withheld<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        self.in_kept_view(KeptView::Filter, Frames::withhold_every_equation, f)
    }

    /// Run `f` in the view `withhold` sets on the frames, starting from what the last reading of `view` remembered and keeping what this one does, for as long as the deepest frame it read stands and its footing does. The live window's scoped answers are set aside for it ([`Caches::enter_window`](super::Caches::enter_window)).
    fn in_kept_view<R>(
        &mut self,
        view: KeptView,
        withhold: impl FnOnce(&mut Frames<'s>) -> Withheld,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let plain = self.typing.asking.plain();
        let kept = self
            .typing
            .frames
            .take_window(view, plain)
            .filter(|kept| kept.stands(|footing| self.stands(footing)));
        self.typing
            .frames
            .begin_reads(kept.as_ref().map_or(0, KeptWindow::deepest_read));
        self.typing.caches.enter_window(
            Bracket::Settlement { plain },
            kept.map(KeptWindow::into_window),
        );
        let previous = withhold(&mut self.typing.frames);
        let result = f(self);
        self.typing.frames.restore_withheld_refinements(previous);
        let read = self.typing.frames.end_reads();
        if let Some(own) = self.typing.caches.leave_window() {
            let footing = self.footing(false, None, true, true);
            self.typing
                .frames
                .keep_window(view, plain, own, footing, read);
        }

        result
    }

    /// Run `f` with the entries of the one equation `equation` registered in `frame` withheld alone in the view of `height`: the bracket an entry's spelling is settled again under at a height past its own ([`Frames::withhold_equation`](super::Frames::withhold_equation)).
    pub(crate) fn with_equation_withheld<R>(
        &mut self,
        height: Height,
        frame: usize,
        equation: usize,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        self.in_unkept_view(
            |frames| frames.withhold_equation(height, frame, equation),
            f,
        )
    }

    /// Run `f` with the refinements of `frame` and every frame inside it withheld but for the equations `frame` registered before the one numbered `equation`: the bracket an entry's own spelling is settled under where its frame registered an equation before it ([`Frames::withhold_from_equation`](super::Frames::withhold_from_equation)), as the certifier withholds from an equation's position.
    pub(crate) fn with_equations_withheld_from<R>(
        &mut self,
        frame: usize,
        equation: usize,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        self.in_unkept_view(|frames| frames.withhold_from_equation(frame, equation), f)
    }

    /// Run `f` in the view `withhold` sets on the frames, the live window's scoped answers set aside for it as for any settlement ([`Caches::enter_window`](super::Caches::enter_window)), starting from nothing a settlement kept and keeping nothing: the view reads part of a frame, or all of one but an equation, so what it remembers rests on what no other settlement's view reads alike.
    fn in_unkept_view<R>(
        &mut self,
        withhold: impl FnOnce(&mut Frames<'s>) -> Withheld,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let plain = self.typing.asking.plain();
        self.typing.frames.begin_reads(0);
        self.typing
            .caches
            .enter_window(Bracket::Settlement { plain }, None);
        let previous = withhold(&mut self.typing.frames);
        let result = f(self);
        self.typing.frames.restore_withheld_refinements(previous);
        self.typing.frames.end_reads();
        self.typing.caches.leave_window();

        result
    }

    /// Run `f` in the view the spelling of `entry` is settled in at `height`, and asked about. Up to its own bound ([`Frames::own_bound`](super::Frames::own_bound)), its frame and every frame inside it are withheld, but for the equations the frame registered before the entry's ([`Context::with_equations_withheld_from`]), and where it registered none, whole ([`Context::with_refinements_withheld_from`]); past it, the entry's equation alone in the view of `height` ([`Context::with_equation_withheld`]).
    pub(crate) fn settling<R>(
        &mut self,
        entry: &EntryName,
        height: Height,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let (frame, equation) = (entry.depth(), entry.equation());
        if height > self.typing.frames.own_bound(entry) {
            self.with_equation_withheld(height, frame, equation, f)
        } else if self.typing.frames.registers_before(entry) {
            self.with_equations_withheld_from(frame, equation, f)
        } else if self.typing.frames.stands_apart(entry) {
            self.in_unkept_view(|frames| frames.withhold_refinements_from(frame), f)
        } else {
            self.with_refinements_withheld_from(frame, f)
        }
    }

    /// Run `f` in the view [`Context::settling`] gives, the equations that speak of a loop withheld besides ([`Frames::withhold_loops`](super::Frames::withhold_loops)). What is remembered there is of that view alone, and goes with it.
    pub(crate) fn settling_without_loops<R>(
        &mut self,
        entry: &EntryName,
        height: Height,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        self.settling(entry, height, |context| {
            context.in_unkept_view(Frames::withhold_loops, f)
        })
    }

    /// Whether the view in force withholds the equations that speak of a loop.
    pub(crate) fn withholds_loops(&self) -> bool {
        self.typing.frames.withholds_loops()
    }
}

/// The member among `members`, a group's each beside the local it is named by, that `term` is or applies: the one whose local stands at the head of its calls.
pub fn member_applied<'a>(
    members: &'a [(Global, Free)],
    term: &Term,
) -> Option<&'a (Global, Free)> {
    let mut head = term;
    while let Subterm::Apply(apply) = &**head {
        head = &apply.head;
    }
    let Subterm::Var(variable) = &**head else {
        return None;
    };
    let local = variable.as_free()?;

    members.iter().find(|(_, member)| member == local)
}

/// Where the lowering wrote the binder `label` states among its declaration's written binders, where it wrote one.
pub fn written_place(label: Option<&Label<WrittenPlace>>) -> Option<u32> {
    label.and_then(|label| label.place().0)
}

/// `locals`, each beside its type, so ordered that each stands behind those of them its type names, and otherwise in the order they come.
pub fn each_behind_what_it_names(locals: Vec<(Free, Term)>) -> Vec<(Free, Term)> {
    fn place(
        at: usize,
        locals: &[(Free, Term)],
        places: &HashMap<Free, usize>,
        met: &mut [bool],
        ordered: &mut Vec<(Free, Term)>,
    ) {
        if mem::replace(&mut met[at], true) {
            return;
        }
        let mut named = locals[at]
            .1
            .mentions()
            .locals()
            .filter_map(|name| places.get(name).copied())
            .collect::<Vec<_>>();
        named.sort_unstable();
        for ahead in named {
            recurse(|| place(ahead, locals, places, met, ordered));
        }
        ordered.push(locals[at].clone());
    }

    let places = locals
        .iter()
        .enumerate()
        .map(|(at, (name, _))| (*name, at))
        .collect::<HashMap<_, _>>();
    let mut met = vec![false; locals.len()];
    let mut ordered = Vec::with_capacity(locals.len());
    for at in 0..locals.len() {
        place(at, &locals, &places, &mut met, &mut ordered);
    }

    ordered
}
