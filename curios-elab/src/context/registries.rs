//! The context's doors to the registries: the declarations, concepts and witnesses a unit registers, what is known of each definition, and what a walk needs of a declaration that has not finished.

use {
    crate::{
        Answered, CallOver, Called, Classified, Context, Declared, Error, Law, Noted, Question,
        Vectors, Witness,
    },
    curios_analysis::Graded,
    curios_common::{Mount, Qualifier, RootKind, Said},
    curios_core::{
        Applications, Atom, Build, ConceptDecl, Func, Global, HeadKey, InductDecl, ParameterField,
        Sort, StructDecl, Subterm, Term, Totality, UniverseContext, Variance, WitnessKey,
        WitnessOrigin,
    },
    curios_surface::SyntaxName,
    std::collections::{BTreeMap, BTreeSet},
};

/// The family a name is a constructor of ([`Context::constructed`]): its name, its entry, and the constructor's tag, a case of that entry.
pub struct Constructed<'c> {
    pub family: Global,
    pub declaration: &'c InductDecl,
    pub tag: Atom,
}

impl<'s> Context<'s> {
    /// Offer the lemmas of the unit being elaborated to the proofs the elaborator writes from here on: its walk has elaborated the prover's vocabulary, with every declaration it reads.
    pub(crate) fn offer_lemmas(&mut self) {
        self.underway.offering = true;
    }

    /// Whether the unit's lemmas are on offer: what a trace's question about them is asked again by.
    pub(crate) fn offers_lemmas(&self) -> bool {
        self.underway.offering
    }

    /// Where `name` is written among the unit's items, where a declaration of the unit declares it.
    pub(crate) fn written_at(&self, name: &Global) -> Option<usize> {
        self.underway.places.declaration(name)
    }

    /// Whether the attempt under way may stand so far: it has read nothing unfinished, and was not cut short.
    pub(crate) fn needs_nothing(&self) -> bool {
        self.underway.needs.nothing() && !self.is_cut_short()
    }

    /// `record`, what one of this context's lookups answered for a declaration a term in hand names. Such a term names only declarations in scope, so a lookup answers none only where the attempt under way waits on a declaration it has not been handed, that one among them: [`Error::Unfinished`], which cuts the attempt short, and it is made again once the declaration is there. With nothing waited on the record is lost, which is a stop.
    pub(crate) fn in_hand<T>(&self, record: Option<T>) -> Result<T, Error> {
        match record {
            Some(record) => Ok(record),
            None if !self.needs_nothing() => Err(Error::Unfinished),
            None => panic!("a term in hand names a declaration in hand"),
        }
    }

    /// Record that the attempt under way read the declaration declaring `name` before it finished, `why` the slot whose goal read it and `None` where no goal did. The attempt is void whatever it goes on to conclude, and is made again once that declaration has elaborated: the record is what voids it, so no site that turns an error into a decision can make a void attempt count.
    pub(crate) fn need(&self, name: Global, why: Option<&WitnessOrigin>) {
        self.underway.needs.need(name, why);
    }

    /// [`Needs::first`](super::Needs::first).
    pub(crate) fn first_need(&self) -> Option<Global> {
        self.underway.needs.first()
    }

    /// What the attempt under way needed, taken: empty for an attempt that read nothing unfinished, the one whose outcome stands.
    pub(crate) fn take_needs(&mut self) -> BTreeMap<Global, Option<WitnessOrigin>> {
        self.underway.needs.take()
    }

    /// [`Needs::reads`](super::Needs::reads).
    pub(super) fn reads_entry(&self, name: &Global) {
        self.underway.needs.reads(name);
    }

    /// [`Needs::reads_kept`](super::Needs::reads_kept), of a name the unit declares or another.
    pub(super) fn reads_kept(&self, name: &Global) {
        let declared = self.underway.places.declaration(name).is_some();
        self.underway.needs.reads_kept(name, declared);
    }

    /// [`Needs::keep`](super::Needs::keep).
    pub(crate) fn keep_declaration(&mut self, names: &[Global]) {
        self.underway.needs.keep(names);
    }

    /// [`Needs::publish`](super::Needs::publish).
    pub(crate) fn published_kept(&mut self, names: &[Global]) {
        self.underway.needs.publish(names);
    }

    /// [`Needs::unpublished`](super::Needs::unpublished), of a name the unit declares.
    pub(crate) fn unpublished(&self, name: &Global) -> bool {
        self.underway.needs.unpublished(name)
    }

    /// Whether a proof the elaborator writes for the declaration being elaborated may apply `name`. A name another unit declares is applied wherever it is in scope. A name this unit declares is one of the prover's vocabulary, which the unit's walk elaborates before anything else, with every declaration it reads, and offers only from then on: so the vocabulary and what it reads are proved without it, every other declaration finds all of it elaborated, and what a declaration's proof is built from follows what the vocabulary reads, never where either is written or which of them was asked for first. A lemma that is on offer and not in scope was refused ([`Context::is_refused_lemma`]), and is applied by nothing.
    ///
    /// **A lemma of the unit is read only where the unit's lemmas are on offer.** Before that the answer is no whatever the lemma is, so what is noted is that none was on offer and nothing of the lemma: a trace asked again then waits for no lemma its elaboration did not read.
    pub(crate) fn proof_may_apply(&self, name: &Global) -> bool {
        if self.underway.places.declaration(name).is_some() {
            self.typing
                .traced
                .note(Question::Lemmas, Answered::Whether(self.underway.offering));
            if !self.underway.offering {
                return false;
            }
        }
        self.asks(name, Question::Signature);

        self.typing.frames.declared_type(name).is_some()
    }

    /// Whether `name`, which no proof may apply, is a lemma the unit declares and refused, or could not read: on offer, and not in scope.
    pub(crate) fn is_refused_lemma(&self, name: &Global) -> bool {
        let declared =
            self.underway.places.declaration(name).is_some() || self.underway.broken.contains(name);

        self.underway.offering && declared && self.typing.frames.declared_type(name).is_none()
    }

    /// Note that the search under way was denied a refused lemma: the bound it leaves open may be one that lemma proves.
    pub(crate) fn note_denied(&self) {
        self.note(Noted {
            denied: true,
            ..Noted::default()
        });
    }

    /// Note that the search under way wrote a proof its check refused, saying `checked`: the procedure's mistake, which the bound's report says where nothing else proves it.
    pub(crate) fn note_unchecked(&self, checked: Said) {
        self.note(Noted {
            unchecked: Some(checked),
            ..Noted::default()
        });
    }

    /// Add `noted` to what the search under way met.
    pub(crate) fn note(&self, noted: Noted) {
        self.underway.noted.borrow_mut().add(noted);
    }

    /// Put `noted` for what the search under way met, answering what stood before: a search begins with nothing noted, and what stood is of the one it is made inside of.
    pub(crate) fn set_noted(&self, noted: Noted) -> Noted {
        self.underway.noted.replace(noted)
    }

    /// Name the declarations a lowering could not read, and the modules one of them may have been a witness of. Their dependents are withheld from elaboration before the first item is checked, so a parse failure in one declaration reports as that declaration's and nothing else's; a goal such a witness may have answered is met as it is asked.
    pub fn set_broken(&mut self, names: BTreeSet<Global>, witnesses: BTreeSet<Qualifier>) {
        self.underway.broken = names;
        self.underway.lost_witnesses = witnesses;
    }

    /// The modules of the unit that hold an item the parser could not read that may have been a witness.
    pub(crate) fn lost_witnesses(&self) -> &BTreeSet<Qualifier> {
        &self.underway.lost_witnesses
    }

    /// The names whose declarations the parser could not read.
    pub(crate) fn broken(&self) -> &BTreeSet<Global> {
        &self.underway.broken
    }

    pub(crate) fn record_definition_totality(&mut self, name: &Global, totality: Totality) {
        self.typing
            .program
            .record_definition_totality(name, totality);
    }

    /// File what the definition `name` was judged: its totality, or, where it was given none, that its verdict waits on a goal.
    pub(crate) fn file_totality(&mut self, name: &Global, totality: Option<Totality>) {
        match totality {
            Some(totality) => self.record_definition_totality(name, totality),
            None => self.typing.program.record_waiting(name),
        }
    }

    /// [`Program::record_unfilled`](crate::Program::record_unfilled).
    pub(crate) fn record_unfilled(&mut self, name: &Global) {
        self.typing.program.record_unfilled(name);
    }

    /// [`Program::is_unfilled`](crate::Program::is_unfilled). A report's alone: it words a refusal, and decides nothing a declaration that stands would have read.
    pub(crate) fn is_unfilled(&self, name: &Global) -> bool {
        self.typing.program.is_unfilled(name)
    }

    /// [`Program::record_graded`](crate::Program::record_graded).
    pub(crate) fn record_graded(
        &mut self,
        names: impl IntoIterator<Item = Global>,
        graded: Graded,
    ) {
        self.typing.program.record_graded(names, graded);
    }

    /// [`Program::graded`](crate::Program::graded). A report's alone, as [`Self::is_unfilled`] is, and what a record keeps for one.
    pub(crate) fn graded(&self, name: &Global) -> Option<(&Graded, usize)> {
        self.typing.program.graded(name)
    }

    /// [`Program::forget_definition`](crate::Program::forget_definition).
    pub(crate) fn forget_definition(&mut self, name: &Global) {
        self.typing.program.forget_definition(name);
    }

    /// The totality of the definition `name`, which a term in hand names, for a judgment to conclude by, and `None` where its verdict waits on a goal. A name of which neither is filed is one the attempt under way waits on, or a fault of the order declarations elaborate in, told apart as [`Self::in_hand`] tells them, and is never read as total.
    pub(crate) fn definition_totality(&self, name: &Global) -> Result<Option<Totality>, Error> {
        let filed = self.filed_totality(name);
        if filed.is_none() {
            if self.typing.program.waits(name) {
                return Ok(None);
            }
            self.reads_entry(name);
        }

        self.in_hand(filed).map(Some)
    }

    /// Whether the definition `name` is shown to end. One whose verdict waits on a goal is not, nor one that has not finished, which the attempt under way is recorded to need.
    fn is_shown_to_end(&self, name: &Global) -> bool {
        let filed = self.filed_totality(name);
        if filed.is_none() && !self.typing.program.waits(name) {
            self.reads_entry(name);
        }

        filed.is_some_and(Totality::is_total)
    }

    /// Whether `term` names a loop: a definition not shown to end, a recursion of its own or one it is closed over, or one with no verdict yet. No checker unfolds such a recursion, so a term that names one may be stuck though it names no local, and an arm may know what it is ([`curios_analysis::records_case_equation`]). The certifier asks it of its own verdicts.
    ///
    /// Read off the names the term is written with: one a solved metavariable stands for is asked of the term with its solution in place.
    pub(crate) fn names_a_loop(&self, term: &Term) -> bool {
        term.mentions()
            .declarations()
            .any(|name| !self.is_shown_to_end(name))
    }

    /// The totality filed of the definition `name`, where one is: what a report looks for a definition to blame by, and one with none filed is not blamed.
    pub fn filed_totality(&self, name: &Global) -> Option<Totality> {
        self.asks(name, Question::Totality);
        self.typing.program.definition_totality(name)
    }

    pub(crate) fn record_definition_applications(
        &mut self,
        name: &Global,
        applications: Applications,
    ) {
        self.typing
            .program
            .record_definition_applications(name, applications);
    }

    /// How a definition applies its parameters ([`Program::definition_applications`](crate::Program::definition_applications)), asked of it.
    pub(crate) fn definition_applications(&self, name: &Global) -> Option<Applications> {
        self.asks(name, Question::Applications);
        self.typing.program.definition_applications(name).cloned()
    }

    /// [`Program::record_vectors`](crate::Program::record_vectors).
    pub(crate) fn record_vectors(&mut self, name: &Global, vectors: &Vectors) {
        self.typing.program.record_vectors(name, vectors);
    }

    /// File what an earlier elaboration concluded of the definition `name`, a declaration taken from a record of it: its totality, how it applies its parameters and its vectors, as its own publication filed them.
    pub(crate) fn record_classified(&mut self, name: &Global, classified: &Classified) {
        self.file_totality(name, classified.totality);
        self.record_definition_applications(name, classified.applications.clone());
        self.record_vectors(name, &classified.vectors);
        self.typing.program.record_law(name, classified.law.clone());
    }

    /// File the law the definition `name`, published here, states, where its type states one ([`Law::stated`]).
    pub(crate) fn record_law(&mut self, name: &Global) {
        let law = self
            .typing
            .frames
            .declared_type(name)
            .and_then(|type_| Law::stated(self, type_));
        self.typing.program.record_law(name, law);
    }

    /// The laws a search may apply to `over`, each beside its name: what the unit that declares the inner call's function publishes of the two, or, of an operation of the language, what the library over the compiler's own root does.
    ///
    /// **None of the unit's own functions.** Its laws are checked in an order of their own, so which of them stood when a bound was asked would decide it, and two that rest on each other would be a circle no author wrote.
    pub(crate) fn laws(&self, over: &CallOver) -> Vec<(Global, Law)> {
        if let Called::Declared(function) = over.calls().0 {
            if self.written_at(&function).is_some() {
                return Vec::new();
            }
            self.asks(&function, Question::Laws);
        }

        self.typing.program.laws(over.calls())
    }

    /// Whether a root the compiler supplies declares `name`, whose declarations are the operations of the language and the types they are over.
    pub(crate) fn is_supplied(&self, name: &Global) -> bool {
        self.mount_of(name)
            .is_some_and(|mount| mount.kind == RootKind::Internal)
    }

    /// The operation of the language, or the type of one, `name` is declared to be, handed `handed`: `None` where the compiler supplies no such declaration. Nothing is noted, what it supplies being one thing under one compiler.
    pub(crate) fn operation(&self, name: &Global, handed: &[Term]) -> Option<Term> {
        let supplied = self.typing.program.supplied(name)?;
        let operation = match &**supplied {
            Subterm::Func(Func { telescope }) if telescope.len() == handed.len() => {
                telescope.open(&handed.iter().collect::<Vec<_>>())
            }
            _ if handed.is_empty() => supplied.clone(),
            _ => return None,
        };

        matches!(&*operation, Subterm::Intrinsic(_)).then_some(operation)
    }

    /// [`Program::classified`](crate::Program::classified): read by the walk that files it, so no question is asked.
    pub(crate) fn classified(&self, name: &Global) -> Classified {
        self.typing.program.classified(name)
    }

    /// The sort `name`'s value inhabits, where it is a definition whose value is a type ([`curios_core::Definition::value_sort`]): a read of that part of the definition alone.
    pub(crate) fn definition_value_sort(&self, name: &Global) -> Option<Sort> {
        self.asks(name, Question::Sort);
        self.typing.program.definition_value_sort(name).cloned()
    }

    pub(crate) fn definition_variances(&self, name: &Global) -> Option<(&[Variance], usize)> {
        self.asks(name, Question::Variances);
        self.typing.program.definition_variances(name)
    }

    /// The vector of field `slot` of a record-valued definition, with its arity: a read of the definition's vectors, as [`Self::definition_variances`] is.
    pub(crate) fn field_variances(
        &self,
        name: &Global,
        slot: usize,
    ) -> Option<(&[Variance], usize)> {
        self.asks(name, Question::Variances);
        self.typing.program.field_variances(name, slot)
    }

    /// The field of one of its binders a definition's value is, with its arity: a read of the definition's vectors, as [`Self::definition_variances`] is.
    pub(crate) fn parameter_field(&self, name: &Global) -> Option<(ParameterField, usize)> {
        self.asks(name, Question::Variances);
        self.typing.program.parameter_field(name)
    }

    pub(crate) fn register_induct(
        &mut self,
        name: &Global,
        induct_decl: InductDecl,
    ) -> Result<(), Error> {
        self.typing.program.register_induct(name, induct_decl)
    }

    pub(crate) fn update_induct(&mut self, name: &Global, induct_decl: InductDecl) {
        self.typing.program.update_induct(name, induct_decl);
    }

    /// Take a refused declaration's inductive entry out of the registry, if it had one.
    pub(crate) fn remove_induct(&mut self, name: &Global) {
        self.typing.program.remove_induct(name);
        self.typing.caches.note_write();
    }

    /// Take a refused declaration's struct entry out of the registry, if it had one.
    pub(crate) fn remove_struct(&mut self, name: &Global) {
        self.typing.program.remove_struct(name);
        self.typing.caches.note_write();
    }

    /// Take a refused declaration's concept entry out of the registry, if it had one.
    pub(crate) fn remove_concept(&mut self, name: &Global) {
        self.typing.program.remove_concept(name);
        self.typing.caches.note_write();
    }

    /// Which payloads of the constructor `tag` of `family` its entry states are proofs, `None` where no entry states it: what the closed machine binds an arm's payloads by. No question is asked: a mark says which payloads are bound as they are written, and changes what a reduction costs and no reduct. An entry missing would leave the match stuck, and none is: a value of the family names it, and a term in hand names only formers in hand (`Publisher::publish_formers`).
    pub(crate) fn payload_proofs(&self, family: &Global, tag: &Atom) -> Option<Vec<bool>> {
        self.typing
            .program
            .induct_decl(family)
            .and_then(|declaration| declaration.payload_proofs(tag))
    }

    pub(crate) fn induct_decl(&self, name: &Global) -> Option<&InductDecl> {
        self.asks(name, Question::Induct);
        self.reads_entry(name);
        self.typing.program.induct_decl(name)
    }

    /// The family `name` is a constructor of, where it is one: the declaration `name` stands in the namespace of, by its path, held to the entry's own cases. A path alone does not say whether what stands above its last segment is a family, a concept or a module.
    pub(crate) fn constructed(&self, name: &Global) -> Option<Constructed<'_>> {
        let family = name.owner()?;
        let tag = Atom::from(name.authored()?.label());
        let declaration = self.induct_decl(&family)?;

        declaration
            .constructor(&tag)
            .is_some()
            .then_some(Constructed {
                family,
                declaration,
                tag,
            })
    }

    pub(crate) fn register_struct(
        &mut self,
        name: &Global,
        struct_decl: StructDecl,
    ) -> Result<(), Error> {
        self.typing.program.register_struct(name, struct_decl)
    }

    pub(crate) fn update_struct(&mut self, name: &Global, struct_decl: StructDecl) {
        self.typing.program.update_struct(name, struct_decl);
    }

    pub(crate) fn struct_decl(&self, name: &Global) -> Option<&StructDecl> {
        self.asks(name, Question::Struct);
        self.reads_entry(name);
        self.typing.program.struct_decl(name)
    }

    /// The structure the language names `name`, which takes no parameter, as a type. Its entry is read as the type is written, so a former a term names is in hand whoever wrote the term. Refused as an unbound name is where there is none ([`Context::unbound_name`]): the reader of a structure that was itself refused says nothing.
    pub(crate) fn named_structure(&self, name: SyntaxName) -> Result<Term, Error> {
        let name = Global::Authored(name.authored());
        match self.struct_decl(&name) {
            Some(_) => Ok(Term::struct_type(name, Vec::<Term>::new())),
            None => Err(self.unbound_name(name)),
        }
    }

    pub(crate) fn register_concept(
        &mut self,
        name: &Global,
        concept: ConceptDecl,
    ) -> Result<(), Error> {
        self.typing.program.register_concept(name, concept)
    }

    pub(crate) fn concept(&self, name: &Global) -> Option<&ConceptDecl> {
        self.asks(name, Question::Concept);
        self.reads_entry(name);
        self.typing.program.concept(name)
    }

    /// The concept `name`, read with no question noted and waiting on no declaration's elaboration: what validating the superclass graph follows its edges by. A concept a recompile keeps is read where the context publishes it, as every part of one is, so one not yet published is a need ([`Needs::reads_kept`](super::Needs::reads_kept)).
    pub(crate) fn registered_concept(&self, name: &Global) -> Option<&ConceptDecl> {
        self.reads_kept(name);
        self.typing.program.concept(name)
    }

    pub(crate) fn update_concept(&mut self, name: &Global, concept: ConceptDecl) {
        self.typing.program.update_concept(name, concept);
    }

    pub(crate) fn concepts(&self) -> &BTreeMap<Global, ConceptDecl> {
        self.typing.program.concepts()
    }

    /// Record the prefixes one seeded module's unit claims. See [`Program::mount`](crate::Program::mount).
    pub(crate) fn mount(&mut self, mounts: &[Mount]) {
        self.typing.program.mount(mounts);
    }

    pub(crate) fn mount_of_module(&self, module: &Qualifier) -> Option<&Mount> {
        self.typing.program.mount_of_module(module)
    }

    pub(crate) fn mount_of(&self, name: &Global) -> Option<&Mount> {
        self.typing.program.mount_of(name)
    }

    pub(crate) fn mount_of_head(&self, head: &HeadKey) -> Option<&Mount> {
        self.typing.program.mount_of_head(head)
    }

    pub(crate) fn mark_witness_declaration(&mut self, name: &Global) {
        self.underway.witnesses.mark(name);
    }

    pub(crate) fn is_witness_declaration(&self, name: &Global) -> bool {
        self.underway.witnesses.is_marked(name)
    }

    pub(crate) fn witness(&self, concept: &Global, key: &WitnessKey) -> Option<Witness> {
        let found = self.typing.program.witness(concept, key);
        // A witness the unit keeps is named at its key before the context publishes it, and its signature is read where the context does: the read waits for that.
        if found.is_none()
            && let Some(name) = self.typing.program.witness_name(concept, key)
        {
            self.reads_kept(&name);
        }
        let question = Question::Witness(*concept, *key);
        // Asked after the answer is in hand, and so under a second lookup only the first time a key is asked.
        if !self.typing.traced.noted(question) {
            let name = found.as_ref().map(|witness| witness.name);
            self.typing.traced.note(question, Answered::Witness(name));
        }

        found
    }

    /// [`DeclaredWitnesses::declare`](super::DeclaredWitnesses::declare).
    pub(crate) fn declare_witness(&mut self, name: Global, declared: Declared) {
        self.underway.witnesses.declare(name, declared);
    }

    /// [`DeclaredWitnesses::spelled`](super::DeclaredWitnesses::spelled).
    pub(crate) fn spelled_witness(&self, name: &Global) -> Option<Option<&(Global, WitnessKey)>> {
        self.underway.witnesses.spelled(name)
    }

    /// Take the declared witness `name` out of what a question is answered by, poisoning the key it was spelled at: it was refused or withheld, and a goal keyed there is its dependent whether or not it had registered.
    pub(crate) fn withdraw_declared_witness(&mut self, name: &Global) {
        if let Some((concept, key, module)) = self.underway.witnesses.settle(name) {
            self.underway.witnesses.poison(concept, key, module);
        }
    }

    /// Whether a witness stands under `(concept, key)`: one registered, or one the unit declares there, whether it has elaborated, was refused or is still to come. A question of membership, answered the same whichever witnesses have elaborated.
    pub(crate) fn witness_declared(&self, concept: &Global, key: &WitnessKey) -> bool {
        let declared = self.witness_stands(concept, key);
        self.typing.traced.note(
            Question::WitnessDeclared(*concept, *key),
            Answered::Whether(declared),
        );

        declared
    }

    /// What [`Context::witness_declared`] answers, noted in no trace: asked by the unit's walk, where it asks a trace's question again.
    pub(crate) fn witness_stands(&self, concept: &Global, key: &WitnessKey) -> bool {
        self.typing.program.witness_registered(concept, key)
            || self.underway.witnesses.at(concept, key).is_some()
            || self.underway.witnesses.is_poisoned(concept, key)
    }

    /// The witness [`Context::witness`] finds at `(concept, key)`, by its name and noted in no trace: asked by the unit's walk, where it asks a trace's question again.
    pub(crate) fn witness_standing(&self, concept: &Global, key: &WitnessKey) -> Option<Global> {
        self.typing.program.witness_name(concept, key)
    }

    /// The witness the unit declares at `(concept, key)` and has not finished: the one that registers there once it elaborates ([`DeclaredWitnesses::at`](super::DeclaredWitnesses::at)).
    pub(crate) fn witness_pending(&self, concept: &Global, key: &WitnessKey) -> Option<Global> {
        self.underway.witnesses.at(concept, key)
    }

    /// Whether the table's miss at `(concept, key)` is a witness the unit declares there and has not elaborated: the attempt needs it, for the goal of the slot `why` names where one asks, and is void. `false` is a miss no other declaration answers — the one being attempted registers on its signature, so a miss on its own key is its signature asking for itself.
    pub(crate) fn witness_unfinished(
        &self,
        concept: &Global,
        key: &WitnessKey,
        why: Option<&WitnessOrigin>,
    ) -> bool {
        match self.underway.witnesses.at(concept, key) {
            Some(name) if !self.underway.needs.attempts(&name) => {
                self.need(name, why);
                true
            }
            _ => false,
        }
    }

    /// Every key a witness of `concept` stands under, with the module declaring it, in key order and a key once: the registered ones, and the ones the unit declares and has not elaborated or saw refused — the raw material for reachability questions over one concept's edges (the missing-embedding chain report). In key order over them all, so the list is the same whichever witnesses have elaborated, which a recompile's have where a whole compile's have not.
    pub(crate) fn witness_keys(&self, concept: &Global) -> Vec<(WitnessKey, Qualifier)> {
        let mut listed = self
            .underway
            .witnesses
            .keys(concept)
            .map(|(key, module)| (*key, *module))
            .collect::<BTreeMap<_, _>>();
        // Where a witness is registered at a key as well, the one registered is the one that stands there.
        listed.extend(self.typing.program.witness_keys(concept));

        listed.into_iter().collect()
    }

    /// [`Program::insert_witness`](crate::Program::insert_witness), stamping the write on an actual insert — a new witness can change which pure elaborations succeed.
    pub(crate) fn insert_witness(
        &mut self,
        concept: Global,
        key: WitnessKey,
        witness: Witness,
    ) -> Option<(Global, Qualifier)> {
        let existing = self.typing.program.insert_witness(concept, key, witness);
        if existing.is_none() {
            self.typing.caches.note_write();
        }
        existing
    }

    /// [`Program::remove_witness`](crate::Program::remove_witness), stamping the write: a witness gone can change which pure elaborations succeed as much as one arriving.
    pub(crate) fn remove_witness(&mut self, name: &Global) -> Vec<(Global, WitnessKey, Qualifier)> {
        let keys = self.typing.program.remove_witness(name);
        if !keys.is_empty() {
            self.typing.caches.note_write();
        }
        keys
    }

    /// Mark `(concept, key)` as a slot a refused declaration's witness stood in — see [`DeclaredWitnesses::poison`](super::DeclaredWitnesses::poison).
    pub(crate) fn poison_witness_key(
        &mut self,
        concept: Global,
        key: WitnessKey,
        module: Qualifier,
    ) {
        self.underway.witnesses.poison(concept, key, module);
    }

    pub(crate) fn is_poisoned_witness(&self, concept: &Global, key: &WitnessKey) -> bool {
        self.underway.witnesses.is_poisoned(concept, key)
    }

    /// [`Program::update_witness_scheme`](crate::Program::update_witness_scheme), stamping the write.
    pub(crate) fn update_witness_scheme(
        &mut self,
        name: &Global,
        universe_context: UniverseContext,
        signature: Term,
    ) {
        self.typing
            .program
            .update_witness_scheme(name, universe_context, signature);
        self.typing.caches.note_write();
    }
}
