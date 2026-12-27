//! The program-wide declaration stores: flat, monotonic facts about the module being elaborated.
//!
//! Everything here is registry state — inductive, struct, and concept declarations, the witness table, and per-definition totality verdicts and variance vectors. None of it is lexically scoped: `enter_frame`/`leave_frame` never touch these stores, and entries are only ever added or refined in place, never popped — except a refused declaration's, which the item loop takes out whole (`remove_induct` and its siblings, `remove_witness`, `forget_definition`) so nothing a later item reads was written by an item that failed. The writes that must reach the cache stamps (`insert_witness`, `update_witness_scheme`, the removals) are stamped by the `Context` façade, which alone holds the [`Caches`](super::Caches).

use {
    crate::{Cause, Classified, Error, Established, Vectors, Witness},
    curios_common::{Mount, Qualifier},
    curios_core::{
        Applications, ConceptDecl, FuncType, Global, HeadKey, InductDecl, ParameterField, Sort,
        StructDecl, Subterm, Term, Totality, UniverseContext, Variance, WitnessKey,
    },
    std::collections::{BTreeMap, BTreeSet},
};

/// The declaration registries and the witness table. `Context` holds exactly one of these.
#[derive(Debug, Default)]
pub struct Program<'s> {
    /// The units in scope: asked where these stores hold nothing under a name, and never written.
    scope: Option<&'s Established<'s>>,
    /// Inductive declarations, keyed by the type's qualified name ("Result").
    induct_decls: BTreeMap<Global, InductDecl>,
    /// Struct declarations, keyed the same way. Consulted by `elaborate_struct`/`elaborate_proj`/`erase`.
    struct_decls: BTreeMap<Global, StructDecl>,
    /// Concept declarations, keyed by the concept's qualified name (`struct_decls` also holds each concept's record entry; this adds the resolution metadata).
    concepts: BTreeMap<Global, ConceptDecl>,
    /// The program-wide witness table: one witness per (concept, parameter-head tuple) key — global coherence, checked at registration.
    witness_table: BTreeMap<(Global, WitnessKey), Witness>,
    /// Each definition's totality: recorded as it is defined, for the rest of its own declaration to read, and again over its final terms as its item is published, which is the verdict every other declaration reads and the unit files ([`Classified`]). Kept here so a definition whose recursion does not descend is withheld before another declaration reads it, and a refusal can name it.
    totality: BTreeMap<Global, Totality>,
    /// The definitions of the unit whose verdict waits on a goal: each published by its type alone, and each that reads one of these and nothing filed not to be total.
    waiting: BTreeSet<Global>,
    /// The definitions of the unit published by their types alone, each holding a written goal: bound to nothing, so nothing unfolds one, which a refusal that rests on one says.
    unfilled: BTreeSet<Global>,
    /// Why each definition of the unit is not total, where elaboration found why ([`Cause`]), filed beside its verdict as its item is published.
    causes: BTreeMap<Global, Cause>,
    /// How each definition of the unit applies its parameters, where it applies one every use of which is seen.
    applications: BTreeMap<Global, Applications>,
    /// Each finished definition's variance vector with how many arguments one spine applies it in full by, kept for a definition irrelevant in some level: any other is compared level by level, which is what a name with no entry answers.
    variances: BTreeMap<Global, (Vec<Variance>, usize)>,
    /// Each finished record-valued definition's field vectors with its arity, kept for a definition one of whose fields is irrelevant in some level: a projection of any other is read by the definition's own vector, which is what a name with no entry answers.
    field_variances: BTreeMap<Global, (Vec<Vec<Variance>>, usize)>,
    /// Each finished definition whose value is a field of one of its binders, with which and its arity ([`Vectors::parameter_field`]).
    parameter_fields: BTreeMap<Global, (ParameterField, usize)>,
    /// Each finished definition whose value is a type, with the sort the value inhabits ([`curios_core::Definition::value_sort`]).
    value_sorts: BTreeMap<Global, Sort>,
    /// Every prefix this compilation mounts — the scope's, then the unit's own. Accumulated as each module is seeded, from the `mounts` that module carries, so the elaborator answers a privilege question out of what was actually mounted rather than out of a stamp copied onto each declaration.
    mounts: Vec<Mount>,
}

impl<'s> Program<'s> {
    pub fn new() -> Self {
        Self::default()
    }

    /// Read through to `scope` where these stores hold nothing under a name.
    pub fn read_through(&mut self, scope: &'s Established<'s>) {
        self.scope = Some(scope);
    }

    /// Record a new inductive declaration's metadata. Called once per `induct` declaration, where its item is elaborated whole or a kept one is published. Errs with `DuplicateInduct` (leaving the existing entry untouched) if `name` is already registered — the registry is shared across every root elaborated into this context, so a collision is rejected rather than silently overwriting a prior root's declaration. A registered entry is rebuilt through [`Program::update_induct`] instead.
    pub fn register_induct(&mut self, name: &Global, induct_decl: InductDecl) -> Result<(), Error> {
        if self.induct_decl(name).is_some() {
            return Err(Error::duplicate_induct(*name));
        }
        self.induct_decls.insert(*name, induct_decl);
        Ok(())
    }

    /// Overwrite an already-registered inductive's metadata with the entry rebuilt — called as its declaration finishes, where the entry is stamped at its item's universes, given its vectors and published, to refine the same declaration's own entry, not to register a new one, so unlike [`Program::register_induct`] this always overwrites. Panics if `name` has no prior entry — every caller is expected to have checked [`Program::induct_decl`] first (a construction bug otherwise, not a user-facing case).
    pub fn update_induct(&mut self, name: &Global, induct_decl: InductDecl) {
        assert!(
            self.induct_decls.contains_key(name),
            "update_induct: '{}' is not already registered",
            name.faithful()
        );
        self.induct_decls.insert(*name, induct_decl);
    }

    /// Look up an inductive declaration by the type's qualified name.
    pub fn induct_decl(&self, name: &Global) -> Option<&InductDecl> {
        self.induct_decls
            .get(name)
            .or_else(|| self.scope?.induct_decl(name))
    }

    /// Take `name`'s inductive entry out, if it has one — a refused declaration's, or a withheld one's. Nothing elaborated against a removed entry survives it: the item that declared it is out, and every item that could reach it is withheld.
    pub fn remove_induct(&mut self, name: &Global) {
        self.induct_decls.remove(name);
    }

    /// Record a new struct declaration's metadata. Called once per record a `struct` or a `concept` declares, where its item is elaborated whole or a kept one is published. Errs with `DuplicateStruct` (leaving the existing entry untouched) if `name` is already registered — the registry is shared across every root elaborated into this context, so a collision is rejected rather than silently overwriting a prior root's declaration. A registered entry is rebuilt through [`Program::update_struct`] instead.
    pub fn register_struct(&mut self, name: &Global, struct_decl: StructDecl) -> Result<(), Error> {
        if self.struct_decl(name).is_some() {
            return Err(Error::duplicate_struct(*name));
        }
        self.struct_decls.insert(*name, struct_decl);
        Ok(())
    }

    /// Overwrite an already-registered struct's metadata with the entry rebuilt — called as its declaration finishes, where the entry is stamped at its item's universes, given its vectors and published, to refine the same declaration's own entry, not to register a new one, so unlike [`Program::register_struct`] this always overwrites. Panics if `name` has no prior entry — every caller is expected to have checked [`Program::struct_decl`] first (a construction bug otherwise, not a user-facing case).
    pub fn update_struct(&mut self, name: &Global, struct_decl: StructDecl) {
        assert!(
            self.struct_decls.contains_key(name),
            "update_struct: '{}' is not already registered",
            name.faithful()
        );
        self.struct_decls.insert(*name, struct_decl);
    }

    /// Look up a struct declaration by the type's qualified name.
    pub fn struct_decl(&self, name: &Global) -> Option<&StructDecl> {
        self.struct_decls
            .get(name)
            .or_else(|| self.scope?.struct_decl(name))
    }

    /// Take `name`'s struct entry out, if it has one — see [`Program::remove_induct`].
    pub fn remove_struct(&mut self, name: &Global) {
        self.struct_decls.remove(name);
    }

    /// Record a new concept declaration's resolution metadata (its record shape is registered separately, as an ordinary structure). Called once per `concept` declaration when a module's registries are seeded. Errs with `DuplicateConcept` (leaving the existing entry untouched) if `name` is already registered — the registry is shared across every root elaborated into this context, so a collision is rejected rather than silently overwriting a prior root's declaration.
    pub fn register_concept(&mut self, name: &Global, concept: ConceptDecl) -> Result<(), Error> {
        if self.concept(name).is_some() {
            return Err(Error::duplicate_concept(*name));
        }
        self.concepts.insert(*name, concept);
        Ok(())
    }

    /// Look up a concept by its qualified name.
    pub fn concept(&self, name: &Global) -> Option<&ConceptDecl> {
        self.concepts
            .get(name)
            .or_else(|| self.scope?.concept(name))
    }

    pub fn update_concept(&mut self, name: &Global, concept: ConceptDecl) {
        assert!(
            self.concepts.contains_key(name),
            "update_concept: '{}' is not already registered",
            name.faithful()
        );
        self.concepts.insert(*name, concept);
    }

    /// The concepts the unit registers, for validation at seed time (superclass acyclicity): a unit in scope validated its own where it was compiled.
    pub fn concepts(&self) -> &BTreeMap<Global, ConceptDecl> {
        &self.concepts
    }

    /// Take `name`'s concept entry out, if it has one — see [`Program::remove_induct`].
    pub fn remove_concept(&mut self, name: &Global) {
        self.concepts.remove(name);
    }

    /// Record the prefixes one seeded module's unit claims. Called once per module as it enters the context — the scope's, then the unit's own.
    pub fn mount(&mut self, mounts: &[Mount]) {
        for mount in mounts {
            if !self.mounts.contains(mount) {
                self.mounts.push(mount.clone());
            }
        }
    }

    /// The mount owning `name`, or `None` for a name no mounted prefix claims — an anonymous witness above all, whose declaring module is carried separately.
    pub fn mount_of(&self, name: &Global) -> Option<&Mount> {
        match name {
            Global::Authored(qualifier) => Mount::owning(&self.mounts, qualifier),
            Global::Witness(_) => None,
        }
    }

    /// The mount owning one witness key's rigid head, or `None` for an intrinsic head, which is never user-declarable, and for a tuple shape, which no module declares. Consulted by the orphan-rule check in `register_witness`.
    ///
    /// A tuple key therefore contributes nothing to ownership, and the orphan rule reads, for one: such a witness is declared where its concept is declared. That is the standing an intrinsic former already has, and it is what makes the standard library's arity ceiling a promise — two independent packages each declaring `Show({Nat, Nat})` would collide at link with neither in the wrong. A function type is not keyed at all, so it never reaches this question ([Concepts resolve with global coherence](../../../documentation/design/surface/concepts-resolve-with-global-coherence.md) records why).
    ///
    /// `None` is not "unknown" — it is "claimed by no authored mount", which no declaring mount can equal: an ordinary consumer never *matches* it, it only ever fails to.
    pub fn mount_of_head(&self, head: &HeadKey) -> Option<&Mount> {
        match head {
            HeadKey::Nominal(name) => self.mount_of(name),
            _ => None,
        }
    }

    /// The witness registered under `(concept, key)`, if any: the unit's own, or the one a unit in scope declares there, made of its definition's own type and universe context and the module its unit declares it in.
    pub fn witness(&self, concept: &Global, key: &WitnessKey) -> Option<Witness> {
        if let Some(witness) = self.witness_table.get(&(*concept, *key)) {
            return Some(witness.clone());
        }
        let scope = self.scope?;
        let name = scope.witness(concept, key)?;
        let defined = scope.definition(&name)?;

        Some(Witness {
            name,
            module: scope.island(&name)?,
            universe_context: defined.universe_context.clone(),
            signature: defined.type_.clone(),
        })
    }

    /// The name of the witness registered under `(concept, key)`, the unit's own or the one a unit in scope declares there: [`Program::witness`] without the witness made.
    pub fn witness_name(&self, concept: &Global, key: &WitnessKey) -> Option<Global> {
        match self.witness_table.get(&(*concept, *key)) {
            Some(witness) => Some(witness.name),
            None => self.scope?.witness(concept, key),
        }
    }

    /// The module `name` is declared in, where a unit in scope declares it (`Established::island`).
    pub fn island_in_scope(&self, name: &Global) -> Option<Qualifier> {
        self.scope?.island(name)
    }

    /// The names declared beside `name` in its module, where a unit in scope declares it (`Established::beside`).
    pub fn beside_in_scope(&self, name: &Global) -> Vec<Global> {
        self.scope.map_or_else(Vec::new, |scope| scope.beside(name))
    }

    /// Whether a witness is registered under `(concept, key)`, the unit's own or a unit's in scope.
    pub fn witness_registered(&self, concept: &Global, key: &WitnessKey) -> bool {
        self.witness_table.contains_key(&(*concept, *key))
            || self
                .scope
                .is_some_and(|scope| scope.witness(concept, key).is_some())
    }

    /// Every key a witness of `concept` is registered under, with the module declaring it, in key order — the raw material for reachability questions over one concept's edges (the missing-embedding chain report).
    pub fn witness_keys(&self, concept: &Global) -> Vec<(WitnessKey, Qualifier)> {
        let own = self
            .witness_table
            .iter()
            .filter(|((registered, _), _)| registered == concept)
            .map(|((_, key), witness)| (*key, witness.module));
        let scope = self
            .scope
            .into_iter()
            .flat_map(|scope| scope.witnesses())
            .filter(|(registered, _, _)| registered == concept)
            .filter_map(|(_, key, name)| match name {
                Global::Witness(id) => Some((key, *id.module())),
                Global::Authored(_) => None,
            });
        let mut keys = own.chain(scope).collect::<Vec<_>>();
        keys.sort_by_key(|(key, _)| *key);

        keys
    }

    /// Insert a witness under its key, returning the previous occupant and its declaring module on a collision (the caller reports `DuplicateWitness`, which names the modules and is placed by the witnesses): the unit's own, or the one a unit in scope declares there. The witness itself standing there is no collision: a baseline names a witness a recompile keeps at its key before the context publishes it. The façade stamps the write on an actual insert.
    pub fn insert_witness(
        &mut self,
        concept: Global,
        key: WitnessKey,
        witness: Witness,
    ) -> Option<(Global, Qualifier)> {
        if let Some(existing) = self.witness_table.get(&(concept, key)) {
            return Some((existing.name, existing.module));
        }
        if let Some(standing @ Global::Witness(id)) =
            self.scope.and_then(|scope| scope.witness(&concept, &key))
            && standing != witness.name
        {
            return Some((standing, *id.module()));
        }
        self.witness_table.insert((concept, key), witness);

        None
    }

    /// Take every table entry the witness `name` holds, handing back the keys it stood under, each with the module declaring it — what a refused declaration's registration leaves behind, for the caller to poison. A witness registers before its body elaborates, so a refused one may well be in the table.
    pub fn remove_witness(&mut self, name: &Global) -> Vec<(Global, WitnessKey, Qualifier)> {
        let keys = self
            .witness_table
            .iter()
            .filter(|(_, witness)| witness.name == *name)
            .map(|((concept, key), witness)| (*concept, *key, witness.module))
            .collect::<Vec<_>>();
        for (concept, key, _) in &keys {
            self.witness_table.remove(&(*concept, *key));
        }

        keys
    }

    /// Rewrite a registered witness's generalized scheme once its signature finalizes. Panics if `name` was never registered. The façade stamps the write.
    pub fn update_witness_scheme(
        &mut self,
        name: &Global,
        universe_context: UniverseContext,
        signature: Term,
    ) {
        let witness = self
            .witness_table
            .values_mut()
            .find(|witness| witness.name == *name)
            .unwrap_or_else(|| panic!("witness '{}' was not registered", name.faithful()));
        witness.universe_context = universe_context;
        witness.signature = signature;
    }

    /// Record a definition's totality the moment it is defined.
    ///
    /// A declaration elaborates after what it reads, so everything a definition mentions outside its own group is already classified and one pass per definition suffices.
    pub fn record_definition_totality(&mut self, name: &Global, totality: Totality) {
        self.unfilled.remove(name);
        self.waiting.remove(name);
        self.totality.insert(*name, totality);
    }

    /// Record that the verdict of `name` waits on a goal, and take out the totality recorded as it was defined.
    pub fn record_waiting(&mut self, name: &Global) {
        self.totality.remove(name);
        self.waiting.insert(*name);
    }

    /// Whether the verdict of `name` waits on a goal.
    pub fn waits(&self, name: &Global) -> bool {
        self.waiting.contains(name)
    }

    /// Record that `name` is published by its type alone, a goal standing in it, so its verdict waits on the goal ([`Self::record_waiting`]).
    pub fn record_unfilled(&mut self, name: &Global) {
        self.record_waiting(name);
        self.unfilled.insert(*name);
    }

    /// Whether `name` is published by its type alone, a goal standing in it.
    pub fn is_unfilled(&self, name: &Global) -> bool {
        self.unfilled.contains(name)
    }

    /// Take out everything recorded of the definition `name`: what an attempt that is undone leaves, since the next records nothing where it concludes nothing.
    pub fn forget_definition(&mut self, name: &Global) {
        self.totality.remove(name);
        self.unfilled.remove(name);
        self.waiting.remove(name);
        self.causes.remove(name);
        self.applications.remove(name);
        self.variances.remove(name);
        self.field_variances.remove(name);
        self.parameter_fields.remove(name);
        self.value_sorts.remove(name);
    }

    /// Record why a definition is not total as its item is classified, or take out what an earlier elaboration of the name left where nothing is concluded.
    pub fn record_definition_cause(&mut self, name: &Global, cause: Option<Cause>) {
        match cause {
            Some(cause) => {
                self.causes.insert(*name, cause);
            }
            None => {
                self.causes.remove(name);
            }
        }
    }

    /// Record how a definition applies its parameters the moment its group is classified, where it applies one every use of which is seen.
    pub fn record_definition_applications(&mut self, name: &Global, applications: Applications) {
        match applications.states_nothing() {
            true => {
                self.applications.remove(name);
            }
            false => {
                self.applications.insert(*name, applications);
            }
        }
    }

    /// File the vectors read off the finished definition `name` of type `type_`, its own and its fields', for conversion's level alignment: with the length of its type's outer telescope, which is the one spine that applies it in full.
    pub fn record_vectors(&mut self, name: &Global, type_: &Term, vectors: &Vectors) {
        let arity = match &**type_ {
            Subterm::FuncType(FuncType { telescope, .. }) => telescope.len(),
            _ => 0,
        };
        self.record_definition_variances(name, &vectors.variances, arity);
        self.record_field_variances(name, &vectors.field_variances, arity);
        self.record_parameter_field(name, vectors.parameter_field, arity);
    }

    /// What this unit's elaboration concluded of its definition `name`: the totality recorded of it as it was published, or none where its verdict waits on a goal, and each of its vectors that says something.
    pub fn classified(&self, name: &Global) -> Classified {
        Classified {
            totality: match self.waits(name) {
                true => None,
                false => Some(
                    self.totality
                        .get(name)
                        .copied()
                        .expect("a declaration the unit made was classified as it was published"),
                ),
            },
            applications: self.applications.get(name).cloned().unwrap_or_default(),
            vectors: Vectors {
                variances: self
                    .variances
                    .get(name)
                    .map(|(variances, _)| variances.clone())
                    .unwrap_or_default(),
                field_variances: self
                    .field_variances
                    .get(name)
                    .map(|(fields, _)| fields.clone())
                    .unwrap_or_default(),
                parameter_field: self.parameter_fields.get(name).map(|(field, _)| *field),
            },
            cause: self.causes.get(name).cloned().map(Box::new),
        }
    }

    /// File a finished definition's vector, replacing what an earlier elaboration of the name left.
    fn record_definition_variances(&mut self, name: &Global, variances: &[Variance], arity: usize) {
        match variances.contains(&Variance::Irrelevant) {
            true => self.variances.insert(*name, (variances.to_vec(), arity)),
            false => self.variances.remove(name),
        };
    }

    /// The vector of a definition irrelevant in some level, with its arity.
    pub fn definition_variances(&self, name: &Global) -> Option<(&[Variance], usize)> {
        self.variances
            .get(name)
            .map(|(variances, arity)| (variances.as_slice(), *arity))
            .or_else(|| self.scope?.definition(name)?.irrelevance())
    }

    /// File a finished definition's field vectors, replacing what an earlier elaboration of the name left.
    fn record_field_variances(&mut self, name: &Global, fields: &[Vec<Variance>], arity: usize) {
        match fields
            .iter()
            .flatten()
            .any(|variance| *variance == Variance::Irrelevant)
        {
            true => self.field_variances.insert(*name, (fields.to_vec(), arity)),
            false => self.field_variances.remove(name),
        };
    }

    /// The vector of field `slot` of a definition one of whose fields is irrelevant in some level, with its arity.
    pub fn field_variances(&self, name: &Global, slot: usize) -> Option<(&[Variance], usize)> {
        match self.field_variances.get(name) {
            Some((fields, arity)) => Some((fields.get(slot)?.as_slice(), *arity)),
            None => self.scope?.definition(name)?.field_irrelevance(slot),
        }
    }

    /// File which of a finished definition's binders its value is a field of, replacing what an earlier elaboration of the name left.
    fn record_parameter_field(
        &mut self,
        name: &Global,
        field: Option<ParameterField>,
        arity: usize,
    ) {
        match field {
            Some(field) => self.parameter_fields.insert(*name, (field, arity)),
            None => self.parameter_fields.remove(name),
        };
    }

    /// The field of one of its binders a definition's value is, with its arity.
    pub fn parameter_field(&self, name: &Global) -> Option<(ParameterField, usize)> {
        match self.parameter_fields.get(name) {
            Some(filed) => Some(*filed),
            None => self.scope?.definition(name)?.parameter_field(),
        }
    }

    /// File the sort a finished definition's value inhabits, where its value is a type, replacing what an earlier elaboration of the name left.
    pub fn record_definition_value_sort(&mut self, name: &Global, sort: Option<&Sort>) {
        match sort {
            Some(sort) => self.value_sorts.insert(*name, sort.clone()),
            None => self.value_sorts.remove(name),
        };
    }

    /// The sort a definition's value inhabits, where it files one: this unit's, then a unit's in scope.
    pub fn definition_value_sort(&self, name: &Global) -> Option<&Sort> {
        self.value_sorts
            .get(name)
            .or_else(|| self.scope?.definition(name)?.value_sort)
    }

    /// How a definition applies its parameters, as this unit or the unit in scope declaring it filed it: `None` where nothing is filed.
    pub fn definition_applications(&self, name: &Global) -> Option<&Applications> {
        self.applications
            .get(name)
            .or_else(|| self.scope?.definition(name)?.applications)
    }

    /// Why a definition is not total, as this unit or the unit in scope declaring it filed it: `None` where nothing is filed.
    pub fn definition_cause(&self, name: &Global) -> Option<&Cause> {
        self.causes
            .get(name)
            .or_else(|| self.scope?.definition(name)?.cause)
    }

    /// The totality filed of a definition, or `None` where none is: a member of the group being elaborated, which is judged with its group, or a definition whose verdict waits on a goal ([`Self::waits`]).
    pub fn definition_totality(&self, name: &Global) -> Option<Totality> {
        self.totality
            .get(name)
            .copied()
            .or_else(|| Some(self.scope?.definition(name)?.totality))
    }
}
