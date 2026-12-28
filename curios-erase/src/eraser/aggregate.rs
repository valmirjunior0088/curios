//! Products, structs, variants, and projections — schema registration and the construction/projection sites.
//!
//! A declaration's post-erasure shape is registered once at each assignment of the sorts it leaves open, by the form of the item that declares it at that assignment, from the opaque signature view: parameters opened as fresh abstract variables, each field classified against the preceding binders. Every other item imports what it reads of the row, off that item's erased form (the order a module's items are stored in puts it first), which a program resolves to the declaration's own: a structure's schema at its width, and an inductive's family with each constructor the item names, at its position and width. Neither says anything of a field, and a mask is read where the declaring item holds it, so an item holds of a row what it names of it. The mask is therefore fixed per declaration, so construction, matching, and projection agree on the relevant-field arithmetic at every instantiation; a kept slot whose *instantiation* is a type, or a function ending in one, is filled with its stand-in at the site instead ([`Eraser::kept_operand`]).
//!
//! Collapses: a structure left with a single relevant field, and a tuple of one field, erase to that bare field (no product, no projection); anonymous tuples share one interned schema per width.

use {
    super::{Eraser, Outcome},
    crate::{
        AtSorts, ConstructorRow, Error, FamilyRow, ProductRow, Relevance, Sorts,
        constructor_entries, emitted, open_opaque, reduced, registered_family, registered_record,
    },
    curios_cert::Reader,
    std::borrow::Cow,
};

/// A structure's row as erasure reads it: its schema, and its mask, borrowed from the item that declares the row where another item does.
pub struct StructRow<'s> {
    pub schema: Option<curios_anf::ProductId>,
    pub mask: Cow<'s, [bool]>,
}

impl StructRow<'_> {
    /// The runtime projection index of declared field `index`: the count of relevant fields before it.
    fn relevant_before(&self, index: usize) -> u32 {
        self.mask[..index].iter().filter(|&&erased| !erased).count() as u32
    }
}

impl<'s> Eraser<'s> {
    /// The memoized layout of a registered structure at the sorts `name` names it at.
    pub fn struct_row(
        &mut self,
        context: &mut Reader,
        name: AtSorts,
    ) -> Result<StructRow<'s>, Error> {
        if let Some(row) = self.environment.declared_struct_row(name) {
            return Ok(StructRow {
                schema: row.schema,
                mask: Cow::Owned(row.mask.clone()),
            });
        }
        if let Some(row) = self.imported_struct_row(name) {
            return Ok(row);
        }
        self.assert_declared_here(name);
        let sorts = self.read_at(name);
        let struct_decl = registered_record(context, &name.0).at_qualities(&sorts.qualities());
        self.in_flight.insert(name);
        let entries = context.scoped(|context| {
            let params = open_opaque(context, struct_decl.arity.clone());
            constructor_entries(self, context, struct_decl.fields_at(&params))
        });
        self.in_flight.remove(&name);
        let entries = entries?;
        let mask: Vec<bool> = entries.iter().map(|(_, erased, _)| *erased).collect();
        let relevant: Vec<curios_anf::Field> = entries
            .into_iter()
            .filter(|(_, erased, _)| !erased)
            .map(|(label, _, shape)| curios_anf::Field {
                debug_name: label,
                shape,
            })
            .collect();
        // A single relevant field is a newtype: the bare field, no schema.
        let schema = (!ProductRow::collapses(relevant.len())).then(|| {
            self.builder.product(curios_anf::ProductSchema {
                debug_name: Some(format!("{}{sorts}", name.0.faithful())),
                fields: curios_anf::ProductFields::Declared(relevant),
            })
        });
        let row = StructRow {
            schema,
            mask: Cow::Owned(mask.clone()),
        };
        self.environment
            .register_struct_row(name, ProductRow { schema, mask });
        Ok(row)
    }

    /// The family `name`'s row is erased into: a read of the family alone, which imports none of its constructors where another item declares it, and registers the row where this one does.
    pub fn induct_family(
        &mut self,
        context: &mut Reader,
        name: AtSorts,
    ) -> Result<curios_anf::FamilyId, Error> {
        if let Some(row) = self.environment.declared_induct_row(name) {
            return Ok(row.family);
        }
        if let Some(family) = self.imported_induct_family(name) {
            return Ok(family);
        }
        self.build_induct_row(context, name)?;

        Ok(self.declared_induct_row(name).family)
    }

    /// The row of `name`'s constructor at `index`: a read of the one constructor, which imports it alone where another item declares the family, and registers the row where this one does.
    pub fn induct_constructor(
        &mut self,
        context: &mut Reader,
        name: AtSorts,
        index: usize,
    ) -> Result<ConstructorRow, Error> {
        if let Some(row) = self.environment.declared_induct_row(name) {
            return Ok(row.constructors[index].clone());
        }
        if let Some(row) = self.imported_induct_constructor(name, index) {
            return Ok(row);
        }
        self.build_induct_row(context, name)?;

        Ok(self.declared_induct_row(name).constructors[index].clone())
    }

    /// What the declaration of the structure `name` says a value of it is, read off its mask where its row is registered: by this item, or by the item declaring it, read there and imported nothing of. Registered here where this item declares it and has not yet; `None` while that registration is in flight.
    pub fn struct_relevance(
        &mut self,
        context: &mut Reader,
        name: AtSorts,
    ) -> Result<Option<Relevance>, Error> {
        if self.in_flight(name) {
            return Ok(None);
        }
        if let Some(row) = self.environment.declared_struct_row(name) {
            return Ok(Some(Relevance::of(&row.mask)));
        }
        if let Some(row) = self.declaring(name).and_then(|declaring| {
            declaring
                .environment()
                .declared_struct_row((name.0, Sorts::NONE))
        }) {
            return Ok(Some(Relevance::of(&row.mask)));
        }

        Ok(Some(Relevance::of(&self.struct_row(context, name)?.mask)))
    }

    /// [`struct_relevance`](Self::struct_relevance) for each constructor of the inductive `name`, in the declaration's order. `None` while its row is being registered, which has no mask to read yet.
    pub fn constructor_relevances(
        &mut self,
        context: &mut Reader,
        name: AtSorts,
    ) -> Result<Option<Vec<Relevance>>, Error> {
        if self.pending_families.contains_key(&name) {
            return Ok(None);
        }
        let relevances = |row: &FamilyRow| {
            row.constructors
                .iter()
                .map(|constructor| Relevance::of(&constructor.mask))
                .collect::<Vec<_>>()
        };
        if let Some(row) = self.environment.declared_induct_row(name) {
            return Ok(Some(relevances(row)));
        }
        if let Some(row) = self.declaring(name).and_then(|declaring| {
            declaring
                .environment()
                .declared_induct_row((name.0, Sorts::NONE))
        }) {
            return Ok(Some(relevances(row)));
        }

        (0..registered_family(context, &name.0).constructors().len())
            .map(|index| {
                let row = self.induct_constructor(context, name, index)?;
                Ok(Relevance::of(&row.mask))
            })
            .collect::<Result<Vec<_>, Error>>()
            .map(Some)
    }

    /// The row this item has just registered for `name`.
    fn declared_induct_row(&self, name: AtSorts) -> &FamilyRow {
        self.environment
            .declared_induct_row(name)
            .expect("erase: a registered row")
    }

    /// Hold `name`, whose row is about to be registered, to be this item's own. A row another item declares is imported from it, and an item that finds none to import was erased ahead of the declaration, by a name of it nothing counts among what the item reaches ([`curios_core::Item::reaches`]): a second row registered here would be read by one half of a program and built by the other.
    fn assert_declared_here(&self, name: AtSorts) {
        let (own, _) = &self.own;
        assert!(
            name.1.is_none() && own.contains(&name.0),
            "erase: a row is registered by the item that declares it, and `{}{}` is another item's",
            name.0.faithful(),
            name.1,
        );
    }

    /// Build and register `name`'s row from its declaration, each constructor read where the walk over them stands.
    fn build_induct_row(&mut self, context: &mut Reader, name: AtSorts) -> Result<(), Error> {
        self.assert_declared_here(name);
        let sorts = self.read_at(name);
        let induct_decl = registered_family(context, &name.0).at_qualities(&sorts.qualities());
        let family = self
            .builder
            .family(Some(format!("{}{sorts}", name.0.faithful())));
        // Registered before the constructor walk, not after: classifying a field of this very inductive is the ordinary case, not an edge one.
        self.pending_families.insert(name, family);
        // A `Prop`-sorted family is proof-irrelevant, so erasure drops its inhabitants wholesale — payloads included. Classifying each payload on its own type would keep a `Type`-sorted one (`Eq`'s `refl(@z : A)` has an abstract `A`, which is neither prop nor universe), leaving a live field inside an erased proof: rebuilding the constructor would then compute that field from binders the same erasure had dropped. `Prop` structures already guarantee this by declaration — their fields must be non-informative — so this aligns inductives with them.
        let proof_family = induct_decl.result_sort().is_prop();
        let mut constructors = Vec::new();
        // In declaration order, which is runtime-tag order, each constructor read where the walk stands rather than looked up by its tag again.
        for (tag, param) in induct_decl.constructors() {
            let entries = context.scoped(|context| {
                let params = open_opaque(context, induct_decl.arity().clone());
                let telescope = param.open(&params);
                constructor_entries(self, context, telescope)
            })?;
            let entries: Vec<(Option<String>, bool, curios_anf::FieldShape)> = entries
                .into_iter()
                .map(|(label, erased, shape)| (label, erased || proof_family, shape))
                .collect();
            let mask: Vec<bool> = entries.iter().map(|(_, erased, _)| *erased).collect();
            let relevant: Vec<curios_anf::Field> = entries
                .into_iter()
                .filter(|(_, erased, _)| !erased)
                .map(|(label, _, shape)| curios_anf::Field {
                    debug_name: label,
                    shape,
                })
                .collect();
            let id = self
                .builder
                .constructor(family, Some(tag.to_string()), relevant);
            constructors.push(ConstructorRow { id, mask });
        }
        let row = FamilyRow {
            family,
            constructors,
        };
        self.environment.register_induct_row(name, row);
        Ok(())
    }

    /// The row the item declaring the structure `name` registered, as this item reads it: its schema imported at its width, the first time it is read, and its mask borrowed where that item holds it. `None` where no item in reach declares the row, which is this item declaring it.
    fn imported_struct_row(&mut self, name: AtSorts) -> Option<StructRow<'s>> {
        let declaring = self.declaring(name)?;
        let declared = declaring
            .environment()
            .declared_struct_row((name.0, Sorts::NONE))?;
        let schema = match self.environment.imported_struct_row(name) {
            Some(schema) => schema,
            None => {
                let schema = declared.schema.map(|schema| {
                    let held = declaring
                        .module()
                        .product(schema)
                        .expect("a declared row's schema is its fragment's");
                    self.builder
                        .import_product(held.debug_name.clone(), held.width())
                });
                self.environment.import_struct_row(name, schema);
                schema
            }
        };

        Some(StructRow {
            schema,
            mask: Cow::Borrowed(&declared.mask),
        })
    }

    /// The family of the inductive `name` as this item imports it, of as many constructors as its declaration has, imported the first time it is read. `None` where no item in reach declares the row, which is this item declaring it.
    fn imported_induct_family(&mut self, name: AtSorts) -> Option<curios_anf::FamilyId> {
        if let Some(row) = self.environment.imported_induct_row(name) {
            return Some(row.family);
        }
        let declaring = self.declaring(name)?;
        let declared = declaring
            .environment()
            .declared_induct_row((name.0, Sorts::NONE))?;
        let family = self.builder.import_family(
            declaring
                .module()
                .family(declared.family)
                .expect("a declared row's family is its fragment's")
                .debug_name
                .clone(),
            declared.constructors.len(),
        );
        self.environment.import_induct_family(name, family);

        Some(family)
    }

    /// The constructor at `index` of the inductive `name` as this item imports it: at its position and width, imported the first time it is read, under the declaration's mask.
    fn imported_induct_constructor(
        &mut self,
        name: AtSorts,
        index: usize,
    ) -> Option<ConstructorRow> {
        let family = self.imported_induct_family(name)?;
        let declaring = self.declaring(name)?;
        let declared = &declaring
            .environment()
            .declared_induct_row((name.0, Sorts::NONE))?
            .constructors[index];
        let imported = self
            .environment
            .imported_induct_row(name)
            .and_then(|row| row.constructors.get(&index).copied());
        let id = match imported {
            Some(id) => id,
            None => {
                let held = declaring
                    .module()
                    .constructor(declared.id)
                    .expect("a declared row's constructor is its fragment's");
                let id = self.builder.import_constructor(
                    family,
                    index,
                    held.debug_name.clone(),
                    held.width(),
                );
                self.environment.import_induct_constructor(name, index, id);
                id
            }
        };

        Some(ConstructorRow {
            id,
            mask: declared.mask.clone(),
        })
    }

    /// Whether `name`'s structure row is being registered right now — see [`Eraser::in_flight`].
    pub fn in_flight(&self, name: AtSorts) -> bool {
        self.in_flight.contains(&name)
    }

    /// The family identity of a registered inductive, minting its row if this is the first reference.
    pub fn family_identity(
        &mut self,
        context: &mut Reader,
        name: AtSorts,
    ) -> Result<curios_anf::FamilyId, Error> {
        if let Some(&family) = self.pending_families.get(&name) {
            return Ok(family);
        }
        self.induct_family(context, name)
    }

    /// The interned anonymous product schema of the given width.
    pub fn tuple_schema(&mut self, width: usize) -> curios_anf::ProductId {
        if let Some(schema) = self.environment.tuple_schema(width) {
            return schema;
        }
        // An anonymous tuple's row is written with no type information at hand, so it states its width and no shape.
        let schema = self.builder.product(curios_anf::ProductSchema {
            debug_name: None,
            fields: curios_anf::ProductFields::Shared(width),
        });
        self.environment.register_tuple_schema(width, schema);
        schema
    }

    /// Lower a tuple against its checked tuple type. Every field has its slot, a proof or a type there as the stand-in, and a tuple of one field is that field: its width is its telescope's length, which [`erase_proj`](Self::erase_proj) reads back.
    pub fn erase_tuple(
        &mut self,
        context: &mut Reader,
        tuple: &curios_core::Tuple,
        expected: &curios_core::Term,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        let telescope = match curios_core::Term::unwrap_or_clone(reduced(context, expected)?) {
            curios_core::Subterm::TupleType(curios_core::TupleType { telescope }) => telescope,
            _ => unreachable!("erase: tuple checked against non-tuple type"),
        };
        assert_eq!(
            tuple.fields.len(),
            telescope.len(),
            "erase: tuple width disagrees with the tuple type",
        );

        // An anonymous tuple has no declaration, and the type it is built at is one of the several it is read at: a field one reads as a proof or a type, another reads as a variable. So no field is dropped, and construction and projection agree on the one thing every reading has, the telescope's length.
        let atoms = match self.slots(context, telescope, &tuple.fields)? {
            Ok(atoms) => atoms,
            Err(diverged) => return Ok(diverged),
        };

        if ProductRow::collapses(atoms.len()) {
            return Ok(Outcome::Emitted(
                atoms.into_iter().next().expect("one field"),
            ));
        }
        let schema = self.tuple_schema(atoms.len());
        Ok(self.bind(
            hint,
            curios_anf::Rhs::Product {
                schema,
                fields: atoms,
            },
        ))
    }

    /// Lower a struct value: a newtype is its bare field; anything else is a product over the declaration's schema.
    pub fn erase_struct(
        &mut self,
        context: &mut Reader,
        value: &curios_core::Struct,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        let row = self.struct_row(
            context,
            self.named(value.name, Sorts::of(&value.universes.qualities)),
        )?;
        let telescope = registered_record(context, &value.name)
            .at(&value.universes)
            .fields_at(&value.params)?;
        let atoms = match self.masked_fields(context, &row.mask, telescope, &value.fields)? {
            Ok(atoms) => atoms,
            Err(diverged) => return Ok(diverged),
        };
        match row.schema {
            None => Ok(Outcome::Emitted(
                atoms.into_iter().next().expect("a newtype's one field"),
            )),
            Some(schema) => Ok(self.bind(
                hint,
                curios_anf::Rhs::Product {
                    schema,
                    fields: atoms,
                },
            )),
        }
    }

    /// Lower a constructor value to a schema-carrying `Construct`; the discriminant is the constructor's registry position, which the declaring item's family lists it at and an importing item's import states.
    pub fn erase_variant(
        &mut self,
        context: &mut Reader,
        variant: &curios_core::Variant,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        let index = registered_family(context, &variant.name)
            .constructor_index(&variant.tag)
            .expect("erase: constructor tag registered with its inductive");
        let constructor = self.induct_constructor(
            context,
            self.named(variant.name, Sorts::of(&variant.universes.qualities)),
            index,
        )?;
        // The one constructor this value is built with, instantiated alone: a family of many cases is erased a construction at a time in its constructor's size.
        let telescope = registered_family(context, &variant.name)
            .at(&variant.universes)
            .constructor(&variant.tag)
            .expect("erase: constructor tag registered with its inductive")?
            .open(&variant.params);
        let mask = constructor.mask.clone();
        let id = constructor.id;
        let atoms = match self.masked_fields(context, &mask, telescope, &variant.payload)? {
            Ok(atoms) => atoms,
            Err(diverged) => return Ok(diverged),
        };
        Ok(self.bind(
            hint,
            curios_anf::Rhs::Construct {
                constructor: id,
                fields: atoms,
            },
        ))
    }

    /// Lower a projection: by relevant-field arithmetic out of a structure, whose declaration says which fields it keeps, and by position out of an anonymous tuple, which keeps them all. A head left with a single field already *is* that field, so the projection vanishes.
    pub fn erase_proj(
        &mut self,
        context: &mut Reader,
        proj: &curios_core::Proj,
        expected: &curios_core::Term,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        let curios_core::Proj { head, field } = proj;
        let index = field.slot();

        let head_type = self.type_of(context, head)?;
        let head_type = reduced(context, &head_type)?;

        // A tuple keeps every field, so its slot is the field's index; a structure's is the count of relevant fields before it.
        let (schema, field) = match &*head_type {
            curios_core::Subterm::TupleType(curios_core::TupleType { telescope }) => {
                let width = telescope.len();
                assert!(index < width, "erase: projection out of range");
                let schema = (!ProductRow::collapses(width)).then(|| self.tuple_schema(width));
                (schema, index as u32)
            }
            curios_core::Subterm::StructType(curios_core::StructType {
                name, universes, ..
            }) => {
                let row =
                    self.struct_row(context, self.named(*name, Sorts::of(&universes.qualities)))?;
                assert!(
                    !row.mask[index],
                    "erase: a field the declaration drops is a proof or a type, read by no value"
                );
                (row.schema, row.relevant_before(index))
            }
            _ => unreachable!("erase: projected a non-tuple/struct"),
        };

        match schema {
            // The head collapsed to its single relevant field.
            None => self.walk(context, head, &head_type, hint),
            Some(schema) => {
                let product = emitted!(self.walk(context, head, &head_type, None)?);
                self.bind_stated(
                    context,
                    hint,
                    curios_anf::Rhs::Project {
                        schema,
                        product,
                        field,
                    },
                    expected,
                )
            }
        }
    }
}
