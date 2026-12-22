//! How a nominal shape becomes a CPS heap type: the encoding each variant family gets, the slot every field lands in, and the row identity that names it.
//!
//! One question, asked from every construction site and every match arm, whose answer has to be the same each time — so it is computed once per family or schema and memoized. [`lay_out`] is the packing rule the answers are built from: slots grouped by carrier rather than by field position, so two writers agreeing on a carrier share its slots and only a disagreement costs width.

use {curios_num::Natural, std::collections::BTreeMap};

/// How a variant family is encoded at runtime, decided per family from its registered schema alone — see [`Layout::family_encoding`].
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum FamilyEncoding {
    /// Every constructor a tagged tuple `(tag, payload…)` — the general encoding.
    Tagged,
    /// A single-constructor family: nothing ever needs discriminating, so it encodes as the struct with the same relevant row would — one payload is the bare value, several are an untagged tuple, none is the `Nat` zero — and a match on it never dispatches.
    Collapsed,
    /// A multi-constructor family whose one immediate-unary or number-unary constructor rides as its bare payload; every other constructor keeps its tagged tuple. Discrimination is an `IsImmediate` test — the payload is an i31 or the boxed magnitude of a `Nat` or `Int`, and every other constructor a row struct, so the two answers are disjoint by construction, and exactly one such constructor is admitted because two would collide on the same immediates.
    Immediate {
        constructor: curios_anf::ConstructorId,
    },
    /// A multi-constructor family whose constructors all carry nothing: a value is its constructor's number, as a `Bool` is, and a match switches on the value itself, with no row to build or to read.
    Numbered,
}

/// Where one erased row's writers live in its CPS heap type: the arity every construction of it carries, and the slot each writer's relevant fields occupy. The identity is not here — it is claimed before the layout exists, so it lives in the map that hands it out.
///
/// A variant family has one writer per constructor, indexed by the constructor's position — which is its tag. A product schema has exactly one, at index zero.
#[derive(Debug, Clone)]
pub struct RowLayout {
    width: usize,
    places: Vec<Vec<usize>>,
}

/// Lay out one nominal row: a tag slot where the row carries one, then a slot range per carrier sized to the widest writer's count of it, and the slot each writer's fields land in.
///
/// Grouping by carrier rather than by field position is what lets every slot name a carrier without the row widening: two writers agreeing on a carrier share its slots, so only a disagreement costs width. A row with a single writer — a product schema, a collapsed family — has no disagreement to pay for, and the grouping degenerates to a permutation of its fields.
fn lay_out(
    tagged: bool,
    writers: &[Vec<curios_cps::Slot>],
) -> (Vec<curios_cps::Slot>, Vec<Vec<usize>>) {
    let mut widths = BTreeMap::<curios_cps::Slot, usize>::new();
    for carriers in writers {
        let mut here = BTreeMap::<curios_cps::Slot, usize>::new();
        for &carrier in carriers {
            *here.entry(carrier).or_default() += 1;
        }
        for (carrier, count) in here {
            let width = widths.entry(carrier).or_default();
            *width = (*width).max(count);
        }
    }

    let mut slots = match tagged {
        true => vec![curios_cps::Slot::Tag],
        false => Vec::new(),
    };
    let mut starts = BTreeMap::<curios_cps::Slot, usize>::new();
    for (&carrier, &count) in &widths {
        starts.insert(carrier, slots.len());
        slots.extend(std::iter::repeat_n(carrier, count));
    }

    let places = writers
        .iter()
        .map(|carriers| {
            let mut taken = BTreeMap::<curios_cps::Slot, usize>::new();
            carriers
                .iter()
                .map(|carrier| {
                    let offset = taken.entry(*carrier).or_default();
                    let place = starts[carrier] + *offset;
                    *offset += 1;
                    place
                })
                .collect()
        })
        .collect();

    (slots, places)
}

/// The CPS row every nominal shape explicates through, and the identity each one was given.
///
/// Split from [`Explicator`](super::Explicator) because it is the one part of explication that answers a question rather than writing a step: given a family or a product schema, what does its heap type look like and what is it called? The answers are memoized, and the two maps of identities are separate from the two of layouts because an identity is claimed *before* the layout that would justify it exists — a row whose slots name itself has to terminate.
///
/// The CPS module is passed in rather than held, because explication owns it and writes to it between these calls. Everything else this needs is the erased module, which never changes.
pub struct Layout<'a> {
    source: &'a curios_anf::Module,
    /// The CPS layout of each tagged family, computed on first use. Only the tagged encodings register one: a collapsed family builds a bare value or a structural tuple, and an immediate family's bare constructor is a scalar, so neither has a family heap type to key.
    families: BTreeMap<curios_anf::FamilyId, RowLayout>,
    /// The CPS layout of each product schema, computed on first use.
    products: BTreeMap<curios_anf::ProductId, RowLayout>,
    /// The CPS identity of each row, claimed *before* its layout is computed. A row's slots may name other rows and a self-referential declaration names its own, so identity has to be answerable while the layout that would answer it is still being built.
    family_ids: BTreeMap<curios_anf::FamilyId, curios_cps::RowId>,
    product_ids: BTreeMap<curios_anf::ProductId, curios_cps::RowId>,
}

impl<'a> Layout<'a> {
    /// What a construction of `constructor` over `fields` is where its family's encoding builds no row for it: the lone payload it rides as, or the number of a constructor that carries nothing. `None` where it is a row ([`Layout::constructor_row`]).
    pub fn bare_value(
        &self,
        constructor: curios_anf::ConstructorId,
        fields: &[curios_cps::Atom],
    ) -> Option<curios_cps::Atom> {
        let numbered = || {
            curios_cps::Atom::Literal(curios_cps::Literal::Nat(Natural::from(
                self.constructor_tag(constructor),
            )))
        };
        match (
            self.family_encoding(self.constructor_family(constructor)),
            fields,
        ) {
            // The one constructor of its family, so its number is the `Nat` zero.
            (FamilyEncoding::Collapsed | FamilyEncoding::Numbered, []) => Some(numbered()),
            (FamilyEncoding::Collapsed, [payload]) => Some(payload.clone()),
            (FamilyEncoding::Immediate { constructor: bare }, fields) if bare == constructor => {
                let [payload] = fields else {
                    panic!("an immediate constructor carries exactly its one payload")
                };
                Some(payload.clone())
            }
            _ => None,
        }
    }

    /// Pack a boxed constructor in the same row at every construction site, including guest operation outcomes.
    pub fn constructor_row(
        &mut self,
        module: &mut curios_cps::Module,
        constructor: curios_anf::ConstructorId,
        fields: Vec<curios_cps::Atom>,
    ) -> curios_cps::ValueExpr {
        let family = self.constructor_family(constructor);
        let encoding = self.family_encoding(family);
        let row = self.row_identity(module, family);
        let width = self.row_width(module, family);
        let places = self.constructor_slots(module, constructor);
        let mut atoms = (0..width)
            .map(|index| module.pad(Some(row), index))
            .collect::<Vec<_>>();
        if encoding != FamilyEncoding::Collapsed {
            atoms[0] = curios_cps::Atom::Literal(curios_cps::Literal::Nat(Natural::from(
                self.constructor_tag(constructor),
            )));
        }
        for (field, atom) in fields.into_iter().enumerate() {
            atoms[places[field]] = atom;
        }
        curios_cps::ValueExpr::Row(row, atoms)
    }

    pub fn new(source: &'a curios_anf::Module) -> Self {
        Self {
            source,
            families: BTreeMap::new(),
            products: BTreeMap::new(),
            family_ids: BTreeMap::new(),
            product_ids: BTreeMap::new(),
        }
    }

    /// The slot carrier a recorded field shape names, resolving a nominal shape to the CPS row that holds it.
    ///
    /// Two shapes answer [`curios_cps::Slot::Opaque`] whatever else is true, and for one reason: a carrier that is *sometimes* an immediate has no single heap type to name. A packed value is one; so is a value of an [`FamilyEncoding::Immediate`] family, whose bare constructor rides the i31 while its siblings allocate. Everything unshaped is opaque by definition.
    ///
    /// A *family*-typed field is named here but not necessarily kept: slots are grouped by carrier, so giving a family its own carrier can cost the row width it would otherwise share with the uniform range. [`Layout::compute_row_layout`] lays the row out both ways and keeps this one only where it is free.
    pub fn slot_of(
        &mut self,
        module: &mut curios_cps::Module,
        shape: curios_anf::FieldShape,
        family_typed: bool,
    ) -> curios_cps::Slot {
        match shape {
            curios_anf::FieldShape::Immediate => curios_cps::Slot::Nat,
            // A `Nat` or `Int` is an i31 or a boxed magnitude, so no single heap type names it, as for a packed carrier.
            curios_anf::FieldShape::Number => curios_cps::Slot::Opaque,
            curios_anf::FieldShape::Flt => curios_cps::Slot::Flt,
            curios_anf::FieldShape::List => curios_cps::Slot::List,
            curios_anf::FieldShape::Closure(arity) => curios_cps::Slot::Closure(arity),
            curios_anf::FieldShape::Product(schema) => {
                curios_cps::Slot::Row(self.product_identity(module, schema))
            }
            // An immediate family's values are *sometimes* the row struct and sometimes the bare payload riding the i31, so no single heap type names its population — the same always-never-sometimes line that keeps a packed carrier out — and a numbered family's are never a row. Every other encoding allocates the row for every constructor.
            curios_anf::FieldShape::Family(family)
                if family_typed
                    && !matches!(
                        self.family_encoding(family),
                        FamilyEncoding::Immediate { .. } | FamilyEncoding::Numbered
                    ) =>
            {
                curios_cps::Slot::Row(self.row_identity(module, family))
            }
            curios_anf::FieldShape::Family(_)
            | curios_anf::FieldShape::Bytes
            | curios_anf::FieldShape::Opaque => curios_cps::Slot::Opaque,
        }
    }

    /// The carriers each of `family`'s constructors writes, with its family-typed fields named or left uniform.
    pub fn row_writers(
        &mut self,
        module: &mut curios_cps::Module,
        family: curios_anf::FamilyId,
        bare: Option<curios_anf::ConstructorId>,
        family_typed: bool,
    ) -> Vec<Vec<curios_cps::Slot>> {
        let constructors = self
            .source
            .family(family)
            .expect("live family")
            .constructors
            .clone();
        constructors
            .iter()
            .map(|&constructor| match Some(constructor) == bare {
                true => Vec::new(),
                false => {
                    let shapes: Vec<curios_anf::FieldShape> = self
                        .source
                        .constructor(constructor)
                        .expect("live constructor")
                        .fields
                        .iter()
                        .map(|field| field.shape)
                        .collect();
                    shapes
                        .into_iter()
                        .map(|shape| self.slot_of(module, shape, family_typed))
                        .collect()
                }
            })
            .collect()
    }
    /// The encoding of `family`: a pure function of the registered schema, so every construction and match site computes the same answer and no state has to keep them agreeing.
    pub fn family_encoding(&self, family: curios_anf::FamilyId) -> FamilyEncoding {
        let constructors = &self
            .source
            .family(family)
            .expect("live family")
            .constructors;
        let carries_nothing = |&constructor: &curios_anf::ConstructorId| {
            self.source
                .constructor(constructor)
                .expect("live constructor")
                .fields
                .is_empty()
        };
        match constructors.as_slice() {
            [_] => return FamilyEncoding::Collapsed,
            [_, ..] if constructors.iter().all(carries_nothing) => return FamilyEncoding::Numbered,
            _ => {}
        }
        let mut immediate_unary = constructors.iter().filter(|&&constructor| {
            let fields = &self
                .source
                .constructor(constructor)
                .expect("live constructor")
                .fields;
            matches!(fields.as_slice(), [field] if matches!(field.shape, curios_anf::FieldShape::Immediate | curios_anf::FieldShape::Number))
        });
        match (immediate_unary.next(), immediate_unary.next()) {
            (Some(&constructor), None) => FamilyEncoding::Immediate { constructor },
            _ => FamilyEncoding::Tagged,
        }
    }

    /// The CPS layout of `family`, computed on first use and memoized.
    ///
    /// Slot zero is the tag; the payload slots are grouped by carrier, each group as wide as the constructor holding the most fields of that carrier. So two constructors agreeing on a carrier share its slots and only a disagreement costs width, which is what lets a slot name a carrier while the family widens only where its constructors disagree.
    ///
    /// A [`FamilyEncoding::Immediate`] family's bare constructor writes no slot — its value *is* its payload — so it contributes nothing to the widths.
    pub fn row_layout(
        &mut self,
        module: &mut curios_cps::Module,
        family: curios_anf::FamilyId,
    ) -> &RowLayout {
        self.row_identity(module, family);
        &self.families[&family]
    }

    pub fn compute_row_layout(
        &mut self,
        module: &mut curios_cps::Module,
        family: curios_anf::FamilyId,
        id: curios_cps::RowId,
    ) -> RowLayout {
        let definition = self.source.family(family).expect("live family");
        let debug_name = definition.debug_name.clone();
        let encoding = self.family_encoding(family);
        // A collapsed family discriminates nothing, so it mints no tag and encodes exactly as the struct with the same relevant row does. An immediate family's bare constructor writes no slot at all — its value *is* its payload — so it contributes nothing to the widths.
        let tagged = !matches!(encoding, FamilyEncoding::Collapsed);
        let bare = match encoding {
            FamilyEncoding::Immediate { constructor } => Some(constructor),
            FamilyEncoding::Collapsed | FamilyEncoding::Tagged | FamilyEncoding::Numbered => None,
        };
        // Both layouts, and the typed one only where it is free.
        //
        // A family-typed slot cannot share the uniform range, so a family whose constructors disagree pays width for it, and what the width buys is the *cheap* kind of cast, an exact compare against a final type. That trade is declined, for the reason and by the figures `documentation/design/compilation/a-field-is-declared-at-the-carrier-its-shape-names.md` gives. The criterion is exact rather than a heuristic — the row widens or it does not — so every free win is still taken.
        let typed = self.row_writers(module, family, bare, true);
        let uniform = self.row_writers(module, family, bare, false);
        let (typed_slots, typed_places) = lay_out(tagged, &typed);
        let (slots, places) = match lay_out(tagged, &uniform) {
            (uniform_slots, _) if uniform_slots.len() == typed_slots.len() => {
                (typed_slots, typed_places)
            }
            uniform => uniform,
        };
        let width = slots.len();
        module.define_row(id, curios_cps::Row { debug_name, slots });
        RowLayout { width, places }
    }

    /// The CPS layout of a product schema, computed on first use. One writer, so every slot is written and none is ever a filler.
    pub fn product_layout(
        &mut self,
        module: &mut curios_cps::Module,
        schema: curios_anf::ProductId,
    ) -> &RowLayout {
        self.product_identity(module, schema);
        &self.products[&schema]
    }

    /// Whether every row of this width shares `schema` — see [`curios_anf::ProductFields::Shared`].
    pub fn is_shared(&self, schema: curios_anf::ProductId) -> bool {
        self.source
            .product(schema)
            .expect("live product")
            .is_shared()
    }

    /// The CPS identity of a product schema, laying its row out on first use. See [`Layout::row_identity`] for why the reservation comes first.
    pub fn product_identity(
        &mut self,
        module: &mut curios_cps::Module,
        schema: curios_anf::ProductId,
    ) -> curios_cps::RowId {
        if let Some(&id) = self.product_ids.get(&schema) {
            return id;
        }
        let id = module.reserve_row();
        self.product_ids.insert(schema, id);
        {
            let definition = self.source.product(schema).expect("live product");
            let debug_name = definition.debug_name.clone();
            // One writer, so every field takes a slot of its own and no carrier can widen the row: the typed layout is free by construction.
            let shapes = definition.shapes();
            let writer: Vec<curios_cps::Slot> = shapes
                .into_iter()
                .map(|shape| self.slot_of(module, shape, true))
                .collect();
            let (slots, places) = lay_out(false, std::slice::from_ref(&writer));
            let width = slots.len();
            module.define_row(id, curios_cps::Row { debug_name, slots });
            self.products.insert(schema, RowLayout { width, places });
        }
        id
    }

    /// The slot each of a product schema's relevant fields occupies.
    pub fn product_slots(
        &mut self,
        module: &mut curios_cps::Module,
        schema: curios_anf::ProductId,
    ) -> Vec<usize> {
        self.product_layout(module, schema).places[0].clone()
    }

    /// The CPS identity of `family`, laying its row out on first use.
    ///
    /// The identity is registered *before* the layout is computed, which is what lets a row whose slots name itself terminate: the recursive call finds the reservation and returns. Reserving and defining are one operation so that no identity can be handed out for a row nothing ever declares.
    pub fn row_identity(
        &mut self,
        module: &mut curios_cps::Module,
        family: curios_anf::FamilyId,
    ) -> curios_cps::RowId {
        if let Some(&id) = self.family_ids.get(&family) {
            return id;
        }
        let id = module.reserve_row();
        self.family_ids.insert(family, id);
        let layout = self.compute_row_layout(module, family, id);
        self.families.insert(family, layout);
        id
    }

    /// The arity every construction of `schema` carries.
    pub fn product_width(
        &mut self,
        module: &mut curios_cps::Module,
        schema: curios_anf::ProductId,
    ) -> usize {
        self.product_layout(module, schema).width
    }

    /// The arity every construction of `family` is padded to.
    pub fn row_width(
        &mut self,
        module: &mut curios_cps::Module,
        family: curios_anf::FamilyId,
    ) -> usize {
        self.row_layout(module, family).width
    }

    /// The slot each of `constructor`'s relevant fields occupies in its family's heap type.
    pub fn constructor_slots(
        &mut self,
        module: &mut curios_cps::Module,
        constructor: curios_anf::ConstructorId,
    ) -> Vec<usize> {
        let family = self.constructor_family(constructor);
        let tag = self.constructor_tag(constructor) as usize;
        self.row_layout(module, family).places[tag].clone()
    }

    /// The family a constructor belongs to.
    pub fn constructor_family(
        &self,
        constructor: curios_anf::ConstructorId,
    ) -> curios_anf::FamilyId {
        self.source
            .constructor(constructor)
            .expect("live constructor")
            .family
    }

    /// The runtime tag of a constructor: its position within its family.
    pub fn constructor_tag(&self, constructor: curios_anf::ConstructorId) -> u32 {
        let family = self
            .source
            .constructor(constructor)
            .expect("live constructor")
            .family;
        self.source
            .family(family)
            .expect("live family")
            .constructors
            .iter()
            .position(|&candidate| candidate == constructor)
            .expect("a constructor belongs to its family") as u32
    }
}
