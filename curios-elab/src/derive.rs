//! Derived witness bodies: the body `satisfy C(T) { .. }` asks the compiler to write.
//!
//! Lowering carries the declaration into Core as the same anonymous definition a written witness produces, with [`Transient::Derive`](curios_surface::Transient) in body position, so the witness's telescope — its implicit binders and `use` premises — is in scope when the body is checked, and its signature registers in the witness table exactly as a written one does (orphan and duplicate-key refusals need no body). Checking the transient against the concept application is what writes the body: the roster row for the concept produces the Core the lowerer would have produced for the equivalent written witness, and that Core is elaborated under the same expectation, so a derived body is typed, resolved, zonked and certified like any authored one — the certifier never sees the transient.
//!
//! **The blessed set is one value.** Which concepts derive, and their specific method and renderer names, are one row of `curios_surface::DerivationSyntax` — read here to pick the writer, and by `curios-lower`'s `derived_vocabulary` as the names the transient hides, which the unused-declaration lint follows. `Spell` also uses the registry's shared string vocabulary; both its writer and those references receive that same entry.
//!
//! **Eligibility.** A derivation writes from a declaration, and only from one: the key must reduce to a registered `induct` or `struct` — not an intrinsic carrier, a tuple or function shape, or a concept's own record — that is representation-transparent at the declaring island, its parameters and indices given by the key. A proposition is no key: every concept with a derivation is over a `Type`, where none stands. Sealing is refused before any of that, with the rule a written literal meets, so that derivation is never a door through representation privacy; a concept with no derivation refuses by name, since derivability is registered per concept and never inferred from its shape. Every refusal is a hard error at the `satisfy` extent.
//!
//! **Payloads.** Every derivation reads a declaration the same way: the constructor telescopes (or the field telescope) opened at the key's parameters, one binder minted per payload, each classified by its type under the binders before it. A plain payload that is itself a type is refused, and a hidden one takes part as a plain one does where it is a value, written under its mark, and none where it is a type or a proof, which the text read back infers; a proof payload takes no part beyond what the derivation states for it; a derivation that compares two values refuses a payload whose type reads an earlier one the two need not share ([`comparable`]), which no method takes both of; every other payload takes part through the concept's own method — `Spell/spell`, `Eql/eql`, `Ord/ord` — applied with a `use` argument the body supplies as a witness goal of its own — resolved by ordinary resolution in the witness's scope (a telescope premise, the witness's own entry, a sibling of its recursion), and reported unresolved under a provenance naming the constructor and the payload, with the telescope premise to add when the payload's type is a telescope variable. A field or payload the lowerer named `_{position}` had no written label, which is the one mark Core keeps of it.
//!
//! **The `Spell` body.** One match arm per constructor in declaration order, its goal a hole as a written match's is, and per arm a single renderer application over structured pieces: `Spell/call("Tree/node", [spell(l), …])` for a constructor, `Spell/record("Point", [("x", spell(x)), …])` for a struct, whose fields are projected. A value therefore spells as its type's name and constructor tag applied to its payloads, a hidden one under its mark (`Spell/hidden`), so the text re-parses wherever the type's name is visible unqualified; a struct spells labeled, or positionally where its field has no label; a proof payload spells as the written goal `"?"`.
//!
//! **The `Eql` body.** `eql` matches its two arguments in turn: an arm per constructor on the first, and inside it a one-arm match on the second at the same constructor — its payloads compared pairwise through `Eql/eql` under `&&`, `true` when there is nothing to compare — with a `| _ => false` default for every other constructor. A struct compares its projections the same way, with no match. Proofs do not take part.
//!
//! **The `Eql/Lawful` body.** The two laws of the `Eql` the key resolves, whoever wrote it. Each is proved through the comparison a derivation writes, whose spelling the proof reads by reduction, and what joins that comparison to the one resolved is a question the procedure that proves a bound answers ([`law`]): `eq` by an arm for every pair of constructors, one of each asked for each comparison of its payloads and two that differ asked to be apart, and `refl` by one arm a constructor, its payloads' own laws joined and the value asked to be equal to itself.
//!
//! **The `Cmp` body.** `lt` and `le` are `Ordering/is_lt` and `is_le` of what the key's own `Ord` answers, its witness resolved as one left out of a call is. That `Ord` holds this `Cmp` as its superclass, so each needs the other and the two are declared as one group, whether or not the type recurses.
//!
//! **The `Ord` body.** The constructors decide before the payloads do, which that shape cannot express: its inner default is one *constant* for every mismatched tag, and a mismatched pair orders by which constructor is which. So `ord` matches each argument once for its constructor's declaration position and hands both ordinals, with the lockstep comparison, to `/std/ops/Ord`'s `by_tag` — which answers the tag order unless they agree and the comparison otherwise. The lockstep half is then `compare`'s shape over the constructors that hold a value, `Ordering/eq` answering for the rest and filling a default the tag decision has already made unreachable, and it is `Ordering/eq` itself where none holds one ([`lockstep`]); the payload answers are taken in turn, first difference wins, each past the first computed only where the ones before it are `eq` ([`Pieces::folded`]). A proof contributes no piece, which is answering `eq`. Linear in the constructor count; an arm per pair would be quadratic. The concept's superclass slots are left unfilled, so the key's `Eql` and its `Cmp` are resolved as they would be for a written literal that omitted them.
//!
//! **The `Ord/Lawful` body.** The five laws of the `Ord` the key resolves and of the `Cmp` beneath it, either of which may be written by hand, so its `ord` is first held to the comparison a derived `Ord` writes, its `lt` and `le` to `Ordering/is_lt` and `is_le` of that comparison, which a derived `Cmp` reads, and one conversion is certain computes otherwise is refused by name ([`departing_order`]). The two laws that tie `<` and `<=` to `ord` are then `Eq/refl()`. The three laws of the order are proved of the comparison built again, each payload's part through the `Ord/Lawful` of its type: each answer is stepped after the ones before it, the step converting with `Ordering/then`, whose laws carry `flips` ([`flipped_with_operands`]) and the chaining `trans` closes on ([`carried_across`]) from one payload to the next, and whose two answers are `eq` where it is, which gives each payload's equation ([`equal_where_tied`]). An inductive goes through `by_tag`'s laws, which ask for the payloads' part where the two positions are one: under that equation the proof matches every value at one constructor, and two values at two constructors are closed by the equation itself ([`facing`]), so a law over three values has an arm a pair of constructors where it would have one a triple. Where no constructor holds a value, `flips` and `trans` match nothing ([`holds_a_value`]).

use {
    super::{
        Context, Error, Mode, Opened, Underivable, concept_parameters, elaborate, plain_labels,
        reduce_with, solve_case_indices,
    },
    crate::{SortReader, differ, is_prop_in, same_uncommitted},
    curios_analysis::Invert,
    curios_common::{InfixOp, Plicity, Qualifier, Symbol},
    curios_core::{
        Atom, Bound, Build, CalleeId, Extent, Free, Global, InductDecl, InductParam, InductType,
        Intrinsic, LawAsked, LawOrigin, Mention, MetavarOrigin, StructDecl, StructType, Subterm,
        Telescope, Term, WantedPremise, WitnessOrigin, WitnessRole,
    },
    curios_num::{Binary, Natural},
    curios_surface::{
        CmpDerivation, ConceptMethod, Derivation, EntryLabel, EqlSyntax, EqualitySyntax,
        HashDerivation, KeyDerivation, Lowered, Numeral, OrdDerivation, ProofSyntax,
        SpellDerivation, StringSyntax, StructEntry, SyntaxName, SyntaxRegistry, embed, str_literal,
        syn_call,
    },
    std::{iter, rc::Rc},
};

/// The roster row for `concept`, if it has one. A row carries the names its body writer applies, so that writer and the unused-declaration lint read one value rather than two lists obliged to agree.
fn derivation_for<'r>(syntax: &'r SyntaxRegistry, concept: &Global) -> Option<Derivation<'r>> {
    let concept = *concept.authored()?;
    syntax
        .derivation_rows()
        .find(|derivation| derivation.concept_field().concept.authored() == concept)
}

/// Whether the compiler writes a witness of `concept` at `key`, weak-head normal, for whoever declares it in `module`: a concept of the roster, at a declaration whose representation is open there. Whether what the declaration holds has witnesses of its own is the derivation's to ask.
pub fn derives(context: &Context, concept: &Global, key: &Term, module: &Qualifier) -> bool {
    let declared = match &**key {
        Subterm::InductType(InductType { name, .. }) => context
            .induct_decl(name)
            .map(|decl| (name, decl.rep_public())),
        Subterm::StructType(StructType { name, .. }) if context.concept(name).is_none() => context
            .struct_decl(name)
            .map(|decl| (name, decl.rep_public)),
        _ => None,
    };

    derivation_for(&context.syntax(), concept).is_some()
        && declared.is_some_and(|(name, rep_public)| {
            rep_public || module.is_within(&context.island_of(name))
        })
}

/// Check a `Derive` transient against its expected type, writing the body the declaration asked for.
pub fn elaborate_derive(
    context: &mut Context,
    term: &Lowered,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    let Mode::Check(expected) = &mode else {
        return Err(Error::derive_outside_witness().at_opt(term.extent()));
    };

    // The witness's declared type elaborated before its body, so the expectation reduces to the concept's record type — a `StructType` whose name is registered as a concept.
    let reduced = reduce_with(context, &expected.type_)?;
    let Subterm::StructType(StructType { name, params, .. }) = &*reduced else {
        return Err(Error::derive_outside_witness().at_opt(term.extent()));
    };
    if context.concept(name).is_none() {
        return Err(Error::derive_outside_witness().at_opt(term.extent()));
    }

    // Sealing first: the rule `elaborate_struct` applies to a written literal, decided here before any body is written.
    let record = context
        .struct_decl(name)
        .cloned()
        .expect("a registered concept has a backing struct declaration");
    if context.closed_representation(name, record.rep_public) {
        return Err(Error::private_representation(*name).at_opt(term.extent()));
    }

    let syntax = context.syntax();
    let Some(derivation) = derivation_for(&syntax, name) else {
        return Err(Error::no_derivation(*name).at_opt(term.extent()));
    };
    let key = params
        .first()
        .cloned()
        .expect("a derivable concept takes the type it is derived for as its first parameter");
    // Reduced once, here, for everything that reads it: the expectation's reduct holds its parameter as it was written, and a key written by another name stands for the type its derivation is written from.
    let key = reduce_with(context, &key)?;
    let site = Site {
        concept: name,
        key: &key,
        extent: term.extent(),
    };
    let subject = subject(context, &site)?;
    let body = match derivation {
        Derivation::Spell(row) => spell_body(
            context,
            &site,
            &subject,
            *row,
            &syntax.string,
            &syntax.proof,
        )?,
        Derivation::Eql(row) => eql_body(context, &site, &subject, *row)?,
        Derivation::EqlLawful(row) => eql_lawful_body(context, &site, &subject, *row)?,
        Derivation::Cmp(row) => cmp_body(context, &site, *row, syntax.derivations.ord)?,
        Derivation::Ord(row) => ord_body(context, &site, &subject, *row)?,
        Derivation::OrdLawful(row) => ord_lawful_body(context, &site, &subject, *row)?,
        Derivation::Hash(row) => hash_body(context, &site, &subject, *row)?,
        Derivation::Key(row) => key_body(
            context,
            &site,
            &subject,
            *row,
            syntax.derivations.ord,
            syntax.derivations.hash,
        )?,
    };
    elaborate(context, &body, mode)
}

/// The declaration a derivation is writing for: the concept, the key it is derived at, and the extent every refusal and goal reports at.
struct Site<'a> {
    concept: &'a Global,
    /// In weak head normal form, reduced when the site was built: [`subject`] classifies it, a body types its value at it, and a refusal prints it.
    key: &'a Term,
    extent: Option<Extent>,
}

impl Site<'_> {
    fn at(&self, term: Lowered) -> Lowered {
        reported_at(self.extent, term)
    }

    fn refuse(&self, reason: Underivable) -> Error {
        Error::underivable(*self.concept, self.key.clone(), reason).at_opt(self.extent)
    }
}

/// `term`, reported at `extent` where it has one.
fn reported_at(extent: Option<Extent>, term: Lowered) -> Lowered {
    match extent {
        Some(extent) => term.with_extent(extent),
        None => term,
    }
}

/// What a derivation writes from, read off the key's weak head normal form: the declaration, instantiated at the key's universes, and the parameters the key applies it to.
enum Subject {
    Induct {
        name: Global,
        decl: InductDecl,
        params: Vec<Term>,
    },
    Struct {
        name: Global,
        decl: StructDecl,
        params: Vec<Term>,
    },
}

impl Subject {
    /// The family or record derived for.
    fn name(&self) -> Global {
        match self {
            Subject::Induct { name, .. } | Subject::Struct { name, .. } => *name,
        }
    }
}

fn subject(context: &mut Context, site: &Site<'_>) -> Result<Subject, Error> {
    match &**site.key {
        Subterm::InductType(InductType {
            name,
            universes,
            params,
            ..
        }) => {
            let Some(decl) = context.induct_decl(name).cloned() else {
                return Err(site.refuse(Underivable::NotDeclared));
            };
            let decl = decl
                .universe_context()
                .check_instance(universes)
                .and_then(|()| decl.at(universes).whole())
                .map_err(Error::from)?;
            transparent(context, site, name, decl.rep_public())?;
            Ok(Subject::Induct {
                name: *name,
                decl,
                params: params.clone(),
            })
        }
        Subterm::StructType(StructType {
            name,
            universes,
            params,
        }) => {
            if context.concept(name).is_some() {
                return Err(site.refuse(Underivable::Concept));
            }
            let Some(decl) = context.struct_decl(name).cloned() else {
                return Err(site.refuse(Underivable::NotDeclared));
            };
            let decl = decl
                .universe_context
                .check_instance(universes)
                .and_then(|()| decl.at(universes).whole())
                .map_err(Error::from)?;
            transparent(context, site, name, decl.rep_public)?;
            Ok(Subject::Struct {
                name: *name,
                decl,
                params: params.clone(),
            })
        }
        _ => Err(site.refuse(Underivable::NotDeclared)),
    }
}

/// The representation-privacy rule a written match or projection meets, applied to the declaration a derivation would eliminate.
fn transparent(
    context: &Context,
    site: &Site<'_>,
    name: &Global,
    rep_public: bool,
) -> Result<(), Error> {
    if context.closed_representation(name, rep_public) {
        return Err(Error::private_representation(*name).at_opt(site.extent));
    }
    Ok(())
}

/// The path a declaration or constructor spells as: the type's own name and, for a constructor, its tag — `Ordering/lt`, `Point` — which re-parses wherever the type's name is visible unqualified, the one place a value of it can be written at all. An absolute path would re-parse everywhere but read as `/std/Ordering/Ordering/lt()` in every test report, and a report is where a spelled value is read.
fn path(name: &Global, tag: Option<&str>) -> String {
    let declared = name
        .authored()
        .expect("a declared type has the path it was declared at");
    let type_name = declared.label();
    match tag {
        Some(tag) => format!("{type_name}/{tag}"),
        None => type_name.to_string(),
    }
}

/// A list literal over `items`, its element type a hole the expected type solves — the shape the synthesized test tail already builds.
fn list(context: &mut Context, items: Vec<Lowered>) -> Lowered {
    Lowered::intrinsic(Intrinsic::List {
        element: Lowered::hole(context.mint_metavar()),
        items: items.into(),
    })
}

/// A match's goal, as the lowerer carries one: a hole the mode decides.
fn goal(context: &mut Context) -> Lowered {
    Lowered::hole(context.mint_metavar())
}

/// Where a payload sits, for the provenance a missing witness is reported under and the label a struct field spells with.
struct Payload {
    /// The constructor's absolute path, or the struct's, as a refusal message spells it.
    constructor: String,
    /// The same declaration as an identity, for a provenance: the report then shortens the declaration under the names in scope and keeps the tag beside it.
    callee: CalleeId,
    /// The written label, empty where there was none.
    label: String,
    /// Its position among the plain payloads or fields, from one: what a report counts it by where it has no label.
    ordinal: usize,
    /// ``payload `x` ``, `the 2nd field`: how a refusal of the derivation names it.
    described: String,
}

impl Payload {
    fn new(owner: &Global, tag: Option<&str>, label: &str, ordinal: usize) -> Self {
        let noun = match tag {
            Some(_) => "payload",
            None => "field",
        };
        let described = match label.is_empty() {
            true => format!("the {} {noun}", crate::ordinal(ordinal - 1)),
            false => format!("{noun} `{label}`"),
        };
        // A constructor's own path is its type's with the tag appended; a struct is named by its declaration directly.
        let callee = match tag {
            Some(tag) => CalleeId::Constructor {
                owner: *owner,
                tag: tag.to_string(),
            },
            None => CalleeId::Function(Mention::Declaration(*owner)),
        };
        Self {
            constructor: path(owner, tag),
            callee,
            label: label.to_string(),
            ordinal,
            described,
        }
    }
}

/// How one payload takes part in a derived body.
enum Part {
    /// Evidence: it erases, spells as the goal, and compares as nothing.
    Proof,
    /// A value, taking part through the concept's own witness — with the type to name in the premise to add when that type is a variable of the witness's telescope.
    Value { premise: Option<Term> },
}

/// One payload that takes part, classified: its position among the payloads (or fields), where it sits, what it is, and whether it is hidden, which `Spell` writes under its mark.
struct Classified {
    position: usize,
    payload: Payload,
    part: Part,
    hidden: bool,
}

/// Classify one payload of type `type_`, read under the binders in `opened`, as a plain one takes part.
fn classify(
    context: &mut Context,
    site: &Site<'_>,
    opened: &mut Opened,
    position: usize,
    payload: Payload,
    type_: &Term,
) -> Result<Classified, Error> {
    let reduced = reduce_with(context, type_)?;
    if matches!(&*reduced, Subterm::Sort(_)) {
        return Err(site.refuse(Underivable::TypeValued {
            constructor: payload.constructor,
            payload: payload.described,
        }));
    }

    if is_prop_in(context, opened, type_, SortReader::DeriveClassify)? {
        return Ok(Classified {
            position,
            payload,
            part: Part::Proof,
            hidden: false,
        });
    }

    // A payload typed by a variable the arm did not bind is typed by the witness's telescope, and the premise that would cover it is the one to add.
    let telescope_variable = match &*reduced {
        Subterm::Var(var) => var.as_free().is_some_and(|free| !opened.binds(free)),
        _ => false,
    };
    Ok(Classified {
        position,
        payload,
        part: Part::Value {
            premise: telescope_variable.then(|| reduced.clone()),
        },
        hidden: false,
    })
}

/// Classify one member of type `type_` under its mark `mark`: a plain one as [`classify`] does, and a hidden one as a plain one where it is a value. A hidden member that is a type or a proof takes no part, the text read back inferring it.
fn member(
    context: &mut Context,
    site: &Site<'_>,
    opened: &mut Opened,
    (position, payload): (usize, Payload),
    type_: &Term,
    mark: Plicity,
) -> Result<Option<Classified>, Error> {
    if mark == Plicity::Explicit {
        return classify(context, site, opened, position, payload, type_).map(Some);
    }
    if matches!(&*reduce_with(context, type_)?, Subterm::Sort(_)) {
        return Ok(None);
    }
    let classified = classify(context, site, opened, position, payload, type_)?;

    Ok(match classified.part {
        Part::Proof => None,
        Part::Value { .. } => Some(Classified {
            hidden: true,
            ..classified
        }),
    })
}

/// One constructor of the declaration a derivation is eliminating, at the key's parameters.
struct Constructor<'a> {
    owner: &'a Global,
    tag: &'a str,
    signature: &'a InductParam,
    params: &'a [Term],
}

impl Constructor<'_> {
    /// One binder per payload, hinted by the written label where there is one.
    fn binders(&self, context: &mut Context) -> Vec<Free> {
        self.signature
            .payload()
            .body()
            .hints()
            .iter()
            .map(|hint| context.fresh(*hint))
            .collect()
    }

    /// The payloads' plicities, one per binder.
    fn plicities(&self) -> Vec<Plicity> {
        self.signature.plicities()
    }

    /// The payloads that take part, opened at `binders` — one per payload, after the declaration's parameters — each classified under its mark with its type read under the binders before it ([`member`]). `value` is the scrutinee, the one binder in scope above the arm.
    fn parts(
        &self,
        context: &mut Context,
        site: &Site<'_>,
        binders: &[Free],
        value: &Free,
    ) -> Result<Vec<Classified>, Error> {
        let labels = self
            .signature
            .payload()
            .body()
            .labels()
            .into_iter()
            .map(str::to_string)
            .collect::<Vec<_>>();
        let plicities = self.signature.plicities();
        let args = binders.iter().map(Term::free_var).collect::<Vec<_>>();

        let mut opened = Opened::default();
        opened.push(*value, site.key.clone());
        let mut parts = Vec::new();
        self.signature
            .open(self.params)
            .walk(&args, |position, _, type_| {
                let label = labels[position].as_str();
                let payload = Payload::new(self.owner, Some(self.tag), label, position + 1);
                parts.extend(member(
                    context,
                    site,
                    &mut opened,
                    (position, payload),
                    type_,
                    plicities[position],
                )?);
                opened.push(binders[position], type_.clone());
                Ok::<(), Error>(())
            })?;
        Ok(parts)
    }
}

/// The concept's literal of `methods`, written as an author writes one: the concept's methods in the order it declares them, each under its name, and every superclass edge left to resolution.
fn dictionary<const N: usize>(
    context: &Context,
    site: &Site<'_>,
    methods: [Lowered; N],
) -> Lowered {
    let concept = context
        .struct_decl(site.concept)
        .expect("a witness is derived for a concept that is declared");
    // A method past those the concept declares has no name to go under, and is refused as one an author wrote there would be.
    let names = plain_labels(concept.fields())
        .into_iter()
        .chain(iter::repeat(EntryLabel::Absent));

    Lowered::struct_written(
        *site.concept,
        Vec::<Lowered>::new(),
        None,
        names.map(StructEntry::Field).zip(methods),
    )
}

/// The fields of a struct at `params` that take part, each classified under its mark with its type read through the projections off `value` before it ([`member`]): a hidden field as a hidden payload is.
fn struct_parts(
    context: &mut Context,
    site: &Site<'_>,
    name: &Global,
    decl: &StructDecl,
    params: &[Term],
    value: &Free,
) -> Result<Vec<Classified>, Error> {
    let width = decl
        .arity
        .clone()
        .open(&params.iter().collect::<Vec<_>>())
        .len();
    let projections = (0..width)
        .map(|index| Term::proj_struct(Term::free_var(value), *name, index))
        .collect::<Vec<_>>();
    let mut opened = Opened::default();
    opened.push(*value, site.key.clone());

    struct_parts_read(context, site, (name, decl, params), &projections, opened)
}

/// The walk [`struct_parts`] reads: the struct's field telescope opened at `fields`, the terms its fields are read as, each classified under `opened`.
fn struct_parts_read(
    context: &mut Context,
    site: &Site<'_>,
    (name, decl, params): (&Global, &StructDecl, &[Term]),
    fields: &[Term],
    mut opened: Opened,
) -> Result<Vec<Classified>, Error> {
    let telescope = decl.arity.clone().open(&params.iter().collect::<Vec<_>>());
    let labels = telescope
        .labels()
        .into_iter()
        .map(str::to_string)
        .collect::<Vec<_>>();

    let marks = telescope.marks();
    let mut parts = Vec::new();
    let mut ordinal = 0;
    telescope.walk(fields, |index, _, type_| {
        // A field is described by its place among the plain fields, which is what a literal counts.
        if marks[index] == Plicity::Explicit {
            ordinal += 1;
        }
        let label = labels[index].as_str();
        let payload = Payload::new(name, None, label, ordinal);
        parts.extend(member(
            context,
            site,
            &mut opened,
            (index, payload),
            type_,
            marks[index],
        )?);
        Ok::<(), Error>(())
    })?;
    Ok(parts)
}

/// The witness of `concept` a payload's call takes: a goal born with the payload's provenance, so a missing witness is reported against the constructor and the payload.
fn witness_goal(
    context: &mut Context,
    site: &Site<'_>,
    concept: SyntaxName,
    classified: &Classified,
    premise: Option<&Term>,
) -> Lowered {
    let payload = &classified.payload;
    let role = WitnessRole::Payload {
        label: (!payload.label.is_empty()).then(|| Symbol::new(&payload.label)),
        ordinal: payload.ordinal,
        premise: premise.map(|variable| {
            Rc::new(WantedPremise {
                concept: Global::Authored(concept.authored()),
                variable: variable.clone(),
            })
        }),
    };
    let provenance = WitnessOrigin {
        func: payload.callee.clone(),
        role: Some(role),
    };

    goal_born(context, site, provenance)
}

/// The goal a call a derivation writes takes for its `use` argument, born with `provenance`: what the derivation wants the witness for, which a missing one is reported by. A call left to fill the slot itself is told as an argument its reader wrote, and the reader of a derived body wrote none.
fn goal_born(context: &mut Context, site: &Site<'_>, provenance: WitnessOrigin) -> Lowered {
    // Placed like the application around it: a goal deferred to the module's drain reports at the term it was born from, and that term is the declaration.
    site.at(Lowered::metavar_birthed(
        context.mint_metavar(),
        MetavarOrigin::Witness(provenance),
        Vec::new(),
    ))
}

/// What a read the derivation of `derived` makes of its key's own witness is wanted for: `derived`, named as a record of it a reader writes names it, and what the witness is to it, `role`.
fn wanted_by(derived: SyntaxName, role: WitnessRole) -> WitnessOrigin {
    WitnessOrigin {
        func: CalleeId::Function(Mention::Declaration(Global::Authored(derived.authored()))),
        role: Some(role),
    }
}

/// The role of a read of `field` in a derived body whose concept holds `field`'s neither as a premise nor as a superclass.
fn read_of(field: ConceptMethod) -> WitnessRole {
    WitnessRole::Read {
        concept: Global::Authored(field.concept.authored()),
        field: Symbol::new(field.field),
    }
}

/// `C/method(@_, …, use ?w, args…)` over the key's own witness: the concept's method applied to `args`, its `use` argument a goal born with `wanted`, what the derivation reads the witness for.
fn key_read(
    context: &mut Context,
    site: &Site<'_>,
    field: ConceptMethod,
    wanted: &WitnessOrigin,
    args: Vec<Lowered>,
) -> Result<Lowered, Error> {
    let goal = goal_born(context, site, wanted.clone());

    method_call(context, site, field, goal, args)
}

/// `C/method(@_, …, use goal, args…)`: the concept's method applied to `args`, each of the concept's own parameters a hole and its `use` argument `goal`.
fn method_call(
    context: &mut Context,
    site: &Site<'_>,
    field: ConceptMethod,
    goal: Lowered,
    args: Vec<Lowered>,
) -> Result<Lowered, Error> {
    let method = Lowered::registered_method(field);
    let arguments = concept_parameters(context, field)?
        .into_iter()
        .map(|mark| (mark, Lowered::hole(context.mint_metavar())))
        .chain(std::iter::once((Plicity::Witness, goal)))
        .chain(args.into_iter().map(|arg| (Plicity::Explicit, arg)))
        .collect::<Vec<_>>();
    Ok(site.at(Lowered::apply_marked(method, arguments)))
}

/// `lemma(@_, …, use ?w, args…)`: a lemma over a witness of `field`'s concept at one type, which it takes after that concept's own parameters as the concept's methods do, each a hole a dictionary among them, applied at a payload with the goal a method's call there takes ([`witness_goal`]).
fn lemma_call(
    context: &mut Context,
    site: &Site<'_>,
    (lemma, field): (SyntaxName, ConceptMethod),
    classified: &Classified,
    premise: Option<&Term>,
    args: Vec<Lowered>,
) -> Result<Lowered, Error> {
    let goal = witness_goal(context, site, field.concept, classified, premise);
    let arguments = concept_parameters(context, field)?
        .into_iter()
        .map(|mark| (mark, Lowered::hole(context.mint_metavar())))
        .chain(std::iter::once((Plicity::Witness, goal)))
        .chain(args.into_iter().map(|arg| (Plicity::Explicit, arg)))
        .collect::<Vec<_>>();
    Ok(site.at(Lowered::apply_marked(
        Lowered::written(Global::Authored(lemma.authored())),
        arguments,
    )))
}

/// `C/method(@_, …, use ?w, args…)`: the concept's method applied to `args`, its `use` argument a witness goal born with the payload's provenance — how a missing witness is reported against the constructor and payload rather than against the method. A method's call takes the concept's parameters ahead of its witness, and hidden members are written in order from the first of their run, so each parameter is written as the placeholder that leaves it to the elaborator.
fn witness_call(
    context: &mut Context,
    site: &Site<'_>,
    field: ConceptMethod,
    classified: &Classified,
    premise: Option<&Term>,
    args: Vec<Lowered>,
) -> Result<Lowered, Error> {
    let goal = witness_goal(context, site, field.concept, classified, premise);

    method_call(context, site, field, goal, args)
}

/// The `Spell` witness record: `spell` as a one-parameter function over the derived rendering.
fn spell_body(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: SpellDerivation,
    string: &StringSyntax,
    proof: &ProofSyntax,
) -> Result<Lowered, Error> {
    let value = context.fresh(None);

    // The spelling of one classified payload read through `read`.
    let spell =
        |context: &mut Context, classified: &Classified, read: Lowered| match &classified.part {
            Part::Proof => Ok(str_literal(string, proof, b"?")),
            Part::Value { premise } => witness_call(
                context,
                site,
                row.spell,
                classified,
                premise.as_ref(),
                vec![read],
            ),
        };

    let rendered = match subject {
        Subject::Struct { name, decl, params } => {
            let parts = struct_parts(context, site, name, decl, params, &value)?;
            let entries = parts
                .iter()
                .map(|classified| {
                    let read =
                        Lowered::proj_struct(Lowered::free_var(&value), *name, classified.position);
                    let spelled = spell(context, classified, read)?;
                    let label = &classified.payload.label;
                    // A hidden field is written under its mark: `@label = value` where it has a label, `@value` where it has none.
                    let (label, spelled) = match (classified.hidden, label.is_empty()) {
                        (true, false) => (format!("@{label}"), spelled),
                        (true, true) => (String::new(), syn_call(row.hidden, [spelled])),
                        (false, _) => (label.clone(), spelled),
                    };
                    Ok(Lowered::tuple([
                        str_literal(string, proof, label.as_bytes()),
                        spelled,
                    ]))
                })
                .collect::<Result<Vec<_>, Error>>()?;
            let items = list(context, entries);
            let head = str_literal(string, proof, path(name, None).as_bytes());
            site.at(syn_call(row.record, [head, items]))
        }
        Subject::Induct { name, decl, params } => {
            let mut arms = Vec::new();
            for (tag, signature) in decl.constructors() {
                let constructor = Constructor {
                    owner: name,
                    tag: tag.as_str(),
                    signature,
                    params,
                };
                let binders = constructor.binders(context);
                let parts = constructor.parts(context, site, &binders, &value)?;
                let pieces = parts
                    .iter()
                    .map(|classified| {
                        let read = Lowered::free_var(&binders[classified.position]);
                        let spelled = spell(context, classified, read)?;
                        Ok(match classified.hidden {
                            true => syn_call(row.hidden, [spelled]),
                            false => spelled,
                        })
                    })
                    .collect::<Result<Vec<_>, Error>>()?;
                let items = list(context, pieces);
                let head = str_literal(string, proof, path(name, Some(tag.as_str())).as_bytes());
                let body = site.at(syn_call(row.call, [head, items]));
                arms.push((
                    tag.clone(),
                    constructor
                        .plicities()
                        .into_iter()
                        .zip(binders)
                        .collect::<Vec<_>>(),
                    body,
                ));
            }

            let goal = goal(context);
            site.at(Lowered::induct_match_marked(
                subject.name(),
                Lowered::free_var(&value),
                goal,
                arms,
                None,
            ))
        }
    };

    let method = Lowered::func([(value, Lowered::hole(context.mint_metavar()))], rendered);
    Ok(site.at(dictionary(context, site, [method])))
}

/// The `Hash` witness record: `hash` over the derived encoding.
///
/// One arm per constructor, each `0x[..Nat/hash(position), ..delimited(hash(p₀)), …, ..hash(pₙ)]`: the constructor's position where the type has more than one, then the encodings of its payloads that take part in declaration order, every one but the last delimited. A position's encoding and a delimited part each part at a byte from any other of their kind, in the order of what they encode, so two values encode in the order the derived `Ord` puts them in, by position and then a payload at a time, and no two distinct values share an encoding. A struct has one shape and writes no position, so a type of one field encodes as its field.
///
/// **A proof payload is omitted rather than encoded.** `Spell` renders one as `"?"` because a reader wants to see it; here two values differing only in a proof *are* the same value, so giving them different encodings would be wrong — and erasure drops the payload anyway, so nothing could produce the bytes at run time.
fn hash_body(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: HashDerivation,
) -> Result<Lowered, Error> {
    let value = context.fresh(None);
    let encoded = encoding(context, site, subject, row, &value)?;

    let method = Lowered::func([(value, Lowered::hole(context.mint_metavar()))], encoded);
    Ok(site.at(dictionary(context, site, [method])))
}

/// The derived encoding of `value`, as [`hash_body`]'s method writes it.
fn encoding(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: HashDerivation,
    value: &Free,
) -> Result<Lowered, Error> {
    let several = match subject {
        Subject::Struct { .. } => false,
        Subject::Induct { decl, .. } => decl.constructors().len() > 1,
    };

    // The encoding of one classified payload read through `read`, or nothing where the payload is a proof.
    let encode =
        |context: &mut Context, classified: &Classified, read: Lowered| match &classified.part {
            Part::Proof => None,
            Part::Value { premise } => Some(witness_call(
                context,
                site,
                row.hash,
                classified,
                premise.as_ref(),
                vec![read],
            )),
        };

    Ok(match subject {
        Subject::Struct { name, decl, params } => {
            let parts = struct_parts(context, site, name, decl, params, value)?;
            let pieces = parts
                .iter()
                .filter_map(|classified| {
                    let read =
                        Lowered::proj_struct(Lowered::free_var(value), *name, classified.position);
                    encode(context, classified, read)
                })
                .collect::<Result<Vec<_>, Error>>()?;
            joined(site, row, None, pieces)
        }
        Subject::Induct { name, decl, params } => {
            let mut arms = Vec::new();
            for (index, (tag, signature)) in decl.constructors().iter().enumerate() {
                let constructor = Constructor {
                    owner: name,
                    tag: tag.as_str(),
                    signature,
                    params,
                };
                let binders = constructor.binders(context);
                let parts = constructor.parts(context, site, &binders, value)?;
                let pieces = parts
                    .iter()
                    .filter_map(|classified| {
                        let read = Lowered::free_var(&binders[classified.position]);
                        encode(context, classified, read)
                    })
                    .collect::<Result<Vec<_>, Error>>()?;
                let body = joined(site, row, several.then_some(index), pieces);
                arms.push((
                    tag.clone(),
                    constructor
                        .plicities()
                        .into_iter()
                        .zip(binders)
                        .collect::<Vec<_>>(),
                    body,
                ));
            }

            let goal = goal(context);
            site.at(Lowered::induct_match_marked(
                subject.name(),
                Lowered::free_var(value),
                goal,
                arms,
                None,
            ))
        }
    })
}

/// One shape's encoding: its `position`'s, where it is one of several, then its payloads' `pieces` in order, every one but the last delimited, as a packed literal of spreads. A lone piece is the encoding itself, and no piece is the empty run.
fn joined(
    site: &Site<'_>,
    row: HashDerivation,
    position: Option<usize>,
    pieces: Vec<Lowered>,
) -> Lowered {
    let last = pieces.len().saturating_sub(1);
    let parts = pieces
        .into_iter()
        .enumerate()
        .map(|(index, piece)| match index == last {
            true => piece,
            false => site.at(syn_call(row.delimited, [piece])),
        });
    let mut operands = position
        .map(|position| {
            let numeral = Lowered::num_lit(Numeral::Natural(Natural::from(position)));
            site.at(syn_call(row.position, [numeral]))
        })
        .into_iter()
        .chain(parts)
        .collect::<Vec<_>>();

    match operands.len() {
        0 => site.at(Lowered::intrinsic(Intrinsic::Bytes(Binary::empty()))),
        1 => operands.remove(0),
        _ => site.at(Lowered::intrinsic(Intrinsic::BytesConcat { operands })),
    }
}

/// The `Hash/Key` witness record: `mono`, that the derived order of two values is `Bytes/ord` of their derived encodings, proved of the two as the derived `Ord` and `Hash` write them.
///
/// **Over the order and the encoding a derivation writes, or refused.** The law sets the derived `Ord`'s comparison against the derived `Hash`'s encodings, so where the `Ord` or the `Hash` the key's superclasses resolve to computes otherwise ([`departing`]) no proof is written and the derivation refuses, naming it.
///
/// **A struct, and a constructor against itself, a payload at a time from the last back** ([`Pieces::in_order`]). **Two constructors apart are closed by reduction**: there each comparison is its two constructors' positions', literals by then, and so is each encoding's first byte, so the law is `Eq/refl()`. That is an arm a pair of constructors, as the derived `Ord`'s laws over two values take.
///
/// **Where no constructor holds a value there is no arm for a pair** ([`positioned`]): an encoding is then its constructor's position's and nothing after it, so the law is `Nat`'s own at the two positions.
fn key_body(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: KeyDerivation,
    ord: OrdDerivation,
    hash: HashDerivation,
) -> Result<Lowered, Error> {
    // Ahead of the superclasses, which are held to the comparison a derivation writes: that one is elaborated, and would meet such a payload as a mismatch.
    comparable(context, site, subject)?;
    if let Some(concept) = departing(context, site, subject, row, ord, hash)? {
        return Err(site.refuse(Underivable::Departs { concept }));
    }

    let left = context.fresh(None);
    let right = context.fresh(None);
    let proof = match subject {
        Subject::Struct { name, decl, params } => {
            let parts = struct_parts(context, site, name, decl, params, &left)?;
            let sides: [Side<'_>; 2] = [&projected(&left, name), &projected(&right, name)];
            Pieces::new(ord, &parts).in_order(context, site, (row, hash), sides)?
        }
        Subject::Induct { name, decl, params } => {
            let family = (name, decl, params.as_slice());
            let sides = [&left, &right];
            // One constructor has no position written ahead of its payloads.
            let several = decl.constructors().len() > 1;
            match several && !holds_a_value(context, site, family, &left)? {
                true => positioned(context, site, family, (row, ord, hash), sides)?,
                false => paired(context, site, family, (row, ord, hash), sides)?,
            }
        }
    };

    let mono = Lowered::func(
        [left, right].map(|binder| (binder, Lowered::hole(context.mint_metavar()))),
        proof,
    );
    Ok(site.at(dictionary(context, site, [mono])))
}

/// `mono` over an inductive of several constructors, none of which holds a value: `Nat`'s own `mono` at the two positions, carried to the encodings.
///
/// `((i, j, s, u, p: Eq()(Nat/hash(i), s), q: Eq()(Nat/hash(j), u)) => match p | refl() => match q | refl() => match Ord/ord(i, j) | … end end end)(…)`, applied to the values' positions, to their encodings and to a proof that each encoding is its position's, which is an arm a constructor of `Eq/refl()`. The three answers are matched since `by_tag` answers `eq` past a tie and `Ord/ord` answers the tie itself. The encodings are variables there, since a match on an equation of two stuck terms solves neither.
fn positioned(
    context: &mut Context,
    site: &Site<'_>,
    family: Family<'_>,
    (key, ord, hash): (KeyDerivation, OrdDerivation, HashDerivation),
    values: [&Free; 2],
) -> Result<Lowered, Error> {
    let read = |context: &mut Context, field: ConceptMethod, args: Vec<Lowered>| {
        let role = WitnessRole::Superclass(Global::Authored(field.concept.authored()));
        key_read(
            context,
            site,
            field,
            &wanted_by(key.mono.concept, role),
            args,
        )
    };
    let equality = context.syntax().equality;
    let equal = |this: Lowered, that: Lowered| equation(site.extent, equality, [this, that]);
    let [i, j, s, u, p, q] = [(); 6].map(|()| context.fresh(None));
    let positions = || [&i, &j].map(Lowered::free_var);

    let [left, right] = positions();
    let ordered = site.at(syn_call(
        ord.by_tag,
        [left, right, site.at(syn_call(ord.eq, []))],
    ));
    let encoded = read(context, ord.ord, [&s, &u].map(Lowered::free_var).to_vec())?;
    let mut answers = Vec::new();
    for answer in [ord.lt, ord.eq, ord.gt] {
        let law = read(context, key.mono, positions().to_vec())?;
        answers.push((Atom::from(answer.authored().label()), Vec::new(), law));
    }
    let answered = site.at(Lowered::induct_match_marked(
        Global::Authored(ord.ordering.authored()),
        read(context, ord.ord, positions().to_vec())?,
        goal(context),
        answers,
        None,
    ));
    let proof = matched(
        context,
        site.extent,
        [&p, &q].map(Lowered::free_var).to_vec(),
        answered,
    );

    let number = || Lowered::intrinsic(Intrinsic::NatType);
    let bytes = || Lowered::intrinsic(Intrinsic::BytesType);
    let position = |of: &Free| site.at(syn_call(hash.position, [Lowered::free_var(of)]));
    let binders = [
        (i, number()),
        (j, number()),
        (s, bytes()),
        (u, bytes()),
        (p, equal(position(&i), Lowered::free_var(&s))),
        (q, equal(position(&j), Lowered::free_var(&u))),
    ];
    let law = Lowered::func(binders, Lowered::ascribed(proof, equal(ordered, encoded)));

    let mut arguments = Vec::new();
    for value in values {
        arguments.push(ordinal(context, site, family, value));
    }
    for value in values {
        arguments.push(read(context, hash.hash, vec![Lowered::free_var(value)])?);
    }
    for value in values {
        arguments.push(by_constructor(context, site, family, value, |_| {
            site.at(syn_call(equality.refl, []))
        }));
    }

    Ok(site.at(Lowered::apply(law, arguments)))
}

/// `mono` over an inductive: a match on each value, a constructor's arm against itself the law over its payloads ([`Pieces::in_order`]) and against any other `Eq/refl()`.
fn paired(
    context: &mut Context,
    site: &Site<'_>,
    family: Family<'_>,
    (key, ord, hash): (KeyDerivation, OrdDerivation, HashDerivation),
    [left, right]: [&Free; 2],
) -> Result<Lowered, Error> {
    let (_, decl, _) = family;
    let arm = |constructor: &Constructor<'_>, tag: &Atom, binders: &[Free], body: Lowered| {
        (
            tag.clone(),
            constructor
                .plicities()
                .into_iter()
                .zip(binders.iter().copied())
                .collect::<Vec<_>>(),
            body,
        )
    };

    let mut arms = Vec::new();
    for (tag, signature) in decl.constructors() {
        let agreed = constructor_of(family, tag, signature);
        let lefts = agreed.binders(context);
        let rights = agreed.binders(context);
        let parts = agreed.parts(context, site, &lefts, left)?;
        let sides: [Side<'_>; 2] = [
            &|position| Lowered::free_var(&lefts[position]),
            &|position| Lowered::free_var(&rights[position]),
        ];
        let mut ordered =
            Some(Pieces::new(ord, &parts).in_order(context, site, (key, hash), sides)?);

        let mut facing = Vec::new();
        for (other, other_signature) in decl.constructors() {
            if other == tag {
                let body = ordered.take().expect("a constructor meets itself once");
                facing.push(arm(&agreed, tag, &rights, body));
                continue;
            }
            let apart = constructor_of(family, other, other_signature);
            let payloads = apart.binders(context);
            facing.push(arm(
                &apart,
                other,
                &payloads,
                reflexive(context, site.extent),
            ));
        }
        let inner = site.at(Lowered::induct_match_marked(
            *family.0,
            Lowered::free_var(right),
            goal(context),
            facing,
            None,
        ));
        arms.push(arm(&agreed, tag, &lefts, inner));
    }

    Ok(site.at(Lowered::induct_match_marked(
        *family.0,
        Lowered::free_var(left),
        goal(context),
        arms,
        None,
    )))
}

/// The superclass of a key that computes otherwise than a derivation writes it, if one does: the `Ord` the key resolves against the comparison [`order`] writes, then its `Hash` against the encoding [`encoding`] writes, each pair elaborated as functions of fresh values ([`operation`]) and compared ([`computes_otherwise`]). The question is what each computes and not how it was declared, so a written witness that computes what a derivation writes agrees.
fn departing(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    key: KeyDerivation,
    ord: OrdDerivation,
    hash: HashDerivation,
) -> Result<Option<Global>, Error> {
    // Both are superclasses of a key, so each read is wanted as a written key's superclass is.
    let superclass = |field: ConceptMethod| {
        wanted_by(
            key.mono.concept,
            WitnessRole::Superclass(Global::Authored(field.concept.authored())),
        )
    };
    if order_departs(context, site, subject, ord, &superclass(ord.ord))? {
        return Ok(Some(Global::Authored(ord.ord.concept.authored())));
    }

    let value = context.fresh(None);
    let read = key_read(
        context,
        site,
        hash.hash,
        &superclass(hash.hash),
        vec![Lowered::free_var(&value)],
    )?;
    let resolved = operation(context, site, &[value], read)?;
    let written = encoding(context, site, subject, hash, &value)?;
    let written = operation(context, site, &[value], written)?;
    if computes_otherwise(context, &resolved, &written)? {
        return Ok(Some(Global::Authored(hash.hash.concept.authored())));
    }

    Ok(None)
}

/// Refuse a payload that takes part and whose type two values read apart ([`read_alike`]), for a derivation that compares two: at each constructor, or at the struct.
fn comparable(context: &mut Context, site: &Site<'_>, subject: &Subject) -> Result<(), Error> {
    match subject {
        Subject::Struct { name, decl, params } => read_alike(
            context,
            site,
            (name, None),
            &decl.fields_at(params),
            &Telescope::done(()),
            |()| Vec::new(),
            |context, fields| {
                let fields = fields.iter().map(Term::free_var).collect::<Vec<_>>();
                struct_parts_read(
                    context,
                    site,
                    (name, decl, params),
                    &fields,
                    Opened::default(),
                )
            },
        ),
        Subject::Induct { name, decl, params } => {
            for (tag, signature) in decl.constructors() {
                let constructor = constructor_of((name, decl, params), tag, signature);
                let value = context.fresh(None);
                read_alike(
                    context,
                    site,
                    (name, Some(tag.as_str())),
                    &signature.open(params),
                    &decl.indices_at(params),
                    |targets| targets,
                    |context, binders| constructor.parts(context, site, binders, &value),
                )?;
            }
            Ok(())
        }
    }
}

/// Refuse the first payload of `telescope` that takes part as a value and has two types where two values each bring their own payloads, naming the first payload its type reads that the two need not share. `targets` reads the index targets off the telescope's terminal, which `indices` types, and `parts` classifies the payloads opened at the binders it is handed.
///
/// **What an index fixes, two values share.** Both stand at one type, so their index targets are one, and the solution of those equations is the one an arm on the second value is specialized by ([`solve_case_indices`]). The types are compared under it by conversion, so a payload is refused only where its type is two, and never for what its type names alone.
fn read_alike<B: Bound>(
    context: &mut Context,
    site: &Site<'_>,
    (owner, tag): (&Global, Option<&str>),
    telescope: &Telescope<B>,
    indices: &Telescope<()>,
    targets: impl Fn(B) -> Vec<Term>,
    parts: impl FnOnce(&mut Context, &[Free]) -> Result<Vec<Classified>, Error>,
) -> Result<(), Error> {
    context.with_frame(|context| {
        let read = |context: &mut Context| -> Result<_, Error> {
            let binders = telescope
                .hints()
                .into_iter()
                .map(|hint| context.fresh(hint))
                .collect::<Vec<_>>();
            let payloads = binders.iter().map(Term::free_var).collect::<Vec<_>>();
            let mut types = Vec::with_capacity(binders.len());
            let body = telescope.clone().walk(&payloads, |index, _, type_| {
                context.assume(&binders[index], type_);
                types.push(type_.clone());
                Ok::<(), Error>(())
            })?;

            Ok((binders, types, targets(body)))
        };
        let (lefts, left_types, left_targets) = read(context)?;
        let (rights, right_types, right_targets) = read(context)?;
        let parts = parts(context, &lefts)?;

        let Invert::Solved { variables, .. } =
            solve_case_indices(context, indices, &left_targets, &right_targets, &rights)?
        else {
            return Ok(());
        };
        let solved = |term: &Term| term.substitute(&variables);
        let shared = |index: usize| {
            solved(&Term::free_var(&lefts[index])) == solved(&Term::free_var(&rights[index]))
        };

        for part in &parts {
            if matches!(part.part, Part::Proof) {
                continue;
            }
            let position = part.position;
            let (this, that) = (
                solved(&left_types[position]),
                solved(&right_types[position]),
            );
            let alike = same_uncommitted(context, &this, &that).map_err(|error| {
                Error::from_reduce(error, |refusal| {
                    Error::reduce_exhausted(this.clone(), refusal)
                })
            })?;
            let read = (0..position)
                .find(|&earlier| !shared(earlier) && that.mentions_free(&rights[earlier]));
            if let (false, Some(read)) = (alike, read) {
                let labels = telescope.labels();
                return Err(site.refuse(Underivable::Dependent {
                    constructor: part.payload.constructor.clone(),
                    payload: part.payload.described.clone(),
                    read: Payload::new(owner, tag, labels[read], read + 1).described,
                }));
            }
        }
        Ok(())
    })
}

/// Whether the key's `ord` certainly computes otherwise than the one a derivation writes ([`order`]), the key's `Ord` read as `wanted` says the derivation asking wants it.
fn order_departs(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: OrdDerivation,
    wanted: &WitnessOrigin,
) -> Result<bool, Error> {
    let left = context.fresh(None);
    let right = context.fresh(None);
    let read = key_read(
        context,
        site,
        row.ord,
        wanted,
        vec![Lowered::free_var(&left), Lowered::free_var(&right)],
    )?;
    let resolved = operation(context, site, &[left, right], read)?;
    let written = order(context, site, subject, row, &left, &right)?;
    let written = operation(context, site, &[left, right], written)?;

    computes_otherwise(context, &resolved, &written)
}

/// The concept of the key whose operation certainly computes otherwise than a derivation writes it, where the laws of an order are proved of what a derivation writes: `Ord` where its `ord` departs from [`order`], and `Cmp` where its `lt` or its `le` departs from `is_lt` or `is_le` of that order, which a derived `Cmp` reads. Read as [`departing`] reads a key's superclasses.
fn departing_order(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: OrdDerivation,
) -> Result<Option<Global>, Error> {
    // The laws are of the `Ord` the concept takes as its first premise; the comparisons beneath that order are neither a premise nor a superclass of the laws.
    let lawful = row.laws.flips.concept;
    let premise = wanted_by(lawful, WitnessRole::Premise(0));
    if order_departs(context, site, subject, row, &premise)? {
        return Ok(Some(Global::Authored(row.ord.concept.authored())));
    }

    let (operator, cmp) = (context.syntax().operator, context.syntax().derivations.cmp);
    let left = context.fresh(None);
    let right = context.fresh(None);
    for (method, read) in [(operator.lt, cmp.is_lt), (operator.le, cmp.is_le)] {
        let compared = key_read(
            context,
            site,
            method,
            &wanted_by(lawful, read_of(method)),
            vec![Lowered::free_var(&left), Lowered::free_var(&right)],
        )?;
        let resolved = operation(context, site, &[left, right], compared)?;
        let written = order(context, site, subject, row, &left, &right)?;
        let written = operation(
            context,
            site,
            &[left, right],
            site.at(syn_call(read, [written])),
        )?;
        if computes_otherwise(context, &resolved, &written)? {
            return Ok(Some(Global::Authored(method.concept.authored())));
        }
    }

    Ok(None)
}

/// An operation over values of the key, elaborated as a function of them, at its type.
struct Operation {
    function: Term,
    type_: Term,
}

/// `body` elaborated as a function of `binders`, each a value of the key.
fn operation(
    context: &mut Context,
    site: &Site<'_>,
    binders: &[Free],
    body: Lowered,
) -> Result<Operation, Error> {
    let function = Lowered::func(
        binders.iter().map(|binder| (*binder, embed(site.key))),
        body,
    );
    let (function, type_) = elaborate(context, &function, Mode::Infer)?;

    Ok(Operation { function, type_ })
}

/// Whether two operations compute otherwise: conversion tells them apart at their type, whatever is still open ([`differ`]). How either was declared is no part of the question.
///
/// **Only a difference conversion is certain of counts.** The two are elaborated apart, each at levels of its own that the witness's signature has yet to fix, and over a family that holds itself under a premise both name one witness at two instances, which are one only once those levels are. Read as a difference, an answer short of certain refuses a law over operations that were all derived, and says they were not. What is not told apart has its proof written: it is checked as any proof is, and what it is missing is reported by its own goal.
fn computes_otherwise(
    context: &mut Context,
    this: &Operation,
    that: &Operation,
) -> Result<bool, Error> {
    differ(context, &this.type_, &this.function, &that.function).map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::reduce_exhausted(this.function.clone(), refusal)
        })
    })
}

/// The `Eql` witness record: `eql` over the derived comparison.
fn eql_body(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: EqlSyntax,
) -> Result<Lowered, Error> {
    comparable(context, site, subject)?;

    let left = context.fresh(None);
    let right = context.fresh(None);
    let compared = compare(context, site, subject, row, &left, &right)?;
    let eql = Lowered::func(
        [
            (left, Lowered::hole(context.mint_metavar())),
            (right, Lowered::hole(context.mint_metavar())),
        ],
        compared,
    );

    Ok(site.at(dictionary(context, site, [eql])))
}

/// The `Eql/Lawful` witness record: the two laws of the `Eql` the key resolves, whoever wrote it, each proved through its payloads' own ([`equal_where_eql`], [`eql_to_itself`]).
///
/// **The proofs are of the comparison a derivation writes, and what joins it to the one resolved is asked.** In `eq`, that the comparison a derivation writes holds where the one resolved does, and that the one resolved holds no two constructors equal; in `refl`, that the one resolved holds of a value and itself where the one a derivation writes does. Each is a question of the procedure that proves a bound from the facts in scope ([`law`]), asked once an arm, and where the two comparisons are one term the first fact in scope states the answer. One it does not prove refuses the derivation by what was asked.
fn eql_lawful_body(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: EqlSyntax,
) -> Result<Lowered, Error> {
    comparable(context, site, subject)?;

    let eq = equal_where_eql(context, site, subject, row)?;
    let refl = eql_to_itself(context, site, subject, row)?;

    Ok(site.at(dictionary(context, site, [eq, refl])))
}

/// The comparisons `eql` joins for one constructor or one struct: the parts that are values, in order, and the two terms each is compared at. A proof takes no part.
struct Compared<'c> {
    row: EqlSyntax,
    values: Vec<(&'c Classified, Option<&'c Term>)>,
    reads: &'c dyn Fn(usize) -> (Lowered, Lowered),
}

impl<'c> Compared<'c> {
    fn new(
        row: EqlSyntax,
        parts: &'c [Classified],
        reads: &'c dyn Fn(usize) -> (Lowered, Lowered),
    ) -> Self {
        let values = parts
            .iter()
            .filter_map(|classified| match &classified.part {
                Part::Proof => None,
                Part::Value { premise } => Some((classified, premise.as_ref())),
            })
            .collect();

        Self { row, values, reads }
    }

    /// The two terms the value at `index` is compared at.
    fn pair(&self, index: usize) -> (Lowered, Lowered) {
        (self.reads)(self.values[index].0.position)
    }

    /// The concept's `field` applied at the value at `index` over `args`, its witness goal born at this call: a comparison written twice is two goals, so none stands under two scopes.
    fn applied(
        &self,
        context: &mut Context,
        site: &Site<'_>,
        field: ConceptMethod,
        index: usize,
        args: Vec<Lowered>,
    ) -> Result<Lowered, Error> {
        let (classified, premise) = self.values[index];
        witness_call(context, site, field, classified, premise, args)
    }

    /// The comparison of the value at `index`, as `eql` writes it.
    fn comparison(
        &self,
        context: &mut Context,
        site: &Site<'_>,
        index: usize,
    ) -> Result<Lowered, Error> {
        let (this, that) = self.pair(index);
        self.applied(context, site, self.row.eql, index, vec![this, that])
    }

    /// The comparisons from the one at `from` on, joined under `&&` as a chain a program writes nests, each ahead of those after it: from the first, the spelling [`Compared::joined`] gives the whole, which the laws' proofs take apart and put together a conjunct at a time.
    fn conjunction(
        &self,
        context: &mut Context,
        site: &Site<'_>,
        from: usize,
    ) -> Result<Lowered, Error> {
        let last = self.values.len() - 1;
        let mut joined = self.comparison(context, site, last)?;
        for index in (from..last).rev() {
            let own = self.comparison(context, site, index)?;
            joined = site.at(Lowered::infix(InfixOp::And, own, joined));
        }

        Ok(joined)
    }

    /// Every comparison joined, `true` where there is nothing to compare.
    fn joined(&self, context: &mut Context, site: &Site<'_>) -> Result<Lowered, Error> {
        match self.values.is_empty() {
            true => Ok(Lowered::intrinsic(Intrinsic::Bool(true))),
            false => self.conjunction(context, site, 0),
        }
    }
}

/// Whether `left` and `right` are equal, as a `Bool`-valued term over the two binders.
fn compare(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: EqlSyntax,
    left: &Free,
    right: &Free,
) -> Result<Lowered, Error> {
    match subject {
        Subject::Struct { name, decl, params } => {
            let parts = struct_parts(context, site, name, decl, params, left)?;
            let reads = |index: usize| {
                (
                    Lowered::proj_struct(Lowered::free_var(left), *name, index),
                    Lowered::proj_struct(Lowered::free_var(right), *name, index),
                )
            };

            Compared::new(row, &parts, &reads).joined(context, site)
        }
        Subject::Induct { name, decl, params } => {
            let mut arms = Vec::new();
            for (tag, signature) in decl.constructors() {
                let constructor = Constructor {
                    owner: name,
                    tag: tag.as_str(),
                    signature,
                    params,
                };
                let lefts = constructor.binders(context);
                let rights = constructor.binders(context);
                let parts = constructor.parts(context, site, &lefts, left)?;
                let reads = |position: usize| {
                    (
                        Lowered::free_var(&lefts[position]),
                        Lowered::free_var(&rights[position]),
                    )
                };
                let compared = Compared::new(row, &parts, &reads).joined(context, site)?;
                let plicities = constructor.plicities();

                // The inner match names the one constructor the outer arm already committed to; every other tag is the default.
                let inner = site.at(Lowered::induct_match_marked(
                    subject.name(),
                    Lowered::free_var(right),
                    goal(context),
                    [(
                        tag.clone(),
                        plicities.iter().copied().zip(rights).collect::<Vec<_>>(),
                        compared,
                    )],
                    Some(Lowered::intrinsic(Intrinsic::Bool(false))),
                ));
                arms.push((
                    tag.clone(),
                    plicities.into_iter().zip(lefts).collect::<Vec<_>>(),
                    inner,
                ));
            }

            let goal = goal(context);
            Ok(site.at(Lowered::induct_match_marked(
                subject.name(),
                Lowered::free_var(left),
                goal,
                arms,
                None,
            )))
        }
    }
}

/// `eq`: that two values `eql` holds equal are one, as a function of the two and of the proof that it does.
///
/// **An inductive is matched on both sides, an arm for every pair of constructors.** At two different constructors the arm is a match with no arm on a proof that the hypothesis cannot hold ([`refuted`]); at the same constructor the comparisons hold part by part ([`equated`]). A default cannot stand for the mismatched arms as it does in `eql`: the hypothesis reduces only where the second constructor is known.
///
/// **A struct's proof matches each field's equation in turn, over a variable for each field.** A struct has no arm to bind its fields, so the proof is a function of the two values' fields and of the equations, applied at the projections and at the law of each ([`matched_over_fields`]), where eta holds a value of a judged struct and the struct built of its projections one. The concept's law is applied at the projections: a field is below its record, so a family nested through the struct descends through the law as it does through `eql`.
fn equal_where_eql(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: EqlSyntax,
) -> Result<Lowered, Error> {
    let left = context.fresh(None);
    let right = context.fresh(None);
    let held = context.fresh(None);

    let proof = match subject {
        Subject::Induct { name, decl, params } => {
            let mut arms = Vec::new();
            for (tag, signature) in decl.constructors() {
                let constructor = Constructor {
                    owner: name,
                    tag: tag.as_str(),
                    signature,
                    params,
                };
                let lefts = constructor.binders(context);
                let parts = constructor.parts(context, site, &lefts, &left)?;

                let mut facing = Vec::new();
                for (other, other_signature) in decl.constructors() {
                    let faced = Constructor {
                        owner: name,
                        tag: other.as_str(),
                        signature: other_signature,
                        params,
                    };
                    let rights = faced.binders(context);
                    let body = match other == tag {
                        true => {
                            let reads = |position: usize| {
                                (
                                    Lowered::free_var(&lefts[position]),
                                    Lowered::free_var(&rights[position]),
                                )
                            };
                            equated(
                                context,
                                site,
                                [&left, &right],
                                path(name, Some(tag.as_str())),
                                &Compared::new(row, &parts, &reads),
                            )?
                        }
                        false => refuted(
                            context,
                            site,
                            path(name, Some(tag.as_str())),
                            path(name, Some(other.as_str())),
                        ),
                    };
                    facing.push((
                        other.clone(),
                        faced
                            .plicities()
                            .into_iter()
                            .zip(rights)
                            .collect::<Vec<_>>(),
                        body,
                    ));
                }

                let inner = site.at(Lowered::induct_match_marked(
                    subject.name(),
                    Lowered::free_var(&right),
                    goal(context),
                    facing,
                    None,
                ));
                arms.push((
                    tag.clone(),
                    constructor
                        .plicities()
                        .into_iter()
                        .zip(lefts)
                        .collect::<Vec<_>>(),
                    inner,
                ));
            }

            let goal = goal(context);
            site.at(Lowered::induct_match_marked(
                subject.name(),
                Lowered::free_var(&left),
                goal,
                arms,
                None,
            ))
        }
        Subject::Struct { name, decl, params } => {
            // The laws, each applied at the two values' own projections.
            let parts = struct_parts(context, site, name, decl, params, &left)?;
            let reads = |index: usize| {
                (
                    Lowered::proj_struct(Lowered::free_var(&left), *name, index),
                    Lowered::proj_struct(Lowered::free_var(&right), *name, index),
                )
            };
            let compared = Compared::new(row, &parts, &reads);
            let equal = equations(context, site, path(name, None), &compared)?;
            matched_over_fields(
                context,
                site,
                (name, decl, params.as_slice()),
                [&left, &right],
                equal,
            )
        }
    };

    Ok(Lowered::func(
        [
            (left, Lowered::hole(context.mint_metavar())),
            (right, Lowered::hole(context.mint_metavar())),
            (held, Lowered::hole(context.mint_metavar())),
        ],
        proof,
    ))
}

/// A question of `asked` the derivation puts to the procedure that proves a bound from the facts in scope, at the type the goal is checked at ([`MetavarOrigin::Law`]).
fn law(context: &mut Context, site: &Site<'_>, asked: LawAsked) -> Lowered {
    let origin = LawOrigin {
        concept: *site.concept,
        key: site.key.clone(),
        of: Global::Authored(context.syntax().eql.eql.concept.authored()),
        asked,
    };
    site.at(Lowered::metavar_birthed(
        context.mint_metavar(),
        MetavarOrigin::Law(Rc::new(origin)),
        Vec::new(),
    ))
}

/// The arm of two constructors, `one` of `eq`'s first value and `other` of its second: the zero-arm match on a proof of the proposition nothing proves, which the hypothesis in scope gives where `eql` holds the two apart.
fn refuted(context: &mut Context, site: &Site<'_>, one: String, other: String) -> Lowered {
    let nothing = site.at(Lowered::written(Global::Authored(
        context.syntax().proof.false_type.authored(),
    )));
    let proof = law(context, site, LawAsked::Apart { one, other });
    site.at(Lowered::induct_match_marked(
        Global::Authored(context.syntax().equality.family.authored()),
        site.at(Lowered::ascribed(proof, nothing)),
        goal(context),
        Vec::<(Atom, Vec<(Plicity, Free)>, Lowered)>::new(),
        None,
    ))
}

/// A proof that the two sides `compared` reads of `of`, a constructor, are one value, where the hypothesis in scope says that the key's `eql` holds the two equal: each part's equation ([`equations`]) matched in turn ([`matched_all`]).
fn equated(
    context: &mut Context,
    site: &Site<'_>,
    values: [&Free; 2],
    of: String,
    compared: &Compared<'_>,
) -> Result<Lowered, Error> {
    let equal = equations(context, site, of, compared)?;

    Ok(matched_all(
        context,
        site.extent,
        Vec::new(),
        (values.map(Lowered::free_var), compared.reads),
        equal,
    ))
}

/// That two values of a structure are one from an equation for each of its fields: [`matched_over_members`], each field of either value given that value's own projection.
fn matched_over_fields(
    context: &mut Context,
    site: &Site<'_>,
    (name, decl, params): (&Global, &StructDecl, &[Term]),
    values: [&Free; 2],
    Equations { bound, equations }: Equations,
) -> Lowered {
    let fields = decl.fields_at(params);
    let pairs = (0..fields.len())
        .map(|index| {
            Pair::Two(
                values.map(|value| Lowered::proj_struct(Lowered::free_var(value), *name, index)),
            )
        })
        .collect();
    let built = |fields: &[Free]| {
        Lowered::struct_(
            *name,
            params.iter().map(embed),
            fields.iter().map(Lowered::free_var),
        )
    };

    let proof = matched_over_members(context, site.extent, &fields, &built, pairs, equations);

    bound_around(context, bound, proof)
}

/// A field or a payload of two values of one shape, as either value has it.
pub enum Pair {
    /// One in both.
    One(Lowered),
    /// Each value's own.
    Two([Lowered; 2]),
}

/// That two values of one shape are one from an equation for some of their members: `matched_all` over a parameter for every member of either value, a proof's among them, and one parameter for a member that is one in both, each given what `pairs` holds of it. `members` types each member over those ahead of it, `built` is the value its members build, and `equations` holds the place of each member that one is given of beside its proof, in the members' order.
///
/// A member that is two and that no equation is given of is a proof, two proofs of one proposition being one.
///
/// **So each match solves a variable, as one of a constructor's does.** An equation between two projections holds two terms that are no variables, so an arm keeps it, and every arm inside enters it again beside its own: the laws of a structure would cost a power of its fields that the laws of a constructor of as many payloads do not.
pub fn matched_over_members(
    context: &mut Context,
    extent: Option<Extent>,
    members: &Telescope<()>,
    built: &dyn Fn(&[Free]) -> Lowered,
    pairs: Vec<Pair>,
    equations: Vec<(usize, Lowered)>,
) -> Lowered {
    let (firsts, seconds): (Vec<_>, Vec<_>) = pairs
        .into_iter()
        .map(|pair| match pair {
            Pair::One(both) => (both, None),
            Pair::Two([first, second]) => (first, Some(second)),
        })
        .unzip();
    let left = members
        .hints()
        .into_iter()
        .map(|hint| context.fresh(hint))
        .collect::<Vec<_>>();
    let right = members
        .hints()
        .into_iter()
        .zip(&seconds)
        .zip(&left)
        .map(|((hint, own), shared)| match own {
            Some(_) => context.fresh(hint),
            None => *shared,
        })
        .collect::<Vec<_>>();
    let parameter = |names: &[Free], index: usize, value: Lowered| {
        let type_ = members
            .nth(index, |before| Term::free_var(&names[before]))
            .expect("a shape types each of its members");

        (names[index], embed(&type_), value)
    };
    let mut given = Vec::with_capacity(2 * left.len());
    for (index, value) in firsts.into_iter().enumerate() {
        given.push(parameter(&left, index, value));
    }
    for (index, value) in seconds.into_iter().enumerate() {
        given.extend(value.map(|value| parameter(&right, index, value)));
    }

    let whole = [built(&left), built(&right)];
    let reads = |position: usize| {
        (
            Lowered::free_var(&left[position]),
            Lowered::free_var(&right[position]),
        )
    };

    matched_all(
        context,
        extent,
        given,
        (whole, &reads),
        Equations {
            bound: Vec::new(),
            equations,
        },
    )
}

/// That the two of `values` are one from an equation for each part, in the parts' order, under the proofs `bound` binds: a function of `given`, each a parameter beside its type and what it is given, and of the equations, each matched in turn ([`matched`]) and closed by reflexivity, applied to what each is given and to the proof of each. `reads` is the two terms an equation is between, by its part's position, which with `values` may name the parameters of `given`.
///
/// **What is matched is a parameter, and never the proof itself.** An arm records its scrutinee, and what reduction stops at inside it is compared with every scrutinee recorded, each reduced again at every match inside its own. A part's proof is the concept's law at every comparison ahead of it, so matched as it is written, that whole call is what is reduced again. A `let` would not do for the parameter: a scrutinee is read by value.
///
/// **An equation is stated ahead of every match**, so its two sides stand at one type with no part solved, which [`comparable`] holds each part to.
fn matched_all(
    context: &mut Context,
    extent: Option<Extent>,
    given: Vec<(Free, Lowered, Lowered)>,
    (values, reads): ([Lowered; 2], &dyn Fn(usize) -> (Lowered, Lowered)),
    Equations { bound, equations }: Equations,
) -> Lowered {
    let equality = context.syntax().equality;
    let closing = reflexive(context, extent);
    if equations.is_empty() {
        return bound_around(context, bound, closing);
    }

    let mut parameters = Vec::with_capacity(given.len() + equations.len());
    let mut arguments = Vec::with_capacity(given.len() + equations.len());
    for (parameter, type_, argument) in given {
        parameters.push((parameter, type_));
        arguments.push(argument);
    }
    let mut named = Vec::with_capacity(equations.len());
    for (position, proof) in equations {
        let parameter = context.fresh(None);
        named.push(Lowered::free_var(&parameter));
        parameters.push((
            parameter,
            equation(extent, equality, reads(position).into()),
        ));
        arguments.push(proof);
    }
    let proof = matched(context, extent, named, closing);
    let one = equation(extent, equality, values);
    let function = Lowered::func(parameters, Lowered::ascribed(proof, one));
    let applied = reported_at(extent, Lowered::apply(function, arguments));

    bound_around(context, bound, applied)
}

/// `Eq()(this, that)`, the type its sides stand at left to inference.
pub fn equation(extent: Option<Extent>, equality: EqualitySyntax, sides: [Lowered; 2]) -> Lowered {
    reported_at(extent, Lowered::apply(syn_call(equality.family, []), sides))
}

/// Each part's equation, in the parts' order, beside the proofs bound on the way to them.
struct Equations {
    /// The proofs taken apart on the way, outermost first, each under the binder the equations name it by.
    bound: Vec<(Free, Lowered)>,
    /// Each part's position beside the proof that its two sides are one, in the parts' order.
    equations: Vec<(usize, Lowered)>,
}

/// Each part's equation, in the parts' order, beside the proofs it binds on the way, outermost first: that every comparison of `compared` holds, asked of the hypothesis in scope ([`law`]), and the concept's own law at a part, which gives that part's equation from its comparison.
///
/// **What is asked is taken apart a conjunct at a time.** `eql` joins each comparison ahead of those after it, so a part's own comparison is the first conjunct of what is left from it on, and what is left past it the second, bound once.
fn equations(
    context: &mut Context,
    site: &Site<'_>,
    of: String,
    compared: &Compared<'_>,
) -> Result<Equations, Error> {
    let row = compared.row;
    let conjunction = context.syntax().conjunction;
    let count = compared.values.len();

    if count == 0 {
        return Ok(Equations {
            bound: Vec::new(),
            equations: Vec::new(),
        });
    }

    let parts = compared
        .values
        .iter()
        .map(|(classified, _)| classified.payload.described.clone())
        .collect();
    let whole = compared.conjunction(context, site, 0)?;
    let holds = site.at(syn_call(context.syntax().proof.holds, [whole]));
    let asked = law(context, site, LawAsked::Parts { of, parts });
    let held = context.fresh(None);
    let mut bound = vec![(held, site.at(Lowered::ascribed(asked, holds)))];

    // `rests[n]` proves the comparisons from the `n`th on joined.
    let mut rests = vec![held];
    for index in 1..count {
        let longer = Lowered::free_var(&rests[index - 1]);
        let first = compared.comparison(context, site, index - 1)?;
        let rest = compared.conjunction(context, site, index)?;
        let binder = context.fresh(None);
        bound.push((
            binder,
            site.at(syn_call(conjunction.second, [first, rest, longer])),
        ));
        rests.push(binder);
    }

    let equations = (0..count)
        .map(|index| {
            let held = Lowered::free_var(&rests[index]);
            let evidence = match index + 1 == count {
                true => held,
                false => {
                    let own = compared.comparison(context, site, index)?;
                    let rest = compared.conjunction(context, site, index + 1)?;
                    site.at(syn_call(conjunction.first, [own, rest, held]))
                }
            };
            let (this, that) = compared.pair(index);
            let proof = compared.applied(
                context,
                site,
                row.lawful.eq,
                index,
                vec![this, that, evidence],
            )?;

            Ok((compared.values[index].0.position, proof))
        })
        .collect::<Result<_, Error>>()?;

    Ok(Equations { bound, equations })
}

/// `body` under the proofs `bound` binds, outermost first, each at a type its value gives.
fn bound_around(context: &mut Context, bound: Vec<(Free, Lowered)>, body: Lowered) -> Lowered {
    bound.into_iter().rev().fold(body, |body, (binder, value)| {
        Lowered::let_(&binder, Lowered::hole(context.mint_metavar()), value, body)
    })
}

/// **Each equation is matched to `refl()` in turn, and `closing` closes.** Matching a part's equation solves the second side's part to the first's, and once every part is solved the two sides are one term, which `closing` is checked at. A proof part needs no equation: two proofs of one proposition are one.
fn matched(
    context: &mut Context,
    extent: Option<Extent>,
    equations: Vec<Lowered>,
    closing: Lowered,
) -> Lowered {
    let same = context.syntax().equality.refl;
    let mut proof = closing;
    for equation in equations.into_iter().rev() {
        // The constructor's one payload is hidden, the value both sides are.
        let payload = context.fresh(None);
        proof = reported_at(
            extent,
            Lowered::induct_match_marked(
                Global::Authored(context.syntax().equality.family.authored()),
                equation,
                goal(context),
                [(
                    Atom::from(same.authored().label()),
                    vec![(Plicity::Implicit, payload)],
                    proof,
                )],
                None,
            ),
        );
    }

    proof
}

/// `Eq/refl()`: what a proof that two values are one closes on, once every part's equation is matched.
fn reflexive(context: &Context, extent: Option<Extent>) -> Lowered {
    reported_at(extent, syn_call(context.syntax().equality.refl, []))
}

/// `refl`: that a value is `eql` to itself, as a function of the value. An inductive is matched once, an arm a constructor; a struct reads its projections.
fn eql_to_itself(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: EqlSyntax,
) -> Result<Lowered, Error> {
    let value = context.fresh(None);

    let proof = match subject {
        Subject::Struct { name, decl, params } => {
            let parts = struct_parts(context, site, name, decl, params, &value)?;
            let reads = |index: usize| {
                let field = Lowered::proj_struct(Lowered::free_var(&value), *name, index);
                (field.clone(), field)
            };

            held_of_itself(
                context,
                site,
                path(name, None),
                &Compared::new(row, &parts, &reads),
            )?
        }
        Subject::Induct { name, decl, params } => {
            let mut arms = Vec::new();
            for (tag, signature) in decl.constructors() {
                let constructor = Constructor {
                    owner: name,
                    tag: tag.as_str(),
                    signature,
                    params,
                };
                let binders = constructor.binders(context);
                let parts = constructor.parts(context, site, &binders, &value)?;
                let reads = |position: usize| {
                    let payload = Lowered::free_var(&binders[position]);
                    (payload.clone(), payload)
                };
                let proved = held_of_itself(
                    context,
                    site,
                    path(name, Some(tag.as_str())),
                    &Compared::new(row, &parts, &reads),
                )?;
                arms.push((
                    tag.clone(),
                    constructor
                        .plicities()
                        .into_iter()
                        .zip(binders)
                        .collect::<Vec<_>>(),
                    proved,
                ));
            }

            let goal = goal(context);
            site.at(Lowered::induct_match_marked(
                subject.name(),
                Lowered::free_var(&value),
                goal,
                arms,
                None,
            ))
        }
    };

    Ok(Lowered::func(
        [(value, Lowered::hole(context.mint_metavar()))],
        proof,
    ))
}

/// A proof that the key's `eql` holds a value of `of`, a constructor or a structure, equal to itself: asked ([`law`]) beside a proof that every comparison of `compared` holds where both sides are one term, each part's by the concept's own law at that part, joined a conjunct at a time as a derived `eql` joins the comparisons.
fn held_of_itself(
    context: &mut Context,
    site: &Site<'_>,
    of: String,
    compared: &Compared<'_>,
) -> Result<Lowered, Error> {
    let row = compared.row;
    let syntax = context.syntax();
    let count = compared.values.len();
    let asked = law(context, site, LawAsked::Itself { of });
    if count == 0 {
        return Ok(asked);
    }

    let own = |context: &mut Context, index: usize| {
        let (this, _) = compared.pair(index);
        compared.applied(context, site, row.lawful.refl, index, vec![this])
    };
    let mut proof = own(context, count - 1)?;
    for index in (0..count - 1).rev() {
        let first = compared.comparison(context, site, index)?;
        let rest = compared.conjunction(context, site, index + 1)?;
        let held = own(context, index)?;
        proof = site.at(syn_call(
            syntax.conjunction.both,
            [first, rest, held, proof],
        ));
    }
    let own = context.fresh(None);

    Ok(bound_around(context, vec![(own, proof)], asked))
}

/// The `Cmp` witness record: `lt` and `le`, each what the key's own `Ord` answers read through `Ordering/is_lt` or `is_le`.
fn cmp_body(
    context: &mut Context,
    site: &Site<'_>,
    row: CmpDerivation,
    ord: OrdDerivation,
) -> Result<Lowered, Error> {
    // `Ord` holds `Cmp` as its superclass, and not the other way round, so the order is wanted as what this body reads.
    let wanted = wanted_by(row.lt.concept, read_of(ord.ord));
    let read = |context: &mut Context, read: SyntaxName| -> Result<Lowered, Error> {
        let left = context.fresh(None);
        let right = context.fresh(None);
        let answer = key_read(
            context,
            site,
            ord.ord,
            &wanted,
            vec![Lowered::free_var(&left), Lowered::free_var(&right)],
        )?;

        Ok(Lowered::func(
            [
                (left, Lowered::hole(context.mint_metavar())),
                (right, Lowered::hole(context.mint_metavar())),
            ],
            site.at(syn_call(read, [answer])),
        ))
    };
    let lt = read(context, row.is_lt)?;
    let le = read(context, row.is_le)?;

    Ok(site.at(dictionary(context, site, [lt, le])))
}

/// The `Ord` witness record: `ord` over the derived comparison.
///
/// The superclass slots are deliberately left unfilled — `elaborate_struct` pairs written fields with the plain positions and mints a resolution goal for every `use` position left over, so the key's own `Eql` and its `Cmp` are found exactly as they would be for a written literal that omitted them.
fn ord_body(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: OrdDerivation,
) -> Result<Lowered, Error> {
    comparable(context, site, subject)?;

    let left = context.fresh(None);
    let right = context.fresh(None);
    let ordered = order(context, site, subject, row, &left, &right)?;
    let ord = Lowered::func(
        [
            (left, Lowered::hole(context.mint_metavar())),
            (right, Lowered::hole(context.mint_metavar())),
        ],
        ordered,
    );

    Ok(site.at(dictionary(context, site, [ord])))
}

/// The `Ord/Lawful` witness record: the five laws of the `Ord` the key resolves and of the `Cmp` beneath it, each proved as a derived `Ord`'s are, with the payloads' laws read through `Ord/Lawful`.
///
/// **Of the order and the comparisons a derivation writes, or refused.** The proofs follow the comparison a derived `Ord` writes and the `lt` and `le` a derived `Cmp` reads off it, so where the key's `ord`, `lt` or `le` certainly computes otherwise ([`departing_order`]) none is written and the derivation is refused naming `Ord` or `Cmp`.
fn ord_lawful_body(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: OrdDerivation,
) -> Result<Lowered, Error> {
    comparable(context, site, subject)?;

    if let Some(concept) = departing_order(context, site, subject, row)? {
        return Err(site.refuse(Underivable::Departs { concept }));
    }

    let flips = flipped_with_operands(context, site, subject, row)?;
    let trans = carried_across(context, site, subject, row)?;
    let eq = equal_where_tied(context, site, subject, row)?;
    let is_lt = agreed(context, site);
    let is_le = agreed(context, site);
    Ok(site.at(dictionary(context, site, [flips, trans, eq, is_lt, is_le])))
}

/// The proof that `<` or `<=` is what `ord` answers, over the two values the law takes: a derived `Cmp` reads `lt` and `le` off `ord` through `is_lt` and `is_le`, so each side of the law is one term.
fn agreed(context: &mut Context, site: &Site<'_>) -> Lowered {
    let same = reflexive(context, site.extent);
    ignoring(context, 2, same)
}

/// One side of a comparison: the term a payload or a field is read as, by its position.
type Side<'a> = &'a dyn Fn(usize) -> Lowered;

/// An inductive a derivation is eliminating, at the key's parameters.
type Family<'a> = (&'a Global, &'a InductDecl, &'a [Term]);

/// What [`facing`] writes where all its values stand at one constructor: the body, over the pieces they share there and a side for each value's payloads.
type Facing<'a, const N: usize> =
    dyn FnMut(&mut Context, &Pieces<'_>, [Side<'_>; N]) -> Result<Lowered, Error> + 'a;

/// The side that reads a struct's fields off `value`.
fn projected<'a>(value: &'a Free, name: &'a Global) -> impl Fn(usize) -> Lowered + 'a {
    move |index| Lowered::proj_struct(Lowered::free_var(value), *name, index)
}

/// A function of `count` arguments it does not read, answering `body`: the tie a step's law hands the proof of its second half, where a payload's own law needs none.
fn ignoring(context: &mut Context, count: usize, body: Lowered) -> Lowered {
    let binders = (0..count)
        .map(|_| (context.fresh(None), Lowered::hole(context.mint_metavar())))
        .collect::<Vec<_>>();
    Lowered::func(binders, body)
}

/// The answers `ord` folds for one constructor or one struct: the parts that are values, in order. A proof takes no part.
struct Pieces<'c> {
    row: OrdDerivation,
    values: Vec<(&'c Classified, Option<&'c Term>)>,
}

impl<'c> Pieces<'c> {
    fn new(row: OrdDerivation, parts: &'c [Classified]) -> Self {
        let values = parts
            .iter()
            .filter_map(|classified| match &classified.part {
                Part::Proof => None,
                Part::Value { premise } => Some((classified, premise.as_ref())),
            })
            .collect();

        Self { row, values }
    }

    /// A concept's `field` applied at the value at `index` over `args`, its witness goal born at this call: an answer written twice is two goals, so none stands under two scopes.
    fn applied(
        &self,
        context: &mut Context,
        site: &Site<'_>,
        field: ConceptMethod,
        index: usize,
        args: Vec<Lowered>,
    ) -> Result<Lowered, Error> {
        let (classified, premise) = self.values[index];
        witness_call(context, site, field, classified, premise, args)
    }

    /// The value at `index` as each of `sides` reads it.
    fn read<const N: usize>(&self, index: usize, sides: [Side<'_>; N]) -> [Lowered; N] {
        let position = self.values[index].0.position;
        sides.map(|side| side(position))
    }

    /// The answer at the value at `index`, as `ord` writes it.
    fn piece(
        &self,
        context: &mut Context,
        site: &Site<'_>,
        index: usize,
        sides: [Side<'_>; 2],
    ) -> Result<Lowered, Error> {
        let operands = self.read(index, sides).to_vec();
        self.applied(context, site, self.row.ord, index, operands)
    }

    /// The first `count` answers in turn, first difference wins: at every value the whole comparison, at fewer the answer the next one is stepped after, which the laws' proofs take a step at a time, and `eq` at none.
    ///
    /// **An answer is computed only where every one before it is `eq`.** Each past the first stands in the `eq` arm of a match on the ones before it, where an argument would be computed before its call whatever they said. The match has an arm for each answer, so it is what `/std/Ordering/then` unfolds to, and its laws apply to the fold as they stand.
    fn folded(
        &self,
        context: &mut Context,
        site: &Site<'_>,
        count: usize,
        sides: [Side<'_>; 2],
    ) -> Result<Lowered, Error> {
        let OrdDerivation {
            ordering,
            lt,
            eq,
            gt,
            ..
        } = self.row;
        let mut folded = None;
        for index in 0..count {
            let answer = self.piece(context, site, index, sides)?;
            folded = Some(match folded {
                None => answer,
                Some(before) => {
                    let arms = [(lt, syn_call(lt, [])), (eq, answer), (gt, syn_call(gt, []))].map(
                        |(name, body)| (Atom::from(name.authored().label()), Vec::new(), body),
                    );
                    site.at(Lowered::induct_match_marked(
                        Global::Authored(ordering.authored()),
                        before,
                        goal(context),
                        arms,
                        None,
                    ))
                }
            });
        }

        Ok(folded.unwrap_or_else(|| site.at(syn_call(eq, []))))
    }

    /// The whole comparison.
    fn compared(
        &self,
        context: &mut Context,
        site: &Site<'_>,
        sides: [Side<'_>; 2],
    ) -> Result<Lowered, Error> {
        self.folded(context, site, self.values.len(), sides)
    }

    /// A proof that the comparison of the two sides is `Bytes/ord` of their encodings, as the derived `Hash` joins them ([`joined`]): from the last value back, the last by `/std/Hash/Key/last` and each before it by `then`, each value's part its own key's `mono` and the encodings after it written out, and `Eq/refl()` where there is nothing to compare.
    ///
    /// **Each step's answers are written**, as [`Pieces::flipped`]'s are: the fold so far, the value's answer, its encodings, those after it and the whole comparison, so no answer is left to inference to solve as a recursion written out.
    fn in_order(
        &self,
        context: &mut Context,
        site: &Site<'_>,
        (key, hash): (KeyDerivation, HashDerivation),
        sides: [Side<'_>; 2],
    ) -> Result<Lowered, Error> {
        let count = self.values.len();
        if count == 0 {
            return Ok(reflexive(context, site.extent));
        }

        let encoded = |context: &mut Context, index: usize| -> Result<[Lowered; 2], Error> {
            let [this, that] = self.read(index, sides);
            Ok([
                self.applied(context, site, hash.hash, index, vec![this])?,
                self.applied(context, site, hash.hash, index, vec![that])?,
            ])
        };
        let own = |context: &mut Context, index: usize| {
            let operands = self.read(index, sides).to_vec();
            self.applied(context, site, key.mono, index, operands)
        };

        let last = count - 1;
        let [x, y] = encoded(context, last)?;
        let mut proof = site.at(syn_call(
            key.last,
            [
                self.folded(context, site, last, sides)?,
                self.piece(context, site, last, sides)?,
                x,
                y,
                own(context, last)?,
            ],
        ));
        for index in (0..last).rev() {
            let [x, y] = encoded(context, index)?;
            let (mut s, mut u) = (Vec::new(), Vec::new());
            for after in index + 1..count {
                let [this, that] = encoded(context, after)?;
                s.push(this);
                u.push(that);
            }
            proof = site.at(syn_call(
                key.then,
                [
                    self.folded(context, site, index, sides)?,
                    self.piece(context, site, index, sides)?,
                    x,
                    y,
                    joined(site, hash, None, s),
                    joined(site, hash, None, u),
                    own(context, index)?,
                    self.compared(context, site, sides)?,
                    proof,
                ],
            ));
        }

        Ok(proof)
    }

    /// A proof that the comparison with its sides swapped is the comparison flipped: the first value's own law, and for each value after it the step's law over the proof so far and that value's own, and `Eq/refl()` where there is nothing to compare.
    ///
    /// **A step's answers are written.** The step's law takes the fold so far and the value's answer, each way round, as arguments: left to inference, one that stands under `Ordering/flip` is solved as the comparison unfolded, a recursion written out that the totality check follows no witness into, and a family nested through a container's witness would have no law.
    fn flipped(
        &self,
        context: &mut Context,
        site: &Site<'_>,
        sides: [Side<'_>; 2],
    ) -> Result<Lowered, Error> {
        let laws = self.row.laws;
        let count = self.values.len();
        if count == 0 {
            return Ok(reflexive(context, site.extent));
        }

        let own = |context: &mut Context, index: usize| {
            let operands = self.read(index, sides).to_vec();
            self.applied(context, site, laws.flips, index, operands)
        };
        let mut proof = own(context, 0)?;
        for index in 1..count {
            let next = own(context, index)?;
            let rest = ignoring(context, 1, next);
            proof = site.at(syn_call(laws.then_flips, [proof, rest]));
        }

        Ok(proof)
    }

    /// A proof that the comparison's answers at the three sides chain: the first value's answers, by the law every order has, and for each value after it the step's law over the proof so far and that value's, its answers written as [`Pieces::flipped`]'s are, and `True/qed()` where there is nothing to compare, three `eq`s chaining by reduction.
    ///
    /// A value's part is that law at its three sides and nothing else: the law takes no bound, so a law that recurses through its witness applies it at parameters alone.
    fn chained(
        &self,
        context: &mut Context,
        site: &Site<'_>,
        sides: [Side<'_>; 3],
    ) -> Result<Lowered, Error> {
        let row = self.row;
        let count = self.values.len();
        if count == 0 {
            return Ok(site.at(syn_call(context.syntax().proof.true_qed, [])));
        }

        let own = |context: &mut Context, index: usize| {
            let (classified, premise) = self.values[index];
            let operands = self.read(index, sides).to_vec();
            lemma_call(
                context,
                site,
                (row.laws.chains, row.laws.flips),
                classified,
                premise,
                operands,
            )
        };
        let mut proof = own(context, 0)?;
        for index in 1..count {
            let next = own(context, index)?;
            let rest = ignoring(context, 2, next);
            proof = site.at(syn_call(row.laws.chains_then, [proof, rest]));
        }

        Ok(proof)
    }

    /// Each value's equation from `held`, a proof that the comparison answers `eq`, in the values' order, beside the proofs it binds on the way, outermost first: the concept's own law at a value gives that value's equation from its answer being `eq`.
    ///
    /// **The hypothesis is taken apart a step at a time.** Each answer is stepped after the ones before it, so each shorter fold is the first answer of the next step, bound once, and a value's own answer is the second.
    fn equations(
        &self,
        context: &mut Context,
        site: &Site<'_>,
        sides: [Side<'_>; 2],
        held: &Free,
    ) -> Result<Equations, Error> {
        let laws = self.row.laws;
        let count = self.values.len();

        // `prefixes[n]` proves the first `count - n` answers fold to `eq`.
        let mut prefixes = vec![*held];
        let mut bound = Vec::new();
        for length in (1..count).rev() {
            let longer = Lowered::free_var(&prefixes[prefixes.len() - 1]);
            let before = self.folded(context, site, length, sides)?;
            let last = self.piece(context, site, length, sides)?;
            let binder = context.fresh(None);
            bound.push((
                binder,
                site.at(syn_call(laws.then_first, [before, last, longer])),
            ));
            prefixes.push(binder);
        }

        let equations = (0..count)
            .map(|index| {
                let prefix = Lowered::free_var(&prefixes[count - index - 1]);
                let evidence = match index {
                    0 => prefix,
                    _ => {
                        let before = self.folded(context, site, index, sides)?;
                        let own = self.piece(context, site, index, sides)?;
                        site.at(syn_call(laws.then_second, [before, own, prefix]))
                    }
                };
                let arguments = self
                    .read(index, sides)
                    .into_iter()
                    .chain([evidence])
                    .collect();
                let proof = self.applied(context, site, laws.eq, index, arguments)?;

                Ok((self.values[index].0.position, proof))
            })
            .collect::<Result<_, Error>>()?;

        Ok(Equations { bound, equations })
    }
}

/// How `left` orders against `right`, as an `Ordering`-valued term over the two binders.
///
/// **The constructors decide first, and the payloads only where they agree.** [`compare`]'s shape cannot serve here: its inner match names the one constructor the outer arm committed to and gives every other tag a *constant* default, and a constant cannot name the tag the answer depends on — a mismatched pair orders by which constructor is which. Deciding by ordinal up front costs two extra matches and stays linear in the constructor count, where an arm per pair would be quadratic in it.
fn order(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: OrdDerivation,
    left: &Free,
    right: &Free,
) -> Result<Lowered, Error> {
    match subject {
        Subject::Struct { name, decl, params } => {
            let parts = struct_parts(context, site, name, decl, params, left)?;
            let sides: [Side<'_>; 2] = [&projected(left, name), &projected(right, name)];
            Pieces::new(row, &parts).compared(context, site, sides)
        }
        Subject::Induct { name, decl, params } => {
            let family = (name, decl, params.as_slice());
            let left_tag = ordinal(context, site, family, left);
            let right_tag = ordinal(context, site, family, right);
            let same = lockstep(context, site, family, row, left, right)?;
            Ok(site.at(syn_call(row.by_tag, [left_tag, right_tag, same])))
        }
    }
}

/// `value`'s constructor as its declaration position, one arm per constructor: the ordinal `by_tag` orders on, and the thing a constant default has no way to carry.
fn ordinal(context: &mut Context, site: &Site<'_>, family: Family<'_>, value: &Free) -> Lowered {
    by_constructor(context, site, family, value, |index| {
        Lowered::num_lit(Numeral::Natural(Natural::from(index)))
    })
}

/// A match on `value` with an arm a constructor, each at what `at` writes of its declaration position, no payload read.
fn by_constructor(
    context: &mut Context,
    site: &Site<'_>,
    (name, decl, params): Family<'_>,
    value: &Free,
    at: impl Fn(usize) -> Lowered,
) -> Lowered {
    let mut arms = Vec::new();
    for (index, (tag, signature)) in decl.constructors().iter().enumerate() {
        let constructor = constructor_of((name, decl, params), tag, signature);
        let binders = constructor.binders(context);
        arms.push((
            tag.clone(),
            constructor
                .plicities()
                .into_iter()
                .zip(binders)
                .collect::<Vec<_>>(),
            at(index),
        ));
    }

    let goal = goal(context);
    site.at(Lowered::induct_match_marked(
        *name,
        Lowered::free_var(value),
        goal,
        arms,
        None,
    ))
}

/// The comparison of two values at one constructor: the payloads' answers folded, read where both are matched at it, and `Ordering/eq` anywhere else, which `by_tag` consults only where the ordinals already agreed.
///
/// **Only a constructor that holds a value has an arm.** Two values at any other are `eq` with nothing read, which the default answers for them all; and where no constructor holds one the comparison is `eq` itself, since a match with a default alone would stand until its value is known.
fn lockstep(
    context: &mut Context,
    site: &Site<'_>,
    (name, decl, params): Family<'_>,
    row: OrdDerivation,
    left: &Free,
    right: &Free,
) -> Result<Lowered, Error> {
    let mut arms = Vec::new();
    for (tag, signature) in decl.constructors() {
        let constructor = Constructor {
            owner: name,
            tag: tag.as_str(),
            signature,
            params,
        };
        let lefts = constructor.binders(context);
        let rights = constructor.binders(context);
        let parts = constructor.parts(context, site, &lefts, left)?;
        let sides: [Side<'_>; 2] = [
            &|position| Lowered::free_var(&lefts[position]),
            &|position| Lowered::free_var(&rights[position]),
        ];
        let pieces = Pieces::new(row, &parts);
        if pieces.values.is_empty() {
            continue;
        }
        let compared = pieces.compared(context, site, sides)?;
        let plicities = constructor.plicities();

        // The default is unreachable — `by_tag` consults this term only where the ordinals already agreed, so the right is at the same constructor — but a one-arm match still owes one.
        let inner = site.at(Lowered::induct_match_marked(
            *name,
            Lowered::free_var(right),
            goal(context),
            [(
                tag.clone(),
                plicities
                    .iter()
                    .copied()
                    .zip(rights.iter().copied())
                    .collect::<Vec<_>>(),
                compared,
            )],
            Some(Lowered::apply(
                Lowered::written(Global::Authored(row.eq.authored())),
                Vec::<Lowered>::new(),
            )),
        ));
        arms.push((
            tag.clone(),
            plicities.into_iter().zip(lefts).collect::<Vec<_>>(),
            inner,
        ));
    }

    if arms.is_empty() {
        return Ok(site.at(syn_call(row.eq, [])));
    }

    // Every constructor has its arm where each holds a value, and a default would then be reached by none.
    let default = (arms.len() < decl.constructors().len()).then(|| site.at(syn_call(row.eq, [])));
    let goal = goal(context);
    Ok(site.at(Lowered::induct_match_marked(
        *name,
        Lowered::free_var(left),
        goal,
        arms,
        default,
    )))
}

/// Whether some constructor holds a value, which the comparison reads. Where none does, two values at one constructor are `eq` ([`lockstep`]), so `flips` and `trans` ask nothing of the payloads and match neither value.
fn holds_a_value(
    context: &mut Context,
    site: &Site<'_>,
    (name, decl, params): Family<'_>,
    value: &Free,
) -> Result<bool, Error> {
    for (tag, signature) in decl.constructors() {
        let constructor = constructor_of((name, decl, params), tag, signature);
        let binders = constructor.binders(context);
        let parts = constructor.parts(context, site, &binders, value)?;
        if parts
            .iter()
            .any(|classified| matches!(classified.part, Part::Value { .. }))
        {
            return Ok(true);
        }
    }

    Ok(false)
}

/// The constructor `tag` of an inductive, at the key's parameters.
fn constructor_of<'a>(
    (name, _, params): Family<'a>,
    tag: &'a Atom,
    signature: &'a InductParam,
) -> Constructor<'a> {
    Constructor {
        owner: name,
        tag: tag.as_str(),
        signature,
        params,
    }
}

/// A match on the first of `values` with an arm a constructor, and inside each arm a match on every other value in turn, around the body `at` writes where all of them stand at that constructor, over the payloads each binds there.
///
/// **Two values at two constructors are closed by the equation of their positions.** `ties` holds, for each value after the first, a proof that its position is the one before it's, which `by_tag`'s laws hand the body or the hypothesis gives. At two different constructors that is an equation of two different numerals, so the arm is its match with no arm: no payload is read there, and a law over three values has two such arms a pair of constructors, where an arm a triple would be cubic in them.
fn facing<const N: usize>(
    context: &mut Context,
    site: &Site<'_>,
    (name, decl, params): Family<'_>,
    row: OrdDerivation,
    (values, ties): ([&Free; N], &[&Free]),
    at: &mut Facing<'_, N>,
) -> Result<Lowered, Error> {
    let constructor = |tag, signature| constructor_of((name, decl, params), tag, signature);
    let arm = |constructor: &Constructor<'_>, tag: &Atom, binders: &[Free], body: Lowered| {
        (
            tag.clone(),
            constructor
                .plicities()
                .into_iter()
                .zip(binders.iter().copied())
                .collect::<Vec<_>>(),
            body,
        )
    };

    let mut arms = Vec::new();
    for (tag, signature) in decl.constructors() {
        let agreed = constructor(tag, signature);
        let bound = values.map(|_| agreed.binders(context));
        let parts = agreed.parts(context, site, &bound[0], values[0])?;
        let readers = bound
            .each_ref()
            .map(|binders| move |position: usize| Lowered::free_var(&binders[position]));
        let sides = readers.each_ref().map(|reader| reader as Side<'_>);
        let mut body = at(context, &Pieces::new(row, &parts), sides)?;

        for ((value, binders), tie) in values.iter().zip(&bound).skip(1).zip(ties).rev() {
            let mut facing = Vec::new();
            for (other, other_signature) in decl.constructors() {
                if other == tag {
                    facing.push(arm(&agreed, tag, binders, body.clone()));
                    continue;
                }
                let apart = constructor(other, other_signature);
                let payloads = apart.binders(context);
                let closed = site.at(Lowered::induct_match_marked(
                    Global::Authored(context.syntax().equality.family.authored()),
                    Lowered::free_var(tie),
                    goal(context),
                    Vec::<(Atom, Vec<(Plicity, Free)>, Lowered)>::new(),
                    None,
                ));
                facing.push(arm(&apart, other, &payloads, closed));
            }
            body = site.at(Lowered::induct_match_marked(
                *name,
                Lowered::free_var(value),
                goal(context),
                facing,
                None,
            ));
        }
        arms.push(arm(&agreed, tag, &bound[0], body));
    }

    let goal = goal(context);
    Ok(site.at(Lowered::induct_match_marked(
        *name,
        Lowered::free_var(values[0]),
        goal,
        arms,
        None,
    )))
}

/// `flips`: that `ord` answers the flipped answer with its operands swapped, as a function of the two.
///
/// A struct's is its fields' ([`Pieces::flipped`]). An inductive's is `by_tag`'s law at the two positions, handed the payloads' part where the positions are one ([`facing`]), which is `Eq/refl()` where no constructor holds a value ([`holds_a_value`]).
fn flipped_with_operands(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: OrdDerivation,
) -> Result<Lowered, Error> {
    let left = context.fresh(None);
    let right = context.fresh(None);

    let proof = match subject {
        Subject::Struct { name, decl, params } => {
            let parts = struct_parts(context, site, name, decl, params, &left)?;
            let sides: [Side<'_>; 2] = [&projected(&left, name), &projected(&right, name)];
            Pieces::new(row, &parts).flipped(context, site, sides)?
        }
        Subject::Induct { name, decl, params } => {
            let family = (name, decl, params.as_slice());
            let tie = context.fresh(None);
            let payloads = match holds_a_value(context, site, family, &left)? {
                true => facing(
                    context,
                    site,
                    family,
                    row,
                    ([&left, &right], &[&tie]),
                    &mut |context, pieces, sides| pieces.flipped(context, site, sides),
                )?,
                false => reflexive(context, site.extent),
            };
            let tied = Lowered::func([(tie, Lowered::hole(context.mint_metavar()))], payloads);
            site.at(syn_call(row.laws.by_tag_flips, [tied]))
        }
    };

    Ok(Lowered::func(
        [left, right].map(|binder| (binder, Lowered::hole(context.mint_metavar()))),
        proof,
    ))
}

/// `trans`: that `ord` as a relation carries across a middle value, as a function of the three and of the two bounds.
///
/// The three answers chain ([`Pieces::chained`]), a struct's through its fields and an inductive's through `by_tag`'s law at the three positions, handed the payloads' part where the positions are one ([`facing`]), which is `True/qed()` where no constructor holds a value ([`holds_a_value`]); and the third of three answers that chain is `lt` or `eq` where the first two are. The three comparisons that law is over are built again and written, as a step's answers are.
fn carried_across(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: OrdDerivation,
) -> Result<Lowered, Error> {
    let first = context.fresh(None);
    let middle = context.fresh(None);
    let last = context.fresh(None);
    let below = context.fresh(None);
    let above = context.fresh(None);

    let chained = match subject {
        Subject::Struct { name, decl, params } => {
            let parts = struct_parts(context, site, name, decl, params, &first)?;
            let sides: [Side<'_>; 3] = [
                &projected(&first, name),
                &projected(&middle, name),
                &projected(&last, name),
            ];
            Pieces::new(row, &parts).chained(context, site, sides)?
        }
        Subject::Induct { name, decl, params } => {
            let family = (name, decl, params.as_slice());
            let ties = [context.fresh(None), context.fresh(None)];
            let payloads = match holds_a_value(context, site, family, &first)? {
                true => facing(
                    context,
                    site,
                    family,
                    row,
                    ([&first, &middle, &last], &[&ties[0], &ties[1]]),
                    &mut |context, pieces, sides| pieces.chained(context, site, sides),
                )?,
                false => site.at(syn_call(context.syntax().proof.true_qed, [])),
            };
            let tied = Lowered::func(
                ties.map(|tie| (tie, Lowered::hole(context.mint_metavar()))),
                payloads,
            );
            site.at(syn_call(row.laws.by_tag_chains, [tied]))
        }
    };
    let compared = [
        order(context, site, subject, row, &first, &middle)?,
        order(context, site, subject, row, &middle, &last)?,
        order(context, site, subject, row, &first, &last)?,
    ];
    let proof = site.at(syn_call(
        row.laws.chains_le,
        compared.into_iter().chain([
            chained,
            Lowered::free_var(&below),
            Lowered::free_var(&above),
        ]),
    ));

    Ok(Lowered::func(
        [first, middle, last, below, above]
            .map(|binder| (binder, Lowered::hole(context.mint_metavar()))),
        proof,
    ))
}

/// `eq`: that two values `ord` answers `eq` at are one, as a function of the two and of the proof that it does.
///
/// Each value's equation comes from its answer being `eq` ([`Pieces::equations`]). A struct's are matched in turn over a variable for each field ([`matched_over_fields`]), and an inductive's at one constructor ([`matched_all`]), under the equation of the two positions `by_tag`'s law reads off the hypothesis ([`facing`]).
fn equal_where_tied(
    context: &mut Context,
    site: &Site<'_>,
    subject: &Subject,
    row: OrdDerivation,
) -> Result<Lowered, Error> {
    let left = context.fresh(None);
    let right = context.fresh(None);
    let held = context.fresh(None);

    let proof = match subject {
        Subject::Struct { name, decl, params } => {
            let parts = struct_parts(context, site, name, decl, params, &left)?;
            let sides: [Side<'_>; 2] = [&projected(&left, name), &projected(&right, name)];
            let equal = Pieces::new(row, &parts).equations(context, site, sides, &held)?;
            matched_over_fields(
                context,
                site,
                (name, decl, params.as_slice()),
                [&left, &right],
                equal,
            )
        }
        Subject::Induct { name, decl, params } => {
            let family = (name, decl, params.as_slice());
            let left_tag = ordinal(context, site, family, &left);
            let right_tag = ordinal(context, site, family, &right);
            let same = lockstep(context, site, family, row, &left, &right)?;
            let positions = site.at(syn_call(
                row.laws.by_tag_tied,
                [left_tag, right_tag, same, Lowered::free_var(&held)],
            ));
            let tie = context.fresh(None);
            let payloads = facing(
                context,
                site,
                family,
                row,
                ([&left, &right], &[&tie]),
                &mut |context, pieces, sides| {
                    let equal = pieces.equations(context, site, sides, &held)?;
                    let reads = |position: usize| (sides[0](position), sides[1](position));
                    let values = [&left, &right].map(Lowered::free_var);

                    Ok(matched_all(
                        context,
                        site.extent,
                        Vec::new(),
                        (values, &reads),
                        equal,
                    ))
                },
            )?;
            Lowered::let_(
                &tie,
                Lowered::hole(context.mint_metavar()),
                positions,
                payloads,
            )
        }
    };

    Ok(Lowered::func(
        [left, right, held].map(|binder| (binder, Lowered::hole(context.mint_metavar()))),
        proof,
    ))
}
