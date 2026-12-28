//! A file of Curios/Core read back into the module it writes, and the entry a program closes with.
//!
//! **Each item stands where it is written.** A declaration and a test's definition each make the item the text writes at its place, and the declarations of one recursion, which stand together and each state its name, `#{rec = /even}`, the one item that holds them. A nominal declaration's formers and a family's constructors are what its entries make of them ([`Item::made`]), so a module neither lacks one nor holds one apart from its declaration, and a definition is never declared one.
//!
//! **A recursion's members name one another by their paths at its own instance**, as a group opened to be written names them ([`RecItem::definitions`]); each such reference is the group's own binder again where the group is made.

use {
    super::{
        Fields, ReadError, Reader, Refusal, concept_entry_read, core_read, family_entry_read,
        malformed, record_entry_read, signature_read, universe_context_read, value_bool,
        value_global, value_list, value_span, value_term, value_variant,
    },
    crate::{
        CoreFile, CoreForeign, CoreHead, CoreItem, CoreText, CoreValue, FormScope, LetSignature,
        Spellable, Spelling, TopConcept, TopDef, TopTest, concept_supers_read_off,
    },
    curios_common::{Span, SyntaxRegistry},
    curios_core::{
        Build, ConceptDecl, Definition, DefinitionKind, Definitions, Entrypoint, Foreign, Global,
        Item, Nominal, Nominals, RecItem, Sort, Subterm, Term, UniverseContext,
    },
    std::{collections::BTreeSet, mem, rc::Rc},
};

/// The module `file` writes, and the entry it closes with where it is a program's: read over `scope`, which a test's form is made against.
pub fn to_core(
    file: &CoreFile,
    scope: &FormScope,
) -> Result<(Definitions, Option<Entrypoint>), ReadError> {
    let mut reader = Reader::new(scope);
    let mut written = Vec::new();
    // The recursions read so far, each a run of declarations that ended where another began.
    let mut ended = BTreeSet::new();
    let mut items = file.items.iter().peekable();
    while let Some(item) = items.next() {
        if let Some((name, stated)) = recursion_stated(item)? {
            if !ended.insert(name) {
                return Err(ReadError::at(
                    Refusal::PartedRecursion(name.faithful().to_string()),
                    value_span(stated),
                ));
            }
            let mut members = vec![item];
            while let Some(next) = items.peek() {
                match recursion_stated(next)? {
                    Some((other, _)) if other == name => members.push(next),
                    _ => break,
                }
                items.next();
            }
            if declared_by(item) != Some(name) {
                return Err(malformed("a recursion's name, its first member's", stated));
            }
            written.push(recursion_read(&members, &mut reader)?);
            continue;
        }
        let alone = match item {
            CoreItem::Def(definition) => {
                let mut fields = Fields::of(&definition.core.fields, definition.label.span())?;
                let alone = definition_read(definition, &mut fields, &mut reader)?;
                fields.finish()?;
                Item::Def(Box::new(alone))
            }
            CoreItem::Induct(_) | CoreItem::Struct(_) | CoreItem::Concept(_) => {
                Item::Nominal(nominals_read(&[item], &mut reader)?)
            }
            CoreItem::Test(test) => Item::Def(Box::new(test_read(test, &mut reader)?)),
            CoreItem::Foreign(foreign) => {
                Item::Foreign(Box::new(foreign_read(foreign, &mut reader)?))
            }
        };
        if let Some(name) = names_itself(&alone) {
            return Err(ReadError::at(
                Refusal::UnstatedRecursion(name.faithful().to_string()),
                written_at(item),
            ));
        }
        written.push(alone);
    }
    let definitions = Definitions {
        items: written.into(),
    };
    let entry = file
        .entry
        .as_ref()
        .map(|entry| {
            Ok(Entrypoint {
                body: core_read(&entry.body, &mut reader)?,
                type_: entry
                    .type_
                    .as_ref()
                    .map(|type_| core_read(type_, &mut reader))
                    .transpose()?,
            })
        })
        .transpose()?;

    Ok((definitions, entry))
}

/// [`to_core`], the closing term put at `at`, the type a question puts it at: where the text states a type for it, that type held to `at` by Core's equality, which reads no position, and refused at the place it is written where it is another.
pub fn to_core_at(
    file: &CoreFile,
    scope: &FormScope,
    at: &Term,
    syntax: &SyntaxRegistry,
) -> Result<(Definitions, Option<Entrypoint>), ReadError> {
    let (definitions, entry) = to_core(file, scope)?;
    let entry = entry
        .map(|entry| match entry.type_ {
            Some(stated) if stated != *at => Err(ReadError::at(
                Refusal::PutElsewhere(at.spelled(&Rc::new(Spelling::new(syntax))).to_string()),
                file.entry
                    .as_ref()
                    .and_then(|written| written.type_.as_ref())
                    .and_then(crate::Term::span),
            )),
            _ => Ok(Entrypoint {
                body: entry.body,
                type_: Some(at.clone()),
            }),
        })
        .transpose()?;

    Ok((definitions, entry))
}

/// A `foreign`: its name, what a call of it takes and what a call answers, under the scheme its decorator states.
fn foreign_read(written: &CoreForeign, reader: &mut Reader<'_>) -> Result<Foreign, ReadError> {
    let mut fields = Fields::of(&written.core.fields, written.label.span())?;
    let universe_context = scheme_read(&mut fields)?;
    fields.finish()?;

    Ok(Foreign {
        name: written.core.name,
        universe_context,
        signature: signature_read(&written.signature, reader)?,
    })
}

/// The definition a test's form implies, `test /t => value`, made against the scope's test type.
fn test_read(test: &TopTest<CoreText>, reader: &mut Reader<'_>) -> Result<Definition, ReadError> {
    let span = test.label.span();
    Fields::of(&test.core.fields, span)?.finish()?;
    let scope = reader.scope();
    let tested = Global::Authored(scope.syntax.test.test_type.qualifier());
    let declaration = scope
        .entries
        .get(&tested)
        .and_then(|entry| entry.record())
        .ok_or_else(|| ReadError::at(Refusal::Undeclared(tested.faithful().to_string()), span))?;
    let value = core_read(&test.body, reader)?;

    Ok(Definition::test(test.core.name, value, tested, declaration))
}

/// The declaration of `alone`, an item whose text states no recursion, that names itself in its type or its value: a recursion all the same, whose member's name is bound by the item that holds it, where this one's stands for nothing declared yet. `None` for a nominal item, which binds the names it declares.
///
/// **Asked here, where such a declaration is made.** Elaboration closes each that names itself into a recursion, so a text alone writes one, and the certifier finds the name undeclared only where a rule types it: in an arm no value takes, none does.
fn names_itself(alone: &Item) -> Option<Global> {
    alone
        .schemes()
        .into_iter()
        .find(|(name, _, stated)| stated.iter().any(|term| term.mentions_declaration(name)))
        .map(|(name, ..)| name)
}

/// The recursion `item` states it is a member of, by the name `#{rec = /even}` gives it, beside where that is stated: a definition's or a nominal declaration's, nothing else being a member of one.
fn recursion_stated(item: &CoreItem) -> Result<Option<(Global, &CoreValue)>, ReadError> {
    let core = match item {
        CoreItem::Def(definition) => &definition.core,
        CoreItem::Induct(family) => &family.core,
        CoreItem::Struct(record) => &record.core,
        CoreItem::Concept(concept) => &concept.core,
        CoreItem::Foreign(_) | CoreItem::Test(_) => return Ok(None),
    };

    core.fields
        .iter()
        .find(|field| field.label.as_str() == RECURSION)
        .map(|field| Ok((value_global(&field.value)?, &field.value)))
        .transpose()
}

/// The field a declaration's decorator names its recursion under.
const RECURSION: &str = "rec";

/// The field a recursion's member states its inhabitant under, a value of its type ([`RecMemberScopes::inhabitant`](curios_core::RecMemberScopes::inhabitant)).
const INHABITANT: &str = "inhabitant";

/// The name `item` declares, where it is a member of a recursion.
fn declared_by(item: &CoreItem) -> Option<Global> {
    match item {
        CoreItem::Def(definition) => Some(definition.core.name),
        CoreItem::Induct(family) => Some(family.core.name),
        CoreItem::Struct(record) => Some(record.core.name),
        CoreItem::Concept(concept) => Some(concept.core.name),
        CoreItem::Foreign(_) | CoreItem::Test(_) => None,
    }
}

/// The recursion whose members are `members`, of one kind: definitions, or nominal declarations written under one word.
fn recursion_read(members: &[&CoreItem], reader: &mut Reader<'_>) -> Result<Item, ReadError> {
    let kind = mem::discriminant(members[0]);
    if let Some(other) = members
        .iter()
        .find(|member| mem::discriminant(**member) != kind)
    {
        return Err(ReadError::at(Refusal::MixedRecursion, written_at(other)));
    }

    match members[0] {
        CoreItem::Def(_) => definitions_read(members, reader),
        _ => Ok(Item::Nominal(nominals_read(members, reader)?)),
    }
}

/// Refuse a recursion whose members, read under `schemes`, do not all state its first's: a member's levels and sorts are the recursion's, positionally.
fn one_scheme<'c>(
    members: &[&CoreItem],
    mut schemes: impl Iterator<Item = &'c UniverseContext>,
) -> Result<(), ReadError> {
    let first = schemes.next().expect("a recursion has a member");
    match schemes.position(|scheme| scheme != first) {
        Some(past) => Err(ReadError::at(
            Refusal::Malformed("one scheme over a recursion, which each of its members states"),
            written_at(members[past + 1]),
        )),
        None => Ok(()),
    }
}

/// A recursion of definitions as the item it writes.
fn definitions_read(members: &[&CoreItem], reader: &mut Reader<'_>) -> Result<Item, ReadError> {
    let (read, held) = reader.grouped(|reader| {
        members
            .iter()
            .map(|member| match member {
                CoreItem::Def(definition) => member_read(definition, reader),
                _ => unreachable!("a recursion of definitions holds no other kind"),
            })
            .collect::<Result<Vec<_>, _>>()
    })?;
    let (read, inhabitants): (Vec<_>, Vec<_>) = read.into_iter().unzip();
    one_scheme(
        members,
        read.iter().map(|definition| &definition.universe_context),
    )?;
    // What a member names of another by an instance is the global, put back once the group has bound what it names by its path.
    let instances = |term: &Term| {
        held.iter().fold(term.clone(), |term, (local, instance)| {
            term.replace_term(&Term::free_var(local), instance)
        })
    };
    let locals = read
        .iter()
        .map(|definition| reader.fresh(Some(&definition.name.faithful().to_string())))
        .collect::<Vec<_>>();
    let references = read
        .iter()
        .zip(&locals)
        .map(|(definition, local)| {
            let instance = definition.universe_context.identity_instance();
            (
                Term::instance(definition.name, instance),
                Term::free_var(local),
            )
        })
        .collect::<Vec<_>>();
    // A term of the group's as the group holds it: a member it names by its path is the group's binder.
    let grouped = |term: &Term| {
        let bound = references
            .iter()
            .fold(term.clone(), |term, (reference, binder)| {
                term.replace_term(reference, binder)
            });

        instances(&bound)
    };
    let inhabitants = inhabitants
        .iter()
        .map(|inhabitant| inhabitant.as_ref().map(grouped))
        .collect();
    let definitions = read
        .into_iter()
        .zip(&locals)
        .map(|(definition, local)| {
            let definition = Definition {
                type_: grouped(&definition.type_),
                body: grouped(&definition.body),
                ..definition
            };
            (*local, definition)
        })
        .collect();
    let rec = RecItem::try_new(definitions).expect("the members state one scheme");

    Ok(Item::Rec(rec.with_inhabitants(&locals, inhabitants)))
}

/// A recursion's member under its decorator, beside what it states as its inhabitant, a term over the whole group as its body is.
fn member_read(
    written: &TopDef<CoreText>,
    reader: &mut Reader<'_>,
) -> Result<(Definition, Option<Term>), ReadError> {
    let mut fields = Fields::of(&written.core.fields, written.label.span())?;
    fields.take(RECURSION);
    let inhabitant = fields
        .take(INHABITANT)
        .map(|value| core_read(&value_term(value)?, reader))
        .transpose()?;
    let definition = definition_read(written, &mut fields, reader)?;
    fields.finish()?;

    Ok((definition, inhabitant))
}

/// Nominal declarations of one kind as the item holding their entries: one that no other needs, or a recursion's members.
fn nominals_read(forms: &[&CoreItem], reader: &mut Reader<'_>) -> Result<Nominals, ReadError> {
    let entries = forms
        .iter()
        .map(|form| match form {
            CoreItem::Induct(form) => {
                entry_read(&form.core, form.label.span(), |scheme, fields| {
                    family_entry_read(form, scheme, fields, reader).map(Nominal::Inductive)
                })
            }
            CoreItem::Struct(form) => {
                entry_read(&form.core, form.label.span(), |scheme, fields| {
                    record_entry_read(form, scheme, fields, reader).map(Nominal::Struct)
                })
            }
            CoreItem::Concept(form) => {
                entry_read(&form.core, form.label.span(), |scheme, fields| {
                    concept_read(form, scheme, fields, reader)
                })
            }
            CoreItem::Def(_) | CoreItem::Foreign(_) | CoreItem::Test(_) => {
                unreachable!("a nominal declaration's form")
            }
        })
        .collect::<Result<Vec<_>, _>>()?;
    one_scheme(
        forms,
        entries.iter().map(|(_, entry)| entry.universe_context()),
    )?;

    Ok(Nominals::new(entries))
}

/// Where the name `item` declares is written.
fn written_at(item: &CoreItem) -> Option<&Span> {
    match item {
        CoreItem::Def(definition) => definition.label.span(),
        CoreItem::Induct(family) => family.label.span(),
        CoreItem::Struct(record) => record.label.span(),
        CoreItem::Concept(concept) => concept.label.span(),
        CoreItem::Foreign(foreign) => foreign.label.span(),
        CoreItem::Test(test) => test.label.span(),
    }
}

/// A nominal declaration's form, headed by `core` and written at `span`, as the name it declares and its entry, which `read` reads of it under the scheme its decorator states. A former is made of its entry, so its decorator states nothing of one.
fn entry_read(
    core: &CoreHead,
    span: Option<&Span>,
    read: impl FnOnce(&UniverseContext, &mut Fields<'_>) -> Result<Nominal, ReadError>,
) -> Result<(Global, Nominal), ReadError> {
    let mut fields = Fields::of(&core.fields, span)?;
    fields.take(RECURSION);
    let scheme = scheme_read(&mut fields)?;
    let entry = read(&scheme, &mut fields)?;
    fields.finish()?;

    Ok((core.name, entry))
}

/// The sort a field holds, a sort as it is written and no term that comes to one.
fn sort_read(value: &CoreValue, reader: &mut Reader<'_>) -> Result<Sort, ReadError> {
    match &*core_read(&value_term(value)?, reader)? {
        Subterm::Sort(sort) => Ok(sort.clone()),
        _ => Err(malformed("a sort, `Type` or `Prop`", value)),
    }
}

/// One definition by its name, type and body, with what `fields`, its decorator's, state of any definition taken from them.
fn definition_read(
    written: &TopDef<CoreText>,
    fields: &mut Fields<'_>,
    reader: &mut Reader<'_>,
) -> Result<Definition, ReadError> {
    let universe_context = scheme_read(fields)?;
    let kind = fields.take("kind").map(kind_read).transpose()?;
    let proof = fields
        .take("proof")
        .map(value_bool)
        .transpose()?
        .unwrap_or(false);
    let value_sort = fields
        .take("value_sort")
        .map(|value| sort_read(value, reader))
        .transpose()?;
    let (type_, body) = match &written.signature {
        LetSignature::Name { type_, body } => (type_, body),
        LetSignature::Func(never) | LetSignature::Lambda(never) => match *never {},
    };
    let definition = Definition {
        name: written.core.name,
        kind: kind.unwrap_or(DefinitionKind::Authored),
        universe_context,
        proof,
        value_sort,
        type_: core_read(type_, reader)?,
        body: core_read(body, reader)?,
    };

    Ok(definition)
}

/// The scheme a declaration is read under: the one its decorator states, and an empty one where it states none.
fn scheme_read(fields: &mut Fields<'_>) -> Result<UniverseContext, ReadError> {
    fields
        .take("universe_context")
        .map_or(Ok(UniverseContext::empty()), universe_context_read)
}

/// A concept's entry from its form: its record, and its superclass edges read off the record where its `concept` decorator states none.
fn concept_read(
    concept: &TopConcept<CoreText>,
    scheme: &UniverseContext,
    fields: &mut Fields<'_>,
    reader: &mut Reader<'_>,
) -> Result<Nominal, ReadError> {
    let record = concept_entry_read(concept, scheme, fields, reader)?;
    let mut declaration = ConceptDecl {
        supers: concept_supers_read_off(&record),
    };
    if let Some(value) = fields.take("concept") {
        let mut own = super::value_fields(value)?;
        if let Some(supers) = own.take("supers") {
            declaration.supers = value_list(supers)?
                .iter()
                .map(value_global)
                .collect::<Result<_, _>>()?;
        }
        own.finish()?;
    }

    Ok(Nominal::Concept {
        concept: declaration,
        record,
    })
}

/// What a definition is declared as, where it is not what its keyword declares: `Witness` or `Test`. A constructor is no kind a definition states: it is its family's, which the family's form declares, so a definition stating itself one is refused here.
fn kind_read(value: &CoreValue) -> Result<DefinitionKind, ReadError> {
    let refused = || malformed("a definition's kind: `Witness` or `Test`", value);
    match value_variant(value).map_err(|_| refused())? {
        ("Witness", held) if held.is_empty() => Ok(DefinitionKind::Witness),
        ("Test", held) if held.is_empty() => Ok(DefinitionKind::Test),
        _ => Err(refused()),
    }
}
