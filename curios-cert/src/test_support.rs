//! What another crate's suite reads of the certifier and no judgment does: its errors by name, which the soundness board's records name a refusal by, a walk with its memos off, what a walk concluded of a program it refused, and the one door a candidate is put to the certifier through ([`Put`]).
//!
//! Behind the `test-support` feature, so no build that ships holds it, and compiled for this crate's own tests.

use {
    crate::{
        Certifier, Error, Filed, Globals, Making, Rechecked, Refusal, certify_declarations,
        check_rec_group,
        recheck::{
            Alongside, CertifiedBaseline, Changed, Visiting, refusals_from, verdicts_visiting,
        },
    },
    curios_common::{Candidates, Digest, Facet, fill, grown},
    curios_core::{
        Build, Certification, Declarations, Entry, Entrypoint, Free, Global, Item, Places, Program,
        Recursion, Subterm, Term, Totality, UniverseContext, Universes,
    },
    curios_surface::{CoreFile, FormScope, ReadError, SYNTAX, SyntaxRegistry, to_core, to_core_at},
    std::collections::BTreeSet,
};

/// What a candidate is put to the certifier under: the forms its text is read against, the units in scope, the registry its text names the compiler's declarations through, and the budget each judgment is restored to.
///
/// **One door for every attack on Core.** The soundness board puts a ticket's module through here and this crate's suites put theirs, so a ticket's record and a test's text are two ways of writing one candidate for one walk: what the board says of a ticket is what a suite would say of its text.
pub struct Put<'a> {
    /// What a text's forms are made against, where it is read over units in scope.
    pub scope: Option<&'a FormScope>,
    /// The units in scope, read where they stand; none where nothing is in scope.
    pub globals: Option<&'a Globals<'a>>,
    pub syntax: SyntaxRegistry,
    pub budget: u64,
}

/// Why a text put to the certifier wrote no module for it to walk.
#[derive(Debug)]
pub enum Unread {
    /// The text does not parse, or does not close as what it is put as: as the parser reports it, or what it closes with.
    Text(String),
    /// The reader refused the text, where the refusal stands in it.
    Read(ReadError),
}

impl Put<'_> {
    /// `read` handed what a text's forms are made against: [`Put::scope`], or an empty scope of [`Put::syntax`] where nothing is in scope.
    fn over_scope<R>(&self, read: impl FnOnce(&FormScope) -> R) -> R {
        match self.scope {
            Some(scope) => read(scope),
            None => read(&FormScope::over(self.syntax, [])),
        }
    }

    /// What `text` writes, Curios/Core read against [`Put::scope`]: the module, and the term it closes with where it closes with one.
    pub fn read(&self, text: &str) -> Result<(Declarations, Option<Entrypoint>), Unread> {
        let file = text
            .parse::<CoreFile>()
            .map_err(|error| Unread::Text(error.format()))?;

        self.over_scope(|scope| to_core(&file, scope))
            .map_err(Unread::Read)
    }

    /// What the walk says of `text` put as a proof of `False`: Curios/Core closing with a term put at the `False` the registry names, which the text states no other type for, by the reader's rule ([`to_core_at`]).
    pub fn core_text(&self, text: &str) -> Result<Rechecked<Declarations>, Unread> {
        let file = text
            .parse::<CoreFile>()
            .map_err(|error| Unread::Text(error.format()))?;
        let empty = Term::instance(
            Global::Authored(self.syntax.proof.false_type.qualifier()),
            Universes::default(),
        );
        let (declarations, entry) = self
            .over_scope(|scope| to_core_at(&file, scope, &empty, &self.syntax))
            .map_err(Unread::Read)?;
        let entry =
            entry.ok_or_else(|| Unread::Text("the text closes with no term to put".to_string()))?;

        Ok(self.module(&declarations, Some(&entry)))
    }

    /// What the walk says of `declarations`, and of `entry` where the module closes with one: the walk a compilation certifies a unit or a program by, answered as the module it accepted, its closing term checked among it.
    pub fn module(
        &self,
        declarations: &Declarations,
        entry: Option<&Entrypoint>,
    ) -> Rechecked<Declarations> {
        self.under(|globals| {
            refusals_from(
                Making::within(self.budget),
                declarations,
                entry,
                globals,
                None,
                Alongside::default(),
            )
            .0
            .module()
        })
    }

    /// [`Put::module`] over `baseline` as `certification` records it, taking what it can from what `store` holds: the walk a recompilation certifies a unit by.
    pub fn over(
        &self,
        declarations: &Declarations,
        baseline: &Declarations,
        certification: &Certification,
        store: Option<&dyn Candidates>,
    ) -> Rechecked<Declarations> {
        let (places, now) = (Places::of(baseline), Places::of(declarations));
        let baseline = Filed {
            declarations: baseline,
            places: &places,
            certification,
        };
        let records = store.map(|store| |item: &Digest| store.candidates(Facet::Judgment, item));

        self.under(|globals| {
            certify_declarations(
                declarations,
                self.budget,
                None,
                globals,
                Some(CertifiedBaseline {
                    baseline,
                    places: &now,
                }),
                Alongside {
                    records: &records
                        .iter()
                        .map(|records| records as _)
                        .collect::<Vec<_>>(),
                    settling: None,
                },
            )
            .0
        })
    }

    /// `walk` run over the units in scope.
    fn under<R>(&self, walk: impl FnOnce(&Globals) -> R) -> R {
        match self.globals {
            Some(globals) => walk(globals),
            None => walk(&Globals::default()),
        }
    }
}

/// What `text` writes, Curios/Core read with nothing in scope, panicking where it does not read.
fn read_alone(text: &str) -> (Declarations, Option<Entrypoint>) {
    let file = text
        .parse::<CoreFile>()
        .unwrap_or_else(|error| panic!("{}", error.format()));

    to_core(&file, &FormScope::over(SYNTAX, [])).unwrap_or_else(|refusal| panic!("{refusal:?}"))
}

/// The module `text` writes, Curios/Core read with nothing in scope and closing with no term: what a suite below the walk hands a judgment of a whole item or entry.
///
/// # Panics
///
/// Where the text does not read or closes with a term.
pub fn read_module(text: &str) -> Declarations {
    let (declarations, entry) = read_alone(text);
    assert!(entry.is_none(), "a module's text closes with no term");

    declarations
}

/// `a && b`, the match `/std` defines it as.
pub fn and(a: &str, b: &str) -> String {
    fill!(
        "#{goal = #BoolType} match ${a} | false => false | true => ${b} end",
        a,
        b
    )
}

/// `a || b`, the match `/std` defines it as.
pub fn or(a: &str, b: &str) -> String {
    fill!(
        "#{goal = #BoolType} match ${a} | false => ${b} | true => true end",
        a,
        b
    )
}

/// `Bool/not(a)`, the match `/std` defines it as.
pub fn not(a: &str) -> String {
    fill!(
        "#{goal = #BoolType} match ${a} | false => true | true => false end",
        a
    )
}

/// The term `text` closes with, Curios/Core read with nothing in scope and declaring nothing: a candidate a suite below the walk puts to one judgment.
///
/// # Panics
///
/// Where the text does not read, declares anything, or closes with no term.
pub fn term(text: &str) -> Term {
    let (declarations, entry) = read_alone(text);
    assert!(
        declarations.items.is_empty(),
        "a term's text declares nothing"
    );

    entry.expect("a term's text closes with it").body
}

/// Declare the members of `recursion` to `certifier` under their names, as its walk declares one it accepted.
pub fn hold(certifier: &mut Certifier, recursion: &Recursion) {
    let universes = UniverseContext::default();
    for index in 0..recursion.names().len() {
        certifier
            .define_member(
                recursion.definition(index, universes.identity_instance()),
                &universes,
            )
            .expect("a name is declared once");
    }
}

/// What `certifier`'s check answers of the recursion `text` writes, Curios/Core read with nothing in scope, its members declared where it stands.
///
/// # Panics
///
/// Where the text does not read, or writes other than one recursion.
pub fn checked(certifier: &mut Certifier, text: &str) -> Result<bool, Error> {
    let declarations = read_module(text);
    let items = declarations.items.iter().collect::<Vec<_>>();
    let [Item::Rec(rec)] = items.as_slice() else {
        panic!("one recursion")
    };
    let members = rec
        .exports()
        .iter()
        .map(|export| (export.name, &export.kind))
        .collect::<Vec<_>>();

    check_rec_group(certifier, &members, rec.group(), rec.universe_context())
        .map(|checked| !checked.unfounded)
}

/// Declare in `certifier` what `text` declares, Curios/Core read with nothing in scope, judging none of it and filing each name as shown to end, since each unfolds: each family's and record's entry, and each definition, a family's constructors among them, at its type with its body, a recursion's member as one of a recursion that ends, which a judgment would have to find ([`checked`]), as the module's check defines each (`define_as_stated`). What a suite below the walk reads its declarations from.
///
/// # Panics
///
/// Where the text does not read, closes with a term, or declares a name `certifier` holds.
pub fn declared(certifier: &mut Certifier, text: &str) {
    let (declarations, entry) = read_alone(text);
    assert!(entry.is_none(), "a declarations' text closes with no term");
    for item in declarations.items.iter() {
        for (name, nominal) in item.nominals() {
            if let Some(declaration) = nominal.inductive() {
                certifier
                    .declare_induct(name, declaration)
                    .expect("a name is declared once");
            }
            if let Some(record) = nominal.record() {
                certifier
                    .declare_struct(name, record)
                    .expect("a name is declared once");
            }
        }
        match item {
            Item::Rec(rec) => {
                for index in 0..rec.exports().len() {
                    certifier
                        .define_member(rec.member(index), rec.universe_context())
                        .expect("a name is declared once");
                }
            }
            _ => {
                for definition in item.definitions() {
                    certifier
                        .define(
                            &definition.name,
                            &definition.type_,
                            &definition.body,
                            &definition.universe_context,
                        )
                        .expect("a name is declared once");
                }
            }
        }
        if let Some(foreign) = item.foreign() {
            certifier
                .declare(&foreign.name, &foreign.type_(), &foreign.universe_context)
                .expect("a name is declared once");
        }
        for made in item.formers().into_iter().chain(item.constructors()) {
            certifier
                .define(&made.name, &made.type_, &made.body, &made.universe_context)
                .expect("a name is declared once");
        }
        for name in item.declared_names() {
            certifier.file_totality(&name, Totality::Total);
        }
    }
}

/// The term `text` closes with ([`term`]), its leading function literal opened at fresh locals, each assumed in `certifier` at its domain: the locals, and the body under them. How a suite below the walk puts a term to a judgment under hypotheses, each written as a binder of the literal.
pub fn opened(certifier: &mut Certifier, text: &str) -> (Vec<Free>, Term) {
    let term = term(text);
    let Subterm::Func(function) = &*term else {
        return (Vec::new(), term);
    };
    let mut cursor = function.telescope.cursor();
    let mut locals = Vec::new();
    while let Some(Entry { domain, .. }) = cursor.entry() {
        locals.push(certifier.advance_assumed(&mut cursor, &domain));
    }
    let body = cursor
        .body()
        .expect("a cursor past every entry holds its body");

    (locals, body)
}

/// The terms the tuple `term` holds, in order: how a text puts several terms under one context, the body of a literal [`opened`] opens.
///
/// # Panics
///
/// Where `term` is no tuple.
pub fn components(term: &Term) -> Vec<Term> {
    match &**term {
        Subterm::Tuple(tuple) => tuple.fields.clone(),
        _ => panic!("a tuple of the terms put under one context"),
    }
}

/// The terms the tuple `text` writes, Curios/Core read as [`term`] reads one: several terms over one set of free words, each word one local in every term.
///
/// # Panics
///
/// Where the text does not read, or writes other than a tuple of `N` terms.
pub fn terms<const N: usize>(text: &str) -> [Term; N] {
    components(&term(text))
        .try_into()
        .unwrap_or_else(|_| panic!("{N} terms"))
}

/// The locals the hypotheses `binders` writes open at in `certifier` ([`opened`]), and `terms`, several terms written over them ([`components`]): each, in order. A lone term is written with a trailing comma, a tuple of one.
///
/// # Panics
///
/// Where the text does not read, or holds other than `N` terms.
pub fn hypotheses<const N: usize>(
    certifier: &mut Certifier,
    binders: &str,
    terms: &str,
) -> (Vec<Free>, [Term; N]) {
    let (locals, opened) = opened(certifier, &format!("({binders}) => ({terms})"));
    let terms = components(&opened)
        .try_into()
        .unwrap_or_else(|_| panic!("{N} terms"));

    (locals, terms)
}

/// The terms [`hypotheses`] opens, where no test reads the locals themselves.
///
/// # Panics
///
/// Where the text does not read, or holds other than `N` terms.
pub fn under<const N: usize>(certifier: &mut Certifier, binders: &str, terms: &str) -> [Term; N] {
    hypotheses(certifier, binders, terms).1
}

/// `depth` levels of `node` over `base`, the text a doubling graph is written in: each level's operand, which `node` writes at `${below}` and again at `${again}`, written once and shared by its second occurrence under the share keys from `keys` on. A tree of `2^depth` leaves, and a graph of `depth + 1` nodes.
pub fn doubled(node: &str, base: &str, depth: usize, keys: usize) -> String {
    (keys..keys + depth).fold(base.to_string(), |operand, key| {
        fill!(
            node,
            below = fill!("#{share = ${key}} (${operand})", key, operand),
            again = fill!("#{share = ${key}} _", key)
        )
    })
}

/// Every refusal a walk over `program` reached, beside what it concluded of each definition, which a walk that refused anything files nowhere ([`Rechecked::Refused`]): where a suite reads the verdict on a recursion of a program refused for reaching it.
pub fn concluded<'s>(
    program: &Program,
    budget: u64,
    globals: &'s Globals<'s>,
) -> (Vec<Refusal>, Certification) {
    refusals_from(
        Making::within(budget),
        &program.declarations,
        Some(&program.entrypoint),
        globals,
        None,
        Alongside::default(),
    )
    .0
    .concluded()
}

/// The certifier's verdicts on the items of `declarations` at `chosen` alone, with its evaluation memos on or off (`memoized`), every other item standing on `baseline`'s record of it as a walk over a baseline leaves what it does not visit: a whole unit's walk made a share at a time, each share judged in the environment the whole walk gives it. An item outside the share that read one refused here is not kept over it, which says nothing of the share and is left out.
///
/// For `curios-prelude`'s `memo_parity_in`, which puts the prelude to the certifier both ways, a share to a test.
pub fn refusals_of_chosen<'s>(
    declarations: &Declarations,
    chosen: &BTreeSet<usize>,
    memoized: bool,
    budget: u64,
    globals: &'s Globals<'s>,
    (baseline, places): (Filed<'s>, &'s Places),
) -> Vec<Refusal> {
    let changed = Changed {
        items: chosen.clone(),
        lost: Vec::new(),
        visited: curios_core::Visited::of(chosen.clone()),
    };
    let making = match memoized {
        true => Making::within(budget),
        false => Making::forgetful(budget),
    };
    let over = CertifiedBaseline { baseline, places };
    let visiting = Visiting {
        changed: Some(changed),
        ..Visiting::default()
    };

    grown(|| {
        verdicts_visiting(
            making,
            declarations,
            None,
            globals,
            Some(over),
            Alongside::default(),
            visiting,
        )
    })
    .0
    .module()
    .into_refusals()
    .into_iter()
    .filter(|refusal| {
        let place = refusal.name.and_then(|name| places.place(&name));

        place.is_none_or(|place| chosen.contains(&place.item()))
    })
    .collect()
}
