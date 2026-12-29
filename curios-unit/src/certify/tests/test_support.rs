//! The walks the everyday walk's suites run, over a baseline and beside a cabinet, and the modules they put through them, written in Curios/Core (`curios_cert::test_support`).

use {
    crate::{test_support::*, *},
    curios_cert::{Error, Refusal, test_support::*},
    curios_common::{Blob, Candidates, Digest, Facet, Member, Qualifier, candidate_prefix, fill},
    curios_core::{Declarations, Global, Item, Places, Program, Term},
    std::{collections::BTreeSet, rc::Rc},
};

pub const BUDGET: u64 = 1_000_000;

pub fn global(symbol: &str) -> Global {
    Global::Authored(Qualifier::from([symbol]))
}

/// Whether `verdicts` refuse the declaration named `name` at the root, or the closing term where it is `None`, by an error `refusal` admits.
pub fn refuses(verdicts: &[Refusal], name: Option<&str>, refusal: impl Fn(&Error) -> bool) -> bool {
    verdicts
        .iter()
        .any(|verdict| verdict.name == name.map(global) && refusal(&verdict.error))
}

/// A unit a test puts in scope: a module no unit holds, with the places an environment reads it by and the record filed beside it.
pub struct AlreadyJudged {
    declarations: Declarations,
    places: Places,
    certification: Certification,
}

impl AlreadyJudged {
    /// `declarations` in scope beside `certification`, whichever walk filed it: what a walk over it accepted beside the record it filed, as [`already_judged`] mounts, or bytes no walk wrote, which a test mounts to state the claim's edge as a forger would, and nothing else mounts.
    pub fn with(declarations: &Declarations, certification: &Certification) -> Self {
        Self {
            declarations: declarations.clone(),
            places: Places::of(declarations),
            certification: certification.clone(),
        }
    }

    /// The environment a walk is handed: everything this unit puts in scope, and nothing else.
    pub fn globals(&self) -> Globals<'_> {
        mounted(&[self])
    }

    /// What the walk says of this unit compiled again over itself, its text what it was, with `globals` in scope now.
    pub fn again(&self, globals: &Globals<'_>) -> Rechecked<Declarations> {
        self.edited(&self.declarations, globals)
    }

    /// What the walk says of `declarations` over this unit as their baseline, with `globals` in scope now.
    pub fn edited(
        &self,
        declarations: &Declarations,
        globals: &Globals<'_>,
    ) -> Rechecked<Declarations> {
        Walks {
            globals: Some(globals),
            ..walks()
        }
        .over(declarations, &self.declarations, &self.certification, None)
    }

    /// The item of this unit that declares `symbol`, alone, as its walk stated it.
    pub fn alone(&self, symbol: &str) -> Declarations {
        let item = self
            .declarations
            .items
            .iter()
            .find(|item| item.declared_names().contains(&global(symbol)))
            .expect("the unit declares it");

        Declarations {
            items: vec![item.clone()].into(),
        }
    }
}

/// `units` in scope together, mounted in their order.
pub fn mounted<'a>(units: &[&'a AlreadyJudged]) -> Globals<'a> {
    let mut globals = Globals::default();
    for unit in units {
        globals.mount(Filed {
            declarations: &unit.declarations,
            places: &unit.places,
            certification: &unit.certification,
        });
    }

    globals
}

/// Everything `declarations` puts in scope as a walk over it with nothing in scope files it: the module as the walk stated it, beside the record the walk filed, as a unit a build made of it holds them. A fixture the walk refuses is a fixture bug.
pub fn already_judged(declarations: &Declarations) -> AlreadyJudged {
    as_filed(walked(declarations))
}

/// [`already_judged`] with `globals` in scope.
pub fn already_judged_over(declarations: &Declarations, globals: &Globals<'_>) -> AlreadyJudged {
    as_filed(certified(declarations, globals))
}

/// What `rechecked` accepted, beside the record it filed: a unit a later walk is handed in scope or as its baseline.
///
/// # Panics
///
/// Where the walk refused any of it.
pub fn as_filed(rechecked: Rechecked<Declarations>) -> AlreadyJudged {
    let accepted = match rechecked {
        Rechecked::Accepted(accepted) => accepted,
        refused => panic!("the unit is accepted: {:?}", refused.refusals()),
    };
    let (declarations, certification) = accepted.into_parts();

    AlreadyJudged {
        places: Places::of(&declarations),
        declarations,
        certification,
    }
}

/// The door these suites put a module through: the units in scope, none where nothing is, and the budget each judgment is restored to.
pub struct Walks<'a> {
    pub globals: Option<&'a Globals<'a>>,
    pub budget: u64,
}

/// [`Walks`] with nothing in scope, at the suites' own budget.
pub fn walks() -> Walks<'static> {
    Walks {
        globals: None,
        budget: BUDGET,
    }
}

impl Walks<'_> {
    /// `walk` run over the units in scope.
    fn under<R>(&self, walk: impl FnOnce(&Globals) -> R) -> R {
        match self.globals {
            Some(globals) => walk(globals),
            None => walk(&Globals::default()),
        }
    }

    /// What the walk says of `declarations`, over no baseline.
    pub fn module(&self, declarations: &Declarations) -> Rechecked<Declarations> {
        self.under(|globals| {
            certify_declarations(
                declarations,
                self.budget,
                None,
                globals,
                None,
                Alongside::default(),
            )
            .0
        })
    }

    /// [`Walks::module`] over `baseline` as `certification` records it, taking what it can from what `store` holds: the walk a recompilation certifies a unit by.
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
}

/// [`Walks::module`] at the suites' own budget, over `globals`.
pub fn certified(declarations: &Declarations, globals: &Globals) -> Rechecked<Declarations> {
    Walks {
        globals: Some(globals),
        ..walks()
    }
    .module(declarations)
}

/// The refusals of `text`, Curios/Core walked over `globals` as it closes: a module, or a program at the type it states.
pub fn text_refusals_over(text: &str, globals: &Globals) -> Vec<Refusal> {
    let (declarations, entry) = read_alone(text);

    match entry {
        Some(entrypoint) => {
            let program = Program {
                declarations,
                entrypoint,
            };
            certify_program(&program, BUDGET, None, globals)
                .0
                .into_refusals()
        }
        None => certified(&declarations, globals).into_refusals(),
    }
}

/// [`text_refusals_over`] nothing.
pub fn text_refusals(text: &str) -> Vec<Refusal> {
    text_refusals_over(text, &Globals::default())
}

/// `declarations` walked with nothing in scope and no baseline: the walk that files a baseline's record.
pub fn walked(declarations: &Declarations) -> Rechecked<Declarations> {
    let rechecked = certified(declarations, &Globals::default());
    assert_eq!(rechecked.refusals(), Vec::new());

    rechecked
}

/// What a suite reads of a walk it holds to have accepted its module, each a refusal where the walk refused it.
pub trait AsAccepted {
    /// What the walk concluded about the module it accepted.
    fn certification(&self) -> &Certification;

    /// The module the walk accepted, as it stated it.
    fn declarations(&self) -> &Declarations;
}

impl AsAccepted for Rechecked<Declarations> {
    fn certification(&self) -> &Certification {
        self.accepted()
            .unwrap_or_else(|| panic!("the walk refused the module: {:?}", self.refusals()))
            .certification()
    }

    fn declarations(&self) -> &Declarations {
        self.accepted()
            .unwrap_or_else(|| panic!("the walk refused the module: {:?}", self.refusals()))
            .as_declarations()
    }
}

/// `declarations` walked over `baseline` as `certification` records it: the module the walk that filed it handed back ([`AsAccepted::definitions`]) where it declares a proof, since a text marks none and a declaration the walk does not visit is read by its mark.
pub fn walked_over(
    declarations: &Declarations,
    baseline: &Declarations,
    certification: &Certification,
) -> Rechecked<Declarations> {
    walked_among(declarations, baseline, certification, None)
}

/// [`walked_over`], taking what it can from what `store` holds.
pub fn walked_among(
    declarations: &Declarations,
    baseline: &Declarations,
    certification: &Certification,
    store: Option<&dyn Candidates>,
) -> Rechecked<Declarations> {
    walks().over(declarations, baseline, certification, store)
}

/// A record of `written` in which `five` is marked: its reads hold `alias`'s signature, which no judgment of `five` reads. A walk that hands the mark back adopted the entry, and one that judged `five` filed its own reads in its place.
pub fn marked() -> Certification {
    doctored(
        walked(&written()).certification(),
        &global("five"),
        |certified| Certified {
            reads: Reads {
                signatures: BTreeSet::from([global("identity"), global("alias")]),
                bodies: BTreeSet::new(),
            },
            ..certified
        },
    )
}

/// What a cabinet holds of the walks filed into it, in memory: each record a member of its walk's run, under the name its filing completed it with.
pub struct Shelf(Vec<Blob>);

impl Shelf {
    /// A cabinet holding `certification`, a walk of `declarations`, its records completed as a filing completes them.
    pub fn filed(declarations: &Declarations, certification: &Certification) -> Self {
        complete(Filed {
            declarations,
            places: &Places::of(declarations),
            certification,
        });

        Self::holding(
            certification
                .records()
                .map(|(name, record)| (*name, Rc::clone(record)))
                .collect(),
        )
    }

    /// A cabinet holding `records`, each complete.
    pub fn holding(records: Vec<(Global, HeldReads)>) -> Self {
        let run = ReadTable::run(
            records
                .iter()
                .map(|(name, record)| (name, &***record, record.made())),
        )
        .expect("a run archives");

        Shelf(
            records
                .iter()
                .zip(0..)
                .map(|((name, record), index)| Blob {
                    digest: record.digest(name).expect("a record archives"),
                    member: Some(Member {
                        kind: ReadTable::KIND,
                        index,
                    }),
                    ..Blob::of(run.clone())
                })
                .collect(),
        )
    }

    /// The records held of the item identified `item`.
    pub fn records(&self, item: &Digest) -> Vec<Blob> {
        self.candidates(Facet::Judgment, item)
    }
}

impl Candidates for Shelf {
    fn candidates(&self, facet: Facet, input: &Digest) -> Vec<Blob> {
        let prefix = candidate_prefix(facet, input);
        self.0
            .iter()
            .filter(|blob| blob.digest.as_bytes().starts_with(&prefix))
            .cloned()
            .collect()
    }

    fn blob(&self, digest: &Digest) -> Option<Blob> {
        self.0.iter().find(|blob| blob.digest == *digest).cloned()
    }
}

/// `declarations` with its items held as a version's: a module made of it by replacing an item shares every other item with it, as a recompile's module shares the ones it kept with its baseline's.
pub fn versioned(declarations: Declarations) -> Declarations {
    Declarations {
        items: declarations.items.version(),
    }
}

/// `declarations`, a version, with the item declaring `name` replaced by `item`.
pub fn replaced(declarations: &Declarations, name: &str, item: Item) -> Declarations {
    let place = Places::of(declarations)
        .place(&global(name))
        .expect("the module declares the name")
        .item();
    let mut items = declarations.items.clone();
    items.replace(place, item);

    Declarations { items }
}

/// The item `text` declares `symbol` by, read with nothing in scope: an edit [`replaced`] puts in a version, the text declaring beside it whatever its forms name.
pub fn declared_item(text: &str, symbol: &str) -> Item {
    read_module(text)
        .items
        .iter()
        .find(|item| item.declared_names().contains(&global(symbol)))
        .cloned()
        .unwrap_or_else(|| panic!("the text declares `{symbol}`"))
}

/// `alias : Type = ${alias}`, `three : alias = 3`, `identity : (Nat) -> Nat = (x) => ${returned}`, and `five : Nat = identity(5)`: `three` unfolds `alias`, and `five` types `identity` and unfolds nothing.
pub const READING: &str = r#"
def /alias: Type =
    ${alias};

def /three: /alias =
    3;

def /identity: (x: #NatType) -> #NatType =
    (x: #NatType) => ${returned};

def /five: #NatType =
    /identity(5);
"#;

/// [`READING`]'s module at `alias` and `returned`.
pub fn reading_declarations(alias: &str, returned: &str) -> Declarations {
    read_module(&fill!(READING, alias, returned))
}

/// The module every fixture here is an edit of: `alias` is `Nat` and `identity` returns its argument.
pub fn written() -> Declarations {
    reading_declarations("#NatType", "x")
}

/// Two recursions of one shape, `f1` with `g1` and `f2` with `g2`, each member handing its predecessor to its sibling, `g2` answering `${zero}` at 0 where every other member answers 0.
pub const TWO_RECURSIONS_OF_ONE_SHAPE: &str = r#"
#{rec = /f1}
def /f1: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | k + 1 => /g1(k) end;
#{rec = /f1}
def /g1: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | k + 1 => /f1(k) end;
#{rec = /f2}
def /f2: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | k + 1 => /g2(k) end;
#{rec = /f2}
def /g2: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match n | 0 => ${zero} | k + 1 => /f2(k) end;
"#;

/// `same`, which holds where `f1` and `f2` are one function, and names no sibling of either.
pub const ONE_FUNCTION: &str = r#"
induct /Same: (f: (#NatType) -> #NatType) -> pub Prop
| mk(): (/f1)
end
def /same: #{node = InductType} /Same()(/f2) =
    #{node = Variant} /Same/mk();
"#;

/// `Type ${level}`, a universe at a constant level.
pub fn type_at(level: u32) -> Term {
    term(&fill!("#{level = ${level}} Type", level))
}

/// Three aliases in a chain at `Type 5`, each saying the sort its value inhabits: `H = ${h_body}` saying `${h}`, `K = H` saying `${k}`, and `L = K` saying `${l}`.
///
/// The walk states `L`'s value sort by `sort_of(K)`, which reads `K`'s *published* sort with nothing run, so what it states of `L` is a function of what it stated of `K` and of nothing else about `K`, and nothing the module says of a sort.
pub const CHAINED_SORTS: &str = r#"
#{value_sort = ${h}}
def /H: #{level = 5} Type =
    ${h_body};

#{value_sort = ${k}}
def /K: #{level = 5} Type =
    /H;

#{value_sort = ${l}}
def /L: #{level = 5} Type =
    /K;
"#;

/// [`CHAINED_SORTS`]'s module at `h_body`, `h`, `k` and `l`.
pub fn chained_sort_declarations(h_body: &str, h: &str, k: &str, l: &str) -> Declarations {
    read_module(&fill!(CHAINED_SORTS, h_body, h, k, l))
}
