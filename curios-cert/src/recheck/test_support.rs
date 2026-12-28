//! The modules the recheck suites put to the walk, written in Curios/Core, and the walks they put them through.
//!
//! Written as Curios/Core because a refusal the elaborator reaches first leaves no module behind, so a rule where `curios-elab` is the stricter of the two cannot be put to this crate by any surface program. Reaching it means writing the finished module and putting it to the walk directly.
//!
//! `pub(super)` rather than private: consumed by the sibling suites across `recheck`, and nothing outside it.

use {
    crate::{test_support::*, *},
    curios_common::{
        Blob, Candidates, Digest, Facet, Member, Qualifier, candidate_prefix, fill, test_support::*,
    },
    curios_core::{
        Abroad, Certification, Certified, Definitions, Entrypoint, Global, HeldReads, Item, Places,
        Program, ReadTable, Reads, Term, Totality,
    },
    std::{collections::BTreeSet, rc::Rc},
};

/// A unit a test puts in scope: a module no unit holds, with the places an environment reads it by and the record filed beside it.
pub struct AlreadyJudged {
    definitions: Definitions,
    places: Places,
    certification: Certification,
}

impl AlreadyJudged {
    /// `definitions` in scope beside `certification`, whichever walk filed it: what a walk over it accepted beside the record it filed, as [`already_judged`] mounts, or bytes no walk wrote, which a test mounts to state the claim's edge as a forger would, and nothing else mounts.
    pub fn with(definitions: &Definitions, certification: &Certification) -> Self {
        Self {
            definitions: definitions.clone(),
            places: Places::of(definitions),
            certification: certification.clone(),
        }
    }

    /// The environment a walk is handed: everything this unit puts in scope, and nothing else.
    pub fn globals(&self) -> Globals<'_> {
        let mut globals = Globals::default();
        globals.mount(Filed {
            definitions: &self.definitions,
            places: &self.places,
            certification: &self.certification,
        });

        globals
    }
}

/// Everything `definitions` puts in scope as a walk over it with nothing in scope files it: the module as the walk stated it, beside the record the walk filed, as a unit a build made of it holds them. A fixture the walk refuses is a fixture bug.
pub fn already_judged(definitions: &Definitions) -> AlreadyJudged {
    let Rechecked::Accepted(accepted) = walked(definitions) else {
        unreachable!("`walked` holds the walk to have accepted the module");
    };
    let (definitions, certification) = accepted.into_parts();

    AlreadyJudged {
        places: Places::of(&definitions),
        definitions,
        certification,
    }
}

/// `induct Shadowed : Type 0 end` beside `let shadowed : Nat = 0` — the two entries an earlier walk is taken to have judged.
pub const JUDGED_ENVIRONMENT: &str = r#"
induct /Shadowed: pub Type
end

def /shadowed: #NatType =
    0;
"#;

/// [`JUDGED_ENVIRONMENT`]'s module.
pub fn judged_environment() -> Definitions {
    core_text_module(JUDGED_ENVIRONMENT)
}

pub trait Walked {
    fn parts(&self) -> (&Definitions, Option<&Entrypoint>);
}

impl Walked for Definitions {
    fn parts(&self) -> (&Definitions, Option<&Entrypoint>) {
        (self, None)
    }
}

impl Walked for Program {
    fn parts(&self) -> (&Definitions, Option<&Entrypoint>) {
        (&self.definitions, Some(&self.entrypoint))
    }
}

/// The whole-module walk over a fixture: the modules built here are adversarial by design, some carrying what only elaboration leaves, and the certifier's own refusals are the thing under test.
pub fn fixture_refusals(fixture: &impl Walked, budget: u64, globals: &Globals) -> Vec<Refusal> {
    fixture_certified(fixture, budget, globals).into_refusals()
}

/// [`fixture_refusals`], with the record the walk leaves — for a fixture that mounts what one walk concluded beneath another.
pub fn fixture_certified(
    fixture: &impl Walked,
    budget: u64,
    globals: &Globals,
) -> Rechecked<Definitions> {
    let (definitions, entry) = fixture.parts();

    Put {
        scope: None,
        globals: Some(globals),
        syntax: SYNTAX,
        budget,
    }
    .module(definitions, entry)
}

/// The door this crate's suites put a candidate through, as the soundness board puts its tickets: nothing in scope, the registry their texts are read under, and their budget.
pub fn put() -> Put<'static> {
    Put {
        scope: None,
        globals: None,
        syntax: SYNTAX,
        budget: BUDGET,
    }
}

pub const BUDGET: u64 = 1_000_000;

pub fn global(symbol: &str) -> Global {
    Global::Authored(Qualifier::from([symbol]))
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
pub fn reading_definitions(alias: &str, returned: &str) -> Definitions {
    core_text_module(&fill!(READING, alias, returned))
}

/// The module every fixture here is an edit of: `alias` is `Nat` and `identity` returns its argument.
pub fn written() -> Definitions {
    reading_definitions("#NatType", "x")
}

/// The propositions a module written in Curios/Core here uses, declared where the registry this crate's suites judge under names them: `False`, a family with no case, `True`, a family of one, and `Holds`, the match that answers one of the two by a decision. The library states all three as the equation of a decision with `true` instead, which `inhabitant_tests` puts to the walk: a proposition is judged by what it is and never by its name, so what these suites hold of one spelling is no claim about the other.
pub const PROPOSITIONS: &str = r#"
induct /std/Bool/False: pub Prop
end

induct /std/Bool/True: pub Prop
| qed()
end

def /std/Bool/Holds : (b: #BoolType) -> Prop =
    (b: #BoolType) =>
        #{goal = Prop}
        match b
        | false =>
            #{node = InductType}
            /std/Bool/False()
        | true =>
            #{node = InductType}
            /std/Bool/True()
        end;
"#;

/// The operators of `Bool`, each the match `/std` defines it as.
pub const OPERATORS: &str = r#"
def /std/Bool/not : (b: #BoolType) -> #BoolType =
    (b: #BoolType) =>
        #{goal = #BoolType} match b | false => true | true => false end;

def /std/Bool/and : (a: #BoolType, b: #BoolType) -> #BoolType =
    (a: #BoolType, b: #BoolType) =>
        #{goal = #BoolType} match a | false => false | true => b end;

def /std/Bool/or : (a: #BoolType, b: #BoolType) -> #BoolType =
    (a: #BoolType, b: #BoolType) =>
        #{goal = #BoolType} match a | false => b | true => true end;

def /std/Bool/eql : (a: #BoolType, b: #BoolType) -> #BoolType =
    (a: #BoolType, b: #BoolType) =>
        #{goal = #BoolType} match a | false => /std/Bool/not(b) | true => b end;
"#;

/// The step from a proof of `Holds(b)` to the bound an operation's row states of `b`, by a match on `b`, where `/sys/Bool/known_of_holds` matches on the proof: what a fixture hands an operation its proof through, as every declaration of `/sys` does. It stands over [`PROPOSITIONS`].
pub const KNOWN_OF_HOLDS: &str = r#"
#{proof = true}
def /known : (b: #BoolType, h: /std/Bool/Holds(b)) -> (family: (any: #BoolType) -> Prop, value: family(true)) -> family(b) =
    (b: #BoolType, h: /std/Bool/Holds(b)) =>
        (family: (any: #BoolType) -> Prop, value: family(true)) =>
            #{goal = family(b)}
            match b
            | false =>
                #{goal = family(b), cases = {family = /std/Bool/False}} match h end
            | true =>
                value
            end;
"#;

/// What `text` writes, Curios/Core read with nothing in scope: the module, and the term it closes with where it closes with one.
fn core_text_read(text: &str) -> (Definitions, Option<Entrypoint>) {
    put()
        .read(text)
        .unwrap_or_else(|unread| panic!("{unread:?}"))
}

/// A family of one case over one `Nat`, `F` with `mk(x : Nat)`, and `held : T = 3` whose type eliminates `mk(3)` through the arm `${arm}`.
pub const ARM: &str = r#"
induct /F: pub Type
| mk(x: #NatType)
end

def /held: #{goal = Type, cases = {family = /F}} match #{node = Variant} /F/mk(3) | ${arm} => #NatType end =
    3;
"#;

/// What the walk says of `text`, Curios/Core read with nothing in scope and walked as it closes: a module, or a program at the type it states.
pub fn text_certified(text: &str) -> Rechecked<Definitions> {
    text_certified_over(text, &Globals::default())
}

/// [`text_certified`] over the units `globals` holds.
pub fn text_certified_over(text: &str, globals: &Globals) -> Rechecked<Definitions> {
    let (definitions, entry) = core_text_read(text);

    Put {
        globals: Some(globals),
        ..put()
    }
    .module(&definitions, entry.as_ref())
}

/// Whether the walk of the module `text` writes finds that the recursion `name` is a member of does not end, and files it so ([`Totality::Unfounded`]): what is asked of one at a relevant type, which is a program all the same.
///
/// # Panics
///
/// Where the walk refuses the module: a recursion refused for any reason is filed so too, so the answer would say nothing of its calls.
#[track_caller]
pub fn does_not_end(text: &str, name: &str) -> bool {
    let certified = text_certified(text);
    let ends = certified.certification().totality(&global(name));
    assert_eq!(certified.into_refusals(), Vec::new(), "`{name}`: {text}");

    ends == Some(Totality::Unfounded)
}

/// The verdicts of [`text_certified`].
pub fn text_refusals(text: &str) -> Vec<Refusal> {
    text_certified(text).into_refusals()
}

/// The verdicts of [`text_certified_over`].
pub fn text_refusals_over(text: &str, globals: &Globals) -> Vec<Refusal> {
    text_certified_over(text, globals).into_refusals()
}

/// [`text_certified`] with each judgment restored to `budget`.
pub fn text_certified_within(text: &str, budget: u64) -> Rechecked<Definitions> {
    let (definitions, entry) = core_text_read(text);

    Put { budget, ..put() }.module(&definitions, entry.as_ref())
}

/// Whether `verdicts` refuse the declaration named `name` at the root, or the closing term where it is `None`, by an error `refusal` admits.
pub fn refuses(verdicts: &[Refusal], name: Option<&str>, refusal: impl Fn(&Error) -> bool) -> bool {
    verdicts
        .iter()
        .any(|verdict| verdict.name == name.map(global) && refusal(&verdict.error))
}

/// A count refused as `counted`, `actual` where `expected` was.
pub fn miscounted(counted: Counted, expected: usize, actual: usize) -> impl Fn(&Error) -> bool {
    move |error| {
        matches!(error, Error::Arity { counted: found, expected: e, actual: a }
            if *found == counted && *e == expected && *a == actual)
    }
}

/// The module `text` writes, read with nothing in scope and closing with no term: an environment another text is put over.
pub fn core_text_module(text: &str) -> Definitions {
    let (definitions, entry) = core_text_read(text);
    assert!(entry.is_none(), "an environment closes with no term");

    definitions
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

/// What the certifier says of `text`, Curios/Core read with nothing in scope and closing with a term it states no type for, put at `False` as the registry this crate's suites judge under names it, over `globals`.
pub fn core_text_refusals_over(text: &str, globals: &Globals) -> Vec<Refusal> {
    Put {
        globals: Some(globals),
        ..put()
    }
    .core_text(text)
    .unwrap_or_else(|unread| panic!("{unread:?}"))
    .into_refusals()
}

/// What the certifier says of `text`, Curios/Core read with nothing in scope and closing with a term it states no type for, put at `False` as the registry this crate's suites judge under names it: how a module built by hand is written, declaring every name it uses.
pub fn core_text_refusals(text: &str) -> Vec<Refusal> {
    core_text_refusals_over(text, &Globals::default())
}

/// `definitions` walked with nothing in scope and no baseline: the walk that files a baseline's record.
pub fn walked(definitions: &Definitions) -> Rechecked<Definitions> {
    let rechecked = fixture_certified(definitions, BUDGET, &Globals::default());
    assert_eq!(rechecked.refusals(), Vec::new());

    rechecked
}

/// What a suite reads of a walk it holds to have accepted its module, each a refusal where the walk refused it.
pub trait Answered {
    /// What the walk concluded about the module it accepted.
    fn certification(&self) -> &Certification;

    /// The module the walk accepted, as it stated it.
    fn definitions(&self) -> &Definitions;
}

impl Answered for Rechecked<Definitions> {
    fn certification(&self) -> &Certification {
        self.accepted()
            .unwrap_or_else(|| panic!("the walk refused the module: {:?}", self.refusals()))
            .certification()
    }

    fn definitions(&self) -> &Definitions {
        self.accepted()
            .unwrap_or_else(|| panic!("the walk refused the module: {:?}", self.refusals()))
            .as_definitions()
    }
}

/// `definitions` walked over `baseline` as `certification` records it: the module the walk that filed it handed back ([`Answered::definitions`]) where it declares a proof, since a text marks none and a declaration the walk does not visit is read by its mark.
pub fn walked_over(
    definitions: &Definitions,
    baseline: &Definitions,
    certification: &Certification,
) -> Rechecked<Definitions> {
    walked_among(definitions, baseline, certification, None)
}

/// [`walked_over`], taking what it can from what `store` holds.
pub fn walked_among(
    definitions: &Definitions,
    baseline: &Definitions,
    certification: &Certification,
    store: Option<&dyn Candidates>,
) -> Rechecked<Definitions> {
    put().over(definitions, baseline, certification, store)
}

/// `certification` with `symbol`'s entry replaced by `entry`'s answer for it.
pub fn doctored(
    certification: &Certification,
    symbol: &str,
    entry: impl Fn(Certified) -> Certified,
) -> Certification {
    Certification::of(
        certification.iter().map(|(name, totality)| {
            let certified = Certified {
                totality,
                applications: certification
                    .applications(name)
                    .cloned()
                    .unwrap_or_default(),
                withdrew: certification.withdrew(name),
                reads: certification
                    .reads(name)
                    .cloned()
                    .expect("a record holds the reads of every definition it classifies"),
            };

            match *name == global(symbol) {
                true => (*name, entry(certified)),
                false => (*name, certified),
            }
        }),
        [],
        [],
        Abroad::default(),
    )
}

/// A record of `written` in which `five` is marked: its reads hold `alias`'s signature, which no judgment of `five` reads. A walk that hands the mark back adopted the entry, and one that judged `five` filed its own reads in its place.
pub fn marked() -> Certification {
    doctored(walked(&written()).certification(), "five", |certified| {
        Certified {
            reads: Reads {
                signatures: BTreeSet::from([global("identity"), global("alias")]),
                bodies: BTreeSet::new(),
            },
            ..certified
        }
    })
}

/// What a cabinet holds of the walks filed into it, in memory: each record a member of its walk's run, under the name its filing completed it with.
pub struct Shelf(Vec<Blob>);

impl Shelf {
    /// A cabinet holding `certification`, a walk of `definitions`, its records completed as a filing completes them.
    pub fn filed(definitions: &Definitions, certification: &Certification) -> Self {
        complete(Filed {
            definitions,
            places: &Places::of(definitions),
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

/// `definitions` with its items held as a version's: a module made of it by replacing an item shares every other item with it, as a recompile's module shares the ones it kept with its baseline's.
pub fn versioned(definitions: Definitions) -> Definitions {
    Definitions {
        items: definitions.items.version(),
    }
}

/// `definitions`, a version, with the item declaring `name` replaced by `item`.
pub fn replaced(definitions: &Definitions, name: &str, item: Item) -> Definitions {
    let place = Places::of(definitions)
        .place(&global(name))
        .expect("the module declares the name")
        .item();
    let mut items = definitions.items.clone();
    items.replace(place, item);

    Definitions { items }
}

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
pub fn chained_sort_definitions(h_body: &str, h: &str, k: &str, l: &str) -> Definitions {
    core_text_module(&fill!(CHAINED_SORTS, h_body, h, k, l))
}

/// The item `text` declares `symbol` by, read with nothing in scope: an edit [`replaced`] puts in a version, the text declaring beside it whatever its forms name.
pub fn declared_item(text: &str, symbol: &str) -> Item {
    core_text_module(text)
        .items
        .iter()
        .find(|item| item.declared_names().contains(&global(symbol)))
        .cloned()
        .unwrap_or_else(|| panic!("the text declares `{symbol}`"))
}

/// `Q(0)`, a proposition, in a group of `P(n) = Q(0)`, `lemma(n) : P(n)`, a proof whose type only a sibling's unfolding shows to be one, and `pad`, which costs twenty thousand of `count`'s unfoldings to judge.
pub const A_PROOF_BESIDE_A_COSTLY_MEMBER: &str = r#"
induct /Q: (i: #NatType) -> pub Prop
| q(): (0)
end

induct /Seven: (i: #NatType) -> pub Prop
| seven(): (7)
end

#{rec = /count}
def /count: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match n | 0 => 7 | k + 1 => /count(k) end;

#{rec = /P}
def /P: (n: #NatType) -> Prop =
    (n: #NatType) => #{node = InductType} /Q()(0);
#{rec = /P}
def /lemma: (n: #NatType) -> /P(n) =
    (n: #NatType) => #{node = Variant} /Q/q();
#{rec = /P}
def /pad: #{node = InductType} /Seven()(/count(20000)) =
    #{node = Variant} /Seven/seven();
"#;

/// Which of the members of the group declaring `symbol` the walk states proofs.
pub fn member_proofs(definitions: &Definitions, symbol: &str) -> Vec<bool> {
    definitions
        .items
        .iter()
        .find_map(|item| match item {
            Item::Rec(rec)
                if rec
                    .exports()
                    .iter()
                    .any(|member| member.name == global(symbol)) =>
            {
                Some(rec.exports().iter().map(|member| member.proof).collect())
            }
            _ => None,
        })
        .expect("the module holds the group")
}
