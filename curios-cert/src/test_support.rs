//! What another crate's suite reads of the certifier and no judgment does: its errors by name, which the soundness board's records name a refusal by, a certifier that remembers nothing, and the one door this crate's suites put a candidate through ([`Put`]).
//!
//! Behind the `test-support` feature, so no build that ships holds it, and compiled for this crate's own tests.

use {
    crate::{Certifier, Environment, Error, Making, Recheck, Refusal, check_rec_group},
    curios_common::{Qualifier, fill},
    curios_core::{
        Build, Declarations, Entry, Entrypoint, Free, Global, Item, Recursion, Subterm, Term,
        Totality, UniverseContext, Universes, Variance,
    },
    curios_surface::{CoreFile, FormScope, ReadError, SYNTAX, SyntaxRegistry, to_core, to_core_at},
};

/// What a candidate is put to the certifier under: the module in scope, the registry its text names the compiler's declarations through, and the budget each judgment is restored to.
pub struct Put<'a> {
    /// The module judged before the candidate, whose names it reads: `None` where nothing is in scope.
    pub scope: Option<&'a Declarations>,
    pub syntax: SyntaxRegistry,
    pub budget: u64,
}

/// What a walk from nothing left of a module put to it: every refusal, the module as the certifier states it where there is none, and the verdict on each name, a refused item's among them.
pub struct Answered {
    recheck: Recheck,
    /// The module as stated, where the walk refused nothing of its items.
    stated: Option<Declarations>,
    refusals: Vec<Refusal>,
}

impl Answered {
    /// Every refusal: none where the module and its closing term are accepted.
    pub fn refusals(&self) -> &[Refusal] {
        &self.refusals
    }

    /// [`Answered::refusals`], kept.
    pub fn into_refusals(self) -> Vec<Refusal> {
        self.refusals
    }

    /// The module as the walk stated it.
    ///
    /// # Panics
    ///
    /// Where the walk refused an item of it.
    pub fn declarations(&self) -> &Declarations {
        self.stated
            .as_ref()
            .unwrap_or_else(|| panic!("the walk refused the module: {:?}", self.refusals))
    }

    /// The verdict on `name`, where its item was judged, refused or not.
    pub fn totality(&self, name: &Global) -> Option<Totality> {
        Some(self.recheck.signature(name)?.totality)
    }

    /// The variance vector the walk computed for the registry entry `name`, where it accepted one.
    pub fn variances(&self, name: &Global) -> Option<&[Variance]> {
        self.recheck.signature(name)?.variances
    }

    /// Whether judging the item that declares `name` withdrew a refused arm.
    pub fn withdrew(&self, name: &Global) -> bool {
        self.recheck.withdrew(name)
    }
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
    /// What `text` writes, Curios/Core read with nothing in scope: the module, and the term it closes with where it closes with one.
    pub fn read(&self, text: &str) -> Result<(Declarations, Option<Entrypoint>), Unread> {
        let file = text
            .parse::<CoreFile>()
            .map_err(|error| Unread::Text(error.format()))?;

        to_core(&file, &FormScope::over(self.syntax, [])).map_err(Unread::Read)
    }

    /// What the walk says of `text` put as a proof of `False`: Curios/Core closing with a term put at the `False` the registry names, which the text states no other type for, by the reader's rule ([`to_core_at`]).
    pub fn core_text(&self, text: &str) -> Result<Answered, Unread> {
        let file = text
            .parse::<CoreFile>()
            .map_err(|error| Unread::Text(error.format()))?;
        let empty = Term::instance(
            Global::Authored(self.syntax.proof.false_type.qualifier()),
            Universes::default(),
        );
        let scope = FormScope::over(self.syntax, []);
        let (declarations, entry) =
            to_core_at(&file, &scope, &empty, &self.syntax).map_err(Unread::Read)?;
        let entry =
            entry.ok_or_else(|| Unread::Text("the text closes with no term to put".to_string()))?;

        Ok(self.module(&declarations, Some(&entry)))
    }

    /// What the walk says of `declarations`, and of `entry` where the module closes with one.
    pub fn module(&self, declarations: &Declarations, entry: Option<&Entrypoint>) -> Answered {
        self.made(declarations, entry, Making::within(self.budget))
    }

    /// [`Put::module`], each judgment made as `making` says.
    pub fn made(
        &self,
        declarations: &Declarations,
        entry: Option<&Entrypoint>,
        making: Making<'_>,
    ) -> Answered {
        let mut recheck = Recheck::default();
        if let Some(scope) = self.scope {
            recheck
                .judge(scope, making)
                .unwrap_or_else(|refused| panic!("a scope is accepted: {refused:?}"));
        }
        let (stated, mut refusals) = match recheck.judge(declarations, making) {
            Ok(stated) => (Some(stated), Vec::new()),
            Err(refused) => (None, refused),
        };
        if let Some(Err(refused)) = entry.map(|entry| recheck.close(entry, making)) {
            refusals.extend(refused);
        }

        Answered {
            recheck,
            stated,
            refusals,
        }
    }
}

impl Making<'static> {
    /// Each judgment within `budget`, by a certifier that remembers nothing ([`Certifier::forgetful`]).
    pub fn forgetful(budget: u64) -> Self {
        Self {
            certifier: &|budget, lent| Certifier::over(budget, lent).forgetful(),
            ..Self::within(budget)
        }
    }
}

/// What `text` writes, Curios/Core read with nothing in scope, panicking where it does not read.
pub fn read_alone(text: &str) -> (Declarations, Option<Entrypoint>) {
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
pub fn member_proofs(declarations: &Declarations, symbol: &str) -> Vec<bool> {
    declarations
        .items
        .iter()
        .find_map(|item| match item {
            Item::Rec(rec)
                if rec
                    .exports()
                    .iter()
                    .any(|member| member.name == Global::Authored(Qualifier::from([symbol]))) =>
            {
                Some(rec.exports().iter().map(|member| member.proof).collect())
            }
            _ => None,
        })
        .expect("the module holds the group")
}
