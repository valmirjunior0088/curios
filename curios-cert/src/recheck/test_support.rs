//! The modules the recheck suites put to the walk, written in Curios/Core, and the walks they put them through.
//!
//! Written as Curios/Core because a refusal the elaborator reaches first leaves no module behind, so a rule where `curios-elab` is the stricter of the two cannot be put to this crate by any surface program. Reaching it means writing the finished module and putting it to the walk directly.
//!
//! `pub(super)` rather than private: consumed by the sibling suites across `recheck`, and nothing outside it.

use {
    crate::{test_support::*, *},
    curios_common::Authored,
    curios_core::{Declarations, Entrypoint, Global, Program, Totality},
    curios_surface::SYNTAX,
};

/// `induct Shadowed : Type 0 end` beside `def shadowed : Nat = 0` — the two entries an earlier walk is taken to have judged.
pub const JUDGED_ENVIRONMENT: &str = r#"
induct /Shadowed: pub Type
end

def /shadowed: #NatType =
    0;
"#;

/// [`JUDGED_ENVIRONMENT`]'s module.
pub fn judged_environment() -> Declarations {
    core_text_module(JUDGED_ENVIRONMENT)
}

pub trait Walked {
    fn parts(&self) -> (&Declarations, Option<&Entrypoint>);
}

impl Walked for Declarations {
    fn parts(&self) -> (&Declarations, Option<&Entrypoint>) {
        (self, None)
    }
}

impl Walked for Program {
    fn parts(&self) -> (&Declarations, Option<&Entrypoint>) {
        (&self.declarations, Some(&self.entrypoint))
    }
}

/// The whole-module walk over a fixture: the modules built here are adversarial by design, some carrying what only elaboration leaves, and the certifier's own refusals are the thing under test.
pub fn fixture_refusals(fixture: &impl Walked, budget: u64) -> Vec<Refusal> {
    let (declarations, entry) = fixture.parts();

    Put { budget, ..put() }
        .module(declarations, entry)
        .into_refusals()
}

/// The door this crate's suites put a candidate through: nothing in scope, the registry their texts are read under, and their budget.
pub fn put() -> Put<'static> {
    Put {
        scope: None,
        syntax: SYNTAX,
        budget: BUDGET,
    }
}

pub const BUDGET: u64 = 1_000_000;

pub fn global(symbol: &str) -> Global {
    Global::Authored(Authored::from([symbol]))
}

/// The propositions a module written in Curios/Core here uses, named as the library's are: `False`, a family with no case, `True`, a family of one, whose `qed` stands where the library's does, and `Holds`, the match that answers one of the two by a decision. The library states all three as the equation of a decision with `true` instead, and `True` beside its proof, `/std/Bool/True/True`, which `inhabitant_tests` puts to the walk: a proposition is judged by what it is and never by its name, so what these suites hold of one spelling is no claim about the other.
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

/// The step from a proof of `Holds(b)` to the bound an operation's row states of `b`, by a match on `b`, where `/std/internal/known_of_holds` matches on the proof: what a fixture hands an operation its proof through, as every declaration of `/std` that stands for one does. It stands over [`PROPOSITIONS`].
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
fn core_text_read(text: &str) -> (Declarations, Option<Entrypoint>) {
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
pub fn text_certified(text: &str) -> Answered {
    let (declarations, entry) = core_text_read(text);

    put().module(&declarations, entry.as_ref())
}

/// [`text_certified`] over `scope`, a module judged before it.
pub fn text_certified_over(text: &str, scope: &Declarations) -> Answered {
    let (declarations, entry) = core_text_read(text);

    Put {
        scope: Some(scope),
        ..put()
    }
    .module(&declarations, entry.as_ref())
}

/// Whether the walk of the module `text` writes finds that the recursion `name` is a member of does not end, and files it so ([`Totality::Unfounded`]): what is asked of one at a relevant type, which is a program all the same.
///
/// # Panics
///
/// Where the walk refuses the module: a recursion refused for any reason is filed so too, so the answer would say nothing of its calls.
#[track_caller]
pub fn does_not_end(text: &str, name: &str) -> bool {
    let certified = text_certified(text);
    let ends = certified.totality(&global(name));
    assert_eq!(certified.into_refusals(), Vec::new(), "`{name}`: {text}");

    ends == Some(Totality::Unfounded)
}

/// The verdicts of [`text_certified`].
pub fn text_refusals(text: &str) -> Vec<Refusal> {
    text_certified(text).into_refusals()
}

/// The verdicts of [`text_certified_over`].
pub fn text_refusals_over(text: &str, scope: &Declarations) -> Vec<Refusal> {
    text_certified_over(text, scope).into_refusals()
}

/// [`text_certified`] with each judgment restored to `budget`.
pub fn text_certified_within(text: &str, budget: u64) -> Answered {
    let (declarations, entry) = core_text_read(text);

    Put { budget, ..put() }.module(&declarations, entry.as_ref())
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
pub fn core_text_module(text: &str) -> Declarations {
    let (declarations, entry) = core_text_read(text);
    assert!(entry.is_none(), "an environment closes with no term");

    declarations
}

/// What the certifier says of `text`, Curios/Core read with nothing in scope and closing with a term it states no type for, put at `False` as the registry this crate's suites judge under names it, over `scope`, a module judged before it.
pub fn core_text_refusals_over(text: &str, scope: &Declarations) -> Vec<Refusal> {
    Put {
        scope: Some(scope),
        ..put()
    }
    .core_text(text)
    .unwrap_or_else(|unread| panic!("{unread:?}"))
    .into_refusals()
}

/// What the certifier says of `text`, Curios/Core read with nothing in scope and closing with a term it states no type for, put at `False` as the registry this crate's suites judge under names it: how a module built by hand is written, declaring every name it uses.
pub fn core_text_refusals(text: &str) -> Vec<Refusal> {
    put()
        .core_text(text)
        .unwrap_or_else(|unread| panic!("{unread:?}"))
        .into_refusals()
}

/// `declarations` walked with nothing in scope, and accepted.
pub fn walked(declarations: &Declarations) -> Answered {
    let walked = put().module(declarations, None);
    assert_eq!(walked.refusals(), Vec::new());

    walked
}
