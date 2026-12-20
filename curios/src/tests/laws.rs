//! The definitional-law grid: which equations over the intrinsic carriers the normalizer closes by computation, and which it refuses, stated so that both halves are checked.
//!
//! A held row is a law both checkers decide for every value, so it is stated as an `Eq/refl()` proof and compiled. A refused row is a law the normalizer does *not* take — kept here rather than in prose so the refused set is a record rather than a rumor, and so that taking one later is a row moving, not a test appearing. The refused half cannot be stated as a proof, so both halves are also stated as written goals and read back through the `? ≈ Eq/refl()` candidate line, which is the compiler's own answer to "does refl fit here": a held row must get the line and a refused row must not. The two directions check each other — if the candidate search stopped reporting, every held row would fail the goal test. That alone does not keep a refused row from passing vacuously, because the search can stop *partway*: every goal of one program draws its candidate attempts from a single budget, so a program with enough goals runs it dry and every goal after that point reports no candidate at all — which is exactly what a refused row is expected to show, and the refused rows come last. So each program ends on a sentinel, a row `refl` trivially closes, stated after the refused ones: a sentinel without its line means the search ran dry before the refused rows were reached, and the test says so rather than passing them.
//!
//! **State a row at every carrier, and state it first.** A grid stating a law at one carrier and not another passes exactly as a complete one does, and what it hides is invisible from reading the two implementations side by side: such an incompleteness is found by stating the row rather than by inspection. A row stated before an implementation moves turns the change that follows into a refactor with an oracle.
//!
//! **Two sources of rows.** `generated` states every family `curios-algebra`'s law table declares, at every carrier declaring it, and holds each instance against the carrier's semantics at closed values as well (`semantics`). `written` states the rest by hand: the laws no family states, the controls beside the laws a rule must stop short of, and the refused candidates. A law a family states is not also written.
//!
//! Every refused row is a candidate law or a control, never a bug. A candidate needs a rule in `curios-core`'s `reduce::intrinsic`, which both checkers share, so taking one is an addition to the trusted base, held by the grid that probes it over values (`documentation/design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md`). A control is a claim that is *not* a law, stated beside the held rows whose rule must stop short of it and marked as one where it stands: a rule widened past its soundness moves a control to the held side, and the goal test names it.
//!
//! **Each checker is asked by itself.** The candidate line is the elaborator's answer, and a compilation asks the certifier only once the elaborator accepts, so neither says what the certifier makes of a row the elaborator refuses: a certifier that held a control would pass both. [`certifier_alone`] puts every row to the certifier with the elaborator's verdict left out, and a refused row must be refused there too, as a mismatch — a budget that ran out compared nothing.
//!
//! **The rules no law table states have seeds.** Beta, delta, zeta, iota, eta, irrelevance and the classing that asks whether two atoms are one are conversion's as the carriers' laws are, and `structural` states one equation for each and the near miss beside it, the classing's at two values apart in a level, a sort, a definition, a spelling or a literal, which `contexts` places under every child a term former holds. A seed states no side: [`asked_alone`] reads which side each checker puts it on — the elaborator by the proof it is handed, since a candidate search costs a seed's row more than elaborating it does — and `parted` lists every row a checker puts on the other side than its seed derives, held equal to what the audits find. Why a row's verdict is derived from its seed and asked of each checker alone is `documentation/design/soundness/conversion-is-one-relation-in-both-checkers.md`.

use {
    crate::test_support::*,
    curios_common::{Plicity, Qualifier},
    curios_core::{Build, Definition, Entry, Free, Global, Item, Subterm, Term},
    curios_module::RootSource,
    curios_pipeline::{Judging, test_support::*},
    curios_surface::Entrypoint,
    std::fmt,
};

mod audit;

mod contexts;
use contexts::*;

mod generated;
use generated::*;

mod guarded;

mod nested;

mod order;

mod parted;
use parted::*;

mod semantics;
use semantics::*;

mod structural;
use structural::*;

mod written;

/// The last goal of every program the goal test states: trivially closed by `refl`, so its candidate line is evidence that the search still had budget when the refused rows before it were answered.
const SENTINEL: &str = "Eq()(0, 0)";

/// What a program of the carriers' rows states ahead of them. Every reader below takes the header its rows are stated under, since a seed's program declares what its rows are over.
const IMPORTS: &str =
    "use /std/{Nat, Int, Bool, Byte, Bytes, List, Str, Char, Flt, Eq, Io} use /std/Bool/{Holds}";

/// One program stating each row — its binders, and its claim — as an item with `body`, in order, under `header` and over a unit tail.
fn program(header: &str, rows: &[(String, String)], body: &str) -> String {
    let items = rows
        .iter()
        .enumerate()
        .map(|(index, (binders, claim))| format!("let law{index}({binders}) -> {claim} => {body};"))
        .collect::<Vec<_>>()
        .join("\n");
    format!("{header}\n{items}\nIo/pure(())")
}

/// Whether every row closes by `Eq/refl()`, through both checkers: one program for all of them, and on its failure one per row, so the report names the rows that failed.
fn closes(header: &str, rows: &[(String, String)]) -> Result<(), Vec<String>> {
    let body = "Eq/refl()";
    if typecheck(&program(header, rows, body)).is_ok() {
        return Ok(());
    }
    Err(rows
        .iter()
        .filter_map(|row| {
            typecheck(&program(header, std::slice::from_ref(row), body))
                .err()
                .map(|error| format!("`{}`: {error}", row.1))
        })
        .collect())
}

/// The rows of one program the compiler puts on the other side than stated: every row as a written goal, then the sentinel, read back through the candidate line. The first `held` rows are stated as held and the rest as refused.
fn misplaced(header: &str, name: &str, rows: &[(String, String)], held: usize) -> Vec<String> {
    let mut rows = rows.to_vec();
    rows.push((String::new(), SENTINEL.to_owned()));
    let error = typecheck(&program(header, &rows, "?"))
        .expect_err("a program of written goals never compiles");
    let reports = error.split("\n\n").collect::<Vec<_>>();
    assert_eq!(
        reports.len(),
        rows.len(),
        "{name}: one report per row, got:\n{error}"
    );

    let mut misplaced = Vec::new();
    for (index, ((_, row), report)) in rows.iter().zip(reports).enumerate() {
        let fits = report.contains("? \u{2248} Eq/refl()");
        if index + 1 == rows.len() {
            if !fits {
                misplaced.push(format!(
                    "{name}: the candidate search ran dry before the sentinel, so the refused rows above it were answered by an empty budget and not by the normalizer — split the carrier"
                ));
            }
            continue;
        }
        let is_held = index < held;
        if fits != is_held {
            misplaced.push(format!(
                "{name}: `{row}` is {} but the compiler {} close it by refl",
                if is_held { "held" } else { "refused" },
                if fits { "does" } else { "does not" }
            ));
        }
    }
    misplaced
}

/// A top-level name of a row's program.
fn named(name: String) -> Global {
    Global::Authored(Qualifier::from([name]))
}

/// Whether the elaborator holds each row when it alone is asked, in the rows' order: every row as an `Eq/refl()` proof, elaborated by [`typecheck_with_prelude`], which stops short of the certifier and reports every item it refuses rather than the first. A refusal that is no mismatch — a spent budget, a goal left undecided — is no answer, and fails the audit that asked.
fn elaborator_alone(header: &str, name: &str, rows: &[(String, String)]) -> Vec<bool> {
    let claims = rows
        .iter()
        .map(|(_, claim)| claim.as_str())
        .collect::<Vec<_>>();

    elaborated(name, &program(header, rows, "Eq/refl()"), &claims)
}

/// Whether the elaborator takes each item `law{index}` of `program`, the one that proves the claim at its index in `claims`: what [`elaborator_alone`] reads off a program, whatever form its items state their claims in.
fn elaborated(name: &str, program: &str, claims: &[&str]) -> Vec<bool> {
    let entrypoint = program.parse::<Entrypoint>().expect("the rows parse");
    let refused =
        match typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none()) {
            Ok(checked) => {
                assert!(
                    checked.obligations.is_empty(),
                    "{name}: the elaborator takes the rows and raises an obligation: {:?}",
                    checked.obligations
                );
                return vec![true; claims.len()];
            }
            Err(refused) => refused,
        };
    let Some(error) = refused.error.as_deref() else {
        panic!("{name}: the rows do not lower:\n{refused}");
    };

    let mut holds = vec![true; claims.len()];
    for member in error.each() {
        // The declaration a refusal was raised in, and the refusal under the places it is wrapped in.
        let (mut owner, mut raised) = (None, member);
        loop {
            raised = match raised {
                curios_elab::Error::InDeclaration { names, error } => {
                    owner = names.first().copied();
                    error
                }
                curios_elab::Error::Located { error, .. }
                | curios_elab::Error::InDeadArm { error, .. }
                | curios_elab::Error::InAlternative { error, .. }
                | curios_elab::Error::InScope { error, .. } => error,
                _ => break,
            };
        }
        let index = (0..claims.len())
            .find(|index| owner == Some(named(format!("law{index}"))))
            .unwrap_or_else(|| {
                panic!("{name}: the elaborator refuses more than a row:\n{refused}")
            });
        assert!(
            matches!(raised, curios_elab::Error::TypeMismatch { .. }),
            "{name}: the elaborator, asked alone, refuses `{}` otherwise than as a mismatch:\n{refused}",
            claims[index]
        );
        holds[index] = false;
    }

    holds
}

/// What a row's statement answers at: the claim that two terms of one type are equal, beside the proof that the first equals itself, packed with that type and that first term.
///
/// The type names neither side, which is what keeps the two at one universe instance. A level a signature holds where conversion compares it is its declaration's parameter, so a side the statement's type named would stand at the statement's own parameter where the other closes at its least level: two instances of one recursive call, which the certifier compares at every level and refuses for those alone.
const PACKED: &str = "{T: Type, claim: Prop, left: T, proof: Eq(@T)(left, left)}";

/// Where [`PACKED`] holds the claim's type and the claim's body, by position.
const CLAIM: usize = 1;
const PROOF: usize = 3;

/// What a row's statement is a call of, answering at [`PACKED`]. One call hands both halves the same type and the same left side, so they differ in nothing but the right side — two statements written apart would each settle levels of their own, and the certifier would refuse the claim for those.
fn claimed() -> String {
    format!("let claimed(@A: Type, a: A, b: A) -> {PACKED} => (A, Eq(@A)(a, b), a, Eq/refl());")
}

/// What the certifier says of each row when it alone is asked, in the rows' order: `None` where it holds the row, and its refusal where it does not.
///
/// Each row is stated as one call of [`claimed`], which elaborates whatever the row's side, since it asks only that the two sides have one type; [`typecheck_with_prelude`] stops short of the certifier. The claim the certifier then judges is that call's two halves under the statement's own binders: its [`CLAIM`] component is the claim's type and its [`PROOF`] component the claim's body. Every term in it is one the elaborator built, and the one comparison it leaves the certifier is the row's left side against its right, at their type.
fn certifier_alone(header: &str, rows: &[(String, String)]) -> Vec<Option<curios_cert::Error>> {
    let statements = rows
        .iter()
        .enumerate()
        .map(|(index, (binders, claim))| {
            // A top-level definition states its type, which here restates the call's; the claim is taken from the call.
            format!(
                "let stated{index}({binders}) -> {PACKED} => {};",
                stating(claim)
            )
        })
        .collect::<Vec<_>>();

    certified(header, &statements, |_, binders, call| {
        (
            Term::func_type_marked(binders.clone(), Term::proj(call.clone(), CLAIM)),
            Term::func_marked(binders, Term::proj(call, PROOF)),
        )
    })
}

/// The call of [`claimed`] that states `claim`.
fn stating(claim: &str) -> String {
    let (head, left, right) = sides(claim);
    // The type the claim states for its sides, where it states one: `Eq`'s own hidden argument, handed on.
    let stated = head
        .strip_prefix("Eq(")
        .and_then(|head| head.strip_suffix(')'))
        .expect("a claim's head");

    match stated {
        "" => format!("claimed({left}, {right})"),
        type_ => format!("claimed({type_}, {left}, {right})"),
    }
}

/// What the certifier says of what `taken` takes off each of `statements`, the items `stated{index}` that each answer at [`PACKED`]: `None` where it holds it, and its refusal where it does not. `taken` is handed a statement with its binders opened, and answers the type and the body of the definition the certifier judges in its place.
fn certified(
    header: &str,
    statements: &[String],
    taken: impl Fn(&Definition, Vec<(Plicity, Free, Term)>, Term) -> (Term, Term),
) -> Vec<Option<curios_cert::Error>> {
    let entrypoint = format!(
        "{header}\n{}\n{}\nIo/pure(())",
        claimed(),
        statements.join("\n")
    )
    .parse::<Entrypoint>()
    .expect("the rows parse");
    let mut program = typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
        .unwrap_or_else(|refused| panic!("a row's statement does not elaborate:\n{refused}"))
        .program;

    let claims = (0..statements.len())
        .map(|index| {
            let name = named(format!("stated{index}"));
            let stated = program
                .definitions
                .items
                .iter()
                .find_map(|item| match item {
                    Item::Let(definition) if definition.name == name => Some(definition),
                    _ => None,
                })
                .unwrap_or_else(|| panic!("the program defines {}", name.faithful()));
            let Subterm::Func(function) = &*stated.body else {
                panic!("a row's statement is a function of its binders");
            };

            // Open the statement's binders at locals carrying their own hints, which what is taken closes back over.
            let mut cursor = function.telescope.cursor();
            let mut binders = Vec::new();
            while let Some(Entry {
                mark, hint, domain, ..
            }) = cursor.entry()
            {
                let binder = Free::local(binders.len() as u64, hint);
                binders.push((mark, binder, domain));
                cursor.advance(Term::free_var(&binder));
            }
            let body = cursor.body().expect("a cursor past every entry");
            let (type_, body) = taken(stated, binders, body);

            Definition {
                name: named(format!("claim{index}")),
                type_,
                body,
                ..Definition::clone(stated)
            }
        })
        .collect::<Vec<_>>();
    let names = claims.iter().map(|claim| claim.name).collect::<Vec<_>>();
    program.definitions.items.extend(
        claims
            .into_iter()
            .map(|definition| Item::Let(Box::new(definition))),
    );

    let verdicts = recheck_with_prelude(&program, &Judging::default());
    // The statements are the elaborator's own, so a refusal of anything but a claim is the reader's fault and not a row's verdict.
    for verdict in &verdicts {
        assert!(
            verdict.name.is_some_and(|name| names.contains(&name)),
            "the certifier refuses more than a row's claim: {verdict:?}"
        );
    }

    names
        .iter()
        .map(|name| {
            verdicts
                .iter()
                .find(|verdict| verdict.name == Some(*name))
                .map(|verdict| verdict.error.clone())
        })
        .collect()
}

/// The rows the certifier, asked alone, puts on the other side than stated: the first `held` are stated as held and the rest as refused. A refused row counts as refused only where the certifier compares its sides and finds them apart, so one it refuses any other way — a spent budget among them — is reported too.
fn misplaced_by_the_certifier(
    header: &str,
    name: &str,
    rows: &[(String, String)],
    held: usize,
) -> Vec<String> {
    certifier_alone(header, rows)
        .into_iter()
        .zip(rows)
        .enumerate()
        .filter_map(|(index, (refusal, (_, row)))| match (index < held, refusal) {
            (true, None) | (false, Some(curios_cert::Error::Mismatch { .. })) => None,
            (true, Some(error)) => Some(format!(
                "{name}: `{row}` is held but the certifier, asked alone, refuses it: {error:?}"
            )),
            (false, None) => Some(format!(
                "{name}: `{row}` is refused but the certifier, asked alone, holds it"
            )),
            (false, Some(error)) => Some(format!(
                "{name}: `{row}` is refused, but the certifier, asked alone, does not refuse it as a mismatch: {error:?}"
            )),
        })
        .collect()
}

/// What each checker says of one row when it alone is asked: whether it holds the row.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Answers {
    elaborator: bool,
    certifier: bool,
}

impl Answers {
    /// Both checkers on one side, which is what a row's seed derives.
    fn both(holds: bool) -> Self {
        Self {
            elaborator: holds,
            certifier: holds,
        }
    }
}

impl fmt::Display for Answers {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        let says = |holds: bool| match holds {
            true => "held",
            false => "refused",
        };
        write!(
            formatter,
            "{} by the elaborator and {} by the certifier",
            says(self.elaborator),
            says(self.certifier)
        )
    }
}

/// What each checker says of each row when it alone is asked: the elaborator through [`elaborator_alone`], the certifier through [`certifier_alone`]. A refusal that is no mismatch is no answer from either, and fails the audit that asked.
fn asked_alone(header: &str, name: &str, rows: &[(String, String)]) -> Vec<Answers> {
    let claims = rows
        .iter()
        .map(|(_, claim)| claim.as_str())
        .collect::<Vec<_>>();

    answered(
        name,
        &claims,
        elaborator_alone(header, name, rows),
        certifier_alone(header, rows),
    )
}

/// What each checker says of each of `claims`: whether the elaborator took its proof, and how the certifier refused it, where it did. A refusal of the certifier's that is no mismatch is no answer, and fails the audit that asked.
fn answered(
    name: &str,
    claims: &[&str],
    elaborator: Vec<bool>,
    certifier: Vec<Option<curios_cert::Error>>,
) -> Vec<Answers> {
    certifier
        .into_iter()
        .zip(elaborator)
        .zip(claims)
        .map(|((refusal, elaborator), claim)| Answers {
            elaborator,
            certifier: match refusal {
                None => true,
                Some(curios_cert::Error::Mismatch { .. }) => false,
                Some(error) => panic!(
                    "{name}: the certifier, asked alone, refuses `{claim}` otherwise than as a mismatch: {error:?}"
                ),
            },
        })
        .collect()
}

/// A claim `Eq(…)(left, right)` taken apart: its head — `Eq()`, or `Eq(@T)` where the claim states its sides' type — and its two sides.
fn sides(claim: &str) -> (&str, &str, &str) {
    // The second parenthesis opened outside every other opens the sides: the first is the list `Eq`'s hidden parameter is given in.
    let mut depth = 0usize;
    let mut lists = 0usize;
    let opens = claim.char_indices().find_map(|(at, character)| {
        match character {
            '(' | '[' | '{' => {
                lists += usize::from(depth == 0);
                depth += 1;
            }
            ')' | ']' | '}' => depth -= 1,
            _ => {}
        }
        (lists == 2).then_some(at)
    });
    let equation = opens
        .filter(|_| claim.starts_with("Eq("))
        .and_then(|at| Some((&claim[..at], claim[at + 1..].strip_suffix(')')?)));
    let Some((head, inner)) = equation else {
        panic!("`{claim}` is no equation");
    };

    match top_level(inner)[..] {
        [left, right] => (head, left, right),
        _ => panic!("`{claim}` does not have two sides"),
    }
}

/// A comma-separated list's items: split at its top-level commas, those outside every bracket and every quoted literal, so a binder's proposition or a claim's side stays whole.
fn top_level(list: &str) -> Vec<&str> {
    let mut parts = Vec::new();
    let (mut depth, mut start) = (0usize, 0usize);
    let mut quote = None;
    let mut characters = list.char_indices();
    while let Some((at, character)) = characters.next() {
        match (quote, character) {
            (Some(_), '\\') => {
                characters.next();
            }
            (Some(open), _) if character == open => quote = None,
            (Some(_), _) => {}
            (None, '"' | '\'') => quote = Some(character),
            (None, '(' | '[' | '{') => depth += 1,
            (None, ')' | ']' | '}') => depth -= 1,
            (None, ',') if depth == 0 => {
                parts.push(list[start..at].trim());
                start = at + 1;
            }
            (None, _) => {}
        }
    }
    parts.push(list[start..].trim());
    parts.retain(|part| !part.is_empty());
    parts
}

/// One binder of a telescope the sweep reorders: its name, its type, and the binders its type names.
pub struct Binder<'a> {
    pub name: &'a str,
    pub type_: &'a str,
    pub needs: &'a [&'a str],
}

/// `count` orders of `binders`, each a telescope as source: the order they are declared in, that order reversed, and shuffles drawn from a fixed sequence, so every run states the same orders. A binder is kept after the binders its type names, by taking from each candidate order the first binder whose needs are already placed.
///
/// **An order is a verdict's adversary.** A binder is minted where it is declared, so its age, and with it a rank — the order a product holds its factors in, the side a linear view puts an atom on — moves with the declaration order, and a verdict that rests on a rank holds at one order and fails at another. Two fixed orders cannot tell such a verdict from a law; a sweep can.
pub fn orders(binders: &[Binder<'_>], count: usize) -> Vec<String> {
    let declared = (0..binders.len()).collect::<Vec<_>>();
    let mut state: u64 = 0x9E37_79B9_7F4A_7C15;
    let mut draw = move |below: usize| {
        state = state
            .wrapping_mul(6_364_136_223_846_793_005)
            .wrapping_add(1_442_695_040_888_963_407);
        (state >> 33) as usize % below
    };
    (0..count)
        .map(|order| {
            let mut candidate = declared.clone();
            match order {
                0 => {}
                1 => candidate.reverse(),
                _ => {
                    for at in (1..candidate.len()).rev() {
                        candidate.swap(at, draw(at + 1));
                    }
                }
            }
            let mut placed: Vec<usize> = Vec::new();
            while !candidate.is_empty() {
                let next = candidate
                    .iter()
                    .position(|index| {
                        binders[*index]
                            .needs
                            .iter()
                            .all(|need| placed.iter().any(|done| binders[*done].name == *need))
                    })
                    .expect("a binder's needs are binders of the telescope, with no cycle");
                placed.push(candidate.remove(next));
            }
            placed
                .iter()
                .map(|index| format!("{}: {}", binders[*index].name, binders[*index].type_))
                .collect::<Vec<_>>()
                .join(", ")
        })
        .collect()
}
