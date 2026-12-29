//! The laws a search applies by itself: of each unknown of a bound that is one call over another, `List/length([..xs, x])`, the law a unit publishes of the two ([`Context::laws`]), read as one more fact.
//!
//! **Asked once the facts leave values, so a bound proved without one is proved as it was.** What each unknown calls says which law is of it, and the calls say what the law is handed, so nothing is matched against the laws in scope and none is tried.
//!
//! **It comes to an end.** A law's right side is arithmetic over calls handed parts of what the two were handed, and those calls alone are looked up in turn, as the law writes them: `List/length([..a, ..b, ..c])` asks for the law of `[..b, ..c]`, and there it ends. One may be as large as the call it was left by, `mix(t, t)` of `mix(twice(s), t)`. But the values all of them are handed are parts of what the bound was written with ([`left_by`]), which are so many, and two calls that differ in nothing the bound holds are looked up once ([`CallOver::asked`]).
//!
//! **An unknown no law says anything of is told**, where it is a call over a call: a law its author took away refuses a bound that never named it, and nothing else in the report would say what is missing.

use {
    super::{Facts, Origin, Statement, Target, inferred, over_what, read_laws},
    crate::{Atoms, Binders, CallOver, Context, Error, Opened, is_prop, left_by, synth_neutral},
    curios_core::{Probe, Term},
    curios_surface::embed,
    curios_tracing::{profile, sample},
    std::collections::HashSet,
};

/// What looking up the laws of a bound's unknowns came to.
#[derive(Default)]
pub struct Laws {
    /// Whether one was read.
    pub read: bool,
    /// The unknowns of the bound that are a call over a call, and of which no law read says anything.
    pub unsaid: Vec<Term>,
}

/// Read into `facts` the laws of what `target` is over, and of what each leaves in turn.
pub fn laws(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    target: Option<&Target>,
) -> Result<Laws, Error> {
    profile!("entailment::laws");
    let Some(target) = target else {
        return Ok(Laws::default());
    };
    let (unknowns, written) = over_what(context, atoms, target);
    let mut calls = unknowns
        .iter()
        .flat_map(|unknown| CallOver::each(context, unknown))
        .collect::<Vec<_>>();
    // What reading opens is asked of as the side writes it, and first: `Str/length(Str/concat(a, b))` is read as a count over bytes, and its law is of the two functions. Two operations of the language stand as they are read.
    calls.extend(
        written
            .iter()
            .flat_map(|call| CallOver::each(context, call))
            .filter(CallOver::is_of_a_declaration),
    );
    let own = calls
        .iter()
        .flat_map(CallOver::everything)
        .cloned()
        .collect::<HashSet<_>>();
    let mut met = HashSet::new();
    let mut statements = Vec::new();
    while let Some(over) = calls.pop() {
        if !met.insert(over.asked(&own)) {
            continue;
        }
        for (name, law) in context.laws(&over) {
            let Some(applied) = law.applied(name, &over) else {
                continue;
            };
            // Nothing is left of the types its parts settled at, as of a statement that goes nowhere: the proof that names it is elaborated where it is written.
            let recorded = context.checked_mark();
            let stated = inferred(context, &applied);
            context.truncate_checked(recorded);
            let Some((proof, stated)) = stated? else {
                continue;
            };
            calls.extend(left_by(context, &over, &stated, &own));
            statements.push(Statement {
                stated,
                proof: embed(&proof),
                origin: Origin::Law(name),
            });
        }
    }
    sample!("entailment::laws_asked", met.len());
    sample!("entailment::laws_found", statements.len());

    let said = match statements.is_empty() {
        true => Vec::new(),
        false => read_laws(context, atoms, facts, target, statements)?,
    };
    let mut unsaid = Vec::new();
    for unknown in unknowns {
        if !said.contains(&unknown) && is_over_a_value(context, &unknown)? {
            unsaid.push(unknown);
        }
    }

    Ok(Laws {
        read: !said.is_empty(),
        unsaid,
    })
}

/// Whether `unknown` is a call over a call that is a value: one over a call that proves something is over no call a law could be of.
fn is_over_a_value(context: &mut Context, unknown: &Term) -> Result<bool, Error> {
    for over in CallOver::each(context, unknown) {
        let within = over.within();
        let type_ = synth_neutral(context, &Binders::default(), &Opened::default(), within)
            .probed()
            .map_err(|refusal| Error::reduce_exhausted(within.clone(), refusal))?
            .flatten();
        let proves = match type_ {
            Some(type_) => is_prop(context, &type_)?,
            None => false,
        };
        if !proves {
            return Ok(true);
        }
    }

    Ok(false)
}
