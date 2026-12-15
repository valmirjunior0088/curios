//! What each stage does as a program grows, counted.

#[cfg(test)]
mod tests;

use {
    crate::{Phase, Summary, phase, read_span},
    curios::{LOOKS, TALLIES, optimize, test_support::*},
    curios_anf::{ANF_OPTIMIZE, LOWER_TO_CPS},
    curios_binaryen::BINARYEN_OPTIMIZE,
    curios_cert::VERDICTS_WITHIN,
    curios_cps::CPS_OPTIMIZE,
    curios_cranelift::CRANELIFT_COMPILE,
    curios_elab::ELABORATE_AND_ZONK,
    curios_emit::INTO_WASM,
    curios_erase::ERASE_UNIT,
    curios_module::{INTO_CORE_UNIT, RootSource},
    curios_native::test_support::*,
    curios_pipeline::{Judging, compile_with_prelude},
    curios_surface::{ENTRYPOINT, Entrypoint, PARSE},
    std::{array, fmt},
};

/// What a stage's work is counted by.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Count {
    /// The looks its walks take at the nodes of a term, the tally the program hands the recorder ([`TALLIES`]).
    Looks,
    /// Nothing yet: a stage of ours whose walks read no term, whose count is the roadmap's "Parsing and the stages past erasure count their work".
    Pending,
    /// Nothing: a stage of Binaryen's or Cranelift's, which no guarantee of the pipeline rests on.
    Foreign,
}

/// A stage a compile passes: named as the measurement reads it, found by the span its owner opens over it with the group that span declares, and counted as `count` states.
#[derive(Clone, Copy)]
struct Stage {
    label: &'static str,
    span: &'static str,
    group: Option<&'static str>,
    count: Count,
}

impl Stage {
    const fn counted(label: &'static str, span: &'static str) -> Self {
        Self {
            label,
            span,
            group: None,
            count: Count::Looks,
        }
    }

    const fn pending(label: &'static str, span: &'static str) -> Self {
        Self {
            count: Count::Pending,
            ..Self::counted(label, span)
        }
    }

    const fn foreign(label: &'static str, span: &'static str) -> Self {
        Self {
            count: Count::Foreign,
            ..Self::counted(label, span)
        }
    }

    /// This stage, found by the group its span declares too.
    const fn in_group(self, group: &'static str) -> Self {
        Self {
            group: Some(group),
            ..self
        }
    }
}

/// The stages a compile passes, in order: the entrypoint's parse, its lowering, elaboration, the certifier's judgment, erasure, the ANF optimizer, the CPS lowering and its optimizer, emission, Binaryen and Cranelift. What a compile does before its text stage, the fold's preamble, is no stage: no pass runs there.
const STAGES: [Stage; 11] = [
    Stage::pending("parse", PARSE).in_group(ENTRYPOINT),
    Stage::counted("lower", INTO_CORE_UNIT),
    Stage::counted("elaborate", ELABORATE_AND_ZONK),
    Stage::counted("certify", VERDICTS_WITHIN),
    Stage::counted("erase", ERASE_UNIT),
    Stage::pending("anf-optm", ANF_OPTIMIZE),
    Stage::pending("cps", LOWER_TO_CPS),
    Stage::pending("cps-optm", CPS_OPTIMIZE),
    Stage::pending("emit", INTO_WASM),
    Stage::foreign("binaryen", BINARYEN_OPTIMIZE),
    Stage::foreign("cranelift", CRANELIFT_COMPILE),
];

/// What is stated of the growths, by the label of the stage each statement is of: those that read no growth in a stage counting their work, and those that grow past [`HELD_SLOPE`] in one, each with the document that holds its cost.
struct Stated {
    flat: &'static [(Growth, &'static str)],
    past: &'static [(Growth, &'static str, &'static str)],
}

/// What is stated of the growths of [`Growth::ALL`].
const STATED: Stated = Stated {
    flat: &[
        // Each pair of parentheses is gone once the text is lowered, and so is any difference between the sizes past it.
        (Growth::Parentheses, "lower"),
        (Growth::Parentheses, "elaborate"),
        (Growth::Parentheses, "certify"),
        (Growth::Parentheses, "erase"),
        // A string literal is one node however long it is.
        (Growth::StringLiteral, "lower"),
        (Growth::StringLiteral, "erase"),
        // An arrow is a type, and erasure writes none; nor does it write a tuple type.
        (Growth::Arrow, "erase"),
        (Growth::ArrowDomains, "erase"),
        (Growth::TupleTypeSignatures, "erase"),
        // A literal spread in a literal is written into it when the text is lowered, and its levels with it.
        (Growth::ListSpreads, "elaborate"),
        (Growth::ListSpreads, "certify"),
        (Growth::ListSpreads, "erase"),
        (Growth::BytesSpreads, "elaborate"),
        (Growth::BytesSpreads, "certify"),
        (Growth::BytesSpreads, "erase"),
        // A module is a scope and holds no term: what grows is the path of the one value at its centre, which no counted stage reads.
        (Growth::Modules, "lower"),
        (Growth::Modules, "elaborate"),
        (Growth::Modules, "certify"),
        (Growth::Modules, "erase"),
        // A test's body is built by the build of its package's tests alone, which this measurement does not take.
        (Growth::Tests, "lower"),
        (Growth::Tests, "elaborate"),
        (Growth::Tests, "certify"),
        (Growth::Tests, "erase"),
    ],
    past: &[
        (Growth::ProductCommuted, "elaborate", PRODUCTS_COMMUTE),
        (Growth::ProductCommuted, "certify", PRODUCTS_COMMUTE),
        (Growth::CodomainSummed, "elaborate", TURNED_SUPERLINEAR),
        (Growth::CodomainSummed, "certify", TURNED_SUPERLINEAR),
        (Growth::Lists, "elaborate", LISTS_ELABORATED),
        (Growth::Projections, "certify", TYPES_NEST),
        (Growth::StructLiterals, "elaborate", TYPES_NEST),
        (Growth::StructLiterals, "certify", TYPES_NEST),
        (Growth::StructLiterals, "erase", TYPES_NEST),
        (Growth::Bangs, "elaborate", TYPES_NEST),
        (Growth::Bangs, "certify", TYPES_NEST),
        (Growth::Bangs, "erase", TYPES_NEST),
        (Growth::Declarations, "elaborate", TYPES_NEST),
        (Growth::TuplePatterns, "lower", PATTERNS_NEST),
        (Growth::TuplePatterns, "elaborate", PATTERNS_TAKEN_APART),
        (Growth::TuplePatterns, "certify", PATTERNS_TAKEN_APART),
        (Growth::StructPatterns, "elaborate", PATTERNS_TAKEN_APART),
        (Growth::StructPatterns, "certify", PATTERNS_TAKEN_APART),
        (
            Growth::TupleMatchPatterns,
            "elaborate",
            PATTERNS_TAKEN_APART,
        ),
        (Growth::TupleMatchPatterns, "certify", PATTERNS_TAKEN_APART),
        (
            Growth::StructMatchPatterns,
            "elaborate",
            PATTERNS_TAKEN_APART,
        ),
        (Growth::StructMatchPatterns, "certify", PATTERNS_TAKEN_APART),
        (
            Growth::VariantPatterns,
            "certify",
            CONSTRUCTOR_PATTERNS_NEST,
        ),
        (Growth::VariantPatterns, "erase", CONSTRUCTOR_PATTERNS_NEST),
        (
            Growth::VariantMatchPatterns,
            "certify",
            CONSTRUCTOR_PATTERNS_NEST,
        ),
        (
            Growth::VariantMatchPatterns,
            "erase",
            CONSTRUCTOR_PATTERNS_NEST,
        ),
        (
            Growth::ListMatchPatterns,
            "elaborate",
            CONSTRUCTOR_PATTERNS_NEST,
        ),
        (
            Growth::ListMatchPatterns,
            "certify",
            CONSTRUCTOR_PATTERNS_NEST,
        ),
        (
            Growth::ListMatchPatterns,
            "erase",
            CONSTRUCTOR_PATTERNS_NEST,
        ),
    ],
};

/// The specification that holds `ProductCommuted`'s cost.
const PRODUCTS_COMMUTE: &str =
    "compilation/204, Checking that two products commute costs near their size";

/// The specification that holds `CodomainSummed`'s cost.
const TURNED_SUPERLINEAR: &str =
    "arithmetic/104, The ring's equations and the theory leave the trusted base";

/// Why a growth fails the measurement at a stage that counts its work, by the stage's label.
#[derive(Debug, PartialEq)]
enum Failure {
    /// The stage opened no span at one of the sizes: its work is read under a name nothing opens.
    NotFound(&'static str),
    /// The stage read no growth, and none is stated.
    Flat(&'static str),
    /// The stage is stated flat and grows, at this slope.
    Grows(&'static str, f64),
    /// The stage grows past [`HELD_SLOPE`], at this slope.
    Past(&'static str, f64),
    /// The stage is stated past [`HELD_SLOPE`], held by this document, and is no longer past it.
    NoLongerPast(&'static str, &'static str),
}

impl fmt::Display for Failure {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::NotFound(stage) => write!(formatter, "{stage} opened no span"),
            Self::Flat(stage) => write!(formatter, "{stage} read no growth, and none is stated"),
            Self::Grows(stage, slope) => {
                write!(formatter, "{stage} is stated flat, and grows {slope:.2}")
            }
            Self::Past(stage, slope) => write!(formatter, "looks at {stage} grow {slope:.2}"),
            Self::NoLongerPast(stage, holder) => write!(
                formatter,
                "{stage} is stated past the slope, held by {holder}, and is no longer past it"
            ),
        }
    }
}

/// One compile of `source`, from its parse to Cranelift's machine code, as a phase.
fn compiled(source: &str) -> Phase<()> {
    phase(TALLIES, || {
        let entrypoint = source.parse::<Entrypoint>().expect("a growth parses");
        let (module, _) = compile_with_prelude(
            &Judging::default(),
            &entrypoint,
            &RootSource::none(),
            |_| {},
        )
        .expect("a growth compiles");
        start_test_engine();
        curios_cranelift::compile(
            &optimize(&module).expect("the module keeps to its engines' limits"),
        )
        .expect("an optimized growth compiles to machine code");
    })
}

/// The span `compiled` aggregated for `stage`, where the compile reached it.
fn span<'a>(compiled: &'a Phase<()>, stage: &Stage) -> Option<&'a Summary> {
    compiled
        .profile
        .summaries
        .iter()
        .find(|summary| summary.name == stage.span && summary.group.as_deref() == stage.group)
}

/// What `compiled`'s walks looked at in each stage, in [`STAGES`]' order: what the stage's span added to the look count, `None` where the compile opened no span of it.
fn looks_by_stage(compiled: &Phase<()>) -> [Option<u64>; 11] {
    STAGES.map(|stage| {
        span(compiled, &stage).map(|summary| {
            summary
                .tallies
                .iter()
                .find(|tallied| tallied.name == LOOKS)
                .expect(
                    "a span a phase aggregates carries the tallies the phase hands the recorder",
                )
                .added
        })
    })
}

/// How a column grows across three sizes each double the last: the second difference over the first, so what every compile pays whatever its size cancels. Two is linear, four quadratic. `None` where the column does not grow.
fn slope(small: u64, middle: u64, large: u64) -> Option<f64> {
    let first = middle.checked_sub(small)?;
    let second = large.checked_sub(middle)?;
    // Under a fiftieth of what the smallest compile did, a stage's growth is noise around its fixed cost.
    (first > 0 && first * 50 >= small.max(1)).then(|| second as f64 / first as f64)
}

/// The steepest slope a growth's looks may show in a stage: two is linear and four quadratic, so three tells them apart with room on both sides, for a logarithm's factor.
const HELD_SLOPE: f64 = 3.0;

/// What fails `growth`, read off its looks in each of [`STAGES`] at its three sizes against what `stated` says of it: each stage that counts its work is found at every size, and grows under [`HELD_SLOPE`] but where it is stated flat, where it reads no growth, and where it is stated past it, where it grows past it and fails once it no longer does. A stage no count reaches is not judged.
fn judged(growth: Growth, looks: &[[Option<u64>; 3]; 11], stated: &Stated) -> Vec<Failure> {
    STAGES
        .iter()
        .zip(looks)
        .filter(|(stage, _)| stage.count == Count::Looks)
        .filter_map(|(stage, sizes)| {
            let [Some(small), Some(middle), Some(large)] = *sizes else {
                return Some(Failure::NotFound(stage.label));
            };
            let slope = slope(small, middle, large);
            if stated.flat.contains(&(growth, stage.label)) {
                return slope.map(|slope| Failure::Grows(stage.label, slope));
            }
            let holder = stated
                .past
                .iter()
                .find(|(past, label, _)| *past == growth && *label == stage.label)
                .map(|(_, _, holder)| *holder);
            match (slope, holder) {
                (None, None) => Some(Failure::Flat(stage.label)),
                (Some(slope), None) => {
                    (slope > HELD_SLOPE).then_some(Failure::Past(stage.label, slope))
                }
                (Some(slope), Some(_)) if slope > HELD_SLOPE => None,
                (_, Some(holder)) => Some(Failure::NoLongerPast(stage.label, holder)),
            }
        })
        .collect()
}

/// The size each growth is counted at, doubled twice: large enough that its own work outgrows the prelude's and a quadratic term shows past the linear one, small enough that a growth whose stage is quadratic or worse today is counted in seconds.
fn base(growth: Growth) -> usize {
    match growth {
        Growth::LetPlus | Growth::LetCall => 25,
        Growth::Statements
        | Growth::ParametersSummed
        | Growth::CodomainSummed
        | Growth::Lambdas
        | Growth::Lets
        | Growth::ChainedMatches => 100,
        Growth::Matches => 200,
        Growth::ProductCommuted | Growth::Loops => 128,
        Growth::Lists | Growth::ListOpen | Growth::Parameters => 400,
        Growth::Calls | Growth::RightPlus | Growth::LeftPlus | Growth::LetsSummed => 250,
        Growth::Definitions
        | Growth::Functions
        | Growth::Strings
        | Growth::Arms
        | Growth::Tuple
        | Growth::Fields
        | Growth::StructReaders
        | Growth::Constructors
        | Growth::Values
        | Growth::DefaultedMatches
        | Growth::ComparedConstructions
        | Growth::AliasReaders
        | Growth::ArrowAliasReaders
        | Growth::Methods => 250,
        Growth::List
        | Growth::Parentheses
        | Growth::Arrow
        | Growth::ArrowDomains
        | Growth::TupleTypes
        | Growth::TupleTypeSignatures
        | Growth::ListSpreads
        | Growth::BytesSpreads
        | Growth::ByteAtoms
        | Growth::Tests => 1000,
        Growth::Annotations
        | Growth::MatchHeads
        | Growth::LetValues
        | Growth::Spreads
        | Growth::Guards
        | Growth::Tuples
        | Growth::Projections
        | Growth::Declarations
        | Growth::StructPatterns
        | Growth::TupleMatchPatterns
        | Growth::StructMatchPatterns
        | Growth::Modules => 250,
        // These and the next grow as the square of their depth or faster, in a stage compilation's findings hold, so each base is held to what is counted in seconds.
        Growth::BindGuards | Growth::HeadlessMatches | Growth::Bangs | Growth::TuplePatterns => 100,
        Growth::LocalFunctions
        | Growth::StructLiterals
        | Growth::VariantPatterns
        | Growth::VariantMatchPatterns
        | Growth::ListMatchPatterns => 50,
        Growth::StringLiteral => 2000,
        Growth::WitnessChain | Growth::FunctionChain => 8,
        // The elaborator's looks of it are quadratic still, and under the held slope only where the linear term is the larger, as it is here.
        Growth::GuardChain => 40,
    }
}

/// How each stage's work grows as a program grows along each axis an author grows one: every growth compiled at three sizes, each double the last, each compile a phase from its parse to Cranelift's machine code, `<growth>/x<k>` at the `k`-fold size, and each stage read off the span its owner opens over it ([`STAGES`]), `<growth>/<stage>/x<k>`: its time, its calls, what it allocated and the bytes it took, and its looks, each sized by the growth's `n`.
///
/// `cargo xbench measure growth_slopes` takes it.
///
/// A slope is read off the figures, never filed: the second difference over the first across the three sizes, so what every compile pays whatever its size cancels, two linear and four quadratic. Looks alone repeat from run to run, so the measurement's own assert holds them alone ([`judged`]), a test of the suite holding them taking most of a minute: each stage counting its work — the lowering, elaboration, the certifier's judgment and erasure, each read off the span its owner opens over its walk — is found in every growth and grows in each under [`HELD_SLOPE`]. A counted stage it finds no span of, or that reads no growth where none is stated flat, fails it, and so does one past the slope unless it is stated past with the document that holds its cost, which fails it in turn once the growth is under the slope ([`STATED`]). Parsing and the stages past erasure read no term, so no look counts their work, and Binaryen's and Cranelift's is held to nothing ([`Count`]). Allocations and bytes move with the keys a run draws and times with the machine, and are read with their spans in the record, never bounded.
///
/// # Its records
///
/// `cargo xbench report growth_slopes` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn growth_slopes() {
    let mut failed = Vec::new();

    for growth in Growth::ALL {
        let base = base(growth);
        // Compiled once unread first: the prelude's modules are restored where a compile first reads them, so the smallest size would otherwise carry its growth's first restores and steepen its slope.
        compiled(&grown(growth, base));
        let sizes = [base, base * 2, base * 4];
        let compiles = sizes.map(|size| compiled(&grown(growth, size)));

        for ((multiple, size), compile) in [1, 2, 4].into_iter().zip(sizes).zip(&compiles) {
            let size = Some(size as u64);
            compile.read(&format!("{growth:?}/x{multiple}"), size);
            for stage in &STAGES {
                if let Some(summary) = span(compile, stage) {
                    read_span(
                        &format!("{growth:?}/{}/x{multiple}", stage.label),
                        summary,
                        size,
                    );
                }
            }
        }

        let by_size = compiles.each_ref().map(looks_by_stage);
        let looks = array::from_fn(|stage| by_size.map(|looks| looks[stage]));
        failed.extend(
            judged(growth, &looks, &STATED)
                .into_iter()
                .map(|failure| format!("{growth:?}: {failure}")),
        );
    }

    assert!(
        failed.is_empty(),
        "growths that failed:\n{}",
        failed.join("\n")
    );
}
