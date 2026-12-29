//! The matrix compiler: a match as it is written, compiled into the single-level matches the eliminators rebuild.
//!
//! [`elaborate_matrix`] takes the [`Matrix`] lowering wrote and builds the decision tree its rows come to (Maranget, "Compiling Pattern Matching to Good Decision Trees"), with each column's cases read off its type. Columns are taken left to right. A column no row takes apart is retired, each name written there bound to it. A tuple or struct column is flattened into its fields' projections, and into the fields themselves where the column is a tuple written in place. Any other is a dispatch: the rows that name a case are its arm, a row that writes a binder there joins the arm of every case some row names, and where the type has a case no row names, the rows that write a binder are what any other value takes.
//!
//! Each dispatch is an eliminator's own, taken a step at a time ([`NominalSplit`] and its kin): the column is resolved as a scrutinee, each case is entered as an arm of it is, with the rows of that case over the columns left as the arm's body, and the match is rebuilt from the arms. So what an arm assumes is stated once, for the tree and for a match written one level deep.
//!
//! **A row is typed once, where its own pattern states it.** A row whose every case on the way to its leaf is one it states is elaborated at that leaf, whose frames are the row's own. A row that a binder of its own put under a case another row wrote reaches a leaf whose frames hold more than it states, and may reach several. It is elaborated once, by its own walk ([`Compiler::walk`]): its cases entered alone, standing on the frames held where the match is entered. Each leaf it reaches holds that body with the leaf's binders in the places of the walk's ([`Term::substitute`]), which the elaborator does not type again and the certifier does.
//!
//! **The row that cannot fail**, a final row that takes nothing apart and has no guard, after rows of which one takes the scrutinee apart, states no case, so it is read where the match stands and at the match's own type, once, after the rows before it: written in place where one leaf reaches it, and bound once as a function of no argument, called from each, where more do. Where no row takes the scrutinee apart there is one leaf, and every row is read there.
//!
//! **Arm order decides nothing between patterns.** The rows that reach a leaf are its candidates, and the first written is taken. Each of the others either has it as a case, a general arm standing after its exception, or is a case of it, which no value reaches there; two that are neither would mean one thing in one order and another in the other, and the match is refused. A case no row reaches is entered all the same and closed by the contradiction the facts in scope prove there, as an omitted bound at `False` is proved ([`Compiler::unreached`]); where they prove none it is a value no arm matches, reported as its pattern. A case the scrutinee is known not to be at is no case left out ([`NatSplit::leaves_out`] and its kin): the match is the arm of the one it is at, which is read, and computed only where a case has no row ([`Scrutinee::uncovered`]). A row no leaf takes is an arm no value reaches.
//!
//! **A row with guards takes nothing for itself** ([`Compiler::guarded`]). Where it is the first candidate, its guards run, and where one fails the candidates after it are what the value takes. A row whose one guard is a `Bool` is a `Bool` split at its leaf, or at each of its leaves where it is typed once for several, its own body the true case and the candidates after it the false one, so they are read under the condition's failure; any other row with guards fails in more ways than one, so the candidates after it are read once, at the leaf, and stand wherever one of its guards fails.
//!
//! **An arm of several alternatives is a row for each**, typed apart as arms of their own are, so two of them that reach one leaf are refused, whichever is a case of the other: an arm's alternatives match no value in common, and no order among them says which typing a value takes.

#[cfg(test)]
mod tests;

use {
    super::{
        BoolSplit, Expectation, Front, Mode, NatSplit, NominalSplit, Scrutinee, Sequence,
        SequenceSplit, SwitchSplit, absurd, elaborate, fields_read_here, leaving, payload_fills,
        placed_members, plain_labels, projected_over, realize, realize_truth, record_keyword,
        reference, refused_scrutinee,
    },
    crate::{
        BirthMark, BoundAt, Context, Entailed, Error, HeldFrames, LonePlace, Noted, OpenedBy,
        ParkedWork, Passed, PatternShape, Resolved, RuledOut, TupleLiteral, TypedUse, Uncomputed,
        Unreached, WrittenLiteral, check, entail, entail_again, entail_within, equal_in_its_arm,
        expect, expect_as, literal_carriers, locals_outside_spines, overturned, quality_of,
        read_by_value, reduce_with, stuck_on_metavar, tuple_literal, undetermined_type,
        written_place, zonk_solved_term_metas,
    },
    curios_common::{Plicity, recurse},
    curios_core::{
        Atom, Bound, Build, Exhaustion, Extent, Free, Global, InductArm, Intrinsic, IntrinsicHead,
        Keyed, Keys, Label, Many, Mention, Nat, Probe, Proj, Quality, ReduceError, Scope,
        StructType, Subterm, Telescope, Term, TupleType,
    },
    curios_num::{Integer, Natural},
    curios_surface::{
        Arm, Ending, EntryLabel, FieldLabel, Lowered, LoweredElements, LoweredGuard, LoweredNumLit,
        LoweredPattern, LoweredSlot, Matrix, Node, Numeral, ProofAsked, Row, Subpattern,
        SyntaxRegistry, Transient, WrittenAt, WrittenPlace, WrittenProj, embed, written_pattern,
    },
    std::{
        cell,
        collections::{BTreeMap, BTreeSet, HashMap, HashSet},
        mem,
        rc::Rc,
        sync::OnceLock,
    },
};

/// Whether `matrix`, checked at `goal`, waits for it: the match splits into cases, and `goal` holds a part that what the term awaiting it has yet to read may give ([`Context::may_be_given`]). An arm meets its goal at its own case, so what it solved there would be that case's answer: `n`, off a proof at `0`, where the call's result says `n + n`.
///
/// **The result of a match around, whose sort nothing has decided, is not waited for.** The arms are to decide it, and a match on a proposition reads that sort as soon as its arms are elaborated ([`NominalSplit::rebuild`]), ahead of what waits in them. Anything else is waited for whatever its sort, since a type may have none until it is given: the `A` of `Option/some`, declared at `Sort`, what an operator's operands are of, and what a list holds.
pub fn waits_for_its_goal(
    context: &mut Context,
    matrix: &Matrix,
    goal: &Term,
) -> Result<bool, Error> {
    let splits = |row: &Row| !row.guards().is_empty() || refutations(row.pattern()) > 0;
    if !goal.has_metavar() || !matrix.rows().any(splits) {
        return Ok(false);
    }
    let spelled = zonk_solved_term_metas(context, goal);
    if !context.may_be_given(&spelled) {
        return Ok(false);
    }

    Ok(match quality_of(context, &spelled)? {
        Some(Quality::Prop | Quality::Type | Quality::Param(_)) => true,
        Some(Quality::Meta(_)) | None => {
            !matches!(&*spelled, Subterm::Metavar(open) if context.is_match_result(open.id))
        }
    })
}

/// Compile `matrix`, which `term` holds, into the tree of matches it comes to, each elaborated as it is built.
pub fn elaborate_matrix(
    context: &mut Context,
    matrix: &Matrix,
    term: &Lowered,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    if let Some(bound) = computed_once(context, matrix, term) {
        return elaborate(context, &bound, mode);
    }

    let births = context.mark_births();
    let mut compiler = Compiler::over(context, matrix, term, mode.clone(), births);
    let compiled = compiler.whole(context, mode);
    context.end_births(births);

    compiled.map_err(|error| match compiler.misshapen.get() {
        true => error.outside_ruled_out_arms(),
        false => error,
    })
}

/// The match `term` holds, over its scrutinee computed ahead of it: a `let` of no name for each value that computes, around the match on what they bind. A column is a term, which the dispatch, each name and each field read of it write again, so a scrutinee that computes is bound where an arm names it, takes it apart into its fields, none among them, or has a guard, and each value of a tuple written in place wherever it computes, from the left, whatever the arms read of it. `None` where nothing is bound: where nothing reads the scrutinee a second time, and where it is a read already ([`is_read`]), or a tuple of them.
fn computed_once(context: &mut Context, matrix: &Matrix, term: &Lowered) -> Option<Lowered> {
    let rows = matrix.rows().collect::<Vec<_>>();
    let read_again = match rows.as_slice() {
        // A lone name is the one `let` the match comes to.
        [row] if row.guards().is_empty() => takes_its_fields(row.pattern()),
        rows => rows.iter().any(|row| {
            matches!(Shape::of(row.pattern()), Shape::Binder)
                || takes_its_fields(row.pattern())
                || !row.guards().is_empty()
        }),
    };
    if !read_again && tuple_literal(&matrix.head).is_none() {
        return None;
    }

    let mut computed = Vec::new();
    let head = read_off(context, &matrix.head, &mut computed);
    if computed.is_empty() {
        return None;
    }
    let over = Matrix {
        head,
        arms: matrix.arms.clone(),
    };
    let bound = computed.into_iter().rev().fold(
        placed(Lowered::matrix(over), term),
        |tail, (name, value)| {
            let hole = Lowered::hole(context.mint_metavar());

            placed(Lowered::let_(&name, hole, value, tail), term)
        },
    );

    Some(bound)
}

/// `head` as a match reads it once what computes in it is bound: itself where it is a read, a tuple written in place with each of its values so, its labels kept, and otherwise a local of no name, filed in `computed` beside the value it stands for, in the order the values are written.
fn read_off(
    context: &mut Context,
    head: &Lowered,
    computed: &mut Vec<((Free, WrittenPlace), Lowered)>,
) -> Lowered {
    if is_read(head) {
        return head.clone();
    }
    if let Some(TupleLiteral { fields, names }) = tuple_literal(head) {
        let fields = fields
            .iter()
            .enumerate()
            .map(|(at, field)| {
                let field = recurse(|| read_off(context, field, computed));
                (names.get(at).cloned().flatten(), field)
            })
            .collect::<Vec<_>>();

        return placed(Lowered::tuple_named(fields), head);
    }
    let name = context.fresh_written(None);
    let local = placed(Lowered::free_var(&name.0), head);
    computed.push((name, head.clone()));

    local
}

/// `term` at the place `written` was written.
fn placed(term: Lowered, written: &Lowered) -> Lowered {
    match written.extent() {
        Some(extent) => term.with_extent(extent),
        None => term,
    }
}

/// Whether `pattern` takes the value it matches apart into its fields: a tuple or a structure, one of no fields among them, whose value is computed as any other's is.
fn takes_its_fields(pattern: &LoweredPattern) -> bool {
    matches!(Shape::of(pattern), Shape::Apart(Apart::Fields(_)))
}

/// Whether `term` computes nothing: a local, a declaration, whose value is computed once, or a field read of one.
fn is_read(mut term: &Lowered) -> bool {
    loop {
        term = match &**term {
            Node::Core(Subterm::Proj(Proj { head, .. }))
            | Node::Transient(Transient::Proj(WrittenProj { head, .. })) => head,
            Node::Core(Subterm::Var(_) | Subterm::Instance(_))
            | Node::Transient(Transient::Name(_)) => return true,
            _ => return false,
        };
    }
}

/// What a row writes at one column beside the place of the first binder it writes there among its row's, or nothing where the compiler put the column under a pattern another row wrote, which the row reads as a binder that binds nothing.
type Cell<'m> = Option<(Shape<'m>, usize)>;

/// A row a split or a flattening reads, beside what it writes at the column read, as that reader takes it, and the place of the first binder it writes there; or nothing, where it writes a name, `_` or nothing there.
type Typed<'m, T> = (Option<(T, usize)>, Line<'m>);

/// What a row writes at a column, read once ([`Shape::of`]): a name, `_`, or what takes the column apart. Every reader of a cell matches this answer, and none asks a pattern again what it is.
#[derive(Clone, Copy)]
enum Shape<'m> {
    Binder,
    Wildcard(WrittenPlace),
    Apart(Apart<'m>),
}

/// What takes a column apart: fields, which every value of the column's type has, or a case of the type, which a split of the column is made by.
#[derive(Clone, Copy)]
enum Apart<'m> {
    Fields(Fields<'m>),
    Case(Case<'m>),
}

/// A tuple pattern, or a struct pattern: the head it is written with, the structure the head resolved to, and its fields.
#[derive(Clone, Copy)]
enum Fields<'m> {
    Tuple(&'m [(Option<FieldLabel>, Subpattern)]),
    Struct {
        head: &'m str,
        structure: &'m Mention,
        fields: &'m [(Plicity, EntryLabel, Subpattern)],
    },
}

/// A case a row writes, which a split of its column is made by.
#[derive(Clone, Copy)]
enum Case<'m> {
    Variant(Variant<'m>),
    Truth(bool),
    Number(Number<'m>),
    Run(Run<'m>),
}

/// A constructor pattern: its tag, where the tag was written, and a pattern for each payload it writes, under the mark it is written under.
#[derive(Clone, Copy)]
struct Variant<'m> {
    tag: &'m Atom,
    at: &'m WrittenAt,
    args: &'m [(Plicity, Subpattern)],
}

/// A number a row writes, a literal or a successor, less as many successors of its value as the splits around it peeled ([`Number::peel`]).
#[derive(Clone, Copy)]
enum Number<'m> {
    Literal(Literal<'m>),
    Successor(Successor<'m>),
}

/// A literal, a numeral with its sign or a character, as it is written, less `peeled` successors of its value.
#[derive(Clone, Copy)]
struct Literal<'m> {
    written: &'m LoweredNumLit,
    peeled: usize,
}

/// `predecessor + step`, less `peeled` successors: always short of the whole step, since one peeled to its step is its predecessor's binder.
#[derive(Clone, Copy)]
struct Successor<'m> {
    predecessor: LoweredSlot,
    step: &'m Natural,
    peeled: usize,
}

/// What a literal is as a key: the integer a numeral written with its sign is, or the natural any other spells, a character its code point, less what was peeled.
enum Key<'m> {
    Signed(&'m Integer),
    Unsigned(Natural),
}

/// What a row writes at a column of truth values or of numbers, which share a `Bool`'s column, a numeral being realized at its column's type.
#[derive(Clone, Copy)]
enum Scalar<'m> {
    Truth(bool),
    Number(Number<'m>),
}

/// A run a row writes at a column of a sequence: a run pattern; what is left of one once a split has read elements off its front, which is a run of its own; a string pattern, the closed run of its bytes; or what is left of one.
#[derive(Clone, Copy)]
enum Run<'m> {
    Written(Sequence, &'m LoweredElements),
    Remains(Sequence, &'m [Subpattern], Ending),
    Str(&'m str),
    Text(&'m [u8]),
}

impl<'m> Shape<'m> {
    /// What `pattern` writes at its column.
    fn of(pattern: &'m LoweredPattern) -> Shape<'m> {
        let case = |case| Shape::Apart(Apart::Case(case));

        match pattern {
            LoweredPattern::Binder => Shape::Binder,
            LoweredPattern::Wildcard(written) => Shape::Wildcard(*written),
            LoweredPattern::Tuple(fields) => Shape::Apart(Apart::Fields(Fields::Tuple(fields))),
            LoweredPattern::Struct {
                head,
                structure,
                fields,
            } => Shape::Apart(Apart::Fields(Fields::Struct {
                head,
                structure,
                fields,
            })),
            LoweredPattern::Variant { tag, at, args } => {
                case(Case::Variant(Variant { tag, at, args }))
            }
            LoweredPattern::Bool(value) => case(Case::Truth(*value)),
            LoweredPattern::Literal(written) => case(Case::Number(Number::Literal(Literal {
                written,
                peeled: 0,
            }))),
            LoweredPattern::Succ { predecessor, step } => {
                case(Case::Number(Number::Successor(Successor {
                    predecessor: *predecessor,
                    step,
                    peeled: 0,
                })))
            }
            LoweredPattern::Str(value) => case(Case::Run(Run::Str(value))),
            LoweredPattern::List(elements) => {
                case(Case::Run(Run::Written(Sequence::List, elements)))
            }
            LoweredPattern::Bytes(elements) => {
                case(Case::Run(Run::Written(Sequence::Bytes, elements)))
            }
        }
    }

    /// Whether this is what a split peeling successors leaves of a literal: no part of the value is the row's to bind, so the successors peeled off it are the compiler's, and the row states no case by them, as its own walk, which reads the literal by its value, states none ([`Compiler::alone`]).
    fn is_peeled_literal(self) -> bool {
        matches!(
            self,
            Shape::Apart(Apart::Case(Case::Number(Number::Literal(Literal { peeled, .. })))) if peeled > 0
        )
    }

    /// Whether nothing written here can fail: a name, `_`, or fields whose patterns take nothing apart.
    fn takes_nothing_apart(self) -> bool {
        match self {
            Shape::Binder | Shape::Wildcard(_) => true,
            Shape::Apart(Apart::Fields(fields)) => fields
                .patterns()
                .into_iter()
                .all(|field| refutations(field) == 0),
            Shape::Apart(Apart::Case(_)) => false,
        }
    }
}

impl Apart<'_> {
    /// What this takes apart, as a report on a column whose patterns disagree names it: what is left of a run is a run of its sequence, and what is left of a number a number.
    fn said(self) -> PatternShape {
        match self {
            Apart::Fields(Fields::Tuple(fields)) => PatternShape::Tuple(fields.len()),
            Apart::Fields(Fields::Struct { head, .. }) => PatternShape::Structure(head.to_string()),
            Apart::Case(Case::Variant(_)) => PatternShape::Constructor,
            Apart::Case(Case::Truth(_)) => PatternShape::Truth,
            Apart::Case(Case::Number(_)) => PatternShape::Number,
            Apart::Case(Case::Run(Run::Str(_) | Run::Text(_))) => PatternShape::Text,
            Apart::Case(Case::Run(Run::Written(sequence, _) | Run::Remains(sequence, ..))) => {
                match sequence {
                    Sequence::List => PatternShape::List,
                    Sequence::Bytes => PatternShape::Bytes,
                }
            }
        }
    }
}

impl<'m> Fields<'m> {
    /// The pattern of each field, in the order written.
    fn patterns(self) -> Vec<&'m LoweredPattern> {
        match self {
            Fields::Tuple(fields) => fields.iter().map(|(_, field)| &**field).collect(),
            Fields::Struct { fields, .. } => fields.iter().map(|(_, _, field)| &**field).collect(),
        }
    }

    /// Whether `other`, written at the column this is, takes apart what this does: a tuple of as many fields, or the same structure, any of whose fields either may leave out. Where it does not, the column's patterns disagree.
    fn agrees(self, other: Fields<'_>) -> bool {
        match (self, other) {
            (Fields::Tuple(these), Fields::Tuple(those)) => these.len() == those.len(),
            (
                Fields::Struct {
                    structure: this, ..
                },
                Fields::Struct {
                    structure: that, ..
                },
            ) => this == that,
            _ => false,
        }
    }
}

impl<'m> Number<'m> {
    /// What this leaves past one more successor of its value: what is left of a successor's step, or its predecessor's binder once its step is spent, and a literal one less.
    fn peel(self) -> Shape<'m> {
        let number = match self {
            Number::Successor(Successor {
                predecessor,
                step,
                peeled,
            }) if Natural::from(peeled + 1) == *step => {
                return Shape::of(slot_pattern(predecessor));
            }
            Number::Successor(successor) => Number::Successor(Successor {
                peeled: successor.peeled + 1,
                ..successor
            }),
            Number::Literal(literal) => Number::Literal(Literal {
                peeled: literal.peeled + 1,
                ..literal
            }),
        };

        Shape::Apart(Apart::Case(Case::Number(number)))
    }

    /// What this writes, which says the carriers it takes apart ([`Error::MatrixLiteralColumn`]).
    fn written(self) -> WrittenLiteral {
        match self {
            Number::Literal(Literal {
                written: LoweredNumLit::Number(Numeral::Integer(_)),
                ..
            }) => WrittenLiteral::Signed,
            Number::Literal(Literal {
                written: LoweredNumLit::Character(_),
                ..
            }) => WrittenLiteral::Character,
            Number::Literal(_) => WrittenLiteral::Numeral,
            Number::Successor(_) => WrittenLiteral::Successor,
        }
    }
}

impl<'m> Literal<'m> {
    /// The key the literal is at its column. A column reads a key only once its rows have been realized at its type, a signed numeral being no natural's ([`Compiler::numbers`]), so an unsigned numeral's key is the natural it spells and a character's its code point.
    fn key(self) -> Key<'m> {
        let written = match self.written {
            LoweredNumLit::Number(Numeral::Integer(integer)) => return Key::Signed(integer),
            LoweredNumLit::Number(Numeral::Natural(natural)) => natural.clone(),
            LoweredNumLit::Character(character) => Natural::from(*character as u32),
        };

        Key::Unsigned(written.monus(&Natural::from(self.peeled)))
    }
}

impl Literal<'_> {
    /// Whether the literal's value at its column is `0`.
    fn is_zero(self) -> bool {
        matches!(self.key(), Key::Unsigned(value) if value.is_zero())
    }
}

impl Successor<'_> {
    /// What is left of the step, less what the splits around it peeled.
    fn left(self) -> Natural {
        self.step.monus(&Natural::from(self.peeled))
    }
}

impl<'m> Run<'m> {
    /// The sequence this is a run of: a string's and what is left of one are its bytes'.
    fn sequence(self) -> Sequence {
        match self {
            Run::Written(sequence, _) | Run::Remains(sequence, ..) => sequence,
            Run::Str(_) | Run::Text(_) => Sequence::Bytes,
        }
    }

    /// The run's first element beside what follows it, or nothing where it is empty.
    fn split(self) -> Option<(&'m LoweredPattern, Shape<'m>)> {
        // A string is the closed run of its bytes, each a byte's literal.
        let text = |bytes: &'m [u8]| {
            bytes.split_first().map(|(first, then)| {
                let after = Shape::Apart(Apart::Case(Case::Run(Run::Text(then))));

                (byte_pattern(*first), after)
            })
        };

        match self {
            Run::Written(sequence, elements) => elements
                .split()
                .map(|(first, then, ending)| (first, Run::after(sequence, then, ending))),
            Run::Remains(sequence, elements, ending) => elements
                .split_first()
                .map(|(first, then)| (&**first, Run::after(sequence, then, ending))),
            Run::Str(value) => text(value.as_bytes()),
            Run::Text(bytes) => text(bytes),
        }
    }

    /// The case of its column this takes whole: the empty one where it holds no element, and the nonempty one where it takes apart neither the first element nor what follows it.
    fn closes(self) -> Option<Front> {
        match self.split() {
            None => Some(Front::Empty),
            Some((first, after)) => (Shape::of(first).takes_nothing_apart()
                && after.takes_nothing_apart())
            .then_some(Front::Cons),
        }
    }

    /// What a run leaves past an element: its elements after it and its end, or its rest itself where no element is left of an open one.
    fn after(sequence: Sequence, then: &'m [Subpattern], ending: Ending) -> Shape<'m> {
        match (then, ending) {
            ([], Ending::Open(rest)) => Shape::of(slot_pattern(rest)),
            _ => Shape::Apart(Apart::Case(Case::Run(Run::Remains(sequence, then, ending)))),
        }
    }
}

/// The pattern of a byte's literal `byte`, as a string pattern's run reads each of its bytes.
fn byte_pattern(byte: u8) -> &'static LoweredPattern {
    static BYTES: OnceLock<Vec<LoweredPattern>> = OnceLock::new();

    &BYTES.get_or_init(|| {
        (0..=u8::MAX)
            .map(|byte| {
                LoweredPattern::Literal(LoweredNumLit::Number(Numeral::Natural(Natural::from(
                    u32::from(byte),
                ))))
            })
            .collect()
    })[usize::from(byte)]
}

/// A key a dispatch reads off its rows: a natural's, which a byte's and a character's are read as, or an integer's. One statement of a dispatch serves every carrier ([`Compiler::dispatch`]), each saying how its keys are read, written and typed, and which value no row writes.
trait DispatchKey: Ord + Clone + Sized {
    /// The carrier the scrutinee is held to.
    const CARRIER: IntrinsicHead;

    /// The key `literal` writes, where it writes one of this carrier's.
    fn of(literal: Literal<'_>) -> Option<Self>;

    /// The key as `literal`, its first row's, writes it, which a report names its case by.
    fn spelled(&self, literal: Literal<'_>) -> String;

    /// The key as the literal its arm is typed at.
    fn literal(&self) -> Term;

    /// The switch's keys over `keyed`.
    fn keys(keyed: Keyed<Self>) -> Keys;

    /// The value no row writes where no row writes a binder, `written` saying which keys are written: the one a report names as a value no arm matches.
    fn missing(context: &Context, scrutinee: &Scrutinee, written: impl Fn(&Self) -> bool) -> Seen;

    /// The scrutinee as the dispatch reads it.
    fn viewed(context: &Context, scrutinee: Scrutinee) -> Scrutinee;
}

impl DispatchKey for Natural {
    const CARRIER: IntrinsicHead = IntrinsicHead::Nat;

    fn of(literal: Literal<'_>) -> Option<Self> {
        match literal.key() {
            Key::Unsigned(value) => Some(value),
            Key::Signed(_) => None,
        }
    }

    fn spelled(&self, literal: Literal<'_>) -> String {
        match literal {
            Literal {
                written: LoweredNumLit::Character(character),
                peeled: 0,
            } => format!("{character:?}"),
            _ => self.to_string(),
        }
    }

    fn literal(&self) -> Term {
        Term::intrinsic(Intrinsic::Nat(Nat::new(self.clone())))
    }

    fn keys(keyed: Keyed<Self>) -> Keys {
        Keys::Nat(keyed)
    }

    // No set of literals covers every natural: the least one no row writes is a value no arm matches; and a character no row writes is any of them.
    fn missing(context: &Context, scrutinee: &Scrutinee, written: impl Fn(&Self) -> bool) -> Seen {
        match scrutinee.is_char(context) {
            true => Seen::Any,
            false => {
                let least = (0u32..)
                    .map(Natural::from)
                    .find(|literal| !written(literal))
                    .expect("a match writes finitely many literals");

                Seen::Leaf(least.to_string())
            }
        }
    }

    fn viewed(context: &Context, scrutinee: Scrutinee) -> Scrutinee {
        dispatched(context, scrutinee)
    }
}

impl DispatchKey for u8 {
    const CARRIER: IntrinsicHead = IntrinsicHead::Byte;

    fn of(literal: Literal<'_>) -> Option<Self> {
        match literal.key() {
            Key::Unsigned(value) => u8::try_from(&value).ok(),
            Key::Signed(_) => None,
        }
    }

    fn spelled(&self, literal: Literal<'_>) -> String {
        Natural::from(u32::from(*self)).spelled(literal)
    }

    fn literal(&self) -> Term {
        Term::intrinsic(Intrinsic::Byte(*self))
    }

    fn keys(keyed: Keyed<Self>) -> Keys {
        Keys::Byte(keyed)
    }

    // A byte's other values are taken at a binder, written `_` where every byte has an arm.
    fn missing(_: &Context, _: &Scrutinee, written: impl Fn(&Self) -> bool) -> Seen {
        (0..=u8::MAX)
            .find(|byte| !written(byte))
            .map_or(Seen::Any, |least| Seen::Leaf(least.to_string()))
    }

    fn viewed(_: &Context, scrutinee: Scrutinee) -> Scrutinee {
        scrutinee
    }
}

impl DispatchKey for Integer {
    const CARRIER: IntrinsicHead = IntrinsicHead::Int;

    fn of(literal: Literal<'_>) -> Option<Self> {
        match literal.key() {
            Key::Signed(integer) => Some(integer.clone()),
            Key::Unsigned(_) => None,
        }
    }

    fn spelled(&self, _: Literal<'_>) -> String {
        format!("{self:+}")
    }

    fn literal(&self) -> Term {
        Term::intrinsic(Intrinsic::Int(self.clone()))
    }

    fn keys(keyed: Keyed<Self>) -> Keys {
        Keys::Int(keyed)
    }

    // The key of least magnitude no row writes, the nonnegative first.
    fn missing(_: &Context, _: &Scrutinee, written: impl Fn(&Self) -> bool) -> Seen {
        let least = (0u32..)
            .flat_map(|magnitude| [Integer::from(magnitude), -Integer::from(magnitude)])
            .find(|key| !written(key))
            .expect("a match writes finitely many keys");

        Seen::Leaf(format!("{least:+}"))
    }

    fn viewed(_: &Context, scrutinee: Scrutinee) -> Scrutinee {
        scrutinee
    }
}

/// `key` as `literal`, its first row's, writes it: a character as one, whatever carrier it is a key of, and a numeral as the literal the key is there. One a split around it peeled is the literal whole, which its row wrote of the value the split took apart.
fn as_written(key: &impl DispatchKey, literal: Literal<'_>) -> Lowered {
    match literal {
        Literal {
            written: LoweredNumLit::Character(character),
            ..
        } => Lowered::num_lit_char(*character),
        Literal { peeled: 0, .. } => embed(&key.literal()),
        Literal {
            written: LoweredNumLit::Number(numeral),
            ..
        } => Lowered::num_lit(numeral.clone()),
    }
}

/// Whether the cells a row writes for a case's parts are what a split left of a literal, which states no case of the row's ([`Shape::is_peeled_literal`]).
fn states_no_case(cells: &[Cell<'_>]) -> bool {
    cells
        .iter()
        .flatten()
        .any(|(shape, _)| shape.is_peeled_literal())
}

/// The pattern a part a case always holds is read as at a column of its own, a predecessor or an open run's rest: a binder, or `_`.
fn slot_pattern(slot: LoweredSlot) -> &'static LoweredPattern {
    const BINDER: &LoweredPattern = &LoweredPattern::Binder;
    const WILDCARD: &LoweredPattern = &LoweredPattern::WILDCARD;

    match slot {
        LoweredSlot::Binder => BINDER,
        LoweredSlot::Wildcard => WILDCARD,
    }
}

/// `rows` each read as `narrow` reads what it writes, where it reads every row's; and otherwise `rows` as they were, `widen` restoring what was read before the first it does not read. One pass decides which a column's rows are, so no reader asks again.
fn narrowed<'m, A, B>(
    rows: Vec<Typed<'m, A>>,
    narrow: impl Fn(A) -> Result<B, A>,
    widen: impl Fn(B) -> A,
) -> Result<Vec<Typed<'m, B>>, Vec<Typed<'m, A>>> {
    let mut narrowed = Vec::with_capacity(rows.len());
    let mut rows = rows.into_iter();
    while let Some((written, line)) = rows.next() {
        let written = match written {
            None => None,
            Some((written, place)) => match narrow(written) {
                Ok(read) => Some((read, place)),
                Err(written) => {
                    let read = narrowed.into_iter().map(|(read, line): Typed<'m, B>| {
                        (read.map(|(read, place)| (widen(read), place)), line)
                    });

                    return Err(read
                        .chain([(Some((written, place)), line)])
                        .chain(rows)
                        .collect());
                }
            },
        };
        narrowed.push((written, line));
    }

    Ok(narrowed)
}

/// One column: the term it is, what that term is elaborated to and typed at where its parent's elaboration gave them, and the place of the value it holds in the pattern the match's scrutinee is being read as ([`Compiler::seen`]).
#[derive(Clone)]
struct Column {
    term: Lowered,
    /// The term elaborated beside its type as written, read off the elaboration of the column it was taken out of ([`Compiler::fields`]) and carried no further than the case it is read in ([`Compiler::case`]): `None` where the term is inferred where it is read.
    typed: Option<(Term, Term)>,
    seen: usize,
}

/// One row while its columns are compiled.
#[derive(Clone)]
struct Line<'m> {
    /// Which of the matrix's rows it is.
    row: usize,
    /// What it writes at each column left.
    cells: Vec<Cell<'m>>,
    /// What each of the binders the row's pattern writes stands for, once its pattern is read. Its bind guards' binders are bound where those guards run.
    taken: Vec<Option<Lowered>>,
    /// Whether the row's guards are still to run, where it is the candidate a leaf takes.
    guarded: bool,
    /// The binders bound ahead of the body, each to what it stands for, in the order they were read: the first is outermost.
    lets: Vec<((Free, WrittenPlace), Lowered)>,
    /// The binders of the cases the row states, in the order it states them: what the binders of its own walk are replaced by where a leaf holds its instance.
    cases: Vec<Free>,
}

/// What is known, at the place the compiler stands, of one part of the value the match's scrutinee holds: the pattern a value reaching that place matches, part by part.
#[derive(Clone)]
enum Seen {
    /// Nothing: no case of it was read.
    Any,
    /// A carrier's case, as a pattern writes it.
    Leaf(String),
    /// A natural's successor, over the place of its predecessor.
    Successor(usize),
    /// A constructor over its plain payloads.
    Variant(String, Vec<usize>),
    /// A tuple, or a struct under its head, over its fields, each behind what it is written behind: its mark and its label, or nothing.
    Fields(Option<String>, Vec<(String, usize)>),
    /// An empty sequence.
    Empty(Sequence),
    /// A nonempty sequence over its first element and what follows it.
    Cons(Sequence, usize, usize),
}

/// The outermost dispatch, resolved once: the type the match stands at, and for each row that writes a case of it, that case as the tree read it beside the split it read it by, which the row's own walk enters its first case by, so the row and the tree are typed against one result.
struct Outermost<'m> {
    stands: Term,
    entries: Vec<Option<Entered<'m>>>,
}

/// A case of a split beside the split it is a case of: what a row's own walk enters, made by the tree's dispatch where the row's case is the outermost dispatch's, and by the walk's own split otherwise ([`Compiler::own`]).
#[derive(Clone)]
enum Entered<'m> {
    Nominal(Rc<NominalSplit>, Variant<'m>),
    Bool(Rc<BoolSplit>, bool),
    /// A dispatch on keys, at the key's literal.
    Switch(Rc<SwitchSplit>, Term),
    Nat(Rc<NatSplit>, NatCase<'m>),
    Sequence(Rc<SequenceSplit>, SequenceCase<'m>),
}

/// A case of a natural's case split: `0`, or a successor, over what is left past it at its predecessor.
#[derive(Clone, Copy)]
enum NatCase<'m> {
    Zero,
    Successor(Shape<'m>),
}

/// A case of a run's split: the empty run, or an element ahead of what follows it.
#[derive(Clone, Copy)]
enum SequenceCase<'m> {
    Empty,
    Cons(&'m LoweredPattern, Shape<'m>),
}

/// Where the compiler stands: where no dispatch of the matrix stands above, the match's own place or a guard's case at a leaf there, read at its mode; or beneath a case of the outermost dispatch, at the type the case is typed at.
#[derive(Clone)]
enum At<'m> {
    Top(Mode),
    Case {
        expected: Expectation,
        outermost: Rc<Outermost<'m>>,
    },
}

impl At<'_> {
    /// How what the rows come to is read here: as the match is, or a guard's case at a leaf, where no dispatch stands above, and against the type of its case beneath one.
    fn mode(&self) -> Mode {
        match self {
            At::Top(mode) => mode.clone(),
            At::Case { expected, .. } => Mode::Check(expected.clone()),
        }
    }
}

/// A row elaborated by its own walk: the binders of the cases it states, in the order it states them, with the binder of what its guards' failures take after them where it has guards, and its body under them.
struct Walked {
    binders: Vec<Free>,
    body: Term,
    /// The split the walk made on the row's condition, where a condition is its one guard, beside the row's body where it holds: what each leaf the row reaches reads the condition's failure under, and what it takes where the condition holds there already.
    split: Option<(BoolSplit, Term)>,
}

impl Walked {
    /// The walk's body where a leaf stands: `cases`, the leaf's binders, in the places of the walk's, and `failure`, what the row's guards' failures take at this leaf where it has guards, in the place of the walk's binder for it.
    fn at(&self, cases: &[Free], failure: Option<Term>) -> Term {
        let stands = cases
            .iter()
            .map(Term::free_var)
            .chain(failure)
            .collect::<Vec<_>>();
        assert_eq!(
            self.binders.len(),
            stands.len(),
            "a leaf names each binder its row's walk binds"
        );
        // Closed over the walk's binders and opened at the leaf's, which reaches the spine of a hole the walk leaves, where a substitution does not: a pair at a type nothing has settled yet waits as such a hole, and its solution is read through what its spine holds at each leaf.
        let names = self.binders.iter().collect::<Vec<_>>();
        let stands = stands.iter().collect::<Vec<_>>();

        Scope::close(Many(names.len()), &names, self.body.clone()).open(&stands)
    }

    /// The split on the row's one condition where a leaf stands on `cases`, its binders, and is typed at `expected`, its failure left to no row where `uncovered`.
    fn split_at(
        &self,
        context: &mut Context,
        cases: &[Free],
        expected: Term,
        uncovered: bool,
    ) -> Result<BoolSplit, Error> {
        let (split, _) = self.condition();
        let stands = cases.iter().map(Term::free_var).collect::<Vec<_>>();

        split.opened(
            context,
            &self.binders[..cases.len()],
            &stands,
            expected,
            uncovered,
        )
    }

    /// The row's body where a leaf stands on `cases`, its binders, and the row's one condition holds already.
    fn passed(&self, cases: &[Free]) -> Term {
        let (_, passed) = self.condition();
        let names = self.binders[..cases.len()].iter().collect::<Vec<_>>();
        let stands = cases.iter().map(Term::free_var).collect::<Vec<_>>();
        let stands = stands.iter().collect::<Vec<_>>();

        Scope::close(Many(names.len()), &names, passed.clone()).open(&stands)
    }

    /// The split on the row's one condition, beside the row's body where it holds.
    fn condition(&self) -> &(BoolSplit, Term) {
        self.split
            .as_ref()
            .expect("a row whose one guard is a condition is split on it as it is walked")
    }
}

/// The pattern of the row that cannot fail, read as what it is: names, `_`, and fields of them, which take nothing apart.
enum Unfailing<'m> {
    Binder,
    Wildcard,
    Fields(Fields<'m>, Vec<Unfailing<'m>>),
}

impl<'m> Unfailing<'m> {
    /// `pattern` as a pattern that takes nothing apart, or nothing where it takes something apart.
    fn of(pattern: &'m LoweredPattern) -> Option<Self> {
        recurse(|| match Shape::of(pattern) {
            Shape::Binder => Some(Unfailing::Binder),
            Shape::Wildcard(_) => Some(Unfailing::Wildcard),
            Shape::Apart(Apart::Fields(fields)) => {
                let parts = fields
                    .patterns()
                    .into_iter()
                    .map(Unfailing::of)
                    .collect::<Option<Vec<_>>>()?;

                Some(Unfailing::Fields(fields, parts))
            }
            Shape::Apart(Apart::Case(_)) => None,
        })
    }
}

/// Its parts are freed inside [`recurse`]: it nests as deep as the pattern it was read from.
impl Drop for Unfailing<'_> {
    fn drop(&mut self) {
        if let Unfailing::Fields(_, parts) = self
            && !parts.is_empty()
        {
            let parts = mem::take(parts);
            recurse(|| drop(parts));
        }
    }
}

struct Compiler<'m> {
    matrix: &'m Matrix,
    /// Every arm's rows, arm after arm, each an alternative of its arm in the order the arm writes them: a row is one of these by its place here.
    rows: Vec<&'m Row>,
    /// Which arm each row is an alternative of.
    arm_of: Vec<usize>,
    /// The match as it is written, which a report of one of its dispatches is placed at.
    term: &'m Lowered,
    /// Each row's binders, as its body's telescope labels them: the name each is written with, and where the lowering wrote it among its declaration's binders, or `None` for a body built without labels.
    labels: Vec<Vec<Option<Label<WrittenPlace>>>>,
    /// How the match is read where it stands, which a row's own walk reads its outermost case under.
    mode: Mode,
    /// The frames that stand where the match is entered, which a row's own walk stands on.
    held: HeldFrames,
    /// The row that cannot fail, where the matrix ends in one.
    fallthrough: Option<Fallthrough<'m>>,
    /// The rows a binder of their own put under a case another row wrote.
    strays: Vec<bool>,
    /// Each such row as its own walk elaborated it, once a leaf takes it.
    walks: Vec<Option<Rc<Walked>>>,
    /// The rows some leaf takes.
    taken: Vec<bool>,
    /// For a row that reached a leaf another row took, that row: the arm written before it that covers it there.
    covers: Vec<Option<usize>>,
    /// The value the scrutinee holds at the place the compiler stands, as a pattern: the first is the scrutinee's, and a part read apart names the places of its parts.
    seen: Vec<Seen>,
    /// The places that hold a `Str` its bytes were read apart at, which a value prints as the string they spell, or `_` where they spell none yet.
    texts: BTreeSet<usize>,
    /// The registry the match is elaborated under, which a row's pattern is printed under where a report names it ([`Compiler::written`]).
    syntax: SyntaxRegistry,
    /// The dispatches the compiler stands beneath, outermost first.
    dispatches: Vec<Dispatch>,
    /// Whether the case asked after is one to name beside a case found missing, of which only what the first asking of its guards finds is said ([`Compiler::unreached`]).
    naming_beside: bool,
    /// Whether what refused the match is the shape a pattern of it is written in ([`Compiler::misshapen`]).
    misshapen: cell::Cell<bool>,
    /// Where the match began to be read, by what had been born: what its head and its pattern settled of a type written outside it is asked where its one row's body begins.
    births: BirthMark,
    /// Whether the one case the match's one row states is an equation of a term with itself ([`NominalSplit::equates_a_term_with_itself`]), which its body reads nothing of whatever it asks.
    idle: bool,
}

/// How many cases of a dispatch are asked after beside the first that no arm matches, to be named with it where none matches them either: a family may declare any number, each is asked of the facts in scope, and a reader is served by a few and the count, three in all as a goal's report offers three fits.
const CASES_BESIDE: usize = 2;

/// A dispatch while its arms are read.
struct Dispatch {
    /// The frames that stand where it is entered.
    held: HeldFrames,
    /// What the arms around it assume there, once a leaf beneath it has asked.
    around: Option<Rc<Around>>,
    /// Each guard around it that closes a leaf no arm reaches, under a name bound around it: the name, the equation of the guard with the case its arm assumed, and its proof ([`Compiler::overturned`]).
    named: Vec<(Free, Term, Term)>,
}

/// What the arms around a dispatch assume where it is entered, which each leaf beneath it that no arm reaches asks of ([`Compiler::overturned`]).
struct Around {
    /// Each guard in force, innermost first, once for each way its spellings are written.
    guards: Vec<Guard>,
    /// What the arms refine, each term beside its value.
    refined: HashSet<(Term, Term)>,
}

/// A guard an arm around a dispatch assumed.
struct Guard {
    /// The guard as its arm wrote it, and the case it assumed.
    written: (Term, Term),
    /// The equation it is recorded as, by the depth of its frame and its number there: one written with a concept's operator is recorded under two spellings of one equation, as it is written and resolved through the witness.
    equation: (usize, usize),
    /// The locals it names by value where the dispatch is entered.
    names: HashSet<Free>,
}

impl Around {
    /// What stands on the frames of `held`.
    fn of(context: &mut Context, held: &HeldFrames) -> Self {
        context.standing_alone_on(held, |context| {
            let mut met = HashSet::new();
            let written = context
                .visible_scrutinee_entries()
                .map(|(name, entry)| ((name.depth(), name.equation()), entry.written.clone()))
                .filter(|(_, written)| met.insert(written.clone()))
                .collect::<Vec<_>>();
            let guards = written
                .into_iter()
                .map(|(equation, written)| Guard {
                    equation,
                    names: named_in(&context.certifier_spelling(&written.0)),
                    written,
                })
                .collect();

            Self {
                guards,
                refined: context.in_force_refinements().into_iter().collect(),
            }
        })
    }
}

impl Guard {
    /// What is asked of the guard at the leaf where the context stands: the guard as the certifier spells it there, and the case its arm assumed. The same from every dispatch around the leaf, where the place its equation holds is not: an arm that solves a variable restates every equation in force in a frame of its own.
    fn question(&self, context: &Context) -> (Term, Term) {
        let (written, asked) = &self.written;

        (context.certifier_spelling(written), asked.clone())
    }

    /// Whether one of `moved`, each the locals of a term an arm since has refined, may have moved what the guard comes to: where the guard names one of them, or a term it names is refined to a value that does, through any number of `refined`, each the locals of a term and of its value. Reduction brings in a local by no other way.
    fn may_have_moved(
        &self,
        moved: &[HashSet<Free>],
        refined: &[(HashSet<Free>, HashSet<Free>)],
    ) -> bool {
        let mut names = self.names.clone();
        loop {
            if moved.iter().any(|term| !term.is_disjoint(&names)) {
                return true;
            }
            let known = names.len();
            for (term, value) in refined {
                if !term.is_disjoint(&names) {
                    names.extend(value);
                }
            }
            if names.len() == known {
                return false;
            }
        }
    }
}

/// What a guard says of a leaf no arm reaches ([`Compiler::closed_by`]).
enum Closing {
    /// Nothing: it comes to no other case than its arm assumed.
    Stands,
    /// It comes to another case, and its equation is not proved where it was asked, or closes nothing.
    Unproved,
    /// It comes to another case, and its equation was too long to prove where it was asked: the budget's refusal.
    Unaffordable(ReduceError),
    /// It rules the leaf out: the arm that closes it, and the type it is at.
    Closed(Term, Term),
}

/// What the guards around a leaf no arm reaches say of it, all of them asked.
enum Overturned {
    /// One rules it out: the arm that closes it, and the type it is at.
    Closed(Term, Term),
    /// None that was computed does, beside those that were not.
    Open(Option<Uncomputed>),
}

/// The locals `term` names.
fn named_in(term: &Term) -> HashSet<Free> {
    term.mentions().locals().copied().collect()
}

/// The row that cannot fail, while the rows before it are read.
struct Fallthrough<'m> {
    /// Which row it is.
    row: usize,
    /// Its pattern, read as what it is.
    pattern: Unfailing<'m>,
    /// What stands at each leaf that takes it until it is read.
    stand_in: Free,
    /// How many leaves take it.
    reached: usize,
}

impl<'m> Compiler<'m> {
    /// The compiler of `matrix`, which `term` holds, standing where the match is entered, no row of it read.
    fn over(
        context: &mut Context,
        matrix: &'m Matrix,
        term: &'m Lowered,
        mode: Mode,
        births: BirthMark,
    ) -> Self {
        let written = matrix.rows().collect::<Vec<_>>();
        let rows = written.len();
        Self {
            matrix,
            term,
            labels: written.iter().copied().map(labels).collect(),
            arm_of: matrix
                .arms
                .iter()
                .enumerate()
                .flat_map(|(arm, written)| std::iter::repeat_n(arm, written.alternatives.len()))
                .collect(),
            rows: written,
            mode,
            held: context.hold_frames(),
            fallthrough: None,
            strays: vec![false; rows],
            walks: vec![None; rows],
            taken: vec![false; rows],
            covers: vec![None; rows],
            seen: vec![Seen::Any],
            texts: BTreeSet::new(),
            syntax: context.syntax(),
            dispatches: Vec::new(),
            naming_beside: false,
            misshapen: cell::Cell::new(false),
            idle: false,
            births,
        }
    }

    /// The whole matrix: its rows over its scrutinee, every one of them reached.
    fn whole(&mut self, context: &mut Context, mode: Mode) -> Result<(Term, Term), Error> {
        let matrix = self.matrix;
        let rows = self.rows.len();

        // A final row that takes nothing apart and has no guard states no case. A lone one is a binding, read where its one leaf stands, and so is one after rows none of which takes the scrutinee apart: there is one leaf, and the row is read there, after the guards of the rows before it.
        if rows > 1
            && let Some(&last) = self.rows.last()
            && last.guards().is_empty()
            && let Some(pattern) = Unfailing::of(last.pattern())
            && (0..rows).any(|row| refutations(self.row(row).pattern()) > 0)
        {
            self.fallthrough = Some(Fallthrough {
                row: rows - 1,
                pattern,
                stand_in: context.fresh(None),
                reached: 0,
            });
        }

        let head = Column {
            term: matrix.head.clone(),
            typed: None,
            seen: 0,
        };
        let at = At::Top(mode);
        let compiled = match rows {
            // With no row the match is a vacuous elimination, which has no column to read a dispatch off and is the nominal one.
            0 => self.dispatched(context, |compiler, context| {
                compiler.variants(context, vec![head], Vec::new(), at)
            })?,
            _ => {
                let lines = (0..rows).map(|row| self.line(row)).collect();

                self.columns(context, vec![head], lines, at)?
            }
        };

        // An arm is reached by some value: one written after an arm it is a case of is not, and neither is a final `_` after arms that cover every case. What a bind guard's pattern leaves is reached too, or the pattern cannot fail: the tree is asked, which reads the cases off the value's type, and never the pattern's spelling.
        match (0..rows).find(|row| !self.taken[*row]) {
            Some(row) => {
                let unreached = match self.row(row).is_left_by_a_guard() {
                    // The guard's pattern is the match's first row, and its one other.
                    true => Error::BindCannotFail {
                        pattern: self.written(context, 0),
                    },
                    false => Error::MatrixDuplicateRow {
                        covered: self.covers[row].map(|by| self.written(context, by)),
                    },
                };

                Err(unreached.at_opt(self.row(row).at().0))
            }
            None => Ok(compiled),
        }
    }

    /// `error`, which refuses the shape a pattern is written in at its column: a structure's head, a tuple's arity, two shapes in one column, or a literal over a type no literal takes apart.
    ///
    /// **It is so whichever case the arm reading the pattern states**, and a row written after an arm joins that arm's case, so a guard that rules out an arm the match entered on its way to the pattern says nothing of it. An arm around the match does: every pattern of it stands in that one. So the refusal leaves the match without the first ([`Error::outside_ruled_out_arms`]) and is told of the second as any other is.
    fn misshapen(&self, error: Error) -> Error {
        self.misshapen.set(true);

        error
    }

    /// The row at `row`, among every arm's rows.
    fn row(&self, row: usize) -> &'m Row {
        self.rows[row]
    }

    /// What `read` answers of the body of the row at `row`: where the row is one of several alternatives of its arm, in a frame that says so, and an error of it naming the alternative.
    fn typed_for<T>(
        &mut self,
        context: &mut Context,
        row: usize,
        read: impl FnOnce(&mut Self, &mut Context) -> Result<T, Error>,
    ) -> Result<T, Error> {
        if self.matrix.arms[self.arm_of[row]].alternatives.len() <= 1 {
            return read(self, context);
        }
        let (entered, at) = (self.held.clone(), self.row(row).at());

        context
            .with_frame(|context| {
                context.open_one_of_several(&entered, at);

                read(self, context)
            })
            .map_err(|error| error.in_alternative(self.written(context, row)))
    }

    /// The row at `row` with nothing of it read: its whole pattern over the scrutinee.
    fn line(&self, row: usize) -> Line<'m> {
        Line {
            row,
            cells: vec![Some((Shape::of(self.row(row).pattern()), 0))],
            taken: vec![None; self.row(row).pattern().binders()],
            guarded: !self.row(row).guards().is_empty(),
            lets: Vec::new(),
            cases: Vec::new(),
        }
    }

    /// One step: the leftmost column is retired where no row takes it apart, flattened where the rows that do write a tuple or a struct, and otherwise split by the case they write. Which of these a column is, is read once off what its first row that takes it apart writes, and every row is handed to the reader beside what it writes there as that reader takes it ([`Compiler::typed`]). `at` says where the compiler stands: where no dispatch stands above the column, its dispatch is the outermost, where the row that cannot fail is read, and what the rows come to is read as the match is at its scrutinee; beneath one, against the type of its case.
    fn columns(
        &mut self,
        context: &mut Context,
        mut columns: Vec<Column>,
        mut lines: Vec<Line<'m>>,
        at: At<'m>,
    ) -> Result<(Term, Term), Error> {
        if columns.is_empty() {
            return self.leaf(context, lines, at);
        }
        // A `_` the lowering placed binds the column it stands at, which binds nothing for it: what a lint asks the class of.
        for line in &lines {
            if let Some((Shape::Wildcard(WrittenPlace(Some(place))), _)) = line.cells[0] {
                let carried = columns[0].typed.as_ref().map(|(_, type_)| type_);
                context.open_column_site(place, &columns[0].term, carried);
            }
        }

        let first = lines.iter().find_map(|line| match line.cells[0] {
            Some((Shape::Apart(apart), _)) => Some(apart),
            _ => None,
        });
        let Some(first) = first else {
            let column = columns.remove(0);
            let mut named = false;
            for line in &mut lines {
                if let Some((Shape::Binder, place)) = line.cells.remove(0) {
                    self.named(context, line, place, column.term.clone());
                    named = true;
                }
            }
            // The scrutinee is read nowhere but at its column, so one no row names is bound under no name ahead of the first row, which every value reaches: what a match is written over is checked whatever its arms write. A match that writes no scrutinee stands over `()`, which has nothing to check.
            let unwritten = || column.term == Lowered::tuple(Vec::<Lowered>::new());
            if column.seen == 0 && !named && !unwritten() {
                lines[0]
                    .lets
                    .push((context.fresh_written(None), column.term));
            }

            return recurse(|| self.columns(context, columns, lines, at));
        };

        self.dispatched(context, |compiler, context| match first {
            Apart::Fields(fields) => {
                let rows =
                    compiler.typed(context, &columns[0], lines, first, |apart| match apart {
                        Apart::Fields(other) if fields.agrees(other) => Some(other),
                        _ => None,
                    })?;

                compiler.fields(context, columns, fields, rows, at)
            }
            Apart::Case(Case::Variant(_)) => {
                let rows =
                    compiler.typed(context, &columns[0], lines, first, |apart| match apart {
                        Apart::Case(Case::Variant(variant)) => Some(variant),
                        _ => None,
                    })?;

                compiler.variants(context, columns, rows, at)
            }
            // A numeral is realized at its column's type, so `0` and `1` share a `Bool`'s column with its truth values.
            Apart::Case(Case::Truth(_)) => {
                let rows =
                    compiler.typed(context, &columns[0], lines, first, |apart| match apart {
                        Apart::Case(Case::Truth(value)) => Some(Scalar::Truth(value)),
                        Apart::Case(Case::Number(number @ Number::Literal(_))) => {
                            Some(Scalar::Number(number))
                        }
                        _ => None,
                    })?;

                compiler.booleans(context, columns, rows, at)
            }
            // A character is a dispatch case spelled by its scalar value, so it shares a column with the numerals, and so does a truth value, which makes the column a `Bool`'s ([`Compiler::numbers`]).
            Apart::Case(Case::Number(_)) => {
                let rows =
                    compiler.typed(context, &columns[0], lines, first, |apart| match apart {
                        Apart::Case(Case::Truth(value)) => Some(Scalar::Truth(value)),
                        Apart::Case(Case::Number(number)) => Some(Scalar::Number(number)),
                        _ => None,
                    })?;

                compiler.numbers(context, columns, rows, at)
            }
            Apart::Case(Case::Run(run)) => {
                let sequence = run.sequence();
                let rows =
                    compiler.typed(context, &columns[0], lines, first, |apart| match apart {
                        Apart::Case(Case::Run(other)) if other.sequence() == sequence => {
                            Some(other)
                        }
                        _ => None,
                    })?;

                compiler.sequence(context, sequence, columns, rows, at)
            }
        })
    }

    /// The match `read` answers for one dispatch, under a name for each guard around it that a leaf beneath is closed by.
    fn dispatched(
        &mut self,
        context: &mut Context,
        read: impl FnOnce(&mut Self, &mut Context) -> Result<(Term, Term), Error>,
    ) -> Result<(Term, Term), Error> {
        self.dispatches.push(Dispatch {
            held: context.hold_frames(),
            around: None,
            named: Vec::new(),
        });
        let answered = read(self, context);
        let Dispatch { named, .. } = self
            .dispatches
            .pop()
            .expect("a dispatch stands until its arms are read");

        answered.map(|(rebuilt, type_)| (Term::let_block(named, rebuilt), type_))
    }

    /// The rows of `column`, which is about to be read apart, each beside what it writes there as `kind` reads it, and its cell taken off: nothing where it writes a name, `_` or nothing, a name being bound to the column, its row put under whichever case of the column the compiler puts it, none of which it states, and which of those make it a stray is the column's to say once it knows its cases ([`Compiler::strayed`]). A row that takes the column apart otherwise than `kind` reads is refused beside `first`, the first row's, before any name is bound.
    fn typed<T>(
        &self,
        context: &mut Context,
        column: &Column,
        lines: Vec<Line<'m>>,
        first: Apart<'m>,
        kind: impl Fn(Apart<'m>) -> Option<T>,
    ) -> Result<Vec<Typed<'m, T>>, Error> {
        let read = lines
            .iter()
            .map(|line| match line.cells[0] {
                Some((Shape::Apart(apart), place)) => {
                    kind(apart).map(|read| Some((read, place))).ok_or_else(|| {
                        let shapes = Some((first.said(), apart.said()));

                        self.misshapen(Error::matrix_inconsistent_shape(shapes))
                    })
                }
                _ => Ok(None),
            })
            .collect::<Result<Vec<_>, _>>()?;

        Ok(read
            .into_iter()
            .zip(lines)
            .map(|(read, mut line)| {
                if let Some((Shape::Binder, place)) = line.cells.remove(0) {
                    self.named(context, &mut line, place, column.term.clone());
                }

                (read, line)
            })
            .collect())
    }

    /// The arm of one case: its rows over the columns left, read at `at`, beneath the case, and where no row reaches the case, the leaf no arm reaches ([`Compiler::unreached`]). Guarded by [`recurse`]: a row is read a pattern at a time, so the depth is that of the patterns a reader wrote.
    fn case(
        &mut self,
        context: &mut Context,
        columns: Vec<Column>,
        lines: Vec<Line<'m>>,
        at: At<'m>,
    ) -> Result<Term, Error> {
        if lines.is_empty() {
            let mode = at.mode();

            return self
                .unreached(context, mode, |value, uncomputed| Unreached::Uncovered {
                    value,
                    indices: Vec::new(),
                    uncomputed,
                })
                .map(|(arm, _)| arm);
        }
        // A case may assume a local again at the type its solutions refine (`retype_locals`), where a type carried in from outside it keeps the outside's spelling, which a report, a lint's site and a metavariable born in the arm would read: each column is inferred again inside, where it is first read.
        let columns = columns
            .into_iter()
            .map(|column| Column {
                typed: None,
                ..column
            })
            .collect();
        recurse(|| self.columns(context, columns, lines, at)).map(|(arm, _)| arm)
    }

    /// Beneath the case of a dispatch under `outermost` that is typed at `expected`.
    fn beneath(&self, outermost: &Rc<Outermost<'m>>, expected: Term) -> At<'m> {
        At::Case {
            expected: self.mode.at(expected),
            outermost: Rc::clone(outermost),
        }
    }

    /// Beneath the case of a guard's split at a leaf standing at `at`, typed at `expected`: where no dispatch stands above, none stands above the guard's case either.
    fn under(&self, at: &At<'m>, expected: Term) -> At<'m> {
        match at {
            At::Top(_) => At::Top(Mode::Check(self.mode.at(expected))),
            At::Case { outermost, .. } => self.beneath(outermost, expected),
        }
    }

    /// The outermost dispatch a split resolved at `at` stands beneath: at the top, the split itself, the match standing at `stands`, over the case each row writes there as `entries` makes them; beneath, the one above.
    fn outermost(
        &self,
        at: &At<'m>,
        stands: Term,
        entries: impl FnOnce() -> Vec<(usize, Entered<'m>)>,
    ) -> Rc<Outermost<'m>> {
        match at {
            At::Top(_) => {
                let mut all = vec![None; self.rows.len()];
                for (row, entered) in entries() {
                    all[row] = Some(entered);
                }

                Rc::new(Outermost {
                    stands,
                    entries: all,
                })
            }
            At::Case { outermost, .. } => Rc::clone(outermost),
        }
    }

    /// Where the row at `row` is typed by its own walk, at a leaf standing at `at`: the type of the case there and the outermost dispatch, where a binder of its own put it under a case another row wrote, which only a case of a dispatch does ([`Compiler::strayed`]).
    fn stray(&self, at: &At<'m>, row: usize) -> Option<(Expectation, Rc<Outermost<'m>>)> {
        match at {
            At::Case {
                expected,
                outermost,
            } if self.strays[row] => Some((expected.clone(), Rc::clone(outermost))),
            _ => None,
        }
    }

    /// How many of the `places` a column puts a joined row under each such row is still reached at: every place but the ones a row before it closes, a row closing the case its pattern takes whole (`closes`) where it has no guard and nothing else it writes can fail. A row a binder of its own puts under one case alone is that case's arm, typed under its facts as a row writing the case's pattern is; one put under several stands on none of them ([An arm is taken by its patterns, then its guards](../../../documentation/design/surface/an-arm-is-taken-by-its-patterns-then-its-guards.md)).
    fn reached<T, K: Ord>(
        &self,
        rows: &[Typed<'m, T>],
        closes: impl Fn(&T) -> Option<K>,
        places: usize,
    ) -> Vec<(usize, usize)> {
        let mut closed = BTreeSet::new();
        let mut reached = Vec::new();
        for (written, line) in rows {
            match written {
                Some((written, _)) => {
                    if self.is_unfailing(line)
                        && let Some(case) = closes(written)
                    {
                        closed.insert(case);
                    }
                }
                None => reached.push((line.row, places.saturating_sub(closed.len()))),
            }
        }

        reached
    }

    /// Whether `line` takes every value that meets what its row writes at the column being read: the row has no guard, and nothing it writes at the columns left can fail.
    fn is_unfailing(&self, line: &Line<'m>) -> bool {
        self.row(line.row).guards().is_empty()
            && line
                .cells
                .iter()
                .all(|cell| cell.is_none_or(|(shape, _)| shape.takes_nothing_apart()))
    }

    /// Whether a match on an equation may move its goal here, `rows` standing at `at`: a row typed by its own walk holds its body at the goals its own splits make, so each row a leaf beneath may take is typed at this split. At the outermost dispatch a row's own walk enters the split by the case the row writes; beneath it the walk reads none of the tree's, so the one row a leaf takes there has none to make. The rows a leaf may take are the ones up to the first that takes the one case whole.
    fn may_move_its_goal(&self, at: &At<'m>, rows: &[Typed<'m, Variant<'m>>]) -> bool {
        let whole = rows.iter().position(|(written, line)| {
            self.is_unfailing(line)
                && written.is_none_or(|(variant, _)| takes_its_case_whole(&variant))
        });
        let takers = match whole {
            Some(whole) => &rows[..=whole],
            None => rows,
        };

        match (at, takers) {
            (_, []) => false,
            (_, [(written, line)]) => written.is_some() && !self.strays[line.row],
            (At::Top(_), takers) => takers.iter().all(|(written, _)| written.is_some()),
            (At::Case { .. }, _) => false,
        }
    }

    /// Mark each joined row of [`Compiler::reached`]'s count a stray where it is reached at more than one place.
    fn strayed(&mut self, reached: &[(usize, usize)]) {
        for &(row, places) in reached {
            if places > 1 {
                self.strays[row] = true;
            }
        }
    }

    /// A leaf no row reaches, entered as an arm of its case is: the zero-arm match on the contradiction the facts in scope prove where it stands, the proof an omitted bound at `False` is given ([`crate::entail`]), read at `mode`. Where the facts prove none and no guard around it rules it out ([`Compiler::overturned`]), `case` is handed the value the leaf stands for, as a pattern with `_` wherever no case was read, beside the guards that were not computed, and says what the case's refusal is of.
    ///
    /// **A case waits as an omitted bound at `False` does.** A proof stands however a metavariable is solved, and a refusal does not: where the scope the search read still holds an unsolved one, the leaf is closed over a slot at `False` born here, parked as a bound's discharge is and searched again as each is solved, so the arm stands and elaboration goes on. A slot nothing fills is reported as the case's refusal ([`Unreached`]). Where no work may park, inside an oracle, the case declines as a bound does.
    ///
    /// **The facts and the guards are asked in turn, and again on more.** A guard may compute for as long as its program likes, and stands among the facts as well as around the leaf: each is read, and asked, on an allowance of its own, the first a guard may spend and then ten times as much at each asking, at last as much as the declaration's budget, until the leaf is closed or every guard is computed. So one that never ends keeps from closing the leaf neither a fact nor a guard that names none of its locals, and is computed no further than the asking that affords what does. Nor does it keep one over the same local from closing the leaf, which is proved with no other guard asked ([`equal_in_its_arm`]). That a guard was not computed is no answer, so a case is refused for it only at the limit its reader sets, and the refusal is then the budget's, which names each such guard ([`Uncomputed`]). A case to name beside one found missing is not worth more than the first asking.
    ///
    /// Only a match that leaves a case to no arm reaches one, so a match that misses no arm asks nothing of the facts. The arm is written into the match and checked as one a reader wrote is: the certifier's rule for an arm left out stays inversion's.
    fn unreached(
        &mut self,
        context: &mut Context,
        mode: Mode,
        case: impl FnOnce(String, Option<Uncomputed>) -> Unreached,
    ) -> Result<(Term, Term), Error> {
        let (bound, reduced) = empty(context)?;

        let mut allowance = context.first_allowance();
        // What proving the guards met, which no search of theirs says.
        let mut met = Noted::default();
        let (credited, entailed, spent) = loop {
            let credited = context.credited_mark();
            let entailed = entail_within(context, &bound, &reduced, allowance)?;
            let Entailed::Refused(refusal) = &entailed else {
                break (credited, entailed, None);
            };
            let around = context.set_noted(Noted::default());
            let overturned = self.overturned(context, &mode, allowance);
            met.add(context.set_noted(around));
            let spent = match overturned? {
                Overturned::Closed(arm, type_) => return Ok((arm, type_)),
                Overturned::Open(spent) => spent,
            };
            let open = spent.is_some() || refusal.may_be_read_on_more();
            match context.next_allowance(allowance) {
                Some(more) if open && !self.naming_beside => allowance = more,
                _ => break (credited, entail_again(context, &bound, entailed)?, spent),
            }
        };
        let mut refusal = match entailed {
            Entailed::Proved(proof) => {
                let at = self.term.extent();
                context.place_credited(credited, at.map(|at| ProofAsked { at, case: true }));
                let proof = asked_for(context, &bound, proof)?;
                return absurd(context, proof, reduced, mode, self.term);
            }
            Entailed::Refused(refusal) => refusal,
        };
        refusal.leave_noted(met);
        let case = case(self.value(0), spent);
        let frames = context.hold_frames();
        if context.any_unsolved(frames.terms()) {
            let at = case.at().or(self.term.extent());
            let (slot, hole) = context.fresh_case_slot(bound.clone(), at, case);
            context.note_refusal(slot, *refusal);
            let hole = asked_for(context, &bound, hole)?;
            context.park(
                ParkedWork::Discharge {
                    slot,
                    bound,
                    at: BoundAt::Case,
                },
                self.term.clone(),
            );
            return absurd(context, hole, reduced, mode, self.term);
        }

        // A case the facts may rule out by a lemma that was refused is that refusal's dependent.
        if refusal.denied() {
            return Err(Error::Poisoned);
        }

        // The facts a refusal names are terms of the case's own frame, its binders among them, so it records the scope its reader stands in here, which a report writes them in.
        Err(case.refused(*refusal).in_scope(context.reader_scope()))
    }

    /// The leaf where the context stands, no arm of the match reaching it, closed by a guard around it that comes to another case there: under `match 0 < n | true`, the case of a match on `n` that puts `0` for it. Where no guard does, those that were not computed.
    ///
    /// **The guard is proved where a dispatch is entered with it in force**, the innermost such one: that of the match, or one beneath, which a guard the match itself reads stands around, as `0 < n` does in `match (0 < n, n)`. A guard is an equation its arm assumed, and in a case that puts a value for the variables it names it computes, so nothing there says what the arm around assumed. Bound around the dispatch, `let h: Eq()(0 < n, true) = Eq/refl();`, it keeps what it states whatever the dispatch solves, and in the case it states `false = true`, which a match with no arm closes. A reader names a guard in the same way. It is stated with each local it names handed back by a function ([`overturned`]): a guard that names a type parameter names a local in every case, so its equation stands there too, and would answer for the guard as it is written. It is asked only of a leaf the facts leave open, so a match that is whole without it is written as it was.
    ///
    /// **A guard is asked where its answer may be new**: where something an arm since the dispatch refined reaches it ([`Guard::may_have_moved`]), and once, a guard that stands at the case its arm assumed, or that is too dear to compute, doing so from every dispatch it is read at, on one allowance. One that comes to another case and is not proved at a dispatch may be at one further out, where fewer guards are in force. One too long to prove is asked further out only where fewer are, since it is with them that it is compared: `k` guards around a leaf are asked `k * (k + 1) / 2` times at most on one allowance, however many dispatches stand between them.
    ///
    /// Each is asked on an `allowance` of its own, so one that never ends keeps no other from closing the leaf.
    fn overturned(
        &mut self,
        context: &mut Context,
        mode: &Mode,
        allowance: u64,
    ) -> Result<Overturned, Error> {
        if self.dispatches.is_empty() {
            return Ok(Overturned::Open(None));
        }
        let mut uncomputed = None::<Uncomputed>;
        let here = context.in_force_refinements();
        let refined = here
            .iter()
            .map(|(term, value)| (named_in(term), named_in(value)))
            .collect::<Vec<_>>();
        let mut answered = HashSet::new();
        // How many guards were in force where the equation of one was last too long to prove.
        let mut unafforded = HashMap::new();
        // The guards named, by every spelling of each.
        let mut told = HashSet::new();
        for place in (0..self.dispatches.len()).rev() {
            let held = self.dispatches[place].held.clone();
            let around = match &self.dispatches[place].around {
                Some(around) => Rc::clone(around),
                None => {
                    let around = Rc::new(Around::of(context, &held));
                    self.dispatches[place].around = Some(Rc::clone(&around));

                    around
                }
            };
            let moved = here
                .iter()
                .zip(&refined)
                .filter(|(refinement, _)| !around.refined.contains(*refinement))
                .map(|(_, (term, _))| term.clone())
                .collect::<Vec<_>>();
            for guard in &around.guards {
                if !guard.may_have_moved(&moved, &refined) {
                    continue;
                }
                let question = guard.question(context);
                let in_force = around.guards.len();
                if answered.contains(&question)
                    || unafforded
                        .get(&question)
                        .is_some_and(|among| in_force >= *among)
                {
                    continue;
                }
                let closed = context.aside(allowance, |context| {
                    self.closed_by(context, place, &held, guard, mode)
                });
                let refusal = match closed {
                    Ok(Closing::Closed(arm, type_)) => return Ok(Overturned::Closed(arm, type_)),
                    Ok(Closing::Unproved) => continue,
                    Ok(Closing::Stands) => {
                        answered.insert(question);
                        continue;
                    }
                    Ok(Closing::Unaffordable(refusal)) => {
                        unafforded.insert(question, in_force);
                        refusal
                    }
                    Err(error) => {
                        let Some(refusal) = error.refusal().cloned() else {
                            return Err(error);
                        };
                        answered.insert(question);
                        refusal
                    }
                };
                // The spellings of one equation are one guard, named by the first that ran out, wherever another of them is asked or the same one again.
                let spellings = around
                    .guards
                    .iter()
                    .filter(|other| other.equation == guard.equation)
                    .map(|other| other.question(context))
                    .collect::<Vec<_>>();
                if !spellings.iter().any(|spelling| told.contains(spelling)) {
                    uncomputed
                        .get_or_insert_with(|| Uncomputed {
                            guards: Vec::new(),
                            refusal: Box::new(refusal),
                        })
                        .guards
                        .push(guard.written.0.clone().into());
                }
                told.extend(spellings);
            }
        }

        Ok(Overturned::Open(uncomputed))
    }

    /// What `guard`, in force where the dispatch at `place` was entered on the frames of `held`, says of the leaf where the context stands.
    fn closed_by(
        &mut self,
        context: &mut Context,
        place: usize,
        held: &HeldFrames,
        guard: &Guard,
        mode: &Mode,
    ) -> Result<Closing, Error> {
        let (written, asked) = &guard.written;
        let Some(Some((handed, _))) = overturned(context, held, written, asked).probed()? else {
            return Ok(Closing::Stands);
        };
        let equation = context.standing_alone_on(held, |context| {
            equal_in_its_arm(context, written, &handed, asked)
        });
        let (stated, proof) = match equation {
            Ok(Some(equation)) => equation,
            Ok(None) => return Ok(Closing::Unproved),
            Err(error) => {
                return match error.refusal().cloned() {
                    Some(refusal) => Ok(Closing::Unaffordable(refusal)),
                    None => Err(error),
                };
            }
        };
        // A guard already named there closes this case as well.
        let bound = self.dispatches[place]
            .named
            .iter()
            .find_map(|(name, held, _)| (*held == stated).then_some(*name));
        let name = bound.unwrap_or_else(|| context.fresh(None));
        let closed = context.with_frame(|context| {
            context.assume(&name, &stated);
            let reduced = reduce_with(context, &stated)?;

            absurd(
                context,
                Term::free_var(&name),
                reduced,
                mode.clone(),
                self.term,
            )
        });
        let Some((arm, type_)) = closed.probed()? else {
            return Ok(Closing::Unproved);
        };
        if bound.is_none() {
            self.dispatches[place].named.push((name, stated, proof));
        }

        Ok(Closing::Closed(arm, type_))
    }

    /// The bytes the run at `place` holds, where every one of them and its end were read.
    fn spelled_bytes(&self, place: usize) -> Option<Vec<u8>> {
        let mut bytes = Vec::new();
        let mut at = place;
        loop {
            match &self.seen[at] {
                Seen::Empty(_) => return Some(bytes),
                Seen::Cons(_, head, tail) => {
                    let Seen::Leaf(byte) = &self.seen[*head] else {
                        return None;
                    };
                    bytes.push(byte.parse().ok()?);
                    at = *tail;
                }
                _ => return None,
            }
        }
    }

    /// The refusal of the row at `row`, which writes `literal` at a column whose type, the scrutinee's, takes no literal of its kind.
    fn literal_refused(
        &self,
        context: &mut Context,
        scrutinee: &Scrutinee,
        row: usize,
        literal: WrittenLiteral,
        instead: Option<String>,
    ) -> Error {
        let pattern = self.written(context, row);
        let carriers = literal_carriers(context);
        let refusal = refused_scrutinee(
            context,
            [scrutinee.subject(), scrutinee.written(), scrutinee.type_()],
            move |type_| literal_takes(literal, type_, carriers),
            move |written, reduced| Error::MatrixLiteralColumn {
                pattern,
                literal,
                scrutinee: Box::new(written.into()),
                reduced: Box::new(reduced.into()),
                instead,
            },
        );

        self.misshapen(refusal).at_opt(self.row(row).at().0)
    }

    /// The value at `place` as a pattern, with room to recurse: it nests as deep as the patterns it was read by.
    fn value(&self, place: usize) -> String {
        recurse(|| self.value_within(place))
    }

    /// [`Compiler::value`], one level of it.
    fn value_within(&self, place: usize) -> String {
        let fields = |fields: &[(String, usize)]| {
            fields
                .iter()
                .map(|(written, field)| format!("{written}{}", self.value(*field)))
                .collect::<Vec<_>>()
                .join(", ")
        };

        if self.texts.contains(&place) {
            return self
                .spelled_bytes(place)
                .and_then(|bytes| String::from_utf8(bytes).ok())
                .map_or_else(|| "_".to_string(), |text| format!("{text:?}"));
        }

        match &self.seen[place] {
            Seen::Any => "_".to_string(),
            Seen::Leaf(leaf) => leaf.clone(),
            // A run of successors is written as the number it reaches, `2` and not `0 + 1 + 1`, over a predecessor that was read, and as `_ + 2` over one that was not.
            Seen::Successor(predecessor) => {
                let mut steps = 1usize;
                let mut at = *predecessor;
                while let Seen::Successor(next) = &self.seen[at] {
                    steps += 1;
                    at = *next;
                }
                let past = self.value(at);

                match Natural::parse_bytes(past.as_bytes(), 10) {
                    Some(value) => (value + Natural::from(steps)).to_string(),
                    None => format!("{past} + {steps}"),
                }
            }
            Seen::Variant(tag, payloads) => {
                let payloads = payloads
                    .iter()
                    .map(|payload| self.value(*payload))
                    .collect::<Vec<_>>()
                    .join(", ");

                format!("{tag}({payloads})")
            }
            Seen::Fields(None, written) => format!("({})", fields(written)),
            Seen::Fields(Some(head), written) => format!("{head} {{ {} }}", fields(written)),
            Seen::Empty(sequence) => format!("{}]", opening(*sequence)),
            Seen::Cons(sequence, head, tail) => {
                // A run is written flat, as the literal that builds the value is: its tail's elements follow its head, and an open end is `.._`.
                let mut elements = vec![self.value(*head)];
                let mut tail = *tail;
                let end = loop {
                    match &self.seen[tail] {
                        Seen::Cons(_, head, next) => {
                            elements.push(self.value(*head));
                            tail = *next;
                        }
                        Seen::Empty(_) => break None,
                        _ => break Some(self.value(tail)),
                    }
                };
                if let Some(rest) = end {
                    elements.push(format!("..{rest}"));
                }

                format!("{}{}]", opening(*sequence), elements.join(", "))
            }
        }
    }

    /// A place of the value for each of `count` parts of one being read apart.
    fn parts(&mut self, count: usize) -> Vec<usize> {
        let first = self.seen.len();
        self.seen.resize(first + count, Seen::Any);

        (first..first + count).collect()
    }

    /// The pattern of the row at `row` as it is written.
    fn written(&self, context: &Context, row: usize) -> String {
        let mut names = self.labels[row].iter().map(|label| {
            let word = label.as_ref().and_then(Label::hint);
            curios_surface::Slot::of((), word.map(curios_surface::Label::from))
        });

        let wraps = |structure: &Mention| match structure {
            Mention::Declaration(name) => context.struct_decl(name).is_some_and(|declared| {
                plain_labels(declared.fields()).contains(&EntryLabel::Absent)
            }),
            Mention::Local(_) => false,
        };

        written_pattern((), self.row(row).pattern(), &wraps, &mut names)
            .printed(&self.syntax)
            .to_string()
    }

    /// The rows that reach a place where every column is read: the first written is the arm a value there takes, and it is a case of every other, since nothing else orders two arms that match one value. No two of them are alternatives of one arm, which match no value in common. Where the first has guards, it takes the value only where they pass ([`Compiler::guarded`]).
    fn leaf(
        &mut self,
        context: &mut Context,
        mut lines: Vec<Line<'m>>,
        at: At<'m>,
    ) -> Result<(Term, Term), Error> {
        let line = lines.remove(0);
        for other in &lines {
            let (first, later) = (self.row(line.row).pattern(), self.row(other.row).pattern());
            // Each alternative of an arm is typed under its own cases, so the one a value both match takes would be decided by the order they are written in.
            if self.arm_of[line.row] == self.arm_of[other.row] {
                let (case, general) = match (
                    instance(context, first, later),
                    instance(context, later, first),
                ) {
                    (true, _) => (Some(line.row), other.row),
                    (_, true) => (Some(other.row), line.row),
                    _ => (None, other.row),
                };

                return Err(Error::MatrixAlternativesMeet {
                    value: self.value(0),
                    first: self.written(context, case.unwrap_or(line.row)),
                    second: self.written(context, general),
                    contained: case.is_some(),
                }
                .at_opt(self.row(case.unwrap_or(other.row)).at().0));
            }
            // An arm written after one it is a case of is no second claim on the value: the first takes it, and the later one is reached by nothing here. Guards order no pattern, so two that meet are refused whether or not the first is guarded.
            if !instance(context, first, later) && !instance(context, later, first) {
                return Err(Error::MatrixArmsMeet {
                    value: self.value(0),
                    first: self.written(context, line.row),
                    second: self.written(context, other.row),
                }
                .at_opt(self.row(other.row).at().0));
            }
            // A guard orders no pattern: a guarded arm before one that is a case of it would hand the case on where its guards fail, where with no guard the case would be reached by nothing — so it is held to the order an arm with no guard is.
            if line.guarded && !instance(context, first, later) {
                return Err(Error::MatrixGuardedBeforeCase {
                    general: self.written(context, line.row),
                    case: self.written(context, other.row),
                }
                .at_opt(self.row(other.row).at().0));
            }
            if !line.guarded {
                self.covers[other.row].get_or_insert(line.row);
            }
        }
        self.taken[line.row] = true;

        if line.guarded {
            return self.guarded(context, line, lines, at);
        }
        let row = line.row;
        let stray = self.stray(&at, row);
        // The row that cannot fail, put here by a binder of its own where it is reached at more than one case: the stand-in it is read in place of once the rows before it are ([`Compiler::settled`]). The match's own type, which that row is read at, is held to the type of the case here, where the cases above are in view.
        if let Some((expected, outermost)) = &stray
            && let Some(fallthrough) = self.fallthrough.as_mut()
            && fallthrough.row == row
        {
            fallthrough.reached += 1;
            let stand_in = Term::free_var(&fallthrough.stand_in);
            expect_as(context, self.term, &outermost.stands, expected)?;

            return Ok((stand_in, expected.type_.clone()));
        }
        // Reached at one case alone, it is that case's arm, read here under the case's facts.
        if let Some(fallthrough) = &self.fallthrough
            && fallthrough.row == row
        {
            let body = self.unfailing(context, row, &fallthrough.pattern)?;

            return self.typed_for(context, row, |_, context| {
                elaborate(context, &body, at.mode())
            });
        }

        match stray {
            None => {
                // Asked ahead of the body, whose own solutions the match is no part of.
                if self.rows.len() == 1 {
                    let head = self.matrix.head.extent();
                    context.note_informed(self.births, head.or_else(|| self.term.extent()));
                }
                self.watch_lone(context, row, &at);
                let leaf = self.body_of(context, line);

                self.typed_for(context, row, |_, context| {
                    elaborate(context, &leaf, at.mode())
                })
            }
            Some((expected, outermost)) => Ok((
                self.walked(context, row, &outermost)?.at(&line.cases, None),
                expected.type_,
            )),
        }
    }

    /// Watch the row at `row` where it is its match's one arm, written as one alternative with no guard and taking something apart: the frames that stand at its leaf, above the match's own, are the cases it states, which the `unused-case` lint asks whether its body read ([`Context::watch_lone_arm`]), and the goal the body stands at, `at`, beside the match's own says whether they moved it. A match written nowhere, or a row whose binders the lowering did not write, is no written arm a lint can name.
    fn watch_lone(&self, context: &mut Context, row: usize, at: &At<'m>) {
        let written = self.row(row);
        if self.rows.len() != 1
            || !written.guards().is_empty()
            || refutations(written.pattern()) == 0
        {
            return;
        }
        let told = match self.matrix.head.extent() {
            Some(head) => {
                // An action run in the head is bound ahead of the match, under a name nobody wrote: the body without the match would not run it.
                if self
                    .matrix
                    .head
                    .mentions()
                    .locals()
                    .any(|name| !name.nameable())
                {
                    return;
                }

                LonePlace::Head(head)
            }
            // The local a pattern outside any match is held through, which nobody wrote.
            None => match written.at().0 {
                Some(pattern) => LonePlace::Held(pattern),
                None => return,
            },
        };
        let Some(places) = self.labels[row]
            .iter()
            .map(|label| written_place(label.as_ref()))
            .collect::<Option<Vec<_>>>()
        else {
            return;
        };

        let goal_moved = match at {
            At::Top(_) => false,
            At::Case {
                expected,
                outermost,
            } => expected.type_ != outermost.stands,
        };
        context.watch_lone_arm(
            &self.held,
            told,
            places,
            written.body().body(),
            goal_moved,
            self.idle,
        );
    }

    /// The first candidate at a leaf when it has guards to run, and `rest`, the candidates after it: what a value there takes where one of its guards fails.
    ///
    /// A row whose one guard is a `Bool` is a `Bool` split on that condition: its body the true case and `rest` the false one, so each row of `rest` typed at this leaf is read where the condition is false. One typed once by its own walk is split there, and the split is opened at each leaf it reaches ([`Walked::split_at`]), so its condition is read once and its failure is a fact at every one. Any other fails in more ways than one: `rest` is read once, here, and the row is read in place over a binder of what its failures take ([`Compiler::failing`]), which is `rest` itself where the row has one guard, and where it has more a function of no argument, bound once and called at each failure. A row typed once by its own walk is read so too, its walk standing over a binder of its own for the failures. Where no candidate follows the row, what its guards refuse reaches no arm ([`Compiler::failed`]), and where its one condition is known to hold the row is what the value takes ([`BoolSplit::leaves_out`]).
    fn guarded(
        &mut self,
        context: &mut Context,
        mut line: Line<'m>,
        rest: Vec<Line<'m>>,
        at: At<'m>,
    ) -> Result<(Term, Term), Error> {
        let row = line.row;
        let stray = self.stray(&at, row);
        if let [LoweredGuard::Holds(condition)] = self.row(row).guards()
            && stray.is_none()
        {
            let condition = Self::opened_at(condition, &line);
            line.guarded = false;
            let scrutinee = Scrutinee::read(context, &condition)?.uncovered(rest.is_empty());
            let goal = Lowered::hole(context.mint_metavar());
            let mode = at.mode();

            return context.awaiting(|context| {
                let split = Rc::new(BoolSplit::resolve(context, scrutinee, &goal, &mode)?);
                // No candidate follows the row, so where the condition is known to hold the row is what the value takes.
                let holds = rest.is_empty() && split.leaves_out(false);
                let false_case = match holds {
                    true => None,
                    false => Some(split.arm(context, false, |context, expected| {
                        let at = self.under(&at, expected);
                        self.failed(context, row, rest, at).map(|(arm, _)| arm)
                    })?),
                };
                let true_case = split.arm(context, true, |context, expected| {
                    let at = self.under(&at, expected);
                    recurse(|| self.leaf(context, vec![line], at)).map(|(arm, _)| arm)
                })?;

                Ok(split.rebuild(false_case, Some(true_case)))
            });
        }

        if let [LoweredGuard::Holds(_)] = self.row(row).guards()
            && let Some((expected, outermost)) = &stray
        {
            let walked = self.walked(context, row, outermost)?;
            // As where the row is read at its one leaf: the condition is asked at each it reaches.
            let split = context.awaiting(|context| {
                walked.split_at(
                    context,
                    &line.cases,
                    expected.type_.clone(),
                    rest.is_empty(),
                )
            })?;
            if rest.is_empty() && split.leaves_out(false) {
                return Ok(split.rebuild(None, Some(walked.passed(&line.cases))));
            }
            let failure = context.awaiting(|context| {
                split.arm(context, false, |context, expected| {
                    let at = self.under(&at, expected);
                    self.failed(context, row, rest, at).map(|(arm, _)| arm)
                })
            })?;

            return Ok((
                walked.at(&line.cases, Some(failure)),
                expected.type_.clone(),
            ));
        }

        let (rest, type_) = self.failed(context, row, rest, at)?;
        // What a failure of the row's guards stands for: what a value then takes, in place where the row has one guard, and where it has more a call of it as a function of no argument, bound once.
        let (failure, thunk) = match self.row(row).guards().len() {
            1 => (rest, None),
            _ => {
                let bound = context.fresh(None);
                let call = Term::apply(Term::free_var(&bound), Vec::<Term>::new());
                let thunk_type = Term::func_type(Vec::<(Free, Term)>::new(), type_.clone());
                let thunk = Term::func(Vec::<(Free, Term)>::new(), rest);

                (call, Some((bound, thunk_type, thunk)))
            }
        };
        let taken = match stray {
            Some((_, outermost)) => self
                .walked(context, row, &outermost)?
                .at(&line.cases, Some(failure)),
            None => {
                let (failed, chain) = self.failing(context, line);
                let body = self.typed_for(context, row, |_, context| {
                    Self::in_place(context, &failed, &chain, &type_)
                })?;

                body.substitute(&[(failed, failure)])
            }
        };
        let taken = match thunk {
            Some(thunk) => Term::let_block(vec![thunk], taken),
            None => taken,
        };

        Ok((taken, type_))
    }

    /// What a value takes where the guards of the row at `row` fail: `rest`, the candidates after it, and where there are none, the leaf no arm reaches ([`Compiler::unreached`]), whose refusal names the row.
    fn failed(
        &mut self,
        context: &mut Context,
        row: usize,
        rest: Vec<Line<'m>>,
        at: At<'m>,
    ) -> Result<(Term, Term), Error> {
        if !rest.is_empty() {
            return recurse(|| self.leaf(context, rest, at));
        }
        let guarded = self.written(context, row);
        let at_written = self.row(row).at().0;
        let mode = at.mode();

        self.unreached(context, mode, |value, uncomputed| Unreached::Guarded {
            value,
            guarded,
            at: at_written,
            uncomputed,
        })
    }

    /// The row at `row` as its own walk elaborates it beneath `outermost`, walked by the first leaf that takes it and read by the others: each holds its instance ([`Walked::at`]).
    fn walked(
        &mut self,
        context: &mut Context,
        row: usize,
        outermost: &Rc<Outermost<'m>>,
    ) -> Result<Rc<Walked>, Error> {
        if let Some(walked) = &self.walks[row] {
            return Ok(Rc::clone(walked));
        }
        let walked = Rc::new(self.walk(context, row, outermost)?);
        self.walks[row] = Some(Rc::clone(&walked));

        Ok(walked)
    }

    /// The match a dispatch rebuilt, at the type `type_` it stands at. Beneath another dispatch, and where the matrix ends in no row that cannot fail, it is the match as rebuilt. The outermost one takes that row: it states no case, so it is typed where the match stands and against the match's own type, once, after the rows before it. It is written in place where one leaf takes it; where more do, it is bound once as a function of no argument and called from each, so it is written once and evaluated only where a value falls through to it.
    fn settled(
        &mut self,
        context: &mut Context,
        at: &At<'m>,
        rebuilt: Term,
        type_: Term,
    ) -> Result<(Term, Term), Error> {
        let Some(fallthrough) = self.fallthrough.take_if(|_| matches!(at, At::Top(_))) else {
            return Ok((rebuilt, type_));
        };
        // No leaf takes it, which is refused once every row has been read.
        if fallthrough.reached == 0 {
            return Ok((rebuilt, type_));
        }

        let body = self.unfailing(context, fallthrough.row, &fallthrough.pattern)?;
        let body = check(context, &body, type_.clone())?;
        if fallthrough.reached == 1 {
            return Ok((rebuilt.substitute(&[(fallthrough.stand_in, body)]), type_));
        }

        let bound = context.fresh(None);
        let call = Term::apply(Term::free_var(&bound), Vec::<Term>::new());
        let thunk_type = Term::func_type(Vec::<(Free, Term)>::new(), type_.clone());
        let thunk = Term::func(Vec::<(Free, Term)>::new(), body);
        let rebuilt = Term::let_block(
            vec![(bound, thunk_type, thunk)],
            rebuilt.substitute(&[(fallthrough.stand_in, call)]),
        );

        Ok((rebuilt, type_))
    }

    /// The row that cannot fail, whose pattern is `pattern`, as a term over the scrutinee: its body under each name its pattern writes, bound to the part of the scrutinee it stands at.
    fn unfailing(
        &self,
        context: &mut Context,
        row: usize,
        pattern: &Unfailing<'m>,
    ) -> Result<Lowered, Error> {
        let head = &self.matrix.head;
        let mut line = self.line(row);
        line.cells.clear();
        self.unfailing_parts(context, &mut line, pattern, 0, head.clone())?;

        Ok(self.body_of(context, line))
    }

    /// Bind each name `pattern`, which takes nothing apart, writes to the part of `value` it stands at, the first at `place`; answers the place after its last.
    fn unfailing_parts(
        &self,
        context: &mut Context,
        line: &mut Line<'m>,
        pattern: &Unfailing<'m>,
        place: usize,
        value: Lowered,
    ) -> Result<usize, Error> {
        recurse(|| match pattern {
            Unfailing::Binder => {
                self.bind(context, line, place, value);

                Ok(place + 1)
            }
            Unfailing::Wildcard => Ok(place),
            Unfailing::Fields(fields, inner) => {
                let mut place = place;
                for (index, ((read, ..), inner)) in
                    parts(context, *fields)?.into_iter().zip(inner).enumerate()
                {
                    let projected = read.of(&value, index).term();
                    place = self.unfailing_parts(context, line, inner, place, projected)?;
                }

                Ok(place)
            }
        })
    }

    /// The refusal of the arms' default where its name is a constructor of the family the outermost dispatch takes apart, the scrutinee itself ([`Error::MatrixDefaultNamesAConstructor`]): `| none =>` after `| some(x) =>` binds what the arms leave as `none`, where the case was meant. A literal's dispatch names no constructor, so over one any name stands; and a default over a tuple or a struct binds the whole, so a constructor of a field's family is no case it could mean.
    fn default_named_as_a_constructor(
        &self,
        context: &mut Context,
        split: &NominalSplit,
    ) -> Option<Error> {
        let fallthrough = self.fallthrough.as_ref()?;
        if !matches!(fallthrough.pattern, Unfailing::Binder) {
            return None;
        }
        let label = self.labels[fallthrough.row].first()?.as_ref()?;
        let binder = label.hint()?.to_string();
        let constructor = split.constructor_named(context, &binder)?;
        // The refusal stands on the binder it is about.
        let at = written_place(Some(label)).and_then(|ordinal| context.refused_binder(ordinal));

        Some(
            Error::MatrixDefaultNamesAConstructor {
                binder,
                constructor,
            }
            .at_opt(at),
        )
    }

    /// Rows grouped by the constructor they name, each group the arm of its case, over the payload's columns and then the columns left. A row that writes a binder joins every group, and the one constructor no row names of a family with no index is a case as a named one is, over the rows that write a binder; where more are left, or the family has indices, those rows are the one arm of them all, if inversion leaves one possible. The arms are elaborated in the order the family declares its constructors, as a match written one level deep has them.
    fn variants(
        &mut self,
        context: &mut Context,
        mut columns: Vec<Column>,
        rows: Vec<Typed<'m, Variant<'m>>>,
        at: At<'m>,
    ) -> Result<(Term, Term), Error> {
        let column = columns.remove(0);
        let rest = columns;

        let mut tags: BTreeMap<String, Atom> = BTreeMap::new();
        for (written, _) in &rows {
            if let Some((variant, _)) = written {
                tags.entry(variant.tag.as_string())
                    .or_insert_with(|| variant.tag.clone());
            }
        }
        let named = self.reached(
            &rows,
            |variant| takes_its_case_whole(variant).then(|| variant.tag.as_string()),
            tags.len(),
        );
        let moves = self.may_move_its_goal(&at, &rows);
        // The case each row writes, which its own walk enters the outermost dispatch by.
        let stated = rows
            .iter()
            .filter_map(|(written, line)| written.map(|(variant, _)| (line.row, variant)))
            .collect::<Vec<_>>();
        // Each group in the order its rows are written, which is the order a leaf reads its candidates in.
        let mut groups: BTreeMap<String, Vec<Typed<'m, Variant<'m>>>> =
            tags.keys().map(|tag| (tag.clone(), Vec::new())).collect();
        let mut binders = Vec::new();
        for (written, line) in rows {
            match written {
                Some((variant, place)) => groups
                    .get_mut(&variant.tag.as_string())
                    .expect("a group stands for each constructor a row names")
                    .push((Some((variant, place)), line)),
                // Under the arm of the constructors no row names it reads the columns left alone.
                None => {
                    for group in groups.values_mut() {
                        group.push((None, line.clone()));
                    }
                    binders.push(line);
                }
            }
        }

        let scrutinee = Scrutinee::read(context, &column.term)?;
        let goal = Lowered::hole(context.mint_metavar());
        let term = self.term;
        let mode = at.mode();

        let vacuous = groups.is_empty() && binders.is_empty();
        // What an arm types or answers otherwise is named above the match as it stands here, as an author's `let` names it, for a bound of an arm to read.
        let (scrutinee, above) = scrutinee.named_above(context)?;
        let read = |context: &mut Context| {
            context.awaiting(|context| {
                let mut split = NominalSplit::resolve(context, scrutinee, &goal, &mode, vacuous)?;
                context.opens(split.family_name(), OpenedBy::Matching, term.extent());
                split = split.on_its_typed_side(context, &goal, &mode, vacuous)?;
                if moves {
                    split = split
                        .written_as_a_function(context)?
                        .on_its_form(context, &goal, &mode, vacuous)?;
                }
                // The one constructor left is a case as a named one is, its arm the rows that write a binder. Several left are one arm, which states none of them.
                let last = match binders.is_empty() {
                    true => None,
                    false => split.one_unnamed(context, tags.values()),
                };
                let entered_last = last.is_some();
                if let Some(tag) = last {
                    let rows = mem::take(&mut binders);
                    groups.insert(
                        tag.as_string(),
                        rows.into_iter().map(|line| (None, line)).collect(),
                    );
                    tags.insert(tag.as_string(), tag);
                }
                // Where a row writes a binder it takes every case no row names, so only the named ones are walked. A case no row names is left out where the scrutinee is known to be at another or inversion rules it out, and is otherwise entered and closed by the facts in scope ([`Compiler::unnamed`]): an arm of the match all the same, which the large-elimination guard counts as the certifier does.
                let cases = split.cases(context, tags.values(), !binders.is_empty());
                let mut unnamed = BTreeSet::new();
                for tag in &cases {
                    if !groups.contains_key(&tag.as_string()) && !split.ruled_out(context, tag)? {
                        unnamed.insert(tag.as_string());
                    }
                }
                split.learn(context, !unnamed.is_empty())?;
                let split = Rc::new(split);
                // Asked where the match stands, ahead of its arm, whose own equation is no reason for the two sides to be one.
                if matches!(at, At::Top(_))
                    && let [row] = self.rows.as_slice()
                    && refutations(row.pattern()) == 1
                {
                    self.idle = split.equates_a_term_with_itself(context);
                }
                let outermost = self.outermost(&at, split.result_type(), || {
                    stated
                        .into_iter()
                        .map(|(row, variant)| (row, Entered::Nominal(Rc::clone(&split), variant)))
                        .collect()
                });
                if matches!(at, At::Top(_))
                    && column.seen == 0
                    && let Some(refused) = self.default_named_as_a_constructor(context, &split)
                {
                    return Err(refused);
                }

                // Whether a constructor no row names is left possible, which the rows that write a binder are the one arm of. With no such row each is asked as its turn comes, as a match written one level deep asks.
                let defaulted =
                    !binders.is_empty() && split.leaves_unnamed(context, tags.values())?;
                let reached = named
                    .iter()
                    .map(|&(row, places)| (row, places + usize::from(defaulted || entered_last)))
                    .collect::<Vec<_>>();
                self.strayed(&reached);
                // Where the case the scrutinee is known to be at is among the arms, the match is that arm, and no other is asked for.
                if let Some(known) = split.known_tag().map(Atom::as_string)
                    && (groups.contains_key(&known) || unnamed.contains(&known))
                {
                    unnamed.retain(|tag| *tag == known);
                }
                let undecided =
                    split.admit(context, groups.is_empty() && unnamed.is_empty(), defaulted)?;
                split.declared(context, tags.values())?;

                let mut arms = Vec::with_capacity(cases.len());
                for (place, tag) in cases.iter().enumerate() {
                    // The arm of a named case over the rows that reach it: the ones that name it, and the ones that write a binder where they do. The one row that names a case names a payload it binds by its own binder, as a match written one level deep does; a payload a pattern takes apart, a payload no row writes, and every payload of a case several rows name, is a binder of the compiler's. Each row's patterns meet the payloads by its own marks ([`payload_fills`]), so two rows may write different hidden payloads.
                    if let Some(group) = groups.remove(&tag.as_string()) {
                        let payload = split.payload(context, tag)?;
                        let marks = payload.marks();
                        let places = self.parts(marks.len());
                        let mut written = Vec::with_capacity(group.len());
                        for (variant, line) in group {
                            let cells = match variant {
                                Some((variant, first)) => {
                                    if let Some(constructor) = split.constructor(tag) {
                                        context.resolved(
                                            *variant.at,
                                            Resolved::Declaration(constructor),
                                        );
                                    }
                                    Some(payload_cells(variant, &payload, first)?)
                                }
                                None => None,
                            };
                            written.push((cells, line));
                        }
                        let (binders, mut columns, lines) =
                            self.case_parts(context, written, &places);
                        columns.extend(rest.iter().cloned());

                        self.seen[column.seen] = Seen::Variant(
                            tag.as_string(),
                            places
                                .iter()
                                .zip(&marks)
                                .filter(|(_, mark)| **mark == Plicity::Explicit)
                                .map(|(place, _)| *place)
                                .collect(),
                        );
                        let arm =
                            split.arm(context, tag, payload, &binders, |context, expected| {
                                let at = self.beneath(&outermost, expected);
                                self.case(context, columns, lines, at)
                            });
                        self.seen[column.seen] = Seen::Any;
                        arms.push(arm?);
                    } else if unnamed.contains(&tag.as_string()) {
                        match self.unnamed(context, &split, tag, &column) {
                            Ok(arm) => arms.push(arm),
                            // The next few cases no row names are asked as they would have been, so one refusal names those no arm matches either, and the rest are counted and not asked. One a guard too long to compute may rule out is counted with them, since whether an arm is owed for it was not found out. A named case's arm is not read for it.
                            Err(refused) => {
                                let later = cases[place + 1..]
                                    .iter()
                                    .filter(|tag| unnamed.contains(&tag.as_string()))
                                    .collect::<Vec<_>>();
                                let (asked, after) = later.split_at(later.len().min(CASES_BESIDE));
                                let mut beside = Vec::new();
                                let mut more = after.len();
                                self.naming_beside = true;
                                for tag in asked {
                                    match self.unnamed(context, &split, tag, &column) {
                                        Ok(_) => {}
                                        Err(other) if other.is_exhausted() => more += 1,
                                        Err(other) => {
                                            beside.extend(other.uncovered().map(str::to_string));
                                        }
                                    }
                                }
                                self.naming_beside = false;

                                return Err(refused.beside(beside, more));
                            }
                        }
                    }
                }

                let default = match defaulted {
                    true => Some(split.default(
                        context,
                        cases.iter().cloned().collect(),
                        |context, expected| {
                            let at = self.beneath(&outermost, expected);
                            self.case(context, rest, binders, at)
                        },
                    )?),
                    false => None,
                };
                let (rebuilt, type_) = split.rebuild(context, arms, default, undecided, term)?;
                self.settled(context, &at, rebuilt, type_)
            })
        };
        if above.read.is_empty() {
            return read(context);
        }

        context.with_frame(|context| {
            context.open_above_a_match();
            let named = above.computed.iter().chain(&above.read);
            for named in named.clone() {
                context.define_assuming(&named.binder, &named.type_, &named.value);
            }
            let (rebuilt, type_) = read(context)?;
            let values = named
                .clone()
                .map(|named| (named.binder, named.value.clone()))
                .collect::<Vec<_>>();
            let type_ = leaving(context, type_, &values);
            for named in named {
                let by_value = context.by_value(&Term::free_var(&named.binder));
                context.record_label(named.binder, by_value);
            }

            // A proof alone names one, so one is bound where a proof does or where one is still to be found, and is checked there as a line of the program. What the match reads is asked with its filled holes put in it: a hole's scope names all that stood there, whether or not what filled it reads any.
            let filled = zonk_solved_term_metas(context, &rebuilt);
            let read = locals_outside_spines(&filled);
            let waits = filled
                .metavars()
                .into_iter()
                .any(|id| context.awaits_a_proof(id));
            let lines = above
                .read
                .into_iter()
                .filter(|named| waits || read.contains(&named.binder))
                .map(|named| {
                    let value = embed(&named.value);
                    context.with_oracle(|context| check(context, &value, named.type_.clone()))?;

                    Ok((named.binder, named.type_, named.value))
                })
                .collect::<Result<Vec<_>, Error>>()?;
            let rebuilt = match (above.computed, lines.is_empty()) {
                // With no name beside it the match stands on the scrutinee as it is written, and so does a proof that read what it came to, in a hole's scope as well.
                (Some(computed), true) => {
                    read_by_value(rebuilt, &[(computed.binder, computed.value)])
                }
                (None, true) => rebuilt,
                (Some(computed), false) => Term::let_block(
                    vec![(computed.binder, computed.type_, computed.value)],
                    Term::let_block(lines, rebuilt),
                ),
                (None, false) => Term::let_block(lines, rebuilt),
            };

            Ok((rebuilt, type_))
        })
    }

    /// The arm of `tag`'s case where no row names it and inversion leaves it possible, closed by the contradiction the facts prove where the arm stands ([`Compiler::unreached`]). Its refusal is the arm's, and holds the scrutinee's indices, which inversion alone excuses a case by.
    ///
    /// **What the scrutinee's own type states is read through its second name** ([`Scrutinee::named_above`]), which stands in the arm's scope beside what the arm states: the equation of an `Eq` the unifier leaves standing, `g(n) = g(n) + 1`, is stated by no other local there.
    fn unnamed(
        &mut self,
        context: &mut Context,
        split: &NominalSplit,
        tag: &Atom,
        column: &Column,
    ) -> Result<(Atom, InductArm), Error> {
        let indices = split.actual_indices().to_vec();
        context.with_frame(|context| {
            self.entered(context, split, tag, column, |compiler, context, mode| {
                compiler.unreached(context, mode, |value, uncomputed| Unreached::Uncovered {
                    value,
                    indices,
                    uncomputed,
                })
            })
        })
    }

    /// The arm of `tag`'s case, which no row names: entered as an arm of it is, each payload bound by a binder of the compiler's, and closed by `close`, which is handed the mode the arm is read at.
    fn entered(
        &mut self,
        context: &mut Context,
        split: &NominalSplit,
        tag: &Atom,
        column: &Column,
        close: impl FnOnce(&mut Self, &mut Context, Mode) -> Result<(Term, Term), Error>,
    ) -> Result<(Atom, InductArm), Error> {
        let payload = split.payload(context, tag)?;
        let marks = payload.marks();
        let places = self.parts(marks.len());
        let binders = places
            .iter()
            .map(|_| context.fresh(None))
            .collect::<Vec<_>>();

        self.seen[column.seen] = Seen::Variant(
            tag.as_string(),
            places
                .iter()
                .zip(&marks)
                .filter(|(_, mark)| **mark == Plicity::Explicit)
                .map(|(place, _)| *place)
                .collect(),
        );
        let arm = split.arm(context, tag, payload, &binders, |context, expected| {
            let mode = Mode::Check(self.mode.at(expected));
            close(self, context, mode).map(|(arm, _)| arm)
        });
        self.seen[column.seen] = Seen::Any;

        arm
    }

    /// The rows that reach a case over its parts, each beside the cells it writes for them — none where it wrote a binder at the column the case is of — as the binders the case is entered under, the columns of the parts left to read, each at its place among `places`, and the rows over those columns and then the ones they had left.
    ///
    /// The one row that writes the case names a part it binds by its own binder, as a match written one level deep does ([`Compiler::alone`]); a part a pattern takes apart, a part no row writes, and every part of a case several rows write, is a binder of the compiler's.
    fn case_parts(
        &mut self,
        context: &mut Context,
        mut group: Vec<(Option<Vec<Cell<'m>>>, Line<'m>)>,
        places: &[usize],
    ) -> (Vec<Free>, Vec<Column>, Vec<Line<'m>>) {
        let column = |binders: &[Free], slot: usize| Column {
            term: Lowered::free_var(&binders[slot]),
            typed: None,
            seen: places[slot],
        };
        let writing = group
            .iter()
            .enumerate()
            .filter(|(_, (cells, _))| cells.is_some())
            .map(|(at, _)| at)
            .collect::<Vec<_>>();
        if let &[at] = writing.as_slice() {
            let (cells, line) = &mut group[at];
            let cells = cells
                .take()
                .expect("the row that writes the case writes its parts");
            let (binders, slots) = self.alone(context, line, cells);
            // A row that wrote a binder at the column reads no part.
            let lines = group
                .into_iter()
                .enumerate()
                .map(|(index, (_, mut line))| {
                    if index != at {
                        line.cells
                            .splice(0..0, std::iter::repeat_n(None, slots.len()));
                    }

                    line
                })
                .collect();
            let columns = slots
                .into_iter()
                .map(|slot| column(&binders, slot))
                .collect();

            return (binders, columns, lines);
        }

        let binders = places
            .iter()
            .map(|_| context.fresh(None))
            .collect::<Vec<_>>();
        let mut read = vec![false; places.len()];
        let mut rows = Vec::with_capacity(group.len());
        for (cells, mut line) in group {
            let cells = match cells {
                Some(cells) => {
                    if !states_no_case(&cells) {
                        line.cases.extend(binders.iter().copied());
                    }

                    cells
                }
                None => vec![None; places.len()],
            };
            for (slot, cell) in cells.iter().enumerate() {
                read[slot] |= cell.is_some();
            }
            rows.push((cells, line));
        }

        // A column for each part some row writes: what no row writes, no row reads.
        let slots = (0..places.len())
            .filter(|slot| read[*slot])
            .collect::<Vec<_>>();
        let lines = rows
            .into_iter()
            .map(|(cells, mut line)| {
                let mut front = slots.iter().map(|slot| cells[*slot]).collect::<Vec<_>>();
                front.append(&mut line.cells);
                line.cells = front;

                line
            })
            .collect();
        let columns = slots
            .into_iter()
            .map(|slot| column(&binders, slot))
            .collect();

        (binders, columns, lines)
    }

    /// A case as `line`, the one row that writes it, reads it, over the `cells` it writes for the case's parts: the binder of each part — the row's own where it writes a name, and one of the compiler's where it writes a pattern or nothing — and the parts whose pattern is left to read, which are the columns the row's cells are put ahead for.
    fn alone(
        &mut self,
        context: &mut Context,
        line: &mut Line<'m>,
        cells: Vec<Cell<'m>>,
    ) -> (Vec<Free>, Vec<usize>) {
        let states = !states_no_case(&cells);
        let mut binders = Vec::with_capacity(cells.len());
        let mut slots = Vec::new();
        let mut front = Vec::new();
        for (slot, cell) in cells.into_iter().enumerate() {
            let binder = match cell {
                Some((Shape::Binder, place)) => {
                    let name = self.name(context, line, place);
                    line.taken[place] = Some(Lowered::free_var(&name));

                    name
                }
                // A `_` the lowering placed is read as a column, which binds nothing for it, so its column's type is asked where columns are read ([`Compiler::columns`]).
                Some((Shape::Wildcard(WrittenPlace(None)), _)) | None => context.fresh(None),
                Some(cell) => {
                    slots.push(slot);
                    front.push(Some(cell));

                    match cell {
                        (Shape::Wildcard(WrittenPlace(Some(place))), _) => {
                            context.fresh_blank(place)
                        }
                        _ => context.fresh(None),
                    }
                }
            };
            binders.push(binder);
        }
        front.append(&mut line.cells);
        line.cells = front;
        if states {
            line.cases.extend(binders.iter().copied());
        }

        (binders, slots)
    }

    /// The rows of a `Bool` column, each beside the truth value it writes: a numeral the one it realizes as, `0` and `1` its `false` and `true`, as a numeral term is realized where a `Bool` is expected ([`realize_truth`]). A column whose type is no `Bool` takes no numeral beside a truth value, and a numeral past `1`, a signed one and a character are refused where their row is written.
    fn truths(
        &self,
        context: &mut Context,
        column: &Column,
        rows: Vec<Typed<'m, Scalar<'m>>>,
    ) -> Result<Vec<Typed<'m, bool>>, Error> {
        let truth = |scalar: Scalar<'m>| match scalar {
            Scalar::Truth(value) => Ok(value),
            number => Err(number),
        };
        let rows = match narrowed(rows, truth, Scalar::Truth) {
            Ok(truths) => return Ok(truths),
            Err(rows) => rows,
        };
        // A truth value beside the numerals decides a column of a type nothing has decided yet as a `Bool`, which its split then holds it to.
        let scrutinee = Scrutinee::read(context, &column.term)?;
        if !scrutinee.is_bool() && !scrutinee.is_undecided(context) {
            return Err(Error::matrix_inconsistent_shape(Some((
                PatternShape::Truth,
                PatternShape::Number,
            ))));
        }

        let mut truths = Vec::with_capacity(rows.len());
        for (written, line) in rows {
            let written = match written {
                None => None,
                Some((Scalar::Truth(value), place)) => Some((value, place)),
                Some((Scalar::Number(number), place)) => {
                    let realized = match number {
                        Number::Literal(Literal {
                            written: LoweredNumLit::Number(Numeral::Integer(_)),
                            ..
                        })
                        | Number::Successor(_) => None,
                        Number::Literal(literal) => realize_truth(literal.written)
                            .map_err(|error| error.at_opt(self.row(line.row).at().0))?,
                    };
                    let Some(value) = realized else {
                        return Err(self.literal_refused(
                            context,
                            &scrutinee,
                            line.row,
                            number.written(),
                            None,
                        ));
                    };

                    Some((value, place))
                }
            };
            truths.push((written, line));
        }

        Ok(truths)
    }

    /// Rows split by the `Bool` they write, a row that writes a binder under both.
    fn booleans(
        &mut self,
        context: &mut Context,
        mut columns: Vec<Column>,
        rows: Vec<Typed<'m, Scalar<'m>>>,
        at: At<'m>,
    ) -> Result<(Term, Term), Error> {
        let column = columns.remove(0);
        let rest = columns;
        let rows = self.truths(context, &column, rows)?;
        let reached = self.reached(&rows, |value| Some(*value), 2);
        self.strayed(&reached);

        let mut stated = Vec::new();
        let mut falses = Vec::new();
        let mut trues = Vec::new();
        for (written, line) in rows {
            match written {
                Some((value, _)) => {
                    stated.push((line.row, value));
                    match value {
                        false => falses.push(line),
                        true => trues.push(line),
                    }
                }
                None => {
                    falses.push(line.clone());
                    trues.push(line);
                }
            }
        }

        let scrutinee = Scrutinee::read(context, &column.term)?;
        let goal = Lowered::hole(context.mint_metavar());
        let mode = at.mode();

        context.awaiting(|context| {
            let scrutinee = scrutinee.uncovered(falses.is_empty() || trues.is_empty());
            let split = Rc::new(BoolSplit::resolve(context, scrutinee, &goal, &mode)?);
            let outermost = self.outermost(&at, split.result_type(), || {
                stated
                    .into_iter()
                    .map(|(row, value)| (row, Entered::Bool(Rc::clone(&split), value)))
                    .collect()
            });

            self.seen[column.seen] = Seen::Leaf("false".to_string());
            let false_case = match falses.is_empty() && split.leaves_out(false) {
                true => None,
                false => Some(split.arm(context, false, |context, expected| {
                    let at = self.beneath(&outermost, expected);
                    self.case(context, rest.clone(), falses, at)
                })?),
            };
            self.seen[column.seen] = Seen::Leaf("true".to_string());
            let true_case = match trues.is_empty() && split.leaves_out(true) {
                true => None,
                false => Some(split.arm(context, true, |context, expected| {
                    let at = self.beneath(&outermost, expected);
                    self.case(context, rest, trues, at)
                })?),
            };
            self.seen[column.seen] = Seen::Any;
            let (rebuilt, type_) = split.rebuild(false_case, true_case);

            self.settled(context, &at, rebuilt, type_)
        })
    }

    /// Rows over a column of numbers: naturals, bytes or integers. A natural's column takes one of two forms the rows that write a case choose: a case split, `0` and `n + 1`, where a row writes a successor or only `0` beside binders, and dispatch otherwise, over the literals written, with the rows that write a binder as what any other value takes, as a byte's column and an integer's always are. A case split takes each literal apart as the successors it is, `0` at its zero case and a literal past it one less at the predecessor, so a column peels as many successors as its largest step and dispatches on the literals past it there. A byte is dispatched on its values, an integer on its signed keys, and a column of any other type takes no literal; a truth value among the rows makes the column a `Bool`'s, whose numerals are its two cases and which has no successor.
    fn numbers(
        &mut self,
        context: &mut Context,
        mut columns: Vec<Column>,
        rows: Vec<Typed<'m, Scalar<'m>>>,
        at: At<'m>,
    ) -> Result<(Term, Term), Error> {
        let number = |scalar: Scalar<'m>| match scalar {
            Scalar::Number(number) => Ok(number),
            truth => Err(truth),
        };
        let rows = match narrowed(rows, number, Scalar::Number) {
            Ok(numbers) => numbers,
            Err(rows) => {
                let peels = rows.iter().any(|(written, _)| {
                    matches!(written, Some((Scalar::Number(Number::Successor(_)), _)))
                });
                if peels {
                    return Err(Error::matrix_inconsistent_shape(Some((
                        PatternShape::Truth,
                        PatternShape::Number,
                    ))));
                }

                return self.booleans(context, columns, rows, at);
            }
        };

        let peels = rows
            .iter()
            .find(|(written, _)| matches!(written, Some((Number::Successor(_), _))))
            .map(|(_, line)| line.row);
        // A literal past `0` as it is written, or a character, makes the column a dispatch where no successor makes it a case split.
        let dispatches = rows.iter().any(|(written, _)| match written {
            Some((
                Number::Literal(Literal {
                    written: LoweredNumLit::Number(numeral),
                    ..
                }),
                _,
            )) => !numeral.magnitude().is_zero(),
            Some((
                Number::Literal(Literal {
                    written: LoweredNumLit::Character(_),
                    ..
                }),
                _,
            )) => true,
            _ => false,
        });
        let place = |row: usize| self.row(row).at().0;

        let scrutinee = Scrutinee::read(context, &columns[0].term)?;
        // A literal is realized at its column's type, so a `Bool`'s numerals are its two cases.
        if scrutinee.is_bool() && peels.is_none() {
            let rows = rows
                .into_iter()
                .map(|(written, line)| {
                    let written = written.map(|(number, place)| (Scalar::Number(number), place));
                    (written, line)
                })
                .collect();

            return self.booleans(context, columns, rows, at);
        }
        // What a column's literals are is its type's: a byte's are its values, a character's its code point, which only a character's literal names, a natural's its values, an integer's the keys written with their sign, and a type that is none of these takes none.
        let byte = scrutinee.is_byte();
        let character = scrutinee.is_char(context);
        let integer = scrutinee.is_int();
        let natural = byte || character || scrutinee.takes_naturals(context);
        let carrier = match () {
            () if byte => Some(Subterm::Intrinsic(Intrinsic::ByteType)),
            () if integer => Some(Subterm::Intrinsic(Intrinsic::IntType)),
            () if natural => Some(Subterm::Intrinsic(Intrinsic::NatType)),
            // A `Bool` column reaches here only where a row peels a successor, which is what is refused.
            () if scrutinee.is_bool() => Some(Subterm::Intrinsic(Intrinsic::BoolType)),
            () => None,
        };
        for (written, line) in &rows {
            let Some((number, _)) = written else {
                continue;
            };
            let literal = number.written();
            let taken = match literal {
                WrittenLiteral::Numeral => carrier.is_some() && !character && !integer,
                WrittenLiteral::Signed => integer,
                WrittenLiteral::Successor => natural && !character,
                WrittenLiteral::Character => natural,
                WrittenLiteral::String => false,
            };
            if !taken {
                // At an integer's column, the key a reader means is the value with its sign.
                let instead = match number {
                    Number::Literal(Literal {
                        written: LoweredNumLit::Number(numeral),
                        ..
                    }) if integer => Some(format!("+{}", numeral.magnitude())),
                    Number::Literal(Literal {
                        written: LoweredNumLit::Character(character),
                        ..
                    }) if integer => Some(format!("+{}", u32::from(*character))),
                    _ => None,
                };
                return Err(self.literal_refused(context, &scrutinee, line.row, literal, instead));
            }
            // A literal is realized where it is first read, at the column it is written at; what a split peels off it is the same value less what was peeled.
            if let (Some(carrier), Number::Literal(Literal { written, peeled: 0 })) =
                (&carrier, number)
            {
                realize(written, carrier).map_err(|error| error.at_opt(place(line.row)))?;
            }
        }
        if byte && let Some(successor) = peels {
            let refusal = Error::MatrixByteSuccessor {
                successor: self.written(context, successor),
            };

            return Err(self.misshapen(refusal).at_opt(place(successor)));
        }
        // `0` and a binder are induction's two cases, so `| 0 => … | _ => …` is the term `| 0 => … | _ + 1 => …` is, and takes its successor arm at a successor whose predecessor is unknown, where a dispatch takes an arm only at a literal. A byte has no successor, so its `0` is a literal.
        let literal = |number: Number<'m>| match number {
            Number::Literal(literal) => Ok(literal),
            successor => Err(successor),
        };
        let rows = match narrowed(rows, literal, Number::Literal) {
            Ok(literals) if integer => {
                return self.dispatch::<Integer>(context, columns, literals, at, scrutinee);
            }
            Ok(literals) if byte => {
                return self.dispatch::<u8>(context, columns, literals, at, scrutinee);
            }
            Ok(literals) if character || dispatches => {
                return self.dispatch::<Natural>(context, columns, literals, at, scrutinee);
            }
            Ok(literals) => literals
                .into_iter()
                .map(|(written, line)| {
                    let written = written.map(|(literal, place)| (Number::Literal(literal), place));
                    (written, line)
                })
                .collect::<Vec<_>>(),
            Err(numbers) => numbers,
        };
        let column = columns.remove(0);
        let rest = columns;

        // A literal of `0` closes the zero case, and a successor the case of every successor where a step of one is left of it; a larger step leaves the successor of `0` to the rows after it, and a literal past `0` closes no case of the split.
        let reached = self.reached(
            &rows,
            |number| match number {
                Number::Literal(literal) => literal.is_zero().then_some(false),
                Number::Successor(successor) => successor.left().is_one().then_some(true),
            },
            2,
        );
        self.strayed(&reached);
        let mut stated = Vec::new();
        let mut zeros = Vec::new();
        let mut successors = Vec::new();
        for (written, line) in rows {
            match written {
                // A literal is the successors it builds over zero: `0` is the zero case,
                Some((Number::Literal(literal), _)) if literal.is_zero() => {
                    stated.push((line.row, NatCase::Zero));
                    zeros.push(line);
                }
                // and one past it the successor case, one less at the predecessor, `7` at `n` being `6` at `n - 1`; a successor of a step past one is one of a step less over the predecessor, `p + 2` at `n` being `p + 1` at `n - 1`.
                Some((number, place)) => {
                    let after = number.peel();
                    stated.push((line.row, NatCase::Successor(after)));
                    successors.push((Some(vec![Some((after, place))]), line));
                }
                None => {
                    zeros.push(line.clone());
                    successors.push((None, line));
                }
            }
        }
        // A case no row reaches is closed by the facts or refused, a row that writes `0` alone leaving every successor to no arm, the least of them `1`, which its report names.
        let unreached = successors.is_empty();

        let goal = Lowered::hole(context.mint_metavar());
        let mode = at.mode();

        context.awaiting(|context| {
            let scrutinee = scrutinee.uncovered(zeros.is_empty() || unreached);
            let split = Rc::new(NatSplit::resolve(context, scrutinee, &goal, &mode)?);
            let outermost = self.outermost(&at, split.result_type(), || {
                stated
                    .into_iter()
                    .map(|(row, case)| (row, Entered::Nat(Rc::clone(&split), case)))
                    .collect()
            });

            self.seen[column.seen] = Seen::Leaf("0".to_string());
            let zero = match zeros.is_empty() && split.leaves_out(Front::Empty) {
                true => None,
                false => Some(split.zero(context, |context, expected| {
                    let at = self.beneath(&outermost, expected);
                    self.case(context, rest.clone(), zeros, at)
                })?),
            };

            let places = self.parts(1);
            let (binders, mut columns, group) = self.case_parts(context, successors, &places);
            columns.extend(rest);
            let predecessor = binders[0];
            self.seen[column.seen] = match unreached {
                true => Seen::Leaf("1".to_string()),
                false => Seen::Successor(places[0]),
            };
            let successor = match unreached && split.leaves_out(Front::Cons) {
                true => None,
                false => Some(split.successor(context, &predecessor, |context, expected| {
                    let at = self.beneath(&outermost, expected);
                    self.case(context, columns, group, at)
                })?),
            };
            self.seen[column.seen] = Seen::Any;
            let (rebuilt, type_) = split.rebuild(zero, &predecessor, successor);

            self.settled(context, &at, rebuilt, type_)
        })
    }

    /// The case split of a run's column, a list's or a packed sequence's: the rows of its empty case, and of its nonempty one over its first element and what follows it, each a column of its own as a constructor's payload is; a row that writes a binder is under both.
    fn sequence(
        &mut self,
        context: &mut Context,
        sequence: Sequence,
        mut columns: Vec<Column>,
        rows: Vec<Typed<'m, Run<'m>>>,
        at: At<'m>,
    ) -> Result<(Term, Term), Error> {
        let column = columns.remove(0);
        let rest = columns;
        // A run with no element closes the empty case, and one of an element and its rest the nonempty one where it takes neither apart; a longer or a closed run leaves values of the nonempty case to the rows after it.
        let reached = self.reached(&rows, |run| run.closes(), 2);
        self.strayed(&reached);

        // A string pattern takes a `Str` apart by its bytes, and a column a row writes one at holds strings alone: the row that writes the first, where one does.
        let whole = |written: &Option<(Run<'m>, usize)>| matches!(written, Some((Run::Str(_), _)));
        let texts = rows
            .iter()
            .find(|(written, _)| whole(written))
            .map(|(_, line)| line.row);
        if texts.is_some()
            && rows
                .iter()
                .any(|(written, _)| written.is_some() && !whole(written))
        {
            return Err(Error::matrix_inconsistent_shape(None));
        }
        // Read before a case is missed, so a column no string fits is refused as one and a missing case is spelled as the string it is.
        let read = match texts {
            Some(text) => {
                let scrutinee = Scrutinee::read(context, &column.term)?;
                if !scrutinee.is_text(context) && !stuck_on_metavar(context, scrutinee.type_()) {
                    return Err(self.literal_refused(
                        context,
                        &scrutinee,
                        text,
                        WrittenLiteral::String,
                        None,
                    ));
                }
                self.texts.insert(column.seen);

                Some(scrutinee.of_text(context)?)
            }
            None => None,
        };

        let mut stated = Vec::new();
        let mut empties = Vec::new();
        let mut conses = Vec::new();
        for (written, line) in rows {
            match written {
                Some((run, place)) => match run.split() {
                    None => {
                        stated.push((line.row, SequenceCase::Empty));
                        empties.push(line);
                    }
                    Some((first, after)) => {
                        stated.push((line.row, SequenceCase::Cons(first, after)));
                        let cells = vec![
                            Some((Shape::of(first), place)),
                            Some((after, place + first.binders())),
                        ];
                        conses.push((Some(cells), line));
                    }
                },
                None => {
                    empties.push(line.clone());
                    conses.push((None, line));
                }
            }
        }
        let scrutinee = match read {
            Some(scrutinee) => scrutinee,
            None => Scrutinee::read(context, &column.term)?,
        };
        let goal = Lowered::hole(context.mint_metavar());
        let mode = at.mode();

        context.awaiting(|context| {
            let scrutinee = scrutinee.uncovered(empties.is_empty() || conses.is_empty());
            let split = Rc::new(SequenceSplit::resolve(
                context, sequence, scrutinee, &goal, &mode,
            )?);
            let outermost = self.outermost(&at, split.result_type(), || {
                stated
                    .into_iter()
                    .map(|(row, case)| (row, Entered::Sequence(Rc::clone(&split), case)))
                    .collect()
            });

            self.seen[column.seen] = Seen::Empty(sequence);
            let empty = match empties.is_empty() && split.leaves_out(Front::Empty) {
                true => None,
                false => Some(split.empty(context, |context, expected| {
                    let at = self.beneath(&outermost, expected);
                    self.case(context, rest.clone(), empties, at)
                })?),
            };

            let left_out = conses.is_empty() && split.leaves_out(Front::Cons);
            let places = self.parts(2);
            let (binders, mut columns, group) = self.case_parts(context, conses, &places);
            columns.extend(rest);
            let binders = [binders[0], binders[1]];
            self.seen[column.seen] = Seen::Cons(sequence, places[0], places[1]);
            let cons = match left_out {
                true => None,
                false => Some(split.cons(context, &binders, |context, expected| {
                    let at = self.beneath(&outermost, expected);
                    self.case(context, columns, group, at)
                })?),
            };
            self.seen[column.seen] = Seen::Any;
            let (rebuilt, type_) = split.rebuild(empty, &binders, cons);

            self.settled(context, &at, rebuilt, type_)
        })
    }

    /// A tuple or struct column flattened into one column for each field, a projection of the scrutinee: a value of either has one shape, so matching one is reading its fields, and no row is put under a case by it. It is taken apart at every field some row writes, each by its place in the value ([`Read::place`]), and a row writes nothing at one it leaves out: a tuple's rows write every field, each label being the tuple's at its place ([`held_to_labels`]), and a structure's may each leave out what another writes. A row that writes a binder reads no field. `first` is the first row that writes the shape. A struct pattern's head is the structure the column's type is, and a tuple pattern's fields are every field of the tuple it is.
    fn fields(
        &mut self,
        context: &mut Context,
        mut columns: Vec<Column>,
        first: Fields<'m>,
        rows: Vec<Typed<'m, Fields<'m>>>,
        at: At<'m>,
    ) -> Result<(Term, Term), Error> {
        let column = columns.remove(0);
        let rest = columns;

        let (head, held) = match first {
            Fields::Struct {
                head, structure, ..
            } => (
                Some(head.to_string()),
                held_to_structure(context, &column, head, structure)
                    .map_err(|error| self.misshapen(error))?,
            ),
            Fields::Tuple(fields) => (
                None,
                held_to_tuple(context, &column, fields.len())
                    .map_err(|error| self.misshapen(error))?,
            ),
        };
        // The fields some row writes, each read and spelled as the first row to write it does, and beside each row what it writes at each.
        let mut fields = BTreeMap::new();
        let mut written = Vec::with_capacity(rows.len());
        for (apart, line) in rows {
            let mut cells = BTreeMap::new();
            if let Some((apart, mut place)) = apart {
                if let Fields::Tuple(patterns) = apart {
                    held_to_labels(patterns, &held.reduced)?;
                }
                for (index, (read, spelled, pattern)) in
                    parts(context, apart)?.into_iter().enumerate()
                {
                    let at = read.place(index);
                    if let Read::Slot(structure, slot) = read {
                        context.exposes(structure, slot, labelled_at(apart, index));
                    }
                    fields.entry(at).or_insert((read, spelled));
                    cells.insert(at, (Shape::of(pattern), place));
                    place += pattern.binders();
                }
                // What each stated label names, at the row's own place for it. A bare name is the binder it writes as well, which is what an editor is answered there.
                if let Fields::Struct {
                    structure: Mention::Declaration(structure),
                    fields,
                    ..
                } = apart
                {
                    for (_, label, _) in fields {
                        if let Some(label) = label.stated() {
                            context.resolved_label(label, *structure);
                        }
                    }
                }
            }
            written.push((cells, line));
        }
        // A structure no row reads a field of is taken apart all the same.
        if fields.is_empty()
            && let Fields::Struct {
                structure: Mention::Declaration(structure),
                ..
            } = first
        {
            context.takes_apart(*structure, column.term.extent());
        }

        let flattened = written
            .into_iter()
            .map(|(mut cells, mut line)| {
                let mut taken: Vec<Cell<'m>> = fields.keys().map(|at| cells.remove(at)).collect();
                taken.append(&mut line.cells);
                line.cells = taken;

                line
            })
            .collect::<Vec<_>>();

        let places = self.parts(fields.len());
        let mut projections = Vec::with_capacity(fields.len() + rest.len());
        for ((at, (read, _)), seen) in fields.iter().zip(&places) {
            let (term, typed) = match read.of(&column.term, *at) {
                // A term of its own, which may read anything: inferred where it is read.
                Taken::Own(term) => (term, None),
                // Typed off the column's elaboration, which its hold has in hand, so a column taken out of a column taken out of the scrutinee infers no chain of projections again.
                Taken::Projected(term) => {
                    let typed = projected_over(
                        context,
                        &term,
                        held.term.clone(),
                        [&held.written, &held.reduced],
                    )
                    .expect("a field read out of a column by its slot, label or place is a projection of it")?;

                    (term, Some(typed))
                }
            };
            projections.push(Column {
                term,
                typed,
                seen: *seen,
            });
        }
        projections.extend(rest);
        self.seen[column.seen] = Seen::Fields(
            head,
            fields
                .into_values()
                .map(|(_, spelled)| spelled)
                .zip(places)
                .collect(),
        );

        let compiled = recurse(|| self.columns(context, projections, flattened, at));
        self.seen[column.seen] = Seen::Any;

        compiled
    }

    /// A row with every column read, as the term it comes to where it stands: its body over what its binders stand for, under the binders bound ahead of it.
    fn body_of(&self, context: &mut Context, line: Line<'m>) -> Lowered {
        let values = line
            .taken
            .iter()
            .map(|value| {
                value
                    .as_ref()
                    .expect("a row's every binder is read ahead of its body")
            })
            .collect::<Vec<_>>();
        let body = self.body(line.row).open(&values);

        Self::bound_ahead(context, line.lets, body)
    }

    /// `body` under what a row binds ahead of it: each name to what it stands for, the first outermost.
    fn bound_ahead(
        context: &mut Context,
        lets: Vec<((Free, WrittenPlace), Lowered)>,
        body: Lowered,
    ) -> Lowered {
        lets.into_iter().rev().fold(body, |tail, (name, value)| {
            let hole = Lowered::hole(context.mint_metavar());

            Lowered::let_(&name, hole, value, tail)
        })
    }

    /// A row with guards as what it comes to over `failed`, a binder of what a value takes where one of them fails: each guard a `Bool` match or a match over its value, the row's body past the last, and `failed` wherever one fails — under what the row binds ahead of it, as [`Compiler::body_of`] writes a body. It is checked in place, where the row stands, `failed` assumed at the type the leaf answers ([`Compiler::in_place`]), so the region a `!` sequences in is the match's own: read as a function of `failed`, the row would stand in a function's body, which a `!` may sequence in where the match itself may not.
    fn failing(&mut self, context: &mut Context, line: Line<'m>) -> (Free, Lowered) {
        let failed = context.fresh(None);
        let mut values = line
            .taken
            .iter()
            .map(|value| {
                value
                    .clone()
                    .expect("a row's every binder is read ahead of its guards")
            })
            .collect::<Vec<_>>();
        let passing = self.passing(
            context,
            line.row,
            0,
            &mut values,
            &Lowered::free_var(&failed),
        );

        (failed, Self::bound_ahead(context, line.lets, passing))
    }

    /// `chain`, a row with guards over `failed` ([`Compiler::failing`]), checked at `type_` where `failed` is assumed at it. The type the leaf answers is elaborated already, so it is assumed rather than written in again as an annotation: elaborated a second time, in the match's module, a projection reduction left in it may be private (a sealed concept's method, as `Parse(I, A)` reduces to `Input/Admits` of `I`'s witness).
    fn in_place(
        context: &mut Context,
        failed: &Free,
        chain: &Lowered,
        type_: &Term,
    ) -> Result<Term, Error> {
        let body = context.with_frame(|context| {
            context.assume(failed, type_);
            check(context, chain, type_.clone())
        })?;

        // Materialized before `failed` is replaced, as a function's body is before its binders close over it.
        Ok(zonk_solved_term_metas(context, &body))
    }

    /// The guards of the row at `row` from the one at `index`, with `values` standing for the binders written before it, as the term a value that passed the ones before comes to: the row's body where none is left, and `failed` where this one fails.
    fn passing(
        &mut self,
        context: &mut Context,
        row: usize,
        index: usize,
        values: &mut Vec<Lowered>,
        failed: &Lowered,
    ) -> Lowered {
        let written = self.row(row);
        let Some(guard) = written.guards().get(index) else {
            return opened(written.body(), values);
        };

        match guard {
            LoweredGuard::Holds(condition) => {
                let condition = opened(condition, values);
                let passed = self.passing(context, row, index + 1, values, failed);

                Lowered::bool_match(
                    condition,
                    Lowered::hole(context.mint_metavar()),
                    failed.clone(),
                    passed,
                )
            }
            LoweredGuard::Binds { pattern, value, at } => {
                let value = opened(value, values);
                let first = values.len();
                let names = (first..first + pattern.binders())
                    .map(|place| context.fresh_written(self.labels[row][place].as_ref()))
                    .collect::<Vec<_>>();
                values.extend(names.iter().map(|(name, _)| Lowered::free_var(name)));
                let passed = self.passing(context, row, index + 1, values, failed);
                values.truncate(first);
                // A value the pattern refuses takes the `_`, and learns nothing of the pattern.

                Lowered::matrix(Matrix {
                    head: value,
                    arms: vec![
                        Arm {
                            alternatives: vec![Row::new(
                                pattern.clone(),
                                Vec::new(),
                                Scope::close(
                                    Many(names.len()),
                                    &names.iter().collect::<Vec<_>>(),
                                    passed,
                                ),
                                *at,
                            )],
                        },
                        Arm {
                            alternatives: vec![Row::left_by_a_guard(failed.clone(), *at)],
                        },
                    ],
                })
            }
        }
    }

    /// A guard of the row `line` is, under the binders its pattern writes, opened where the row stands: each binder in place of what it stands for there.
    fn opened_at(guard: &Scope<Many, Lowered, WrittenPlace>, line: &Line<'m>) -> Lowered {
        let values = line
            .taken
            .iter()
            .map(|value| {
                value
                    .clone()
                    .expect("a row's every binder is read ahead of its guards")
            })
            .collect::<Vec<_>>();
        // Each name bound ahead of the row in place of what it stands for: the guard closed over them and opened at their values.
        let (names, bound): (Vec<_>, Vec<_>) =
            line.lets.iter().map(|(name, value)| (name, value)).unzip();

        Scope::close(Many(names.len()), &names, opened(guard, &values)).open(&bound)
    }

    /// The row at `row` elaborated by its own walk beneath `outermost`: its cases entered alone, standing on the frames held where the match is entered.
    fn walk(
        &mut self,
        context: &mut Context,
        row: usize,
        outermost: &Rc<Outermost<'m>>,
    ) -> Result<Walked, Error> {
        let held = self.held.clone();
        let line = self.line(row);
        let columns = vec![self.matrix.head.clone()];

        context.standing_on(&held, |context| {
            self.alone_over(context, outermost, columns, line, None)
        })
    }

    /// The end of a row's own walk, `line` with every column read: its body, under the cases it stated ([`Compiler::alone_over`]).
    fn alone_at_its_end(
        &mut self,
        context: &mut Context,
        outermost: &Rc<Outermost<'m>>,
        line: Line<'m>,
        stated: Option<Expectation>,
    ) -> Result<Walked, Error> {
        // A row that states no case at all is read as the row that cannot fail is: against the type the match stands at.
        let expected = stated.unwrap_or_else(|| self.mode.at(outermost.stands.clone()));
        let mut binders = line.cases.clone();
        // A condition alone is split on here, the row's body its true case, and each leaf the row reaches supplies the false one, read where the condition fails ([`Compiler::guarded`]).
        if line.guarded
            && let [LoweredGuard::Holds(condition)] = self.row(line.row).guards()
        {
            let condition = Self::opened_at(condition, &line);
            let scrutinee = Scrutinee::read(context, &condition)?;
            let goal = Lowered::hole(context.mint_metavar());
            let mode = Mode::Check(expected);
            let leaf = self.body_of(context, line);
            let failed = context.fresh(None);
            binders.push(failed);

            return context.awaiting(|context| {
                let split = BoolSplit::resolve(context, scrutinee, &goal, &mode)?;
                let taken = split.arm(context, true, |context, expected| {
                    let mode = Mode::Check(self.mode.at(expected));
                    elaborate(context, &leaf, mode).map(|(body, _)| body)
                })?;
                let failure = Term::free_var(&failed);
                let (body, _) = split.rebuild(Some(failure), Some(taken.clone()));

                Ok(Walked {
                    binders,
                    body,
                    split: Some((split, taken)),
                })
            });
        }
        // A row with any other guards is read over a binder of what its failures take, which each leaf it reaches supplies.
        if line.guarded {
            let (failed, chain) = self.failing(context, line);
            let body = Self::in_place(context, &failed, &chain, &expected.type_)?;
            binders.push(failed);

            return Ok(Walked {
                binders,
                body,
                split: None,
            });
        }
        let leaf = self.body_of(context, line);
        let (body, _) = elaborate(context, &leaf, Mode::Check(expected))?;

        Ok(Walked {
            binders,
            body,
            split: None,
        })
    }

    /// One step of a row's own walk: `line` alone over `columns`, beneath `outermost`. A name it writes is bound to its column, a tuple or a struct it writes is flattened, and a case it states is entered by the eliminator's own step, with the columns left as the arm; nothing is rebuilt. `stated` is the type the case it stated last is typed at, or nothing where it has stated none yet. Answers the row's body elaborated where every column is read, under the binders of the cases it stated, and after them the binder of what its guards' failures take where it has guards.
    fn alone_over(
        &mut self,
        context: &mut Context,
        outermost: &Rc<Outermost<'m>>,
        mut columns: Vec<Lowered>,
        mut line: Line<'m>,
        stated: Option<Expectation>,
    ) -> Result<Walked, Error> {
        if columns.is_empty() {
            return self.typed_for(context, line.row, |compiler, context| {
                compiler.alone_at_its_end(context, outermost, line, stated)
            });
        }

        let column = columns.remove(0);
        let (case, place) = match line.cells.remove(0) {
            // A column the compiler put under a pattern another row wrote, which the row reads as a binder that binds nothing.
            None => {
                return recurse(|| self.alone_over(context, outermost, columns, line, stated));
            }
            Some((Shape::Binder, place)) => {
                self.bind(context, &mut line, place, column);

                return recurse(|| self.alone_over(context, outermost, columns, line, stated));
            }
            Some((Shape::Wildcard(written), _)) => {
                if let WrittenPlace(Some(place)) = written {
                    context.open_column_site(place, &column, None);
                }

                return recurse(|| self.alone_over(context, outermost, columns, line, stated));
            }
            Some((Shape::Apart(Apart::Fields(fields)), mut place)) => {
                let parts = parts(context, fields)?;
                let mut cells = Vec::with_capacity(parts.len() + line.cells.len());
                let mut projections = Vec::with_capacity(parts.len() + columns.len());
                for (index, (read, _, field)) in parts.into_iter().enumerate() {
                    cells.push(Some((Shape::of(field), place)));
                    place += field.binders();
                    projections.push(read.of(&column, index).term());
                }
                cells.append(&mut line.cells);
                line.cells = cells;
                projections.extend(columns);

                return recurse(|| self.alone_over(context, outermost, projections, line, stated));
            }
            Some((Shape::Apart(Apart::Case(case)), place)) => (case, place),
        };

        // The row's first case is the outermost dispatch's where the row writes one there, and is entered by the tree's split, which the walk runs inside. Any other is entered by a split of the row's own, which awaits as a dispatch beneath another does: beneath the case it stated last, or, where it wrote a binder at the outermost dispatch and so states no case of it, against the type the match stands at.
        let (entered, awaits) = match (&stated, &outermost.entries[line.row]) {
            (None, Some(entered)) => (entered.clone(), false),
            _ => {
                let expected = match &stated {
                    Some(expected) => expected.clone(),
                    None => self.mode.at(outermost.stands.clone()),
                };

                (
                    self.own(context, &column, case, line.row, Mode::Check(expected))?,
                    true,
                )
            }
        };

        // What the arm of the row's case comes to: the walk of the columns left, kept apart from the arm the eliminator closes over it.
        let mut walked = None;
        let mut arm = |compiler: &mut Self,
                       context: &mut Context,
                       columns: Vec<Lowered>,
                       line: Line<'m>,
                       expected: Term| {
            let reached = recurse(|| {
                let stated = compiler.mode.at(expected);
                compiler.alone_over(context, outermost, columns, line, Some(stated))
            })?;
            let body = reached.body.clone();
            walked = Some(reached);

            Ok(body)
        };
        // The columns of the parts the row's `cells` take apart, ahead of the columns left, beside the binders the case is entered under ([`Compiler::alone`]).
        let taken_apart = |compiler: &mut Self,
                           context: &mut Context,
                           line: &mut Line<'m>,
                           cells: Vec<Cell<'m>>,
                           columns: Vec<Lowered>| {
            let (binders, slots) = compiler.alone(context, line, cells);
            let mut parts = slots
                .into_iter()
                .map(|slot| Lowered::free_var(&binders[slot]))
                .collect::<Vec<_>>();
            parts.extend(columns);

            (binders, parts)
        };

        match entered {
            Entered::Nominal(split, variant) => {
                let payload = split.payload(context, variant.tag)?;
                if let Some(constructor) = split.constructor(variant.tag) {
                    context.resolved(*variant.at, Resolved::Declaration(constructor));
                }
                let cells = payload_cells(variant, &payload, place)?;
                let (binders, payloads) = taken_apart(self, context, &mut line, cells, columns);

                walk_awaited(context, awaits, |context| {
                    split.arm(
                        context,
                        variant.tag,
                        payload,
                        &binders,
                        |context, expected| arm(self, context, payloads, line, expected),
                    )
                })?;
            }
            Entered::Bool(split, value) => {
                walk_awaited(context, awaits, |context| {
                    split.arm(context, value, |context, expected| {
                        arm(self, context, columns, line, expected)
                    })
                })?;
            }
            Entered::Switch(split, key) => {
                walk_awaited(context, awaits, |context| {
                    split.arm(context, key, |context, expected| {
                        arm(self, context, columns, line, expected)
                    })
                })?;
            }
            Entered::Nat(split, NatCase::Zero) => {
                walk_awaited(context, awaits, |context| {
                    split.zero(context, |context, expected| {
                        arm(self, context, columns, line, expected)
                    })
                })?;
            }
            // What is left past one successor is read at the predecessor, as a column of its own: a literal one less, which states no case of the row's, or a successor of a step less.
            Entered::Nat(split, NatCase::Successor(after)) => {
                let cells = vec![Some((after, place))];
                let (binders, parts) = taken_apart(self, context, &mut line, cells, columns);
                let predecessor = binders[0];

                walk_awaited(context, awaits, |context| {
                    split.successor(context, &predecessor, |context, expected| {
                        arm(self, context, parts, line, expected)
                    })
                })?;
            }
            Entered::Sequence(split, SequenceCase::Empty) => {
                walk_awaited(context, awaits, |context| {
                    split.empty(context, |context, expected| {
                        arm(self, context, columns, line, expected)
                    })
                })?;
            }
            Entered::Sequence(split, SequenceCase::Cons(first, after)) => {
                let cells = vec![
                    Some((Shape::of(first), place)),
                    Some((after, place + first.binders())),
                ];
                let (binders, parts) = taken_apart(self, context, &mut line, cells, columns);
                let binders = [binders[0], binders[1]];

                walk_awaited(context, awaits, |context| {
                    split.cons(context, &binders, |context, expected| {
                        arm(self, context, parts, line, expected)
                    })
                })?;
            }
        }

        Ok(walked.expect("the arm of a row's case is its walk"))
    }

    /// The case `case`, which the row at `row` states of `column`, entered by a split of the row's own, read at `mode`. A literal is read as the tree reads its column's: a signed one an integer's key, a numeral at a `Bool` the truth value it realizes as, a `0` written alone induction's zero case where its column is no byte's, and any other a key of a byte's or a natural's dispatch.
    fn own(
        &self,
        context: &mut Context,
        column: &Lowered,
        case: Case<'m>,
        row: usize,
        mode: Mode,
    ) -> Result<Entered<'m>, Error> {
        let scrutinee = Scrutinee::read(context, column)?;
        let goal = Lowered::hole(context.mint_metavar());

        Ok(match case {
            Case::Variant(variant) => {
                let split = NominalSplit::resolve(context, scrutinee, &goal, &mode, false)?;

                Entered::Nominal(Rc::new(split), variant)
            }
            Case::Truth(value) => {
                let split = BoolSplit::resolve(context, scrutinee, &goal, &mode)?;

                Entered::Bool(Rc::new(split), value)
            }
            Case::Run(run) => {
                // A string pattern reads its `Str` through its bytes, as the tree's split does.
                let scrutinee = match run {
                    Run::Str(_) => scrutinee.of_text(context)?,
                    _ => scrutinee,
                };
                let split =
                    SequenceSplit::resolve(context, run.sequence(), scrutinee, &goal, &mode)?;
                let case = match run.split() {
                    None => SequenceCase::Empty,
                    Some((first, after)) => SequenceCase::Cons(first, after),
                };

                Entered::Sequence(Rc::new(split), case)
            }
            Case::Number(Number::Successor(successor)) => {
                let split = NatSplit::resolve(context, scrutinee, &goal, &mode)?;
                let after = Number::Successor(successor).peel();

                Entered::Nat(Rc::new(split), NatCase::Successor(after))
            }
            Case::Number(Number::Literal(literal)) => match literal.key() {
                Key::Signed(key) => {
                    let split =
                        SwitchSplit::resolve(context, scrutinee, IntrinsicHead::Int, &goal, &mode)?;

                    Entered::Switch(Rc::new(split), key.literal())
                }
                Key::Unsigned(value) => {
                    if scrutinee.is_bool() {
                        let realized = realize_truth(literal.written)
                            .map_err(|error| error.at_opt(self.row(row).at().0))?;
                        let Some(truth) = realized else {
                            let written = Number::Literal(literal).written();
                            return Err(
                                self.literal_refused(context, &scrutinee, row, written, None)
                            );
                        };
                        let split = BoolSplit::resolve(context, scrutinee, &goal, &mode)?;

                        return Ok(Entered::Bool(Rc::new(split), truth));
                    }
                    // A `0` written alone is induction's zero case, as a column whose rows write no literal past it reads it; a byte has no successor, so its `0` is a literal's case.
                    let zero = literal.peeled == 0
                        && matches!(literal.written, LoweredNumLit::Number(Numeral::Natural(natural)) if natural.is_zero());
                    if zero && !scrutinee.is_byte() {
                        let split = NatSplit::resolve(context, scrutinee, &goal, &mode)?;

                        return Ok(Entered::Nat(Rc::new(split), NatCase::Zero));
                    }
                    let carrier = match scrutinee.is_byte() {
                        true => IntrinsicHead::Byte,
                        false => IntrinsicHead::Nat,
                    };
                    let scrutinee = dispatched(context, scrutinee);
                    let split = SwitchSplit::resolve(context, scrutinee, carrier, &goal, &mode)?;
                    let key = split.key(value);

                    Entered::Switch(Rc::new(split), key)
                }
            },
        })
    }

    /// A dispatch on the literals the rows write at a column, each a key of `K`'s carrier: a case for each key, and what any other value takes, the rows that write a binder there, typed where each key's test failed. Where no row writes a binder, the value no row writes is refused as one no arm matches; and a literal no key of `K`'s is refused where its row is written.
    fn dispatch<K: DispatchKey>(
        &mut self,
        context: &mut Context,
        mut columns: Vec<Column>,
        rows: Vec<Typed<'m, Literal<'m>>>,
        at: At<'m>,
        scrutinee: Scrutinee,
    ) -> Result<(Term, Term), Error> {
        let column = columns.remove(0);
        let rest = columns;
        let mut keyed = Vec::with_capacity(rows.len());
        for (written, line) in rows {
            let written = match written {
                None => None,
                Some((literal, place)) => match K::of(literal) {
                    Some(key) => Some(((key, literal), place)),
                    None => {
                        let written = Number::Literal(literal).written();

                        return Err(
                            self.literal_refused(context, &scrutinee, line.row, written, None)
                        );
                    }
                },
            };
            keyed.push((written, line));
        }
        // A group for each key, and each case as its first row writes it.
        let mut groups: BTreeMap<K, Vec<Line<'m>>> = BTreeMap::new();
        let mut spelled = BTreeMap::new();
        let mut passed = BTreeMap::new();
        for (written, _) in &keyed {
            if let Some(((key, literal), _)) = written {
                groups.entry(key.clone()).or_default();
                let place = passed.len();
                passed
                    .entry(key.clone())
                    .or_insert_with(|| (place, as_written(key, *literal), key.literal()));
                spelled
                    .entry(key.clone())
                    .or_insert_with(|| key.spelled(*literal));
            }
        }
        let reached = self.reached(&keyed, |(key, _)| Some(key.clone()), groups.len() + 1);
        self.strayed(&reached);
        let stated = keyed
            .iter()
            .filter_map(|(written, line)| {
                written
                    .as_ref()
                    .map(|((key, _), _)| (line.row, key.literal()))
            })
            .collect::<Vec<_>>();
        let mut others = Vec::new();
        for (written, line) in keyed {
            match written {
                Some(((key, _), _)) => groups
                    .get_mut(&key)
                    .expect("a group stands for each key a row writes")
                    .push(line),
                None => {
                    for group in groups.values_mut() {
                        group.push(line.clone());
                    }
                    others.push(line);
                }
            }
        }
        // Where no row writes a binder, what any other value takes is a leaf no row reaches, which its report names by the value no row writes.
        let unreached = others
            .is_empty()
            .then(|| K::missing(context, &scrutinee, |key| groups.contains_key(key)));

        let scrutinee = K::viewed(context, scrutinee).uncovered(others.is_empty());
        let goal = Lowered::hole(context.mint_metavar());
        let mode = at.mode();

        context.awaiting(|context| {
            let split = Rc::new(SwitchSplit::resolve(
                context,
                scrutinee,
                K::CARRIER,
                &goal,
                &mode,
            )?);
            let outermost = self.outermost(&at, split.result_type(), || {
                stated
                    .into_iter()
                    .map(|(row, key)| (row, Entered::Switch(Rc::clone(&split), key)))
                    .collect()
            });

            let mut cases = Vec::with_capacity(groups.len());
            for (value, group) in groups {
                self.seen[column.seen] = Seen::Leaf(spelled[&value].clone());
                let arm = split.arm(context, value.literal(), |context, expected| {
                    let at = self.beneath(&outermost, expected);
                    self.case(context, rest.clone(), group, at)
                })?;
                cases.push((value, arm));
            }
            self.seen[column.seen] = unreached.unwrap_or(Seen::Any);
            let keys = K::keys(
                Keyed::new(cases)
                    .expect("a dispatch's keys are its groups', one at least, ascending"),
            );
            let passed = passed
                .into_values()
                .map(|(place, key, tested)| Passed {
                    subject: split.subject().clone(),
                    key,
                    tested,
                    place,
                })
                .collect::<Vec<_>>();
            let default = match others.is_empty() && split.taken(&keys).is_some() {
                true => None,
                false => Some(split.default(context, &keys, &passed, |context, expected| {
                    let at = self.beneath(&outermost, expected);
                    self.case(context, rest, others, at)
                })?),
            };
            self.seen[column.seen] = Seen::Any;
            let (rebuilt, type_) = split.rebuild(keys, default);

            self.settled(context, &at, rebuilt, type_)
        })
    }

    /// The body of the row at `row`, under its binders.
    fn body(&self, row: usize) -> &'m Scope<Many, Lowered, WrittenPlace> {
        self.row(row).body()
    }

    /// A fresh local for the binder at `place` of the row `line` is, under the label the row wrote it with: the payload of a case, which no `let` binds.
    fn name(&self, context: &mut Context, line: &Line<'m>, place: usize) -> Free {
        let label = self.labels[line.row][place].as_ref();
        context.note_pattern_site(written_place(label));

        context.fresh_from(label)
    }

    /// A name a row writes at a column the tree reads, bound to the column. The row that cannot fail is read apart, once the rows before it are ([`Compiler::unfailing`]), so nothing is bound for it here.
    fn named(&self, context: &mut Context, line: &mut Line<'m>, place: usize, value: Lowered) {
        if self
            .fallthrough
            .as_ref()
            .is_some_and(|fallthrough| fallthrough.row == line.row)
        {
            return;
        }

        self.bind(context, line, place, value);
    }

    /// Bind the binder at `place` to `value` ahead of the row's body.
    fn bind(&self, context: &mut Context, line: &mut Line<'m>, place: usize, value: Lowered) {
        let label = self.labels[line.row][place].as_ref();
        let name = context.fresh_written(label);
        // The `let` it is bound by is the matrix's, and a pattern's binder a slot, which a lint asks only whether it binds `{}`.
        context.note_pattern_site(written_place(label));
        line.taken[place] = Some(Lowered::free_var(&name.0));
        line.lets.push((name, value));
    }
}

/// A case of a row's own walk entered as a term that awaits where the tree's dispatch of it does: beneath a dispatch it completes where its arm is read, and the outermost is the matrix's own, which the walk runs inside ([`Compiler::alone_over`]).
fn walk_awaited<R>(
    context: &mut Context,
    awaits: bool,
    enter: impl FnOnce(&mut Context) -> Result<R, Error>,
) -> Result<R, Error> {
    match awaits {
        true => context.awaiting(enter),
        false => enter(context),
    }
}

/// The labels of a row's binders, off its body's scope.
fn labels(row: &Row) -> Vec<Option<Label<WrittenPlace>>> {
    row.body().label_iter().map(Option::<&_>::copied).collect()
}

/// `scope`, a row's guard or body under the binders written before it, opened at `values`.
fn opened(scope: &Scope<Many, Lowered, WrittenPlace>, values: &[Lowered]) -> Lowered {
    scope.open(&values.iter().collect::<Vec<_>>())
}

/// A column held to the shape a row takes it apart by ([`held_to_structure`], [`held_to_tuple`]): what it is elaborated to, its type as written, and that type reduced where the column is read.
struct Held {
    term: Term,
    written: Term,
    reduced: Term,
}

/// `column`'s term elaborated beside its type as written: the pair it carries where the column it was taken out of gave one ([`Column::typed`]), and otherwise its term inferred, here.
fn elaborated_column(context: &mut Context, column: &Column) -> Result<(Term, Term), Error> {
    match &column.typed {
        Some(typed) => Ok(typed.clone()),
        None => elaborate(context, &column.term, Mode::Infer),
    }
}

/// Whether a pattern that writes `literal` takes a value of `type_`, a type reduced, apart, as the refusal of one tells its reader ([`Error::MatrixLiteralColumn`]): `carriers` are the structures a text and a character are ([`literal_carriers`]).
fn literal_takes(literal: WrittenLiteral, type_: &Subterm, carriers: [Global; 2]) -> bool {
    let [text, character] = carriers;
    match (literal, type_) {
        (
            WrittenLiteral::Numeral | WrittenLiteral::Successor | WrittenLiteral::Character,
            Subterm::Intrinsic(Intrinsic::NatType),
        )
        | (
            WrittenLiteral::Numeral | WrittenLiteral::Character,
            Subterm::Intrinsic(Intrinsic::ByteType),
        )
        | (WrittenLiteral::Numeral, Subterm::Intrinsic(Intrinsic::BoolType))
        | (WrittenLiteral::Signed, Subterm::Intrinsic(Intrinsic::IntType)) => true,
        (WrittenLiteral::String, Subterm::StructType(type_)) => type_.name == text,
        (WrittenLiteral::Character, Subterm::StructType(type_)) => type_.name == character,
        _ => false,
    }
}

/// The type of `column`, elaborated to `term` at `inferred`, reduced where a pattern of the one type `named` is held to it. Where nothing has said what that type is ([`undetermined_type`]), the pattern says it, as an annotation there would: `()` is `{}`'s pattern and no other's, and a structure's of no parameter names the one type it is. So it is asked only where the match was refused for its type, and no type anything else states is held to it here.
fn stated(
    context: &mut Context,
    column: &Column,
    [term, inferred]: [&Term; 2],
    used: TypedUse,
    named: Lowered,
) -> Result<Term, Error> {
    let type_ = reduce_with(context, inferred)?;
    if undetermined_type(context, term, &type_, used).is_none() {
        return Ok(type_);
    }
    let (named, _) = elaborate(context, &named, Mode::Infer)?;
    expect(context, &column.term, inferred, &named)?;

    reduce_with(context, inferred)
}

/// Hold a struct pattern's head, written `head` and resolved to `structure`, to the structure the type of `column` is, refusing it where that structure's representation is closed here: a pattern that takes a structure apart opens its representation whether or not it reads a field, as a match of a family does, and is refused before its fields are counted.
fn held_to_structure(
    context: &mut Context,
    column: &Column,
    head: &str,
    structure: &Mention,
) -> Result<Held, Error> {
    // A head that names nothing is reported as the name it is, by the reason the lowering filed for it.
    let structure = match structure {
        Mention::Declaration(structure) => structure,
        Mention::Local(unbound) => return Err(context.unbound_variable(Term::free_var(unbound))),
    };

    let (term, written) = elaborated_column(context, column)?;
    let used = TypedUse::Structure(head.to_string());
    // A structure of any parameter is as many types as it takes arguments, and its pattern says none of them.
    let one = context
        .struct_decl(structure)
        .is_some_and(|declaration| declaration.param_count() == 0);
    let type_ = match one {
        true => {
            let named = Lowered::struct_type(*structure, Vec::<Lowered>::new());
            stated(context, column, [&term, &written], used.clone(), named)?
        }
        false => reduce_with(context, &written)?,
    };
    match &*type_ {
        Subterm::StructType(StructType { name, .. }) if name == structure => {
            let name = *name;
            let Some(declaration) = context.struct_decl(&name) else {
                return Err(Error::unknown_declaration(name));
            };
            if context.closed_representation(&name, declaration.rep_public) {
                return Err(Error::private_representation(name));
            }

            Ok(Held {
                term,
                written,
                reduced: type_,
            })
        }
        _ => {
            let (head, structure) = (head.to_string(), *structure);
            if let Some(undetermined) = undetermined_type(context, &term, &type_, used) {
                return Err(undetermined);
            }

            Err(refused_scrutinee(
                context,
                [&term, &written, &type_],
                move |type_| matches!(type_, Subterm::StructType(type_) if type_.name == structure),
                move |written, reduced| Error::MatrixStructHead {
                    head,
                    scrutinee: Box::new(written.into()),
                    reduced: Box::new(reduced.into()),
                },
            ))
        }
    }
}

/// Hold a tuple pattern of `written` fields to the tuple the type of `column` is, which has as many: a tuple's arity is part of its type, so a pattern narrower than its tuple would drop a field no reader sees dropped, and `()` matches the value of `{}` alone.
fn held_to_tuple(context: &mut Context, column: &Column, written: usize) -> Result<Held, Error> {
    let (term, inferred) = elaborated_column(context, column)?;
    let used = TypedUse::Tuple(written);
    // Only the pattern of no field is the pattern of one type.
    let type_ = match written {
        0 => {
            let unit = Lowered::tuple_type_unit();
            stated(context, column, [&term, &inferred], used.clone(), unit)?
        }
        _ => reduce_with(context, &inferred)?,
    };
    match &*type_ {
        Subterm::TupleType(TupleType { telescope }) if telescope.len() == written => Ok(Held {
            term,
            written: inferred,
            reduced: type_,
        }),
        _ => {
            if let Some(undetermined) = undetermined_type(context, &term, &type_, used) {
                return Err(undetermined);
            }

            let fields = fields_read_here(context, &type_);
            Err(refused_scrutinee(
                context,
                [&term, &inferred, &type_],
                move |type_| matches!(type_, Subterm::TupleType(type_) if type_.telescope.len() == written),
                move |scrutinee, reduced| Error::MatrixTupleArity {
                    written,
                    fields,
                    scrutinee: Box::new(scrutinee.into()),
                    reduced: Box::new(reduced.into()),
                },
            ))
        }
    }
}

/// Hold each label the tuple pattern of `fields` writes to the label the tuple `type_` has at its place, as a literal's is held.
fn held_to_labels(fields: &[(Option<FieldLabel>, Subpattern)], type_: &Term) -> Result<(), Error> {
    let Subterm::TupleType(TupleType { telescope }) = &**type_ else {
        unreachable!("a tuple pattern's column is held to a tuple before its labels are");
    };
    for (position, ((label, _), expected)) in fields.iter().zip(telescope.labels()).enumerate() {
        if let Some(label) = label.as_deref()
            && label != expected
        {
            return Err(Error::tuple_field_name_mismatch(
                label.to_string(),
                expected.to_string(),
                position,
            ));
        }
    }

    Ok(())
}

/// How a field a row's tuple or struct pattern writes is read out of a value of its shape: a tuple's by the label it is written with, or its place among the fields written, and a structure's by the slot of its fields it reads.
#[derive(Clone, Copy, PartialEq)]
enum Read<'m> {
    Tuple(Option<&'m str>),
    Slot(Global, usize),
}

impl Read<'_> {
    /// The place this reads among the fields of the value, `index` being its own among the fields written: a structure's slot, and a tuple's as it is written, since a tuple pattern writes every field.
    fn place(self, index: usize) -> usize {
        match self {
            Read::Tuple(_) => index,
            Read::Slot(_, slot) => slot,
        }
    }

    /// The field this reads out of `value`, at `index` among the fields written.
    fn of(self, value: &Lowered, index: usize) -> Taken {
        match self {
            Read::Tuple(label) => projection(value, label, index),
            Read::Slot(structure, slot) => {
                Taken::Projected(Lowered::proj_struct(value.clone(), structure, slot))
            }
        }
    }
}

/// A field read out of a value ([`Read::of`]): the term a tuple written in place holds there, a term of its own, or a projection of the value.
enum Taken {
    Own(Lowered),
    Projected(Lowered),
}

impl Taken {
    /// The term the field is read as, whichever it is.
    fn term(self) -> Lowered {
        match self {
            Taken::Own(term) | Taken::Projected(term) => term,
        }
    }
}

/// Each field `fields` writes, beside how it is read out of a value of its shape and how a report spells it: a tuple's by its label or its place, and a structure's by the slot of its fields it reads ([`placed_members`]), or as written where its head is a local, which [`held_to_structure`] refuses where its column is read. A head that names a declaration is held to a structure before its fields are read, so one with no record of a structure is a stop.
fn parts<'m>(
    context: &Context,
    fields: Fields<'m>,
) -> Result<Vec<(Read<'m>, String, &'m LoweredPattern)>, Error> {
    let spelled = |mark: Plicity, label: Option<&str>| match (mark, label) {
        (Plicity::Explicit, None) => String::new(),
        (Plicity::Explicit, Some(label)) => format!("{label} = "),
        (_, None) => "@".to_string(),
        (_, Some(label)) => format!("@{label} = "),
    };
    match fields {
        Fields::Tuple(fields) => Ok(fields
            .iter()
            .map(|(label, field)| {
                let label = label.as_deref();
                (
                    Read::Tuple(label),
                    spelled(Plicity::Explicit, label),
                    &**field,
                )
            })
            .collect()),
        Fields::Struct {
            structure, fields, ..
        } => {
            let declared = match structure {
                Mention::Declaration(name) => Some((
                    *name,
                    context.struct_decl(name).expect(
                        "a pattern's head is held to a structure before its fields are read",
                    ),
                )),
                Mention::Local(_) => None,
            };
            let reads = match declared {
                Some((name, declaration)) => {
                    let telescope = declaration.fields();
                    let written = fields
                        .iter()
                        .map(|(mark, label, _)| (*mark, label, None))
                        .collect::<Vec<_>>();
                    let labels = telescope.labels();
                    // A field is spelled by the name it is declared under, which the one plain field of a structure may not have.
                    placed_members(&name, record_keyword(context, &name), telescope, &written)?
                        .into_iter()
                        .map(|slot| {
                            let label = Some(labels[slot]).filter(|label| !label.is_empty());
                            (Read::Slot(name, slot), label.map(str::to_string))
                        })
                        .collect()
                }
                None => fields
                    .iter()
                    .map(|(_, label, _)| {
                        let label = label.named().map(|label| label.as_str());
                        (Read::Tuple(label), label.map(str::to_string))
                    })
                    .collect::<Vec<_>>(),
            };
            Ok(reads
                .into_iter()
                .zip(fields)
                .map(|((read, label), (mark, _, field))| {
                    (read, spelled(*mark, label.as_deref()), &**field)
                })
                .collect())
        }
    }
}

/// Where the label of the field at `index` among `fields` is written, where it is written with one.
fn labelled_at(fields: Fields<'_>, index: usize) -> Option<Extent> {
    let label = match fields {
        Fields::Tuple(fields) => fields[index].0.as_ref(),
        Fields::Struct { fields, .. } => fields[index].1.named(),
    };

    label.and_then(|label| label.at.0)
}

/// The field of `value` a pattern reads: by its label where it is written with one, and by its position.
///
/// A tuple literal's field is the term written there, so a match over `(a, b)` reads `a` and `b` themselves: an arm that states a case of one refines it as an arm of a match on it alone does, where a projection of the literal is a term no variable stands for.
fn projection(value: &Lowered, label: Option<&str>, index: usize) -> Taken {
    if let Some(TupleLiteral { fields, names }) = tuple_literal(value) {
        let at = match label {
            Some(label) => names.iter().position(|name| name.as_deref() == Some(label)),
            None => Some(index),
        };
        if let Some(field) = at.and_then(|at| fields.get(at)) {
            return Taken::Own(field.clone());
        }
    }

    Taken::Projected(match label {
        Some(label) => Lowered::proj_label(value.clone(), label.to_string()),
        None => Lowered::proj_position(value.clone(), index),
    })
}

/// What a row writes for each payload of the case `variant` writes, whose patterns begin at the place `first` among its binders: its patterns met with the payloads by its own marks.
fn payload_cells<'m>(
    variant: Variant<'m>,
    payload: &Telescope<Vec<Term>>,
    first: usize,
) -> Result<Vec<Cell<'m>>, Error> {
    let args = variant.args;
    let marks = args.iter().map(|(plicity, _)| *plicity).collect::<Vec<_>>();
    let fills = payload_fills(variant.tag, payload, &marks)?;

    let mut places = Vec::with_capacity(args.len());
    let mut place = first;
    for (_, pattern) in args {
        places.push(place);
        place += pattern.binders();
    }

    Ok(fills
        .into_iter()
        .map(|fill| fill.map(|member| (Shape::of(&args[member].1), places[member])))
        .collect())
}

/// What the facts of an arm show of whether a value takes it ([`refuted_arm`]).
pub enum Refuted {
    /// That none does, told of the arm or of one alternative of it.
    Shown(RuledOut),
    /// Nothing.
    NotShown,
    /// The search was cut short.
    CutShort,
}

/// Whether the facts of the innermost arm a reader wrote among `frames`, which the right side of an operator is none, are shown to refute one another, so that a match without the arm asks for none: the question a leaf no arm reaches asks ([`Compiler::unreached`]), put where the arm stands, so nothing that a function within it takes is a fact of it. Nothing is shown where there is no arm among them. A budget spent asking is handed up, and nothing else is.
///
/// **What the facts refute under one alternative of several they refute of that alternative.** A body is typed for each apart, so the others are left to be taken, and nothing is said of the arm. Of an arm inside such a body nothing is shown at all: under another alternative a value may take it.
pub fn refuted_arm(context: &mut Context, frames: &HeldFrames) -> Result<Refuted, Error> {
    let written = |(arm, ..): &(HeldFrames, Term, Term)| arm.right_side_of().is_none();
    let Some((arm, ..)) = frames.arms().into_iter().find(written) else {
        return Ok(Refuted::NotShown);
    };
    let told = frames.ruled_out(&arm);
    if told.under_one {
        return Ok(Refuted::NotShown);
    }

    let asked = context.standing_alone_on(&arm, |context| {
        context.asking(|context| {
            let (bound, reduced) = empty(context)?;

            Ok(match entail(context, &bound, &reduced)? {
                Entailed::Proved(_) => Refuted::Shown(told),
                Entailed::Refused(refusal) if refusal.is_cut_short() => Refuted::CutShort,
                Entailed::Refused(_) => Refuted::NotShown,
            })
        })
    });

    // Refused by anything but the budget, the question shows nothing: `False` is not to be named there, or something the scope holds is not settled.
    Ok(asked.probed()?.unwrap_or(Refuted::NotShown))
}

/// The empty proposition a contradiction proves, as it is referenced and as it reduces.
fn empty(context: &mut Context) -> Result<(Term, Term), Error> {
    let empty = Global::Authored(context.syntax().proof.false_type.authored());
    let (stated, _) =
        reference(context, empty, None)?.ok_or_else(|| context.unbound_name(empty))?;
    let reduced = reduce_with(context, &stated)?;

    Ok((stated, reduced))
}

/// `proof`, a proof of `bound`, as a program asks for one: the call of the library's door to the procedure, `prove(@False)`, which a report writes without the proof wherever the procedure proves it again. The bare proof where no proof may name the door: in `/sys`, and in the prover's vocabulary with what it reads, elaborated before the unit's lemmas are on offer.
fn asked_for(context: &mut Context, bound: &Term, proof: Term) -> Result<Term, Error> {
    let door = Global::Authored(context.syntax().entailment.prove.authored());
    if !context.proof_may_apply(&door) {
        return Ok(proof);
    }
    let (head, _) = reference(context, door, None)?.ok_or_else(|| context.unbound_name(door))?;

    Ok(Term::apply_marked(
        head,
        [
            (Plicity::Implicit, bound.clone()),
            (Plicity::Implicit, proof),
        ],
    ))
}

/// How many dispatches a pattern is refuted at: one for each constructor and each carrier leaf it writes, at any depth. A pattern refuted at none takes nothing apart that could fail.
fn refutations(pattern: &LoweredPattern) -> usize {
    recurse(|| match pattern {
        LoweredPattern::Binder | LoweredPattern::Wildcard(_) => 0,
        LoweredPattern::Variant { args, .. } => {
            1 + args.iter().map(|(_, arg)| refutations(arg)).sum::<usize>()
        }
        LoweredPattern::Tuple(fields) => fields.iter().map(|(_, field)| refutations(field)).sum(),
        LoweredPattern::Struct { fields, .. } => {
            fields.iter().map(|(_, _, field)| refutations(field)).sum()
        }
        LoweredPattern::Bool(_) | LoweredPattern::Succ { .. } | LoweredPattern::Literal(_) => 1,
        // A split for each byte, and one for the end.
        LoweredPattern::Str(value) => value.len() + 1,
        // A split for each element, and one for a closed run's end.
        LoweredPattern::List(elements) | LoweredPattern::Bytes(elements) => {
            let ends = match elements {
                LoweredElements::Closed(_) => 1,
                LoweredElements::Open { .. } => 0,
            };

            ends + elements
                .elements()
                .map(|element| 1 + refutations(element))
                .sum::<usize>()
        }
    })
}

/// Each payload a constructor pattern writes, beside where it stands: a plain one by how many plain ones are written ahead of it, and a hidden one by that and by how many hidden ones are written ahead of it since the last plain one. A payload two rows write is at one place in both, whichever hidden payloads either leaves out.
fn payload_places(
    args: &[(Plicity, Subpattern)],
) -> impl Iterator<Item = ((usize, Option<usize>), &LoweredPattern)> {
    let mut plain = 0;
    let mut hidden = 0;

    args.iter().map(move |(plicity, pattern)| {
        let place = match plicity {
            Plicity::Explicit => {
                plain += 1;
                hidden = 0;

                (plain - 1, None)
            }
            Plicity::Implicit | Plicity::Witness => {
                hidden += 1;

                (plain, Some(hidden - 1))
            }
        };

        (place, &**pattern)
    })
}

/// Whether every value `this` matches is one `that` matches: `this` is a case of `that`. Two rows that reach one leaf agree wherever both write a case, so what is asked is whether `that` writes a case anywhere `this` writes a binder.
fn instance(context: &Context, this: &LoweredPattern, that: &LoweredPattern) -> bool {
    recurse(|| match (this, that) {
        (_, LoweredPattern::Binder | LoweredPattern::Wildcard(_)) => true,
        (LoweredPattern::Binder | LoweredPattern::Wildcard(_), that) => refutations(that) == 0,
        (
            LoweredPattern::Variant { tag, args, .. },
            LoweredPattern::Variant {
                tag: other_tag,
                args: others,
                ..
            },
        ) => {
            // A hidden payload one row writes and another leaves out is a binder where it is left out.
            let written = payload_places(args).collect::<BTreeMap<_, _>>();

            tag == other_tag
                && payload_places(others).all(|(place, other)| match written.get(&place) {
                    Some(pattern) => instance(context, pattern, other),
                    None => instance(context, &LoweredPattern::WILDCARD, other),
                })
        }
        (LoweredPattern::Tuple(fields), LoweredPattern::Tuple(others)) => fields
            .iter()
            .zip(others)
            .all(|((_, field), (_, other))| instance(context, field, other)),
        // A field one row reads and another leaves out is a binder where it is left out: the two read the value's fields by slot.
        (
            LoweredPattern::Struct {
                head,
                structure,
                fields,
            },
            LoweredPattern::Struct {
                head: other_head,
                structure: other_structure,
                fields: others,
            },
        ) => {
            let this = Fields::Struct {
                head,
                structure,
                fields,
            };
            let that = Fields::Struct {
                head: other_head,
                structure: other_structure,
                fields: others,
            };
            let these = parts(context, this)
                .expect("a row's fields were read where its rows were flattened");
            let those = parts(context, that)
                .expect("a row's fields were read where its rows were flattened");
            those.iter().all(|(read, _, other)| {
                let field = these
                    .iter()
                    .find(|(this, ..)| this == read)
                    .map_or(&LoweredPattern::WILDCARD, |(_, _, field)| *field);
                instance(context, field, other)
            })
        }
        (LoweredPattern::Tuple(_) | LoweredPattern::Struct { .. }, _) => false,
        (
            LoweredPattern::List(elements) | LoweredPattern::Bytes(elements),
            LoweredPattern::List(others) | LoweredPattern::Bytes(others),
        ) => {
            // Element by element where both write one; past the end of either, `that` takes what is left only through an open rest of its own.
            let (mut these, mut those) = (elements.elements(), others.elements());
            loop {
                match (these.next(), those.next()) {
                    (Some(element), Some(other)) => {
                        if !instance(context, element, other) {
                            return false;
                        }
                    }
                    (Some(_), None) => return others.rest().is_some(),
                    (None, Some(_)) => return false,
                    (None, None) => return elements.rest().is_none() || others.rest().is_some(),
                }
            }
        }
        _ => true,
    })
}

/// How a run under `sequence` opens.
fn opening(sequence: Sequence) -> &'static str {
    match sequence {
        Sequence::List => "[",
        Sequence::Bytes => "0x[",
    }
}

/// Whether no payload `variant` writes can fail, so it takes every value of the case it names.
fn takes_its_case_whole(variant: &Variant) -> bool {
    variant.args.iter().all(|(_, arg)| refutations(arg) == 0)
}

/// The scrutinee a dispatch on literals reads: a character as its code point, and any other as it stands.
fn dispatched(context: &Context, scrutinee: Scrutinee) -> Scrutinee {
    match scrutinee.is_char(context) {
        true => scrutinee.of_char(context),
        false => scrutinee,
    }
}
