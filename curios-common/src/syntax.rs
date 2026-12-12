//! The shape of the compiler's emitted vocabulary — every name a stage writes into a term it builds, with the values supplied by the crate that owns the source declarations.
//!
//! Every enumeration below opens by destructuring the struct it enumerates: a pattern naming fewer fields than the struct has does not compile, so a slot added to a group is a compile error until it is enumerated — exactly as it is a compile error at every fill site until it is filled.
//!
//! The registry is *shape only*: it names slots, never spellings. `curios-module` fills them (`registry.rs`), and the two stages that emit those names — `curios-module`'s lowering and `curios-elab`'s type-directed features — read the filled registry rather than spelling anything themselves. Why the shape lives below both consumers, and why every enumeration destructures, are `README.md`'s decisions.
//!
//! What a slot may name is the language, by its kind: a syntax form's concept and its method; a concept that holds the forms' laws and a field of it, which the elaborator cites through the witness at the carrier, so no law of `Nat`'s or `Int`'s operators is a slot; a constant of the logic; and a declaration a literal, a test, a report or a derived witness is built of. No slot's type forbids a path, the logic's constants and the types a literal denotes being paths themselves: `curios-prelude`'s build holds each field slot to a field of its concept, as it holds every other slot to a declaration. The theorems named by path are the cases of `Int`'s `abs` ([`IntegerSyntax`]) and the lemmas a derived witness's body applies.

use crate::{InfixOp, Qualifier};

/// One compiler-known name, stated as its module segments.
///
/// Segments rather than a path string, because a consumer needs the *identity*, and building one from `"/std/ops/Monad/bind"` would mean splitting a spelling — the coupling this registry exists to remove. The registry is the site that knows the structure, so the registry states it.
#[derive(Debug, Clone, Copy)]
pub struct SyntaxName {
    segments: &'static [&'static str],
}

impl SyntaxName {
    pub const fn new(segments: &'static [&'static str]) -> Self {
        Self { segments }
    }

    /// The resolved identity this name denotes — what a lowered or synthesized `Var` carries.
    pub fn qualifier(self) -> Qualifier {
        Qualifier::from(self.segments.iter().copied())
    }

    /// The flattened spelling, for diagnostics. Rendering, not parsing: it goes out and never back in.
    pub fn symbol(self) -> String {
        self.qualifier().join()
    }

    /// The final segment — the declaration's own name.
    pub fn last(self) -> &'static str {
        self.segments.last().copied().unwrap_or_default()
    }
}

/// One concept method the compiler dispatches through: the concept's name, and the label of the field within it.
///
/// The label is deliberately not a [`SyntaxName`]. A concept field is a structure field resolved positionally against its declaration, not a global anything can name, so it travels beside the concept it belongs to instead of pretending to be a name of its own — and it is checked differently: presence in the declaration's field list rather than presence in the module's declared names.
#[derive(Debug, Clone, Copy)]
pub struct ConceptField {
    pub concept: SyntaxName,
    pub field: &'static str,
}

/// The compiler-known names, grouped by the surface feature that emits them, and a name more than one feature emits in a group they all read — `eql`, `string`, `proof`, `equality` and `conjunction` — so each name is one slot.
///
/// The crate that owns the corresponding source declarations fills the fields as an exhaustive named struct literal: a new slot is a compile error at every fill site until it is filled, and the fill names each slot, where a positional constructor would let two like-typed slots swap silently past every check. [`SyntaxRegistry::targets`] and [`SyntaxRegistry::concept_fields`] enumerate the whole obligation, which is what lets the prelude build check every slot against the sources rather than trusting them to agree.
#[derive(Debug, Clone, Copy)]
pub struct SyntaxRegistry {
    pub roots: RootSyntax,
    pub option: OptionSyntax,
    pub monad: MonadSyntax,
    pub lift: LiftSyntax,
    pub operator: OperatorSyntax,
    pub eql: EqlSyntax,
    pub number: NumberSyntax,
    pub character: CharacterSyntax,
    pub string: StringSyntax,
    pub proof: ProofSyntax,
    pub equality: EqualitySyntax,
    pub conjunction: ConjunctionSyntax,
    pub test: TestSyntax,
    pub program: ProgramSyntax,
    pub report: ReportSyntax,
    pub derivations: DerivationSyntax,
    pub entailment: EntailmentSyntax,
}

impl SyntaxRegistry {
    /// Every registered name, for the prelude build's presence check. The operator concepts appear once per method that dispatches through them, so `/std/ops/Ord/Ord` recurs — a duplicate costs a redundant assertion and nothing else.
    ///
    /// Each group answers for its own slots instead of having them reached through from here, so that the exhaustive pattern sits in the same scope as the fields it has to keep up with.
    pub fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let rows = self
            .derivation_rows()
            .flat_map(Derivation::targets)
            .collect::<Vec<_>>();
        // No root is a target: a root is a prefix, and no declaration stands at one.
        let Self {
            roots: _,
            option,
            monad,
            lift,
            operator,
            eql,
            number,
            character,
            string,
            proof,
            equality,
            conjunction,
            test,
            program,
            report,
            derivations: _,
            entailment,
        } = self;

        option
            .targets()
            .chain(monad.targets())
            .chain(lift.targets())
            .chain(operator.targets())
            .chain(eql.targets())
            .chain(number.targets())
            .chain(character.targets())
            .chain(string.targets())
            .chain(proof.targets())
            .chain(equality.targets())
            .chain(conjunction.targets())
            .chain(test.targets())
            .chain(program.targets())
            .chain(report.targets())
            .chain(rows)
            .chain(entailment.targets(equality, conjunction, eql))
    }

    /// Every registered concept method, for the prelude build's field check. A concept can exist under the registered name and still not declare the field the compiler projects, which is the drift a presence check alone cannot see.
    ///
    /// Only eight groups hold concept methods; the other nine are bound and discarded rather than elided with `..`, so a group added with methods of its own cannot quietly miss this check.
    pub fn concept_fields(self) -> impl Iterator<Item = ConceptField> {
        let rows = self
            .derivation_rows()
            .flat_map(Derivation::concept_fields)
            .collect::<Vec<_>>();
        let Self {
            roots: _,
            option: _,
            monad,
            lift,
            operator,
            eql,
            number,
            character: _,
            string: _,
            proof: _,
            equality: _,
            conjunction: _,
            test: _,
            program,
            report: _,
            derivations: _,
            entailment,
        } = self;

        operator
            .concept_fields()
            .chain(eql.concept_fields())
            .chain([number.number])
            .chain([monad.bind])
            .chain([lift.lift])
            .chain([program.execute])
            .chain(rows)
            .chain(entailment.concept_fields())
    }

    /// The method `op` dispatches through, and how it reads it: `!=` is the negation of `Eql`'s `eql`, so a witness states equality once and `a != b` cannot disagree with `a == b`; and `a > b` and `a >= b` are `b < a` and `b <= a`, so an order states `lt` and `le` alone.
    pub const fn operator_method(self, op: InfixOp) -> OperatorMethod {
        let operator = self.operator;
        let (method, form) = match op {
            InfixOp::Add => (operator.add, MethodForm::Direct),
            InfixOp::Sub => (operator.sub, MethodForm::Direct),
            InfixOp::Mul => (operator.mul, MethodForm::Direct),
            InfixOp::Div => (operator.div, MethodForm::Direct),
            InfixOp::Rem => (operator.rem, MethodForm::Direct),
            InfixOp::Eql => (self.eql.eql, MethodForm::Direct),
            InfixOp::Neq => (self.eql.eql, MethodForm::Negated),
            InfixOp::Lt => (operator.lt, MethodForm::Direct),
            InfixOp::Gt => (operator.lt, MethodForm::Swapped),
            InfixOp::Le => (operator.le, MethodForm::Direct),
            InfixOp::Ge => (operator.le, MethodForm::Swapped),
            InfixOp::And => (operator.and, MethodForm::Direct),
            InfixOp::Or => (operator.or, MethodForm::Direct),
        };
        OperatorMethod { method, form }
    }

    /// The operator that reads `concept`'s `field` as it stands, for folding an elaborated projection back to operator syntax in a report: [`SyntaxRegistry::operator_method`]'s reverse at [`MethodForm::Direct`], since a form that negates is folded from the negation around the projection.
    pub fn operator_for(self, concept: &Qualifier, field: &str) -> Option<InfixOp> {
        InfixOp::ALL.into_iter().find(|op| {
            let OperatorMethod { method, form } = self.operator_method(*op);
            form == MethodForm::Direct
                && method.concept.qualifier() == *concept
                && method.field == field
        })
    }

    /// Every derivation's row, for the concept lookup and the references a derived witness makes: `Eql`'s and its laws' are one group, [`SyntaxRegistry::eql`], and the others are [`DerivationSyntax`]'s. Destructures it, so a row added and not yielded here does not compile. Each row is borrowed, so the tag is a reference whatever its row's size.
    pub fn derivation_rows(&self) -> impl Iterator<Item = Derivation<'_>> {
        let DerivationSyntax {
            spell,
            cmp,
            ord,
            hash,
            key,
        } = &self.derivations;

        [
            Derivation::Spell(spell),
            Derivation::Eql(&self.eql),
            Derivation::EqlLawful(&self.eql),
            Derivation::Cmp(cmp),
            Derivation::Ord(ord),
            Derivation::OrdLawful(ord),
            Derivation::Hash(hash),
            Derivation::Key(key),
        ]
        .into_iter()
    }
}

/// The roots the registry's names lie under, each by the one word it is mounted at: `/sys`, the compiler's own; `/std`, the standard library; and `/test`, the runner's half of a test program, which a test compilation alone links. Every name of the fill opens with one of them, which the prelude's build holds, and a reader asking where a root is mounted reads it here rather than spelling it.
#[derive(Debug, Clone, Copy)]
pub struct RootSyntax {
    pub sys: &'static str,
    pub std: &'static str,
    pub test: &'static str,
}

/// The ordinary optional family and its constructors, in declaration order.
#[derive(Debug, Clone, Copy)]
pub struct OptionSyntax {
    pub family: SyntaxName,
    pub some: SyntaxName,
    pub none: SyntaxName,
}

impl OptionSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self { family, some, none } = self;
        [family, some, none].into_iter()
    }
}

/// The method postfix `!` sequences with: `/std/ops/Monad`'s `bind`, projected from the witness the region's monad resolves.
#[derive(Debug, Clone, Copy)]
pub struct MonadSyntax {
    pub bind: ConceptField,
}

impl MonadSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self { bind } = self;

        [bind.concept].into_iter()
    }
}

/// The embedding concept auto-lift resolves at a postfix `!` whose action's monad differs from its region's: `/std/ops/Monad/Lift`'s `lift` method, projected from the witness keyed by the two monads. Consulted by `elaborate_bang` only — lowering never reads it.
#[derive(Debug, Clone, Copy)]
pub struct LiftSyntax {
    pub lift: ConceptField,
}

impl LiftSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self { lift } = self;

        [lift.concept].into_iter()
    }
}

/// The operator→concept table backing `elaborate_infix`: one slot per method the fixed infix operators dispatch through, but `Eql`'s `eql`, which [`SyntaxRegistry::eql`] holds beside the concept's laws; [`SyntaxRegistry::operator_method`] reads both.
///
/// One slot per *method* rather than per concept, because that is the granularity the elaborator asks at — `Cmp`'s `lt` and `le` answer four operators, `>` and `>=` reading them swapped, and `Eql` answers two, and a per-concept grouping would have to reintroduce the method as a positional index into a field list. Every operator, `&&`/`||` included, resolves through a witness projection of its concept; there is no carved-out exception, so there is no operator without a slot.
#[derive(Debug, Clone, Copy)]
pub struct OperatorSyntax {
    pub add: ConceptField,
    pub sub: ConceptField,
    pub mul: ConceptField,
    pub div: ConceptField,
    pub rem: ConceptField,
    pub lt: ConceptField,
    pub le: ConceptField,
    pub and: ConceptField,
    pub or: ConceptField,
}

impl OperatorSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        self.concept_fields().map(|target| target.concept)
    }

    fn concept_fields(self) -> impl Iterator<Item = ConceptField> {
        let Self {
            add,
            sub,
            mul,
            div,
            rem,
            lt,
            le,
            and,
            or,
        } = self;

        [add, sub, mul, div, rem, lt, le, and, or].into_iter()
    }
}

/// `/std/ops/Eql`: the method `==` and `!=` dispatch through, and the two laws that hold it to `Eq`. A group of its own because three features read it: the operators dispatch through `eql`, the `Eql` derivation writes a witness of all three — this group is its row — and the procedure that proves a bound crosses a decided equality to its equation by `eq`. The law is no lemma of that procedure's vocabulary ([`EntailmentSyntax::targets`]): a proof names it where its witness resolves.
#[derive(Debug, Clone, Copy)]
pub struct EqlSyntax {
    /// Whether the two are equal.
    pub eql: ConceptField,
    /// Its laws, which `/std/ops/Eql/Lawful` holds of the dictionary it takes.
    pub lawful: EqlLaws,
}

/// The laws of `/std/ops/Eql/Lawful`, a proposition over an `Eql`: what holds that dictionary's `eql` to `Eq`.
#[derive(Debug, Clone, Copy)]
pub struct EqlLaws {
    /// Two values `eql` holds equal are one value.
    pub eq: ConceptField,
    /// A value is `eql` to itself.
    pub refl: ConceptField,
}

impl EqlSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        self.concept_fields().map(|target| target.concept)
    }

    fn concept_fields(self) -> impl Iterator<Item = ConceptField> {
        let Self { eql, lawful } = self;

        [eql, lawful.eq, lawful.refl].into_iter()
    }
}

/// What an operator calls: the method it projects and how it reads its answer.
#[derive(Debug, Clone, Copy)]
pub struct OperatorMethod {
    pub method: ConceptField,
    pub form: MethodForm,
}

/// How an operator reads the method it dispatches through.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MethodForm {
    /// The method's answer over the operands as written: `a + b` is `add(a, b)`.
    Direct,
    /// The method's `Bool` answer negated: `a != b` is `eql(a, b)` negated.
    Negated,
    /// The method's answer over the operands swapped, which are elaborated in the order written: `a > b` is `lt(b, a)`.
    Swapped,
}

/// The method an unsigned numeral is a call of at a type that is none of the literal's own: `/std/ops/Number`'s `number`, projected from the witness the type resolves and applied to the natural the numeral spells. The door to polymorphic numerals: a numeral at a type parameter stands under a premise of the concept, the elaborator writes the call, and a report folds it back to the numeral.
#[derive(Debug, Clone, Copy)]
pub struct NumberSyntax {
    pub number: ConceptField,
}

impl NumberSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self { number } = self;

        [number.concept].into_iter()
    }
}

/// The name a character literal builds: `/std/Char`, whose decided `Valid` field the literal closes with [`ProofSyntax::true_qed`].
#[derive(Debug, Clone, Copy)]
pub struct CharacterSyntax {
    pub character: SyntaxName,
}

impl CharacterSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self { character } = self;

        [character].into_iter()
    }
}

/// The name a string literal builds: `/std/Str`, whose decided `Valid` field the literal closes with [`ProofSyntax::true_qed`].
#[derive(Debug, Clone, Copy)]
pub struct StringSyntax {
    pub string: SyntaxName,
}

impl StringSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self { string } = self;

        [string].into_iter()
    }
}

/// The proof vocabulary the compiler writes into terms it builds itself: the inhabitant it supplies for a discharged obligation, and the propositions it states as preconditions on `/sys`'s partial-looking operations.
#[derive(Debug, Clone, Copy)]
pub struct ProofSyntax {
    pub true_qed: SyntaxName,
    /// The trivially true proposition itself. Named beside its constructor because discharging an obligation needs both halves: this one recognises a goal worth discharging, `true_qed` inhabits it.
    pub true_type: SyntaxName,
    /// The proposition nothing inhabits: what an entry put as a proof is judged at, the claim being that no closed term has it.
    pub false_type: SyntaxName,
    /// The reflection of a decided comparison into a proposition — `Holds(b)`, which reduces to [`ProofSyntax::true_type`] on a refined scrutinee, and that is what lets an obligation be discharged without a written proof.
    ///
    /// **Every bound stated over an intrinsic comparison is built from this one rather than named.** A comparison is a term the table already holds the operands of, so naming five separate propositions — `Lt`, `Le`, `NonZero`, `NonNeg`, `EightBytes` — would make the roster reach into a root above it for what it can spell itself.
    pub holds: SyntaxName,
}

impl ProofSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self {
            true_qed,
            true_type,
            false_type,
            holds,
        } = self;

        [true_qed, true_type, false_type, holds].into_iter()
    }
}

/// Propositional equality, `/std/Eq`: the family, its one constructor, and what an equation is used by: turned round, chained, carried under a function of one or two arguments, and a proposition carried along one.
///
/// A group of its own because more than one feature writes these names: the procedure that proves a bound reads an equation and turns one round, and proves the equation it closes its sum by a step at a time; and a derived witness's laws conclude one and close on its constructor. Each reads this group, so the names are filled once.
#[derive(Debug, Clone, Copy)]
pub struct EqualitySyntax {
    pub family: SyntaxName,
    pub refl: SyntaxName,
    pub sym: SyntaxName,
    pub trans: SyntaxName,
    pub cong: SyntaxName,
    pub cong2: SyntaxName,
    pub subst: SyntaxName,
}

impl EqualitySyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self {
            family,
            refl,
            sym,
            trans,
            cong,
            cong2,
            subst,
        } = self;
        [family, refl, sym, trans, cong, cong2, subst].into_iter()
    }
}

/// `/std/Bool/and`'s lemmas: a conjunction's first conjunct and its second from a proof of the whole, and two decisions that hold as their conjunction.
///
/// A group of its own because two features split and join conjunctions by them: the procedure that proves a bound reads a conjunction's guard a conjunct at a time and proves a conjunction conjunct by conjunct, and a derived `Eql` witness's laws take apart and put together the conjunction its comparison is.
#[derive(Debug, Clone, Copy)]
pub struct ConjunctionSyntax {
    pub first: SyntaxName,
    pub second: SyntaxName,
    pub both: SyntaxName,
}

impl ConjunctionSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self {
            first,
            second,
            both,
        } = self;

        [first, second, both].into_iter()
    }
}

/// The names the procedure that proves a bound from the facts in scope writes into its proofs — `curios-elab`'s `entailment`. A law of `+`, `*`, `-` or the order is a field of the structure concept that states it, cited at the carrier the bound is at as a field of the witness the table holds there, as an equality the carrier's own `==` decides is crossed through `Eql/Lawful`'s ([`SyntaxRegistry::eql`]): the one carrier's theorems left by path are the four cases of `abs` ([`IntegerSyntax`]). A proof form is written only where every name it applies is assumed in the context. Inside `/std`, where the vocabulary is elaborated beside its users, `curios-elab`'s walk elaborates the vocabulary first — these names and the structure concepts' witnesses at `Nat` and `Int` — with every declaration it reads, and offers it to the rest of the unit from then on ([`EntailmentSyntax::targets`]), since any item may omit a bound and no item says so ahead of elaboration.
#[derive(Debug, Clone, Copy)]
pub struct EntailmentSyntax {
    /// A disjunction from its first side, which a bound that is a disjunction is proved by in the case the side holds.
    pub or_first: SyntaxName,
    /// A disjunction from its second side, in the case every side before it fails.
    pub or_second: SyntaxName,
    /// The library's door to the procedure, `/std/prove`: what a written goal's report offers where the bound it stands for holds, the call that asks the procedure again where it is pasted, in place of the proof the procedure wrote.
    pub prove: SyntaxName,
    /// What `Int` alone needs: its `abs`, read through the cases its operand's sign makes.
    pub integer: IntegerSyntax,
    /// The laws of `+` and `*`, by which the equation a sum is closed by is proved.
    pub semiring: SemiringSyntax,
    /// The law of `-` beside them.
    pub ring: RingSyntax,
    /// The laws of the order over `+` and `*`: how facts are summed, scaled and multiplied, and what a quotient, a remainder and a truncated subtraction are read through.
    pub ordered_semiring: OrderedSemiringSyntax,
    /// The bound a difference carries.
    pub ordered_ring: OrderedRingSyntax,
}

impl EntailmentSyntax {
    /// Every declaration the procedure writes or reads by name: its vocabulary, with the witnesses of the four structure concepts at `Nat` and `Int`, which no path names and `curios-elab`'s walk finds by their keys. `eql` is [`SyntaxRegistry::eql`]: the procedure crosses a decided equality to an equation by `Eql/Lawful`'s law, and asks whether that concept is in scope before it writes the crossing, so the concept is of the vocabulary, where its witness at a type resolves as any witness does, where a proof names it. `equality` is [`SyntaxRegistry::equality`]: a hypothesis states an equation in the family, the procedure reads one the other way round for its second bound, a case of a `min` or a `max` is its definition's step, `refl`, and the equation a sum is closed by is chained, carried and applied by `trans`, `cong`, `cong2` and `subst`. `conjunction` is [`SyntaxRegistry::conjunction`]: a conjunction's guard is read a conjunct at a time, where a split on the first conjunct would leave the second unread, and a conjunction that is a bound is proved conjunct by conjunct and joined.
    pub fn targets(
        self,
        equality: EqualitySyntax,
        conjunction: ConjunctionSyntax,
        eql: EqlSyntax,
    ) -> impl Iterator<Item = SyntaxName> {
        let Self {
            or_first,
            or_second,
            prove,
            integer,
            semiring,
            ring,
            ordered_semiring,
            ordered_ring,
        } = self;

        [
            eql.lawful.eq.concept,
            equality.family,
            equality.refl,
            equality.sym,
            equality.trans,
            equality.cong,
            equality.cong2,
            equality.subst,
            or_first,
            or_second,
            prove,
            semiring.concept(),
            ring.concept(),
            ordered_semiring.concept(),
            ordered_ring.concept(),
        ]
        .into_iter()
        .chain(conjunction.targets())
        .chain(integer.targets())
    }

    /// The structure concepts whose witnesses at `Nat` and `Int` the procedure cites through.
    pub fn concepts(self) -> [SyntaxName; 4] {
        [
            self.semiring.concept(),
            self.ring.concept(),
            self.ordered_semiring.concept(),
            self.ordered_ring.concept(),
        ]
    }

    /// Every law the procedure cites, each a field of its concept.
    fn concept_fields(self) -> impl Iterator<Item = ConceptField> {
        let Self {
            or_first: _,
            or_second: _,
            prove: _,
            integer: _,
            semiring,
            ring,
            ordered_semiring,
            ordered_ring,
        } = self;

        semiring
            .concept_fields()
            .chain(ring.concept_fields())
            .chain(ordered_semiring.concept_fields())
            .chain(ordered_ring.concept_fields())
    }
}

/// The lemmas only `Int` needs, each stated over its operand as an argument: the cases of its `abs`.
#[derive(Debug, Clone, Copy)]
pub struct IntegerSyntax {
    /// `+0 <= a` gives `Int/of_nat(abs(a)) = a`: the case of a magnitude its operand is.
    pub abs_of_non_neg: SyntaxName,
    /// `a < +0` gives `Int/of_nat(abs(a)) = +0 - a`: the case it is the operand negated.
    pub abs_of_neg: SyntaxName,
    /// `a <= Int/of_nat(abs(a))`: what both cases of a magnitude state of its operand.
    pub abs_at_least: SyntaxName,
    /// `+0 - a <= Int/of_nat(abs(a))`: what both cases of a magnitude state of its operand's negation.
    pub abs_at_least_negated: SyntaxName,
}

impl IntegerSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self {
            abs_of_non_neg,
            abs_of_neg,
            abs_at_least,
            abs_at_least_negated,
        } = self;

        [
            abs_of_non_neg,
            abs_of_neg,
            abs_at_least,
            abs_at_least_negated,
        ]
        .into_iter()
    }
}

/// The laws of `/std/ops/Semiring` the procedure cites, each stated over its operands as arguments: the moves by which the elaborator takes the two sides of an equation to one spelling — `curios-elab`'s `identity`.
#[derive(Debug, Clone, Copy)]
pub struct SemiringSyntax {
    /// `x + y + z = x + (y + z)`.
    pub add_assoc: ConceptField,
    /// `x + (y + z) = y + (x + z)`.
    pub add_left_comm: ConceptField,
    /// `x + 0 = x`.
    pub add_zero: ConceptField,
    /// `0 + x = x`.
    pub add_zero_l: ConceptField,
    /// `x * y * z = x * (y * z)`.
    pub mul_assoc: ConceptField,
    /// `x * y = y * x`.
    pub mul_comm: ConceptField,
    /// `x * (y * z) = y * (x * z)`.
    pub mul_left_comm: ConceptField,
    /// `x * 1 = x`.
    pub mul_one: ConceptField,
    /// `x * 0 = 0`.
    pub mul_zero: ConceptField,
    /// `x * (y + z) = x * y + x * z`.
    pub distrib_l: ConceptField,
    /// `(x + y) * z = x * z + y * z`.
    pub distrib_r: ConceptField,
    /// `(w * x) * (y * z) = (w * y) * (x * z)`.
    pub interchange: ConceptField,
}

impl SemiringSyntax {
    /// The concept the fields are of.
    pub fn concept(self) -> SyntaxName {
        self.add_assoc.concept
    }

    fn concept_fields(self) -> impl Iterator<Item = ConceptField> {
        let Self {
            add_assoc,
            add_left_comm,
            add_zero,
            add_zero_l,
            mul_assoc,
            mul_comm,
            mul_left_comm,
            mul_one,
            mul_zero,
            distrib_l,
            distrib_r,
            interchange,
        } = self;

        [
            add_assoc,
            add_left_comm,
            add_zero,
            add_zero_l,
            mul_assoc,
            mul_comm,
            mul_left_comm,
            mul_one,
            mul_zero,
            distrib_l,
            distrib_r,
            interchange,
        ]
        .into_iter()
    }
}

/// The law of `/std/ops/Ring` the procedure cites, by which a difference is spelled as a sum.
#[derive(Debug, Clone, Copy)]
pub struct RingSyntax {
    /// `x - y = x + (0 - 1) * y`.
    pub sub_eq: ConceptField,
}

impl RingSyntax {
    /// The concept the fields are of.
    pub fn concept(self) -> SyntaxName {
        self.sub_eq.concept
    }

    fn concept_fields(self) -> impl Iterator<Item = ConceptField> {
        let Self { sub_eq } = self;

        [sub_eq].into_iter()
    }
}

/// The laws of `/std/ops/OrderedSemiring` the procedure cites, as it applies them: each takes its operands as arguments, and the procedure passes them all, so nothing is left to inference.
#[derive(Debug, Clone, Copy)]
pub struct OrderedSemiringSyntax {
    /// `a <= b` and `c <= d` give `a + c <= b + d`: how a certificate's facts are summed.
    pub le_add: ConceptField,
    /// A bound scaled by a factor no less than nought, `a * k <= b * k`: how a fact enters a certificate with a multiplier, a literal, of which conversion decides the premise.
    pub le_scale: ConceptField,
    /// Two bounds multiplied, `a * d + b * c <= a * c + b * d` from `a <= b` and `c <= d`: a product of two facts, for a multiplier that is no literal.
    pub le_mul: ConceptField,
    /// An equation's bound: `a = b` gives `a <= b`, the equation a decided equality is by `Eql/Lawful`'s law ([`SyntaxRegistry::eql`]) among them.
    pub le_of_eq: ConceptField,
    /// `Bool/not(a <= b)` gives `b + 1 <= a`: the bound a `<=` that came back `false` gives, in a guard's false arm and in the negated goal's.
    pub le_of_not: ConceptField,
    /// `a <= b` and `a == b` failing give `a < b`: the case of a disequality its loose bound holds in.
    pub lt_of_le_ne: ConceptField,
    /// `a < b` gives `a <= b`: the case of a truncated subtraction that truncates, its guard loosened to the bound its difference's zero is.
    pub le_of_lt: ConceptField,
    /// `a <= a + number(k)`: a quotient's multiple is at most its dividend, once conversion reads `d * (x / d) + x % d` as `x`.
    pub le_add_r: ConceptField,
    /// `a <= b` gives `n + a <= n + b`: a fact over a remainder raised to one over its dividend.
    pub le_add_mono_l: ConceptField,
    /// `a < b` gives `n + a < n + b`: at `Int`, a dividend is below its quotient's multiple raised by its divisor's magnitude, from `i % d < |d|`.
    pub lt_add_mono_l: ConceptField,
    /// `a < m` and `b < n` give `a * n + b < m * n` where `0 <= n`: at `Nat`, a dividend is below its quotient's successor's multiple, from `x % d < d`.
    pub lt_add_mul: ConceptField,
    /// `a <= b` gives `a + (b - a) = b`: the case of a truncated subtraction that does not truncate.
    pub sub_cancel: ConceptField,
    /// `a <= b + (a - b)`: the half of the adjunction both cases of a truncated subtraction state, which conversion does not decide, read beside `a - b <= a` before any case is opened.
    pub le_add_sub: ConceptField,
}

impl OrderedSemiringSyntax {
    /// The concept the fields are of.
    pub fn concept(self) -> SyntaxName {
        self.le_add.concept
    }

    fn concept_fields(self) -> impl Iterator<Item = ConceptField> {
        let Self {
            le_add,
            le_scale,
            le_mul,
            le_of_eq,
            le_of_not,
            lt_of_le_ne,
            le_of_lt,
            le_add_r,
            le_add_mono_l,
            lt_add_mono_l,
            lt_add_mul,
            sub_cancel,
            le_add_sub,
        } = self;

        [
            le_add,
            le_scale,
            le_mul,
            le_of_eq,
            le_of_not,
            lt_of_le_ne,
            le_of_lt,
            le_add_r,
            le_add_mono_l,
            lt_add_mono_l,
            lt_add_mul,
            sub_cancel,
            le_add_sub,
        ]
        .into_iter()
    }
}

/// The law of `/std/ops/OrderedRing` the procedure cites.
#[derive(Debug, Clone, Copy)]
pub struct OrderedRingSyntax {
    /// `(x <= y) = (0 <= y - x)`: a bound is its difference no less than nought, which a certificate's sum is carried across the equation of its difference by.
    pub le_sub_nonneg: ConceptField,
}

impl OrderedRingSyntax {
    /// The concept the fields are of.
    pub fn concept(self) -> SyntaxName {
        self.le_sub_nonneg.concept
    }

    fn concept_fields(self) -> impl Iterator<Item = ConceptField> {
        let Self { le_sub_nonneg } = self;

        [le_sub_nonneg].into_iter()
    }
}

/// What closes a program is executed through: `/std/Program`'s `execute` method, projected from the witness the closing term's type resolves. Written by `curios-pipeline` around each tail of an authored entry's final term, and read by the elaborator to say what a missing witness of it was needed for.
#[derive(Debug, Clone, Copy)]
pub struct ProgramSyntax {
    pub execute: ConceptField,
}

impl ProgramSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self { execute } = self;

        [execute.concept].into_iter()
    }
}

/// What a report names for its reader to write in place of a form that is refused: `/std/Try`, its `run` and the `/std/Result` that hands back, where an action that may fail meets a region it has no edge into, and `/std/Str/concat` and `/std/Fmt/render`, where `+` meets a `Str`. Read by the elaborator's reports alone: no stage builds a term the program holds from them.
#[derive(Debug, Clone, Copy)]
pub struct ReportSyntax {
    pub try_type: SyntaxName,
    pub try_run: SyntaxName,
    pub result_type: SyntaxName,
    pub str_concat: SyntaxName,
    pub fmt_render: SyntaxName,
}

impl ReportSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self {
            try_type,
            try_run,
            result_type,
            str_concat,
            fmt_render,
        } = self;

        [try_type, try_run, result_type, str_concat, fmt_render].into_iter()
    }
}

/// The names the `test` declaration form emits: `/std/Test`, the declared output type of every lowered test, and `/test/main`, the scheduler the synthesized tail applies to the collected tests, which a test compilation alone links. Two slots, because the tail decides nothing — a test takes no parameters, so there is no discharge to choose and no description to compare a body against.
#[derive(Debug, Clone, Copy)]
pub struct TestSyntax {
    pub test_type: SyntaxName,
    pub main: SyntaxName,
}

impl TestSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self { test_type, main } = self;

        [test_type, main].into_iter()
    }
}

/// The blessed set: the concepts the compiler writes a witness body for, each row carrying the names the body it writes applies — but `Eql`'s, whose row is the concept's own group, [`SyntaxRegistry::eql`], every name its body writes beside the concept's three being a shared group's. [`SyntaxRegistry::derivation_rows`] yields them all.
///
/// A struct of rows rather than a list of them, for the reason this whole registry is one — a row is a named slot, so a derivation added here is a compile error at every fill site until it is filled, where a list would have let a missing row pass every check. That is the drift the roster exists to end, and a list would have relocated it rather than removed it.
///
/// The tag a body writer dispatches on and the vocabulary `curios-module`'s unused-declaration lint reads are the same value, so the two cannot disagree.
#[derive(Debug, Clone, Copy)]
pub struct DerivationSyntax {
    pub spell: SpellDerivation,
    pub cmp: CmpDerivation,
    pub ord: OrdDerivation,
    pub hash: HashDerivation,
    pub key: KeyDerivation,
}

/// The names specific to a derived `Spell` witness body: the concept's `spell` method, applied to each payload and resolved like any written call; and the renderers the body applies over the spelled pieces — `call` for a constructor over its payloads, `record` for a struct over its fields, and `hidden` for a member written under its mark. The re-parse grammar is spelled once, in `/std/Spell`, where the certifier re-certifies it on every prelude build; the derivation only ever emits an application of one of these.
///
/// The body writer and [`Derivation::vocabulary`] both receive [`SyntaxRegistry::string`] and [`ProofSyntax::true_qed`]: `curios_core::str_literal` constructs the carrier and closes its scan certificate at every rendered piece, so a derived witness references those shared names too. They have one registry entry each, shared with ordinary string literals.
#[derive(Debug, Clone, Copy)]
pub struct SpellDerivation {
    pub spell: ConceptField,
    pub call: SyntaxName,
    pub record: SyntaxName,
    /// What a hidden member spells as, under its mark.
    pub hidden: SyntaxName,
}

/// The names a derived `Cmp` witness body is written with, beside the method of the `Ord` it reads ([`OrdDerivation::ord`]): `Ordering/is_lt` and `is_le`, which read `lt` and `le` off its answer. The row is keyed by `lt`, the concept's first method.
#[derive(Debug, Clone, Copy)]
pub struct CmpDerivation {
    pub lt: ConceptField,
    pub is_lt: SyntaxName,
    pub is_le: SyntaxName,
}

/// The names a derived `Ord` witness body is written with, and its laws' in a derived `Ord/Lawful`: its own method, applied to each payload pair; the names the laws' proofs apply ([`OrdLaws`]); and what the comparison takes the payloads' answers in turn through — a match on `Ordering`'s three answers within one constructor, `/std/ops/Ord/by_tag` across two, with `Ordering/eq` filling the arm that cannot be reached because the tags already agreed.
///
/// No string machinery, and deliberately: the match takes the payload answers alone, where `Spell`'s renderers take a constructor path. An `Ordering` has no text to re-parse and no report to read, so the path would be a literal nothing consumes — and carrying one would put every `/std/Str` name back into this row's vocabulary for a value that is never rendered.
#[derive(Debug, Clone, Copy)]
pub struct OrdDerivation {
    pub ord: ConceptField,
    pub by_tag: SyntaxName,
    /// The three answers, which the match taking one answer after another has an arm for each of.
    pub lt: SyntaxName,
    pub eq: SyntaxName,
    pub gt: SyntaxName,
    pub laws: OrdLaws,
}

/// The names the proofs of a derived `Ord/Lawful`'s laws apply, beside what the comparison itself is written with.
///
/// Two laws of the concept, each applied to a payload as the method is; the law every order's answers obey at three values, which is each payload's part of `trans`; the laws of the step `/std/Ordering/then`, which unfolds to that match and which carry a proof from one payload to the next; and `by_tag`'s, which ask for the payloads' part where two constructors are one. The proofs also conclude equations and close on the inhabitant of `True`, which [`SyntaxRegistry::equality`] and [`SyntaxRegistry::proof`] name.
#[derive(Debug, Clone, Copy)]
pub struct OrdLaws {
    /// The law that `ord` answers the flipped answer with its operands swapped.
    pub flips: ConceptField,
    /// The law that two values `ord` answers `eq` at are one value.
    pub eq: ConceptField,
    /// That an order's answers at three values chain, from its laws.
    pub chains: SyntaxName,
    /// A step flips to the step of the flipped answers.
    pub then_flips: SyntaxName,
    /// The first of two answers that step to `eq` is `eq`.
    pub then_first: SyntaxName,
    /// And so is the second.
    pub then_second: SyntaxName,
    /// Three steps chain where their answers do.
    pub chains_then: SyntaxName,
    /// The third of three answers that chain is `lt` or `eq` where the first two are, which closes `trans`.
    pub chains_le: SyntaxName,
    /// `by_tag` flips where the answers it is handed do at one constructor.
    pub by_tag_flips: SyntaxName,
    /// `by_tag`'s answers chain where the ones it is handed do at one constructor.
    pub by_tag_chains: SyntaxName,
    /// Two positions `by_tag` answers `eq` at are one: the fact that closes two different constructors.
    pub by_tag_tied: SyntaxName,
}

impl OrdLaws {
    /// The lemmas among these names: every one but the concept's two fields.
    fn lemmas(self) -> [SyntaxName; 9] {
        let Self {
            flips: _,
            eq: _,
            chains,
            then_flips,
            then_first,
            then_second,
            chains_then,
            chains_le,
            by_tag_flips,
            by_tag_chains,
            by_tag_tied,
        } = self;

        [
            chains,
            then_flips,
            then_first,
            then_second,
            chains_then,
            chains_le,
            by_tag_flips,
            by_tag_chains,
            by_tag_tied,
        ]
    }
}

/// The names a derived `Hash` witness body is written with: its own method, applied to each payload; the encoding a constructor's position is written in where the type has several; and the escape every payload's encoding but the last is written through.
///
/// The body joins the pieces as a packed literal of spreads, an intrinsic, which needs no name. No string machinery, for `Ord`'s reason: an encoding is `Bytes`, never rendered.
#[derive(Debug, Clone, Copy)]
pub struct HashDerivation {
    pub hash: ConceptField,
    /// A natural's encoding, `/std/Nat/hash`: in the order of the numbers and parting at a byte from every other, so a position orders the encodings as it orders the values.
    pub position: SyntaxName,
    /// `/std/Hash/delimited`, which writes a part so it orders as it does whatever follows it.
    pub delimited: SyntaxName,
}

/// The names a derived `Hash/Key` witness body is written with: its law, applied at each payload, and the two `/std/Hash/Key` lemmas its proof steps through, a payload at a time from the last back — `then` for a payload before the last, whose encoding the derived `Hash` delimits, and `last` for the last, which it leaves as it stands.
///
/// The body also writes what the derived `Ord` and `Hash` write — the fold of the payloads' answers, each payload's comparison and encoding, a delimited part — read off their rows ([`OrdDerivation`], [`HashDerivation`]), as `Spell`'s writer reads [`SyntaxRegistry::string`]; and it closes a pair of constructors on [`SyntaxRegistry::equality`]'s `refl`.
#[derive(Debug, Clone, Copy)]
pub struct KeyDerivation {
    pub mono: ConceptField,
    pub then: SyntaxName,
    pub last: SyntaxName,
}

/// One row of the roster as the lookup yields it: the tag a body writer dispatches on, carrying the names that writer applies.
#[derive(Debug, Clone, Copy)]
pub enum Derivation<'r> {
    Spell(&'r SpellDerivation),
    Eql(&'r EqlSyntax),
    /// `Eql/Lawful`, read off the row of the `Eql` it is of.
    EqlLawful(&'r EqlSyntax),
    Cmp(&'r CmpDerivation),
    Ord(&'r OrdDerivation),
    /// `Ord/Lawful`, read off the row of the `Ord` it is of.
    OrdLawful(&'r OrdDerivation),
    Hash(&'r HashDerivation),
    Key(&'r KeyDerivation),
}

impl Derivation<'_> {
    /// The concept method a derived `satisfy` of this derivation asks for — the key the lookup matches on, and the field the prelude build checks against the declaration.
    pub const fn concept_field(self) -> ConceptField {
        match self {
            Derivation::Spell(row) => row.spell,
            Derivation::Eql(row) => row.eql,
            Derivation::EqlLawful(row) => row.lawful.eq,
            Derivation::Cmp(row) => row.lt,
            Derivation::Ord(row) => row.ord,
            Derivation::OrdLawful(row) => row.laws.flips,
            Derivation::Hash(row) => row.hash,
            Derivation::Key(row) => row.mono,
        }
    }

    /// Every concept method a body written by this derivation projects, for the prelude build's field check: the method the lookup keys on, and for `Eql` the two laws its body proves through each payload's own. A key's body projects `Ord`'s and `Hash`'s methods too, and a comparison's body `Ord`'s, which their own rows hold.
    fn concept_fields(self) -> Vec<ConceptField> {
        match self {
            Derivation::EqlLawful(row) => row.concept_fields().collect(),
            Derivation::Ord(row) => vec![row.ord],
            Derivation::OrdLawful(row) => vec![row.ord, row.laws.flips, row.laws.eq],
            Derivation::Spell(_)
            | Derivation::Eql(_)
            | Derivation::Cmp(_)
            | Derivation::Hash(_)
            | Derivation::Key(_) => vec![self.concept_field()],
        }
    }

    /// Every name a body written by this derivation references, as the identity a lowered `Var` carries — the references `curios-module`'s unused-declaration lint cannot read off the `Derive` transient, since the body naming them does not exist yet.
    ///
    /// A [`Qualifier`] rather than a [`SyntaxName`], as the bodies' references are read.
    ///
    /// `registry` is the registry this row is of, for the groups a body shares with other features and the body writer reads there too: [`SyntaxRegistry::string`], for the string literals only `Spell` emits; [`SyntaxRegistry::equality`], for the equations `Eql/Lawful`'s laws and `Ord`'s conclude; [`SyntaxRegistry::conjunction`], for the conjunction `Eql/Lawful`'s laws take apart and join; and [`SyntaxRegistry::proof`], for the inhabitant of `True` a string literal's certificate is and an `Eql` or `Ord` law closes on where a constructor holds nothing.
    pub fn vocabulary(self, registry: &SyntaxRegistry) -> Vec<Qualifier> {
        let (string, equality, conjunction) =
            (registry.string, registry.equality, registry.conjunction);
        let qed = registry.proof.true_qed;
        // A method named by its path reads its concept: a method is its concept's field, and no declaration.
        let concept = self.concept_field().concept.qualifier();

        match self {
            Derivation::Spell(&SpellDerivation {
                spell: _,
                call,
                record,
                hidden,
            }) => [concept]
                .into_iter()
                .chain(
                    [call, record, hidden, qed]
                        .into_iter()
                        .chain(string.targets())
                        .map(SyntaxName::qualifier),
                )
                .collect(),
            // The body joins its comparisons by `&&`, which is dispatched and names no global.
            Derivation::Eql(_) => vec![concept],
            // A law's body writes the comparison its `Eql` is held to, so it reads that concept as well.
            Derivation::EqlLawful(row) => [concept, row.eql.concept.qualifier()]
                .into_iter()
                .chain(
                    conjunction
                        .targets()
                        .chain([equality.family, equality.refl, qed])
                        .map(SyntaxName::qualifier),
                )
                .collect(),
            // The body reads the order of its own key, so it reads that concept as well.
            Derivation::Cmp(&CmpDerivation {
                lt: _,
                is_lt,
                is_le,
            }) => vec![
                concept,
                registry.derivations.ord.ord.concept.qualifier(),
                is_lt.qualifier(),
                is_le.qualifier(),
            ],
            Derivation::Ord(&OrdDerivation {
                ord: _,
                by_tag,
                lt,
                eq,
                gt,
                laws: _,
            }) => [concept]
                .into_iter()
                .chain([by_tag, lt, eq, gt].into_iter().map(SyntaxName::qualifier))
                .collect(),
            // The laws are proved of the order a derivation writes, and the key's `ord`, `lt` and `le` are held to it first, so the body reads `Ord` and `Cmp` as well.
            Derivation::OrdLawful(&OrdDerivation {
                ord,
                by_tag,
                lt,
                eq,
                gt,
                laws,
            }) => {
                let cmp = registry.derivations.cmp;
                [concept, ord.concept.qualifier(), cmp.lt.concept.qualifier()]
                    .into_iter()
                    .chain(
                        [
                            by_tag,
                            lt,
                            eq,
                            gt,
                            cmp.is_lt,
                            cmp.is_le,
                            equality.family,
                            equality.refl,
                            qed,
                        ]
                        .into_iter()
                        .chain(laws.lemmas())
                        .map(SyntaxName::qualifier),
                    )
                    .collect()
            }
            Derivation::Hash(&HashDerivation {
                hash: _,
                position,
                delimited,
            }) => vec![concept, position.qualifier(), delimited.qualifier()],
            Derivation::Key(&KeyDerivation {
                mono: _,
                then,
                last,
            }) => {
                let DerivationSyntax { ord, hash, .. } = registry.derivations;
                [
                    concept,
                    ord.ord.concept.qualifier(),
                    hash.hash.concept.qualifier(),
                ]
                .into_iter()
                .chain(
                    [
                        then,
                        last,
                        ord.lt,
                        ord.eq,
                        ord.gt,
                        hash.delimited,
                        equality.family,
                        equality.refl,
                    ]
                    .into_iter()
                    .map(SyntaxName::qualifier),
                )
                .collect()
            }
        }
    }

    /// The names among this row's fields, for the prelude build's presence check.
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        match self {
            Derivation::Spell(&SpellDerivation {
                spell,
                call,
                record,
                hidden,
            }) => vec![spell.concept, call, record, hidden],
            Derivation::Eql(row) | Derivation::EqlLawful(row) => row.targets().collect(),
            Derivation::Cmp(&CmpDerivation { lt, is_lt, is_le }) => {
                vec![lt.concept, is_lt, is_le]
            }
            Derivation::Ord(&OrdDerivation {
                ord,
                by_tag,
                lt,
                eq,
                gt,
                laws: _,
            }) => vec![ord.concept, by_tag, lt, eq, gt],
            Derivation::OrdLawful(&OrdDerivation { laws, .. }) => [laws.flips.concept]
                .into_iter()
                .chain(laws.lemmas())
                .collect(),
            Derivation::Hash(&HashDerivation {
                hash,
                position,
                delimited,
            }) => vec![hash.concept, position, delimited],
            Derivation::Key(&KeyDerivation { mono, then, last }) => vec![mono.concept, then, last],
        }
        .into_iter()
    }
}
