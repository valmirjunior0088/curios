//! The shape of the compiler's emitted vocabulary — every name a stage writes into a term it builds, with the values supplied by the one fill, [`SYNTAX`](crate::SYNTAX).
//!
//! Every enumeration below opens by destructuring the struct it enumerates: a pattern naming fewer fields than the struct has does not compile, so a slot added to a group is a compile error until it is enumerated — exactly as it is a compile error at the fill until it is filled.
//!
//! The registry is *shape only*: it names slots, never spellings. `registry.rs` fills them, and the stages that emit those names — `curios-lower`'s lowering, `curios-elab`'s type-directed features and `curios-pipeline`, around an entry's final term — read the filled registry rather than spelling anything themselves. Why it stands in this crate, and why every enumeration destructures, is `README.md`'s decision.
//!
//! What a slot may name is the language, by its kind: a syntax form's concept and its method; a concept that holds the forms' laws and a field of it, which the elaborator cites through the witness at the carrier, so no law of `Nat`'s or `Int`'s operators is a slot; a constant of the logic; and a declaration a literal, a test, a report or a derived witness is built of. No slot's type forbids a path, the logic's constants and the types a literal denotes being paths themselves: `curios-prelude`'s build holds each field slot to a field of its concept, as it holds every other slot to a declaration. The theorems named by path are the cases of `Int`'s `abs` ([`IntegerSyntax`]) and the lemmas a derived witness's body applies.

use {
    crate::BoundedOperation,
    curios_common::{Authored, InfixOp, Qualifier},
    curios_core::Global,
};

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
    pub fn authored(self) -> Authored {
        Authored::read(Qualifier::from(self.segments.iter().copied()))
            .expect("a compiler-known name has a label")
    }

    /// The flattened spelling, for diagnostics. Rendering, not parsing: it goes out and never back in.
    pub fn symbol(self) -> String {
        self.authored().join()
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
pub struct ConceptMethod {
    pub concept: SyntaxName,
    pub field: &'static str,
}

/// The compiler-known names, grouped by the surface feature that emits them, and a name more than one feature emits in a group they all read — `eql`, `string`, `proof`, `equality` and `conjunction` — so each name is one slot.
///
/// [`SYNTAX`](crate::SYNTAX) fills the fields as an exhaustive named struct literal: a new slot is a compile error there until it is filled, and the fill names each slot, where a positional constructor would let two like-typed slots swap silently past every check. [`SyntaxRegistry::targets`] and [`SyntaxRegistry::concept_methods`] enumerate the whole obligation, which is what lets the prelude build check every slot against the sources rather than trusting them to agree.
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
    pub bounded: BoundedSyntax,
    pub equality: EqualitySyntax,
    pub conjunction: ConjunctionSyntax,
    pub test: TestSyntax,
    pub program: ProgramSyntax,
    pub report: ReportSyntax,
    pub derivations: DerivationSyntax,
    pub entailment: EntailmentSyntax,
}

impl SyntaxRegistry {
    /// Every registered name, for the prelude build's presence check. The operator concepts appear once per method that dispatches through them, so `/std/ops/Cmp` recurs — a duplicate costs a redundant assertion and nothing else.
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
            bounded,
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
            .chain(bounded.targets())
            .chain(equality.targets())
            .chain(conjunction.targets())
            .chain(test.targets())
            .chain(program.targets())
            .chain(report.targets())
            .chain(rows)
            .chain(entailment.targets(equality, conjunction, eql, proof))
    }

    /// Every registered concept method, for the prelude build's field check. A concept can exist under the registered name and still not declare the field the compiler projects, which is the drift a presence check alone cannot see.
    ///
    /// Only seven groups hold concept methods; the other eleven are bound and discarded rather than elided with `..`, so a group added with methods of its own cannot quietly miss this check.
    pub fn concept_methods(self) -> impl Iterator<Item = ConceptMethod> {
        let rows = self
            .derivation_rows()
            .flat_map(Derivation::concept_methods)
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
            bounded: _,
            equality: _,
            conjunction: _,
            test: _,
            program,
            report: _,
            derivations: _,
            entailment: _,
        } = self;

        operator
            .concept_methods()
            .chain(eql.concept_methods())
            .chain([number.number])
            .chain([monad.bind])
            .chain([lift.lift])
            .chain([program.execute])
            .chain(rows)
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
    pub fn operator_for(self, concept: &Authored, field: &str) -> Option<InfixOp> {
        InfixOp::ALL.into_iter().find(|op| {
            let OperatorMethod { method, form } = self.operator_method(*op);
            form == MethodForm::Direct
                && method.concept.authored() == *concept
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

/// The roots the registry's names lie under, each by the one word it is mounted at: `/sys`, the compiler's own, and `/std`, the standard library. Every name of the fill opens with one of them, which the prelude's build holds, and a reader asking where a root is mounted reads it here rather than spelling it.
#[derive(Debug, Clone, Copy)]
pub struct RootSyntax {
    pub sys: &'static str,
    pub std: &'static str,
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
    pub bind: ConceptMethod,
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
    pub lift: ConceptMethod,
}

impl LiftSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self { lift } = self;

        [lift.concept].into_iter()
    }
}

/// The operator→concept table backing `elaborate_infix`: one slot per method the fixed infix operators dispatch through, but `Eql`'s `eql`, which [`SyntaxRegistry::eql`] holds beside the concept's laws; [`SyntaxRegistry::operator_method`] reads both.
///
/// One slot per *method* rather than per concept, because that is the granularity the elaborator asks at — `Cmp`'s `lt` and `le` answer four operators, `>` and `>=` reading them swapped, and `Eql` answers two, and a per-concept grouping would have to reintroduce the method as a positional index into a field list. Every operator has a slot, `&&` and `||` among them, which are calls at every type but `Bool`.
#[derive(Debug, Clone, Copy)]
pub struct OperatorSyntax {
    pub add: ConceptMethod,
    pub sub: ConceptMethod,
    pub mul: ConceptMethod,
    pub div: ConceptMethod,
    pub rem: ConceptMethod,
    pub lt: ConceptMethod,
    pub le: ConceptMethod,
    pub and: ConceptMethod,
    pub or: ConceptMethod,
    /// The function that negates an answer: `a != b` is `not(a == b)` ([`MethodForm::Negated`]).
    pub not: SyntaxName,
}

impl OperatorSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        self.concept_methods()
            .map(|target| target.concept)
            .chain([self.not])
    }

    fn concept_methods(self) -> impl Iterator<Item = ConceptMethod> {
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
            not: _,
        } = self;

        [add, sub, mul, div, rem, lt, le, and, or].into_iter()
    }
}

/// `/std/ops/Eql`: the method `==` and `!=` dispatch through, and the two laws that hold it to `Eq`. A group of its own because three features read it: the operators dispatch through `eql`, the derivations of `Eql` and of `Eql/Lawful` write witnesses of the one method and of the two laws — this group is the row of both — and the procedure that proves a bound crosses a decided equality to its equation by `eq`. The law is no lemma of that procedure's vocabulary ([`EntailmentSyntax::targets`]): a proof names it where its witness resolves.
#[derive(Debug, Clone, Copy)]
pub struct EqlSyntax {
    /// Whether the two are equal.
    pub eql: ConceptMethod,
    /// Its laws, which `/std/ops/Eql/Lawful` holds of the dictionary it takes.
    pub lawful: EqlLaws,
}

/// The laws of `/std/ops/Eql/Lawful`, a proposition over an `Eql`: what holds that dictionary's `eql` to `Eq`.
#[derive(Debug, Clone, Copy)]
pub struct EqlLaws {
    /// Two values `eql` holds equal are one value.
    pub eq: ConceptMethod,
    /// A value is `eql` to itself.
    pub refl: ConceptMethod,
}

impl EqlSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        self.concept_methods().map(|target| target.concept)
    }

    fn concept_methods(self) -> impl Iterator<Item = ConceptMethod> {
        let Self { eql, lawful } = self;

        [eql, lawful.eq, lawful.refl].into_iter()
    }
}

/// What an operator calls: the method it projects and how it reads its answer.
#[derive(Debug, Clone, Copy)]
pub struct OperatorMethod {
    pub method: ConceptMethod,
    pub form: MethodForm,
}

/// How an operator reads the method it dispatches through.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MethodForm {
    /// The method's answer over the operands as written: `a + b` is `add(a, b)`.
    Direct,
    /// The method's `Bool` answer under [`OperatorSyntax::not`]: `a != b` is `not(a == b)`.
    Negated,
    /// The method's answer over the operands swapped, which are elaborated in the order written: `a > b` is `lt(b, a)`.
    Swapped,
}

/// The method an unsigned numeral is a call of at a type that is none of the literal's own: `/std/ops/Number`'s `number`, projected from the witness the type resolves and applied to the natural the numeral spells. The door to polymorphic numerals: a numeral at a type parameter stands under a premise of the concept, the elaborator writes the call, and a report folds it back to the numeral.
#[derive(Debug, Clone, Copy)]
pub struct NumberSyntax {
    pub number: ConceptMethod,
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

/// The declaration a program calls each operation that holds the proof of its bound by: `/sys` declares the operation at the bound core's table states, in function types and of no declaration, and `/std` declares over it the function that states the bound as a program reads it, `Holds` of the decision, and hands the operation the proof across [`ProofSyntax::known_of_holds`].
///
/// A report writes the operation by it, and a law of one is a law of the other: a call of either is handed the operation's operands in their order, the proof last.
#[derive(Debug, Clone, Copy)]
pub struct BoundedSyntax {
    pub nat_div: SyntaxName,
    pub nat_rem: SyntaxName,
    pub nat_to_byte: SyntaxName,
    pub int_div: SyntaxName,
    pub int_rem: SyntaxName,
    pub int_to_nat: SyntaxName,
    pub flt_to_nat: SyntaxName,
    pub flt_to_int: SyntaxName,
    pub flt_of_le_bytes: SyntaxName,
    pub bytes_get: SyntaxName,
    pub bytes_slice: SyntaxName,
    pub list_get: SyntaxName,
    pub list_set: SyntaxName,
    pub list_slice: SyntaxName,
}

impl BoundedSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        self.rows().into_iter().map(|(_, declared)| declared)
    }

    /// Each of the operations beside the declaration it is called by.
    pub fn rows(self) -> [(BoundedOperation, SyntaxName); 14] {
        let Self {
            nat_div,
            nat_rem,
            nat_to_byte,
            int_div,
            int_rem,
            int_to_nat,
            flt_to_nat,
            flt_to_int,
            flt_of_le_bytes,
            bytes_get,
            bytes_slice,
            list_get,
            list_set,
            list_slice,
        } = self;

        [
            (BoundedOperation::NatDiv, nat_div),
            (BoundedOperation::NatRem, nat_rem),
            (BoundedOperation::NatToByte, nat_to_byte),
            (BoundedOperation::IntDiv, int_div),
            (BoundedOperation::IntRem, int_rem),
            (BoundedOperation::IntToNat, int_to_nat),
            (BoundedOperation::FltToNat, flt_to_nat),
            (BoundedOperation::FltToInt, flt_to_int),
            (BoundedOperation::FltOfLeBytes, flt_of_le_bytes),
            (BoundedOperation::BytesGet, bytes_get),
            (BoundedOperation::BytesSlice, bytes_slice),
            (BoundedOperation::ListGet, list_get),
            (BoundedOperation::ListSet, list_set),
            (BoundedOperation::ListSlice, list_slice),
        ]
    }

    /// The declaration `operation` is called by.
    pub fn declared(&self, operation: BoundedOperation) -> SyntaxName {
        match operation {
            BoundedOperation::NatDiv => self.nat_div,
            BoundedOperation::NatRem => self.nat_rem,
            BoundedOperation::NatToByte => self.nat_to_byte,
            BoundedOperation::IntDiv => self.int_div,
            BoundedOperation::IntRem => self.int_rem,
            BoundedOperation::IntToNat => self.int_to_nat,
            BoundedOperation::FltToNat => self.flt_to_nat,
            BoundedOperation::FltToInt => self.flt_to_int,
            BoundedOperation::FltOfLeBytes => self.flt_of_le_bytes,
            BoundedOperation::BytesGet => self.bytes_get,
            BoundedOperation::BytesSlice => self.bytes_slice,
            BoundedOperation::ListGet => self.list_get,
            BoundedOperation::ListSet => self.list_set,
            BoundedOperation::ListSlice => self.list_slice,
        }
    }

    /// The operation `name` is called for, where it is one of these.
    pub fn operation(&self, name: &Global) -> Option<BoundedOperation> {
        let segments = name.authored()?.segments();

        self.rows()
            .into_iter()
            .find(|(_, declared)| declared.segments.iter().eq(segments))
            .map(|(operation, _)| operation)
    }
}

/// The proof vocabulary the compiler writes into terms it builds itself: the inhabitant it supplies for a discharged obligation, and the propositions it states the bound of an operation by.
#[derive(Debug, Clone, Copy)]
pub struct ProofSyntax {
    pub true_qed: SyntaxName,
    /// The proposition [`ProofSyntax::true_qed`] proves, which the roster declares it at.
    pub true_type: SyntaxName,
    /// The proposition nothing inhabits: what an entry put as a proof is judged at, the claim being that no closed term has it.
    pub false_type: SyntaxName,
    /// The reflection of a decided comparison into a proposition — `Holds(b)`, the equation of `b` with `true`, whose two sides are one on a refined scrutinee, and that is what lets an obligation be discharged without a written proof.
    ///
    /// **Every declaration that stands for an operation states its bound as this one of a decision** ([`BoundedSyntax`]), the decision core's table builds (`Signature::decision`).
    pub holds: SyntaxName,
    /// The step from a proof of `Holds(b)` to the bound an intrinsic operation asks for of `b`, which core states in its own function types and by no declaration: what a declaration that stands for one ([`BoundedSyntax`]) makes of the proof its call hands it, and what a report reads that proof back through.
    pub known_of_holds: SyntaxName,
}

impl ProofSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self {
            true_qed,
            true_type,
            false_type,
            holds,
            known_of_holds,
        } = self;

        [true_qed, true_type, false_type, holds, known_of_holds].into_iter()
    }
}

/// Propositional equality, `/std/Eq`: the family, its one constructor, and the equation turned round.
///
/// A group of its own because more than one feature writes these names: the procedure that proves a bound reads an equation and turns one round, and a derived witness's laws conclude one and close on its constructor. Each reads this group, so the names are filled once.
#[derive(Debug, Clone, Copy)]
pub struct EqualitySyntax {
    pub family: SyntaxName,
    pub refl: SyntaxName,
    pub sym: SyntaxName,
    /// What takes a value at one side of an equation to the other: the step a report names where two types are apart by an equation a law states.
    pub subst: SyntaxName,
    /// What makes two calls of one function equal from its arguments' being: the step a report names where a bound's search holds two calls apart that a law makes equal.
    pub cong: SyntaxName,
}

impl EqualitySyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self {
            family,
            refl,
            sym,
            subst,
            cong,
        } = self;
        [family, refl, sym, subst, cong].into_iter()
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

/// The names the procedure that proves a bound from the facts in scope writes into its proofs — `curios-elab`'s `entailment`. A sum of facts is closed by a theorem of `/std/Int/linear`'s, which checks it by computation ([`LinearSyntax`]); a law by which a fact is read is a declaration of the carrier the bound is at, `/std/Nat/linear`'s ([`NaturalSyntax`]) or `/std/Int/linear`'s ([`IntegerSyntax`]), applied by its name, while an equality the carrier's own `==` decides is crossed through `Eql/Lawful`'s law at the witness the table holds there ([`SyntaxRegistry::eql`]). A proof form is written only where every name it applies is assumed in the context. Inside `/std`, where the vocabulary is elaborated beside its users, `curios-elab`'s walk elaborates the vocabulary first — these names — with every declaration it reads, and offers it to the rest of the unit from then on ([`EntailmentSyntax::targets`]), since any item may omit a bound and no item says so ahead of elaboration.
#[derive(Debug, Clone, Copy)]
pub struct EntailmentSyntax {
    /// A disjunction from its first side, which a bound that is a disjunction is proved by in the case the side holds.
    pub or_first: SyntaxName,
    /// A disjunction from its second side, in the case every side before it fails.
    pub or_second: SyntaxName,
    /// The library's door to the procedure, `/std/prove`: what a written goal's report offers where the bound it stands for holds, the call that asks the procedure again where it is pasted, in place of the proof the procedure wrote, and what the match closing a case no arm reaches is on.
    pub prove: SyntaxName,
    /// The laws cited at `Nat`: those of a bound, and what a truncated subtraction and a division are read through.
    pub natural: NaturalSyntax,
    /// The laws cited at `Int`: those of a bound, what its `abs` is read through, the cases its operand's sign makes, and what a division is.
    pub integer: IntegerSyntax,
    /// `/std/Int/linear`'s theorem, which a sum of facts is closed by, and the formers of what it is applied over.
    pub linear: LinearSyntax,
}

impl EntailmentSyntax {
    /// Every declaration the procedure writes or reads by name: its vocabulary. `eql` is [`SyntaxRegistry::eql`]: the procedure crosses a decided equality to an equation by `Eql/Lawful`'s law, and asks whether that concept is in scope before it writes the crossing, so the concept is of the vocabulary, where its witness at a type resolves as any witness does, where a proof names it. `equality` is [`SyntaxRegistry::equality`]: a hypothesis states an equation in the family, the procedure reads one the other way round for its second bound, and two sides that are one by computation are equated by `refl`. `conjunction` is [`SyntaxRegistry::conjunction`]: a conjunction's guard is read a conjunct at a time, where a split on the first conjunct would leave the second unread, and a conjunction that is a bound is proved conjunct by conjunct and joined. Of `proof` it is `False` alone, which the procedure asks the facts in scope for: the others are written into terms and asked for by none, so they wait for no offer.
    pub fn targets(
        self,
        equality: EqualitySyntax,
        conjunction: ConjunctionSyntax,
        eql: EqlSyntax,
        proof: ProofSyntax,
    ) -> impl Iterator<Item = SyntaxName> {
        let Self {
            or_first,
            or_second,
            prove,
            natural,
            integer,
            linear,
        } = self;

        [
            eql.lawful.eq.concept,
            equality.family,
            equality.refl,
            equality.sym,
            equality.cong,
            proof.false_type,
            or_first,
            or_second,
            prove,
        ]
        .into_iter()
        .chain(conjunction.targets())
        .chain(natural.targets())
        .chain(integer.targets())
        .chain(linear.targets())
    }
}

/// The laws of a bound the procedure cites at each carrier, as it applies them: each takes its operands as arguments, and the procedure passes them all, so nothing is left to inference.
#[derive(Debug, Clone, Copy)]
pub struct BoundLaws {
    /// Two bounds multiplied, `a * d + b * c <= a * c + b * d` from `a <= b` and `c <= d`: a product of two facts, for a multiplier that is no literal.
    pub le_mul: SyntaxName,
    /// An equation's bound: `a = b` gives `a <= b`, the equation a decided equality is by `Eql/Lawful`'s law ([`SyntaxRegistry::eql`]) among them.
    pub le_of_eq: SyntaxName,
    /// `Bool/not(a <= b)` gives `b + 1 <= a`: the bound a `<=` that came back `false` gives, in a guard's false arm and in the negated goal's.
    pub le_of_not: SyntaxName,
    /// `a <= b` and `a == b` failing give `a < b`: the case of a disequality its loose bound holds in.
    pub lt_of_le_ne: SyntaxName,
    /// `b <= a` and `a == b` failing give `b < a`: the other case, over the one disequality as its scope states it.
    pub lt_of_ge_ne: SyntaxName,
}

impl BoundLaws {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self {
            le_mul,
            le_of_eq,
            le_of_not,
            lt_of_le_ne,
            lt_of_ge_ne,
        } = self;

        [le_mul, le_of_eq, le_of_not, lt_of_le_ne, lt_of_ge_ne].into_iter()
    }
}

/// The laws the procedure cites at `Nat`: `/std/Nat/linear`'s, and the two the library cites too, `/std/Nat/sub/add_back` and `/std/Nat/DivMod/of`.
#[derive(Debug, Clone, Copy)]
pub struct NaturalSyntax {
    /// Those of a bound.
    pub bound: BoundLaws,
    /// `a < b` gives `a <= b`: the case of a truncated subtraction that truncates, its guard loosened to the bound its difference's zero is.
    pub le_of_lt: SyntaxName,
    /// `a <= k + a`: the bound on a minuend that `sub_le` takes to `a - b <= a`, what both cases of a truncated subtraction state of it from above.
    pub le_add_l: SyntaxName,
    /// `a <= b` gives `a + (b - a) = b`: the case of a truncated subtraction that does not truncate.
    pub add_back: SyntaxName,
    /// `a <= b + (a - b)`: the half of the adjunction both cases of a truncated subtraction state, read beside `a - b <= a` before any case is opened.
    pub le_add_sub: SyntaxName,
    /// `a <= b + c` gives `a - b <= c`: the other half, by which a truncated subtraction is at most its minuend and, where it truncates, nought.
    pub sub_le: SyntaxName,
    /// `Nat/DivMod/of(n, d)`, whose fields state Euclid's two facts of a division: `n` is `n / d * d + n % d`, and `n % d` is below `d`.
    pub div_mod: SyntaxName,
}

impl NaturalSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self {
            bound,
            le_of_lt,
            le_add_l,
            add_back,
            le_add_sub,
            sub_le,
            div_mod,
        } = self;

        bound
            .targets()
            .chain([le_of_lt, le_add_l, add_back, le_add_sub, sub_le, div_mod])
    }
}

/// The laws the procedure cites at `Int`, each stated over its operands as arguments: `/std/Int/linear`'s, those of a bound and what a magnitude states of its operand whatever its sign, and the two cases of `abs` an author cites too, `/std/Int/abs/of_non_neg` and `of_neg`.
#[derive(Debug, Clone, Copy)]
pub struct IntegerSyntax {
    /// Those of a bound.
    pub bound: BoundLaws,
    /// `+0 <= a` gives `Int/of_nat(abs(a)) = a`: the case of a magnitude its operand is.
    pub abs_of_non_neg: SyntaxName,
    /// `a < +0` gives `Int/of_nat(abs(a)) = +0 - a`: the case it is the operand negated.
    pub abs_of_neg: SyntaxName,
    /// `a <= Int/of_nat(abs(a))`: what both cases of a magnitude state of its operand.
    pub abs_at_least: SyntaxName,
    /// `+0 - a <= Int/of_nat(abs(a))`: what both cases of a magnitude state of its operand's negation.
    pub abs_at_least_negated: SyntaxName,
    /// `Int/DivMod/of(i, d)`, whose fields state Euclid's two facts of a division: `i` is `i / d * d` and the remainder, which is below the magnitude of `d`.
    pub div_mod: SyntaxName,
}

impl IntegerSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self {
            bound,
            abs_of_non_neg,
            abs_of_neg,
            abs_at_least,
            abs_at_least_negated,
            div_mod,
        } = self;

        bound.targets().chain([
            abs_of_non_neg,
            abs_of_neg,
            abs_at_least,
            abs_at_least_negated,
            div_mod,
        ])
    }
}

/// `/std/Int/linear`, which a sum of facts the procedure weighs is proved by: the theorem, and the formers of the polynomials and of the environment it is applied over.
#[derive(Debug, Clone, Copy)]
pub struct LinearSyntax {
    /// `whole(env, facts, left, right, check)`: where the facts' sum, each weighed, leaves `right - left` a constant no less than nought, which `check` decides by computation, the facts imply `left <= right`, taken a fact's proof at a time.
    pub whole: SyntaxName,
    /// `Poly/atom(place)`: the atom at a place of the environment.
    pub atom: SyntaxName,
    /// `Poly/literal(value)`: an integer.
    pub literal: SyntaxName,
    /// `Poly/add(left, right)`.
    pub add: SyntaxName,
    /// `Poly/sub(left, right)`.
    pub sub: SyntaxName,
    /// `Poly/mul(left, right)`.
    pub mul: SyntaxName,
    /// `Env/leaf(value)`: the value of every place that reaches it.
    pub leaf: SyntaxName,
    /// `Env/branch(pivot, low, high)`: the places below `pivot` answered by `low`, and the rest by `high`.
    pub branch: SyntaxName,
}

impl LinearSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self {
            whole,
            atom,
            literal,
            add,
            sub,
            mul,
            leaf,
            branch,
        } = self;

        [whole, atom, literal, add, sub, mul, leaf, branch].into_iter()
    }
}

/// What closes a program is executed through: `/std/Program`'s `execute` method, projected from the witness the closing term's type resolves. Written by `curios-pipeline` around each tail of an authored entry's final term, and read by the elaborator to say what a missing witness of it was needed for.
#[derive(Debug, Clone, Copy)]
pub struct ProgramSyntax {
    pub execute: ConceptMethod,
}

impl ProgramSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self { execute } = self;

        [execute.concept].into_iter()
    }
}

/// What a report names for its reader to write in place of a form that is refused: `/std/Str/concat` and `/std/Fmt/render`, where `+` meets a `Str`. Read by the elaborator's reports alone: no stage builds a term the program holds from them.
#[derive(Debug, Clone, Copy)]
pub struct ReportSyntax {
    pub str_concat: SyntaxName,
    pub fmt_render: SyntaxName,
}

impl ReportSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self {
            str_concat,
            fmt_render,
        } = self;

        [str_concat, fmt_render].into_iter()
    }
}

/// The name the `test` declaration form emits: `/std/Test`, the declared output type of every lowered test. One slot, because a test takes no parameters, so there is no discharge to choose and no description to compare a body against, and what runs the collected tests is a term of the compiler's own, which no name reaches.
#[derive(Debug, Clone, Copy)]
pub struct TestSyntax {
    pub test_type: SyntaxName,
}

impl TestSyntax {
    fn targets(self) -> impl Iterator<Item = SyntaxName> {
        let Self { test_type } = self;

        [test_type].into_iter()
    }
}

/// The blessed set: the concepts the compiler writes a witness body for, each row carrying the names the body it writes applies — but `Eql`'s and `Eql/Lawful`'s, whose row is the two concepts' own group, [`SyntaxRegistry::eql`], every name their bodies write beside its three being a shared group's. [`SyntaxRegistry::derivation_rows`] yields them all.
///
/// A struct of rows rather than a list of them, for the reason this whole registry is one — a row is a named slot, so a derivation added here is a compile error at every fill site until it is filled, where a list would have let a missing row pass every check. That is the drift the roster exists to end, and a list would have relocated it rather than removed it.
///
/// The tag a body writer dispatches on and the vocabulary `curios-lower`'s unused-declaration lint reads are the same value, so the two cannot disagree.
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
/// The body writer and [`Derivation::vocabulary`] both receive [`SyntaxRegistry::string`] and [`ProofSyntax::true_qed`]: `curios_surface::str_literal` constructs the carrier and closes its `Valid` field at every rendered piece, so a derived witness references those shared names too. They have one registry entry each, shared with ordinary string literals.
#[derive(Debug, Clone, Copy)]
pub struct SpellDerivation {
    pub spell: ConceptMethod,
    pub call: SyntaxName,
    pub record: SyntaxName,
    /// What a hidden member spells as, under its mark.
    pub hidden: SyntaxName,
}

/// The names a derived `Cmp` witness body is written with, beside the method of the `Ord` it reads ([`OrdDerivation::ord`]): `Ordering/is_lt` and `is_le`, which read `lt` and `le` off its answer. The row is keyed by `lt`, the concept's first method.
#[derive(Debug, Clone, Copy)]
pub struct CmpDerivation {
    pub lt: ConceptMethod,
    pub is_lt: SyntaxName,
    pub is_le: SyntaxName,
}

/// The names a derived `Ord` witness body is written with, and its laws' in a derived `Ord/Lawful`: its own method, applied to each payload pair; the names the laws' proofs apply ([`OrdLaws`]); and what the comparison takes the payloads' answers in turn through — a match on `Ordering`'s three answers within one constructor, `/std/ops/Ord/by_tag` across two, with `Ordering/eq` filling the arm that cannot be reached because the tags already agreed.
///
/// No string machinery, and deliberately: the match takes the payload answers alone, where `Spell`'s renderers take a constructor path. An `Ordering` has no text to re-parse and no report to read, so the path would be a literal nothing consumes — and carrying one would put every `/std/Str` name back into this row's vocabulary for a value that is never rendered.
#[derive(Debug, Clone, Copy)]
pub struct OrdDerivation {
    pub ord: ConceptMethod,
    pub by_tag: SyntaxName,
    /// The family of the three answers, which the match taking one answer after another is over.
    pub ordering: SyntaxName,
    /// The three answers, which that match has an arm for each of.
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
    pub flips: ConceptMethod,
    /// The law that two values `ord` answers `eq` at are one value.
    pub eq: ConceptMethod,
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
    pub hash: ConceptMethod,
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
    pub mono: ConceptMethod,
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
    pub const fn concept_field(self) -> ConceptMethod {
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

    /// Every concept method a body written by this derivation projects, for the prelude build's field check: the method the lookup keys on, and for the laws of `Eql` and of `Ord` the laws the body proves through each payload's own, with the method they are of. A key's body projects `Ord`'s and `Hash`'s methods too, and a comparison's body `Ord`'s, which their own rows hold.
    fn concept_methods(self) -> Vec<ConceptMethod> {
        match self {
            Derivation::EqlLawful(row) => row.concept_methods().collect(),
            Derivation::Ord(row) => vec![row.ord],
            Derivation::OrdLawful(row) => vec![row.ord, row.laws.flips, row.laws.eq],
            Derivation::Spell(_)
            | Derivation::Eql(_)
            | Derivation::Cmp(_)
            | Derivation::Hash(_)
            | Derivation::Key(_) => vec![self.concept_field()],
        }
    }

    /// Every name a body written by this derivation references, as the identity a lowered `Var` carries — the references `curios-lower`'s unused-declaration lint cannot read off the `Derive` transient, since the body naming them does not exist yet.
    ///
    /// An [`Authored`] rather than a [`SyntaxName`], as the bodies' references are read.
    ///
    /// `registry` is the registry this row is of, for the groups a body shares with other features and the body writer reads there too: [`SyntaxRegistry::string`], for the string literals only `Spell` emits; [`SyntaxRegistry::equality`], for the equations `Eql/Lawful`'s laws and `Ord`'s conclude; [`SyntaxRegistry::conjunction`], for the conjunction `Eql/Lawful`'s laws take apart and join; and [`SyntaxRegistry::proof`], for the inhabitant of `True` a string literal's certificate is and an `Eql` or `Ord` law closes on where a constructor holds nothing.
    pub fn vocabulary(self, registry: &SyntaxRegistry) -> Vec<Authored> {
        let (string, equality, conjunction) =
            (registry.string, registry.equality, registry.conjunction);
        let qed = registry.proof.true_qed;
        // A method named by its path reads its concept: a method is its concept's field, and no declaration.
        let concept = self.concept_field().concept.authored();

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
                        .map(SyntaxName::authored),
                )
                .collect(),
            // The body joins its comparisons by `&&`, which is dispatched and names no global.
            Derivation::Eql(_) => vec![concept],
            // A law's body writes the comparison its `Eql` is held to, so it reads that concept as well.
            Derivation::EqlLawful(row) => [concept, row.eql.concept.authored()]
                .into_iter()
                .chain(
                    conjunction
                        .targets()
                        .chain([equality.family, equality.refl, qed])
                        .map(SyntaxName::authored),
                )
                .collect(),
            // The body reads the order of its own key, so it reads that concept as well.
            Derivation::Cmp(&CmpDerivation {
                lt: _,
                is_lt,
                is_le,
            }) => vec![
                concept,
                registry.derivations.ord.ord.concept.authored(),
                is_lt.authored(),
                is_le.authored(),
            ],
            Derivation::Ord(&OrdDerivation {
                ord: _,
                by_tag,
                ordering,
                lt,
                eq,
                gt,
                laws: _,
            }) => [concept]
                .into_iter()
                .chain(
                    [by_tag, ordering, lt, eq, gt]
                        .into_iter()
                        .map(SyntaxName::authored),
                )
                .collect(),
            // The laws are proved of the order a derivation writes, and the key's `ord`, `lt` and `le` are held to it first, so the body reads `Ord` and `Cmp` as well.
            Derivation::OrdLawful(&OrdDerivation {
                ord,
                by_tag,
                ordering,
                lt,
                eq,
                gt,
                laws,
            }) => {
                let cmp = registry.derivations.cmp;
                [concept, ord.concept.authored(), cmp.lt.concept.authored()]
                    .into_iter()
                    .chain(
                        [
                            by_tag,
                            ordering,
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
                        .map(SyntaxName::authored),
                    )
                    .collect()
            }
            Derivation::Hash(&HashDerivation {
                hash: _,
                position,
                delimited,
            }) => vec![concept, position.authored(), delimited.authored()],
            Derivation::Key(&KeyDerivation {
                mono: _,
                then,
                last,
            }) => {
                let DerivationSyntax { ord, hash, .. } = registry.derivations;
                [
                    concept,
                    ord.ord.concept.authored(),
                    hash.hash.concept.authored(),
                ]
                .into_iter()
                .chain(
                    [
                        then,
                        last,
                        ord.ordering,
                        ord.lt,
                        ord.eq,
                        ord.gt,
                        hash.delimited,
                        equality.family,
                        equality.refl,
                    ]
                    .into_iter()
                    .map(SyntaxName::authored),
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
                ordering,
                lt,
                eq,
                gt,
                laws: _,
            }) => vec![ord.concept, by_tag, ordering, lt, eq, gt],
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
