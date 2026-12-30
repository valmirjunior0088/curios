//! A law the search for a proof applies by itself: what one is, read off the type a definition states, and the two calls it is found by.
//!
//! **A law says what one call over another comes to.** `List/concat/length` states `Eq()(List/length([..a, ..b]), List/length(a) + List/length(b))`: on its left one call, `List/length`, over one other, the concatenation, the two handed the law's parameters and nothing else; on its right arithmetic over numbers, parameters, and calls handed nothing but parameters. So the two calls a program makes say which law is of them and what it is handed, a proof it asks for among it, since a call holds the proof of the bound it was asked for ([`Law::stated`]).
//!
//! **Found by the two calls, and matched against nothing.** A unit files its laws by what the two call ([`Law::calls`]), and a search asks for the ones at the two it met ([`CallOver`]). What a law leaves is calls on parts of what the two were on ([`left_by`]), and each is asked of once ([`CallOver::asked`]), so looking them up in turn comes to an end.
//!
//! **Read once, as its definition is published.** What is filed is where each parameter stands in the two calls, so a look-up reads no term of another unit.

use {
    crate::{Context, handed},
    curios_common::{InfixOp, Plicity},
    curios_core::{
        Apply, Build, Field, Free, Func, FuncType, Global, HeadKey, Instance, Intrinsic, Nat, Proj,
        Sequence, Subterm, Term,
    },
    curios_surface::{BoundedOperation, Lowered, SyntaxRegistry, embed},
    std::{collections::HashSet, ops::Range},
};

/// An operation of the language over runs of values, which a law may be of: one that builds a list or bytes, or one that reads one. An operation of arithmetic is none, since the search reads each by itself.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[curios_archive::archived]
pub enum RunOperation {
    ListLength,
    ListGet,
    ListFold,
    ListSlice,
    ListSet,
    ListMap,
    ListConcat,
    BytesLength,
    BytesGet,
    BytesSlice,
    BytesReplicate,
    BytesConcat,
}

impl RunOperation {
    /// The operation `node` is, where it is one. A literal is a value, and an append reduces to the concatenation it is.
    fn of(node: &Intrinsic) -> Option<Self> {
        Some(match node {
            Intrinsic::ListLen { .. } => Self::ListLength,
            Intrinsic::ListGet { .. } => Self::ListGet,
            Intrinsic::ListFold { .. } => Self::ListFold,
            Intrinsic::ListSlice { .. } => Self::ListSlice,
            Intrinsic::ListSet { .. } => Self::ListSet,
            Intrinsic::ListMap { .. } => Self::ListMap,
            Intrinsic::ListConcat { .. } => Self::ListConcat,
            Intrinsic::BytesLen(_) => Self::BytesLength,
            Intrinsic::BytesGet { .. } => Self::BytesGet,
            Intrinsic::BytesSlice { .. } => Self::BytesSlice,
            Intrinsic::BytesReplicate { .. } => Self::BytesReplicate,
            Intrinsic::BytesConcat { .. } => Self::BytesConcat,
            _ => return None,
        })
    }

    /// The operation over runs `operation` is, where it is one.
    fn of_bounded(operation: BoundedOperation) -> Option<Self> {
        Some(match operation {
            BoundedOperation::BytesGet => Self::BytesGet,
            BoundedOperation::BytesSlice => Self::BytesSlice,
            BoundedOperation::ListGet => Self::ListGet,
            BoundedOperation::ListSet => Self::ListSet,
            BoundedOperation::ListSlice => Self::ListSlice,
            BoundedOperation::NatDiv
            | BoundedOperation::NatRem
            | BoundedOperation::NatToByte
            | BoundedOperation::IntDiv
            | BoundedOperation::IntRem
            | BoundedOperation::IntToNat
            | BoundedOperation::FltToNat
            | BoundedOperation::FltToInt
            | BoundedOperation::FltOfLeBytes => return None,
        })
    }

    /// The places of the values among what it is handed, which the types of what a list holds stand before and the proof of its bound after. The run a reading one reads is the first.
    fn values(self) -> Range<usize> {
        match self {
            Self::BytesLength => 0..1,
            Self::BytesGet | Self::BytesReplicate | Self::BytesConcat => 0..2,
            Self::BytesSlice => 0..3,
            Self::ListLength => 1..2,
            Self::ListGet | Self::ListConcat => 1..3,
            Self::ListSlice | Self::ListSet => 1..4,
            Self::ListMap => 2..4,
            Self::ListFold => 2..5,
        }
    }

    /// Whether it builds a run, where every other reads one.
    fn builds(self) -> bool {
        match self {
            Self::ListSlice
            | Self::ListSet
            | Self::ListMap
            | Self::ListConcat
            | Self::BytesSlice
            | Self::BytesReplicate
            | Self::BytesConcat => true,
            Self::ListLength
            | Self::ListGet
            | Self::ListFold
            | Self::BytesLength
            | Self::BytesGet => false,
        }
    }
}

/// What a call calls, as a law is filed by it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[curios_archive::archived]
pub enum Called {
    /// A declaration.
    Declared(Global),
    /// An operation of the language, which is a node of Core and no unit's declaration.
    Operation(RunOperation),
}

impl Called {
    /// What a call of `name` calls, `supplied` being the body of its declaration where a root the compiler supplies holds it, which is the operation it is of, and none where an author wrote it: the function `name` is then, unless it stands for an operation that holds a proof ([`BoundedSyntax`](curios_surface::BoundedSyntax)).
    pub fn by(syntax: &SyntaxRegistry, name: &Global, supplied: Option<&Term>) -> Self {
        let of_body = |body: &Term| match &**body {
            Subterm::Func(Func { telescope }) => match &**telescope.terminal() {
                Subterm::Intrinsic(node) => RunOperation::of(node),
                _ => None,
            },
            _ => None,
        };
        let operation = match supplied {
            Some(body) => of_body(body),
            None => syntax
                .bounded
                .operation(name)
                .and_then(RunOperation::of_bounded),
        };

        operation.map_or(Self::Declared(*name), Self::Operation)
    }
}

/// A call: what it calls, everything it is handed, and the places of the values among that, the rest being types, witnesses and proofs.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct Call {
    called: Called,
    handed: Vec<Term>,
    values: Vec<usize>,
}

impl Call {
    /// The call `term` is. An operation is one whether it stands as its node or as the declaration of it a program calls, which is handed what the node holds in the order the node holds it ([`BoundedSyntax`](curios_surface::BoundedSyntax)).
    fn of(context: &Context, term: &Term) -> Option<Self> {
        let (head, arguments) = match &**term {
            Subterm::Intrinsic(node) => return Self::of_node(context, node),
            Subterm::Apply(Apply { head, arguments }) => (head, arguments),
            _ => return None,
        };
        let Subterm::Instance(Instance { name, .. }) = &**head else {
            return None;
        };
        let handed = arguments
            .iter()
            .map(|argument| argument.term.clone())
            .collect::<Vec<_>>();
        if context.is_supplied(name) {
            let operation = context.operation(name, &handed)?;

            return match &*operation {
                Subterm::Intrinsic(node) => Self::of_node(context, node),
                _ => None,
            };
        }

        if let Some(operation) = context.syntax().bounded.operation(name) {
            let operation = RunOperation::of_bounded(operation)?;
            // The proof stands after the values. A call handed anything else is of a declaration being rewritten, and typing refuses one of the two.
            if handed.len() != operation.values().end + 1 {
                return None;
            }

            return Some(Self {
                called: Called::Operation(operation),
                handed,
                values: operation.values().collect(),
            });
        }

        Some(Self {
            called: Called::Declared(*name),
            values: (0..arguments.len())
                .filter(|&place| arguments[place].plicity == Plicity::Explicit)
                .collect(),
            handed,
        })
    }

    /// The call `node` is, where it is an operation over runs. A concatenation is one of its first part and of what follows it, however many it joins, and an operation is handed the proof its bound was asked for by, which its node holds a step from.
    fn of_node(context: &Context, node: &Intrinsic) -> Option<Self> {
        let operation = RunOperation::of(node)?;
        let parted = |run: Sequence, operands: &[Term]| {
            let (first, rest) = operands.split_first()?;

            Some([first.clone(), run.concat(rest.to_vec())])
        };
        let handed = match node {
            Intrinsic::ListConcat { element, operands } => {
                let [first, rest] = parted(Sequence::List(element.clone()), operands)?;

                vec![element.clone(), first, rest]
            }
            Intrinsic::BytesConcat { operands } => parted(Sequence::Bytes, operands)?.to_vec(),
            _ => {
                let mut handed_over = node.operands().into_iter().cloned().collect::<Vec<_>>();
                if let Some((slot, proof)) = handed(context, node) {
                    handed_over[slot] = proof;
                }

                handed_over
            }
        };

        Some(Self {
            called: Called::Operation(operation),
            handed,
            values: operation.values().collect(),
        })
    }

    /// The places a call it is over may stand at: any value's of a declaration's call, and of a reading operation's the run it reads. One that builds a run is no number, so a law is of none.
    fn open(&self) -> &[usize] {
        match self.called {
            Called::Declared(_) => &self.values,
            Called::Operation(operation) if operation.builds() => &[],
            Called::Operation(_) => &self.values[..1],
        }
    }
}

/// One call over another, as a law of the two is looked up and handed what they hold.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct CallOver {
    outer: Call,
    /// The place of the inner call among what the outer one is handed.
    place: usize,
    inner: Call,
    /// The inner call as it stands there.
    within: Term,
}

impl CallOver {
    /// Each way `term` is one call over another: at every place such a call may stand, a local looked through to what it stands for.
    pub fn each(context: &Context, term: &Term) -> Vec<Self> {
        let Some(outer) = Call::of(context, term) else {
            return Vec::new();
        };

        outer
            .open()
            .iter()
            .filter_map(|&place| {
                let within = standing_for(context, &outer.handed[place]);
                let inner = Call::of(context, &within)?;
                let builds = match inner.called {
                    Called::Declared(_) => true,
                    Called::Operation(operation) => operation.builds(),
                };

                builds.then(|| Self {
                    outer: outer.clone(),
                    place,
                    inner,
                    within,
                })
            })
            .collect()
    }

    /// What the two call, the inner one first, as [`Law::calls`] files a law.
    pub fn calls(&self) -> (Called, Called) {
        (self.inner.called, self.outer.called)
    }

    /// The values the two are handed but the inner call itself, the outer one's first.
    fn values(&self) -> impl Iterator<Item = &Term> {
        self.handed()
            .filter_map(|(_, term, is_value)| is_value.then_some(term))
    }

    /// Everything the two are handed but the inner call itself, what they hide among it.
    pub fn everything(&self) -> impl Iterator<Item = &Term> {
        self.handed().map(|(_, term, _)| term)
    }

    /// What tells asking for the laws of this from asking for those of another: what the two call, where the inner one stands, the values they are handed, and of what they hide whatever is one of `own`, what the bound's own calls are handed ([`CallOver::everything`]). `filled(@n, x)` and `filled(@m, x)` are two unknowns. What a law works out and hides in a call it leaves, a proof or a number, is told apart from nothing, or a law could leave another without end.
    pub fn asked(&self, own: &HashSet<Term>) -> ((Called, Called), usize, Vec<Option<Term>>) {
        let told = self
            .handed()
            .map(|(_, term, is_value)| (is_value || own.contains(term)).then(|| term.clone()))
            .collect();

        (self.calls(), self.place, told)
    }

    /// Whether either of the two calls a declaration, which reading may open where an operation of the language stands.
    pub fn is_of_a_declaration(&self) -> bool {
        [self.outer.called, self.inner.called]
            .iter()
            .any(|called| matches!(called, Called::Declared(_)))
    }

    /// The inner call, as it stands.
    pub fn within(&self) -> &Term {
        &self.within
    }

    /// Everything the two are handed but the inner call itself, each with where it stands and whether it is a value.
    fn handed(&self) -> impl Iterator<Item = (Fixed, &Term, bool)> {
        let is_value = |call: &Call, at: usize| call.values.contains(&at);
        let outer = self
            .outer
            .handed
            .iter()
            .enumerate()
            .filter(|(at, _)| *at != self.place)
            .map(move |(at, term)| (Fixed::Outer(at), term, is_value(&self.outer, at)));
        let inner = self
            .inner
            .handed
            .iter()
            .enumerate()
            .map(move |(at, term)| (Fixed::Inner(at), term, is_value(&self.inner, at)));

        outer.chain(inner)
    }
}

/// `term`, a local looked through to what it stands for.
fn standing_for(context: &Context, term: &Term) -> Term {
    let mut read = term.clone();
    loop {
        let value = match &*read {
            Subterm::Var(var) => var
                .as_free()
                .and_then(|name| context.var_reduct(name))
                .cloned(),
            _ => None,
        };
        match value {
            Some(value) => read = value,
            None => return read,
        }
    }
}

/// Where a parameter of a law stands in the two calls it is of: at a place among what the outer one is handed, or among what the inner one is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[curios_archive::archived]
enum Fixed {
    Outer(usize),
    Inner(usize),
}

/// A law, as the unit that states it files it: the two calls it is of, and where each of its parameters stands in them.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Law {
    outer: Called,
    /// The place of the inner call among what the outer one is handed.
    place: usize,
    inner: Called,
    /// Each parameter's mark and where it stands, in their order.
    parameters: Vec<(Plicity, Fixed)>,
}

impl Law {
    /// The law `type_`, a definition's, states, where it states one: an equation of two numbers, its left side one call over one call that fix every parameter of it, its right side arithmetic over numbers, parameters and calls handed nothing but parameters. One with a premise of its own fixes it nowhere, and is none.
    pub fn stated(context: &Context, type_: &Term) -> Option<Self> {
        let Subterm::FuncType(FuncType { telescope }) = &**type_ else {
            return None;
        };
        // Asked before the parameters are opened, which of nearly every definition they need not be.
        equated(context, telescope.terminal())?;
        let locals = (0..)
            .map(|index| Free::local(index, None))
            .take(telescope.len())
            .collect::<Vec<_>>();
        let parameters = locals.iter().map(Term::free_var).collect::<Vec<_>>();
        let statement = telescope.open(&parameters.iter().collect::<Vec<_>>());
        let [left, right] = equated(context, &statement)?;
        let of_parameters = |number: &Term| {
            parameters.contains(number)
                // A number a definition holds, `width` over `def width: Nat = 3;`, is a call handed nothing.
                || matches!(&**number, Subterm::Instance(_))
                || Call::of(context, number).is_some_and(|call| {
                    call.values
                        .iter()
                        .all(|&at| parameters.contains(&call.handed[at]))
                })
        };
        if !numbers(context, &right).iter().all(of_parameters) {
            return None;
        }

        CallOver::each(context, &left).into_iter().find_map(|over| {
            // Where each parameter stands, and whether it is shown there.
            let mut fixed = vec![None; parameters.len()];
            for (at, term, is_value) in over.handed() {
                let Some(parameter) = parameters.iter().position(|parameter| parameter == term)
                else {
                    // A value that is no parameter makes a statement of some calls and not of every one. A type, a witness or a proof that is none is the call's own.
                    match is_value {
                        true => return None,
                        false => continue,
                    }
                };
                let is_a_type = telescope
                    .entry_type(parameter)
                    .is_some_and(|type_| type_.ends_in_sort());
                match fixed[parameter] {
                    // One value shown twice makes a statement of some calls as well. One type may stand in both, which are then both of it.
                    Some((_, true)) if is_value && !is_a_type => return None,
                    // What a call hides, a witness, a proof or the length its list is of, its values decide, so it may stand wherever they do, and is read where one of the two shows it.
                    Some((_, is_shown)) if is_shown || !is_value => {}
                    _ => fixed[parameter] = Some((at, is_value)),
                }
            }
            let fixed = fixed
                .into_iter()
                .map(|fixed| fixed.map(|(at, _)| at))
                .collect::<Option<Vec<_>>>()?;
            let (inner, outer) = over.calls();

            Some(Self {
                outer,
                place: over.place,
                inner,
                parameters: telescope.marks().into_iter().zip(fixed).collect(),
            })
        })
    }

    /// What the two calls it is of call, the inner one first: what it is filed by.
    pub fn calls(&self) -> (Called, Called) {
        (self.inner, self.outer)
    }

    /// The call of it, `name` being its own, that says what `over` comes to. `None` where the inner call stands at another place than the law's.
    pub(crate) fn applied(&self, name: Global, over: &CallOver) -> Option<Lowered> {
        if self.place != over.place {
            return None;
        }
        let arguments = self
            .parameters
            .iter()
            .map(|(mark, fixed)| {
                let term = match fixed {
                    Fixed::Outer(at) => over.outer.handed.get(*at),
                    Fixed::Inner(at) => over.inner.handed.get(*at),
                }?;

                Some((*mark, embed(term)))
            })
            .collect::<Option<Vec<_>>>()?;

        Some(Lowered::apply_marked(Lowered::written(name), arguments))
    }
}

/// The calls over calls that `stated`, what a law states of `over`, says it comes to by arithmetic: what is looked up next.
///
/// **Each is handed values that are parts of what the bound was written with**: of the values of `over`, or of `own`, what the bound's own calls are handed. A law may say what a call hides, as a list of `@n` is `n` long, and `n` may be the length of two lists joined. But it may as well work out an argument it hides, `@(n + 1)`, and the next hand that on as one it shows, so a call handed such a value is an unknown like any other and is not followed: what the bound was written with has so many parts.
pub fn left_by(
    context: &Context,
    over: &CallOver,
    stated: &Term,
    own: &HashSet<Term>,
) -> Vec<CallOver> {
    let Some([_, right]) = equated(context, stated) else {
        return Vec::new();
    };
    let is_a_part = |value: &Term| {
        over.values()
            .chain(own)
            .any(|held| held.mentions_term(value))
    };

    numbers(context, &right)
        .iter()
        .flat_map(|number| CallOver::each(context, number))
        .filter(|left| {
            let Call { handed, values, .. } = &left.outer;

            values.iter().all(|&at| is_a_part(&handed[at]))
        })
        .collect()
}

/// The two sides of the equation of numbers `stated` is, as it is written: `Eq()(left, right)` at `Nat` or `Int`, or `Holds(left == right)` there.
fn equated(context: &Context, stated: &Term) -> Option<[Term; 2]> {
    let syntax = context.syntax();
    let equality = Global::Authored(syntax.equality.family.authored());
    let holds = Global::Authored(syntax.proof.holds.authored());

    match &**stated {
        Subterm::InductType(equation) if equation.name == equality => {
            match (equation.params.as_slice(), equation.indices.as_slice()) {
                ([carrier], [left, right]) if is_number(context, carrier) => {
                    Some([left.clone(), right.clone()])
                }
                _ => None,
            }
        }
        Subterm::Apply(Apply { head, arguments }) => match (&**head, arguments.as_slice()) {
            (Subterm::Instance(instance), [decision]) if instance.name == holds => {
                decided_equal(context, &decision.term)
            }
            (Subterm::Apply(family), [left, right]) => match family.arguments.as_slice() {
                [carrier]
                    if matches!(&*family.head, Subterm::Instance(instance) if instance.name == equality)
                        && is_number(context, &carrier.term) =>
                {
                    Some([left.term.clone(), right.term.clone()])
                }
                _ => None,
            },
            _ => None,
        },
        _ => None,
    }
}

/// The two numbers `decision` compares by `==`, as it is written: the operator's method at `Nat`'s witness or `Int`'s, or the operation it is there.
fn decided_equal(context: &Context, decision: &Term) -> Option<[Term; 2]> {
    let Subterm::Apply(Apply { head, arguments }) = &**decision else {
        return None;
    };
    let handed = || {
        arguments
            .iter()
            .map(|argument| argument.term.clone())
            .collect::<Vec<_>>()
    };

    match &**head {
        Subterm::Proj(Proj {
            head: dictionary,
            field: Field::Struct(concept, _),
        }) if *concept == Global::Authored(context.syntax().eql.eql.concept.authored())
            && is_witnessed_of_a_number(dictionary) =>
        {
            handed().try_into().ok()
        }
        Subterm::Instance(instance) => match &*context.operation(&instance.name, &handed())? {
            Subterm::Intrinsic(Intrinsic::NatEql(left, right) | Intrinsic::IntEql(left, right)) => {
                Some([left.clone(), right.clone()])
            }
            _ => None,
        },
        _ => None,
    }
}

/// Whether `dictionary` is a witness declared at `Nat` or at `Int`.
fn is_witnessed_of_a_number(dictionary: &Term) -> bool {
    let Subterm::Instance(instance) = &**dictionary else {
        return false;
    };

    instance
        .name
        .witness_key()
        .is_some_and(|(_, key)| matches!(key.heads(), [HeadKey::Nat | HeadKey::Int]))
}

/// Whether `type_`, as it is written, is `Nat` or `Int`.
fn is_number(context: &Context, type_: &Term) -> bool {
    match &**type_ {
        Subterm::Intrinsic(node) => matches!(node, Intrinsic::NatType | Intrinsic::IntType),
        Subterm::Instance(instance) => context
            .operation(&instance.name, &[])
            .is_some_and(|type_| is_number(context, &type_)),
        _ => false,
    }
}

/// The numbers `term` is arithmetic over, as it is written: every part no operation of arithmetic takes further, and nothing for a literal.
fn numbers(context: &Context, term: &Term) -> Vec<Term> {
    let mut found = Vec::new();
    let mut work = vec![term.clone()];
    while let Some(term) = work.pop() {
        match operated_on(context, &term) {
            Some(operands) => work.extend(operands),
            None => found.push(term),
        }
    }

    found
}

/// What the arithmetic `term` is written as is over, by an operator, by the declaration of an operation or as its node: nothing for a literal. `None` where it is no arithmetic.
fn operated_on(context: &Context, term: &Term) -> Option<Vec<Term>> {
    match &**term {
        Subterm::Intrinsic(node) => Some(match node {
            Intrinsic::Nat(Nat::Zero) | Intrinsic::Int(_) => Vec::new(),
            Intrinsic::Nat(Nat::Succ(_, number)) | Intrinsic::NatToInt(number) => {
                vec![number.clone()]
            }
            Intrinsic::NatAdd(left, right)
            | Intrinsic::NatSub(left, right)
            | Intrinsic::NatMul(left, right)
            | Intrinsic::IntAdd(left, right)
            | Intrinsic::IntSub(left, right)
            | Intrinsic::IntMul(left, right) => vec![left.clone(), right.clone()],
            _ => return None,
        }),
        Subterm::Apply(Apply { head, arguments }) => match &**head {
            Subterm::Proj(Proj {
                field: Field::Struct(concept, _),
                ..
            }) if is_of_arithmetic(context, concept) => Some(
                arguments
                    .iter()
                    .filter(|argument| argument.plicity == Plicity::Explicit)
                    .map(|argument| argument.term.clone())
                    .collect(),
            ),
            Subterm::Instance(instance) => {
                let handed = arguments
                    .iter()
                    .map(|argument| argument.term.clone())
                    .collect::<Vec<_>>();

                operated_on(context, &context.operation(&instance.name, &handed)?)
            }
            _ => None,
        },
        _ => None,
    }
}

/// Whether `concept` is one an operator of arithmetic dispatches through.
fn is_of_arithmetic(context: &Context, concept: &Global) -> bool {
    [
        InfixOp::Add,
        InfixOp::Sub,
        InfixOp::Mul,
        InfixOp::Div,
        InfixOp::Rem,
    ]
    .into_iter()
    .map(|op| context.syntax().operator_method(op).method.concept)
    .any(|operator| *concept == Global::Authored(operator.authored()))
}
