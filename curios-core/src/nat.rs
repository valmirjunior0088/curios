use {
    super::{
        Atoms, Declaration, Division, Footprint, Intrinsic, ReduceError, Reducer, Subterm, Term,
        int_monomial, product_bound, same_atom, sum_bound,
    },
    curios_algebra::{
        Cancelled, Carrier, Combination, Deduction, Half, Monomial, Operation, Progress,
        Recombination, Summand, Wanted, distribute,
    },
    curios_common::recurse,
    curios_num::{Integer, Natural},
    std::collections::HashMap,
};

/// A type-level natural in successor-floor form: `Zero`, or `Succ(floor, inner)` — a [`Natural`] count of successors stacked on a tail term `inner`, so a closed literal is one node and `x + 3` is `Succ(3, x)`, never a unary chain. Unbounded — the type level pretends ℕ, like `Integer`'s ℤ, and so does every stage below it; the runtime's 31-bit envelope is enforced at one place only, where `curios-emit` materializes a value into an `i31ref`. Reduction keeps the form canonical — nested `Succ` flattened, zero floors collapsed (see `Nat::decompose` and `Nat::rebuild`) — so arithmetic on the floor is [`Natural`] arithmetic.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum Nat<T = Term> {
    Zero,
    Succ(Natural, T),
}

/// A summand's factor as it was read, and the summand itself where it is spelled as [`Nat::scaled`] writes one: what a rebuild restores.
#[derive(Debug, Clone)]
pub struct NatOrigin {
    factor: Term,
    /// The summand and the coefficient it was read at. A rebuild at that coefficient hands the summand back in place of writing its product again, as `int.rs` hands a monomial back as the spine it was read over.
    written: Option<(Natural, Term)>,
}

impl Nat {
    /// A closed literal in canonical form: zero is `Zero`, anything positive is a single `Succ` floor over the literal-zero tail — never a unary chain.
    pub fn new(value: impl Into<Natural>) -> Self {
        let value = value.into();

        if value.is_zero() {
            Nat::Zero
        } else {
            Nat::Succ(value, Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)).into())
        }
    }

    /// The magnitude's bit width when this is a closed literal, and zero when it is symbolic — the operand size a fold's price is computed from, read off the spine without materializing anything.
    pub(crate) fn bits(&self) -> u64 {
        match self.as_literal() {
            Some(value) => value.bits(),
            None => 0,
        }
    }

    /// This literal as a `u64`, when it is closed and fits — the shift amount a price is computed from.
    ///
    /// A `u64` rather than a `usize` because a charge may not differ between the native and wasm32 targets, and `usize` differs; the machine narrowings out of [`Natural`] carry the argument.
    pub(crate) fn to_u64(&self) -> Option<u64> {
        u64::try_from(self.as_literal()?).ok()
    }

    /// The stored magnitude of a closed literal, borrowed. `None` for zero — which carries no magnitude to borrow — and for a symbolic successor floor.
    pub(crate) fn as_literal(&self) -> Option<&Natural> {
        match self {
            Nat::Zero => None,
            Nat::Succ(spine, inner) => match inner.as_ref() {
                Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)) => Some(spine),
                _ => None,
            },
        }
    }

    pub fn to_natural(&self) -> Option<Natural> {
        match self {
            Nat::Zero => Some(Natural::zero()),
            Nat::Succ(spine, inner) => match inner.as_ref() {
                Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)) => Some(spine.clone()),
                _ => None,
            },
        }
    }

    /// `None` on a symbolic operand *or* a zero divisor — never a panic; the reducer reports the zero-divisor case before folding.
    pub(crate) fn checked_div(self, other: Self) -> Option<Self> {
        Some(Self::new(
            self.to_natural()?.div(&other.to_natural()?).ok()?,
        ))
    }

    /// `None` on a symbolic operand or a zero divisor, like [`Nat::checked_div`].
    pub(crate) fn checked_rem(self, other: Self) -> Option<Self> {
        Some(Self::new(
            self.to_natural()?.rem(&other.to_natural()?).ok()?,
        ))
    }

    /// Unbounded bitwise `and`/`or`/`xor` on the infinite binary expansion. ℕ is unbounded at every layer, the running program included, so these impose no width. `None` on a symbolic operand, like [`Nat::checked_div`].
    pub(crate) fn checked_bitand(self, other: Self) -> Option<Self> {
        Some(Self::new(self.to_natural()? & other.to_natural()?))
    }

    pub(crate) fn checked_bitor(self, other: Self) -> Option<Self> {
        Some(Self::new(self.to_natural()? | other.to_natural()?))
    }

    pub(crate) fn checked_bitxor(self, other: Self) -> Option<Self> {
        Some(Self::new(self.to_natural()? ^ other.to_natural()?))
    }

    /// `self << amount` as `self * 2^amount`, unbounded. `None` on a symbolic operand or an `amount` too large to be a shift count.
    pub(crate) fn checked_shl(self, amount: Self) -> Option<Self> {
        Some(Self::new(
            self.to_natural()?
                .shl_within(&amount.to_natural()?, u64::MAX)?,
        ))
    }

    /// `self >> amount` as `⌊self / 2^amount⌋`, total on values — a count past the width answers zero, [`Natural`]'s `>>` — and `None` only on a symbolic operand, like [`Nat::checked_bitand`].
    pub(crate) fn checked_shr(self, amount: Self) -> Option<Self> {
        Some(Self::new(&self.to_natural()? >> &amount.to_natural()?))
    }

    /// View a reduced term as a flat successor floor over a symbolic tail: `term = inner + floor`. A non-`Succ` term — literal zero, a variable, any stuck intrinsic — has floor `0` and is its own `inner`; reduction flattens nested `Succ`, so `inner` is never itself successor-headed. The one-value companion to `spine::peel_nat_pair` (which peels the floor shared by *two* values): this is the seam `Nat/add`, `Nat/sub`, `Nat/mul`, and the comparison family share to act on the floor symbolically, then rebuild a canonical neutral.
    pub fn decompose(term: &Term) -> (Natural, Term) {
        match &**term {
            Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(floor, inner))) => {
                (floor.clone(), inner.clone())
            }
            _ => (Natural::zero(), term.clone()),
        }
    }

    /// A reduced term that is a difference, as its minuend and subtrahend — the operation `curios-algebra`'s `Operation::residual_of` declares the residual of the sum — or `None` for any other term. What is decided through it is the adjunction `a - b <= c` iff `a <= b + c`, which holds at every pair of naturals: the comparison asks the sum's verdict through it (`Comparison::through_residual`, held to values in `curios-algebra`), and the linear view moves a bare difference across its comparison by it ([`crate::LinearViews`]).
    pub(crate) fn residual(term: &Term) -> Option<(Term, Term)> {
        let Subterm::Intrinsic(intrinsic) = &**term else {
            return None;
        };
        let Declaration::Operation {
            carrier: Carrier::Natural,
            operation,
            operands,
        } = intrinsic.algebra()
        else {
            return None;
        };
        if operation.residual_of() != Some(Operation::Sum) {
            return None;
        }
        let [minuend, subtrahend] = operands.as_slice() else {
            return None;
        };
        Some(((*minuend).clone(), (*subtrahend).clone()))
    }

    /// The inverse of [`Nat::decompose`]: `inner + floor`, collapsing a zero floor back to the bare `inner` so the rebuilt term lands in the same normal form `decompose` expects.
    pub(crate) fn rebuild(floor: Natural, inner: Term) -> Term {
        match floor.is_zero() {
            true => inner,
            false => Term::intrinsic(Intrinsic::Nat(Nat::Succ(floor, inner))),
        }
    }

    /// A reduced count read as one generator over the rest: `Some(rest)` when the term carries a positive floor, `None` when it carries none — literal zero, a variable, a stuck intrinsic. The caller tells those two apart with [`Nat::is_zero`], because a count of zero and a count of unknown size mean opposite things to a reader that has to decide whether a generator is there.
    ///
    /// The successor peel a *fill* is taken apart by, shared so `free_monoid`'s destructor and `spine`'s conversion segment cannot come to different answers about what `replicate(n + 1, a)` is. Both need it because a fill is the one packed shape whose leading generator is known without its length being known.
    pub fn peel_succ(term: &Term) -> Option<Term> {
        let (floor, inner) = Self::decompose(term);

        match floor.is_zero() {
            true => None,
            false => Some(Self::rebuild(floor - Natural::from(1usize), inner)),
        }
    }

    /// Whether a reduced term is literal zero — the identity floor.
    pub fn is_zero(term: &Term) -> bool {
        matches!(&**term, Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)))
    }

    /// Whether a reduced term is certainly greater than `summand`: a positive floor over a sum holding `summand` among its summands, at any coefficient. What the inverter's cycle rule reads of a variable met against such a sum: `x ~ x + 1` has no solution, and nor has `x ~ 2 · x + y + 1`.
    pub fn exceeds(term: &Term, summand: &Term) -> bool {
        let (floor, inner) = Self::decompose(term);

        !floor.is_zero()
            && Self::summands(&inner).iter().any(|each| {
                let (coefficient, factor) = Self::literal_factor(each);
                !coefficient.is_zero() && factor == *summand
            })
    }

    /// The summands of a reduced `Nat`'s symbolic inner, flattening the neutral `add` spine, in the order they are written. `NatAdd` hoists every literal floor outward, so no summand reached here is successor-headed. The order matters: [`Nat::sum_over_floor`] folds the list back left-to-right, so reading it left-to-right is what makes read-then-rebuild the identity on a sum already in normal form — a rebuild that reordered would hand the reducer a new term every pass, and that oscillation once overflowed the stack building the prelude.
    pub(crate) fn summands(inner: &Term) -> Vec<Term> {
        curios_tracing::profile!("nat::summands");
        let mut summands = Vec::new();
        let mut pending = vec![inner.clone()];

        while let Some(term) = pending.pop() {
            match &*term {
                Subterm::Intrinsic(Intrinsic::NatAdd(left, right)) => {
                    pending.push(right.clone());
                    pending.push(left.clone());
                }
                _ if Self::is_zero(&term) => {}
                _ => summands.push(term),
            }
        }

        summands
    }

    /// A reduced summand read as `coefficient · factor`: a product with a literal on either side, or the summand itself under the coefficient `1`. The literal side is the left after [`Nat::scaled`], but a product written the other way by a stage that builds terms without reducing them reads the same.
    pub(crate) fn literal_factor(summand: &Term) -> (Natural, Term) {
        if let Subterm::Intrinsic(Intrinsic::NatMul(left, right)) = &**summand {
            if let Some(coefficient) = left.as_nat().and_then(|value| value.to_natural()) {
                return (coefficient, right.clone());
            }
            if let Some(coefficient) = right.as_nat().and_then(|value| value.to_natural()) {
                return (coefficient, left.clone());
            }
        }
        (Natural::one(), summand.clone())
    }

    /// A reduced summand read as a monomial: its literal coefficient and its symbolic factors, the product spine flattened whatever its nesting, with every literal multiplied into the coefficient.
    pub(crate) fn monomial(summand: &Term) -> (Natural, Vec<Term>) {
        let mut coefficient = Natural::one();
        let mut factors = Vec::new();
        let mut pending = vec![summand.clone()];
        while let Some(term) = pending.pop() {
            match &*term {
                Subterm::Intrinsic(Intrinsic::NatMul(left, right)) => {
                    pending.push(right.clone());
                    pending.push(left.clone());
                }
                _ => match term.as_nat().and_then(|value| value.to_natural()) {
                    Some(literal) => coefficient = coefficient * literal,
                    None => factors.push(term),
                },
            }
        }
        (coefficient, factors)
    }

    /// The bare monomial over `factors`, which the caller has already put in canonical order: nested to the left, so `x · y` and `y · x` are one term once sorted. The order is the factors' rank, which is deterministic; the sort is stable, so two distinct factors of one rank keep their written order and simply fail to canonicalize against each other — incompleteness, never a wrong equation. `None` for no factors, since a monomial with none is its coefficient and not a term; [`Nat::multiply`] keys its canonical table on the sorted list and applies the coefficient through [`Nat::scaled`].
    fn spine(factors: &[Term]) -> Option<Term> {
        factors
            .iter()
            .cloned()
            .reduce(|left, right| Term::intrinsic(Intrinsic::nat_mul(left, right)))
    }

    /// The product of two reduced `Nat` terms, in the sum normal form: every summand of one — its floor counted as a constant summand — times every summand of the other, each product a monomial in canonical factor order, and the results summed through [`Nat::sum_over_floor`] so like monomials merge. This is distribution in full — `x · (y + z) = x · y + x · z` for a symbolic `x` — of which the literal-factor floor law, the unit and annihilation laws and the nested-factor fold are the special cases, each of which the value grid still states on its own.
    pub(crate) fn multiply(left: &Term, right: &Term) -> Term {
        curios_tracing::profile!("nat::multiply");
        let mut atoms = Atoms::default();
        let left_terms = Self::distributable(&mut atoms, left);
        let right_terms = Self::distributable(&mut atoms, right);
        let (floor, products) = distribute(&left_terms, &right_terms);

        // **One node per distinct monomial, not one per product.** A cross product builds the same monomial many times over — every pair of summands whose factors multiply to it — and a fresh spine per product would be cache-warmed on construction and compared structurally when the sum merges it, since an equal spine built a moment earlier is a different allocation `Rc::ptr_eq` cannot see. A monomial is a list of handles, so a lookup walks nothing, and each handle stands for the one allocation its factor was first read as — which is what makes every element comparison inside the sum a pointer test.
        let mut canonical: HashMap<Monomial, Term> = HashMap::new();
        let summands = products
            .into_iter()
            .map(|(coefficient, monomial)| {
                let spine = canonical
                    .entry(monomial)
                    .or_insert_with_key(|monomial| {
                        let factors = monomial
                            .atoms()
                            .iter()
                            .map(|atom| atoms.term(atom).clone())
                            .collect::<Vec<_>>();
                        Self::spine(&factors).expect("a monomial with a factor")
                    })
                    .clone();
                Self::scaled(coefficient, spine)
            })
            .collect::<Vec<_>>();
        // The two magnitudes that say what distribution in full costs: monomials built against summands kept, the first growing as the square of the second, which is what an eager cross product is.
        curios_tracing::sample!("multiply::products", summands.len() as u64);
        let merged = Self::sum_over_floor(summands, floor);
        curios_tracing::sample!(
            "multiply::merged",
            Self::summands(&Self::decompose(&merged).1).len() as u64
        );
        merged
    }

    /// A reduced `Nat` as the summands a product distributes over: each summand's literal coefficient and its factors as written, and its floor last, a summand over no factor.
    fn distributable(atoms: &mut Atoms, term: &Term) -> Vec<(Natural, Monomial)> {
        let (floor, inner) = Self::decompose(term);
        let mut terms = Self::summands(&inner)
            .iter()
            .map(|summand| {
                let (coefficient, factors) = Self::monomial(summand);
                let factors = factors.iter().map(|factor| atoms.exact(factor)).collect();
                (coefficient, Monomial::new(factors))
            })
            .collect::<Vec<_>>();
        if !floor.is_zero() {
            terms.push((floor, Monomial::new(Vec::new())));
        }
        terms
    }

    /// Whether the fold distributes the product of two reduced `Nat`s: where either holds at most one symbolic summand, its floor counted as none — a literal, a monomial, or one summand over a floor. A product of two symbolic sums is the one the fold leaves stuck and [`Nat::normalize`] distributes on demand, so this is the line both read, stated once; `int_distributes` draws `Int`'s. Read off each sum alone, no product taken apart, so asking it of every node of a monomial costs the monomial once.
    pub fn distributes(left: &Term, right: &Term) -> bool {
        let symbolic = |operand: &Term| Self::summands(&Self::decompose(operand).1).len();
        symbolic(left) <= 1 || symbolic(right) <= 1
    }

    /// The product of two reduced `Nat`s as the fold takes it: distributed where [`Nat::distributes`] says, and left the stuck product of the two otherwise.
    pub(crate) fn product(left: &Term, right: &Term) -> Term {
        match Self::distributes(left, right) {
            true => Self::multiply(left, right),
            false => Term::intrinsic(Intrinsic::nat_mul(left.clone(), right.clone())),
        }
    }

    /// Whether a reduced `Nat` is the one product the fold leaves stuck: a product of two symbolic sums ([`Nat::distributes`]).
    pub fn stuck_product(term: &Term) -> bool {
        matches!(
            &**term,
            Subterm::Intrinsic(Intrinsic::NatMul(left, right)) if !Self::distributes(left, right)
        )
    }

    /// A reduced `Nat`'s footprint, counted before a fold writes it back: its summands with the floor one of them, their factors, and the bits of their coefficients.
    pub(crate) fn footprint(term: &Term) -> Footprint {
        let (floor, inner) = Self::decompose(term);
        let monomials = Self::summands(&inner)
            .iter()
            .map(Self::monomial)
            .collect::<Vec<_>>();
        Footprint {
            summands: monomials.len() + usize::from(!floor.is_zero()),
            factors: monomials.iter().map(|(_, factors)| factors.len()).sum(),
            bits: monomials
                .iter()
                .map(|(coefficient, _)| coefficient.bits())
                .fold(floor.bits(), u64::saturating_add),
        }
    }

    /// The product of reduced `Nat`s in normal form, as the fold builds it a factor at a time ([`Nat::product`]): the monomial over them written once where each is an atom of the form, and a factor at a time where one is a literal, a sum or a product, whose summands meet the others' where the fold distributes and which stands a stuck product where it does not.
    pub(crate) fn product_of(factors: &[Term]) -> Term {
        let one = || Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
        let atomic = |factor: &Term| {
            !matches!(
                &**factor,
                Subterm::Intrinsic(
                    Intrinsic::Nat(_) | Intrinsic::NatAdd(..) | Intrinsic::NatMul(..)
                )
            )
        };
        if !factors.iter().all(atomic) {
            return factors
                .iter()
                .fold(one(), |product, factor| Self::product(&product, factor));
        }

        let mut atoms = Atoms::default();
        let monomial =
            Monomial::product(factors.iter().map(|factor| atoms.exact(factor)).collect());
        let ordered = monomial
            .atoms()
            .iter()
            .map(|atom| atoms.term(atom).clone())
            .collect::<Vec<_>>();
        Self::spine(&ordered).unwrap_or_else(one)
    }

    /// `coefficient · factor` in normal form: a zero coefficient is `0`, a unit coefficient is the factor itself, and anything else is the product with the literal on the left — so `x · 2` and `2 · x` are one term.
    pub(crate) fn scaled(coefficient: Natural, factor: Term) -> Term {
        if coefficient.is_zero() {
            return Term::intrinsic(Intrinsic::Nat(Nat::Zero));
        }
        match coefficient.is_one() {
            true => factor,
            false => Term::intrinsic(Intrinsic::nat_mul(
                Term::intrinsic(Intrinsic::Nat(Nat::new(coefficient))),
                factor,
            )),
        }
    }

    /// `summands` as a linear combination: like factors merged by adding their coefficients, in first-appearance order, each factor's product spine a monomial of atoms under the carrier's identity (`crate::atoms`). This is the sum normal form — `x + x` is `2 · x`, and `2 · x + 3 · x` is `5 · x` — and it is what makes a sum's like terms definitionally equal rather than merely cancellable against each other. The collection is `curios-algebra`'s; what is read here is which term each summand's factor is, and the factor a merged summand keeps is its first appearance's.
    pub(crate) fn linear(summands: impl IntoIterator<Item = Term>) -> Vec<(Natural, Term)> {
        curios_tracing::profile!("nat::linear");
        let mut atoms = Atoms::default();
        let read = summands
            .into_iter()
            .filter(|summand| !Self::is_zero(summand))
            .map(|summand| Self::summand(&mut atoms, &summand))
            .collect::<Vec<_>>();
        Self::terms_of(Combination::collect(Natural::zero(), read))
    }

    /// A reduced summand as `curios-algebra` reads it: its literal coefficient, and its factor's product spine as a monomial of atoms, the factor and the summand as written the origin a rebuild restores.
    ///
    /// **The atoms are put in their own order, not the spine's.** The product fold orders a spine's factors by the rank of each as written, levels included, so two instances of one polymorphic factor can sort to opposite sides of another and spell one number two ways. An atom's rank is its projected term's, which no level moves, so [`Monomial::product`] puts `g<0> · x` and `g<8> · x` in one order. A factor still holding a literal inside its spine — a term no fold left that way — is read whole, as one atom, so its literal is never dropped from the coefficient.
    fn summand(atoms: &mut Atoms, summand: &Term) -> Summand<Natural, NatOrigin> {
        let (coefficient, factor) = Self::literal_factor(summand);
        let (inner, factors) = Self::monomial(&factor);
        let monomial = match inner.is_one() {
            true => Monomial::product(
                factors
                    .iter()
                    .map(|factor| atoms.handle(Carrier::Natural, factor))
                    .collect(),
            ),
            false => Monomial::new(vec![atoms.handle(Carrier::Natural, &factor)]),
        };
        let written = Self::scaled_as(summand, &coefficient, &factor)
            .then(|| (coefficient.clone(), summand.clone()));
        Summand {
            coefficient,
            monomial,
            origin: NatOrigin { factor, written },
        }
    }

    /// Whether `summand` is spelled `coefficient · factor` as [`Nat::scaled`] writes it: the factor itself under a unit coefficient, and otherwise the product with the literal on its left.
    fn scaled_as(summand: &Term, coefficient: &Natural, factor: &Term) -> bool {
        match &**summand {
            _ if coefficient.is_zero() => false,
            _ if coefficient.is_one() => summand.identity() == factor.identity(),
            Subterm::Intrinsic(Intrinsic::NatMul(left, right)) => {
                right.identity() == factor.identity()
                    && *left == Term::intrinsic(Intrinsic::Nat(Nat::new(coefficient.clone())))
            }
            _ => false,
        }
    }

    /// A reduced `Nat` read as its floor beside the combination of its summands.
    fn combination(atoms: &mut Atoms, term: &Term) -> Combination<Natural, NatOrigin> {
        let (floor, inner) = Self::decompose(term);
        let summands = Self::summands(&inner)
            .iter()
            .map(|summand| Self::summand(atoms, summand))
            .collect::<Vec<_>>();
        Combination::collect(floor, summands)
    }

    /// A combination's summands as the coefficients and factors they were read from.
    fn terms_of(combination: Combination<Natural, NatOrigin>) -> Vec<(Natural, Term)> {
        combination
            .summands
            .into_iter()
            .map(|summand| (summand.coefficient, summand.origin.factor))
            .collect()
    }

    /// A combination's summands written back, each spelled by [`Nat::scaled`] and the summand it was read from where it stands at the coefficient it was read at: a rebuild that changes nothing hands back the node it was given (`documentation/design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md`).
    fn written_of(combination: Combination<Natural, NatOrigin>) -> Vec<Term> {
        combination
            .summands
            .into_iter()
            .map(|summand| match summand.origin.written {
                Some((read, written)) if read == summand.coefficient => written,
                _ => Self::scaled(summand.coefficient, summand.origin.factor),
            })
            .collect()
    }

    /// `summands` over a literal `floor` as the sum normal form writes them back: like terms merged, a remainder beside its multiple recombined by [`Nat::recombine`], and the floor it leaves.
    fn written(summands: &[Term], floor: Natural) -> (Natural, Vec<Term>) {
        let mut atoms = Atoms::default();
        let read = summands
            .iter()
            .filter(|summand| !Self::is_zero(summand))
            .map(|summand| Self::summand(&mut atoms, summand))
            .collect::<Vec<_>>();
        let combination = Self::recombine(&mut atoms, Combination::collect(floor, read));
        (combination.constant.clone(), Self::written_of(combination))
    }

    /// `summands` folded left to right onto `chain`, or onto nothing: the sum normal form's spine, `0` where there is nothing to fold.
    fn chained(chain: Option<Term>, summands: &[Term]) -> Term {
        summands
            .iter()
            .cloned()
            .fold(chain, |chain, summand| {
                Some(match chain {
                    None => summand,
                    Some(chain) => Term::intrinsic(Intrinsic::nat_add(chain, summand)),
                })
            })
            .unwrap_or_else(|| Term::intrinsic(Intrinsic::Nat(Nat::Zero)))
    }

    /// Whether `chain` is `summands` folded left to right, as [`Nat::chained`] writes them.
    fn chains(chain: &Term, summands: &[Term]) -> bool {
        let Some((first, rest)) = summands.split_first() else {
            return false;
        };
        let mut node = chain;
        for summand in rest.iter().rev() {
            match &**node {
                Subterm::Intrinsic(Intrinsic::NatAdd(left, right)) if right == summand => {
                    node = left;
                }
                _ => return false,
            }
        }
        node == first
    }

    /// The sum of `summands` over a literal `floor`, landing in the same normal form [`Nat::decompose`], [`Nat::summands`] and [`Nat::linear`] read back: like terms merged, a remainder beside its multiple recombined by [`Nat::recombine`], each spelled by [`Nat::scaled`] or as it was read, folded left-to-right.
    pub(crate) fn sum_over_floor(summands: Vec<Term>, floor: Natural) -> Term {
        curios_tracing::profile!("nat::sum_over_floor");
        let (floor, written) = Self::written(&summands, floor);
        Self::rebuild(floor, Self::chained(None, &written))
    }

    /// `combination` with Euclid's identity applied until no remainder beside its multiple is left: the arithmetic is `curios-algebra`'s, and what is read here is which summand is a remainder and where the combination holds each monomial of its multiple.
    fn recombine(
        atoms: &mut Atoms,
        mut combination: Combination<Natural, NatOrigin>,
    ) -> Combination<Natural, NatOrigin> {
        while let Some((recombination, dividend)) = Self::euclid_pair(atoms, &combination) {
            combination = combination.recombined(recombination, dividend);
        }
        combination
    }

    /// The first remainder in `combination` held beside at least one copy of its multiple: the recombination the algebra computes for it, and its dividend, read over the combination's atoms.
    ///
    /// A remainder is read in any of its spellings ([`Intrinsic::nat_division`]), `x % d` or a mask of `k` bits, the remainder by `2ᵏ`, whose quotient is the shift by `k`.
    ///
    /// **The multiple is matched in the form the fold leaves it in.** A quotient is one symbolic summand, so `d · (x / d)` is always distributed by the product fold — `(x / (y + 1)) · (y + 1)` is `y · (x / (y + 1)) + x / (y + 1)` — and the wanted monomials are computed the same way, through [`Nat::multiply`], so the two spellings meet. A quotient and a remainder pair on their dividend and divisor and never on their proofs, which each division carries as written and which proof irrelevance makes unobservable; a monomial is compared as a multiset of factors, because the factor order is a structural hash that sees the proof.
    fn euclid_pair(
        atoms: &mut Atoms,
        combination: &Combination<Natural, NatOrigin>,
    ) -> Option<(Recombination<Natural>, Combination<Natural, NatOrigin>)> {
        combination
            .summands
            .iter()
            .enumerate()
            .find_map(|(index, summand)| {
                let Subterm::Intrinsic(intrinsic) = &*summand.origin.factor else {
                    return None;
                };
                let remainder = intrinsic
                    .nat_division()
                    .filter(|division| division.half() == Half::Remainder)?;
                let (_, multiple) =
                    Self::decompose(&Self::multiply(&remainder.divisor(), &remainder.quotient()));

                // The monomials are collected by their atoms and the summand holding each is found by a coarser identity, a quotient in any of its spellings, so two of them may be one summand's: what the multiple wants is stated by the summand, which adds them.
                let mut wanted = Wanted::default();
                for (per_copy, monomial) in Self::linear(Self::summands(&multiple)) {
                    let (at, holding) =
                        combination
                            .summands
                            .iter()
                            .enumerate()
                            .find(|(_, candidate)| {
                                Self::same_monomial(&candidate.origin.factor, &monomial)
                            })?;
                    wanted.want(at, per_copy, holding.coefficient.clone());
                }
                let recombination = Recombination::natural(index, &summand.coefficient, &wanted)?;
                Some((
                    recombination,
                    Self::combination(atoms, remainder.dividend()),
                ))
            })
    }

    /// Whether two monomials have one coefficient and one multiset of factors, a quotient matching a quotient on its dividend and divisor alone — the proof it carries is not part of the number.
    fn same_monomial(left: &Term, right: &Term) -> bool {
        let (left_coefficient, left_factors) = Self::monomial(left);
        let (right_coefficient, mut right_factors) = Self::monomial(right);
        if left_coefficient != right_coefficient || left_factors.len() != right_factors.len() {
            return false;
        }
        left_factors.iter().all(|factor| {
            match right_factors
                .iter()
                .position(|candidate| Self::same_factor(factor, candidate))
            {
                Some(position) => {
                    right_factors.swap_remove(position);
                    true
                }
                None => false,
            }
        })
    }

    /// One factor against another up to universe instances, as [`Nat::linear`] keys them, and a quotient against a quotient in any of its spellings ([`Intrinsic::nat_division`]): on its dividend and divisor, the proof it carries not being part of the number, or as one quotient by a power of two ([`PowerQuotient`]), so `x / 16` is `shr(x, 4)` and `x / (2 · pow(2, k))` is `shr(shr(x, k), 1)`.
    fn same_factor(left: &Term, right: &Term) -> bool {
        let same = |left: &Term, right: &Term| same_atom(Carrier::Natural, left, right);
        let quotient = |term: &Term| match &**term {
            Subterm::Intrinsic(intrinsic) => intrinsic
                .nat_division()
                .filter(|division| division.half() == Half::Quotient),
            _ => None,
        };
        match (quotient(left), quotient(right)) {
            (
                Some(Division::Proved {
                    dividend: left_dividend,
                    divisor: left_divisor,
                    ..
                }),
                Some(Division::Proved {
                    dividend: right_dividend,
                    divisor: right_divisor,
                    ..
                }),
            ) if same(&left_dividend, &right_dividend) && same(&left_divisor, &right_divisor) => {
                true
            }
            (Some(_), Some(_)) => PowerQuotient::of(left)
                .zip(PowerQuotient::of(right))
                .is_some_and(|(left, right)| left.same(&right)),
            _ => same(left, right),
        }
    }

    /// [`Nat::sum_over_floor`] from a combination already merged.
    pub(crate) fn from_linear(combination: Vec<(Natural, Term)>, floor: Natural) -> Term {
        curios_tracing::profile!("nat::from_linear");
        let summands = combination
            .into_iter()
            .map(|(coefficient, factor)| Self::scaled(coefficient, factor))
            .collect::<Vec<_>>();

        Self::rebuild(floor, Self::chained(None, &summands))
    }

    /// A weak-head `Nat` with every product of two symbolic sums distributed, and the result re-merged — the one normalization the fold does not perform on its own, asked for by name where a comparison needs the value: `compare_nat`, the converters' rule for two symbolic `Nat`s, and a structural elimination's stuck scrutinee (`curios-analysis`'s `read_scrutinee`). See `documentation/design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md`.
    ///
    /// The fold keeps every sum merged and every difference cancelled, so this walks only into products and the sums that hold them; a term with no stuck product comes back untouched. A memo keyed on node identity keeps a shared operand distributed once and holds each input alive beside its answer, since an identity is an address; the descent re-enters [`recurse`] per level. A product it distributes is charged as the fold charges one, by what distribution writes (`product_bound`), and a monomial the fold already wrote is handed back as it stands.
    ///
    /// **The term is forced once, at its root.** A fold forces its operands before it writes, so every node under a weak-head `Nat` is weak-head already. Forcing each on the way down would probe the reducer's table at every level, by a comparison as long as the node's subtree: a square of a monomial's degree, to be told what it was handed.
    pub fn normalize(reducer: &mut impl Reducer, term: Term) -> Result<Term, ReduceError> {
        let mut memo: HashMap<usize, (Term, Term)> = HashMap::new();
        let reduced = reducer.reduce_forced(term)?;
        Self::normalize_within(reducer, reduced, &mut memo)
    }

    /// [`Nat::normalize`] of a term that is weak-head already, as every node under one is.
    fn normalize_within(
        reducer: &mut impl Reducer,
        reduced: Term,
        memo: &mut HashMap<usize, (Term, Term)>,
    ) -> Result<Term, ReduceError> {
        recurse(|| {
            let key = reduced.identity();
            if let Some((_, done)) = memo.get(&key) {
                return Ok(done.clone());
            }
            let result = match &*reduced {
                Subterm::Intrinsic(Intrinsic::NatMul(left, right)) => {
                    let read = (left.clone(), right.clone());
                    let left = Self::normalize_within(reducer, left.clone(), memo)?;
                    let right = Self::normalize_within(reducer, right.clone(), memo)?;
                    // A product neither operand of which changed, and which the fold distributes, is what the fold wrote and stands as it left it; a product of two symbolic sums is distributed here, and charged as the fold charges one.
                    let standing =
                        read.0 == left && read.1 == right && Self::distributes(&left, &right);
                    match standing {
                        true => reduced.clone(),
                        false => {
                            reducer.spend(product_bound(
                                &Self::footprint(&left),
                                &Self::footprint(&right),
                            ))?;
                            Self::multiply(&left, &right)
                        }
                    }
                }
                Subterm::Intrinsic(Intrinsic::NatAdd(..))
                | Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(..))) => {
                    let (floor, inner) = Self::decompose(&reduced);
                    let read = Self::summands(&inner);
                    let summands = read
                        .iter()
                        .map(|summand| Self::normalize_within(reducer, summand.clone(), memo))
                        .collect::<Result<Vec<_>, _>>()?;
                    // A sum no product changed stands as the fold left it; one that changed is written back, and charged as a sum is. A summand a product distributed into is a sum of its own, so its floor and its summands are merged into this sum's: the floor is then all the sum holds past its symbolic summands, which a successor's elimination reads.
                    match summands == read {
                        true => reduced.clone(),
                        false => {
                            let mut floor = floor;
                            let mut merged = Vec::with_capacity(summands.len());
                            for summand in &summands {
                                let (inner_floor, inner) = Self::decompose(summand);
                                floor += inner_floor;
                                merged.extend(Self::summands(&inner));
                            }
                            reducer.spend(sum_bound(merged.len()))?;
                            Self::sum_over_floor(merged, floor)
                        }
                    }
                }
                _ => reduced.clone(),
            };
            memo.insert(key, (reduced, result.clone()));
            Ok(result)
        })
    }

    /// Whether a weak-head `Nat` holds a product of two symbolic sums somewhere under its sums and products — the one shape [`Nat::normalize`] changes.
    pub fn has_stuck_product(term: &Term) -> bool {
        let mut pending = vec![term.clone()];
        while let Some(term) = pending.pop() {
            match &*term {
                Subterm::Intrinsic(Intrinsic::NatMul(left, right)) => {
                    if !Self::distributes(left, right) {
                        return true;
                    }
                    pending.push(left.clone());
                    pending.push(right.clone());
                }
                Subterm::Intrinsic(Intrinsic::NatAdd(l, r)) => {
                    pending.push(l.clone());
                    pending.push(r.clone());
                }
                Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(_, inner))) => {
                    pending.push(inner.clone())
                }
                _ => {}
            }
        }
        false
    }

    /// The sum of two already-reduced `Nat` terms, landing in the normal form [`Nat::decompose`] and [`Nat::summands`] read back: the literal floors added and hoisted outward, the symbolic summands juxtaposed.
    ///
    /// The one place a sum is needed *without* a reducer in hand. `spine`'s window fusion adds two lengths while flattening a value for comparison, and a flattening walk cannot re-enter reduction — so the form has to be constructed rather than folded into. Stating it here is what keeps it this module's invariant instead of a second opinion about it held next door: a fused window's length is then the same term `NatAdd`'s fold would have produced, which is what lets it still compare against an unfused window's.
    ///
    /// **A sum is written over the chain it extends.** Where the merged summands begin with the left operand's own, unchanged and in their order, the rest are folded onto the left operand's chain itself, as a rebuild that changes nothing hands back the node it was given; the term is the one [`Nat::sum_over_floor`] writes. So a stuck sum one summand longer holds the sum it extends, and a reduction of a long sum builds its graph a summand at a time where a copy of the chain at each level would build its square, which every walk and table over the reduct would then pay again (`documentation/design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md`).
    pub(crate) fn sum(left: &Term, right: &Term) -> Term {
        curios_tracing::profile!("nat::sum");
        let (floor_left, inner_left) = Nat::decompose(left);
        let (floor_right, inner_right) = Nat::decompose(right);

        let mut summands = Self::summands(&inner_left);
        let held = summands.len();
        summands.extend(Self::summands(&inner_right));

        let (floor, written) = Self::written(&summands, floor_left + floor_right);
        let extended = written
            .get(..held)
            .is_some_and(|kept| Self::chains(&inner_left, kept));
        let inner = match extended {
            true => Self::chained(Some(inner_left), &written[held..]),
            false => Self::chained(None, &written),
        };
        Self::rebuild(floor, inner)
    }

    /// Strip what both operands carry in common, so residuals decide where the originals could not: `x + a` against `x + b` becomes `a` against `b`.
    ///
    /// **Why it is sound for every consumer.** `Nat` under `+` is a cancellative commutative monoid. Every order relation reads through it — `x + a ⋈ x + b` iff `a ⋈ b` — and so does truncated subtraction: either `a ≥ b`, where both differences are `a - b` because the `x` cancels in the borrow, or `a < b`, where `x + a < x + b` makes both sides zero. So removing a common addend preserves the answer rather than approximating it.
    ///
    /// **A multiset, never a set.** `a + a + b` against `a + c` cancels *one* `a` and leaves `a + b` against `c`. Cancelling both would read `a + b ⋈ c` off `a + a + b ⋈ a + c`, which is false — and false definitional equations are the route this file's soundness board records as reaching `False` by congruence.
    ///
    /// **Summands pair by equality up to universe instances.** A definitionally equal pair spelled two ways still does not cancel — the match does not reduce candidates against each other, so incompleteness in that direction costs reductions and never correctness. What it *does* see through is an instance, because two occurrences of a polymorphic name are independently instantiated and would otherwise be two terms: `len(xs)` written twice never cancels against itself, and every bound mentioning one stays stuck. Erasing before the comparison is [`crate::project_erased_universes`], and what licenses it here is the carrier rather than erasure: Core offers no elimination from a type or a level into a `Nat`, so two summands differing only in their instances denote one number. That is not true of terms in general — `Type u` is a value that differs by its level — which is why the same projection is unsound as a refinement key, as `documentation/design/soundness/case-equations-and-their-key.md` records.
    ///
    /// The literal floors cancel by the same law, which is why the minimum comes off both: it is the one-summand case of the same rule, and doing it here rather than at each consumer is what keeps the two spellings from drifting.
    ///
    /// The mathematics is `curios-algebra`'s `Combination::cancel_common`; what is decided here is which terms are one atom, and which terms the residuals are rebuilt from.
    pub(crate) fn cancel_common(left: &Term, right: &Term) -> (Term, Term) {
        Self::rebuild_cancelled(Self::cancellation(left, right), left, right)
    }

    /// What `left = right` concludes over `Nat`, with its residuals rebuilt as terms: the cancellation as the peel reads it, timed under the one span every cancellation passes through.
    pub(crate) fn cancellation_deduced(left: &Term, right: &Term) -> Deduction<(Term, Term)> {
        Self::cancellation(left, right)
            .deduction()
            .map(|cancelled| Self::rebuild_cancelled(cancelled, left, right))
    }

    /// Whether two reduced `Nat` terms are certainly one number: syntactic identity first, then the cancellation, which reads every summand up to universe instances — so `len(xs)` is one number at every instance, bare or inside a sum. `false` declines; it never claims the two differ.
    pub fn same(left: &Term, right: &Term) -> bool {
        if left == right {
            return true;
        }
        matches!(
            Self::cancellation(left, right).deduction(),
            Deduction::Equal
        )
    }

    /// `left` against `right` read over one table of atoms, with what they share taken off both.
    pub(crate) fn cancellation(left: &Term, right: &Term) -> Cancelled<Natural, NatOrigin> {
        curios_tracing::profile!("nat::cancel_common");
        let mut atoms = Atoms::default();
        let left = Self::combination(&mut atoms, left);
        let right = Self::combination(&mut atoms, right);
        left.cancel_common(right)
    }

    /// The terms a cancellation of `left` against `right` leaves.
    ///
    /// **A pass that cancels no summand hands its inners back untouched.** Rebuilding through [`Nat::from_linear`] re-associates and reorders a sum — `a + (b + c)` comes back as `(c + b) + a`, and again as `(a + b) + c` — so a stuck comparison rebuilt from reordered operands is a *different* term, which the caller reduces again, reorders again, and never settles. Taking the floors off the original inners is what the comparison family did before summands were read at all, and it is stable because it rewrites nothing below the floor.
    pub(crate) fn rebuild_cancelled(
        cancelled: Cancelled<Natural, NatOrigin>,
        left: &Term,
        right: &Term,
    ) -> (Term, Term) {
        let rebuild = |combination: Combination<Natural, NatOrigin>| {
            let floor = combination.constant.clone();
            Self::rebuild(floor, Self::chained(None, &Self::written_of(combination)))
        };
        match cancelled.progress {
            Progress::Summands => (rebuild(cancelled.left), rebuild(cancelled.right)),
            Progress::Nothing | Progress::Constant => (
                Self::rebuild(cancelled.left.constant, Self::decompose(left).1),
                Self::rebuild(cancelled.right.constant, Self::decompose(right).1),
            ),
        }
    }

    /// How many summands [`Nat::rebuild_cancelled`] writes back for `cancelled`: both residuals where a summand cancelled, and none where only the floors moved.
    pub(crate) fn residuals(cancelled: &Cancelled<Natural, NatOrigin>) -> usize {
        match cancelled.progress {
            Progress::Summands => cancelled.left.summands.len() + cancelled.right.summands.len(),
            Progress::Nothing | Progress::Constant => 0,
        }
    }
}

/// A quotient by a power of two read as one, at `Nat` or at `Int`: its innermost dividend, under the count its divisor is two to, summed over every right shift and every division by a power of two nested in it — `shr(x / 4, k)` is `x` under `k + 2`, a nest being one quotient by the product of its divisors as Euclid divides, at either carrier. The count is held as a literal floor beside each monomial's coefficient, so two spellings of one count compare alike.
pub struct PowerQuotient {
    carrier: Carrier,
    dividend: Term,
    floor: Natural,
    monomials: Vec<(Natural, Term)>,
}

impl PowerQuotient {
    /// `term` read so; `None` where it is no quotient by a power of two. A nest is read within one carrier.
    pub fn of(term: &Term) -> Option<Self> {
        let Subterm::Intrinsic(intrinsic) = &**term else {
            return None;
        };
        let mut read = PowerQuotient {
            carrier: intrinsic.division()?.carrier(),
            dividend: term.clone(),
            floor: Natural::zero(),
            monomials: Vec::new(),
        };
        let mut nested = false;
        while let Subterm::Intrinsic(intrinsic) = &*read.dividend {
            let division = intrinsic
                .division()
                .filter(|division| division.carrier() == read.carrier);
            let dividend = match division {
                Some(Division::Shifted { value, count, .. }) => {
                    read.add_count(&count);
                    value
                }
                Some(Division::Proved {
                    dividend,
                    divisor,
                    half: Half::Quotient,
                    ..
                }) if read.add_power(&divisor) => dividend,
                _ => break,
            };
            read.dividend = dividend;
            nested = true;
        }
        nested.then_some(read)
    }

    /// A count as the fold leaves it, a floor over summands, each read as a coefficient on a monomial.
    fn add_count(&mut self, count: &Term) {
        let (floor, inner) = Nat::decompose(count);
        self.floor += &floor;
        for summand in Nat::summands(&inner) {
            let (coefficient, monomial) = Nat::literal_factor(&summand);
            match self
                .monomials
                .iter_mut()
                .find(|(_, known)| same_atom(Carrier::Natural, known, &monomial))
            {
                Some((sum, _)) => *sum += &coefficient,
                None => self.monomials.push((coefficient, monomial)),
            }
        }
    }

    /// The count `divisor` is two to, where it is one: a literal power of two times powers of two to a count each, as the fold leaves `pow(2, k + 1)`, each widened at `Int`. `false`, and nothing added, otherwise.
    fn add_power(&mut self, divisor: &Term) -> bool {
        let (coefficient, factors) = match self.carrier {
            Carrier::Integer => {
                let (coefficient, factors) = int_monomial(divisor);
                if coefficient.sign() != Integer::from(1i32) {
                    return false;
                }
                let natural = |factor: &Term| match &**factor {
                    Subterm::Intrinsic(Intrinsic::NatToInt(natural)) => Some(natural.clone()),
                    _ => None,
                };
                let Some(factors) = factors.iter().map(natural).collect::<Option<Vec<_>>>() else {
                    return false;
                };
                (coefficient.magnitude(), factors)
            }
            _ => Nat::monomial(divisor),
        };
        let Some(floor) = coefficient.power_of_two_exponent() else {
            return false;
        };
        let two = Natural::from(2u32);
        let exponents = factors
            .iter()
            .map(|factor| match &**factor {
                Subterm::Intrinsic(Intrinsic::NatPow(base, exponent))
                    if base.as_nat().and_then(|base| base.to_natural()) == Some(two.clone()) =>
                {
                    Some(exponent.clone())
                }
                _ => None,
            })
            .collect::<Option<Vec<_>>>();
        let Some(exponents) = exponents else {
            return false;
        };
        self.floor += &Natural::from(floor);
        for exponent in &exponents {
            self.add_count(exponent);
        }
        true
    }

    /// One dividend under one count, at one carrier.
    pub fn same(&self, other: &PowerQuotient) -> bool {
        self.carrier == other.carrier
            && same_atom(self.carrier, &self.dividend, &other.dividend)
            && self.floor == other.floor
            && self.monomials.len() == other.monomials.len()
            && self.monomials.iter().all(|(coefficient, monomial)| {
                other.monomials.iter().any(|(theirs, known)| {
                    theirs == coefficient && same_atom(Carrier::Natural, known, monomial)
                })
            })
    }
}

#[cfg(test)]
mod tests;
