//! Fourier–Motzkin elimination over the integers: non-negative multipliers for the facts whose combination is a false constant, or an assignment satisfying every one of them.
//!
//! **Rows stay exact.** A row `Σ cᵢ·mᵢ + c₀ <= 0` over monomials is combined with another only by positive integer multiples, and divided only by the gcd of every coefficient, its constant and its multipliers together. So one combination is a consequence over the rationals, and every multiplier is an integer the proof scales a fact by.
//!
//! **What a row gives over the integers is handed back, not taken.** Where the coefficients share a factor the constant does not, dividing by it rounds the constant: `2x <= 3` is `x <= 1`. That is no combination of the rows, so a search that ends in an assignment names the first such bound its values break ([`Assignment::rounded`]), and its caller opens a case split on it as on any other.
//!
//! **A monomial is an unknown.** A product of atoms is eliminated as one variable, which is what linear arithmetic over products reads and all it reads.
//!
//! **A case split is opened only where it is needed.** Where the facts and the negated goal are satisfied, the next split its caller read — `b <= a`, for a truncated `a - b` — is opened and each case searched with its own facts added, as `omega` splits ([`plan`]); a refutation is then one combination per case ([`Certificate`]). One whose first case is refuted by nothing the case added refutes without the split, whose other case is then not searched ([`Certificate::Unopened`]): a guard that has no part in a bound costs it one search and not the double of every search after it.
//!
//! **Deterministic, and capped in its own units.** The monomial eliminated next is the one whose elimination derives the fewest rows beyond those it removes, ties broken by the order of monomials, and rows keep the order they were derived in — so one program gets one certificate on every machine. The cap counts derived rows across every case ([`DERIVED_ROWS`]); exhausting it refuses, as the reduction budget does, and never selects anything. Which monomial goes first changes what a search costs, not what it can find: elimination is complete over the rationals in any order.

use {
    crate::{LinearForm, Monomial},
    curios_common::recurse,
    curios_num::{Integer, Natural},
    curios_tracing::profile,
    std::{cmp::Ordering, collections::BTreeMap, fmt, ops::Range},
};

/// The rows one stage of a bound's search may derive before it is passed over, or refuses where it is the last: a count in the theory's units, never the host's.
pub const DERIVED_ROWS: usize = 4096;

/// The divisions one search of a bound may read (`divisions`). Reading some asks the search again over every fact, whose cost is no count of rows.
pub const DIVISIONS: usize = 8;

/// What one search over `<= 0` rows concluded.
pub enum Search {
    /// Multipliers, one per row, whose combination is a positive constant `<= 0`.
    Refuted(Vec<Natural>),
    /// Values that satisfy every row.
    Satisfied(Assignment),
    /// The cap ran out first.
    Exhausted,
}

/// Values every row of a search is satisfied by, and what of the rows they do not keep over the integers.
#[derive(Clone, Debug)]
pub struct Assignment {
    /// A value for every unknown a row names: an integer wherever one lies in the unknown's interval, zero where no row is left to bound it, a rational otherwise.
    pub values: Vec<(Monomial, Rational)>,
    /// The first row derived whose rounding the values break, rounded ([`Row::rounded`]); `None` where they keep every one.
    pub rounded: Option<LinearForm>,
}

/// The two arms of a case split the search may open.
pub struct Arms {
    /// Where the split's decision holds.
    pub holds: Branch,
    /// Where it fails.
    pub fails: Branch,
}

/// One arm of a case split: the forms it adds to the ones the search holds, and the splits that stand in it alone, opened ahead of those after its own.
pub struct Branch {
    pub forms: Vec<LinearForm>,
    pub splits: Vec<Arms>,
}

/// A refutation, per case of the splits it opened.
#[derive(Debug, PartialEq)]
pub enum Certificate {
    /// One combination: a multiplier per form of its case — the forms, then each opened case's own in the order they were opened, then the negated goal's.
    Leaf(Vec<Natural>),
    /// One combination over the forms and what every case of the splits states, with no case opened: a multiplier per form, then per form every case states, then per form of the negated goal.
    Common(Vec<Natural>),
    /// The next split, a refutation in each of its cases. Splits open in order along every path, so the one a `Split` opens is the first its path has not.
    Split {
        holds: Box<Certificate>,
        fails: Box<Certificate>,
    },
    /// A refutation that takes nothing of the next split, which it leaves unopened.
    Unopened(Box<Certificate>),
}

impl Certificate {
    /// Whether this one, of a case, takes anything the case gave it: a form at one of the places `own`, or one of the `splits` that stand in the case alone, which come first of those its path may open.
    fn takes(&self, own: &Range<usize>, splits: usize) -> bool {
        let mut standing = self;
        for _ in 0..splits {
            match standing {
                Certificate::Unopened(certificate) => standing = certificate,
                Certificate::Split { .. } => return true,
                Certificate::Leaf(_) | Certificate::Common(_) => break,
            }
        }

        standing.weighs(own)
    }

    /// This one, of a case it takes nothing of ([`Certificate::takes`]), as one of what the case was opened over.
    fn outside(self, own: &Range<usize>, splits: usize) -> Certificate {
        let mut standing = self;
        for _ in 0..splits {
            standing = match standing {
                Certificate::Unopened(certificate) => *certificate,
                closed => {
                    standing = closed;
                    break;
                }
            };
        }

        standing.without(own)
    }

    /// Whether a combination of this one weighs a form at one of the places `own`.
    fn weighs(&self, own: &Range<usize>) -> bool {
        match self {
            Certificate::Leaf(multipliers) | Certificate::Common(multipliers) => multipliers
                [own.clone()]
            .iter()
            .any(|multiplier| *multiplier != Natural::from(0u32)),
            Certificate::Split { holds, fails } => holds.weighs(own) || fails.weighs(own),
            Certificate::Unopened(certificate) => certificate.weighs(own),
        }
    }

    /// This one over the forms less those at the places `own`, which none of its combinations weighs.
    fn without(self, own: &Range<usize>) -> Certificate {
        let left = |mut multipliers: Vec<Natural>| {
            multipliers.drain(own.clone());
            multipliers
        };
        match self {
            Certificate::Leaf(multipliers) => Certificate::Leaf(left(multipliers)),
            Certificate::Common(multipliers) => Certificate::Common(left(multipliers)),
            Certificate::Split { holds, fails } => Certificate::Split {
                holds: Box::new(holds.without(own)),
                fails: Box::new(fails.without(own)),
            },
            Certificate::Unopened(certificate) => {
                Certificate::Unopened(Box::new(certificate.without(own)))
            }
        }
    }
}

/// What a search over the facts and their case splits concluded.
pub enum Plan {
    Certified(Certificate),
    /// An assignment satisfying every form of a case no split refutes.
    Satisfied(Assignment),
    Exhausted,
}

/// Search `forms` with the negated goal's last for a refutation, opening the splits in `splits` in order, each only where the search without it found an assignment: an assignment that leaves a truncated subtraction free may be one its definition excludes. One budget runs across every case.
///
/// **A split whose case weighs nothing the case added is dropped.** What refutes that case refutes the forms alone, so the split is left unopened and its other case unsearched.
///
/// **What every case states is asked first.** `common` holds what both cases of each split state, and where the forms alone leave an assignment they are searched with it before a case is opened: a sum of `n` operations that turns on no case is one combination, where its cases are `2ⁿ`. Asked after the forms alone, so a bound they refute is refuted as it was, and not inside a case, whose own forms state it.
pub fn plan(
    forms: &[LinearForm],
    negated: &[LinearForm],
    common: &[LinearForm],
    splits: &[Arms],
    budget: &mut usize,
) -> Plan {
    let with_goal = forms.iter().chain(negated).cloned().collect::<Vec<_>>();
    let assignment = match refute(&with_goal, budget) {
        Search::Refuted(multipliers) => return Plan::Certified(Certificate::Leaf(multipliers)),
        Search::Exhausted => return Plan::Exhausted,
        Search::Satisfied(assignment) => assignment,
    };
    if !common.is_empty() {
        let with_common = forms
            .iter()
            .chain(common)
            .chain(negated)
            .cloned()
            .collect::<Vec<_>>();
        match refute(&with_common, budget) {
            Search::Refuted(multipliers) => {
                return Plan::Certified(Certificate::Common(multipliers));
            }
            Search::Exhausted => return Plan::Exhausted,
            Search::Satisfied(_) => {}
        }
    }
    let splits = splits.iter().collect::<Vec<_>>();

    opening(forms, negated, assignment, &splits, budget)
}

/// [`plan`] from where `assignment` satisfies `forms` and the negated goal: the first of `splits` opened, and each of its cases searched over what stands after it, the splits of the case's own first.
///
/// A case that adds no form is not searched before a split of its own is opened, `assignment` being an answer to it already.
fn opening(
    forms: &[LinearForm],
    negated: &[LinearForm],
    assignment: Assignment,
    splits: &[&Arms],
    budget: &mut usize,
) -> Plan {
    let Some((cases, later)) = splits.split_first() else {
        return Plan::Satisfied(assignment);
    };
    // The refutation of a case, and otherwise what the search comes to: values, a cap run out, or a refutation that needs no case.
    let mut case = |branch: &Branch| {
        let with = forms
            .iter()
            .chain(&branch.forms)
            .cloned()
            .collect::<Vec<_>>();
        let own = forms.len()..with.len();
        let splits = branch
            .splits
            .iter()
            .chain(later.iter().copied())
            .collect::<Vec<_>>();
        let searched = match branch.forms.is_empty() {
            true => Search::Satisfied(assignment.clone()),
            false => {
                let with_goal = with.iter().chain(negated).cloned().collect::<Vec<_>>();
                refute(&with_goal, budget)
            }
        };
        let planned = match searched {
            Search::Refuted(multipliers) => Plan::Certified(Certificate::Leaf(multipliers)),
            Search::Exhausted => Plan::Exhausted,
            Search::Satisfied(assignment) => {
                recurse(|| opening(&with, negated, assignment, &splits, budget))
            }
        };
        let own_splits = branch.splits.len();
        match planned {
            Plan::Certified(certificate) if certificate.takes(&own, own_splits) => Ok(certificate),
            Plan::Certified(certificate) => Err(Plan::Certified(Certificate::Unopened(Box::new(
                certificate.outside(&own, own_splits),
            )))),
            other => Err(other),
        }
    };
    let holds = match case(&cases.holds) {
        Ok(certificate) => certificate,
        Err(settled) => return settled,
    };
    let fails = match case(&cases.fails) {
        Ok(certificate) => certificate,
        Err(settled) => return settled,
    };
    Plan::Certified(Certificate::Split {
        holds: Box::new(holds),
        fails: Box::new(fails),
    })
}

/// One row: `Σ coefficient · monomial + constant <= 0`, with the multipliers of the input rows it was derived from.
#[derive(Clone)]
struct Row {
    /// Canonically ordered, no zero coefficient.
    terms: Vec<(Monomial, Integer)>,
    constant: Integer,
    /// The multiplier of each input row it was derived from, by that row's place: none is nought, so a row holds what it was made of and nothing of the rest.
    multipliers: BTreeMap<usize, Natural>,
}

impl Row {
    /// Divide the row by the gcd of every coefficient, its constant and its multipliers, which keeps it exact.
    fn reduce(&mut self) {
        let divisor = self
            .terms
            .iter()
            .map(|(_, coefficient)| coefficient.magnitude())
            .chain([self.constant.magnitude()])
            .chain(self.multipliers.values().cloned())
            .fold(Natural::from(0u32), |gcd, value| gcd.gcd(&value));
        if divisor <= Natural::from(1u32) {
            return;
        }
        let by = Integer::from(divisor.clone());
        let exact = "a gcd greater than one divides every part";
        for (_, coefficient) in &mut self.terms {
            *coefficient = coefficient.div(&by).expect(exact);
        }
        self.constant = self.constant.div(&by).expect(exact);
        for multiplier in self.multipliers.values_mut() {
            *multiplier = multiplier.div(&divisor).expect(exact);
        }
    }

    /// `up`, bounding `unknown` above, and `down`, below, combined so `unknown` cancels: `|b|·up + a·down`, `a` and `b` their coefficients of it.
    fn combine(up: &Row, down: &Row, unknown: &Monomial) -> Row {
        let a = up
            .coefficient(unknown)
            .expect("the upper row names the unknown");
        let b = -down
            .coefficient(unknown)
            .expect("the lower row names the unknown");

        let mut terms: Vec<(Monomial, Integer)> = Vec::new();
        let scaled = up
            .terms
            .iter()
            .map(|(monomial, c)| (monomial, c.clone() * b.clone()))
            .chain(
                down.terms
                    .iter()
                    .map(|(monomial, c)| (monomial, c.clone() * a.clone())),
            );
        for (monomial, value) in scaled {
            match terms.iter_mut().find(|(known, _)| known == monomial) {
                Some((_, sum)) => *sum = sum.clone() + value,
                None => terms.push((monomial.clone(), value)),
            }
        }
        terms.retain(|(_, value)| !value.is_zero());
        terms.sort_by(|(left, _), (right, _)| left.cmp(right));

        let (a_natural, b_natural) = (a.magnitude(), b.magnitude());
        let mut multipliers = up
            .multipliers
            .iter()
            .map(|(place, multiplier)| (*place, multiplier * &b_natural))
            .collect::<BTreeMap<_, _>>();
        for (place, multiplier) in &down.multipliers {
            *multipliers.entry(*place).or_insert_with(Natural::zero) += multiplier * &a_natural;
        }
        Row {
            terms,
            constant: up.constant.clone() * b + down.constant.clone() * a,
            multipliers,
        }
    }

    /// What the row says over the integers where that is more than it says over the rationals: `g·Σ + c <= 0`, `g` the gcd of its coefficients, is `Σ <= -c/g`, and an integer at most that is at most the integer below it. `None` where `g` divides the constant.
    fn rounded(&self) -> Option<LinearForm> {
        let gcd = self
            .terms
            .iter()
            .map(|(_, coefficient)| coefficient.magnitude())
            .fold(Natural::from(0u32), |gcd, value| gcd.gcd(&value));
        let by = Integer::from(gcd);
        let constant = Rational::of(self.constant.clone(), by.clone());
        if constant.integer().is_some() {
            return None;
        }
        let terms = self
            .terms
            .iter()
            .map(|(monomial, coefficient)| {
                let divided = coefficient
                    .div(&by)
                    .expect("a gcd no coefficient is without");
                (divided, monomial.clone())
            })
            .collect::<Vec<_>>();
        Some(LinearForm {
            constant: constant.ceil(),
            terms,
        })
    }

    fn coefficient(&self, unknown: &Monomial) -> Option<Integer> {
        self.terms
            .iter()
            .find(|(monomial, _)| monomial == unknown)
            .map(|(_, coefficient)| coefficient.clone())
    }
}

/// The rows eliminated with one unknown, kept for the assignment.
struct Level {
    unknown: Monomial,
    rows: Vec<Row>,
}

/// Search `forms`, each read `form <= 0`, spending at most `budget` derived rows and leaving what is left of it.
pub fn refute(forms: &[LinearForm], budget: &mut usize) -> Search {
    profile!("entailment::refute");
    let mut derived = forms
        .iter()
        .enumerate()
        .map(|(place, form)| {
            let mut terms = form
                .terms
                .iter()
                .map(|(coefficient, monomial)| (monomial.clone(), coefficient.clone()))
                .collect::<Vec<_>>();
            terms.sort_by(|(left, _), (right, _)| left.cmp(right));
            Row {
                terms,
                constant: form.constant.clone(),
                multipliers: BTreeMap::from([(place, Natural::one())]),
            }
        })
        .collect::<Vec<_>>();
    let mut rows: Vec<Row> = Vec::new();
    let mut levels: Vec<Level> = Vec::new();

    loop {
        match settle(&mut rows, derived) {
            Some(mut multipliers) => {
                // A form the combination takes nothing of is summed no times.
                let each = (0..forms.len())
                    .map(|place| multipliers.remove(&place).unwrap_or_else(Natural::zero))
                    .collect();
                return Search::Refuted(each);
            }
            None if rows.is_empty() => break,
            None => {}
        }
        let unknown = next_unknown(&rows);
        let (mut upper, mut lower, mut others) = (Vec::new(), Vec::new(), Vec::new());
        for row in rows {
            match row.coefficient(&unknown).map(|c| c > Integer::from(0)) {
                Some(true) => upper.push(row),
                Some(false) => lower.push(row),
                None => others.push(row),
            }
        }
        derived = Vec::new();
        for up in &upper {
            for down in &lower {
                if *budget == 0 {
                    return Search::Exhausted;
                }
                *budget -= 1;
                derived.push(Row::combine(up, down, &unknown));
            }
        }
        upper.append(&mut lower);
        levels.push(Level {
            unknown,
            rows: upper,
        });
        rows = others;
    }

    let values = assign(&levels);
    let rounded = levels
        .iter()
        .flat_map(|level| &level.rows)
        .filter_map(Row::rounded)
        .find(|form| !keeps(&values, form));
    Search::Satisfied(Assignment { values, rounded })
}

/// Whether `form <= 0` holds at `values`, which name every unknown it reads.
pub fn keeps(values: &[(Monomial, Rational)], form: &LinearForm) -> bool {
    let sum = form.terms.iter().fold(
        Rational::from(form.constant.clone()),
        |sum, (coefficient, monomial)| {
            let value = value_of(values, monomial).expect("a value for every unknown of a row");
            sum.plus(&value.times(coefficient))
        },
    );
    sum <= Rational::default()
}

/// The value `values` give `unknown`.
fn value_of<'a>(values: &'a [(Monomial, Rational)], unknown: &Monomial) -> Option<&'a Rational> {
    values
        .iter()
        .find(|(known, _)| known == unknown)
        .map(|(_, value)| value)
}

/// Take `derived` in after `rows`, which were taken in before: divide each exactly, drop the ones that say nothing, keep the stronger of two with one left side, and answer the multipliers of a row that is a false constant.
///
/// **A row is paid for once.** Each of `rows` is divided as far as it goes and no two have one left side, and eliminating an unknown moves none of those it leaves. So `derived` alone is divided and compared, where doing it over at every unknown costs the rows times the unknowns, and a search over the products of some facts has nearly as many of either.
fn settle(rows: &mut Vec<Row>, derived: Vec<Row>) -> Option<BTreeMap<usize, Natural>> {
    let zero = Integer::from(0);
    for mut row in derived {
        if row.terms.is_empty() {
            if row.constant > zero {
                return Some(row.multipliers);
            }
            continue;
        }
        row.reduce();
        match rows.iter_mut().find(|other| other.terms == row.terms) {
            // `Σ + c <= 0` with the larger `c` is the stronger row. An equal one keeps the earlier, derived from fewer.
            Some(other) if row.constant > other.constant => *other = row,
            Some(_) => {}
            None => rows.push(row),
        }
    }
    None
}

/// The unknown whose elimination derives the fewest rows beyond those it removes, ties broken by the order of monomials.
fn next_unknown(rows: &[Row]) -> Monomial {
    let mut unknowns = BTreeMap::<&Monomial, (usize, usize)>::new();
    for (monomial, coefficient) in rows.iter().flat_map(|row| &row.terms) {
        let (up, down) = unknowns.entry(monomial).or_default();
        match *coefficient > Integer::from(0) {
            true => *up += 1,
            false => *down += 1,
        }
    }
    // Eliminating an unknown bounded `up` times above and `down` times below derives `up · down` rows and removes `up + down`.
    let growth = |up: usize, down: usize| (up * down) as i128 - (up + down) as i128;
    // Read in the order of the monomials, so the first of several with the fewest is the one a tie goes to.
    unknowns
        .into_iter()
        .min_by_key(|(_, (up, down))| growth(*up, *down))
        .map(|(unknown, _)| unknown.clone())
        .expect("a row with a term names an unknown")
}

/// A value for every unknown the rows name, the last eliminated first: each is bounded only by unknowns eliminated after it, which are assigned by then, and by those no elimination reached, since every row that named one went with another unknown. Nothing is left to bound such a one, so it is zero, and is said to be: the values of the others were found at it.
fn assign(levels: &[Level]) -> Vec<(Monomial, Rational)> {
    let mut values: Vec<(Monomial, Rational)> = Vec::new();
    for level in levels.iter().rev() {
        for (monomial, _) in level.rows.iter().flat_map(|row| &row.terms) {
            if *monomial != level.unknown && value_of(&values, monomial).is_none() {
                values.push((monomial.clone(), Rational::default()));
            }
        }
        let mut lower: Option<Rational> = None;
        let mut upper: Option<Rational> = None;
        for row in &level.rows {
            // `a·x + rest <= 0`: `x <= -rest/a` where `a > 0`, and `x >= -rest/a` where `a < 0`.
            let mut rest = Rational::from(row.constant.clone());
            let mut own = Integer::from(0);
            for (monomial, coefficient) in &row.terms {
                match *monomial == level.unknown {
                    true => own = coefficient.clone(),
                    false => {
                        let value =
                            value_of(&values, monomial).expect("a value for every other unknown");
                        rest = rest.plus(&value.times(coefficient));
                    }
                }
            }
            let bound = rest.negated().divided(&own);
            match own > Integer::from(0) {
                true => upper = Some(upper.map_or(bound.clone(), |upper| upper.min(bound))),
                false => lower = Some(lower.map_or(bound.clone(), |lower| lower.max(bound))),
            }
        }
        values.push((level.unknown.clone(), Rational::choose(lower, upper)));
    }
    values
}

/// An exact rational, for an assignment: `numerator / denominator` in lowest terms, the denominator positive. A counterexample the search finds is over the rationals, and one that is not an integer is reported as the fraction it is.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Rational {
    numerator: Integer,
    denominator: Integer,
}

impl Default for Rational {
    fn default() -> Self {
        Rational::from(Integer::from(0))
    }
}

impl From<Integer> for Rational {
    fn from(numerator: Integer) -> Self {
        Rational {
            numerator,
            denominator: Integer::from(1),
        }
    }
}

impl Rational {
    /// This value where it is an integer.
    pub fn integer(&self) -> Option<&Integer> {
        (self.denominator == Integer::from(1)).then_some(&self.numerator)
    }

    /// `numerator / denominator`, reduced; the denominator nonzero.
    pub fn of(numerator: impl Into<Integer>, denominator: impl Into<Integer>) -> Self {
        let (numerator, denominator) = (numerator.into(), denominator.into());
        let (numerator, denominator) = match denominator < Integer::from(0) {
            true => (-numerator, -denominator),
            false => (numerator, denominator),
        };
        let gcd = Integer::from(numerator.magnitude().gcd(&denominator.magnitude()));
        match gcd.is_zero() || gcd == Integer::from(1) {
            true => Rational {
                numerator,
                denominator,
            },
            false => Rational {
                numerator: numerator.div(&gcd).expect("a nonzero gcd"),
                denominator: denominator.div(&gcd).expect("a nonzero gcd"),
            },
        }
    }

    pub fn plus(&self, other: &Rational) -> Rational {
        Rational::of(
            self.numerator.clone() * other.denominator.clone()
                + other.numerator.clone() * self.denominator.clone(),
            self.denominator.clone() * other.denominator.clone(),
        )
    }

    pub fn times(&self, factor: &Integer) -> Rational {
        Rational::of(
            self.numerator.clone() * factor.clone(),
            self.denominator.clone(),
        )
    }

    fn negated(&self) -> Rational {
        Rational::of(-self.numerator.clone(), self.denominator.clone())
    }

    /// `self / divisor`, the divisor nonzero.
    fn divided(&self, divisor: &Integer) -> Rational {
        Rational::of(
            self.numerator.clone(),
            self.denominator.clone() * divisor.clone(),
        )
    }

    /// The greatest integer not above it: Euclid's quotient by the positive denominator, which is the floor.
    pub fn floor(&self) -> Integer {
        self.numerator
            .div(&self.denominator)
            .expect("a positive denominator")
    }

    /// The least integer not below it.
    pub fn ceil(&self) -> Integer {
        -self.negated().floor()
    }

    /// A value for an unknown bounded by `lower` and `upper`, either absent: zero where it lies between them, else the integer nearest it — `ceil(lower)` where that does not pass `upper`, `floor(upper)` where there is no lower bound — and `lower` itself where no integer fits, which is the rational counterexample the report states as a fraction.
    pub fn choose(lower: Option<Rational>, upper: Option<Rational>) -> Rational {
        let zero = Rational::default();
        let above = |value: &Rational| lower.as_ref().is_none_or(|lower| lower <= value);
        let below = |value: &Rational| upper.as_ref().is_none_or(|upper| value <= upper);
        if above(&zero) && below(&zero) {
            return zero;
        }
        match (&lower, &upper) {
            (Some(lower), _) => {
                let ceiling = Rational::from(lower.ceil());
                match below(&ceiling) {
                    true => ceiling,
                    false => lower.clone(),
                }
            }
            (None, Some(upper)) => Rational::from(upper.floor()),
            (None, None) => zero,
        }
    }
}

impl PartialOrd for Rational {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Rational {
    /// By cross-multiplication, both denominators being positive.
    fn cmp(&self, other: &Self) -> Ordering {
        let this = self.numerator.clone() * other.denominator.clone();
        let that = other.numerator.clone() * self.denominator.clone();
        this.cmp(&that)
    }
}

impl fmt::Display for Rational {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.denominator == Integer::from(1) {
            true => write!(f, "{}", self.numerator),
            false => write!(f, "{}/{}", self.numerator, self.denominator),
        }
    }
}
