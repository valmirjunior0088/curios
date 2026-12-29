//! A number of `Nat` or `Int` read off its term: the ring's operations over atoms, as the term nests them.

use {
    super::{Atom, Integral, solved},
    crate::{Context, Error},
    curios_common::recurse,
    curios_core::{Intrinsic, Nat, Subterm, Term},
    curios_num::Integer,
    std::{collections::HashMap, rc::Rc},
};

/// One operation of a number read, over what its operands are to whoever reads it: places among the number's steps, or what a fold made of the steps there. `A` is what an atom is.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Step<T, A = Atom> {
    Literal(Integer),
    Atom(A),
    Add(T, T),
    /// A difference of `Int`: a truncated one is an atom.
    Subtract(T, T),
    Multiply(T, T),
    /// A natural read at `Int`.
    Widen(T),
}

impl<T, A> Step<T, A> {
    /// The step over what `make` makes of each operand and `atom` of an atom.
    fn map<U, B>(self, mut make: impl FnMut(T) -> U, atom: impl FnOnce(A) -> B) -> Step<U, B> {
        match self {
            Step::Literal(value) => Step::Literal(value),
            Step::Atom(read) => Step::Atom(atom(read)),
            Step::Add(left, right) => Step::Add(make(left), make(right)),
            Step::Subtract(left, right) => Step::Subtract(make(left), make(right)),
            Step::Multiply(left, right) => Step::Multiply(make(left), make(right)),
            Step::Widen(natural) => Step::Widen(make(natural)),
        }
    }
}

/// A number as the prover reads it: its steps, each beside the carrier it is a number of and over the places of steps before it, the last the number itself. An operand two operations share is one step, so a reading is as long as the term is as a graph.
#[derive(Clone, Debug)]
pub struct Number {
    steps: Rc<[(Integral, Step<usize>)]>,
}

impl Number {
    /// The number, a natural, as the integer it widens to.
    pub fn widened(&self) -> Self {
        let last = self.steps.len() - 1;
        let widen = (Integral::Integer, Step::Widen(last));
        Number {
            steps: self.steps.iter().cloned().chain([widen]).collect(),
        }
    }

    /// What `make` makes of the number, each step made once and from what it made of the steps its operands are.
    pub fn folded<T: Clone, E>(
        &self,
        mut make: impl FnMut(Integral, Step<T>) -> Result<T, E>,
    ) -> Result<T, E> {
        // How many operands still to be made are each step, so the last of them takes what was made.
        let mut awaited = vec![0usize; self.steps.len()];
        for (_, step) in &*self.steps {
            step.clone().map(|place| awaited[place] += 1, |_| ());
        }
        let mut made: Vec<Option<T>> = Vec::with_capacity(self.steps.len());
        let counted = "a step is over steps before it, each awaited by as many operands as it is";
        for (carrier, step) in &*self.steps {
            let step = step.clone().map(
                |place| {
                    awaited[place] -= 1;
                    match awaited[place] {
                        0 => made[place].take().expect(counted),
                        _ => made[place].clone().expect(counted),
                    }
                },
                |atom| atom,
            );
            made.push(Some(make(*carrier, step)?));
        }

        Ok(made.pop().flatten().expect("a reading has a last step"))
    }
}

/// A term read before its atoms are classed: each atom a place among the terms met.
pub struct Walk {
    steps: Vec<(Integral, Step<usize, usize>)>,
    /// The terms read as atoms, each once and in the order met, beside the carrier each was read at.
    atoms: Vec<(Integral, Term)>,
    /// The step each reduct met was read as.
    met: HashMap<Term, usize>,
}

impl Walk {
    /// `term`, a number of `carrier`, walked through the operations of the ring.
    pub fn of(context: &mut Context, carrier: Integral, term: &Term) -> Result<Self, Error> {
        let mut walk = Walk {
            steps: Vec::new(),
            atoms: Vec::new(),
            met: HashMap::new(),
        };
        walk.read(context, carrier, term)?;
        Ok(walk)
    }

    /// The terms read as atoms, each once.
    pub fn atoms(&self) -> &[(Integral, Term)] {
        &self.atoms
    }

    /// The reading, each atom the one `atoms` holds at its place.
    pub fn over(self, atoms: &[Atom]) -> Number {
        Number {
            steps: self
                .steps
                .into_iter()
                .map(|(carrier, step)| (carrier, step.map(|place| place, |atom| atoms[atom])))
                .collect(),
        }
    }

    /// The place of `term`'s step, read where its reduct was not met before.
    fn read(
        &mut self,
        context: &mut Context,
        carrier: Integral,
        term: &Term,
    ) -> Result<usize, Error> {
        let term = solved(context, term)?;
        if let Some(&place) = self.met.get(&term) {
            return Ok(place);
        }
        let step = match (carrier, &*term) {
            (Integral::Natural, Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero))) => {
                Step::Literal(Integer::from(0))
            }
            (Integral::Natural, Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(count, inner)))) => {
                let count = Step::Literal(Integer::from(count.clone()));
                match Nat::is_zero(inner) {
                    true => count,
                    // Successors over an operand are the sum with their count.
                    false => {
                        let inner = self.operand(context, carrier, inner)?;
                        Step::Add(inner, self.step(carrier, count))
                    }
                }
            }
            (Integral::Integer, Subterm::Intrinsic(Intrinsic::Int(value))) => {
                Step::Literal(value.clone())
            }
            (Integral::Natural, Subterm::Intrinsic(Intrinsic::NatAdd(left, right)))
            | (Integral::Integer, Subterm::Intrinsic(Intrinsic::IntAdd(left, right))) => Step::Add(
                self.operand(context, carrier, left)?,
                self.operand(context, carrier, right)?,
            ),
            (Integral::Integer, Subterm::Intrinsic(Intrinsic::IntSub(left, right))) => {
                Step::Subtract(
                    self.operand(context, carrier, left)?,
                    self.operand(context, carrier, right)?,
                )
            }
            (Integral::Natural, Subterm::Intrinsic(Intrinsic::NatMul(left, right)))
            | (Integral::Integer, Subterm::Intrinsic(Intrinsic::IntMul(left, right))) => {
                Step::Multiply(
                    self.operand(context, carrier, left)?,
                    self.operand(context, carrier, right)?,
                )
            }
            (Integral::Integer, Subterm::Intrinsic(Intrinsic::NatToInt(natural))) => {
                Step::Widen(self.operand(context, Integral::Natural, natural)?)
            }
            _ => {
                self.atoms.push((carrier, term.clone()));
                Step::Atom(self.atoms.len() - 1)
            }
        };
        let place = self.step(carrier, step);
        self.met.insert(term, place);
        Ok(place)
    }

    /// [`Walk::read`] of an operand, a level down.
    fn operand(
        &mut self,
        context: &mut Context,
        carrier: Integral,
        term: &Term,
    ) -> Result<usize, Error> {
        recurse(|| self.read(context, carrier, term))
    }

    /// `step` taken, and its place.
    fn step(&mut self, carrier: Integral, step: Step<usize, usize>) -> usize {
        self.steps.push((carrier, step));
        self.steps.len() - 1
    }
}
