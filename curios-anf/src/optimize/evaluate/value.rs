//! The interpreter's runtime value domain and the reasons an evaluation bails.
//!
//! A [`Value`] is the compile-time result of running a closed computation — internal to the evaluator, never stored in the module — so it carries the shapes the constant alphabet deliberately omits: `Rc`-shared product and constructor aggregates, a list as a [`ListWindow`] over shared elements, and a closure over a module function with its resolved local captures. Reification ([`super::reify`](mod@super::reify)) turns a value back into arena statements.

use {
    crate::{Constant, ConstructorId, FunctionId, Module, ProductId, Role, ValueId},
    curios_num::{Binary, Floating, Integer, Natural},
    std::{
        cell::{Ref, RefCell},
        collections::HashSet,
        rc::Rc,
    },
};

/// A compile-time runtime value. Aggregates and numbers are `Rc`-shared so an environment clones freely, and a number is copied only where an operation, which is charged for it, reads it; a closure names its module function and carries its resolved local captures.
#[derive(Clone)]
pub enum Value {
    /// The unit value — the carrier of an erased proof or type slot.
    Unit,
    Bool(bool),
    Nat(Rc<Natural>),
    Byte(u8),
    Int(Rc<Integer>),
    Flt(Floating),
    Handle(u32),
    Bytes(Rc<Binary>),
    List(ListWindow),
    /// A product value, in the schema's field order.
    Product(ProductId, Rc<Vec<Value>>),
    /// A variant value: its constructor and payload, in payload order.
    Construct(ConstructorId, Rc<Vec<Value>>),
    /// A closure over a module function with its resolved local captures. The environment is a `RefCell` so a local recursive group can bind its members first and backpatch each to see its siblings.
    Closure(Rc<Closure>),
}

pub struct Closure {
    pub function: FunctionId,
    pub env: RefCell<Vec<(ValueId, Value)>>,
}

/// An immutable window over shared list elements — the list mirror of [`Binary`], so a suffix or a slice is a start and a length over the same allocation rather than a copy of the elements.
///
/// This is the runtime's own shape, not an evaluator convenience: `ListRest` and `ListSlice` are windows over one rope, and the peel the interpreter performs has to cost what explication's `explicate_peel` costs, or a walk the program takes in linear time is taken here in quadratic.
///
/// **What follows a window is written past its end where nothing has extended it**, so a loop that builds a list copies each element once, as the runtime's flattening does. The elements only grow in number and none is written twice, so every window over them reads what it read before. A list appended to itself holds its own allocation, as a recursive closure's environment does, and neither is freed before the process ends.
#[derive(Clone)]
pub struct ListWindow {
    items: Rc<RefCell<Vec<Value>>>,
    start: usize,
    len: usize,
}

impl ListWindow {
    /// A window over all of `items`.
    pub fn new(items: Vec<Value>) -> Self {
        let len = items.len();
        Self {
            items: Rc::new(RefCell::new(items)),
            start: 0,
            len,
        }
    }

    /// The `len`-long window at `start` within this one, or `None` when it runs past the end — the bounds a slice traps on.
    pub fn window(&self, start: usize, len: usize) -> Option<Self> {
        (start <= self.len && len <= self.len - start).then(|| Self {
            items: Rc::clone(&self.items),
            start: self.start + start,
            len,
        })
    }

    /// How many elements the window holds.
    pub fn len(&self) -> usize {
        self.len
    }

    /// The elements, to read. No list is extended while they are borrowed.
    pub fn elements(&self) -> Ref<'_, [Value]> {
        Ref::map(self.items.borrow(), |items| {
            &items[self.start..self.start + self.len]
        })
    }

    /// Whether the window ends where its elements do, so that what follows it can be written there.
    fn open(&self) -> bool {
        self.start + self.len == self.items.borrow().len()
    }

    /// How many elements [`ListWindow::extended`] writes to add `count`: those alone where it writes past the window's end, and the window's own beside them where it copies it.
    pub fn extension(&self, count: usize) -> usize {
        match self.open() {
            true => count,
            false => self.len + count,
        }
    }

    /// The window's elements followed by `added`, written past its end where nothing has extended it and in a copy where something has.
    pub fn extended(&self, added: Vec<Value>) -> Self {
        let len = self.len + added.len();
        if self.open() {
            self.items.borrow_mut().extend(added);
            return Self {
                items: Rc::clone(&self.items),
                start: self.start,
                len,
            };
        }
        let mut items = Vec::with_capacity(len);
        items.extend(self.elements().iter().cloned());
        items.extend(added);
        Self::new(items)
    }
}

/// What a walk over a value tells one shared part of it from another by: its allocation, and the window of it that is read, which is empty for a part read whole. The value walked holds every allocation it reaches, so an address names one part for as long as the walk runs.
#[derive(PartialEq, Eq, Hash)]
pub struct Part {
    allocation: *const (),
    start: usize,
    len: usize,
}

impl Part {
    fn whole<T>(shared: &Rc<T>) -> Self {
        Self {
            allocation: Rc::as_ptr(shared).cast(),
            start: 0,
            len: 0,
        }
    }

    fn window(list: &ListWindow) -> Self {
        Self {
            allocation: Rc::as_ptr(&list.items).cast(),
            start: list.start,
            len: list.len,
        }
    }
}

impl Value {
    /// The part this value is, where a construction writes it: a list, a product or a variant value, whose allocation is made with its schema and never handed to another. `None` for a leaf, which is a constant, and for a closure, which is told by what it copies ([`ReifyScope`](super::ReifyScope)).
    pub fn constructed(&self) -> Option<Part> {
        match self {
            Value::List(items) => Some(Part::window(items)),
            Value::Product(_, fields) | Value::Construct(_, fields) => Some(Part::whole(fields)),
            Value::Unit
            | Value::Bool(_)
            | Value::Nat(_)
            | Value::Byte(_)
            | Value::Int(_)
            | Value::Flt(_)
            | Value::Handle(_)
            | Value::Bytes(_)
            | Value::Closure(_) => None,
        }
    }

    /// Whether this value holds an erased description anywhere — a closure stamped at its birth by erasure's `thunk` or `description`, directly or through captures and containers. A replacement holding one reifies a closure over nothing its candidate names as that function (`ReifyScope::in_scope`), and declines a copy that leads back to its candidate's function (`ReifyScope::reaches_candidate`): what a description runs after its performance is the program's own code, which a copy would carry into the next round.
    ///
    /// **A shared part is walked once.** The evaluator shares what it builds, so a value has as many paths through its parts as its tree has branches, where its parts are as few as the steps that built it.
    pub fn contains_description(&self, module: &Module) -> bool {
        self.reaches_description(module, &mut HashSet::new())
    }

    /// [`Value::contains_description`] past the parts in `walked`, none of which holds one, each part walked now joining them.
    fn reaches_description(&self, module: &Module, walked: &mut HashSet<Part>) -> bool {
        match self {
            Value::Unit
            | Value::Bool(_)
            | Value::Nat(_)
            | Value::Byte(_)
            | Value::Int(_)
            | Value::Flt(_)
            | Value::Handle(_)
            | Value::Bytes(_) => false,
            Value::List(items) => {
                walked.insert(Part::window(items))
                    && items
                        .elements()
                        .iter()
                        .any(|item| item.reaches_description(module, walked))
            }
            Value::Product(_, fields) | Value::Construct(_, fields) => {
                walked.insert(Part::whole(fields))
                    && fields
                        .iter()
                        .any(|field| field.reaches_description(module, walked))
            }
            Value::Closure(closure) => {
                walked.insert(Part::whole(closure))
                    && (module
                        .function(closure.function)
                        .is_some_and(|function| function.role == Role::Performance)
                        || closure
                            .env
                            .borrow()
                            .iter()
                            .any(|(_, held)| held.reaches_description(module, walked)))
            }
        }
    }

    /// The value as an interned constant, if it is a leaf.
    pub fn as_constant(&self) -> Option<Constant> {
        Some(match self {
            Value::Unit => Constant::Unit,
            Value::Bool(value) => Constant::Bool(*value),
            Value::Nat(value) => Constant::Nat(value.as_ref().clone()),
            Value::Byte(value) => Constant::Byte(*value),
            Value::Int(value) => Constant::Int(value.as_ref().clone()),
            Value::Flt(value) => Constant::Flt(*value),
            Value::Handle(value) => Constant::Handle(*value),
            Value::Bytes(value) => Constant::Bytes(value.as_ref().clone()),
            Value::List(_) | Value::Product(..) | Value::Construct(..) | Value::Closure(_) => {
                return None;
            }
        })
    }

    /// The leaf value of an interned constant.
    pub fn from_constant(constant: &Constant) -> Value {
        match constant {
            Constant::Unit => Value::Unit,
            Constant::Bool(value) => Value::Bool(*value),
            Constant::Nat(value) => Value::Nat(Rc::new(value.clone())),
            Constant::Byte(value) => Value::Byte(*value),
            Constant::Int(value) => Value::Int(Rc::new(value.clone())),
            Constant::Flt(value) => Value::Flt(*value),
            Constant::Handle(value) => Value::Handle(*value),
            Constant::Bytes(value) => Value::Bytes(Rc::new(value.clone())),
        }
    }

    pub fn bool_(&self) -> Result<bool, Bail> {
        match self {
            Value::Bool(value) => Ok(*value),
            _ => Err(Bail::Unsupported),
        }
    }
}

/// Why one evaluation stopped without producing a value. Only [`Bail::Effect`] can convert into a residual (a tail-position effect); every other reason leaves the candidate untouched.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Bail {
    /// An effectful computation reached outside the candidate's tail.
    Effect,
    /// Per-candidate or shared step fuel exhausted.
    Fuel,
    /// The call-nesting cap was reached.
    Depth,
    /// The computation would trap at runtime on these operands; folding it would erase the trap.
    Trap,
    /// A name or identity could not be resolved to a value.
    Unknown,
    /// A call arity did not match the closure.
    Arity,
    /// A reified replacement exceeded the node or payload cap.
    TooBig,
    /// A value-recursive cycle was detected while forcing or reifying.
    Cycle,
    /// The computation reached a form the interpreter does not evaluate.
    Unsupported,
}

#[cfg(test)]
mod tests;
