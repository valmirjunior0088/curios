//! The evaluation memos: what a term weak-head reduces to, what classifying a stuck operation found, the sort a type inhabits, the type inferred for a term, the type a term was checked at and whether two terms converted — each for the rest of the declaration where it is a function of the declaration alone, and otherwise for as long as what it read of the scope stands.
//!
//! This is not the kind of store the [`certifier`](super) module documentation warns about. A metavariable heap or a refinement layer *injects* answers a term alone could not produce; a memo replays the certifier's own pure function of `(term, definitions)`, computed once. Refusing even that multiplies the cost of a whole-prelude re-check, spent re-deriving the same prelude spines for every recursive group the totality gate walks; `curios-prelude`'s `memo_parity_in` runs that walk both ways, a share of the prelude to a test.
//!
//! Five invariants make it an evaluation strategy rather than a second source of truth, and all five live here.
//!
//! **Keys are valid by construction.** The definition store is written once: no entry point of the certifier rewrites a name it holds, each refusing one as `Error::Redeclared`, so what a remembered reduct read of a definition is what the definition still is. A whnf entry for a *local-free* term — every free variable a definition name — has a scope-independent key: whnf reads no local (locals carry no values by design) and no case equation, so the reduct is a function of the definition store alone and no key can dangle a retracted binder. A whnf entry for a *local-bearing* term is a function of two things more, the case equations in force and the type each local it names stands at — a question reduction puts to conversion is answered at it, where a lookup types the two sides — and its key can say neither; so those entries live in tables of their own that [`Memos::begin_equations`] clears wherever either changes — an equation assumed, a bracket retracting one, an arm re-typing a local, the bracket that closes the arm and puts the local back — and within one such span the reduct is as fixed as a closed term's is within a declaration. A settlement withholds the equations from its own inwards and restores them, and what was read under them is set aside while it runs and handed back where it ends ([`Memos::set_aside`]). The binders a walk of the certifier's opens are minted once and never recur, so an entry that outlives them is unreachable rather than wrong. Which table a term belongs to is decided here, on both the store and the lookup, rather than at the call sites that would have to remember it.
//!
//! **A judgment that reads the scope lives as long as what it read.** A sort rests on what a reduct does: on the equations in force, which decide what a type reduces to, and on the type each local stands at, since a neutral's sort is read off its binder. So the scoped sorts are cleared where the local-bearing reducts are; and each is filed besides with the binders it rests on — a [`Prefix`] — and answers only while they stand: a name handed in from outside can be assumed again, at another type, once its first binder is closed. Where no equation is in force, a sort rests on the binders its type names and on no other, every question its reading puts to the scope being one of a local it names, so it is filed with them, as far as the innermost of them: a spine whose every level's type names a local of the declaration is classified once, and not again at each reading that opens a scope of its own, as erasure's does. A binder opened since is either minted for the walk, and named by no type read before it, or a name assumed again, which clears the scoped tables where it shadows one standing; and no key names a local bound to a value, a type being filed by value. The erased half of a position at a type is its sort read once more, and filed as the sort is. A local-free type's sort is the declaration's only where no case equation is in force. Classifying one opens binders and reduces what stands beneath them, and an equation answers a term the certifier's conversion holds equal to its scrutinee, which a term naming only a proof the classification opened can be: `g(x)` under the equation of `g(p)`, two proofs of one proposition. So a sort read under an equation is filed with the scope's answers, whatever its type names.
//!
//! An inferred type and a check read the same things and are filed the same way: a term naming a local is typed off the binders in scope, under the equations in force. A local-free term typed while a case equation is in force is filed with the scope's answers and not the declaration's, as its sort is — the table declined such a term outright before it kept anything read off the scope, and the stricter filing costs one typing per arm. A typing that closed a group that does not descend is filed so too, whatever its term names: the value such a group stands on is looked for among the locals in scope. And one refusal is theirs alone: a term naming a member of a group whose body is being checked is neither filed nor answered, for the reason [`Certifier::infer_hit`](super::Certifier::infer_hit) gives. And both go where a walk's positions are taken back, refused or aside, and where a read ends, since a hit records none inside its term ([`Memos::discard_typings`]). A comparison's verdict is filed as a typing is, by its type and its two sides, and only where it was reached with no goal in progress assumed.
//!
//! **Each of the two reductions keeps its own answers.** A judgment's reduction may ask the certifier's conversion which terms are one, and plain reduction asks it nothing (`ByValue::plainly`). A term that names a local therefore has a reduct under each, and whatever is read through a reduct — the sort of a type, the verdict of a comparison — is filed by the reduction that read it: each of those tables is a pair, and which of the two answers is chosen here, on the lookup as on the store. A sort and a verdict over local-free terms are filed the same way, since classifying or comparing them opens binders and what is reduced beneath names them. A local-free term's reduct is one table: nothing is asked of a term that names no local, so it is one function of the definition store under both. The typing tables and the erased halves are a judgment's alone, nothing being typed under plain reduction.
//!
//! **They are consulted at every reduction level, not only at the crate's boundary.** `whnf_within` probes on entry and stores on exit, so a scrutinee, an application's head, each turn of `force`'s loop and every other internal call is served by the same table. The elaborator's reducer does the same; probing only at the two [`Reducer`](curios_core::Reducer) methods would leave every internal call re-deriving what the table already holds. Reaching every level is safe because the admission test is one test: [`Memos::whnf`] gates the lookup exactly as [`Memos::store_whnf`] gates the store. A sort is probed the same way, at every field and domain [`Sort::of`] classifies, which is what makes a type's sort cost its graph.
//!
//! **Every table lives exactly as long as a budget does.** [`Memos::begin_declaration`] clears them wherever `Spend::restore_budget` fires, and that alignment is what lets a hit on them be free. The paragraph above argues an entry's *content* is semantically determined — "the reduct is a function of the definition store alone" — but its *presence* is historical in any table that outlives the budget: a free hit on one would make what one declaration spends depend on which declarations were walked before it, which is the property the per-declaration budget exists to hold. Clearing removes the dependence rather than asking anyone to trust a cache policy, and it measured free on every probe. No table here outlives a declaration: a name-keyed table of definition unfolds that did, charging on a hit what its first computation spent, would count that computation's own free hits, so the declaration that unfolded a name first would decide what every later one is charged for it — and the closed machine reads a body directly, so it needs none. `documentation/design/soundness/a-reduction-step-costs-what-it-builds.md` states the rule for both checkers.
//!
//! **A store cannot charge.** [`Memos`] hands back the answer it was given and nothing else, so every table's hit spends nothing and mints nothing, for the reasons the `spend` module gives: a component that could both remember and charge is one that could charge twice.

use {
    super::{Prefix, Sort},
    curios_analysis::{By, Classification, Erased, HeldHeads},
    curios_common::Keyed,
    curios_core::{Bound, ClosedMemo, RecGroup, Sharing, Term},
    std::{collections::HashMap, hash::Hash, mem, rc::Rc},
};

/// How long a remembered answer stands.
#[derive(Clone, Copy)]
enum Life {
    /// For the declaration in progress: the answer is a function of the terms it is about and the declaration alone.
    Declaration,
    /// For as long as the scope it was read off stands: the equations in force, the binders in scope and the type each stands at.
    Scope,
}

/// One judgment's answers, under the two lives an answer about terms with no loose index has.
struct Lives<K, V> {
    /// The answers that are a function of the declaration alone.
    declaration: HashMap<K, V>,
    /// The answers read off the scope, each beside the binders it was read under.
    scope: HashMap<K, (Prefix, V)>,
}

impl<K: Eq + Hash, V: Clone> Lives<K, V> {
    fn new() -> Self {
        Self {
            declaration: HashMap::new(),
            scope: HashMap::new(),
        }
    }

    /// The remembered answer at `key` under `life`, with the binders it was read under where it was read off the scope: a question whose terms make it the declaration's is asked of the scope's answers as well, where one that read more than its terms is filed ([`filed`]).
    fn get(&self, key: &K, life: Life) -> Option<(Option<Prefix>, V)> {
        let standing = match life {
            Life::Declaration => self.declaration.get(key).map(|value| (None, value.clone())),
            Life::Scope => None,
        };

        standing.or_else(|| {
            self.scope
                .get(key)
                .map(|(prefix, value)| (Some(*prefix), value.clone()))
        })
    }

    /// Remember the answer at `key`, in the table [`Lives::get`] reads it from under the same `life`, read under the binders `prefix` holds.
    fn insert(&mut self, key: K, life: Life, prefix: Prefix, value: V) {
        match life {
            Life::Declaration => {
                self.declaration.insert(key, value);
            }
            Life::Scope => {
                self.scope.insert(key, (prefix, value));
            }
        }
    }

    fn begin_declaration(&mut self) {
        self.declaration.clear();
        self.scope.clear();
    }

    fn begin_equations(&mut self) {
        self.scope.clear();
    }

    /// The answers read off the scope, taken out and none left in their place.
    fn take_scope(&mut self) -> HashMap<K, (Prefix, V)> {
        mem::take(&mut self.scope)
    }
}

/// What the answers read off the scope were when a settlement narrowed the equations in force, of the reductions it reaches: set aside while it runs, and handed back where it restores them ([`Memos::set_aside`]).
pub struct Aside {
    plain: bool,
    local: [HashMap<Term, Term>; 2],
    local_forced: [HashMap<Term, Term>; 2],
    sorts: [HashMap<Term, (Prefix, Sort)>; 2],
    halves: HashMap<Term, (Prefix, Option<Erased>)>,
    types: HashMap<Term, (Prefix, (Term, bool))>,
    checked: HashMap<Checked, (Prefix, bool)>,
    converted: [HashMap<Compared, (Prefix, Converted)>; 2],
    classified: HashMap<Term, Rc<Classification>>,
}

/// A term beside the type it was checked at, as the table of checks is keyed: told apart from another by its hash, so a probe compares no pair but the one it asks for.
type Checked = Keyed<(Term, Term)>;

/// A comparison as the table of verdicts is keyed, what it is compared by and then its two sides, told apart as a [`Checked`] is.
type Compared = Keyed<(By, Term, Term)>;

/// A comparison's remembered verdict, with the pairs of heads its derivation unfolded: a fact wherever none of them is being unfolded, since a derivation there unfolds each as this one did ([Conversion recurrence](../../../documentation/design/soundness/conversion-recurrence.md)).
#[derive(Clone)]
pub struct Converted {
    pub verdict: bool,
    pub unfolded: Rc<[(Term, Term)]>,
}

/// What the certifier asks of its memo: each answer it may be handed back in place of deriving it again, and each point where what was remembered stops standing.
///
/// **The certifier is right under any memo.** A memo answers nothing the certifier would not derive: a hit hands back what was stored under the same question, and a miss costs the derivation. So one that stores nothing changes no verdict but a resource's — where a budget runs out, and which identities are minted after a hit — and the certifier holds no switch for it: the memo a compile holds is [`Memos`], and the one that stores nothing is its test support's, which the suites holding each verdict the same under both put to it.
pub trait Memo {
    /// What classifying the stuck operation `term` found, where it is remembered.
    fn classification(&self, term: &Term) -> Option<Rc<Classification>>;

    /// Remember what classifying the stuck operation `term` found, for as long as what it read stands.
    fn store_classification(&mut self, term: Term, classification: Classification);

    /// What a climb of `group` found, where it is remembered: `Some(None)` where the group's unfolding is not read.
    fn held(&self, group: &RecGroup) -> Option<Option<HeldHeads>>;

    /// Remember what a climb of `group`, a group naming no local and holding no metavariable, found, for the rest of the declaration.
    fn store_held(&mut self, group: RecGroup, held: Option<HeldHeads>);

    /// The remembered weak-head reduct of `term` at the given entry point, as plain reduction took it where `plain` and as a judgment's did otherwise.
    fn whnf(&self, term: &Term, forced: bool, plain: bool) -> Option<Term>;

    /// Remember `term`'s weak-head reduct at the given entry point, for plain reduction where `plain` and for a judgment's otherwise.
    fn store_whnf(&mut self, term: Term, forced: bool, plain: bool, reduct: Term);

    /// The remembered sort of `type_` as plain reduction read it where `plain`, and as a judgment's did otherwise, `in_arm` saying whether a case equation is in force, with the binders it was read under where it was read off the scope, which the caller asks the scope about before taking the answer.
    fn sort(&self, type_: &Term, in_arm: bool, plain: bool) -> Option<(Option<Prefix>, Sort)>;

    /// Remember `type_`'s sort for the reduction that read it, in the table [`Memo::sort`] reads it from under the same `in_arm`, under the binders `prefix` holds.
    fn store_sort(&mut self, type_: Term, in_arm: bool, plain: bool, prefix: Prefix, sort: Sort);

    /// The remembered erased half of a position at `type_`, as [`Memo::sort`] hands back a sort.
    fn half(&self, type_: &Term, in_arm: bool) -> Option<(Option<Prefix>, Option<Erased>)>;

    /// Remember the erased half of a position at `type_`, read under the binders `prefix` holds.
    fn store_half(&mut self, type_: Term, in_arm: bool, prefix: Prefix, half: Option<Erased>);

    /// The remembered type of `term`, `in_arm` saying whether a case equation is in force, as [`Memo::sort`] hands back a sort.
    fn infer(&self, term: &Term, in_arm: bool) -> Option<(Option<Prefix>, (Term, bool))>;

    /// Remember `term`'s type, in the table [`Memo::infer`] reads it from under the same `in_arm`.
    fn store_infer(&mut self, term: Term, in_arm: bool, prefix: Prefix, typed: (Term, bool));

    /// Whether `term` is remembered to check at `expected`: `Some`, with the binders that was read under where it was read off the scope.
    fn checked(&self, term: &Term, expected: &Term, in_arm: bool)
    -> Option<(Option<Prefix>, bool)>;

    /// Remember that `term` checks at `expected`, and whether its check closed a group that does not descend.
    fn store_checked(
        &mut self,
        term: &Term,
        expected: &Term,
        in_arm: bool,
        prefix: Prefix,
        closed: bool,
    );

    /// The remembered verdict of comparing `this` with `that` by `by`, as [`Memo::infer`] hands back a type: the one plain reduction reached where `plain`, and a judgment's otherwise.
    fn converted(
        &self,
        by: &By,
        this: &Term,
        that: &Term,
        in_arm: bool,
        plain: bool,
    ) -> Option<(Option<Prefix>, Converted)>;

    /// Remember the verdict of the comparison `goal` — what it is compared by, then its two sides — for the reduction it was reached under.
    fn store_converted(
        &mut self,
        goal: (By, Term, Term),
        in_arm: bool,
        plain: bool,
        prefix: Prefix,
        converted: Converted,
    );

    /// The closed machine's memo, for the run in progress.
    fn closed(&mut self) -> &mut ClosedMemo;

    /// A run of the closed machine is about to start: what the memo sets aside for it, for [`Memo::end_closed_run`] to restore. A memo that remembers a closed term's value for the declaration sets nothing aside; one that remembers nothing hands over the table it holds, so the run starts from none and a run made inside another's fold leaves the outer one's as it found it.
    fn begin_closed_run(&mut self) -> Option<ClosedMemo>;

    /// The run [`Memo::begin_closed_run`] opened has ended: what it set aside is the memo again.
    fn end_closed_run(&mut self, outer: Option<ClosedMemo>);

    /// Discard every remembered reduct, sort, type, check and verdict. Called wherever the budget is restored, which is what makes a hit on them free rather than order-dependent.
    fn begin_declaration(&mut self);

    /// Discard what was read off the scope: the local-bearing reducts, the classifications the certifier's conversion classed, and the scoped sorts, types, checks and verdicts. Called wherever the set of case equations in force changes, or what an arm's restated ones settled to is forgotten; wherever a local is re-typed, by an arm or by the bracket that closes it; and wherever a group's members begin or cease to be read by value: what each is a function of, besides the definition store.
    fn begin_equations(&mut self);

    /// A settlement narrows the equations in force: the answers read off the scope under the ones it withholds are set aside, of the reductions it reaches — plain reduction's alone inside a span of it, since nothing else runs there, and every scoped table otherwise, as [`Memo::begin_equations`] reaches them — and the settlement starts from none.
    ///
    /// **What was set aside is what asking again gives once the equations are restored.** A settlement reduces, and a question it puts to conversion opens binders and assumes no equation, so nothing it does reaches what the answers set aside read; [`Memo::hand_back`] puts them back where it restores the equations, and what the settlement remembered under the narrowed ones goes.
    fn set_aside(&mut self, plain: bool) -> Aside;

    /// Put back what [`Memo::set_aside`] set aside, where the settlement restores the equations it narrowed: what was remembered under the narrowed ones goes.
    fn hand_back(&mut self, aside: Aside);

    /// Discard the typings read off the scope, and nothing else. Called wherever what the enclosing arms established for the call recorder changes: a group typed inside a term closes under it, so a type or a check remembered on one side of that change does not answer on the other. A reduct and a sort read none of it. Called too where an arm binds a `let`-bound local again: a typing of a term naming it read what it stood for, and a reduct, a sort and a verdict are keyed by value and name none.
    fn begin_sizes(&mut self);

    /// Discard every remembered type and check, the declaration's and the scope's, and nothing else. Called where a walk's records are taken back (`Certifier::withdraw`), a refused walk's and a walk aside's, and where a read ends (`Certifier::read`), whose typings recorded none: a hit records the position it answers and none inside its term, which the typing it stands for recorded, so a typing remembered there would answer for positions nothing recorded. A reduct, a sort, an erased half and a verdict record nothing.
    ///
    /// The typings remembered before the walk go too, though their positions stand. A refused walk outlives its refusal only at an arm no reduction takes and at a candidate of the search for a value, which leaves it to the search's end, any other ending its item; a walk aside is that search, which drops them once as it ends; and a read ends once. Each costs the typings made again after it, and keeping them would take a journal of what every walk remembers, kept for those paths.
    fn discard_typings(&mut self);
}

pub struct Memos {
    /// Weak-head reducts of local-free terms, per entry point: plain, and rec-forced. Free on a hit, and cleared at every declaration boundary — see the module documentation for why those two go together, and for why `whnf` reaches this at every level rather than only at the crate's edge.
    whnf: HashMap<Term, Term>,
    forced: HashMap<Term, Term>,
    /// The same two tables for *local-bearing* terms, whose reducts are a function of the definition store **and the case equations in force**. The key cannot carry the second, so the tables live only as long as that set does: [`Memos::begin_equations`] clears them wherever an equation is assumed or retracted, a settlement sets them aside while it withholds some ([`Memos::set_aside`]), and [`Memos::begin_declaration`] clears them with the rest. Within one such span a term's reduct is as fixed as a closed term's is within a declaration, and the web of definitions the index inversion forces at `Eq()(top(n), 0)` — each naming the one before it twice, a local in every one — would be re-derived `2^n` times without exactly this.
    ///
    /// **One pair for each of the two reductions**: the first for a judgment's, which may ask the certifier's conversion which terms are one, and the second for plain reduction, which asks nothing (`ByValue::plainly`). A local-bearing term's reduct under one is not its reduct under the other, and neither table may answer for the other. The reducts of local-free terms need no second table: nothing is asked of a term that names no local, so they are one function of the definition store under both.
    local: [HashMap<Term, Term>; 2],
    local_forced: [HashMap<Term, Term>; 2],
    /// The sort of each type classified: [`Sort::of`]'s own answer. A type is a graph — a record of two fields at one type holds one node twice — and its sort asks each field's, so remembered by type a shared field is classified once where recomputing classifies it once per path. Free on a hit; a sort alone is kept, as a type alone is. One for each of the two reductions, as the local-bearing reducts have and in their order: a sort is read through reducts.
    sorts: [Lives<Term, Sort>; 2],
    /// Which erased half a position at each type belongs to — a type, a proof, or neither — which is its sort read once more: what `Certifier::record_checked` asks at every position it records, so that the question costs one answer per type and not one per position.
    halves: Lives<Term, Option<Erased>>,
    /// The type inferred for each term: `infer`'s own answer, remembered as the reducts are. A reduct is a graph whose tree can be exponential in its depth, and so is a body read by value, its `let`s unfolded — every line a term over the function's parameters; typing walks what it meets, and remembered by term a subterm shared across that tree is typed once. Free on a hit, as every table's is — see [`Certifier::infer_hit`](super::Certifier::infer_hit) for the terms it is refused. Beside it, whether the typing closed a group that does not descend, which a hit counts again: filed with the typing, it lives as long as the entry does.
    types: Lives<Term, (Term, bool)>,
    /// Each term checked, beside the type it was checked at. The rules that introduce a function and a record, and the one that descends a `let`, check a term without inferring it, so a tuple whose two fields are one node is checked against its record once per path unless the check itself is remembered. Only that a term checked is kept, and whether its check closed a group that does not descend: a refusal ends its item's check.
    checked: Lives<Checked, bool>,
    /// The verdict of each comparison decided with no pair of heads left apart inside its own unfolding, at its type, with the pairs its derivation unfolded ([`Converted`]): `convert`'s own answer, both ways. Two terms that are equal graphs built apart are compared along every path that reaches a pair of their nodes, and remembered by pair each is compared once. A verdict that left a pair of heads apart is true of the path it was reached on, and is not kept — see `convert`'s `Pairs`. One for each of the two reductions, as the sorts have: a comparison reduces its sides, so a verdict plain reduction reached is not the verdict of a judgment's, which may have asked.
    converted: [Lives<Compared, Converted>; 2],
    /// What the closed machine's runs have answered ([`ClosedMemo`]): a closed term's value is a function of the definition store, as a local-free reduct is, and lives the declaration with them. A memo that remembers nothing keeps one for a run ([`Memo::begin_closed_run`]), which the machine cannot do without: a fold over a neutral accumulator is linear by it.
    closed: ClosedMemo,
    /// What classifying each stuck operation found (`curios_analysis::Classification`), by the operation as reduction left it, for the stuck fold above it to extend rather than walk the operation again. One no conversion class entered reads the operation alone — its walk reduces nothing and asks nothing — so it lives the declaration, local-bearing as the operation is; one the certifier's conversion classed rests on what that question read, the equations in force and the types the locals stand at, as a local-bearing reduct does, and lives as long as they ([`Memos::begin_equations`]). Only a judgment's reduction takes a stuck fold again, so there is no table for plain reduction.
    classifications: HashMap<Term, Rc<Classification>>,
    classified: HashMap<Term, Rc<Classification>>,
    /// What a climb of each recursive group found, the group naming no local and holding no metavariable, by the group as generalized (`curios_analysis::held_pairs`): plain reduction of such a group reads the definition store alone, as a local-free reduct does, and lives the declaration with them. Free on a hit, so two instances of a group compared again read the levels the first comparison climbed.
    held: HashMap<Keyed<RecGroup>, Option<HeldHeads>>,
    /// The canonical node of each local-free key the declaration's tables file and ask by ([`Memos::key`]).
    keys: Sharing,
}

impl Memos {
    pub fn new() -> Self {
        Self {
            whnf: HashMap::new(),
            forced: HashMap::new(),
            local: [HashMap::new(), HashMap::new()],
            local_forced: [HashMap::new(), HashMap::new()],
            sorts: [Lives::new(), Lives::new()],
            halves: Lives::new(),
            types: Lives::new(),
            checked: Lives::new(),
            converted: [Lives::new(), Lives::new()],
            closed: ClosedMemo::default(),
            classifications: HashMap::new(),
            classified: HashMap::new(),
            held: HashMap::new(),
            keys: Sharing::new(),
        }
    }

    /// `term` as a table files and asks it: its canonical node where it names no local.
    fn key(&self, term: &Term) -> Term {
        match term.has_local_free() {
            true => term.clone(),
            false => self.keys.share(term),
        }
    }
}

impl Memo for Memos {
    fn classification(&self, term: &Term) -> Option<Rc<Classification>> {
        self.classifications
            .get(term)
            .or_else(|| self.classified.get(term))
            .cloned()
    }

    fn store_classification(&mut self, term: Term, classification: Classification) {
        let table = match classification.classed() {
            true => &mut self.classified,
            false => &mut self.classifications,
        };
        table.insert(term, Rc::new(classification));
    }

    fn held(&self, group: &RecGroup) -> Option<Option<HeldHeads>> {
        self.held.get(&Keyed::new(group.clone())).cloned()
    }

    fn store_held(&mut self, group: RecGroup, held: Option<HeldHeads>) {
        self.held.insert(Keyed::new(group), held);
    }

    fn whnf(&self, term: &Term, forced: bool, plain: bool) -> Option<Term> {
        // Dispatched by whether the term mentions a local, on the lookup as on the store, so a closed term is never answered from the scoped tables nor a local-bearing one from the tables that outlive a scope.
        match (term.has_local_free(), forced) {
            (false, false) => self.whnf.get(&self.key(term)).cloned(),
            (false, true) => self.forced.get(&self.key(term)).cloned(),
            (true, false) => self.local[usize::from(plain)].get(term).cloned(),
            (true, true) => self.local_forced[usize::from(plain)].get(term).cloned(),
        }
    }

    fn store_whnf(&mut self, term: Term, forced: bool, plain: bool, reduct: Term) {
        match (term.has_local_free(), forced) {
            (false, false) => self.whnf.insert(self.key(&term), reduct),
            (false, true) => self.forced.insert(self.key(&term), reduct),
            (true, false) => self.local[usize::from(plain)].insert(term, reduct),
            (true, true) => self.local_forced[usize::from(plain)].insert(term, reduct),
        };
    }

    fn sort(&self, type_: &Term, in_arm: bool, plain: bool) -> Option<(Option<Prefix>, Sort)> {
        let life = judged(&[type_], in_arm)?;

        self.sorts[usize::from(plain)].get(&self.key(type_), life)
    }

    fn store_sort(&mut self, type_: Term, in_arm: bool, plain: bool, prefix: Prefix, sort: Sort) {
        if let Some(life) = judged(&[&type_], in_arm) {
            let type_ = self.key(&type_);
            self.sorts[usize::from(plain)].insert(type_, life, prefix, sort);
        }
    }

    fn half(&self, type_: &Term, in_arm: bool) -> Option<(Option<Prefix>, Option<Erased>)> {
        let life = judged(&[type_], in_arm)?;

        self.halves.get(&self.key(type_), life)
    }

    fn store_half(&mut self, type_: Term, in_arm: bool, prefix: Prefix, half: Option<Erased>) {
        if let Some(life) = judged(&[&type_], in_arm) {
            let type_ = self.key(&type_);
            self.halves.insert(type_, life, prefix, half);
        }
    }

    fn infer(&self, term: &Term, in_arm: bool) -> Option<(Option<Prefix>, (Term, bool))> {
        let life = judged(&[term], in_arm)?;

        self.types.get(&self.key(term), life)
    }

    fn store_infer(&mut self, term: Term, in_arm: bool, prefix: Prefix, typed: (Term, bool)) {
        if let Some(life) = filed(judged(&[&term], in_arm), typed.1) {
            let term = self.key(&term);
            self.types.insert(term, life, prefix, typed);
        }
    }

    fn checked(
        &self,
        term: &Term,
        expected: &Term,
        in_arm: bool,
    ) -> Option<(Option<Prefix>, bool)> {
        let life = judged(&[term, expected], in_arm)?;

        self.checked
            .get(&Keyed::new((term.clone(), expected.clone())), life)
    }

    fn store_checked(
        &mut self,
        term: &Term,
        expected: &Term,
        in_arm: bool,
        prefix: Prefix,
        closed: bool,
    ) {
        if let Some(life) = filed(judged(&[term, expected], in_arm), closed) {
            self.checked.insert(
                Keyed::new((term.clone(), expected.clone())),
                life,
                prefix,
                closed,
            );
        }
    }

    fn converted(
        &self,
        by: &By,
        this: &Term,
        that: &Term,
        in_arm: bool,
        plain: bool,
    ) -> Option<(Option<Prefix>, Converted)> {
        let life = compared(by, this, that, in_arm)?;

        self.converted[usize::from(plain)]
            .get(&Keyed::new((by.clone(), this.clone(), that.clone())), life)
    }

    fn store_converted(
        &mut self,
        goal: (By, Term, Term),
        in_arm: bool,
        plain: bool,
        prefix: Prefix,
        converted: Converted,
    ) {
        if let Some(life) = compared(&goal.0, &goal.1, &goal.2, in_arm) {
            self.converted[usize::from(plain)].insert(Keyed::new(goal), life, prefix, converted);
        }
    }

    fn closed(&mut self) -> &mut ClosedMemo {
        &mut self.closed
    }

    fn begin_closed_run(&mut self) -> Option<ClosedMemo> {
        None
    }

    fn end_closed_run(&mut self, _: Option<ClosedMemo>) {}

    fn begin_declaration(&mut self) {
        self.keys = Sharing::new();
        self.whnf.clear();
        self.forced.clear();
        self.closed.clear();
        self.classifications.clear();
        self.held.clear();
        for sorts in &mut self.sorts {
            sorts.begin_declaration();
        }
        self.halves.begin_declaration();
        self.types.begin_declaration();
        self.checked.begin_declaration();
        for converted in &mut self.converted {
            converted.begin_declaration();
        }
        self.begin_equations();
    }

    fn begin_equations(&mut self) {
        for table in self.local.iter_mut().chain(&mut self.local_forced) {
            table.clear();
        }
        self.classified.clear();
        for sorts in &mut self.sorts {
            sorts.begin_equations();
        }
        self.halves.begin_equations();
        self.types.begin_equations();
        self.checked.begin_equations();
        for converted in &mut self.converted {
            converted.begin_equations();
        }
    }

    fn set_aside(&mut self, plain: bool) -> Aside {
        let mut aside = Aside {
            plain,
            local: Default::default(),
            local_forced: Default::default(),
            sorts: Default::default(),
            halves: HashMap::new(),
            types: HashMap::new(),
            checked: HashMap::new(),
            converted: Default::default(),
            classified: HashMap::new(),
        };
        for index in reached(plain) {
            aside.local[index] = mem::take(&mut self.local[index]);
            aside.local_forced[index] = mem::take(&mut self.local_forced[index]);
            aside.sorts[index] = self.sorts[index].take_scope();
            aside.converted[index] = self.converted[index].take_scope();
        }
        if !plain {
            aside.halves = self.halves.take_scope();
            aside.types = self.types.take_scope();
            aside.checked = self.checked.take_scope();
            aside.classified = mem::take(&mut self.classified);
        }

        aside
    }

    fn hand_back(&mut self, mut aside: Aside) {
        for index in reached(aside.plain) {
            self.local[index] = mem::take(&mut aside.local[index]);
            self.local_forced[index] = mem::take(&mut aside.local_forced[index]);
            self.sorts[index].scope = mem::take(&mut aside.sorts[index]);
            self.converted[index].scope = mem::take(&mut aside.converted[index]);
        }
        if !aside.plain {
            self.halves.scope = aside.halves;
            self.types.scope = aside.types;
            self.checked.scope = aside.checked;
            self.classified = aside.classified;
        }
    }

    fn begin_sizes(&mut self) {
        self.types.begin_equations();
        self.checked.begin_equations();
    }

    fn discard_typings(&mut self) {
        self.types.begin_declaration();
        self.checked.begin_declaration();
    }
}

/// The life of a comparison's verdict ([`judged`]), over its two sides and the type they are compared at, where there is one. What a lookup reads of the scope it reads of a local the sides name.
fn compared(by: &By, this: &Term, that: &Term, in_arm: bool) -> Option<Life> {
    match by {
        By::Type(type_) => judged(&[type_, this, that], in_arm),
        By::Lookup | By::Structure => judged(&[this, that], in_arm),
    }
}

/// The life of a judgment over `terms` — a sort, a typing, a verdict — `in_arm` saying whether a case equation is in force: the declaration's where every term is local-free and the judgment is made outside every arm, and the scope's otherwise. `None` where nothing is remembered: a loose index a binder outside the term gives meaning to.
fn judged(terms: &[&Term], in_arm: bool) -> Option<Life> {
    if terms.iter().any(|term| term.reach() != 0) {
        return None;
    }

    Some(
        match !in_arm && terms.iter().all(|term| !term.has_local_free()) {
            true => Life::Declaration,
            false => Life::Scope,
        },
    )
}

/// The life a typing is filed under, its terms' ([`judged`]) and `closed` saying whether it closed a group that does not descend: the scope's where it did. Such a group stands on a value of what it answers, which is looked for among the locals in scope ([`witness()`](super::witness())), so its typing read the binders around it whatever its terms name.
fn filed(life: Option<Life>, closed: bool) -> Option<Life> {
    match closed {
        true => life.map(|_| Life::Scope),
        false => life,
    }
}

/// The reductions whose scoped tables a narrowing reaches: plain reduction's alone inside a span of it, and both otherwise.
fn reached(plain: bool) -> std::ops::Range<usize> {
    match plain {
        true => 1..2,
        false => 0..2,
    }
}
