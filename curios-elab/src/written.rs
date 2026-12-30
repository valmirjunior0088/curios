//! A term a report shows, as a program writes it where the report's reader stands: each witness resolution puts back there left as an open slot, each proof elaboration fills again there left as a held place, each method projected off one called as a program calls it, and each match on an equation written as a function's body written as the match.
//!
//! **What a report leaves out for elaboration to fill is settled by the procedure that fills it, where the reader stands.** A witness has no spelling, so a report leaves one out exactly where resolution, run where the reader stands, answers with a dictionary that converts with it, and declines the term elsewhere. The answer is resolution's own ([`resolve_witness`]), under the binders the term opens, the equations of the arms it enters, and the definitions as they elaborated: a model of it beside the printer would be a second statement held to the first by nothing. A proof has a spelling, but not always one that reads back: the procedure that proves a bound writes its proof over the bound's reduct, the definitions it opened included. So a hidden member whose type is a proposition is left out exactly where what fills an omitted one, run where the reader stands, proves it ([`Writing::filled_again`]), or would by a condition its search is told, where the refusal the report is of was told it already ([`stated_by_a_condition`]); the proof it gives converts with the term's, a proposition being proof-irrelevant. Why is `documentation/design/tooling/a-diagnostic-spells-what-its-reader-can-write.md`.
//!
//! **The term is walked closed**, as `curios-core`'s marking walk walks one: no scope is opened and closed again, the variables standing for the binders entered are kept, and what is asked is instantiated at them. What a term with no loose index is written as is kept: wherever the walk stands under the same `use` binders where writing it asked nothing, and otherwise for the scope whose `use` binders and equations it was written under and for the facts in scope there. So what is written shares as the term does wherever the same questions are answered alike. A binder is entered into the context at its type, under its mark, so a `use` one joins the witness scope; an arm is entered with the equations elaboration typed it under; a local `let` is entered at its definition. A scope the walk crosses with no type for its binders leaves a question about them unanswered, and an arm whose equations it could not install leaves every witness under it as it stands.
//!
//! **A question leaves the elaborator as it found it**: it runs as an oracle, so what it leaves waiting goes with it, and every solution it lands is rolled back. What it needs of an unfinished declaration and what it asks of the declarations around it are set aside by [`written`]'s callers ([`Context::reporting`]).

use {
    crate::{
        Binders, Context, Entailed, Error, InductCase, Occurrence, Opened, Outcome, Passed,
        Resolution, ScrutineeCase, SlotPositions, Trivial, convert_outcome, entail,
        enter_catch_all, enter_induct_case, enter_value_case, expect, insert_witness_argument,
        is_prop, method_type, read_by_name, reduce_with, reference, resolve_witness, sort_of,
        stand_beneath_steps, stated_by_a_condition, states_a_fact, synth_neutral,
        trivially_inhabited, zonk_solved_term_metas,
    },
    curios_common::{InfixOp, Keyed, Plicity, recurse},
    curios_core::{
        Apply, Argument, Arity, Atom, Bound, Build, CalleeId, Carrier, Cases, Entry, Field, Free,
        Func, FuncType, Global, InductArm, InductType, Instance, Intrinsic, Keys, Let, LetBinding,
        Match, Mention, MetavarSpine, Nat, Operand, Produced, Proj, Scope, Struct, StructType,
        Subterm, Telescope, Term, Traverse, TupleType, Two, Universes, Var, Variant, Visit,
        Visitor, WitnessOrigin, method_labels, method_spelling,
    },
    curios_num::{Binary, Natural},
    curios_surface::{
        FieldLabel, IntrinsicForm, Lowered, Method, Node, Numeral, SyntaxRegistry, Transient,
        WrittenAt, WrittenField, WrittenPlace, WrittenProj, embed, intrinsic_call, intrinsic_form,
        left_to_elaboration,
    },
    std::{
        collections::{BTreeSet, HashMap},
        hash::{Hash, Hasher},
        mem,
        rc::Rc,
    },
};

/// `term` as a program writes it for a reader standing in the frames the context stands in: see the module documentation. A local nobody named is written as what its reader has for it, a term or a variable of theirs ([`read_by_name`]). Infallible: a question that cannot be answered leaves its witness as it stands.
///
/// Where the refusal being reported was told conditions of the facts in scope (`Context::told_here`), a proof one of them states is left out with no search made for it.
pub fn written(context: &mut Context, term: &Term) -> Lowered {
    let term = read_by_name(context, term);
    Writing {
        told: context.told_here(),
        entered: Vec::new(),
        unasked: HashMap::new(),
        layers: vec![Layer::default()],
        asked: false,
        unrefined: 0,
    }
    .term(context, &term)
}

/// A node the walk wrote, told apart by its address and holding the node, so the address is the node's for as long as the memo keys by it: the walk opens binders and drops what it made, and a node met later could take a freed one's address and be answered with what another was written as.
struct Addressed(Term);

impl PartialEq for Addressed {
    fn eq(&self, other: &Self) -> bool {
        self.0.identity() == other.0.identity()
    }
}

impl Eq for Addressed {}

impl Hash for Addressed {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.0.identity().hash(state);
    }
}

/// What a name in scope states a fact by: its type, and the term it stands for where it stands for one, as a `let`'s does, which the search reads a record's fields through.
type Stated = (Term, Option<Term>);

/// What the walk wrote in one witness scope: each term with no loose index as it was written, by node, in a table for each list of facts it was written among, since a proof is left out where the facts in scope prove it again. Two scopes that state the same facts share a table, so a term held under both is written once.
struct Layer {
    /// What states a fact ([`states_a_fact`]) among what was entered in this scope, outermost first, each once.
    facts: Vec<Stated>,
    /// The place in `written` of the table of each list of facts met but the empty one's, which is the first.
    tables: HashMap<Keyed<Vec<Stated>>, usize>,
    written: Vec<HashMap<Addressed, Lowered>>,
    /// The place in `written` of the table of the facts in scope now.
    at: usize,
}

impl Default for Layer {
    fn default() -> Self {
        Self {
            facts: Vec::new(),
            tables: HashMap::new(),
            written: vec![HashMap::new()],
            at: 0,
        }
    }
}

impl Layer {
    fn get(&self, term: &Term) -> Option<Lowered> {
        self.written[self.at].get(&Addressed(term.clone())).cloned()
    }

    fn insert(&mut self, term: &Term, written: Lowered) {
        self.written[self.at].insert(Addressed(term.clone()), written);
    }

    fn enter(&mut self, fact: Stated) {
        self.facts.push(fact);
        let next = self.written.len();
        self.at = *self
            .tables
            .entry(Keyed::new(self.facts.clone()))
            .or_insert(next);
        if self.at == next {
            self.written.push(HashMap::new());
        }
    }

    /// Where the scope's facts stand, for [`Layer::leave`] to go back to.
    fn standing(&self) -> (usize, usize) {
        (self.facts.len(), self.at)
    }

    fn leave(&mut self, (facts, at): (usize, usize)) {
        self.facts.truncate(facts);
        self.at = at;
    }
}

/// The walk's state beside the context it enters binders into.
struct Writing {
    /// What the conditions told of the facts in scope where the walk began state, looked among before a proof is searched for ([`proved_there`]). They hold wherever the walk goes, which leaves no arm and no binder it began in.
    told: Rc<[Term]>,
    /// The terms standing for the binders entered, outermost first: a loose index `k` names the `k`th from the end.
    entered: Vec<Term>,
    /// What a term with no loose index was written as where writing it asked the context nothing, by node: the same wherever the walk stands under the same `use` binders, so a term every arm of a match holds is written once. A `use` binder is a function's or a tuple's alone, a constructor's payload taking none.
    unasked: HashMap<Addressed, Lowered>,
    /// What any other term with no loose index was written as in each witness scope the walk stands in, innermost last: a `use` binder or an arm opens one. Resolution reads the `use` binders, the search for a proof reads the facts, resolution asks that search for a witness's own bound, and both read an arm's equations.
    layers: Vec<Layer>,
    /// Whether what is being written has asked the context a question a witness scope, or the facts in scope, may answer otherwise. A question is marked before a walk that holds no equation of its arm leaves it unasked: there too the term is written otherwise than elsewhere.
    asked: bool,
    /// How many arms the walk stands in whose equations it could not install: a witness under one is left as it stands.
    unrefined: usize,
}

impl Writing {
    fn term(&mut self, context: &mut Context, term: &Term) -> Lowered {
        if matches!(
            &**term,
            Subterm::Var(_) | Subterm::Instance(_) | Subterm::Sort(_)
        ) {
            return embed(term);
        }
        if !term.closed() {
            return recurse(|| self.node(context, term));
        }
        let node = Addressed(term.clone());
        if let Some(written) = self.unasked.get(&node) {
            return written.clone();
        }
        if let Some(written) = self.layer().get(term) {
            self.asked = true;
            return written;
        }

        let before = mem::replace(&mut self.asked, false);
        let written = recurse(|| self.node(context, term));
        match self.asked {
            true => self.layer_mut().insert(term, written.clone()),
            false => {
                self.unasked.insert(node, written.clone());
            }
        }
        self.asked |= before;

        written
    }

    fn layer(&self) -> &Layer {
        self.layers
            .last()
            .expect("the walk stands in a witness scope")
    }

    fn layer_mut(&mut self) -> &mut Layer {
        self.layers
            .last_mut()
            .expect("the walk stands in a witness scope")
    }

    /// Put what the name `name`, entered at `type_`, states among the facts in scope where it states one ([`states_a_fact`]) and is not there yet. One that cannot be read is taken to: a table more is filled, and no answer moves.
    fn enter_fact(&mut self, context: &mut Context, name: &Free, type_: &Term) {
        let fact = (type_.clone(), context.var_reduct(name).cloned());
        if !self.layer().facts.contains(&fact)
            && context
                .asking(|context| states_a_fact(context, name, type_))
                .unwrap_or(true)
        {
            self.layer_mut().enter(fact);
        }
    }

    fn node(&mut self, context: &mut Context, term: &Term) -> Lowered {
        match &**term {
            Subterm::FuncType(FuncType { telescope }) => {
                let telescope =
                    self.telescope(context, telescope, &mut |writing, context, body| {
                        writing.term(context, body)
                    });
                rebuilt(term, Subterm::FuncType(FuncType { telescope }))
            }
            Subterm::Func(Func { telescope }) => {
                if let Some(method) = method_given(context, term) {
                    return Lowered::from(Transient::Method(method));
                }
                let named = named_by_its_body(context, telescope);
                let telescope = named.as_ref().unwrap_or(telescope);
                let telescope =
                    self.telescope(context, telescope, &mut |writing, context, body| {
                        writing.term(context, body)
                    });
                rebuilt(term, Subterm::Func(Func { telescope }))
            }
            Subterm::TupleType(TupleType { telescope }) => {
                let telescope = self.telescope(context, telescope, &mut |_, _, ()| ());
                rebuilt(term, Subterm::TupleType(TupleType { telescope }))
            }
            Subterm::Let(let_) => self.let_(context, term, let_),
            Subterm::Match(elimination) => self.match_(context, term, elimination),
            Subterm::Apply(Apply { head, arguments }) => {
                if let Subterm::Proj(Proj {
                    head: dictionary,
                    field: Field::Struct(concept, index),
                }) = &**head
                    && let Some(called) =
                        self.method(context, dictionary, *concept, *index, Some(arguments))
                {
                    return called;
                }
                if let Subterm::Func(function) = &**head
                    && let Some(matched) = self.on_an_equation(context, term, function, arguments)
                {
                    return matched;
                }
                let callee = callee_of(head);
                let members = arguments
                    .iter()
                    .map(|argument| (argument.plicity, &argument.term))
                    .collect::<Vec<_>>();
                let opened = self.instantiated(head);
                let filled = self.filled_again(context, &callee, &members, |context| {
                    let named = as_named(context, &opened)?;
                    parameters_of(context, &named)
                });
                let head = self.term(context, head);
                let arguments = arguments
                    .iter()
                    .zip(filled)
                    .map(|(argument, filled)| Argument {
                        term: match (argument.plicity, filled) {
                            (_, true) => held(context),
                            (Plicity::Witness, false) => {
                                self.witness(context, &argument.term, callee.clone())
                            }
                            _ => self.term(context, &argument.term),
                        },
                        plicity: argument.plicity,
                    })
                    .collect();
                rebuilt(term, Subterm::Apply(Apply { head, arguments }))
            }
            Subterm::Proj(Proj {
                head: dictionary,
                field: Field::Struct(concept, index),
            }) => match self.method(context, dictionary, *concept, *index, None) {
                Some(called) => called,
                None => self.children(context, term, &[]),
            },
            // A tuple's slot is read by the label its type gives it, as its source wrote it: elaboration resolved the label to the slot, and the tuple's type is the label's one statement.
            Subterm::Proj(Proj {
                head,
                field: Field::Tuple(index),
            }) => {
                self.asked = true;
                let label = tuple_label(context, &self.instantiated(head), *index);
                let head = self.term(context, head);
                match label {
                    Some(text) => rebuilt(
                        term,
                        Transient::Proj(WrittenProj {
                            head,
                            field: WrittenField::Label(FieldLabel {
                                text,
                                at: WrittenAt::default(),
                            }),
                        }),
                    ),
                    None => rebuilt(
                        term,
                        Subterm::Proj(Proj {
                            head,
                            field: Field::Tuple(*index),
                        }),
                    ),
                }
            }
            Subterm::InductType(induct_type) => {
                let declaration = context
                    .induct_decl(&induct_type.name)
                    .expect("a former a term in hand names is in hand");
                let marks = declaration.arity().marks();
                let callee = CalleeId::Function(Mention::Declaration(induct_type.name));
                let params = self.marked(context, &induct_type.params, &marks, &callee);
                let indices = induct_type
                    .indices
                    .iter()
                    .map(|index| self.term(context, index))
                    .collect();
                rebuilt(
                    term,
                    Subterm::InductType(InductType {
                        name: induct_type.name,
                        universes: induct_type.universes.clone(),
                        params,
                        indices,
                    }),
                )
            }
            Subterm::StructType(struct_type) => {
                let declaration = context
                    .struct_decl(&struct_type.name)
                    .expect("a former a term in hand names is in hand");
                let marks = declaration.arity.marks();
                let callee = CalleeId::Function(Mention::Declaration(struct_type.name));
                let params = self.marked(context, &struct_type.params, &marks, &callee);
                rebuilt(
                    term,
                    Subterm::StructType(StructType {
                        name: struct_type.name,
                        universes: struct_type.universes.clone(),
                        params,
                    }),
                )
            }
            Subterm::Variant(variant) => {
                // A constructor is called by its family's parameters, every one hidden, then its payload.
                let declaration = context
                    .induct_decl(&variant.name)
                    .expect("a former a term in hand names is in hand");
                let leading = declaration.parameter_marks();
                let payload = declaration
                    .payload_plicities(&variant.tag)
                    .expect("a constructor's value names a constructor of its family");
                let callee = CalleeId::Function(Mention::Declaration(variant.name));
                let params = self.instantiated_all(&variant.params);
                let filled = self.filled_again(
                    context,
                    &callee,
                    &with_marks(&variant.payload, &payload),
                    |context| {
                        let declaration = context.induct_decl(&variant.name)?;
                        let universe_context = declaration.universe_context().clone();
                        let case = declaration.constructor(&variant.tag)?.clone();
                        let occurrence = Occurrence {
                            instantiated: variant.name,
                            extent: None,
                        };
                        let (payload, _) = context
                            .instantiate_universe_bound(
                                &universe_context,
                                case.payload(),
                                occurrence,
                            )
                            .ok()?;
                        Some(payload.open(&params.iter().collect::<Vec<_>>()))
                    },
                );
                rebuilt(
                    term,
                    Subterm::Variant(Variant {
                        name: variant.name,
                        universes: variant.universes.clone(),
                        params: self.marked(context, &variant.params, &leading, &callee),
                        tag: variant.tag.clone(),
                        payload: self.held_or_marked(
                            context,
                            &variant.payload,
                            &payload,
                            &filled,
                            &callee,
                        ),
                    }),
                )
            }
            Subterm::Struct(literal) => {
                let declaration = context
                    .struct_decl(&literal.name)
                    .expect("a former a term in hand names is in hand");
                let (parameters, fields) =
                    (declaration.arity.marks(), declaration.fields().marks());
                let callee = CalleeId::Structure(literal.name);
                let params = self.instantiated_all(&literal.params);
                let filled = self.filled_again(
                    context,
                    &callee,
                    &with_marks(&literal.fields, &fields),
                    |context| {
                        let declaration = context.struct_decl(&literal.name)?;
                        let universe_context = declaration.universe_context.clone();
                        let arity = declaration.arity.clone();
                        let occurrence = Occurrence {
                            instantiated: literal.name,
                            extent: None,
                        };
                        let (arity, _) = context
                            .instantiate_universe_bound(&universe_context, &arity, occurrence)
                            .ok()?;
                        Some(arity.open(&params.iter().collect::<Vec<_>>()))
                    },
                );
                rebuilt(
                    term,
                    Subterm::Struct(Struct {
                        name: literal.name,
                        universes: literal.universes.clone(),
                        params: self.marked(context, &literal.params, &parameters, &callee),
                        fields: self.held_or_marked(
                            context,
                            &literal.fields,
                            &fields,
                            &filled,
                            &callee,
                        ),
                    }),
                )
            }
            Subterm::Intrinsic(intrinsic) => {
                let mut held = self
                    .proved_again_there(context, intrinsic)
                    .into_iter()
                    .collect::<Vec<_>>();
                held.extend(self.typed_again_there(context, intrinsic));

                let written = self.children(context, term, &held);
                // Which premises are in scope is not marked, the table of what asked nothing being one for each list of them ([`Writing::telescope`]); what they answer is.
                self.asked |= context.witness_scope().next().is_some();
                operation_there(context, term, intrinsic, written)
            }
            _ => self.children(context, term, &[]),
        }
    }

    /// `members`, each under the mark `marks` gives it, a `use` member settled ([`Writing::witness`]). A declaration marks each of its members, so a member past the marks is a stop.
    fn marked(
        &mut self,
        context: &mut Context,
        members: &[Term],
        marks: &[Plicity],
        callee: &CalleeId,
    ) -> Vec<Lowered> {
        members
            .iter()
            .enumerate()
            .map(|(slot, member)| match mark(marks, slot) {
                Plicity::Witness => self.witness(context, member, callee.clone()),
                _ => self.term(context, member),
            })
            .collect()
    }

    /// [`Writing::marked`], each member `filled` marks as elaboration fills it again left as a held place ([`held`]).
    fn held_or_marked(
        &mut self,
        context: &mut Context,
        members: &[Term],
        marks: &[Plicity],
        filled: &[bool],
        callee: &CalleeId,
    ) -> Vec<Lowered> {
        members
            .iter()
            .enumerate()
            .map(
                |(slot, member)| match (filled.get(slot), mark(marks, slot)) {
                    (Some(true), _) => held(context),
                    (_, Plicity::Witness) => self.witness(context, member, callee.clone()),
                    _ => self.term(context, member),
                },
            )
            .collect()
    }

    /// Which of `members`, filled at one site against the telescope `telescope_of` reads where the walk stands, elaboration would fill again there were it left out: a hidden member whose type is a proposition the fill proves, or the procedure that proves a bound from the facts in scope ([`proved_there`]), and any other hidden member the inference of the call gives back where it is left out with those before it that are, the call posing for itself every witness the report leaves out ([`given_back`], [`Writing::restored`]). `callee` is what the site calls. The telescope is the declaration's at levels of its own, as the name the reader writes is read, and each member's type is read with the members before it as they stand. None where the telescope cannot be read, and none under an arm whose equations were not installed.
    fn filled_again<B: Bound>(
        &mut self,
        context: &mut Context,
        callee: &CalleeId,
        members: &[(Plicity, &Term)],
        telescope_of: impl FnOnce(&mut Context) -> Option<Telescope<B>>,
    ) -> Vec<bool> {
        let mut filled = vec![false; members.len()];
        // An open slot is a held place already.
        let asked = |(mark, member): &(Plicity, &Term)| {
            *mark == Plicity::Implicit && !matches!(&***member, Subterm::Metavar(_))
        };
        if !members.iter().any(asked) {
            return filled;
        }
        self.asked = true;
        if self.unrefined > 0 {
            return filled;
        }
        let opened = members
            .iter()
            .map(|(_, member)| self.instantiated(*member))
            .collect::<Vec<_>>();
        let mut places = members
            .iter()
            .zip(&opened)
            .map(|((mark, member), opened)| match (mark, &***member) {
                (_, Subterm::Metavar(_)) => Place::Standing,
                (Plicity::Witness, _) if is_underway(context, opened) => Place::Standing,
                (Plicity::Witness, _) if self.restored(context, member) => Place::Posed,
                _ => Place::Written,
            })
            .collect::<Vec<_>>();

        context.asking_comparison(|context| {
            let Some(telescope) = telescope_of(context) else {
                return;
            };
            let mut cursor = telescope.cursor();
            for (slot, (member, opened)) in members.iter().zip(&opened).enumerate() {
                let Some(Entry { domain: bound, .. }) = cursor.entry() else {
                    return;
                };
                if asked(member) && proved_there(context, &self.told, &bound) {
                    filled[slot] = true;
                    places[slot] = Place::Standing;
                }
                cursor.advance(opened.clone());
            }
            for slot in 0..members.len() {
                if filled[slot] || !asked(&members[slot]) {
                    continue;
                }
                places[slot] = Place::LeftOut;
                filled[slot] = given_back(context, |context| {
                    read_members(context, callee, &telescope, members, &opened, &places)
                });
                if !filled[slot] {
                    places[slot] = Place::Written;
                }
            }
        });

        filled
    }

    /// `witness`, standing at a `use` position under the binders entered, as a program writes it there: the open slot elaboration would mint for it, where resolution answers with it, and itself walked otherwise.
    fn witness(&mut self, context: &mut Context, witness: &Term, callee: CalleeId) -> Lowered {
        match self.restored(context, witness) {
            true => embed(&context.open_witness_slot(WitnessOrigin {
                func: callee,
                role: None,
            })),
            false => self.term(context, witness),
        }
    }

    /// Whether resolution, asked where the walk stands for the concept application `witness` is a dictionary of, answers with a dictionary that converts with it.
    ///
    /// **A witness resolves through its own entry, which a report on one that holds a goal finds taken out.** Resolution then answers that the witness of that key was withheld, past every premise in scope, and the dictionary, named by the local its declaration elaborated under, is that witness, one standing at a key: what is written there resolves to it.
    fn restored(&mut self, context: &mut Context, witness: &Term) -> bool {
        // An open slot is one already.
        if matches!(&**witness, Subterm::Metavar(_)) {
            return false;
        }
        self.asked = true;
        // Nothing is known of a witness under an arm whose equations were not installed.
        if self.unrefined > 0 {
            return false;
        }
        let opened = self.instantiated(witness);
        let Some(goal) = dictionary_type(context, &opened) else {
            return false;
        };

        let own = is_underway(context, &opened);
        let origin = embed(&opened);
        let found = context.asking(|context| {
            Ok(match resolve_witness(context, &goal, None, &origin)? {
                Resolution::Poisoned => own,
                Resolution::Solved(answer) => {
                    let answer = zonk_solved_term_metas(context, &answer);
                    matches!(
                        convert_outcome(context, &goal, &answer, &opened),
                        Ok(Outcome::Converts)
                    )
                }
                _ => false,
            })
        });

        matches!(found, Ok(true))
    }

    /// The method at field `index` of `concept`, projected off `dictionary` and called with `arguments` where it heads a call, as a program calls it — its operator where the field has one and every proof the operator leaves out is proved again where the walk stands, the numeral where it is the call one is at its type, its call by its path otherwise — with the dictionary left to resolution where it would put it back, and written where it would not. `None` where the field is no method, which leaves the projection as it stands: a superclass edge is a dictionary.
    fn method(
        &mut self,
        context: &mut Context,
        dictionary: &Term,
        concept: Global,
        index: usize,
        arguments: Option<&[Argument]>,
    ) -> Option<Lowered> {
        let Global::Authored(path) = concept else {
            return None;
        };
        context.concept(&concept)?;
        let record = context.struct_decl(&concept)?;
        let label = method_labels(record).get(index)?.to_string();
        // A superclass edge is a dictionary, written where it stands as one.
        let fields = record.fields().marks();
        if fields.get(index) != Some(&Plicity::Explicit) {
            return None;
        }
        // Each concept parameter at the mark its concept declares it with: a law's concept takes the dictionary it is about as a `use` parameter, `Eql/Lawful(A: Type, use Eql(A))`.
        let marks = record.arity.marks();
        // What the dictionary's type reduces to is read below as well, whatever is answered here.
        self.asked = true;
        let restored = self.restored(context, dictionary);
        let callee = CalleeId::Method {
            concept,
            field: label.clone(),
        };

        // An operator takes no written argument, so it stands only where resolution would put the dictionary back.
        if restored
            && let Some(arguments) = arguments
            && let Some(op) = context.syntax().operator_for(&path, &label)
            && let [left, right, filled @ ..] = arguments
            && left.plicity == Plicity::Explicit
            && right.plicity == Plicity::Explicit
            && filled
                .iter()
                .all(|argument| argument.plicity == Plicity::Implicit)
            && self.proved_again(context, dictionary, &callee, &concept, index, arguments)
        {
            let left = self.term(context, &left.term);
            let right = self.term(context, &right.term);

            return Some(Lowered::infix(op, left, right));
        }

        // A numeral takes no written argument either: the call elaboration writes for one at a type that is none of the literal's own stands as the numeral, where resolution would put the dictionary back.
        let number = context.syntax().number.number;
        if restored
            && number.concept.authored() == path
            && number.field == label
            && let Some([spelled]) = arguments
            && spelled.plicity == Plicity::Explicit
            && let Subterm::Intrinsic(Intrinsic::Nat(natural)) = &*spelled.term
            && let Some(natural) = natural.to_natural()
        {
            return Some(Lowered::num_lit(Numeral::Natural(natural)));
        }

        // A method's call takes the concept's parameters, then the witness, then — where it takes the method's own in its one group — the method's.
        let opened = self.instantiated(dictionary);
        let type_ = dictionary_type(context, &opened)?;
        let application = reduce_with(context, &type_).ok()?;
        let Subterm::StructType(StructType { params, .. }) = &*application else {
            return None;
        };
        let method = Method {
            concept,
            field: label,
        };
        let merged = takes_its_own(context, &method);
        let witness = match restored {
            true => embed(&context.open_witness_slot(WitnessOrigin {
                func: callee.clone(),
                role: None,
            })),
            false => self.term(context, dictionary),
        };
        // Each parameter is written as any argument is: it was read off the dictionary's type, which may hold what a reader writes otherwise, a method's projection among it.
        let parameters = params
            .iter()
            .map(|parameter| self.closed_over(parameter))
            .collect::<Vec<_>>();
        let leading = parameters
            .into_iter()
            .zip(&marks)
            .map(|(term, mark)| match mark {
                Plicity::Witness => Argument {
                    term: self.witness(context, &term, callee.clone()),
                    plicity: Plicity::Witness,
                },
                _ => Argument {
                    term: self.term(context, &term),
                    plicity: Plicity::Implicit,
                },
            })
            .chain(std::iter::once(Argument {
                term: witness,
                plicity: Plicity::Witness,
            }))
            .collect::<Vec<_>>();
        // Where the method's own arguments stand in the parameters' group, a concept parameter they determine is left out, as a call's hidden argument is ([`Writing::filled_again`]).
        let leading = match (merged, arguments) {
            (true, Some(arguments)) => {
                let members = params
                    .iter()
                    .zip(&marks)
                    .map(|(parameter, mark)| match mark {
                        Plicity::Witness => (Plicity::Witness, parameter),
                        _ => (Plicity::Implicit, parameter),
                    })
                    .chain(std::iter::once((Plicity::Witness, dictionary)))
                    .chain(
                        arguments
                            .iter()
                            .map(|argument| (argument.plicity, &argument.term)),
                    )
                    .collect::<Vec<_>>();
                let filled = self.filled_again(context, &callee, &members, |context| {
                    match Term::unwrap_or_clone(method_type(context, &method)?) {
                        Subterm::FuncType(FuncType { telescope }) => Some(telescope),
                        _ => None,
                    }
                });
                leading
                    .into_iter()
                    .zip(filled)
                    .map(|(argument, filled)| match filled {
                        true => Argument {
                            term: held(context),
                            plicity: argument.plicity,
                        },
                        false => argument,
                    })
                    .collect()
            }
            _ => leading,
        };
        let reference = Lowered::from(Transient::Method(method));
        let own = arguments.map(|arguments| {
            arguments
                .iter()
                .map(|argument| Argument {
                    term: match argument.plicity {
                        Plicity::Witness => self.witness(context, &argument.term, callee.clone()),
                        _ => self.term(context, &argument.term),
                    },
                    plicity: argument.plicity,
                })
                .collect::<Vec<_>>()
        });

        Some(match (merged, own) {
            (true, Some(own)) => applied(reference, leading.into_iter().chain(own).collect()),
            // The method as a value: its form, which a checked position instantiates and eta-expands.
            (true, None) => reference,
            (false, own) => {
                let field = applied(reference, leading);
                match own {
                    Some(own) => applied(field, own),
                    None => field,
                }
            }
        })
    }

    /// Whether every proof the operator form of a call of the method at `index` leaves out — what stands after its two operands — is proved again where the walk stands by the procedure that proves a bound from the facts in scope, or is a place left to elaboration already ([`left_to_elaboration`]), which the operator leaves out as a program's does.
    fn proved_again(
        &mut self,
        context: &mut Context,
        dictionary: &Term,
        callee: &CalleeId,
        concept: &Global,
        index: usize,
        arguments: &[Argument],
    ) -> bool {
        if arguments.len() == 2 {
            return true;
        }
        let projection = Term::from(Subterm::Proj(Proj {
            head: self.instantiated(dictionary),
            field: Field::Struct(*concept, index),
        }));
        let members = arguments
            .iter()
            .map(|argument| (argument.plicity, &argument.term))
            .collect::<Vec<_>>();
        let filled = self.filled_again(context, callee, &members, |context| {
            parameters_of(context, &projection)
        });

        filled[2..]
            .iter()
            .zip(&arguments[2..])
            .all(|(filled, argument)| *filled || left_to_elaboration(&argument.term))
    }

    /// A telescope's entries entered in order, each type walked and its binder entered into the context at that type under its mark, and `payload` walked under every binder.
    fn telescope<B: Bound, C: Bound<Lowered>>(
        &mut self,
        context: &mut Context,
        telescope: &Telescope<B>,
        payload: &mut dyn FnMut(&mut Self, &mut Context, &B) -> C,
    ) -> Telescope<C, Lowered> {
        match telescope {
            Telescope::Done(body) => Telescope::Done(Box::new(payload(self, context, body))),
            Telescope::Cons(mark, type_, rest, ..) => {
                let mark = *mark;
                let walked = self.term(context, type_);
                let opened = self.instantiated(type_);
                let rest = context.with_frame(|context| {
                    let binder = context.fresh(rest.first_hint());
                    context.enter(&binder, &opened, mark);
                    self.entered.push(Term::free_var(&binder));
                    // A premise is answered ahead of a declaration's witness, so an operator under one is written otherwise though nothing was asked of it outside.
                    let facts = self.layer().standing();
                    let outside = match mark {
                        Plicity::Witness => {
                            self.layers.push(Layer::default());
                            Some(mem::take(&mut self.unasked))
                        }
                        Plicity::Explicit | Plicity::Implicit => {
                            self.enter_fact(context, &binder, &opened);
                            None
                        }
                    };
                    let rest =
                        rest.map_body(|inner| recurse(|| self.telescope(context, inner, payload)));
                    if let Some(outside) = outside {
                        self.layers.pop();
                        self.unasked = outside;
                    }
                    self.layer_mut().leave(facts);
                    self.entered.pop();
                    rest
                });

                Telescope::cons(mark, walked, rest)
            }
        }
    }

    /// A `let`: each binding walked under the bindings before it and entered at its definition, and the tail walked under all of them.
    fn let_(&mut self, context: &mut Context, term: &Term, block: &Let) -> Lowered {
        let (bindings, tail) = (block.bindings(), block.tail());
        let before = self.entered.len();
        let facts = self.layer().standing();

        context.with_frame(|context| {
            let mut binders: Vec<Term> = Vec::with_capacity(bindings.len());
            let mut walked = Vec::with_capacity(bindings.len());
            for (index, binding) in bindings.iter().enumerate() {
                self.entered.extend(binders.iter().rev().cloned());
                let type_ = self.term(context, binding.type_());
                let value = self.term(context, binding.value());
                let opened_type = self.instantiated(binding.type_());
                let opened_value = self.instantiated(binding.value());
                self.entered.truncate(before);

                let binder = context.fresh(tail.hint(index));
                context.define_assuming(&binder, &opened_type, &opened_value);
                self.enter_fact(context, &binder, &opened_type);
                binders.push(Term::free_var(&binder));
                walked.push(LetBinding::new(type_, value));
            }

            self.entered.extend(binders.iter().rev().cloned());
            let tail = tail.map_body(|body| self.term(context, body));
            self.entered.truncate(before);
            self.layer_mut().leave(facts);

            rebuilt(term, Subterm::Let(Let::new(walked, tail)))
        })
    }

    /// A match on an equation that elaboration wrote as the body of `function`, applied to `arguments` where it stands, as the match its author wrote, which elaboration writes as that function again ([`Func::kept_side`]). A proof the function binds again is in scope of the arm as a fact, at its type there, and what is written holds a place wherever the arm names it: no author does, so it stands where elaboration put it. `None` for any other function.
    fn on_an_equation(
        &mut self,
        context: &mut Context,
        term: &Term,
        function: &Func,
        arguments: &[Argument],
    ) -> Option<Lowered> {
        let equality = Global::Authored(context.syntax().equality.family.authored());
        let left = function.kept_side(&equality, || context.fresh(None))?;
        let [side, equation, ..] = arguments else {
            return None;
        };
        let head = self.term(context, &equation.term);

        let written = context.with_frame(|context| {
            let mut read = function.telescope.cursor();
            read.advance(left);
            read.advance(equation.term.clone());
            let mut proofs = Vec::new();
            while let Some(Entry { domain, .. }) = read.entry() {
                let type_ = self.instantiated(&domain);
                let proof = context.fresh(None);
                context.assume(&proof, &type_);
                read.advance(Term::free_var(&proof));
                proofs.push(proof);
            }
            let bound = proofs.iter().map(Term::free_var).collect::<Vec<_>>();
            let opened = [&side.term, &equation.term]
                .into_iter()
                .chain(&bound)
                .collect::<Vec<_>>();
            let body = function.telescope.open(&opened);
            let Subterm::Match(matched) = &*body else {
                unreachable!("the body of a function of an equation is the match on it");
            };

            self.layers.push(Layer::default());
            let written = self.matched(context, term, head, matched, ScrutineeCase::Value);
            self.layers.pop();

            let places = proofs.iter().map(|_| held(context)).collect::<Vec<_>>();
            written
                .capture(&proofs.iter().collect::<Vec<_>>())
                .instantiate(&places.iter().collect::<Vec<_>>())
        });

        Some(written)
    }

    /// A match: its scrutinee and goal walked, and each arm walked in a frame of its own under the equations elaboration typed it under.
    fn match_(&mut self, context: &mut Context, term: &Term, elimination: &Match) -> Lowered {
        let head = self.term(context, &elimination.head);

        self.matched(context, term, head, elimination, ScrutineeCase::Whole)
    }

    /// [`Writing::match_`], its scrutinee written as `walked_head`.
    fn matched(
        &mut self,
        context: &mut Context,
        term: &Term,
        walked_head: Lowered,
        Match { head, goal, cases }: &Match,
        assumed: ScrutineeCase,
    ) -> Lowered {
        let goal = self.term(context, goal);
        let opened = self.instantiated(head);

        let cases = match cases {
            Cases::Bool {
                false_case,
                true_case,
            } => Cases::Bool {
                false_case: self.case(
                    context,
                    &opened,
                    &Term::intrinsic(Intrinsic::Bool(false)),
                    false_case,
                ),
                true_case: self.case(
                    context,
                    &opened,
                    &Term::intrinsic(Intrinsic::Bool(true)),
                    true_case,
                ),
            },
            Cases::Switch { keys, default } => Cases::Switch {
                keys: keys.map_at(|literal, body| self.case(context, &opened, &literal, body)),
                default: self.catch_all(context, &opened, keys, default),
            },
            Cases::Induct {
                family,
                cases,
                default,
                stated,
            } => Cases::Induct {
                family: *family,
                cases: cases
                    .iter()
                    .map(|(tag, arm)| {
                        (
                            tag.clone(),
                            self.induct_arm(context, &opened, tag, arm, assumed),
                        )
                    })
                    .collect(),
                default: default.as_ref().map(|default| self.term(context, default)),
                stated: stated.as_ref().map(|stated| self.term(context, stated)),
            },
            Cases::FreeMonoid { carrier } => Cases::FreeMonoid {
                carrier: self.carrier(context, &opened, carrier),
            },
        };

        rebuilt(
            term,
            Subterm::Match(Match {
                head: walked_head,
                goal,
                cases,
            }),
        )
    }

    /// An arm that binds nothing, walked in a frame where `head` is `value`.
    fn case(&mut self, context: &mut Context, head: &Term, value: &Term, body: &Term) -> Lowered {
        context.with_frame(|context| match enter_case(context, head, value) {
            true => {
                self.layers.push(Layer::default());
                let written = self.term(context, body);
                self.layers.pop();
                written
            }
            false => self.unrefined_term(context, body),
        })
    }

    /// What a dispatch on `head` takes past every one of `keys`, walked in a frame where each key's test failed, as elaboration types it ([`enter_catch_all`]).
    fn catch_all(
        &mut self,
        context: &mut Context,
        head: &Term,
        keys: &Keys,
        body: &Term,
    ) -> Lowered {
        let passed = Passed::of_keys(head, keys);
        context.with_frame(
            |context| match enter_catch_all(context, head, keys, &passed).is_ok() {
                true => {
                    self.layers.push(Layer::default());
                    let written = self.term(context, body);
                    self.layers.pop();
                    written
                }
                false => self.unrefined_term(context, body),
            },
        )
    }

    /// `body`, under an arm whose equations were not installed.
    fn unrefined_term(&mut self, context: &mut Context, body: &Term) -> Lowered {
        self.unrefined(|writing| writing.term(context, body))
    }

    /// `walk` run under an arm whose equations were not installed, in a witness scope of its own: what is written there is not what is written outside it.
    fn unrefined<R>(&mut self, walk: impl FnOnce(&mut Self) -> R) -> R {
        self.unrefined += 1;
        self.layers.push(Layer::default());
        let written = walk(self);
        self.layers.pop();
        self.unrefined -= 1;

        written
    }

    /// One constructor arm: its payload entered at the constructor's signature, the scrutinee refined to the case and the indices to their solution ([`enter_induct_case`]), and its body walked under them. Where the scrutinee's family cannot be read, the arm is crossed with its equations left out.
    fn induct_arm(
        &mut self,
        context: &mut Context,
        head: &Term,
        tag: &Atom,
        arm: &InductArm,
        assumed: ScrutineeCase,
    ) -> InductArm<Lowered> {
        let plicities = arm.plicities().to_vec();
        let before = self.entered.len();

        let body = context.with_frame(|context| {
            let labels = arm
                .body()
                .hint_iter()
                .map(|hint| context.fresh(hint))
                .collect::<Vec<_>>();
            let vars = labels.iter().map(Term::free_var).collect::<Vec<_>>();
            let refined = enter_case_of(context, head, tag, &labels, assumed);
            self.entered.extend(vars.iter().rev().cloned());
            let body = match refined {
                true => {
                    self.layers.push(Layer::default());
                    let body = arm.body().map_body(|body| self.term(context, body));
                    self.layers.pop();
                    body
                }
                false => arm
                    .body()
                    .map_body(|body| self.unrefined_term(context, body)),
            };
            self.entered.truncate(before);
            body
        });

        InductArm::new(body, plicities)
    }

    /// A free-monoid case split's two arms, each refined to its case, as elaboration typed them.
    fn carrier(
        &mut self,
        context: &mut Context,
        head: &Term,
        carrier: &Carrier,
    ) -> Carrier<Lowered> {
        match carrier {
            Carrier::Nat {
                empty_case,
                cons_case,
            } => {
                let zero = Term::intrinsic(Intrinsic::Nat(Nat::new(0usize)));
                let empty_case = self.case(context, head, &zero, empty_case);
                let cons_case = context.with_frame(|context| {
                    let predecessor = context.fresh(cons_case.first_hint());
                    let predecessor_var = Term::free_var(&predecessor);
                    context.assume(&predecessor, &Term::intrinsic(Intrinsic::NatType));
                    let successor = Term::intrinsic(Intrinsic::Nat(Nat::Succ(
                        Natural::one(),
                        predecessor_var.clone(),
                    )));
                    self.free_monoid_case(context, head, &successor, &[predecessor_var], cons_case)
                });

                Carrier::Nat {
                    empty_case,
                    cons_case,
                }
            }
            Carrier::List {
                elem,
                empty_case,
                cons_case,
            } => {
                let element = self.instantiated(elem);
                let sequence = Term::intrinsic(Intrinsic::ListType(element.clone()));
                let empty = Term::intrinsic(Intrinsic::List {
                    element: element.clone(),
                    items: vec![].into(),
                });
                let (empty_case, cons_case) = self.sequence(
                    context,
                    head,
                    (&element, &sequence, &empty),
                    |atom, tail| {
                        Term::intrinsic(Intrinsic::ListConcat {
                            element: element.clone(),
                            operands: vec![
                                Term::intrinsic(Intrinsic::List {
                                    element: element.clone(),
                                    items: vec![atom.clone()].into(),
                                }),
                                tail.clone(),
                            ],
                        })
                    },
                    (empty_case, cons_case),
                );

                Carrier::List {
                    elem: self.term(context, elem),
                    empty_case,
                    cons_case,
                }
            }
            Carrier::Bytes {
                empty_case,
                cons_case,
            } => {
                let atom = Term::intrinsic(Intrinsic::ByteType);
                let sequence = Term::intrinsic(Intrinsic::BytesType);
                let empty = Term::intrinsic(Intrinsic::Bytes(Binary::empty()));
                let (empty_case, cons_case) = self.sequence(
                    context,
                    head,
                    (&atom, &sequence, &empty),
                    |head, tail| {
                        Term::intrinsic(Intrinsic::BytesConcat {
                            operands: vec![
                                Term::intrinsic(Intrinsic::BytesAppend {
                                    bytes: Term::intrinsic(Intrinsic::Bytes(Binary::empty())),
                                    element: head.clone(),
                                }),
                                tail.clone(),
                            ],
                        })
                    },
                    (empty_case, cons_case),
                );

                Carrier::Bytes {
                    empty_case,
                    cons_case,
                }
            }
        }
    }

    /// A sequence's two arms, its cons arm binding the atom and the tail: see [`Writing::carrier`].
    fn sequence(
        &mut self,
        context: &mut Context,
        head: &Term,
        (atom_type, sequence, empty): (&Term, &Term, &Term),
        cons: impl FnOnce(&Term, &Term) -> Term,
        (empty_case, cons_case): (&Term, &Scope<Two>),
    ) -> (Lowered, Scope<Two, Lowered, WrittenPlace>) {
        let empty_case = self.case(context, head, empty, empty_case);
        let cons_case = context.with_frame(|context| {
            let atom = context.fresh(cons_case.first_hint());
            let tail = context.fresh(cons_case.second_hint());
            let (atom_var, tail_var) = (Term::free_var(&atom), Term::free_var(&tail));
            context.assume(&atom, atom_type);
            context.assume(&tail, sequence);
            let value = cons(&atom_var, &tail_var);
            self.free_monoid_case(context, head, &value, &[atom_var, tail_var], cons_case)
        });

        (empty_case, cons_case)
    }

    /// A free-monoid cons arm, its binders already entered at `binders`, refined to `value`.
    fn free_monoid_case<A: Arity>(
        &mut self,
        context: &mut Context,
        head: &Term,
        value: &Term,
        binders: &[Term],
        arm: &Scope<A>,
    ) -> Scope<A, Lowered, WrittenPlace> {
        let before = self.entered.len();
        self.entered.extend(binders.iter().rev().cloned());
        let refined = enter_case(context, head, value);
        let arm = match refined {
            true => {
                self.layers.push(Layer::default());
                let arm = arm.map_body(|body| self.term(context, body));
                self.layers.pop();
                arm
            }
            false => arm.map_body(|body| self.unrefined_term(context, body)),
        };
        self.entered.truncate(before);

        arm
    }

    /// The operand of `intrinsic` that is the proof of its bound ([`Intrinsic::bound`]), by its place among the node's operands ([`Intrinsic::bound_slot`]), where elaboration would prove it again were the operation written without it where the walk stands ([`proved_there`]): what a call of it asks is `Holds` of the decision the node's row states ([`Intrinsic::signature`]), read under the binders entered. None for an operation that holds no proof, for a proof that is an open slot already, and under an arm whose equations were not installed.
    fn proved_again_there(
        &mut self,
        context: &mut Context,
        intrinsic: &Intrinsic,
    ) -> Option<usize> {
        let (slot, proof) = handed(context, intrinsic)?;
        if matches!(&*proof, Subterm::Metavar(_)) {
            return None;
        }
        self.asked = true;
        if self.unrefined > 0 {
            return None;
        }
        let decision = intrinsic.signature().decision?;
        let holds = Global::Authored(context.syntax().proof.holds.authored());
        let bound = self.instantiated(&Term::apply(
            Term::instance(holds, Universes::default()),
            [decision],
        ));

        context
            .asking_comparison(|context| proved_there(context, &self.told, &bound))
            .then_some(slot)
    }

    /// The type operands of `intrinsic` elaboration infers again where the walk stands, each by its position among the operands: one the operation's own inference gives back from the operands after it ([`given_back`]), as a call's gives back a hidden argument. A program writes the operation by its call, `List/length(xs)`, and the type it was taken at is the elaborator's to fill.
    fn typed_again_there(&mut self, context: &mut Context, intrinsic: &Intrinsic) -> Vec<usize> {
        let signature = intrinsic.signature().operands;
        if !signature
            .iter()
            .any(|operand| matches!(operand, Operand::IsType))
        {
            return Vec::new();
        }
        self.asked = true;
        if self.unrefined > 0 {
            return Vec::new();
        }
        let operands = intrinsic
            .operands()
            .into_iter()
            .map(|operand| self.instantiated(operand))
            .collect::<Vec<_>>();
        let types = signature
            .iter()
            .map(|operand| match operand {
                Operand::At(type_) => Some(self.instantiated(type_)),
                Operand::IsType | Operand::Function { .. } => None,
            })
            .collect::<Vec<_>>();

        let mut inferred = BTreeSet::new();
        for (slot, operand) in signature.iter().enumerate() {
            if !matches!(operand, Operand::IsType) {
                continue;
            }
            inferred.insert(slot);
            if !given_back(context, |context| {
                read_operation(context, &operands, &types, &inferred)
            }) {
                inferred.remove(&slot);
            }
        }

        inferred.into_iter().collect()
    }

    /// A node of no rule of its own: each child term walked where it stands, under a variable of no type for every binder between the node and it, and the node rebuilt over what came back. Each child at a position `held_at` names is left as a held place instead ([`held`]): the proof an intrinsic holds, which elaboration proves again there, and a type operand it infers again. The proof of an intrinsic's bound is written as its call was handed it ([`handed`]).
    fn children(&mut self, context: &mut Context, term: &Term, held_at: &[usize]) -> Lowered {
        let handed = match &**term {
            Subterm::Intrinsic(intrinsic) => handed(context, intrinsic),
            _ => None,
        };
        let mut children = Children {
            writing: self,
            context,
            held_at,
            handed,
            met: 0,
            depth: 0,
        };

        rebuilt(term, (**term).traverse(&mut children))
    }

    /// `value` as it stands under the binders entered.
    fn instantiated<B: Bound>(&self, value: &B) -> B {
        let terms = self.entered.iter().rev().collect::<Vec<_>>();

        value.instantiate(&terms)
    }

    /// Each of `values` as it stands under the binders entered.
    fn instantiated_all(&self, values: &[Term]) -> Vec<Term> {
        values
            .iter()
            .map(|value| self.instantiated(value))
            .collect()
    }

    /// `opened`, a term as it stands under the binders entered, with each binder entered as a variable bound again: what stands where the walk is.
    fn closed_over(&self, opened: &Term) -> Term {
        let unused = Free::local(u64::MAX, None);
        let labels = self
            .entered
            .iter()
            .rev()
            .map(|entered| match &**entered {
                Subterm::Var(var) => var.as_free().unwrap_or(&unused),
                _ => &unused,
            })
            .collect::<Vec<_>>();

        opened.capture(&labels)
    }
}

/// The walk [`Writing::children`] makes of a node: each term the node holds written where it stands, counted in the order the node holds them.
struct Children<'w, 's> {
    writing: &'w mut Writing,
    context: &'w mut Context<'s>,
    held_at: &'w [usize],
    /// The proof an intrinsic's call was handed, by the place of the operand it stands for.
    handed: Option<(usize, Term)>,
    /// How many of the node's terms the walk has met.
    met: usize,
    /// How many binders stand between the node and the term the walk is at.
    depth: usize,
}

impl Visitor<Term, Lowered> for Children<'_, '_> {
    fn term(&mut self, child: &Term) -> Lowered {
        let slot = self.met;
        self.met += 1;
        if self.held_at.contains(&slot) {
            return held(self.context);
        }
        let handed = self.handed.take_if(|(at, _)| *at == slot);
        let child = handed.as_ref().map_or(child, |(_, proof)| proof);
        let before = self.writing.entered.len();
        for _ in 0..self.depth {
            let binder = self.context.fresh(None);
            self.writing.entered.push(Term::free_var(&binder));
        }
        let written = self.writing.term(self.context, child);
        self.writing.entered.truncate(before);

        written
    }

    /// A variable is a node [`Visitor::term`] answers for like any other.
    fn var(&mut self, _: &Var) -> Option<Subterm<Lowered>> {
        None
    }

    /// A spine holds terms of Core in a written term too, so its entries are no children to write.
    fn spine(&mut self, spine: &MetavarSpine) -> MetavarSpine {
        spine.clone()
    }

    /// A binder of Core's is one no lowering wrote.
    fn place(&mut self, (): ()) -> WrittenPlace {
        WrittenPlace::default()
    }

    fn enter_scope(&mut self, amount: usize) {
        self.depth += amount;
    }

    fn leave_scope(&mut self, amount: usize) {
        self.depth -= amount;
    }
}

/// `telescope`, a function's, with each binder nobody named under the name of the parameter it stands at in what the body applies: `(A) => Fwd(Bool, A)` for the function an imitation builds of a `Fwd(S: Type, A: Type)` over a binder of its own. `None` where every binder has a name, and where the body applies no declaration.
///
/// A binder that stands inside an argument, or at none, is no parameter, and is left for the printer to name.
fn named_by_its_body(context: &Context, telescope: &Telescope<Term>) -> Option<Telescope<Term>> {
    if telescope.members().all(|(_, hint)| hint.is_some()) {
        return None;
    }
    let hint = |(_, hint): (Plicity, Option<&'static str>)| hint;
    let (parameters, arguments) = match &**telescope.terminal() {
        Subterm::InductType(node) => {
            let arity = context.induct_decl(&node.name)?.arity();

            (
                arity
                    .members()
                    .chain(arity.terminal().members())
                    .map(hint)
                    .collect::<Vec<_>>(),
                node.params.iter().chain(&node.indices).collect::<Vec<_>>(),
            )
        }
        Subterm::StructType(node) => (
            context
                .struct_decl(&node.name)?
                .arity
                .members()
                .map(hint)
                .collect(),
            node.params.iter().collect(),
        ),
        Subterm::Apply(apply) => {
            let Subterm::Instance(Instance { name, .. }) = &*apply.head else {
                return None;
            };
            let Subterm::FuncType(FuncType { telescope }) = &**context.written_assumption(name)?
            else {
                return None;
            };

            (
                telescope.members().map(hint).collect(),
                apply.params().collect(),
            )
        }
        _ => return None,
    };

    // Beneath as many one-binder scopes as the telescope is long, the first binder is the farthest.
    let farthest = telescope.len() - 1;
    let labels = telescope
        .members()
        .enumerate()
        .map(|(binder, (_, hint))| {
            hint.or_else(|| {
                let stands = arguments.iter().position(|argument| {
                    matches!(&***argument, Subterm::Var(var) if var.as_bound() == Some(farthest - binder))
                })?;

                *parameters.get(stands)?
            })
            // An empty label is none ([`Telescope::relabel`]).
            .unwrap_or("")
        })
        .collect::<Vec<_>>();

    Some(telescope.clone().relabel(&labels))
}

/// `head` as a program names it: each declaration it calls referenced as elaboration references one written there, at levels of its own, and not at the instance elaboration settled for it. `None` where a name it calls declares nothing here.
fn as_named(context: &mut Context, head: &Term) -> Option<Term> {
    Some(match &**head {
        Subterm::Instance(Instance { name, .. }) => reference(context, *name, None).ok()??.0,
        Subterm::Apply(Apply { head, arguments }) => Term::from(Subterm::Apply(Apply {
            head: as_named(context, head)?,
            arguments: arguments.clone(),
        })),
        _ => head.clone(),
    })
}

/// The label the slot `index` of the tuple `head` is has in its type, `head` standing where the context stands: `None` where its type cannot be synthesized, is no tuple's, or leaves the slot unlabelled.
fn tuple_label(context: &mut Context, head: &Term, index: usize) -> Option<String> {
    let type_ = synth_neutral(context, &Binders::default(), &Opened::default(), head)
        .ok()
        .flatten()?;
    match &*reduce_with(context, &type_).ok()? {
        Subterm::TupleType(TupleType { telescope }) => telescope
            .hints()
            .get(index)
            .copied()
            .flatten()
            .map(str::to_string),
        _ => None,
    }
}

/// The parameters of the function `head` is, `head` standing where the context stands: `None` where its type cannot be synthesized or is no function's.
fn parameters_of(context: &mut Context, head: &Term) -> Option<Telescope<Term>> {
    let type_ = synth_neutral(context, &Binders::default(), &Opened::default(), head)
        .ok()
        .flatten()?;
    match Term::unwrap_or_clone(reduce_with(context, &type_).ok()?) {
        Subterm::FuncType(FuncType { telescope }) => Some(telescope),
        _ => None,
    }
}

/// `written`, the operation `intrinsic` over its operands as the walk wrote them, as a program writes it there: by its operator where that resolves to the carrier's own witness, which a report writes the operation by, and by the call of the function the operator stands for where a premise in scope answers the operator first. Under `use Add(Nat)`, `a + b` is the premise's sum and the carrier's is `Nat/add(a, b)`.
fn operation_there(
    context: &mut Context,
    term: &Term,
    intrinsic: &Intrinsic,
    written: Lowered,
) -> Lowered {
    // With no premise in scope nothing answers an operator ahead of the carrier's witness.
    if context.witness_scope().next().is_none() {
        return written;
    }
    let Node::Core(Subterm::Intrinsic(node)) = &*written else {
        return written;
    };
    let states = |proof: &Lowered| !left_to_elaboration(proof);
    let (op, operation) = match intrinsic_form(node.clone(), states) {
        IntrinsicForm::Infix(op, ..) => (op, node.clone()),
        // A successor over a symbolic tail is the sum of that tail and its floor.
        IntrinsicForm::NatAbove { tail, floor } => (
            InfixOp::Add,
            Intrinsic::NatAdd(tail, Lowered::num_lit(Numeral::Natural(floor))),
        ),
        _ => return written,
    };
    if answered_by_the_carrier(context, op, intrinsic) {
        return written;
    }
    let IntrinsicForm::Call {
        path, explicits, ..
    } = intrinsic_call(operation, states)
    else {
        return written;
    };
    let SyntaxRegistry { roots, bounded, .. } = context.syntax();
    let head = Transient::Name(path.declared(roots.sys, &bounded));
    let arguments = explicits
        .into_iter()
        .map(|term| Argument {
            term,
            plicity: Plicity::Explicit,
        })
        .collect();

    rebuilt(
        term,
        Subterm::Apply(Apply {
            head: Lowered::from(head),
            arguments,
        }),
    )
}

/// Whether resolution, asked where the walk stands for the witness `op` dispatches through at the carrier of `intrinsic`, the operation it writes, answers with a declaration's: a premise in scope, or a superclass of one, is asked first and answers with a local.
fn answered_by_the_carrier(context: &mut Context, op: InfixOp, intrinsic: &Intrinsic) -> bool {
    let signature = intrinsic.signature();
    // `%` at `Int` is a widening of the natural its node holds, so its carrier is what it produces; every other operator's is its operands'.
    let carrier = match (intrinsic, signature.produced, signature.operands.first()) {
        (Intrinsic::NatToInt(_), Produced::Fixed(carrier), _) => carrier,
        (_, _, Some(Operand::At(carrier))) => carrier.clone(),
        _ => return false,
    };
    let method = context.syntax().operator_method(op).method;
    let concept = Global::Authored(method.concept.authored());
    let Some(universe_context) = context
        .struct_decl(&concept)
        .map(|record| record.universe_context.clone())
    else {
        return false;
    };

    let found = context.asking(|context| {
        let occurrence = Occurrence {
            instantiated: concept,
            extent: None,
        };
        let Ok((_, universes)) =
            context.instantiate_universe_bound(&universe_context, &(), occurrence)
        else {
            return Ok(false);
        };
        let goal = Term::struct_type_at(concept, universes, vec![carrier]);

        Ok(matches!(
            resolve_witness(context, &goal, None, &embed(&goal))?,
            Resolution::Solved(answer) if local_root(&answer).is_none()
        ))
    });

    matches!(found, Ok(true))
}

/// The local a head is rooted at, through the fields projected out of it.
fn local_root(term: &Term) -> Option<&Free> {
    let mut head = term;
    loop {
        match &**head {
            Subterm::Var(var) => return var.as_free(),
            Subterm::Proj(projection) => head = &projection.head,
            _ => return None,
        }
    }
}

/// The proof a call of the operation `intrinsic` is handed for its bound, by the place of the operand it stands for, where the operation holds one. The node holds what the declaration that stands for the operation makes of that proof ([`known_of_holds`](curios_surface::ProofSyntax::known_of_holds)), which no program writes; an operand that is not so made is handed as it stands.
pub fn handed(context: &Context, intrinsic: &Intrinsic) -> Option<(usize, Term)> {
    let known = Global::Authored(context.syntax().proof.known_of_holds.authored());
    let held = intrinsic.bound()?;
    let proof = match &**held {
        Subterm::Apply(Apply { head, arguments }) => match (&**head, &arguments[..]) {
            (Subterm::Instance(instance), [_, proof]) if instance.name == known => &proof.term,
            _ => held,
        },
        _ => held,
    };

    Some((intrinsic.bound_slot()?, proof.clone()))
}

/// Whether elaboration fills an omitted hidden member of type `bound` where the context stands with a proof, as it fills an omitted `@` argument: `bound` is a proposition its reduct's one inhabitant proves, or the procedure that proves a bound from the facts in scope does. Any proof does where one is asked, a proposition being proof-irrelevant.
///
/// **What that procedure was told already is not asked of it again.** It tells a fact it cannot read apart a condition at a time, at every asking anew, and a report names many values whose bounds are those conditions: where `told` holds one that states `bound`, the procedure would be told it and prove `bound` by it ([`stated_by_a_condition`]).
pub fn proved_there(context: &mut Context, told: &[Term], bound: &Term) -> bool {
    if !matches!(is_prop(context, bound), Ok(true)) {
        return false;
    }
    match trivially_inhabited(context, bound) {
        Ok(Trivial::Proof(_)) => true,
        Ok(Trivial::Reduct(reduced)) => {
            matches!(stated_by_a_condition(context, told, bound), Ok(true))
                || matches!(entail(context, bound, &reduced), Ok(Entailed::Proved(_)))
        }
        Err(_) => false,
    }
}

/// Whether `dictionary` is the witness being declared, named by the local its declaration elaborates under: no goal finds it until it is declared, and what is written there finds it once it is.
fn is_underway(context: &Context, dictionary: &Term) -> bool {
    matches!(
        dictionary.head_name(),
        Some(Mention::Local(name)) if context.is_recursive_member(&name)
    )
}

/// How a member of a call stands as the call is read ([`read_members`]).
#[derive(Clone, Copy)]
enum Place {
    /// Written, and an explicit one held to the type its slot asks.
    Written,
    /// Hidden and left out, for the call to infer: a hole.
    LeftOut,
    /// A witness left out, for the call to resolve: a goal, posed as a call poses the slot.
    Posed,
    /// As the term holds it: a proof the call proves again, any proof being as good, a slot open already, or the witness being declared ([`is_underway`]).
    Standing,
}

/// A member of a call left out of it as it is read: the hole in its place, the type its slot asks, and the member the term holds there.
struct LeftOut {
    hole: Term,
    type_: Term,
    member: Term,
}

/// Whether the call `read` reads, where the context stands, gives back every member it leaves out: read as any term is, its parts held to what their slots ask and the choices left taken once all are ([`Context::awaiting`]), each hole comes to the member it stands for. A call that is refused, or in which something still waits, gives back none.
fn given_back(
    context: &mut Context,
    read: impl FnOnce(&mut Context) -> Result<Vec<LeftOut>, Error>,
) -> bool {
    let answered = context.asking(|context| {
        for LeftOut {
            hole,
            type_,
            member,
        } in context.awaiting(read)?
        {
            let solved = zonk_solved_term_metas(context, &hole);
            if context.any_unsolved([&solved]) {
                return Ok(false);
            }
            let compared = convert_outcome(context, &type_, &solved, &member).map_err(|error| {
                Error::from_reduce(error, |refusal| {
                    Error::convert_exhausted(solved.clone(), member.clone(), refusal)
                })
            })?;
            if !matches!(compared, Outcome::Converts) {
                return Ok(false);
            }
        }

        Ok(true)
    });

    matches!(answered, Ok(true))
}

/// Read a call of `callee` over `members` against `telescope`, each member opened as `opened` holds it and standing as `places` says: a written explicit one held to the type its slot asks ([`hold`]), and one left out inferred or resolved with the rest.
///
/// **A member the call's result names is given back only where the parts leave it one answer.** The type a paste is checked at is not read here, and may be written otherwise than the result is: `Holds(a + 1 <= c + 1)` is what `trans(@a, @b, @c, p, q)` answers, and offers `a + 1` where `p` offers `a`. What the parts leave several answers for, the operands of `<=` among them, is a choice, and two choices apart refuse the paste. A witness is no choice of the parts: the type names the one the term holds, or resolution finds it.
fn read_members<B: Bound>(
    context: &mut Context,
    callee: &CalleeId,
    telescope: &Telescope<B>,
    members: &[(Plicity, &Term)],
    opened: &[Term],
    places: &[Place],
) -> Result<Vec<LeftOut>, Error> {
    let mut positions = SlotPositions::default();
    let mut inferred = Vec::new();
    let mut resolved = Vec::new();
    let mut cursor = telescope.cursor();
    for (((plicity, _), member), place) in members.iter().zip(opened).zip(places) {
        let Some(Entry { domain, .. }) = cursor.entry() else {
            break;
        };
        let position = positions.next(*plicity);
        let left_out = |hole: &Term| LeftOut {
            hole: hole.clone(),
            type_: domain.clone(),
            member: member.clone(),
        };
        let argument = match place {
            Place::Standing => member.clone(),
            Place::Written => {
                if *plicity == Plicity::Explicit {
                    hold(context, member, &domain)?;
                }
                member.clone()
            }
            Place::LeftOut => {
                let hole = context.fresh_hole_metavar(domain.clone(), None);
                inferred.push(left_out(&hole));
                hole
            }
            Place::Posed => {
                let at = held(context);
                let named = cursor.binder_used();
                let goal =
                    insert_witness_argument(context, &domain, callee, &at, position, named, None)?;
                resolved.push(left_out(&goal));
                goal
            }
        };
        cursor.advance(argument);
    }
    let mut named = BTreeSet::new();
    cursor
        .body()
        .ok_or(Error::CannotInfer)?
        .any_term(&mut |term| {
            named.extend(term.metavars());
            false
        });
    let is_open_in_the_result = |LeftOut { hole, .. }: &LeftOut| {
        !named.is_disjoint(&hole.metavars()) && context.any_unsolved([hole])
    };
    if inferred.iter().any(is_open_in_the_result) {
        return Err(Error::CannotInfer);
    }
    inferred.append(&mut resolved);

    Ok(inferred)
}

/// Read an operation over `operands`, the type operands at `left_out` left out of it, each operand after one held to its type in `types` with a hole put where the one left out stands. An operand no sort is read of, one naming a local this writer opened, is none elaboration infers.
fn read_operation(
    context: &mut Context,
    operands: &[Term],
    types: &[Option<Term>],
    left_out: &BTreeSet<usize>,
) -> Result<Vec<LeftOut>, Error> {
    let mut holes = Vec::<LeftOut>::new();
    for (slot, (operand, type_)) in operands.iter().zip(types).enumerate() {
        if left_out.contains(&slot) {
            let sort = sort_of(context, operand)
                .map_err(|error| {
                    Error::from_reduce(error, |refusal| {
                        Error::reduce_exhausted(operand.clone(), refusal)
                    })
                })?
                .ok_or(Error::CannotInfer)?
                .term();
            holes.push(LeftOut {
                hole: context.fresh_hole_metavar(sort.clone(), None),
                type_: sort,
                member: operand.clone(),
            });
        } else if let Some(type_) = type_ {
            let asked = holes
                .iter()
                .fold(type_.clone(), |type_, LeftOut { hole, member, .. }| {
                    replaced(&type_, member, hole)
                });
            hold(context, operand, &asked)?;
        }
    }

    Ok(holes)
}

/// Hold `member`, read as a paste of it is read, to the type `domain` its slot asks ([`expect`]): by the type synthesis gives it; a lambda applied where it stands, by what it comes to, its binders stating what it takes; or a list literal, by its pieces, each element held to the element type `domain` asks and each spread to `domain`, as elaboration checks one. Any other member says nothing, a literal among them: a paste leaves it to the type expected of it. What waits is anchored at a held place, a member standing in no text.
fn hold(context: &mut Context, member: &Term, domain: &Term) -> Result<(), Error> {
    let synthesized = synth_neutral(context, &Binders::default(), &Opened::default(), member)
        .map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::convert_exhausted(member.clone(), domain.clone(), refusal)
            })
        })?;
    if let Some(type_) = synthesized {
        let place = held(context);
        return expect(context, &place, &type_, domain);
    }
    if let Subterm::Apply(Apply { head, arguments }) = &**member
        && let Subterm::Func(Func { telescope }) = &**head
        && telescope.len() == arguments.len()
    {
        let taken = arguments
            .iter()
            .map(|argument| &argument.term)
            .collect::<Vec<_>>();
        let body = telescope.open(&taken);

        return recurse(|| hold(context, &body, domain));
    }
    match &**member {
        Subterm::Intrinsic(Intrinsic::ListConcat { operands, .. }) => operands
            .iter()
            .try_for_each(|operand| hold(context, operand, domain)),
        Subterm::Intrinsic(Intrinsic::List { items, .. }) => {
            let reduced = reduce_with(context, domain)?;
            let Subterm::Intrinsic(Intrinsic::ListType(element)) = &*reduced else {
                return Ok(());
            };
            items
                .iter()
                .try_for_each(|item| hold(context, item, element))
        }
        _ => Ok(()),
    }
}

/// `term` with every occurrence of `operand` in it standing as `hole`.
fn replaced(term: &Term, operand: &Term, hole: &Term) -> Term {
    let (operand, hole) = (operand.clone(), hole.clone());
    let mut visit = Visit::rewriting_shared(Box::new(move |_, term: &Term| {
        (*term == operand).then(|| hole.clone())
    }));

    term.traverse(&mut visit)
}

/// A place held for elaboration to fill, as `@_` holds one: the hole it lowers to.
fn held(context: &mut Context) -> Lowered {
    Lowered::hole(context.mint_metavar())
}

/// `members` beside the marks their slots take ([`mark`]).
fn with_marks<'m>(members: &'m [Term], marks: &[Plicity]) -> Vec<(Plicity, &'m Term)> {
    members
        .iter()
        .enumerate()
        .map(|(slot, member)| (mark(marks, slot), member))
        .collect()
}

/// The mark a declaration states for its member at `slot`: it states one for each, so a member past its marks is a stop.
fn mark(marks: &[Plicity], slot: usize) -> Plicity {
    *marks
        .get(slot)
        .expect("a declaration marks each of its members")
}

/// Install the equation an arm stands under, `head` being `value` there, as elaboration installs it: whether it was installed.
fn enter_case(context: &mut Context, head: &Term, value: &Term) -> bool {
    enter_value_case(context, head, value).is_ok()
}

/// Enter the arm of `tag` of a match on `head` as elaboration typed it ([`enter_induct_case`]), the family read off the scrutinee's type: whether it was entered, which it is not where that type is no inductive the walk can read.
fn enter_case_of(
    context: &mut Context,
    head: &Term,
    tag: &Atom,
    labels: &[Free],
    assumed: ScrutineeCase,
) -> bool {
    let Some(type_) = synth_neutral(context, &Binders::default(), &Opened::default(), head)
        .ok()
        .flatten()
    else {
        return false;
    };
    let entered = reduce_with(context, &type_).and_then(|reduced| {
        stand_beneath_steps(context, head, &reduced)?;

        // As the match is typed, beneath what is written ahead of it.
        reduce_with(context, &type_)
    });
    let Ok(reduced) = entered else {
        return false;
    };
    let Subterm::InductType(InductType {
        name,
        universes,
        params,
        indices,
    }) = &*reduced
    else {
        return false;
    };
    let Some(Ok(Some(constructor))) =
        context.induct_facet(name, universes, |at| at.constructor(tag).transpose())
    else {
        return false;
    };
    let telescope = constructor.open(params);
    let family = InductCase {
        name,
        universes,
        params,
        actual_indices: indices,
        kept: None,
    };

    let value = Term::variant_at(
        *name,
        universes.clone(),
        params.clone(),
        tag.clone(),
        labels.iter().map(Term::free_var).collect::<Vec<_>>(),
    );

    enter_induct_case(context, head, family, &value, labels, telescope, assumed).is_ok()
}

/// The type of a dictionary: a literal's structure at its parameters, and a neutral's as synthesized. `None` for any other term.
fn dictionary_type(context: &mut Context, dictionary: &Term) -> Option<Term> {
    match &**dictionary {
        Subterm::Struct(Struct {
            name,
            universes,
            params,
            ..
        }) => Some(Term::from(Subterm::StructType(StructType {
            name: *name,
            universes: universes.clone(),
            params: params.clone(),
        }))),
        _ => synth_neutral(context, &Binders::default(), &Opened::default(), dictionary)
            .ok()
            .flatten(),
    }
}

/// Whether `method`'s own arguments stand in the one group of its call that takes its concept's parameters, which is where its type is a function, one that takes nothing among them: its form then applies the projection, and is the projection itself otherwise ([`method_spelling`]).
fn takes_its_own(context: &Context, method: &Method) -> bool {
    let form = context
        .struct_decl(&method.concept)
        .and_then(|record| method_spelling(method.concept, record, &method.field));

    form.is_some_and(|(_, form)| {
        matches!(&*form, Subterm::Func(Func { telescope }) if matches!(&**telescope.terminal(), Subterm::Apply(_)))
    })
}

/// The method `term`, a function, is the form of, where it is one's: what a method named by its path elaborates to ([`method_spelling`]), at the levels its own witness is taken at.
fn method_given(context: &Context, term: &Term) -> Option<Method> {
    let Subterm::Func(Func { telescope }) = &**term else {
        return None;
    };
    let projection = match &**telescope.terminal() {
        Subterm::Apply(apply) => &apply.head,
        _ => telescope.terminal(),
    };
    let Subterm::Proj(Proj {
        field: Field::Struct(concept, index),
        ..
    }) = &**projection
    else {
        return None;
    };
    context.concept(concept)?;
    let record = context.struct_decl(concept)?;
    let Subterm::StructType(StructType {
        name, universes, ..
    }) = &**telescope.entry_type(record.param_count())?
    else {
        return None;
    };
    if name != concept {
        return None;
    }
    let field = method_labels(record).get(*index)?.to_string();
    let (_, form) = method_spelling(*concept, record, &field)?;
    let form = record.universe_context.read_at(&form, universes).ok()?;

    (form == *term).then_some(Method {
        concept: *concept,
        field,
    })
}

/// Who a call headed by `head` is a call of, as an open slot's provenance names it.
fn callee_of(head: &Term) -> CalleeId {
    match head.head_name() {
        Some(name) => CalleeId::Function(name),
        None => CalleeId::Anonymous,
    }
}

/// `head` applied to `arguments`.
fn applied(head: Lowered, arguments: Vec<Argument<Lowered>>) -> Lowered {
    Lowered::from(Subterm::Apply(Apply { head, arguments }))
}

/// `node` at the place `term` stood.
fn rebuilt(term: &Term, node: impl Into<Lowered>) -> Lowered {
    match term.extent() {
        Some(extent) => Lowered::placed(extent, node),
        None => node.into(),
    }
}
