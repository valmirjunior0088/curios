#[cfg(test)]
mod tests;

use {
    super::{
        BirthTelescope, Conclusion, Context, Error, GoalReport, ReaderScope, Suggestions, callee,
        goal_shown, reached_by_name, read_through_unnamed, reduces_to_false, settle_qualities,
        states_a_told_fact, suggest_candidates, written,
    },
    crate::Reported,
    curios_common::recurse,
    curios_core::{
        Apply, Argument, Bound, Build, Carrier, Cases, ConceptDecl, Definition, Definitions,
        Entrypoint, Foreign, Free, Func, FuncType, Global, GroundSort, InductDecl, InductType,
        Instance, Intrinsic, Item, Let, LetBinding, Match, Metavar, MetavarId, MetavarOrigin,
        MetavarSpine, NodeMemo, Nominal, Nominals, Proj, Sort, Struct, StructDecl, StructType,
        Subterm, Telescope, Term, Tuple, TupleType, Universes, Variant, Visit,
    },
    curios_surface::{Lowered, Node},
    std::{
        cell::{Cell, RefCell},
        collections::{BTreeMap, BTreeSet, HashSet},
        mem,
        rc::Rc,
    },
};

/// Substitute every solved metavariable in `term` by its (recursively zonked) solution, yielding a meta-free term. An unsolved metavariable is a residual hole the elaborator never pinned down — reported as `Error::CannotInfer` at its occurrence extent. The result flows downstream to `erase`, which is then guaranteed never to meet a `Subterm::Metavar`.
///
/// Substitution replaces a metavariable node by its solution. A solution is spelled with the birth telescope's names and is *not* in general a closed term; the occurrence's spine (its delayed substitution) records what each birth binder corresponds to at the splice site, so `zonk_term` resolves by rewriting the solution through it. Every solved occurrence carries its spine — `elaborate_apply` opens telescopes with rebuilt arguments, so no bare copy of a birthed hole survives to be spliced.
pub fn zonk(context: &Context, term: &Term) -> Result<Term, Error> {
    Zonk::new(context).zonk_term(term)
}

/// `sort` at what its level is settled to.
pub fn zonk_sort(context: &Context, sort: &GroundSort) -> Result<GroundSort, Error> {
    let level = context
        .universes()
        .zonk(sort.level())
        .map_err(Error::from)?;

    Ok(sort.at_level(level))
}

/// One strict zonk: the context it reads, and every node it has zonked.
///
/// **A node is zonked once per pass.** What a node zonks to is a function of the node and of the context's solutions and universe solver, which the pass holds immutably, so a second occurrence of a node may take the first one's answer. A solution is spliced at every occurrence of its metavariable, and a solution stored as a reduct is a graph whose tree can be exponential in its depth: remembered by node, each is zonked in its own size and once per module rather than once per occurrence. The memo is a [`NodeMemo`], whose extent rule hands each occurrence its own extent; a refusal is not remembered, and propagates.
///
/// It derefs to the [`Context`], so the walk below reads the context through it, and hands it to anything that takes one.
struct Zonk<'a> {
    context: &'a Context<'a>,
    zonked: RefCell<NodeMemo>,
    /// Whether a hole met unsolved is one its item closes on, judged as it is reported ([`Context::judge_unsolved`]): in a declaration's close ([`zonk_published`]), and there outside the terms a report displays.
    closing: Cell<bool>,
}

impl<'a> Zonk<'a> {
    fn new(context: &'a Context<'a>) -> Self {
        Self {
            context,
            zonked: RefCell::new(NodeMemo::default()),
            closing: Cell::new(false),
        }
    }

    /// `term` zonked to be displayed in a report, its raw spelling kept where a hole survives in it: a hole it meets is no refusal of its own, the report being the hole's it is displayed for, so none is judged.
    fn displayed(&self, term: &Term) -> Term {
        let closing = self.closing.replace(false);
        let displayed = self.zonk_term(term).unwrap_or_else(|_| term.clone());
        self.closing.set(closing);
        displayed
    }

    /// Judge hole `id`, born of `origin`, met unsolved, where this zonk is its item's close, which reports it.
    fn unsolved(&self, id: MetavarId, origin: &MetavarOrigin) {
        if self.closing.get() {
            self.judge_unsolved(id, origin);
        }
    }

    fn zonk_induct_decl(&self, induct_decl: &InductDecl) -> Result<InductDecl, Error> {
        let arity = self.zonk_arity_within(induct_decl.arity())?;
        let result_sort = zonk_sort(self, induct_decl.result_sort())?;

        induct_decl
            .clone()
            .with_arity(arity)
            .with_result_sort(result_sort)
            .try_with_cases(|case| {
                case.try_rewritten(|payload| {
                    payload.try_map_body(|payload| self.zonk_signature(payload))
                })
            })
    }

    fn zonk_struct_decl(&self, struct_decl: &StructDecl) -> Result<StructDecl, Error> {
        Ok(StructDecl {
            universe_context: struct_decl.universe_context.clone(),
            arity: self.zonk_arity_within(&struct_decl.arity)?,
            result_sort: zonk_sort(self, &struct_decl.result_sort)?,
            rep_public: struct_decl.rep_public,
            polarities: struct_decl.polarities.clone(),
            variances: struct_decl.variances.clone(),
        })
    }

    fn zonk_item(&self, item: &Item) -> Result<Item, Error> {
        match item {
            Item::Let(def) => Ok(Item::Let(Box::new(self.zonk_definition(def)?))),
            Item::Foreign(foreign) => {
                let type_ = self.zonk_term(&foreign.type_())?;

                Ok(Item::Foreign(Box::new(Foreign::of_type(
                    foreign.name,
                    foreign.universe_context.clone(),
                    &type_,
                ))))
            }
            // Inside the group's scopes: a group closes over finished terms, whatever was solved in it materialized before it closed (`elaborate_module_rec`), so zonking it reports what was left unsolved and spells its levels, and places nothing under its binder.
            Item::Rec(rec) => {
                let mut refusal = None;
                let group = rec.group().map_members(|term| {
                    // The first refusal is the group's report: no member is zonked past it, so each hole judged is one reported.
                    if refusal.is_some() {
                        return term.clone();
                    }
                    self.zonk_term(term).unwrap_or_else(|error| {
                        refusal = Some(error);
                        term.clone()
                    })
                });
                match refusal {
                    Some(error) => Err(error),
                    None => Ok(Item::Rec(rec.with_group(group))),
                }
            }
            Item::Nominal(nominals) => {
                let entries = nominals
                    .entries()
                    .iter()
                    .map(|(name, entry)| {
                        let entry = match &**entry {
                            Nominal::Inductive(declaration) => {
                                Nominal::Inductive(self.zonk_induct_decl(declaration)?)
                            }
                            Nominal::Struct(record) => {
                                Nominal::Struct(self.zonk_struct_decl(record)?)
                            }
                            // A concept holds no term: its parameters and its fields are its record's.
                            Nominal::Concept { concept, record } => Nominal::Concept {
                                concept: concept.clone(),
                                record: self.zonk_struct_decl(record)?,
                            },
                        };
                        Ok((*name, entry))
                    })
                    .collect::<Result<Vec<_>, Error>>()?;

                Ok(Item::Nominal(Nominals::new(entries)))
            }
        }
    }

    fn zonk_definition(&self, def: &Definition) -> Result<Definition, Error> {
        let type_ = self.zonk_term(&def.type_)?;
        let body = self.zonk_term(&def.body)?;
        Ok(Definition {
            name: def.name,
            kind: def.kind.clone(),
            universe_context: def.universe_context.clone(),
            proof: def.proof,
            value_sort: def.value_sort.clone(),
            type_,
            body,
        })
    }

    /// The report a written goal `?` errors out with: the local scope frozen at its birth, the goal's type, and the solution elaboration committed (if any) — each zonked for *display*, keeping the raw spelling where unsolved holes survive (the same tolerance the no-witness report uses).
    fn goal_report(&self, id: MetavarId) -> Error {
        let display = |term: &Term| settle_qualities(self, &self.displayed(term));
        match self.metavar_entry(id) {
            Some(entry) => Error::goal(
                entry
                    .telescope()
                    .iter()
                    .map(|(name, type_)| (Term::free_var(name), display(type_)))
                    .collect(),
                display(entry.result()),
                self.metavar_solution(id).map(display),
            )
            .in_scope(ReaderScope::held(
                entry.frames().witnesses().map(|(name, _)| *name).collect(),
                self.members_named(),
                entry.frames().clone(),
            )),
            // A goal elaboration never reached was never birthed, so there is no scope or type to report — unreachable in practice, since every kept item elaborates.
            None => Error::CannotInfer,
        }
    }

    fn zonk_term(&self, term: &Term) -> Result<Term, Error> {
        // A subtree with neither term nor universe metavariables is already fully zonked — `zonk_level`'s fast path, read before the memo so that the memo holds only what took work.
        if !term.has_metavar() && !term.has_universe_meta() {
            return Ok(term.clone());
        }
        if let Some(zonked) = self.zonked.borrow().get(term) {
            return Ok(zonked);
        }

        // The level itself, charged when it is a new peak, exactly as `reduce` charges its own bracket — see [`Context::enter_level`] and [`Cost::FRAME`], whose documentation states why the row exists: `recurse` grows the native stack rather than aborting, and nothing else bounds total depth.
        //
        // Substitution is a route into unbounded computation like any other. A metavariable whose solution reaches the metavariable again sends this walk down forever, and every level it takes is memory `recurse` asks the allocator for; uncharged, the compilation would die by exhausting the machine instead of refusing the program. Charged, the declaration's own budget decides, and the answer is a fact about the program rather than about how much memory the host had.
        self.enter_level().map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(term.clone(), refusal)
            })
        })?;
        // A level under a binder is read where it stands, its binder's occurrence a loose index, and a refusal there reports that term, which the printer has no name for. So each level on the way out names itself in the report instead, until one holds no loose index: the nearest term a reader can be shown.
        let zonked = self.zonk_level(term).map_err(|error| match error {
            Error::ReduceExhausted {
                term: reported,
                refusal,
            } if !reported.held().closed() => Error::reduce_exhausted(term.clone(), refusal),
            error => error,
        });
        self.leave_level();

        if let Ok(zonked) = &zonked {
            self.zonked.borrow_mut().put(term, zonked.clone());
        }
        zonked
    }

    /// The one choke point of the zonk walk's mutual recursion, guarded so a deeply nested term — a long sequencing chain's elaborated tail — buys depth with stack instead of overflowing the default test thread.
    fn zonk_level(&self, term: &Term) -> Result<Term, Error> {
        recurse(|| {
            // Fast path: a subtree with neither term nor universe metavariables is already fully zonked. A solved term metavariable's solution can be term-meta-free while still carrying levels that declaration finalization solved, so universe metas must keep descending.
            //
            // Both halves read cached per-node bits. Testing the metavariable *set* for emptiness instead answers the same question — the set is empty exactly when the bit is false — but re-walks the whole subtree at every level on the way down, which is quadratic on a deep spine.
            if !term.has_metavar() && !term.has_universe_meta() {
                return Ok(term.clone());
            }

            self.zonk_subterm(term)
        })
    }

    /// A metavariable node *is* the substitution site: replace it by its solution, recursively zonked (the solution may itself mention solved metavariables).
    fn zonk_metavar(
        &self,
        term: &Term,
        Metavar { id, spine, origin }: &Metavar,
    ) -> Result<Term, Error> {
        // A filled recursive slot is spelled by its member's name, for the reason the tolerant walk above gives: the body reaches this very occurrence again, and the name is what the group's binder captures.
        if let Some(name) = self.rec_slot_name(*id) {
            let member = Term::free_var(name);
            return Ok(match term.extent() {
                Some(extent) => member.with_extent(extent),
                None => member,
            });
        }

        // An unsolved metavariable the *elaborator* minted (an omitted implicit or witness argument) is reported by the slot it filled — its binder, or its role to the callee — the provenance riding on the node itself, not as a bare hole: the user never wrote this metavariable, so a generic "cannot infer" would point at nothing they can see.
        let error = match (origin, self.metavar_solution(*id)) {
            // A written goal `?` never splices — the whole point of writing it was the report. Solved or not, error with what elaboration determined: the frozen scope, the goal's type, and the solution when one landed, at the place its birth recorded rather than this occurrence's, which a substitution may have placed.
            (MetavarOrigin::Goal, _) => {
                self.unsolved(*id, origin);
                return Err(self.goal_report(*id).at_opt(self.goal_extent(*id).copied()));
            }
            (_, Some(solution)) => return self.spliced(term, *id, spine, solution),
            (MetavarOrigin::Implicit(origin), None) => {
                // The birth record's `result` is the binder's instantiated type — the bound nothing discharged, or the type nothing determined, which the record decided at the mint since this walk cannot ask; display it through whatever solutions landed, keeping the raw spelling if holes survive, exactly as the witness branch below does with its goal.
                let entry = self
                    .metavar_entry(*id)
                    .expect("a hole the elaborator minted has its birth record");
                let bound = self.displayed(entry.result());
                // Spelled for the scope the hole was born in, as a goal report's terms are, so a concept method projected off a witness reads as the method's call rather than as the witness's minted name. A member at a proposition is the bound procedure's to fill and any other unification's, and each is refused under the procedure that left it open.
                let callee = callee(self, &origin.callee);
                let binder = origin.parameter.map(|name| name.as_str().to_string());
                // Minted in an arm no value reaches — one its scrutinee's indices rule out, or one a guard says is never taken, which was asked where the bound was given up — the hole is one no value reaches, which the report says beside it: the arm closed before this walk.
                let dead = entry.frames().dead_arm().or(entry.dead_arm());
                // The guards there may contradict each other, and a proof written from them then fails its check for that and by no fault of the compiler's, which is all its refusal would say.
                let refusal = entry.refusal().filter(|refusal| {
                    dead.is_none() || !matches!(refusal.conclusion(), Conclusion::Rejected(_))
                });
                let unsolved = match entry.proposition() {
                    true => Error::undischarged_bound(
                        callee,
                        binder,
                        bound,
                        entry.reduct().cloned(),
                        entry
                            .reduct()
                            .is_some_and(|reduct| reduces_to_false(self.context, reduct)),
                        refusal.cloned(),
                    ),
                    false => Error::uninferred_implicit(callee, binder, bound),
                };
                let unsolved = match dead {
                    Some(dead) => unsolved.in_dead_arm(dead),
                    None => unsolved,
                };
                unsolved.in_scope(ReaderScope::held(
                    entry.frames().witnesses().map(|(name, _)| *name).collect(),
                    self.members_named(),
                    entry.frames().clone(),
                ))
            }
            (MetavarOrigin::Witness(origin), None) => {
                // The birth record's `result` is the goal type; display it through whatever solutions landed, keeping the raw spelling if holes survive.
                let goal = self
                    .metavar_entry(*id)
                    .expect("a witness the elaborator minted has its birth record")
                    .result();
                let goal = self.displayed(goal);
                // No embedding or shape diagnosis on this path: both read the witness table through a mutable context to reduce, zonk holds it immutably, and a goal that survives to the splice report has already been reported richer by the resolution drains.
                Error::no_witness(
                    goal,
                    None,
                    callee(self, &origin.func),
                    origin.role.clone(),
                    None,
                    None,
                    None,
                )
            }
            // The proof of `False` a leaf no arm reaches waited behind, which no search gave: the case's own refusal, over the facts as its last search read them, spelled for the scope they were read in.
            (MetavarOrigin::Hole, None) => match self
                .metavar_entry(*id)
                .and_then(|entry| Some((entry, entry.unreached()?)))
            {
                Some((entry, unreached)) => unreached
                    .refused(
                        entry
                            .refusal()
                            .cloned()
                            .expect("a leaf no arm reaches has its search's refusal"),
                    )
                    .in_scope(ReaderScope::held(
                        entry.frames().witnesses().map(|(name, _)| *name).collect(),
                        self.members_named(),
                        entry.frames().clone(),
                    )),
                None => Error::CannotInfer,
            },
            (MetavarOrigin::Domain(binder), None) => Error::domain_never_determined(binder.clone()),
        };
        self.unsolved(*id, origin);
        // At the term the hole was minted for, where its birth was handed one: the occurrence met here may be one a substitution rebuilt, which carries no place.
        let written = self.metavar_entry(*id).and_then(|entry| entry.written());
        Err(match written.or(term.extent()) {
            Some(extent) => error.at(extent),
            None => error,
        })
    }

    /// The occurrence `term` of the metavariable `id`, solved as `solution`, under the spine it was met with.
    fn spliced(
        &self,
        term: &Term,
        id: MetavarId,
        spine: &MetavarSpine,
        solution: &Term,
    ) -> Result<Term, Error> {
        // Resolve the solution in its own (named) frame first: nested solved metavariables are substituted before the spine splice below.
        let resolved = self.zonk_term(solution)?;

        // A solution that names no binder reads nothing of the spine, so the occurrence is the solution: the spine, one entry for each binder the metavariable was born under, is left unwalked.
        if !resolved.has_local_free() && resolved.reach() == 0 {
            return Ok(match term.extent() {
                Some(extent) => resolved.with_extent(extent),
                None => resolved,
            });
        }

        // A contextual occurrence: the spine records, in this site's own (already de-Bruijn-correct) form, what each birth binder corresponds to here. Zonk the spine entries (they may embed solved metavariables), then splice the solution through them — birth names captured, spine terms released.
        let entry = self
            .metavar_entry(id)
            .expect("a solved metavariable has a birth entry");
        assert_eq!(
            spine.len(),
            entry.telescope().len(),
            "a solved metavariable's occurrence carries its full spine"
        );
        // An identity spine reads every binder as itself, and the solution is the occurrence's as it stands.
        let zonked = match spine.is_identity() {
            true => resolved,
            false => {
                let binders = entry
                    .telescope()
                    .iter()
                    .map(|(name, _)| name)
                    .collect::<Vec<_>>();
                let spine = self.zonk_terms(&spine.iter().cloned().collect::<Vec<_>>())?;
                let refs = spine.iter().collect::<Vec<_>>();
                resolved.capture(&binders).instantiate(&refs)
            }
        };

        // Carry the hole's extent only if the solution carries none of its own.
        Ok(match term.extent() {
            Some(extent) => zonked.with_extent(extent),
            None => zonked,
        })
    }

    fn zonk_terms(&self, terms: &[Term]) -> Result<Vec<Term>, Error> {
        terms.iter().map(|t| self.zonk_term(t)).collect()
    }

    /// An occurrence's instance with each level zonked and each quality read through what solved it.
    fn zonk_universes(&self, universes: &Universes) -> Result<Universes, Error> {
        Ok(Universes {
            levels: universes
                .levels
                .iter()
                .map(|level| self.universes().zonk(level).map_err(Error::from))
                .collect::<Result<_, _>>()?,
            qualities: universes
                .qualities
                .iter()
                .map(|quality| self.universes().quality(*quality))
                .collect(),
        })
    }

    /// `term` zonked node by node, at the extent it stands at; a metavariable's occurrence is answered by [`Self::zonk_metavar`].
    fn zonk_subterm(&self, term: &Term) -> Result<Term, Error> {
        let inner = match &**term {
            Subterm::Sort(Sort { quality, level }) => Subterm::Sort(Sort {
                quality: self.universes().quality(*quality),
                level: self.universes().zonk(level).map_err(Error::from)?,
            }),
            Subterm::Var(var) => Subterm::Var(var.clone()),
            Subterm::Instance(instance) => Subterm::Instance(Instance {
                // A name holds nothing to zonk.
                name: instance.name,
                universes: self.zonk_universes(&instance.universes)?,
            }),

            Subterm::Intrinsic(intrinsic) => Subterm::Intrinsic(self.zonk_intrinsic(intrinsic)?),

            Subterm::Func(func) => Subterm::Func(Func {
                telescope: self.zonk_telescope(&func.telescope)?,
            }),

            Subterm::FuncType(func_type) => Subterm::FuncType(FuncType {
                telescope: self.zonk_telescope(&func_type.telescope)?,
            }),

            Subterm::Apply(Apply { head, arguments }) => Subterm::Apply(Apply {
                head: self.zonk_term(head)?,
                arguments: arguments
                    .iter()
                    .map(|argument| {
                        Ok(Argument {
                            term: self.zonk_term(&argument.term)?,
                            plicity: argument.plicity,
                        })
                    })
                    .collect::<Result<_, Error>>()?,
            }),

            Subterm::TupleType(TupleType { telescope }) => Subterm::TupleType(TupleType {
                telescope: self.zonk_field_telescope(telescope)?,
            }),

            Subterm::Tuple(Tuple { fields }) => Subterm::Tuple(Tuple {
                fields: self.zonk_terms(fields)?,
            }),

            Subterm::Proj(Proj { head, field }) => Subterm::Proj(Proj {
                head: self.zonk_term(head)?,
                field: field.clone(),
            }),

            Subterm::InductType(InductType {
                name,
                universes,
                params,
                indices,
            }) => Subterm::InductType(InductType {
                name: *name,
                universes: self.zonk_universes(universes)?,
                params: self.zonk_terms(params)?,
                indices: self.zonk_terms(indices)?,
            }),

            Subterm::Variant(Variant {
                name,
                universes,
                params,
                tag,
                payload,
            }) => Subterm::Variant(Variant {
                name: *name,
                universes: self.zonk_universes(universes)?,
                params: self.zonk_terms(params)?,
                tag: tag.clone(),
                payload: self.zonk_terms(payload)?,
            }),

            Subterm::StructType(StructType {
                name,
                universes,
                params,
            }) => Subterm::StructType(StructType {
                name: *name,
                universes: self.zonk_universes(universes)?,
                params: self.zonk_terms(params)?,
            }),

            Subterm::Struct(Struct {
                name,
                universes,
                params,
                fields,
            }) => Subterm::Struct(Struct {
                name: *name,
                universes: self.zonk_universes(universes)?,
                params: self.zonk_terms(params)?,
                fields: self.zonk_terms(fields)?,
            }),

            Subterm::Match(Match { head, goal, cases }) => Subterm::Match(Match {
                head: self.zonk_term(head)?,
                goal: self.zonk_term(goal)?,
                cases: match cases {
                    Cases::Bool {
                        false_case,
                        true_case,
                    } => Cases::Bool {
                        false_case: self.zonk_term(false_case)?,
                        true_case: self.zonk_term(true_case)?,
                    },
                    Cases::FreeMonoid { carrier } => Cases::FreeMonoid {
                        carrier: match carrier {
                            Carrier::Nat {
                                empty_case,
                                cons_case,
                            } => Carrier::Nat {
                                empty_case: self.zonk_term(empty_case)?,
                                cons_case: cons_case.try_map_body(|b| self.zonk_term(b))?,
                            },
                            Carrier::Bytes {
                                empty_case,
                                cons_case,
                            } => Carrier::Bytes {
                                empty_case: self.zonk_term(empty_case)?,
                                cons_case: cons_case.try_map_body(|b| self.zonk_term(b))?,
                            },
                            Carrier::List {
                                elem,
                                empty_case,
                                cons_case,
                            } => Carrier::List {
                                elem: self.zonk_term(elem)?,
                                empty_case: self.zonk_term(empty_case)?,
                                cons_case: cons_case.try_map_body(|b| self.zonk_term(b))?,
                            },
                        },
                    },
                    Cases::Switch { keys, default } => Cases::Switch {
                        keys: keys.try_map(|body| self.zonk_term(body))?,
                        default: self.zonk_term(default)?,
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
                            .map(|(atom, arm)| {
                                Ok((
                                    atom.clone(),
                                    arm.with_body(arm.body().try_map_body(|b| self.zonk_term(b))?),
                                ))
                            })
                            .collect::<Result<_, Error>>()?,
                        default: default.as_ref().map(|d| self.zonk_term(d)).transpose()?,
                        stated: stated.as_ref().map(|s| self.zonk_term(s)).transpose()?,
                    },
                },
            }),

            Subterm::Let(block) => Subterm::Let(Let::new(
                block
                    .bindings()
                    .iter()
                    .map(|binding| {
                        Ok(LetBinding::new(
                            self.zonk_term(binding.type_())?,
                            self.zonk_term(binding.value())?,
                        ))
                    })
                    .collect::<Result<_, Error>>()?,
                block.tail().try_map_body(|b| self.zonk_term(b))?,
            )),

            Subterm::Metavar(metavar) => return self.zonk_metavar(term, metavar),
        };

        Ok(match term.extent() {
            Some(extent) => Term::placed(extent, inner),
            None => Term::from(inner),
        })
    }

    /// Zonk an intrinsic's term operands: collect them through the masking [`Visit`], substitute fallibly, and rebuild the node through the rewriting one. Both passes are [`Intrinsic::traverse`], the single definition of an intrinsic's operands — so the collection and the rebuild agree positionally by construction, and a new operation (or a new operand on an existing one) is covered the moment it is representable, with no per-operation arm to forget. Non-term payload (a literal, `Nat`'s spine floor) is preserved by the traversal's shape rebuild.
    fn zonk_intrinsic(&self, intrinsic: &Intrinsic) -> Result<Intrinsic, Error> {
        let mut masking = Visit::masking(Term::type_ground());
        intrinsic.traverse(&mut masking);

        let zonked = masking
            .take_masked_children()
            .iter()
            .map(|operand| self.zonk_term(operand))
            .collect::<Result<Vec<_>, Error>>()?;

        let mut ready = zonked.into_iter();
        Ok(intrinsic.traverse(&mut Visit::rewriting(Box::new(move |_, _| ready.next()))))
    }

    /// Like [`Self::zonk_telescope`], for a constructor signature: the payload domains, and the index targets it terminates in.
    fn zonk_signature(
        &self,
        telescope: &Telescope<Vec<Term>>,
    ) -> Result<Telescope<Vec<Term>>, Error> {
        telescope.try_rebuilt(
            |type_| self.zonk_term(type_),
            |targets| self.zonk_terms(targets),
        )
    }

    /// Zonk a function/Π telescope (`Func`/`FuncType`): its parameter types and its trailing body/return type, which is a real term to recurse into.
    ///
    /// The pass's method rather than an inherent method on [`Telescope`]: the telescope is representation, this is the elaborator's metavariable machinery, and only the latter may name [`Context`].
    fn zonk_telescope(&self, telescope: &Telescope<Term>) -> Result<Telescope<Term>, Error> {
        telescope.try_rebuilt(|type_| self.zonk_term(type_), |body| self.zonk_term(body))
    }

    fn zonk_arity_within(
        &self,
        arity: &Telescope<Telescope<()>>,
    ) -> Result<Telescope<Telescope<()>>, Error> {
        arity.try_rebuilt(
            |type_| self.zonk_term(type_),
            |indices| self.zonk_field_telescope(indices),
        )
    }

    /// Zonk a Σ telescope (`TupleType`): only its field types — its `Done` body is `()`, which carries no metavariables and is rebuilt as-is. The companion of [`Self::zonk_telescope`], and the pass's for the same reason.
    fn zonk_field_telescope(&self, telescope: &Telescope<()>) -> Result<Telescope<()>, Error> {
        telescope.try_rebuilt(|type_| self.zonk_term(type_), |()| Ok(()))
    }
}

impl<'a> std::ops::Deref for Zonk<'a> {
    type Target = Context<'a>;

    fn deref(&self) -> &Context<'a> {
        self.context
    }
}

/// One strict zonk a caller holds across many terms, so a node any of them shares is zonked once however many hold it: a declaration's recorded terms are each other's subterms, and zonked apart they cost the sum of their sizes.
///
/// Sound only while the solutions and the universe solver stand as they did at the first term, which the caller states where it holds one.
#[derive(Default)]
pub struct ZonkPass {
    zonked: NodeMemo,
}

impl ZonkPass {
    /// `term` zonked within this pass, as [`zonk`] zonks it alone.
    pub fn zonk(&mut self, context: &Context, term: &Term) -> Result<Term, Error> {
        let pass = Zonk {
            context,
            zonked: RefCell::new(mem::take(&mut self.zonked)),
            closing: Cell::new(false),
        };
        let zonked = pass.zonk_term(term);
        self.zonked = pass.zonked.into_inner();
        zonked
    }
}

/// Materialize the solutions already committed for term metavariables without rejecting holes that remain legitimately deferred. Universe levels are preserved verbatim: declaration finalization rewrites them only after this pass has exposed the levels hidden in solved term-meta solutions.
pub fn zonk_solved_term_metas<B: Bound>(context: &Context, value: &B) -> B {
    if !value.has_metavar() {
        return value.clone();
    }

    type Solution = (BirthTelescope, Term);
    /// The metavariables whose solutions this walk is inside right now.
    ///
    /// Substitution cannot expand a cyclic solution graph, and elaborating a recursion produces one: a member's slot is filled with the body that other solutions already mention, so materializing either reaches the other forever. Left unguarded the walk simply descends, and `curios_common::recurse` answers a deepening walk by asking the allocator for stack — so the compilation would die by exhausting the machine rather than by refusing anything, on a route no budget prices ([`Cost::FRAME`]'s documentation states the gap: `recurse` grows the stack and nothing else bounds total depth).
    ///
    /// Leaving the re-entered occurrence unexpanded is this pass's own contract rather than a concession: it materializes what is committed and *keeps unresolved holes visible*, and a metavariable substitution cannot resolve is exactly such a hole. The strict walk, which owes a meta-free term, charges its depth instead and lets the budget refuse.
    type Active = Rc<RefCell<BTreeSet<MetavarId>>>;

    fn materialize<B: Bound>(
        value: &B,
        solutions: Rc<BTreeMap<MetavarId, Solution>>,
        active: Active,
    ) -> B {
        let rewrite_solutions = Rc::clone(&solutions);
        let rewrite_active = Rc::clone(&active);
        // Memoized on node identity, so a graph is materialized once per node and stays a graph: the candidates `convert`'s solver materializes are reducts, whose trees can be exponential in their depth, and unmemoized this walk would pay the tree. The memo is sound because the hook answers from the node alone within one visit: it reads no depth, and the active set it consults is the same at every call, since each nested materialization restores it before returning. The memo is one walk's: a solution and each element of a spine are materialized by walks of their own, so a spine that held a term, where `Term::substitute` leaves it a bare variable, would be walked once for each path to it.
        //
        // What an occurrence comes to is kept here, on the same ground: the walk keeps what it rebuilds and not what the hook answers for an argument of a call, so an argument held twice was materialized twice, and so was each its solution holds twice.
        let mut answered = NodeMemo::default();
        let mut visit = Visit::rewriting_shared(Box::new(move |_, term| {
            // A subterm that holds no metavariable materializes to itself, and is handed back unwalked: a body closed over a lambda that still holds one metavariable deep inside costs the path to it, where each enclosing close would otherwise walk all of it again.
            if !term.has_metavar() {
                return Some(term.clone());
            }
            let Subterm::Metavar(Metavar { id, spine, origin }) = &**term else {
                return None;
            };
            if matches!(origin, MetavarOrigin::Goal) {
                return None;
            }
            // An unsolved occurrence whose spine holds no metavariable has nothing to materialize: kept as it stands rather than walked an entry per binder in scope.
            let Some((labels, solution)) = rewrite_solutions.get(id) else {
                return (!spine.has_metavar()).then(|| term.clone());
            };
            assert_eq!(
                spine.len(),
                labels.len(),
                "a solved metavariable's occurrence carries its full spine"
            );
            if let Some(known) = answered.get(term) {
                return Some(known);
            }
            if !rewrite_active.borrow_mut().insert(*id) {
                return None;
            }
            let resolved = materialize(
                solution,
                Rc::clone(&rewrite_solutions),
                Rc::clone(&rewrite_active),
            );
            // A solution that names no binder is the occurrence as it stands, its spine unread, as the strict zonk takes one; and so is one read through an identity spine, which reads every binder as itself.
            let zonked =
                match spine.is_identity() || !resolved.has_local_free() && resolved.reach() == 0 {
                    true => resolved,
                    false => {
                        let spine = spine
                            .iter()
                            .map(|term| {
                                materialize(
                                    term,
                                    Rc::clone(&rewrite_solutions),
                                    Rc::clone(&rewrite_active),
                                )
                            })
                            .collect::<Vec<_>>();
                        let labels = labels.iter().map(|(name, _)| name).collect::<Vec<_>>();
                        let spine = spine.iter().collect::<Vec<_>>();

                        resolved.capture(&labels).instantiate(&spine)
                    }
                };
            rewrite_active.borrow_mut().remove(id);
            let placed = match term.extent() {
                Some(extent) => zonked.with_extent(extent),
                None => zonked,
            };
            answered.put(term, placed.clone());

            Some(placed)
        }));
        value.traverse(&mut visit)
    }

    let found = Rc::new(RefCell::new(BTreeSet::new()));
    let collected = Rc::clone(&found);
    let mut visit = Visit::rewriting(
        // An entry's `metavars` already covers everything under it, each shared node once, so the walk stops at the entries it is handed; asked again at every node below, it would be asked once per path.
        Box::new(move |_, term| {
            collected.borrow_mut().extend(term.metavars());
            Some(term.clone())
        }),
    );
    let _: B = value.traverse(&mut visit);
    let mut solutions = BTreeMap::new();
    let mut seen = BTreeSet::new();
    let mut pending = found.borrow().iter().copied().collect::<Vec<_>>();
    while let Some(id) = pending.pop() {
        if !seen.insert(id) {
            continue;
        }
        let Some(entry) = context.metavar_entry(id) else {
            continue;
        };
        let Some(solution) = entry.solution() else {
            continue;
        };
        // A filled recursive slot stands for its member, and the member is spelled by its name: substituting the *body* is what closes the cycle, since the body reaches the very solution being materialized. The member's local is what its group closes over (`RecItem::try_new`), so this is also the spelling the group's binder is waiting for. Its body is deliberately not walked — nothing in it needs materializing here, and walking it is the divergence.
        if let Some(name) = context.rec_slot_name(id) {
            // The birth telescope is kept so the occurrence's spine still matches, as every entry here must. A member's name names no binder, so the spine is never read: a member's value does not depend on the slot's spine.
            solutions.insert(id, (entry.telescope().clone(), Term::free_var(name)));
            continue;
        }
        pending.extend(solution.metavars());
        solutions.insert(id, (entry.telescope().clone(), solution.clone()));
    }
    if solutions.is_empty() {
        return value.clone();
    }
    materialize(
        value,
        Rc::new(solutions),
        Rc::new(RefCell::new(BTreeSet::new())),
    )
}

/// What one finished item leaves for every other declaration to read, meta-free: the item, and the registry entries its names declare.
pub struct Published {
    pub item: Item,
    pub induct_decls: Vec<(Global, InductDecl)>,
    pub struct_decls: Vec<(Global, StructDecl)>,
    pub concepts: Vec<(Global, ConceptDecl)>,
}

/// Zonk one finished item and the registry entries it declares: strictly, so what is published holds no metavariable of the declaration that wrote it, and a hole the declaration left unsolved is refused where it stands rather than once every item has elaborated, and judged ([`Context::judge_unsolved`]).
pub fn zonk_published(context: &Context, item: &Item) -> Result<Published, Error> {
    let zonk = &Zonk {
        closing: Cell::new(true),
        ..Zonk::new(context)
    };
    let published = zonk.zonk_item(item)?;
    let mut induct_decls = Vec::new();
    let mut struct_decls = Vec::new();
    let mut concepts = Vec::new();
    // The entries a nominal item holds are its elaboration's, zonked with it.
    for (name, nominal) in published.nominals() {
        induct_decls.extend(
            nominal
                .inductive()
                .map(|declaration| (*name, declaration.clone())),
        );
        struct_decls.extend(nominal.record().map(|record| (*name, record.clone())));
        concepts.extend(nominal.concept().map(|concept| (*name, concept.clone())));
    }

    Ok(Published {
        item: published,
        induct_decls,
        struct_decls,
        concepts,
    })
}

/// Zonk a program's entry: its body and the type it was judged at.
pub fn zonk_entry(context: &Context, entry: &Entrypoint) -> Result<Entrypoint, Error> {
    let context = &Zonk::new(context);
    let entry = Entrypoint {
        body: context.zonk_term(&entry.body)?,
        type_: entry
            .type_
            .as_ref()
            .map(|type_| context.zonk_term(type_))
            .transpose()?,
    };
    Ok(entry)
}

/// Which written goal was met: its id, and the declaration it is written in, whose imports spell its report and are what it may be offered, and which the suggestion pools exclude; `None` in a program's last line. Where it was written is its birth's record (`Context::goal_extent`), not an occurrence's: an occurrence a substitution placed — inside a type, or an argument a method named by its path was opened at — stands where the variable it replaced was written, which is not where the `?` is.
pub type GoalSite = (MetavarId, Option<Global>);

/// Find every written goal one successful elaboration reached — the same set strict zonking would meet — in discovery order.
///
/// The walk covers what strict zonking covers, in its order (items in declaration order, then the entrypoint body and annotation, then the registry telescopes that flow into erase), recording each `Goal`-origin metavariable once, where it is first met. Goals can also hide inside committed solutions of ordinary metavariables the module references — strict zonk would splice through them — so referenced solutions are scanned transitively afterwards, in discovery order.
///
/// Where a goal is met does not say whose it is: a member of a recursion holds the type of another it names, goals included, wherever a type is inferred. That is read off the item as it was lowered ([`goals_written`]).
pub fn goals_met(
    context: &Context,
    definitions: &Definitions,
    entry: Option<&Entrypoint>,
) -> Vec<MetavarId> {
    /// The metavariables met so far, shared into the scan closures.
    type Met = Rc<RefCell<Vec<MetavarId>>>;

    let goals: Met = Rc::new(RefCell::new(Vec::new()));
    let seen_goals = Rc::new(RefCell::new(BTreeSet::new()));
    // Append-only discovery log of ordinary metavariables, drained below by index so solution scans that append more keep a stable order.
    let referenced: Met = Rc::new(RefCell::new(Vec::new()));

    fn scan<B: Bound>(
        value: &B,
        goals: &Met,
        seen_goals: &Rc<RefCell<BTreeSet<MetavarId>>>,
        referenced: &Met,
    ) {
        let goals = Rc::clone(goals);
        let seen_goals = Rc::clone(seen_goals);
        let referenced = Rc::clone(referenced);
        // Memoized on node identity: a goal is latched by its first occurrence, which a memoized walk still reaches first, and the log of the rest is drained through `scanned`, so logging each node once rather than each path through it changes nothing it yields. A definition can hold a solution stored as a reduct, whose tree can be exponential in its depth.
        let mut visit = Visit::rewriting_shared(Box::new(move |_, term| {
            if let Subterm::Metavar(Metavar { id, origin, .. }) = &**term {
                match origin {
                    MetavarOrigin::Goal => {
                        if seen_goals.borrow_mut().insert(*id) {
                            goals.borrow_mut().push(*id);
                        }
                    }
                    _ => referenced.borrow_mut().push(*id),
                }
            }
            None
        }));
        let _: B = value.traverse(&mut visit);
    }

    let mut scan_definition = |def: &Definition| {
        scan(&def.type_, &goals, &seen_goals, &referenced);
        scan(&def.body, &goals, &seen_goals, &referenced);
    };
    for item in &definitions.items {
        match item {
            Item::Let(def) => scan_definition(def),
            Item::Rec(rec) => rec.definitions().iter().for_each(&mut scan_definition),
            Item::Foreign(foreign) => scan(&foreign.signature, &goals, &seen_goals, &referenced),
            // Its entries are scanned with every registry telescope below.
            Item::Nominal(_) => {}
        }
    }
    if let Some(entry) = entry {
        scan(&entry.body, &goals, &seen_goals, &referenced);
        if let Some(type_) = &entry.type_ {
            scan(type_, &goals, &seen_goals, &referenced);
        }
    }
    for induct_decl in definitions.induct_decls().values() {
        scan(induct_decl.arity(), &goals, &seen_goals, &referenced);
        for (_, param) in induct_decl.constructors() {
            scan(param.payload(), &goals, &seen_goals, &referenced);
        }
    }
    for struct_decl in definitions.struct_decls().values() {
        scan(&struct_decl.arity, &goals, &seen_goals, &referenced);
    }

    let mut scanned = BTreeSet::new();
    let mut index = 0;
    loop {
        let id = {
            let referenced = referenced.borrow();
            match referenced.get(index) {
                Some(id) => *id,
                None => break,
            }
        };
        index += 1;
        if !scanned.insert(id) {
            continue;
        }
        if let Some(solution) = context.metavar_solution(id) {
            scan(solution, &goals, &seen_goals, &referenced);
        }
    }

    goals.take()
}

/// The declaration each goal of `item` is written in, by the goal: read off the item as lowering wrote it and its attempt opened it, where a goal stands under the declaration whose text holds it and under no other.
pub fn goals_written(item: &Item<Lowered>) -> BTreeMap<MetavarId, Global> {
    let definitions = item
        .definitions()
        .into_iter()
        .map(|definition| (definition.name, Item::Let(Box::new(definition))));
    let entries = item.nominals().into_iter().map(|(name, nominal)| {
        let entry = Nominals::new(vec![(*name, nominal.clone())]);

        (*name, Item::Nominal(entry))
    });

    let mut goals = BTreeMap::new();
    for (name, declaration) in definitions.chain(entries) {
        // Of this declaration alone: a node is known by where it lies, which another's may take once this one is dropped.
        let mut walked = HashSet::new();
        declaration.each_term(|term| {
            term.each_occurrence(&mut walked, &mut |met| {
                if let Node::Core(Subterm::Metavar(metavar)) = &**met
                    && metavar.origin == MetavarOrigin::Goal
                {
                    goals.insert(metavar.id, name);
                }
            });
        });
    }

    goals
}

/// Report the goals met at `sites` ([`goals_met`]) as display-ready reports, in the state they were written in — the only one that knows them — each with the candidates that fit it, drawn from `items`, the unit's items as they elaborated, and a program's entry.
///
/// Each report's scope, type, and solution are shown as a refusal's sides are ([`goal_shown`]), read through the tolerant [`zonk_solved_term_metas`], so committed substitutions appear while goal-origin and unsolved metavariables stay visible as neutral terms; each is then written as a program writes it where the goal stands ([`written`](fn@crate::written)), standing on the frames the goal was born under, and it is printed with its universe instances left out (`Spelling::with_erased_universes`), so every reported term is spelled the way the source could write it. An unsolved goal additionally carries sandboxed candidate suggestions ([`suggest_candidates`]), displayed through the same pipeline.
pub fn report_goals(
    context: &mut Context,
    sites: &[GoalSite],
    items: &[Item],
    entry: Option<&Entrypoint>,
) -> Vec<GoalReport> {
    // Suggestions run first, on the mutable context — each attempt sandboxed and rolled back — before the display phase borrows it immutably. Solved goals get none: a suggestion beside a `? =` answer is noise. `restore_budget` puts the attempts on the same footing as the finalization passes.
    context.restore_budget();
    let mut all_candidates: Vec<Suggestions> = Vec::with_capacity(sites.len());
    for (id, owner) in sites {
        if context.metavar_solution(*id).is_some() {
            all_candidates.push(Suggestions {
                candidates: Vec::new(),
                answer: None,
            });
            continue;
        }
        let (telescope, refinements, result) = {
            let entry = context
                .metavar_entry(*id)
                .expect("a collected goal has a birth entry");
            (
                entry.telescope().clone(),
                entry.frames().clone(),
                entry.result().clone(),
            )
        };
        all_candidates.push(suggest_candidates(
            context,
            &telescope.iter().cloned().collect::<Vec<_>>(),
            &refinements,
            &result,
            items,
            entry,
            owner.as_ref(),
        ));
    }

    let mut reports = Vec::with_capacity(sites.len());
    for ((id, owner), suggestions) in sites.iter().zip(all_candidates) {
        // Every goal occurrence in the elaborated module was rebuilt by `elaborate_metavar`, which births on first sight in either mode — so the entry exists.
        let entry = context
            .metavar_entry(*id)
            .expect("a collected goal has a birth entry");
        let frames = entry.frames().clone();
        let witnesses = entry
            .frames()
            .witnesses()
            .map(|(name, _)| *name)
            .collect::<Rc<[Free]>>();
        let telescope = entry.telescope().clone();
        let result = entry.result().clone();
        let held_up = context
            .goal_obligations()
            .iter()
            .filter(|obligation| obligation.goals.contains(id))
            .map(|obligation| (obligation.this.clone(), obligation.that.clone()))
            .collect::<Vec<_>>();
        // A local nobody named that stands for a term is read as the term where the goal stands. One the program computes has no line in its scope, and a proof keeps its own, since a bound is proved from it.
        let (telescope, unreached, result, solution, held_up) = context.reporting(|context| {
            context.standing_on(&frames, |context| {
                // What nothing its reader writes reaches: a value nobody named, a blank or what a match opened to read a pattern, and one whose name a later binder took. A bound follows from a proof whatever it is called, one a tuple or a structure holds among them, and resolution finds a premise.
                let by_name = reached_by_name(telescope.iter());
                let mut unreached = Vec::new();
                for (name, type_) in telescope.iter() {
                    let reached = match name.nameable() {
                        true => by_name.contains(name),
                        false => context.definition_body(name).is_some(),
                    };
                    if !reached
                        && !witnesses.contains(name)
                        && matches!(states_a_told_fact(context, name, type_), Ok(false))
                    {
                        unreached.push(*name);
                    }
                }
                let context = &*context;
                let read = |term: &Term| read_through_unnamed(context, term);

                (
                    telescope
                        .iter()
                        .filter(|(name, _)| {
                            name.nameable()
                                || context.definition_body(name).is_none()
                                || context.recorded(&Term::free_var(name)) != Term::free_var(name)
                        })
                        .map(|(name, type_)| (*name, read(type_)))
                        .collect::<Vec<_>>(),
                    unreached,
                    read(&result),
                    context.metavar_solution(*id).map(read),
                    held_up
                        .iter()
                        .map(|(this, that)| (read(this), read(that)))
                        .collect::<Vec<_>>(),
                )
            })
        });
        // Each term is shown as a report shows it, a solution being a reduct that may hold what no reader could write back; then written as a program writes it where the goal stands, standing on the frames it was born under — a `use` argument resolution puts back there left out, a method called as a program calls it — its universe instances left to the printer to leave out (Curios cannot even spell `.{…}`, so a report never shows one — solved or unsolved).
        let (mut scope, mut goal, mut solution, mut obligations) = context.reporting(|context| {
            let scope = telescope
                .iter()
                .map(|(name, type_)| {
                    (
                        Reported::from(Term::free_var(name)),
                        Reported::from(goal_shown(context, type_)),
                    )
                })
                .collect::<Vec<_>>();
            let goal = Reported::from(goal_shown(context, &result));
            let solution = solution.map(|solution| Reported::from(goal_shown(context, &solution)));
            // The drain's surrendered conversions this goal holds up, already in display form, shown again as every other term is.
            let obligations = held_up
                .iter()
                .map(|(this, that)| {
                    (
                        Reported::from(goal_shown(context, this)),
                        Reported::from(goal_shown(context, that)),
                    )
                })
                .collect::<Vec<_>>();
            (scope, goal, solution, obligations)
        });
        let mut answer = suggestions.answer;

        // A candidate is written already but for the terms it holds, each read and written as any other term of the report is.
        let candidates = context.reporting(|context| {
            context.standing_on(&frames, |context| {
                // What the procedure said of the goal was made while the goal was tried, so its terms are shown here, as the report's others were where they were read.
                if let Some(answer) = &mut answer {
                    answer.show(context);
                }
                let terms = scope
                    .iter_mut()
                    .map(|(_, type_)| type_)
                    .chain([&mut goal])
                    .chain(solution.as_mut())
                    .chain(obligations.iter_mut().flat_map(|(this, that)| [this, that]))
                    .chain(answer.iter_mut().flat_map(|answer| answer.terms_mut()));
                for term in terms {
                    term.write(|held| written(context, held));
                }
                suggestions
                    .candidates
                    .iter()
                    .map(|candidate| {
                        candidate.map_core(|held| {
                            let shown = goal_shown(context, held);
                            written(context, &shown)
                        })
                    })
                    .collect::<Vec<_>>()
            })
        });

        reports.push(
            GoalReport::new(
                context.goal_extent(*id).copied(),
                *owner,
                witnesses,
                scope,
                goal,
                solution,
            )
            .beside(obligations, candidates, answer)
            .less(&unreached)
            .naming(context.members_named()),
        );
    }

    reports
}

/// Like [`Zonk::zonk_field_telescope`], for a declaration's nested arity: the parameter domains, then the telescope they terminate in — a family's indices, a structure's fields.
pub fn zonk_arity(
    context: &Context,
    arity: &Telescope<Telescope<()>>,
) -> Result<Telescope<Telescope<()>>, Error> {
    Zonk::new(context).zonk_arity_within(arity)
}
