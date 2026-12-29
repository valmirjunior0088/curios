use {
    super::{SCC_CLONE_WEIGHT_LIMIT, copy_bodies, introducing_letfun},
    crate::{
        CallAnalysis, Callee, Continuation, ContinuationId, CopyPlan, Edge, Function, FunctionId,
        FunctionIntroduction, KnownCall, Module, Node, analyze_sccs, function_nodes,
    },
    std::collections::{BTreeMap, BTreeSet},
};

/// Contify every non-escaping function whose calls resolve to a single return context into a local continuation, covering both the single-entry recursive loop and the non-recursive join-point cases.
///
/// A function qualifies when its calls outside itself return to one place, its own tail-recursive self-calls besides. One external call site does, and the function becomes a continuation at that site, returning where the call did. Several do where each is a tail call of the function defining it: they all go on to that function's own return, and the function becomes a continuation over what its binding holds ([`contify_at_binding`]), each site a jump. Any other function with several external call sites returns to several places, and stays a function.
///
/// **A loop its caller defines is that caller's, wherever its step leads.** A callee that reaches its caller through the call graph is refused, the two being a mutual recursion ([`contify_groups`] takes one that goes round by tail calls alone), unless the caller is the function whose body introduces it: a fold through a tree's children is a loop its function defines whose step calls that function. Contifying it moves its body into the caller and copies nothing, so a call it makes back is the caller's own recursion, as it was before the move — see `curios-cps`'s README.
///
/// The callee's captures need no check. Its one external site names it, so the `LetFun` binding it encloses that site, and every value the callee mentions without binding is bound before that `LetFun` — in scope at the site by the rule `verify_lexical_scopes` walks. A guard refusing the move unless the owner's own body *mentions* each such value would test the owner's text rather than its scope: a loop capturing an outer binding would stay a function call whenever its caller happens not to name the binding itself.
///
/// One call analysis serves every candidate, because a contification leaves the others admissible. It replaces one call and moves one body: no other function's sites change, nothing new escapes, and the one fact that does move — the owner of a site that sat inside the contified body is now that body's new owner — preserves the reachability condition that reads it: the new owner called the contified function directly, so reaching it would have meant reaching the function, which was refused. What does go stale — which function the snapshot says owns a site — nothing below reads. One contification per call would set a `Toml/decode` compile's round count, as `fixpoint_pass_measurements` shows.
pub fn contify_calls(module: &mut Module) -> bool {
    let analysis = module.calls();
    let mut admitted = Vec::new();
    let mut owners = BTreeMap::new();
    // Which function's body introduces each function a `LetFun` binds.
    let definers = analysis
        .node_owners
        .iter()
        .filter_map(|(&node, &owner)| match module.node(node) {
            Some(Node::LetFun { functions, .. }) => {
                Some(functions.iter().map(move |&function| (function, owner)))
            }
            _ => None,
        })
        .flatten()
        .collect::<BTreeMap<_, _>>();

    for (callee, function) in module.live_functions() {
        if Some(callee) == module.entry()
            || analysis.escaping.contains(&callee)
            || module.is_out_of_line(callee)
        {
            continue;
        }

        let sites = &analysis.call_sites[&callee];
        let external = sites
            .iter()
            .filter(|site| analysis.node_owners[&site.id] != callee)
            .collect::<Vec<_>>();
        let Some(first) = external.first() else {
            continue;
        };
        let owner = analysis.node_owners[&first.id];
        // Several sites return to one place where each is a tail call of the function whose body binds the callee: that function's own return.
        if external.len() > 1 {
            let tail = definers.get(&callee) == Some(&owner)
                && module.function(owner).is_some_and(|definer| {
                    external.iter().all(|site| {
                        analysis.node_owners[&site.id] == owner
                            && site.return_to == definer.return_cont
                    })
                });
            if !tail {
                continue;
            }
        }
        // A callee that reaches its caller is admitted where the caller defines it: it is then the caller's loop, and a call it makes back is the caller's own recursion. One defined elsewhere is the other half of a mutual recursion between two functions, which stays as it was written.
        if function_reaches(&analysis.call_graph, callee, owner)
            && definers.get(&callee) != Some(&owner)
        {
            continue;
        }

        let compatible = sites.iter().all(|site| {
            analysis.node_owners[&site.id] != callee || site.return_to == function.return_cont
        });
        if compatible {
            owners.insert(callee, owner);
            admitted.push((
                callee,
                external.iter().map(|site| site.id).collect::<Vec<_>>(),
            ));
        }
    }

    // An owner that takes in the body of a callee without a termination keeps none ([`Function::terminates`]), nor does the owner that takes it in turn. Settled before any body moves, since a move leaves the owners read here behind.
    let mut unproved = owners
        .iter()
        .filter(|(callee, _)| !module[**callee].terminates)
        .map(|(_, &owner)| owner)
        .collect::<Vec<_>>();
    while let Some(owner) = unproved.pop() {
        if module[owner].terminates {
            module[owner].terminates = false;
            unproved.extend(owners.get(&owner));
        }
    }

    let mut changed = false;
    for (callee, calls) in admitted {
        // A contification applied before this one may have handed one of these calls another return, so each is read again as the module stands.
        let Some(calls) = calls
            .iter()
            .map(|&call| module.known_call(call).filter(|call| call.callee == callee))
            .collect::<Option<Vec<_>>>()
        else {
            continue;
        };
        match <[KnownCall; 1]>::try_from(calls) {
            Ok([call]) => contify_call(module, call),
            Err(calls) => contify_at_binding(module, callee, calls),
        }
        changed = true;
    }
    changed
}

/// Make a loop of each group of functions that go on in one another, where one of them alone is entered from outside the group: the others become continuations over that one's body, each call of them a jump, and their calls of it its calls of itself.
///
/// `outside` and `inside`, two states of a scanner, say what one function with its state beside it says, and are to run as it does. What is left calls itself by tail calls alone, so [`contify_calls`] makes it its caller's loop and [`separate_loop_entries`] copies it for a further caller, as any other.
///
/// **Every call within the group is a tail call.** One that waits for its answer is a recursion, each of whose frames would hold what every member binds.
///
/// The captures need no check: one `LetFun` binds the members ([`introducing_letfun`]), so what one names from outside is in scope in the others. One analysis serves every group: a function is in one group alone, and what a rewrite moves into another function stands outside every other group before and after.
pub fn contify_groups(module: &mut Module) -> bool {
    let analysis = module.calls();
    let mut changed = false;
    for group in tail_groups(module, &analysis) {
        let Some(entry) = entered_at(module, &analysis, &group) else {
            continue;
        };
        if introducing_letfun(module, &group).is_none() {
            continue;
        }
        contify_group(module, &group, entry);
        changed = true;
    }
    changed
}

/// The groups of two functions or more that reach each other by tail calls.
fn tail_groups(module: &Module, analysis: &CallAnalysis) -> Vec<BTreeSet<FunctionId>> {
    let mut tail_calls = module
        .live_functions()
        .map(|(function, _)| (function, BTreeSet::new()))
        .collect::<BTreeMap<_, _>>();
    for (&callee, sites) in &analysis.call_sites {
        for site in sites {
            let owner = analysis.node_owners[&site.id];
            if site.return_to == module[owner].return_cont {
                tail_calls.entry(owner).or_default().insert(callee);
            }
        }
    }

    analyze_sccs(&tail_calls)
        .members
        .into_iter()
        .filter(|members| members.len() > 1)
        .map(|members| members.into_iter().collect())
        .collect()
}

/// The one member of `group` entered otherwise than by a member's call, where it is one and every call within the group is a tail call.
fn entered_at(
    module: &Module,
    analysis: &CallAnalysis,
    group: &BTreeSet<FunctionId>,
) -> Option<FunctionId> {
    let mut entered = None;
    for &member in group {
        let mut from_outside = Some(member) == module.entry()
            || analysis.escaping.contains(&member)
            || module.is_out_of_line(member);
        for site in &analysis.call_sites[&member] {
            let owner = analysis.node_owners[&site.id];
            if !group.contains(&owner) {
                from_outside = true;
            } else if site.return_to != module[owner].return_cont {
                return None;
            }
        }
        if from_outside && entered.replace(member).is_some() {
            return None;
        }
    }
    entered
}

/// Stand every member of `group` but `entry` under a continuation over `entry`'s body, returning where `entry` does.
fn contify_group(module: &mut Module, group: &BTreeSet<FunctionId>, entry: FunctionId) {
    // The members are one recursion, so one without a termination leaves the others none ([`Function::terminates`]).
    let terminates = group.iter().all(|&member| module[member].terminates);
    let return_to = module[entry].return_cont;
    let states = group
        .iter()
        .filter(|&&member| member != entry)
        .map(|&member| (member, module.reserve_continuation()))
        .collect::<BTreeMap<_, _>>();
    for &member in group {
        let function = module[member].clone();
        hand_returns(module, member, &function, &states, return_to);
    }
    for (&member, &state) in &states {
        let function = module[member].clone();
        module.define_continuation(
            state,
            Continuation {
                lineage: function.lineage,
                debug_name: function.debug_name,
                params: function.params,
                body: function.body,
                terminates,
            },
        );
        retire(module, member);
    }
    let body = module.add_node(Node::LetCont {
        continuations: states.into_values().collect(),
        body: module[entry].body,
    });
    let definition = &mut module[entry];
    definition.body = body;
    definition.terminates = terminates;
}

/// The weight contification adds beside the copied body: its initial transfer, one node. The call node itself is reused.
const CONTIFICATION_OVERHEAD: usize = 1;

/// One admitted loop-entry copy whose sole external caller can receive its body as a continuation.
///
/// The copy's complete extent must contain no call back to the root from a nested function: that call would follow the copy and give it another external entry. Ordinary self-tail calls belong to the root itself and become backedges. Preparation mints nothing and reads the loop's extent as the module stands; application copies and contifies immediately, with no graph mutation between them that could invalidate admission.
struct LoopEntryPlan {
    function: FunctionId,
    /// The function whose body holds `call`, and takes the copy in.
    owner: FunctionId,
    call: KnownCall,
    intro: FunctionIntroduction,
    copy: CopyPlan,
}

impl LoopEntryPlan {
    /// The plan that gives `callee`'s external call `entry` a copy, where the loop admits one: the first external call keeps the loop itself, so the entries a plan serves count from one.
    fn prepare(
        module: &Module,
        analysis: &CallAnalysis,
        callee: FunctionId,
        entry: usize,
    ) -> Option<Self> {
        let alone = !analysis.call_graph[&callee]
            .iter()
            .any(|&next| next != callee && function_reaches(&analysis.call_graph, next, callee));
        if Some(callee) == module.entry()
            || analysis.escaping.contains(&callee)
            || module.is_out_of_line(callee)
            || !alone
        {
            return None;
        }
        let function = &module[callee];
        let (internal, external): (Vec<_>, Vec<_>) = analysis.call_sites[&callee]
            .iter()
            .partition(|site| analysis.node_owners[&site.id] == callee);
        let tail = internal
            .iter()
            .all(|site| site.return_to == function.return_cont);
        let reentered = external.iter().any(|site| {
            function_reaches(&analysis.call_graph, callee, analysis.node_owners[&site.id])
        });
        if internal.is_empty() || external.len() < 2 || !tail || reentered {
            return None;
        }
        let body_limit = SCC_CLONE_WEIGHT_LIMIT.checked_sub(CONTIFICATION_OVERHEAD)?;
        let copy = CopyPlan::functions_with_limit(module, BTreeSet::from([callee]), body_limit)?;
        if external.iter().any(|site| copy.nodes().contains(&site.id)) {
            return None;
        }
        // A plan applied before this one may have rewritten the call, so it is read as the module stands.
        let site = external.get(entry)?.id;
        let call = module
            .known_call(site)
            .filter(|call| call.callee == callee)?;
        Some(Self {
            function: callee,
            owner: analysis.node_owners[&site],
            call,
            intro: introducing_letfun(module, &BTreeSet::from([callee]))?,
            copy,
        })
    }

    /// Copy the loop beside itself and retarget the plan's call to the copy, answering that call, the copy's one caller outside it.
    fn copied(self, module: &mut Module) -> KnownCall {
        let copy = copy_bodies(module, self.copy).functions[&self.function];
        let mut intro = self.intro;
        intro.functions.push(copy);
        module.set_node(intro.id, intro.into_node());
        let call = KnownCall {
            callee: copy,
            ..self.call
        };
        module.set_node(call.id, call.clone().into_node());

        call
    }

    /// Copy the loop for the plan's call and contify the copy into it.
    fn apply(self, module: &mut Module) {
        // See [`Function::terminates`].
        if !module[self.function].terminates {
            module[self.owner].terminates = false;
        }
        let call = self.copied(module);
        let copy = call.callee;
        contify_call(module, call);
        assert!(
            module.function(copy).is_none(),
            "a contified copy is a function no more"
        );
    }
}

/// Give each additional caller of a small self-tail loop a contified copy.
///
/// An admitted plan bounds the complete copy and contification scaffolding, and proves the copy has one external entry. Copying and contification are one rewrite, so no intermediate function waits for a later round to make the expansion useful. Every loop's extra entries are taken in function and site order, each a copy charged to the module's entry-copy budget, against the one call analysis the pass begins with.
///
/// One analysis serves every plan, because a copy leaves the others admissible. It mints the nodes of one loop inside the function that called it and retargets that one call: no site the snapshot names changes its callee or its owner, a loop keeps its first external call and so stays, and what a plan reads of the graph, whether its loop stands alone and whether a caller is reached from it, is read off edges the rewrite only removes or shortens, the caller calling directly what it reached through the loop. A loop copied into another's body grows that body, which the other's plan reads as it stands. What the snapshot misses is the call a copied body makes to another loop, one more entry for that loop, which the next round's analysis finds. One copy a call would cost a module a round of every pass for each, as `fixpoint_pass_measurements` shows.
pub fn separate_loop_entries(module: &mut Module, budget: &mut usize) -> bool {
    if *budget == 0 {
        return false;
    }
    let analysis = module.calls();
    let loops = module
        .live_functions()
        .map(|(callee, _)| callee)
        .collect::<Vec<_>>();
    let mut changed = false;
    for callee in loops {
        let mut entry = 1;
        while *budget > 0
            && let Some(plan) = LoopEntryPlan::prepare(module, &analysis, callee, entry)
        {
            plan.apply(module);
            *budget -= 1;
            changed = true;
            entry += 1;
        }
    }
    changed
}

pub fn function_reaches(
    graph: &BTreeMap<FunctionId, BTreeSet<FunctionId>>,
    start: FunctionId,
    target: FunctionId,
) -> bool {
    let mut visited = BTreeSet::new();
    let mut work = graph[&start].iter().copied().collect::<Vec<_>>();
    while let Some(function) = work.pop() {
        if function == target {
            return true;
        }
        if visited.insert(function)
            && let Some(next) = graph.get(&function)
        {
            work.extend(next.iter().copied());
        }
    }
    false
}
/// Contify `call`'s callee at `call`, its one call outside itself, read as the module stands.
pub fn contify_call(module: &mut Module, call: KnownCall) {
    let KnownCall {
        id: call,
        callee,
        args,
        return_to,
    } = call;
    let function = module[callee].clone();

    let loop_cont = module.reserve_continuation();
    let loops = BTreeMap::from([(callee, loop_cont)]);
    hand_returns(module, callee, &function, &loops, return_to);

    let initial = module.reserve_node();
    module.define_node(
        initial,
        Node::ApplyCont(Edge {
            target: loop_cont,
            args,
        }),
    );
    module.define_continuation(
        loop_cont,
        Continuation {
            lineage: function.lineage,
            debug_name: function.debug_name,
            params: function.params,
            body: function.body,
            terminates: function.terminates,
        },
    );
    module.set_node(
        call,
        Node::LetCont {
            continuations: vec![loop_cont],
            body: initial,
        },
    );
    retire(module, callee);
}

/// Contify `callee` where the function defining it binds it, each of `calls`, its tail calls outside itself, a jump: the continuation stands over the whole of what the binding holds, which holds every one of them, and returns where they all did.
///
/// The sites are read as the module stands. A contification applied before this one in the same sweep may have moved the definer into its own caller, and then every one of them returns where that call did, together.
fn contify_at_binding(module: &mut Module, callee: FunctionId, calls: Vec<KnownCall>) {
    let function = module[callee].clone();
    let return_to = calls[0].return_to;

    let loop_cont = module.reserve_continuation();
    let loops = BTreeMap::from([(callee, loop_cont)]);
    hand_returns(module, callee, &function, &loops, return_to);
    for call in calls {
        assert_eq!(
            call.return_to, return_to,
            "every call contified at a binding returns where the first does"
        );
        module.set_node(
            call.id,
            Node::ApplyCont(Edge {
                target: loop_cont,
                args: call.args,
            }),
        );
    }
    module.define_continuation(
        loop_cont,
        Continuation {
            lineage: function.lineage,
            debug_name: function.debug_name,
            params: function.params,
            body: function.body,
            terminates: function.terminates,
        },
    );

    let intro = introducing_letfun(module, &BTreeSet::from([callee]))
        .expect("a function another's body defines is bound by a `LetFun`");
    let scoped = module.add_node(Node::LetCont {
        continuations: vec![loop_cont],
        body: intro.body,
    });
    module.set_node(
        intro.id,
        FunctionIntroduction {
            body: scoped,
            ..intro
        }
        .into_node(),
    );
    retire(module, callee);
}

/// Hand every transfer to `callee`'s return to `return_to`, and make each of its tail calls to a function of `loops`, itself among them where it is one, a jump to the continuation that function's body is about to stand under: a switch's edge goes as a jump does, since the machine graph gives an edge to a function's return a block of its own, so the call's return may be the caller's.
fn hand_returns(
    module: &mut Module,
    callee: FunctionId,
    function: &Function,
    loops: &BTreeMap<FunctionId, ContinuationId>,
    return_to: ContinuationId,
) {
    for node_id in function_nodes(module, callee) {
        let node = &mut module[node_id];
        match node {
            Node::ApplyFun {
                callee: Callee::Known(target),
                args,
                return_to: target_return,
            } if loops.contains_key(target) => {
                assert_eq!(
                    *target_return, function.return_cont,
                    "a call of a function contified with its caller is a tail call"
                );
                *node = Node::ApplyCont(Edge {
                    target: loops[target],
                    args: std::mem::take(args),
                });
            }
            Node::ApplyFun {
                return_to: target, ..
            }
            | Node::Foreign {
                return_to: target, ..
            }
            | Node::Cell {
                return_to: target, ..
            }
            | Node::Box {
                return_to: target, ..
            }
            | Node::Intrinsic {
                return_to: target, ..
            } if *target == function.return_cont => *target = return_to,
            Node::ApplyCont(edge) if edge.target == function.return_cont => {
                edge.target = return_to;
            }
            Node::Switch { cases, default, .. } => {
                for edge in cases.values_mut().chain(default.iter_mut()) {
                    if edge.target == function.return_cont {
                        edge.target = return_to;
                    }
                }
            }
            _ => {}
        }
    }
}

/// Take `callee`, whose body now stands under a continuation, out of the module and out of the group that bound it.
fn retire(module: &mut Module, callee: FunctionId) {
    module.remove_function(callee);
    for (_, node) in module.live_nodes_mut() {
        if let Node::LetFun { functions, .. } = node {
            functions.retain(|function| *function != callee);
        }
    }
}

#[cfg(test)]
mod tests;
