//! The strongly connected components of a directed graph, by Tarjan's algorithm: the one search every stage that asks which nodes reach each other calls — a recursion verdict over a call graph, the cycles among a function's continuations, the loops of a region's blocks, the argument positions a size-change descent can stay among.
//!
//! **Its order is the caller's.** The components a graph has are the graph's, but the order they complete in is the search's, so the search walks the roots in the order handed to it and each node's successors in the order its `successors` answers them, and a caller that hands them in a fixed order gets one answer. A node a successor names is searched whether or not a root names it.
//!
//! **Depth is bought with stack.** A graph's depth is its input's — a chain of calls or of continuations as long as the program writes it — so the search recurses inside [`recurse()`] rather than keeping a frame of its own for each node (`documentation/design/compilation/depth-is-bought-with-stack-not-with-hand-rolled-frames.md`).

#[cfg(test)]
mod tests;

use {crate::recurse, std::collections::BTreeMap};

/// The strongly connected components of the graph `successors` states, searched from each of `roots` in turn: each component's members in ascending order, and the components in the order they complete, so a component comes after every component it reaches — the reverse of a topological order of the condensation.
pub fn strongly_connected<K, I>(
    roots: impl IntoIterator<Item = K>,
    successors: impl FnMut(K) -> I,
) -> Vec<Vec<K>>
where
    K: Ord + Copy,
    I: IntoIterator<Item = K>,
{
    let mut search = Search {
        successors,
        reached: BTreeMap::new(),
        stack: Vec::new(),
        components: Vec::new(),
    };
    for root in roots {
        if !search.reached.contains_key(&root) {
            search.visit(root);
        }
    }

    search.components
}

/// One search's state: what it has reached of each node, the nodes whose component is still open, and the components closed so far.
struct Search<K, F> {
    successors: F,
    reached: BTreeMap<K, Reached>,
    stack: Vec<K>,
    components: Vec<Vec<K>>,
}

/// What the search knows of a node it has reached.
struct Reached {
    /// How many nodes were reached before it.
    index: usize,
    /// The least index of a node still on the stack that the nodes searched from it reach: its own where they reach none before it, which makes it the first of a component.
    low: usize,
    /// Whether its component is still open.
    stacked: bool,
}

impl<K, I, F> Search<K, F>
where
    K: Ord + Copy,
    I: IntoIterator<Item = K>,
    F: FnMut(K) -> I,
{
    fn visit(&mut self, node: K) {
        recurse(|| {
            let index = self.reached.len();
            self.reached.insert(
                node,
                Reached {
                    index,
                    low: index,
                    stacked: true,
                },
            );
            self.stack.push(node);

            for next in (self.successors)(node) {
                let low = match self.reached.get(&next) {
                    None => {
                        self.visit(next);
                        self.reached[&next].low
                    }
                    Some(reached) if reached.stacked => reached.index,
                    Some(_) => continue,
                };
                let reached = self.reached.get_mut(&node).expect("reached on entry");
                reached.low = reached.low.min(low);
            }

            if self.reached[&node].low == index {
                let mut component = Vec::new();
                loop {
                    let member = self.stack.pop().expect("a component's members are stacked");
                    self.reached
                        .get_mut(&member)
                        .expect("a stacked node is reached")
                        .stacked = false;
                    component.push(member);
                    if member == node {
                        break;
                    }
                }
                component.sort();
                self.components.push(component);
            }
        })
    }
}
