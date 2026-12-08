use {super::*, std::collections::BTreeSet};

/// The components of the graph whose edges are `edges`, searched from its nodes in ascending order.
fn components(edges: &[(u32, u32)]) -> Vec<Vec<u32>> {
    let mut graph = BTreeMap::<u32, BTreeSet<u32>>::new();
    for &(from, to) in edges {
        graph.entry(from).or_default().insert(to);
        graph.entry(to).or_default();
    }
    strongly_connected(graph.keys().copied(), |node| graph[&node].iter().copied())
}

#[test]
fn a_cycle_is_one_component_and_a_node_on_none_is_one_of_its_own() {
    assert_eq!(
        components(&[(1, 2), (2, 3), (3, 1), (3, 4)]),
        vec![vec![4], vec![1, 2, 3]]
    );
}

#[test]
fn a_component_completes_after_every_component_it_reaches() {
    assert_eq!(
        components(&[(1, 2), (2, 3), (4, 1)]),
        vec![vec![3], vec![2], vec![1], vec![4]]
    );
}

#[test]
fn a_node_only_a_successor_names_is_searched() {
    assert_eq!(
        strongly_connected([1], |node| match node {
            1 => vec![5],
            _ => vec![],
        }),
        vec![vec![5], vec![1]]
    );
}

#[test]
fn the_order_successors_are_answered_in_is_the_order_components_complete_in() {
    let fanned = |order: [u32; 2]| {
        strongly_connected([0], move |node| match node {
            0 => order.to_vec(),
            _ => vec![],
        })
    };
    assert_eq!(fanned([1, 2]), vec![vec![1], vec![2], vec![0]]);
    assert_eq!(fanned([2, 1]), vec![vec![2], vec![1], vec![0]]);
}

#[test]
fn a_chain_deeper_than_a_test_thread_s_stack_is_searched() {
    let length = 200_000u32;
    let found = strongly_connected([0], |node| (node + 1 < length).then_some(node + 1));
    assert_eq!(found.len(), length as usize);
    assert_eq!(found.first(), Some(&vec![length - 1]));
}
