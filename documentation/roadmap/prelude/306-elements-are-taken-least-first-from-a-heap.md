# Elements are taken least first from a heap

**Its next step is stage 1, a ready delivery.** A scheduler, a shortest-path search or a merge of sorted streams takes the least element next, and `/std` answers that only through `Map/least`, which holds one entry a key, so equal priorities need a key made distinct by hand. `/std/Heap` is a persistent min-heap ordered by its elements' `Ord`, as Rust's `BinaryHeap`, Python's `heapq`, Java's `PriorityQueue` and Go's `container/heap` each ship one.

## Goal

- `Heap(A: Type, use Ord(A))`, Okasaki's leftist heap: a node holds an element, its rank and two children, the left child's rank at least the right's, so the right spine of `n` elements is at most `log₂(n + 1)` long.
- `merge`, which walks the two right spines, keeps the smaller root and merges into its right child, a node's children swapped where their ranks ask; `insert`, `least`, `without_least` and `of_list` built on it, the last merging in pairwise rounds; and a sorted drain.
- Its theorems: its size, what it holds as a permutation of what was put in, its least element at most every other, and its drain sorted, each asking `Ord/Lawful` of the order and no other hypothesis, as `List/sort`'s do, what it holds stated by `List/Permutation` and its drain by `List/ordered`.

## Settled

- **A heap of its own rather than a multiset over `Map`** (decided by the user on 2026-11-22): it needs an order and its laws where `Map` needs a `Hash/Key`, and equal priorities stand side by side.
- **The order is in the type**, as a container shaped by a dictionary names it ([Concepts resolve with global coherence](../../design/surface/concepts-resolve-with-global-coherence.md)), so a heap built under one order is read under it, as `Map(K, use Hash/Key(K), V)` is under its `Hash/Key`.
- **Leftist, persistent and worst-case**: each operation is O(log n) in the worst case, so persistence breaks no amortized bound, as it does a pairing heap's.
- **Equal priorities come out in no promised order**; a program wanting stability pairs each priority with a counter.
- **The element is its own priority** (decided by the user on 2026-11-23): `Heap(A, use Ord(A))` orders what it holds by its `Ord`, and each operation asks that order's laws as `List/sort` does, `use Ord/Lawful(A)` ([Operators](../../language.md#operators)), so the heap's obligations are discharged by bounds and guards over that one order. A value no order holds, a closure or a handle, is queued by what orders it, a priority and a counter naming it, the value kept beside the heap.
- **The leftist invariant is held by construction**: a node carries a hidden proof that its ranks are in order, discharged where `make` builds it from the comparison it made, as `Json/Number` carries its `canonical`.

**Rejected.** A multiset over `Map`, `Map(P, List(V))`: a priority needs a `Hash/Key`, and ties keep insertion order where nothing asks for it. A priority held apart from its value, as .NET's `PriorityQueue<TElement, TPriority>`, Haskell's `MinPQueue k a` and Julia's `PriorityQueue{K,V}` hold one: a second order beside the element's own. A pairing heap: amortized bounds persistence breaks. A concept of the heap's own carrying its order's laws: `Ord/Lawful` holds them.

## Stages

**1. The heap.** `/std/Heap`, its operations and its invariant held by construction, with its tests, a shortest-path search among them. Check: the tests pass, a node whose ranks are out of order is refused where it is built, and the drain sorts the corpus's inputs.

**2. Its theorems**, over `Ord/Lawful`: size, permutation, least and sorted drain. Check: each stated over every order with a witness of `Ord/Lawful`, with no other hypothesis.

## Verification and retirement

Each stage's check, then `cargo xtask compiler lint`, `cargo xtask jig lint`, the suite and `cargo xtask docs build`. Once stage 2 lands, this file is deleted.
