# A write in place is judged by who owns what it writes

**What breaks today.** Nothing refuses a wrong write. To save a copy, the compiler builds a new value in the memory of an old one it believes dead. Six times that belief was wrong, and a pure program printed a wrong number with no error. Every case known is mended, each by one more rule in the same proof, and the next case nobody listed will print a wrong number too.

**Its next step is stage 1**, a delivery. **Restated on 2026-12-23**, after a prototype: the search takes the place of today's analysis in the same effort, since the judgment refused no write that was right, and the search found every write today's analysis finds in the library and the programs. The rule gained the sentences the prototype showed missing.

## In short

**What went wrong for a user.** This function takes a tree apart, finishes with its right child, builds a new leaf, then reads the whole tree again:

```text
match u
| leaf(_, _) => 0
| node(_, l, _, r) =>
    match r
    | leaf(_, _) => 0
    | node(k, _, _, _) =>
        let fresh = pick(n, Tree/leaf(n, k), Tree/leaf(k, n));
        sum(u) * 1000 + sum(fresh)
    end
end
```

It printed 138002, and 290002 is right. Nothing names `r` after the inner `match`, so the compiler built `fresh` in `r`'s memory. But `u` still holds `r`, so `sum(u)` read the new leaf where the old child was. The program has no loop, no list and no trick.

**The rule, in one sentence.** A value may be written into only where the compiler can say the one place it stands, and nothing else holds it there or will read it afterwards.

**What changes.** Today one analysis both looks for writes and is believed. Under this work the judgment is what is believed, and the search looks for writes by asking it: it assumes the most, and gives up whatever the judgment refuses. A write not accepted is not made: the program copies, answers rightly, and the report says so.

**What it costs.**

| Who | What |
| --- | --- |
| A program | A copy, wherever the judgment refuses a write that was right. The prototype lost none of today's 173 in the library's tests or 65 in 32 programs, and in small modules drawn at random 3 of 1,173 with nothing gained in exchange |
| Every compile | More time in this pass: 1.8 s against 0.8 s on `programs/toml_round_trip.crs`, by an untuned prototype on a busy machine. Stage 4 brings it down, and the user decides on the figure |
| The compiler | 1,500 to 2,000 lines come, a guess, and 1,260 to 1,600 or more of the 3,713 lines of `sharing.rs` go |
| The tests | One generator and one small interpreter written by hand, about 550 lines, accepted by the user |

## What is wrong today

The proof is `curios-cps/src/sharing.rs`. It decides which constructions write into a dying value, and it is believed: `verify_rebuilds` (`curios-cps/src/verify.rs`) holds a write to no later read of the value's own name, and leaves the rest to tests. Each of these was a way to reach a value that the proof did not list:

| Commit | The way not listed |
| --- | --- |
| `4192cd85c` | a loop reads one slot again on its next round |
| `3cfa061a8` | a value is handed on while a field read out of it is still named |
| `96eaa1b1f` | a borrowed name is handed on by a second jump |
| `453f3d654` | a part is held under a name a call, a new value, a closure or a cell gave it: 14035 printed where 11035 is right |
| `453f3d654` | a part's name is dead, and its holder is read or handed on: the program above |
| `453f3d654` | an element's name is dead, and a second read names it: 2002 printed for 28002 |

The proof asks about names, and a write happens to an object. So "may anything else reach this object?" is asked once for each way a name arises: `read_again`, `held_until`, `part_kept_after`, `outlived_by_a_part`, `handed_beside_an_owner`, `consumed_under`, `rebuilt_under` and `reached_from_its_holder` each answer for some.

## The goal

One judgment, apart from the search for writes, accepts or refuses them. It follows objects, so a new way of naming one needs no rule of its own. A write it has not accepted is never emitted.

## The rule

**Objects and places.** An object is a row, a tuple or a list. A number, bytes, a closure, a literal and a filler are none, and the rule says nothing of them. `aggregates` says which values may be objects. A **place** is a root followed by steps. A step is a slot of a row, a field of a tuple, or an element `[a]` of a list, `a` being the index as written. A **root** is an object no slot is known to hold. It is named by what made it: a parameter, a node, or a node and the slot or index it put the object out of. Two roots of one node overlap as those slots or indexes do.

**Two places overlap** where one is the other or lies below it. Two different slots or fields do not overlap. Two elements do, unless both indexes are literals and differ. A place written `t…` stands for the object at `t` and for everything below it: a name there may be `t` itself, a mark there may be on `t`, and it overlaps both.

**What is stated**, by the search, and only checked here. A statement weakens from left to right, and never back:

| Of | It is stated |
| --- | --- |
| a function's parameter | lent, owned, lent for good, shared |
| a function's result | one of the slots `s…` of parameter `i`, which is lent (an accessor); owned; shared |
| a continuation's parameter | lent, owned, lent for good, shared |
| a construction, a list operation's answer | owned, shared |
| a slot of a row, under one constructor | owned, shared |
| a proposed write | made, dropped |

An escaping function's parameters and the entry's are shared, and its results are never an accessor's. A result stated a slot of a parameter that is no longer lent becomes owned with it. An accessor may read a different slot at each of its returns, and the continuation's parameter its result enters is lent. Lent for good is lent, but for whom a refused lift blames: what asked for the lift, and no longer the parameter. A shared slot shares what is stored in it, and a read of it answers something shared, so its construction may still be owned. Any choice of slots is sound.

**What is carried** along a function, from node to node:

- For each name, the places it may stand at, `shared` being one of them, which has no root; or **lost**.
- The **holes**: places whose object was lifted out.
- The **marks**: places whose object something else shares.

A step into a row carries the row and the constructor it goes through, and a mark the slot it was read out of, where that slot is one nothing takes apart: a refusal names the slot by them. All three are "may" facts, and only grow where paths join. `lost`, and each hole, carry the lifts that caused them. A name's place is **sure** where it is the only one, is not `shared`, and has no `[?]`, no `…` and no earlier round's root. A name is **whole** where no hole overlaps its places.

**An object goes from one place to another in one way.** It is **lifted**, which makes it a root of its own and leaves a hole where a slot held it. Then it is **set down**, at a slot or as a parameter. Two sentences hold throughout:

1. **What is known of an object goes where the object goes**: the names that stand at it or below it, the holes below it and the marks. What only may lie there, at another index or under a `…`, goes along and also stays, a name as a hole or a mark does. A name that did both has two places, and cannot be lifted while it has. A lift loses no name: only a gift, a write, a list operation and a read of what may be a hole do.
2. **A node's acts are done one after another**, each on what the one before left, and nothing is set down until everything is lifted.

**The acts.** Every node is made of these. An act on a constant, or on no object, does nothing.

| Act | It requires | It does |
| --- | --- | --- |
| **use** `x` | `x` is not lost | nothing |
| **lend** `x` | a use; `x` is whole | nothing |
| **share** `x` | as for lending; no root it stands under is lent to the function | marks its places |
| **lift** `x` | a use; its place is sure; no root it stands under is lent to the function; no mark may be at its place or above; it is not already set apart by this node | sets it apart |
| **give** `x` | a lift; `x` is whole, and no mark is below it | every name that may stand at it or below is lost |

**Bound again.** When a run makes a root again, on a loop's next round or at its own node, all that stood under it stands under "an earlier round's", one root for all of them. This is done after the node's lifts and before anything is set down, at every node as at a jump. A step `[a]` whose index is bound again becomes `[?]`, which overlaps every element and is filled by nothing.

**A write** of a construction into `x`, whose result is `n`:

1. `x` is lifted, and every name that may be `x` itself is lost at once. No constant may be `x` here. Where `x` has no place it is a filler on this path, and the node is a plain construction.
2. Each value stored in a slot that is written is lifted, or shared where the slot is.
3. A slot not written is one of two things: its stored value is bound by a read of that very slot off `x` itself, or by an accessor's call that reads it; or a tag test shows `x` was built by the same constructor, and the slot is the tag or a filler. A kept slot is marked where it is not stated alike under the constructor `x` had and the one built, either of them being any where it is not known.
4. What still stands at a written slot is set apart, by itself.
5. `x` is now `n`, a root, and what was lifted in step 2 is set down in it.

### Every node

| Node | What it does |
| --- | --- |
| `LetValue`, `Literal` | nothing |
| `LetValue`, `Row`, `Tuple`, `List`, stated owned | lifts each value and sets it down at its slot, field or `[i]`; shares it where the slot is shared |
| the same, stated shared | shares each value |
| the same, `Row`, proposed as a write | the write above |
| `LetValue`, `Rebuilt` | not met: the judgment runs before writes are placed. Met, it is a broken invariant |
| `LetIntrinsic` | the next table |
| `LetFun` | shares each value its functions capture, those nested in them included. It is shared inside them. Each function is judged by itself |
| `LetCont` | nothing; a continuation starts from the join of every way into it |
| `ApplyFun`, known | gives each argument stated owned, shares each stated shared, then lends each stated lent |
| its result | enters `return_to` as a jump would bring it: owned, a root; shared, something shared; an accessor's, what a read of that slot off the argument answers |
| `ApplyFun`, closure | uses the closure; shares each argument; the result is shared |
| `ApplyCont`, to a continuation | lifts what an owned parameter is handed; shares what a shared one is; a lent one stands where its argument does, and is lost where it is. Then the parameters' last round is set aside, and what was lifted is set down as the owned ones |
| `ApplyCont`, to the function's return | an owned result is given. A shared one is shared. An accessor's is bound by a read of the slot stated, off the parameter itself |
| `Switch` | uses what it tests; then each edge is an `ApplyCont` of its own |
| `Foreign` | shares each argument; results are shared |
| `Cell`: `Reserve`, `Fill`, `Poll` | shares each argument; results are shared |
| `Box`: `New`, `Get`, `Set` | shares each argument; results are shared |
| `Intrinsic`, `ListMap` | shares the list and the mapper; the result is shared |
| `Intrinsic`, `Frame` and `HeapApply` | not met: `bound_frames` runs later. Met, it is a broken invariant |
| `Halt` | lends each argument |
| `Panic`, `Unreachable` | nothing |

A call whose `return_to` is the function's own return hands its results back as an `ApplyCont` to it does.

### Every operation

| `Intrinsic` | What it does |
| --- | --- |
| `RowGet`, `TupleGet`, `ListGet` | uses the value read. The result stands at that slot, field or `[a]`. It is lost where that place may be a hole or below one, and shared where the value or the slot is. A read of a constant is a constant |
| `ListLen`, `IsRow`, `IsImmediate`, `ImmediateGet` | uses its operand; the result is no object |
| `ListSet`, stated owned | lifts the list, then the element, and sets the element down at `[a]`. What stood there is set apart, by itself; a name, a hole or a mark at another index may be at either. Over a constant list, it lifts the element alone |
| `ListSet`, proposed as a write | the same, and no constant may be the list |
| `ListAppend`, stated owned | lifts the list, indexes kept, then the element, set down at `[?]` |
| `ListSettle`, stated owned | lifts the list, indexes kept |
| `ListSlice`, `ListRest`, stated owned | lifts the list. What stood at an index, a name, a hole or a mark, is then at `[?]` or by itself; only by itself where the index and the start are literals and the index is before the start |
| `ListConcat`, `ListFlat`, stated owned | lifts each list, its elements then at `[?]` |
| these six, stated shared | shares each operand that is an object |
| `ListOverwrite` | not met, as `Rebuilt` is |
| `BoolAnd`, `BoolOr` | uses its operands; the result is no object, here and in every row below |
| `NatEql`, `NatNeq`, `NatAdd`, `NatSub`, `NatMul`, `NatLt`, `NatDiv`, `NatRem`, `NatLe`, `NatAnd`, `NatOr`, `NatXor`, `NatShl`, `NatPow`, `NatShr`, `NatEqz`, `NatToInt`, `NatToFlt` | uses |
| `IntEql`, `IntNeq`, `IntAdd`, `IntSub`, `IntMul`, `IntDiv`, `IntRem`, `IntLt`, `IntLe`, `IntAnd`, `IntOr`, `IntXor`, `IntAbs`, `IntShl`, `IntShr`, `IntEqz`, `IntToNat`, `IntToFlt` | uses |
| `FltAdd`, `FltSub`, `FltMul`, `FltDiv`, `FltFma`, `FltRem`, `FltEql`, `FltNeq`, `FltLt`, `FltLe`, `FltMin`, `FltMax`, `FltNeg`, `FltAbs`, `FltSqrt`, `FltRoundIntegral`, `FltCopysign`, `FltToNat`, `FltToLeBytes`, `FltOfLeBytes`, `FltToInt`, `FltMantissa`, `FltExponent` | uses |
| `BytesLen`, `BytesEql`, `BytesGet`, `BytesSlice`, `BytesRest`, `BytesAppend`, `BytesConcat`, `BytesReplicate`, `BytesAnd`, `BytesOr`, `BytesXor`, `BytesChunk` | uses |
| `WindowExtent` | uses |

A list operation that lifts a list loses every name that may be that list at once, before its next operand: the two may share storage.

### Joins and loops

- **A join is a union**: of the places of each name, of the holes, and of the marks. A name lost on one path is lost.
- **A loop is judged until nothing is added.** The facts only grow, and a cut keeps them finite. Where a continuation is entered, a place more than three steps deep, of a name, a hole or a mark, is cut to its first three steps and `…`. Any number of steps is sound, and three lost no write of the library or the programs.
- **A name no longer live may be dropped, unless a write into it is still ahead.** Nothing reads such a name again, and the write must still know where it stands. This saves work and decides nothing.

### Constants, and constructors not known

- **A constant is one object everybody shares.** It may be handed anywhere, an owned parameter included, and is never written into. So a write asks that no constant may be its value there: `clear_of_constants`, over `constant_tags`, as today. A name that may be a constant has no place for it, which is why a kept slot is shown by its read and not by where its value stands.
- **An update of a constant list may be owned**, since an unplaced `ListSet` answers a fresh leaf and a constant's elements are constants. `Map`'s wedge is one: the first update of its sixteen empty nodes copies them, and the second writes into the copy.
- **A slot whose constructor is not known is shared if it is shared under any.** What a construction with a computed tag stores there is shared, and its place is marked unless it is shared under all. A read under no tag test marks nothing: it answers a name that may be something shared and may stand at the slot, or something shared alone where it is shared under all. A mark made by a read would end with the function that read, and its caller would never hear of it.

**Believed beside the judgment**: the two tables, `aggregates`, `constant_tags`, `guard`, and the value flow that says `x` is of the row built. The judgment runs those flows itself. `f58f8caba` mended a missed flow in `constant_tags`, so they can be wrong too.

### Why it holds

Four things hold after every node:

- (a) A name not lost really stands at one of its places, or is a constant.
- (b) A slot still pointing at an object that was lifted out of it is a hole, wherever the object that has the slot went.
- (c) Whatever something else shares is marked, or has the place `shared`.
- (d) Only lost names point at an object that was given or written.

A lift needs one sure place, so by (a) that is where the object is. Any other name for it, or for a part of it, has a place overlapping that one. That place goes along, and where it only may be there the name keeps it too, so (a) stays. Giving and writing lose every name that may be the object, which keeps (d). A lift needs no mark there or above, so by (c) nobody else holds the object. A read of a hole answers a lost name, so setting something down in a hole revives none. A join is a union with lost winning, so each fact stays true of the path taken. A use is then right by (d), and handing a whole value on is right by (b).

### The modules that hold it

Each sentence of the rule is here for a module that answers wrong, or is never settled, without it, and 24 is one that must be accepted. These are the forged proposals of stage 1.

`A(x, y, n)` is a row of two slots for rows and a number, `B(x, n)` one of a slot and a number, `.0` and `.1` the slots, `.v` the number, `_` a filler. `into x` is the proposed write. All is stated owned save where a module says otherwise; `i`, `j` and `b` are not known, and `t1` is `A(_, _, 11)`.

**1. What is known goes along.** Refused: `d.0` is lost. Control: `m` into `d`.

```text
t2 = A(t1, _, 12);  t3 = A(_, t2, 13);  d = t3.1;  c = d.0
n = A(c, _, 14) into t3                 -- c is lifted out of d; d stands by itself
m = A(_, _, 15) into d.0
n.0.v                                   -- 15, where 11 is right
```

**2. What only may lie there also stays.** Refused: `c` is marked. Control: nothing put in the box.

```text
t2 = A(t1, _, 12);  l = List(_, t2);  Box.set(l[i].0)
x = l[j];  c = x.0;  y = A(x, _, 13)
m = A(_, _, 14) into c                  -- where i is j, the box holds c
Box.get().v
```

**3. One act after another.** Refused: `t1` is set apart already. Control: `List(t1, t2)`, two objects.

```text
l = List(t1, t1)
n = A(_, _, 13) into l[0]
l[1].v
```

**4. A root made again is set aside.** Refused: `q` stands under an earlier round's. Control: the loop hands `_` back for `q`.

```text
k(A(_, t1, 12), _)
k(p owned, q lent):
  c = p.1;  n = A(_, _, 13) into p
  b ? (m = A(_, _, 16) into q;  Box.get().v)
    : (Box.set(c);  k(A(_, A(_, _, 14), 15), c))
```

**5. A kept slot is shown by its read.** Refused: slot 1 is not shown kept. Control: `c` in place of `p`.

```text
t2 = A(_, t1, 12);  c = t2.1;  b ? k(c) : k(_)
k(p lent):
  n = A(_, p, 13) into t2, slot 1 kept
  n.1                                   -- where b is false, a filler is right
```

**6. A kept number is shown so too.** Refused: the number is not shown kept. Control: `t1.v` stored in place of 13.

```text
n = A(_, _, 13) into t1, the number kept
n.v                                     -- 11, where 13 is right
```

**7. A lost name never comes back.** Refused: `y` is lost. Control: indexes 0 and 1.

```text
l = List(t1, t2);  x = l[i];  y = l[j]
n = A(_, _, 13) into x                  -- a hole at l[i]
m = ListSet(l, i, n)                    -- the hole is filled
y.v
```

**8. A lift needs one sure place.** Refused: `p` stands at two. Control: `t2` on both edges. Were the act done at each place in turn, `p` moved from `t2` first would send `q` to `y.0.1`.

```text
t2 = A(_, t1, 12);  c = t2.1;  q = t2.1;  b ? k(t2) : k(c)
k(p lent):
  y = A(p, _, 13)
  m = A(_, _, 14) into q
  y.0.v                                 -- where p was c, 14 for 11
```

**9. A lift needs no mark.** Refused: `t1` is marked. Control: `t1` not in the list.

```text
l = List(t1), stated shared
n = A(_, _, 12) into t1
l[0].v
```

**10. What is handed on is whole.** Refused: `t2` has a hole. Control: `n` handed back.

```text
t2 = A(t1, _, 12)
n = A(_, _, 13) into t1
return t2
```

**11. Nothing lent is lifted.** Refused: `p` is lent. Control: `p` owned, and `t1` read no more.

```text
f(p lent):  n = A(_, _, 12) into p
f(t1);  t1.v
```

**12. A shared slot answers something shared.** Slot 1 is shared. Refused: `c` is at no sure place. Control: slot 1 owned, and `n.v` read last.

```text
t2 = A(_, t1, 12);  c = t2.1
n = A(_, _, 13) into c
t1.v
```

**13. A slot of a constructor not known, read.** Slot 1 is shared under `A` alone, and no test says what `t2` is. The module, the refusal and the control of 12.

**14. A slot of a constructor not known, stored in.** Slot 0 is shared under `A` alone, and `T` is `A` or `B`, computed. Refused: `t1` is marked. Control: `T(_, _, 12)`.

```text
t2 = T(t1, _, 12)
where t2 is an A:
  c = t2.0;  n = A(_, _, 13) into t1
  c.v
```

**15. A read of a constructor not known marks nothing.** Slot 0 is shared under `A` alone; `f`'s result is stated shared. Refused: what `f` hands back may stand under `p`, which is lent. Control: `f` reads `p.0.v` and hands back nothing.

```text
f(p lent):  return p.0
t2 = B(t1, 12);  c = f(t2)
n = A(_, _, 13) into t1
c.v
```

**16. A kept slot stated otherwise is marked.** Slot 0 is shared under `A` alone. Refused: `n.0` is marked. Control: slot 0 owned under both, and `m.v` read last.

```text
t2 = A(t1, _, 12);  c = t2.0
n = B(c, 13) into t2, slot 0 kept
where n is a B:
  m = A(_, _, 14) into n.0
  t1.v
```

**17. A kept tag is shown by a test.** Refused: the tag is not shown kept. Control: the tag written.

```text
n = B(_, 12) into t1, the tag kept
is n a B?
```

**18. No constant is written.** `C` is a constant row, and the box holds it. Refused: `c` may be a constant. Control: `t1` in place of `C`.

```text
t2 = A(C, _, 12);  c = t2.0
n = A(_, _, 13) into c
Box.get().v
```

**19. A list operation loses its list.** Refused: `l` is lost. Control: `m[0]` read last.

```text
l = List(t1)
m = ListSet(l, 0, _), written in place
l[0].v
```

**20. The head of a list may be any element read.** Refused: `y` is lost. Control: `y = l[1]`.

```text
l = List(t1, t2);  y = l[i];  h = l[0]
r = ListRest(l, 1)
n = A(_, _, 13) into h
y.v                                     -- where i is 0, y is h's object
```

**21. An accessor answers as a read does.** Slot 1 is shared. Refused: `c` is at no sure place. Control: slot 1 owned, and `n.v` read last.

```text
f(p lent) = p.1
t2 = A(_, t1, 12);  c = f(t2)
n = A(_, _, 13) into c
t1.v
```

**22. A place that travels is cut.** Slot 0 is shared, slot 1 owned. The judgment ends, and accepts; without the cut it marks `n.1`, `n.1.1`, `n.1.1.1` and never ends.

```text
k(p lent):  n = A(_, p, 11);  m = A(p, _, 12);  k(n)
```

**23. `…` takes in the place it is cut at.** Refused: `x` is marked, or may be. Control: nothing put in the box.

```text
t2 = A(_, t1, 12);  t3 = A(t2, _, 20);  t4 = A(t3, _, 21);  t5 = A(t4, _, 22)
Box.set(t1)                             -- a mark at t5.0.0.0.1
k(_)                                    -- cut to t5.0.0.0…
k(p lent):
  x = t5.0.0.0;  y = x.1
  n = A(_, _, 13) into x
  m = A(_, _, 14) into y
  Box.get().v                           -- 14, where 11 is right
```

**24. A name goes only where the walk goes.** Accepted: `p` stands at `t3` or down its slot 1, never at `t3.0`. Were `t3` cut to `t3…` as soon as `p` gains a place below it, `p` would be lost. Control: `c = t3.1`, refused: `p` is lost.

```text
t2 = B(_, 12);  t3 = A(t1, t2, 13);  c = t3.0
k(t3)
k(p lent):
  p is an A ? k(p.1)
    : (n = A(_, _, 14) into c;  p.v)      -- 12; under the control 14, where 12 is right
```

## Three cases, node by node

**A list read at two indexes.** `l` is owned; `i` and `j` are parameters.

| Node | Names | Holes |
| --- | --- | --- |
| `x = l[i]` | `x` at `l[i]` | |
| `y = l[j]` | `y` at `l[j]` | |
| `v = x.v`, a number | | |
| `n = A(_, _, v)` written into `x` | `x` and `y` lost, `n` a root | `l[i]` |
| `y.v` | **refused**: `y` is lost, and the write is what lost it | |

- **Control**: with `y.v` read before the write, nothing uses `y` after it, and the write stands. With indexes `0` and `1` they do not overlap, and it stands too.
- **Then `m = ListSet(l, i, n)`** fills the hole, and `m` is whole. `y` stays lost. At `j` in place of `i` the hole stays, and `m` is refused where it is next handed on whole: it may still hold the element that was written.
- **In a loop that keeps `x` for a later round**: the next round binds `i` again, so what is kept stands at `l[?]`. An update at the new index leaves it at `m[?]` or by itself. A write into any element of `m` then loses it.

**A loop walking down a tree, then an insert.** `t` is owned; `p` is the loop's lent parameter; slot 2 is the child.

| Node | Names |
| --- | --- |
| enter with `p := t` | `p` at `t` |
| `c = p.2` | `c` at `t.2` |
| back with `p := c` | `p` at `t` or below it |
| the rounds again | `c` below `t`; once a place is cut, nothing more is added |
| leave; `insert(t)`, stated owned there | `t`, `p` and `c` lost |

- The insert takes the tree, since nothing uses `p` after it. **Control**: a read of `p` after the insert is refused.

A loop that takes a list of links apart and builds it reversed is the same rule owned: `next = t.1`, then `Link(acc)` written into `t` leaves `next` by itself, and the next round takes both.

**A list lent while one of its elements is away.** `Map/insert` once gave a branch's twig to its own recursive call, and in one arm read the first key of the whole list before putting anything back. The hole at `[i]` refuses that: the callee owned the twig and may have written into it. `453f3d654` tests the twig before the descent, so the list is read whole while nothing is out of it. `Map/remove` gives the twig too, and updates the list at that index before it reads it.

## Where it stands, what it is handed, what it answers

- **It runs in `rebuild_in_place`**, after the reuse versions are copied and before any write is placed. A placed `Rebuilt` no longer names the values its kept slots were built of, so it could not be held to them. It is before `bound_frames`, whose lifted continuations capture values.
- **It is handed** the module, what is stated, and the proposed writes (`InPlace`).
- **It answers** the writes that stand, and each refusal: the node, the act, the place, and what was weakened.

**What the search starts from**: every parameter lent, every result owned or an accessor's, every construction owned, no slot shared, and for each construction the values it may be written into, those that keep most slots first. An escaping function's parameters and those entered from outside start shared.

**What a refusal does.** It weakens one statement, by one step:

| Refused because | It weakens |
| --- | --- |
| a name is lost, or is not whole | the slot between it and what was taken, to shared, where it is one nothing takes apart, by `payload_slots`; else each lift carried by the loss or the hole |
| it is lent: it stands under a lent parameter, itself or read out of | that parameter: from lent to owned, from owned to lent for good, then to shared |
| a lift finds it surely shared, marked, or set apart already | what asked for the lift |
| a lift finds it at no one sure place | the continuation's lent parameter that joined the places, to owned; else what asked |
| it is given with a mark below it | the slot the mark carries, to shared; else what asked |
| a write stores what cannot be handed over | the answer, to shared; and only then the write |
| a write may meet a constant, or a slot is not shown kept | the write, and the construction's next value is proposed |
| an accessor's value is not bound by the read stated | that result, to owned |

What asks for a lift is a write, or what is stated owned: the parameter an argument goes to, the result handed back, the list built, or the construction. Where a construction stores in a slot that nothing takes apart, it is the slot that asks. To weaken a lift is to weaken what asked for it. So each refusal names something that is not yet at its last step.

**It ends.** With everything shared and no write there is no lift and no lent parameter, so no name is lost, no hole is made, and nothing is refused.

**A function is judged again only where something it reads was weakened**: its own statements, those of the functions it calls, and those of the slots it reads or writes. All the refusals of one judgment weaken at once, and none twice in it. A refused lift still makes its hole, so what it goes on to break names that same lift. What is believed is each function's last judgment, which refused nothing and after which nothing it reads was weakened. So the order decides only how much is weakened, and never whether the answer is sound. Functions are taken in the module's order, so a module compiles alike each time. A statement weakens at most three times and a write once, and a function is judged once and at most once more for each weakening of something it reads.

**Rejected.** *Stopping the compile*, as `verify` does: a gap in precision would refuse a correct program whose author has no way round it. *Dropping every write of the module*: one gap would make each update of a list copy it whole, everywhere in the program. *Dropping only a write the refusal names*: a hole a call made names none.

### How the search chooses which functions to copy

A function some calls hand a value nothing else holds, and others a shared one, is copied, one version for each. The search decides which. Before any copy is made it keeps one set of statements for each version of every function, and every call starts at the reusing version. A refusal that would weaken a parameter of that version for a call's sake sends that call to the base version instead. The functions reached both ways are copied, within the limits of today. The statements then carry over to the copies, and the search for writes starts from them, so a module is not searched twice from the beginning.

### What a reader is told

A refused write is a copy, and an answer that stays right. So nothing stops, and the place that says what a function rebuilds says what it could not.

| Report | Today | Changes to |
| --- | --- | --- |
| `wonder --name <PATH> --footprint`, a row | four fields, the last the values the function's bodies rebuild in place | a fifth: the constructions and list updates that had a value to be written into and stayed copies, `-` where the function has no body of its own |
| the same, below the rows | nothing | a blank line, then a line for each of those: the function; the construction and the value, by the names `--stage cps-optm` prints; and what refused it |
| `wonder --stage cps-optm` | a write that stands reads ` with ~x` or `List/overwrite` | the same; a refused one reads as the construction or the `List/set` it is |
| `run`, `build`, `check` | nothing | nothing. [A lint is an exact finding](../../design/tooling/a-lint-is-an-exact-finding-read-off-the-compilation.md) whose remedy is a change to the program, and this is a cost whose remedy is the compiler's |

For the first program above, the line reads:

```text
probe	fresh into r	u still holds r, and is read after
```

The refusals are kept by the CPS module, by function, as it keeps its heap twins, and `survey.rs` reads them where it counts rebuilds. `documentation/usage.md` changes with them, in the table of `wonder`'s views and in the paragraph on `--footprint`.

## Stages

The branch leaves the compiler whole after each stage, and lands once, after the fifth.

1. **The table.** `node_sites` becomes the two tables above, one `match` each and no catch-all arm, read by the analysis and the judgment both. `ImmediateGet` becomes a use, which is the finding "Reading the number a bare immediate carries counts as consuming the value"; its entry goes. Check: that entry's own.
2. **The judgment, over today's analysis.** What is stated is read off `Facts`, and weakened where it is refused. Check, in this order:
   - The forged proposals, written before the judgment: the 24 of [The modules that hold it](#the-modules-that-hold-it), each refused as it says beside its control accepted, modules 22 and 24 instead accepted. Then one for each row of the table of faults, and one each for a value stored into itself, a mark below and a mark above what a jump lifts, a tuple's field, a value a closure captured, and a call's result entering an owned parameter.
   - The first program above prints 290002.
   - With everything stated shared and no write proposed, nothing is refused over the programs.
   - No write of the library's tests or the programs is refused.
   - In a scratch tree, each fault's fix is taken out of `sharing.rs`. These tests of `codegen/rebuild` fail there without the judgment, and pass with it:

   | Fault, of `453f3d654` | Test |
   | --- | --- |
   | a part held under another name | `a_part_held_under_another_name_reads_as_it_was`, `a_write_lands_only_where_no_name_of_what_it_writes_is_read_again`, `a_grandchild_handed_on_beside_the_child_is_as_it_was_after_the_child_is_written`, `an_element_an_earlier_round_read_is_as_it_was_after_an_update_at_a_later_index` |
   | its holder read or handed on | `a_tree_read_whole_is_as_it_was_after_a_value_is_built_past_its_child`, `a_child_named_no_more_is_not_written_once_its_tree_is_stored`, `a_new_root_over_a_tree_is_not_built_in_the_trees_child` |
   | a second read of an element | `an_element_named_no_more_is_not_written_while_another_index_names_it` |

3. **Small modules drawn at random.** `drawn.rs`, among the judgment's tests, draws small CPS modules, and runs each twice in a small interpreter, once writing in place and once copying: the two answer alike. It draws tuples, closures, cells, calls, loops, recursive functions, constant lists and every list operation. A fixed set runs in the suite. Check: it finds a wrong answer with each of three faults put in the judgment by hand; and a written module holds the fault that takes thousands of draws. [A property is tested one way](../301-a-property-is-tested-one-way.md) would later gather it. It does not replace the modules above: a draw seldom reaches several of the 24.
4. **The search takes the analysis's place.** It proposes the writes; then it chooses the copies; then its second run starts from the statements of the first; then what it lets go is deleted. Check:
   - As many writes as before in every program and in the library, or each one lost is named and accepted by the user.
   - The findings "Comparing a number read out of a part counts as writing the part" and "Reading a value through a recursive function before it is rebuilt copies it", each by its own check; their entries go.
   - `a_shared_payload_shares_its_slot_and_a_shared_child_its_construction` passes as it is written. Five tests of `rebuild` that expect a copy where a write is safe are restated, each shown to the user.
   - The pass takes at most twice the time it took before on `programs/toml_round_trip.crs`, or the user decides on the figure.
5. **[What a reader is told](#what-a-reader-is-told).** Check: a test of `--footprint` over a module with one write refused reads its count and its line; beside it, one with none reads 0 and no line.

## What it lets go

What is bought is not size: a fault of this kind costs a copy, and no longer an answer. With stage 4 these go:

- **The ways a name arises**: `read_again`, `held_until`, `may_read_one_slot`, `part_kept_after`, `reached_from_its_holder`, `holder`, `outlived_by_a_part`, `parts`, `held_past`, `may_keep`, `reads_where_handed`, `writable_fields`, `with_fields`, `handed_beside_an_owner`, `consumed_under`, `rebuilt_under`, `named_with`, `transfers`, `overwrites`.
- **Touching and reaching**: `Touches`, `Touched`, `Past`, `touches`, `reaches` and its three kin, `point_reaches` and its kin, `reached`, `home`, `may_bind_again_to_itself`, `returns_without_rebinding`.
- **Sharing as a fixpoint**: `Shared`, `Key`, `Facts::solve`, `sources`, `handed_dead`, `arg_dead`, `stored_values`, `shared_by`, `held_lists`.
- **Borrowing**: `borrowed`, `must_own`, `consumed`, `consumes`, `read_values`, `rows_built_by_region` and the two that list receivers.
- **Choosing the copies**: `routes`, `route`, and the solving of both versions together.

**What stays**: `aggregates`, `constant_tags`, `guard`, `clear_of_constants` and `written`, which the judgment reads; and `payload_slots`, the accessors, `Facts::rebuilds` and `Facts::writes`, which only choose what to propose or to weaken, their conditions on sharing gone.

**What a failure costs:**

| Fails at | What is left |
| --- | --- |
| Stage 1 | Today's analysis |
| Stage 2 or 3 | The table, which stands alone |
| Stage 4 | The judgment over today's analysis: a fault costs a copy, and never an answer |

## Open


- **An index handed on by a jump.** `[i]` read before a jump and written at `[i']` after it do not match, though they are one number. This refuses, and writes nothing wrong. `Map/insert` hands none on, and no program met needs it: a refusal that names it asks for steps to follow a jump as names do.
- **What it costs to compile.** The state is a function's names by their places, joined at each continuation, and the depth of the cut moves it. Settled by stage 4's figures.

## Left as they are

- Two elements exchanged through their indexes copy the list, unless they are no objects.
- What `ListMap` answers is shared.
- A list holding something shared is shared. So the answer of an update over a shared list is shared, though the list itself is new, and each later update copies it again. The word it lacks is "owned, its elements shared", which is what a shared slot says for a row. It is added when a program is shown to pay for it.

[A list's update writes in place, and an older version remembers the difference](103-a-lists-update-writes-in-place-and-an-older-version-remembers-the-difference.md) comes after this and answers for lists. It restates the rows of `ListSet` and `ListSettle`, since a version keeps reading through the storage it handed on.

## How peers answer it

- **Futhark** recomputes aliases and checks consumption over its core language after each pass, by default, and calls a failure a compiler bug ([Pipeline.hs](https://github.com/diku-dk/futhark/blob/master/src/Futhark/Pipeline.hs), [TypeCheck.hs](https://github.com/diku-dk/futhark/blob/master/src/Futhark/IR/TypeCheck.hs)).
- **Swift** gives each value of its intermediate language an ownership kind, and its verifier holds every use to it ([Ownership.md](https://github.com/swiftlang/swift/blob/main/docs/SIL/Ownership.md)).
- **Rust's Polonius** follows which loans a name may hold, and refuses what invalidates a live one ([its rules](https://rust-lang.github.io/polonius/rules/loans.html)). A lent parameter's set of places is that.
- **MLIR** decides bufferization in place by one analysis that is believed ([its documentation](https://mlir.llvm.org/docs/Bufferization/)), as Curios does today.
- **Borrow inference** is the search's nearest kin. Lean 4 starts every parameter borrowed and marks owned what must be, to a fixpoint ([InferBorrow.lean](https://github.com/leanprover/lean4/blob/master/src/Lean/Compiler/LCNF/InferBorrow.lean)). "Fully-Automatic Type Inference for Borrows with Lifetimes" (OOPSLA 2026, [doi 10.1145/3798221](https://doi.org/10.1145/3798221); only its abstract was read) puts a reference count in where inference fails. Curios keeps no count, so it copies.

## Rejected

- **A shorter cut for a lent parameter**, `t` becoming `t…` as soon as the parameter gains a place below `t`. A loop then settles in fewer rounds, and a name keeps fewer places. It refuses writes that are right: a loop that walks down one child, then a write into the other child, then a read of where the walk stopped. If stage 4 finds the places too many, a lower depth is tried first.
- **A cut at one step.** It refuses writes that are right: over small modules drawn at random, 27 verdicts were refused by it alone and none accepted by it alone, against a cut at three.
- **`dup` and `drop`**, as Perceus and Lean place them. They keep a count, and Curios keeps none, so a `dup` could only mean "shared from here on", which a statement says without a node.
- **A count at run time.** [A value costs when it is kept, not when it is named](../../design/compilation/a-value-costs-when-it-is-kept-not-when-it-is-named.md) rejects it: on a collected heap a count frees nothing, and one too low corrupts a shared value.
- **A check at run time alone**, a written value marked dead and a read of it stopping the run. It says what one run did. `a_program_answers_alike_rebuilding_in_place_or_not` already runs the corpus both ways, and it passed while the faults above stood.
- **Starting the search with continuations' parameters owned.** It lost 16 of the 65 writes of the 32 programs.
- **Starting a slot as shared because its constructor is not known where it is built.** It refused 124 of the library's 173 writes, all of them right.
- **Keeping today's analysis beside the search**, to choose the copies. It keeps most of the code this work deletes, and leaves the 32 programs 67 writes where the search's choice gives 82.
- **One more rule for each way found.** Six were, and the next is a wrong answer again.

## Verification and retirement

The judgment's modules, the faults and the modules drawn at random stay as tests. `curios-cps`'s decision "A construction beside a dying value of its row is rebuilt in place" is rewritten to state the rule as stage 4 lands, and `verify_rebuilds`' sentence on what the tests hold is corrected with stage 2. This file is then deleted.
