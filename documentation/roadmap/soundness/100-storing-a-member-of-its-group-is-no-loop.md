# Storing a member of its group is no loop

[Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md) decides a group by the calls its members make, "a call is read off a path", and it unfolds in a type what it finds to terminate. A field that names a member of its group is read as making every call that member's parts make, though what a field holds is called only where it is read. So a group in which nothing calls itself is kept folded, where the same group with the field written out by eta is accepted. Two witnesses, one the other's superclass and read off it, are such a group, so a `Cmp` beneath its `Ord` has no law proved, and the second stage of [A concept holds its operations, and its laws are a concept over it](../prelude/100-a-concept-holds-its-operations-and-its-laws-are-a-concept-over-it.md) waits on this. Its design is drawn, and its next step is stage 1.

## What is wrong today

- **A field that names a member makes every call the member does.** Neither function below reaches itself, and `read` is refused as a `type mismatch` where `` `less` is kept folded: its recursion does not descend, so no type unfolds it ``:

  ```text
  pub struct Less: pub Type { lt: (Nat) -> Bool }
  pub struct Order: pub Type { less: Less, ord: (Nat) -> Nat }

  pub let less: Less = Less { lt = (n) => order.ord(n) == 0 }
  and order: Order = Order { less = less, ord = (n) => n };

  pub let read(n: Nat) -> Eq()(less.lt(n), order.ord(n) == 0) => Eq/refl();
  ```

- **Two witnesses are the same pair.** Where `Order` holds `Less` as a superclass, resolution fills that slot with the group's own member. `satisfy Less(T) { lt(a, b) => Ordering/is_lt(Order/ord(a, b)) } and Order(T) { .. }` is kept folded over a structure of one `Nat`, over a recursive type, over a container under a premise, and over a type nested through that container, whether the recursion goes through `ord` or through the superclass's own method.

- **The verdict follows a spelling.** The pair is accepted with the slot written out as the record it is by eta, `less = Less { lt = (n) => less.lt(n) }`. A field that names a function of the group is the same: over `struct Fun: Type { go: (Nat) -> Nat, size: Nat }`, `fun` is kept folded with `go = go` and accepted with `go = (n) => go(n)`, where `go(_) => fun.size`; and so for a function of none, `go = go` and `go = () => go()`.

- **A definition held at a field is copied once for each route to it.** A field holding a definition applied to all its leading lambdas take holds that definition's parts, its own held parts among them (`record`, `curios-analysis/src/totality/part.rs`). Over a chain in which each definition answers a record holding the next one at two fields, the source grows by two declarations a level and the parts double, against [Every stage but reduction costs the graph it is handed](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md): `curios check -` takes 1.0, 3.7 and 14.3 seconds at depths 10, 11 and 12 (one run of each, at `e335bfd14`, on a busy machine). A member read as its parts doubles alike.

- **A part that states nothing is not filed, and a call that reaches it is read as a call of the leading lambdas alone.** It is a proof of `False`, the board's open `totality` ticket of 2026-11-30, which owns its status. A part states nothing where its applications outgrow `APPLICATIONS_LIMIT`, and both readers of a filed summary, `handed` and `handed_within` (`curios-analysis/src/totality/grade.rs`), take a field with no filed part for one the leading lambdas filled. What this specification adds is read through both.

## Known

- The loop is made of two readings of `part_calls` (`curios-analysis/src/totality/part.rs`). A member named bare reaches no field lambda, so the record it names escapes, and each of its parts is called at arguments nothing is known of. A call that follows a field out of a member calls that member's leading lambdas as well, which answer its record. So `less.lt` calls `order`, whose record names `less`, whose `lt` is then called at anything.
- Both checkers run this analysis, each through its own driver, so a loop it admits is admitted by both. The elaborator finds a group's calls by a walk of its own, and the certifier takes them from what it types ([`curios-cert`'s README](../../../curios-cert/README.md#a-groups-calls-are-the-ones-the-certifier-types)).
- **These loop**, and each is refused today:
  - through the slot, `less.lt` being `(n) => order.less.lt(n)`, whether the slot is applied, named, bound by a `let`, or read off a binder `order` is applied to;
  - through another field of the holder, `less.lt` being `(n) => order.ord(n) == 0` and `order.ord` being `(n) => coded(less.lt(n))`;
  - through a function the holder is handed to, which applies the slot or hands it on;
  - through a holder of the holder, a function that answers the holder, and a holder and a member that take parameters;
  - and where the holder's answer answers what it stores and that reads the holder back: with `fun(k)` answering `Fun { go = (n) => n, size = holder(k).tag + 1 }` and `holder(k)` answering `(fun = fun(k), tag = k)`, strict evaluation of either never ends, though no function calls itself. With no parameter, erasure refuses it as an `evaluation cycle`.
- A witness's resolution cannot write GHC's loop ([Concepts resolve with global coherence](../../design/surface/concepts-resolve-with-global-coherence.md)); a record written by hand can.
- **A prototype of the rule below, in both checkers,** was put in a scratch copy at `e335bfd14` beside this tree's compiler. Of 25 programs, 10 that end and 15 that loop, today's compiler answers 6 wrongly, each one that ends, and the prototype none. Of the ten witness programs, six pairs that end and four loops, today's keeps the six folded, and the prototype accepts them and refuses the four. Twenty closed terms at `False`, each a recursion through a callback or an argument a stored member reaches, are refused by both compilers, and by totality. The five images of `/sys` and `/std` the prototype made are byte for byte today's. With a field's parts bounded, the chain of held definitions checks in 0.1 seconds at depth 20, and a chain of stored members in 0.6.
- **Each piece of the rule is needed.** Left out of the prototype one at a time, each lets in a program it should refuse: the call of a stored member's leading lambdas where the record is answered lets in the circle above with a parameter; handing on what the holder hands at its own place, four of the twenty; a stored member's other arguments read where the record is answered, two; and a stored part's own parameter counted as used otherwise where it stands at another place in the member, two, whose callback stands where no other parameter of the group does, since a place is read across the whole group.
- The prototype's certifier records a stored field's calls where typing consumes a mark, so a mark that is missed records none. The design below leaves no such way to record nothing.

## Decided

- **A field that names a member of its group holds that member's parts**, as a field holding a definition applied to what its leading lambdas take holds the definition's. The member may be applied to its own arguments, and fields may be projected after them. The holder has a part for each part of the member under those fields, at the field's path followed by the rest of the part's, taking the holder's parameters and then the part's own; its call is the member's part called with the field's arguments and its own. Where the field applies the member to fewer lists of arguments than its leading lambdas take, a function of none's empty list among them, the holder has one part, the member applied to the rest, whose answer escapes.
- **Answering the record calls the stored member's leading lambdas and nothing else of it**, where the field fills them, since strict evaluation answers what the record holds. It is what GHC's superclass invariant asks of a superclass slot filled by a call of a dictionary function.
- **This accepts what the field written out by eta is accepted as, less what its answer adds.** The parts are those of the eta expansion and make the same calls, so a loop this admits is one its expansion admits today, and the one way a stored member runs that its expansion does not, as the record is answered, is a call of its own.
- **An argument the field hands the member is handed on or read where the record is answered.** A parameter of the holder at its own place in the member is handed on by every part the field makes, and any other argument is read as it stands where the record is answered, as a held definition's is. A parameter of a stored part's own is handed on where it stands at the same place in the member, and is otherwise used otherwise.
- **A holder's parts are made once those of the members its fields name are**, so one that names a member that names it back, by any field, is read as it is today. Nothing is lost by it: each of those fields calls the leading lambdas it names, so the circle is one of leading lambdas, which must descend on its own.
- **A field holds at most 64 parts**, of a member or of a definition. Past it, what the field holds is read as any term, so the parts of a group grow with what is written and not with its routes.
- **A stored field's calls are recorded where its check ends, always.** The certifier's typing leaves out the call the field's own path would make and records its arguments' calls, and the check of the field then records what it stores. Where the typing does not recognize the field, it records today's escape as well, so a mark missed refuses more and never less.
- **A definition that files anything files all its parts**, those that state nothing among them, as the decision already has each definition publish a summary "for each of its parts".

**Rejected.**

- **What a field holds read by reference**: each record keeps a link from a field to what it holds, a path continues at the target, and nothing is copied, so there is no bound. The calls of a group are then found through links whose matrices are graded after some of the calls that follow them, and a record that escapes needs a row of its own for all it applies beside its parts, the "two views of one fact" the totality decision rejects. It changes every reader of the trusted base's summary and the stored format, for records no program has.
- **The elaborator filling such a slot written out by eta**: a term no source wrote, which the totality decision rejects, in which a record written by hand stays refused and the certifier reads a spelling it did not need.
- **A stored member charged to whatever reads the field**, so the record's answer calls nothing: it admits the circle above.
- **Only a field that fills the member's leading lambdas**, leaving a stored function refused: the verdict still follows a spelling.
- **No bound**, and **a bound on a group's parts together**: the first doubles at each level, and the second makes the reading of one field depend on fields beside it.

## What peers do

- [GHC](https://ghc-compiler-notes.readthedocs.io/en/latest/notes/compiler/typecheck/TcInstDcls.hs.html) keeps a superclass invariant, "in every class dictionary, every superclass dictionary field is non-bottom", and fills a superclass from an argument, from a superclass of a smaller dictionary, or by a call of a dictionary function, which "always returns a dictionary constructor". To adopt: a stored dictionary is answered when its holder is. To avoid: the invariant is kept by restricting how a constraint is solved, by the size of a type, where a call graph here answers for any record.
- [Agda](https://agda.readthedocs.io/en/v2.7.0/language/record-types.html) reads a record defined by copatterns observation by observation, and lets a record's constructor be marked `INLINE` "to assist the termination checker", which turns a right-hand side built with it into copattern clauses. To adopt: a record read by its observations. To avoid: a verdict a writer buys with a pragma.
- In [Lean 4](https://leanprover-community.github.io/archive/stream/270676-lean4/topic/mutually.20recursive.20instances.html), instances that need each other are written as functions first and wrapped after, since the class around a function hides its recursion. To avoid: leaving the writer to restate a program the checker cannot read.

## Stages

1. **A definition files all its parts.** The summary of a definition that files anything holds every part, and the open ticket turns to fixed, its witnesses refused by both checkers. Check: both witnesses on the board, with each reader held by a test under one name in both checkers and, for each, a control of 64 applications, refused before and after; and each declaration of `/std` keeps its verdict.
2. **What a field holds is bounded.** A definition of more than 64 parts is held as any term. Check: a sample of a definition's parts, over the chain above at depths 8, 16, 32 and 64, grows no faster than its depth, and the chain is accepted at each; and each declaration of `/std` keeps its verdict.
3. **A group's parts say what each field holds.** `group_parts` answers one structure, the parts beside what each field holds, and the certifier asks it what a field holds in place of reading the field again. It moves no verdict. Check: the suites that read a group's parts pass, and the images of `/sys` and `/std` are byte for byte what they were.
4. **A field that names a member holds its parts**, in the shared walk and in the certifier, with the order, the bound and the recording stated above. Check: one test under one name in both checkers for each program above, the records, functions, functions of none, applied members and witness pairs accepted, in both spellings where there are two, and each loop refused; each of the twenty terms at `False` a held attack, refused; each piece of the rule mutation-checked, by the program it lets in; a sample of a member's parts over a chain of stored members growing no faster than its depth; and the images of `/sys` and `/std` byte for byte what they were, or each declaration that moves named and argued.

## Verification and retirement

Retired once both checkers accept each pair above, its field written either way, and refuse each loop; the board shows its ticket fixed; and each stage's check holds. The totality decision is restated where it reads a member named at a field, what a held definition's parts are and what is rejected. The certifier's decision on a group's calls is restated for a field that names a member, and the rustdoc of `curios-analysis`' `totality::part` for what a field holds. The second stage of the specification that waits on this one is then ready, which it states.
