# Storing a member of its group is no loop

**Not refined yet, and not designed.** A group in which nothing calls itself is found to terminate though one member's record stores another, so two witnesses, one the other's superclass and read off it, have their laws proved, as a derived `Cmp` beneath its `Ord` must ([A concept holds its operations, and its laws are a concept over it](../prelude/100-a-concept-holds-its-operations-and-its-laws-are-a-concept-over-it.md)). No rule has been drawn for it. Its next step is an investigation, which asks what rule accepts what is wrongly refused below and refuses each loop below, and ends in a design or in the reason there is none.

## What is wrong today

- A group that calls nothing recursively is judged not to descend. Neither function below reaches itself, and `read` is refused as a `type mismatch` where `` `less` is kept folded: its recursion does not descend, so no type unfolds it ``:

  ```text
  pub struct Less: pub Type { lt: (Nat) -> Bool }
  pub struct Order: pub Type { less: Less, ord: (Nat) -> Nat }

  pub let less: Less = Less { lt = (n) => order.ord(n) == 0 }
  and order: Order = Order { less = less, ord = (n) => n };

  pub let read(n: Nat) -> Eq()(less.lt(n), order.ord(n) == 0) => Eq/refl();
  ```

- Two witnesses are the same pair. `satisfy Less(T) { lt(a, b) => Ordering/is_lt(Order/ord(a, b)) } and Order(T) { .. }`, where `Order` holds `Less` as a superclass, is kept folded over a structure of one `Nat` as it is over a recursive type, since resolution fills the superclass slot with the group's own member.

- The verdict follows a spelling. With the slot written out as the record it is by eta, `less = Less { lt = (n) => less.lt(n) }`, the pair is accepted.

## Known

- The loop is made of two readings of `part_calls` (`curios-analysis/src/totality/part.rs`), each stated by [Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md). A member named bare reaches no field lambda, so the record it names escapes, and each of its parts is called at arguments nothing is known of. A call that follows a field out of a member calls that member's leading lambdas as well, which answer its record. So `less.lt` calls `order`, whose record names `less`, whose `lt` is then called at anything.
- Both checkers run this analysis, each through its own driver, and unfold only what it finds to terminate, so a loop it admits is admitted by both.
- These three loop, and each is refused today as kept folded:
  - through the slot: `less.lt` is `(n) => order.less.lt(n)`;
  - through another field of the holder, which runs what it stores: `less.lt` is `(n) => order.ord(n) == 0`, and `order.ord` is `(n) => coded(less.lt(n))`, for a `coded` that is no part of the group;
  - through a function the holder is handed to: `less.lt` is `(n) => run(order, n)`, for a `run` outside the group that is `(o, n) => o.less.lt(n)`.

## Verification and retirement

Retired once both checkers accept the pair with its slot written either way, and the two witnesses over a structure and over a recursive type, and refuse each loop, with the decision restated where the design changes it.
