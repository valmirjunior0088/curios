# A declaration is read in a value as a type parameter is

**Not refined yet.** This specification reserves a rule under which a type may state facts about the values of itself that it holds, a count, a sum or a bound, without a container written for the purpose. It is not an implementation plan: its next step is the investigation under *Refinement*, which decides whether it is worth doing and whether it is sound.

## What is missing

**A type may not say of its own children what a container may say of them.** With an author's own function, `total` adding up a number each child carries:

```crs
def total(@T: Type, l: List({m: Nat, kid: T})) -> Nat =>
    match l | [] => 0 | [k, ..rest] => total(@T, rest) + k.m end;

induct Tree: pub Type
| node(kids: List({m: Nat, kid: Tree}), @ok: Eq()(total(kids), 9))
end
```

This is refused as not strictly positive. The same facts through a structure that takes the type as a parameter are accepted:

```crs
struct Box(T: Type): pub Type { kids: List({m: Nat, kid: T}), @ok: Eq()(total(kids), 9) }

induct Tree: pub Type
| node(b: Box(Tree))
end
```

So it is with a list's length and with an author's own count, stated by `Eq()` or by `Holds`: refused written directly, accepted through a container. The analysis reads past a type parameter inside a datum, since no value of a data type depends on which type the parameter is, and reads a declaration there at `Mixed`, since a datum may take apart a value of it ([Strict positivity, modulo polarity](../../design/theory/strict-positivity-modulo-polarity.md)).

**A family indexed so has no way out.** A tree that carries its size in its type is refused directly, and through a container over `X` as well:

```crs
def total(@X: (Nat) -> Type, l: List({m: Nat, kid: X(m)})) -> Nat =>
    match l | [] => 0 | [k, ..rest] => total(@X, rest) + k.m end;

induct Rose: (n: Nat) -> pub Type
| node(kids: List({m: Nat, kid: Rose(m)})): (total(@Rose, kids))
end
```

Of the values tried at that index, the list's length alone gets through a container.

**A type only named in a value is refused too.** A structure generic in its container reads the length through a concept, and the type stands in the witness as an argument alone:

```crs
concept Long(S: Type): Type { length: (S) -> Nat }

satisfy (@T: Type) -> Long(List(T)) { length(l) => List/length(l) }

struct Sized(S: Type, n: Nat, use Long(S)): pub Type { held: S, @exact: Holds(Long/length(held) == n) }

induct Tree: Type
| leaf()
| branch(kids: Sized(List(Tree), 2))
end
```

This is refused as not strictly positive, and still is where the witness's function answers `0` and reads nothing. A structure over the element, `Listed(T: Type, n: Nat)` holding a `List(T)`, is accepted at `Tree`. It was accepted until a decided bound became an equation: the bound was the head of a `match` no arm read, and is an index now.

## What it may rest on

**No field of a declaration takes a value of that declaration apart.** The certifier refuses an item whose fields do (`reads_itself`, `curios-cert/src/standing.rs`), and a declaration of another item that did would name this one ahead of it, which is refused for the name. If that covers every way a datum could depend on such a value, a datum written in a declaration's own fields is one that could be written for any type in its place, and the reason a type parameter is read past is the declaration's too. No proof would be asked of the author: that the function is written for any `T` is what shows it looks at none. The rule would then rest on that refusal, and on the elaborator holding no entry for a declaration whose fields it is still reading, and on nothing else: today strict positivity refuses behind them a second time, and would stop.

## Where others were caught

- **Agda** reads past an argument its analysis finds unused, for any function, and has had that finding wrong: through a function written without the argument it passes on ([agda#8564](https://github.com/agda/agda/issues/8564)), a built-in taken to ignore its argument ([agda#8565](https://github.com/agda/agda/issues/8565)), and a type copied by a module's application ([agda#8696](https://github.com/agda/agda/issues/8696)), each a proof of `False`.
- **Lean** had a family whose index was computed from the family by a function that asks whether a type is inhabited, a proof of `False` with classical choice ([lean4#2125](https://github.com/leanprover/lean4/issues/2125)).
- **Rocq** refuses a tree beside a proof about its own children, and a request to accept one has been open since 2022 ([rocq#16120](https://github.com/rocq-prover/rocq/issues/16120)).
- **Isabelle** nests a type through any constructor shown to be a bounded natural functor, so that its permission is a proof ([Traytel, Popescu and Blanchette, LICS 2012](https://www.tcs.ifi.lmu.de/mitarbeiter/jasmin-blanchette/lics2012-codat.pdf)). That answers a type former nobody can see through, which is [positivity through a type former](300-positivity-through-a-type-former.md)'s question and not this one.

## Refinement

- **Is it sound?** Whether anything but its own cases and fields lets a datum depend on a value of the declaration: a hypothesis that tells two types apart, as `pick: (T: Type) -> List(T)` might, whose `induct Bad(pick: (T: Type) -> List(T)): Type | c(w: List/Sized(Nat, List/length(pick(Bad(pick))))) end` a container admits already; a group of declarations each holding another; a declaration elaborated before its fields are judged; an operation of `/sys` that does not say what it reads.
- **Is it one rule?** Whether a declaration read as a parameter replaces what the decision says of datums, with nothing left to say of any one operation, or stands beside it.
- **What of a type computed by recursion?** `def Tup(n: Nat) -> Type => match n | 0 => {} | k + 1 => {Nat, Tup(k)} end` at a count of the children, `more: Tup(List/length(kids))`, is refused through a container as well as directly: what a recursion left folded is handed is read as part of a type (`Walk::meet`, `curios-analysis/src/positivity.rs`), even where its parameter is a number. Whether it can be read by that parameter's type, as an argument of a family is.
- **What of the family with an index?** Why a container over `X: (Nat) -> Type` is refused, and whether one rule answers both.
- **Who wants it?** Which programs, of the library, of the corpus or of a user, hold a fact about their own children and write a container for it alone, or give the fact up.
- **What ends it:** a rule that names what it relies on, with the programs above accepted and each of the peers' shapes refused, which is then a specification with its stages, or the program that shows it unsound, which goes to the decision as the reason a container is asked for. The certifier would accept more, so its landing carries a charter for [a soundness hunt](../soundness/000-charters.md).
