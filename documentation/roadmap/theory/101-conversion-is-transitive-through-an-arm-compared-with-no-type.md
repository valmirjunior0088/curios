# Conversion is transitive through an arm compared with no type

**Not refined yet.** [Conversion is one relation in both checkers](../../design/soundness/conversion-is-one-relation-in-both-checkers.md) holds conversion transitive, and through the arms of a stuck elimination it is not once arms around them fix a record's fields: two steps are accepted and their chain is refused. An arm's body is compared with no type, at the type a lookup gives it, where the one inhabitant of that type's shape is all that decides between two neutrals; the decision argues that eta between two neutrals "decides nothing the one inhabitant of their type does not", which an arm's case equation over a field makes false. Both ways the type could direct the comparison are rejected there, so this waits on a design.

## What is wrong today

- **A chain through two arms is refused at a record.** Probed at `61842350b`, over `a`, `b` at `{Bool, Bool}` and `c` at `Bool`, under a head-less match whose guards are `a.0`, `a.1`, `b.0` and `b.1`: `Eq/refl()` is accepted at `Eq()(match c | true => a | false => a end, match c | true => (true, true) | false => a end)` and at `Eq()(match c | true => (true, true) | false => a end, match c | true => b | false => a end)`, and refused at `Eq()(match c | true => a | false => a end, match c | true => b | false => a end)`. The goal at `{Bool, Bool}` projects both sides, each projection's head is a stuck match, and the two matches are compared case by case with no type: the literal meets `a` and `b` by its eta, where no type directs it, and `a` meets `b` by its heads, the lookup's `{Bool, Bool}` having more than one inhabitant. The same holds at a nominal struct once [A record is its fields wherever an equation is read](100-a-record-is-its-fields-wherever-an-equation-is-read.md) has conversion project both sides at one.
- **The law audit has no row that shows it.** `curios`'s `tests::laws` places a seed under the arms of a stuck elimination (`contexts`), on a scrutinee that is a binder of its own, and no context fixes a field of a seed's own binders, so no row asks a chain through an arm under a field equation.

## Known

- **The two fixes the decision rejects.** *Eta at a looked-up type*: both sides projected where a lookup typed them, each projection's head compared with no type again, where the same lookup would type it and project it again without end. *Typing an arm's body at its goal*: rejected for bringing an arm's case equations into conversion "for no verdict", which the probe above shows to be one verdict at least.
- **What a design is held to.** It ends where eta at a looked-up type would pose the goal in hand again; the two checkers read it alike; and it decides nothing a typed position would decide otherwise, so a verdict does not follow whether a child was handed its type.

## What it waits on

A design that types an arm's comparison, or ends eta at a looked-up type, with each of the two rejections above weighed again against this counterexample. Its first step is that investigation: which of the two readings ends and keeps the decision's other laws, answered by a probe of each in a scratch build and the law audit run against it.
