# A reduction's budget bounds the memory it takes

A total program that both checkers accept takes the memory of the machine before its budget refuses it. [A reduction step costs what it builds](../../design/soundness/a-reduction-step-costs-what-it-builds.md) has one counter price "construction as well as transitions", "a value a reduction builds" at "its logical size", and a step is charged today by the arguments it takes. The two checkers also charge one reduction differently, and the default budget's floor names no record.

**Its next step is stage 1, a delivery nothing holds back.** Stage 2 is a design, put to the user before any of it is built. Only a crafted program shows the growth, so what stage 2 proposes is weighed on real declarations first.

## What is wrong today

Each answer below was taken at `de57b319a`.

- **A step is charged by its arguments, whatever it builds.** A β step costs a collection and a term slot for each argument (`step_apply`, `curios-cert/src/certifier/whnf.rs`, and the same formula in `curios-elab/src/reduce.rs`), and nothing for the body it opens. Over a `go(n, t)` that wraps `t` in a hundred constructors at each step, `pick(go(n, x))` is held equal to `1` by `refl` at 2,000 and at 20,000 steps, the process standing near 0.3 GB and 2.0 GB at its peak, where the same over a body of one constructor stands near 0.1 GB and 0.3 GB. At 200,000 steps it reaches a cap of 6 GB with no verdict, and no refusal for its budget comes first.
- **The certifier charges nothing for unfolding a recursive call.** The elaborator's `unfold_rec` and `unfold_rec_apply` (`curios-elab/src/reduce.rs`) each spend once, and the certifier's (`curios-cert/src/certifier/whnf.rs`) spend nothing, so one reduction costs the two checkers different amounts. The formula for a β step is written out in each reducer.
- **A loop whose value never grows takes memory too.** In Curios/Core, `((x: #NatType) => x(x))((x: #NatType) => x(x))` as the type of a definition's binder is refused, as it should be, with the process standing near 0.2 GB at a budget of a million units and 1.2 GB at ten million; the same loop as a definition's body stays near 0.13 GB at both. Each of its reducts is the size of the one before, so no value holds that memory, and it is taken before the definition is typed, where the walk asks of each binder's type whether it bears a proof (`stated_marks`, `curios-cert/src/certifier/stating.rs`).
- **What holds the memory is not known.** The value where it grows, the tables that remember each step, or terms still held: no reading tells them apart yet, and a charge for what a step builds may bound the first alone.
- **The default budget's floor names a commit and no record.** `DEFAULT_BUDGET`'s documentation (`curios-elab/src/context.rs`) sets it against 941 213 units on the elaborator and 996 964 on the certifier, taken at `dd1c5dea6`, which no record under `xbench/records/` holds.

## Stage 1: one charge for a step

The charge for a β step and for unfolding a recursive call is stated once, in `curios-core`'s `cost`, and the elaborator's reducer, the certifier's and the closed machine read it. The certifier charges for a recursive call what the elaborator does.

**Check.** A test holds one reduction to one consumption in both checkers. `/std` builds with every declaration inside its budget, and its images are the bytes they were, or what moved is named and argued.

## Stage 2: a design for charging what a step builds

A bounded investigation in a scratch tree. Nothing lands from it. It ends in a design, or in the reason there is none.

- **The question.** What does a step that opens a body pay for what the body builds, and where is it charged: at the step, by the body's size, or where a node is made?
- **First, what holds the memory.** A profile of the loop above, which needs no library and builds nothing, and then of the program that builds, says whether it is the value or the tables, since a charge on construction does nothing for a table that grows.
- **Limits.** The unit stays machine-independent. No declaration of `/std` or of the test programs is refused at the default budget, or the default is set again with the user. Both checkers charge alike.
- **Evidence.** The loop and the program above at three sizes, the heaviest declarations `/std` holds, and the consumption each candidate gives them.

## Stage 3: build it, and hold it by a program that builds

The design is built. A program whose every step builds a large value is a measurement of the bench, read in budget units and in peak memory.

**Check.** The program above is refused for its budget at a size its memory stays bounded at, in both checkers, and the measurement's record is filed as the bench files one.

## Stage 4: the default budget's floor is a record

The two figures `DEFAULT_BUDGET` is set against are taken again and filed as a record, and its documentation cites the record.

**Check.** The documentation names a record under `xbench/records/`, and the record names its commit.
