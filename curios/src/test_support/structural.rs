//! Compiling a fixture to raw pre-Binaryen wasm and asserting a structural property of the module.

use {
    super::*,
    curios_abi::ForeignStore,
    curios_module::RootSource,
    curios_native::{Compiled, ForeignBindings, test_support::*},
    curios_pipeline::{Judging, compile_with_prelude},
    curios_surface::Entrypoint,
    curios_wasm::{Module, Names, to_bytes},
    std::collections::BTreeSet,
};

// -- fixtures ---------------------------------------------------------------
//
// Every fixture takes a runtime taint (`List/length(/std/Proc/args()!)`) so its result is not constant-folded away, and prints through `/std/print(Nat/to_str(...))` to keep the loop live.
//
// The runtime taint is read inside the entry function; its local annotations share that function's sequencing region.

pub const LCG: &str = r#"
    use /std/{Nat, List, Proc}
    def loop(k : Nat, x : Nat) -> Nat =>
        match k
        | 0 => x
        | kp + 1 => loop(kp, 75 * x % 65537)
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let n : Nat = taint;
        /std/print(Nat/to_str(loop(n, 1)));
    entry()
    "#;

pub const TREES: &str = r#"
    use /std/{Nat, List, Proc}
    induct Tree : Type
    | leaf(Nat)
    | node(Nat, Tree, Tree)
    end
    def build(d : Nat, v : Nat) -> Tree =>
        match d
        | 0 => Tree/leaf(v)
        | dp + 1 => Tree/node(v, build(dp, v * 2), build(dp, v * 2 + 1))
        end;
    def sum(t : Tree) -> Nat =>
        match t
        | leaf(n) => n % 1000003
        | node(n, l, r) => (n + sum(l) + sum(r)) % 1000003
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let d : Nat = taint;
        /std/print(Nat/to_str(sum(build(d, 1))));
    entry()
    "#;

pub const HIGHER_ORDER: &str = r#"
    use /std/{Nat, Bool, List, Proc}
    def pick(b : Bool) -> (Nat) -> Nat =>
        match b
        | true => (y) => y + 1
        | false => (y) => y * 2
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let n : Nat = taint;
        let f = pick(n <= 0);
        /std/print(Nat/to_str(f(n)));
    entry()
    "#;

pub const DIRECT_ESCAPING: &str = r#"
    use /std/{Nat, Bool, List, Proc}
    def inc(x : Nat) -> Nat => x + 1;
    def apply(g : (Nat) -> Nat, x : Nat) -> Nat => g(x);
    def select(b : Bool, g : (Nat) -> Nat) -> (Nat) -> Nat =>
        match b
        | true => g
        | false => (y) => y
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let n : Nat = taint;
        let escaped = select(n <= 0, inc);
        /std/print(Nat/to_str(inc(n) + apply(escaped, n)));
    entry()
    "#;

pub const FUNCTION_ONLY: &str = r#"
    use /std/{Nat, List, Proc}
    def down(n : Nat, acc : Nat) -> Nat =>
        match n
        | 0 => acc
        | p + 1 => down(p, acc + 1)
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let n : Nat = taint;
        /std/print(Nat/to_str(down(n, 0)));
    entry()
    "#;

/// Two mutually recursive functions entered from two arms of a runtime match — the closest surface shape to an irreducible cycle. Curios has no unstructured jump, so the structurizer lays this out reducibly (no dispatcher); see `mutual_recursion_stays_reducible`.
pub const MUTUAL_RECURSION: &str = r#"
    use /std/{Nat, List, Proc}
    def ping(n : Nat) -> Nat =>
        match n | 0 => 0 | p + 1 => pong(p) end;
    def pong(n : Nat) -> Nat =>
        match n | 0 => 1 | p + 1 => ping(p) end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let n : Nat = taint;
        let start = n <= 0;
        /std/print(Nat/to_str(match start | true => ping(n) | false => pong(n) end));
    entry()
    "#;

/// A callee returning two distinct constructors to two different callers — the intersection no existing pass reaches. Two external call sites is one too many for contification, whose whole admissibility rests on there being a single return context; the body is past the multi-site inline budget; and neither caller can see the construction, since it is built inside `advance` and arrives as an opaque continuation parameter. `more` carries three fields and `done` two, so the class is four slots wide and the shorter constructor exercises the filler. Neither constructor is unary on purpose: the immediate encoding hands a lone `done(Nat)` edge back as a bare payload rather than a construction, which would quietly retire this fixture's premise — exactly the decay the test's premise check exists to catch.
///
/// **The arithmetic in `advance` is sized, not decorative.** The middle premise is a claim about `MULTI_SITE_INLINE_LIMIT`, which the fixture stops holding when that constant moves — so the body carries enough operations to stay well clear rather than to just clear the value of the day. Each of the three functions also owns a distinct modulus, which is what lets `a_returned_constructor_is_delivered_as_its_fields` state that the callee is a different function from its callers instead of merely that some function exists.
pub const SPLIT_RETURN: &str = r#"
    use /std/{Nat, List, Proc}
    induct Step : Type
    | more(Nat, Nat, Nat)
    | done(Nat, Nat)
    end
    def advance(x : Nat) -> Step =>
        match x % 7
        | 0 => Step/done((x * 3 + 1) * 13 % 20011, (x * 7 + 3) % 20011)
        | k + 1 =>
            let u = (x * 5 + 7) % 20011;
            let v = (u * 3 + 2) % 20011;
            let w = (k * 2 + 11) % 20011;
            Step/more((v * 9 + 4) % 20011, (w * 6 + 5) % 20011, (u * 2 + 9) % 20011)
        end;
    def first(a : Nat) -> Nat =>
        match advance(a)
        | more(p, q, t) => (p + q + t) % 30011
        | done(r, s) => (r + s) % 30011
        end;
    def second(b : Nat) -> Nat =>
        match advance(b + 1)
        | more(p, q, t) => (p * 2 + q + t) % 40009
        | done(r, s) => (r * 3 + s) % 40009
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let n : Nat = taint;
        /std/print(Nat/to_str(first(n) + second(n)));
    entry()
    "#;

/// A recursive callee returning a closure that every caller immediately applies — the shape a monadic carrier produces, where an action *is* a function so each step allocates one.
///
/// It also returns a *different* closure per branch, which is the property separating absorption from defunctionalization: the rewrite never learns which of the two comes back, because both are applied to the same argument.
///
/// Nothing existing reaches it. The two lambdas leave as return values, so the recursion `walk → (s) => walk(m)(…) → walk` closes through an application of a value and no known-callee analysis sees a cycle at all; the closure is genuinely built and genuinely called through.
///
/// Two details of its shape are load-bearing rather than decoration, and a smaller fixture measures nothing. The arithmetic puts `walk`'s extent past the multi-site inline budget — without it the inliner *peels* the recursion into itself, since the same invisible cycle that hides the loop from this transform also leaves `walk` unmarked as recursive, and no known call site survives to rewrite. And the applied argument is bound to `c` ahead of the call rather than written into the call, because an argument computed inside the continuation that receives the closure cannot move above it. See `a_returned_closure_every_caller_applies_is_absorbed`.
pub const UNCURRY: &str = r#"
    use /std/{Nat, List, Proc}
    def walk(n : Nat) -> (Nat) -> Nat =>
        match n
        | 0 => (s) => (s * 7 + 13) % 30011
        | m + 1 => (s) =>
            let a = (s * 5 + 3) % 30011;
            let b = (a * 11 + 17) % 30011;
            let c = (b * 3 + 19) % 30011;
            walk(m)(c)
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let n : Nat = taint;
        /std/print(Nat/to_str(walk(n)(1)));
    entry()
    "#;

/// [`UNCURRY`]'s admissible shape with one difference: the caller applies the returned closure once *and* captures it in a lambda defined below the application, which escapes into a `List/map` so it is neither inlined nor dead. `mk` is recursive and `n` tainted so nothing folds the closure away, every return edge carries a closure, and the direct application is the resume's only *visible* use.
pub const UNCURRY_CAPTURED: &str = r#"
    use /std/{Nat, List, Str, Proc}
    def mk(n : Nat) -> (Nat) -> Nat =>
        match n
        | 0 => (m) => m
        | p + 1 =>
            let f = mk(p);
            let w = f(0);
            (m) => f(m) + w
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let n : Nat = taint;
        let c = mk(n);
        let v = c(2);
        let ws = List/map([0], (z) => c(z + 10));
        /std/print(Str/concat(Nat/to_str(v), Str/concat(" ", Nat/to_str(List/fold(ws, 0, (w, acc) => w + acc)))));
    entry()
    "#;

/// A parser one of whose arms returns through a call: `/std/Flt/grammar/exponent_after`'s `none` arm returns `Parse/pure`'s closure, and its `some` arm builds its action through the `Monad` dictionary's `bind` and tail-calls it. Read beneath `Parse`'s `chain`, every caller applies what it returns, which is what admits uncurrying. The program is the library's corpus reduced to what still showed it: without the map it builds and removes from, or with one entry fewer, the parse is compiled otherwise, and the text read is one that takes the `some` arm.
pub const UNCURRY_THROUGH_A_CALL: &str = r#"
    use /std/{Flt, Nat, Str, Option, Map, print}

    def read(text: Str) -> Str =>
        match Flt/try_of_str(text) | some(value) => Flt/to_str(value) | none() => "none" end;

    def build(i: Nat, acc: Map(Str, Str)) -> Map(Str, Str) =>
        match i | 0 => acc | _ => build(i - 1, Map/insert(acc, Nat/to_str(i), Nat/to_str(i))) end;

    def shown() -> Str =>
        let d: Map(Str, Str) = Map/remove(build(80, Map/empty()), "80");
        Str/concat(read("2.5e-3"), Nat/to_str(Map/length(d)));

    print(Str/concat(shown(), "\n"))
    "#;

/// A capture-free closure selected and applied inside a loop — the constant-closure interning shape. Each iteration picks one of two lambdas by a runtime condition, so the call stays genuinely unknown (the parameter joins two closures, exactly [`HIGHER_ORDER`]'s conflict), but neither lambda captures anything: with the code field an ordinary `i32`, both are constant aggregates, so the loop must reference two module consts rather than construct an environment per iteration.
pub const LOOPED_PICK: &str = r#"
    use /std/{Nat, Bool, List, Proc}
    def spin(k : Nat, acc : Nat) -> Nat =>
        match k
        | 0 => acc
        | p + 1 =>
            let f = match acc % 2 <= 0
                | true => (y) => (y * 7 + 1) % 30011
                | false => (y) => (y * 3 + 5) % 30011
                end;
            spin(p, f(acc) % 40009)
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let n : Nat = taint;
        /std/print(Nat/to_str(spin(n, 1)));
    entry()
    "#;

/// A variant carried round a loop whose payload the analysis holds in a register — the shape that puts a variant-width filler in a *raw* slot.
///
/// [`SPLIT_RETURN`] exercises the filler too, but only through the return protocol, whose slots are boxed by construction, so it cannot catch a filler at a raw carrier. Here the variant reaches a continuation parameter instead, and the parameter's uses demand an unboxed `Flt`, so the edges carry `f64` and the `none` edge has no value to carry. The payload must be a `Flt` rather than a `Nat`: a `Nat` filler and its slot share the `i31` carrier, so the wrong-carrier constant is indistinguishable from a right one.
///
/// A conjunction whose second operand is a call of a total function: `spin`'s loop reduces by `65537`, the needle that finds it, and the comparison before the `&&` reads the taint against `4`. Four arguments, the program's name among them, make it `true`, and `spin(4, 1)` is `20608`.
pub const CONJUNCTION_CALL: &str = r#"
    use /std/{Nat, Bool, List, Proc}
    def spin(n: Nat, acc: Nat) -> Nat =>
        match n | 0 => acc | k + 1 => spin(k, (acc * 75 + 1) % 65537) end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let held = taint == 4 && spin(taint, 1) == 20608;
        /std/print(Bool/to_str(held));
    entry()
    "#;

/// Two lists that differ at their first element, compared by a recursion a conjunction closes, `x == y && same(xs, ys)`, over `Nat`, whose `==` resolves to a known function: the recursion terminates and does nothing else, so it may be dropped.
pub const LIST_EQUALITY: &str = r#"
    use /std/{Nat, Bool, List, Proc}
    def same(a: List(Nat), b: List(Nat)) -> Bool =>
        match a
        | [] => match b | [] => true | _ => false end
        | [x, ..xs] => match b | [] => false | [y, ..ys] => x == y && same(xs, ys) end
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        /std/print(Bool/to_str(same([taint, 1, 2], [1, taint, 2])));
    entry()
    "#;

/// **The `none` edge has to be taken, and taken while other iterations take `some`.** A loop is what buys that: `o` is genuinely joined from both constructors, and the payload is read only under the tag. `p % 3` alternates the two so neither edge is dead, and the final iteration lands on `some`, so a run that reads the filler is reading something the program never stored.
///
/// **The demand is `spin`'s own `* +2.0`.** The program's tail follows a host call, so it is reached both where the answer arrives and through the suspension's continuation: `spin` is called from the two, stays a function and returns its result boxed, and a use past that return would leave the slot a reference.
pub const VARIANT_FILLER: &str = r#"
    use /std/{Nat, Flt, Option, List, Proc}
    def spin(k : Nat, o : Option(Flt)) -> Flt =>
        match k
        | 0 => Option/unwrap_or(o, +0.25) * +2.0
        | p + 1 =>
            let next =
                match Nat/eql(p % 3, 0)
                | true => Option/some(Flt/of_nat(p) * +1.5 + +2.0)
                | false => Option/none()
                end;
            spin(p, next)
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let n : Nat = taint * 4 + 4;
        /std/print(Flt/to_str(spin(n, Option/none())));
    entry()
    "#;

/// A loop that reads two float literals in registers, seeded by a float its own entry computes so its parameter is held in a register. `j % 7919` puts a small `Nat` the loop alone holds into it, the needle that finds it: a float literal's own text also stands in its global's initializer, outside every loop.
pub const FLOAT_LITERAL_LOOP: &str = r#"
    use /std/{Nat, Flt, List, Proc}
    def go(acc : Flt, k : Nat) -> Flt =>
        match k
        | 0 => acc
        | j + 1 => go(acc * +1.25 + Flt/of_nat(j % 7919) * +0.375, j)
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        /std/print(Flt/to_str(go(Flt/of_nat(taint), taint + 10)));
    entry()
    "#;

/// A loop seeded by its function's own float parameter. `spin` is called from two places and its body is past `MULTI_SITE_INLINE_LIMIT`, so it stays a function, with `go` contified into it and seeded by `x`; `j % 7919` puts a small `Nat` the loop alone holds into it.
pub const KNOWN_PARAMETER_SEED: &str = r#"
    use /std/{Flt, Nat, List, Str, Proc}
    def go(acc : Flt, k : Nat) -> Flt =>
        match k
        | 0 => acc
        | j + 1 => go(acc * +1.5 + Flt/of_nat(j % 7919) * +0.25, j)
        end;
    def spin(x : Flt, n : Nat) -> Flt =>
        let a = go(x, n);
        let b = a * +0.5 + a * +0.25 + +1.0;
        let c = b * +0.5 + b * +0.25 + +1.0;
        let d = c * +0.5 + c * +0.25 + +1.0;
        let e = d * +0.5 + d * +0.25 + +1.0;
        e * +0.5 + e * +0.25 + +1.0;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        /std/print(Str/join([Flt/to_str(spin(Flt/of_nat(taint) * +0.001, taint + 10)), Flt/to_str(spin(+0.002, taint + 20))], " | "));
    entry()
    "#;

/// A loop seeded by a call's result. `base` is called from two places with values the input decides, and its body is past `MULTI_SITE_INLINE_LIMIT`, so it stays a function and `seed` arrives as what it hands back.
pub const CALL_RESULT_SEED: &str = r#"
    use /std/{Flt, Nat, List, Str, Proc}
    def base(x : Flt) -> Flt =>
        let b = x * +0.5 + x * +0.25 + +1.0;
        let c = b * +0.5 + b * +0.25 + +1.0;
        let d = c * +0.5 + c * +0.25 + +1.0;
        let e = d * +0.5 + d * +0.25 + +1.0;
        let f = e * +0.5 + e * +0.25 + +1.0;
        let g = f * +0.5 + f * +0.25 + +1.0;
        let h = g * +0.5 + g * +0.25 + +1.0;
        let i = h * +0.5 + h * +0.25 + +1.0;
        i * +0.5 + i * +0.25 + +1.0;
    def go(acc : Flt, k : Nat) -> Flt =>
        match k
        | 0 => acc
        | j + 1 => go(acc * +1.5 + Flt/of_nat(j % 7919) * +0.25, j)
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let seed = base(Flt/of_nat(taint) * +0.001);
        let other = base(Flt/of_nat(taint) * +0.002);
        /std/print(Str/join([Flt/to_str(go(seed, taint + 10)), Flt/to_str(other)], " | "));
    entry()
    "#;

/// A step function over a two-float structure, called once a round from a loop. `step` is called from two places and its body is past `MULTI_SITE_INLINE_LIMIT`, so it stays a function: the known-function worker takes its structures as their four fields, and the return protocol hands its answer back as two values. `j % 7919` puts a small `Nat` the loop alone holds into it.
pub const PAIR_STEP: &str = r#"
    use /std/{Flt, Nat, List, Str, Proc}
    struct Vec2: Type { x: Flt, y: Flt }
    def step(p : Vec2, v : Vec2, dt : Flt) -> Vec2 =>
        let a = p.x + v.x * dt;
        let b = p.y + v.y * dt;
        let c = a * +0.5 + b * +0.25 + +1.0;
        let d = b * +0.5 + a * +0.25 + +1.0;
        let e = c * +0.5 + d * +0.25 + +1.0;
        let f = d * +0.5 + c * +0.25 + +1.0;
        let g = e * +0.5 + f * +0.25 + +1.0;
        let h = f * +0.5 + e * +0.25 + +1.0;
        let i = g * +0.5 + h * +0.25 + +1.0;
        let k = h * +0.5 + g * +0.25 + +1.0;
        Vec2 { x = i * +0.001, y = k * +0.001 };
    def run(p : Vec2, v : Vec2, k : Nat) -> Vec2 =>
        match k
        | 0 => p
        | j + 1 => run(step(p, v, Flt/of_nat(j % 7919) * +0.01), v, j)
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let t = Flt/of_nat(taint);
        let r = run(Vec2 { x = t, y = t * +0.5 }, Vec2 { x = +1.0, y = t }, taint + 10);
        let s = step(Vec2 { x = t * +2.0, y = t }, Vec2 { x = t, y = t }, t);
        /std/print(Str/join([Flt/to_str(r.x), Flt/to_str(r.y), Flt/to_str(s.x)], " | "));
    entry()
    "#;

/// A float computed in the entry seeds a loop there and is captured by a closure that escapes into a list, whose loop it seeds too. `inner` and `outer` are each called once, so each is contified where it is called: `outer` into the entry, `inner` into the closure's body, which reads `seed` as a value free in it. `j % 7919` and `j % 6007` put a small `Nat` each loop alone holds into it.
pub const CAPTURED_FLOAT: &str = r#"
    use /std/{Flt, Nat, List, Str, Proc, Option}
    def inner(acc : Flt, k : Nat) -> Flt =>
        match k
        | 0 => acc
        | j + 1 => inner(acc * +1.5 + Flt/of_nat(j % 7919) * +0.25, j)
        end;
    def outer(acc : Flt, k : Nat) -> Flt =>
        match k
        | 0 => acc
        | j + 1 => outer(acc * +1.25 + Flt/of_nat(j % 6007) * +0.5, j)
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let seed = Flt/of_nat(taint) * +0.001;
        let warp = (n : Nat) => inner(seed, n);
        let fs : List((Nat) -> Flt) = [warp, (m : Nat) => seed * Flt/of_nat(m)];
        let f = match List/try_get(fs, taint % 2) | some(g) => g | none() => warp end;
        /std/print(Str/join([Flt/to_str(f(taint + 10)), Flt/to_str(outer(seed, taint + 20))], " | "));
    entry()
    "#;

/// Two loops only a stated carrier seeds. `warp` escapes into a list, so its parameter arrives through its closure wrapper's uniform signature and seeds `go`'s loop; and the closure called out of the list hands its result back as a reference, which seeds `spin`'s. `j % 7919` and `j % 6007` put a small `Nat` each loop alone holds into it.
pub const STATED_SEEDS: &str = r#"
    use /std/{Flt, Nat, List, Str, Proc, Option}
    def go(acc : Flt, k : Nat) -> Flt =>
        match k
        | 0 => acc
        | j + 1 => go(acc * +1.5 + Flt/of_nat(j % 7919) * +0.25, j)
        end;
    def warp(x : Flt) -> Flt => go(x, 30);
    def spin(acc : Flt, k : Nat) -> Flt =>
        match k
        | 0 => acc
        | j + 1 => spin(acc * +1.25 + Flt/of_nat(j % 6007) * +0.5, j)
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let fs : List((Flt) -> Flt) = [warp, (y : Flt) => y * +2.0];
        let f = match List/try_get(fs, taint % 2) | some(g) => g | none() => warp end;
        let seeded = f(Flt/of_nat(taint));
        /std/print(Str/join([Flt/to_str(seeded), Flt/to_str(spin(seeded, taint + 20))], " | "));
    entry()
    "#;

/// A variant whose two constructors share a payload slot, joined from both: `success` hands the slot a float and `failure` an error. The join reads the payload as a float under one tag and as the error under the other.
///
/// **The error has to arrive from a call.** `judged` recurses, so it is not inlined and `doubled` forwards a `failure` whose payload no edge shows being built: the emitter has no aggregate to refuse, and a payload held in a float register casts the error where the `failure` edge is taken. `taint + 1` and `taint + 3` take it and `taint` does not, so both constructors reach the join.
pub const SHARED_PAYLOAD: &str = r#"
    use /std/{Str, Flt, Nat, Result, List, Proc}
    def judged(n : Nat, depth : Nat) -> Result(Str, Flt) =>
        match depth
        | 0 =>
            match n % 2 == 0
            | true => Result/success(Flt/of_nat(n))
            | false => Result/failure(Str/concat("odd ", Nat/to_str(n)))
            end
        | d + 1 => judged(n, d)
        end;
    def doubled(n : Nat) -> Result(Str, Flt) =>
        match judged(n, 3)
        | success(x) => Result/success(x * +2.0)
        | failure(why) => Result/failure(why)
        end;
    def told(n : Nat) -> Str =>
        match doubled(n)
        | success(f) => Flt/to_str(f + +0.5)
        | failure(why) => why
        end;
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        /std/print(Str/join([told(taint + 1), told(taint), told(taint + 3)], " | "));
    entry()
    "#;

/// The same slot met through a parser: `whole` binds a float and answers it after a later step, so the float is `success`'s payload beside the refusal `failure` carries, and here the refusal is built where the join can see it.
pub const PARSED_FLOAT: &str = r#"
    use /std/{Str, Flt, Parse, Nat, Char, List, Proc}
    def digits() -> Parse(Str, Flt) =>
        let run = Parse/str/take_while(Char/is_ascii_digit)!;
        Parse/pure(Flt/of_nat(Str/length(run)));
    def whole() -> Parse(Str, Flt) =>
        let value = digits()!;
        let _ = Parse/eof()!;
        Parse/pure(value);
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let text = Str/concat(Nat/to_str(taint + 10), match taint > 99 | true => "x" | false => "" end);
        /std/print(match Parse/run(whole(), text) | success(f) => Flt/to_str(f) | failure(_) => "none" end);
    entry()
    "#;

/// A value whose type a match computes: `Held(b)` is a float where `b` holds and a string where it does not, so the one name `v` is joined from a float and from a string, and read as a float under one branch only. No variant is involved and no slot is shared: the parameter itself has two types.
pub const COMPUTED_TYPE: &str = r#"
    use /std/{Str, Flt, Nat, Bool, List, Proc}
    def Held(b : Bool) -> Type =>
        match b | true => Flt | false => Str end;
    def held(b : Bool, n : Nat) -> Held(b) =>
        match b
        | true => Flt/of_nat(n) * +1.5
        | false => Str/concat("text ", Nat/to_str(n))
        end;
    def told(b : Bool, n : Nat) -> Str =>
        let v = held(b, n);
        let tell: (Held(b)) -> Str =
            match b
            | true => (x) => Flt/to_str(x + +0.5)
            | false => (x) => x
            end;
        tell(v);
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        /std/print(Str/join([told(taint % 2 == 0, taint + 2), told(taint % 2 == 1, taint + 3)], " | "));
    entry()
    "#;

/// An idiomatic string walk: `/std/Str/fold` over a string the program derives at runtime.
///
/// The string comes from `Nat/to_str` rather than a literal or `Str/try_of_bytes`, and both choices are load-bearing. A literal would let partial evaluation unroll the walk over known bytes, so the fixture would assert nothing about a loop; `of_bytes` would drag in the scan `/std/Str/Valid/try` runs over every byte, whose allocations would swamp the claim. What is left is the walk itself.
pub const STRING_WALK: &str = r#"
    use /std/{Nat, Str, Char, List, Proc}
    def entry() -> /std/Io({}) =>
        let taint = List/length(Proc/args()!);
        let n : Nat = taint;
        let text : Str = Nat/to_str(n);
        /std/print(Nat/to_str(Str/fold(text, 0, (codepoint, acc) => acc + Char/to_nat(codepoint))));
    entry()
    "#;

// -- helpers ----------------------------------------------------------------

/// Compile `source` (no external modules) to the raw, pre-Binaryen wasm module, beside the rows it imports, which a run of it carries. The module is the one `into_wasm` produces; Binaryen only runs later, in `crate::to_cwasm`.
pub fn compile_raw_program(source: &str) -> (Module, ForeignStore) {
    let entrypoint = source.parse::<Entrypoint>().expect("fixture parses");

    compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    )
    .expect("fixture compiles")
}

/// [`compile_raw_program`]'s module alone, for a test that reads it and runs nothing.
pub fn compile_raw(source: &str) -> Module {
    compile_raw_program(source).0
}

/// The raw module's WAT text. Not digit-normalized: literal constants and exact token counts are load-bearing here.
pub fn wat(source: &str) -> String {
    compile_raw(source).to_string()
}

/// The lines allocating `needle` that are not the `Io` carrier's own, nor the suspension path's, nor built once in `start`, nor a heap twin's.
///
/// **A heap twin repeats its function for the frames past the budget** ([`curios_cps::bound_frames`]): it carries the `$heap/` hint, each continuation it lifts allocates its closure, and nothing in it runs while a recursion stays within the budget, so a claim about the native path reads past it whole.
///
/// Every program's tail is a description, and a description erases to a zero-argument closure — so an effect boundary allocates a closure and forces it through an indirect call no matter how the *user's* code is written. Those carry the `$io/…` hint their thunk was minted with (`io/pure`, `io/bind`, `io/write`, …), which is what lets a claim about user code stay a claim about user code. A test that dropped the distinction would either fail on every program or assert nothing.
///
/// **The suspension path's allocations are the other exception, and they are separated by where they stand.** A bind whose action may suspend hands the suspension out with its continuation appended, through `io/carry`, so the continuation's closure — and the close of the watch it waits on — is built on the arm that calls `carry`, in the straight run of instructions that ends in that call, and nowhere else: a block boundary ends the run, and a run that ends in no such call is kept. A closure `start` builds is a module constant, built once whatever it closes over, so nothing there is built per call either.
///
/// **The separation of the carrier is by what the line names, and that is why this is for allocations and nothing else.** An allocation names its own definition, so `struct.new $clsr/451$io/bind` carries the hint even though the description is built *inside* user code — which is exactly where it is built, so filtering by enclosing function would discard the distinction this exists to make. An indirect call names the arity's table and type instead: `call_indirect $clsr/0 (type $clsr/0)` identifies no callee, and a needle like that would silently keep every `Io` force while looking like it had excluded them. Those claims belong to [`user_functions_with`], where the enclosing function is the only thing left to separate on. The assertion below is what keeps the choice from being made by accident.
pub fn user_allocations<'a>(wat: &'a str, needle: &str) -> Vec<&'a str> {
    assert!(
        needle.starts_with("struct.new") || needle.starts_with("array.new"),
        "`{needle}` names no definition of its own, so the `$io/` hint cannot separate carrier from user code — use `user_functions_with`",
    );
    let mut found = Vec::new();
    let mut run = Vec::new();
    let mut in_start = false;
    let mut in_heap = false;
    for line in wat.lines() {
        if line.starts_with("    (func ") {
            found.append(&mut run);
            in_start = line.starts_with("    (func $start");
            in_heap = line.contains("$heap/");
        }
        let line = line.trim();
        if line.contains("io/carry") && line.contains("call ") {
            run.clear();
        } else if ["end", "else", "block", "loop", "if", "br", "return"]
            .iter()
            .any(|boundary| line.starts_with(boundary))
        {
            found.append(&mut run);
        } else if line.contains(needle) && !line.contains("$io/") && !in_start && !in_heap {
            run.push(line);
        }
    }
    found.append(&mut run);
    found
}

/// The names of the user's own emitted functions whose bodies contain `needle`.
///
/// The counterpart to [`user_allocations`] for everything an instruction does not name itself, and like it past a heap twin's `$heap/` functions. Two kinds of function are the effect boundary rather than the user's code: one carrying an `$io/…` hint — the thunk of a description, the steps a suspension takes (`$io/carry`, `$io/later`), and a turn of a program that can suspend (`$io/main` and `$io/advance`, which force the description the host hands back, and `$io/turn`, which takes apart what it answered) — and `$func/main`, which forces the program's own description exactly once because a program *is* a description.
pub fn user_functions_with<'a>(functions: &'a [Function<'a>], needle: &str) -> Vec<&'a str> {
    functions
        .iter()
        .filter(|function| function.body.contains(needle))
        .filter(|function| {
            !function.name.contains("$io/")
                && !function.name.contains("$heap/")
                && function.name != "$func/main"
        })
        .map(|function| function.name)
        .collect()
}

/// One emitted function: its `$name` and full text.
pub struct Function<'a> {
    pub name: &'a str,
    pub body: &'a str,
}

impl Function<'_> {
    /// How many times this function calls itself directly. `call $name` is a substring of `return_call $name`, so this counts tail and non-tail self calls alike.
    pub fn self_calls(&self) -> usize {
        self.body.matches(&format!("call {}", self.name)).count()
    }
}

/// Split the module WAT into its emitted functions. Each starts at a `    (func ` line (module indent); its text runs to the next one. Module items after the last function (exports, `$start`) never open a `    (func ` line, so they ride along on the final entry without introducing calls or refs of their own.
pub fn functions(wat: &str) -> Vec<Function<'_>> {
    const MARKER: &str = "\n    (func ";
    let mut starts = Vec::new();
    let mut cursor = 0;
    while let Some(offset) = wat[cursor..].find(MARKER) {
        starts.push(cursor + offset + 1); // point at the `  (func`, past the newline
        cursor += offset + MARKER.len();
    }

    starts
        .iter()
        .enumerate()
        .map(|(index, &start)| {
            let end = starts.get(index + 1).copied().unwrap_or(wat.len());
            let body = &wat[start..end];
            let name = body
                .trim_start()
                .strip_prefix("(func ")
                .and_then(|rest| rest.split_whitespace().next())
                .unwrap_or("");
            Function { name, body }
        })
        .collect()
}

/// The single emitted function whose body contains `needle`, asserting it is a callee that *survived* rather than whatever the needle was inlined into.
///
/// "Exactly one function mentions it" is not that fact, and the gap is what a moved budget walks straight into. Inlining a callee into two callers puts the needle in both, and the count catches it — but inlining those callers into a common ancestor merges the mentions back down to one, and the count passes while handing back the ancestor. Raising `MULTI_SITE_INLINE_LIMIT` does exactly that to `SPLIT_RETURN`: `first` and `second` fold into `main` and `advance` into both, so a count would hand back `main` — the wrong function entirely, and one lucky substring away from passing while asserting nothing.
///
/// Excluding the entry closes that case and reports it in the terms the reader needs, which is what the fixture must change rather than what the assertion saw. A fixture wanting more than this — that the callee is distinct from a *particular* caller rather than merely from the entry — gives each participant its own constant and compares the names, as `a_returned_constructor_is_delivered_as_its_fields` does.
///
/// A heap twin's `$heap/` functions repeat the native one's body for the frames past the budget, so they are no mention of their own.
pub fn function_with<'a>(functions: &'a [Function<'a>], needle: &str) -> &'a Function<'a> {
    let hits = functions
        .iter()
        .filter(|function| function.body.contains(needle) && !function.name.contains("$heap/"))
        .collect::<Vec<_>>();
    let names = hits
        .iter()
        .map(|function| function.name)
        .collect::<Vec<_>>();
    assert_eq!(
        hits.len(),
        1,
        "`{needle}` must identify exactly one function, and identifies {names:?} — the callee it names was inlined into its callers, so grow it past MULTI_SITE_INLINE_LIMIT to restore the fixture's premise",
    );
    let found = hits[0];
    assert_ne!(
        found.name, "$func/main",
        "`{needle}` survives only inside the entry, so the callee it names was inlined away along with its callers — grow it past MULTI_SITE_INLINE_LIMIT to restore the fixture's premise",
    );
    found
}

/// The declaration of the `family` row alone, from its `(type` to the parenthesis that closes it. The display puts a recursion group on one line, so the line that names a row holds every other row's fields beside its own.
pub fn row_declaration<'a>(wat: &'a str, family: &str) -> &'a str {
    let name = format!("$/{family}");
    let start = wat
        .match_indices("(type $row/")
        .map(|(at, _)| at)
        .find(|&at| {
            wat[at..]
                .split_whitespace()
                .nth(1)
                .is_some_and(|row| row.ends_with(&name))
        })
        .unwrap_or_else(|| panic!("the {family} family declares a row"));

    let mut depth = 0usize;
    for (offset, byte) in wat[start..].bytes().enumerate() {
        match byte {
            b'(' => depth += 1,
            b')' => depth -= 1,
            _ => continue,
        }
        if depth == 0 {
            return &wat[start..=start + offset];
        }
    }

    panic!("the {family} row's declaration closes")
}

/// Whether `offset` of `wat` falls in a heap twin's function, the `$heap/` code a recursion runs past the frame budget ([`curios_cps::bound_frames`]): a copy of native code a claim about the native code reads past, as [`user_functions_with`] does.
pub fn in_heap_function(wat: &str, offset: usize) -> bool {
    wat[..offset].rfind("\n    (func ").is_some_and(|header| {
        let line = &wat[header + 1..];
        line[..line.find('\n').unwrap_or(line.len())].contains("$heap/")
    })
}

/// The innermost `loop … end` enclosing each occurrence of `needle` in the native code, one for every copy of the code that holds it. A loop that follows a host call is held twice — where the call answers at once and in the continuation a suspension carries — and each copy is its own loop; a heap twin's copy runs past the frame budget alone, and is no loop of the native code ([`in_heap_function`]).
pub fn loops_containing<'a>(wat: &'a str, needle: &str) -> Vec<&'a str> {
    let loops = wat
        .match_indices(needle)
        .filter(|(offset, _)| !in_heap_function(wat, *offset))
        .map(|(offset, _)| loop_at(wat, offset))
        .collect::<Vec<_>>();
    assert!(!loops.is_empty(), "`{needle}` is in the module");

    loops
}

/// The innermost `loop … end` enclosing `needle_offset`: walk backward from it with block/loop/if-vs-`end` nesting to the enclosing `loop ` opener, then balance forward to its matching `end`. `block`/`loop`/`if` are the only `end`-terminated openers the emitter produces.
fn loop_at(wat: &str, needle_offset: usize) -> &str {
    let lines: Vec<(usize, &str)> = {
        let mut offset = 0;
        wat.lines()
            .map(|line| {
                let start = offset;
                offset += line.len() + 1;
                (start, line.trim())
            })
            .collect()
    };
    let is_opener =
        |t: &str| t.starts_with("loop ") || t.starts_with("block ") || t.starts_with("if ");
    let is_closer = |t: &str| t == "end";

    let needle_line = lines
        .iter()
        .rposition(|&(start, _)| start <= needle_offset)
        .expect("a line starts at or before the needle");

    // Backward to the enclosing `loop ` opener.
    let mut depth = 0usize;
    let mut loop_line = None;
    for index in (0..needle_line).rev() {
        let text = lines[index].1;
        if is_closer(text) {
            depth += 1;
        } else if is_opener(text) {
            if depth == 0 {
                if text.starts_with("loop ") {
                    loop_line = Some(index);
                    break;
                }
            } else {
                depth -= 1;
            }
        }
    }
    let loop_line = loop_line.expect("needle sits inside a loop");

    // Forward to the matching `end`.
    let mut depth = 0usize;
    let mut end_line = None;
    for (index, &(_, text)) in lines.iter().enumerate().skip(loop_line) {
        if is_opener(text) {
            depth += 1;
        } else if is_closer(text) {
            depth -= 1;
            if depth == 0 {
                end_line = Some(index);
                break;
            }
        }
    }
    let end_line = end_line.expect("the loop is balanced");

    let start = lines[loop_line].0;
    let end = lines.get(end_line + 1).map_or(wat.len(), |&(next, _)| next);
    &wat[start..end]
}

/// The `<N>` indices following every occurrence of `prefix` (e.g. `"call $func/"` for directly-called functions, `"struct.new $envr/"` for materialized closures); the digit run stops at the optional `$hint` suffix.
pub fn indices(wat: &str, prefix: &str) -> BTreeSet<u32> {
    let mut set = BTreeSet::new();
    let mut cursor = 0;
    while let Some(offset) = wat[cursor..].find(prefix) {
        let after = &wat[cursor + offset + prefix.len()..];
        let digits: String = after.chars().take_while(char::is_ascii_digit).collect();
        if let Ok(index) = digits.parse::<u32>() {
            set.insert(index);
        }
        cursor += offset + prefix.len();
    }
    set
}

/// The raw (Binaryen-free) `module` to run: the raw bytes Cranelift-compiled directly — validation, including control-flow well-formedness, happens here, so a module Binaryen would have had to repair fails.
fn raw(module: &Module, foreigns: ForeignStore) -> Compiled {
    let code = curios_cranelift::compile(
        test_engine(),
        &to_bytes(module, Names::Written).expect("the module keeps to its engines' limits"),
    )
    .expect("raw module validates and Cranelift-compiles without Binaryen");

    Compiled::of(code, foreigns)
}

/// `source` compiled once to its raw module, for a test that runs it at more than one input.
pub fn compiled_raw(source: &str) -> Compiled {
    let (module, foreigns) = compile_raw_program(source);

    raw(&module, foreigns)
}

/// `source` compiled once and made to run both ways, its raw module and then the one Binaryen makes of it, which the raw one must agree with.
pub fn compiled_both(source: &str) -> [Compiled; 2] {
    let (module, foreigns) = compile_raw_program(source);

    [
        raw(&module, foreigns.clone()),
        to_compiled(&module, foreigns).expect("binaryen path compiles"),
    ]
}

/// One run of `compiled` at `args`, which it reads as `/std/Proc/args()!` and which drive the paths it takes: what it printed.
#[track_caller]
pub fn run_with(compiled: &Compiled, args: &[&str]) -> Vec<u8> {
    let (system, io) = MockHost::builder().args(named(args)).build();
    compiled
        .run(system, ForeignBindings::empty())
        .expect("the program runs");

    io.output()
}

/// [`run_with`] of the raw module of `source`, for a test that runs it once.
pub fn run_raw(source: &str, args: &[&str]) -> Vec<u8> {
    run_with(&compiled_raw(source), args)
}
