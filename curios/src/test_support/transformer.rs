//! A failure channel over any base, a program's own: what is held of a monad that takes another as its parameter, which none of `/std`'s does.

/// `Over(M, E, A)`, an `M(Result(E, A))` sequenced so that a failure stops the region, with its edges: from `Result`, from `Io` where the base takes one, and from another base where the two have an edge.
pub const OVER: &str = r#"
    mod Over {
        use /std/{Io, Result}
        use /std/ops/{Monad}
        pub struct Over(M: (Type) -> Type, E: Type, A: Type): pub Type {
            M(Result(E, A)),
        }
        pub def pure(@M: (Type) -> Type, @E: Type, @A: Type, use Monad(M), a: A) -> Over(M, E, A) =>
            Over { Monad/pure(Result/success(a)) };
        pub def raise(@M: (Type) -> Type, @E: Type, @A: Type, use Monad(M), e: E) -> Over(M, E, A) =>
            Over { Monad/pure(Result/failure(e)) };
        pub def bind(@M: (Type) -> Type, @E: Type, @A: Type, @B: Type, use Monad(M), m: Over(M, E, A), f: (A) -> Over(M, E, B)) -> Over(M, E, B) =>
            Over {
                Monad/bind(m.0, (r: Result(E, A)) =>
                    match r | success(a) => f(a).0 | failure(e) => Monad/pure(Result/failure(e)) end) };
        pub def run(@M: (Type) -> Type, @E: Type, @A: Type, m: Over(M, E, A)) -> M(Result(E, A)) =>
            m.0;
        pub def rescue(@M: (Type) -> Type, @E: Type, @A: Type, use Monad(M), m: Over(M, E, A), handler: (E) -> Over(M, E, A)) -> Over(M, E, A) =>
            Over {
                Monad/bind(m.0, (r: Result(E, A)) =>
                    match r | success(_) => Monad/pure(r) | failure(e) => handler(e).0 end) };
        satisfy (@M: (Type) -> Type, @E: Type, use Monad(M)) -> Monad((A: Type) => Over(M, E, A)) {
            pure(@_, a) => pure(a),
            bind(@_, @_, m, f) => bind(m, f),
        }
        satisfy (@M: (Type) -> Type, @E: Type, use Monad(M)) -> Monad/Lift((A: Type) => Result(E, A), (A: Type) => Over(M, E, A)) {
            lift(@_, r) => Over { Monad/pure(r) },
        }
        satisfy (@M: (Type) -> Type, @E: Type, use Monad(M), use Monad/Lift(Io, M)) -> Monad/Lift(Io, (A: Type) => Over(M, E, A)) {
            lift(@A, m) => Over { Monad/bind(Monad/lift(m), (a: A) => Monad/pure(Result/success(a))) },
        }
        satisfy (@M: (Type) -> Type, @N: (Type) -> Type, @E: Type, use Monad(M), use Monad(N), use Monad/Lift(M, N)) -> Monad/Lift((A: Type) => Over(M, E, A), (A: Type) => Over(N, E, A)) {
            lift(@_, m) => Over { Monad/lift(m.0) },
        }
    }
    use Over/{def Over}
"#;
