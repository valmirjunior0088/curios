//! How a `/sys` declaration is built: the constructors a roster entry is written with, and the module those entries are grouped into.
//!
//! Split from the roster itself so that `sys_module.rs` reads as *what `/sys` declares* and this reads as *how a declaration is built*. Nothing here knows what is in the roster; everything here is a shape. Its sibling `helpers.rs` sits one rung below: that builds terms, this builds declarations out of them.

use {
    super::{Projection, absolute, applied, intrinsic, name, projection},
    curios_common::{Plicity, SyntaxRegistry},
    curios_surface::{
        Doc, FuncSignature, FuncSugarParam, GroupItem, Intrinsic, LetSignature, Module, Name,
        Pattern, Term, TopItem, TopLet, TopMod, TopUse, UseGroup,
    },
    std::convert::Infallible,
};

/// Whether a `/sys` declaration is a constant or a function: stated where the declaration is written, and never read off how many parameters it has.
pub enum Kind {
    /// Written with no parameter list: a type the calculus builds in, or a value it names.
    Constant,
    /// Written with its parameters, in their order. One of no parameters is a function still, called `f()`, as `() -> T` is in the language.
    Function(Vec<Parameter>),
}

/// One parameter of a function `/sys` declares: how it is passed, the name it binds and its type.
pub struct Parameter {
    pub plicity: Plicity,
    pub label: String,
    pub type_: Term,
}

/// One `/sys` binding, before it is a [`TopItem`].
///
/// **Every field a declaration has is a field here**, so nothing is patched after the build: a gloss, whether it is a constant or a function, a plicity mark and a telescope are stated where the declaration is written rather than written into a finished node afterwards, and a builder that does not take one cannot silently leave it out. The lowering happens once, in [`Decl::into_item`] — the only place a `/sys` `TopItem::Let` is spelled.
pub struct Decl {
    pub doc: Option<Doc>,
    pub vis_pub: bool,
    pub label: String,
    pub kind: Kind,
    pub output: Term,
    pub body: Term,
}

impl Decl {
    /// The signature an output and a body make of a declaration of `kind`: a constant's, or a function's over its parameters, whatever their number.
    fn signature(kind: Kind, output: Term, body: Term) -> LetSignature {
        match kind {
            Kind::Constant => LetSignature::Name {
                type_: Some(output),
                body,
            },
            Kind::Function(parameters) => LetSignature::Func(FuncSignature {
                params: parameters
                    .into_iter()
                    .map(|parameter| match parameter.plicity {
                        Plicity::Witness => FuncSugarParam::Premise(parameter.type_),
                        Plicity::Explicit | Plicity::Implicit => FuncSugarParam::Bound {
                            implicit: parameter.plicity == Plicity::Implicit,
                            binder: Pattern::Binder(parameter.label.into()),
                            type_: parameter.type_,
                        },
                    })
                    .collect(),
                output,
                body,
            }),
        }
    }

    pub fn into_let(self) -> TopLet {
        let Self {
            doc,
            vis_pub,
            label,
            kind,
            output,
            body,
        } = self;

        TopLet {
            core: (),
            doc,
            vis_pub,
            label: label.into(),
            signature: Self::signature(kind, output, body),
        }
    }

    pub fn into_item(self) -> TopItem {
        TopItem::Let(self.into_let())
    }
}

/// A run of declarations as the items they lower to.
pub fn items(decls: Vec<Decl>) -> Vec<TopItem> {
    decls.into_iter().map(Decl::into_item).collect()
}

pub fn pub_let(label: &str, type_: Term, body: Term) -> Decl {
    Decl {
        doc: None,
        vis_pub: true,
        label: label.to_string(),
        kind: Kind::Constant,
        output: type_,
        body,
    }
}

/// `decl` under `lines`, the block a `---` would have put above it — written first here for the same reason it is written first there. An empty line is a paragraph break, exactly as it is in the surface syntax.
///
/// **A gloss says what the operation is, not what its carrier will not hold.** Where a value is narrowed is one rule stated once — `documentation/design/arithmetic/nat-and-int-are-an-i31-until-they-outgrow-it.md`, and `curios-num`'s `scalar` per operation — and repeating it on every row would be sixty copies to keep in step. What a gloss must say is where an operation departs from the obvious reading of its name: that `sub` is monus, that `shr` divides.
pub fn documented(lines: &[&str], decl: Decl) -> Decl {
    Decl {
        doc: Some(Doc {
            lines: lines.iter().map(|line| (*line).to_string()).collect(),
            span: None,
        }),
        ..decl
    }
}

pub fn pub_mod(label: &str, items: Vec<TopItem>) -> TopItem {
    TopItem::Mod(TopMod {
        doc: None,
        span: None,
        vis_pub: true,
        label: label.into(),
        module: Some(Module::built(items)),
    })
}

// `pub use Label/{let Label}` — the facade re-export that hoists a submodule's own type binding up to the library root, so `/sys/{Label}` names the type.
pub fn pub_use(label: &str) -> TopItem {
    TopItem::Use(TopUse {
        span: None,
        vis_pub: true,
        name: Name::from([label.to_string()]),
        group: UseGroup::Named(vec![GroupItem::Let(label.into())]),
    })
}

pub fn pub_fn(label: &str, params: Vec<(&str, Term)>, output: Term, body: Term) -> Decl {
    pub_fn_marked(
        label,
        params
            .into_iter()
            .map(|(n, t)| (Plicity::Explicit, n, t))
            .collect(),
        output,
        body,
    )
}

pub fn pub_fn_marked(
    label: &str,
    params: Vec<(Plicity, &str, Term)>,
    output: Term,
    body: Term,
) -> Decl {
    Decl {
        doc: None,
        vis_pub: true,
        label: label.to_string(),
        kind: Kind::Function(
            params
                .into_iter()
                .map(|(plicity, label, type_)| Parameter {
                    plicity,
                    label: label.to_string(),
                    type_,
                })
                .collect(),
        ),
        output,
        body,
    }
}

/// A function that is one intrinsic node over its own parameters, typed by what core's table says of that node. One of no parameters is a function still, called `f()`: an operation that performs something is called to be performed, however little it is handed.
///
/// **An entry states what is its own, and nothing the table gives.** Its label, the names its parameters take and the node are the roster's, and which node a name builds is a decision: `gt` is `lt` mirrored, and `Flt/of_nat` rounds ties to even. Each parameter's type and plicity, every bound and the result are `Intrinsic::signature`'s, read by [`projection`], so an entry cannot state a type the table does not.
///
/// A proof parameter is an operand like any other, which is what carries its bound into Core: the node holds what `known_of_holds` makes of the proof, and the certifier re-checks it against the same row this declaration's type was read from. An operation that hands its bound back is that bound at `Holds`, from the proof of `True`.
pub fn operation(label: &str, params: &[&str], syntax: &SyntaxRegistry, node: Intrinsic) -> Decl {
    let Some(Projection {
        params: telescope,
        output,
        bound,
    }) = projection(params, &node, syntax)
    else {
        panic!(
            "core's table types no declaration for `{label}`: an operand is not one of its parameters, or a type it states has no surface reading"
        );
    };
    let body = match bound {
        Some((decision, Some(index))) => {
            let proof = name(params[index]);
            let known = applied(
                absolute(&syntax.proof.known_of_holds.qualifier()),
                vec![decision, proof.clone()],
            );
            let Ok(node) = node.try_map(&mut |operand: &Term| {
                Ok::<_, Infallible>(match *operand == proof {
                    true => known.clone(),
                    false => operand.clone(),
                })
            });

            intrinsic(node)
        }
        Some((_, None)) => {
            let family = absolute(&syntax.proof.holds.qualifier());
            let value = applied(absolute(&syntax.proof.true_qed.qualifier()), Vec::new());

            applied(intrinsic(node), vec![family, value])
        }
        None => intrinsic(node),
    };

    Decl {
        doc: None,
        vis_pub: true,
        label: label.to_string(),
        kind: Kind::Function(
            params
                .iter()
                .zip(telescope)
                .map(|(label, (plicity, type_))| Parameter {
                    plicity,
                    label: (*label).to_string(),
                    type_,
                })
                .collect(),
        ),
        output,
        body,
    }
}

/// A constant that is one intrinsic node of no operands, typed by what core's table says of that node: a type the calculus builds in, or a value it names.
pub fn constant(label: &str, syntax: &SyntaxRegistry, node: Intrinsic) -> Decl {
    let Some(Projection { output, .. }) = projection(&[], &node, syntax) else {
        panic!(
            "core's table types no declaration for `{label}`: a type it states has no surface reading"
        );
    };

    pub_let(label, output, intrinsic(node))
}

pub fn unary(label: &str, syntax: &SyntaxRegistry, ctor: impl FnOnce(Term) -> Intrinsic) -> Decl {
    operation(label, &["a"], syntax, ctor(name("a")))
}

pub fn binary(
    label: &str,
    syntax: &SyntaxRegistry,
    ctor: impl FnOnce(Term, Term) -> Intrinsic,
) -> Decl {
    operation(label, &["a", "b"], syntax, ctor(name("a"), name("b")))
}

pub fn ternary(
    label: &str,
    syntax: &SyntaxRegistry,
    ctor: impl FnOnce(Term, Term, Term) -> Intrinsic,
) -> Decl {
    operation(
        label,
        &["a", "b", "c"],
        syntax,
        ctor(name("a"), name("b"), name("c")),
    )
}

// An operation whose last operand is the proof of its bound.
pub fn guarded_unary(
    label: &str,
    syntax: &SyntaxRegistry,
    ctor: fn(Term, Term) -> Intrinsic,
) -> Decl {
    operation(label, &["a", "ok"], syntax, ctor(name("a"), name("ok")))
}

pub fn guarded_binary(
    label: &str,
    syntax: &SyntaxRegistry,
    ctor: fn(Term, Term, Term) -> Intrinsic,
) -> Decl {
    operation(
        label,
        &["a", "b", "ok"],
        syntax,
        ctor(name("a"), name("b"), name("ok")),
    )
}

/// One `/sys` module: its label, what it declares, and whether the root re-exports its type.
///
/// **A `/sys` module carries no gloss of its own, and that is a decision rather than an omission.** `/sys` does build a documentation record — `/std`'s pages adopt declarations out of it — so a module here *could* carry one. A carrier's prose goes on its type former instead, which is the name a reader reaches for, and stating that in the type is what keeps the two from drifting into both being written.
pub struct SysModule {
    label: String,
    /// What this label declares: a type former and the operations over it, or a run of constants. Items rather than declarations, because `Bool` also holds the two inductive propositions a decision reflects into, and `Io` the latch's module; every re-export stays at the root.
    items: Vec<TopItem>,
    /// Whether the root re-exports the type this module declares — every carrier a program reaches by name, and no module of operations alone.
    hoisted: bool,
}

impl SysModule {
    /// A carrier: a type former, its gloss, and the operations over it, hoisted to the root.
    pub fn carrier(label: &str, doc: &[&str], former: Decl, ops: Vec<TopItem>) -> Self {
        Self {
            label: label.to_string(),
            items: std::iter::once(documented(doc, former).into_item())
                .chain(ops)
                .collect(),
            hoisted: true,
        }
    }

    /// A module with no type former: a set of wire codes, the Unicode tables, or the codes of one of their properties.
    pub fn ops(label: &str, decls: Vec<Decl>) -> Self {
        Self {
            label: label.to_string(),
            items: items(decls),
            hoisted: false,
        }
    }

    /// The `pub mod` this label declares, and the `pub use` hoisting its type to the root where one is hoisted.
    pub fn into_items(self) -> impl Iterator<Item = TopItem> {
        let hoist = self.hoisted.then(|| pub_use(&self.label));

        [pub_mod(&self.label, self.items)].into_iter().chain(hoist)
    }
}
