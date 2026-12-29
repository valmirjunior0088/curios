//! Whether what a walk read of a declaration still stands across an edit: a signature read past an edit to the body, a body read, a proof's body, a generated definition's, a stored verdict's parts and a moved value sort.

use {
    super::test_support::*,
    crate::{certify::read_digest, test_support::*, *},
    curios_cert::{Error, test_support::*},
    curios_common::{Candidates, Facet, fill},
    curios_core::{Declarations, Func, Item, ItemRun, Places, Subterm, Term, Totality},
    std::collections::BTreeSet,
};

/// A signature read stands through an edit to the body behind it: `identity` returns `7` where it returned its argument, at the type it had, so it is judged and `five`, which typed it and unfolded nothing, is adopted.
#[test]
fn a_signature_read_stands_through_an_edit_to_the_body_behind_it() {
    let baseline = written();
    let certification = marked();
    let edited = reading_declarations("#NatType", "7");

    let rechecked = walked_over(&edited, &baseline, &certification);

    assert_eq!(rechecked.refusals(), Vec::new());
    assert_eq!(
        rechecked.certification().reads(&global("five")),
        certification.reads(&global("five")),
    );
    assert_ne!(
        rechecked.certification().reads(&global("identity")),
        None,
        "the judged declaration is in the record beside the adopted ones",
    );
}

/// `alias` respelled: an application that reduces to `Nat`.
const APPLIED_NAT: &str = "((t: Type) => t)(#NatType)";

/// A body read falls with the body: `three` unfolded `alias`, so an `alias` respelled as an application that reduces to `Nat` has `three` judged again. The baseline's record calls `three` partial, which an adopted `three` would keep; judged, it is total and the record says so.
#[test]
fn a_body_read_falls_with_an_edit_to_the_body() {
    let baseline = written();
    let certification = doctored(
        walked(&baseline).certification(),
        &global("three"),
        |certified| Certified {
            totality: Totality::Partial,
            ..certified
        },
    );
    let edited = reading_declarations(APPLIED_NAT, "x");

    let rechecked = walked_over(&edited, &baseline, &certification);

    assert_eq!(rechecked.refusals(), Vec::new());
    assert_eq!(
        rechecked.certification().totality(&global("three")),
        Some(Totality::Total),
    );
}

/// `Vouched : Prop | qed(u : {})`, `lemma : Vouched = ${proof}` after `${mark}`, `spare : Vouched = qed(())`, and `corollary : Vouched = lemma`.
const PROVING: &str = r#"
induct /Vouched: pub Prop
| qed(u: {})
end

${mark}
def /lemma: #{node = InductType} /Vouched() =
    ${proof};

def /spare: #{node = InductType} /Vouched() =
    #{node = Variant} /Vouched/qed(());

def /corollary: #{node = InductType} /Vouched() =
    /lemma;
"#;

/// `Vouched/qed(())`, the proof of `Vouched`.
const QED: &str = "#{node = Variant} /Vouched/qed(())";

/// `qed(())` reached through a redex: another proof of the same statement.
const PROVED_OTHERWISE: &str =
    "((u: #{node = InductType} /Vouched()) => u)(#{node = Variant} /Vouched/qed(()))";

/// [`PROVING`] at `proof`, with `lemma` written by its declaration where `written` and generated as a witness is otherwise: the certifier states it a proof in the first case alone, and it is marked as the module a walk hands back marks it.
fn proving_declarations(proof: &str, written: bool) -> Declarations {
    let mark = match written {
        true => "#{proof = true}",
        false => "#{kind = Witness}",
    };

    read_module(&fill!(PROVING, mark, proof))
}

/// A record of `declarations` in which `corollary` asked for `lemma`'s body: its reads hold `spare`'s signature, which no judgment of `corollary` reads, so a walk that hands the entry back adopted it.
fn asking(declarations: &Declarations) -> Certification {
    doctored(
        walked(declarations).certification(),
        &global("corollary"),
        |certified| Certified {
            reads: Reads {
                signatures: BTreeSet::from([global("lemma"), global("spare")]),
                bodies: BTreeSet::from([global("lemma")]),
            },
            ..certified
        },
    )
}

/// A proof unfolds to nothing whatever its body, so an edit to one moves no read of it: `lemma` proved another way is judged, and `corollary`, whose record says it asked for `lemma`'s body, takes the baseline's verdict.
#[test]
fn a_read_of_a_proofs_body_stands_through_an_edit_to_it() {
    let baseline = proving_declarations(QED, true);
    let certification = asking(&baseline);
    let edited = proving_declarations(PROVED_OTHERWISE, true);

    let rechecked = walked_over(&edited, &baseline, &certification);

    assert_eq!(rechecked.refusals(), Vec::new());
    assert_eq!(
        rechecked.certification().reads(&global("corollary")),
        certification.reads(&global("corollary")),
    );
}

/// The control: generated as a witness is, the same statement is stated no proof and unfolds to its body, and the same edit has `corollary` judged again.
#[test]
fn a_read_of_a_generated_definitions_body_falls_with_an_edit_to_it() {
    let baseline = proving_declarations(QED, false);
    let certification = asking(&baseline);
    let edited = proving_declarations(PROVED_OTHERWISE, false);

    let rechecked = walked_over(&edited, &baseline, &certification);

    assert_eq!(rechecked.refusals(), Vec::new());
    assert_ne!(
        rechecked.certification().reads(&global("corollary")),
        certification.reads(&global("corollary")),
    );
}

/// What a name unfolds to moves with what the certifier states of it though no term does: a `lemma` written by its declaration is stated a proof and one generated none, so one that moves from either to the other is no longer the baseline's, and `corollary`, which asked for its body, is judged again.
#[test]
fn a_read_of_a_body_falls_where_its_definition_starts_or_stops_being_a_proof() {
    for written in [true, false] {
        let baseline = proving_declarations(QED, written);
        let certification = asking(&baseline);
        let edited = proving_declarations(QED, !written);

        let rechecked = walked_over(&edited, &baseline, &certification);

        assert_eq!(rechecked.refusals(), Vec::new());
        assert_ne!(
            rechecked.certification().reads(&global("corollary")),
            certification.reads(&global("corollary")),
            "written in the baseline: {written}",
        );
    }
}

/// `written` with `five : Nat = identity(6)`: the edit both walks below are over.
fn edited_five() -> Declarations {
    let five = declared_item("def /five: #NatType = /identity(6);", "five");

    replaced(&versioned(written()), "five", five)
}

/// A declaration the walk would judge takes a verdict a cabinet holds of its item where every part that verdict read digests as it did: `five` was written, edited and written back, so the baseline's `five` is another item, and the cabinet's record of the first is taken, the mark with it.
#[test]
fn a_declaration_to_judge_takes_a_stores_verdict_where_every_part_it_read_stands() {
    let first = marked();
    let store = Shelf::filed(&written(), &first);
    let baseline = edited_five();
    let certification = walked(&baseline).certification().clone();

    let rechecked = walked_among(&written(), &baseline, &certification, Some(&store));

    assert_eq!(rechecked.refusals(), Vec::new());
    assert_eq!(rechecked.certification(), &first);
}

/// A cabinet's verdict whose reads moved is passed over: the record of `five` says it unfolded `alias`, which is respelled as an application that reduces to `Nat`, so `five`, written back, is judged and files its own reads, as a walk over every declaration does.
#[test]
fn a_stores_verdict_that_read_a_part_since_moved_is_passed_over() {
    let unfolding = doctored(
        walked(&written()).certification(),
        &global("five"),
        |certified| Certified {
            reads: Reads {
                signatures: BTreeSet::from([global("identity")]),
                bodies: BTreeSet::from([global("alias")]),
            },
            ..certified
        },
    );
    let store = Shelf::filed(&written(), &unfolding);
    let baseline = edited_five();
    let certification = walked(&baseline).certification().clone();
    let respelled = reading_declarations(APPLIED_NAT, "x");

    let rechecked = walked_among(&respelled, &baseline, &certification, Some(&store));

    let place = Places::of(&respelled)
        .place(&global("five"))
        .expect("the module declares the name")
        .item();
    let identity = ItemRun::identity(&respelled.items[place]).expect("an item archives");
    assert_eq!(
        store.candidates(Facet::Judgment, &identity).len(),
        1,
        "the cabinet holds a verdict of the item",
    );
    assert_eq!(rechecked.refusals(), Vec::new());
    assert_eq!(
        rechecked.certification(),
        walked(&respelled).certification()
    );
}

/// A cabinet's verdict that compared two recursions whole is passed over where a sibling of a member it named has changed: `same` was filed where `f2` was `f1`, and written again beside a `g2` that answers otherwise it is judged, and refused, as a walk with no cabinet refuses it. Beside the recursions it was filed with it is accepted.
#[test]
fn a_stores_verdict_that_compared_two_recursions_is_passed_over_where_a_sibling_has_changed() {
    let recursions = |zero: &str| fill!(TWO_RECURSIONS_OF_ONE_SHAPE, zero);
    let module = |zero: &str| {
        let recursions = recursions(zero);
        read_module(&fill!(
            "${recursions}${ONE_FUNCTION}",
            recursions,
            ONE_FUNCTION
        ))
    };
    let filed = module("0");
    let store = Shelf::filed(&filed, walked(&filed).certification());
    let refused = |zero: &str| {
        let baseline = read_module(&recursions(zero));
        let certification = walked(&baseline).certification().clone();
        let now = module(zero);
        let place = Places::of(&now)
            .place(&global("same"))
            .expect("the module declares the name")
            .item();
        let identity = ItemRun::identity(&now.items[place]).expect("an item archives");
        assert_eq!(
            store.candidates(Facet::Judgment, &identity).len(),
            1,
            "the cabinet holds a verdict of the item",
        );

        walked_among(&now, &baseline, &certification, Some(&store))
            .refusals()
            .iter()
            .map(|refusal| refusal.name)
            .collect::<Vec<_>>()
    };

    assert_eq!(refused("0"), Vec::new());
    assert_eq!(refused("1"), vec![Some(global("same"))]);
}

/// A cabinet's verdict that read a name nothing in scope holds is passed over: no part of that name can be held to what the record read, so `five`, written back, is judged as a walk with no cabinet judges it.
#[test]
fn a_stores_verdict_that_read_a_name_nothing_holds_is_passed_over() {
    let naming = doctored(
        walked(&written()).certification(),
        &global("five"),
        |certified| {
            let mut reads = certified.reads.clone();
            reads.signatures.insert(global("ghost"));

            Certified { reads, ..certified }
        },
    );
    let store = Shelf::filed(&written(), &naming);
    let baseline = edited_five();
    let certification = walked(&baseline).certification().clone();

    let rechecked = walked_among(&written(), &baseline, &certification, Some(&store));

    assert_eq!(rechecked.refusals(), Vec::new());
    assert_eq!(
        rechecked.certification(),
        walked(&written()).certification()
    );
}

/// Three declarations: `H : Type 5 = ${h_body}` stating its value sort `${h}`, `G : Type 5 = H` stating `${g}`, and `D : (G) -> G = (x) => x`, which reads `G`'s value sort through `sort_of` when it checks its binder.
///
/// `G`'s declared type is `Type 5` in every version, so cumulativity admits an `H` body at any level up to 5; what moves between versions is the *value* sort `H`'s body reaches, which `G` republishes.
const VALUE_SORTS: &str = r#"
#{value_sort = ${h}}
def /H: #{level = 5} Type =
    ${h_body};

#{value_sort = ${g}}
def /G: #{level = 5} Type =
    /H;

def /D: (x: /G) -> /G =
    (x: /G) => x;
"#;

/// [`VALUE_SORTS`]' module at `h_body`, `h` and `g`.
fn value_sort_declarations(h_body: &str, h: &str, g: &str) -> Declarations {
    read_module(&fill!(VALUE_SORTS, h_body, h, g))
}

/// `${name} : Type 5 = ${body}`, stating the sort `${sort}` its value inhabits.
const AN_ALIAS: &str = r#"
#{value_sort = ${sort}}
def /${name}: #{level = 5} Type =
    ${body};
"#;

/// [`AN_ALIAS`] at `name`, `body` and `sort`, as an edit puts it in a version.
fn alias(name: &str, body: &str, sort: &str) -> Item {
    declared_item(&fill!(AN_ALIAS, name, body, sort), name)
}

/// `Type 0`, as Curios/Core writes it.
const TYPE_0: &str = "Type";

/// `Type 4`.
const TYPE_4: &str = "#{level = 4} Type";

/// `Type 5`.
const TYPE_5: &str = "#{level = 5} Type";

/// A reader of a moved `value_sort` is judged again rather than adopted, because the certifier's read-digest ([`read_digest`]) holds the sort a definition states for its value beside its type.
///
/// `H : Type 5` moves from `Nat` (value sort `Type 0`) to `Type 4` (value sort `Type 5`) under a fixed declared type, so the alias `G : Type 5 = H` republishes a value sort that moves `Type 0` → `Type 5` while `G`'s body term, the occurrence of `H`, does not. `D : (G) -> G` reads `G`'s value sort through `sort_of`, so its verdict is a function of a field the digest now covers and the walk asks the reads of it again.
///
/// The first assertion pins the digest directly: two modules whose `G` differs only in `value_sort` digest it apart, signature read and body read alike. The three that follow are what a reader judged again must agree with — the verdict and the record of a whole compile of the same module.
#[test]
fn a_reader_of_a_moved_value_sort_is_judged_again() {
    // The field, read off the digest: `G`'s part digests apart where its value sort is `Type 0` and where it is `Type 5`.
    let [low, high] = [TYPE_0, TYPE_5].map(|sort| {
        let declarations = value_sort_declarations(TYPE_4, TYPE_5, sort);
        // The module as it is written, which the walk would state again.
        AlreadyJudged::with(&declarations, walked(&declarations).certification())
    });
    for body in [false, true] {
        assert_ne!(
            read_digest(&low.globals(), &global("G"), body).expect("G digests"),
            read_digest(&high.globals(), &global("G"), body).expect("G digests"),
            "the read-digest of G holds its value_sort (body read: {body})",
        );
    }

    // The walk: `G`'s republished value sort moves `Type 0` → `Type 5`, `D` reads it, and the edited module is compiled over the baseline.
    let baseline = versioned(value_sort_declarations("#NatType", TYPE_0, TYPE_0));
    let certification = walked(&baseline).certification().clone();
    let edited = replaced(
        &replaced(&baseline, "H", alias("H", TYPE_4, TYPE_5)),
        "G",
        alias("G", "/H", TYPE_5),
    );

    let whole = walked(&value_sort_declarations(TYPE_4, TYPE_5, TYPE_5));
    let over = walked_over(&edited, &baseline, &certification);

    assert_eq!(
        over.refusals(),
        Vec::new(),
        "the edited module is admitted over the baseline, D judged again at G's republished value sort",
    );
    assert_eq!(
        over.refusals(),
        whole.refusals(),
        "a whole compile of the edited module gives D the same verdict",
    );
    assert_eq!(
        over.certification(),
        whole.certification(),
        "and files the record a whole compile files",
    );
}

/// Whoever is handed a member of a recursion is handed the recursion, so what a read of the member's body digests is the recursion whole: its members' names, types and bodies. What a read of its signature digests holds none of a sibling.
#[test]
fn a_read_of_a_members_body_digests_its_whole_recursion() {
    let digest = |text: &str, body: bool| {
        read_digest(
            &already_judged(&read_module(text)).globals(),
            &global("f2"),
            body,
        )
        .expect("a member digests")
        .expect("the module declares it")
    };
    let written = fill!(TWO_RECURSIONS_OF_ONE_SHAPE, zero = "0");
    let siblings_body = fill!(TWO_RECURSIONS_OF_ONE_SHAPE, zero = "1");
    let siblings_type = written.replace(
        "def /g2: (n: #NatType)",
        "def /g2: (n: ((T: Type) => T)(#NatType))",
    );
    let another_recursion = written.replace("def /g1: (n: #NatType)", "def /g1: (m: #NatType)");
    assert_ne!(written, siblings_type);
    assert_ne!(written, another_recursion);

    for (text, moves) in [
        (&siblings_body, true),
        (&siblings_type, true),
        (&another_recursion, false),
    ] {
        assert_eq!(
            digest(text, true) != digest(&written, true),
            moves,
            "{text}"
        );
        assert_eq!(digest(text, false), digest(&written, false), "{text}");
    }
}

/// A sibling under another name is another recursion, though the member's own body names no sibling: which names a recursion holds decides which call a stuck form of it is kept as.
#[test]
fn a_read_of_a_members_body_digests_its_siblings_names() {
    let recursion = |sibling: &str| {
        fill!(
            r#"
#{rec = /f}
def /f: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | k + 1 => /f(k) end;
#{rec = /f}
def /${sibling}: (n: #NatType) -> #NatType =
    (n: #NatType) => /f(n);
"#,
            sibling
        )
    };
    let digest = |sibling: &str| {
        read_digest(
            &already_judged(&read_module(&recursion(sibling))).globals(),
            &global("f"),
            true,
        )
        .expect("a member digests")
    };

    assert_ne!(digest("g"), digest("h"));
}

/// The sort the walk states a definition's value inhabits ([`AsAccepted::definitions`]), where it states one.
fn stated_value_sort(rechecked: &Rechecked<Declarations>, name: &str) -> Option<Term> {
    let place = Places::of(rechecked.declarations())
        .place(&global(name))
        .expect("the module declares the name")
        .item();

    match &rechecked.declarations().items[place] {
        Item::Def(definition) => definition.value_sort.clone().map(curios_core::Sort::term),
        Item::Rec(_) | Item::Nominal(_) | Item::Foreign(_) => None,
    }
}

/// A walk over a baseline states a reader of a moved value sort what a whole compile states it: `L`'s value sort is read off `K`'s published one, which reads `H`'s, so moving `H`'s body to a higher universe moves the sort the walk states of `L` though `L`'s terms stand. What each version said of its sorts is nothing the walk reads.
#[test]
fn a_reader_of_a_moved_value_sort_is_stated_the_sort_a_whole_compile_states() {
    let baseline = versioned(chained_sort_declarations(
        "#NatType", TYPE_0, TYPE_0, TYPE_0,
    ));
    let certification = walked(&baseline).certification().clone();
    // `H`'s body moves `Nat` -> `Type 4`, so its value sort moves `Type 0` -> `Type 5`, and `K` republishes it. `L` is untouched: its terms, `K`'s type and `K`'s body term all stand.
    let edited = replaced(
        &replaced(&baseline, "H", alias("H", TYPE_4, TYPE_0)),
        "K",
        alias("K", "/H", TYPE_0),
    );

    let whole = walked(&edited);
    assert_eq!(stated_value_sort(&whole, "L"), Some(type_at(5)));

    let over = walked_over(&edited, &baseline, &certification);
    assert_eq!(over.refusals(), Vec::new());
    assert_eq!(
        stated_value_sort(&over, "L"),
        stated_value_sort(&whole, "L")
    );
}

/// `M : Type 5 = L` stating `Type 0`: an alias of the warm unit's lying publication, judged by a whole walk with that unit in scope.
const A_LATER_ALIAS: &str = r#"
#{value_sort = Type}
def /M: #{level = 5} Type =
    /L;
"#;

/// A later walk states an alias the sort its value inhabits, whatever the alias says of it: `M : Type 5 = L` saying `Type 0`, where `L` unfolds to a type at `Type 5`, is admitted and stated `Type 5`, read off what the walk over `L`'s unit stated with nothing run.
#[test]
fn a_later_walk_states_an_alias_the_sort_its_value_inhabits() {
    let honest = chained_sort_declarations(TYPE_4, TYPE_5, TYPE_5, TYPE_5);
    let record = walked(&honest).certification().clone();
    let stated = walked(&honest).declarations().clone();
    let scope = AlreadyJudged::with(&stated, &record);
    let later = certified(&read_module(A_LATER_ALIAS), &scope.globals());

    assert_eq!(later.refusals(), Vec::new());
    assert_eq!(stated_value_sort(&later, "M"), Some(type_at(5)));
}

/// `Spin`, a group descending to `Nat`, `Kept`, a type over one of its values, and `slow`, whose type costs three thousand of its unfoldings to read.
const A_TYPE_COSTLY_TO_READ: &str = r#"
#{rec = /Spin}
def /Spin: (n: #NatType) -> Type =
    (n: #NatType) =>
        #{goal = Type}
        match n
        | 0 => #NatType
        | k + 1 => /Spin(k)
        end;

def /Kept: (n: #NatType, x: /Spin(n)) -> Type =
    (n: #NatType, x: /Spin(n)) => #NatType;

def /slow: /Kept(3000, 0) =
    0;
"#;

const ITS_READER: &str = r#"
def /reader: #NatType =
    /slow;
"#;

/// Taking a record reads nothing of its item again, so it is taken at a budget that would not judge the item: `slow`, whose type costs more to read than the walk has, is refused where no cabinet holds a record of it, and stands where one does, at the totality the record files.
#[test]
fn a_record_is_taken_at_a_budget_that_would_not_judge_its_item() {
    const SHORT: u64 = 20_000;

    let filed = read_module(A_TYPE_COSTLY_TO_READ);
    let record = doctored(
        walked(&filed).certification(),
        &global("slow"),
        |certified| Certified {
            totality: Totality::Partial,
            ..certified
        },
    );
    let shelf = Shelf::filed(&filed, &record);
    let baseline = written();
    let certification = walked(&baseline).certification().clone();
    let read = read_module(&fill!(
        "${costly}${reader}",
        costly = A_TYPE_COSTLY_TO_READ,
        reader = ITS_READER
    ));
    let walk = |store| {
        Walks {
            budget: SHORT,
            ..walks()
        }
        .over(&read, &baseline, &certification, store)
    };

    let judged = walk(None);
    assert!(!judged.refusals().is_empty());
    assert!(
        judged
            .refusals()
            .iter()
            .all(|refusal| refusal.name == Some(global("slow")))
    );

    let taken = walk(Some(&shelf));
    assert_eq!(taken.refusals(), Vec::new());
    assert_eq!(
        taken.certification().totality(&global("slow")),
        Some(Totality::Partial)
    );
}

/// `held`'s type names a proof, `lemma`, through `about`; `reader` names neither, and no judgment of `held` reads `spare`.
const HOLDING: &str = r#"
def /spare: #NatType =
    1;

def /lemma: (P: Prop, h: P) -> P =
    (P: Prop, h: P) => h;

def /about: (l: (P: Prop, h: P) -> P) -> Type =
    (l: (P: Prop, h: P) -> P) => #NatType;

def /held: /about(/lemma) =
    ${held};

def /reader: #NatType =
    ${reader};
"#;

/// [`HOLDING`]'s module at `held` and `reader`.
fn holding_declarations(held: &str, reader: &str) -> Declarations {
    read_module(&fill!(HOLDING, held, reader))
}

/// What stating a taken item again read and recorded is no later judgment's: `held`, edited and written back, is taken from a cabinet's record, the mark with it, and `reader`, judged next, files what a walk with no cabinet files of it.
#[test]
fn what_stating_a_taken_item_reads_is_filed_under_no_later_item() {
    let first = walked(&holding_declarations("3", "5"));
    let marked = doctored(first.certification(), &global("held"), |certified| {
        let mut reads = certified.reads.clone();
        reads.signatures.insert(global("spare"));
        Certified { reads, ..certified }
    });
    let store = Shelf::filed(first.declarations(), &marked);
    let baseline = walked(&holding_declarations("4", "5"));
    let edited = holding_declarations("3", "7");

    let rechecked = walked_among(
        &edited,
        baseline.declarations(),
        baseline.certification(),
        Some(&store),
    );

    assert_eq!(rechecked.refusals(), Vec::new());
    assert_eq!(
        rechecked.certification().reads(&global("held")),
        marked.reads(&global("held")),
        "the cabinet's record is taken",
    );
    assert_eq!(
        rechecked.certification().reads(&global("reader")),
        walked(&edited).certification().reads(&global("reader")),
    );
}

/// A group is found in a cabinet by all its walk stated of it, its proofs among it, and is taken so at whatever budget: each here is under a third of what judging the group costs. The same group arriving with no member stated a proof is another item, which no record is of, so nothing is taken on what a module says of itself: it is judged, and refused for the budget.
#[test]
fn a_group_is_taken_from_a_store_as_its_walk_stated_it_and_no_other_way() {
    let module = read_module(A_PROOF_BESIDE_A_COSTLY_MEMBER);
    let filed = Walks {
        budget: 4 * BUDGET,
        ..walks()
    }
    .module(&module);
    assert_eq!(filed.refusals(), Vec::new());
    let stated = filed.declarations();
    let store = Shelf::filed(stated, filed.certification());
    let baseline = walked(&read_module("def /five: #NatType = 5;"));

    for budget in (0..8).map(|doubling| 250 << doubling) {
        let walk = |module: &Declarations| {
            Walks { budget, ..walks() }.over(
                module,
                baseline.declarations(),
                baseline.certification(),
                Some(&store),
            )
        };

        let taken = walk(stated);
        assert_eq!(taken.refusals(), Vec::new(), "{budget}");
        assert_eq!(
            member_proofs(taken.declarations(), "lemma"),
            [false, true, true],
            "{budget}"
        );
        assert!(!walk(&module).refusals().is_empty(), "{budget}");
    }
}

/// `Vouched`, a proposition, `Shown : ${sort} = ${shown}`, and `kept : (h : Shown) -> Nat = (h) => 0`.
const SHOWN: &str = r#"
induct /Vouched: pub Prop
| qed(u: {})
end

def /Shown: ${sort} =
    ${shown};

def /kept: (h: /Shown) -> #NatType =
    (h: /Shown) => 0;
"#;

/// What a certifier stated of an item stands while what it read does. A cabinet holds `kept` judged where `Shown` is a proposition, `h` a proof. Handed so over a baseline where `Shown` is `Nat`, `kept` is judged and `h` is no proof; with `Shown` a proposition again, `h` is one.
#[test]
fn a_stored_mark_stands_only_while_what_it_was_read_off_does() {
    let module = |sort: &str, shown: &str| walked(&read_module(&fill!(SHOWN, sort, shown)));
    let proposition = module("Prop", "#{node = InductType} /Vouched()");
    let data = module("Type", "#NatType");
    let shelf = Shelf::filed(proposition.declarations(), proposition.certification());
    let baseline = versioned(data.declarations().clone());
    let declares = |name: &str| {
        let name = global(name);
        move |item: &&Item| item.declared_names().contains(&name)
    };
    let stated = |name: &str| {
        let items = &proposition.declarations().items;
        items
            .iter()
            .find(declares(name))
            .cloned()
            .expect("declared")
    };
    let binds = |declarations: &Declarations| {
        let rechecked = walked_among(declarations, &baseline, data.certification(), Some(&shelf));
        assert_eq!(rechecked.refusals(), Vec::new());
        match rechecked.declarations().items.iter().find(declares("kept")) {
            Some(Item::Def(kept)) => match &*kept.body {
                Subterm::Func(Func { telescope }) => telescope.proofs(),
                other => panic!("not a function literal: {other:?}"),
            },
            _ => panic!("`kept` is a definition of its own"),
        }
    };

    let arrived = replaced(&baseline, "kept", stated("kept"));
    assert_eq!(binds(&arrived), [false]);
    assert_eq!(binds(&replaced(&arrived, "Shown", stated("Shown"))), [true]);
}

/// `/f(k: Nat) -> ${answer}`, which only calls itself, stating `inhabitant`.
fn a_loop_stating(answer: &str, inhabitant: &str) -> String {
    fill!(
        r#"
#{rec = /f, inhabitant = ${inhabitant}}
def /f: (k: #NatType) -> ${answer} =
    (k: #NatType) => /f(k);
"#,
        answer,
        inhabitant
    )
}

/// What an error is held to.
type Refused<'a> = &'a dyn Fn(&Error) -> bool;

/// A name nothing has declared where it is read: the member's own, one after it, or a definition after the recursion.
fn names(name: &str) -> impl Fn(&Error) -> bool {
    move |error| matches!(error, Error::Undeclared(named) if *named == global(name))
}

/// An inhabitant names `/base`, and an edit takes `/base` away or puts it at another type; and one is itself what an edit moves, to `/later` among others, which stands after the loop and is in the baseline too. The rest of the loop's text stands, and its verdict over the baseline stands with it only where a value is still stated.
#[test]
fn an_inhabitant_is_typed_again_where_it_or_what_it_names_has_changed() {
    let base = |type_: &str, body: &str| {
        fill!(
            "def /base: (k: #NatType) -> ${type_} = (k: #NatType) => ${body};",
            type_,
            body
        )
    };
    let baseline = versioned(read_module(&fill!(
        "${base}\n${f}\ndef /later: (k: #NatType) -> #NatType = (k: #NatType) => 0;",
        base = base("#NatType", "0"),
        f = a_loop_stating("#NatType", "() => /base")
    )));
    let certification = walked(&baseline).certification().clone();
    let undeclared = names("base");
    let later = names("later");

    for (told, replaced_name, item, name, refused) in [
        ("another body", "base", base("#NatType", "1"), "base", None),
        (
            "another type",
            "base",
            base("#BoolType", "true"),
            "base",
            Some((&|error: &Error| matches!(error, Error::Mismatch { .. })) as Refused<'_>),
        ),
        (
            "another name",
            "base",
            "def /other: (k: #NatType) -> #NatType = (k: #NatType) => 0;".to_string(),
            "other",
            Some(&undeclared as Refused<'_>),
        ),
        (
            "another inhabitant",
            "f",
            a_loop_stating("#NatType", "() => (k: #NatType) => 0"),
            "f",
            None,
        ),
        (
            "a definition after it",
            "f",
            a_loop_stating("#NatType", "() => /later"),
            "f",
            Some(&later),
        ),
        (
            "an inhabitant that is none",
            "f",
            a_loop_stating("#NatType", "() => (k: #NatType) => true"),
            "f",
            Some(&|error: &Error| matches!(error, Error::Mismatch { .. })),
        ),
    ] {
        let edited = replaced(&baseline, replaced_name, declared_item(&item, name));
        let rechecked = walked_over(&edited, &baseline, &certification);
        match refused {
            None => assert_eq!(rechecked.refusals(), Vec::new(), "{told}"),
            Some(refused) => assert!(
                refuses(rechecked.refusals(), Some("f"), refused),
                "{told}: {:?}",
                rechecked.refusals()
            ),
        }
    }
}
