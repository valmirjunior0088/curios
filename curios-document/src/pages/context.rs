//! What a page is made of, prepared in Rust so the templates hold loops and conditionals alone: every href is resolved against the page's depth, every anchor named, every fact and keyword decided here, and a template only places them. A signature arrives as lines of segments rather than text, because the marks the record carries are byte ranges and a template cannot slice — and because the segments are what let the template escape every piece itself, so no string reaches a page unescaped.
//!
//! **Everything a page says of one thing is one cluster.** The source that declares it, the facts its source does not show, its note and the way on hang on one trunk, as the parts of a report's block hang on theirs. A declaration is drawn whole where its address is: with each member's note and anchor, and all of its note. Anywhere else a module exposes it, its cluster is its source, the paragraph its note opens with, and the way to where it is whole — the page of the module its name is too, or the path that declares it. A member a module exposes beside its owner is a cluster of the same parts: the line that exposes it, written of it alone, the word for what it is, and the paragraph its note opens with, its name leading to its owner's block.
//!
//! **An anchor is a name the page's entries cannot share.** An entry is anchored by its name and its member beneath it, `Shape/circle`, a field as a projection writes it, `Shape.radius`. The declaration a page opens on is the page itself and takes no anchor, and its members take theirs under a leading joint, `/circle` and `.radius`, which no name begins with; a witness is anchored by its head and the module that declares it, and the two sections by keywords, which no declaration is named: what the path exposes by `pub`, and its witnesses by `satisfy`.

use {
    super::{Bundle, Paragraph, Span, paragraphs, spans, texts},
    crate::{
        Cut, Declaration, Entry, Kind, Marked, Member, ModuleDocumentation, Signature, Totality,
    },
    askama::Template,
    curios_common::{Class, Keyword, Qualifier},
    std::ops::Range,
};

/// The version every page's footer names: the compiler's.
const VERSION: &str = env!("CARGO_PKG_VERSION");

/// How many rows the list of what a page holds may have and still stand in view beside the page; a longer one stands at the top of the page, so that no list scrolls on its own.
const IN_VIEW: usize = 22;

/// The anchor of a page's section of what its path exposes: the keyword a module exposes a name by, which no declaration is named.
const EXPOSES: &str = "pub";

/// The anchor of a page's section of witnesses: the keyword, which no declaration is named.
const WITNESSES: &str = "satisfy";

/// One path's page, the root's doubling as the landing page.
#[derive(Template)]
#[template(path = "page.html")]
pub struct Page {
    /// `../` per directory below the bundle: what every link to the bundle's root is prefixed with.
    root: String,
    /// The path, `/std/Option`; the landing page's is the prefix itself.
    path: String,
    /// The unit's name, as the heading's first segment spells it.
    unit: String,
    crumbs: Vec<Crumb>,
    /// The unit's description on the landing page, and elsewhere what the module says of itself, where the declaration the page opens on does not say the same.
    subtitle: Vec<Paragraph>,
    /// The declaration at the path, where the module above exposes one there.
    subject: Option<Cluster>,
    /// How many names and modules the path exposes, `23 names · 2 modules`.
    counts: String,
    /// What the path exposes, each by its name and the paragraph its note opens with, where it exposes more than one thing.
    brief: Vec<Brief>,
    /// What the path exposes in full, in the order its module writes it, the modules that are no declaration after.
    entries: Vec<Cluster>,
    /// The witnesses the module declares, in the order it writes them.
    witnesses: Vec<WitnessRow>,
    /// The unit's paths that have a page, the branch this page is on opened.
    rail: Vec<RailRow>,
    /// What the page holds, by name: its witnesses stand after, each by what it witnesses.
    holds: Vec<Held>,
    /// Whether the list of what the page holds is too long to stand in view ([`IN_VIEW`]).
    long: bool,
    version: &'static str,
}

/// One segment of the heading, which is the path the page sits under: a link for every path above it, plain text for the page itself.
struct Crumb {
    text: String,
    href: Option<String>,
}

/// One path in the rail.
struct RailRow {
    /// How far below the root's own paths the path is: what the row is indented by.
    depth: usize,
    /// The keyword of the declaration at the path, or `mod` where it is a module alone.
    keyword: &'static str,
    name: String,
    href: String,
    current: bool,
    /// Whether the page is at the path or beneath it: the paths beneath an open one are listed under it.
    open: bool,
}

/// One thing a page holds, in the list beside it.
struct Held {
    keyword: &'static str,
    name: String,
}

/// One thing a path exposes, in brief.
struct Brief {
    keyword: &'static str,
    name: String,
    /// The paragraph its note opens with.
    said: Option<Paragraph>,
}

/// Everything a page says of one thing: the source that declares it, the facts its source does not show, its note, and the way on.
struct Cluster {
    /// The name a link lands on; none for the declaration the page opens on, which is the page.
    anchor: Option<String>,
    /// The head, each line as the printer laid it out.
    head: Vec<Line>,
    members: Vec<MemberBlock>,
    /// What closes the block, `end` or a brace; empty where the declaration writes no block.
    closer: Vec<Line>,
    facts: Vec<Fact>,
    prose: Vec<Paragraph>,
    /// The page of the module this name is too.
    door: Option<Door>,
    /// The path it is whole at, where that is not this page and no [`Door`] leads there.
    home: Option<Origin>,
}

/// One line of a signature: how far the printer indented it, and its segments, which begin past that indent.
struct Line {
    indent: usize,
    segments: Vec<Segment>,
}

impl Line {
    /// The spaces the printer indented the line by, which a page writes as they are, so that a signature copied off it is indented as its source is.
    fn lead(&self) -> String {
        " ".repeat(self.indent)
    }
}

/// One constructor, field or method in its declaration's block, or the superclass edge a concept lists among them.
struct MemberBlock {
    /// The name a link lands on ([`member_anchor`]); none for an anonymous member, and none where the block is shown apart from where its declaration is whole, which is where a member is linked.
    anchor: Option<String>,
    /// The column a note under the member stands at: under its name as written.
    note: usize,
    lines: Vec<Line>,
    notes: Vec<Paragraph>,
}

/// A fact of a declaration its source does not show, or shows in one word easily passed over: the word a report says it in, how its pill is drawn, and what it means.
struct Fact {
    word: String,
    /// `squared` for what a thing is where its line does not say it, `plain` for a straight outline, nothing for a dashed one.
    drawing: &'static str,
    meaning: &'static str,
}

/// The way from a name to the page of the module it is too.
struct Door {
    /// The name, written after `pub mod`; none where the cluster is the module's own line, which already says it.
    name: Option<String>,
    counts: String,
    href: String,
}

/// A path a cluster points at, and the link that reaches it where the bundle draws it.
struct Origin {
    text: String,
    href: Option<String>,
}

/// A piece of a printed signature: text, a span the printer set apart, painted by its class's name and linked where it names a declaration in this bundle, or the name the signature declares. In a line ([`lines`]) a text ends at each of its spaces, which is where a page may fold the line.
enum Segment {
    Text(String),
    Marked {
        class: &'static str,
        text: String,
        href: Option<String>,
        /// What the word means, said on it where no page of it is linked to: a sort's ([`sort_meaning`]).
        title: Option<&'static str>,
    },
    Declared(String),
}

/// One `satisfy` on a page: its head with its links, who wrote its body, the note written above it, and what it witnesses.
struct WitnessRow {
    anchor: String,
    lines: Vec<Line>,
    /// Who wrote its body, said both ways since a head leaves the body out: `derived` where the compiler did, `authored` where its author did.
    fact: Fact,
    prose: Vec<Paragraph>,
    /// What the list of what the page holds names it by ([`witnessed`]).
    witnessed: String,
}

/// The page of `module` in `bundle`, with every link resolved from where the page sits.
pub fn page(bundle: &Bundle<'_>, module: &ModuleDocumentation) -> Page {
    let record = bundle.record;
    let depth = bundle.depth(&module.path);
    let root = "../".repeat(depth);
    let landing = module.path == record.prefix;

    // The unit, then each path above this one, each a link; the page itself is plain.
    let prefix = record.prefix.segments().len();
    let mut crumbs = vec![Crumb {
        text: record.prefix.last().to_string(),
        href: (!landing).then(|| "index.html".to_string()),
    }];
    let below = &module.path.segments()[prefix..];
    for (index, segment) in below.iter().enumerate() {
        let last = index + 1 == below.len();
        let ancestor = Qualifier::from(&module.path.segments()[..prefix + index + 1]);
        crumbs.push(Crumb {
            text: segment.to_string(),
            href: (!last).then(|| bundle.page_path(&ancestor)),
        });
    }

    let subject = bundle.subject(&module.path);
    let subtitle = match (landing, subject) {
        (true, _) => record
            .description
            .as_deref()
            .map(|description| Paragraph {
                spans: spans(description),
            })
            .into_iter()
            .collect(),
        // A module's note and its declaration's are two notes of one path: the page says the first where the second does not open with it.
        (false, Some(subject))
            if texts(subject.prose.as_deref()).starts_with(&texts(module.prose.as_deref())) =>
        {
            Vec::new()
        }
        (false, _) => paragraphs(module.prose.as_deref()),
    };

    let mut entries = Vec::new();
    let mut brief = Vec::new();
    let mut holds = Vec::new();
    for listed in bundle.exposed(module) {
        match listed {
            Entry::Declaration(declaration) => {
                brief.push(Brief {
                    keyword: keyword(declaration.kind),
                    name: declaration.name.clone(),
                    said: opening(declaration.prose.as_deref()),
                });
                holds.push(Held {
                    keyword: keyword(declaration.kind),
                    name: declaration.name.clone(),
                });
                entries.push(entry(bundle, depth, module, declaration));
            }
            // Each member a line exposes stands where the line does, alone and by its name, as any name the path exposes does.
            Entry::Exposure(line) => {
                let owner = bundle.declared(&line.owner);
                for (name, alone) in line.names.iter().zip(&line.alone) {
                    let said = owner
                        .and_then(|owner| owner.members.iter().find(|member| member.name == *name))
                        .and_then(|member| member.prose.as_deref());
                    brief.push(Brief {
                        keyword: Keyword::Use.spelling(),
                        name: name.clone(),
                        said: opening(said),
                    });
                    holds.push(Held {
                        keyword: Keyword::Use.spelling(),
                        name: name.clone(),
                    });
                    entries.push(exposed(bundle, depth, name, alone, owner, said));
                }
            }
        }
    }
    // The modules that are no declaration stand after the names, as a block lists them.
    for child in bundle.lone(module) {
        let name = child.last().to_string();
        let said = bundle.module(child).and_then(|page| page.prose.as_deref());
        brief.push(Brief {
            keyword: Keyword::Mod.spelling(),
            name: name.clone(),
            said: opening(said),
        });
        holds.push(Held {
            keyword: Keyword::Mod.spelling(),
            name: name.clone(),
        });
        entries.push(lone(bundle, depth, child, name, said));
    }
    // One thing needs no list before it.
    if brief.len() < 2 {
        brief.clear();
    }

    // The witnesses the module declares, in the order it writes them, whatever each takes part in: a witness stands on one page, where it is written.
    let witnesses = module
        .declarations()
        .filter(|declaration| declaration.kind == Kind::Witness)
        .map(|declaration| witness(bundle, depth, &module.path, declaration))
        .collect::<Vec<_>>();

    Page {
        root,
        path: module.path.join(),
        unit: record.prefix.last().to_string(),
        crumbs,
        subtitle,
        subject: subject.map(|subject| Cluster {
            anchor: None,
            ..whole(bundle, depth, subject, true)
        }),
        counts: bundle.counts(module),
        brief,
        entries,
        rail: rail(bundle, &module.path),
        // The witnesses' line is a row of the list, and so is each witness.
        long: holds.len() + witnesses.len() + usize::from(!witnesses.is_empty()) > IN_VIEW,
        holds,
        witnesses,
        version: VERSION,
    }
}

/// The rail of the page at `path`: the root's paths that have a page, and under each one the page is at or beneath, its own.
fn rail(bundle: &Bundle<'_>, path: &Qualifier) -> Vec<RailRow> {
    fn level(
        bundle: &Bundle<'_>,
        path: &Qualifier,
        parent: &Qualifier,
        depth: usize,
        rows: &mut Vec<RailRow>,
    ) {
        let Some(page) = bundle.module(parent) else {
            return;
        };
        for child in bundle.doors(page) {
            let open = path.is_within(&child);
            rows.push(RailRow {
                depth,
                keyword: bundle
                    .subject(&child)
                    .map_or(Keyword::Mod.spelling(), |subject| keyword(subject.kind)),
                name: child.last().to_string(),
                href: bundle.page_path(&child),
                current: child == *path,
                open,
            });
            if open {
                level(bundle, path, &child, depth + 1, rows);
            }
        }
    }

    let mut rows = Vec::new();
    level(bundle, path, &bundle.record.prefix, 0, &mut rows);
    rows
}

/// The paragraph a note opens with.
fn opening(prose: Option<&[String]>) -> Option<Paragraph> {
    paragraphs(prose).into_iter().next()
}

/// The cluster of a declaration `module` exposes: whole where this page is its address, and otherwise its source, the paragraph its note opens with and the way to where it is whole.
fn entry(
    bundle: &Bundle<'_>,
    depth: usize,
    module: &ModuleDocumentation,
    declaration: &Declaration,
) -> Cluster {
    let path = module.path.with(&declaration.name);
    let door = bundle.module(&path).map(|page| Door {
        name: Some(declaration.name.clone()),
        counts: bundle.counts(page),
        href: format!("{}{}", "../".repeat(depth), bundle.page_path(&path)),
    });
    if door.is_none() && declaration.named == Some(module.path.declaring(&declaration.name)) {
        return whole(bundle, depth, declaration, false);
    }

    Cluster {
        members: members(bundle, depth, declaration, None),
        prose: opening(declaration.prose.as_deref()).into_iter().collect(),
        // The page of the module the name is too is where it is whole; the path that declares it is said where it has no such page.
        home: declaration
            .named
            .filter(|_| door.is_none())
            .map(|named| Origin {
                text: bundle.held(&named),
                href: bundle.href(depth, &named),
            }),
        door,
        ..whole(bundle, depth, declaration, false)
    }
}

/// The cluster of a declaration drawn whole: its head, its block with each member's note and anchor, its facts and its note. `subject` says it is what the page opens on, which decides its member anchors ([`member_anchor`]).
fn whole(bundle: &Bundle<'_>, depth: usize, declaration: &Declaration, subject: bool) -> Cluster {
    let drawn = drawn(declaration);

    Cluster {
        anchor: Some(declaration.name.clone()),
        head: lines(
            segments(bundle, depth, &drawn.head),
            Some(&declaration.name),
        ),
        members: members(bundle, depth, declaration, Some(subject)),
        closer: lines(segments(bundle, depth, &drawn.closer), None),
        facts: facts(declaration),
        prose: paragraphs(declaration.prose.as_deref()),
        door: None,
        home: None,
    }
}

/// A declaration's signature cut where its members' lines begin, as a page draws it ([`Cut`]).
struct Drawn {
    head: Signature,
    members: Vec<Signature>,
    closer: Signature,
}

/// [`Drawn`] of `declaration`.
fn drawn(declaration: &Declaration) -> Drawn {
    let signature = &declaration.signature;
    let cut = Cut::of(
        &signature.text,
        &declaration
            .members
            .iter()
            .map(Member::at)
            .collect::<Vec<_>>(),
    );
    let within = |range: &Range<usize>| signature.within(range.start, range.end);

    Drawn {
        head: within(&cut.head),
        members: cut.members.iter().map(within).collect(),
        closer: within(&cut.closer),
    }
}

/// The members of `declaration`'s block as the source writes them, each on the lines the printer laid it out on, with its anchor and its notes, a note standing under the member's name as written: past a constructor's bar, flush with a field or a method.
fn members(
    bundle: &Bundle<'_>,
    depth: usize,
    declaration: &Declaration,
    noted: Option<bool>,
) -> Vec<MemberBlock> {
    declaration
        .members
        .iter()
        .zip(drawn(declaration).members)
        .map(|(member, signature)| {
            let first = signature.text.lines().next().unwrap_or_default();
            let named = (!member.name.is_empty())
                .then(|| first.find(member.name.as_str()))
                .flatten()
                .unwrap_or(first.len() - first.trim_start_matches(' ').len());

            MemberBlock {
                anchor: noted
                    .filter(|_| !member.name.is_empty())
                    .map(|subject| member_anchor(declaration, member, subject)),
                note: first[..named].chars().count(),
                lines: lines(segments(bundle, depth, &signature), None),
                notes: match noted {
                    Some(_) => paragraphs(member.prose.as_deref()),
                    None => Vec::new(),
                },
            }
        })
        .collect()
}

/// What joins a member of a declaration of `kind` to its owner: a field is written as a projection writes it, and a constructor or a method under its owner's path.
pub fn joint(kind: Kind) -> char {
    match kind {
        Kind::Structure => '.',
        _ => '/',
    }
}

/// The anchor of `member` in `owner`'s block where it is whole: under its owner's name, `Shape/circle` or `Shape.radius`, and under the joint alone, `/circle` or `.radius`, where `subject` says the owner is what the page opens on — which no entry's anchor is, since no name begins with a joint.
pub fn member_anchor(owner: &Declaration, member: &Member, subject: bool) -> String {
    let joint = joint(owner.kind);
    match subject {
        true => format!("{joint}{}", member.name),
        false => format!("{}{joint}{}", owner.name, member.name),
    }
}

/// The cluster of a member a module exposes beside its owner, `name` of `owner`: the line that exposes it, written of it alone, what it is in one word, and the paragraph its note opens with. Its name on that line leads to where it is whole, its owner's block.
fn exposed(
    bundle: &Bundle<'_>,
    depth: usize,
    name: &str,
    alone: &Signature,
    owner: Option<&Declaration>,
    said: Option<&[String]>,
) -> Cluster {
    Cluster {
        anchor: Some(name.to_string()),
        head: lines(segments(bundle, depth, alone), None),
        members: Vec::new(),
        closer: Vec::new(),
        facts: owner.and_then(membership).into_iter().collect(),
        prose: opening(said).into_iter().collect(),
        door: None,
        home: None,
    }
}

/// What a member of `owner` is, which the line that exposes it does not say: a constructor of an inductive, a method of a concept.
fn membership(owner: &Declaration) -> Option<Fact> {
    let fact = |word: &str, meaning| Fact {
        word: word.to_string(),
        drawing: "squared",
        meaning,
    };
    match owner.kind {
        Kind::Inductive => Some(fact(
            "constructor",
            "a constructor of its type: it builds a value of the type, and a match takes one apart",
        )),
        Kind::Concept => Some(fact(
            "method",
            "a method of its concept: each witness of the concept defines it",
        )),
        Kind::Definition | Kind::Structure | Kind::Witness | Kind::Foreign => None,
    }
}

/// The cluster of `child`, a module that is no declaration, named `name`: the line that declares it, the paragraph its note opens with, and the way to its page with what it exposes.
fn lone(
    bundle: &Bundle<'_>,
    depth: usize,
    child: &Qualifier,
    name: String,
    said: Option<&[String]>,
) -> Cluster {
    let word = |keyword: Keyword| Segment::Marked {
        class: keyword.class().name(),
        text: keyword.spelling().to_string(),
        href: None,
        title: None,
    };

    Cluster {
        anchor: Some(name.clone()),
        head: vec![Line {
            indent: 0,
            segments: vec![
                word(Keyword::Pub),
                Segment::Text(" ".to_string()),
                word(Keyword::Mod),
                Segment::Text(" ".to_string()),
                Segment::Declared(name),
            ],
        }],
        members: Vec::new(),
        closer: Vec::new(),
        facts: Vec::new(),
        prose: opening(said).into_iter().collect(),
        door: bundle.module(child).map(|page| Door {
            name: None,
            counts: bundle.counts(page),
            href: format!("{}{}", "../".repeat(depth), bundle.page_path(child)),
        }),
        home: None,
    }
}

/// The row of a witness the module `module` declares.
fn witness(
    bundle: &Bundle<'_>,
    depth: usize,
    module: &Qualifier,
    declaration: &Declaration,
) -> WitnessRow {
    WitnessRow {
        anchor: witness_anchor(module, declaration),
        lines: lines(segments(bundle, depth, &declaration.signature), None),
        fact: match declaration.derived {
            true => Fact {
                word: "derived".to_string(),
                drawing: "",
                meaning: "the compiler writes its body",
            },
            false => Fact {
                word: "authored".to_string(),
                drawing: "plain",
                meaning: "its author writes its body",
            },
        },
        prose: paragraphs(declaration.prose.as_deref()),
        witnessed: witnessed(&declaration.signature.text),
    }
}

/// What a witness witnesses, as its head writes it, on one line: what follows the head's arrow, and what follows its keyword where it takes no parameters, `Eql(List(A))` of `satisfy (@A: Type, use Eql(A)) -> Eql(List(A))`. The arrow is the one outside every bracket: one inside is a function type among what the head is applied to.
pub fn witnessed(head: &str) -> String {
    let whole = head
        .strip_prefix(Keyword::Satisfy.spelling())
        .unwrap_or(head);
    let mut depth = 0usize;
    let mut from = 0;
    for (at, character) in whole.char_indices() {
        match character {
            '(' | '{' | '[' => depth += 1,
            ')' | '}' | ']' => depth = depth.saturating_sub(1),
            '-' if depth == 0 && whole[at..].starts_with("->") => from = at + "->".len(),
            _ => {}
        }
    }

    whole[from..]
        .split_whitespace()
        .collect::<Vec<_>>()
        .join(" ")
}

/// The anchor of a witness the module `module` declares: its head as a page prints it, with its spaces dropped, then the module, `satisfyShow(Error)@/std/Io`. A head is written in its module's names, so two modules may write one text of two types, and a page lists the witnesses of many; within a module coherence admits one witness of a concept at a head, so the two together name it on every page, whatever is declared above it.
pub fn witness_anchor(module: &Qualifier, declaration: &Declaration) -> String {
    let head = declaration
        .signature
        .text
        .split_whitespace()
        .collect::<String>();

    format!("{head}@{}", module.join())
}

/// The facts of a declaration its source does not show, in one order: how its representation stands, said both ways since the source says either by one `pub` or its absence; what kind of thing the compiler provides where no source declares it; whether a search for a proof applies it by itself; whether it is proven total, said both ways too; and how many laws such a search has of it, a count of none unsaid.
fn facts(declaration: &Declaration) -> Vec<Fact> {
    let fact = |word: &str, drawing, meaning| Fact {
        word: word.to_string(),
        drawing,
        meaning,
    };
    let representation = match (declaration.kind, declaration.opaque) {
        (Kind::Inductive | Kind::Structure, false) => Some(fact(
            "transparent",
            "plain",
            "its representation is public: a consumer can write its constructors or fields",
        )),
        (Kind::Inductive | Kind::Structure, true) => Some(fact(
            "opaque",
            "",
            "its representation is kept: only its declaring subtree can write its constructors or fields",
        )),
        (Kind::Concept, false) => Some(fact(
            "unsealed",
            "plain",
            "its representation is public: a consumer can declare a witness of it",
        )),
        (Kind::Concept, true) => Some(fact(
            "sealed",
            "",
            "its representation is kept: only its declaring subtree can declare a witness of it",
        )),
        (Kind::Definition | Kind::Witness | Kind::Foreign, _) => None,
    };
    // What kind of thing a declaration adopted out of a root no consumer names is: the word that root's owner chose.
    let adopted = declaration.chip.as_deref().map(|word| {
        fact(
            word,
            "squared",
            "the compiler provides it: no source a consumer can read declares it",
        )
    });
    let law = declaration.law.then(|| {
        fact(
            "law",
            "plain",
            "the search for a proof applies it with no line that names it",
        )
    });
    let laws = (declaration.laws > 0).then(|| {
        fact(
            &format!("laws: {}", declaration.laws),
            "plain",
            "how many laws of it the search for a proof applies with no line that names one",
        )
    });
    let total = declaration.totality.map(|totality| match totality {
        Totality::Total => fact(
            "total",
            "plain",
            "proven total: it answers on every input that total functions build, and an Io it answers is a description, whose run may not end",
        ),
        Totality::Partial => fact("partial", "", "a definition it reaches is not shown to end"),
        Totality::Unfounded => fact(
            "unfounded",
            "",
            "its own recursion is not shown to end, so no type computes through it",
        ),
    });

    [representation, adopted, law, total, laws]
        .into_iter()
        .flatten()
        .collect()
}

/// What a sort word means, said on the word, which names no declaration a page could link to.
fn sort_meaning(word: &str) -> Option<&'static str> {
    match word {
        "Type" => Some("the sort of types whose values a program computes with"),
        "Prop" => Some(
            "the sort of propositions: any two proofs of one are equal, so a proof is erased and only that it exists matters",
        ),
        "Sort" => Some("a sort the caller decides, Type or Prop, by what it hands"),
        _ => None,
    }
}

/// The signature cut at its marks: a mark within the unit is a link, one outside it a name, and the text between them is words, of which the keywords are set apart.
fn segments(bundle: &Bundle<'_>, depth: usize, signature: &Signature) -> Vec<Segment> {
    let mut segments = Vec::new();
    let mut at = 0;
    for mark in &signature.marks {
        plain(&signature.text[at..mark.start], &mut segments);
        let text = signature.text[mark.start..mark.end].to_string();
        segments.push(match &mark.marked {
            Marked::Word(class) => Segment::Marked {
                class: class.name(),
                title: (*class == Class::Sort)
                    .then(|| sort_meaning(&text))
                    .flatten(),
                text,
                href: None,
            },
            // A name the compilation does not class keeps the page's own word for a name.
            Marked::Name {
                class,
                referent,
                within,
            } => Segment::Marked {
                class: class.map_or("name", Class::name),
                text,
                href: within.then(|| bundle.href(depth, referent)).flatten(),
                title: None,
            },
        });
        at = mark.end;
    }
    plain(&signature.text[at..], &mut segments);
    segments
}

/// `segments` as the lines the printer laid them out in, each with the indent it was given, its first among them, and its text beginning past it ([`Line::lead`]); none for no text.
fn lines(segments: Vec<Segment>, declared: Option<&str>) -> Vec<Line> {
    if segments.is_empty() {
        return Vec::new();
    }
    let mut lines = vec![Line {
        indent: 0,
        segments: Vec::new(),
    }];
    let mut declared = declared.filter(|name| !name.is_empty());
    for segment in segments {
        let Segment::Text(text) = segment else {
            lines
                .last_mut()
                .expect("a signature has a line")
                .segments
                .push(segment);
            continue;
        };
        for (index, mut part) in text.split('\n').enumerate() {
            let indent = part.len() - part.trim_start_matches(' ').len();
            if index > 0 {
                part = &part[indent..];
                lines.push(Line {
                    indent,
                    segments: Vec::new(),
                });
            } else if let Some(first) = lines
                .last_mut()
                .filter(|line| line.indent == 0 && line.segments.is_empty())
            {
                // A part of a block cut where its line begins opens on the indent its line was given, as every later line does.
                part = &part[indent..];
                first.indent = indent;
            }
            let line = &mut lines.last_mut().expect("a signature has a line").segments;
            let words = part.trim_start_matches(' ');
            // The first text that is more than spaces is where the name stands, or the signature declares none by it.
            if let Some(name) = declared.filter(|_| !words.is_empty()) {
                declared = None;
                if let Some(after) = words.strip_prefix(name)
                    && !after.starts_with(|next: char| next.is_alphanumeric() || next == '_')
                {
                    folding(&part[..part.len() - words.len()], line);
                    line.push(Segment::Declared(name.to_string()));
                    folding(after, line);
                    continue;
                }
            }
            folding(part, line);
        }
    }
    lines
}

/// `text` appended to `out` as the text of a line, one segment to each space: a page folds a line too wide for it after a space and nowhere else, so that an arrow, a path and a call with its arguments' opening each stay whole.
fn folding(text: &str, out: &mut Vec<Segment>) {
    for piece in text.split_inclusive(' ') {
        match out.last_mut() {
            // What follows a text that ends at no space is the rest of its word.
            Some(Segment::Text(before)) if !before.ends_with(' ') => before.push_str(piece),
            _ => out.push(Segment::Text(piece.to_string())),
        }
    }
}

/// The keyword a declaration is written with.
pub fn keyword(kind: Kind) -> &'static str {
    match kind {
        Kind::Definition => Keyword::Def,
        Kind::Inductive => Keyword::Induct,
        Kind::Structure => Keyword::Struct,
        Kind::Concept => Keyword::Concept,
        Kind::Witness => Keyword::Satisfy,
        Kind::Foreign => Keyword::Foreign,
    }
    .spelling()
}

/// `text` as a plain segment, joined to the plain segment before it when there is one.
fn plain(text: &str, out: &mut Vec<Segment>) {
    if text.is_empty() {
        return;
    }
    match out.last_mut() {
        Some(Segment::Text(before)) => before.push_str(text),
        _ => out.push(Segment::Text(text.to_string())),
    }
}

#[cfg(test)]
mod tests;
