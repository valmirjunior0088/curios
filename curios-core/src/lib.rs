//! Curios/Core: the term representation both checkers build on.
//!
//! This crate holds **what a term is** and nothing that judges one. It defines [`Term`]/[`Subterm`] and its locally-nameless binder discipline ([`Scope`], [`Telescope`], [`Bound`]), the intrinsic roster ([`Intrinsic`]) with its free-monoid spine algebra and its folds ([`reduce_intrinsic`]), algebraic universe [`Level`]s and the [`UniverseContext`] declarations generalize into, the nominal registry entries ([`InductDecl`], [`StructDecl`], [`ConceptDecl`]) and the [`Polarity`] lattice they carry, the [`Size`] lattice and [`CallMatrix`] a certifier's record grades a definition's applications by, the finished-program shape both checkers walk ([`Definitions`], [`Program`], [`Item`], [`Definition`]), compiler names, and what a unit's names are spelled by ([`Lexicon`]).
//!
//! The judgments live on either side of it, as `README.md` states. `curios-analysis` holds the rules both checkers run and `curios-cert` the certifier that only one of them does — together, every rule that can admit a program — and `curios-elab` holds everything that makes *Curios* work: elaboration, unification, zonking, witness resolution, erasure, and the universe *solver*. Both depend on this crate and never the reverse. A [`UniverseContext`] is data the elaborator's solver infers over, whose satisfiability both checkers decide by one procedure of `curios-analysis`, and [`Reducer`] is the seam between a fold's arithmetic and a checker's reduction strategy; both lines are `README.md`'s decisions.
//!
//! One module is not trusted, `builders` — the constructors the surface lowering and the elaborator both build terms with, such as [`str_literal`] and [`Term::num_lit`] — and why it lives here is `README.md`'s decision. It cannot admit a bad program: no judgment calls a builder. A term is written by `curios-surface`, and a crate below it writes one through the [`Notation`] its reporter hands it.
//!
//! The crate is a flat module space: every module re-exports at the root, so consumers use `curios_core::Term`, not paths into the modules.

mod scope;
use scope::*;
pub use scope::{
    Advance, ArchivedBinding, ArchivedLabel, ArchivedMany, ArchivedOne, ArchivedScope,
    ArchivedTelescope, ArchivedTwo, ArchivedVar, ArchivedWidth, Arity, Binding, Bound, Cursor,
    Entry, Label, Link, Lockstep, Many, NodeMemo, One, ProofBinders, Scope, Shaped, Sharing, Step,
    Telescope, Traverse, Two, Var, Visit, Visitor, Width, instantiate_qualities,
    instantiate_universes, open_quality, rewrite_universe_levels, rewrite_universe_qualities,
    stamp_declaration_instance, substitute_universe_metas, universe_metas, universe_params,
};

mod concept;
pub use concept::{ArchivedConceptDecl, ConceptDecl, method_labels, method_spelling};

mod items;
use items::*;
pub use items::{
    ArchivedItemlessModule, ArchivedOutlines, Arranged, Changes, ItemPlaces, ItemVector, Itemless,
    ItemlessModule, Items, Iter, Outlines, WithoutItems,
};

mod item_run;
pub use item_run::{ArchivedItemRun, ItemRun};

mod read_table;
pub use read_table::{ArchivedReadTable, ReadEntry, ReadTable};

mod declarations;
pub use declarations::Declarations;

mod definitions;
pub use definitions::{
    Abroad, ArchivedAbroad, ArchivedCertification, ArchivedCertified, ArchivedDeclared,
    ArchivedDefinition, ArchivedDefinitionKind, ArchivedDefinitions, ArchivedItem, ArchivedNominal,
    ArchivedNominals, ArchivedParameterField, ArchivedRead, ArchivedReads, ArchivedRecDefinition,
    ArchivedRecItem, ArchivedTotality, Certification, Certified, Concluded, Declared, Definition,
    DefinitionKind, Definitions, Entrypoint, HeldReads, Item, Made, MadeKind, Nominal, Nominals,
    ParameterField, Positional, Program, Read, ReadBy, ReadRecord, Reads, RecDefinition, RecItem,
    Revision, Totality, former_spelling, free_locals_of, open_positions_of,
    validate_stored_identities,
};

mod places;
pub use places::{GroupAt, LetAt, Place, Places};

mod order;
pub use order::{
    ArchivedOrder, ArchivedOrderTable, ArchivedTabledReach, Order, OrderTable, OrderTabling, Reach,
    Revised, TabledReach,
};

mod atoms;
pub use atoms::same_atom;
use atoms::*;

mod linear;
pub use linear::{Aligned, LinearView, LinearViews};

mod nat;
use nat::*;
pub use nat::{ArchivedNat, Nat};

mod int;
use int::*;
pub use int::{int_has_stuck_product, int_normalize, int_same, int_stuck_product};

mod lattice;
pub use lattice::Extremum;
use lattice::*;

mod universe;
pub use universe::{
    ArchivedLevel, ArchivedLevelHead, ArchivedQuality, ArchivedQualityMetaId, ArchivedQualityParam,
    ArchivedSortForm, ArchivedUniverseConstraint, ArchivedUniverseContext, ArchivedUniverseMetaId,
    ArchivedUniverseParam, ArchivedUniverseRole, ArchivedUniverses, Level, LevelHead, Quality,
    QualityMetaId, QualityParam, SortForm, UniverseConstraint, UniverseConstraintOrigin,
    UniverseContext, UniverseError, UniverseMetaId, UniverseParam, UniverseRole, Universes,
    WrittenSort, held_at, inconsistent_sort, instantiated_on, names_a_proposition,
    through_a_local_definition,
};

mod intrinsic;
pub use intrinsic::{
    ArchivedIntrinsic, Declaration, Division, Intrinsic, IntrinsicHead, Operand, Operands,
    Produced, Signature, foreign_operands, foreign_produced, foreign_signature, wire_term,
};

mod spine;
use spine::*;
pub use spine::{
    WordContents, leading_element, peel_commutative, peel_comparison, peel_intrinsic,
    peel_lattice_leaf, peel_monomial, peel_spine, word_contents,
};

mod words;
use words::*;

mod free_monoid;
use free_monoid::*;
pub use free_monoid::{FreeMonoid, Layer};

mod cost;
pub use cost::{Category, Cost};

mod consumption;
pub use consumption::Consumption;

mod reduce;
use reduce::*;
pub use reduce::{
    Exhaustion, Probe, ProbeSpellings, ReduceError, Reducer, align_comparisons, bool_value,
    decide_bool, eta_head, is_bool_connective, normalize_bool, probe_spellings, project_literal,
    reduce_intrinsic, switch_arm,
};

mod machine;
pub use machine::{
    AsideAnswers, ClosedHost, ClosedMemo, Demand, accelerable, lasting, reduce_closed,
    value_former, weak_head_value,
};

mod names;
pub use names::{
    ArchivedArgumentSite, ArchivedAtom, ArchivedCalleeId, ArchivedFree, ArchivedGlobal,
    ArchivedHiding, ArchivedImport, ArchivedImports, ArchivedImportsEntry, ArchivedInScope,
    ArchivedLineName, ArchivedLineNamed, ArchivedLineRole, ArchivedMention, ArchivedMint,
    ArchivedMinted, ArchivedMints, ArchivedStoredMints, ArgumentSite, Atom, ByDeclarationProxy,
    CalleeId, Faithful, Free, Global, Hiding, Import, Imported, Imports, ImportsEntry, InScope,
    LineName, LineNamed, LineRole, Mention, Mint, Minted, Mints, ModuleExport, Paths, Spellings,
    StoredMints, UnitPaths, WritablePath,
};

mod lint;
pub use lint::{ArchivedLint, ArchivedLintKind, Lint, LintKind};

mod unread;
pub use unread::{
    ArchivedBinds, ArchivedUnread, ArchivedWrittenBinder, Binds, Unread, WrittenBinder,
};

mod unresolved;
pub use unresolved::{
    ArchivedMissing, ArchivedSought, ArchivedUnresolved, Missing, Sought, Unresolved,
};

mod extent;
pub use extent::{
    Anchor, Anchored, Anchors, ArchivedAnchor, ArchivedAnchored, ArchivedAnchors, ArchivedExtent,
    ArchivedSourceTexts, Extent, InterningAnchor, SourceTexts, Within,
};

mod witness;
pub use witness::{
    ArchivedHeadKey, ArchivedWitnessId, ArchivedWitnessKey, HeadKey, InterningHeads, Keying,
    WitnessId, WitnessKey, Written,
};

mod trace;
pub use trace::{ArchivedTrace, Trace};

mod term;
use term::*;
pub use term::{
    Apply, ArchivedApply, ArchivedArgument, ArchivedArm, ArchivedAscribed, ArchivedBang,
    ArchivedCarrier, ArchivedCases, ArchivedElements, ArchivedField, ArchivedFieldLabel,
    ArchivedForeign, ArchivedFunc, ArchivedFuncType, ArchivedGuard, ArchivedHoleKey,
    ArchivedInductArm, ArchivedInductType, ArchivedInfix, ArchivedInstance, ArchivedKeyed,
    ArchivedKeys, ArchivedLet, ArchivedLetBinding, ArchivedLoweredSort, ArchivedMatch,
    ArchivedMatrix, ArchivedMetavar, ArchivedMetavarId, ArchivedMetavarOrigin, ArchivedMethod,
    ArchivedNumLit, ArchivedNumeral, ArchivedPattern, ArchivedProj, ArchivedRec, ArchivedRecGroup,
    ArchivedRecMemberScopes, ArchivedRow, ArchivedSlot, ArchivedSort, ArchivedSortKey,
    ArchivedSortPlace, ArchivedStruct, ArchivedStructEntry, ArchivedStructType, ArchivedSubterm,
    ArchivedTerm, ArchivedTransient, ArchivedTuple, ArchivedTupleType, ArchivedVariant,
    ArchivedWantedPremise, ArchivedWitnessOrigin, ArchivedWitnessRole, ArchivedWrittenAt,
    ArchivedWrittenField, ArchivedWrittenPlace, ArchivedWrittenProj, ArchivedWrittenStruct,
    ArchivedWrittenTuple, Argument, Arm, Ascribed, Bang, Build, Carrier, Cases, Elements, Ending,
    Field, FieldLabel, Foreign, FormerEta, Func, FuncType, GeneralizedLevels, Guard, HeadTag,
    HoleKey, InductArm, InductType, Infix, Instance, Inward, Keyed, Keys, Let, LetBinding,
    LevelDifferences, LoweredSort, Match, Matrix, MentionCache, Mentions, MentionsIter, Metavar,
    MetavarId, MetavarOrigin, MetavarSpine, Method, Names, NumLit, Numeral, Paired, Pattern, Proj,
    Ranked, Rec, RecGroup, RecMemberScopes, Row, ScalarCache, Scalars, Slot, Sort, SortKey,
    SortPlace, SpineEntries, SpineRanked, Struct, StructEntry, StructType, Subterm, Term,
    Transient, Tuple, TupleType, Variant, WantedPremise, WitnessOrigin, WitnessRole, WrittenAt,
    WrittenField, WrittenPlace, WrittenProj, WrittenStruct, WrittenTuple, former_eta, goal_at,
    keys_paired, looks, paired,
};

mod walk;
pub use walk::{ChildResults, Enter};

mod inductive;
pub use inductive::{
    ArchivedConstructors, ArchivedInductDecl, ArchivedInductParam, Constructors, InductDecl,
    InductInstance, InductParam, InductParts, RepeatedCase,
};

mod structure;
pub use structure::{ArchivedStructDecl, StructDecl, StructInstance};

mod polarity;
pub use polarity::{ArchivedPolarity, Polarity};

mod call_matrix;
pub use call_matrix::{
    Applications, ArchivedApplications, ArchivedCallMatrix, ArchivedFieldApplications,
    ArchivedPartApplications, ArchivedSize, CallMatrix, FieldApplications, PartApplications, Size,
};

mod obtains;
pub use obtains::{ArchivedObtains, Obtains};

mod variance;
pub use variance::{ArchivedVariance, Families, Variance};

mod lexicon;
pub use lexicon::{Lexicon, Marks, Members, Symbols, suffixes_of};

mod notation;
pub use notation::Notation;

mod builders;
pub use builders::{str_literal, syn_call};

#[cfg(any(test, feature = "test-support"))]
pub mod test_support;
