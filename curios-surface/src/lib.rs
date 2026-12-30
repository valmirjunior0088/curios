//! The written form of the `.crs` language: a unit's files, found and read ([`RootSource`]), the tree a file is read into, the parser that reads it, the printer that writes it back as written, the formatter behind `curios format`, the translation of a Core term back to the tree, which a report prints through, and the writer of Curios/Core with the naming policy every term is spelled by.
//!
//! [`Term`]s keep sugar as written, which `README.md` decides; `curios-lower`'s lowering undoes it.
//!
//! **The tables the lowering states of a unit are here** ([`Imports`], [`Spellings`], [`Anchors`], [`Lint`]): what its imports bring, the paths its names are written under, where its texts lie, and its lints, which elaboration and every report read and no judgment of the certifier does, so they stand outside the trusted base as [`Mints`] does.

// Each production is a type built of its combinators, and one instantiates the next through every form the grammar nests, so the chain is as long as the grammar is deep and no program makes it longer. The 128 rustc stops at by default is about as long as the grammar needs.
#![recursion_limit = "256"]

mod syntax;
pub use syntax::{
    BoundLaws, BoundedSyntax, CharacterSyntax, CmpDerivation, ConceptMethod, ConjunctionSyntax,
    Derivation, DerivationSyntax, EntailmentSyntax, EqlLaws, EqlSyntax, EqualitySyntax,
    HashDerivation, IntegerSyntax, KeyDerivation, LiftSyntax, LinearSyntax, MethodForm,
    MonadSyntax, NaturalSyntax, NumberSyntax, OperatorMethod, OperatorSyntax, OptionSyntax,
    OrdDerivation, OrdLaws, ProgramSyntax, ProofSyntax, ReportSyntax, RootSyntax, SpellDerivation,
    StringSyntax, SyntaxName, SyntaxRegistry, TestSyntax,
};

mod registry;
pub use registry::SYNTAX;

mod names;
pub use names::{ArchivedLabel, ArchivedName, Label, Name};

mod nat;
pub use nat::{NatLiteral, Radix};

mod intrinsic;
pub use intrinsic::{BytesSegment, Intrinsic, ListEntry, Literal};

mod dialect;
use dialect::*;
pub use dialect::{
    CoreEntry, CoreFile, CoreForeign, CoreForm, CoreHead, CoreIntrinsic, CoreItem, CoreText,
    CoreValue, Decorated, DecoratorField, Dialect, LevelPart, Operand, Program, Rendered,
    Unwritable, WrittenIn,
};

mod term;
use term::*;
pub use term::{
    Alternative, Apply, Argument, Binder, Blank, CharLit, Child, DefSignature, Elements, Field,
    FltLit, Func, FuncParam, FuncSignature, FuncSugarParam, FuncType, FuncTypeParam, Guard,
    HeadlessArm, HeadlessMatch, Infix, Let, LetBinding, LetSignature, Match, MatchPattern,
    MatchPatternField, MatrixArm, Nested, Nests, NumLit, Pattern, PatternField, Proj, ProofLiteral,
    Slot, StrLit, StructLit, StructLitEntry, StructMatchPattern, StructPattern, Subterm, Term,
    Tuple, TupleField, TuplePattern, TupleType, TupleTypeParam, VariantPattern, WordAt, Written,
    func_sugar_params, func_sugar_type_params,
};

mod lowered;
pub use lowered::{
    ArchivedArm, ArchivedAscribed, ArchivedBang, ArchivedEntryLabel, ArchivedFieldLabel,
    ArchivedHoleKey, ArchivedLowered, ArchivedLoweredElements, ArchivedLoweredGuard,
    ArchivedLoweredInfix, ArchivedLoweredNumLit, ArchivedLoweredPattern, ArchivedLoweredSlot,
    ArchivedLoweredSort, ArchivedMatrix, ArchivedMethod, ArchivedNode, ArchivedNumeral,
    ArchivedRow, ArchivedSortKey, ArchivedSortPlace, ArchivedStructEntry, ArchivedSubpattern,
    ArchivedTransient, ArchivedWrittenAt, ArchivedWrittenField, ArchivedWrittenPlace,
    ArchivedWrittenProj, ArchivedWrittenStruct, ArchivedWrittenTuple, Arm, Ascribed, Bang, Embed,
    Ending, EntryLabel, FieldLabel, HoleKey, KeyedAs, Keying, Lowered, LoweredElements,
    LoweredGuard, LoweredInfix, LoweredNumLit, LoweredPattern, LoweredSlot, LoweredSort, Matrix,
    Method, Node, Numeral, Rewrite, Row, SortKey, SortPlace, StructEntry, Subpattern, Transient,
    Unsaid, WrittenAt, WrittenField, WrittenPlace, WrittenProj, WrittenStruct, WrittenTuple, embed,
    embed_unplaced, embed_unsaid, str_literal, syn_call,
};

mod anchors;
pub use anchors::{Anchors, ArchivedAnchors, ArchivedSourceTexts, SourceTexts, Within};

mod imports;
pub use imports::{
    ArchivedImport, ArchivedImports, ArchivedImportsEntry, ArchivedInScope, ArchivedLineName,
    ArchivedLineNamed, ArchivedLineRole, Import, Imported, Imports, ImportsEntry, InScope,
    LineName, LineNamed, LineRole, ModuleExport, Paths, Spellings, UnitPaths, WritablePath,
};

mod lint;
pub use lint::{ArchivedLint, ArchivedLintKind, ArchivedLintNote, Lint, LintKind, LintNote};

mod binder_lints;
pub use binder_lints::{ArchivedSiteClass, ProofAsked, SiteClass, binder_lints};

mod minted;
pub use minted::{
    ArchivedHiding, ArchivedIslands, ArchivedMints, Hiding, Islands, Minted, Mints, island_as_named,
};

mod spell;
use spell::*;
pub use spell::{InModule, in_module_of, spell};

mod from_core;
use from_core::*;
pub use from_core::{left_to_elaboration, written_operator, written_pattern};

mod spelling;
use spelling::*;
pub use spelling::{
    BoundedOperation, DisplayNames, Faithful, FaithfulUniverse, FormScope, IntrinsicForm,
    IntrinsicOperand, LiteralEntry, Minting, OperationPath, ReaderNames, ReaderPosition, Rename,
    Shorten, Spellable, Spelled, Spelling, build_rename, carrier_former, display_names,
    intrinsic_call, intrinsic_form, intrinsic_former, intrinsic_global, is_literal_one,
    operation_declared,
};

mod wire;
pub use wire::{foreign_declared, wire_term, wire_type, wire_words};

mod core_text;
use core_text::*;
pub use core_text::{Printable, ReadError, Refusal, to_core, to_core_at};

mod format;
pub use format::{
    DEFAULT_FLAT_MATCH_ARMS, DEFAULT_FLAT_MATCH_WIDTH, DEFAULT_INDENT_WIDTH, FlatMatch,
    FlatMatchSetting, Format, Formatted, INDENT_WIDTHS, Indent, LINE_WIDTHS, MAX_FLAT_MATCH_ARMS,
    MIN_FLAT_MATCH_ARMS, MIN_LINE_WIDTH, Width, spelled_choices,
};

mod print;
use print::*;
pub use print::{
    Printed, print_concept_block, print_def_head, print_exposure_head, print_foreign_head,
    print_induct_block, print_induct_head, print_struct_block, print_struct_head, print_test_head,
    print_witness_head,
};

mod parse;
use parse::*;
pub use parse::{PARSE, witness_named};

mod resume;
use resume::*;
pub use resume::{ArchivedLost, Lost};

mod module;
use module::*;
pub use module::{
    ArchivedGroupItem, ArchivedTopUse, ArchivedUseGroup, CasePayloadParam, ConceptField, Doc,
    ENTRYPOINT, Entrypoint, Form, GroupItem, Module, StructField, TopBroken, TopCase, TopConcept,
    TopDef, TopForeign, TopInduct, TopItem, TopMod, TopStruct, TopTest, TopUse, TopWitness, Unread,
    UseGroup, WitnessField,
};

mod module_error;
pub use module_error::{LoadError, ModuleError};

mod package_root;
pub use package_root::PackageRoot;

mod root_source;
use root_source::*;
pub use root_source::{
    ArchivedCompiled, Compiled, Overlay, RootSource, ScopedUnit, kept_apart, tree_of,
};

mod load;
pub use load::{
    module_entrypoint, open_entrypoint, overlay_entrypoint, read_module, supply_entrypoint,
};
