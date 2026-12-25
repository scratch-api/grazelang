#![allow(clippy::result_large_err)]
use std::{
    borrow::Cow,
    collections::{HashMap, HashSet},
    io::Read,
    iter::{self, zip},
    path::{Path, PathBuf},
    rc::Rc,
};

use arcstr::{ArcStr as IString, literal};
use grazelang_types::{
    BACKDROP_TARGETS_CATEGORY_ID, BACKDROPS_CATEGORY_ID, BROADCASTS_CATEGORY_ID, BindInfo,
    CLONABLES_CATEGORY_ID, COLLIDERS_CATEGORY_ID, COSTUMES_CATEGORY_ID, CallBlockParam,
    CallBlockParamKind, CallableKnownBlockSignature, DESTINATIONS_CATEGORY_ID,
    DIRECTIONS_CATEGORY_ID, HasShadow, LOCATIONS_CATEGORY_ID, NO_CATEGORY_ID, OBJECTS_CATEGORY_ID,
    PROPERTIES_CATEGORY_ID, SOUNDS_CATEGORY_ID, SimpleCallableKnownBlockSignature,
    project_json::{
        IsShadow, Sb3Block, Sb3BlockMutation, Sb3Costume, Sb3FieldValue, Sb3InputRepr,
        Sb3InputValue, Sb3Monitor, Sb3MonitorMode, Sb3MonitorValue, Sb3Primitive,
        Sb3PrimitiveBlock, Sb3PrimitiveOrBool, Sb3Root, Sb3Target, TargetAttachment,
    },
};
use rand::SeedableRng;
use rand_xoshiro::Xoshiro256StarStar;
use serde::{Deserialize, Serialize};
use thiserror::Error;

use super::ids::IdCounter;

use crate::{
    codegen::ids::generate_random_id_as_string,
    eval::{
        call::random_range,
        cast::{IsValidI128, JsPrimitive, ScratchVmToNumber},
    },
    lexer::SourceSpan,
    library::{
        self, BlockShape, create_sprite_dependent_symbols, create_stage_dependent_symbols,
        get_block_shape,
    },
    messages::types::{
        ConstantExprEvaluationError, EMPTY_SOURCE_SPAN, GetLintId, GrazeSourceMessage,
        GrazeSourceWarning, GrazeSourceWarningKind, LONG_LIST_ASSIGNMENT_MININUM_LENGTH,
    },
    names::CodegenNamespace,
    parser::{
        context::{
            IdString, KnownBlock, ParseContext, ResolveKnownBlock, ResolvedForChangeBy, Symbol,
            SymbolId, SymbolTable, Target, TargetSymbolDescriptor,
        },
        cst::{
            self, BinOpDescriptor, CustomBlockParamKind, CustomBlockParamKindValue,
            DataDeclarationScope, DictionaryTypeError, EMPTY_ISTRING_REF, Expression,
            FormattedStringContent, GetPos, Identifier, ListEntry, Literal, SingleIdentifier,
            SpecialAssignmentOperator, UnOpDescriptor,
        },
    },
    settings::{GrazeBuildSettings, GrazeMessageSetting, UseShadows},
    visitor::{
        BorrowedConfigStatement, BorrowedCustomBlockDefinition, BorrowedExpressionBinaryOperation,
        BorrowedExpressionCall, BorrowedExpressionFormattedString, BorrowedExpressionGetItem,
        BorrowedExpressionGetLetter, BorrowedExpressionUnaryOperation, BorrowedIsolatedBlock,
        BorrowedIsolatedExpression, BorrowedMonitorDeclaration, BorrowedMultiInputHatStatement,
        BorrowedNoInputHatStatement, BorrowedSingleInputHatStatement, BorrowedStatementAssignment,
        BorrowedStatementCall, BorrowedStatementDataDeclaration, BorrowedStatementForever,
        BorrowedStatementIfElse, BorrowedStatementListAssignment,
        BorrowedStatementMultiInputControl, BorrowedStatementSetItem,
        BorrowedStatementSingleInputControl, BorrowedStatementSpecialAssignment,
        BorrowedStatementSpecialSetItem, BorrowedTopLevelStatementSprite,
        BorrowedTopLevelStatementStage, BorrowedUseStatement, GrazeVisitor,
        default_visit_code_block, default_visit_config_statement,
        default_visit_custom_block_definition, default_visit_expression_binary_operation,
        default_visit_expression_call, default_visit_expression_formatted_string,
        default_visit_expression_get_item, default_visit_expression_get_letter,
        default_visit_expression_identifier, default_visit_expression_literal,
        default_visit_expression_unary_operation, default_visit_formatted_string_content,
        default_visit_graze_program, default_visit_isolated_block,
        default_visit_isolated_expression, default_visit_monitor_declaration,
        default_visit_multi_input_hat_statement, default_visit_no_input_hat_statement,
        default_visit_single_input_hat_statement, default_visit_statement_assignment,
        default_visit_statement_call, default_visit_statement_forever,
        default_visit_statement_multi_input_control, default_visit_statement_set_item,
        default_visit_statement_single_input_control, default_visit_top_level_statement_sprite,
        default_visit_top_level_statement_stage,
    },
};
use helpers::*;

#[derive(Debug, Clone, PartialEq, Error, enum_assoc::Assoc)]
#[func(const fn internal_lint_id(&self) -> &'static str)]
#[func(pub const fn get_secondary_message(&self) -> &'static str)]
pub enum GrazeSb3GeneratorError {
    #[assoc(internal_lint_id = "unknown_identifier")]
    #[assoc(get_secondary_message = "identifier does not exist")]
    #[error("the identifier {identifier:?} was not found")]
    UnknownIdentifier { identifier: Identifier },
    #[assoc(internal_lint_id = "identifier_not_a_block")]
    #[assoc(get_secondary_message = "identifier does not contain a value")]
    #[error("the identifier {identifier:?} is not a block")]
    IdentifierNotABlock { identifier: Identifier },
    #[assoc(internal_lint_id = "unexpected_menu_input")]
    #[assoc(get_secondary_message = "corresponds to menu block, which is not applicable here")]
    #[error(
        "in this context, no menu input was expected, found {menu_input_value:?} at {source_span:?}"
    )]
    UnexpectedMenuInput {
        menu_input_value: Sb3FieldValue,
        source_span: SourceSpan,
    },
    #[assoc(internal_lint_id = "incorrect_param_count")]
    #[assoc(get_secondary_message = "incorrect parameter count")]
    #[error(
        "the amount of parameters for this block was {unexpected:?} at {source_span:?}, expected {expected:?}"
    )]
    IncorrectParamCount {
        unexpected: usize,
        expected: usize,
        source_span: SourceSpan,
    },
    #[assoc(internal_lint_id = "list_access_for_non_list")]
    #[assoc(get_secondary_message = "not a list")]
    #[error("tried to access non list {identifier:?} as a list")]
    ListAccessForNonList { identifier: Identifier },
    #[assoc(internal_lint_id = "repeated_stage_declaration")]
    #[assoc(get_secondary_message = "stage redeclared here")]
    #[error("cannot declare stage multiple times")]
    RepeatedStageDeclaration { stage_keyword: cst::StageKeyword },
    #[assoc(internal_lint_id = "missing_stage_declaration")]
    #[assoc(get_secondary_message = "")]
    #[error("must declare stage")]
    MissingStageDeclaration,
    #[assoc(internal_lint_id = "popped_empty_stack")]
    #[assoc(get_secondary_message = "")]
    #[error("popped empty stack")]
    PoppedEmptyStack,
    #[assoc(internal_lint_id = "block_not_c_block")]
    #[assoc(get_secondary_message = "not a c block")]
    #[error("tried to call the identifier {identifier:?} as a c block when it was not possible")]
    BlockNotCBlock { identifier: Identifier },
    #[assoc(internal_lint_id = "passed_normal_param_as_block_stack")]
    #[assoc(get_secondary_message = "did not get interpreted as block stack")]
    #[error(
        "tried to pass normal parameter {param:?} as a block stack, this is likely a bug in graze"
    )]
    PassedNormalParamAsBlockStack {
        param: Box<Param>,
        source_span: SourceSpan,
    },
    #[assoc(internal_lint_id = "block_stack_has_no_known_block")]
    #[assoc(get_secondary_message = "cannot be interpreted as a known block")]
    #[error("tried to get the known block of a block stack")]
    BlockStackHasNoKnownBlock { source_span: SourceSpan },
    #[assoc(internal_lint_id = "shadowed_sprite")]
    #[assoc(get_secondary_message = "sprite redeclared here")]
    #[error("tried to name two separate sprites {identifier:?}, try canonical names")]
    ShadowedSprite { identifier: SingleIdentifier },
    #[assoc(internal_lint_id = "identifier_not_callable")]
    #[assoc(get_secondary_message = "not callable")]
    #[error("the identifier {identifier:?} is not callable")]
    IdentifierNotCallable { identifier: Identifier },
    #[assoc(internal_lint_id = "identifier_not_assignable")]
    #[assoc(get_secondary_message = "cannot be assigned to")]
    #[error("the identifier {identifier:?} is not assignable")]
    IdentifierNotAssignable { identifier: Identifier },
    #[assoc(internal_lint_id = "unknown_dictionary_entry")]
    #[assoc(get_secondary_message = "unexpected dictionary entry here")]
    #[error("unexpected key {key:?} in flat dictionary")]
    UnknownDictionaryEntry {
        key: IString,
        source_span: SourceSpan,
    },
    #[assoc(internal_lint_id = "repeated_dictionary_entry")]
    #[assoc(get_secondary_message = "repeated dictionary entry here")]
    #[error("repeated key {key:?} in flat dictionary")]
    RepeatedDictionaryEntry {
        key: IString,
        source_span: SourceSpan,
    },
    #[assoc(internal_lint_id = "monitor_value_not_block")]
    #[assoc(get_secondary_message = "must resolve to a standalone block")]
    #[error("monitor value must resolve to a standalone block")]
    MonitorValueNotBlock { source_span: SourceSpan },
    #[assoc(internal_lint_id = "")]
    #[assoc(get_secondary_message = "")]
    #[error(transparent)]
    DictionaryTypeError { error: DictionaryTypeError },
    #[assoc(internal_lint_id = "could_not_find_asset")]
    #[assoc(get_secondary_message = "could not find asset")]
    #[error("could not find asset")]
    CouldNotFindAsset { source_span: SourceSpan },
    #[assoc(internal_lint_id = "asset_with_bad_encoding")]
    #[assoc(get_secondary_message = "asset has a bad encoding")]
    #[error("asset has a bad encoding")]
    AssetWithBadEncoding { source_span: SourceSpan },
    #[assoc(internal_lint_id = "path_tries_to_escape_resource_directory")]
    #[assoc(get_secondary_message = "path tries to escape resource directory")]
    #[error("path {path:?} tries to escape the resource directory")]
    PathTriesToEscapeResourceDirectory {
        path: PathBuf,
        source_span: SourceSpan,
    },
    #[assoc(internal_lint_id = "")]
    #[assoc(get_secondary_message = "")]
    #[error("the expression {expression:?} is not calculatable by graze, {source}")]
    InvalidConstantExpression {
        expression: Box<Expression>,
        #[source]
        source: ConstantExprEvaluationError,
    },
}

impl GrazeSb3GeneratorError {
    pub fn get_primary_message(&self) -> Cow<'static, str> {
        Cow::Owned(match self {
            GrazeSb3GeneratorError::UnknownIdentifier { identifier } => {
                format!("name `{identifier}` could not be resolved")
            }
            GrazeSb3GeneratorError::IdentifierNotABlock { identifier } => {
                format!("`{identifier}` is a namespace and cannot be used as an expression")
            }
            GrazeSb3GeneratorError::UnexpectedMenuInput {
                menu_input_value: _,
                source_span: _,
            } => return Cow::Borrowed("got a menu input where it was not applicable"),
            GrazeSb3GeneratorError::IncorrectParamCount {
                unexpected,
                expected,
                source_span: _,
            } => format!("expected {expected} parameters, got {unexpected}"),
            GrazeSb3GeneratorError::ListAccessForNonList { identifier } => {
                format!("tried to access a list item of `{identifier}`, which is not a list")
            }
            GrazeSb3GeneratorError::RepeatedStageDeclaration { stage_keyword: _ } => {
                return Cow::Borrowed("stage is declared multiple times");
            }
            GrazeSb3GeneratorError::MissingStageDeclaration => {
                return Cow::Borrowed("stage is not declared");
            }
            GrazeSb3GeneratorError::PoppedEmptyStack => {
                return Cow::Borrowed(
                    "graze failed to create a parameter, please report this to the maintainers",
                );
            }
            GrazeSb3GeneratorError::BlockNotCBlock { identifier } => {
                format!("`{identifier}` cannot be used as a c block")
            }
            GrazeSb3GeneratorError::PassedNormalParamAsBlockStack {
                param: _,
                source_span: _,
            } => {
                return Cow::Borrowed("expected a block stack, got a normal parameter instead");
            }
            GrazeSb3GeneratorError::BlockStackHasNoKnownBlock { source_span: _ } => {
                return Cow::Borrowed("expected a normal parameter, got a block stack instead");
            }
            GrazeSb3GeneratorError::ShadowedSprite { identifier } => {
                format!("sprite `{identifier}` is declared multiple times")
            }
            GrazeSb3GeneratorError::IdentifierNotCallable { identifier } => {
                format!("`{identifier}` cannot be called")
            }
            GrazeSb3GeneratorError::IdentifierNotAssignable { identifier } => {
                format!("`{identifier}` cannot be assigned to")
            }
            GrazeSb3GeneratorError::UnknownDictionaryEntry {
                key,
                source_span: _,
            } => format!("unexpected dictionary entry key: \"{key}\""),
            GrazeSb3GeneratorError::RepeatedDictionaryEntry {
                key,
                source_span: _,
            } => {
                format!("dictionary entry with key \"{key}\" defined multiple times")
            }
            GrazeSb3GeneratorError::MonitorValueNotBlock { source_span: _ } => {
                return Cow::Borrowed("expected a standalone block for a monitor value");
            }
            GrazeSb3GeneratorError::DictionaryTypeError { error } => {
                return Cow::Borrowed(error.get_primary_message());
            }
            GrazeSb3GeneratorError::CouldNotFindAsset { source_span: _ } => {
                return Cow::Borrowed("could not find the file of an asset");
            }
            GrazeSb3GeneratorError::AssetWithBadEncoding { source_span: _ } => {
                return Cow::Borrowed("could not load an asset due to a bad encoding");
            }
            GrazeSb3GeneratorError::PathTriesToEscapeResourceDirectory {
                path: _,
                source_span: _,
            } => return Cow::Borrowed("asset file path tries to escape resource directory"),
            GrazeSb3GeneratorError::InvalidConstantExpression {
                expression: _,
                source,
            } => {
                return source.get_primary_message();
            }
        })
    }
}

impl GetLintId for GrazeSb3GeneratorError {
    #[inline]
    fn get_lint_id(&self) -> &'static str {
        self.internal_lint_id()
    }
}

impl GetPos for GrazeSb3GeneratorError {
    fn get_source_span(&self) -> &SourceSpan {
        match self {
            GrazeSb3GeneratorError::UnknownIdentifier { identifier }
            | GrazeSb3GeneratorError::IdentifierNotABlock { identifier }
            | GrazeSb3GeneratorError::ListAccessForNonList { identifier }
            | GrazeSb3GeneratorError::BlockNotCBlock { identifier }
            | GrazeSb3GeneratorError::IdentifierNotCallable { identifier }
            | GrazeSb3GeneratorError::IdentifierNotAssignable { identifier } => {
                identifier.get_source_span()
            }
            GrazeSb3GeneratorError::ShadowedSprite { identifier } => identifier.get_source_span(),
            GrazeSb3GeneratorError::UnexpectedMenuInput {
                menu_input_value: _,
                source_span,
            }
            | GrazeSb3GeneratorError::IncorrectParamCount {
                unexpected: _,
                expected: _,
                source_span,
            }
            | GrazeSb3GeneratorError::PassedNormalParamAsBlockStack {
                param: _,
                source_span,
            }
            | GrazeSb3GeneratorError::BlockStackHasNoKnownBlock { source_span }
            | GrazeSb3GeneratorError::RepeatedDictionaryEntry {
                key: _,
                source_span,
            }
            | GrazeSb3GeneratorError::UnknownDictionaryEntry {
                key: _,
                source_span,
            }
            | GrazeSb3GeneratorError::MonitorValueNotBlock { source_span }
            | GrazeSb3GeneratorError::CouldNotFindAsset { source_span }
            | GrazeSb3GeneratorError::AssetWithBadEncoding { source_span }
            | GrazeSb3GeneratorError::PathTriesToEscapeResourceDirectory {
                source_span,
                path: _,
            } => source_span,
            GrazeSb3GeneratorError::RepeatedStageDeclaration { stage_keyword } => {
                stage_keyword.get_source_span()
            }
            GrazeSb3GeneratorError::DictionaryTypeError { error } => error.get_source_span(),
            GrazeSb3GeneratorError::InvalidConstantExpression {
                expression: _,
                source,
            } => source.get_source_span(),
            GrazeSb3GeneratorError::MissingStageDeclaration
            | GrazeSb3GeneratorError::PoppedEmptyStack => EMPTY_SOURCE_SPAN,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Error, enum_assoc::Assoc)]
#[func(const fn internal_lint_id(&self) -> &'static str)]
#[func(pub const fn get_primary_message(&self) -> &'static str)]
#[func(pub const fn get_secondary_message(&self) -> &'static str)]
pub enum GrazeSb3GeneratorCreationError {
    #[assoc(internal_lint_id = "could_not_find_asset")]
    #[assoc(get_primary_message = "could not find the file of an asset")]
    #[assoc(get_secondary_message = "could not find asset")]
    #[error("could not find asset")]
    CouldNotFindAsset { source_span: SourceSpan },
    #[assoc(internal_lint_id = "asset_with_bad_encoding")]
    #[assoc(get_primary_message = "could not load an asset due to a bad encoding")]
    #[assoc(get_secondary_message = "asset has a bad encoding")]
    #[error("asset has a bad encoding")]
    AssetWithBadEncoding { source_span: SourceSpan },
    #[assoc(internal_lint_id = "resource_directory_does_not_exist")]
    #[assoc(get_primary_message = "resource directory does not exist")]
    #[assoc(get_secondary_message = "")]
    #[error("resource directory does not exist")]
    ResourceDirectoryDoesNotExist { source_span: SourceSpan },
    #[assoc(internal_lint_id = "path_tries_to_escape_resource_directory")]
    #[assoc(get_primary_message = "asset file path tries to escape resource directory")]
    #[assoc(get_secondary_message = "path tries to escape resource directory")]
    #[error("path {path:?} tries to escape the resource directory")]
    PathTriesToEscapeResourceDirectory {
        path: PathBuf,
        source_span: SourceSpan,
    },
    #[assoc(internal_lint_id = "unknown_extension_error")]
    #[assoc(
        get_primary_message = "tried to use an extension that was neither builtin nor provided in an extension directory"
    )]
    #[assoc(get_secondary_message = "unknown extensions")]
    #[error(
        "tried to use an extension that was neither builtin nor provided in an extension directory"
    )]
    UnknownExtension { source_span: SourceSpan },
}

impl GetLintId for GrazeSb3GeneratorCreationError {
    #[inline]
    fn get_lint_id(&self) -> &'static str {
        self.internal_lint_id()
    }
}

impl GetPos for GrazeSb3GeneratorCreationError {
    fn get_source_span(&self) -> &SourceSpan {
        match self {
            GrazeSb3GeneratorCreationError::CouldNotFindAsset { source_span }
            | GrazeSb3GeneratorCreationError::AssetWithBadEncoding { source_span }
            | GrazeSb3GeneratorCreationError::ResourceDirectoryDoesNotExist { source_span }
            | GrazeSb3GeneratorCreationError::PathTriesToEscapeResourceDirectory {
                path: _,
                source_span,
            }
            | GrazeSb3GeneratorCreationError::UnknownExtension { source_span } => source_span,
        }
    }
}

pub struct GrazeSb3Generator;

#[derive(Debug, Clone)]
pub struct GrazeSb3GeneratorContext {
    pub sb3: Sb3Root,
    pub targets: Vec<Target>,
    // Root symbol is always 0.
    pub symbol_table: SymbolTable,
    pub data_symbol_context: GrazeSb3GeneratorDataSymbolsContext,
    pub field_category_entries: HashMap<u32, HashSet<IString>>,
    pub field_entry_categories: HashMap<IString, HashSet<u32>>,
    pub block_counter: IdCounter,
    pub rng: Xoshiro256StarStar,
    pub arg_stack: Vec<Param>,
    pub scope_stack: Vec<PreviousSymbolStates>,
    pub current_block_id: IdString,
    pub current_parent: Option<String>,
    pub current_sb3_target: Option<Sb3Target>,
    pub current_target_symbol_name: IString,
    pub current_target_configured: bool,
    /// Is None while and after being initialized
    pub uninitialized_stage: Option<Sb3Target>,
    pub current_previous_block: Option<IdString>,
    pub formatted_string_context: FormattedStringContext,
    pub target_attachments: HashMap<IString, Vec<TargetAttachment>>,
    pub asset_files: HashMap<String, IString>,
    pub lint_context: GrazeSb3GeneratorLintContext,
    pub settings: GrazeBuildSettings,
    pub messages: Vec<GrazeSourceMessage>,
    /// If no error was returned, this can indicate failure
    pub successful: bool,
}

pub type PreviousSymbolStates = HashMap<IString, PreviousSymbolState>;
pub type PreviousSymbolState = Option<SymbolId>;

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct AssetFile {
    pub file_name: String,
    pub file_path: IString,
}

#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub struct FormattedStringContext {
    pub ids: Vec<Option<String>>,
    pub current_idx: usize,
}

impl FormattedStringContext {
    fn new() -> Self {
        Self::default()
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct GrazeSb3GeneratorDataSymbolsContext {
    pub global_vars: SymbolId,
    pub global_lists: SymbolId,
    pub local_vars: SymbolId,
    pub local_lists: SymbolId,
    pub stage: SymbolId,
}

#[derive(Debug, Clone, PartialEq, Default, Serialize, Deserialize)]
pub struct GrazeSb3GeneratorLintContext {
    pub sprite_names: HashSet<IString>,
    pub data_names: HashMap<IString, DataNameUsage>,
    pub costume_names: HashSet<IString>,
    pub sound_names: HashSet<IString>,
}

#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize)]
pub struct DataNameUsage {
    pub global: bool,
    pub variable: bool,
    pub list: bool,
    pub current_target_idx: usize,
}

pub fn add_bind_info(symbol: &mut Symbol, parent_target: &IString) {
    symbol.sprite_name.replace(parent_target.clone());
    if let Some(known_block) = &mut symbol.known_block
        && let Some(known_block) = Rc::get_mut(known_block)
    {
        match known_block {
            KnownBlock::Variable {
                bind_info,
                canonical_name,
                ..
            } => {
                bind_info.replace(BindInfo {
                    parent_target: parent_target.clone(),
                    property_of_params: vec![
                        (
                            CallBlockParam {
                                kind: CallBlockParamKind::Field {
                                    default: None,
                                    category: NO_CATEGORY_ID,
                                },
                                name: literal!("PROPERTY"),
                            },
                            KnownBlock::FieldValue {
                                value: Sb3FieldValue::Normal(Sb3Primitive::String(
                                    canonical_name.to_string(),
                                )),
                                categories: HashSet::from([NO_CATEGORY_ID]),
                            },
                        ),
                        {
                            let name = literal!("OBJECT");
                            (
                                CallBlockParam {
                                    kind: CallBlockParamKind::MenuInput {
                                        opcode: literal!("sensing_of_object_menu"),
                                        field_name: name.clone(),
                                        default: Sb3FieldValue::Normal("_stage_".into()),
                                        category: NO_CATEGORY_ID,
                                    },
                                    name,
                                },
                                KnownBlock::FieldValue {
                                    value: Sb3FieldValue::Normal(parent_target.as_str().into()),
                                    categories: HashSet::from([NO_CATEGORY_ID]),
                                },
                            )
                        },
                    ],
                });
            }
            KnownBlock::List { .. }
            | KnownBlock::FieldValue { .. }
            | KnownBlock::BlockRef { .. }
            | KnownBlock::PrimitiveBlock { .. }
            | KnownBlock::Callable(..)
            | KnownBlock::PartialCallable(..)
            | KnownBlock::SingletonReporter { .. }
            | KnownBlock::CustomBlock { .. }
            | KnownBlock::BoundMethod { .. }
            | KnownBlock::Empty => (),
        }
    }
}

pub const STAGE_ISTRING: &IString = &literal!("stage");
pub const STAGE_FIELD_VALUE_ISTRING: &IString = &literal!("_stage_");
pub const SPRITES_ISTRING: &IString = &literal!("sprites");
pub const MY_BLOCKS_ISTRING: &IString = &literal!("my_blocks");
pub const CURRENT_DIRECTORY_STR: &str = ".";

impl GrazeSb3GeneratorContext {
    pub fn new(
        parse_context: ParseContext,
    ) -> Result<Self, (GrazeSb3GeneratorCreationError, Vec<GrazeSourceMessage>)> {
        let mut this = Self::without_standard_namespaces(parse_context)?;
        library::add_standard_library_namespaces(&mut this, Default::default());
        Self::alias_standard_namespaces(&mut this.symbol_table, Default::default());
        Ok(this)
    }

    fn alias_standard_namespaces(symbol_table: &mut SymbolTable, root_symbol: SymbolId) {
        let namespaces = &symbol_table[root_symbol].namespace;
        let mut flattened = HashMap::<IString, Option<SymbolId>>::new();
        for &namespace in namespaces.values() {
            for (key, &value) in &symbol_table[namespace].namespace {
                if let Some(mut_value) = flattened.get_mut(key) {
                    mut_value.take();
                } else {
                    flattened.insert(key.clone(), Some(value));
                }
            }
        }
        for (key, value) in flattened {
            if let Some(value) = value {
                symbol_table.insert_alias(root_symbol, key, value);
            }
        }
    }

    pub fn canonicalize_resource_directory(
        settings: &mut GrazeBuildSettings,
    ) -> Result<(), GrazeSb3GeneratorCreationError> {
        if let Some(current_path) = &mut settings.resources_path {
            *current_path = current_path.canonicalize().map_err(|_| {
                GrazeSb3GeneratorCreationError::ResourceDirectoryDoesNotExist {
                    source_span: Default::default(),
                }
            })?;
        } else {
            settings.resources_path = Some(
                Path::new(CURRENT_DIRECTORY_STR)
                    .canonicalize()
                    .map_err(
                        |_| GrazeSb3GeneratorCreationError::ResourceDirectoryDoesNotExist {
                            source_span: Default::default(),
                        },
                    )?,
            );
        }
        Ok(())
    }

    pub fn without_standard_namespaces(
        mut parse_context: ParseContext,
    ) -> Result<Self, (GrazeSb3GeneratorCreationError, Vec<GrazeSourceMessage>)> {
        fn extend_categories_for_field_value<I>(
            categories: I,
            field_name_istring: IString,
            field_category_entries: &mut HashMap<u32, HashSet<IString>>,
            field_entry_categories: &mut HashMap<IString, HashSet<u32>>,
        ) where
            I: Iterator<Item = u32>,
        {
            let categories = categories.collect::<HashSet<_>>();
            for &category in &categories {
                if let Some(current) = field_category_entries.get_mut(&category) {
                    current.insert(field_name_istring.clone());
                } else {
                    field_category_entries
                        .insert(category, HashSet::from([field_name_istring.clone()]));
                }
            }
            if let Some(current) = field_entry_categories.get_mut(&field_name_istring) {
                current.extend(categories);
            } else {
                field_entry_categories.insert(field_name_istring, categories);
            }
        }
        fn add_category_for_field_value(
            category: u32,
            field_name_istring: IString,
            field_category_entries: &mut HashMap<u32, HashSet<IString>>,
            field_entry_categories: &mut HashMap<IString, HashSet<u32>>,
        ) {
            if let Some(current) = field_entry_categories.get_mut(&field_name_istring) {
                current.insert(category);
            } else {
                field_entry_categories
                    .insert(field_name_istring.clone(), HashSet::from([category]));
            }
            if let Some(current) = field_category_entries.get_mut(&category) {
                current.insert(field_name_istring);
            } else {
                field_category_entries.insert(category, HashSet::from([field_name_istring]));
            }
        }
        if let Err(err) = Self::canonicalize_resource_directory(&mut parse_context.settings) {
            return Err((err, parse_context.messages));
        }
        let mut rng = Xoshiro256StarStar::from_seed(parse_context.random_seed);
        let targets: Vec<Target> = parse_context.parsed_targets.into();
        let standard_library_namespace_count = library::get_standard_library_namespace_count();
        let mut symbol_table =
            SymbolTable::with_capacity(1 + standard_library_namespace_count + 4 + targets.len());
        let root_symbol = symbol_table.new_symbol(Symbol {
            known_block: None,
            namespace: HashMap::with_capacity(standard_library_namespace_count + 4),
            parent: Default::default(),
            sprite_name: None,
        });

        let targets_symbol = symbol_table.new_child_symbol(
            root_symbol,
            SPRITES_ISTRING.clone(),
            None,
            targets.len(),
        );
        let mut field_category_entries = HashMap::<u32, HashSet<IString>>::with_capacity(32);
        let mut field_entry_categories =
            HashMap::<IString, HashSet<u32>>::with_capacity(targets.len());
        let mut asset_files = HashMap::new();
        let mut target_attachments = HashMap::with_capacity(targets.len());
        for target in &targets {
            let mut namespace = CodegenNamespace::new();
            let is_stage = matches!(target, Target::Stage { .. });
            let symbol_count = target.borrow_symbols().len()
                // Accounts for the symbols that every target has e.g. volume
                + if is_stage {
                    3
                } else {
                    7
                };
            let categories: &[u32] = if is_stage {
                &[OBJECTS_CATEGORY_ID]
            } else {
                &[
                    DESTINATIONS_CATEGORY_ID,
                    DIRECTIONS_CATEGORY_ID,
                    CLONABLES_CATEGORY_ID,
                    COLLIDERS_CATEGORY_ID,
                    LOCATIONS_CATEGORY_ID,
                    OBJECTS_CATEGORY_ID,
                ]
            };
            extend_categories_for_field_value(
                categories.iter().copied(),
                target.get_field_value().clone(),
                &mut field_category_entries,
                &mut field_entry_categories,
            );
            let target_symbol = symbol_table.new_child_symbol(
                targets_symbol,
                target.get_namespace_name().clone(),
                Some(Rc::new(KnownBlock::FieldValue {
                    value: Sb3FieldValue::Normal(Sb3Primitive::String(
                        target.get_field_value().to_string(),
                    )),
                    categories: categories.iter().copied().collect(),
                })),
                symbol_count,
            );
            let (mut symbols, attachments) = match target
                .borrow_symbols()
                .iter()
                .map(|(key, value)| {
                    derive_related_data_of_target_symbol(
                        value,
                        &mut rng,
                        &mut namespace,
                        parse_context
                            .settings
                            .resources_path
                            .as_deref()
                            .unwrap_or(Path::new(CURRENT_DIRECTORY_STR)),
                    )
                    .map(|(mut symbol, attachment, asset_file)| {
                        if let Some(KnownBlock::Variable {
                            canonical_name,
                            id: _,
                            assign: _,
                            change_by: _,
                            bind_info: _,
                        }) = symbol.known_block.as_deref()
                        {
                            add_category_for_field_value(
                                PROPERTIES_CATEGORY_ID,
                                canonical_name.as_str().into(),
                                &mut field_category_entries,
                                &mut field_entry_categories,
                            );
                        }
                        add_bind_info(&mut symbol, target.get_field_value());
                        if let Some(AssetFile {
                            file_name,
                            file_path,
                        }) = asset_file
                        {
                            asset_files.insert(file_name, file_path);
                        }
                        ((key.clone(), symbol), attachment)
                    })
                })
                .try_fold::<_, _, Result<_, GrazeSb3GeneratorCreationError>>(
                    (HashMap::with_capacity(symbol_count), Vec::new()),
                    |(mut symbols, mut target_attachments), item| {
                        let ((key, symbol), asset) = item?;
                        symbols.insert(key, symbol);
                        if let Some(asset) = asset {
                            target_attachments.push(asset);
                        }
                        Ok((symbols, target_attachments))
                    },
                ) {
                Ok(value) => value,
                Err(err) => return Err((err, parse_context.messages)),
            };
            symbols.extend(if is_stage {
                create_stage_dependent_symbols(STAGE_FIELD_VALUE_ISTRING)
            } else {
                create_sprite_dependent_symbols(target.get_field_value())
            });
            for attachment in &attachments {
                match attachment {
                    TargetAttachment::Costume(sb3_costume, _) => {
                        let field_name_istring: IString = sb3_costume.name.as_str().into();
                        if is_stage {
                            extend_categories_for_field_value(
                                [BACKDROPS_CATEGORY_ID, BACKDROP_TARGETS_CATEGORY_ID].into_iter(),
                                field_name_istring,
                                &mut field_category_entries,
                                &mut field_entry_categories,
                            );
                        } else {
                            add_category_for_field_value(
                                COSTUMES_CATEGORY_ID,
                                field_name_istring,
                                &mut field_category_entries,
                                &mut field_entry_categories,
                            );
                        }
                    }
                    TargetAttachment::Sound(sb3_sound, _) => {
                        add_category_for_field_value(
                            SOUNDS_CATEGORY_ID,
                            sb3_sound.name.as_str().into(),
                            &mut field_category_entries,
                            &mut field_entry_categories,
                        );
                    }
                    TargetAttachment::Var(..)
                    | TargetAttachment::List(..)
                    | TargetAttachment::CustomBlock(..)
                    | TargetAttachment::Broadcast { .. } => (),
                }
            }
            target_attachments.insert(target.get_namespace_name().clone(), attachments);
            for (key, symbol) in symbols {
                let is_list = symbol
                    .known_block
                    .as_ref()
                    .map(|value| matches!(value.as_ref(), KnownBlock::List { .. }))
                    .unwrap_or(false);
                let symbol = symbol_table.new_symbol(symbol);
                if is_list {
                    patch_in_list_methods(&mut symbol_table, symbol);
                }
                symbol_table.insert_child(target_symbol, key, symbol);
            }
        }
        let Some(stage_symbol) = symbol_table.get_child(targets_symbol, STAGE_ISTRING) else {
            unreachable!() // There is always a stage
        };
        let broadcasts_symbol = symbol_table.new_child_symbol(
            root_symbol,
            literal!("broadcasts"),
            None,
            parse_context.broadcasts.len(),
        );
        {
            let Some(stage_target_attachments) = target_attachments.get_mut(STAGE_ISTRING) else {
                unreachable!() // There is always a stage
            };
            for (key, value) in &parse_context.broadcasts {
                let (symbol, target_attachment) = value.derive_related_data(&mut rng);
                stage_target_attachments.push(target_attachment);
                let symbol = symbol_table.new_symbol(symbol);
                symbol_table.insert_child(broadcasts_symbol, key.clone(), symbol);
                extend_categories_for_field_value(
                    [BROADCASTS_CATEGORY_ID].into_iter(),
                    key.clone(),
                    &mut field_category_entries,
                    &mut field_entry_categories,
                );
            }
        }
        let variables_symbol =
            symbol_table.new_child_symbol(root_symbol, literal!("vars"), None, 0);
        let lists_symbol = symbol_table.new_child_symbol(root_symbol, literal!("lists"), None, 0);
        let mut global_namespace = CodegenNamespace::new();
        {
            let Some(stage_target_attachments) = target_attachments.get_mut(STAGE_ISTRING) else {
                unreachable!() // There is always a stage
            };
            for (name, symbol) in parse_context.global_symbols.drain() {
                match &symbol {
                    TargetSymbolDescriptor::Var(_) => {
                        let (symbol, attachment, asset_file) =
                            match derive_related_data_of_target_symbol(
                                &symbol,
                                &mut rng,
                                &mut global_namespace,
                                parse_context
                                    .settings
                                    .resources_path
                                    .as_deref()
                                    .unwrap_or(Path::new(CURRENT_DIRECTORY_STR)),
                            ) {
                                Ok((symbol, attachment, asset_file)) => {
                                    (symbol, attachment, asset_file)
                                }
                                Err(err) => {
                                    return Err((err, parse_context.messages));
                                }
                            };
                        if let Some(AssetFile {
                            file_name,
                            file_path,
                        }) = asset_file
                        {
                            asset_files.insert(file_name, file_path);
                        }
                        if let Some(KnownBlock::Variable {
                            canonical_name,
                            id: _,
                            assign: _,
                            change_by: _,
                            bind_info: _,
                        }) = symbol.known_block.as_deref()
                        {
                            add_category_for_field_value(
                                PROPERTIES_CATEGORY_ID,
                                canonical_name.as_str().into(),
                                &mut field_category_entries,
                                &mut field_entry_categories,
                            );
                        }
                        let mut symbol_for_stage: Symbol = Symbol {
                            known_block: symbol
                                .known_block
                                .as_ref()
                                .map(|value| Rc::new(value.as_ref().clone())),
                            namespace: symbol.namespace.clone(),
                            parent: symbol.parent,
                            sprite_name: None,
                        };
                        add_bind_info(&mut symbol_for_stage, STAGE_FIELD_VALUE_ISTRING);
                        if let Some(attachment) = attachment {
                            stage_target_attachments.push(attachment);
                        }
                        let symbol_for_stage = symbol_table.new_symbol(symbol_for_stage);
                        let symbol = symbol_table.new_symbol(symbol);
                        symbol_table.insert_child(stage_symbol, name.clone(), symbol_for_stage);
                        symbol_table.insert_child(variables_symbol, name, symbol);
                    }
                    TargetSymbolDescriptor::List(_) | TargetSymbolDescriptor::FileList(_) => {
                        let (symbol, attachment, asset_file) =
                            match derive_related_data_of_target_symbol(
                                &symbol,
                                &mut rng,
                                &mut global_namespace,
                                parse_context
                                    .settings
                                    .resources_path
                                    .as_deref()
                                    .unwrap_or(Path::new(CURRENT_DIRECTORY_STR)),
                            ) {
                                Ok((symbol, attachment, asset_file)) => {
                                    (symbol, attachment, asset_file)
                                }
                                Err(err) => {
                                    return Err((err, parse_context.messages));
                                }
                            };
                        if let Some(AssetFile {
                            file_name,
                            file_path,
                        }) = asset_file
                        {
                            asset_files.insert(file_name, file_path);
                        }
                        if let Some(attachment) = attachment {
                            stage_target_attachments.push(attachment);
                        }
                        let symbol = symbol_table.new_symbol(symbol);
                        patch_in_list_methods(&mut symbol_table, symbol);
                        symbol_table.insert_child(lists_symbol, name, symbol);
                    }
                    _ => (), // Handled just to be sure although it shouldn't happen
                }
            }
        }
        let mut block_counter = IdCounter::new();
        let next_block_id = block_counter.get_new_id();
        let mut this = Self {
            sb3: Sb3Root::default(),
            targets,
            symbol_table,
            data_symbol_context: GrazeSb3GeneratorDataSymbolsContext {
                global_vars: variables_symbol,
                global_lists: lists_symbol,
                local_vars: variables_symbol,
                local_lists: lists_symbol,
                stage: stage_symbol,
            },
            field_category_entries,
            field_entry_categories,
            block_counter,
            rng,
            arg_stack: Vec::new(),
            scope_stack: vec![HashMap::new()],
            current_block_id: next_block_id,
            current_parent: None,
            current_sb3_target: None,
            current_target_symbol_name: EMPTY_ISTRING_REF.clone(),
            current_target_configured: false,
            uninitialized_stage: Some(Sb3Target::new_stage()),
            current_previous_block: None,
            formatted_string_context: FormattedStringContext::new(),
            target_attachments,
            asset_files,
            lint_context: Default::default(),
            settings: std::mem::take(&mut parse_context.settings),
            messages: Vec::new(),
            successful: true,
        };
        for (extension, source_span) in &parse_context.extensions {
            if library::add_builtin_extension(&mut this, root_symbol, extension)
                .or_else(|| {
                    let mut path = this
                        .settings
                        .extensions_path
                        .as_deref()
                        .unwrap_or(Path::new(CURRENT_DIRECTORY_STR))
                        .join(extension.as_str());
                    path.add_extension("toml");
                    let use_cache = this.settings.use_cached_extensions;
                    let create_cache = this.settings.create_cached_extensions;
                    library::add_external_extension(
                        &mut this,
                        root_symbol,
                        &path,
                        use_cache,
                        create_cache,
                    )
                })
                .is_none()
            {
                return Err((
                    GrazeSb3GeneratorCreationError::UnknownExtension {
                        source_span: *source_span,
                    },
                    parse_context.messages,
                ));
            }
        }
        Ok(this)
    }

    pub fn new_block(&mut self) {
        self.current_block_id = self.block_counter.get_new_id();
    }

    pub fn get_current_block_id(&mut self) -> IdString {
        self.current_block_id.clone()
    }

    pub fn push_param(&mut self, block_arg: Param) {
        self.arg_stack.push(block_arg);
    }

    pub fn pop_param(&mut self) -> Option<Param> {
        self.arg_stack.pop()
    }

    pub fn resolve_path<'a, I>(&self, mut iterator: I) -> Option<SymbolId>
    where
        I: Iterator<Item = &'a str>,
    {
        iterator.try_fold(SymbolId::default(), |current, next| {
            if next == "super" {
                Some(self.symbol_table[current].parent)
            } else {
                self.symbol_table.get_child(current, next)
            }
        })
    }

    pub fn resolve_identifier(&self, identifier: &Identifier) -> Option<SymbolId> {
        self.resolve_path(identifier.iter().map(|value| value.value.as_str()))
    }
}

pub fn compute_hash(path: &Path) -> Result<String, std::io::Error> {
    use std::fs::File;
    let mut file = File::open(path)?;
    let mut data: Vec<u8> = Vec::new();
    file.read_to_end(&mut data)?;
    let digest = md5::compute(data);
    let hex_digest = format!("{:x}", digest);
    Ok(hex_digest)
}

pub use symbol_data_derivation::{derive_related_data_of_target_symbol, patch_in_list_methods};
pub mod symbol_data_derivation {
    use std::{
        collections::{HashMap, HashSet},
        ffi::OsStr,
        path::{Path, PathBuf},
        rc::Rc,
        sync::{Arc, LazyLock},
    };

    use arcstr::{ArcStr as IString, literal};
    use grazelang_types::{
        BACKDROP_TARGETS_CATEGORY_ID, BACKDROPS_CATEGORY_ID, COSTUMES_CATEGORY_ID, CallBlockParam,
        CallBlockParamKind, HasShadow, LISTS_CATEGORY_ID, MethodSignature, SOUNDS_CATEGORY_ID,
        project_json::{
            self, Sb3Costume, Sb3FieldValue, Sb3ListDeclaration, Sb3Primitive, Sb3PrimitiveBlock,
            Sb3Sound, Sb3VariableDeclaration, TargetAttachment,
        },
    };
    use rand::Rng;

    use crate::{
        codegen::{
            core::{AssetFile, GrazeSb3GeneratorCreationError, compute_hash},
            ids::generate_random_id_string,
        },
        lexer::SourceSpan,
        names::CodegenNamespace,
        parser::{
            context::{
                CustomBlockDescriptor, FileListDescriptor, KnownBlock, ListDescriptor, Symbol,
                SymbolId, SymbolTable, TargetSymbolDescriptor, VarDescriptor,
            },
            cst::CustomBlockParamKindValue,
        },
    };
    pub type TargetSymbolData = (Symbol, Option<TargetAttachment>, Option<AssetFile>);

    pub fn patch_in_list_methods(symbol_table: &mut SymbolTable, symbol_id: SymbolId) {
        static LIST_METHODS: LazyLock<HashMap<IString, Arc<MethodSignature>>> =
            LazyLock::new(|| {
                HashMap::from([
                    (
                        literal!("push"),
                        Arc::new(MethodSignature {
                            opcode: literal!("data_addtolist"),
                            unbound_params: vec![CallBlockParam {
                                kind: CallBlockParamKind::Input {
                                    default: Some("thing".into()),
                                },
                                name: literal!("ITEM"),
                            }],
                            is_singleton: false,
                        }),
                    ),
                    (
                        literal!("remove"),
                        Arc::new(MethodSignature {
                            opcode: literal!("data_deleteoflist"),
                            unbound_params: vec![CallBlockParam {
                                kind: CallBlockParamKind::Input {
                                    default: Some(Sb3PrimitiveBlock::Integer("1".into())),
                                },
                                name: literal!("INDEX"),
                            }],
                            is_singleton: false,
                        }),
                    ),
                    (
                        literal!("clear"),
                        Arc::new(MethodSignature {
                            opcode: literal!("data_deletealloflist"),
                            unbound_params: vec![],
                            is_singleton: false,
                        }),
                    ),
                    (
                        literal!("insert"),
                        Arc::new(MethodSignature {
                            opcode: literal!("data_insertatlist"),
                            unbound_params: vec![
                                CallBlockParam {
                                    kind: CallBlockParamKind::Input {
                                        default: Some(Sb3PrimitiveBlock::Integer("1".into())),
                                    },
                                    name: literal!("INDEX"),
                                },
                                CallBlockParam {
                                    kind: CallBlockParamKind::Input {
                                        default: Some("thing".into()),
                                    },
                                    name: literal!("ITEM"),
                                },
                            ],
                            is_singleton: false,
                        }),
                    ),
                    (
                        literal!("set"),
                        Arc::new(MethodSignature {
                            opcode: literal!("data_replaceitemoflist"),
                            unbound_params: vec![
                                CallBlockParam {
                                    kind: CallBlockParamKind::Input {
                                        default: Some(Sb3PrimitiveBlock::Integer("1".into())),
                                    },
                                    name: literal!("INDEX"),
                                },
                                CallBlockParam {
                                    kind: CallBlockParamKind::Input {
                                        default: Some("thing".into()),
                                    },
                                    name: literal!("ITEM"),
                                },
                            ],
                            is_singleton: false,
                        }),
                    ),
                    (
                        literal!("get"),
                        Arc::new(MethodSignature {
                            opcode: literal!("data_itemoflist"),
                            unbound_params: vec![CallBlockParam {
                                kind: CallBlockParamKind::Input {
                                    default: Some(Sb3PrimitiveBlock::Integer("1".into())),
                                },
                                name: literal!("INDEX"),
                            }],
                            is_singleton: false,
                        }),
                    ),
                    (
                        literal!("find"),
                        Arc::new(MethodSignature {
                            opcode: literal!("data_itemnumoflist"),
                            unbound_params: vec![CallBlockParam {
                                kind: CallBlockParamKind::Input {
                                    default: Some("thing".into()),
                                },
                                name: literal!("ITEM"),
                            }],
                            is_singleton: false,
                        }),
                    ),
                    (
                        literal!("len"),
                        Arc::new(MethodSignature {
                            opcode: literal!("data_lengthoflist"),
                            unbound_params: vec![],
                            is_singleton: true,
                        }),
                    ),
                    (
                        literal!("contains"),
                        Arc::new(MethodSignature {
                            opcode: literal!("data_listcontainsitem"),
                            unbound_params: vec![CallBlockParam {
                                kind: CallBlockParamKind::Input {
                                    default: Some("thing".into()),
                                },
                                name: literal!("ITEM"),
                            }],
                            is_singleton: false,
                        }),
                    ),
                    (
                        literal!("show"),
                        Arc::new(MethodSignature {
                            opcode: literal!("data_showlist"),
                            unbound_params: vec![],
                            is_singleton: false,
                        }),
                    ),
                    (
                        literal!("hide"),
                        Arc::new(MethodSignature {
                            opcode: literal!("data_hidelist"),
                            unbound_params: vec![],
                            is_singleton: false,
                        }),
                    ),
                ])
            });
        let Some(known_block) = symbol_table[symbol_id].known_block.as_ref() else {
            return;
        };
        let bound_params = Rc::<[_]>::from([(
            CallBlockParam {
                kind: CallBlockParamKind::Field {
                    default: None,
                    category: LISTS_CATEGORY_ID,
                },
                name: literal!("LIST"),
            },
            known_block.as_ref().clone(),
        )]);
        for (name, signature) in LIST_METHODS.iter() {
            symbol_table.new_child_symbol(
                symbol_id,
                name.clone(),
                Some(Rc::new(KnownBlock::BoundMethod {
                    signature: signature.clone(),
                    bound_params: bound_params.clone(),
                })),
                0,
            );
        }
    }

    pub fn derive_related_data_of_target_symbol<T>(
        this: &TargetSymbolDescriptor,
        rng: &mut T,
        namespace: &mut CodegenNamespace,
        resource_directory: &Path,
    ) -> Result<TargetSymbolData, GrazeSb3GeneratorCreationError>
    where
        T: Rng,
    {
        match this {
            TargetSymbolDescriptor::CustomBlockDescriptor(descriptor) => {
                Ok(handle_custom_block(descriptor, rng))
            }
            TargetSymbolDescriptor::Var(descriptor) => {
                Ok(handle_variable(descriptor, rng, namespace))
            }
            TargetSymbolDescriptor::List(descriptor) => {
                Ok(handle_list_descriptor(descriptor, rng, namespace))
            }
            TargetSymbolDescriptor::FileList(descriptor) => {
                handle_file_list_descriptor(descriptor, rng, namespace, resource_directory)
            }
            TargetSymbolDescriptor::Costume(descriptor) => process_asset(
                &descriptor.name,
                descriptor.canonical_name.as_ref(),
                &descriptor.source,
                resource_directory,
                HashSet::from([COSTUMES_CATEGORY_ID]),
                descriptor.source_span,
                |asset_id, name, md5ext, data_format| {
                    TargetAttachment::Costume(
                        Sb3Costume {
                            asset_id,
                            name,
                            md5ext,
                            data_format,
                            bitmap_resolution: Some(2.0),
                            rotation_center_x: descriptor.rotation_center_x.unwrap_or(0.0),
                            rotation_center_y: descriptor.rotation_center_y.unwrap_or(0.0),
                        },
                        descriptor.symbol_idx,
                    )
                },
            ),
            TargetSymbolDescriptor::Backdrop(descriptor) => process_asset(
                &descriptor.name,
                descriptor.canonical_name.as_ref(),
                &descriptor.source,
                resource_directory,
                HashSet::from([BACKDROPS_CATEGORY_ID, BACKDROP_TARGETS_CATEGORY_ID]),
                descriptor.source_span,
                |asset_id, name, md5ext, data_format| {
                    TargetAttachment::Costume(
                        Sb3Costume {
                            asset_id,
                            name,
                            md5ext,
                            data_format,
                            bitmap_resolution: Some(2.0),
                            rotation_center_x: descriptor.rotation_center_x.unwrap_or(0.0),
                            rotation_center_y: descriptor.rotation_center_y.unwrap_or(0.0),
                        },
                        descriptor.symbol_idx,
                    )
                },
            ),
            TargetSymbolDescriptor::Sound(descriptor) => process_asset(
                &descriptor.name,
                descriptor.canonical_name.as_ref(),
                &descriptor.source,
                resource_directory,
                HashSet::from([SOUNDS_CATEGORY_ID]),
                descriptor.source_span,
                |asset_id, name, md5ext, data_format| {
                    TargetAttachment::Sound(
                        Sb3Sound {
                            asset_id,
                            name,
                            md5ext,
                            data_format,
                            rate: 48000.0,
                            sample_count: 1124,
                        },
                        descriptor.symbol_idx,
                    )
                },
            ),
        }
    }

    pub fn extend_path_safely(
        directory: &Path,
        rest: &str,
        source_span: SourceSpan,
    ) -> Result<PathBuf, GrazeSb3GeneratorCreationError> {
        let new_path = directory
            .join(rest)
            .canonicalize()
            .map_err(|_| GrazeSb3GeneratorCreationError::CouldNotFindAsset { source_span })?;
        if !new_path.starts_with(directory) {
            return Err(
                GrazeSb3GeneratorCreationError::PathTriesToEscapeResourceDirectory {
                    path: new_path,
                    source_span,
                },
            );
        }
        Ok(new_path)
    }

    fn process_asset<F>(
        name: &str,
        canonical_name: Option<&IString>,
        source: &str,
        resource_directory: &Path,
        categories: HashSet<u32>,
        source_span: SourceSpan,
        create_attachment: F,
    ) -> Result<TargetSymbolData, GrazeSb3GeneratorCreationError>
    where
        F: FnOnce(String, String, String, String) -> TargetAttachment,
    {
        let path = extend_path_safely(resource_directory, source, source_span)?;
        let asset_id = compute_hash(&path)
            .map_err(|_| GrazeSb3GeneratorCreationError::CouldNotFindAsset { source_span })?;
        let ext = Path::new(source)
            .extension()
            .and_then(OsStr::to_str)
            .unwrap_or("");
        let md5ext = format!("{}.{}", asset_id, ext);
        let canonical_name = canonical_name
            .map(ToString::to_string)
            .unwrap_or_else(|| name.to_string());
        let symbol = Symbol {
            known_block: Some(Rc::new(KnownBlock::FieldValue {
                value: Sb3FieldValue::Normal(Sb3Primitive::String(canonical_name.clone())),
                categories,
            })),
            namespace: HashMap::new(),
            parent: Default::default(),
            sprite_name: None,
        };
        let attachment =
            create_attachment(asset_id, canonical_name, md5ext.clone(), ext.to_string());
        let asset_file = AssetFile {
            file_name: md5ext,
            file_path: source.into(),
        };
        Ok((symbol, Some(attachment), Some(asset_file)))
    }

    fn handle_custom_block<T>(descriptor: &CustomBlockDescriptor, rng: &mut T) -> TargetSymbolData
    where
        T: Rng,
    {
        let proccode = descriptor.canonical_name.clone().unwrap_or_else(|| {
            if descriptor.args.is_empty() {
                return descriptor.name.clone();
            }
            let mut proccode =
                String::with_capacity(descriptor.name.len() + 3 * descriptor.args.len());
            proccode.push_str(descriptor.name.as_str());
            for arg in &descriptor.args {
                proccode.push_str(" %");
                proccode.push(match &arg.kind {
                    CustomBlockParamKindValue::Number => 'n',
                    CustomBlockParamKindValue::String => 's',
                    CustomBlockParamKindValue::Boolean => 'b',
                });
            }
            proccode.into()
        });
        let mut call_params = Vec::with_capacity(descriptor.args.len());
        let mut params = Vec::with_capacity(descriptor.args.len());
        for arg in &descriptor.args {
            let arg_id = generate_random_id_string(rng);
            call_params.push(CallBlockParam {
                kind: grazelang_types::CallBlockParamKind::Input {
                    default: match arg.kind {
                        CustomBlockParamKindValue::Number => Some(
                            grazelang_types::project_json::Sb3PrimitiveBlock::Number("1".into()),
                        ),
                        CustomBlockParamKindValue::String => Some(
                            grazelang_types::project_json::Sb3PrimitiveBlock::String("".into()),
                        ),
                        CustomBlockParamKindValue::Boolean => None,
                    },
                },
                name: arg_id.clone(),
            });
            params.push((
                arg_id,
                if arg.kind == CustomBlockParamKindValue::Boolean {
                    HasShadow::No
                } else {
                    HasShadow::Yes
                },
            ));
        }
        let custom_block = KnownBlock::CustomBlock {
            proccode,
            call_params,
            params,
            is_warp: descriptor.is_warp,
        };
        (
            Symbol {
                known_block: Some(Rc::new(custom_block.clone())),
                namespace: HashMap::new(),
                parent: Default::default(),
                sprite_name: None,
            },
            Some(
                grazelang_types::project_json::TargetAttachment::CustomBlock(
                    descriptor.name.clone(),
                    custom_block,
                ),
            ),
            None,
        )
    }

    fn handle_variable<T>(
        descriptor: &VarDescriptor,
        rng: &mut T,
        namespace: &mut CodegenNamespace,
    ) -> TargetSymbolData
    where
        T: Rng,
    {
        let id = generate_random_id_string(rng);
        let namespace_input_name = if descriptor.is_cloud {
            ("\u{2601} ".to_string() + descriptor.name.as_str()).into()
        } else {
            descriptor.name.clone()
        };
        let canonical_name = namespace.introduce_new_symbol(
            descriptor.canonical_name.as_ref().map(|v| v.to_string()),
            namespace_input_name,
        );
        let initial_value = if descriptor.value_is_initial_value {
            descriptor.value.clone()
        } else {
            "".into()
        };
        (
            Symbol {
                known_block: Some(Rc::new(KnownBlock::new_variable(
                    canonical_name.clone(),
                    id.clone(),
                    None,
                ))),
                namespace: HashMap::new(),
                parent: Default::default(),
                sprite_name: None,
            },
            Some(grazelang_types::project_json::TargetAttachment::Var(
                id.to_string(),
                Sb3VariableDeclaration {
                    name: canonical_name,
                    value: initial_value,
                    is_cloud: descriptor.is_cloud,
                },
            )),
            None,
        )
    }

    fn handle_list_descriptor<T: Rng>(
        descriptor: &ListDescriptor,
        rng: &mut T,
        namespace: &mut CodegenNamespace,
    ) -> TargetSymbolData {
        let id = generate_random_id_string(rng);
        let canonical_name = namespace.introduce_new_symbol(
            descriptor.canonical_name.as_ref().map(|v| v.to_string()),
            descriptor.name.clone(),
        );
        let initial_value = if descriptor.value_is_initial_value {
            descriptor.value.clone()
        } else {
            Vec::new()
        };
        handle_list(id, canonical_name, initial_value)
    }

    fn handle_file_list_descriptor<T: Rng>(
        descriptor: &FileListDescriptor,
        rng: &mut T,
        namespace: &mut CodegenNamespace,
        resource_directory: &Path,
    ) -> Result<TargetSymbolData, GrazeSb3GeneratorCreationError> {
        use std::{
            fs::File,
            io::{BufRead, BufReader},
        };
        let id = generate_random_id_string(rng);
        let canonical_name = namespace.introduce_new_symbol(
            descriptor.canonical_name.as_ref().map(|v| v.to_string()),
            descriptor.name.clone(),
        );
        let initial_value = if descriptor.value_is_initial_value {
            let source_span = descriptor.source_span;
            let path = extend_path_safely(resource_directory, &descriptor.source, source_span)?;
            let reader =
                BufReader::new(File::open(path).map_err(|_| {
                    GrazeSb3GeneratorCreationError::CouldNotFindAsset { source_span }
                })?);
            reader
                .lines()
                .map(|item| {
                    Ok(project_json::Sb3PrimitiveOrBool::from(item.map_err(
                        |_| GrazeSb3GeneratorCreationError::AssetWithBadEncoding { source_span },
                    )?))
                })
                .collect::<Result<Vec<_>, _>>()?
        } else {
            Vec::new()
        };
        Ok(handle_list(id, canonical_name, initial_value))
    }

    fn handle_list(
        id: IString,
        canonical_name: String,
        initial_value: Vec<project_json::Sb3PrimitiveOrBool>,
    ) -> TargetSymbolData {
        (
            Symbol {
                known_block: Some(Rc::new(KnownBlock::List {
                    canonical_name: canonical_name.clone(),
                    id: id.clone(),
                })),
                namespace: HashMap::new(),
                parent: Default::default(),
                sprite_name: None,
            },
            Some(grazelang_types::project_json::TargetAttachment::List(
                id.to_string(),
                Sb3ListDeclaration(canonical_name, initial_value),
            )),
            None,
        )
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum Param {
    Owned(Box<KnownBlock>),
    LazyIdentifier(Identifier),
    BlockStack(Option<String>),
}

macro_rules! static_resolve_identifier {
    ($context:expr, [$start:expr $(, $segments:expr)* $(,)?]) => {
        static_resolve_identifier!($context, Default::default(), [$start $(, $segments)*])
    };
    ($context:expr, $current:expr, [$start:expr $(, $segments:expr)* $(,)?]) => {
        static_resolve_identifier!(
            $context,
            {
                if let Some(child) = $context.symbol_table.get_child($current, $start) {
                    child
                } else {
                    unreachable!() // The caller ensures that this symbol exists
                }
            },
            [$($segments)*]
        )
    };
    ($context:expr, $current:expr, []) => {
        $current
    };
}

macro_rules! with_known_block {
    ($context:expr, $param:expr, $param_source_span:expr, $known_block:ident => $action:expr) => {
        match $param {
            Param::Owned(ref $known_block) => $action,
            Param::LazyIdentifier(value) => {
                let symbol_id = $context.resolve_identifier(&value).ok_or_else(|| {
                    GrazeSb3GeneratorError::UnknownIdentifier {
                        identifier: value.clone(),
                    }
                })?;
                let symbol = &$context.symbol_table[symbol_id];
                let known_block_rc = symbol.known_block.clone();
                let $known_block = known_block_rc.as_ref().ok_or_else(|| {
                    GrazeSb3GeneratorError::IdentifierNotABlock {
                        identifier: value.clone(),
                    }
                })?;
                $action
            }
            Param::BlockStack(_) => {
                return Err(GrazeSb3GeneratorError::BlockStackHasNoKnownBlock {
                    source_span: $param_source_span,
                })
            }
        }
    };
}

pub fn emit_message_eager(
    context: &mut GrazeSb3GeneratorContext,
    message: GrazeSourceMessage,
    message_type: GrazeMessageSetting,
) {
    if context.settings.message_setting >= message_type {
        context.messages.push(message);
    }
}

macro_rules! emit_error {
    ($err:expr, $context:expr) => {{
        let err = $err;
        let context = &mut *$context;
        if matches!(
            context.settings.message_setting,
            GrazeMessageSetting::ExitOnError | GrazeMessageSetting::ExitOnErrorUnlogged
        ) {
            return Err(err);
        }
        emit_message_eager(context, err.into(), GrazeMessageSetting::Errors);
    }};
}

macro_rules! extract_data_from_dictionary_value {
    ($context:expr, $entry:expr, $pattern:pat => $value:expr, $pattern_2:pat => $value_2:expr) => {
        match $entry {
            $pattern => match $value {
                Ok(value) => Some({
                    let $pattern_2 = value;
                    $value_2
                }),
                Err(err) => {
                    emit_error!(
                        GrazeSb3GeneratorError::DictionaryTypeError { error: err },
                        $context
                    );
                    None
                }
            },
            _ => None,
        }
    };
}

macro_rules! pop_param {
    ($context:expr) => {
        if let Some(param) = $context.pop_param() {
            param
        } else {
            emit_error!(GrazeSb3GeneratorError::PoppedEmptyStack, $context);
            Param::Owned(Box::new(KnownBlock::Empty))
        }
    };
}

macro_rules! pop_param_result {
    ($context:expr) => {
        if let Some(param) = $context.pop_param() {
            Ok(param)
        } else {
            emit_error!(GrazeSb3GeneratorError::PoppedEmptyStack, $context);
            Ok(Param::Owned(Box::new(KnownBlock::Empty)))
        }
    };
}

macro_rules! pop_n_params {
    ($context:expr, $n:expr) => {
        iter::repeat_with(|| pop_param_result!($context))
            .take($n)
            .collect::<Result<Vec<_>, _>>()?
    };
}

macro_rules! pop_param_stack {
    ($context:expr) => {
        if let Some(param) = $context.pop_param() {
            param
        } else {
            emit_error!(GrazeSb3GeneratorError::PoppedEmptyStack, $context);
            Param::BlockStack(None)
        }
    };
}

pub mod helpers {
    use std::{
        collections::HashMap,
        path::{Path, PathBuf},
        rc::Rc,
    };

    use super::{
        DataNameUsage, GrazeSb3GeneratorContext, GrazeSb3GeneratorError, Param, emit_message_eager,
    };
    use crate::{
        eval::cast::{IsValidI128, JsPrimitive, ScratchVmToBoolean, ScratchVmToNumber},
        lexer::SourceSpan,
        library::{BlockShape, get_block_shape},
        messages::types::{GrazeSourceMessage, GrazeSourceWarning, GrazeSourceWarningKind},
        parser::{
            context::{
                BROADCAST_CATEGORIES, IdString, NO_CATEGORIES, ResolveKnownBlock, Symbol, SymbolId,
            },
            cst::{self, GetPos, Identifier},
        },
        settings::GrazeMessageSetting,
    };
    use arcstr::ArcStr as IString;
    use grazelang_types::{
        ANY_CATEGORY_ID, CallBlockParam, CallBlockParamKind, CallableKnownBlockSignature,
        HasShadow, INTEGERS_CATEGORY_ID, KnownBlock, PROPERTIES_CATEGORY_ID,
        project_json::{
            IsShadow, Sb3Block, Sb3BlockMutation, Sb3FieldValue, Sb3InputRepr, Sb3InputValue,
            Sb3NormalBlock, Sb3PrimitiveBlock, Sb3PrimitiveOrBool,
        },
    };

    pub fn get_symbol_id(
        context: &mut GrazeSb3GeneratorContext,
        identifier: &Identifier,
    ) -> Result<SymbolId, GrazeSb3GeneratorError> {
        context.resolve_identifier(identifier).ok_or_else(|| {
            GrazeSb3GeneratorError::UnknownIdentifier {
                identifier: identifier.clone(),
            }
        })
    }

    pub fn get_known_block<'a>(
        symbol: &'a Symbol,
        identifier: &Identifier,
    ) -> Result<&'a Rc<KnownBlock>, GrazeSb3GeneratorError> {
        symbol
            .known_block
            .as_ref()
            .ok_or_else(|| GrazeSb3GeneratorError::IdentifierNotABlock {
                identifier: identifier.clone(),
            })
    }

    pub fn make_block(
        parent: Option<String>,
        opcode: String,
        inputs: HashMap<String, Sb3InputValue>,
        fields: HashMap<String, Sb3FieldValue>,
        shadow: bool,
        mutation: Option<Sb3BlockMutation>,
    ) -> Sb3Block {
        let top_level = parent.is_none();
        Sb3Block::Normal(Sb3NormalBlock {
            opcode,
            next: None,
            parent,
            inputs,
            fields,
            shadow,
            top_level,
            mutation,
            x: top_level.then_some(0.0),
            y: top_level.then_some(0.0),
        })
    }

    pub fn make_top_level_block(
        opcode: String,
        inputs: HashMap<String, Sb3InputValue>,
        fields: HashMap<String, Sb3FieldValue>,
        shadow: bool,
        mutation: Option<Sb3BlockMutation>,
        pos: (f64, f64),
    ) -> Sb3Block {
        Sb3Block::Normal(Sb3NormalBlock {
            opcode,
            next: None,
            parent: None,
            inputs,
            fields,
            shadow,
            top_level: true,
            mutation,
            x: Some(pos.0),
            y: Some(pos.1),
        })
    }

    pub fn set_params_or_unreachable(
        block: Option<&mut Sb3Block>,
        inputs: HashMap<String, Sb3InputValue>,
        fields: HashMap<String, Sb3FieldValue>,
    ) {
        match block {
            Some(Sb3Block::Normal(block)) => {
                block.inputs = inputs;
                block.fields = fields;
            }
            _ => unreachable!(), // caller allows unreachable!
        }
    }

    pub fn wrap_in_reporter<F, O>(context: &mut GrazeSb3GeneratorContext, action: F) -> O
    where
        O: Sized,
        F: FnOnce(&mut GrazeSb3GeneratorContext, Option<String>, IString) -> O,
    {
        let block_id = context.get_current_block_id();
        let old_parent = context.current_parent.replace(block_id.to_string());
        context.new_block();
        let out = action(context, old_parent.clone(), block_id);
        context.current_parent = old_parent;
        out
    }

    pub fn wrap_in_statement<F, O>(context: &mut GrazeSb3GeneratorContext, action: F) -> O
    where
        O: Sized,
        F: FnOnce(&mut GrazeSb3GeneratorContext, Option<String>, IString) -> O,
    {
        let block_id = context.get_current_block_id();
        let old_parent = context.current_parent.replace(block_id.to_string());
        context.new_block();
        if let Some(previous) = context.current_previous_block.take() {
            if let Some(Sb3Block::Normal(block)) = context
                .current_sb3_target
                .as_mut()
                .and_then(|value| value.blocks.get_mut(previous.as_str()))
            {
                block.next = Some(block_id.to_string());
            } else {
                unreachable!() // Previous block is only set to a block id of an existing block
                // Current sb3 target is also always set to some value when a statement is created
            }
        } else if old_parent.is_some() {
            // First statement in block stack is used in STACK argument of parent or similar
            let value = Param::BlockStack(Some(block_id.to_string()));
            context.push_param(value);
        }
        let out = action(context, old_parent.clone(), block_id.clone());
        context.current_parent = Some(block_id.to_string());
        context.current_previous_block = Some(block_id);
        out
    }

    pub fn introduce_input_menu(
        opcode: &IString,
        field_name: &IString,
        value: Sb3FieldValue,
        context: &mut GrazeSb3GeneratorContext,
    ) -> IdString {
        wrap_in_reporter(context, |context, parent, this_id| {
            add_block(
                context,
                &this_id,
                make_block(
                    parent,
                    opcode.to_string(),
                    HashMap::new(),
                    HashMap::from([(field_name.to_string(), value)]),
                    true,
                    None,
                ),
            );
            this_id
        })
    }

    pub fn create_input_value<D>(
        input_repr: Option<(Sb3InputRepr, IsShadow)>,
        default: Option<D>,
    ) -> Option<Sb3InputValue>
    where
        ((Sb3InputRepr, IsShadow), Option<D>): Into<Sb3InputValue>,
        D: Into<Sb3InputValue>,
    {
        if let Some(input_repr) = input_repr {
            Some((input_repr, default).into())
        } else {
            default.map(Into::into)
        }
    }

    pub fn create_input_value_with_default<D>(
        input_repr: Option<(Sb3InputRepr, IsShadow)>,
        default: D,
    ) -> Sb3InputValue
    where
        ((Sb3InputRepr, IsShadow), Option<D>): Into<Sb3InputValue>,
        D: Into<Sb3InputValue>,
    {
        if let Some(input_repr) = input_repr {
            (input_repr, Some(default)).into()
        } else {
            default.into()
        }
    }

    pub fn add_known_block_to_params(
        context: &mut GrazeSb3GeneratorContext,
        param: &CallBlockParam,
        value: &KnownBlock,
        known_block_source_span: SourceSpan,
        inputs: &mut HashMap<String, Sb3InputValue>,
        fields: &mut HashMap<String, Sb3FieldValue>,
    ) -> Result<(), GrazeSb3GeneratorError> {
        let param_name = param.name.to_string();
        match &param.kind {
            CallBlockParamKind::Input { default } => {
                if let Some(input_value) = create_input_value(
                    known_block_to_input_repr_no_menu(value, known_block_source_span, context)?,
                    default.as_ref(),
                ) {
                    inputs.insert(param_name, input_value);
                }
            }
            CallBlockParamKind::Field { category, .. } => {
                fields.insert(param_name, {
                    let (field_value, categories) =
                        value.resolve_for_field(known_block_source_span, context);
                    if !(categories.contains(category)
                        || (*category == INTEGERS_CATEGORY_ID && field_value.is_valid_i128())
                        || *category == ANY_CATEGORY_ID)
                    {
                        emit_message_eager(
                            context,
                            GrazeSourceMessage::Warning(
                                GrazeSourceWarning::Specific(
                                    match value {
                                        KnownBlock::PrimitiveBlock {
                                            value:
                                                Sb3PrimitiveBlock::Variable { .. }
                                                | Sb3PrimitiveBlock::List { .. }
                                                | Sb3PrimitiveBlock::Broadcast { .. },
                                        } => GrazeSourceWarningKind::FieldValueIncorrect,
                                        KnownBlock::PrimitiveBlock { .. } => {
                                            GrazeSourceWarningKind::LiteralFieldValueIncorrect
                                        }
                                        _ => GrazeSourceWarningKind::FieldValueIncorrect,
                                    },
                                    known_block_source_span,
                                ),
                                None,
                            ),
                            GrazeMessageSetting::Warnings,
                        );
                    }
                    if *category == PROPERTIES_CATEGORY_ID
                        && let Sb3FieldValue::WithId { value, id: _ } = field_value
                    {
                        Sb3FieldValue::Normal(value)
                    } else {
                        field_value
                    }
                });
            }
            CallBlockParamKind::MenuInput {
                opcode,
                field_name,
                default,
                category,
            } => {
                let (input_repr, is_shadow) = match value
                    .resolve_for_input(known_block_source_span, context)
                {
                    grazelang_types::KnownBlockInput::PrimitiveInput(sb3_primitive_block) => {
                        let is_shadow = sb3_primitive_block.is_shadow();
                        match &sb3_primitive_block {
                            Sb3PrimitiveBlock::Number(sb3_primitive)
                            | Sb3PrimitiveBlock::PositiveNumber(sb3_primitive)
                            | Sb3PrimitiveBlock::PositiveInteger(sb3_primitive)
                            | Sb3PrimitiveBlock::Integer(sb3_primitive)
                            | Sb3PrimitiveBlock::Angle(sb3_primitive)
                            | Sb3PrimitiveBlock::Color(sb3_primitive)
                            | Sb3PrimitiveBlock::String(sb3_primitive) => {
                                let cow_str = sb3_primitive.as_cow_str();
                                let categories = context
                                    .field_entry_categories
                                    .get(&*cow_str)
                                    .unwrap_or_else(|| &*NO_CATEGORIES);
                                if !(categories.contains(category)
                                    || (*category == INTEGERS_CATEGORY_ID
                                        && sb3_primitive.is_valid_i128())
                                    || *category == ANY_CATEGORY_ID)
                                {
                                    emit_message_eager(
                                        context,
                                        GrazeSourceMessage::Warning(
                                            GrazeSourceWarning::Specific(
                                                GrazeSourceWarningKind::LiteralFieldValueIncorrect,
                                                known_block_source_span,
                                            ),
                                            None,
                                        ),
                                        GrazeMessageSetting::Warnings,
                                    );
                                }
                                (
                                    Sb3InputRepr::Reference(
                                        introduce_input_menu(
                                            opcode,
                                            field_name,
                                            Sb3FieldValue::Normal(cow_str.to_string().into()),
                                            context,
                                        )
                                        .to_string(),
                                    ),
                                    IsShadow::Yes,
                                )
                            }
                            Sb3PrimitiveBlock::Broadcast { .. } => {
                                if !BROADCAST_CATEGORIES.contains(category) {
                                    emit_message_eager(
                                        context,
                                        GrazeSourceMessage::Warning(
                                            GrazeSourceWarning::Specific(
                                                GrazeSourceWarningKind::FieldValueIncorrect,
                                                known_block_source_span,
                                            ),
                                            None,
                                        ),
                                        GrazeMessageSetting::Warnings,
                                    );
                                }
                                (Sb3InputRepr::PrimitiveBlock(sb3_primitive_block), is_shadow)
                            }
                            _ => (Sb3InputRepr::PrimitiveBlock(sb3_primitive_block), is_shadow),
                        }
                    }
                    grazelang_types::KnownBlockInput::BlockRef(id) => {
                        (Sb3InputRepr::Reference(id.to_string()), IsShadow::No)
                    }
                    grazelang_types::KnownBlockInput::SimpleBlock(opcode, params) => (
                        Sb3InputRepr::Reference(
                            introduce_input_simple_block(opcode, params.iter(), context)?
                                .to_string(),
                        ),
                        IsShadow::No,
                    ),
                    grazelang_types::KnownBlockInput::Menu(input_menu_value, categories) => {
                        if !categories.contains(category) {
                            emit_message_eager(
                                context,
                                GrazeSourceMessage::Warning(
                                    GrazeSourceWarning::Specific(
                                        GrazeSourceWarningKind::FieldValueIncorrect,
                                        known_block_source_span,
                                    ),
                                    None,
                                ),
                                GrazeMessageSetting::Warnings,
                            );
                        }
                        (
                            Sb3InputRepr::Reference(
                                introduce_input_menu(opcode, field_name, input_menu_value, context)
                                    .to_string(),
                            ),
                            IsShadow::Yes,
                        )
                    }
                    grazelang_types::KnownBlockInput::Empty => (
                        Sb3InputRepr::Reference(
                            introduce_input_menu(opcode, field_name, default.clone(), context)
                                .to_string(),
                        ),
                        IsShadow::Yes,
                    ),
                };
                inputs.insert(
                    param_name,
                    if is_shadow == IsShadow::Yes {
                        Sb3InputValue::Shadow(input_repr)
                    } else {
                        Sb3InputValue::ObscuredShadow {
                            value: input_repr,
                            shadow: Sb3InputRepr::Reference(
                                introduce_input_menu(opcode, field_name, default.clone(), context)
                                    .to_string(),
                            ),
                        }
                    },
                );
            }
            CallBlockParamKind::BlockStack => {
                return Err(GrazeSb3GeneratorError::BlockStackHasNoKnownBlock {
                    source_span: known_block_source_span,
                });
            }
        }
        Ok(())
    }

    pub fn add_params<'a, I>(
        context: &mut GrazeSb3GeneratorContext,
        params: I,
        inputs: &mut HashMap<String, Sb3InputValue>,
        fields: &mut HashMap<String, Sb3FieldValue>,
    ) -> Result<(), GrazeSb3GeneratorError>
    where
        I: Iterator<Item = &'a (CallBlockParam, KnownBlock)>,
    {
        for (param, value) in params {
            add_known_block_to_params(context, param, value, Default::default(), inputs, fields)?;
        }
        Ok(())
    }

    pub fn introduce_input_simple_block<'a, I>(
        opcode: &IString,
        params: I,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<IdString, GrazeSb3GeneratorError>
    where
        I: Iterator<Item = &'a (CallBlockParam, KnownBlock)>,
    {
        wrap_in_reporter(context, |context, parent, this_id| {
            let mut fields = HashMap::new();
            let mut inputs = HashMap::new();
            add_params(context, params, &mut inputs, &mut fields)?;
            add_block(
                context,
                &this_id,
                make_block(parent, opcode.to_string(), inputs, fields, false, None),
            );
            Ok(this_id)
        })
    }

    pub fn known_block_to_input_repr_no_menu(
        known_block: &KnownBlock,
        known_block_source_span: SourceSpan,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<Option<(Sb3InputRepr, IsShadow)>, GrazeSb3GeneratorError> {
        let known_block_input = known_block.resolve_for_input(known_block_source_span, context);
        match known_block_input {
            grazelang_types::KnownBlockInput::PrimitiveInput(sb3_primitive_block) => {
                let is_shadow = sb3_primitive_block.is_shadow();
                Ok(Some((
                    Sb3InputRepr::PrimitiveBlock(sb3_primitive_block),
                    is_shadow,
                )))
            }
            grazelang_types::KnownBlockInput::BlockRef(id) => Ok(Some((
                Sb3InputRepr::Reference(id.to_string()),
                IsShadow::No,
            ))),
            grazelang_types::KnownBlockInput::SimpleBlock(opcode, params) => Ok(Some((
                Sb3InputRepr::Reference(
                    introduce_input_simple_block(opcode, params.iter(), context)?.to_string(),
                ),
                IsShadow::No,
            ))),
            grazelang_types::KnownBlockInput::Menu(input_menu_value, _) => {
                Err(GrazeSb3GeneratorError::UnexpectedMenuInput {
                    menu_input_value: input_menu_value,
                    source_span: known_block_source_span,
                })
            }
            grazelang_types::KnownBlockInput::Empty => Ok(None),
        }
    }

    pub fn param_to_input_repr_no_menu(
        param: Param,
        param_source_span: SourceSpan,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<Option<(Sb3InputRepr, IsShadow)>, GrazeSb3GeneratorError> {
        with_known_block!(context, param, param_source_span, value => {
            known_block_to_input_repr_no_menu(value, param_source_span, context)
        })
    }

    pub fn add_param_to_params(
        context: &mut GrazeSb3GeneratorContext,
        param: &CallBlockParam,
        value: Param,
        known_block_source_span: SourceSpan,
        inputs: &mut HashMap<String, Sb3InputValue>,
        fields: &mut HashMap<String, Sb3FieldValue>,
    ) -> Result<(), GrazeSb3GeneratorError> {
        with_known_block!(context, value, known_block_source_span, value => {
            add_known_block_to_params(context, param, value, known_block_source_span, inputs, fields)?;
        });
        Ok(())
    }

    pub fn make_proc_call_mutation(
        mutation: (&IString, &[(IString, HasShadow)], &bool),
    ) -> Sb3BlockMutation {
        Sb3BlockMutation::ProceduresCall {
            procedure_code: mutation.0.to_string(),
            argument_ids: mutation.1.iter().map(|value| value.0.to_string()).collect(),
            warp: *mutation.2,
        }
    }

    pub fn add_block(context: &mut GrazeSb3GeneratorContext, id: &IdString, block: Sb3Block) {
        let Some(target) = context.current_sb3_target.as_mut() else {
            unreachable!() // The visitor should always guarantee there is a target when blocks are added
        };
        target.blocks.insert(id.to_string(), block);
    }

    pub fn create_control_block<I>(
        context: &mut GrazeSb3GeneratorContext,
        identifier: &Identifier,
        args: (I, usize),
        args_source_span: SourceSpan,
        substack: (Param, SourceSpan),
        parent: Option<String>,
        this_id: IString,
    ) -> Result<(), GrazeSb3GeneratorError>
    where
        I: Iterator<Item = (Param, SourceSpan)>,
    {
        let (args, arg_count) = args;
        let (substack, substack_source_span) = substack;
        let symbol_id = get_symbol_id(context, identifier)?;
        let symbol = &context.symbol_table[symbol_id];
        let known_block = get_known_block(symbol, identifier)?.clone();
        let CallableKnownBlockSignature(opcode, params, known_params, mutation) = known_block
            .resolve_for_call_block(context)
            .ok_or_else(|| GrazeSb3GeneratorError::IdentifierNotCallable {
                identifier: identifier.clone(),
            })?;
        if matches!(get_block_shape(opcode), BlockShape::Reporter) {
            emit_message_eager(
                context,
                GrazeSourceMessage::Warning(
                    GrazeSourceWarning::Specific(
                        GrazeSourceWarningKind::ReporterAsStackBlock,
                        *identifier.get_source_span(),
                    ),
                    None,
                ),
                GrazeMessageSetting::Warnings,
            );
        }
        let mut fields = HashMap::new();
        let mut inputs = HashMap::new();
        add_params(context, known_params.iter(), &mut inputs, &mut fields)?;
        if params.len() != arg_count + 1 {
            return Err(GrazeSb3GeneratorError::IncorrectParamCount {
                unexpected: arg_count,
                expected: params.len() - 1,
                source_span: args_source_span,
            });
        }
        let Some(CallBlockParam {
            kind: CallBlockParamKind::BlockStack,
            name: substack_input_name,
        }) = params.last()
        else {
            // If there is no last parameter (which is impossible here anyway due to the check above), the block is also not a c block
            return Err(GrazeSb3GeneratorError::BlockNotCBlock {
                identifier: identifier.clone(),
            });
        };
        let Param::BlockStack(substack) = substack else {
            return Err(GrazeSb3GeneratorError::PassedNormalParamAsBlockStack {
                param: Box::new(substack),
                source_span: substack_source_span,
            });
        };
        for (param, (value, source_span)) in std::iter::zip(params.iter(), args) {
            add_param_to_params(context, param, value, source_span, &mut inputs, &mut fields)?;
        }
        if let Some(substack) = substack {
            inputs.insert(
                substack_input_name.to_string(),
                Sb3InputValue::NoShadow(Sb3InputRepr::Reference(substack)),
            );
        }
        add_block(
            context,
            &this_id,
            make_block(
                parent,
                opcode.to_string(),
                inputs,
                fields,
                false,
                mutation.map(make_proc_call_mutation),
            ),
        );
        Ok(())
    }

    #[inline]
    pub fn wrap_in_scope<F, O>(
        context: &mut GrazeSb3GeneratorContext,
        action: F,
    ) -> Result<O, GrazeSb3GeneratorError>
    where
        F: FnOnce(&mut GrazeSb3GeneratorContext) -> Result<O, GrazeSb3GeneratorError>,
    {
        context.scope_stack.push(HashMap::new());
        let value = action(context)?;
        let namespace = &mut context.symbol_table[Default::default()].namespace;
        if let Some(scope) = context.scope_stack.pop() {
            for (key, value) in scope {
                if let Some(value) = value {
                    namespace.insert(key, value);
                } else {
                    namespace.remove(&key);
                }
            }
        }
        Ok(value)
    }

    pub fn use_symbol_as(
        context: &mut GrazeSb3GeneratorContext,
        symbol: SymbolId,
        name: IString,
        overwrite: bool,
    ) {
        if overwrite
            || context
                .symbol_table
                .get_child(Default::default(), &name)
                .is_none()
        {
            let previous_value =
                context
                    .symbol_table
                    .insert_alias(Default::default(), name.clone(), symbol);
            let Some(newest_frame) = context.scope_stack.last_mut() else {
                unreachable!() // Scope stack is initialized with one entry
                // The first stack frame should also never be popped
            };
            newest_frame.entry(name).or_insert(previous_value);
        }
    }

    pub fn get_data_from_dictionary<M>(
        context: &mut GrazeSb3GeneratorContext,
        dictionary: &cst::CommaSeparated<cst::DictionaryEntry>,
        mut map_key: M,
    ) -> Result<HashMap<IString, (SourceSpan, cst::DictionaryValue)>, GrazeSb3GeneratorError>
    where
        M: FnMut(IString) -> IString,
    {
        let mut data = HashMap::with_capacity(dictionary.len());
        for entry in dictionary {
            let (ident, _, value, _) = entry
                .0
                .to_valid()
                .expect("You must pass a valid AST to the visitor.");
            let key = map_key(ident.value.clone());
            if data
                .insert(key, (*ident.get_source_span(), value.clone()))
                .is_some()
            {
                emit_error!(
                    GrazeSb3GeneratorError::RepeatedDictionaryEntry {
                        key: ident.value.clone(),
                        source_span: *ident.get_source_span(),
                    },
                    context
                );
            }
        }
        Ok(data)
    }

    pub fn extract_f64_entry_from_dictionary_data(
        context: &mut GrazeSb3GeneratorContext,
        data: &mut HashMap<IString, (SourceSpan, cst::DictionaryValue)>,
        key: &str,
    ) -> Result<Option<f64>, GrazeSb3GeneratorError> {
        Ok(extract_data_from_dictionary_value!(
            context,
            data.remove(key),
            Some((_, value)) => value.to_literal(),
            literal => {
                let (value, is_nan) = JsPrimitive::from(Sb3PrimitiveOrBool::from(&literal)).to_number_and_is_nan();
                if is_nan {
                    emit_message_eager(
                        context,
                        GrazeSourceMessage::Warning(
                            GrazeSourceWarning::Specific(
                                GrazeSourceWarningKind::UnexpectedValueForNumber,
                                *literal.get_source_span(),
                            ),
                            None,
                        ),
                        GrazeMessageSetting::Warnings,
                    );
                }
                value
            }
        ))
    }

    pub fn extract_optional_f64_entry_from_dictionary_data(
        context: &mut GrazeSb3GeneratorContext,
        data: &mut HashMap<IString, (SourceSpan, cst::DictionaryValue)>,
        key: &str,
    ) -> Result<Option<Option<f64>>, GrazeSb3GeneratorError> {
        Ok(extract_data_from_dictionary_value!(
            context,
            data.remove(key),
            Some((_, value)) => value.to_literal(),
            literal => literal.get_non_empty().map(|literal| {
                let (value, is_nan) = JsPrimitive::from(Sb3PrimitiveOrBool::from(&literal)).to_number_and_is_nan();
                if is_nan {
                    emit_message_eager(
                        context,
                        GrazeSourceMessage::Warning(
                            GrazeSourceWarning::Specific(
                                GrazeSourceWarningKind::UnexpectedValueForNumber,
                                *literal.get_source_span(),
                            ),
                            None,
                        ),
                        GrazeMessageSetting::Warnings,
                    );
                }
                value
            })
        ))
    }

    pub fn extract_bool_entry_from_dictionary_data(
        context: &mut GrazeSb3GeneratorContext,
        data: &mut HashMap<IString, (SourceSpan, cst::DictionaryValue)>,
        key: &str,
    ) -> Result<Option<bool>, GrazeSb3GeneratorError> {
        Ok(extract_data_from_dictionary_value!(
        context,
        data.remove(key),
        Some((_, value)) => value.to_literal(),
        literal => {
            let (value, is_nab) = JsPrimitive::from(Sb3PrimitiveOrBool::from(&literal)).to_boolean_and_is_nab();
            if is_nab {
                emit_message_eager(
                    context,
                    GrazeSourceMessage::Warning(
                        GrazeSourceWarning::Specific(
                            GrazeSourceWarningKind::UnexpectedValueForBoolean,
                            *literal.get_source_span(),
                        ),
                        None,
                    ),
                    GrazeMessageSetting::Warnings,
                );
            }
            value
        }))
    }

    pub fn extract_optional_bool_entry_from_dictionary_data(
        context: &mut GrazeSb3GeneratorContext,
        data: &mut HashMap<IString, (SourceSpan, cst::DictionaryValue)>,
        key: &str,
    ) -> Result<Option<Option<bool>>, GrazeSb3GeneratorError> {
        Ok(extract_data_from_dictionary_value!(
            context,
            data.remove(key),
            Some((_, value)) => value.to_literal(),
            literal => literal.get_non_empty().map(|literal| {
                let (value, is_nab) = JsPrimitive::from(Sb3PrimitiveOrBool::from(&literal)).to_boolean_and_is_nab();
                if is_nab {
                    emit_message_eager(
                        context,
                        GrazeSourceMessage::Warning(
                            GrazeSourceWarning::Specific(
                                GrazeSourceWarningKind::UnexpectedValueForBoolean,
                                *literal.get_source_span(),
                            ),
                            None,
                        ),
                        GrazeMessageSetting::Warnings,
                    );
                }
                value
            })
        ))
    }

    pub fn check_lint_for_repeated_data_name(
        context: &mut GrazeSb3GeneratorContext,
        canonical_identifier: Option<&cst::CanonicalIdentifier>,
        identifier: &cst::SingleIdentifier,
        data_name_usage: DataNameUsage,
    ) {
        let (name, source_span) = canonical_identifier
            .map(|value| (&value.name, *value.get_source_span()))
            .unwrap_or_else(|| (&identifier.value, *identifier.get_source_span()));
        if let Some(value) = context.lint_context.data_names.get_mut(name) {
            if data_name_usage.current_target_idx != value.current_target_idx {
                value.variable = false;
                value.list = false;
            }
            let old_value = *value;
            if data_name_usage.variable {
                value.variable = true;
            }
            if data_name_usage.list {
                value.list = true;
            }
            if old_value.global != data_name_usage.global
                || (old_value.variable && data_name_usage.variable)
                || (old_value.list && data_name_usage.list)
            {
                emit_message_eager(
                    context,
                    GrazeSourceMessage::Warning(
                        GrazeSourceWarning::Specific(
                            GrazeSourceWarningKind::RepeatedCanonicalName,
                            source_span,
                        ),
                        None,
                    ),
                    GrazeMessageSetting::Warnings,
                );
            }
        } else {
            context
                .lint_context
                .data_names
                .insert(name.clone(), data_name_usage);
        }
    }

    pub fn visit_asset_declaration_for_sb3_generator(
        context: &mut GrazeSb3GeneratorContext,
        asset_declaration: &cst::AssetDeclaration,
        is_sound: bool,
    ) -> Result<(), GrazeSb3GeneratorError> {
        match asset_declaration {
            cst::AssetDeclaration::Multiple(_, comma_separated, _, _) => {
                for (single_asset_declaration, _) in comma_separated {
                    visit_single_asset_declaration_for_sb3_generator(
                        context,
                        single_asset_declaration,
                        is_sound,
                    )?;
                }
                Ok(())
            }
            cst::AssetDeclaration::Single(single_asset_declaration) => {
                visit_single_asset_declaration_for_sb3_generator(
                    context,
                    single_asset_declaration,
                    is_sound,
                )
            }
        }
    }

    pub fn visit_single_asset_declaration_for_sb3_generator(
        context: &mut GrazeSb3GeneratorContext,
        single_asset_declaration: &cst::SingleAssetDeclaration,
        is_sound: bool,
    ) -> Result<(), GrazeSb3GeneratorError> {
        let cst::SingleAssetDeclaration(canonical_identifier, identifier, _, _) =
            single_asset_declaration;
        let (name, source_span) = canonical_identifier
            .as_ref()
            .map(|value| (&value.name, *value.get_source_span()))
            .unwrap_or_else(|| (&identifier.value, *identifier.get_source_span()));
        let names = if is_sound {
            &mut context.lint_context.sound_names
        } else {
            &mut context.lint_context.costume_names
        };
        if names.contains(name) {
            emit_message_eager(
                context,
                GrazeSourceMessage::Warning(
                    GrazeSourceWarning::Specific(
                        GrazeSourceWarningKind::RepeatedCanonicalName,
                        source_span,
                    ),
                    None,
                ),
                GrazeMessageSetting::Warnings,
            );
        } else {
            names.insert(name.clone());
        }
        Ok(())
    }

    pub fn extend_path_safely(
        directory: &Path,
        rest: &str,
        source_span: SourceSpan,
    ) -> Result<PathBuf, GrazeSb3GeneratorError> {
        let new_path = directory
            .join(rest)
            .canonicalize()
            .map_err(|_| GrazeSb3GeneratorError::CouldNotFindAsset { source_span })?;
        if !new_path.starts_with(directory) {
            return Err(GrazeSb3GeneratorError::PathTriesToEscapeResourceDirectory {
                path: new_path,
                source_span,
            });
        }
        Ok(new_path)
    }
}

impl GrazeVisitor<GrazeSb3GeneratorContext, GrazeSb3GeneratorError> for GrazeSb3Generator {
    // Expressions:

    fn visit_expression_binary_operation(
        &self,
        value: BorrowedExpressionBinaryOperation,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        wrap_in_reporter(context, |context, parent, this_id| {
            default_visit_expression_binary_operation(self, value, context)?;
            let (op_b_param, op_a_param) = (pop_param!(context), pop_param!(context));
            let BinOpDescriptor {
                opcode,
                operand_a_input_name,
                operand_b_input_name,
                operand_a_default,
                operand_b_default,
                is_negated,
            } = value.1.get_descriptor();
            let mut inputs = HashMap::with_capacity(2);
            if let Some(input_value) = create_input_value(
                param_to_input_repr_no_menu(op_a_param, *value.0.get_source_span(), context)?,
                operand_a_default.as_ref(),
            ) {
                inputs.insert(operand_a_input_name, input_value);
            }
            if let Some(input_value) = create_input_value(
                param_to_input_repr_no_menu(op_b_param, *value.2.get_source_span(), context)?,
                operand_b_default.as_ref(),
            ) {
                inputs.insert(operand_b_input_name, input_value);
            }
            if is_negated {
                let inner_reporter_id = wrap_in_reporter(context, |context, parent, this_id| {
                    add_block(
                        context,
                        &this_id,
                        make_block(
                            parent,
                            opcode.to_string(),
                            inputs,
                            HashMap::new(),
                            false,
                            None,
                        ),
                    );
                    this_id
                });
                add_block(
                    context,
                    &this_id,
                    make_block(
                        parent,
                        "operator_not".to_string(),
                        HashMap::from([(
                            "OPERAND".to_string(),
                            Sb3InputValue::NoShadow(Sb3InputRepr::Reference(
                                inner_reporter_id.to_string(),
                            )),
                        )]),
                        HashMap::new(),
                        false,
                        None,
                    ),
                );
                context.push_param(Param::Owned(Box::new(this_id.into())));
                return Ok(());
            }

            add_block(
                context,
                &this_id,
                make_block(
                    parent,
                    opcode.to_string(),
                    inputs,
                    HashMap::new(),
                    false,
                    None,
                ),
            );
            context.push_param(Param::Owned(Box::new(this_id.into())));
            Ok(())
        })
    }

    fn visit_expression_call(
        &self,
        value: BorrowedExpressionCall,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        wrap_in_reporter(context, |context, parent, this_id| {
            default_visit_expression_call(self, value, context)?;
            let reversed_args = pop_n_params!(context, value.2.len());
            let symbol_id = get_symbol_id(context, value.0)?;
            let symbol = &context.symbol_table[symbol_id];
            let known_block = get_known_block(symbol, value.0)?.clone();
            let CallableKnownBlockSignature(opcode, params, known_params, mutation) = known_block
                .resolve_for_call_block(context)
                .ok_or_else(|| GrazeSb3GeneratorError::IdentifierNotCallable {
                    identifier: value.0.clone(),
                })?;
            if !matches!(get_block_shape(opcode), BlockShape::Reporter) {
                emit_message_eager(
                    context,
                    GrazeSourceMessage::Warning(
                        GrazeSourceWarning::Specific(
                            GrazeSourceWarningKind::StackBlockAsReporter,
                            *value.0.get_source_span(),
                        ),
                        None,
                    ),
                    GrazeMessageSetting::Warnings,
                );
            }
            let mut fields = HashMap::new();
            let mut inputs = HashMap::new();
            add_params(context, known_params.iter(), &mut inputs, &mut fields)?;
            if params.len() != reversed_args.len() {
                return Err(GrazeSb3GeneratorError::IncorrectParamCount {
                    unexpected: reversed_args.len(),
                    expected: params.len(),
                    source_span: value.0.span_to(value.3),
                });
            }
            for (param, (value, (expr, _))) in
                zip(params.iter(), reversed_args.into_iter().rev().zip(value.2))
            {
                add_param_to_params(
                    context,
                    param,
                    value,
                    *expr.get_source_span(),
                    &mut inputs,
                    &mut fields,
                )?;
            }
            add_block(
                context,
                &this_id,
                make_block(
                    parent,
                    opcode.to_string(),
                    inputs,
                    fields,
                    false,
                    mutation.map(make_proc_call_mutation),
                ),
            );
            context.push_param(Param::Owned(Box::new(this_id.into())));
            Ok(())
        })
    }

    fn visit_expression_formatted_string(
        &self,
        value: BorrowedExpressionFormattedString,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        enum FormattedStringTree {
            Expression(SourceSpan),
            String(String),
            EmptyString,
            Joined(
                Box<FormattedStringTree>,
                Box<FormattedStringTree>,
                Option<String>,
                IdString,
            ),
        }
        fn join_recursively(
            context: &mut GrazeSb3GeneratorContext,
            value: &[FormattedStringContent],
        ) -> FormattedStringTree {
            match value.len() {
                0 => FormattedStringTree::EmptyString,
                1 => match &value[0] {
                    FormattedStringContent::Expression(expr) => {
                        FormattedStringTree::Expression(*expr.get_source_span())
                    }
                    FormattedStringContent::String(arc_str, _) => {
                        FormattedStringTree::String(arc_str.to_string())
                    }
                },
                _ => {
                    let mid = value.len() / 2;
                    wrap_in_reporter(context, |context, parent, this_id| {
                        let parent = context
                            .formatted_string_context
                            .ids
                            .pop()
                            .flatten()
                            .or(parent);
                        context
                            .formatted_string_context
                            .ids
                            .push(Some(this_id.to_string()));
                        let left = Box::new(join_recursively(context, &value[..mid]));
                        context
                            .formatted_string_context
                            .ids
                            .push(Some(this_id.to_string()));
                        let right = Box::new(join_recursively(context, &value[mid..]));
                        FormattedStringTree::Joined(left, right, parent, this_id)
                    })
                }
            }
        }
        fn make_join(
            parent: Option<String>,
            left: Option<Sb3InputValue>,
            right: Option<Sb3InputValue>,
        ) -> Sb3Block {
            let mut inputs = HashMap::with_capacity(2);
            if let Some(left) = left {
                inputs.insert("STRING1".to_string(), left);
            }
            if let Some(right) = right {
                inputs.insert("STRING2".to_string(), right);
            }
            make_block(
                parent,
                "operator_join".to_string(),
                inputs,
                HashMap::new(),
                false,
                None,
            )
        }
        fn convert_into_block_tree(
            context: &mut GrazeSb3GeneratorContext,
            value: FormattedStringTree,
        ) -> Result<(Param, SourceSpan), GrazeSb3GeneratorError> {
            match value {
                FormattedStringTree::Expression(source_span) => {
                    Ok((pop_param!(context), source_span))
                }
                FormattedStringTree::String(string) => Ok((
                    Param::Owned(Box::new(KnownBlock::PrimitiveBlock {
                        value: string.into(),
                    })),
                    Default::default(),
                )),
                FormattedStringTree::EmptyString => Ok((
                    Param::Owned(Box::new(KnownBlock::PrimitiveBlock { value: "".into() })),
                    Default::default(),
                )),
                FormattedStringTree::Joined(left, right, parent, this_id) => {
                    // right comes first because a stack is LIFO
                    let (right, right_pr) = convert_into_block_tree(context, *right)?;
                    let (left, left_pr) = convert_into_block_tree(context, *left)?;
                    let left = param_to_input_repr_no_menu(left, left_pr, context)?;
                    let right = param_to_input_repr_no_menu(right, right_pr, context)?;
                    let left = create_input_value(
                        left,
                        (context.settings.use_shadows != UseShadows::NotEverywhere).then(|| {
                            Sb3PrimitiveBlock::String(
                                if context.settings.use_shadows
                                    == UseShadows::CorrectShadowsEverywhere
                                {
                                    "apple "
                                } else {
                                    ""
                                }
                                .into(),
                            )
                        }),
                    );
                    let right = create_input_value(
                        right,
                        (context.settings.use_shadows != UseShadows::NotEverywhere).then(|| {
                            Sb3PrimitiveBlock::String(
                                if context.settings.use_shadows
                                    == UseShadows::CorrectShadowsEverywhere
                                {
                                    "banana"
                                } else {
                                    ""
                                }
                                .into(),
                            )
                        }),
                    );
                    add_block(context, &this_id, make_join(parent, left, right));
                    Ok((
                        Param::Owned(Box::new(KnownBlock::BlockRef { id: this_id })),
                        Default::default(),
                    ))
                }
            }
        }
        let section_count = value.0.len();
        let prev_formatted_string_context = std::mem::replace(
            &mut context.formatted_string_context,
            FormattedStringContext {
                ids: if section_count == 1 {
                    vec![context.current_parent.clone()]
                } else {
                    Vec::with_capacity(section_count)
                },
                current_idx: 0,
            },
        );
        let formatted_string = join_recursively(context, value.0);
        let formatted_string = match formatted_string {
            FormattedStringTree::Expression(_) => {
                default_visit_expression_formatted_string(self, value, context)?;
                return Ok(());
            }
            FormattedStringTree::String(string) => {
                default_visit_expression_formatted_string(self, value, context)?;
                context.push_param(Param::Owned(Box::new(KnownBlock::PrimitiveBlock {
                    value: string.into(),
                })));
                return Ok(());
            }
            FormattedStringTree::EmptyString => {
                default_visit_expression_formatted_string(self, value, context)?;
                context.push_param(Param::Owned(Box::new(KnownBlock::PrimitiveBlock {
                    value: "".into(),
                })));
                return Ok(());
            }
            FormattedStringTree::Joined(left, right, parent, this_id) => {
                FormattedStringTree::Joined(left, right, parent, this_id)
            }
        };
        default_visit_expression_formatted_string(self, value, context)?;
        context.formatted_string_context = prev_formatted_string_context;
        let (param, _) = convert_into_block_tree(context, formatted_string)?;
        context.push_param(param);
        Ok(())
    }

    fn visit_formatted_string_content(
        &self,
        value: &FormattedStringContent,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        context.current_parent = context.formatted_string_context.ids
            [context.formatted_string_context.current_idx]
            .clone();
        context.formatted_string_context.current_idx += 1;
        default_visit_formatted_string_content(self, value, context)
    }

    fn visit_expression_get_item(
        &self,
        value: BorrowedExpressionGetItem,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        wrap_in_reporter(context, |context, parent, this_id| {
            default_visit_expression_get_item(self, value, context)?;
            let index = pop_param!(context);
            let inputs = HashMap::from([(
                "INDEX".to_string(),
                create_input_value_with_default(
                    param_to_input_repr_no_menu(index, *value.2.get_source_span(), context)?,
                    Sb3PrimitiveBlock::Integer(Sb3Primitive::Int128(1)),
                ),
            )]);
            let symbol_id = get_symbol_id(context, value.0)?;
            let symbol = &context.symbol_table[symbol_id];
            let known_block = get_known_block(symbol, value.0)?.clone();
            let (canonical_name, id) = match known_block.as_ref() {
                KnownBlock::List { canonical_name, id } => (canonical_name, id),
                _ => {
                    return Err(GrazeSb3GeneratorError::ListAccessForNonList {
                        identifier: value.0.clone(),
                    });
                }
            };
            let list_field_value = Sb3FieldValue::WithId {
                value: canonical_name.as_str().into(),
                id: id.to_string(),
            };
            add_block(
                context,
                &this_id,
                make_block(
                    parent,
                    "data_itemoflist".to_string(),
                    inputs,
                    HashMap::from([("LIST".to_string(), list_field_value)]),
                    false,
                    None,
                ),
            );
            context.push_param(Param::Owned(Box::new(this_id.into())));
            Ok(())
        })
    }

    fn visit_expression_get_letter(
        &self,
        value: BorrowedExpressionGetLetter,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        wrap_in_reporter(context, |context, parent, this_id| {
            default_visit_expression_get_letter(self, value, context)?;
            let index = pop_param!(context);
            let index_input_value = create_input_value_with_default(
                param_to_input_repr_no_menu(index, *value.2.get_source_span(), context)?,
                Sb3PrimitiveBlock::PositiveInteger(Sb3Primitive::Int128(1)),
            );
            let string = pop_param!(context);
            let string_input_value = create_input_value_with_default::<Sb3PrimitiveBlock>(
                param_to_input_repr_no_menu(string, *value.0.get_source_span(), context)?,
                "apple".into(),
            );
            let mut inputs = HashMap::with_capacity(2);
            inputs.insert("STRING".to_string(), string_input_value);
            inputs.insert("LETTER".to_string(), index_input_value);
            add_block(
                context,
                &this_id,
                make_block(
                    parent,
                    "operator_letter_of".to_string(),
                    inputs,
                    HashMap::new(),
                    false,
                    None,
                ),
            );
            context.push_param(Param::Owned(Box::new(this_id.into())));
            Ok(())
        })
    }

    fn visit_expression_unary_operation(
        &self,
        value: BorrowedExpressionUnaryOperation,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        wrap_in_reporter(context, |context, parent, this_id| {
            default_visit_expression_unary_operation(self, value, context)?;
            let operand = pop_param!(context);
            let UnOpDescriptor {
                opcode,
                operand_input_name,
                extra_inputs,
                field_values,
                default,
            } = value.0.get_descriptor();
            let operand_input_value = create_input_value(
                param_to_input_repr_no_menu(operand, *value.1.get_source_span(), context)?,
                default,
            );
            let mut inputs = HashMap::with_capacity(extra_inputs.len() + 1);
            if let Some(operand_input_value) = operand_input_value {
                inputs.insert(operand_input_name, operand_input_value);
            }
            for (key, value) in extra_inputs {
                inputs.insert(
                    key,
                    Sb3InputValue::Shadow(Sb3InputRepr::PrimitiveBlock(value)),
                );
            }
            add_block(
                context,
                &this_id,
                make_block(
                    parent,
                    opcode.to_string(),
                    inputs,
                    field_values,
                    false,
                    None,
                ),
            );
            context.push_param(Param::Owned(Box::new(this_id.into())));
            Ok(())
        })
    }

    fn visit_expression_identifier(
        &self,
        value: &cst::Identifier,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        default_visit_expression_identifier(self, value, context)?;
        context.push_param(Param::LazyIdentifier(value.clone()));
        Ok(())
    }

    fn visit_expression_literal(
        &self,
        value: &cst::Literal,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        default_visit_expression_literal(self, value, context)?;
        context.push_param(match value {
            Literal::EmptyExpression(..) => Param::Owned(Box::new(KnownBlock::Empty)),
            _ => Param::Owned(Box::new(KnownBlock::PrimitiveBlock {
                value: value.into(),
            })),
        });
        Ok(())
    }

    // Statements:

    fn visit_statement_assignment(
        &self,
        value: BorrowedStatementAssignment,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        wrap_in_statement(context, |context, parent, this_id| {
            default_visit_statement_assignment(self, value, context)?;
            let symbol_id = get_symbol_id(context, value.0)?;
            let symbol = &context.symbol_table[symbol_id];
            let known_block = get_known_block(symbol, value.0)?.clone();
            let SimpleCallableKnownBlockSignature(opcode, param, known_params) = known_block
                .resolve_for_assignment(*value.0.get_source_span(), context)
                .ok_or_else(|| GrazeSb3GeneratorError::IdentifierNotAssignable {
                    identifier: value.0.clone(),
                })?;
            let assignment_value = pop_param!(context);
            let mut fields = HashMap::new();
            let mut inputs = HashMap::new();
            add_params(context, known_params.iter(), &mut inputs, &mut fields)?;
            add_param_to_params(
                context,
                param,
                assignment_value,
                *value.2.get_source_span(),
                &mut inputs,
                &mut fields,
            )?;
            add_block(
                context,
                &this_id,
                make_block(parent, opcode.to_string(), inputs, fields, false, None),
            );
            Ok(())
        })
    }

    fn visit_statement_special_assignment(
        &self,
        value: BorrowedStatementSpecialAssignment,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        wrap_in_statement(context, |context, parent, this_id| {
            let symbol_id = get_symbol_id(context, value.0)?;
            let symbol = &context.symbol_table[symbol_id];
            let known_block = get_known_block(symbol, value.0)?.clone();
            let SimpleCallableKnownBlockSignature(opcode, param, known_params) = if matches!(
                value.1,
                SpecialAssignmentOperator::PlusAssign(_)
                    | SpecialAssignmentOperator::MinusAssign(_)
            ) {
                match known_block.resolve_for_change_by(*value.0.get_source_span(), context) {
                    ResolvedForChangeBy::ChangeBy(SimpleCallableKnownBlockSignature(
                        opcode,
                        param,
                        known_params,
                    )) => {
                        let change_by_value = match value.1 {
                            SpecialAssignmentOperator::PlusAssign(_) => {
                                self.visit_expression(value.2, context)?;
                                pop_param!(context)
                            }
                            SpecialAssignmentOperator::MinusAssign(_) => {
                                wrap_in_reporter::<_, Result<_, GrazeSb3GeneratorError>>(
                                    context,
                                    |context, parent, this_id| {
                                        self.visit_expression(value.2, context)?;
                                        let op_b_param = pop_param!(context);
                                        let BinOpDescriptor {
                                            opcode,
                                            operand_a_input_name,
                                            operand_b_input_name,
                                            operand_a_default,
                                            operand_b_default,
                                            is_negated: _, // is_negated branch is skipped because there are no negated assignment operators
                                        } = value.1.get_descriptor();
                                        let mut inputs = HashMap::with_capacity(2);
                                        if let Some(input_value) = create_input_value(
                                            Some((
                                                Sb3InputRepr::PrimitiveBlock("".into()),
                                                IsShadow::Yes,
                                            )),
                                            operand_a_default.as_ref(),
                                        ) {
                                            inputs.insert(operand_a_input_name, input_value);
                                        }
                                        if let Some(input_value) = create_input_value(
                                            param_to_input_repr_no_menu(
                                                op_b_param,
                                                *value.2.get_source_span(),
                                                context,
                                            )?,
                                            operand_b_default.as_ref(),
                                        ) {
                                            inputs.insert(operand_b_input_name, input_value);
                                        }
                                        add_block(
                                            context,
                                            &this_id,
                                            make_block(
                                                parent,
                                                opcode.to_string(),
                                                inputs,
                                                HashMap::new(),
                                                false,
                                                None,
                                            ),
                                        );
                                        Ok(Param::Owned(Box::new(this_id.into())))
                                    },
                                )?
                            }
                            _ => unreachable!(), // value.1 is already checked by if condition
                        };
                        let mut fields = HashMap::new();
                        let mut inputs = HashMap::new();
                        add_params(context, known_params.iter(), &mut inputs, &mut fields)?;
                        add_param_to_params(
                            context,
                            param,
                            change_by_value,
                            *value.2.get_source_span(),
                            &mut inputs,
                            &mut fields,
                        )?;
                        add_block(
                            context,
                            &this_id,
                            make_block(parent, opcode.to_string(), inputs, fields, false, None),
                        );
                        return Ok(());
                    }
                    ResolvedForChangeBy::Assign(value) => value,
                    ResolvedForChangeBy::None => {
                        return Err(GrazeSb3GeneratorError::IdentifierNotAssignable {
                            identifier: value.0.clone(),
                        });
                    }
                }
            } else {
                known_block
                    .resolve_for_assignment(*value.0.get_source_span(), context)
                    .ok_or_else(|| GrazeSb3GeneratorError::IdentifierNotAssignable {
                        identifier: value.0.clone(),
                    })?
            };
            let assignment_value: KnownBlock =
                wrap_in_reporter::<_, Result<_, GrazeSb3GeneratorError>>(
                    context,
                    |context, parent, this_id| {
                        self.visit_expression_identifier(value.0, context)?;
                        self.visit_expression(value.2, context)?;
                        let (op_b_param, op_a_param) = (pop_param!(context), pop_param!(context));
                        let BinOpDescriptor {
                            opcode,
                            operand_a_input_name,
                            operand_b_input_name,
                            operand_a_default,
                            operand_b_default,
                            is_negated: _, // is_negated branch is skipped because there are no negated assignment operators
                        } = value.1.get_descriptor();
                        let mut inputs = HashMap::with_capacity(2);
                        if let Some(input_value) = create_input_value(
                            param_to_input_repr_no_menu(
                                op_a_param,
                                *value.0.get_source_span(),
                                context,
                            )?,
                            operand_a_default.as_ref(),
                        ) {
                            inputs.insert(operand_a_input_name, input_value);
                        }
                        if let Some(input_value) = create_input_value(
                            param_to_input_repr_no_menu(
                                op_b_param,
                                *value.2.get_source_span(),
                                context,
                            )?,
                            operand_b_default.as_ref(),
                        ) {
                            inputs.insert(operand_b_input_name, input_value);
                        }
                        add_block(
                            context,
                            &this_id,
                            make_block(
                                parent,
                                opcode.to_string(),
                                inputs,
                                HashMap::new(),
                                false,
                                None,
                            ),
                        );
                        Ok(this_id.into())
                    },
                )?;
            let mut fields = HashMap::new();
            let mut inputs = HashMap::new();
            add_params(context, known_params.iter(), &mut inputs, &mut fields)?;
            add_known_block_to_params(
                context,
                param,
                &assignment_value,
                *value.2.get_source_span(),
                &mut inputs,
                &mut fields,
            )?;
            add_block(
                context,
                &this_id,
                make_block(parent, opcode.to_string(), inputs, fields, false, None),
            );
            Ok(())
        })
    }

    fn visit_statement_multi_input_control(
        &self,
        value: BorrowedStatementMultiInputControl,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        wrap_in_statement(context, |context, parent, this_id| {
            wrap_in_scope(context, |context| {
                default_visit_statement_multi_input_control(self, value, context)
            })?;
            let substack = pop_param_stack!(context);
            let reversed_args = pop_n_params!(context, value.2.len());
            let arg_count = reversed_args.len();
            create_control_block(
                context,
                value.0,
                (
                    reversed_args
                        .into_iter()
                        .rev()
                        .zip(value.2.iter().map(|(expr, _)| *expr.get_source_span())),
                    arg_count,
                ),
                value.0.span_to(value.3),
                (substack, *value.4.get_source_span()),
                parent,
                this_id,
            )
        })
    }

    fn visit_statement_single_input_control(
        &self,
        value: BorrowedStatementSingleInputControl,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        wrap_in_statement(context, |context, parent, this_id| {
            wrap_in_scope(context, |context| {
                default_visit_statement_single_input_control(self, value, context)
            })?;
            let substack = pop_param_stack!(context);
            let arg = pop_param!(context);
            create_control_block(
                context,
                value.0,
                (iter::once((arg, *value.1.get_source_span())), 1),
                value.0.span_to(value.1),
                (substack, *value.2.get_source_span()),
                parent,
                this_id,
            )
        })
    }

    fn visit_statement_call(
        &self,
        value: BorrowedStatementCall,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        wrap_in_statement(context, |context, parent, this_id| {
            default_visit_statement_call(self, value, context)?;
            let reversed_args = pop_n_params!(context, value.2.len());
            let symbol_id = get_symbol_id(context, value.0)?;
            let symbol = &context.symbol_table[symbol_id];
            let known_block = get_known_block(symbol, value.0)?.clone();
            let CallableKnownBlockSignature(opcode, params, known_params, mutation) = known_block
                .resolve_for_call_block(context)
                .ok_or_else(|| GrazeSb3GeneratorError::IdentifierNotCallable {
                    identifier: value.0.clone(),
                })?;
            if matches!(get_block_shape(opcode), BlockShape::Reporter) {
                emit_message_eager(
                    context,
                    GrazeSourceMessage::Warning(
                        GrazeSourceWarning::Specific(
                            GrazeSourceWarningKind::ReporterAsStackBlock,
                            *value.0.get_source_span(),
                        ),
                        None,
                    ),
                    GrazeMessageSetting::Warnings,
                );
            }
            let mut fields = HashMap::new();
            let mut inputs = HashMap::new();
            add_params(context, known_params.iter(), &mut inputs, &mut fields)?;
            if params.len() != reversed_args.len() {
                return Err(GrazeSb3GeneratorError::IncorrectParamCount {
                    unexpected: reversed_args.len(),
                    expected: params.len(),
                    source_span: value.0.span_to(value.3),
                });
            }
            for (param, (value, source_span)) in zip(
                params.iter(),
                reversed_args
                    .into_iter()
                    .rev()
                    .zip(value.2.iter().map(|(expr, _)| *expr.get_source_span())),
            ) {
                add_param_to_params(context, param, value, source_span, &mut inputs, &mut fields)?;
            }
            add_block(
                context,
                &this_id,
                make_block(
                    parent,
                    opcode.to_string(),
                    inputs,
                    fields,
                    false,
                    mutation.map(make_proc_call_mutation),
                ),
            );
            Ok(())
        })
    }

    fn visit_statement_forever(
        &self,
        value: BorrowedStatementForever,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        wrap_in_statement(context, |context, parent, this_id| {
            wrap_in_scope(context, |context| {
                default_visit_statement_forever(self, value, context)
            })?;
            let substack = pop_param_stack!(context);
            create_control_block(
                context,
                value.0,
                (iter::empty(), 0),
                *value.0.get_source_span(),
                (substack, *value.1.get_source_span()),
                parent,
                this_id,
            )
        })
    }

    fn visit_statement_set_item(
        &self,
        value: BorrowedStatementSetItem,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        wrap_in_statement(context, |context, parent, this_id| {
            default_visit_statement_set_item(self, value, context)?;
            let item_value = pop_param!(context);
            let item_value_input_value = create_input_value_with_default::<Sb3PrimitiveBlock>(
                param_to_input_repr_no_menu(item_value, *value.5.get_source_span(), context)?,
                "thing".into(),
            );
            let index = pop_param!(context);
            let index_input_value = create_input_value_with_default(
                param_to_input_repr_no_menu(index, *value.2.get_source_span(), context)?,
                Sb3PrimitiveBlock::Integer(Sb3Primitive::Int128(1)),
            );
            let symbol_id = get_symbol_id(context, value.0)?;
            let symbol = &context.symbol_table[symbol_id];
            let known_block = get_known_block(symbol, value.0)?.clone();
            let (canonical_name, id) = match known_block.as_ref() {
                KnownBlock::List { canonical_name, id } => (canonical_name, id),
                _ => {
                    return Err(GrazeSb3GeneratorError::ListAccessForNonList {
                        identifier: value.0.clone(),
                    });
                }
            };
            let list_field_value = Sb3FieldValue::WithId {
                value: canonical_name.as_str().into(),
                id: id.to_string(),
            };
            let mut inputs = HashMap::with_capacity(2);
            inputs.insert("INDEX".to_string(), index_input_value);
            inputs.insert("ITEM".to_string(), item_value_input_value);
            add_block(
                context,
                &this_id,
                make_block(
                    parent,
                    "data_replaceitemoflist".to_string(),
                    inputs,
                    HashMap::from([("LIST".to_string(), list_field_value)]),
                    false,
                    None,
                ),
            );
            Ok(())
        })
    }

    fn visit_statement_special_set_item(
        &self,
        value: BorrowedStatementSpecialSetItem,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        wrap_in_statement(context, |context, parent, this_id| {
            self.visit_expression(value.2, context)?;
            let item_value = wrap_in_reporter::<_, Result<_, GrazeSb3GeneratorError>>(
                context,
                |context, parent, this_id| {
                    self.visit_expression_get_item(
                        (
                            value.0,
                            value.1,
                            value.2,
                            value.3,
                            &value.0.span_to(value.3),
                        ),
                        context,
                    )?;
                    self.visit_expression(value.5, context)?;
                    let (op_b_param, op_a_param) = (pop_param!(context), pop_param!(context));
                    let BinOpDescriptor {
                        opcode,
                        operand_a_input_name,
                        operand_b_input_name,
                        operand_a_default,
                        operand_b_default,
                        is_negated: _, // is_negated branch is skipped because there are no negated assignment operators
                    } = value.4.get_descriptor();
                    let mut inputs = HashMap::with_capacity(2);
                    if let Some(input_value) = create_input_value(
                        param_to_input_repr_no_menu(
                            op_a_param,
                            *value.0.get_source_span(),
                            context,
                        )?,
                        operand_a_default.as_ref(),
                    ) {
                        inputs.insert(operand_a_input_name, input_value);
                    }
                    if let Some(input_value) = create_input_value(
                        param_to_input_repr_no_menu(
                            op_b_param,
                            *value.2.get_source_span(),
                            context,
                        )?,
                        operand_b_default.as_ref(),
                    ) {
                        inputs.insert(operand_b_input_name, input_value);
                    }
                    add_block(
                        context,
                        &this_id,
                        make_block(
                            parent,
                            opcode.to_string(),
                            inputs,
                            HashMap::new(),
                            false,
                            None,
                        ),
                    );
                    Ok(this_id.into())
                },
            )?;
            let item_value_input_value = create_input_value_with_default::<Sb3PrimitiveBlock>(
                known_block_to_input_repr_no_menu(
                    &item_value,
                    *value.2.get_source_span(),
                    context,
                )?,
                "thing".into(),
            );
            let index = pop_param!(context);
            let index_input_value = create_input_value_with_default(
                param_to_input_repr_no_menu(index, *value.2.get_source_span(), context)?,
                Sb3PrimitiveBlock::Integer(Sb3Primitive::Int128(1)),
            );
            let symbol_id = get_symbol_id(context, value.0)?;
            let symbol = &context.symbol_table[symbol_id];
            let known_block = get_known_block(symbol, value.0)?.clone();
            let (canonical_name, id) = match known_block.as_ref() {
                KnownBlock::List { canonical_name, id } => (canonical_name, id),
                _ => {
                    return Err(GrazeSb3GeneratorError::ListAccessForNonList {
                        identifier: value.0.clone(),
                    });
                }
            };
            let list_field_value = Sb3FieldValue::WithId {
                value: canonical_name.as_str().into(),
                id: id.to_string(),
            };
            let mut inputs = HashMap::with_capacity(2);
            inputs.insert("INDEX".to_string(), index_input_value);
            inputs.insert("ITEM".to_string(), item_value_input_value);
            add_block(
                context,
                &this_id,
                make_block(
                    parent,
                    "data_replaceitemoflist".to_string(),
                    inputs,
                    HashMap::from([("LIST".to_string(), list_field_value)]),
                    false,
                    None,
                ),
            );
            Ok(())
        })
    }

    fn visit_statement_list_assignment(
        &self,
        value: BorrowedStatementListAssignment,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        let symbol_id = get_symbol_id(context, value.0)?;
        let symbol = &context.symbol_table[symbol_id];
        let known_block = get_known_block(symbol, value.0)?.clone();
        let (canonical_name, id) = match known_block.as_ref() {
            KnownBlock::List { canonical_name, id } => (canonical_name, id),
            _ => {
                return Err(GrazeSb3GeneratorError::ListAccessForNonList {
                    identifier: value.0.clone(),
                });
            }
        };
        let list_field_value = Sb3FieldValue::WithId {
            value: canonical_name.as_str().into(),
            id: id.to_string(),
        };
        wrap_in_statement(context, |context, parent, this_id| {
            add_block(
                context,
                &this_id,
                make_block(
                    parent,
                    "data_deletealloflist".to_string(),
                    HashMap::new(),
                    HashMap::from([("LIST".to_string(), list_field_value.clone())]),
                    false,
                    None,
                ),
            );
        });
        if value.3.len() >= LONG_LIST_ASSIGNMENT_MININUM_LENGTH {
            emit_message_eager(
                context,
                GrazeSourceMessage::Warning(
                    GrazeSourceWarning::Specific(
                        GrazeSourceWarningKind::LongListAssignment,
                        *value.3.get_source_span(),
                    ),
                    None,
                ),
                GrazeMessageSetting::Warnings,
            );
        }
        for (item, _) in value.3 {
            match item {
                ListEntry::Expression(expression) => {
                    wrap_in_statement(context, |context, parent, this_id| {
                        self.visit_expression(expression, context)?;
                        let param = pop_param!(context);
                        let value = param_to_input_repr_no_menu(
                            param,
                            *expression.get_source_span(),
                            context,
                        )?;
                        let value = create_input_value(
                            value,
                            (context.settings.use_shadows != UseShadows::NotEverywhere).then(
                                || {
                                    Sb3PrimitiveBlock::String(
                                        if context.settings.use_shadows
                                            == UseShadows::CorrectShadowsEverywhere
                                        {
                                            "thing"
                                        } else {
                                            ""
                                        }
                                        .into(),
                                    )
                                },
                            ),
                        );
                        let inputs = if let Some(value) = value {
                            HashMap::from([("ITEM".to_string(), value)])
                        } else {
                            HashMap::new()
                        };
                        add_block(
                            context,
                            &this_id,
                            make_block(
                                parent,
                                "data_addtolist".to_string(),
                                inputs,
                                HashMap::from([("LIST".to_string(), list_field_value.clone())]),
                                false,
                                None,
                            ),
                        );
                        Ok(())
                    })?;
                }
                ListEntry::Unwrap(_, literal, _) => {
                    for c in literal.get_string_value().chars() {
                        wrap_in_statement(context, |context, parent, this_id| {
                            add_block(
                                context,
                                &this_id,
                                make_block(
                                    parent,
                                    "data_addtolist".to_string(),
                                    HashMap::from([(
                                        "ITEM".to_string(),
                                        Sb3InputValue::Shadow(Sb3InputRepr::PrimitiveBlock(
                                            Sb3PrimitiveBlock::String(c.to_string().into()),
                                        )),
                                    )]),
                                    HashMap::from([("LIST".to_string(), list_field_value.clone())]),
                                    false,
                                    None,
                                ),
                            );
                        });
                    }
                }
            }
        }
        Ok(())
    }

    fn visit_statement_data_declaration(
        &self,
        value: BorrowedStatementDataDeclaration,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        #[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
        pub enum Scope {
            Global,
            Local,
        }
        #[derive(Debug, Clone, PartialEq)]
        enum SingleAssignment<'a> {
            Var(
                Scope,
                IString,
                &'a SingleIdentifier,
                Result<&'a Expression, Sb3Primitive>,
            ),
            List(
                Scope,
                IString,
                &'a SingleIdentifier,
                (Vec<Result<&'a Expression, Sb3Primitive>>, SourceSpan),
            ),
        }
        let is_stage = context
            .current_sb3_target
            .as_ref()
            .is_some_and(|value| value.is_stage);
        let assignments: Vec<SingleAssignment> = match value.1 {
            cst::DataDeclaration::Mixed(parent_scope, _, items, _, _)
            | cst::DataDeclaration::Vars(parent_scope, _, _, items, _, _)
            | cst::DataDeclaration::Lists(parent_scope, _, _, items, _, _) => items
                .iter()
                .map(|(value, _)| {
                    Ok(match value {
                        cst::SingleDataDeclaration::Variable(
                            my_scope,
                            _,
                            canonical_identifier,
                            identifier,
                            _,
                            expression,
                            _,
                        ) => {
                            let var = identifier.value.clone();
                            let (scope, data_name_usage) = if matches!(
                                (parent_scope, my_scope),
                                (
                                    DataDeclarationScope::Cloud(_)
                                        | DataDeclarationScope::Global(_),
                                    DataDeclarationScope::Unset
                                ) | (
                                    _,
                                    DataDeclarationScope::Cloud(_)
                                        | DataDeclarationScope::Global(_)
                                )
                            ) {
                                (
                                    Scope::Global,
                                    DataNameUsage {
                                        global: true,
                                        variable: true,
                                        list: false,
                                        current_target_idx: context.sb3.targets.len(),
                                    },
                                )
                            } else {
                                (
                                    Scope::Local,
                                    if is_stage {
                                        DataNameUsage {
                                            global: true,
                                            variable: true,
                                            list: false,
                                            current_target_idx: context.sb3.targets.len(),
                                        }
                                    } else {
                                        DataNameUsage {
                                            global: false,
                                            variable: true,
                                            list: false,
                                            current_target_idx: context.sb3.targets.len(),
                                        }
                                    },
                                )
                            };
                            check_lint_for_repeated_data_name(
                                context,
                                canonical_identifier.as_ref(),
                                identifier,
                                data_name_usage,
                            );
                            SingleAssignment::Var(scope, var, identifier, Ok(expression))
                        }
                        cst::SingleDataDeclaration::EmptyVariable(
                            my_scope,
                            _,
                            canonical_identifier,
                            identifier,
                            _,
                        ) => {
                            let var = identifier.value.clone();
                            let (scope, data_name_usage) = if matches!(
                                (parent_scope, my_scope),
                                (
                                    DataDeclarationScope::Cloud(_)
                                        | DataDeclarationScope::Global(_),
                                    DataDeclarationScope::Unset
                                ) | (
                                    _,
                                    DataDeclarationScope::Cloud(_)
                                        | DataDeclarationScope::Global(_)
                                )
                            ) {
                                (
                                    Scope::Global,
                                    DataNameUsage {
                                        global: true,
                                        variable: true,
                                        list: false,
                                        current_target_idx: context.sb3.targets.len(),
                                    },
                                )
                            } else {
                                (
                                    Scope::Local,
                                    if is_stage {
                                        DataNameUsage {
                                            global: true,
                                            variable: true,
                                            list: false,
                                            current_target_idx: context.sb3.targets.len(),
                                        }
                                    } else {
                                        DataNameUsage {
                                            global: false,
                                            variable: true,
                                            list: false,
                                            current_target_idx: context.sb3.targets.len(),
                                        }
                                    },
                                )
                            };
                            check_lint_for_repeated_data_name(
                                context,
                                canonical_identifier.as_ref(),
                                identifier,
                                data_name_usage,
                            );
                            SingleAssignment::Var(scope, var, identifier, Err("".into()))
                        }
                        cst::SingleDataDeclaration::List(
                            my_scope,
                            _,
                            canonical_identifier,
                            identifier,
                            _,
                            _,
                            items,
                            _,
                            _,
                        ) => {
                            let list = identifier.value.clone();
                            let (scope, data_name_usage) = if matches!(
                                (parent_scope, my_scope),
                                (
                                    DataDeclarationScope::Cloud(_)
                                        | DataDeclarationScope::Global(_),
                                    DataDeclarationScope::Unset
                                ) | (
                                    _,
                                    DataDeclarationScope::Cloud(_)
                                        | DataDeclarationScope::Global(_)
                                )
                            ) {
                                (
                                    Scope::Global,
                                    DataNameUsage {
                                        global: true,
                                        variable: false,
                                        list: true,
                                        current_target_idx: context.sb3.targets.len(),
                                    },
                                )
                            } else {
                                (
                                    Scope::Local,
                                    if is_stage {
                                        DataNameUsage {
                                            global: true,
                                            variable: false,
                                            list: true,
                                            current_target_idx: context.sb3.targets.len(),
                                        }
                                    } else {
                                        DataNameUsage {
                                            global: false,
                                            variable: false,
                                            list: true,
                                            current_target_idx: context.sb3.targets.len(),
                                        }
                                    },
                                )
                            };
                            check_lint_for_repeated_data_name(
                                context,
                                canonical_identifier.as_ref(),
                                identifier,
                                data_name_usage,
                            );
                            SingleAssignment::List(scope, list, identifier, {
                                let mut values = Vec::with_capacity(items.len());
                                for (value, _) in items {
                                    match value {
                                        ListEntry::Expression(expression) => {
                                            values.push(Ok(expression));
                                        }
                                        ListEntry::Unwrap(_, literal, _) => {
                                            for c in literal.get_string_value().chars() {
                                                values.push(Err(c.to_string().into()));
                                            }
                                        }
                                    }
                                }
                                (values, *items.get_source_span())
                            })
                        }
                        cst::SingleDataDeclaration::FileList(
                            my_scope,
                            _,
                            canonical_identifier,
                            identifier,
                            _,
                            file_keyword,
                            expression,
                            source_span,
                        ) => {
                            let list = identifier.value.clone();
                            let (scope, data_name_usage) = if matches!(
                                (parent_scope, my_scope),
                                (
                                    DataDeclarationScope::Cloud(_)
                                        | DataDeclarationScope::Global(_),
                                    DataDeclarationScope::Unset
                                ) | (
                                    _,
                                    DataDeclarationScope::Cloud(_)
                                        | DataDeclarationScope::Global(_)
                                )
                            ) {
                                (
                                    Scope::Global,
                                    DataNameUsage {
                                        global: true,
                                        variable: false,
                                        list: true,
                                        current_target_idx: context.sb3.targets.len(),
                                    },
                                )
                            } else {
                                (
                                    Scope::Local,
                                    if is_stage {
                                        DataNameUsage {
                                            global: true,
                                            variable: false,
                                            list: true,
                                            current_target_idx: context.sb3.targets.len(),
                                        }
                                    } else {
                                        DataNameUsage {
                                            global: false,
                                            variable: false,
                                            list: true,
                                            current_target_idx: context.sb3.targets.len(),
                                        }
                                    },
                                )
                            };
                            check_lint_for_repeated_data_name(
                                context,
                                canonical_identifier.as_ref(),
                                identifier,
                                data_name_usage,
                            );
                            let source_prim = expression.calculate_value().map_err(|source| {
                                GrazeSb3GeneratorError::InvalidConstantExpression {
                                    expression: Box::new(expression.clone()),
                                    source,
                                }
                            })?;
                            let source = source_prim.as_cow_str();
                            use std::{
                                fs::File,
                                io::{BufRead, BufReader},
                            };
                            SingleAssignment::List(scope, list, identifier, {
                                let path = extend_path_safely(
                                    context
                                        .settings
                                        .resources_path
                                        .as_deref()
                                        .unwrap_or(Path::new(CURRENT_DIRECTORY_STR)),
                                    &source,
                                    *source_span,
                                )?;
                                let reader = BufReader::new(File::open(path).map_err(|_| {
                                    GrazeSb3GeneratorError::CouldNotFindAsset {
                                        source_span: *source_span,
                                    }
                                })?);
                                (
                                    reader
                                        .lines()
                                        .map(|item| {
                                            Ok(Err(Sb3Primitive::from(item.map_err(|_| {
                                                GrazeSb3GeneratorError::AssetWithBadEncoding {
                                                    source_span: *source_span,
                                                }
                                            })?)))
                                        })
                                        .collect::<Result<Vec<_>, _>>()?,
                                    file_keyword.span_to(expression),
                                )
                            })
                        }
                        cst::SingleDataDeclaration::EmptyList(
                            my_scope,
                            _,
                            canonical_identifier,
                            identifier,
                            _,
                        ) => {
                            let list = identifier.value.clone();
                            let (scope, data_name_usage) = if matches!(
                                (parent_scope, my_scope),
                                (
                                    DataDeclarationScope::Cloud(_)
                                        | DataDeclarationScope::Global(_),
                                    DataDeclarationScope::Unset
                                ) | (
                                    _,
                                    DataDeclarationScope::Cloud(_)
                                        | DataDeclarationScope::Global(_)
                                )
                            ) {
                                (
                                    Scope::Global,
                                    DataNameUsage {
                                        global: true,
                                        variable: false,
                                        list: true,
                                        current_target_idx: context.sb3.targets.len(),
                                    },
                                )
                            } else {
                                (
                                    Scope::Local,
                                    if is_stage {
                                        DataNameUsage {
                                            global: true,
                                            variable: false,
                                            list: true,
                                            current_target_idx: context.sb3.targets.len(),
                                        }
                                    } else {
                                        DataNameUsage {
                                            global: false,
                                            variable: false,
                                            list: true,
                                            current_target_idx: context.sb3.targets.len(),
                                        }
                                    },
                                )
                            };
                            check_lint_for_repeated_data_name(
                                context,
                                canonical_identifier.as_ref(),
                                identifier,
                                data_name_usage,
                            );
                            SingleAssignment::List(scope, list, identifier, Default::default())
                        }
                    })
                })
                .collect::<Result<Vec<_>, _>>()?,
            cst::DataDeclaration::Single(single_data_declaration) => {
                let single_data_declaration = single_data_declaration.as_ref();
                let single_assignment = match single_data_declaration {
                    cst::SingleDataDeclaration::Variable(
                        my_scope,
                        _,
                        canonical_identifier,
                        identifier,
                        _,
                        expression,
                        _,
                    ) => {
                        let var = identifier.value.clone();
                        let (scope, data_name_usage) = if matches!(
                            my_scope,
                            DataDeclarationScope::Cloud(_) | DataDeclarationScope::Global(_)
                        ) {
                            (
                                Scope::Global,
                                DataNameUsage {
                                    global: true,
                                    variable: true,
                                    list: false,
                                    current_target_idx: context.sb3.targets.len(),
                                },
                            )
                        } else {
                            (
                                Scope::Local,
                                if is_stage {
                                    DataNameUsage {
                                        global: true,
                                        variable: true,
                                        list: false,
                                        current_target_idx: context.sb3.targets.len(),
                                    }
                                } else {
                                    DataNameUsage {
                                        global: false,
                                        variable: true,
                                        list: false,
                                        current_target_idx: context.sb3.targets.len(),
                                    }
                                },
                            )
                        };
                        check_lint_for_repeated_data_name(
                            context,
                            canonical_identifier.as_ref(),
                            identifier,
                            data_name_usage,
                        );
                        SingleAssignment::Var(scope, var, identifier, Ok(expression))
                    }
                    cst::SingleDataDeclaration::EmptyVariable(
                        my_scope,
                        _,
                        canonical_identifier,
                        identifier,
                        _,
                    ) => {
                        let var = identifier.value.clone();
                        let (scope, data_name_usage) = if matches!(
                            my_scope,
                            DataDeclarationScope::Cloud(_) | DataDeclarationScope::Global(_)
                        ) {
                            (
                                Scope::Global,
                                DataNameUsage {
                                    global: true,
                                    variable: true,
                                    list: false,
                                    current_target_idx: context.sb3.targets.len(),
                                },
                            )
                        } else {
                            (
                                Scope::Local,
                                if is_stage {
                                    DataNameUsage {
                                        global: true,
                                        variable: true,
                                        list: false,
                                        current_target_idx: context.sb3.targets.len(),
                                    }
                                } else {
                                    DataNameUsage {
                                        global: false,
                                        variable: true,
                                        list: false,
                                        current_target_idx: context.sb3.targets.len(),
                                    }
                                },
                            )
                        };
                        check_lint_for_repeated_data_name(
                            context,
                            canonical_identifier.as_ref(),
                            identifier,
                            data_name_usage,
                        );
                        SingleAssignment::Var(scope, var, identifier, Err("".into()))
                    }
                    cst::SingleDataDeclaration::List(
                        my_scope,
                        _,
                        canonical_identifier,
                        identifier,
                        _,
                        _,
                        items,
                        _,
                        _,
                    ) => {
                        let list = identifier.value.clone();
                        let (scope, data_name_usage) = if matches!(
                            my_scope,
                            DataDeclarationScope::Cloud(_) | DataDeclarationScope::Global(_)
                        ) {
                            (
                                Scope::Global,
                                DataNameUsage {
                                    global: true,
                                    variable: false,
                                    list: true,
                                    current_target_idx: context.sb3.targets.len(),
                                },
                            )
                        } else {
                            (
                                Scope::Local,
                                if is_stage {
                                    DataNameUsage {
                                        global: true,
                                        variable: false,
                                        list: true,
                                        current_target_idx: context.sb3.targets.len(),
                                    }
                                } else {
                                    DataNameUsage {
                                        global: false,
                                        variable: false,
                                        list: true,
                                        current_target_idx: context.sb3.targets.len(),
                                    }
                                },
                            )
                        };
                        check_lint_for_repeated_data_name(
                            context,
                            canonical_identifier.as_ref(),
                            identifier,
                            data_name_usage,
                        );
                        SingleAssignment::List(scope, list, identifier, {
                            let mut values = Vec::with_capacity(items.len());
                            for (value, _) in items {
                                match value {
                                    ListEntry::Expression(expression) => {
                                        values.push(Ok(expression));
                                    }
                                    ListEntry::Unwrap(_, literal, _) => {
                                        for c in literal.get_string_value().chars() {
                                            values.push(Err(c.to_string().into()));
                                        }
                                    }
                                }
                            }
                            (values, *items.get_source_span())
                        })
                    }
                    cst::SingleDataDeclaration::FileList(
                        my_scope,
                        _,
                        canonical_identifier,
                        identifier,
                        _,
                        file_keyword,
                        expression,
                        source_span,
                    ) => {
                        let list = identifier.value.clone();
                        let (scope, data_name_usage) = if matches!(
                            my_scope,
                            DataDeclarationScope::Cloud(_) | DataDeclarationScope::Global(_)
                        ) {
                            (
                                Scope::Global,
                                DataNameUsage {
                                    global: true,
                                    variable: false,
                                    list: true,
                                    current_target_idx: context.sb3.targets.len(),
                                },
                            )
                        } else {
                            (
                                Scope::Local,
                                if is_stage {
                                    DataNameUsage {
                                        global: true,
                                        variable: false,
                                        list: true,
                                        current_target_idx: context.sb3.targets.len(),
                                    }
                                } else {
                                    DataNameUsage {
                                        global: false,
                                        variable: false,
                                        list: true,
                                        current_target_idx: context.sb3.targets.len(),
                                    }
                                },
                            )
                        };
                        check_lint_for_repeated_data_name(
                            context,
                            canonical_identifier.as_ref(),
                            identifier,
                            data_name_usage,
                        );
                        let source_prim = expression.calculate_value().map_err(|source| {
                            GrazeSb3GeneratorError::InvalidConstantExpression {
                                expression: Box::new(expression.clone()),
                                source,
                            }
                        })?;
                        let source = source_prim.as_cow_str();
                        use std::{
                            fs::File,
                            io::{BufRead, BufReader},
                        };
                        SingleAssignment::List(scope, list, identifier, {
                            let path = extend_path_safely(
                                context
                                    .settings
                                    .resources_path
                                    .as_deref()
                                    .unwrap_or(Path::new(CURRENT_DIRECTORY_STR)),
                                &source,
                                *source_span,
                            )?;
                            let reader = BufReader::new(File::open(path).map_err(|_| {
                                GrazeSb3GeneratorError::CouldNotFindAsset {
                                    source_span: *source_span,
                                }
                            })?);
                            (
                                reader
                                    .lines()
                                    .map(|item| {
                                        Ok(Err(Sb3Primitive::from(item.map_err(|_| {
                                            GrazeSb3GeneratorError::AssetWithBadEncoding {
                                                source_span: *source_span,
                                            }
                                        })?)))
                                    })
                                    .collect::<Result<Vec<_>, _>>()?,
                                file_keyword.span_to(expression),
                            )
                        })
                    }
                    cst::SingleDataDeclaration::EmptyList(
                        my_scope,
                        _,
                        canonical_identifier,
                        identifier,
                        _,
                    ) => {
                        let list = identifier.value.clone();
                        let (scope, data_name_usage) = if matches!(
                            my_scope,
                            DataDeclarationScope::Cloud(_) | DataDeclarationScope::Global(_)
                        ) {
                            (
                                Scope::Global,
                                DataNameUsage {
                                    global: true,
                                    variable: false,
                                    list: true,
                                    current_target_idx: context.sb3.targets.len(),
                                },
                            )
                        } else {
                            (
                                Scope::Local,
                                if is_stage {
                                    DataNameUsage {
                                        global: true,
                                        variable: false,
                                        list: true,
                                        current_target_idx: context.sb3.targets.len(),
                                    }
                                } else {
                                    DataNameUsage {
                                        global: false,
                                        variable: false,
                                        list: true,
                                        current_target_idx: context.sb3.targets.len(),
                                    }
                                },
                            )
                        };
                        check_lint_for_repeated_data_name(
                            context,
                            canonical_identifier.as_ref(),
                            identifier,
                            data_name_usage,
                        );
                        SingleAssignment::List(scope, list, identifier, Default::default())
                    }
                };
                vec![single_assignment]
            }
        };
        for assignment in assignments {
            match assignment {
                SingleAssignment::List(
                    scope,
                    list,
                    list_identifier,
                    (values, values_source_span),
                ) => {
                    let parent_symbol_id = if scope == Scope::Global {
                        context.data_symbol_context.global_lists
                    } else {
                        context.data_symbol_context.local_lists
                    };
                    let symbol_id = context
                        .symbol_table
                        .get_child(parent_symbol_id, &list)
                        .ok_or_else(|| GrazeSb3GeneratorError::UnknownIdentifier {
                            identifier: Identifier {
                                root: list_identifier.clone(),
                                path: Vec::new(),
                                fields: Vec::new(),
                                source_span: *list_identifier.get_source_span(),
                            },
                        })?;
                    let symbol = &context.symbol_table[symbol_id];
                    let known_block_rc = symbol.known_block.clone();
                    let known_block = known_block_rc.as_ref().ok_or_else(|| {
                        GrazeSb3GeneratorError::IdentifierNotABlock {
                            identifier: Identifier {
                                root: list_identifier.clone(),
                                path: Vec::new(),
                                fields: Vec::new(),
                                source_span: *list_identifier.get_source_span(),
                            },
                        }
                    })?;
                    let (canonical_name, id) =
                        if let KnownBlock::List { canonical_name, id } = known_block.as_ref() {
                            (canonical_name, id)
                        } else {
                            unreachable!() // Known block of list must be a list
                        };
                    let list_field_value = Sb3FieldValue::WithId {
                        value: canonical_name.as_str().into(),
                        id: id.to_string(),
                    };
                    wrap_in_statement(context, |context, parent, this_id| {
                        add_block(
                            context,
                            &this_id,
                            make_block(
                                parent,
                                "data_deletealloflist".to_string(),
                                HashMap::new(),
                                HashMap::from([("LIST".to_string(), list_field_value.clone())]),
                                false,
                                None,
                            ),
                        );
                    });
                    if values.len() >= LONG_LIST_ASSIGNMENT_MININUM_LENGTH {
                        emit_message_eager(
                            context,
                            GrazeSourceMessage::Warning(
                                GrazeSourceWarning::Specific(
                                    GrazeSourceWarningKind::LongListAssignment,
                                    values_source_span,
                                ),
                                None,
                            ),
                            GrazeMessageSetting::Warnings,
                        );
                    }
                    for item in values {
                        wrap_in_statement(context, |context, parent, this_id| {
                            let value = match item {
                                Ok(item) => {
                                    self.visit_expression(item, context)?;
                                    let value = pop_param!(context);
                                    create_input_value_with_default(
                                        param_to_input_repr_no_menu(
                                            value,
                                            *item.get_source_span(),
                                            context,
                                        )?,
                                        Sb3PrimitiveBlock::String("".into()),
                                    )
                                }
                                Err(item) => Sb3InputValue::Shadow(Sb3InputRepr::PrimitiveBlock(
                                    Sb3PrimitiveBlock::String(item),
                                )),
                            };
                            add_block(
                                context,
                                &this_id,
                                make_block(
                                    parent,
                                    "data_addtolist".to_string(),
                                    HashMap::from([("ITEM".to_string(), value)]),
                                    HashMap::from([("LIST".to_string(), list_field_value.clone())]),
                                    false,
                                    None,
                                ),
                            );
                            Ok(())
                        })?;
                    }
                }
                SingleAssignment::Var(scope, var, var_identifier, expression) => {
                    wrap_in_statement(context, |context, parent, this_id| {
                        let parent_symbol_id = if scope == Scope::Global {
                            context.data_symbol_context.global_vars
                        } else {
                            context.data_symbol_context.local_vars
                        };
                        let symbol_id = context
                            .symbol_table
                            .get_child(parent_symbol_id, &var)
                            .ok_or_else(|| GrazeSb3GeneratorError::UnknownIdentifier {
                                identifier: Identifier {
                                    root: var_identifier.clone(),
                                    path: Vec::new(),
                                    fields: Vec::new(),
                                    source_span: *var_identifier.get_source_span(),
                                },
                            })?;
                        let symbol = &context.symbol_table[symbol_id];
                        let known_block_rc = symbol.known_block.clone();
                        let known_block = known_block_rc.as_ref().ok_or_else(|| {
                            GrazeSb3GeneratorError::IdentifierNotABlock {
                                identifier: Identifier {
                                    root: var_identifier.clone(),
                                    path: Vec::new(),
                                    fields: Vec::new(),
                                    source_span: *var_identifier.get_source_span(),
                                },
                            }
                        })?;
                        let SimpleCallableKnownBlockSignature(opcode, param, known_params) =
                            known_block
                                .resolve_for_assignment(Default::default(), context)
                                .ok_or_else(|| GrazeSb3GeneratorError::IdentifierNotAssignable {
                                    identifier: Identifier {
                                        root: var_identifier.clone(),
                                        path: Vec::new(),
                                        fields: Vec::new(),
                                        source_span: *var_identifier.get_source_span(),
                                    },
                                })?;
                        let mut fields = HashMap::new();
                        let mut inputs = HashMap::new();
                        add_params(context, known_params.iter(), &mut inputs, &mut fields)?;
                        match expression {
                            Ok(item) => {
                                self.visit_expression(item, context)?;
                                let value = pop_param!(context);
                                add_param_to_params(
                                    context,
                                    param,
                                    value,
                                    *item.get_source_span(),
                                    &mut inputs,
                                    &mut fields,
                                )?;
                            }
                            Err(item) => add_known_block_to_params(
                                context,
                                param,
                                &KnownBlock::PrimitiveBlock {
                                    value: Sb3PrimitiveBlock::String(item),
                                },
                                Default::default(),
                                &mut inputs,
                                &mut fields,
                            )?,
                        }
                        add_block(
                            context,
                            &this_id,
                            make_block(parent, opcode.to_string(), inputs, fields, false, None),
                        );
                        Ok(())
                    })?;
                }
            }
        }
        Ok(())
    }

    fn visit_statement_if_else(
        &self,
        value: BorrowedStatementIfElse,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        /// `else_ifs` must contain at least one element
        fn make_if_else_recursively(
            visitor: &GrazeSb3Generator,
            context: &mut GrazeSb3GeneratorContext,
            else_ifs: &[(
                cst::SyntacticElse,
                cst::SyntacticIf,
                Expression,
                cst::CodeBlock,
            )],
            else_value: Option<&(cst::SyntacticElse, cst::CodeBlock)>,
        ) -> Result<(), GrazeSb3GeneratorError> {
            wrap_in_statement(context, |context, parent, this_id| {
                let use_if_else = else_ifs.len() > 1 || else_value.is_some();
                let opcode = if use_if_else {
                    "control_if_else"
                } else {
                    "control_if"
                };
                let mut inputs = HashMap::with_capacity(if use_if_else { 3 } else { 2 });
                visitor.visit_expression(&else_ifs[0].2, context)?;
                let condition_value = pop_param!(context);
                if let Some(condition) = {
                    param_to_input_repr_no_menu(
                        condition_value,
                        *else_ifs[0].2.get_source_span(),
                        context,
                    )?
                    .map(Into::into)
                } {
                    inputs.insert("CONDITION".to_string(), condition);
                }
                visitor.visit_code_block(&else_ifs[0].3, context)?;
                let first_branch = pop_param_stack!(context);
                let Param::BlockStack(first_branch) = first_branch else {
                    return Err(GrazeSb3GeneratorError::PassedNormalParamAsBlockStack {
                        param: Box::new(first_branch),
                        source_span: *else_ifs[0].3.get_source_span(),
                    });
                };
                if let Some(first_branch) = first_branch {
                    inputs.insert(
                        "SUBSTACK".to_string(),
                        Sb3InputValue::NoShadow(Sb3InputRepr::Reference(first_branch)),
                    );
                }
                match (else_ifs.len() > 1, else_value) {
                    (true, _) => {
                        context.current_previous_block = None;
                        make_if_else_recursively(visitor, context, &else_ifs[1..], else_value)?;
                        if let Param::BlockStack(Some(inner_id)) = pop_param_stack!(context) {
                            inputs.insert(
                                "SUBSTACK2".to_string(),
                                Sb3InputValue::NoShadow(Sb3InputRepr::Reference(inner_id)),
                            );
                        };
                    }
                    (false, Some(else_value)) => {
                        context.current_previous_block = None;
                        visitor.visit_code_block(&else_value.1, context)?;
                        let else_branch = pop_param_stack!(context);
                        let Param::BlockStack(else_branch) = else_branch else {
                            return Err(GrazeSb3GeneratorError::PassedNormalParamAsBlockStack {
                                param: Box::new(else_branch),
                                source_span: *else_value.1.get_source_span(),
                            });
                        };
                        if let Some(else_branch) = else_branch {
                            inputs.insert(
                                "SUBSTACK2".to_string(),
                                Sb3InputValue::NoShadow(Sb3InputRepr::Reference(else_branch)),
                            );
                        }
                    }
                    (false, None) => (),
                }
                add_block(
                    context,
                    &this_id,
                    make_block(
                        parent,
                        opcode.to_string(),
                        inputs,
                        HashMap::new(),
                        false,
                        None,
                    ),
                );
                Ok(())
            })
        }
        wrap_in_statement(context, |context, parent, this_id| {
            let use_if_else = !value.1.is_empty() || value.2.is_some();
            let opcode = if use_if_else {
                "control_if_else"
            } else {
                "control_if"
            };
            let mut inputs = HashMap::with_capacity(if use_if_else { 3 } else { 2 });
            self.visit_expression(&value.0.1, context)?;
            let condition_value = pop_param!(context);
            if let Some(condition) = {
                param_to_input_repr_no_menu(condition_value, *value.0.1.get_source_span(), context)?
                    .map(Into::into)
            } {
                inputs.insert("CONDITION".to_string(), condition);
            }
            self.visit_code_block(&value.0.2, context)?;
            let first_branch = pop_param_stack!(context);
            let Param::BlockStack(first_branch) = first_branch else {
                return Err(GrazeSb3GeneratorError::PassedNormalParamAsBlockStack {
                    param: Box::new(first_branch),
                    source_span: *value.0.2.get_source_span(),
                });
            };
            if let Some(first_branch) = first_branch {
                inputs.insert(
                    "SUBSTACK".to_string(),
                    Sb3InputValue::NoShadow(Sb3InputRepr::Reference(first_branch)),
                );
            }
            if use_if_else {
                context.current_previous_block = None;
                if value.1.is_empty() {
                    if let Some(else_branch) = value.2 {
                        self.visit_code_block(&else_branch.1, context)?;
                    }
                } else {
                    make_if_else_recursively(self, context, value.1, value.2)?;
                }
                if let Param::BlockStack(Some(inner_id)) = pop_param_stack!(context) {
                    inputs.insert(
                        "SUBSTACK2".to_string(),
                        Sb3InputValue::NoShadow(Sb3InputRepr::Reference(inner_id.to_string())),
                    );
                };
            }
            add_block(
                context,
                &this_id,
                make_block(
                    parent,
                    opcode.to_string(),
                    inputs,
                    HashMap::new(),
                    false,
                    None,
                ),
            );
            Ok(())
        })
    }

    // Helpers:

    fn visit_code_block(
        &self,
        value: &cst::CodeBlock,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        default_visit_code_block(self, value, context)?;
        let code_block_is_sub_stack =
            context.current_previous_block.is_none() && context.current_parent.is_some();
        if value.statements.is_empty() && code_block_is_sub_stack {
            context.push_param(Param::BlockStack(None));
        }
        Ok(())
    }

    fn visit_sprite_statement_costume_declaration(
        &self,
        value: crate::visitor::BorrowedSpriteStatementCostumeDeclaration,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        visit_asset_declaration_for_sb3_generator(context, value.1, false)
    }

    fn visit_stage_statement_backdrop_declaration(
        &self,
        value: crate::visitor::BorrowedStageStatementBackdropDeclaration,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        visit_asset_declaration_for_sb3_generator(context, value.1, false)
    }

    fn visit_sound_declaration(
        &self,
        value: crate::visitor::BorrowedSoundDeclaration,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        visit_asset_declaration_for_sb3_generator(context, value.1, true)
    }

    fn visit_data_declaration(
        &self,
        value: &cst::DataDeclaration,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        let is_stage = context
            .current_sb3_target
            .as_ref()
            .is_some_and(|value| value.is_stage);
        match value {
            cst::DataDeclaration::Mixed(parent_scope, _, items, _, _)
            | cst::DataDeclaration::Vars(parent_scope, _, _, items, _, _)
            | cst::DataDeclaration::Lists(parent_scope, _, _, items, _, _) => items
                .iter()
                .map(|(value, _)| match value {
                    cst::SingleDataDeclaration::Variable(
                        my_scope,
                        _,
                        canonical_identifier,
                        identifier,
                        _,
                        _,
                        _,
                    )
                    | cst::SingleDataDeclaration::EmptyVariable(
                        my_scope,
                        _,
                        canonical_identifier,
                        identifier,
                        _,
                    ) => {
                        let data_name_usage = DataNameUsage {
                            global: matches!(
                                (parent_scope, my_scope),
                                (
                                    DataDeclarationScope::Cloud(_)
                                        | DataDeclarationScope::Global(_),
                                    DataDeclarationScope::Unset
                                ) | (
                                    _,
                                    DataDeclarationScope::Cloud(_)
                                        | DataDeclarationScope::Global(_)
                                )
                            ) || is_stage,
                            variable: true,
                            list: false,
                            current_target_idx: context.sb3.targets.len(),
                        };
                        check_lint_for_repeated_data_name(
                            context,
                            canonical_identifier.as_ref(),
                            identifier,
                            data_name_usage,
                        );
                    }
                    cst::SingleDataDeclaration::List(
                        my_scope,
                        _,
                        canonical_identifier,
                        identifier,
                        _,
                        _,
                        _,
                        _,
                        _,
                    )
                    | cst::SingleDataDeclaration::FileList(
                        my_scope,
                        _,
                        canonical_identifier,
                        identifier,
                        _,
                        _,
                        _,
                        _,
                    )
                    | cst::SingleDataDeclaration::EmptyList(
                        my_scope,
                        _,
                        canonical_identifier,
                        identifier,
                        _,
                    ) => {
                        let data_name_usage = DataNameUsage {
                            global: matches!(
                                (parent_scope, my_scope),
                                (
                                    DataDeclarationScope::Cloud(_)
                                        | DataDeclarationScope::Global(_),
                                    DataDeclarationScope::Unset
                                ) | (
                                    _,
                                    DataDeclarationScope::Cloud(_)
                                        | DataDeclarationScope::Global(_)
                                )
                            ) || is_stage,
                            variable: false,
                            list: true,
                            current_target_idx: context.sb3.targets.len(),
                        };
                        check_lint_for_repeated_data_name(
                            context,
                            canonical_identifier.as_ref(),
                            identifier,
                            data_name_usage,
                        );
                    }
                })
                .collect(),
            cst::DataDeclaration::Single(single_data_declaration) => {
                let single_data_declaration = single_data_declaration.as_ref();
                match single_data_declaration {
                    cst::SingleDataDeclaration::Variable(
                        my_scope,
                        _,
                        canonical_identifier,
                        identifier,
                        _,
                        _,
                        _,
                    )
                    | cst::SingleDataDeclaration::EmptyVariable(
                        my_scope,
                        _,
                        canonical_identifier,
                        identifier,
                        _,
                    ) => {
                        let data_name_usage = DataNameUsage {
                            global: matches!(
                                my_scope,
                                DataDeclarationScope::Cloud(_) | DataDeclarationScope::Global(_)
                            ) || is_stage,
                            variable: true,
                            list: false,
                            current_target_idx: context.sb3.targets.len(),
                        };
                        check_lint_for_repeated_data_name(
                            context,
                            canonical_identifier.as_ref(),
                            identifier,
                            data_name_usage,
                        );
                    }
                    cst::SingleDataDeclaration::List(
                        my_scope,
                        _,
                        canonical_identifier,
                        identifier,
                        _,
                        _,
                        _,
                        _,
                        _,
                    )
                    | cst::SingleDataDeclaration::FileList(
                        my_scope,
                        _,
                        canonical_identifier,
                        identifier,
                        _,
                        _,
                        _,
                        _,
                    )
                    | cst::SingleDataDeclaration::EmptyList(
                        my_scope,
                        _,
                        canonical_identifier,
                        identifier,
                        _,
                    ) => {
                        let data_name_usage = DataNameUsage {
                            global: matches!(
                                my_scope,
                                DataDeclarationScope::Cloud(_) | DataDeclarationScope::Global(_)
                            ) || is_stage,
                            variable: false,
                            list: true,
                            current_target_idx: context.sb3.targets.len(),
                        };
                        check_lint_for_repeated_data_name(
                            context,
                            canonical_identifier.as_ref(),
                            identifier,
                            data_name_usage,
                        );
                    }
                }
            }
        };
        Ok(())
    }

    fn visit_graze_program(
        &self,
        value: &cst::GrazeProgram,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        default_visit_graze_program(self, value, context)?;
        if context.uninitialized_stage.is_some() {
            emit_error!(GrazeSb3GeneratorError::MissingStageDeclaration, context);
        }
        Ok(())
    }

    // Target statements:

    fn visit_no_input_hat_statement(
        &self,
        value: BorrowedNoInputHatStatement,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        context.current_previous_block = None;
        context.current_parent = None;
        context.arg_stack.clear();
        let (parent, this_id) = wrap_in_statement(context, |_, parent, this_id| (parent, this_id));
        let symbol_id = get_symbol_id(context, value.0)?;
        let symbol = &context.symbol_table[symbol_id];
        let known_block = get_known_block(symbol, value.0)?.clone();
        let CallableKnownBlockSignature(opcode, params, known_params, mutation) = known_block
            .resolve_for_call_block(context)
            .ok_or_else(|| GrazeSb3GeneratorError::IdentifierNotCallable {
                identifier: value.0.clone(),
            })?;
        if matches!(get_block_shape(opcode), BlockShape::Reporter) {
            emit_message_eager(
                context,
                GrazeSourceMessage::Warning(
                    GrazeSourceWarning::Specific(
                        GrazeSourceWarningKind::ReporterAsStackBlock,
                        *value.0.get_source_span(),
                    ),
                    None,
                ),
                GrazeMessageSetting::Warnings,
            );
        }
        add_block(
            context,
            &this_id,
            make_block(
                parent.clone(),
                opcode.to_string(),
                HashMap::new(), // both of these will be replaced when the argument is available
                HashMap::new(),
                false,
                mutation.map(make_proc_call_mutation),
            ),
        );
        wrap_in_scope(context, |context| {
            default_visit_no_input_hat_statement(self, value, context)
        })?;
        let mut inputs = HashMap::new();
        let mut fields = HashMap::new();
        add_params(context, known_params.iter(), &mut inputs, &mut fields)?;
        if !params.is_empty() {
            return Err(GrazeSb3GeneratorError::IncorrectParamCount {
                unexpected: 0,
                expected: params.len(),
                source_span: *value.0.get_source_span(),
            });
        }
        let Some(target) = context.current_sb3_target.as_mut() else {
            unreachable!() // The visitor should always guarantee there is a target when blocks are added
        };
        let block = target.blocks.get_mut(this_id.as_str());
        set_params_or_unreachable(block, inputs, fields); // Normal block is created in this function
        Ok(())
    }

    fn visit_single_input_hat_statement(
        &self,
        value: BorrowedSingleInputHatStatement,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        context.current_previous_block = None;
        context.current_parent = None;
        context.arg_stack.clear();
        let (parent, this_id) = wrap_in_statement(context, |_, parent, this_id| (parent, this_id));
        let symbol_id = get_symbol_id(context, value.0)?;
        let symbol = &context.symbol_table[symbol_id];
        let known_block = get_known_block(symbol, value.0)?.clone();
        let CallableKnownBlockSignature(opcode, params, known_params, mutation) = known_block
            .resolve_for_call_block(context)
            .ok_or_else(|| GrazeSb3GeneratorError::IdentifierNotCallable {
                identifier: value.0.clone(),
            })?;
        if matches!(get_block_shape(opcode), BlockShape::Reporter) {
            emit_message_eager(
                context,
                GrazeSourceMessage::Warning(
                    GrazeSourceWarning::Specific(
                        GrazeSourceWarningKind::ReporterAsStackBlock,
                        *value.0.get_source_span(),
                    ),
                    None,
                ),
                GrazeMessageSetting::Warnings,
            );
        }
        add_block(
            context,
            &this_id,
            make_block(
                parent.clone(),
                opcode.to_string(),
                HashMap::new(), // both of these will be replaced when the argument is available
                HashMap::new(),
                false,
                mutation.map(make_proc_call_mutation),
            ),
        );
        wrap_in_scope(context, |context| {
            default_visit_single_input_hat_statement(self, value, context)
        })?;
        let arg = pop_param!(context);
        let mut fields = HashMap::new();
        let mut inputs = HashMap::new();
        add_params(context, known_params.iter(), &mut inputs, &mut fields)?;
        let param = if let [param] = params {
            Some(param)
        } else if params.is_empty() && value.1.is_empty() {
            None
        } else {
            return Err(GrazeSb3GeneratorError::IncorrectParamCount {
                unexpected: 1,
                expected: params.len(),
                source_span: value.0.span_to(value.1),
            });
        };
        if let Some(param) = param {
            let prev_parent = parent.and_then(|parent| context.current_parent.replace(parent));
            add_param_to_params(
                context,
                param,
                arg,
                *value.1.get_source_span(),
                &mut inputs,
                &mut fields,
            )?;
            context.current_parent = prev_parent;
        }
        let Some(target) = context.current_sb3_target.as_mut() else {
            unreachable!() // The visitor should always guarantee there is a target when blocks are added
        };
        let block = target.blocks.get_mut(this_id.as_str());
        set_params_or_unreachable(block, inputs, fields); // Normal block is created in this function
        Ok(())
    }

    fn visit_multi_input_hat_statement(
        &self,
        value: BorrowedMultiInputHatStatement,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        context.current_previous_block = None;
        context.current_parent = None;
        context.arg_stack.clear();
        let (parent, this_id) = wrap_in_statement(context, |_, parent, this_id| (parent, this_id));
        let symbol_id = get_symbol_id(context, value.0)?;
        let symbol = &context.symbol_table[symbol_id];
        let known_block = get_known_block(symbol, value.0)?.clone();
        let CallableKnownBlockSignature(opcode, params, known_params, mutation) = known_block
            .resolve_for_call_block(context)
            .ok_or_else(|| GrazeSb3GeneratorError::IdentifierNotCallable {
                identifier: value.0.clone(),
            })?;
        if matches!(get_block_shape(opcode), BlockShape::Reporter) {
            emit_message_eager(
                context,
                GrazeSourceMessage::Warning(
                    GrazeSourceWarning::Specific(
                        GrazeSourceWarningKind::ReporterAsStackBlock,
                        *value.0.get_source_span(),
                    ),
                    None,
                ),
                GrazeMessageSetting::Warnings,
            );
        }
        add_block(
            context,
            &this_id,
            make_block(
                parent.clone(),
                opcode.to_string(),
                HashMap::new(), // both of these will be replaced when the argument is available
                HashMap::new(),
                false,
                mutation.map(make_proc_call_mutation),
            ),
        );
        wrap_in_scope(context, |context| {
            default_visit_multi_input_hat_statement(self, value, context)
        })?;
        let reversed_args = pop_n_params!(context, value.2.len());
        let mut fields = HashMap::new();
        let mut inputs = HashMap::new();
        add_params(context, known_params.iter(), &mut inputs, &mut fields)?;
        if params.len() != reversed_args.len() {
            return Err(GrazeSb3GeneratorError::IncorrectParamCount {
                unexpected: reversed_args.len(),
                expected: params.len(),
                source_span: value.0.span_to(value.3),
            });
        }
        let prev_parent = parent.and_then(|parent| context.current_parent.replace(parent));
        for (param, (value, source_span)) in zip(
            params.iter(),
            reversed_args
                .into_iter()
                .rev()
                .zip(value.2.iter().map(|(expr, _)| *expr.get_source_span())),
        ) {
            add_param_to_params(context, param, value, source_span, &mut inputs, &mut fields)?;
        }
        context.current_parent = prev_parent;
        let Some(target) = context.current_sb3_target.as_mut() else {
            unreachable!() // The visitor should always guarantee there is a target when blocks are added
        };
        let block = target.blocks.get_mut(this_id.as_str());
        set_params_or_unreachable(block, inputs, fields); // Normal block is created in this function
        Ok(())
    }

    fn visit_custom_block_definition(
        &self,
        value: BorrowedCustomBlockDefinition,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        context.current_previous_block = None;
        context.current_parent = None;
        context.arg_stack.clear();
        let Some(current_target) = context.current_sb3_target.as_ref() else {
            unreachable!() // The visitor should always guarantee there is a target when blocks are added
        };
        let proc_name = value.3.value.clone();
        let proc_symbol_id = context
            .resolve_path(
                if current_target.is_stage {
                    [
                        SPRITES_ISTRING.as_str(),
                        STAGE_ISTRING.as_str(),
                        proc_name.as_str(),
                    ]
                } else {
                    [
                        SPRITES_ISTRING.as_str(),
                        &*context.current_target_symbol_name,
                        proc_name.as_str(),
                    ]
                }
                .into_iter(),
            )
            .ok_or_else(|| GrazeSb3GeneratorError::UnknownIdentifier {
                identifier: Identifier {
                    root: value.3.clone(),
                    path: Vec::new(),
                    fields: Vec::new(),
                    source_span: *value.3.get_source_span(),
                },
            })?;
        let proc_symbol = &context.symbol_table[proc_symbol_id];
        let proc_known_block_rc = proc_symbol
            .known_block
            .as_ref()
            .ok_or_else(|| GrazeSb3GeneratorError::IdentifierNotABlock {
                identifier: Identifier {
                    root: value.3.clone(),
                    path: Vec::new(),
                    fields: Vec::new(),
                    source_span: *value.3.get_source_span(),
                },
            })?
            .clone();
        let KnownBlock::CustomBlock {
            proccode,
            call_params: _,
            params,
            is_warp,
        } = proc_known_block_rc.as_ref()
        else {
            return Err(GrazeSb3GeneratorError::IdentifierNotCallable {
                identifier: Identifier {
                    root: value.3.clone(),
                    path: Vec::new(),
                    fields: Vec::new(),
                    source_span: *value.3.get_source_span(),
                },
            });
        };
        wrap_in_statement(context, |context, parent, this_id| {
            let prototype_id = wrap_in_statement(context, |context, parent, this_id| {
                let mut inputs = HashMap::<String, Sb3InputValue>::with_capacity(value.5.len());
                for ((param_id, has_shadow), ((_, canonical_identifier, identifier), _)) in
                    zip(params, value.5)
                {
                    let block_ref = Sb3InputRepr::Reference(
                        wrap_in_statement(context, |context, parent, this_id| {
                            add_block(
                                context,
                                &this_id,
                                make_block(
                                    parent.clone(),
                                    if has_shadow == &HasShadow::No {
                                        "argument_reporter_string_number"
                                    } else {
                                        "argument_reporter_boolean"
                                    }
                                    .to_string(),
                                    HashMap::new(),
                                    HashMap::from([(
                                        "VALUE".to_string(),
                                        Sb3FieldValue::Normal(
                                            canonical_identifier
                                                .as_ref()
                                                .map(|value| value.name.to_string())
                                                .unwrap_or_else(|| identifier.value.to_string())
                                                .into(),
                                        ),
                                    )]),
                                    false,
                                    None,
                                ),
                            );
                            this_id
                        })
                        .to_string(),
                    );
                    inputs.insert(param_id.to_string(), Sb3InputValue::NoShadow(block_ref));
                }
                add_block(
                    context,
                    &this_id,
                    make_block(
                        parent.clone(),
                        "procedures_prototype".to_string(),
                        inputs,
                        HashMap::new(),
                        false,
                        Some(Sb3BlockMutation::ProceduresPrototype {
                            procedure_code: proccode.to_string(),
                            argument_ids: params.iter().map(|value| value.0.to_string()).collect(),
                            warp: *is_warp,
                            argument_names: value
                                .5
                                .iter()
                                .map(|value| {
                                    value
                                        .0
                                        .1
                                        .as_ref()
                                        .map(|value| value.name.to_string())
                                        .unwrap_or_else(|| value.0.2.value.to_string())
                                })
                                .collect(),
                            argument_defaults: params
                                .iter()
                                .map(|value| {
                                    serde_json::Value::String(if value.1 == HasShadow::No {
                                        "false".to_string()
                                    } else {
                                        "".to_string()
                                    })
                                })
                                .collect(),
                        }),
                    ),
                );
                Ok(this_id)
            })?;
            add_block(
                context,
                &this_id,
                make_block(
                    parent.clone(),
                    "procedures_definition".to_string(),
                    HashMap::from([(
                        "custom_block".to_string(),
                        Sb3InputValue::NoShadow(Sb3InputRepr::Reference(prototype_id.to_string())),
                    )]),
                    HashMap::new(),
                    false,
                    None,
                ),
            );
            Ok(())
        })?;
        let arguments: HashMap<IString, Symbol> = value
            .5
            .iter()
            .map(|value| {
                let name = value
                    .0
                    .1
                    .as_ref()
                    .map(|value| value.name.to_string())
                    .unwrap_or_else(|| value.0.2.value.to_string());
                (
                    value.0.2.value.as_str().into(),
                    Symbol {
                        known_block: Some(Rc::new(KnownBlock::SingletonReporter {
                            opcode: if matches!(
                                value.0.0,
                                Some(CustomBlockParamKind {
                                    kind: CustomBlockParamKindValue::Boolean,
                                    source_span: _,
                                })
                            ) {
                                literal!("argument_reporter_boolean")
                            } else {
                                literal!("argument_reporter_string_number")
                            },
                            params: vec![(
                                CallBlockParam {
                                    kind: CallBlockParamKind::Field {
                                        default: None,
                                        category: NO_CATEGORY_ID,
                                    },
                                    name: literal!("VALUE"),
                                },
                                KnownBlock::FieldValue {
                                    value: Sb3FieldValue::Normal(Sb3Primitive::String(name)),
                                    categories: HashSet::from([NO_CATEGORY_ID]),
                                },
                            )],
                            field: None,
                            assign: None,
                            change_by: None,
                            bind_info: None,
                        })),
                        namespace: HashMap::new(),
                        parent: Default::default(),
                        sprite_name: None,
                    },
                )
            })
            .collect::<HashMap<_, _>>();
        const ARGUMENTS_ISTRING: &IString = &literal!("args");
        wrap_in_scope(context, |context| {
            let arguments_symbol_id = context.symbol_table.new_symbol(Symbol {
                known_block: None,
                namespace: HashMap::with_capacity(arguments.len()),
                parent: Default::default(),
                sprite_name: None,
            });
            for (key, arg) in arguments {
                let arg = context.symbol_table.new_symbol(arg);
                context
                    .symbol_table
                    .insert_child(arguments_symbol_id, key.clone(), arg);
                use_symbol_as(context, arg, key, false);
            }
            use_symbol_as(
                context,
                arguments_symbol_id,
                ARGUMENTS_ISTRING.clone(),
                true,
            );
            default_visit_custom_block_definition(self, value, context)
        })?;
        context.symbol_table[Default::default()]
            .namespace
            .remove(ARGUMENTS_ISTRING);
        Ok(())
    }

    fn visit_isolated_block(
        &self,
        value: BorrowedIsolatedBlock,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        context.current_previous_block = None;
        context.current_parent = None;
        context.arg_stack.clear();
        wrap_in_scope(context, |context| {
            default_visit_isolated_block(self, value, context)
        })
    }

    fn visit_isolated_expression(
        &self,
        value: BorrowedIsolatedExpression,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        context.current_previous_block = None;
        context.current_parent = None;
        context.arg_stack.clear();
        default_visit_isolated_expression(self, value, context)?;
        let param_source_span = *value.1.get_source_span();
        with_known_block!(context, pop_param!(context), param_source_span, value => {
            match value.resolve_for_input(param_source_span, context) {
                grazelang_types::KnownBlockInput::PrimitiveInput(mut sb3_primitive_block) => {
                    match &mut sb3_primitive_block {
                        Sb3PrimitiveBlock::Variable { name: _, id: _, x, y } |
                        Sb3PrimitiveBlock::List { name: _, id: _, x, y } => {
                            x.replace(0.0);
                            y.replace(0.0);
                        },
                        _ => {
                            emit_message_eager(
                                context,
                                GrazeSourceMessage::Warning(
                                    GrazeSourceWarning::Specific(
                                        GrazeSourceWarningKind::TopLevelShadowExpression,
                                        param_source_span,
                                    ),
                                    None,
                                ),
                                GrazeMessageSetting::Warnings,
                            );
                            return Ok(())
                        }
                    }
                    wrap_in_reporter(context, |context, _, this_id| {
                        add_block(
                            context,
                            &this_id,
                            Sb3Block::Primitive(sb3_primitive_block)
                        )
                    })
                },
                grazelang_types::KnownBlockInput::BlockRef(_) => (),
                grazelang_types::KnownBlockInput::SimpleBlock(opcode, params) => {
                    introduce_input_simple_block(opcode, params.iter(), context)?;
                },
                grazelang_types::KnownBlockInput::Menu(menu_input_value, _) => return Err(GrazeSb3GeneratorError::UnexpectedMenuInput { menu_input_value, source_span: param_source_span }),
                grazelang_types::KnownBlockInput::Empty => (),
            }
        });
        Ok(())
    }

    // Scope:

    fn visit_use_statement(
        &self,
        value: BorrowedUseStatement,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        fn add_symbols(
            context: &mut GrazeSb3GeneratorContext,
            path: &mut Vec<IString>,
            current: &cst::UseStatementContent,
        ) -> Result<(), GrazeSb3GeneratorError> {
            match current {
                cst::UseStatementContent::SingleUse {
                    identifier,
                    rename,
                    source_span: _,
                } => {
                    let mut self_used = false;
                    let mut size = 0_usize;
                    for SingleIdentifier {
                        value,
                        source_span: _,
                    } in identifier
                    {
                        if size == 0 && !self_used && value.as_str() == "self" {
                            self_used = true;
                            continue;
                        }
                        size += 1;
                        path.push(value.clone());
                    }
                    let symbol = context
                        .resolve_path(path.iter().map(|value| value.as_str()))
                        .ok_or_else(|| GrazeSb3GeneratorError::UnknownIdentifier {
                            identifier: identifier.clone(),
                        })?;
                    let name = rename
                        .as_ref()
                        .map(|(_, name)| name.value.clone())
                        .unwrap_or_else(|| path.last().unwrap_or(EMPTY_ISTRING_REF).clone());
                    use_symbol_as(context, symbol, name, true);
                    for _ in 0..size {
                        path.pop();
                    }
                    Ok(())
                }
                cst::UseStatementContent::MultiUse {
                    root,
                    double_colon_or_dot: _,
                    left_brace: _,
                    content,
                    right_brace: _,
                    source_span: _,
                } => {
                    let mut self_used = false;
                    let mut size = 0_usize;
                    for SingleIdentifier {
                        value,
                        source_span: _,
                    } in root
                    {
                        if size == 0 && !self_used && value.as_str() == "self" {
                            self_used = true;
                            continue;
                        }
                        size += 1;
                        path.push(value.clone());
                    }
                    for (child, _) in content {
                        add_symbols(context, path, child)?;
                    }
                    for _ in 0..size {
                        path.pop();
                    }
                    Ok(())
                }
                cst::UseStatementContent::Invalid(_) => {
                    panic!("You must pass a valid AST to the visitor.")
                }
            }
        }
        let mut path = Vec::new();
        add_symbols(context, &mut path, value.2)?;
        Ok(())
    }

    // Assets:

    fn visit_top_level_statement_stage(
        &self,
        value: BorrowedTopLevelStatementStage,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        let mut stage = context.uninitialized_stage.take().ok_or(
            GrazeSb3GeneratorError::RepeatedStageDeclaration {
                stage_keyword: *value.0,
            },
        )?;
        context.data_symbol_context.local_vars = context.data_symbol_context.global_vars;
        context.data_symbol_context.local_lists = context.data_symbol_context.global_lists;
        let Some(assets) = context.target_attachments.remove("stage") else {
            unreachable!() // There is always a stage and this function errors if there are multiple
        };
        let my_blocks_symbol_id = static_resolve_identifier!(context, [MY_BLOCKS_ISTRING]);
        let sprite_symbol_id =
            static_resolve_identifier!(context, [SPRITES_ISTRING, STAGE_ISTRING]);
        let mut costumes = Vec::new();
        let mut sounds = Vec::new();
        for asset in assets {
            match asset {
                TargetAttachment::Costume(costume, symbol_idx) => {
                    costumes.push((costume, symbol_idx))
                }
                TargetAttachment::Sound(sound, symbol_idx) => sounds.push((sound, symbol_idx)),
                TargetAttachment::Var(name, sb3_variable_declaration) => {
                    stage.variables.insert(name, sb3_variable_declaration);
                }
                TargetAttachment::List(name, sb3_list_declaration) => {
                    stage.lists.insert(name, sb3_list_declaration);
                }
                TargetAttachment::CustomBlock(name, custom_block) => {
                    context.symbol_table.new_child_symbol(
                        my_blocks_symbol_id,
                        name,
                        Some(Rc::new(custom_block)),
                        0,
                    );
                }
                TargetAttachment::Broadcast { name, id } => {
                    stage.broadcasts.insert(id, name);
                }
            }
        }
        costumes.sort_by_key(|value| value.1);
        sounds.sort_by_key(|value| value.1);
        if costumes.is_empty() {
            emit_message_eager(
                context,
                GrazeSourceMessage::Warning(
                    GrazeSourceWarning::Specific(
                        GrazeSourceWarningKind::TargetWithoutCostume,
                        *value.3,
                    ),
                    None,
                ),
                GrazeMessageSetting::Warnings,
            );
        }
        stage.costumes.reserve(costumes.len());
        stage.sounds.reserve(sounds.len());
        for (costume, _) in costumes {
            stage.costumes.push(costume);
        }
        for (sound, _) in sounds {
            stage.sounds.push(sound);
        }
        let mut block_counter = IdCounter::new();
        let next_block_id = block_counter.get_new_id();
        context.block_counter = block_counter;
        context.current_block_id = next_block_id;
        context.current_sb3_target = Some(stage);
        context.current_target_symbol_name = STAGE_ISTRING.clone();
        context.current_target_configured = false;
        context.lint_context.costume_names.clear();
        context.lint_context.sound_names.clear();
        wrap_in_scope(context, |context| {
            let namespace = &context.symbol_table[sprite_symbol_id].namespace;
            let mut insert_symbols = Vec::with_capacity(namespace.len());
            let root_symbol_id = Default::default();
            for (key, symbol_id) in namespace {
                if context
                    .symbol_table
                    .get_child(root_symbol_id, key)
                    .is_some()
                {
                    continue;
                }
                insert_symbols.push((key.clone(), *symbol_id));
            }
            for (key, symbol_id) in insert_symbols {
                use_symbol_as(context, symbol_id, key, false);
            }
            default_visit_top_level_statement_stage(self, value, context)
        })?;
        context
            .sb3
            .targets
            .push(if let Some(target) = context.current_sb3_target.take() {
                target
            } else {
                unreachable!() // A target was put here earlier in the function that should not be taken lower in the visitor without being put back
            });
        context.symbol_table[my_blocks_symbol_id].namespace.clear();
        Ok(())
    }

    fn visit_top_level_statement_sprite(
        &self,
        value: BorrowedTopLevelStatementSprite,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        let (target_name, target_name_source_span) = value
            .1
            .map(|value| (value.name.clone(), *value.get_source_span()))
            .unwrap_or_else(|| (value.2.value.clone(), *value.2.get_source_span()));
        if context.lint_context.sprite_names.contains(&target_name) {
            emit_message_eager(
                context,
                GrazeSourceMessage::Warning(
                    GrazeSourceWarning::Specific(
                        GrazeSourceWarningKind::RepeatedCanonicalName,
                        target_name_source_span,
                    ),
                    None,
                ),
                GrazeMessageSetting::Warnings,
            );
        } else {
            context
                .lint_context
                .sprite_names
                .insert(target_name.clone());
        }
        let assets = context
            .target_attachments
            .remove(&value.2.value)
            .ok_or_else(|| GrazeSb3GeneratorError::ShadowedSprite {
                identifier: value.2.clone(),
            })?;
        let mut new_sprite = Sb3Target::new_sprite(target_name.to_string());
        let my_blocks_symbol_id = static_resolve_identifier!(context, [MY_BLOCKS_ISTRING]);
        let sprite_symbol_id =
            static_resolve_identifier!(context, [SPRITES_ISTRING, &value.2.value]);
        context.data_symbol_context.local_vars = sprite_symbol_id;
        context.data_symbol_context.local_lists = sprite_symbol_id;
        let mut costumes = Vec::new();
        let mut sounds = Vec::new();
        for asset in assets {
            match asset {
                TargetAttachment::Costume(costume, symbol_idx) => {
                    costumes.push((costume, symbol_idx))
                }
                TargetAttachment::Sound(sound, symbol_idx) => sounds.push((sound, symbol_idx)),
                TargetAttachment::Var(name, sb3_variable_declaration) => {
                    new_sprite.variables.insert(name, sb3_variable_declaration);
                }
                TargetAttachment::List(name, sb3_list_declaration) => {
                    new_sprite.lists.insert(name, sb3_list_declaration);
                }
                TargetAttachment::CustomBlock(name, custom_block) => {
                    context.symbol_table.new_child_symbol(
                        my_blocks_symbol_id,
                        name,
                        Some(Rc::new(custom_block)),
                        0,
                    );
                }
                TargetAttachment::Broadcast { name, id } => {
                    new_sprite.broadcasts.insert(id, name);
                }
            }
        }
        costumes.sort_by_key(|value| value.1);
        sounds.sort_by_key(|value| value.1);
        if costumes.is_empty() {
            emit_message_eager(
                context,
                GrazeSourceMessage::Warning(
                    GrazeSourceWarning::Specific(
                        GrazeSourceWarningKind::TargetWithoutCostume,
                        *value.5,
                    ),
                    None,
                ),
                GrazeMessageSetting::Warnings,
            );
        }
        new_sprite.costumes.reserve(costumes.len());
        new_sprite.sounds.reserve(sounds.len());
        for (costume, _) in costumes {
            new_sprite.costumes.push(costume);
        }
        for (sound, _) in sounds {
            new_sprite.sounds.push(sound);
        }
        new_sprite.layer_order =
            context.sb3.targets.len() + context.uninitialized_stage.is_some() as usize;
        let mut block_counter = IdCounter::new();
        let next_block_id = block_counter.get_new_id();
        context.block_counter = block_counter;
        context.current_block_id = next_block_id;
        context.current_sb3_target = Some(new_sprite);
        context.current_target_symbol_name = value.2.value.clone();
        context.current_target_configured = false;
        context.lint_context.costume_names.clear();
        context.lint_context.sound_names.clear();
        wrap_in_scope(context, |context| {
            let namespace = &context.symbol_table[sprite_symbol_id].namespace;
            let mut insert_symbols = Vec::with_capacity(namespace.len());
            let root_symbol_id = Default::default();
            for (key, symbol_id) in namespace {
                if context
                    .symbol_table
                    .get_child(root_symbol_id, key)
                    .is_some()
                {
                    continue;
                }
                insert_symbols.push((key.clone(), *symbol_id));
            }
            for (key, symbol_id) in insert_symbols {
                use_symbol_as(context, symbol_id, key, false);
            }
            default_visit_top_level_statement_sprite(self, value, context)
        })?;
        context
            .sb3
            .targets
            .push(if let Some(target) = context.current_sb3_target.take() {
                target
            } else {
                unreachable!() // A target was put here earlier in the function that should not be taken lower in the visitor without being put back
            });
        context.symbol_table[my_blocks_symbol_id].namespace.clear();
        Ok(())
    }

    fn visit_config_statement(
        &self,
        value: BorrowedConfigStatement,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        fn get_costume_number_from_name<F>(
            costumes: &[Sb3Costume],
            name: &str,
            predicate_for_random: F,
        ) -> Option<usize>
        where
            F: for<'a> FnOnce(&'a str) -> bool,
        {
            costumes
                .iter()
                .enumerate()
                .find(|(_, value)| value.name == name)
                .map(|value| value.0 + 1)
                .or_else(|| predicate_for_random(name).then(|| random_range(0..costumes.len())))
        }
        fn parse_costume_number_from_name(
            context: &mut GrazeSb3GeneratorContext,
            costumes: &[Sb3Costume],
            backdrop: &Literal,
        ) -> usize {
            let (num, is_nan) =
                JsPrimitive::from(Sb3PrimitiveOrBool::from(backdrop)).to_number_and_is_nan();
            if is_nan {
                emit_message_eager(
                    context,
                    GrazeSourceMessage::Warning(
                        GrazeSourceWarning::Specific(
                            GrazeSourceWarningKind::UnexpectedValueForNumber,
                            *backdrop.get_source_span(),
                        ),
                        None,
                    ),
                    GrazeMessageSetting::Warnings,
                );
            } else if !num.is_valid_i128() || num < 1.0 || num > costumes.len() as f64 {
                emit_message_eager(
                    context,
                    GrazeSourceMessage::Warning(
                        GrazeSourceWarning::Specific(
                            GrazeSourceWarningKind::InvalidCostumeNumber,
                            *backdrop.get_source_span(),
                        ),
                        None,
                    ),
                    GrazeMessageSetting::Warnings,
                );
            }
            if num.is_infinite() {
                return 0;
            }
            (num.round().clamp(1.0, costumes.len() as f64) - 1.0) as usize
        }
        if context.current_target_configured {
            emit_message_eager(
                context,
                GrazeSourceMessage::Warning(
                    GrazeSourceWarning::Specific(
                        GrazeSourceWarningKind::RepeatedTargetConfig,
                        *value.5,
                    ),
                    None,
                ),
                GrazeMessageSetting::Warnings,
            );
        }
        let is_stage = context
            .current_sb3_target
            .as_ref()
            .is_some_and(|value| value.is_stage);
        let mut data = get_data_from_dictionary(context, value.2, |key| {
            if let Some(new_key) = match key.as_str() {
                "costume" if is_stage => Some(literal!("backdrop")),
                "show" | "shown" if !is_stage => Some(literal!("visible")),
                "x" if !is_stage => Some(literal!("x_position")),
                "y" if !is_stage => Some(literal!("y_position")),
                _ => None,
            } {
                new_key
            } else {
                key
            }
        })?;
        let Some(mut target) = context.current_sb3_target.take() else {
            unreachable!() // The visitor should always guarantee there is a target when blocks are added
            // A statement can also add blocks so there is a target
            // The target is put back later
        };
        if is_stage {
            if let Some(backdrop) = extract_data_from_dictionary_value!(
                context,
                data.remove("backdrop"),
                Some((_, value)) => value.to_literal(),
                value => value
            ) {
                let costume_number = if let Literal::String(string, _) = &backdrop {
                    get_costume_number_from_name(&target.costumes, string, |value| {
                        matches!(value, "random backdrop" | "random costume")
                    })
                } else {
                    None
                };
                target.current_costume = costume_number.unwrap_or_else(|| {
                    parse_costume_number_from_name(context, &target.costumes, &backdrop)
                });
            }
            if let Some(volume) =
                extract_f64_entry_from_dictionary_data(context, &mut data, "volume")?
            {
                target.volume = volume;
            }
            if let Some(layer_order) =
                extract_f64_entry_from_dictionary_data(context, &mut data, "layer_order")?
            {
                target.layer_order = layer_order as usize;
            }
            if let Some(text_to_speech_language) = extract_data_from_dictionary_value!(
                context,
                data.remove("text_to_speech_language"),
                Some((_, value)) => value.to_literal(),
                value => value.get_non_empty().map(|value| value.get_string_value().to_string())
            ) {
                target.text_to_speech_language = text_to_speech_language;
            }
            if let Some(video_transparency) = extract_optional_f64_entry_from_dictionary_data(
                context,
                &mut data,
                "video_transparency",
            )? {
                target.video_transparency = video_transparency;
            }
            if let Some(video_state) = extract_data_from_dictionary_value!(
                context,
                data.remove("video_state"),
                Some((_, value)) => value.to_literal(),
                value => value
            ) {
                let source_span = *video_state.get_source_span();
                let video_state = video_state
                    .get_non_empty()
                    .map(|value| value.get_string_value().to_string());
                if let Some(video_state) = &video_state
                    && !matches!(video_state.as_str(), "on" | "off" | "on-flipped")
                {
                    emit_message_eager(
                        context,
                        GrazeSourceMessage::Warning(
                            GrazeSourceWarning::Specific(
                                GrazeSourceWarningKind::InvalidVideoStateValue,
                                source_span,
                            ),
                            None,
                        ),
                        GrazeMessageSetting::Warnings,
                    );
                }
                target.video_state = video_state;
            }
        } else {
            if let Some(costume) = extract_data_from_dictionary_value!(
                context,
                data.remove("costume"),
                Some((_, value)) => value.to_literal(),
                value => value
            ) {
                let costume_number = if let Literal::String(string, _) = &costume {
                    get_costume_number_from_name(&target.costumes, string, |value| {
                        matches!(value, "random costume")
                    })
                } else {
                    None
                };
                target.current_costume = costume_number.unwrap_or_else(|| {
                    parse_costume_number_from_name(context, &target.costumes, &costume)
                });
            }
            if let Some(x_position) =
                extract_optional_f64_entry_from_dictionary_data(context, &mut data, "x_position")?
            {
                target.x = x_position;
            }
            if let Some(y_position) =
                extract_optional_f64_entry_from_dictionary_data(context, &mut data, "y_position")?
            {
                target.y = y_position;
            }
            if let Some(direction) =
                extract_optional_f64_entry_from_dictionary_data(context, &mut data, "direction")?
            {
                target.direction = direction;
            }
            if let Some(size) =
                extract_optional_f64_entry_from_dictionary_data(context, &mut data, "size")?
            {
                target.size = size;
            }
            if let Some(volume) =
                extract_f64_entry_from_dictionary_data(context, &mut data, "volume")?
            {
                target.volume = volume;
            }
            if let Some(draggable) =
                extract_optional_bool_entry_from_dictionary_data(context, &mut data, "draggable")?
            {
                target.draggable = draggable;
            }
            if let Some(visible) =
                extract_optional_bool_entry_from_dictionary_data(context, &mut data, "visible")?
            {
                target.visible = visible;
            }
            if let Some(layer_order) =
                extract_f64_entry_from_dictionary_data(context, &mut data, "layer_order")?
            {
                target.layer_order = layer_order as usize;
            }
            if let Some(rotation_style) = extract_data_from_dictionary_value!(
                context,
                data.remove("rotation_style"),
                Some((_, value)) => value.to_literal(),
                value => value
            ) {
                let source_span = *rotation_style.get_source_span();
                let rotation_style = rotation_style
                    .get_non_empty()
                    .map(|value| value.get_string_value().to_string());
                if let Some(rotation_style) = &rotation_style
                    && !matches!(
                        rotation_style.as_str(),
                        "all around" | "left-right" | "don't rotate"
                    )
                {
                    emit_message_eager(
                        context,
                        GrazeSourceMessage::Warning(
                            GrazeSourceWarning::Specific(
                                GrazeSourceWarningKind::InvalidRotationStyleValue,
                                source_span,
                            ),
                            None,
                        ),
                        GrazeMessageSetting::Warnings,
                    );
                }
                target.rotation_style = rotation_style;
            }
        }
        context.current_sb3_target.replace(target);
        for (key, (source_span, _)) in data {
            emit_error!(
                GrazeSb3GeneratorError::UnknownDictionaryEntry { key, source_span },
                context
            );
        }
        context.current_target_configured = true;
        default_visit_config_statement(self, value, context)
    }

    fn visit_monitor_declaration(
        &self,
        value: BorrowedMonitorDeclaration,
        context: &mut GrazeSb3GeneratorContext,
    ) -> Result<(), GrazeSb3GeneratorError> {
        let mut data = get_data_from_dictionary(context, value.3, |key| {
            if let Some(new_key) = match key.as_str() {
                "show" | "shown" => Some(literal!("visible")),
                "x" => Some(literal!("x_position")),
                "y" => Some(literal!("y_position")),
                "discrete" => Some(literal!("is_discrete")),
                _ => None,
            } {
                new_key
            } else {
                key
            }
        })?;
        fn determine_monitor_kind(
            opcode: &str,
            fields: &HashMap<String, Sb3FieldValue>,
            sprite_name: Option<String>,
        ) -> MonitorKind {
            match (opcode, fields.iter().next()) {
                (
                    "data_variable",
                    Some((
                        field_key,
                        Sb3FieldValue::WithId {
                            value: Sb3Primitive::String(value),
                            id,
                        },
                    )),
                ) if fields.len() == 1 && field_key.as_str() == "VARIABLE" => {
                    MonitorKind::Variable {
                        id: id.clone(),
                        sprite_name,
                    }
                }
                (
                    "data_listcontents",
                    Some((
                        field_key,
                        Sb3FieldValue::WithId {
                            value: Sb3Primitive::String(value),
                            id,
                        },
                    )),
                ) if fields.len() == 1 && field_key.as_str() == "LIST" => MonitorKind::List {
                    id: id.clone(),
                    sprite_name,
                },
                _ => MonitorKind::Generic { sprite_name },
            }
        }

        enum MonitorKind {
            Variable {
                id: String,
                sprite_name: Option<String>,
            },
            List {
                id: String,
                sprite_name: Option<String>,
            },
            Generic {
                sprite_name: Option<String>,
            },
        }

        let (opcode, fields, kind) = match value.1 {
            cst::MonitorValue::Identifier(identifier) => {
                let symbol_id = get_symbol_id(context, identifier)?;
                let symbol = &context.symbol_table[symbol_id];
                let known_block = get_known_block(symbol, identifier)?.clone();
                let sprite_name = symbol.sprite_name.as_ref().map(ToString::to_string);
                let input = known_block.resolve_for_input(*identifier.get_source_span(), context);
                match input {
                    grazelang_types::KnownBlockInput::PrimitiveInput(
                        Sb3PrimitiveBlock::Variable {
                            name,
                            id,
                            x: _,
                            y: _,
                        },
                    ) => (
                        "data_variable".to_string(),
                        HashMap::from([(
                            "VARIABLE".to_string(),
                            Sb3FieldValue::Normal(Sb3Primitive::String(name.as_str().into())),
                        )]),
                        MonitorKind::Variable { id, sprite_name },
                    ),
                    grazelang_types::KnownBlockInput::PrimitiveInput(Sb3PrimitiveBlock::List {
                        name,
                        id,
                        x: _,
                        y: _,
                    }) => (
                        "data_listcontents".to_string(),
                        HashMap::from([(
                            "LIST".to_string(),
                            Sb3FieldValue::Normal(Sb3Primitive::String(name.as_str().into())),
                        )]),
                        MonitorKind::List { id, sprite_name },
                    ),
                    grazelang_types::KnownBlockInput::SimpleBlock(opcode, items) => {
                        let mut fields = HashMap::new();
                        let mut inputs = HashMap::new();
                        add_params(context, items.iter(), &mut inputs, &mut fields)?;
                        if !inputs.is_empty() {
                            emit_message_eager(
                                context,
                                GrazeSourceMessage::Warning(
                                    GrazeSourceWarning::Specific(
                                        GrazeSourceWarningKind::MonitorValueHasInputs,
                                        *identifier.get_source_span(),
                                    ),
                                    None,
                                ),
                                GrazeMessageSetting::Warnings,
                            );
                        }
                        let kind = determine_monitor_kind(opcode, &fields, sprite_name);
                        (opcode.to_string(), fields, kind)
                    }
                    _ => {
                        return Err(GrazeSb3GeneratorError::MonitorValueNotBlock {
                            source_span: *identifier.get_source_span(),
                        });
                    }
                }
            }
            cst::MonitorValue::Call(identifier, _, items, _, source_span) => {
                let symbol_id = get_symbol_id(context, identifier)?;
                let symbol = &context.symbol_table[symbol_id];
                let known_block = get_known_block(symbol, identifier)?.clone();
                let mut sprite_name = symbol.sprite_name.as_ref().map(ToString::to_string);
                let CallableKnownBlockSignature(opcode, params, known_params, _mutation) =
                    known_block.resolve_for_call_block(context).ok_or_else(|| {
                        GrazeSb3GeneratorError::IdentifierNotCallable {
                            identifier: identifier.clone(),
                        }
                    })?;
                let mut fields = HashMap::new();
                let mut inputs = HashMap::new();
                add_params(context, known_params.iter(), &mut inputs, &mut fields)?;
                if params.len() != items.len() {
                    return Err(GrazeSb3GeneratorError::IncorrectParamCount {
                        unexpected: items.len(),
                        expected: params.len(),
                        source_span: value.0.span_to(value.3),
                    });
                }
                for (param, (value, _)) in zip(params.iter(), items.iter()) {
                    let symbol_id = get_symbol_id(context, value)?;
                    let symbol = &context.symbol_table[symbol_id];
                    let known_block = get_known_block(symbol, value)?.clone();
                    if let Some(value) = symbol.sprite_name.as_ref() {
                        sprite_name.get_or_insert_with(|| value.to_string());
                    }
                    add_known_block_to_params(
                        context,
                        param,
                        &known_block,
                        *value.get_source_span(),
                        &mut inputs,
                        &mut fields,
                    )?;
                }
                if !inputs.is_empty() {
                    emit_message_eager(
                        context,
                        GrazeSourceMessage::Warning(
                            GrazeSourceWarning::Specific(
                                GrazeSourceWarningKind::MonitorValueHasInputs,
                                *source_span,
                            ),
                            None,
                        ),
                        GrazeMessageSetting::Warnings,
                    );
                }
                let kind = determine_monitor_kind(opcode, &fields, sprite_name);
                (opcode.to_string(), fields, kind)
            }
        };
        let mut monitor = match kind {
            MonitorKind::Variable { id, sprite_name } => Sb3Monitor {
                id,
                mode: Sb3MonitorMode::Default,
                opcode: "data_variable".to_string(),
                params: fields
                    .into_iter()
                    .map(|(key, value)| {
                        (
                            key,
                            match value {
                                Sb3FieldValue::Normal(value) => value,
                                Sb3FieldValue::WithId { value, id: _ } => value,
                            },
                        )
                    })
                    .collect(),
                sprite_name,
                value: Sb3MonitorValue::Primitive(Sb3PrimitiveOrBool::String("".into())),
                width: 0.0,
                height: 0.0,
                x: None,
                y: None,
                visible: true,
                slider_min: Some(0.0),
                slider_max: Some(0.0),
                is_discrete: Some(true),
            },
            MonitorKind::List { id, sprite_name } => Sb3Monitor {
                id,
                mode: Sb3MonitorMode::List,
                opcode: "data_listcontents".to_string(),
                params: fields
                    .into_iter()
                    .map(|(key, value)| {
                        (
                            key,
                            match value {
                                Sb3FieldValue::Normal(value) => value,
                                Sb3FieldValue::WithId { value, id: _ } => value,
                            },
                        )
                    })
                    .collect(),
                sprite_name,
                value: Sb3MonitorValue::List(Vec::new()),
                width: 0.0,
                height: 0.0,
                x: None,
                y: None,
                visible: true,
                slider_min: None,
                slider_max: None,
                is_discrete: None,
            },
            MonitorKind::Generic { sprite_name } => Sb3Monitor {
                id: generate_random_id_as_string(&mut context.rng),
                mode: Sb3MonitorMode::Default,
                opcode,
                params: fields
                    .into_iter()
                    .map(|(key, value)| {
                        (
                            key,
                            match value {
                                Sb3FieldValue::Normal(value) => value,
                                Sb3FieldValue::WithId { value, id: _ } => value,
                            },
                        )
                    })
                    .collect(),
                sprite_name,
                value: Sb3MonitorValue::Primitive(Sb3PrimitiveOrBool::String("".into())),
                width: 0.0,
                height: 0.0,
                x: None,
                y: None,
                visible: true,
                slider_min: Some(0.0),
                slider_max: Some(0.0),
                is_discrete: Some(true),
            },
        };
        if let Some(id) = extract_data_from_dictionary_value!(
            context,
            data.remove("id"),
            Some((_, value)) => value.to_literal(),
            value => value.get_string_value().to_string()
        ) {
            monitor.id = id;
        }
        if let Some(mode) = extract_data_from_dictionary_value!(
            context,
            data.remove("mode"),
            Some((_, value)) => value.to_literal(),
            value => value
        ) {
            monitor.mode = serde_json::from_str(&mode.get_json_string()).unwrap_or_else(|_| {
                emit_message_eager(
                    context,
                    GrazeSourceMessage::Warning(
                        GrazeSourceWarning::Specific(
                            GrazeSourceWarningKind::InvalidMonitorMode,
                            *mode.get_source_span(),
                        ),
                        None,
                    ),
                    GrazeMessageSetting::Warnings,
                );
                Default::default()
            });
            if monitor.mode == Sb3MonitorMode::List {
                if matches!(monitor.value, Sb3MonitorValue::Primitive(_)) {
                    monitor.value = Sb3MonitorValue::List(Default::default());
                }
            } else if !matches!(monitor.value, Sb3MonitorValue::Primitive(_)) {
                monitor.value = Sb3MonitorValue::Primitive("".into());
            }
        }
        if let Some(opcode) = extract_data_from_dictionary_value!(
            context,
            data.remove("opcode"),
            Some((_, value)) => value.to_literal(),
            value => value.get_string_value().to_string()
        ) {
            monitor.opcode = opcode;
        }
        if let Some(sprite_name) = extract_data_from_dictionary_value!(
            context,
            data.remove("sprite_name"),
            Some((_, value)) => value.to_literal(),
            value => value.get_non_empty().map(|value| value.get_string_value().to_string())
        ) {
            monitor.sprite_name = sprite_name;
        }
        if let Some(value) = extract_data_from_dictionary_value!(
            context,
            data.remove("value"),
            Some((_, value)) => value.to_literal_or_list(),
            value => value
        ) {
            match value {
                cst::DictionaryValueLiteralOrList::Literal(value) => {
                    if matches!(monitor.value, Sb3MonitorValue::List(..)) {
                        emit_message_eager(
                            context,
                            GrazeSourceMessage::Warning(
                                GrazeSourceWarning::Specific(
                                    GrazeSourceWarningKind::PrimitiveValueForListMonitor,
                                    *value.get_source_span(),
                                ),
                                None,
                            ),
                            GrazeMessageSetting::Warnings,
                        );
                    }
                    monitor.value = Sb3MonitorValue::Primitive(Sb3PrimitiveOrBool::from(&value));
                }
                cst::DictionaryValueLiteralOrList::List(items) => {
                    if matches!(monitor.value, Sb3MonitorValue::Primitive(..)) {
                        emit_message_eager(
                            context,
                            GrazeSourceMessage::Warning(
                                GrazeSourceWarning::Specific(
                                    GrazeSourceWarningKind::ListValueForPrimitiveMonitor,
                                    *items.get_source_span(),
                                ),
                                None,
                            ),
                            GrazeMessageSetting::Warnings,
                        );
                    }
                    monitor.value = Sb3MonitorValue::List(
                        items
                            .into_iter()
                            .map(|(value, _)| {
                                Ok(match value.to_literal() {
                                    Ok(value) => {
                                        let value = value;
                                        Sb3PrimitiveOrBool::from(&value)
                                    }
                                    Err(err) => {
                                        emit_error!(
                                            GrazeSb3GeneratorError::DictionaryTypeError {
                                                error: err
                                            },
                                            context
                                        );
                                        "".into()
                                    }
                                })
                            })
                            .collect::<Result<_, _>>()?,
                    );
                }
            }
        }
        if let Some(width) = extract_f64_entry_from_dictionary_data(context, &mut data, "width")? {
            monitor.width = width;
        }
        if let Some(height) = extract_f64_entry_from_dictionary_data(context, &mut data, "height")?
        {
            monitor.height = height;
        }
        if let Some(x_position) =
            extract_optional_f64_entry_from_dictionary_data(context, &mut data, "x_position")?
        {
            monitor.x = x_position;
        }
        if let Some(y_position) =
            extract_optional_f64_entry_from_dictionary_data(context, &mut data, "y_position")?
        {
            monitor.y = y_position;
        }
        if let (Some(_), None) | (None, Some(_)) = (monitor.x, monitor.y) {
            emit_message_eager(
                context,
                GrazeSourceMessage::Warning(
                    GrazeSourceWarning::Specific(
                        GrazeSourceWarningKind::SpecifiedMonitorPositionPartially,
                        *value.6,
                    ),
                    None,
                ),
                GrazeMessageSetting::Warnings,
            );
        }
        if let Some(visible) =
            extract_bool_entry_from_dictionary_data(context, &mut data, "visible")?
        {
            monitor.visible = visible;
        }
        if let Some(slider_min) =
            extract_optional_f64_entry_from_dictionary_data(context, &mut data, "slider_min")?
        {
            monitor.slider_min = slider_min;
        }
        if let Some(slider_max) =
            extract_optional_f64_entry_from_dictionary_data(context, &mut data, "slider_max")?
        {
            monitor.slider_max = slider_max;
        }
        if let Some(is_discrete) =
            extract_optional_bool_entry_from_dictionary_data(context, &mut data, "is_discrete")?
        {
            monitor.is_discrete = is_discrete;
        }
        context.sb3.monitors.push(monitor);
        for (key, (source_span, _)) in data {
            emit_error!(
                GrazeSb3GeneratorError::UnknownDictionaryEntry { key, source_span },
                context
            );
        }
        default_visit_monitor_declaration(self, value, context)
    }
}

// TODO: Reduce potential panics
//  - [ ] Reduce unwraps (84/139)
//  - [ ] Add comments for `unreachable!` (46/67)
// Issue: #144

// TODO: Break down large files into smaller ones
//  - [ ] crate::codegen::core
//  - [ ] crate::parser::core
//  - [ ] crate::detranspiler::core
//  - [ ] crate::detranspiler::special_blocks
// Issue: #149

// TODO: Add documentation
// Issue: #148

// TODO: Add tests
// Issue: #147

// TODO: Use special visitor for codegen
// The visitor should return parameters instead of pushing them onto a stack.
// This would reduce the potential for bugs because of rust's type and memory safety.
// Issue: #150
