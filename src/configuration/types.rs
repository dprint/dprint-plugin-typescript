use std::sync::Arc;
use std::sync::OnceLock;

use dprint_core::configuration::*;
use dprint_core::generate_str_to_from;
use serde::Deserialize;
use serde::Serialize;
use std::collections::BTreeMap;

use crate::generation::imports::resolved::ResolvedGroups;
use crate::generation::imports::resolved::compile_import_groups;

#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum PreferHanging {
  /// Always prefer multi-line indentation
  Never,
  /// Prefer hanging indentation for sequences with only a single item, but if there are multiple
  /// items then use multi-line indentation
  OnlySingleItem,
  /// Always prefer hanging indentation
  Always,
}

generate_str_to_from![PreferHanging, [Never, "never"], [OnlySingleItem, "onlySingleItem"], [Always, "always"]];

/// Semi colon possibilities.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum Semicolons {
  /// Always uses semi-colons where applicable.
  Always,
  /// Prefers to use semi-colons, but doesn't add one in certain scenarios
  /// such as for the last member of a single-line type literal.
  Prefer,
  /// Uses automatic semi-colon insertion. Only adds a semi-colon at the start
  /// of some expression statements when necessary.
  Asi,
}

impl Semicolons {
  /// Gets if this option is "Always" or "Prefer".
  pub(crate) fn is_true(&self) -> bool {
    match self {
      Semicolons::Always | Semicolons::Prefer => true,
      Semicolons::Asi => false,
    }
  }
}

generate_str_to_from![Semicolons, [Always, "always"], [Prefer, "prefer"], [Asi, "asi"]];

/// Trailing comma possibilities.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum TrailingCommas {
  /// Trailing commas should not be used.
  Never,
  /// Trailing commas should always be used.
  Always,
  /// Trailing commas should only be used in multi-line scenarios.
  OnlyMultiLine,
}

generate_str_to_from![TrailingCommas, [Always, "always"], [Never, "never"], [OnlyMultiLine, "onlyMultiLine"]];

/// Force multilines possibilities.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum ForceMultiLine {
  /// Multiline imports/exports should not be forced.
  Never,
  /// Always force multiline imports/exports.
  Always,
  /// Mulitline imports/exports should be forced only when importing/exporting multiple items.
  WhenMultiple,
}

generate_str_to_from![ForceMultiLine, [Always, "always"], [Never, "never"], [WhenMultiple, "whenMultiple"]];

/// Where to place the opening brace.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum BracePosition {
  /// Maintains the brace being on the next line or the same line.
  Maintain,
  /// Forces the brace to be on the same line.
  SameLine,
  /// Forces the brace to be on the next line.
  NextLine,
  /// Forces the brace to be on the next line if the same line is hanging, but otherwise uses the same line.
  SameLineUnlessHanging,
}

generate_str_to_from![
  BracePosition,
  [Maintain, "maintain"],
  [SameLine, "sameLine"],
  [NextLine, "nextLine"],
  [SameLineUnlessHanging, "sameLineUnlessHanging"]
];

/// How to space members.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum MemberSpacing {
  /// Maintains whether a newline or blankline is used.
  Maintain,
  /// Forces a new line between members.
  #[serde(rename = "newLine")]
  NewLine,
  /// Forces a blank line between members.
  #[serde(rename = "blankLine")]
  BlankLine,
}

generate_str_to_from![MemberSpacing, [Maintain, "maintain"], [BlankLine, "blankLine"], [NewLine, "newLine"]];

/// Whether to keep blank lines at the start and end of a block.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum BlockPadding {
  /// Removes the blank lines at the start and end of a block.
  Remove,
  /// Maintains the blank lines at the start and end of a block.
  Maintain,
  /// Forces a blank line at the start and end of a block that isn't empty.
  Always,
}

generate_str_to_from![BlockPadding, [Remove, "remove"], [Maintain, "maintain"], [Always, "always"]];

/// Whether to keep a function body that's written on one line on one line.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum SingleLineBody {
  /// Puts the statements of a body on their own lines.
  Never,
  /// Maintains a body written on one line when it fits.
  Maintain,
}

generate_str_to_from![SingleLineBody, [Never, "never"], [Maintain, "maintain"]];

/// Where to place the next control flow within a control flow statement.
#[derive(Debug, Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum NextControlFlowPosition {
  /// Maintains the next control flow being on the next line or the same line.
  Maintain,
  /// Forces the next control flow to be on the same line.
  SameLine,
  /// Forces the next control flow to be on the next line.
  NextLine,
}

generate_str_to_from![NextControlFlowPosition, [Maintain, "maintain"], [SameLine, "sameLine"], [NextLine, "nextLine"]];

/// Where to place the operator for expressions that span multiple lines.
#[derive(Debug, Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum OperatorPosition {
  /// Maintains the operator being on the next line or the same line.
  Maintain,
  /// Forces the operator to be on the same line.
  SameLine,
  /// Forces the operator to be on the next line.
  NextLine,
}

generate_str_to_from![OperatorPosition, [Maintain, "maintain"], [SameLine, "sameLine"], [NextLine, "nextLine"]];

/// Where to place a node that could be on the same line or next line.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum SameOrNextLinePosition {
  /// Maintains the position of the expression.
  Maintain,
  /// Forces the whole statement to be on one line.
  SameLine,
  /// Forces the expression to be on the next line.
  NextLine,
}

generate_str_to_from![SameOrNextLinePosition, [Maintain, "maintain"], [SameLine, "sameLine"], [NextLine, "nextLine"]];

/// If braces should be used or not in certain scenarios.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum UseBraces {
  /// Uses braces if they're used. Doesn't use braces if they're not used.
  Maintain,
  /// Uses braces when the body is on a different line.
  WhenNotSingleLine,
  /// Forces the use of braces. Will add them if they aren't used.
  Always,
  /// Forces no braces when the header is one line and body is one line. Otherwise forces braces.
  PreferNone,
}

generate_str_to_from![
  UseBraces,
  [Maintain, "maintain"],
  [WhenNotSingleLine, "whenNotSingleLine"],
  [Always, "always"],
  [PreferNone, "preferNone"]
];

/// Whether to use parentheses around a single parameter in an arrow function.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum UseParentheses {
  /// Maintains the current state of the parentheses.
  Maintain,
  /// Forces parentheses.
  Force,
  /// Prefers not using parentheses when possible.
  PreferNone,
}

generate_str_to_from![UseParentheses, [Maintain, "maintain"], [Force, "force"], [PreferNone, "preferNone"]];

/// How to decide to use single or double quotes.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum QuoteStyle {
  /// Always use double quotes.
  AlwaysDouble,
  /// Always use single quotes.
  AlwaysSingle,
  /// Prefer using double quotes except in scenarios where the string
  /// contains more double quotes than single quotes.
  PreferDouble,
  /// Prefer using single quotes except in scenarios where the string
  /// contains more single quotes than double quotes.
  PreferSingle,
}

impl QuoteStyle {
  /// Gets the associated JSX quote style.
  pub fn to_jsx_quote_style(&self) -> JsxQuoteStyle {
    match self {
      QuoteStyle::AlwaysDouble | QuoteStyle::PreferDouble => JsxQuoteStyle::PreferDouble,
      QuoteStyle::AlwaysSingle | QuoteStyle::PreferSingle => JsxQuoteStyle::PreferSingle,
    }
  }
}

generate_str_to_from![
  QuoteStyle,
  [AlwaysDouble, "alwaysDouble"],
  [AlwaysSingle, "alwaysSingle"],
  [PreferDouble, "preferDouble"],
  [PreferSingle, "preferSingle"]
];

/// Whether to use single or double quotes for JSX attributes.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum JsxQuoteStyle {
  /// Prefer using double quotes except in scenarios where the string
  /// contains more double quotes than single quotes.
  PreferDouble,
  /// Prefer using single quotes except in scenarios where the string
  /// contains more single quotes than double quotes.
  PreferSingle,
}

generate_str_to_from![JsxQuoteStyle, [PreferDouble, "preferDouble"], [PreferSingle, "preferSingle"]];

/// Behaviour to use for quotes on property names.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum QuoteProps {
  /// Remove unnecessary quotes around property names.
  AsNeeded,
  /// Same as `AsNeeded`, but if one property requires quotes then quote them all.
  Consistent,
  /// Preserve quotes around property names.
  Preserve,
}

generate_str_to_from![QuoteProps, [AsNeeded, "asNeeded"], [Consistent, "consistent"], [Preserve, "preserve"]];

/// Whether to surround a JSX element or fragment with parentheses
/// when it's the top JSX node and it spans multiple lines.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum JsxMultiLineParens {
  /// Never wrap JSX with parentheses and remove existing ones, except when
  /// they have comments or are needed (ex. `(<div />).props`).
  Never,
  /// Prefer wrapping with parentheses in most scenarios, except in function
  /// arguments and JSX attributes.
  Prefer,
  /// Always wrap JSX with parentheses if it spans multiple lines.
  Always,
}

generate_str_to_from![JsxMultiLineParens, [Never, "never"], [Prefer, "prefer"], [Always, "always"]];

/// How to sort JSX class attribute values.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum JsxClassNamesSortOrder {
  /// Maintains the current class name ordering.
  Maintain,
  /// Sorts class names using Tailwind CSS ordering.
  Tailwind,
}

generate_str_to_from![JsxClassNamesSortOrder, [Maintain, "maintain"], [Tailwind, "tailwind"]];

/// How to sort JSX class attribute values along with what's known about the project's classes.
#[derive(Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct JsxClassNamesSortConfig {
  /// How to sort the class names.
  pub kind: JsxClassNamesSortOrder,
  /// Leading function or tag identifiers whose string arguments and template literals
  /// should be sorted as class names.
  pub functions: Vec<String>,
  /// Attributes whose values should be sorted as class names in addition to `class` and `className`.
  pub attributes: Vec<String>,
  /// Whether to keep the whitespace between class names as is when sorting them.
  pub preserve_whitespace: bool,
  /// Whether to keep duplicate class names when sorting them.
  pub preserve_duplicates: bool,
  /// The prefix the project's Tailwind classes have (ex. `tw` when classes look like `tw:flex`).
  pub prefix: Option<String>,
  /// The theme variables the project adds to Tailwind's default theme and their
  /// values (ex. `--breakpoint-3xl` and `120rem`), which is what's in `@theme` in its CSS.
  pub theme: BTreeMap<String, String>,
  /// The names of the project's custom variants in the order they're defined,
  /// which is what it has an `@custom-variant` for in its CSS.
  pub variants: Vec<String>,
  /// The names of the project's custom utilities (ex. `btn` or `tab-*` for one that has a value)
  /// along with the CSS properties each sets, which is what it has an `@utility` for in its CSS.
  pub utilities: BTreeMap<String, Vec<String>>,
}

impl Default for JsxClassNamesSortConfig {
  fn default() -> Self {
    JsxClassNamesSortOrder::Maintain.into()
  }
}

impl From<JsxClassNamesSortOrder> for JsxClassNamesSortConfig {
  fn from(kind: JsxClassNamesSortOrder) -> Self {
    Self {
      kind,
      functions: Vec::new(),
      attributes: Vec::new(),
      preserve_whitespace: false,
      preserve_duplicates: false,
      prefix: None,
      theme: BTreeMap::new(),
      variants: Vec::new(),
      utilities: BTreeMap::new(),
    }
  }
}

/// Whether to use semi-colons or commas.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum SemicolonOrComma {
  /// Use semi colons (default).
  #[serde(alias = "semiColon")]
  Semicolon,
  /// Use commas.
  Comma,
}

// implemented manually instead of with `generate_str_to_from!` so that `semiColon` is also accepted
impl std::str::FromStr for SemicolonOrComma {
  type Err = ParseConfigurationError;

  fn from_str(s: &str) -> Result<Self, Self::Err> {
    match s {
      "semicolon" | "semiColon" => Ok(SemicolonOrComma::Semicolon),
      "comma" => Ok(SemicolonOrComma::Comma),
      _ => Err(ParseConfigurationError(String::from(s))),
    }
  }
}

impl std::fmt::Display for SemicolonOrComma {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    match self {
      SemicolonOrComma::Semicolon => write!(f, "semicolon"),
      SemicolonOrComma::Comma => write!(f, "comma"),
    }
  }
}

/// The kind of sort ordering to use.
#[derive(Clone, PartialEq, Copy, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum SortOrder {
  /// Maintains the current ordering.
  Maintain,
  /// Alphabetically and case sensitive.
  CaseSensitive,
  /// Alphabetically and case insensitive.
  CaseInsensitive,
}

generate_str_to_from![
  SortOrder,
  [Maintain, "maintain"],
  [CaseSensitive, "caseSensitive"],
  [CaseInsensitive, "caseInsensitive"]
];

/// Where type-only named imports and exports are sorted relative to the others.
#[derive(Copy, Clone, PartialEq, Serialize, Deserialize, Default)]
#[serde(rename_all = "camelCase")]
pub enum NamedTypeImportsExportsOrder {
  /// Puts type-only named imports and exports first.
  First,
  /// Puts type-only named imports and exports last.
  Last,
  /// Sorts type-only named imports and exports inline with the others.
  #[default]
  Inline,
}

generate_str_to_from![NamedTypeImportsExportsOrder, [First, "first"], [Last, "last"], [Inline, "inline"]];

/// How type-only imports are classified by `module.importGroups`.
#[derive(Clone, Copy, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum TypeImportsMode {
  /// Type-only imports form a distinct implicit category `type`.
  Separate,
  /// Type-only imports are classified by source path like value imports.
  Interleave,
}

generate_str_to_from![TypeImportsMode, [Separate, "separate"], [Interleave, "interleave"]];

/// How blank lines are handled between imports when `module.importGroups` is
/// enabled. Mirrors ESLint `import/order`'s `newlines-between`.
#[derive(Clone, Copy, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum NewlinesBetween {
  /// Exactly one blank line between groups, none inside a group.
  Always,
  /// One blank line between groups; blank lines inside a group are kept.
  AlwaysAndInsideGroups,
  /// No blank lines anywhere in the import block.
  Never,
  /// Blank lines are neither added nor removed.
  Ignore,
}

generate_str_to_from![
  NewlinesBetween,
  [Always, "always"],
  [AlwaysAndInsideGroups, "alwaysAndInsideGroups"],
  [Never, "never"],
  [Ignore, "ignore"]
];

/// Built-in category strings allowed in `module.importGroups[].match`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum BuiltinCategory {
  Builtin,
  External,
  Parent,
  Sibling,
  Index,
  Type,
  Unknown,
}

generate_str_to_from![
  BuiltinCategory,
  [Builtin, "builtin"],
  [External, "external"],
  [Parent, "parent"],
  [Sibling, "sibling"],
  [Index, "index"],
  [Type, "type"],
  [Unknown, "unknown"]
];

/// A single matcher inside a group's `match` value.
#[derive(Clone, Serialize, Deserialize)]
#[serde(untagged)]
pub enum ImportMatcher {
  Category(BuiltinCategory),
  /// Raw glob pattern string. Compiled lazily by resolve_config into a globset.
  Pattern {
    pattern: String,
  },
}

/// Either a single matcher or a list (list = merged into one group).
#[derive(Clone, Serialize, Deserialize)]
#[serde(untagged)]
pub enum ImportGroupMatch {
  Single(ImportMatcher),
  Multiple(Vec<ImportMatcher>),
}

/// One resolved import group, in user-listed order.
#[derive(Clone, Serialize, Deserialize)]
pub struct ImportGroup {
  #[serde(rename = "match")]
  pub matchers: ImportGroupMatch,
}

/// Holds `module.importGroups` in the form the formatter matches against.
///
/// Compiling it means building a glob set, which is expensive enough that
/// doing it per file shows up in a profile, so it happens once per resolved
/// configuration and is shared from there. Not part of the serialized
/// configuration — it is derived from `module.importGroups`.
#[derive(Clone, Default)]
pub struct ImportGroupsCache(Arc<OnceLock<Option<ResolvedGroups>>>);

impl ImportGroupsCache {
  pub(crate) fn set(&self, groups: Option<ResolvedGroups>) {
    let _ = self.0.set(groups);
  }

  /// Compiles on first use, in case this configuration was built without
  /// going through `resolve_config`.
  pub(crate) fn get_or_compile(&self, config: &Configuration) -> Option<&ResolvedGroups> {
    self.0.get_or_init(|| compile_import_groups(config).0).as_ref()
  }
}

#[derive(Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Configuration {
  pub indent_width: u8,
  pub line_width: u32,
  pub use_tabs: bool,
  pub new_line_kind: NewLineKind,
  pub quote_style: QuoteStyle,
  pub quote_props: QuoteProps,
  pub semicolons: Semicolons,
  pub file_indent_level: u32,
  pub max_blank_lines: u32,
  pub align_assignments: bool,
  /* situational */
  #[serde(rename = "arguments.linePerArgument")]
  pub arguments_line_per_argument: bool,
  #[serde(rename = "arrayExpression.linePerElement")]
  pub array_expression_line_per_element: bool,
  #[serde(rename = "arrowFunction.useParentheses")]
  pub arrow_function_use_parentheses: UseParentheses,
  #[serde(rename = "binaryExpression.linePerExpression")]
  pub binary_expression_line_per_expression: bool,
  #[serde(rename = "conditionalExpression.linePerExpression")]
  pub conditional_expression_line_per_expression: bool,
  #[serde(rename = "conditionalType.linePerExpression")]
  pub conditional_type_line_per_expression: bool,
  #[serde(rename = "decorators.position")]
  pub decorators_position: SameOrNextLinePosition,
  #[serde(rename = "jsx.quoteStyle")]
  pub jsx_quote_style: JsxQuoteStyle,
  #[serde(rename = "jsx.multiLineParens")]
  pub jsx_multi_line_parens: JsxMultiLineParens,
  #[serde(rename = "jsx.sortClassNames")]
  pub jsx_sort_class_names: JsxClassNamesSortConfig,
  #[serde(rename = "jsx.forceNewLinesSurroundingContent")]
  pub jsx_force_new_lines_surrounding_content: bool,
  #[serde(rename = "jsxOpeningElement.bracketPosition")]
  pub jsx_opening_element_bracket_position: SameOrNextLinePosition,
  #[serde(rename = "jsxSelfClosingElement.bracketPosition")]
  pub jsx_self_closing_element_bracket_position: SameOrNextLinePosition,
  #[serde(rename = "memberExpression.linePerExpression")]
  pub member_expression_line_per_expression: bool,
  #[serde(rename = "parameters.linePerParameter")]
  pub parameters_line_per_parameter: bool,
  #[serde(rename = "typeLiteral.separatorKind.singleLine")]
  pub type_literal_separator_kind_single_line: SemicolonOrComma,
  #[serde(rename = "typeLiteral.separatorKind.multiLine")]
  pub type_literal_separator_kind_multi_line: SemicolonOrComma,
  #[serde(rename = "taggedTemplate.formatEmbedded")]
  pub tagged_template_format_embedded: bool,
  /// Whether a template whose embedded text fails to format is a formatting error.
  #[serde(rename = "taggedTemplate.reportEmbeddedErrors")]
  pub tagged_template_report_embedded_errors: bool,
  /// Map of a tagged template's tag to the file extension of the language its text is formatted as.
  #[serde(rename = "taggedTemplate.embeddedLanguages")]
  pub tagged_template_embedded_languages: BTreeMap<String, String>,
  /* sorting */
  #[serde(rename = "module.sortImportDeclarations")]
  pub module_sort_import_declarations: SortOrder,
  #[serde(rename = "module.blankLinesAfterImports")]
  pub module_blank_lines_after_imports: Option<u32>,
  #[serde(rename = "module.sortExportDeclarations")]
  pub module_sort_export_declarations: SortOrder,
  #[serde(rename = "importDeclaration.sortNamedImports")]
  pub import_declaration_sort_named_imports: SortOrder,
  #[serde(rename = "importDeclaration.sortTypeOnlyImports")]
  pub import_declaration_sort_type_only_imports: NamedTypeImportsExportsOrder,
  #[serde(rename = "exportDeclaration.sortNamedExports")]
  pub export_declaration_sort_named_exports: SortOrder,
  #[serde(rename = "exportDeclaration.sortTypeOnlyExports")]
  pub export_declaration_sort_type_only_exports: NamedTypeImportsExportsOrder,
  #[serde(rename = "module.importGroups", default, skip_serializing_if = "Vec::is_empty")]
  pub module_import_groups: Vec<ImportGroup>,
  #[serde(rename = "module.typeImports", default = "default_type_imports_mode")]
  pub module_type_imports: TypeImportsMode,
  #[serde(rename = "module.importGroupsNewlinesBetween", default = "default_newlines_between")]
  pub module_import_groups_newlines_between: NewlinesBetween,
  #[serde(skip)]
  pub module_import_groups_cache: ImportGroupsCache,
  /* ignore comments */
  pub ignore_node_comment_text: String,
  pub ignore_file_comment_text: String,
  /* brace position */
  #[serde(rename = "arrowFunction.bracePosition")]
  pub arrow_function_brace_position: BracePosition,
  #[serde(rename = "classDeclaration.bracePosition")]
  pub class_declaration_brace_position: BracePosition,
  #[serde(rename = "classExpression.bracePosition")]
  pub class_expression_brace_position: BracePosition,
  #[serde(rename = "constructor.bracePosition")]
  pub constructor_brace_position: BracePosition,
  #[serde(rename = "doWhileStatement.bracePosition")]
  pub do_while_statement_brace_position: BracePosition,
  #[serde(rename = "enumDeclaration.bracePosition")]
  pub enum_declaration_brace_position: BracePosition,
  #[serde(rename = "getAccessor.bracePosition")]
  pub get_accessor_brace_position: BracePosition,
  #[serde(rename = "ifStatement.bracePosition")]
  pub if_statement_brace_position: BracePosition,
  #[serde(rename = "interfaceDeclaration.bracePosition")]
  pub interface_declaration_brace_position: BracePosition,
  #[serde(rename = "forStatement.bracePosition")]
  pub for_statement_brace_position: BracePosition,
  #[serde(rename = "forInStatement.bracePosition")]
  pub for_in_statement_brace_position: BracePosition,
  #[serde(rename = "forOfStatement.bracePosition")]
  pub for_of_statement_brace_position: BracePosition,
  #[serde(rename = "functionDeclaration.bracePosition")]
  pub function_declaration_brace_position: BracePosition,
  #[serde(rename = "functionExpression.bracePosition")]
  pub function_expression_brace_position: BracePosition,
  #[serde(rename = "method.bracePosition")]
  pub method_brace_position: BracePosition,
  #[serde(rename = "moduleDeclaration.bracePosition")]
  pub module_declaration_brace_position: BracePosition,
  #[serde(rename = "setAccessor.bracePosition")]
  pub set_accessor_brace_position: BracePosition,
  #[serde(rename = "staticBlock.bracePosition")]
  pub static_block_brace_position: BracePosition,
  #[serde(rename = "switchCase.bracePosition")]
  pub switch_case_brace_position: BracePosition,
  #[serde(rename = "switchStatement.bracePosition")]
  pub switch_statement_brace_position: BracePosition,
  #[serde(rename = "tryStatement.bracePosition")]
  pub try_statement_brace_position: BracePosition,
  #[serde(rename = "whileStatement.bracePosition")]
  pub while_statement_brace_position: BracePosition,
  #[serde(rename = "withStatement.bracePosition")]
  pub with_statement_brace_position: BracePosition,
  /* prefer hanging */
  #[serde(rename = "arguments.preferHanging")]
  pub arguments_prefer_hanging: PreferHanging,
  #[serde(rename = "arrayExpression.preferHanging")]
  pub array_expression_prefer_hanging: PreferHanging,
  #[serde(rename = "arrayPattern.preferHanging")]
  pub array_pattern_prefer_hanging: bool,
  #[serde(rename = "doWhileStatement.preferHanging")]
  pub do_while_statement_prefer_hanging: bool,
  #[serde(rename = "exportDeclaration.preferHanging")]
  pub export_declaration_prefer_hanging: bool,
  #[serde(rename = "extendsClause.preferHanging")]
  pub extends_clause_prefer_hanging: bool,
  #[serde(rename = "forStatement.preferHanging")]
  pub for_statement_prefer_hanging: bool,
  #[serde(rename = "forInStatement.preferHanging")]
  pub for_in_statement_prefer_hanging: bool,
  #[serde(rename = "forOfStatement.preferHanging")]
  pub for_of_statement_prefer_hanging: bool,
  #[serde(rename = "ifStatement.preferHanging")]
  pub if_statement_prefer_hanging: bool,
  #[serde(rename = "implementsClause.preferHanging")]
  pub implements_clause_prefer_hanging: bool,
  #[serde(rename = "importDeclaration.preferHanging")]
  pub import_declaration_prefer_hanging: bool,
  #[serde(rename = "jsxAttributes.preferHanging")]
  pub jsx_attributes_prefer_hanging: bool,
  #[serde(rename = "objectExpression.preferHanging")]
  pub object_expression_prefer_hanging: bool,
  #[serde(rename = "objectPattern.preferHanging")]
  pub object_pattern_prefer_hanging: bool,
  #[serde(rename = "parameters.preferHanging")]
  pub parameters_prefer_hanging: PreferHanging,
  #[serde(rename = "sequenceExpression.preferHanging")]
  pub sequence_expression_prefer_hanging: bool,
  #[serde(rename = "switchStatement.preferHanging")]
  pub switch_statement_prefer_hanging: bool,
  #[serde(rename = "tupleType.preferHanging")]
  pub tuple_type_prefer_hanging: PreferHanging,
  #[serde(rename = "typeLiteral.preferHanging")]
  pub type_literal_prefer_hanging: bool,
  #[serde(rename = "typeParameters.preferHanging")]
  pub type_parameters_prefer_hanging: PreferHanging,
  #[serde(rename = "unionAndIntersectionType.preferHanging")]
  pub union_and_intersection_type_prefer_hanging: bool,
  #[serde(rename = "variableStatement.preferHanging")]
  pub variable_statement_prefer_hanging: bool,
  #[serde(rename = "whileStatement.preferHanging")]
  pub while_statement_prefer_hanging: bool,
  /* situational indentation */
  #[serde(rename = "conditionalExpression.indentBranchContent")]
  pub conditional_expression_indent_branch_content: bool,
  #[serde(rename = "conditionalExpression.useNestedIndentation")]
  pub conditional_expression_use_nested_indentation: bool,
  #[serde(rename = "conditionalType.useNestedIndentation")]
  pub conditional_type_use_nested_indentation: bool,
  #[serde(rename = "withStatement.preferHanging")]
  pub with_statement_prefer_hanging: bool,
  /* member spacing */
  #[serde(rename = "classDeclaration.memberSpacing")]
  pub class_declaration_member_spacing: MemberSpacing,
  #[serde(rename = "classExpression.memberSpacing")]
  pub class_expression_member_spacing: MemberSpacing,
  #[serde(rename = "enumDeclaration.memberSpacing")]
  pub enum_declaration_member_spacing: MemberSpacing,
  #[serde(rename = "interfaceDeclaration.memberSpacing")]
  pub interface_declaration_member_spacing: MemberSpacing,
  #[serde(rename = "typeLiteral.memberSpacing")]
  pub type_literal_member_spacing: MemberSpacing,
  /* single line body */
  #[serde(rename = "singleLineBody")]
  pub single_line_body: SingleLineBody,
  #[serde(rename = "arrowFunction.singleLineBody")]
  pub arrow_function_single_line_body: SingleLineBody,
  #[serde(rename = "constructor.singleLineBody")]
  pub constructor_single_line_body: SingleLineBody,
  #[serde(rename = "functionDeclaration.singleLineBody")]
  pub function_declaration_single_line_body: SingleLineBody,
  #[serde(rename = "functionExpression.singleLineBody")]
  pub function_expression_single_line_body: SingleLineBody,
  #[serde(rename = "getAccessor.singleLineBody")]
  pub get_accessor_single_line_body: SingleLineBody,
  #[serde(rename = "method.singleLineBody")]
  pub method_single_line_body: SingleLineBody,
  #[serde(rename = "setAccessor.singleLineBody")]
  pub set_accessor_single_line_body: SingleLineBody,
  /* block padding */
  #[serde(rename = "blockPadding")]
  pub block_padding: BlockPadding,
  #[serde(rename = "classDeclaration.blockPadding")]
  pub class_declaration_block_padding: BlockPadding,
  #[serde(rename = "classExpression.blockPadding")]
  pub class_expression_block_padding: BlockPadding,
  #[serde(rename = "enumDeclaration.blockPadding")]
  pub enum_declaration_block_padding: BlockPadding,
  #[serde(rename = "interfaceDeclaration.blockPadding")]
  pub interface_declaration_block_padding: BlockPadding,
  #[serde(rename = "moduleDeclaration.blockPadding")]
  pub module_declaration_block_padding: BlockPadding,
  #[serde(rename = "arrowFunction.blockPadding")]
  pub arrow_function_block_padding: BlockPadding,
  #[serde(rename = "constructor.blockPadding")]
  pub constructor_block_padding: BlockPadding,
  #[serde(rename = "doWhileStatement.blockPadding")]
  pub do_while_statement_block_padding: BlockPadding,
  #[serde(rename = "forInStatement.blockPadding")]
  pub for_in_statement_block_padding: BlockPadding,
  #[serde(rename = "forOfStatement.blockPadding")]
  pub for_of_statement_block_padding: BlockPadding,
  #[serde(rename = "forStatement.blockPadding")]
  pub for_statement_block_padding: BlockPadding,
  #[serde(rename = "functionDeclaration.blockPadding")]
  pub function_declaration_block_padding: BlockPadding,
  #[serde(rename = "functionExpression.blockPadding")]
  pub function_expression_block_padding: BlockPadding,
  #[serde(rename = "getAccessor.blockPadding")]
  pub get_accessor_block_padding: BlockPadding,
  #[serde(rename = "ifStatement.blockPadding")]
  pub if_statement_block_padding: BlockPadding,
  #[serde(rename = "method.blockPadding")]
  pub method_block_padding: BlockPadding,
  #[serde(rename = "setAccessor.blockPadding")]
  pub set_accessor_block_padding: BlockPadding,
  #[serde(rename = "staticBlock.blockPadding")]
  pub static_block_block_padding: BlockPadding,
  #[serde(rename = "switchCase.blockPadding")]
  pub switch_case_block_padding: BlockPadding,
  #[serde(rename = "switchStatement.blockPadding")]
  pub switch_statement_block_padding: BlockPadding,
  #[serde(rename = "tryStatement.blockPadding")]
  pub try_statement_block_padding: BlockPadding,
  #[serde(rename = "whileStatement.blockPadding")]
  pub while_statement_block_padding: BlockPadding,
  #[serde(rename = "withStatement.blockPadding")]
  pub with_statement_block_padding: BlockPadding,
  /* next control flow position */
  #[serde(rename = "ifStatement.nextControlFlowPosition")]
  pub if_statement_next_control_flow_position: NextControlFlowPosition,
  #[serde(rename = "tryStatement.nextControlFlowPosition")]
  pub try_statement_next_control_flow_position: NextControlFlowPosition,
  #[serde(rename = "doWhileStatement.nextControlFlowPosition")]
  pub do_while_statement_next_control_flow_position: NextControlFlowPosition,
  /* operator position */
  #[serde(rename = "binaryExpression.operatorPosition")]
  pub binary_expression_operator_position: OperatorPosition,
  #[serde(rename = "conditionalExpression.operatorPosition")]
  pub conditional_expression_operator_position: OperatorPosition,
  #[serde(rename = "conditionalType.operatorPosition")]
  pub conditional_type_operator_position: OperatorPosition,
  #[serde(rename = "unionAndIntersectionType.operatorPosition")]
  pub union_and_intersection_type_operator_position: OperatorPosition,
  /* single body position */
  #[serde(rename = "ifStatement.singleBodyPosition")]
  pub if_statement_single_body_position: SameOrNextLinePosition,
  #[serde(rename = "forStatement.singleBodyPosition")]
  pub for_statement_single_body_position: SameOrNextLinePosition,
  #[serde(rename = "forInStatement.singleBodyPosition")]
  pub for_in_statement_single_body_position: SameOrNextLinePosition,
  #[serde(rename = "forOfStatement.singleBodyPosition")]
  pub for_of_statement_single_body_position: SameOrNextLinePosition,
  #[serde(rename = "whileStatement.singleBodyPosition")]
  pub while_statement_single_body_position: SameOrNextLinePosition,
  #[serde(rename = "withStatement.singleBodyPosition")]
  pub with_statement_single_body_position: SameOrNextLinePosition,
  /* trailing commas */
  #[serde(rename = "arguments.trailingCommas")]
  pub arguments_trailing_commas: TrailingCommas,
  #[serde(rename = "parameters.trailingCommas")]
  pub parameters_trailing_commas: TrailingCommas,
  #[serde(rename = "arrayExpression.trailingCommas")]
  pub array_expression_trailing_commas: TrailingCommas,
  #[serde(rename = "arrayPattern.trailingCommas")]
  pub array_pattern_trailing_commas: TrailingCommas,
  #[serde(rename = "enumDeclaration.trailingCommas")]
  pub enum_declaration_trailing_commas: TrailingCommas,
  #[serde(rename = "exportDeclaration.trailingCommas")]
  pub export_declaration_trailing_commas: TrailingCommas,
  #[serde(rename = "importDeclaration.trailingCommas")]
  pub import_declaration_trailing_commas: TrailingCommas,
  #[serde(rename = "objectPattern.trailingCommas")]
  pub object_pattern_trailing_commas: TrailingCommas,
  #[serde(rename = "objectExpression.trailingCommas")]
  pub object_expression_trailing_commas: TrailingCommas,
  #[serde(rename = "tupleType.trailingCommas")]
  pub tuple_type_trailing_commas: TrailingCommas,
  #[serde(rename = "typeLiteral.trailingCommas")]
  pub type_literal_trailing_commas: TrailingCommas,
  #[serde(rename = "typeParameters.trailingCommas")]
  pub type_parameters_trailing_commas: TrailingCommas,
  /* use braces */
  #[serde(rename = "ifStatement.useBraces")]
  pub if_statement_use_braces: UseBraces,
  #[serde(rename = "forStatement.useBraces")]
  pub for_statement_use_braces: UseBraces,
  #[serde(rename = "forOfStatement.useBraces")]
  pub for_of_statement_use_braces: UseBraces,
  #[serde(rename = "forInStatement.useBraces")]
  pub for_in_statement_use_braces: UseBraces,
  #[serde(rename = "whileStatement.useBraces")]
  pub while_statement_use_braces: UseBraces,
  #[serde(rename = "withStatement.useBraces")]
  pub with_statement_use_braces: UseBraces,
  /* prefer single line */
  #[serde(rename = "arrayExpression.preferSingleLine")]
  pub array_expression_prefer_single_line: bool,
  #[serde(rename = "arrayPattern.preferSingleLine")]
  pub array_pattern_prefer_single_line: bool,
  #[serde(rename = "arguments.preferSingleLine")]
  pub arguments_prefer_single_line: bool,
  #[serde(rename = "binaryExpression.preferSingleLine")]
  pub binary_expression_prefer_single_line: bool,
  #[serde(rename = "computed.preferSingleLine")]
  pub computed_prefer_single_line: bool,
  #[serde(rename = "conditionalExpression.preferSingleLine")]
  pub conditional_expression_prefer_single_line: bool,
  #[serde(rename = "conditionalType.preferSingleLine")]
  pub conditional_type_prefer_single_line: bool,
  #[serde(rename = "decorators.preferSingleLine")]
  pub decorators_prefer_single_line: bool,
  #[serde(rename = "exportDeclaration.preferSingleLine")]
  pub export_declaration_prefer_single_line: bool,
  #[serde(rename = "forStatement.preferSingleLine")]
  pub for_statement_prefer_single_line: bool,
  #[serde(rename = "importDeclaration.preferSingleLine")]
  pub import_declaration_prefer_single_line: bool,
  #[serde(rename = "jsxAttributes.preferSingleLine")]
  pub jsx_attributes_prefer_single_line: bool,
  #[serde(rename = "jsxElement.preferSingleLine")]
  pub jsx_element_prefer_single_line: bool,
  #[serde(rename = "jsxExpressionContainer.preferSingleLine")]
  pub jsx_expression_container_prefer_single_line: bool,
  #[serde(rename = "mappedType.preferSingleLine")]
  pub mapped_type_prefer_single_line: bool,
  #[serde(rename = "memberExpression.preferSingleLine")]
  pub member_expression_prefer_single_line: bool,
  #[serde(rename = "objectExpression.preferSingleLine")]
  pub object_expression_prefer_single_line: bool,
  #[serde(rename = "objectPattern.preferSingleLine")]
  pub object_pattern_prefer_single_line: bool,
  #[serde(rename = "parameters.preferSingleLine")]
  pub parameters_prefer_single_line: bool,
  #[serde(rename = "parentheses.preferSingleLine")]
  pub parentheses_prefer_single_line: bool,
  #[serde(rename = "tupleType.preferSingleLine")]
  pub tuple_type_prefer_single_line: bool,
  #[serde(rename = "typeLiteral.preferSingleLine")]
  pub type_literal_prefer_single_line: bool,
  #[serde(rename = "typeParameters.preferSingleLine")]
  pub type_parameters_prefer_single_line: bool,
  #[serde(rename = "unionAndIntersectionType.preferSingleLine")]
  pub union_and_intersection_type_prefer_single_line: bool,
  #[serde(rename = "variableStatement.preferSingleLine")]
  pub variable_statement_prefer_single_line: bool,
  /* force single line */
  #[serde(rename = "importDeclaration.forceSingleLine")]
  pub import_declaration_force_single_line: bool,
  #[serde(rename = "exportDeclaration.forceSingleLine")]
  pub export_declaration_force_single_line: bool,
  /* force multi line specifiers */
  #[serde(rename = "exportDeclaration.forceMultiLine")]
  pub export_declaration_force_multi_line: ForceMultiLine,
  #[serde(rename = "importDeclaration.forceMultiLine")]
  pub import_declaration_force_multi_line: ForceMultiLine,

  /* use space separator */
  #[serde(rename = "binaryExpression.spaceSurroundingBitwiseAndArithmeticOperator")]
  pub binary_expression_space_surrounding_bitwise_and_arithmetic_operator: bool,
  #[serde(rename = "catchClause.spaceAfterCatchKeyword")]
  pub catch_clause_space_after_catch_keyword: bool,
  #[serde(rename = "commentLine.forceSpaceAfterSlashes")]
  pub comment_line_force_space_after_slashes: bool,
  #[serde(rename = "constructSignature.spaceAfterNewKeyword")]
  pub construct_signature_space_after_new_keyword: bool,
  #[serde(rename = "constructor.spaceBeforeParentheses")]
  pub constructor_space_before_parentheses: bool,
  #[serde(rename = "constructorType.spaceAfterNewKeyword")]
  pub constructor_type_space_after_new_keyword: bool,
  #[serde(rename = "doWhileStatement.spaceAfterWhileKeyword")]
  pub do_while_statement_space_after_while_keyword: bool,
  #[serde(rename = "exportDeclaration.spaceSurroundingNamedExports")]
  pub export_declaration_space_surrounding_named_exports: bool,
  #[serde(rename = "forStatement.spaceAfterForKeyword")]
  pub for_statement_space_after_for_keyword: bool,
  #[serde(rename = "forStatement.spaceAfterSemicolons")]
  pub for_statement_space_after_semicolons: bool,
  #[serde(rename = "forInStatement.spaceAfterForKeyword")]
  pub for_in_statement_space_after_for_keyword: bool,
  #[serde(rename = "forOfStatement.spaceAfterForKeyword")]
  pub for_of_statement_space_after_for_keyword: bool,
  #[serde(rename = "functionDeclaration.spaceBeforeParentheses")]
  pub function_declaration_space_before_parentheses: bool,
  #[serde(rename = "functionExpression.spaceBeforeParentheses")]
  pub function_expression_space_before_parentheses: bool,
  #[serde(rename = "functionExpression.spaceAfterFunctionKeyword")]
  pub function_expression_space_after_function_keyword: bool,
  #[serde(rename = "functionExpression.flatIife")]
  pub function_expression_flat_iife: bool,
  #[serde(rename = "getAccessor.spaceBeforeParentheses")]
  pub get_accessor_space_before_parentheses: bool,
  #[serde(rename = "ifStatement.spaceAfterIfKeyword")]
  pub if_statement_space_after_if_keyword: bool,
  #[serde(rename = "importDeclaration.spaceSurroundingNamedImports")]
  pub import_declaration_space_surrounding_named_imports: bool,
  #[serde(rename = "jsxExpressionContainer.spaceSurroundingExpression")]
  pub jsx_expression_container_space_surrounding_expression: bool,
  #[serde(rename = "jsxExpressionContainer.spaceSurroundingObjectLiteral")]
  pub jsx_expression_container_space_surrounding_object_literal: bool,
  #[serde(rename = "jsxExpressionContainer.spaceSurroundingArrayLiteral")]
  pub jsx_expression_container_space_surrounding_array_literal: bool,
  #[serde(rename = "jsxSelfClosingElement.spaceBeforeSlash")]
  pub jsx_self_closing_element_space_before_slash: bool,
  #[serde(rename = "method.spaceBeforeParentheses")]
  pub method_space_before_parentheses: bool,
  #[serde(rename = "mappedType.spaceSurroundingProperties")]
  pub mapped_type_space_surrounding_properties: bool,
  #[serde(rename = "objectExpression.spaceSurroundingProperties")]
  pub object_expression_space_surrounding_properties: bool,
  #[serde(rename = "objectPattern.spaceSurroundingProperties")]
  pub object_pattern_space_surrounding_properties: bool,
  #[serde(rename = "spaceBetweenObjectClosingBraces")]
  pub space_between_object_closing_braces: bool,
  #[serde(rename = "setAccessor.spaceBeforeParentheses")]
  pub set_accessor_space_before_parentheses: bool,
  #[serde(rename = "spaceSurroundingProperties")]
  pub space_surrounding_properties: bool,
  #[serde(rename = "switchStatement.spaceAfterSwitchKeyword")]
  pub switch_statement_space_after_switch_keyword: bool,
  #[serde(rename = "taggedTemplate.spaceBeforeLiteral")]
  pub tagged_template_space_before_literal: bool,
  #[serde(rename = "typeAnnotation.spaceBeforeColon")]
  pub type_annotation_space_before_colon: bool,
  #[serde(rename = "typeAssertion.spaceBeforeExpression")]
  pub type_assertion_space_before_expression: bool,
  #[serde(rename = "typeLiteral.spaceSurroundingProperties")]
  pub type_literal_space_surrounding_properties: bool,
  #[serde(rename = "whileStatement.spaceAfterWhileKeyword")]
  pub while_statement_space_after_while_keyword: bool,
  #[serde(rename = "withStatement.spaceAfterWithKeyword")]
  pub with_statement_space_after_with_keyword: bool,
  #[serde(rename = "arguments.spaceAround")]
  pub arguments_space_around: bool,
  #[serde(rename = "arrayExpression.spaceAround")]
  pub array_expression_space_around: bool,
  #[serde(rename = "arrayPattern.spaceAround")]
  pub array_pattern_space_around: bool,
  #[serde(rename = "catchClause.spaceAround")]
  pub catch_clause_space_around: bool,
  #[serde(rename = "doWhileStatement.spaceAround")]
  pub do_while_statement_space_around: bool,
  #[serde(rename = "forInStatement.spaceAround")]
  pub for_in_statement_space_around: bool,
  #[serde(rename = "forOfStatement.spaceAround")]
  pub for_of_statement_space_around: bool,
  #[serde(rename = "forStatement.spaceAround")]
  pub for_statement_space_around: bool,
  #[serde(rename = "ifStatement.spaceAround")]
  pub if_statement_space_around: bool,
  #[serde(rename = "parameters.spaceAround")]
  pub parameters_space_around: bool,
  #[serde(rename = "parenExpression.spaceAround")]
  pub paren_expression_space_around: bool,
  #[serde(rename = "switchStatement.spaceAround")]
  pub switch_statement_space_around: bool,
  #[serde(rename = "tupleType.spaceAround")]
  pub tuple_type_space_around: bool,
  #[serde(rename = "whileStatement.spaceAround")]
  pub while_statement_space_around: bool,
  #[serde(rename = "withStatement.spaceAround")]
  pub with_statement_space_around: bool,
}

fn default_type_imports_mode() -> TypeImportsMode {
  TypeImportsMode::Separate
}

fn default_newlines_between() -> NewlinesBetween {
  NewlinesBetween::Always
}

#[cfg(test)]
mod import_group_enum_tests {
  use super::*;
  use std::str::FromStr;

  #[test]
  fn type_imports_mode_round_trip() {
    assert!(matches!(TypeImportsMode::from_str("separate"), Ok(TypeImportsMode::Separate)));
    assert!(matches!(TypeImportsMode::from_str("interleave"), Ok(TypeImportsMode::Interleave)));
    assert_eq!(TypeImportsMode::Separate.to_string(), "separate");
  }

  #[test]
  fn import_matcher_variants() {
    let c = ImportMatcher::Category(BuiltinCategory::External);
    let p = ImportMatcher::Pattern { pattern: "foo/*".to_string() };
    assert!(matches!(c, ImportMatcher::Category(BuiltinCategory::External)));
    assert!(matches!(p, ImportMatcher::Pattern { pattern: _ }));
  }

  #[test]
  fn builtin_category_round_trip() {
    assert!(matches!(BuiltinCategory::from_str("builtin"), Ok(BuiltinCategory::Builtin)));
    assert!(matches!(BuiltinCategory::from_str("external"), Ok(BuiltinCategory::External)));
    assert!(matches!(BuiltinCategory::from_str("parent"), Ok(BuiltinCategory::Parent)));
    assert!(matches!(BuiltinCategory::from_str("sibling"), Ok(BuiltinCategory::Sibling)));
    assert!(matches!(BuiltinCategory::from_str("index"), Ok(BuiltinCategory::Index)));
    assert!(matches!(BuiltinCategory::from_str("type"), Ok(BuiltinCategory::Type)));
    assert!(matches!(BuiltinCategory::from_str("unknown"), Ok(BuiltinCategory::Unknown)));
  }
}
