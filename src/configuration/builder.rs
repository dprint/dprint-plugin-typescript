use super::resolve_config::resolve_config;
use super::types::*;
use dprint_core::configuration::*;

/// TypeScript formatting configuration builder.
///
/// # Example
///
/// ```
/// use dprint_plugin_typescript::configuration::*;
///
/// let config = ConfigurationBuilder::new()
///     .line_width(80)
///     .prefer_hanging(true)
///     .prefer_single_line(false)
///     .quote_style(QuoteStyle::PreferSingle)
///     .next_control_flow_position(NextControlFlowPosition::SameLine)
///     .build();
/// ```
#[derive(Default)]
pub struct ConfigurationBuilder {
  pub(super) config: ConfigKeyMap,
  global_config: Option<GlobalConfiguration>,
}

impl ConfigurationBuilder {
  /// Constructs a new configuration builder.
  pub fn new() -> ConfigurationBuilder {
    ConfigurationBuilder::default()
  }

  /// Gets the final configuration that can be used to format a file.
  pub fn build(&self) -> Configuration {
    if let Some(global_config) = &self.global_config {
      resolve_config(self.config.clone(), global_config).config
    } else {
      let global_config = GlobalConfiguration::default();
      resolve_config(self.config.clone(), &global_config).config
    }
  }

  /// Set the global configuration.
  pub fn global_config(&mut self, global_config: GlobalConfiguration) -> &mut Self {
    self.global_config = Some(global_config);
    self
  }

  /// Helper method to set the configuration to what's used for Deno.
  pub fn deno(&mut self) -> &mut Self {
    self
      .line_width(80)
      .indent_width(2)
      .next_control_flow_position(NextControlFlowPosition::SameLine)
      .binary_expression_operator_position(OperatorPosition::SameLine)
      .conditional_expression_operator_position(OperatorPosition::NextLine)
      .conditional_type_operator_position(OperatorPosition::NextLine)
      .union_and_intersection_type_operator_position(OperatorPosition::NextLine)
      .brace_position(BracePosition::SameLine)
      .comment_line_force_space_after_slashes(false)
      .construct_signature_space_after_new_keyword(true)
      .constructor_type_space_after_new_keyword(true)
      .arrow_function_use_parentheses(UseParentheses::Force)
      .new_line_kind(NewLineKind::LineFeed)
      .function_expression_space_after_function_keyword(true)
      .tagged_template_space_before_literal(false)
      .conditional_expression_prefer_single_line(true)
      .quote_style(QuoteStyle::PreferDouble)
      .jsx_multi_line_parens(JsxMultiLineParens::Prefer)
      .ignore_node_comment_text("deno-fmt-ignore")
      .ignore_file_comment_text("deno-fmt-ignore-file")
      .module_sort_import_declarations(SortOrder::Maintain)
      .module_sort_export_declarations(SortOrder::Maintain)
      .export_declaration_sort_type_only_exports(NamedTypeImportsExportsOrder::Inline)
      .import_declaration_sort_type_only_imports(NamedTypeImportsExportsOrder::Inline)
  }

  /// The width of a line the printer will try to stay under. Note that the printer may exceed this width in certain cases.
  ///
  /// Default: `120`
  pub fn line_width(&mut self, value: u32) -> &mut Self {
    self.insert("lineWidth", (value as i32).into())
  }

  /// Whether to use tabs (true) or spaces (false).
  ///
  /// Default: `false`
  pub fn use_tabs(&mut self, value: bool) -> &mut Self {
    self.insert("useTabs", value.into())
  }

  /// The number of columns for an indent.
  ///
  /// Default: `4`
  pub fn indent_width(&mut self, value: u8) -> &mut Self {
    self.insert("indentWidth", (value as i32).into())
  }

  /// The kind of newline to use.
  ///
  /// Default: `NewLineKind::LineFeed`
  pub fn new_line_kind(&mut self, value: NewLineKind) -> &mut Self {
    self.insert("newLineKind", value.to_string().into())
  }

  /// The quote style to use.
  ///
  /// Default: `QuoteStyle::AlwaysDouble`
  pub fn quote_style(&mut self, value: QuoteStyle) -> &mut Self {
    self.insert("quoteStyle", value.to_string().into())
  }

  /// The JSX quote style to use for string literals in JSX attributes.
  ///
  /// Default: `JsxQuoteStyle::PreferDouble`
  pub fn jsx_quote_style(&mut self, value: JsxQuoteStyle) -> &mut Self {
    self.insert("jsx.quoteStyle", value.to_string().into())
  }

  /// Whether to surround a JSX element or fragment with parentheses
  /// when it's the top JSX node and it spans multiple lines.
  ///
  /// Default: `JsxMultiLineParens::Prefer`
  pub fn jsx_multi_line_parens(&mut self, value: JsxMultiLineParens) -> &mut Self {
    self.insert("jsx.multiLineParens", value.to_string().into())
  }

  /// How to sort JSX class attribute values, which is either only the kind of sorting
  /// (ex. `JsxClassNamesSortOrder::Tailwind`) or a `JsxClassNamesSortConfig` with its options.
  ///
  /// Default: `JsxClassNamesSortOrder::Maintain`
  pub fn jsx_sort_class_names(&mut self, value: impl Into<JsxClassNamesSortConfig>) -> &mut Self {
    fn to_array(values: Vec<String>) -> ConfigKeyValue {
      ConfigKeyValue::Array(values.into_iter().map(ConfigKeyValue::String).collect())
    }

    let value = value.into();
    let mut values = ConfigKeyMap::new();
    values.insert("kind".to_string(), value.kind.to_string().into());
    values.insert("functions".to_string(), to_array(value.functions));
    values.insert("attributes".to_string(), to_array(value.attributes));
    values.insert("preserveWhitespace".to_string(), value.preserve_whitespace.into());
    values.insert("preserveDuplicates".to_string(), value.preserve_duplicates.into());
    if let Some(prefix) = value.prefix {
      values.insert("prefix".to_string(), prefix.into());
    }
    values.insert(
      "theme".to_string(),
      ConfigKeyValue::Object(value.theme.into_iter().map(|(name, value)| (name, value.into())).collect()),
    );
    values.insert("variants".to_string(), to_array(value.variants));
    values.insert(
      "utilities".to_string(),
      ConfigKeyValue::Object(value.utilities.into_iter().map(|(name, properties)| (name, to_array(properties))).collect()),
    );
    self.insert("jsx.sortClassNames", ConfigKeyValue::Object(values))
  }

  /// Forces newlines surrounding the content of JSX elements.
  ///
  /// Default: `false`
  pub fn jsx_force_new_lines_surrounding_content(&mut self, value: bool) -> &mut Self {
    self.insert("jsx.forceNewLinesSurroundingContent", value.into())
  }

  /// If the end angle bracket of a jsx opening element or self closing element
  /// should be on the same or next line when the attributes span multiple lines.
  ///
  /// Default: `nextLine`
  pub fn jsx_bracket_position(&mut self, value: SameOrNextLinePosition) -> &mut Self {
    self.insert("jsx.bracketPosition", value.to_string().into())
  }

  /// Whether a class or class member should be on the same or next line as its decorators.
  ///
  /// Default: `maintain`
  pub fn decorators_position(&mut self, value: SameOrNextLinePosition) -> &mut Self {
    self.insert("decorators.position", value.to_string().into())
  }

  /// If the end angle bracket of a jsx opening element should be on the same
  /// or next line when the attributes span multiple lines.
  ///
  /// Default: `nextLine`
  pub fn jsx_opening_element_bracket_position(&mut self, value: SameOrNextLinePosition) -> &mut Self {
    self.insert("jsxOpeningElement.bracketPosition", value.to_string().into())
  }

  /// If the end angle bracket of a jsx self closing element should be on the same
  /// or next line when the attributes span multiple lines.
  ///
  /// Default: `nextLine`
  pub fn jsx_self_closing_element_bracket_position(&mut self, value: SameOrNextLinePosition) -> &mut Self {
    self.insert("jsxSelfClosingElement.bracketPosition", value.to_string().into())
  }

  /// Whether statements should end in a semi-colon.
  ///
  /// Default: `Semicolons::Prefer`
  pub fn semicolons(&mut self, value: Semicolons) -> &mut Self {
    self.insert("semicolons", value.to_string().into())
  }

  /// Set to prefer hanging indentation when exceeding the line width.
  ///
  /// Default: `false`
  pub fn prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("preferHanging", value.into())
  }

  /// Behaviour to use for quotes on property names.
  ///
  /// Default: `preserve`
  pub fn quote_props(&mut self, value: QuoteProps) -> &mut Self {
    self.insert("quoteProps", value.to_string().into())
  }

  /// Where to place the opening brace.
  ///
  /// Default: `BracePosition::SameLineUnlessHanging`
  pub fn brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("bracePosition", value.to_string().into())
  }

  /// Where to place the next control flow within a control flow statement.
  ///
  /// Default: `NextControlFlowPosition::NextLine`
  pub fn next_control_flow_position(&mut self, value: NextControlFlowPosition) -> &mut Self {
    self.insert("nextControlFlowPosition", value.to_string().into())
  }

  /// Where to place the operator for expressions that span multiple lines.
  ///
  /// Default: `OperatorPosition::NextLine`
  pub fn operator_position(&mut self, value: OperatorPosition) -> &mut Self {
    self.insert("operatorPosition", value.to_string().into())
  }

  /// Where to place the expression of a statement that could possibly be on one line (ex. `if (true) console.log(5);`).
  ///
  /// Default: SingleBodyPosition::Maintain
  pub fn single_body_position(&mut self, value: SameOrNextLinePosition) -> &mut Self {
    self.insert("singleBodyPosition", value.to_string().into())
  }

  /// Amount of indents to use for the whole file.
  ///
  /// This should only be set by tools that need to indent all the code in the file.
  ///
  /// Default: `0`
  pub fn file_indent_level(&mut self, value: u16) -> &mut Self {
    self.insert("fileIndentLevel", (value as i32).into())
  }

  /// The maximum number of consecutive blank lines to keep.
  ///
  /// Default: `1`
  pub fn max_blank_lines(&mut self, value: u32) -> &mut Self {
    self.insert("maxBlankLines", (value as i32).into())
  }

  /// Whether to keep blank lines at the start and end of a block.
  ///
  /// Default: `BlockPadding::Remove`
  pub fn block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("blockPadding", value.to_string().into())
  }

  /// Whether to keep a function body that's written on one line on one line when it fits.
  /// This includes methods, getters, setters, and arrow functions with a block body.
  /// A body whose open brace goes on the next line is expanded, and with ASI only a body
  /// with one statement stays on one line.
  ///
  /// Default: `SingleLineBody::Never`
  pub fn single_line_body(&mut self, value: SingleLineBody) -> &mut Self {
    self.insert("singleLineBody", value.to_string().into())
  }
  /// How to separate the members of classes, enums, interfaces, and type literals.
  ///
  /// Default: `MemberSpacing::Maintain`
  pub fn member_spacing(&mut self, value: MemberSpacing) -> &mut Self {
    self.insert("memberSpacing", value.to_string().into())
  }

  /// If trailing commas should be used.
  ///
  /// Default: `TrailingCommas::OnlyMultiLine`
  pub fn trailing_commas(&mut self, value: TrailingCommas) -> &mut Self {
    self.insert("trailingCommas", value.to_string().into())
  }

  /// If braces should be used or not.
  ///
  /// Default: `UseBraces::WhenNotSingleLine`
  pub fn use_braces(&mut self, value: UseBraces) -> &mut Self {
    self.insert("useBraces", value.to_string().into())
  }

  /// If code should revert back from being on multiple lines to
  /// being on a single line when able.
  ///
  /// Default: `false`
  pub fn prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("preferSingleLine", value.into())
  }

  /// Whether to align the values and types of consecutive variable statements, object properties,
  /// class properties, enum members, and interface and type literal properties.
  /// A blank line, a comment on its own line, a member on multiple lines, a type next to a value,
  /// or an object property whose key is much longer or shorter than the keys before it ends the group,
  /// and the alignment never makes a line go over the line width.
  ///
  /// * `true` - Ex. `const a   = 1;` and `const bbb = 2;`
  /// * `false` (default) - Ex. `const a = 1;` and `const bbb = 2;`
  pub fn align_assignments(&mut self, value: bool) -> &mut Self {
    self.insert("alignAssignments", value.into())
  }

  /* space settings */

  /// Whether to surround bitwise and arithmetic operators in a binary expression with spaces.
  ///
  /// * `true` (default) - Ex. `1 + 2`
  /// * `false` - Ex. `1+2`
  pub fn binary_expression_space_surrounding_bitwise_and_arithmetic_operator(&mut self, value: bool) -> &mut Self {
    self.insert("binaryExpression.spaceSurroundingBitwiseAndArithmeticOperator", value.into())
  }

  /// Whether to add a space after the `catch` keyword in a catch clause.
  ///
  /// * `true` (default) - Ex. `catch (err)`
  /// * `false` - Ex. `catch(err)`
  pub fn catch_clause_space_after_catch_keyword(&mut self, value: bool) -> &mut Self {
    self.insert("catchClause.spaceAfterCatchKeyword", value.into())
  }

  /// Forces a space after the double slash in a comment line.
  ///
  /// `true` (default) - Ex. `//test` -> `// test`
  /// `false` - Ex. `//test` -> `//test`
  pub fn comment_line_force_space_after_slashes(&mut self, value: bool) -> &mut Self {
    self.insert("commentLine.forceSpaceAfterSlashes", value.into())
  }

  /// Whether to add a space after the `new` keyword in a construct signature.
  ///
  /// `true` - Ex. `new (): MyClass;`
  /// `false` (default) - Ex. `new(): MyClass;`
  pub fn construct_signature_space_after_new_keyword(&mut self, value: bool) -> &mut Self {
    self.insert("constructSignature.spaceAfterNewKeyword", value.into())
  }

  /// Whether to add a space before the parentheses of a constructor.
  ///
  /// `true` - Ex. `constructor ()`
  /// `false` (false) - Ex. `constructor()`
  pub fn constructor_space_before_parentheses(&mut self, value: bool) -> &mut Self {
    self.insert("constructor.spaceBeforeParentheses", value.into())
  }

  /// Whether to add a space after the `new` keyword in a constructor type.
  ///
  /// `true` - Ex. `type MyClassCtor = new () => MyClass;`
  /// `false` (default) - Ex. `type MyClassCtor = new() => MyClass;`
  pub fn constructor_type_space_after_new_keyword(&mut self, value: bool) -> &mut Self {
    self.insert("constructorType.spaceAfterNewKeyword", value.into())
  }

  /// Whether to add a space after the `while` keyword in a do while statement.
  ///
  /// `true` (true) - Ex. `do {\n} while (condition);`
  /// `false` - Ex. `do {\n} while(condition);`
  pub fn do_while_statement_space_after_while_keyword(&mut self, value: bool) -> &mut Self {
    self.insert("doWhileStatement.spaceAfterWhileKeyword", value.into())
  }

  /// Whether to add spaces around named exports in an export declaration.
  ///
  /// * `true` (default) - Ex. `export { SomeExport, OtherExport };`
  /// * `false` - Ex. `export {SomeExport, OtherExport};`
  pub fn export_declaration_space_surrounding_named_exports(&mut self, value: bool) -> &mut Self {
    self.insert("exportDeclaration.spaceSurroundingNamedExports", value.into())
  }

  /// Whether to add a space after the `for` keyword in a "for" statement.
  ///
  /// * `true` (default) - Ex. `for (let i = 0; i < 5; i++)`
  /// * `false` - Ex. `for(let i = 0; i < 5; i++)`
  pub fn for_statement_space_after_for_keyword(&mut self, value: bool) -> &mut Self {
    self.insert("forStatement.spaceAfterForKeyword", value.into())
  }

  /// Whether to add a space after the semi-colons in a "for" statement.
  ///
  /// * `true` (default) - Ex. `for (let i = 0; i < 5; i++)`
  /// * `false` - Ex. `for (let i = 0;i < 5;i++)`
  pub fn for_statement_space_after_semicolons(&mut self, value: bool) -> &mut Self {
    self.insert("forStatement.spaceAfterSemicolons", value.into())
  }

  /// Whether to add a space after the `for` keyword in a "for in" statement.
  ///
  /// * `true` (default) - Ex. `for (const prop in obj)`
  /// * `false` - Ex. `for(const prop in obj)`
  pub fn for_in_statement_space_after_for_keyword(&mut self, value: bool) -> &mut Self {
    self.insert("forInStatement.spaceAfterForKeyword", value.into())
  }

  /// Whether to add a space after the `for` keyword, or the `await` keyword in a `for await`, in a "for of" statement.
  ///
  /// * `true` (default) - Ex. `for (const value of myArray)` or `for await (const value of myArray)`
  /// * `false` - Ex. `for(const value of myArray)` or `for await(const value of myArray)`
  pub fn for_of_statement_space_after_for_keyword(&mut self, value: bool) -> &mut Self {
    self.insert("forOfStatement.spaceAfterForKeyword", value.into())
  }

  /// Whether to add a space before the parentheses of a function declaration.
  ///
  /// * `true` - Ex. `function myFunction ()`
  /// * `false` (default) - Ex. `function myFunction()`
  pub fn function_declaration_space_before_parentheses(&mut self, value: bool) -> &mut Self {
    self.insert("functionDeclaration.spaceBeforeParentheses", value.into())
  }

  /// Whether to add a space before the parentheses of a function expression.
  ///
  /// `true` - Ex. `function<T> ()`
  /// `false` (default) - Ex. `function<T> ()`
  pub fn function_expression_space_before_parentheses(&mut self, value: bool) -> &mut Self {
    self.insert("functionExpression.spaceBeforeParentheses", value.into())
  }

  /// Whether to add a space after the function keyword of a function expression.
  ///
  /// `true` - Ex. `function <T>()`.
  /// `false` (default) - Ex. `function<T>()`
  pub fn function_expression_space_after_function_keyword(&mut self, value: bool) -> &mut Self {
    self.insert("functionExpression.spaceAfterFunctionKeyword", value.into())
  }

  /// Whether to skip indenting the body of a function expression used in an IIFE.
  ///
  /// `true` - Does not indent the body of the function in `(function() { ... })();`.
  /// `false` (default) - Indents the body as normal.
  pub fn function_expression_flat_iife(&mut self, value: bool) -> &mut Self {
    self.insert("functionExpression.flatIife", value.into())
  }

  /// Whether to add a space before the parentheses of a get accessor.
  ///
  /// `true` - Ex. `get myProp ()`
  /// `false` (false) - Ex. `get myProp()`
  pub fn get_accessor_space_before_parentheses(&mut self, value: bool) -> &mut Self {
    self.insert("getAccessor.spaceBeforeParentheses", value.into())
  }

  /// Whether to add a space after the `if` keyword in an "if" statement.
  ///
  /// `true` (default) - Ex. `if (true)`
  /// `false` - Ex. `if(true)`
  pub fn if_statement_space_after_if_keyword(&mut self, value: bool) -> &mut Self {
    self.insert("ifStatement.spaceAfterIfKeyword", value.into())
  }

  /// Whether to add spaces around named imports in an import declaration.
  ///
  /// * `true` (default) - Ex. `import { SomeExport, OtherExport } from "my-module";`
  /// * `false` - Ex. `import {SomeExport, OtherExport} from "my-module";`
  pub fn import_declaration_space_surrounding_named_imports(&mut self, value: bool) -> &mut Self {
    self.insert("importDeclaration.spaceSurroundingNamedImports", value.into())
  }

  /// Whether to add a space surrounding the expression of a JSX container.
  /// An object or array literal uses `jsxExpressionContainer.spaceSurroundingObjectLiteral`
  /// or `jsxExpressionContainer.spaceSurroundingArrayLiteral`, which default to this value.
  ///
  /// * `true` - Ex. `{ myValue }`
  /// * `false` (default) - Ex. `{myValue}`
  pub fn jsx_expression_container_space_surrounding_expression(&mut self, value: bool) -> &mut Self {
    self.insert("jsxExpressionContainer.spaceSurroundingExpression", value.into())
  }

  /// Whether to add a space between the braces of a JSX container and an object literal.
  /// Defaults to `jsxExpressionContainer.spaceSurroundingExpression`.
  ///
  /// * `true` - Ex. `{ { value: true } }`
  /// * `false` (default) - Ex. `{{ value: true }}`
  pub fn jsx_expression_container_space_surrounding_object_literal(&mut self, value: bool) -> &mut Self {
    self.insert("jsxExpressionContainer.spaceSurroundingObjectLiteral", value.into())
  }

  /// Whether to add a space between the braces of a JSX container and an array literal.
  /// Defaults to `jsxExpressionContainer.spaceSurroundingExpression`.
  ///
  /// * `true` - Ex. `{ [value] }`
  /// * `false` (default) - Ex. `{[value]}`
  pub fn jsx_expression_container_space_surrounding_array_literal(&mut self, value: bool) -> &mut Self {
    self.insert("jsxExpressionContainer.spaceSurroundingArrayLiteral", value.into())
  }

  /// Whether to add a space before the slash in a self closing tag for a JSX element.
  ///
  /// * `true` (default) - Ex. `<Test />`
  /// * `false` - Ex. `<Test/>`
  pub fn jsx_self_closing_element_space_before_slash(&mut self, value: bool) -> &mut Self {
    self.insert("jsxSelfClosingElement.spaceBeforeSlash", value.into())
  }

  /// Whether to add a space surrounding the properties of a single line mapped type.
  ///
  /// * `true` (default) - Ex. `{ [key in Type]: string }`
  /// * `false` - Ex. `{[key in Type]: string}`
  pub fn mapped_type_space_surrounding_properties(&mut self, value: bool) -> &mut Self {
    self.insert("mappedType.spaceSurroundingProperties", value.into())
  }

  /// Whether to add a space surrounding the properties of an object expression.
  ///
  /// * `true` (default) - Ex. `{ key: value }`
  /// * `false` - Ex. `{key: value}`
  pub fn object_expression_space_surrounding_properties(&mut self, value: bool) -> &mut Self {
    self.insert("objectExpression.spaceSurroundingProperties", value.into())
  }

  /// Whether to add a space surrounding the properties of an object pattern.
  ///
  /// * `true` (default) - Ex. `{ key: value } = obj`
  /// * `false` - Ex. `{key: value} = obj`
  pub fn object_pattern_space_surrounding_properties(&mut self, value: bool) -> &mut Self {
    self.insert("objectPattern.spaceSurroundingProperties", value.into())
  }

  /// Whether to keep a space between the closing braces of a nested object and its parent in single-line objects, destructuring patterns, and type literals.
  ///
  /// * `true` (default) - Ex. `const { key: { value } } = obj;`
  /// * `false` - Ex. `const { key: { value }} = obj;`
  pub fn space_between_object_closing_braces(&mut self, value: bool) -> &mut Self {
    self.insert("spaceBetweenObjectClosingBraces", value.into())
  }

  /// Whether to add a space before the parentheses of a method.
  ///
  /// `true` - Ex. `myMethod ()`
  /// `false` - Ex. `myMethod()`
  pub fn method_space_before_parentheses(&mut self, value: bool) -> &mut Self {
    self.insert("method.spaceBeforeParentheses", value.into())
  }

  /// Whether to add a space before the parentheses of a set accessor.
  ///
  /// `true` - Ex. `set myProp (value: string)`
  /// `false` (default) - Ex. `set myProp(value: string)`
  pub fn set_accessor_space_before_parentheses(&mut self, value: bool) -> &mut Self {
    self.insert("setAccessor.spaceBeforeParentheses", value.into())
  }

  /// Whether to add a space after the keyword of a control flow statement and before its open paren.
  /// This is the default for the `spaceAfter...Keyword` options of the `if`, `for`, `for...in`,
  /// `for...of`, `while`, `do...while`, `with` and `switch` statements and the catch clause.
  ///
  /// * `true` (default) - Ex. `if (true)`
  /// * `false` - Ex. `if(true)`
  pub fn space_after_control_flow_keyword(&mut self, value: bool) -> &mut Self {
    self.insert("spaceAfterControlFlowKeyword", value.into())
  }

  /// Whether to add a space surrounding the properties of object-like nodes.
  ///
  /// * `true` (default) - Ex. `{ key: value }`
  /// * `false` - Ex. `{key: value}`
  pub fn space_surrounding_properties(&mut self, value: bool) -> &mut Self {
    self.insert("spaceSurroundingProperties", value.into())
  }

  /// Whether to add a space after the `switch` keyword in a switch statement.
  ///
  /// * `true` (default) - Ex. `switch (value)`
  /// * `false` - Ex. `switch(value)`
  pub fn switch_statement_space_after_switch_keyword(&mut self, value: bool) -> &mut Self {
    self.insert("switchStatement.spaceAfterSwitchKeyword", value.into())
  }

  /// Whether to add a space before the literal in a tagged template.
  ///
  /// * `true` (default) - Ex. `html \`<element />\``
  /// * `false` - Ex. `html\`<element />\``
  pub fn tagged_template_space_before_literal(&mut self, value: bool) -> &mut Self {
    self.insert("taggedTemplate.spaceBeforeLiteral", value.into())
  }

  /// Whether to add a space before the colon of a type annotation.
  ///
  /// * `true` - Ex. `function myFunction() : string`
  /// * `false` (default) - Ex. `function myFunction(): string`
  pub fn type_annotation_space_before_colon(&mut self, value: bool) -> &mut Self {
    self.insert("typeAnnotation.spaceBeforeColon", value.into())
  }

  /// Whether to add a space before the expression in a type assertion.
  ///
  /// * `true` (default) - Ex. `<string> myValue`
  /// * `false` - Ex. `<string>myValue`
  pub fn type_assertion_space_before_expression(&mut self, value: bool) -> &mut Self {
    self.insert("typeAssertion.spaceBeforeExpression", value.into())
  }

  /// Whether to add a space surrounding the properties of a type literal.
  ///
  /// * `true` (default) - Ex. `value: { key: Type }`
  /// * `false` - Ex. `value: {key: Type}`
  pub fn type_literal_space_surrounding_properties(&mut self, value: bool) -> &mut Self {
    self.insert("typeLiteral.spaceSurroundingProperties", value.into())
  }

  /// Whether to add a space after the `while` keyword in a while statement.
  ///
  /// * `true` (default) - Ex. `while (true)`
  /// * `false` - Ex. `while(true)`
  pub fn while_statement_space_after_while_keyword(&mut self, value: bool) -> &mut Self {
    self.insert("whileStatement.spaceAfterWhileKeyword", value.into())
  }

  /// Whether to add a space after the `with` keyword in a with statement.
  ///
  /// * `true` (default) - Ex. `with (obj)`
  /// * `false` - Ex. `with(obj)`
  pub fn with_statement_space_after_with_keyword(&mut self, value: bool) -> &mut Self {
    self.insert("withStatement.spaceAfterWithKeyword", value.into())
  }

  /// Whether to place spaces around enclosed expressions.
  ///
  /// * `true` - Ex. `myFunction( true )`
  /// * `false` (default) - Ex. `myFunction(true)`
  pub fn space_around(&mut self, value: bool) -> &mut Self {
    self.insert("spaceAround", value.into())
  }

  /* situational */

  /// Whether to force a line per argument when the arguments span multiple lines.
  ///
  /// * `true` (default) - Formats with each argument on a new line.
  /// * `false` - Maintains the line breaks between the arguments as written by the programmer.
  ///   A line that exceeds the line width is still split up.
  pub fn arguments_line_per_argument(&mut self, value: bool) -> &mut Self {
    self.insert("arguments.linePerArgument", value.into())
  }

  /// Whether to force a line per element when an array expression spans multiple lines.
  ///
  /// * `true` (default) - Formats with each element on a new line.
  /// * `false` - Maintains the line breaks between the elements as written by the programmer.
  ///   A line that exceeds the line width is still split up.
  pub fn array_expression_line_per_element(&mut self, value: bool) -> &mut Self {
    self.insert("arrayExpression.linePerElement", value.into())
  }

  /// Whether to use parentheses for arrow functions.
  ///
  /// Default: `UseParentheses::Maintain`
  pub fn arrow_function_use_parentheses(&mut self, value: UseParentheses) -> &mut Self {
    self.insert("arrowFunction.useParentheses", value.to_string().into())
  }

  /// Whether to force a line per expression when spanning multiple lines.
  ///
  /// * `true` - Formats with each part on a new line.
  /// * `false` (default) - Maintains the line breaks as written by the programmer.
  pub fn binary_expression_line_per_expression(&mut self, value: bool) -> &mut Self {
    self.insert("binaryExpression.linePerExpression", value.into())
  }

  /// Whether to force a line per expression when spanning multiple lines.
  ///
  /// * `true` (default) - Formats with each part on a new line.
  /// * `false` - Maintains the line breaks as written by the programmer.
  pub fn conditional_expression_line_per_expression(&mut self, value: bool) -> &mut Self {
    self.insert("conditionalExpression.linePerExpression", value.into())
  }

  /// Whether to force a line per expression when spanning multiple lines.
  ///
  /// * `true` - Formats with each part on a new line.
  /// * `false` (default) - Maintains the line breaks as written by the programmer.
  pub fn conditional_type_line_per_expression(&mut self, value: bool) -> &mut Self {
    self.insert("conditionalType.linePerExpression", value.into())
  }

  /// Whether to force a line per expression when spanning multiple lines.
  ///
  /// * `true` - Formats with each part on a new line.
  /// * `false` (default) - Maintains the line breaks as written by the programmer.
  pub fn member_expression_line_per_expression(&mut self, value: bool) -> &mut Self {
    self.insert("memberExpression.linePerExpression", value.into())
  }

  /// Whether to force a line per parameter when the parameters span multiple lines.
  ///
  /// * `true` (default) - Formats with each parameter on a new line.
  /// * `false` - Maintains the line breaks between the parameters as written by the programmer.
  ///   A line that exceeds the line width is still split up.
  pub fn parameters_line_per_parameter(&mut self, value: bool) -> &mut Self {
    self.insert("parameters.linePerParameter", value.into())
  }

  /// Whether to format the text of tagged templates whose tag is in `tagged_template_embedded_languages`
  /// (ex. html\`...\` and css\`...\`) with an external formatter.
  ///
  /// Default: `true`
  pub fn tagged_template_format_embedded(&mut self, value: bool) -> &mut Self {
    self.insert("taggedTemplate.formatEmbedded", value.into())
  }

  /// Whether a tagged template whose embedded text fails to format is a formatting error.
  /// When `false`, the template is left as is. Note that an error might be from the
  /// placeholders of the expressions not being valid where the expressions are.
  ///
  /// Default: `false`
  pub fn tagged_template_report_embedded_errors(&mut self, value: bool) -> &mut Self {
    self.insert("taggedTemplate.reportEmbeddedErrors", value.into())
  }

  /// Map of a tagged template's tag to the file extension of the language its text is formatted
  /// as (ex. `"html"` to `"html"`), which replaces the defaults. The styled-components patterns
  /// (ex. styled.div\`...\`) use the `"css"` entry.
  ///
  /// Default: `css` is formatted as `less`, `gql` and `graphql` as `graphql`, and `html`, `sql`,
  /// `svg`, and `xml` as themselves.
  pub fn tagged_template_embedded_languages<TTag: Into<String>, TExtension: Into<String>>(
    &mut self,
    value: impl IntoIterator<Item = (TTag, TExtension)>,
  ) -> &mut Self {
    let values = value
      .into_iter()
      .map(|(tag, extension)| (tag.into(), ConfigKeyValue::String(extension.into())))
      .collect();
    self.insert("taggedTemplate.embeddedLanguages", ConfigKeyValue::Object(values))
  }

  /// The kind of separator to use in type literals.
  pub fn type_literal_separator_kind(&mut self, value: SemicolonOrComma) -> &mut Self {
    self.insert("typeLiteral.separatorKind", value.to_string().into())
  }

  /// The kind of separator to use in type literals when single line.
  pub fn type_literal_separator_kind_single_line(&mut self, value: SemicolonOrComma) -> &mut Self {
    self.insert("typeLiteral.separatorKind.singleLine", value.to_string().into())
  }

  /// The kind of separator to use in type literals when multi-line.
  pub fn type_literal_separator_kind_multi_line(&mut self, value: SemicolonOrComma) -> &mut Self {
    self.insert("typeLiteral.separatorKind.multiLine", value.to_string().into())
  }

  /* sorting */

  /// Alphabetically sorts the import declarations based on their module specifiers.
  ///
  /// Default: Case insensitive
  pub fn module_sort_import_declarations(&mut self, value: SortOrder) -> &mut Self {
    self.insert("module.sortImportDeclarations", value.to_string().into())
  }

  /// The number of blank lines to force after the import declarations at the top of a module.
  ///
  /// Default: Maintains the blank lines up to `maxBlankLines`
  pub fn module_blank_lines_after_imports(&mut self, value: u32) -> &mut Self {
    self.insert("module.blankLinesAfterImports", (value as i32).into())
  }

  /// Alphabetically sorts the export declarations based on their module specifiers.
  ///
  /// Default: Case insensitive
  pub fn module_sort_export_declarations(&mut self, value: SortOrder) -> &mut Self {
    self.insert("module.sortExportDeclarations", value.to_string().into())
  }

  /// Alphabetically sorts the import declaration's named imports.
  ///
  /// Default: Case insensitive
  pub fn import_declaration_sort_named_imports(&mut self, value: SortOrder) -> &mut Self {
    self.insert("importDeclaration.sortNamedImports", value.to_string().into())
  }

  /// Sorts type-only named imports first, last, or inline with the other named imports.
  ///
  /// Default: Inline
  pub fn import_declaration_sort_type_only_imports(&mut self, value: NamedTypeImportsExportsOrder) -> &mut Self {
    self.insert("importDeclaration.sortTypeOnlyImports", value.to_string().into())
  }

  /// Alphabetically sorts the export declaration's named exports.
  ///
  /// Default: Case insensitive
  pub fn export_declaration_sort_named_exports(&mut self, value: SortOrder) -> &mut Self {
    self.insert("exportDeclaration.sortNamedExports", value.to_string().into())
  }

  /// Sorts type-only named exports first, last, or inline with the other named exports.
  ///
  /// Default: Inline
  pub fn export_declaration_sort_type_only_exports(&mut self, value: NamedTypeImportsExportsOrder) -> &mut Self {
    self.insert("exportDeclaration.sortTypeOnlyExports", value.to_string().into())
  }

  /// Ordered groups for `module.importGroups`. Empty = feature disabled.
  ///
  /// A group's patterns take the imports they match wherever the group is listed,
  /// the categories take the rest, and the list sets the output order.
  ///
  /// Default: `[]`
  pub fn module_import_groups(&mut self, value: Vec<ImportGroup>) -> &mut Self {
    fn matcher_to_value(matcher: ImportMatcher) -> ConfigKeyValue {
      match matcher {
        ImportMatcher::Category(category) => category.to_string().into(),
        ImportMatcher::Pattern { pattern } => {
          let mut values = ConfigKeyMap::new();
          values.insert("pattern".to_string(), pattern.into());
          ConfigKeyValue::Object(values)
        }
      }
    }

    let groups = value
      .into_iter()
      .map(|group| {
        let match_value = match group.matchers {
          ImportGroupMatch::Single(matcher) => matcher_to_value(matcher),
          ImportGroupMatch::Multiple(matchers) => ConfigKeyValue::Array(matchers.into_iter().map(matcher_to_value).collect()),
        };
        let mut values = ConfigKeyMap::new();
        values.insert("match".to_string(), match_value);
        ConfigKeyValue::Object(values)
      })
      .collect();
    self.insert("module.importGroups", ConfigKeyValue::Array(groups))
  }

  /// How type-only imports are classified.
  ///
  /// Default: `Separate`
  pub fn module_type_imports(&mut self, value: TypeImportsMode) -> &mut Self {
    self.insert("module.typeImports", value.to_string().into())
  }

  /// How blank lines are handled between imports when grouping is enabled.
  ///
  /// Default: `Always`
  pub fn module_import_groups_newlines_between(&mut self, value: NewlinesBetween) -> &mut Self {
    self.insert("module.importGroupsNewlinesBetween", value.to_string().into())
  }

  /* ignore comments */

  /// The text to use for an ignore comment (ex. `// dprint-ignore`).
  ///
  /// Default: `"dprint-ignore"`
  pub fn ignore_node_comment_text(&mut self, value: &str) -> &mut Self {
    self.insert("ignoreNodeCommentText", value.into())
  }

  /// The text to use for a file ignore comment (ex. `// dprint-ignore-file`).
  ///
  /// Default: `"dprint-ignore-file"`
  pub fn ignore_file_comment_text(&mut self, value: &str) -> &mut Self {
    self.insert("ignoreFileCommentText", value.into())
  }

  /* brace position */

  pub fn arrow_function_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("arrowFunction.bracePosition", value.to_string().into())
  }

  pub fn class_declaration_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("classDeclaration.bracePosition", value.to_string().into())
  }

  pub fn class_expression_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("classExpression.bracePosition", value.to_string().into())
  }

  pub fn constructor_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("constructor.bracePosition", value.to_string().into())
  }

  pub fn do_while_statement_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("doWhileStatement.bracePosition", value.to_string().into())
  }

  pub fn enum_declaration_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("enumDeclaration.bracePosition", value.to_string().into())
  }

  pub fn for_statement_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("forStatement.bracePosition", value.to_string().into())
  }

  pub fn for_in_statement_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("forInStatement.bracePosition", value.to_string().into())
  }

  pub fn for_of_statement_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("forOfStatement.bracePosition", value.to_string().into())
  }

  pub fn get_accessor_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("getAccessor.bracePosition", value.to_string().into())
  }

  pub fn if_statement_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("ifStatement.bracePosition", value.to_string().into())
  }

  pub fn interface_declaration_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("interfaceDeclaration.bracePosition", value.to_string().into())
  }

  pub fn function_declaration_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("functionDeclaration.bracePosition", value.to_string().into())
  }

  pub fn function_expression_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("functionExpression.bracePosition", value.to_string().into())
  }

  pub fn method_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("method.bracePosition", value.to_string().into())
  }

  pub fn module_declaration_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("moduleDeclaration.bracePosition", value.to_string().into())
  }

  pub fn set_accessor_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("setAccessor.bracePosition", value.to_string().into())
  }

  pub fn static_block_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("staticBlock.bracePosition", value.to_string().into())
  }

  pub fn switch_case_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("switchCase.bracePosition", value.to_string().into())
  }

  pub fn switch_statement_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("switchStatement.bracePosition", value.to_string().into())
  }

  pub fn try_statement_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("tryStatement.bracePosition", value.to_string().into())
  }

  pub fn while_statement_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("whileStatement.bracePosition", value.to_string().into())
  }

  pub fn with_statement_brace_position(&mut self, value: BracePosition) -> &mut Self {
    self.insert("withStatement.bracePosition", value.to_string().into())
  }

  /* prefer hanging */

  pub fn arguments_prefer_hanging(&mut self, value: PreferHanging) -> &mut Self {
    self.insert("arguments.preferHanging", value.to_string().into())
  }

  pub fn array_expression_prefer_hanging(&mut self, value: PreferHanging) -> &mut Self {
    self.insert("arrayExpression.preferHanging", value.to_string().into())
  }

  pub fn array_pattern_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("arrayPattern.preferHanging", value.into())
  }

  pub fn do_while_statement_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("doWhileStatement.preferHanging", value.into())
  }

  pub fn export_declaration_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("exportDeclaration.preferHanging", value.into())
  }

  pub fn extends_clause_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("extendsClause.preferHanging", value.into())
  }

  pub fn for_in_statement_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("forInStatement.preferHanging", value.into())
  }

  pub fn for_of_statement_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("forOfStatement.preferHanging", value.into())
  }

  pub fn for_statement_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("forStatement.preferHanging", value.into())
  }

  pub fn if_statement_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("ifStatement.preferHanging", value.into())
  }

  pub fn implements_clause_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("implementsClause.preferHanging", value.into())
  }

  pub fn import_declaration_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("importDeclaration.preferHanging", value.into())
  }

  pub fn jsx_attributes_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("jsxAttributes.preferHanging", value.into())
  }

  pub fn object_expression_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("objectExpression.preferHanging", value.into())
  }

  pub fn object_pattern_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("objectPattern.preferHanging", value.into())
  }

  pub fn parameters_prefer_hanging(&mut self, value: PreferHanging) -> &mut Self {
    self.insert("parameters.preferHanging", value.to_string().into())
  }

  pub fn sequence_expression_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("sequenceExpression.preferHanging", value.into())
  }

  pub fn switch_statement_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("switchStatement.preferHanging", value.into())
  }

  pub fn tuple_type_prefer_hanging(&mut self, value: PreferHanging) -> &mut Self {
    self.insert("tupleType.preferHanging", value.to_string().into())
  }

  pub fn type_literal_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("typeLiteral.preferHanging", value.into())
  }

  pub fn type_parameters_prefer_hanging(&mut self, value: PreferHanging) -> &mut Self {
    self.insert("typeParameters.preferHanging", value.to_string().into())
  }

  pub fn union_and_intersection_type_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("unionAndIntersectionType.preferHanging", value.into())
  }

  pub fn variable_statement_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("variableStatement.preferHanging", value.into())
  }

  pub fn while_statement_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("whileStatement.preferHanging", value.into())
  }

  pub fn with_statement_prefer_hanging(&mut self, value: bool) -> &mut Self {
    self.insert("withStatement.preferHanging", value.into())
  }

  /* situational indentation */

  /// Whether to indent the hanging content of a conditional expression's true or false part
  /// past the start of that part when its `?` or `:` starts the line.
  ///
  /// For example, `? {` followed by its properties indented past the `{` instead of lined up with it:
  ///
  /// ```ts
  /// const value = condition
  ///   ? {
  ///       prop: 1,
  ///     }
  ///   : undefined;
  /// ```
  ///
  /// This has no effect when the indent width is greater than 2 because the content is already
  /// past the start of the part.
  ///
  /// Default: `false`
  pub fn conditional_expression_indent_branch_content(&mut self, value: bool) -> &mut Self {
    self.insert("conditionalExpression.indentBranchContent", value.into())
  }

  pub fn conditional_expression_use_nested_indentation(&mut self, value: bool) -> &mut Self {
    self.insert("conditionalExpression.useNestedIndentation", value.into())
  }

  pub fn conditional_type_use_nested_indentation(&mut self, value: bool) -> &mut Self {
    self.insert("conditionalType.useNestedIndentation", value.into())
  }

  /* force single line */

  pub fn export_declaration_force_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("exportDeclaration.forceSingleLine", value.into())
  }

  pub fn import_declaration_force_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("importDeclaration.forceSingleLine", value.into())
  }

  /* force multi line specifiers */

  pub fn export_declaration_force_multi_line(&mut self, value: ForceMultiLine) -> &mut Self {
    self.insert("exportDeclaration.forceMultiLine", value.to_string().into())
  }

  pub fn import_declaration_force_multi_line(&mut self, value: ForceMultiLine) -> &mut Self {
    self.insert("importDeclaration.forceMultiLine", value.to_string().into())
  }

  /* member spacing */

  pub fn class_declaration_member_spacing(&mut self, value: MemberSpacing) -> &mut Self {
    self.insert("classDeclaration.memberSpacing", value.to_string().into())
  }

  pub fn class_expression_member_spacing(&mut self, value: MemberSpacing) -> &mut Self {
    self.insert("classExpression.memberSpacing", value.to_string().into())
  }

  pub fn enum_declaration_member_spacing(&mut self, value: MemberSpacing) -> &mut Self {
    self.insert("enumDeclaration.memberSpacing", value.to_string().into())
  }

  pub fn interface_declaration_member_spacing(&mut self, value: MemberSpacing) -> &mut Self {
    self.insert("interfaceDeclaration.memberSpacing", value.to_string().into())
  }

  pub fn type_literal_member_spacing(&mut self, value: MemberSpacing) -> &mut Self {
    self.insert("typeLiteral.memberSpacing", value.to_string().into())
  }

  /* single line body */

  pub fn arrow_function_single_line_body(&mut self, value: SingleLineBody) -> &mut Self {
    self.insert("arrowFunction.singleLineBody", value.to_string().into())
  }

  pub fn constructor_single_line_body(&mut self, value: SingleLineBody) -> &mut Self {
    self.insert("constructor.singleLineBody", value.to_string().into())
  }

  pub fn function_declaration_single_line_body(&mut self, value: SingleLineBody) -> &mut Self {
    self.insert("functionDeclaration.singleLineBody", value.to_string().into())
  }

  pub fn function_expression_single_line_body(&mut self, value: SingleLineBody) -> &mut Self {
    self.insert("functionExpression.singleLineBody", value.to_string().into())
  }

  pub fn get_accessor_single_line_body(&mut self, value: SingleLineBody) -> &mut Self {
    self.insert("getAccessor.singleLineBody", value.to_string().into())
  }

  pub fn method_single_line_body(&mut self, value: SingleLineBody) -> &mut Self {
    self.insert("method.singleLineBody", value.to_string().into())
  }

  pub fn set_accessor_single_line_body(&mut self, value: SingleLineBody) -> &mut Self {
    self.insert("setAccessor.singleLineBody", value.to_string().into())
  }

  /* block padding */

  pub fn class_declaration_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("classDeclaration.blockPadding", value.to_string().into())
  }

  pub fn class_expression_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("classExpression.blockPadding", value.to_string().into())
  }

  pub fn enum_declaration_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("enumDeclaration.blockPadding", value.to_string().into())
  }

  pub fn interface_declaration_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("interfaceDeclaration.blockPadding", value.to_string().into())
  }

  pub fn module_declaration_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("moduleDeclaration.blockPadding", value.to_string().into())
  }

  pub fn arrow_function_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("arrowFunction.blockPadding", value.to_string().into())
  }

  pub fn constructor_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("constructor.blockPadding", value.to_string().into())
  }

  pub fn do_while_statement_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("doWhileStatement.blockPadding", value.to_string().into())
  }

  pub fn for_in_statement_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("forInStatement.blockPadding", value.to_string().into())
  }

  pub fn for_of_statement_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("forOfStatement.blockPadding", value.to_string().into())
  }

  pub fn for_statement_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("forStatement.blockPadding", value.to_string().into())
  }

  pub fn function_declaration_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("functionDeclaration.blockPadding", value.to_string().into())
  }

  pub fn function_expression_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("functionExpression.blockPadding", value.to_string().into())
  }

  pub fn get_accessor_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("getAccessor.blockPadding", value.to_string().into())
  }

  pub fn if_statement_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("ifStatement.blockPadding", value.to_string().into())
  }

  pub fn method_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("method.blockPadding", value.to_string().into())
  }

  pub fn set_accessor_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("setAccessor.blockPadding", value.to_string().into())
  }

  pub fn static_block_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("staticBlock.blockPadding", value.to_string().into())
  }

  pub fn switch_case_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("switchCase.blockPadding", value.to_string().into())
  }

  pub fn switch_statement_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("switchStatement.blockPadding", value.to_string().into())
  }

  pub fn try_statement_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("tryStatement.blockPadding", value.to_string().into())
  }

  pub fn while_statement_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("whileStatement.blockPadding", value.to_string().into())
  }

  pub fn with_statement_block_padding(&mut self, value: BlockPadding) -> &mut Self {
    self.insert("withStatement.blockPadding", value.to_string().into())
  }

  /* next control flow position */

  pub fn if_statement_next_control_flow_position(&mut self, value: NextControlFlowPosition) -> &mut Self {
    self.insert("ifStatement.nextControlFlowPosition", value.to_string().into())
  }

  pub fn try_statement_next_control_flow_position(&mut self, value: NextControlFlowPosition) -> &mut Self {
    self.insert("tryStatement.nextControlFlowPosition", value.to_string().into())
  }

  pub fn do_while_statement_next_control_flow_position(&mut self, value: NextControlFlowPosition) -> &mut Self {
    self.insert("doWhileStatement.nextControlFlowPosition", value.to_string().into())
  }

  /* operator position */

  pub fn binary_expression_operator_position(&mut self, value: OperatorPosition) -> &mut Self {
    self.insert("binaryExpression.operatorPosition", value.to_string().into())
  }

  pub fn conditional_expression_operator_position(&mut self, value: OperatorPosition) -> &mut Self {
    self.insert("conditionalExpression.operatorPosition", value.to_string().into())
  }

  pub fn conditional_type_operator_position(&mut self, value: OperatorPosition) -> &mut Self {
    self.insert("conditionalType.operatorPosition", value.to_string().into())
  }

  pub fn union_and_intersection_type_operator_position(&mut self, value: OperatorPosition) -> &mut Self {
    self.insert("unionAndIntersectionType.operatorPosition", value.to_string().into())
  }

  /* single body position */

  pub fn if_statement_single_body_position(&mut self, value: SameOrNextLinePosition) -> &mut Self {
    self.insert("ifStatement.singleBodyPosition", value.to_string().into())
  }

  pub fn for_statement_single_body_position(&mut self, value: SameOrNextLinePosition) -> &mut Self {
    self.insert("forStatement.singleBodyPosition", value.to_string().into())
  }

  pub fn for_in_statement_single_body_position(&mut self, value: SameOrNextLinePosition) -> &mut Self {
    self.insert("forInStatement.singleBodyPosition", value.to_string().into())
  }

  pub fn for_of_statement_single_body_position(&mut self, value: SameOrNextLinePosition) -> &mut Self {
    self.insert("forOfStatement.singleBodyPosition", value.to_string().into())
  }

  pub fn while_statement_single_body_position(&mut self, value: SameOrNextLinePosition) -> &mut Self {
    self.insert("whileStatement.singleBodyPosition", value.to_string().into())
  }

  pub fn with_statement_single_body_position(&mut self, value: SameOrNextLinePosition) -> &mut Self {
    self.insert("withStatement.singleBodyPosition", value.to_string().into())
  }

  /* trailing commas */

  pub fn arguments_trailing_commas(&mut self, value: TrailingCommas) -> &mut Self {
    self.insert("arguments.trailingCommas", value.to_string().into())
  }

  pub fn parameters_trailing_commas(&mut self, value: TrailingCommas) -> &mut Self {
    self.insert("parameters.trailingCommas", value.to_string().into())
  }

  pub fn array_expression_trailing_commas(&mut self, value: TrailingCommas) -> &mut Self {
    self.insert("arrayExpression.trailingCommas", value.to_string().into())
  }

  pub fn array_pattern_trailing_commas(&mut self, value: TrailingCommas) -> &mut Self {
    self.insert("arrayPattern.trailingCommas", value.to_string().into())
  }

  pub fn enum_declaration_trailing_commas(&mut self, value: TrailingCommas) -> &mut Self {
    self.insert("enumDeclaration.trailingCommas", value.to_string().into())
  }

  pub fn export_declaration_trailing_commas(&mut self, value: TrailingCommas) -> &mut Self {
    self.insert("exportDeclaration.trailingCommas", value.to_string().into())
  }

  pub fn import_declaration_trailing_commas(&mut self, value: TrailingCommas) -> &mut Self {
    self.insert("importDeclaration.trailingCommas", value.to_string().into())
  }

  pub fn object_expression_trailing_commas(&mut self, value: TrailingCommas) -> &mut Self {
    self.insert("objectExpression.trailingCommas", value.to_string().into())
  }

  pub fn object_pattern_trailing_commas(&mut self, value: TrailingCommas) -> &mut Self {
    self.insert("objectPattern.trailingCommas", value.to_string().into())
  }

  pub fn tuple_type_trailing_commas(&mut self, value: TrailingCommas) -> &mut Self {
    self.insert("tupleType.trailingCommas", value.to_string().into())
  }

  /// Only applies when using commas on type literals.
  pub fn type_literal_trailing_commas(&mut self, value: TrailingCommas) -> &mut Self {
    self.insert("typeLiteral.trailingCommas", value.to_string().into())
  }

  pub fn type_parameters_trailing_commas(&mut self, value: TrailingCommas) -> &mut Self {
    self.insert("typeParameters.trailingCommas", value.to_string().into())
  }

  /* use braces */

  pub fn if_statement_use_braces(&mut self, value: UseBraces) -> &mut Self {
    self.insert("ifStatement.useBraces", value.to_string().into())
  }

  pub fn for_statement_use_braces(&mut self, value: UseBraces) -> &mut Self {
    self.insert("forStatement.useBraces", value.to_string().into())
  }

  pub fn for_in_statement_use_braces(&mut self, value: UseBraces) -> &mut Self {
    self.insert("forInStatement.useBraces", value.to_string().into())
  }

  pub fn for_of_statement_use_braces(&mut self, value: UseBraces) -> &mut Self {
    self.insert("forOfStatement.useBraces", value.to_string().into())
  }

  pub fn while_statement_use_braces(&mut self, value: UseBraces) -> &mut Self {
    self.insert("whileStatement.useBraces", value.to_string().into())
  }

  pub fn with_statement_use_braces(&mut self, value: UseBraces) -> &mut Self {
    self.insert("withStatement.useBraces", value.to_string().into())
  }

  /* prefer single line */

  pub fn array_expression_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("arrayExpression.preferSingleLine", value.into())
  }

  pub fn array_pattern_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("arrayPattern.preferSingleLine", value.into())
  }

  pub fn arguments_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("arguments.preferSingleLine", value.into())
  }

  pub fn binary_expression_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("binaryExpression.preferSingleLine", value.into())
  }

  pub fn computed_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("computed.preferSingleLine", value.into())
  }

  pub fn conditional_expression_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("conditionalExpression.preferSingleLine", value.into())
  }

  pub fn conditional_type_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("conditionalType.preferSingleLine", value.into())
  }

  pub fn decorators_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("decorators.preferSingleLine", value.into())
  }

  pub fn export_declaration_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("exportDeclaration.preferSingleLine", value.into())
  }

  pub fn for_statement_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("forStatement.preferSingleLine", value.into())
  }

  pub fn import_declaration_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("importDeclaration.preferSingleLine", value.into())
  }

  pub fn jsx_attributes_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("jsxAttributes.preferSingleLine", value.into())
  }

  pub fn jsx_element_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("jsxElement.preferSingleLine", value.into())
  }

  /// Whether to keep a JSX expression container's braces beside its expression
  /// when there's a newline after the open brace.
  ///
  /// * `true` - Keeps the braces beside the expression. Ex. `{value}`
  /// * `false` - Puts the braces on their own lines when there's a newline after the open brace.
  ///
  /// Default: The global `preferSingleLine` value when set, otherwise `true`.
  pub fn jsx_expression_container_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("jsxExpressionContainer.preferSingleLine", value.into())
  }

  pub fn mapped_type_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("mappedType.preferSingleLine", value.into())
  }

  pub fn member_expression_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("memberExpression.preferSingleLine", value.into())
  }

  pub fn object_expression_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("objectExpression.preferSingleLine", value.into())
  }

  pub fn object_pattern_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("objectPattern.preferSingleLine", value.into())
  }

  pub fn parameters_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("parameters.preferSingleLine", value.into())
  }

  pub fn parentheses_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("parentheses.preferSingleLine", value.into())
  }

  pub fn tuple_type_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("tupleType.preferSingleLine", value.into())
  }

  pub fn type_literal_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("typeLiteral.preferSingleLine", value.into())
  }

  pub fn type_parameters_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("typeParameters.preferSingleLine", value.into())
  }

  pub fn union_and_intersection_type_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("unionAndIntersectionType.preferSingleLine", value.into())
  }

  pub fn variable_statement_prefer_single_line(&mut self, value: bool) -> &mut Self {
    self.insert("variableStatement.preferSingleLine", value.into())
  }

  /* space around */

  pub fn arguments_space_around(&mut self, value: bool) -> &mut Self {
    self.insert("arguments.spaceAround", value.into())
  }

  pub fn array_expression_space_around(&mut self, value: bool) -> &mut Self {
    self.insert("arrayExpression.spaceAround", value.into())
  }

  pub fn array_pattern_space_around(&mut self, value: bool) -> &mut Self {
    self.insert("arrayPattern.spaceAround", value.into())
  }

  pub fn catch_clause_space_around(&mut self, value: bool) -> &mut Self {
    self.insert("catchClause.spaceAround", value.into())
  }

  pub fn do_while_statement_space_around(&mut self, value: bool) -> &mut Self {
    self.insert("doWhileStatement.spaceAround", value.into())
  }

  pub fn for_in_statement_space_around(&mut self, value: bool) -> &mut Self {
    self.insert("forInStatement.spaceAround", value.into())
  }

  pub fn for_of_statement_space_around(&mut self, value: bool) -> &mut Self {
    self.insert("forOfStatement.spaceAround", value.into())
  }

  pub fn for_statement_space_around(&mut self, value: bool) -> &mut Self {
    self.insert("forStatement.spaceAround", value.into())
  }

  pub fn if_statement_space_around(&mut self, value: bool) -> &mut Self {
    self.insert("ifStatement.spaceAround", value.into())
  }

  pub fn parameters_space_around(&mut self, value: bool) -> &mut Self {
    self.insert("parameters.spaceAround", value.into())
  }

  pub fn paren_expression_space_around(&mut self, value: bool) -> &mut Self {
    self.insert("parenExpression.spaceAround", value.into())
  }

  pub fn switch_statement_space_around(&mut self, value: bool) -> &mut Self {
    self.insert("switchStatement.spaceAround", value.into())
  }

  pub fn tuple_type_space_around(&mut self, value: bool) -> &mut Self {
    self.insert("tupleType.spaceAround", value.into())
  }

  pub fn while_statement_space_around(&mut self, value: bool) -> &mut Self {
    self.insert("whileStatement.spaceAround", value.into())
  }

  pub fn with_statement_space_around(&mut self, value: bool) -> &mut Self {
    self.insert("withStatement.spaceAround", value.into())
  }

  #[cfg(test)]
  pub(super) fn get_inner_config(&self) -> ConfigKeyMap {
    self.config.clone()
  }

  fn insert(&mut self, name: &str, value: ConfigKeyValue) -> &mut Self {
    self.config.insert(String::from(name), value);
    self
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn check_all_values_set() {
    let mut config = ConfigurationBuilder::new();
    config
      .new_line_kind(NewLineKind::Auto)
      .line_width(80)
      .use_tabs(false)
      .indent_width(4)
      /* common */
      .quote_style(QuoteStyle::AlwaysDouble)
      .jsx_quote_style(JsxQuoteStyle::PreferSingle)
      .jsx_multi_line_parens(JsxMultiLineParens::Never)
      .jsx_sort_class_names(JsxClassNamesSortConfig {
        functions: vec!["cn".to_string()],
        prefix: Some("tw".to_string()),
        ..JsxClassNamesSortOrder::Tailwind.into()
      })
      .jsx_force_new_lines_surrounding_content(true)
      .tagged_template_format_embedded(false)
      .tagged_template_report_embedded_errors(true)
      .tagged_template_embedded_languages([("html", "html"), ("styled", "less")])
      .jsx_bracket_position(SameOrNextLinePosition::Maintain)
      .jsx_opening_element_bracket_position(SameOrNextLinePosition::Maintain)
      .jsx_self_closing_element_bracket_position(SameOrNextLinePosition::Maintain)
      .decorators_position(SameOrNextLinePosition::Maintain)
      .semicolons(Semicolons::Prefer)
      .brace_position(BracePosition::NextLine)
      .next_control_flow_position(NextControlFlowPosition::SameLine)
      .operator_position(OperatorPosition::SameLine)
      .single_body_position(SameOrNextLinePosition::SameLine)
      .trailing_commas(TrailingCommas::Never)
      .file_indent_level(1)
      .max_blank_lines(2)
      .block_padding(BlockPadding::Maintain)
      .single_line_body(SingleLineBody::Maintain)
      .arrow_function_single_line_body(SingleLineBody::Maintain)
      .constructor_single_line_body(SingleLineBody::Maintain)
      .function_declaration_single_line_body(SingleLineBody::Maintain)
      .function_expression_single_line_body(SingleLineBody::Maintain)
      .get_accessor_single_line_body(SingleLineBody::Maintain)
      .method_single_line_body(SingleLineBody::Maintain)
      .set_accessor_single_line_body(SingleLineBody::Maintain)
      .member_spacing(MemberSpacing::Maintain)
      .use_braces(UseBraces::WhenNotSingleLine)
      .quote_props(QuoteProps::AsNeeded)
      .prefer_hanging(false)
      .align_assignments(true)
      /* situational */
      .arguments_line_per_argument(false)
      .array_expression_line_per_element(false)
      .arrow_function_use_parentheses(UseParentheses::Maintain)
      .binary_expression_line_per_expression(false)
      .conditional_expression_line_per_expression(true)
      .conditional_type_line_per_expression(true)
      .member_expression_line_per_expression(false)
      .parameters_line_per_parameter(false)
      .type_literal_separator_kind(SemicolonOrComma::Comma)
      .type_literal_separator_kind_single_line(SemicolonOrComma::Comma)
      .type_literal_separator_kind_multi_line(SemicolonOrComma::Comma)
      /* sorting */
      .module_sort_import_declarations(SortOrder::Maintain)
      .module_sort_export_declarations(SortOrder::Maintain)
      .module_blank_lines_after_imports(2)
      .import_declaration_sort_named_imports(SortOrder::Maintain)
      .export_declaration_sort_named_exports(SortOrder::Maintain)
      .import_declaration_sort_type_only_imports(NamedTypeImportsExportsOrder::First)
      .export_declaration_sort_type_only_exports(NamedTypeImportsExportsOrder::Inline)
      /* ignore comments */
      .ignore_node_comment_text("ignore")
      .ignore_file_comment_text("ignore-file")
      /* brace position*/
      .arrow_function_brace_position(BracePosition::NextLine)
      .class_declaration_brace_position(BracePosition::NextLine)
      .class_expression_brace_position(BracePosition::NextLine)
      .constructor_brace_position(BracePosition::NextLine)
      .do_while_statement_brace_position(BracePosition::NextLine)
      .enum_declaration_brace_position(BracePosition::NextLine)
      .for_statement_brace_position(BracePosition::NextLine)
      .for_in_statement_brace_position(BracePosition::NextLine)
      .for_of_statement_brace_position(BracePosition::NextLine)
      .get_accessor_brace_position(BracePosition::NextLine)
      .if_statement_brace_position(BracePosition::NextLine)
      .interface_declaration_brace_position(BracePosition::NextLine)
      .function_declaration_brace_position(BracePosition::NextLine)
      .function_expression_brace_position(BracePosition::NextLine)
      .method_brace_position(BracePosition::NextLine)
      .module_declaration_brace_position(BracePosition::NextLine)
      .set_accessor_brace_position(BracePosition::NextLine)
      .static_block_brace_position(BracePosition::NextLine)
      .switch_case_brace_position(BracePosition::NextLine)
      .switch_statement_brace_position(BracePosition::NextLine)
      .try_statement_brace_position(BracePosition::NextLine)
      .while_statement_brace_position(BracePosition::NextLine)
      .with_statement_brace_position(BracePosition::NextLine)
      /* prefer hanging */
      .arguments_prefer_hanging(PreferHanging::OnlySingleItem)
      .array_expression_prefer_hanging(PreferHanging::OnlySingleItem)
      .array_pattern_prefer_hanging(true)
      .do_while_statement_prefer_hanging(true)
      .export_declaration_prefer_hanging(true)
      .extends_clause_prefer_hanging(true)
      .for_in_statement_prefer_hanging(true)
      .for_of_statement_prefer_hanging(true)
      .for_statement_prefer_hanging(true)
      .if_statement_prefer_hanging(true)
      .implements_clause_prefer_hanging(true)
      .import_declaration_prefer_hanging(true)
      .jsx_attributes_prefer_hanging(true)
      .object_expression_prefer_hanging(true)
      .object_pattern_prefer_hanging(true)
      .parameters_prefer_hanging(PreferHanging::OnlySingleItem)
      .sequence_expression_prefer_hanging(true)
      .switch_statement_prefer_hanging(true)
      .tuple_type_prefer_hanging(PreferHanging::OnlySingleItem)
      .type_literal_prefer_hanging(true)
      .type_parameters_prefer_hanging(PreferHanging::OnlySingleItem)
      .union_and_intersection_type_prefer_hanging(true)
      .variable_statement_prefer_hanging(true)
      .while_statement_prefer_hanging(true)
      .with_statement_prefer_hanging(true)
      /* situational indentation */
      .conditional_expression_indent_branch_content(false)
      .conditional_expression_use_nested_indentation(false)
      .conditional_type_use_nested_indentation(false)
      /* member spacing */
      .class_declaration_member_spacing(MemberSpacing::Maintain)
      .class_expression_member_spacing(MemberSpacing::Maintain)
      .enum_declaration_member_spacing(MemberSpacing::Maintain)
      .interface_declaration_member_spacing(MemberSpacing::Maintain)
      .type_literal_member_spacing(MemberSpacing::Maintain)
      /* block padding */
      .class_declaration_block_padding(BlockPadding::Maintain)
      .class_expression_block_padding(BlockPadding::Maintain)
      .enum_declaration_block_padding(BlockPadding::Maintain)
      .interface_declaration_block_padding(BlockPadding::Maintain)
      .module_declaration_block_padding(BlockPadding::Maintain)
      .arrow_function_block_padding(BlockPadding::Maintain)
      .constructor_block_padding(BlockPadding::Maintain)
      .do_while_statement_block_padding(BlockPadding::Maintain)
      .for_in_statement_block_padding(BlockPadding::Maintain)
      .for_of_statement_block_padding(BlockPadding::Maintain)
      .for_statement_block_padding(BlockPadding::Maintain)
      .function_declaration_block_padding(BlockPadding::Maintain)
      .function_expression_block_padding(BlockPadding::Maintain)
      .get_accessor_block_padding(BlockPadding::Maintain)
      .if_statement_block_padding(BlockPadding::Maintain)
      .method_block_padding(BlockPadding::Maintain)
      .set_accessor_block_padding(BlockPadding::Maintain)
      .static_block_block_padding(BlockPadding::Maintain)
      .switch_case_block_padding(BlockPadding::Maintain)
      .switch_statement_block_padding(BlockPadding::Maintain)
      .try_statement_block_padding(BlockPadding::Maintain)
      .while_statement_block_padding(BlockPadding::Maintain)
      .with_statement_block_padding(BlockPadding::Maintain)
      /* next control flow position */
      .if_statement_next_control_flow_position(NextControlFlowPosition::SameLine)
      .try_statement_next_control_flow_position(NextControlFlowPosition::SameLine)
      .do_while_statement_next_control_flow_position(NextControlFlowPosition::SameLine)
      /* operator position */
      .binary_expression_operator_position(OperatorPosition::SameLine)
      .conditional_expression_operator_position(OperatorPosition::SameLine)
      .conditional_type_operator_position(OperatorPosition::SameLine)
      .union_and_intersection_type_operator_position(OperatorPosition::SameLine)
      /* single body position */
      .if_statement_single_body_position(SameOrNextLinePosition::SameLine)
      .for_statement_single_body_position(SameOrNextLinePosition::SameLine)
      .for_in_statement_single_body_position(SameOrNextLinePosition::SameLine)
      .for_of_statement_single_body_position(SameOrNextLinePosition::SameLine)
      .while_statement_single_body_position(SameOrNextLinePosition::SameLine)
      .with_statement_single_body_position(SameOrNextLinePosition::SameLine)
      /* trailing commas */
      .arguments_trailing_commas(TrailingCommas::Never)
      .parameters_trailing_commas(TrailingCommas::Never)
      .array_expression_trailing_commas(TrailingCommas::Never)
      .array_pattern_trailing_commas(TrailingCommas::Never)
      .enum_declaration_trailing_commas(TrailingCommas::Never)
      .import_declaration_trailing_commas(TrailingCommas::Never)
      .export_declaration_trailing_commas(TrailingCommas::Never)
      .object_expression_trailing_commas(TrailingCommas::Never)
      .object_pattern_trailing_commas(TrailingCommas::Never)
      .type_parameters_trailing_commas(TrailingCommas::Never)
      .tuple_type_trailing_commas(TrailingCommas::Never)
      .type_literal_trailing_commas(TrailingCommas::Never)
      /* use braces */
      .if_statement_use_braces(UseBraces::Always)
      .for_statement_use_braces(UseBraces::Always)
      .for_in_statement_use_braces(UseBraces::Always)
      .for_of_statement_use_braces(UseBraces::Always)
      .while_statement_use_braces(UseBraces::Always)
      .with_statement_use_braces(UseBraces::Always)
      /* prefer single line */
      .array_expression_prefer_single_line(false)
      .array_pattern_prefer_single_line(false)
      .arguments_prefer_single_line(false)
      .binary_expression_prefer_single_line(false)
      .computed_prefer_single_line(false)
      .conditional_expression_prefer_single_line(false)
      .conditional_type_prefer_single_line(false)
      .decorators_prefer_single_line(false)
      .export_declaration_prefer_single_line(false)
      .for_statement_prefer_single_line(false)
      .import_declaration_prefer_single_line(false)
      .jsx_attributes_prefer_single_line(false)
      .jsx_element_prefer_single_line(false)
      .jsx_expression_container_prefer_single_line(false)
      .mapped_type_prefer_single_line(false)
      .member_expression_prefer_single_line(false)
      .object_expression_prefer_single_line(false)
      .object_pattern_prefer_single_line(false)
      .parameters_prefer_single_line(false)
      .parentheses_prefer_single_line(false)
      .tuple_type_prefer_single_line(false)
      .type_literal_prefer_single_line(false)
      .type_parameters_prefer_single_line(false)
      .union_and_intersection_type_prefer_single_line(false)
      .variable_statement_prefer_single_line(false)
      /* force single line */
      .export_declaration_force_single_line(true)
      .import_declaration_force_single_line(true)
      /* force multi line specifiers */
      .export_declaration_force_multi_line(ForceMultiLine::Always)
      .import_declaration_force_multi_line(ForceMultiLine::Always)
      /* space settings */
      .binary_expression_space_surrounding_bitwise_and_arithmetic_operator(true)
      .catch_clause_space_after_catch_keyword(true)
      .comment_line_force_space_after_slashes(false)
      .construct_signature_space_after_new_keyword(true)
      .constructor_space_before_parentheses(true)
      .constructor_type_space_after_new_keyword(true)
      .do_while_statement_space_after_while_keyword(true)
      .export_declaration_space_surrounding_named_exports(true)
      .for_statement_space_after_for_keyword(true)
      .for_statement_space_after_semicolons(true)
      .for_in_statement_space_after_for_keyword(true)
      .for_of_statement_space_after_for_keyword(true)
      .function_declaration_space_before_parentheses(true)
      .function_expression_space_before_parentheses(true)
      .function_expression_space_after_function_keyword(true)
      .get_accessor_space_before_parentheses(true)
      .if_statement_space_after_if_keyword(true)
      .import_declaration_space_surrounding_named_imports(true)
      .jsx_expression_container_space_surrounding_expression(true)
      .jsx_expression_container_space_surrounding_object_literal(true)
      .jsx_expression_container_space_surrounding_array_literal(true)
      .jsx_self_closing_element_space_before_slash(true)
      .method_space_before_parentheses(true)
      .mapped_type_space_surrounding_properties(false)
      .object_expression_space_surrounding_properties(false)
      .object_pattern_space_surrounding_properties(false)
      .space_between_object_closing_braces(false)
      .set_accessor_space_before_parentheses(true)
      .space_after_control_flow_keyword(true)
      .space_surrounding_properties(false)
      .switch_statement_space_after_switch_keyword(true)
      .tagged_template_space_before_literal(false)
      .type_annotation_space_before_colon(true)
      .type_assertion_space_before_expression(true)
      .type_literal_space_surrounding_properties(false)
      .while_statement_space_after_while_keyword(true)
      .with_statement_space_after_with_keyword(true)
      /* space around */
      .arguments_space_around(true)
      .array_expression_space_around(true)
      .array_pattern_space_around(true)
      .catch_clause_space_around(true)
      .do_while_statement_space_around(true)
      .for_in_statement_space_around(true)
      .for_of_statement_space_around(true)
      .for_statement_space_around(true)
      .if_statement_space_around(true)
      .parameters_space_around(true)
      .paren_expression_space_around(true)
      .switch_statement_space_around(true)
      .tuple_type_space_around(true)
      .while_statement_space_around(true)
      .with_statement_space_around(true);

    let inner_config = config.get_inner_config();
    assert_eq!(inner_config.len(), 249);
    let diagnostics = resolve_config(inner_config, &Default::default()).diagnostics;
    assert_eq!(diagnostics.len(), 0);
  }
}
