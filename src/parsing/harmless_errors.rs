/// The messages of the errors that the parser recovers from without losing any of the
/// code, along with the name of each in oxc's parser. A `*` matches any text.
///
/// An error that's not here isn't formatted through since the parser might have dropped or
/// changed some of the code. The tests check that every error in oxc's parser is in this list
/// or is listed as being unsupported, and that formatting through these keeps the code.
const HARMLESS_ERRORS: &[(&str, &str)] = &[
  (
    "private_identifier_in_property_name",
    "Private identifier '#*' is not allowed in property names",
  ),
  ("html_comment_in_module", "HTML comments are not allowed in modules"),
  ("unexpected_trailing_comma", "* may not have a trailing comma."),
  ("invalid_escape_sequence", "Invalid escape sequence"),
  ("invalid_numeric_separator", "Numeric separators must appear between digits"),
  ("lineterminator_before_arrow", "Line terminator not permitted before arrow"),
  ("invalid_destructuring_declaration", "Missing initializer in destructuring declaration"),
  ("missing_initializer_in_const", "Missing initializer in const declaration"),
  (
    "lexical_declaration_single_statement",
    "Lexical declaration cannot appear in a single-statement context",
  ),
  ("export_assignment_in_namespace", "An export assignment cannot be used in a namespace."),
  ("import_in_namespace", "Import declarations in a namespace cannot reference a module."),
  ("export_in_namespace", "Export declarations are not permitted in a namespace."),
  (
    "default_export_in_namespace",
    "A default export can only be used in an ECMAScript-style module.",
  ),
  ("global_export_in_namespace", "Global module exports may only appear at top level."),
  ("statement_in_ambient_context", "Statements are not allowed in ambient contexts."),
  (
    "declare_in_ambient_context",
    "A 'declare' modifier cannot be used in an already ambient context.",
  ),
  (
    "quoted_module_name_only_allowed_in_ambient_module",
    "Only ambient modules can use quoted names.",
  ),
  ("declaration_single_statement", "Declaration cannot appear in a single-statement context"),
  (
    "const_type_parameter",
    "'const' modifier can only appear on a type parameter of a function, method or class",
  ),
  (
    "async_function_declaration",
    "Async functions can only be declared at the top level or inside a block",
  ),
  (
    "generator_function_declaration",
    "Generators can only be declared at the top level or inside a block",
  ),
  (
    "await_expression",
    "`await` is only allowed within async functions and at the top levels of modules",
  ),
  (
    "for_await_statement",
    "`for await` loops are only allowed within async functions and at the top levels of modules",
  ),
  ("yield_expression", "A 'yield' expression is only allowed in a generator body."),
  (
    "required_element_cannot_follow_optional_element",
    "A required element cannot follow an optional element.",
  ),
  (
    "type_only_import_default_and_named",
    "A type-only import can specify a default import or named bindings, but not both.",
  ),
  ("assignment_is_not_simple", "Invalid left-hand side in assignment"),
  (
    "decorator_expression_not_parenthesized",
    "Expression must be enclosed in parentheses to be used as a decorator.",
  ),
  (
    "decorator_arguments_outside_parentheses",
    "Decorator arguments must be moved inside parentheses: use '@(decorator(args))' instead of '@(decorator)(args)'",
  ),
  ("for_loop_async_of", "The left-hand side of a `for...of` statement may not be `async`"),
  (
    "for_loop_let_reserved_word",
    "The left-hand side of a `for...of` statement may not start with `let`",
  ),
  ("new_dynamic_import", "Cannot use new with dynamic import"),
  ("new_super", "'new super()' is not allowed"),
  ("private_name_constructor", "Classes can't have an element named '#constructor'"),
  ("static_prototype", "Classes may not have a static property named 'prototype'"),
  ("constructor_getter_setter", "Constructor can't have get/set modifier"),
  ("constructor_async", "Constructor can't be an async method"),
  ("optional_definite_property", "A property cannot be both optional and definite."),
  (
    "definite_assignment_assertion_not_permitted",
    "A definite assignment assertion '!' is not permitted in this context.",
  ),
  ("constructor_generator", "Constructor can't be a generator"),
  ("constructor_return_type", "Type annotation cannot appear on a constructor declaration."),
  ("export_named_string", "A string literal cannot be used as an exported binding without `from`"),
  ("export_reserved_word", "A reserved word cannot be used as an exported binding without `from`"),
  ("template_literal", "Bad escape sequence in untagged template literal"),
  ("illegal_newline", "Illegal newline after *"),
  ("ts_constructor_type_parameter", "Type parameters cannot appear on a constructor declaration"),
  ("ts_empty_type_parameter_list", "Type parameter list cannot be empty."),
  ("ts_empty_type_argument_list", "Type argument list cannot be empty."),
  (
    "ts_instantiation_expression_cannot_be_followed_by_property_access",
    "An instantiation expression cannot be followed by a property access.",
  ),
  ("unexpected_super", "'super' can only be used with function calls or in property accesses"),
  ("super_private", "Private fields cannot be accessed on super"),
  ("expect_function_name", "Expected function name"),
  ("expect_catch_finally", "Missing catch or finally clause"),
  (
    "a_set_accessor_cannot_have_a_return_type_annotation",
    "A 'set' accessor cannot have a return type annotation.",
  ),
  ("accessor_cannot_have_type_parameters", "An accessor cannot have type parameters."),
  (
    "return_statement_in_class_static_block",
    "A 'return' statement cannot be used inside a class static block.",
  ),
  ("invalid_identifier_in_using_declaration", "Using declarations may not have binding patterns."),
  (
    "await_using_declaration_not_allowed_in_for_in_statement",
    "The left-hand side of a for...in statement cannot be an await using declaration.",
  ),
  (
    "using_declaration_not_allowed_in_for_in_statement",
    "The left-hand side of a for...in statement cannot be an using declaration.",
  ),
  (
    "multiple_declarations_in_for_loop_head",
    "Only a single declaration is allowed in a `for...*` statement",
  ),
  (
    "initializer_in_for_in_lexical_declaration",
    "for-in loop variable declaration may not have an initializer",
  ),
  ("using_declarations_must_be_initialized", "Using declarations must have an initializer."),
  (
    "using_declaration_not_allowed_in_switch_bare_case",
    "'using' declaration cannot appear in the bare case statement.",
  ),
  (
    "await_using_declaration_not_allowed_in_switch_bare_case",
    "'await using' declaration cannot appear in the bare case statement.",
  ),
  (
    "using_declarations_not_allowed_in_ambient_contexts",
    "'using' declarations are not allowed in ambient contexts.",
  ),
  (
    "await_using_declarations_not_allowed_in_ambient_contexts",
    "'await using' declarations are not allowed in ambient contexts.",
  ),
  ("new_target_outside_function", "Unexpected new.target expression"),
  (
    "switch_multiple_default_clause",
    "A 'default' clause cannot appear more than once in a 'switch' statement.",
  ),
  ("import_meta", "Unexpected import.meta expression"),
  ("a_rest_element_cannot_have_an_initializer", "A rest element cannot have an initializer."),
  ("a_rest_parameter_cannot_have_an_initializer", "A rest parameter cannot have an initializer."),
  ("top_level", "'*' declaration can only be used at the top level of a module"),
  ("module_code", "Cannot use * outside a module"),
  ("modifier_must_precede_other_modifier", "'*' modifier must precede '*' modifier."),
  (
    "modifier_cannot_be_used_with_other_modifier",
    "'async' modifier cannot be used with 'abstract' modifier.",
  ),
  (
    "modifier_cannot_be_used_with_other_modifier",
    "'override' modifier cannot be used with 'declare' modifier.",
  ),
  (
    "modifier_cannot_be_used_with_other_modifier",
    "'private' modifier cannot be used with 'abstract' modifier.",
  ),
  (
    "modifier_cannot_be_used_with_other_modifier",
    "'static' modifier cannot be used with 'abstract' modifier.",
  ),
  (
    "modifier_cannot_be_used_in_ambient_context",
    "'*' modifier cannot be used in an ambient context.",
  ),
  (
    "a_parameter_cannot_have_question_mark_and_initializer",
    "A parameter cannot have a question mark and an initializer.",
  ),
  (
    "parameter_property_cannot_be_binding_pattern",
    "A parameter property may not be declared using a binding pattern.",
  ),
  (
    "constructor_cannot_be_parameter_property_name",
    "'constructor' cannot be used as a parameter property name.",
  ),
  (
    "readonly_in_array_or_tuple_type",
    "'readonly' type modifier is only permitted on array and tuple literal types.",
  ),
  (
    "accessibility_modifier_on_private_property",
    "An accessibility modifier cannot be used with a private identifier.",
  ),
  (
    "type_modifier_on_named_type_import",
    "The 'type' modifier cannot be used on a named import when 'import type' is used on its import statement.",
  ),
  (
    "type_modifier_on_named_type_export",
    "The 'type' modifier cannot be used on a named export when 'export type' is used on its export statement.",
  ),
  (
    "index_signature_parameter_type",
    "An index signature parameter type must be 'string', 'number', 'symbol', or a template literal type.",
  ),
  (
    "index_signature_parameter_literal_type",
    "An index signature parameter type cannot be a literal type or generic type. Consider using a mapped object type instead.",
  ),
  ("mixed_coalesce", "Logical expressions and coalesce expressions cannot be mixed"),
  (
    "unary_exponentiation_left_operand",
    "A unary expression with the '*' operator cannot be used as the left operand of an exponentiation expression",
  ),
  (
    "type_assertion_exponentiation_left_operand",
    "A type assertion cannot be used as the left operand of an exponentiation expression",
  ),
  (
    "import_equals_can_only_be_used_in_typescript_files",
    "'import ... =' can only be used in TypeScript files.",
  ),
  (
    "abstract_method_cannot_have_implementation",
    "Method '*' cannot have an implementation because it is marked abstract.",
  ),
  (
    "abstract_property_cannot_have_initializer",
    "Property '*' cannot have an initializer because it is marked abstract.",
  ),
  ("modifier_with_private_identifier", "'*' modifier cannot be used with a private identifier."),
  (
    "class_implements",
    "A class can only implement an identifier/qualified-name with optional type arguments.",
  ),
  ("escaped_jsx_identifier", "Unicode escape sequence cannot appear here."),
  (
    "invalid_ts_import_attribute_key",
    "'resolution-mode' is not a valid key for an import attributes type.",
  ),
  (
    "parameter_initializer_in_signature",
    "A parameter initializer is only allowed in a function or constructor implementation.",
  ),
  (
    "required_parameter_after_optional_parameter",
    "A required parameter cannot follow an optional parameter.",
  ),
  (
    "jsx_expressions_may_not_use_the_comma_operator",
    "JSX expressions may not use the comma operator",
  ),
  ("import_alias_cannot_use_import_type", "An import alias cannot use 'import type'"),
  ("reserved_type_name", "* name cannot be '*'"),
  (
    "abstract_accessor_cannot_have_implementation",
    "Accessor '*' cannot have an implementation because it is marked abstract.",
  ),
  ("decorators_are_not_valid_here", "Decorators are not valid here."),
  (
    "decorator_on_overload",
    "A decorator can only decorate a method implementation, not an overload.",
  ),
  ("type_arguments_in_ts", "Type arguments can only be used in TypeScript files."),
  ("as_in_ts", "Type assertion expressions can only be used in TypeScript files."),
  ("satisfies_in_ts", "Type satisfaction expressions can only be used in TypeScript files."),
  ("optional_and_rest_tuple_member", "A tuple member cannot be both optional and rest."),
  (
    "optional_after_tuple_member_name",
    "A labeled tuple element is declared as optional with a question mark after the name and before the colon, rather than after the type.",
  ),
  ("modifier_in_ts", "The '*' modifier can only be used in TypeScript files."),
  ("optional_class_member_in_ts", "Optional class members can only be used in TypeScript files."),
  ("implements_clause_in_ts", "'implements' clauses can only be used in TypeScript files."),
  ("implementation_in_ambient", "An implementation cannot be declared in ambient contexts."),
  ("generator_in_ambient_context", "Generators are not allowed in an ambient context."),
  ("overload_signature_generator", "An overload signature cannot be declared as a generator."),
  (
    "initializers_not_allowed_in_ambient_contexts",
    "Initializers are not allowed in ambient contexts.",
  ),
  ("trailing_comma_not_allowed", "Trailing comma not allowed."),
  (
    "reg_exp_flag_u_and_v",
    "The 'u' and 'v' regular expression flags cannot be enabled at the same time",
  ),
  ("setter_with_parameters", "A 'set' accessor must have exactly one parameter."),
  ("setter_with_rest_parameter", "A 'set' accessor cannot have rest parameter."),
  ("setter_with_initializer", "A 'set' accessor cannot have an initializer."),
  ("getter_parameters", "A 'get' accessor must not have any formal parameters."),
  ("setter_with_optional_parameter", "A 'set' accessor cannot have an optional parameter."),
  (
    "accessor_cannot_have_this_parameter",
    "'get' and 'set' accessors cannot declare 'this' parameters.",
  ),
  (
    "variable_declarator_definite",
    "Declarations with initializers cannot also have definite assignment assertions.",
  ),
  (
    "variable_declarator_definite_type_assertion",
    "Declarations with definite assignment assertions must also have type annotations.",
  ),
  ("invalid_rest_assignment_target", "Invalid rest element target in destructuring assignment"),
  (
    "jsx_attribute_value_empty_expression",
    "JSX attributes must only be assigned a non-empty 'expression'.",
  ),
  ("duplicate_import_attribute_key", "Duplicate import attribute key `*`"),
  ("default_import_not_allowed_in_defer", "Default imports are not allowed in a deferred import."),
  ("named_import_not_allowed_in_defer", "Named imports are not allowed in a deferred import."),
  (
    "only_default_import_allowed_in_source_phase",
    "Only a single default import is allowed in a source phase import.",
  ),
  (
    "jsx_type_assertion_in_mts_cts",
    "This syntax is reserved in files with the .mts or .cts extension. Use an `as` expression instead.",
  ),
  (
    "jsx_type_parameter_in_mts_cts",
    "This syntax is reserved in files with the .mts or .cts extension. Add a trailing comma or explicit constraint.",
  ),
  ("duplicate_export", "Duplicated export '*'"),
  ("duplicate_default_export", "A module cannot have multiple default exports."),
];

/// Gets if the message is for an error that the parser recovers from without losing any
/// of the code.
pub(super) fn is_harmless_error(message: &str) -> bool {
  HARMLESS_ERRORS.iter().any(|(_, pattern)| matches_pattern(message, pattern))
}

/// Gets if the text matches the pattern, where a `*` in the pattern matches any text.
fn matches_pattern(text: &str, pattern: &str) -> bool {
  let Some((prefix, rest)) = pattern.split_once('*') else {
    return text == pattern;
  };
  let Some(mut text) = text.strip_prefix(prefix) else {
    return false;
  };
  let mut parts = rest.split('*').peekable();
  while let Some(part) = parts.next() {
    if parts.peek().is_none() {
      return text.ends_with(part);
    }
    match text.find(part) {
      Some(index) => text = &text[index + part.len()..],
      None => return false,
    }
  }
  true
}

#[cfg(test)]
#[path = "../../tests/token_counts/mod.rs"]
mod token_counts;

#[cfg(test)]
mod test {
  use std::collections::BTreeMap;
  use std::collections::BTreeSet;
  use std::path::Path;
  use std::path::PathBuf;
  use std::process::Command;

  use oxc_allocator::Allocator;

  use super::*;
  use crate::FormatTextOptions;
  use crate::configuration::ConfigurationBuilder;
  use crate::format_text;
  use crate::parsing::ParseOptions;
  use crate::parsing::ParsedProgram;
  use crate::parsing::parse_program;

  /// The names of the errors in oxc's parser that aren't formatted through, which are fatal, lose
  /// or change some of the code, or haven't been seen to be harmless.
  const UNSUPPORTED_ERRORS: &[&str] = &[
    "overlong_source",
    "file_appears_to_be_binary",
    "flow",
    "unexpected_token",
    "illegal_abstract_modifier",
    "merge_conflict_marker",
    "jsx_in_non_jsx",
    "expect_token",
    "expect_closing",
    "expect_closing_or_separator",
    "expect_conditional_alternative",
    "unicode_escape_sequence",
    "invalid_character",
    "invalid_number_end",
    "unterminated_multi_line_comment",
    "unterminated_string",
    "reg_exp_flag",
    "reg_exp_flag_twice",
    "unexpected_end",
    "unexpected_jsx_end",
    "unterminated_reg_exp",
    "invalid_number",
    "escaped_keyword",
    "auto_semicolon_insertion",
    "extends_clause_already_seen",
    "extends_clause_must_precede_implements",
    "classes_can_only_extend_single_class",
    "implements_clause_already_seen",
    "const_class_member",
    "binding_rest_element_last",
    "rest_parameter_last",
    "spread_last_element",
    "invalid_binding_rest_element",
    "invalid_arrow_function_parameter",
    "a_rest_parameter_cannot_be_optional",
    "invalid_assignment",
    "invalid_lhs_assignment",
    "invalid_new_optional_chain",
    "for_await",
    "optional_accessor_property",
    "constructor_accessor",
    "identifier_async",
    "identifier_generator",
    "identifier_expected",
    "identifier_reserved_word",
    "declare_constructor",
    "field_constructor",
    "export_lone_surrogate",
    "empty_parenthesized_expression",
    "optional_chain_tagged_template",
    "ts_constructor_this_parameter",
    "ts_arrow_function_this_parameter",
    "ts_string_literal_expected",
    "v8_intrinsic_spread_elem",
    "return_statement_only_in_function_body",
    "using_declaration_cannot_be_exported",
    "jsx_element_no_match",
    "jsx_fragment_no_match",
    "adjacent_jsx_elements",
    "cover_initialized_name",
    "invalid_import_property",
    "new_target",
    "unexpected_private_identifier",
    "import_arguments",
    "dynamic_import_argument_spread",
    "rest_element_property_name",
    "import_requires_a_specifier",
    "declare_modifier_on_import",
    "modifier_cannot_be_used_here",
    "accessor_only_on_property_declaration",
    "modifier_only_on_property_declaration_or_index_signature",
    "accessibility_modifier_already_seen",
    "modifier_already_seen",
    "cannot_appear_on_class_elements",
    "cannot_appear_on_a_type_member",
    "cannot_appear_on_a_type_parameter",
    "can_only_appear_on_a_type_parameter_of_a_class_interface_or_type_alias",
    "cannot_appear_on_a_parameter",
    "cannot_appear_on_an_index_signature",
    "accessor_modifier",
    "computed_property_names_not_allowed_in_enums",
    "enum_member_cannot_have_numeric_name",
    "index_signature_one_parameter",
    "index_signature_question_mark",
    "index_signature_type_annotation",
    "unexpected_export",
    "decorators_in_export_and_class",
    "rest_after_tuple_member_name",
    "parameter_modifiers_in_ts",
    "interface_implements",
    "interface_extend",
    "empty_extends_clause",
    "invalid_assignment_target_default_value_operator",
    "modifiers_cannot_appear_here",
    "expect_function_body",
    "expect_switch_clause",
    "unexpected_optional_declaration",
    "identifier_expected_after_question_dot",
    "identifier_expected_jsx_no_hyphen",
    "import_attribute_value_must_be_string_literal",
    "ts_import_type_options_expected_with",
    "ts_import_type_options_invalid_key",
    "ts_import_type_options_no_spread",
    // fatal since oxc 0.165
    "class_declaration",
    // the `readonly` modifier isn't in the ast
    "import_attribute_cannot_be_readonly",
    // a template literal value is replaced with an empty string
    "ts_import_attribute_value_must_be_string_literal",
    // the modifiers of a getter or setter signature aren't in the ast
    "ts_property_or_signature_expected",
  ];

  /// Code with each of the harmless errors: the name of the error, the file name, and the code.
  const HARMLESS_SAMPLES: &[(&str, &str, &str)] = &[
    ("private_identifier_in_property_name", "file.js", "({ #a: 1 });"),
    ("private_identifier_in_property_name", "file.js", "const { #a: b } = c;"),
    ("private_identifier_in_property_name", "file.ts", "interface A { #a: b }"),
    ("private_identifier_in_property_name", "file.ts", "type A = { #a(): b };"),
    ("html_comment_in_module", "file.mjs", "a;\n<!-- b\nc;"),
    ("unexpected_trailing_comma", "file.ts", "type A = (a, ...b,) => c;"),
    ("unexpected_trailing_comma", "file.js", "(a, ...b,) => c;"),
    ("unexpected_trailing_comma", "file.js", "function f(...a,) {}"),
    ("unexpected_trailing_comma", "file.js", "const [...a,] = b;"),
    ("unexpected_trailing_comma", "file.js", "[...a,] = b;"),
    ("unexpected_trailing_comma", "file.js", "const {...a,} = b;"),
    ("unexpected_trailing_comma", "file.js", "({...a,} = b);"),
    ("invalid_escape_sequence", "file.js", "a = \"\\u{110000}\";"),
    ("invalid_escape_sequence", "file.js", "a = \"\\xg\";"),
    ("invalid_escape_sequence", "file.js", "a = \"\\u00g\";"),
    ("invalid_numeric_separator", "file.js", "a = 1_;"),
    ("invalid_numeric_separator", "file.js", "a = 1_.0;"),
    ("invalid_numeric_separator", "file.js", "a = 1_n;"),
    ("invalid_numeric_separator", "file.js", "a = 1e1_;"),
    ("lineterminator_before_arrow", "file.js", "(a)\n=> b;"),
    ("lineterminator_before_arrow", "file.js", "a\n=> b;"),
    ("lineterminator_before_arrow", "file.js", "async (a)\n=> b;"),
    ("lineterminator_before_arrow", "file.js", "(a) // c\n=> b;"),
    ("invalid_destructuring_declaration", "file.js", "const { a };"),
    ("invalid_destructuring_declaration", "file.js", "let [a], b;"),
    ("missing_initializer_in_const", "file.js", "const a;"),
    ("missing_initializer_in_const", "file.ts", "const a: b, c;"),
    ("lexical_declaration_single_statement", "file.js", "while (a) const b = 1;"),
    ("lexical_declaration_single_statement", "file.js", "if (a) using b = c;"),
    ("export_assignment_in_namespace", "file.ts", "namespace A { export = b; }"),
    ("import_in_namespace", "file.ts", "namespace A { import b from \"c\"; }"),
    ("import_in_namespace", "file.ts", "namespace A { import b = require(\"c\"); }"),
    ("export_in_namespace", "file.ts", "namespace A { export { b }; export * from \"c\"; }"),
    ("default_export_in_namespace", "file.ts", "namespace A { export default b; }"),
    ("global_export_in_namespace", "file.ts", "namespace A { export as namespace B; }"),
    ("statement_in_ambient_context", "file.ts", "declare namespace A { b(); if (c) {} }"),
    ("statement_in_ambient_context", "file.d.ts", "a();"),
    (
      "declare_in_ambient_context",
      "file.ts",
      "declare namespace A { declare const b; declare function c(); declare class D {} declare namespace E {} declare enum F {} declare type G = H; declare interface I {} }",
    ),
    ("quoted_module_name_only_allowed_in_ambient_module", "file.ts", "module \"a\" { b; }"),
    (
      "quoted_module_name_only_allowed_in_ambient_module",
      "file.ts",
      "namespace A { module \"a\" {} }",
    ),
    ("declaration_single_statement", "file.ts", "if (a) type B = C;"),
    ("declaration_single_statement", "file.ts", "if (a) interface B {}"),
    ("declaration_single_statement", "file.ts", "while (a) enum B {}"),
    ("declaration_single_statement", "file.ts", "if (a) namespace B {}"),
    ("declaration_single_statement", "file.ts", "if (a) declare const b;"),
    ("declaration_single_statement", "file.ts", "if (a) abstract class B {}"),
    ("const_type_parameter", "file.ts", "interface A<const T> {}"),
    ("const_type_parameter", "file.ts", "type A<const T> = T;"),
    ("async_function_declaration", "file.js", "if (a) async function b() {}"),
    ("async_function_declaration", "file.js", "a: async function b() {}"),
    ("generator_function_declaration", "file.js", "if (a) function* b() {}"),
    ("await_expression", "file.js", "function f() { await a; }"),
    ("await_expression", "file.js", "function f() { await using a = b; }"),
    ("for_await_statement", "file.js", "function f() { for await (const a of b) {} }"),
    ("yield_expression", "file.js", "function f() { yield a; }"),
    ("required_element_cannot_follow_optional_element", "file.ts", "type A = [a?, b];"),
    ("type_only_import_default_and_named", "file.ts", "import type a, { b } from \"c\";"),
    ("type_only_import_default_and_named", "file.ts", "import type a, * as b from \"c\";"),
    ("assignment_is_not_simple", "file.js", "[a] += b;"),
    ("assignment_is_not_simple", "file.js", "({ a } *= b);"),
    ("assignment_is_not_simple", "file.js", "[a] &&= b;"),
    ("assignment_is_not_simple", "file.js", "({ a: b, ...c } ||= d);"),
    ("decorator_expression_not_parenthesized", "file.ts", "@a?.b class C {}"),
    ("decorator_expression_not_parenthesized", "file.ts", "@a?.() class C {}"),
    ("decorator_expression_not_parenthesized", "file.ts", "@a?.[b]() class C {}"),
    ("decorator_arguments_outside_parentheses", "file.js", "@(a)(b) class C {}"),
    ("decorator_expression_not_parenthesized", "file.js", "@a().b class C {}"),
    ("for_loop_async_of", "file.js", "for (async of a) {}"),
    ("for_loop_let_reserved_word", "file.js", "for (let.a of b) {}"),
    ("new_dynamic_import", "file.js", "new import(\"a\");"),
    ("new_dynamic_import", "file.js", "new import(\"a\")(b);"),
    ("new_super", "file.js", "class A extends B { constructor() { new super(); } }"),
    ("new_super", "file.js", "class A extends B { m() { new super(a); } }"),
    ("private_name_constructor", "file.js", "class A { #constructor; }"),
    ("private_name_constructor", "file.js", "class A { #constructor() {} }"),
    ("static_prototype", "file.js", "class A { static prototype; }"),
    ("static_prototype", "file.js", "class A { static prototype() {} static get \"prototype\"() {} }"),
    ("constructor_getter_setter", "file.js", "class A { get constructor() {} }"),
    ("constructor_getter_setter", "file.js", "class A { set constructor(a) {} }"),
    ("constructor_async", "file.js", "class A { async constructor() {} }"),
    ("constructor_async", "file.js", "class A { async *constructor() {} }"),
    ("optional_definite_property", "file.ts", "class A { a?!: b; }"),
    ("definite_assignment_assertion_not_permitted", "file.ts", "declare let a!: b;"),
    (
      "definite_assignment_assertion_not_permitted",
      "file.ts",
      "class A { static a!: b; declare c!: d; }",
    ),
    (
      "definite_assignment_assertion_not_permitted",
      "file.ts",
      "abstract class A { abstract a!: b; abstract accessor c!: d; }",
    ),
    ("constructor_generator", "file.js", "class A { *constructor() {} }"),
    ("constructor_return_type", "file.ts", "class A { constructor(): b {} }"),
    ("export_named_string", "file.js", "export { \"a\" };"),
    ("export_named_string", "file.js", "export { \"a\" as b };"),
    ("export_reserved_word", "file.js", "export { if };"),
    ("export_reserved_word", "file.js", "export { if as a };"),
    ("template_literal", "file.js", "`\\u`;"),
    ("template_literal", "file.js", "`a \\xg ${b} \\1`;"),
    ("illegal_newline", "file.js", "throw\na;"),
    ("illegal_newline", "file.js", "throw // b\na;"),
    ("ts_constructor_type_parameter", "file.ts", "class A { constructor<T>() {} }"),
    ("ts_empty_type_parameter_list", "file.ts", "function f<>() {}"),
    ("ts_empty_type_parameter_list", "file.ts", "class A<> {}"),
    ("ts_empty_type_parameter_list", "file.ts", "type A<> = B;"),
    ("ts_empty_type_parameter_list", "file.ts", "type A = <>() => B;"),
    ("ts_empty_type_parameter_list", "file.ts", "interface A<> { <>(): b; m<>(): c }"),
    ("ts_empty_type_argument_list", "file.ts", "f<>();"),
    ("ts_empty_type_argument_list", "file.ts", "new A<>();"),
    ("ts_empty_type_argument_list", "file.ts", "type A = B<>;"),
    ("ts_empty_type_argument_list", "file.ts", "class A extends B<> {}"),
    ("ts_empty_type_argument_list", "file.ts", "a<>`b`;"),
    ("ts_empty_type_argument_list", "file.ts", "type A = typeof b<>;"),
    ("ts_empty_type_argument_list", "file.tsx", "<A<> />;"),
    ("ts_empty_type_argument_list", "file.ts", "type A = import(\"b\")<>;"),
    ("ts_instantiation_expression_cannot_be_followed_by_property_access", "file.ts", "a<b>.c;"),
    ("ts_instantiation_expression_cannot_be_followed_by_property_access", "file.ts", "a<b>?.c;"),
    ("ts_instantiation_expression_cannot_be_followed_by_property_access", "file.ts", "new a<b>.c();"),
    ("unexpected_super", "file.js", "super;"),
    ("unexpected_super", "file.js", "class A extends B { m() { super + 1; super?.a; super`a`; } }"),
    ("unexpected_super", "file.ts", "class A extends B { m() { super<a>(); super!.b; } }"),
    ("super_private", "file.js", "class A extends B { #a; m() { super.#a; } }"),
    ("expect_function_name", "file.js", "function () {}"),
    ("expect_function_name", "file.js", "async function* () {}"),
    ("expect_catch_finally", "file.js", "try { a; }"),
    ("a_set_accessor_cannot_have_a_return_type_annotation", "file.ts", "class A { set a(b): c {} }"),
    ("a_set_accessor_cannot_have_a_return_type_annotation", "file.ts", "interface A { set a(b): c }"),
    ("a_set_accessor_cannot_have_a_return_type_annotation", "file.ts", "({ set a(b): c {} });"),
    ("accessor_cannot_have_type_parameters", "file.ts", "class A { get a<T>() {} set a<T>(b) {} }"),
    ("accessor_cannot_have_type_parameters", "file.ts", "({ get a<T>() {}, set a<T>(b) {} });"),
    ("return_statement_in_class_static_block", "file.js", "class A { static { return a; } }"),
    ("invalid_identifier_in_using_declaration", "file.js", "using { a } = b;"),
    ("invalid_identifier_in_using_declaration", "file.js", "await using { a } = c;"),
    ("invalid_identifier_in_using_declaration", "file.js", "using a = b, [c] = d;"),
    (
      "await_using_declaration_not_allowed_in_for_in_statement",
      "file.js",
      "for (await using a in b) {}",
    ),
    ("using_declaration_not_allowed_in_for_in_statement", "file.js", "for (using a in b) {}"),
    ("multiple_declarations_in_for_loop_head", "file.js", "for (let a, b of c) {}"),
    ("multiple_declarations_in_for_loop_head", "file.js", "for (const a = 1, b in c) {}"),
    ("initializer_in_for_in_lexical_declaration", "file.js", "for (let a = 1 in b) {}"),
    ("using_declarations_must_be_initialized", "file.js", "using a;"),
    ("using_declarations_must_be_initialized", "file.js", "await using a, b = c;"),
    (
      "using_declaration_not_allowed_in_switch_bare_case",
      "file.js",
      "switch (a) { case b: using c = d; }",
    ),
    (
      "await_using_declaration_not_allowed_in_switch_bare_case",
      "file.js",
      "switch (a) { default: await using c = d; }",
    ),
    (
      "using_declarations_not_allowed_in_ambient_contexts",
      "file.ts",
      "declare namespace A { using a = b; }",
    ),
    (
      "await_using_declarations_not_allowed_in_ambient_contexts",
      "file.ts",
      "declare namespace A { await using a = b; }",
    ),
    ("new_target_outside_function", "file.js", "new.target;"),
    ("switch_multiple_default_clause", "file.js", "switch (a) { default: b; default: c; }"),
    ("import_meta", "file.cjs", "import.meta;"),
    ("a_rest_element_cannot_have_an_initializer", "file.js", "const [...a = b] = c;"),
    ("a_rest_parameter_cannot_have_an_initializer", "file.js", "function f(...a = b) {}"),
    ("a_rest_parameter_cannot_have_an_initializer", "file.js", "(...a = b) => c;"),
    ("top_level", "file.js", "function f() { import a from \"b\"; }"),
    ("top_level", "file.js", "{ export const a = 1; }"),
    ("top_level", "file.js", "if (a) import \"b\";"),
    ("module_code", "file.cjs", "import a from \"b\";"),
    ("module_code", "file.cjs", "export const a = 1;"),
    (
      "modifier_must_precede_other_modifier",
      "file.ts",
      "class A { readonly public a; override static b; async static c() {} }",
    ),
    ("modifier_must_precede_other_modifier", "file.ts", "abstract declare class A {}"),
    (
      "modifier_must_precede_other_modifier",
      "file.ts",
      "class A { constructor(readonly public a, override private b) {} }",
    ),
    (
      "modifier_must_precede_other_modifier",
      "file.ts",
      "class A { accessor static a; declare public b; abstract protected c; async override d() {} }",
    ),
    ("modifier_must_precede_other_modifier", "file.ts", "class A { readonly static [a: string]: b }"),
    (
      "modifier_must_precede_other_modifier",
      "file.ts",
      "class A { readonly override a; accessor override b; }",
    ),
    (
      "modifier_cannot_be_used_with_other_modifier",
      "file.ts",
      "abstract class A { static abstract a(); abstract async b(); private abstract c; declare override d; }",
    ),
    (
      "modifier_cannot_be_used_with_other_modifier",
      "file.ts",
      "abstract class A { abstract static a; abstract private b; async abstract c(); override declare d; static override e; }",
    ),
    (
      "modifier_cannot_be_used_in_ambient_context",
      "file.ts",
      "class A extends B { override declare c; }",
    ),
    (
      "a_parameter_cannot_have_question_mark_and_initializer",
      "file.ts",
      "function f(a? = 1, b?: c = 2) {}",
    ),
    ("a_parameter_cannot_have_question_mark_and_initializer", "file.ts", "(a? = 1) => b;"),
    (
      "a_parameter_cannot_have_question_mark_and_initializer",
      "file.ts",
      "class A { constructor(public a? = 1) {} }",
    ),
    ("a_parameter_cannot_have_question_mark_and_initializer", "file.ts", "(a?: b = 1) => c;"),
    (
      "parameter_property_cannot_be_binding_pattern",
      "file.ts",
      "class A { constructor(public { a }, private [b]) {} }",
    ),
    (
      "constructor_cannot_be_parameter_property_name",
      "file.ts",
      "class A { constructor(public constructor) {} }",
    ),
    ("readonly_in_array_or_tuple_type", "file.ts", "type A = readonly B;"),
    (
      "accessibility_modifier_on_private_property",
      "file.ts",
      "class A { private #a; public #b() {} static protected #c; private accessor #d; }",
    ),
    ("type_modifier_on_named_type_import", "file.ts", "import type { type a } from \"b\";"),
    ("type_modifier_on_named_type_export", "file.ts", "export type { type a };"),
    ("index_signature_parameter_type", "file.ts", "class A { static [a: boolean]: c }"),
    ("index_signature_parameter_literal_type", "file.ts", "interface A { [a: \"b\"]: c }"),
    ("mixed_coalesce", "file.js", "a || b ?? c;"),
    ("mixed_coalesce", "file.js", "a ?? b && c;"),
    ("unary_exponentiation_left_operand", "file.js", "-a ** b;"),
    ("unary_exponentiation_left_operand", "file.js", "typeof a ** b;"),
    ("unary_exponentiation_left_operand", "file.js", "async function f() { await a ** b; }"),
    ("type_assertion_exponentiation_left_operand", "file.ts", "<a>b ** c;"),
    ("import_equals_can_only_be_used_in_typescript_files", "file.js", "import a = require(\"b\");"),
    ("import_equals_can_only_be_used_in_typescript_files", "file.js", "export import a = b.c;"),
    (
      "abstract_method_cannot_have_implementation",
      "file.ts",
      "abstract class A { abstract a() { b; } }",
    ),
    (
      "abstract_property_cannot_have_initializer",
      "file.ts",
      "abstract class A { abstract a = 1; abstract accessor b = 2; }",
    ),
    (
      "modifier_with_private_identifier",
      "file.ts",
      "abstract class A { abstract #a; abstract #b(); declare #c; }",
    ),
    ("class_implements", "file.ts", "class A implements this, true {}"),
    ("escaped_jsx_identifier", "file.jsx", "<\\u0061b />;"),
    (
      "invalid_ts_import_attribute_key",
      "file.ts",
      "declare module \"a\" with { \"resolution-mode\": \"import\" } {}",
    ),
    ("parameter_initializer_in_signature", "file.ts", "function f(a = 1): void;"),
    (
      "parameter_initializer_in_signature",
      "file.ts",
      "interface A { m(a = 1): void; new (b = 2): A; }",
    ),
    ("required_parameter_after_optional_parameter", "file.ts", "function f(a?, b) {}"),
    ("required_parameter_after_optional_parameter", "file.ts", "(a?, b) => c;"),
    ("jsx_expressions_may_not_use_the_comma_operator", "file.jsx", "<a b={c, d}>{e, f}</a>;"),
    ("import_alias_cannot_use_import_type", "file.ts", "import type A = B.C;"),
    ("import_alias_cannot_use_import_type", "file.ts", "export import type A = B.C;"),
    ("reserved_type_name", "file.ts", "type string = a;"),
    ("reserved_type_name", "file.ts", "interface any {}"),
    ("reserved_type_name", "file.ts", "class A {} type undefined = 1;"),
    (
      "abstract_accessor_cannot_have_implementation",
      "file.ts",
      "abstract class A { abstract get a() { b; } abstract set a(c) {} }",
    ),
    ("decorators_are_not_valid_here", "file.ts", "function f(@a b) {}"),
    ("decorators_are_not_valid_here", "file.ts", "({ m(@a b) {} });"),
    ("decorators_are_not_valid_here", "file.ts", "const f = function(@a b) {};"),
    ("decorator_on_overload", "file.ts", "class A { @a m(); m() {} }"),
    ("type_arguments_in_ts", "file.js", "class A extends B<C> {}"),
    ("as_in_ts", "file.js", "a as b;"),
    ("satisfies_in_ts", "file.js", "a satisfies b;"),
    ("optional_and_rest_tuple_member", "file.ts", "type A = [...a?: b];"),
    ("optional_after_tuple_member_name", "file.ts", "type A = [a: b?];"),
    ("optional_after_tuple_member_name", "file.ts", "type A = [a?: b?];"),
    (
      "modifier_in_ts",
      "file.js",
      "class A { public a; readonly b; private c() {} declare d; abstract e; override f() {} }",
    ),
    ("optional_class_member_in_ts", "file.js", "class A { a?; b?() {} }"),
    ("implements_clause_in_ts", "file.js", "class A implements B {}"),
    ("implementation_in_ambient", "file.ts", "declare function f() { a; }"),
    (
      "implementation_in_ambient",
      "file.ts",
      "declare class A { m() { a; } constructor() {} get b() { c; } }",
    ),
    ("generator_in_ambient_context", "file.ts", "declare function* f();"),
    ("generator_in_ambient_context", "file.ts", "declare class A { *m(); }"),
    ("overload_signature_generator", "file.ts", "function* f();"),
    ("overload_signature_generator", "file.ts", "class A { *m(); }"),
    ("initializers_not_allowed_in_ambient_contexts", "file.ts", "declare let a = 1;"),
    (
      "initializers_not_allowed_in_ambient_contexts",
      "file.ts",
      "declare class A { b = 1; static c: d = 2; }",
    ),
    ("initializers_not_allowed_in_ambient_contexts", "file.ts", "class A { declare b = 1; }"),
    ("trailing_comma_not_allowed", "file.ts", "interface A extends B, {}"),
    ("reg_exp_flag_u_and_v", "file.js", "/a/uv;"),
    ("setter_with_parameters", "file.ts", "class A { set a() {} set b(c, d) {} }"),
    ("setter_with_parameters", "file.ts", "interface A { set a(); set b(c, d) }"),
    ("setter_with_parameters", "file.ts", "({ set a() {}, set b(c, d) {} });"),
    ("setter_with_rest_parameter", "file.ts", "class A { set a(...b) {} }"),
    ("setter_with_rest_parameter", "file.ts", "interface A { set a(...b) }"),
    ("setter_with_rest_parameter", "file.ts", "({ set a(...b) {} });"),
    ("setter_with_initializer", "file.ts", "declare class A { set a(b = 1) }"),
    ("setter_with_initializer", "file.ts", "class A { set a(b = 1); }"),
    ("getter_parameters", "file.ts", "class A { get a(b) {} }"),
    ("getter_parameters", "file.ts", "interface A { get a(b): c }"),
    ("getter_parameters", "file.ts", "({ get a(b, ...c) {} });"),
    ("setter_with_optional_parameter", "file.ts", "class A { set a(b?) {} }"),
    ("setter_with_optional_parameter", "file.ts", "interface A { set a(b?: c) }"),
    (
      "accessor_cannot_have_this_parameter",
      "file.ts",
      "interface A { get a(this: B): c; set a(this: B, b) }",
    ),
    ("variable_declarator_definite", "file.ts", "let a!: b = 1;"),
    ("variable_declarator_definite", "file.ts", "class A { a!: b = 1; accessor c!: d = 2; }"),
    ("variable_declarator_definite_type_assertion", "file.ts", "let a!, b!;"),
    ("variable_declarator_definite_type_assertion", "file.ts", "class A { a!; accessor c!; }"),
    ("invalid_rest_assignment_target", "file.js", "({ ...{ a } } = b);"),
    ("invalid_rest_assignment_target", "file.js", "({ ...[a] } = b);"),
    ("jsx_attribute_value_empty_expression", "file.jsx", "<a b={} />;"),
    ("jsx_attribute_value_empty_expression", "file.jsx", "<a b={/* c */} />;"),
    ("duplicate_import_attribute_key", "file.js", "import \"a\" with { b: \"c\", b: \"d\" };"),
    ("default_import_not_allowed_in_defer", "file.js", "import defer a from \"b\";"),
    ("named_import_not_allowed_in_defer", "file.js", "import defer { a } from \"b\";"),
    ("only_default_import_allowed_in_source_phase", "file.js", "import source { a } from \"b\";"),
    ("only_default_import_allowed_in_source_phase", "file.js", "import source * as a from \"b\";"),
    ("jsx_type_assertion_in_mts_cts", "file.mts", "<a>b;"),
    ("jsx_type_parameter_in_mts_cts", "file.mts", "<a>(b) => c;"),
    ("jsx_type_parameter_in_mts_cts", "file.cts", "const f = async <a>(b) => c;"),
    ("duplicate_export", "file.js", "const a = 1;\nexport { a };\nexport { b as a };"),
    ("duplicate_default_export", "file.js", "export default a;\nexport default b;"),
  ];

  #[test]
  fn lists_every_error_in_oxc_parser() {
    let errors = OxcErrors::load();
    // ensure that the source was understood
    assert!(errors.messages.len() > 200, "Only found {} errors.", errors.messages.len());
    assert_eq!(
      errors.files_creating_errors,
      BTreeSet::from(["diagnostics.rs".to_string()]),
      "Only expected diagnostics.rs to create errors."
    );

    let names = errors.messages.keys().map(|name| name.as_str()).collect::<BTreeSet<_>>();
    let harmless = HARMLESS_ERRORS.iter().map(|(name, _)| *name).collect::<BTreeSet<_>>();
    let unsupported = UNSUPPORTED_ERRORS.iter().copied().collect::<BTreeSet<_>>();
    let listed = harmless.union(&unsupported).copied().collect::<BTreeSet<_>>();
    assert_eq!(
      names.difference(&listed).collect::<Vec<_>>(),
      Vec::<&&str>::new(),
      "These need to be listed. Add them to HARMLESS_ERRORS with samples if the parser keeps all the code or otherwise to UNSUPPORTED_ERRORS."
    );
    assert_eq!(
      listed.difference(&names).collect::<Vec<_>>(),
      Vec::<&&str>::new(),
      "These are no longer in oxc."
    );
    assert_eq!(
      harmless.intersection(&unsupported).collect::<Vec<_>>(),
      Vec::<&&str>::new(),
      "These are listed as both."
    );

    for (name, pattern) in HARMLESS_ERRORS {
      let message = &errors.messages[*name];
      assert!(matches_pattern(pattern, message), "The message of {name} changed to: {message}");
    }
    // an unsupported error can't have a message that's considered harmless
    for name in UNSUPPORTED_ERRORS {
      let message = &errors.messages[*name];
      assert!(!is_harmless_error(message), "{name} has the same message as a harmless error: {message}");
    }
  }

  #[test]
  fn formats_through_harmless_errors_without_losing_code() {
    let mut seen = BTreeSet::new();
    for (name, file_name, text) in HARMLESS_SAMPLES {
      let allocator = Allocator::default();
      let source = parse(&allocator, file_name, text).unwrap_or_else(|err| panic!("{name} didn't parse: {text}\n{err}"));
      let is_sampled = source.diagnostics.iter().any(|d| {
        HARMLESS_ERRORS
          .iter()
          .any(|(error_name, pattern)| error_name == name && matches_pattern(d.message(), pattern))
      });
      assert!(is_sampled, "Expected the error {name} for: {text}");
      seen.insert(*name);

      let formatted = format(file_name, text);
      let formatted_allocator = Allocator::default();
      let formatted_source =
        parse(&formatted_allocator, file_name, &formatted).unwrap_or_else(|err| panic!("{name} formatted to invalid code: {formatted}\n{err}"));
      let mut lost = token_counts::get_lost(&count(&source), &count(&formatted_source));
      // formatting removes these because they're redundant
      if matches!(*name, "type_modifier_on_named_type_import" | "type_modifier_on_named_type_export") {
        lost.retain(|token| token != "type");
      }
      assert!(lost.is_empty(), "{name} lost {lost:?} from: {text}\n{formatted}");
      assert_eq!(format(file_name, &formatted), formatted, "{name} changed when formatted again");
    }
    let names = HARMLESS_ERRORS.iter().map(|(name, _)| *name).collect::<BTreeSet<_>>();
    assert_eq!(names.difference(&seen).collect::<Vec<_>>(), Vec::<&&str>::new(), "These need a sample.");
  }

  #[test]
  fn matches_patterns() {
    assert!(matches_pattern("a", "a"));
    assert!(!matches_pattern("ab", "a"));
    assert!(matches_pattern("a 'b' c", "a '*' c"));
    assert!(!matches_pattern("a 'b' d", "a '*' c"));
    assert!(matches_pattern("'a' b 'c' d", "'*' b '*' d"));
    assert!(!matches_pattern("'a' b", "'*' b '*' d"));
    assert!(matches_pattern("ab", "*b"));
    assert!(matches_pattern("ab", "a*"));
    assert!(!matches_pattern("a", "a*a"));
  }

  fn parse<'a>(allocator: &'a Allocator, file_name: &'a str, text: &'a str) -> crate::Result<ParsedProgram<'a>> {
    let options = ParseOptions {
      path: Path::new(file_name),
      extension: None,
      text,
    };
    parse_program(allocator, options)
  }

  fn format(file_name: &str, text: &str) -> String {
    let config = ConfigurationBuilder::new().build();
    let result = format_text(FormatTextOptions {
      path: Path::new(file_name),
      extension: None,
      text,
      config: &config,
      external_formatter: None,
      memory: &crate::FormatMemory::new(),
    });
    result.unwrap().unwrap_or_else(|| text.to_string())
  }

  fn count(parsed: &ParsedProgram) -> BTreeMap<String, usize> {
    token_counts::count(&parsed.program, &parsed.tokens)
  }

  /// The errors in the source code of the version of oxc's parser that's being used.
  struct OxcErrors {
    /// Name of each error to its message with a `*` in place of each argument.
    messages: BTreeMap<String, String>,
    files_creating_errors: BTreeSet<String>,
  }

  impl OxcErrors {
    fn load() -> Self {
      let src_dir = get_oxc_parser_dir().join("src");
      let text = std::fs::read_to_string(src_dir.join("diagnostics.rs")).unwrap().replace("\r\n", "\n");
      let (functions, macro_text) = text.split_once("\nparser_diagnostics! {\n").expect("Expected to find the errors.");
      let (macro_text, functions_after) = macro_text.split_once("\n}\n").expect("Expected to find the end of the errors.");
      let mut messages = BTreeMap::new();

      // each error is `name(args) => {`, its body, then `};` or `}`
      let mut lines = macro_text.lines();
      while let Some(line) = lines.next() {
        let Some(declaration) = line.strip_prefix("    ").filter(|line| line.starts_with(|c: char| c.is_ascii_lowercase())) else {
          continue;
        };
        assert!(declaration.ends_with("=> {"), "Didn't understand: {declaration}");
        let name = declaration.split_once('(').unwrap().0;
        let body = lines.by_ref().take_while(|line| !line.starts_with("    }")).collect::<Vec<_>>().join("\n");
        let previous = messages.insert(name.to_string(), get_message(&body));
        assert!(previous.is_none(), "{name} was found twice.");
      }
      // ensure none were missed
      assert_eq!(messages.len(), macro_text.matches("=> {\n        ").count() - count_match_arms(macro_text));

      // some errors are created by functions
      for function in [functions, functions_after].iter().flat_map(|text| text.split("\npub fn ").skip(1)) {
        let body = function.split_once("\n}").unwrap().0;
        if body.contains("OxcDiagnostic::") || body.contains("ts_error(") {
          let name = function.split_once('(').unwrap().0;
          messages.insert(name.to_string(), get_message(body));
        }
      }

      let mut files_creating_errors = BTreeSet::new();
      visit_files(&src_dir, &mut |path| {
        let text = std::fs::read_to_string(path).unwrap();
        // leave out the tests, which are at the end of the files
        let text = text.split("#[cfg(test)]").next().unwrap();
        if ["OxcDiagnostic::error", "OxcDiagnostic::warn", "OxcDiagnostic::new", "ts_error("]
          .iter()
          .any(|t| text.contains(t))
        {
          files_creating_errors.insert(path.strip_prefix(&src_dir).unwrap().to_string_lossy().into_owned());
        }
      });

      Self {
        messages,
        files_creating_errors,
      }
    }
  }

  /// Gets the number of multi-line match arms within the bodies of the errors.
  fn count_match_arms(macro_text: &str) -> usize {
    macro_text
      .lines()
      .zip(macro_text.lines().skip(1))
      .filter(|(line, next)| line.starts_with("     ") && line.ends_with("=> {") && next.starts_with("        "))
      .count()
  }

  /// Gets the message in the code that creates an error.
  fn get_message(code: &str) -> String {
    let start = ["OxcDiagnostic::error(", "OxcDiagnostic::warn(", "ts_error("]
      .iter()
      .filter_map(|call| code.find(call).map(|index| index + call.len()))
      .min()
      .unwrap_or_else(|| panic!("Didn't find the message in: {code}"));
    let mut code = code[start..].trim_start();
    // the first argument of `ts_error` is the error code
    if let Some(rest) = code.strip_prefix('"').and_then(|rest| rest.split_once('"'))
      && rest.0.bytes().all(|c| c.is_ascii_digit())
    {
      code = rest.1.trim_start_matches(',').trim_start();
    } else if let Some(rest) = code.strip_prefix("code,") {
      code = rest.trim_start();
    }
    code = code.strip_prefix("format!(").unwrap_or(code).trim_start();
    let Some(literal) = code.strip_prefix('"') else {
      assert!(code.starts_with("MAX_LEN_ERROR"), "Didn't understand the message in: {code}");
      return "MAX_LEN_ERROR".to_string();
    };
    let mut message = String::new();
    let mut chars = literal.chars().peekable();
    while let Some(c) = chars.next() {
      match c {
        '"' => return message,
        // a line continuation
        '\\' if chars.peek() == Some(&'\n') => while chars.next_if(|c| c.is_whitespace()).is_some() {},
        '\\' => message.push(chars.next().unwrap()),
        '{' if chars.next_if_eq(&'{').is_some() => message.push('{'),
        '}' if chars.next_if_eq(&'}').is_some() => message.push('}'),
        '{' => {
          while chars.next().unwrap() != '}' {}
          message.push('*');
        }
        c => message.push(c),
      }
    }
    panic!("Didn't find the end of the message: {literal}");
  }

  fn get_oxc_parser_dir() -> PathBuf {
    let output = Command::new(env!("CARGO"))
      .args(["metadata", "--format-version", "1", "--manifest-path"])
      .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join("Cargo.toml"))
      .output()
      .unwrap();
    assert!(output.status.success(), "{}", String::from_utf8_lossy(&output.stderr));
    let metadata: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    let packages = metadata["packages"].as_array().unwrap();
    let packages = packages.iter().filter(|package| package["name"] == "oxc_parser").collect::<Vec<_>>();
    assert_eq!(packages.len(), 1, "Expected one version of oxc_parser.");
    let manifest_path = PathBuf::from(packages[0]["manifest_path"].as_str().unwrap());
    manifest_path.parent().unwrap().to_path_buf()
  }

  fn visit_files(dir: &Path, action: &mut impl FnMut(&Path)) {
    for entry in std::fs::read_dir(dir).unwrap() {
      let path = entry.unwrap().path();
      if path.is_dir() {
        visit_files(&path, action);
      } else if path.extension().is_some_and(|extension| extension == "rs") {
        action(&path);
      }
    }
  }
}
