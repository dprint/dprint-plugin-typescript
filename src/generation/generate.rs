use dprint_core::formatting::bumpalo;
use dprint_core::formatting::bumpalo::collections::CollectIn;
use dprint_core::formatting::condition_resolvers;
use dprint_core::formatting::conditions::*;
use dprint_core::formatting::ir_helpers::*;
use dprint_core::formatting::*;
use dprint_core_macros::sc;
use dprint_swc_ext::common::CommentsIterator;
use dprint_swc_ext::common::RootNode;
use dprint_swc_ext::common::SourcePos;
use dprint_swc_ext::common::SourceRange;
use dprint_swc_ext::common::SourceRanged;
use dprint_swc_ext::common::SourceRangedForSpanned;
use dprint_swc_ext::swc::common::comments::Comment;
use dprint_swc_ext::swc::common::comments::CommentKind;
use dprint_swc_ext::swc::parser::Syntax;
use dprint_swc_ext::swc::parser::token::BinOpToken;
use dprint_swc_ext::swc::parser::token::Token;
use dprint_swc_ext::swc::parser::token::TokenAndSpan;
use dprint_swc_ext::view::*;
use std::borrow::Cow;
use std::cell::Cell;
use std::cell::RefCell;

use super::imports::classify::classify_import;
use super::imports::partition::partition_indices;
use super::sorting::*;
use super::swc::get_flattened_bin_expr;
use super::swc::*;
use super::*;
use crate::configuration::*;
use crate::tailwind;
use crate::utils;

pub fn generate<'a>(
  arena: &'a Arena,
  program: Program<'a>,
  syntax: Syntax,
  config: &'a Configuration,
  external_formatter: Option<&'a ExternalFormatter<'a>>,
) -> crate::Result<PrintItems<'a>> {
  let program_node = program.into();
  let mut context = Context::new(
    arena,
    syntax,
    program.token_container().tokens,
    program_node,
    program,
    config,
    external_formatter,
  );
  let mut items = gen_node(program_node, &mut context);
  items.push_condition(if_true(
    "endOfFileNewLine",
    context
      .arena
      .alloc_resolver(|context| Some(context.writer_info.column_number > 0 || context.writer_info.line_number > 0)),
    Signal::NewLine.into_print_items(context.arena),
  ));

  #[cfg(debug_assertions)]
  context.assert_end_of_file_state();

  if let Some(diagnostic) = context.diagnostics.pop() {
    return Err(diagnostic.message.into());
  }

  if config.file_indent_level > 0 {
    Ok(with_indent_times(items, config.file_indent_level))
  } else {
    Ok(items)
  }
}

fn gen_node<'a>(node: Node<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_node_with_inner_gen(node, context, |items, _| items)
}

fn gen_node_with_inner_gen<'a>(
  node: Node<'a>,
  context: &mut Context<'a>,
  inner_gen: impl FnOnce(PrintItems<'a>, &mut Context<'a>) -> PrintItems<'a>,
) -> PrintItems<'a> {
  let node_kind = node.kind();
  // eprintln!("Node kind: {:?}", node_kind);
  // eprintln!("Text: {:?}", node.text());
  // eprintln!("Range: {:?}", node.range());

  // store info
  let past_current_node = std::mem::replace(&mut context.current_node, node);
  let parent_end = past_current_node.end();
  context.parent_stack.push(past_current_node);

  // handle decorators (since their starts can come before their parent)
  let mut items = handle_decorators_if_necessary(node, context);

  // now that decorators might have been generated, assert the node order to ensure comments are generated correctly
  #[cfg(debug_assertions)]
  assert_generated_in_order(node, context);

  // parse item
  let node_range = node.range();
  let node_start = node_range.start;
  let node_end = node_range.end;
  let mut has_ignore_comment = false;

  // the comments before the braces of a jsx spread attribute go outside them
  let is_jsx_spread_attr = is_jsx_spread_attr(node);
  let jsx_spread_attr_braces = get_jsx_spread_attr_braces(node, context);
  let mut jsx_spread_attr_as_is_range = None;
  let jsx_spread_attr_leading_comment_items = match jsx_spread_attr_braces {
    Some((open_brace, close_brace)) => {
      let leading_comments = context.comments.leading_comments_with_previous(open_brace.start());
      if get_has_ignore_comment(&leading_comments, node, context) {
        jsx_spread_attr_as_is_range = Some(SourceRange::new(open_brace.start(), close_brace.end()));
      }
      gen_comments_as_leading(&open_brace.range(), leading_comments, context)
    }
    None => PrintItems::new(context.arena),
  };

  // do not get the comments for modules as this will be handled in gen_statements, or for
  // an ignored jsx spread attribute because they're in its text
  if !matches!(node_kind, NodeKind::Module | NodeKind::Script) && jsx_spread_attr_as_is_range.is_none() {
    // get the leading comments
    if does_first_child_own_leading_comments_on_same_line(node, context) {
      // Some block comments should belong to the first child rather than the
      // parent node because their first child may end up on the next line.
      let leading_comments = node_start.leading_comments_fast(context.program);
      has_ignore_comment = get_has_ignore_comment(&leading_comments, node, context);
      let program = context.program;
      let node_start_line = node.start_line_fast(program);
      let leading_comments_on_previous_lines = leading_comments.take_while(|c| c.kind == CommentKind::Line || c.start_line_fast(program) < node_start_line);
      items.extend(gen_comment_collection(leading_comments_on_previous_lines, None, None, context));
    } else {
      let leading_comments = context.comments.leading_comments_with_previous(node_start);
      has_ignore_comment = get_has_ignore_comment(&leading_comments, node, context);
      items.extend(gen_comments_as_leading(&node_range, leading_comments, context));
    }
  }

  // generate the node
  if has_ignore_comment || jsx_spread_attr_as_is_range.is_some() {
    items.push_force_current_line_indentation();
    let (node_text, node_text_end) = if let Some(range) = jsx_spread_attr_as_is_range {
      // the braces of an ignored jsx spread attribute are kept as is too
      (range.text_fast(context.program), range.end)
    } else if node_kind == NodeKind::JSXText {
      // keep the leading text, but leave the trailing text to be formatted if on a separate line
      let node_text = node.text_fast(context.program);
      let end_trim = node_text.trim_end_matches(utils::is_jsx_whitespace_char);
      (if node_text[end_trim.len()..].contains('\n') { end_trim } else { node_text }, node_end)
    } else {
      (node.text_fast(context.program), node_end)
    };
    let node_items = gen_file_text_as_is(node_text, node_text_end, TrimLineEnds::No, context);
    items.extend(inner_gen(node_items, context));
  } else {
    items.extend(inner_gen(gen_node_inner(node, context), context));
  }

  // Get the trailing comments -- This needs to be done based on the parse
  // stack order because certain nodes like binary expressions are flattened
  if node_end != parent_end || matches!(context.parent().kind(), NodeKind::Module | NodeKind::Script) {
    let trailing_comments = context.comments.trailing_comments_with_previous(node_end);
    items.extend(gen_comments_as_trailing(&node_range, trailing_comments, context));
  }

  let items = if let Some((ln, isol)) = context.take_current_before_comments_start_info() {
    let mut new_items = PrintItems::new(context.arena);
    new_items.push_info(ln);
    new_items.push_info(isol);
    new_items.extend(items);
    new_items
  } else {
    items
  };

  // pop info
  context.current_node = context.parent_stack.pop();

  // swc has no representation of a JSX spread attribute and goes straight to the spread element,
  // so generate the braces here with the comments inside them inside and the others outside
  return if is_jsx_spread_attr {
    let mut jsx_spread_attr_items = jsx_spread_attr_leading_comment_items;
    if jsx_spread_attr_as_is_range.is_some() {
      jsx_spread_attr_items.extend(items);
    } else {
      jsx_spread_attr_items.extend(gen_as_jsx_expr_container(node.range(), items, context));
    }
    if let Some((_, close_brace)) = jsx_spread_attr_braces {
      let trailing_comments = context.comments.trailing_comments_with_previous(close_brace.end());
      jsx_spread_attr_items.extend(gen_comments_as_trailing(&close_brace.range(), trailing_comments, context));
    }
    jsx_spread_attr_items
  } else {
    items
  };

  fn gen_node_inner<'a>(node: Node<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
    match node {
      /* class */
      Node::ClassMethod(node) => gen_class_method(node, context),
      Node::ClassProp(node) => gen_class_prop(node, context),
      Node::Constructor(node) => gen_constructor(node, context),
      Node::Decorator(node) => gen_decorator(node, context),
      Node::TsParamProp(node) => gen_parameter_prop(node, context),
      Node::AutoAccessor(node) => gen_auto_accessor(node, context),
      Node::PrivateMethod(node) => gen_private_method(node, context),
      Node::PrivateName(node) => gen_private_name(node, context),
      Node::PrivateProp(node) => gen_private_prop(node, context),
      Node::StaticBlock(node) => gen_static_block(node, context),
      /* clauses */
      Node::CatchClause(node) => gen_catch_clause(node, context),
      /* common */
      Node::ComputedPropName(node) => gen_computed_prop_name(node, context),
      Node::Ident(node) => gen_identifier(node, context),
      Node::IdentName(node) => gen_ident_name(node, context),
      Node::BindingIdent(node) => gen_binding_identifier(node, context),
      /* declarations */
      Node::ClassDecl(node) => gen_class_decl(node, context),
      Node::ExportDecl(node) => gen_export_decl(node, context),
      Node::ExportDefaultDecl(node) => gen_export_default_decl(node, context),
      Node::ExportDefaultExpr(node) => gen_export_default_expr(node, context),
      Node::ExportDefaultSpecifier(node) => gen_export_default_specifier(node, context),
      Node::FnDecl(node) => gen_function_decl(node, context),
      Node::ImportDecl(node) => gen_import_decl(node, context),
      Node::NamedExport(node) => gen_export_named_decl(node, context),
      Node::Param(node) => gen_param(node, context),
      Node::TsEnumDecl(node) => gen_enum_decl(node, context),
      Node::TsEnumMember(node) => gen_enum_member(node, context),
      Node::TsImportEqualsDecl(node) => gen_import_equals_decl(node, context),
      Node::TsInterfaceDecl(node) => gen_interface_decl(node, context),
      Node::TsModuleDecl(node) => gen_module_decl(node, context),
      Node::TsNamespaceDecl(node) => gen_namespace_decl(node, context),
      Node::TsTypeAliasDecl(node) => gen_type_alias(node, context),
      Node::UsingDecl(node) => gen_using_decl(node, context),
      /* expressions */
      Node::ArrayLit(node) => gen_array_expr(node, context),
      Node::ArrowExpr(node) => gen_arrow_func_expr(node, context),
      Node::AssignExpr(node) => gen_assignment_expr(node, context),
      Node::AwaitExpr(node) => gen_await_expr(node, context),
      Node::BinExpr(node) => gen_binary_expr(node, context),
      Node::CallExpr(node) => gen_call_or_opt_expr(node.into(), context),
      Node::OptCall(node) => gen_call_or_opt_expr(node.into(), context),
      Node::Import(node) => gen_import_callee(node, context),
      Node::ClassExpr(node) => gen_class_expr(node, context),
      Node::CondExpr(node) => gen_conditional_expr(node, context),
      Node::ExprOrSpread(node) => gen_expr_or_spread(node, context),
      Node::FnExpr(node) => gen_fn_expr(node, context),
      Node::GetterProp(node) => gen_getter_prop(node, context),
      Node::KeyValueProp(node) => gen_key_value_prop(node, context),
      Node::AssignProp(node) => gen_assign_prop(node, context),
      Node::MemberExpr(node) => gen_member_expr(node, context),
      Node::MetaPropExpr(node) => gen_meta_prop_expr(node, context),
      Node::SuperPropExpr(node) => gen_super_prop_expr(node, context),
      Node::NewExpr(node) => gen_new_expr(node, context),
      Node::ObjectLit(node) => gen_object_lit(node, context),
      Node::OptChainExpr(node) => gen_node(node.base.into(), context),
      Node::ParenExpr(node) => gen_paren_expr(node, context),
      Node::SeqExpr(node) => gen_sequence_expr(node, context),
      Node::SetterProp(node) => gen_setter_prop(node, context),
      Node::SpreadElement(node) => gen_spread_element(node, context),
      Node::Super(_) => "super".into_print_items(context.arena),
      Node::TaggedTpl(node) => gen_tagged_tpl(node, context),
      Node::ThisExpr(_) => "this".into_print_items(context.arena),
      Node::Tpl(node) => gen_tpl(node, context),
      Node::TplElement(node) => gen_tpl_element(node, context),
      Node::TsAsExpr(node) => gen_as_expr(node, context),
      Node::TsSatisfiesExpr(node) => gen_satisfies_expr(node, context),
      Node::TsConstAssertion(node) => gen_const_assertion(node, context),
      Node::TsExprWithTypeArgs(node) => gen_expr_with_type_args(node, context),
      Node::TsNonNullExpr(node) => gen_non_null_expr(node, context),
      Node::TsTypeAssertion(node) => gen_type_assertion(node, context),
      Node::UnaryExpr(node) => gen_unary_expr(node, context),
      Node::UpdateExpr(node) => gen_update_expr(node, context),
      Node::YieldExpr(node) => gen_yield_expr(node, context),
      /* exports */
      Node::ExportNamedSpecifier(node) => gen_export_named_specifier(node, context),
      Node::ExportNamespaceSpecifier(node) => gen_namespace_export_specifier(node, context),
      /* imports */
      Node::ImportNamedSpecifier(node) => gen_import_named_specifier(node, context),
      Node::ImportStarAsSpecifier(node) => gen_import_namespace_specifier(node, context),
      Node::ImportDefaultSpecifier(node) => gen_node(node.local.into(), context),
      Node::TsExternalModuleRef(node) => gen_external_module_ref(node, context),
      /* interface / type element */
      Node::TsCallSignatureDecl(node) => gen_call_signature_decl(node, context),
      Node::TsConstructSignatureDecl(node) => gen_construct_signature_decl(node, context),
      Node::TsIndexSignature(node) => gen_index_signature(node, context),
      Node::TsInterfaceBody(node) => gen_interface_body(node, context),
      Node::TsMethodSignature(node) => gen_method_signature(node, context),
      Node::TsPropertySignature(node) => gen_property_signature(node, context),
      Node::TsTypeLit(node) => gen_type_lit(node, context),
      /* jsx */
      Node::JSXAttr(node) => gen_jsx_attribute(node, context),
      Node::JSXClosingElement(node) => gen_jsx_closing_element(node, context),
      Node::JSXClosingFragment(node) => gen_jsx_closing_fragment(node, context),
      Node::JSXElement(node) => gen_jsx_element(node, context),
      Node::JSXEmptyExpr(node) => gen_jsx_empty_expr(node, context),
      Node::JSXExprContainer(node) => gen_jsx_expr_container(node, context),
      Node::JSXFragment(node) => gen_jsx_fragment(node, context),
      Node::JSXMemberExpr(node) => gen_jsx_member_expr(node, context),
      Node::JSXNamespacedName(node) => gen_jsx_namespaced_name(node, context),
      Node::JSXOpeningElement(node) => gen_jsx_opening_element(node, context),
      Node::JSXOpeningFragment(node) => gen_jsx_opening_fragment(node, context),
      Node::JSXSpreadChild(node) => gen_jsx_spread_child(node, context),
      Node::JSXText(node) => gen_jsx_text(node, context),
      /* literals */
      Node::BigInt(node) => gen_big_int_literal(node, context),
      Node::Bool(node) => gen_bool_literal(context.arena, node),
      Node::Null(_) => "null".into_print_items(context.arena),
      Node::Number(node) => gen_num_literal(node, context),
      Node::Regex(node) => gen_reg_exp_literal(node, context),
      Node::Str(node) => gen_string_literal(node, context),
      /* top level */
      Node::Module(node) => gen_module(node, context),
      Node::Script(node) => gen_script(node, context),
      /* patterns */
      Node::ArrayPat(node) => gen_array_pat(node, context),
      Node::AssignPat(node) => gen_assign_pat(node, context),
      Node::AssignPatProp(node) => gen_assign_pat_prop(node, context),
      Node::KeyValuePatProp(node) => gen_key_value_pat_prop(node, context),
      Node::RestPat(node) => gen_rest_pat(node, context),
      Node::ObjectPat(node) => gen_object_pat(node, context),
      /* properties */
      Node::MethodProp(node) => gen_method_prop(node, context),
      /* statements */
      Node::BlockStmt(node) => gen_block_stmt(node, context),
      Node::FunctionBody(node) => gen_function_body(node, context),
      Node::BreakStmt(node) => gen_break_stmt(node, context),
      Node::ContinueStmt(node) => gen_continue_stmt(node, context),
      Node::DebuggerStmt(node) => gen_debugger_stmt(node, context),
      Node::DoWhileStmt(node) => gen_do_while_stmt(node, context),
      Node::ExportAll(node) => gen_export_all(node, context),
      Node::ExprStmt(node) => gen_expr_stmt(node, context),
      Node::EmptyStmt(node) => gen_empty_stmt(node, context),
      Node::ForInStmt(node) => gen_for_in_stmt(node, context),
      Node::ForOfStmt(node) => gen_for_of_stmt(node, context),
      Node::ForStmt(node) => gen_for_stmt(node, context),
      Node::IfStmt(node) => gen_if_stmt(node, context),
      Node::LabeledStmt(node) => gen_labeled_stmt(node, context),
      Node::ReturnStmt(node) => gen_return_stmt(node, context),
      Node::SwitchStmt(node) => gen_switch_stmt(node, context),
      Node::SwitchCase(node) => gen_switch_case(node, context),
      Node::ThrowStmt(node) => gen_throw_stmt(node, context),
      Node::TryStmt(node) => gen_try_stmt(node, context),
      Node::TsExportAssignment(node) => gen_export_assignment(node, context),
      Node::TsNamespaceExportDecl(node) => gen_namespace_export(node, context),
      Node::VarDecl(node) => gen_var_decl(node, context),
      Node::VarDeclarator(node) => gen_var_declarator(node, context),
      Node::WhileStmt(node) => gen_while_stmt(node, context),
      Node::WithStmt(node) => gen_with_stmt(node, context),
      /* types */
      Node::TsArrayType(node) => gen_array_type(node, context),
      Node::TsConditionalType(node) => gen_conditional_type(node, context),
      Node::TsConstructorType(node) => gen_constructor_type(node, context),
      Node::TsFnType(node) => gen_function_type(node, context),
      Node::TsGetterSignature(node) => gen_getter_signature(node, context),
      Node::TsSetterSignature(node) => gen_setter_signature(node, context),
      Node::TsKeywordType(node) => gen_keyword_type(node, context),
      Node::TsImportType(node) => gen_import_type(node, context),
      Node::TsImportCallOptions(node) => gen_ts_import_call_options(node, context),
      Node::TsIndexedAccessType(node) => gen_indexed_access_type(node, context),
      Node::TsInferType(node) => gen_infer_type(node, context),
      Node::TsInstantiation(node) => gen_ts_instantiation(node, context),
      Node::TsIntersectionType(node) => gen_intersection_type(node, context),
      Node::TsLitType(node) => gen_lit_type(node, context),
      Node::TsMappedType(node) => gen_mapped_type(node, context),
      Node::TsOptionalType(node) => gen_optional_type(node, context),
      Node::TsQualifiedName(node) => gen_qualified_name(node, context),
      Node::TsParenthesizedType(node) => gen_parenthesized_type(node, context),
      Node::TsRestType(node) => gen_rest_type(node, context),
      Node::TsThisType(_) => "this".into_print_items(context.arena),
      Node::TsThisParam(node) => gen_ts_this_param(node, context),
      Node::TsTplLitType(node) => gen_tpl_lit_type(node, context),
      Node::TsTupleType(node) => gen_tuple_type(node, context),
      Node::TsTupleElement(node) => gen_tuple_element(node, context),
      Node::TsTypeAnn(node) => gen_type_ann(node, context),
      Node::TsTypeParam(node) => gen_type_param(node, context),
      Node::TsTypeParamDecl(node) => gen_type_parameters(TypeParamNode::Decl(node), context),
      Node::TsTypeParamInstantiation(node) => gen_type_parameters(TypeParamNode::Instantiation(node), context),
      Node::TsTypeOperator(node) => gen_type_operator(node, context),
      Node::TsTypePredicate(node) => gen_type_predicate(node, context),
      Node::TsTypeQuery(node) => gen_type_query(node, context),
      Node::TsTypeRef(node) => gen_type_reference(node, context),
      Node::TsUnionType(node) => gen_union_type(node, context),
      /* These should never be matched. Return its text if so */
      Node::Class(_) | Node::Function(_) | Node::Invalid(_) | Node::TsModuleBlock(_) => {
        if cfg!(debug_assertions) {
          panic!("Debug panic! Did not expect to generate IR for node of type {}.", node.kind());
        }

        gen_file_text_as_is(node.text_fast(context.program), node.end(), TrimLineEnds::No, context)
      }
    }
  }

  #[inline]
  fn handle_decorators_if_necessary<'a>(node: Node<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
    let mut items = PrintItems::new(context.arena);

    // decorators before `export` (ex. `@dec export class A {}`) have starts before their parent
    // so they need to be handled specially, unlike ones after it (ex. `export @dec class A {}`)
    let decorators = match node {
      Node::ExportDecl(decl) => match &decl.decl {
        Decl::Class(class_decl) => Some(class_decl.class.decorators),
        _ => None,
      },
      Node::ExportDefaultDecl(decl) => match &decl.decl {
        DefaultDecl::Class(class_expr) => Some(class_expr.class.decorators),
        _ => None,
      },
      _ => None,
    };
    if let Some(decorators) = decorators {
      if are_decorators_before(decorators, node.start()) {
        items.extend(gen_decorators(decorators, DecoratorsSeparator::NewLine, context));
      }
    }

    items
  }

  #[inline]
  fn does_first_child_own_leading_comments_on_same_line<'a>(node: Node, context: &mut Context<'a>) -> bool {
    match node {
      Node::TsUnionType(_) | Node::TsIntersectionType(_) => {
        let node_start_line = node.start_line_fast(context.program);
        node
          .leading_comments_fast(context.program)
          .any(|c| c.kind == CommentKind::Block && c.start_line_fast(context.program) == node_start_line)
      }
      _ => false,
    }
  }

  #[cfg(debug_assertions)]
  fn assert_generated_in_order<'a>(node: Node, context: &mut Context<'a>) {
    let node_pos = node.start();
    if context.last_generated_node_pos > node_pos {
      // When this panic happens it means that a node with a start further
      // along in the file has been generated before this current node. When
      // that occurs, comments that this node "owns" might have been shifted
      // over to the further along node since "forgotten" comments get
      // prepended when a node is being generated.
      //
      // Do the following steps to solve:
      //
      // 1. Uncomment the lines in `gen_node_with_inner_gen` in order to
      //    display the node kinds.
      // 2. Add a test that reproduces the issue then run the tests and see
      //    where it panics and how that node looks. Ensure the node widths
      //    are correct. If not, that's a bug in swc, so go fix it in swc.
      // 3. If it's not a bug in swc, then check the parsing code to ensure
      //    the nodes are being generated in order.
      panic!("Debug panic! Node comments retrieved out of order!");
    }
    context.last_generated_node_pos = node_pos;
  }
}

/// Gets the range of a jsx attribute, which includes the braces of a spread attribute.
fn get_jsx_attr_range<'a>(attr: Node<'a>, context: &Context<'a>) -> SourceRange {
  match get_jsx_spread_attr_braces(attr, context) {
    Some((open_brace, close_brace)) => SourceRange::new(open_brace.start(), close_brace.end()),
    None => attr.range(),
  }
}

/// Gets the braces of a jsx spread attribute, which aren't part of its spread element.
fn get_jsx_spread_attr_braces<'a>(node: Node<'a>, context: &Context<'a>) -> Option<(&'a TokenAndSpan, &'a TokenAndSpan)> {
  if !is_jsx_spread_attr(node) {
    return None;
  }
  let open_brace = context.token_finder.get_previous_token_if_open_brace(&node)?;
  let close_brace = context.token_finder.get_next_token_if_close_brace(&node)?;
  Some((open_brace, close_brace))
}

fn is_jsx_spread_attr(node: Node) -> bool {
  node.kind() == NodeKind::SpreadElement && node.parent().is_some_and(|parent| parent.kind() == NodeKind::JSXOpeningElement)
}

/// Generates text from the file as is. The comments before its end are marked as
/// handled because they're in the text, which would otherwise generate them again.
fn gen_file_text_as_is<'a>(text: &'a str, end: SourcePos, trim_line_ends: TrimLineEnds, context: &mut Context<'a>) -> PrintItems<'a> {
  for comment in context.comments.trailing_comments_with_previous(end) {
    if comment.start() < end {
      context.mark_comment_handled(comment);
    }
  }
  match trim_line_ends {
    TrimLineEnds::Yes => ir_helpers::gen_from_raw_string(context.arena, context.alloc_cow_str(get_text_with_trimmed_line_ends(text))),
    TrimLineEnds::No => ir_helpers::gen_from_raw_string(context.arena, text),
  }
}

enum TrimLineEnds {
  Yes,
  No,
}

/// Trims the whitespace at the end of each line, which JSX removes.
///
/// The end of the last line is beside the text after it, so it's kept
/// unless the last line is only the whitespace before that text.
fn get_text_with_trimmed_line_ends(text: &str) -> Cow<'_, str> {
  let needs_trimming = {
    let mut lines = text.split('\n').enumerate().peekable();
    let mut needs_trimming = false;
    while let Some((i, line)) = lines.next() {
      let is_trimmed = if lines.peek().is_some() {
        line.trim_end_matches(utils::is_jsx_whitespace_char).len() == line.len()
      } else {
        i == 0 || !utils::is_jsx_whitespace(line)
      };
      if !is_trimmed {
        needs_trimming = true;
        break;
      }
    }
    needs_trimming
  };
  if !needs_trimming {
    return Cow::Borrowed(text);
  }
  let mut result = String::with_capacity(text.len());
  let mut lines = text.split('\n').enumerate().peekable();
  while let Some((i, line)) = lines.next() {
    if lines.peek().is_some() {
      result.push_str(line.trim_end_matches(utils::is_jsx_whitespace_char));
      result.push('\n');
    } else if i == 0 || !utils::is_jsx_whitespace(line) {
      result.push_str(line);
    }
  }
  Cow::Owned(result)
}

fn get_has_ignore_comment<'a>(leading_comments: &CommentsIterator<'a>, node: Node<'a>, context: &Context<'a>) -> bool {
  let comments = match node.parent() {
    Some(Node::JSXElement(jsx_element)) => get_comments_for_jsx_children(jsx_element.children, &node.start(), context),
    Some(Node::JSXFragment(jsx_fragment)) => get_comments_for_jsx_children(jsx_fragment.children, &node.start(), context),
    _ => leading_comments.clone(),
  };

  for comment in comments {
    if ir_helpers::text_has_dprint_ignore(&comment.text, &context.config.ignore_node_comment_text) {
      return true;
    }
  }

  return false;

  fn get_comments_for_jsx_children<'a>(children: &[JSXElementChild], node_lo: &SourcePos, context: &Context<'a>) -> CommentsIterator<'a> {
    let mut iterator = CommentsIterator::empty();
    let index = if let Ok(index) = children.binary_search_by_key(node_lo, |child| child.start()) {
      index
    } else {
      return iterator;
    };

    for i in (0..index).rev() {
      match children.get(i).unwrap() {
        JSXElementChild::JSXExprContainer(expr_container) => {
          match expr_container.expr {
            JSXExpr::JSXEmptyExpr(empty_expr) => {
              iterator.extend(get_jsx_empty_expr_comments(empty_expr, context));
            }
            _ => break,
          };
        }
        JSXElementChild::JSXText(jsx_text) => {
          if !utils::is_jsx_whitespace(jsx_text.text_fast(context.program)) {
            break;
          }
        }
        _ => break,
      }
    }

    iterator
  }
}

fn is_ignore_jsx_expr_container<'a>(node: Node, context: &Context<'a>) -> bool {
  if let Node::JSXExprContainer(expr_container) = node {
    if let JSXExpr::JSXEmptyExpr(empty_expr) = expr_container.expr {
      for comment in get_jsx_empty_expr_comments(empty_expr, context) {
        if ir_helpers::text_has_dprint_ignore(&comment.text, &context.config.ignore_node_comment_text) {
          return true;
        }
      }
    }
  }

  false
}

/// Gets if the node is JSX text after an ignore comment, which is generated
/// as-is along with its leading whitespace and the spaces at its end.
fn is_jsx_text_generated_as_is<'a>(node: Node<'a>, context: &Context<'a>) -> bool {
  node.kind() == NodeKind::JSXText
    && !utils::is_jsx_whitespace(node.text_fast(context.program))
    && get_has_ignore_comment(&CommentsIterator::empty(), node, context)
}

/* class */

fn gen_class_method<'a>(node: &'a ClassMethod<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  // todo: consolidate with private method
  gen_class_or_object_method(
    ClassOrObjectMethod {
      node: node.into(),
      parameters_range: node.get_parameters_range(context),
      decorators: Some(node.function.decorators),
      accessibility: node.accessibility(),
      is_static: node.is_static(),
      is_async: node.function.is_async(),
      is_abstract: node.is_abstract(),
      kind: node.method_kind().into(),
      is_generator: node.function.is_generator(),
      is_optional: node.is_optional(),
      is_override: node.is_override(),
      key: node.key.into(),
      type_params: node.function.type_params.map(|x| x.into()),
      params: get_function_params(node.function, context),
      return_type: node.function.return_type.map(|x| x.into()),
      body: node.function.body.map(|x| x.into()),
    },
    context,
  )
}

fn gen_auto_accessor<'a>(node: &AutoAccessor<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_class_prop_common(
    GenClassPropCommon {
      original: node.into(),
      key: node.key.into(),
      value: node.value,
      type_ann: node.type_ann,
      is_static: node.is_static(),
      decorators: node.decorators,
      computed: false,
      is_auto_accessor: true,
      is_declare: false,
      accessibility: node.accessibility(),
      is_abstract: node.is_abstract(),
      is_optional: false,
      is_override: node.is_override(),
      readonly: false,
      definite: node.definite(),
    },
    context,
  )
}

fn gen_private_method<'a>(node: &PrivateMethod<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_class_or_object_method(
    ClassOrObjectMethod {
      node: node.into(),
      parameters_range: node.get_parameters_range(context),
      decorators: Some(node.function.decorators),
      accessibility: node.accessibility(),
      is_static: node.is_static(),
      is_async: node.function.is_async(),
      is_abstract: node.is_abstract(),
      kind: node.method_kind().into(),
      is_generator: node.function.is_generator(),
      is_optional: node.is_optional(),
      is_override: node.is_override(),
      key: node.key.into(),
      type_params: node.function.type_params.map(|x| x.into()),
      params: get_function_params(node.function, context),
      return_type: node.function.return_type.map(|x| x.into()),
      body: node.function.body.map(|x| x.into()),
    },
    context,
  )
}

fn gen_class_prop<'a>(node: &ClassProp<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_class_prop_common(
    GenClassPropCommon {
      original: node.into(),
      key: node.key.into(),
      value: node.value,
      type_ann: node.type_ann,
      is_static: node.is_static(),
      decorators: node.decorators,
      computed: matches!(node.key, PropName::Computed(_)),
      is_auto_accessor: false,
      is_declare: node.declare(),
      accessibility: node.accessibility(),
      is_abstract: node.is_abstract(),
      is_optional: node.is_optional(),
      is_override: node.is_override(),
      readonly: node.readonly(),
      definite: node.definite(),
    },
    context,
  )
}

fn gen_constructor<'a>(node: &Constructor<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_class_or_object_method(
    ClassOrObjectMethod {
      node: node.into(),
      parameters_range: node.get_parameters_range(context),
      decorators: None,
      accessibility: node.accessibility(),
      is_static: false,
      is_async: false,
      is_abstract: false,
      kind: ClassOrObjectMethodKind::Constructor,
      is_generator: false,
      is_optional: node.is_optional(),
      is_override: false,
      key: node.key.into(),
      type_params: None,
      params: node.params.iter().map(|x| x.into()).collect_in(context.arena.bump()),
      return_type: None,
      body: node.body.map(|x| x.into()),
    },
    context,
  )
}

fn gen_decorator<'a>(node: &Decorator<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("@"));
  // the parser doesn't keep the parens of `@(expr)`, so add them back when the expression
  // isn't valid without them (a paren expr here is from extra parens and handles itself)
  let needs_parens = !matches!(node.expr, Expr::Paren(_)) && !is_bare_decorator_expr(node.expr);
  if needs_parens {
    items.push_sc(sc!("("));
  }
  items.extend(gen_node(node.expr.into(), context));
  if needs_parens {
    items.push_sc(sc!(")"));
  }
  items
}

/// Gets if the expression can be used in a decorator without parens, which is an identifier,
/// a chain of property accesses on one (ex. `a.b.#c`), or such a chain followed by a call.
fn is_bare_decorator_expr(expr: Expr) -> bool {
  return match expr {
    Expr::Call(call_expr) => match call_expr.callee {
      Callee::Expr(callee) => is_member_chain(callee, false),
      Callee::Super(_) | Callee::Import(_) => false,
    },
    _ => is_member_chain(expr, false),
  };

  fn is_member_chain(expr: Expr, is_member_obj: bool) -> bool {
    match expr {
      Expr::Ident(_) => true,
      Expr::Member(member_expr) => matches!(member_expr.prop, MemberProp::Ident(_) | MemberProp::PrivateName(_)) && is_member_chain(member_expr.obj, true),
      // these parens are removed when generating (see should_skip_paren_expr)
      Expr::Paren(paren_expr) => match paren_expr.expr {
        Expr::Ident(_) => true,
        Expr::Member(_) if is_member_obj => is_member_chain(paren_expr.expr, true),
        _ => false,
      },
      _ => false,
    }
  }
}

fn gen_parameter_prop<'a>(node: &TsParamProp<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_decorators(node.decorators, DecoratorsSeparator::Space, context));
  if let Some(accessibility) = node.accessibility() {
    items.push_str_runtime_width_computed(accessibility_to_str(accessibility));
    items.push_space();
  }
  if node.is_override() {
    items.push_sc(sc!("override "));
  }
  if node.readonly() {
    items.push_sc(sc!("readonly "));
  }
  items.extend(gen_node(node.param.into(), context));
  items
}

fn gen_private_name<'a>(node: &'a PrivateName<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("#"));
  items.push_str_runtime_width_computed(node.name());
  items
}

fn gen_private_prop<'a>(node: &PrivateProp<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_class_prop_common(
    GenClassPropCommon {
      original: node.into(),
      key: node.key.into(),
      value: node.value,
      type_ann: node.type_ann,
      is_static: node.is_static(),
      decorators: node.decorators,
      computed: false,
      is_auto_accessor: false,
      is_declare: false,
      accessibility: node.accessibility(),
      is_abstract: false,
      is_optional: node.is_optional(),
      is_override: node.is_override(),
      readonly: node.readonly(),
      definite: node.definite(),
    },
    context,
  )
}

struct GenClassPropCommon<'a, 'b> {
  pub original: Node<'a>,
  pub key: Node<'a>,
  pub value: Option<Expr<'a>>,
  pub type_ann: Option<&'a TsTypeAnn<'a>>,
  pub is_static: bool,
  pub decorators: &'b [&'a Decorator<'a>],
  pub computed: bool,
  pub is_declare: bool,
  pub accessibility: Option<Accessibility>,
  pub is_auto_accessor: bool,
  pub is_abstract: bool,
  pub is_optional: bool,
  pub is_override: bool,
  pub readonly: bool,
  pub definite: bool,
}

fn gen_class_prop_common<'a, 'b>(node: GenClassPropCommon<'a, 'b>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_decl_decorators(node.decorators, context));
  if node.is_declare {
    items.push_sc(sc!("declare "));
  }
  if let Some(accessibility) = node.accessibility {
    items.push_str_runtime_width_computed(accessibility_to_str(accessibility));
    items.push_space();
  }
  if node.is_static {
    items.push_sc(sc!("static "));
  }
  if node.is_abstract {
    items.push_sc(sc!("abstract "));
  }
  if node.is_override {
    items.push_sc(sc!("override "));
  }
  if node.readonly {
    items.push_sc(sc!("readonly "));
  }
  if node.is_auto_accessor {
    items.push_sc(sc!("accessor "));
  }
  items.extend(if node.computed {
    let inner_key_node = match node.key {
      Node::ComputedPropName(prop) => prop.expr.as_node(),
      _ => node.key,
    };
    gen_computed_prop_like(
      |context| gen_node(inner_key_node, context),
      GenComputedPropLikeOptions {
        inner_node_range: inner_key_node.range(),
      },
      context,
    )
  } else {
    gen_node(node.key, context)
  });
  if node.is_optional {
    items.push_sc(sc!("?"));
  }
  if node.definite {
    items.push_sc(sc!("!"));
  }
  items.extend(gen_type_ann_with_colon_if_exists(node.type_ann, context));

  if let Some(value) = node.value {
    items.extend(gen_assignment(value.into(), sc!("="), context));
  }

  // the empty members after the property are removed, so what's after them is the next member
  let should_semi = context.config.semicolons.is_true()
    || matches!(
      node.original.next_tokens_fast(context.program).iter().find(|token| token.token != Token::Semi),
      Some(TokenAndSpan {
        token: Token::LBracket | Token::BinOp(BinOpToken::Mul),
        ..
      })
    );
  if should_semi {
    items.push_sc(sc!(";"));
  }

  items
}

fn gen_static_block<'a>(node: &StaticBlock<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let start_header_lsil = LineStartIndentLevel::new("staticBlockStart");
  items.push_info(start_header_lsil);
  items.push_sc(sc!("static"));

  items.extend(gen_brace_separator(
    GenBraceSeparatorOptions {
      brace_position: context.config.static_block_brace_position,
      open_brace_token: context.token_finder.get_first_open_brace_token_within(node.body),
      start_header_lsil: Some(start_header_lsil),
    },
    context,
  ));
  items.extend(gen_node(node.body.into(), context));

  items
}

/* clauses */

fn gen_catch_clause<'a>(node: &CatchClause<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  // a bit overkill since the param will currently always just be an identifer
  let start_header_ln = LineNumber::new("catchClauseHeaderStart");
  let start_header_lsil = LineStartIndentLevel::new("catchClauseHeaderStart");
  let end_header_ln = LineNumber::new("catchClauseHeaderEnd");
  let mut items = PrintItems::new(context.arena);

  items.push_info(start_header_ln);
  items.push_info(start_header_lsil);
  items.push_sc(sc!("catch"));

  if let Some(param) = &node.param {
    let open_paren_token = context.token_finder.get_previous_token_if_open_paren(&param.range());
    if use_space_after_keyword(context.config.catch_clause_space_after_catch_keyword, open_paren_token, context) {
      items.push_space();
    }
    if let Some(open_paren_token) = open_paren_token {
      items.extend(gen_leading_comments(&open_paren_token.range(), context));
    }
    items.push_sc(sc!("("));
    if context.config.catch_clause_space_around {
      items.push_space();
    }
    items.extend(gen_node(param.into(), context));
    if context.config.catch_clause_space_around {
      items.push_space();
    }
    items.push_sc(sc!(")"));
  }
  items.push_info(end_header_ln);

  let try_stmt = node.parent();
  let single_body_position = if try_stmt.finalizer.is_some() {
    Some(SameOrNextLinePosition::NextLine)
  } else {
    None
  };

  // not conditional... required
  items.extend(
    gen_conditional_brace_body(
      GenConditionalBraceBodyOptions {
        body_node: node.body.into(),
        use_braces: UseBraces::Always,
        brace_position: context.config.try_statement_brace_position,
        block_padding: context.config.try_statement_block_padding,
        single_body_position,
        if_chain_branch: None,
        start_header_info: Some((start_header_ln, start_header_lsil)),
        end_header_info: Some(end_header_ln),
      },
      context,
    )
    .generated_node,
  );

  items
}

/* common */

fn gen_computed_prop_name<'a>(node: &ComputedPropName<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_computed_prop_like(
    |context| gen_node(node.expr.into(), context),
    GenComputedPropLikeOptions {
      inner_node_range: node.expr.range(),
    },
    context,
  )
}

fn gen_identifier<'a>(node: &'a Ident<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_str_runtime_width_computed(node.sym());

  if node.optional() && !node.parent().is::<ClassProp>() && !node.parent().is::<ClassMethod>() {
    items.push_sc(sc!("?"));
  }

  items
}

fn gen_ident_name<'a>(node: &'a IdentName<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_str_runtime_width_computed(node.sym());
  items
}

fn gen_binding_identifier<'a>(node: &BindingIdent<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.id.into(), context));

  if let Node::VarDeclarator(node) = node.parent() {
    if node.definite() {
      items.push_sc(sc!("!"));
    }
  }

  items.extend(gen_type_ann_with_colon_if_exists(node.type_ann, context));

  items
}

/* declarations */

fn gen_class_decl<'a>(node: &ClassDecl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_class_decl_or_expr(
    ClassDeclOrExpr {
      node: node.into(),
      member_node: node.class.into(),
      decorators: node.class.decorators,
      is_class_decl: true,
      is_declare: node.declare(),
      is_abstract: node.class.is_abstract(),
      ident: Some(node.ident.into()),
      type_params: node.class.type_params.map(|x| x.into()),
      super_class: node.class.super_class.map(|x| x.into()),
      super_type_params: node.class.super_type_params.map(|x| x.into()),
      implements: node.class.implements.iter().map(|&x| x.into()).collect(),
      members: node.class.body.iter().map(|x| x.into()).collect(),
      brace_position: context.config.class_declaration_brace_position,
    },
    context,
  )
}

struct ClassDeclOrExpr<'a> {
  node: Node<'a>,
  member_node: Node<'a>,
  decorators: &'a [&'a Decorator<'a>],
  is_class_decl: bool,
  is_declare: bool,
  is_abstract: bool,
  ident: Option<Node<'a>>,
  type_params: Option<Node<'a>>,
  super_class: Option<Node<'a>>,
  super_type_params: Option<Node<'a>>,
  implements: Vec<Node<'a>>,
  members: Vec<Node<'a>>,
  brace_position: BracePosition,
}

fn gen_class_decl_or_expr<'a>(node: ClassDeclOrExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let (start_before_owned_comments_ln, start_before_owned_comments_isol) = context.get_or_create_current_before_comments_start_info();

  // generate decorators (an exported class's are generated with the export)
  let parent_kind = node.node.parent().unwrap().kind();
  if parent_kind != NodeKind::ExportDecl && parent_kind != NodeKind::ExportDefaultDecl {
    if node.is_class_decl {
      items.extend(gen_decl_decorators(node.decorators, context));
    } else {
      items.extend(gen_decorators(node.decorators, DecoratorsSeparator::Space, context));
    }
  }

  // generate header and body
  let start_header_lsil = LineStartIndentLevel::new("startHeader");
  items.push_info(start_header_lsil);
  let start_header_ln = LineNumber::new("startHeader");
  items.push_info(start_header_ln);

  if node.is_declare {
    items.push_sc(sc!("declare "));
  }
  if node.is_abstract {
    items.push_sc(sc!("abstract "));
  }

  items.push_sc(sc!("class"));

  if let Some(ident) = node.ident {
    items.push_space();
    items.extend(gen_node(ident, context));
  }
  if let Some(type_params) = node.type_params {
    items.extend(gen_node(type_params, context));
  }
  if let Some(super_class) = node.super_class {
    items.push_condition(conditions::new_line_if_hanging_space_otherwise(
      context.arena,
      conditions::NewLineIfHangingSpaceOtherwiseOptions {
        start_lsil: start_header_lsil,
        end_lsil: None,
        space_char: Some(
          conditions::if_above_width_or(
            context.config.indent_width,
            Signal::SpaceOrNewLine.into_print_items(context.arena),
            " ".into_print_items(context.arena),
          )
          .into_print_items(context.arena),
        ),
      },
    ));
    items.push_condition(conditions::indent_if_start_of_line({
      let mut items = PrintItems::new(context.arena);
      items.push_sc(sc!("extends "));
      items.extend(new_line_group({
        let mut items = PrintItems::new(context.arena);
        items.extend(gen_node(super_class, context));
        if let Some(super_type_params) = node.super_type_params {
          items.extend(gen_node(super_type_params, context));
        }
        items
      }));
      items
    }));
  }
  items.extend(gen_extends_or_implements(
    GenExtendsOrImplementsOptions {
      text: sc!("implements"),
      type_items: node.implements,
      start_header_lsil,
      prefer_hanging: context.config.implements_clause_prefer_hanging,
    },
    context,
  ));

  let (member_spacing, block_padding) = if node.is_class_decl {
    (context.config.class_declaration_member_spacing, context.config.class_declaration_block_padding)
  } else {
    (context.config.class_expression_member_spacing, context.config.class_expression_block_padding)
  };
  items.extend(context.with_maybe_consistent_props(
    node.members,
    |members| use_consistent_quotes_for_members(members.iter().copied()),
    |context, members| {
      gen_membered_body(
        GenMemberedBodyOptions {
          node: node.member_node,
          members,
          start_header_lsil: Some(start_header_lsil),
          brace_position: node.brace_position,
          block_padding,
          get_forced_blank_line_count: move |_, _, _| get_member_spacing_forced_blank_line_count(member_spacing),
          separator: Separator::none(),
          keep_blank_lines_before_close_token_comments: true,
        },
        context,
      )
    },
  ));

  if node.is_class_decl {
    items
  } else {
    let items = items.into_rc_path();
    if_true_or(
      "classExprConditionalIndent",
      context.arena.alloc_resolver(move |context| {
        if context.resolved_is_start_of_line(start_before_owned_comments_isol)? {
          Some(false)
        } else {
          condition_helpers::is_multiple_lines(context, start_before_owned_comments_ln, start_header_ln)
        }
      }),
      with_indent(items.into_print_items(context.arena)),
      items.into_print_items(context.arena),
    )
    .into_print_items(context.arena)
  }
}

fn gen_export_decl<'a>(node: &ExportDecl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("export "));
  // decorators before `export` are handled in gen_node because their starts come before the ExportDecl
  if let Decl::Class(class_decl) = &node.decl {
    items.extend(gen_decorators_after_export(class_decl.class.decorators, node.start(), context));
  }
  items.extend(gen_node(node.decl.into(), context));
  items
}

fn gen_export_default_decl<'a>(node: &ExportDefaultDecl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("export default "));
  // decorators before `export` are handled in gen_node because their starts come before the ExportDefaultDecl
  if let DefaultDecl::Class(class_expr) = &node.decl {
    items.extend(gen_decorators_after_export(class_expr.class.decorators, node.start(), context));
  }
  items.extend(gen_node(node.decl.into(), context));
  items
}

/// Generates the decorators of an exported class when they're after `export` (ex. `export @dec class A {}`).
fn gen_decorators_after_export<'a>(decorators: &[&'a Decorator<'a>], export_start: SourcePos, context: &mut Context<'a>) -> PrintItems<'a> {
  if are_decorators_before(decorators, export_start) {
    PrintItems::new(context.arena)
  } else {
    gen_decl_decorators(decorators, context)
  }
}

fn gen_export_default_expr<'a>(node: &ExportDefaultExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("export default "));
  items.extend(gen_node(node.expr.into(), context));
  if context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }
  items
}

fn gen_export_default_specifier<'a>(node: &ExportDefaultSpecifier<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_node(node.exported.into(), context)
}

fn gen_enum_decl<'a>(node: &TsEnumDecl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let start_header_lsil = LineStartIndentLevel::new("startHeader");
  let mut items = PrintItems::new(context.arena);

  // header
  items.push_info(start_header_lsil);

  if node.declare() {
    items.push_sc(sc!("declare "));
  }
  if node.is_const() {
    items.push_sc(sc!("const "));
  }
  items.push_sc(sc!("enum "));
  items.extend(gen_node(node.id.into(), context));

  // body
  let member_spacing = context.config.enum_declaration_member_spacing;
  items.extend(gen_membered_body(
    GenMemberedBodyOptions {
      node: node.into(),
      members: node.members.iter().map(|&x| x.into()).collect(),
      start_header_lsil: Some(start_header_lsil),
      brace_position: context.config.enum_declaration_brace_position,
      block_padding: context.config.enum_declaration_block_padding,
      get_forced_blank_line_count: move |_, _, _| get_member_spacing_forced_blank_line_count(member_spacing),
      separator: context.config.enum_declaration_trailing_commas.into(),
      keep_blank_lines_before_close_token_comments: ListBlankLines::from(member_spacing) != ListBlankLines::Remove,
    },
    context,
  ));

  items
}

fn gen_enum_member<'a>(node: &TsEnumMember<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  match node.id {
    // the parser gives a computed key that isn't a literal (an error) an empty
    // identifier spanning the brackets, so keep the key's text as is
    TsEnumMemberId::Ident(ident) if ident.sym().is_empty() => {
      items.extend(gen_file_text_as_is(ident.text_fast(context.program), ident.end(), TrimLineEnds::No, context));
    }
    // the parser gives a template literal key (ex. [`a`]) a string spanning only its content
    TsEnumMemberId::Str(str) if node.start() < str.start() && !str.text_fast(context.program).starts_with(['"', '\'']) => {
      let text = context.alloc_str(&format!("[`{}`]", str.text_fast(context.program)));
      items.extend(ir_helpers::gen_from_raw_string(context.arena, text));
    }
    _ => items.extend(gen_node(node.id.into(), context)),
  }

  if let Some(init) = &node.init {
    items.extend(gen_assignment(init.into(), sc!("="), context));
  }

  items
}

fn gen_export_named_decl<'a>(node: &NamedExport<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  // fill specifiers
  let mut default_export: Option<&ExportDefaultSpecifier> = None;
  let mut namespace_export: Option<&ExportNamespaceSpecifier> = None;
  let mut named_exports: Vec<&ExportNamedSpecifier> = Vec::with_capacity(node.specifiers.len());

  for specifier in node.specifiers {
    match specifier {
      ExportSpecifier::Default(node) => default_export = Some(node),
      ExportSpecifier::Namespace(node) => namespace_export = Some(node),
      ExportSpecifier::Named(node) => named_exports.push(node),
    }
  }

  let force_single_line = context.config.export_declaration_force_single_line && !contains_line_or_multiline_comment(node.into(), context.program);

  let force_multi_line = !force_single_line
    && ((context.config.export_declaration_force_multi_line == ForceMultiLine::Always)
      || (named_exports.len() > 1 && context.config.export_declaration_force_multi_line == ForceMultiLine::WhenMultiple));

  let should_single_line = force_single_line
    || (default_export.is_none()
      && namespace_export.is_none()
      && !force_multi_line
      && (named_exports.len() <= 1 && context.config.export_declaration_force_multi_line == ForceMultiLine::Never)
      && node.start_line_fast(context.program) == node.end_line_fast(context.program));

  // generate
  let mut items = PrintItems::new(context.arena);

  items.push_sc(sc!("export "));
  if node.type_only() {
    items.push_sc(sc!("type "));
  }

  if let Some(default_export) = default_export {
    items.extend(gen_node(default_export.into(), context));
  } else if !named_exports.is_empty() {
    items.extend(gen_named_import_or_export_specifiers(
      GenNamedImportOrExportSpecifierOptions {
        parent: node.into(),
        specifiers: named_exports.into_iter().map(|x| x.into()).collect(),
        force_single_line,
        force_multi_line_specifiers: force_multi_line,
      },
      context,
    ));
  } else if let Some(namespace_export) = namespace_export {
    items.extend(gen_node(namespace_export.into(), context));
  } else {
    items.push_sc(sc!("{}"));
  }

  if let Some(src) = node.src {
    items.push_sc(sc!(" from "));
    items.extend(gen_node(src.into(), context));
  }

  if let Some(with_clause) = node.with {
    items.extend(gen_with_clause(with_clause, context));
  }

  if context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }

  if should_single_line { with_no_new_lines(items) } else { items }
}

fn gen_function_decl<'a>(node: &FnDecl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_function_decl_or_expr(
    FunctionDeclOrExprNode {
      node: node.into(),
      is_func_decl: true,
      ident: Some(node.ident),
      declare: node.declare(),
      func: node.function,
    },
    context,
  )
}

struct FunctionDeclOrExprNode<'a> {
  node: Node<'a>,
  is_func_decl: bool,
  ident: Option<&'a Ident<'a>>,
  declare: bool,
  func: &'a Function<'a>,
}

fn gen_function_decl_or_expr<'a>(node: FunctionDeclOrExprNode<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let start_header_lsil = LineStartIndentLevel::new("functionHeaderStart");
  let func = node.func;
  let space_after_function_keyword = !node.is_func_decl && context.config.function_expression_space_after_function_keyword;

  items.push_info(start_header_lsil);
  if node.declare {
    items.push_sc(sc!("declare "));
  }
  if func.is_async() {
    items.push_sc(sc!("async "));
  }
  items.push_sc(sc!("function"));
  if func.is_generator() {
    items.push_sc(sc!("*"));
  }
  if space_after_function_keyword {
    items.push_space()
  }
  if let Some(ident) = node.ident {
    if !space_after_function_keyword {
      items.push_space();
    }
    items.extend(gen_node(ident.into(), context));
  }
  if let Some(type_params) = func.type_params {
    items.extend(gen_node(type_params.into(), context));
  }
  #[allow(clippy::collapsible_if)]
  if get_use_space_before_parens(node.is_func_decl, context) {
    if node.ident.is_some() || func.type_params.is_some() || !space_after_function_keyword {
      items.push_space();
    }
  }

  items.extend(gen_parameters_or_arguments(
    GenParametersOrArgumentsOptions {
      node: node.node,
      nodes: get_function_params(func, context),
      range: func.get_parameters_range(context),
      custom_close_paren: |context| {
        Some(gen_close_paren_with_type(
          GenCloseParenWithTypeOptions {
            start_lsil: start_header_lsil,
            type_node: func.return_type.map(|x| x.into()),
            type_node_separator: None,
            param_count: func.params.len() + usize::from(func.this_param.is_some()),
          },
          context,
        ))
      },
      is_parameters: true,
    },
    context,
  ));

  if let Some(body) = func.body {
    let brace_position = if node.is_func_decl {
      context.config.function_declaration_brace_position
    } else {
      context.config.function_expression_brace_position
    };
    let open_brace_token = context.token_finder.get_first_open_brace_token_within(body);

    items.extend(gen_brace_separator(
      GenBraceSeparatorOptions {
        brace_position,
        open_brace_token,
        start_header_lsil: Some(start_header_lsil),
      },
      context,
    ));

    items.extend(gen_node(body.into(), context));
  } else if context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }

  return items;

  fn get_use_space_before_parens<'a>(is_func_decl: bool, context: &mut Context<'a>) -> bool {
    if is_func_decl {
      context.config.function_declaration_space_before_parentheses
    } else {
      context.config.function_expression_space_before_parentheses
    }
  }
}

fn gen_param<'a>(node: &Param<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_decorators(node.decorators, DecoratorsSeparator::Space, context));
  items.extend(gen_node(node.pat.into(), context));
  items
}

fn gen_import_decl<'a>(node: &ImportDecl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  // fill specifiers
  let mut default_import: Option<&ImportDefaultSpecifier> = None;
  let mut namespace_import: Option<&ImportStarAsSpecifier> = None;
  let mut named_imports: Vec<&ImportNamedSpecifier> = Vec::with_capacity(node.specifiers.len());

  for specifier in node.specifiers {
    match specifier {
      ImportSpecifier::Default(node) => default_import = Some(node),
      ImportSpecifier::Namespace(node) => namespace_import = Some(node),
      ImportSpecifier::Named(node) => named_imports.push(node),
    }
  }

  let force_single_line = context.config.import_declaration_force_single_line && !contains_line_or_multiline_comment(node.into(), context.program);

  let force_multi_line = context.config.import_declaration_force_multi_line == ForceMultiLine::Always
    || (named_imports.len() > 1 && context.config.import_declaration_force_multi_line == ForceMultiLine::WhenMultiple);

  let should_single_line = force_single_line
    || (default_import.is_none()
      && namespace_import.is_none()
      && !force_multi_line
      && (named_imports.len() <= 1 && context.config.import_declaration_force_multi_line == ForceMultiLine::Never)
      && node.start_line_fast(context.program) == node.end_line_fast(context.program));

  let has_named_imports = !named_imports.is_empty() || {
    let from_keyword = context.token_finder.get_previous_token_if_from_keyword(node.src);
    if let Some(from_keyword) = from_keyword {
      context.token_finder.get_previous_token_if_close_brace(&from_keyword.range()).is_some()
    } else {
      false
    }
  };
  let has_from = default_import.is_some() || namespace_import.is_some() || has_named_imports;
  let mut items = PrintItems::new(context.arena);

  items.push_sc(sc!("import "));
  if node.type_only() {
    items.push_sc(sc!("type "));
  }

  match node.phase() {
    ImportPhase::Evaluation => {
      // ignore
    }
    ImportPhase::Source => {
      items.push_sc(sc!("source "));
    }
    ImportPhase::Defer => {
      items.push_sc(sc!("defer "));
    }
  }

  if let Some(default_import) = default_import {
    items.extend(gen_node(default_import.into(), context));
    if namespace_import.is_some() || has_named_imports {
      items.push_sc(sc!(", "));
    }
  }
  if let Some(namespace_import) = namespace_import {
    items.extend(gen_node(namespace_import.into(), context));
  }

  if has_named_imports {
    items.extend(gen_named_import_or_export_specifiers(
      GenNamedImportOrExportSpecifierOptions {
        parent: node.into(),
        specifiers: named_imports.into_iter().map(|x| x.into()).collect(),
        force_single_line,
        force_multi_line_specifiers: force_multi_line,
      },
      context,
    ));
  }

  if has_from {
    items.push_sc(sc!(" from "));
  }

  items.extend(gen_node(node.src.into(), context));

  if let Some(with_clause) = node.with {
    items.extend(gen_with_clause(with_clause, context));
  }

  if context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }

  if should_single_line { with_no_new_lines(items) } else { items }
}

fn gen_import_equals_decl<'a>(node: &TsImportEqualsDecl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  if node.is_export() {
    items.push_sc(sc!("export "));
  }

  items.push_sc(sc!("import "));
  if node.is_type_only() {
    items.push_sc(sc!("type "));
  }
  items.extend(gen_node(node.id.into(), context));
  items.push_sc(sc!(" = ")); // keep on one line
  items.extend(gen_node(node.module_ref.into(), context));

  if context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }

  items
}

fn gen_interface_decl<'a>(node: &TsInterfaceDecl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let start_header_lsil = LineStartIndentLevel::new("startHeader");
  items.push_info(start_header_lsil);
  context.store_lsil_for_node(node, start_header_lsil);

  if node.declare() {
    items.push_sc(sc!("declare "));
  }
  items.push_sc(sc!("interface "));
  items.extend(gen_node(node.id.into(), context));
  if let Some(type_params) = node.type_params {
    items.extend(gen_node(type_params.into(), context));
  }
  items.extend(gen_extends_or_implements(
    GenExtendsOrImplementsOptions {
      text: sc!("extends"),
      type_items: node.extends.iter().map(|&x| x.into()).collect(),
      start_header_lsil,
      prefer_hanging: context.config.extends_clause_prefer_hanging,
    },
    context,
  ));
  items.extend(gen_node(node.body.into(), context));

  items
}

fn gen_module_decl<'a>(node: &TsModuleDecl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_module_or_namespace_decl(
    ModuleOrNamespaceDecl {
      declare: node.declare(),
      global: node.global(),
      id: node.id.into(),
      body: node.body.as_ref(),
    },
    context,
  )
}

fn gen_namespace_decl<'a>(node: &TsNamespaceDecl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_module_or_namespace_decl(
    ModuleOrNamespaceDecl {
      declare: node.declare(),
      global: node.global(),
      id: node.id.into(),
      body: Some(&node.body),
    },
    context,
  )
}

struct ModuleOrNamespaceDecl<'a, 'b> {
  pub declare: bool,
  pub global: bool,
  pub id: Node<'a>,
  pub body: Option<&'b TsNamespaceBody<'a>>,
}

fn gen_module_or_namespace_decl<'a, 'b>(node: ModuleOrNamespaceDecl<'a, 'b>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);

  let start_header_lsil = LineStartIndentLevel::new("startHeader");
  items.push_info(start_header_lsil);

  if node.declare {
    items.push_sc(sc!("declare "));
  }
  if !node.global {
    let module_or_namespace_keyword = node.id.previous_token_fast(context.program).unwrap();
    let has_namespace_keyword = module_or_namespace_keyword.text_fast(context.program).starts_with('n');
    items.push_sc(if has_namespace_keyword { sc!("namespace ") } else { sc!("module ") });
  }

  items.extend(gen_node(node.id, context));
  items.extend(gen_body(node.body, start_header_lsil, context));

  return items;

  fn gen_body<'a>(body: Option<&TsNamespaceBody<'a>>, start_header_lsil: LineStartIndentLevel, context: &mut Context<'a>) -> PrintItems<'a> {
    let mut items = PrintItems::new(context.arena);
    if let Some(body) = body {
      match body {
        TsNamespaceBody::TsModuleBlock(block) => {
          items.extend(gen_membered_body(
            GenMemberedBodyOptions {
              node: (*block).into(),
              members: block.body.iter().map(|x| x.into()).collect(),
              start_header_lsil: Some(start_header_lsil),
              brace_position: context.config.module_declaration_brace_position,
              block_padding: context.config.module_declaration_block_padding,
              get_forced_blank_line_count: |_, _, _| None,
              separator: Separator::none(),
              keep_blank_lines_before_close_token_comments: true,
            },
            context,
          ));
        }
        TsNamespaceBody::TsNamespaceDecl(decl) => {
          items.push_sc(sc!("."));
          items.extend(gen_node(decl.id.into(), context));
          items.extend(gen_body(Some(&decl.body), start_header_lsil, context));
        }
      }
    } else if context.config.semicolons.is_true() {
      items.push_sc(sc!(";"));
    }

    items
  }
}

fn gen_type_alias<'a>(node: &TsTypeAliasDecl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  if node.declare() {
    items.push_sc(sc!("declare "));
  }
  items.push_sc(sc!("type "));
  items.extend(gen_node(node.id.into(), context));
  if let Some(type_params) = node.type_params {
    items.extend(gen_node(type_params.into(), context));
  }

  items.extend(gen_assignment(node.type_ann.into(), sc!("="), context));

  if context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }

  items
}

fn gen_using_decl<'a>(node: &UsingDecl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  if node.is_await() {
    items.push_sc(sc!("await "));
  }
  items.push_sc(sc!("using "));

  items.extend(gen_var_declarators(node.into(), node.decls, context));

  if requires_semi_colon_for_var_or_using_decl(node.into(), context) {
    items.push_sc(sc!(";"));
  }

  items
}

/* exports */

struct GenNamedImportOrExportSpecifierOptions<'a> {
  parent: Node<'a>,
  specifiers: Vec<Node<'a>>,
  force_single_line: bool,
  force_multi_line_specifiers: bool,
}

fn gen_named_import_or_export_specifiers<'a>(opts: GenNamedImportOrExportSpecifierOptions<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  return gen_object_like_node(
    GenObjectLikeNodeOptions {
      node: opts.parent,
      members: opts.specifiers,
      separator: get_trailing_commas(opts.parent, context).into(),
      prefer_hanging: get_prefer_hanging(opts.parent, context),
      prefer_single_line: get_prefer_single_line(opts.parent, context),
      force_single_line: opts.force_single_line,
      force_multi_line: opts.force_multi_line_specifiers,
      surround_single_line_with_spaces: get_use_space(opts.parent, context),
      blank_lines: ListBlankLines::Remove,
      node_sorter: get_node_sorter(opts.parent, context),
    },
    context,
  );

  fn get_trailing_commas<'a>(parent_decl: Node, context: &Context<'a>) -> TrailingCommas {
    match parent_decl {
      Node::NamedExport(_) => context.config.export_declaration_trailing_commas,
      Node::ImportDecl(_) => context.config.import_declaration_trailing_commas,
      _ => unreachable!(),
    }
  }

  fn get_use_space<'a>(parent_decl: Node, context: &Context<'a>) -> bool {
    match parent_decl {
      Node::NamedExport(_) => context.config.export_declaration_space_surrounding_named_exports,
      Node::ImportDecl(_) => context.config.import_declaration_space_surrounding_named_imports,
      _ => unreachable!(),
    }
  }

  fn get_prefer_hanging<'a>(parent_decl: Node, context: &Context<'a>) -> bool {
    match parent_decl {
      Node::NamedExport(_) => context.config.export_declaration_prefer_hanging,
      Node::ImportDecl(_) => context.config.import_declaration_prefer_hanging,
      _ => unreachable!(),
    }
  }

  fn get_prefer_single_line<'a>(parent_decl: Node, context: &Context<'a>) -> bool {
    match parent_decl {
      Node::NamedExport(_) => context.config.export_declaration_prefer_single_line,
      Node::ImportDecl(_) => context.config.import_declaration_prefer_single_line,
      _ => unreachable!(),
    }
  }

  fn get_node_sorter(parent_decl: Node, context: &Context) -> Option<NodeSorter> {
    match parent_decl {
      Node::NamedExport(_) => get_node_sorter_from_order(
        context.config.export_declaration_sort_named_exports,
        context.config.export_declaration_sort_type_only_exports,
      ),
      Node::ImportDecl(_) => get_node_sorter_from_order(
        context.config.import_declaration_sort_named_imports,
        context.config.import_declaration_sort_type_only_imports,
      ),
      _ => unreachable!(),
    }
  }
}

/* expressions */

fn gen_array_expr<'a>(node: &ArrayLit<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_array_like_nodes(
    GenArrayLikeNodesOptions {
      node: node.into(),
      range: node.range(),
      nodes: node.elems.iter().map(|&x| x.map(|elem| elem.into())).collect(),
      prefer_hanging: get_array_expr_prefer_hanging(node, context.config),
      line_per_element: context.config.array_expression_line_per_element,
      prefer_single_line: context.config.array_expression_prefer_single_line,
      trailing_commas: context.config.array_expression_trailing_commas,
      space_around: context.config.array_expression_space_around,
    },
    context,
  )
}

fn get_array_expr_prefer_hanging(node: &ArrayLit, config: &Configuration) -> bool {
  match config.array_expression_prefer_hanging {
    PreferHanging::Never => false,
    PreferHanging::OnlySingleItem => node.elems.len() == 1,
    PreferHanging::Always => true,
  }
}

fn gen_arrow_func_expr<'a>(node: &'a ArrowExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let items = gen_inner(node, context);
  return if should_add_parens_around_expr(node.into(), context) {
    surround_with_parens(items)
  } else {
    items
  };

  fn gen_inner<'a>(node: &'a ArrowExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
    if let Some(node) = get_curried_arrow_expr(node) {
      // handle arrow functions that are curried differently
      gen_curried_arrow(node, context)
    } else {
      gen_inner_arrow(node, context)
    }
  }

  fn gen_curried_arrow<'a>(node: CurriedArrowExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
    let assignment_end_ln = match context.assignment_curried_arrow_end_ln {
      Some((start, end_ln)) if start == node.signatures[0].inner.start() => context.assignment_curried_arrow_end_ln.take().map(|_| end_ln),
      _ => None,
    };
    let mut last_header_start_lsil = None;
    let mut force_use_new_lines = false;
    let last_arrow = node.last_arrow();
    let mut lines = Vec::with_capacity(node.signatures.len());
    for item in node.signatures.into_iter() {
      let range = item.range(context);
      let comment_items = gen_leading_comments_on_previous_lines(&range, context);
      if !comment_items.is_empty() {
        force_use_new_lines = true;
        lines.push(comment_items);
      }

      let (header_start_lsil, signature_items) = gen_arrow_signature(&item, context);
      last_header_start_lsil = Some(header_start_lsil);
      let mut items = signature_items;
      items.extend(gen_trailing_comments(&range, context));

      lines.push(items);
    }

    let mut items = PrintItems::new(context.arena);
    if force_use_new_lines {
      for (i, line) in lines.into_iter().enumerate() {
        if i > 0 {
          items.push_signal(Signal::NewLine);
        }
        items.extend(line);
      }
    } else {
      let start_ln = LineNumber::new("startCurry");
      let end_ln = LineNumber::new("endCurry");
      items.push_info(start_ln);
      items.extend(gen_line_numbers_region_start(context.arena, &[end_ln]));
      let lines = lines.into_iter().map(|l| l.into_rc_path()).collect::<Vec<_>>();
      items.push_condition(if_true_or(
        "multipleLinesCurrying",
        context
          .arena
          .alloc_resolver(move |context| condition_helpers::is_multiple_lines(context, start_ln, end_ln)),
        {
          let mut items = PrintItems::new(context.arena);
          for (i, line) in lines.clone().into_iter().enumerate() {
            if i > 0 {
              items.push_signal(Signal::NewLine);
            }
            items.push_optional_path(line);
          }
          items
        },
        {
          let mut items = PrintItems::new(context.arena);
          for (i, line) in lines.into_iter().enumerate() {
            if i > 0 {
              items.push_signal(Signal::SpaceOrNewLine);
            }
            items.push_optional_path(line);
          }
          items
        },
      ));
      items.push_info(end_ln);
    }
    if let Some(assignment_end_ln) = assignment_end_ln {
      items.push_info(assignment_end_ln);
    }

    let mut items = ir_helpers::new_line_group(items);
    items.extend(gen_arrow_body(last_arrow, last_header_start_lsil.unwrap(), context));
    items
  }

  fn gen_inner_arrow<'a>(node: &'a ArrowExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
    let (header_start_lsil, header_items) = gen_arrow_signature(&ArrowSignature::new(node), context);

    let is_arrow_in_test_call_expr = node
      .parent()
      .parent()
      .unwrap()
      .to::<CallExpr>()
      .map(|c| node_helpers::is_test_library_call_expr(c, context.program))
      .unwrap_or(false);
    let mut items = if is_arrow_in_test_call_expr {
      ir_helpers::with_no_new_lines(header_items)
    } else if is_hugged_last_arg_arrow(node, context) {
      // the arguments aren't in a new line group so the body can break inside its parens, but
      // the arguments should still break before the header rather than inside its parameters
      ir_helpers::new_line_group(header_items)
    } else {
      header_items
    };

    items.extend(gen_arrow_body(node, header_start_lsil, context));

    items
  }

  fn gen_arrow_body<'a>(node: &'a ArrowExpr<'a>, header_start_lsil: LineStartIndentLevel, context: &mut Context<'a>) -> PrintItems<'a> {
    let mut items = PrintItems::new(context.arena);
    let generated_body = gen_node(node.body.into(), context);
    let generated_body = if use_new_line_group_for_arrow_body(node, context) {
      new_line_group(generated_body)
    } else {
      generated_body
    }
    .into_rc_path();
    let open_brace_token = match &node.body {
      ArrowFunctionBody::FunctionBody(body) => context.token_finder.get_first_open_brace_token_within(*body),
      _ => None,
    };

    if open_brace_token.is_some() {
      items.extend(gen_brace_separator(
        GenBraceSeparatorOptions {
          brace_position: context.config.arrow_function_brace_position,
          open_brace_token,
          start_header_lsil: Some(header_start_lsil),
        },
        context,
      ));

      items.extend(generated_body.into_print_items(context.arena));
    } else {
      let start_body_ln = LineNumber::new("startBody");
      let end_body_ln = LineNumber::new("endBody");
      items.push_info(start_body_ln);

      if is_hugging_call_body(&node.body, context) {
        // stays on the same line unless the text before the last argument doesn't fit
        items.push_signal(Signal::SpaceOrNewLine);
      } else if should_not_newline_after_arrow(&node.body, context) {
        items.push_space();
      } else {
        // a call that hugs its last argument moves to the next line when it doesn't fit on the arrow's line,
        // so it must be allowed to stay there when formatting again
        let short_header_separator = if is_call_hugging_last_arg(&node.body, context) {
          Signal::SpaceOrNewLine.into_print_items(context.arena)
        } else {
          " ".into_print_items(context.arena)
        };
        items.extend(gen_line_numbers_region_start(context.arena, &[end_body_ln]));
        items.push_condition(conditions::if_above_width_or(
          context.config.indent_width,
          if_true_or(
            "newlineOrSpace",
            context
              .arena
              .alloc_resolver(move |context| condition_helpers::is_multiple_lines(context, start_body_ln, end_body_ln)),
            Signal::NewLine.into_print_items(context.arena),
            Signal::SpaceOrNewLine.into_print_items(context.arena),
          )
          .into_print_items(context.arena),
          short_header_separator,
        ));
      }

      items.push_condition(conditions::indent_if_start_of_line(generated_body.into_print_items(context.arena)));
      items.push_info(end_body_ln);
    }
    items
  }

  fn gen_arrow_signature<'a>(node: &ArrowSignature<'a>, context: &mut Context<'a>) -> (LineStartIndentLevel, PrintItems<'a>) {
    let header_start_lsil = LineStartIndentLevel::new("arrowFunctionExpressionHeaderStart");
    let mut items = PrintItems::new(context.arena);
    let should_use_parens = get_should_use_parens(node, context);

    items.push_info(header_start_lsil);
    if node.is_async() {
      items.push_sc(sc!("async "));
    }
    if let Some(type_params) = node.type_params() {
      items.extend(gen_node(type_params.into(), context));
    }

    if should_use_parens {
      // need to check if there are parens because gen_parameters_or_arguments depends on the parens existing
      if has_parens(node, context.program) {
        items.extend(gen_parameters_or_arguments(
          GenParametersOrArgumentsOptions {
            node: node.inner.into(),
            range: node.inner.get_parameters_range(context),
            nodes: node.params().iter().map(|node| node.into()).collect_in(context.arena.bump()),
            custom_close_paren: |context| {
              Some(gen_close_paren_with_type(
                GenCloseParenWithTypeOptions {
                  start_lsil: header_start_lsil,
                  type_node: node.return_type().map(|x| x.into()),
                  type_node_separator: None,
                  param_count: node.params().len(),
                },
                context,
              ))
            },
            is_parameters: true,
          },
          context,
        ));
      } else {
        // todo: this should probably use more of the same logic as in gen_parameters_or_arguments
        // there will only be one param in this case
        items.extend(surround_with_parens(gen_node(node.params().first().unwrap().into(), context)));
      }
    } else {
      items.extend(gen_node(node.params().first().unwrap().into(), context));
    }

    items.push_sc(sc!(" =>"));
    (header_start_lsil, items)
  }

  fn should_not_newline_after_arrow<'a>(body: &ArrowFunctionBody<'a>, context: &Context<'a>) -> bool {
    return match body {
      ArrowFunctionBody::FunctionBody(_) => true,
      ArrowFunctionBody::Expr(expr) => match expr {
        // removed parens are formatted like the jsx without them
        Expr::Paren(paren) => !is_jsx_paren_expr_removed(paren, context),
        Expr::Array(_) => true,
        // the text of a template literal isn't indented when it moves to the next line
        Expr::Tpl(tpl) => is_multi_line_tpl(tpl),
        Expr::TaggedTpl(tagged_tpl) => is_multi_line_tpl(tagged_tpl.tpl),
        _ => is_jsx_paren_expr_handled_node(expr.into(), context),
      },
    };

    fn is_multi_line_tpl(tpl: &Tpl) -> bool {
      tpl.quasis.iter().any(|quasi| quasi.raw().contains('\n'))
    }
  }

  /// Gets if the body is a call on the same line as the arrow with its last argument starting on that
  /// line and continuing on the next ones (ex. `a => b({\n  c,\n})`), which keeps its line breaks.
  fn is_hugging_call_body<'a>(body: &ArrowFunctionBody<'a>, context: &Context<'a>) -> bool {
    let ArrowFunctionBody::Expr(expr) = body else {
      return false;
    };
    let program = context.program;
    let start_line = expr.start_line_fast(program);
    let is_on_arrow_line = context
      .token_finder
      .get_previous_token(expr)
      .is_some_and(|arrow_token| arrow_token.end_line_fast(program) == start_line);
    is_on_arrow_line && is_call_hugging_last_arg(body, context)
  }

  /// Gets if the body is a call with its last argument starting on the call's first line and continuing
  /// on the next ones (ex. `b({\n  c,\n})`).
  fn is_call_hugging_last_arg<'a>(body: &ArrowFunctionBody<'a>, context: &Context<'a>) -> bool {
    let ArrowFunctionBody::Expr(expr) = body else {
      return false;
    };
    let args = match expr {
      Expr::Call(call_expr) => call_expr.args,
      Expr::New(new_expr) => match new_expr.args {
        Some(args) => args,
        None => return false,
      },
      _ => return false,
    };
    let Some(last_arg) = args.last() else {
      return false;
    };
    let program = context.program;
    let start_line = expr.start_line_fast(program);
    last_arg.start_line_fast(program) == start_line
      && last_arg.end_line_fast(program) > start_line
      && allows_inline_multi_line((*last_arg).into(), context, args.len() > 1)
  }

  fn get_should_use_parens<'a>(node: &ArrowSignature<'a>, context: &Context<'a>) -> bool {
    return match context.config.arrow_function_use_parentheses {
      UseParentheses::Force => true,
      UseParentheses::PreferNone => {
        node.params().len() != 1 || node.return_type().is_some() || is_first_param_not_identifier_or_has_type_annotation(node.params(), node, context.program)
      }
      UseParentheses::Maintain => has_parens(node, context.program),
    };

    fn is_first_param_not_identifier_or_has_type_annotation<'a>(params: &[Pat<'a>], arrow: &ArrowSignature<'a>, program: Program<'a>) -> bool {
      match params.first() {
        Some(Pat::Ident(node)) => {
          node.type_ann.is_some() || node.id.optional() || param_has_surrounding_comments((*node).into(), program) && has_parens(arrow, program)
        }
        _ => true,
      }
    }

    fn param_has_surrounding_comments<'a>(param: Node<'a>, program: Program<'a>) -> bool {
      if node_helpers::has_surrounding_comments(param, program) {
        true
      } else if let Some(comma_token) = param.next_token_fast(program).filter(|t| t.token == Token::Comma) {
        !comma_token.trailing_comments_fast(program).is_empty()
      } else {
        false
      }
    }
  }

  fn has_parens<'a>(node: &ArrowSignature<'a>, program: Program<'a>) -> bool {
    if node.params().len() != 1 {
      true
    } else {
      for node_or_token in node.inner.children_with_tokens_fast(program) {
        match node_or_token {
          NodeOrToken::Node(_) => return false, // first param, so no parens
          NodeOrToken::Token(TokenAndSpan { token: Token::LParen, .. }) => return true,
          _ => {}
        }
      }
      false
    }
  }
}

fn gen_as_expr<'a>(node: &TsAsExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_as_expr_like(
    AsExprLike {
      expr: node.expr.into(),
      type_ann: node.type_ann.into(),
    },
    context,
  )
}

struct AsExprLike<'a> {
  expr: Node<'a>,
  type_ann: Node<'a>,
}

fn gen_as_expr_like<'a>(node: AsExprLike<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = gen_node(node.expr, context);
  // todo: remove this condition once https://github.com/swc-project/swc/issues/6238 is fixed
  let is_as = node
    .expr
    .next_token_fast(context.program)
    .map(|t| t.text_fast(context.program) == "as")
    .unwrap_or_default();
  if is_as {
    items.push_sc(sc!(" as"));
  } else {
    items.push_sc(sc!(" satisfies"));
  }
  items.push_signal(Signal::SpaceIfNotTrailing);
  items.push_condition(conditions::with_indent_if_start_of_line_indented(gen_node(node.type_ann, context)));
  items
}

fn gen_satisfies_expr<'a>(node: &TsSatisfiesExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = gen_node(node.expr.into(), context);
  items.push_sc(sc!(" satisfies"));
  items.push_signal(Signal::SpaceIfNotTrailing);
  items.push_condition(conditions::with_indent_if_start_of_line_indented(gen_node(node.type_ann.into(), context)));
  items
}

fn gen_const_assertion<'a>(node: &TsConstAssertion<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = gen_node(node.expr.into(), context);
  items.push_sc(sc!(" as const"));
  items
}

fn gen_assignment_expr<'a>(node: &AssignExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  // check for a nested assignment (ex. `a = b = c`)
  if node.op() == AssignOp::Assign {
    if let Expr::Assign(right) = node.right {
      if right.op() == AssignOp::Assign {
        let flattened_items = get_flattened_assign_expr(node, context);
        // if the number of assignments chained is excessive, then it's probably minified
        // so force using newlines to optimize formatting
        let force_use_new_lines = flattened_items.len() > 4
          || node_helpers::get_use_new_lines_for_nodes(&flattened_items[0].expr, &flattened_items.last().unwrap().expr, context.program);
        let indent_width = context.config.indent_width;
        let arena = context.arena;
        return ir_helpers::gen_separated_values(
          |_| {
            let mut generated_nodes = BumpVec::with_capacity_in(flattened_items.len(), context.arena.bump());
            for item in flattened_items.into_iter() {
              let lines_span = Some(ir_helpers::LinesSpan {
                start_line: item.expr.range().start_line_fast(context.program),
                end_line: item.expr.range().end_line_fast(context.program),
              });
              let mut items = gen_node(item.expr, context);
              if let Some(op) = item.post_op {
                items.push_sc(sc!(" ="));
                items.extend(gen_trailing_comments(&op.range(), context));
              } else {
                items = indent_if_start_of_line(items).into_print_items(context.arena);
              }

              generated_nodes.push(ir_helpers::GeneratedValue {
                items,
                lines_span,
                allow_inline_multi_line: true,
                allow_inline_single_line: true,
                is_known_multi_line: false,
              });
            }

            generated_nodes
          },
          ir_helpers::GenSeparatedValuesOptions {
            prefer_hanging: false,
            force_use_new_lines,
            max_blank_lines: 0,
            indent_width,
            single_line_options: ir_helpers::SingleLineOptions::separated_same_line(Signal::SpaceOrNewLine.into_print_items(arena)),
            multi_line_options: ir_helpers::MultiLineOptions::same_line_start_hanging_indent(),
            force_possible_newline_at_start: false,
          },
        )
        .items;
      }
    }
  }

  // parse a single assignment (ex. `a = b` and not `a = b = c`)
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.left.into(), context));
  items.extend(gen_assignment(node.right.into(), assign_op_sc(node.op()), context));
  items
}

fn gen_await_expr<'a>(node: &AwaitExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("await "));
  items.extend(gen_node(node.arg.into(), context));
  items
}

fn gen_binary_expr<'a>(node: &BinExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let flattened_binary_expr = get_flattened_bin_expr(node, context);
  // println!("Bin expr: {:?}", flattened_binary_expr.iter().map(|x| x.expr.text(context)).collect::<Vec<_>>());
  let line_per_expression = context.config.binary_expression_line_per_expression;
  let force_use_new_lines = !context.config.binary_expression_prefer_single_line
    && node_helpers::get_use_new_lines_for_nodes(
      &flattened_binary_expr[0].expr,
      if line_per_expression {
        &flattened_binary_expr[1].expr
      } else {
        &flattened_binary_expr.last().unwrap().expr
      },
      context.program,
    );
  // A comment on its own line before an operand can't be kept when the operands are on the same
  // line, so that operand makes the expression multi-line. This isn't forced from the start like
  // above so it doesn't change the layout of an expression that's multi-line anyway.
  let has_own_line_comment_before_operands = get_has_own_line_comment_before_operands(&flattened_binary_expr, context.program);
  let indent_width = context.config.indent_width;
  let arena = context.arena;
  let binary_expr_start_il = IndentLevel::new("binExprStart");
  let binary_expr_start_isol = IsStartOfLine::new("binExprStart");
  let allow_no_indent = get_allow_no_indent(node);
  let use_space_surrounding_operator = get_use_space_surrounding_operator(&node.op(), context);
  let is_parent_bin_expr = node.parent().kind() == NodeKind::BinExpr;
  // a binary expression nested in a parent with a different precedence indents from its first
  // operand on a new line, so a multi-line operand before that isn't indented
  let nested_extra_indent_ref = match context.nested_bin_expr_extra_indent {
    Some((start, extra_indent_ref)) if start == node.start() => context.nested_bin_expr_extra_indent.take().map(|_| extra_indent_ref),
    _ => None,
  };
  let mut nested_operand_isols = Vec::new();
  let operand_count = flattened_binary_expr.len();
  let multi_line_options = {
    let mut options = if line_per_expression {
      ir_helpers::MultiLineOptions::same_line_no_indent()
    } else {
      ir_helpers::MultiLineOptions::maintain_line_breaks()
    };
    options.with_hanging_indent = if is_parent_bin_expr {
      BoolOrCondition::Bool(false) // let the parent handle the indent
    } else {
      BoolOrCondition::Condition(context.arena.alloc_resolver(move |condition_context| {
        if allow_no_indent && condition_context.resolved_is_start_of_line(binary_expr_start_isol)? {
          return Some(false);
        }
        Some(condition_context.writer_info.is_start_of_line())
      }))
    };
    options
  };

  items.push_info(binary_expr_start_il);
  items.push_info(binary_expr_start_isol);

  items.extend(
    ir_helpers::gen_separated_values(
      |_| {
        let mut generated_nodes = BumpVec::with_capacity_in(flattened_binary_expr.len(), context.arena.bump());
        let mut bin_expr_items_iter = flattened_binary_expr
          .into_iter()
          .zip(has_own_line_comment_before_operands)
          .enumerate()
          .peekable();
        while let Some((i, (bin_expr_item, has_own_line_comment_before))) = bin_expr_items_iter.next() {
          let lines_span = Some(ir_helpers::LinesSpan {
            start_line: bin_expr_item.expr.start_line_fast(context.program),
            end_line: bin_expr_item.expr.end_line_fast(context.program),
          });
          let mut items = PrintItems::new(context.arena);
          if let Some(extra_indent_ref) = nested_extra_indent_ref
            && i > 0
          {
            items.extend(gen_cancel_nested_operand_indent(&mut nested_operand_isols, extra_indent_ref, context));
          }

          let pre_op = bin_expr_item.pre_op;
          let post_op = bin_expr_item.post_op;
          let (leading_pre_op_comments, trailing_pre_op_comments) = if let Some(op) = &pre_op {
            (
              gen_leading_comments_same_line(&op.token.range(), context),
              gen_trailing_comments_same_line(&op.token.range(), context),
            )
          } else {
            (PrintItems::new(context.arena), PrintItems::new(context.arena))
          };
          let inner_bin_expr_extra_indent = if bin_expr_item.expr.kind() == NodeKind::BinExpr {
            let mut condition = get_inner_bin_expr_extra_indent(allow_no_indent, binary_expr_start_il, binary_expr_start_isol, context);
            context.nested_bin_expr_extra_indent = Some((bin_expr_item.expr.start(), condition.create_reference()));
            Some(condition)
          } else {
            None
          };
          items.extend(gen_node_with_inner_gen(bin_expr_item.expr, context, |node_items, context| {
            let mut items = PrintItems::new(context.arena);
            if let Some(op) = pre_op {
              if !leading_pre_op_comments.is_empty() {
                items.extend(leading_pre_op_comments);
              }
              items.push_sc(binary_op_sc(op.op));
              if trailing_pre_op_comments.is_empty() {
                if use_space_surrounding_operator {
                  items.push_space();
                }
              } else {
                items.extend(trailing_pre_op_comments);
                items.push_space();
              }
            }

            if let Some(condition) = inner_bin_expr_extra_indent {
              items.push_condition(condition);
            }
            items.extend(node_items);

            if let Some(op) = post_op {
              let leading_post_op_comments = gen_leading_comments_same_line(&op.token.range(), context);
              let trailing_post_op_comments = gen_trailing_comments_same_line(&op.token.range(), context);
              if leading_post_op_comments.is_empty() {
                if use_space_surrounding_operator {
                  items.push_space();
                }
              } else {
                items.push_space();
                items.extend(leading_post_op_comments);
              }
              items.push_sc(binary_op_sc(op.op));
              if !trailing_post_op_comments.is_empty() {
                items.extend(trailing_post_op_comments);
              }
            } else if let Some((_, (next_item, _))) = bin_expr_items_iter.peek() {
              // put any line comments after the next pre-op on this line instead
              if let Some(pre_op) = &next_item.pre_op {
                items.extend(gen_trailing_comments_if_line_comment_same_line(&pre_op.token.range(), context));
              }
            }

            items
          }));

          if let Some(extra_indent_ref) = nested_extra_indent_ref
            && i + 1 < operand_count
          {
            items.extend(gen_start_nested_operand_indent(&nested_operand_isols, extra_indent_ref, context));
          }

          let items = if should_newline_group_bin_item_expr(bin_expr_item.expr, context) {
            ir_helpers::new_line_group(items)
          } else {
            items
          };

          generated_nodes.push(ir_helpers::GeneratedValue {
            items,
            lines_span,
            allow_inline_multi_line: !has_own_line_comment_before,
            allow_inline_single_line: true,
            is_known_multi_line: false,
          });
        }

        generated_nodes
      },
      ir_helpers::GenSeparatedValuesOptions {
        prefer_hanging: false,
        force_use_new_lines,
        max_blank_lines: 0,
        indent_width,
        single_line_options: ir_helpers::SingleLineOptions::separated_same_line(if use_space_surrounding_operator {
          Signal::SpaceOrNewLine.into_print_items(arena)
        } else {
          PrintItems::new(arena)
        }),
        multi_line_options,
        force_possible_newline_at_start: false,
      },
    )
    .items,
  );

  if let Some(extra_indent_ref) = nested_extra_indent_ref
    && !nested_operand_isols.is_empty()
  {
    items.extend(gen_finish_nested_operand_indent(&nested_operand_isols, extra_indent_ref, context));
  }

  return if node.op().is_equality() { ir_helpers::new_line_group(items) } else { items };

  /// Gets, for each operand, if a comment between it and the previous operand is on its own line
  /// (ex. `// c` in `a\n// c\n|| b`).
  fn get_has_own_line_comment_before_operands<'a>(items: &[BinExprItem<'a>], program: Program<'a>) -> Vec<bool> {
    let operand_pairs = items.windows(2).map(|pair| has_own_line_comment_between_operands(&pair[0], &pair[1], program));
    std::iter::once(false).chain(operand_pairs).collect()
  }

  fn has_own_line_comment_between_operands<'a>(previous: &BinExprItem<'a>, item: &BinExprItem<'a>, program: Program<'a>) -> bool {
    let Some(op) = item.pre_op.as_ref().or(previous.post_op.as_ref()).map(|op| op.token) else {
      return false;
    };
    let comments_before_op = previous
      .expr
      .end()
      .trailing_comments_fast(program)
      .chain(op.start().leading_comments_fast(program));
    let comments_after_op = op.end().trailing_comments_fast(program).chain(item.expr.start().leading_comments_fast(program));
    let (op_start_line, op_end_line) = (op.start_line_fast(program), op.end_line_fast(program));
    has_own_line_comment(previous.expr.end_line_fast(program), comments_before_op, op_start_line, program)
      || has_own_line_comment(op_end_line, comments_after_op, item.expr.start_line_fast(program), program)
  }

  /// Gets if any of the comments, which are between a token ending on `last_end_line` and one
  /// starting on `next_start_line`, has nothing else on its lines.
  fn has_own_line_comment<'a>(mut last_end_line: usize, comments: impl Iterator<Item = &'a Comment>, next_start_line: usize, program: Program<'a>) -> bool {
    // a comment can be both a trailing comment of one token and a leading comment of the next
    let mut last_comment_end = None;
    let mut comments = comments
      .filter(|c| {
        let is_new = last_comment_end.is_none_or(|end| c.start() >= end);
        if is_new {
          last_comment_end = Some(c.end());
        }
        is_new
      })
      .peekable();
    while let Some(comment) = comments.next() {
      let comment_end_line = comment.end_line_fast(program);
      let next_start_line = comments.peek().map(|c| c.start_line_fast(program)).unwrap_or(next_start_line);
      if comment.start_line_fast(program) > last_end_line && next_start_line > comment_end_line {
        return true;
      }
      last_end_line = comment_end_line;
    }
    false
  }

  /// Gets the condition for whether an inner binary expression with a different precedence
  /// indents its operands an extra level, which it does when this binary expression isn't
  /// already hanging.
  fn get_inner_bin_expr_extra_indent<'a>(
    allow_no_indent: bool,
    binary_expr_start_il: IndentLevel,
    binary_expr_start_isol: IsStartOfLine,
    context: &Context<'a>,
  ) -> Condition<'a> {
    Condition::new(
      "innerBinExprExtraIndent",
      ConditionProperties {
        condition: context.arena.alloc_resolver(move |context| {
          if allow_no_indent && context.resolved_is_start_of_line(binary_expr_start_isol)? {
            return Some(false);
          }
          let binary_expr_start_il = context.resolved_indent_level(binary_expr_start_il)?;
          let is_hanging = binary_expr_start_il < context.writer_info.indent_level;
          Some(!is_hanging)
        }),
        true_path: None,
        false_path: None,
      },
    )
  }

  /// Starts the indent of a nested binary expression's operands at the end of an operand
  /// when none of the operands after the first are on a new line yet. It's started before
  /// the separator so the line of the next operand is indented when it goes on a new line.
  fn gen_start_nested_operand_indent<'a>(operand_isols: &[IsStartOfLine], extra_indent_ref: ConditionReference, context: &Context<'a>) -> PrintItems<'a> {
    let operand_isols: &[IsStartOfLine] = context.arena.bump().alloc_slice_copy(operand_isols);
    if_true(
      "startNestedBinExprIndent",
      context.arena.alloc_resolver(move |context| is_none_start_of_line(context, operand_isols)),
      gen_nested_operand_indent_signals(Signal::StartIndent, extra_indent_ref, context),
    )
    .into_print_items(context.arena)
  }

  /// Cancels the indent started at the end of the previous operand when this operand
  /// stays on the same line.
  fn gen_cancel_nested_operand_indent<'a>(
    operand_isols: &mut Vec<IsStartOfLine>,
    extra_indent_ref: ConditionReference,
    context: &Context<'a>,
  ) -> PrintItems<'a> {
    let isol = IsStartOfLine::new("nestedBinExprOperand");
    let previous_isols: &[IsStartOfLine] = context.arena.bump().alloc_slice_copy(operand_isols);
    operand_isols.push(isol);
    let mut items = PrintItems::new(context.arena);
    items.push_info(isol);
    items.push_condition(if_true(
      "cancelNestedBinExprIndent",
      context.arena.alloc_resolver(move |context| {
        let is_start_of_line = context.resolved_is_start_of_line(isol)?;
        Some(!is_start_of_line && is_none_start_of_line(context, previous_isols)?)
      }),
      gen_nested_operand_indent_signals(Signal::FinishIndent, extra_indent_ref, context),
    ));
    items
  }

  fn gen_finish_nested_operand_indent<'a>(operand_isols: &[IsStartOfLine], extra_indent_ref: ConditionReference, context: &Context<'a>) -> PrintItems<'a> {
    let operand_isols: &[IsStartOfLine] = context.arena.bump().alloc_slice_copy(operand_isols);
    if_true(
      "finishNestedBinExprIndent",
      context
        .arena
        .alloc_resolver(move |context| Some(!is_none_start_of_line(context, operand_isols)?)),
      gen_nested_operand_indent_signals(Signal::FinishIndent, extra_indent_ref, context),
    )
    .into_print_items(context.arena)
  }

  fn gen_nested_operand_indent_signals<'a>(signal: Signal, extra_indent_ref: ConditionReference, context: &Context<'a>) -> PrintItems<'a> {
    let mut items = PrintItems::new(context.arena);
    items.push_signal(signal);
    items.push_condition(if_true(
      "nestedBinExprExtraIndent",
      context.arena.alloc_resolver(move |context| context.resolved_condition(&extra_indent_ref)),
      signal.into_print_items(context.arena),
    ));
    items
  }

  fn is_none_start_of_line(context: &mut ConditionResolverContext, isols: &[IsStartOfLine]) -> Option<bool> {
    for isol in isols {
      if context.resolved_is_start_of_line(*isol)? {
        return Some(false);
      }
    }
    Some(true)
  }

  fn get_allow_no_indent(node: &BinExpr) -> bool {
    let parent = node.parent();
    let parent_kind = parent.kind();
    if !node.op().is_add_sub()
      && !node.op().is_mul_div()
      && !node.op().is_logical()
      && !node.op().is_bit_logical()
      && !node.op().is_bit_shift()
      && !node.op().is_equality()
      && node.op() != BinaryOp::Mod
    {
      false
    } else if parent_kind == NodeKind::ExprStmt || parent_kind == NodeKind::BinExpr {
      false
    } else {
      // get if in an argument
      match parent {
        Node::ExprOrSpread(expr_or_spread) => !matches!(expr_or_spread.parent().kind(), NodeKind::CallExpr | NodeKind::OptCall | NodeKind::NewExpr),
        _ => true,
      }
    }
  }

  fn get_use_space_surrounding_operator<'a>(op: &BinaryOp, context: &Context<'a>) -> bool {
    if op.is_bitwise_or_arithmetic() {
      context.config.binary_expression_space_surrounding_bitwise_and_arithmetic_operator
    } else {
      true
    }
  }

  fn should_newline_group_bin_item_expr<'a>(node: Node<'a>, context: &Context<'a>) -> bool {
    if let Some(node) = node.to::<ParenExpr>() {
      return should_newline_group_bin_item_expr(node.expr.into(), context);
    }

    if is_jsx_paren_expr_handled_node(node, context) {
      // prefer using the possible newline at the start of the element
      return false;
    }

    true
  }
}

fn gen_call_or_opt_expr<'a>(node: CallOrOptCallExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  if let CallOrOptCallExpr::CallExpr(node) = node {
    if node_helpers::is_test_library_call_expr(node, context.program) {
      return gen_test_library_call_expr(node, context);
    }
  }

  // flatten the call expression and check if it should be generated as a flattened member like expression
  let flattened_call_expr = flatten_member_like_expr(node.into(), context.program, context.arena.bump());
  return if flattened_call_expr.nodes.len() > 1 {
    gen_for_flattened_member_like_expr(flattened_call_expr, context)
  } else {
    gen_call_expr_like(
      CallExprLike {
        original_call_expr: node,
        generated_callee: gen_node(node.callee().into(), context),
      },
      context,
    )
  };

  fn gen_test_library_call_expr<'a>(node: &CallExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
    let mut items = PrintItems::new(context.arena);
    items.extend(gen_test_library_callee(&node.callee, context));
    items.extend(gen_test_library_arguments(node.args, context));
    return items;

    fn gen_test_library_callee<'a, 'b>(callee: &'b Callee<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
      match callee {
        Callee::Expr(expr) => match expr {
          Expr::Member(member_expr) => {
            let mut items = PrintItems::new(context.arena);
            items.extend(gen_node(member_expr.obj.into(), context));
            items.push_sc(sc!("."));
            items.extend(gen_node(member_expr.prop.into(), context));
            items
          }
          _ => gen_node(expr.into(), context),
        },
        _ => gen_node(callee.into(), context),
      }
    }

    fn gen_test_library_arguments<'a>(args: &[&'a ExprOrSpread<'a>], context: &mut Context<'a>) -> PrintItems<'a> {
      let mut items = PrintItems::new(context.arena);
      items.extend(gen_node_with_inner_gen(args[0].into(), context, |items, _| {
        let mut new_items = ir_helpers::with_no_new_lines(items);
        new_items.push_sc(sc!(","));
        new_items
      }));
      items.push_space();
      items.extend(gen_node(args[1].into(), context));

      surround_with_parens(items)
    }
  }
}

struct CallExprLike<'a> {
  original_call_expr: CallOrOptCallExpr<'a>,
  generated_callee: PrintItems<'a>,
}

fn gen_call_expr_like<'a>(node: CallExprLike<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let call_expr = node.original_call_expr;

  items.extend(node.generated_callee);

  if call_expr.is_optional() {
    items.push_sc(sc!("?."));
  }

  if let Some(type_args) = call_expr.type_args() {
    items.extend(gen_node(type_args.into(), context));
  }

  items.push_condition(conditions::with_indent_if_start_of_line_indented(gen_parameters_or_arguments(
    GenParametersOrArgumentsOptions {
      node: call_expr.into(),
      range: call_expr.get_parameters_range(context),
      nodes: call_expr.args().iter().map(|&node| node.into()).collect_in(context.arena.bump()),
      custom_close_paren: |_| None,
      is_parameters: false,
    },
    context,
  )));

  items
}

fn gen_import_callee<'a>(node: &Import<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("import"));
  // for now, just be simple and force this on one line
  match node.phase() {
    ImportPhase::Evaluation => {
      // nothing to do
    }
    ImportPhase::Source => {
      items.push_sc(sc!(".source"));
    }
    ImportPhase::Defer => {
      items.push_sc(sc!(".defer"));
    }
  }
  items
}

fn gen_class_expr<'a>(node: &ClassExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let is_class_decl = node.parent().kind() == NodeKind::ExportDefaultDecl && node.ident.is_some();
  let items = gen_class_decl_or_expr(
    ClassDeclOrExpr {
      node: node.into(),
      member_node: node.class.into(),
      decorators: node.class.decorators,
      is_class_decl,
      is_declare: false,
      is_abstract: node.class.is_abstract(),
      ident: node.ident.map(|x| x.into()),
      type_params: node.class.type_params.map(|x| x.into()),
      super_class: node.class.super_class.map(|x| x.into()),
      super_type_params: node.class.super_type_params.map(|x| x.into()),
      implements: node.class.implements.iter().map(|&x| x.into()).collect(),
      members: node.class.body.iter().map(|x| x.into()).collect(),
      brace_position: if is_class_decl {
        context.config.class_declaration_brace_position
      } else {
        context.config.class_expression_brace_position
      },
    },
    context,
  );

  if should_add_parens_around_expr(node.into(), context) {
    if context.config.paren_expression_space_around {
      surround_with_parens(surround_with_spaces(items))
    } else {
      surround_with_parens(items)
    }
  } else {
    items
  }
}

fn gen_conditional_expr<'a>(node: &CondExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let question_token = context.token_finder.get_first_operator_after(&node.test, "?").unwrap();
  let colon_token = context.token_finder.get_first_operator_after(&node.cons, ":").unwrap();
  let line_per_expression = context.config.conditional_expression_line_per_expression;
  let has_newline_test_cons = node_helpers::get_use_new_lines_for_nodes(&node.test, &node.cons, context.program);
  let has_newline_cons_alt = node_helpers::get_use_new_lines_for_nodes(&node.cons, &node.alt, context.program);
  let use_new_lines_for_nested_conditional = context.config.conditional_expression_use_nested_indentation && {
    node.parent().kind() == NodeKind::CondExpr || node.cons.kind() == NodeKind::CondExpr || node.alt.kind() == NodeKind::CondExpr
  };
  let mut force_test_cons_newline =
    has_newline_test_cons && (!context.config.conditional_expression_prefer_single_line || use_new_lines_for_nested_conditional);
  let mut force_cons_alt_newline = has_newline_cons_alt && (!context.config.conditional_expression_prefer_single_line || use_new_lines_for_nested_conditional);
  if line_per_expression && (force_test_cons_newline || force_cons_alt_newline) {
    // for line per expression, if one is true then both should be true
    force_test_cons_newline = true;
    force_cons_alt_newline = true;
  }

  let (question_position, colon_position) = get_operator_position(node, question_token, colon_token, context);
  let top_most_data = get_top_most_data(node, context);
  let before_alternate_ln = LineNumber::new("beforeAlternate");
  let end_ln = LineNumber::new("endConditionalExpression");
  let question_comment_items = gen_cond_token_comments(question_token, context, Some(top_most_data.il));
  let colon_comment_items = gen_cond_token_comments(colon_token, context, Some(top_most_data.il));
  let mut items = PrintItems::new(context.arena);

  if top_most_data.is_top_most {
    items.push_info(top_most_data.ln);
    items.push_info(top_most_data.il);
  }

  let top_most_il = top_most_data.il;

  items.extend(ir_helpers::new_line_group(with_queued_indent({
    let mut items = gen_node(node.test.into(), context);
    if question_position == OperatorPosition::SameLine {
      items.push_sc(sc!(" ?"));
    }
    items.extend(question_comment_items.trailing_line);
    items
  })));

  items.extend(question_comment_items.previous_lines);

  // these are only shifted when the expression moves to another line and not cleared when it moves
  // to another column like in `gen_line_numbers_region_start`, which formats a conditional expression
  // in arguments differently (see the specs for issue036 and deno's issue014291)
  items.push_anchor(LineNumberAnchor::new(end_ln));
  items.push_anchor(LineNumberAnchor::new(before_alternate_ln));

  let multi_line_reevaluation = if force_test_cons_newline {
    items.push_signal(Signal::NewLine);
    None
  } else if line_per_expression {
    let mut condition = conditions::new_line_if_multiple_lines_space_or_new_line_otherwise(context.arena, top_most_data.ln, Some(before_alternate_ln));
    let reevaluation = condition.create_reevaluation();
    items.push_condition(condition);
    Some(reevaluation)
  } else {
    items.push_signal(Signal::SpaceOrNewLine);
    None
  };

  let cons_and_alt_items = {
    let mut items = PrintItems::new(context.arena);

    // add any preceeding comments of the question token
    items.extend({
      let operator_token_leading_comments = get_leading_comments_on_previous_lines(&question_token.range(), context);
      let mut items = gen_comment_collection(operator_token_leading_comments.into_iter(), None, None, context);
      if !items.is_empty() {
        items.push_signal(Signal::NewLine);
      }
      items
    });

    items.push_condition({
      let mut items = PrintItems::new(context.arena);
      let is_start_of_line = IsStartOfLine::new("conditionalConsequentStart");
      items.push_info(is_start_of_line);
      items.extend(question_comment_items.leading_line);
      if question_position == OperatorPosition::NextLine {
        items.push_sc(sc!("? "));
      }
      items.extend(gen_branch(node.cons, question_position, is_start_of_line, context));
      if colon_position == OperatorPosition::SameLine {
        items.push_sc(sc!(" :"));
      }
      items.extend(colon_comment_items.trailing_line);
      indent_if_sol_and_same_indent_as_top_most(ir_helpers::new_line_group(items), top_most_il)
    });

    items.extend(colon_comment_items.previous_lines);

    if force_cons_alt_newline {
      items.push_signal(Signal::NewLine);
    } else if line_per_expression {
      items.push_condition(conditions::new_line_if_multiple_lines_space_or_new_line_otherwise(
        context.arena,
        top_most_data.ln,
        Some(before_alternate_ln),
      ));
    } else {
      items.push_signal(Signal::SpaceOrNewLine);
    }

    items.push_condition({
      let mut items = PrintItems::new(context.arena);
      let is_start_of_line = IsStartOfLine::new("conditionalAlternateStart");
      items.push_info(is_start_of_line);
      items.extend(colon_comment_items.leading_line);
      if colon_position == OperatorPosition::NextLine {
        items.push_sc(sc!(": "));
      }
      items.push_info(before_alternate_ln);
      items.extend(gen_branch(node.alt, colon_position, is_start_of_line, context));
      indent_if_sol_and_same_indent_as_top_most(ir_helpers::new_line_group(items), top_most_il)
    });
    items.push_info(end_ln);

    if let Some(reevaluation) = multi_line_reevaluation {
      items.push_reevaluation(reevaluation);
    }

    items
  };

  if top_most_data.is_top_most || use_new_lines_for_nested_conditional {
    items.push_condition(conditions::indent_if_start_of_line(cons_and_alt_items));
  } else {
    items.push_condition(indent_if_sol_and_same_indent_as_top_most(cons_and_alt_items, top_most_data.il));
  }

  return items;

  /// Generates the consequent or alternate of a conditional expression.
  ///
  /// The hanging content of a multi-line branch (ex. the properties of an object argument) is
  /// indented from the start of the operator's line, so it lines up with the start of the branch
  /// when the operator is before the branch and an indent is as wide as the operator and its
  /// space. In that case, when the operator starts the line and `indentBranchContent` is enabled,
  /// the lines after the branch's first line are indented once more.
  fn gen_branch<'a>(
    branch: Expr<'a>,
    operator_position: OperatorPosition,
    operator_is_start_of_line: IsStartOfLine,
    context: &mut Context<'a>,
  ) -> PrintItems<'a> {
    let items = gen_node(branch.into(), context);
    if !context.config.conditional_expression_indent_branch_content
      || operator_position != OperatorPosition::NextLine
      // nested conditionals line their operators up with the top most conditional instead
      || branch.kind() == NodeKind::CondExpr
      || context.config.indent_width > 2
    {
      return items;
    }
    let arena = context.arena;
    let items = items.into_rc_path();
    let mut new_items = PrintItems::new(arena);
    new_items.push_condition(if_true_or(
      "indentConditionalBranchIfOperatorStartOfLine",
      arena.alloc_resolver(move |context| context.resolved_is_start_of_line(operator_is_start_of_line)),
      with_indent(items.into_print_items(arena)),
      items.into_print_items(arena),
    ));
    new_items
  }

  struct TopMostData {
    ln: LineNumber,
    il: IndentLevel,
    is_top_most: bool,
  }

  fn get_top_most_data<'a>(node: &CondExpr<'a>, context: &mut Context<'a>) -> TopMostData {
    // The "top most" node in nested conditionals follows the ancestors up through
    // the alternate expressions.
    let mut top_most_node = node;

    for ancestor in context.parent_stack.iter() {
      if let Node::CondExpr(parent) = ancestor {
        if parent.alt.start() == top_most_node.start() {
          top_most_node = parent;
        } else {
          break;
        }
      } else {
        break;
      }
    }

    let is_top_most = top_most_node.range() == node.range();
    let (top_most_ln, top_most_il) = get_or_set_top_most(top_most_node.start(), is_top_most, context);

    return TopMostData {
      is_top_most,
      ln: top_most_ln,
      il: top_most_il,
    };

    fn get_or_set_top_most<'a>(top_most_expr_start: SourcePos, is_top_most: bool, context: &mut Context<'a>) -> (LineNumber, IndentLevel) {
      if is_top_most {
        let ln = LineNumber::new("conditionalExprStart");
        let il = IndentLevel::new("conditionalExprStart");
        context.store_ln_for_node(&top_most_expr_start, ln);
        context.store_il_for_node(&top_most_expr_start, il);
        (ln, il)
      } else {
        (
          context.get_ln_for_node(&top_most_expr_start).unwrap(),
          context.get_il_for_node(&top_most_expr_start).unwrap(),
        )
      }
    }
  }

  fn get_operator_position<'a>(
    node: &CondExpr,
    question_token: &TokenAndSpan,
    colon_token: &TokenAndSpan,
    context: &mut Context<'a>,
  ) -> (OperatorPosition, OperatorPosition) {
    fn get_maintain_position<'a>(node: &CondExpr, expr: Expr, token: &TokenAndSpan, context: &mut Context<'a>) -> OperatorPosition {
      if expr.end_line_fast(context.program) == token.start_line_fast(context.program) {
        if node.start_line_fast(context.program) == node.end_line_fast(context.program) {
          // prefer the dprint default when going from one to multiple lines
          OperatorPosition::NextLine
        } else {
          OperatorPosition::SameLine
        }
      } else {
        OperatorPosition::NextLine
      }
    }

    match context.config.conditional_expression_operator_position {
      OperatorPosition::NextLine => (OperatorPosition::NextLine, OperatorPosition::NextLine),
      OperatorPosition::SameLine => (OperatorPosition::SameLine, OperatorPosition::SameLine),
      OperatorPosition::Maintain => (
        get_maintain_position(node, node.test, question_token, context),
        get_maintain_position(node, node.cons, colon_token, context),
      ),
    }
  }
}

struct ConditionalTokenComments<'a> {
  previous_lines: PrintItems<'a>,
  leading_line: PrintItems<'a>,
  trailing_line: PrintItems<'a>,
}

/// Generates the comments used for tokens in conditional expressions and types.
///
/// The comments on the lines before the branch are indented when at the same indentation as
/// `top_most_il`, or never indented when it is `None`.
fn gen_cond_token_comments<'a>(token: &TokenAndSpan, context: &mut Context<'a>, top_most_il: Option<IndentLevel>) -> ConditionalTokenComments<'a> {
  let token_line = token.end_line_fast(context.program);
  let previous_token = token.previous_token_fast(context.program).unwrap();
  let next_token = token.next_token_fast(context.program).unwrap();
  let previous_token_line = previous_token.end_line_fast(context.program);
  let next_token_line = next_token.start_line_fast(context.program);
  let program = context.program;
  return if token_line > previous_token_line {
    ConditionalTokenComments {
      previous_lines: {
        let leading_comments = token.leading_comments_fast(program).filter(|c| {
          let comment_line = c.start_line_fast(program);
          comment_line > previous_token_line && comment_line < next_token_line
        });
        let trailing_comments = token.trailing_comments_fast(program).filter(|c| c.start_line_fast(program) < next_token_line);
        gen_previous_lines(leading_comments.chain(trailing_comments), context, top_most_il)
      },
      leading_line: if token_line == next_token_line {
        gen_leading_comments_same_line(&token.range(), context)
      } else {
        PrintItems::new(context.arena)
      },
      trailing_line: PrintItems::new(context.arena),
    }
  } else if token_line < next_token_line {
    // the token is at the end of a line, so the comments on the lines after it belong to the
    // next branch and go before the token like when it's on its own line (ex. when it moves
    // to the next line)
    let trailing_line = gen_trailing_comments_same_line(&token.range(), context);
    let trailing_comments = token.trailing_comments_fast(program).filter(|c| {
      let comment_line = c.start_line_fast(program);
      comment_line > token_line && comment_line < next_token_line
    });
    ConditionalTokenComments {
      previous_lines: gen_previous_lines(trailing_comments, context, top_most_il),
      leading_line: PrintItems::new(context.arena),
      trailing_line,
    }
  } else {
    // do nothing
    ConditionalTokenComments {
      previous_lines: PrintItems::new(context.arena),
      leading_line: PrintItems::new(context.arena),
      trailing_line: PrintItems::new(context.arena),
    }
  };

  fn gen_previous_lines<'a>(comments: impl Iterator<Item = &'a Comment>, context: &mut Context<'a>, top_most_il: Option<IndentLevel>) -> PrintItems<'a> {
    let items = gen_comments_as_statements(comments, None, context);
    if items.is_empty() {
      items
    } else {
      let mut new_items = PrintItems::new(context.arena);
      new_items.push_signal(Signal::NewLine);
      match top_most_il {
        Some(top_most_il) => new_items.push_condition(indent_if_sol_and_same_indent_as_top_most(items, top_most_il)),
        None => new_items.extend(items),
      }
      new_items
    }
  }
}

fn indent_if_sol_and_same_indent_as_top_most<'a>(items: PrintItems<'a>, indent_level: IndentLevel) -> Condition<'a> {
  let arena = items.arena();
  let items = items.into_rc_path();
  if_true_or(
    "indentIfSameIndentationLevelAndStartOfLine",
    arena.alloc_resolver(move |context| {
      if context.writer_info.is_start_of_line() {
        let top_most_il = context.resolved_indent_level(indent_level)?;
        Some(context.writer_info.indent_level == top_most_il)
      } else {
        Some(false)
      }
    }),
    with_indent(items.into_print_items(arena)),
    items.into_print_items(arena),
  )
}

fn gen_expr_or_spread<'a>(node: &ExprOrSpread<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  if node.spread().is_some() {
    items.push_sc(sc!("..."));
  }
  items.extend(gen_node(node.expr.into(), context));
  items
}

fn gen_expr_with_type_args<'a>(node: &TsExprWithTypeArgs<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.expr.into(), context));
  if let Some(type_args) = node.type_args {
    items.extend(gen_node(type_args.into(), context));
  }
  items
}

fn is_iife_fn_expr(node: &FnExpr) -> bool {
  let mut current: Node = node.into();
  while let Some(parent) = current.parent() {
    if parent.is::<ParenExpr>() {
      current = parent;
      continue;
    }
    return match parent {
      Node::CallExpr(call) => call.callee.range() == current.range(),
      Node::OptCall(call) => call.callee.range() == current.range(),
      _ => false,
    };
  }
  false
}

fn gen_fn_expr<'a>(node: &FnExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  if context.config.function_expression_flat_iife && is_iife_fn_expr(node) {
    context.skip_iife_body_indent = true;
  }

  let items = gen_function_decl_or_expr(
    FunctionDeclOrExprNode {
      node: node.into(),
      is_func_decl: node.parent().kind() == NodeKind::ExportDefaultDecl && node.ident.is_some(),
      ident: node.ident,
      declare: false,
      func: node.function,
    },
    context,
  );

  if should_add_parens_around_expr(node.into(), context) {
    if context.config.paren_expression_space_around {
      surround_with_parens(surround_with_spaces(items))
    } else {
      surround_with_parens(items)
    }
  } else {
    items
  }
}

fn should_add_parens_around_expr<'a>(node: Node<'a>, context: &Context<'a>) -> bool {
  let original_node = node;
  for node in node.ancestors() {
    match node {
      Node::ParenExpr(paren_expr) => {
        if !should_skip_paren_expr(paren_expr, context) {
          return false;
        }
      }
      Node::CallExpr(call_expr) => {
        if !call_expr.callee.range().contains(&original_node.range()) {
          // it's in an argument, so don't add parens
          return false;
        }
      }
      Node::OptCall(call_expr) => {
        if !call_expr.callee.range().contains(&original_node.range()) {
          // it's in an argument, so don't add parens
          return false;
        }
      }
      Node::NewExpr(new_expr) => {
        if !new_expr.callee.range().contains(&original_node.range()) {
          // it's in an argument, so don't add parens
          return false;
        }
      }
      Node::ExprStmt(_) => return true,
      Node::MemberExpr(expr) => {
        if matches!(expr.prop, MemberProp::Computed(_)) && expr.prop.range().contains(&original_node.range()) {
          return false;
        }
      }
      Node::CondExpr(cond_expr) => {
        return cond_expr.test.range().contains(&original_node.range());
      }
      Node::BinExpr(bin_expr) => {
        // we only care to add parens when it's the left most expr
        if bin_expr.right.range().contains(&original_node.range()) {
          return false;
        }
      }
      Node::OptChainExpr(_) => {
        // continue searching
      }
      // the expression is always the left most part of these
      Node::TsAsExpr(_) | Node::TsSatisfiesExpr(_) | Node::TsNonNullExpr(_) | Node::TsConstAssertion(_) | Node::TsInstantiation(_) => {
        // continue searching
      }
      Node::TaggedTpl(tagged_tpl) => {
        if !tagged_tpl.tag.range().contains(&original_node.range()) {
          return false;
        }
      }
      _ => {
        return false;
      }
    }
  }

  false
}

fn gen_getter_prop<'a>(node: &GetterProp<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_class_or_object_method(
    ClassOrObjectMethod {
      node: node.into(),
      parameters_range: node.get_parameters_range(context),
      decorators: None,
      accessibility: None,
      is_static: false,
      is_async: false,
      is_abstract: false,
      kind: ClassOrObjectMethodKind::Getter,
      is_generator: false,
      is_optional: false,
      is_override: false,
      key: node.key.into(),
      type_params: None,
      params: get_function_params(node.function, context),
      return_type: node.function.return_type.map(|x| x.into()),
      body: node.function.body.map(|x| x.into()),
    },
    context,
  )
}

fn gen_key_value_prop<'a>(node: &KeyValueProp<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_quotable_prop(node.key.into(), context));
  items.extend(gen_assignment(node.value.into(), sc!(":"), context));
  items
}

fn gen_assign_prop<'a>(node: &AssignProp<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  // assignment properties are not valid, so turn this into a key value property
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.key.into(), context));
  items.extend(gen_assignment_op_to(node.value.into(), "=", sc!(":"), context)); // go from = to :
  items
}

fn gen_member_expr<'a>(node: &MemberExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let flattened_member_expr = flatten_member_like_expr(node.into(), context.program, context.arena.bump());
  gen_for_flattened_member_like_expr(flattened_member_expr, context)
}

fn gen_meta_prop_expr<'a>(node: &MetaPropExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let flattened_meta_prop_expr = flatten_member_like_expr(node.into(), context.program, context.arena.bump());
  gen_for_flattened_member_like_expr(flattened_meta_prop_expr, context)
}

fn gen_super_prop_expr<'a>(node: &SuperPropExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let flattened_member_expr = flatten_member_like_expr(node.into(), context.program, context.arena.bump());
  gen_for_flattened_member_like_expr(flattened_member_expr, context)
}

fn gen_new_expr<'a>(node: &NewExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("new "));
  items.extend(gen_node(node.callee.into(), context));
  if let Some(type_args) = node.type_args {
    items.extend(gen_node(type_args.into(), context));
  }
  let args = match node.args.as_ref() {
    Some(args) => args.iter().map(|&node| node.into()).collect_in(context.arena.bump()),
    None => BumpVec::new_in(context.arena.bump()),
  };
  items.extend(gen_parameters_or_arguments(
    GenParametersOrArgumentsOptions {
      node: node.into(),
      range: node.get_parameters_range(context),
      nodes: args,
      custom_close_paren: |_| None,
      is_parameters: false,
    },
    context,
  ));
  items
}

fn gen_non_null_expr<'a>(node: &TsNonNullExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.expr.into(), context));
  items.push_sc(sc!("!"));
  items
}

fn gen_object_lit<'a>(node: &ObjectLit<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let items = context.with_maybe_consistent_props(
    node,
    |node| use_consistent_quotes_for_members(node.props.iter().map(|p| p.into())),
    |context, node| {
      gen_object_like_node(
        GenObjectLikeNodeOptions {
          node: node.into(),
          members: node.props.iter().map(|x| x.into()).collect(),
          separator: context.config.object_expression_trailing_commas.into(),
          prefer_hanging: context.config.object_expression_prefer_hanging,
          prefer_single_line: context.config.object_expression_prefer_single_line,
          force_single_line: false,
          force_multi_line: is_node_definitely_above_line_width(node.range(), context),
          surround_single_line_with_spaces: context.config.object_expression_space_surrounding_properties,
          blank_lines: ListBlankLines::Maintain,
          node_sorter: None,
        },
        context,
      )
    },
  );

  if should_add_parens_around_expr(node.into(), context) {
    surround_with_parens(if context.config.paren_expression_space_around {
      surround_with_spaces(items)
    } else {
      items
    })
  } else {
    items
  }
}

fn gen_paren_expr<'a>(node: &'a ParenExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let end_ln = match context.assignment_paren_end_ln {
    Some((start, end_ln)) if start == node.start() => context.assignment_paren_end_ln.take().map(|_| end_ln),
    _ => None,
  };
  let mut items = gen_paren_expr_inner(node, context);
  if let Some(end_ln) = end_ln {
    items.push_info(end_ln);
  }
  items
}

fn gen_paren_expr_inner<'a>(node: &'a ParenExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  if should_skip_paren_expr(node, context) {
    return gen_node(node.expr.into(), context);
  }

  let generated_items = conditions::with_indent_if_start_of_line_indented(gen_node_in_parens(
    |context| gen_node(node.expr.into(), context),
    GenNodeInParensOptions {
      inner_range: node.expr.range(),
      prefer_hanging: true,
      allow_open_paren_trailing_comments: true,
      single_line_space_around: context.config.paren_expression_space_around,
      inline_multi_line_last_value_start_ln: None,
    },
    context,
  ))
  .into_print_items(context.arena);

  return if get_use_new_line_group(node, context) {
    new_line_group(generated_items)
  } else {
    generated_items
  };

  fn get_use_new_line_group<'a>(node: &'a ParenExpr<'a>, context: &Context<'a>) -> bool {
    if let Node::ArrowExpr(arrow_expr) = node.parent() {
      debug_assert!(arrow_expr.body.start() == node.start());
      use_new_line_group_for_arrow_body(arrow_expr, context)
    } else {
      true
    }
  }
}

fn should_skip_paren_expr<'a>(node: &'a ParenExpr<'a>, context: &Context<'a>) -> bool {
  if node_helpers::has_surrounding_different_line_comments(node.expr.into(), context.program) {
    return false;
  }

  // keep parens around any destructuring assignments
  if let Node::AssignExpr(assign_expr) = node.expr.as_node() {
    let left_kind = assign_expr.left.kind();
    if matches!(left_kind, NodeKind::ObjectPat) {
      return false;
    }
  }

  if matches!(node.expr.kind(), NodeKind::SeqExpr) {
    // don't care about extra logic for sequence expressions
    return false;
  }

  // keep for `(let)[0] = 1;` or `(let[0] = 1);` because `let[0] = 1;` starts a declaration
  if starts_with_let_ident(node.expr, context) {
    return false;
  }

  // keep when there is a JSDoc because it could be a type assertion or satisfies
  for c in node.leading_comments_fast(context.program) {
    if c.kind == CommentKind::Block && c.text.starts_with('*') {
      return false;
    }
  }

  // keep for `(val as number)++` or `(<number>val)++`
  let parent = node.parent();
  if parent.kind() == NodeKind::UpdateExpr && matches!(node.expr.kind(), NodeKind::TsAsExpr | NodeKind::TsTypeAssertion) {
    return false;
  }

  if parent.kind() == NodeKind::Decorator {
    return is_bare_decorator_expr(node.expr);
  }

  if matches!(node.expr.kind(), NodeKind::ArrayLit) || matches!(node.expr, Expr::Ident(_)) {
    return true;
  }

  if parent.kind() == NodeKind::MemberExpr && node.expr.kind() == NodeKind::MemberExpr {
    return true;
  }

  // skip over any paren exprs within paren exprs and needless paren exprs
  if matches!(
    parent.kind(),
    NodeKind::ParenExpr
      | NodeKind::ExprStmt
      | NodeKind::JSXElement
      | NodeKind::JSXFragment
      | NodeKind::JSXExprContainer
      | NodeKind::UpdateExpr
      | NodeKind::ComputedPropName
      | NodeKind::KeyValueProp
  ) {
    return true;
  }

  if is_jsx_paren_expr_removed(node, context) {
    return true;
  }

  // skip explicitly parsing this as a paren expr as that will be handled
  // in the JSX element/fragment and it might collapse back to not having a paren expr
  if matches!(node.expr.kind(), NodeKind::JSXElement | NodeKind::JSXFragment) {
    return is_jsx_paren_expr_handled_node(node.expr.into(), context);
  }

  if let Node::AssignExpr(assign_expr) = parent {
    if assign_expr.right.range().contains(&node.range()) {
      return true;
    }
  }

  if let Node::VarDeclarator(var_decl) = parent {
    if node.expr.kind() != NodeKind::AssignExpr {
      if let Some(init) = var_decl.init {
        if init.range().contains(&node.range()) {
          return true;
        }
      }
    }
  }

  // skip over an expr or spread if not a spread
  if let Some(expr_or_spread) = parent.to::<ExprOrSpread>() {
    // these should only appear in these nodes
    let is_known_parent = matches!(
      expr_or_spread.parent().kind(),
      NodeKind::NewExpr | NodeKind::ArrayLit | NodeKind::CallExpr | NodeKind::OptCall
    );
    debug_assert!(is_known_parent);
    if is_known_parent && expr_or_spread.spread().is_none() {
      return true;
    }
  }

  if let Node::MemberExpr(member_expr) = parent {
    if matches!(member_expr.prop, MemberProp::Computed(_)) && member_expr.prop.range().contains(&node.range()) {
      return true;
    }
  }

  false
}

/// Gets if the expression is the `let` identifier or starts with it followed by a `[`.
fn starts_with_let_ident<'a>(expr: Expr<'a>, context: &Context<'a>) -> bool {
  match expr {
    Expr::Ident(ident) => ident.sym().as_str() == "let",
    _ => expr
      .text_fast(context.program)
      .strip_prefix("let")
      .is_some_and(|rest| rest.trim_start().starts_with('[')),
  }
}

fn gen_sequence_expr<'a>(node: &SeqExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_separated_values(
    GenSeparatedValuesParams {
      nodes: node.exprs.iter().map(|x| NodeOrSeparator::Node(x.into())).collect(),
      prefer_hanging: context.config.sequence_expression_prefer_hanging,
      force_use_new_lines: is_node_definitely_above_line_width(node.range(), context),
      blank_lines: ListBlankLines::Remove,
      separator: TrailingCommas::Never.into(),
      single_line_options: ir_helpers::SingleLineOptions::same_line_maybe_space_separated(context.arena),
      multi_line_options: ir_helpers::MultiLineOptions::same_line_start_hanging_indent(),
      force_possible_newline_at_start: false,
      node_sorter: None,
      disallow_inline_multi_line_new_line_groups: false,
    },
    context,
  )
}

fn gen_setter_prop<'a>(node: &SetterProp<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_class_or_object_method(
    ClassOrObjectMethod {
      node: node.into(),
      parameters_range: node.get_parameters_range(context),
      decorators: None,
      accessibility: None,
      is_static: false,
      is_async: false,
      is_abstract: false,
      kind: ClassOrObjectMethodKind::Setter,
      is_generator: false,
      is_optional: false,
      is_override: false,
      key: node.key.into(),
      type_params: None,
      params: get_function_params(node.function, context),
      return_type: node.function.return_type.map(|x| x.into()),
      body: node.function.body.map(|x| x.into()),
    },
    context,
  )
}

fn gen_spread_element<'a>(node: &SpreadElement<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("..."));
  items.extend(gen_node(node.expr.into(), context));
  items
}

/// Formats the tagged template literal using an external formatter.
/// Detects the type of embedded language automatically.
fn maybe_gen_tagged_tpl_with_external_formatter<'a>(node: &TaggedTpl<'a>, context: &mut Context<'a>) -> Option<PrintItems<'a>> {
  if !context.config.tagged_template_format_embedded {
    return None;
  }
  let external_formatter = context.external_formatter.as_ref()?;
  let tag = get_embedded_language_tag(node)?;
  let extension = context.config.tagged_template_embedded_languages.get(tag)?.as_str();

  let placeholder_css = "@dpr1nt_";
  let placeholder_other = "dpr1nt_";
  // First creates text with placeholders for the expressions.
  let placeholder_text = match extension {
    "css" | "less" | "scss" | "sass" => placeholder_css,
    _ => placeholder_other,
  };
  let text = capacity_builder::StringBuilder::<String>::build(|builder| {
    let expr_len = node.tpl.exprs.len();
    for (i, quasi) in node.tpl.quasis.iter().enumerate() {
      builder.append(quasi.raw().as_str());
      if i < expr_len {
        builder.append(placeholder_text);
        if i < 10 {
          // increase chance all placeholders have the same length
          builder.append("0");
        }
        builder.append(i); // give each placeholder a unique name so the formatter doesn't remove duplicates
        builder.append("_d");
      }
    }
  })
  .unwrap();

  // Then formats the text with the external formatter, which gets the escapes that only
  // exist because of the template literal unescaped (ex. Tailwind's `\\[\\#86efac\\]`
  // as `\[\#86efac\]`) and the other escapes as is (ex. `\n` and `\e600`).
  let text = unescape_embedded_text(&text)?;
  let formatted_tpl = match external_formatter(extension, text, context.config) {
    Ok(formatted_tpl) => escape_embedded_text(&formatted_tpl?),
    // leave the template as is by default like prettier, because the error might be from the
    // placeholders not being valid where the expressions are (ex. `${h}%` in a style attribute)
    Err(_) if !context.config.tagged_template_report_embedded_errors => return None,
    Err(err) => {
      context.diagnostics.push(context::GenerateDiagnostic {
        message: format!("Error formatting tagged template literal at line {}: {}", node.start_line() + 1, err),
      });
      return None;
    }
  };

  let mut items = PrintItems::new(context.arena);
  let mut expr_index = 0;
  let formatted_tpl = context.alloc_str(&formatted_tpl);
  items.push_sc(sc!("`"));

  // a template on a single line stays on a single line when its formatted text does too
  let single_line_text = formatted_tpl.trim();
  let is_single_line = !single_line_text.contains('\n') && !node.tpl.quasis.iter().any(|quasi| quasi.raw().as_str().contains('\n'));
  if is_single_line {
    gen_embedded_line(single_line_text, 0, placeholder_text, node, &mut expr_index, &mut items, context);
    items.push_sc(sc!("`"));
    return Some(items);
  }

  items.push_signal(Signal::NewLine);
  items.push_signal(Signal::StartIndent);
  let mut current_indent_level = 0;
  let use_tabs = context.config.use_tabs;
  let indent_width = if use_tabs { 1 } else { context.config.indent_width };
  let indent_char = if use_tabs { '\t' } else { ' ' };
  for line in formatted_tpl.lines() {
    // count indent characters
    let pos = line.chars().take_while(|ch| *ch == indent_char).count();
    let indent_level = if indent_width == 0 { 0 } else { pos / indent_width as usize };
    while indent_level > current_indent_level {
      items.push_signal(Signal::StartIndent);
      current_indent_level += 1;
    }
    while indent_level < current_indent_level {
      items.push_signal(Signal::FinishIndent);
      current_indent_level -= 1;
    }
    gen_embedded_line(line, pos, placeholder_text, node, &mut expr_index, &mut items, context);
    items.push_signal(Signal::NewLine);
  }
  while current_indent_level > 0 {
    items.push_signal(Signal::FinishIndent);
    current_indent_level -= 1;
  }
  items.push_signal(Signal::FinishIndent);
  items.push_sc(sc!("`"));
  return Some(items);

  /// Generates a line of the formatted text from the position, replacing the
  /// placeholders with the template's expressions.
  fn gen_embedded_line<'a>(
    line: &'a str,
    mut pos: usize,
    placeholder_text: &str,
    node: &TaggedTpl<'a>,
    expr_index: &mut usize,
    items: &mut PrintItems<'a>,
    context: &mut Context<'a>,
  ) {
    let mut parts = line[pos..].split(placeholder_text).enumerate().peekable();
    while let Some((i, part)) = parts.next() {
      let end = pos + part.len();
      if i > 0 {
        pos += part.find("_d").unwrap() + 2;
      }
      let text = &line[pos..end];
      if !text.is_empty() {
        items.extend(gen_from_raw_string(context.arena, text));
      }
      if parts.peek().is_some() {
        items.push_sc(sc!("${"));
        items.extend(gen_node(node.tpl.exprs[*expr_index].into(), context));
        items.push_sc(sc!("}"));
        pos = end + placeholder_text.len();
        *expr_index += 1;
      }
    }
  }
}

/// Gets the tag that's looked up in the `taggedTemplate.embeddedLanguages` configuration,
/// which is the tag's name or `"css"` and `"graphql"` for the patterns of those languages.
fn get_embedded_language_tag<'a>(node: &TaggedTpl<'a>) -> Option<&'a str> {
  match node.tag {
    Expr::Ident(ident) => Some(ident.sym().as_str()),
    Expr::Member(member_expr) => {
      // styled.foo`...`, styled["foo"]`...`, Button.extend`...`
      if is_styled_member_expr(member_expr) {
        return Some("css");
      }
      let Expr::Ident(obj) = member_expr.obj else { return None };
      match (obj.sym().as_str(), get_member_prop_name(member_expr)?) {
        ("css", "global" | "resolve") => Some("css"), // css.global`...` (styled-jsx)
        ("graphql", "experimental") => Some("graphql"),
        _ => None,
      }
    }
    Expr::Call(call_expr) => {
      let Callee::Expr(callee) = call_expr.callee else { return None };
      match callee {
        // styled(Button)`...`
        Expr::Ident(ident) if ident.sym().as_str() == "styled" => Some("css"),
        // styled.foo.attrs({})`...`, Button.extend.attrs({})`...`, styled(Button).attrs({})`...`
        Expr::Member(member_expr) => match member_expr.obj {
          Expr::Member(obj) if is_styled_member_expr(obj) => Some("css"),
          Expr::Call(obj) if matches!(obj.callee, Callee::Expr(Expr::Ident(ident)) if ident.sym().as_str() == "styled") => Some("css"),
          _ => None,
        },
        _ => None,
      }
    }
    _ => None,
  }
}

/// Gets if the member expression is `styled.foo` or `Button.extend`.
fn is_styled_member_expr(member_expr: &MemberExpr) -> bool {
  let Expr::Ident(obj) = member_expr.obj else { return false };
  let obj_name = obj.sym().as_str();
  obj_name == "styled" || get_member_prop_name(member_expr) == Some("extend") && obj_name.starts_with(|c: char| c.is_ascii_uppercase())
}

fn get_member_prop_name<'a>(member_expr: &MemberExpr<'a>) -> Option<&'a str> {
  match member_expr.prop {
    MemberProp::Ident(ident) => Some(ident.sym().as_str()),
    _ => None,
  }
}

/// Stands in for the backslash of an escape that the embedded language gets as is (ex. `\n`),
/// which keeps it apart from a backslash that was escaped (ex. `\\`).
const EMBEDDED_ESCAPE_SENTINEL: char = '\u{E000}';

/// Unescapes what a template literal requires to be escaped (`\\`, `` \` ``, and `\${`), which
/// is what the embedded language sees. The other escapes are kept so that `escape_embedded_text`
/// can restore them exactly. Returns `None` when the text already has the sentinel.
fn unescape_embedded_text(text: &str) -> Option<String> {
  if text.contains(EMBEDDED_ESCAPE_SENTINEL) {
    return None;
  }
  let mut result = String::with_capacity(text.len());
  let mut rest = text;
  while let Some(index) = rest.find('\\') {
    result.push_str(&rest[..index]);
    let escaped = &rest[index + 1..];
    if escaped.starts_with(['\\', '`']) || escaped.starts_with("${") {
      result.push_str(&escaped[..1]);
      rest = &escaped[1..];
    } else {
      result.push(EMBEDDED_ESCAPE_SENTINEL);
      rest = escaped;
    }
  }
  result.push_str(rest);
  Some(result)
}

/// Escapes the formatted text of an embedded language for a template literal,
/// which is the reverse of `unescape_embedded_text`.
fn escape_embedded_text(text: &str) -> String {
  let mut result = String::with_capacity(text.len());
  let mut chars = text.chars().peekable();
  while let Some(c) = chars.next() {
    match c {
      EMBEDDED_ESCAPE_SENTINEL => result.push('\\'),
      '\\' | '`' => {
        result.push('\\');
        result.push(c);
      }
      '$' if chars.peek() == Some(&'{') => result.push_str("\\$"),
      _ => result.push(c),
    }
  }
  result
}

fn gen_tagged_tpl<'a>(node: &TaggedTpl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let use_space = context.config.tagged_template_space_before_literal;
  let mut items = gen_node(node.tag.into(), context);
  if let Some(type_params) = node.type_params {
    items.extend(gen_node(type_params.into(), context));
  }

  let generated_between_comments = gen_comments_between_lines_indented(node.tag.end(), context);
  if generated_between_comments.is_empty() {
    if use_space {
      items.push_signal(Signal::SpaceIfNotTrailing);
    }
  } else {
    items.extend(generated_between_comments);
  }

  if let Some(formatted_tpl) = maybe_gen_tagged_tpl_with_external_formatter(node, context) {
    items.push_condition(conditions::indent_if_start_of_line(formatted_tpl));
    return items;
  }

  items.push_condition(conditions::indent_if_start_of_line(gen_node(node.tpl.into(), context)));
  items
}

fn gen_tpl<'a>(node: &Tpl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let class_names_sort_options = get_class_names_sort_options(node.into(), context).map(|options| (node.start(), options));
  let previous_class_names_sort_options = std::mem::replace(&mut context.tpl_class_names_sort_options, class_names_sort_options);
  let items = gen_template_literal(node.quasis.iter().map(|&n| n.into()), node.exprs.iter().map(|x| x.into()), context);
  context.tpl_class_names_sort_options = previous_class_names_sort_options;
  items
}

fn gen_tpl_element<'a>(node: &TplElement<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let text = node.text_fast(context.program);
  match get_tpl_element_class_names_sort_options(node, context) {
    Some(options) => {
      let text = tailwind::sort_class_names(text, &options, &get_tailwind_project(context));
      gen_from_raw_string(context.arena, context.alloc_cow_str(text))
    }
    None => gen_from_raw_string(context.arena, text),
  }
}

fn gen_template_literal<'a>(quasis: impl Iterator<Item = Node<'a>>, exprs: impl Iterator<Item = Node<'a>>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let mut is_head = true;
  // the indentation of the template's current line when that line starts in the template's text
  let mut line_indent: Option<TplLineIndent> = None;
  // the indentation the previous expression was generated at, which its closing brace is written at too
  let mut expr_line_indent: Option<TplLineIndent> = None;
  for node in get_nodes(quasis, exprs) {
    if let Node::TplElement(node_tpl) = node {
      let previous_expr_line_indent = expr_line_indent.take();
      items.extend(gen_node_with_inner_gen(node, context, |node_items, _| {
        let mut items = PrintItems::new(context.arena);
        items.push_sc(if is_head { sc!("`") } else { sc!("}") });
        if let Some(previous_expr_line_indent) = previous_expr_line_indent {
          previous_expr_line_indent.finish(&mut items);
        }
        items.push_signal(Signal::StartIgnoringIndent);
        items.extend(node_items);
        items.push_sc(if node_tpl.tail() { sc!("`") } else { sc!("${") });
        items.push_signal(Signal::FinishIgnoringIndent);
        items
      }));
      let raw = node_tpl.raw().as_str();
      if let Some(index) = raw.rfind('\n') {
        line_indent = Some(TplLineIndent::new(&raw[index + 1..], context.config.indent_width));
      }
    } else {
      let mut expr_items = PrintItems::new(context.arena);
      let leading_comment_items = gen_leading_comments_on_previous_lines(&node.range(), context);
      let trailing_comment_items = gen_trailing_comments_as_statements(&node.range(), context);
      // a line comment after the expression is generated with it and forces a newline before the closing brace
      let has_trailing_line_comment = node
        .trailing_comments_fast(context.program)
        .any(|c| c.kind == CommentKind::Line && !context.has_handled_comment(c));
      let generated_expr = gen_node(node, context);
      if !leading_comment_items.is_empty() || !trailing_comment_items.is_empty() || has_trailing_line_comment {
        // the comments make it multi-line, so put the expression on its own line
        expr_items.push_signal(Signal::StartIndent);
        if leading_comment_items.is_empty() {
          expr_items.push_signal(Signal::NewLine);
        } else {
          expr_items.extend(surround_with_new_lines(leading_comment_items));
        }
        expr_items.extend(generated_expr);
        if trailing_comment_items.is_empty() {
          expr_items.push_signal(Signal::NewLine);
        } else {
          expr_items.extend(trailing_comment_items);
        }
        expr_items.push_signal(Signal::FinishIndent);
      } else {
        let keep_on_one_line = get_keep_on_one_line(node);
        let possible_surround_newlines = get_possible_surround_newlines(node);
        expr_items.extend(if keep_on_one_line {
          with_no_new_lines(generated_expr)
        } else if possible_surround_newlines {
          ir_helpers::surround_with_newlines_indented_if_multi_line(new_line_group(generated_expr), context.config.indent_width)
        } else {
          generated_expr
        });
      }

      // indent the expression relative to the line it's on in the template's text instead of the code
      if let Some(line_indent) = line_indent {
        line_indent.start(&mut items);
        expr_line_indent = Some(line_indent);
      }
      items.extend(expr_items);
    }
    is_head = false;
  }
  return items;

  /// The indentation of a line of a template literal's text.
  #[derive(Clone, Copy)]
  struct TplLineIndent {
    indent_levels: u8,
    align_columns: u8,
  }

  impl TplLineIndent {
    fn new(line_text: &str, indent_width: u8) -> Self {
      let indent_width = std::cmp::max(indent_width, 1) as u32;
      let columns = line_text
        .chars()
        .map_while(|c| match c {
          ' ' => Some(1),
          '\t' => Some(indent_width),
          _ => None,
        })
        .sum::<u32>();
      TplLineIndent {
        indent_levels: std::cmp::min(columns / indent_width, u8::MAX as u32) as u8,
        align_columns: (columns % indent_width) as u8,
      }
    }

    fn start(&self, items: &mut PrintItems) {
      items.push_signal(Signal::StartResettingIndent);
      for _ in 0..self.indent_levels {
        items.push_signal(Signal::StartIndent);
      }
      if self.align_columns > 0 {
        items.push_signal(Signal::StartAlign(self.align_columns));
      }
    }

    fn finish(&self, items: &mut PrintItems) {
      if self.align_columns > 0 {
        items.push_signal(Signal::FinishAlign);
      }
      for _ in 0..self.indent_levels {
        items.push_signal(Signal::FinishIndent);
      }
      items.push_signal(Signal::FinishResettingIndent);
    }
  }

  /// Gets the quasis and expressions in the order they're in the text, without allocating.
  fn get_nodes<'a>(quasis: impl Iterator<Item = Node<'a>>, exprs: impl Iterator<Item = Node<'a>>) -> impl Iterator<Item = Node<'a>> {
    let mut quasis = quasis.peekable();
    let mut exprs = exprs.peekable();
    std::iter::from_fn(move || match (quasis.peek(), exprs.peek()) {
      (Some(quasi), Some(expr)) => {
        if quasi.start() < expr.start() {
          quasis.next()
        } else {
          exprs.next()
        }
      }
      (Some(_), None) => quasis.next(),
      (None, _) => exprs.next(),
    })
  }

  // handle this on a case by case basis for now
  fn get_keep_on_one_line(node: Node) -> bool {
    match node {
      Node::Ident(_) | Node::IdentName(_) | Node::ThisExpr(_) | Node::SuperPropExpr(_) | Node::MetaPropExpr(_) | Node::Str(_) | Node::PrivateName(_) => true,
      Node::TsKeywordType(_) | Node::TsThisType(_) | Node::TsQualifiedName(_) => true,
      Node::TsLitType(lit_type) => !matches!(lit_type.lit, TsLit::Tpl(_)),
      Node::TsTypeRef(type_ref) => type_ref.type_params.is_none(),
      Node::TsTypeQuery(type_query) => type_query.type_args.is_none() && matches!(type_query.expr_name, TsTypeQueryExpr::TsEntityName(_)),
      Node::TsTypeOperator(type_operator) => get_keep_on_one_line(type_operator.type_ann.into()),
      Node::OptChainExpr(expr) => get_keep_on_one_line(expr.base.as_node()),
      Node::MemberExpr(expr) => keep_member_expr_on_one_line(expr),
      Node::CallExpr(expr) => keep_call_expr_on_one_line(expr.into()),
      Node::OptCall(expr) => keep_call_expr_on_one_line(expr.into()),
      _ => false,
    }
  }

  fn get_possible_surround_newlines(node: Node) -> bool {
    match node {
      Node::OptChainExpr(expr) => get_possible_surround_newlines(expr.base.as_node()),
      Node::CondExpr(_) | Node::BinExpr(_) => true,
      Node::TsConditionalType(_) | Node::TsUnionType(_) | Node::TsIntersectionType(_) | Node::TsIndexedAccessType(_) => true,
      Node::TsTypeRef(_) | Node::TsTypeQuery(_) => !get_keep_on_one_line(node),
      Node::TsTypeOperator(type_operator) => get_possible_surround_newlines(type_operator.type_ann.into()),
      Node::MemberExpr(expr) => !keep_member_expr_on_one_line(expr),
      Node::CallExpr(expr) => !keep_call_expr_on_one_line(expr.into()),
      Node::OptCall(expr) => !keep_call_expr_on_one_line(expr.into()),
      _ => false,
    }
  }

  fn keep_member_expr_on_one_line(expr: &MemberExpr) -> bool {
    get_keep_on_one_line(expr.obj.into()) && get_keep_on_one_line(expr.prop.into()) && !matches!(expr.prop, MemberProp::Computed(_))
  }

  fn keep_call_expr_on_one_line(expr: CallOrOptCallExpr) -> bool {
    expr.args().is_empty() && get_keep_on_one_line(expr.callee().into())
  }
}

fn gen_type_assertion<'a>(node: &TsTypeAssertion<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("<"));
  items.extend(gen_node(node.type_ann.into(), context));
  items.push_sc(sc!(">"));
  if context.config.type_assertion_space_before_expression {
    items.push_space();
  }
  items.extend(gen_node(node.expr.into(), context));
  items
}

fn gen_unary_expr<'a>(node: &UnaryExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(get_operator_text(node.op()));
  if is_argument_same_sign(node) {
    // keep `- -1` from becoming `--1`
    items.push_space();
  }
  items.extend(gen_node(node.arg.into(), context));

  if get_should_use_parens(node) {
    items = surround_with_parens(items);
  }

  return items;

  fn get_operator_text(op: UnaryOp) -> &'static StringContainer<'static> {
    match op {
      UnaryOp::Void => sc!("void "),
      UnaryOp::TypeOf => sc!("typeof "),
      UnaryOp::Delete => sc!("delete "),
      UnaryOp::Bang => sc!("!"),
      UnaryOp::Plus => sc!("+"),
      UnaryOp::Minus => sc!("-"),
      UnaryOp::Tilde => sc!("~"),
    }
  }

  /// Gets if the argument starts with the same sign as the operator (ex. `- -1` or `+ ++a`).
  fn is_argument_same_sign(node: &UnaryExpr) -> bool {
    match (node.op(), node.arg) {
      (UnaryOp::Minus, Expr::Unary(arg)) => arg.op() == UnaryOp::Minus,
      (UnaryOp::Plus, Expr::Unary(arg)) => arg.op() == UnaryOp::Plus,
      (UnaryOp::Minus, Expr::Update(arg)) => arg.prefix() && arg.op() == UpdateOp::MinusMinus,
      (UnaryOp::Plus, Expr::Update(arg)) => arg.prefix() && arg.op() == UpdateOp::PlusPlus,
      _ => false,
    }
  }

  fn get_should_use_parens(node: &UnaryExpr) -> bool {
    if let Node::BinExpr(parent) = node.parent() {
      return matches!(parent.op(), BinaryOp::In | BinaryOp::InstanceOf);
    }
    false
  }
}

fn gen_update_expr<'a>(node: &UpdateExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let operator_text = get_operator_text(node.op());
  if node.prefix() {
    items.push_sc(operator_text);
  }
  items.extend(gen_node(node.arg.into(), context));
  if !node.prefix() {
    items.push_sc(operator_text);
  }
  return items;

  fn get_operator_text(operator: UpdateOp) -> &'static StringContainer<'static> {
    match operator {
      UpdateOp::MinusMinus => sc!("--"),
      UpdateOp::PlusPlus => sc!("++"),
    }
  }
}

fn gen_yield_expr<'a>(node: &YieldExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("yield"));
  if node.delegate() {
    items.push_sc(sc!("*"));
  }
  if let Some(arg) = &node.arg {
    items.push_space();
    items.extend(gen_node(arg.into(), context));
  }
  items
}

/* exports */

fn gen_export_named_specifier<'a>(node: &ExportNamedSpecifier<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);

  if node.is_type_only() && !node.parent().type_only() {
    items.push_sc(sc!("type "));
  }

  items.extend(gen_node(node.orig.into(), context));
  if let Some(exported) = node.exported {
    items.push_signal(Signal::SpaceOrNewLine);
    items.push_condition(conditions::indent_if_start_of_line({
      let mut items = PrintItems::new(context.arena);
      items.push_sc(sc!("as "));
      items.extend(gen_node(exported.into(), context));
      items
    }));
  }

  items
}

fn gen_namespace_export_specifier<'a>(node: &ExportNamespaceSpecifier<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("* as "));
  items.extend(gen_node(node.name.into(), context));
  items
}

/* imports */

fn gen_import_named_specifier<'a>(node: &ImportNamedSpecifier<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);

  if node.is_type_only() && !node.parent().type_only() {
    items.push_sc(sc!("type "));
  }

  if let Some(imported) = node.imported {
    items.extend(gen_node(imported.into(), context));
    items.push_signal(Signal::SpaceOrNewLine);
    items.push_condition(conditions::indent_if_start_of_line({
      let mut items = PrintItems::new(context.arena);
      items.push_sc(sc!("as "));
      items.extend(gen_node(node.local.into(), context));
      items
    }));
  } else {
    items.extend(gen_node(node.local.into(), context));
  }

  items
}

fn gen_import_namespace_specifier<'a>(node: &ImportStarAsSpecifier<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("* as "));
  items.extend(gen_node(node.local.into(), context));
  items
}

fn gen_external_module_ref<'a>(node: &TsExternalModuleRef<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  // force everything on a single line
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("require("));
  items.extend(gen_node(node.expr.into(), context));
  items.push_sc(sc!(")"));
  items
}

/* interface / type element */

fn gen_call_signature_decl<'a>(node: &TsCallSignatureDecl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let start_lsil = LineStartIndentLevel::new("startCallSignature");

  items.push_info(start_lsil);
  if let Some(type_params) = node.type_params {
    items.extend(gen_node(type_params.into(), context));
  }
  items.extend(gen_parameters_or_arguments(
    GenParametersOrArgumentsOptions {
      node: node.into(),
      range: node.get_parameters_range(context),
      nodes: node.params.iter().map(|node| node.into()).collect_in(context.arena.bump()),
      custom_close_paren: |context| {
        Some(gen_close_paren_with_type(
          GenCloseParenWithTypeOptions {
            start_lsil,
            type_node: node.type_ann.map(|x| x.into()),
            type_node_separator: None,
            param_count: node.params.len(),
          },
          context,
        ))
      },
      is_parameters: true,
    },
    context,
  ));

  items
}

fn gen_construct_signature_decl<'a>(node: &TsConstructSignatureDecl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let start_lsil = LineStartIndentLevel::new("startConstructSignature");

  items.push_info(start_lsil);
  items.push_sc(sc!("new"));
  if context.config.construct_signature_space_after_new_keyword {
    items.push_space();
  }
  if let Some(type_params) = node.type_params {
    items.extend(gen_node(type_params.into(), context));
  }
  items.extend(gen_parameters_or_arguments(
    GenParametersOrArgumentsOptions {
      node: node.into(),
      range: node.get_parameters_range(context),
      nodes: node.params.iter().map(|node| node.into()).collect_in(context.arena.bump()),
      custom_close_paren: |context| {
        Some(gen_close_paren_with_type(
          GenCloseParenWithTypeOptions {
            start_lsil,
            type_node: node.type_ann.map(|x| x.into()),
            type_node_separator: None,
            param_count: node.params.len(),
          },
          context,
        ))
      },
      is_parameters: true,
    },
    context,
  ));

  items
}

fn gen_index_signature<'a>(node: &TsIndexSignature<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);

  if node.is_static() {
    items.push_sc(sc!("static "));
  }
  if node.readonly() {
    items.push_sc(sc!("readonly "));
  }

  let param: Node<'a> = node.params.first().expect("Expected the index signature to have one parameter.").into();
  items.extend(gen_computed_prop_like(
    |context| gen_node(param, context),
    GenComputedPropLikeOptions {
      inner_node_range: param.range(),
    },
    context,
  ));
  items.extend(gen_type_ann_with_colon_if_exists(node.type_ann, context));

  if node.parent().is::<Class>() && context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }

  items
}

fn gen_method_signature<'a>(node: &TsMethodSignature<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_method_signature_like(
    MethodSignatureLike {
      node: node.into(),
      method_kind: MethodSignatureLikeKind::Method,
      computed: node.computed(),
      optional: node.optional(),
      key: node.key.into(),
      parameters_range: node.get_parameters_range(context),
      type_params: node.type_params.map(|p| p.into()),
      params: node.params.iter().map(|p| p.into()).collect_in(context.arena.bump()),
      type_ann: node.type_ann.map(|p| p.into()),
    },
    context,
  )
}

enum MethodSignatureLikeKind {
  Method,
  Getter,
  Setter,
}

struct MethodSignatureLike<'a> {
  node: Node<'a>,
  method_kind: MethodSignatureLikeKind,
  computed: bool,
  optional: bool,
  key: Node<'a>,
  type_params: Option<Node<'a>>,
  parameters_range: Option<SourceRange>,
  params: BumpVec<'a, Node<'a>>,
  type_ann: Option<Node<'a>>,
}

fn gen_method_signature_like<'a>(node: MethodSignatureLike<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let start_lsil = LineStartIndentLevel::new("startMethodSignature");
  items.push_info(start_lsil);

  match node.method_kind {
    MethodSignatureLikeKind::Getter => items.push_sc(sc!("get ")),
    MethodSignatureLikeKind::Setter => items.push_sc(sc!("set ")),
    MethodSignatureLikeKind::Method => {}
  }

  items.extend(if node.computed {
    gen_computed_prop_like(
      |context| gen_node(node.key, context),
      GenComputedPropLikeOptions {
        inner_node_range: node.key.range(),
      },
      context,
    )
  } else {
    gen_quotable_prop(node.key, context)
  });

  if node.optional {
    items.push_sc(sc!("?"));
  }
  if let Some(type_params) = node.type_params {
    items.extend(gen_node(type_params, context));
  }

  let param_count = node.params.len();
  items.extend(gen_parameters_or_arguments(
    GenParametersOrArgumentsOptions {
      node: node.node,
      range: node.parameters_range,
      nodes: node.params,
      custom_close_paren: {
        let type_node = node.type_ann;
        move |context| {
          Some(gen_close_paren_with_type(
            GenCloseParenWithTypeOptions {
              start_lsil,
              type_node,
              type_node_separator: None,
              param_count,
            },
            context,
          ))
        }
      },
      is_parameters: true,
    },
    context,
  ));

  items
}

fn gen_property_signature<'a>(node: &TsPropertySignature<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  if node.readonly() {
    items.push_sc(sc!("readonly "));
  }

  items.extend(if node.computed() {
    gen_computed_prop_like(
      |context| gen_node(node.key.into(), context),
      GenComputedPropLikeOptions {
        inner_node_range: node.key.range(),
      },
      context,
    )
  } else {
    gen_quotable_prop(node.key.into(), context)
  });

  if node.optional() {
    items.push_sc(sc!("?"));
  }
  items.extend(gen_type_ann_with_colon_if_exists(node.type_ann, context));

  items
}

fn gen_quotable_prop<'a>(node: Node<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  match context.config.quote_props {
    QuoteProps::AsNeeded => match node {
      Node::Str(str_lit) => {
        if let Some(text) = str_lit.value().as_str()
          && is_text_valid_identifier(text)
        {
          gen_from_raw_string(context.arena, text)
        } else {
          gen_node(node, context)
        }
      }
      _ => gen_node(node, context),
    },
    QuoteProps::Consistent => match context.use_consistent_quote_props() {
      Some(true) => match node {
        // add quotes
        Node::Ident(ident) => string_literal::gen_non_jsx_text(ident.sym(), context),
        Node::IdentName(ident) => string_literal::gen_non_jsx_text(ident.sym(), context),
        _ => gen_node(node, context),
      },
      Some(false) => match node {
        // remove quotes
        Node::Str(str_lit) => match str_lit.value().as_str() {
          Some(text) => gen_from_raw_string(context.arena, text),
          None => gen_node(node, context),
        },
        _ => gen_node(node, context),
      },
      None => {
        debug_assert!(false, "should always have a value");
        gen_node(node, context)
      }
    },
    QuoteProps::Preserve => gen_node(node, context),
  }
}

fn gen_interface_body<'a>(node: &TsInterfaceBody<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let start_header_lsil = get_parent_lsil(node, context);

  return context.with_maybe_consistent_props(
    node,
    |node| use_consistent_quotes_for_members(node.body.iter().map(|n| n.into())),
    |context, node| {
      gen_membered_body(
        GenMemberedBodyOptions {
          node: node.into(),
          members: node.body.iter().map(|x| x.into()).collect(),
          start_header_lsil,
          brace_position: context.config.interface_declaration_brace_position,
          block_padding: context.config.interface_declaration_block_padding,
          get_forced_blank_line_count: |_, _, context| get_member_spacing_forced_blank_line_count(context.config.interface_declaration_member_spacing),
          separator: context.config.semicolons.into(),
          keep_blank_lines_before_close_token_comments: true,
        },
        context,
      )
    },
  );

  fn get_parent_lsil<'a>(node: &TsInterfaceBody, context: &mut Context<'a>) -> Option<LineStartIndentLevel> {
    for ancestor in node.ancestors() {
      if let Node::TsInterfaceDecl(ancestor) = ancestor {
        return context.get_lsil_for_node(ancestor).map(|x| x.to_owned());
      }
    }
    None
  }
}

fn use_consistent_quotes_for_members<'a>(mut members: impl Iterator<Item = Node<'a>>) -> bool {
  fn check_expr(expr: Expr) -> bool {
    match expr {
      Expr::Ident(ident) => !is_text_valid_identifier(ident.sym()),
      Expr::Lit(Lit::Str(str)) => match str.value().as_str() {
        Some(text) => !is_text_valid_identifier(text),
        None => true,
      },
      _ => false,
    }
  }

  fn check_prop_name(name: PropName) -> bool {
    match name {
      PropName::Ident(ident) => !is_text_valid_identifier(ident.sym()),
      PropName::Str(str) => match str.value().as_str() {
        Some(text) => !is_text_valid_identifier(text),
        None => true,
      },
      _ => false,
    }
  }

  members.any(|m| match m {
    // class members
    // Do not match class properties (Node::ClassProp)
    // With `--strictPropertyInitialization`, TS treats properties
    // with quoted names differently than unquoted ones.
    // See https://github.com/microsoft/TypeScript/pull/20075
    Node::ClassMethod(method) => check_prop_name(method.key),
    // interface members
    Node::TsPropertySignature(signature) => check_expr(signature.key),
    Node::TsGetterSignature(signature) => check_expr(signature.key),
    Node::TsSetterSignature(signature) => check_expr(signature.key),
    // object members
    Node::KeyValueProp(prop) => check_prop_name(prop.key),
    Node::GetterProp(prop) => check_prop_name(prop.key),
    Node::SetterProp(prop) => check_prop_name(prop.key),
    Node::MethodProp(prop) => check_prop_name(prop.key),
    _ => false,
  })
}

fn gen_type_lit<'a>(node: &TsTypeLit<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  return context.with_maybe_consistent_props(
    node,
    |node| use_consistent_quotes_for_members(node.members.iter().map(|n| n.into())),
    |context, node| {
      gen_object_like_node(
        GenObjectLikeNodeOptions {
          node: node.into(),
          members: node.members.iter().map(|m| m.into()).collect(),
          separator: Separator {
            single_line: Some(semi_colon_or_comma_to_separator_value(
              context.config.type_literal_separator_kind_single_line,
              context,
            )),
            multi_line: Some(semi_colon_or_comma_to_separator_value(
              context.config.type_literal_separator_kind_multi_line,
              context,
            )),
          },
          prefer_hanging: context.config.type_literal_prefer_hanging,
          prefer_single_line: context.config.type_literal_prefer_single_line,
          force_single_line: false,
          force_multi_line: false,
          surround_single_line_with_spaces: context.config.type_literal_space_surrounding_properties,
          blank_lines: context.config.type_literal_member_spacing.into(),
          node_sorter: None,
        },
        context,
      )
    },
  );

  fn semi_colon_or_comma_to_separator_value<'a>(value: SemicolonOrComma, context: &mut Context<'a>) -> SeparatorValue {
    match value {
      SemicolonOrComma::Comma => SeparatorValue::Comma(context.config.type_literal_trailing_commas),
      SemicolonOrComma::Semicolon => SeparatorValue::Semicolon(context.config.semicolons),
    }
  }
}

/* jsx */

fn gen_jsx_attribute<'a>(node: &JSXAttr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.name.into(), context));
  if let Some(value) = &node.value {
    items.push_sc(sc!("="));
    let surround_with_braces = context.token_finder.get_previous_token_if_open_brace(value).is_some();
    let inner_items = gen_node(value.into(), context);
    items.extend(if surround_with_braces {
      gen_as_jsx_expr_container(node.range(), inner_items, context)
    } else {
      inner_items
    });
  }
  items
}

fn gen_jsx_closing_element<'a>(node: &JSXClosingElement<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("</"));
  items.extend(gen_jsx_tag_comments(node.name.range(), context));
  items.extend(gen_node(node.name.into(), context));
  items.push_sc(sc!(">"));
  items
}

fn gen_jsx_closing_fragment<'a>(node: &'a JSXClosingFragment, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("</"));
  items.extend(gen_jsx_tag_comments(SourceRange::new(node.end() - 1, node.end()), context));
  items.push_sc(sc!(">"));
  items
}

/// Generates the comments in a jsx tag that are before the given range (ex. before the
/// name or `>`) with a space before them, so a comment after the `/` of a closing tag
/// doesn't merge with it.
fn gen_jsx_tag_comments<'a>(next_range: SourceRange, context: &mut Context<'a>) -> PrintItems<'a> {
  let comments = context.comments.leading_comments_with_previous(next_range.start);
  if !comments.clone().any(|c| !context.has_handled_comment(c)) {
    return PrintItems::new(context.arena);
  }
  let mut items = PrintItems::new(context.arena);
  items.push_space();
  items.extend(gen_comments_as_leading(&next_range, comments, context));
  items
}

fn handle_jsx_surrounding_parens<'a>(inner_items: PrintItems<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  if !is_jsx_paren_expr_handled_node(context.current_node, context) {
    if should_jsx_surround_newlines(context.current_node, context) {
      return surround_with_newlines_indented_if_multi_line(inner_items, context.config.indent_width);
    } else {
      return inner_items;
    }
  }

  if let Some(container) = context.parent().to::<JSXExprContainer>()
    && context.config.jsx_multi_line_parens != JsxMultiLineParens::Always
  {
    // the container already puts the jsx on its own lines
    if should_surround_jsx_expr_container_expr_with_newlines(container, context) {
      return inner_items;
    }
    return surround_with_newlines_indented_if_multi_line(inner_items, context.config.indent_width);
  }

  // ex. `(<div />).props`
  let are_parens_required = match context.parent() {
    Node::ParenExpr(paren_expr) => is_jsx_paren_expr_required(paren_expr.into(), paren_expr.parent()),
    _ => false,
  };
  let start_ln = LineNumber::new("conditionalParenStart");
  let end_ln = LineNumber::new("conditionalParenEnd");
  let mut items = PrintItems::new(context.arena);
  let inner_items_rc = inner_items.into_rc_path();

  items.push_info(start_ln);
  items.extend(gen_line_numbers_region_start(context.arena, &[end_ln]));
  let mut condition = if_true_or(
    "parensOrNewlinesIfMultipleLines",
    context
      .arena
      .alloc_resolver(move |context| condition_helpers::is_multiple_lines(context, start_ln, end_ln)),
    surround_with_parens(surround_with_new_lines(with_indent(inner_items_rc.into_print_items(context.arena)))),
    if are_parens_required {
      let items = inner_items_rc.into_print_items(context.arena);
      surround_with_parens(if context.config.paren_expression_space_around {
        surround_with_spaces(items)
      } else {
        items
      })
    } else {
      let mut items = PrintItems::new(context.arena);
      items.push_signal(Signal::PossibleNewLine);
      items.extend(inner_items_rc.into_print_items(context.arena));
      items
    },
  );
  let condition_reevaluation = condition.create_reevaluation();
  items.push_condition(condition);

  items.push_info(end_ln);
  // the end line changes when the line breaks after the jsx, which
  // happens after the condition was evaluated with the end line on the first line
  items.push_reevaluation(condition_reevaluation);
  return items;

  fn should_jsx_surround_newlines<'a>(node: Node<'a>, context: &Context<'a>) -> bool {
    let mut parent = node.parent().unwrap();
    while let Some(paren_expr) = parent.to::<ParenExpr>() {
      if node_helpers::has_surrounding_comments(paren_expr.expr.into(), context.program) {
        return false;
      }
      parent = parent.parent().unwrap();
    }

    match parent.to::<JSXExprContainer>() {
      // the container already puts the jsx on its own lines
      Some(container) => !should_surround_jsx_expr_container_expr_with_newlines(container, context),
      None => false,
    }
  }
}

fn is_jsx_paren_expr_handled_node<'a>(node: Node<'a>, context: &Context<'a>) -> bool {
  if context.config.jsx_multi_line_parens == JsxMultiLineParens::Never {
    return false;
  }

  if !matches!(node.kind(), NodeKind::JSXElement | NodeKind::JSXFragment) {
    return false;
  }

  let mut parent = node.parent().unwrap();
  // Only wrap the top-level JSX element in parens
  if matches!(parent.kind(), NodeKind::JSXElement | NodeKind::JSXFragment) {
    return false;
  }

  if node_helpers::has_surrounding_comments(node, context.program) {
    return false;
  }

  while parent.is::<ParenExpr>() {
    if node_helpers::has_surrounding_comments(parent, context.program) {
      return false;
    }
    parent = parent.parent().unwrap();
  }

  if context.config.jsx_multi_line_parens == JsxMultiLineParens::Always {
    return true;
  }

  // do not allow in expr statement, argument, attributes, jsx exprs, or member exprs
  !matches!(
    parent.kind(),
    NodeKind::ExprStmt | NodeKind::ExprOrSpread | NodeKind::JSXExprContainer | NodeKind::MemberExpr
  )
}

/// Gets if the parens around a top-level JSX element or fragment (ex. `(<div />)`
/// or `((<div />))`) are removed because of `jsx.multiLineParens: never`.
fn is_jsx_paren_expr_removed<'a>(node: &'a ParenExpr<'a>, context: &Context<'a>) -> bool {
  if context.config.jsx_multi_line_parens != JsxMultiLineParens::Never {
    return false;
  }

  // start from the innermost parens so all the parens are checked
  let mut node = node;
  while let Expr::Paren(inner) = node.expr {
    node = inner;
  }

  if !matches!(node.expr.kind(), NodeKind::JSXElement | NodeKind::JSXFragment) {
    return false;
  }

  if node_helpers::has_surrounding_comments(node.expr.into(), context.program) {
    return false;
  }

  // keep when any of the parens have comments
  let mut child: Node<'a> = node.into();
  let mut parent = node.parent();
  loop {
    if node_helpers::has_surrounding_comments(child, context.program) {
      return false;
    }
    let Some(paren_expr) = parent.to::<ParenExpr>() else {
      break;
    };
    child = paren_expr.into();
    parent = paren_expr.parent();
  }

  match parent {
    Node::ExprOrSpread(expr_or_spread) => expr_or_spread.spread().is_none(),
    _ => !is_jsx_paren_expr_required(child, parent),
  }
}

/// Gets if the parens around a JSX element or fragment are required because
/// the JSX starts a member, call, or similar expression (ex. `(<div />).props`).
fn is_jsx_paren_expr_required(paren_expr: Node, parent: Node) -> bool {
  let paren_range = paren_expr.range();
  match parent {
    Node::MemberExpr(member_expr) => member_expr.obj.range() == paren_range,
    Node::CallExpr(call_expr) => call_expr.callee.range() == paren_range,
    Node::OptCall(call_expr) => call_expr.callee.range() == paren_range,
    Node::NewExpr(new_expr) => new_expr.callee.range() == paren_range,
    Node::TaggedTpl(tagged_tpl) => tagged_tpl.tag.range() == paren_range,
    Node::TsNonNullExpr(_) | Node::TsInstantiation(_) => true,
    _ => false,
  }
}

fn gen_jsx_element<'a>(node: &JSXElement<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let items = if let Some(closing) = node.closing {
    // pre element bodies should be formatted as-is
    if node.opening.name.text_fast(context.program) == "pre" {
      let mut items = gen_node(node.opening.into(), context);
      let in_between_range = SourceRange::new(node.opening.end(), closing.start());
      let in_between_text = in_between_range.text_fast(context.program);
      items.extend(gen_file_text_as_is(in_between_text, closing.start(), TrimLineEnds::Yes, context));
      items.extend(gen_node(closing.into(), context));
      items
    } else {
      let result = gen_jsx_with_opening_and_closing(
        GenJsxWithOpeningAndClosingOptions {
          opening_element: node.opening.into(),
          closing_element: closing.into(),
          children: node.children.iter().map(|x| x.into()).collect(),
        },
        context,
      );
      context.store_info_range_for_node(node, (result.start_ln, result.end_ln));
      result.items
    }
  } else {
    let start_ln = LineNumber::new("jsxElementStart");
    let end_ln = LineNumber::new("jsxElementEnd");
    let mut items = PrintItems::new(context.arena);

    context.store_info_range_for_node(node, (start_ln, end_ln));

    items.push_info(start_ln);
    items.extend(gen_node(node.opening.into(), context));
    items.push_info(end_ln);
    items
  };

  handle_jsx_surrounding_parens(items, context)
}

fn gen_jsx_empty_expr<'a>(node: &JSXEmptyExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_comment_collection(get_jsx_empty_expr_comments(node, context), None, None, context)
}

fn gen_jsx_expr_container<'a>(node: &JSXExprContainer<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  // Don't send JSX empty expressions to gen_node because it will not handle comments
  // the way they should be specifically handled for empty expressions.
  match &node.expr {
    JSXExpr::JSXEmptyExpr(expr) => {
      // keep the braces beside block comments (ex. `{/*` and `*/}`) so they work with an editor's toggle comment
      let surround_with_new_lines =
        !has_only_same_line_block_comments(expr, context) && should_surround_jsx_expr_container_with_newlines(node.expr.range(), context.program);
      let gen_inner = gen_jsx_empty_expr(expr, context);
      let surround_with_space = context.config.jsx_expression_container_space_surrounding_expression;
      gen_as_jsx_expr_container_with_new_lines(node.expr.range(), gen_inner, surround_with_new_lines, surround_with_space, context)
    }
    JSXExpr::Expr(expr) => {
      let surround_with_new_lines = should_surround_jsx_expr_container_expr_with_newlines(node, context);
      let surround_with_space = match get_jsx_expr_container_literal(*expr, context) {
        Some(Expr::Object(_)) => context.config.jsx_expression_container_space_surrounding_object_literal,
        Some(Expr::Array(_)) => context.config.jsx_expression_container_space_surrounding_array_literal,
        _ => context.config.jsx_expression_container_space_surrounding_expression,
      };
      let gen_inner = gen_node(expr.into(), context);
      gen_as_jsx_expr_container_with_new_lines(node.expr.range(), gen_inner, surround_with_new_lines, surround_with_space, context)
    }
  }
}

fn gen_as_jsx_expr_container<'a>(inner_range: SourceRange, inner_items: PrintItems<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let surround_with_new_lines = should_surround_jsx_expr_container_with_newlines(inner_range, context.program);
  let surround_with_space = context.config.jsx_expression_container_space_surrounding_expression;
  gen_as_jsx_expr_container_with_new_lines(inner_range, inner_items, surround_with_new_lines, surround_with_space, context)
}

fn gen_as_jsx_expr_container_with_new_lines<'a>(
  inner_range: SourceRange,
  inner_items: PrintItems<'a>,
  surround_with_new_lines: bool,
  surround_with_space: bool,
  context: &mut Context<'a>,
) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("{"));
  if surround_with_new_lines {
    items.push_signal(Signal::NewLine);
    items.push_signal(Signal::StartIndent);
    items.extend(inner_items);
    items.extend(gen_trailing_comments_as_statements(&inner_range, context));
    items.push_signal(Signal::NewLine);
    items.push_signal(Signal::FinishIndent);
  } else if surround_with_space {
    // no space at the end or start of a line (ex. when the expression starts or ends on another line)
    items.push_signal(Signal::SpaceIfNotTrailing);
    items.extend(inner_items);
    items.push_condition(if_false(
      "spaceIfNotStartOfLine",
      condition_resolvers::is_start_of_line(),
      Signal::SpaceIfNotTrailing.into_print_items(context.arena),
    ));
  } else {
    items.extend(inner_items);
  }
  items.push_sc(sc!("}"));

  items
}

fn should_surround_jsx_expr_container_with_newlines(expr: SourceRange, program: Program) -> bool {
  let expr_start_line = expr.start_line_fast(program);
  for comment in expr.leading_comments_fast(program) {
    if comment.kind == CommentKind::Line {
      return true;
    } else if comment.start_line_fast(program) < expr_start_line {
      return true;
    }
  }
  let expr_end_line = expr.end_line_fast(program);
  for comment in expr.trailing_comments_fast(program) {
    if comment.kind == CommentKind::Line || comment.end_line_fast(program) > expr_end_line {
      return true;
    }
  }

  false
}

/// Gets if the braces of a container with an expression go on their own lines
/// because of comments or a newline after the open brace that's maintained.
fn should_surround_jsx_expr_container_expr_with_newlines<'a>(node: &JSXExprContainer<'a>, context: &Context<'a>) -> bool {
  should_surround_jsx_expr_container_with_newlines(node.expr.range(), context.program)
    || !context.config.jsx_expression_container_prefer_single_line
      && has_new_line_after_jsx_expr_container_open_brace(node, context.program)
      // the parens already put multi-line jsx on its own lines (ex. `{(` and `)}`)
      && !is_jsx_surrounded_by_multi_line_parens(node, context)
}

/// Gets if the container's expression starts on a line after its open brace.
fn has_new_line_after_jsx_expr_container_open_brace(node: &JSXExprContainer, program: Program) -> bool {
  match node.expr {
    JSXExpr::Expr(expr) => node.start_line_fast(program) != expr.start_line_fast(program),
    JSXExpr::JSXEmptyExpr(_) => false,
  }
}

/// Gets if the container's expression is jsx that `jsx.multiLineParens: always`
/// surrounds with parens when it's on multiple lines.
fn is_jsx_surrounded_by_multi_line_parens<'a>(node: &JSXExprContainer<'a>, context: &Context<'a>) -> bool {
  if context.config.jsx_multi_line_parens != JsxMultiLineParens::Always {
    return false;
  }
  let JSXExpr::Expr(mut expr) = node.expr else {
    return false;
  };
  while let Expr::Paren(paren_expr) = expr {
    expr = paren_expr.expr;
  }
  is_jsx_paren_expr_handled_node(expr.into(), context)
}

/// Gets the object or array literal the expression will be generated as
/// when there are no comments between it and the braces of its container.
fn get_jsx_expr_container_literal<'a>(expr: Expr<'a>, context: &Context<'a>) -> Option<Expr<'a>> {
  let mut expr = expr;
  loop {
    if node_helpers::has_surrounding_comments(expr.into(), context.program) {
      return None;
    }
    match expr {
      Expr::Object(_) | Expr::Array(_) => return Some(expr),
      // look through parens that won't be kept (ex. `{({ value: true })}`)
      Expr::Paren(paren_expr) if should_skip_paren_expr(paren_expr, context) => expr = paren_expr.expr,
      _ => return None,
    }
  }
}

fn gen_jsx_fragment<'a>(node: &JSXFragment<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let result = gen_jsx_with_opening_and_closing(
    GenJsxWithOpeningAndClosingOptions {
      opening_element: node.opening.into(),
      closing_element: node.closing.into(),
      children: node.children.iter().map(|x| x.into()).collect(),
    },
    context,
  );

  context.store_info_range_for_node(node, (result.start_ln, result.end_ln));

  handle_jsx_surrounding_parens(result.items, context)
}

fn gen_jsx_member_expr<'a>(node: &JSXMemberExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.obj.into(), context));
  items.push_sc(sc!("."));
  items.extend(gen_node(node.prop.into(), context));
  items
}

fn gen_jsx_namespaced_name<'a>(node: &JSXNamespacedName<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.ns.into(), context));
  items.push_sc(sc!(":"));
  items.extend(gen_node(node.name.into(), context));
  items
}

fn gen_jsx_opening_element<'a>(node: &JSXOpeningElement<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let space_before_self_closing_tag_slash = context.config.jsx_self_closing_element_space_before_slash;
  let force_use_new_lines = get_force_is_multi_line(node, context);
  let prefer_newline_before_close_bracket = get_should_prefer_newline_before_close_bracket(node, context);
  let start_lsil = LineStartIndentLevel::new("openingElementStart");
  let mut items = PrintItems::new(context.arena);

  items.push_info(start_lsil);
  items.push_sc(sc!("<"));
  items.extend(gen_jsx_tag_comments(node.name.range(), context));
  items.extend(gen_node(node.name.into(), context));
  if let Some(type_args) = node.type_args {
    items.extend(gen_node(type_args.into(), context));
  }

  if node.attrs.len() == 1 && node.type_args.is_none() && is_jsx_attr_with_string(&node.attrs[0]) {
    items.push_space();
    items.extend(gen_node(node.attrs[0].into(), context));
  } else if !node.attrs.is_empty() {
    let mut multi_line_options = ir_helpers::MultiLineOptions::surround_newlines_indented();
    multi_line_options.newline_at_end = prefer_newline_before_close_bracket;
    items.extend(gen_separated_values(
      GenSeparatedValuesParams {
        nodes: node.attrs.iter().map(|p| NodeOrSeparator::Node(p.into())).collect(),
        prefer_hanging: context.config.jsx_attributes_prefer_hanging,
        force_use_new_lines,
        blank_lines: ListBlankLines::Remove,
        separator: Separator::none(),
        single_line_options: ir_helpers::SingleLineOptions::separated_line_starting_with_space(context.arena),
        multi_line_options,
        force_possible_newline_at_start: false,
        node_sorter: None,
        disallow_inline_multi_line_new_line_groups: false,
      },
      context,
    ));
  }

  // generate trailing comments on different lines
  let name_or_type_arg_end = node.type_args.map(|t| t.end()).unwrap_or_else(|| node.name.end());
  let last_node_end = node
    .attrs
    .last()
    .map(|n| get_jsx_attr_range(n.into(), context).end)
    .unwrap_or(name_or_type_arg_end);

  let generated_comments = gen_comments_as_statements(last_node_end.trailing_comments_fast(context.program), None, context);
  if !generated_comments.is_empty() {
    if node.attrs.is_empty() {
      items.push_signal(Signal::NewLine);
    }
    items.extend(with_indent(generated_comments));
    items.push_signal(Signal::NewLine);
  }

  // when hanging, the attributes don't end with a new line before the bracket
  if context.config.jsx_attributes_prefer_hanging && prefer_newline_before_close_bracket {
    items.push_condition(conditions::new_line_if_hanging(context.arena, start_lsil, None));
  }
  if node.self_closing() {
    if space_before_self_closing_tag_slash {
      items.push_force_current_line_indentation();
      items.extend(space_if_not_start_line(context.arena));
    }
    items.push_sc(sc!("/"));
  }
  items.push_sc(sc!(">"));

  return items;

  fn get_force_is_multi_line<'a>(node: &JSXOpeningElement<'a>, context: &mut Context<'a>) -> bool {
    if context.config.jsx_attributes_prefer_single_line {
      false
    } else if let Some(first_attrib) = node.attrs.first() {
      node_helpers::get_use_new_lines_for_nodes(&node.name, &get_jsx_attr_range(first_attrib.into(), context), context.program)
    } else {
      false
    }
  }

  fn get_should_prefer_newline_before_close_bracket<'a>(node: &JSXOpeningElement<'a>, context: &mut Context<'a>) -> bool {
    let bracket_pos_config = match node.self_closing() {
      true => context.config.jsx_self_closing_element_bracket_position,
      false => context.config.jsx_opening_element_bracket_position,
    };
    match bracket_pos_config {
      SameOrNextLinePosition::Maintain => {
        if let Some(last_attr) = node.attrs.last() {
          get_jsx_attr_range(last_attr.into(), context).end_line_fast(context.program) < node.end_line_fast(context.program)
        } else {
          false
        }
      }
      SameOrNextLinePosition::NextLine => true,
      SameOrNextLinePosition::SameLine => false,
    }
  }

  fn is_jsx_attr_with_string(node: &JSXAttrOrSpread) -> bool {
    if let JSXAttrOrSpread::JSXAttr(attrib) = node {
      if let Some(value) = attrib.value {
        return value.kind() == NodeKind::Str;
      }
    }
    false
  }
}

fn gen_jsx_opening_fragment<'a>(node: &'a JSXOpeningFragment, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("<"));
  items.extend(gen_jsx_tag_comments(SourceRange::new(node.end() - 1, node.end()), context));
  items.push_sc(sc!(">"));
  items
}

fn gen_jsx_spread_child<'a>(node: &JSXSpreadChild<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let dot3_token = context.token_finder.get_previous_token(&node.expr).filter(|t| t.token == Token::DotDotDot);
  // the comments before the spread operator go before it rather than before the expression
  if let Some(dot3_token) = dot3_token {
    let leading_comments = context.comments.leading_comments_with_previous(dot3_token.start());
    items.extend(gen_comments_as_leading(&dot3_token.range(), leading_comments, context));
  }
  items.push_sc(sc!("..."));
  items.extend(gen_node(node.expr.into(), context));
  let inner_start = dot3_token.map(|t| t.start()).unwrap_or_else(|| node.expr.start());
  gen_as_jsx_expr_container(SourceRange::new(inner_start, node.expr.end()), items, context)
}

fn gen_jsx_text<'a>(node: &JSXText<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);

  for (i, line) in get_lines(node.text_fast(context.program)).into_iter().enumerate() {
    if i > 0 {
      items.push_signal(Signal::NewLine);
      items.push_signal(Signal::NewLine);
    }

    let mut was_last_space_or_newline = true;
    for word in line.split(utils::is_jsx_space_char) {
      if !was_last_space_or_newline {
        items.push_signal(Signal::SpaceOrNewLine);
        was_last_space_or_newline = true;
      }
      if !word.is_empty() {
        items.push_str(word);
        was_last_space_or_newline = false;
      }
    }
  }

  return ir_helpers::new_line_group(items);

  fn get_lines(node_text: &str) -> Vec<String> {
    let mut past_line: Option<&str> = None;
    let lines = node_text
      .trim_matches(utils::is_jsx_whitespace_char)
      .lines()
      .map(|line| line.trim_matches(utils::is_jsx_whitespace_char));
    let mut result = Vec::new();
    let mut current_line = String::new();

    for line in lines {
      if let Some(past_line) = past_line {
        if !line.is_empty() && past_line.is_empty() && !current_line.is_empty() {
          result.push(current_line);
          current_line = String::new();
        }
      }

      if !line.is_empty() {
        if !current_line.is_empty() {
          current_line.push(' ');
        }
        current_line.push_str(line);
      }

      past_line.replace(line);
    }

    if !current_line.is_empty() {
      result.push(current_line);
    }

    result
  }
}

/* literals */

fn gen_big_int_literal<'a>(node: &BigInt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  node.text_fast(context.program).to_string().into_print_items(context.arena)
}

fn gen_bool_literal<'a>(arena: &'a Arena, node: &Bool) -> PrintItems<'a> {
  match node.value() {
    true => "true",
    false => "false",
  }
  .into_print_items(arena)
}

fn gen_num_literal<'a>(node: &Number<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  node.text_fast(context.program).into_print_items(context.arena)
}

fn gen_reg_exp_literal<'a>(node: &'a Regex, context: &mut Context<'a>) -> PrintItems<'a> {
  // the exp and flags should not be nodes so just ignore that (swc issue #511)
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("/"));
  items.push_str_runtime_width_computed(node.exp());
  items.push_sc(sc!("/"));
  items.push_str_runtime_width_computed(node.flags());
  items
}

fn gen_string_literal<'a>(node: &Str<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut string_value = string_literal::get_value(node, context);
  if let Some(options) = get_class_names_sort_options(node.into(), context) {
    let sorted_value = tailwind::sort_class_names(string_value, &options, &get_tailwind_project(context));
    string_value = context.alloc_cow_str(sorted_value);
  }
  if node.parent().is::<JSXAttr>() {
    string_literal::gen_jsx_text(string_value, context)
  } else {
    string_literal::gen_non_jsx_text(string_value, context)
  }
}

fn get_tpl_element_class_names_sort_options<'a>(node: &TplElement<'a>, context: &Context<'a>) -> Option<tailwind::SortOptions> {
  let Some(Node::Tpl(tpl)) = node.as_node().parent() else {
    return None;
  };
  // these are the template literal's, which `gen_tpl` gets once for all its elements
  let (tpl_start, mut options) = context.tpl_class_names_sort_options?;
  if tpl_start != tpl.start() {
    return None;
  }
  let index = tpl.quasis.binary_search_by_key(&node.start(), |quasi| quasi.start()).ok()?;
  let is_last = index >= tpl.exprs.len();
  let text = node.text_fast(context.program);
  // the class at an end is only part of a class name when the text
  // isn't separated from the neighbouring expression by whitespace
  options.ignore_first = if index > 0 {
    !text.starts_with(tailwind::is_class_separator)
  } else {
    options.ignore_first
  };
  options.ignore_last = if is_last {
    options.ignore_last
  } else {
    !text.ends_with(tailwind::is_class_separator)
  };
  options.collapse_start &= index == 0;
  options.collapse_end &= is_last;
  Some(options)
}

/// Gets how to sort the class names in the provided string or template literal, or
/// `None` when it's not somewhere that's known to have class names. This looks for
/// the same places as prettier-plugin-tailwindcss, but only where the text may be
/// part of the class names (ex. not in `styles["p-4 flex"]` or `x === "p-4 flex"`).
fn get_class_names_sort_options<'a>(node: Node<'a>, context: &Context<'a>) -> Option<tailwind::SortOptions> {
  if context.config.jsx_sort_class_names.kind != JsxClassNamesSortOrder::Tailwind {
    return None;
  }
  let options = find_class_names_sort_options(node, context)?;
  // moving the classes around an escaped whitespace character (ex. a line continuation)
  // would change the value or escape the closing quote
  (!has_escaped_class_separator(get_class_names_text(node, context))).then_some(options)
}

fn find_class_names_sort_options<'a>(node: Node<'a>, context: &Context<'a>) -> Option<tailwind::SortOptions> {
  let mut options = tailwind::SortOptions {
    preserve_whitespace: context.config.jsx_sort_class_names.preserve_whitespace,
    preserve_duplicates: context.config.jsx_sort_class_names.preserve_duplicates,
    ..Default::default()
  };
  let text = get_class_names_text(node, context);
  let starts_with_separator = text.starts_with(tailwind::is_class_separator);
  let ends_with_separator = text.ends_with(tailwind::is_class_separator);
  // if the text is at the start and the end of the string the child evaluates to, which is when what's
  // beside the child is beside the text and so needs whitespace to not be part of the class at that end
  let mut is_at_start = true;
  let mut is_at_end = true;
  let mut child = node;
  while let Some(parent) = child.parent() {
    let mut keeps_ends = false;
    // this stops at the first parent where the child isn't what has the class names, which
    // also stops the search right away for most strings and template literals in a file
    match parent {
      Node::JSXAttr(attr) => return is_class_names_jsx_attr(attr, context).then_some(options),
      Node::CallExpr(call_expr) => {
        if let Callee::Expr(callee) = call_expr.callee
          && child.start() >= callee.end()
          && is_class_names_function(callee, context)
        {
          return Some(options);
        }
      }
      Node::OptCall(call_expr) => {
        if child.start() >= call_expr.callee.end() && is_class_names_function(call_expr.callee, context) {
          return Some(options);
        }
      }
      Node::TaggedTpl(tagged_tpl) => {
        // the text of a template whose tag isn't configured isn't class names (ex. emotion's `css`)
        if child.start() < tagged_tpl.tpl.start() || !is_class_names_function(tagged_tpl.tag, context) {
          return None;
        }
        // only the text of the template has class names, not the strings in its expressions
        if child.kind() == node.kind() && child.range() == node.range() {
          return Some(options);
        }
      }
      Node::BinExpr(bin_expr) if bin_expr.op() == BinaryOp::Add => {
        // the whitespace between concatenated strings separates their class names
        keeps_ends = true;
        if child.start() == bin_expr.left.start() {
          options.collapse_end = false;
          let is_separated = ends_with_separator || get_class_names_text(bin_expr.right.into(), context).starts_with(tailwind::is_class_separator);
          options.ignore_last |= is_at_end && !is_separated;
          is_at_end = false;
        } else {
          options.collapse_start = false;
          let is_separated = starts_with_separator || get_class_names_text(bin_expr.left.into(), context).ends_with(tailwind::is_class_separator);
          options.ignore_first |= is_at_start && !is_separated;
          is_at_start = false;
        }
      }
      Node::Tpl(tpl) => {
        // this is an expression in a template literal, so the whitespace at an end may
        // only be removed when the text next to it has whitespace to separate the classes
        if let Some(index) = tpl.exprs.iter().position(|expr| expr.start() == child.start()) {
          keeps_ends = true;
          let text_before = tpl.quasis[index].text_fast(context.program);
          let text_after = tpl.quasis[index + 1].text_fast(context.program);
          let is_separated_before = text_before.ends_with(tailwind::is_class_separator);
          let is_separated_after = text_after.starts_with(tailwind::is_class_separator);
          options.collapse_start &= is_separated_before;
          options.collapse_end &= is_separated_after;
          // nothing is before the first expression or after the last one when there's no text there
          let is_first = index == 0 && text_before.is_empty();
          let is_last = index + 1 == tpl.exprs.len() && text_after.is_empty();
          options.ignore_first |= is_at_start && !is_first && !is_separated_before && !starts_with_separator;
          options.ignore_last |= is_at_end && !is_last && !is_separated_after && !ends_with_separator;
          is_at_start &= is_first;
          is_at_end &= is_last;
        }
      }
      // these evaluate to one of their operands
      Node::BinExpr(bin_expr) if matches!(bin_expr.op(), BinaryOp::LogicalAnd | BinaryOp::LogicalOr | BinaryOp::NullishCoalescing) => keeps_ends = true,
      // a string in the type of one of these is under a type node, which stops the search
      Node::ParenExpr(_) | Node::CondExpr(_) | Node::TsAsExpr(_) | Node::TsSatisfiesExpr(_) | Node::TsNonNullExpr(_) | Node::TsConstAssertion(_) => {
        keeps_ends = true
      }
      Node::MemberExpr(member_expr) => {
        // the object may have class names (ex. `["p-4", "flex"].join(" ")`), but not the
        // property or an object that's indexed into (ex. `styles["p-4 flex"]`)
        if child.start() != member_expr.obj.start() || matches!(member_expr.prop, MemberProp::Computed(_)) {
          return None;
        }
      }
      // these hold class names that get combined (ex. `cn(["p-4", { flex: active }])`)
      Node::JSXExprContainer(_)
      | Node::ExprOrSpread(_)
      | Node::SpreadElement(_)
      | Node::ArrayLit(_)
      | Node::ObjectLit(_)
      | Node::KeyValueProp(_)
      | Node::OptChainExpr(_) => {}
      // anything else, like a member expression's property or a comparison, doesn't
      _ => return None,
    }
    if !keeps_ends {
      is_at_start = false;
      is_at_end = false;
    }
    child = parent;
  }
  None
}

/// Gets the text within the quotes of a string or template literal and otherwise an empty string.
fn get_class_names_text<'a>(node: Node<'a>, context: &Context<'a>) -> &'a str {
  match node {
    Node::Str(_) | Node::Tpl(_) => {
      let text = node.text_fast(context.program);
      &text[1..text.len() - 1]
    }
    _ => "",
  }
}

/// Gets if the text has a backslash that escapes whitespace (ex. `\` then a newline).
fn has_escaped_class_separator(text: &str) -> bool {
  let mut is_escaped = false;
  for c in text.chars() {
    if is_escaped && tailwind::is_class_separator(c) {
      return true;
    }
    is_escaped = !is_escaped && c == '\\';
  }
  false
}

fn is_class_names_jsx_attr(attr: &JSXAttr, context: &Context) -> bool {
  let name = attr.name.text_fast(context.program);
  matches!(name, "class" | "className")
    || context
      .config
      .jsx_sort_class_names
      .attributes
      .iter()
      .any(|attribute_name| attribute_name == name)
}

fn get_tailwind_project<'a>(context: &Context<'a>) -> tailwind::Project<'a> {
  let config = &context.config.jsx_sort_class_names;
  tailwind::Project {
    prefix: config.prefix.as_deref(),
    theme: &config.theme,
    variants: &config.variants,
    utilities: &config.utilities,
  }
}

/// Gets if the expression starts with one of the configured function names (ex. `cn` in `cn.foo("")`).
fn is_class_names_function<'a>(expr: Expr, context: &Context<'a>) -> bool {
  if context.config.jsx_sort_class_names.functions.is_empty() {
    return false;
  }

  let mut expr = expr;
  loop {
    expr = match expr {
      Expr::Ident(ident) => {
        let name = ident.text_fast(context.program);
        return context.config.jsx_sort_class_names.functions.iter().any(|function_name| function_name == name);
      }
      Expr::Member(member_expr) => member_expr.obj,
      Expr::Call(call_expr) => match call_expr.callee {
        Callee::Expr(callee) => callee,
        _ => return false,
      },
      Expr::OptChain(opt_chain_expr) => match opt_chain_expr.base {
        OptChainBase::Member(member_expr) => member_expr.obj,
        OptChainBase::Call(call_expr) => call_expr.callee,
      },
      _ => return false,
    };
  }
}

mod string_literal {
  use super::*;

  pub fn gen_non_jsx_text<'a>(string_value: &'a str, context: &mut Context<'a>) -> PrintItems<'a> {
    match context.config.quote_style {
      QuoteStyle::AlwaysDouble => format_with_double(string_value, context),
      QuoteStyle::AlwaysSingle => format_with_single(string_value, context),
      QuoteStyle::PreferDouble => handle_prefer_double(string_value, context),
      QuoteStyle::PreferSingle => handle_prefer_single(string_value, context),
    }
  }

  pub fn gen_jsx_text<'a>(string_value: &'a str, context: &mut Context<'a>) -> PrintItems<'a> {
    // JSX attributes cannot contain escaped quotes so regardless of
    // configuration, allow changing the quote style to single or
    // double depending on if it contains the opposite quote
    match context.config.jsx_quote_style {
      JsxQuoteStyle::PreferDouble => handle_prefer_double(string_value, context),
      JsxQuoteStyle::PreferSingle => handle_prefer_single(string_value, context),
    }
  }

  /// Gets the value of the string literal, which is a slice of the file's text when
  /// it doesn't have any escaped quotes.
  pub fn get_value<'a>(node: &Str<'a>, context: &mut Context<'a>) -> &'a str {
    let raw_string_text = node.text_fast(context.program);
    if raw_string_text.len() <= 2 {
      return "";
    }
    let string_value = &raw_string_text[1..raw_string_text.len() - 1];
    if !string_value.contains('\\') {
      return string_value;
    }
    let is_double_quote = raw_string_text.starts_with('"');

    let value = match is_double_quote {
      true => remove_needless_quote_backslashes(string_value.replace("\\\"", "\"")),
      false => remove_needless_quote_backslashes(string_value.replace("\\'", "'")),
    };
    return context.alloc_str(&value);

    fn remove_needless_quote_backslashes(text: String) -> String {
      // People may write string literals that look like the following:
      // * "test \' test"
      // * 'test \" test'
      // ...if so, remove these backslashes
      let mut new_string = String::with_capacity(text.len());
      let mut was_last_backslash = false;
      for c in text.chars() {
        if c == '\\' && !was_last_backslash {
          was_last_backslash = true;
        } else {
          if was_last_backslash && c != '\'' && c != '"' {
            new_string.push('\\');
          }
          new_string.push(c);
          was_last_backslash = false;
        }
      }
      if was_last_backslash {
        // backslashes can be the last character in a jsx string literal
        new_string.push('\\');
      }
      new_string
    }
  }

  fn handle_prefer_double<'a>(string_value: &'a str, context: &mut Context<'a>) -> PrintItems<'a> {
    if double_to_single(string_value) <= 0 {
      format_with_double(string_value, context)
    } else {
      format_with_single(string_value, context)
    }
  }

  fn handle_prefer_single<'a>(string_value: &'a str, context: &mut Context<'a>) -> PrintItems<'a> {
    if double_to_single(string_value) >= 0 {
      format_with_single(string_value, context)
    } else {
      format_with_double(string_value, context)
    }
  }

  fn format_with_double<'a>(string_value: &'a str, context: &mut Context<'a>) -> PrintItems<'a> {
    const DOUBLE_QUOTE_SC: &StringContainer = sc!("\"");
    let string_value = if string_value.contains('"') {
      context.alloc_str(&string_value.replace('"', "\\\""))
    } else {
      string_value
    };
    let mut items = PrintItems::new(context.arena);
    items.push_sc(DOUBLE_QUOTE_SC);
    items.extend(gen_from_raw_string(context.arena, string_value));
    items.push_sc(DOUBLE_QUOTE_SC);
    items
  }

  fn format_with_single<'a>(string_value: &'a str, context: &mut Context<'a>) -> PrintItems<'a> {
    const SINGLE_QUOTE_SC: &StringContainer = sc!("'");
    let string_value = if string_value.contains('\'') {
      context.alloc_str(&string_value.replace('\'', "\\'"))
    } else {
      string_value
    };
    let mut items = PrintItems::new(context.arena);
    items.push_sc(SINGLE_QUOTE_SC);
    items.extend(gen_from_raw_string(context.arena, string_value));
    items.push_sc(SINGLE_QUOTE_SC);
    items
  }

  fn double_to_single(string_value: &str) -> i32 {
    let mut double_count = 0;
    let mut single_count = 0;
    for c in string_value.chars() {
      match c {
        '"' => double_count += 1,
        '\'' => single_count += 1,
        _ => {}
      }
    }

    double_count - single_count
  }
}

/* top level */

fn gen_module<'a>(node: &Module<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_program(
    ProgramInfo {
      range: node.range(),
      shebang: node.shebang(),
      statements: node.body.iter().map(|x| x.into()).collect(),
    },
    context,
  )
}

fn gen_script<'a>(node: &Script<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_program(
    ProgramInfo {
      range: node.range(),
      shebang: node.shebang(),
      statements: node.body.iter().map(|x| x.into()).collect(),
    },
    context,
  )
}

struct ProgramInfo<'a, 'b> {
  range: SourceRange,
  shebang: &'b Option<dprint_swc_ext::swc::atoms::Atom>,
  statements: Vec<Node<'a>>,
}

fn gen_program<'a, 'b>(node: ProgramInfo<'a, 'b>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  if let Some(shebang) = node.shebang {
    items.push_sc(sc!("#!"));
    items.push_str(shebang);
    if let Some(first_statement) = node.statements.first() {
      // write the newline now instead of expecting one, so the infos at the start of
      // the first statement are on its line
      items.push_signal(Signal::NewLine);
      let blank_line_count = get_maintained_blank_line_count(&node.range.start, first_statement, context);
      if blank_line_count > 0 {
        push_blank_lines(&mut items, blank_line_count);
      }
    } else {
      items.push_signal(Signal::ExpectNewLine);
      let shebang_end = node.range.start + "#!".len() + shebang.len();
      items.extend(gen_trailing_comments_as_statements(&shebang_end.range(), context));
    }
  }

  items.extend(gen_statements(node.range, node.statements, context));

  items
}

/* patterns */

fn gen_array_pat<'a>(node: &ArrayPat<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_array_like_nodes(
    GenArrayLikeNodesOptions {
      node: node.into(),
      range: get_brackets_range(node, context),
      nodes: node.elems.iter().map(|x| x.as_ref().map(|elem| elem.into())).collect(),
      prefer_hanging: context.config.array_pattern_prefer_hanging,
      line_per_element: true,
      prefer_single_line: context.config.array_pattern_prefer_single_line,
      trailing_commas: context.config.array_pattern_trailing_commas,
      space_around: context.config.array_pattern_space_around,
    },
    context,
  ));
  if node.optional() {
    items.push_sc(sc!("?"));
  }
  items.extend(gen_type_ann_with_colon_if_exists(node.type_ann, context));
  return items;

  /// Gets the range of the brackets, which the pattern's range goes past when it's
  /// optional or has a type annotation (ex. `[a, b]?: T`).
  fn get_brackets_range<'a>(node: &ArrayPat<'a>, context: &Context<'a>) -> SourceRange {
    if !node.optional() && node.type_ann.is_none() {
      return node.range();
    }
    // the type annotation is a child node, so a `]` in it isn't one of these tokens
    let tokens = get_tokens_from_children_with_tokens(node.into(), context.program);
    let open_bracket = tokens.iter().find(|t| t.token == Token::LBracket);
    let close_bracket = tokens.iter().rev().find(|t| t.token == Token::RBracket);
    match (open_bracket, close_bracket) {
      (Some(open_bracket), Some(close_bracket)) => SourceRange::new(open_bracket.start(), close_bracket.end()),
      _ => node.range(),
    }
  }
}

fn gen_assign_pat<'a>(node: &AssignPat<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.left.into(), context));
  items.extend(gen_assignment(node.right.into(), sc!("="), context));
  items
}

fn gen_assign_pat_prop<'a>(node: &AssignPatProp<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.key.into(), context));
  if let Some(value) = &node.value {
    items.extend(gen_assignment(value.into(), sc!("="), context));
  }
  items
}

fn gen_key_value_pat_prop<'a>(node: &KeyValuePatProp<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.key.into(), context));
  items.extend(gen_assignment(node.value.into(), sc!(":"), context));
  items
}

fn gen_rest_pat<'a>(node: &RestPat<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("..."));
  items.extend(gen_node(node.arg.into(), context));
  items.extend(gen_type_ann_with_colon_if_exists(node.type_ann, context));
  items
}

fn gen_object_pat<'a>(node: &ObjectPat<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_object_like_node(
    GenObjectLikeNodeOptions {
      node: node.into(),
      members: node.props.iter().map(|x| x.into()).collect(),
      separator: get_trailing_commas(node, context).into(),
      prefer_hanging: context.config.object_pattern_prefer_hanging,
      prefer_single_line: context.config.object_pattern_prefer_single_line,
      force_single_line: false,
      force_multi_line: is_node_definitely_above_line_width(node.range(), context),
      surround_single_line_with_spaces: context.config.object_pattern_space_surrounding_properties,
      blank_lines: ListBlankLines::Maintain,
      node_sorter: None,
    },
    context,
  ));
  if node.optional() {
    items.push_sc(sc!("?"));
  }
  items.extend(gen_type_ann_with_colon_if_exists(node.type_ann, context));
  return items;

  fn get_trailing_commas<'a>(node: &ObjectPat, context: &Context<'a>) -> TrailingCommas {
    if let Some(last) = node.props.last() {
      if last.kind() == NodeKind::RestPat {
        return TrailingCommas::Never;
      }
    }
    context.config.object_pattern_trailing_commas
  }
}

/* properties */

fn gen_method_prop<'a>(node: &MethodProp<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_class_or_object_method(
    ClassOrObjectMethod {
      node: node.into(),
      parameters_range: node.get_parameters_range(context),
      decorators: None,
      accessibility: None,
      is_static: false,
      is_async: node.function.is_async(),
      is_abstract: false,
      is_override: false,
      kind: ClassOrObjectMethodKind::Method,
      is_generator: node.function.is_generator(),
      is_optional: false,
      key: node.key.into(),
      type_params: node.function.type_params.map(|x| x.into()),
      params: get_function_params(node.function, context),
      return_type: node.function.return_type.map(|x| x.into()),
      body: node.function.body.map(|x| x.into()),
    },
    context,
  )
}

struct ClassOrObjectMethod<'a> {
  node: Node<'a>,
  parameters_range: Option<SourceRange>,
  decorators: Option<&'a [&'a Decorator<'a>]>,
  accessibility: Option<Accessibility>,
  is_static: bool,
  is_async: bool,
  is_abstract: bool,
  kind: ClassOrObjectMethodKind,
  is_generator: bool,
  is_optional: bool,
  is_override: bool,
  key: Node<'a>,
  type_params: Option<Node<'a>>,
  params: BumpVec<'a, Node<'a>>,
  return_type: Option<Node<'a>>,
  body: Option<Node<'a>>,
}

enum ClassOrObjectMethodKind {
  Getter,
  Setter,
  Method,
  Constructor,
}

impl From<MethodKind> for ClassOrObjectMethodKind {
  fn from(kind: MethodKind) -> ClassOrObjectMethodKind {
    match kind {
      MethodKind::Getter => ClassOrObjectMethodKind::Getter,
      MethodKind::Setter => ClassOrObjectMethodKind::Setter,
      MethodKind::Method => ClassOrObjectMethodKind::Method,
    }
  }
}

fn gen_class_or_object_method<'a>(node: ClassOrObjectMethod<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  if let Some(decorators) = node.decorators.as_ref() {
    items.extend(gen_decl_decorators(decorators, context));
  }

  let start_header_lsil = LineStartIndentLevel::new("methodStartHeader");
  items.push_info(start_header_lsil);

  if let Some(accessibility) = node.accessibility {
    items.push_str_runtime_width_computed(accessibility_to_str(accessibility));
    items.push_space();
  }
  if node.is_static {
    items.push_sc(sc!("static "));
  }
  if node.is_abstract {
    items.push_sc(sc!("abstract "));
  }
  if node.is_override {
    items.push_sc(sc!("override "));
  }
  if node.is_async {
    items.push_sc(sc!("async "));
  }

  match node.kind {
    ClassOrObjectMethodKind::Getter => items.push_sc(sc!("get ")),
    ClassOrObjectMethodKind::Setter => items.push_sc(sc!("set ")),
    ClassOrObjectMethodKind::Method | ClassOrObjectMethodKind::Constructor => {}
  }

  if node.is_generator {
    items.push_sc(sc!("*"));
  }
  items.extend(gen_quotable_prop(node.key, context));
  if node.is_optional {
    items.push_sc(sc!("?"));
  }
  if let Some(type_params) = node.type_params {
    items.extend(gen_node(type_params, context));
  }
  if get_use_space_before_parens(&node.kind, context) {
    items.push_space()
  }

  let param_count = node.params.len();
  items.extend(gen_parameters_or_arguments(
    GenParametersOrArgumentsOptions {
      node: node.node,
      range: node.parameters_range,
      nodes: node.params,
      custom_close_paren: {
        let return_type = node.return_type;
        move |context| {
          Some(gen_close_paren_with_type(
            GenCloseParenWithTypeOptions {
              start_lsil: start_header_lsil,
              type_node: return_type,
              type_node_separator: None,
              param_count,
            },
            context,
          ))
        }
      },
      is_parameters: true,
    },
    context,
  ));

  if let Some(body) = node.body {
    let brace_position = get_brace_position(&node.kind, context);
    items.extend(gen_brace_separator(
      GenBraceSeparatorOptions {
        brace_position,
        open_brace_token: context.token_finder.get_first_open_brace_token_within(&body),
        start_header_lsil: Some(start_header_lsil),
      },
      context,
    ));
    items.extend(gen_node(body, context));
  } else if context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }

  return items;

  fn get_use_space_before_parens<'a>(kind: &ClassOrObjectMethodKind, context: &mut Context<'a>) -> bool {
    match kind {
      ClassOrObjectMethodKind::Constructor => context.config.constructor_space_before_parentheses,
      ClassOrObjectMethodKind::Getter => context.config.get_accessor_space_before_parentheses,
      ClassOrObjectMethodKind::Setter => context.config.set_accessor_space_before_parentheses,
      ClassOrObjectMethodKind::Method => context.config.method_space_before_parentheses,
    }
  }

  fn get_brace_position<'a>(kind: &ClassOrObjectMethodKind, context: &mut Context<'a>) -> BracePosition {
    match kind {
      ClassOrObjectMethodKind::Constructor => context.config.constructor_brace_position,
      ClassOrObjectMethodKind::Getter => context.config.get_accessor_brace_position,
      ClassOrObjectMethodKind::Setter => context.config.set_accessor_brace_position,
      ClassOrObjectMethodKind::Method => context.config.method_brace_position,
    }
  }
}

fn accessibility_to_str(accessibility: Accessibility) -> &'static str {
  match accessibility {
    Accessibility::Private => "private",
    Accessibility::Protected => "protected",
    Accessibility::Public => "public",
  }
}

/* statements */

fn gen_block_stmt<'a>(node: &BlockStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_block(
    |stmts, context| gen_statements(node.get_inner_range(context), stmts, context),
    GenBlockOptions {
      range: Some(node.range()),
      children: node.stmts.iter().map(|x| x.into()).collect(),
      block_padding: get_block_stmt_block_padding(node, context),
      keep_blank_lines_before_close_token_comments: true,
    },
    context,
  )
}

fn get_block_stmt_block_padding<'a>(node: &BlockStmt, context: &Context<'a>) -> BlockPadding {
  let config = &context.config;
  match node.parent() {
    Node::StaticBlock(_) => config.static_block_block_padding,
    Node::DoWhileStmt(_) => config.do_while_statement_block_padding,
    Node::SwitchCase(_) => config.switch_case_block_padding,
    _ => config.block_padding,
  }
}

fn gen_function_body<'a>(node: &FunctionBody<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_block(
    |stmts, context| gen_statements(node.get_inner_range(context), stmts, context),
    GenBlockOptions {
      range: Some(node.range()),
      children: node.stmts.iter().map(|x| x.into()).collect(),
      block_padding: get_function_body_block_padding(node, context),
      keep_blank_lines_before_close_token_comments: true,
    },
    context,
  )
}

fn get_function_body_block_padding<'a>(node: &FunctionBody, context: &Context<'a>) -> BlockPadding {
  let config = &context.config;
  let get_method_block_padding = |kind: MethodKind| match kind {
    MethodKind::Method => config.method_block_padding,
    MethodKind::Getter => config.get_accessor_block_padding,
    MethodKind::Setter => config.set_accessor_block_padding,
  };
  match node.parent() {
    Node::Function(function) => match function.parent() {
      Node::FnDecl(_) => config.function_declaration_block_padding,
      Node::FnExpr(expr) => {
        if expr.parent().kind() == NodeKind::ExportDefaultDecl && expr.ident.is_some() {
          config.function_declaration_block_padding
        } else {
          config.function_expression_block_padding
        }
      }
      Node::ClassMethod(method) => get_method_block_padding(method.method_kind()),
      Node::PrivateMethod(method) => get_method_block_padding(method.method_kind()),
      Node::MethodProp(_) => config.method_block_padding,
      Node::GetterProp(_) => config.get_accessor_block_padding,
      Node::SetterProp(_) => config.set_accessor_block_padding,
      _ => config.block_padding,
    },
    Node::Constructor(_) => config.constructor_block_padding,
    Node::ArrowExpr(_) => config.arrow_function_block_padding,
    _ => config.block_padding,
  }
}

fn gen_break_stmt<'a>(node: &BreakStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);

  items.push_sc(sc!("break"));
  if let Some(label) = node.label {
    items.push_space();
    items.extend(gen_node(label.into(), context));
  }
  if context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }

  items
}

fn gen_continue_stmt<'a>(node: &ContinueStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);

  items.push_sc(sc!("continue"));
  if let Some(label) = node.label {
    items.push_space();
    items.extend(gen_node(label.into(), context));
  }
  if context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }

  items
}

fn gen_debugger_stmt<'a>(_: &'a DebuggerStmt, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);

  items.push_sc(sc!("debugger"));
  if context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }

  items
}

fn gen_do_while_stmt<'a>(node: &DoWhileStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  // the braces are technically optional on do while statements
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("do"));
  items.extend(gen_brace_separator(
    GenBraceSeparatorOptions {
      brace_position: context.config.do_while_statement_brace_position,
      open_brace_token: if let Stmt::Block(_) = node.body {
        context.token_finder.get_first_open_brace_token_within(node)
      } else {
        None
      },
      start_header_lsil: None,
    },
    context,
  ));
  items.extend(gen_node(node.body.into(), context));
  if context.config.semicolons.is_true() || matches!(node.body, Stmt::Block(_)) {
    items.extend(gen_control_flow_separator(
      context.config.do_while_statement_next_control_flow_position,
      &node.body.range(),
      "while",
      None,
      None,
      context,
    ));
  } else {
    // if ASI and the body is not a block, then we just always
    // put this on the next line for simplicity for now
    items.push_signal(Signal::NewLine);
  }
  items.push_sc(sc!("while"));
  let open_paren_token = context.token_finder.get_previous_token_if_open_paren(&node.test.range());
  if use_space_after_keyword(context.config.do_while_statement_space_after_while_keyword, open_paren_token, context) {
    items.push_space();
  }
  items.extend(gen_node_in_parens(
    |context| gen_node(node.test.into(), context),
    GenNodeInParensOptions {
      inner_range: node.test.range(),
      prefer_hanging: context.config.do_while_statement_prefer_hanging,
      allow_open_paren_trailing_comments: false,
      single_line_space_around: context.config.do_while_statement_space_around,
      inline_multi_line_last_value_start_ln: None,
    },
    context,
  ));
  if context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }
  items
}

fn gen_export_all<'a>(node: &ExportAll<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  if node.type_only() {
    items.push_sc(sc!("export type * from "));
  } else {
    items.push_sc(sc!("export * from "));
  }
  items.extend(gen_node(node.src.into(), context));

  if let Some(with_clause) = node.with {
    items.extend(gen_with_clause(with_clause, context));
  }

  if context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }

  items
}

fn gen_with_clause<'a>(node: &ObjectLit<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let previous_token_text = node.previous_token_fast(context.program).text_fast(context.program);
  items.push_sc(if previous_token_text == "assert" { sc!(" assert ") } else { sc!(" with ") });
  items.extend(gen_node(node.into(), context));
  items
}

fn gen_empty_stmt<'a>(_: &EmptyStmt, context: &mut Context<'a>) -> PrintItems<'a> {
  sc!(";").into_print_items(context.arena)
}

fn gen_export_assignment<'a>(node: &TsExportAssignment<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);

  items.push_sc(sc!("export"));
  items.extend(gen_assignment(node.expr.into(), sc!("="), context));
  if context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }

  items
}

fn gen_namespace_export<'a>(node: &TsNamespaceExportDecl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("export as namespace "));
  items.extend(gen_node(node.id.into(), context));

  if context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }

  items
}

fn gen_expr_stmt<'a>(stmt: &ExprStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  if context.config.semicolons.is_true() || stmt.parent().is::<DoWhileStmt>() {
    return gen_inner(stmt, context);
  } else {
    return gen_for_prefix_semi_colon_insertion(stmt, context);
  }

  fn gen_inner<'a>(stmt: &ExprStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
    let mut items = PrintItems::new(context.arena);
    items.extend(gen_node(stmt.expr.into(), context));
    if context.config.semicolons.is_true() {
      items.push_sc(sc!(";"));
    }
    items
  }

  fn gen_for_prefix_semi_colon_insertion<'a>(stmt: &ExprStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
    let generated_node = gen_inner(stmt, context);
    let generated_node = generated_node.into_rc_path();
    let brace_condition_ref = context.take_expr_stmt_single_line_parent_brace_ref(); // always clear this
    return if should_add_semi_colon(&generated_node).unwrap_or(false) {
      let mut items = PrintItems::new(context.arena);
      if let Some(brace_condition_ref) = brace_condition_ref {
        // Do not add a semi-colon when the semi-colon is within an if stmt or for-like stmt where
        // there are no braces on the parent (ex. `if (true) []`) as this would break the code.
        items.push_condition(if_true(
          "semiColonIfBrace",
          context.arena.alloc_resolver(move |context| context.resolved_condition(&brace_condition_ref)),
          sc!(";").into_print_items(context.arena),
        ));
      } else {
        items.push_sc(sc!(";"));
      }
      items.extend(generated_node.into_print_items(context.arena));
      items
    } else {
      generated_node.into_print_items(context.arena)
    };

    fn should_add_semi_colon<'a>(path: &Option<PrintItemPath<'a>>) -> Option<bool> {
      // todo: this needs to be improved
      if let Some(path) = path {
        for item in PrintItemsIterator::new(path) {
          match item {
            PrintItem::String(value) => {
              if value.text.starts_with("++") || value.text.starts_with("--") {
                return Some(false); // don't need to add for increment/decrement
              }
              if let Some(c) = value.text.chars().next() {
                return utils::is_prefix_semi_colon_insertion_char(c).into();
              }
            }
            PrintItem::Condition(condition) => {
              // It's an assumption here that the true and false paths of the
              // condition will both contain the same text to look for. This is probably not robust
              // and perhaps instead there should be a way to do something like "get the next character" in
              // the printer.
              if let Some(result) = should_add_semi_colon(condition.true_path()) {
                return Some(result);
              }
              if let Some(result) = should_add_semi_colon(condition.false_path()) {
                return Some(result);
              }
            }
            PrintItem::RcPath(items) => {
              if let Some(result) = should_add_semi_colon(&Some(items)) {
                return Some(result);
              }
            }
            _ => { /* do nothing */ }
          }
        }
      }

      None
    }
  }
}

fn gen_for_stmt<'a>(node: &ForStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let start_header_ln = LineNumber::new("startHeader");
  let start_header_lsil = LineStartIndentLevel::new("startHeader");
  let end_header_ln = LineNumber::new("endHeader");
  let first_semi_colon = match &node.init {
    Some(init) => context.token_finder.get_first_semi_colon_after(init),
    None => node.tokens_fast(context.program).iter().find(|t| t.token == Token::Semi),
  }
  .expect("Expected to find a semi-colon in for stmt.");
  let second_semi_colon = match &node.test {
    Some(test) => context.token_finder.get_first_semi_colon_after(&test.range()),
    None => context.token_finder.get_first_semi_colon_after(&first_semi_colon.range()),
  }
  .expect("Expected to find second semi-colon in for stmt.");
  let first_inner_node = node.init.as_ref().map(|init| init.range()).unwrap_or(first_semi_colon.range());
  let last_inner_node = node.update.as_ref().map(|update| update.range()).unwrap_or(second_semi_colon.range());
  let inner_range = SourceRange::new(first_inner_node.start(), last_inner_node.end());
  let force_use_new_lines = get_use_new_lines(&first_inner_node, &inner_range, context);
  let mut items = PrintItems::new(context.arena);
  items.push_info(start_header_ln);
  items.push_info(start_header_lsil);
  items.push_sc(sc!("for"));
  let open_paren_token = node.tokens_fast(context.program).get(1).filter(|token| token.token == Token::LParen);
  if use_space_after_keyword(context.config.for_statement_space_after_for_keyword, open_paren_token, context) {
    items.push_space();
  }
  // these are generated before the init is, which would otherwise take them as its leading comments
  if let Some(open_paren_token) = open_paren_token {
    for comment in get_comments_before_token(open_paren_token, context) {
      if let Some(generated_comment) = gen_comment(comment, context) {
        items.extend(generated_comment);
        items.push_space();
      }
    }
  }

  let separator_after_semicolons = if context.config.for_statement_space_after_semicolons {
    Signal::SpaceOrNewLine
  } else {
    Signal::PossibleNewLine
  };
  // the comments in an empty clause have no node to be generated with (ex. `for (let i = 5; 0 <= --i; /* empty */) {}`)
  let generated_init = ir_helpers::new_line_group({
    let mut items = PrintItems::new(context.arena);
    match &node.init {
      Some(init) => items.extend(gen_node(init.into(), context)),
      None => items.extend(gen_empty_clause_comments(first_semi_colon, context)),
    }
    items.push_sc(sc!(";"));
    if node.test.is_none() {
      let comments = gen_empty_clause_comments(second_semi_colon, context);
      if !comments.is_empty() {
        items.push_space();
        items.extend(comments);
      }
      items.push_sc(sc!(";"));
      if node.update.is_none() {
        items.extend(gen_trailing_comments(&second_semi_colon.range(), context));
      }
    }
    items
  });
  let generated_test = node.test.as_ref().map(|test| {
    ir_helpers::new_line_group({
      let mut items = PrintItems::new(context.arena);
      items.extend(gen_node(test.into(), context));
      items.push_sc(sc!(";"));
      if node.update.is_none() {
        items.extend(gen_trailing_comments(&second_semi_colon.range(), context));
      }
      items
    })
  });
  let generated_update = node.update.as_ref().map(|update| ir_helpers::new_line_group(gen_node(update.into(), context)));

  items.extend(gen_node_in_parens(
    |context| {
      let arena = context.arena;
      ir_helpers::gen_separated_values(
        move |_| {
          let mut generated_nodes = BumpVec::with_capacity_in(3, arena.bump());
          generated_nodes.push(ir_helpers::GeneratedValue::from_items(generated_init));
          if let Some(generated_test) = generated_test {
            generated_nodes.push(ir_helpers::GeneratedValue::from_items(generated_test));
          }
          if let Some(generated_update) = generated_update {
            generated_nodes.push(ir_helpers::GeneratedValue::from_items(generated_update));
          }
          generated_nodes
        },
        ir_helpers::GenSeparatedValuesOptions {
          prefer_hanging: context.config.for_statement_prefer_hanging,
          force_use_new_lines,
          max_blank_lines: 0,
          indent_width: context.config.indent_width,
          single_line_options: ir_helpers::SingleLineOptions::separated_same_line(separator_after_semicolons.into_print_items(context.arena)),
          multi_line_options: ir_helpers::MultiLineOptions::same_line_no_indent(),
          force_possible_newline_at_start: false,
        },
      )
      .items
    },
    GenNodeInParensOptions {
      inner_range,
      prefer_hanging: context.config.for_statement_prefer_hanging,
      allow_open_paren_trailing_comments: false,
      single_line_space_around: context.config.for_statement_space_around,
      inline_multi_line_last_value_start_ln: None,
    },
    context,
  ));

  items.push_info(end_header_ln);

  items.extend(
    gen_conditional_brace_body(
      GenConditionalBraceBodyOptions {
        body_node: node.body.into(),
        use_braces: context.config.for_statement_use_braces,
        brace_position: context.config.for_statement_brace_position,
        block_padding: context.config.for_statement_block_padding,
        single_body_position: Some(context.config.for_statement_single_body_position),
        if_chain_branch: None,
        start_header_info: Some((start_header_ln, start_header_lsil)),
        end_header_info: Some(end_header_ln),
      },
      context,
    )
    .generated_node,
  );

  return items;

  /// Generates the comments before the semi-colon of an empty clause that are on the same line as it.
  fn gen_empty_clause_comments<'a>(semi_colon: &TokenAndSpan, context: &mut Context<'a>) -> PrintItems<'a> {
    let mut comments = get_leading_comments_on_same_line(&semi_colon.range(), context);
    // the comments after an open paren aren't always in the order they appear in
    comments.sort_by_key(|c| c.start());
    gen_comments_same_line(comments, context)
  }

  fn get_use_new_lines<'a>(first_inner_node: &SourceRange, inner_range: &SourceRange, context: &mut Context<'a>) -> bool {
    if context.config.for_statement_prefer_single_line {
      return false;
    }

    let open_paren_token = context.token_finder.get_previous_token_if_open_paren(first_inner_node);
    if open_paren_token.is_some_and(|token| node_helpers::get_use_new_lines_for_nodes(&token.range(), first_inner_node, context.program)) {
      return true;
    }

    // these comments move the clauses to the line after the open paren, which is
    // where they would be when formatting again
    has_any_node_comment_on_different_line(&[*inner_range], context)
  }
}

fn gen_for_in_stmt<'a>(node: &ForInStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let start_header_ln = LineNumber::new("startHeader");
  let start_header_lsil = LineStartIndentLevel::new("startHeader");
  let end_header_ln = LineNumber::new("endHeader");
  let mut items = PrintItems::new(context.arena);
  items.push_info(start_header_ln);
  items.push_info(start_header_lsil);
  items.push_sc(sc!("for"));
  let inner_header_range = SourceRange::new(node.left.start(), node.right.end());
  let open_paren_token = context.token_finder.get_previous_token_if_open_paren(&inner_header_range);
  if use_space_after_keyword(context.config.for_in_statement_space_after_for_keyword, open_paren_token, context) {
    items.push_space();
  }
  let right_start_ln = allows_inline_multi_line(node.right.into(), context, false).then(|| LineNumber::new("rightStart"));
  items.extend(gen_node_in_parens(
    |context| {
      let mut items = PrintItems::new(context.arena);
      items.extend(gen_node(node.left.into(), context));
      items.push_signal(Signal::SpaceOrNewLine);
      items.push_condition(conditions::indent_if_start_of_line({
        let mut items = PrintItems::new(context.arena);
        items.push_sc(sc!("in "));
        if let Some(right_start_ln) = right_start_ln {
          items.push_info(right_start_ln);
        }
        items.extend(gen_node(node.right.into(), context));
        items
      }));
      items
    },
    GenNodeInParensOptions {
      inner_range: inner_header_range,
      prefer_hanging: context.config.for_in_statement_prefer_hanging,
      allow_open_paren_trailing_comments: false,
      single_line_space_around: context.config.for_in_statement_space_around,
      inline_multi_line_last_value_start_ln: right_start_ln,
    },
    context,
  ));
  items.push_info(end_header_ln);

  items.extend(
    gen_conditional_brace_body(
      GenConditionalBraceBodyOptions {
        body_node: node.body.into(),
        use_braces: context.config.for_in_statement_use_braces,
        brace_position: context.config.for_in_statement_brace_position,
        block_padding: context.config.for_in_statement_block_padding,
        single_body_position: Some(context.config.for_in_statement_single_body_position),
        if_chain_branch: None,
        start_header_info: Some((start_header_ln, start_header_lsil)),
        end_header_info: Some(end_header_ln),
      },
      context,
    )
    .generated_node,
  );

  items
}

fn gen_for_of_stmt<'a>(node: &ForOfStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let start_header_ln = LineNumber::new("startHeader");
  let start_header_lsil = LineStartIndentLevel::new("startHeader");
  let end_header_ln = LineNumber::new("endHeader");
  let mut items = PrintItems::new(context.arena);
  items.push_info(start_header_ln);
  items.push_info(start_header_lsil);
  items.push_sc(sc!("for"));
  if node.is_await() {
    if let Some(await_token) = node.tokens_fast(context.program).get(1) {
      for comment in get_comments_before_token(await_token, context) {
        if let Some(generated_comment) = gen_comment(comment, context) {
          items.push_space();
          items.extend(generated_comment);
        }
      }
    }
    items.push_space();
    items.push_sc(sc!("await"));
  }
  let inner_header_range = SourceRange::new(node.left.start(), node.right.end());
  let open_paren_token = context.token_finder.get_previous_token_if_open_paren(&inner_header_range);
  if use_space_after_keyword(context.config.for_of_statement_space_after_for_keyword, open_paren_token, context) {
    items.push_space();
  }
  let right_start_ln = allows_inline_multi_line(node.right.into(), context, false).then(|| LineNumber::new("rightStart"));
  items.extend(gen_node_in_parens(
    |context| {
      let mut items = PrintItems::new(context.arena);
      items.extend(gen_node(node.left.into(), context));
      items.push_signal(Signal::SpaceOrNewLine);
      items.push_condition(conditions::indent_if_start_of_line({
        let mut items = PrintItems::new(context.arena);
        items.push_sc(sc!("of "));
        if let Some(right_start_ln) = right_start_ln {
          items.push_info(right_start_ln);
        }
        items.extend(gen_node(node.right.into(), context));
        items
      }));
      items
    },
    GenNodeInParensOptions {
      inner_range: inner_header_range,
      prefer_hanging: context.config.for_of_statement_prefer_hanging,
      allow_open_paren_trailing_comments: false,
      single_line_space_around: context.config.for_of_statement_space_around,
      inline_multi_line_last_value_start_ln: right_start_ln,
    },
    context,
  ));
  items.push_info(end_header_ln);

  items.extend(
    gen_conditional_brace_body(
      GenConditionalBraceBodyOptions {
        body_node: node.body.into(),
        use_braces: context.config.for_of_statement_use_braces,
        brace_position: context.config.for_of_statement_brace_position,
        block_padding: context.config.for_of_statement_block_padding,
        single_body_position: Some(context.config.for_of_statement_single_body_position),
        if_chain_branch: None,
        start_header_info: Some((start_header_ln, start_header_lsil)),
        end_header_info: Some(end_header_ln),
      },
      context,
    )
    .generated_node,
  );

  items
}

fn gen_if_stmt<'a>(node: &IfStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  // an `else if` continues the chain of the if statement it's in, while any other if statement may start one
  let mut chain_end_condition = None;
  let if_chain_branch = context.take_if_chain_branch().or_else(|| {
    let (branch, condition) = IfChainBranch::start_chain(node, context)?;
    chain_end_condition = Some(condition);
    Some(branch)
  });
  let cons = node.cons;
  let cons_range = cons.range();
  let result = gen_header_with_conditional_brace_body(
    GenHeaderWithConditionalBraceBodyOptions {
      body_node: cons,
      generated_header: {
        let mut items = PrintItems::new(context.arena);
        items.push_sc(sc!("if"));
        let open_paren_token = context.token_finder.get_previous_token_if_open_paren(&node.test.range());
        if use_space_after_keyword(context.config.if_statement_space_after_if_keyword, open_paren_token, context) {
          items.push_space();
        }
        let test = node.test;
        items.extend(gen_node_in_parens(
          |context| gen_node(test.into(), context),
          GenNodeInParensOptions {
            inner_range: test.range(),
            prefer_hanging: context.config.if_statement_prefer_hanging,
            allow_open_paren_trailing_comments: false,
            single_line_space_around: context.config.if_statement_space_around,
            inline_multi_line_last_value_start_ln: None,
          },
          context,
        ));
        items
      },
      use_braces: context.config.if_statement_use_braces,
      brace_position: context.config.if_statement_brace_position,
      block_padding: context.config.if_statement_block_padding,
      single_body_position: Some(context.config.if_statement_single_body_position),
      if_chain_branch,
    },
    context,
  );
  let if_stmt_start_ln = LineNumber::new("ifStmtStart");

  items.push_info(if_stmt_start_ln);
  items.extend(result.generated_node);

  if let Some(alt) = node.alt {
    let alt_if_chain_branch = if_chain_branch.map(|branch| branch.next());

    items.extend(gen_control_flow_separator(
      context.config.if_statement_next_control_flow_position,
      &cons_range,
      "else",
      Some(if_stmt_start_ln),
      Some(result.close_brace_condition_ref),
      context,
    ));

    // generate the leading comments before the else keyword
    let else_keyword = node
      .children_with_tokens_fast(context.program)
      .iter()
      .find(|n| match n {
        NodeOrToken::Token(token) => token.text_fast(context.program) == "else",
        _ => false,
      })
      .expect("Expected to find an else keyword.")
      .unwrap_token();
    items.extend(gen_leading_comments(&else_keyword.range(), context));
    items.extend(gen_leading_comments(&alt.range(), context));

    let start_else_header_ln = LineNumber::new("startElseHeader");
    let start_else_header_lsil = LineStartIndentLevel::new("startElseHeader");
    items.push_info(start_else_header_ln);
    items.push_info(start_else_header_lsil);
    items.push_sc(sc!("else"));

    if let Stmt::If(alt) = alt {
      items.push_space();
      if let Some(branch) = alt_if_chain_branch {
        context.store_if_chain_branch(branch);
      }
      items.extend(gen_node(alt.into(), context));
      // clear it for when the alternate wasn't generated as an if statement (ex. it's ignored)
      context.take_if_chain_branch();
    } else {
      items.extend(
        gen_conditional_brace_body(
          GenConditionalBraceBodyOptions {
            body_node: alt.into(),
            use_braces: context.config.if_statement_use_braces,
            brace_position: context.config.if_statement_brace_position,
            block_padding: context.config.if_statement_block_padding,
            single_body_position: Some(context.config.if_statement_single_body_position),
            if_chain_branch: alt_if_chain_branch,
            start_header_info: Some((start_else_header_ln, start_else_header_lsil)),
            end_header_info: None,
          },
          context,
        )
        .generated_node,
      );
    }
  }

  // resolved after every branch, so all the branches are known when it's looked ahead at
  if let Some(condition) = chain_end_condition {
    items.push_condition(condition);
  }

  items
}

/// A branch of an if-else chain with `useBraces: preferNone`, where every branch gets braces
/// when any of them needs them.
#[derive(Clone, Copy)]
pub(super) struct IfChainBranch<'a> {
  /// What decides whether each branch needs braces, which is set when the branch is generated.
  brace_requirements: &'a [Cell<Option<BraceRequirement>>],
  /// Whether any branch needs braces, which is resolved after the last branch.
  any_requires_braces_ref: ConditionReference,
  index: usize,
}

impl<'a> IfChainBranch<'a> {
  /// Gets the first branch of the chain the if statement starts, along with the condition
  /// to put after the chain's last branch.
  fn start_chain(node: &IfStmt<'a>, context: &mut Context<'a>) -> Option<(Self, Condition<'a>)> {
    if context.config.if_statement_use_braces != UseBraces::PreferNone || node.alt.is_none() {
      return None;
    }
    let brace_requirements: &'a [Cell<Option<BraceRequirement>>] = context.arena.bump().alloc_slice_fill_with(count_branches(node), |_| Cell::new(None));
    let mut condition = if_true(
      "anyIfChainBranchRequiresBraces",
      context.arena.alloc_resolver(move |condition_context| {
        for requirement in brace_requirements.iter().filter_map(|requirement| requirement.get()) {
          if requirement.is_required(condition_context)? {
            return Some(true);
          }
        }
        Some(false)
      }),
      PrintItems::new(context.arena),
    );
    let branch = Self {
      brace_requirements,
      any_requires_braces_ref: condition.create_reference(),
      index: 0,
    };
    return Some((branch, condition));

    fn count_branches(node: &IfStmt) -> usize {
      let mut count = 1;
      let mut alt = node.alt;
      while let Some(stmt) = alt {
        count += 1;
        alt = match stmt {
          Stmt::If(if_stmt) => if_stmt.alt,
          _ => None,
        };
      }
      count
    }
  }

  fn next(self) -> Self {
    Self { index: self.index + 1, ..self }
  }

  fn set_brace_requirement(&self, requirement: BraceRequirement) {
    self.brace_requirements[self.index].set(Some(requirement));
  }

  fn any_branch_requires_braces(&self, condition_context: &mut ConditionResolverContext) -> Option<bool> {
    condition_context.resolved_condition(&self.any_requires_braces_ref)
  }
}

fn gen_labeled_stmt<'a>(node: &LabeledStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.label.into(), context));
  items.push_sc(sc!(":"));

  // not bothering to make this configurable, because who uses labeled statements?
  // edit: ok, maybe I will make this configurable in the future
  let is_inner_stmt_same_line = node.start_line_fast(context.program) == node.body.start_line_fast(context.program);
  if is_inner_stmt_same_line {
    items.push_space();
  } else {
    items.push_signal(Signal::NewLine);
  }

  items.extend(gen_node(node.body.into(), context));

  items
}

fn gen_return_stmt<'a>(node: &ReturnStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("return"));
  if let Some(arg) = &node.arg {
    items.push_space();
    items.extend(gen_node(arg.into(), context));
  }
  if context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }
  items
}

fn gen_switch_stmt<'a>(node: &SwitchStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let start_header_lsil = LineStartIndentLevel::new("startHeader");
  let mut items = PrintItems::new(context.arena);
  items.push_info(start_header_lsil);
  items.push_sc(sc!("switch"));
  let open_paren_token = context.token_finder.get_previous_token_if_open_paren(&node.discriminant.range());
  if use_space_after_keyword(context.config.switch_statement_space_after_switch_keyword, open_paren_token, context) {
    items.push_space();
  }
  items.extend(gen_node_in_parens(
    |context| gen_node(node.discriminant.into(), context),
    GenNodeInParensOptions {
      inner_range: node.discriminant.range(),
      prefer_hanging: context.config.switch_statement_prefer_hanging,
      allow_open_paren_trailing_comments: false,
      single_line_space_around: context.config.switch_statement_space_around,
      inline_multi_line_last_value_start_ln: None,
    },
    context,
  ));
  items.extend(gen_membered_body(
    GenMemberedBodyOptions {
      node: node.into(),
      members: node.cases.iter().map(|&x| x.into()).collect(),
      start_header_lsil: Some(start_header_lsil),
      brace_position: context.config.switch_statement_brace_position,
      block_padding: context.config.switch_statement_block_padding,
      get_forced_blank_line_count: |previous, next, context| {
        // do not put a blank line when the previous case has no body
        if let Node::SwitchCase(previous) = previous {
          if previous.cons.is_empty() {
            return Some(0);
          }
        }

        // Switch cases have custom rules for where the comments end up (based on their indentation),
        // so for here just check that there is no blank line between either the previous comment
        // or previous node
        let leading_comment = next.leading_comments_fast(context.program).last().map(|r| r.range());
        let previous_end_line = if let Some(leading_comment) = leading_comment {
          leading_comment.end_line_fast(context.program)
        } else {
          previous.end_line_fast(context.program)
        };
        Some(cap_blank_line_count(
          next.start_line_fast(context.program).saturating_sub(previous_end_line + 1),
          context,
        ))
      },
      separator: Separator::none(),
      keep_blank_lines_before_close_token_comments: true,
    },
    context,
  ));
  items
}

fn gen_switch_case<'a>(node: &SwitchCase<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let block_stmt_body = get_block_stmt_body(node);
  let mut items = PrintItems::new(context.arena);
  let colon_token = context
    .token_finder
    .get_first_colon_token_after(&if let Some(test) = node.test { test.end() } else { node.start() })
    .expect("Expected to find a colon token.");

  if let Some(test) = &node.test {
    items.push_sc(sc!("case "));
    items.extend(gen_node(test.into(), context));
    items.push_sc(sc!(":"));
  } else {
    items.push_sc(sc!("default:"));
  }

  items.extend(gen_trailing_comments_same_line(&colon_token.range(), context));
  // get the comments on the same line as the end of the case first so they're not
  // generated after the comments on the following lines (ex. `b(); // comment`)
  let generated_same_line_trailing_comments = gen_trailing_comments(&node.range(), context);
  let generated_trailing_comments = gen_trailing_comments_for_case(node, &block_stmt_body, context);
  if !node.cons.is_empty() {
    if let Some(block_stmt_body) = block_stmt_body {
      items.extend(gen_brace_separator(
        GenBraceSeparatorOptions {
          brace_position: context.config.switch_case_brace_position,
          open_brace_token: context.token_finder.get_first_open_brace_token_within(&block_stmt_body),
          start_header_lsil: None,
        },
        context,
      ));
      items.extend(gen_node(node.cons.first().unwrap().into(), context));
    } else {
      items.push_signal(Signal::NewLine);
      items.extend(ir_helpers::with_indent(gen_statements(
        SourceRange::new(colon_token.end(), node.end()),
        node.cons.iter().map(|node| node.into()).collect(),
        context,
      )));
    }
  }

  items.extend(generated_same_line_trailing_comments);
  items.extend(generated_trailing_comments);

  return items;

  fn get_block_stmt_body(node: &SwitchCase) -> Option<SourceRange> {
    if node.cons.len() == 1 {
      if let Some(Stmt::Block(block_stmt)) = node.cons.first() {
        return Some(block_stmt.range());
      }
    }
    None
  }

  fn gen_trailing_comments_for_case<'a>(node: &SwitchCase<'a>, block_stmt_body: &Option<SourceRange>, context: &mut Context<'a>) -> PrintItems<'a> {
    let node_range = node.range();
    let mut items = PrintItems::new(context.arena);
    // generate the trailing comments as statements
    let trailing_comments = get_trailing_comments_as_statements(&node_range, context);
    if !trailing_comments.is_empty() {
      let last_case = node.parent().cases.last();
      let is_last_case = match last_case {
        Some(last_case) => last_case.start() == node_range.start,
        _ => false,
      };
      let mut is_equal_indent = block_stmt_body.is_some();
      // start after the comments on the case's last line since one of them may be a
      // block comment that spans multiple lines (ex. `b(); /* a\n b */`)
      let node_end_line = node_range.end_line_fast(context.program);
      let mut last_range = node_range
        .trailing_comments_fast(context.program)
        .take_while(|c| c.start_line_fast(context.program) == node_end_line)
        .last()
        .map(|c| c.range())
        .unwrap_or(node_range);
      let last_node_column = node_range.start_column_fast(context.program);

      for comment in trailing_comments {
        is_equal_indent = is_equal_indent || comment.start_column_fast(context.program) <= last_node_column;
        let generated_comment = gen_comment_based_on_last_node(
          comment,
          &Some(last_range),
          GenCommentBasedOnLastNodeOptions { separate_with_newlines: true },
          context,
        );

        items.extend(if !is_last_case && is_equal_indent {
          generated_comment
        } else {
          ir_helpers::with_indent(generated_comment)
        });
        last_range = comment.range();
      }
    }
    items
  }
}

fn gen_throw_stmt<'a>(node: &ThrowStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("throw "));
  items.extend(gen_node(node.arg.into(), context));
  if context.config.semicolons.is_true() {
    items.push_sc(sc!(";"));
  }
  items
}

fn gen_try_stmt<'a>(node: &TryStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let brace_position = context.config.try_statement_brace_position;
  let next_control_flow_position = context.config.try_statement_next_control_flow_position;
  let mut last_block_range = node.block.range();
  let mut last_block_start_ln = LineNumber::new("tryStart");

  items.push_info(last_block_start_ln);
  items.push_sc(sc!("try"));

  items.extend(
    gen_conditional_brace_body(
      GenConditionalBraceBodyOptions {
        body_node: node.block.into(),
        use_braces: UseBraces::Always, // braces required
        brace_position: context.config.try_statement_brace_position,
        block_padding: context.config.try_statement_block_padding,
        single_body_position: Some(SameOrNextLinePosition::NextLine),
        if_chain_branch: None,
        start_header_info: None,
        end_header_info: None,
      },
      context,
    )
    .generated_node,
  );

  if let Some(handler) = node.handler {
    let handler_start_ln = LineNumber::new("handlerStart");
    items.push_info(handler_start_ln);
    items.extend(gen_control_flow_separator(
      next_control_flow_position,
      &last_block_range,
      "catch",
      Some(last_block_start_ln),
      None,
      context,
    ));
    last_block_range = handler.range();
    items.extend(gen_node(handler.into(), context));

    // set the next block to check the handler start info
    last_block_start_ln = handler_start_ln;
  }

  if let Some(finalizer) = node.finalizer {
    items.extend(gen_control_flow_separator(
      next_control_flow_position,
      &last_block_range,
      "finally",
      Some(last_block_start_ln),
      None,
      context,
    ));
    items.push_sc(sc!("finally"));
    items.extend(
      gen_conditional_brace_body(
        GenConditionalBraceBodyOptions {
          body_node: finalizer.into(),
          use_braces: UseBraces::Always, // braces required
          brace_position,
          block_padding: context.config.try_statement_block_padding,
          single_body_position: Some(SameOrNextLinePosition::NextLine),
          if_chain_branch: None,
          start_header_info: None,
          end_header_info: None,
        },
        context,
      )
      .generated_node,
    );
  }

  items
}

fn gen_var_decl<'a>(node: &VarDecl<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  if node.declare() {
    items.push_sc(sc!("declare "));
  }
  items.push_sc(match node.decl_kind() {
    VarDeclKind::Const => sc!("const "),
    VarDeclKind::Let => sc!("let "),
    VarDeclKind::Var => sc!("var "),
  });

  items.extend(gen_var_declarators(node.into(), node.decls, context));

  if requires_semi_colon_for_var_or_using_decl(node.into(), context) {
    items.push_sc(sc!(";"));
  }

  items
}

fn requires_semi_colon_for_var_or_using_decl<'a>(node: Node, context: &mut Context<'a>) -> bool {
  let use_semicolons = context.config.semicolons.is_true();
  use_semicolons
    && match node.parent() {
      Some(Node::ForInStmt(node)) => node.start() >= node.body.start(),
      Some(Node::ForOfStmt(node)) => node.start() >= node.body.start(),
      Some(Node::ForStmt(node)) => node.start() >= node.body.start(),
      _ => use_semicolons,
    }
}

fn gen_var_declarators<'a>(parent: Node<'a>, decls: &[&'a VarDeclarator<'a>], context: &mut Context<'a>) -> PrintItems<'a> {
  fn get_use_new_lines<'a>(parent: Node<'a>, decls: &[&'a VarDeclarator<'a>], context: &mut Context<'a>) -> bool {
    if get_use_new_lines_for_nodes(decls, context.config.variable_statement_prefer_single_line, context) {
      true
    } else {
      // probably minified code
      decls.len() >= 2 && is_node_definitely_above_line_width(parent.range(), context)
    }
  }

  let decls_len = decls.len();
  if decls_len == 1 {
    // be lightweight by default
    gen_node(decls[0].into(), context)
  } else if decls_len > 1 {
    let force_use_new_lines = get_use_new_lines(parent, decls, context);
    gen_separated_values(
      GenSeparatedValuesParams {
        nodes: decls.iter().map(|&p| NodeOrSeparator::Node(p.into())).collect(),
        prefer_hanging: context.config.variable_statement_prefer_hanging,
        force_use_new_lines,
        blank_lines: ListBlankLines::Remove,
        separator: TrailingCommas::Never.into(),
        single_line_options: ir_helpers::SingleLineOptions::same_line_maybe_space_separated(context.arena),
        multi_line_options: ir_helpers::MultiLineOptions::same_line_start_hanging_indent(),
        force_possible_newline_at_start: false,
        node_sorter: None,
        disallow_inline_multi_line_new_line_groups: false,
      },
      context,
    )
  } else {
    PrintItems::new(context.arena)
  }
}

fn gen_var_declarator<'a>(node: &VarDeclarator<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);

  items.extend(gen_node(node.name.into(), context));

  if let Some(init) = &node.init {
    items.extend(gen_assignment(init.into(), sc!("="), context));
  }

  // Indent the first variable declarator when there are multiple.
  // Not ideal, but doing this here because of the abstraction used in
  // `gen_var_decl`. In the future this should probably be moved away.

  let parent_decls = match node.parent() {
    Node::VarDecl(parent) => Some(&parent.decls),
    Node::UsingDecl(parent) => Some(&parent.decls),
    _ => None,
  };
  if let Some(var_decls) = parent_decls {
    if var_decls.len() > 1 && var_decls[0].range() == node.range() {
      let items = items.into_rc_path();
      if_true_or(
        "indentIfNotStartOfLine",
        condition_resolvers::is_not_start_of_line(),
        with_indent(items.into_print_items(context.arena)),
        items.into_print_items(context.arena),
      )
      .into_print_items(context.arena)
    } else {
      items
    }
  } else {
    items
  }
}

fn gen_while_stmt<'a>(node: &WhileStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let start_header_ln = LineNumber::new("startHeader");
  let start_header_lsil = LineStartIndentLevel::new("startHeader");
  let end_header_ln = LineNumber::new("endHeader");
  let mut items = PrintItems::new(context.arena);
  items.push_info(start_header_ln);
  items.push_info(start_header_lsil);
  items.push_sc(sc!("while"));
  let open_paren_token = context.token_finder.get_previous_token_if_open_paren(&node.test.range());
  if use_space_after_keyword(context.config.while_statement_space_after_while_keyword, open_paren_token, context) {
    items.push_space();
  }
  items.extend(gen_node_in_parens(
    |context| gen_node(node.test.into(), context),
    GenNodeInParensOptions {
      inner_range: node.test.range(),
      prefer_hanging: context.config.while_statement_prefer_hanging,
      allow_open_paren_trailing_comments: false,
      single_line_space_around: context.config.while_statement_space_around,
      inline_multi_line_last_value_start_ln: None,
    },
    context,
  ));
  items.push_info(end_header_ln);
  items.extend(
    gen_conditional_brace_body(
      GenConditionalBraceBodyOptions {
        body_node: node.body.into(),
        use_braces: context.config.while_statement_use_braces,
        brace_position: context.config.while_statement_brace_position,
        block_padding: context.config.while_statement_block_padding,
        single_body_position: Some(context.config.while_statement_single_body_position),
        if_chain_branch: None,
        start_header_info: Some((start_header_ln, start_header_lsil)),
        end_header_info: Some(end_header_ln),
      },
      context,
    )
    .generated_node,
  );
  items
}

fn gen_with_stmt<'a>(node: &WithStmt<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  // `with` statements are deprecated and forbidden in strict mode, but still valid syntax
  let start_header_ln = LineNumber::new("startHeader");
  let start_header_lsil = LineStartIndentLevel::new("startHeader");
  let end_header_ln = LineNumber::new("endHeader");
  let mut items = PrintItems::new(context.arena);
  items.push_info(start_header_ln);
  items.push_info(start_header_lsil);
  items.push_sc(sc!("with"));
  let open_paren_token = context.token_finder.get_previous_token_if_open_paren(&node.obj.range());
  if use_space_after_keyword(context.config.with_statement_space_after_with_keyword, open_paren_token, context) {
    items.push_space();
  }
  items.extend(gen_node_in_parens(
    |context| gen_node(node.obj.into(), context),
    GenNodeInParensOptions {
      inner_range: node.obj.range(),
      prefer_hanging: context.config.with_statement_prefer_hanging,
      allow_open_paren_trailing_comments: false,
      single_line_space_around: context.config.with_statement_space_around,
      inline_multi_line_last_value_start_ln: None,
    },
    context,
  ));
  items.push_info(end_header_ln);
  items.extend(
    gen_conditional_brace_body(
      GenConditionalBraceBodyOptions {
        body_node: node.body.into(),
        use_braces: context.config.with_statement_use_braces,
        brace_position: context.config.with_statement_brace_position,
        block_padding: context.config.with_statement_block_padding,
        single_body_position: Some(context.config.with_statement_single_body_position),
        if_chain_branch: None,
        start_header_info: Some((start_header_ln, start_header_lsil)),
        end_header_info: Some(end_header_ln),
      },
      context,
    )
    .generated_node,
  );
  items
}

/* types */

fn gen_array_type<'a>(node: &TsArrayType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.elem_type.into(), context));
  items.push_sc(sc!("[]"));
  items
}

fn gen_conditional_type<'a>(node: &TsConditionalType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let top_most_data = get_top_most_data(node, context);
  let is_parent_conditional_type = node.parent().kind() == NodeKind::TsConditionalType;
  let line_per_expression = context.config.conditional_type_line_per_expression;
  let is_flat_line_per_expression = line_per_expression && !context.config.conditional_type_use_nested_indentation;
  let use_new_lines_for_nested_conditional = context.config.conditional_type_use_nested_indentation && {
    is_parent_conditional_type || node.true_type.kind() == NodeKind::TsConditionalType || node.false_type.kind() == NodeKind::TsConditionalType
  };
  let prefer_single_line = context.config.conditional_type_prefer_single_line;
  let has_newline_extends_true = node_helpers::get_use_new_lines_for_nodes(&node.extends_type, &node.true_type, context.program);
  let has_newline_true_false = node_helpers::get_use_new_lines_for_nodes(&node.true_type, &node.false_type, context.program);
  // only forced for nested indentation, which otherwise keeps the true type on the extends type's line when it fits
  let force_newline_extends_true = has_newline_extends_true && use_new_lines_for_nested_conditional;
  let force_newline_true_false = has_newline_true_false && (!prefer_single_line || use_new_lines_for_nested_conditional);

  let mut items = PrintItems::new(context.arena);
  let before_false_ln = LineNumber::new("beforeFalse");
  let question_token = context.token_finder.get_first_operator_after(&node.extends_type, "?").unwrap();
  let colon_token = context.token_finder.get_first_operator_after(&node.true_type, ":").unwrap();
  let (question_position, colon_position) = get_operator_position(node, question_token, colon_token, context);
  // the false type keeps the indentation of a parent conditional type unless using nested indentation
  let is_false_type_indented = use_new_lines_for_nested_conditional || !is_parent_conditional_type;
  let question_comment_items = gen_cond_token_comments(question_token, context, Some(top_most_data.il));
  let colon_comment_items = gen_cond_token_comments(colon_token, context, is_false_type_indented.then_some(top_most_data.il));

  // main area
  items.extend(ir_helpers::new_line_group(gen_node(node.check_type.into(), context)));
  items.push_sc(sc!(" extends")); // do not newline before because it's a parsing error
  items.push_signal(Signal::SpaceOrNewLine);

  if top_most_data.is_top_most {
    items.push_info(top_most_data.ln);
    items.push_info(top_most_data.il);
  }

  items.push_condition(conditions::indent_if_start_of_line(ir_helpers::new_line_group({
    let mut items = gen_node(node.extends_type.into(), context);
    if question_position == OperatorPosition::SameLine {
      items.push_sc(sc!(" ?"));
    }
    items.extend(question_comment_items.trailing_line);
    items
  })));

  if !question_comment_items.previous_lines.is_empty() {
    items.extend(question_comment_items.previous_lines);
  } else if line_per_expression {
    items.push_condition(conditions::new_line_if_multiple_lines_space_or_new_line_otherwise(
      context.arena,
      top_most_data.ln,
      Some(before_false_ln),
    ));
  } else if force_newline_extends_true {
    items.push_signal(Signal::NewLine);
  } else {
    items.push_signal(Signal::SpaceOrNewLine);
  }

  items.push_condition({
    let inner_items = {
      let mut items = PrintItems::new(context.arena);
      items.extend(question_comment_items.leading_line);
      if question_position == OperatorPosition::NextLine {
        items.push_sc(sc!("?"));
        items.push_signal(Signal::SpaceIfNotTrailing);
      }
      items.extend(ir_helpers::new_line_group(gen_node(node.true_type.into(), context)));
      if colon_position == OperatorPosition::SameLine {
        items.push_sc(sc!(" :"));
      }
      items.extend(colon_comment_items.trailing_line);
      items
    }
    .into_rc_path();

    if_true_or(
      "isStartOfLineAndTopLevelOrNestedConditionalIndentElseQueue",
      context.arena.alloc_resolver(move |context| {
        // a line per expression without nested indentation keeps a nested conditional type flat
        Some(context.writer_info.is_start_of_line() && !(is_flat_line_per_expression && is_parent_conditional_type))
      }),
      with_indent(inner_items.into_print_items(context.arena)),
      with_queued_indent(inner_items.into_print_items(context.arena)),
    )
  });

  items.extend(colon_comment_items.previous_lines);

  // false type
  if force_newline_true_false {
    items.push_signal(Signal::NewLine);
  } else {
    items.push_condition(conditions::new_line_if_multiple_lines_space_or_new_line_otherwise(
      context.arena,
      top_most_data.ln,
      Some(before_false_ln),
    ));
  }

  // add any preceeding comments of the colon token
  {
    let comment_items = gen_leading_comments_on_previous_lines(&colon_token.range(), context);
    if !comment_items.is_empty() {
      items.extend(with_indent(comment_items));
    }
  }

  let false_type_generated = {
    let mut items = PrintItems::new(context.arena);
    items.push_info(before_false_ln);
    items.extend(colon_comment_items.leading_line);
    if colon_position == OperatorPosition::NextLine {
      items.push_sc(sc!(":"));
      items.push_signal(Signal::SpaceIfNotTrailing);
    }
    items.extend(ir_helpers::new_line_group(gen_node(node.false_type.into(), context)));
    items
  };

  // Unless `use_nested_indentation` is enabled, we keep the indentation the same. e.g.:
  // type A<T> = T extends string ? 'string'
  //     : T extends number ? 'number'
  //     : T extends boolean ? 'boolean';
  if !is_false_type_indented {
    items.extend(false_type_generated);
  } else {
    items.push_condition(conditions::indent_if_start_of_line(false_type_generated));
  }

  return items;

  struct TopMostData {
    ln: LineNumber,
    il: IndentLevel,
    is_top_most: bool,
  }

  fn get_top_most_data<'a>(node: &TsConditionalType<'a>, context: &mut Context<'a>) -> TopMostData {
    // todo: consolidate with conditional expression
    // The "top most" node in nested conditionals follows the ancestors up through
    // the false expressions.
    let mut top_most_node = node;

    for ancestor in context.parent_stack.iter() {
      if let Node::TsConditionalType(parent) = ancestor {
        if parent.false_type.start() == top_most_node.start() {
          top_most_node = parent;
        } else {
          break;
        }
      } else {
        break;
      }
    }

    let is_top_most = top_most_node.range() == node.range();
    let (ln, il) = get_or_set_top_most_ln(top_most_node.start(), is_top_most, context);

    return TopMostData { is_top_most, ln, il };

    fn get_or_set_top_most_ln<'a>(top_most_expr_start: SourcePos, is_top_most: bool, context: &mut Context<'a>) -> (LineNumber, IndentLevel) {
      if is_top_most {
        let ln = LineNumber::new("conditionalTypeStart");
        let il = IndentLevel::new("conditionalTypeStart");
        context.store_ln_for_node(&top_most_expr_start, ln);
        context.store_il_for_node(&top_most_expr_start, il);
        (ln, il)
      } else {
        (
          context.get_ln_for_node(&top_most_expr_start).unwrap(),
          context.get_il_for_node(&top_most_expr_start).unwrap(),
        )
      }
    }
  }

  fn get_operator_position<'a>(
    node: &TsConditionalType,
    question_token: &TokenAndSpan,
    colon_token: &TokenAndSpan,
    context: &mut Context<'a>,
  ) -> (OperatorPosition, OperatorPosition) {
    fn get_maintain_position<'a>(node: &TsConditionalType, ts_type: TsType, token: &TokenAndSpan, context: &mut Context<'a>) -> OperatorPosition {
      if ts_type.end_line_fast(context.program) == token.start_line_fast(context.program) {
        if node.start_line_fast(context.program) == node.end_line_fast(context.program) {
          // prefer the dprint default when going from one to multiple lines
          OperatorPosition::NextLine
        } else {
          OperatorPosition::SameLine
        }
      } else {
        OperatorPosition::NextLine
      }
    }

    match context.config.conditional_type_operator_position {
      OperatorPosition::NextLine => (OperatorPosition::NextLine, OperatorPosition::NextLine),
      OperatorPosition::SameLine => (OperatorPosition::SameLine, OperatorPosition::SameLine),
      OperatorPosition::Maintain => (
        get_maintain_position(node, node.extends_type, question_token, context),
        get_maintain_position(node, node.true_type, colon_token, context),
      ),
    }
  }
}

fn gen_constructor_type<'a>(node: &TsConstructorType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let start_lsil = LineStartIndentLevel::new("startConstructorType");
  let mut items = PrintItems::new(context.arena);
  items.push_info(start_lsil);
  if node.is_abstract() {
    items.push_sc(sc!("abstract "));
  }
  items.push_sc(sc!("new"));
  if context.config.constructor_type_space_after_new_keyword {
    items.push_space();
  }
  if let Some(type_params) = node.type_params {
    items.extend(gen_node(type_params.into(), context));
  }

  items.extend(gen_parameters_or_arguments(
    GenParametersOrArgumentsOptions {
      node: node.into(),
      range: node.get_parameters_range(context),
      nodes: node.params.iter().map(|node| node.into()).collect_in(context.arena.bump()),
      custom_close_paren: |context| {
        Some(gen_close_paren_with_type(
          GenCloseParenWithTypeOptions {
            start_lsil,
            type_node: Some(node.type_ann.into()),
            type_node_separator: Some({
              let mut items = PrintItems::new(context.arena);
              items.push_sc(sc!(" =>"));
              items.push_signal(Signal::SpaceIfNotTrailing);
              items.push_signal(Signal::PossibleNewLine);
              items
            }),
            param_count: node.params.len(),
          },
          context,
        ))
      },
      is_parameters: true,
    },
    context,
  ));

  items
}

fn gen_function_type<'a>(node: &TsFnType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let start_lsil = LineStartIndentLevel::new("startFunctionType");
  let mut items = PrintItems::new(context.arena);
  let mut indent_after_arrow_condition = if_true(
    "indentIfIsStartOfLineAfterArrow",
    condition_resolvers::is_start_of_line(),
    Signal::StartIndent.into_print_items(context.arena),
  );
  let indent_after_arrow_condition_ref = indent_after_arrow_condition.create_reference();

  items.push_info(start_lsil);
  if let Some(type_params) = node.type_params {
    items.extend(gen_node(type_params.into(), context));
  }
  items.extend(gen_parameters_or_arguments(
    GenParametersOrArgumentsOptions {
      node: node.into(),
      range: node.get_parameters_range(context),
      nodes: node.params.iter().map(|node| node.into()).collect_in(context.arena.bump()),
      custom_close_paren: |context| {
        Some(gen_close_paren_with_type(
          GenCloseParenWithTypeOptions {
            start_lsil,
            type_node: Some(node.type_ann.into()),
            type_node_separator: {
              let mut items = PrintItems::new(context.arena);
              items.push_sc(sc!(" =>"));
              items.push_signal(Signal::SpaceIfNotTrailing);
              items.push_signal(Signal::PossibleNewLine);
              items.push_condition(indent_after_arrow_condition);
              Some(items)
            },
            param_count: node.params.len(),
          },
          context,
        ))
      },
      is_parameters: true,
    },
    context,
  ));

  items.push_condition(if_true(
    "shouldFinishIndent",
    context
      .arena
      .alloc_resolver(move |context| context.resolved_condition(&indent_after_arrow_condition_ref)),
    Signal::FinishIndent.into_print_items(context.arena),
  ));

  items
}

fn gen_getter_signature<'a>(node: &TsGetterSignature<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_method_signature_like(
    MethodSignatureLike {
      node: node.into(),
      method_kind: MethodSignatureLikeKind::Getter,
      computed: node.computed(),
      optional: false,
      key: node.key.into(),
      parameters_range: node.get_parameters_range(context),
      type_params: None,
      params: BumpVec::new_in(context.arena.bump()),
      type_ann: node.type_ann.map(|p| p.into()),
    },
    context,
  )
}

fn gen_setter_signature<'a>(node: &TsSetterSignature<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_method_signature_like(
    MethodSignatureLike {
      node: node.into(),
      method_kind: MethodSignatureLikeKind::Setter,
      computed: node.computed(),
      optional: false,
      key: node.key.into(),
      parameters_range: node.get_parameters_range(context),
      type_params: None,
      params: bumpalo::vec![in context.arena.bump(); node.param.into()],
      type_ann: None,
    },
    context,
  )
}

fn gen_keyword_type<'a>(node: &TsKeywordType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  // will be a keyword like "any", "unknown", "number", etc...
  node.text_fast(context.program).to_string().into_print_items(context.arena)
}

fn gen_import_type<'a>(node: &TsImportType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("import("));
  items.extend(gen_node(node.arg.into(), context));
  if let Some(attributes) = node.attributes {
    items.push_sc(sc!(", "));
    items.extend(gen_node(attributes.into(), context));
  }
  items.push_sc(sc!(")"));

  if let Some(qualifier) = &node.qualifier {
    items.push_sc(sc!("."));
    items.extend(gen_node(qualifier.into(), context));
  }

  if let Some(type_args) = node.type_args {
    items.extend(gen_node(type_args.into(), context));
  }
  items
}

fn gen_ts_import_call_options<'a>(node: &TsImportCallOptions<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let first_member_tokens = node.tokens_fast(context.program);
  let with_token = first_member_tokens.iter().find(|t| t.text_fast(context.program) == "with").unwrap();
  let member_range = SourceRange::new(with_token.start(), node.with.end());
  let force_multi_line = get_use_new_lines_for_nodes_with_preceeding_token("{", &[member_range], context.config.object_expression_prefer_single_line, context);
  gen_surrounded_by_tokens(
    |context| {
      let mut items = PrintItems::new(context.arena);
      let start_ln = LineNumber::new("objectStart");
      let end_ln = LineNumber::new("objectEnd");
      if force_multi_line {
        items.push_signal(Signal::NewLine);
      } else {
        items.push_info(start_ln);
        items.push_condition(conditions::new_line_if_multiple_lines_space_or_new_line_otherwise(
          context.arena,
          start_ln,
          Some(end_ln),
        ));
      }
      items.push_condition(indent_if_start_of_line_or_start_of_line_indented({
        let mut items = PrintItems::new(context.arena);
        items.push_sc(sc!("with: "));
        items.extend(gen_node(node.with.into(), context));
        match context.config.object_expression_trailing_commas {
          TrailingCommas::OnlyMultiLine => {
            if force_multi_line {
              items.push_sc(sc!(","));
            } else {
              items.push_condition(conditions::if_true(
                "trailingComma",
                context
                  .arena
                  .alloc_resolver(move |context| condition_helpers::is_on_different_line(context, start_ln)),
                sc!(",").into_print_items(context.arena),
              ));
            }
          }
          TrailingCommas::Always => {
            items.push_sc(sc!(","));
          }
          TrailingCommas::Never => {}
        }
        items
      }));
      if force_multi_line {
        items.push_signal(Signal::NewLine);
      } else {
        items.push_condition(conditions::if_true(
          "newlineIfMultipleLines",
          context
            .arena
            .alloc_resolver(move |context| condition_helpers::is_on_different_line(context, start_ln)),
          Signal::NewLine.into_print_items(context.arena),
        ));
        items.push_info(end_ln);
      }
      items
    },
    |_| None,
    GenSurroundedByTokensOptions {
      open_token: sc!("{"),
      close_token: sc!("}"),
      range: Some(node.range()),
      first_member: Some(member_range),
      prefer_single_line_when_empty: false,
      allow_open_token_trailing_comments: true,
      single_line_space_around: false,
      comments_only_padding: BlockPaddingBlankLines::default(),
      keep_blank_lines_before_close_token_comments: false,
    },
    context,
  )
}

fn gen_indexed_access_type<'a>(node: &TsIndexedAccessType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.obj_type.into(), context));
  items.extend(gen_computed_prop_like(
    |context| gen_node(node.index_type.into(), context),
    GenComputedPropLikeOptions {
      inner_node_range: node.index_type.range(),
    },
    context,
  ));
  items
}

fn gen_infer_type<'a>(node: &TsInferType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("infer "));
  items.extend(gen_node(node.type_param.into(), context));
  items
}

fn gen_ts_instantiation<'a>(node: &TsInstantiation<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = gen_node(node.expr.into(), context);
  items.extend(gen_node(node.type_args.into(), context));
  items
}

fn gen_intersection_type<'a>(node: &TsIntersectionType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_union_or_intersection_type(
    UnionOrIntersectionType {
      node: node.into(),
      types: node.types,
      is_union: false,
    },
    context,
  )
}

fn gen_lit_type<'a>(node: &TsLitType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  match &node.lit {
    // need to do this in order to support negative numbers
    TsLit::Number(_) | TsLit::BigInt(_) => node.text_fast(context.program).to_string().into_print_items(context.arena),
    _ => gen_node(node.lit.into(), context),
  }
}

fn gen_mapped_type<'a>(node: &TsMappedType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let force_use_new_lines =
    !context.config.mapped_type_prefer_single_line && node_helpers::get_use_new_lines_for_nodes(&node.start(), node.type_param, context.program);

  let range = node.range();
  let mut items = PrintItems::new(context.arena);
  let start_ln = LineNumber::new("startMappedType");
  items.push_info(start_ln);
  items.extend(gen_surrounded_by_tokens(
    |context| {
      let is_different_line_than_start: ConditionResolver<'a> = if force_use_new_lines {
        condition_resolvers::true_resolver()
      } else {
        context
          .arena
          .alloc_resolver(move |context| condition_helpers::is_on_different_line(context, start_ln))
      };
      let inner_items = {
        let mut items = PrintItems::new(context.arena);

        // There could be, or could not be a semi-colon here. Gen the second
        // last token's trailing comments in order to get the comments that
        // should always appear after a semi-colon when it appears and potentially
        // steal the inner node's comments.
        let generated_semi_colon_comments = {
          let node_tokens = node.tokens_fast(context.program);
          gen_trailing_comments(&node_tokens[node_tokens.len() - 2].range(), context)
        };

        if let Some(readonly) = node.readonly() {
          items.push_sc(match readonly {
            TruePlusMinus::True => sc!("readonly "),
            TruePlusMinus::Plus => sc!("+readonly "),
            TruePlusMinus::Minus => sc!("-readonly "),
          });
        }

        let computed_inner_range = SourceRange::new(
          node.type_param.start(),
          node.name_type.map(|t| t.end()).unwrap_or_else(|| node.type_param.end()),
        );
        items.extend(gen_computed_prop_like(
          |context| {
            let mut items = PrintItems::new(context.arena);
            if let Some(name_type) = node.name_type {
              items.extend(gen_as_expr_like(
                AsExprLike {
                  expr: node.type_param.into(),
                  type_ann: name_type.into(),
                },
                context,
              ));
            } else {
              items.extend(gen_node(node.type_param.into(), context));
            }
            items
          },
          GenComputedPropLikeOptions {
            inner_node_range: computed_inner_range,
          },
          context,
        ));

        if let Some(optional) = node.optional() {
          items.push_sc(match optional {
            TruePlusMinus::True => sc!("?"),
            TruePlusMinus::Plus => sc!("+?"),
            TruePlusMinus::Minus => sc!("-?"),
          });
        }

        items.extend(gen_type_ann_with_colon_if_exists_for_type(node.type_ann, context));
        items.extend(get_generated_semi_colon(
          context.arena,
          context.config.semicolons,
          true,
          &is_different_line_than_start,
        ));
        items.extend(generated_semi_colon_comments);

        let inner_items = items.into_rc_path();
        if_true_or(
          "noSpacesWhenMultiLine",
          is_different_line_than_start,
          inner_items.into_print_items(context.arena),
          {
            let mut items = PrintItems::new(context.arena);
            let surrounding_signal = if context.config.mapped_type_space_surrounding_properties {
              Signal::SpaceOrNewLine
            } else {
              Signal::PossibleNewLine
            };
            items.push_signal(surrounding_signal);
            items.push_optional_path(inner_items);
            items.push_signal(surrounding_signal);
            items
          },
        )
        .into_print_items(context.arena)
      };

      if force_use_new_lines {
        surround_with_new_lines(with_indent(inner_items))
      } else {
        ir_helpers::surround_with_newlines_indented_if_multi_line(inner_items, context.config.indent_width)
      }
    },
    |_| None,
    GenSurroundedByTokensOptions {
      open_token: sc!("{"),
      close_token: sc!("}"),
      range: Some(range),
      first_member: Some(node.type_param.range()),
      prefer_single_line_when_empty: false,
      allow_open_token_trailing_comments: true,
      single_line_space_around: false,
      comments_only_padding: BlockPaddingBlankLines::default(),
      keep_blank_lines_before_close_token_comments: false,
    },
    context,
  ));
  items
}

fn gen_optional_type<'a>(node: &TsOptionalType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.type_ann.into(), context));
  items.push_sc(sc!("?"));
  items
}

fn gen_qualified_name<'a>(node: &TsQualifiedName<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.left.into(), context));
  items.push_sc(sc!("."));
  items.extend(gen_node(node.right.into(), context));
  items
}

fn gen_parenthesized_type<'a>(node: &TsParenthesizedType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let end_ln = match context.assignment_paren_end_ln {
    Some((start, end_ln)) if start == node.start() => context.assignment_paren_end_ln.take().map(|_| end_ln),
    _ => None,
  };
  let mut items = gen_parenthesized_type_inner(node, context);
  if let Some(end_ln) = end_ln {
    items.push_info(end_ln);
  }
  items
}

fn gen_parenthesized_type_inner<'a>(node: &TsParenthesizedType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  if should_skip_parenthesized_type(node, context) {
    return gen_node(node.type_ann.into(), context);
  }

  let generated_type = conditions::with_indent_if_start_of_line_indented(gen_node_in_parens(
    |context| gen_node(node.type_ann.into(), context),
    GenNodeInParensOptions {
      inner_range: node.type_ann.range(),
      prefer_hanging: true,
      allow_open_paren_trailing_comments: true,
      single_line_space_around: false,
      inline_multi_line_last_value_start_ln: None,
    },
    context,
  ))
  .into_print_items(context.arena);

  return if use_new_line_group(node) {
    new_line_group(generated_type)
  } else {
    generated_type
  };

  fn use_new_line_group(node: &TsParenthesizedType) -> bool {
    !matches!(node.parent(), Node::TsTypeAliasDecl(_))
  }
}

fn should_skip_parenthesized_type<'a>(node: &TsParenthesizedType<'a>, context: &mut Context<'a>) -> bool {
  if node_helpers::has_surrounding_different_line_comments(node.type_ann.into(), context.program) {
    return false;
  }

  // keep for `() => (infer U extends string) ? A : B` because the constraint would otherwise be part of a conditional type
  if let TsType::TsInferType(infer_type) = node.type_ann {
    if infer_type.type_param.constraint.is_some() {
      return false;
    }
  }

  matches!(
    node.parent().kind(),
    NodeKind::TsTypeAnn | NodeKind::TsTypeAliasDecl | NodeKind::TsParenthesizedType
  )
}

fn gen_rest_type<'a>(node: &TsRestType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("..."));
  items.extend(gen_node(node.type_ann.into(), context));
  items
}

fn gen_ts_this_param<'a>(node: &TsThisParam<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("this"));
  items.extend(gen_type_ann_with_colon_if_exists(node.type_ann, context));
  items
}

fn gen_tpl_lit_type<'a>(node: &TsTplLitType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_template_literal(node.quasis.iter().map(|&x| x.into()), node.types.iter().map(|x| x.into()), context)
}

fn gen_tuple_type<'a>(node: &TsTupleType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let prefer_hanging = match context.config.tuple_type_prefer_hanging {
    PreferHanging::Never => false,
    PreferHanging::OnlySingleItem => node.elem_types.len() == 1,
    PreferHanging::Always => true,
  };
  gen_array_like_nodes(
    GenArrayLikeNodesOptions {
      node: node.into(),
      range: node.range(),
      nodes: node.elem_types.iter().map(|&x| Some(x.into())).collect(),
      prefer_hanging,
      line_per_element: true,
      prefer_single_line: context.config.tuple_type_prefer_single_line,
      trailing_commas: context.config.tuple_type_trailing_commas,
      space_around: context.config.tuple_type_space_around,
    },
    context,
  )
}

fn gen_tuple_element<'a>(node: &TsTupleElement<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  if let Some(label) = &node.label {
    let mut items = PrintItems::new(context.arena);
    items.extend(gen_node(label.into(), context));
    items.extend(gen_type_ann_with_colon_for_type(node.ty, context));
    items
  } else {
    gen_node(node.ty.into(), context)
  }
}

fn gen_type_ann<'a>(node: &TsTypeAnn<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_node(node.type_ann.into(), context)
}

fn gen_type_param<'a>(node: &TsTypeParam<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);

  if node.is_const() {
    items.push_sc(sc!("const "));
  }
  if node.is_in() {
    items.push_sc(sc!("in "));
  }
  if node.is_out() {
    items.push_sc(sc!("out "));
  }

  items.extend(gen_node(node.name.into(), context));

  if let Some(constraint) = &node.constraint {
    items.push_signal(Signal::SpaceOrNewLine);
    items.push_condition(conditions::indent_if_start_of_line({
      let mut items = PrintItems::new(context.arena);
      items.push_sc(if node.parent().kind() == NodeKind::TsMappedType {
        sc!("in")
      } else {
        sc!("extends")
      });
      items.push_signal(Signal::SpaceIfNotTrailing);
      items.extend(gen_node(constraint.into(), context));
      items
    }));
  }

  if let Some(default) = &node.default {
    items.extend(gen_assignment(default.into(), sc!("="), context));
  }

  items
}

fn gen_type_parameters<'a>(node: TypeParamNode<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let params = node.params();
  let force_use_new_lines = get_use_new_lines(&node, &params, context);
  let mut items = PrintItems::new(context.arena);
  let prefer_hanging_config = context.config.type_parameters_prefer_hanging;
  let prefer_hanging = match prefer_hanging_config {
    PreferHanging::Never => false,
    PreferHanging::OnlySingleItem => params.len() == 1,
    PreferHanging::Always => true,
  };

  items.push_sc(sc!("<"));
  items.extend(gen_separated_values(
    GenSeparatedValuesParams {
      nodes: params.into_iter().map(NodeOrSeparator::Node).collect(),
      prefer_hanging,
      force_use_new_lines,
      blank_lines: ListBlankLines::Remove,
      separator: get_trailing_commas(node, context).into(),
      single_line_options: ir_helpers::SingleLineOptions::same_line_maybe_space_separated(context.arena),
      multi_line_options: ir_helpers::MultiLineOptions::surround_newlines_indented(),
      force_possible_newline_at_start: false,
      node_sorter: None,
      disallow_inline_multi_line_new_line_groups: false,
    },
    context,
  ));
  items.push_sc(sc!(">"));

  return items;

  fn get_trailing_commas<'a>(node: TypeParamNode<'a>, context: &Context<'a>) -> TrailingCommas {
    // trailing commas should be allowed in type parameters only—not arguments
    match node.parent().get_type_parameters() {
      Some(type_params) if type_params.start() == node.start() => {
        // Use a trailing comma for an arrow function in a JSX file if the absence of
        // one would lead to a parsing ambiguity. This also prevents the "This syntax is
        // reserved in files with the .mts or .cts extension." diagnostic. Function and
        // class expressions aren't ambiguous because of their keyword.
        let is_arrow_fn = node.parent().kind() == NodeKind::ArrowExpr;
        if is_arrow_fn && (context.is_jsx() || context.disallows_ambiguous_jsx_like()) {
          let children = type_params.children();
          // It is not ambiguous if there are multiple type parameters.
          if children.len() == 1 && children[0].kind() == NodeKind::TsTypeParam {
            let type_param = children[0];
            let children = type_param.children();
            // We have a possible ambiguity iff this type parameter is just an identifier.
            if children.len() == 1 && matches!(children[0].kind(), NodeKind::Ident | NodeKind::IdentName) {
              return TrailingCommas::Always;
            }
          }
        }

        // Unambiguous. Use the preferred style.
        context.config.type_parameters_trailing_commas
      }
      // Type arguments. Trailing commas not allowed.
      _ => TrailingCommas::Never,
    }
  }

  fn get_use_new_lines<'a>(node: &TypeParamNode, params: &[Node], context: &mut Context<'a>) -> bool {
    if context.config.type_parameters_prefer_single_line || params.is_empty() || is_in_tpl_lit_type_substitution(node) {
      false
    } else {
      let first_param = &params[0];
      let angle_bracket_pos = node.start();
      node_helpers::get_use_new_lines_for_nodes(&angle_bracket_pos, first_param, context.program)
    }
  }

  /// A substitution in a template literal type goes on its own line when it doesn't fit, so its
  /// type arguments don't keep the line breaks that older versions put in them instead.
  fn is_in_tpl_lit_type_substitution(node: &TypeParamNode) -> bool {
    let TypeParamNode::Instantiation(node) = node else {
      return false;
    };
    let parent = node.parent();
    matches!(parent.kind(), NodeKind::TsTypeRef | NodeKind::TsTypeQuery) && parent.parent().is_some_and(|p| p.kind() == NodeKind::TsTplLitType)
  }
}

fn gen_type_operator<'a>(node: &TsTypeOperator<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(match node.op() {
    TsTypeOperatorOp::KeyOf => sc!("keyof"),
    TsTypeOperatorOp::Unique => sc!("unique"),
    TsTypeOperatorOp::ReadOnly => sc!("readonly"),
  });
  items.push_signal(Signal::SpaceIfNotTrailing);
  items.extend(gen_node(node.type_ann.into(), context));
  items
}

fn gen_type_predicate<'a>(node: &TsTypePredicate<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  if node.asserts() {
    items.push_sc(sc!("asserts "));
  }
  items.extend(gen_node(node.param_name.into(), context));
  if let Some(type_ann) = node.type_ann {
    items.push_sc(sc!(" is"));
    items.push_signal(Signal::SpaceIfNotTrailing);
    items.extend(gen_node(type_ann.into(), context));
  }
  items
}

fn gen_type_query<'a>(node: &TsTypeQuery<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.push_sc(sc!("typeof"));
  items.push_signal(Signal::SpaceIfNotTrailing);
  items.extend(gen_node(node.expr_name.into(), context));
  if let Some(type_args) = node.type_args {
    items.extend(gen_node(type_args.into(), context));
  }
  items
}

fn gen_type_reference<'a>(node: &TsTypeRef<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  items.extend(gen_node(node.type_name.into(), context));
  if let Some(type_params) = node.type_params {
    items.extend(gen_node(type_params.into(), context));
  }
  items
}

fn gen_union_type<'a>(node: &TsUnionType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_union_or_intersection_type(
    UnionOrIntersectionType {
      node: node.into(),
      types: node.types,
      is_union: true,
    },
    context,
  )
}

struct UnionOrIntersectionType<'a, 'b> {
  pub node: Node<'a>,
  pub types: &'b [TsType<'a>],
  pub is_union: bool,
}

fn gen_union_or_intersection_type<'a, 'b>(node: UnionOrIntersectionType<'a, 'b>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let force_use_new_lines = get_force_use_new_lines(&node, context);
  let separator = if node.is_union { sc!("|") } else { sc!("&") };
  let trailing_separator = if node.is_union { sc!(" |") } else { sc!(" &") };

  let indent_width = context.config.indent_width;
  let arena = context.arena;
  let max_blank_lines = context.config.max_blank_lines;
  let prefer_hanging = context.config.union_and_intersection_type_prefer_hanging;
  let operator_position = context.config.union_and_intersection_type_operator_position;
  let is_parent_union_or_intersection = matches!(node.node.parent().unwrap().kind(), NodeKind::TsUnionType | NodeKind::TsIntersectionType);
  let multi_line_options = if !is_parent_union_or_intersection {
    if use_surround_newlines(node.node, context) {
      ir_helpers::MultiLineOptions::surround_newlines_indented()
    } else {
      ir_helpers::MultiLineOptions::new_line_start()
    }
  } else {
    ir_helpers::MultiLineOptions::same_line_start_hanging_indent()
  };
  let gen_result = ir_helpers::gen_separated_values(
    |is_multi_line_or_hanging_ref| {
      let is_multi_line_or_hanging = is_multi_line_or_hanging_ref.create_resolver(context.arena);
      let types_count = node.types.len();

      // For each pair (between types[i-1] and types[i], i >= 1), decide whether the
      // separator should be at the end of the previous line (SameLine) or at the
      // start of the next line (NextLine). Index 0 is unused.
      let pair_positions: Vec<OperatorPosition> = node
        .types
        .iter()
        .enumerate()
        .map(|(i, type_node)| {
          if i == 0 {
            operator_position
          } else {
            resolve_pair_position(&node, i, type_node, operator_position, separator.text, context)
          }
        })
        .collect();

      // Whether to emit the conditional leading separator on the first value when
      // wrapping. NextLine = always (current behavior, leading-`|` hanging style).
      // SameLine = never. Maintain = follow the source's leading-`|` presence.
      let leading_first_when_multi_line = match operator_position {
        OperatorPosition::NextLine => true,
        OperatorPosition::SameLine => false,
        OperatorPosition::Maintain => {
          if node.node.start_line_fast(context.program) == node.node.end_line_fast(context.program) {
            true
          } else {
            node
              .types
              .first()
              .and_then(|t| context.token_finder.get_previous_token_if_operator(&t.range(), separator.text))
              .is_some()
          }
        }
      };

      let mut generated_nodes = BumpVec::with_capacity_in(types_count, context.arena.bump());
      let mut previous_end_line = None;
      for (i, type_node) in node.types.iter().enumerate() {
        let (allow_inline_multi_line, allow_inline_single_line) = {
          let is_last_value = i + 1 == types_count; // allow the last type to be single line
          (allows_inline_multi_line(type_node.into(), context, types_count > 1), is_last_value)
        };
        // the comments on the same line as a separator at the end of the previous line are
        // generated with it, so only the ones on other lines are generated here for it
        let separator_token = context.token_finder.get_previous_token_if_operator(&type_node.range(), separator.text);
        let lines_span = get_lines_span(type_node, separator_token, previous_end_line, context);
        previous_end_line = Some(lines_span.end_line);
        let start_lc = LineAndColumn::new("start");
        let after_separator_ln = LineNumber::new("afterSeparator");
        let mut items = PrintItems::new(context.arena);
        items.push_line_and_column(start_lc);
        if let Some(separator_token) = separator_token {
          items.extend(gen_leading_comments(&separator_token.range(), context));
        }

        let emit_leading_separator = i > 0 && matches!(pair_positions[i], OperatorPosition::NextLine);
        if emit_leading_separator && let Some(separator_token) = separator_token {
          // the comments on the lines after a separator at the end of the previous line stay
          // on their own lines instead of going after the separator (ex. `A |\n// comment\nB`)
          for comment in get_own_line_comments_after_separator(separator_token, type_node, context) {
            if let Some(generated_comment) = gen_comment(comment, context) {
              items.extend(generated_comment);
              items.push_signal(Signal::NewLine);
            }
          }
        }
        if i == 0 && !is_parent_union_or_intersection && leading_first_when_multi_line {
          items.push_condition(if_true("separatorIfMultiLine", is_multi_line_or_hanging, {
            // todo: .into() implementation for StringContainer
            let mut items = PrintItems::new(context.arena);
            items.push_sc(separator);
            items
          }));
        } else if emit_leading_separator {
          items.push_sc(separator);
        }

        if let Some(separator_token) = separator_token {
          items.extend(gen_trailing_comments(&separator_token.range(), context));
        }
        items.push_info(after_separator_ln);

        // the separator is at the end of the previous line for the same line position
        let has_separator_before = i == 0 || !matches!(pair_positions[i], OperatorPosition::SameLine);
        if has_separator_before {
          items.push_condition(if_true(
            "afterSeparatorSpace",
            context.arena.alloc_resolver(move |condition_context| {
              let is_on_same_line = condition_helpers::is_on_same_line(condition_context, after_separator_ln)?;
              let is_at_same_position = condition_helpers::is_at_same_position(condition_context, start_lc)?;
              Some(is_on_same_line && !is_at_same_position)
            }),
            Signal::SpaceIfNotTrailing.into_print_items(context.arena),
          ));
        }
        items.extend(gen_node(type_node.into(), context));

        let next_is_same_line = i + 1 < types_count && matches!(pair_positions[i + 1], OperatorPosition::SameLine);
        if next_is_same_line {
          let next_separator_token = context.token_finder.get_previous_token_if_operator(&node.types[i + 1].range(), separator.text);
          if let Some(next_separator_token) = next_separator_token {
            let comments = get_leading_comments_on_same_line(&next_separator_token.range(), context);
            let comment_items = gen_comments_same_line(comments, context);
            if !comment_items.is_empty() {
              items.push_space();
              items.extend(comment_items);
            }
          }
          items.push_sc(trailing_separator);
          if let Some(next_separator_token) = next_separator_token {
            items.extend(gen_trailing_comments_same_line(&next_separator_token.range(), context));
          }
        } else if i + 1 < types_count {
          // the comments after a separator at the end of this line stay on this line when
          // the separator moves to the start of the next line (ex. `A | // comment\nB`)
          let next_type = &node.types[i + 1];
          let next_separator_token = context.token_finder.get_previous_token_if_operator(&next_type.range(), separator.text);
          if let Some(next_separator_token) = next_separator_token
            && next_separator_token.start_line_fast(context.program) < next_type.start_line_fast(context.program)
          {
            items.extend(gen_trailing_comments_same_line(&next_separator_token.range(), context));
          }
        }

        generated_nodes.push(ir_helpers::GeneratedValue {
          items,
          lines_span: Some(lines_span),
          allow_inline_multi_line,
          allow_inline_single_line,
          is_known_multi_line: false,
        });
      }

      generated_nodes
    },
    ir_helpers::GenSeparatedValuesOptions {
      prefer_hanging,
      force_use_new_lines,
      max_blank_lines,
      indent_width,
      single_line_options: ir_helpers::SingleLineOptions::separated_same_line(Signal::SpaceOrNewLine.into_print_items(arena)),
      multi_line_options,
      force_possible_newline_at_start: false,
    },
  );

  items.extend(gen_result.items);

  return items;

  /// Gets if a comment between the types is followed by a newline (a line comment or a block
  /// comment on its own lines), in which case the types can't be on a single line.
  fn has_comment_on_different_line<'a>(node: &UnionOrIntersectionType<'a, '_>, context: &mut Context<'a>) -> bool {
    let separator_text = if node.is_union { "|" } else { "&" };
    return node.types.iter().skip(1).any(|type_node| {
      has_own_line_comment_before(&type_node.range(), context)
        || context
          .token_finder
          .get_previous_token_if_operator(&type_node.range(), separator_text)
          .is_some_and(|separator_token| has_own_line_comment_before(&separator_token.range(), context))
    });

    fn has_own_line_comment_before<'a>(range: &SourceRange, context: &Context<'a>) -> bool {
      let program = context.program;
      let previous_end_line = context.token_finder.get_previous_token(range).map(|token| token.end_line_fast(program));
      let start_line = range.start_line_fast(program);
      range.leading_comments_fast(program).any(|comment| {
        comment.kind == CommentKind::Line
          || previous_end_line.is_some_and(|line| comment.start_line_fast(program) > line) && comment.end_line_fast(program) < start_line
      })
    }
  }

  /// Gets the comments between a separator and the type after it that are on the lines
  /// between the two.
  fn get_own_line_comments_after_separator<'a>(separator_token: &TokenAndSpan, type_node: &TsType<'a>, context: &Context<'a>) -> Vec<&'a Comment> {
    let program = context.program;
    let separator_line = separator_token.end_line_fast(program);
    let type_start_line = type_node.start_line_fast(program);
    // the comments on the separator's line are generated with the previous type and
    // the block comments beside the type are generated with it
    let mut comments = type_node
      .leading_comments_fast(program)
      .filter(|comment| {
        comment.start_line_fast(program) > separator_line && (comment.kind == CommentKind::Line || comment.end_line_fast(program) < type_start_line)
      })
      .collect::<Vec<_>>();
    comments.sort_by_key(|comment| comment.start());
    comments
  }

  /// Gets the lines the type is on along with the separator and comments before it, which
  /// the blank lines between the types are kept based on.
  fn get_lines_span<'a>(
    type_node: &TsType<'a>,
    separator_token: Option<&TokenAndSpan>,
    previous_end_line: Option<usize>,
    context: &mut Context<'a>,
  ) -> ir_helpers::LinesSpan {
    let type_start_line = type_node.start_line_with_comments(context);
    let start_line = match separator_token {
      // a separator at the end of the previous type's line isn't on this type's lines
      Some(token) if previous_end_line.is_none_or(|line| token.start_line_fast(context.program) > line) => {
        token.range().start_line_with_comments(context).min(type_start_line)
      }
      _ => type_start_line,
    };
    ir_helpers::LinesSpan {
      start_line,
      end_line: type_node.end_line_with_comments(context),
    }
  }

  fn get_force_use_new_lines<'a>(node: &UnionOrIntersectionType<'a, '_>, context: &mut Context<'a>) -> bool {
    let types = node.types;
    if context.config.union_and_intersection_type_prefer_hanging && !context.config.union_and_intersection_type_prefer_single_line && types.len() >= 2 {
      // a hanging type puts the second type on the next line when it doesn't fit, which isn't
      // multi-line unless the first type is also on the line after what's before it (ex. `=`)
      let is_first_on_next_line = match context.token_finder.get_previous_token(&node.node) {
        Some(previous_token) => types[0].start_line_fast(context.program) > previous_token.end_line_fast(context.program),
        None => false,
      };
      return is_first_on_next_line && get_use_new_lines_for_nodes(types, false, context) || has_comment_on_different_line(node, context);
    }
    if !context.config.union_and_intersection_type_prefer_single_line || types.len() < 2 {
      return get_use_new_lines_for_nodes(types, false, context) || has_comment_on_different_line(node, context);
    }
    // only look at the comments within the type because the ones before
    // or after it might move (ex. a separator or semi-colon gets added)
    let has_leading_separator = node.node.start() < types[0].start();
    (has_leading_separator && has_leading_comment_on_previous_line(&types[0], context))
      || has_any_node_trailing_comment_on_different_line(&types[..types.len() - 1], context)
      || has_comment_on_different_line(node, context)
  }

  fn use_surround_newlines<'a>(node: Node<'a>, context: &mut Context<'a>) -> bool {
    let parent = node.parent().unwrap();
    match parent {
      Node::TsTypeAssertion(_) => true,
      Node::TsParenthesizedType(paren_type) => !should_skip_parenthesized_type(paren_type, context),
      _ => false,
    }
  }

  fn resolve_pair_position<'a, 'b>(
    node: &UnionOrIntersectionType<'a, 'b>,
    i: usize,
    type_node: &TsType<'a>,
    operator_position: OperatorPosition,
    separator_text: &str,
    context: &mut Context<'a>,
  ) -> OperatorPosition {
    match operator_position {
      OperatorPosition::NextLine => OperatorPosition::NextLine,
      OperatorPosition::SameLine => OperatorPosition::SameLine,
      OperatorPosition::Maintain => {
        // When the whole union/intersection is on one source line, prefer dprint's
        // default (NextLine) for the wrapping layout — matches how `Maintain` is
        // handled for conditional expressions/types.
        if node.node.start_line_fast(context.program) == node.node.end_line_fast(context.program) {
          return OperatorPosition::NextLine;
        }
        match context.token_finder.get_previous_token_if_operator(&type_node.range(), separator_text) {
          Some(sep_token) => {
            let prev_end_line = node.types[i - 1].end_line_fast(context.program);
            if prev_end_line == sep_token.start_line_fast(context.program) {
              OperatorPosition::SameLine
            } else {
              OperatorPosition::NextLine
            }
          }
          None => OperatorPosition::NextLine,
        }
      }
    }
  }
}

/* comments */

fn gen_leading_comments<'a>(node: &SourceRange, context: &mut Context<'a>) -> PrintItems<'a> {
  let leading_comments = node.leading_comments_fast(context.program);
  gen_comments_as_leading(node, leading_comments, context)
}

fn gen_comments_as_leading<'a>(node: &SourceRange, comments: CommentsIterator<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  if let Some(last_comment) = comments.peek_last_comment() {
    let last_comment_previously_handled = context.has_handled_comment(last_comment);

    items.extend(gen_comment_collection(comments, None, Some(node), context));

    // todo: this doesn't seem exactly right...
    if !last_comment_previously_handled {
      let node_start_line = node.start_line_fast(context.program);
      let last_comment_end_line = last_comment.end_line_fast(context.program);
      if node_start_line > last_comment_end_line {
        items.push_condition(if_true_or(
          "spaceIfForcingNoNewlines",
          condition_resolvers::is_forcing_no_newlines(),
          Signal::SpaceIfNotTrailing.into_print_items(context.arena),
          {
            let mut items = PrintItems::new(context.arena);
            items.push_signal(Signal::NewLine);
            push_blank_lines(&mut items, cap_blank_line_count(node_start_line - last_comment_end_line - 1, context));
            items
          },
        ));
      } else if last_comment.kind == CommentKind::Block {
        if node_start_line == last_comment_end_line {
          items.push_signal(Signal::SpaceIfNotTrailing);
        } else {
          // use a space if no newlines are currently being forced
          items.push_condition(if_true(
            "conditionalCommentBlockSpace",
            condition_resolvers::is_forcing_no_newlines(),
            Signal::SpaceIfNotTrailing.into_print_items(context.arena),
          ));
        }
      }
    }
  }

  items
}

fn gen_trailing_comments_as_statements<'a>(node: &SourceRange, context: &mut Context<'a>) -> PrintItems<'a> {
  let comments = get_trailing_comments_as_statements(node, context);
  gen_comments_as_statements(comments.into_iter(), Some(node), context)
}

fn gen_leading_comments_on_previous_lines<'a>(node: &SourceRange, context: &mut Context<'a>) -> PrintItems<'a> {
  let unhandled_comments = get_leading_comments_on_previous_lines(node, context);
  gen_comments_as_statements(unhandled_comments.into_iter(), None, context)
}

fn get_leading_comments_on_previous_lines<'a>(node: &SourceRange, context: &mut Context<'a>) -> Vec<&'a Comment> {
  let leading_comments = node.leading_comments_fast(context.program);
  if leading_comments.is_empty() {
    return Vec::new(); // avoid extra calculations
  }
  let node_start_line = node.start_line_fast(context.program);
  let previous_token_line = node.previous_token_fast(context.program).map(|t| t.end_line_fast(context.program));
  leading_comments
    .take_while(|c| {
      let line = c.start_line_fast(context.program);
      line < node_start_line && previous_token_line.map(|line| line < node_start_line).unwrap_or(true)
    })
    .collect::<Vec<_>>()
}

fn get_leading_comments_on_same_line<'a>(node: &SourceRange, context: &mut Context<'a>) -> Vec<&'a Comment> {
  let leading_comments = node.leading_comments_fast(context.program);
  if leading_comments.is_empty() {
    Vec::new()
  } else {
    let node_start_line = node.start_line_fast(context.program);
    leading_comments
      .filter(|c| c.start_line_fast(context.program) == node_start_line)
      .collect::<Vec<_>>()
  }
}

fn get_trailing_comments_on_same_line<'a>(node: &SourceRange, context: &mut Context<'a>) -> Vec<&'a Comment> {
  let trailing_comments = node.trailing_comments_fast(context.program);
  if trailing_comments.is_empty() {
    Vec::new()
  } else {
    let node_start_line = node.start_line_fast(context.program);
    trailing_comments
      .take_while(|c| c.start_line_fast(context.program) == node_start_line)
      .collect::<Vec<_>>()
  }
}

fn get_trailing_comments_as_statements<'a>(node: &SourceRange, context: &mut Context<'a>) -> Vec<&'a Comment> {
  let mut comments = Vec::new();
  let node_end_line = node.end_line_fast(context.program);
  for comment in node.trailing_comments_fast(context.program) {
    if !context.has_handled_comment(comment) && node_end_line < comment.end_line_fast(context.program) {
      comments.push(comment);
    }
  }
  comments
}

fn gen_comments_as_statements<'a>(comments: impl Iterator<Item = &'a Comment>, last_node: Option<&SourceRange>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut last_node = last_node.map(|l| l.range());
  let mut items = PrintItems::new(context.arena);
  let mut was_last_block_comment = false;
  for comment in comments {
    if !context.has_handled_comment(comment) {
      items.extend(gen_comment_based_on_last_node(
        comment,
        &last_node,
        GenCommentBasedOnLastNodeOptions { separate_with_newlines: true },
        context,
      ));
      last_node = Some(comment.range());
      was_last_block_comment = comment.kind == CommentKind::Block;
    }
  }
  if was_last_block_comment {
    items.push_signal(Signal::ExpectNewLine);
  }
  items
}

/// How many of an import's leading comments are *detached* from it, meaning a
/// blank line separates them from it (ex. a file header). Those stay where they
/// are when the imports get reordered, while the rest are attached to the import
/// and travel with it.
pub(crate) fn detached_preamble_len(comments: &[&Comment], node: Node, program: Program) -> usize {
  let mut next_line = node.start_line_fast(program);
  for (i, comment) in comments.iter().enumerate().rev() {
    if next_line > comment.end_line_fast(program) + 1 {
      return i + 1;
    }
    next_line = comment.start_line_fast(program);
  }
  0
}

fn gen_comments_between_lines_indented<'a>(start_between_pos: SourcePos, context: &mut Context<'a>) -> PrintItems<'a> {
  let trailing_comments = get_comments_between_lines(start_between_pos, context);
  let mut items = PrintItems::new(context.arena);

  if !trailing_comments.is_empty() {
    items.extend(with_indent({
      let mut items = PrintItems::new(context.arena);
      if let Some(first_comment) = trailing_comments.first() {
        if first_comment.kind == CommentKind::Block {
          items.push_signal(Signal::SpaceIfNotTrailing);
        }
      }
      items.extend(gen_comment_collection(
        trailing_comments.into_iter(),
        Some(&start_between_pos.range()),
        None,
        context,
      ));
      items
    }));
    items.push_signal(Signal::NewLine);
  }

  return items;

  fn get_comments_between_lines<'a>(previous_token_end: SourcePos, context: &mut Context<'a>) -> Vec<&'a Comment> {
    let mut comments = Vec::new();
    let trailing_comments = previous_token_end.trailing_comments_fast(context.program);
    if !trailing_comments.is_empty() {
      let next_token_pos = context.token_finder.get_next_token_pos_after(&previous_token_end);
      let next_token_start_line = next_token_pos.start_line_fast(context.program);

      for comment in trailing_comments {
        if !context.has_handled_comment(comment) && comment.start_line_fast(context.program) < next_token_start_line {
          comments.push(comment);
        }
      }
    }
    comments
  }
}

fn gen_comment_collection<'a>(
  comments: impl Iterator<Item = &'a Comment>,
  last_node: Option<&SourceRange>,
  next_node: Option<&SourceRange>,
  context: &mut Context<'a>,
) -> PrintItems<'a> {
  let mut last_node = last_node.map(|l| l.range());
  let mut items = PrintItems::new(context.arena);
  let next_node_start_line = next_node.map(|n| n.start_line_fast(context.program));
  for comment in comments {
    if !context.has_handled_comment(comment) {
      items.extend(gen_comment_based_on_last_node(
        comment,
        &last_node,
        GenCommentBasedOnLastNodeOptions {
          separate_with_newlines: if let Some(next_node_start_line) = next_node_start_line {
            comment.start_line_fast(context.program) != next_node_start_line
          } else {
            false
          },
        },
        context,
      ));
      last_node = Some(comment.range());
    }
  }
  items
}

fn gen_leading_comments_same_line<'a>(node: &SourceRange, context: &mut Context<'a>) -> PrintItems<'a> {
  let comments = get_leading_comments_on_same_line(node, context);
  if comments.is_empty() {
    PrintItems::new(context.arena)
  } else {
    let mut items = gen_comments_same_line(comments, context);
    if !items.is_empty() {
      items.push_space();
    }
    items
  }
}

fn gen_trailing_comments_same_line<'a>(node: &SourceRange, context: &mut Context<'a>) -> PrintItems<'a> {
  let comments = get_trailing_comments_on_same_line(node, context);
  if comments.is_empty() {
    PrintItems::new(context.arena)
  } else {
    let mut items = PrintItems::new(context.arena);
    let comment_items = gen_comments_same_line(comments, context);
    if !comment_items.is_empty() {
      items.push_space();
      items.extend(comment_items);
    }
    items
  }
}

fn gen_trailing_comments_if_line_comment_same_line<'a>(node: &SourceRange, context: &mut Context<'a>) -> PrintItems<'a> {
  let comments = get_trailing_comments_on_same_line(node, context);
  if !comments.iter().any(|c| c.kind == CommentKind::Line) {
    PrintItems::new(context.arena)
  } else {
    let mut items = PrintItems::new(context.arena);
    let comment_items = gen_comments_same_line(comments, context);
    if !comment_items.is_empty() {
      items.push_space();
      items.extend(comment_items);
    }
    items
  }
}

fn gen_comments_same_line<'a>(comments: Vec<&'a Comment>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let mut had_comment_last = false;
  for comment in comments {
    if had_comment_last {
      items.push_space();
    }
    if let Some(comment) = gen_comment(comment, context) {
      items.extend(comment);
      had_comment_last = true;
    } else {
      had_comment_last = false;
    }
  }
  items
}

struct GenCommentBasedOnLastNodeOptions {
  separate_with_newlines: bool,
}

fn gen_comment_based_on_last_node<'a>(
  comment: &'a Comment,
  last_node: &Option<SourceRange>,
  opts: GenCommentBasedOnLastNodeOptions,
  context: &mut Context<'a>,
) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let mut pushed_ignore_new_lines = false;

  if let Some(last_node) = last_node {
    let comment_start_line = comment.start_line_fast(context.program);
    let last_node_end_line = last_node.end_line_fast(context.program);

    if opts.separate_with_newlines || comment_start_line > last_node_end_line {
      items.push_signal(Signal::NewLine);
      push_blank_lines(
        &mut items,
        cap_blank_line_count(comment_start_line.saturating_sub(last_node_end_line + 1), context),
      );
    } else if comment.kind == CommentKind::Line {
      items.push_signal(Signal::StartForceNoNewLines);
      items.push_space();
      pushed_ignore_new_lines = true;
    } else if last_node.text_fast(context.program).starts_with("/*") {
      items.push_space();
    }
  }

  if let Some(generated_comment) = gen_comment(comment, context) {
    items.extend(generated_comment);
  }

  if pushed_ignore_new_lines {
    items.push_signal(Signal::FinishForceNoNewLines);
  }

  items
}

fn gen_comment<'a>(comment: &'a Comment, context: &mut Context<'a>) -> Option<PrintItems<'a>> {
  // only generate if handled
  if context.has_handled_comment(comment) {
    return None;
  }

  // mark handled and generate
  context.mark_comment_handled(comment);

  return Some(match comment.kind {
    CommentKind::Block => {
      if has_leading_astrisk_each_line(&comment.text) {
        gen_js_doc_or_multiline_block(comment, context)
      } else {
        // Single-line comment block
        ir_helpers::gen_js_like_comment_block(context.arena, &comment.text)
      }
    }
    CommentKind::Line => ir_helpers::gen_js_like_comment_line(context.arena, &comment.text, context.config.comment_line_force_space_after_slashes),
  });

  fn has_leading_astrisk_each_line(text: &str) -> bool {
    if !text.contains('\n') {
      return false;
    }

    for line in text.trim().split('\n') {
      let first_non_whitespace = line.trim_start().chars().next();
      if !matches!(first_non_whitespace, Some('*')) {
        return false;
      }
    }

    true
  }
}

fn gen_js_doc_or_multiline_block<'a>(comment: &'a Comment, context: &mut Context<'a>) -> PrintItems<'a> {
  debug_assert_eq!(comment.kind, CommentKind::Block);
  let is_js_doc = comment.text.starts_with('*');
  return lines_to_print_items(context.arena, is_js_doc, build_lines(comment, is_js_doc));

  fn build_lines(comment: &Comment, is_js_doc: bool) -> Vec<&str> {
    let mut lines: Vec<&str> = Vec::new();
    let mut markdown_state = JsDocMarkdownState::default();
    let mut comment_lines = utils::split_lines(&comment.text)
      .map(|line| {
        let text = if line.line_index == 0 && !line.text.starts_with('*') {
          line.text
        } else {
          &line.text[get_line_start_index(line.text)..]
        };
        (text, line.is_last)
      })
      .peekable();

    while let Some((text, is_last)) = comment_lines.next() {
      let is_markdown_text = is_js_doc && markdown_state.is_text_line(text);
      let text = if is_last && !text.trim().is_empty() {
        text
      } else if is_markdown_text && comment_lines.peek().is_some_and(|(next_text, _)| can_follow_hard_line_break(next_text)) {
        trim_end_keeping_hard_line_break(text)
      } else {
        text.trim_end()
      };

      if !text.is_empty() || !lines.last().map(|l| l.is_empty()).unwrap_or(false) {
        lines.push(text);
      }
    }

    lines
  }

  fn get_line_start_index(text: &str) -> usize {
    for (byte_index, c) in text.char_indices() {
      if c == '*' {
        return byte_index + 1;
      } else if !c.is_whitespace() {
        return byte_index;
      }
    }

    0
  }

  /// Trims the end of the line, but keeps two spaces when it ends with a
  /// markdown hard line break, which is two or more spaces.
  fn trim_end_keeping_hard_line_break(text: &str) -> &str {
    let trimmed = text.trim_end();
    let trailing_whitespace = &text[trimmed.len()..];
    if !trimmed.is_empty() && trailing_whitespace.len() >= 2 && trailing_whitespace.bytes().all(|b| b == b' ') {
      &text[..trimmed.len() + 2]
    } else {
      trimmed
    }
  }

  /// A hard line break only does something when text follows it, and
  /// a block tag ends the text before it.
  fn can_follow_hard_line_break(next_text: &str) -> bool {
    let next_text = next_text.trim();
    !next_text.is_empty() && !next_text.starts_with('@')
  }

  /// Tracks which JSDoc lines are markdown text rather than code.
  #[derive(Default)]
  struct JsDocMarkdownState {
    fence: Option<MarkdownFence>,
    is_in_example: bool,
  }

  impl JsDocMarkdownState {
    /// Updates the state with the next line and gets if it's markdown text.
    fn is_text_line(&mut self, text: &str) -> bool {
      let text = text.trim_start();
      if let Some(fence) = &self.fence {
        if fence.is_closed_by(text) {
          self.fence = None;
        }
        return false;
      }
      if let Some(fence) = MarkdownFence::from_line(text) {
        self.fence = Some(fence);
        return false;
      }
      if text.starts_with('@') {
        // the code of an example without a fence goes until the next block tag
        self.is_in_example = text
          .strip_prefix("@example")
          .is_some_and(|rest| !rest.starts_with(|c: char| c.is_alphanumeric()));
      }
      !self.is_in_example
    }
  }

  struct MarkdownFence {
    marker: char,
    len: usize,
  }

  impl MarkdownFence {
    fn from_line(text: &str) -> Option<MarkdownFence> {
      let marker = text.chars().next().filter(|c| matches!(c, '`' | '~'))?;
      let len = text.chars().take_while(|c| *c == marker).count();
      (len >= 3).then_some(MarkdownFence { marker, len })
    }

    /// A closing fence uses the same marker, is at least as long as
    /// the opening fence, and has nothing after it.
    fn is_closed_by(&self, text: &str) -> bool {
      MarkdownFence::from_line(text).is_some_and(|fence| fence.marker == self.marker && fence.len >= self.len && text[fence.len..].trim().is_empty())
    }
  }

  fn lines_to_print_items<'a>(arena: &'a Arena, is_js_doc: bool, lines: Vec<&'a str>) -> PrintItems<'a> {
    let mut items = PrintItems::new(arena);

    items.push_sc(sc!("/*"));

    for (i, line) in lines.iter().enumerate() {
      if i > 0 {
        items.push_signal(Signal::NewLine);
      }
      // leading asterisk on the first line for jsdoc only, then the line start space
      let is_space_or_asterisk = matches!(line.chars().next(), Some('*' | ' '));
      let has_line_start_space = !line.is_empty() && !is_space_or_asterisk;
      items.push_sc(match (is_js_doc && i == 0, i > 0, has_line_start_space) {
        (true, _, false) => sc!("*"),
        (true, _, true) => sc!("* "),
        (false, true, false) => sc!(" *"),
        (false, true, true) => sc!(" * "),
        (false, false, false) => sc!(""),
        (false, false, true) => sc!(" "),
      });

      // line text
      if !line.is_empty() {
        items.extend(gen_from_raw_string(arena, line));
      }
    }

    items.push_sc(if lines.len() > 1 && lines.last().map(|l| l.is_empty()).unwrap_or(false) {
      sc!("/")
    } else if lines.len() > 1 && lines.last().map(|l| l.ends_with('*') || l.ends_with(' ')).unwrap_or(false) {
      sc!("*/")
    } else {
      sc!(" */")
    });

    items
  }
}

fn gen_trailing_comments<'a>(node: &SourceRange, context: &mut Context<'a>) -> PrintItems<'a> {
  let trailing_comments = node.trailing_comments_fast(context.program);
  gen_comments_as_trailing(node, trailing_comments, context)
}

fn gen_comments_as_trailing<'a>(node: &SourceRange, trailing_comments: CommentsIterator<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);

  // don't do extra work
  if trailing_comments.is_empty() {
    return items;
  }

  let comments_before_comma = get_trailing_comments_before_comma(node, trailing_comments.clone(), context);
  let trailing_comments_on_same_line = get_trailing_comments_same_line(node, trailing_comments, context);

  if !trailing_comments_on_same_line.is_empty() {
    let first_unhandled_comment = trailing_comments_on_same_line.iter().find(|c| !context.has_handled_comment(c));

    if let Some(first_unhandled_comment) = first_unhandled_comment {
      if first_unhandled_comment.kind == CommentKind::Block {
        items.push_space();
      }
    }

    items.extend(gen_comment_collection(trailing_comments_on_same_line.into_iter(), Some(node), None, context));
  }

  // nothing else generates these because the comma they're before is printed beside the node
  if let Some((comma_token, comments)) = comments_before_comma {
    items.extend(gen_comments_after_comma(node, comments, comma_token, context));
  }

  items
}

fn get_trailing_comments_same_line<'a>(node: &SourceRange, trailing_comments: CommentsIterator<'a>, context: &mut Context<'a>) -> Vec<&'a Comment> {
  // use the roslyn definition of trailing comments
  let node_end_line = node.end_line_fast(context.program);
  let trailing_comments_on_same_line = trailing_comments
    .into_iter()
    .filter(|c| c.start_line_fast(context.program) <= node_end_line) // less than or equal instead of just equal in order to include "forgotten" comments
    .collect::<Vec<_>>();

  // don't do extra work
  if trailing_comments_on_same_line.is_empty() {
    return trailing_comments_on_same_line;
  }

  // block comments after a comma on the same line as the next token are not considered a trailing comment of this node
  // ex. `a, /* 1 */ b`, the comment belongs to `b` and not `a`
  let comma_end = if node.text_fast(context.program) == "," {
    Some(node.end())
  } else {
    context.token_finder.get_next_token_if_comma(&node.range()).map(|t| t.end())
  };
  if let Some(comma_end) = comma_end {
    let next_token_pos = context.token_finder.get_next_token_pos_after(&comma_end);
    let next_token_pos_line_start = next_token_pos.start_line_fast(context.program);
    if next_token_pos_line_start == node_end_line {
      return trailing_comments_on_same_line.into_iter().filter(|c| c.start() < comma_end).collect::<Vec<_>>();
    }
    // a jsdoc after the comma that spans multiple lines documents the value that follows it,
    // so it and the comments after it belong to that value instead
    let is_before_close_token = comma_end
      .next_token_fast(context.program)
      .is_some_and(|token| matches!(token.token, Token::RParen | Token::RBrace | Token::RBracket));
    if !is_before_close_token {
      let first_js_doc_index = trailing_comments_on_same_line
        .iter()
        .position(|c| c.start() >= comma_end && is_multi_line_js_doc(c, context.program));
      if let Some(index) = first_js_doc_index {
        return trailing_comments_on_same_line.into_iter().take(index).collect();
      }
    }
  }
  trailing_comments_on_same_line
}

/// Gets if the comment is a jsdoc that spans multiple lines.
fn is_multi_line_js_doc(comment: &Comment, program: Program) -> bool {
  comment.kind == CommentKind::Block && comment.text.starts_with('*') && comment.end_line_fast(program) > comment.start_line_fast(program)
}

/// Gets the trailing comments on the lines after the node that are before the comma
/// following it (ex. `// c` in `a\n// c\n, b`) along with the comma.
fn get_trailing_comments_before_comma<'a>(
  node: &SourceRange,
  trailing_comments: CommentsIterator<'a>,
  context: &mut Context<'a>,
) -> Option<(&'a TokenAndSpan, Vec<&'a Comment>)> {
  let program = context.program;
  let node_end_line = node.end_line_fast(program);
  let mut comments = trailing_comments.filter(|c| c.start_line_fast(program) > node_end_line).peekable();
  // only look for the comma when there are comments
  comments.peek()?;
  // a comma after a comma is for an array hole, which is generated with its comments
  if node.text_fast(program) == "," {
    return None;
  }
  let comma_token = context.token_finder.get_next_token_if_comma(&node.range())?;
  let comments = comments.filter(|c| c.start() < comma_token.start()).collect::<Vec<_>>();
  (!comments.is_empty()).then_some((comma_token, comments))
}

/// Gets the comments between a token and the token before it.
fn get_comments_before_token<'a>(token: &TokenAndSpan, context: &Context<'a>) -> Vec<&'a Comment> {
  let program = context.program;
  match token.previous_token_fast(program) {
    Some(previous_token) => previous_token
      .end()
      .trailing_comments_fast(program)
      .chain(token.start().leading_comments_fast(program))
      .collect(),
    None => Vec::new(),
  }
}

/// Gets if there should be a space after a keyword that's before an open paren, which there
/// always is when comments are before the paren so they're not beside the keyword (ex. `for /* c */ (`).
fn use_space_after_keyword<'a>(is_configured: bool, open_paren_token: Option<&TokenAndSpan>, context: &Context<'a>) -> bool {
  is_configured || open_paren_token.is_some_and(|token| !get_comments_before_token(token, context).is_empty())
}

/// Generates comments that were before or beside a comma for when the comma is printed
/// before them, where the ones on a line after what's before them go on their own line.
/// Gets if a comment between the node and the comma after it is on its own line,
/// which is generated after the comma (ex. `// c` in `a\n// c\n, b`).
fn has_comment_on_later_line_before_comma(node: Node, program: Program) -> bool {
  // the comma is within some nodes (ex. type literal members)
  let (comma_token, mut previous_end_line) = match node.tokens_fast(program) {
    [.., previous_token, last_token] if last_token.token == Token::Comma => (last_token, previous_token.end_line_fast(program)),
    _ => match node.next_token_fast(program) {
      Some(token) if token.token == Token::Comma => (token, node.end_line_fast(program)),
      _ => return false,
    },
  };
  let next_token_start_line = comma_token.next_token_fast(program).map(|token| token.start_line_fast(program));
  for comment in comma_token.start().leading_comments_fast(program) {
    let is_on_later_line = comment.start_line_fast(program) > previous_end_line;
    let is_beside_next_token = Some(comment.end_line_fast(program)) == next_token_start_line;
    if is_on_later_line && !(comment.kind == CommentKind::Block && is_beside_next_token) {
      return true;
    }
    previous_end_line = comment.end_line_fast(program);
  }
  false
}

fn gen_comments_after_comma<'a>(previous: &SourceRange, comments: Vec<&'a Comment>, comma_token: &TokenAndSpan, context: &mut Context<'a>) -> PrintItems<'a> {
  let program = context.program;
  let next_token_start_line = comma_token.next_token_fast(program).map(|token| token.start_line_fast(program));
  let mut items = PrintItems::new(context.arena);
  let mut previous = previous.range();
  let mut has_comment_on_later_line = false;
  for comment in comments {
    if context.has_handled_comment(comment) {
      continue;
    }
    let is_on_later_line = comment.start_line_fast(program) > previous.end_line_fast(program);
    // a block comment beside what follows the comma stays beside it like a leading comment (ex. `a\n/* c */, b`)
    let is_beside_next_token = Some(comment.end_line_fast(program)) == next_token_start_line;
    if comment.kind == CommentKind::Block && (!is_on_later_line || is_beside_next_token) {
      if let Some(generated_comment) = gen_comment(comment, context) {
        items.push_space();
        items.extend(generated_comment);
      }
    } else if is_on_later_line {
      items.push_signal(Signal::NewLine);
      if context.force_blank_line_in_list && !has_comment_on_later_line {
        // the forced blank line to the next value goes before the comments, since they're
        // with the next value when formatted again
        items.push_signal(Signal::NewLine);
      } else if context.allow_blank_lines_in_list {
        // only where the list keeps blank lines, as formatting again would otherwise remove it
        let blank_line_count = comment.start_line_fast(program).saturating_sub(previous.end_line_fast(program) + 1);
        push_blank_lines(&mut items, cap_blank_line_count(blank_line_count, context));
      }
      has_comment_on_later_line = true;
      items.extend(gen_comment(comment, context).unwrap_or_else(|| PrintItems::new(context.arena)));
    } else {
      let opts = GenCommentBasedOnLastNodeOptions { separate_with_newlines: false };
      items.extend(gen_comment_based_on_last_node(comment, &Some(previous), opts, context));
    }
    previous = comment.range();
  }
  items
}

fn get_jsx_empty_expr_comments<'a>(node: &JSXEmptyExpr, context: &Context<'a>) -> CommentsIterator<'a> {
  node.end().leading_comments_fast(context.program)
}

/// Gets if the empty expression only has block comments that follow each other on
/// the same line (ex. `/* a */ /*` then `b */` on the next line).
fn has_only_same_line_block_comments(node: &JSXEmptyExpr, context: &Context) -> bool {
  let mut previous_end_line = None;
  for comment in get_jsx_empty_expr_comments(node, context) {
    if comment.kind != CommentKind::Block || previous_end_line.is_some_and(|line| line != comment.start_line_fast(context.program)) {
      return false;
    }
    previous_end_line = Some(comment.end_line_fast(context.program));
  }
  true
}

/* helpers */

struct GenArrayLikeNodesOptions<'a> {
  node: Node<'a>,
  /// The range from the open bracket to the close bracket.
  range: SourceRange,
  nodes: Vec<Option<Node<'a>>>,
  prefer_hanging: bool,
  /// Whether each element goes on its own line when multi-line instead of
  /// maintaining the line breaks between the elements.
  line_per_element: bool,
  prefer_single_line: bool,
  space_around: bool,
  trailing_commas: TrailingCommas,
}

fn gen_array_like_nodes<'a>(opts: GenArrayLikeNodesOptions<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let prefer_single_line = opts.prefer_single_line || context.take_prefer_single_line_value(&opts.node);
  let nodes = get_array_like_values(opts.node, opts.nodes, context);

  let trailing_commas = if matches!(nodes.last(), Some(NodeOrSeparator::Separator(_))) {
    // maintain the trailing comma in order to maintain the length (ex. [,,,].length === 3)
    TrailingCommas::Always
  } else if allow_trailing_commas(&nodes) {
    opts.trailing_commas
  } else {
    TrailingCommas::Never
  };
  let prefer_hanging = opts.prefer_hanging;
  // a hanging array that prefers being on a single line fills the lines instead
  let maintain_line_breaks = !opts.line_per_element && !(prefer_hanging && prefer_single_line);
  let space_around = opts.space_around;
  let range = opts.range;
  let force_use_new_lines = get_array_like_force_use_new_lines(range, &nodes, prefer_single_line, context);
  // when preferring a single line, a value that's moved to its own line for being too long keeps its line breaks
  // the next time it's formatted (ex. the arguments in `[\n  call(\n    a,\n    b,\n  ),\n]`), so a multi-line value
  // written on its own line stays there instead of going beside the brackets (ex. `[call(\n  a,\n  b,\n)]`)
  let disallow_inline_multi_line_new_line_groups =
    prefer_single_line && !force_use_new_lines && get_array_like_force_use_new_lines(range, &nodes, false, context);
  let mut items = PrintItems::new(context.arena);
  let first_member = nodes.first().map(|x| x.range());

  items.extend(gen_surrounded_by_tokens(
    |context| {
      gen_separated_values(
        GenSeparatedValuesParams {
          nodes,
          prefer_hanging,
          force_use_new_lines,
          blank_lines: ListBlankLines::Maintain,
          separator: trailing_commas.into(),
          single_line_options: SingleLineOptions {
            space_at_start: space_around,
            space_at_end: space_around,
            separator: Signal::SpaceOrNewLine.into_print_items(context.arena),
          },
          multi_line_options: ir_helpers::MultiLineOptions {
            maintain_line_breaks,
            newline_after_value_made_multi_line: maintain_line_breaks,
            ..ir_helpers::MultiLineOptions::surround_newlines_indented()
          },
          force_possible_newline_at_start: false,
          node_sorter: None,
          disallow_inline_multi_line_new_line_groups,
        },
        context,
      )
    },
    |_| None,
    GenSurroundedByTokensOptions {
      open_token: sc!("["),
      close_token: sc!("]"),
      range: Some(range),
      first_member,
      prefer_single_line_when_empty: true,
      allow_open_token_trailing_comments: true,
      single_line_space_around: false,
      comments_only_padding: BlockPaddingBlankLines::default(),
      keep_blank_lines_before_close_token_comments: true,
    },
    context,
  ));

  return items;

  fn allow_trailing_commas(nodes: &[NodeOrSeparator]) -> bool {
    if let Some(NodeOrSeparator::Node(last)) = nodes.last() {
      // this would be a syntax error
      if last.kind() == NodeKind::RestPat {
        return false;
      }
    }
    true
  }
}

/// Gets the values of an array-like node with a separator in place of each hole (ex. `[a, , b]`).
fn get_array_like_values<'a>(node: Node<'a>, nodes: Vec<Option<Node<'a>>>, context: &Context<'a>) -> Vec<NodeOrSeparator<'a>> {
  if nodes.iter().any(|n| n.is_none()) {
    let commas = get_comma_tokens_from_children_with_tokens(node, context.program);
    nodes
      .into_iter()
      .enumerate()
      .map(|(i, node)| match node {
        Some(node) => NodeOrSeparator::Node(node),
        None => NodeOrSeparator::Separator(commas[i]),
      })
      .collect::<Vec<_>>()
  } else {
    // faster
    nodes.into_iter().map(|n| NodeOrSeparator::Node(n.unwrap())).collect::<Vec<_>>()
  }
}

/// Gets if an array-like node is multi-line because of how it's written (ex. a newline after the open bracket).
fn get_array_like_force_use_new_lines<'a>(range: SourceRange, nodes: &[NodeOrSeparator], prefer_single_line: bool, context: &mut Context<'a>) -> bool {
  if nodes.is_empty() {
    false
  } else if prefer_single_line {
    // if any comments exist on separate lines, then everything becomes multi-line
    has_any_node_comment_on_different_line(nodes, context)
  } else {
    // the range starts with the open bracket
    let open_bracket_range = SourceRange::new(range.start, range.start + 1);

    // todo: tests for this (ex. [\n,] -> [\n    ,\n])
    node_helpers::get_use_new_lines_for_nodes(&open_bracket_range, &nodes[0], context.program)
  }
}

struct GenMemberedBodyOptions<'a, FGetForcedBlankLineCount>
where
  FGetForcedBlankLineCount: Fn(Node, Node, &mut Context<'a>) -> Option<usize>,
{
  node: Node<'a>,
  members: Vec<Node<'a>>,
  start_header_lsil: Option<LineStartIndentLevel>,
  brace_position: BracePosition,
  block_padding: BlockPadding,
  /// Gets the number of blank lines to force between two members, or `None` to maintain them.
  get_forced_blank_line_count: FGetForcedBlankLineCount,
  separator: Separator,
  /// Whether to keep the blank lines before the comments after the last member's separator.
  keep_blank_lines_before_close_token_comments: bool,
}

fn gen_membered_body<'a, FGetForcedBlankLineCount>(opts: GenMemberedBodyOptions<'a, FGetForcedBlankLineCount>, context: &mut Context<'a>) -> PrintItems<'a>
where
  FGetForcedBlankLineCount: Fn(Node, Node, &mut Context<'a>) -> Option<usize>,
{
  let mut items = PrintItems::new(context.arena);
  let child_tokens = get_tokens_from_children_with_tokens(opts.node, context.program);
  let close_brace_token = child_tokens.iter().rev().find(|t| t.token == Token::RBrace);
  // use the last open brace before the members because the header can have the braces
  // of a type literal (ex. `class A extends B<{}> {`)
  let body_end = opts.members.first().map(|m| m.start()).or(close_brace_token.map(|t| t.start()));
  let open_brace_token = child_tokens
    .iter()
    .rev()
    .find(|t| t.token == Token::LBrace && body_end.is_none_or(|end| t.start() < end));
  // swc sometimes recovers from a missing brace without reporting an error (ex. an
  // `export namespace` missing its close brace in a program parsed by deno_ast)
  let (Some(open_brace_token), Some(close_brace_token)) = (open_brace_token, close_brace_token) else {
    context.diagnostics.push(context::GenerateDiagnostic {
      message: format!(
        "Expected to find the open and close brace tokens of the body at line {}",
        opts.node.start_line_fast(context.program) + 1
      ),
    });
    return items;
  };

  items.extend(gen_brace_separator(
    GenBraceSeparatorOptions {
      brace_position: opts.brace_position,
      open_brace_token: Some(open_brace_token),
      start_header_lsil: opts.start_header_lsil,
    },
    context,
  ));

  let get_forced_blank_line_count = opts.get_forced_blank_line_count;
  let separator = opts.separator;

  items.extend(gen_block(
    |members, context| {
      gen_members(
        GenMembersOptions {
          inner_range: SourceRange::new(open_brace_token.end(), close_brace_token.start()),
          items: members.into_iter().map(|node| (node, None)).collect(),
          should_use_space: None,
          should_use_new_line: None,
          get_forced_blank_line_count,
          separator,
          is_jsx_children: false,
        },
        context,
      )
    },
    GenBlockOptions {
      range: Some(SourceRange::new(open_brace_token.start(), close_brace_token.end())),
      children: opts.members,
      block_padding: opts.block_padding,
      keep_blank_lines_before_close_token_comments: opts.keep_blank_lines_before_close_token_comments,
    },
    context,
  ));

  items
}

fn get_member_spacing_forced_blank_line_count(member_spacing: MemberSpacing) -> Option<usize> {
  match member_spacing {
    MemberSpacing::BlankLine => Some(1),
    MemberSpacing::NewLine => Some(0),
    MemberSpacing::Maintain => None,
  }
}

/// Gets the range of a statement including the decorators before `export` (ex. `@dec export class A {}`),
/// which come before the statement's start.
pub(crate) fn get_stmt_range_with_decorators(node: Node) -> SourceRange {
  let decorators = match node {
    Node::ExportDecl(decl) => match decl.decl {
      Decl::Class(class_decl) => Some(class_decl.class.decorators),
      _ => None,
    },
    Node::ExportDefaultDecl(decl) => match decl.decl {
      DefaultDecl::Class(class_expr) => Some(class_expr.class.decorators),
      _ => None,
    },
    _ => None,
  };
  let start = match decorators.and_then(|decorators| decorators.first()) {
    Some(decorator) if decorator.start() < node.start() => decorator.start(),
    _ => node.start(),
  };
  SourceRange::new(start, node.end())
}

/// Gets the number of blank lines to keep between two nodes, which is the
/// number in the source capped at the `maxBlankLines` configuration.
fn get_maintained_blank_line_count<'a>(first: &impl SourceRanged, second: &impl SourceRanged, context: &Context<'a>) -> usize {
  cap_blank_line_count(node_helpers::get_separating_blank_line_count(first, second, context.program), context)
}

fn cap_blank_line_count<'a>(count: usize, context: &Context<'a>) -> usize {
  count.min(context.config.max_blank_lines as usize)
}

fn push_blank_lines<'a>(items: &mut PrintItems<'a>, count: usize) {
  for _ in 0..count {
    items.push_signal(Signal::NewLine);
  }
}

/// The number of blank lines to keep after the open brace and before the close brace of a block.
#[derive(Default, Clone, Copy)]
struct BlockPaddingBlankLines {
  start: usize,
  end: usize,
}

impl BlockPaddingBlankLines {
  fn is_empty(&self) -> bool {
    self.start == 0 && self.end == 0
  }
}

/// Generates blank lines that only apply when something was printed between the
/// line and columns (ex. a block that only has empty statements prints nothing).
fn gen_blank_lines_if_has_content<'a>(arena: &'a Arena, count: usize, start_lc: LineAndColumn, end_lc: LineAndColumn) -> PrintItems<'a> {
  if count == 0 {
    return PrintItems::new(arena);
  }
  let mut blank_lines = PrintItems::new(arena);
  push_blank_lines(&mut blank_lines, count);
  if_true(
    "blankLinesIfHasContent",
    arena.alloc_resolver(move |context| condition_helpers::are_line_and_columns_not_equal(context, start_lc, end_lc)),
    blank_lines,
  )
  .into_print_items(arena)
}

fn get_block_padding_blank_lines<'a>(
  open_brace: SourceRange,
  close_brace: SourceRange,
  block_padding: BlockPadding,
  context: &Context<'a>,
) -> BlockPaddingBlankLines {
  if block_padding == BlockPadding::Remove {
    return BlockPaddingBlankLines::default();
  }

  let program = context.program;
  let open_brace_line = open_brace.end_line_fast(program);
  // a line comment on the open brace's line stays on that line, but other comments move to the next line
  let first_comment_start_line = open_brace
    .end
    .trailing_comments_fast(program)
    .find(|c| c.kind == CommentKind::Block || c.start_line_fast(program) > open_brace_line)
    .map(|c| c.start_line_fast(program));
  let content_start_line = match first_comment_start_line {
    Some(line) => line,
    None => {
      let next_token_pos = context.token_finder.get_next_token_pos_after(&open_brace);
      if next_token_pos >= close_brace.start {
        return BlockPaddingBlankLines::default(); // nothing between the braces
      }
      next_token_pos.start_line_fast(program)
    }
  };
  let previous_token_end_line = context.token_finder.get_previous_token_end_before(&close_brace).end_line_fast(program);
  let content_end_line = match close_brace.start.leading_comments_fast(program).peek_last_comment() {
    Some(comment) => comment.end_line_fast(program).max(previous_token_end_line),
    None => previous_token_end_line,
  };
  let close_brace_start_line = close_brace.start_line_fast(program);

  match block_padding {
    BlockPadding::Remove => BlockPaddingBlankLines::default(),
    BlockPadding::Maintain => BlockPaddingBlankLines {
      start: cap_blank_line_count(content_start_line.saturating_sub(open_brace_line + 1), context),
      end: cap_blank_line_count(close_brace_start_line.saturating_sub(content_end_line + 1), context),
    },
    BlockPadding::Always => BlockPaddingBlankLines { start: 1, end: 1 },
  }
}

#[derive(Clone, Copy)]
struct GenConditionalBodyPaddingConditions {
  open_brace_condition_ref: ConditionReference,
  newline_condition_ref: ConditionReference,
  start_statements_lc: LineAndColumn,
  end_statements_lc: LineAndColumn,
}

/// Generates the blank lines of a conditional body's padding, which only apply
/// when the body has braces, starts on a new line, and has statements or comments.
fn gen_conditional_body_padding<'a>(arena: &'a Arena, count: usize, conditions: GenConditionalBodyPaddingConditions) -> PrintItems<'a> {
  if count == 0 {
    return PrintItems::new(arena);
  }
  let mut blank_lines = PrintItems::new(arena);
  push_blank_lines(&mut blank_lines, count);
  if_true(
    "conditionalBodyPadding",
    arena.alloc_resolver(move |context| {
      if !context.resolved_condition(&conditions.open_brace_condition_ref)? || !context.resolved_condition(&conditions.newline_condition_ref)? {
        return Some(false);
      }
      condition_helpers::are_line_and_columns_not_equal(context, conditions.start_statements_lc, conditions.end_statements_lc)
    }),
    blank_lines,
  )
  .into_print_items(arena)
}

fn gen_statements<'a>(inner_range: SourceRange, stmts: Vec<Node<'a>>, context: &mut Context<'a>) -> PrintItems<'a> {
  let blank_lines_after_imports = context.config.module_blank_lines_after_imports.map(|count| count as usize);
  let is_import_stmts = if blank_lines_after_imports.is_some() {
    stmts
      .iter()
      .filter(|stmt| !stmt.is::<EmptyStmt>())
      .map(|stmt| is_import_stmt(*stmt))
      .collect::<Vec<_>>()
  } else {
    Vec::new()
  };
  let stmt_groups = get_stmt_groups(stmts, context);
  let mut items = PrintItems::new(context.arena);
  let mut last_node: Option<SourceRange> = None;
  let stmt_group_len = stmt_groups.len();
  let mut is_after_import = false;
  // the index of the statement within the statements that aren't empty
  let mut stmt_index = 0;
  let mut previous_stmt_group_kind = None;

  for (stmt_group_index, stmt_group) in stmt_groups.into_iter().enumerate() {
    let mut has_stmt_group_comments = false;
    if stmt_group.kind == StmtGroupKind::Imports || stmt_group.kind == StmtGroupKind::Exports {
      // keep the leading comments of the stmt group on the same line
      let first_node = *stmt_group.nodes.first().unwrap();
      let mut comments = get_leading_comments_on_previous_lines(&first_node.start().range(), context);
      if stmt_group.subgroup_boundaries.is_some() {
        // Imports get reordered, so only the detached portion of the preamble
        // (e.g. a file header separated by a blank line) stays pinned here.
        // The attached portion is left for `gen_node` to emit inside the
        // import's own items so that it travels with it.
        comments.truncate(detached_preamble_len(&comments, first_node, context.program));
      }
      let last_comment = comments.iter().filter(|c| !context.has_handled_comment(c)).last().map(|c| c.range());
      let forced_blank_line_count = blank_lines_after_imports.filter(|_| is_after_import && stmt_group.kind == StmtGroupKind::Exports);
      match forced_blank_line_count {
        Some(count) if last_comment.is_some() && last_node.is_some() => {
          items.push_signal(Signal::NewLine);
          push_blank_lines(&mut items, count);
          items.extend(gen_comments_as_statements(comments.into_iter(), None, context));
        }
        _ => {
          items.extend(gen_comments_as_statements(
            comments.into_iter(),
            last_node.as_ref().map(|x| x as &SourceRange),
            context,
          ));
        }
      }
      if last_comment.is_some() {
        is_after_import = false;
        has_stmt_group_comments = true;
      }
      last_node = last_comment.or(last_node);
    }
    // the blank line between groups of imports or exports separates them when sorting, so keep it
    let keep_blank_line_before_group = !has_stmt_group_comments
      && matches!(stmt_group.kind, StmtGroupKind::Imports | StmtGroupKind::Exports)
      && previous_stmt_group_kind == Some(stmt_group.kind);
    previous_stmt_group_kind = Some(stmt_group.kind);

    let nodes_len = stmt_group.nodes.len();
    let mut generated_nodes = BumpVec::with_capacity_in(nodes_len, context.arena.bump());
    let mut generated_line_separators = utils::VecMap::with_capacity(nodes_len);
    let has_subgroup_boundaries = stmt_group.subgroup_boundaries.is_some();
    let sorted_indexes = match stmt_group.sorted_indexes {
      Some(indexes) => Some(indexes),
      None => get_node_sorter(stmt_group.kind, context).map(|sorter| sorter.get_sorted_indexes(stmt_group.nodes.iter().map(|n| Some(*n)), context.program)),
    };
    let subgroup_boundaries = stmt_group.subgroup_boundaries.unwrap_or_default();
    // the separator computed at index i ends up before the node at output position i
    // once `sort_by_sorted_indexes` runs, so the modes that keep the blank lines in
    // the source look them up between the nodes that are adjacent in the output
    let source_blank_line_counts_by_output_index: Vec<usize> = if has_subgroup_boundaries
      && matches!(
        context.config.module_import_groups_newlines_between,
        NewlinesBetween::AlwaysAndInsideGroups | NewlinesBetween::Ignore
      ) {
      let indexes = sorted_indexes.as_ref().unwrap();
      let mut source_index_by_output_index = vec![0; nodes_len];
      for source_index in 0..nodes_len {
        source_index_by_output_index[*indexes.get(source_index).unwrap_or(&source_index)] = source_index;
      }
      (0..nodes_len)
        .map(|output_index| {
          let previous_source_index = output_index.checked_sub(1).map(|index| source_index_by_output_index[index]);
          let source_index = source_index_by_output_index[output_index];
          // only keep a blank line when the nodes around it are still next to each other
          match previous_source_index {
            Some(previous_source_index) if previous_source_index + 1 == source_index => get_maintained_blank_line_count(
              &stmt_group.nodes[previous_source_index],
              &get_stmt_range_with_decorators(stmt_group.nodes[source_index]),
              context,
            ),
            _ => 0,
          }
        })
        .collect()
    } else {
      Vec::new()
    };
    for (i, node) in stmt_group.nodes.into_iter().enumerate() {
      let is_empty_stmt = node.is::<EmptyStmt>();
      if !is_empty_stmt {
        let is_import = is_import_stmt(node);
        let mut separator_items = PrintItems::new(context.arena);
        if let Some(last_node) = &last_node {
          separator_items.push_signal(Signal::NewLine);
          let mut blank_line_count = if has_subgroup_boundaries {
            get_import_group_blank_line_count(i, last_node, node, &subgroup_boundaries, &source_blank_line_counts_by_output_index, context)
          } else {
            match blank_lines_after_imports {
              Some(count) if is_after_import && !is_import => count,
              _ => get_maintained_blank_line_count(last_node, &get_stmt_range_with_decorators(node), context),
            }
          };
          if i == 0 && keep_blank_line_before_group {
            blank_line_count = blank_line_count.max(1);
          }
          push_blank_lines(&mut separator_items, blank_line_count);
          generated_line_separators.insert(i, separator_items);
        }
        // the forced blank lines after the imports go before the comments that are before the
        // semicolon on a later line, since those comments are with the next statement when formatted again
        let is_next_stmt_import = is_import_stmts.get(stmt_index + 1).copied();
        let blank_lines_before_comments = blank_lines_after_imports.filter(|_| is_import && is_next_stmt_import == Some(false));
        stmt_index += 1;

        let mut items = PrintItems::new(context.arena);
        let end_ln = LineNumber::new("endStatement");
        context.end_statement_or_member_lns.push(end_ln);
        let generated =
          gen_node_with_comments_before_semicolon_on_later_line(node, |node, context| gen_node(node, context), blank_lines_before_comments, context);
        // the blank lines were already added before the comments
        is_after_import = is_import && !(generated.comment_range.is_some() && blank_lines_before_comments.is_some());
        items.extend(generated.node_items);
        items.push_info(end_ln);
        items.extend(generated.comment_items);
        generated_nodes.push(items);
        context.end_statement_or_member_lns.pop();

        last_node = Some(generated.last_range);
      } else {
        let generated = gen_empty_stmt_or_member_comments(node, last_node.as_ref(), context);
        generated_nodes.push(generated.items);
        if generated.has_leading_comments {
          last_node = Some(node.range());
        }

        // ensure if this is last that it generates the trailing comment statements
        if stmt_group_index == stmt_group_len - 1 && i == nodes_len - 1 {
          last_node = Some(node.range());
        }
      }
    }
    // Get the generated statements/members sorted
    let generated_nodes = match sorted_indexes {
      Some(sorted_indexes) => sort_by_sorted_indexes(generated_nodes, sorted_indexes),
      None => generated_nodes,
    };

    // Now combine everything
    for (i, generated_node) in generated_nodes.into_iter().enumerate() {
      if let Some(generated_separator) = generated_line_separators.remove(i) {
        items.extend(generated_separator);
      }
      items.extend(generated_node);
    }
  }

  if let Some(last_node) = &last_node {
    items.extend(gen_trailing_comments_as_statements(last_node, context));
  }

  if stmt_group_len == 0 {
    items.extend(gen_comments_as_statements(
      inner_range.end.leading_comments_fast(context.program),
      None,
      context,
    ));
  }

  return items;

  fn get_node_sorter(group_kind: StmtGroupKind, context: &Context) -> Option<NodeSorter> {
    match group_kind {
      StmtGroupKind::Imports => get_node_sorter_from_order(context.config.module_sort_import_declarations, NamedTypeImportsExportsOrder::Inline),
      StmtGroupKind::Exports => get_node_sorter_from_order(context.config.module_sort_export_declarations, NamedTypeImportsExportsOrder::Inline),
      StmtGroupKind::Other => None,
    }
  }
}

struct GeneratedNodeWithCommentsAfter<'a> {
  node_items: PrintItems<'a>,
  comment_items: PrintItems<'a>,
  /// The range of the last comment after the node, if any.
  comment_range: Option<SourceRange>,
  /// The range of what was generated last, which is used for the blank line checks.
  last_range: SourceRange,
}

impl<'a> GeneratedNodeWithCommentsAfter<'a> {
  fn new(node_items: PrintItems<'a>, node: Node) -> Self {
    Self {
      comment_items: PrintItems::new(node_items.arena()),
      node_items,
      comment_range: None,
      last_range: node.range(),
    }
  }
}

/// Generates a statement or member that may end with a semicolon written at the start of the
/// next line (ex. `;(a)()`). The comments before that semicolon are on the lines after the rest
/// of the node, so they're generated after it instead of within it.
fn gen_node_with_comments_before_semicolon_on_later_line<'a>(
  node: Node<'a>,
  gen_inner: impl FnOnce(Node<'a>, &mut Context<'a>) -> PrintItems<'a>,
  // the number of blank lines to force before the comments instead of maintaining them
  blank_lines_before_comments: Option<usize>,
  context: &mut Context<'a>,
) -> GeneratedNodeWithCommentsAfter<'a> {
  let program = context.program;
  let Some((previous_token, semicolon)) = get_semicolon_on_later_line(node, program) else {
    let node_items = gen_inner(node, context);
    return GeneratedNodeWithCommentsAfter::new(node_items, node);
  };
  let previous_token_end_line = previous_token.end_line_fast(program);
  let comments = semicolon
    .start()
    .leading_comments_fast(program)
    .filter(|c| c.start_line_fast(program) > previous_token_end_line && !context.has_handled_comment(c))
    .collect::<Vec<_>>();
  for comment in &comments {
    context.mark_comment_handled(comment);
  }
  let node_items = gen_inner(node, context);
  for comment in &comments {
    context.unmark_comment_handled(comment);
  }
  let node_range = SourceRange::new(node.start(), previous_token.end());
  let comment_range = comments.last().map(|c| c.range());
  let comment_items = match blank_lines_before_comments {
    Some(count) if !comments.is_empty() => {
      let mut items = PrintItems::new(context.arena);
      items.push_signal(Signal::NewLine);
      push_blank_lines(&mut items, count);
      items.extend(gen_comments_as_statements(comments.into_iter(), None, context));
      items
    }
    _ => gen_comments_as_statements(comments.into_iter(), Some(&node_range), context),
  };
  // the semicolon is the start of the next statement's line (ex. `;(a)()`), unless nothing
  // comes after it on its line, which is then the last line of this node
  let is_semicolon_on_own_line = semicolon
    .next_token_fast(program)
    .is_none_or(|token| token.start_line_fast(program) > semicolon.end_line_fast(program));
  GeneratedNodeWithCommentsAfter {
    node_items,
    comment_items,
    comment_range,
    last_range: if is_semicolon_on_own_line {
      SourceRange::new(node.start(), semicolon.end())
    } else {
      comment_range.unwrap_or(node_range)
    },
  }
}

/// Gets the semicolon that ends the node when it's on a later line than the rest of
/// the node, along with the token before it.
pub(crate) fn get_semicolon_on_later_line<'a>(node: Node<'a>, program: Program<'a>) -> Option<(&'a TokenAndSpan, &'a TokenAndSpan)> {
  let [.., previous_token, semicolon] = node.tokens_fast(program) else {
    return None;
  };
  (semicolon.token == Token::Semi && previous_token.end_line_fast(program) < semicolon.start_line_fast(program)).then_some((previous_token, semicolon))
}

struct GeneratedEmptyStmtOrMemberComments<'a> {
  items: PrintItems<'a>,
  /// Whether it has leading comments, which means what comes next is separated from the empty
  /// statement rather than from what's before it.
  has_leading_comments: bool,
}

/// Generates the comments of an empty statement or class member, which itself isn't generated. The
/// leading comments go on their own lines after what's before it (ex. the comment in
/// `a();\n// c\n;b();`) rather than being joined to it.
fn gen_empty_stmt_or_member_comments<'a>(
  node: Node,
  previous_range: Option<&SourceRange>,
  context: &mut Context<'a>,
) -> GeneratedEmptyStmtOrMemberComments<'a> {
  let mut items = PrintItems::new(context.arena);
  let leading_comments = node.leading_comments_fast(context.program);
  let has_leading_comments = leading_comments.clone().any(|comment| !context.has_handled_comment(comment));
  items.extend(gen_comments_as_statements(leading_comments.clone(), previous_range, context));
  let trailing_comments = get_trailing_comments_same_line(&node.range(), node.trailing_comments_fast(context.program), context);
  if !trailing_comments.is_empty() {
    if !leading_comments.is_empty() {
      items.push_signal(Signal::NewLine);
    }
    items.extend(gen_comment_collection(trailing_comments.into_iter(), None, None, context));
  }

  GeneratedEmptyStmtOrMemberComments { items, has_leading_comments }
}

/// Gets the number of blank lines before the import at the index of a run of
/// imports that's reordered by `module.importGroups`.
fn get_import_group_blank_line_count<'a>(
  index: usize,
  last_node: &SourceRange,
  node: Node<'a>,
  subgroup_boundaries: &[usize],
  source_blank_line_counts_by_output_index: &[usize],
  context: &Context<'a>,
) -> usize {
  let newlines_between = context.config.module_import_groups_newlines_between;
  if index == 0 {
    // this separates the run from whatever is before it (ex. a statement), which
    // the modes don't govern except for forcing a blank line in the "always" modes
    let count = get_maintained_blank_line_count(last_node, &node, context);
    return match newlines_between {
      NewlinesBetween::Always | NewlinesBetween::AlwaysAndInsideGroups => count.max(1),
      NewlinesBetween::Never | NewlinesBetween::Ignore => count,
    };
  }
  let is_at_boundary = subgroup_boundaries.binary_search(&index).is_ok();
  let source_count = source_blank_line_counts_by_output_index.get(index).copied().unwrap_or(0);
  match newlines_between {
    NewlinesBetween::Always => usize::from(is_at_boundary),
    NewlinesBetween::AlwaysAndInsideGroups if is_at_boundary => source_count.max(1),
    NewlinesBetween::AlwaysAndInsideGroups | NewlinesBetween::Ignore => source_count,
    NewlinesBetween::Never => 0,
  }
}

#[derive(PartialEq, Debug, Clone, Copy)]
pub(crate) enum StmtGroupKind {
  Imports,
  Exports,
  Other,
}

struct StmtGroup<'a> {
  kind: StmtGroupKind,
  nodes: BumpVec<'a, Node<'a>>,
  /// Output positions marking the start of each subgroup, which is where a
  /// blank line gets forced. Only Some for `StmtGroupKind::Imports` when
  /// `module.importGroups` is non-empty.
  subgroup_boundaries: Option<Vec<usize>>,
  /// Source index -> output index for the import-group reordering. Takes the
  /// place of the sorter that `gen_statements` would otherwise resolve.
  sorted_indexes: Option<utils::VecMap<usize>>,
}

fn is_import_stmt(node: Node) -> bool {
  matches!(node, Node::ImportDecl(_) | Node::TsImportEqualsDecl(_))
}

/// Gets the kind of group a statement is sorted in, which is `Other` for a statement formatting
/// doesn't sort.
pub(crate) fn get_stmt_group_kind(stmt: Node, program: Program, config: &Configuration) -> StmtGroupKind {
  let stmt_group_kind = match stmt {
    Node::ImportDecl(decl) if !decl.specifiers.is_empty() => StmtGroupKind::Imports,
    Node::ExportAll(_) => StmtGroupKind::Exports,
    Node::NamedExport(NamedExport { src: Some(_), .. }) => StmtGroupKind::Exports,
    _ => StmtGroupKind::Other,
  };
  // an ignored declaration is a barrier: it stays where it is and ends the
  // run around it, the same way a side-effect import does
  let is_ignored = || {
    stmt
      .leading_comments_fast(program)
      .any(|comment| ir_helpers::text_has_dprint_ignore(&comment.text, &config.ignore_node_comment_text))
  };
  if stmt_group_kind != StmtGroupKind::Other && is_ignored() {
    StmtGroupKind::Other
  } else {
    stmt_group_kind
  }
}

fn get_stmt_groups<'a>(stmts: Vec<Node<'a>>, context: &mut Context<'a>) -> BumpVec<'a, StmtGroup<'a>> {
  let mut groups = BumpVec::new_in(context.arena.bump());
  let mut current_group: Option<StmtGroup> = None;
  let mut previous_last_end_line: Option<usize> = None;

  for stmt in stmts {
    let last_end_line = previous_last_end_line.take();
    let stmt_group_kind = get_stmt_group_kind(stmt, context.program, context.config);
    previous_last_end_line = match stmt_group_kind {
      StmtGroupKind::Imports | StmtGroupKind::Exports => Some(stmt.end_line_fast(context.program)),
      StmtGroupKind::Other => None,
    };

    if let Some(group) = current_group.as_mut() {
      let is_same_group = group.kind == stmt_group_kind
        && match last_end_line {
          _ if stmt_group_kind == StmtGroupKind::Other => true,
          None => true,
          Some(last_end_line) if stmt_group_kind == StmtGroupKind::Imports && context.resolved_import_groups.is_some() => {
            // when grouping, blank lines between imports are style rather than
            // structure, so the run only ends at a comment on its own line that's
            // detached from the import by a blank line (ex. a section header),
            // which stays where it is, while attached comments travel with the import
            let comments = stmt
              .leading_comments_fast(context.program)
              .filter(|comment| comment.start_line_fast(context.program) > last_end_line)
              .collect::<Vec<_>>();
            comments.is_empty() || detached_preamble_len(&comments, stmt, context.program) == 0
          }
          Some(last_end_line) => last_end_line + 1 >= stmt.start_line_fast(context.program),
        };
      if is_same_group {
        group.nodes.push(stmt);
      } else {
        groups.push(current_group.take().unwrap());
        current_group = Some(StmtGroup {
          kind: stmt_group_kind,
          nodes: bumpalo::vec![in context.arena.bump(); stmt],
          subgroup_boundaries: None,
          sorted_indexes: None,
        })
      }
    } else {
      current_group = Some(StmtGroup {
        kind: stmt_group_kind,
        nodes: bumpalo::vec![in context.arena.bump(); stmt],
        subgroup_boundaries: None,
        sorted_indexes: None,
      });
    }
  }

  if let Some(current_group) = current_group {
    groups.push(current_group);
  }

  if let Some(resolved) = context.resolved_import_groups {
    for g in groups.iter_mut() {
      if g.kind != StmtGroupKind::Imports {
        continue;
      }
      let classified: Vec<(usize, usize)> = g
        .nodes
        .iter()
        .enumerate()
        .map(|(i, node)| {
          // an Imports group only ever holds import declarations
          let Node::ImportDecl(d) = node else { unreachable!() };
          let idx = classify_import(
            d.src.value().as_str().unwrap_or(""),
            d.type_only(),
            context.config.module_type_imports,
            resolved,
          );
          (idx, i)
        })
        .collect();
      let sorter = get_node_sorter_from_order(context.config.module_sort_import_declarations, NamedTypeImportsExportsOrder::Inline);
      let sort_keys = sorter.map(|sorter| {
        (
          sorter,
          g.nodes.iter().map(|node| sorter.get_node_sort_key(*node, context.program)).collect::<Vec<_>>(),
        )
      });
      let (ordered, boundaries) = partition_indices(&classified, resolved.groups.len(), |a_orig: usize, b_orig: usize| -> std::cmp::Ordering {
        if let Some((sorter, sort_keys)) = &sort_keys {
          sorter.cmp_node_sort_keys(&sort_keys[a_orig], &sort_keys[b_orig])
        } else {
          a_orig.cmp(&b_orig)
        }
      });

      // Hand the reordering to the same mechanism the plain sorter uses: it
      // permutes the *generated* items, so each import keeps the comments it
      // owns and nodes are still generated in source order.
      let mut sorted_indexes = utils::VecMap::with_capacity(ordered.len());
      for (new_index, old_index) in ordered.into_iter().enumerate() {
        sorted_indexes.insert(old_index, new_index);
      }
      g.subgroup_boundaries = Some(boundaries);
      g.sorted_indexes = Some(sorted_indexes);
    }
  }
  groups
}

struct GenMembersOptions<'a, FGetForcedBlankLineCount>
where
  FGetForcedBlankLineCount: Fn(Node<'a>, Node<'a>, &mut Context<'a>) -> Option<usize>,
{
  inner_range: SourceRange,
  items: Vec<(Node<'a>, Option<PrintItems<'a>>)>,
  should_use_space: Option<Box<dyn Fn(Node<'a>, Node<'a>, &mut Context<'a>) -> bool>>, // todo: Remove putting functions on heap by using type parameters?
  should_use_new_line: Option<Box<dyn Fn(Node<'a>, Node<'a>, &mut Context<'a>) -> bool>>,
  /// Gets the number of blank lines to force between two members, or `None` to maintain them.
  get_forced_blank_line_count: FGetForcedBlankLineCount,
  separator: Separator,
  is_jsx_children: bool,
}

fn gen_members<'a, FGetForcedBlankLineCount>(opts: GenMembersOptions<'a, FGetForcedBlankLineCount>, context: &mut Context<'a>) -> PrintItems<'a>
where
  FGetForcedBlankLineCount: Fn(Node<'a>, Node<'a>, &mut Context<'a>) -> Option<usize>,
{
  let mut last_node: Option<Node> = None;
  // where the comments that were before a semicolon on a later line end, which are generated after
  // the member (it's the semicolon when it's on its own line)
  let mut last_comment_range: Option<SourceRange> = None;
  // whether the forced blank lines to the next member were added before those comments
  let mut forced_blank_lines_before_comments = false;
  let mut items = PrintItems::new(context.arena);
  let children_len = opts.items.len();

  let mut member_items = opts.items.into_iter().enumerate().peekable();

  while let Some((i, (node, optional_print_items))) = member_items.next() {
    // class declarations may have empty statements
    let is_empty_stmt = node.is::<EmptyStmt>();
    if !is_empty_stmt {
      if let Some(last_node) = last_node {
        if is_jsx_text_generated_as_is(node, context) {
          // ignore
        } else if should_use_new_line(&opts.should_use_new_line, last_node, node, context) {
          items.push_signal(Signal::NewLine);

          let blank_line_count = if forced_blank_lines_before_comments {
            0 // already added before the comments after the last member
          } else {
            match (opts.get_forced_blank_line_count)(last_node, node, context) {
              Some(count) => count,
              None => match &last_comment_range {
                Some(last_comment_range) => get_maintained_blank_line_count(last_comment_range, &node, context),
                None => get_maintained_blank_line_count(&last_node, &node, context),
              },
            }
          };
          push_blank_lines(&mut items, blank_line_count);
        } else if let Some(should_use_space) = &opts.should_use_space {
          if should_use_space(last_node, node, context) {
            if opts.is_jsx_children {
              items.extend(jsx_space_separator(last_node, node, context))
            } else {
              items.push_signal(Signal::SpaceOrNewLine);
            }
          }
        }
      }

      let next_node = member_items.peek().map(|(_, (n, _))| *n);
      // the forced blank lines go before the comments that are before the semicolon on a
      // later line, since those comments are with the next member when formatted again
      let blank_lines_before_comments = match next_node {
        Some(next_node) if !next_node.is::<EmptyStmt>() => (opts.get_forced_blank_line_count)(node, next_node, context),
        _ => None,
      };
      let end_ln = LineNumber::new("endMember");
      context.end_statement_or_member_lns.push(end_ln);
      // the same goes for the comments that are before the comma on a later line
      let previous_list_blank_lines = blank_lines_before_comments.map(|count| {
        (
          std::mem::replace(&mut context.allow_blank_lines_in_list, false),
          std::mem::replace(&mut context.force_blank_line_in_list, count > 0),
        )
      });
      let generated = match optional_print_items {
        Some(print_items) => GeneratedNodeWithCommentsAfter::new(print_items, node),
        None => gen_node_with_comments_before_semicolon_on_later_line(
          node,
          |node, context| {
            if opts.separator.is_none() || is_ignore_jsx_expr_container(node, context) && next_node.map(|n| n.kind() == NodeKind::JSXText).unwrap_or(false) {
              gen_node(node, context)
            } else {
              let generated_separator = get_generated_separator(context.arena, &opts.separator, i == children_len - 1, &condition_resolvers::true_resolver());
              gen_node_with_separator(node, generated_separator, context)
            }
          },
          blank_lines_before_comments,
          context,
        ),
      };
      if let Some((allow_blank_lines, force_blank_line)) = previous_list_blank_lines {
        context.allow_blank_lines_in_list = allow_blank_lines;
        context.force_blank_line_in_list = force_blank_line;
      }
      items.extend(generated.node_items);
      items.push_info(end_ln);
      items.extend(generated.comment_items);
      context.end_statement_or_member_lns.pop();

      forced_blank_lines_before_comments =
        blank_lines_before_comments.is_some() && (generated.comment_range.is_some() || has_comment_on_later_line_before_comma(node, context.program));
      last_comment_range = generated.comment_range.map(|_| generated.last_range);
      last_node = Some(node);
    } else {
      let previous_range = last_comment_range.or_else(|| last_node.map(|node| node.range()));
      let generated = gen_empty_stmt_or_member_comments(node, previous_range.as_ref(), context);
      items.extend(generated.items);
      if generated.has_leading_comments {
        last_comment_range = Some(node.range());
      }

      // ensure if this is last that it generates the trailing comment statements
      if i == children_len - 1 {
        last_node = Some(node);
      }
    }
  }

  if let Some(last_node) = &last_node {
    items.extend(gen_trailing_comments_as_statements(&last_node.range(), context));
  }

  if children_len == 0 {
    items.extend(gen_comments_as_statements(
      opts.inner_range.end.leading_comments_fast(context.program),
      None,
      context,
    ));
  }

  return items;

  fn should_use_new_line<'a>(
    should_use_new_line: &Option<Box<dyn Fn(Node<'a>, Node<'a>, &mut Context<'a>) -> bool>>,
    last_node: Node<'a>,
    next_node: Node<'a>,
    context: &mut Context<'a>,
  ) -> bool {
    if let Some(should_use) = &should_use_new_line {
      (should_use)(last_node, next_node, context)
    } else {
      true
    }
  }
}

struct GenParametersOrArgumentsOptions<'a, F>
where
  F: FnOnce(&mut Context<'a>) -> Option<PrintItems<'a>>,
{
  node: Node<'a>,
  range: Option<SourceRange>,
  nodes: BumpVec<'a, Node<'a>>,
  custom_close_paren: F,
  is_parameters: bool,
}

fn gen_parameters_or_arguments<'a, F>(opts: GenParametersOrArgumentsOptions<'a, F>, context: &mut Context<'a>) -> PrintItems<'a>
where
  F: FnOnce(&mut Context<'a>) -> Option<PrintItems<'a>>,
{
  let nodes = opts.nodes;
  let is_parameters = opts.is_parameters;
  let prefer_hanging_config = if is_parameters {
    context.config.parameters_prefer_hanging
  } else {
    context.config.arguments_prefer_hanging
  };
  let prefer_hanging = match prefer_hanging_config {
    PreferHanging::Never => false,
    PreferHanging::OnlySingleItem => only_single_item_and_no_comments(&nodes, context.program),
    PreferHanging::Always => true,
  };
  let prefer_single_item_hanging = prefer_hanging_config == PreferHanging::OnlySingleItem && prefer_hanging;
  let prefer_single_line = prefer_single_item_hanging
    || (is_parameters && context.config.parameters_prefer_single_line || !is_parameters && context.config.arguments_prefer_single_line);
  let line_per_value = if is_parameters {
    context.config.parameters_line_per_parameter
  } else {
    context.config.arguments_line_per_argument
  };
  // hanging values that prefer being on a single line fill the lines instead
  let maintain_line_breaks = !line_per_value && !(prefer_hanging && prefer_single_line);
  let force_use_new_lines = get_use_new_lines_for_nodes_with_preceeding_token("(", &nodes, prefer_single_line, context);
  let range = opts.range;
  let custom_close_paren = opts.custom_close_paren;
  let first_member_range = nodes.iter().map(|n| n.range()).next();
  let nodes_length = nodes.len();
  let space_around = if nodes_length > 0 && is_parameters {
    context.config.parameters_space_around
  } else if nodes_length > 0 {
    context.config.arguments_space_around
  } else {
    false
  };
  let trailing_commas = get_trailing_commas(opts.node, &nodes, is_parameters, context);

  return gen_surrounded_by_tokens(
    |context| {
      let mut items = PrintItems::new(context.arena);

      if !force_use_new_lines && nodes.len() == 1 && is_arrow_function_with_expr_body(nodes[0]) {
        let start_ln = LineNumber::new("startArrow");
        let start_lsil = LineStartIndentLevel::new("startArrow");
        let node = nodes.into_iter().next().unwrap();
        let comma_token = context.token_finder.get_next_token_if_comma(&node);
        // like the other arguments, the comma is used whether or not the arrow function's body goes
        // on the next line, and it goes before the comments after it
        let generated_node = if trailing_commas == TrailingCommas::Always {
          gen_node_with_separator(node, sc!(",").into_print_items(context.arena), context)
        } else {
          gen_node(node, context)
        };

        items.push_info(start_ln);
        items.push_info(start_lsil);
        items.push_signal(Signal::PossibleNewLine);
        if space_around {
          items.push_signal(Signal::SpaceIfNotTrailing);
        }
        items.push_condition(conditions::indent_if_start_of_line(generated_node));
        // the comma may disappear, so generate any trailing comments on the same line
        if let Some(comma_token) = comma_token {
          items.extend(gen_trailing_comments_same_line(&comma_token.range(), context));
        }
        items.push_condition(if_true_or(
          "isDifferentLineAndStartLineIndentation",
          context.arena.alloc_resolver(move |context| {
            let start_ln = context.resolved_line_number(start_ln)?;
            let start_lsil = context.resolved_line_start_indent_level(start_lsil)?;
            let is_different_line = start_ln != context.writer_info.line_number;
            let is_different_start_line_indentation = start_lsil != context.writer_info.line_start_indent_level;
            Some(is_different_line && is_different_start_line_indentation)
          }),
          Signal::NewLine.into_print_items(context.arena),
          if space_around {
            Signal::SpaceIfNotTrailing.into_print_items(context.arena)
          } else {
            PrintItems::new(context.arena)
          },
        ));
      } else {
        let last_comma_token = nodes.last().and_then(|n| context.token_finder.get_next_token_if_comma(n));
        items.extend(gen_separated_values(
          GenSeparatedValuesParams {
            nodes: nodes.into_iter().map(NodeOrSeparator::Node).collect(),
            prefer_hanging,
            force_use_new_lines,
            blank_lines: ListBlankLines::Remove,
            separator: trailing_commas.into(),
            single_line_options: SingleLineOptions {
              space_at_start: space_around,
              space_at_end: space_around,
              separator: Signal::SpaceOrNewLine.into_print_items(context.arena),
            },
            multi_line_options: if prefer_single_item_hanging {
              MultiLineOptions::maintain_line_breaks()
            } else {
              MultiLineOptions {
                maintain_line_breaks,
                newline_after_value_made_multi_line: maintain_line_breaks,
                ..MultiLineOptions::surround_newlines_indented()
              }
            },
            force_possible_newline_at_start: is_parameters,
            node_sorter: None,
            disallow_inline_multi_line_new_line_groups: false,
          },
          context,
        ));
        // the comma may disappear, so generate any trailing comments on the same line
        if let Some(last_comma_token) = last_comma_token {
          items.extend(gen_trailing_comments_same_line(&last_comma_token.range(), context));
        }
      }

      items
    },
    custom_close_paren,
    GenSurroundedByTokensOptions {
      open_token: sc!("("),
      close_token: sc!(")"),
      range,
      first_member: first_member_range,
      prefer_single_line_when_empty: true,
      allow_open_token_trailing_comments: true,
      single_line_space_around: false,
      comments_only_padding: BlockPaddingBlankLines::default(),
      // the blank lines between the values are removed
      keep_blank_lines_before_close_token_comments: false,
    },
    context,
  );

  fn get_trailing_commas<'a>(node: Node, nodes: &[Node], is_parameters: bool, context: &mut Context<'a>) -> TrailingCommas {
    if let Some(last) = nodes.last() {
      // this would be a syntax error
      if is_param_rest_pat(*last) {
        return TrailingCommas::Never;
      }
    }

    return if is_dynamic_import(node) {
      TrailingCommas::Never // not allowed
    } else if is_parameters {
      context.config.parameters_trailing_commas
    } else {
      context.config.arguments_trailing_commas
    };

    fn is_dynamic_import(node: Node) -> bool {
      if let Node::CallExpr(call_expr) = &node {
        if let Callee::Import(_) = &call_expr.callee {
          return true;
        }
      }

      false
    }

    fn is_param_rest_pat(param: Node) -> bool {
      if let Node::Param(param) = param {
        param.pat.kind() == NodeKind::RestPat
      } else {
        // arrow functions will not be a Param
        param.kind() == NodeKind::RestPat
      }
    }
  }

  fn only_single_item_and_no_comments<'a>(nodes: &[Node<'a>], program: Program<'a>) -> bool {
    if nodes.len() != 1 {
      return false;
    }
    // check for leading or trailing comments on the only child node
    let child = nodes[0];
    if !child.leading_comments_fast(program).is_empty() || !child.trailing_comments_fast(program).is_empty() {
      return false;
    }
    // search after the trailing comma if it exists
    match child.next_token_fast(program) {
      Some(TokenAndSpan { token: Token::Comma, span, .. }) => span.trailing_comments_fast(program).is_empty(),
      _ => true,
    }
  }
}

struct GenCloseParenWithTypeOptions<'a> {
  start_lsil: LineStartIndentLevel,
  type_node: Option<Node<'a>>,
  type_node_separator: Option<PrintItems<'a>>,
  param_count: usize,
}

fn gen_close_paren_with_type<'a>(opts: GenCloseParenWithTypeOptions<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  // todo: clean this up a bit
  let type_node_start_ln = LineNumber::new("typeNodeStart");
  let has_type_node = opts.type_node.is_some();
  let type_node_end_ln = LineNumber::new("typeNodeEnd");
  let start_lsil = opts.start_lsil;
  let generated_type_node = gen_type_node(
    opts.type_node,
    opts.type_node_separator,
    type_node_start_ln,
    type_node_end_ln,
    opts.param_count,
    context,
  );
  let mut items = PrintItems::new(context.arena);

  items.push_condition(if_true(
    "newLineIfHeaderHangingAndTypeNodeMultipleLines",
    context.arena.alloc_resolver(move |context| {
      if !has_type_node || context.writer_info.is_start_of_line() {
        return Some(false);
      }

      if let Some(is_hanging) = condition_helpers::is_hanging(context, start_lsil, None) {
        if let Some(is_multiple_lines) = condition_helpers::is_multiple_lines(context, type_node_start_ln, type_node_end_ln) {
          return Some(is_hanging && is_multiple_lines);
        }
      }
      None
    }),
    Signal::NewLine.into_print_items(context.arena),
  ));
  items.push_sc(sc!(")"));
  items.extend(generated_type_node);
  return items;

  fn gen_type_node<'a>(
    type_node: Option<Node<'a>>,
    type_node_separator: Option<PrintItems<'a>>,
    type_node_start_ln: LineNumber,
    type_node_end_ln: LineNumber,
    param_count: usize,
    context: &mut Context<'a>,
  ) -> PrintItems<'a> {
    let mut items = PrintItems::new(context.arena);
    return if let Some(type_node) = type_node {
      let use_new_line_group = get_use_new_line_group(param_count, type_node, context);
      items.push_info(type_node_start_ln);
      if let Some(type_node_separator) = type_node_separator {
        items.extend(type_node_separator);
      } else {
        if context.config.type_annotation_space_before_colon {
          items.push_space();
        }
        items.push_sc(sc!(":"));
        items.push_signal(Signal::SpaceIfNotTrailing);
      }
      let generated_type_node = gen_node(type_node, context);
      items.extend(generated_type_node);
      items.push_info(type_node_end_ln);

      if use_new_line_group { new_line_group(items) } else { items }
    } else {
      items
    };

    fn get_use_new_line_group<'a>(param_count: usize, type_node: Node, context: &mut Context<'a>) -> bool {
      if param_count == 0 {
        false
      } else if context.config.parameters_prefer_hanging == PreferHanging::Always && param_count > 1 {
        // This was done to prevent the second argument becoming hanging, which doesn't
        // look good especially when the return type then becomes multi-line.
        match type_node {
          Node::TsUnionType(_) | Node::TsIntersectionType(_) => false,
          Node::TsTypeAnn(type_ann) => !matches!(type_ann.type_ann, TsType::TsUnionOrIntersectionType(_)),
          _ => true,
        }
      } else {
        true
      }
    }
  }
}

#[derive(PartialEq)]
enum SeparatorValue {
  Semicolon(Semicolons),
  Comma(TrailingCommas),
}

struct Separator {
  single_line: Option<SeparatorValue>,
  multi_line: Option<SeparatorValue>,
}

impl Separator {
  pub fn none() -> Self {
    Separator {
      single_line: None,
      multi_line: None,
    }
  }

  pub fn is_none(&self) -> bool {
    self.single_line.is_none() && self.multi_line.is_none()
  }
}

impl From<Semicolons> for Separator {
  fn from(value: Semicolons) -> Separator {
    Separator {
      single_line: Some(SeparatorValue::Semicolon(value)),
      multi_line: Some(SeparatorValue::Semicolon(value)),
    }
  }
}

impl From<TrailingCommas> for Separator {
  fn from(value: TrailingCommas) -> Separator {
    Separator {
      single_line: Some(SeparatorValue::Comma(value)),
      multi_line: Some(SeparatorValue::Comma(value)),
    }
  }
}

struct GenSeparatedValuesParams<'a> {
  nodes: Vec<NodeOrSeparator<'a>>,
  prefer_hanging: bool,
  force_use_new_lines: bool,
  blank_lines: ListBlankLines,
  separator: Separator,
  single_line_options: ir_helpers::SingleLineOptions<'a>,
  multi_line_options: ir_helpers::MultiLineOptions<'a>,
  force_possible_newline_at_start: bool,
  node_sorter: Option<NodeSorter>,
  /// Whether the values that move to their own line when they're too long (the ones in a
  /// new line group) aren't allowed to be inline multi-line, which makes the list multi-line
  /// when one of them is (ex. `[\n  call(\n    a,\n  ),\n]` instead of `[call(\n  a,\n)]`).
  disallow_inline_multi_line_new_line_groups: bool,
}

/// How to handle the blank lines between the values of a list.
#[derive(Clone, Copy, PartialEq)]
enum ListBlankLines {
  /// Removes the blank lines.
  Remove,
  /// Maintains the blank lines up to the `maxBlankLines` configuration.
  Maintain,
  /// Forces a blank line between each value when the list is multi-line.
  Force,
}

impl From<MemberSpacing> for ListBlankLines {
  fn from(member_spacing: MemberSpacing) -> Self {
    match member_spacing {
      MemberSpacing::Maintain => ListBlankLines::Maintain,
      MemberSpacing::NewLine => ListBlankLines::Remove,
      MemberSpacing::BlankLine => ListBlankLines::Force,
    }
  }
}

enum NodeOrSeparator<'a> {
  Node(Node<'a>),
  Separator(&'a TokenAndSpan),
}

impl<'a> SourceRanged for NodeOrSeparator<'a> {
  fn start(&self) -> SourcePos {
    match self {
      NodeOrSeparator::Node(node) => node.start(),
      NodeOrSeparator::Separator(token) => token.start(),
    }
  }

  fn end(&self) -> SourcePos {
    match self {
      NodeOrSeparator::Node(node) => node.end(),
      NodeOrSeparator::Separator(token) => token.end(),
    }
  }
}

impl<'a> NodeOrSeparator<'a> {
  pub fn as_node(&self) -> Option<Node<'a>> {
    match self {
      NodeOrSeparator::Node(node) => Some(*node),
      _ => None,
    }
  }
}

#[inline]
fn gen_separated_values<'a>(opts: GenSeparatedValuesParams<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_separated_values_with_result(opts, context).items
}

fn gen_separated_values_with_result<'a>(opts: GenSeparatedValuesParams<'a>, context: &mut Context<'a>) -> GenSeparatedValuesResult<'a> {
  let nodes = opts.nodes;
  let separator = opts.separator;
  let indent_width = context.config.indent_width;
  let blank_lines = opts.blank_lines;
  let max_blank_lines = match blank_lines {
    ListBlankLines::Remove => 0,
    ListBlankLines::Maintain => context.config.max_blank_lines,
    ListBlankLines::Force => 1,
  };
  let node_sorter = opts.node_sorter;
  let maintain_line_breaks = opts.multi_line_options.maintain_line_breaks;
  let disallow_inline_multi_line_new_line_groups = opts.disallow_inline_multi_line_new_line_groups;
  let is_hanging = opts.prefer_hanging && !opts.force_use_new_lines;

  // would need to make this take into account the new position of the nodes
  #[cfg(debug_assertions)]
  if node_sorter.is_some() && blank_lines == ListBlankLines::Maintain {
    panic!("Not implemented scenario. Cannot computed lines span and allow blank lines");
  }
  let sorted_indexes = node_sorter.map(|sorter| sorter.get_sorted_indexes(nodes.iter().map(|d| d.as_node()), context.program));

  return ir_helpers::gen_separated_values(
    |is_multi_line_or_hanging_ref| {
      let is_multi_line_or_hanging = is_multi_line_or_hanging_ref.create_resolver(context.arena);
      let nodes_count = nodes.len();
      let disallow_inline_multi_line = get_disallow_inline_multi_line_for_neighbors(&nodes, context);
      // when this breaks a list that was hugged, the values that caused it go on one line when they fit
      // instead of keeping the newline after their open token from the hugging (ex. `[{ a }, {\n  b,\n}]`)
      let prefer_single_line_for_neighbors = disallow_inline_multi_line.contains(&true) && !is_first_value_on_new_line(&nodes, context);
      let mut generated_nodes = BumpVec::with_capacity_in(nodes_count, context.arena.bump());
      let mut forced_lines_span_line = 0;

      for (i, value) in nodes.into_iter().enumerate() {
        let node_index = match &sorted_indexes {
          Some(old_to_new_index) => *old_to_new_index.get(i).unwrap(),
          None => i,
        };
        let (allow_inline_multi_line, allow_inline_single_line) = if let NodeOrSeparator::Node(value) = value {
          let is_last_value = node_index + 1 == nodes_count; // allow the last node to be single line
          (
            !disallow_inline_multi_line[i] && allows_inline_multi_line(value, context, nodes_count > 1),
            is_last_value,
          )
        } else {
          (false, false)
        };
        // a comment on the lines before a value stays on its own lines, so the value isn't kept
        // beside the previous one (ex. the jsdoc of a function that's an argument)
        let is_after_own_line_comment = allow_inline_multi_line && has_own_line_comment_before(&value, context);
        let allow_inline_multi_line = allow_inline_multi_line && !is_after_own_line_comment;
        let lines_span = match blank_lines {
          ListBlankLines::Remove if !maintain_line_breaks => None,
          // the line breaks are maintained based on the lines span even when the blank lines aren't
          ListBlankLines::Remove | ListBlankLines::Maintain => match &value {
            NodeOrSeparator::Node(node) => Some(ir_helpers::LinesSpan {
              start_line: node.start_line_with_comments(context),
              end_line: if maintain_line_breaks && is_comma_on_later_line(*node, context) {
                // maintain the line break before a comma at the start of a line
                node.end_line_fast(context.program)
              } else {
                node.end_line_with_comments(context)
              },
            }),
            // a separator in place of a value (ex. the hole in `[a, , b]`) only has a
            // span when it's necessary for maintaining the line breaks beside it
            NodeOrSeparator::Separator(token) if maintain_line_breaks => Some(ir_helpers::LinesSpan {
              start_line: token.range().start_line_with_comments(context),
              end_line: get_end_line_with_trailing_comments(token.end(), context.program),
            }),
            NodeOrSeparator::Separator(_) => None,
          },
          // a span that's one blank line after the previous value's, unless the blank line
          // was already added before the comments after the previous value's comma
          ListBlankLines::Force => value.as_node().map(|node| {
            let start_line = forced_lines_span_line;
            forced_lines_span_line += if has_comment_on_later_line_before_comma(node, context.program) {
              1
            } else {
              2
            };
            ir_helpers::LinesSpan {
              start_line,
              end_line: start_line,
            }
          }),
        };

        let previous_prefer_single_line_value_start = match value {
          NodeOrSeparator::Node(node) if prefer_single_line_for_neighbors && disallow_inline_multi_line[i] => {
            context.prefer_single_line_value_start.replace(get_inner_value(node).start())
          }
          _ => context.prefer_single_line_value_start,
        };
        let items = if separator.is_none() {
          if let NodeOrSeparator::Node(value) = value {
            gen_node(value, context)
          } else {
            panic!("Unsupported scenario.")
          }
        } else {
          let generated_separator = get_generated_separator(context.arena, &separator, node_index == nodes_count - 1, &is_multi_line_or_hanging);
          match value {
            NodeOrSeparator::Node(value) => {
              let previous_allow_blank_lines = std::mem::replace(&mut context.allow_blank_lines_in_list, blank_lines != ListBlankLines::Remove);
              let previous_force_blank_line = std::mem::replace(&mut context.force_blank_line_in_list, blank_lines == ListBlankLines::Force);
              let items = gen_node_with_separator(value, generated_separator, context);
              context.allow_blank_lines_in_list = previous_allow_blank_lines;
              context.force_blank_line_in_list = previous_force_blank_line;
              items
            }
            NodeOrSeparator::Separator(separator_token) => {
              let mut items = PrintItems::new(context.arena);
              // don't use gen_leading_comments here because we don't want a space between the block comment and separator (comma)
              let leading_comments = separator_token.leading_comments_fast(context.program);
              items.extend(gen_comment_collection(leading_comments, None, Some(&separator_token.range()), context));
              items.extend(generated_separator);
              items.extend(gen_trailing_comments_same_line(&separator_token.range(), context));
              items
            }
          }
        };
        context.prefer_single_line_value_start = previous_prefer_single_line_value_start;

        let use_new_line_group = match value {
          // Prefer going inline multi-line for certain expressions in arguments
          // when initially single line.
          // Example: call({\n}) instead of call(\n  {\n  }\n)
          NodeOrSeparator::Node(Node::ExprOrSpread(expr_or_spread)) => match expr_or_spread.expr {
            Expr::Object(_) | Expr::Array(_) => false,
            // the same goes for a last argument that's an arrow function whose body breaks inside its parens
            // ex. call(a, () => (\n  <div />\n)) instead of call(\n  a,\n  () => (\n    <div />\n  ),\n)
            Expr::Arrow(arrow_expr) => !is_hugged_last_arg_arrow(arrow_expr, context),
            _ => true,
          },
          _ => true,
        };

        let items = if use_new_line_group {
          ir_helpers::new_line_group(items)
        } else if maintain_line_breaks {
          // when multi-line, the value goes on the next line when it doesn't fit on
          // the rest of the line instead of breaking within (ex. `[1, 2], [3, 4]`)
          let items = items.into_rc_path();
          if_true_or(
            "newLineGroupIfMultiLine",
            is_multi_line_or_hanging,
            ir_helpers::new_line_group(items.into_print_items(context.arena)),
            items.into_print_items(context.arena),
          )
          .into_print_items(context.arena)
        } else {
          items
        };
        // a value that's allowed to be inline multi-line is still pulled up beside the previous value (ex. a function)
        let items = if is_hanging && i > 0 && use_new_line_group && !allow_inline_multi_line && is_value_on_new_line(&value, context) {
          gen_multi_line_hanging_value_on_new_line(items, context)
        } else {
          items
        };

        generated_nodes.push(ir_helpers::GeneratedValue {
          items,
          lines_span,
          allow_inline_multi_line: allow_inline_multi_line && !(use_new_line_group && disallow_inline_multi_line_new_line_groups),
          allow_inline_single_line,
          is_known_multi_line: is_after_own_line_comment,
        });
      }

      match sorted_indexes {
        Some(sorted_indexes) => sort_by_sorted_indexes(generated_nodes, sorted_indexes),
        None => generated_nodes,
      }
    },
    ir_helpers::GenSeparatedValuesOptions {
      prefer_hanging: opts.prefer_hanging,
      force_use_new_lines: opts.force_use_new_lines,
      max_blank_lines,
      indent_width,
      single_line_options: opts.single_line_options,
      multi_line_options: opts.multi_line_options,
      force_possible_newline_at_start: opts.force_possible_newline_at_start,
    },
  );

  /// Gets if the value has a comment before it that starts on a later line than the previous
  /// token and isn't beside the value (ex. a comment on its own line after the previous value's comma).
  fn has_own_line_comment_before<'a>(value: &NodeOrSeparator<'a>, context: &Context<'a>) -> bool {
    let program = context.program;
    let Some(previous_token) = context.token_finder.get_previous_token(value) else {
      return false;
    };
    let previous_token_end_line = previous_token.end_line_fast(program);
    let value_start_line = value.start_line_fast(program);
    value.leading_comments_fast(program).any(|comment| {
      let comment_start_line = comment.start_line_fast(program);
      let comment_end_line = comment.end_line_fast(program);
      match comment.kind {
        CommentKind::Line => comment_start_line > previous_token_end_line,
        // a multi-line jsdoc that starts beside the previous token is moved to the lines before the value
        CommentKind::Block => comment_end_line < value_start_line && (comment_start_line > previous_token_end_line || is_multi_line_js_doc(comment, program)),
      }
    })
  }

  /// Gets if the comma after the node starts on a later line than the node ends on.
  fn is_comma_on_later_line<'a>(node: Node<'a>, context: &mut Context<'a>) -> bool {
    context
      .token_finder
      .get_next_token_if_comma(&node)
      .is_some_and(|comma| comma.start_line_fast(context.program) > node.end_line_fast(context.program))
  }

  /// Gets if each value isn't allowed to be inline multi-line because it has a value beside it of
  /// the same kind, so the container breaks instead (ex. `[{ a }, { b }]` instead of expanding the
  /// last object). When every value with a same-kind neighbor is already multi-line because of how
  /// it's written, they're all allowed to be inline multi-line so they stay hugged
  /// (ex. `[{\n  a,\n}, {\n  b,\n}]`).
  fn get_disallow_inline_multi_line_for_neighbors<'a>(nodes: &[NodeOrSeparator<'a>], context: &mut Context<'a>) -> Vec<bool> {
    let has_same_kind_neighbor = get_has_same_kind_neighbor(nodes);
    let are_all_multi_line = nodes
      .iter()
      .zip(&has_same_kind_neighbor)
      .filter(|(_, has_neighbor)| **has_neighbor)
      .all(|(value, _)| value.as_node().is_some_and(|node| is_multi_line_as_written(node, context)));
    if are_all_multi_line {
      vec![false; nodes.len()]
    } else {
      has_same_kind_neighbor
    }
  }

  /// Gets if the first value starts on a later line than the token before it (ex. the open bracket).
  fn is_first_value_on_new_line<'a>(nodes: &[NodeOrSeparator<'a>], context: &Context<'a>) -> bool {
    nodes.first().is_some_and(|first_value| is_value_on_new_line(first_value, context))
  }

  /// Gets if the value starts on a later line than the token before it (ex. the previous value's comma).
  fn is_value_on_new_line<'a>(value: &NodeOrSeparator<'a>, context: &Context<'a>) -> bool {
    match context.token_finder.get_previous_token(value) {
      Some(previous_token) => node_helpers::get_use_new_lines_for_nodes(&previous_token.range(), value, context.program),
      None => false,
    }
  }

  /// Keeps a value of a hanging list on the line after the previous value when it's multi-line.
  ///
  /// A value that doesn't fit on the previous value's line is moved to the next line before it's
  /// broken up. Its line breaks are then kept when formatting again (ex. the ones between the
  /// operands of a binary expression), so what's left on its first line may fit on the previous
  /// value's line, but it stays where it is.
  fn gen_multi_line_hanging_value_on_new_line<'a>(value_items: PrintItems<'a>, context: &Context<'a>) -> PrintItems<'a> {
    let end_ln = LineNumber::new("hangingValueEnd");
    let value_items = {
      let mut items = value_items;
      items.push_info(end_ln);
      items
    }
    .into_rc_path();
    let mut items = gen_line_numbers_region_start(context.arena, &[end_ln]);
    items.push_condition(if_true_or(
      "newLineIfMultiLineHangingValue",
      context.arena.alloc_resolver(move |condition_context| {
        // it was already moved to the next line when it didn't fit
        if condition_context.writer_info.is_start_of_line() {
          return Some(false);
        }
        let end_ln = condition_context.resolved_line_number(end_ln)?;
        Some(end_ln > condition_context.writer_info.line_number)
      }),
      {
        let mut items = PrintItems::new(context.arena);
        items.push_signal(Signal::NewLine);
        items.extend(with_indent(value_items.into_print_items(context.arena)));
        items
      },
      value_items.into_print_items(context.arena),
    ));
    items
  }

  /// Gets if each value has a value beside it of the same kind.
  fn get_has_same_kind_neighbor(nodes: &[NodeOrSeparator]) -> Vec<bool> {
    let mut result = vec![false; nodes.len()];
    let mut previous: Option<(usize, Option<NodeKind>)> = None;
    for (i, value) in nodes.iter().enumerate() {
      let NodeOrSeparator::Node(node) = value else {
        continue;
      };
      let kind = get_kind(*node);
      if let Some((previous_index, previous_kind)) = previous {
        if kind.is_some() && kind == previous_kind {
          result[previous_index] = true;
          result[i] = true;
        }
      }
      previous = Some((i, kind));
    }
    result
  }

  fn get_kind(node: Node) -> Option<NodeKind> {
    match get_inner_value(node) {
      Node::ObjectLit(_) | Node::ObjectPat(_) | Node::TsTypeLit(_) => Some(NodeKind::ObjectLit),
      Node::ArrayLit(_) | Node::ArrayPat(_) | Node::TsTupleType(_) => Some(NodeKind::ArrayLit),
      _ => None,
    }
  }

  /// Gets if the object or array is multi-line regardless of the line width, using the
  /// same rule as when generating it (ex. a newline after the open brace).
  fn is_multi_line_as_written<'a>(node: Node<'a>, context: &mut Context<'a>) -> bool {
    match get_inner_value(node) {
      Node::ObjectLit(node) => get_use_new_lines_for_nodes_with_preceeding_token("{", node.props, context.config.object_expression_prefer_single_line, context),
      Node::ObjectPat(node) => get_use_new_lines_for_nodes_with_preceeding_token("{", node.props, context.config.object_pattern_prefer_single_line, context),
      Node::TsTypeLit(node) => get_use_new_lines_for_nodes_with_preceeding_token("{", node.members, context.config.type_literal_prefer_single_line, context),
      Node::ArrayLit(node) => {
        let values = get_array_like_values(node.into(), node.elems.iter().map(|&x| x.map(|elem| elem.into())).collect(), context);
        get_array_like_force_use_new_lines(node.range(), &values, context.config.array_expression_prefer_single_line, context)
      }
      Node::ArrayPat(node) => {
        // the pattern starts with its open bracket, which is all that's used from the range
        let values = get_array_like_values(node.into(), node.elems.iter().map(|x| x.as_ref().map(|elem| elem.into())).collect(), context);
        get_array_like_force_use_new_lines(node.range(), &values, context.config.array_pattern_prefer_single_line, context)
      }
      Node::TsTupleType(node) => {
        let values = get_array_like_values(node.into(), node.elem_types.iter().map(|&x| Some(x.into())).collect(), context);
        get_array_like_force_use_new_lines(node.range(), &values, context.config.tuple_type_prefer_single_line, context)
      }
      _ => false,
    }
  }

  fn get_inner_value(node: Node) -> Node {
    match node {
      Node::ExprOrSpread(expr_or_spread) if expr_or_spread.spread().is_none() => expr_or_spread.expr.into(),
      Node::TsTupleElement(element) => element.ty.into(),
      node => node,
    }
  }
}

fn sort_by_sorted_indexes<'b, T>(items: BumpVec<'b, T>, sorted_indexes: utils::VecMap<usize>) -> BumpVec<'b, T> {
  let bump = items.bump();
  let mut sorted_items = BumpVec::with_capacity_in(items.len(), bump);
  for _ in 0..items.len() {
    sorted_items.push(None);
  }

  for (i, generated_node) in items.into_iter().enumerate() {
    sorted_items[*sorted_indexes.get(i).unwrap_or(&i)] = Some(generated_node);
  }

  sorted_items.into_iter().map(|x| x.unwrap()).collect_in(bump)
}

fn gen_node_with_separator<'a>(value: Node<'a>, generated_separator: PrintItems<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let comma_token = get_comma_token(value, context);

  // get the trailing comments after the comma token (if the separator in the file is currently a comma)
  let generated_trailing_comments = if let Some(comma_token) = comma_token {
    gen_comma_trailing_comments(comma_token, context)
  } else {
    PrintItems::new(context.arena)
  };

  // if the current node is ignored and already has a semi-colon, then skip adding a separator
  let is_ignored_with_semi_colon =
    value.text_fast(context.program).ends_with(';') && get_has_ignore_comment(&value.leading_comments_fast(context.program), value, context);
  if is_ignored_with_semi_colon {
    items.extend(gen_node(value, context));
  } else {
    // the comments before a comma that's within the node (ex. in a type literal member) are generated
    // before the node so that they go after the separator instead of where the comma was
    let generated_comments_before_comma = match comma_token {
      Some(comma_token) if comma_token.end() == value.end() => gen_comments_before_comma_within(comma_token, context),
      _ => PrintItems::new(context.arena),
    };
    let generated_separator = generated_separator.into_rc_path();
    items.extend(gen_node_with_inner_gen(value, context, move |mut items, _| {
      // this Rc clone is necessary because we can't move the captured generated_separator out of this closure
      items.push_optional_path(generated_separator);
      items
    }));
    items.extend(generated_comments_before_comma);
  }

  items.extend(generated_trailing_comments);

  return items;

  fn get_comma_token<'a>(element: Node<'a>, context: &mut Context<'a>) -> Option<&'a TokenAndSpan> {
    match context.token_finder.get_next_token_if_comma(&element) {
      Some(comma) => Some(comma),
      None => context.token_finder.get_last_token_within_if_comma(&element), // may occur for type literals
    }
  }

  fn gen_comma_trailing_comments<'a>(comma_token: &'a TokenAndSpan, context: &mut Context<'a>) -> PrintItems<'a> {
    let comma_range = comma_token.range();
    let trailing_comments = comma_range.trailing_comments_fast(context.program);
    if trailing_comments.is_empty() {
      return PrintItems::new(context.arena);
    }
    // the comments before the comma go after it, so these go on their own line after
    // those when they're on a different line (ex. `// d` in `a\n// c\n, // d`)
    match get_comments_before_token(comma_token, context).last() {
      Some(last_comment) => {
        let trailing_comments = get_trailing_comments_same_line(&comma_range, trailing_comments, context);
        gen_comments_after_comma(&last_comment.range(), trailing_comments, comma_token, context)
      }
      None => gen_comments_as_trailing(&comma_range, trailing_comments, context),
    }
  }

  fn gen_comments_before_comma_within<'a>(comma_token: &'a TokenAndSpan, context: &mut Context<'a>) -> PrintItems<'a> {
    let comments = get_comments_before_token(comma_token, context);
    match comma_token.previous_token_fast(context.program) {
      Some(previous_token) if !comments.is_empty() => gen_comments_after_comma(&previous_token.range(), comments, comma_token, context),
      _ => PrintItems::new(context.arena),
    }
  }
}

/// Some nodes don't have a TsTypeAnn, but instead a Box<TsType>
fn gen_type_ann_with_colon_if_exists_for_type<'a>(type_ann: Option<TsType<'a>>, context: &mut Context<'a>) -> PrintItems<'a> {
  if let Some(type_ann) = type_ann {
    gen_type_ann_with_colon_for_type(type_ann, context)
  } else {
    PrintItems::new(context.arena)
  }
}

fn gen_type_ann_with_colon_for_type<'a>(type_ann: TsType<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  if context.config.type_annotation_space_before_colon {
    items.push_space();
  }
  let colon_token = context.token_finder.get_previous_token_if_colon(&type_ann);
  #[cfg(debug_assertions)]
  assert_has_op(":", colon_token, context);
  items.extend(gen_type_ann_with_colon(type_ann.into(), colon_token, context));
  items
}

fn gen_type_ann_with_colon_if_exists<'a>(type_ann: Option<&TsTypeAnn<'a>>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  if let Some(type_ann) = type_ann {
    if context.config.type_annotation_space_before_colon {
      items.push_space();
    }
    let colon_token = context.token_finder.get_first_colon_token_within(type_ann);
    #[cfg(debug_assertions)]
    assert_has_op(":", colon_token, context);
    items.extend(gen_type_ann_with_colon(type_ann.into(), colon_token, context));
  }
  items
}

fn gen_type_ann_with_colon<'a>(type_ann: Node<'a>, colon_token: Option<&TokenAndSpan>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_assignment_like_with_token(type_ann, sc!(":"), colon_token, context)
}

struct GenBraceSeparatorOptions<'a> {
  brace_position: BracePosition,
  open_brace_token: Option<&'a TokenAndSpan>,
  start_header_lsil: Option<LineStartIndentLevel>,
}

fn gen_brace_separator<'a>(opts: GenBraceSeparatorOptions<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  match opts.brace_position {
    BracePosition::SameLineUnlessHanging => {
      if let Some(start_header_lsil) = opts.start_header_lsil {
        conditions::new_line_if_hanging_space_otherwise(
          context.arena,
          conditions::NewLineIfHangingSpaceOtherwiseOptions {
            start_lsil: start_header_lsil,
            end_lsil: None,
            space_char: Some(space_if_not_start_line(context.arena)),
          },
        )
        .into_print_items(context.arena)
      } else {
        space_if_not_start_line(context.arena)
      }
    }
    BracePosition::SameLine => space_if_not_start_line(context.arena),
    BracePosition::NextLine => Signal::NewLine.into_print_items(context.arena),
    BracePosition::Maintain => {
      if let Some(open_brace_token) = opts.open_brace_token {
        if node_helpers::is_first_node_on_line(&open_brace_token.range(), context.program) {
          Signal::NewLine.into_print_items(context.arena)
        } else {
          space_if_not_start_line(context.arena)
        }
      } else {
        space_if_not_start_line(context.arena)
      }
    }
  }
}

fn space_if_not_start_line<'a>(arena: &'a Arena) -> PrintItems<'a> {
  if_true("spaceIfNotStartLine", condition_resolvers::is_not_start_of_line(), " ".into_print_items(arena)).into_print_items(arena)
}

struct GenNodeInParensOptions {
  inner_range: SourceRange,
  prefer_hanging: bool,
  allow_open_paren_trailing_comments: bool,
  single_line_space_around: bool,
  /// The line the last value within the parens starts on, when the parens should stay beside
  /// that value when it's the only thing that spans multiple lines (ex. the array in `for (const a of [1, 2]) {}`).
  inline_multi_line_last_value_start_ln: Option<LineNumber>,
}

fn gen_node_in_parens<'a>(
  gen_node: impl FnOnce(&mut Context<'a>) -> PrintItems<'a>,
  opts: GenNodeInParensOptions,
  context: &mut Context<'a>,
) -> PrintItems<'a> {
  let inner_range = opts.inner_range;
  let paren_range = get_paren_range(&inner_range, context);
  let force_use_new_lines = get_force_use_new_lines(inner_range, &paren_range, context);

  return gen_surrounded_by_tokens(
    |context| {
      let generated_node = gen_node(context);
      if force_use_new_lines {
        surround_with_new_lines(with_indent(generated_node))
      } else if opts.prefer_hanging {
        generated_node
      } else if let Some(last_value_start_ln) = opts.inline_multi_line_last_value_start_ln {
        surround_with_newlines_indented_if_multi_line_before_last_value(generated_node, last_value_start_ln, context)
      } else {
        ir_helpers::surround_with_newlines_indented_if_multi_line(generated_node, context.config.indent_width)
      }
    },
    |_| None,
    GenSurroundedByTokensOptions {
      open_token: sc!("("),
      close_token: sc!(")"),
      range: paren_range,
      first_member: Some(inner_range),
      prefer_single_line_when_empty: true,
      allow_open_token_trailing_comments: opts.allow_open_paren_trailing_comments,
      single_line_space_around: opts.single_line_space_around,
      comments_only_padding: BlockPaddingBlankLines::default(),
      keep_blank_lines_before_close_token_comments: false,
    },
    context,
  );

  fn get_force_use_new_lines<'a>(inner_range: SourceRange, paren_range: &Option<SourceRange>, context: &mut Context<'a>) -> bool {
    if !context.config.parentheses_prefer_single_line {
      if let Some(paren_range) = &paren_range {
        if node_helpers::get_use_new_lines_for_nodes(&paren_range.start(), &inner_range, context.program) {
          return true;
        }
      }
    }

    has_any_node_comment_on_different_line(&[inner_range], context)
  }
}

/// Surrounds the items with newlines and indentation when they're on multiple lines, except when
/// they don't fit on a single line that way either and are only on multiple lines because of a
/// last value that ends at the indentation the items start at.
///
/// ```ts
/// for (const value of [
///   1,
///   2,
/// ]) {
/// }
/// ```
fn surround_with_newlines_indented_if_multi_line_before_last_value<'a>(
  inner_items: PrintItems<'a>,
  last_value_start_ln: LineNumber,
  context: &mut Context<'a>,
) -> PrintItems<'a> {
  /// What was found out about the layouts at a position, which is remembered because
  /// only one of them is printed at a time.
  #[derive(Clone, Copy, Default)]
  struct LayoutState {
    position: (u32, u32),
    /// Whether the items don't fit beside the last value.
    is_beside_last_value_invalid: bool,
    /// Whether the items are on multiple lines when surrounded with newlines.
    is_multi_line_when_surrounded: bool,
  }

  let arena = context.arena;
  let indent_width = context.config.indent_width;
  let start_ln = LineNumber::new("surroundStart");
  let start_lsil = LineStartIndentLevel::new("surroundStart");
  let inner_start_ln = LineNumber::new("surroundInnerStart");
  let inner_start_lsil = LineStartIndentLevel::new("surroundInnerStart");
  let end_ln = LineNumber::new("surroundEnd");
  let end_lsil = LineStartIndentLevel::new("surroundEnd");
  let inner_items = {
    let mut items = PrintItems::new(arena);
    items.push_info(inner_start_ln);
    items.push_info(inner_start_lsil);
    items.extend(inner_items);
    items.push_info(end_ln);
    items.push_info(end_lsil);
    items.into_rc_path()
  };
  let state: &'a Cell<LayoutState> = arena.bump().alloc(Cell::new(LayoutState::default()));
  let mut items = PrintItems::new(arena);

  let region = ir_helpers::InfoRegion::new(arena);
  region.add(inner_start_ln);
  region.add(inner_start_lsil);
  region.add(last_value_start_ln);
  region.add(end_ln);
  region.add(end_lsil);
  items.push_info(start_ln);
  items.push_info(start_lsil);
  items.extend(region.gen_start(arena));
  let mut condition = Condition::new(
    "newlineIfMultiLineBeforeLastValue",
    ConditionProperties {
      true_path: Some(surround_with_new_lines(with_indent(inner_items.into_print_items(arena)))),
      false_path: Some({
        let mut items = PrintItems::new(arena);
        items.push_condition(conditions::if_above_width(indent_width, Signal::PossibleNewLine.into_print_items(arena)));
        items.extend(inner_items.into_print_items(arena));
        items
      }),
      condition: arena.alloc_resolver(move |context| {
        // what's remembered is for the items at this position
        let position = (context.writer_info.line_number, context.writer_info.column_number);
        let mut layout_state = state.get();
        if layout_state.position != position {
          layout_state = LayoutState {
            position,
            ..Default::default()
          };
          state.set(layout_state);
        }

        let start_line = context.resolved_line_number(start_ln)?;
        let start_indent_level = context.resolved_line_start_indent_level(start_lsil)?;
        let inner_start_line = context.resolved_line_number(inner_start_ln)?;
        let inner_start_indent_level = context.resolved_line_start_indent_level(inner_start_lsil)?;
        let last_value_start_line = context.resolved_line_number(last_value_start_ln)?;
        let end_line = context.resolved_line_number(end_ln)?;
        let end_indent_level = context.resolved_line_start_indent_level(end_lsil)?;

        // the infos are from the layout that was last printed, which is worked out from
        // them so this gives the same answer when it's asked again before printing
        if inner_start_line == start_line {
          // beside the last value
          if end_line == start_line {
            return Some(false);
          }
          // the last value's last line is indented when it's not only a closing token (ex. a member expression that's too long)
          if last_value_start_line > start_line || end_indent_level > start_indent_level {
            layout_state.is_beside_last_value_invalid = true;
            state.set(layout_state);
            return Some(true);
          }
          // surrounded with newlines when that makes the items fit on a single line
          Some(!layout_state.is_multi_line_when_surrounded)
        } else if inner_start_indent_level > start_indent_level {
          // surrounded with newlines
          if end_line == inner_start_line {
            return Some(true);
          }
          layout_state.is_multi_line_when_surrounded = true;
          state.set(layout_state);
          Some(layout_state.is_beside_last_value_invalid)
        } else {
          // the items were moved to the next line for being too long
          layout_state.is_beside_last_value_invalid = true;
          state.set(layout_state);
          Some(true)
        }
      }),
    },
  );
  let condition_reevaluation = condition.create_reevaluation();
  condition.set_unknown_same_as_false();
  items.push_condition(condition);
  items.extend(region.gen_end(arena));
  items.push_reevaluation(condition_reevaluation);

  items
}

fn get_paren_range<'a>(inner_range: &SourceRange, context: &mut Context<'a>) -> Option<SourceRange> {
  let open_paren = context.token_finder.get_previous_token_if_open_paren(inner_range);
  let close_paren = context.token_finder.get_next_token_if_close_paren(inner_range);

  if let Some(open_paren) = open_paren {
    if let Some(close_paren) = close_paren {
      return Some(SourceRange::new(open_paren.start(), close_paren.end()));
    }
  }

  None
}

struct GenExtendsOrImplementsOptions<'a> {
  text: &'static StringContainer<'static>,
  type_items: Vec<Node<'a>>,
  start_header_lsil: LineStartIndentLevel,
  prefer_hanging: bool,
}

fn gen_extends_or_implements<'a>(opts: GenExtendsOrImplementsOptions<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);

  if opts.type_items.is_empty() {
    return items;
  }

  items.push_condition(conditions::new_line_if_hanging_space_otherwise(
    context.arena,
    conditions::NewLineIfHangingSpaceOtherwiseOptions {
      start_lsil: opts.start_header_lsil,
      end_lsil: None,
      space_char: Some(
        conditions::if_above_width_or(
          context.config.indent_width,
          Signal::SpaceOrNewLine.into_print_items(context.arena),
          " ".into_print_items(context.arena),
        )
        .into_print_items(context.arena),
      ),
    },
  ));
  // the newline group will force it to put the extends or implements on a new line
  items.push_condition(conditions::indent_if_start_of_line(ir_helpers::new_line_group({
    let mut items = PrintItems::new(context.arena);
    items.push_sc(opts.text);
    items.extend(gen_separated_values(
      GenSeparatedValuesParams {
        nodes: opts.type_items.into_iter().map(NodeOrSeparator::Node).collect(),
        prefer_hanging: opts.prefer_hanging,
        force_use_new_lines: false,
        blank_lines: ListBlankLines::Remove,
        separator: TrailingCommas::Never.into(),
        single_line_options: ir_helpers::SingleLineOptions::separated_line_starting_with_space(context.arena),
        multi_line_options: ir_helpers::MultiLineOptions::new_line_start(),
        force_possible_newline_at_start: false,
        node_sorter: None,
        disallow_inline_multi_line_new_line_groups: false,
      },
      context,
    ));
    items
  })));

  items
}

struct GenObjectLikeNodeOptions<'a> {
  node: Node<'a>,
  members: Vec<Node<'a>>,
  separator: Separator,
  prefer_hanging: bool,
  prefer_single_line: bool,
  force_single_line: bool,
  force_multi_line: bool,
  surround_single_line_with_spaces: bool,
  blank_lines: ListBlankLines,
  node_sorter: Option<NodeSorter>,
}

fn gen_object_like_node<'a>(opts: GenObjectLikeNodeOptions<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);

  let child_tokens = get_tokens_from_children_with_tokens(opts.node, context.program);
  let open_brace_token = child_tokens.iter().find(|t| t.token == Token::LBrace);
  let close_brace_token = child_tokens.iter().rev().find(|t| t.token == Token::RBrace);
  let prefer_single_line = opts.prefer_single_line || context.take_prefer_single_line_value(&opts.node);
  let force_multi_line =
    opts.force_multi_line || !opts.force_single_line && get_use_new_lines_for_nodes_with_preceeding_token("{", &opts.members, prefer_single_line, context);

  let first_member_range = opts.members.first().map(|x| x.range());
  let keep_blank_lines_before_close_token_comments = opts.blank_lines != ListBlankLines::Remove;
  let obj_range = if let (Some(open_brace_token), Some(close_brace_token)) = (open_brace_token, close_brace_token) {
    Some(SourceRange::new(open_brace_token.start(), close_brace_token.end()))
  } else {
    None
  };

  let space_at_start = opts.surround_single_line_with_spaces;
  // a generated trailing separator means the closing braces aren't consecutive,
  // even when the last member ends in a closing brace in the source
  let has_single_line_trailing_separator = matches!(
    opts.separator.single_line,
    Some(SeparatorValue::Semicolon(Semicolons::Always) | SeparatorValue::Comma(TrailingCommas::Always))
  );
  let space_at_end = space_at_start
    && (context.config.space_between_object_closing_braces
      || has_single_line_trailing_separator
      || !opts
        .members
        .last()
        .is_some_and(|last| get_ends_with_object_like_node(*last, close_brace_token.copied(), context)));

  items.extend(gen_surrounded_by_tokens(
    |context| {
      if opts.members.is_empty() {
        PrintItems::new(context.arena)
      } else {
        gen_separated_values(
          GenSeparatedValuesParams {
            nodes: opts.members.into_iter().map(NodeOrSeparator::Node).collect(),
            prefer_hanging: opts.prefer_hanging,
            force_use_new_lines: force_multi_line,
            blank_lines: opts.blank_lines,
            separator: opts.separator,
            single_line_options: ir_helpers::SingleLineOptions {
              space_at_start,
              space_at_end,
              separator: Signal::SpaceOrNewLine.into_print_items(context.arena),
            },
            multi_line_options: ir_helpers::MultiLineOptions::surround_newlines_indented(),
            force_possible_newline_at_start: false,
            node_sorter: opts.node_sorter,
            disallow_inline_multi_line_new_line_groups: false,
          },
          context,
        )
      }
    },
    |_| None,
    GenSurroundedByTokensOptions {
      open_token: sc!("{"),
      close_token: sc!("}"),
      range: obj_range,
      first_member: first_member_range,
      prefer_single_line_when_empty: true,
      allow_open_token_trailing_comments: true,
      single_line_space_around: false,
      comments_only_padding: BlockPaddingBlankLines::default(),
      keep_blank_lines_before_close_token_comments,
    },
    context,
  ));

  items
}

/// Gets if the last member ends with the closing brace of an object-like node
/// that only has separators and whitespace before the parent's closing brace.
fn get_ends_with_object_like_node<'a>(last_member: Node<'a>, parent_close_brace: Option<&TokenAndSpan>, context: &Context<'a>) -> bool {
  let Some(parent_close_brace) = parent_close_brace else {
    return false;
  };
  // source separators may be removed, so skip them
  let Some(close_brace) = last_member
    .tokens_fast(context.program)
    .iter()
    .rev()
    .find(|token| !matches!(token.token, Token::Semi | Token::Comma))
  else {
    return false;
  };
  if close_brace.token != Token::RBrace {
    return false;
  }
  // comments between the braces need to stay separated from the closing brace
  let text_between = SourceRange::new(close_brace.end(), parent_close_brace.start()).text_fast(context.program);
  if !text_between.chars().all(|c| c.is_whitespace() || c == ',' || c == ';') {
    return false;
  }

  // ensure the brace belongs to an object-like node and not something like a function body
  let mut node = last_member;
  loop {
    if matches!(
      node.kind(),
      NodeKind::ObjectLit | NodeKind::ObjectPat | NodeKind::TsTypeLit | NodeKind::TsMappedType
    ) {
      return true;
    }
    match node.children().into_iter().find(|child| child.end() == close_brace.end()) {
      Some(child) => node = child,
      None => return false,
    }
  }
}

fn gen_for_member_like_expr_item<'a>(item: &MemberLikeExprItem<'a>, context: &mut Context<'a>, index: usize, item_count: usize) -> PrintItems<'a> {
  let is_first = index == 0;
  let is_last = index == item_count - 1;
  match item {
    MemberLikeExprItem::Node(node) => {
      let is_optional = item.is_optional();
      gen_node_with_inner_gen(*node, context, |node_items, context| {
        // Changing `2 .toString()` to `2.toString()` is a syntax error because `2.` is a numeric
        // literal, so we surround it in parenthesis `(2).toString()`
        let is_first_and_number = is_first && node.kind() == NodeKind::Number && !node.text_fast(context.program).contains('.');
        let mut items = PrintItems::new(context.arena);
        if is_first_and_number {
          items.push_sc(sc!("("));
        }
        if !is_first {
          if is_optional {
            items.push_sc(sc!("?."));
          } else if node.kind() != NodeKind::ComputedPropName {
            items.push_sc(sc!("."));
          }
        }
        items.extend(node_items);
        if is_first_and_number {
          items.push_sc(sc!(")"));
        }
        items
      })
    }
    MemberLikeExprItem::Token(token) => {
      // don't bother with intertwined comments as its too much trouble
      let mut items = PrintItems::new(context.arena);
      if !is_first {
        items.push_sc(sc!("."));
      }
      items.push_str_runtime_width_computed(token.text_fast(context.program));
      items
    }
    MemberLikeExprItem::CallExpr(node) => {
      let mut items = PrintItems::new(context.arena);

      items.extend(gen_call_expr_like(
        CallExprLike {
          original_call_expr: node.original_call_expr,
          generated_callee: gen_for_member_like_expr_item(&node.callee, context, index, item_count),
        },
        context,
      ));

      if !is_last {
        // Need to manually generate the trailing comments here because
        // this doesn't go through the gen_node method
        items.extend(gen_trailing_comments(&item.range(), context));
      }

      items
    }
  }
}

fn gen_for_flattened_member_like_expr<'a>(node: FlattenedMemberLikeExpr<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let member_expr_start_ln = LineNumber::new("memberExprStart");
  let member_expr_start_cn = ColumnNumber::new("memberExprStartColumn");
  let member_expr_last_item_start_ln = LineNumber::new("memberExprStartLastItem");
  let total_items_len = node.nodes.len();
  let last_item_line = if context.config.member_expression_line_per_expression && total_items_len > 1 {
    Some(LastItemLine::new(member_expr_last_item_start_ln, context.arena))
  } else {
    None
  };

  if total_items_len > 1 {
    items.push_info(member_expr_start_ln);
    if let Some(last_item_line) = last_item_line {
      items.push_info(member_expr_start_cn);
      items.extend(last_item_line.gen_start(context.arena));
    }
  }

  items.extend(gen_for_member_like_expr_item(&node.nodes[0], context, 0, total_items_len));

  // the first condition might not be printed when the first item is short, so check the first two
  let mut multi_line_reevaluations = Vec::with_capacity(2);
  for (i, item) in node.nodes.iter().enumerate().skip(1) {
    let force_use_new_line =
      !context.config.member_expression_prefer_single_line && node_helpers::get_use_new_lines_for_nodes(&node.nodes[i - 1], &node.nodes[i], context.program);
    if item.is_optional() || !item.is_computed() {
      if force_use_new_line {
        items.push_signal(Signal::NewLine);
      } else if !context.config.member_expression_line_per_expression {
        items.push_condition(conditions::if_above_width(
          context.config.indent_width,
          Signal::PossibleNewLine.into_print_items(context.arena),
        ));
      } else {
        let mut condition = if_true_or(
          "isMultipleLines",
          context
            .arena
            .alloc_resolver(move |context| condition_helpers::is_multiple_lines(context, member_expr_start_ln, member_expr_last_item_start_ln)),
          Signal::NewLine.into_print_items(context.arena),
          Signal::PossibleNewLine.into_print_items(context.arena),
        );
        if multi_line_reevaluations.len() < 2 {
          multi_line_reevaluations.push(condition.create_reevaluation());
        }
        if i == 1 {
          // keep the second item on the first line when the first item isn't wider than
          // the indent, because breaking after it wouldn't make the lines any shorter
          let indent_width = context.config.indent_width as u32;
          items.push_condition(if_false(
            "isFirstItemNarrowerThanIndent",
            context.arena.alloc_resolver(move |context| {
              let start_line = context.resolved_line_number(member_expr_start_ln)?;
              let start_column = context.resolved_column_number(member_expr_start_cn)?;
              let writer_info = &context.writer_info;
              Some(writer_info.line_number == start_line && writer_info.column_number - start_column <= indent_width)
            }),
            condition.into_print_items(context.arena),
          ));
        } else {
          items.push_condition(condition);
        }
      }
    }

    let is_last_item = i == total_items_len - 1;
    if is_last_item {
      // store this right before the last right expression
      items.push_info(member_expr_last_item_start_ln);
      if let Some(last_item_line) = last_item_line {
        items.extend(last_item_line.gen_resolved(context.arena));
      }
      // when only the last item exceeds the line width, it moves to the next line after the
      // conditions were resolved, so check again to put every item on its own line
      for reevaluation in multi_line_reevaluations.drain(..) {
        items.push_reevaluation(reevaluation);
      }
    }

    let generated_item = gen_for_member_like_expr_item(item, context, i, total_items_len);
    if item.is_computed() {
      items.push_condition(indent_if_start_of_line_or_start_of_line_indented(generated_item));
    } else {
      items.push_condition(conditions::indent_if_start_of_line(generated_item));
    }
  }

  items
}

struct GenComputedPropLikeOptions {
  inner_node_range: SourceRange,
}

fn gen_computed_prop_like<'a>(
  gen_inner: impl FnOnce(&mut Context<'a>) -> PrintItems<'a>,
  opts: GenComputedPropLikeOptions,
  context: &mut Context<'a>,
) -> PrintItems<'a> {
  let inner_node_range = opts.inner_node_range;
  let range = get_bracket_range(&inner_node_range, context);
  let force_use_new_lines = !context.config.computed_prefer_single_line
    && if let Some(range) = &range {
      node_helpers::get_use_new_lines_for_nodes(&range.start(), &inner_node_range.start(), context.program)
    } else {
      false
    };

  return new_line_group(gen_surrounded_by_tokens(
    |context| {
      if force_use_new_lines {
        surround_with_new_lines(with_indent(gen_inner(context)))
      } else {
        ir_helpers::surround_with_newlines_indented_if_multi_line(gen_inner(context), context.config.indent_width)
      }
    },
    |_| None,
    GenSurroundedByTokensOptions {
      open_token: sc!("["),
      close_token: sc!("]"),
      range,
      first_member: Some(inner_node_range),
      prefer_single_line_when_empty: false,
      allow_open_token_trailing_comments: true,
      single_line_space_around: false,
      comments_only_padding: BlockPaddingBlankLines::default(),
      keep_blank_lines_before_close_token_comments: false,
    },
    context,
  ));

  fn get_bracket_range<'a>(node: &SourceRange, context: &mut Context<'a>) -> Option<SourceRange> {
    let open_bracket = context.token_finder.get_previous_token_if_open_bracket(node);
    let close_bracket = context.token_finder.get_next_token_if_close_bracket(node);
    if let Some(open_bracket) = open_bracket {
      if let Some(close_bracket) = close_bracket {
        return Some(SourceRange::new(open_bracket.start(), close_bracket.end()));
      }
    }

    if cfg!(debug_assertions) {
      panic!("Debug panic! Could not find open and/or close bracket token.");
    } else {
      None
    }
  }
}

/// Generates the decorators of a class or class member, which is on the same or next line
/// depending on `decorators.position`.
fn gen_decl_decorators<'a>(decorators: &[&'a Decorator<'a>], context: &mut Context<'a>) -> PrintItems<'a> {
  let Some(last_decorator) = decorators.last() else {
    return PrintItems::new(context.arena);
  };
  let program = context.program;
  // a line comment after the decorators ends the line
  let has_line_comment = last_decorator.end().trailing_comments_fast(program).any(|c| c.kind == CommentKind::Line);
  let is_same_line = !has_line_comment
    && match context.config.decorators_position {
      SameOrNextLinePosition::SameLine => true,
      SameOrNextLinePosition::NextLine => false,
      SameOrNextLinePosition::Maintain => {
        let next_token_pos = context.token_finder.get_next_token_pos_after(*last_decorator);
        last_decorator.end_line_fast(program) == next_token_pos.start_line_fast(program)
      }
    };
  let separator = if is_same_line {
    DecoratorsSeparator::SpaceOrNewLine
  } else {
    DecoratorsSeparator::NewLine
  };
  gen_decorators(decorators, separator, context)
}

/// Gets if the decorators start before the position (ex. before `export` in `@dec export class A {}`).
fn are_decorators_before(decorators: &[&Decorator], pos: SourcePos) -> bool {
  decorators.first().is_some_and(|decorator| decorator.start() < pos)
}

/// What goes between decorators and what they decorate.
#[derive(Clone, Copy, PartialEq)]
enum DecoratorsSeparator {
  Space,
  SpaceOrNewLine,
  NewLine,
}

fn gen_decorators<'a>(decorators: &[&'a Decorator<'a>], separator: DecoratorsSeparator, context: &mut Context<'a>) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  if decorators.is_empty() {
    return items;
  }

  let force_use_new_lines = !context.config.decorators_prefer_single_line
    && decorators.len() >= 2
    && node_helpers::get_use_new_lines_for_nodes(decorators[0], decorators[1], context.program);

  let separated_values_result = gen_separated_values_with_result(
    GenSeparatedValuesParams {
      nodes: decorators.iter().map(|&p| NodeOrSeparator::Node(p.into())).collect(),
      prefer_hanging: false, // would need to think about the design because prefer_hanging causes a hanging indent
      force_use_new_lines,
      blank_lines: ListBlankLines::Remove,
      separator: Separator::none(),
      single_line_options: ir_helpers::SingleLineOptions {
        space_at_start: false,
        space_at_end: separator == DecoratorsSeparator::Space,
        separator: Signal::SpaceOrNewLine.into_print_items(context.arena),
      },
      multi_line_options: ir_helpers::MultiLineOptions::same_line_no_indent(),
      force_possible_newline_at_start: false,
      node_sorter: None,
      disallow_inline_multi_line_new_line_groups: false,
    },
    context,
  );

  items.extend(separated_values_result.items);

  match separator {
    DecoratorsSeparator::Space => {
      let is_multi_line = separated_values_result.is_multi_line_condition_ref.create_resolver(context.arena);
      items.push_condition(if_true("inlineMultiLineSpace", is_multi_line, Signal::NewLine.into_print_items(context.arena)));
    }
    DecoratorsSeparator::SpaceOrNewLine => {
      let is_multi_line = separated_values_result.is_multi_line_condition_ref.create_resolver(context.arena);
      items.push_condition(if_true_or(
        "inlineMultiLineSpaceOrNewLine",
        is_multi_line,
        Signal::NewLine.into_print_items(context.arena),
        Signal::SpaceOrNewLine.into_print_items(context.arena),
      ));
    }
    DecoratorsSeparator::NewLine => items.push_signal(Signal::NewLine),
  }

  // generate the comments between the last decorator and the next token
  if let Some(last_dec) = decorators.last() {
    let next_token_pos = context.token_finder.get_next_token_pos_after(*last_dec);
    items.extend(gen_leading_comments(&next_token_pos.range(), context));
  }

  items
}

fn gen_control_flow_separator<'a>(
  next_control_flow_position: NextControlFlowPosition,
  previous_node_block: &SourceRange,
  token_text: &str,
  previous_start_ln: Option<LineNumber>,
  previous_close_brace_condition_ref: Option<ConditionReference>,
  context: &mut Context<'a>,
) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  match next_control_flow_position {
    NextControlFlowPosition::SameLine => {
      items.push_condition(if_true_or(
        "newLineOrSpace",
        context.arena.alloc_resolver(move |condition_context| {
          // newline if on the same line as the previous
          if let Some(previous_start_ln) = previous_start_ln {
            if condition_helpers::is_on_same_line(condition_context, previous_start_ln)? {
              return Some(true);
            }
          }

          // newline if the previous did not have a close brace
          if let Some(previous_close_brace_condition_ref) = previous_close_brace_condition_ref {
            if !condition_context.resolved_condition(&previous_close_brace_condition_ref)? {
              return Some(true);
            }
          }

          Some(false)
        }),
        Signal::NewLine.into_print_items(context.arena),
        " ".into_print_items(context.arena),
      ));
    }
    NextControlFlowPosition::NextLine => items.push_signal(Signal::NewLine),
    NextControlFlowPosition::Maintain => {
      let token = context.token_finder.get_first_keyword_after(previous_node_block, token_text);

      if token.is_some() && node_helpers::is_first_node_on_line(&token.unwrap().range(), context.program) {
        items.push_signal(Signal::NewLine);
      } else {
        items.push_space();
      }
    }
  }
  items
}

struct GenHeaderWithConditionalBraceBodyOptions<'a> {
  body_node: Stmt<'a>,
  generated_header: PrintItems<'a>,
  use_braces: UseBraces,
  brace_position: BracePosition,
  block_padding: BlockPadding,
  single_body_position: Option<SameOrNextLinePosition>,
  if_chain_branch: Option<IfChainBranch<'a>>,
}

struct GenHeaderWithConditionalBraceBodyResult<'a> {
  generated_node: PrintItems<'a>,
  close_brace_condition_ref: ConditionReference,
}

fn gen_header_with_conditional_brace_body<'a>(
  opts: GenHeaderWithConditionalBraceBodyOptions<'a>,
  context: &mut Context<'a>,
) -> GenHeaderWithConditionalBraceBodyResult<'a> {
  let start_header_ln = LineNumber::new("startHeader");
  let start_header_lsil = LineStartIndentLevel::new("startHeader");
  let end_header_ln = LineNumber::new("endHeader");
  let mut items = PrintItems::new(context.arena);

  items.push_info(start_header_ln);
  items.extend(gen_line_numbers_region_start(context.arena, &[end_header_ln]));
  items.push_info(start_header_lsil);
  items.extend(new_line_group(opts.generated_header));
  items.push_info(end_header_ln);
  let result = gen_conditional_brace_body(
    GenConditionalBraceBodyOptions {
      body_node: opts.body_node.into(),
      use_braces: if force_use_braces_for_stmt(opts.body_node) {
        UseBraces::Always
      } else {
        opts.use_braces
      },
      brace_position: opts.brace_position,
      block_padding: opts.block_padding,
      single_body_position: opts.single_body_position,
      if_chain_branch: opts.if_chain_branch,
      start_header_info: Some((start_header_ln, start_header_lsil)),
      end_header_info: Some(end_header_ln),
    },
    context,
  );
  items.extend(result.generated_node);

  GenHeaderWithConditionalBraceBodyResult {
    close_brace_condition_ref: result.close_brace_condition_ref,
    generated_node: items,
  }
}

fn force_use_braces_for_stmt(stmt: Stmt) -> bool {
  match stmt {
    Stmt::Block(block) => {
      if block.stmts.len() != 1 {
        true
      } else {
        force_use_braces_for_stmt(block.stmts[0])
      }
    }
    // force braces for any children where no braces could be ambiguous
    Stmt::Empty(_)
    | Stmt::DoWhile(_)
    | Stmt::For(_)
    | Stmt::ForIn(_)
    | Stmt::ForOf(_)
    | Stmt::Decl(_)
    | Stmt::If(_) // especially force for this as it may cause a bug
    | Stmt::Labeled(_)
    | Stmt::Switch(_)
    | Stmt::Try(_)
    | Stmt::While(_)
    | Stmt::With(_) => true,
    Stmt::Break(_) | Stmt::Continue(_) | Stmt::Debugger(_) | Stmt::Expr(_) | Stmt::Return(_) | Stmt::Throw(_) => false,
  }
}

struct GenConditionalBraceBodyOptions<'a> {
  body_node: Node<'a>,
  use_braces: UseBraces,
  brace_position: BracePosition,
  block_padding: BlockPadding,
  single_body_position: Option<SameOrNextLinePosition>,
  if_chain_branch: Option<IfChainBranch<'a>>,
  start_header_info: Option<(LineNumber, LineStartIndentLevel)>,
  end_header_info: Option<LineNumber>,
}

struct GenConditionalBraceBodyResult<'a> {
  generated_node: PrintItems<'a>,
  close_brace_condition_ref: ConditionReference,
}

/// What decides whether a body needs braces with `useBraces: preferNone`.
#[derive(Clone, Copy)]
struct BraceRequirement {
  /// Whether the body needs braces no matter how it's printed.
  is_forced: bool,
  /// The start and end of the header, where braces are needed when it's on multiple lines.
  header_lns: Option<(LineNumber, LineNumber)>,
  /// The start and end of the statements, where braces are needed when they're on multiple lines.
  statements_lns: (LineNumber, LineNumber),
}

impl BraceRequirement {
  fn is_required(&self, condition_context: &mut ConditionResolverContext) -> Option<bool> {
    if self.is_forced {
      return Some(true);
    }
    if let Some((start_header_ln, end_header_ln)) = self.header_lns
      && condition_helpers::is_multiple_lines(condition_context, start_header_ln, end_header_ln)?
    {
      return Some(true);
    }
    condition_helpers::is_multiple_lines(condition_context, self.statements_lns.0, self.statements_lns.1)
  }
}

fn gen_conditional_brace_body<'a>(opts: GenConditionalBraceBodyOptions<'a>, context: &mut Context<'a>) -> GenConditionalBraceBodyResult<'a> {
  // todo: reorganize...
  let start_lc = LineAndColumn::new("start");
  let end_ln = LineNumber::new("end");
  let start_header_ln = opts.start_header_info.map(|v| v.0);
  let start_header_lsil = opts.start_header_info.map(|v| v.1);
  let end_header_ln = opts.end_header_info;
  let if_chain_branch = opts.if_chain_branch;
  let start_inner_text_lc = LineAndColumn::new("startInnerText");
  let start_statements_lc = LineAndColumn::new("startStatements");
  let end_statements_lc = LineAndColumn::new("endStatements");
  let header_trailing_comments = get_header_trailing_comments(opts.body_node, context);
  let body_should_be_multi_line = get_body_should_be_multi_line(opts.body_node, &header_trailing_comments, context);
  let should_use_new_line = get_should_use_new_line(opts.body_node, body_should_be_multi_line, &opts.single_body_position, context);
  let open_brace_token = get_open_brace_token(opts.body_node, context);
  let use_braces = opts.use_braces;
  let is_body_empty_stmt = opts.body_node.kind() == NodeKind::EmptyStmt;
  let mut inner_brace_space_condition = if_true(
    "spaceCondition",
    context.arena.alloc_resolver(move |condition_context| {
      if is_body_empty_stmt {
        return Some(false);
      }
      let (start_inner_line, start_inner_column) = condition_context.resolved_line_and_column(start_inner_text_lc)?;
      let (end_stmts_line, end_stmts_column) = condition_context.resolved_line_and_column(end_statements_lc)?;
      if start_inner_line < end_stmts_line {
        return Some(false);
      }
      Some(start_inner_column < end_stmts_column)
    }),
    Signal::SpaceOrNewLine.into_print_items(context.arena),
  );
  let inner_brace_space_condition_ref = inner_brace_space_condition.create_reference();
  let force_braces = get_force_braces(opts.body_node);
  let brace_requirement = BraceRequirement {
    is_forced: use_braces == UseBraces::Always || force_braces || body_should_be_multi_line,
    header_lns: start_header_ln.zip(end_header_ln),
    statements_lns: (start_statements_lc.line, end_statements_lc.line),
  };
  if let Some(if_chain_branch) = if_chain_branch
    && !is_body_empty_stmt
  {
    if_chain_branch.set_brace_requirement(brace_requirement);
  }
  let mut open_brace_condition = if_true(
    "openBrace",
    {
      let has_open_brace_token = open_brace_token.is_some();
      context.arena.alloc_resolver(move |condition_context| {
        // never use braces for a single semi-colon on the end (ex. `for(;;);`)
        if is_body_empty_stmt {
          return Some(false);
        }

        match use_braces {
          UseBraces::WhenNotSingleLine => {
            if force_braces {
              Some(true)
            } else {
              let is_multiple_lines = condition_helpers::is_multiple_lines(condition_context, end_header_ln.unwrap_or(start_lc.line), end_ln)?;
              Some(is_multiple_lines)
            }
          }
          UseBraces::Maintain => Some(force_braces || has_open_brace_token),
          UseBraces::Always => Some(true),
          UseBraces::PreferNone => {
            if brace_requirement.is_required(condition_context)? {
              return Some(true);
            }
            match if_chain_branch {
              Some(if_chain_branch) => if_chain_branch.any_branch_requires_braces(condition_context),
              None => Some(false),
            }
          }
        }
      })
    },
    {
      let mut items = PrintItems::new(context.arena);
      items.extend(gen_brace_separator(
        GenBraceSeparatorOptions {
          brace_position: opts.brace_position,
          open_brace_token,
          start_header_lsil,
        },
        context,
      ));
      items.push_sc(sc!("{"));
      items.push_condition(inner_brace_space_condition);
      items
    },
  );
  let open_brace_condition_reevaluation = open_brace_condition.create_reevaluation();
  let open_brace_condition_ref = open_brace_condition.create_reference();
  // whether the body prints anything, where a block with only empty statements doesn't
  let body_has_content = match opts.body_node {
    Node::BlockStmt(block) => {
      block.stmts.iter().any(|stmt| stmt.kind() != NodeKind::EmptyStmt)
        || block.get_inner_range(context).start().trailing_comments_fast(context.program).next().is_some()
    }
    _ => !is_body_empty_stmt,
  };
  let mut newline_condition = if_true(
    "newLineCondition",
    context.arena.alloc_resolver(move |condition_context| {
      if is_body_empty_stmt {
        return Some(false);
      }

      if should_use_new_line {
        return Some(true);
      }
      // A body with braces needs a space or newline after the open brace. The space was resolved
      // earlier, so when it isn't there the statements go on the next line. Otherwise, after going
      // back to an earlier point, this could be resolved from where the statements ended before and
      // the statements would be right after the open brace (ex. `{if (a) {`).
      if body_has_content
        && condition_context.resolved_condition(&open_brace_condition_ref) == Some(true)
        && condition_context.resolved_condition(&inner_brace_space_condition_ref) == Some(false)
      {
        return Some(true);
      }
      let end_header_ln = condition_context.resolved_line_number(end_header_ln?)?;
      if end_header_ln < condition_context.writer_info.line_number {
        return Some(true);
      }
      let resolved_end_statements_ln = condition_context.resolved_line_number(end_statements_lc.line)?;
      Some(resolved_end_statements_ln > end_header_ln)
    }),
    Signal::NewLine.into_print_items(context.arena),
  );
  let newline_condition_ref = newline_condition.create_reference();

  // store the brace condition if ASI and the body is an expression statement
  if context.config.semicolons == Semicolons::Asi && node_helpers::is_expr_stmt_or_body_with_single_expr_stmt(opts.body_node) {
    context.store_expr_stmt_single_line_parent_brace_ref(open_brace_condition_ref);
  }

  // generate body
  let mut items = PrintItems::new(context.arena);
  items.push_line_and_column(start_lc);
  items.extend(gen_line_numbers_region_start(context.arena, &[end_ln]));
  items.push_condition(open_brace_condition);
  items.push_line_and_column(start_inner_text_lc);
  let generated_comments = gen_comment_collection(header_trailing_comments.into_iter(), None, None, context);
  if !generated_comments.is_empty() {
    items.push_signal(Signal::StartForceNoNewLines);
    items.push_space();
    items.extend(generated_comments);
    items.push_signal(Signal::FinishForceNoNewLines);
  }
  items.push_condition(newline_condition);
  // The padding is outside the statements so it doesn't affect whether they're multi-line.
  // It's only added when the braces can't be removed, as removing them would otherwise move
  // the statements to a different line after they're printed.
  let can_remove_braces = use_braces == UseBraces::PreferNone && !force_braces && !body_should_be_multi_line;
  let padding = match opts.body_node {
    _ if can_remove_braces => BlockPaddingBlankLines::default(),
    Node::BlockStmt(body_node) => get_block_padding_blank_lines(
      SourceRange::new(body_node.start(), body_node.start() + 1),
      SourceRange::new(body_node.end() - 1, body_node.end()),
      opts.block_padding,
      context,
    ),
    // braces may be added to the body, so pad it the same as when it has them
    _ if opts.block_padding == BlockPadding::Always && !is_body_empty_stmt => BlockPaddingBlankLines { start: 1, end: 1 },
    _ => BlockPaddingBlankLines::default(),
  };
  let gen_padding = |count| {
    gen_conditional_body_padding(
      context.arena,
      count,
      GenConditionalBodyPaddingConditions {
        open_brace_condition_ref,
        newline_condition_ref,
        start_statements_lc,
        end_statements_lc,
      },
    )
  };
  items.extend(gen_padding(padding.start));
  items.push_line_and_column(start_statements_lc);
  if !is_body_empty_stmt {
    items.push_condition(if_true(
      "spaceIfAtStart",
      context
        .arena
        .alloc_resolver(move |context| condition_helpers::is_at_same_position(context, start_lc)),
      Signal::SpaceOrNewLine.into_print_items(context.arena),
    ));
  }

  if let Node::BlockStmt(body_node) = opts.body_node {
    items.extend(ir_helpers::with_indent({
      let mut items = PrintItems::new(context.arena);
      // generate the remaining trailing comments inside because some of them are generated already
      // by parsing the header trailing comments
      items.extend(gen_leading_comments(&body_node.range(), context));
      let inner_range = body_node.get_inner_range(context);
      if body_node.stmts.is_empty() {
        let trailing_comments_same_line = get_trailing_comments_on_same_line(&inner_range.start().range(), context);
        items.extend(gen_comments_same_line(trailing_comments_same_line, context));
        // treat the remaining unhandled comments as statements
        items.extend(gen_comments_as_statements(
          inner_range.start().trailing_comments_fast(context.program),
          None,
          context,
        ));
      } else {
        items.extend(gen_statements(inner_range, body_node.stmts.iter().map(|x| x.into()).collect(), context));
      }
      items
    }));
  } else {
    let mut body_items = PrintItems::new(context.arena);
    let body_node_range = opts.body_node.range();
    body_items.extend(gen_node(opts.body_node, context));
    body_items.extend(gen_trailing_comments(&body_node_range, context));
    // When braces might be added, the body is first printed after the header and then again
    // on the next line. A new line group prefers putting the body on the next line instead of
    // breaking it after the header, which would otherwise stay broken when printed again.
    let can_be_on_next_line = opts.single_body_position != Some(SameOrNextLinePosition::SameLine);
    if use_braces != UseBraces::Always && can_be_on_next_line {
      body_items = new_line_group(body_items);
    }
    items.extend(ir_helpers::with_indent(body_items));
  }

  items.push_line_and_column(end_statements_lc);
  items.extend(gen_padding(padding.end));
  let mut close_brace_condition = if_true(
    "closeBrace",
    context
      .arena
      .alloc_resolver(move |condition_context| condition_context.resolved_condition(&open_brace_condition_ref)),
    {
      let mut items = PrintItems::new(context.arena);
      items.push_condition(if_true_or(
        "closeBraceNewLine",
        context.arena.alloc_resolver(move |condition_context| {
          let is_new_line = condition_context.resolved_condition(&newline_condition_ref)?;
          if !is_new_line {
            return Some(false);
          }
          let has_statement_text = condition_helpers::are_line_and_columns_not_equal(condition_context, start_statements_lc, end_statements_lc)?;
          Some(has_statement_text)
        }),
        Signal::NewLine.into_print_items(context.arena),
        if_true(
          "closeBraceSpace",
          context.arena.alloc_resolver(move |condition_context| {
            if condition_helpers::is_at_same_position(condition_context, start_inner_text_lc)? {
              return Some(false);
            }
            let had_space = condition_context.resolved_condition(&inner_brace_space_condition_ref)?;
            Some(had_space)
          }),
          " ".into_print_items(context.arena),
        )
        .into_print_items(context.arena),
      ));
      items.push_sc(sc!("}"));
      items
    },
  );
  let close_brace_condition_ref = close_brace_condition.create_reference();
  items.push_condition(close_brace_condition);
  items.push_info(end_ln);
  items.push_reevaluation(open_brace_condition_reevaluation);

  // return result
  return GenConditionalBraceBodyResult {
    generated_node: items,
    close_brace_condition_ref,
  };

  fn get_should_use_new_line<'a>(
    body_node: Node,
    body_should_be_multi_line: bool,
    single_body_position: &Option<SameOrNextLinePosition>,
    context: &mut Context<'a>,
  ) -> bool {
    if body_should_be_multi_line {
      return true;
    }
    if let Some(single_body_position) = single_body_position {
      return match single_body_position {
        SameOrNextLinePosition::Maintain => {
          get_body_stmt_start_line(body_node, context) > body_node.previous_token_fast(context.program).start_line_fast(context.program)
        }
        SameOrNextLinePosition::NextLine => true,
        SameOrNextLinePosition::SameLine => {
          if let Node::BlockStmt(block_stmt) = body_node {
            if block_stmt.stmts.len() != 1 {
              return true;
            }
            return get_body_stmt_start_line(body_node, context) > body_node.previous_token_fast(context.program).start_line_fast(context.program);
          }
          return false;
        }
      };
    } else {
      if let Node::BlockStmt(block_stmt) = body_node {
        if block_stmt.stmts.is_empty() {
          // keep the block on the same line
          return block_stmt.start_line_fast(context.program) < block_stmt.end_line_fast(context.program);
        }
      }
      return true;
    }

    fn get_body_stmt_start_line<'a>(body_node: Node, context: &mut Context<'a>) -> usize {
      if let Node::BlockStmt(body_node) = body_node {
        if let Some(first_stmt) = body_node.stmts.first() {
          return first_stmt.start_line_fast(context.program);
        }
      }
      body_node.start_line_fast(context.program)
    }
  }

  fn get_body_should_be_multi_line<'a>(body_node: Node<'a>, header_trailing_comments: &[&'a Comment], context: &mut Context<'a>) -> bool {
    if let Node::BlockStmt(body_node) = body_node {
      if body_node.stmts.len() == 1 && !has_leading_comment_on_different_line(&body_node.stmts[0].range(), header_trailing_comments, context.program) {
        return false;
      }
      if body_node.stmts.is_empty() && body_node.start_line_fast(context.program) == body_node.end_line_fast(context.program) {
        return false;
      }
      return true;
    } else {
      return has_leading_comment_on_different_line(&body_node.range(), header_trailing_comments, context.program);
    }

    fn has_leading_comment_on_different_line<'a>(node: &SourceRange, header_trailing_comments: &[&'a Comment], program: Program<'a>) -> bool {
      node_helpers::has_leading_comment_on_different_line(node, /* comments to ignore */ Some(header_trailing_comments), program)
    }
  }

  fn get_force_braces(body_node: Node) -> bool {
    if let Node::BlockStmt(body_node) = body_node {
      body_node.stmts.is_empty()
        || body_node.stmts.iter().all(|s| s.kind() == NodeKind::EmptyStmt)
        || (body_node.stmts.len() == 1 && matches!(body_node.stmts[0], Stmt::Decl(_)))
    } else {
      false
    }
  }

  fn get_header_trailing_comments<'a>(body_node: Node<'a>, context: &mut Context<'a>) -> Vec<&'a Comment> {
    let mut comments = Vec::new();
    if let Node::BlockStmt(block_stmt) = body_node {
      let comment_line = body_node.leading_comments_fast(context.program).find(|c| c.kind == CommentKind::Line);
      if let Some(comment) = comment_line {
        comments.push(comment);
        return comments;
      }

      let open_brace_token = context
        .token_finder
        .get_first_open_brace_token_within(block_stmt)
        .expect("Expected to find an open brace token.");
      let body_node_start_line = body_node.start_line_fast(context.program);
      comments.extend(
        open_brace_token
          .trailing_comments_fast(context.program)
          .take_while(|c| c.start_line_fast(context.program) == body_node_start_line && c.kind == CommentKind::Line),
      );
    } else {
      let leading_comments = body_node.leading_comments_fast(context.program);
      let last_header_token_end = context.token_finder.get_previous_token_end_before(&body_node);
      let last_header_token_end_line = last_header_token_end.end_line_fast(context.program);
      comments.extend(leading_comments.take_while(|c| c.start_line_fast(context.program) <= last_header_token_end_line && c.kind == CommentKind::Line));
    }

    comments
  }

  fn get_open_brace_token<'a>(body_node: Node<'a>, context: &mut Context<'a>) -> Option<&'a TokenAndSpan> {
    if let Node::BlockStmt(block_stmt) = body_node {
      context.token_finder.get_first_open_brace_token_within(block_stmt)
    } else {
      None
    }
  }
}

struct GenJsxWithOpeningAndClosingOptions<'a> {
  opening_element: Node<'a>,
  closing_element: Node<'a>,
  children: Vec<Node<'a>>,
}

struct GenJsxWithOpeningAndClosingResult<'a> {
  items: PrintItems<'a>,
  start_ln: LineNumber,
  end_ln: LineNumber,
}

fn gen_jsx_with_opening_and_closing<'a>(opts: GenJsxWithOpeningAndClosingOptions<'a>, context: &mut Context<'a>) -> GenJsxWithOpeningAndClosingResult<'a> {
  let force_use_multi_lines = get_force_use_multi_lines(opts.opening_element, &opts.children, context);
  let start_lc = LineAndColumn::new("start");
  let end_ln = LineNumber::new("end");
  let mut items = PrintItems::new(context.arena);
  let inner_range = SourceRange::new(opts.opening_element.end(), opts.closing_element.start());

  items.extend(gen_line_numbers_region_start(context.arena, &[end_ln]));
  items.push_line_and_column(start_lc);
  items.extend(gen_node(opts.opening_element, context));
  let children_result = gen_jsx_children(
    GenJsxChildrenOptions {
      inner_range,
      children: opts.children,
      parent_start_ln: start_lc.line,
      parent_end_ln: end_ln,
      force_use_multi_lines,
    },
    context,
  );
  items.extend(children_result.items);
  items.extend(gen_node(opts.closing_element, context));
  items.push_info(end_ln);
  if let Some(reevaluation) = children_result.new_lines_reevaluation {
    // the end line changes when the line breaks after the element, which
    // happens after the condition was evaluated with the end line on the first line
    items.push_reevaluation(reevaluation);
  }

  return GenJsxWithOpeningAndClosingResult {
    items,
    start_ln: start_lc.line,
    end_ln,
  };

  fn get_force_use_multi_lines<'a>(opening_element: Node, children: &[Node], context: &mut Context<'a>) -> bool {
    if context.config.jsx_force_new_lines_surrounding_content {
      return true;
    }

    // if any of the children are a jsx element or jsx fragment, then force multi-line
    for child in children {
      if matches!(child, Node::JSXElement(_) | Node::JSXFragment(_)) {
        return true;
      }
    }

    if context.config.jsx_element_prefer_single_line {
      false
    } else if let Some(first_child) = children.first() {
      if let Node::JSXText(first_child) = first_child {
        if first_child.text_fast(context.program).find('\n').is_some() {
          return true;
        }
      }

      node_helpers::get_use_new_lines_for_nodes(&opening_element, first_child, context.program)
    } else {
      false
    }
  }
}

struct GenJsxChildrenOptions<'a> {
  inner_range: SourceRange,
  children: Vec<Node<'a>>,
  parent_start_ln: LineNumber,
  parent_end_ln: LineNumber,
  force_use_multi_lines: bool,
}

struct GenJsxChildrenResult<'a> {
  items: PrintItems<'a>,
  new_lines_reevaluation: Option<ConditionReevaluation>,
}

/// The spaces JSX keeps between the children and the opening and closing tags.
#[derive(Clone, Copy)]
struct JsxEdgeSpaces {
  leading: bool,
  trailing: bool,
}

fn gen_jsx_children<'a>(opts: GenJsxChildrenOptions<'a>, context: &mut Context<'a>) -> GenJsxChildrenResult<'a> {
  let edge_spaces = get_jsx_edge_spaces(&opts.children, context);
  let filtered_children = get_filtered_jsx_children(opts.children, context);
  // the closing tag stays beside the opening tag when there aren't any children since a line
  // break between them is text that type checking sees as children (ex. `<C\n  a\n>\n</C>`)
  if filtered_children.is_empty() && !edge_spaces.leading {
    return GenJsxChildrenResult {
      items: PrintItems::new(context.arena),
      new_lines_reevaluation: None,
    };
  }

  // Need to generate the children here so they only get generated once.
  // Nodes need to be only generated once so that their comments don't end up in
  // the handled comments collection and the second time they won't be generated out.
  let generated_children = filtered_children
    .into_iter()
    .map(|child| {
      (child, {
        let items = gen_node(child, context);
        match child {
          Node::JSXText(_) => items,
          _ => new_line_group(items),
        }
        .into_rc_path()
      })
    })
    .collect::<Vec<_>>();
  let parent_start_ln = opts.parent_start_ln;
  let parent_end_ln = opts.parent_end_ln;

  if opts.force_use_multi_lines {
    return GenJsxChildrenResult {
      items: gen_for_new_lines(generated_children, edge_spaces, opts.inner_range, context),
      new_lines_reevaluation: None,
    };
  } else {
    // decide whether newlines should be used or not
    let mut condition = if_true_or(
      "jsxChildrenNewLinesOrNot",
      context.arena.alloc_resolver(move |condition_context| {
        // use newlines if the header is multiple lines
        if condition_context.resolved_line_number(parent_start_ln)? < condition_context.writer_info.line_number {
          return Some(true);
        }

        // use newlines if the entire jsx element is on multiple lines
        condition_helpers::is_multiple_lines(condition_context, parent_start_ln, parent_end_ln)
      }),
      gen_for_new_lines(generated_children.clone(), edge_spaces, opts.inner_range, context),
      gen_for_single_line(generated_children, edge_spaces, context),
    );
    let new_lines_reevaluation = condition.create_reevaluation();
    return GenJsxChildrenResult {
      items: condition.into_print_items(context.arena),
      new_lines_reevaluation: Some(new_lines_reevaluation),
    };
  }

  /// JSX keeps whitespace without a line break, so the whitespace between a tag
  /// and the text beside it is a space when it's on the same line.
  fn get_jsx_edge_spaces<'a>(children: &[Node<'a>], context: &Context<'a>) -> JsxEdgeSpaces {
    let leading = match children.first() {
      Some(Node::JSXText(text)) => utils::has_jsx_leading_space(text.text_fast(context.program)),
      _ => false,
    };
    let trailing = match children.last() {
      // text generated as-is already has its spaces
      Some(&child @ Node::JSXText(text)) => !is_jsx_text_generated_as_is(child, context) && utils::has_jsx_trailing_space(text.text_fast(context.program)),
      _ => false,
    };
    JsxEdgeSpaces { leading, trailing }
  }

  /// JSX children includes JSXText whitespace nodes that overly complicates things.
  /// This function will filter out those nodes along with filtering out any jsx space expression
  /// nodes that may not appear in the final output.
  fn get_filtered_jsx_children<'a>(real_children: Vec<Node<'a>>, context: &mut Context<'a>) -> Vec<Node<'a>> {
    let real_children_len = real_children.len();
    let mut children: Vec<Node<'a>> = Vec::with_capacity(real_children_len);
    let mut current_jsx_space_exprs = Vec::new();
    let mut found_non_space_child = false; // include space expressions at the start

    for child in real_children.into_iter() {
      if found_non_space_child && node_helpers::has_jsx_space_expr_text(child, context.program) {
        current_jsx_space_exprs.push(child);
        continue;
      }
      if utils::is_jsx_whitespace(child.text_fast(context.program)) {
        continue;
      }

      children.push(child);
      current_jsx_space_exprs.clear();
      found_non_space_child = true;
    }

    // include any jsx space expressions that had no regular nodes following
    children.extend(current_jsx_space_exprs);

    children
  }

  fn gen_for_new_lines<'a>(
    children: Vec<(Node<'a>, Option<PrintItemPath<'a>>)>,
    edge_spaces: JsxEdgeSpaces,
    inner_range: SourceRange,
    context: &mut Context<'a>,
  ) -> PrintItems<'a> {
    let mut items = PrintItems::new(context.arena);
    let has_children = !children.is_empty();
    let is_last_child_text = matches!(children.last(), Some((Node::JSXText(_), _)));
    // a newline after ignored text would remove the spaces at its end, so keep the closing tag beside it
    let is_closing_beside_last_child = children
      .last()
      .is_some_and(|(child, _)| is_jsx_text_generated_as_is(*child, context) && utils::has_jsx_trailing_space(child.text_fast(context.program)));
    // a space beside a newline would be removed, so the edge spaces become jsx space expressions
    let mut inner_items = PrintItems::new(context.arena);
    if edge_spaces.leading {
      inner_items.push_str_runtime_width_computed(get_jsx_space_text(1, context));
      if has_children {
        inner_items.push_signal(Signal::NewLine);
      }
    }
    inner_items.extend(gen_members(
      GenMembersOptions {
        inner_range,
        items: children.into_iter().map(|(a, b)| (a, Some(b.into_print_items(context.arena)))).collect(),
        should_use_space: Some(Box::new(|previous, next, context| has_jsx_space_between(previous, next, context.program))),
        should_use_new_line: Some(Box::new(|previous, next, context| {
          if has_jsx_space_between(previous, next, context.program) {
            false // prefer collapsing
          } else if let Node::JSXText(next) = next {
            utils::get_jsx_leading_whitespace(next.text_fast(context.program)).contains('\n')
          } else if let Node::JSXText(previous) = previous {
            utils::get_jsx_trailing_whitespace(previous.text_fast(context.program)).contains('\n')
          } else {
            true
          }
        })),
        get_forced_blank_line_count: |previous, next, context| {
          let has_blank_line = if has_jsx_space_between(previous, next, context.program) {
            false // prefer collapsing
          } else if let Node::JSXText(previous) = previous {
            utils::get_jsx_trailing_whitespace(previous.text_fast(context.program)).matches('\n').count() >= 2
          } else if let Node::JSXText(next) = next {
            utils::get_jsx_leading_whitespace(next.text_fast(context.program)).matches('\n').count() >= 2
          } else {
            node_helpers::has_separating_blank_line(&previous, &next, context.program)
          };
          // keep at most one blank line between jsx children
          Some(cap_blank_line_count(usize::from(has_blank_line), context))
        },
        separator: Separator::none(),
        is_jsx_children: true,
      },
      context,
    ));
    if edge_spaces.trailing && has_children {
      // same as a jsx space expression after the last child
      if is_last_child_text {
        inner_items.push_signal(Signal::PossibleNewLine);
      } else {
        inner_items.push_signal(Signal::NewLine);
      }
      inner_items.push_str_runtime_width_computed(get_jsx_space_text(1, context));
    }

    items.push_signal(Signal::NewLine);
    items.extend(ir_helpers::with_indent(inner_items));

    if (has_children || edge_spaces.leading) && !is_closing_beside_last_child {
      items.push_signal(Signal::NewLine);
    }

    items
  }

  fn gen_for_single_line<'a>(children: Vec<(Node<'a>, Option<PrintItemPath<'a>>)>, edge_spaces: JsxEdgeSpaces, context: &mut Context<'a>) -> PrintItems<'a> {
    let mut items = PrintItems::new(context.arena);
    // the possible newlines are outside the edge spaces so that going multi-line
    // happens at the edges, which then uses jsx space expressions for the spaces
    items.push_signal(Signal::PossibleNewLine);
    // when there are no children, the leading and trailing spaces are from the same whitespace text
    if edge_spaces.leading {
      items.push_space();
    }
    if !children.is_empty() {
      let mut previous_child = None;
      for (child, generated_child) in children.into_iter() {
        if let Some(previous_child) = previous_child {
          if has_jsx_space_between(previous_child, child, context.program) {
            items.extend(jsx_space_separator(previous_child, child, context));
          } else {
            items.push_signal(Signal::PossibleNewLine);
          }
        }

        items.extend(generated_child.into_print_items(context.arena));

        previous_child = Some(child);
      }
      if edge_spaces.trailing {
        items.push_space();
      }
      items.push_signal(Signal::PossibleNewLine);
    }
    items
  }

  /// If the node has a "JSX space expression" between or text that's only spaces between.
  fn has_jsx_space_between<'a>(previous_node: Node<'a>, next_node: Node<'a>, program: Program<'a>) -> bool {
    fn has_jsx_space_expr_between(previous_node: Node, next_node: Node, program: Program) -> bool {
      let nodes_between = node_helpers::get_siblings_between(previous_node, next_node);

      for node_between in nodes_between {
        if node_helpers::has_jsx_space_expr_text(node_between, program) {
          return true;
        }
      }

      false
    }

    node_helpers::nodes_have_only_spaces_between(previous_node, next_node, program) || has_jsx_space_expr_between(previous_node, next_node, program)
  }
}

fn jsx_space_separator<'a>(previous_node: Node<'a>, current_node: Node<'a>, context: &Context<'a>) -> PrintItems<'a> {
  return if is_jsx_text_generated_as_is(previous_node, context) || is_jsx_text_generated_as_is(current_node, context) {
    // the spaces are in the text
    PrintItems::new(context.arena)
  } else if node_should_force_newline_if_multi_line(previous_node) || node_should_force_newline_if_multi_line(current_node) {
    jsx_force_space_with_newline_if_either_node_multi_line(previous_node, current_node, context)
  } else {
    jsx_space_or_newline_or_expr_space(previous_node, current_node, context)
  };

  fn node_should_force_newline_if_multi_line(node: Node) -> bool {
    matches!(node, Node::JSXElement(_) | Node::JSXFragment(_))
  }

  fn get_node_ln_range<'a>(node: Node<'a>, context: &Context<'a>) -> Option<(LineNumber, LineNumber)> {
    if node_should_force_newline_if_multi_line(node) {
      context.get_ln_range_for_node(&node)
    } else {
      None
    }
  }

  fn jsx_force_space_with_newline_if_either_node_multi_line<'a>(previous_node: Node<'a>, current_node: Node<'a>, context: &Context<'a>) -> PrintItems<'a> {
    let previous_node_ln_range = get_node_ln_range(previous_node, context);
    let current_node_ln_range = get_node_ln_range(current_node, context);
    let spaces_between_count = node_helpers::count_spaces_between_jsx_children(previous_node, current_node, context.program);
    let jsx_space_expr_text = get_jsx_space_text(spaces_between_count, context);
    if_true_or(
      "jsxIsLastChildMultiLine",
      context.arena.alloc_resolver(move |condition_context| {
        if let Some((start_ln, end_ln)) = previous_node_ln_range {
          let result = condition_helpers::is_multiple_lines(condition_context, start_ln, end_ln)?;
          if result {
            return Some(true);
          }
        }
        if let Some((start_ln, end_ln)) = current_node_ln_range {
          let result = condition_helpers::is_multiple_lines(condition_context, start_ln, end_ln)?;
          if result {
            return Some(true);
          }
        }

        Some(false)
      }),
      {
        let mut items = PrintItems::new(context.arena);
        items.push_signal(Signal::PossibleNewLine);
        items.push_str_runtime_width_computed(jsx_space_expr_text);
        items.push_signal(Signal::NewLine);
        items
      },
      {
        let mut items = PrintItems::new(context.arena);
        if spaces_between_count > 1 {
          items.push_signal(Signal::PossibleNewLine);
          items.push_str_runtime_width_computed(jsx_space_expr_text);
          items.push_signal(Signal::PossibleNewLine);
        } else {
          items.extend(jsx_space_or_newline_or_expr_space(previous_node, current_node, context));
        }
        items
      },
    )
    .into_print_items(context.arena)
  }

  fn jsx_space_or_newline_or_expr_space<'a>(previous_node: Node<'a>, current_node: Node<'a>, context: &Context<'a>) -> PrintItems<'a> {
    let spaces_between_count = node_helpers::count_spaces_between_jsx_children(previous_node, current_node, context.program);
    let mut items = PrintItems::new(context.arena);

    if spaces_between_count > 1 {
      items.push_signal(Signal::PossibleNewLine);
      items.push_str_runtime_width_computed(get_jsx_space_text(spaces_between_count, context));
      items.push_signal(Signal::PossibleNewLine);
      return items;
    }

    let start_line = LineNumber::new("jsxSpaceStartLine");
    let end_line = LineNumber::new("jsxSpaceEndLine");
    items.push_info(start_line);
    items.extend(gen_line_numbers_region_start(context.arena, &[end_line]));

    let mut condition = if_true_or(
      "jsxSpaceOrNewLineIsMultipleLines",
      context.arena.alloc_resolver(move |context| {
        let start_line = context.resolved_line_number(start_line)?;
        let end_line = context.resolved_line_number(end_line)?;
        Some(start_line < end_line)
      }),
      {
        let mut items = PrintItems::new(context.arena);
        items.push_signal(Signal::PossibleNewLine);
        items.push_str_runtime_width_computed(get_jsx_space_text(1, context));
        items.push_signal(Signal::NewLine);
        items
      },
      Signal::SpaceOrNewLine.into_print_items(context.arena),
    );
    let condition_reevaluation = condition.create_reevaluation();

    items.push_condition(condition);
    items.push_info(end_line);
    items.push_reevaluation(condition_reevaluation);
    items
  }
}

fn get_jsx_space_text<'a>(spaces_between_count: usize, context: &Context<'a>) -> &'a str {
  let is_double_quote = matches!(context.config.quote_style, QuoteStyle::PreferDouble | QuoteStyle::AlwaysDouble);
  match (spaces_between_count, is_double_quote) {
    (1, true) => "{\" \"}",
    (1, false) => "{' '}",
    _ => context.alloc_str(&format!(
      "{{{}{}{}}}",
      get_quote_char(context),
      " ".repeat(spaces_between_count),
      get_quote_char(context)
    )),
  }
}

fn get_quote_char<'a>(context: &Context<'a>) -> String {
  match context.config.quote_style {
    QuoteStyle::PreferDouble | QuoteStyle::AlwaysDouble => "\"".to_string(),
    QuoteStyle::PreferSingle | QuoteStyle::AlwaysSingle => "'".to_string(),
  }
}

#[inline]
fn gen_assignment<'a>(expr: Node<'a>, op: &'static StringContainer<'static>, context: &mut Context<'a>) -> PrintItems<'a> {
  gen_assignment_op_to(expr, op.text, op, context)
}

#[inline]
fn gen_assignment_op_to<'a>(expr: Node<'a>, _op: &'static str, op_to: &'static StringContainer<'static>, context: &mut Context<'a>) -> PrintItems<'a> {
  let op_token = context.token_finder.get_previous_token(&expr);
  #[cfg(debug_assertions)]
  assert_has_op(_op, op_token, context);

  gen_assignment_like_with_token(expr, op_to, op_token, context)
}

fn gen_assignment_like_with_token<'a>(
  expr: Node<'a>,
  op: &'static StringContainer<'static>,
  op_token: Option<&TokenAndSpan>,
  context: &mut Context<'a>,
) -> PrintItems<'a> {
  let use_new_line_group = get_use_new_line_group(expr);
  let mut items = PrintItems::new(context.arena);

  if op.text != ":" {
    items.push_space();
  }
  items.push_sc(op);

  let op_end = op_token
    .map(|x| x.end())
    .unwrap_or_else(|| context.token_finder.get_previous_token_end_before(&expr));
  let op_trailing_comments = gen_comments_between_lines_indented(op_end, context);
  let had_op_trailing_comments = !op_trailing_comments.is_empty();
  items.extend(op_trailing_comments);

  let generated_assignment = {
    let mut items = PrintItems::new(context.arena);
    let mut reevaluation = None;
    if !had_op_trailing_comments {
      let start_ln = LineNumber::new("assignmentStart");
      let paren_end_ln = get_paren_with_kept_line_breaks(expr, context.config).map(|paren_start| {
        let end_ln = LineNumber::new("assignmentParenEnd");
        context.assignment_paren_end_ln = Some((paren_start, end_ln));
        end_ln
      });
      let curried_arrow_end_ln = get_curried_arrow_start(expr).map(|arrow_start| {
        let end_ln = LineNumber::new("assignmentCurriedArrowEnd");
        context.assignment_curried_arrow_end_ln = Some((arrow_start, end_ln));
        end_ln
      });
      let indent_width = context.config.indent_width as u32;
      let mut condition = if_true_or(
        "possibleNewLineIfAboveWidth",
        context.arena.alloc_resolver(move |condition_context| {
          let writer_info = &condition_context.writer_info;
          if writer_info.column_number <= writer_info.line_start_column_number() + indent_width {
            return Some(false);
          }
          // The line breaks in the parenthesized expression are kept when formatting again, so
          // don't move it to the next line when it doesn't fit on one line there anyway.
          if let Some(paren_end_ln) = paren_end_ln {
            let start_line = condition_context.resolved_line_number(start_ln);
            let paren_end_line = condition_context.resolved_line_number(paren_end_ln);
            if let (Some(start_line), Some(paren_end_line)) = (start_line, paren_end_line) {
              if paren_end_line > start_line {
                return Some(false);
              }
            }
          }
          Some(true)
        }),
        {
          let mut items = PrintItems::new(context.arena);
          items.push_signal(Signal::SpaceIfNotTrailing);
          if context.config.variable_statement_prefer_single_line {
              items.push_signal(Signal::PossibleNewLine);
          }
          items
        },
        Signal::SpaceIfNotTrailing.into_print_items(context.arena),
      );
      if paren_end_ln.is_some() {
        reevaluation = Some(condition.create_reevaluation());
      }
      if let Some(curried_arrow_end_ln) = curried_arrow_end_ln {
        // keep the arrows of a multi-line curried arrow function indented on the lines after the operator
        items.push_condition(if_true_or(
          "newLineIfMultiLineCurriedArrow",
          context
            .arena
            .alloc_resolver(move |condition_context| condition_helpers::is_multiple_lines(condition_context, start_ln, curried_arrow_end_ln)),
          Signal::NewLine.into_print_items(context.arena),
          {
            let mut items = PrintItems::new(context.arena);
            items.push_condition(condition);
            items
          },
        ));
      } else {
        items.push_condition(condition);
      }
      items.push_info(start_ln);
    }
    // set back after because an assignment can be within the header of an assigned arrow function (ex. `(a = b) => [c]`)
    let arrow_array_body_start = get_arrow_array_body_with_kept_line_breaks(expr, context.config);
    let previous_arrow_array_body_start = std::mem::replace(&mut context.assignment_arrow_array_body_start, arrow_array_body_start);
    let assignment = gen_node(expr, context);
    context.assignment_arrow_array_body_start = previous_arrow_array_body_start;
    let assignment = if had_op_trailing_comments {
      assignment
    } else {
      conditions::indent_if_start_of_line(assignment).into_print_items(context.arena)
    };
    let assignment = if use_new_line_group { new_line_group(assignment) } else { assignment };
    items.extend(assignment);
    if let Some(reevaluation) = reevaluation {
      items.push_reevaluation(reevaluation);
    }
    items
  }
  .into_rc_path();

  items.push_condition(if_true_or(
    "indentIfStartOfLineIndentedOrTokenHadTrailingLineComment",
    if had_op_trailing_comments {
      condition_resolvers::true_resolver()
    } else {
      condition_resolvers::is_start_of_line_indented()
    },
    with_indent(generated_assignment.into_print_items(context.arena)),
    generated_assignment.into_print_items(context.arena),
  ));

  return items;

  fn get_use_new_line_group(expr: Node) -> bool {
    matches!(expr, Node::MemberExpr(_))
  }

  fn get_curried_arrow_start(expr: Node) -> Option<SourcePos> {
    match expr {
      Node::ArrowExpr(arrow) if matches!(arrow.body, ArrowFunctionBody::Expr(Expr::Arrow(_))) => Some(arrow.start()),
      _ => None,
    }
  }

  /// Gets the start of the parenthesized expression or type at the start of the right side when it has
  /// one that keeps its line breaks (ex. `(a ? b : c) as T`, `!!(a && b)`, or `<(A | B)>value`).
  fn get_paren_with_kept_line_breaks<'a>(expr: Node<'a>, config: &Configuration) -> Option<SourcePos> {
    let mut node = expr;
    loop {
      node = match node {
        Node::TsAsExpr(expr) => expr.expr.into(),
        Node::TsSatisfiesExpr(expr) => expr.expr.into(),
        Node::TsNonNullExpr(expr) => expr.expr.into(),
        Node::MemberExpr(expr) => expr.obj.into(),
        Node::UnaryExpr(expr) => expr.arg.into(),
        Node::AwaitExpr(expr) => expr.arg.into(),
        Node::ParenExpr(paren) => {
          let keeps_line_breaks = match paren.expr {
            Expr::Cond(_) => !config.conditional_expression_prefer_single_line,
            Expr::Bin(_) => !config.binary_expression_prefer_single_line,
            _ => false,
          };
          return keeps_line_breaks.then_some(paren.start());
        }
        // ex. `<(A | B)>value`
        Node::TsTypeAssertion(expr) => {
          let TsType::TsParenthesizedType(paren) = expr.type_ann else {
            return None;
          };
          let keeps_line_breaks = matches!(paren.type_ann, TsType::TsUnionOrIntersectionType(_)) && !config.union_and_intersection_type_prefer_single_line;
          return keeps_line_breaks.then_some(paren.start());
        }
        _ => return None,
      };
    }
  }

  /// Gets the start of the array that's the body of the arrow function on the right side when it
  /// has one that keeps its line breaks (ex. `() => [a, b]` or `a => b => [c, d]`).
  fn get_arrow_array_body_with_kept_line_breaks<'a>(expr: Node<'a>, config: &Configuration) -> Option<SourcePos> {
    let Node::ArrowExpr(mut arrow) = expr else {
      return None;
    };
    loop {
      match arrow.body {
        ArrowFunctionBody::Expr(Expr::Arrow(inner_arrow)) => arrow = inner_arrow,
        ArrowFunctionBody::Expr(Expr::Array(array)) => {
          let keeps_line_breaks = !config.array_expression_prefer_single_line && !get_array_expr_prefer_hanging(array, config);
          return keeps_line_breaks.then_some(array.start());
        }
        _ => return None,
      }
    }
  }
}

struct GenBlockOptions<'a> {
  range: Option<SourceRange>,
  children: Vec<Node<'a>>,
  block_padding: BlockPadding,
  keep_blank_lines_before_close_token_comments: bool,
}

fn gen_block<'a>(
  gen_inner: impl FnOnce(Vec<Node<'a>>, &mut Context<'a>) -> PrintItems<'a>,
  opts: GenBlockOptions<'a>,
  context: &mut Context<'a>,
) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  let skip_indent = context.skip_iife_body_indent;
  context.skip_iife_body_indent = false;
  let before_open_token_ln = LineNumber::new("after_open_token_info");
  let first_member_range = opts.children.first().map(|x| x.range());
  let range = opts.range;
  let padding = match range {
    Some(range) => get_block_padding_blank_lines(
      SourceRange::new(range.start, range.start + 1),
      SourceRange::new(range.end - 1, range.end),
      opts.block_padding,
      context,
    ),
    None => BlockPaddingBlankLines::default(),
  };
  items.push_info(before_open_token_ln);
  items.extend(gen_surrounded_by_tokens(
    |context| {
      let mut items = PrintItems::new(context.arena);
      let start_inner_lc = LineAndColumn::new("startStatements");
      let end_inner_lc = LineAndColumn::new("endStatements");
      let is_tokens_same_line_and_empty = if let Some(range) = &range {
        range.start_line_fast(context.program) == range.end_line_fast(context.program) && opts.children.is_empty()
      } else {
        true
      };
      if !is_tokens_same_line_and_empty {
        items.push_signal(Signal::NewLine);
        items.extend(gen_blank_lines_if_has_content(context.arena, padding.start, start_inner_lc, end_inner_lc));
      }
      items.push_line_and_column(start_inner_lc);
      let inner = gen_inner(opts.children, context);
      items.extend(if skip_indent { inner } else { ir_helpers::with_indent(inner) });
      items.push_line_and_column(end_inner_lc);

      if is_tokens_same_line_and_empty {
        items.push_condition(if_true(
          "newLineIfDifferentLine",
          context
            .arena
            .alloc_resolver(move |context| condition_helpers::is_on_different_line(context, before_open_token_ln)),
          Signal::NewLine.into_print_items(context.arena),
        ));
      } else {
        items.push_condition(if_false(
          "endNewline",
          context
            .arena
            .alloc_resolver(move |context| condition_helpers::are_line_and_columns_equal(context, start_inner_lc, end_inner_lc)),
          Signal::NewLine.into_print_items(context.arena),
        ));
        items.extend(gen_blank_lines_if_has_content(context.arena, padding.end, start_inner_lc, end_inner_lc));
      }
      items
    },
    |_| None,
    GenSurroundedByTokensOptions {
      open_token: sc!("{"),
      close_token: sc!("}"),
      range,
      first_member: first_member_range,
      prefer_single_line_when_empty: false,
      allow_open_token_trailing_comments: true,
      single_line_space_around: false,
      comments_only_padding: padding,
      keep_blank_lines_before_close_token_comments: opts.keep_blank_lines_before_close_token_comments,
    },
    context,
  ));
  items
}

struct GenSurroundedByTokensOptions {
  open_token: &'static StringContainer<'static>,
  close_token: &'static StringContainer<'static>,
  /// When `None`, means the tokens are missing
  range: Option<SourceRange>,
  first_member: Option<SourceRange>,
  prefer_single_line_when_empty: bool,
  allow_open_token_trailing_comments: bool,
  single_line_space_around: bool,
  /// The blank lines to keep around the comments when there are only comments between the tokens.
  comments_only_padding: BlockPaddingBlankLines,
  /// Whether to keep the blank lines before the comments on their own lines before the close
  /// token, which is for the lists (ex. the comments after the last value's comma).
  keep_blank_lines_before_close_token_comments: bool,
}

fn gen_surrounded_by_tokens<'a>(
  gen_inner: impl FnOnce(&mut Context<'a>) -> PrintItems<'a>,
  custom_close_token: impl FnOnce(&mut Context<'a>) -> Option<PrintItems<'a>>,
  opts: GenSurroundedByTokensOptions,
  context: &mut Context<'a>,
) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  if let Some(range) = opts.range {
    let open_token_end = range.start() + opts.open_token.text.len();
    let close_token_start = range.end() - opts.close_token.text.len();

    // assert the tokens are in the place the caller says they are
    #[cfg(debug_assertions)]
    context.assert_text(SourceRange::new(range.start, open_token_end.start()), opts.open_token.text);
    #[cfg(debug_assertions)]
    context.assert_text(SourceRange::new(close_token_start.start(), range.end), opts.close_token.text);

    // generate
    let open_token_start_line = open_token_end.start_line_fast(context.program);
    let is_single_line;

    items.extend(gen_leading_comments(&range, context));
    items.push_sc(opts.open_token);
    if let Some(first_member) = opts.first_member {
      let first_member_start_line = first_member.start_line_fast(context.program);
      is_single_line = open_token_start_line == first_member_start_line;

      if is_single_line && opts.single_line_space_around {
        // no space when the inner text starts on the next line
        items.push_signal(Signal::SpaceIfNotTrailing);
      }

      if opts.allow_open_token_trailing_comments && !is_single_line {
        items.extend(gen_first_line_trailing_comment(
          open_token_start_line,
          open_token_end.trailing_comments_fast(context.program),
          context,
        ));
      }
      items.extend(gen_inner(context));

      let before_trailing_comments_lc = LineAndColumn::new("beforeTrailingComments");
      items.push_line_and_column(before_trailing_comments_lc);
      items.extend(with_indent(gen_trailing_comments_as_statements(&open_token_end.range(), context)));
      if opts.keep_blank_lines_before_close_token_comments {
        items.extend(gen_blank_lines_before_close_token_comments(close_token_start, context));
      }
      items.extend(with_indent(gen_comments_as_statements(
        close_token_start.leading_comments_fast(context.program),
        None,
        context,
      )));
      items.push_condition(if_true(
        "newLineIfHasCommentsAndNotStartOfNewLine",
        context.arena.alloc_resolver(move |context| {
          let had_comments = !condition_helpers::is_at_same_position(context, before_trailing_comments_lc)?;
          Some(had_comments && !context.writer_info.is_start_of_line())
        }),
        Signal::NewLine.into_print_items(context.arena),
      ));
    } else {
      let comments = open_token_end.trailing_comments_fast(context.program);
      // the padding goes on its own lines, so a block with only comments is multi-line when padded
      is_single_line = open_token_start_line == close_token_start.start_line_fast(context.program) && opts.comments_only_padding.is_empty();

      if is_single_line && opts.single_line_space_around {
        // no space when the inner text starts on the next line
        items.push_signal(Signal::SpaceIfNotTrailing);
      }

      if !comments.is_empty() {
        // generate the trailing comment on the first line only if multi-line and if a comment line
        if !is_single_line {
          items.extend(gen_first_line_trailing_comment(open_token_start_line, comments.clone(), context));
        }

        // generate the comments
        if comments.clone().any(|c| !context.has_handled_comment(c)) {
          if is_single_line {
            let indent_width = context.config.indent_width;
            let arena = context.arena;
            let max_blank_lines = context.config.max_blank_lines;
            items.extend(
              ir_helpers::gen_separated_values(
                |_| {
                  let mut generated_comments = BumpVec::with_capacity_in(comments.size_hint().0, arena.bump());
                  for c in comments {
                    let start_line = c.start_line_fast(context.program);
                    let end_line = c.end_line_fast(context.program);
                    if let Some(items) = gen_comment(c, context) {
                      generated_comments.push(ir_helpers::GeneratedValue {
                        items,
                        lines_span: Some(ir_helpers::LinesSpan { start_line, end_line }),
                        allow_inline_multi_line: false,
                        allow_inline_single_line: false,
                        is_known_multi_line: false,
                      });
                    }
                  }
                  generated_comments
                },
                ir_helpers::GenSeparatedValuesOptions {
                  prefer_hanging: false,
                  force_use_new_lines: false,
                  max_blank_lines,
                  indent_width,
                  single_line_options: SingleLineOptions {
                    space_at_start: opts.single_line_space_around,
                    space_at_end: opts.single_line_space_around,
                    separator: Signal::SpaceOrNewLine.into_print_items(arena),
                  },
                  multi_line_options: ir_helpers::MultiLineOptions::surround_newlines_indented(),
                  force_possible_newline_at_start: false,
                },
              )
              .items,
            );
          } else {
            items.push_signal(Signal::NewLine);
            push_blank_lines(&mut items, opts.comments_only_padding.start);
            items.extend(with_indent(gen_comments_as_statements(comments, None, context)));
            items.push_signal(Signal::NewLine);
            push_blank_lines(&mut items, opts.comments_only_padding.end);
          }
        }
      } else if !is_single_line && !opts.prefer_single_line_when_empty {
        items.push_signal(Signal::NewLine);
      }
    }

    if is_single_line && opts.single_line_space_around {
      // no space when the close token starts the line
      items.push_condition(if_false(
        "spaceIfNotStartOfLine",
        condition_resolvers::is_start_of_line(),
        Signal::SpaceIfNotTrailing.into_print_items(context.arena),
      ));
    }
  } else {
    // todo: have a warning here when this happens
    items.push_sc(opts.open_token);
    items.extend(gen_inner(context));
  }

  if let Some(generated_close_token) = (custom_close_token)(context) {
    items.extend(generated_close_token);
  } else {
    items.push_sc(opts.close_token);
  }

  return items;

  fn gen_first_line_trailing_comment<'a>(open_token_start_line: usize, comments: CommentsIterator<'a>, context: &mut Context<'a>) -> PrintItems<'a> {
    let mut items = PrintItems::new(context.arena);
    let first_comment = comments.into_iter().next();
    if let Some(first_comment) = first_comment {
      if first_comment.kind == CommentKind::Line && first_comment.start_line_fast(context.program) == open_token_start_line {
        if let Some(generated_comment) = gen_comment(first_comment, context) {
          items.push_signal(Signal::StartForceNoNewLines);
          items.push_space();
          items.extend(generated_comment);
          items.push_signal(Signal::FinishForceNoNewLines);
        }
      }
    }
    items
  }

  /// Generates the blank lines to keep before the comments on their own lines before the close
  /// token (ex. `// c` in `{\n  a,\n\n  // c\n}`), the same as after the last member of a block.
  fn gen_blank_lines_before_close_token_comments<'a>(close_token_start: SourcePos, context: &mut Context<'a>) -> PrintItems<'a> {
    let program = context.program;
    let mut items = PrintItems::new(context.arena);
    let first_comment = close_token_start.leading_comments_fast(program).find(|c| !context.has_handled_comment(c));
    let (Some(first_comment), Some(previous_token)) = (first_comment, close_token_start.range().previous_token_fast(program)) else {
      return items;
    };
    // the comments before the first comment were already generated after the previous token
    let previous_end_line = previous_token
      .end()
      .trailing_comments_fast(program)
      .chain(close_token_start.leading_comments_fast(program))
      .filter(|c| c.end() <= first_comment.start())
      .map(|c| c.end_line_fast(program))
      .fold(previous_token.end_line_fast(program), usize::max);
    let blank_line_count = cap_blank_line_count(first_comment.start_line_fast(program).saturating_sub(previous_end_line + 1), context);
    if blank_line_count > 0 {
      let mut blank_lines = PrintItems::new(context.arena);
      push_blank_lines(&mut blank_lines, blank_line_count);
      // only when multi-line, since the comments are otherwise on the line of the last member
      items.push_condition(if_true(
        "blankLinesBeforeCloseTokenComments",
        condition_resolvers::is_start_of_line(),
        blank_lines,
      ));
    }
    items
  }
}

#[cfg(debug_assertions)]
fn assert_has_op<'a>(op: &str, op_token: Option<&TokenAndSpan>, context: &mut Context<'a>) {
  if let Some(op_token) = op_token {
    context.assert_text(SourceRange::new(op_token.start(), op_token.end()), op);
  } else {
    panic!("Debug panic! Expected to have op token: {op}");
  }
}

fn use_new_line_group_for_arrow_body<'a>(arrow_expr: &'a ArrowExpr<'a>, context: &Context<'a>) -> bool {
  match &arrow_expr.body {
    ArrowFunctionBody::Expr(expr) => match expr {
      Expr::Paren(paren) => match paren.expr {
        Expr::Object(_) => false,
        _ => !is_jsx_paren_expr_handled_node(paren.expr.into(), context),
      },
      // The array keeps its line breaks, which keeps the arrow function on the line of the assignment's operator
      // when formatting again. So it's broken up instead of moving the arrow function to the next line first.
      Expr::Array(array) => context.assignment_arrow_array_body_start != Some(array.start()),
      _ => !is_jsx_paren_expr_handled_node(expr.into(), context),
    },
    _ => true,
  }
}

/// Gets if the arrow function is the last of more than one call argument and its body breaks inside
/// its parens, which keeps the arguments on the call's line (ex. `call(a, () => (\n  <div />\n))`).
fn is_hugged_last_arg_arrow<'a>(arrow_expr: &'a ArrowExpr<'a>, context: &Context<'a>) -> bool {
  let Some(expr_or_spread) = arrow_expr.parent().to::<ExprOrSpread>() else {
    return false;
  };
  let args = match expr_or_spread.parent() {
    Node::CallExpr(call_expr) => call_expr.args,
    Node::OptCall(opt_call) => opt_call.args,
    Node::NewExpr(new_expr) => match new_expr.args {
      Some(args) => args,
      None => return false,
    },
    _ => return false,
  };
  // hanging arguments keep going on the next line instead
  context.config.arguments_prefer_hanging != PreferHanging::Always
    && args.len() > 1
    && expr_or_spread.spread().is_none()
    && args.last().is_some_and(|last_arg| last_arg.start() == expr_or_spread.start())
    // functions side by side read better on separate lines (ex. `call(\n  (a) => b,\n  (c) => ({ d }),\n)`)
    && !matches!(args[args.len() - 2].expr, Expr::Arrow(_) | Expr::Fn(_))
    && !use_new_line_group_for_arrow_body(arrow_expr, context)
}

/// Prevents a condition from reading a line number that's resolved later in the output with
/// the value from an earlier printing at a different position. The printer doesn't clear
/// resolved infos when it goes back and prints something again, so a stale end line could
/// make a condition think its node is multi-line, which then makes it multi-line.
///
/// Keeps the line numbers resolved after this correct when the printer comes back here
/// at a different position (see `InfoRegion`).
fn gen_line_numbers_region_start<'a>(arena: &'a Arena, line_numbers: &[LineNumber]) -> PrintItems<'a> {
  let region = ir_helpers::InfoRegion::new(arena);
  for line_number in line_numbers {
    region.add(*line_number);
  }
  region.gen_start(arena)
}

/// The line of the last item of a member expression, which `isMultipleLines` conditions
/// compare with the line the member expression starts on.
///
/// The printer keeps resolved infos when it goes back to an earlier point, so when the
/// member expression is printed again at a different position, this line is from where it
/// was printed before. If it was on a later line, the stale value would keep the member
/// expression broken, which then keeps it on a later line, so it needs to be worked out
/// again. If it was on the same line, the member expression fit there and the line width
/// breaks it if it no longer does, so it can be moved instead, which avoids printing
/// member expressions nested in it again each time.
#[derive(Clone, Copy)]
struct LastItemLine<'a> {
  line_number: LineNumber,
  start: &'a Cell<Option<(u32, u32)>>,
  /// The column numbers where it started on the same line as its last item.
  single_line_columns: &'a RefCell<BumpVec<'a, u32>>,
  /// The resolved line number, without looking ahead to it.
  resolved: &'a Cell<Option<u32>>,
}

impl<'a> LastItemLine<'a> {
  fn new(line_number: LineNumber, arena: &'a Arena) -> Self {
    Self {
      line_number,
      start: arena.bump().alloc(Cell::new(None)),
      single_line_columns: arena.bump().alloc(RefCell::new(BumpVec::new_in(arena.bump()))),
      resolved: arena.bump().alloc(Cell::new(None)),
    }
  }

  /// Generates the items for the start of the member expression.
  fn gen_start(self, arena: &'a Arena) -> PrintItems<'a> {
    actions::action(arena, "memberExprLastItemLineStart", move |context| {
      let start = (context.writer_info.line_number, context.writer_info.column_number);
      let last_start = self.start.replace(Some(start));
      if last_start.is_none() || last_start == Some(start) {
        return;
      }
      let Some(resolved) = self.resolved.get() else {
        return;
      };
      if self.single_line_columns.borrow().contains(&start.1) {
        context.shift_line_number(self.line_number, start.0 as isize - resolved as isize);
        self.resolved.set(Some(start.0));
      } else {
        context.clear_info(self.line_number);
        self.resolved.set(None);
      }
    })
  }

  /// Generates the items for right after the line number is resolved.
  fn gen_resolved(self, arena: &'a Arena) -> PrintItems<'a> {
    actions::action(arena, "memberExprLastItemLineResolved", move |context| {
      let Some((start_line, start_column)) = self.start.get() else {
        return;
      };
      let line_number = context.writer_info.line_number;
      self.resolved.set(Some(line_number));
      let mut single_line_columns = self.single_line_columns.borrow_mut();
      let index = single_line_columns.iter().position(|column| *column == start_column);
      match (line_number == start_line, index) {
        (true, None) => single_line_columns.push(start_column),
        (false, Some(index)) => {
          single_line_columns.swap_remove(index);
        }
        _ => {}
      }
    })
  }
}

/// Gets the parameters of a function, which starts with its `this` parameter.
fn get_function_params<'a>(function: &Function<'a>, context: &Context<'a>) -> BumpVec<'a, Node<'a>> {
  let mut params = BumpVec::with_capacity_in(function.params.len() + 1, context.arena.bump());
  if let Some(this_param) = function.this_param {
    params.push(this_param.into());
  }
  params.extend(function.params.iter().map(|&param| Node::from(param)));
  params
}

fn surround_with_parens<'a>(items: PrintItems<'a>) -> PrintItems<'a> {
  let mut new_items = PrintItems::new(items.arena());
  new_items.push_sc(sc!("("));
  new_items.extend(items);
  new_items.push_sc(sc!(")"));
  new_items
}

fn surround_with_spaces<'a>(items: PrintItems<'a>) -> PrintItems<'a> {
  let mut new_items = PrintItems::new(items.arena());
  new_items.push_space();
  new_items.extend(items);
  new_items.push_space();
  new_items
}

fn assign_op_sc(assign_op: AssignOp) -> &'static StringContainer<'static> {
  use AssignOp::*;
  let sc = match assign_op {
    Assign => sc!("="),
    AddAssign => sc!("+="),
    SubAssign => sc!("-="),
    MulAssign => sc!("*="),
    DivAssign => sc!("/="),
    ModAssign => sc!("%="),
    LShiftAssign => sc!("<<="),
    RShiftAssign => sc!(">>="),
    ZeroFillRShiftAssign => sc!(">>>="),
    BitOrAssign => sc!("|="),
    BitXorAssign => sc!("^="),
    BitAndAssign => sc!("&="),
    ExpAssign => sc!("**="),
    AndAssign => sc!("&&="),
    OrAssign => sc!("||="),
    NullishAssign => sc!("??="),
  };
  if cfg!(debug_assertions) {
    assert_eq!(sc.text, assign_op.as_str());
  }
  sc
}

fn binary_op_sc(binary_op: BinaryOp) -> &'static StringContainer<'static> {
  use BinaryOp::*;
  let sc = match binary_op {
    EqEq => sc!("=="),
    NotEq => sc!("!="),
    EqEqEq => sc!("==="),
    NotEqEq => sc!("!=="),
    Lt => sc!("<"),
    LtEq => sc!("<="),
    Gt => sc!(">"),
    GtEq => sc!(">="),
    LShift => sc!("<<"),
    RShift => sc!(">>"),
    ZeroFillRShift => sc!(">>>"),
    Add => sc!("+"),
    Sub => sc!("-"),
    Mul => sc!("*"),
    Div => sc!("/"),
    Mod => sc!("%"),
    BitOr => sc!("|"),
    BitXor => sc!("^"),
    BitAnd => sc!("&"),
    LogicalOr => sc!("||"),
    LogicalAnd => sc!("&&"),
    In => sc!("in"),
    InstanceOf => sc!("instanceof"),
    Exp => sc!("**"),
    NullishCoalescing => sc!("??"),
  };
  if cfg!(debug_assertions) {
    assert_eq!(sc.text, binary_op.as_str());
  }
  sc
}

/* is/has functions */

fn is_arrow_function_with_expr_body(node: Node) -> bool {
  match node {
    Node::ExprOrSpread(expr_or_spread) => match expr_or_spread.expr {
      Expr::Arrow(arrow) => matches!(&arrow.body, ArrowFunctionBody::Expr(_)),
      _ => false,
    },
    _ => false,
  }
}

fn allows_inline_multi_line<'a>(node: Node<'a>, context: &Context<'a>, has_siblings: bool) -> bool {
  return match node {
    Node::Param(param) => allows_inline_multi_line(param.pat.into(), context, has_siblings),
    Node::TsAsExpr(as_expr) => {
      allows_inline_multi_line(as_expr.expr.into(), context, has_siblings)
        && match as_expr.type_ann {
          TsType::TsTypeRef(_) | TsType::TsKeywordType(_) => true,
          _ => allows_inline_multi_line(as_expr.type_ann.into(), context, has_siblings),
        }
    }
    Node::FnExpr(_)
    | Node::ArrowExpr(_)
    | Node::ObjectLit(_)
    | Node::ArrayLit(_)
    | Node::ObjectPat(_)
    | Node::ArrayPat(_)
    | Node::TsTypeLit(_)
    | Node::TsTupleType(_)
    | Node::TsArrayType(_) => true,
    Node::ExprOrSpread(node) => allows_inline_multi_line(node.expr.into(), context, has_siblings),
    Node::ParenExpr(node) => should_skip_paren_expr(node, context) && allows_inline_multi_line(node.expr.into(), context, has_siblings),
    Node::TaggedTpl(_) | Node::Tpl(_) => !has_siblings,
    Node::CallExpr(node) => !has_siblings && allow_inline_for_call_expr(node.into()),
    Node::OptCall(node) => !has_siblings && allow_inline_for_call_expr(node.into()),
    Node::NewExpr(node) => !has_siblings && allow_inline_for_callee_expr(&node.callee),
    Node::BindingIdent(node) => match &node.type_ann {
      Some(type_ann) => allows_inline_multi_line(type_ann.type_ann.into(), context, has_siblings),
      None => false,
    },
    Node::AssignPat(node) => {
      allows_inline_multi_line(node.left.into(), context, has_siblings) || allows_inline_multi_line(node.right.into(), context, has_siblings)
    }
    Node::TsTypeAnn(type_ann) => allows_inline_multi_line(type_ann.type_ann.into(), context, has_siblings),
    Node::TsTupleElement(tuple_element) => allows_inline_multi_line(tuple_element.ty.into(), context, has_siblings),
    _ => false,
  };

  fn allow_inline_for_call_expr(node: CallOrOptCallExpr) -> bool {
    match &node.callee() {
      Callee::Expr(expr) => allow_inline_for_callee_expr(expr),
      Callee::Import(_) => false,
      Callee::Super(_) => true,
    }
  }

  /// Do not allow call or new exprs with nested call exprs in the member expr to be inline.
  fn allow_inline_for_callee_expr(expr: &Expr) -> bool {
    match expr {
      Expr::Member(member_expr) => allow_inline_for_callee_expr(&member_expr.obj),
      Expr::Call(_)
      | Expr::OptChain(OptChainExpr {
        base: OptChainBase::Call(_), ..
      }) => false,
      _ => true,
    }
  }
}

fn get_use_new_lines_for_nodes_with_preceeding_token<'a>(
  open_token_text: &str,
  nodes: &[impl SourceRanged],
  prefer_single_line: bool,
  context: &mut Context<'a>,
) -> bool {
  if nodes.is_empty() {
    return false;
  }

  if prefer_single_line {
    // basic rule: if any comments exist on separate lines, then everything becomes multi-line
    has_any_node_comment_on_different_line(nodes, context)
  } else {
    let first_node = &nodes[0];
    let previous_token = context.token_finder.get_previous_token(first_node);

    if let Some(previous_token) = previous_token {
      if previous_token.text_fast(context.program) == open_token_text {
        return node_helpers::get_use_new_lines_for_nodes(&previous_token.range(), first_node, context.program);
      }
    }

    // arrow function expressions might not have an open paren (ex. `a => a + 5`)
    false
  }
}

fn get_use_new_lines_for_nodes<'a>(nodes: &[impl SourceRanged], prefer_single_line: bool, context: &mut Context<'a>) -> bool {
  if nodes.len() < 2 {
    return false;
  }

  if prefer_single_line {
    // basic rule: if any comments exist on separate lines, then everything becomes multi-line
    has_any_node_comment_on_different_line(nodes, context)
  } else {
    node_helpers::get_use_new_lines_for_nodes(&nodes[0], &nodes[1], context.program)
  }
}

/// Gets if any of the provided nodes have leading or trailing comments on a different line.
fn has_any_node_comment_on_different_line<'a>(nodes: &[impl SourceRanged], context: &mut Context<'a>) -> bool {
  match nodes.first() {
    Some(first_node) => has_leading_comment_on_previous_line(first_node, context) || has_any_node_trailing_comment_on_different_line(nodes, context),
    None => false,
  }
}

/// Gets if the node has a line comment before it or a comment on a previous line.
fn has_leading_comment_on_previous_line<'a>(node: &impl SourceRanged, context: &mut Context<'a>) -> bool {
  let node_start_line = node.start_line_fast(context.program);
  node
    .leading_comments_fast(context.program)
    .take_while(|c| c.kind == CommentKind::Line || c.start_line_fast(context.program) < node_start_line)
    .next()
    .is_some()
}

/// Gets if any of the provided nodes have trailing comments on a different line.
fn has_any_node_trailing_comment_on_different_line<'a>(nodes: &[impl SourceRanged], context: &mut Context<'a>) -> bool {
  for (i, node) in nodes.iter().enumerate() {
    let node_end = node.end();
    let next_node_pos = nodes.get(i + 1).map(|n| n.start());
    if check_pos_has_trailing_comments(node_end, next_node_pos, context) {
      return true;
    } else if let Some(comma) = context.token_finder.get_next_token_if_comma(&node_end) {
      if check_pos_has_trailing_comments(comma.end(), next_node_pos, context) {
        return true;
      }
    }
  }

  return false;

  fn check_pos_has_trailing_comments<'a>(end: SourcePos, next_node_pos: Option<SourcePos>, context: &mut Context<'a>) -> bool {
    let end_line = end.end_line_fast(context.program);
    let stop_line = next_node_pos.map(|p| p.start_line_fast(context.program));

    for c in end.trailing_comments_fast(context.program) {
      if c.kind == CommentKind::Line {
        return true;
      }
      if let Some(stop_line) = stop_line {
        if c.start_line_fast(context.program) >= stop_line {
          // do not look at comments that the next node owns
          return false;
        }
      }
      if c.end_line_fast(context.program) > end_line {
        return true;
      }
    }

    false
  }
}

fn is_node_definitely_above_line_width<'a>(range: SourceRange, context: &Context<'a>) -> bool {
  let text = range.text_fast(context.program);
  let max_width = context.config.line_width as usize * 2;
  if text.len() < max_width {
    return false;
  }
  let mut count = 0;
  for c in text.chars() {
    if !c.is_whitespace() {
      count += 1;
      if count > max_width {
        return true;
      }
    } else if c == '\n' {
      return false;
    }
  }
  false
}

/* config helpers */

fn get_generated_separator<'a>(arena: &'a Arena, separator: &Separator, is_trailing: bool, is_multi_line: &ConditionResolver<'a>) -> PrintItems<'a> {
  debug_assert!(!separator.is_none());
  // performance optimization
  return if separator.single_line == separator.multi_line {
    get_items(arena, &separator.single_line, is_trailing, is_multi_line)
  } else {
    if_true_or(
      "is_multi_line",
      *is_multi_line,
      get_items(arena, &separator.multi_line, is_trailing, is_multi_line),
      get_items(arena, &separator.single_line, is_trailing, is_multi_line),
    )
    .into_print_items(arena)
  };

  fn get_items<'a>(arena: &'a Arena, value: &Option<SeparatorValue>, is_trailing: bool, is_multi_line: &ConditionResolver<'a>) -> PrintItems<'a> {
    match value {
      Some(SeparatorValue::Comma(trailing_comma)) => get_generated_trailing_comma(arena, *trailing_comma, is_trailing, is_multi_line),
      Some(SeparatorValue::Semicolon(semicolons)) => get_generated_semi_colon(arena, *semicolons, is_trailing, is_multi_line),
      None => PrintItems::new(arena),
    }
  }
}

fn get_generated_trailing_comma<'a>(arena: &'a Arena, option: TrailingCommas, is_trailing: bool, is_multi_line: &ConditionResolver<'a>) -> PrintItems<'a> {
  if !is_trailing {
    return sc!(",").into_print_items(arena);
  }

  match option {
    TrailingCommas::Always => sc!(",").into_print_items(arena),
    TrailingCommas::OnlyMultiLine => if_true("trailingCommaIfMultiLine", *is_multi_line, sc!(",").into_print_items(arena)).into_print_items(arena),
    TrailingCommas::Never => PrintItems::new(arena),
  }
}

fn get_generated_semi_colon<'a>(arena: &'a Arena, option: Semicolons, is_trailing: bool, is_multi_line: &ConditionResolver<'a>) -> PrintItems<'a> {
  match option {
    Semicolons::Always => sc!(";").into_print_items(arena),
    Semicolons::Prefer => {
      if is_trailing {
        if_true("semiColonIfMultiLine", *is_multi_line, sc!(";").into_print_items(arena)).into_print_items(arena)
      } else {
        sc!(";").into_print_items(arena)
      }
    }
    Semicolons::Asi => {
      if is_trailing {
        PrintItems::new(arena)
      } else {
        if_false("semiColonIfSingleLine", *is_multi_line, sc!(";").into_print_items(arena)).into_print_items(arena)
      }
    }
  }
}

fn get_comma_tokens_from_children_with_tokens<'a>(node: Node<'a>, program: Program<'a>) -> Vec<&'a TokenAndSpan> {
  node
    .children_with_tokens_fast(program)
    .into_iter()
    .filter_map(|c| match c {
      NodeOrToken::Token(token) => {
        if token.token == Token::Comma {
          Some(token)
        } else {
          None
        }
      }
      _ => None,
    })
    .collect::<Vec<_>>()
}

fn get_tokens_from_children_with_tokens<'a>(node: Node<'a>, program: Program<'a>) -> Vec<&'a TokenAndSpan> {
  node
    .children_with_tokens_fast(program)
    .into_iter()
    .filter_map(|n| match n {
      NodeOrToken::Token(t) => Some(t),
      _ => None,
    })
    .collect::<Vec<_>>()
}
