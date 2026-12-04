use dprint_core::formatting::Arena;
use dprint_core::formatting::ConditionReference;
use dprint_core::formatting::IndentLevel;
use dprint_core::formatting::IsStartOfLine;
use dprint_core::formatting::LineNumber;
use dprint_core::formatting::LineStartIndentLevel;
use oxc_span::FileExtension;
use rustc_hash::FxHashMap;
use std::borrow::Cow;

use super::*;
use crate::ast::*;
use crate::configuration::*;
use crate::tailwind;
use crate::utils::Stack;

/// A callback that will be called when encountering tagged templates whose tag is in the
/// `taggedTemplate.embeddedLanguages` configuration. It's called with the file extension of
/// the language the tag maps to (ex. `"less"` for css\`...\` by default), the text of the
/// template, and the configuration.
///
/// Examples:
/// ```ignore
/// const styles = css`color: red;`;
///
/// const markup = html`<html>
///   <body>
///     <h1>Hello!<h1>
///   </body>
/// </html>`;
///
/// const query = sql`
/// SELECT
///   *
/// FROM
///   users
/// WHERE
///   active IS TRUE;
/// ```
///
/// External formatter should return `None` if it doesn't understand given language, in such
/// cases the templates will be left as they are.
///
/// The expressions of the template are replaced with placeholders in the text (ex. `@dpr1nt_00_d`
/// for CSS and `dpr1nt_00_d` otherwise), which need to be kept in the formatted text.
pub type ExternalFormatter<'a> = dyn Fn(&str, String, &Configuration) -> Result<Option<String>, Box<dyn std::error::Error + Send + Sync + 'static>> + 'a;

pub(crate) struct GenerateDiagnostic {
  pub message: String,
}

/// A vector allocated in the arena.
pub type BumpVec<'a, T> = dprint_core::formatting::bumpalo::collections::Vec<'a, T>;

/// The state for generating the print items of a program.
///
/// The program can be generated in chunks that each have a context of their own with a shorter
/// lifetime (see [`Context::start_chunk`]).
pub struct Context<'a> {
  /// The arena the print items are allocated in.
  pub arena: &'a Arena,
  pub program: ProgramInfo<'a>,
  pub config: &'a Configuration,
  pub comments: CommentTracker<'a>,
  pub external_formatter: Option<&'a ExternalFormatter<'a>>,
  pub token_finder: TokenFinder<'a>,
  pub current_node: Node<'a>,
  pub parent_stack: Stack<Node<'a>>,
  /// Stores whether the parent requires all properties have consistent quoting.
  consistent_quote_props_stack: Stack<bool>,
  /// Whether the file text contains the ignore node comment text anywhere. When it doesn't,
  /// which is nearly always, no comment can be an ignore comment so the checks are skipped.
  pub has_ignore_node_comment_text: bool,
  stored_ln_ranges: FxHashMap<(SourcePos, SourcePos), (LineNumber, LineNumber)>,
  stored_lsil: FxHashMap<(SourcePos, SourcePos), LineStartIndentLevel>,
  stored_ln: FxHashMap<(SourcePos, SourcePos), LineNumber>,
  stored_il: FxHashMap<(SourcePos, SourcePos), IndentLevel>,
  pub skip_iife_body_indent: bool,
  /// The start of the template literal being generated and how to sort the class names in it.
  pub tpl_class_names_sort_options: Option<(SourcePos, tailwind::SortOptions)>,
  /// Whether the blank lines between the values of the list being generated are kept.
  pub allow_blank_lines_in_list: bool,
  /// Whether the list being generated forces a blank line between its values.
  pub force_blank_line_in_list: bool,
  pub end_statement_or_member_lns: Stack<LineNumber>,
  before_comments_start_info_stack: Stack<(SourceRange, LineNumber, IsStartOfLine)>,
  if_chain_branch: Option<super::generate::IfChainBranch<'a>>,
  expr_stmt_single_line_parent_brace_ref: Option<ConditionReference>,
  /// The start of a parenthesized expression on the right side of an assignment and
  /// the line number to put after it.
  pub assignment_paren_end_ln: Option<(SourcePos, LineNumber)>,
  /// The start of a curried arrow function on the right side of an assignment and
  /// the line number to put after the `=>` of its last signature.
  pub assignment_curried_arrow_end_ln: Option<(SourcePos, LineNumber)>,
  /// The start of an array that keeps its line breaks and is the body of the arrow
  /// function on the right side of the assignment being generated.
  pub assignment_arrow_array_body_start: Option<SourcePos>,
  /// The start of a binary expression nested in a parent binary expression with a
  /// different precedence and the condition for whether it indents an extra level
  /// when its operands go on new lines.
  pub nested_bin_expr_extra_indent: Option<(SourcePos, ConditionReference)>,
  /// The start of an object or array in a list being broken out of hugging that ignores
  /// the newline after its open token, as if its `preferSingleLine` was on.
  pub prefer_single_line_value_start: Option<SourcePos>,
  /// The start of an assignment target within a destructuring assignment whose parens are
  /// being generated (ex. `a.b` in `[(a.b)] = c`).
  pub destructuring_target_in_parens_start: Option<SourcePos>,
  pub program_state: ProgramState,
  pub resolved_import_groups: Option<&'a crate::generation::imports::resolved::ResolvedGroups>,
  /// The state for generating the statements of large lists a chunk at a time, when streaming.
  pub streaming: Option<&'a Streaming<'a>>,
  /// The statements the chunk being generated is in, when generating them a chunk at a time.
  pub streamed_list: Option<StreamedList<'a>>,
}

/// The state for generating the whole program, which the context of a chunk of the program
/// takes and gives back (see [`Context::start_chunk`]).
#[derive(Default)]
pub struct ProgramState {
  handled_comments: HandledComments,
  pub diagnostics: Vec<GenerateDiagnostic>,
  /// The spaces that align the values of the members of a group (ex. consecutive object
  /// properties), keyed by the start of the node after the operator (the type annotation
  /// for a `:` of a type).
  align_paddings: FxHashMap<SourcePos, super::generate::AlignPadding>,
  /// Used for ensuring nodes are parsed in order.
  #[cfg(debug_assertions)]
  pub last_generated_node_pos: SourcePos,
}

impl<'a> Context<'a> {
  /// Allocates the text in the arena so it lives as long as the print items.
  pub fn alloc_str(&self, text: &str) -> &'a str {
    self.arena.bump().alloc_str(text)
  }

  /// Gets text that lives as long as the print items, which is only
  /// allocated in the arena when it's owned.
  pub fn alloc_cow_str(&self, text: Cow<'a, str>) -> &'a str {
    match text {
      Cow::Borrowed(text) => text,
      Cow::Owned(text) => self.alloc_str(&text),
    }
  }

  pub fn new(
    arena: &'a Arena,
    current_node: Node<'a>,
    program: ProgramInfo<'a>,
    config: &'a Configuration,
    external_formatter: Option<&'a ExternalFormatter<'a>>,
  ) -> Context<'a> {
    Context {
      arena,
      program,
      config,
      comments: CommentTracker::new(program),
      external_formatter,
      token_finder: TokenFinder::new(program),
      current_node,
      parent_stack: Default::default(),
      consistent_quote_props_stack: Default::default(),
      has_ignore_node_comment_text: memchr::memmem::find(program.text().as_bytes(), config.ignore_node_comment_text.as_bytes()).is_some(),
      stored_ln_ranges: FxHashMap::default(),
      stored_lsil: FxHashMap::default(),
      stored_ln: FxHashMap::default(),
      stored_il: FxHashMap::default(),
      skip_iife_body_indent: false,
      tpl_class_names_sort_options: None,
      allow_blank_lines_in_list: true,
      force_blank_line_in_list: false,
      end_statement_or_member_lns: Default::default(),
      before_comments_start_info_stack: Default::default(),
      if_chain_branch: None,
      expr_stmt_single_line_parent_brace_ref: None,
      assignment_paren_end_ln: None,
      assignment_curried_arrow_end_ln: None,
      assignment_arrow_array_body_start: None,
      nested_bin_expr_extra_indent: None,
      prefer_single_line_value_start: None,
      destructuring_target_in_parens_start: None,
      program_state: ProgramState {
        handled_comments: HandledComments::new(program),
        diagnostics: Vec::new(),
        align_paddings: FxHashMap::default(),
        #[cfg(debug_assertions)]
        last_generated_node_pos: SourcePos::START,
      },
      resolved_import_groups: config.module_import_groups_cache.get_or_compile(config),
      streaming: None,
      streamed_list: None,
    }
  }

  /// Creates the context for generating a chunk of the program in its own arena, which takes
  /// the state for the whole program until it's given back with [`Context::finish_chunk`].
  ///
  /// The state of the chunk starts out without what refers to print items, infos or conditions,
  /// since those can't be used in another chunk.
  pub fn start_chunk<'c>(&mut self, arena: &'c Arena, list: StreamedList<'a>) -> Context<'c>
  where
    'a: 'c,
  {
    Context {
      // the state for the whole program
      program: self.program,
      config: self.config,
      comments: self.comments.clone(),
      external_formatter: self.external_formatter,
      token_finder: self.token_finder,
      has_ignore_node_comment_text: self.has_ignore_node_comment_text,
      program_state: std::mem::take(&mut self.program_state),
      resolved_import_groups: self.resolved_import_groups,
      streaming: self.streaming,
      // the state for the chunk
      arena,
      current_node: self.current_node,
      parent_stack: self.parent_stack.clone(),
      consistent_quote_props_stack: self.consistent_quote_props_stack.clone(),
      stored_ln_ranges: FxHashMap::default(),
      stored_lsil: FxHashMap::default(),
      stored_ln: FxHashMap::default(),
      stored_il: FxHashMap::default(),
      skip_iife_body_indent: self.skip_iife_body_indent,
      tpl_class_names_sort_options: self.tpl_class_names_sort_options,
      allow_blank_lines_in_list: self.allow_blank_lines_in_list,
      force_blank_line_in_list: self.force_blank_line_in_list,
      end_statement_or_member_lns: Default::default(),
      before_comments_start_info_stack: Default::default(),
      if_chain_branch: None,
      expr_stmt_single_line_parent_brace_ref: None,
      assignment_paren_end_ln: None,
      assignment_curried_arrow_end_ln: None,
      assignment_arrow_array_body_start: self.assignment_arrow_array_body_start,
      nested_bin_expr_extra_indent: None,
      prefer_single_line_value_start: self.prefer_single_line_value_start,
      destructuring_target_in_parens_start: self.destructuring_target_in_parens_start,
      streamed_list: Some(list),
    }
  }

  /// Takes back the state for the whole program from the context of a chunk.
  pub fn finish_chunk(&mut self, chunk: Context) {
    self.comments.continue_from(&chunk.comments);
    self.program_state = chunk.program_state;
  }

  /// Whether the file was parsed with jsx enabled, which makes `<T>() => {}`
  /// ambiguous with a jsx element.
  pub fn is_jsx(&self) -> bool {
    self.program.source_type().is_jsx()
  }

  /// Whether jsx-like syntax is reserved, which is the case for `.cts` and
  /// `.mts` files.
  pub fn disallows_ambiguous_jsx_like(&self) -> bool {
    let source_type = self.program.source_type();
    !source_type.is_typescript_definition() && matches!(source_type.extension(), Some(FileExtension::Mts | FileExtension::Cts))
  }

  pub fn parent(&self) -> Node<'a> {
    *self.parent_stack.peek().unwrap()
  }

  pub fn has_handled_comment(&self, comment: &Comment<'a>) -> bool {
    self.program_state.handled_comments.contains(comment)
  }

  pub fn mark_comment_handled(&mut self, comment: &Comment<'a>) {
    self.program_state.handled_comments.insert(comment);
  }

  pub fn unmark_comment_handled(&mut self, comment: &Comment<'a>) {
    self.program_state.handled_comments.remove(comment);
  }

  pub fn store_info_range_for_node(&mut self, node: &impl SourceRanged, lns: (LineNumber, LineNumber)) {
    self.stored_ln_ranges.insert((node.start(), node.end()), lns);
  }

  pub fn get_ln_range_for_node(&self, node: &impl SourceRanged) -> Option<(LineNumber, LineNumber)> {
    self.stored_ln_ranges.get(&(node.start(), node.end())).map(|x| x.to_owned())
  }

  pub fn store_lsil_for_node(&mut self, node: &impl SourceRanged, lsil: LineStartIndentLevel) {
    self.stored_lsil.insert((node.start(), node.end()), lsil);
  }

  pub fn get_lsil_for_node(&self, node: &impl SourceRanged) -> Option<LineStartIndentLevel> {
    self.stored_lsil.get(&(node.start(), node.end())).map(|x| x.to_owned())
  }

  pub fn store_ln_for_node(&mut self, node: &impl SourceRanged, ln: LineNumber) {
    self.stored_ln.insert((node.start(), node.end()), ln);
  }

  pub fn get_ln_for_node(&self, node: &impl SourceRanged) -> Option<LineNumber> {
    self.stored_ln.get(&(node.start(), node.end())).map(|x| x.to_owned())
  }

  pub fn store_il_for_node(&mut self, node: &impl SourceRanged, il: IndentLevel) {
    self.stored_il.insert((node.start(), node.end()), il);
  }

  pub fn get_il_for_node(&self, node: &impl SourceRanged) -> Option<IndentLevel> {
    self.stored_il.get(&(node.start(), node.end())).map(|x| x.to_owned())
  }

  pub fn store_if_chain_branch(&mut self, branch: super::generate::IfChainBranch<'a>) {
    self.if_chain_branch = Some(branch);
  }

  pub fn take_if_chain_branch(&mut self) -> Option<super::generate::IfChainBranch<'a>> {
    self.if_chain_branch.take()
  }

  pub fn store_expr_stmt_single_line_parent_brace_ref(&mut self, condition_reference: ConditionReference) {
    self.expr_stmt_single_line_parent_brace_ref = Some(condition_reference);
  }

  pub fn take_expr_stmt_single_line_parent_brace_ref(&mut self) -> Option<ConditionReference> {
    self.expr_stmt_single_line_parent_brace_ref.take()
  }

  pub fn store_align_padding(&mut self, value_start: SourcePos, padding: super::generate::AlignPadding) {
    self.program_state.align_paddings.insert(value_start, padding);
  }

  /// Takes the spaces that align the value at this start with the values of the other members in its group.
  pub fn take_align_padding(&mut self, node: &impl SourceRanged) -> Option<super::generate::AlignPadding> {
    self.program_state.align_paddings.remove(&node.start())
  }

  /// Takes whether the object or array at this start ignores the newline after its open token.
  pub fn take_prefer_single_line_value(&mut self, node: &impl SourceRanged) -> bool {
    if self.prefer_single_line_value_start == Some(node.start()) {
      self.prefer_single_line_value_start = None;
      true
    } else {
      false
    }
  }

  pub fn get_or_create_current_before_comments_start_info(&mut self) -> (LineNumber, IsStartOfLine) {
    let current_range = self.current_node.range();
    if let Some((range, ln, isol)) = self.before_comments_start_info_stack.peek()
      && *range == current_range
    {
      return (*ln, *isol);
    }

    let new_ln = LineNumber::new("beforeComments");
    let new_isol = IsStartOfLine::new("beforeComments");
    self.before_comments_start_info_stack.push((current_range, new_ln, new_isol));
    (new_ln, new_isol)
  }

  pub fn take_current_before_comments_start_info(&mut self) -> Option<(LineNumber, IsStartOfLine)> {
    let mut had_range = false;
    if let Some((range, _, _)) = self.before_comments_start_info_stack.peek()
      && *range == self.current_node.range()
    {
      had_range = true;
    }

    if had_range {
      let (_, ln, isol) = self.before_comments_start_info_stack.pop();
      Some((ln, isol))
    } else {
      None
    }
  }

  pub fn use_consistent_quote_props(&self) -> Option<bool> {
    self.consistent_quote_props_stack.peek().copied()
  }

  pub fn with_maybe_consistent_props<TState, TReturn>(
    &mut self,
    state: TState,
    use_consistent_quotes: impl FnOnce(&TState) -> bool,
    action: impl FnOnce(&mut Self, TState) -> TReturn,
  ) -> TReturn {
    if self.config.quote_props == QuoteProps::Consistent {
      self.consistent_quote_props_stack.push((use_consistent_quotes)(&state));
      let result = action(self, state);
      self.consistent_quote_props_stack.pop();
      result
    } else {
      action(self, state)
    }
  }

  // do any assertions for how the state of this context should be at the end of the file
  #[cfg(debug_assertions)]
  pub fn assert_end_of_file_state(&self) {
    if self.before_comments_start_info_stack.iter().next().is_some() {
      panic!("Debug panic! There were infos in the before comments start info stack.");
    }
  }

  #[cfg(debug_assertions)]
  pub fn assert_text(&self, range: SourceRange, expected_text: &str) {
    let actual_text = range.text_fast(self.program);
    if actual_text != expected_text {
      panic!("Debug Panic Expected text `{expected_text}`, but found `{actual_text}`")
    }
  }
}
