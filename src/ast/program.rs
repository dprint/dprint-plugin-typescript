use oxc_ast::AstKind;
use oxc_ast::ast::Program;
use oxc_ast_visit::Visit;
use oxc_span::SourceType;

use super::CommentContainer;
use super::Node;
use super::SourcePos;
use super::SourceRange;
use super::SourceRanged;
use super::TextLines;
use super::TokenAndSpan;
use super::TokenContainer;

/// Information about a program that's needed in order to format it, which
/// isn't stored in the ast (ex. the parent of each node).
pub struct ProgramData<'a> {
  program: &'a Program<'a>,
  text_lines: TextLines<'a>,
  tokens: TokenContainer,
  comments: CommentContainer<'a>,
  parents: Vec<Option<Node<'a>>>,
  children: Option<ChildrenIndex<'a>>,
  decorator_starts: Vec<SourcePos>,
}

impl<'a> ProgramData<'a> {
  /// Creates the data for a program that was parsed with tokens.
  pub fn new(program: &'a Program<'a>, tokens: &[oxc_parser::Token]) -> Self {
    Self::build::<false>(program, tokens)
  }

  /// Creates the data for a program along with a flat child index for range formatting.
  pub fn new_with_children(program: &'a Program<'a>, tokens: &[oxc_parser::Token]) -> Self {
    Self::build::<true>(program, tokens)
  }

  fn build<const COLLECT_CHILDREN: bool>(program: &'a Program<'a>, tokens: &[oxc_parser::Token]) -> Self {
    let text = program.source_text;
    let tokens = TokenContainer::new(tokens, program.hashbang.as_ref().map(|h| h.span));
    let comments = CommentContainer::new(text, &program.comments, tokens.tokens());
    // there's rarely more nodes than this, so this usually only allocates once
    let estimated_nodes = tokens.tokens().len() * 3 / 2 + 16;
    let mut parent_collector = ParentCollector::<'a, COLLECT_CHILDREN> {
      stack: Vec::with_capacity(32),
      parents: Vec::with_capacity(estimated_nodes),
      child_links: if COLLECT_CHILDREN { Vec::with_capacity(estimated_nodes) } else { Vec::new() },
      decorator_starts: Vec::new(),
    };
    parent_collector.visit_program(program);
    let children = if COLLECT_CHILDREN {
      Some(ChildrenIndex::build(program, parent_collector.parents.len(), parent_collector.child_links))
    } else {
      None
    };
    // these are looked up by position
    parent_collector.decorator_starts.sort_unstable();
    Self {
      program,
      text_lines: TextLines::new(text),
      tokens,
      comments,
      parents: parent_collector.parents,
      children,
      decorator_starts: parent_collector.decorator_starts,
    }
  }
}

/// A cheap to copy handle to a program and its information.
#[derive(Clone, Copy)]
pub struct ProgramInfo<'a> {
  data: &'a ProgramData<'a>,
}

impl<'a> ProgramInfo<'a> {
  pub fn new(data: &'a ProgramData<'a>) -> Self {
    Self { data }
  }

  pub fn program(&self) -> &'a Program<'a> {
    self.data.program
  }

  pub fn node(&self) -> Node<'a> {
    AstKind::Program(self.data.program)
  }

  pub fn source_type(&self) -> SourceType {
    self.data.program.source_type
  }

  pub fn text(&self) -> &'a str {
    self.data.program.source_text
  }

  pub fn text_info(&self) -> &'a TextLines<'a> {
    &self.data.text_lines
  }

  pub fn tokens(&self) -> &'a [TokenAndSpan] {
    self.data.tokens.tokens()
  }

  pub fn token_container(&self) -> &'a TokenContainer {
    &self.data.tokens
  }

  pub fn comment_container(&self) -> &'a CommentContainer<'a> {
    &self.data.comments
  }

  /// Gets the first `@` token that doesn't start a decorator in the ast, which is the
  /// start of a decorator that the parser dropped (ex. `@dec export {}`).
  pub fn dropped_decorator_token(&self) -> Option<&'a TokenAndSpan> {
    // most files don't have decorators
    memchr::memchr(b'@', self.text().as_bytes())?;
    let decorator_starts = &self.data.decorator_starts;
    self
      .tokens()
      .iter()
      .filter(|token| token.kind == oxc_parser::Kind::At)
      .find(|token| decorator_starts.binary_search(&token.start).is_err())
  }

  /// Gets the parent of the provided node.
  pub fn parent(&self, node: Node<'a>) -> Option<Node<'a>> {
    self.data.parents.get(node.node_id().index()).copied().flatten()
  }

  /// Gets the children of the provided node in source order.
  ///
  /// Requires the [`ProgramData`] to have been created with [`ProgramData::new_with_children`].
  pub fn children(&self, node: Node<'a>) -> Vec<Node<'a>> {
    let index = self
      .data
      .children
      .as_ref()
      .expect("ProgramData::new_with_children must be used to access children");
    let mut children = index.children_of(node.node_id().index()).to_vec();
    if !children.is_sorted_by_key(|child| (child.start(), std::cmp::Reverse(child.end()))) {
      children.sort_by_key(|child| (child.start(), std::cmp::Reverse(child.end())));
    }
    children
  }
}

impl SourceRanged for ProgramInfo<'_> {
  fn start(&self) -> SourcePos {
    SourcePos::START
  }

  fn end(&self) -> SourcePos {
    SourcePos::from_index(self.text().len())
  }

  fn range(&self) -> SourceRange {
    SourceRange::new(self.start(), self.end())
  }
}

/// Flat CSR storage of each node's direct children so building the index takes
/// a fixed number of allocations instead of one `Vec` per parent node.
struct ChildrenIndex<'a> {
  offsets: Vec<u32>,
  children: Vec<Node<'a>>,
}

impl<'a> ChildrenIndex<'a> {
  fn build(program: &'a Program<'a>, node_count: usize, child_links: Vec<(u32, Node<'a>)>) -> Self {
    let mut offsets = vec![0u32; node_count + 1];
    for &(parent_id, _) in &child_links {
      offsets[parent_id as usize + 1] += 1;
    }
    for i in 1..offsets.len() {
      offsets[i] += offsets[i - 1];
    }
    let mut children = vec![AstKind::Program(program); child_links.len()];
    for (parent_id, child) in child_links {
      let slot = &mut offsets[parent_id as usize];
      children[*slot as usize] = child;
      *slot += 1;
    }
    offsets.copy_within(0..node_count, 1);
    offsets[0] = 0;
    Self { offsets, children }
  }

  fn children_of(&self, node_index: usize) -> &[Node<'a>] {
    let Some(&end) = self.offsets.get(node_index + 1) else {
      return &[];
    };
    let start = self.offsets[node_index] as usize;
    &self.children[start..end as usize]
  }
}

struct ParentCollector<'a, const COLLECT_CHILDREN: bool> {
  stack: Vec<Node<'a>>,
  parents: Vec<Option<Node<'a>>>,
  child_links: Vec<(u32, Node<'a>)>,
  decorator_starts: Vec<SourcePos>,
}

impl<'a, const COLLECT_CHILDREN: bool> Visit<'a> for ParentCollector<'a, COLLECT_CHILDREN> {
  fn enter_node(&mut self, kind: AstKind<'a>) {
    let index = kind.node_id().index();
    if self.parents.len() <= index {
      self.parents.resize(index + 1, None);
    }
    let parent = self.stack.last().copied();
    self.parents[index] = parent;
    if COLLECT_CHILDREN && let Some(parent) = parent {
      self.child_links.push((parent.node_id().index() as u32, kind));
    }
    if let AstKind::Decorator(decorator) = kind {
      self.decorator_starts.push(SourcePos::new(decorator.span.start));
    }
    self.stack.push(kind);
  }

  fn leave_node(&mut self, _kind: AstKind<'a>) {
    self.stack.pop();
  }
}
