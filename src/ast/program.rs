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
  decorator_starts: Vec<SourcePos>,
}

impl<'a> ProgramData<'a> {
  /// Creates the data for a program that was parsed with tokens.
  pub fn new(program: &'a Program<'a>, tokens: &[oxc_parser::Token]) -> Self {
    let text = program.source_text;
    let tokens = TokenContainer::new(tokens, program.hashbang.as_ref().map(|h| h.span));
    let comments = CommentContainer::new(text, &program.comments, tokens.tokens());
    let mut parent_collector = ParentCollector {
      stack: Vec::with_capacity(32),
      // there's rarely more nodes than this, so this usually only allocates once
      parents: Vec::with_capacity(tokens.tokens().len() * 3 / 2 + 16),
      decorator_starts: Vec::new(),
    };
    parent_collector.visit_program(program);
    // these are looked up by position
    parent_collector.decorator_starts.sort_unstable();
    Self {
      program,
      text_lines: TextLines::new(text),
      tokens,
      comments,
      parents: parent_collector.parents,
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
  /// Note that this visits every node, so it should only be used sparingly.
  pub fn children(&self, node: Node<'a>) -> Vec<Node<'a>> {
    let mut collector = ChildrenCollector {
      program: *self,
      node,
      children: Vec::new(),
    };
    collector.visit_program(self.data.program);
    let mut children = collector.children;
    children.sort_by_key(|child| (child.start(), std::cmp::Reverse(child.end())));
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

struct ParentCollector<'a> {
  stack: Vec<Node<'a>>,
  parents: Vec<Option<Node<'a>>>,
  decorator_starts: Vec<SourcePos>,
}

impl<'a> Visit<'a> for ParentCollector<'a> {
  fn enter_node(&mut self, kind: AstKind<'a>) {
    let index = kind.node_id().index();
    if self.parents.len() <= index {
      self.parents.resize(index + 1, None);
    }
    self.parents[index] = self.stack.last().copied();
    if let AstKind::Decorator(decorator) = kind {
      self.decorator_starts.push(SourcePos::new(decorator.span.start));
    }
    self.stack.push(kind);
  }

  fn leave_node(&mut self, _kind: AstKind<'a>) {
    self.stack.pop();
  }
}

struct ChildrenCollector<'a> {
  program: ProgramInfo<'a>,
  node: Node<'a>,
  children: Vec<Node<'a>>,
}

impl<'a> Visit<'a> for ChildrenCollector<'a> {
  fn enter_node(&mut self, kind: AstKind<'a>) {
    if self.program.parent(kind).is_some_and(|parent| parent.node_id() == self.node.node_id()) {
      self.children.push(kind);
    }
  }
}
