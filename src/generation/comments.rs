use crate::ast::*;

pub struct CommentTracker<'a> {
  program: ProgramInfo<'a>,
  tokens: &'a [TokenAndSpan],
  token_index: usize,
}

impl<'a> CommentTracker<'a> {
  pub fn new(program: ProgramInfo<'a>) -> CommentTracker<'a> {
    CommentTracker {
      program,
      tokens: program.tokens(),
      token_index: 0,
    }
  }

  /// Gets the leading comments and all previously unhandled comments.
  pub fn leading_comments_with_previous(&mut self, pos: SourcePos) -> CommentsIterator<'a> {
    let comments = self.program.comment_container();
    let mut iterator = CommentsIterator::empty();

    if self.token_index == 0 {
      // get any comments stored at the beginning of the file
      // todo: investigate what's required here
      let file_start = SourcePos::START;
      iterator.push_slice(comments.leading_comments_slice(file_start));
      iterator.push_slice(comments.trailing_comments_slice(file_start));
    } else if let Some(previous_token) = self.tokens.get(self.token_index - 1) {
      iterator.push_slice(comments.trailing_comments_slice(previous_token.end()));
    }

    while let Some(token) = self.tokens.get(self.token_index) {
      iterator.push_slice(comments.leading_comments_slice(token.start()));

      let token_end = token.end();
      if token_end < pos {
        iterator.push_slice(comments.trailing_comments_slice(token_end));
        self.token_index += 1;
      } else {
        break;
      }
    }

    iterator
  }

  /// Gets the trailing comments and all previously unhandled comments
  pub fn trailing_comments_with_previous(&mut self, end: SourcePos) -> CommentsIterator<'a> {
    let comments = self.program.comment_container();
    let mut iterator = CommentsIterator::empty();

    while let Some(token) = self.tokens.get(self.token_index) {
      iterator.push_slice(comments.leading_comments_slice(token.start()));

      let is_comma = token.kind == TokenKind::Comma;
      if !is_comma && token.start() >= end {
        break;
      }

      let token_end = token.end();
      if is_comma || token_end <= end {
        iterator.push_slice(comments.trailing_comments_slice(token.end()));
        self.token_index += 1;
      } else {
        break;
      }
    }

    iterator
  }
}
