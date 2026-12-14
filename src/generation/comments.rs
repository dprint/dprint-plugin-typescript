use crate::ast::*;

#[derive(Clone)]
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

  /// Continues from where the other tracker is (ex. one that was used for a chunk of the program).
  pub fn continue_from(&mut self, other: &CommentTracker) {
    self.token_index = other.token_index;
  }

  /// Gets the leading comments and all previously unhandled comments.
  pub fn leading_comments_with_previous(&mut self, pos: SourcePos) -> CommentsIterator<'a> {
    let comments = self.program.comment_container();
    if comments.is_empty() {
      return CommentsIterator::empty(); // avoid going over the tokens
    }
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
    if comments.is_empty() {
      return CommentsIterator::empty(); // avoid going over the tokens
    }
    let mut iterator = CommentsIterator::empty();
    let is_past_last_token = self.token_index == self.tokens.len();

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

    // there's no token after the last one to have the comments after it as leading comments,
    // which is how they're found when the tracker already went past them (ex. `gen_file_text_as_is`)
    if is_past_last_token
      && let Some(last_token) = self.tokens.last()
      && last_token.end() <= end
    {
      iterator.push_slice(comments.trailing_comments_slice(last_token.end()));
    }

    iterator
  }
}

/// The comments that were already generated, stored as a bit per comment in the program.
///
/// This is kept for the whole program rather than in the arena, since the arena of a chunk
/// of the program is reset once the chunk is printed.
#[derive(Default)]
pub struct HandledComments {
  words: Vec<u64>,
}

impl HandledComments {
  pub fn new(program: ProgramInfo) -> HandledComments {
    let words_len = program.comment_container().len().div_ceil(64);
    HandledComments { words: vec![0; words_len] }
  }

  #[inline]
  pub fn contains(&self, comment: &Comment) -> bool {
    let (word_index, mask) = get_word_index_and_mask(comment);
    self.words[word_index] & mask != 0
  }

  #[inline]
  pub fn insert(&mut self, comment: &Comment) {
    let (word_index, mask) = get_word_index_and_mask(comment);
    self.words[word_index] |= mask;
  }

  #[inline]
  pub fn remove(&mut self, comment: &Comment) {
    let (word_index, mask) = get_word_index_and_mask(comment);
    self.words[word_index] &= !mask;
  }
}

#[inline]
fn get_word_index_and_mask(comment: &Comment) -> (usize, u64) {
  (comment.index as usize / 64, 1 << (comment.index % 64))
}
