use dprint_core::formatting::bumpalo;
use dprint_core::formatting::bumpalo::Bump;

use super::context::BumpVec;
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

/// The comments that were already generated, stored as a bit per comment in the program.
pub struct HandledComments<'a> {
  words: BumpVec<'a, u64>,
}

impl<'a> HandledComments<'a> {
  pub fn new_in(program: ProgramInfo<'a>, bump: &'a Bump) -> HandledComments<'a> {
    let words_len = program.comment_container().len().div_ceil(64);
    HandledComments {
      words: bumpalo::vec![in bump; 0; words_len],
    }
  }

  #[inline]
  pub fn contains(&self, comment: &Comment<'a>) -> bool {
    let (word_index, mask) = get_word_index_and_mask(comment);
    self.words[word_index] & mask != 0
  }

  #[inline]
  pub fn insert(&mut self, comment: &Comment<'a>) {
    let (word_index, mask) = get_word_index_and_mask(comment);
    self.words[word_index] |= mask;
  }

  #[inline]
  pub fn remove(&mut self, comment: &Comment<'a>) {
    let (word_index, mask) = get_word_index_and_mask(comment);
    self.words[word_index] &= !mask;
  }
}

#[inline]
fn get_word_index_and_mask(comment: &Comment) -> (usize, u64) {
  (comment.index as usize / 64, 1 << (comment.index % 64))
}
