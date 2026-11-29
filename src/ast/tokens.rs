use oxc_parser::Kind;

use super::SourcePos;
use super::SourceRanged;

/// A token in the source text.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TokenAndSpan {
  pub kind: Kind,
  pub start: SourcePos,
  pub end: SourcePos,
}

impl TokenAndSpan {
  pub fn from_oxc(token: &oxc_parser::Token) -> Self {
    Self {
      kind: token.kind(),
      start: SourcePos::new(token.start()),
      end: SourcePos::new(token.end()),
    }
  }
}

impl SourceRanged for TokenAndSpan {
  fn start(&self) -> SourcePos {
    self.start
  }

  fn end(&self) -> SourcePos {
    self.end
  }
}

/// The number of bytes in each block of [`TokenContainer::block_token_indexes`].
const TOKEN_BLOCK_SIZE: usize = 32;

/// The tokens of a program, in source order.
pub struct TokenContainer {
  tokens: Vec<TokenAndSpan>,
  /// The index of the first token that starts at or after the start of each block of text.
  block_token_indexes: Vec<u32>,
}

impl TokenContainer {
  /// Creates the container from the tokens of a program, along with a token
  /// for its hashbang, which swc had a token for.
  pub fn new(tokens: &[oxc_parser::Token], hashbang: Option<oxc_span::Span>) -> Self {
    let hashbang_token = hashbang.map(|span| TokenAndSpan {
      kind: Kind::HashbangComment,
      start: SourcePos::new(span.start),
      end: SourcePos::new(span.end),
    });
    let mut all_tokens = Vec::with_capacity(tokens.len() + 1);
    all_tokens.extend(hashbang_token);
    all_tokens.extend(tokens.iter().filter(|t| !t.kind().is_eof()).map(TokenAndSpan::from_oxc));
    Self::from_tokens(all_tokens)
  }

  pub fn tokens(&self) -> &[TokenAndSpan] {
    &self.tokens
  }

  /// Gets the tokens within the provided range.
  #[inline]
  pub fn get_tokens_in_range(&self, start: SourcePos, end: SourcePos) -> &[TokenAndSpan] {
    let start_index = self.count_starting_before(start);
    let end_index = self.count_ending_at_or_before(end).max(start_index);
    &self.tokens[start_index..end_index]
  }

  /// Gets the last token that ends at or before the provided position.
  #[inline]
  pub fn get_previous_token(&self, pos: SourcePos) -> Option<&TokenAndSpan> {
    let index = self.count_ending_at_or_before(pos);
    if index == 0 { None } else { self.tokens.get(index - 1) }
  }

  /// Gets the first token that starts at or after the provided position.
  #[inline]
  pub fn get_next_token(&self, pos: SourcePos) -> Option<&TokenAndSpan> {
    self.tokens.get(self.count_starting_before(pos))
  }

  /// Gets the tokens that start before the provided position.
  #[inline]
  pub fn get_previous_tokens(&self, pos: SourcePos) -> &[TokenAndSpan] {
    &self.tokens[..self.count_starting_before(pos)]
  }

  /// Gets the tokens that start at or after the provided position.
  #[inline]
  pub fn get_next_tokens(&self, pos: SourcePos) -> &[TokenAndSpan] {
    &self.tokens[self.count_starting_before(pos)..]
  }

  fn from_tokens(tokens: Vec<TokenAndSpan>) -> Self {
    let last_block = tokens.last().map(|t| t.start.as_index() / TOKEN_BLOCK_SIZE).unwrap_or(0);
    let mut block_token_indexes = Vec::with_capacity(last_block + 1);
    for (i, token) in tokens.iter().enumerate() {
      // the blocks that start at or before this token and don't have an earlier one
      let end = token.start.as_index() / TOKEN_BLOCK_SIZE + 1;
      if end > block_token_indexes.len() {
        block_token_indexes.resize(end, i as u32);
      }
    }
    Self { tokens, block_token_indexes }
  }

  #[inline]
  fn count_starting_before(&self, pos: SourcePos) -> usize {
    let Some(&index) = self.block_token_indexes.get(pos.as_index() / TOKEN_BLOCK_SIZE) else {
      // no token starts at or after the start of the block
      return self.tokens.len();
    };
    let mut index = index as usize;
    while self.tokens.get(index).is_some_and(|t| t.start < pos) {
      index += 1;
    }
    index
  }

  #[inline]
  fn count_ending_at_or_before(&self, pos: SourcePos) -> usize {
    let mut index = self.count_starting_before(pos);
    // the token before the position might contain it
    while index > 0 && self.tokens[index - 1].end > pos {
      index -= 1;
    }
    // an empty token at the position ends there
    while self.tokens.get(index).is_some_and(|t| t.end <= pos) {
      index += 1;
    }
    index
  }
}

#[cfg(test)]
mod test {
  use super::*;

  #[test]
  fn counts_tokens() {
    // includes empty tokens, gaps, tokens at the start of blocks, and long tokens
    let cases: &[&[(u32, u32)]] = &[
      &[],
      &[(0, 1)],
      &[(5, 5), (5, 8)],
      &[(0, 2), (2, 3), (31, 32), (32, 32), (32, 40), (64, 65)],
      &[(3, 200), (200, 201), (350, 351), (352, 360)],
      &[(100, 101)],
    ];
    for case in cases {
      let tokens = case.iter().map(|&(start, end)| TokenAndSpan {
        kind: Kind::Ident,
        start: SourcePos::new(start),
        end: SourcePos::new(end),
      });
      let container = TokenContainer::from_tokens(tokens.collect());
      for pos in (0..500).map(SourcePos::new) {
        let tokens = container.tokens();
        assert_eq!(
          container.count_starting_before(pos),
          tokens.partition_point(|t| t.start < pos),
          "{case:?} {pos}"
        );
        assert_eq!(
          container.count_ending_at_or_before(pos),
          tokens.partition_point(|t| t.end <= pos),
          "{case:?} {pos}"
        );
      }
    }
  }
}
