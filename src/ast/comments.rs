use rustc_hash::FxHashMap;

use super::SourcePos;
use super::SourceRanged;
use super::TokenAndSpan;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CommentKind {
  /// `// comment`
  Line,
  /// `/* comment */`
  Block,
}

/// A comment in the source text.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Comment<'a> {
  pub kind: CommentKind,
  pub start: SourcePos,
  pub end: SourcePos,
  /// Text of the comment without the comment delimiters.
  pub text: &'a str,
  /// Index of the comment within the comments of the program.
  pub index: u32,
}

impl SourceRanged for Comment<'_> {
  fn start(&self) -> SourcePos {
    self.start
  }

  fn end(&self) -> SourcePos {
    self.end
  }
}

/// The comments of a program, with each one attached either as a leading
/// comment of the token after it or a trailing comment of the token before it.
pub struct CommentContainer<'a> {
  comments: Vec<Comment<'a>>,
  /// Token start to the range of indexes in `comments`.
  leading: CommentMap,
  /// Token end to the range of indexes in `comments`.
  trailing: CommentMap,
}

impl<'a> CommentContainer<'a> {
  pub fn new(text: &'a str, oxc_comments: &[oxc_ast::ast::Comment], tokens: &[TokenAndSpan]) -> Self {
    let comments = oxc_comments
      .iter()
      .enumerate()
      .map(|(index, c)| {
        let (kind, text) = match c.kind {
          oxc_ast::ast::CommentKind::Line => (CommentKind::Line, &text[c.span.start as usize + 2..c.span.end as usize]),
          // html-like comments (ex. `<!-- comment`), which swc gave the text after the delimiter
          oxc_ast::ast::CommentKind::HtmlOpen => (CommentKind::Line, &text[c.span.start as usize + "<!--".len()..c.span.end as usize]),
          oxc_ast::ast::CommentKind::HtmlClose => (CommentKind::Line, &text[c.span.start as usize + "-->".len()..c.span.end as usize]),
          oxc_ast::ast::CommentKind::SingleLineBlock | oxc_ast::ast::CommentKind::MultiLineBlock => {
            (CommentKind::Block, &text[c.span.start as usize + 2..c.span.end as usize - 2])
          }
        };
        Comment {
          kind,
          start: SourcePos::new(c.span.start),
          end: SourcePos::new(c.span.end),
          text,
          index: index as u32,
        }
      })
      .collect::<Vec<_>>();
    let (leading, trailing) = attach_comments(&comments, tokens);
    Self { comments, leading, trailing }
  }

  /// Gets the number of comments in the program.
  #[inline]
  pub fn len(&self) -> usize {
    self.comments.len()
  }

  #[inline]
  pub fn is_empty(&self) -> bool {
    self.comments.is_empty()
  }

  #[inline]
  pub fn leading_comments(&self, pos: SourcePos) -> CommentsIterator<'_> {
    CommentsIterator::new(self.leading_comments_slice(pos))
  }

  #[inline]
  pub fn trailing_comments(&self, pos: SourcePos) -> CommentsIterator<'_> {
    CommentsIterator::new(self.trailing_comments_slice(pos))
  }

  #[inline]
  pub fn leading_comments_slice(&self, pos: SourcePos) -> &[Comment<'a>] {
    self.comments_at(&self.leading, pos)
  }

  #[inline]
  pub fn trailing_comments_slice(&self, pos: SourcePos) -> &[Comment<'a>] {
    self.comments_at(&self.trailing, pos)
  }

  #[inline(always)]
  fn comments_at(&self, map: &CommentMap, pos: SourcePos) -> &[Comment<'a>] {
    if map.has_comments(pos) { self.existing_comments_at(map, pos) } else { &[] }
  }

  #[cold]
  fn existing_comments_at(&self, map: &CommentMap, pos: SourcePos) -> &[Comment<'a>] {
    match map.ranges.get(&pos) {
      Some(&(start, end)) => &self.comments[start as usize..end as usize],
      None => &[],
    }
  }
}

/// Map of position to a range of comment indexes.
///
/// Nearly every position that's looked up doesn't have comments, so a bit
/// per position is checked before looking in the map.
#[derive(Default)]
struct CommentMap {
  has_comments: Vec<u64>,
  ranges: FxHashMap<SourcePos, (u32, u32)>,
}

impl CommentMap {
  #[inline(always)]
  fn has_comments(&self, pos: SourcePos) -> bool {
    match self.has_comments.get(pos.as_index() / 64) {
      Some(word) => word & (1 << (pos.as_index() % 64)) != 0,
      None => false,
    }
  }

  fn insert(&mut self, pos: SourcePos, range: (u32, u32)) {
    let word_index = pos.as_index() / 64;
    if word_index >= self.has_comments.len() {
      self.has_comments.resize(word_index + 1, 0);
    }
    self.has_comments[word_index] |= 1 << (pos.as_index() % 64);
    self.ranges.insert(pos, range);
  }
}

/// Gets the comments between each pair of tokens, which are the leading comments
/// at the start of the token after them and the trailing comments at the end of
/// the token before them.
///
/// The comments before the first token are leading comments of it (or of the
/// start of the file when there are no tokens) and the comments after the last
/// token are trailing comments of it.
fn attach_comments(comments: &[Comment], tokens: &[TokenAndSpan]) -> (CommentMap, CommentMap) {
  let mut leading = CommentMap::default();
  let mut trailing = CommentMap::default();
  let mut comment_index = 0;
  let mut token_index = 0;
  while comment_index < comments.len() {
    let comment_start = comments[comment_index].start;
    // find the token after the comment
    while token_index < tokens.len() && tokens[token_index].start <= comment_start {
      token_index += 1;
    }
    let next = tokens.get(token_index);
    // a comment within a token (ex. in jsx text) isn't between tokens
    if token_index > 0 && tokens[token_index - 1].end > comment_start {
      comment_index += 1;
      continue;
    }
    let range_start = comment_index as u32;
    while comment_index < comments.len() && next.is_none_or(|next| comments[comment_index].start < next.start) {
      comment_index += 1;
    }
    let range = (range_start, comment_index as u32);
    match next {
      Some(next) => {
        leading.insert(next.start, range);
      }
      None if tokens.is_empty() => {
        leading.insert(SourcePos::START, range);
      }
      None => {}
    }
    if token_index > 0 {
      trailing.insert(tokens[token_index - 1].end, range);
    }
  }
  (leading, trailing)
}

/// An iterator over slices of comments.
///
/// There's usually at most two slices (the trailing comments of a token and the leading
/// comments of the token after it), so this only allocates for more.
#[derive(Clone)]
pub struct CommentsIterator<'a> {
  /// Only empty when there are no more comments.
  first: &'a [Comment<'a>],
  /// The slice after the first one, which is empty when there isn't one.
  second: &'a [Comment<'a>],
  /// The non-empty slices after the second one.
  rest: Vec<&'a [Comment<'a>]>,
}

impl<'a> CommentsIterator<'a> {
  #[inline]
  pub fn empty() -> Self {
    Self::new(&[])
  }

  #[inline]
  pub fn new(comments: &'a [Comment<'a>]) -> Self {
    Self {
      first: comments,
      second: &[],
      rest: Vec::new(),
    }
  }

  #[inline]
  pub fn push_slice(&mut self, comments: &'a [Comment<'a>]) {
    if comments.is_empty() {
      return;
    }
    if self.is_empty() {
      self.first = comments;
    } else if self.second.is_empty() {
      self.second = comments;
    } else {
      self.rest.push(comments);
    }
  }

  pub fn extend(&mut self, iterator: CommentsIterator<'a>) {
    if iterator.is_empty() {
      return;
    }
    if self.is_empty() {
      *self = iterator;
    } else {
      self.push_slice(iterator.first);
      self.push_slice(iterator.second);
      self.rest.extend(iterator.rest);
    }
  }

  /// Gets if there are no comments remaining.
  #[inline]
  pub fn is_empty(&self) -> bool {
    self.first.is_empty()
  }

  #[inline]
  pub fn peek_last_comment(&self) -> Option<&'a Comment<'a>> {
    self.last_slice().last()
  }

  #[inline]
  fn last_slice(&self) -> &'a [Comment<'a>] {
    match self.rest.last() {
      Some(last_slice) => last_slice,
      None if self.second.is_empty() => self.first,
      None => self.second,
    }
  }
}

impl<'a> Iterator for CommentsIterator<'a> {
  type Item = &'a Comment<'a>;

  #[inline]
  fn next(&mut self) -> Option<Self::Item> {
    let (comment, remaining) = self.first.split_first()?;
    self.first = remaining;
    if remaining.is_empty() {
      self.first = self.second;
      self.second = if self.rest.is_empty() { &[] } else { self.rest.remove(0) };
    }
    Some(comment)
  }

  fn size_hint(&self) -> (usize, Option<usize>) {
    let count = self.first.len() + self.second.len() + self.rest.iter().map(|slice| slice.len()).sum::<usize>();
    (count, Some(count))
  }
}

impl DoubleEndedIterator for CommentsIterator<'_> {
  fn next_back(&mut self) -> Option<Self::Item> {
    let Some(last_slice) = self.rest.last_mut() else {
      let last_slice = if self.second.is_empty() { &mut self.first } else { &mut self.second };
      let (comment, remaining) = last_slice.split_last()?;
      *last_slice = remaining;
      return Some(comment);
    };
    let (comment, remaining) = last_slice.split_last()?;
    *last_slice = remaining;
    if remaining.is_empty() {
      self.rest.pop();
    }
    Some(comment)
  }
}

#[cfg(test)]
mod test {
  use oxc_parser::Kind;

  use super::*;

  #[test]
  fn attach_comments_handles_token_at_comment_start() {
    let comments = [Comment {
      kind: CommentKind::Line,
      start: SourcePos::new(0),
      end: SourcePos::new(4),
      text: " c",
      index: 0,
    }];
    let zero_len_token = [TokenAndSpan {
      kind: Kind::Semicolon,
      start: SourcePos::new(0),
      end: SourcePos::new(0),
    }];
    let (_, trailing) = attach_comments(&comments, &zero_len_token);
    assert_eq!(trailing.ranges.get(&SourcePos::new(0)), Some(&(0, 1)));

    let overlapping_token = [TokenAndSpan {
      kind: Kind::JSXText,
      start: SourcePos::new(0),
      end: SourcePos::new(10),
    }];
    let (leading, trailing) = attach_comments(&comments, &overlapping_token);
    assert!(leading.ranges.is_empty());
    assert!(trailing.ranges.is_empty());
  }
}
