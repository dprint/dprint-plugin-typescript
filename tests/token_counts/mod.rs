//! Counts the tokens and comments of some code in order to check that formatting doesn't lose any.

use std::collections::BTreeMap;

use oxc_ast::ast::Program;
use oxc_parser::Token;

/// Gets the number of times each token and comment is in the program, leaving out what
/// formatting is free to add, remove, or change (ex. parens and the kind of quotes).
pub fn count(program: &Program, tokens: &[Token]) -> BTreeMap<String, usize> {
  let text = program.source_text;
  let mut counts = BTreeMap::new();
  let mut add = |text: String| {
    if !text.is_empty() {
      *counts.entry(text).or_default() += 1;
    }
  };
  let mut previous_text = "";
  for token in tokens.iter().filter(|token| !token.kind().is_eof()) {
    let text = &text[token.start() as usize..token.end() as usize];
    let previous_text = std::mem::replace(&mut previous_text, text);
    let is_ignored = match text {
      "," | ";" | "(" | ")" | "{" | "}" => true,
      // the operator before the first type of a union or intersection type
      "|" | "&" => matches!(
        previous_text,
        "" | "=" | ":" | "(" | "," | "<" | "[" | "=>" | "|" | "&" | "?" | "extends" | "as" | "is"
      ),
      // a jsx space expression (ex. `{" "}`)
      "\" \"" | "' '" => true,
      // identifiers might have their escapes removed
      _ => text.contains('\\') && !text.starts_with(['"', '\'', '`', '/', '}']),
    };
    if is_ignored {
      continue;
    }
    add(match text.chars().next() {
      Some('"' | '\'') if text.len() > 1 => normalize_escapes(&text[1..text.len() - 1]),
      _ => collapse_whitespace(text),
    });
  }
  for comment in program.comments.iter() {
    let text = &text[comment.span.start as usize..comment.span.end as usize];
    let text = text.trim_start_matches("<!--").trim_start_matches("-->");
    // the stars at the start of the lines of a jsdoc might be added or removed
    let text = text.replace(['/', '*'], " ");
    add(format!("comment: {}", collapse_whitespace(&text)));
  }
  counts
}

/// Gets the tokens and comments that are in the first counts more times than in the second.
pub fn get_lost(before: &BTreeMap<String, usize>, after: &BTreeMap<String, usize>) -> Vec<String> {
  before
    .iter()
    .filter(|(text, count)| after.get(*text).copied().unwrap_or(0) < **count)
    .map(|(text, _)| text.clone())
    .collect()
}

fn collapse_whitespace(text: &str) -> String {
  text.split_whitespace().collect::<Vec<_>>().join(" ")
}

/// Removes the backslashes and carriage returns in a string, since changing the kind of quotes
/// changes what's escaped and the newline kind changes a line continuation.
fn normalize_escapes(text: &str) -> String {
  text.replace(['\\', '\r'], "")
}
