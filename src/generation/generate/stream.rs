//! Generates the statements of a large file, and of the large function bodies directly in those
//! statements, a chunk at a time. Each chunk is printed once it's generated and its arena is
//! reset, so the print items of only a few chunks are in memory at once, which also keeps them
//! in the cache while printing.

use super::*;

/// The length of the source of the statements that are generated and printed together, which
/// is also the length a file or function body needs to be for its statements to be generated
/// a chunk at a time.
///
/// Printing each statement on its own is slower for typical files than printing the whole
/// file at once, while chunks of 128 KB or more were slower and used more memory than 32 KB.
const CHUNK_LEN: u32 = 32 * 1024;

/// The state for generating the statements of large lists a chunk at a time.
pub(crate) struct Streaming {
  print_options: PrintOptions,
  chunk_len: u32,
  /// The pool to create the arenas of the chunks from.
  arena_pool: Option<ArenaPool>,
  /// Why a chunk couldn't be printed on its own, in which case the file needs to be formatted
  /// without generating it in chunks.
  pub error: Option<PrintPartError>,
}

impl Streaming {
  pub fn new(print_options: PrintOptions, arena_pool: Option<ArenaPool>) -> Self {
    Self {
      print_options,
      chunk_len: chunk_len(),
      arena_pool,
      error: None,
    }
  }

  pub fn print_options(&self) -> &PrintOptions {
    &self.print_options
  }
}

/// Statements that are generated a chunk at a time.
#[derive(Clone, Copy)]
pub(crate) struct StreamedList {
  /// The start of the program or function body the statements are in.
  owner_start: SourcePos,
  /// The indentation level the statements are printed at.
  indent_level: u8,
}

/// Whether the file is large enough for its statements to be generated a chunk at a time.
pub(crate) fn is_streamed_file(program: ProgramInfo) -> bool {
  program.text().len() >= chunk_len() as usize
}

/// Generates the statements of the program, a chunk at a time when generating a large file
/// with streaming.
pub(super) fn gen_program_statements<'a>(range: SourceRange, stmts: BumpVec<'a, Node<'a>>, context: &mut Context<'a>) -> PrintItems<'a> {
  let list = u8::try_from(context.config.file_indent_level)
    .ok()
    .filter(|_| {
      context
        .streaming
        .as_ref()
        .is_some_and(|streaming| range.end - range.start >= streaming.chunk_len as usize)
        && has_statement(stmts.iter().copied())
    })
    .map(|indent_level| StreamedList {
      owner_start: range.start,
      indent_level,
    });
  match list {
    Some(list) => gen_streamed_statements(list, range, stmts, context),
    None => gen_statements(range, stmts, context),
  }
}

/// Gets the statements of a function body to generate a chunk at a time, which is when it's
/// large and its function is directly in statements generated a chunk at a time, so the
/// indentation of its statements is known before it's printed.
///
/// This needs to be called before the body's block is generated, since that takes whether
/// the body of an immediately invoked function expression is indented.
pub(super) fn get_function_body_streamed_list<'a>(node: &'a FunctionBody<'a>, context: &Context<'a>) -> Option<StreamedList> {
  let parent_list = context.streamed_list?;
  let streaming = context.streaming.as_ref()?;
  if node.span.size() < streaming.chunk_len || streaming.error.is_some() {
    return None;
  }
  let mut child = node.into_node();
  for ancestor in node.into_node().ancestors(context.program) {
    match ancestor {
      Node::Program(_) | Node::FunctionBody(_) if ancestor.start() == parent_list.owner_start => break,
      // the arguments may be indented when they go on their own lines, so only the callee
      Node::CallExpression(call) if call.callee.range() == child.range() => {}
      Node::Function(_)
      | Node::ArrowFunctionExpression(_)
      | Node::ParenthesizedExpression(_)
      | Node::ExpressionStatement(_)
      | Node::ExportNamedDeclaration(_)
      | Node::ExportDeclaration(_)
      | Node::ExportDefaultDeclaration(_) => {}
      _ => return None,
    }
    child = ancestor;
  }
  if node.directives.is_empty() && !has_statement(node.statements.iter().map(|stmt| stmt.into_node())) {
    return None;
  }
  let indent_level = if context.skip_iife_body_indent {
    parent_list.indent_level
  } else {
    parent_list.indent_level.checked_add(1)?
  };
  Some(StreamedList {
    owner_start: node.start(),
    indent_level,
  })
}

/// Generates the statements a chunk at a time, returning their printed text.
pub(super) fn gen_streamed_statements<'a>(
  list: StreamedList,
  inner_range: SourceRange,
  stmts: BumpVec<'a, Node<'a>>,
  context: &mut Context<'a>,
) -> PrintItems<'a> {
  let streaming = context.streaming.as_ref().unwrap();
  let chunk_len = streaming.chunk_len as usize;
  let mut arena = match &streaming.arena_pool {
    Some(arena_pool) => arena_pool.create_arena(),
    None => Arena::new(),
  };
  // the printed text is usually about as long as the statements
  let len = inner_range.end - inner_range.start;
  let mut printed = PrintedText::new(list.indent_level, len + len / 8);
  let mut generator = StmtsGenerator::new(inner_range, stmts, context);
  let result = gen_chunks(list, chunk_len, &mut generator, &mut arena, &mut printed, context);
  drop(arena);
  let mut items = PrintItems::new(context.arena);
  match result {
    Ok(()) => {
      #[cfg(test)]
      test::STREAMED_LISTS.set(test::STREAMED_LISTS.get() + 1);
      items.push_printed_text(&printed)
    }
    Err(error) => context.streaming.as_mut().unwrap().error = Some(error),
  }
  items
}

fn gen_chunks<'a>(
  list: StreamedList,
  chunk_len: usize,
  generator: &mut StmtsGenerator<'a>,
  arena: &mut Arena,
  printed: &mut PrintedText,
  context: &mut Context<'a>,
) -> Result<(), PrintPartError> {
  while let Some(stmt_group) = generator.next_group() {
    if stmt_group.kind != StmtGroupKind::Other {
      // the statements of the group are sorted, so they're generated at once
      context.gen_chunk(arena, list, printed, |context, _| generator.gen_group(stmt_group, context))?;
      continue;
    }
    let mut state = None;
    let mut nodes = stmt_group.nodes.iter().copied().enumerate().peekable();
    while let Some((_, first_node)) = nodes.peek() {
      let chunk_start = first_node.start();
      context.gen_chunk(arena, list, printed, |context, _| {
        let mut items = PrintItems::new(context.arena);
        let state = match &mut state {
          Some(state) => state,
          None => {
            let (start_items, group_state) = generator.start_group(&stmt_group, context);
            items.extend(start_items);
            state.insert(group_state)
          }
        };
        for (i, node) in nodes.by_ref() {
          let generated = generator.gen_stmt(state, i, node, context);
          if let Some(separator) = generated.separator {
            items.extend(separator);
          }
          items.extend(generated.items);
          if node.end() - chunk_start >= chunk_len {
            break;
          }
        }
        items
      })?;
    }
  }
  context.gen_chunk(arena, list, printed, |context, _| generator.gen_end(context))
}

/// Whether there's a statement other than an empty statement, which is needed for the
/// conditions around the statements that look ahead at whether they printed anything.
fn has_statement<'a>(mut stmts: impl Iterator<Item = Node<'a>>) -> bool {
  stmts.any(|stmt| !matches!(stmt, Node::EmptyStatement(_)))
}

fn chunk_len() -> u32 {
  #[cfg(test)]
  if let Some(chunk_len) = test::CHUNK_LEN.get() {
    return chunk_len;
  }
  CHUNK_LEN
}

#[cfg(test)]
pub(crate) mod test {
  use std::cell::Cell;

  use crate::configuration::Configuration;
  use crate::configuration::ConfigurationBuilder;
  use crate::*;

  thread_local! {
    pub(super) static CHUNK_LEN: Cell<Option<u32>> = const { Cell::new(None) };
    pub(super) static STREAMED_LISTS: Cell<usize> = const { Cell::new(0) };
    pub(crate) static FALLBACKS: Cell<usize> = const { Cell::new(0) };
  }

  #[test]
  fn should_stream_statements() {
    assert_streamed("let a  =  1;\nlet b = 2;\n\n\nfunction c() {\n}\n", 1);
  }

  #[test]
  fn should_keep_blank_lines_and_comments_between_chunks() {
    assert_streamed(
      "// leading\n\nlet a = 1; // trailing a\n\n/* b */ let b = 2; // trailing b\n// own line\n\n\nlet c = 3;\n// last\n\n/* end */\n",
      1,
    );
    assert_streamed("a();\n;\n// after empty\n;\nb(); /* c */ /* d */ // e\n", 1);
  }

  #[test]
  fn should_stream_imports_and_exports_as_groups() {
    assert_streamed(
      "import { b } from \"./b\";\nimport { a } from \"./a\";\n\nexport * from \"./d\";\nexport * from \"./c\";\nconst x = 1;\nexport { x };\n",
      1,
    );
  }

  #[test]
  fn should_stream_function_bodies() {
    // the function declaration and the body of the immediately invoked function
    assert_streamed(
      "function a() {\n  let b = 1;\n\n  function c() {\n    return b;\n  }\n}\n(function () {\n  var d = 1;\n  d++;\n})();\n(() => {\n  e();\n})();\n",
      5,
    );
    // the body is indented by the call's argument, so isn't streamed
    assert_streamed("call(function () {\n  a();\n});\nconst b = function () {\n  c();\n};\n", 1);
  }

  #[test]
  fn should_stream_exported_function_bodies() {
    assert_streamed(
      "import { a } from \"./a\";\n\nexport function b() {\n  const c = 1;\n  function d() {\n    return c;\n  }\n}\n",
      3,
    );
    assert_streamed("export default function () {\n  a();\n}\n", 2);
    assert_streamed("export default async function* b() {\n  c();\n}\n", 2);
  }

  #[test]
  fn should_not_stream_empty_bodies() {
    assert_streamed(
      "function a() {}\nfunction b() {\n  ;\n}\nfunction c() {\n  // comment\n}\nfunction d() {\n  ;;\n  // comment\n}\n",
      1,
    );
  }

  #[test]
  fn should_not_stream_files_without_statements() {
    assert_streamed("// only a comment\n\n/* and another */\n", 0);
    assert_streamed("", 0);
    assert_streamed(";\n;\n", 0);
  }

  #[test]
  fn should_stream_after_a_hashbang() {
    assert_streamed("#!/usr/bin/env node\n\nlet a = 1;\nlet b = 2;\n", 1);
    assert_streamed("#!/usr/bin/env node\n// comment\n", 0);
  }

  #[test]
  fn should_stream_with_a_file_indent_level() {
    let config = ConfigurationBuilder::new().file_indent_level(2).build();
    assert_streamed_with("let a  =  1;\nfunction b() {\nreturn 1;\n}\n", &config, 2);
  }

  #[test]
  fn should_stream_with_tabs_and_crlf() {
    let config = ConfigurationBuilder::new().use_tabs(true).build();
    assert_streamed_with("function b() {\r\nreturn 1;\r\n}\r\nlet a  =  1;\r\n", &config, 2);
  }

  #[test]
  fn should_strip_the_bom_when_streaming() {
    assert_streamed("\u{FEFF}let a  =  1;\nlet b = 2;\n", 1);
  }

  #[test]
  fn should_fall_back_when_a_chunk_cannot_be_printed_on_its_own() {
    // the blank lines kept at the start of the body depend on whether it printed anything
    let config = ConfigurationBuilder::new().block_padding(configuration::BlockPadding::Maintain).build();
    let text = "function a() {\n\n  b();\n\n}\nc();\n";
    let (streamed, fallbacks) = format_with_chunk_len(text, &config, 1);
    assert_eq!(fallbacks, 1);
    assert_eq!(streamed, format_with_chunk_len(text, &config, u32::MAX).0);
  }

  #[test]
  fn should_stream_when_formatting_a_range() {
    let config = ConfigurationBuilder::new().build();
    let text = "let a  =  1;\nfunction b() {\n  let c  =  2;\n  let d  =  3;\n}\nlet e  =  4;\n";
    let range_start = text.find("let c").unwrap();
    let format_range = |chunk_len| {
      CHUNK_LEN.set(Some(chunk_len));
      let result = format_text_range(
        FormatTextOptions {
          path: std::path::Path::new("file.ts"),
          extension: None,
          text: text.into(),
          config: &config,
          external_formatter: None,
          arena_pool: None,
          allocator_pool: None,
        },
        range_start..range_start + 10,
      )
      .unwrap();
      CHUNK_LEN.set(None);
      result
    };
    let expected = format_range(u32::MAX);
    assert_eq!(
      expected.as_deref(),
      Some("let a  =  1;\nfunction b() {\n  let c = 2;\n  let d  =  3;\n}\nlet e  =  4;\n")
    );
    STREAMED_LISTS.set(0);
    assert_eq!(format_range(1), expected);
    assert!(STREAMED_LISTS.get() > 0);
  }

  #[test]
  fn should_reuse_arenas_from_the_pool() {
    let config = ConfigurationBuilder::new().build();
    let arena_pool = dprint_core::formatting::ArenaPool::new();
    let text = "function a() {\nb();\n}\nlet c  =  1;\n";
    for _ in 0..2 {
      CHUNK_LEN.set(Some(1));
      let result = format(text, &config, Some(&arena_pool));
      CHUNK_LEN.set(None);
      assert_eq!(result, "function a() {\n  b();\n}\nlet c = 1;\n");
    }
  }

  fn assert_streamed(text: &str, streamed_lists: usize) {
    assert_streamed_with(text, &ConfigurationBuilder::new().build(), streamed_lists);
  }

  fn assert_streamed_with(text: &str, config: &Configuration, streamed_lists: usize) {
    let expected = format_with_chunk_len(text, config, u32::MAX).0;
    STREAMED_LISTS.set(0);
    let (streamed, fallbacks) = format_with_chunk_len(text, config, 1);
    assert_eq!(streamed, expected);
    assert_eq!(fallbacks, 0);
    assert_eq!(STREAMED_LISTS.get(), streamed_lists);
  }

  fn format_with_chunk_len(text: &str, config: &Configuration, chunk_len: u32) -> (String, usize) {
    CHUNK_LEN.set(Some(chunk_len));
    FALLBACKS.set(0);
    let result = format(text, config, None);
    CHUNK_LEN.set(None);
    (result, FALLBACKS.get())
  }

  fn format(text: &str, config: &Configuration, arena_pool: Option<&dprint_core::formatting::ArenaPool>) -> String {
    format_text(FormatTextOptions {
      path: std::path::Path::new("file.ts"),
      extension: None,
      text: text.into(),
      config,
      external_formatter: None,
      arena_pool,
      allocator_pool: None,
    })
    .unwrap()
    .unwrap_or_else(|| text.to_string())
  }
}
