//! Generates the statements of a large file, and of the large function bodies directly in those
//! statements, a chunk at a time. Each chunk is printed once it's generated and its arena is
//! reset, so the print items of only a few chunks are in memory at once, which also keeps them
//! in the cache while printing.

use dprint_core::formatting::PrintPartError;
use dprint_core::formatting::PrintedText;

use super::*;

/// The length of the source of the statements that are generated and printed together, which
/// is also the length a file or function body needs to be for its statements to be generated
/// a chunk at a time.
///
/// Printing each statement on its own is slower for typical files than printing the whole
/// file at once, while chunks of 128 KB or more were slower and used more memory than 32 KB.
const CHUNK_LEN: u32 = 32 * 1024;

/// Formats a large file with the statements of its large lists generated and printed a chunk at
/// a time, which uses much less memory.
///
/// Returns `None` when the file isn't large or a chunk couldn't be printed on its own, in which
/// case the file needs to be formatted at once instead.
pub(crate) fn format_streamed<'a>(
  arena: &'a Arena,
  arena_pool: &'a ArenaPool,
  program: ProgramInfo<'a>,
  config: &'a Configuration,
  external_formatter: Option<&'a ExternalFormatter<'a>>,
  print_options: &'a PrintOptions,
) -> crate::Result<Option<String>> {
  let chunk_len = chunk_len();
  if program.text().len() < chunk_len as usize {
    return Ok(None);
  }
  let streaming = Streaming {
    print_options,
    arena_pool,
    chunk_len,
    error: Cell::new(None),
  };
  let print_items = generate_with_streaming(arena, program, config, external_formatter, Some(&streaming));
  let mut printed = PrintedText::new(0, print_options.output_capacity);
  let result = match streaming.error.get() {
    Some(error) => Err(error),
    None => printed.print(print_items?, print_options),
  };
  match result {
    Ok(()) => Ok(Some(printed.into_text())),
    // falling back would hide the problem when testing streaming
    Err(error) if CHUNK_LEN_OVERRIDE.get().is_some() => Err(format!("Streaming fell back to formatting the file at once: {error}").into()),
    Err(_) => Ok(None),
  }
}

/// Runs the function with the statements of the lists that are at least the length long generated
/// and printed a chunk of about that length at a time, and with formatting erroring instead of
/// falling back to formatting the file at once when a chunk can't be printed on its own.
///
/// This is for testing streaming. A length of 0 streams every list of statements that can be
/// streamed, with a chunk for each statement.
#[doc(hidden)]
pub fn with_streaming_chunk_len<T>(chunk_len: u32, run: impl FnOnce() -> T) -> T {
  let previous = CHUNK_LEN_OVERRIDE.replace(Some(chunk_len));
  let result = run();
  CHUNK_LEN_OVERRIDE.set(previous);
  result
}

/// The state for generating the statements of large lists a chunk at a time.
pub(crate) struct Streaming<'a> {
  print_options: &'a PrintOptions,
  /// The pool to create the arenas of the chunks from.
  arena_pool: &'a ArenaPool,
  chunk_len: u32,
  /// Why a chunk couldn't be printed on its own, which stops generating the file in chunks.
  error: Cell<Option<PrintPartError>>,
}

/// Statements that are generated a chunk at a time.
#[derive(Clone, Copy)]
pub(crate) struct StreamedList<'a> {
  streaming: &'a Streaming<'a>,
  /// The start of the program or function body the statements are in.
  owner_start: SourcePos,
  /// The indentation level the statements are printed at.
  indent_level: u8,
}

/// Generates the statements of the program, a chunk at a time when streaming a large program.
pub(super) fn gen_program_statements<'a>(range: SourceRange, stmts: BumpVec<'a, Node<'a>>, context: &mut Context<'a>) -> PrintItems<'a> {
  match get_program_streamed_list(range, &stmts, context) {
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
pub(super) fn get_function_body_streamed_list<'a>(node: &'a FunctionBody<'a>, context: &Context<'a>) -> Option<StreamedList<'a>> {
  let parent_list = context.streamed_list?;
  if node.span.size() < parent_list.streaming.chunk_len {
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
  // the blank lines kept after the open brace depend on whether the statements printed
  // anything, which would look ahead past their printed text
  if get_function_body_padding(node, context).start > 0 {
    return None;
  }
  let indent_level = if context.skip_iife_body_indent {
    parent_list.indent_level
  } else {
    parent_list.indent_level.checked_add(1)?
  };
  Some(StreamedList {
    streaming: parent_list.streaming,
    owner_start: node.start(),
    indent_level,
  })
}

/// Generates the statements a chunk at a time, returning their printed text.
pub(super) fn gen_streamed_statements<'a>(
  list: StreamedList<'a>,
  inner_range: SourceRange,
  stmts: BumpVec<'a, Node<'a>>,
  context: &mut Context<'a>,
) -> PrintItems<'a> {
  let mut items = PrintItems::new(context.arena);
  match print_chunks(list, inner_range, stmts, context) {
    Ok(printed) => {
      #[cfg(test)]
      test::STREAMED_LISTS.set(test::STREAMED_LISTS.get() + 1);
      items.push_printed_text(&printed);
    }
    // the file is formatted again at once, so the statements are left out
    Err(error) => list.streaming.error.set(Some(error)),
  }
  items
}

fn get_program_streamed_list<'a>(range: SourceRange, stmts: &[Node<'a>], context: &Context<'a>) -> Option<StreamedList<'a>> {
  let streaming = context.streaming?;
  if range.end - range.start < streaming.chunk_len as usize || !has_statement(stmts.iter().copied()) {
    return None;
  }
  Some(StreamedList {
    streaming,
    owner_start: range.start,
    // the indentation level of printed text is a byte
    indent_level: u8::try_from(context.config.file_indent_level).ok()?,
  })
}

fn get_function_body_padding<'a>(node: &'a FunctionBody<'a>, context: &Context<'a>) -> BlockPaddingBlankLines {
  let range = node.range();
  get_block_padding_blank_lines(
    SourceRange::new(range.start, range.start + 1),
    SourceRange::new(range.end - 1, range.end),
    get_function_body_block_padding(node, context),
    context,
  )
}

fn print_chunks<'a>(
  list: StreamedList<'a>,
  inner_range: SourceRange,
  stmts: BumpVec<'a, Node<'a>>,
  context: &mut Context<'a>,
) -> Result<PrintedText, PrintPartError> {
  let mut printer = ChunkPrinter::new(list, inner_range);
  let mut generator = StmtsGenerator::new(inner_range, stmts, context);
  while let Some(stmt_group) = generator.next_group() {
    if stmt_group.kind == StmtGroupKind::Other {
      print_other_group_chunks(&mut printer, &mut generator, stmt_group, context)?;
    } else {
      // the imports or exports are generated at once since they can be sorted
      printer.print(&mut generator, context, |generator, context| generator.gen_group(stmt_group, context))?;
    }
  }
  printer.print(&mut generator, context, |generator, context| generator.gen_end(context))?;
  Ok(printer.printed)
}

/// Prints the statements of a group of other statements in chunks whose source is at least the
/// chunk length, except for the last one.
fn print_other_group_chunks<'a>(
  printer: &mut ChunkPrinter<'a>,
  generator: &mut StmtsGenerator<'a>,
  stmt_group: StmtGroup<'a>,
  context: &mut Context<'a>,
) -> Result<(), PrintPartError> {
  let options = generator.start_other_group(&stmt_group);
  let nodes = &stmt_group.nodes;
  let chunk_len = printer.list.streaming.chunk_len as usize;
  let mut chunk_start_index = 0;
  while chunk_start_index < nodes.len() {
    let chunk_start = nodes[chunk_start_index].start();
    let mut chunk_end_index = match nodes[chunk_start_index..].iter().position(|node| node.end() - chunk_start >= chunk_len) {
      Some(index) => chunk_start_index + index + 1,
      None => nodes.len(),
    };
    // the comments after an empty statement go on the line of the statement before it when it's
    // on that line (ex. `a();; // c`, see `gen_empty_stmt_or_member_comments`), so it's printed
    // with that statement
    while chunk_end_index < nodes.len()
      && matches!(nodes[chunk_end_index], Node::EmptyStatement(_))
      && nodes[chunk_end_index].start_line_fast(context.program) == nodes[chunk_end_index - 1].end_line_fast(context.program)
    {
      chunk_end_index += 1;
    }
    printer.print(generator, context, |generator, context| {
      let mut items = PrintItems::new(context.arena);
      for (i, node) in nodes.iter().enumerate().take(chunk_end_index).skip(chunk_start_index) {
        let generated = generator.gen_stmt(&options, i, *node, context);
        items.extend(generated.separator);
        items.extend(generated.items);
      }
      items
    })?;
    chunk_start_index = chunk_end_index;
  }
  Ok(())
}

/// Prints the statements of a list a chunk at a time, generating each chunk in an arena that's
/// reset once the chunk is printed.
struct ChunkPrinter<'a> {
  list: StreamedList<'a>,
  arena: Arena,
  printed: PrintedText,
}

impl<'a> ChunkPrinter<'a> {
  fn new(list: StreamedList<'a>, inner_range: SourceRange) -> Self {
    let arena = list.streaming.arena_pool.create_arena();
    // the printed text is usually about as long as the statements
    let len = inner_range.end - inner_range.start;
    Self {
      list,
      arena,
      printed: PrintedText::new(list.indent_level, len + len / 8),
    }
  }

  /// Generates the print items of a chunk with a context for the chunk, then prints them as the
  /// next part of the text.
  ///
  /// The generator is passed to `gen_items` for the lifetime of the chunk, which tells the compiler
  /// that what it has from the program outlives the chunk, while that lifetime being higher-ranked
  /// ensures nothing from the chunk outlives the arena being reset.
  fn print(
    &mut self,
    generator: &mut StmtsGenerator<'a>,
    context: &mut Context<'a>,
    gen_items: impl for<'c> FnOnce(&'c mut StmtsGenerator<'a>, &mut Context<'c>) -> PrintItems<'c>,
  ) -> Result<(), PrintPartError> {
    let mut chunk = context.start_chunk(&self.arena, self.list);
    let items = gen_items(generator, &mut chunk);
    let streaming = self.list.streaming;
    let result = match streaming.error.get() {
      // a list of statements in the chunk couldn't be printed on its own
      Some(error) => Err(error),
      None => self.printed.print(items, streaming.print_options),
    };
    context.finish_chunk(chunk);
    self.arena.reset();
    result
  }
}

/// Whether there's a statement other than an empty statement, which is needed for the
/// conditions around the statements that look ahead at whether they printed anything.
fn has_statement<'a>(mut stmts: impl Iterator<Item = Node<'a>>) -> bool {
  stmts.any(|stmt| !matches!(stmt, Node::EmptyStatement(_)))
}

fn chunk_len() -> u32 {
  CHUNK_LEN_OVERRIDE.get().unwrap_or(CHUNK_LEN)
}

thread_local! {
  /// The chunk length to use instead of `CHUNK_LEN` (see `with_streaming_chunk_len`).
  static CHUNK_LEN_OVERRIDE: Cell<Option<u32>> = const { Cell::new(None) };
}

#[cfg(test)]
mod test {
  use std::cell::Cell;

  use crate::configuration::Configuration;
  use crate::configuration::ConfigurationBuilder;
  use crate::*;

  thread_local! {
    pub(super) static STREAMED_LISTS: Cell<usize> = const { Cell::new(0) };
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
  fn should_not_stream_function_bodies_with_padding_after_the_open_brace() {
    // the blank lines after the open brace depend on whether the statements printed anything
    let config = ConfigurationBuilder::new().block_padding(configuration::BlockPadding::Maintain).build();
    assert_streamed_with("function a() {\n\n  b();\n}\nc();\n", &config, 1);
    assert_streamed_with("function a() {\n  b();\n\n}\nc();\n", &config, 2);
    let config = ConfigurationBuilder::new()
      .block_padding(configuration::BlockPadding::Always)
      .function_expression_block_padding(configuration::BlockPadding::Remove)
      .build();
    assert_streamed_with("function a() {\n  b();\n}\n(function () {\n  c();\n})();\n", &config, 2);
  }

  #[test]
  fn should_stream_when_formatting_a_range() {
    let config = ConfigurationBuilder::new().build();
    let text = "let a  =  1;\nfunction b() {\n  let c  =  2;\n  let d  =  3;\n}\nlet e  =  4;\n";
    let range_start = text.find("let c").unwrap();
    let format_range = |chunk_len| {
      with_streaming_chunk_len(chunk_len, || {
        format_text_range(
          FormatTextOptions {
            path: std::path::Path::new("file.ts"),
            extension: None,
            text,
            config: &config,
            external_formatter: None,
            memory: &crate::FormatMemory::new(),
          },
          range_start..range_start + 10,
        )
        .unwrap()
      })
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
  fn should_reuse_the_memory_of_the_arenas() {
    let config = ConfigurationBuilder::new().build();
    let memory = crate::FormatMemory::new();
    let text = "function a() {\nb();\n}\nlet c  =  1;\n";
    for _ in 0..2 {
      let result = with_streaming_chunk_len(1, || format(text, &config, &memory));
      assert_eq!(result, "function a() {\n  b();\n}\nlet c = 1;\n");
    }
  }

  fn assert_streamed(text: &str, streamed_lists: usize) {
    assert_streamed_with(text, &ConfigurationBuilder::new().build(), streamed_lists);
  }

  fn assert_streamed_with(text: &str, config: &Configuration, streamed_lists: usize) {
    let expected = format_with_chunk_len(text, config, u32::MAX);
    STREAMED_LISTS.set(0);
    assert_eq!(format_with_chunk_len(text, config, 1), expected);
    assert_eq!(STREAMED_LISTS.get(), streamed_lists);
  }

  fn format_with_chunk_len(text: &str, config: &Configuration, chunk_len: u32) -> String {
    with_streaming_chunk_len(chunk_len, || format(text, config, &crate::FormatMemory::new()))
  }

  fn format(text: &str, config: &Configuration, memory: &crate::FormatMemory) -> String {
    format_text(FormatTextOptions {
      path: std::path::Path::new("file.ts"),
      extension: None,
      text,
      config,
      external_formatter: None,
      memory,
    })
    .unwrap()
    .unwrap_or_else(|| text.to_string())
  }
}
