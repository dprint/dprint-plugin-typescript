use std::path::Path;
use std::sync::Arc;

use dprint_core::configuration::resolve_new_line_kind;
use dprint_core::formatting::*;
use oxc_ast::ast::Program;
use oxc_parser::Token;

use crate::Result;
use crate::ast::ProgramData;
use crate::ast::ProgramInfo;

use super::configuration::Configuration;
use super::format_memory::FormatMemory;
pub use super::generation::ExternalFormatter;
use super::generation::format_streamed;
use super::generation::generate;
use super::parsing::ParseOptions;
use super::parsing::ParsedSource;
use super::parsing::parse_program;

pub struct FormatTextOptions<'a> {
  pub path: &'a Path,
  pub extension: Option<&'a str>,
  /// Text of the file. Any byte order mark is stripped before parsing.
  ///
  /// This is an `Arc<str>` because the text has to end up in one in order to
  /// be shared with the ast view, so a caller that already has one saves a copy.
  pub text: Arc<str>,
  pub config: &'a Configuration,
  pub external_formatter: Option<&'a ExternalFormatter<'a>>,
  /// The memory to format with, which is reused between formats.
  pub memory: &'a FormatMemory,
}

/// Formats a file.
///
/// Returns the file text or an error when it failed to parse.
///
/// # Example
///
/// ```
/// use std::path::PathBuf;
/// use dprint_plugin_typescript::*;
/// use dprint_plugin_typescript::configuration::*;
///
/// // build the configuration once
/// let config = ConfigurationBuilder::new()
///     .line_width(80)
///     .prefer_hanging(true)
///     .prefer_single_line(false)
///     .quote_style(QuoteStyle::PreferSingle)
///     .next_control_flow_position(NextControlFlowPosition::SameLine)
///     .build();
///
/// // and the memory to format with, which is reused between files
/// let memory = FormatMemory::new();
///
/// // now format many files (it is recommended to parallelize this)
/// let files_to_format = vec![(PathBuf::from("path/to/file.ts"), "const  t  =  5 ;")];
/// for (file_path, file_text) in files_to_format {
///     let result = format_text(FormatTextOptions {
///         path: &file_path,
///         extension: None,
///         text: file_text.into(),
///         config: &config,
///         external_formatter: None,
///         memory: &memory,
///     });
///     // save result here...
/// }
/// ```
pub fn format_text(options: FormatTextOptions) -> Result<Option<String>> {
  let FormatTextOptions {
    path: file_path,
    extension: file_extension,
    text: file_text,
    config,
    external_formatter,
    memory,
  } = options;
  if super::utils::file_text_has_ignore_comment(&file_text, &config.ignore_file_comment_text) {
    Ok(None)
  } else {
    // stripping the byte order mark is the only thing that copies the text here
    let had_bom = file_text.starts_with('\u{FEFF}');
    let file_text = if had_bom { file_text['\u{FEFF}'.len_utf8()..].into() } else { file_text };
    let parsed_source = parse_program(ParseOptions {
      path: file_path,
      extension: file_extension,
      text: file_text,
      allocator_pool: Some(&memory.allocator_pool),
    })?;
    let formatted = parsed_source.with_program(|program, tokens| inner_format_program(&memory.arena_pool, program, tokens, config, external_formatter))?;
    match formatted {
      Some(new_text) => Ok(Some(new_text)),
      None => {
        if had_bom {
          Ok(Some(parsed_source.text().to_string()))
        } else {
          Ok(None)
        }
      }
    }
  }
}

pub struct FormatParsedSourceOptions<'a> {
  pub source: &'a ParsedSource,
  pub config: &'a Configuration,
  pub external_formatter: Option<&'a ExternalFormatter<'a>>,
  /// The memory to format with, which is reused between formats.
  pub memory: &'a FormatMemory,
}

/// Formats a source already parsed by this crate.
pub fn format_parsed_source(options: FormatParsedSourceOptions) -> Result<Option<String>> {
  let FormatParsedSourceOptions {
    source,
    config,
    external_formatter,
    memory,
  } = options;
  if super::utils::file_text_has_ignore_comment(source.text(), &config.ignore_file_comment_text) {
    return Ok(None);
  }
  source.with_program(|program, tokens| inner_format_program(&memory.arena_pool, program, tokens, config, external_formatter))
}

pub struct FormatProgramOptions<'a> {
  /// The program, which must have been parsed with the options from
  /// [`parse_options`](crate::parsing::parse_options) (ex. with parenthesized
  /// expressions preserved).
  pub program: &'a Program<'a>,
  /// The tokens of the program, which are collected by parsing with
  /// `oxc_parser::config::TokensParserConfig`.
  pub tokens: &'a [Token],
  pub config: &'a Configuration,
  pub external_formatter: Option<&'a ExternalFormatter<'a>>,
  /// The memory to format with, which is reused between formats.
  pub memory: &'a FormatMemory,
}

/// Formats an already parsed program.
///
/// Use this when the source was parsed elsewhere, so that the text does not
/// need to be parsed twice. The program must have been parsed with the tokens
/// collected and with [`parse_options`](crate::parsing::parse_options).
///
/// Note that this does not check for syntax errors. Check that the parser
/// didn't have a fatal error beforehand and that none of its diagnostics are an
/// [`is_unsupported_syntax_error`](crate::is_unsupported_syntax_error).
///
/// Errors when the program is missing some of the text, which happens when the
/// parser drops text while recovering from a syntax error (ex. `10._1;`).
pub fn format_program(options: FormatProgramOptions) -> Result<Option<String>> {
  let FormatProgramOptions {
    program,
    tokens,
    config,
    external_formatter,
    memory,
  } = options;
  if !program.source_text.is_empty() && tokens.is_empty() && (!program.body.is_empty() || !program.directives.is_empty()) {
    return Err("The tokens must be collected in order to format a program.".into());
  }
  if super::utils::file_text_has_ignore_comment(program.source_text, &config.ignore_file_comment_text) {
    return Ok(None);
  }
  // the diagnostics aren't known here, so this is always checked
  if super::parsing::has_text_outside_tokens(program.source_text, program, tokens) {
    return Err("The program is missing text that's not in its tokens or comments, which happens when the parser recovers from a syntax error.".into());
  }
  inner_format_program(&memory.arena_pool, program, tokens, config, external_formatter)
}

#[cfg(feature = "tracing")]
pub fn trace_file(file_path: &Path, file_text: &str, config: &Configuration) -> dprint_core::formatting::TracingResult {
  let parsed_source = parse_program(ParseOptions {
    path: file_path,
    extension: None,
    text: file_text.into(),
    allocator_pool: None,
  })
  .unwrap();
  let arena = Arena::new();
  parsed_source.with_program(|program, tokens| {
    let data = ProgramData::new(program, tokens);
    dprint_core::formatting::trace_printing(
      generate(&arena, ProgramInfo::new(&data), config, None).unwrap(),
      config_to_print_options(file_text, config),
    )
  })
}

fn inner_format_program<'a>(
  arena_pool: &'a ArenaPool,
  program: &'a Program<'a>,
  tokens: &'a [Token],
  config: &'a Configuration,
  external_formatter: Option<&'a ExternalFormatter<'a>>,
) -> Result<Option<String>> {
  let data = ProgramData::new(program, tokens);
  format_program_info(arena_pool, ProgramInfo::new(&data), config, external_formatter)
}

/// Formats a program whose data was already built (ex. along with the child index
/// for range formatting), which saves building it again.
pub(crate) fn format_program_info<'a>(
  arena_pool: &'a ArenaPool,
  program: ProgramInfo<'a>,
  config: &'a Configuration,
  external_formatter: Option<&'a ExternalFormatter<'a>>,
) -> Result<Option<String>> {
  let file_text = program.text();
  let print_options = config_to_print_options(file_text, config);
  let arena = arena_pool.create_arena();
  let result = match format_streamed(&arena, arena_pool, program, config, external_formatter, &print_options)? {
    Some(result) => result,
    None => {
      let print_items = generate(&arena, program, config, external_formatter)?;
      dprint_core::formatting::print(print_items, print_options)
    }
  };
  if is_same_text(&result, file_text) { Ok(None) } else { Ok(Some(result)) }
}

fn config_to_print_options(file_text: &str, config: &Configuration) -> PrintOptions {
  PrintOptions {
    indent_width: config.indent_width,
    max_width: config.line_width,
    use_tabs: config.use_tabs,
    new_line_text: resolve_new_line_kind(file_text, config.new_line_kind),
    // the formatted text is usually about as long as the file text, and a little more covers
    // nearly every file that gets longer (ex. 00_typescript.js gets 9.6% longer)
    output_capacity: file_text.len() + file_text.len() / 8,
  }
}

/// Whether the formatted text is the same as the text, which it usually is since most files are
/// already formatted (and dprint formats its output again to check it's stable).
pub(crate) fn is_same_text(formatted: &str, text: &str) -> bool {
  if cfg!(target_arch = "wasm32") {
    // comparing slices calls `memcmp`, which compares a byte at a time in wasm
    is_same_by_chunks(formatted.as_bytes(), text.as_bytes())
  } else {
    formatted == text
  }
}

/// Whether the bytes are the same, comparing them 16 at a time, since arrays of a known size are
/// compared many bytes at a time.
fn is_same_by_chunks(a: &[u8], b: &[u8]) -> bool {
  if a.len() != b.len() {
    return false;
  }
  let (a_chunks, a_rest) = a.as_chunks::<16>();
  let (b_chunks, b_rest) = b.as_chunks::<16>();
  a_chunks.iter().zip(b_chunks).all(|(a_chunk, b_chunk)| a_chunk == b_chunk) && a_rest == b_rest
}

#[cfg(test)]
mod test {
  use super::*;

  #[test]
  fn compares_by_chunks_like_comparing_slices() {
    let text = (0..100u8).collect::<Vec<_>>();
    for len in 0..text.len() {
      let a = &text[..len];
      assert!(is_same_by_chunks(a, a));
      assert!(!is_same_by_chunks(a, &text[..len + 1]));
      // a difference at every position, so it's in a chunk and in the remainder
      for at in 0..len {
        let mut b = a.to_vec();
        b[at] ^= 1;
        assert!(!is_same_by_chunks(a, &b), "{len} {at}");
      }
    }
  }

  #[test]
  fn strips_bom() {
    for input_text in ["\u{FEFF}const t = 5;\n", "\u{FEFF}const t =   5;"] {
      let config = crate::configuration::ConfigurationBuilder::new().build();
      let result = format_text(FormatTextOptions {
        path: &std::path::PathBuf::from("test.ts"),
        extension: None,
        text: input_text.into(),
        config: &config,
        external_formatter: None,
        memory: &FormatMemory::new(),
      })
      .unwrap()
      .unwrap();
      assert_eq!(result, "const t = 5;\n");
    }
  }

  #[test]
  fn syntax_error_from_external_formatter() {
    let config = crate::configuration::ConfigurationBuilder::new()
      .tagged_template_report_embedded_errors(true)
      .build();
    let result = format_text(FormatTextOptions {
      path: &std::path::PathBuf::from("test.ts"),
      extension: None,
      text: "const content = html`<div>broken html</p>`".into(),
      config: &config,
      external_formatter: Some(&|lang, _text, _config| {
        assert!(matches!(lang, "html"));
        Err("Syntax error from external formatter".into())
      }),
      memory: &FormatMemory::new(),
    });
    assert!(result.is_err());
    assert_eq!(
      result.unwrap_err().to_string(),
      "Error formatting tagged template literal at line 1: Syntax error from external formatter"
    );
  }

  #[test]
  fn syntax_error_from_external_formatter_not_reported() {
    let config = crate::configuration::ConfigurationBuilder::new().build();
    let result = format_text(FormatTextOptions {
      path: &std::path::PathBuf::from("test.ts"),
      extension: None,
      text: "const content = html`<div>broken html</p>`;\n".into(),
      config: &config,
      external_formatter: Some(&|_lang, _text, _config| Err("Syntax error from external formatter".into())),
      memory: &FormatMemory::new(),
    });
    // the template is left as is, so the file text doesn't change
    assert_eq!(result.unwrap(), None);
  }

  #[test]
  fn format_program_errors_when_text_is_missing() {
    // the parser recovers from this by dropping the number
    let allocator = oxc_allocator::Allocator::default();
    let ret = oxc_parser::Parser::new(&allocator, "10._1;", oxc_span::SourceType::ts())
      .with_options(crate::parsing::parse_options())
      .with_config(oxc_parser::config::TokensParserConfig)
      .parse();
    assert!(!ret.fatal_error);
    let config = crate::configuration::ConfigurationBuilder::new().build();
    let memory = FormatMemory::new();
    let result = format_program(FormatProgramOptions {
      program: &ret.program,
      tokens: &ret.tokens,
      config: &config,
      external_formatter: None,
      memory: &memory,
    });
    assert!(result.err().unwrap().to_string().starts_with("The program is missing text"));
  }

  #[test]
  fn format_parsed_program() {
    let config = crate::configuration::ConfigurationBuilder::new().build();
    let parsed_source = parse_program(ParseOptions {
      path: &std::path::PathBuf::from("test.ts"),
      extension: None,
      text: "const  t  =  5 ;".into(),
      allocator_pool: None,
    })
    .unwrap();
    let memory = FormatMemory::new();
    let result = parsed_source
      .with_program(|program, tokens| {
        format_program(FormatProgramOptions {
          program,
          tokens,
          config: &config,
          external_formatter: None,
          memory: &memory,
        })
      })
      .unwrap()
      .unwrap();
    assert_eq!(
      result,
      "const t = 5;
"
    );
  }
}
