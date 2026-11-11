//! Verifies that a program parsed by another crate (ex. `deno_ast`) can be
//! handed to this crate without it having to parse the text again.

use dprint_plugin_typescript::FormatMemory;
use dprint_plugin_typescript::FormatProgramOptions;
use dprint_plugin_typescript::configuration::ConfigurationBuilder;
use dprint_plugin_typescript::parsing::parse_options;
use oxc_allocator::Allocator;
use oxc_parser::Parser;
use oxc_parser::config::TokensParserConfig;
use oxc_span::SourceType;

#[test]
fn formats_a_foreign_parsed_program() {
  let result = format_foreign("const  t  =  5 ; // comment", true).unwrap().unwrap();
  assert_eq!(result, "const t = 5; // comment\n");
}

#[test]
fn aligns_a_foreign_parsed_program() {
  // the unformatted text before the values is measured after formatting it
  let text = "const   a = 1;\nconst {b,c} = d;\n";
  let allocator = Allocator::default();
  let ret = Parser::new(&allocator, text, SourceType::ts())
    .with_options(parse_options())
    .with_config(TokensParserConfig)
    .parse();
  let result = dprint_plugin_typescript::format_program(FormatProgramOptions {
    program: &ret.program,
    tokens: &ret.tokens,
    config: &ConfigurationBuilder::new().align_assignments(true).build(),
    external_formatter: None,
    memory: &FormatMemory::new(),
  })
  .unwrap()
  .unwrap();
  assert_eq!(result, "const a        = 1;\nconst { b, c } = d;\n");
}

#[test]
fn respects_the_ignore_file_comment() {
  let result = format_foreign("// dprint-ignore-file\nconst  t  =  5 ;", true).unwrap();
  assert_eq!(result, None);
}

#[test]
fn errors_when_the_tokens_were_not_collected() {
  let err = format_foreign("const t = 5;", false).err().unwrap();
  assert_eq!(err.to_string(), "The tokens must be collected in order to format a program.");
}

#[test]
fn errors_when_the_tokens_were_not_collected_for_directive_only_file() {
  let err = format_foreign("\"use strict\";", false).err().unwrap();
  assert_eq!(err.to_string(), "The tokens must be collected in order to format a program.");
}

#[test]
fn formats_hashbang_only_foreign_program() {
  let result = format_foreign("#!/usr/bin/env node", true).unwrap().unwrap();
  assert_eq!(result, "#!/usr/bin/env node\n");
}

/// Parses the text the way another crate would, then formats it.
fn format_foreign(text: &str, collect_tokens: bool) -> Result<Option<String>, dprint_plugin_typescript::FormatError> {
  let allocator = Allocator::default();
  let parser = Parser::new(&allocator, text, SourceType::ts()).with_options(parse_options());
  let config = ConfigurationBuilder::new().build();
  let memory = FormatMemory::new();
  if collect_tokens {
    let ret = parser.with_config(TokensParserConfig).parse();
    dprint_plugin_typescript::format_program(FormatProgramOptions {
      program: &ret.program,
      tokens: &ret.tokens,
      config: &config,
      external_formatter: None,
      memory: &memory,
    })
  } else {
    let ret = parser.parse();
    dprint_plugin_typescript::format_program(FormatProgramOptions {
      program: &ret.program,
      tokens: &[],
      config: &config,
      external_formatter: None,
      memory: &memory,
    })
  }
}
