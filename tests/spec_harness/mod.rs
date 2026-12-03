//! Runs the spec files in `tests/specs`, which is shared by the spec tests and the unit test
//! that formats them with streaming forced on.

#[path = "../token_counts/mod.rs"]
mod token_counts;

use std::collections::BTreeMap;
use std::path::Path;
use std::path::PathBuf;
use std::sync::Arc;

use dprint_core::configuration::*;
use dprint_core::formatting::ArenaPool;
use dprint_development::ParseSpecOptions;
use dprint_development::RunSpecsOptions;
use dprint_development::ensure_no_diagnostics;
use dprint_plugin_typescript::configuration::*;
use dprint_plugin_typescript::*;

pub type Result<T> = std::result::Result<T, Box<dyn std::error::Error + Send + Sync + 'static>>;

/// Runs the specs, which calls `run_format` with the function that formats the text of a spec,
/// so the caller can check how it was formatted.
pub fn run_specs(options: &RunSpecsOptions, run_format: impl Fn(&dyn Fn() -> Result<Option<String>>) -> Result<Option<String>> + Send + Sync + 'static) {
  let global_config = GlobalConfiguration {
    // for the tests only because a higher indent width increases the likelihood of problems
    indent_width: Some(4),
    ..Default::default()
  };

  dprint_development::run_specs(
    &PathBuf::from("./tests/specs"),
    &ParseSpecOptions { default_file_name: "file.ts" },
    options,
    {
      let global_config = global_config.clone();
      // reuse the memory between formats like the Wasm plugin does
      let arena_pool = ArenaPool::new();
      let allocator_pool = parsing::AllocatorPool::new();
      Arc::new(move |file_name, file_text, range, spec_config| {
        let mut spec_config = spec_config.clone();
        // the expected text of these specs is the error
        let expect_error = spec_config.remove("expectError").is_some_and(|value| value == true);
        // formatting some code changes its tokens (ex. combining class names)
        let check_tokens = !spec_config.remove("allowLostTokens").is_some_and(|value| value == true);
        let spec_config: ConfigKeyMap = serde_json::from_value(spec_config.into()).unwrap();
        let config_result = resolve_config(spec_config, &global_config);
        ensure_no_diagnostics(&config_result.diagnostics);

        let result = run_format(&|| {
          let options = FormatTextOptions {
            path: file_name,
            extension: None,
            text: file_text.into(),
            config: &config_result.config,
            external_formatter: Some(&external_formatter),
            arena_pool: Some(&arena_pool),
            allocator_pool: Some(&allocator_pool),
          };
          let result = match range.clone() {
            Some(range) => format_text_range(options, range),
            None => format_text(options),
          };
          result.map_err(Into::into)
        });
        match result {
          Err(err) if expect_error => Ok(Some(format!("{err}\n"))),
          Ok(_) if expect_error => Err("Expected formatting to error, but it didn't.".into()),
          result => {
            let result = result?;
            if let Some(formatted_text) = result.as_ref().filter(|_| check_tokens) {
              let lost = get_lost_tokens(file_name, file_text, formatted_text);
              if !lost.is_empty() {
                return Err(format!("Formatting lost {lost:?}. Add `allowLostTokens: true` to the config of the spec file when that's expected.").into());
              }
            }
            Ok(result)
          }
        }
      })
    },
    Arc::new(move |_file_name, _file_text, _spec_config| {
      #[cfg(feature = "tracing")]
      {
        let spec_config: ConfigKeyMap = serde_json::from_value(_spec_config.clone().into()).unwrap();
        let config_result = resolve_config(spec_config, &global_config);
        ensure_no_diagnostics(&config_result.diagnostics);
        serde_json::to_string(&trace_file(_file_name, _file_text, &config_result.config)).unwrap()
      }

      #[cfg(not(feature = "tracing"))]
      panic!("\n====\nPlease run with `cargo test --features tracing` to get trace output\n====\n")
    }),
  )
}

/// Gets the tokens and comments that formatting lost.
fn get_lost_tokens(file_name: &Path, text: &str, formatted_text: &str) -> Vec<String> {
  fn count(file_name: &Path, text: &str) -> BTreeMap<String, usize> {
    let source = parsing::parse_program(parsing::ParseOptions {
      path: file_name,
      extension: None,
      text: text.into(),
      allocator_pool: None,
    });
    match source {
      Ok(source) => source.with_program(token_counts::count),
      // the specs format the formatted text again, which reports this
      Err(_) => BTreeMap::new(),
    }
  }

  token_counts::get_lost(&count(file_name, text), &count(file_name, formatted_text))
}

fn external_formatter(lang: &str, text: String, config: &Configuration) -> Result<Option<String>> {
  match lang {
    "less" => format_embedded_css(&text, config),
    "html" => format_html(&text, config),
    "sql" => format_sql(&text, config),
    "graphql" => format_graphql_stub(&text, config),
    _ => Ok(None),
  }
}

/// Stub formatter for graphql that collapses the whitespace on each line, which is
/// enough to test that `graphql`, `gql`, and `graphql.experimental` reach it.
fn format_graphql_stub(text: &str, _config: &Configuration) -> Result<Option<String>> {
  // collect non-empty collapsed lines so the second formatting pass is idempotent
  let lines: Vec<String> = text
    .lines()
    .map(|l| l.split_whitespace().collect::<Vec<_>>().join(" "))
    .filter(|l| !l.is_empty())
    .collect();
  if lines.is_empty() {
    return Ok(Some(String::new()));
  }
  let mut out = lines.join("\n");
  out.push('\n');
  Ok(Some(out))
}

fn format_embedded_css(text: &str, config: &Configuration) -> Result<Option<String>> {
  use malva::config;
  let options = config::FormatOptions {
    layout: config::LayoutOptions {
      indent_width: config.indent_width as usize,
      ..Default::default()
    },
    ..Default::default()
  };
  // Wraps the text in a css block of `a { ... }`
  // to make it valid css (less)
  // We choose LESS syntax because it allows us to use `@variable` as both value and mixin.
  // The latter works as placeholder for key-value pair.
  let text = malva::format_text(&format!("a{{\n{}\n;}}", text), malva::Syntax::Less, &options)?;
  let mut buf = vec![];
  for (i, l) in text.lines().enumerate() {
    // skip the first line (a {)
    if i == 0 {
      continue;
    }
    // skip the last line (})
    if l.starts_with("}") {
      continue;
    }
    let mut chars = l.chars();
    // drop the indentation
    for _ in 0..config.indent_width {
      chars.next();
    }
    buf.push(chars.as_str());
  }
  Ok(Some(buf.join("\n").to_string()))
}

fn format_html(text: &str, config: &Configuration) -> Result<Option<String>> {
  use markup_fmt::config;
  let options = config::FormatOptions {
    layout: config::LayoutOptions {
      indent_width: config.indent_width as usize,
      ..Default::default()
    },
    ..Default::default()
  };
  let css_options = malva::config::FormatOptions {
    layout: malva::config::LayoutOptions {
      indent_width: config.indent_width as usize,
      ..Default::default()
    },
    ..Default::default()
  };
  // formats the css in style elements like deno does, which errors when the css can't be parsed
  let text = markup_fmt::format_text(text, markup_fmt::Language::Html, &options, |code, hints| match hints.ext {
    "css" => malva::format_text(code, malva::Syntax::Css, &css_options).map(Into::into),
    _ => Ok(code.into()),
  })?;
  Ok(Some(text.to_string()))
}

fn format_sql(text: &str, config: &Configuration) -> Result<Option<String>> {
  let options = dprint_plugin_sql::configuration::ConfigurationBuilder::new()
    .indent_width(config.indent_width)
    .build();
  dprint_plugin_sql::format_text(Path::new("_path.sql"), text, &options).map_err(Into::into)
}
