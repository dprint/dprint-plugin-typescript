#![allow(clippy::bool_assert_comparison)]
#![allow(clippy::bool_to_int_with_if)]
#![allow(clippy::comparison_chain)]
#![allow(clippy::if_same_then_else)]
#![allow(clippy::vec_init_then_push)]
#![allow(clippy::type_complexity)]
#![allow(clippy::needless_lifetimes)]
#![deny(clippy::print_stderr)]
#![deny(clippy::print_stdout)]

// lets the spec harness shared with the integration tests refer to the crate by its name
#[cfg(test)]
extern crate self as dprint_plugin_typescript;

mod ast;
pub mod configuration;
#[cfg(any(all(feature = "wasm", target_arch = "wasm32", target_os = "unknown"), test))]
mod embedded_file;
mod error;
mod format_range;
mod format_text;

mod generation;
pub mod parsing;
// the unit tests of the parsing module also load the token counts the spec harness uses
#[cfg(test)]
#[allow(clippy::duplicate_mod)]
#[path = "../tests/spec_harness/mod.rs"]
mod spec_harness;
mod tailwind;
mod utils;

pub use error::FormatError;
pub use parsing::is_unsupported_syntax_error;

/// Result type used throughout the crate.
pub(crate) type Result<T> = std::result::Result<T, FormatError>;

pub use format_range::format_text_range;
pub use format_text::ExternalFormatter;
pub use format_text::FormatParsedSourceOptions;
pub use format_text::FormatProgramOptions;
pub use format_text::FormatTextOptions;
pub use format_text::format_parsed_source;
pub use format_text::format_program;
pub use format_text::format_text;

#[cfg(feature = "tracing")]
pub use format_text::trace_file;

#[cfg(feature = "wasm")]
#[cfg(all(target_arch = "wasm32", target_os = "unknown"))]
mod wasm_plugin;
