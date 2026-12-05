//! Times formatting a generated file and the files of corpus directories, so that the
//! performance of two versions can be compared. Each file is formatted on one thread
//! with the default configuration and reused pools, like the CLI does.
//!
//! ```sh
//! cargo run --release --example bench -- [mode] [options] [corpus dirs...]
//! ```
//!
//! The corpus directories are the arguments or, when there aren't any, the directories in the
//! `DPRINT_TS_CORPUS` environment variable like the corpus test. In a git repository, only the
//! files git tracks are used. Files larger than 1 MB are timed on their own.
//!
//! Modes:
//!
//! - `bench` (default): The median and min milliseconds to format the generated file, all the
//!   corpus files that aren't large, and each large file.
//! - `phases`: The same, but split into parsing and formatting the parsed program.
//! - `fingerprint`: A hash of the formatted text of every file with the default and the Deno
//!   configuration, which shows whether a change affected the output.
//! - `compare <a> <b>`: Runs two bench executables alternately and compares their times. The
//!   arguments after `--` are passed to them (ex. `-- phases ../deno/cli`).
//!
//! Options:
//!
//! - `--rounds <n>`: The number of times each file is formatted for the corpus (default 5), and
//!   the number of rounds of each executable for `compare` (default 7).

use std::path::Path;
use std::path::PathBuf;
use std::time::Instant;

use dprint_plugin_typescript::FormatMemory;
use dprint_plugin_typescript::FormatParsedSourceOptions;
use dprint_plugin_typescript::FormatTextOptions;
use dprint_plugin_typescript::configuration::Configuration;
use dprint_plugin_typescript::configuration::ConfigurationBuilder;
use dprint_plugin_typescript::format_parsed_source;
use dprint_plugin_typescript::format_text;
use dprint_plugin_typescript::parsing::ParseOptions;
use dprint_plugin_typescript::parsing::parse_program;

const EXTENSIONS: &[&str] = &["ts", "tsx", "js", "jsx", "mts", "cts", "mjs", "cjs"];
const SKIPPED_DIR_NAMES: &[&str] = &["node_modules", ".git", "target"];
/// Files larger than this are timed on their own so that they don't hide changes in the others.
const LARGE_FILE_BYTES: usize = 1_000_000;
/// The number of classes in the generated file, which makes it about 600 KB.
const SYNTHETIC_CLASSES: usize = 400;
/// The number of times the generated file is formatted, which is cheap enough to do more often.
const SYNTHETIC_RUNS: usize = 21;

fn main() {
  let args = Args::parse();
  match args.mode.as_str() {
    "bench" => print_times(&args, false),
    "phases" => print_times(&args, true),
    "fingerprint" => print_fingerprints(&args),
    "compare" => compare(&args),
    mode => panic!("Unknown mode: {mode}"),
  }
}

struct Args {
  mode: String,
  rounds: Option<usize>,
  /// The positional arguments after the mode.
  values: Vec<String>,
  /// The arguments after `--`.
  rest: Vec<String>,
}

impl Args {
  fn parse() -> Self {
    let mut args = Args {
      mode: "bench".to_string(),
      rounds: None,
      values: Vec::new(),
      rest: Vec::new(),
    };
    let mut iter = std::env::args().skip(1);
    let mut has_mode = false;
    while let Some(arg) = iter.next() {
      match arg.as_str() {
        "--rounds" => args.rounds = Some(iter.next().and_then(|n| n.parse().ok()).expect("Expected a number after --rounds.")),
        "--" => args.rest = iter.by_ref().collect(),
        "bench" | "phases" | "fingerprint" | "compare" if !has_mode && args.values.is_empty() => {
          args.mode = arg;
          has_mode = true;
        }
        _ => args.values.push(arg),
      }
    }
    args
  }

  fn corpus_dirs(&self) -> Vec<PathBuf> {
    if !self.values.is_empty() {
      self.values.iter().map(PathBuf::from).collect()
    } else if let Some(dirs) = std::env::var_os("DPRINT_TS_CORPUS") {
      std::env::split_paths(&dirs).collect()
    } else {
      Vec::new()
    }
  }
}

fn print_times(args: &Args, phases: bool) {
  let formatter = Formatter::new(ConfigurationBuilder::new().build());
  let (corpus, large_files) = load_corpus(&args.corpus_dirs(), &formatter);
  let rounds = args.rounds.unwrap_or(5);
  let synthetic = vec![synthetic_file()];
  let mut groups = vec![("synthetic".to_string(), synthetic.as_slice(), SYNTHETIC_RUNS)];
  if !corpus.is_empty() {
    groups.push(("corpus".to_string(), corpus.as_slice(), rounds));
  }
  for file in &large_files {
    groups.push((file.name.clone(), std::slice::from_ref(file), rounds));
  }

  println!("{:<40} {:>10} {:>10} {:>6} {:>7}", "name", "median_ms", "min_ms", "files", "MB");
  for (name, files, runs) in groups {
    let mb = files.iter().map(|file| file.text.len()).sum::<usize>() as f64 / 1e6;
    // warm up the caches and the pools
    formatter.time(files);
    let print_row = |name: &str, times: &mut Vec<f64>| {
      let (median, min) = median_and_min(times);
      println!("{:<40} {:>10.3} {:>10.3} {:>6} {:>7.2}", name, median, min, files.len(), mb);
    };
    if phases {
      let (mut parse_times, mut format_times): (Vec<_>, Vec<_>) = (0..runs).map(|_| formatter.time_phases(files)).unzip();
      print_row(&format!("{name}:parse"), &mut parse_times);
      print_row(&format!("{name}:format"), &mut format_times);
    } else {
      let mut times = (0..runs).map(|_| formatter.time(files)).collect();
      print_row(&name, &mut times);
    }
  }
}

fn print_fingerprints(args: &Args) {
  let configs = [
    ("default", ConfigurationBuilder::new().build()),
    ("deno", ConfigurationBuilder::new().deno().build()),
  ];
  for (config_name, config) in configs {
    let formatter = Formatter::new(config);
    let (corpus, large_files) = load_corpus(&args.corpus_dirs(), &formatter);
    let mut files = vec![synthetic_file()];
    files.extend(corpus);
    files.extend(large_files);
    let mut hash = Fnv1a::new();
    for file in &files {
      hash.write(file.name.as_bytes());
      match formatter.format(file) {
        Ok(Some(text)) => hash.write(text.as_bytes()),
        Ok(None) => hash.write(file.text.as_bytes()),
        Err(err) => hash.write(format!("error: {err}").as_bytes()),
      }
    }
    println!("fingerprint {config_name}: {:016x} ({} files)", hash.0, files.len());
  }
}

/// Runs the two executables alternately and prints the median of their medians and the min of
/// their mins for each row.
fn compare(args: &Args) {
  let [a, b] = args.values.as_slice() else {
    panic!("Expected the paths of two bench executables to compare.");
  };
  let rounds = args.rounds.unwrap_or(7);
  let mut rows: Vec<CompareRow> = Vec::new();
  for round in 0..rounds {
    for (index, exe) in [a, b].into_iter().enumerate() {
      eprintln!("round {}/{rounds}: {exe}", round + 1);
      let output = std::process::Command::new(exe).args(&args.rest).output().unwrap();
      assert!(output.status.success(), "{exe} failed: {}", String::from_utf8_lossy(&output.stderr));
      for line in String::from_utf8(output.stdout).unwrap().lines().skip(1) {
        let fields = line.split_whitespace().collect::<Vec<_>>();
        let name = fields[..fields.len() - 4].join(" ");
        let row = match rows.iter().position(|row| row.name == name) {
          Some(row) => row,
          None => {
            rows.push(CompareRow { name, ..Default::default() });
            rows.len() - 1
          }
        };
        rows[row].medians[index].push(fields[fields.len() - 4].parse().unwrap());
        rows[row].mins[index].push(fields[fields.len() - 3].parse().unwrap());
      }
    }
  }

  println!("a: {a}\nb: {b}\n");
  println!(
    "{:<40} {:>12} {:>12} {:>8} {:>12} {:>12} {:>8}",
    "name", "a_median_ms", "b_median_ms", "change", "a_min_ms", "b_min_ms", "change"
  );
  for CompareRow {
    name,
    medians: [a_medians, b_medians],
    mins: [a_mins, b_mins],
  } in &mut rows
  {
    let a_median = median_and_min(a_medians).0;
    let b_median = median_and_min(b_medians).0;
    let a_min = median_and_min(a_mins).1;
    let b_min = median_and_min(b_mins).1;
    println!(
      "{:<40} {:>12.3} {:>12.3} {:>+7.1}% {:>12.3} {:>12.3} {:>+7.1}%",
      name,
      a_median,
      b_median,
      (b_median / a_median - 1.0) * 100.0,
      a_min,
      b_min,
      (b_min / a_min - 1.0) * 100.0
    );
  }
}

/// The times of a row of the bench output from each round, for each executable.
#[derive(Default)]
struct CompareRow {
  name: String,
  medians: [Vec<f64>; 2],
  mins: [Vec<f64>; 2],
}

struct BenchFile {
  /// Path relative to its corpus directory.
  name: String,
  path: PathBuf,
  text: String,
}

struct Formatter {
  config: Configuration,
  memory: FormatMemory,
}

impl Formatter {
  fn new(config: Configuration) -> Self {
    Formatter {
      config,
      memory: FormatMemory::new(),
    }
  }

  fn format(&self, file: &BenchFile) -> Result<Option<String>, String> {
    self.format_owned(file, file.text.clone())
  }

  /// Formats the file with text the caller already copied, so the copy isn't timed.
  fn format_owned(&self, file: &BenchFile, text: String) -> Result<Option<String>, String> {
    format_text(FormatTextOptions {
      path: &file.path,
      extension: None,
      text,
      config: &self.config,
      external_formatter: None,
      memory: &self.memory,
    })
    .map_err(|err| err.to_string())
  }

  /// Gets the milliseconds it takes to format the files.
  fn time(&self, files: &[BenchFile]) -> f64 {
    let texts = files.iter().map(|file| file.text.clone()).collect::<Vec<_>>();
    let start = Instant::now();
    for (file, text) in files.iter().zip(texts) {
      self.format_owned(file, text).unwrap();
    }
    start.elapsed().as_secs_f64() * 1000.0
  }

  /// Gets the milliseconds it takes to parse the files and to format the parsed programs.
  fn time_phases(&self, files: &[BenchFile]) -> (f64, f64) {
    let mut parse_ms = 0.0;
    let mut format_ms = 0.0;
    for file in files {
      let text = file.text.clone();
      let start = Instant::now();
      let source = parse_program(ParseOptions {
        path: &file.path,
        extension: None,
        text,
        allocator_pool: Some(self.memory.allocator_pool()),
      })
      .unwrap();
      let parsed = Instant::now();
      format_parsed_source(FormatParsedSourceOptions {
        source: &source,
        config: &self.config,
        external_formatter: None,
        memory: &self.memory,
      })
      .unwrap();
      parse_ms += (parsed - start).as_secs_f64() * 1000.0;
      format_ms += parsed.elapsed().as_secs_f64() * 1000.0;
    }
    (parse_ms, format_ms)
  }
}

/// Loads the files of the corpus directories that format without an error, which also warms up
/// the pools, and splits off the large files.
fn load_corpus(dirs: &[PathBuf], formatter: &Formatter) -> (Vec<BenchFile>, Vec<BenchFile>) {
  let files = dirs
    .iter()
    .flat_map(|dir| {
      get_corpus_paths(dir).into_iter().filter_map(move |path| {
        let text = std::fs::read_to_string(&path).ok()?;
        let name = path.strip_prefix(dir).unwrap().to_string_lossy().replace('\\', "/");
        let file = BenchFile { name, path, text };
        formatter.format(&file).ok()?;
        Some(file)
      })
    })
    .collect::<Vec<_>>();
  files.into_iter().partition(|file| file.text.len() <= LARGE_FILE_BYTES)
}

/// Gets the files in a corpus directory, which are the files git tracks when it's a git
/// repository so that local files don't change the results.
fn get_corpus_paths(dir: &Path) -> Vec<PathBuf> {
  let mut paths = get_git_tracked_files(dir).unwrap_or_else(|| {
    let mut paths = Vec::new();
    collect_files(dir, &mut paths);
    paths
  });
  paths.retain(|path| path.extension().is_some_and(|ext| EXTENSIONS.contains(&ext.to_string_lossy().as_ref())));
  paths.sort();
  paths
}

fn get_git_tracked_files(dir: &Path) -> Option<Vec<PathBuf>> {
  let output = std::process::Command::new("git").args(["ls-files", "-z"]).current_dir(dir).output().ok()?;
  if !output.status.success() {
    return None;
  }
  let stdout = String::from_utf8(output.stdout).ok()?;
  Some(stdout.split('\0').filter(|name| !name.is_empty()).map(|name| dir.join(name)).collect())
}

fn collect_files(dir: &Path, paths: &mut Vec<PathBuf>) {
  let Ok(entries) = std::fs::read_dir(dir) else {
    return;
  };
  for entry in entries.flatten() {
    let Ok(file_type) = entry.file_type() else {
      continue;
    };
    if file_type.is_dir() {
      if !SKIPPED_DIR_NAMES.contains(&entry.file_name().to_string_lossy().as_ref()) {
        collect_files(&entry.path(), paths);
      }
    } else if file_type.is_file() {
      paths.push(entry.path());
    }
  }
}

/// Generates a file of classes with a mix of the common syntax, which doesn't change between
/// versions so that its times can be compared.
fn synthetic_file() -> BenchFile {
  let mut text = String::from("import { a, b, c } from \"./mod.ts\";\nimport * as path from \"node:path\";\n\n");
  for i in 0..SYNTHETIC_CLASSES {
    text.push_str(&synthetic_class(i));
  }
  BenchFile {
    name: "synthetic.ts".to_string(),
    path: PathBuf::from("synthetic.ts"),
    text,
  }
}

fn synthetic_class(i: usize) -> String {
  format!(
    r#"/**
 * Class number {i} that does some work.
 * @param value - the value
 */
export class Service{i} extends Base<string, number> implements IService {{
  // the cache of values
  private readonly cache: Map<string, number[]> = new Map();
  #count = {i};
  static defaults = {{ name: "service{i}", retries: 3, timeout: 1000 * {i}, enabled: true }};

  constructor(private readonly logger: Logger, public options: ServiceOptions = {{}}) {{
    super(logger, options);
  }}

  /** Gets a value. */
  async getValue(key: string, fallback?: number): Promise<number | undefined> {{
    const values = this.cache.get(key) ?? [];
    for (let j = 0; j < values.length; j++) {{
      if (values[j] > {i} && key.length > 2) {{
        // found it
        return values[j];
      }} else if (values[j] === 0) {{
        continue;
      }}
    }}
    const result = await fetch(`https://example.com/api/${{key}}/${{this.#count}}?q=${{fallback ?? 0}}`, {{ method: "GET", headers: {{ "content-type": "application/json" }} }});
    const items = [1, 2, 3, {i}, values.length, fallback ?? -1].map((x) => x * 2).filter((x) => x % 3 === 0);
    switch (result.status) {{
      case 200:
        return items.reduce((a, b) => a + b, 0);
      default:
        this.logger.warn("unexpected status", result.status, key, {{ count: this.#count, items }});
        return undefined;
    }}
  }}

  private compute(a: number, b: number): number {{
    return a > b ? Math.max(a, b) * {i} + this.#count : (a - b) / (this.#count || 1); // compute
  }}
}}

"#
  )
}

fn median_and_min(times: &mut [f64]) -> (f64, f64) {
  times.sort_by(|a, b| a.total_cmp(b));
  (times[times.len() / 2], times[0])
}

/// A hash that doesn't change between Rust versions, unlike the standard library's.
struct Fnv1a(u64);

impl Fnv1a {
  fn new() -> Self {
    Fnv1a(0xcbf29ce484222325)
  }

  fn write(&mut self, bytes: &[u8]) {
    for byte in bytes {
      self.0 = (self.0 ^ *byte as u64).wrapping_mul(0x100000001b3);
    }
    // separate the values so that moving text between them changes the hash
    self.0 = (self.0 ^ 0xff).wrapping_mul(0x100000001b3);
  }
}
