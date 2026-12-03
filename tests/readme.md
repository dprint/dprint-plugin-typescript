Tests are added into the `~/tests/specs` folder.

They have the format:

```
== description goes here ==
const    u    =     2;

[expect]
const u = 2;
```

See [here](https://github.com/dprint/dprint/tree/main/crates/development#test-specs) for more details.

To test that formatting errors, put `~~ expectError: true ~~` at the top of the file, `(skip-format-twice)` in the description, and the error as the expected text. See `tests/specs/errors` for examples.

The specs also fail when formatting loses a token or comment. Put `allowLostTokens: true` in the config at the top of the file when that's expected (ex. sorting class names).

The unit test `should_format_the_specs_the_same_when_streaming` in `src/generation/generate/stream.rs` runs the specs again with the statements of every list generated and printed a chunk at a time like for large files, and fails when the output differs or streaming falls back to formatting the file at once.

## Parser errors

Formatting only continues when every error the parser recovered from is known to keep all the code, which are listed in `src/parsing/harmless_errors.rs`. After upgrading oxc, the tests in that file fail for the errors that were added, removed, or reworded.

## Corpus test

The specs are small, so the corpus test also formats real files and reports the files that are still changing after being formatted 20 times, whose formatted text doesn't parse, or that panic. It only counts the files that change when formatted again but stop changing after a few formats. It's skipped unless the `DPRINT_TS_CORPUS` environment variable is set to the corpus directories.

For example, with deno checked out at the commit in `tests/corpus_baselines/deno.txt`:

```sh
DPRINT_TS_CORPUS=../deno cargo test --release --test corpus -- --baseline tests/corpus_baselines/deno.txt
```

It only fails for files that aren't in the baseline, and lists the files in the baseline that no longer have problems so they can be removed. Pass `--check-tokens` to also check that formatting doesn't lose any tokens or comments. Pass `--reduce <dir>` to reduce the files that keep changing to small snippets that still do. See `tests/corpus_test.rs` for the other options. It uses a thread per core unless the `DPRINT_TS_CORPUS_THREADS` environment variable is set to the number of threads to use.

## Benchmark

`examples/bench.rs` times formatting a generated file and the files of corpus directories on one thread, with the files larger than 1 MB timed on their own:

```sh
cargo run --release --example bench -- ../deno
```

Pass `phases` before the directories to split the times into parsing and formatting, or `fingerprint` to print a hash of the formatted text of every file with the default and the Deno configuration, which shows whether a change affected the output.

To compare two versions, build the bench at each and run them alternately with `compare`, which passes the arguments after `--` to them:

```sh
cargo build --release --example bench && cp target/release/examples/bench /tmp/bench-a
git switch my-branch
cargo build --release --example bench && cp target/release/examples/bench /tmp/bench-b
/tmp/bench-b compare /tmp/bench-a /tmp/bench-b -- ../deno
```

Run it on a quiet machine, and when a change isn't meant to affect the output, check that the fingerprints of both versions are the same.
