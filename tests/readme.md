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

## Parser errors

Formatting only continues when every error the parser recovered from is known to keep all the code, which are listed in `src/parsing/harmless_errors.rs`. After upgrading oxc, the tests in that file fail for the errors that were added, removed, or reworded.

## Corpus test

The specs are small, so the corpus test also formats real files and reports the files that are still changing after being formatted 20 times, whose formatted text doesn't parse, or that panic. It only counts the files that change when formatted again but stop changing after a few formats. It's skipped unless the `DPRINT_TS_CORPUS` environment variable is set to the corpus directories.

For example, with deno checked out at the commit in `tests/corpus_baselines/deno.txt`:

```sh
DPRINT_TS_CORPUS=../deno cargo test --release --test corpus -- --baseline tests/corpus_baselines/deno.txt
```

It only fails for files that aren't in the baseline, and lists the files in the baseline that no longer have problems so they can be removed. Pass `--check-tokens` to also check that formatting doesn't lose any tokens or comments. Pass `--reduce <dir>` to reduce the files that keep changing to small snippets that still do. See `tests/corpus_test.rs` for the other options. It uses a thread per core unless the `DPRINT_TS_CORPUS_THREADS` environment variable is set to the number of threads to use.
