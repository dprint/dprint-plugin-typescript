#!/usr/bin/env -S deno run -A
import { conditions, job, step, workflow } from "jsr:@david/gagen@^0.5.0";

const pluginName = "typescript";
const cargoWasmName = `dprint_plugin_${pluginName}`;

const isTag = conditions.isTag();

const getTagVersion = step({
  id: "get_tag_version",
  name: "Get tag version",
  if: isTag,
  run: `echo "TAG_VERSION=\${GITHUB_REF/refs\\/tags\\//}" >> "$GITHUB_OUTPUT"`,
  outputs: ["TAG_VERSION"],
});

const buildJob = job("build", {
  name: "build",
  runsOn: "ubuntu-latest",
  env: {
    CARGO_INCREMENTAL: 0,
    RUST_BACKTRACE: "full",
  },
  steps: [
    { uses: "actions/checkout@v6" },
    { uses: "dsherret/rust-toolchain-file@v1" },
    {
      name: "Install wasm32 target",
      run: "rustup target add wasm32-unknown-unknown",
    },
    {
      uses: "Swatinem/rust-cache@v2",
      with: { "save-if": "${{ github.ref == 'refs/heads/main' }}" },
    },
    // deno is needed by the "Generate config schema" and "Lint workflow
    // generation" steps and, on a tag, by the "Pre-release" step
    {
      uses: "denoland/setup-deno@v2",
      with: { "deno-version": "v2.x" },
    },

    { name: "Lint", run: "cargo clippy" },
    { name: "Test", run: "cargo test" },

    {
      name: "Build release",
      run: `cargo build --target wasm32-unknown-unknown --features "wasm" --release`,
    },
    // adds the outputs of the code examples to the config schema, which also
    // checks that the plugin accepts every property in it
    {
      name: "Generate config schema",
      run: [
        "deno run -A --minimum-dependency-age=0 jsr:@dprint/automation@0.14.3/tasks/publish-schema",
        `target/wasm32-unknown-unknown/release/${cargoWasmName}.wasm deployment/schema.json --extension ts`,
      ].join(" "),
    },

    // wasm integration test (typescript-specific)
    {
      name: "Wasm integration test - Setup",
      run:
        `echo '{ "plugins": ["./target/wasm32-unknown-unknown/release/${cargoWasmName}.wasm"] }' >> dprint.test.json`,
    },
    {
      name: "Wasm integration test - Run",
      uses: "dprint/check@v2.2",
      with: { "config-path": "dprint.test.json" },
    },
    {
      name: "Wasm integration test - Cleanup",
      run: "rm dprint.test.json",
    },

    getTagVersion,

    // NPM
    {
      uses: "actions/setup-node@v6",
      with: {
        "node-version": "24.x",
        "registry-url": "https://registry.npmjs.org",
      },
    },
    {
      name: "Setup and test npm deployment",
      run: [
        "cd deployment/npm",
        "npm install",
        "node setup.js",
        "npm run test",
      ],
    },

    // GITHUB RELEASE
    {
      name: "Pre-release",
      if: isTag,
      run: [
        "# update config schema to have version",
        `sed -i 's/${pluginName}\\/0.0.0/${pluginName}\\/${getTagVersion.outputs.TAG_VERSION}/' deployment/schema.json`,
        "# add the overview of the plugin's page on dprint.dev, with this version in its npm specifier",
        "jq --rawfile overview deployment/overview.md '(.[\"$id\"] | split(\"/\")[-2]) as $version | . + {\"x-overview\": ($overview | gsub(\"npm:@dprint/typescript@x\\\\.x\\\\.x\"; \"npm:@dprint/typescript@\\($version)\"))}' deployment/schema.json > schema.tmp.json && mv schema.tmp.json deployment/schema.json",
        "# rename the wasm file",
        `(cd target/wasm32-unknown-unknown/release/ && mv ${cargoWasmName}.wasm plugin.wasm)`,
        "# create release notes",
        `deno run -A ./scripts/generate_release_notes.ts ${getTagVersion.outputs.TAG_VERSION} > \${{ github.workspace }}-CHANGELOG.txt`,
      ],
    },
    {
      name: "Release",
      if: isTag,
      // gh uploads the assets to a draft and then publishes it, which immutable releases require
      env: { GH_TOKEN: "${{ secrets.GITHUB_TOKEN }}" },
      run: [
        `gh release create "$GITHUB_REF_NAME" --verify-tag --title "$GITHUB_REF_NAME"`,
        "--notes-file ${{ github.workspace }}-CHANGELOG.txt",
        "target/wasm32-unknown-unknown/release/plugin.wasm",
        "deployment/schema.json",
      ].join(" \\\n  "),
    },
    {
      name: "Lint workflow generation",
      run: [
        "./.github/workflows/ci.ts --lint",
        "./.github/workflows/publish.ts --lint",
        "./.github/workflows/release.ts --lint",
      ],
    },
  ],
});

// formats the deno repo at the commit of its corpus baseline with debug
// assertions on, so that the checks only done in debug builds (ex. that the
// nodes are generated in order) run over a lot of real code
const corpusJob = job("corpus", {
  name: "corpus",
  runsOn: "ubuntu-latest",
  env: {
    CARGO_INCREMENTAL: 0,
    RUST_BACKTRACE: "full",
  },
  steps: [
    { uses: "actions/checkout@v6" },
    { uses: "dsherret/rust-toolchain-file@v1" },
    {
      uses: "Swatinem/rust-cache@v2",
      with: { "save-if": "${{ github.ref == 'refs/heads/main' }}" },
    },
    {
      name: "Clone corpus",
      run: [
        "commit=$(grep -oE '[0-9a-f]{40}' tests/corpus_baselines/deno.txt | head -1)",
        "git init -q ../deno && cd ../deno",
        "git remote add origin https://github.com/denoland/deno.git",
        `git fetch -q --depth 1 origin "$commit" && git checkout -q FETCH_HEAD`,
        "git submodule update -q --init --depth 1 tests/bench/testdata/lsp_benchdata tests/node_compat/runner/suite tests/util/std tests/wpt/suite",
      ],
    },
    {
      name: "Corpus test",
      // lto is off because it makes the build take longer than the test saves
      env: {
        CARGO_PROFILE_RELEASE_DEBUG_ASSERTIONS: true,
        CARGO_PROFILE_RELEASE_LTO: false,
        CARGO_PROFILE_RELEASE_CODEGEN_UNITS: 16,
        DPRINT_TS_CORPUS: "../deno",
      },
      run: "cargo test --release --test corpus -- --baseline tests/corpus_baselines/deno.txt --check-tokens",
    },
  ],
});

workflow({
  name: "CI",
  on: {
    pull_request: { branches: ["main"] },
    push: { branches: ["main"], tags: ["*"] },
  },
  jobs: [buildJob, corpusJob],
}).writeOrLint({
  filePath: new URL("./ci.generated.yml", import.meta.url),
  header: "# GENERATED BY ./ci.ts -- DO NOT DIRECTLY EDIT",
  pinDeps: true,
});
