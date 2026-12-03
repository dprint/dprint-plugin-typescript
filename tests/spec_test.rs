mod spec_harness;

use dprint_development::RunSpecsOptions;

fn main() {
  //debug_here!();
  spec_harness::run_specs(
    &RunSpecsOptions {
      fix_failures: false,
      format_twice: true,
    },
    |format| format(),
  );
}
