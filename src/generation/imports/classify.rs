//! Pure classification of an import declaration into one of the resolved groups.

use crate::configuration::BuiltinCategory;
use crate::configuration::TypeImportsMode;
use crate::generation::imports::resolved::ResolvedGroups;
use crate::utils::builtins::is_builtin;

/// Classify a single import: return the index in `resolved.groups`.
///
/// Like the `pathGroups` of ESLint's import/order, a group's patterns are
/// tested before any group's categories, so a pattern group takes the imports
/// it matches wherever it's listed and the categories take the rest.
pub fn classify_import(src: &str, is_type_only: bool, type_imports_mode: TypeImportsMode, resolved: &ResolvedGroups) -> usize {
  if let Some(i) = resolved.groups.iter().position(|g| !g.globs.is_empty() && g.globs.is_match(src)) {
    return i;
  }
  let category = base_category(src, is_type_only, type_imports_mode);
  resolved
    .groups
    .iter()
    .position(|g| g.categories.contains(&category))
    .unwrap_or(resolved.unknown_index)
}

fn base_category(src: &str, is_type_only: bool, type_imports_mode: TypeImportsMode) -> BuiltinCategory {
  if is_type_only && matches!(type_imports_mode, TypeImportsMode::Separate) {
    return BuiltinCategory::Type;
  }
  if is_builtin(src) {
    return BuiltinCategory::Builtin;
  }
  if src.starts_with("../") || src == ".." {
    return BuiltinCategory::Parent;
  }
  if is_index_path(src) {
    return BuiltinCategory::Index;
  }
  if src.starts_with("./") {
    return BuiltinCategory::Sibling;
  }
  BuiltinCategory::External
}

fn is_index_path(src: &str) -> bool {
  matches!(
    src,
    "." | "./" | "./index" | "./index.ts" | "./index.tsx" | "./index.js" | "./index.jsx" | "./index.mjs" | "./index.cjs" | "./index.mts" | "./index.cts"
  )
}

#[cfg(test)]
mod tests {
  use super::*;
  use crate::configuration::*;
  use crate::generation::imports::resolved::compile_import_groups;
  use dprint_core::configuration::ConfigKeyMap;

  fn classify_with(json: serde_json::Value, src: &str, is_type: bool) -> usize {
    let map: ConfigKeyMap = serde_json::from_value(json).unwrap();
    let cfg = resolve_config(map, &Default::default()).config;
    let r = compile_import_groups(&cfg).0.unwrap();
    classify_import(src, is_type, cfg.module_type_imports, &r)
  }

  fn eslint_mirror() -> serde_json::Value {
    serde_json::json!({
      "module.importGroups": [
        { "match": "builtin" },
        { "match": "external" },
        { "match": "parent" },
        { "match": ["sibling", "index"] }
      ]
    })
  }

  #[test]
  fn builtins_first() {
    assert_eq!(classify_with(eslint_mirror(), "fs", false), 0);
    assert_eq!(classify_with(eslint_mirror(), "node:path", false), 0);
  }

  #[test]
  fn external_second() {
    assert_eq!(classify_with(eslint_mirror(), "react", false), 1);
    assert_eq!(classify_with(eslint_mirror(), "@scope/pkg", false), 1);
  }

  #[test]
  fn parent_third() {
    assert_eq!(classify_with(eslint_mirror(), "../a", false), 2);
    assert_eq!(classify_with(eslint_mirror(), "../../b", false), 2);
  }

  #[test]
  fn sibling_and_index_share_fourth() {
    assert_eq!(classify_with(eslint_mirror(), "./a", false), 3);
    assert_eq!(classify_with(eslint_mirror(), "./index", false), 3);
    assert_eq!(classify_with(eslint_mirror(), ".", false), 3);
    assert_eq!(classify_with(eslint_mirror(), "./index.ts", false), 3);
  }

  #[test]
  fn unmatched_goes_to_implicit_unknown() {
    let cfg = serde_json::json!({
      "module.importGroups": [{ "match": "builtin" }]
    });
    assert_eq!(classify_with(cfg, "react", false), 1);
  }

  #[test]
  fn type_separate_routes_to_type_group() {
    let cfg = serde_json::json!({
      "module.importGroups": [
        { "match": "external" },
        { "match": "type" }
      ]
    });
    assert_eq!(classify_with(cfg.clone(), "react", false), 0);
    assert_eq!(classify_with(cfg, "react", true), 1);
  }

  #[test]
  fn type_interleave_classifies_by_path() {
    let cfg = serde_json::json!({
      "module.importGroups": [{ "match": "external" }],
      "module.typeImports": "interleave"
    });
    assert_eq!(classify_with(cfg, "react", true), 0);
  }

  #[test]
  fn pattern_group_after_external_claims_its_imports() {
    let cfg = serde_json::json!({
      "module.importGroups": [
        { "match": "external" },
        { "match": { "pattern": "@app/**" } }
      ]
    });
    assert_eq!(classify_with(cfg.clone(), "@app/foo", false), 1);
    assert_eq!(classify_with(cfg, "react", false), 0);
  }

  #[test]
  fn pattern_group_after_parent_claims_its_imports() {
    let cfg = serde_json::json!({
      "module.importGroups": [
        { "match": "parent" },
        { "match": { "pattern": "../shared/**" } }
      ]
    });
    assert_eq!(classify_with(cfg.clone(), "../shared/x", false), 1);
    assert_eq!(classify_with(cfg, "../other", false), 0);
  }

  #[test]
  fn group_mixing_a_category_and_a_pattern_takes_both() {
    let cfg = serde_json::json!({
      "module.importGroups": [
        { "match": "external" },
        { "match": ["parent", { "pattern": "@app/**" }] }
      ]
    });
    assert_eq!(classify_with(cfg.clone(), "@app/foo", false), 1);
    assert_eq!(classify_with(cfg.clone(), "../a", false), 1);
    assert_eq!(classify_with(cfg, "react", false), 0);
  }

  #[test]
  fn type_separate_tests_patterns_before_the_type_group() {
    let cfg = serde_json::json!({
      "module.importGroups": [
        { "match": "type" },
        { "match": "external" },
        { "match": { "pattern": "@app/**" } }
      ]
    });
    assert_eq!(classify_with(cfg.clone(), "@app/foo", true), 2);
    assert_eq!(classify_with(cfg, "react", true), 0);
  }

  #[test]
  fn pattern_glob_star_does_not_cross_slash() {
    let cfg = serde_json::json!({
      "module.importGroups": [
        { "match": { "pattern": "@app/*" } },
        { "match": { "pattern": "@lib/**" } },
        { "match": "external" }
      ]
    });
    assert_eq!(classify_with(cfg.clone(), "@app/foo", false), 0);
    assert_eq!(classify_with(cfg.clone(), "@app/foo/bar", false), 2);
    assert_eq!(classify_with(cfg, "@lib/foo/bar", false), 1);
  }

  #[test]
  fn pattern_glob_before_external() {
    let cfg = serde_json::json!({
      "module.importGroups": [
        { "match": { "pattern": "@app/**" } },
        { "match": "external" }
      ]
    });
    assert_eq!(classify_with(cfg.clone(), "@app/foo", false), 0);
    assert_eq!(classify_with(cfg, "react", false), 1);
  }
}
