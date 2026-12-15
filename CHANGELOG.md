# Changelog

## [Unreleased]

## [0.4.0]

### Added

- `replace-sequences` edits consecutive elements in bracketed lists with
  exact match counts, including insertions and deletions.
- Expression and sequence edits accept keyed forms such as `(call put)`,
  `(set *limit*)`, `(declare f)` and `exports`.
- `--review-against DIR` reports upstream changes to edited forms and
  anchors before applying each layer, without writing files.

## [0.3.0]

### Added

- `replace-expressions` accepts an exact count, such as `(match 2 (f X))`.
  Both occurrences are replaced only if exactly two are found. An ordinary
  `(match (f X))` still requires exactly one occurrence.

## [0.2.0]

### Changed

- Local and release builds now use Shen/JIT’s `--closed` option to omit the
  compiler and unused functions. On macOS ARM64 the standalone executable
  shrank from 1.96 MiB to 399 KiB. CLI usage and the Shen API are unchanged.

## [0.1.0]

### Added

- Apply ordered layers of changes to Shen sources while preserving comments
  and layout. Later layers can adapt definitions introduced by earlier ones.
- Override or wrap definitions, edit individual rules and expressions, and
  add, remove or move forms.
- List edits with `--list`, verify generated files with `--check` and emit
  port overrides with `--only-changed`. Use `--reindent` to format the result.
- Use the portable Shen API or a standalone executable for Linux, macOS or
  Windows. Both Linux builds are statically linked.
