# Changelog

## [Unreleased]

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
