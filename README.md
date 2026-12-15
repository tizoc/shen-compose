# shen-compose

Keep a Shen library as you received it and describe your changes in separate
files. `shen-compose` applies those changes before compilation and writes
ordinary Shen source that you can read, diff and build with your usual tools.

For example, several ports can share a change that adds caching to a library.
Each port can then choose its own implementation of the operation being cached.

## Install

Download the archive for your system and `SHA256SUMS` from
[GitHub Releases](https://github.com/tizoc/shen-compose/releases).
The executable runs on its own, without a separate Shen installation.

| System | Archive ending |
| --- | --- |
| Linux x86-64 | `linux-x86_64-static.tar.gz` |
| Linux ARM64 | `linux-arm64-static.tar.gz` |
| macOS Apple silicon | `macos-arm64.tar.gz` |
| Windows x86-64 | `windows-x86_64.zip` |

Compare the archive's SHA-256 digest with its entry in `SHA256SUMS`.
Use `sha256sum` on Linux, `shasum -a 256` on macOS or `Get-FileHash` in PowerShell.
Extract the archive and put `shen-compose` (on Windows, `shen-compose.exe`)
in a directory on your PATH. Run `shen-compose --version` to check the installation.

See the [changelog](CHANGELOG.md) for release notes.

## Build from source

Use [Shen/JIT 0.19](https://github.com/tizoc/shen-jit/releases/tag/v0.19) or later,
which includes the kernel’s `source-positions` extension. With `shen-jit` on your PATH, run `make`.
If you keep it elsewhere, use `make SHEN_JIT=/path/to/shen-jit`. The resulting
`build/shen-compose` executable runs on its own. Run `make test` to test it.
The CLI tests also need Python 3.

## Example

Suppose `vendor/lib.shen` contains this function.

```shen
(define lookup
  Key -> (fetch Key))
```

### Add caching

Create a directory called `common` and put `(features "lookup")` in
`common/manifest.shen`. This tells shen-compose to read `common/lookup.shen`.

```shen
(target "lib.shen")

\\ Fetch the value only on a cache miss.
(replace-expressions lookup
  (match (fetch Key))
  (with (cached Key (freeze (original-expression)))))
```

`(original-expression)` stands for the matched call, `(fetch Key)`.
Wrapping it in `freeze` lets `cached` decide when to run it.

### Choose how the port fetches a value

Create a second directory called `port` with the same `manifest.shen`.
In `port/lookup.shen`, replace the call inside the cache wrapper.

```shen
(target "lib.shen")

\\ Use the port's native lookup.
(replace-expressions lookup
  (match (fetch Key))
  (with (native-fetch Key)))
```

### Put the layers together

Create `compose.shen` in the project directory. Each layer sees the result
of the previous one, so the order here matters.

```shen
(source "vendor")
(files "lib.shen")
(layer "common")
(layer "port")
(output "generated")
```

Run these commands from the project directory with `shen-compose` on your path.

```sh
mkdir generated
shen-compose
```

Here's the resulting `generated/lib.shen`.

```shen
(define lookup
  Key -> (cached Key (freeze (native-fetch Key))))
```

The application supplies `cached` and `native-fetch`. A port that uses the
library's original `fetch` can leave out the second layer.

See the [directive reference](DIRECTIVES.md) for other ways to change a
program, including wrapping a function, inserting a rule and replacing a
whole definition.

## Working with a project

By default, shen-compose reads `compose.shen`. Use `--config FILE` to select
another project. All paths are relative to the working directory. You can
also run the example without a project file.

```sh
shen-compose --source vendor --file lib.shen \
  --layer common --layer port --output generated
```

When using a project file, `--source` and `--output` override the corresponding
directories. Supplying any `--layer` options replaces the entire layer list.
For example, `shen-compose --layer common --list` shows just the shared edits.

List each input by filename. Each layer's manifest lists its feature files
in order, without the `.shen` suffix. Within a layer you can move a definition
and edit it once. To edit it again, use another layer. Missing or ambiguous
targets stop composition before any files are written.

### Reviewing generated code

* `shen-compose --list` shows the edits in application order without writing files.
* `shen-compose --check` verifies that the output is up to date. Use it in CI
  if you commit generated sources. It treats LF and CRLF as equivalent.
* `shen-compose --only-changed` emits new and modified forms for ports that
  already provide the original definitions. See [Emitting port overrides](DIRECTIVES.md#emitting-port-overrides).
* `shen-compose --reindent` formats Shen files after all layers have run.
  Add `(reindent)` to the project to make this the default. Otherwise the
  tool preserves the source layout and comments.

Use a separate, existing output directory. The tool leaves old files in place
when you remove them from the project. To catch unexpected outputs or missing
or unlisted inputs, append `--inventory INPUTS... -- OUTPUTS...` with the
filenames from each directory.

### Reviewing an upstream upgrade

Before regenerating, compare the forms your project edits in the new
source tree with their previous versions.

```sh
shen-compose --config compose.shen --source new/Sources --review-against old/Sources
```

The report names each affected file, change, role, operation, key and
feature. For example, an upstream change to a function you override may
need to be carried into the replacement by hand.

```text
types.shen  changed  hidden  override variancy  modifications/signatures.shen
core.shen  changed  target  append-rules factor-recognisors  modifications/compiler-fixes.shen
```

- `hidden` marks a full override or removal.
- `target` marks other edited forms, including changes outside a matched rule.
- `anchor` marks the reference point for an insertion or move.

The comparison ignores comments, whitespace and unrelated forms. Both
trees must contain the configured input files. Review file additions and
removals separately. Each layer sees the results of earlier layers on
both trees. Earlier layers must therefore apply to both inputs. The last
layer only needs to apply to the new tree.

Review writes no files and needs no output directory. A change alone
does not fail the command. Normal composition errors still fail after
the affected forms for that layer have been reported. Use a source diff
to inspect the changes and `--check` separately to verify generated files.

## Portable Shen API

Load `src/reindent.shen` followed by `src/compose.shen`. If your port doesn't
include the source position reader, load `extensions/source-positions.shen`
from the Shen kernel first. The engine takes byte lists and performs no file I/O.

```shen
(compose.apply (read-file-as-bytelist "vendor/lib.shen")
               (read-file-as-bytelist "one-file-patch.shen"))
```

For this single-file API omit `target`. For multiple files use
`(compose.apply-layers Files Layers)`. Files are `[Filename Bytes]` pairs
with LF input. Each layer is an ordered list of `[FeatureLabel Bytes]`
pairs with targets. The result has the same shape as Files.
`(compose.generate Filename Bytes)` optionally reindents one source.

## License

[BSD 3-Clause](LICENSE)
