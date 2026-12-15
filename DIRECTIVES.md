# Directive reference

Feature files are data. The standalone composer reads them
before package expansion and never loads their definitions into the host.

```shen
(target "prolog.shen")

(override pvar?)

(define pvar?
  X -> (and (absvector? X)
            (= (trap-error (<-address X 0) (/. E not-pvar)) pvar)))

(insert-after example pvar?)

(define example -> true)
```

Put a comment **before** each override directive explaining what
differs from upstream and why. Comments between the directive and the
definition become part of the generated kernel source.

The target selects the file until the next target. Whole definitions
follow their directives as ordinary Shen forms. Rule and expression edits
contain their changes directly inside the directive.

| Directive | Effect |
| --- | --- |
| (override KEY) | Replace an existing form in place. |
| (prepend-rules NAME RULES) | Try the additional rules before the original rules. |
| (append-rules NAME RULES) | Try the additional rules after the original rules. |
| (replace-rule NAME (match RULE) (with RULES)) | Replace one matching rule with one or more new rules. |
| (insert-rule-before NAME (match RULE) (insert RULES)) | Add rules immediately before the matching rule. |
| (insert-rule-after NAME (match RULE) (insert RULES)) | Add rules immediately after the matching rule. |
| (replace-expressions KEY (match EXPR) (with EXPR) ...) | Replace exact subexpressions in a keyed form. |
| (replace-sequences KEY (match [ITEMS]) (with [ITEMS]) ...) | Splice consecutive elements of a bracketed list. |
| (wrap NAME) | Rename the original definition to NAME/original and install the following definition under NAME. |
| (insert-before KEY ANCHOR) | Add a new form immediately before the anchor. |
| (insert-after KEY ANCHOR) | Add a new form immediately after the anchor. |
| (remove KEY) | Omit an existing form. |
| (move-after KEY ANCHOR) | Move the original form with its comments. |
| (exports [NAMES]) | Replace the package export list. |
| (add-file "dict.shen") | Introduce a file from the following package and leading comments. |

A file being edited can contain ordinary top-level forms or a single
package. Use `exports` and `add-file` with packages. An added file must
be the only edit of that file in its layer. Its package can be edited
in subsequent layers.

Keys are local to a file. A function uses its bare name, including when
a defprolog is replaced by a define. Other keys include (declare NAME),
(set NAME), (set NAME 2) for the second assignment, (default NAME) for
a guarded default, and (call NAME) for a top-level initializer. Repeated
sets and calls have keys such as (set NAME 3) and (call NAME 2). A full override can change the arity. Test compiled behavior too.

## Extending a definition

Use a rule extension when the change adds cases at either end. For
example, `compiler-fixes.shen` supplies the missing
base case for an exhausted list of cond clauses.

```shen
(target "core.shen")
(append-rules factor-recognisors
  [] -> [simple-error "condition failure"])
```

Put comments intended for the generated source alongside the new rules.
Check rule priority carefully. A catch-all can make an appended rule
unreachable.

Use `wrap` for a `define` that needs to call the previous implementation.
In `programmable-patterns.shen`, `sigxrules`
calls `(sigxrules/original Def)` and transforms the parsed rules. The
composer renames only the definition head, so recursive calls go through
the wrapper. The helper name must be free in the target file.
Use `(wrap NAME ALIAS)` to name it explicitly, for example when a later
layer wraps the same function again. Call that alias in the new definition.

## Matching an existing rule

Use `match` to identify exactly one upstream rule. Use `with` to replace
it or `insert` to add rules before or after it. For example,
`compiler-fixes.shen` keeps the check for known
types ahead of the special case for cond.

```shen
(target "reader.shen")
(insert-rule-after process-applications
  (match X Types -> X where (element? X Types))
  (insert
    [cond | X] Types -> [cond | (process-cond-clauses X Types)]))
```

By default, the whole rule must match, including variable names, actions,
guards and the final semicolon of a Prolog clause. Whitespace and comments
outside strings are ignored. For example,
`type-failure-hook.shen` changes the first clause
of the checker and keeps the other 19.

```shen
(target "t-star.shen")
(replace-rule system-S-h
  (match X A Hyp <-- (when (value *spy*)) (show [X (intern ":") A] Hyp);)
  (with
    X A Hyp <-- (when (value *watching*)) (watch X A Hyp);))
```

To match only a prefix, end the match with `...`. A single trailing
`...` matches zero or more remaining forms within that rule. It needs a
nonempty prefix. Nested expressions match literally. A missing or
ambiguous match stops generation in both modes.

A replacement discards the entire matched rule unless you include
`(original-rule)` in the `with` block. For example,
`programmable-patterns.shen` handles a
custom pattern first, then adds a guard to the upstream constructor rule.

```shen
(replace-rule triple-stack
  (match Test [[C Sa Sb] | S] [Ti | T] Continue -> ...)
  (with
    Test [[@p shen.custom-pattern Pattern] | S] [Ti | T] Continue ->
      (custom-pattern-triple-stack Test Pattern S Ti T Continue)
    (original-rule)
      where (constructor? C)))
```

Use the marker once at a rule boundary. It copies the complete matched
rule, including any existing guard or Prolog terminator. The composer
checks the expanded rules against the original arity. With a partial
match, upstream changes beyond the prefix pass through the marker.
Use a complete match when those changes should trigger review.

The target determines the rule syntax (`define` or `defprolog`) and
arity. Supply one or more new rules. Rule edits and wrappers require
definitions without inline type signatures. Choose one edit per name.

## Replacing expressions

Use `replace-expressions` when a few nested calls change inside a longer
definition. In `source-forms.shen`, both successful
paths through the reader now process the parsed forms.

```shen
(replace-expressions read-loop
  (match (compile (/. X (<s-exprs> X)) Bytes))
  (with (process-sexprs (original-expression)))

  (match (do (record-it Bytes) Parse))
  (with (do (record-it Bytes) (process-sexprs Parse))))
```

Each pair takes one expression on each side. The composer finds all
matches in the original definition before applying any change. By
default each match must occur exactly once. To replace a known number of
identical expressions, specify a positive integer before the expression.

```shen
(replace-expressions read-loop
  (match 2 (append Bytes [Byte]))
  (with [Byte | Bytes]))
```

This pair replaces both occurrences. Generation fails if the expression
occurs once or three times. Each replacement gets its own original source
span. Duplicate targets and overlapping matches still stop generation.
Use `(original-expression)` inside a replacement to copy
the matched source, including its internal spacing and comments.

Matching compares parsed forms literally, including variable names.
There are no wildcards or variable bindings. The search skips nodes
synthesized by the reader. Both replacement directives take the same keys
as whole-form edits, including numbered calls and assignments. They search
the definition body (including patterns and guards), call arguments,
assignment value, declaration signature, guarded initializer branches or
package export list. The key itself stays outside the search.

```shen
(replace-expressions (set *limit*) (match 10) (with 20))
(replace-expressions (call configure 2) (match (mode old)) (with (mode new)))
```

## Replacing list elements

Use `replace-sequences` to change part of a list while inheriting other
upstream entries. For example, extend a table of alternating names and
arities, then drop an obsolete entry.

```shen
(replace-sequences (call initialise-arity-table)
  (match [release 0])
  (with [release 0 register-source-form 2 unregister-source-form 1])

  (match [obsolete 1])
  (with []))

(replace-sequences exports
  (match [read write])
  (with [read flush write]))
```

Both sides must be literal, proper bracketed lists. The match must contain
at least one element. The replacement contributes only the elements inside
its brackets. Use `(with [])` to delete a run. To insert items, repeat the
adjacent entries you want to keep. The replacement is literal, so
`(original-expression)` applies only to `replace-expressions`.

Matches must be consecutive siblings in a written bracketed list. A nested
list can be a single element or contain a match of its own. Matches cannot
cross a `|` tail boundary. Parenthesized calls and explicit `cons` forms
do not count as bracketed lists. Use `(match 2 [old 1])` to require exactly
two occurrences. All pairs match the original input simultaneously and
duplicate or overlapping edits fail. Comments outside the matched spans
are preserved.

## Source layout

Source positions let the composer
splice the original bytes. The reindenter keeps
alignment within lines. Generation checks the parsed forms before and
after indentation and checks that a second pass changes nothing. It
validates all files before writing any output.

## Emitting port overrides

Use `--only-changed` or add `(only-changed)` to a project when the build
already supplies the original definitions. The composer applies all layers
first. It then compares each final form to the input form with the same key
and emits additions and changed forms in final order. Layout, comments,
moves and edits undone by a later layer do not count as changes. A removal
cannot delete a definition from a separately compiled library.

Each `.shen` input still produces a file, even if its body becomes empty.
Packages retain their header and final exports. New files are emitted in
full and unchanged non-Shen assets are omitted. Filtering runs before
`--reindent` and applies to `--check` too. The portable equivalent for one
source is `(compose.only-changed OriginalBytes ComposedBytes)`.
