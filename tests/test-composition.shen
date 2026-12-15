(set *hush* true)
(load "src/reindent.shen")
(load "src/compose.shen")
(set *hush* false)

(define test.equal
  _ X X -> true
  Label X Y -> (error "~A: expected ~S, got ~S" Label X Y))

(define test.reject
  Label Work ->
    (if (trap-error (do (thaw Work) false) (/. E true))
        true
        (error "accepted ~A" Label)))

(test.equal replace [[f new] [g old]]
  (compose.edit [override f] new [[f old] [g old]]))
(test.equal add-before [[a 1] [b 2]]
  (compose.edit [insert-before a b] 1 [[b 2]]))
(test.equal add-after [[a 1] [b 2]]
  (compose.edit [insert-after b a] 2 [[a 1]]))
(test.equal move [[b 2] [a 1]]
  (compose.edit [move-after a b] [] [[a 1] [b 2]]))
(test.equal deletion [[a 1]]
  (compose.edit [remove b] [] [[a 1] [b 2]]))

(test.reject missing-target (freeze (compose.edit [override g] [] [[f 0]])))
(test.reject duplicate (freeze (compose.edit [insert-after f g] [] [[f 0] [g 0]])))
(test.reject missing-anchor (freeze (compose.edit [insert-before a b] 1 [])))
(test.reject repeated-target
  (freeze (compose.resolve [[a src [override f] 1] [b src [override f] 2]] [[f 0]] [])))
(test.reject mismatched-name
  (freeze (compose.instructions feature src [[override f] [define g]] [[0 0] [0 0]])))
(test.reject unknown-file (freeze (compose.check-edits [[feature typo [remove f] []]] [src])))

\\ Match CLI input normalization on both LF and CRLF checkouts.
(define test.bytes
  Text -> (compose.lf (shen.str->bytes Text)))

\\ The edits are data. A defprolog may be implemented by a define, and
\\ parentheses in strings and comments must not affect the copied range.
(define test.splice
  Source Patch ->
    (let Read (compose.read-forms (test.bytes Patch))
         Edits (compose.instructions example src (hd Read) (hd (tl Read)))
      (compose.assemble (test.bytes Source) Edits)))

(test.equal source-spans
  (test.bytes "(package shen []
\\ replacement (
(define f X -> c#34;)c#34;)
(define g -> ok))")
  (test.splice "(package shen []
(defprolog f X <-- ;)
(define g -> ok))"
               "(override f)
\\ replacement (
(define f X -> c#34;)c#34;)"))

\\ Re-enter the wrapper on recursion. Only the definition name changes.
(test.equal wrap-recursion
  (test.bytes "(package shen []
\\ f
(define f/original X -> (f X))
(define f 0 -> done X -> (f/original X)))")
  (test.splice "(package shen []
\\ f
(define f X -> (f X)))"
               "(wrap f)
(define f 0 -> done X -> (f/original X))"))

(define test.rules
  Patch -> (test.splice "(package shen [] (define f X -> X))" Patch))

(test.equal prepend
  (test.bytes "(package shen [] (define f
  \\ extra
  0 -> zero X -> X))")
  (test.rules "(prepend-rules f
  \\ extra
  0 -> zero)"))
(test.equal append
  (test.bytes "(package shen [] (define f X -> X Y <- a where (g Y) _ -> b))")
  (test.rules "(append-rules f Y <- a where (g Y) _ -> b)"))
(test.equal prolog
  (test.bytes "(package shen [] (defprolog p X <-- (q X); Y <-- (r Y); _ <--;))")
  (test.splice "(package shen [] (defprolog p X <-- (q X);))"
               "(append-rules p Y <-- (r Y); _ <--;)"))

(test.reject alias-collision
  (freeze (test.splice "(package shen [] (define f -> a) (define f/original -> b))"
                       "(wrap f) (define f -> (f/original))")))
(test.reject wrong-kind (freeze (test.rules "(append-rules f X <--;)")))
(test.reject signed (freeze (test.rules "(wrap f) (define f { A --> A } X -> (f/original X))")))
(test.reject wrapper-arity (freeze (test.rules "(wrap f) (define f -> (f/original a))")))
(test.reject later-arity (freeze (test.rules "(prepend-rules f 1 -> a X Y -> b)")))
(test.reject unfinished-clause
  (freeze (test.splice "(package shen [] (defprolog p X <--;))"
                       "(append-rules p Y <-- (r Y))")))

\\ An anchor includes its guard and action. Names and spacing alone do
\\ not identify a rule. Keep comments with the rule they introduce.
(define test.anchored
  Patch -> (test.splice "(package shen [] (define f
  X -> a where (g X)
  \\ fallback
  X -> b))" Patch))

(test.equal before-fallback
  (test.bytes "(package shen [] (define f
  X -> a where (g X)
  0 -> zero
  \\ fallback
  X -> b))")
  (test.anchored "(insert-rule-before f (match X -> b)
  (insert
    0 -> zero))"))
(test.equal after-guard
  (test.bytes "(package shen [] (define f
  X -> a where (g X) 1 -> one
  \\ fallback
  X -> b))")
  (test.anchored "(insert-rule-after f (match X -> a
  where (g    X)) (insert 1 -> one))"))
(test.equal replace-fallback
  (test.bytes "(package shen [] (define f
  X -> a where (g X)
  \\ fallback
  1 -> one X -> c))")
  (test.anchored "(replace-rule f (match X -> b) (with 1 -> one X -> c))"))
(test.equal prolog-boundary
  (test.bytes "(package shen [] (defprolog p X <-- (q X) \\ ; ignored
; Y <-- (r Y); Z <--;))")
  (test.splice "(package shen [] (defprolog p X <-- (q X) \\ ; ignored
; Z <--;))" "(insert-rule-after p (match X <-- (q X);) (insert Y <-- (r Y);))"))

(test.reject missing-guard
  (freeze (test.anchored "(replace-rule f (match X -> a) (with X -> c))")))
(test.reject ambiguous
  (freeze (test.splice "(package shen [] (define f X -> a X -> a))"
                       "(replace-rule f (match X -> a) (with X -> b))")))
(test.reject multiple-anchors
  (freeze (test.anchored "(replace-rule f (match X -> a where (g X) X -> b) (with X -> c))")))
(test.reject wrong-label
  (freeze (test.anchored "(replace-rule f (match X -> b) (insert X -> c))")))
(test.reject wrong-replacement-kind
  (freeze (test.anchored "(replace-rule f (match X -> b) (with X <--;))")))
(test.reject wrong-replacement-arity
  (freeze (test.anchored "(replace-rule f (match X -> b) (with X Y -> c))")))

\\ Only a trailing top-level ellipsis can skip part of a rule.
(test.equal prefix
  (test.anchored "(replace-rule f (match X -> a where (g X)) (with X -> c))")
  (test.anchored "(replace-rule f (match X -> a ...) (with X -> c))"))
(test.equal prefix-prolog
  (test.bytes "(package shen [] (defprolog p X <-- (r X); X <-- (s X);))")
  (test.splice "(package shen [] (defprolog p X <-- (when (g X)) (q X); X <-- (s X);))"
    "(replace-rule p (match X <-- (when (g X)) ...) (with X <-- (r X);))"))
(test.equal literal-ellipsis
  (test.bytes "(package shen [] (define f X -> b))")
  (test.splice "(package shen [] (define f X -> (g ...)))"
    "(replace-rule f (match X -> (g ...)) (with X -> b))"))
(test.equal nested-layout
  (test.bytes "(package shen [] (define f
  X ->
    (g X
       c#34;line
    literalc#34;)
  \\ fallback
  X -> b))")
  (test.anchored "(replace-rule f
  (match X -> a ...)
  (with
    X ->
      (g X
         c#34;line
    literalc#34;)))"))
(test.reject ambiguous-prefix
  (freeze (test.anchored "(replace-rule f (match X -> ...) (with X -> c))")))
(test.reject absent-prefix
  (freeze (test.anchored "(insert-rule-before f (match Y -> ...) (insert X -> c))")))
(test.reject bare-ellipsis
  (freeze (test.rules "(replace-rule f (match ...) (with X -> c))")))
(test.reject misplaced-ellipsis
  (freeze (test.rules "(replace-rule f (match X ... X) (with X -> c))")))
(test.reject repeated-ellipsis
  (freeze (test.rules "(replace-rule f (match X ... ...) (with X -> c))")))
(test.reject empty-insert
  (freeze (test.rules "(insert-rule-after f (match X -> ...) (insert))")))
(test.reject empty-append (freeze (test.rules "(append-rules f)")))

\\ Preserve the matched bytes, including comments and internal spacing.
(test.equal original-guard
  (test.bytes "(package shen [] (define f 0 -> zero X  -> (g X) where (ok X)))")
  (test.splice "(package shen [] (define f X  -> (g X)))"
    "(replace-rule f (match X -> ...) (with 0 -> zero (original-rule) where (ok X)))"))
(test.equal original-prolog
  (test.bytes "(package shen [] (defprolog p X <-- (q X) \\ ; ignored
; Y <-- (r Y);))")
  (test.splice "(package shen [] (defprolog p X <-- (q X) \\ ; ignored
;))" "(replace-rule p (match X <-- ...) (with (original-rule) Y <-- (r Y);))"))
(test.equal original-nested
  (test.bytes "(package shen [] (define f X -> (g (original-rule))))")
  (test.rules "(replace-rule f (match X -> ...) (with X -> (g (original-rule))))"))
(test.reject duplicate-original
  (freeze (test.rules "(replace-rule f (match X -> ...) (with (original-rule) (original-rule)))")))
(test.reject original-inside-rule
  (freeze (test.rules "(replace-rule f (match X -> ...) (with X -> (original-rule)))")))
(test.reject original-in-insert
  (freeze (test.rules "(insert-rule-after f (match X -> ...) (insert (original-rule)))")))
(test.reject original-wrong-arity
  (freeze (test.rules "(replace-rule f (match X -> ...) (with (original-rule) X Y -> c))")))
(test.reject original-double-guard
  (freeze (test.anchored "(replace-rule f (match X -> a ...) (with (original-rule) where (h X)))")))

\\ Expression edits see the same input even in reverse order. An edit
\\ that introduces another target must not cause a second substitution.
(define test.expressions
  Patch -> (test.splice "(package shen [] (define f X -> (pair (g X) (h X))))" Patch))

(test.equal simultaneous
  (test.bytes "(package shen [] (define f X -> (pair (h X) (k X))))")
  (test.expressions "(replace-expressions f
    (match (h X)) (with (k X))
    (match (g X)) (with (h X)))"))
(test.equal expression-spans
  (test.bytes "(package shen [] (define f X -> [(wrap (g  X \\ keep )
)) | Rest]))")
  (test.splice "(package shen [] (define f X -> [(g  X \\ keep )
) | Rest]))"
               "(replace-expressions f (match (g X)) (with (wrap (original-expression))))"))
(test.equal literal-marker
  (test.bytes "(package shen [] (define f X -> (pair (g X) [c#34;(original-expression)c#34; (h X)])))")
  (test.expressions "(replace-expressions f
    (match (h X)) (with [c#34;(original-expression)c#34; (original-expression)]))"))
(test.equal expression-prolog
  (test.bytes "(package shen [] (defprolog p X <-- (r X);))")
  (test.splice "(package shen [] (defprolog p X <-- (q X);))"
               "(replace-expressions p (match (q X)) (with (r X)))"))
(test.equal expression-boundary
  (test.bytes "(package shen [] (define f X -> (pair a b)))")
  (test.splice "(package shen [] (define f X -> (pair(g X)b)))"
               "(replace-expressions f (match (g X)) (with a))"))
(test.reject missing-expression
  (freeze (test.expressions "(replace-expressions f (match (g Y)) (with (k Y)))")))
(test.reject ambiguous-expression
  (freeze (test.splice "(package shen [] (define f X -> (pair (g X) (g X))))"
                       "(replace-expressions f (match (g X)) (with a))")))
(test.equal counted-expression
  (test.bytes "(define f X -> (pair (h (g X)) (h (g  X))))")
  (test.splice "(define f X -> (pair (g X) (g  X)))"
               "(replace-expressions f (match 2 (g X)) (with (h (original-expression))))"))
(test.reject too-few-sites
  (freeze (test.expressions "(replace-expressions f (match 2 (g X)) (with a))")))
(test.reject too-many-sites
  (freeze (test.splice "(define f X -> (triple (g X) (g X) (g X)))"
                       "(replace-expressions f (match 2 (g X)) (with a))")))
(test.reject zero-count
  (freeze (test.expressions "(replace-expressions f (match 0 (missing X)) (with a))")))
(test.reject mixed-duplicate
  (freeze (test.expressions "(replace-expressions f (match 1 (g X)) (with a) (match (g X)) (with b))")))
(test.reject duplicate-expression
  (freeze (test.expressions "(replace-expressions f (match (g X)) (with a) (match (g X)) (with b))")))
(test.reject overlapping-expressions
  (freeze (test.expressions "(replace-expressions f
    (match (h X)) (with a) (match (pair (g X) (h X))) (with b))")))
(test.reject incomplete-pair
  (freeze (test.expressions "(replace-expressions f (match (h X)))")))
(test.reject empty-edits
  (freeze (test.expressions "(replace-expressions f)")))
(test.reject multiple-replacements
  (freeze (test.expressions "(replace-expressions f (match (h X)) (with a b))")))
(test.reject definition-header
  (freeze (test.expressions "(replace-expressions f (match f) (with g))")))

\\ Expressions use the same keys as whole-form edits. Names stay protected.
(test.equal keyed-expression
  (test.bytes "(set state 0) (set state 2) (declare f [A --> B]) (put a 3)")
  (test.splice "(set state 0) (set state 1) (declare f [A --> A]) (put a 1)"
    "(replace-expressions (set state 2) (match 1) (with 2))
     (replace-expressions (declare f) (match [A --> A]) (with [A --> B]))
     (replace-expressions (call put) (match 1) (with 3))"))
(test.reject protected-call
  (freeze (test.splice "(put x 1)" "(replace-expressions (call put) (match put) (with get))")))

(test.equal sequence-splice
  (test.bytes "(package p [x y] (put symbols [a b 2 c [a b 2] d]))")
  (test.splice "(package p [x] (put symbols [a b 1 c [a b 1] e]))"
    "(replace-sequences exports (match [x]) (with [x y]))
     (replace-sequences (call put)
       (match 2 [a b 1]) (with [a b 2])
       (match [e]) (with [d]))"))
(test.equal sequence-delete
  (test.bytes "(define f -> [])")
  (test.splice "(define f -> [a (g 1)])"
               "(replace-sequences f (match [a (g 1)]) (with []))"))
(test.equal sequence-parallel
  (test.bytes "(define f -> [b c | Tail])")
  (test.splice "(define f -> [a b | Tail])"
               "(replace-sequences f (match [a]) (with [b]) (match [b]) (with [c]))"))
(test.equal sequence-comments
  (test.bytes "(init [x \\ keep
y c])")
  (test.splice "(init [x \\ keep
a b c])" "(replace-sequences (call init) (match [a b]) (with [y]))"))
(test.reject ambiguous-sequence
  (freeze (test.splice "(init [a a])" "(replace-sequences (call init) (match [a]) (with []))")))
(test.reject count-sequence
  (freeze (test.splice "(init [a])" "(replace-sequences (call init) (match 2 [a]) (with [b]))")))
(test.reject sequence-overlap
  (freeze (test.splice "(init [a b c])"
    "(replace-sequences (call init) (match [a b]) (with [x]) (match [b c]) (with [y]))")))
(test.reject empty-sequence
  (freeze (test.splice "(init [a])" "(replace-sequences (call init) (match []) (with [b]))")))
(test.reject sequence-template
  (freeze (test.splice "(init [a])" "(replace-sequences (call init) (match [a]) (with b))")))
(test.reject sequence-improper
  (freeze (test.splice "(init [a])" "(replace-sequences (call init) (match [a]) (with [b | C]))")))
(test.reject sequence-cross-tail
  (freeze (test.splice "(init [a | [b]])" "(replace-sequences (call init) (match [a b]) (with [c]))")))
(test.reject sequence-explicit-cons
  (freeze (test.splice "(init (cons a []))" "(replace-sequences (call init) (match [a]) (with [b]))")))

(define test.indent
  Source Expected ->
    (let Output (indent.reindent (test.bytes Source))
      (do (test.equal indentation (test.bytes Expected) Output)
          (test.equal stable Output (indent.reindent Output)))))

(test.indent "(defprolog p
X <-- (f X)
(g X);
Y <--;
Z <-- (h Z);)

(defcc <name>
X :=
(f X);
<e> := [];)"
"(defprolog p
  X <-- (f X)
    (g X);
  Y <--;
  Z <-- (h Z);)

(defcc <name>
  X :=
    (f X);
  <e> := [];)
")

(test.indent "(define f
X    ->
c#34;two  spaces
   and morec#34;
where (g X)
\\ keep  this comment (
_    -> [a b])"
"(define f
  X    ->
    c#34;two  spaces
   and morec#34;
    where (g X)
  \\ keep  this comment (
  _    -> [a b])
")
(test.equal plain-file
  (test.bytes "(define f X -> yes)
(define g -> (f a))")
  (compose.apply (test.bytes "(define f X -> no)
(define g -> (f a))")
                 (test.bytes "(replace-expressions f (match no) (with yes))")))

(test.equal layers
  [["lib.shen" (test.bytes " (define f -> final)")]]
  (compose.apply-layers
    [["lib.shen" (test.bytes "(define f -> initial)")]]
    [[["base" (test.bytes "(target c#34;lib.shenc#34;) (override f) (define f -> common)")]]
     [["port" (test.bytes "(target c#34;lib.shenc#34;) (replace-expressions f (match common) (with final))")]]]))

(test.equal wrap-twice
  (test.bytes "(define f/original -> a) (define f/common -> (f/original)) (define f -> (f/common))")
  (compose.apply
    (compose.apply (test.bytes "(define f -> a)") (test.bytes "(wrap f) (define f -> (f/original))"))
    (test.bytes "(wrap f f/common) (define f -> (f/common))")))

(test.reject multiple-packages
  (freeze (test.splice "(package a [] (define f -> a)) (package b [] (define f -> b))"
                       "(override f) (define f -> c)")))

(output "Composition tests passed.~%")
