\\ Maintenance tool. Input is LF-normalized bytes. Only change line margins
\\ outside strings and comments. Keep alignment inside each line intact.
(package indent [shen]

(define horizontal?
  C -> (or (= C 32) (= C 9)))

(define strip
  [C | Cs] -> (strip Cs) where (horizontal? C)
  Cs -> Cs)

(define margin
  [32 | Cs] N -> (margin Cs (+ N 1))
  [9 | Cs] N -> (margin Cs (+ N (- 8 (shen.mod N 8))))
  _ N -> N)

(define pad
  0 Cs -> Cs
  N Cs -> [32 | (pad (- N 1) Cs)])

\\ A frame records the kind of form, the indentation of its opening
\\ line, its horizontal shift and whether the rule continues.
(define kind
  "package" -> outer
  "define" -> rules
  "defcc" -> clauses
  "defprolog" -> clauses
  _ -> nested)

(define word
  [] -> ""
  [C | _] -> "" where (or (horizontal? C) (element? C [40 41 91 93 59 34]))
  [C | Cs] -> (@s (n->string C) (word Cs)))

(define token
  [[clauses N D _] | S] ";" -> [[clauses N D false] | S]
  [[clauses N D _] | S] W -> [[clauses N D true] | S] where (element? W ["<--" ":="])
  [[rules N D _] | S] W -> [[rules N D (element? W ["->" "<-" "where"])] | S]
  S _ -> S)

\\ Scan one physical line. Quoted text and block comments can span lines.
\\ A trailing comment must not hide a pending arrow or clause terminator.
(define scan
  [] Mode S _ _ -> [Mode S]
  [34 | Cs] quoted S N D -> (scan Cs plain S N D)
  [42 92 | Cs] block S N D -> (scan Cs plain S N D)
  [_ | Cs] Mode S N D -> (scan Cs Mode S N D) where (not (= Mode plain))
  [92 92 | _] _ S _ _ -> [comment S]
  [92 42 | Cs] _ S N D -> (scan Cs block S N D)
  [34 | Cs] _ S N D -> (scan Cs quoted (token S "") N D)
  [40 | Cs] _ S N D -> (scan Cs plain [[(kind (word Cs)) N D false] | (token S "")] N D)
  [91 | Cs] _ S N D -> (scan Cs plain [[brackets N D false] | (token S "")] N D)
  [93 | Cs] _ [[brackets | _] | S] N D -> (scan Cs plain S N D)
  [41 | Cs] _ [[K | _] | S] N D -> (scan Cs plain S N D) where (not (= K brackets))
  [C | _] _ _ _ _ -> (error "unexpected closing delimiter") where (or (= C 41) (= C 93))
  [59 | Cs] _ S N D -> (scan Cs plain (token S ";") N D)
  [C | Cs] _ S N D -> (scan Cs plain S N D) where (horizontal? C)
  Cs _ S N D -> (scan (skip-word Cs) plain (token S (word Cs)) N D))

(define skip-word
  [] -> []
  [C | Cs] -> [C | Cs] where (or (horizontal? C) (element? C [40 41 91 93 59 34]))
  [_ | Cs] -> (skip-word Cs))

\\ If a rule moves, carry its aligned continuations along with it.
(define column
  [] _ _ -> 0
  [[outer | _] | _] _ _ -> 0
  [[_ N _ _] | _] [C | _] _ -> N where (or (= C 41) (= C 93))
  [[Kind N D _] | _] _ Old -> (larger-column (+ Old D) (+ N 2)) where (element? Kind [nested brackets])
  [[_ N D true] | _] _ Old -> (larger-column (+ Old D) (+ N 4))
  [[_ N D _] | _] Cs Old -> (larger-column (+ Old D) (+ N 4)) where (element? (word Cs) ["where" "<--" ":="])
  [[_ N _ _] | _] _ _ -> (+ N 2))

(define larger-column
  X Y -> (if (> X Y) X Y))

\\ Retain blank lines embedded in literals verbatim. Elsewhere hold one
\\ blank line until another nonempty line arrives, dropping trailing blanks.
(define lines
  [] [] plain [] _ Acc -> (reverse Acc)
  [] [] _ _ _ _ -> (error "unterminated form, comment or string")
  [] Line Mode S Blank Acc -> (lines [10] Line Mode S Blank Acc)
  [10 | Cs] Line plain S _ Acc ->
    (lines Cs [] plain S (not (empty? Acc)) Acc) where (empty? (strip Line))
  [10 | Cs] Line Mode S Blank Acc ->
    (let Raw (reverse Line)
         Body (if (= Mode plain) (strip Raw) Raw)
         Old (margin Raw 0)
         Col (if (= Mode plain) (column S Body Old) 0)
         State (scan Body Mode S Col (- Col Old))
         End (hd State)
         Text (if (= End plain) (reverse (strip (reverse Body))) Body)
         Before (if Blank [10 | Acc] Acc)
         Out [10 | (append (reverse Text) (pad Col Before))]
      (lines Cs [] (if (= End comment) plain End) (hd (tl State)) false Out))
  [C | Cs] Line Mode S Blank Acc ->
    (lines Cs [C | Line] Mode S Blank Acc))

(define reindent
  Bytes -> (lines Bytes [] plain [] false []))

\\ Move a nested insert/with block to definition level. Start with the
\\ enclosing definition's frame so the scanner preserves literal lines
\\ and moves aligned continuations by the same amount as the first rule.
(define rule-tail
  Kind [10 | Cs] ->
    (let Shift (- 2 (margin Cs 0))
         Frame [(kind (str Kind)) 0 Shift false]
         Lines (lines Cs [] plain [Frame] false [])
      [10 | (reverse (tl (reverse Lines)))])
  _ Cs -> Cs)

)
