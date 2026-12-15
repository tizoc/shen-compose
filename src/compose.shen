\\ Data files are read without evaluating or macroexpanding their forms.
\\ Source positions are tails of the original input. Retain the bytes
\\ between consecutive forms so leading comments travel with their form.
(package compose [shen indent.reindent indent.rule-tail target override insert-before insert-after
                  wrap prepend-rules append-rules replace-rule insert-rule-before insert-rule-after
                  move-after remove exports add-file default call replace-expressions replace-sequences original-expression
                  match with insert original-rule ...]

(define lf
  [] -> []
  [13 10 | Cs] -> [10 | (lf Cs)]
  [C | Cs] -> [C | (lf Cs)])

(define take-n
  0 _ -> []
  N [C | Cs] -> [C | (take-n (- N 1) Cs)])

(define between
  From To -> (take-n (- (length From) (length To)) From))

(define read-forms
  Bytes -> (shen.x.source-positions.read-with-positions Bytes))

\\ Function names survive changes between define, defcc and defprolog.
\\ Separate declarations, global assignments and initializer calls.
(define form-key
  [Kind Name | _] -> Name where (element? Kind [define defun defcc defprolog])
  [declare Name | _] -> [declare Name]
  [set Name _] -> [set Name]
  [if [not [bound? Name]] | _] -> [default Name]
  [Head | _] -> [call Head])

(define unique-key
  [Kind Name] Seen -> (occurrence Kind Name 2 Seen)
    where (and (element? Kind [set call]) (element? [Kind Name] Seen))
  Key _ -> Key)

(define occurrence
  Kind Name N Seen -> (if (element? [Kind Name N] Seen)
                           (occurrence Kind Name (+ N 1) Seen)
                           [Kind Name N]))

(define split-body
  [] [] Last _ -> [[end Last]]
  [Form | Fs] [[_ To | _] | Ns] Last Seen ->
    (let Key (unique-key (form-key Form) Seen)
      (if (element? Key Seen)
          (error "duplicate source form ~S" Key)
          [[Key (between Last To)] | (split-body Fs Ns To [Key | Seen])])))

(define split-package
  Bytes [[[package _ _ | Forms]] [[_ _ _ _ [From To | _] | Nodes]]] ->
    [[prefix (between Bytes From)] [exports (between From To)]
     | (split-body Forms Nodes To [])]
  Bytes [Forms Nodes] ->
    (if (some-package? Forms)
        (error "expected plain forms or one package")
        (split-body Forms Nodes Bytes [])))

(define some-package?
  [] -> false
  [[package | _] | _] -> true
  [_ | Fs] -> (some-package? Fs))

\\ Each edit carries its feature, destination, directive and source bytes.
(define instructions
  _ _ [] [] -> []
  F _ [[target File] | Fs] [_ | Ns] -> (instructions F File Fs Ns)
  F File [[exports _] | Fs] [[_ _ _ [From To | _]] | Ns] ->
    [[F File [override exports] (between From To)] | (instructions F File Fs Ns)]
  F File [[add-file Name] [package | _] | Fs] [[_ From | _] [_ To | _] | Ns] ->
    [[F Name [add-file Name] (between From To)] | (instructions F File Fs Ns)]
  F File [[remove Key] | Fs] [_ | Ns] ->
    [[F File [remove Key] []] | (instructions F File Fs Ns)]
  F File [[move-after Key Anchor] | Fs] [_ | Ns] ->
    [[F File [move-after Key Anchor] []] | (instructions F File Fs Ns)]
  F File [[Op Key | Pairs] | Fs] [[_ _ _ _ | Nodes] | Ns] ->
    [[F File [Op Key] [Pairs Nodes]] | (instructions F File Fs Ns)]
    where (and (element? Op [replace-expressions replace-sequences]) (cons? Pairs))
  F File [[Op Key [match | Anchor] [Label | Extra]] | Fs]
         [[_ _ _ _ _ [_ To [_ From | _] | _]] | Ns] ->
    [[F File [Op Key] [Anchor Extra (between From To)]] | (instructions F File Fs Ns)]
    where (and (anchored? Op) (= Label (if (= Op replace-rule) with insert)))
  F File [[Op Key | Extra] | Fs] [[_ To _ [_ From | _] | _] | Ns] ->
    [[F File [Op Key] [[] Extra (between From To)]] | (instructions F File Fs Ns)]
    where (element? Op [prepend-rules append-rules])
  F File [[wrap Key | Alias] [define Key | Extra] | Fs] [[_ From | _] [_ To | _] | Ns] ->
    [[F File [wrap Key] [Extra (between From To) (wrapper-name Key Alias)]] | (instructions F File Fs Ns)]
    where (and (cons? Extra) (not (= (hd Extra) (intern "{"))))
  F File [[Op Key | Args] Body | Fs] [[_ From | _] [_ To | _] | Ns] ->
    [[F File [Op Key | Args] (between From To)] | (instructions F File Fs Ns)]
    where (and (element? Op [override insert-before insert-after])
               (= (base-key Key) (form-key Body)))
  F File [Bad | _] _ -> (error "~A in ~A: invalid directive or mismatched body ~S" F File Bad))

(define anchored?
  Op -> (element? Op [replace-rule insert-rule-before insert-rule-after]))

(define base-key
  [Kind Name N] -> [Kind Name] where (and (element? Kind [set call]) (number? N))
  Key -> Key)

\\ The resolver only needs ordered [key payload] pairs.
(define insert-at
  _ _ Anchor [] -> (error "missing anchor ~S" Anchor)
  insert-before Pair Anchor [[Anchor Value] | Rest] -> [Pair [Anchor Value] | Rest]
  insert-after Pair Anchor [[Anchor Value] | Rest] -> [[Anchor Value] Pair | Rest]
  Op Pair Anchor [P | Ps] -> [P | (insert-at Op Pair Anchor Ps)])

(define replace-at
  _ Key _ [] -> (error "missing target ~S" Key)
  override Key Value [[Key _] | Rest] -> [[Key Value] | Rest]
  remove Key _ [[Key _] | Rest] -> Rest
  Op Key Value [P | Ps] -> [P | (replace-at Op Key Value Ps)])

\\ Work on raw rules so a pattern or action counts as one form. Check
\\ every extra clause against the first upstream head before splicing.
(define head-size
  define [Arrow | _] -> 0 where (element? Arrow [-> <-])
  defprolog [Arrow | _] -> 0 where (= Arrow (intern "<--"))
  Kind [_ | More] -> (+ 1 (head-size Kind More))
  _ [] -> (error "missing rule arrow"))

(define next-rule
  define [_ _ where _ | Rest] -> Rest
  define [_ _ | Rest] -> Rest
  defprolog [Semi | Rest] -> Rest where (= Semi (intern ";"))
  defprolog [_ | More] -> (next-rule defprolog More)
  _ _ -> (error "incomplete rule"))

(define split-rules
  Kind Arity Rules ->
    (if (= Arity (head-size Kind Rules))
        (let Rest (next-rule Kind (tail-n Arity Rules))
          [(between Rules Rest) | (if (empty? Rest) [] (split-rules Kind Arity Rest))])
        (error "expected ~A arguments per rule" Arity)))

(define tail-n
  0 X -> X
  N [_ | X] -> (tail-n (- N 1) X))

\\ Only the name token changes. Recursive calls still enter the wrapper.
(define wrapper-name
  Key [] -> (intern (cn (str Key) "/original"))
  _ [Alias] -> Alias where (symbol? Alias)
  Key _ -> (error "expected (wrap ~A) or (wrap ~A ALIAS)" Key Key))

(define wrapped
  Key Parts Bytes From To Body Alias ->
    (let Original (append (between Bytes From) (shen.str->bytes (str Alias)) To)
      (edit [insert-before Alias Key] Original (replace-at override Key Body Parts))))

(define join-rules
  First Second -> (append (reverse (tl (reverse First))) Second))

\\ The position reader omits semicolons. Consume the terminator after
\\ the last positioned goal, even if a comment contains another semicolon.
(defcc <clause-end>
  shen.<whitespaces> <clause-end> := skip;
  shen.<comment> <clause-end> := skip;
  shen.<semicolon> := skip;)

(define rule-end
  define N Nodes -> (hd (tl (hd (tail-n (- N 1) Nodes))))
  defprolog N Nodes -> (hd (<clause-end> (rule-end define (- N 1) Nodes))))

\\ A final ... consumes only the rest of this rule. Nested forms are
\\ compared literally, including any symbols named ... inside them.
(define check-anchor
  [... | _] -> (error "expected a nonempty prefix before ...")
  [] -> (error "empty match")
  Anchor -> (if (element? ... (tl (reverse Anchor)))
                (error "... must end the match")
                Anchor))

(define matches-rule?
  [...] _ -> true
  [X | Xs] [X | Ys] -> (matches-rule? Xs Ys)
  [] [] -> true
  _ _ -> false)

\\ Keep three boundaries so inserting before a rule keeps its leading
\\ comments attached, and replacing it retains those comments.
(define locate-rule
  _ _ [] _ _ [] -> (error "no matching rule")
  _ _ [] _ _ Match -> Match
  Kind Anchor [Rule | Rest] Nodes Before Match ->
    (let N (length Rule)
         After (rule-end Kind N Nodes)
         Next (cases (not (matches-rule? Anchor Rule)) Match
                     (cons? Match) (error "ambiguous rule")
                     true [Before (hd (hd Nodes)) After])
      (if (empty? After)
          (error "missing rule position")
          (locate-rule Kind Anchor Rest (tail-n N Nodes) After Next))))

(define splice-rule
  insert-rule-before Bytes Tail [Before _ _] -> (append (between Bytes Before) (join-rules Tail Before))
  insert-rule-after Bytes Tail [_ _ After] -> (append (between Bytes After) (join-rules Tail After))
  replace-rule Bytes Tail [_ Start After] ->
    (if (empty? Start)
        (error "missing rule position")
        (append (between Bytes Start) (join-rules (drop-space Tail) After))))

\\ The marker must follow zero or more complete rules. Locate it in
\\ the reindented block, then copy the matched source without reprinting it.
(define marker-index
  [[original-rule] | Rest] -> (if (element? [original-rule] Rest)
                                  (error "duplicate (original-rule)")
                                  0)
  [_ | Rest] -> (+ 1 (marker-index Rest)))

(define expand-original
  Kind Arity Tail [_ Start After] [[Extra] [[_ _ | Nodes]]] ->
    (let Index (marker-index Extra)
         Prefix (if (= Index 0) [] (split-rules Kind Arity (take-n Index Extra)))
         Marker (hd (tail-n Index Nodes))
         Expanded (append (between [40 | Tail] (hd Marker)) (between Start After) (hd (tl Marker)))
         Checked (split-rules Kind Arity (hd (raw Expanded)))
      (tl Expanded))
    where (cons? Start)
  _ _ _ _ _ -> (error "missing rule position"))

(define prepare-rules
  replace-rule Kind Arity Extra Tail Span ->
    (expand-original Kind Arity Tail Span (read-forms [40 | Tail]))
    where (element? [original-rule] Extra)
  _ Kind Arity Extra Tail _ ->
    (if (element? [original-rule] Extra)
        (error "(original-rule) requires replace-rule")
        (do (split-rules Kind Arity Extra) Tail)))

\\ Index the replacement templates by exact, unexpanded expression.
(define expression-edits
  _ [] [] -> []
  Op [[match X] | Rest] Ns -> (expression-edits Op [[match 1 X] | Rest] Ns)
  _ [[match N _] | _] _ ->
    (error "expected a positive match count, got ~S" N)
    where (not (and (number? N) (integer? N) (> N 0)))
  Op [[match N X] [with Y] | Rest] [Match [_ _ _ Node] | Ns] ->
    (let Pattern (if (= Op replace-sequences)
                     (sequence-pattern X (hd (reverse Match)) Y Node)
                     X)
         More (expression-edits Op Rest Ns)
      (if (empty? (assoc Pattern More))
          [[Pattern N Y Node] | More]
          (error "duplicate ~A match ~S" (edit-kind Op) Pattern)))
  _ _ _ -> (error "expected (match [COUNT] EXPR) (with EXPR) pairs"))

\\ Collect positions in source order before changing anything. Descend
\\ through synthesized list nodes, but only match written expressions.
(define expression-sites
  _ [] [] -> []
  Edits [X | Xs] [[From To | Children] | Ns] ->
    (let Nested (if (cons? Children) (expression-sites Edits X Children) [])
         Rest (append Nested (expression-sites Edits Xs Ns))
      (if (and (cons? From) (cons? (assoc X Edits)))
          [[X From To] | Rest]
          Rest)))

(define edit-kind
  replace-sequences -> "sequence"
  replace-expressions -> "expression")

(define check-sites
  _ [] _ -> true
  Kind [[X N | _] | Edits] Sites ->
    (let Found (site-count X Sites 0)
      (cases (= Found N) (check-sites Kind Edits Sites)
             (= N 1) (if (= Found 0) (error "no matching ~A ~S" Kind X)
                                     (error "ambiguous ~A ~S" Kind X))
             true (error "expected ~A matches for ~S, found ~A" N X Found))))

(define site-count
  _ [] N -> N
  X [[X | _] | Sites] N -> (site-count X Sites (+ N 1))
  X [_ | Sites] N -> (site-count X Sites N))

\\ Parentheses can separate adjacent atoms. Preserve that boundary
\\ when replacing a parenthesized form with an atom.
(define join-expression
  [] Right -> Right
  Left [] -> Left
  Left Right ->
    (let Delimiters [9 10 13 32 34 40 41 59 91 93]
      (if (or (element? (hd Right) Delimiters) (element? (hd (reverse Left)) Delimiters))
          (append Left Right)
          (append Left [32 | Right]))))

\\ Both template markers and definition edits are disjoint source spans.
\\ A nested match starts before the previous span ends.
(define splice-expressions
  From To [] _ -> (between From To)
  From To [[X Start End] | Rest] Render ->
    (if (> (length Start) (length From))
        (error "overlapping expression ~S" X)
        (join-expression (between From Start)
          (join-expression (Render X Start End) (splice-expressions End To Rest Render)))))

(define render-expression
  [_ _ Template [From To | Children]] Start End ->
    (let Markers (expression-sites [[[original-expression]]] [Template] [[From To | Children]])
      (splice-expressions From To Markers (/. X A B (between Start End))))
    where (cons? From)
  _ _ _ -> (error "missing replacement expression position"))

\\ A written bracket list is a chain of cons forms. Only its first cons
\\ has a position. A positioned tail after | starts a separate expression.
(define sequence-items
  [] [_ _] -> []
  [cons X Tail] [_ _ _ _ [[] [] | Ns]] -> [X | (sequence-items Tail [[] [] | Ns])]
  _ _ -> (error "expected a proper bracketed sequence"))

(define sequence-pattern
  X M Y N ->
    (let Checked (sequence-items Y N)
      (sequence-items X M))
    where (and (cons? X) (bracketed? (hd M)) (bracketed? (hd N)))
  _ _ _ _ -> (error "expected a nonempty bracketed match and a bracketed replacement"))

(define bracketed?
  [91 | _] -> true
  _ -> false)

\\ Match only siblings. Return the source tail just after the final item.
(define sequence-end
  [X] [cons X _] [_ [From End | _] _] -> [End] where (cons? From)
  [X | More] [cons X Tail] [_ _ [[] [] | Ns]] -> (sequence-end More Tail Ns)
  _ _ _ -> [])

(define sequence-hits
  [] _ _ -> []
  [[Pattern | _] | More] Form Children ->
    (let End (sequence-end Pattern Form Children)
         Rest (sequence-hits More Form Children)
      (if (empty? End) Rest
          (let Start (hd (hd (tl Children)))
            (if (empty? Start) Rest [[Pattern Start (hd End)] | Rest])))))

(define sequence-sites
  _ [] [] -> []
  Edits [Form | Fs] [[From _ | Children] | Ns] ->
    (let Here (if (and (cons? Children) (or (empty? From) (bracketed? From)))
                  (sequence-hits Edits Form Children) [])
         Nested (if (empty? Children) [] (sequence-sites Edits Form Children))
      (append Here (append Nested (sequence-sites Edits Fs Ns)))))

(define sequence-bytes
  [_ _ _ [[91 | From] To | _]] -> (take-n (- (- (length From) (length To)) 1) From))

\\ Keep the key out of the search. A package export list is itself the body.
(define edit-body
  exports Forms -> Forms
  [call | _] [[[_ | Body]] [[_ _ _ | Nodes]]] -> [Body Nodes]
  _ [[[_ _ | Body]] [[_ _ _ _ | Nodes]]] -> [Body Nodes])

(define change-definition
  Op Key Parts Bytes Forms [Pairs Positions] ->
    (let Edits (expression-edits Op Pairs Positions)
         Body (edit-body Key Forms)
         Seq? (= Op replace-sequences)
         Sites (if Seq?
                   (sequence-sites Edits (hd Body) (hd (tl Body)))
                   (expression-sites Edits (hd Body) (hd (tl Body))))
         Checked (check-sites (edit-kind Op) Edits Sites)
         New (splice-expressions Bytes [] Sites
               (/. X Start End (if Seq? (sequence-bytes (assoc X Edits))
                                       (render-expression (assoc X Edits) Start End))))
      (replace-at override Key New Parts))
    where (element? Op [replace-expressions replace-sequences])
  wrap Key Parts Bytes [[[define Key | Old]] [[_ _ _ [From To | _] | _]]] [Extra Body Alias] ->
    (let Checked (split-rules define (head-size define Old) Extra)
      (wrapped Key Parts Bytes From To Body Alias))
    where (not (= (hd Old) (intern "{")))
  Op Key Parts Bytes [[[Kind Key | Old]] [[_ _ _ [_ To | _] | Nodes]]] [Anchor Extra Tail] ->
    (let Arity (head-size Kind Old)
         Span (if (anchored? Op)
                  (locate-rule Kind (check-anchor Anchor) (split-rules Kind Arity Old) Nodes To [])
                  [])
         Layout (if (anchored? Op) (indent.rule-tail Kind Tail) Tail)
         Rules (prepare-rules Op Kind Arity Extra Layout Span)
         New (cases (= Op prepend-rules) (append (between Bytes To) (join-rules Rules To))
                    (= Op append-rules) (join-rules Bytes Rules)
                    true (splice-rule Op Bytes Rules Span))
      (replace-at override Key New Parts))
    where (and (not (= Op wrap)) (element? Kind [define defprolog])
               (not (= (hd Old) (intern "{"))) (cons? Extra) (not (= (hd Extra) (intern "{"))))
  Op Key _ _ _ _ -> (error "incompatible definitions for ~A ~A" Op Key))

(define edit
  [Op Key] Value Parts ->
    (let Pair (assoc Key Parts)
      (if (empty? Pair)
          (error "missing target ~S" Key)
          (let Bytes (hd (tl Pair))
            (change-definition Op Key Parts Bytes (read-forms Bytes) Value))))
    where (or (anchored? Op) (element? Op [wrap prepend-rules append-rules replace-expressions replace-sequences]))
  [Op Key] Value Parts -> (replace-at Op Key Value Parts) where (element? Op [override remove])
  [move-after Key Anchor] _ Parts ->
    (let Remaining (replace-at remove Key [] Parts)
      (insert-at insert-after (assoc Key Parts) Anchor Remaining))
  [Op Key Anchor] Value Parts ->
    (if (empty? (assoc Key Parts))
        (insert-at Op [Key Value] Anchor Parts)
        (error "already defined ~S" Key))
    where (element? Op [insert-before insert-after])
  Bad _ _ -> (error "invalid operation ~S" Bad))

(define resolve
  [] Parts _ -> Parts
  [[F File Op Bytes] | Rest] Parts Seen ->
    (let Key (hd (tl Op))
         Next (if (= (hd Op) move-after) Op Key)
         Updated (trap-error
                   (if (element? Next Seen)
                       (error "repeated edit of ~S" Key)
                       (edit Op Bytes Parts))
                   (/. E (error "~A in ~A: ~A" F File (error-to-string E))))
      (resolve Rest Updated [Next | Seen])))

(define for-file
  _ [] -> []
  File [[F File Op Value] | Rest] -> [[F File Op Value] | (for-file File Rest)]
  File [_ | Rest] -> (for-file File Rest))

(define assemble
  Bytes [] -> Bytes
  Bytes Edits ->
    (let Parts (split-package Bytes (read-forms Bytes))
         Final (resolve Edits Parts [])
         Result (mapcan (/. P (hd (tl P))) Final)
         Check (split-package Result (read-forms Result))
      (if (= (map (fn hd) Final) (map (fn hd) Check))
          Result
          (error "composed names or order do not match the edits"))))

(define additions
  [] -> []
  [[_ Name [add-file Name] _] | Rest] -> [Name | (additions Rest)]
  [_ | Rest] -> (additions Rest))

(define check-edits
  [] _ -> true
  [[F File _ _] | Rest] Names ->
    (if (element? File Names)
        (check-edits Rest Names)
        (error "unknown destination ~S in ~A" File F)))

(define check-names
  [] -> true
  [Name | Rest] ->
    (if (or (not (string? Name)) (element? Name Rest) (element? Name ["." ".." ""])
            (element? 0 (shen.str->bytes Name)) (element? ":" (explode Name)) (element? "/" (explode Name)) (element? (n->string 92) (explode Name)))
        (error "invalid or repeated name ~S" Name)
        (check-names Rest)))

\\ Public entry points consume source bytes, never paths. Each layer
\\ resolves once, against the files produced by the preceding layer.
(define parse
  Label Default Bytes ->
    (let Read (read-forms (lf Bytes))
      (instructions Label Default (hd Read) (hd (tl Read)))))

(define apply
  Source Patch ->
    (let Edits (parse "patch" "source" Patch)
         Checked (check-edits Edits ["source"])
      (if (empty? (additions Edits))
          (assemble (lf Source) Edits)
          (error "add-file requires a named layer"))))

(define layer-edits
  Features -> (mapcan (/. F (parse (hd F) [] (hd (tl F)))) Features))

(define apply-file
  Name Files [[_ Name [add-file Name] Body]] -> [Name Body]
  Name Files Edits ->
    (trap-error
      (let Entry (assoc Name Files)
        (if (empty? Entry)
            (error "add-file must be the only edit of a new file in its layer")
            [Name (assemble (hd (tl Entry)) Edits)]))
      (/. E (error "~A: ~A" Name (error-to-string E)))))

(define apply-edits
  Files Edits ->
    (let Names (append (map (fn hd) Files) (additions Edits))
         Unique (check-names Names)
         Checked (check-edits Edits Names)
      (map (/. Name (apply-file Name Files (for-file Name Edits))) Names)))

\\ Compare the input to a layer before any of its edits can hide a change.
\\ Report insertions only when their key collides or their anchor changes.
(define review-key
  Old New Key ->
    (let A (assoc Key Old)
         B (assoc Key New)
      (cases (= A B) []
             (empty? A) "added"
             (empty? B) "removed"
             (= (raw (hd (tl A))) (raw (hd (tl B)))) []
             true "changed")))

(define review-target
  Old New F File Op Key Role ->
    (let Change (review-key Old New Key)
      (if (empty? Change) [] [[F File Op Role Key Change]])))

(define review-edit
  Old New [F File [Op Key Anchor] _] ->
    (append (review-target Old New F File Op Key "target")
            (review-target Old New F File Op Anchor "anchor"))
  Old New [F File [Op Key] _] ->
    (review-target Old New F File Op Key
      (if (element? Op [override remove]) "hidden" "target")))

(define review-file
  _ _ [] -> []
  [Name A] [Name B] Edits ->
    (let Old (split-package A (read-forms A))
         New (split-package B (read-forms B))
      (mapcan (/. Edit (review-edit Old New Edit)) Edits))
    where (not (= A B))
  _ _ _ -> [])

(define review-edits
  Old New Edits ->
    (mapcan (/. File (let Name (hd File)
                       (review-file (assoc Name Old) File (for-file Name Edits))))
            New))

(define apply-layers
  Files [] -> Files
  Files [Features | Rest] ->
    (apply-layers (apply-edits Files (layer-edits Features)) Rest))

\\ Separate the final package delimiter before indentation. Preserve the
\\ upstream header, all inter-form comments and the contents of strings.
(define separate-close
  [[package | _]] Bytes ->
    (let End (drop-space (reverse Bytes))
      (if (= (hd End) 41)
          (reverse [41 10 10 | (tl End)])
          (error "expected final package delimiter")))
  _ Bytes -> Bytes)

(define drop-space
  [C | Cs] -> (drop-space Cs) where (element? C [9 10 32])
  Cs -> Cs)

(define raw
  Bytes -> (compile (/. X (shen.<s-exprs> X)) Bytes))

\\ Compare against the original only after all layers have resolved.
\\ Keep package scaffolding and the final source bytes of selected forms.
(define changed-part
  _ [Key Bytes] -> Bytes where (element? Key [prefix exports end])
  Original [Key Bytes] ->
    (let Old (assoc Key Original)
      (cases (empty? Old) Bytes
             (= Bytes (hd (tl Old))) []
             (= (raw Bytes) (raw (hd (tl Old)))) []
             true Bytes)))

(define only-changed
  Source Result ->
    (let Original (split-package Source (read-forms Source))
         Final (split-package Result (read-forms Result))
      (mapcan (/. Part (changed-part Original Part)) Final)))

(define generate
  File Bytes ->
    (let Forms (raw Bytes)
         Result (indent.reindent (separate-close Forms Bytes))
      (cases (not (= Result (indent.reindent Result))) (error "unstable indentation in ~A" File)
             (not (= Forms (raw Result))) (error "reindentation changed forms in ~A" File)
             true Result)))

)
