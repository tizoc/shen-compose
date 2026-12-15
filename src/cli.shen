\\ Paths, project configuration and file I/O belong to the CLI.
(package compose.cli [shen compose.apply-edits compose.check-names compose.generate compose.layer-edits compose.lf compose.only-changed compose.raw compose.review-edits
                      *argv* source files layer features reindent only-changed]

(define usage
  -> (output "Usage: shen-compose [--config FILE] [--check | --list | --review-against DIR] [OPTIONS]
       shen-compose --source DIR --file NAME ... --layer DIR ... --output DIR

  --config FILE     Read project data (default compose.shen)
  --source DIR      Input directory
  --file NAME       Input filename (repeatable, bypasses project file)
  --layer DIR       Layer containing manifest.shen (repeat in application order)
  --output DIR      Existing output directory
  --only-changed    Emit new and modified forms in their final packages
  --reindent        Format .shen files after all layers
  --check           Verify generated files without writing
  --list            Show edits in layer order without writing
  --review-against DIR  Compare affected forms with an earlier input tree without writing
  --inventory INPUTS... -- OUTPUTS...   Check directory listings (last option)
  --help            Show this message
  --version         Print version
"))

(define read-bytes
  Path -> (compose.lf (read-file-as-bytelist Path)))

(define path
  Root Name -> (@s Root "/" Name))

(define options
  [] -> []
  ["--check" | More] -> [[mode "check"] | (options More)]
  ["--review-against" Dir | More] -> [[mode "review"] [previous Dir] | (options More)]
  ["--list" | More] -> [[mode "list"] | (options More)]
  ["--only-changed" | More] -> [[only-changed] | (options More)]
  ["--reindent" | More] -> [[reindent] | (options More)]
  ["--config" P | More] -> [[config P] | (options More)]
  ["--source" P | More] -> [[source P] | (options More)]
  ["--output" P | More] -> [[output P] | (options More)]
  ["--file" P | More] -> [[file P] | (options More)]
  ["--layer" P | More] -> [[layer P] | (options More)]
  ["--inventory" | More] -> [(inventory More [])]
  [Bad | _] -> (error "unknown option or missing value: ~A" Bad))

(define inventory
  ["--" | Outputs] Inputs -> [listing [(reverse Inputs) Outputs]]
  [X | More] Inputs -> (inventory More [X | Inputs])
  [] _ -> (error "expected -- between input and output filenames"))

(define collect
  _ [] -> []
  Key [[Key X] | Rest] -> [X | (collect Key Rest)]
  Key [_ | Rest] -> (collect Key Rest))

(define one
  _ [] Default -> Default
  _ [X] _ -> X
  Key _ _ -> (error "repeated option ~A" Key))

(define option
  Key Settings Default -> (one Key (collect Key Settings) Default))

(define validate
  [] -> true
  [[files X | More] | Rest] -> (validate Rest)
  [[only-changed] | Rest] -> (validate Rest)
  [[reindent] | Rest] -> (validate Rest)
  [[Key Dir] | Rest] -> (validate Rest) where (and (element? Key [source output layer])
                                                   (string? Dir) (not (= Dir "")))
  [Bad | _] -> (error "invalid project setting ~S" Bad))

(define project
  Args [] ->
    (let Path (option config Args "compose.shen")
         Bytes (read-file-as-bytelist Path)
         Settings (compose.raw (compose.lf Bytes))
         Valid (validate Settings)
      [Settings (element? 13 Bytes)])
  Args Names ->
    (if (empty? (assoc config Args))
        [[[files | Names]] false]
        (error "--file cannot be combined with --config")))

(define filenames
  [] -> (error "expected (files ...) or --file")
  [[files | Names] | Rest] -> (if (empty? (assoc files Rest)) Names (error "repeated files"))
  [_ | Rest] -> (filenames Rest))

(define root
  Key Args Settings ->
    (let Dir (option Key Args (option Key Settings ""))
      (if (= Dir "") (error "missing ~A directory" Key) Dir)))

(define feature
  Dir Name ->
    (let Path (path Dir (cn Name ".shen"))
      [Path (read-bytes Path)]))

(define layer-files
  Dir [[features | Names]] ->
    (do (compose.check-names Names)
        (map (/. Name (feature Dir Name)) Names))
  Dir _ -> (error "expected (features ...) in ~A/manifest.shen" Dir))

(define describe
  [F File Op _] -> (output "~A  ~A  ~S~%" F File Op))

(define report
  [F File Op Role Key Change] ->
    (output "~A  ~A  ~A  ~A ~S  ~A~%" File Change Role Op Key F))

(define layers
  _ Files _ [] -> Files
  Mode Files Old [Dir | More] ->
    (let Manifest (compose.raw (read-bytes (path Dir "manifest.shen")))
         Edits (compose.layer-edits (layer-files Dir Manifest))
         Review (if (= Mode "review")
                    (map (fn report) (compose.review-edits Old Files Edits)) [])
         Result (compose.apply-edits Files Edits)
         Shown (if (= Mode "list") (map (fn describe) Edits) [])
         Prior (if (and (= Mode "review") (cons? More))
                   (compose.apply-edits Old Edits) [])
      (layers Mode Result Prior More)))

(define check-inventory
  [] _ _ -> true
  [Inputs Outputs] Names Final ->
    (let Extra (difference Inputs Names)
         Absent (difference Names Inputs)
         Stale (difference Outputs Final)
      (if (and (empty? Extra) (empty? Absent) (empty? Stale))
          true
          (error "unlisted inputs ~S, missing inputs ~S, unexpected outputs ~S" Extra Absent Stale))))

(define fragments
  _ [] -> []
  Input [[Name Bytes] | Rest] ->
    (let Original (assoc Name Input)
         Tail (fragments Input Rest)
      (cases (empty? Original) [[Name Bytes] | Tail]
             (and (not (shen-file? (reverse (explode Name)))) (= Bytes (hd (tl Original)))) Tail
             true [[Name (compose.only-changed (hd (tl Original)) Bytes)] | Tail])))

(define format-file
  [Name Bytes] -> [Name (compose.generate Name Bytes)]
    where (shen-file? (reverse (explode Name)))
  Entry -> Entry)

(define shen-file?
  ["n" "e" "h" "s" "." | _] -> true
  _ -> false)

(define crlf
  [] -> []
  [10 | Cs] -> [13 10 | (crlf Cs)]
  [C | Cs] -> [C | (crlf Cs)])

(define write-bytes
  [] Stream -> (close Stream)
  [C | Cs] Stream -> (do (write-byte C Stream) (write-bytes Cs Stream)))

(define publish
  "check" Dir _ [Name Bytes] ->
    (let Path (path Dir Name)
      (if (= Bytes (read-bytes Path)) true (error "out of date: ~A" Path)))
  "write" Dir Windows [Name Bytes] ->
    (let Path (path Dir Name)
         Result (if Windows (crlf Bytes) Bytes)
      (if (trap-error (= Result (read-file-as-bytelist Path)) (/. E false))
          skip
          (write-bytes Result (open Path out)))))

(define read-input
  Dir Names -> (map (/. Name [Name (read-bytes (path Dir Name))]) Names))

(define run-project
  Args ->
    (let Mode (option mode Args "write")
         Project (project Args (collect file Args))
         Settings (hd Project)
         Names (filenames Settings)
         Unique (compose.check-names Names)
         Source (root source Args Settings)
         Out (if (= Mode "review") "" (root output Args Settings))
         Explicit (collect layer Args)
         Order (if (empty? Explicit) (collect layer Settings) Explicit)
         Check (if (empty? Order) (error "no layers specified") true)
         Input (read-input Source Names)
         Old (if (= Mode "review")
                 (read-input (root previous Args []) Names) [])
         Composed (layers Mode Input Old Order)
         Changed (if (element? [only-changed] (append Settings Args))
                     (fragments Input Composed)
                     Composed)
         Listed (check-inventory (option listing Args []) Names (map (fn hd) Changed))
         Final (if (element? [reindent] (append Settings Args)) (map (fn format-file) Changed) Changed)
      (if (element? Mode ["list" "review"])
          done
          (do (if (and (= Mode "write") (= Source Out)) (error "output must differ from source") true)
              (map (/. Entry (publish Mode Out (hd (tl Project)) Entry)) Final)
              (output "~A: ~A files~%" Mode (length Final))))))

(define command
  ["--version"] -> (output "shen-compose 0.4.0~%")
  ["--help"] -> (usage)
  Args -> (run-project (options Args)))

(define main
  -> (command (tl (value *argv*))))

)
