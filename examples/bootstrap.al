;;; ═══════════════════════════════════════════════════════════════════════════
;;; AILISP Test 6 — Self-Bootstrapping: A Mini-Lisp Interpreter in AILISP
;;; ═══════════════════════════════════════════════════════════════════════════
;;; Implements a complete mini-Lisp interpreter with:
;;;   - Tokenizer (lexer)
;;;   - Recursive descent parser producing serialized AST strings
;;;   - Tree-walking evaluator
;;;   - Environment with lexical scoping
;;;   - Lambda, define, if, arithmetic, comparisons
;;;
;;; AST is represented as serialized strings with parenthesized format:
;;;   Number:  "N<digits>"           e.g. "N42", "N-3"
;;;   Symbol:  "S<name>"             e.g. "S+", "Sx"
;;;   List:    "(E1 E2 E3)"          e.g. "(S+ N3 N4)"
;;;   Lambda:  "L<params>|<body>"    e.g. "L(Sn)|S*|Sn|N2"

;; ═══════════════════════════════════════════════════════════════════════════
;; Tokenizer
;; ═══════════════════════════════════════════════════════════════════════════

[def is-ws : [Str -> Bool]
  [fn [[c : Str]] : Bool
    [or [= c " "] [or [= c "\n"] [= c "\t"]]]]]

[def is-digit : [Str -> Bool]
  [fn [[c : Str]] : Bool
    [or [= c "0"] [or [= c "1"] [or [= c "2"] [or [= c "3"] [or [= c "4"]
      [or [= c "5"] [or [= c "6"] [or [= c "7"] [or [= c "8"] [= c "9"]]]]]]]]]]]]

[def is-sym-char : [Str -> Bool]
  [fn [[c : Str]] : Bool
    [and [not [= c "("]]
      [and [not [= c ")"]]
        [and [not [= c " "]]
          [and [not [= c "\n"]]
            [and [not [= c "\t"]]
              [not [= c ""]]]]]]]]]

[def tokenize : [Str -> [Vec Str]]
  [fn [[src : Str]] : [Vec Str]
    [let [[tokens : [Vec Str] [vec]]
          [pos : [Vec Int] [vec]]
          [len : Int [string-length src]]]
      [vec-push pos 0]
      [while [< [vec-get pos 0] len]
        [let [[c : Str [char-at src [vec-get pos 0]]]]
          [if [is-ws c]
            [vec-set pos 0 [+ [vec-get pos 0] 1]]
            [if [= c "("]
              [do [vec-push tokens "("]
                  [vec-set pos 0 [+ [vec-get pos 0] 1]]]
              [if [= c ")"]
                [do [vec-push tokens ")"]
                    [vec-set pos 0 [+ [vec-get pos 0] 1]]]
                [let [[start : Int [vec-get pos 0]]]
                  [while [and [< [vec-get pos 0] len]
                              [is-sym-char [char-at src [vec-get pos 0]]]]
                    [vec-set pos 0 [+ [vec-get pos 0] 1]]]
                  [vec-push tokens [substring src start [vec-get pos 0]]]]]]]]]
      tokens]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Parser — produces serialized AST strings
;; ═══════════════════════════════════════════════════════════════════════════
;; Format:
;;   Number: "N<value>"
;;   Symbol: "S<name>"
;;   List:   "(E1 E2 ...)"  where E1,E2 are serialized nodes

[def parse : [[Vec Str] [Vec Int] -> Str]
  [fn [[tokens : [Vec Str]] [pos : [Vec Int]]] : Str
    [let [[tok : Str [vec-get tokens [vec-get pos 0]]]]
      [if [= tok "("]
        [do
          [vec-set pos 0 [+ [vec-get pos 0] 1]]
          [let [[parts : [Vec Str] [vec]]]
            [while [not [= [vec-get tokens [vec-get pos 0]] ")"]]
              [vec-push parts [parse tokens pos]]]
            [vec-set pos 0 [+ [vec-get pos 0] 1]]
            [string-append "(" [string-append [string-join parts " "] ")"]]]]
        ;; Atom
        [do
          [vec-set pos 0 [+ [vec-get pos 0] 1]]
          [if [is-digit [char-at tok 0]]
            [string-append "N" tok]
            [if [and [> [string-length tok] 1] [= [char-at tok 0] "-"]]
              [if [is-digit [char-at tok 1]]
                [string-append "N" tok]
                [string-append "S" tok]]
              [string-append "S" tok]]]]]]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; AST node accessors
;; ═══════════════════════════════════════════════════════════════════════════

;; Get the tag: "N", "S", or "("
[def node-tag : [Str -> Str]
  [fn [[s : Str]] : Str
    [char-at s 0]]]

;; Get number value
[def node-num : [Str -> Int]
  [fn [[s : Str]] : Int
    [string->int [substring s 1 [string-length s]]]]]

;; Get symbol name
[def node-sym : [Str -> Str]
  [fn [[s : Str]] : Str
    [substring s 1 [string-length s]]]]

;; Skip one element in content string
[def skip-element : [Str [Vec Int] -> Unit]
  [fn [[content : Str] [pos : [Vec Int]]] : Unit
    [if [= [char-at content [vec-get pos 0]] "("]
      ;; Skip balanced parens
      [let [[depth : [Vec Int] [vec]]]
        [vec-push depth 1]
        [vec-set pos 0 [+ [vec-get pos 0] 1]]
        [while [> [vec-get depth 0] 0]
          [let [[c : Str [char-at content [vec-get pos 0]]]]
            [if [= c "("]
              [vec-set depth 0 [+ [vec-get depth 0] 1]]
              [if [= c ")"]
                [vec-set depth 0 [- [vec-get depth 0] 1]]
                unit]]
            [vec-set pos 0 [+ [vec-get pos 0] 1]]]]]
      ;; Skip atom (until space or end)
      [let [[len : Int [string-length content]]]
        [while [and [< [vec-get pos 0] len]
                    [and [not [= [char-at content [vec-get pos 0]] " "]]
                         [not [= [char-at content [vec-get pos 0]] ")"]]]] 
          [vec-set pos 0 [+ [vec-get pos 0] 1]]]]]]]

;; Read one element from content string
[def read-element : [Str [Vec Int] -> Str]
  [fn [[content : Str] [pos : [Vec Int]]] : Str
    [let [[start : Int [vec-get pos 0]]]
      [skip-element content pos]
      [substring content start [vec-get pos 0]]]]]

;; Get the i-th child of a list node (0-indexed)
;; List format: "(child0 child1 child2)"
;; We need to parse respecting nested parens
[def list-child : [Str Int -> Str]
  [fn [[s : Str] [idx : Int]] : Str
    ;; s starts with "(" and ends with ")"
    ;; content is between index 1 and len-1
    [let [[content : Str [substring s 1 [- [string-length s] 1]]]
          [pos : [Vec Int] [vec]]
          [cur : [Vec Int] [vec]]
          [len : Int [string-length content]]]
      [vec-push pos 0]
      [vec-push cur 0]
      ;; Skip to the idx-th element
      [while [< [vec-get cur 0] idx]
        [do
          ;; Skip one element
          [skip-element content pos]
          ;; Skip space
          [while [and [< [vec-get pos 0] len] [= [char-at content [vec-get pos 0]] " "]]
            [vec-set pos 0 [+ [vec-get pos 0] 1]]]
          [vec-set cur 0 [+ [vec-get cur 0] 1]]]]
      ;; Read the element at current position
      [read-element content pos]]]]

;; Count children of a list node
[def list-len : [Str -> Int]
  [fn [[s : Str]] : Int
    [let [[content : Str [substring s 1 [- [string-length s] 1]]]
          [pos : [Vec Int] [vec]]
          [count : [Vec Int] [vec]]
          [len : Int [string-length content]]]
      [vec-push pos 0]
      [vec-push count 0]
      [while [< [vec-get pos 0] len]
        [do
          [skip-element content pos]
          [vec-set count 0 [+ [vec-get count 0] 1]]
          [while [and [< [vec-get pos 0] len] [= [char-at content [vec-get pos 0]] " "]]
            [vec-set pos 0 [+ [vec-get pos 0] 1]]]]]
      [vec-get count 0]]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Environment (key=value pairs in a vector)
;; ═══════════════════════════════════════════════════════════════════════════

[def env-new : [-> [Vec Str]]
  [fn [] : [Vec Str]
    [vec]]]

[def env-get : [[Vec Str] Str -> Str]
  [fn [[env : [Vec Str]] [name : Str]] : Str
    [let [[i : [Vec Int] [vec]]
          [found : [Vec Str] [vec]]
          [sep : Str "\x01"]]
      [vec-push i [- [vec-len env] 1]]
      [vec-push found ""]
      [while [and [>= [vec-get i 0] 0] [= [vec-get found 0] ""]]
        [let [[entry : Str [vec-get env [vec-get i 0]]]
              [eqpos : Int [string-index-of entry sep]]]
          [if [>= eqpos 0]
            [let [[key : Str [substring entry 0 eqpos]]]
              [if [= key name]
                [vec-set found 0 [substring entry [+ eqpos 1] [string-length entry]]]
                unit]]
            unit]
          [vec-set i 0 [- [vec-get i 0] 1]]]]
      [vec-get found 0]]]]

[def env-set : [[Vec Str] Str Str -> Unit]
  [fn [[env : [Vec Str]] [name : Str] [val : Str]] : Unit
    [vec-push env [string-append name [string-append "\x01" val]]]]]

[def env-copy : [[Vec Str] -> [Vec Str]]
  [fn [[env : [Vec Str]]] : [Vec Str]
    [let [[new-env : [Vec Str] [vec]]
          [i : [Vec Int] [vec]]]
      [vec-push i 0]
      [while [< [vec-get i 0] [vec-len env]]
        [do
          [vec-push new-env [vec-get env [vec-get i 0]]]
          [vec-set i 0 [+ [vec-get i 0] 1]]]]
      new-env]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Built-in Operations
;; ═══════════════════════════════════════════════════════════════════════════

[def eval-builtin : [Str [Vec Str] -> Str]
  [fn [[op : Str] [args : [Vec Str]]] : Str
    [let [[a : Int [node-num [vec-get args 0]]]
          [b : Int [node-num [vec-get args 1]]]]
      [if [= op "+"] [string-append "N" [to-string [+ a b]]]
        [if [= op "-"] [string-append "N" [to-string [- a b]]]
          [if [= op "*"] [string-append "N" [to-string [* a b]]]
            [if [= op "/"] [string-append "N" [to-string [/ a b]]]
              [if [= op "%"] [string-append "N" [to-string [% a b]]]
                [if [= op "="] [if [= a b] "N1" "N0"]
                  [if [= op "<"] [if [< a b] "N1" "N0"]
                    [if [= op ">"] [if [> a b] "N1" "N0"]
                      [string-append "ERROR:unknown-op:" op]]]]]]]]]]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Evaluator
;; ═══════════════════════════════════════════════════════════════════════════

[def mini-eval : [Str [Vec Str] -> Str]
  [fn [[node : Str] [env : [Vec Str]]] : Str
    [let [[tag : Str [node-tag node]]]
      [if [= tag "N"]
        ;; Number literal
        node
        [if [= tag "S"]
          ;; Symbol lookup
          [let [[name : Str [node-sym node]]
                [val : Str [env-get env name]]]
            [if [= val ""]
              [string-append "ERROR:undefined:" name]
              val]]
          ;; List (starts with "(")
          [let [[head : Str [list-child node 0]]]
            [if [and [= [node-tag head] "S"] [= [node-sym head] "define"]]
              ;; (define name value)
              [let [[name-str : Str [node-sym [list-child node 1]]]
                    [val : Str [mini-eval [list-child node 2] env]]]
                [env-set env name-str val]
                "N0"]
              [if [and [= [node-tag head] "S"] [= [node-sym head] "if"]]
                ;; (if cond then else)
                [let [[cond-val : Str [mini-eval [list-child node 1] env]]]
                  [if [and [= [node-tag cond-val] "N"] [not [= [node-num cond-val] 0]]]
                    [mini-eval [list-child node 2] env]
                    [mini-eval [list-child node 3] env]]]
                [if [and [= [node-tag head] "S"] [= [node-sym head] "lambda"]]
                  ;; Closure: "L<params>\x02<body>\x03<env-count>\x03<env-entries...>"
                  ;; Capture current environment
                  [let [[lam-str : [Vec Str] [vec]]]
                    [vec-push lam-str "L"]
                    [vec-push lam-str [list-child node 1]]
                    [vec-push lam-str "\x02"]
                    [vec-push lam-str [list-child node 2]]
                    [vec-push lam-str "\x03"]
                    [vec-push lam-str [to-string [vec-len env]]]
                    ;; Append all env entries
                    [let [[ei : [Vec Int] [vec]]]
                      [vec-push ei 0]
                      [while [< [vec-get ei 0] [vec-len env]]
                        [do
                          [vec-push lam-str "\x03"]
                          [vec-push lam-str [vec-get env [vec-get ei 0]]]
                          [vec-set ei 0 [+ [vec-get ei 0] 1]]]]]
                    [string-join lam-str ""]]
                  ;; Function call
                  [let [[func-val : Str [mini-eval head env]]
                        [nargs : Int [- [list-len node] 1]]
                        [args : [Vec Str] [vec]]
                        [ai : [Vec Int] [vec]]]
                    [vec-push ai 1]
                    [while [<= [vec-get ai 0] nargs]
                      [do
                        [vec-push args [mini-eval [list-child node [vec-get ai 0]] env]]
                        [vec-set ai 0 [+ [vec-get ai 0] 1]]]]
                    ;; Dispatch
                    [if [string-starts-with func-val "B"]
                      ;; Builtin: "B<op>"
                      [eval-builtin [substring func-val 1 [string-length func-val]] args]
                      [if [string-starts-with func-val "L"]
                        ;; Closure: "L<params>\x02<body>\x03<count>\x03<entries...>"
                        [let [[rest : Str [substring func-val 1 [string-length func-val]]]
                              [sep1 : Int [string-index-of rest "\x02"]]]
                          [let [[params-node : Str [substring rest 0 sep1]]
                                [after-params : Str [substring rest [+ sep1 1] [string-length rest]]]
                                [sep2 : Int [string-index-of [substring rest [+ sep1 1] [string-length rest]] "\x03"]]]
                            [let [[body-node : Str [substring after-params 0 sep2]]
                                  [env-data : Str [substring after-params [+ sep2 1] [string-length after-params]]]]
                              ;; Restore captured environment
                              [let [[env-parts : [Vec Str] [string-split env-data "\x03"]]
                                    [new-env : [Vec Str] [vec]]
                                    [nparams : Int [list-len params-node]]
                                    [pi : [Vec Int] [vec]]]
                                ;; First element is count, rest are entries
                                [let [[ei : [Vec Int] [vec]]]
                                  [vec-push ei 1]
                                  [while [< [vec-get ei 0] [vec-len env-parts]]
                                    [do
                                      [vec-push new-env [vec-get env-parts [vec-get ei 0]]]
                                      [vec-set ei 0 [+ [vec-get ei 0] 1]]]]]
                                ;; Bind parameters
                                [vec-push pi 0]
                                [while [< [vec-get pi 0] nparams]
                                  [do
                                    [let [[pname : Str [node-sym [list-child params-node [vec-get pi 0]]]]]
                                      [env-set new-env pname [vec-get args [vec-get pi 0]]]]
                                    [vec-set pi 0 [+ [vec-get pi 0] 1]]]]
                                [mini-eval body-node new-env]]]]]
                        [string-append "ERROR:not-callable:" func-val]]]]]]]]]]]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Run: tokenize -> parse -> eval
;; ═══════════════════════════════════════════════════════════════════════════

[def mini-run : [Str [Vec Str] -> Str]
  [fn [[src : Str] [env : [Vec Str]]] : Str
    [let [[tokens : [Vec Str] [tokenize src]]
          [pos : [Vec Int] [vec]]]
      [vec-push pos 0]
      [let [[ast : Str [parse tokens pos]]]
        [mini-eval ast env]]]]]

[def show : [Str -> Str]
  [fn [[result : Str]] : Str
    [if [= [node-tag result] "N"]
      [to-string [node-num result]]
      [if [= [node-tag result] "S"]
        [node-sym result]
        result]]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Test helper
;; ═══════════════════════════════════════════════════════════════════════════

[def test : [Str Str [Vec Str] Str -> Unit]
  [fn [[label : Str] [code : Str] [env : [Vec Str]] [expected : Str]] : Unit
    [let [[result : Str [show [mini-run code env]]]]
      [if [= result expected]
        [println [string-append "  PASS: " [string-append label [string-append " = " result]]]]
        [println [string-append "  FAIL: " [string-append label [string-append " expected " [string-append expected [string-append " got " result]]]]]]]]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Main
;; ═══════════════════════════════════════════════════════════════════════════

[def main : [-> Int]
  [fn [] : Int
    [println ""]
    [println "=== AILISP Self-Bootstrap: Mini-Lisp Interpreter ==="]
    [println "  A complete Lisp interpreter written in AILISP itself."]
    [println ""]

    [let [[env : [Vec Str] [env-new]]]
      ;; Register builtins as "B<op>"
      [env-set env "+" "B+"]
      [env-set env "-" "B-"]
      [env-set env "*" "B*"]
      [env-set env "/" "B/"]
      [env-set env "%" "B%"]
      [env-set env "=" "B="]
      [env-set env "<" "B<"]
      [env-set env ">" "B>"]

      ;; ── Test 1: Arithmetic ──
      [println "--- Test 1: Arithmetic ---"]
      [test "(+ 3 4)" "(+ 3 4)" env "7"]
      [test "(* 6 7)" "(* 6 7)" env "42"]
      [test "(- 100 58)" "(- 100 58)" env "42"]
      [test "(/ 144 12)" "(/ 144 12)" env "12"]
      [test "(% 17 5)" "(% 17 5)" env "2"]
      [println ""]

      ;; ── Test 2: Nested arithmetic ──
      [println "--- Test 2: Nested Arithmetic ---"]
      [test "(+ (* 3 4) (* 5 6))" "(+ (* 3 4) (* 5 6))" env "42"]
      [test "(- (* 10 10) (+ 25 25))" "(- (* 10 10) (+ 25 25))" env "50"]
      [test "(* (+ 2 3) (- 10 4))" "(* (+ 2 3) (- 10 4))" env "30"]
      [println ""]

      ;; ── Test 3: Variables ──
      [println "--- Test 3: Variables ---"]
      [mini-run "(define x 42)" env]
      [test "x" "x" env "42"]
      [mini-run "(define y 8)" env]
      [test "(+ x y)" "(+ x y)" env "50"]
      [mini-run "(define z (+ x y))" env]
      [test "z" "z" env "50"]
      [println ""]

      ;; ── Test 4: Conditionals ──
      [println "--- Test 4: Conditionals ---"]
      [test "(if (> 5 3) 1 0)" "(if (> 5 3) 1 0)" env "1"]
      [test "(if (< 5 3) 1 0)" "(if (< 5 3) 1 0)" env "0"]
      [test "(if (= 42 42) 100 200)" "(if (= 42 42) 100 200)" env "100"]
      [println ""]

      ;; ── Test 5: Lambda ──
      [println "--- Test 5: Lambda ---"]
      [mini-run "(define double (lambda (n) (* n 2)))" env]
      [test "(double 21)" "(double 21)" env "42"]
      [mini-run "(define add (lambda (a b) (+ a b)))" env]
      [test "(add 17 25)" "(add 17 25)" env "42"]
      [mini-run "(define square (lambda (x) (* x x)))" env]
      [test "(square 7)" "(square 7)" env "49"]
      [println ""]

      ;; ── Test 6: Nested function calls ──
      [println "--- Test 6: Nested Function Calls ---"]
      [test "(+ (double 10) (add 3 4))" "(+ (double 10) (add 3 4))" env "27"]
      [test "(+ (square 5) (square 3))" "(+ (square 5) (square 3))" env "34"]
      [test "(double (square 5))" "(double (square 5))" env "50"]
      [println ""]

      ;; ── Test 7: Higher-order functions ──
      [println "--- Test 7: Higher-order Functions ---"]
      [mini-run "(define make-adder (lambda (k) (lambda (x) (+ x k))))" env]
      [mini-run "(define add5 (make-adder 5))" env]
      [test "(add5 37)" "(add5 37)" env "42"]
      [mini-run "(define add10 (make-adder 10))" env]
      [test "(add10 32)" "(add10 32)" env "42"]
      [println ""]

      ;; ── Test 8: Recursive-style via nested if ──
      [println "--- Test 8: Complex Expressions ---"]
      [test "(if (> (* 6 7) 40) (+ 1 1) (- 1 1))" "(if (> (* 6 7) 40) (+ 1 1) (- 1 1))" env "2"]
      [mini-run "(define abs (lambda (n) (if (< n 0) (* n -1) n)))" env]
      [test "(abs -42)" "(abs -42)" env "42"]
      [test "(abs 42)" "(abs 42)" env "42"]
      [println ""]]

    [println "=== Self-bootstrap test complete ==="]
    [println "  The mini-Lisp interpreter (tokenizer + parser + evaluator)"]
    [println "  was written entirely in AILISP, demonstrating self-hosting"]
    [println "  capability and Turing completeness."]
    [println ""]
    0]]
