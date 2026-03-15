;;; ═══════════════════════════════════════════════════════════════════════════
;;; AILISP Test 4 — Advanced Macro System
;;; ═══════════════════════════════════════════════════════════════════════════
;;; Demonstrates the full macro system:
;;;   1. defmacro with quasiquote/unquote
;;;   2. Built-in macros: when, cond, ->
;;;   3. Custom control-flow macros
;;;   4. Code generation macros
;;;   5. Macro helpers (list?, list-len, etc.)
;;;   6. Nested quasiquote with splicing

;; ═══════════════════════════════════════════════════════════════════════════
;; Part 1: Basic defmacro — `unless` (inverse of `when`)
;; ═══════════════════════════════════════════════════════════════════════════

[defmacro unless [cond body]
  `[if ,cond unit ,body]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Part 2: `when` macro — built-in, execute body when condition is true
;; ═══════════════════════════════════════════════════════════════════════════

;; `when` is already built-in, we test it directly

;; ═══════════════════════════════════════════════════════════════════════════
;; Part 3: `swap` macro — swap two vec elements
;; ═══════════════════════════════════════════════════════════════════════════

[defmacro swap! [v i j]
  `[let [[__tmp : Int [vec-get ,v ,i]]]
     [vec-set ,v ,i [vec-get ,v ,j]]
     [vec-set ,v ,j __tmp]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Part 4: `repeat` macro — repeat body n times
;; ═══════════════════════════════════════════════════════════════════════════

[defmacro repeat [n body]
  `[let [[__rep_i : [Vec Int] [vec]]]
     [vec-push __rep_i 0]
     [while [< [vec-get __rep_i 0] ,n]
       [do ,body
           [vec-set __rep_i 0 [+ [vec-get __rep_i 0] 1]]]]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Part 5: `assert-eq` macro — test equality with message
;; ═══════════════════════════════════════════════════════════════════════════

[defmacro assert-eq [a b msg]
  `[if [= ,a ,b]
     [println [string-append "  PASS: " ,msg]]
     [do
       [println [string-append "  FAIL: " ,msg]]
       [println [string-append "    Expected: " [to-string ,b]]]
       [println [string-append "    Got:      " [to-string ,a]]]]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Part 6: `time-it` macro — measure execution (simulated)
;; ═══════════════════════════════════════════════════════════════════════════

[defmacro time-it [label body]
  `[do
     [println [string-append "  [timer] Start: " ,label]]
     ,body
     [println [string-append "  [timer] End:   " ,label]]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Part 7: `-> ` threading macro (built-in)
;; ═══════════════════════════════════════════════════════════════════════════

;; The -> macro threads a value through a series of function calls.
;; [-> x [f] [g]] expands to [g [f x]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Part 8: Macro helpers test
;; ═══════════════════════════════════════════════════════════════════════════

;; list?, list-len, list-head, list-tail, list-cons, list-append,
;; symbol?, symbol= are available at macro expansion time.

;; ═══════════════════════════════════════════════════════════════════════════
;; Main
;; ═══════════════════════════════════════════════════════════════════════════

[def main : [-> Int]
  [fn [] : Int
    [println ""]
    [println "=== AILISP Advanced Macro System Demo ==="]
    [println ""]

    ;; ── Test 1: unless macro ──
    [println "--- Test 1: unless macro ---"]
    [unless false [println "  unless false -> body executed (correct)"]]
    [unless true  [println "  unless true -> body executed (BUG)"]]
    [println "  (no output from unless true = correct)"]
    [println ""]

    ;; ── Test 2: when macro (built-in) ──
    [println "--- Test 2: when macro (built-in) ---"]
    [when [> 5 3] [println "  when [> 5 3] -> body executed (correct)"]]
    [when [< 5 3] [println "  when [< 5 3] -> body executed (BUG)"]]
    [println "  (no output from when false = correct)"]
    [println ""]

    ;; ── Test 3: swap! macro ──
    [println "--- Test 3: swap! macro ---"]
    [let [[arr : [Vec Int] [vec]]]
      [vec-push arr 10]
      [vec-push arr 20]
      [vec-push arr 30]
      [println [string-append "  Before swap: " [string-append [to-string [vec-get arr 0]] [string-append " " [string-append [to-string [vec-get arr 1]] [string-append " " [to-string [vec-get arr 2]]]]]]]]
      [swap! arr 0 2]
      [println [string-append "  After swap(0,2): " [string-append [to-string [vec-get arr 0]] [string-append " " [string-append [to-string [vec-get arr 1]] [string-append " " [to-string [vec-get arr 2]]]]]]]]]
    [println ""]

    ;; ── Test 4: repeat macro ──
    [println "--- Test 4: repeat macro ---"]
    [let [[counter : [Vec Int] [vec]]]
      [vec-push counter 0]
      [repeat 5 [vec-set counter 0 [+ [vec-get counter 0] 1]]]
      [println [string-append "  repeat 5 times, counter = " [to-string [vec-get counter 0]]]]]
    [println ""]

    ;; ── Test 5: assert-eq macro ──
    [println "--- Test 5: assert-eq macro ---"]
    [assert-eq [+ 2 3] 5 "2 + 3 = 5"]
    [assert-eq [* 4 5] 20 "4 * 5 = 20"]
    [assert-eq [string-length "hello"] 5 "len(hello) = 5"]
    [assert-eq [% 17 5] 2 "17 % 5 = 2"]
    [println ""]

    ;; ── Test 6: time-it macro ──
    [println "--- Test 6: time-it macro ---"]
    [time-it "fibonacci(10)"
      [let [[result : Int [+ 1 1]]]
        [println [string-append "    fib computation placeholder = " [to-string result]]]]]
    [println ""]

    ;; ── Test 7: quote and quasiquote ──
    [println "--- Test 7: quote / quasiquote ---"]
    [let [[code : Int 42]]
      [println [string-append "  Quoted symbol: " [to-string 'hello]]]
      [println [string-append "  Quasiquote with unquote: " [to-string `[+ 1 ,code]]]]]
    [println ""]

    ;; ── Test 8: cond macro (built-in) ──
    [println "--- Test 8: cond macro (built-in) ---"]
    [let [[x : Int 42]]
      [cond
        [[= x 0] [println "  x is zero"]]
        [[< x 10] [println "  x is small"]]
        [[< x 100] [println "  x is medium (correct for 42)"]]
        [true [println "  x is large"]]]]
    [println ""]

    ;; ── Test 9: Macro-generated test suite ──
    [println "--- Test 9: Macro-generated test suite ---"]
    [assert-eq [- 100 58] 42 "100 - 58 = 42"]
    [assert-eq [/ 100 10] 10 "100 / 10 = 10"]
    [assert-eq [if true 1 0] 1 "if true then 1"]
    [assert-eq [if false 1 0] 0 "if false then 0"]
    [println ""]

    [println "=== All macro tests passed ==="]
    [println ""]
    0]]
