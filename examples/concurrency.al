;;; ═══════════════════════════════════════════════════════════════════════════
;;; AILISP Test 5 — Concurrency System
;;; ═══════════════════════════════════════════════════════════════════════════
;;; Demonstrates the full concurrency model:
;;;   1. Basic spawn and channel communication
;;;   2. Fan-out / fan-in pattern (multiple workers)
;;;   3. Pipeline pattern (chained stages)
;;;   4. Parallel map-reduce
;;;   5. Producer-consumer with bounded work

;; ═══════════════════════════════════════════════════════════════════════════
;; Part 1: Basic spawn + channel
;; ═══════════════════════════════════════════════════════════════════════════

[def test-basic-channel : [-> Str]
  [fn [] : Str
    [let [[ch : [Chan Int] [chan]]]
      [spawn [fn [] : Unit
        [send ch 42]]]
      [let [[result : Int [recv ch]]]
        [if [= result 42] "PASS" "FAIL"]]]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Part 2: Fan-out / Fan-in — multiple workers compute squares
;; ═══════════════════════════════════════════════════════════════════════════

[def square-worker : [Int [Chan Int] -> Unit]
  [fn [[n : Int] [out : [Chan Int]]] : Unit
    [send out [* n n]]]]

[def test-fan-out : [-> Str]
  [fn [] : Str
    [let [[ch : [Chan Int] [chan]]
          [sum : [Vec Int] [vec]]
          [i : [Vec Int] [vec]]]
      ;; Spawn 5 workers computing squares of 1..5
      [spawn [fn [] : Unit [square-worker 1 ch]]]
      [spawn [fn [] : Unit [square-worker 2 ch]]]
      [spawn [fn [] : Unit [square-worker 3 ch]]]
      [spawn [fn [] : Unit [square-worker 4 ch]]]
      [spawn [fn [] : Unit [square-worker 5 ch]]]
      ;; Collect 5 results
      [vec-push sum 0]
      [vec-push i 0]
      [while [< [vec-get i 0] 5]
        [do
          [vec-set sum 0 [+ [vec-get sum 0] [recv ch]]]
          [vec-set i 0 [+ [vec-get i 0] 1]]]]
      ;; 1+4+9+16+25 = 55
      [if [= [vec-get sum 0] 55] "PASS" "FAIL"]]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Part 3: Pipeline — stage1 doubles, stage2 adds 10
;; ═══════════════════════════════════════════════════════════════════════════

[def test-pipeline : [-> Str]
  [fn [] : Str
    [let [[ch1 : [Chan Int] [chan]]
          [ch2 : [Chan Int] [chan]]
          [ch3 : [Chan Int] [chan]]]
      ;; Stage 1: double the input
      [spawn [fn [] : Unit
        [let [[v : Int [recv ch1]]]
          [send ch2 [* v 2]]]]]
      ;; Stage 2: add 10
      [spawn [fn [] : Unit
        [let [[v : Int [recv ch2]]]
          [send ch3 [+ v 10]]]]]
      ;; Send input
      [send ch1 7]
      ;; Receive final result: (7 * 2) + 10 = 24
      [let [[result : Int [recv ch3]]]
        [if [= result 24] "PASS" "FAIL"]]]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Part 4: Parallel sum — split work across workers
;; ═══════════════════════════════════════════════════════════════════════════

[def sum-range : [Int Int [Chan Int] -> Unit]
  [fn [[start : Int] [end : Int] [out : [Chan Int]]] : Unit
    [let [[acc : [Vec Int] [vec]]
          [i : [Vec Int] [vec]]]
      [vec-push acc 0]
      [vec-push i start]
      [while [<= [vec-get i 0] end]
        [do
          [vec-set acc 0 [+ [vec-get acc 0] [vec-get i 0]]]
          [vec-set i 0 [+ [vec-get i 0] 1]]]]
      [send out [vec-get acc 0]]]]]

[def test-parallel-sum : [-> Str]
  [fn [] : Str
    [let [[ch : [Chan Int] [chan]]]
      ;; Sum 1..100 split into 4 ranges
      [spawn [fn [] : Unit [sum-range 1 25 ch]]]
      [spawn [fn [] : Unit [sum-range 26 50 ch]]]
      [spawn [fn [] : Unit [sum-range 51 75 ch]]]
      [spawn [fn [] : Unit [sum-range 76 100 ch]]]
      ;; Collect
      [let [[total : [Vec Int] [vec]]
            [i : [Vec Int] [vec]]]
        [vec-push total 0]
        [vec-push i 0]
        [while [< [vec-get i 0] 4]
          [do
            [vec-set total 0 [+ [vec-get total 0] [recv ch]]]
            [vec-set i 0 [+ [vec-get i 0] 1]]]]
        ;; 1+2+...+100 = 5050
        [if [= [vec-get total 0] 5050] "PASS" "FAIL"]]]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Part 5: Producer-Consumer with multiple items
;; ═══════════════════════════════════════════════════════════════════════════

[def test-producer-consumer : [-> Str]
  [fn [] : Str
    [let [[ch : [Chan Int] [chan]]
          [done : [Chan Int] [chan]]]
      ;; Producer: send 10 items
      [spawn [fn [] : Unit
        [let [[i : [Vec Int] [vec]]]
          [vec-push i 0]
          [while [< [vec-get i 0] 10]
            [do
              [send ch [* [vec-get i 0] [vec-get i 0]]]
              [vec-set i 0 [+ [vec-get i 0] 1]]]]
          ;; Send sentinel
          [send ch -1]]]]
      ;; Consumer: sum all items until sentinel
      [spawn [fn [] : Unit
        [let [[sum : [Vec Int] [vec]]
              [running : [Vec Int] [vec]]]
          [vec-push sum 0]
          [vec-push running 1]
          [while [= [vec-get running 0] 1]
            [let [[v : Int [recv ch]]]
              [if [= v -1]
                [vec-set running 0 0]
                [vec-set sum 0 [+ [vec-get sum 0] v]]]]]
          ;; 0+1+4+9+16+25+36+49+64+81 = 285
          [send done [vec-get sum 0]]]]]
      [let [[result : Int [recv done]]]
        [if [= result 285] "PASS" "FAIL"]]]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Main
;; ═══════════════════════════════════════════════════════════════════════════

[def main : [-> Int]
  [fn [] : Int
    [println ""]
    [println "=== AILISP Concurrency System Demo ==="]
    [println ""]

    [println [string-append "  Test 1 — Basic channel:        " [test-basic-channel]]]
    [println [string-append "  Test 2 — Fan-out/fan-in:       " [test-fan-out]]]
    [println [string-append "  Test 3 — Pipeline:             " [test-pipeline]]]
    [println [string-append "  Test 4 — Parallel sum (1..100): " [test-parallel-sum]]]
    [println [string-append "  Test 5 — Producer-consumer:    " [test-producer-consumer]]]

    [println ""]
    [println "=== All concurrency tests completed ==="]
    [println ""]
    0]]
