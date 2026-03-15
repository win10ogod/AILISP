;;; ═══════════════════════════════════════════════════════════════════════════
;;; AILISP Test 1 — Calculator with Shunting-Yard Algorithm
;;; ═══════════════════════════════════════════════════════════════════════════

[def is-op : [Str -> Bool]
  [fn [[s : Str]] : Bool
    [or [= s "+"] [or [= s "-"] [or [= s "*"] [or [= s "/"] [= s "%"]]]]]]]

[def prec : [Str -> Int]
  [fn [[op : Str]] : Int
    [if [or [= op "+"] [= op "-"]] 1
      [if [or [= op "*"] [or [= op "/"] [= op "%"]]] 2
        0]]]]

;; Tokenize: "3 + 4 * 2" -> vec of strings
[def tokenize : [Str -> [Vec Str]]
  [fn [[input : Str]] : [Vec Str]
    [let [[tokens : [Vec Str] [vec]]
          [buf : [Vec Str] [vec]]
          [i : [Vec Int] [vec]]
          [len : Int [string-length input]]]
      [vec-push i 0]
      [while [< [vec-get i 0] len]
        [do
          [let [[ch : Str [char-at input [vec-get i 0]]]]
            [if [or [is-op ch] [or [= ch "("] [= ch ")"]]]
              [do
                [if [> [vec-len buf] 0]
                  [do
                    [vec-push tokens [string-join buf ""]]
                    [while [> [vec-len buf] 0] [vec-pop buf]]]
                  unit]
                [vec-push tokens ch]]
              [if [= ch " "]
                [do
                  [if [> [vec-len buf] 0]
                    [do
                      [vec-push tokens [string-join buf ""]]
                      [while [> [vec-len buf] 0] [vec-pop buf]]]
                    unit]]
                [vec-push buf ch]]]]
          [vec-set i 0 [+ [vec-get i 0] 1]]]]
      [if [> [vec-len buf] 0]
        [do [vec-push tokens [string-join buf ""]]]
        unit]
      tokens]]]

;; Shunting-Yard: infix -> RPN
[def to-rpn : [[Vec Str] -> [Vec Str]]
  [fn [[tokens : [Vec Str]]] : [Vec Str]
    [let [[out : [Vec Str] [vec]]
          [ops : [Vec Str] [vec]]
          [i : [Vec Int] [vec]]
          [len : Int [vec-len tokens]]]
      [vec-push i 0]
      [while [< [vec-get i 0] len]
        [do
          [let [[tok : Str [vec-get tokens [vec-get i 0]]]]
            [if [= tok "("]
              [vec-push ops tok]
              [if [= tok ")"]
                [do
                  [while [and [> [vec-len ops] 0]
                              [not [= [vec-get ops [- [vec-len ops] 1]] "("]]]
                    [vec-push out [vec-pop ops]]]
                  [if [> [vec-len ops] 0]
                    [do [vec-pop ops]]
                    unit]]
                [if [is-op tok]
                  [do
                    [while [and [> [vec-len ops] 0]
                                [and [not [= [vec-get ops [- [vec-len ops] 1]] "("]]
                                     [>= [prec [vec-get ops [- [vec-len ops] 1]]]
                                         [prec tok]]]]
                      [vec-push out [vec-pop ops]]]
                    [vec-push ops tok]]
                  [vec-push out tok]]]]]
          [vec-set i 0 [+ [vec-get i 0] 1]]]]
      [while [> [vec-len ops] 0]
        [vec-push out [vec-pop ops]]]
      out]]]

;; Evaluate RPN token list
[def eval-rpn : [[Vec Str] -> Int]
  [fn [[rpn : [Vec Str]]] : Int
    [let [[stk : [Vec Int] [vec]]
          [i : [Vec Int] [vec]]
          [len : Int [vec-len rpn]]]
      [vec-push i 0]
      [while [< [vec-get i 0] len]
        [do
          [let [[tok : Str [vec-get rpn [vec-get i 0]]]]
            [if [is-op tok]
              [do
                [let [[b : Int [vec-pop stk]]
                      [a : Int [vec-pop stk]]]
                  [if [= tok "+"] [vec-push stk [+ a b]]
                    [if [= tok "-"] [vec-push stk [- a b]]
                      [if [= tok "*"] [vec-push stk [* a b]]
                        [if [or [= tok "/"] [= tok "%"]]
                          [if [= b 0]
                            [do
                              [println "  Error: division by zero"]
                              [vec-push stk 0]]
                            [if [= tok "/"]
                              [vec-push stk [/ a b]]
                              [vec-push stk [% a b]]]]
                          unit]]]]]]
              [vec-push stk [string->int tok]]]]
          [vec-set i 0 [+ [vec-get i 0] 1]]]]
      [if [> [vec-len stk] 0]
        [vec-get stk 0]
        0]]]]

;; High-level eval
[def calc : [Str -> Int]
  [fn [[expr : Str]] : Int
    [eval-rpn [to-rpn [tokenize expr]]]]]

;; ── Main ───────────────────────────────────────────────────────────────────

[def main : [-> Int]
  [fn [] : Int
    [let [[history : [Vec Str] [vec]]
          [mem : [Vec Int] [vec]]]
      [vec-push mem 0]
      [println "+======================================+"]
      [println "|   AILISP Calculator v2.0             |"]
      [println "|   Shunting-Yard + RPN evaluation     |"]
      [println "+======================================+"]
      [println ""]

      ;; Test expressions
      [let [[exprs : [Vec Str] [vec]]]
        [vec-push exprs "3 + 4 * 2"]
        [vec-push exprs "( 3 + 4 ) * 2"]
        [vec-push exprs "100 / 5 - 10"]
        [vec-push exprs "7 % 3 + 10"]
        [vec-push exprs "( 1 + 2 ) * ( 3 + 4 )"]
        [vec-push exprs "10 / 0"]
        [vec-push exprs "2 * 3 + 4 * 5"]
        [vec-push exprs "( ( 2 + 3 ) * ( 4 + 5 ) )"]

        [let [[j : [Vec Int] [vec]]]
          [vec-push j 0]
          [while [< [vec-get j 0] [vec-len exprs]]
            [do
              [let [[e : Str [vec-get exprs [vec-get j 0]]]
                    [r : Int [calc [vec-get exprs [vec-get j 0]]]]]
                [let [[line : Str [string-append "> " [string-append e [string-append " = " [to-string r]]]]]]
                  [println line]
                  [vec-push history line]
                  [vec-set mem 0 r]]]
              [vec-set j 0 [+ [vec-get j 0] 1]]]]]]

      [println ""]
      [println "-- History --"]
      [let [[k : [Vec Int] [vec]]]
        [vec-push k 0]
        [while [< [vec-get k 0] [vec-len history]]
          [do
            [println [string-append "  " [vec-get history [vec-get k 0]]]]
            [vec-set k 0 [+ [vec-get k 0] 1]]]]]

      [println ""]
      [println [string-append "Memory: " [to-string [vec-get mem 0]]]]
      [println "Calculator demo complete."]
      0]]]
