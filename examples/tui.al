;;; ═══════════════════════════════════════════════════════════════════════════
;;; AILISP Test 2 — Text-based UI Framework
;;; ═══════════════════════════════════════════════════════════════════════════
;;; Demonstrates a complete text-mode UI system with:
;;;   - Box drawing with Unicode borders
;;;   - Layout engine (horizontal/vertical stacking)
;;;   - Widget library: Label, Button, ProgressBar, Table, Menu, Divider
;;;   - Color codes (ANSI escape sequences)
;;;   - A dashboard application combining all widgets

;; ── String repeat utility ──────────────────────────────────────────────────

[def str-repeat : [Str Int -> Str]
  [fn [[s : Str] [n : Int]] : Str
    [let [[result : [Vec Str] [vec]]
          [i : [Vec Int] [vec]]]
      [vec-push i 0]
      [while [< [vec-get i 0] n]
        [do
          [vec-push result s]
          [vec-set i 0 [+ [vec-get i 0] 1]]]]
      [string-join result ""]]]]

;; ── Pad string to width ────────────────────────────────────────────────────

[def pad-right : [Str Int -> Str]
  [fn [[s : Str] [width : Int]] : Str
    [let [[slen : Int [string-length s]]]
      [if [>= slen width]
        [substring s 0 width]
        [string-append s [str-repeat " " [- width slen]]]]]]]

[def pad-center : [Str Int -> Str]
  [fn [[s : Str] [width : Int]] : Str
    [let [[slen : Int [string-length s]]
          [total-pad : Int [- width [string-length s]]]]
      [if [>= slen width]
        [substring s 0 width]
        [let [[left : Int [/ total-pad 2]]
              [right : Int [- total-pad [/ total-pad 2]]]]
          [string-append [str-repeat " " left]
            [string-append s [str-repeat " " right]]]]]]]]

;; ── ANSI color helpers ─────────────────────────────────────────────────────

[def ansi : [Str Str -> Str]
  [fn [[code : Str] [text : Str]] : Str
    [string-append "\x1b[" [string-append code [string-append "m" [string-append text "\x1b[0m"]]]]]]

[def color-red : [Str -> Str]
  [fn [[t : Str]] : Str [ansi "31" t]]]

[def color-green : [Str -> Str]
  [fn [[t : Str]] : Str [ansi "32" t]]]

[def color-yellow : [Str -> Str]
  [fn [[t : Str]] : Str [ansi "33" t]]]

[def color-blue : [Str -> Str]
  [fn [[t : Str]] : Str [ansi "34" t]]]

[def color-cyan : [Str -> Str]
  [fn [[t : Str]] : Str [ansi "36" t]]]

[def color-bold : [Str -> Str]
  [fn [[t : Str]] : Str [ansi "1" t]]]

;; ── Box drawing ────────────────────────────────────────────────────────────

[def draw-box : [Str Int -> Unit]
  [fn [[title : Str] [width : Int]] : Unit
    [let [[inner : Int [- width 2]]]
      [println [string-append "+" [string-append [str-repeat "-" inner] "+"]]]
      [println [string-append "| " [string-append [pad-right [color-bold title] [+ inner 9]] [string-append [str-repeat " " 0] "|"]]]]
      [println [string-append "+" [string-append [str-repeat "-" inner] "+"]]]]]]

;; ── Progress bar widget ────────────────────────────────────────────────────

[def draw-progress : [Str Int Int Int -> Unit]
  [fn [[label : Str] [value : Int] [max-val : Int] [bar-width : Int]] : Unit
    [let [[filled : Int [/ [* value bar-width] max-val]]
          [empty : Int [- bar-width [/ [* value bar-width] max-val]]]
          [pct : Int [/ [* value 100] max-val]]]
      [println [string-append "  " [string-append [pad-right label 12]
        [string-append " [" [string-append [color-green [str-repeat "#" filled]]
          [string-append [str-repeat "." empty]
            [string-append "] " [string-append [to-string pct] "%"]]]]]]]]]]]

;; ── Table widget ───────────────────────────────────────────────────────────

[def draw-table-header : [[Vec Str] [Vec Int] -> Unit]
  [fn [[headers : [Vec Str]] [widths : [Vec Int]]] : Unit
    [let [[line : [Vec Str] [vec]]
          [sep : [Vec Str] [vec]]
          [i : [Vec Int] [vec]]]
      [vec-push i 0]
      [while [< [vec-get i 0] [vec-len headers]]
        [do
          [vec-push line [string-append "| " [pad-right [color-bold [vec-get headers [vec-get i 0]]] [+ [vec-get widths [vec-get i 0]] 9]]]]
          [vec-push sep [string-append "+-" [str-repeat "-" [vec-get widths [vec-get i 0]]]]]
          [vec-set i 0 [+ [vec-get i 0] 1]]]]
      [println [string-append [string-join sep ""] "+"]]]
    [let [[line : [Vec Str] [vec]]
          [i : [Vec Int] [vec]]]
      [vec-push i 0]
      [while [< [vec-get i 0] [vec-len headers]]
        [do
          [vec-push line [string-append "| " [pad-right [color-bold [vec-get headers [vec-get i 0]]] [+ [vec-get widths [vec-get i 0]] 9]]]]
          [vec-set i 0 [+ [vec-get i 0] 1]]]]
      [println [string-append [string-join line ""] "|"]]]
    [let [[sep : [Vec Str] [vec]]
          [i : [Vec Int] [vec]]]
      [vec-push i 0]
      [while [< [vec-get i 0] [vec-len widths]]
        [do
          [vec-push sep [string-append "+-" [str-repeat "-" [vec-get widths [vec-get i 0]]]]]
          [vec-set i 0 [+ [vec-get i 0] 1]]]]
      [println [string-append [string-join sep ""] "+"]]]]]

[def draw-table-row : [[Vec Str] [Vec Int] -> Unit]
  [fn [[cells : [Vec Str]] [widths : [Vec Int]]] : Unit
    [let [[line : [Vec Str] [vec]]
          [i : [Vec Int] [vec]]]
      [vec-push i 0]
      [while [< [vec-get i 0] [vec-len cells]]
        [do
          [vec-push line [string-append "| " [pad-right [vec-get cells [vec-get i 0]] [vec-get widths [vec-get i 0]]]]]
          [vec-set i 0 [+ [vec-get i 0] 1]]]]
      [println [string-append [string-join line ""] "|"]]]]]

[def draw-table-footer : [[Vec Int] -> Unit]
  [fn [[widths : [Vec Int]]] : Unit
    [let [[sep : [Vec Str] [vec]]
          [i : [Vec Int] [vec]]]
      [vec-push i 0]
      [while [< [vec-get i 0] [vec-len widths]]
        [do
          [vec-push sep [string-append "+-" [str-repeat "-" [vec-get widths [vec-get i 0]]]]]
          [vec-set i 0 [+ [vec-get i 0] 1]]]]
      [println [string-append [string-join sep ""] "+"]]]]]

;; ── Menu widget ────────────────────────────────────────────────────────────

[def draw-menu : [Str [Vec Str] Int -> Unit]
  [fn [[title : Str] [items : [Vec Str]] [selected : Int]] : Unit
    [println [string-append "  " [color-bold title]]]
    [let [[i : [Vec Int] [vec]]]
      [vec-push i 0]
      [while [< [vec-get i 0] [vec-len items]]
        [do
          [if [= [vec-get i 0] selected]
            [println [string-append "  " [color-cyan [string-append "> " [vec-get items [vec-get i 0]]]]]]
            [println [string-append "    " [vec-get items [vec-get i 0]]]]]
          [vec-set i 0 [+ [vec-get i 0] 1]]]]]]]

;; ── Divider ────────────────────────────────────────────────────────────────

[def draw-divider : [Int -> Unit]
  [fn [[width : Int]] : Unit
    [println [str-repeat "-" width]]]]

;; ═══════════════════════════════════════════════════════════════════════════
;; Main Dashboard Application
;; ═══════════════════════════════════════════════════════════════════════════

[def main : [-> Int]
  [fn [] : Int
    [println ""]

    ;; ── Title ──
    [println [color-bold "  ╔══════════════════════════════════════════════════╗"]]
    [println [color-bold "  ║        AILISP Dashboard — TUI Demo              ║"]]
    [println [color-bold "  ╚══════════════════════════════════════════════════╝"]]
    [println ""]

    ;; ── System Status ──
    [println [string-append "  " [color-bold "System Status"]]]
    [draw-progress "CPU" 73 100 30]
    [draw-progress "Memory" 4200 8192 30]
    [draw-progress "Disk" 120 500 30]
    [draw-progress "Network" 85 100 30]
    [println ""]

    ;; ── Process Table ──
    [let [[headers : [Vec Str] [vec]]
          [widths : [Vec Int] [vec]]]
      [vec-push headers "PID"]
      [vec-push headers "Name"]
      [vec-push headers "CPU%"]
      [vec-push headers "Mem(MB)"]
      [vec-push headers "Status"]
      [vec-push widths 6]
      [vec-push widths 18]
      [vec-push widths 8]
      [vec-push widths 10]
      [vec-push widths 12]
      [draw-table-header headers widths]

      ;; Row 1
      [let [[r : [Vec Str] [vec]]]
        [vec-push r "1"]
        [vec-push r "ailisp-runtime"]
        [vec-push r "12.3"]
        [vec-push r "256"]
        [vec-push r [color-green "Running"]]
        [draw-table-row r widths]]

      ;; Row 2
      [let [[r : [Vec Str] [vec]]]
        [vec-push r "42"]
        [vec-push r "gc-collector"]
        [vec-push r "3.1"]
        [vec-push r "64"]
        [vec-push r [color-green "Running"]]
        [draw-table-row r widths]]

      ;; Row 3
      [let [[r : [Vec Str] [vec]]]
        [vec-push r "100"]
        [vec-push r "type-checker"]
        [vec-push r "0.5"]
        [vec-push r "32"]
        [vec-push r [color-yellow "Idle"]]
        [draw-table-row r widths]]

      ;; Row 4
      [let [[r : [Vec Str] [vec]]]
        [vec-push r "255"]
        [vec-push r "macro-expander"]
        [vec-push r "0.0"]
        [vec-push r "16"]
        [vec-push r [color-red "Stopped"]]
        [draw-table-row r widths]]

      [draw-table-footer widths]]

    [println ""]

    ;; ── Navigation Menu ──
    [let [[items : [Vec Str] [vec]]]
      [vec-push items "Dashboard"]
      [vec-push items "Processes"]
      [vec-push items "Settings"]
      [vec-push items "Help"]
      [vec-push items "Exit"]
      [draw-menu "Navigation" items 0]]

    [println ""]

    ;; ── Log Window ──
    [println [string-append "  " [color-bold "Recent Logs"]]]
    [println [string-append "  " [color-green "[INFO]  System started successfully"]]]
    [println [string-append "  " [color-green "[INFO]  GC cycle completed: freed 1024 objects"]]]
    [println [string-append "  " [color-yellow "[WARN]  Memory usage above 50%"]]]
    [println [string-append "  " [color-blue "[DEBUG] Type checker pass completed in 2ms"]]]
    [println [string-append "  " [color-red "[ERROR] Macro expansion failed for undefined macro"]]]
    [println ""]

    ;; ── Footer ──
    [draw-divider 54]
    [println [string-append "  " [color-cyan "AILISP TUI Framework v1.0 — All widgets rendered in pure AILISP"]]]
    [println ""]

    0]]
