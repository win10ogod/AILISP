; Macros and quoting

; User-defined macro: unless
[defmacro unless [cond body]
  [if cond [do] body]]

[def main : [ -> Int]
  [fn [] : Int
    [do
      ; when macro (built-in)
      [when true
        [print "when: condition is true\n"]]

      ; unless macro (user-defined)
      [unless false
        [print "unless: condition is false\n"]]

      ; quote
      [let [[q : Any [quote [hello world]]]]
        [print "quoted: "]
        [print [to-string q]]
        [print "\n"]]

      0]]]
