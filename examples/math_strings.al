; Math and string operations

[def main : [ -> Int]
  [fn [] : Int
    [do
      ; Integer math
      [print "5 + 3 = "]
      [print [to-string [+ 5 3]]]
      [print "\n"]

      [print "10 * 7 = "]
      [print [to-string [* 10 7]]]
      [print "\n"]

      [print "abs(-42) = "]
      [print [to-string [abs -42]]]
      [print "\n"]

      [print "min(3, 7) = "]
      [print [to-string [min 3 7]]]
      [print "\n"]

      [print "max(3, 7) = "]
      [print [to-string [max 3 7]]]
      [print "\n"]

      ; Float math
      [print "sqrt(2.0) = "]
      [print [to-string [sqrt 2.0]]]
      [print "\n"]

      [print "pow(2.0, 10.0) = "]
      [print [to-string [pow 2.0 10.0]]]
      [print "\n"]

      ; String operations
      [let [[greeting : Str [string-append "Hello" " World"]]]
        [print greeting]
        [print "\n"]
        [print "length = "]
        [print [to-string [string-length greeting]]]
        [print "\n"]]

      0]]]
