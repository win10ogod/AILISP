; Higher-order functions

[def apply : [[Int -> Int] Int -> Int]
  [fn [[f : [Int -> Int]] [x : Int]] : Int
    [f x]]]

[def compose : [[Int -> Int] [Int -> Int] -> [Int -> Int]]
  [fn [[f : [Int -> Int]] [g : [Int -> Int]]] : [Int -> Int]
    [fn [[x : Int]] : Int
      [f [g x]]]]]

[def double : [Int -> Int]
  [fn [[x : Int]] : Int [* x 2]]]

[def inc : [Int -> Int]
  [fn [[x : Int]] : Int [+ x 1]]]

[def main : [ -> Int]
  [fn [] : Int
    [do
      ; apply
      [print "apply(double, 21) = "]
      [print [to-string [apply double 21]]]
      [print "\n"]

      ; compose
      [let [[double-then-inc : [Int -> Int] [compose inc double]]]
        [print "compose(inc, double)(20) = "]
        [print [to-string [double-then-inc 20]]]
        [print "\n"]]

      0]]]
