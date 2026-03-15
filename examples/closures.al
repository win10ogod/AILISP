; Functions and closures in AILISP

[def add : [Int Int -> Int]
  [fn [[a : Int] [b : Int]] : Int
    [+ a b]]]

[def make-adder : [Int -> [Int -> Int]]
  [fn [[k : Int]] : [Int -> Int]
    [fn [[x : Int]] : Int
      [+ x k]]]]

[def main : [ -> Int]
  [fn [] : Int
    [let [[plus2 : [Int -> Int] [make-adder 2]]]
      [print [to-string [plus2 40]]]
      [print "\n"]
      [print [to-string [add 10 20]]]
      [print "\n"]
      0]]]
