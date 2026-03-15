; Control flow: if, let, do

[def abs-val : [Int -> Int]
  [fn [[x : Int]] : Int
    [if [< x 0] [- 0 x] x]]]

[def fib : [Int -> Int]
  [fn [[n : Int]] : Int
    [if [<= n 1]
      n
      [+ [fib [- n 1]] [fib [- n 2]]]]]]

[def main : [ -> Int]
  [fn [] : Int
    [do
      [print [to-string [abs-val -42]]]
      [print "\n"]
      [print [to-string [fib 10]]]
      [print "\n"]
      0]]]
