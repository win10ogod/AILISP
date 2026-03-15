; Threads and channels in AILISP

[def worker : [Int [Chan Int] -> Unit]
  [fn [[n : Int] [out : [Chan Int]]] : Unit
    [send out [+ n 1]]]]

[def main : [ -> Int]
  [fn [] : Int
    [let [[c : [Chan Int] [chan]]]
      [spawn [fn [] : Unit [worker 41 c]]]
      [print [to-string [recv c]]]
      [print "\n"]
      0]]]
