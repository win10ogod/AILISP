; Collections: Vec and Map

[def main : [ -> Int]
  [fn [] : Int
    [do
      ; Vec example
      [let [[v : [Vec Any] [vec]]]
        [vec-push v 10]
        [vec-push v 20]
        [vec-push v 30]
        [print "Vec length: "]
        [print [to-string [vec-len v]]]
        [print "\n"]
        [print "Vec[1] = "]
        [print [to-string [vec-get v 1]]]
        [print "\n"]]

      ; Map example
      [let [[m : (Map Str Int) [map]]]
        [map-set m "alice" 42]
        [map-set m "bob" 99]
        [print "Map length: "]
        [print [to-string [map-len m]]]
        [print "\n"]
        [print "alice = "]
        [print [to-string [map-get m "alice"]]]
        [print "\n"]]
      0]]]
