(import stdlib.set)
(import (set.set i64) as ints)

(define (main) : i64
  (let
    [s : ints.Set (ints.new)]
    [key : i64 (- -9223372036854775807 1)]
    (match (ints.probe-from
      (& s)
      (ints.capacity (& s))
      key
      (ints.hash-key key)
      -1
      0
      -1)
      [(ints.Probe.Found _) 1]
      [(ints.Probe.Absent _) 2]
      [ints.Probe.Full 3])))