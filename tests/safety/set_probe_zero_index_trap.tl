(import stdlib.set)
(import (set.set i64) as ints)

(define (main) : i64
  (let
    [s : ints.Set (ints.new)]
    [cap : i64 (ints.capacity (& s))]
    (ints.insert! s 0)
    (match (ints.probe-from (& s) cap 0 (ints.hash-key 0) cap (- cap 1) 3)
      [(ints.Probe.Found _) 1]
      [(ints.Probe.Absent _) 2]
      [ints.Probe.Full 3])))