;; Generated Vec and IntoIter Debug stream live logical elements through
;; DebugList, independent of capacity, mutation history, or full vs core shape.
(import stdlib.debug)
(import stdlib.format)
(import stdlib.io)
(import stdlib.vector)

(defstruct Point
  (x i64)
  (y i64))

(import (stdlib.debug.derive Point) as point-debug)
(import (vector.vector i64) as int-vec)
(import (vector.vector i64 core) as int-core)
(import (vector.vector String) as text-vec)
(import (vector.vector Point core) as point-vec)

(define (main) : unit
  (let
    [ints : int-vec.Vec (int-vec.with-capacity 2)]
    [core-ints : int-core.Vec (int-core.with-capacity 8)]
    [texts : text-vec.Vec (text-vec.new)]
    [points : point-vec.Vec (point-vec.new)]
    [empty : int-vec.Vec (int-vec.new)]
    [iter-src : int-vec.Vec (int-vec.new)]
    (int-vec.push! ints 255)
    (int-vec.push! ints 15)
    (int-vec.push! ints 10)
    (int-vec.reverse! ints)
    (int-vec.push! ints 99)
    (match (int-vec.pop! ints)
      [_ unit])
    (int-core.push! core-ints 10)
    (int-core.push! core-ints 15)
    (int-core.push! core-ints 255)
    (text-vec.push! texts "a")
    (text-vec.push! texts "line\nbreak")
    (point-vec.push! points (Point 1 2))
    (point-vec.push! points (Point 3 4))
    (int-vec.push! iter-src 10)
    (int-vec.push! iter-src 15)
    (int-vec.push! iter-src 255)
    (let
      [rest : int-vec.IntoIter (int-vec.into-iterator iter-src)]
      (match (int-vec.into-next (&mut rest))
        [_ unit])
      (io.println
        "{}"
        (format.format
          "{0:?}|{1:?}|{0:x?}|{0:X?}|{2:?}|{3:?}|{4:?}|{4:#?}|{5:?}\n{3:#?}"
          ints
          core-ints
          texts
          points
          empty
          rest)))))