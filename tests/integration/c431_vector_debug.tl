;; #12626: Debug prints the elements of a Vec and what is left of its IntoIter,
;; and neither takes, moves nor cleans one.
(import stdlib.vector)
(import stdlib.debug)
(import stdlib.format)
(import stdlib.io)

(define cleaned : i64
  0)

(define (note! [value : i64]) : unit
  (set! cleaned (+ cleaned value)))

(defstruct Token
  (:cleanup drop-token)
  (value i64 (:cleanup note!)))

(import (vector.vector Token) as tokens)
(import (vector.vector i64) as ints)
(import (vector.vector tokens.Vec) as nested)

(defstruct Owner
  (:cleanup drop-owner)
  (items tokens.Vec (:owned))
  (rest tokens.IntoIter (:owned)))

(defstruct Plain
  (items ints.Vec)
  (rest ints.IntoIter))

(import (stdlib.debug.derive nested.Vec) as nested-debug)
(import (stdlib.debug.derive Owner) as owner-debug)
(import (stdlib.debug.derive Plain) as plain-debug)

(define (filled [n : i64]) : tokens.Vec
  (let
    [v : tokens.Vec (tokens.new)]
    [i : i64 0]
    (while (< i n)
      (tokens.push! v (Token 1))
      (+= i 1))
    v))

(define (counting [n : i64]) : ints.Vec
  (let
    [v : ints.Vec (ints.new)]
    [i : i64 0]
    (while (< i n)
      (ints.push! v (+ i 7))
      (+= i 1))
    v))

(define (main) : i64
  (let
    [groups : nested.Vec (nested.new)]
    [rest : tokens.IntoIter (tokens.into-iterator (filled 3))]
    [left : ints.IntoIter (ints.into-iterator (counting 3))]
    (nested.push! groups (filled 2))
    (nested.push! groups (filled 0))
    (io.println "{}" (format.format "{:?}" (& groups)))
    (nested.cleanup-vec groups)
    (match (tokens.into-next (&mut rest))
      [(Item token) (drop-token token)]
      [(Done) unit])
    (match (ints.into-next (&mut left))
      [(Item _) unit]
      [(Done) unit])
    (let
      [owner : Owner (Owner (filled 1) rest)]
      [plain : Plain (Plain (counting 2) left)]
      [done : Plain (Plain (counting 0) (ints.into-iterator (counting 0)))]
      [before : i64 cleaned]
      (io.println "{}" (format.format "{:?}" (& owner)))
      (io.println "{}" (format.format "{:?}" (& plain)))
      ;; A rewound index does not show an item that was moved out.
      (set! plain.rest.index 0)
      (io.println "{}" (format.format "{:?}" (& plain)))
      (io.println "{}" (format.format "{:?}" (& done)))
      (let
        [printing : i64 (- cleaned before)]
        (drop-owner owner)
        ;; Three cleaned before, and one item plus the two left after.
        (if (and (= before 3) (= printing 0) (= cleaned 6))
          42
          7)))))