;; #12626: a Vec holds consuming iterators: plain ones, a struct with one, and
;; cleanup-owning ones, whose elements are each cleaned once.
(import stdlib.vector)

(define cleaned : i64
  0)

(define (note! [value : i64]) : unit
  (set! cleaned (+ cleaned value)))

(defstruct Token
  (:cleanup drop-token)
  (value i64 (:cleanup note!)))

(import (vector.vector i64) as ints)
(import (vector.vector ints.IntoIter core) as stack)

(defstruct Frame
  (id i64)
  (rest ints.IntoIter))

(import (vector.vector Frame core) as frames)
(import (vector.vector Token) as tokens)
(import (vector.vector tokens.IntoIter) as owners)

(define (counting [n : i64]) : ints.IntoIter
  (let
    [v : ints.Vec (ints.new)]
    [i : i64 0]
    (while (< i n)
      (ints.push! v (+ i 1))
      (+= i 1))
    (ints.into-iterator v)))

(define (drain! [iter : (&mut ints.IntoIter)]) : i64
  (let
    [sum : i64 0]
    [more : bool true]
    (while more
      (match (ints.into-next iter)
        [(Item n) (+= sum n)]
        [(Done) (set! more false)]))
    sum))

;; More pushes than the first allocation holds, so the iterators move.
(define (plain-sum) : i64
  (let
    [v : stack.Vec (stack.new)]
    [i : i64 0]
    [sum : i64 0]
    (while (< i 9)
      (stack.push! v (counting i))
      (+= i 1))
    (let
      [view (stack.view-mut (&mut v))]
      (set! i 0)
      (while (< i 9)
        (+= sum (drain! (&mut (array-ref view i))))
        (+= i 1)))
    sum))

(define (frame-sum) : i64
  (let
    [v : frames.Vec (frames.new)]
    (frames.push! v (Frame 5 (counting 3)))
    (let
      [view (frames.view-mut (&mut v))]
      (+ (array-ref view 0).id (drain! (&mut (array-ref view 0).rest))))))

;; A zeroed iterator has nothing left to yield.
(define (zeroed-sum) : i64
  (let
    [iters : (Array ints.IntoIter 2) (make-array ints.IntoIter 2)]
    (drain! (&mut (array-ref iters 1)))))

(define (owned-count) : i64
  (let
    [v : owners.Vec (owners.new)]
    [items : tokens.Vec (tokens.new)]
    (tokens.push! items (Token 1))
    (tokens.push! items (Token 10))
    (tokens.push! items (Token 100))
    (owners.push! v (tokens.into-iterator items))
    (let
      [view (owners.view-mut (&mut v))]
      (match (tokens.into-next (&mut (array-ref view 0)))
        [(Item token) (drop-token token)]
        [(Done) unit]))
    (let
      [early : i64 cleaned]
      (owners.cleanup-vec v)
      (if (= early 1)
        cleaned
        -1))))

(define (main) : i64
  (if (and
    (= (plain-sum) 120)
    (= (frame-sum) 11)
    (= (zeroed-sum) 0)
    (= (owned-count) 111))
    42
    7))