;; #12562: ordinary uses of a cleanup-owning Vec stay legal with its slots and
;; bitmap sealed: held by a struct, an enum, a tuple and another Vec, returned,
;; moved out and assigned, iterated and consumed. Each token is cleaned once.
(import stdlib.vector)

(define cleaned : i64
  0)

(define (note! [_value : i64]) : unit
  (set! cleaned (+ cleaned 1)))

(defstruct Token
  (:cleanup drop-token)
  (value i64 (:cleanup note!)))

(import (vector.vector Token) as tokens)

(defstruct Holder
  (:cleanup drop-holder)
  (items tokens.Vec (:owned))
  (n i64))

(defenum Slot
  (:cleanup drop-slot)
  (Empty)
  (Full tokens.Vec (:owned)))

(import (vector.vector tokens.Vec) as nested)

(define (filled [n : i64]) : tokens.Vec
  (let
    [v : tokens.Vec (tokens.with-capacity 2)]
    [i : i64 0]
    (while (< i n)
      (tokens.push! v (Token i))
      (+= i 1))
    v))

;; Were exactly `n` tokens cleaned since the last call?
(define (settled? [n : i64]) : bool
  (let
    [ok : bool (= cleaned n)]
    (set! cleaned 0)
    ok))

(define (in-struct?) : bool
  (let
    [h : Holder (Holder (filled 3) 7)]
    (tokens.push! h.items (Token 9))
    (tokens.set! h.items 0 (Token 8))
    (let
      [n : i64 (+ (tokens.len (& h.items)) h.items.len)]
      (drop-holder h)
      (and (= n 8) (settled? 5)))))

(define (in-enum?) : bool
  (let
    [slot : Slot (Slot.Full (filled 2))]
    [n : i64
      (match (& slot)
        [(Slot.Full v) (array-length (tokens.slots v))]
        [(Slot.Empty) 0])]
    (match slot
      [(Slot.Full v) (tokens.cleanup-vec v)]
      [(Slot.Empty) unit])
    (and (= n 2) (settled? 2))))

(define (in-tuple?) : bool
  (let
    [pair : (Tuple i64 tokens.Vec) (tuple 1 (filled 4))]
    (tokens.cleanup-vec (tuple-ref pair 1))
    (settled? 4)))

(define (in-vec?) : bool
  (let
    [outer : nested.Vec (nested.new)]
    (nested.push! outer (filled 2))
    (nested.push! outer (filled 3))
    (nested.cleanup-vec outer)
    (settled? 5)))

(define (reassigned?) : bool
  (let
    [v : tokens.Vec (filled 1)]
    [w : tokens.Vec v]
    (set! v (filled 2))
    (tokens.cleanup-vec w)
    (tokens.cleanup-vec v)
    (settled? 3)))

(define (iterated?) : bool
  (let
    [v : tokens.Vec (filled 4)]
    [iter (tokens.iterator (& v))]
    [sum : i64 0]
    [more : bool true]
    (while more
      (match (tokens.next (&mut iter))
        [(tokens.IterNext.Item token) (+= sum token.value)]
        [(tokens.IterNext.Done) (set! more false)]))
    (+= sum (array-length (tokens.view (& v))))
    (tokens.cleanup-vec v)
    (and (= sum 10) (settled? 4))))

(define (consumed?) : bool
  (begin
    (with
      ([iter (tokens.into-iterator (filled 3)) tokens.cleanup-into-iter])
      (match (tokens.into-next (&mut iter))
        [(tokens.IntoNext.Item token) (drop-token token)]
        [(tokens.IntoNext.Done) unit]))
    (settled? 3)))

(define (main) : i64
  (cond
    [(not (in-struct?)) 1]
    [(not (in-enum?)) 2]
    [(not (in-tuple?)) 3]
    [(not (in-vec?)) 4]
    [(not (reassigned?)) 5]
    [(not (iterated?)) 6]
    [(not (consumed?)) 7]
    [else 42]))