;; #11384: a push rewrites the array headers of a cleanup-owning Vec, so no
;; optimizer level may keep a length, data pointer or view read before it. The
;; Vec is a local, a borrowed parameter, the first field of a holder and an
;; element of another array: the optimizer classifies each address its own way.
(import stdlib.vector)

(define (ignore [_value : i64]) : unit
  unit)

(defstruct Token
  (:cleanup drop-token)
  (value i64 (:cleanup ignore)))

(import (vector.vector Token) as tokens)

(defstruct Holder
  (:cleanup drop-holder)
  (items tokens.Vec (:owned))
  (total i64))

(import (vector.vector Holder) as holders)

;; What one push must change: the length by one and, through any path to the
;; slots, the last element. Returns the number of stale reads.
(define (stale-reads [v : (&mut tokens.Vec)] [n : i64]) : i64
  (let
    [i : i64 0]
    [start : i64 (array-length v.state.slots)]
    [bad : i64 0]
    (while (< i n)
      (let
        [before : i64 (array-length v.state.slots)]
        [viewed : i64 (array-length (tokens.view (& (deref v))))]
        (tokens.push-ref! v (Token (* i 5)))
        (when (!= (array-length v.state.slots) (+ before 1)) (+= bad 1))
        (when
          (!= (array-length (tokens.view (& (deref v)))) (+ viewed 1))
          (+= bad 1))
        (when
          (!= (array-ref v.state.slots (+ start i)).value (* i 5))
          (+= bad 1))
        (when (!= (array-ref v.state.slots start).value 0) (+= bad 1))
        (when
          (!= (array-ref (tokens.view (& (deref v))) (+ start i)).value (* i 5))
          (+= bad 1))
        (when
          (> (array-length v.state.slots) (array-length v.state.live))
          (+= bad 1)))
      (+= i 1))
    bad))

(define (local-stale [n : i64]) : i64
  (let
    [v : tokens.Vec (tokens.new)]
    [i : i64 0]
    [bad : i64 0]
    (while (< i n)
      (let
        [before : i64 (array-length v.state.slots)]
        (tokens.push! v (Token i))
        (tokens.push! v (Token (- 0 i)))
        (when (!= (- (array-length v.state.slots) before) 2) (+= bad 1))
        (when (!= (array-ref v.state.slots before).value i) (+= bad 1))
        (when
          (!= (array-ref v.state.slots (+ before 1)).value (- 0 i))
          (+= bad 1)))
      (+= i 1))
    (tokens.cleanup-vec v)
    bad))

(define (holder-stale [h : (&mut Holder)] [n : i64]) : i64
  (let
    [i : i64 0]
    [bad : i64 0]
    (while (< i n)
      (let
        [before : i64 (array-length h.items.state.slots)]
        (tokens.push! h.items (Token i))
        (+= h.total i)
        (when (!= (array-length h.items.state.slots) (+ before 1)) (+= bad 1))
        (when (!= (array-ref h.items.state.slots before).value i) (+= bad 1)))
      (+= i 1))
    (+ bad (stale-reads (&mut h.items) n))))

(define (nested-stale [n : i64]) : i64
  (let
    [outer : holders.Vec (holders.new)]
    [i : i64 0]
    [bad : i64 0]
    (while (< i 5)
      (holders.push! outer (Holder (tokens.new) 0))
      (+= i 1))
    (set! i 0)
    (while (< i n)
      (let
        [at : i64 (% i 5)]
        [before : i64
          (array-length (array-ref outer.state.slots at).items.state.slots)]
        (tokens.push! (array-ref outer.state.slots at).items (Token i))
        (when
          (!=
            (array-length (array-ref outer.state.slots at).items.state.slots)
            (+ before 1))
          (+= bad 1))
        (when
          (!=
            (array-ref
              (array-ref outer.state.slots at).items.state.slots
              before).value
            i)
          (+= bad 1)))
      (+= i 1))
    (+= bad (holder-stale (&mut (array-ref outer.state.slots 2)) n))
    ;; Growth of the outer Vec moves the inner headers.
    (holders.push! outer (Holder (tokens.new) 0))
    (+= bad (holder-stale (&mut (array-ref outer.state.slots 0)) n))
    (holders.cleanup-vec outer)
    bad))

(define (main) : i64
  (let
    [v : tokens.Vec (tokens.new)]
    [bad : i64 (stale-reads (&mut v) 300)]
    (+= bad (stale-reads (&mut v) 300))
    (tokens.cleanup-vec v)
    (+= bad (local-stale 200))
    (+= bad (nested-stale 100))
    (if (= bad 0)
      42
      7)))