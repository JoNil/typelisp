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

;; The length of the sealed bitmap (#12562), read raw: the fourth word of a
;; Vec, after the slots' data and length and the bitmap's data.
(define (live-length [v : (&mut tokens.Vec)]) : i64
  (unsafe
    (let
      [words : (MutPtr i64)
        (ptr-read (ptr-cast (ptr-addr-of v) : (Ptr (MutPtr i64))))]
      (ptr-read (ptr-offset words 3)))))

;; What one push must change: the length by one and, through any path to the
;; slots, the last element. Returns the number of stale reads.
(define (stale-reads [v : (&mut tokens.Vec)] [n : i64]) : i64
  (let
    [i : i64 0]
    [start : i64 (array-length (tokens.slots (& (deref v))))]
    [bad : i64 0]
    (while (< i n)
      (let
        [before : i64 (array-length (tokens.slots (& (deref v))))]
        [viewed : i64 (array-length (tokens.view (& (deref v))))]
        (tokens.push-ref! v (Token (* i 5)))
        (when
          (!= (array-length (tokens.slots (& (deref v)))) (+ before 1))
          (+= bad 1))
        (when
          (!= (array-length (tokens.view (& (deref v)))) (+ viewed 1))
          (+= bad 1))
        (when
          (!=
            (array-ref (tokens.slots (& (deref v))) (+ start i)).value
            (* i 5))
          (+= bad 1))
        (when
          (!= (array-ref (tokens.slots (& (deref v))) start).value 0)
          (+= bad 1))
        (when
          (!= (array-ref (tokens.view (& (deref v))) (+ start i)).value (* i 5))
          (+= bad 1))
        (when
          (> (array-length (tokens.slots (& (deref v)))) (live-length v))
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
        [before : i64 (array-length (tokens.slots (& v)))]
        (tokens.push! v (Token i))
        (tokens.push! v (Token (- 0 i)))
        (when (!= (- (array-length (tokens.slots (& v))) before) 2) (+= bad 1))
        (when (!= (array-ref (tokens.slots (& v)) before).value i) (+= bad 1))
        (when
          (!= (array-ref (tokens.slots (& v)) (+ before 1)).value (- 0 i))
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
        [before : i64 (array-length (tokens.slots (& h.items)))]
        (tokens.push! h.items (Token i))
        (+= h.total i)
        (when
          (!= (array-length (tokens.slots (& h.items))) (+ before 1))
          (+= bad 1))
        (when
          (!= (array-ref (tokens.slots (& h.items)) before).value i)
          (+= bad 1)))
      (+= i 1))
    (+ bad (stale-reads (&mut h.items) n))))

(define (held [outer : (& holders.Vec)] [at : i64]) : (& tokens.Vec)
  (let
    [slots (holders.slots outer)]
    (& (array-ref slots at).items)))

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
        [before : i64 (array-length (tokens.slots (held (& outer) at)))]
        (let
          [view (holders.view-mut (&mut outer))]
          (tokens.push! (array-ref view at).items (Token i)))
        (when
          (!= (array-length (tokens.slots (held (& outer) at))) (+ before 1))
          (+= bad 1))
        (when
          (!= (array-ref (tokens.slots (held (& outer) at)) before).value i)
          (+= bad 1)))
      (+= i 1))
    (let
      [view (holders.view-mut (&mut outer))]
      (+= bad (holder-stale (&mut (array-ref view 2)) n)))
    ;; Growth of the outer Vec moves the inner headers.
    (holders.push! outer (Holder (tokens.new) 0))
    (let
      [view (holders.view-mut (&mut outer))]
      (+= bad (holder-stale (&mut (array-ref view 0)) n)))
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