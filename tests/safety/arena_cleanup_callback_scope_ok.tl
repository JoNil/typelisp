;; #12938 safe twin: struct/enum callback cleanups under with-arena with non-storing callback stay valid.
(import stdlib.arena)

(define cnt : i64
  0)

(define (count) : unit
  (set! cnt (+ cnt 1)))

(define (runs [f : (-> unit)]) : unit
  (f))

(defstruct BoxedCb
  (:cleanup drop-box)
  (cb (-> unit) (:cleanup runs)))

(defenum TaggedCb
  (:cleanup drop-tag)
  (None)
  (Some (-> unit) (:cleanup runs)))

(define (use-cb) : unit
  (drop-box (BoxedCb count))
  (drop-tag (Some count)))

(define (main) : i64
  (with-arena a (use-cb))
  (if (= cnt 2)
    42
    7))