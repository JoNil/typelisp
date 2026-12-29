;; #12938: struct field callback cleanup invoked under with-arena must reject when callback stores.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (runs [f : (-> unit)]) : unit
  (f))

(defstruct BoxedCb
  (:cleanup drop-box)
  (cb (-> unit) (:cleanup runs)))

(define (use-cb) : unit
  (drop-box (BoxedCb keep)))

(define (main) : i64
  (with-arena a (use-cb))
  42)