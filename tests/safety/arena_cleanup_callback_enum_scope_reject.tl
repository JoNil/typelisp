;; #12938: enum payload callback cleanup invoked under with-arena must reject when callback stores.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (runs [f : (-> unit)]) : unit
  (f))

(defenum TaggedCb
  (:cleanup drop-tag)
  (None)
  (Some (-> unit) (:cleanup runs)))

(define (use-cb) : unit
  (drop-tag (Some keep)))

(define (main) : i64
  (with-arena a (use-cb))
  42)