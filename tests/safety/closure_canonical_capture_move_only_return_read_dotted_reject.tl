;; #9097: a returned closure that owns a move-only capture named only by a field read; the place is a dotted field place.
(import stdlib.string)

(defstruct Owned
  (name String))

(define (make [o : Owned]) : (-> i64)
  (lambda () : i64
    (string.string-length (& o.name))))

(define (main) : i64
  0)