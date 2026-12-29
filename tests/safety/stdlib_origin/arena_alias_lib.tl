(module local_arena)

(defstruct Arena
  (handle i64))

(define (make) : Arena
  (Arena 12345678))