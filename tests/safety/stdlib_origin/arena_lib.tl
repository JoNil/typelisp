(module stdlib.arena)

(defstruct Arena
  (handle i64))

(define (make) : Arena
  (Arena 12345678))

(define (make-atomic) : Arena
  (Arena 12345678))

(define (destroy-safe! [_arena : Arena]) : unit
  unit)