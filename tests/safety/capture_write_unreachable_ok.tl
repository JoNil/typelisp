;; #12542: a write of a capture after an exit never runs, and unreachable code
;; carries no ownership effect (see mir_unreachable_tail_ok.tl).
(define (main) : i64
  (let
    [s : i64 40]
    [f
      (lambda () : i64
        (return (+ s 2))
        (set! s 0)
        s)]
    (f)))