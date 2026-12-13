;; #11671: the local is assigned through a mutable borrow.
(import stdlib.string)

(define kept : String
  "")

(define (swap-in! [p : (&mut (-> i64 unit))]) : unit
  (set!
    (deref p)
    (lambda ([i : i64]) : unit
      (set! kept (string.append "ab" "cd")))))

(define (main) : i64
  (let
    [f
      (lambda ([i : i64]) : unit
        unit)]
    (swap-in! (&mut f))
    (with-arena z (f 1))
    42))