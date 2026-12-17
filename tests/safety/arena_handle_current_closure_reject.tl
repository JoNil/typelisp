;; #11921: a closure capturing `arena.current`, stored through `&mut` by a callee in a scratch body.
(import stdlib.arena)
(import stdlib.string)

(defstruct F
  (f (-> i64)))

(define (cur [k : (&mut F)]) : unit
  (let
    [a : arena.Arena (arena.current)]
    (set!
      k.f
      (lambda ()
        (string.string-length (in-arena a (string.append "ab" "cd")))))))

(define (main) : i64
  (let
    [k
      (F
        (lambda ()
          (string.string-length "abcd")))]
    (with-scratch
      (begin
        (cur (&mut k))
        unit))
    (k.f)))