;; #11690: what a called parameter returns may be what that function holds, here
;; a handle its closure captured.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (mkh [a : arena.Arena]) : H
  (H a 1))

(define (mkg [a : arena.Arena]) : (-> H)
  (let
    [h (mkh a)]
    (lambda () : H
      (mkh h.a))))

(define (call [f : (-> H)]) : H
  (f))

(define (main) : i64
  (let
    [o (arena.make)]
    [k (call (mkg o))]
    (arena.destroy-safe! o)
    (string.string-length (in-arena k.a (string.append "z" "w")))))