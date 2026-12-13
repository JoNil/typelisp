;; A callee stores a closure capturing a handle its by-value holder was lent
;; (#11558). The same holder may reach any callee that stores none.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define (use [a : arena.Arena]) : i64
  (in-arena a (string.string-length (string.append "ab" "cd"))))

(define (none) : i64
  0)

(define saved-fn : (-> i64)
  none)

(define (save [f : (-> i64)]) : unit
  (set! saved-fn f))

(define (later [h : Holder]) : unit
  (save
    (lambda () : i64
      (use h.a))))

(define (lend [a : arena.Arena]) : unit
  (later (Holder a 1)))

(define (main) : i64
  (let
    [o (arena.make)]
    (lend o)
    (arena.destroy-safe! o)
    (saved-fn)))