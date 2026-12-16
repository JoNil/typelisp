;; #11668: a closure made by a callee allocates through a captured handle.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define gs : String
  "")

(define (mk [a : arena.Arena]) : Holder
  (Holder a 1))

(define (mkf [h : Holder]) : (-> unit)
  (lambda () : unit
    (set! gs (in-arena h.a (string.append "ab" "cd")))))

(define (run [f : (-> unit)]) : unit
  (f))

(define (main) : i64
  (let
    [o (arena.make)]
    [f (mkf (mk o))]
    (f)
    (arena.destroy-safe! o)
    (string.string-length (string.append gs "x"))))