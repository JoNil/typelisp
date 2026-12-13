;; The other `&mut` has no room for a part of the storage.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(defstruct Counter
  (n i64))

(define (cnt [s : (&mut HS)] [d : (&mut Counter)]) : unit
  (begin
    (set! s.n 3)
    (set! d.n (+ d.n s.n))))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [k (Counter 1)]
    (cnt (&mut h) (&mut k))
    (arena.destroy-safe! o)
    k.n))