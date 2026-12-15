;; A callee with a `with` cleanup, recursion and `try` is followed (#11653).
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mk) : HS
  (HS (string.append "ab" "cd") 1))

(define (take [m : (&mut HS)]) : String
  (replace! m.s ""))

(define (bump [m : (&mut HS)]) : unit
  (set! m.n (+ m.n 1)))

(defenum Status
  (Ok unit)
  (Err String))

(define (fill [m : (&mut HS)] [depth : i64] [a : arena.Arena]) : Status
  (with
    ([inner (arena.make) arena.destroy-safe!])
    (let
      [line (in-arena a (string.append "x" "y"))]
      [part (in-arena inner (string.append "x" "y"))]
      (bump m)
      (if (= depth 0)
        (if (= (string.string-length part) (string.string-length line))
          (Ok unit)
          (Err "differ"))
        (fill m (- depth 1) a)))))

(define (main) : i64
  (let
    [a (arena.make)]
    [k (HS "" 0)]
    [done (fill (&mut k) 2 a)]
    (arena.destroy-safe! a)
    (match done
      [(Ok _) (- k.n 3)]
      [(Err why) (string.string-length why)])))