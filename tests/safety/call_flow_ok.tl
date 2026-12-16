;; Call flow (#11653, #11693) accepts values used before the arena ends, calls that
;; move nothing out, and content of another arena.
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

(define (size [s : String]) : i64
  (string.string-length (string.append s "x")))

(define (main) : i64
  (let
    [o (arena.make)]
    [x (array (in-arena o (mk)))]
    [k (mk)]
    [m (&mut (array-ref x 0))]
    (bump m)
    (bump m)
    (let
      [n (size (take m))]
      [kept (take (&mut k))]
      [count (+ m.n 0)]
      (arena.destroy-safe! o)
      (- (+ n count (string.string-length kept)) 12))))