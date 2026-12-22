;; #11690: a closure keeps what it allocated in a lent arena for its next call.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(defstruct Slot
  (s String))

(define (len [s : (& str)]) : i64
  (string.string-length (string.append s "x")))

(define (wrap [a : arena.Arena]) : Holder
  (Holder a 1))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (wrap o)]
    [other (Holder (arena.current) 2)]
    [kept (Slot "")]
    [slot (&mut kept)]
    [f
      (lambda ([x : (& Holder)] [store? : bool]) : i64
        (when store? (set! slot.s (in-arena x.a (string.append "ab" "cd"))))
        (len (& slot.s)))]
    (f (& h) true)
    (arena.destroy-safe! o)
    (f (& other) false)))