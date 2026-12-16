;; #11690: a closure keeps a handle lent to one call for the next.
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

(define (apply-to
  [f : (-> (& Holder) bool i64)]
  [h : (& Holder)]
  [store? : bool]) : i64
  (f h store?))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (wrap o)]
    [other (Holder (arena.current) 2)]
    [state (Holder (arena.current) 3)]
    [f
      (lambda ([x : (& Holder)] [store? : bool]) : i64
        (if store?
          (begin
            (in-arena x.a (set! state.a (arena.current)))
            0)
          (let
            [t (in-arena state.a (string.append "ab" "cd"))]
            (len (& t)))))]
    (apply-to f (& h) true)
    (arena.destroy-safe! o)
    (apply-to f (& other) false)))