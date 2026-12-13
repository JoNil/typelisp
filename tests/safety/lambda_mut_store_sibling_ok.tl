;; #11671: another lambda of the same type stores; the one called under the arena does not.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (run-in [f : (-> (&mut HS) unit)] [k : (&mut HS)]) : unit
  (with-arena z (f k)))

(define (main) : i64
  (let
    [store
      (lambda ([m : (&mut HS)]) : unit
        (set! m.s (string.append "ab" "cd")))]
    [bump
      (lambda ([m : (&mut HS)]) : unit
        (set! m.n (+ m.n 14)))]
    [again bump]
    [k (HS "" 0)]
    (store (&mut k))
    (with-arena z (bump (&mut k)))
    (with-scratch (again (&mut k)))
    (run-in bump (&mut k))
    (if (string.eq (& k.s) "abcd")
      k.n
      1)))