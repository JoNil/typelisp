;; The callee-store flow (#11706) follows a call of a local lambda.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defstruct HH
  (h HS)
  (n i64))

(define (mk) : HS
  (HS "a" 1))

(define (fresh [m : (&mut HS)]) : unit
  (set! m.s (string.append "ab" "cd")))

(define (apply [f : (-> (&mut HS) unit)] [m : (&mut HS)]) : unit
  (f m))

(define (is [m : (& HS)] [s : (& str)]) : i64
  (if (string.eq (& m.s) s)
    0
    1))

(define (main) : i64
  (let
    [k (mk)]
    [q (HH (mk) 1)]
    [bad : i64 0]
    [name
      (lambda ([m : (&mut HS)] [s : String]) : unit
        (set! m.s s))]
    [local
      (lambda ([m : (&mut HS)]) : unit
        (let
          [s
            (if (= m.n 0)
              "zero"
              "other")]
          (set! m.s s)))]
    [kind
      (lambda ([n : i64]) : String
        (if (= n 0)
          "zero"
          "other"))]
    [three
      (lambda () : i64
        3)]
    [inner
      (lambda ([m : (&mut HH)]) : unit
        (set! m.h (HS "lit" (three))))]
    [inc
      (lambda ([m : (&mut HS)]) : unit
        (set! m.n (+ m.n 1)))]
    (apply fresh (&mut k))
    (with-arena z (name (&mut k) "lit"))
    (+= bad (is (& k) "lit"))
    (with-arena z (local (&mut k)))
    (+= bad (is (& k) "other"))
    (with-arena z (name (&mut k) (kind 0)))
    (+= bad (is (& k) "zero"))
    (with-arena z (inner (&mut q)))
    (+= bad (is (& q.h) "lit"))
    (with-arena z (apply inc (&mut k)))
    (+= bad (- k.n 2))
    bad))