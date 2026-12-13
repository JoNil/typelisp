;; The callee-store flow (#11706) accepts a call under a scoped arena whose
;; callee stores a literal, content of an argument from outside the arena, or
;; nothing through the function value passed.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define kept : HS
  (HS "" 0))

(define (mk) : HS
  (HS "a" 1))

(define (fresh [m : (&mut HS)]) : unit
  (set! m.s (string.append "ab" "cd")))

(define (name [m : (&mut HS)] [s : String]) : unit
  (set! m.s s))

(define (forward [m : (&mut HS)] [n : i64]) : unit
  (name
    m
    (if (= n 0)
      "zero"
      "other")))

(define (local [m : (&mut HS)]) : unit
  (let
    [s
      (if (= m.n 0)
        "zero"
        "other")]
    (set! m.s s)))

(define (whole [m : (&mut HS)] [s : String]) : unit
  (set! (deref m) (HS s 1)))

(define (move [x : (&mut HS)] [y : (&mut HS)]) : unit
  (set! y.s (replace! x.s "")))

(define (kind [n : i64]) : String
  (if (= n 0)
    "zero"
    "other"))

(define (store-kind [m : (&mut HS)]) : unit
  (set! m.s (kind m.n)))

(define (id [s : String]) : String
  s)

(define (count [m : (&mut HS)] [n : i64] [s : String]) : unit
  (if (= n 0)
    (set! m.s s)
    (count m (- n 1) s)))

(define (keep [s : String]) : unit
  (set! kept.s s))

(define (apply [f : (-> (&mut HS) unit)] [m : (&mut HS)]) : unit
  (f m))

(define (apply2 [f : (-> (&mut HS) unit)] [m : (&mut HS)]) : unit
  (apply f m))

(define (inc [m : (&mut HS)]) : unit
  (set! m.n (+ m.n 1)))

(define (is [m : (& HS)] [s : (& str)]) : i64
  (if (string.eq (& m.s) s)
    0
    1))

(define (scratch) : i64
  (let
    [k (mk)]
    (with-scratch (name (&mut k) "scratch"))
    (is (& k) "scratch")))

(define (main) : i64
  (let
    [k (mk)]
    [j (mk)]
    [t (string.append "ab" "cd")]
    [bad : i64 0]
    (apply2 fresh (&mut j))
    (with-arena z (forward (&mut k) 1))
    (+= bad (is (& k) "other"))
    (with-arena z (local (&mut k)))
    (+= bad (is (& k) "other"))
    (with-arena z (whole (&mut k) "lit"))
    (+= bad (is (& k) "lit"))
    (with-arena z (store-kind (&mut k)))
    (+= bad (is (& k) "other"))
    (with-arena z (name (&mut k) (id "id")))
    (+= bad (is (& k) "id"))
    (with-arena z (count (&mut k) 3 "rec"))
    (+= bad (is (& k) "rec"))
    (+= bad (scratch))
    (with-arena z (apply2 local (&mut k)))
    (+= bad (is (& k) "other"))
    (with-arena z (apply inc (&mut k)))
    (+= bad (- k.n 2))
    (with-arena z (keep "kept"))
    (+=
      bad
      (if (string.eq (& kept.s) "kept")
        0
        1))
    (with-arena z (name (&mut k) t))
    (+= bad (is (& k) "abcd"))
    (with-arena z (move (&mut j) (&mut k)))
    (+= bad (is (& k) "abcd"))
    (+= bad (is (& j) ""))
    bad))