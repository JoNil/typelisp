;; The callee-store flow (#11706) accepts a callback that stores no allocation and is
;; passed on twice, and one that stores outside any arena scope.
(import stdlib.string)

(defstruct HS
  (s String))

(define (fresh [m : (&mut HS)]) : unit
  (set! m.s (string.append "ab" "cd")))

(define (apply [f : (-> (&mut HS) unit)] [m : (&mut HS)]) : unit
  (f m))

(define (apply2 [f : (-> (&mut HS) unit)] [m : (&mut HS)]) : unit
  (apply f m))

(define (apply3 [f : (-> (&mut HS) unit)] [m : (&mut HS)]) : unit
  (apply2 f m))

(define (literal [s : (& str)]) : String
  (if (string.eq s "abcd")
    "lit"
    "other"))

(define (relabel [m : (&mut HS)]) : unit
  (set! m.s (literal (& m.s))))

(define (main) : i64
  (let
    [k (HS "a")]
    (apply3 fresh (&mut k))
    (with-arena z (apply3 relabel (&mut k)))
    (if (string.eq (& k.s) "lit")
      0
      1)))