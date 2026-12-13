;; The callee-store flow (#11706) rejects a result that a forwarded callback fills.
(import stdlib.string)

(defstruct HS
  (s String))

(define (fresh [m : (&mut HS)]) : unit
  (set! m.s (string.append "ab" "cd")))

(define (apply [f : (-> (&mut HS) unit)] [m : (&mut HS)]) : unit
  (f m))

(define (made [f : (-> (&mut HS) unit)]) : String
  (let
    [t (HS "a")]
    (apply f (&mut t))
    (replace! t.s "")))

(define (text) : String
  (made fresh))

(define (put [m : (&mut HS)] [s : String]) : unit
  (set! m.s s))

(define (check [s : (& str)]) : i64
  (let
    [w (string.append "zz" "yy")]
    [x (string.append "pp" "qq")]
    (if (string.eq s "abcd")
      0
      (+ 1 (+ (string.string-length w) (string.string-length x))))))

(define (main) : i64
  (let
    [k (HS "a")]
    (with-arena z (put (&mut k) (text)))
    (check (& k.s))))