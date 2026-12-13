;; The callee-store flow (#11706) rejects a storing lambda passed as a
;; callback.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mk) : HS
  (HS "a" 1))

(define (ab) : String
  (string.append "ab" "cd"))

(define (chk [s : (& str)]) : i64
  (let
    [w (string.append "zz" "yy")]
    [x (string.append "pp" "qq")]
    (if (or
      (string.eq s "abcd")
      (or (string.eq s "lit") (= (string.string-length s) 0)))
      0
      (+ 1 (+ (string.string-length w) (string.string-length x))))))

(define (ap [f : (-> (&mut HS) unit)] [m : (&mut HS)]) : unit
  (f m))

(define (main) : i64
  (let
    [k (mk)]
    (let
      [f
        (lambda ([m : (&mut HS)]) : unit
          (set! m.s (ab)))]
      (with-arena z (ap f (&mut k))))
    (chk (& k.s))))