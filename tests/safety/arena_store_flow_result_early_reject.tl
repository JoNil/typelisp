;; The callee-store flow (#11706) rejects a fresh value returned by an early
;; return.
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

(define (r [n : i64]) : String
  (begin
    (when (= n 1) (return (ab)))
    "x"))

(define (f [m : (&mut HS)]) : unit
  (set! m.s (r 1)))

(define (main) : i64
  (let
    [k (mk)]
    (with-arena z (f (&mut k)))
    (chk (& k.s))))