;; The callee-store flow (#11706) rejects an arena value passed between two
;; recursive functions.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mk) : HS
  (HS "a" 1))

(define (ab) : String
  (string.append "ab" "cd"))

(define (name [m : (&mut HS)] [s : String]) : unit
  (set! m.s s))

(define (chk [s : (& str)]) : i64
  (let
    [w (string.append "zz" "yy")]
    [x (string.append "pp" "qq")]
    (if (or
      (string.eq s "abcd")
      (or (string.eq s "lit") (= (string.string-length s) 0)))
      0
      (+ 1 (+ (string.string-length w) (string.string-length x))))))

(define (f [m : (&mut HS)] [n : i64] [s : String]) : unit
  (if (= n 0)
    (name m s)
    (g m (- n 1) s)))

(define (g [m : (&mut HS)] [n : i64] [s : String]) : unit
  (f m n s))

(define (main) : i64
  (let
    [k (mk)]
    (with-arena z (f (&mut k) 3 (ab)))
    (chk (& k.s))))