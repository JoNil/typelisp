;; The callee-store flow (#11706) rejects a match with one fresh arm.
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

(define (f [m : (&mut HS)] [n : i64]) : unit
  (set!
    m.s
    (match n
      [0 "x"]
      [_ (ab)])))

(define (main) : i64
  (let
    [k (mk)]
    (with-arena z (f (&mut k) 1))
    (chk (& k.s))))