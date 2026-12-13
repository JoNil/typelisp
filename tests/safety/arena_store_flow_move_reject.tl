;; The callee-store flow (#11706) rejects content moved between two arguments.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mk) : HS
  (HS "a" 1))

(define (ab) : String
  (string.append "ab" "cd"))

(define (mkhs) : HS
  (HS (ab) 1))

(define (chk [s : (& str)]) : i64
  (let
    [w (string.append "zz" "yy")]
    [x (string.append "pp" "qq")]
    (if (or
      (string.eq s "abcd")
      (or (string.eq s "lit") (= (string.string-length s) 0)))
      0
      (+ 1 (+ (string.string-length w) (string.string-length x))))))

(define (f [x : (&mut HS)] [y : (&mut HS)]) : unit
  (let
    [a (replace! x.s "")]
    [b (replace! y.s "")]
    (set! x.s b)
    (set! y.s a)))

(define (main) : i64
  (let
    [k (mk)]
    (with-arena
      z
      (let
        [j (mkhs)]
        (f (&mut j) (&mut k))))
    (chk (& k.s))))