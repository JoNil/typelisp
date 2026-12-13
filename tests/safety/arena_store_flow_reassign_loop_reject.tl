;; The callee-store flow (#11706) rejects a local a loop assigns after it
;; stored it.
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

(define (lp [m : (&mut HS)]) : unit
  (let
    [t "x"]
    [i 0]
    (while (< i 2)
      (set! m.s t)
      (set! t (ab))
      (set! i (+ i 1)))))

(define (main) : i64
  (let
    [k (mk)]
    (with-arena z (lp (&mut k)))
    (chk (& k.s))))