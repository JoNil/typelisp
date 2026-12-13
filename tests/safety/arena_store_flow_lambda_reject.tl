;; The callee-store flow (#11706) rejects an arena value a local lambda stores.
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

(define (main) : i64
  (let
    [k (mk)]
    (let
      [f
        (lambda ([m : (&mut HS)] [s : String]) : unit
          (set! m.s s))]
      (with-arena z (f (&mut k) (ab))))
    (chk (& k.s))))