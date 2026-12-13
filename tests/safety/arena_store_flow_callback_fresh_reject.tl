;; The callee-store flow (#11706) rejects a callback that stores what its
;; caller allocates.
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

(define (ap2 [f : (-> (&mut HS) String unit)] [m : (&mut HS)]) : unit
  (f m (ab)))

(define (main) : i64
  (let
    [k (mk)]
    (with-arena z (ap2 name (&mut k)))
    (chk (& k.s))))