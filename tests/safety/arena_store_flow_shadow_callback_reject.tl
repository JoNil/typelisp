;; The callee-store flow (#11706) rejects a parameter named like a primitive.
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

(define (f [length : (-> (&mut HS) unit)] [m : (&mut HS)]) : unit
  (length m))

(define (setf [m : (&mut HS)]) : unit
  (set! m.s (ab)))

(define (main) : i64
  (let
    [k (mk)]
    (with-arena z (f setf (&mut k)))
    (chk (& k.s))))