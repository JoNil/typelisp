;; The callee-store flow (#11706) rejects the payload a pattern binds.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defenum OS
  (NoS)
  (SomeS String))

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

(define (f [m : (&mut HS)] [o : OS]) : unit
  (match o
    [(SomeS s) (set! m.s s)]
    [(NoS) unit]))

(define (main) : i64
  (let
    [k (mk)]
    (with-arena z (f (&mut k) (SomeS (ab))))
    (chk (& k.s))))