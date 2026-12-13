;; The callee-store flow (#11706) rejects a store through a borrowed global.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define gh : HS
  (HS "" 1))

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

(define (f [s : String]) : unit
  (name (&mut gh) s))

(define (main) : i64
  (let
    [k (mk)]
    (with-arena z (f (ab)))
    (set! k.s (string.append (& gh.s) ""))
    (chk (& k.s))))