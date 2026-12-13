;; The callee-store flow (#11706) rejects an arena value forwarded through four
;; functions and a local.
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

(define (id [s : String]) : String
  s)

(define (chk [s : (& str)]) : i64
  (let
    [w (string.append "zz" "yy")]
    [x (string.append "pp" "qq")]
    (if (or
      (string.eq s "abcd")
      (or (string.eq s "lit") (= (string.string-length s) 0)))
      0
      (+ 1 (+ (string.string-length w) (string.string-length x))))))

(define (c1 [m : (&mut HS)] [s : String]) : unit
  (name m s))

(define (c2 [s : String] [m : (&mut HS)]) : unit
  (c1 m s))

(define (c3 [m : (&mut HS)] [s : String]) : unit
  (c2 (id s) m))

(define (c4 [m : (&mut HS)] [s : String]) : unit
  (let
    [t (id s)]
    (c3 m t)))

(define (main) : i64
  (let
    [k (mk)]
    (with-arena z (c4 (&mut k) (ab)))
    (chk (& k.s))))