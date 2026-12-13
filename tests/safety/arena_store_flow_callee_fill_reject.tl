;; The callee-store flow (#11706) rejects content a callee wrote into an
;; argument, then stored in a global.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defstruct G
  (s String))

(define gg : G
  (G ""))

(define (mk) : HS
  (HS "a" 1))

(define (ab) : String
  (string.append "ab" "cd"))

(define (name [m : (&mut HS)] [s : String]) : unit
  (set! m.s s))

(define (keep [s : String]) : unit
  (set! gg.s s))

(define (chk [s : (& str)]) : i64
  (let
    [w (string.append "zz" "yy")]
    [x (string.append "pp" "qq")]
    (if (or
      (string.eq s "abcd")
      (or (string.eq s "lit") (= (string.string-length s) 0)))
      0
      (+ 1 (+ (string.string-length w) (string.string-length x))))))

(define (f [m : (&mut HS)] [s : String]) : unit
  (begin
    (name m s)
    (keep (replace! m.s ""))))

(define (main) : i64
  (let
    [k (mk)]
    (with-arena
      z
      (let
        [j (mk)]
        (f (&mut j) (ab))))
    (set! k.s (string.append (& gg.s) ""))
    (chk (& k.s))))