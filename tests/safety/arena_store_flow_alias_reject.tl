;; The callee-store flow (#11706) rejects content written through a reborrow,
;; then stored in a global.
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

(define (chk [s : (& str)]) : i64
  (let
    [w (string.append "zz" "yy")]
    [x (string.append "pp" "qq")]
    (if (or
      (string.eq s "abcd")
      (or (string.eq s "lit") (= (string.string-length s) 0)))
      0
      (+ 1 (+ (string.string-length w) (string.string-length x))))))

(define (f [m : (&mut HS)]) : unit
  (let
    [r (&mut (deref m))]
    (set! r.s (ab))
    (set! gg.s (replace! m.s ""))))

(define (main) : i64
  (let
    [k (mk)]
    (with-arena
      z
      (let
        [j (mk)]
        (f (&mut j))))
    (set! k.s (string.append (& gg.s) ""))
    (chk (& k.s))))