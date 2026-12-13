;; The callee-store flow (#11706) rejects a callback read from a field.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defstruct HF
  (f (-> (&mut HS) unit))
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

(define (set-s [m : (&mut HS)]) : unit
  (set! m.s (ab)))

(define (ap3 [h : (& HF)] [m : (&mut HS)]) : unit
  (let
    [f h.f]
    (f m)))

(define (main) : i64
  (let
    [k (mk)]
    (with-arena z (ap3 (& (HF set-s 1)) (&mut k)))
    (chk (& k.s))))