;; The callee-store flow (#11706) rejects an arena value built and stored in
;; each round of a loop.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mk) : HS
  (HS "a" 1))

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

(define (main) : i64
  (let
    [k (mk)]
    (let
      [i 0]
      (while (< i 2)
        (with-arena
          z
          (let
            [t
              (string.append
                (if (= i 0)
                  "x"
                  "abc")
                "d")]
            (name (&mut k) t)))
        (set! i (+ i 1))))
    (chk (& k.s))))