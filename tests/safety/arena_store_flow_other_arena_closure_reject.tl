;; The callee-store flow (#11706) rejects content of another arena, returned by
;; a closure.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mk) : HS
  (HS "a" 1))

(define (ab) : String
  (string.append "ab" "cd"))

(define (mkhs) : HS
  (HS (ab) 1))

(define (name [m : (&mut HS)] [s : String]) : unit
  (set! m.s s))

(define (steal [x : (&mut HS)]) : String
  (replace! x.s ""))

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
      [o (arena.make)]
      [h (in-arena o (mkhs))]
      (let
        [t (steal (&mut h))]
        (let
          [f
            (lambda () : String
              t)]
          (let
            [u (f)]
            (with-arena z (name (&mut k) u)))))
      (arena.destroy-safe! o))
    (chk (& k.s))))