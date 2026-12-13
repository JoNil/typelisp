;; The callee-store flow (#11706) rejects an allocation of a lambda's own
;; arena, stored through its parameter.
(import stdlib.arena)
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

(define (chk [s : (& str)]) : i64
  (let
    [w (string.append "zz" "yy")]
    [x (string.append "pp" "qq")]
    (if (or
      (string.eq s "abcd")
      (or (string.eq s "lit") (= (string.string-length s) 0)))
      0
      (+ 1 (+ (string.string-length w) (string.string-length x))))))

(define (e [m : (&mut HS)]) : unit
  (let
    [f
      (lambda ([m : (&mut HS)]) : unit
        (let
          [t (ab)]
          (with-arena z (name m t))))]
    (f m)))

(define (amb [b : (& arena.Arena)] [m : (&mut HS)]) : unit
  (in-arena (deref b) (e m)))

(define (main) : i64
  (let
    [k (mk)]
    [o (arena.make)]
    (amb (& o) (&mut k))
    (arena.destroy-safe! o)
    (+
      (chk (& gg.s))
      (chk
        (if (string.eq (& k.s) "a")
          ""
          (string.append (& k.s) ""))))))