;; The callee-store flow (#11706) rejects a callback that a function passes on inside
;; its own arena scope and that stores through an argument.
(import stdlib.string)

(defstruct HS
  (s String))

(define (fresh [m : (&mut HS)]) : unit
  (set! m.s (string.append "ab" "cd")))

(define (apply [f : (-> (&mut HS) unit)] [m : (&mut HS)]) : unit
  (f m))

(define (under [f : (-> (&mut HS) unit)] [m : (&mut HS)]) : unit
  (with-arena z (apply f m)))

(define (check [s : (& str)]) : i64
  (let
    [w (string.append "zz" "yy")]
    [x (string.append "pp" "qq")]
    (if (string.eq s "abcd")
      0
      (+ 1 (+ (string.string-length w) (string.string-length x))))))

(define (main) : i64
  (let
    [k (HS "a")]
    (under fresh (&mut k))
    (check (& k.s))))