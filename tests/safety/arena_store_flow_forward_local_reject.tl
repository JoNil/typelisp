;; The callee-store flow (#11706) rejects a local that a forwarded callback fills
;; before it is stored.
(import stdlib.string)

(defstruct HS
  (s String))

(define (fresh [m : (&mut HS)]) : unit
  (set! m.s (string.append "ab" "cd")))

(define (apply [f : (-> (&mut HS) unit)] [m : (&mut HS)]) : unit
  (f m))

(define kept : HS
  (HS ""))

(define (fill [f : (-> (&mut HS) unit)]) : unit
  (let
    [t (HS "a")]
    (apply f (&mut t))
    (set! kept.s (replace! t.s ""))))

(define (wrap) : unit
  (fill fresh))

(define (check [s : (& str)]) : i64
  (let
    [w (string.append "zz" "yy")]
    [x (string.append "pp" "qq")]
    (if (string.eq s "abcd")
      0
      (+ 1 (+ (string.string-length w) (string.string-length x))))))

(define (main) : i64
  (begin
    (with-arena z (wrap))
    (check (& kept.s))))