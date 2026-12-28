;; `replace!` of a name that is a view of a Box or String, and lending the name
;; mutably, change the owner (SPEC 3.9). Only the name changed, so the old box
;; had two owners (#12739). Each check adds its bit; 15 is right.
(import stdlib.string)

(defenum E
  (Y (Box i64))
  (N))

(defstruct H
  (b (Box i64))
  (e E)
  (s String))

(define (put [b : (&mut (Box i64))]) : unit
  (set! (deref b) (box 9)))

(define (replaced [h : (&mut q H)]) : i64
  (let
    [p h.b]
    [o (replace! p (box 5))]
    (+ (* 10 (deref o)) (deref h.b))))

(define (lent [h : (&mut q H)]) : i64
  (begin
    (let
      [p h.b]
      (put (&mut p)))
    (deref h.b)))

(define (binder [h : (&mut q H)]) : i64
  (begin
    (match h.e
      [(Y p)
        (let
          [_o (replace! p (box 7))]
          unit)]
      [(N) unit])
    (match (& h.e)
      [(Y v) (deref v)]
      [(N) 0])))

(define (text [h : (&mut q H)]) : i64
  (let
    [p h.s]
    [o (replace! p (string.int->string 123))]
    (+ (* 10 (string.string-length (& o))) (string.string-length (& h.s)))))

(define (bit [ok : bool] [n : i64]) : i64
  (if ok
    n
    0))

(define (main) : i64
  (let
    [h (H (box 1) (E.Y (box 2)) (string.int->string 1))]
    (+
      (bit (= (replaced (&mut h)) 15) 1)
      (+
        (bit (= (lent (&mut h)) 9) 2)
        (+ (bit (= (binder (&mut h)) 7) 4) (bit (= (text (&mut h)) 13) 8))))))