(defstruct S
  (x i64))

(defstruct H
  (b (Box S))
  (c (Box S)))

(define (swap! [p : (&mut (Box S))] [q : (&mut (Box S))]) : i64
  (let
    [o (replace! (deref p) (box (S 0)))]
    (set! (deref p) (replace! (deref q) o))
    9))

(define (go [h : (&mut H)]) : i64
  (let
    [r (&mut h.b)]
    (set! (deref h.b).x (swap! r (&mut h.c)))
    (deref h.b).x))

(define (main) : i64
  (let
    [h (H (box (S 1)) (box (S 2)))]
    (go (&mut h))))