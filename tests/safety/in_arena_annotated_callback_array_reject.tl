(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text (Box String)))

(define (get [_a : (& t (arena.Arena x))] [w : (& k Wrapped)]) : (in
    k
    (Box String))
  w.text)

(define (select [_a : (& t (arena.Arena x))] [_q : (& y Wrapped)]) : (->
    (& t (arena.Arena x))
    (& y Wrapped)
    (in y (Box String)))
  get)

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : (in
    owner
    (Array (Box String) 1))
  (let
    [a : (Array
      (-> (& s (arena.Arena owner)) (& owner Wrapped) (in owner (Box String)))
      1)
      (array (select scratch w))]
    [f (array-ref a 0)]
    (in-arena scratch (array (f scratch w)))))

(define (main) : i64
  (let
    [a (arena.make)]
    (in-arena
      a
      (let
        [w (Wrapped (box (string.copy "x")))]
        [items (caller (& a) (& w))]
        (set! (deref (array-ref items 0)) "changed")
        (string.string-length (& (deref w.text)))))))