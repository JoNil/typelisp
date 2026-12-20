(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text (Box String)))

(define (get [w : (& k Wrapped)]) : (in k (Box String))
  w.text)

(define (copy [w : (& k Wrapped)]) : (Box String)
  (box (string.copy "copy")))

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : (in
    owner
    (Array (Box String) 1))
  (let
    [g (array copy get)]
    [f (array-ref g 1)]
    (in-arena scratch (array (f w)))))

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