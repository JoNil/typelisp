(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (get [w : (& k Wrapped)]) : (in k String)
  w.text)

(define (repack
  [a : (& v (arena.Arena r))]
  [_w : (& k Wrapped)]
  [t : (in k String)]) : (in r (Array String 1))
  (in-arena a (array (string.copy (& t)))))

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : (in
    owner
    (Array String 1))
  (in-arena scratch (repack scratch w (get w))))

(define (main) : i64
  (let
    [a (arena.make)]
    (in-arena
      a
      (let
        [w (Wrapped (string.copy "x"))]
        [xs (caller (& a) (& w))]
        (+
          40
          (string.string-length (& w.text))
          (string.string-length (& (array-ref xs 0))))))))