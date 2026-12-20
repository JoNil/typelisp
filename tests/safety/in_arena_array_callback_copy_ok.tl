(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (get [w : (& k Wrapped)]) : (in k String)
  w.text)

(define (run
  [a : (& v (arena.Arena r))]
  [q : (& r Wrapped)]
  [fs : (Array (-> (& k Wrapped) (in k String)) 1)]) : (in r (Array String 1))
  (let
    [f (array-ref fs 0)]
    (in-arena a (array (string.copy (& (f q)))))))

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : (in
    owner
    (Array String 1))
  (let
    [g (array get)]
    (run scratch w g)))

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