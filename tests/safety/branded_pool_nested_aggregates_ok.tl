;; Branded pool with nested struct, Box, Tuple, Enum, and Mixed ref+brand struct.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(defstruct Inner
  (names strings.Vec))

(defstruct Outer
  (:lifetimes r)
  (home (arena.Arena r))
  (inner (in r Inner))
  (boxed (in r (Box strings.Vec)))
  (pair (Tuple (in r strings.Vec) i64)))

(defenum MaybePool
  (:lifetimes r)
  (None)
  (Some (Outer r)))

(defstruct Mixed
  (:lifetimes a r)
  (tag (& a i64))
  (val (in r String)))

(define (mk-outer [home : (arena.Arena r)]) : (MaybePool r)
  (let
    [v1 (in-arena home (strings.new))]
    [v2 (in-arena home (strings.new))]
    [v3 (in-arena home (strings.new))]
    [inn (in-arena home (Inner v1))]
    [b (in-arena home (box v2))]
    (MaybePool.Some (Outer home inn b (tuple v3 7)))))

(define (mk-mixed [x : (& a i64)] [home : (& (arena.Arena r))]) : (Mixed a r)
  (Mixed x (in-arena home (string.append "m" "x"))))

(define (store-all! [o : (&mut (Outer r))]) : unit
  (in-arena
    o.home
    (strings.push-ref! (&mut o.inner.names) (string.append "a" "1"))
    (strings.push-ref! (&mut (deref o.boxed)) (string.append "b" "2"))
    (strings.push-ref! (&mut (tuple-ref o.pair 0)) (string.append "c" "3"))))

(define (main) : i64
  (let
    [home (arena.make)]
    [other (arena.make)]
    [n : i64 42]
    [mx (mk-mixed (& n) (& home))]
    (match (mk-outer home)
      [(MaybePool.Some o)
        (let
          [mo o]
          (in-arena other (store-all! (&mut mo)))
          (with-arena tmp (store-all! (&mut mo)))
          (if (and
            (= (deref mx.tag) 42)
            (=
              (+
                (strings.len (& mo.inner.names))
                (+
                  (strings.len (& (deref mo.boxed)))
                  (strings.len (& (tuple-ref mo.pair 0)))))
              6))
            42
            1))]
      [(MaybePool.None) 1])))