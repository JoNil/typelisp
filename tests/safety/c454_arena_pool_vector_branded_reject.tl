;; #12869: a branded pool cannot grow a vector inside a scope yet; its fix makes this an accepted case.
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(extern (tl_arena_poison_enable) : unit)

(defstruct Pool
  (:lifetimes r)
  (home (arena.Arena r))
  (names (in r strings.Vec))
  (count i64))

(define (store! [pool : (&mut (Pool r))] [n : i64]) : unit
  (in-arena
    pool.home
    (strings.push-ref!
      (&mut pool.names)
      (string.append "name-" (string.int->string n))))
  (+= pool.count 1))

;; How many of the names stored read back as they were.
(define (check-names [pool : (& (Pool r))]) : i64
  (let
    [good : i64 0]
    [index : i64 0]
    (for [name (strings.view (& pool.names))]
      (with-scratch
        (when
          (string.string=?
            name
            (string.append "name-" (string.int->string index)))
          (+= good 1)))
      (+= index 1))
    good))

;; Stores `count` names under two nested scopes that allocate too.
(define (fill! [pool : (&mut (Pool r))] [count : i64]) : unit
  (with-arena
    outer
    (let
      [noise (string.append "outer" "-noise")]
      (for [n (iterator.range 0 count)]
        (with-arena
          inner
          (when
            (= (string.string-length (string.append noise "-inner")) 17)
            (store! pool n)))))))

(define (main) : i64
  (unsafe
    (tl_arena_poison_enable))
  (let
    [a (arena.make)]
    [names (in-arena a (strings.new))]
    [pool (Pool a names 0)]
    (fill! (&mut pool) 100)
    (with-arena
      again
      (let
        [t (string.append "XXXXXXXX" "YYYYYYYY")]
        (if (and (= (string.string-length t) 16) (= (check-names (& pool)) 100))
          42
          7)))))