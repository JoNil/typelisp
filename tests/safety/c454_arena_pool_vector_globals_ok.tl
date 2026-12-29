;; A pool and its handle in globals grow a vector under two nested scopes.
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(unsafe
  (extern (tl_arena_poison_enable) : unit (:safe)))

(define home : arena.Arena
  (arena.make))

(defstruct Pool
  (names strings.Vec)
  (count i64))

(define pool : Pool
  (Pool (strings.new) 0))

(define (store! [n : i64]) : unit
  (in-arena
    home
    (strings.push-ref!
      (&mut pool.names)
      (string.append "name-" (string.int->string n))))
  (+= pool.count 1))

;; How many of the names stored read back as they were.
(define (check-names) : i64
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
(define (fill! [count : i64]) : unit
  (with-arena
    outer
    (let
      [noise (string.append "outer" "-noise")]
      (for [n (iterator.range 0 count)]
        (with-arena
          inner
          (when
            (= (string.string-length (string.append noise "-inner")) 17)
            (store! n)))))))

(define (main) : i64
  (unsafe
    (tl_arena_poison_enable))
  (begin
    (fill! 100)
    (with-arena
      again
      (let
        [t (string.append "XXXXXXXX" "YYYYYYYY")]
        (if (and (= (string.string-length t) 16) (= (check-names) 100))
          42
          7)))))