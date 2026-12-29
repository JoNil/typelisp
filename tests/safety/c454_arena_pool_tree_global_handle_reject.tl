;; The old tree is a value from outside the `in-arena`, so it counts though the handle is in a global. A branded pool, or one in a global too, is accepted.
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.string)

(unsafe
  (extern (tl_arena_poison_enable) : unit (:safe)))

(defenum Names
  (End)
  (Name String (Box Names) (Box Names)))

(define home : arena.Arena
  (arena.make))

(defstruct Pool
  (names Names)
  (count i64))

(define (store! [pool : (&mut Pool)] [n : i64]) : unit
  (in-arena
    home
    (set!
      pool.names
      (Names.Name
        (string.append "name-" (string.int->string n))
        (box (replace! pool.names (Names.End)))
        (box (Names.End)))))
  (+= pool.count 1))

;; How many of the names stored read back as they were.
(define (check-from [names : (& Names)] [index : i64]) : i64
  (match names
    [(End) 0]
    [(Name name rest _)
      (+
        (with-scratch
          (if (string.string=?
            name
            (string.append "name-" (string.int->string index)))
            1
            0))
        (check-from rest (- index 1)))]))

(define (check-names [pool : (& Pool)]) : i64
  (check-from (& pool.names) (- pool.count 1)))

;; Stores `count` names under two nested scopes that allocate too.
(define (fill! [pool : (&mut Pool)] [count : i64]) : unit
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
    [pool (Pool (Names.End) 0)]
    (fill! (&mut pool) 100)
    (with-arena
      again
      (let
        [t (string.append "XXXXXXXX" "YYYYYYYY")]
        (if (and (= (string.string-length t) 16) (= (check-names (& pool)) 100))
          42
          7)))))