;; A pool branded with its arena replaces a string under two nested scopes.
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.string)

(unsafe
  (extern (tl_arena_poison_enable) : unit (:safe)))

(defstruct Pool
  (:lifetimes r)
  (home (arena.Arena r))
  (names (in r String))
  (count i64))

(define (store! [pool : (&mut (Pool r))] [n : i64]) : unit
  (in-arena
    pool.home
    (set! pool.names (string.append "name-" (string.int->string n))))
  (+= pool.count 1))

;; How many of the names stored read back as they were.
(define (check-names [pool : (& (Pool r))]) : i64
  (if (string.string=? pool.names "name-99")
    pool.count
    0))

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
    [pool (Pool a "" 0)]
    (fill! (&mut pool) 100)
    (with-arena
      again
      (let
        [t (string.append "XXXXXXXX" "YYYYYYYY")]
        (if (and (= (string.string-length t) 16) (= (check-names (& pool)) 100))
          42
          7)))))