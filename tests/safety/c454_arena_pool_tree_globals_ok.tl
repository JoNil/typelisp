;; A pool and its handle in globals grow a `Box` tree under two nested scopes.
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

(define pool : Pool
  (Pool (Names.End) 0))

;; Allocates where its caller does.
(define (push-name! [to : (&mut Pool)] [n : i64]) : unit
  (set!
    to.names
    (Names.Name
      (string.append "name-" (string.int->string n))
      (box (replace! to.names (Names.End)))
      (box (Names.End)))))

(define (store! [n : i64]) : unit
  (in-arena home (push-name! (&mut pool) n))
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

(define (check-names) : i64
  (check-from (& pool.names) (- pool.count 1)))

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