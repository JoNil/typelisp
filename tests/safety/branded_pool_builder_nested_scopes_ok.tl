;; Realistic branded pool built by helper and grown 24 times under 2 nested
;; with-arena scopes with arena poisoning enabled.
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

(unsafe
  (extern (tl_arena_poison_enable) : unit (:safe)))

(defstruct Pool
  (:lifetimes r)
  (home (arena.Arena r))
  (names (in r strings.Vec))
  (last (in r String)))

(define (mk [home : (arena.Arena r)]) : (Pool r)
  (let
    [v (in-arena home (strings.new))]
    [s (in-arena home (string.append "init" "!"))]
    (Pool home v s)))

(define (store! [pool : (&mut (Pool r))]) : unit
  (in-arena
    pool.home
    (let
      [s1 (string.append "item-" "payload-0123456789")]
      [s2 (string.append "item-" "payload-0123456789")]
      (strings.push-ref! (&mut pool.names) s1)
      (set! pool.last s2))))

(define (main) : i64
  (tl_arena_poison_enable)
  (let
    [home (arena.make)]
    [pool (mk home)]
    (with-arena
      outer
      (for [_ (iterator.range 0 12)]
        (let
          [trash (string.append "TRASH_OUTER_XXXXXXXXXXXXXXXX" "YYYYYYYY")]
          (with-arena
            inner
            (when
              (= (string.string-length (string.append trash "ZZZZ")) 40)
              (store! (&mut pool))
              (store! (&mut pool)))))))
    (let
      [churn (string.append "CHURN_1111111111111111111111111111" "22222222")]
      [n (strings.len (& pool.names))]
      [first (strings.get (& pool.names) 0 "")]
      [last (strings.get (& pool.names) 23 "")]
      (if (and
        (= (string.string-length churn) 42)
        (= n 24)
        (string-eq first "item-payload-0123456789")
        (string-eq last pool.last))
        42
        1))))