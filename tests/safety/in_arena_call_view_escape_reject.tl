(import stdlib.arena)
(import stdlib.string)

(defstruct View
  (:lifetimes t)
  (text (& t str)))

(define (choose
  [scratch : (& s (arena.Arena owner))]
  [kept : (& k str)]
  [_unused : (& t str)]) : (in owner (View k))
  (in-arena scratch (View kept)))

(define (caller [scratch : (& s (arena.Arena owner))] [arg : (& a str)]) : i64
  (in-arena
    scratch
    (let
      [out
        (let
          [local-s : (in owner String) (in-arena scratch (string.copy "abc"))]
          (choose scratch (& local-s) arg))]
      (string.string-length out.text))))

(define (main) : i64
  (let
    [owner (arena.make)]
    [result (caller (& owner) "42")]
    (arena.destroy-safe! owner)
    (+ result 40)))