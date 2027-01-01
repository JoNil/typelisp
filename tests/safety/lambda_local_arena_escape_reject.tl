;; #12873 / #13491: an arena created inside a lambda body (`arena.make`,
;; `arena.make-atomic`, `arena.phase`, or `with-arena`) cannot escape through
;; a reference-carrying lambda result, even via tail expression, explicit
;; `return`, or a `Copy` closure allocated in that local arena.
(import stdlib.arena)

(define (local-arena-make [n : (& y i64)]) : i64
  (let
    [f
      (lambda ([d : (& y i64)]) : (Box (& y i64))
        (let
          [a (arena.make)]
          (in-arena a (box d))))]
    (deref (deref (f n)))))

(define (local-arena-make-return [n : (& y i64)]) : i64
  (let
    [f
      (lambda ([d : (& y i64)]) : (Box (& y i64))
        (return
          (let
            [a (arena.make)]
            (in-arena a (box d)))))]
    (deref (deref (f n)))))

(define (local-arena-make-phase [n : (& y i64)]) : i64
  (let
    [f
      (lambda ([d : (& y i64)]) : (Box (& y i64))
        (let
          [a (arena.make)]
          [_p (arena.phase a)]
          (in-arena a (box d))))]
    (deref (deref (f n)))))

(define (local-arena-make-atomic [n : (& y i64)]) : i64
  (let
    [f
      (lambda ([d : (& y i64)]) : (Box (& y i64))
        (let
          [a (arena.make-atomic)]
          (in-arena a (box d))))]
    (deref (deref (f n)))))

(define (local-arena-make-closure [n : (& y i64)]) : i64
  (let
    [k : i64 1]
    [f
      (lambda () : (-> (& y i64) i64)
        (let
          [a (arena.make)]
          (in-arena
            a
            (lambda ([d : (& y i64)]) : i64
              (+ (deref d) k)))))]
    ((f) n)))

(define (local-with-arena [n : (& y i64)]) : i64
  (let
    [f
      (lambda ([d : (& y i64)]) : (Box (& y i64))
        (with-arena a (box d)))]
    (deref (deref (f n)))))

(define (local-with-arena-return [n : (& y i64)]) : i64
  (let
    [f
      (lambda ([d : (& y i64)]) : (Box (& y i64))
        (with-arena a (return (box d))))]
    (deref (deref (f n)))))

(define (main) : i64
  (let
    [x : i64 7]
    (+
      (local-arena-make (& x))
      (+
        (local-arena-make-return (& x))
        (+
          (local-arena-make-phase (& x))
          (+
            (local-arena-make-atomic (& x))
            (+
              (local-arena-make-closure (& x))
              (+ (local-with-arena (& x)) (local-with-arena-return (& x))))))))))