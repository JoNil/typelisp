;; Shadowed arena owners keep distinct binder identities (#13470): destroying
;; an inner same-named arena or escaping an outer value past an inner arena of
;; the same name stays valid across double/triple shadowing, non-arena shadows,
;; phases, closures, branches, loops, with-escape, and atomic owners.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.thread)

(define (repro-bare-destroy) : i64
  (let
    [s : arena.Arena (arena.make)]
    [v (in-arena s (string.int->string 77))]
    (let
      [s : arena.Arena (arena.make)]
      (begin
        (arena.destroy-safe! s)
        (let
          [n : i64 (string.string-length (& v))]
          n)))))

(define (repro-branded-escape) : i64
  (let
    [s : arena.Arena (arena.make)]
    [v (in-arena s (string.int->string 77))]
    (let
      [w
        (let
          [s (arena.make)]
          v)]
      (string.string-length (& w)))))

(define (triple-shadow) : i64
  (let
    [s : arena.Arena (arena.make)]
    [v0 (in-arena s (string.int->string 11))]
    [r1 : i64
      (let
        [s : arena.Arena (arena.make)]
        [v1 (in-arena s (string.int->string 222))]
        [r2 : i64
          (let
            [s : arena.Arena (arena.make)]
            [v2 (in-arena s (string.int->string 3333))]
            [n2 : i64 (string.string-length (& v2))]
            (begin
              (arena.destroy-safe! s)
              (+
                n2
                (+ (string.string-length (& v1)) (string.string-length (& v0))))))]
        (begin
          (arena.destroy-safe! s)
          (+ r2 (string.string-length (& v0)))))]
    (begin
      (arena.destroy-safe! s)
      r1)))

(define (shadow-with-non-arena) : i64
  (let
    [s : arena.Arena (arena.make)]
    [v (in-arena s (string.int->string 1234))]
    [w
      (let
        [s : i64 10]
        (begin
          (set! s (+ s 5))
          v))]
    (let
      [n : i64 (string.string-length (& w))]
      (begin
        (arena.destroy-safe! s)
        n))))

(define (shadow-non-arena-with-arena) : i64
  (let
    [s : i64 40]
    [n : i64
      (let
        [s : arena.Arena (arena.make)]
        [v (in-arena s (string.int->string 99))]
        [len : i64 (string.string-length (& v))]
        (begin
          (arena.destroy-safe! s)
          len))]
    (+ s n)))

(define (shadow-phase-and-in-arena) : i64
  (let
    [s : arena.Arena (arena.make)]
    [v0 (in-arena s (string.int->string 77))]
    [n : i64
      (in-arena
        s
        (let
          [s : arena.Arena (arena.make)]
          [p (arena.phase s)]
          [v1 (in-arena s (string.int->string 888))]
          [m : i64 (string.string-length (& v1))]
          (begin
            (arena.rewind-safe! p)
            (arena.destroy-safe! s)
            (+ m (string.string-length (& v0))))))]
    (begin
      (arena.destroy-safe! s)
      n)))

(define (shadow-closure-branch-loop [flag : bool]) : i64
  (let
    [s : arena.Arena (arena.make)]
    [v (in-arena s (string.int->string 123))]
    [total : i64 0]
    [i : i64 0]
    (begin
      (while (< i 2)
        (let
          [s : arena.Arena (arena.make)]
          [inner-v (in-arena s (string.int->string i))]
          [base : i64 (string.string-length (& v))]
          [f
            (lambda ([extra : i64]) : i64
              (+ base extra))]
          (begin
            (if flag
              (set! total (+ total (f (string.string-length (& inner-v)))))
              (set! total (+ total (f 0))))
            (arena.destroy-safe! s)
            (set! i (+ i 1)))))
      (let
        [out : i64 (+ total (string.string-length (& v)))]
        (begin
          (arena.destroy-safe! s)
          out)))))

(define (shadow-with-escape) : i64
  (let
    [s : arena.Arena (arena.make)]
    [v0 (in-arena s (string.int->string 12))]
    [n : i64
      (let
        [s : arena.Arena (arena.make)]
        [copied : i64
          (with-escape
            s
            (let
              [tmp (in-arena s (string.int->string 12345))]
              (+ (string.string-length (& tmp)) (string.string-length (& v0)))))]
        (begin
          (arena.destroy-safe! s)
          copied))]
    (begin
      (arena.destroy-safe! s)
      n)))

(define (shadow-atomic-owners) : i64
  (let
    [s : arena.Arena (arena.make-atomic)]
    [v0 (in-arena s (string.int->string 42))]
    [inner-ordinary : i64
      (let
        [s : arena.Arena (arena.make)]
        (begin
          (arena.destroy-safe! s)
          (string.string-length (& v0))))]
    [inner-atomic : i64
      (let
        [s : arena.Arena (arena.make-atomic)]
        [joined : i64
          (match (thread.spawn-string
            (lambda () : String
              (in-arena s (string.int->string 999))))
            [(ThreadStringSpawnErr _) 0]
            [(ThreadStringSpawnOk w)
              (match (thread.join-string w)
                [(ThreadStringJoinOk r) (string.string-length (& r))]
                [(ThreadStringJoinErr _) 0])])]
        (begin
          (arena.destroy-safe! s)
          (+ joined (string.string-length (& v0)))))]
    (begin
      (arena.destroy-safe! s)
      (+ inner-ordinary inner-atomic))))

(define (main) : i64
  (let
    [a : i64 (repro-bare-destroy)]
    [b : i64 (repro-branded-escape)]
    [c : i64 (triple-shadow)]
    [d : i64 (shadow-with-non-arena)]
    [e : i64 (shadow-non-arena-with-arena)]
    [f : i64 (shadow-phase-and-in-arena)]
    [g : i64 (shadow-closure-branch-loop true)]
    [h : i64 (shadow-with-escape)]
    [i : i64 (shadow-atomic-owners)]
    (if (and
      (= a 2)
      (= b 2)
      (= c 11)
      (= d 4)
      (= e 42)
      (= f 5)
      (= g 11)
      (= h 7)
      (= i 7))
      0
      1)))