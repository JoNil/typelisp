(import stdlib.arena)
(import stdlib.thread)
(import (thread.handle i64) as ti)

(defstruct Big
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(defstruct Runner
  (:lifetimes b)
  (f (-> (in b (Box Big)) i64)))

(define (main) : i64
  (let
    [a1 (arena.make)]
    [a2 (arena.make-atomic)]
    [f
      (lambda ([x : (in a2 (Box Big))]) : i64
        (match (ti.spawn
          (lambda () : i64
            (+ (deref x).a (deref x).d)))
          [(ti.I64SpawnOk w) (ti.join-value-or (ti.join w) -1)]
          [(ti.I64SpawnErr _) -1]))]
    [r2 : (Runner a2) (Runner f)]
    [r1 : (Runner a1) r2]
    (r1.f (in-arena a1 (box (Big 11 22 33 44))))))