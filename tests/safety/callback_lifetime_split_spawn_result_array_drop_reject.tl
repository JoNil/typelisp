(import stdlib.arena)
(import stdlib.thread)
(import stdlib.time)
(import (thread.handle i64) as ti)

(defstruct Big
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(define (main) : i64
  (let
    [a1 (arena.make-atomic)]
    [s (in-arena a1 (box (Big 11 22 33 44)))]
    [g0
      (lambda ([_x : (in a1 (Box Big))]) : ti.SpawnResult
        (ti.I64SpawnErr "none"))]
    [f
      (lambda ([x : (in a1 (Box Big))]) : ti.SpawnResult
        (ti.spawn
          (lambda () : i64
            (let
              [_ (time.sleep-ms 50)]
              (+ (deref x).a (deref x).d)))))]
    [arr (array g0 f)]
    [h ((array-ref arr 1) s)]
    (arena.destroy-safe! a1)
    (match h
      [(ti.I64SpawnOk w) (ti.join-value-or (ti.join w) -1)]
      [(ti.I64SpawnErr _) -1])))