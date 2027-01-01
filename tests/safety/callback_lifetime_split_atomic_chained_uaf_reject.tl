(import stdlib.arena)
(import stdlib.thread)
(import stdlib.time)
(import (thread.handle i64) as ti)

(defstruct Big
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(define (erase [f : (-> (in b (Box Big)) (Box Big))] [v : (in b (Box Big))]) : (Box
    Big)
  (f v))

(define (call-spawn [f : (-> (Box Big) ti.SpawnResult)] [v : (Box Big)]) : ti.SpawnResult
  (f v))

(define (main) : i64
  (let
    [a1 (arena.make-atomic)]
    [a2 (arena.make-atomic)]
    [b1 (in-arena a1 (box (Big 11 22 33 44)))]
    [f1
      (lambda ([v : (in a1 (Box Big))]) : (in a1 (Box Big))
        v)]
    [u (erase f1 b1)]
    [f2
      (lambda ([v : (in a2 (Box Big))]) : ti.SpawnResult
        (ti.spawn
          (lambda () : i64
            (let
              [_ (time.sleep-ms 50)]
              (+ (deref v).a (deref v).d)))))]
    [h (call-spawn f2 u)]
    (arena.destroy-safe! a1)
    (match h
      [(ti.I64SpawnOk w) (ti.join-value-or (ti.join w) -1)]
      [(ti.I64SpawnErr _) -1])))