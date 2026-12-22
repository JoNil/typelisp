(module stdlib.thread)

(import stdlib.comptime)

(defmacro (handle [T : type]) : Module
  `(begin
    (module stdlib.thread.generated.i64)
    (defenum SpawnResult
      (Done i64))
    (define (spawn [task : (-> i64)]) : SpawnResult
      (Done (task)))))