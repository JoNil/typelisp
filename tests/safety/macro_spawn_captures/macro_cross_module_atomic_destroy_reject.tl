(import macro_arena_provider as p)

(define (main) : i64
  (p.spawn-cross-module-atomic-destroy-early))