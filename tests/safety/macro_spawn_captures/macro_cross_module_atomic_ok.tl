(import macro_arena_provider as p)

(define (main) : i64
  (+ 22 (+ (p.spawn-cross-module-atomic-ok) (p.cross-module-ordinary-alias-ok))))