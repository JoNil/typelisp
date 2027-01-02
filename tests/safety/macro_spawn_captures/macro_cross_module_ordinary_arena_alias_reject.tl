(import macro_arena_provider as p)

(define (main) : i64
  (p.cross-module-ordinary-alias-uaf))