;; Destroying an inner shadowed atomic arena while its spawned worker is still
;; unjoined stays rejected (#13470).
(import stdlib.arena)
(import stdlib.string)
(import stdlib.thread)

(define (main) : i64
  (let
    [s : arena.Arena (arena.make-atomic)]
    [_v0 (in-arena s (string.int->string 1))]
    (let
      [s : arena.Arena (arena.make-atomic)]
      (match (thread.spawn-string
        (lambda () : String
          (in-arena s (string.int->string 2))))
        [(ThreadStringSpawnErr _) 0]
        [(ThreadStringSpawnOk w)
          (begin
            (arena.destroy-safe! s)
            (match (thread.join-string w)
              [(ThreadStringJoinOk r) (string.string-length (& r))]
              [(ThreadStringJoinErr _) 0]))]))))