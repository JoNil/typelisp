(import stdlib.arena)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

(defenum BadResult
  (Ok i64)
  (Err String))

;; Propagates an Err(String) from a parameter whose backing storage lives in a
;; non-atomic arena.
(define (propagate-err [r : BadResult]) : BadResult
  (let
    [n : i64 (try r)]
    (Ok (+ n 1))))

(define (main) : i64
  (let
    [owner : arena.Arena (arena.make-atomic)]
    [bad : BadResult (Err (string.append "default" "-arena"))]
    (match (texts.create 1)
      [(texts.CreateErr _) 1]
      [(texts.CreateOk ch-owned)
        (with
          ([ch ch-owned texts.release])
          (match (in-arena owner (propagate-err bad))
            [(Ok _) 1]
            [(Err e)
              (match (texts.send (& ch) e)
                [(texts.SendOk) 42]
                [_ 2])]))])))