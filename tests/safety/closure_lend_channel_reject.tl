(import stdlib.arena)
(import stdlib.sync)
(import (sync.channel String) as texts)
(import stdlib.string)

(define (go [h : (&mut p i64)]) : i64
  (let
    [owner : arena.Arena (arena.make-atomic)]
    [w
      (lambda () : (&mut p i64)
        (match (texts.create 1)
          [(texts.CreateErr _) 1]
          [(texts.CreateOk channel-owned)
            (with
              ([channel channel-owned texts.release])
              (let
                [message : String
                  (in-arena owner (string.append "owned" "-message"))]
                (match (texts.send (& channel) message)
                  [(texts.SendOk) 42]
                  [(texts.SendCommittedPoisoned) 42]
                  [(texts.SendErr _ _) 2])))])
        (&mut (deref h)))]
    (let
      [a (w)]
      [b (w)]
      (set! (deref a) 1)
      (set! (deref b) 2)
      (deref a))))

(define (main) : i64
  (let
    [c : i64 7]
    (go (&mut c))))