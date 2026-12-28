(import stdlib.io)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

;; Short-circuiting `and` with a panicking RHS does not diverge when the LHS is
;; false, so `bad` afterwards is reachable and must NOT be accepted as static.
(define (launder [bad : String] [flag : bool]) : String
  (when flag (return "static"))
  (let
    [_ : bool (and false (io.panic "never"))]
    bad))

(define (main) : i64
  (let
    [bad : String (string.append "non" "-atomic")]
    (match (texts.create 1)
      [(texts.CreateErr _) 1]
      [(texts.CreateOk ch-owned)
        (with
          ([ch ch-owned texts.release])
          (match (texts.send (& ch) (launder bad false))
            [(texts.SendOk) 42]
            [_ 2]))])))