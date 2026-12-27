(import stdlib.io)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

;; A 0-iteration `spmd-scan` whose body panics does not diverge at runtime, so
;; `bad` afterwards is reachable and must NOT be accepted as static text.
(define (launder [bad : String] [flag : bool]) : String
  (when flag (return "static"))
  (spmd-scan sum ([i : i64 0 0] [p : i64 0]) i (io.panic "never"))
  bad)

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