(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

;; A break inside a nested `foreach` bound expression exits the enclosing
;; `while true`, making `bad` reachable: must NOT be accepted as static text.
(define (launder [bad : String] [flag : bool]) : String
  (when flag (return "static"))
  (while true
    (foreach
      ([i
          : i64
          0
          (begin
            (break)
            1)])
      unit))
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