(import stdlib.io)
(import stdlib.format)

(define (reject-piece [_context : i64] [_text : String]) : i64
  77)

(define (main) : i64
  (with-arena
    scratch
    (let
      ;; lint-allow: unused-variable -- used by the format capture.
      [x : bool true]
      (io.println
        "{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}{x}")
      (io.println "{0:x}/{0:X}/{0:o}/{0:b}/{0:04x}" 42)
      (if (=
        (format.format-rendered-display-length
          4
          false
          (format.FormatOptions (cast 32 : char) 0 0 false false 0 true 3))
        3)
        (match (format.format-write-callback-dispatch
          "{:x}"
          (operands 42)
          0
          reject-piece
          0)
          [(format.FormatErr status) status]
          [_ 1])
        2))))