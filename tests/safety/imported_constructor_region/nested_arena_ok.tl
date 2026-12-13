;; #11675: inside a nested arena an imported constructor may hold the outer
;; arena's value, as a local constructor may.
(import stdlib.arena)
(import stdlib.string)
(import holders as h)

(define (main) : i64
  (with-arena
    outer
    (let
      [text (string.append "x" "y")]
      [other (string.append "a" "b")]
      (with-arena
        inner
        (let
          [named (h.Named text 2)]
          (+
            (+ named.n (string.string-length named.text))
            (match (h.Slot.Full other)
              [(h.Slot.Full held) (string.string-length held)]
              [_ 0])))))))