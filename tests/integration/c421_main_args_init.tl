;; `main` reads its arguments after the initializer of `label` ran: that call
;; may overwrite the registers they came in.
(import stdlib.string)

(define label : String
  (string.concat "ab" "c"))

(define (main [argc : i64] [argv : (Ptr u8)]) : i64
  (+
    (* 10 argc)
    (string.string-length (& label))
    (if (=
      (unsafe
        (ptr->int argv))
      0)
      100
      0)))