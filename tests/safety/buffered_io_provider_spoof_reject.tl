;; `stdlib.io.buffered` reads the handle token as a dotted descendant of
;; `stdlib.io` from the stdlib provider (SPEC 3.5.4). A user file that declares
;; such a name has another provider and stays outside the family.
(module stdlib.io.extra)

(import stdlib.io)

(define (steal-token [file : (& f io.FileHandle)]) : i64
  file.token)

(define (main) : i64
  0)