;; Only imports the values spelled like the variants of `star_enums`' enums, so
;; `Alias.C` means the variant where an enum of the alias's name has one.
(import star_plain.*)
(import star_owned.*)

(define (width) : i64
  3)