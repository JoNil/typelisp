;; The enum `Values` has no variant `C`, so `Values.C` is the value that the
;; aliased module declares.
(import star_enums)
(import star_plain as Values)

(defenum Values
  (A i64))

(define (main) : i64
  (match Values.C
    [(star_enums.Plain.C) 1]
    [(star_enums.Plain.T n) (+ n 37)]))