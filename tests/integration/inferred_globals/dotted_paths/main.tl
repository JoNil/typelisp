;; Inferred globals reading a dotted module path, its short name, an alias, and
;; a struct field projected through a dotted module path (#12280).
(import sub.dep)
(import sub.dep as d)

(define by-full
  sub.dep.v)
(define by-short
  dep.v)
(define by-alias
  d.v)
(define by-field
  sub.dep.p.x)
(define by-short-field
  dep.p.x)
(define by-alias-field
  d.p.x)

(define (main) : i64
  (+
    (+ (+ by-full by-short) (+ by-alias by-field))
    (+ by-short-field by-alias-field)))