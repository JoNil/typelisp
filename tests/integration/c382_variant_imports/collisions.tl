;; #12263: the match scrutinees use the selected bindings. The annotated
;; initializers use Choice's own variants (SPEC 3.5.1). All four have type Choice.
(import c382_variant_defs.Second as First)
(import c382_variant_defs.Right as Left)
(import c382_variant_defs.Choice)

(define (main) : i64
  (let
    [p : Choice (First 10)]
    [n : Choice Left]
    (+
      (match (First 20)
        [(Second x) x]
        [_ 0])
      (match Left
        [(Right) 5]
        [_ 0])
      (match p
        [(First x) x]
        [_ 0])
      (match n
        [(Left) 7]
        [_ 0]))))