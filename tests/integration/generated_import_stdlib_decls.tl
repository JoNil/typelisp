;; Generated imports in the entry module load stdlib modules nothing else
;; imports, and the second emission reuses them. The entry module's own `add`
;; keeps its meaning beside the qualified one.
(defmacro (emit-imports) : Decls
  `(begin
    (import stdlib.checked_size as size)
    (import stdlib.hash as hashing)
    (import stdlib.hash.hash-value)))

(emit-imports)

(emit-imports)

(define (add [left : i64] [right : i64]) : i64
  (- left right))

(define (main) : i64
  (+ (size.add 20 20) (+ (add 3 1) (- (hash-value 9) (hashing.hash-value 9)))))