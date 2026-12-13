;; Members of a module are called qualified, so its alias may be any name.
(import reserved_form_name_lib as neg)

(define (main) : i64
  (+ (neg.sub-ten 52) (neg.replace! 20 (neg.twice 4))))