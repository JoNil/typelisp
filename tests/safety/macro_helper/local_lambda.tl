;; A local function hides a helper from the check of a constrained type operand.
(defstruct Pair
  (a i64)
  (b i64))

(defmacro (fields [T : type (:kind struct enum)]) : i64
  (let
    [struct-field-count : (-> Expr i64)
      (lambda ([_ignored : Expr]) : i64
        0)]
    (expr-int (struct-field-count T))))

(define (main) : i64
  42)