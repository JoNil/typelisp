;; Local dotted struct-field calls hide helper aliases from abstract type checks,
;; while hygienic locals do not shadow unquoted caller calls or canonical module paths.
(import stdlib.comptime as ct)
(import stdlib.string)

(defstruct Pair
  (a i64)
  (b i64))

(defstruct FakeCt
  (struct-field-count (-> Expr i64)))

(defmacro (fields-let [T : type (:kind struct enum)]) : i64
  (let
    [ct : FakeCt
      (FakeCt
        (lambda ([_ignored : Expr]) : i64
          0))]
    (expr-int (ct.struct-field-count T))))

(defmacro (fields-lambda [T : type (:kind struct enum)]) : i64
  (let
    [run : (-> FakeCt i64)
      (lambda ([ct : FakeCt]) : i64
        (ct.struct-field-count T))]
    (expr-int
      (run
        (FakeCt
          (lambda ([_ignored : Expr]) : i64
            0))))))

(defmacro (with-hygienic-string [body : Expr]) : Decls
  `(defmacro (use-unquoted) : i64
    (let
      [string : i64 5]
      (expr-int (string-length ,body)))))

(with-hygienic-string (string.append "abcd" "ef"))

(defmacro (canonical-not-shadowed) : i64
  (let
    [string : i64 5]
    (ct.expr-int (+ string (string-length (stdlib.string.append "ab" "cd"))))))

(define (main) : i64
  (+ 27 (+ (use-unquoted) (canonical-not-shadowed))))