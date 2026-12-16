(import e)

;; lint-allow: function-name-case -- spells a variant
(defmacro (T [x : i64]) : e.Tok
  `(e.Tok.T (+ ,x 7)))