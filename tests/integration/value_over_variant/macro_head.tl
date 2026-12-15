;; `T` is also a macro, so `(nest.Grade.T ...)` in its template must not be looked
;; up as a call of it.
(import nest)

;; lint-allow: function-name-case -- spells a variant
(defmacro (T [n : i64]) : nest.Grade
  `(nest.Grade.T (+ ,n 37)))