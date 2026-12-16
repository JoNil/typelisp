;; A template's non-head alias-qualified name stays the imported variant even
;; when the aliased module exports a same-named macro.
(import e.*)
(import gc as Tok)

(defmacro (nonhead-val) : i64
  `(val Tok.C))

(defmacro (nonhead-match) : i64
  `(match Tok.C
    [(C) 100]
    [(T n) n]))