;; The template module declares its own `Tok`; at a call head the alias's macro
;; still wins (SPEC macro-namespace-first).
(import e)
(import g as Tok)

(defenum Tok
  (C)
  (T i64))

(defmacro (call-t-local) : e.Tok
  `(Tok.T 5))