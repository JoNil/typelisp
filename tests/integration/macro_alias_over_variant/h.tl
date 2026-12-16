;; A macro template's alias-qualified head beats the imported enum variant too.
(import e.*)
(import g as Tok)

(defmacro (call-t) : e.Tok
  `(Tok.T 5))