;; Constructors the other files here reach through an import. `family` generates
;; the same types as a module macro.
(module holders)

(import stdlib.comptime)

(defstruct Named
  (text String)
  (n i64))

(defenum Slot
  (Empty)
  (Full String))

(defmacro (family [T : type]) : Module
  (let
    [module-name : Expr
      (expr-var (comptime.string-append "holders.generated." (type-key T)))]
    `(begin
      (module ,module-name)
      (defstruct Named
        (text ,T)
        (n i64))
      (defenum Slot
        (Empty)
        (Full ,T)))))