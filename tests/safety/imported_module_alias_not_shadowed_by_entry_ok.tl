;; #11194: an entry-module top-level `define` never shadows an imported
;; module's import alias, while a local `let` does. A `define` beside the alias
;; gives its fields where the module has no item of that name.
(import imported_module_alias_not_shadowed_by_entry_dep as dep)
(import stdlib.time as local-alias)

(defstruct SameModuleBox
  (own-ms i64)
  (monotonic-ms i64))

(define clock : i64
  7)
(define local-alias : SameModuleBox
  (SameModuleBox 15 -1))

;; The module's function; the field of that name is -1, and no function.
(define (module-item-ok?) : bool
  (match (local-alias.monotonic-ms)
    [(local-alias.OkTimeMs ms) (>= ms 0)]
    [(local-alias.ErrTimeMs _) false]))

(define (main) : i64
  (unless (dep.monotonic-ok?) (return 1))
  (unless (module-item-ok?) (return 2))
  (+ (+ clock (dep.local-let-shadow)) local-alias.own-ms))