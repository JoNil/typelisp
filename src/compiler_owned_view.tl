;; compiler_owned_view.tl - Internal shallow views for the by-value ownership cutover.
;;
;; Ordinary TypeLisp value parameters own their arguments. Compiler subsystems
;; often keep arena-backed aggregate owners while passing read-only views through
;; existing by-value helper APIs; these macros make that representation-level
;; read explicit without performing a deep clone. They are migration scaffolding:
;; public APIs should still use `&`/`&mut` when a checked borrow is part of their
;; contract.
(import stdlib.comptime)
(import stdlib.string)
(import compiler_abort as abort)

;; A non-reference operand is a Copy part already bound by value through a
;; shared reference (SPEC section 5.13); its copy is its own view.
;;
;; The reference is stored in a one-element array cell and read back through
;; the cell's data pointer. The cell holds the referent's address.
(defmacro (compiler-owned-reference-shared-view [reference : Expr]) : Expr
  (let
    [reference-ty : comptime.Expr (comptime.expr-type reference)]
    [reference-kind : String (type-kind reference-ty)]
    (if (if (string.eq reference-kind "ref")
      false
      (if (string.eq reference-kind "mut-ref")
        false
        true))
      reference
      (let
        [value-ty : comptime.Expr
          (comptime.reference-element-type reference-ty)]
        (if (string.eq (type-kind value-ty) "str")
          `(let
            [shared-ref ,reference]
            (unsafe
              (string-from-bytes
                (string-data shared-ref)
                (string.string-length shared-ref))))
          `(unsafe
            (ptr-read
              (ptr-read
                (ptr-cast
                  (__tl_array-data (array ,reference))
                  : (Ptr (Ptr ,value-ty)))))))))))

(defmacro (compiler-owned-shared-view [place : Expr]) : Expr
  `(unsafe
    (ptr-read (ptr-addr-of ,place))))

;; An explicit write into a dynamic-array cell reached through a shared
;; reference: caches and memo cells inside shared compiler state are interior-
;; mutable. The store is bounds-checked; the aliasing is the caller's contract
;; (safe code cannot write through `&` otherwise). Only for `__tl_dyn-array`
;; cells, whose storage is reached through the reference. The match pattern
;; binds the reference without a generated `let` binding, which macro expansion
;; would precheck before an elided signature lifetime is visible.
(defmacro (compiler-owned-cell-set!
  [cells : Expr]
  [index : Expr]
  [value : Expr]) : Expr
  `(match (& ,cells)
    [cell-ref
      (let
        [cell-index : i64 ,index]
        (unsafe
          (when
            (or (< cell-index 0) (>= cell-index (array-length cell-ref)))
            (abort.compiler-abort "array index out of bounds in cell set\n"))
          (ptr-write!
            (ptr-offset (__tl_array-data (deref cell-ref)) cell-index)
            ,value)))]))

(defmacro (compiler-owned-array-element-shared-view
  [items : Expr]
  [index : Expr]) : Expr
  `(unsafe
    (ptr-read (ptr-offset (__tl_array-data ,items) ,index))))

;; A representation copy of `items[index]`, read in place: the index is checked
;; against the array length (aborting like an out-of-bounds `array-ref`), then
;; the element is read bitwise, so the array keeps owning it. `items` is an
;; array place or a reference to one; an array place is evaluated twice. A
;; reference is bound by a match pattern, like `compiler-owned-cell-set!`.
(defmacro (compiler-owned-element-view [items : Expr] [index : Expr]) : Expr
  (let
    [items-kind : String (type-kind (comptime.expr-type items))]
    (if (if (string.eq items-kind "ref")
      true
      (string.eq items-kind "mut-ref"))
      (let
        [view : Expr
          (if (string.eq items-kind "ref")
            items
            `(& (deref ,items)))]
        `(let
          [element-index : i64 ,index]
          (match ,view
            [element-items
              (unsafe
                (when
                  (or
                    (< element-index 0)
                    (>= element-index (array-length element-items)))
                  (abort.compiler-abort
                    "array index out of bounds in element view\n"))
                (ptr-read
                  (ptr-offset
                    (__tl_array-data (deref element-items))
                    element-index)))])))
      ;; An array place (possibly a field reached through a shared reference)
      ;; is only read in place, its length and then one element: it is never
      ;; moved out.
      `(let
        [element-index : i64 ,index]
        (unsafe
          (when
            (or (< element-index 0) (>= element-index (array-length ,items)))
            (abort.compiler-abort "array index out of bounds in element view\n"))
          (ptr-read (ptr-offset (__tl_array-data ,items) element-index)))))))