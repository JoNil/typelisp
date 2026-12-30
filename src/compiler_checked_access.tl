;; Proof that a memory access stays in bounds.
;;
;; A `CheckedAccess` says which elements of which array an access touches, in which
;; lanes, and why they are in bounds. An access helper takes the address, the lanes
;; and the mask from it alone, so it cannot emit an access nothing has checked. Only
;; this module can make one: the fields are opaque one by one, because lowering
;; passes the value on, which an opaque struct would not allow.
;;
;; The module makes every element index itself, so an access is always at the offset
;; its guard is asked about. What it takes on trust from compiler_lower.tl:
;; - `guarded-arrays-add!`, `guarded-arrays-add-at!`, `guarded-arrays-add-one!` and
;;   `check-gang!`: the caller has emitted the comparison that they record, and it
;;   dominates every access made from the result.
;; - `guarded-arrays-empty`: the gang is LANES consecutive indexes from INDEX.
;; - `guarded-arrays-tail`: MASK is the tail mask of that index and the guard's end.
;; - `guard-access` and `check-gang!`: DATA is the element pointer that belongs to the
;;   length compared, so nothing may replace the array between guard and access. In a
;;   masked tail, `gang-data!` of compiler_spmd_vectorize.tl reads it from the slice
;;   again.
;;   `lower-spmd-log-accesses!` / `lower-spmd-log-call!` sends loops with effectful
;;   calls to scalar order (#12959), so no gang body can replace an array.
;; - `guard-access` under a tail guard: ACTIVE is a part of the tail mask. It starts as
;;   that mask in `lower-avx512-masked-map-body`, and only `lower-mctx-with-mask`
;;   changes it: `lower-masked-active-intersect` (`if`), `lower-masked-split-active-mask`
;;   (`match`) and `lower-avx512-masked-while` narrow it with `And`, and a 64-bit piece
;;   (`lower-avx512-masked-i64-piece-bool-expr`) reads its own lanes of it.
;; - Whoever calls a raw load or store helper (`lower-emit-predicated-load-data` and
;;   the like) with an address of its own, as unmasked bodies do, and
;;   `lower-avx2-masked-enum-source`, which passes on an element's address.
;; Do not add callers of these without cause.
(import compiler_ir_types as ir)

(defstruct CheckedAccess
  ;; The element pointer of the array or slice that was checked.
  (data ir.CompilerIrValue (:opaque))
  ;; The element index of lane 0, the one value that was checked.
  (first ir.CompilerIrValue (:opaque))
  (lanes i64 (:opaque))
  ;; The lanes that access memory, or `No` for all of them.
  (active ir.CompilerIrMaybeValue (:opaque))
  (elem-size i64 (:opaque)))

(defenum MaybeCheckedAccess
  (No)
  (Some CheckedAccess))

;; One array of a guard: element `gang index + SHIFT + offset + lane` of BASE is in
;; bounds for every offset in `LOW..=OFFSET`. SHIFT is a variable that is the same in
;; every lane, or -1 for none. With an index in ONE, only that element is in bounds, and
;; the rest says nothing. PARENT is the address of the entry before this one, or 0.
;; An entry never changes, so guards can share it.
(defstruct GuardEntry
  (base ir.CompilerIrValue)
  (one ir.CompilerIrMaybeValue)
  (shift i64)
  (low i64)
  (offset i64)
  (parent u64))

;; A gang of `lanes` whose lane 0 is variable `index`, and the arrays that a guard
;; holds in bounds for it. With a `tail` mask that is so only in its lanes. A copy
;; shares the entries, which are the address of the last one.
(defstruct GuardedArrays
  (index i64 (:opaque))
  (lanes i64 (:opaque))
  (tail ir.CompilerIrMaybeValue (:opaque))
  (entries u64 (:opaque)))

;; Element `gang index + shift + offset` of an array, computed in variable `first`.
(defstruct GangElement
  (guards GuardedArrays (:opaque))
  (shift i64 (:opaque))
  (offset i64 (:opaque))
  (first i64 (:opaque)))

(define (guard-entry-address [entry : (Box GuardEntry)]) : u64
  (unsafe
    (cast (ptr-read (ptr-cast (ptr-addr-of entry) : (Ptr i64))) : u64)))

(define (guard-entry-at [address : u64]) : GuardEntry
  (unsafe
    (ptr-read (int->ptr address : (Ptr GuardEntry)))))

;; No array: every access of the gang needs its own check.
(define (guarded-arrays-empty [index : i64] [lanes : i64]) : GuardedArrays
  (GuardedArrays index lanes (No) 0))

;; Record that the guard being emitted compares the gang at OFFSET with BASE's length.
(define (guarded-arrays-add!
  [guards : (&mut GuardedArrays)]
  [base : ir.CompilerIrValue]
  [offset : i64]) : unit
  (set!
    guards.entries
    (guard-entry-address
      (box (GuardEntry base (No) -1 0 offset guards.entries)))))

;; Record that the guard being emitted holds the gang at SHIFT + OFFSET, and only
;; there, between 0 and BASE's length.
(define (guarded-arrays-add-at!
  [guards : (&mut GuardedArrays)]
  [base : ir.CompilerIrValue]
  [shift : i64]
  [offset : i64]) : unit
  (set!
    guards.entries
    (guard-entry-address
      (box (GuardEntry base (No) shift offset offset guards.entries)))))

;; Record that the guard being emitted holds element INDEX, the same in every lane,
;; between 0 and BASE's length.
(define (guarded-arrays-add-one!
  [guards : (&mut GuardedArrays)]
  [base : ir.CompilerIrValue]
  [index : ir.CompilerIrValue]) : unit
  (set!
    guards.entries
    (guard-entry-address
      (box (GuardEntry base (Some index) -1 0 -1 guards.entries)))))

;; GUARDS for a gang that runs only the lanes of MASK.
(define (guarded-arrays-tail
  [guards : GuardedArrays]
  [mask : ir.CompilerIrValue]) : GuardedArrays
  (GuardedArrays guards.index guards.lanes (Some mask) guards.entries))

(define (gang-index [guards : (& GuardedArrays)]) : i64
  guards.index)

(define (gang-lanes [guards : (& GuardedArrays)]) : i64
  guards.lanes)

;; The mask the gang of GUARDS runs under, or `No` for all of its lanes.
(define (gang-active [guards : (& GuardedArrays)]) : ir.CompilerIrMaybeValue
  (deref (& guards.tail)))

;; The element at OFFSET from the gang of GUARDS. Its index is pushed to INSTRS, but
;; at 0 it is the gang's own.
(define (gang-element!
  [guards : (& GuardedArrays)]
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]
  [offset : i64]) : GangElement
  (let
    [first : i64 guards.index]
    (when
      (!= offset 0)
      (set! first (deref next-var))
      (set! (deref next-var) (+ first 1))
      (ir.compiler-ir-instr-builder-push!
        instrs
        (ir.ir-binop first (Add) (Var guards.index) (I64 offset) (I64))))
    (GangElement (deref guards) -1 offset first)))

;; The element at SHIFT + OFFSET from the gang of GUARDS.
(define (gang-element-at!
  [guards : (& GuardedArrays)]
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]
  [shift : i64]
  [offset : i64]) : GangElement
  (when (< shift 0) (return (gang-element! guards instrs next-var offset)))
  (let
    [first : i64 (deref next-var)]
    (set! (deref next-var) (+ first 1))
    (ir.compiler-ir-instr-builder-push!
      instrs
      (ir.ir-binop first (Add) (Var guards.index) (Var shift) (I64)))
    (when
      (!= offset 0)
      (ir.compiler-ir-instr-builder-push!
        instrs
        (ir.ir-binop (+ first 1) (Add) (Var first) (I64 offset) (I64)))
      (set! first (+ first 1))
      (set! (deref next-var) (+ first 1)))
    (GangElement (deref guards) shift offset first)))

(define (element-first [element : (& GangElement)]) : ir.CompilerIrValue
  (Var element.first))

;; The LANES lanes of a gang from FIRST on, as a gang of their own. Lanes outside the
;; gang are not covered. A part of a tail still needs a mask.
(define (guarded-arrays-part [first : (& GangElement)] [lanes : i64]) : GuardedArrays
  (let
    [whole (& first.guards)]
    (if (or
      (>= first.shift 0)
      (< first.offset 0)
      (< lanes 1)
      (> lanes (- whole.lanes first.offset)))
      (guarded-arrays-empty first.first lanes)
      (GuardedArrays first.first lanes (deref (& whole.tail)) whole.entries))))

(define (mask-allowed?
  [guards : (& GuardedArrays)]
  [active : (& ir.CompilerIrMaybeValue)]) : bool
  (match (& guards.tail)
    [(No) true]
    [(Some _)
      (match active
        [(No) false]
        [(Some _) true])]))

;; Lowering names every array by a variable. Any other base matches nothing here, so
;; its access gets its own check.
(define (same-base?
  [left : (& ir.CompilerIrValue)]
  [right : (& ir.CompilerIrValue)]) : bool
  (match left
    [(Var a)
      (match right
        [(Var b) (= a b)]
        [_ false])]
    [_ false]))

;; Whether LEFT and RIGHT are one variable or one literal.
(define (same-index?
  [left : (& ir.CompilerIrValue)]
  [right : (& ir.CompilerIrValue)]) : bool
  (match left
    [(I64 a)
      (match right
        [(I64 b) (= a b)]
        [_ false])]
    [_ (same-base? left right)]))

;; The access of the gang at ELEMENT of BASE, or `No` if the gang's guard does not
;; cover it.
(define (guard-access
  [element : (& GangElement)]
  [base : ir.CompilerIrValue]
  [data : ir.CompilerIrValue]
  [active : ir.CompilerIrMaybeValue]
  [elem-size : i64]) : MaybeCheckedAccess
  (let
    [address : u64
      (if (mask-allowed? (& element.guards) (& active))
        element.guards.entries
        0)]
    (while (!= address 0)
      (let
        [entry : GuardEntry (guard-entry-at address)]
        (when
          (and
            (match (& entry.one)
              [(No) true]
              [(Some _) false])
            (= element.shift entry.shift)
            (>= element.offset entry.low)
            (<= element.offset entry.offset)
            (same-base? (& base) (& entry.base)))
          (return
            (Some
              (CheckedAccess
                data
                (element-first element)
                element.guards.lanes
                active
                elem-size))))
        (set! address entry.parent)))
    (No)))

;; The access of element INDEX of BASE for all lanes at once, or `No` if the guard does
;; not cover it.
(define (guard-access-one
  [guards : (& GuardedArrays)]
  [base : ir.CompilerIrValue]
  [data : ir.CompilerIrValue]
  [index : ir.CompilerIrValue]
  [elem-size : i64]) : MaybeCheckedAccess
  (let
    [address : u64 guards.entries]
    (while (!= address 0)
      (let
        [entry : GuardEntry (guard-entry-at address)]
        (when
          (and
            (same-base? (& base) (& entry.base))
            (match (& entry.one)
              [(Some one) (same-index? (& index) one)]
              [(No) false]))
          (return (Some (CheckedAccess data index 1 (No) elem-size))))
        (set! address entry.parent)))
    (No)))

;; The access of the gang at ELEMENT of the array at DATA, whose active lanes the
;; caller has just checked.
(define (check-gang!
  [element : (& GangElement)]
  [data : ir.CompilerIrValue]
  [active : ir.CompilerIrMaybeValue]
  [elem-size : i64]) : CheckedAccess
  (CheckedAccess
    data
    (element-first element)
    element.guards.lanes
    active
    elem-size))

(define (access-data [access : (& access CheckedAccess)]) : (&
    access
    ir.CompilerIrValue)
  (& access.data))

(define (access-first [access : (& access CheckedAccess)]) : (&
    access
    ir.CompilerIrValue)
  (& access.first))

(define (access-lanes [access : (& CheckedAccess)]) : i64
  access.lanes)

(define (access-active [access : (& access CheckedAccess)]) : (&
    access
    ir.CompilerIrMaybeValue)
  (& access.active))

(define (access-elem-size [access : (& CheckedAccess)]) : i64
  access.elem-size)