;; Proof that a memory access stays in bounds.
;;
;; A `CheckedAccess` says which elements of which array an access touches, in which
;; lanes, and why they are in bounds. An access helper takes the address, the lanes
;; and the mask from it alone, so it cannot emit an access nothing has checked. Only
;; this module can make one: the fields are opaque one by one, because lowering
;; passes the value on, which an opaque struct would not allow.
;;
;; The module makes every element index itself, so an access is always at the offset
;; its guard is asked about. What it takes on trust:
;; - `guarded-arrays-add!` and `check-gang!`: the caller has emitted the comparison
;;   that they record.
;; - `guard-access` and `check-gang!`: DATA is the element pointer that belongs to the
;;   recorded length of BASE.
;; - `guard-access` under a tail guard: ACTIVE is a part of the tail mask. In
;;   compiler_lower.tl, `lower-avx512-masked-map-body` starts a body with the mask of
;;   its guard, and only `lower-mctx-with-mask` changes it. Its callers narrow the mask
;;   they have with `And`: `lower-masked-active-intersect` for `if`,
;;   `lower-masked-split-active-mask` for `match`, and `lower-avx512-masked-while`. A
;;   64-bit piece (`lower-avx512-masked-i64-piece-bool-expr`) reads its own lanes of
;;   the mask it has.
;; Do not add callers of these without cause.
(import compiler_ir_types as ir)

(defenum AccessFact
  ;; Each lane active in the access's mask passed its own check.
  (CheckedLanes)
  ;; This entry of a `GuardedArrays` covers the access.
  (Guarded i64))

(defstruct CheckedAccess
  ;; The array or slice that was checked.
  (base ir.CompilerIrValue (:opaque))
  ;; Its element pointer, which belongs to `length`.
  (data ir.CompilerIrValue (:opaque))
  ;; The element index of lane 0, the one value that was checked.
  (first ir.CompilerIrValue (:opaque))
  (lanes i64 (:opaque))
  ;; The lanes that access memory, or `No` for all of them.
  (active ir.CompilerIrMaybeValue (:opaque))
  (length ir.CompilerIrValue (:opaque))
  (elem-size i64 (:opaque))
  (fact AccessFact (:opaque)))

(defenum MaybeCheckedAccess
  (No)
  (Some CheckedAccess))

;; One array of a guard: element `gang index + offset + lane` of BASE is below LENGTH
;; for every offset in `0..=OFFSET`. PARENT is the address of the entry before this
;; one, or 0. An entry never changes, so guards can share it.
(defstruct GuardEntry
  (base ir.CompilerIrValue)
  (offset i64)
  (length ir.CompilerIrValue)
  (number i64)
  (parent u64))

;; A gang of `lanes` whose lane 0 is variable `index`, and the arrays that a guard
;; holds in bounds for it. With a `tail` mask that is so only in its lanes. A copy
;; shares the entries, which are the address of the last one.
(defstruct GuardedArrays
  (index i64 (:opaque))
  (lanes i64 (:opaque))
  (tail ir.CompilerIrMaybeValue (:opaque))
  (entries u64 (:opaque)))

;; Element `gang index + offset` of an array, computed in `first`.
(defstruct GangElement
  (guards GuardedArrays (:opaque))
  (offset i64 (:opaque))
  (first ir.CompilerIrValue (:opaque)))

(define (guard-entry-address [entry : (Box GuardEntry)]) : u64
  (unsafe
    (cast (ptr-read (ptr-cast (ptr-addr-of entry) : (Ptr i64))) : u64)))

(define (guard-entry-at [address : u64]) : GuardEntry
  (unsafe
    (ptr-read (int->ptr address : (Ptr GuardEntry)))))

;; No array: every access of the gang needs its own check.
(define (guarded-arrays-empty [index : i64] [lanes : i64]) : GuardedArrays
  (GuardedArrays index lanes (No) 0))

;; Record that the guard being emitted compares the gang at OFFSET of BASE with LENGTH.
(define (guarded-arrays-add!
  [guards : (&mut GuardedArrays)]
  [base : ir.CompilerIrValue]
  [offset : i64]
  [length : ir.CompilerIrValue]) : unit
  (let
    [number : i64
      (if (= guards.entries 0)
        0
        (+ (guard-entry-at guards.entries).number 1))]
    (set!
      guards.entries
      (guard-entry-address
        (box (GuardEntry base offset length number guards.entries))))))

;; GUARDS for a gang that runs only the lanes of MASK.
(define (guarded-arrays-tail
  [guards : GuardedArrays]
  [mask : ir.CompilerIrValue]) : GuardedArrays
  (GuardedArrays guards.index guards.lanes (Some mask) guards.entries))

(define (gang-index [guards : (& GuardedArrays)]) : i64
  guards.index)

;; The mask the gang of GUARDS runs under, or `No` for all of its lanes.
(define (gang-active [guards : (& GuardedArrays)]) : ir.CompilerIrMaybeValue
  (deref (& guards.tail)))

;; Variable `index + OFFSET`, pushed to INSTRS, or `index` itself at 0.
(define (gang-index-plus!
  [guards : (& GuardedArrays)]
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]
  [offset : i64]) : i64
  (if (= offset 0)
    guards.index
    (let
      [var : i64 (deref next-var)]
      (set! (deref next-var) (+ var 1))
      (ir.compiler-ir-instr-builder-push!
        instrs
        (ir.ir-binop var (Add) (Var guards.index) (I64 offset) (I64)))
      var)))

;; The element at OFFSET from the gang of GUARDS.
(define (gang-element!
  [guards : (& GuardedArrays)]
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]
  [offset : i64]) : GangElement
  (GangElement
    (deref guards)
    offset
    (Var (gang-index-plus! guards instrs next-var offset))))

(define (element-first [element : (& GangElement)]) : ir.CompilerIrValue
  (deref (& element.first)))

;; The LANES lanes of the gang of GUARDS from lane FIRST on, as a gang of their own.
;; Lanes outside the gang are not covered. A part of a tail still needs a mask.
(define (guarded-arrays-part!
  [guards : (& GuardedArrays)]
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]
  [first : i64]
  [lanes : i64]) : GuardedArrays
  (let
    [index : i64 (gang-index-plus! guards instrs next-var first)]
    (if (or (< first 0) (< lanes 1) (> lanes (- guards.lanes first)))
      (guarded-arrays-empty index lanes)
      (GuardedArrays index lanes (deref (& guards.tail)) guards.entries))))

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
      (if (and
        (>= element.offset 0)
        (mask-allowed? (& element.guards) (& active)))
        element.guards.entries
        0)]
    (while (!= address 0)
      (let
        [entry : GuardEntry (guard-entry-at address)]
        (when
          (and
            (<= element.offset entry.offset)
            (same-base? (& base) (& entry.base)))
          (return
            (Some
              (CheckedAccess
                base
                data
                (element-first element)
                element.guards.lanes
                active
                entry.length
                elem-size
                (Guarded entry.number)))))
        (set! address entry.parent)))
    (No)))

;; The access of the gang at ELEMENT of BASE, whose active lanes the caller has just
;; checked against LENGTH.
(define (check-gang!
  [element : (& GangElement)]
  [base : ir.CompilerIrValue]
  [data : ir.CompilerIrValue]
  [active : ir.CompilerIrMaybeValue]
  [length : ir.CompilerIrValue]
  [elem-size : i64]) : CheckedAccess
  (CheckedAccess
    base
    data
    (element-first element)
    element.guards.lanes
    active
    length
    elem-size
    (CheckedLanes)))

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