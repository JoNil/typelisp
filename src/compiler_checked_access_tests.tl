;; Which accesses a loop or tail guard covers, and at which element. The rest get a
;; check of their own. And which fields of a lane an access gives.
(import compiler_checked_access as checked)
(import compiler_ir_types as ir)
(import stdlib.iterator)
(import stdlib.test)

;; A gang of 16 lanes from %5 over array %1 up to offset 2, and array %2 at offset 0.
(define (gang) : checked.GuardedArrays
  (let
    [guards : checked.GuardedArrays (checked.guarded-arrays-empty 5 16)]
    (checked.guarded-arrays-add! (&mut guards) (Var 1) 2)
    (checked.guarded-arrays-add! (&mut guards) (Var 2) 0)
    guards))

(define (part [guards : (& checked.GuardedArrays)] [first : i64] [lanes : i64]) : checked.GuardedArrays
  (let
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [next-var : i64 30]
    (checked.guarded-arrays-part
      (& (checked.gang-element! guards (&mut instrs) (&mut next-var) first))
      lanes)))

;; The lanes of the access that GUARDS allows, or 0 if it covers none.
(define (lanes
  [guards : (& checked.GuardedArrays)]
  [base : ir.CompilerIrValue]
  [offset : i64]
  [active : ir.CompilerIrMaybeValue]) : i64
  (let
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [next-var : i64 30]
    [element : checked.GangElement
      (checked.gang-element! guards (&mut instrs) (&mut next-var) offset)]
    (match (checked.guard-access (& element) base (Var 21) active 8)
      [(Some access) (checked.access-lanes (& access))]
      [(No) 0])))

;; Whether the guard of ELEMENT covers it in array BASE.
(define (covered? [element : (& checked.GangElement)] [base : i64]) : bool
  (match (checked.guard-access element (Var base) (Var 21) (No) 8)
    [(Some _) true]
    [(No) false]))

;; The lanes of the access to element INDEX that GUARDS allows, or 0.
(define (one
  [guards : (& checked.GuardedArrays)]
  [base : ir.CompilerIrValue]
  [index : ir.CompilerIrValue]) : i64
  (match (checked.guard-access-one guards base (Var 21) index 8)
    [(Some access) (checked.access-lanes (& access))]
    [(No) 0]))

(define (var-of [value : ir.CompilerIrValue]) : i64
  (match value
    [(Var var) var]
    [_ -1]))

(test
  guard-covers-its-arrays-up-to-their-offset
  (let
    [guards : checked.GuardedArrays (gang)]
    (test.assert-i64-eq (lanes (& guards) (Var 1) 0 (No)) 16 "offset 0")
    (test.assert-i64-eq (lanes (& guards) (Var 1) 2 (No)) 16 "last offset")
    (test.assert-i64-eq (lanes (& guards) (Var 1) 3 (No)) 0 "past the offset")
    (test.assert-i64-eq (lanes (& guards) (Var 1) -1 (No)) 0 "no offset")
    (test.assert-i64-eq (lanes (& guards) (Var 2) 0 (Some (Var 9))) 16 "masked")
    (test.assert-i64-eq (lanes (& guards) (Var 2) 1 (No)) 0 "another offset")
    (test.assert-i64-eq (lanes (& guards) (Var 3) 0 (No)) 0 "another array")))

(test
  empty-guard-covers-nothing
  (let
    [guards : checked.GuardedArrays (checked.guarded-arrays-empty 5 16)]
    (test.assert-i64-eq (lanes (& guards) (Var 1) 0 (Some (Var 9))) 0 "empty")))

;; Guards share their entries, and an array added to one stays out of the others.
(test
  added-array-stays-in-its-guard
  (let
    [guards : checked.GuardedArrays (gang)]
    [tail : checked.GuardedArrays (checked.guarded-arrays-tail guards (Var 9))]
    (checked.guarded-arrays-add! (&mut guards) (Var 3) 0)
    (test.assert-i64-eq (lanes (& guards) (Var 3) 0 (No)) 16 "added")
    (test.assert-i64-eq (lanes (& tail) (Var 3) 0 (Some (Var 9))) 0 "the copy")
    (test.assert-i64-eq (lanes (& tail) (Var 1) 0 (Some (Var 9))) 16 "shared")))

(test
  tail-guard-needs-a-mask
  (let
    [guards : checked.GuardedArrays
      (checked.guarded-arrays-tail (gang) (Var 9))]
    (test.assert-i64-eq (lanes (& guards) (Var 1) 2 (Some (Var 9))) 16 "masked")
    (test.assert-i64-eq (lanes (& guards) (Var 1) 2 (No)) 0 "every lane")))

(test
  part-stays-inside-its-gang
  (let
    [guards : checked.GuardedArrays (gang)]
    [tail : checked.GuardedArrays (checked.guarded-arrays-tail guards (Var 9))]
    [last (part (& guards) 12 4)]
    [past (part (& guards) 13 4)]
    [before (part (& guards) -1 4)]
    [masked (part (& tail) 12 4)]
    (test.assert-i64-eq (checked.gang-index (& last)) 30 "its own index")
    (test.assert-i64-eq (lanes (& last) (Var 1) 2 (No)) 4 "last part")
    (test.assert-i64-eq (lanes (& past) (Var 1) 0 (No)) 0 "past the gang")
    (test.assert-i64-eq (lanes (& before) (Var 1) 0 (No)) 0 "before the gang")
    (test.assert-i64-eq
      (lanes (& masked) (Var 1) 0 (Some (Var 8)))
      4
      "tail part")
    (test.assert-i64-eq
      (lanes (& masked) (Var 1) 0 (No))
      0
      "all of a tail part")))

;; An access reads the element its guard was asked about: the module adds the offset.
(test
  element-is-the-gang-index-plus-its-offset
  (let
    [guards : checked.GuardedArrays (gang)]
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [next-var : i64 30]
    [here (checked.gang-element! (& guards) (&mut instrs) (&mut next-var) 0)]
    (test.assert-i64-eq next-var 30 "no add at offset 0")
    (test.assert-i64-eq (var-of (checked.element-first (& here))) 5 "index")
    (let
      [ahead (checked.gang-element! (& guards) (&mut instrs) (&mut next-var) 2)]
      [seq : ir.CompilerIrInstrSeq (ir.compiler-ir-instr-builder-to-seq instrs)]
      (test.assert-i64-eq next-var 31 "one new variable")
      (test.assert-i64-eq (var-of (checked.element-first (& ahead))) 30 "sum")
      (test.assert-true
        (match (ir.compiler-ir-instr-seq-borrow seq 0)
          [(BinOp 30 (Add) (Var 5) (I64 2) _) true]
          [_ false])
        "%30 = %5 + 2"))))

;; An entry of `guarded-arrays-add-at!` holds one offset from one shift, and no other.
(test
  shifted-guard-covers-one-offset
  (let
    [guards : checked.GuardedArrays (checked.guarded-arrays-empty 5 16)]
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [next-var : i64 30]
    (checked.guarded-arrays-add-at! (&mut guards) (Var 1) 7 -2)
    (checked.guarded-arrays-add-at! (&mut guards) (Var 2) -1 3)
    (let
      [here
        (checked.gang-element-at! (& guards) (&mut instrs) (&mut next-var) 7 -2)]
      [next
        (checked.gang-element-at! (& guards) (&mut instrs) (&mut next-var) 7 -1)]
      [other
        (checked.gang-element-at! (& guards) (&mut instrs) (&mut next-var) 8 -2)]
      (test.assert-true (covered? (& here) 1) "its shift and offset")
      (test.assert-true (not (covered? (& next) 1)) "another offset")
      (test.assert-true (not (covered? (& other) 1)) "another shift")
      (test.assert-true (not (covered? (& here) 2)) "another array"))
    (test.assert-i64-eq (lanes (& guards) (Var 2) 3 (No)) 16 "no shift")
    (test.assert-i64-eq (lanes (& guards) (Var 2) 2 (No)) 0 "a lower offset")
    (test.assert-i64-eq
      (lanes (& guards) (Var 1) -2 (No))
      0
      "without the shift")))

;; An element at one index is not an element of the gang, nor the other way around.
(test
  guard-covers-one-index
  (let
    [guards : checked.GuardedArrays (gang)]
    (checked.guarded-arrays-add-one! (&mut guards) (Var 3) (Var 8))
    (checked.guarded-arrays-add-one! (&mut guards) (Var 4) (I64 2))
    (test.assert-i64-eq (one (& guards) (Var 3) (Var 8)) 1 "a variable")
    (test.assert-i64-eq (one (& guards) (Var 4) (I64 2)) 1 "a literal")
    (test.assert-i64-eq (one (& guards) (Var 4) (I64 1)) 0 "another literal")
    (test.assert-i64-eq (one (& guards) (Var 3) (Var 9)) 0 "another variable")
    (test.assert-i64-eq (one (& guards) (Var 4) (Var 8)) 0 "another array")
    (test.assert-i64-eq (one (& guards) (Var 1) (Var 5)) 0 "the gang's array")
    (test.assert-i64-eq (lanes (& guards) (Var 3) 0 (No)) 0 "a gang")))

;; The element pointer that GUARDS gives the access to BASE at OFFSET, or -1 if it
;; covers none. The caller passes %21.
(define (data-of
  [guards : (& checked.GuardedArrays)]
  [base : ir.CompilerIrValue]
  [offset : i64]) : i64
  (let
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [next-var : i64 60]
    [element : checked.GangElement
      (checked.gang-element! guards (&mut instrs) (&mut next-var) offset)]
    (match (checked.guard-access (& element) base (Var 21) (No) 8)
      [(Some access) (var-of (deref (checked.access-data (& access))))]
      [(No) -1])))

;; A view of 64 elements of %1, moved by the index of GUARDS to pointer %40.
(define (view-of
  [guards : checked.GuardedArrays]
  [instrs : (&mut ir.CompilerIrInstrBuilder)]) : checked.GuardedArrays
  (let
    [view : checked.GuardedArrays (checked.guarded-arrays-moved 64)]
    [next-var : i64 40]
    (checked.guarded-arrays-move!
      (&mut view)
      (& guards)
      instrs
      (&mut next-var)
      (Var 1)
      (Var 21)
      (I64))
    view))

(define (group) : checked.GuardedArrays
  (checked.guarded-arrays-widen (& (gang)) 64))

(test
  widened-guard-covers-every-gang-of-the-group
  (let
    [group : checked.GuardedArrays (group)]
    [last (part (& group) 48 16)]
    [past (part (& group) 64 16)]
    (test.assert-i64-eq (lanes (& last) (Var 1) 0 (No)) 16 "last gang")
    (test.assert-i64-eq (lanes (& past) (Var 1) 0 (No)) 0 "one gang too many")
    (test.assert-i64-eq (lanes (& last) (Var 3) 0 (No)) 0 "another array")))

(test
  view-reads-through-its-moved-pointer
  (let
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [view : checked.GuardedArrays (view-of (group) (&mut instrs))]
    [last (part (& view) 48 16)]
    [past (part (& view) 64 16)]
    [seq : ir.CompilerIrInstrSeq (ir.compiler-ir-instr-builder-to-seq instrs)]
    (test.assert-true
      (match (ir.compiler-ir-instr-seq-borrow seq 0)
        [(Gep 40 (Var 21) (Var 5) _) true]
        [_ false])
      "%40 = %21 + %5")
    (test.assert-i64-eq (data-of (& last) (Var 1) 0) 40 "moved pointer")
    (test.assert-i64-eq (data-of (& last) (Var 1) 1) -1 "past the last element")
    (test.assert-i64-eq (data-of (& last) (Var 2) 0) -1 "array not moved")
    (test.assert-i64-eq (data-of (& past) (Var 1) 0) -1 "past the group")
    (test.assert-i64-eq (data-of (& (group)) (Var 1) 0) 21 "not a view")))

;; A view counts from constant 0, so its first gang has an index of its own too.
(test
  view-has-constant-indexes
  (let
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [next-var : i64 50]
    [view : checked.GuardedArrays (checked.guarded-arrays-moved 64)]
    [first (checked.gang-element! (& view) (&mut instrs) (&mut next-var) 0)]
    [second (checked.gang-element! (& view) (&mut instrs) (&mut next-var) 16)]
    [seq : ir.CompilerIrInstrSeq (ir.compiler-ir-instr-builder-to-seq instrs)]
    (test.assert-i64-eq (var-of (checked.element-first (& first))) 50 "first")
    (test.assert-i64-eq (var-of (checked.element-first (& second))) 51 "second")
    (test.assert-true
      (match (ir.compiler-ir-instr-seq-borrow seq 0)
        [(Mov 50 (I64 0) _) true]
        [_ false])
      "%50 = 0")
    (test.assert-true
      (match (ir.compiler-ir-instr-seq-borrow seq 1)
        [(Mov 51 (I64 16) _) true]
        [_ false])
      "%51 = 16")))

;; The view is as wide as the group, so one gang or a tail does not cover it.
(test
  view-refuses-a-guard-that-does-not-cover-it
  (let
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [narrow : checked.GuardedArrays (view-of (gang) (&mut instrs))]
    [tail : checked.GuardedArrays
      (view-of (checked.guarded-arrays-tail (group) (Var 9)) (&mut instrs))]
    [seq : ir.CompilerIrInstrSeq (ir.compiler-ir-instr-builder-to-seq instrs)]
    (test.assert-i64-eq (data-of (& narrow) (Var 1) 0) -1 "one gang")
    (test.assert-i64-eq (data-of (& tail) (Var 1) 0) -1 "a tail")
    (test.assert-i64-eq seq.len 0 "no pointer")))

;; A moved view and a shift never match each other's entries, in either direction.
(test
  view-and-shift-stay-apart
  (let
    [guards : checked.GuardedArrays (group)]
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [other : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [next-var : i64 50]
    (checked.guarded-arrays-add-at! (&mut guards) (Var 3) 7 0)
    (checked.guarded-arrays-add-one! (&mut guards) (Var 4) (Var 8))
    (let
      [view : checked.GuardedArrays (view-of guards (&mut instrs))]
      [near
        (checked.gang-element-at! (& view) (&mut other) (&mut next-var) 7 0)]
      (test.assert-true (not (covered? (& near) 1)) "a view has no shift")
      (test.assert-i64-eq (one (& view) (Var 1) (Var 5)) 0 "nor one index")
      ;; The guard holds %3 at a shift and %4 at one index, not the gang itself.
      (for [base (iterator.range 3 5)]
        (checked.guarded-arrays-move!
          (&mut view)
          (& guards)
          (&mut instrs)
          (&mut next-var)
          (Var base)
          (Var 21)
          (I64))
        (test.assert-i64-eq (data-of (& view) (Var base) 0) -1 "not moved"))
      ;; Comparisons with an array's own index say nothing in the view.
      (checked.guarded-arrays-add-at! (&mut view) (Var 3) 7 0)
      (checked.guarded-arrays-add-one! (&mut view) (Var 4) (Var 8))
      (let
        [shifted
          (checked.gang-element-at! (& view) (&mut other) (&mut next-var) 7 0)]
        (test.assert-true (not (covered? (& shifted) 3)) "no shifted entry"))
      (test.assert-i64-eq (one (& view) (Var 4) (Var 8)) 0 "no entry of one")
      (test.assert-i64-eq (data-of (& view) (Var 1) 0) 40 "the view's own"))
    ;; The shift is added to the view's own first index, which is constant 0.
    (let
      [seq : ir.CompilerIrInstrSeq (ir.compiler-ir-instr-builder-to-seq other)]
      (test.assert-true
        (match (ir.compiler-ir-instr-seq-borrow seq 1)
          [(BinOp 51 (Add) (Var 50) (Var 7) _) true]
          [_ false])
        "%51 = %50 + %7"))))

;; The lanes of an access to LANES elements from FIRST in a buffer of 16, or 0.
(define (buffer-lanes [first : i64] [lanes : i64]) : i64
  (match (checked.buffer-access (Var 7) 16 first lanes (No) 8)
    [(Some access) (checked.access-lanes (& access))]
    [(No) 0]))

(test
  buffer-access-stays-in-its-buffer
  (begin
    (test.assert-i64-eq (buffer-lanes 0 16) 16 "all")
    (test.assert-i64-eq (buffer-lanes 12 4) 4 "last part")
    (test.assert-i64-eq (buffer-lanes 13 4) 0 "past the end")
    (test.assert-i64-eq (buffer-lanes -1 4) 0 "before the start")
    (test.assert-i64-eq (buffer-lanes 0 0) 0 "no lanes")
    (test.assert-i64-eq (buffer-lanes 9223372036854775807 4) 0 "far away")))

;; 16 checked elements of 24 bytes from index %5 on, in the lanes of mask %9.
(define (enum-gang) : checked.CheckedAccess
  (let
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [next-var : i64 30]
    (checked.check-gang!
      (&
        (checked.gang-element!
          (& (checked.guarded-arrays-empty 5 16))
          (&mut instrs)
          (&mut next-var)
          0))
      (Var 21)
      (Some (Var 9))
      24)))

(define (rebased) : checked.CheckedAccess
  (let
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [next-var : i64 30]
    (checked.access-rebase! (& (enum-gang)) (&mut instrs) (&mut next-var))))

;; The byte offset of a field, or -1 if it is refused.
(define (field-at [lane : i64] [offset : i64] [size : i64]) : i64
  (match (checked.lane-access (& (rebased)) lane offset size (Var 40))
    [(Some field) (checked.lane-offset (& field))]
    [(No) -1]))

(test
  rebased-access-starts-at-the-address-of-lane-0
  (let
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [next-var : i64 30]
    [access : checked.CheckedAccess
      (checked.access-rebase! (& (enum-gang)) (&mut instrs) (&mut next-var))]
    [seq : ir.CompilerIrInstrSeq (ir.compiler-ir-instr-builder-to-seq instrs)]
    (test.assert-i64-eq next-var 32 "two new variables")
    (test.assert-true
      (match (ir.compiler-ir-instr-seq-borrow seq 0)
        [(BinOp 30 (Mul) (Var 5) (I64 24) _) true]
        [_ false])
      "%30 = %5 * 24")
    (test.assert-true
      (match (ir.compiler-ir-instr-seq-borrow seq 1)
        [(Gep 31 (Var 21) (Var 30) _) true]
        [_ false])
      "%31 = %21 + %30")
    (test.assert-i64-eq
      (var-of (deref (checked.access-data (& access))))
      31
      "pointer")
    (test.assert-true
      (match (checked.access-first (& access))
        [(I64 0) true]
        [_ false])
      "first element")
    (test.assert-i64-eq (checked.access-lanes (& access)) 16 "lanes")
    (test.assert-i64-eq (checked.access-elem-size (& access)) 24 "size")
    (test.assert-true
      (match (checked.access-active (& access))
        [(Some (Var 9)) true]
        [_ false])
      "mask")))

(test
  lane-field-stays-inside-its-element
  (test.assert-i64-eq (field-at 0 0 8) 0 "tag")
  (test.assert-i64-eq (field-at 3 8 4) 80 "payload")
  (test.assert-i64-eq (field-at 15 16 8) 376 "last field of the last lane")
  (test.assert-i64-eq (field-at 0 17 8) -1 "over the end of the element")
  (test.assert-i64-eq (field-at 0 24 1) -1 "in the next element")
  (test.assert-i64-eq (field-at 0 9223372036854775807 8) -1 "no wrap")
  (test.assert-i64-eq (field-at 0 -1 8) -1 "before the element")
  (test.assert-i64-eq (field-at 0 0 0) -1 "no size"))

(test
  lane-stays-inside-its-access
  (test.assert-i64-eq (field-at 16 0 8) -1 "past the lanes")
  (test.assert-i64-eq (field-at -1 0 8) -1 "before the lanes"))

(test
  lane-field-keeps-its-condition
  (match (checked.lane-access (& (rebased)) 1 8 8 (Var 40))
    [(Some field)
      (test.assert-i64-eq
        (var-of (deref (checked.lane-condition (& field))))
        40
        "condition")
      (test.assert-i64-eq
        (var-of (deref (checked.lane-base (& field))))
        31
        "address of lane 0")]
    [(No) (test.assert-true false "covered")]))

;; Its offset is no constant before the access starts at its lane 0.
(test
  lane-field-needs-a-constant-first-element
  (match (checked.lane-access (& (enum-gang)) 0 0 8 (Var 40))
    [(Some _) (test.assert-true false "refused")]
    [(No) unit]))

;; A view of the array at %40 with length %41: the row of span %7 that a rectangle
;; checks, or all elements from %42 on.
(define (view [span : i64] [to-end : bool]) : checked.ArrayView
  (let
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [next-var : i64 50]
    [ok : i64 43]
    (if to-end
      (checked.check-row-origin!
        (&mut instrs)
        (&mut next-var)
        (&mut ok)
        40
        42
        span)
      (checked.check-rectangle!
        (&mut instrs)
        (&mut next-var)
        (&mut ok)
        40
        42
        span
        44
        41))))

;; Whether a loop from START to END over VIEWS holds variable BASE.
(define (held?
  [views : (& checked.RowViews)]
  [start : ir.CompilerIrValue]
  [end : ir.CompilerIrValue]
  [base : i64]) : bool
  (checked.guard-covers?
    (& (checked.row-views-guards views 5 16 (& start) (& end)))
    (& (Var base))
    0))

(test
  row-views-guard-only-a-loop-over-their-length
  (let
    [views : checked.RowViews (checked.row-views-empty)]
    (checked.row-views-add! (&mut views) 1 (& (view 7 false)))
    (checked.row-views-add! (&mut views) 2 (& (view 7 false)))
    (test.assert-true (held? (& views) (I64 0) (Var 7) 1) "first view")
    (test.assert-true (held? (& views) (I64 0) (Var 7) 2) "second view")
    (test.assert-false (held? (& views) (I64 0) (Var 7) 3) "another array")
    (test.assert-false (held? (& views) (I64 1) (Var 7) 1) "another start")
    (test.assert-false (held? (& views) (Var 7) (Var 7) 1) "a variable start")
    (test.assert-false (held? (& views) (I64 0) (Var 8) 1) "another end")
    (test.assert-false (held? (& views) (I64 0) (I64 7) 1) "a constant end")
    (checked.row-views-add! (&mut views) 3 (& (view 9 true)))
    (test.assert-false
      (held? (& views) (I64 0) (Var 9) 3)
      "view to the array's end")
    (test.assert-true
      (held? (& views) (I64 0) (Var 7) 1)
      "after a view to the end")
    (checked.row-views-add! (&mut views) 4 (& (view 8 false)))
    (test.assert-true
      (held? (& views) (I64 0) (Var 8) 4)
      "view of another length")
    (test.assert-false
      (held? (& views) (I64 0) (Var 8) 1)
      "earlier view, new length")
    (test.assert-false
      (held? (& views) (I64 0) (Var 7) 1)
      "earlier view, old length")))

(test
  view-checks-update-the-condition
  (let
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [next-var : i64 50]
    [ok : i64 43]
    [row
      (checked.check-row-origin!
        (&mut instrs)
        (&mut next-var)
        (&mut ok)
        40
        42
        41)]
    (test.assert-i64-eq ok 53 "origin check")
    (test.assert-i64-eq
      (var-of
        (checked.array-view-length! (& row) (&mut instrs) (&mut next-var)))
      54
      "length from the origin")
    (let
      [rect
        (checked.check-rectangle!
          (&mut instrs)
          (&mut next-var)
          (&mut ok)
          40
          42
          7
          44
          41)]
      (test.assert-i64-eq ok 56 "rectangle check")
      (test.assert-i64-eq
        (var-of
          (checked.array-view-length! (& rect) (&mut instrs) (&mut next-var)))
        7
        "span"))))

(test
  access-parts-start-at-their-first-lane
  (let
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [next-var : i64 50]
    [guards : checked.GuardedArrays (gang)]
    [element : checked.GangElement
      (checked.gang-element! (& guards) (&mut instrs) (&mut next-var) 0)]
    [whole : checked.CheckedAccess
      (match (checked.guard-access (& element) (Var 1) (Var 21) (No) 8)
        [(Some access) access]
        [(No) (checked.check-lane! (Var 21) (Var 5) 8)])]
    [first : checked.CheckedAccess
      (checked.access-part (& whole) (&mut instrs) (&mut next-var) 0 4 (No))]
    [last : checked.CheckedAccess
      (checked.access-part
        (& whole)
        (&mut instrs)
        (&mut next-var)
        3
        4
        (Some (Var 9)))]
    (test.assert-i64-eq
      (var-of (deref (checked.access-first (& first))))
      5
      "the first part starts at the access")
    (test.assert-i64-eq
      (var-of (deref (checked.access-first (& last))))
      50
      "the last part starts behind it")
    (test.assert-i64-eq
      (checked.access-lanes (& last))
      4
      "a part has its own lanes")
    (test.assert-true
      (match (checked.access-active (& last))
        [(Some _) true]
        [(No) false])
      "a part has its own mask")
    (match (& (array-ref instrs.slots 0))
      [(BinOp 50 (Add) (Var 5) (I64 12) _) unit]
      [_ (test.assert-true false "the last part is twelve lanes behind")])))

(define (value-is? [value : ir.CompilerIrValue] [var : i64]) : bool
  (= (var-of value) var))

;; ACCESS is to one element, unmasked, of 8 bytes, at index FIRST from pointer DATA.
(define (assert-element
  [access : (& checked.CheckedAccess)]
  [data : i64]
  [first : i64]) : unit
  (test.assert-i64-eq (var-of (deref (checked.access-data access))) data "data")
  (test.assert-i64-eq
    (var-of (deref (checked.access-first access)))
    first
    "index")
  (test.assert-i64-eq (checked.access-lanes access) 1 "one lane")
  (test.assert-i64-eq (checked.access-elem-size access) 8 "element size")
  (test.assert-true
    (match (checked.access-active access)
      [(No) true]
      [(Some _) false])
    "no mask"))

;; The check reads a 64-bit index as it is and a narrow one widened, never the i64
;; cast that the address uses.
(test
  element-index-checks-the-widened-index
  (let
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [next-var : i64 30]
    [unsigned
      (checked.element-index! (&mut instrs) (&mut next-var) (Var 4) (U64))]
    [narrow
      (checked.element-index! (&mut instrs) (&mut next-var) (Var 5) (I32))]
    [seq : ir.CompilerIrInstrSeq (ir.compiler-ir-instr-builder-to-seq instrs)]
    (test.assert-i64-eq
      (var-of (checked.element-value (& unsigned)))
      4
      "u64 value")
    (test.assert-i64-eq
      (var-of (checked.element-offset (& unsigned)))
      30
      "u64 offset")
    (test.assert-i64-eq
      (var-of (checked.element-value (& narrow)))
      31
      "i32 value")
    (test.assert-i64-eq
      (var-of (checked.element-offset (& narrow)))
      32
      "i32 offset")
    (test.assert-i64-eq seq.len 3 "casts")
    (test.assert-true
      (match (ir.compiler-ir-instr-seq-borrow seq 1)
        [(Cast 31 (Var 5) from to)
          (and
            (= from.bits (ir.ir-type-pack (I32)).bits)
            (= to.bits (ir.ir-type-pack (I64)).bits))]
        [_ false])
      "%31 = i64 %5")))

(test
  check-index-checks-what-it-gives
  (let
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [next-var : i64 30]
    [index (checked.element-index! (&mut instrs) (&mut next-var) (Var 4) (U64))]
    [access
      (checked.check-index! (&mut instrs) 70 (& index) (Var 6) (Var 21) 8)]
    [seq : ir.CompilerIrInstrSeq (ir.compiler-ir-instr-builder-to-seq instrs)]
    (assert-element (& access) 21 30)
    (test.assert-i64-eq seq.len 2 "cast and check")
    (test.assert-true
      (match (ir.compiler-ir-instr-seq-borrow seq 1)
        [(BoundsCheck index length 70)
          (and (value-is? (deref (& index)) 4) (value-is? (deref (& length)) 6))]
        [_ false])
      "%4 < %6")))

;; The length and the data pointer are read from the one descriptor, and the pointer
;; only after the check.
(test
  check-array-index-reads-both-words-of-one-descriptor
  (let
    [instrs : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [next-var : i64 30]
    [index (checked.element-index! (&mut instrs) (&mut next-var) (Var 4) (I64))]
    [access
      (checked.check-array-index!
        (&mut instrs)
        (&mut next-var)
        70
        (& index)
        (& (Var 7))
        8)]
    [seq : ir.CompilerIrInstrSeq (ir.compiler-ir-instr-builder-to-seq instrs)]
    (assert-element (& access) 34 30)
    (test.assert-i64-eq seq.len 6 "cast, length, check, data")
    (test.assert-true
      (match (ir.compiler-ir-instr-seq-borrow seq 1)
        [(Gep 31 (Var 7) (I64 1) _) true]
        [_ false])
      "%31 = &%7.length")
    (test.assert-true
      (match (ir.compiler-ir-instr-seq-borrow seq 2)
        [(Load 32 (Var 31) (I64)) true]
        [_ false])
      "%32 = length")
    (test.assert-true
      (match (ir.compiler-ir-instr-seq-borrow seq 3)
        [(BoundsCheck index length 70)
          (and
            (value-is? (deref (& index)) 4)
            (value-is? (deref (& length)) 32))]
        [_ false])
      "%4 < %32")
    (test.assert-true
      (match (ir.compiler-ir-instr-seq-borrow seq 4)
        [(Gep 33 (Var 7) (I64 0) _) true]
        [_ false])
      "%33 = &%7.data")
    (test.assert-true
      (match (ir.compiler-ir-instr-seq-borrow seq 5)
        [(Load 34 (Var 33) (ElemPtr 8)) true]
        [_ false])
      "%34 = data")))