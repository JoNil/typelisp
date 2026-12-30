;; Which accesses a loop or tail guard covers, and at which element. The rest get a
;; check of their own. And which fields of a lane an access gives.
(import compiler_checked_access as checked)
(import compiler_ir_types as ir)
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