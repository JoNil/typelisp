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
;;   `check-gang!` has two callers: `lower-emit-gang-bounds-check`, and
;;   `lower-spmd-gang-tail-staged-stores`, whose lanes an earlier loop checked.
;;   Its one-lane stores on SSE2 carry no mask: each holds only behind the branch on
;;   `index + lane < end`, and lane 0 from the entry of the tail.
;; - `guarded-arrays-empty`: the gang is LANES consecutive indexes from INDEX.
;; - `guarded-arrays-widen`: the caller has compared the end of the wider gang with the
;;   limit of the guard. Its one caller is `lower-avx2-reduce-groups`.
;; - `guarded-arrays-tail`: MASK is the tail mask of that index and the guard's end.
;; - `guard-access`, `guarded-arrays-move!` and `check-gang!`: DATA is the element
;;   pointer that belongs to the length compared, so nothing may replace the array
;;   between guard and access. In a masked tail, `gang-data!` of
;;   compiler_spmd_vectorize.tl reads it from the slice again.
;;   `lower-spmd-log-accesses!` / `lower-spmd-log-call!` sends loops with effectful
;;   calls to scalar order (#12959), so no gang body can replace an array.
;; - `guarded-arrays-move!`: ELEM-TY has the size of the array's elements, the index of
;;   GUARDS keeps its value while the view is used, and the index of a part of the view,
;;   which counts from the view, goes only to `guard-access`. The one caller,
;;   `lower-avx2-reduce-groups`, steps the index after the last gang, and moves only a
;;   plain array or a plan that `lower-reduce-group-relative?` accepts: elements of one
;;   size, and no other use of the gang index.
;; - `guard-access` under a tail guard: ACTIVE is a part of the tail mask. It starts as
;;   that mask in a direct map (`lower-spmd-foreach-emit-predicated-tail`), where nothing
;;   narrows it and `lower-emit-shuffle-selector-half` makes each half a tail mask of its
;;   own, and in `lower-avx512-masked-map-body`, where only `lower-mctx-with-mask`
;;   changes it: `lower-masked-active-intersect` (`if`), `lower-masked-split-active-mask`
;;   (`match`) and `lower-avx512-masked-while` narrow it with `And`, and a 64-bit piece
;;   (`lower-avx512-masked-i64-piece-bool-expr`) reads its own lanes of it.
;; - `check-lane!`: the caller has compared the index of every lane with the length of the
;;   array at DATA and left the gang if one is not below it. Its one caller is
;;   compiler_spmd_vectorize.tl.
;; - `access-part`: ACTIVE has no lane that the mask of ACCESS does not have.
;; - `buffer-access`: the buffer at DATA has COUNT elements. The range is not trusted.
;; - `lane-access`: CONDITION is true only if the lane is active. It is the lane's bit of
;;   a mask that `match` narrowed from the access's own (`lower-avx2-enum-read-lane`).
;; - Whoever calls a raw load helper (`lower-emit-predicated-load-data` and the like)
;;   with an address of its own: `lower-emit-vector-sequence-for-mode` (lane tables) and
;;   a `LaneOffsets` gather table.
;; - `check-index!`: DATA has LENGTH elements: a fixed array, or both words of one slice.
;; - `check-array-index!`: DESCRIPTOR is that of a dynamic array of ELEM-SIZE elements.
;; - Whoever makes an address from an `element-offset`: the store places with a field,
;;   tuple or nested array offset.
;; - `check-row-origin!`, `check-rectangle!`: DATA and LENGTH come from one read of an
;;   array that nothing replaces while the view is used, which is only where OK holds.
;; - `check-rectangle!`: REQUIRED is the end of the last row, without overflow. FIRST
;;   and the stride are not negative, and SPAN leaves room for `index + lanes`.
;; - `array-view-at-row`: ORIGIN is FIRST plus at most (rows - 1) strides.
;; - `row-views-add!`: BASE holds VIEW until the row's gang loop ends. Lowering assigns
;;   it once per row and binds only a private name to it, which no source can `set!`.
;; - `row-views-guards`: the views' length is never assigned again. The span is computed
;;   once in `lower-foreach2-rect-domain`, and no name is bound to it.
;;   It records no comparison: the loop starts at START, steps by LANES, runs a full gang
;;   only if `index + lanes <= END`, and else uses the guard only under the tail mask
;;   (`lower-spmd-foreach-vector-loop`).
;; Do not add callers of these without cause.
(import compiler_abort as abort)
(import compiler_ast_types as ast)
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

;; One field of one lane of a wider access. The lane may be inactive, and then nothing
;; has checked it: the field is only there behind a branch on `condition`.
(defstruct LaneAccess
  (base ir.CompilerIrValue (:opaque))
  (offset i64 (:opaque))
  (condition ir.CompilerIrValue (:opaque)))

(defenum MaybeLaneAccess
  (No)
  (Some LaneAccess))

;; One array of a guard: element `gang index + SHIFT + offset + lane` of BASE is in
;; bounds for every offset in `LOW..=OFFSET`. SHIFT is a variable that is the same in
;; every lane, or -1 for none. With an index in ONE, only that element is in bounds, and
;; the rest says nothing. MOVED is the element pointer of a moved view, whose index
;; counts from it; such an entry has no SHIFT and no ONE. PARENT is the address of the
;; entry before this one, or 0.
;; An entry never changes, so guards can share it.
(defstruct GuardEntry
  (base ir.CompilerIrValue)
  (one ir.CompilerIrMaybeValue)
  (shift i64)
  (low i64)
  (offset i64)
  (moved ir.CompilerIrMaybeValue)
  (parent u64))

;; A gang of `lanes` whose lane 0 is variable `index`, and the arrays that a guard
;; holds in bounds for it. With a `tail` mask that is so only in its lanes. A moved
;; view has no `index`: its lane 0 is constant 0, counted from pointers of its own. A
;; copy shares the entries, which are the address of the last one.
(defstruct GuardedArrays
  (index i64 (:opaque))
  (lanes i64 (:opaque))
  (moved? bool (:opaque))
  (tail ir.CompilerIrMaybeValue (:opaque))
  (entries u64 (:opaque)))

;; Element `gang index + shift + offset` of an array, computed in variable `first`.
(defstruct GangElement
  (guards GuardedArrays (:opaque))
  (shift i64 (:opaque))
  (offset i64 (:opaque))
  (first i64 (:opaque)))

;; The index of one element, widened to 64 bits: the value to check, and its i64 cast
;; for the address. The check reads a u64 index as it is.
(defstruct ElementIndex
  (value ir.CompilerIrValue (:opaque))
  (offset ir.CompilerIrValue (:opaque)))

;; Elements `origin .. origin + length` of the array at DATA, all of them in the array.
;; With `to-end`, LENGTH is still the array's own and `array-view-length!` subtracts.
(defstruct ArrayView
  (data i64 (:opaque))
  (origin i64 (:opaque))
  (length i64 (:opaque))
  (to-end bool (:opaque)))

;; The variables that hold a view of `length` elements each.
(defstruct RowViews
  (length i64 (:opaque))
  (entries u64 (:opaque)))

(define (guard-entry-address [entry : (Box GuardEntry)]) : u64
  (unsafe
    (cast (ptr-read (ptr-cast (ptr-addr-of entry) : (Ptr i64))) : u64)))

(define (guard-entry-at [address : u64]) : GuardEntry
  (unsafe
    (ptr-read (int->ptr address : (Ptr GuardEntry)))))

;; No array: every access of the gang needs its own check.
(define (guarded-arrays-empty [index : i64] [lanes : i64]) : GuardedArrays
  (GuardedArrays index lanes false (No) 0))

;; Record that the guard being emitted compares the gang at OFFSET with BASE's length.
(define (guarded-arrays-add!
  [guards : (&mut GuardedArrays)]
  [base : ir.CompilerIrValue]
  [offset : i64]) : unit
  (set!
    guards.entries
    (guard-entry-address
      (box (GuardEntry base (No) -1 0 offset (No) guards.entries)))))

;; Record that the guard being emitted holds the gang at SHIFT + OFFSET, and only
;; there, between 0 and BASE's length. A moved view takes no such entry: its index
;; does not count from the array.
(define (guarded-arrays-add-at!
  [guards : (&mut GuardedArrays)]
  [base : ir.CompilerIrValue]
  [shift : i64]
  [offset : i64]) : unit
  (when
    (not guards.moved?)
    (set!
      guards.entries
      (guard-entry-address
        (box (GuardEntry base (No) shift offset offset (No) guards.entries))))))

;; Record that the guard being emitted holds element INDEX, the same in every lane,
;; between 0 and BASE's length. Not in a moved view either.
(define (guarded-arrays-add-one!
  [guards : (&mut GuardedArrays)]
  [base : ir.CompilerIrValue]
  [index : ir.CompilerIrValue]) : unit
  (when
    (not guards.moved?)
    (set!
      guards.entries
      (guard-entry-address
        (box (GuardEntry base (Some index) -1 0 -1 (No) guards.entries))))))

;; The arrays of GUARDS for a wider gang of LANES from the same index, whose end the
;; caller has compared with the same limit.
(define (guarded-arrays-widen [guards : (& GuardedArrays)] [lanes : i64]) : GuardedArrays
  (GuardedArrays guards.index lanes false (No) guards.entries))

;; A moved view of LANES elements, without an array yet. Its parts have constant
;; indexes, so gangs of one group share a pointer and differ in displacement.
(define (guarded-arrays-moved [lanes : i64]) : GuardedArrays
  (GuardedArrays -1 lanes true (No) 0))

;; GUARDS for a gang that runs only the lanes of MASK.
(define (guarded-arrays-tail
  [guards : GuardedArrays]
  [mask : ir.CompilerIrValue]) : GuardedArrays
  (GuardedArrays
    guards.index
    guards.lanes
    guards.moved?
    (Some mask)
    guards.entries))

(define (gang-index [guards : (& GuardedArrays)]) : i64
  guards.index)

(define (gang-lanes [guards : (& GuardedArrays)]) : i64
  guards.lanes)

;; The mask the gang of GUARDS runs under, or `No` for all of its lanes.
(define (gang-active [guards : (& GuardedArrays)]) : ir.CompilerIrMaybeValue
  (deref (& guards.tail)))

;; `left op right` in a new variable.
(define (push-binop!
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]
  [op : ir.CompilerIrBinOp]
  [left : i64]
  [right : ir.CompilerIrValue]
  [ty : ast.AstType]) : i64
  (let
    [var : i64 (deref next-var)]
    (set! (deref next-var) (+ var 1))
    (ir.compiler-ir-instr-builder-push!
      instrs
      (ir.ir-binop var op (Var left) right ty))
    var))

;; The array's elements from ORIGIN on, where OK holds: it now also asks that ORIGIN
;; lies in `0..=LENGTH`.
(define (check-row-origin!
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]
  [ok : (&mut i64)]
  [data : i64]
  [origin : i64]
  [length : i64]) : ArrayView
  (let
    [ge : i64 (push-binop! instrs next-var (Ge) origin (I64 0) (I64))]
    [le : i64 (push-binop! instrs next-var (Le) origin (Var length) (I64))]
    [within : i64 (push-binop! instrs next-var (And) ge (Var le) (Bool))]
    (set!
      (deref ok)
      (push-binop! instrs next-var (And) (deref ok) (Var within) (Bool)))
    (ArrayView data origin length true)))

;; The first row of a rectangle, SPAN elements from FIRST on, where OK holds: it now
;; also asks that the array has the REQUIRED elements.
(define (check-rectangle!
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]
  [ok : (&mut i64)]
  [data : i64]
  [first : i64]
  [span : i64]
  [required : i64]
  [length : i64]) : ArrayView
  (let
    [fits : i64 (push-binop! instrs next-var (Le) required (Var length) (I64))]
    (set!
      (deref ok)
      (push-binop! instrs next-var (And) (deref ok) (Var fits) (Bool)))
    (ArrayView data first span false)))

;; The view of a rectangle's first row, moved to the row at ORIGIN.
(define (array-view-at-row [view : ArrayView] [origin : i64]) : ArrayView
  (ArrayView view.data origin view.length view.to-end))

(define (array-view-data [view : (& ArrayView)]) : ir.CompilerIrValue
  (Var view.data))

(define (array-view-origin [view : (& ArrayView)]) : ir.CompilerIrValue
  (Var view.origin))

(define (array-view-length!
  [view : (& ArrayView)]
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]) : ir.CompilerIrValue
  (Var
    (if view.to-end
      (push-binop! instrs next-var (Sub) view.length (Var view.origin) (I64))
      view.length)))

(define (row-views-empty) : RowViews
  (RowViews 0 0))

;; Record that variable BASE holds VIEW. A view of another length drops the earlier
;; ones, and one up to its array's end is left out: no loop ends at its length.
(define (row-views-add!
  [views : (&mut RowViews)]
  [base : i64]
  [view : (& ArrayView)]) : unit
  (unless
    view.to-end
    (when
      (!= views.length view.length)
      (set! (deref views) (RowViews view.length 0)))
    (set!
      views.entries
      (guard-entry-address
        (box (GuardEntry (Var base) (No) -1 0 0 (No) views.entries))))))

;; The guard of a loop from START to END whose gang is LANES indexes from INDEX. It
;; holds VIEWS if the loop runs over exactly their elements, and else no array.
(define (row-views-guards
  [views : (& RowViews)]
  [index : i64]
  [lanes : i64]
  [start : (& ir.CompilerIrValue)]
  [end : (& ir.CompilerIrValue)]) : GuardedArrays
  (match start
    [(I64 first)
      (if (and (= first 0) (same-base? end (& (Var views.length))))
        (GuardedArrays index lanes false (No) views.entries)
        (guarded-arrays-empty index lanes))]
    [_ (guarded-arrays-empty index lanes)]))

(define (guards-any? [guards : (& GuardedArrays)]) : bool
  (!= guards.entries 0))

;; The element at OFFSET from the gang of GUARDS. Its index is pushed to INSTRS, but
;; at 0 it is the gang's own, if it has one.
(define (gang-element!
  [guards : (& GuardedArrays)]
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]
  [offset : i64]) : GangElement
  (let
    [first : i64 guards.index]
    (when
      (or guards.moved? (!= offset 0))
      (if guards.moved?
        (begin
          (set! first (deref next-var))
          (set! (deref next-var) (+ first 1))
          (ir.compiler-ir-instr-builder-push!
            instrs
            (Mov first (I64 offset) (I64))))
        (set!
          first
          (push-binop! instrs next-var (Add) first (I64 offset) (I64)))))
    (GangElement (deref guards) -1 offset first)))

;; The element at SHIFT + OFFSET from the gang of GUARDS. Its one caller,
;; compiler_spmd_vectorize.tl, never passes a moved view. In one the index would still
;; be right, but no entry covers an element with a shift.
(define (gang-element-at!
  [guards : (& GuardedArrays)]
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]
  [shift : i64]
  [offset : i64]) : GangElement
  (when (< shift 0) (return (gang-element! guards instrs next-var offset)))
  (let
    [lane0 : GangElement (gang-element! guards instrs next-var 0)]
    [first : i64
      (push-binop! instrs next-var (Add) lane0.first (Var shift) (I64))]
    (when
      (!= offset 0)
      (set! first (push-binop! instrs next-var (Add) first (I64 offset) (I64))))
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
      (GuardedArrays
        first.first
        lanes
        false
        (deref (& whole.tail))
        whole.entries))))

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

;; The entry of GUARDS that holds element `gang index + SHIFT + OFFSET` of BASE in
;; bounds, in every lane it runs, or 0. SHIFT is -1 for none.
(define (guard-entry-find
  [guards : (& GuardedArrays)]
  [base : (& ir.CompilerIrValue)]
  [shift : i64]
  [offset : i64]) : u64
  (let
    [address : u64 guards.entries]
    (while (!= address 0)
      (let
        [entry : GuardEntry (guard-entry-at address)]
        (when
          (and
            (match (& entry.one)
              [(No) true]
              [(Some _) false])
            (= shift entry.shift)
            (>= offset entry.low)
            (<= offset entry.offset)
            (same-base? base (& entry.base)))
          (return address))
        (set! address entry.parent)))
    0))

;; Whether the guard holds element `gang index + offset` of BASE in bounds, in every
;; lane it runs.
(define (guard-covers?
  [guards : (& GuardedArrays)]
  [base : (& ir.CompilerIrValue)]
  [offset : i64]) : bool
  (!= (guard-entry-find guards base -1 offset) 0))

;; Add BASE to VIEW, through a pointer to its element at the index of GUARDS. The
;; `gep` from DATA is pushed to INSTRS. An array that GUARDS does not hold in bounds
;; for every lane of the view stays out.
(define (guarded-arrays-move!
  [view : (&mut GuardedArrays)]
  [guards : (& GuardedArrays)]
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]
  [base : ir.CompilerIrValue]
  [data : ir.CompilerIrValue]
  [elem-ty : ast.AstType]) : unit
  (when
    (and
      view.moved?
      (not guards.moved?)
      (<= view.lanes guards.lanes)
      (mask-allowed? guards (& (No)))
      (guard-covers? guards (& base) 0))
    (let
      [moved : i64 (deref next-var)]
      (set! (deref next-var) (+ moved 1))
      (ir.compiler-ir-instr-builder-push!
        instrs
        (ir.ir-gep moved data (Var guards.index) elem-ty))
      (set!
        view.entries
        (guard-entry-address
          (box (GuardEntry base (No) -1 0 0 (Some (Var moved)) view.entries)))))))

;; The access of the gang at ELEMENT of BASE, or `No` if the gang's guard does not
;; cover it. In a moved view it goes through the view's pointer instead of DATA.
(define (guard-access
  [element : (& GangElement)]
  [base : ir.CompilerIrValue]
  [data : ir.CompilerIrValue]
  [active : ir.CompilerIrMaybeValue]
  [elem-size : i64]) : MaybeCheckedAccess
  (let
    [address : u64
      (if (mask-allowed? (& element.guards) (& active))
        (guard-entry-find
          (& element.guards)
          (& base)
          element.shift
          element.offset)
        0)]
    (if (= address 0)
      (No)
      (Some
        (check-gang!
          element
          (match (guard-entry-at address).moved
            [(Some moved) moved]
            [(No) data])
          active
          elem-size)))))

;; The access to LANES elements from constant FIRST on in a buffer of the compiler's
;; own with COUNT elements at DATA, or `No` if they do not all lie in it.
(define (buffer-access
  [data : ir.CompilerIrValue]
  [count : i64]
  [first : i64]
  [lanes : i64]
  [active : ir.CompilerIrMaybeValue]
  [elem-size : i64]) : MaybeCheckedAccess
  (if (or (< first 0) (< lanes 1) (> lanes (- count first)))
    (No)
    (Some (CheckedAccess data (I64 first) lanes active elem-size))))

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

;; The access of element INDEX, which one lane of a gang computed, of the array at DATA.
(define (check-lane!
  [data : ir.CompilerIrValue]
  [index : ir.CompilerIrValue]
  [elem-size : i64]) : CheckedAccess
  (CheckedAccess data index 1 (No) elem-size))

;; Of ACCESS cut into parts of LANES lanes, part PART, for the lanes of ACTIVE. A part that
;; ACCESS does not have ends the compiler.
(define (access-part
  [access : (& CheckedAccess)]
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]
  [part : i64]
  [lanes : i64]
  [active : ir.CompilerIrMaybeValue]) : CheckedAccess
  (let
    [first : ir.CompilerIrValue (deref (& access.first))]
    (when
      (or
        (< part 0)
        (< lanes 1)
        (> (* (+ part 1) lanes) access.lanes)
        (match (& access.active)
          [(No) false]
          [(Some _)
            (match (& active)
              [(No) true]
              [(Some _) false])]))
      (abort.compiler-abort
        "tl: compiler_checked_access.access-part: lanes outside the access\n"))
    (when
      (> part 0)
      (let
        [var : i64 (deref next-var)]
        (set! (deref next-var) (+ var 1))
        (ir.compiler-ir-instr-builder-push!
          instrs
          (ir.ir-binop var (Add) first (I64 (* part lanes)) (I64)))
        (set! first (Var var))))
    (CheckedAccess (deref (& access.data)) first lanes active access.elem-size)))

;; The same part, addressed from element 0 of ACCESS, whose type is TY. The parts of a
;; group share that pointer and differ in displacement.
(define (access-group-part!
  [access : (& CheckedAccess)]
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]
  [part : i64]
  [lanes : i64]
  [active : ir.CompilerIrMaybeValue]
  [ty : ast.AstType]) : CheckedAccess
  (let
    [data : i64 (deref next-var)]
    [first : i64 (+ data 1)]
    (set! (deref next-var) (+ first 1))
    (ir.compiler-ir-instr-builder-push!
      instrs
      (ir.ir-gep data (deref (& access.data)) (deref (& access.first)) ty))
    (ir.compiler-ir-instr-builder-push!
      instrs
      (Mov first (I64 (* part lanes)) (I64)))
    (when
      (or (< part 0) (< lanes 1) (> (* (+ part 1) lanes) access.lanes))
      (abort.compiler-abort
        "tl: compiler_checked_access.access-group-part!: lanes outside the access\n"))
    (CheckedAccess (Var data) (Var first) lanes active access.elem-size)))

;; Whether an index of type TY is as wide as the length it is compared with. A check
;; must never read a narrower one: the upper bits of its register are unspecified.
(define (index-width-64? [ty : (& ast.AstType)]) : bool
  (match ty
    [(or (I64) (U64)) true]
    [_ false]))

;; VALUE of integer type TY as an element index. It is not checked yet.
(define (element-index!
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]
  [value : ir.CompilerIrValue]
  [ty : ast.AstType]) : ElementIndex
  (let
    [cast-var : i64 (deref next-var)]
    (set! (deref next-var) (+ cast-var 1))
    (ir.compiler-ir-instr-builder-push!
      instrs
      (ir.ir-cast cast-var value ty (I64)))
    (if (index-width-64? (& ty))
      (ElementIndex value (Var cast-var))
      (element-index! instrs next-var (Var cast-var) (I64)))))

(define (element-value [index : (& ElementIndex)]) : ir.CompilerIrValue
  (deref (& index.value)))

(define (element-offset [index : (& ElementIndex)]) : ir.CompilerIrValue
  (deref (& index.offset)))

;; The access to element INDEX of the LENGTH elements at DATA, checked here. The code
;; after the check gets block LABEL.
(define (check-index!
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [label : i64]
  [index : (& ElementIndex)]
  [length : ir.CompilerIrValue]
  [data : ir.CompilerIrValue]
  [elem-size : i64]) : CheckedAccess
  (ir.compiler-ir-instr-builder-push!
    instrs
    (BoundsCheck (element-value index) length label))
  (CheckedAccess data (element-offset index) 1 (No) elem-size))

;; Word INDEX, of type TY, of the dynamic array descriptor at DESCRIPTOR.
(define (push-descriptor-word!
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]
  [descriptor : (& ir.CompilerIrValue)]
  [index : i64]
  [ty : ast.AstType]) : ir.CompilerIrValue
  (let
    [address : i64 (deref next-var)]
    [word : i64 (+ address 1)]
    (set! (deref next-var) (+ word 1))
    (ir.compiler-ir-instr-builder-push!
      instrs
      (ir.ir-gep address (deref descriptor) (I64 index) (I64)))
    (ir.compiler-ir-instr-builder-push! instrs (Load word (Var address) ty))
    (Var word)))

;; The access to element INDEX of the dynamic array at DESCRIPTOR, whose length and data
;; pointer are both read here. The typed words let the optimizer tell them apart from
;; element stores, so a loop can keep them in registers.
(define (check-array-index!
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]
  [label : i64]
  [index : (& ElementIndex)]
  [descriptor : (& ir.CompilerIrValue)]
  [elem-size : i64]) : CheckedAccess
  (let
    [length : ir.CompilerIrValue
      (push-descriptor-word! instrs next-var descriptor 1 (I64))]
    (ir.compiler-ir-instr-builder-push!
      instrs
      (BoundsCheck (element-value index) length label))
    (CheckedAccess
      (push-descriptor-word! instrs next-var descriptor 0 (ElemPtr elem-size))
      (element-offset index)
      1
      (No)
      elem-size)))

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

;; ACCESS from the address of its lane 0, which is computed here, so that each lane is
;; at a constant offset.
(define (access-rebase!
  [access : (& CheckedAccess)]
  [instrs : (&mut ir.CompilerIrInstrBuilder)]
  [next-var : (&mut i64)]) : CheckedAccess
  (let
    [offset : i64 (deref next-var)]
    [data : i64 (+ offset 1)]
    (set! (deref next-var) (+ data 1))
    (ir.compiler-ir-instr-builder-push!
      instrs
      (ir.ir-binop
        offset
        (Mul)
        (deref (& access.first))
        (I64 access.elem-size)
        (I64)))
    (ir.compiler-ir-instr-builder-push!
      instrs
      (ir.ir-gep data (deref (& access.data)) (Var offset) (U8)))
    (CheckedAccess
      (Var data)
      (I64 0)
      access.lanes
      (deref (& access.active))
      access.elem-size)))

;; The SIZE bytes at FIELD-OFFSET in lane LANE of ACCESS, or `No` if they are not all in
;; that lane's element or ACCESS starts at an index that is no constant. Valid only if
;; the lane is active, so the result carries CONDITION, the lane's mask bit, and whoever
;; loads from it branches on that.
(define (lane-access
  [access : (& CheckedAccess)]
  [lane : i64]
  [field-offset : i64]
  [size : i64]
  [condition : ir.CompilerIrValue]) : MaybeLaneAccess
  (match (& access.first)
    [(I64 first)
      (if (and
        (and (>= lane 0) (< lane access.lanes))
        (and
          (and (>= field-offset 0) (> size 0))
          (<= size (- access.elem-size field-offset))))
        (Some
          (LaneAccess
            (deref (& access.data))
            (+ (* (+ first lane) access.elem-size) field-offset)
            condition))
        (No))]
    [_ (No)]))

(define (lane-base [lane : (& lane LaneAccess)]) : (& lane ir.CompilerIrValue)
  (& lane.base))

(define (lane-offset [lane : (& LaneAccess)]) : i64
  lane.offset)

;; Only behind a branch on this may the lane be accessed.
(define (lane-condition [lane : (& lane LaneAccess)]) : (&
    lane
    ir.CompilerIrValue)
  (& lane.condition))