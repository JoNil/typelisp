;# Generated structure-of-arrays storage for Copy records.
;#
;# `(soa.soa T)` takes a nominal Copy struct of scalars, nested Copy structs,
;# and fixed arrays (`1..=16` per dimension, up to 64 leaf columns) and emits a
;# module whose `Soa` stores all columns in one contiguous `u64` backing buffer.
;# Small tables (`<= 4096` raw bytes) and narrow records (`< 8` columns) pack
;# tightly at 8-byte offsets; larger wide tables (`>= 8` columns) 64-byte-align
;# the base and stagger columns across distinct L1D cache sets.
;#
;# Nested paths join with `-` (`pos.x` -> `pos-x`, `uv[0]` -> `uv-0`). Each
;# leaf column `c` gets `c-view` and `c-view-mut` borrowed `Slice` views over
;# its live prefix. Views borrow `Soa`, so mutators are rejected while a view is
;# live, and `foreach` iterates like any Slice. `capacity` excludes padding.
;#
;# `push!`, `set!`, and `extend-from-slice!` take a caller place and expand to
;# `&mut` calls to their `*-ref!` helpers. `get` and `set!` convert one record
;# and trap on an out-of-range index. `copy-to-slice!` writes every record into
;# an AoS Slice and traps unless its length equals `len`. Growth checks sizes
;# with `stdlib.checked_size` before allocating a fresh staggered buffer.
;#
;# A record declared next to the import gets one view per field:
;#
;# ```lisp test=ignore name=soa-point-sketch reason="the doc expander resolves only the example's import forms, not its local Point"
;# (import stdlib.soa)
;#
;# (defstruct Point (x f32) (y f32) (kind u32))
;#
;# (import (soa.soa Point) as point_soa)
;#
;# ;; point_soa.x-view, point_soa.y-view-mut, point_soa.kind-view, ...
;# ```
;#
;# Any visible nominal Copy record works, including an imported one. Here
;# `leb128.Decoded` holds a `bool` and two `i64` fields:
;#
;# ```typelisp
;# (import stdlib.soa)
;# (import stdlib.leb128 as leb128)
;#
;# (import (soa.soa leb128.Decoded) as decoded_soa)
;#
;# (define (main) : i64
;#   (let
;#     [results : decoded_soa.Soa (decoded_soa.new)]
;#     (decoded_soa.push! results (leb128.Decoded true 300 2))
;#     (decoded_soa.push! results (leb128.Decoded true 5 3))
;#     (decoded_soa.set! results 1 (leb128.Decoded false 0 3))
;#     (let
;#       [values (decoded_soa.value-view (& results))]
;#       ;; Two records whose values are 300 and 0.
;#       (+ (length values) (array-ref values 0) (array-ref values 1)))))
;# ```
(import stdlib.comptime)
(import stdlib.comptime.*)

;: Bounds trap shared by generated record and bulk-conversion checks.
(unsafe
  (extern (tl_oob_abort) : never (:safe)))

;: Emit a generated structure-of-arrays module for the Copy record `T`.
;:
;: Recursively flattens nested Copy structs and fixed arrays (`1..=16` per
;: dimension) into scalar leaf columns (`i64`..`u8`, `f64`, `f32`, `bool`,
;: `char`), up to 64 total columns. Cleanup-owning or empty structs, out-of-range
;: arrays, unsupported leaf kinds, and name clashes are rejected with full paths.
(defmacro (soa [T : type (:kind struct)]) : Module
  (let
    [type-name : String (type-nominal-name T)]
    [count : i64 (struct-field-count T)]
    [leaves : ExprList (expr-list-empty)]
    [leaf-count : i64 0]
    (if (type-cleanup-owning? T)
      (let
        [cleanup-anchor : Expr `unit]
        [has-cleanup-anchor? : bool false]
        [cleanup-i : i64 0]
        [msg : String
          (comptime.string-append
            "soa: record `"
            (comptime.string-append
              type-name
              "` is not a Copy record: it declares cleanup"))]
        (while (if has-cleanup-anchor?
          false
          (< cleanup-i count))
          (if (type-cleanup-owning? (struct-field-type T cleanup-i))
            (begin
              (set! cleanup-anchor (struct-field-span T cleanup-i))
              (set! has-cleanup-anchor? true))
            unit)
          (set! cleanup-i (+ cleanup-i 1)))
        (if has-cleanup-anchor?
          (comptime.error-at cleanup-anchor msg)
          (comptime-error msg)))
      unit)
    (if (< count 1)
      (comptime-error
        (comptime.string-append
          "soa: record `"
          (comptime.string-append type-name "` has no fields")))
      unit)
    ;; Flatten nested Copy structs and fixed arrays (1..=16) in declaration order.
    (let
      [stack : ExprList (expr-list-cons (type-expr T) (expr-list-empty))]
      [cur-ty : Expr (expr-list-type-nth stack 0)]
      [cur-col : String ""]
      [cur-path : String type-name]
      [cur-acc : Expr `record]
      [cur-idx : i64 0]
      [cur-len : i64 count]
      [cur-arr? : bool false]
      [cur-mult : i64 1]
      [cur-span : Expr `unit]
      [total-cols : i64 0]
      [overflow-span : Expr `unit]
      [has-overflow-span? : bool false]
      (set! stack (expr-list-empty))
      (while (if (< cur-idx cur-len)
        true
        (> (expr-list-length stack) 0))
        (if (>= cur-idx cur-len)
          (let
            [next-stack : ExprList (expr-list-empty)]
            [k : i64 (- (expr-list-length stack) 1)]
            (set! cur-ty (expr-list-type-nth stack 0))
            (set! cur-col (expr-string-value (expr-list-nth stack 1)))
            (set! cur-path (expr-string-value (expr-list-nth stack 2)))
            (set! cur-acc (expr-list-nth stack 3))
            (match (expr-list-nth stack 4)
              [(comptime.Expr.Int v) (set! cur-idx v)]
              [_ (set! cur-idx 0)])
            (match (expr-list-nth stack 5)
              [(comptime.Expr.Int v) (set! cur-mult v)]
              [_ (set! cur-mult 1)])
            (set! cur-span (expr-list-nth stack 6))
            (set! cur-arr? (string-eq (type-kind cur-ty) "array"))
            (set!
              cur-len
              (if cur-arr?
                (array-length cur-ty)
                (struct-field-count cur-ty)))
            (while (>= k 7)
              (set!
                next-stack
                (expr-list-cons (expr-list-nth stack k) next-stack))
              (set! k (- k 1)))
            (set! stack next-stack))
          (let
            [child-ty : Expr
              (if cur-arr?
                (array-element-type cur-ty)
                (struct-field-type cur-ty cur-idx))]
            [child-span : Expr
              (if cur-arr?
                cur-span
                (struct-field-span cur-ty cur-idx))]
            [seg : String
              (if cur-arr?
                (int->string cur-idx)
                (struct-field-name cur-ty cur-idx))]
            [child-col : String
              (if (string-eq cur-col "")
                seg
                (comptime.string-append
                  cur-col
                  (comptime.string-append "-" seg)))]
            [child-path : String
              (comptime.string-append
                cur-path
                (if cur-arr?
                  (comptime.string-append "[" (comptime.string-append seg "]"))
                  (comptime.string-append "." seg)))]
            [field-msg : String
              (comptime.string-append "soa: field `" child-path)]
            [child-acc : Expr
              (if (>= total-cols 64)
                cur-acc
                (if cur-arr?
                  `(array-ref ,cur-acc ,(expr-int cur-idx))
                  (expr-struct-get cur-acc seg)))]
            [collapse? : bool
              (if cur-arr?
                (>= total-cols 64)
                false)]
            [child-mult : i64
              (if collapse?
                (* cur-mult (- cur-len cur-idx))
                cur-mult)]
            [child-kind : String (type-kind child-ty)]
            [child-len : i64 0]
            (if (string-eq child-kind "struct")
              (begin
                (if (type-cleanup-owning? child-ty)
                  (comptime.error-at
                    child-span
                    (comptime.string-append
                      field-msg
                      "` is not a Copy record: it declares cleanup"))
                  unit)
                (set! child-len (struct-field-count child-ty))
                (if (< child-len 1)
                  (comptime.error-at
                    child-span
                    (comptime.string-append field-msg "` has no fields"))
                  unit))
              (if (string-eq child-kind "array")
                (begin
                  (set! child-len (array-length child-ty))
                  (if (if (< child-len 1)
                    true
                    (> child-len 16))
                    (comptime.error-at
                      child-span
                      (comptime.string-append
                        field-msg
                        (comptime.string-append
                          "` has fixed array length "
                          (comptime.string-append
                            (int->string child-len)
                            "; length must be between 1 and 16"))))
                    unit))
                unit))
            (if (> child-len 0)
              (begin
                (set!
                  cur-idx
                  (if collapse?
                    cur-len
                    (+ cur-idx 1)))
                (set!
                  stack
                  (expr-list-cons
                    (type-expr cur-ty)
                    (expr-list-cons
                      (expr-string cur-col)
                      (expr-list-cons
                        (expr-string cur-path)
                        (expr-list-cons
                          cur-acc
                          (expr-list-cons
                            (expr-int cur-idx)
                            (expr-list-cons
                              (expr-int cur-mult)
                              (expr-list-cons cur-span stack))))))))
                (set! cur-ty child-ty)
                (set! cur-col child-col)
                (set! cur-path child-path)
                (set! cur-acc child-acc)
                (set! cur-idx 0)
                (set! cur-len child-len)
                (set! cur-arr? (string-eq child-kind "array"))
                (set! cur-mult child-mult)
                (set! cur-span child-span))
              (let
                [elem-bytes : Expr
                  (match child-kind
                    ["i64" `8]
                    ["i32" `4]
                    ["i16" `2]
                    ["i8" `1]
                    ["u64" `8]
                    ["u32" `4]
                    ["u16" `2]
                    ["u8" `1]
                    ["f64" `8]
                    ["f32" `4]
                    ["bool" `1]
                    ["char" `1]
                    [_
                      (comptime.error-at
                        child-span
                        (comptime.string-append
                          field-msg
                          (comptime.string-append
                            "` has unsupported type kind `"
                            (comptime.string-append
                              child-kind
                              "`; generated SoA fields must be Copy scalars"))))])]
                (set! total-cols (+ total-cols child-mult))
                (if (if has-overflow-span?
                  false
                  (> total-cols 64))
                  (begin
                    (set! overflow-span child-span)
                    (set! has-overflow-span? true))
                  unit)
                (if (<= total-cols 64)
                  (let
                    [soa-col : Expr
                      (expr-struct-get
                        `s
                        (comptime.string-append "col-" (int->string leaf-count)))]
                    [rec-write : Expr
                      (if cur-arr?
                        `(set!
                          (array-ref ,cur-acc ,(expr-int cur-idx))
                          (array-ref ,soa-col index))
                        `(set! ,child-acc (array-ref ,soa-col index)))]
                    (set!
                      leaves
                      (expr-list-cons
                        (type-expr child-ty)
                        (expr-list-cons
                          (expr-string child-col)
                          (expr-list-cons
                            (expr-string child-path)
                            (expr-list-cons
                              child-acc
                              (expr-list-cons
                                elem-bytes
                                (expr-list-cons
                                  rec-write
                                  (expr-list-cons child-span leaves))))))))
                    (set! leaf-count (+ leaf-count 1)))
                  unit)
                (set!
                  cur-idx
                  (if collapse?
                    cur-len
                    (+ cur-idx 1))))))))
      (if (> total-cols 64)
        (let
          [msg : String
            (comptime.string-append
              "soa: record `"
              (comptime.string-append
                type-name
                (comptime.string-append
                  "` flattens to "
                  (comptime.string-append
                    (int->string total-cols)
                    " columns, exceeding the limit of 64"))))]
          (if has-overflow-span?
            (comptime.error-at overflow-span msg)
            (comptime-error msg)))
        unit))
    (let
      [module-name-text : String
        (comptime.string-append "stdlib.soa.generated." (type-key T))]
      [push-helper-name : Expr
        (expr-string (comptime.string-append module-name-text ".push-ref!"))]
      [set-helper-name : Expr
        (expr-string (comptime.string-append module-name-text ".set-ref!"))]
      [extend-helper-name : Expr
        (expr-string
          (comptime.string-append module-name-text ".extend-from-slice-ref!"))]
      [col-fields : ExprList (expr-list-empty)]
      [offset-fields : ExprList (expr-list-empty)]
      [stagger-places : ExprList (expr-list-empty)]
      [tight-places : ExprList (expr-list-empty)]
      [empty-cols : ExprList (expr-list-empty)]
      [col-descriptors : ExprList (expr-list-empty)]
      [copy-cols : ExprList (expr-list-empty)]
      [replace-cols : ExprList (expr-list-empty)]
      [writes : ExprList (expr-list-empty)]
      [record-writes : ExprList (expr-list-empty)]
      [views : ExprList (expr-list-empty)]
      [shared-view-fields : ExprList (expr-list-empty)]
      [mut-view-fields : ExprList (expr-list-empty)]
      [shared-view-args : ExprList (expr-list-empty)]
      [mut-view-args : ExprList (expr-list-empty)]
      [seen-lo : ExprList (expr-list-empty)]
      [seen-hi : ExprList (expr-list-empty)]
      [record-bytes : Expr `0]
      ;; The loop ends on leaf 0, whose descriptor length is logical capacity.
      [first-col : Expr `unit]
      [leaf-i : i64 0]
      ;; `leaves` is in reverse declaration order (stride 7), so consing keeps
      ;; declaration order while checking column-name collisions.
      (while (< leaf-i leaf-count)
        (let
          [base : i64 (* leaf-i 7)]
          [index-text : String (int->string (- (- leaf-count 1) leaf-i))]
          [field-type : Expr (expr-list-type-nth leaves base)]
          [field-name : String
            (expr-string-value (expr-list-nth leaves (+ base 1)))]
          [field-path : String
            (expr-string-value (expr-list-nth leaves (+ base 2)))]
          [record-field : Expr (expr-list-nth leaves (+ base 3))]
          [elem-bytes-expr : Expr (expr-list-nth leaves (+ base 4))]
          [field-span : Expr (expr-list-nth leaves (+ base 6))]
          [col-name : String (comptime.string-append "col-" index-text)]
          [off-name : String (comptime.string-append "off-" index-text)]
          [soa-col : Expr (expr-struct-get `s col-name)]
          [next-col : Expr (expr-struct-get `next col-name)]
          [off-field : Expr (expr-struct-get `offsets off-name)]
          [last-ch : i64
            (cast
              (__tl_string_ref field-name (- (__tl_string_length field-name) 1))
              : i64)]
          [low? : bool
            (if (< last-ch 53)
              true
              (if (>= last-ch 97)
                (< last-ch 121)
                false))]
          [bucket : ExprList
            (if low?
              seen-lo
              seen-hi)]
          [bucket-len : i64 (expr-list-length bucket)]
          [j : i64 0]
          ;; Unique column names keep Views/ViewsMut and view/view-mut disjoint.
          (while (< j bucket-len)
            (if (string-eq
              field-name
              (expr-string-value (expr-list-nth bucket j)))
              (comptime.error-at
                field-span
                (comptime.string-append
                  "soa: flattened column name `"
                  (comptime.string-append
                    field-name
                    (comptime.string-append
                      "` collides between `"
                      (comptime.string-append
                        field-path
                        (comptime.string-append
                          "` and `"
                          (comptime.string-append
                            (expr-string-value (expr-list-nth bucket (+ j 1)))
                            "`")))))))
              unit)
            (set! j (+ j 2)))
          (set!
            bucket
            (expr-list-cons
              (expr-string field-name)
              (expr-list-cons (expr-string field-path) bucket)))
          (if low?
            (set! seen-lo bucket)
            (set! seen-hi bucket))
          (set!
            col-fields
            (expr-list-cons
              `(,(expr-var col-name) (__tl_dyn-array ,field-type))
              col-fields))
          (set!
            offset-fields
            (expr-list-cons `(,(expr-var off-name) i64) offset-fields))
          (set!
            stagger-places
            (expr-list-cons
              `(set!
                ,off-field
                (place-staggered!
                  (&mut st)
                  (checked-bytes cap ,elem-bytes-expr)))
              stagger-places))
          (set!
            tight-places
            (expr-list-cons
              `(set!
                ,off-field
                (place-tight! (&mut st) (checked-bytes cap ,elem-bytes-expr)))
              tight-places))
          (set! empty-cols (expr-list-cons `(__tl_make-array) empty-cols))
          (set!
            col-descriptors
            (expr-list-cons
              `(let
                [words : (Array u64 2)
                  (array (+ base (cast ,off-field : u64)) (cast cap : u64))]
                (unsafe
                  (ptr-read
                    (ptr-cast
                      (ptr-addr-of words)
                      : (Ptr (__tl_dyn-array ,field-type))))))
              col-descriptors))
          (set!
            copy-cols
            (expr-list-cons
              `(begin
                (set! i 0)
                (while (< i live)
                  (set! (array-ref ,next-col i) (array-ref ,soa-col i))
                  (set! i (+ i 1))))
              copy-cols))
          (set!
            replace-cols
            (expr-list-cons `(set! ,soa-col ,next-col) replace-cols))
          (set!
            writes
            (expr-list-cons
              `(set! (array-ref ,soa-col index) ,record-field)
              writes))
          (set!
            record-writes
            (expr-list-cons (expr-list-nth leaves (+ base 5)) record-writes))
          (set!
            shared-view-fields
            (expr-list-cons
              `(,(expr-var field-name) (& source (Slice ,field-type)))
              shared-view-fields))
          (set!
            mut-view-fields
            (expr-list-cons
              `(,(expr-var field-name) (&mut source (Slice ,field-type)))
              mut-view-fields))
          (set!
            shared-view-args
            (expr-list-cons `(slice-view (& ,soa-col) 0 count) shared-view-args))
          (set!
            mut-view-args
            (expr-list-cons
              `(slice-mut-view (&mut ,soa-col) 0 count)
              mut-view-args))
          (set!
            views
            (expr-list-cons
              `(define (,(expr-var (comptime.string-append field-name "-view"))
                [s : (& source Soa)]) : (& source (Slice ,field-type))
                (slice-view (& ,soa-col) 0 s.len))
              (expr-list-cons
                `(define (,(expr-var
                    (comptime.string-append field-name "-view-mut"))
                  [s : (&mut source Soa)]) : (&mut source (Slice ,field-type))
                  (let
                    [count : i64 s.len]
                    (slice-mut-view (&mut ,soa-col) 0 count)))
                views)))
          (set! record-bytes `(+ ,elem-bytes-expr ,record-bytes))
          (set! first-col soa-col)
          (set! leaf-i (+ leaf-i 1))))
      (let
        [wide? : bool (>= leaf-count 8)]
        [used-sets-field : ExprList
          (if wide?
            (expr-list-cons `(used-sets u64) (expr-list-empty))
            (expr-list-empty))]
        [layout-state-init : Expr
          (if wide?
            `(LayoutState 0 (cast 0 : u64))
            `(LayoutState 0))]
        [stagger-defs : ExprList
          (if wide?
            (expr-list-cons
              `(define (round-up-64 [n : i64]) : i64
                (cast
                  (bit-and
                    (cast (checked_size.add n 63) : u64)
                    (bit-not (cast 63 : u64)))
                  : i64))
              (expr-list-cons
                `(define (place-staggered!
                  [st : (&mut st LayoutState)]
                  [col-bytes : i64]) : i64
                  (let
                    [off : i64 (round-up-64 st.off)]
                    [used : u64 st.used-sets]
                    [all-sets : u64 (bit-not (cast 0 : u64))]
                    (when (= used all-sets) (set! used (cast 0 : u64)))
                    (let
                      [set-idx : u64
                        (bit-and (shr (cast off : u64) 6) (cast 63 : u64))]
                      (while (!=
                        (bit-and used (shl (cast 1 : u64) set-idx))
                        (cast 0 : u64))
                        (set! off (checked_size.add off 64))
                        (set!
                          set-idx
                          (bit-and (+ set-idx (cast 1 : u64)) (cast 63 : u64))))
                      (set!
                        st.used-sets
                        (bit-or used (shl (cast 1 : u64) set-idx)))
                      (set! st.off (checked_size.add off col-bytes))
                      off)))
                (expr-list-empty)))
            (expr-list-empty))]
        [stagger-init : Expr
          (if wide?
            `(> (checked-bytes cap (record-bytes)) 4096)
            `(let
              [_raw : i64 (checked-bytes cap (record-bytes))]
              false))]
        [place-body : Expr
          (if wide?
            `(if stagger?
              (begin
                ,@stagger-places)
              (begin
                ,@tight-places))
            `(begin
              ,@tight-places))]
        [record-expr : Expr
          `(let
            [record : ,T (array-ref (make-array ,T 1) 0)]
            ,@record-writes
            record)]
        `(begin
          (module ,(expr-var module-name-text))
          (import stdlib.checked_size as checked_size)
          ;; Invariant: no fixed generated name ends in -view or -view-mut,
          ;; keeping every per-column helper disjoint by construction.
          ;; The fields stay public so code outside the module can zero-init
          ;; `(make-array Soa 1)` and embed `Soa` (same ZII rule as non-cleanup
          ;; `stdlib.vector.Vec`, #10945). Safe code cannot forge `(__tl_dyn-array T)`
          ;; pointers, and every view, read, write, and growth step below stays
          ;; safe and bounds-checked against each column's own length, never
          ;; trusting `len` alone. `backing` stays owned directly on `Soa` so
          ;; arena reclamation and region/escape checks track the allocated block.
          (defstruct Soa
            (backing (__tl_dyn-array u64))
            ,@col-fields
            (len i64))
          (defstruct LayoutOffsets
            (:opaque)
            ,@offset-fields)
          (defstruct LayoutState
            (:opaque)
            (off i64)
            ,@used-sets-field)
          ;; Bytes one record occupies across every field column.
          (define (record-bytes) : i64
            ,record-bytes)
          ;; Abort unless `count` records fit every column's raw byte span.
          (define (check-count [count : i64]) : i64
            (checked_size.elements count (record-bytes)))
          ;; Checked byte span for `count` elements of `elem-bytes` bytes.
          (define (checked-bytes [count : i64] [elem-bytes : i64]) : i64
            (* (checked_size.elements count elem-bytes) elem-bytes))
          (define (round-up-8 [n : i64]) : i64
            (cast
              (bit-and
                (cast (checked_size.add n 7) : u64)
                (bit-not (cast 7 : u64)))
              : i64))
          (define (place-tight! [st : (&mut st LayoutState)] [col-bytes : i64]) : i64
            (let
              [off : i64 (round-up-8 st.off)]
              (set! st.off (checked_size.add off col-bytes))
              off))
          ,@stagger-defs
          ;; The only unsafe helper in the generated module: forms each column
          ;; descriptor `(data = base + off_k, len = cap)` inside `backing` and
          ;; keeps `backing` owned directly on the returned `Soa`.
          (unsafe
            (define (build-soa
              [backing : (__tl_dyn-array u64)]
              [cap : i64]
              [align64 : bool]
              [offsets : (& offsets LayoutOffsets)]) : Soa
              (let
                [raw : u64
                  (unsafe
                    (ptr->int (__tl_array-data backing)))]
                [base : u64
                  (if align64
                    (bit-and (+ raw (cast 63 : u64)) (bit-not (cast 63 : u64)))
                    raw)]
                (Soa backing ,@col-descriptors 0))))
          (define (with-capacity [cap : i64]) : Soa
            (let
              [stagger? : bool ,stagger-init]
              (if (= cap 0)
                (Soa (__tl_make-array) ,@empty-cols 0)
                (let
                  [st : LayoutState ,layout-state-init]
                  [offsets : LayoutOffsets
                    (array-ref (make-array LayoutOffsets 1) 0)]
                  ,place-body
                  (let
                    [backing-bytes : i64
                      (if stagger?
                        (checked_size.add st.off 56)
                        st.off)]
                    [words : i64 (/ (checked_size.add backing-bytes 7) 8)]
                    [_checked : i64 (checked_size.elements words 8)]
                    [backing : (__tl_dyn-array u64) (__tl_make-array u64 words)]
                    (unsafe
                      (build-soa backing cap stagger? (& offsets))))))))
          (define (new) : Soa
            (with-capacity 4))
          ;; Every field column holds the same live prefix `0..len`.
          (define (len [s : (& s Soa)]) : i64
            s.len)
          ;; Logical record capacity, never including alignment or stagger padding.
          (define (capacity [s : (& s Soa)]) : i64
            (array-length ,first-col))
          (define (check-index [s : (& s Soa)] [index : i64]) : unit
            (when
              (or (< index 0) (>= index s.len) (>= index (capacity s)))
              (stdlib.soa.tl_oob_abort)))
          ;; Grow safely into a fresh staggered allocation, doubling `0 -> 4`
          ;; and `cap -> cap * 2` (or `min-cap` when a bulk reserve needs more).
          (define (grow-to! [s : (&mut s Soa)] [min-cap : i64]) : unit
            (let
              [old-cap : i64 (array-length ,first-col)]
              [live : i64 s.len]
              (when
                (> (cast live : u64) (cast old-cap : u64))
                (stdlib.soa.tl_oob_abort))
              (when
                (< old-cap min-cap)
                (let
                  [doubled : i64
                    (if (< old-cap 1)
                      4
                      (checked_size.add old-cap old-cap))]
                  [new-cap : i64
                    (if (< doubled min-cap)
                      min-cap
                      doubled)]
                  [next : Soa (with-capacity new-cap)]
                  [i : i64 0]
                  ,@copy-cols
                  ;; The region checker sees the new allocation reach `s` here.
                  (set! s.backing next.backing)
                  ,@replace-cols))))
          (define (push-ref! [s : (&mut s Soa)] [record : ,T]) : unit
            (let
              [index : i64 s.len]
              [cap : i64 (array-length ,first-col)]
              (when
                (> (cast index : u64) (cast cap : u64))
                (stdlib.soa.tl_oob_abort))
              (let
                [next-len : i64 (checked_size.add index 1)]
                (check-count next-len)
                (when (= index cap) (grow-to! s next-len))
                ,@writes
                (set! s.len next-len))))
          (define (get [s : (& s Soa)] [index : i64]) : ,T
            (check-index s index)
            ,record-expr)
          (define (set-ref! [s : (&mut s Soa)] [index : i64] [record : ,T]) : unit
            (check-index s index)
            ,@writes)
          ;; Append AoS records after proving the final length is representable
          ;; and reserving the required capacity once up front.
          (define (extend-from-slice-ref!
            [s : (&mut s Soa)]
            [records : (& records (Slice ,T))]) : unit
            (let
              [count : i64 (array-length records)]
              [start : i64 s.len]
              [cap : i64 (array-length ,first-col)]
              (when
                (> (cast start : u64) (cast cap : u64))
                (stdlib.soa.tl_oob_abort))
              (let
                [final-len : i64 (checked_size.add start count)]
                [src : i64 0]
                (check-count final-len)
                (when (> final-len cap) (grow-to! s final-len))
                (while (< src count)
                  (let
                    [record : ,T (array-ref records src)]
                    [index : i64 (+ start src)]
                    ,@writes)
                  (set! src (+ src 1)))
                (set! s.len final-len))))
          ;; Write every record into `out` only when it holds exactly `len`.
          (define (copy-to-slice! [s : (& s Soa)] [out : (&mut out (Slice ,T))]) : unit
            (let
              [count : i64 s.len]
              [index : i64 0]
              (when (!= (array-length out) count) (stdlib.soa.tl_oob_abort))
              (while (< index count)
                (set! (array-ref out index) ,record-expr)
                (set! index (+ index 1)))))
          ,@views
          ;; Every field's view at once; field paths borrow disjointly, so a
          ;; kernel can read some fields while it writes others.
          (defstruct Views
            (:lifetimes source)
            ,@shared-view-fields)
          (defstruct ViewsMut
            (:lifetimes source)
            ,@mut-view-fields)
          (define (views [s : (& source Soa)]) : (Views source)
            (let
              [count : i64 s.len]
              (Views ,@shared-view-args)))
          (define (views-mut [s : (&mut source Soa)]) : (ViewsMut source)
            (let
              [count : i64 s.len]
              (ViewsMut ,@mut-view-args)))
          (defmacro (push! [place : Expr] [record : Expr]) : unit
            (expr-mut-call1 (expr-var ,push-helper-name) place record))
          (defmacro (,(comptime.expr-var "set!")
            [place : Expr]
            [index : Expr]
            [record : Expr]) : unit
            (expr-mut-call2 (expr-var ,set-helper-name) place index record))
          (defmacro (extend-from-slice! [place : Expr] [records : Expr]) : unit
            (expr-mut-call1 (expr-var ,extend-helper-name) place records)))))))