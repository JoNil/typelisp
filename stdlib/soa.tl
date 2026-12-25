;# Generated structure-of-arrays storage for Copy records.
;#
;# `(soa.soa T)` takes a nominal Copy struct whose fields are all scalars and
;# emits a module whose `Soa` stores all columns in one contiguous `u64` backing
;# buffer. Small tables (`<= 4096` raw bytes) and narrow records (`< 8` fields)
;# pack columns tightly at 8-byte offsets; larger wide tables (`>= 8` fields)
;# 64-byte-align the base and stagger columns across distinct L1D cache sets.
;#
;# Each field `f` gets `f-view` and `f-view-mut`, returning borrowed `Slice`
;# views over the live prefix of that field. Views borrow the `Soa` owner, so
;# `push!`, `set!`, or `extend-from-slice!` are rejected while a view is live,
;# and `foreach` iterates a view like any hand-written Slice. `capacity` returns
;# the exact logical record capacity, excluding padding.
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

;: Bounds trap shared by generated record and bulk-conversion checks.
(extern (tl_oob_abort) : never)

;: Emit a generated structure-of-arrays module for the Copy record `T`.
;:
;: Every field must have a scalar kind (`i64`..`u8`, `f64`, `f32`, `bool`, or
;: `char`). Cleanup-owning records, empty records, and records with owner,
;: reference, array, nested-record, or function fields are rejected at
;: expansion time with the record and field named in the diagnostic.
(defmacro (soa [T : type (:kind struct)]) : Module
  (let
    [type-name : String (type-nominal-name T)]
    [count : i64 (struct-field-count T)]
    (if (type-cleanup-owning? T)
      (comptime-error
        (comptime.string-append
          "soa: record `"
          (comptime.string-append
            type-name
            "` is not a Copy record: it declares cleanup")))
      unit)
    (if (< count 1)
      (comptime-error
        (comptime.string-append
          "soa: record `"
          (comptime.string-append type-name "` has no fields")))
      unit)
    (let
      [module-name-text : String
        (comptime.string-append "stdlib.soa.generated." (type-key T))]
      [module-name : Expr (expr-var module-name-text)]
      [push-helper-name : Expr
        (comptime.expr-string
          (comptime.string-append module-name-text ".push-ref!"))]
      [set-helper-name : Expr
        (comptime.expr-string
          (comptime.string-append module-name-text ".set-ref!"))]
      [extend-helper-name : Expr
        (comptime.expr-string
          (comptime.string-append module-name-text ".extend-from-slice-ref!"))]
      [col-fields : comptime.ExprList (comptime.expr-list-empty)]
      [offset-fields : comptime.ExprList (comptime.expr-list-empty)]
      [stagger-places : comptime.ExprList (comptime.expr-list-empty)]
      [tight-places : comptime.ExprList (comptime.expr-list-empty)]
      [empty-cols : comptime.ExprList (comptime.expr-list-empty)]
      [col-descriptors : comptime.ExprList (comptime.expr-list-empty)]
      [copy-cols : comptime.ExprList (comptime.expr-list-empty)]
      [replace-cols : comptime.ExprList (comptime.expr-list-empty)]
      [writes : comptime.ExprList (comptime.expr-list-empty)]
      [extend-writes : comptime.ExprList (comptime.expr-list-empty)]
      [record-writes : comptime.ExprList (comptime.expr-list-empty)]
      [views : comptime.ExprList (comptime.expr-list-empty)]
      [shared-view-fields : comptime.ExprList (comptime.expr-list-empty)]
      [mut-view-fields : comptime.ExprList (comptime.expr-list-empty)]
      [shared-view-args : comptime.ExprList (comptime.expr-list-empty)]
      [mut-view-args : comptime.ExprList (comptime.expr-list-empty)]
      [record-bytes : Expr `0]
      ;; The loop ends on field 0, whose descriptor length is logical capacity.
      [first-col : Expr `unit]
      [index : i64 (- count 1)]
      ;; Walk fields last to first so consing keeps declaration order.
      (while (>= index 0)
        (let
          [field-name : String (struct-field-name T index)]
          [field-type : Expr (struct-field-type T index)]
          [kind : String (type-kind field-type)]
          ;; Each scalar kind maps to its exact byte width as a literal Expr
          ;; so the macro stays on the native TLCI path; unsupported kinds are
          ;; rejected here with the record and field named.
          [elem-bytes-expr : Expr
            (match kind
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
                (comptime-error
                  (comptime.string-append
                    "soa: field `"
                    (comptime.string-append
                      type-name
                      (comptime.string-append
                        "."
                        (comptime.string-append
                          field-name
                          (comptime.string-append
                            "` has unsupported type kind `"
                            (comptime.string-append
                              kind
                              "`; generated SoA fields must be Copy scalars")))))))])]
          [index-text : String (comptime.int->string index)]
          [col-name : String (comptime.string-append "col-" index-text)]
          [off-name : String (comptime.string-append "off-" index-text)]
          [col-var : Expr (expr-var col-name)]
          [off-var : Expr (expr-var off-name)]
          [soa-col : Expr (comptime.expr-struct-get `s col-name)]
          [next-col : Expr (comptime.expr-struct-get `next col-name)]
          [off-field : Expr (comptime.expr-struct-get `offsets off-name)]
          [field : Expr (expr-var field-name)]
          [record-field : Expr (comptime.expr-struct-get `record field-name)]
          [view-name : Expr
            (expr-var (comptime.string-append field-name "-view"))]
          [view-mut-name : Expr
            (expr-var (comptime.string-append field-name "-view-mut"))]
          (set!
            col-fields
            (comptime.expr-list-cons
              `(,col-var (__tl_dyn-array ,field-type))
              col-fields))
          (set!
            offset-fields
            (comptime.expr-list-cons `(,off-var i64) offset-fields))
          (set!
            stagger-places
            (comptime.expr-list-cons
              `(set!
                ,off-field
                (place-staggered!
                  (&mut st)
                  (checked-bytes cap ,elem-bytes-expr)))
              stagger-places))
          (set!
            tight-places
            (comptime.expr-list-cons
              `(set!
                ,off-field
                (place-tight! (&mut st) (checked-bytes cap ,elem-bytes-expr)))
              tight-places))
          (set!
            empty-cols
            (comptime.expr-list-cons `(__tl_make-array) empty-cols))
          (set!
            col-descriptors
            (comptime.expr-list-cons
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
            (comptime.expr-list-cons
              `(begin
                (set! i 0)
                (while (< i live)
                  (set! (array-ref ,next-col i) (array-ref ,soa-col i))
                  (set! i (+ i 1))))
              copy-cols))
          (set!
            replace-cols
            (comptime.expr-list-cons `(set! ,soa-col ,next-col) replace-cols))
          (set!
            writes
            (comptime.expr-list-cons
              `(set! (array-ref ,soa-col index) ,record-field)
              writes))
          (set!
            extend-writes
            (comptime.expr-list-cons
              `(set! (array-ref ,soa-col dst) ,record-field)
              extend-writes))
          (set!
            record-writes
            (comptime.expr-list-cons
              `(set! ,record-field (array-ref ,soa-col index))
              record-writes))
          (set!
            shared-view-fields
            (comptime.expr-list-cons
              `(,field (& source (Slice ,field-type)))
              shared-view-fields))
          (set!
            mut-view-fields
            (comptime.expr-list-cons
              `(,field (&mut source (Slice ,field-type)))
              mut-view-fields))
          (set!
            shared-view-args
            (comptime.expr-list-cons
              `(slice-view (& ,soa-col) 0 count)
              shared-view-args))
          (set!
            mut-view-args
            (comptime.expr-list-cons
              `(slice-mut-view (&mut ,soa-col) 0 count)
              mut-view-args))
          (set!
            views
            (comptime.expr-list-cons
              `(define (,view-name [s : (& source Soa)]) : (&
                  source
                  (Slice ,field-type))
                (slice-view (& ,soa-col) 0 s.len))
              (comptime.expr-list-cons
                `(define (,view-mut-name [s : (&mut source Soa)]) : (&mut
                    source
                    (Slice ,field-type))
                  (let
                    [count : i64 s.len]
                    (slice-mut-view (&mut ,soa-col) 0 count)))
                views)))
          (set! record-bytes `(+ ,elem-bytes-expr ,record-bytes))
          (set! first-col soa-col)
          (set! index (- index 1))))
      (let
        [wide? : bool (>= count 8)]
        [used-sets-field : comptime.ExprList
          (if wide?
            (comptime.expr-list-cons
              `(used-sets u64)
              (comptime.expr-list-empty))
            (comptime.expr-list-empty))]
        [layout-state-init : Expr
          (if wide?
            `(LayoutState 0 (cast 0 : u64))
            `(LayoutState 0))]
        [stagger-defs : comptime.ExprList
          (if wide?
            (comptime.expr-list-cons
              `(define (round-up-64 [n : i64]) : i64
                (cast
                  (bit-and
                    (cast (checked_size.add n 63) : u64)
                    (bit-not (cast 63 : u64)))
                  : i64))
              (comptime.expr-list-cons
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
                (comptime.expr-list-empty)))
            (comptime.expr-list-empty))]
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
        ;; Every field is a scalar, so zeroed storage is a valid record and
        ;; no constructor lookup is needed in the generated module.
        [record-expr : Expr
          `(let
            [record : ,T (array-ref (make-array ,T 1) 0)]
            ,@record-writes
            record)]
        `(begin
          (module ,module-name)
          (import stdlib.checked_size as checked_size)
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
                [index : i64 0]
                (check-count final-len)
                (when (> final-len cap) (grow-to! s final-len))
                (while (< index count)
                  (let
                    [record : ,T (array-ref records index)]
                    [dst : i64 (+ start index)]
                    ,@extend-writes)
                  (set! index (+ index 1)))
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