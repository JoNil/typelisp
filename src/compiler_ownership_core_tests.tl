;; Ownership graph regression tests. Source normalization is not exercised here.
(import compiler_ownership_core as own)
(import compiler_ownership_dump as dump)
(import compiler_dirty_arena_test_support as dirty_support)
(import stdlib.string)
(import stdlib.test)

(define (ownership-test-id) : own.OwnershipBodyId
  (own.OwnershipBodyId (cast 11 : u64) (cast 3 : u64) (cast 2 : u64)))

(define (ownership-test-type-id [index : i64]) : own.OwnershipTypeId
  (own.OwnershipTypeId (ownership-test-id) index))

(define (ownership-test-place-id [index : i64]) : own.OwnershipPlaceId
  (own.OwnershipPlaceId (ownership-test-id) index))

(define (ownership-test-block-id [index : i64]) : own.OwnershipBlockId
  (own.OwnershipBlockId (ownership-test-id) index))

(define (ownership-test-source [line : i64]) : own.OwnershipSource
  (own.OwnershipSource
    (own.ownership-body-path "ownership-fixture.tl")
    line
    3
    (own.ownership-expansion-frame 0 1 2 3 4 5 6 7)))

;; Two operands parse as the type/length form when the first is nominal syntax.
(define (ownership-test-fields [first : i64] [second : i64]) : (__tl_dyn-array
    own.OwnershipTypeId)
  (let
    [out
      : (__tl_dyn-array own.OwnershipTypeId)
      ;; lint-allow: prefer-dynamic-array-literal
      (__tl_make-array own.OwnershipTypeId 2)]
    (set! (array-ref out 0) (ownership-test-type-id first))
    (set! (array-ref out 1) (ownership-test-type-id second))
    out))

(define (ownership-test-local [type-id : i64] [parameter? : bool]) : own.OwnershipLocal
  (own.OwnershipLocal type-id parameter?))

(define (ownership-test-place
  [local : i64]
  [type-id : i64]
  [parent : i64]
  [field : i64]) : own.OwnershipPlace
  (own.OwnershipPlace
    local
    type-id
    (if (< parent 0)
      -1
      parent)
    (if (< parent 0)
      -1
      field)))

(define (ownership-test-sources [count : i64] [line : i64]) : (__tl_dyn-array
    own.OwnershipSource)
  (let
    [out : (__tl_dyn-array own.OwnershipSource)
      (__tl_make-array own.OwnershipSource count)]
    [i : i64 0]
    (while (< i count)
      (set! (array-ref out i) (ownership-test-source line))
      (set! i (+ i 1)))
    out))

;; Places: root=0, head=1, tail=2, tail.left=3, tail.right=4,
;; separate shadow binding=5, Boolean condition=6. No source name is an ID.
(define (ownership-test-body [blocks : (__tl_dyn-array own.OwnershipBlock)]) : own.OwnershipBody
  (let
    [types : (__tl_dyn-array own.OwnershipType)
      (__tl_make-array own.OwnershipType 4)]
    [locals : (__tl_dyn-array own.OwnershipLocal)
      (__tl_make-array own.OwnershipLocal 3)]
    [local-sources : (__tl_dyn-array own.OwnershipSource)
      (ownership-test-sources 3 1)]
    [places : (__tl_dyn-array own.OwnershipPlace)
      (__tl_make-array own.OwnershipPlace 7)]
    [place-sources : (__tl_dyn-array own.OwnershipSource)
      (__tl_make-array own.OwnershipSource 7)]
    [block-sources : (__tl_dyn-array own.OwnershipSource)
      (ownership-test-sources (array-length blocks) 40)]
    (set!
      (array-ref types 0)
      (own.OwnershipType own.OwnershipTypeKind.Scalar false))
    (set!
      (array-ref types 1)
      (own.OwnershipType own.OwnershipTypeKind.Boolean true))
    (set!
      (array-ref types 2)
      (own.OwnershipType
        (own.OwnershipTypeKind.Product
          (own.OwnershipTypeIds (ownership-test-fields 0 0)))
        false))
    (set!
      (array-ref types 3)
      (own.OwnershipType
        (own.OwnershipTypeKind.Product
          (own.OwnershipTypeIds (ownership-test-fields 0 2)))
        false))
    (set! (array-ref locals 0) (ownership-test-local 3 true))
    (set! (array-ref locals 1) (ownership-test-local 0 false))
    (set! (array-ref locals 2) (ownership-test-local 1 true))
    (set! (array-ref places 0) (ownership-test-place 0 3 -1 0))
    (set! (array-ref places 1) (ownership-test-place 0 0 0 0))
    (set! (array-ref places 2) (ownership-test-place 0 2 0 1))
    (set! (array-ref places 3) (ownership-test-place 0 0 2 0))
    (set! (array-ref places 4) (ownership-test-place 0 0 2 1))
    (set! (array-ref places 5) (ownership-test-place 1 0 -1 0))
    (set! (array-ref places 6) (ownership-test-place 2 1 -1 0))
    (set! (array-ref place-sources 0) (ownership-test-source 2))
    (set! (array-ref place-sources 1) (ownership-test-source 2))
    (set! (array-ref place-sources 2) (ownership-test-source 3))
    (set! (array-ref place-sources 3) (ownership-test-source 2))
    (set! (array-ref place-sources 4) (ownership-test-source 3))
    (set! (array-ref place-sources 5) (ownership-test-source 2))
    (set! (array-ref place-sources 6) (ownership-test-source 2))
    (own.OwnershipBody
      (ownership-test-id)
      types
      locals
      local-sources
      places
      place-sources
      (__tl_make-array own.OwnershipLoan 0)
      (__tl_make-array own.OwnershipSource 0)
      (__tl_make-array own.OwnershipCleanup 0)
      (__tl_make-array own.OwnershipObligation 0)
      blocks
      block-sources
      (ownership-test-block-id 0))))

(define (ownership-test-op [kind : i64] [place : i64] [line : i64]) : own.OwnershipInstruction
  (let
    [_line : i64 line]
    (match kind
      [0 (own.OwnershipInstruction.Read place)]
      [1 (own.OwnershipInstruction.Assign place)]
      [2 (own.OwnershipInstruction.Consume place)]
      [3 (own.OwnershipInstruction.Invalidate place)]
      [_
        (own.OwnershipInstruction.Unsupported "unclassified fixture operation")])))

(define (ownership-test-return) : own.OwnershipTerminator
  (own.OwnershipTerminator.Return
    (own.OwnershipPlaceIds (__tl_make-array i64 0))))

(define (ownership-test-return-place [place : i64]) : own.OwnershipTerminator
  (let
    [uses : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (set! (array-ref uses 0) place)
    (own.OwnershipTerminator.Return (own.OwnershipPlaceIds uses))))

(define (ownership-test-block
  [instructions : (__tl_dyn-array own.OwnershipInstruction)]
  [terminator : own.OwnershipTerminator]) : own.OwnershipBlock
  (let
    [count : i64 (array-length instructions)]
    [sources : (__tl_dyn-array own.OwnershipSource)
      (__tl_make-array own.OwnershipSource count)]
    [i : i64 0]
    (while (< i count)
      (set! (array-ref sources i) (ownership-test-source (+ 10 i)))
      (set! i (+ i 1)))
    (own.OwnershipBlock instructions sources terminator)))

(define (ownership-test-instructions1 [a : own.OwnershipInstruction]) : (__tl_dyn-array
    own.OwnershipInstruction)
  (__tl_make-array a))

(define (ownership-test-instructions2
  [a : own.OwnershipInstruction]
  [b : own.OwnershipInstruction]) : (__tl_dyn-array own.OwnershipInstruction)
  (let
    [out : (__tl_dyn-array own.OwnershipInstruction)
      (__tl_make-array own.OwnershipInstruction 2)]
    (set! (array-ref out 0) a)
    (set! (array-ref out 1) b)
    out))

(define (ownership-test-single
  [instructions : (__tl_dyn-array own.OwnershipInstruction)]
  [terminator : own.OwnershipTerminator]) : own.OwnershipBody
  (let
    [blocks : (__tl_dyn-array own.OwnershipBlock)
      (__tl_make-array own.OwnershipBlock 1)]
    (set! (array-ref blocks 0) (ownership-test-block instructions terminator))
    (ownership-test-body blocks)))

(define (ownership-test-ok? [body : own.OwnershipBody]) : bool
  (match (own.ownership-check (& body) (own.ownership-default-limits))
    [(own.OwnershipResult.Ok) true]
    [(own.OwnershipResult.Err _) false]))

(define (ownership-test-kind-code [kind : (& kind own.OwnershipFailureKind)]) : i64
  (match kind
    [(own.OwnershipFailureKind.Structural) 0]
    [(own.OwnershipFailureKind.Unsupported) 1]
    [(own.OwnershipFailureKind.Uninitialized) 2]
    [(own.OwnershipFailureKind.Loan) 4]
    [(own.OwnershipFailureKind.Cleanup) 5]
    [(own.OwnershipFailureKind.Resource) 3]))

(define (ownership-test-result-matches?
  [result : own.OwnershipResult]
  [kind : i64]
  [block : i64]
  [instruction : i64]
  [place : i64]) : bool
  (match (& result)
    [(own.OwnershipResult.Ok) false]
    [(own.OwnershipResult.Err error)
      (and
        (= (ownership-test-kind-code (& error.kind)) kind)
        (= error.block block)
        (= error.instruction instruction)
        (= error.place place)
        (> error.source.line 0)
        (> (string.string-length (& error.message)) 0))]))

(define (ownership-test-error?
  [body : own.OwnershipBody]
  [kind : i64]
  [block : i64]
  [instruction : i64]
  [place : i64]) : bool
  (ownership-test-result-matches?
    (own.ownership-check (& body) (own.ownership-default-limits))
    kind
    block
    instruction
    place))

(define (ownership-test-place-transfers?) : bool
  (and
    ;; A moved nested child invalidates the parent but leaves its sibling live.
    (ownership-test-error?
      (ownership-test-single
        (ownership-test-instructions2
          (ownership-test-op 2 3 10)
          (ownership-test-op 0 0 11))
        (ownership-test-return))
      2
      0
      1
      0)
    (ownership-test-ok?
      (ownership-test-single
        (ownership-test-instructions2
          (ownership-test-op 2 3 10)
          (ownership-test-op 0 4 11))
        (ownership-test-return)))
    ;; Repair only the missing child; all aggregate ancestors become readable.
    (ownership-test-ok?
      (ownership-test-single
        (ownership-test-instructions2
          (ownership-test-op 2 3 10)
          (ownership-test-op 1 3 11))
        (ownership-test-return-place 0)))
    (ownership-test-ok?
      (ownership-test-single
        (ownership-test-instructions2
          (ownership-test-op 2 0 10)
          (ownership-test-op 1 0 11))
        (ownership-test-return-place 0)))
    ;; One child cannot repair its moved sibling or a moved whole parent.
    (ownership-test-error?
      (ownership-test-single
        (ownership-test-instructions2
          (ownership-test-op 2 0 10)
          (ownership-test-op 1 3 11))
        (ownership-test-return-place 0))
      2
      0
      2
      0)
    (ownership-test-error?
      (ownership-test-single
        (ownership-test-instructions2
          (ownership-test-op 2 3 10)
          (ownership-test-op 1 5 11))
        (ownership-test-return-place 3))
      2
      0
      2
      3)
    (ownership-test-error?
      (ownership-test-single
        (ownership-test-instructions1 (ownership-test-op 0 5 10))
        (ownership-test-return))
      2
      0
      0
      5)
    ;; Copy consumption preserves its source; raw invalidation does not.
    (ownership-test-ok?
      (ownership-test-single
        (ownership-test-instructions1 (ownership-test-op 2 6 10))
        (ownership-test-return-place 6)))
    (ownership-test-error?
      (ownership-test-single
        (ownership-test-instructions1 (ownership-test-op 3 6 10))
        (ownership-test-return-place 6))
      2
      0
      1
      6)))

;; mode 0: normal moved arm; 1: returning moved arm; 2: aborting moved arm;
;; 3: move and reinitialize arm; 4: returning arm retains the moved owner.
(define (ownership-test-branch-body [mode : i64]) : own.OwnershipBody
  (let
    [blocks : (__tl_dyn-array own.OwnershipBlock)
      (__tl_make-array own.OwnershipBlock 4)]
    (set!
      (array-ref blocks 0)
      (ownership-test-block
        (__tl_make-array own.OwnershipInstruction 0)
        (own.OwnershipTerminator.Branch 6 1 2)))
    (set!
      (array-ref blocks 1)
      (ownership-test-block
        (if (= mode 3)
          (ownership-test-instructions2
            (ownership-test-op 2 3 10)
            (ownership-test-op 1 3 11))
          (ownership-test-instructions1 (ownership-test-op 2 3 10)))
        (match mode
          [1 (ownership-test-return)]
          [2 own.OwnershipTerminator.Abort]
          [4 (ownership-test-return-place 0)]
          [_ (own.OwnershipTerminator.Goto 3)])))
    (set!
      (array-ref blocks 2)
      (ownership-test-block
        (__tl_make-array own.OwnershipInstruction 0)
        (own.OwnershipTerminator.Goto 3)))
    (set!
      (array-ref blocks 3)
      (ownership-test-block
        (ownership-test-instructions1 (ownership-test-op 0 0 20))
        (ownership-test-return)))
    (ownership-test-body blocks)))

(define (ownership-test-branches?) : bool
  (and
    (ownership-test-error? (ownership-test-branch-body 0) 2 3 0 0)
    (ownership-test-ok? (ownership-test-branch-body 1))
    (ownership-test-ok? (ownership-test-branch-body 2))
    (ownership-test-ok? (ownership-test-branch-body 3))
    (ownership-test-error? (ownership-test-branch-body 4) 2 1 1 0)))

(define (ownership-test-loop-body [reinitialize? : bool] [read-after? : bool]) : own.OwnershipBody
  (let
    [blocks : (__tl_dyn-array own.OwnershipBlock)
      (__tl_make-array own.OwnershipBlock 3)]
    (set!
      (array-ref blocks 0)
      (ownership-test-block
        (__tl_make-array own.OwnershipInstruction 0)
        (own.OwnershipTerminator.Branch 6 1 2)))
    (set!
      (array-ref blocks 1)
      (ownership-test-block
        (if reinitialize?
          (ownership-test-instructions2
            (ownership-test-op 2 3 10)
            (ownership-test-op 1 3 11))
          (ownership-test-instructions1 (ownership-test-op 2 3 10)))
        (if read-after?
          (own.OwnershipTerminator.Goto 2)
          (own.OwnershipTerminator.Goto 0))))
    (set!
      (array-ref blocks 2)
      (ownership-test-block
        (__tl_make-array own.OwnershipInstruction 0)
        (if read-after?
          (ownership-test-return-place 0)
          (ownership-test-return))))
    (ownership-test-body blocks)))

(define (ownership-test-loops?) : bool
  (and
    (ownership-test-error? (ownership-test-loop-body false false) 2 1 0 3)
    (ownership-test-ok? (ownership-test-loop-body true false))
    (ownership-test-error? (ownership-test-loop-body false true) 2 2 0 0)
    (ownership-test-ok? (ownership-test-loop-body true true))))

(define (ownership-test-transfer-body [copy? : bool] [read-source? : bool]) : own.OwnershipBody
  (ownership-test-single
    (ownership-test-instructions2
      (if copy?
        (own.OwnershipInstruction.Copy 3 5)
        (own.OwnershipInstruction.Move 3 5))
      (ownership-test-op
        0
        (if read-source?
          3
          5)
        11))
    (ownership-test-return)))

(define (ownership-test-explicit-transfers?) : bool
  (and
    (ownership-test-ok? (ownership-test-transfer-body false false))
    (ownership-test-error? (ownership-test-transfer-body false true) 2 0 1 3)
    (ownership-test-error? (ownership-test-transfer-body true false) 0 0 0 -1)
    (ownership-test-error?
      (ownership-test-single
        (ownership-test-instructions1 (own.OwnershipInstruction.Move 0 0))
        (ownership-test-return))
      0
      0
      0
      -1)))

(define (ownership-test-copy-transfer? [move? : bool]) : bool
  (let
    [body : own.OwnershipBody
      (ownership-test-single
        (ownership-test-instructions2
          (if move?
            (own.OwnershipInstruction.Move 6 5)
            (own.OwnershipInstruction.Copy 6 5))
          (ownership-test-op 0 6 11))
        (ownership-test-return-place 5))]
    (set! (array-ref body.locals 1) (ownership-test-local 1 false))
    (set! (array-ref body.places 5) (ownership-test-place 1 1 -1 0))
    (ownership-test-ok? body)))

(define (ownership-test-malformed-body [mode : i64]) : own.OwnershipBody
  (let
    [body : own.OwnershipBody
      (ownership-test-single
        (__tl_make-array own.OwnershipInstruction 0)
        (ownership-test-return))]
    (match mode
      [0
        (set!
          body.entry
          (own.OwnershipBlockId
            (own.OwnershipBodyId (cast 12 : u64) (cast 3 : u64) (cast 2 : u64))
            0))]
      [1
        (set!
          body.entry
          (own.OwnershipBlockId
            (own.OwnershipBodyId (cast 11 : u64) (cast 4 : u64) (cast 2 : u64))
            0))]
      [2
        (set!
          body.entry
          (own.OwnershipBlockId
            (own.OwnershipBodyId (cast 11 : u64) (cast 3 : u64) (cast 3 : u64))
            0))]
      [3 (set! (array-ref body.places 3) (ownership-test-place 0 1 2 0))]
      [4 (set! (array-ref body.places 3) (ownership-test-place 0 0 2 1))]
      [5
        (set!
          (array-ref body.types 3)
          (own.OwnershipType
            (own.OwnershipTypeKind.Product
              (own.OwnershipTypeIds (ownership-test-fields 0 2)))
            true))]
      [6 (set! (array-ref body.locals 0) (ownership-test-local 99 true))]
      [_ (set! body.entry (ownership-test-block-id 99))])
    body))

(define (ownership-test-missing-field-body) : own.OwnershipBody
  (let
    [body : own.OwnershipBody
      (ownership-test-single
        (__tl_make-array own.OwnershipInstruction 0)
        (ownership-test-return))]
    [fields : (__tl_dyn-array own.OwnershipTypeId)
      (__tl_make-array own.OwnershipTypeId 3)]
    (set! (array-ref fields 0) (ownership-test-type-id 0))
    (set! (array-ref fields 1) (ownership-test-type-id 0))
    (set! (array-ref fields 2) (ownership-test-type-id 0))
    (set!
      (array-ref body.types 2)
      (own.OwnershipType
        (own.OwnershipTypeKind.Product (own.OwnershipTypeIds fields))
        false))
    body))

(define (ownership-test-unsupported-body [terminator? : bool]) : own.OwnershipBody
  (let
    [blocks : (__tl_dyn-array own.OwnershipBlock)
      (__tl_make-array own.OwnershipBlock 2)]
    (set!
      (array-ref blocks 0)
      (ownership-test-block
        (__tl_make-array own.OwnershipInstruction 0)
        (ownership-test-return)))
    ;; Dead blocks remain structurally validated; they cannot hide new core ops.
    (set!
      (array-ref blocks 1)
      (ownership-test-block
        (if terminator?
          (__tl_make-array own.OwnershipInstruction 0)
          (ownership-test-instructions1 (ownership-test-op 4 0 10)))
        (if terminator?
          (own.OwnershipTerminator.Unsupported "unclassified fixture exit")
          (ownership-test-return))))
    (ownership-test-body blocks)))

(define (ownership-test-malformed?) : bool
  (and
    (ownership-test-error? (ownership-test-malformed-body 0) 0 -1 -1 -1)
    (ownership-test-error? (ownership-test-malformed-body 1) 0 -1 -1 -1)
    (ownership-test-error? (ownership-test-malformed-body 2) 0 -1 -1 -1)
    (ownership-test-error? (ownership-test-malformed-body 3) 0 -1 -1 3)
    (ownership-test-error? (ownership-test-malformed-body 4) 0 -1 -1 4)
    (ownership-test-error? (ownership-test-malformed-body 5) 0 -1 -1 -1)
    (ownership-test-error? (ownership-test-malformed-body 6) 0 -1 -1 -1)
    (ownership-test-error? (ownership-test-malformed-body 7) 0 -1 -1 -1)
    (ownership-test-error? (ownership-test-missing-field-body) 0 -1 -1 2)
    (ownership-test-error? (ownership-test-unsupported-body false) 1 1 0 -1)
    (ownership-test-error? (ownership-test-unsupported-body true) 1 1 0 -1)))

(define (ownership-test-resource? [limits : own.OwnershipLimits]) : bool
  (let
    [body : own.OwnershipBody
      (ownership-test-single
        (ownership-test-instructions1 (ownership-test-op 0 0 10))
        (ownership-test-return))]
    (match (own.ownership-check (& body) limits)
      [(own.OwnershipResult.Err error-box)
        (let
          [error : (& error-box own.OwnershipFailure) (& (deref error-box))]
          (= (ownership-test-kind-code (& error.kind)) 3))]
      [_ false])))

(define (ownership-test-limits?) : bool
  (and
    (ownership-test-resource? (own.OwnershipLimits 6 1000 1000))
    (ownership-test-resource? (own.OwnershipLimits 1000 6 1000))
    (ownership-test-resource? (own.OwnershipLimits 1000 1000 1))
    (ownership-test-resource? (own.OwnershipLimits 1000 1000 100))
    (ownership-test-resource? (own.OwnershipLimits 1000 1000 0))))

(define (ownership-test-instruction-limit?) : bool
  (let
    [instructions : (__tl_dyn-array own.OwnershipInstruction)
      (__tl_make-array own.OwnershipInstruction 8)]
    [i : i64 0]
    (while (< i 8)
      (set! (array-ref instructions i) (ownership-test-op 0 6 (+ i 10)))
      (set! i (+ i 1)))
    (let
      [body : own.OwnershipBody
        (ownership-test-single instructions (ownership-test-return))]
      (match (own.ownership-check (& body) (own.OwnershipLimits 7 1000 1000))
        [(own.OwnershipResult.Err error-box)
          (let
            [error : (& error-box own.OwnershipFailure) (& (deref error-box))]
            (and
              (= (ownership-test-kind-code (& error.kind)) 3)
              (= error.block 0)))]
        [_ false]))))

(define (ownership-test-dump?) : bool
  (let
    [first : own.OwnershipBody (ownership-test-branch-body 3)]
    [second : own.OwnershipBody (ownership-test-branch-body 3)]
    (match (dump.ownership-dump
      (& first)
      (own.ownership-default-limits)
      "ownership-fixture.tl")
      [(dump.OwnershipDumpResult.Ok first-text)
        (match (dump.ownership-dump
          (& second)
          (own.ownership-default-limits)
          "ownership-fixture.tl")
          [(dump.OwnershipDumpResult.Ok second-text)
            (and
              (string.eq (& first-text) (& second-text))
              (string.contains (& first-text) "scope 0.11:0.3:0.2 entry=bb0")
              (string.contains (& first-text) "%p3 : %t0 = %l0 field %p2 0")
              (string.contains (& first-text) "branch %p6 bb1 bb2")
              (string.contains (& first-text) "consume %p3")
              (string.contains (& first-text) "expansion=14:1|2|3|4|5|6|7;"))]
          [_ false])]
      [_ false])))

(define ownership-test-shared-provenance-path : String
  "shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/shared-provenance/")

(define (ownership-test-shared-provenance-source) : own.OwnershipSource
  (own.OwnershipSource
    (own.ownership-body-path (& ownership-test-shared-provenance-path))
    2
    3
    (own.ownership-expansion-frame 0 1 2 3 4 5 6 7)))

(define (ownership-test-provenance-limit?) : bool
  (let
    [baseline : own.OwnershipBody
      (ownership-test-single
        (__tl_make-array own.OwnershipInstruction 0)
        (ownership-test-return))]
    [body : own.OwnershipBody
      (ownership-test-single
        (__tl_make-array own.OwnershipInstruction 0)
        (ownership-test-return))]
    [limits : own.OwnershipLimits (own.OwnershipLimits 1000 1000 1000)]
    ;; Repeated occurrences share the helper's static String storage. Each
    ;; occurrence expands independently in a dump and must consume budget.
    (set!
      (array-ref body.local-sources 0)
      (ownership-test-shared-provenance-source))
    (set!
      (array-ref body.local-sources 1)
      (ownership-test-shared-provenance-source))
    (and
      (match (own.ownership-check (& baseline) limits)
        [(own.OwnershipResult.Ok) true]
        [_ false])
      (match (own.ownership-check (& body) limits)
        [(own.OwnershipResult.Err error-box)
          (let
            [error : (& error-box own.OwnershipFailure) (& (deref error-box))]
            (= (ownership-test-kind-code (& error.kind)) 3))]
        [_ false])
      (match (dump.ownership-dump (& body) limits "ownership-fixture.tl")
        [(dump.OwnershipDumpResult.Err error)
          (= (ownership-test-kind-code (& error.kind)) 3)]
        [_ false]))))

(define (ownership-test-return-budget-body
  [operands : i64]
  [instructions : i64]) : own.OwnershipBody
  (let
    [uses : (__tl_dyn-array i64) (__tl_make-array i64 operands)]
    [ops : (__tl_dyn-array own.OwnershipInstruction)
      (__tl_make-array own.OwnershipInstruction instructions)]
    [i : i64 0]
    (while (< i operands)
      (set! (array-ref uses i) 0)
      (set! i (+ i 1)))
    (set! i 0)
    (while (< i instructions)
      (set! (array-ref ops i) (ownership-test-op 0 0 10))
      (set! i (+ i 1)))
    (ownership-test-single
      ops
      (own.OwnershipTerminator.Return (own.OwnershipPlaceIds uses)))))

(define (ownership-test-result-resource? [result : own.OwnershipResult]) : bool
  (match (& result)
    [(own.OwnershipResult.Err error)
      (= (ownership-test-kind-code (& error.kind)) 3)]
    [_ false]))

(define (ownership-test-return-budgets?) : bool
  (let
    [large : own.OwnershipBody (ownership-test-return-budget-body 1000 0)]
    [solver : own.OwnershipBody (ownership-test-return-cycle-body 700)]
    [validation-limit : own.OwnershipLimits
      (own.OwnershipLimits 2000 1000 1000)]
    [solver-work : i64 (ownership-test-validation-work (& solver) 2000)]
    (and
      (ownership-test-result-resource?
        (own.ownership-validate (& large) validation-limit))
      ;; The first return is visited before the backedge initializes shadow.
      ;; Its input then grows and the same retained operands must be checked
      ;; again. This measures actual revisits, not pessimistic subtree cost:
      ;; the budget that validates the body cannot also solve it.
      (> solver-work 0)
      (ownership-test-result-resource?
        (own.ownership-check
          (& solver)
          (own.OwnershipLimits 2000 1000 solver-work))))))

(define (ownership-test-return-cycle-body [operands : i64]) : own.OwnershipBody
  (let
    [uses : (__tl_dyn-array i64) (__tl_make-array i64 operands)]
    [blocks : (__tl_dyn-array own.OwnershipBlock)
      (__tl_make-array own.OwnershipBlock 3)]
    [i : i64 0]
    (while (< i operands)
      (set! (array-ref uses i) 0)
      (set! i (+ i 1)))
    (set!
      (array-ref blocks 0)
      (ownership-test-block
        (__tl_make-array own.OwnershipInstruction 0)
        (own.OwnershipTerminator.Branch 6 1 2)))
    (set!
      (array-ref blocks 1)
      (ownership-test-block
        (__tl_make-array own.OwnershipInstruction 0)
        (own.OwnershipTerminator.Return (own.OwnershipPlaceIds uses))))
    (set!
      (array-ref blocks 2)
      (ownership-test-block
        (ownership-test-instructions1 (ownership-test-op 1 5 10))
        (own.OwnershipTerminator.Goto 0)))
    (ownership-test-body blocks)))

(define (ownership-test-unsupported-budget? [terminator? : bool]) : bool
  (let
    [reason : own.OwnershipSource (ownership-test-shared-provenance-source)]
    [body : own.OwnershipBody
      (ownership-test-single
        (if terminator?
          (__tl_make-array own.OwnershipInstruction 0)
          (ownership-test-instructions1
            (own.OwnershipInstruction.Unsupported
              (own.ownership-path-text
                (& reason.path)
                (& ownership-test-shared-provenance-path)))))
        (if terminator?
          (own.OwnershipTerminator.Unsupported
            (own.ownership-path-text
              (& reason.path)
              (& ownership-test-shared-provenance-path)))
          (ownership-test-return)))]
    [limits : own.OwnershipLimits (own.OwnershipLimits 1000 1000 700)]
    (and
      (ownership-test-result-resource? (own.ownership-validate (& body) limits))
      (match (dump.ownership-dump (& body) limits "ownership-fixture.tl")
        [(dump.OwnershipDumpResult.Err error)
          (= (ownership-test-kind-code (& error.kind)) 3)]
        [_ false]))))

(define (ownership-test-move-validation-budget?) : bool
  (let
    [baseline : own.OwnershipBody
      (ownership-test-single
        (ownership-test-instructions1 (ownership-test-op 0 1 10))
        (ownership-test-return))]
    [body : own.OwnershipBody
      (ownership-test-single
        (ownership-test-instructions1 (own.OwnershipInstruction.Move 1 5))
        (ownership-test-return))]
    [need : i64 (ownership-test-validation-work (& baseline) 1000)]
    ;; The move's operand chains (`ownership-overlap?`) cost validation work
    ;; beyond a plain operation's: the baseline's budget is not enough.
    (and
      (> need 0)
      (ownership-test-result-resource?
        (own.ownership-validate (& body) (own.OwnershipLimits 1000 1000 need)))
      (match (own.ownership-validate
        (& body)
        (own.OwnershipLimits 1000 1000 (+ need 1000)))
        [(own.OwnershipResult.Ok) true]
        [_ false]))))

;; The least work budget that validates `body`, or -1.
(define (ownership-test-validation-work
  [body : (& body own.OwnershipBody)]
  [nodes : i64]) : i64
  (let
    [limit : i64 1]
    [found : i64 -1]
    (while (and (< found 0) (< limit 100000))
      (begin
        (match (own.ownership-validate
          body
          (own.OwnershipLimits nodes 1000 limit))
          [(own.OwnershipResult.Ok) (set! found limit)]
          [_ unit])
        (set! limit (+ limit 1))))
    found))

(define (ownership-test-work-overflow?) : bool
  (let
    [work : i64 9223372036854775806]
    (and
      (own.ownership-charge! (&mut work) 9223372036854775807 1)
      (= work 9223372036854775807)
      (not (own.ownership-charge! (&mut work) 9223372036854775807 1))
      (= work 9223372036854775807))))

(define (ownership-test-variable-work?) : bool
  (and
    (ownership-test-return-budgets?)
    (ownership-test-unsupported-budget? false)
    (ownership-test-unsupported-budget? true)
    (ownership-test-move-validation-budget?)
    (ownership-test-work-overflow?)))

(define (ownership-test-dump-rejects?) : bool
  (let
    [body : own.OwnershipBody (ownership-test-malformed-body 1)]
    (match (dump.ownership-dump
      (& body)
      (own.ownership-default-limits)
      "ownership-fixture.tl")
      [(dump.OwnershipDumpResult.Err error)
        (= (ownership-test-kind-code (& error.kind)) 0)]
      [_ false])))

(define (ownership-test-dump-identities?) : bool
  (and
    (string.eq
      (dump.ownership-dump-identity-component (cast 4294967296 : u64))
      "1.0")
    (string.eq
      (dump.ownership-dump-identity-component (cast 18446744073709551615 : u64))
      "4294967295.4294967295")
    (let
      [source : own.OwnershipSource
        (own.OwnershipSource
          (own.ownership-body-path "a:\nb")
          2
          7
          (own.ownership-expansion-frame 0 1 2 3 4 5 6 7))]
      (string.eq
        (dump.ownership-dump-source (& source) "a:\nb")
        " @4:a:\nb:2:7 expansion=14:1|2|3|4|5|6|7;"))))

;; Interleaved siblings ensure the index follows projection identity rather
;; than assuming that the descendants of a place form a contiguous interval.
(define (ownership-test-wide-body [width : i64] [rounds : i64]) : own.OwnershipBody
  (let
    [types : (__tl_dyn-array own.OwnershipType)
      (__tl_make-array own.OwnershipType 2)]
    [fields : (__tl_dyn-array own.OwnershipTypeId)
      (__tl_make-array own.OwnershipTypeId width)]
    [locals : (__tl_dyn-array own.OwnershipLocal)
      (__tl_make-array own.OwnershipLocal 2)]
    [places : (__tl_dyn-array own.OwnershipPlace)
      (__tl_make-array own.OwnershipPlace (+ 2 (* 2 width)))]
    [instructions : (__tl_dyn-array own.OwnershipInstruction)
      (__tl_make-array own.OwnershipInstruction (* 4 rounds))]
    [i : i64 0]
    (while (< i width)
      (set! (array-ref fields i) (ownership-test-type-id 0))
      (set! (array-ref places (+ 2 (* 2 i))) (ownership-test-place 0 0 0 i))
      (set! (array-ref places (+ 3 (* 2 i))) (ownership-test-place 1 0 1 i))
      (set! i (+ i 1)))
    (set!
      (array-ref types 0)
      (own.OwnershipType own.OwnershipTypeKind.Scalar false))
    (set!
      (array-ref types 1)
      (own.OwnershipType
        (own.OwnershipTypeKind.Product (own.OwnershipTypeIds fields))
        false))
    (set! (array-ref locals 0) (ownership-test-local 1 true))
    (set! (array-ref locals 1) (ownership-test-local 1 true))
    (set! (array-ref places 0) (ownership-test-place 0 1 -1 0))
    (set! (array-ref places 1) (ownership-test-place 1 1 -1 0))
    (set! i 0)
    (while (< i rounds)
      (let
        [leaf : i64 (+ 2 (* 2 (% i width)))]
        [at : i64 (* 4 i)]
        (set! (array-ref instructions at) (ownership-test-op 3 leaf 10))
        (set! (array-ref instructions (+ at 1)) (ownership-test-op 0 1 11))
        (set! (array-ref instructions (+ at 2)) (ownership-test-op 1 leaf 12))
        (set! (array-ref instructions (+ at 3)) (ownership-test-op 0 0 13))
        (set! i (+ i 1))))
    (own.OwnershipBody
      (ownership-test-id)
      types
      locals
      (ownership-test-sources 2 1)
      places
      (ownership-test-sources (+ 2 (* 2 width)) 2)
      (__tl_make-array own.OwnershipLoan 0)
      (__tl_make-array own.OwnershipSource 0)
      (__tl_make-array own.OwnershipCleanup 0)
      (__tl_make-array own.OwnershipObligation 0)
      (__tl_make-array
        (ownership-test-block instructions (ownership-test-return)))
      (ownership-test-sources 1 40)
      (ownership-test-block-id 0))))

;; A thousand-level type/place chain exercises iterative ascent and descent.
(define (ownership-test-deep-body [depth : i64] [rounds : i64]) : own.OwnershipBody
  (let
    [types : (__tl_dyn-array own.OwnershipType)
      (__tl_make-array own.OwnershipType (+ depth 1))]
    [places : (__tl_dyn-array own.OwnershipPlace)
      (__tl_make-array own.OwnershipPlace (+ depth 1))]
    [instructions : (__tl_dyn-array own.OwnershipInstruction)
      (__tl_make-array own.OwnershipInstruction (* 3 rounds))]
    [i : i64 1]
    (set!
      (array-ref types 0)
      (own.OwnershipType own.OwnershipTypeKind.Scalar false))
    (while (<= i depth)
      (set!
        (array-ref types i)
        (own.OwnershipType
          (own.OwnershipTypeKind.Product
            (own.OwnershipTypeIds
              (__tl_make-array (ownership-test-type-id (- i 1)))))
          false))
      (set! i (+ i 1)))
    (set! i 0)
    (while (<= i depth)
      (set! (array-ref places i) (ownership-test-place 0 (- depth i) (- i 1) 0))
      (set! i (+ i 1)))
    (set! i 0)
    (while (< i rounds)
      (let
        [at : i64 (* 3 i)]
        (set! (array-ref instructions at) (ownership-test-op 3 depth 10))
        (set! (array-ref instructions (+ at 1)) (ownership-test-op 1 depth 11))
        (set! (array-ref instructions (+ at 2)) (ownership-test-op 0 0 12))
        (set! i (+ i 1))))
    (own.OwnershipBody
      (ownership-test-id)
      types
      (__tl_make-array (ownership-test-local depth true))
      (ownership-test-sources 1 1)
      places
      (ownership-test-sources (+ depth 1) 2)
      (__tl_make-array own.OwnershipLoan 0)
      (__tl_make-array own.OwnershipSource 0)
      (__tl_make-array own.OwnershipCleanup 0)
      (__tl_make-array own.OwnershipObligation 0)
      (__tl_make-array
        (ownership-test-block instructions (ownership-test-return)))
      (ownership-test-sources 1 40)
      (ownership-test-block-id 0))))

(define (ownership-test-index-visits?
  [body : (& body own.OwnershipBody)]
  [place : i64]
  [visits : i64]
  [root-state : i64]) : bool
  (let
    [index : own.OwnershipPlaceIndex (own.ownership-place-index body)]
    [state : (__tl_dyn-array i64)
      (own.ownership-state-row (array-length body.places) 2)]
    [work : i64 0]
    (unless
      (own.ownership-state-set!
        (& index)
        (&mut state)
        place
        1
        (&mut work)
        visits)
      (return false))
    (unless
      (and
        (= work visits)
        (= (own.ownership-state-get (& state) 0 0) root-state))
      (return false))
    (set! work 0)
    (and
      (not
        (own.ownership-state-set!
          (& index)
          (&mut state)
          place
          2
          (&mut work)
          (- visits 1)))
      (= work (- visits 1)))))

(define (ownership-test-place-scaling?) : bool
  (let
    [wide : own.OwnershipBody (ownership-test-wide-body 512 64)]
    [deep : own.OwnershipBody (ownership-test-deep-body 1024 32)]
    [limits : own.OwnershipLimits (own.OwnershipLimits 65536 16777216 1000000)]
    (and
      (match (own.ownership-check (& wide) limits)
        [(own.OwnershipResult.Ok) true]
        [_ false])
      (match (own.ownership-check (& deep) limits)
        [(own.OwnershipResult.Ok) true]
        [_ false])
      (ownership-test-index-visits? (& wide) 2 514 3)
      (ownership-test-index-visits? (& deep) 1024 2049 1)
      (ownership-test-index-visits? (& deep) 0 2049 1)
      (ownership-test-result-resource?
        (own.ownership-check
          (& wide)
          (own.OwnershipLimits 1025 16777216 1000000)))
      ;; The packed state rows are bounded exactly: one cell below the deep
      ;; body's need is a resource failure.
      (let
        [need : i64 (ownership-test-state-cell-need (& deep))]
        (and
          (> need 1)
          (ownership-test-result-resource?
            (own.ownership-check
              (& deep)
              (own.OwnershipLimits 65536 (- need 1) 1000000))))))))

;; The least state-cell budget that checks `body` (binary search; failure is
;; monotone in the budget), or -1.
(define (ownership-test-state-cell-need [body : (& body own.OwnershipBody)]) : i64
  (let
    [low : i64 1]
    [high : i64 16777216]
    (match (own.ownership-check body (own.OwnershipLimits 65536 high 1000000))
      [(own.OwnershipResult.Ok) unit]
      [_ (return -1)])
    (while (< low high)
      (let
        [middle : i64 (/ (+ low high) 2)]
        (match (own.ownership-check
          body
          (own.OwnershipLimits 65536 middle 1000000))
          [(own.OwnershipResult.Ok) (set! high middle)]
          [_ (set! low (+ middle 1))])))
    low))

(define (ownership-test-fresh-initialization?) : bool
  (let
    [joined : own.OwnershipBody (ownership-test-branch-body 0)]
    (set!
      (array-ref (array-ref joined.blocks 3).instructions 0)
      (own.OwnershipInstruction.Initialize 3))
    (set!
      (array-ref (array-ref joined.blocks 3).sources 0)
      (ownership-test-source 20))
    (and
      (ownership-test-ok?
        (ownership-test-single
          (__tl_make-array (own.OwnershipInstruction.Initialize 5))
          (ownership-test-return-place 5)))
      (ownership-test-error?
        (ownership-test-single
          (__tl_make-array (own.OwnershipInstruction.Initialize 3))
          (ownership-test-return))
        5
        0
        0
        3)
      (ownership-test-ok?
        (ownership-test-single
          (__tl_make-array
            (ownership-test-op 2 3 10)
            (own.OwnershipInstruction.Initialize 3))
          (ownership-test-return-place 0)))
      (ownership-test-error? joined 5 3 0 3))))

(define (ownership-test-validate-gate?) : bool
  (let
    [defaults : own.OwnershipLimits (own.ownership-default-limits)]
    [valid : own.OwnershipBody
      (ownership-test-single
        (ownership-test-instructions1 (ownership-test-op 0 0 10))
        (ownership-test-return))]
    [uninit : own.OwnershipBody
      (ownership-test-single
        (ownership-test-instructions2
          (ownership-test-op 2 0 10)
          (ownership-test-op 0 0 11))
        (ownership-test-return))]
    [malformed-local : own.OwnershipBody (ownership-test-malformed-body 6)]
    [unsup-op : own.OwnershipBody (ownership-test-unsupported-body false)]
    [unsup-term : own.OwnershipBody (ownership-test-unsupported-body true)]
    [bad-entry : own.OwnershipBody (ownership-test-malformed-body 7)]
    [inspected-unsup : own.OwnershipInspection
      (own.ownership-inspect (& unsup-op) defaults)]
    (and
      ;; O(1) header guard enforces limits and body/entry identity.
      (ownership-test-result-resource?
        (own.ownership-validate-limits
          (& valid)
          (own.OwnershipLimits 6 1000 1000)))
      (ownership-test-result-resource?
        (own.ownership-validate-limits
          (& valid)
          (own.OwnershipLimits 1000 6 1000)))
      (ownership-test-result-resource?
        (own.ownership-validate-limits
          (& valid)
          (own.OwnershipLimits 1000 1000 1)))
      (ownership-test-result-matches?
        (own.ownership-validate-limits (& bad-entry) defaults)
        0
        -1
        -1
        -1)
      ;; Direct entry points always validate malformed IR and Unsupported.
      (ownership-test-result-matches?
        (own.ownership-validate (& malformed-local) defaults)
        0
        -1
        -1
        -1)
      (ownership-test-result-matches?
        (own.ownership-validate (& unsup-op) defaults)
        1
        1
        0
        -1)
      (ownership-test-result-matches?
        (own.ownership-check (& unsup-term) defaults)
        1
        1
        0
        -1)
      (ownership-test-result-matches? inspected-unsup.result 1 1 0 -1)
      ;; With `validate?` (`--verify-ir` on a normalizer body) all of it runs.
      (ownership-test-result-matches?
        (own.ownership-check-validated (& malformed-local) defaults true)
        0
        -1
        -1
        -1)
      (ownership-test-result-matches?
        (own.ownership-check-validated (& unsup-op) defaults true)
        1
        1
        0
        -1)
      (ownership-test-result-matches?
        (own.ownership-check-validated (& unsup-term) defaults true)
        1
        1
        0
        -1)
      ;; The guard alone keeps the limits and every semantic failure.
      (ownership-test-result-resource?
        (own.ownership-check-validated
          (& valid)
          (own.OwnershipLimits 6 1000 1000)
          false))
      (ownership-test-result-matches?
        (own.ownership-check-validated (& uninit) defaults false)
        2
        0
        1
        0)
      (ownership-test-result-matches?
        (own.ownership-check-validated (& uninit) defaults true)
        2
        0
        1
        0))))

(define (ownership-test-compact-layout-and-boundary?) : bool
  (let
    [body-id : own.OwnershipBodyId (ownership-test-id)]
    [wrong-owner : own.OwnershipBodyId
      (own.OwnershipBodyId (cast 12 : u64) (cast 3 : u64) (cast 2 : u64))]
    [wrong-gen : own.OwnershipBodyId
      (own.OwnershipBodyId (cast 11 : u64) (cast 4 : u64) (cast 2 : u64))]
    [wrong-rev : own.OwnershipBodyId
      (own.OwnershipBodyId (cast 11 : u64) (cast 3 : u64) (cast 3 : u64))]
    [block : own.OwnershipBlock
      (own.ownership-block-empty (ownership-test-return))]
    [good-op : own.OwnershipOperation
      (own.OwnershipOperation.Read (ownership-test-place-id 0))]
    [bad-owner-op : own.OwnershipOperation
      (own.OwnershipOperation.Read (own.OwnershipPlaceId wrong-owner 0))]
    [bad-gen-op : own.OwnershipOperation
      (own.OwnershipOperation.Move
        (ownership-test-place-id 1)
        (own.OwnershipPlaceId wrong-gen 5))]
    [bad-rev-op : own.OwnershipOperation
      (own.OwnershipOperation.AccessThrough
        (own.OwnershipLoanId wrong-rev 0)
        (ownership-test-place-id 0)
        own.OwnershipAccess.Write)]
    [pushed-good? : bool
      (own.ownership-block-push-operation!
        (& body-id)
        (&mut block)
        good-op
        (ownership-test-source 10))]
    [pushed-bad-owner? : bool
      (own.ownership-block-push-operation!
        (& body-id)
        (&mut block)
        bad-owner-op
        (ownership-test-source 11))]
    [pushed-bad-gen? : bool
      (own.ownership-block-push-operation!
        (& body-id)
        (&mut block)
        bad-gen-op
        (ownership-test-source 12))]
    [pushed-bad-rev? : bool
      (own.ownership-block-push-operation!
        (& body-id)
        (&mut block)
        bad-rev-op
        (ownership-test-source 13))]
    [set-bad-owner? : bool
      (own.ownership-block-set-operation!
        (& body-id)
        (&mut block)
        0
        (own.OwnershipOperation.Read (own.OwnershipPlaceId wrong-owner 0)))]
    [set-good? : bool
      (own.ownership-block-set-operation!
        (& body-id)
        (&mut block)
        0
        (own.OwnershipOperation.Assign (ownership-test-place-id 3)))]
    ;; Mismatched sources length is rejected structurally by validation.
    [short-sources : own.OwnershipBody
      (ownership-test-single
        (ownership-test-instructions1 (ownership-test-op 0 0 10))
        (ownership-test-return))]
    ;; Cross-body ID encoded directly is rejected structurally by validation.
    [encoded-bad : own.OwnershipBody
      (ownership-test-single
        (ownership-test-instructions1
          (own.ownership-instruction-encode
            (& body-id)
            (own.OwnershipOperation.Read (own.OwnershipPlaceId wrong-rev 0))))
        (ownership-test-return))]
    ;; Cross-body ID encoded via boundary encoders is rejected structurally.
    [bad-local : own.OwnershipBody
      (ownership-test-single
        (__tl_make-array own.OwnershipInstruction 0)
        (ownership-test-return))]
    [bad-place : own.OwnershipBody
      (ownership-test-single
        (__tl_make-array own.OwnershipInstruction 0)
        (ownership-test-return))]
    [bad-term : own.OwnershipBody
      (ownership-test-single
        (__tl_make-array own.OwnershipInstruction 0)
        (own.ownership-terminator-goto
          (& body-id)
          (& (own.OwnershipBlockId wrong-owner 0))))]
    [bad-loan : own.OwnershipLoan
      (own.ownership-loan-encode
        (& body-id)
        (& (ownership-test-place-id 0))
        (& own.OwnershipLoanKind.Shared)
        (& (own.OwnershipLoanOrigin.Parent (own.OwnershipLoanId wrong-gen 0))))]
    [short-local-sources : own.OwnershipBody
      (ownership-test-single
        (__tl_make-array own.OwnershipInstruction 0)
        (ownership-test-return))]
    (set!
      (array-ref short-sources.blocks 0).sources
      (__tl_make-array own.OwnershipSource 0))
    (set!
      (array-ref bad-local.locals 0)
      (own.ownership-local-encode
        (& body-id)
        (& (own.OwnershipTypeId wrong-owner 3))
        true))
    (set!
      (array-ref bad-place.places 1)
      (own.ownership-place-encode
        (& body-id)
        (& (own.OwnershipLocalId body-id 0))
        (& (ownership-test-type-id 0))
        (& (own.OwnershipProjection.Field (own.OwnershipPlaceId wrong-gen 0) 0))))
    (set!
      short-local-sources.local-sources
      (__tl_make-array own.OwnershipSource 0))
    (and
      (= (comptime (size-of (type own.OwnershipInstruction))) 24)
      (= (comptime (size-of (type own.OwnershipLocal))) 16)
      (= (comptime (size-of (type own.OwnershipPlace))) 32)
      (= (comptime (size-of (type own.OwnershipLoan))) 24)
      (= (comptime (size-of (type own.OwnershipTerminator))) 32)
      (= (comptime (size-of (type own.OwnershipBlock))) 64)
      (= bad-loan.parent -2)
      pushed-good?
      (not pushed-bad-owner?)
      (not pushed-bad-gen?)
      (not pushed-bad-rev?)
      (not set-bad-owner?)
      set-good?
      (= (array-length block.instructions) 1)
      (= (array-length block.sources) 1)
      (match (own.ownership-instruction-decode
        (& body-id)
        (& (array-ref block.instructions 0)))
        [(own.OwnershipOperation.Assign place)
          (and
            (own.ownership-body-id-equal? (& body-id) (& place.body))
            (= place.index 3))]
        [_ false])
      (ownership-test-result-matches?
        (own.ownership-validate
          (& short-sources)
          (own.ownership-default-limits))
        0
        0
        -1
        -1)
      (ownership-test-result-matches?
        (own.ownership-validate
          (& short-local-sources)
          (own.ownership-default-limits))
        0
        -1
        -1
        -1)
      (ownership-test-result-matches?
        (own.ownership-validate (& bad-local) (own.ownership-default-limits))
        0
        -1
        -1
        -1)
      (ownership-test-result-matches?
        (own.ownership-validate (& bad-place) (own.ownership-default-limits))
        0
        -1
        -1
        1)
      (ownership-test-result-matches?
        (own.ownership-validate (& bad-term) (own.ownership-default-limits))
        0
        0
        0
        -1)
      (ownership-test-result-matches?
        (own.ownership-validate (& encoded-bad) (own.ownership-default-limits))
        0
        0
        0
        -1))))

(define (ownership-test-loan-demands?) : bool
  (let
    [b0 : own.OwnershipBlock
      (ownership-test-block
        (__tl_make-array
          (own.OwnershipInstruction.Initialize 5)
          (own.OwnershipInstruction.Borrow 2)
          (own.OwnershipInstruction.Assign 9))
        (own.OwnershipTerminator.Branch 6 1 3))]
    [b1 : own.OwnershipBlock
      (ownership-test-block
        (__tl_make-array
          (own.OwnershipInstruction.Borrow 0)
          (own.OwnershipInstruction.MayUseLoan 0 10)
          (own.OwnershipInstruction.Move 10 5)
          (own.OwnershipInstruction.MayUseLoan 0 8)
          (own.OwnershipInstruction.Assign 8))
        (own.OwnershipTerminator.Branch 6 2 4))]
    [b2 : own.OwnershipBlock
      (ownership-test-block
        (__tl_make-array
          (own.OwnershipInstruction.MayUseLoan 0 5)
          (own.OwnershipInstruction.Read 5)
          (own.OwnershipInstruction.Reborrow 1)
          (own.OwnershipInstruction.Assign 7)
          (own.OwnershipInstruction.MayUseLoan 1 7)
          (own.OwnershipInstruction.Move 10 5)
          (own.OwnershipInstruction.Assign 8))
        (own.OwnershipTerminator.Goto 1))]
    [b3 : own.OwnershipBlock
      (ownership-test-block
        (__tl_make-array
          (own.OwnershipInstruction.ReadThrough 0 1)
          (own.OwnershipInstruction.MayUseLoan 2 9)
          (own.OwnershipInstruction.WriteThrough 2 9))
        (own.OwnershipTerminator.Goto 4))]
    [b4 : own.OwnershipBlock
      (ownership-test-block
        (__tl_make-array own.OwnershipInstruction 0)
        (ownership-test-return))]
    [body : own.OwnershipBody
      (ownership-test-body (__tl_make-array b0 b1 b2 b3 b4))]
    [offsets : (__tl_dyn-array i64) (__tl_make-array 0 4 10 18 22 23)]
    [cyclic : (__tl_dyn-array bool)
      (__tl_make-array false true true false false)]
    [work : i64 0]
    [guard-work : i64 0]
    (set!
      body.locals
      (__tl_make-array
        (ownership-test-local 3 true)
        (ownership-test-local 0 false)
        (ownership-test-local 1 true)
        (ownership-test-local 0 false)
        (ownership-test-local 0 false)
        (ownership-test-local 0 false)
        (ownership-test-local 0 false)))
    (set! body.local-sources (ownership-test-sources 7 1))
    (set!
      body.places
      (__tl_make-array
        (ownership-test-place 0 3 -1 0)
        (ownership-test-place 0 0 0 0)
        (ownership-test-place 0 2 0 1)
        (ownership-test-place 0 0 2 0)
        (ownership-test-place 0 0 2 1)
        (ownership-test-place 1 0 -1 0)
        (ownership-test-place 2 1 -1 0)
        (ownership-test-place 3 0 -1 0)
        (ownership-test-place 4 0 -1 0)
        (ownership-test-place 5 0 -1 0)
        (ownership-test-place 6 0 -1 0)))
    (set! body.place-sources (ownership-test-sources 11 2))
    (set!
      body.loans
      (__tl_make-array
        (own.OwnershipLoan 1 -1 false)
        (own.OwnershipLoan 1 0 false)
        (own.OwnershipLoan 9 -1 true)))
    (set! body.loan-sources (ownership-test-sources 3 5))
    (and
      (match (own.ownership-loan-demands
        (& body)
        (& offsets)
        (& cyclic)
        23
        (&mut work)
        (own.ownership-default-limits).max-work)
        [(own.OwnershipLoanDemandsResult.Err _) false]
        [(own.OwnershipLoanDemandsResult.Ok d)
          (and
            d.has-reborrow?
            (> d.pairs 0)
            (= d.active-mask 28)
            (array-ref d.reissued 0)
            (array-ref d.reissued 1)
            (not (array-ref d.reissued 2))
            (= (array-ref d.block-flags 0) 20)
            (= (array-ref d.block-flags 1) 21)
            (= (array-ref d.block-flags 2) 31)
            (= (array-ref d.block-flags 3) 21)
            (= (array-ref d.block-flags 4) 0)
            (= (array-ref d.point-kill 0) 0)
            (= (array-ref d.point-kill 2) 0)
            (= (array-ref d.point-kill 8) 0)
            (= (array-ref d.point-kill 16) 0)
            (= (array-ref d.point-kill 6) 6)
            (= (array-ref d.point-source 6) 10)
            (= (array-ref d.point-run 6) 1)
            (= (array-ref d.point-kill 13) 8)
            (= (array-ref d.point-source 13) -1)
            (= (array-ref d.point-run 13) 0)
            (= (array-ref d.point-kill 15) 6)
            (= (array-ref d.point-source 15) 10)
            (= (array-ref d.point-run 15) -1))])
      (match (own.ownership-loan-demands
        (& body)
        (& offsets)
        (& cyclic)
        2147483647
        (&mut guard-work)
        4294967296)
        [(own.OwnershipLoanDemandsResult.Err fail)
          (match fail.kind
            [(own.OwnershipFailureKind.Resource) true]
            [_ false])]
        [(own.OwnershipLoanDemandsResult.Ok _) false])
      (match (own.ownership-loan-liveness
        (& body)
        (own.ownership-default-limits))
        [(own.OwnershipLoanLivenessResult.Ok _) true]
        [(own.OwnershipLoanLivenessResult.Err _) false]))))

(define (compiler-ownership-core-self-test) : i64
  (unless (ownership-test-place-transfers?) (return 1))
  (unless (ownership-test-branches?) (return 2))
  (unless (ownership-test-loops?) (return 3))
  (unless (ownership-test-explicit-transfers?) (return 4))
  (unless (ownership-test-malformed?) (return 5))
  (unless (ownership-test-limits?) (return 6))
  (unless (ownership-test-dump?) (return 7))
  (unless (ownership-test-dump-rejects?) (return 8))
  (unless (ownership-test-dump-identities?) (return 9))
  (unless (ownership-test-copy-transfer? false) (return 10))
  (unless (ownership-test-copy-transfer? true) (return 11))
  (unless (ownership-test-instruction-limit?) (return 12))
  (unless (ownership-test-provenance-limit?) (return 13))
  (unless (ownership-test-variable-work?) (return 14))
  (unless (ownership-test-place-scaling?) (return 15))
  (unless (ownership-test-fresh-initialization?) (return 16))
  (unless (ownership-test-validate-gate?) (return 17))
  (unless (ownership-test-compact-layout-and-boundary?) (return 18))
  (unless (ownership-test-loan-demands?) (return 19))
  42)

(test
  ownership-core-nested-places
  (test.assert-true
    (and
      (ownership-test-place-transfers?)
      (ownership-test-fresh-initialization?)
      (ownership-test-explicit-transfers?)
      (ownership-test-copy-transfer? false)
      (ownership-test-copy-transfer? true))
    "partial moves, disjoint storage, exact repair and Copy transfers"))

(test
  ownership-core-control-flow
  (test.assert-true
    (and (ownership-test-branches?) (ownership-test-loops?))
    "all reachable predecessors, backedges and distinct exit obligations"))

(test
  ownership-core-malformed
  (test.assert-true
    (ownership-test-malformed?)
    "typed identities and complete place forests reject malformed graphs"))

(test
  ownership-core-resource-limits
  (test.assert-true
    (and
      (ownership-test-limits?)
      (ownership-test-instruction-limit?)
      (ownership-test-provenance-limit?)
      (ownership-test-variable-work?))
    "analysis limits report resource failure"))

(test
  ownership-core-place-scaling
  (test.assert-true
    (ownership-test-place-scaling?)
    "wide interleaved and deep forests charge visited nodes and retain hard limits"))

(test
  ownership-core-dumps
  (test.assert-true
    (and
      (ownership-test-dump?)
      (ownership-test-dump-rejects?)
      (ownership-test-dump-identities?))
    "dumps validate graphs and retain deterministic identities and origins"))

(test
  ownership-core-compact-layout-and-boundary
  (test.assert-true
    (ownership-test-compact-layout-and-boundary?)
    "compact instruction row is <= 32 bytes (24 B) and rejects cross-body IDs"))

(test
  ownership-core-loan-demands
  (test.assert-true
    (ownership-test-loan-demands?)
    "compact loan demands preserve sparse kills, assigns, taints, and block flags"))

;; --- dirty-arena coverage for ownership-loan-demands and liveness -----------
(define (dirty-own-pattern [index : i64]) : u8
  (if (= index 0)
    (cast 0xA5 : u8)
    (cast 0x01 : u8)))

(defstruct DirtyOwnFixture
  (body own.OwnershipBody)
  (offsets (__tl_dyn-array i64))
  (cyclic (__tl_dyn-array bool)))

(define (dirty-own-demands-fixture) : DirtyOwnFixture
  (let
    [b0 : own.OwnershipBlock
      (ownership-test-block
        (__tl_make-array
          (own.OwnershipInstruction.Initialize 5)
          (own.OwnershipInstruction.Borrow 2)
          (own.OwnershipInstruction.Assign 9))
        (own.OwnershipTerminator.Branch 6 1 3))]
    [b1 : own.OwnershipBlock
      (ownership-test-block
        (__tl_make-array
          (own.OwnershipInstruction.Borrow 0)
          (own.OwnershipInstruction.MayUseLoan 0 10)
          (own.OwnershipInstruction.Move 10 5)
          (own.OwnershipInstruction.MayUseLoan 0 8)
          (own.OwnershipInstruction.Assign 8))
        (own.OwnershipTerminator.Branch 6 2 4))]
    [b2 : own.OwnershipBlock
      (ownership-test-block
        (__tl_make-array
          (own.OwnershipInstruction.MayUseLoan 0 5)
          (own.OwnershipInstruction.Read 5)
          (own.OwnershipInstruction.Reborrow 1)
          (own.OwnershipInstruction.Assign 7)
          (own.OwnershipInstruction.MayUseLoan 1 7)
          (own.OwnershipInstruction.Move 10 5)
          (own.OwnershipInstruction.Assign 8))
        (own.OwnershipTerminator.Goto 1))]
    [b3 : own.OwnershipBlock
      (ownership-test-block
        (__tl_make-array
          (own.OwnershipInstruction.ReadThrough 0 1)
          (own.OwnershipInstruction.MayUseLoan 2 9)
          (own.OwnershipInstruction.WriteThrough 2 9))
        (own.OwnershipTerminator.Goto 4))]
    [b4 : own.OwnershipBlock
      (ownership-test-block
        (__tl_make-array own.OwnershipInstruction 0)
        (ownership-test-return))]
    [body : own.OwnershipBody
      (ownership-test-body (__tl_make-array b0 b1 b2 b3 b4))]
    [offsets : (__tl_dyn-array i64) (__tl_make-array 0 4 10 18 22 23)]
    [cyclic : (__tl_dyn-array bool)
      (__tl_make-array false true true false false)]
    (set!
      body.locals
      (__tl_make-array
        (ownership-test-local 3 true)
        (ownership-test-local 0 false)
        (ownership-test-local 1 true)
        (ownership-test-local 0 false)
        (ownership-test-local 0 false)
        (ownership-test-local 0 false)
        (ownership-test-local 0 false)))
    (set! body.local-sources (ownership-test-sources 7 1))
    (set!
      body.places
      (__tl_make-array
        (ownership-test-place 0 3 -1 0)
        (ownership-test-place 0 0 0 0)
        (ownership-test-place 0 2 0 1)
        (ownership-test-place 0 0 2 0)
        (ownership-test-place 0 0 2 1)
        (ownership-test-place 1 0 -1 0)
        (ownership-test-place 2 1 -1 0)
        (ownership-test-place 3 0 -1 0)
        (ownership-test-place 4 0 -1 0)
        (ownership-test-place 5 0 -1 0)
        (ownership-test-place 6 0 -1 0)))
    (set! body.place-sources (ownership-test-sources 11 2))
    (set!
      body.loans
      (__tl_make-array
        (own.OwnershipLoan 1 -1 false)
        (own.OwnershipLoan 1 0 false)
        (own.OwnershipLoan 9 -1 true)))
    (set! body.loan-sources (ownership-test-sources 3 5))
    (DirtyOwnFixture body offsets cyclic)))

(define (dirty-own-i64-array-eq?
  [actual : (& actual (__tl_dyn-array i64))]
  [expected : (& expected (__tl_dyn-array i64))]
  [limit : i64]) : bool
  (let
    [length : i64 (array-length actual)]
    [ok : bool
      (and (= length (array-length expected)) (>= limit 0) (<= limit length))]
    [index : i64 0]
    (while (and ok (< index limit))
      (let
        [actual-index : i64
          (dirty_support.test-checked-slot-index index length)]
        [expected-index : i64
          (dirty_support.test-checked-slot-index index (array-length expected))]
        (when
          (or
            (< actual-index 0)
            (< expected-index 0)
            (!=
              (array-ref actual actual-index)
              (array-ref expected expected-index)))
          (set! ok false)))
      (set! index (+ index 1)))
    ok))

(define (dirty-own-i32-array-eq?
  [actual : (& actual (__tl_dyn-array i32))]
  [expected : (& expected (__tl_dyn-array i32))]) : bool
  (let
    [length : i64 (array-length actual)]
    [ok : bool (= length (array-length expected))]
    [index : i64 0]
    (while (and ok (< index length))
      (let
        [actual-index : i64
          (dirty_support.test-checked-slot-index index length)]
        [expected-index : i64
          (dirty_support.test-checked-slot-index index (array-length expected))]
        (when
          (or
            (< actual-index 0)
            (< expected-index 0)
            (!=
              (array-ref actual actual-index)
              (array-ref expected expected-index)))
          (set! ok false)))
      (set! index (+ index 1)))
    ok))

(define (dirty-own-bool-array-eq?
  [actual : (& actual (__tl_dyn-array bool))]
  [expected : (& expected (__tl_dyn-array bool))]) : bool
  (let
    [length : i64 (array-length actual)]
    [ok : bool (= length (array-length expected))]
    [index : i64 0]
    (while (and ok (< index length))
      (let
        [actual-index : i64
          (dirty_support.test-checked-slot-index index length)]
        [expected-index : i64
          (dirty_support.test-checked-slot-index index (array-length expected))]
        (when
          (or
            (< actual-index 0)
            (< expected-index 0)
            (!=
              (array-ref actual actual-index)
              (array-ref expected expected-index)))
          (set! ok false)))
      (set! index (+ index 1)))
    ok))

(define (dirty-own-u8-array-eq?
  [actual : (& actual (__tl_dyn-array u8))]
  [expected : (& expected (__tl_dyn-array u8))]) : bool
  (let
    [length : i64 (array-length actual)]
    [ok : bool (= length (array-length expected))]
    [index : i64 0]
    (while (and ok (< index length))
      (let
        [actual-index : i64
          (dirty_support.test-checked-slot-index index length)]
        [expected-index : i64
          (dirty_support.test-checked-slot-index index (array-length expected))]
        (when
          (or
            (< actual-index 0)
            (< expected-index 0)
            (!=
              (array-ref actual actual-index)
              (array-ref expected expected-index)))
          (set! ok false)))
      (set! index (+ index 1)))
    ok))

(define (dirty-own-demand-point-eq?
  [actual : (& actual own.OwnershipLoanDemands)]
  [expected : (& expected own.OwnershipLoanDemands)]) : bool
  (let
    [count : i64 (array-length actual.point-kill)]
    [ok : bool
      (and
        (= count (array-length expected.point-kill))
        (dirty-own-i32-array-eq? (& actual.point-kill) (& expected.point-kill))
        (dirty-own-i64-array-eq?
          (& actual.point-pair)
          (& expected.point-pair)
          count)
        (dirty-own-i64-array-eq?
          (& actual.holder-first)
          (& expected.holder-first)
          (array-length actual.holder-first))
        (dirty-own-i64-array-eq?
          (& actual.loan-first)
          (& expected.loan-first)
          (array-length actual.loan-first)))]
    [index : i64 0]
    (while (and ok (< index count))
      (let
        [checked : i64 (dirty_support.test-checked-slot-index index count)]
        (when
          (>= checked 0)
          (when
            (> (array-ref actual.point-kill checked) 0)
            (when
              (or
                (!=
                  (array-ref actual.point-source checked)
                  (array-ref expected.point-source checked))
                (!=
                  (array-ref actual.point-run checked)
                  (array-ref expected.point-run checked)))
              (set! ok false)))))
      (set! index (+ index 1)))
    ok))

(define (dirty-own-demand-pairs-eq?
  [actual : (& actual own.OwnershipLoanDemands)]
  [expected : (& expected own.OwnershipLoanDemands)]) : bool
  (let
    [pairs : i64 actual.pairs]
    (and
      (= pairs expected.pairs)
      (dirty-own-i64-array-eq?
        (& actual.pair-holder)
        (& expected.pair-holder)
        pairs)
      (dirty-own-i64-array-eq?
        (& actual.pair-loan)
        (& expected.pair-loan)
        pairs)
      (dirty-own-i64-array-eq?
        (& actual.pair-parent)
        (& expected.pair-parent)
        pairs)
      (dirty-own-i64-array-eq?
        (& actual.holder-next)
        (& expected.holder-next)
        pairs)
      (dirty-own-i64-array-eq?
        (& actual.loan-next)
        (& expected.loan-next)
        pairs)
      (= actual.active-mask expected.active-mask)
      (= actual.has-reborrow? expected.has-reborrow?)
      (dirty-own-i64-array-eq?
        (& actual.holder-first)
        (& expected.holder-first)
        (array-length actual.holder-first))
      (dirty-own-i64-array-eq?
        (& actual.loan-first)
        (& expected.loan-first)
        (array-length actual.loan-first))
      (dirty-own-bool-array-eq? (& actual.reissued) (& expected.reissued))
      (dirty-own-u8-array-eq? (& actual.block-flags) (& expected.block-flags))
      (dirty-own-demand-point-eq? actual expected))))

(define (dirty-own-liveness-eq?
  [actual : (& actual own.OwnershipLoanLiveness)]
  [expected : (& expected own.OwnershipLoanLiveness)]) : bool
  (and
    (= actual.stride expected.stride)
    (dirty-own-i64-array-eq?
      (& actual.offsets)
      (& expected.offsets)
      (array-length actual.offsets))
    (dirty-own-i64-array-eq?
      (& actual.live)
      (& expected.live)
      (array-length actual.live))
    (dirty-own-i64-array-eq?
      (& actual.local-rows)
      (& expected.local-rows)
      (array-length actual.local-rows))
    (dirty-own-i64-array-eq?
      (& actual.local-loans)
      (& expected.local-loans)
      (array-length actual.local-loans))))

(define (dirty-own-demand-failure-eq?
  [actual : (& actual own.OwnershipFailure)]
  [expected : (& expected own.OwnershipFailure)]) : bool
  (and
    (=
      (ownership-test-kind-code (& actual.kind))
      (ownership-test-kind-code (& expected.kind)))
    (= actual.block expected.block)
    (= actual.instruction expected.instruction)
    (= actual.place expected.place)
    (= actual.loan expected.loan)
    (= actual.conflicting-loan expected.conflicting-loan)
    (string.eq (& actual.message) (& expected.message))
    (= actual.source.line expected.source.line)))

(define (dirty-own-core-ok? [pattern : u8]) : bool
  (let
    ;; Clean references before opening the dirty span.
    [ref-fixture : DirtyOwnFixture (dirty-own-demands-fixture)]
    [ref-work : i64 0]
    [ref-demands : own.OwnershipLoanDemandsResult
      (own.ownership-loan-demands
        (& ref-fixture.body)
        (& ref-fixture.offsets)
        (& ref-fixture.cyclic)
        23
        (&mut ref-work)
        (own.ownership-default-limits).max-work)]
    [ref-fail-work : i64 0]
    [ref-fail : own.OwnershipLoanDemandsResult
      (own.ownership-loan-demands
        (& ref-fixture.body)
        (& ref-fixture.offsets)
        (& ref-fixture.cyclic)
        23
        (&mut ref-fail-work)
        100)]
    [ref-liveness : own.OwnershipLoanLivenessResult
      (own.ownership-loan-liveness
        (& ref-fixture.body)
        (own.ownership-default-limits))]
    ;; Dirty run: every fixture, demand and liveness buffer lies in the span.
    [span : dirty_support.TestDirtyArenaSpan
      (dirty_support.test-dirty-arena-span 65536 pattern)]
    [fixture : DirtyOwnFixture (dirty-own-demands-fixture)]
    [work : i64 0]
    [demands : own.OwnershipLoanDemandsResult
      (own.ownership-loan-demands
        (& fixture.body)
        (& fixture.offsets)
        (& fixture.cyclic)
        23
        (&mut work)
        (own.ownership-default-limits).max-work)]
    [fail-work : i64 0]
    [fail : own.OwnershipLoanDemandsResult
      (own.ownership-loan-demands
        (& fixture.body)
        (& fixture.offsets)
        (& fixture.cyclic)
        23
        (&mut fail-work)
        100)]
    [liveness : own.OwnershipLoanLivenessResult
      (own.ownership-loan-liveness
        (& fixture.body)
        (own.ownership-default-limits))]
    [ok : bool
      (match (& demands)
        [(own.OwnershipLoanDemandsResult.Ok actual)
          (match (& ref-demands)
            [(own.OwnershipLoanDemandsResult.Ok expected)
              (dirty-own-demand-pairs-eq? actual expected)]
            [_ false])]
        [_ false])]
    [fail-ok : bool
      (match (& fail)
        [(own.OwnershipLoanDemandsResult.Err actual)
          (match (& ref-fail)
            [(own.OwnershipLoanDemandsResult.Err expected)
              (dirty-own-demand-failure-eq? actual expected)]
            [_ false])]
        [(own.OwnershipLoanDemandsResult.Ok _) false])]
    [live-ok : bool
      (match (& liveness)
        [(own.OwnershipLoanLivenessResult.Ok actual)
          (match (& ref-liveness)
            [(own.OwnershipLoanLivenessResult.Ok expected)
              (dirty-own-liveness-eq? actual expected)]
            [_ false])]
        [_ false])]
    [result : bool (and ok fail-ok live-ok)]
    (dirty_support.test-dirty-arena-release (& span))
    result))

(define (dirty-own-core-all-ok? [pattern : u8]) : bool
  (dirty-own-core-ok? pattern))

(test
  ownership-core-dirty-reuse
  (test.assert-true
    (and
      (dirty-own-core-all-ok? (dirty-own-pattern 0))
      (dirty-own-core-all-ok? (dirty-own-pattern 1)))
    "loan demands, failure tails and liveness match clean references on dirty memory"))