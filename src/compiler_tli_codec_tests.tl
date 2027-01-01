;; Standalone wire tests. Corruptions below refresh the relevant outer digest
;; so they reach the structural check they are intended to exercise.
(import compiler_tli_types as tli)
(import compiler_tli_codec as codec)
(import compiler_incremental_binary as binary)
(import stdlib.byte_le as le)
(import stdlib.byte_buf_core as buf)
(import stdlib.crypto_sha256 as sha256)
(import stdlib.iterator)
(import stdlib.io)
(import stdlib.str_cat)
(import stdlib.string)
(import stdlib.test)

(define (tli-test-bytes-eq?
  [left : (& left (__tl_dyn-array u8))]
  [right : (& right (__tl_dyn-array u8))]) : bool
  (let
    [equal? : bool (= (array-length left) (array-length right))]
    [index : i64 0]
    (while (and equal? (< index (array-length left)))
      (if (= (array-ref left index) (array-ref right index))
        unit
        (set! equal? false))
      (+= index 1))
    equal?))

(define (tli-test-hash [first : i64]) : (Array u8 32)
  (let
    [hash : (Array u8 32) (make-array u8 32)]
    (set! (array-ref hash 0) (cast first : u8))
    (set! (array-ref hash 31) (cast (+ first 1) : u8))
    hash))

(define (tli-test-lifetimes) : (__tl_dyn-array String)
  (__tl_make-array "z-life" "a-life"))

(define (tli-test-types) : (__tl_dyn-array tli.TliType)
  (__tl_make-array
    (tli.TliType.I64)
    (tli.TliType.I32)
    (tli.TliType.I16)
    (tli.TliType.I8)
    (tli.TliType.U64)
    (tli.TliType.U32)
    (tli.TliType.U16)
    (tli.TliType.U8)
    (tli.TliType.F64)
    (tli.TliType.F32)
    (tli.TliType.Bool)
    (tli.TliType.Char)
    (tli.TliType.String)
    (tli.TliType.Str)
    (tli.TliType.Bytes)
    (tli.TliType.Unit)
    (tli.TliType.Never)
    (tli.TliType.Expr)
    (tli.TliType.ExprList)
    (tli.TliType.Func (__tl_make-array tli.TliType 0) (box (tli.TliType.Unit)))
    (tli.TliType.Tuple (__tl_make-array tli.TliType 0))
    (tli.TliType.Array (box (tli.TliType.U8)) -1)
    (tli.TliType.DynArray (box (tli.TliType.U8)))
    (tli.TliType.Box (box (tli.TliType.U8)))
    (tli.TliType.Region "r" (box (tli.TliType.U8)))
    (tli.TliType.Ref "r" (box (tli.TliType.U8)))
    (tli.TliType.MutRef "s" (box (tli.TliType.U8)))
    (tli.TliType.Enum "fixture.enum")
    (tli.TliType.EnumArgs "fixture.enum" (tli-test-lifetimes))
    (tli.TliType.Struct "fixture.struct")
    (tli.TliType.StructArgs "fixture.struct" (tli-test-lifetimes))
    (tli.TliType.Var "T")
    (tli.TliType.VarArgs "T" (tli-test-lifetimes))
    (tli.TliType.Ptr (box (tli.TliType.U8)))
    (tli.TliType.MutPtr (box (tli.TliType.U8)))
    (tli.TliType.Slice (box (tli.TliType.U8)))
    (tli.TliType.CFunc
      (box
        (tli.TliType.Func
          (__tl_make-array tli.TliType 0)
          (box (tli.TliType.Unit))))
      3)
    (tli.TliType.Invalidate "s" (box (tli.TliType.U8)))
    (tli.TliType.ElemPtr 24)))

(define (tli-test-slot [reversed? : bool] [count : i64] [index : i64]) : i64
  (if reversed?
    (- (- count 1) index)
    index))

(define (tli-test-decls [reversed? : bool]) : (__tl_dyn-array tli.TliTypeDecl)
  (let
    [decls : (__tl_dyn-array tli.TliTypeDecl)
      (__tl_make-array tli.TliTypeDecl 2)]
    [fields : (__tl_dyn-array tli.TliField) (__tl_make-array tli.TliField 2)]
    [payloads : (__tl_dyn-array tli.TliPayload)
      (__tl_make-array tli.TliPayload 2)]
    [variants : (__tl_dyn-array tli.TliVariant)
      (__tl_make-array tli.TliVariant 1)]
    (set!
      (array-ref fields 0)
      (tli.TliField "high" (tli.TliType.I64) (tli.TliCleanup.Owned) 0 16 true))
    (set!
      (array-ref fields 1)
      (tli.TliField
        "low"
        (tli.TliType.Ref "z-life" (box (tli.TliType.Str)))
        (tli.TliCleanup.Fn "cleanup.field")
        16
        0
        false))
    (set!
      (array-ref payloads 0)
      (tli.TliPayload (tli.TliType.I32) (tli.TliCleanup.Owned)))
    (set!
      (array-ref payloads 1)
      (tli.TliPayload (tli.TliType.U8) (tli.TliCleanup.Fn "cleanup.payload")))
    (set! (array-ref variants 0) (tli.TliVariant "variant" payloads))
    (set!
      (array-ref decls (tli-test-slot reversed? 2 0))
      (tli.TliTypeDecl
        "fixture.struct"
        "fixture"
        19
        32
        16
        1
        16
        (tli.TliCleanup.Fn "cleanup.type")
        "_tl_fixture_cleanup"
        (tli-test-lifetimes)
        (tli.TliTypeBody.Struct fields)))
    (set!
      (array-ref decls (tli-test-slot reversed? 2 1))
      (tli.TliTypeDecl
        "fixture.enum"
        "fixture"
        0
        16
        8
        0
        0
        (tli.TliCleanup.No)
        ""
        (__tl_make-array String 0)
        (tli.TliTypeBody.Enum variants)))
    decls))

(define (tli-test-function [abi : i64]) : tli.TliFnDecl
  (let
    [params : (__tl_dyn-array tli.TliParam) (__tl_make-array tli.TliParam 66)]
    [inputs : (__tl_dyn-array tli.TliExternLinkInput)
      (__tl_make-array tli.TliExternLinkInput 3)]
    [extra : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    (for [i (iterator.range 0 66)]
      (set!
        (array-ref params i)
        (tli.TliParam "param" (tli.TliType.I64) (= i 1))))
    (set! (array-ref inputs 0) (tli.TliExternLinkInput 2 "-lfixture"))
    (set! (array-ref inputs 1) (tli.TliExternLinkInput 0 "fixture"))
    (set! (array-ref inputs 2) (tli.TliExternLinkInput 1 "/fixture"))
    (set! (array-ref extra 0) 64)
    (set! (array-ref extra 1) 65)
    (tli.TliFnDecl
      "same-name"
      "fixture"
      (string.int->string abi)
      abi
      1
      "export"
      true
      256
      inputs
      params
      (tli.TliType.Never)
      (tli.TliFnSummary
        440
        -9223372036854775807
        extra
        0
        0
        -1
        -1
        -1
        -1
        (tli.tli-call-flow-opaque)
        -1
        (cast 0 : u8)
        0
        0
        0
        (make-array u8 32)))))

(define (tli-test-const [index : i64]) : tli.TliConst
  (match index
    [0 (tli.TliConst.None)]
    [1 (tli.TliConst.I64 -42)]
    [2 (tli.TliConst.U64 -1)]
    [3 (tli.TliConst.F64Bits 0x7ff8000000000001)]
    [4 (tli.TliConst.Bool true)]
    [5 (tli.TliConst.String "é漢")]
    [_
      (let
        [bytes : (__tl_dyn-array u8) (__tl_make-array u8 3)]
        (set! (array-ref bytes 1) (cast 255 : u8))
        (tli.TliConst.Bytes bytes))]))

(define (tli-test-module [reversed? : bool]) : tli.TliModuleRecord
  (let
    [imports : (__tl_dyn-array tli.TliImport) (__tl_make-array tli.TliImport 6)]
    [order : (__tl_dyn-array String) (__tl_make-array String 2)]
    [fns : (__tl_dyn-array tli.TliFnDecl) (__tl_make-array tli.TliFnDecl 4)]
    [values : (__tl_dyn-array tli.TliValueDecl)
      (__tl_make-array tli.TliValueDecl 7)]
    [macros : (__tl_dyn-array tli.TliMacroHandle)
      (__tl_make-array tli.TliMacroHandle 2)]
    [macro-params : (__tl_dyn-array tli.TliMacroParam)
      (__tl_make-array tli.TliMacroParam 1)]
    [kinds : (__tl_dyn-array u8) (__tl_make-array u8 2)]
    [dispatches : (__tl_dyn-array tli.TliDispatchDecl)
      (__tl_make-array tli.TliDispatchDecl 2)]
    (for [i (iterator.range 0 5)]
      (set!
        (array-ref imports (tli-test-slot reversed? 6 i))
        (tli.TliImport
          "dependency"
          i
          "dep"
          (if (= i 2)
            "item"
            "")
          (tli-test-hash i))))
    (set!
      (array-ref imports (tli-test-slot reversed? 6 5))
      (tli.TliImport "dependency" 0 "" "" (tli-test-hash 99)))
    (set! (array-ref order 0) "__global_init_z")
    (set! (array-ref order 1) "__global_init_a")
    (for [i (iterator.range 0 4)]
      (set! (array-ref fns (tli-test-slot reversed? 4 i)) (tli-test-function i)))
    (for [i (iterator.range 0 7)]
      (set!
        (array-ref values (tli-test-slot reversed? 7 i))
        (tli.TliValueDecl
          (string.int->string i)
          "fixture"
          "value.symbol"
          (tli.TliType.Unit)
          (if (= i 0)
            0
            8)
          false
          (__tl_make-array tli.TliExternLinkInput 0)
          (tli-test-const i))))
    (set! (array-ref kinds 1) (cast 29 : u8))
    (set!
      (array-ref macro-params 0)
      (tli.TliMacroParam
        "param"
        (tli.TliType.Tuple (tli-test-types))
        true
        kinds))
    (set!
      (array-ref macros (tli-test-slot reversed? 2 0))
      (tli.TliMacroHandle
        "z-macro"
        "fixture"
        "fixture.z"
        13
        (cast 1 : u8)
        macro-params
        17
        (tli-test-hash 43)))
    (set!
      (array-ref macros (tli-test-slot reversed? 2 1))
      (tli.TliMacroHandle
        "a-macro"
        "fixture"
        "fixture.a"
        2
        (cast 0 : u8)
        (__tl_make-array tli.TliMacroParam 0)
        -1
        (tli-test-hash 0)))
    (set!
      (array-ref dispatches (tli-test-slot reversed? 2 0))
      (tli.TliDispatchDecl
        "dispatch"
        "fixture"
        "dispatch.z"
        0
        (tli.TliType.Func
          (__tl_make-array (tli.TliType.I64))
          (box (tli.TliType.I64)))
        (tli.TliFnSummary
          4
          3
          (__tl_make-array i64 0)
          -1
          -1
          -1
          -1
          -1
          -1
          (tli.tli-call-flow-opaque)
          -1
          (cast 0 : u8)
          0
          0
          0
          (make-array u8 32))))
    (set!
      (array-ref dispatches (tli-test-slot reversed? 2 1))
      (tli.TliDispatchDecl
        "dispatch"
        "fixture"
        "dispatch.a"
        0
        (tli.TliType.Func
          (__tl_make-array (tli.TliType.I64))
          (box (tli.TliType.I64)))
        (tli.TliFnSummary
          16
          0
          (__tl_make-array i64 0)
          -1
          1
          -1
          -1
          -1
          -1
          (tli.tli-call-flow-opaque)
          -1
          (cast 0 : u8)
          0
          0
          0
          (make-array u8 32))))
    (tli.TliModuleRecord
      "fixture"
      "src/fixture.tl"
      (tli-test-hash 52)
      (tli-test-hash 63)
      15
      imports
      order
      (tli-test-decls reversed?)
      fns
      (tli.tli-fn-rows-empty)
      values
      macros
      dispatches
      (let
        [args : (__tl_dyn-array tli.TliType) (__tl_make-array tli.TliType 2)]
        [calls : (__tl_dyn-array tli.TliType) (__tl_make-array tli.TliType 1)]
        (set! (array-ref args 0) (tli.TliType.Struct "fixture.Point"))
        (set! (array-ref args 1) (tli.TliType.Bool))
        (set!
          (array-ref calls 0)
          (tli.TliType.Func args (box (tli.TliType.Unit))))
        calls)
      (let
        [row : (__tl_dyn-array i64) (__tl_make-array i64 1)]
        [sets : (__tl_dyn-array (__tl_dyn-array i64))
          (__tl_make-array (__tl_dyn-array i64) 1)]
        (set! (array-ref row 0) 0)
        (set! (array-ref sets 0) row)
        sets)
      (__tl_make-array 0 7)
      ;; Borrows of row 1's global across a call of set 0, and across any.
      (__tl_make-array 1 0 1 -1)
      (tli-test-write-sets reversed?)
      (__tl_make-array
        (tli.TliGeneratedRow "fixture" "get" 7)
        (tli.TliGeneratedRow "stdlib.eq.generated.i64" "import x" -5))
      (tli-test-foreign-callbacks reversed?)
      (tli.tli-template-payload-empty))))

;; Row 0 is written in either order; row 1 is a single write.
(define (tli-test-write-sets [reversed? : bool]) : (__tl_dyn-array
    (__tl_dyn-array tli.TliGlobalWrite))
  (let
    [writes : (__tl_dyn-array tli.TliGlobalWrite)
      (__tl_make-array tli.TliGlobalWrite 2)]
    [sets : (__tl_dyn-array (__tl_dyn-array tli.TliGlobalWrite))
      (__tl_make-array (__tl_dyn-array tli.TliGlobalWrite) 2)]
    (set!
      (array-ref writes (tli-test-slot reversed? 2 0))
      (tli.TliGlobalWrite "write.z" (cast 2 : u8)))
    (set!
      (array-ref writes (tli-test-slot reversed? 2 1))
      (tli.TliGlobalWrite "write.a" (cast 1 : u8)))
    (set! (array-ref sets 0) writes)
    (set!
      (array-ref sets 1)
      (__tl_make-array (tli.TliGlobalWrite "write.a" (cast 1 : u8))))
    sets))

(define (tli-test-plain-module [name : String] [ty : tli.TliType]) : tli.TliModuleRecord
  (let
    [values : (__tl_dyn-array tli.TliValueDecl)
      (__tl_make-array tli.TliValueDecl 1)]
    (set!
      (array-ref values 0)
      (tli.TliValueDecl
        "value"
        ""
        "value.sym"
        ty
        0
        false
        (__tl_make-array tli.TliExternLinkInput 0)
        (tli.TliConst.None)))
    (tli.TliModuleRecord
      name
      "src/plain.tl"
      (tli-test-hash 1)
      (tli-test-hash 2)
      0
      (__tl_make-array tli.TliImport 0)
      (__tl_make-array String 0)
      (__tl_make-array tli.TliTypeDecl 0)
      (__tl_make-array tli.TliFnDecl 0)
      (tli.tli-fn-rows-empty)
      values
      (__tl_make-array tli.TliMacroHandle 0)
      (__tl_make-array tli.TliDispatchDecl 0)
      (__tl_make-array tli.TliType 0)
      (__tl_make-array (__tl_dyn-array i64) 0)
      (__tl_make-array i64 0)
      (__tl_make-array i64 0)
      (__tl_make-array (__tl_dyn-array tli.TliGlobalWrite) 0)
      (__tl_make-array tli.TliGeneratedRow 0)
      (__tl_make-array tli.TliGlobalWrite 0)
      (tli.tli-template-payload-empty))))

(define (tli-test-bundle [reversed? : bool]) : tli.TliBundle
  (let
    [modules : (__tl_dyn-array tli.TliModuleRecord)
      (__tl_make-array tli.TliModuleRecord 2)]
    (set!
      (array-ref modules (tli-test-slot reversed? 2 0))
      (tli-test-module reversed?))
    (set!
      (array-ref modules (tli-test-slot reversed? 2 1))
      (tli-test-plain-module "α-module" (tli.TliType.I64)))
    (tli.TliBundle
      5
      "test-build"
      "linux-x86_64"
      modules
      (__tl_make-array tli.TliCompactGlobal 0)
      (__tl_make-array tli.TliCompactBodyEntry 0))))

(define (tli-test-encode-plain [ty : tli.TliType]) : (__tl_dyn-array u8)
  (let
    [modules : (__tl_dyn-array tli.TliModuleRecord)
      (__tl_make-array tli.TliModuleRecord 1)]
    (set! (array-ref modules 0) (tli-test-plain-module "plain" ty))
    (codec.tli-encode-bundle
      (&
        (tli.TliBundle
          0
          "build"
          "linux-x86_64"
          modules
          (__tl_make-array tli.TliCompactGlobal 0)
          (__tl_make-array tli.TliCompactBodyEntry 0))))))

(define (tli-test-record [bytes : (& bytes (__tl_dyn-array u8))]) : i64
  (le.read-u64 bytes (+ (le.read-u64 bytes 40) 8)))

(test
  tli-package-template-payload-roundtrip
  (let
    [bundle : tli.TliBundle (tli-test-bundle false)]
    (set! bundle.flags 0)
    (set!
      (array-ref bundle.modules 0).flags
      (bit-or (array-ref bundle.modules 0).flags tli.tli-module-has-templates))
    (set!
      (array-ref bundle.modules 0).templates
      (tli.TliTemplatePayload
        (__tl_make-array (cast 17 : u8))
        (__tl_make-array (cast 23 : u8))))
    (let
      [bytes : (__tl_dyn-array u8) (codec.tli-encode-bundle (& bundle))]
      (match (codec.tli-decode-bundle (& bytes))
        [(Err failure) (io.panic failure.message)]
        [(Ok decoded)
          (let
            [template (& (array-ref decoded.modules 0).templates)]
            [runtime-only (& (array-ref decoded.modules 1).templates)]
            [reencoded : (__tl_dyn-array u8)
              (codec.tli-encode-bundle (& decoded))]
            (test.assert-i64-eq
              (cast (array-ref template.identity 0) : i64)
              17
              "identity bytes")
            (test.assert-i64-eq
              (cast (array-ref template.ast 0) : i64)
              23
              "AST bytes")
            (test.assert-i64-eq
              (array-length runtime-only.ast)
              0
              "runtime-only module")
            (test.assert-true
              (tli-test-bytes-eq? (& bytes) (& reencoded))
              "canonical re-encode"))]))))

(test
  tli-module-is-generated-flag-roundtrip
  (let
    [bundle : tli.TliBundle (tli-test-bundle false)]
    (set!
      (array-ref bundle.modules 0).flags
      (bit-or (array-ref bundle.modules 0).flags tli.tli-module-is-generated))
    (let
      [bytes : (__tl_dyn-array u8) (codec.tli-encode-bundle (& bundle))]
      (match (codec.tli-decode-bundle (& bytes))
        [(Err failure) (io.panic failure.message)]
        [(Ok decoded)
          (test.assert-true
            (!=
              (bit-and
                (array-ref decoded.modules 0).flags
                tli.tli-module-is-generated)
              0)
            "generated module flag survives roundtrip")
          (test.assert-i64-eq
            (bit-and
              (array-ref decoded.modules 1).flags
              tli.tli-module-is-generated)
            0
            "handwritten module flag stays clear")]))))

(define (tli-test-refresh-content! [bytes : (&mut bytes (__tl_dyn-array u8))]) : unit
  (let
    [index-end : i64 (+ (le.read-u64 bytes 40) (le.read-u64 bytes 48))]
    [index : (Array u8 32) (codec.tli-index-digest bytes index-end)]
    (codec.tli-copy-digest! bytes tli.tli-index-digest-offset (& index))
    (let
      [digest : (Array u8 32) (codec.tli-content-digest bytes)]
      (codec.tli-copy-digest! bytes tli.tli-content-digest-offset (& digest)))))

;; The first byte of pool entry 1, after the count and the offset table.
(define (tli-test-pool-text [bytes : (& bytes (__tl_dyn-array u8))]) : i64
  (+ tli.tli-header-size 4 (* 4 (+ (le.read-u32 bytes tli.tli-header-size) 1))))

(define (tli-test-refresh-module!
  [bytes : (&mut bytes (__tl_dyn-array u8))]
  [index : i64]) : unit
  (let
    [entry : i64
      (+ (le.read-u64 bytes 40) (* index tli.tli-directory-entry-size))]
    [digest : (Array u8 32)
      (codec.tli-module-digest
        bytes
        (le.read-u64 bytes (+ entry 8))
        (le.read-u64 bytes (+ entry 16)))]
    (codec.tli-copy-digest! bytes (+ entry 24) (& digest))
    (tli-test-refresh-content! bytes)))

(define (tli-test-round-trip [bytes : (& bytes (__tl_dyn-array u8))]) : tli.TliBundle
  (match (codec.tli-decode-bundle bytes)
    [(codec.TliBundleResult.Err error) (io.panic (& error.message))]
    [(codec.TliBundleResult.Ok bundle)
      (let
        [encoded : (__tl_dyn-array u8) (codec.tli-encode-bundle (& bundle))]
        (test.assert-true
          (tli-test-bytes-eq? bytes (& encoded))
          "decoded bundle re-encodes byte for byte")
        bundle)]))

(test
  tli-canonical-round-trip
  (let
    [bytes : (__tl_dyn-array u8)
      (codec.tli-encode-bundle (& (tli-test-bundle false)))]
    [reversed : (__tl_dyn-array u8)
      (codec.tli-encode-bundle (& (tli-test-bundle true)))]
    (test.assert-true
      (tli-test-bytes-eq? (& bytes) (& reversed))
      "shuffling modules and unordered tables preserves the bytes")
    (let
      [bundle : tli.TliBundle (tli-test-round-trip (& bytes))]
      [module (& (array-ref bundle.modules 0))]
      [fn (& (array-ref module.functions 0))]
      [macro (& (array-ref module.macros 1))]
      [dispatch (& (array-ref module.dispatches 0))]
      (test.assert-string-eq
        (& (array-ref module.imports 3).alias)
        "dep"
        "module item alias")
      (test.assert-string-eq
        (& (array-ref module.imports 3).item)
        "item"
        "module item")
      (test.assert-string-eq
        (& module.name)
        "fixture"
        "UTF-8 byte module order")
      (test.assert-string-eq
        (& (array-ref module.global-inits 0))
        "__global_init_z"
        "startup order stays intact")
      (test.assert-i64-eq
        fn.summary.effect-flags
        440
        "arena argument effect bit")
      (test.assert-i64-eq
        fn.summary.arena-arg-store-mask
        -9223372036854775807
        "arena mask supports bit 63")
      (test.assert-i64-eq
        (array-ref fn.summary.arena-arg-store-extra 1)
        65
        "large arena argument")
      (test.assert-i64-eq fn.summary.arena-call-set 0 "arena call set row")
      (test.assert-i64-eq
        (array-length (array-ref module.arena-call-sets 0))
        1
        "arena call bucket count")
      (test.assert-i64-eq
        (array-ref (array-ref module.arena-call-sets 0) 0)
        0
        "arena call set names the record's type")
      (match (& (array-ref module.arena-call-types 0))
        [(tli.TliType.Func args _)
          (test.assert-i64-eq (array-length args) 2 "arena call bucket arity")
          (match (& (array-ref args 0))
            [(tli.TliType.Struct name)
              (test.assert-string-eq
                name
                "fixture.Point"
                "arena call bucket nominal")]
            [_ (test.assert-true false "arena call bucket struct")])]
        [_ (test.assert-true false "arena call bucket is a function type")])
      (test.assert-i64-eq fn.summary.global-write-set 0 "global write set row")
      (test.assert-i64-eq (array-length module.generated) 2 "generated rows")
      (test.assert-string-eq
        (& (array-ref module.generated 1).module-name)
        "stdlib.eq.generated.i64"
        "generated row module")
      (test.assert-string-eq
        (& (array-ref module.generated 1).name)
        "import x"
        "generated row name")
      (test.assert-i64-eq
        (array-ref module.generated 1).digest
        -5
        "generated row digest")
      (test.assert-i64-eq
        dispatch.summary.global-write-set
        1
        "dispatch global write set row")
      (test.assert-string-eq
        (& (array-ref (array-ref module.global-write-sets 0) 0).symbol)
        "write.a"
        "sorted globals")
      (test.assert-string-eq
        (& (array-ref fn.extern-link-inputs 0).name)
        "-lfixture"
        "link input order")
      (test.assert-i64-eq macro.tlci-entry-index 17 "TLCI handle entry")
      (test.assert-string-eq
        (& dispatch.link-symbol)
        "dispatch.a"
        "dispatch tie-break")
      (test.assert-string-eq
        (& (array-ref module.types 1).cleanup-link-symbol)
        "_tl_fixture_cleanup"
        "producer cleanup archive symbol")
      (match (& (array-ref module.types 1).body)
        [(tli.TliTypeBody.Struct fields)
          (test.assert-true (array-ref fields 0).opaque? "opaque field")
          (test.assert-true (not (array-ref fields 1).opaque?) "public field")
          (test.assert-i64-eq
            (array-ref fields 0).explicit-align
            16
            "explicit field alignment")
          (test.assert-string-eq
            (& (array-ref fields 0).name)
            "high"
            "field order stays intact")]
        [_ (test.assert-true false "expected struct")]))))

(define (tli-test-error-number [kind : (& kind tli.TliDecodeError)]) : i64
  (match kind
    [(tli.TliDecodeError.Magic) 1]
    [(tli.TliDecodeError.SchemaVersion) 2]
    [(tli.TliDecodeError.Flags) 3]
    [(tli.TliDecodeError.Truncated) 4]
    [(tli.TliDecodeError.OffsetOutOfRange) 5]
    [(tli.TliDecodeError.Overlap) 6]
    [(tli.TliDecodeError.Utf8) 7]
    [(tli.TliDecodeError.Limit) 8]
    [(tli.TliDecodeError.StringIdOutOfRange) 9]
    [(tli.TliDecodeError.UnknownTag) 10]
    [(tli.TliDecodeError.DigestMismatch) 11]
    [(tli.TliDecodeError.CfgFingerprintMismatch) 12]
    [(tli.TliDecodeError.CompilerBuildMismatch) 13]
    [(tli.TliDecodeError.TargetMismatch) 14]
    [(tli.TliDecodeError.TrailingBytes) 15]))

(define (tli-test-error!
  [error : (& error tli.TliDecodeFailure)]
  [expected : tli.TliDecodeError]) : unit
  (test.assert-i64-eq
    (tli-test-error-number (& error.kind))
    (tli-test-error-number (& expected))
    (string.copy (& error.message))))

(define (tli-test-invalid-directory!
  [result : codec.TliDirectoryResult]
  [expected : tli.TliDecodeError]) : unit
  (match result
    [(codec.TliDirectoryResult.Err error) (tli-test-error! (& error) expected)]
    [_ (test.assert-true false "directory accepted invalid input")]))

(define (tli-test-invalid-module!
  [result : codec.TliModuleResult]
  [expected : tli.TliDecodeError]) : unit
  (match result
    [(codec.TliModuleResult.Err error) (tli-test-error! (& error) expected)]
    [_ (test.assert-true false "module accepted invalid input")]))

(define (tli-test-invalid-bundle!
  [bytes : (& bytes (__tl_dyn-array u8))]
  [expected : tli.TliDecodeError]) : unit
  (match (codec.tli-decode-bundle bytes)
    [(codec.TliBundleResult.Err error) (tli-test-error! (& error) expected)]
    [_ (test.assert-true false "bundle accepted invalid input")]))

(test
  tli-rejects-global-write-set-out-of-range
  (let
    [bundle : tli.TliBundle (tli-test-bundle false)]
    (let
      [row (&mut (array-ref (array-ref bundle.modules 0).functions 0))]
      (set! row.summary.global-write-set 2))
    (tli-test-invalid-bundle!
      (& (codec.tli-encode-bundle (& bundle)))
      (tli.TliDecodeError.OffsetOutOfRange))))

(test
  tli-rejects-reserved-call-flow-bits
  (for [role (iterator.range 0 5)]
    (let
      [bundle : tli.TliBundle (tli-test-bundle false)]
      (let
        [row (&mut (array-ref (array-ref bundle.modules 0).functions 0))]
        (set!
          (array-ref row.summary.call-flow role)
          (+ tli.tli-call-flow-mask 1)))
      (tli-test-invalid-bundle!
        (& (codec.tli-encode-bundle (& bundle)))
        (tli.TliDecodeError.Flags)))))

;; Rows with and without the optional fact, next to each other: the full
;; decoder, the skim and a row read on demand find the same row ends.
(define (tli-test-foreign-flow-rows! [bundle : tli.TliBundle] [first : i64]) : unit
  (let
    [count : i64 (array-length (array-ref bundle.modules 0).functions)]
    (for [i (iterator.range 0 count)]
      (let
        [row (&mut (array-ref (array-ref bundle.modules 0).functions i))]
        (for [role (iterator.range 0 4)]
          (set! (array-ref row.summary.call-flow role) (+ (* i 8) role)))
        (set!
          (array-ref row.summary.call-flow 4)
          (if (= (% i 2) first)
            (+ tli.tli-call-flow-own i)
            0))))
    (let
      [bytes (codec.tli-encode-bundle (& bundle))]
      [back (tli-test-round-trip (& bytes))]
      [directory (tli-test-owned-directory (& bytes))]
      (match (tli-test-skim (& directory))
        [(codec.TliBudgetedModuleResult.Err error) (io.panic (& error.message))]
        [(codec.TliBudgetedModuleResult.Ok record _)
          (test.assert-i64-eq
            (tli.tli-record-fn-count (& record))
            count
            "every row is skimmed")
          (for [i (iterator.range 0 count)]
            (match (codec.tli-record-fn-row (& directory) (& record) 0 i)
              [(codec.TliFnRowResult.Err error) (io.panic (& error.message))]
              [(codec.TliFnRowResult.Ok one)
                (for [role (iterator.range 0 5)]
                  (let
                    [want : i64
                      (cond
                        [(< role 4) (+ (* i 8) role)]
                        [(= (% i 2) first) (+ tli.tli-call-flow-own i)]
                        [else 0])]
                    (test.assert-i64-eq
                      (array-ref one.summary.call-flow role)
                      want
                      "call flow on demand")
                    (test.assert-i64-eq
                      (array-ref
                        (array-ref (array-ref back.modules 0).functions i).summary.call-flow
                        role)
                      want
                      "decoded call flow")))]))]))))

(test
  tli-foreign-flow-rows-mix-with-others
  (for [first (iterator.range 0 2)]
    (tli-test-foreign-flow-rows! (tli-test-bundle false) first)
    (tli-test-foreign-flow-rows! (tli-test-compact-bundle) first)))

;; The bytes of a bundle whose first row has the optional fact, or not.
(define (tli-test-foreign-flow-bytes [fact : i64]) : (__tl_dyn-array u8)
  (let
    [bundle : tli.TliBundle (tli-test-bundle false)]
    [row (&mut (array-ref (array-ref bundle.modules 0).functions 0))]
    (set! (array-ref row.summary.call-flow 4) fact)
    (codec.tli-encode-bundle (& bundle))))

;; The flag alone says whether a row has the fact: with the word but not the
;; flag, or the flag but not the word, the record does not end where it should.
(test
  tli-rejects-a-foreign-flow-word-and-flag-that-disagree
  (let
    [with : (__tl_dyn-array u8)
      (tli-test-foreign-flow-bytes tli.tli-call-flow-own)]
    [without : (__tl_dyn-array u8) (tli-test-foreign-flow-bytes 0)]
    [at : i64 (tli-test-record (& with))]
    ;; Nothing before the row's flags differs.
    (while (= (array-ref with at) (array-ref without at))
      (+= at 1))
    (test.assert-i64-eq
      (- (cast (array-ref with at) : i64) (cast (array-ref without at) : i64))
      (shr tli.tli-fn-has-foreign-flow 16)
      "the byte of the flag")
    (let
      [flag : u8 (array-ref with at)]
      (set! (array-ref with at) (array-ref without at))
      (set! (array-ref without at) flag))
    (for [bytes (array with without)]
      (match (codec.tli-decode-bundle (& bytes))
        [(codec.TliBundleResult.Err _) unit]
        [_ (io.panic "the decoder accepted the row")])
      (match (tli-test-skim (& (tli-test-owned-directory (& bytes))))
        [(codec.TliBudgetedModuleResult.Err _) unit]
        [_ (io.panic "the skim accepted the row")]))))

(test
  tli-rejects-empty-global-write-set
  (let
    [bundle : tli.TliBundle (tli-test-bundle false)]
    (set!
      (array-ref (array-ref bundle.modules 0).global-write-sets 1)
      (__tl_make-array tli.TliGlobalWrite 0))
    (tli-test-invalid-bundle!
      (& (codec.tli-encode-bundle (& bundle)))
      (tli.TliDecodeError.UnknownTag))))

(test
  tli-borrowed-calls-round-trip-and-fail-closed
  (let
    [bundle : tli.TliBundle (tli-test-bundle false)]
    [back : tli.TliBundle
      (tli-test-round-trip (& (codec.tli-encode-bundle (& bundle))))]
    [rows (& (array-ref back.modules 0).borrowed-calls)]
    (test.assert-i64-eq (array-length (deref rows)) 4 "two borrows")
    (test.assert-i64-eq (array-ref (deref rows) 2) 1 "write set row")
    (test.assert-i64-eq (array-ref (deref rows) 3) -1 "any signature")
    ;; A global set the record lacks, none, one of two globals, a call set it
    ;; lacks, half a borrow.
    (tli-test-borrowed-rejects! (__tl_make-array 2 0))
    (tli-test-borrowed-rejects! (__tl_make-array -1 0))
    (tli-test-borrowed-rejects! (__tl_make-array 0 0))
    (tli-test-borrowed-rejects! (__tl_make-array 1 1))
    (tli-test-borrowed-rejects! (__tl_make-array 1 0 1))))

;; A bundle with the call-set rows [a], [unit], [unit, a] and `last`, of which
;; `rows` are assumed.
(define (tli-test-assumed
  [rows : (__tl_dyn-array i64)]
  [last : (__tl_dyn-array i64)]) : (__tl_dyn-array u8)
  (let
    [bundle : tli.TliBundle (tli-test-bundle false)]
    [module (&mut (array-ref bundle.modules 0))]
    (set!
      module.arena-call-types
      (__tl_make-array
        (tli.tli-clone-type (& (array-ref module.arena-call-types 0)))
        (tli.TliType.Unit)))
    (set!
      module.arena-call-sets
      (__tl_make-array
        (__tl_make-array 0)
        (__tl_make-array 1)
        (__tl_make-array 1 0)
        last))
    (set! module.assumed-calls rows)
    (codec.tli-encode-bundle (& bundle))))

(define (tli-test-assumed-rejects!
  [rows : (__tl_dyn-array i64)]
  [last : (__tl_dyn-array i64)]) : unit
  (let
    [bytes (tli-test-assumed rows last)]
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.OffsetOutOfRange))
    (match (tli-test-skim (& (tli-test-owned-directory (& bytes))))
      [(codec.TliBudgetedModuleResult.Err error)
        (tli-test-error! (& error) (tli.TliDecodeError.OffsetOutOfRange))]
      [_ (io.panic "skim accepted a bad assumed row")])))

(test
  tli-assumed-calls-round-trip-and-fail-closed
  (let
    [back : tli.TliBundle
      (tli-test-round-trip
        (& (tli-test-assumed (__tl_make-array 0 7 1 1 2 1) (__tl_make-array 0))))]
    [module (& (array-ref back.modules 0))]
    [rows (& module.assumed-calls)]
    (test.assert-i64-eq (array-length (deref rows)) 6 "three rows")
    (test.assert-i64-eq (array-ref (deref rows) 1) 7 "every store")
    (test.assert-i64-eq (array-ref (deref rows) 5) 1 "stores into a global")
    ;; The type `unit` means any function value, next to a signature too.
    (for [row (iterator.range 1 3)]
      (let
        [set (& (array-ref module.arena-call-sets row))]
        (test.assert-i64-eq (array-length (deref set)) row "entries")
        (match (& (array-ref module.arena-call-types (array-ref (deref set) 0)))
          [(tli.TliType.Unit) unit]
          [_ (io.panic "the entry for any function value changed")])))
    (test.assert-i64-eq
      (array-length
        (array-ref
          (tli-test-round-trip
            (& (tli-test-assumed (__tl_make-array i64 0) (__tl_make-array 0)))).modules
          0).assumed-calls)
      0
      "no assumption")
    ;; A row the record lacks, no question, none about globals, an unknown
    ;; one, a row twice, rows out of order, half a pair.
    (tli-test-assumed-rejects! (__tl_make-array 4 1) (__tl_make-array 0))
    (tli-test-assumed-rejects! (__tl_make-array 0 0) (__tl_make-array 0))
    (tli-test-assumed-rejects! (__tl_make-array 0 6) (__tl_make-array 0))
    (tli-test-assumed-rejects! (__tl_make-array 0 9) (__tl_make-array 0))
    (tli-test-assumed-rejects! (__tl_make-array 0 1 0 3) (__tl_make-array 0))
    (tli-test-assumed-rejects! (__tl_make-array 1 1 0 3) (__tl_make-array 0))
    (tli-test-assumed-rejects! (__tl_make-array 0 1 1) (__tl_make-array 0))
    ;; Any function value, alone or next to a signature, asked about more than
    ;; stores into a global.
    (tli-test-assumed-rejects! (__tl_make-array 1 3) (__tl_make-array 0))
    (tli-test-assumed-rejects! (__tl_make-array 1 5) (__tl_make-array 0))
    (tli-test-assumed-rejects! (__tl_make-array 2 7) (__tl_make-array 0))
    ;; An empty row, and one that names a type the record lacks.
    (tli-test-assumed-rejects! (__tl_make-array 3 1) (__tl_make-array i64 0))
    (tli-test-assumed-rejects! (__tl_make-array 0 1) (__tl_make-array 2))))

;; A row's `call-set` is on the wire only under HAS_INDIRECT_EFFECTS; -1 there
;; means any signature. A row the record lacks fails the decode and the skim.
(define (tli-test-call-set [flags : i64] [set : i64]) : tli.TliBundle
  (let
    [bundle : tli.TliBundle (tli-test-bundle false)]
    (for [index
      (iterator.range 0 (array-length (array-ref bundle.modules 0).functions))]
      (let
        [row (&mut (array-ref (array-ref bundle.modules 0).functions index))]
        (set! row.summary.effect-flags flags)
        (set! row.summary.call-set set)))
    (set!
      (array-ref (array-ref bundle.modules 0).dispatches 0).summary.effect-flags
      flags)
    (set!
      (array-ref (array-ref bundle.modules 0).dispatches 0).summary.call-set
      set)
    bundle))

(define (tli-test-call-set-reads! [flags : i64] [set : i64] [want : i64]) : unit
  (let
    [back : tli.TliBundle
      (tli-test-round-trip
        (& (codec.tli-encode-bundle (& (tli-test-call-set flags set)))))]
    [module (& (array-ref back.modules 0))]
    (test.assert-i64-eq
      (array-ref module.functions 0).summary.call-set
      want
      "function call set")
    (test.assert-i64-eq
      (array-ref module.dispatches 1).summary.call-set
      want
      "dispatch call set")))

(test
  tli-call-sets-round-trip-and-fail-closed
  (tli-test-call-set-reads! tli.tli-fn-has-indirect-effects 0 0)
  (tli-test-call-set-reads! tli.tli-fn-has-indirect-effects -1 -1)
  (tli-test-call-set-reads! 0 0 -1)
  (let
    [bytes
      (codec.tli-encode-bundle
        (& (tli-test-call-set tli.tli-fn-has-indirect-effects 1)))]
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.OffsetOutOfRange))
    (match (tli-test-skim (& (tli-test-owned-directory (& bytes))))
      [(codec.TliBudgetedModuleResult.Err error)
        (tli-test-error! (& error) (tli.TliDecodeError.OffsetOutOfRange))]
      [(codec.TliBudgetedModuleResult.Ok _ _)
        (io.panic "skim accepted a call set its record lacks")])))

(test
  tli-rejects-unknown-global-access
  (for [access (iterator.range 0 6)]
    (let
      [bundle : tli.TliBundle (tli-test-bundle false)]
      (set!
        (array-ref (array-ref bundle.modules 0).global-write-sets 1)
        (__tl_make-array (tli.TliGlobalWrite "write.a" (cast access : u8))))
      (let
        [bytes (codec.tli-encode-bundle (& bundle))]
        (if (and (>= access 1) (<= access 3))
          (let
            [_ (tli-test-round-trip (& bytes))]
            unit)
          (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.UnknownTag)))))))

(define (tli-test-borrowed-rejects! [rows : (__tl_dyn-array i64)]) : unit
  (let
    [bundle : tli.TliBundle (tli-test-bundle false)]
    (set! (array-ref bundle.modules 0).borrowed-calls rows)
    (tli-test-invalid-bundle!
      (& (codec.tli-encode-bundle (& bundle)))
      (tli.TliDecodeError.OffsetOutOfRange))))

(test
  tli-bad-header
  (let
    [bytes : (__tl_dyn-array u8) (tli-test-encode-plain (tli.TliType.I64))]
    [short : (__tl_dyn-array u8) (__tl_make-array u8 3)]
    [length : i64 (array-length bytes)]
    (tli-test-invalid-bundle! (& short) (tli.TliDecodeError.Truncated))
    (le.set-u32! (&mut bytes) 0 0)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.Magic))
    (le.set-u32! (&mut bytes) 0 tli.tli-magic)
    (le.set-u32! (&mut bytes) 4 1)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.SchemaVersion))
    ;; Schema 33 still had an `Alloc` instruction.
    (le.set-u32! (&mut bytes) 4 33)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.SchemaVersion))
    (le.set-u32! (&mut bytes) 4 tli.tli-schema-version)
    (le.set-u32! (&mut bytes) 8 8)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.Flags))
    (le.set-u32! (&mut bytes) 8 tli.tli-has-compact-ir)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.OffsetOutOfRange))
    (le.set-u32! (&mut bytes) 8 0)
    (le.set-u64! (&mut bytes) 16 (+ length 1))
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.Truncated))
    (le.set-u64! (&mut bytes) 16 (- length 1))
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.TrailingBytes))
    (le.set-u64! (&mut bytes) 16 length)
    (le.set-u64! (&mut bytes) 24 -1)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.OffsetOutOfRange))
    (le.set-u64! (&mut bytes) 24 (- tli.tli-header-size 1))
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.Overlap))
    (le.set-u64! (&mut bytes) 24 tli.tli-header-size)
    (le.set-u64! (&mut bytes) 64 1)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.OffsetOutOfRange))
    (le.set-u64! (&mut bytes) 64 0)
    (le.set-u32! (&mut bytes) 12 0xffffffff)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.Limit))))

(test
  tli-bad-pool-and-directory
  (let
    [bytes : (__tl_dyn-array u8) (tli-test-encode-plain (tli.TliType.I64))]
    [entry : i64 (le.read-u64 (& bytes) 40)]
    [start : i64 (tli-test-record (& bytes))]
    [build : i64 (le.read-u32 (& bytes) 72)]
    [text : i64 (tli-test-pool-text (& bytes))]
    [first : u8 (array-ref bytes text)]
    (set! (array-ref bytes text) (cast 0xff : u8))
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.DigestMismatch))
    (tli-test-refresh-content! (&mut bytes))
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.Utf8))
    (set! (array-ref bytes text) first)
    (le.set-u32! (&mut bytes) (+ tli.tli-header-size 8) 7)
    (tli-test-refresh-content! (&mut bytes))
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.UnknownTag))
    (le.set-u32! (&mut bytes) (+ tli.tli-header-size 8) 0)
    (tli-test-refresh-content! (&mut bytes))
    (le.set-u32! (&mut bytes) 72 0xffffffff)
    (tli-test-refresh-content! (&mut bytes))
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.StringIdOutOfRange))
    (le.set-u32! (&mut bytes) 72 build)
    (le.set-u64! (&mut bytes) (+ entry 8) (- start 1))
    (tli-test-refresh-content! (&mut bytes))
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.Overlap))
    (le.set-u64! (&mut bytes) (+ entry 8) start)
    (le.set-u64! (&mut bytes) (+ entry 16) -1)
    (tli-test-refresh-content! (&mut bytes))
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.OffsetOutOfRange))))

(test
  tli-lazy-record-cursor-is-bounded-by-its-snapshot
  (let
    [bytes : (__tl_dyn-array u8) (tli-test-encode-plain (tli.TliType.I64))]
    [start : i64 (tli-test-record (& bytes))]
    [short-digest : (Array u8 32) (codec.tli-module-digest (& bytes) start 4)]
    (match (codec.tli-decode-directory-for
      (& bytes)
      "build"
      "linux-x86_64"
      codec.TliTrust.Lazy)
      [(Err error) (io.panic (& error.message))]
      [(Ok directory)
        (set! (array-ref bytes start) (cast 255 : u8))
        (match (codec.tli-decode-module-at (& directory) 0)
          [(Err error) (io.panic (& error.message))]
          [(Ok _) unit])
        ;; The digest passes for the short record, but the source path ID
        ;; begins beyond its range, even though it exists in the snapshot.
        (set! (array-ref directory.entries 0).record-len 4)
        (set! (array-ref directory.entries 0).module-sha256 short-digest)
        (match (codec.tli-decode-module-at (& directory) 0)
          [(Err error)
            (tli-test-error! (& error) (tli.TliDecodeError.Truncated))
            (test.assert-i64-eq
              error.offset
              (+ start 4)
              "absolute short-record offset")]
          [(Ok _) (io.panic "record cursor read past the declared record")])])))

(test
  tli-full-open-checks-index-digest-and-lazy-checks-module-digest
  (let
    [bytes : (__tl_dyn-array u8) (tli-test-encode-plain (tli.TliType.I64))]
    [start : i64 (tli-test-record (& bytes))]
    (match (codec.tli-decode-directory-for
      (& bytes)
      "build"
      "linux-x86_64"
      codec.TliTrust.Lazy)
      [(codec.TliDirectoryResult.Err error)
        (test.assert-true false error.message)]
      [(codec.TliDirectoryResult.Ok _) unit])
    ;; Corrupt `index_sha256` and recompute only `content_sha256`: full open
    ;; still rejects the stale `index_sha256` before accepting the bundle.
    (let
      [saved : u8 (array-ref bytes tli.tli-index-digest-offset)]
      (set!
        (array-ref bytes tli.tli-index-digest-offset)
        (cast (bit-xor (cast saved : i64) 1) : u8))
      (let
        [content : (Array u8 32) (codec.tli-content-digest (& bytes))]
        (codec.tli-copy-digest!
          (&mut bytes)
          tli.tli-content-digest-offset
          (& content)))
      (tli-test-invalid-directory!
        (codec.tli-decode-directory-for
          (& bytes)
          "build"
          "linux-x86_64"
          codec.TliTrust.Verify)
        (tli.TliDecodeError.DigestMismatch))
      (set! (array-ref bytes tli.tli-index-digest-offset) saved)
      (tli-test-refresh-content! (&mut bytes)))
    ;; Lazy open skips `index_sha256` and `content_sha256`, but still rejects
    ;; tampered module record bytes via `module_sha256` when decoding a record.
    (let
      [saved-rec : u8 (array-ref bytes start)]
      (set!
        (array-ref bytes start)
        (cast (bit-xor (cast saved-rec : i64) 1) : u8))
      (match (codec.tli-decode-directory-for
        (& bytes)
        "build"
        "linux-x86_64"
        codec.TliTrust.Lazy)
        [(codec.TliDirectoryResult.Err error)
          (test.assert-true false error.message)]
        [(codec.TliDirectoryResult.Ok directory)
          (match (codec.tli-decode-module-at (& directory) 0)
            [(codec.TliModuleResult.Err error)
              (tli-test-error! (& error) (tli.TliDecodeError.DigestMismatch))]
            [(codec.TliModuleResult.Ok _)
              (test.assert-true false "lazy decode accepted bad module_sha256")])])
      (set! (array-ref bytes start) saved-rec))))

(test
  tli-owned-open-skips-module-digest-and-lazy-open-rejects-it
  (let
    [bytes : (__tl_dyn-array u8) (tli-test-encode-plain (tli.TliType.I64))]
    [entry : i64 (+ (le.read-u64 (& bytes) 40) 24)]
    ;; Intact record bytes under a stale `module_sha256`.
    (set!
      (array-ref bytes entry)
      (cast (bit-xor (cast (array-ref bytes entry) : i64) 1) : u8))
    (tli-test-refresh-content! (&mut bytes))
    (match (codec.tli-decode-directory-for
      (& bytes)
      "build"
      "linux-x86_64"
      codec.TliTrust.Lazy)
      [(codec.TliDirectoryResult.Err error) (io.panic (& error.message))]
      [(codec.TliDirectoryResult.Ok directory)
        (match (codec.tli-decode-module-at (& directory) 0)
          [(codec.TliModuleResult.Err error)
            (tli-test-error! (& error) (tli.TliDecodeError.DigestMismatch))]
          [(codec.TliModuleResult.Ok _)
            (io.panic "lazy decode accepted a stale module_sha256")])])
    ;; The compiler-owned tier checks structure and identity, not digests.
    (match (codec.tli-decode-directory-for
      (& bytes)
      "build"
      "linux-x86_64"
      codec.TliTrust.Owned)
      [(codec.TliDirectoryResult.Err error) (io.panic (& error.message))]
      [(codec.TliDirectoryResult.Ok directory)
        (match (codec.tli-decode-module-at (& directory) 0)
          [(codec.TliModuleResult.Err error) (io.panic (& error.message))]
          [(codec.TliModuleResult.Ok _) unit])])
    (tli-test-invalid-directory!
      (codec.tli-decode-directory-for
        (& bytes)
        "other-build"
        "linux-x86_64"
        codec.TliTrust.Owned)
      (tli.TliDecodeError.CompilerBuildMismatch))))

(test
  tli-bad-record
  (let
    [bytes : (__tl_dyn-array u8) (tli-test-encode-plain (tli.TliType.I64))]
    [start : i64 (tli-test-record (& bytes))]
    (set! (array-ref bytes (+ start 108)) (cast 39 : u8))
    (tli-test-refresh-content! (&mut bytes))
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.DigestMismatch))
    (tli-test-refresh-module! (&mut bytes) 0)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.UnknownTag))
    (set! (array-ref bytes (+ start 108)) (cast 17 : u8))
    (tli-test-refresh-module! (&mut bytes) 0)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.UnknownTag))
    (set! (array-ref bytes (+ start 108)) (cast 0 : u8))
    (le.set-u32! (&mut bytes) (+ start 76) 0xffffffff)
    (tli-test-refresh-module! (&mut bytes) 0)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.Limit))
    (le.set-u32! (&mut bytes) (+ start 76) 10)
    (tli-test-refresh-module! (&mut bytes) 0)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.Truncated))))

(define (tli-test-nested [depth : i64]) : tli.TliType
  (if (= depth 1)
    (tli.TliType.U8)
    (tli.TliType.Box (box (tli-test-nested (- depth 1))))))

(test
  tli-recursion-boundary
  (let
    [bytes : (__tl_dyn-array u8) (tli-test-encode-plain (tli-test-nested 64))]
    [decoded : tli.TliBundle (tli-test-round-trip (& bytes))]
    [deep : (__tl_dyn-array u8) (tli-test-encode-plain (tli-test-nested 65))]
    (test.assert-i64-eq (array-length decoded.modules) 1 "depth 64 is accepted")
    (tli-test-invalid-bundle! (& deep) (tli.TliDecodeError.Limit))))

(test
  tli-compatibility-checks-and-lazy-records
  (let
    [bytes : (__tl_dyn-array u8)
      (codec.tli-encode-bundle (& (tli-test-bundle false)))]
    [next-entry : i64
      (+ (le.read-u64 (& bytes) 40) tli.tli-directory-entry-size)]
    [bad-record : i64 (le.read-u64 (& bytes) (+ next-entry 8))]
    (set! (array-ref bytes (+ bad-record 108)) (cast 222 : u8))
    (tli-test-refresh-module! (&mut bytes) 1)
    (tli-test-invalid-directory!
      (codec.tli-decode-directory-for
        (& bytes)
        "wrong"
        "linux-x86_64"
        codec.TliTrust.Verify)
      (tli.TliDecodeError.CompilerBuildMismatch))
    (tli-test-invalid-directory!
      (codec.tli-decode-directory-for
        (& bytes)
        "test-build"
        "wrong"
        codec.TliTrust.Verify)
      (tli.TliDecodeError.TargetMismatch))
    (match (codec.tli-decode-directory-for
      (& bytes)
      "test-build"
      "linux-x86_64"
      codec.TliTrust.Verify)
      [(codec.TliDirectoryResult.Err error)
        (test.assert-true false error.message)]
      [(codec.TliDirectoryResult.Ok directory)
        (test.assert-i64-eq
          (array-length directory.entries)
          2
          "both modules are listed")
        (tli-test-invalid-module!
          (codec.tli-decode-module-at (& directory) -1)
          (tli.TliDecodeError.OffsetOutOfRange))
        (tli-test-invalid-module!
          (codec.tli-decode-module-at (& directory) 1)
          (tli.TliDecodeError.UnknownTag))
        (match (codec.tli-decode-module-at (& directory) 0)
          [(codec.TliModuleResult.Err error)
            (test.assert-true false error.message)]
          [(codec.TliModuleResult.Ok module)
            (test.assert-string-eq
              (& module.name)
              "fixture"
              "good module decodes independently")])])
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.UnknownTag))))

(test
  tli-v39-wire-tags-and-digests
  (let
    [wire : (__tl_dyn-array u8) (tli-test-encode-plain (tli.TliType.I64))]
    [bundle : tli.TliBundle (tli-test-bundle false)]
    [types : (__tl_dyn-array tli.TliType) (tli-test-types)]
    [writer : codec.TliWriteContext
      (codec.tli-write-context-new
        (codec.tli-collect-pool (& bundle))
        (__tl_make-array codec.TliCompactBodyMeta 0))]
    (test.assert-i64-eq (array-length wire) 439 "runtime-only exemplar length")
    (test.assert-i64-eq (le.read-u32 (& wire) 4) 39 "wire schema")
    (test.assert-i64-eq
      (tli-test-record (& wire))
      284
      "runtime-only exemplar record offset")
    (match (codec.tli-decode-directory (& wire))
      [(codec.TliDirectoryResult.Err error)
        (test.assert-true false error.message)]
      [(codec.TliDirectoryResult.Ok directory)
        (let
          [entry (& (array-ref directory.entries 0))]
          (test.assert-owned-string-eq
            (sha256.to-hex (& (sha256.Sha256Digest directory.content-sha256)))
            "217952af6ec8c3051cc4e28fa573f1d248487dc109fe3005516f7fa6054dca15"
            "independently computed content digest")
          (let
            [index : (Array u8 32) (make-array u8 32)]
            (for [byte (iterator.range 0 32)]
              (set!
                (array-ref index byte)
                (array-ref wire (+ tli.tli-index-digest-offset byte))))
            (test.assert-owned-string-eq
              (sha256.to-hex (& (sha256.Sha256Digest index)))
              "63f47531e454393d587ca5991726ebd9f4f957577304e14895f89d607d90a7cd"
              "independently computed index digest"))
          (test.assert-owned-string-eq
            (sha256.to-hex (& (sha256.Sha256Digest entry.module-sha256)))
            "f434d6cdd3c435498ce9f4fafc4ea8c8b7d67366a2a68338b5958cee31713146"
            "independently computed module digest"))])
    (for [tag (iterator.range 0 (array-length types))]
      (let
        [start : i64 writer.out.len]
        (codec.tli-write-type! (&mut writer) (& (array-ref types tag)))
        (test.assert-i64-eq
          (cast (array-ref writer.out.slots start) : i64)
          tag
          "every frozen TliType wire tag")))))

(test
  tli-rejects-noncanonical-order-and-reserved-type-tags
  (let
    [bytes : (__tl_dyn-array u8)
      (codec.tli-encode-bundle (& (tli-test-bundle false)))]
    [start : i64 (tli-test-record (& bytes))]
    [dir : i64 (le.read-u64 (& bytes) 40)]
    ;; Six imports of 45 bytes, two startup symbols, and their list counts.
    [first-import : i64 (+ start 80)]
    [first-type : i64 (+ first-import (* 6 45) 12 4)]
    [repr : i64 (+ first-type 29)]
    [cleanup : i64 (+ first-type 38)]
    ;; Enum (63 bytes), struct (118 bytes), then the function count.
    [first-struct : i64 (+ first-type 63)]
    [first-fn : i64 (+ first-struct 118 4)]
    ;; Struct metadata and field count (63 bytes), then the first field's
    ;; 22 bytes before its boolean opacity tag.
    [field-opacity : i64 (+ first-struct 63 22)]
    [first-name : i64 (le.read-u32 (& bytes) dir)]
    [second-name : i64 (le.read-u32 (& bytes) (+ dir 56))]
    (le.set-u32! (&mut bytes) dir second-name)
    (le.set-u32! (&mut bytes) (+ dir 56) first-name)
    (tli-test-refresh-content! (&mut bytes))
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.UnknownTag))
    (le.set-u32! (&mut bytes) dir first-name)
    (le.set-u32! (&mut bytes) (+ dir 56) second-name)
    (set! (array-ref bytes (+ first-import 4)) (cast 3 : u8))
    (tli-test-refresh-module! (&mut bytes) 0)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.UnknownTag))
    (set! (array-ref bytes (+ first-import 4)) (cast 0 : u8))
    (set! (array-ref bytes repr) (cast 2 : u8))
    (tli-test-refresh-module! (&mut bytes) 0)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.UnknownTag))
    (set! (array-ref bytes repr) (cast 0 : u8))
    (set! (array-ref bytes cleanup) (cast 2 : u8))
    (tli-test-refresh-module! (&mut bytes) 0)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.UnknownTag))
    (set! (array-ref bytes cleanup) (cast 0 : u8))
    (set! (array-ref bytes field-opacity) (cast 2 : u8))
    (tli-test-refresh-module! (&mut bytes) 0)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.UnknownTag))
    (set! (array-ref bytes field-opacity) (cast 1 : u8))
    (set! (array-ref bytes (+ first-fn 12)) (cast 4 : u8))
    (tli-test-refresh-module! (&mut bytes) 0)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.UnknownTag))
    (set! (array-ref bytes (+ first-fn 12)) (cast 0 : u8))
    (set! (array-ref bytes (+ first-fn 13)) (cast 4 : u8))
    (tli-test-refresh-module! (&mut bytes) 0)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.UnknownTag))
    (set! (array-ref bytes (+ first-fn 13)) (cast 1 : u8))
    (set! (array-ref bytes (+ first-fn 18)) (cast 2 : u8))
    (tli-test-refresh-module! (&mut bytes) 0)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.UnknownTag))))

(test
  tli-rejects-trailing-record-bytes
  (let
    [clean : (__tl_dyn-array u8) (tli-test-encode-plain (tli.TliType.I64))]
    [size : i64 (array-length clean)]
    [bytes : (__tl_dyn-array u8) (__tl_make-array u8 (+ size 1))]
    [entry : i64 (le.read-u64 (& clean) 40)]
    [record-size : i64 (le.read-u64 (& clean) (+ entry 16))]
    (buf.byte-buf-builder-copy-array-range-into (&mut bytes) 0 (& clean) 0 size)
    (le.set-u64! (&mut bytes) 16 (+ size 1))
    (le.set-u64! (&mut bytes) (+ entry 16) (+ record-size 1))
    (tli-test-refresh-module! (&mut bytes) 0)
    (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.TrailingBytes))))

(test
  tli-preserves-nul-in-utf8-text
  (let
    [raw : (__tl_dyn-array u8)
      (__tl_make-array (cast 0xce : u8) (cast 0xb1 : u8) (cast 0 : u8))]
    [text : String
      (unsafe
        (string-from-bytes
          (ptr-cast (__tl_array-data raw) : (Ptr u8))
          (array-length raw)))]
    [module : tli.TliModuleRecord
      (tli-test-plain-module "plain" (tli.TliType.String))]
    (set!
      (array-ref module.values 0)
      (tli.TliValueDecl
        "value"
        ""
        "value.sym"
        (tli.TliType.String)
        8
        false
        (__tl_make-array tli.TliExternLinkInput 0)
        (tli.TliConst.String (string.copy (& text)))))
    (let
      [modules : (__tl_dyn-array tli.TliModuleRecord)
        (__tl_make-array tli.TliModuleRecord 1)]
      (set! (array-ref modules 0) module)
      (let
        [bytes : (__tl_dyn-array u8)
          (codec.tli-encode-bundle
            (&
              (tli.TliBundle
                0
                (string.copy (& text))
                "linux-x86_64"
                modules
                (__tl_make-array tli.TliCompactGlobal 0)
                (__tl_make-array tli.TliCompactBodyEntry 0))))]
        [decoded : tli.TliBundle (tli-test-round-trip (& bytes))]
        [mod (& (array-ref decoded.modules 0))]
        (test.assert-string-eq
          (& decoded.compiler-build)
          (& text)
          "NUL in pooled text")
        (match (& (array-ref mod.values 0).const-value)
          [(tli.TliConst.String value)
            (test.assert-string-eq value (& text) "NUL in constant text")]
          [_ (test.assert-true false "expected string constant")])))))

(define (tli-test-compact-ir-body) : tli.TliCompactIrBody
  (let
    [params : (__tl_dyn-array tli.TliCompactParam)
      (__tl_make-array tli.TliCompactParam 2)]
    [instrs : (__tl_dyn-array tli.TliCompactInstr)
      (__tl_make-array tli.TliCompactInstr 4)]
    [blocks : (__tl_dyn-array tli.TliCompactBlock)
      (__tl_make-array tli.TliCompactBlock 1)]
    [call-args : (__tl_dyn-array tli.TliCompactValue)
      (__tl_make-array tli.TliCompactValue 1)]
    [extern-refs : (__tl_dyn-array tli.TliCompactExternRef)
      (__tl_make-array tli.TliCompactExternRef 1)]
    [ext-params : (__tl_dyn-array tli.TliType) (__tl_make-array tli.TliType 1)]
    [rs-slot-types : (__tl_dyn-array tli.TliType)
      (__tl_make-array tli.TliType 0)]
    (set! (array-ref params 0) (tli.TliCompactParam "x" (tli.TliType.F64) 0))
    (set! (array-ref params 1) (tli.TliCompactParam "y" (tli.TliType.F64) 1))
    (set! (array-ref call-args 0) (tli.TliCompactValue.Var 0))
    (set! (array-ref ext-params 0) (tli.TliType.F64))
    (set!
      (array-ref extern-refs 0)
      (tli.TliCompactExternRef
        "_tl_helper"
        0
        "_tl_helper"
        (tli.TliType.Func ext-params (box (tli.TliType.F64)))
        (tli.TliCompactReturnStorage.None)
        true))
    (set!
      (array-ref instrs 0)
      (tli.TliCompactInstr.BinOp
        2
        (tli.TliCompactBinOp.Add)
        (tli.TliCompactValue.Var 0)
        (tli.TliCompactValue.Var 1)
        (tli.TliType.F64)))
    (set!
      (array-ref instrs 1)
      (tli.TliCompactInstr.Call
        3
        "_tl_helper"
        (tli.TliCompactCallArgs call-args -1)
        (tli.TliType.F64)))
    (set!
      (array-ref instrs 2)
      (tli.TliCompactInstr.UnOp
        4
        (tli.TliCompactUnOp.Neg)
        (tli.TliCompactValue.Var 3)
        (tli.TliType.F64)))
    (set!
      (array-ref instrs 3)
      (tli.TliCompactInstr.Return true (tli.TliCompactValue.Var 4)))
    (set! (array-ref blocks 0) (tli.TliCompactBlock 0 instrs))
    (tli.TliCompactIrBody
      0
      4
      params
      (tli.TliType.F64)
      5
      blocks
      (tli.TliCompactReturnStorage.Some
        0
        0
        16
        8
        (tli.TliType.F64)
        (tli.TliType.F64)
        rs-slot-types
        (tli.TliType.F64))
      extern-refs)))

(define (tli-test-spmd-expr) : tli.TliSpmdExpr
  (let
    [args : (__tl_dyn-array tli.TliSpmdExpr)
      (__tl_make-array tli.TliSpmdExpr 2)]
    (set! (array-ref args 0) (tli.TliSpmdExpr.Var "x"))
    (set!
      (array-ref args 1)
      (tli.TliSpmdExpr.Literal (tli.TliSpmdLiteral.Float "1.0")))
    (tli.TliSpmdExpr.If
      (box (tli.TliSpmdExpr.Call (box (tli.TliSpmdExpr.Var "<")) args))
      (box (tli.TliSpmdExpr.Var "x"))
      (box (tli.TliSpmdExpr.Var "y")))))

(define (tli-test-deep-spmd-expr [depth : i64]) : tli.TliSpmdExpr
  (if (= depth 1)
    (tli.TliSpmdExpr.Var "x")
    (tli.TliSpmdExpr.Unary 0 (box (tli-test-deep-spmd-expr (- depth 1))))))

(define (tli-test-compact-bundle) : tli.TliBundle
  (let
    [mod : tli.TliModuleRecord
      (tli-test-plain-module "compact.mod" (tli.TliType.F64))]
    [fns : (__tl_dyn-array tli.TliFnDecl) (__tl_make-array tli.TliFnDecl 3)]
    [p2 : (__tl_dyn-array tli.TliParam) (__tl_make-array tli.TliParam 2)]
    [p2b : (__tl_dyn-array tli.TliParam) (__tl_make-array tli.TliParam 2)]
    [p2c : (__tl_dyn-array tli.TliParam) (__tl_make-array tli.TliParam 2)]
    [globals : (__tl_dyn-array tli.TliCompactGlobal)
      (__tl_make-array tli.TliCompactGlobal 1)]
    [bodies : (__tl_dyn-array tli.TliCompactBodyEntry)
      (__tl_make-array tli.TliCompactBodyEntry 3)]
    [modules : (__tl_dyn-array tli.TliModuleRecord)
      (__tl_make-array tli.TliModuleRecord 1)]
    (set! (array-ref p2 0) (tli.TliParam "x" (tli.TliType.F64) false))
    (set! (array-ref p2 1) (tli.TliParam "y" (tli.TliType.F64) false))
    (set! (array-ref p2b 0) (tli.TliParam "x" (tli.TliType.F64) false))
    (set! (array-ref p2b 1) (tli.TliParam "y" (tli.TliType.F64) false))
    (set! (array-ref p2c 0) (tli.TliParam "x" (tli.TliType.F64) false))
    (set! (array-ref p2c 1) (tli.TliParam "y" (tli.TliType.F64) false))
    (set!
      (array-ref fns 0)
      (tli.TliFnDecl
        "both"
        "compact.mod"
        "_tl_both"
        0
        0
        ""
        false
        0
        (__tl_make-array tli.TliExternLinkInput 0)
        p2
        (tli.TliType.F64)
        (tli.TliFnSummary
          (+ 1 (+ tli.tli-fn-has-inline-ir tli.tli-fn-spmd-inlineable))
          0
          (__tl_make-array i64 0)
          -1
          -1
          -1
          -1
          -1
          -1
          (tli.tli-call-flow-opaque)
          0
          (cast 3 : u8)
          1
          0
          0
          (make-array u8 32))))
    (set!
      (array-ref fns 1)
      (tli.TliFnDecl
        "ir-only"
        "compact.mod"
        "_tl_ir_only"
        0
        0
        ""
        false
        0
        (__tl_make-array tli.TliExternLinkInput 0)
        p2b
        (tli.TliType.F64)
        (tli.TliFnSummary
          tli.tli-fn-has-inline-ir
          0
          (__tl_make-array i64 0)
          -1
          -1
          -1
          -1
          -1
          -1
          (tli.tli-call-flow-opaque)
          5
          (cast 0 : u8)
          0
          0
          0
          (make-array u8 32))))
    (set!
      (array-ref fns 2)
      (tli.TliFnDecl
        "spmd-only"
        "compact.mod"
        "_tl_spmd_only"
        0
        0
        ""
        false
        0
        (__tl_make-array tli.TliExternLinkInput 0)
        p2c
        (tli.TliType.F64)
        (tli.TliFnSummary
          (+ 1 tli.tli-fn-spmd-inlineable)
          0
          (__tl_make-array i64 0)
          -1
          -1
          -1
          -1
          -1
          -1
          (tli.tli-call-flow-opaque)
          -1
          (cast 0 : u8)
          0
          0
          0
          (make-array u8 32))))
    (set! mod.functions fns)
    (set!
      (array-ref globals 0)
      (tli.TliCompactGlobal
        "_tl_const_pi"
        (tli.TliType.F64)
        tli.tli-compact-global-never-written
        (Const (F64Bits 4614256656552045848))))
    (set!
      (array-ref bodies 0)
      (tli.TliCompactBodyEntry
        "compact.mod"
        "both"
        "_tl_both"
        (tli.TliCompactBody
          (+ tli.tli-compact-body-has-ir tli.tli-compact-body-has-spmd-expr)
          (tli-test-compact-ir-body)
          (tli-test-spmd-expr))))
    (set!
      (array-ref bodies 1)
      (tli.TliCompactBodyEntry
        "compact.mod"
        "ir-only"
        "_tl_ir_only"
        (tli.TliCompactBody
          tli.tli-compact-body-has-ir
          (tli-test-compact-ir-body)
          (tli.tli-spmd-expr-empty))))
    (set!
      (array-ref bodies 2)
      (tli.TliCompactBodyEntry
        "compact.mod"
        "spmd-only"
        "_tl_spmd_only"
        (tli.TliCompactBody
          tli.tli-compact-body-has-spmd-expr
          (tli.tli-compact-ir-body-empty)
          (tli-test-spmd-expr))))
    (set! (array-ref modules 0) mod)
    (tli.TliBundle
      tli.tli-has-compact-ir
      "test-build"
      "linux-x86_64"
      modules
      globals
      bodies)))

(test
  tli-compact-ir-round-trip-and-lazy-access
  (let
    [bundle : tli.TliBundle (tli-test-compact-bundle)]
    [bytes : (__tl_dyn-array u8) (codec.tli-encode-bundle (& bundle))]
    [decoded : tli.TliBundle (tli-test-round-trip (& bytes))]
    [mod (& (array-ref decoded.modules 0))]
    [fn0 (& (array-ref mod.functions 0))]
    [fn1 (& (array-ref mod.functions 1))]
    [fn2 (& (array-ref mod.functions 2))]
    (test.assert-i64-eq
      decoded.flags
      tli.tli-has-compact-ir
      "HAS_COMPACT_IR set")
    (test.assert-i64-eq
      (array-length decoded.compact-globals)
      1
      "1 compact global")
    (test.assert-i64-eq
      (array-length decoded.compact-bodies)
      3
      "3 compact bodies")
    (test.assert-i64-eq fn0.summary.call-memory 0 "fn0 call-memory")
    (test.assert-i64-eq (cast fn0.summary.call-clean : i64) 3 "fn0 call-clean")
    (test.assert-i64-eq fn0.summary.return-alias 1 "fn0 return-alias")
    (test.assert-i64-eq fn1.summary.call-memory 5 "fn1 call-memory")
    (test.assert-i64-eq fn2.summary.call-memory -1 "fn2 absent call-memory")
    (test.assert-true (> fn0.summary.inline-ir-len 0) "fn0 has inline_ir_len")
    (test.assert-true (> fn1.summary.inline-ir-len 0) "fn1 has inline_ir_len")
    (test.assert-true (> fn2.summary.inline-ir-len 0) "fn2 has inline_ir_len")
    (match (codec.tli-decode-directory-for
      (& bytes)
      "test-build"
      "linux-x86_64"
      codec.TliTrust.Lazy)
      [(codec.TliDirectoryResult.Err error)
        (test.assert-true false error.message)]
      [(codec.TliDirectoryResult.Ok directory)
        (match (codec.tli-decode-compact-globals (& directory))
          [(codec.TliCompactGlobalsResult.Err error)
            (test.assert-true false error.message)]
          [(codec.TliCompactGlobalsResult.Ok globals)
            (test.assert-i64-eq (array-length globals) 1 "lazy compact globals")
            (test.assert-string-eq
              (& (array-ref globals 0).symbol)
              "_tl_const_pi"
              "lazy global symbol")])
        (match (codec.tli-decode-compact-body-at
          (& directory)
          fn0.summary.inline-ir-offset
          fn0.summary.inline-ir-len
          (& fn0.summary.inline-ir-sha256))
          [(codec.TliCompactBodyResult.Err error)
            (test.assert-true false error.message)]
          [(codec.TliCompactBodyResult.Ok body)
            (test.assert-i64-eq body.kind 3 "lazy decode kind=3")
            (test.assert-i64-eq
              (array-length body.ir-body.blocks)
              1
              "lazy decode 1 block")
            (test.assert-i64-eq
              (array-length body.ir-body.extern-refs)
              1
              "lazy decode 1 extern-ref")
            (test.assert-true
              (array-ref body.ir-body.extern-refs 0).cold?
              "lazy decode preserves the compact extern marker")])])))

(test
  tli-compact-ir-fail-closed
  (let
    [bundle : tli.TliBundle (tli-test-compact-bundle)]
    [bytes : (__tl_dyn-array u8) (codec.tli-encode-bundle (& bundle))]
    [ir-offset : i64 (le.read-u64 (& bytes) 56)]
    (match (codec.tli-decode-directory-for
      (& bytes)
      "test-build"
      "linux-x86_64"
      codec.TliTrust.Lazy)
      [(codec.TliDirectoryResult.Err error)
        (test.assert-true false error.message)]
      [(codec.TliDirectoryResult.Ok directory)
        (match (codec.tli-decode-module-at (& directory) 0)
          [(codec.TliModuleResult.Err error)
            (test.assert-true false error.message)]
          [(codec.TliModuleResult.Ok mod)
            (let
              [fn0 (& (array-ref mod.functions 0))]
              [bad-digest : (Array u8 32) (tli-test-hash 99)]
              (match (codec.tli-decode-compact-body-at
                (& directory)
                fn0.summary.inline-ir-offset
                fn0.summary.inline-ir-len
                (& bad-digest))
                [(codec.TliCompactBodyResult.Err error)
                  (tli-test-error!
                    (& error)
                    (tli.TliDecodeError.DigestMismatch))]
                [_ (test.assert-true false "accepted bad inline_ir_sha256")])
              (match (codec.tli-decode-compact-body-at
                (& directory)
                (+ directory.compact-ir-len 8)
                fn0.summary.inline-ir-len
                (& fn0.summary.inline-ir-sha256))
                [(codec.TliCompactBodyResult.Err error)
                  (tli-test-error!
                    (& error)
                    (tli.TliDecodeError.OffsetOutOfRange))]
                [_
                  (test.assert-true
                    false
                    "accepted out-of-range inline_ir_offset")])
              ;; Corrupt body kind byte to 4 (invalid bitmask) and recompute content digest.
              (let
                [kind-pos : i64 (+ ir-offset fn0.summary.inline-ir-offset)]
                [saved : u8 (array-ref bytes kind-pos)]
                (set! (array-ref bytes kind-pos) (cast 4 : u8))
                (tli-test-refresh-content! (&mut bytes))
                (tli-test-invalid-bundle!
                  (& bytes)
                  (tli.TliDecodeError.DigestMismatch))
                (set! (array-ref bytes kind-pos) saved)
                (tli-test-refresh-content! (&mut bytes))))])])
    ;; SPMD expr depth boundary (64 accepted, 65 rejected).
    (let
      [deep-ok : tli.TliBundle (tli-test-compact-bundle)]
      [deep-bad : tli.TliBundle (tli-test-compact-bundle)]
      (set!
        (array-ref deep-ok.compact-bodies 2).body.spmd-expr
        (tli-test-deep-spmd-expr 64))
      (set!
        (array-ref deep-bad.compact-bodies 2).body.spmd-expr
        (tli-test-deep-spmd-expr 65))
      (let
        [ok-bytes : (__tl_dyn-array u8) (codec.tli-encode-bundle (& deep-ok))]
        [bad-bytes : (__tl_dyn-array u8) (codec.tli-encode-bundle (& deep-bad))]
        [_decoded : tli.TliBundle (tli-test-round-trip (& ok-bytes))]
        (tli-test-invalid-bundle! (& bad-bytes) (tli.TliDecodeError.Limit))))))

(test
  tli-compact-ir-rotr-round-trip
  (let
    [bundle : tli.TliBundle (tli-test-compact-bundle)]
    (set!
      (array-ref
        (array-ref (array-ref bundle.compact-bodies 0).body.ir-body.blocks 0).instrs
        0)
      (tli.TliCompactInstr.BinOp
        2
        (tli.TliCompactBinOp.Rotr)
        (tli.TliCompactValue.Var 0)
        (tli.TliCompactValue.I64 7)
        (tli.TliType.U32)))
    (let
      [bytes : (__tl_dyn-array u8) (codec.tli-encode-bundle (& bundle))]
      [decoded : tli.TliBundle (tli-test-round-trip (& bytes))]
      (match (&
        (array-ref
          (array-ref (array-ref decoded.compact-bodies 0).body.ir-body.blocks 0).instrs
          0))
        [(tli.TliCompactInstr.BinOp _ op _ _ _)
          (match op
            [(tli.TliCompactBinOp.Rotr) unit]
            [_ (test.assert-true false "expected Rotr binop after round trip")])]
        [_
          (test.assert-true false "expected BinOp instruction after round trip")]))))

;; A bundle whose first instruction is `%2 = OP %0, 7`.
(define (tli-test-binop-bundle-bytes [op : tli.TliCompactBinOp]) : (__tl_dyn-array
    u8)
  (let
    [bundle : tli.TliBundle (tli-test-compact-bundle)]
    (set!
      (array-ref
        (array-ref (array-ref bundle.compact-bodies 0).body.ir-body.blocks 0).instrs
        0)
      (tli.TliCompactInstr.BinOp
        2
        op
        (tli.TliCompactValue.Var 0)
        (tli.TliCompactValue.I64 7)
        (tli.TliType.U32)))
    (codec.tli-encode-bundle (& bundle))))

;; The last byte at which two encodings of one length differ: the tag that is all
;; the difference between the bundles.
(define (tli-test-tag-at
  [bytes : (& bytes (__tl_dyn-array u8))]
  [other : (& other (__tl_dyn-array u8))]) : i64
  (let
    [at (- (array-length bytes) 1)]
    (test.assert-i64-eq (array-length bytes) (array-length other) "one length")
    (while (= (array-ref bytes at) (array-ref other at))
      (-= at 1))
    at))

;; The first body of the bundle has a tag no reader knows. With the digest of the
;; changed bytes, only the tag is wrong.
(define (tli-test-body-tag-refused!
  [bytes : (& bytes (__tl_dyn-array u8))]
  [start : i64]
  [length : i64]) : unit
  (match (codec.tli-decode-directory-for
    bytes
    "test-build"
    "linux-x86_64"
    codec.TliTrust.Lazy)
    [(codec.TliDirectoryResult.Err error)
      (test.assert-true false error.message)]
    [(codec.TliDirectoryResult.Ok directory)
      (match (codec.tli-decode-compact-body-at
        (& directory)
        start
        length
        (&
          (codec.tli-module-digest
            bytes
            (+ (le.read-u64 bytes 56) start)
            length)))
        [(codec.TliCompactBodyResult.Err error)
          (tli-test-error! (& error) (tli.TliDecodeError.UnknownTag))]
        [(codec.TliCompactBodyResult.Ok _)
          (test.assert-true false "a tag past the last is read")])]))

;; Rotr has the last operator tag, and one past it is refused. A gap in the tags
;; would read as Add.
(test
  tli-compact-ir-binop-tag-past-the-last
  (let
    [add (tli-test-binop-bundle-bytes (tli.TliCompactBinOp.Add))]
    [bytes (tli-test-binop-bundle-bytes (tli.TliCompactBinOp.Rotr))]
    [at (tli-test-tag-at (& bytes) (& add))]
    [decoded : tli.TliBundle (tli-test-round-trip (& bytes))]
    [summary (& (array-ref (array-ref decoded.modules 0).functions 0).summary)]
    (test.assert-i64-eq (cast (array-ref bytes at) : i64) 20 "the last tag")
    (set! (array-ref bytes at) (cast 21 : u8))
    (tli-test-body-tag-refused!
      (& bytes)
      summary.inline-ir-offset
      summary.inline-ir-len)))

;; A bundle whose first instruction is INSTR.
(define (tli-test-instr-bundle-bytes [instr : tli.TliCompactInstr]) : (__tl_dyn-array
    u8)
  (let
    [bundle : tli.TliBundle (tli-test-compact-bundle)]
    (set!
      (array-ref
        (array-ref (array-ref bundle.compact-bodies 0).body.ir-body.blocks 0).instrs
        0)
      instr)
    (codec.tli-encode-bundle (& bundle))))

;; Lend has the last instruction tag, and one past it is refused. Hydration drops a
;; body that does not decode, so a last tag the reader refuses costs every inline of
;; such a body and nothing else shows it.
(test
  tli-compact-ir-instr-tag-past-the-last
  (let
    [mov (tli-test-instr-bundle-bytes (Mov 2 (Var 0) (String)))]
    [bytes (tli-test-instr-bundle-bytes (Lend 2 (Var 0) (String)))]
    [at (tli-test-tag-at (& bytes) (& mov))]
    [decoded : tli.TliBundle (tli-test-round-trip (& bytes))]
    [summary (& (array-ref (array-ref decoded.modules 0).functions 0).summary)]
    (test.assert-i64-eq (cast (array-ref bytes at) : i64) 26 "the last tag")
    (test.assert-true
      (match (&
        (array-ref
          (array-ref (array-ref decoded.compact-bodies 0).body.ir-body.blocks 0).instrs
          0))
        [(tli.TliCompactInstr.Lend 2 (Var 0) (String)) true]
        [_ false])
      "a lend of a string reads back")
    (set! (array-ref bytes at) (cast 27 : u8))
    (tli-test-body-tag-refused!
      (& bytes)
      summary.inline-ir-offset
      summary.inline-ir-len)))

;; A bundle whose first instruction is `%2 = mov VALUE`.
(define (tli-test-mov-bundle-bytes [value : tli.TliCompactValue]) : (__tl_dyn-array
    u8)
  (let
    [bundle : tli.TliBundle (tli-test-compact-bundle)]
    (set!
      (array-ref
        (array-ref (array-ref bundle.compact-bodies 0).body.ir-body.blocks 0).instrs
        0)
      (tli.TliCompactInstr.Mov 2 value (tli.TliType.U64)))
    (codec.tli-encode-bundle (& bundle))))

;; ElemPtr has the last type tag, and one past it is refused. Hydration drops a body
;; that does not decode, so a last tag the reader refuses costs every inline of a
;; body that reads a safe array, and nothing else shows it.
(test
  tli-compact-ir-type-tag-past-the-last
  (let
    [other (tli-test-instr-bundle-bytes (Load 2 (Var 0) (ElemPtr 8)))]
    [bytes (tli-test-instr-bundle-bytes (Load 2 (Var 0) (ElemPtr 24)))]
    ;; The size's low byte follows the tag.
    [at (- (tli-test-tag-at (& bytes) (& other)) 1)]
    [decoded : tli.TliBundle (tli-test-round-trip (& bytes))]
    [summary (& (array-ref (array-ref decoded.modules 0).functions 0).summary)]
    (test.assert-i64-eq (cast (array-ref bytes at) : i64) 38 "the last tag")
    (test.assert-true
      (match (&
        (array-ref
          (array-ref (array-ref decoded.compact-bodies 0).body.ir-body.blocks 0).instrs
          0))
        [(tli.TliCompactInstr.Load 2 (Var 0) (ElemPtr 24)) true]
        [_ false])
      "a load of an array's data pointer reads back")
    (set! (array-ref bytes at) (cast 39 : u8))
    (tli-test-body-tag-refused!
      (& bytes)
      summary.inline-ir-offset
      summary.inline-ir-len)))

;; 10 is the last operand tag. 11 is a global's static data, which no instruction
;; names.
(test
  tli-compact-ir-operand-tag-past-the-last
  (let
    [other (tli-test-mov-bundle-bytes (Function "_tl_const_pi"))]
    [bytes (tli-test-mov-bundle-bytes (GlobalAddr "_tl_const_pi"))]
    [at (tli-test-tag-at (& bytes) (& other))]
    [decoded : tli.TliBundle (tli-test-round-trip (& bytes))]
    [summary (& (array-ref (array-ref decoded.modules 0).functions 0).summary)]
    (test.assert-i64-eq
      (cast (array-ref bytes at) : i64)
      1
      "a global's address")
    (test.assert-i64-eq (cast (array-ref other at) : i64) 2 "a function")
    (for [tag : i64 (array (ann 11 : i64) 12 255)]
      (set! (array-ref bytes at) (cast tag : u8))
      (tli-test-body-tag-refused!
        (& bytes)
        summary.inline-ir-offset
        summary.inline-ir-len))))

(define (tli-test-init-bundle-bytes [init : tli.TliCompactGlobalInit]) : (__tl_dyn-array
    u8)
  (let
    [bundle : tli.TliBundle (tli-test-compact-bundle)]
    (set! (array-ref bundle.compact-globals 0).init init)
    (codec.tli-encode-bundle (& bundle))))

;; 11 is the last initializer tag.
(test
  tli-compact-global-init-tag-past-the-last
  (let
    [other (tli-test-init-bundle-bytes (Const (I64 0)))]
    [bytes (tli-test-init-bundle-bytes (Const (F64Bits 0)))]
    [at (tli-test-tag-at (& bytes) (& other))]
    [decoded : tli.TliBundle
      (tli-test-round-trip
        (&
          (tli-test-init-bundle-bytes
            (StaticArray (__tl_make-array (cast 7 : u8) (cast 9 : u8))))))]
    (match (& (array-ref decoded.compact-globals 0).init)
      [(StaticArray raw)
        (test.assert-i64-eq (array-length raw) 2 "the static data's length")
        (test.assert-i64-eq (cast (array-ref raw 1) : i64) 9 "the static data")]
      [_ (test.assert-true false "static data is read as a constant")])
    (test.assert-i64-eq (cast (array-ref bytes at) : i64) 4 "a float's bits")
    (for [tag : i64 (array (ann 12 : i64) 255)]
      (set! (array-ref bytes at) (cast tag : u8))
      (tli-test-refresh-content! (&mut bytes))
      (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.UnknownTag)))))

(define (tli-test-operand [kind : i64]) : tli.TliCompactValue
  (match kind
    [0 (Var 1)]
    [1 (GlobalAddr "_tl_const_pi")]
    [2 (Function "_tl_ext_pow")]
    [3 (I64 -7)]
    [4 (F64Bits 4614256656552045848)]
    [5 (Bool true)]
    [6 (Char 955)]
    [7 (String "owned")]
    [8 (StrDesc "borrowed")]
    [9 (Bytes (__tl_make-array (cast 1 : u8) (cast 254 : u8)))]
    [_ (Unit)]))

(define (tli-test-operand-is? [value : (& tli.TliCompactValue)] [kind : i64]) : bool
  (match value
    [(Var id) (and (= kind 0) (= id 1))]
    [(GlobalAddr name) (and (= kind 1) (string.eq name "_tl_const_pi"))]
    [(Function name) (and (= kind 2) (string.eq name "_tl_ext_pow"))]
    [(I64 n) (and (= kind 3) (= n -7))]
    [(F64Bits bits) (and (= kind 4) (= bits 4614256656552045848))]
    [(Bool flag) (and (= kind 5) flag)]
    [(Char code) (and (= kind 6) (= code 955))]
    [(String text) (and (= kind 7) (string.eq text "owned"))]
    [(StrDesc text) (and (= kind 8) (string.eq text "borrowed"))]
    [(Bytes raw) (and (= kind 9) (= (array-length raw) 2))]
    [(Unit) (= kind 10)]))

;; Every value an instruction can name survives the trip. A borrowed string's tag
;; was past the reader's limit, so no package could be read that had one.
(test
  tli-compact-ir-operand-round-trip
  (for [kind (iterator.range 0 11)]
    (let
      [bytes : (__tl_dyn-array u8)
        (tli-test-mov-bundle-bytes (tli-test-operand kind))]
      [decoded : tli.TliBundle (tli-test-round-trip (& bytes))]
      (test.assert-true
        (match (&
          (array-ref
            (array-ref
              (array-ref decoded.compact-bodies 0).body.ir-body.blocks
              0).instrs
            0))
          [(Mov _ value _) (tli-test-operand-is? value kind)]
          [_ false])
        (str_cat.str-cat "operand kind " (string.int->string kind))))))

;; The compact IR section is decoded fail-closed: a body slice may not reach back
;; into the globals and body count, the body count and the body slices must
;; tile the section exactly, an extern-ref ABI stops at 2 and a `Char` is a
;; Unicode scalar value.
(test
  tli-compact-ir-section-bounds-fail-closed
  (let
    [bundle : tli.TliBundle (tli-test-compact-bundle)]
    [bytes : (__tl_dyn-array u8) (codec.tli-encode-bundle (& bundle))]
    [ir-offset : i64 (le.read-u64 (& bytes) 56)]
    [bodies-start : i64 0]
    (match (codec.tli-decode-directory-for
      (& bytes)
      "test-build"
      "linux-x86_64"
      codec.TliTrust.Lazy)
      [(codec.TliDirectoryResult.Err error)
        (test.assert-true false error.message)]
      [(codec.TliDirectoryResult.Ok directory)
        (match (codec.tli-compact-prefix (& directory))
          [(codec.TliCompactPrefixResult.Err error)
            (test.assert-true false error.message)]
          [(codec.TliCompactPrefixResult.Ok prefix)
            (set! bodies-start prefix.bodies-start)
            (test.assert-i64-eq prefix.body-count 3 "three compact bodies")])
        (match (codec.tli-decode-module-at (& directory) 0)
          [(codec.TliModuleResult.Err error)
            (test.assert-true false error.message)]
          [(codec.TliModuleResult.Ok mod)
            (let
              [fn0 (& (array-ref mod.functions 0))]
              (match (codec.tli-decode-compact-body-at
                (& directory)
                (- bodies-start 4)
                fn0.summary.inline-ir-len
                (& fn0.summary.inline-ir-sha256))
                [(codec.TliCompactBodyResult.Err error)
                  (tli-test-error!
                    (& error)
                    (tli.TliDecodeError.OffsetOutOfRange))]
                [_
                  (test.assert-true
                    false
                    "accepted a body slice over the compact body count")]))])])
    ;; One more body than the summaries name, then none at all.
    (let
      [count-pos : i64 (- (+ ir-offset bodies-start) 4)]
      (le.set-u32! (&mut bytes) count-pos 4)
      (tli-test-refresh-content! (&mut bytes))
      (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.OffsetOutOfRange))
      (le.set-u32! (&mut bytes) count-pos 0)
      (tli-test-refresh-content! (&mut bytes))
      (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.OffsetOutOfRange))
      (le.set-u32! (&mut bytes) count-pos 3)
      (tli-test-refresh-content! (&mut bytes))
      (let
        [_decoded : tli.TliBundle (tli-test-round-trip (& bytes))]
        unit)))
  (let
    [bad-abi : tli.TliBundle (tli-test-compact-bundle)]
    (set!
      (array-ref
        (array-ref bad-abi.compact-bodies 0).body.ir-body.extern-refs
        0).abi
      3)
    (tli-test-invalid-bundle!
      (& (codec.tli-encode-bundle (& bad-abi)))
      (tli.TliDecodeError.UnknownTag)))
  (let
    [surrogate : tli.TliBundle (tli-test-compact-bundle)]
    [too-big : tli.TliBundle (tli-test-compact-bundle)]
    (set! (array-ref surrogate.compact-globals 0).init (Const (Char 55296)))
    (set!
      (array-ref too-big.compact-bodies 2).body.spmd-expr
      (tli.TliSpmdExpr.Literal (tli.TliSpmdLiteral.Char 1114112)))
    (let
      [bytes : (__tl_dyn-array u8) (codec.tli-encode-bundle (& surrogate))]
      (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.UnknownTag))
      ;; A lazy open defers the compact globals to their first use, which
      ;; rejects them, as does every compact body read bounded by them.
      (match (codec.tli-decode-directory-for
        (& bytes)
        "test-build"
        "linux-x86_64"
        codec.TliTrust.Lazy)
        [(codec.TliDirectoryResult.Err error)
          (test.assert-true false error.message)]
        [(codec.TliDirectoryResult.Ok directory)
          (match (codec.tli-decode-compact-globals (& directory))
            [(codec.TliCompactGlobalsResult.Err error)
              (tli-test-error! (& error) (tli.TliDecodeError.UnknownTag))]
            [_ (test.assert-true false "accepted a surrogate compact global")])
          (match (codec.tli-compact-prefix (& directory))
            [(codec.TliCompactPrefixResult.Err error)
              (tli-test-error! (& error) (tli.TliDecodeError.UnknownTag))]
            [_ (test.assert-true false "accepted a surrogate compact prefix")])]))
    (tli-test-invalid-bundle!
      (& (codec.tli-encode-bundle (& too-big)))
      (tli.TliDecodeError.UnknownTag))))

(test
  tli-rejects-invalid-ordinary-spmd-call-evidence
  (let
    [unsafe-fn : tli.TliBundle (tli-test-compact-bundle)]
    [reference-param : tli.TliBundle (tli-test-compact-bundle)]
    [unsafe-row (&mut (array-ref (array-ref unsafe-fn.modules 0).functions 0))]
    [reference-row
      (&mut (array-ref (array-ref reference-param.modules 0).functions 0))]
    (set!
      unsafe-row.summary.effect-flags
      (bit-or unsafe-row.summary.effect-flags tli.tli-fn-spmd-lane-safe))
    (set!
      reference-row.summary.effect-flags
      (bit-or
        (bit-and reference-row.summary.effect-flags (bit-not 1))
        tli.tli-fn-spmd-lane-safe))
    (set!
      (array-ref reference-row.params 0).ty
      (tli.TliType.Ref "r" (box (tli.TliType.F64))))
    (tli-test-invalid-bundle!
      (& (codec.tli-encode-bundle (& unsafe-fn)))
      (tli.TliDecodeError.Flags))
    (tli-test-invalid-bundle!
      (& (codec.tli-encode-bundle (& reference-param)))
      (tli.TliDecodeError.Flags))))

(test
  tli-rejects-contradictory-spmd-proof
  (let
    [bundle : tli.TliBundle (tli-test-compact-bundle)]
    (let
      [row (&mut (array-ref (array-ref bundle.modules 0).functions 1))]
      (set!
        row.summary.effect-flags
        (bit-or row.summary.effect-flags tli.tli-fn-spmd-scalar)))
    (tli-test-invalid-bundle!
      (& (codec.tli-encode-bundle (& bundle)))
      (tli.TliDecodeError.Flags))
    (let
      [row (&mut (array-ref (array-ref bundle.modules 0).functions 1))]
      (set!
        row.summary.effect-flags
        (bit-or row.summary.effect-flags tli.tli-fn-spmd-lane-safe)))
    (let
      [_valid : tli.TliBundle
        (tli-test-round-trip (& (codec.tli-encode-bundle (& bundle))))]
      unit)
    (let
      [row (&mut (array-ref (array-ref bundle.modules 0).functions 1))]
      (set! row.summary.global-write-set 0))
    (set!
      (array-ref bundle.modules 0).global-write-sets
      (__tl_make-array
        (__tl_make-array (tli.TliGlobalWrite "sink" (cast 1 : u8)))))
    (tli-test-invalid-bundle!
      (& (codec.tli-encode-bundle (& bundle)))
      (tli.TliDecodeError.Flags))))

;; A lane-safe row whose globals have flag `flag`, decoded with its record and
;; on demand from a skimmed one.
(define (tli-test-lane-safe-globals! [flag : i64] [valid? : bool]) : unit
  (let
    [bundle : tli.TliBundle (tli-test-compact-bundle)]
    (let
      [module (&mut (array-ref bundle.modules 0))]
      [row (&mut (array-ref module.functions 1))]
      (set!
        row.summary.effect-flags
        (bit-or row.summary.effect-flags tli.tli-fn-spmd-lane-safe))
      (set! row.summary.global-write-set 0))
    (set!
      (array-ref bundle.modules 0).global-write-sets
      (__tl_make-array
        (__tl_make-array (tli.TliGlobalWrite "sink" (cast flag : u8)))))
    (let
      [bytes (codec.tli-encode-bundle (& bundle))]
      [directory (tli-test-owned-directory (& bytes))]
      (if valid?
        (let
          [_ (tli-test-round-trip (& bytes))]
          unit)
        (tli-test-invalid-bundle! (& bytes) (tli.TliDecodeError.Flags)))
      (match (tli-test-skim (& directory))
        [(codec.TliBudgetedModuleResult.Err error) (io.panic (& error.message))]
        [(codec.TliBudgetedModuleResult.Ok record _)
          (match (codec.tli-record-fn-row (& directory) (& record) 0 1)
            [(codec.TliFnRowResult.Ok _)
              (test.assert-true valid? "demand accepted a lane-safe writer")]
            [(codec.TliFnRowResult.Err error)
              (test.assert-false valid? "demand rejected a lane-safe reader")
              (tli-test-error! (& error) (tli.TliDecodeError.Flags))])]))))

(test
  tli-lane-safe-rows-may-read-but-not-write-globals
  (tli-test-lane-safe-globals! tli.tli-global-read-only true)
  (tli-test-lane-safe-globals! 1 false)
  (tli-test-lane-safe-globals! 2 false))

(define (tli-test-owned-directory [bytes : (& (__tl_dyn-array u8))]) : codec.TliDirectory
  (match (codec.tli-decode-directory-copy bytes codec.TliTrust.Owned)
    [(codec.TliDirectoryResult.Err error) (io.panic (& error.message))]
    [(codec.TliDirectoryResult.Ok directory) directory]))

;; The skimmed first record of `directory`.
(define (tli-test-skim [directory : (& codec.TliDirectory)]) : codec.TliBudgetedModuleResult
  (codec.tli-decode-record-at directory 0 directory.owned-bytes true))

;; Skimming a record whose byte at `at` became `value` fails with `expected`.
(define (tli-test-skim-rejects!
  [bytes : (& (__tl_dyn-array u8))]
  [at : i64]
  [value : i64]
  [expected : tli.TliDecodeError]) : unit
  (let
    [directory : codec.TliDirectory
      (tli-test-owned-directory (& (tli-test-byte-set bytes at value)))]
    (match (tli-test-skim (& directory))
      [(codec.TliBudgetedModuleResult.Err error)
        (tli-test-error! (& error) expected)]
      [_ (test.assert-true false "skim accepted a damaged row")])))

(define (tli-test-byte-set
  [bytes : (& (__tl_dyn-array u8))]
  [at : i64]
  [value : i64]) : (__tl_dyn-array u8)
  (let
    [out : (__tl_dyn-array u8) (binary.compiler-incremental-binary-copy bytes)]
    (set! (array-ref out at) (cast value : u8))
    out))

(define (tli-test-directory-text
  [directory : (& codec.TliDirectory)]
  [id : i64]) : String
  (match (codec.tli-directory-text directory id)
    [(codec.TliTextResult.Ok text) text]
    [(codec.TliTextResult.Err error) (io.panic (& error.message))]))

(define (tli-test-row-reader
  [directory : (& codec.TliDirectory)]
  [wire : (& (__tl_dyn-array u8))]
  [length : i64]
  [work : i64]
  [owned : i64]) : binary.CompilerIncrementalBinaryReader
  (let
    [rd : binary.CompilerIncrementalBinaryReader
      (codec.tli-section-reader directory 1 length 17)]
    (set! rd.cursor.bytes (binary.compiler-incremental-binary-copy wire))
    (set! rd.cursor.work 11)
    (set! rd.cursor.max-work (+ 11 work))
    (set! rd.max-owned-bytes (+ 17 owned))
    (when
      (< work 0)
      (binary.compiler-incremental-binary-fail! (&mut rd) 77 0 "earlier"))
    rd))

(define (tli-test-compare-row
  [directory : (& codec.TliDirectory)]
  [wire : (& (__tl_dyn-array u8))]
  [length : i64]
  [work : i64]
  [owned : i64]) : bool
  (let
    [a (tli-test-row-reader directory wire length work owned)]
    [b (tli-test-row-reader directory wire length work owned)]
    [left : tli.TliFnRows
      (tli.TliFnRows (__tl_make-array tli.TliFnRowRef 0) 4 6)]
    [right : tli.TliFnRows
      (tli.TliFnRows (__tl_make-array tli.TliFnRowRef 0) 4 6)]
    [x (codec.tli-skim-fn-row! (&mut a) (& directory.pool) (&mut left))]
    [y
      (codec.tli-skim-general-fn-row! (&mut b) (& directory.pool) (&mut right))]
    (test.assert-true
      (and
        (= x.at y.at)
        (= x.name-id y.name-id)
        (= x.link-id y.link-id)
        (= x.effect-flags y.effect-flags)
        (= x.plain? y.plain?))
      "matching skimmed row")
    (test.assert-i64-eq left.call-sets right.call-sets "call set bound")
    (test.assert-i64-eq left.write-sets right.write-sets "write set bound")
    (test.assert-i64-eq a.owned-bytes b.owned-bytes "owned charge")
    (test.assert-i64-eq a.cursor.work b.cursor.work "work charge")
    (test.assert-i64-eq a.cursor.offset b.cursor.offset "row end")
    (test.assert-true (= a.cursor.ok? b.cursor.ok?) "row acceptance")
    (test.assert-i64-eq a.cursor.error-code b.cursor.error-code "first failure")
    (test.assert-i64-eq
      a.cursor.error-offset
      b.cursor.error-offset
      "failure offset")
    (test.assert-string-eq
      (& a.cursor.error-message)
      (& b.cursor.error-message)
      "failure diagnostic")
    a.cursor.ok?))

(define (tli-test-compare-row!
  [directory : (& codec.TliDirectory)]
  [wire : (& (__tl_dyn-array u8))]
  [length : i64]
  [work : i64]
  [owned : i64]) : unit
  (let
    [_ok? (tli-test-compare-row directory wire length work owned)]
    unit))

(test
  tli-skim-common-row-matches-general-reader
  (let
    [directory
      (tli-test-owned-directory
        (& (codec.tli-encode-bundle (& (tli-test-bundle false)))))]
    [wire : (__tl_dyn-array u8) (__tl_make-array u8 194)]
    (le.set-u32! (&mut wire) 1 1)
    (le.set-u32! (&mut wire) 5 2)
    (le.set-u32! (&mut wire) 9 3)
    (le.set-u32! (&mut wire) 15 4)
    (le.set-u32! (&mut wire) 32 1)
    (le.set-u32! (&mut wire) 36 5)
    (set! (array-ref wire 40) (cast 25 : u8))
    (le.set-u32! (&mut wire) 41 6)
    (set! (array-ref wire 45) (cast 29 : u8))
    (le.set-u32! (&mut wire) 46 7)
    (set! (array-ref wire 50) (cast 1 : u8))
    (set! (array-ref wire 51) (cast 33 : u8))
    (le.set-u32! (&mut wire) 69 11)
    (le.set-u32! (&mut wire) 73 12)
    (le.set-u32! (&mut wire) 77 15)
    (le.set-u32! (&mut wire) 81 13)
    (le.set-u32! (&mut wire) 85 10)
    (le.set-u32! (&mut wire) 89 19)
    (tli-test-compare-row! (& directory) (& wire) 181 181 48)
    (le.set-u32! (&mut wire) 53 tli.tli-fn-has-indirect-effects)
    (for [limit (iterator.range 0 186)]
      (tli-test-compare-row! (& directory) (& wire) limit 185 48)
      (tli-test-compare-row! (& directory) (& wire) 185 limit 48))
    (for [owned (iterator.range 0 49)]
      (tli-test-compare-row! (& directory) (& wire) 185 185 owned))
    (tli-test-compare-row! (& directory) (& wire) 185 -1 48)
    (for [pos (iterator.range 1 93)]
      (tli-test-compare-row!
        (& directory)
        (& (tli-test-byte-set (& wire) pos 255))
        185
        185
        48))
    (le.set-u32!
      (&mut wire)
      53
      (bit-or tli.tli-fn-sync-return-static tli.tli-fn-sync-return-fresh))
    (tli-test-compare-row! (& directory) (& wire) 185 185 48)
    (le.set-u32! (&mut wire) 53 tli.tli-fn-sync-return-static)
    (set! (array-ref wire 19) (cast 1 : u8))
    (tli-test-compare-row! (& directory) (& wire) 185 185 48)
    ;; The optional fact follows the four of the call flow. It is not 0.
    (set! (array-ref wire 19) (cast 0 : u8))
    (for [indirect (iterator.range 0 2)]
      (let
        [size : i64 (+ 189 (* indirect 4))]
        [fact : i64 (- size 68)]
        (le.set-u32!
          (&mut wire)
          53
          (+
            tli.tli-fn-has-foreign-flow
            (* indirect tli.tli-fn-has-indirect-effects)))
        (test.assert-false
          (tli-test-compare-row (& directory) (& wire) size size 48)
          "a fact of 0")
        (for [bits (array tli.tli-call-flow-own (+ tli.tli-call-flow-mask 1))]
          (le.set-u64! (&mut wire) fact bits)
          (for [limit (iterator.range 0 (+ size 1))]
            (let
              [whole? : bool
                (and (= limit size) (= bits tli.tli-call-flow-own))]
              (test.assert-true
                (=
                  (tli-test-compare-row (& directory) (& wire) limit size 48)
                  whole?)
                "a cut row")
              (test.assert-true
                (=
                  (tli-test-compare-row (& directory) (& wire) size limit 48)
                  whole?)
                "a row past the work limit"))))
        (le.set-u64! (&mut wire) fact 0)))))

(test
  tli-skimmed-fn-rows-match-their-decode
  (let
    [bytes : (__tl_dyn-array u8)
      (codec.tli-encode-bundle (& (tli-test-bundle false)))]
    [directory : codec.TliDirectory (tli-test-owned-directory (& bytes))]
    [bundle : tli.TliBundle (tli-test-round-trip (& bytes))]
    [module (& (array-ref bundle.modules 0))]
    (match (tli-test-skim (& directory))
      [(codec.TliBudgetedModuleResult.Err error) (io.panic (& error.message))]
      [(codec.TliBudgetedModuleResult.Ok record _)
        (test.assert-i64-eq
          (array-length record.functions)
          0
          "a skim decodes no row")
        (test.assert-i64-eq
          (tli.tli-record-fn-count (& record))
          (array-length module.functions)
          "every row is skimmed")
        (test.assert-i64-eq
          (array-length record.values)
          (array-length module.values)
          "the tables after the rows decode")
        (for [i (iterator.range 0 (array-length module.functions))]
          (let
            [row (& (array-ref record.skimmed-fns.rows i))]
            [full (& (array-ref module.functions i))]
            (test.assert-string-eq
              (& (tli-test-directory-text (& directory) row.name-id))
              (& full.name)
              "skimmed name")
            (test.assert-string-eq
              (& (tli-test-directory-text (& directory) row.link-id))
              (& full.link-symbol)
              "skimmed link symbol")
            (test.assert-i64-eq
              row.effect-flags
              full.summary.effect-flags
              "skimmed effect flags")
            (test.assert-false row.plain? "an extern row is not plain")
            (match (codec.tli-record-fn-row (& directory) (& record) 0 i)
              [(codec.TliFnRowResult.Err error) (io.panic (& error.message))]
              [(codec.TliFnRowResult.Ok one)
                (test.assert-string-eq
                  (& one.link-symbol)
                  (& full.link-symbol)
                  "row decoded on demand")
                (test.assert-i64-eq
                  (array-length one.params)
                  (array-length full.params)
                  "parameters decoded on demand")
                (test.assert-i64-eq
                  one.summary.arena-arg-store-mask
                  full.summary.arena-arg-store-mask
                  "summary decoded on demand")])))])))

(test
  tli-skimmed-fn-rows-fail-closed
  (let
    [bytes : (__tl_dyn-array u8)
      (codec.tli-encode-bundle (& (tli-test-bundle false)))]
    [directory : codec.TliDirectory (tli-test-owned-directory (& bytes))]
    [at : i64
      (match (tli-test-skim (& directory))
        [(codec.TliBudgetedModuleResult.Err error) (io.panic (& error.message))]
        [(codec.TliBudgetedModuleResult.Ok record _)
          (array-ref record.skimmed-fns.rows 3).at])]
    ;; Row head, three link inputs, then 66 `i64` parameters.
    [params : i64 (+ at 27 4 15)]
    [tail : i64 (+ params 4 (* 66 6) 1 4 8 12)]
    (tli-test-skim-rejects!
      (& bytes)
      (+ at 3)
      255
      (tli.TliDecodeError.StringIdOutOfRange))
    (tli-test-skim-rejects!
      (& bytes)
      (+ at 12)
      4
      (tli.TliDecodeError.UnknownTag))
    (tli-test-skim-rejects!
      (& bytes)
      (+ at 31)
      3
      (tli.TliDecodeError.UnknownTag))
    (tli-test-skim-rejects!
      (& bytes)
      (+ params 4 4)
      39
      (tli.TliDecodeError.UnknownTag))
    (tli-test-skim-rejects!
      (& bytes)
      (+ params 3)
      255
      (tli.TliDecodeError.Limit))
    (tli-test-skim-rejects!
      (& bytes)
      (+ params 4 (* 66 6) 1 3)
      128
      (tli.TliDecodeError.Flags))
    ;; A set index past the record's tables.
    (tli-test-skim-rejects!
      (& bytes)
      (+ tail 3)
      1
      (tli.TliDecodeError.OffsetOutOfRange))
    ;; The optional fact of the call flow: its high byte alone is not 0.
    (for [value : i64 (array (cast 0 : i64) 255)]
      (tli-test-skim-rejects!
        (& bytes)
        (+ tail 24 32 7)
        value
        (tli.TliDecodeError.Flags))
      (let
        [bad (tli-test-byte-set (& bytes) (+ tail 24 32 7) value)]
        (tli-test-refresh-module! (&mut bad) 0)
        (tli-test-invalid-bundle! (& bad) (tli.TliDecodeError.Flags))))
    ;; The rows' canonical order.
    (tli-test-skim-rejects!
      (& bytes)
      (+ at 8)
      0
      (tli.TliDecodeError.UnknownTag))
    ;; A record that ends inside the row.
    (let
      [short : codec.TliDirectory (tli-test-owned-directory (& bytes))]
      (set!
        (array-ref short.entries 0).record-len
        (+ (- at (array-ref short.entries 0).record-offset) 60))
      (match (tli-test-skim (& short))
        [(codec.TliBudgetedModuleResult.Err error)
          (tli-test-error! (& error) (tli.TliDecodeError.Truncated))]
        [_ (test.assert-true false "skim read past its record")]))
    ;; Damage past the skim's checks fails when the row is demanded.
    (let
      [damaged : codec.TliDirectory
        (tli-test-owned-directory
          (& (tli-test-byte-set (& bytes) (+ tail 24 40 8) 16)))]
      (match (tli-test-skim (& damaged))
        [(codec.TliBudgetedModuleResult.Err error) (io.panic (& error.message))]
        [(codec.TliBudgetedModuleResult.Ok record _)
          (match (codec.tli-record-fn-row (& damaged) (& record) 0 3)
            [(codec.TliFnRowResult.Err error)
              (tli-test-error! (& error) (tli.TliDecodeError.Flags))]
            [_ (test.assert-true false "demand accepted a damaged row")])]))))

(test
  tli-scratch-encode-order-independent
  (let
    [plain : tli.TliBundle (tli-test-bundle false)]
    [compact : tli.TliBundle (tli-test-compact-bundle)]
    [pool-a1 (codec.tli-collect-pool (& plain))]
    [bytes-a1 : (__tl_dyn-array u8) (codec.tli-encode-bundle (& plain))]
    [pool-b1 (codec.tli-collect-pool (& compact))]
    [bytes-b1 : (__tl_dyn-array u8) (codec.tli-encode-bundle (& compact))]
    [pool-b2 (codec.tli-collect-pool (& compact))]
    [bytes-b2 : (__tl_dyn-array u8) (codec.tli-encode-bundle (& compact))]
    [pool-a2 (codec.tli-collect-pool (& plain))]
    [bytes-a2 : (__tl_dyn-array u8) (codec.tli-encode-bundle (& plain))]
    (test.assert-i64-eq
      pool-a1.len
      pool-a2.len
      "plain pool count independent of encode order")
    (test.assert-i64-eq
      pool-b1.len
      pool-b2.len
      "compact pool count independent of encode order")
    (test.assert-true
      (tli-test-bytes-eq? (& bytes-a1) (& bytes-a2))
      "plain bundle bytes identical across A-then-B and B-then-A")
    (test.assert-true
      (tli-test-bytes-eq? (& bytes-b1) (& bytes-b2))
      "compact bundle bytes identical across A-then-B and B-then-A")
    (let
      [decoded-a : tli.TliBundle (tli-test-round-trip (& bytes-a2))]
      [decoded-b : tli.TliBundle (tli-test-round-trip (& bytes-b2))]
      (test.assert-i64-eq
        (array-length decoded-a.compact-bodies)
        0
        "plain decoded compact body count")
      (test.assert-i64-eq
        (array-length decoded-b.compact-bodies)
        3
        "compact decoded compact body count"))))

(test
  tli-sync-return-origin-flags-round-trip-and-reject-invalid
  (let
    [static-bundle : tli.TliBundle (tli-test-bundle false)]
    [fresh-bundle : tli.TliBundle (tli-test-bundle false)]
    [both-bits : i64
      (bit-or tli.tli-fn-sync-return-static tli.tli-fn-sync-return-fresh)]
    (set!
      (array-ref (array-ref static-bundle.modules 0).functions 0).is-extern
      false)
    (set!
      (array-ref (array-ref static-bundle.modules 0).functions 0).summary.effect-flags
      tli.tli-fn-sync-return-static)
    (set!
      (array-ref (array-ref static-bundle.modules 0).dispatches 0).summary.effect-flags
      tli.tli-fn-sync-return-static)
    (set!
      (array-ref (array-ref fresh-bundle.modules 0).functions 0).is-extern
      false)
    (set!
      (array-ref (array-ref fresh-bundle.modules 0).functions 0).summary.effect-flags
      tli.tli-fn-sync-return-fresh)
    (set!
      (array-ref (array-ref fresh-bundle.modules 0).dispatches 0).summary.effect-flags
      tli.tli-fn-sync-return-fresh)
    (let
      [dec-static : tli.TliBundle
        (tli-test-round-trip (& (codec.tli-encode-bundle (& static-bundle))))]
      [dec-fresh : tli.TliBundle
        (tli-test-round-trip (& (codec.tli-encode-bundle (& fresh-bundle))))]
      (test.assert-i64-eq
        (array-ref (array-ref dec-static.modules 0).functions 0).summary.effect-flags
        tli.tli-fn-sync-return-static
        "static sync return origin flag round-trips on fn")
      (test.assert-i64-eq
        (array-ref (array-ref dec-static.modules 0).dispatches 1).summary.effect-flags
        tli.tli-fn-sync-return-static
        "static sync return origin flag round-trips on dispatch")
      (test.assert-i64-eq
        (array-ref (array-ref dec-fresh.modules 0).functions 0).summary.effect-flags
        tli.tli-fn-sync-return-fresh
        "fresh sync return origin flag round-trips on fn")
      (test.assert-i64-eq
        (array-ref (array-ref dec-fresh.modules 0).dispatches 1).summary.effect-flags
        tli.tli-fn-sync-return-fresh
        "fresh sync return origin flag round-trips on dispatch"))
    ;; Both static and fresh bits set simultaneously must fail decode and skim.
    (let
      [bad-fn : tli.TliBundle (tli-test-bundle false)]
      (set!
        (array-ref (array-ref bad-fn.modules 0).functions 0).is-extern
        false)
      (set!
        (array-ref (array-ref bad-fn.modules 0).functions 0).summary.effect-flags
        both-bits)
      (let
        [encoded : (__tl_dyn-array u8) (codec.tli-encode-bundle (& bad-fn))]
        (match (codec.tli-decode-bundle (& encoded))
          [(codec.TliBundleResult.Err err)
            (tli-test-error! (& err) (tli.TliDecodeError.Flags))]
          [_ (test.assert-true false "accepted fn with both sync bits set")])
        (let
          [dir : codec.TliDirectory (tli-test-owned-directory (& encoded))]
          (match (tli-test-skim (& dir))
            [(codec.TliBudgetedModuleResult.Err err)
              (tli-test-error! (& err) (tli.TliDecodeError.Flags))]
            [_
              (test.assert-true
                false
                "skim accepted fn with both sync bits set")]))))
    ;; Dispatch with both sync bits set must fail decode.
    (let
      [bad-disp : tli.TliBundle (tli-test-bundle false)]
      (set!
        (array-ref (array-ref bad-disp.modules 0).dispatches 0).summary.effect-flags
        both-bits)
      (match (codec.tli-decode-bundle
        (& (codec.tli-encode-bundle (& bad-disp))))
        [(codec.TliBundleResult.Err err)
          (tli-test-error! (& err) (tli.TliDecodeError.Flags))]
        [_ (test.assert-true false "accepted dispatch with both sync bits set")]))
    ;; Extern with sync return origin bit set must fail decode and skim.
    (let
      [bad-ext : tli.TliBundle (tli-test-bundle false)]
      (set!
        (array-ref (array-ref bad-ext.modules 0).functions 0).is-extern
        true)
      (set!
        (array-ref (array-ref bad-ext.modules 0).functions 0).summary.effect-flags
        tli.tli-fn-sync-return-fresh)
      (let
        [encoded : (__tl_dyn-array u8) (codec.tli-encode-bundle (& bad-ext))]
        (match (codec.tli-decode-bundle (& encoded))
          [(codec.TliBundleResult.Err err)
            (tli-test-error! (& err) (tli.TliDecodeError.Flags))]
          [_ (test.assert-true false "accepted extern with sync return flag")])
        (let
          [dir : codec.TliDirectory (tli-test-owned-directory (& encoded))]
          (match (tli-test-skim (& dir))
            [(codec.TliBudgetedModuleResult.Err err)
              (tli-test-error! (& err) (tli.TliDecodeError.Flags))]
            [_
              (test.assert-true
                false
                "skim accepted extern with sync return flag")]))))
    ;; Arena-switch bit alone and with static bit round-trips on fn & dispatch.
    (let
      [sw-bundle : tli.TliBundle (tli-test-bundle false)]
      [static-sw : i64
        (bit-or tli.tli-fn-sync-return-static tli.tli-fn-sync-switches-arena)]
      (set!
        (array-ref (array-ref sw-bundle.modules 0).functions 0).is-extern
        false)
      (set!
        (array-ref (array-ref sw-bundle.modules 0).functions 0).summary.effect-flags
        static-sw)
      (set!
        (array-ref (array-ref sw-bundle.modules 0).dispatches 0).summary.effect-flags
        tli.tli-fn-sync-switches-arena)
      (let
        [dec : tli.TliBundle
          (tli-test-round-trip (& (codec.tli-encode-bundle (& sw-bundle))))]
        (test.assert-i64-eq
          (array-ref (array-ref dec.modules 0).functions 0).summary.effect-flags
          static-sw
          "static + switches-arena flags round-trip on fn")
        (test.assert-i64-eq
          (array-ref (array-ref dec.modules 0).dispatches 1).summary.effect-flags
          tli.tli-fn-sync-switches-arena
          "switches-arena flag round-trips on dispatch")))
    ;; Fresh + switches-arena bits together must fail decode, skim, and dispatch.
    (let
      [fresh-sw : i64
        (bit-or tli.tli-fn-sync-return-fresh tli.tli-fn-sync-switches-arena)]
      [bad-fn : tli.TliBundle (tli-test-bundle false)]
      [bad-disp : tli.TliBundle (tli-test-bundle false)]
      [bad-ext : tli.TliBundle (tli-test-bundle false)]
      (set!
        (array-ref (array-ref bad-fn.modules 0).functions 0).is-extern
        false)
      (set!
        (array-ref (array-ref bad-fn.modules 0).functions 0).summary.effect-flags
        fresh-sw)
      (let
        [encoded : (__tl_dyn-array u8) (codec.tli-encode-bundle (& bad-fn))]
        (match (codec.tli-decode-bundle (& encoded))
          [(codec.TliBundleResult.Err err)
            (tli-test-error! (& err) (tli.TliDecodeError.Flags))]
          [_
            (test.assert-true
              false
              "accepted fn with fresh + switches-arena bits")])
        (let
          [dir : codec.TliDirectory (tli-test-owned-directory (& encoded))]
          (match (tli-test-skim (& dir))
            [(codec.TliBudgetedModuleResult.Err err)
              (tli-test-error! (& err) (tli.TliDecodeError.Flags))]
            [_
              (test.assert-true
                false
                "skim accepted fn with fresh + switches-arena bits")])))
      (set!
        (array-ref (array-ref bad-disp.modules 0).dispatches 0).summary.effect-flags
        fresh-sw)
      (match (codec.tli-decode-bundle
        (& (codec.tli-encode-bundle (& bad-disp))))
        [(codec.TliBundleResult.Err err)
          (tli-test-error! (& err) (tli.TliDecodeError.Flags))]
        [_
          (test.assert-true
            false
            "accepted dispatch with fresh + switches-arena bits")])
      (set!
        (array-ref (array-ref bad-ext.modules 0).functions 0).is-extern
        true)
      (set!
        (array-ref (array-ref bad-ext.modules 0).functions 0).summary.effect-flags
        tli.tli-fn-sync-switches-arena)
      (let
        [encoded : (__tl_dyn-array u8) (codec.tli-encode-bundle (& bad-ext))]
        (match (codec.tli-decode-bundle (& encoded))
          [(codec.TliBundleResult.Err err)
            (tli-test-error! (& err) (tli.TliDecodeError.Flags))]
          [_
            (test.assert-true false "accepted extern with switches-arena flag")])
        (let
          [dir : codec.TliDirectory (tli-test-owned-directory (& encoded))]
          (match (tli-test-skim (& dir))
            [(codec.TliBudgetedModuleResult.Err err)
              (tli-test-error! (& err) (tli.TliDecodeError.Flags))]
            [_
              (test.assert-true
                false
                "skim accepted extern with switches-arena flag")]))))))

(define (tli-test-foreign-callbacks [reversed? : bool]) : (__tl_dyn-array
    tli.TliGlobalWrite)
  (if reversed?
    (__tl_make-array
      (tli.TliGlobalWrite "other/g" (cast 1 : u8))
      (tli.TliGlobalWrite "a.lib/f" (cast 3 : u8)))
    (__tl_make-array
      (tli.TliGlobalWrite "a.lib/f" (cast 3 : u8))
      (tli.TliGlobalWrite "other/g" (cast 1 : u8)))))

(test
  tli-foreign-callbacks-round-trip-and-reject-bad-bits
  (for [order (iterator.range 0 2)]
    (let
      [bundle : tli.TliBundle (tli-test-bundle (= order 1))]
      [decoded : tli.TliBundle
        (tli-test-round-trip (& (codec.tli-encode-bundle (& bundle))))]
      [rows (& (array-ref decoded.modules 0).foreign-callbacks)]
      (test.assert-i64-eq (array-length (deref rows)) 2 "two rows")
      (test.assert-string-eq
        (& (array-ref (deref rows) 0).symbol)
        "a.lib/f"
        "canonical order")
      (test.assert-i64-eq
        (cast (array-ref (deref rows) 0).flags : i64)
        3
        "arena and spawn bits")
      (test.assert-i64-eq
        (cast (array-ref (deref rows) 1).flags : i64)
        1
        "arena bit alone")))
  (for [bits (iterator.range 0 5)]
    (let
      [bundle : tli.TliBundle (tli-test-bundle false)]
      (set!
        (array-ref (array-ref bundle.modules 0).foreign-callbacks 0).flags
        (cast bits : u8))
      (match (codec.tli-decode-bundle (& (codec.tli-encode-bundle (& bundle))))
        [(codec.TliBundleResult.Ok _)
          (test.assert-true (and (> bits 0) (< bits 4)) "accepted bad bits")]
        [(codec.TliBundleResult.Err _)
          (test.assert-true (or (= bits 0) (= bits 4)) "rejected good bits")]))))