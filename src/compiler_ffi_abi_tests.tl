;; compiler_ffi_abi_tests.tl - Inline tests for the canonical C ABI records:
;; C identifier rules, table canonicalization and serialization.
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.test)
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.vector)
(import compiler_abi)
(import compiler_diagnostic as cdiag)
(import compiler_ffi_abi as abi)
(import (vector.vector String) as test_svec)
(import (vector.vector abi.FfiAbiField core) as test_field_vec)
(import (vector.vector abi.FfiAbiType core) as test_type_vec)
(import (vector.vector abi.FfiAbiStruct core) as test_struct_vec)
(import (vector.vector abi.FfiAbiExport core) as test_export_vec)

(define (ffi-abi-test-eq
  [actual : String]
  [expected : String]
  [message : String]) : unit
  (test.assert-string-eq (& actual) (& expected) message))

(test
  ffi-abi-c-identifier-rules
  (ffi-abi-test-eq
    (abi.ffi-abi-c-identifier-problem "geo_open2")
    ""
    "plain name")
  (ffi-abi-test-eq
    (abi.ffi-abi-c-identifier-problem "")
    "is not a C identifier ([A-Za-z_][A-Za-z0-9_]*)"
    "empty")
  (ffi-abi-test-eq
    (abi.ffi-abi-c-identifier-problem "9lives")
    "is not a C identifier ([A-Za-z_][A-Za-z0-9_]*)"
    "leading digit")
  (ffi-abi-test-eq
    (abi.ffi-abi-c-identifier-problem "a$b")
    "is not a C identifier ([A-Za-z_][A-Za-z0-9_]*)"
    "dollar")
  (ffi-abi-test-eq
    (abi.ffi-abi-c-identifier-problem "_x")
    "starts with '_', which C reserves"
    "leading underscore")
  (ffi-abi-test-eq
    (abi.ffi-abi-c-identifier-problem "a__b")
    "contains '__', which C reserves"
    "double underscore")
  (test.assert-true
    (string.contains
      (& (abi.ffi-abi-c-identifier-problem "static_assert"))
      "keyword")
    "C keyword")
  (test.assert-true
    (string.contains
      (& (abi.ffi-abi-c-identifier-problem "namespace"))
      "keyword")
    "C++ keyword")
  (test.assert-true
    (string.contains (& (abi.ffi-abi-c-identifier-problem "uint8_t")) "keyword")
    "standard include name")
  (ffi-abi-test-eq
    (abi.ffi-abi-c-identifier-problem "uint8_tx")
    ""
    "prefix of a reserved word")
  (ffi-abi-test-eq
    (abi.ffi-abi-c-spelling "is-live-now")
    "is_live_now"
    "kebab mapping"))

(test
  ffi-abi-link-identity-per-target
  (ffi-abi-test-eq
    (abi.ffi-abi-link-identity
      compiler_abi.CompilerRegTargetAbi.Linux
      "geo_open")
    "geo_open"
    "System V shares the C entry")
  (ffi-abi-test-eq
    (abi.ffi-abi-link-identity
      compiler_abi.CompilerRegTargetAbi.Windows
      "geo_open")
    "geo_open$typelisp"
    "Win64 has a distinct internal body"))

;; Z contains A by value, so it must follow A although its name sorts first.
(define (ffi-abi-test-field
  [name : String]
  [ty : abi.FfiAbiType]
  [offset : i64]) : abi.FfiAbiField
  (abi.FfiAbiField name ty offset 0))

(define (ffi-abi-test-export
  [name : String]
  [link : String]
  [line : i64]
  [path : String]
  [ret : abi.FfiAbiType]
  [params : test_type_vec.Vec]) : abi.FfiAbiExport
  (abi.FfiAbiExport
    (abi.FfiAbiExportKind.Function)
    name
    link
    ret
    params
    path
    (abi.FfiAbiSpan line 1 line 9)))

(define (ffi-abi-test-order-table) : abi.FfiAbiTable
  (let
    [opaques : test_svec.Vec (test_svec.new)]
    [z-fields : test_field_vec.Vec (test_field_vec.new)]
    [a-fields : test_field_vec.Vec (test_field_vec.new)]
    [structs : test_struct_vec.Vec (test_struct_vec.new)]
    [zz-params : test_type_vec.Vec (test_type_vec.new)]
    [exports : test_export_vec.Vec (test_export_vec.new)]
    (test_svec.push-ref! (&mut opaques) "Zeta")
    (test_svec.push-ref! (&mut opaques) "Alpha")
    (test_field_vec.push-ref!
      (&mut z-fields)
      (ffi-abi-test-field "a" (abi.FfiAbiType.Struct "A") 0))
    (test_field_vec.push-ref!
      (&mut z-fields)
      (ffi-abi-test-field
        "p"
        (abi.FfiAbiType.Ptr false (box (abi.FfiAbiType.Struct "Z")))
        8))
    (test_field_vec.push-ref!
      (&mut a-fields)
      (ffi-abi-test-field "n" (abi.FfiAbiType.Int 64 false) 0))
    (test_struct_vec.push-ref!
      (&mut structs)
      (abi.FfiAbiStruct "Z" 16 8 z-fields))
    (test_struct_vec.push-ref!
      (&mut structs)
      (abi.FfiAbiStruct "A" 8 8 a-fields))
    (test_type_vec.push-ref!
      (&mut zz-params)
      (abi.FfiAbiType.Ptr true (box (abi.FfiAbiType.Opaque "Zeta"))))
    (test_export_vec.push-ref!
      (&mut exports)
      (ffi-abi-test-export
        "zz"
        "zz"
        3
        "order.tl"
        (abi.FfiAbiType.Void)
        zz-params))
    (test_export_vec.push-ref!
      (&mut exports)
      (ffi-abi-test-export
        "aa"
        "aa"
        1
        "order.tl"
        (abi.FfiAbiType.Ptr
          false
          (box (abi.FfiAbiType.Ptr false (box (abi.FfiAbiType.Void)))))
        (test_type_vec.new)))
    (abi.FfiAbiTable
      abi.ffi-abi-schema-version
      compiler_abi.CompilerRegTargetAbi.Linux
      "order"
      opaques
      structs
      exports)))

(define (ffi-abi-test-table-text) : String
  "typelisp-ffi-abi 1
target linux-x86_64
module order
opaque Zeta
opaque Alpha
struct Z 16 8
field a 0 0 struct A
field p 8 0 ptr struct Z
end
struct A 8 8
field n 0 0 u64
end
export function zz zz
at 3 1 3 9 order.tl
ret void
param mutptr opaque Zeta
end
export function aa aa
at 1 1 1 9 order.tl
ret ptr ptr void
end
")

(define (ffi-abi-test-canonical-text) : String
  "typelisp-ffi-abi 1
target linux-x86_64
module order
opaque Alpha
opaque Zeta
struct A 8 8
field n 0 0 u64
end
struct Z 16 8
field a 0 0 struct A
field p 8 0 ptr struct Z
end
export function aa aa
at 1 1 1 9 order.tl
ret ptr ptr void
end
export function zz zz
at 3 1 3 9 order.tl
ret void
param mutptr opaque Zeta
end
")

(test
  ffi-abi-finish-puts-the-table-in-canonical-order
  (let
    [table : abi.FfiAbiTable (ffi-abi-test-order-table)]
    (ffi-abi-test-eq
      (abi.ffi-abi-table-serialize (& table))
      (ffi-abi-test-table-text)
      "serialize keeps the order it is given")
    (match (abi.ffi-abi-table-finish table)
      [(Err _) (io.panic "finish rejected a valid table")]
      [(Ok canonical)
        (ffi-abi-test-eq
          (abi.ffi-abi-table-serialize (& canonical))
          (ffi-abi-test-canonical-text)
          "canonical order")
        (match (abi.ffi-abi-table-finish canonical)
          [(Err _) (io.panic "finish rejected a canonical table")]
          [(Ok again)
            (ffi-abi-test-eq
              (abi.ffi-abi-table-serialize (& again))
              (ffi-abi-test-canonical-text)
              "finish is idempotent")])])))

(define (ffi-abi-test-dup-table) : abi.FfiAbiTable
  (let
    [opaques : test_svec.Vec (test_svec.new)]
    [exports : test_export_vec.Vec (test_export_vec.new)]
    (test_svec.push-ref! (&mut opaques) "Db")
    (test_export_vec.push-ref!
      (&mut exports)
      (ffi-abi-test-export
        "f"
        "f$typelisp"
        1
        "dup.tl"
        (abi.FfiAbiType.Void)
        (test_type_vec.new)))
    (test_export_vec.push-ref!
      (&mut exports)
      (ffi-abi-test-export
        "f"
        "f$typelisp"
        2
        "dup.tl"
        (abi.FfiAbiType.Void)
        (test_type_vec.new)))
    (test_export_vec.push-ref!
      (&mut exports)
      (ffi-abi-test-export
        "Db"
        "Db$typelisp"
        3
        "dup.tl"
        (abi.FfiAbiType.Void)
        (test_type_vec.new)))
    (abi.FfiAbiTable
      abi.ffi-abi-schema-version
      compiler_abi.CompilerRegTargetAbi.Windows
      "dup"
      opaques
      (test_struct_vec.new)
      exports)))

(test
  ffi-abi-finish-rejects-duplicate-and-colliding-names
  (match (abi.ffi-abi-table-finish (ffi-abi-test-dup-table))
    [(Ok _) (io.panic "duplicate names accepted")]
    [(Err diagnostics)
      (test.assert-i64-eq
        (cdiag.compiler-diagnostic-list-count diagnostics)
        2
        "two rejected exports")
      (ffi-abi-test-eq
        (cdiag.compiler-diagnostic-message
          (& (cdiag.compiler-diagnostic-list-get diagnostics 0)))
        "C export: public name `f` is exported more than once"
        "duplicate")
      (test.assert-i64-eq
        (cdiag.compiler-diagnostic-line
          (& (cdiag.compiler-diagnostic-list-get diagnostics 0)))
        2
        "duplicate span")
      (ffi-abi-test-eq
        (cdiag.compiler-diagnostic-message
          (& (cdiag.compiler-diagnostic-list-get diagnostics 1)))
        "C export: public name `Db` collides with an exported C type name"
        "type collision")]))

(define (ffi-abi-test-decode-rejects [text : String] [expected : String]) : unit
  (match (abi.ffi-abi-table-deserialize-impl (& text) true)
    [(Ok _)
      (io.panic (str_cat.str-cat "decoded malformed ABI table: " expected))]
    [(Err msg)
      (test.assert-true
        (string.contains (& msg) (& expected))
        (str_cat.str-cat msg " != " expected))]))

(test
  ffi-abi-deserialize-round-trips-canonical-table
  (match (abi.ffi-abi-table-deserialize-impl
    (& (ffi-abi-test-canonical-text))
    true)
    [(Err msg) (io.panic msg)]
    [(Ok decoded)
      (ffi-abi-test-eq
        (abi.ffi-abi-table-serialize (& decoded))
        (ffi-abi-test-canonical-text)
        "round-trip canonical table")]))

(test
  ffi-abi-deserialize-fails-closed
  (ffi-abi-test-decode-rejects "" "malformed or empty table")
  (ffi-abi-test-decode-rejects
    "typelisp-ffi-abi 2\ntarget linux-x86_64\nmodule m\n"
    "unknown or missing schema")
  (ffi-abi-test-decode-rejects
    "typelisp-ffi-abi 01\ntarget linux-x86_64\nmodule m\n"
    "unknown or missing schema")
  (ffi-abi-test-decode-rejects
    "typelisp-ffi-abi 1\ntarget macos-arm64\nmodule m\n"
    "unknown or missing target")
  (ffi-abi-test-decode-rejects
    "typelisp-ffi-abi 1\ntarget linux-x86_64\nmodule m\nextension foo\n"
    "unknown or trailing record")
  (ffi-abi-test-decode-rejects
    "typelisp-ffi-abi 1\ntarget linux-x86_64\nmodule m\nexport data g g\nat 1 1 1 9 m.tl\nret i64\nend\n"
    "unknown export kind")
  (ffi-abi-test-decode-rejects
    "typelisp-ffi-abi 1\ntarget linux-x86_64\nmodule m\nexport function f wrong_link\nat 1 1 1 9 m.tl\nret i64\nend\n"
    "invalid internal link identity")
  (ffi-abi-test-decode-rejects
    "typelisp-ffi-abi 1\ntarget linux-x86_64\nmodule m\nexport function f f\nat 1 1 1 9 m.tl\nret string\nend\n"
    "unknown type")
  (ffi-abi-test-decode-rejects
    "typelisp-ffi-abi 1\ntarget linux-x86_64\nmodule m\nexport function f f\nat 1 1 1 9 m.tl\nret i64\nparam void\nend\n"
    "void is not allowed")
  (ffi-abi-test-decode-rejects
    "typelisp-ffi-abi 1\ntarget linux-x86_64\nmodule m\nopaque H\nexport function f f\nat 1 1 1 9 m.tl\nret opaque H\nend\n"
    "opaque type must be behind a pointer")
  (ffi-abi-test-decode-rejects
    "typelisp-ffi-abi 1\ntarget linux-x86_64\nmodule m\nexport function f f\nat 1 1 1 9 m.tl\nret i64\nextra 1\nend\n"
    "unknown export record field")
  (ffi-abi-test-decode-rejects
    "typelisp-ffi-abi 1\ntarget linux-x86_64\nmodule m\nexport function f f\nat 1 1 1 9 m.tl\nret i64\n"
    "truncated export record")
  (ffi-abi-test-decode-rejects
    (ffi-abi-test-table-text)
    "out of order or duplicated")
  (ffi-abi-test-decode-rejects
    "typelisp-ffi-abi 1\ntarget linux-x86_64\nmodule m\nexport function f f\nat 1 1 1 9 m.tl\nret ptr opaque Missing\nend\n"
    "undeclared type")
  (ffi-abi-test-decode-rejects
    "typelisp-ffi-abi 1\ntarget linux-x86_64\nmodule m\nstruct S 32 8\nfield a 0 0 i64\nfield b 8 0 i64\nfield c 16 0 i64\nfield d 24 0 i64\nend\nstruct Evil 32 8\nfield x 0 576460752303423489 struct S\nend\nexport function f f\nat 1 1 1 9 m.tl\nret i64\nparam ptr struct Evil\nend\n"
    "struct layout mismatch"))

(test
  ffi-abi-canonical-projection-is-span-and-path-free
  (let
    [a : abi.FfiAbiTable
      (match (abi.ffi-abi-table-finish (ffi-abi-test-order-table))
        [(Ok t) t]
        [(Err _) (io.panic "finish a")])]
    [relocated-exports : test_export_vec.Vec (test_export_vec.new)]
    (for [i (iterator.range 0 a.exports.len)]
      (let
        [e : abi.FfiAbiExport
          (abi.ffi-abi-export-clone (& (array-ref a.exports.slots i)))]
        (set! e.path (string.copy "/relocated/other/path/file.tl"))
        (set! e.span (abi.FfiAbiSpan (+ 100 i) 5 (+ 120 i) 40))
        (test_export_vec.push-ref! (&mut relocated-exports) e)))
    (let
      [b : abi.FfiAbiTable
        (abi.FfiAbiTable
          a.schema
          a.target
          (string.copy (& a.module))
          (abi.ffi-abi-sorted-names (& a.opaques))
          (abi.ffi-abi-structs-in-dependency-order (& a.structs))
          relocated-exports)]
      [ca : String (abi.ffi-abi-table-canonical-serialize (& a))]
      [cb : String (abi.ffi-abi-table-canonical-serialize (& b))]
      [da : String (abi.ffi-abi-table-semantic-digest (& a))]
      [db : String (abi.ffi-abi-table-semantic-digest (& b))]
      (test.assert-false (string.contains (& ca) "\nat ") "no at lines")
      (test.assert-false (string.contains (& ca) "order.tl") "no source path")
      (ffi-abi-test-eq
        (string.copy (& ca))
        (string.copy (& cb))
        "canonical text invariant to relocation and line shifts")
      (ffi-abi-test-eq
        (string.copy (& da))
        (string.copy (& db))
        "semantic digest invariant to relocation and line shifts")
      (test.assert-i64-eq (string.string-length (& da)) 64 "sha256 hex length")
      (match (abi.ffi-abi-table-canonical-deserialize (& ca))
        [(Err msg) (io.panic msg)]
        [(Ok back)
          (ffi-abi-test-eq
            (abi.ffi-abi-table-canonical-serialize (& back))
            (string.copy (& ca))
            "canonical round trip")])
      ;; Canonical deserializer forbids `at` lines.
      (match (abi.ffi-abi-table-canonical-deserialize
        (& (abi.ffi-abi-table-serialize (& a))))
        [(Ok _) (io.panic "canonical decode accepted at line")]
        [(Err _) unit])
      ;; Changing target changes semantic digest.
      (let
        [win : abi.FfiAbiTable
          (abi.FfiAbiTable
            a.schema
            compiler_abi.CompilerRegTargetAbi.Windows
            (string.copy (& a.module))
            (abi.ffi-abi-sorted-names (& a.opaques))
            (abi.ffi-abi-structs-in-dependency-order (& a.structs))
            (abi.ffi-abi-exports-sorted (& a.exports)))]
        (test.assert-false
          (string.eq (& da) (& (abi.ffi-abi-table-semantic-digest (& win))))
          "target edit changes semantic digest")))))