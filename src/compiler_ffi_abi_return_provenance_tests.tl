;; compiler_ffi_abi_return_provenance_tests.tl - Inline tests for the canonical
;; return-provenance summary codec (#7690). The analysis itself is exercised
;; through `typelisp header` in header_cli_core_tests.tl and
;; tests/cli/ffi-return-provenance.cases.
(import stdlib.test)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import compiler_ffi_abi_return_provenance as provenance)

(define ffi-prov-schema-version : i64
  1)

(define (ffi-prov-schema-tag) : String
  "typelisp-ffi-return-provenance")

(define (ffi-prov-origin-name [origin : i64]) : String
  (cond
    [(= origin provenance.ffi-prov-never) "never"]
    [(= origin provenance.ffi-prov-scalar) "scalar"]
    [(= origin provenance.ffi-prov-null) "null"]
    [(= origin provenance.ffi-prov-caller) "caller"]
    [(= origin provenance.ffi-prov-static) "static"]
    [(= origin provenance.ffi-prov-stack) "stack"]
    [(= origin provenance.ffi-prov-scratch) "scratch"]
    [(= origin provenance.ffi-prov-handle) "handle-pinned"]
    [(= origin provenance.ffi-prov-foreign) "foreign"]
    [(= origin provenance.ffi-prov-integer) "integer-derived"]
    [(= origin provenance.ffi-prov-load) "unchecked-load"]
    [(= origin provenance.ffi-prov-mixed) "mixed"]
    [(= origin provenance.ffi-prov-unknown) "unknown"]
    [else ""]))

;; Canonical text: the schema line, then `root`, `origin`, `param` and
;; `nullable` lines in that order, each newline-terminated, nothing after.
(define (ffi-abi-return-provenance-encode
  [summary : (& provenance.FfiAbiReturnProvenance)]) : String
  (str_cat.str-cat
    (ffi-prov-schema-tag)
    " "
    (string.int->string ffi-prov-schema-version)
    "\nroot "
    (string.copy (& summary.root))
    "\norigin "
    (ffi-prov-origin-name summary.origin)
    "\nparam "
    (string.int->string summary.param)
    "\nnullable "
    (if summary.nullable
      "1"
      "0")
    "\n"))

(defenum ResultFfiAbiReturnProvenance
  (Ok provenance.FfiAbiReturnProvenance)
  (Err String))

;; The value of the line at START that begins with KEY and a space, or "\n"
;; (never a valid value) when it is absent. NEXT receives the following line.
(define (ffi-prov-line
  [text : (& str)]
  [start : i64]
  [key : (& str)]
  [next : (&mut i64)]) : String
  (let
    [key-len : i64 (string.string-length key)]
    [end : i64 (string.index-of-byte text start 10)]
    (if (or
      (< end 0)
      (< (- end start) (+ key-len 1))
      (not (string.eq (& (string.substring text start key-len)) key))
      (!= (string.char-at text (+ start key-len)) ' '))
      "\n"
      (begin
        (set! (deref next) (+ end 1))
        (string.substring text (+ start key-len 1) (- end (+ start key-len 1)))))))

(define (ffi-prov-parse-int [text : (& str)]) : i64
  (if (or
    (= (string.string-length text) 0)
    (and (> (string.string-length text) 1) (= (string.char-at text 0) '0'))
    (string.eq text "-0"))
    -2
    (match (string.parse-i64 text)
      [(OkParseI64 value) value]
      [(ErrParseI64 _) -2])))

(define (ffi-prov-origin-from-name [name : (& str)]) : i64
  (let
    [origin : i64 0]
    (while (<= origin provenance.ffi-prov-unknown)
      (when (string.eq (& (ffi-prov-origin-name origin)) name) (return origin))
      (+= origin 1))
    -1))

(define (ffi-abi-return-provenance-decode [text : (& str)]) : ResultFfiAbiReturnProvenance
  (let
    [at : i64 0]
    [schema : String (ffi-prov-line text 0 (& (ffi-prov-schema-tag)) (&mut at))]
    [root : String (ffi-prov-line text at "root" (&mut at))]
    [origin-name : String (ffi-prov-line text at "origin" (&mut at))]
    [param-text : String (ffi-prov-line text at "param" (&mut at))]
    [nullable-text : String (ffi-prov-line text at "nullable" (&mut at))]
    [origin : i64 (ffi-prov-origin-from-name (& origin-name))]
    [param : i64 (ffi-prov-parse-int (& param-text))]
    (cond
      [(not
          (string.eq
            (& schema)
            (& (string.int->string ffi-prov-schema-version))))
        (Err "return provenance: unknown or missing schema")]
      [(or
          (= (string.string-length (& root)) 0)
          (>= (string.index-of-byte (& root) 0 32) 0)
          (>= (string.index-of-byte (& root) 0 10) 0))
        (Err "return provenance: missing or malformed root")]
      [(< origin 0) (Err "return provenance: unknown origin category")]
      [(or
          (< param -1)
          (and (= origin provenance.ffi-prov-caller) (< param 0))
          (and (!= origin provenance.ffi-prov-caller) (!= param -1)))
        (Err "return provenance: invalid parameter ordinal")]
      [(not
          (or
            (string.eq (& nullable-text) "0")
            (string.eq (& nullable-text) "1")))
        (Err "return provenance: malformed nullability")]
      [(and
          (string.eq (& nullable-text) "1")
          (not (provenance.ffi-prov-pointer-safe? origin)))
        (Err "return provenance: contradictory nullable join")]
      [(!= at (string.string-length text))
        (Err "return provenance: truncated, duplicated or trailing data")]
      [else
        (Ok
          (provenance.FfiAbiReturnProvenance
            root
            origin
            param
            (string.eq (& nullable-text) "1")))])))

(define (provenance-test-round-trip
  [summary : provenance.FfiAbiReturnProvenance]
  [expected : String]) : unit
  (let
    [encoded : String (ffi-abi-return-provenance-encode (& summary))]
    (test.assert-string-eq (& encoded) (& expected) "canonical encoding")
    (match (ffi-abi-return-provenance-decode (& encoded))
      [(Ok decoded)
        (test.assert-string-eq
          (& (ffi-abi-return-provenance-encode (& decoded)))
          (& expected)
          "byte-identical round trip")]
      [(Err message) (test.assert-true false message)])))

(define (provenance-test-rejects [text : String] [expected : String]) : unit
  (match (ffi-abi-return-provenance-decode (& text))
    [(Ok _)
      (test.assert-true
        false
        (str_cat.str-cat "decoded malformed summary: " text))]
    [(Err message)
      (test.assert-string-eq
        (& message)
        (& (str_cat.str-cat "return provenance: " expected))
        text)]))

(define (provenance-test-text
  [schema : String]
  [origin : String]
  [param : String]
  [nullable : String]) : String
  (str_cat.str-cat
    schema
    "\nroot geo.keep\norigin "
    origin
    "\nparam "
    param
    "\nnullable "
    nullable
    "\n"))

(test
  return-provenance-codec-round-trips
  (provenance-test-round-trip
    (provenance.FfiAbiReturnProvenance
      "geo.keep"
      provenance.ffi-prov-caller
      1
      true)
    "typelisp-ffi-return-provenance 1\nroot geo.keep\norigin caller\nparam 1\nnullable 1\n")
  (provenance-test-round-trip
    (provenance.FfiAbiReturnProvenance
      "geo.name"
      provenance.ffi-prov-static
      -1
      false)
    "typelisp-ffi-return-provenance 1\nroot geo.name\norigin static\nparam -1\nnullable 0\n")
  (provenance-test-round-trip
    (provenance.FfiAbiReturnProvenance
      "geo.leak"
      provenance.ffi-prov-stack
      -1
      false)
    "typelisp-ffi-return-provenance 1\nroot geo.leak\norigin stack\nparam -1\nnullable 0\n"))

(test
  return-provenance-codec-rejects-malformed-summaries
  (provenance-test-rejects
    (provenance-test-text "typelisp-ffi-return-provenance 2" "caller" "0" "0")
    "unknown or missing schema")
  (provenance-test-rejects
    (provenance-test-text "typelisp-ffi-return-provenance 1" "heap" "-1" "0")
    "unknown origin category")
  (provenance-test-rejects
    (provenance-test-text "typelisp-ffi-return-provenance 1" "caller" "-1" "0")
    "invalid parameter ordinal")
  (provenance-test-rejects
    (provenance-test-text "typelisp-ffi-return-provenance 1" "static" "0" "0")
    "invalid parameter ordinal")
  (provenance-test-rejects
    (provenance-test-text "typelisp-ffi-return-provenance 1" "caller" "01" "0")
    "invalid parameter ordinal")
  (provenance-test-rejects
    (provenance-test-text "typelisp-ffi-return-provenance 1" "stack" "-1" "1")
    "contradictory nullable join")
  (provenance-test-rejects
    (provenance-test-text "typelisp-ffi-return-provenance 1" "caller" "0" "yes")
    "malformed nullability")
  (provenance-test-rejects
    "typelisp-ffi-return-provenance 1\nroot geo.keep\norigin caller\nparam 0\n"
    "malformed nullability")
  (provenance-test-rejects
    "typelisp-ffi-return-provenance 1\nroot geo.keep\nroot geo.keep\norigin caller\nparam 0\nnullable 0\n"
    "unknown origin category")
  (provenance-test-rejects
    (str_cat.str-cat
      (provenance-test-text "typelisp-ffi-return-provenance 1" "caller" "0" "0")
      "cwd /tmp\n")
    "truncated, duplicated or trailing data")
  (provenance-test-rejects
    "typelisp-ffi-return-provenance 1\nroot \norigin caller\nparam 0\nnullable 0\n"
    "missing or malformed root"))