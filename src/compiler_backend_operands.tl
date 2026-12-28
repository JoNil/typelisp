(import compiler_backend_state as be_state)
(import compiler_ir_types)
(import compiler_ast_types)
(import compiler_builtin_ids as cbi)
(import compiler_diagnostic)
(import compiler_abi)
(import compiler_regalloc)
(import stdlib.text_buf_borrowed)
(import stdlib.hash)
(import stdlib.hashmap)
(import (hashmap.hashmap i64 i64) as backend_i64_i64_map)
(import stdlib.string)
(import compiler_str_cat as str_cat)

(define (compiler-backend-round-up-16 [n : i64]) : i64
  (if (= n 0)
    0
    (* (/ (+ n 15) 16) 16)))

(define (compiler-backend-asm-label [function : (& str)] [label : i64]) : String
  (str_cat.str-cat
    ".L"
    (compiler-backend-asm-safe-symbol function)
    "_"
    (compiler_ir_types.compiler-ir-label-text label)))

;; R11 may hold an indirect-call target at transient allocation sites. Save it
;; INSIDE the new allocation, then use it as the page-loop endpoint. The save
;; consumes eight of FRAME bytes; every following descent is at most 4096 and
;; is touched before the next descent. Numeric local labels are assembler-local
;; to this contiguous sequence, including when several probes share a function.
(define (compiler-backend-emit-stack-probe [frame : i64]) : String
  (let
    [remaining : i64 (- frame 8)]
    [tail : i64 (% remaining 4096)]
    [pages : i64 (- remaining tail)]
    (str_cat.str-cat
      "    pushq %r11\n"
      (if (> pages 0)
        (str_cat.str-cat
          "    leaq -"
          (string.int->string pages)
          "(%rsp), %r11\n997:\n"
          "    subq $4096, %rsp\n    testb $0, (%rsp)\n    cmpq %r11, %rsp\n    jne 997b\n")
        "")
      (if (> tail 0)
        (str_cat.str-cat
          "    subq $"
          (string.int->string tail)
          ", %rsp\n    testb $0, (%rsp)\n")
        "")
      "    movq "
      (string.int->string remaining)
      "(%rsp), %r11\n")))

(define (compiler-backend-float-type? [ty : (& ty compiler_ast_types.AstType)]) : bool
  (match ty
    [(or (F64) (F32)) true]
    [_ false]))

(define (compiler-backend-float-move [ty : (& ty compiler_ast_types.AstType)]) : String
  (match ty
    [(F32) "movss"]
    [_ "movsd"]))

(define (compiler-backend-asm-safe-symbol [name : (& name str)]) : String
  (let
    [i : i64 0]
    [n : i64 (string.string-length name)]
    [start : i64 0]
    [changed : bool false]
    [buf : (text_buf_borrowed.TextBufBorrowed name)
      (text_buf_borrowed.empty-like name)]
    (while (< i n)
      (let
        [c : char (string.string-ref name i)]
        (if (be_state.compiler-backend-symbol-safe-char? c)
          (+= i 1)
          (begin
            (set! changed true)
            (set!
              buf
              (be_state.compiler-backend-asm-safe-symbol-flush-run
                name
                start
                i
                buf))
            (set!
              buf
              (text_buf_borrowed.append-owned
                buf
                (be_state.compiler-backend-symbol-char name i c)))
            (+= i 1)
            (set! start i)))))
    (if changed
      (text_buf_borrowed.render
        (be_state.compiler-backend-asm-safe-symbol-flush-run name start n buf))
      (string.copy name))))

;; Where the text after the last `/` or `:` starts. Found from the end, so
;; only the leaf is scanned rather than the whole qualified name.
(define (compiler-backend-symbol-leaf-start [name : (& name str)]) : i64
  (let
    [start : i64 (string.string-length name)]
    (while (and
      (> start 0)
      (not (= (string.string-ref name (- start 1)) '/'))
      (not (= (string.string-ref name (- start 1)) ':')))
      (-= start 1))
    start))

(define (compiler-backend-symbol-leaf [name : (& name str)]) : String
  (let
    [start : i64 (compiler-backend-symbol-leaf-start name)]
    (string.substring name start (- (string.string-length name) start))))

(define (compiler-backend-public-function-symbol? [name : (& name str)]) : bool
  (let
    [i : i64 0]
    [n : i64 (string.string-length name)]
    [found : bool false]
    (while (and (< i n) (not found))
      (if (= (string.string-ref name i) ':')
        (set! found true)
        unit)
      (+= i 1))
    found))

;; Whether NAME is a definition of module `stdlib.runtime`. Names are spelled
;; `module/leaf` or `path::module/leaf`; the path proves nothing.
(define (compiler-backend-stdlib-runtime-function-name? [name : (& name str)]) : bool
  (let
    [start : i64 (- (compiler-backend-symbol-leaf-start name) 15)]
    (and
      (compiler-backend-string-prefix-at? name "stdlib.runtime/" start)
      (or (= start 0) (= (string.string-ref name (- start 1)) ':')))))

(define (compiler-backend-runtime-prelude-string-helper-symbol-for-leaf
  [leaf : String]) : String
  (cond
    [(string.eq leaf "int-to-string") "tl_int_to_string"]
    [(string.eq leaf "substring") "tl_substring"]
    [(string.eq leaf "str-view") "tl_str_view"]
    [(string.eq leaf "string-concat") "tl_string_concat"]
    [(string.eq leaf "string-concat3") "tl_string_concat3"]
    [(string.eq leaf "string-concat4") "tl_string_concat4"]
    [(string.eq leaf "string-concat5") "tl_string_concat5"]
    [(string.eq leaf "atomic-i64-load-ptr") "tl_atomic_i64_load_ptr"]
    [(string.eq leaf "atomic-i64-store-ptr!") "tl_atomic_i64_store_ptr"]
    [(string.eq leaf "atomic-i64-add-ptr!") "tl_atomic_i64_add_ptr"]
    [(string.eq leaf "atomic-i64-fetch-add-ptr!") "tl_atomic_i64_fetch_add_ptr"]
    [(string.eq leaf "atomic-i64-cas-ptr!") "tl_atomic_i64_cas_ptr"]
    [(string.eq leaf "atomic-i32-load-ptr") "tl_atomic_i32_load_ptr"]
    [(string.eq leaf "atomic-i32-store-ptr!") "tl_atomic_i32_store_ptr"]
    [(string.eq leaf "atomic-i32-add-ptr!") "tl_atomic_i32_add_ptr"]
    [(string.eq leaf "atomic-i32-fetch-add-ptr!") "tl_atomic_i32_fetch_add_ptr"]
    [(string.eq leaf "atomic-i32-cas-ptr!") "tl_atomic_i32_cas_ptr"]
    [else ""]))

(define (compiler-backend-runtime-prelude-string-helper-symbol [name : String]) : String
  ;; Every helper leaf starts with `i`, `s` or `a`; test that byte in place
  ;; before materializing the leaf for the name table.
  (let
    [n : i64 (string.string-length name)]
    [start : i64 (compiler-backend-symbol-leaf-start name)]
    (if (or
      (= start n)
      (not
        (let
          [c : char (string.string-ref name start)]
          (or (= c 'i') (= c 's') (= c 'a')))))
      ""
      (let
        [symbol : String
          (compiler-backend-runtime-prelude-string-helper-symbol-for-leaf
            (string.substring name start (- n start)))]
        (if (and
          (not (string.eq symbol ""))
          (compiler-backend-stdlib-runtime-function-name? name))
          symbol
          "")))))

(define (compiler-backend-compact-function-symbol? [name : (& name str)]) : bool
  (and
    (> (string.string-length name) 16)
    (not (string.eq name "main"))
    (not (compiler-backend-string-prefix-at? name ".L" 0))
    (not (compiler-backend-string-prefix-at? name "__global_init_" 0))
    (not (compiler-backend-string-prefix-at? name "__tl_mod_init_" 0))
    (not (compiler-backend-string-prefix-at? name "__tl_spmd_pkg_" 0))
    (not
      (compiler-backend-string-prefix-at?
        name
        "__tl_spmd_ret_uniform___tl_spmd_pkg_"
        0))
    (not
      (compiler-backend-string-prefix-at?
        name
        "__tl_spmd_ret_varying___tl_spmd_pkg_"
        0))
    (not
      (compiler-backend-string-prefix-at?
        name
        "__tl_spmd_ret_mask___tl_spmd_pkg_"
        0))
    (not (compiler-backend-public-function-symbol? name))))

(define (compiler-backend-rodata-section
  [target : be_state.CompilerBackendTarget]) : String
  (if (be_state.compiler-backend-target-elf? target)
    "    .section .rodata\n"
    "    .section .rdata,\"dr\"\n"))

(define (compiler-backend-elf-symbol-section
  [section : (& str)]
  [symbol : (& str)]
  [attributes : (& str)]) : String
  (let
    [suffix : String
      (if (string.is-string-prefix-at symbol "\"" 0)
        (string.substring symbol 1 (- (string.string-length symbol) 2))
        (string.copy symbol))]
    (str_cat.str-cat ".section \"" section "." suffix "\"," attributes "\n")))

(define (compiler-backend-function-section
  [target : be_state.CompilerBackendTarget]
  [symbol : (& str)]) : String
  (match target
    [(Linux)
      (compiler-backend-elf-symbol-section ".text" symbol "\"ax\",@progbits")]
    [(Windows) (str_cat.str-cat ".section .text,\"xr\",one_only," symbol "\n")]))

(define (compiler-backend-function-symbol-uncached
  [index : be_state.CompilerBackendProgramIndex]
  [name : i64]
  [slot : i64]) : String
  (if (compiler-backend-index-extern-provided? index name)
    (if (and
      (be_state.compiler-backend-state-emission-target-policy
        index.backend-state).windows
      (compiler-backend-index-c-export? index name))
      (compiler_abi.compiler-abi-internal-link-symbol
        (be_state.compiler-backend-state-emission-target-policy
          index.backend-state).abi
        (compiler_abi.compiler-abi-c-export-body-symbol
          (compiler-backend-index-extern-link-symbol index name)))
      (compiler-backend-index-extern-link-symbol index name))
    (let
      [name-text : String
        (be_state.compiler-backend-symbol-text-index index name)]
      [_closure-entry
        : unit
        ;; A closure entry is named by its label already.
        (when (string.is-string-prefix-at name-text ".L" 0) (return name-text))]
      [runtime-symbol : String
        (compiler-backend-runtime-prelude-string-helper-symbol name-text)]
      [tables (be_state.compiler-backend-program-tables index)]
      (if (not (string.eq runtime-symbol ""))
        runtime-symbol
        (if (and
          (>= slot 0)
          (not
            (be_state.compiler-backend-state-library-object?
              index.backend-state))
          (compiler-backend-compact-function-symbol?
            (& (array-ref tables.function-names slot))))
          (str_cat.str-cat "_tl_f" (string.int->string slot) "")
          (be_state.compiler-backend-state-user-symbol-id
            index.backend-state
            name))))))

(define (compiler-backend-function-symbol-index
  [index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : String
  (let
    [tables (be_state.compiler-backend-program-tables index)]
    [slot : i64
      (backend_i64_i64_map.get-value-or
        (& tables.functions)
        (compiler_ir_types.compiler-ir-symbol-id name)
        -1)]
    (if (< slot 0)
      (compiler-backend-function-symbol-uncached index name -1)
      (string.copy (& (array-ref tables.function-symbols slot))))))

(define (compiler-backend-closure-descriptor-label-ref [name : (& str)]) : String
  (str_cat.str-cat
    ".L_tl_fn_desc_"
    (compiler-backend-asm-safe-symbol (string.copy name))))

(define (compiler-backend-closure-descriptor-label [name : String]) : String
  (str_cat.str-cat ".L_tl_fn_desc_" (compiler-backend-asm-safe-symbol name)))

(define (compiler-backend-fixed-fault-symbol-id?
  [backend-state : be_state.CompilerBackendState]
  [name-id : i64]) : bool
  (or
    (cbi.compiler-builtin-backend-fixed-fault-id? name-id)
    (let
      [name : String
        (be_state.compiler-backend-symbol-text-state backend-state name-id)]
      (or
        (string.eq name "tl_memcpy")
        (string.eq name "tl_memcpy_fresh")
        (string.eq name "tl_memchr")
        (string.eq name "tl_array_zero")
        (string.eq name "tl_mem_fill8")
        (string.eq name "tl_mem_copy_fwd")
        (string.eq name "tl_mem_copy8_fwd")
        (string.eq name "tl_abort_string")
        (string.eq name "tl_c_fn_null_abort")
        (string.eq name "tl_arena_sanitize_enable")
        (string.eq name "tl_tlci_call_image_entry")
        (string.eq name "tl_tlci_call_macro_entry")))))

(define (compiler-backend-call-raw-symbol-id?
  [plan : be_state.CompilerBackendRuntimePlan]
  [backend-state : be_state.CompilerBackendState]
  [name-id : i64]) : bool
  (or
    (compiler-backend-plan-provides-id? plan name-id)
    (compiler-backend-fixed-fault-symbol-id? backend-state name-id)))

(define (compiler-backend-link-symbol-id
  [name-id : i64]
  [plan : be_state.CompilerBackendRuntimePlan]
  [backend-state : be_state.CompilerBackendState]
  [c-abi? : bool]) : String
  ;; Resolve the reserved package-body identity before linking. C ABI names
  ;; retain their raw-symbol/encoding policy and never take this mapping.
  (if (not c-abi?)
    (compiler_abi.compiler-abi-internal-link-symbol
      (be_state.compiler-backend-state-emission-target-policy backend-state).abi
      (be_state.compiler-backend-symbol-text-state backend-state name-id))
    (if (compiler-backend-call-raw-symbol-id? plan backend-state name-id)
      (be_state.compiler-backend-symbol-text-state backend-state name-id)
      (compiler-backend-asm-safe-symbol
        (be_state.compiler-backend-symbol-text-state backend-state name-id)))))

(define (compiler-backend-call-symbol-index
  [name : i64]
  [plan : be_state.CompilerBackendRuntimePlan]
  [index : be_state.CompilerBackendProgramIndex]) : String
  (let
    [name-text : String
      (be_state.compiler-backend-symbol-text-index index name)]
    (cond
      [(and
          (cbi.compiler-builtin-backend-tls-current-arena-call-id? name)
          (be_state.compiler-backend-state-host-arena? index.backend-state)
          (not (compiler-backend-index-function-defines? index name)))
        (if (cbi.compiler-builtin-backend-tls-current-arena-load-id? name)
          "tl_arena_current"
          "tl_arena_set")]
      [(compiler-backend-index-extern-provided? index name)
        (compiler-backend-function-symbol-index index name)]
      [(compiler-backend-index-extern-references? index name)
        (let
          [link-symbol-id : i64
            (compiler-backend-index-extern-link-symbol-id index name)]
          (if (and
            (= link-symbol-id name)
            (compiler-backend-call-raw-symbol-id? plan index.backend-state name)
            (not (compiler-backend-index-function-defines? index name)))
            name-text
            (compiler-backend-link-symbol-id
              link-symbol-id
              plan
              index.backend-state
              (compiler-backend-extern-call-info-c-abi?
                (compiler-backend-index-extern-call-info index name)))))]
      [(compiler-backend-internal-prelude-export-call? index name)
        (compiler_abi.compiler-abi-internal-link-symbol
          (be_state.compiler-backend-state-emission-target-policy
            index.backend-state).abi
          (compiler_abi.compiler-abi-c-export-body-symbol name-text))]
      [(and
          (compiler-backend-call-raw-symbol-id? plan index.backend-state name)
          (not (compiler-backend-index-function-defines? index name)))
        name-text]
      [else (compiler-backend-function-symbol-index index name)])))

;; The lowering calls the stdlib prelude's fixed exports (`tl_string_concat3`,
;; `tl_substring`, ...) by their raw export symbol. Source stdlib text declares
;; each export's C extern alias, which gives the call the Platform convention
;; and the raw symbol names its Platform entry. A program linked against a
;; prebuilt libstdlib.a has no alias, so the call keeps the Internal convention
;; and must name the Internal body instead, even though the runtime plan counts
;; the called-but-undefined export as a raw provided symbol: on Win64 the raw
;; symbol is the entry bridge, which reads a fifth argument from the stack, not
;; from RSI. SysV shares one convention, so the body identity resolves to the
;; raw symbol there.
(define (compiler-backend-internal-prelude-export-call?
  [index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : bool
  (and
    (or
      (cbi.compiler-builtin-backend-runtime-concat-id? name)
      (cbi.compiler-builtin-backend-tl-substring-id? name)
      (cbi.compiler-builtin-backend-tl-str-view-id? name)
      (cbi.compiler-builtin-backend-tl-int-to-string-id? name))
    (not (compiler-backend-index-function-defines? index name))
    (compiler_abi.compiler-abi-internal?
      (compiler_regalloc.compiler-reg-direct-call-convention name))))

(define (compiler-backend-type-size
  [type-segment-bases : i64]
  [ty : (& ty compiler_ast_types.AstType)]) : i64
  (match ty
    [(or (I32) (U32) (F32)) 4]
    [(or (I16) (U16)) 2]
    [(or (I8) (U8) (Bool) (Char)) 1]
    ;; A bare slice has no runtime value layout.
    [(or (Unit) (Never) (Expr) (ExprList) (Slice _)) 0]
    [(or (Ref _ inner) (MutRef _ inner))
      (if (compiler_ast_types.ast-type-segment-bases-fat-referent?
        type-segment-bases
        inner)
        16
        8)]
    [(or (Region _ inner) (Invalidate _ inner))
      (let
        [inner-ty
          (compiler_ast_types.ast-type-segment-bases-get
            type-segment-bases
            inner)]
        (compiler-backend-type-size type-segment-bases (& inner-ty)))]
    [(String) 16]
    [(or (ElemPtr _) (I64) (U64) (F64) (CFunc _ _) (Func _ _) (Tuple _)
         (Array _ _) (DynArray _) (Box _) (Ptr _) (MutPtr _) (Enum _)
         (EnumArgs _ _) (Struct _) (StructArgs _ _) (Str) (Bytes) (Var _)
         (VarArgs _ _))
      8]))

(define (compiler-backend-string-label-suffix [text : (& text str)]) : String
  (let
    [n : i64 (string.string-length text)]
    (if (= n 0)
      "empty"
      (str_cat.str-cat
        "l"
        (string.int->string n)
        "_"
        (string.int->string (compiler-backend-string-label-forward-hash text))
        (str_cat.str-cat
          "_"
          (string.int->string (compiler-backend-string-label-reverse-hash text)))))))

(define (compiler-backend-string-label-forward-hash [key : (& key str)]) : i64
  (hash.string-key (& key)))

(define (compiler-backend-string-label-reverse-hash [text : (& text str)]) : i64
  (let
    [i : i64 (- (string.string-length text) 1)]
    [hash : i64 0]
    (while (>= i 0)
      (let
        [next : i64
          (+
            (+
              (* hash 131)
              (be_state.compiler-backend-char-code (string.string-ref text i)))
            1)]
        [reduced : i64 (+ (bit-and next 0x7fffffff) (shr next 31))]
        (set!
          hash
          (if (>= reduced 0x7fffffff)
            (- reduced 0x7fffffff)
            reduced))
        (-= i 1)))
    hash))

(define (compiler-backend-string-data-label [text : (& text str)]) : String
  (str_cat.str-cat
    ".L_tl_str_data_"
    (compiler-backend-string-label-suffix text)))

(define (compiler-backend-string-desc-label [text : (& text str)]) : String
  (if (= (string.string-length text) 0)
    ".L_tl_str_empty"
    (str_cat.str-cat
      ".L_tl_str_desc_"
      (compiler-backend-string-label-suffix text))))

(define (compiler-backend-bytes-fat-label [text : (& text str)]) : String
  (str_cat.str-cat ".L_tl_bin_" (compiler-backend-string-label-suffix text)))

(define (compiler-backend-float-label
  [ty : (& ty compiler_ast_types.AstType)]
  [bits : u64]) : String
  (str_cat.str-cat
    ".L_tl_"
    (match ty
      [(F32) "f32_"]
      [_ "f64_"])
    (compiler-backend-string-label-suffix
      (be_state.compiler-backend-float-key ty bits))))

(define compiler-backend-raw-thread-init-symbol : String
  "tl_thread_init")
(define compiler-backend-linux-clone-symbol : String
  "tl_linux_clone")

(define (compiler-backend-shared-object-forbidden-thread-symbol?
  [symbol : (& str)]) : bool
  (or
    (string.eq symbol compiler-backend-raw-thread-init-symbol)
    (string.eq symbol compiler-backend-linux-clone-symbol)))

(define (compiler-backend-shared-object-thread-diagnostic) : (Box
    compiler_diagnostic.CompilerDiagnostic)
  (box
    (compiler_diagnostic.compiler-diagnostic-emission
      (SharedThread)
      (compiler_diagnostic.compiler-diagnostic-at-start
        ""
        "backend: raw TypeLisp thread creation is unsupported in the shared-object code model; use host-created threads"))))

(define (compiler-backend-global-symbol-index
  [program-index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : String
  (if (compiler-backend-index-extern-references? program-index name)
    (compiler-backend-asm-safe-symbol
      (compiler-backend-index-extern-link-symbol program-index name))
    (be_state.compiler-backend-state-user-symbol-id
      program-index.backend-state
      name)))

(define (compiler-backend-function-or-global-addr-symbol
  [program-index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : String
  (if (compiler-backend-index-function-defines? program-index name)
    (compiler-backend-function-symbol-index program-index name)
    (compiler-backend-global-symbol-index program-index name)))

;; True when `bits` encodes a non-NaN IEEE-754 value for `elem-ty` (finite,
;; +/-0, or +/-Inf). Clearing the sign bit places all finite values and Inf
;; at or below the exponent-all-ones mask, and every SNaN/QNaN strictly above.
(define (compiler-backend-float-bits-non-nan?
  [elem-ty : (& elem-ty compiler_ast_types.AstType)]
  [bits : u64]) : bool
  (match elem-ty
    [(F32) (<= (bit-and bits 0x7fffffff) 0x7f800000)]
    [(F64) (<= (bit-and bits 0x7fffffffffffffff) 0x7ff0000000000000)]
    [_ false]))

;; Logical IR names have ids before index construction. Extern link symbols are
;; probed separately as exact ABI Strings.
(define (compiler-backend-index-function-slot
  [index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : backend_i64_i64_map.Lookup
  (let
    [tables : (& index be_state.CompilerBackendProgramTables)
      (be_state.compiler-backend-program-tables index)]
    [name-id : i64 (compiler_ir_types.compiler-ir-symbol-id name)]
    [slot : i64
      (if (< name-id 0)
        -1
        (backend_i64_i64_map.get-value-or (& tables.functions) name-id -1))]
    (if (< slot 0)
      (LookupMissing)
      (LookupFound slot))))

;; The hidden-argument index of `name` when it is an internal leading
;; return-storage function, which returns that argument as `u64`, or -1.
(define (compiler-backend-index-function-leading-sret
  [index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : i64
  (match (compiler-backend-index-function-slot index name)
    [(LookupFound slot)
      (let
        [tables : (& index be_state.CompilerBackendProgramTables)
          (be_state.compiler-backend-program-tables index)]
        (array-ref tables.function-leading-sret slot))]
    [(LookupMissing) -1]))

(define (compiler-backend-index-extern-signature-slot
  [index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : backend_i64_i64_map.Lookup
  (let
    [tables : (& index be_state.CompilerBackendProgramTables)
      (be_state.compiler-backend-program-tables index)]
    [name-id : i64 (compiler_ir_types.compiler-ir-symbol-id name)]
    [slot : i64
      (if (< name-id 0)
        -1
        (backend_i64_i64_map.get-value-or
          (& tables.extern-signatures)
          name-id
          -1))]
    (if (< slot 0)
      (LookupMissing)
      (LookupFound slot))))

(define (compiler-backend-index-extern-reference-slot
  [index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : backend_i64_i64_map.Lookup
  (let
    [tables : (& index be_state.CompilerBackendProgramTables)
      (be_state.compiler-backend-program-tables index)]
    [name-id : i64 (compiler_ir_types.compiler-ir-symbol-id name)]
    [logical-slot : i64
      (if (< name-id 0)
        -1
        (backend_i64_i64_map.get-value-or
          (& tables.extern-references)
          name-id
          -1))]
    (if (>= logical-slot 0)
      (LookupFound logical-slot)
      (match (backend_i64_i64_map.get (& tables.extern-link-references) name-id)
        [(LookupFound slot) (LookupFound slot)]
        [(LookupMissing) (LookupMissing)]))))

(define (compiler-backend-index-extern-call-info
  [index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : i64
  (let
    [tables : (& index be_state.CompilerBackendProgramTables)
      (be_state.compiler-backend-program-tables index)]
    (match (compiler-backend-index-extern-reference-slot index name)
      [(LookupFound slot) (array-ref tables.extern-call-infos slot)]
      [(LookupMissing) 0])))

(define (compiler-backend-extern-call-info-c-abi? [info : i64]) : bool
  (= (% info 2) 1))

(define (compiler-backend-index-function-defines?
  [index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : bool
  (match (compiler-backend-index-function-slot index name)
    [(LookupFound _) true]
    [(LookupMissing) false]))

(define (compiler-backend-index-extern-references?
  [index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : bool
  (match (compiler-backend-index-extern-reference-slot index name)
    [(LookupFound _) true]
    [(LookupMissing) false]))

(define (compiler-backend-index-extern-link-symbol-id
  [index : be_state.CompilerBackendProgramIndex]
  [name-id : i64]) : i64
  (let
    [tables : (& index be_state.CompilerBackendProgramTables)
      (be_state.compiler-backend-program-tables index)]
    (match (backend_i64_i64_map.get (& tables.extern-references) name-id)
      [(LookupFound slot) (array-ref tables.extern-link-symbols slot)]
      [(LookupMissing) name-id])))

(define (compiler-backend-index-extern-link-symbol
  [index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : String
  (be_state.compiler-backend-symbol-text-index
    index
    (compiler-backend-index-extern-link-symbol-id index name)))

(define (compiler-backend-index-extern-provided?
  [index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : bool
  (let
    [tables : (& index be_state.CompilerBackendProgramTables)
      (be_state.compiler-backend-program-tables index)]
    (match (compiler-backend-index-extern-signature-slot index name)
      [(LookupFound slot) (array-ref tables.extern-provided slot)]
      [(LookupMissing) false])))

(define (compiler-backend-index-c-export?
  [index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : bool
  (and
    (compiler-backend-index-extern-provided? index name)
    (compiler-backend-extern-call-info-c-abi?
      (compiler-backend-index-extern-call-info index name))))

;; First-class arena runtime helpers and the arena poison debug toggle
;; are always emitted, so they are provided runtime symbols (resolve to
;; their raw names, not the mangled `_tl_tl_arena_*`).
(define (compiler-backend-plan-provides-id?
  [plan : be_state.CompilerBackendRuntimePlan]
  [name-id : i64]) : bool
  (or
    (cbi.compiler-builtin-backend-runtime-always-provided-id? name-id)
    (cbi.compiler-builtin-backend-runtime-always-provided-tail-id? name-id)
    (compiler-backend-plan-provides-rest-id? plan name-id)))

(define (compiler-backend-plan-provides-rest-id?
  [plan : be_state.CompilerBackendRuntimePlan]
  [name-id : i64]) : bool
  (match plan
    [(Plan
        alloc
        substring
        str-view
        concat
        provides-int-to-string
        region-mark
        region-reset
        provides-tail)
      (or
        (be_state.backend-or8
          (and alloc (cbi.compiler-builtin-backend-tl-alloc-id? name-id))
          (and
            region-mark
            (cbi.compiler-builtin-backend-tl-region-mark-id? name-id))
          (and
            region-reset
            (cbi.compiler-builtin-backend-tl-region-reset-id? name-id))
          (and
            substring
            (cbi.compiler-builtin-backend-tl-substring-id? name-id))
          (and str-view (cbi.compiler-builtin-backend-tl-str-view-id? name-id))
          (and concat (cbi.compiler-builtin-backend-runtime-concat-id? name-id))
          (and
            provides-int-to-string
            (cbi.compiler-builtin-backend-tl-int-to-string-id? name-id))
          (and
            (be_state.compiler-backend-runtime-tail-profile? provides-tail)
            (cbi.compiler-builtin-backend-runtime-profile-id? name-id)))
        (and
          (be_state.compiler-backend-runtime-tail-arena-debug? provides-tail)
          (cbi.compiler-builtin-backend-runtime-arena-debug-id? name-id))
        ;; The backend fuses an allocation and its zero fill into this helper,
        ;; which calls both, so it ships wherever the allocator does. A raw
        ;; dynamic-array push claims its tail through `tl_alloc_tail` and
        ;; falls back to `tl_alloc`, so that helper ships with it too.
        (and
          alloc
          (or
            (cbi.compiler-builtin-backend-tl-alloc-zeroed-id? name-id)
            (cbi.compiler-builtin-backend-tl-alloc-tail-id? name-id))))]))

;; First index of a byte in [start, end), or end if absent.
(defmacro (compiler-backend-peephole-scan-byte-range
  [data : Expr]
  [start : Expr]
  [end : Expr]
  [target : Expr]) : i64
  `(let
    [__scan_data : (Ptr u8) ,data]
    [__scan_start : i64 ,start]
    [__scan_end : i64 ,end]
    [__scan_offset : i64
      (unsafe
        (string.string-runtime-index-of-byte
          (ptr-offset __scan_data __scan_start)
          (- __scan_end __scan_start)
          (cast ,target : u8)))]
    (if (< __scan_offset 0)
      __scan_end
      (+ __scan_start __scan_offset))))

(define (compiler-backend-peephole-register-operand?
  [operand : (& operand str)]) : bool
  (and
    (> (string.string-length operand) 0)
    (= (string.string-ref operand 0) '%')))

;; Both ranges must contain length readable bytes.
(define (compiler-backend-peephole-bytes-eq?
  [left : (Ptr u8)]
  [right : (Ptr u8)]
  [length : i64]) : bool
  (unsafe
    (string.string-bytes-eq left right length)))

;; True iff the byte range [s,e) of data equals lit exactly.
(define (compiler-backend-peephole-range-eq?
  [data : (Ptr u8)]
  [s : i64]
  [e : i64]
  [lit : (& lit str)]) : bool
  (let
    [ln : i64 (string.string-length lit)]
    (and
      (= (- e s) ln)
      (unsafe
        (compiler-backend-peephole-bytes-eq?
          (ptr-offset data s)
          (string-data lit)
          ln)))))

(define (compiler-backend-string-prefix-at?
  [text : (& text str)]
  [prefix : (& prefix str)]
  [start : i64]) : bool
  (let
    [text-len : i64 (string.string-length text)]
    [prefix-len : i64 (string.string-length prefix)]
    (if (< start 0)
      false
      (if (> (+ start prefix-len) text-len)
        false
        (let
          [i : i64 0]
          [ok : bool true]
          (while ok
            (if (< i prefix-len)
              (if (=
                (string.string-ref text (+ start i))
                (string.string-ref prefix i))
                (+= i 1)
                (set! ok false))
              (set! ok false)))
          (= i prefix-len))))))

(define (compiler-backend-string-contains?
  [text : (& text str)]
  [needle : (& needle str)]) : bool
  (let
    [text-len : i64 (string.string-length text)]
    [needle-len : i64 (string.string-length needle)]
    (if (= needle-len 0)
      true
      (let
        [i : i64 0]
        [found : bool false]
        [done : bool false]
        (while (not done)
          (if (<= (+ i needle-len) text-len)
            (if (compiler-backend-string-prefix-at? text needle i)
              (begin
                (set! found true)
                (set! done true))
              (+= i 1))
            (set! done true)))
        found))))

;; True iff `[s,e)` starts with `lit`.
(define (compiler-backend-peephole-prefix-eq?
  [data : (Ptr u8)]
  [s : i64]
  [e : i64]
  [lit : (& lit str)]) : bool
  (let
    [n : i64 (string.string-length lit)]
    (if (> n (- e s))
      false
      (if (= n 0)
        true
        (unsafe
          (let
            [lp : (Ptr u8) (ptr-offset data s)]
            [rp : (Ptr u8) (string-data lit)]
            [mid : i64 (shr n 1)]
            (if (!=
              (ptr-read (ptr-offset lp mid))
              (ptr-read (ptr-offset rp mid)))
              false
              (string.string-bytes-eq lp rp n))))))))

;; First non-space byte of the record's line, or its end.
(define (compiler-backend-cold-line-first
  [data : (Ptr u8)]
  [start : i64]
  [end : i64]) : i64
  (if (and
    ;; The emitter's four-space instruction indent.
    (< (+ start 4) end)
    (=
      (unsafe
        (ptr-read (ptr-cast (ptr-offset data start) : (Ptr u32))))
      538976288)
    (!= (be_state.compiler-backend-peephole-byte-at data (+ start 4)) 32))
    (+ start 4)
    (let
      [i : i64 start]
      (while (and
        (< i end)
        (= (be_state.compiler-backend-peephole-byte-at data i) 32))
        (+= i 1))
      i)))

;; End of the line with trailing spaces removed.
(define (compiler-backend-cold-line-last
  [data : (Ptr u8)]
  [first : i64]
  [end : i64]) : i64
  (let
    [e : i64 end]
    (while (and
      (> e first)
      (= (be_state.compiler-backend-peephole-byte-at data (- e 1)) 32))
      (-= e 1))
    e))