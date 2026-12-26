(import build_run_core as build_run)

;; Single-pass embedded stdlib sysroot builder.
;; Loads, typechecks, and lowers the embedded stdlib ONCE, sharing the exact
;; checked program between `stdlib.tli` extraction and per-module `.s` emission
;; for `libstdlib.a` and its -Os sibling `libstdlib-s.a`.
(import compiler_archive as archive)
(import compiler_object_archive as object)
(import linker_ar_dialect_reader as ar)
(import linker_archive_core as archive_core)
(import compiler_ast_types as ast)
(import compiler_backend as backend)
(import compiler_backend_program_data as be_data)
(import compiler_backend_runtime_common as common)
(import compiler_backend_runtime_linux as linux)
(import compiler_backend_runtime_windows as windows)
(import compiler_backend_state as be_state)
(import compiler_cfg_core as cfg_core)
(import compiler_diagnostic as diag)
(import compiler_embedded_stdlib as embedded)
(cfg embedded-stdlib-tlci (import compiler_embedded_stdlib_tlci as tlci))
(import compiler_load as load)
(import compiler_ir_types as ir)
(import compiler_lower as lower)
(import compiler_target_cfg_core as target_cfg)
(import compiler_tli_extract as extract)
(import compiler_tli_types as tli)
(import compiler_typecheck_api as api)
(import compiler_typecheck_core as tc)
(import compiler_x64_mir_shrink as mir_shrink)
(import stdlib.byte_buf)
(import stdlib.io)
(import stdlib.fs)
(import stdlib.iterator)
(import stdlib.str_cat)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)
(import sym_i64_env as sym_env)

(include-str payload-inventory "../../src/compiler_embedded_stdlib_payload.tl")

(define (embedded-paths) : (__tl_dyn-array String)
  (let
    [out : strings.Vec (strings.new)]
    [cursor : i64 0]
    [prefix : String "\"../stdlib/"]
    [size : i64 (string.string-length (& payload-inventory))]
    (while (< cursor size)
      (if (string.is-string-prefix-at (& payload-inventory) (& prefix) cursor)
        (let
          [start : i64 (+ cursor (string.string-length (& prefix)))]
          [end : i64
            (string.index-of-byte (& payload-inventory) start (cast 34 : u8))]
          (when
            (< end start)
            (io.panic "invalid embedded stdlib source inventory"))
          (strings.push-ref!
            (&mut out)
            (string.substring (& payload-inventory) start (- end start)))
          (set! cursor (+ end 1)))
        (+= cursor 1)))
    (let
      [count : i64 (strings.len (& out))]
      [paths : (__tl_dyn-array String) (__tl_make-array String count)]
      (when (<= count 0) (io.panic "empty embedded stdlib source inventory"))
      (for [index (iterator.range 0 count)]
        (set! (array-ref paths index) (strings.get (& out) index "")))
      paths)))

(define (parse-opt-level [text : (& str)]) : i64
  (cond
    [(string.eq text "0") 0]
    [(string.eq text "1") 1]
    [(string.eq text "2") 2]
    [else
      (io.panic
        (str_cat.str-cat
          "build-stdlib-sysroot: unsupported opt-level: "
          (string.copy text)))]))

(define (variant-path [path : (& str)] [pass : i64]) : String
  (str_cat.str-cat
    (string.copy path)
    (if (= pass 0)
      ""
      "-s")))

(define (windows-host-entry [name : (& str)] [body : (& str)]) : String
  (str_cat.str-cat
    name
    ":\n    leaq "
    body
    "(%rip), %r11\n    jmp .L_tl_host_call\n"))

(define (windows-runtime-member
  [features : (& common.CompilerBackendRuntimeFeatures)]) : String
  (let
    [body
      (common.compiler-backend-runtime-sub3
        (windows.compiler-backend-runtime-functions-for-executable
          features
          false
          false)
        (& (windows.compiler-backend-runtime-windows-stack-probe))
        ""
        "    leaq .L_tl_null_arena(%rip), %rax\n    movq %rax, %gs:0x28\n"
        ""
        "%gs:0x28"
        "%r15")]
    [entries
      (array
        "tl_arena_current"
        "tl_arena_set"
        "tl_region_mark"
        "tl_region_reset"
        "tl_region_escape_reset"
        "tl_alloc"
        "tl_alloc_tail"
        "tl_alloc_aligned"
        "tl_alloc_zeroed"
        "tl_alloc_global"
        "tl_array_zero")]
    (for [name (& entries)]
      (let
        [inner (str_cat.str-cat ".L_host_" name)]
        (set!
          body
          (common.compiler-backend-runtime-replace-ref
            body
            (& (str_cat.str-cat "\n" name ":\n"))
            (&
              (str_cat.str-cat
                "\n"
                (windows-host-entry name (& inner))
                inner
                ":\n"))))))
    (for [i (iterator.range 1 9)]
      (let
        [name (common.compiler-backend-runtime-fast-alloc-label (* 8 i) true)]
        (set!
          body
          (str_cat.str-cat
            body
            "    .globl "
            (& name)
            "\n"
            (windows-host-entry (& name) (& (str_cat.str-cat ".L_" name)))))))
    (str_cat.str-cat
      (windows.compiler-backend-runtime-data features false)
      "    .section .CRT$XCB,\"dr\"
    .balign 8
    .quad .L_tl_host_args
    .section .rdata,\"dr\"
    .quad __xc_a
    .data
    .balign 8
.L_tl_host_once:
    .quad 0
.L_tl_host_index:
    .long -1
    .text
    .seh_proc .L_tl_host_args
.L_tl_host_args:
    subq $40, %rsp
    .seh_stackalloc 40
    .seh_endprologue
    call __p___argc
    movl (%rax), %eax
    movq %rax, __tl_argc(%rip)
    call __p___argv
    movq (%rax), %rax
    movq %rax, __tl_argv(%rip)
    addq $40, %rsp
    ret
    .seh_endproc

    .seh_proc .L_tl_host_init
.L_tl_host_init:
    subq $40, %rsp
    .seh_stackalloc 40
    .seh_endprologue
    xorl %ecx, %ecx
    call FlsAlloc
    movl %eax, .L_tl_host_index(%rip)
    cmpl $-1, %eax
    setne %al
    movzbl %al, %eax
    addq $40, %rsp
    ret
    .seh_endproc

    .seh_proc .L_tl_host_call
.L_tl_host_call:
    pushq %r15
    .seh_pushreg %r15
    subq $64, %rsp
    .seh_stackalloc 64
    .seh_endprologue
    movq %rcx, 32(%rsp)
    movq %rdx, 40(%rsp)
    movq %r11, 48(%rsp)
    leaq .L_tl_host_once(%rip), %rcx
    leaq .L_tl_host_init(%rip), %rdx
    xorl %r8d, %r8d
    xorl %r9d, %r9d
    call InitOnceExecuteOnce
    testl %eax, %eax
    jz .L_tl_host_failed
    movl .L_tl_host_index(%rip), %ecx
    call FlsGetValue
    leaq .L_tl_null_arena(%rip), %r15
    testq %rax, %rax
    cmovnzq %rax, %r15
    movq %r15, 56(%rsp)
    movq 32(%rsp), %rcx
    movq 40(%rsp), %rdx
    call *48(%rsp)
    cmpq 56(%rsp), %r15
    je .L_tl_host_return
    movq %rax, 32(%rsp)
    movl .L_tl_host_index(%rip), %ecx
    movq %r15, %rdx
    call FlsSetValue
    testl %eax, %eax
    jz .L_tl_host_failed
    movq 32(%rsp), %rax
.L_tl_host_return:
    addq $64, %rsp
    popq %r15
    ret
.L_tl_host_failed:
    movl $134, %ecx
    call ExitProcess
    ud2
    .seh_endproc

"
      (common.compiler-backend-runtime-sub3
        (common.compiler-backend-runtime-replace-ref
          body
          "call tl_alloc\n"
          "call .L_host_tl_alloc\n")
        "jmp tl_alloc\n"
        "jmp .L_host_tl_alloc\n"
        "call tl_array_zero\n"
        "call .L_host_tl_array_zero\n"
        "jz tl_region_reset\n"
        "jz .L_host_tl_region_reset\n"))))

;; Finalize the registered recipes just as the executable emitter does.
(define (runtime-member!
  [asm-dir : (& str)]
  [manifest-out : (& str)]
  [backend-target : be_state.CompilerBackendTarget]
  [pass : i64]) : unit
  (let
    [features
      (common.CompilerBackendRuntimeFeatures
        true
        true
        true
        false
        false
        false
        false
        false
        63)]
    [path (fs.path-join (& (variant-path asm-dir pass)) "tl_runtime.s")]
    [text
      (if (be_state.compiler-backend-target-coff? backend-target)
        (windows-runtime-member (& features))
        (common.compiler-backend-runtime-replace-ref
          (backend.compiler-backend-whole-text-finish
            (str_cat.str-cat
              (linux.compiler-backend-runtime-data (& features) true true)
              (be_data.compiler-backend-runtime-functions-for-target
                backend-target
                features
                false
                (= pass 1)
                true
                true))
            backend-target)
          ".L_tl_null_arena"
          "__tl_null_arena"))]
    (io.write-file (& path) (byte_buf.str-as-bytes (& text)))
    (io.append-file
      (& (variant-path manifest-out pass))
      (byte_buf.str-as-bytes "tl_runtime.s\n"))))

;; Emit `tl_stdlib_id.s` defining `__tl_stdlib_build_<32hex>` from the first
;; 16 bytes of `stdlib.tli`'s `content_sha256` at [80..112], and prepend it to
;; both manifests so it is the first symbol in `/` (#12585).
(define (hex-digit [n : i64]) : u8
  (cast
    (if (< n 10)
      (+ 48 n)
      (+ 87 n))
    : u8))

(define (id-member!
  [tli-path : (& str)]
  [asm-dir : (& str)]
  [manifest-out : (& str)]
  [windows? : bool]) : unit
  (let
    [sym : String
      (match (io.file-open tli-path (io.OpenMode.OpenRead))
        [(ErrIoFile _)
          (io.panic "build-stdlib-sysroot: cannot open stdlib.tli")]
        [(OkIoFile handle)
          (let
            [res : io.ResultIoRead
              (io.file-read-chunk (& handle) tli.tli-index-digest-offset)]
            (io.file-close handle)
            (match res
              [(ErrIoRead _)
                (io.panic "build-stdlib-sysroot: cannot read stdlib.tli header")]
              [(OkIoRead read)
                (let
                  [hdr : byte_buf.ByteBuf (io.file-read-bytes read)]
                  (when
                    (< hdr.len tli.tli-index-digest-offset)
                    (io.panic
                      "build-stdlib-sysroot: truncated stdlib.tli header"))
                  (let
                    [out : byte_buf.ByteBuf (byte_buf.with-capacity 50)]
                    (set!
                      out
                      (byte_buf.append-bytes
                        out
                        (byte_buf.str-as-bytes "__tl_stdlib_build_")))
                    (for [i (iterator.range 0 16)]
                      (let
                        [byte : i64
                          (cast
                            (array-ref
                              hdr.slots
                              (+ tli.tli-content-digest-offset i))
                            : i64)]
                        (set! out (byte_buf.push out (hex-digit (/ byte 16))))
                        (set! out (byte_buf.push out (hex-digit (% byte 16))))))
                    (byte_buf.to-string out)))]))])]
    [section : String
      (if windows?
        "    .section .rdata,\"dr\"\n"
        "    .section .rodata\n")]
    [text : String
      (str_cat.str-cat
        section
        "    .globl "
        (string.copy (& sym))
        "\n"
        (string.copy (& sym))
        ":\n    .byte 0\n")]
    (for [pass (iterator.range 0 2)]
      (let
        [asm-path : String
          (fs.path-join (& (variant-path asm-dir pass)) "tl_stdlib_id.s")]
        [manifest-path : String (variant-path manifest-out pass)]
        [existing : String
          (byte_buf.to-string (io.read-file (string.copy (& manifest-path))))]
        [updated : String (str_cat.str-cat "tl_stdlib_id.s\n" existing)]
        (io.write-file (& asm-path) (byte_buf.str-as-bytes (& text)))
        (io.write-file (& manifest-path) (byte_buf.str-as-bytes (& updated)))))))

(define (build-sysroot!
  [tli-out : (& str)]
  [asm-dir : (& str)]
  [manifest-out : (& str)]
  [target-name : (& str)]
  [opt-level : i64]
  [producer-identity : (& str)]) : unit
  (let
    [windows? : bool
      (cond
        [(string.eq target-name "linux-x86_64") false]
        [(string.eq target-name "windows-x86_64") true]
        [else
          (io.panic
            (str_cat.str-cat
              "build-stdlib-sysroot: unsupported target: "
              (string.copy target-name)))])]
    [target-triple : String
      (if windows?
        "x86_64-pc-windows-msvc"
        "x86_64-unknown-linux-gnu")]
    [lower-mode : lower.CompilerLowerMode
      (if windows?
        (lower.CompilerLowerMode.WindowsScalar)
        (lower.CompilerLowerMode.LinuxScalar))]
    [backend-target : be_state.CompilerBackendTarget
      (if windows?
        (be_state.CompilerBackendTarget.Windows)
        (be_state.CompilerBackendTarget.Linux))]
    [paths : (__tl_dyn-array String) (embedded-paths)]
    [source-count : i64 (array-length paths)]
    [sources : (__tl_dyn-array extract.TliSource)
      (__tl_make-array extract.TliSource source-count)]
    [roots : strings.Vec (strings.new)]
    [decls : ast.AstDeclList (ast.ast-decl-list-new)]
    [decl-paths : ast.AstDeclPathList (ast.ast-decl-path-list-new)]
    [seen : sym_env.SymI64Env (sym_env.sym-i64-empty)]
    [_reset-load : unit (api.compiler-typecheck-reset-load-session!)]
    [cfgs : sym_env.SymI64Env
      (if windows?
        (target_cfg.compiler-target-enable-windows-cfgs
          (cfg_core.compiler-cfg-empty))
        (target_cfg.compiler-target-enable-linux-cfgs
          (cfg_core.compiler-cfg-empty)))]
    (for [index (iterator.range 0 source-count)]
      (let
        [suffix (& (array-ref paths index))]
        [path : String (str_cat.str-cat "stdlib/" (string.copy suffix))]
        [module-name : String
          (load.compiler-load-canonical-module-id-from-path (& path))]
        [source : String
          (match (embedded.compiler-embedded-stdlib-lookup (string.copy suffix))
            [(CompilerEmbeddedStdlibSomeSource source) source]
            [_
              (io.panic
                (str_cat.str-cat
                  "missing embedded source "
                  (string.copy suffix)))])]
        (set!
          (array-ref sources index)
          (extract.TliSource
            module-name
            (string.copy (& path))
            (extract.tli-extract-sha256 (byte_buf.str-as-bytes (& source)))))
        (match (load.compiler-load-stdlib-prelude-file-with-roots-cfg
          (& path)
          seen
          (& roots)
          cfgs)
          [(Ok loaded loaded-paths _ loaded-seen)
            (set!
              decls
              (load.compiler-load-decl-list-append (& decls) (& loaded)))
            (set!
              decl-paths
              (load.compiler-load-decl-path-list-append
                (& decl-paths)
                (& loaded-paths)))
            (set! seen loaded-seen)]
          [(Err failure)
            (io.panic
              (diag.compiler-diagnostic-render (& (__tl-box-place failure))))])))
    (let
      [request : api.TypecheckRequest
        (api.typecheck-request-serial
          (ast.AstProgram.Program (box decls))
          decl-paths
          roots
          ""
          cfgs
          (tc.tc-prefix-default-cache-scope))]
      [cfg-digest : (Array u8 32)
        (extract.tli-extract-stdlib-cfg-digest request.cfgs)]
      [records : (__tl_dyn-array extract.TliExtractModule)
        (extract.tli-extract-open-modules (& request) (& sources))]
      [job : tc.TcJobState request.job-state]
      [let-facts : tc.TcCheckedLetBindingFactState
        (tc.tc-job-state-checked-let-binding-facts job)]
      [bundle-flags : i64
        (+
          tli.tli-is-stdlib-bundle
          (cfg embedded-stdlib-tlci tli.tli-has-tlci-companion 0))]
      (set! request.retain-global-call-effects true)
      (tc.tc-checked-let-binding-facts-begin! let-facts false)
      (match (extract.tli-typecheck-for-extract-and-lower request)
        [(or (Partial diagnostics _ _ _) (Err diagnostics))
          (tc.tc-global-call-effects-finish! job)
          (tc.tc-checked-let-binding-facts-finish! let-facts)
          (io.panic
            (diag.compiler-diagnostic-render
              (&
                (diag.compiler-diagnostic-list-first
                  (& (__tl-box-place diagnostics))))))]
        [(Ok _ ctx env typed-paths)
          (tc.tc-checked-let-binding-facts-freeze! let-facts)
          (let
            ;; Archive symbols take each module's one recorded source path, the
            ;; spelling a program hydrates from `stdlib.tli` (#11097).
            [checked-paths : ast.AstDeclPathList
              (extract.tli-extract-stdlib-owner-paths ctx (& typed-paths))]
            [all-sources : (__tl_dyn-array extract.TliSource)
              (extract.tli-extract-add-generated-sources
                ctx
                (& checked-paths)
                (& sources)
                true)]
            [all-records : (__tl_dyn-array extract.TliExtractModule)
              (extract.tli-extract-extend-records records (& all-sources))]
            [bundle : tli.TliBundle
              (extract.tli-extract-checked
                ctx
                env
                (& checked-paths)
                (& all-sources)
                all-records
                (& cfg-digest)
                bundle-flags
                (string.copy producer-identity)
                (string.copy (& target-triple)))]
            (tc.tc-global-call-effects-finish! job)
            ;; Lower the EXACT same checked program once with opt-in module
            ;; ownership and per-module startup wrappers, then attach v3
            ;; compact_ir + packed optimizer summaries to `stdlib.tli` before
            ;; emitting partitioned per-module `.s` files.
            (let
              [pools : ast.AstNodePoolContext (tc.tc-context-pools ctx)]
              [checked-program : ast.AstProgram (tc.tc-context-program ctx)]
              [lower-state : lower.CompilerLowerState
                (lower.compiler-lower-state-new)]
              (lower.compiler-lower-state-enable-module-ownership!
                lower-state
                true)
              (unsafe
                (ast.ast-node-pool-context-install! pools))
              (let
                [lower-names : lower.LowerNameEnv
                  (match (& checked-program)
                    [(ast.AstProgram.Program decls-box)
                      (lower.lower-name-env-from-decls-with-state
                        lower-state
                        (& (deref decls-box))
                        (& checked-paths)
                        ""
                        lower.LowerNameEnv.Nil)])]
                (match (lower.lower-compiler-program-checked-with-names-mode
                  lower-state
                  ctx
                  (tc.tc-env-with-cache env)
                  checked-program
                  checked-paths
                  ""
                  lower-names
                  lower-mode)
                  [(Err diag-box)
                    (tc.tc-checked-let-binding-facts-finish! let-facts)
                    (io.panic
                      (diag.compiler-diagnostic-render
                        (& (__tl-box-place diag-box))))]
                  [(Ok whole-program whole-spans lower-owner)
                    (tc.tc-checked-let-binding-facts-finish! let-facts)
                    ;; Emit the archive for `opt-level`, then its -Os sibling
                    ;; from the same program. Only the first pass writes the
                    ;; interface, which no code generation has touched.
                    (for [pass (iterator.range 0 2)]
                      (match (extract.tli-emit-partitioned-modules!
                        (&mut bundle)
                        (&
                          (if (= pass 0)
                            (string.copy tli-out)
                            (string.copy "")))
                        producer-identity
                        (& target-triple)
                        (ir.compiler-ir-clone-program-shell
                          pools
                          (& whole-program))
                        (ir.compiler-source-spans-escape (& whole-spans))
                        lower-owner
                        pools
                        job
                        (& (variant-path asm-dir pass))
                        (& (variant-path manifest-out pass))
                        backend-target
                        (be_state.CompilerBackendMode.Scalar)
                        windows?
                        (if (= pass 0)
                          opt-level
                          3)
                        true
                        false
                        (& (__tl_make-array String 0)))
                        [(Err message) (io.panic message)]
                        [(Ok emitted)
                          (io.println
                            "build-stdlib-sysroot: {} total modules, {} emitted, {} skipped (empty), target={}"
                            (array-length bundle.modules)
                            emitted.emitted-modules
                            emitted.skipped-modules
                            target-triple)]))
                    (lower.compiler-lower-arena-state-release!
                      (lower.compiler-lower-state-arenas lower-owner))]))))
          (cfg
            embedded-stdlib-tlci
            (tlci.compiler-embedded-stdlib-tlci-session-close!))]))
    (id-member! tli-out asm-dir manifest-out windows?)
    (for [pass (iterator.range 0 2)]
      (runtime-member! asm-dir manifest-out backend-target pass))))

(define (archive-target [name : (& str)]) : be_state.CompilerBackendTarget
  (cond
    [(string.eq name "linux-x86_64") (Linux)]
    [(string.eq name "windows-x86_64") (Windows)]
    [else (io.panic "build-stdlib-sysroot: unsupported archive target")]))

(define (archive-member!
  [target : be_state.CompilerBackendTarget]
  [asm-dir : (& str)]
  [file : (& str)]
  [output : (& str)]) : unit
  (let
    [members (__tl_make-array object.Member 1)]
    [name (build_run.source-tool-archive-member-name file target)]
    [path (fs.path-join asm-dir file)]
    (match (build_run.source-tool-assemble-archive-member target name (& path))
      [(Ok member) (set! (array-ref members 0) member)]
      [(Err reason) (io.panic reason)])
    (match (build_run.source-tool-write-owned-archive target members output)
      [(Ok) unit]
      [(Err reason) (io.panic reason)])))

(defstruct CollectionBudget
  (bytes i64)
  (symbols i64)
  (names i64))

(define (archive-failure [reason : String]) : never
  (io.panic (str_cat.str-cat "build-stdlib-sysroot: " reason)))

(define (read-owned-archive [path : (& str)] [limit : i64]) : String
  (let
    [size (fs.file-size path)]
    (unless
      (and (>= size 8) (<= size archive.max-archive-bytes) (<= size limit))
      (archive-failure
        (ar.diagnostic path -1 -1 0 "invalid staged archive size")))
    (byte_buf.to-string (io.read-file (string.copy path)))))

(define (collect-member
  [target : be_state.CompilerBackendTarget]
  [path : (& str)]
  [name : String]
  [budget : (&mut CollectionBudget)]) : object.Member
  (let
    [limits (archive.default-limits)]
    [_ (set! limits.max-index-entries budget.symbols)]
    ;; Include room for four headers, directory counts, one member offset
    ;; and one 256-byte long-name entry in each worker result.
    [bytes
      (read-owned-archive
        path
        (+ budget.bytes (* 8 budget.symbols) (* 2 budget.names) 528))]
    (match (archive.decode
      (& bytes)
      target
      (archive_core.ArchiveIdentity 0 0)
      limits)
      [(DecodeFailed error) (archive-failure (ar.error-message path (& error)))]
      [(Decoded decoded)
        (unless
          (= (array-length decoded.members) 1)
          (archive-failure
            (ar.diagnostic path -1 -1 8 "expected one member per worker result")))
        (let
          [row (& (array-ref decoded.members 0))]
          [member (- (array-length decoded.directory.members) 1)]
          [count (array-length decoded.first)]
          (unless
            (string.eq (& name) (archive.member-name (& decoded) row))
            (archive-failure
              (ar.diagnostic
                path
                member
                -1
                row.name-offset
                "unexpected worker member name")))
          (unless
            (and (<= row.content-size budget.bytes) (<= count budget.symbols))
            (archive-failure
              (ar.diagnostic
                path
                member
                -1
                row.content-offset
                "aggregate archive limit")))
          (let
            [names : i64 0]
            (for [i (iterator.range 0 count)]
              (+= names (array-ref decoded.first i).name-size))
            (when
              (> names budget.names)
              (archive-failure
                (ar.diagnostic
                  path
                  0
                  -1
                  (array-ref decoded.directory.members 0).payload-offset
                  "aggregate archive export name limit")))
            (-= budget.bytes row.content-size)
            (-= budget.symbols count)
            (-= budget.names names))
          (let
            [exports (object.empty-summary)]
            (for [i (iterator.range 0 count)]
              (match (object.record-export!
                (&mut exports)
                (archive.export-name
                  (& decoded)
                  (& (array-ref decoded.first i)))
                i)
                [(Ok) unit]
                [(Err reason)
                  (archive-failure
                    (ar.diagnostic
                      path
                      0
                      i
                      (array-ref decoded.first i).name-offset
                      reason))]))
            (object.Member
              name
              target
              (object.Object
                (string.copy (archive.member-payload (& decoded) row))
                exports))))])))

(define (archive-modules!
  [target : be_state.CompilerBackendTarget]
  [parts : (& str)]
  [manifest : String]
  [archive-path : (& str)]) : unit
  (let
    [manifest-size (fs.file-size (& manifest))]
    (unless
      (and
        (> manifest-size 0)
        (<= manifest-size (* archive.max-archive-members 256)))
      (io.panic "build-stdlib-sysroot: invalid module manifest size"))
    (let
      [text (byte_buf.to-string (io.read-file manifest))]
      [size (string.string-length (& text))]
      [count : i64 0]
      (for [i (iterator.range 0 size)]
        (when (= (string.string-ref (& text) i) '\n') (+= count 1)))
      (unless
        (and (> count 0) (<= count archive.max-archive-members))
        (io.panic "build-stdlib-sysroot: invalid module count"))
      (let
        [members (__tl_make-array object.Member count)]
        [budget
          (CollectionBudget
            archive.max-archive-bytes
            object.max-symbols
            object.max-name-bytes)]
        [start : i64 0]
        [row : i64 0]
        (for [i (iterator.range 0 size)]
          (when
            (= (string.string-ref (& text) i) '\n')
            (unless
              (and (> i start) (<= (- i start) 255))
              (io.panic "build-stdlib-sysroot: invalid module manifest row"))
            (let
              [file (string.substring-view (& text) start (- i start))]
              [part (fs.path-join parts file)]
              [name (build_run.source-tool-archive-member-name file target)]
              (set!
                (array-ref members row)
                (with-scratch
                  (collect-member target (& part) name (&mut budget)))))
            (set! start (+ i 1))
            (+= row 1)))
        (unless
          (= start size)
          (io.panic "build-stdlib-sysroot: unterminated module manifest"))
        (match (build_run.source-tool-write-owned-archive
          target
          members
          archive-path)
          [(Ok) unit]
          [(Err message) (io.panic message)])))))

(define (decode-staged-archive
  [target : be_state.CompilerBackendTarget]
  [path : (& str)]
  [bytes : (& input str)]) : (archive.DecodedArchive input)
  (match (archive.decode
    bytes
    target
    (archive_core.ArchiveIdentity 0 0)
    (archive.default-limits))
    [(Decoded decoded)
      (when
        (= (array-length decoded.members) 0)
        (archive-failure (ar.diagnostic path -1 -1 8 "empty staged archive")))
      decoded]
    [(DecodeFailed error) (archive-failure (ar.error-message path (& error)))]))

;; Both archives serve one `stdlib.tli`, so they hold the same modules. Their
;; crypto members must be the same object: `-Os` never changes that code.
(define (verify-archives!
  [target : be_state.CompilerBackendTarget]
  [path : (& str)]
  [size-path : (& str)]) : unit
  (let
    [speed-bytes (read-owned-archive path archive.max-archive-bytes)]
    [size-bytes (read-owned-archive size-path archive.max-archive-bytes)]
    [speed (decode-staged-archive target path (& speed-bytes))]
    [size (decode-staged-archive target size-path (& size-bytes))]
    [count (array-length speed.members)]
    [shared : i64 0]
    [expected-id-member : String
      (match target
        [(Linux) "tl_stdlib_id.o"]
        [(Windows) "tl_stdlib_id.obj"])]
    (unless
      (= count (array-length size.members))
      (archive-failure "staged archives differ in their modules"))
    (unless
      (and
        (string.eq
          (& expected-id-member)
          (archive.member-name (& speed) (& (array-ref speed.members 0))))
        (string.eq
          (& expected-id-member)
          (archive.member-name (& size) (& (array-ref size.members 0))))
        (> (array-length speed.first) 0)
        (> (array-length size.first) 0))
      (archive-failure "staged archives missing tl_stdlib_id first member"))
    (let
      [speed-id (archive.export-name (& speed) (& (array-ref speed.first 0)))]
      [size-id (archive.export-name (& size) (& (array-ref size.first 0)))]
      (unless
        (and
          (= (string.string-length speed-id) 50)
          (string.is-string-prefix-at speed-id "__tl_stdlib_build_" 0)
          (string.eq speed-id size-id))
        (archive-failure
          "staged archives carry invalid or mismatched id symbol")))
    (for [i (iterator.range 0 count)]
      (let
        [a (& (array-ref speed.members i))]
        [b (& (array-ref size.members i))]
        [name (archive.member-name (& speed) a)]
        (unless
          (string.eq name (archive.member-name (& size) b))
          (archive-failure "staged archives differ in their modules"))
        ;; A member is named `<slot>-<module>`.
        (when
          (mir_shrink.crypto-symbol?
            (&
              (str_cat.str-cat
                "_tl_"
                (string.substring name 4 (- (string.string-length name) 4)))))
          (+= shared 1)
          (unless
            (string.eq
              (archive.member-payload (& speed) a)
              (archive.member-payload (& size) b))
            (archive-failure
              (str_cat.str-cat
                "crypto member differs between archives: "
                (string.copy name)))))))
    (io.println
      "build-stdlib-sysroot: {} modules, {} identical crypto members"
      count
      shared)
    (when (= shared 0) (archive-failure "no crypto member in the archives"))))

(define (main) : i64
  (let
    [command
      (if (> (io.arg-count) 1)
        (io.arg 1)
        "")]
    (cond
      [(and (= (io.arg-count) 6) (string.eq (& command) "--member"))
        (archive-member!
          (archive-target (& (io.arg 2)))
          (& (io.arg 3))
          (& (io.arg 4))
          (& (io.arg 5)))
        (return 0)]
      [(and (= (io.arg-count) 6) (string.eq (& command) "--archive"))
        (archive-modules!
          (archive-target (& (io.arg 2)))
          (& (io.arg 3))
          (io.arg 4)
          (& (io.arg 5)))
        (return 0)]
      [(and (= (io.arg-count) 5) (string.eq (& command) "--verify-archives"))
        (verify-archives!
          (archive-target (& (io.arg 2)))
          (& (io.arg 3))
          (& (io.arg 4)))
        (return 0)]
      [else unit]))
  (when
    (!= (io.arg-count) 7)
    (io.panic
      "usage: build-stdlib-sysroot <tli-out> <asm-dir> <manifest-out> <target> <opt-level> <producer-identity>"))
  (let
    [tli-out : String (io.arg 1)]
    [asm-dir : String (io.arg 2)]
    [manifest-out : String (io.arg 3)]
    [target-name : String (io.arg 4)]
    [opt-level : i64 (parse-opt-level (& (io.arg 5)))]
    [producer-identity : String (io.arg 6)]
    (when
      (= (string.string-length (& producer-identity)) 0)
      (io.panic "build-stdlib-sysroot: producer identity must not be empty"))
    (build-sysroot!
      (& tli-out)
      (& asm-dir)
      (& manifest-out)
      (& target-name)
      opt-level
      (& producer-identity)))
  0)