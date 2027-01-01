(import build_run_core as build_run)

;; Single-pass embedded stdlib sysroot builder.
;; Loads, typechecks, and lowers the embedded stdlib ONCE, sharing the exact
;; checked program between `stdlib.tli` extraction and the per-module objects of
;; `libstdlib.a` and its -Os sibling `libstdlib-s.a`.
(import compiler_archive as archive)
(import compiler_object_archive as object)
(import linker_ar_dialect_reader as ar)
(import linker_archive_core as archive_core)
(import linker_coff_unwind_rows as unwind_rows)
(import compiler_ast_types as ast)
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
(import compiler_x64_mir_entry as mir_entry)
(import compiler_x64_mir_helpers as helpers)
(import compiler_x64_mir_object as mir_obj)
(import compiler_x64_mir_print as mir_print)
(import compiler_x64_mir_shrink as mir_shrink)
(import source_text_core as source)
(import stdlib.crypto_sha256 as sha)
(import stdlib.text_buf)
(import stdlib.byte_buf)
(import stdlib.io)
(import stdlib.fs)
(import stdlib.iterator)
(import stdlib.str_cat)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)
(import stdlib.sort)
(import (sort.vec String) as name_sort)
(import (vector.vector extract.TliPartitionMember core) as partition_members)
(import sym_i64_env as sym_env)

(include-str payload-inventory "../../src/compiler_embedded_stdlib_payload.tl")

(define (embedded-paths [debug? : bool]) : ast.AstDeclPathList
  (let
    [out (ast.ast-decl-path-list-new)]
    [cursor : i64 0]
    [prefix : String "\"../stdlib/"]
    [size : i64 (string.string-length (& payload-inventory))]
    (when
      debug?
      (for [path
        (array
          (string.copy (& load.compiler-load-runtime-prelude-path))
          (string.copy (& load.compiler-load-core-macro-prelude-path))
          "stdlib/io.tl"
          "stdlib/debug_unordered.tl"
          "stdlib/thread.tl")]
        (ast.ast-decl-path-list-push-with-owner-id (&mut out) path 0))
      (return out))
    (while (< cursor size)
      (if (string.is-string-prefix-at (& payload-inventory) (& prefix) cursor)
        (let
          [start : i64 (+ cursor (string.string-length (& prefix)))]
          [end : i64
            (string.index-of-byte (& payload-inventory) start (cast 34 : u8))]
          (when
            (< end start)
            (io.panic "invalid embedded stdlib source inventory"))
          (ast.ast-decl-path-list-push-with-owner-id
            (&mut out)
            (str_cat.str-cat
              "stdlib/"
              (string.substring (& payload-inventory) start (- end start)))
            0)
          (set! cursor (+ end 1)))
        (+= cursor 1)))
    (when (= out.len 0) (io.panic "empty embedded stdlib source inventory"))
    out))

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

(define (windows-host-body [body : (& str)]) : String
  (let
    [out (text_buf.empty)]
    [active false]
    [size (string.string-length body)]
    [stack ""]
    [skip ""]
    [at : i64 0]
    (while (< at size)
      (let
        [start at]
        [end (source.line-end body at)]
        [line (string.slice body at (- end at))]
        [n (- end at)]
        (set! at (+ end 1))
        (unless
          (string.eq (& skip) "")
          (unless (string.eq (& skip) (& line)) (continue))
          (set! skip ""))
        (when
          (and
            active
            (or
              (source.starts-with? (& line) "    .globl ")
              (string.eq (& line) "    .data")
              (string.eq (& line) ".L_tl_alloc8:")
              (string.eq (& line) ".L_tl_alloc_atomic_new_arena_entry:")))
          (text_buf.append! out "    .seh_endproc\n")
          (set! active false))
        (when
          (string.eq (& line) "    .data")
          (text_buf.append! out (string.slice body start (- size start)))
          (break))
        (when
          (and (not active) (source.starts-with? (& line) "    push"))
          (let
            [name (str_cat.str-cat ".L_host_frame_" (string.int->string at))]
            (text_buf.append!
              out
              (str_cat.str-cat "    .seh_proc " (& name) "\n" name ":\n")))
          (set! active true)
          (set! stack ""))
        (let
          [row
            (match line
              [(or "tl_arena_current:" "tl_arena_set:" "tl_region_mark:"
                   "tl_region_reset:" "tl_alloc:" "tl_alloc_tail:"
                   "tl_alloc_aligned:" "tl_alloc_zeroed:" "tl_alloc_global:")
                (let
                  [name (string.slice (& line) 0 (- n 1))]
                  (str_cat.str-cat (windows-host-entry (& name)) ".L_" line))]
              ["    call tl_alloc" "    call .L_tl_alloc"]
              ["    jmp tl_alloc" "    jmp .L_tl_alloc"]
              ["    call tl_array_zero" "    call .L_tl_array_zero"]
              ["tl_arena_make:"
                (set! skip "    .globl tl_arena_make_small")
                "tl_arena_make:
    movl $0x4000000, %ecx
    jmp .L_host_make"]
              ["tl_arena_make_small:"
                "tl_arena_make_small:\n    movl $0x1000000, %ecx\n.L_host_make:"]
              ["    movq $0x1000000, %rsi" "    movq %rcx, %rsi"]
              [".L_tl_alloc_atomic_new_arena_entry:"
                (set! skip ".L_tl_alloc_enter_abort:")
                ".L_tl_alloc_atomic_new_arena_entry:
    movl $1, %eax
    jmp .L_host_grow
.L_tl_alloc_new_arena_entry:
    xorl %eax, %eax
    jmp .L_host_grow"]
              [".L_tl_alloc_enter_abort:"
                ".L_tl_alloc_enter_abort:\n    movl $2, %eax\n.L_host_grow:"]
              ["    jmp .L_tl_alloc_abort"
                (if (string.is-string-prefix-at
                  body
                  ".L_tl_alloc_atomic_new_arena:"
                  at)
                  "    cmpl $2, %eax\n    je .L_tl_alloc_abort\n    testl %eax, %eax\n    jz .L_tl_alloc_new_arena"
                  line)]
              ["    sub $80, %rsp"
                (set! stack "80")
                "    subq $80, %rsp\n    .seh_stackalloc 80\n    .seh_endprologue"]
              ["    subq $112, %rsp"
                (set! stack "112")
                "    subq $112, %rsp\n    .seh_stackalloc 112\n    .seh_endprologue"]
              ["    sub $48, %rsp"
                "    subq $48, %rsp\n    .seh_stackalloc 48\n    .seh_endprologue"]
              [(or "    sub $40, %rsp" "    subq $40, %rsp")
                (if active
                  "    subq $40, %rsp\n    .seh_stackalloc 40\n    .seh_endprologue"
                  line)]
              [(or "    push %rbp" "    pushq %rbp" "    pushq %rbx"
                   "    push %rbx" "    push %rsi" "    push %r12"
                   "    push %r13" "    pushq %r13")
                (str_cat.str-cat
                  (& line)
                  "\n    .seh_pushreg "
                  (string.slice (& line) (- n 4) 4))]
              ["    pushq %rcx"
                "    pushq %rcx\n    .seh_stackalloc 8\n    .seh_endprologue"]
              ["    push %r14"
                "    push %r14\n    .seh_pushreg %r14\n    subq $32, %rsp\n    .seh_stackalloc 32\n    .seh_endprologue"]
              [(or "    mov %rbp, %rsp" "    movq %rbp, %rsp")
                (str_cat.str-cat "    addq $" (& stack) ", %rsp")]
              [(or "    sub $32, %rsp" "    add $32, %rsp") ""]
              ["    pop %r14" "    addq $32, %rsp\n    pop %r14"]
              ["    call tl_oom_abort" "    call tl_oom_abort\n    ud2"]
              [_
                (when
                  (or
                    (source.starts-with? (& line) "    push")
                    (and
                      (source.starts-with? (& line) "    sub")
                      (source.ends-with? (& line) ", %rsp")))
                  (io.panic "unexpected hosted runtime stack adjustment"))
                line])]
          (text_buf.append! out (str_cat.str-cat row "\n")))))
    (when
      (or active (not (string.eq (& skip) "")))
      (io.panic "invalid hosted runtime frame"))
    (for [i (iterator.range 1 9)]
      (let
        [name (common.compiler-backend-runtime-fast-alloc-label (* 8 i) true)]
        (text_buf.append! out (str_cat.str-cat "    .globl " (& name) "\n"))
        (text_buf.append! out (windows-host-entry (& name)))))
    (text_buf.render out)))

(define (windows-host-entry [name : (& str)]) : String
  (str_cat.str-cat
    name
    ":\n    leaq .L_"
    name
    "(%rip), %r11\n    jmp .L_tl_host_call\n"))

;; The text of the Windows member: host entries and runtime helpers.
(define (windows-runtime-text
  [features : (& common.CompilerBackendRuntimeFeatures)]) : String
  (let
    [body
      (common.compiler-backend-runtime-sub2
        (windows.compiler-backend-runtime-functions-for-executable
          features
          false)
        "    leaq .L_tl_null_arena(%rip), %rax\n    movq %rax, %gs:0x28\n"
        ""
        "%gs:0x28"
        "%r15")]
    (str_cat.str-cat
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
    pushq %rbx
    .seh_pushreg %rbx
    pushq %rsi
    .seh_pushreg %rsi
    pushq %rdi
    .seh_pushreg %rdi
    subq $80, %rsp
    .seh_stackalloc 80
    .seh_endprologue
    call __p___argc
    movl (%rax), %ebx
    testl %ebx, %ebx
    js .L_tl_host_args_failed
    movq %rbx, __tl_argc(%rip)
    call __p___argv
    movq (%rax), %rdi
    testq %rdi, %rdi
    jnz .L_tl_host_save_args
    call __p___wargv
    movq (%rax), %rsi
    leaq 1(%rbx), %rcx
    movl $8, %edx
    call calloc
    testq %rax, %rax
    jz .L_tl_host_args_failed
    movq %rax, %rdi
.L_tl_host_next_arg:
    subq $1, %rbx
    jc .L_tl_host_save_args
    testq %rsi, %rsi
    jz .L_tl_host_args_failed
    movl $0, 64(%rsp)
.L_tl_host_convert:
    movl $65001, %ecx
    movl $128, %edx
    movq (%rsi,%rbx,8), %r8
    movl $-1, %r9d
    movq (%rdi,%rbx,8), %rax
    movq %rax, 32(%rsp)
    movl 64(%rsp), %eax
    movl %eax, 40(%rsp)
    movq $0, 48(%rsp)
    movq $0, 56(%rsp)
    call WideCharToMultiByte
    testl %eax, %eax
    jz .L_tl_host_args_failed
    cmpl $0, 64(%rsp)
    jne .L_tl_host_next_arg
    movl %eax, 64(%rsp)
    movl %eax, %ecx
    call malloc
    testq %rax, %rax
    jz .L_tl_host_args_failed
    movq %rax, (%rdi,%rbx,8)
    jmp .L_tl_host_convert
.L_tl_host_save_args:
    movq %rdi, __tl_argv(%rip)
    addq $80, %rsp
    popq %rdi
    popq %rsi
    popq %rbx
    ret
.L_tl_host_args_failed:
    movl $134, %ecx
    call ExitProcess
    ud2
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
      (windows-host-body (& body)))))

;; Finalize the registered recipes just as the executable emitter does.
(define (runtime-member
  [backend-target : be_state.CompilerBackendTarget]
  [pass : i64]) : object.Member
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
    [coff? : bool (be_state.compiler-backend-target-coff? backend-target)]
    [sink (mir_obj.mir-data-sink-new coff? false)]
    [text
      (if coff?
        (begin
          (windows.compiler-backend-runtime-emit-data!
            sink
            (& features)
            false
            false)
          (helpers.commit-runtime-helpers!
            sink
            (& features)
            (& (helpers.HelperTarget true true false false))
            false)
          (windows-runtime-text (& features)))
        (begin
          (linux.compiler-backend-runtime-emit-data!
            sink
            (& features)
            true
            true)
          (mir_entry.commit-linux-runtime!
            sink
            (& features)
            false
            false
            true
            "__tl_null_arena")
          (common.compiler-backend-runtime-replace-ref
            (be_data.compiler-backend-runtime-functions-for-target
              backend-target
              features
              false
              (= pass 1)
              true
              true)
            ".L_tl_null_arena"
            "__tl_null_arena")))]
    [unit-out
      (mir_obj.mir-data-sink-finish
        sink
        (text_buf.append (text_buf.empty) text))]
    [code
      (match (mir_print.mir-object-unit-assemble-member-verified
        (& unit-out)
        true
        "")
        [(Ok object) object]
        [(Err reason) (io.panic reason)])]
    (match (object.member
      (build_run.source-tool-archive-member-name "tl_runtime.s" backend-target)
      backend-target
      code
      archive.max-archive-bytes)
      [(Ok member) member]
      [(Err reason) (io.panic reason)])))

(define (text-member
  [target : be_state.CompilerBackendTarget]
  [file : (& str)]
  [text : (& str)]) : object.Member
  (match (build_run.source-tool-assemble-archive-member-text
    target
    (build_run.source-tool-archive-member-name file target)
    file
    text)
    [(Ok member) member]
    [(Err reason) (io.panic reason)]))

;; `tl_stdlib_id` defines `__tl_stdlib_build_<32hex>` from the first 16 bytes
;; of `stdlib.tli`'s `content_sha256` at [80..112]. It is the first member of
;; every archive, so that its symbol is the first in `/` (#12585).
(define (hex-digit [n : i64]) : u8
  (cast
    (if (< n 10)
      (+ 48 n)
      (+ 87 n))
    : u8))

(define (id-member
  [tli-path : (& str)]
  [target : be_state.CompilerBackendTarget]) : object.Member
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
      (if (be_state.compiler-backend-target-coff? target)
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
    (text-member target "tl_stdlib_id.s" (& text))))

;; Write the archive of one PASS: the identity, the modules in slot order and,
;; except for debug, the runtime. A module without an object has the same one
;; in SHARED, the modules of the first pass.
(define (write-archive!
  [path : (& str)]
  [tli-path : (& str)]
  [target : be_state.CompilerBackendTarget]
  [modules : (& partition_members.Vec)]
  [shared : (& partition_members.Vec)]
  [debug? : bool]
  [pass : i64]) : unit
  (let
    [members
      (__tl_make-array
        object.Member
        (+
          modules.len
          (if debug?
            1
            2)))]
    (set! (array-ref members 0) (id-member tli-path target))
    (for [i (iterator.range 0 modules.len)]
      (let
        [module (& (array-ref modules.slots i))]
        [code : object.Object
          (if (string.eq (& module.object.bytes) "")
            (shared-object shared (& module.file))
            (object.clone-object (& module.object)))]
        (match (object.member
          (build_run.source-tool-archive-member-name (& module.file) target)
          target
          code
          archive.max-archive-bytes)
          [(Ok member) (set! (array-ref members (+ i 1)) member)]
          [(Err reason) (io.panic reason)])))
    (unless
      debug?
      (set! (array-ref members (+ modules.len 1)) (runtime-member target pass)))
    ;; The first COFF directory lists each member's exports by name.
    (when
      (be_state.compiler-backend-target-coff? target)
      (for [i (iterator.range 0 (array-length members))]
        (sort-exports! (&mut (array-ref members i).object.exports))))
    (match (build_run.source-tool-write-owned-archive target members path)
      [(Ok) unit]
      [(Err reason) (io.panic reason)])))

(define (sort-exports! [summary : (&mut object.ExportSummary)]) : unit
  (let
    [names (strings.with-capacity summary.symbols.len)]
    (for [i (iterator.range 0 summary.symbols.len)]
      (strings.push-ref!
        (&mut names)
        (string.copy (& (array-ref summary.symbols.slots i).name))))
    (name_sort.sort! (&mut names))
    (for [i (iterator.range 0 names.len)]
      (set!
        (array-ref summary.symbols.slots i)
        (object.Export (strings.get (& names) i "") i)))))

(define (shared-object [modules : (& partition_members.Vec)] [file : (& str)]) : object.Object
  (for [i (iterator.range 0 modules.len)]
    (let
      [module (& (array-ref modules.slots i))]
      (when
        (string.eq (& module.file) file)
        (return (object.clone-object (& module.object))))))
  (io.panic "build-stdlib-sysroot: missing shared module object"))

;; Write `stdlib.tli`, `libstdlib.a` and `libstdlib-s.a` to OUT-DIR, or for
;; debug `stdlib-d.tli` and `libstdlib-d.a`.
(define (build-sysroot!
  [out-dir : (& str)]
  [target-name : (& str)]
  [opt-level : i64]
  [producer-identity : (& str)]
  [debug? : bool]) : unit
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
    [tli-out : String
      (fs.path-join
        out-dir
        (if debug?
          "stdlib-d.tli"
          "stdlib.tli"))]
    [speed-modules (partition_members.new)]
    [paths (embedded-paths debug?)]
    [passes : i64
      (if debug?
        1
        2)]
    [roots : strings.Vec (strings.new)]
    [decls : ast.AstDeclList (ast.ast-decl-list-new)]
    [decl-paths : ast.AstDeclPathList (ast.ast-decl-path-list-new)]
    [seen : sym_env.SymI64Env (sym_env.sym-i64-empty)]
    [_reset-load : unit (api.compiler-typecheck-reset-load-session!)]
    [target-cfgs : sym_env.SymI64Env
      (if windows?
        (target_cfg.compiler-target-enable-windows-cfgs
          (cfg_core.compiler-cfg-empty))
        (target_cfg.compiler-target-enable-linux-cfgs
          (cfg_core.compiler-cfg-empty)))]
    [cfgs
      (if debug?
        (cfg_core.compiler-cfg-enable target-cfgs "compiler-backtrace")
        target-cfgs)]
    (for [index (iterator.range 0 paths.len)]
      (let
        [path (ast.ast-decl-path-list-get (& paths) index "")]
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
    (when
      debug?
      (set!
        paths
        (load.compiler-load-package-reachable-paths
          (& load.compiler-load-runtime-prelude-path)
          (& decl-paths)
          seen)))
    (let
      [sources (__tl_make-array extract.TliSource paths.len)]
      [_
        (for [index (iterator.range 0 paths.len)]
          (let
            [path (ast.ast-decl-path-list-get (& paths) index "")]
            [suffix (load.compiler-load-stdlib-suffix (& path))]
            [module-name : String
              (load.compiler-load-canonical-module-id-from-path (& path))]
            [source : String
              (match (embedded.compiler-embedded-stdlib-lookup
                (string.copy suffix))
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
                (extract.tli-extract-sha256 (byte_buf.str-as-bytes (& source)))))))]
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
            ;; emitting the per-module objects.
            (let
              [pools : ast.AstNodePoolContext (tc.tc-context-pools ctx)]
              [checked-program : ast.AstProgram (tc.tc-context-program ctx)]
              [lower-state : lower.CompilerLowerState
                (lower.compiler-lower-state-new)]
              (lower.compiler-lower-state-set-debug-info! lower-state debug?)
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
                    (for [pass (iterator.range 0 passes)]
                      (match (extract.tli-emit-partitioned-modules!
                        (&mut bundle)
                        (&
                          (if (= pass 0)
                            (string.copy (& tli-out))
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
                        (extract.TliPartitionOutput
                          ""
                          (sha.new)
                          ""
                          (not debug?)
                          (partition_members.new))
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
                            "build-stdlib-sysroot: {} total modules, {} archived, {} skipped (empty), target={}"
                            (array-length bundle.modules)
                            emitted.members.len
                            emitted.skipped-modules
                            target-triple)
                          (with-scratch
                            (write-archive!
                              (&
                                (fs.path-join
                                  out-dir
                                  (cond
                                    [debug? "libstdlib-d.a"]
                                    [(= pass 0) "libstdlib.a"]
                                    [else "libstdlib-s.a"])))
                              (& tli-out)
                              backend-target
                              (& emitted.members)
                              (& speed-modules)
                              debug?
                              pass))
                          (when (= pass 0) (set! speed-modules emitted.members))]))
                    (lower.compiler-lower-arena-state-release!
                      (lower.compiler-lower-state-arenas lower-owner))]))))
          (cfg
            embedded-stdlib-tlci
            (tlci.compiler-embedded-stdlib-tlci-session-close!))]))))

(define (archive-target [name : (& str)]) : be_state.CompilerBackendTarget
  (cond
    [(string.eq name "linux-x86_64") (Linux)]
    [(string.eq name "windows-x86_64") (Windows)]
    [else (io.panic "build-stdlib-sysroot: unsupported archive target")]))

(define (archive-failure [reason : String]) : never
  (io.panic (str_cat.str-cat "build-stdlib-sysroot: " reason)))

(define (read-owned-archive [path : (& str)]) : String
  (let
    [size (fs.file-size path)]
    (unless
      (and (>= size 8) (<= size archive.max-archive-bytes))
      (archive-failure
        (ar.diagnostic path -1 -1 0 "invalid staged archive size")))
    (byte_buf.to-string (io.read-file (string.copy path)))))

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
    [speed-bytes (read-owned-archive path)]
    [size-bytes (read-owned-archive size-path)]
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

;; MSVC's linker refuses a member whose unwind rows do not ascend.
(define (verify-unwind-rows! [path : (& str)]) : unit
  (let
    [bytes (read-owned-archive path)]
    [decoded (decode-staged-archive (Windows) path (& bytes))]
    (for [i (iterator.range 0 (array-length decoded.members))]
      (let
        [m (& (array-ref decoded.members i))]
        [problem (unwind_rows.problem (archive.member-payload (& decoded) m))]
        (unless
          (string.eq (& problem) "")
          (archive-failure
            (str_cat.str-cat
              (string.copy path)
              ": "
              (string.copy (archive.member-name (& decoded) m))
              ": "
              problem)))))))

(define (main) : i64
  (when
    (and (= (io.arg-count) 3) (string.eq (io.arg 1) "--verify-unwind-rows"))
    (verify-unwind-rows! (& (io.arg 2)))
    (return 0))
  (when
    (and (= (io.arg-count) 5) (string.eq (io.arg 1) "--verify-archives"))
    (verify-archives!
      (archive-target (& (io.arg 2)))
      (& (io.arg 3))
      (& (io.arg 4)))
    (return 0))
  (when
    (!= (io.arg-count) 5)
    (io.panic
      "usage: build-stdlib-sysroot <out-dir> <target> <opt-level|debug> <producer-identity>"))
  (let
    [debug? (string.eq (& (io.arg 3)) "debug")]
    [opt-level
      (if debug?
        0
        (parse-opt-level (& (io.arg 3))))]
    [producer-identity : String (io.arg 4)]
    (when
      (= (string.string-length (& producer-identity)) 0)
      (io.panic "build-stdlib-sysroot: producer identity must not be empty"))
    (build-sysroot!
      (& (io.arg 1))
      (& (io.arg 2))
      opt-level
      (& producer-identity)
      debug?))
  0)