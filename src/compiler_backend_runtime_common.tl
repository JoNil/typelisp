;; compiler_backend_runtime_common.tl - Target-neutral backend runtime recipes.
(import stdlib.string)
(import compiler_str_cat as str_cat)
(import compiler_x64_mir_object as mir_obj)

(defstruct CompilerBackendRuntimeFeatures
  (alloc bool)
  (region-mark bool)
  (region-reset bool)
  (arena-debug bool)
  (profile bool)
  (tlci-macro-entry bool)
  (startup-profile bool)
  (backtrace bool)
  (leaf-mask i64))

;; Only this complete recipe is available as a sysroot member. In
;; particular, the quarantine leaf (64) is a per-program variant.
(define (compiler-backend-runtime-default?
  [f : (& CompilerBackendRuntimeFeatures)]) : bool
  (and
    f.alloc
    f.region-mark
    f.region-reset
    (not
      (or
        f.arena-debug
        f.profile
        f.tlci-macro-entry
        f.startup-profile
        f.backtrace))
    (= f.leaf-mask 63)))

(define (compiler-backend-runtime-features-leaf?
  [features : (& features CompilerBackendRuntimeFeatures)]
  [bit : i64]) : bool
  (!= (bit-and features.leaf-mask bit) 0))

(define (compiler-backend-runtime-fast-alloc-label
  [size : i64]
  [public? : bool]) : String
  (str_cat.str-cat
    (if public?
      "tl_alloc"
      ".L_tl_alloc")
    (string.int->string size)))

;; Arena-debug instrumentation exists only in compiler-arena-debug (and test)
;; builds; elsewhere the runtime text is the plain one whatever the program
;; asked for.
(define (compiler-backend-runtime-arena-debug-text? [_arena-debug : bool]) : bool
  (cfg (any compiler-arena-debug test) _arena-debug false))

;; Runtime data is leading data of the object unit: it is laid out ahead of the
;; runtime's text.
(define (compiler-backend-runtime-end-data!
  [sink : mir_obj.MirDataSinkHandle]
  [section : mir_obj.MirSectionSpec]
  [start : i64]) : unit
  (mir_obj.mir-data-sink-end-unit! sink (& section) -1 start))

(define (compiler-backend-runtime-global-label!
  [sink : mir_obj.MirDataSinkHandle]
  [name : (& str)]) : unit
  (mir_obj.mir-data-sink-push-global! sink name)
  (mir_obj.mir-data-sink-push-label! sink name))

;; A COFF runtime keeps its constants in a section of this name.
(define (compiler-backend-runtime-rodata-section
  [sink : mir_obj.MirDataSinkHandle]) : mir_obj.MirSectionSpec
  (if (mir_obj.mir-data-sink-coff? sink)
    (Named ".rodata" 1 1 "")
    (Rodata)))

;; An aligned cell of SIZE zero bytes.
(define (compiler-backend-runtime-emit-bss!
  [sink : mir_obj.MirDataSinkHandle]
  [name : (& str)]
  [size : i64]) : unit
  (let
    [start : i64 (mir_obj.mir-data-sink-begin-unit sink)]
    (mir_obj.mir-data-sink-push-align! sink 8)
    (mir_obj.mir-data-sink-push-label! sink name)
    (mir_obj.mir-data-sink-push-zero! sink size)
    (compiler-backend-runtime-end-data! sink (Bss) start)))

(define (compiler-backend-runtime-emit-message!
  [sink : mir_obj.MirDataSinkHandle]
  [name : (& str)]
  [text : (& str)]) : unit
  (let
    [start : i64 (mir_obj.mir-data-sink-begin-unit sink)]
    [raw : i64 (mir_obj.mir-data-sink-append-raw-str! sink text)]
    (mir_obj.mir-data-sink-push-label! sink name)
    (mir_obj.mir-data-sink-push-bytes! sink raw (string.string-length text))
    (compiler-backend-runtime-end-data!
      sink
      (compiler-backend-runtime-rodata-section sink)
      start)))

;; The quarantine leaf (64) starts a program with poisoning on.
(define (compiler-backend-runtime-emit-poison-data!
  [sink : mir_obj.MirDataSinkHandle]
  [features : (& CompilerBackendRuntimeFeatures)]) : unit
  (if (compiler-backend-runtime-features-leaf? features 64)
    (let
      [start : i64 (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-align! sink 8)
      (mir_obj.mir-data-sink-push-label! sink ".L_tl_arena_poison_enabled")
      (mir_obj.mir-data-sink-push-word-const! sink 1 8)
      (compiler-backend-runtime-end-data! sink (Data) start))
    (compiler-backend-runtime-emit-bss! sink ".L_tl_arena_poison_enabled" 8))
  (compiler-backend-runtime-emit-bss! sink ".L_tl_arena_spare" 8)
  (when
    (compiler-backend-runtime-arena-debug-text? features.arena-debug)
    (compiler-backend-runtime-emit-bss! sink ".L_tl_arena_debug_roots" 32768)))

;; The process keeps one destroyed arena mapped in `.L_tl_arena_spare` for the
;; next `tl_arena_make`. Only an arena of one segment that never outgrew its
;; first `limit` usable bytes is kept, and no shared, rewound, protected or
;; poisoned one: the bytes up to the cursor are then all it ever wrote. They
;; are cleared here, so a spare reads like a fresh mapping except for its end
;; word, and a stale handle to it still faults: its root and segment words are
;; 0. A stale raw pointer doesn't: until the next make it reads 0, and a write
;; through it leaves a dirty byte in memory that the next owner takes for zero.
;; Only `unsafe` code can do that. The slot is swapped atomically, so any thread
;; may fill or take it. `seg` becomes 0 when the slot takes the segment, or a
;; spare another thread stored meanwhile, which is released: its end word (8)
;; gives the length to unmap.
(define (compiler-backend-runtime-arena-keep-spare
  [seg : (& str)]
  [limit : (& str)]
  [loop : (& str)]) : String
  (compiler-backend-runtime-sub2
    (compiler-backend-runtime-replace-ref
      "    cmpq SEG, 56(SEG)
    jne LOOP_release
    movq 48(SEG), %rax
    orq %r12, %rax
    orq .L_tl_arena_poison_enabled(%rip), %rax
    orq .L_tl_arena_spare(%rip), %rax
    jnz LOOP_release
    movq 24(SEG), %rcx
    subq SEG, %rcx
    cmpq $LIMIT, %rcx
    jne LOOP_release
    movq 8(SEG), %rdx
    movq 16(SEG), %rcx
    subq SEG, %rcx
    addq $7, %rcx
    shrq $3, %rcx
    movq %rdi, %r9
    movq SEG, %rdi
    rep stosq
    movq %r9, %rdi
    movq %rdx, 8(SEG)
    xchgq SEG, .L_tl_arena_spare(%rip)
    testq SEG, SEG
    jz LOOP
LOOP_release:
"
      "LIMIT"
      limit)
    "SEG"
    seg
    "LOOP"
    loop))

;; Replace every OLD in TEXT; NEW must not contain OLD.
(define (compiler-backend-runtime-replace-ref
  [text : String]
  [old : (& str)]
  [new : (& str)]) : String
  ;; One left-to-right pass over `text`: no replacement value spells a
  ;; placeholder, so this is the fixpoint of replacing the first occurrence.
  (let
    [limit : i64 (string.string-length (& text))]
    [old-len : i64 (string.string-length old)]
    [first : u8 (cast (string.string-ref old 0) : u8)]
    [out : String ""]
    [run-start : i64 0]
    [at : i64 (string.index-of-byte (& text) 0 first)]
    (while (>= at 0)
      (if (string.is-string-prefix-at (& text) old at)
        (begin
          (set!
            out
            (str_cat.str-cat
              out
              (string.substring (& text) run-start (- at run-start))
              new))
          (set! run-start (+ at old-len))
          (set! at (string.index-of-byte (& text) run-start first)))
        (set! at (string.index-of-byte (& text) (+ at 1) first))))
    (if (= run-start 0)
      text
      (str_cat.str-cat
        out
        (string.substring (& text) run-start (- limit run-start))))))

(define (compiler-backend-runtime-replace-all
  [text : String]
  [old : String]
  [new : String]) : String
  (compiler-backend-runtime-replace-ref text (& old) (& new)))

(define (compiler-backend-runtime-sub2
  [text : String]
  [k1 : (& str)]
  [v1 : (& str)]
  [k2 : (& str)]
  [v2 : (& str)]) : String
  (compiler-backend-runtime-replace-ref
    (compiler-backend-runtime-replace-ref text k1 v1)
    k2
    v2))

(define (compiler-backend-runtime-sub3
  [text : String]
  [k1 : (& str)]
  [v1 : (& str)]
  [k2 : (& str)]
  [v2 : (& str)]
  [k3 : (& str)]
  [v3 : (& str)]) : String
  (compiler-backend-runtime-replace-ref
    (compiler-backend-runtime-sub2 text k1 v1 k2 v2)
    k3
    v3))

;; SSE2 and these scratch registers are volatile on both x86-64 ABIs. Every
;; vector load has at least 16 bytes remaining; the byte tail reads only the
;; caller's range, including at a page boundary. pmovmskb orders bits by byte
;; address, so bsf selects the first match even for NUL and high-bit bytes.
(define (compiler-backend-runtime-memchr-body
  [data : String]
  [count : String]
  [byte : String]) : String
  (compiler-backend-runtime-replace-all
    (compiler-backend-runtime-replace-all
      (compiler-backend-runtime-replace-all
        "tl_memchr:
    testq COUNT, COUNT
    jle .Ltl_memchr_not_found
    xorq %rax, %rax
    cmpq $16, COUNT
    jl .Ltl_memchr_loop
    movzbl BYTE, %r9d
    movd %r9d, %xmm0
    punpcklbw %xmm0, %xmm0
    punpcklwd %xmm0, %xmm0
    pshufd $0, %xmm0, %xmm0
    movq COUNT, %r10
.Ltl_memchr_wide:
    movdqu (DATA,%rax), %xmm1
    pcmpeqb %xmm0, %xmm1
    pmovmskb %xmm1, %r9d
    testl %r9d, %r9d
    jne .Ltl_memchr_wide_found
    addq $16, %rax
    subq $16, %r10
    cmpq $16, %r10
    jae .Ltl_memchr_wide
    testq %r10, %r10
    je .Ltl_memchr_not_found
.Ltl_memchr_loop:
    cmpb BYTE, (DATA,%rax)
    je .Ltl_memchr_found
    incq %rax
    cmpq COUNT, %rax
    jl .Ltl_memchr_loop
.Ltl_memchr_not_found:
    movq $-1, %rax
.Ltl_memchr_found:
    ret
.Ltl_memchr_wide_found:
    bsfl %r9d, %r9d
    addq %r9, %rax
    ret
"
        "DATA"
        data)
      "COUNT"
      count)
    "BYTE"
    byte))

;; The arena-debug root registry and its checked entry points for one target:
;; ARG is the first argument register, IDX the slot index, and SUFFIX tells the
;; target's local labels apart. The ELF leaf closes each symbol's extent and
;; jumps to the aborts; Win64 calls them from a shadow-space frame.
(define (compiler-backend-runtime-arena-debug-functions
  [arg : String]
  [idx : String]
  [suffix : String]
  [elf : bool]) : String
  (compiler-backend-runtime-replace-all
    (compiler-backend-runtime-replace-all
      (compiler-backend-runtime-replace-all
        (str_cat.str-cat
          ".L_tl_arena_debug_register_root:
    leaq .L_tl_arena_debug_roots(%rip), %r8
    xorq %idx, %idx
.L_tl_arena_debug_register_root_SFX_loop:
    cmpq $4096, %idx
    jae .L_tl_arena_debug_protect_SFX_invalid
    xorq %rax, %rax
    lock cmpxchgq %arg, (%r8,%idx,8)
    je .L_tl_arena_debug_register_root_SFX_done
    cmpq %arg, %rax
    je .L_tl_arena_debug_register_root_SFX_done
    incq %idx
    jmp .L_tl_arena_debug_register_root_SFX_loop
.L_tl_arena_debug_register_root_SFX_done:
    movq %arg, %rax
    ret

.L_tl_arena_debug_unregister_root:
    leaq .L_tl_arena_debug_roots(%rip), %r8
    xorq %idx, %idx
.L_tl_arena_debug_unregister_root_SFX_loop:
    cmpq $4096, %idx
    jae .L_tl_arena_debug_unregister_root_SFX_done
    movq (%r8,%idx,8), %rax
    cmpq %arg, %rax
    jne .L_tl_arena_debug_unregister_root_SFX_next
    xorq %r9, %r9
    lock cmpxchgq %r9, (%r8,%idx,8)
    jne .L_tl_arena_debug_unregister_root_SFX_loop
    ret
.L_tl_arena_debug_unregister_root_SFX_next:
    incq %idx
    jmp .L_tl_arena_debug_unregister_root_SFX_loop
.L_tl_arena_debug_unregister_root_SFX_done:
    ret

    .globl tl_arena_debug_protect_never_reset
"
          (if elf
            "    .type tl_arena_debug_protect_never_reset,@function\n"
            "")
          "tl_arena_debug_protect_never_reset:
    testq %arg, %arg
    jz .L_tl_arena_debug_protect_SFX_invalid
    leaq .L_tl_arena_debug_roots(%rip), %r8
    xorq %idx, %idx
.L_tl_arena_debug_protect_SFX_find:
    cmpq $4096, %idx
    jae .L_tl_arena_debug_protect_SFX_invalid
    cmpq %arg, (%r8,%idx,8)
    je .L_tl_arena_debug_protect_SFX_found
    incq %idx
    jmp .L_tl_arena_debug_protect_SFX_find
.L_tl_arena_debug_protect_SFX_found:
    cmpq %arg, 40(%arg)
    jne .L_tl_arena_debug_protect_SFX_invalid
    testq $1, 48(%arg)
    jnz .L_tl_arena_debug_protect_SFX_invalid
    orq $8, 48(%arg)
    ret
.L_tl_arena_debug_protect_SFX_invalid:
"
          (if elf
            "    jmp tl_arena_debug_protect_abort
    .size tl_arena_debug_protect_never_reset, . - tl_arena_debug_protect_never_reset
"
            "    subq $40, %rsp
    call tl_arena_debug_protect_abort
")
          "
    .globl tl_arena_debug_retire_protected
tl_arena_debug_retire_protected:
    testq %arg, %arg
    jz .L_tl_arena_debug_protect_SFX_invalid
    leaq .L_tl_arena_debug_roots(%rip), %r8
    xorq %idx, %idx
.L_tl_arena_debug_retire_SFX_find:
    cmpq $4096, %idx
    jae .L_tl_arena_debug_protect_SFX_invalid
    cmpq %arg, (%r8,%idx,8)
    je .L_tl_arena_debug_retire_SFX_found
    incq %idx
    jmp .L_tl_arena_debug_retire_SFX_find
.L_tl_arena_debug_retire_SFX_found:
    cmpq %arg, 40(%arg)
    jne .L_tl_arena_debug_protect_SFX_invalid
    testq $8, 48(%arg)
    jz .L_tl_arena_debug_protect_SFX_invalid
    andq $-9, 48(%arg)
    jmp tl_arena_destroy

    .globl tl_arena_debug_assert_pool_install
"
          (if elf
            "    .type tl_arena_debug_assert_pool_install,@function\n"
            "")
          "tl_arena_debug_assert_pool_install:
    testq %arg, %arg
    jz .L_tl_arena_debug_pool_install_SFX_done
    movq 40(%arg), %rax
    testq $8, 48(%rax)
"
          (if elf
            "    jnz tl_arena_debug_pool_install_abort\n"
            "    jnz .L_tl_arena_debug_pool_install_SFX_abort\n")
          ".L_tl_arena_debug_pool_install_SFX_done:
    ret
"
          (if elf
            "    .size tl_arena_debug_assert_pool_install, . - tl_arena_debug_assert_pool_install
"
            ".L_tl_arena_debug_pool_install_SFX_abort:
    subq $40, %rsp
    call tl_arena_debug_pool_install_abort
")
          "\n")
        "%arg"
        arg)
      "%idx"
      idx)
    "_SFX"
    suffix))

(define (compiler-backend-runtime-emit-entry-data!
  [sink : mir_obj.MirDataSinkHandle]) : unit
  (let
    [start : i64 (mir_obj.mir-data-sink-begin-unit sink)]
    (mir_obj.mir-data-sink-push-align! sink 8)
    (for [name (array "_tl_argc" "_tl_argv" "_tl_envp")]
      (compiler-backend-runtime-global-label!
        sink
        (& (str_cat.str-cat "_" name)))
      (mir_obj.mir-data-sink-push-label! sink (& (str_cat.str-cat ".L" name)))
      (mir_obj.mir-data-sink-push-word-const! sink 0 8))
    (compiler-backend-runtime-end-data! sink (Data) start)))

;; The private root uses the ordinary arena header, with a separate static
;; buffer. Its Windows committed bound equals capacity: exhaustion grows a new
;; segment rather than trying to commit image storage. Linux ignores that word.
(define (compiler-backend-runtime-emit-global-data!
  [sink : mir_obj.MirDataSinkHandle]
  [features : (& features CompilerBackendRuntimeFeatures)]
  [member? : bool]) : unit
  (when
    (and features.alloc (compiler-backend-runtime-features-leaf? features 32))
    (let
      [start : i64 (mir_obj.mir-data-sink-begin-unit sink)]
      [arena : String ".L_tl_global_aggregate_arena"]
      [storage : String ".L_tl_global_aggregate_storage"]
      [end : String ".L_tl_global_aggregate_storage_end"]
      (mir_obj.mir-data-sink-push-align! sink 8)
      (when
        member?
        (compiler-backend-runtime-global-label!
          sink
          "__tl_global_aggregate_arena"))
      (mir_obj.mir-data-sink-push-label! sink (& arena))
      (mir_obj.mir-data-sink-push-word-const! sink 0 8)
      (mir_obj.mir-data-sink-push-word-symbol! sink (& end) 0 8)
      (mir_obj.mir-data-sink-push-word-symbol! sink (& storage) 0 8)
      (mir_obj.mir-data-sink-push-word-const! sink -1 8)
      (mir_obj.mir-data-sink-push-word-const! sink 0 8)
      (mir_obj.mir-data-sink-push-word-symbol! sink (& arena) 0 8)
      (mir_obj.mir-data-sink-push-word-const! sink 1 8)
      (mir_obj.mir-data-sink-push-word-symbol! sink (& arena) 0 8)
      (mir_obj.mir-data-sink-push-word-symbol! sink (& end) 0 8)
      (compiler-backend-runtime-end-data! sink (Data) start)
      (let
        [bss : i64 (mir_obj.mir-data-sink-begin-unit sink)]
        (mir_obj.mir-data-sink-push-align! sink 4096)
        (mir_obj.mir-data-sink-push-label! sink (& storage))
        (mir_obj.mir-data-sink-push-zero! sink 4096)
        (mir_obj.mir-data-sink-push-label! sink (& end))
        (compiler-backend-runtime-end-data! sink (Bss) bss)))))

(define (compiler-backend-runtime-emit-common-data!
  [sink : mir_obj.MirDataSinkHandle]
  [features : (& features CompilerBackendRuntimeFeatures)]
  [member? : bool]) : unit
  (compiler-backend-runtime-emit-global-data! sink features member?)
  (when
    features.startup-profile
    (compiler-backend-runtime-emit-bss!
      sink
      ".L_tl_startup_profile_process_entry_tick"
      8)
    (compiler-backend-runtime-emit-bss!
      sink
      ".L_tl_startup_profile_timespec"
      16))
  (when
    features.region-reset
    (compiler-backend-runtime-emit-message!
      sink
      ".L_tl_region_reset_msg"
      "tl: invalid region mark\n"))
  (unless member? (compiler-backend-runtime-emit-entry-data! sink)))

;; Implicit global storage must survive the caller's temporary arena. The
;; private atomic root starts with one static page and reuses ordinary arena
;; growth after that page fills. Its root and segments are never exposed or
;; reset. Only shallow containers use it; payload lifetimes are unchanged.
(define (compiler-backend-runtime-global-alloc-functions
  [save-current : String]
  [select-global : String]
  [restore-current : String]
  [elf? : bool]) : String
  (str_cat.str-cat
    (if elf?
      "    .type tl_alloc_global,@function\n"
      "")
    "    .globl tl_alloc_global
tl_alloc_global:
    pushq %rbx
    pushq %r13
    subq $40, %rsp
"
    save-current
    "    leaq .L_tl_global_aggregate_arena(%rip), %rbx\n"
    select-global
    "    call tl_alloc\n"
    restore-current
    "    addq $40, %rsp
    popq %r13
    popq %rbx
    ret
"
    (if elf?
      "    .size tl_alloc_global, . - tl_alloc_global\n\n"
      "\n")))

(define (compiler-backend-runtime-startup-profile-functions
  [startup-profile : bool]) : String
  (if startup-profile
    "    .text
    .globl tl_startup_profile_process_entry_tick
tl_startup_profile_process_entry_tick:
    movq .L_tl_startup_profile_process_entry_tick(%rip), %rax
    ret

"
    ""))

(define (compiler-backend-runtime-win-profile-load
  [ptr : (& str)]
  [done : (& str)]) : String
  (let
    [ptr32 : String
      (cond
        [(string.eq ptr "%rcx") "%ecx"]
        [(string.eq ptr "%r8") "%r8d"]
        [(string.eq ptr "%r10") "%r10d"]
        [else "%r11d"])]
    (compiler-backend-runtime-sub3
      "    movl tl_profile_tls_offset(%rip), P32
    testl P32, P32
    jz DONE
    movq %gs:(PTR), PTR
    testq PTR, PTR
    jz DONE
"
      "P32"
      (& ptr32)
      "PTR"
      ptr
      "DONE"
      done)))

(define (compiler-backend-runtime-profile-slot
  [win-ptr : (& str)]
  [linux-sym : (& str)]
  [offset : (& str)]) : String
  (if (> (string.string-length win-ptr) 0)
    (str_cat.str-cat offset "(" win-ptr ")")
    (str_cat.str-cat "%fs:" linux-sym "@tpoff")))

(define (compiler-backend-runtime-profile-alloc-account
  [size-reg : (& size-reg str)]
  [done-label : String]
  [profile : bool]
  [win-ptr : (& str)]) : String
  (compiler-backend-runtime-profile-aligned-alloc-account
    (string.copy size-reg)
    (string.copy size-reg)
    done-label
    profile
    "%r10"
    win-ptr))

;; Explicitly aligned allocation separates the logical payload charge from the
;; physical arena claim.  `total` counts the rounded payload once; `live` and
;; `peak` include the padding consumed between the old cursor and aligned end.
;; Reserved/committed mapping capacity is intentionally not profiled.
(define (compiler-backend-runtime-profile-aligned-alloc-account
  [payload-reg : String]
  [claim-reg : String]
  [done-label : String]
  [profile : bool]
  [scratch-reg : String]
  [win-ptr : (& str)]) : String
  (if profile
    (let
      [total
        (compiler-backend-runtime-profile-slot
          win-ptr
          "tl_profile_alloc_total_bytes"
          "0")]
      [live
        (compiler-backend-runtime-profile-slot
          win-ptr
          "tl_profile_alloc_live_bytes"
          "8")]
      [peak
        (compiler-backend-runtime-profile-slot
          win-ptr
          "tl_profile_alloc_peak_bytes"
          "16")]
      (str_cat.str-cat
        (if (> (string.string-length win-ptr) 0)
          (compiler-backend-runtime-win-profile-load win-ptr (& done-label))
          "")
        (compiler-backend-runtime-sub3
          (compiler-backend-runtime-sub3
            (compiler-backend-runtime-replace-ref
              "    addq PAY, TOT\n    addq CLM, LIV\n    movq LIV, SCR\n    cmpq PK, SCR\n    jbe DONE\n    movq SCR, PK\nDONE:\n"
              "DONE"
              (& done-label))
            "PAY"
            (& payload-reg)
            "CLM"
            (& claim-reg)
            "SCR"
            (& scratch-reg))
          "TOT"
          (& total)
          "LIV"
          (& live)
          "PK"
          (& peak))))
    ""))

(define (compiler-backend-runtime-profile-live-delta
  [arena-reg : String]
  [sub-op : String]
  [used-reg : String]
  [profile : bool]
  [win-ptr : (& str)]
  [done-label : (& str)]) : String
  (if profile
    (let
      [win? : bool (> (string.string-length win-ptr) 0)]
      [live
        (compiler-backend-runtime-profile-slot
          win-ptr
          "tl_profile_alloc_live_bytes"
          "8")]
      (str_cat.str-cat
        (if win?
          (compiler-backend-runtime-win-profile-load win-ptr done-label)
          "")
        (compiler-backend-runtime-sub3
          (compiler-backend-runtime-replace-ref
            "    movq 16(AR), US\n    subq SB, US\n    subq US, LIV\n"
            "LIV"
            (& live))
          "AR"
          (& arena-reg)
          "SB"
          (& sub-op)
          "US"
          (& used-reg))
        (if win?
          (str_cat.str-cat done-label ":\n")
          "")))
    ""))

(define (compiler-backend-runtime-profile-live-sub
  [arena-reg : String]
  [used-reg : String]
  [profile : bool]
  [win-ptr : (& str)]
  [done-label : (& str)]) : String
  (compiler-backend-runtime-profile-live-delta
    (string.copy (& arena-reg))
    (str_cat.str-cat
      arena-reg
      ", "
      used-reg
      "\n    subq $"
      (if (> (string.string-length win-ptr) 0)
        "72"
        "64"))
    used-reg
    profile
    win-ptr
    done-label))

(define (compiler-backend-runtime-profile-live-rewind
  [arena-reg : String]
  [mark-reg : String]
  [used-reg : String]
  [profile : bool]
  [win-ptr : (& str)]
  [done-label : (& str)]) : String
  (compiler-backend-runtime-profile-live-delta
    arena-reg
    mark-reg
    used-reg
    profile
    win-ptr
    done-label))

;; The current-arena slot never holds 0 once a thread's TLS is in place: "no
;; arena yet" is `.L_tl_null_arena`, an arena header no allocation ever writes.
;; Its flag word (48) carries the shared bit (1) and the null bit (16), by which
;; runtime readers tell it from a real arena. It is its own current segment (56)
;; with the end (8) and cursor (16) 0 and the limit (24) -1, so it never fits an
;; allocation and marks as 0. `tl_arena_current` reports it as 0, its root word
;; (40), and `tl_arena_set` stores it for 0, so arena handles keep 0 for "none".
;; Every thread installs it before its first allocation, so no reader tests for
;; 0. An entry completes a sentinel in `.bss`. An ELF image that may be loaded
;; at any address relocates the current-segment word.
;;
;; The end word (8) of a segment is its fixed end. The limit word (24) is what
;; an inline bump compares its new cursor to, signed: the end (on Windows the
;; end of the committed part) of a private segment, -1 for every segment of a
;; shared arena.
(define (compiler-backend-runtime-emit-null-arena!
  [sink : mir_obj.MirDataSinkHandle]
  [in-bss : bool]
  [relocated? : bool]) : unit
  (let
    [start : i64 (mir_obj.mir-data-sink-begin-unit sink)]
    (mir_obj.mir-data-sink-push-align! sink 8)
    (compiler-backend-runtime-global-label! sink "__tl_null_arena")
    (mir_obj.mir-data-sink-push-label! sink ".L_tl_null_arena")
    (if in-bss
      (begin
        (mir_obj.mir-data-sink-push-zero! sink 64)
        (compiler-backend-runtime-end-data! sink (Bss) start))
      (begin
        (compiler-backend-runtime-null-arena-words! sink ".L_tl_null_arena")
        (compiler-backend-runtime-end-data!
          sink
          (if relocated?
            (Named ".data.rel.ro" 1 3 "")
            (compiler-backend-runtime-rodata-section sink))
          start)))))

(define (compiler-backend-runtime-null-arena-words!
  [sink : mir_obj.MirDataSinkHandle]
  [self : (& str)]) : unit
  (for [word (array (cast 0 : i64) 0 0 -1 0 0 17)]
    (mir_obj.mir-data-sink-push-word-const! sink word 8))
  (mir_obj.mir-data-sink-push-word-symbol! sink self 0 8))

;; The limit (24) of a private segment is an address, so one signed compare
;; sends a full segment, a shared arena and the null arena to `_shared`. A CAS
;; there serves a shared segment with room. No wrap guard: a cursor is a
;; canonical user-space address and `size` at most 64.
(define (compiler-backend-runtime-fast-alloc-function
  [current-arena-load : (& current-arena-load str)]
  [size : i64]
  [size-reg : (& size-reg str)]
  [next-reg : (& next-reg str)]
  [profile : bool]
  [win? : bool]) : String
  (let
    [size-text : String (string.int->string size)]
    [size-imm : String (str_cat.str-cat "$" size-text)]
    [label : String (compiler-backend-runtime-fast-alloc-label size false)]
    [win-ptr : String
      (if win?
        "%r11"
        "")]
    [text : String
      (str_cat.str-cat
        "LABEL:\n"
        current-arena-load
        "    movq 56(%r8), %r9
    movq 16(%r9), %rax
LABEL_retry:
    leaq SIZE(%rax), NEXT
"
        (compiler-backend-runtime-bump
          "LABEL"
          "NEXT"
          "LABEL_slow"
          size-imm
          profile
          (& win-ptr))
        "LABEL_slow:
    movq $SIZE, "
        size-reg
        "\n    jmp tl_alloc\n")]
    (compiler-backend-runtime-sub3
      text
      "LABEL"
      (& label)
      "SIZE"
      (& size-text)
      "NEXT"
      next-reg)))

;; Store the new cursor `next` in the segment in %r9 whose cursor was %rax, and
;; return. `label`_retry computes `next` again from the cursor in %rax. A
;; request that reaches the end goes to `slow`, which also takes the null
;; arena: its end is 0.
(define (compiler-backend-runtime-bump
  [label : (& str)]
  [next : (& str)]
  [slow : (& str)]
  [size : (& str)]
  [profile : bool]
  [win-ptr : (& str)]) : String
  (str_cat.str-cat
    (compiler-backend-runtime-sub2
      "    cmpq 24(%r9), NX
    jg LB_shared
    movq NX, 16(%r9)
"
      "NX"
      next
      "LB"
      label)
    (compiler-backend-runtime-profile-alloc-account
      size
      (str_cat.str-cat label "_profile_done")
      profile
      win-ptr)
    (compiler-backend-runtime-sub3
      (str_cat.str-cat
        "    ret
LB_shared:
    cmpq 8(%r9), NX
    jae SLOW
"
        (if (> (string.string-length win-ptr) 0)
          "    cmpq 64(%r9), NX\n    ja SLOW\n"
          "")
        "    lock cmpxchgq NX, 16(%r9)
    jne LB_retry
")
      "NX"
      next
      "LB"
      label
      "SLOW"
      slow)
    (compiler-backend-runtime-profile-alloc-account
      size
      (str_cat.str-cat label "_atomic_profile_done")
      profile
      win-ptr)
    "    ret\n"))

;; One bump stub per size class 8, 16, ..., 64.
(define (compiler-backend-runtime-fast-alloc-functions
  [current-arena-load : (& str)]
  [size-reg : (& str)]
  [next-reg : (& str)]
  [profile : bool]
  [win? : bool]) : String
  (let
    [out : String ""]
    [size : i64 8]
    (while (<= size 64)
      (set!
        out
        (str_cat.str-cat
          out
          (compiler-backend-runtime-fast-alloc-function
            current-arena-load
            size
            size-reg
            next-reg
            profile
            win?)
          ""
          ""))
      (+= size 8))
    out))

;; `tl_alloc_zeroed(bytes)`, which the backend calls in place of a `tl_alloc`
;; directly followed by `tl_array_zero` of the same buffer and byte count. It is
;; `tl_alloc`'s ordinary bump with the fill (or its virgin-arena skip, as in
;; `tl_array_zero`) done in place for every size, including `<64 B`. A request
;; above 2 GiB, a shared or null arena and an exhausted segment leave for
;; `.L_tl_alloc_zeroed_slow`, which `slow-body` defines, with the byte count in
;; %rdx; it may return through `.L_tl_alloc_zeroed_check` with the buffer in
;; %rax, the current segment in %r9 and the byte count in %rdx.
;; `zero-size-takes-slot` mirrors a `tl_alloc` that rounds a zero-byte request up
;; to one slot. The fill uses only SysV/Win64 volatile registers (%rcx, %r8,
;; %xmm0) and never clobbers %rdi;
;; `<=16 B` uses exact overlapping 8B/4B/2B/1B immediate-zero stores, `17-63 B`
;; overlapping 16B `movups` of a zeroed %xmm0, and `>=64 B` 128B-unrolled SSE2
;; `movups` with an overlapping 64B tail.
(define (compiler-backend-runtime-alloc-zeroed-function
  [current-arena-load : (& current-arena-load str)]
  [size-reg : (& size-reg str)]
  [zero-size-takes-slot : bool]
  [profile : bool]
  [win? : bool]
  [slow-body : String]) : String
  (let
    [round : String
      (if zero-size-takes-slot
        (str_cat.str-cat "    cmpq $1, %rdx\n    adcq $7, " size-reg "\n")
        (str_cat.str-cat "    addq $7, " size-reg "\n"))]
    [head : String
      (str_cat.str-cat
        "tl_alloc_zeroed:\n    movq "
        size-reg
        ", %rdx\n    cmpq $0x7fffffff, %rdx\n    ja .L_tl_alloc_zeroed_slow\n"
        round
        "    andq $-8, "
        size-reg
        "\n"
        current-arena-load)]
    [bump : String
      (str_cat.str-cat
        "    movq 56(%r8), %r9\n    movq 16(%r9), %rax\n    leaq (%rax,"
        size-reg
        "), %r10
    cmpq 24(%r9), %r10
    jg .L_tl_alloc_zeroed_slow
    movq %r10, 16(%r9)
")]
    [account : String
      (compiler-backend-runtime-profile-alloc-account
        size-reg
        ".L_tl_alloc_zeroed_profile_done"
        profile
        (if win?
          "%r11"
          ""))]
    [fill : String
      ".L_tl_alloc_zeroed_check:
    testq $5, 48(%r9)
    jnz .L_tl_alloc_zeroed_fill
    ret
.L_tl_alloc_zeroed_fill:
    cmpq $64, %rdx
    jae .L_tl_alloc_zeroed_bulk
    cmpq $16, %rdx
    ja .L_tl_alloc_zeroed_gt16
    cmpq $8, %rdx
    jb .L_tl_alloc_zeroed_lt8
    movq $0, (%rax)
    movq $0, -8(%rax,%rdx)
    ret
.L_tl_alloc_zeroed_gt16:
    pxor %xmm0, %xmm0
    movups %xmm0, (%rax)
    cmpq $32, %rdx
    ja .L_tl_alloc_zeroed_gt32
    movups %xmm0, -16(%rax,%rdx)
    ret
.L_tl_alloc_zeroed_gt32:
    movups %xmm0, 16(%rax)
    movups %xmm0, -32(%rax,%rdx)
    movups %xmm0, -16(%rax,%rdx)
    ret
.L_tl_alloc_zeroed_lt8:
    cmpq $4, %rdx
    jb .L_tl_alloc_zeroed_lt4
    movl $0, (%rax)
    movl $0, -4(%rax,%rdx)
    ret
.L_tl_alloc_zeroed_lt4:
    cmpq $2, %rdx
    jb .L_tl_alloc_zeroed_lt2
    movw $0, (%rax)
    movw $0, -2(%rax,%rdx)
    ret
.L_tl_alloc_zeroed_lt2:
    testq %rdx, %rdx
    jz .L_tl_alloc_zeroed_done
    movb $0, (%rax)
.L_tl_alloc_zeroed_done:
    ret
.L_tl_alloc_zeroed_bulk:
    pxor %xmm0, %xmm0
    cmpq $128, %rdx
    jb .L_tl_alloc_zeroed_64_127
    movq %rax, %r8
    movq %rdx, %rcx
    subq $128, %rcx
.L_tl_alloc_zeroed_128:
    movups %xmm0, (%r8)
    movups %xmm0, 16(%r8)
    movups %xmm0, 32(%r8)
    movups %xmm0, 48(%r8)
    movups %xmm0, 64(%r8)
    movups %xmm0, 80(%r8)
    movups %xmm0, 96(%r8)
    movups %xmm0, 112(%r8)
    addq $128, %r8
    subq $128, %rcx
    jae .L_tl_alloc_zeroed_128
    addq $128, %rcx
    jz .L_tl_alloc_zeroed_bulk_done
    cmpq $64, %rcx
    jbe .L_tl_alloc_zeroed_tail64
    movups %xmm0, (%r8)
    movups %xmm0, 16(%r8)
    movups %xmm0, 32(%r8)
    movups %xmm0, 48(%r8)
.L_tl_alloc_zeroed_tail64:
    movups %xmm0, -64(%rax,%rdx)
    movups %xmm0, -48(%rax,%rdx)
    movups %xmm0, -32(%rax,%rdx)
    movups %xmm0, -16(%rax,%rdx)
.L_tl_alloc_zeroed_bulk_done:
    ret
.L_tl_alloc_zeroed_64_127:
    movups %xmm0, (%rax)
    movups %xmm0, 16(%rax)
    movups %xmm0, 32(%rax)
    movups %xmm0, 48(%rax)
    movups %xmm0, -64(%rax,%rdx)
    movups %xmm0, -48(%rax,%rdx)
    movups %xmm0, -32(%rax,%rdx)
    movups %xmm0, -16(%rax,%rdx)
    ret
"]
    (str_cat.str-cat head bump account fill slow-body)))

;; `tl_alloc_tail(end, delta)`: claim the `delta` bytes at `end` (in `end-reg`
;; and `delta-reg`; `delta` is a multiple of the 8-byte granule) only when
;; `end` is the current arena segment's bump cursor, i.e. when the caller's
;; buffer that ends at `end` is the segment's last allocation. It returns
;; `end` when it claimed the bytes and 0 otherwise, claiming nothing then.
;; `delta` 0 succeeds without moving the cursor. `.L_tl_alloc_tail_slow` takes
;; a claim above 2 GiB, a full segment and a shared arena, whose cursor moves by
;; CAS, `end` being the expected cursor; the null arena (flag 16) never matches.
;; `grow` sees a claim within the segment there: the new end in %r10, the
;; segment in %r9 and the arena in %r8.
(define (compiler-backend-runtime-alloc-tail-function
  [current-arena-load : (& current-arena-load str)]
  [end-reg : (& end-reg str)]
  [delta-reg : (& delta-reg str)]
  [elf? : bool]
  [profile : bool]
  [grow : (& grow str)]) : String
  (let
    [win-ptr : String
      (if elf?
        ""
        "%r11")]
    (str_cat.str-cat
      "    .globl tl_alloc_tail\n"
      (compiler-backend-runtime-elf-type elf? "tl_alloc_tail")
      (compiler-backend-runtime-sub2
        (str_cat.str-cat
          "tl_alloc_tail:\n"
          current-arena-load
          "    movq 56(%r8), %r9
    cmpq 16(%r9), END
    jne .L_tl_alloc_tail_fail
    cmpq $0x7fffffff, DELTA
    ja .L_tl_alloc_tail_slow
    leaq (END,DELTA), %r10
    cmpq 24(%r9), %r10
    jg .L_tl_alloc_tail_slow
    movq %r10, 16(%r9)
"
          (compiler-backend-runtime-profile-alloc-account
            delta-reg
            ".L_tl_alloc_tail_profile_done"
            profile
            (& win-ptr))
          "    movq END, %rax
    ret
.L_tl_alloc_tail_slow:
    testb $16, 48(%r8)
    jnz .L_tl_alloc_tail_fail
    movq END, %r10
    addq DELTA, %r10
    jc .L_tl_alloc_tail_fail
    cmpq 8(%r9), %r10
    ja .L_tl_alloc_tail_fail
"
          grow
          "    movq END, %rax
    lock cmpxchgq %r10, 16(%r9)
    jne .L_tl_alloc_tail_fail
"
          (compiler-backend-runtime-profile-alloc-account
            delta-reg
            ".L_tl_alloc_tail_profile_atomic_done"
            profile
            (& win-ptr))
          "    ret
.L_tl_alloc_tail_fail:
    xorl %eax, %eax
    ret
")
        "END"
        end-reg
        "DELTA"
        delta-reg)
      (compiler-backend-runtime-elf-size elf? "tl_alloc_tail"))))

(define (compiler-backend-runtime-region-mark-functions
  [current-arena-load : String]) : String
  (str_cat.str-cat
    "    .globl tl_region_mark
tl_region_mark:
"
    current-arena-load
    "    movq 56(%rax), %rax
    movq 16(%rax), %rax
    ret

"))

(define (compiler-backend-runtime-win-profile-getter
  [name : (& str)]
  [offset : (& str)]) : String
  (let
    [done (str_cat.str-cat ".L_" name "_done")]
    (str_cat.str-cat
      (compiler-backend-runtime-replace-ref
        "    .globl NM\nNM:\n    xorl %eax, %eax\n"
        "NM"
        name)
      (compiler-backend-runtime-win-profile-load "%rcx" (& done))
      (compiler-backend-runtime-sub2
        "    movq OFF(%rcx), %rax\nDN:\n    ret\n\n"
        "OFF"
        offset
        "DN"
        (& done)))))

(define (compiler-backend-runtime-profile-functions [win? : bool]) : String
  (if win?
    (str_cat.str-cat
      (compiler-backend-runtime-win-profile-getter "tl_profile_alloc_total" "0")
      (compiler-backend-runtime-win-profile-getter "tl_profile_alloc_live" "8")
      (compiler-backend-runtime-win-profile-getter "tl_profile_alloc_peak" "16")
      "    .globl tl_profile_alloc_reset_peak
tl_profile_alloc_reset_peak:
"
      (compiler-backend-runtime-win-profile-load
        "%rcx"
        ".L_tl_profile_alloc_reset_peak_done")
      "    movq 8(%rcx), %rax
    movq %rax, 16(%rcx)
.L_tl_profile_alloc_reset_peak_done:
    xorq %rax, %rax
    ret

")
    "    .globl tl_profile_alloc_total
tl_profile_alloc_total:
    movq %fs:tl_profile_alloc_total_bytes@tpoff, %rax
    ret

    .globl tl_profile_alloc_live
tl_profile_alloc_live:
    movq %fs:tl_profile_alloc_live_bytes@tpoff, %rax
    ret

    .globl tl_profile_alloc_peak
tl_profile_alloc_peak:
    movq %fs:tl_profile_alloc_peak_bytes@tpoff, %rax
    ret

    .globl tl_profile_alloc_reset_peak
tl_profile_alloc_reset_peak:
    movq %fs:tl_profile_alloc_live_bytes@tpoff, %rax
    movq %rax, %fs:tl_profile_alloc_peak_bytes@tpoff
    xorq %rax, %rax
    ret

"))

(define (compiler-backend-runtime-elf-type [elf? : bool] [sym : (& str)]) : String
  (if elf?
    (str_cat.str-cat "    .type " sym ",@function\n")
    ""))

(define (compiler-backend-runtime-elf-size [elf? : bool] [sym : (& str)]) : String
  (if elf?
    (str_cat.str-cat "    .size " sym ", . - " sym "\n")
    ""))

(define (rt-atomic-spinlock [prefix : (& str)] [win? : bool]) : String
  (compiler-backend-runtime-sub3
    (str_cat.str-cat
      "PREFIX_ENTRY:\n"
      (if win?
        "    movq -24(%rbp), %r9\n"
        "")
      "    movq $1, %rax
    movq $3, REG
    lock cmpxchgq REG, 48(%r9)
    je PREFIX_locked
    pause
    jmp PREFIX_ENTRY
PREFIX_locked:
    movq 56(%r9), %r8
    movq 16(%r8), %rax
PREFIX_locked_cas:
")
    "PREFIX"
    prefix
    "ENTRY"
    (if win?
      "lock"
      "new_arena")
    "REG"
    (if win?
      "%r10"
      "%rcx")))

;; A live arena's root word (40) names its root, whose own names itself. Null
;; reads 0 there and so does a kept, destroyed arena, so a handle that is not
;; null is followed once more and faults if it is stale.
(define (compiler-backend-runtime-arena-basic-functions
  [arg-reg : (& str)]
  [load-current : (& str)]
  [store-current : (& str)]
  [elf? : bool]) : String
  (str_cat.str-cat
    "    .globl tl_arena_current\n"
    (compiler-backend-runtime-elf-type elf? "tl_arena_current")
    "tl_arena_current:\n"
    load-current
    "    testb $16, 48(%rax)
    movq 40(%rax), %rax
    jnz .L_tl_arena_current_done
    cmpq %rax, 40(%rax)
.L_tl_arena_current_done:
    ret
"
    (compiler-backend-runtime-elf-size elf? "tl_arena_current")
    "
    .globl tl_arena_set
"
    (compiler-backend-runtime-elf-type elf? "tl_arena_set")
    (compiler-backend-runtime-replace-ref
      "tl_arena_set:
    testq ARG, ARG
    jz .L_tl_arena_set_null
    movq 40(ARG), ARG
    cmpq ARG, 40(ARG)
.L_tl_arena_set_store:
"
      "ARG"
      arg-reg)
    store-current
    (compiler-backend-runtime-replace-ref
      "    ret
.L_tl_arena_set_null:
    leaq .L_tl_null_arena(%rip), ARG
    jmp .L_tl_arena_set_store
"
      "ARG"
      arg-reg)
    (compiler-backend-runtime-elf-size elf? "tl_arena_set")
    "
    .globl tl_arena_poison_enable
"
    (compiler-backend-runtime-elf-type elf? "tl_arena_poison_enable")
    "tl_arena_poison_enable:
    movq $1, .L_tl_arena_poison_enabled(%rip)
    ret
"
    (compiler-backend-runtime-elf-size elf? "tl_arena_poison_enable")
    "\n"))

;; Fill `count` pointer-sized slots at `buf` with `value`, one instruction per
;; slot under the deterministic instruction-count gate (`rep stosq` is one Ir
;; per iteration). Deliberately not `tl_array_zero` (no virgin-arena skip);
;; the explicit `jle` guards unsigned `%rcx` against non-positive counts.
(define (compiler-backend-runtime-mem-fill8-body [elf? : bool]) : String
  (compiler-backend-runtime-sub2
    (str_cat.str-cat
      "    .globl tl_mem_fill8
tl_mem_fill8:
    testq CNT, CNT
    jle .Ltl_mem_fill8_done
"
      (if elf?
        ""
        "    pushq %rdi
    movq %rcx, %rdi
")
      "    movq CNT, %rcx
    movq VAL, %rax
    rep stosq
"
      (if elf?
        ""
        "    popq %rdi\n")
      ".Ltl_mem_fill8_done:
    ret
")
    "CNT"
    (if elf?
      "%rsi"
      "%rdx")
    "VAL"
    (if elf?
      "%rdx"
      "%r8")))

;; Arena pages arrive zeroed from the OS and bump forward until
;; `tl_region_reset` marks the arena reused (flags bit 2). While virgin and
;; non-atomic, fills of >=64 bytes are a no-op; smaller fills skip the check.
(define (compiler-backend-runtime-array-zero-body
  [elf? : bool]
  [current-arena-load : (& str)]) : String
  (str_cat.str-cat
    "    .globl tl_array_zero\n"
    (compiler-backend-runtime-elf-type elf? "tl_array_zero")
    (compiler-backend-runtime-replace-ref
      (str_cat.str-cat
        "tl_array_zero:
    cmpq $64, CNT
    jb .Ltl_array_zero_fill
"
        current-arena-load
        "    testq %r8, %r8
    jz .Ltl_array_zero_fill
    testb $17, 48(%r8)
    jnz .Ltl_array_zero_fill
    movq 56(%r8), %r8
    testq $5, 48(%r8)
    jnz .Ltl_array_zero_fill
    ret
.Ltl_array_zero_fill:
"
        (if elf?
          ""
          "    pushq %rdi
    movq %rcx, %rdi
")
        "    movq CNT, %rcx
    shrq $3, %rcx
    xorl %eax, %eax
    rep stosq
    movq CNT, %rcx
    andq $7, %rcx
    rep stosb
"
        (if elf?
          ""
          "    popq %rdi\n")
        "    ret\n")
      "CNT"
      (if elf?
        "%rsi"
        "%rdx"))
    (compiler-backend-runtime-elf-size elf? "tl_array_zero")))