;; compiler_x64_mir_entry.tl - The functions through which a system or a host
;; enters a program: `_tl_start` of a Linux executable, `tl_library_init` of a
;; library and `tl_shared_object_init` of a shared object. Then the functions of
;; the Linux runtime that start a thread or serve a backtrace.
(import compiler_abi as abi)
(import compiler_backend_runtime_common as runtime_common)
(import compiler_backend_state as bs)
(import compiler_ir_types as ir)
(import compiler_x64_mir_helpers as helpers)
(import compiler_x64_mir_leaf as leaf)
(import compiler_x64_mir_object as mo)
(import compiler_str_cat as str_cat)
(import stdlib.iterator)
(import stdlib.string)

(define rax : i64
  abi.compiler-reg-id-rax)
(define rdx : i64
  abi.compiler-reg-id-rdx)
(define rsp : i64
  abi.compiler-reg-id-rsp)
(define rsi : i64
  abi.compiler-reg-id-rsi)
(define rdi : i64
  abi.compiler-reg-id-rdi)
(define r8 : i64
  abi.compiler-reg-id-r8)
(define r10 : i64
  abi.compiler-reg-id-r10)
(define no-reg : i64
  mo.mir-no-reg)
(define exit-group : i64
  231)

;; `js`: a system call failed.
(define cc-sign : i64
  8)

(define (sink-of [st : bs.CompilerBackendState]) : mo.MirDataSinkHandle
  (mo.mir-data-sink-from-address
    (bs.compiler-backend-state-mir-data-sink-address st)))

(define (load-imm! [b : (&mut mo.MirFnBuilder)] [reg : i64] [value : i64]) : unit
  (leaf.mov! b mo.mir-op-mov-ri 8 reg 0 0 value))

(define (lea!
  [b : (&mut mo.MirFnBuilder)]
  [dst : i64]
  [base : i64]
  [disp : i64]) : unit
  (leaf.mem! b mo.mir-op-lea-idx 8 dst base no-reg 0 0 disp))

(define (sym!
  [b : (&mut mo.MirFnBuilder)]
  [op : i64]
  [dst : i64]
  [src : i64]
  [name : (& str)]) : unit
  (leaf.mem! b op 8 dst 0 src 0 0 (mo.mir-fn-builder-intern-sym! b name)))

(define (lea-sym! [b : (&mut mo.MirFnBuilder)] [dst : i64] [name : (& str)]) : unit
  (sym! b mo.mir-op-lea-sym dst 0 name))

(define (load-sym! [b : (&mut mo.MirFnBuilder)] [dst : i64] [name : (& str)]) : unit
  (sym! b mo.mir-op-load-sym dst 0 name))

(define (store-sym! [b : (&mut mo.MirFnBuilder)] [src : i64] [name : (& str)]) : unit
  (sym! b mo.mir-op-store-sym 0 src name))

;; The `imm` of a `mir-rip-reg` operand `disp` bytes into `name`.
(define (sym-operand [b : (&mut mo.MirFnBuilder)] [name : (& str)] [disp : i64]) : i64
  (+ (shl (+ (mo.mir-fn-builder-intern-sym! b name) 1) 32) disp))

;; Access thread-local `name` by the `sys` sub-op `cc`. In a shared object a
;; store overwrites %rax.
(define (tls!
  [b : (&mut mo.MirFnBuilder)]
  [shared-object? : bool]
  [cc : i64]
  [dst : i64]
  [src : i64]
  [name : (& str)]) : unit
  (mo.mir-fn-builder-push-instr!
    b
    mo.mir-op-sys
    8
    cc
    dst
    mo.mir-rip-reg
    src
    0
    (if shared-object?
      4
      0)
    (sym-operand b name 0)))

(define (load-tls!
  [b : (&mut mo.MirFnBuilder)]
  [shared-object? : bool]
  [dst : i64]
  [name : (& str)]) : unit
  (tls! b shared-object? 5 dst no-reg name))

(define (store-tls!
  [b : (&mut mo.MirFnBuilder)]
  [shared-object? : bool]
  [src : i64]
  [name : (& str)]) : unit
  (tls! b shared-object? 6 no-reg src name))

(define (adjust-stack! [b : (&mut mo.MirFnBuilder)] [alu : i64] [bytes : i64]) : unit
  (leaf.alu! b mo.mir-op-alu-ri 8 alu rsp 0 bytes))

(define (trap! [b : (&mut mo.MirFnBuilder)]) : unit
  (leaf.br! b mo.mir-op-sys 0 0))

;; System call `number`, whose arguments are in place.
(define (syscall! [b : (&mut mo.MirFnBuilder)] [number : i64]) : unit
  (load-imm! b rax number)
  (trap! b))

;; Map `bytes` fresh private bytes.
(define (map-pages!
  [b : (&mut mo.MirFnBuilder)]
  [bytes : i64]
  [protection : i64]) : unit
  (load-imm! b rdi 0)
  (load-imm! b rsi bytes)
  (load-imm! b rdx protection)
  (load-imm! b r10 0x22)
  (load-imm! b r8 -1)
  (load-imm! b abi.compiler-reg-id-r9 0)
  (syscall! b 9))

;; Exit the process as an abort does.
(define (exit-abort! [b : (&mut mo.MirFnBuilder)]) : unit
  (load-imm! b rax exit-group)
  (load-imm! b rdi 134)
  (trap! b))

(define (ret! [b : (&mut mo.MirFnBuilder)]) : unit
  (leaf.br! b mo.mir-op-ret 0 0))

;; Go on at `block` if the last system call failed.
(define (on-error! [b : (&mut mo.MirFnBuilder)] [block : i64]) : unit
  (leaf.cmp! b mo.mir-op-test-rr 8 rax rax 0)
  (leaf.br! b mo.mir-op-jcc cc-sign block)
  (mo.mir-fn-builder-begin-block! b))

(define (new-function [capacity : i64]) : mo.MirFnBuilder
  (let
    [b (mo.mir-fn-builder-with-capacity capacity)]
    (mo.mir-fn-builder-begin-block! (&mut b))
    b))

(define (commit!
  [sink : mo.MirDataSinkHandle]
  [symbol : (& str)]
  [sectioned? : bool]
  [b : (&mut mo.MirFnBuilder)]) : unit
  (set! b.keep-shape? true)
  (mo.mir-fn-builder-commit! sink symbol sectioned? false 1 (& (deref b))))

;; Store the monotonic clock in nanoseconds as the time the process started.
(define (emit-startup-tick! [b : (&mut mo.MirFnBuilder)]) : unit
  (let
    [clock-gettime : i64 228]
    [monotonic : i64 1]
    [time ".L_tl_startup_profile_timespec"]
    (load-imm! b rax clock-gettime)
    (load-imm! b rdi monotonic)
    (lea-sym! b rsi time)
    (trap! b)
    (on-error! b (+ b.block-starts.len 1))
    (load-sym! b rax time)
    (leaf.mov! b mo.mir-op-imul-ri 8 rax rax 0 1000000000)
    (mo.mir-fn-builder-push-instr!
      b
      mo.mir-op-alu-rm
      8
      mo.mir-alu-add
      rax
      mo.mir-rip-reg
      no-reg
      0
      0
      (sym-operand b time 8))
    (store-sym! b rax ".L_tl_startup_profile_process_entry_tick")
    (mo.mir-fn-builder-begin-block! b)))

(define (commit-text!
  [sink : mo.MirDataSinkHandle]
  [label : (& str)]
  [text : (& str)]) : unit
  (let
    [start : i64 (mo.mir-data-sink-begin-unit sink)]
    [raw : i64 (mo.mir-data-sink-append-raw-str! sink text)]
    (mo.mir-data-sink-push-label! sink label)
    (mo.mir-data-sink-push-bytes! sink raw (string.string-length text))
    (mo.mir-data-sink-end-unit! sink (& (Rodata)) 0 start)))

;; The addresses of `names` as a table named `label`, if that is not empty.
(define (commit-addresses!
  [sink : mo.MirDataSinkHandle]
  [section : (& mo.MirSectionSpec)]
  [label : (& str)]
  [names : (& (__tl_dyn-array String))]) : unit
  (let
    [start : i64 (mo.mir-data-sink-begin-unit sink)]
    (mo.mir-data-sink-push-align! sink 8)
    (when
      (> (string.string-length label) 0)
      (mo.mir-data-sink-push-label! sink label))
    (for [i (iterator.range 0 (array-length names))]
      (mo.mir-data-sink-push-word-symbol! sink (& (array-ref names i)) 0 8))
    (mo.mir-data-sink-end-unit! sink section 0 start)))

;; The freestanding Linux entry. Run main on a fresh 1 GiB mmap'd stack, then
;; exit(main()). The compiler recurses far deeper than the default 8 MiB stack
;; rlimit allows -- type-directed `clone` of large IR values during arena escapes
;; is the worst case -- so a self-hosted compiler segfaults compiling a large
;; program on the default stack. argc/argv/envp are already captured into globals
;; before this runs, so switching %rsp is safe (main reads them from globals, not
;; the stack). Do not silently continue on the original small stack when mmap
;; fails: report the failed reservation and exit 134 so a runner constraint cannot
;; masquerade as an unrelated compiler SIGSEGV.
(define (commit-linux-start!
  [bases : i64]
  [tp : bs.CompilerBackendTargetPolicy]
  [st : bs.CompilerBackendState]
  [pi : bs.CompilerBackendProgramIndex]
  [plan : bs.CompilerBackendRuntimePlan]
  [globals : (& ir.CompilerIrGlobalSeq)]) : unit
  (let
    [tail (bs.compiler-backend-runtime-plan-tail plan)]
    [debug? : bool (bs.compiler-backend-state-debug-info? st)]
    [b (new-function 80)]
    [mprotect : i64 10]
    [munmap : i64 11]
    [write : i64 1]
    [guard : i64 65536]
    [stack : i64 0x40000000]
    (unless
      (bs.compiler-backend-runtime-tail-arena-debug? tail)
      (begin
        (lea-sym!
          (&mut b)
          rax
          (if (bs.compiler-backend-state-external-runtime? st)
            "__tl_null_arena"
            ".L_tl_null_arena"))
        (leaf.mem-imm! (&mut b) mo.mir-op-store-i 8 rax no-reg 0 24 -1)
        (leaf.mem-imm! (&mut b) mo.mir-op-store-i 1 rax no-reg 0 48 17)
        (leaf.mem! (&mut b) mo.mir-op-store-r 8 no-reg rax rax 0 0 56)))
    (when
      (bs.compiler-backend-runtime-tail-startup-profile? tail)
      (emit-startup-tick! (&mut b)))
    (leaf.rsp-load! (&mut b) rax 0)
    (store-sym! (&mut b) rax ".L_tl_argc")
    (leaf.mem! (&mut b) mo.mir-op-lea-idx 8 rax rsp rax 3 0 16)
    (store-sym! (&mut b) rax ".L_tl_envp")
    (lea! (&mut b) rax rsp 8)
    (store-sym! (&mut b) rax ".L_tl_argv")
    (leaf.call-sym! (&mut b) "tl_thread_init")
    (map-pages! (&mut b) (+ stack guard) 0)
    (let
      ;; After the check of mprotect and the call of main.
      [abort : i64 (+ b.block-starts.len 2)]
      [label ".L_tl_main_stack_mmap_error"]
      [message "tl: main-stack reservation failed\n"]
      (on-error! (&mut b) abort)
      (lea! (&mut b) r8 rax guard)
      (leaf.rr! (&mut b) rdi r8)
      (load-imm! (&mut b) rsi stack)
      (load-imm! (&mut b) rdx 3)
      (syscall! (&mut b) mprotect)
      (on-error! (&mut b) (+ abort 1))
      (when debug? (store-tls! (&mut b) false r8 "tl_backtrace_stack_low"))
      (lea! (&mut b) rax r8 stack)
      (leaf.alu! (&mut b) mo.mir-op-alu-ri 8 mo.mir-alu-and rax 0 -16)
      (when debug? (store-tls! (&mut b) false rax "tl_backtrace_stack_high"))
      (leaf.rr! (&mut b) rsp rax)
      (when debug? (load-imm! (&mut b) abi.compiler-reg-id-rbp 0))
      (leaf.emit-init-calls! (&mut b) bases tp st pi globals)
      (leaf.call-sym! (&mut b) "main")
      (leaf.rr! (&mut b) rdi rax)
      (syscall! (&mut b) exit-group)
      (mo.mir-fn-builder-begin-block! (&mut b))
      (commit-text! (sink-of st) label message)
      (load-imm! (&mut b) rax write)
      (load-imm! (&mut b) rdi 2)
      (lea-sym! (&mut b) rsi label)
      (load-imm! (&mut b) rdx (string.string-length message))
      (trap! (&mut b))
      (exit-abort! (&mut b))
      (mo.mir-fn-builder-begin-block! (&mut b))
      (lea! (&mut b) rdi r8 (- 0 guard))
      (load-imm! (&mut b) rsi (+ stack guard))
      (syscall! (&mut b) munmap)
      (leaf.br! (&mut b) mo.mir-op-jmp 0 abort))
    (commit! (sink-of st) "_tl_start" false (&mut b))))

;; The shared object's one initializer: the program's global initializers,
;; which an executable runs from `_tl_start`. A host calls it once, through an
;; export shim, before any other entry; #8194's lifecycle child owns that
;; contract. The initializers only call ABI-conforming functions and copy
;; results into globals through %rax, %rdx, %r10 and %xmm0, so the wrapper only
;; realigns the stack for those calls.
(define (commit-shared-object-init!
  [bases : i64]
  [tp : bs.CompilerBackendTargetPolicy]
  [st : bs.CompilerBackendState]
  [pi : bs.CompilerBackendProgramIndex]
  [globals : (& ir.CompilerIrGlobalSeq)]) : unit
  (let
    [b (new-function 16)]
    (adjust-stack! (&mut b) mo.mir-alu-sub 8)
    (leaf.emit-init-calls! (&mut b) bases tp st pi globals)
    (adjust-stack! (&mut b) mo.mir-alu-add 8)
    (ret! (&mut b))
    (commit! (sink-of st) "tl_shared_object_init" false (&mut b))))

(define (c-export? [externs : (& ir.CompilerIrExternSeq)])
  (:cold) : bool
  (for [i (iterator.range 0 externs.len)]
    (match (ir.compiler-ir-extern-seq-borrow externs i)
      [(Extern _ _ _ _ (C) _ _ provided _ _ _ _) (when provided (return true))]
      [_ unit]))
  false)

;; `_tl_start` never ran, so the constructor of an ELF library saves `main`'s
;; arguments, which glibc passes to it, in the cells `commit-host-cells!` names.
(define (save-host-arguments! [b : (&mut mo.MirFnBuilder)]) : unit
  (leaf.mov! b mo.mir-op-mov-sx 4 rdi rdi 0 0)
  (for [i (iterator.range 0 3)]
    (leaf.mem!
      b
      mo.mir-op-load
      8
      rax
      mo.mir-rip-reg
      no-reg
      0
      0
      (sym-operand b ".L_tl_library_init_host" (* 8 i)))
    (leaf.mem!
      b
      mo.mir-op-store-r
      8
      no-reg
      rax
      (array-ref (array rdi rsi rdx) i)
      0
      0
      0)))

;; The argument cells yield to an executable's own. Only this object defines
;; them: a library without a constructor that reads them fails to link instead of
;; finding none. Nothing reads the last two slots of the table: only glibc defines
;; the first and only the startup files the second, so an ELF object does not link
;; where the constructor would not run. The loader always runs a shared object's,
;; so that model omits the second.
(define (commit-host-cells!
  [sink : mo.MirDataSinkHandle]
  [shared-object? : bool]) : unit
  (let
    [names : (__tl_dyn-array String)
      (__tl_make-array "__tl_argc" "__tl_argv" "__tl_envp")]
    [start : i64 (mo.mir-data-sink-begin-unit sink)]
    (mo.mir-data-sink-push-align! sink 8)
    (for [i (iterator.range 0 (array-length names))]
      (mo.mir-data-sink-push-weak! sink (& (array-ref names i)))
      (mo.mir-data-sink-push-label! sink (& (array-ref names i)))
      (mo.mir-data-sink-push-zero! sink 8))
    (mo.mir-data-sink-end-unit!
      sink
      (& (ElfSectionedBss "tl_host_args"))
      0
      start)
    (__tl_array-push! names "gnu_get_libc_version")
    (unless shared-object? (__tl_array-push! names "_init"))
    (commit-addresses! sink (& (Data)) ".L_tl_library_init_host" (& names))))

;; The initializers of a library with a C export run when its image loads
;; (#12406); a library without either has no such function. The table slot, GCC
;; priority 101 or MSVC `init_seg(lib)`, precedes ordinary C and C++ constructors,
;; which may already call an export. An archive member's globals belong to the
;; wrappers among the startup symbols.
(define (commit-library-init!
  [bases : i64]
  [tp : bs.CompilerBackendTargetPolicy]
  [st : bs.CompilerBackendState]
  [pi : bs.CompilerBackendProgramIndex]
  [globals : (& ir.CompilerIrGlobalSeq)]
  [externs : (& ir.CompilerIrExternSeq)])
  (:cold) : unit
  (unless (c-export? externs) (return unit))
  (let
    [b (new-function 16)]
    [prologue : i64 0]
    (when
      tp.windows
      (leaf.push-reg! (&mut b) rsi)
      (leaf.push-reg! (&mut b) rdi))
    (adjust-stack! (&mut b) mo.mir-alu-sub 8)
    (if tp.windows
      (mo.mir-fn-builder-set-seh! (&mut b) 2 8 b.instrs.len)
      (save-host-arguments! (&mut b)))
    (set! prologue b.instrs.len)
    (if (bs.compiler-backend-state-no-entry? st)
      (leaf.emit-init-calls! (&mut b) bases tp st pi globals)
      (leaf.emit-startup-calls! (&mut b) st))
    (when (= b.instrs.len prologue) (return unit))
    (adjust-stack! (&mut b) mo.mir-alu-add 8)
    (when tp.windows (leaf.pop-reg! (&mut b) rdi) (leaf.pop-reg! (&mut b) rsi))
    (ret! (&mut b))
    (set! b.local? true)
    (commit! (sink-of st) "tl_library_init" false (&mut b))
    (commit-addresses!
      (sink-of st)
      (&
        (if tp.windows
          (Named ".CRT$XCL" 1 0 "")
          (Named ".init_array.00101" 14 3 "")))
      ""
      (& (__tl_make-array "tl_library_init")))
    (if tp.windows
      (commit-addresses!
        (sink-of st)
        (& (Rodata))
        ""
        (& (__tl_make-array "__xc_a")))
      (commit-host-cells! (sink-of st) tp.shared-object))))

;; The native entry and each clone worker install a fresh zeroed TLS mapping.
;; Place the thread pointer at the last 16-byte boundary inside the 4096-byte
;; mapping. Negative TPOFF words precede it, and FS:0 holds the self pointer.
(define (emit-thread-init!
  [b : (&mut mo.MirFnBuilder)]
  [shared-object? : bool]
  [null-arena : (& str)]) : unit
  (let
    [abort : i64 (+ b.block-starts.len 2)]
    [arch-prctl : i64 158]
    [set-fs : i64 0x1002]
    (map-pages! b 4096 3)
    (on-error! b abort)
    (lea! b rsi rax 4080)
    (leaf.mem! b mo.mir-op-store-r 8 no-reg rsi rsi 0 0 0)
    (load-imm! b rdi set-fs)
    (syscall! b arch-prctl)
    (on-error! b abort)
    (lea-sym! b rsi null-arena)
    (store-tls! b shared-object? rsi "tl_current_arena")
    (ret! b)
    (mo.mir-fn-builder-begin-block! b)
    (exit-abort! b)))

;; `tl_linux_clone(flags, stack, control, closure)`: the child calls the closure
;; with `control` on its own stack, to which the parent copies all three words,
;; and exits with the result. Returns the thread id or `-errno`.
(define (emit-clone! [b : (&mut mo.MirFnBuilder)]) : unit
  (let
    [rcx : i64 abi.compiler-reg-id-rcx]
    [below : i64 2]
    [equal : i64 4]
    [not-equal : i64 5]
    [invalid : i64 (+ b.block-starts.len 3)]
    [clone : i64 56]
    [exit : i64 60]
    (leaf.cmp! b mo.mir-op-cmp-ri 8 rsi 0 48)
    (leaf.br! b mo.mir-op-jcc below invalid)
    (mo.mir-fn-builder-begin-block! b)
    (leaf.cmp! b mo.mir-op-test-rr 8 rcx rcx 0)
    (leaf.br! b mo.mir-op-jcc equal invalid)
    (mo.mir-fn-builder-begin-block! b)
    (leaf.mem! b mo.mir-op-load 8 rcx rcx no-reg 0 0 0)
    (leaf.alu! b mo.mir-op-alu-ri 8 mo.mir-alu-and rsi 0 -16)
    (leaf.alu! b mo.mir-op-alu-ri 8 mo.mir-alu-sub rsi 0 32)
    (for [i (iterator.range 0 2)]
      (leaf.mem! b mo.mir-op-load 8 r8 rcx no-reg 0 0 (* 8 i))
      (leaf.mem! b mo.mir-op-store-r 8 no-reg rsi r8 0 0 (* 8 i)))
    (leaf.mem! b mo.mir-op-store-r 8 no-reg rsi rdx 0 0 16)
    (leaf.rr! b r10 rdx)
    (load-imm! b rdx 0)
    (load-imm! b r8 0)
    (syscall! b clone)
    (leaf.cmp! b mo.mir-op-test-rr 8 rax rax 0)
    (leaf.br! b mo.mir-op-jcc not-equal (+ invalid 1))
    (mo.mir-fn-builder-begin-block! b)
    (load-imm! b abi.compiler-reg-id-rbp 0)
    (leaf.pop-reg! b rax)
    (leaf.pop-reg! b rdi)
    (leaf.pop-reg! b rsi)
    (adjust-stack! b mo.mir-alu-add 8)
    (leaf.mem! b mo.mir-op-call-r 8 0 rax 0 0 0 0)
    (leaf.rr! b rdi rax)
    (syscall! b exit)
    (leaf.br! b mo.mir-op-ud2 0 0)
    (mo.mir-fn-builder-begin-block! b)
    (load-imm! b rax -22)
    (mo.mir-fn-builder-begin-block! b)
    (ret! b)))

;; The bounds of the backtrace map and its strings, which the linker defines,
;; and those of the thread's stack.
(define (commit-backtrace!
  [sink : mo.MirDataSinkHandle]
  [shared-object? : bool]
  [sectioned? : bool]) : unit
  (let
    [names
      (array
        "tl_backtrace_map_begin"
        "tl_backtrace_map_end"
        "tl_backtrace_string_begin"
        "tl_backtrace_string_end")]
    [bounds
      (array
        "__start_tl_backtrace_map_data"
        "__stop_tl_backtrace_map_data"
        "__start_tl_backtrace_string_data"
        "__stop_tl_backtrace_string_data")]
    (for [i (iterator.range 0 4)]
      (let
        [b (new-function 2)]
        [hidden : i64 (mo.mir-data-sink-begin-unit sink)]
        (mo.mir-data-sink-push-hidden! sink (& (array-ref bounds i)))
        (mo.mir-data-sink-end-unit! sink (& (NoSection)) 0 hidden)
        (lea-sym! (&mut b) rax (& (array-ref bounds i)))
        (ret! (&mut b))
        (commit! sink (& (array-ref names i)) sectioned? (&mut b)))))
  (let
    [b (new-function 2)]
    (leaf.rr! (&mut b) rax abi.compiler-reg-id-rbp)
    (ret! (&mut b))
    (commit! sink "tl_backtrace_frame_pointer" sectioned? (&mut b)))
  (for [name (array "tl_backtrace_stack_low" "tl_backtrace_stack_high")]
    (let
      [b (new-function 2)]
      (load-tls! (&mut b) shared-object? rax name)
      (ret! (&mut b))
      (commit! sink (& (str_cat.str-cat name "_get")) sectioned? (&mut b))))
  (let
    [b (new-function 3)]
    (store-tls! (&mut b) shared-object? rdi "tl_backtrace_stack_low")
    (store-tls! (&mut b) shared-object? rsi "tl_backtrace_stack_high")
    (ret! (&mut b))
    (commit! sink "tl_backtrace_stack_set" sectioned? (&mut b))))

;; The functions of an emitted Linux runtime that are typed MIR. The rest is
;; `compiler-backend-runtime-functions-for-executable`, and as there a `closed`
;; plain runtime keeps only the thread functions the program reaches.
(define (commit-linux-runtime!
  [sink : mo.MirDataSinkHandle]
  [features : (& runtime_common.CompilerBackendRuntimeFeatures)]
  [closed : bool]
  [shared-object? : bool]
  [sectioned? : bool]
  [null-arena : (& str)]) : unit
  (let
    [optional? : bool
      (and
        closed
        (not
          (or
            features.profile
            features.arena-debug
            (runtime_common.compiler-backend-runtime-features-leaf? features 64))))]
    [init (new-function 19)]
    [word (new-function 2)]
    [clone (new-function 33)]
    (helpers.commit-runtime-helpers!
      sink
      features
      (& (helpers.HelperTarget false false shared-object? sectioned?))
      closed)
    (emit-thread-init! (&mut init) shared-object? null-arena)
    (set! init.optional optional?)
    (commit! sink "tl_thread_init" sectioned? (&mut init))
    (tls! (&mut word) shared-object? 7 rax no-reg "tl_thread_local_word")
    (ret! (&mut word))
    (set! word.optional optional?)
    (commit! sink "tl_thread_local_word_addr" sectioned? (&mut word))
    (emit-clone! (&mut clone))
    (set! clone.optional optional?)
    (commit! sink "tl_linux_clone" sectioned? (&mut clone))
    (when features.backtrace (commit-backtrace! sink shared-object? sectioned?))))