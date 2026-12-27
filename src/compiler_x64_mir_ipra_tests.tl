;; compiler_x64_mir_ipra_tests.tl - Unit tests for the IPRA clobber scanner and fold.
(import compiler_x64_mir_effects as fx)
(import compiler_x64_mir_ipra as x64_ipra)
(import compiler_x64_mir_object as mir_obj)
(import compiler_backend_state as be_state)
(import compiler_backend_scalar as be_scalar)
(import compiler_intern as ci)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as backend_string_i64_map)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.test)

(define (clobber-gp [b : (& mir_obj.MirFnBuilder)]) : i64
  (bit-and (fx.mir-clobbers b 0 b.instrs.len) 0xffff))

(define (clobber-xmm [b : (& mir_obj.MirFnBuilder)]) : i64
  (shr (fx.mir-clobbers b 0 b.instrs.len) 16))

(define (mir-ipra-test-fold-single-fn-fails? [body-asm : String]) : bool
  (let
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        (str_cat.str-cat body-asm "    ret\n")
        false
        state)]
    acc.fail-closed?))

;; The clobbers the text fold records for one function with this body.
(define (mir-ipra-test-scan-body
  [body-asm : String]
  [tail-indirect? : bool]
  [state : be_state.CompilerBackendState]) : x64_ipra.MirIpraClobberAcc
  (let
    [text : String (str_cat.str-cat "    .globl _tl_fn\n_tl_fn:\n" body-asm)]
    [sym-map : backend_string_i64_map.Map
      (backend_string_i64_map.with-capacity 2)]
    [_ins : unit (backend_string_i64_map.insert-ref! (&mut sym-map) "_tl_fn" 0)]
    [sym-cell : (__tl_dyn-array backend_string_i64_map.Map)
      (__tl_make-array sym-map)]
    [scc-id : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    [scc-needs : (__tl_dyn-array bool) (__tl_make-array bool 1)]
    [scc-gp : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    [scc-xmm : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    [scc-fail : (__tl_dyn-array bool) (__tl_make-array bool 1)]
    [fn-seen : (__tl_dyn-array bool) (__tl_make-array bool 1)]
    [has-tail : (__tl_dyn-array bool) (__tl_make-array bool 1)]
    [emitted-known : (__tl_dyn-array bool) (__tl_make-array bool 1)]
    [emitted-gp : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    [emitted-xmm : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (set! (array-ref scc-id 0) 0)
    (set! (array-ref scc-needs 0) true)
    (set! (array-ref has-tail 0) tail-indirect?)
    (let
      [ctx : i64
        (x64_ipra.mir-ipra-stream-fold-ctx-new
          (unsafe
            (__tl_array-data scc-needs))
          (unsafe
            (__tl_array-data scc-gp))
          (unsafe
            (__tl_array-data scc-xmm))
          (unsafe
            (__tl_array-data scc-fail))
          (unsafe
            (__tl_array-data fn-seen))
          (unsafe
            (__tl_array-data has-tail))
          (unsafe
            (__tl_array-data sym-cell))
          (unsafe
            (__tl_array-data scc-id))
          (unsafe
            (__tl_array-data emitted-known))
          (unsafe
            (__tl_array-data emitted-gp))
          (unsafe
            (__tl_array-data emitted-xmm)))]
      (x64_ipra.mir-ipra-stream-fold-ctx-set-batch! ctx 0 1)
      (x64_ipra.mir-ipra-fold-text! ctx (& text) state)
      (test.assert-true (array-ref fn-seen 0) "the fold read the function")
      (x64_ipra.MirIpraClobberAcc
        (array-ref scc-gp 0)
        (array-ref scc-xmm 0)
        (array-ref scc-fail 0)))))

(test
  mir-ipra-register-and-mnemonic-edge-cases
  (let
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [hi-byte : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    movb $1, %ah\n    movb $2, %ch\n    movb $3, %dh\n    movb $4, %bh\n    ret\n"
        false
        state)]
    [avx512-hi : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    vmovdqa64 (%rdi), %zmm17{k1}{z}\n    kmovw %eax, %k3\n    vaddpd %zmm1, %zmm2, %zmm15{k1}\n    movq %rax, %fs:0\n    ret\n"
        false
        state)]
    [rep-ops : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    rep movsb\n    rep ret\n" false state)]
    [rep-stos : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    rep stosq\n    ret\n" false state)]
    [lock-xadd : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    lock xaddq %r9, (%rdi)\n    lock cmpxchgq %r10, (%rsi)\n    ret\n"
        false
        state)]
    [xchg-two : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    xchgq %r8, %r11\n    ret\n" false state)]
    [cmpxchg16 : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    lock cmpxchg16b (%rdi)\n    ret\n"
        false
        state)]
    [sign-ext : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    cltq\n    cqto\n    ret\n" false state)]
    [fail-ops-1 : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    cpuid\n" false state)]
    [fail-ops-2 : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    xgetbv\n" false state)]
    [fail-ops-3 : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    vzeroall\n" false state)]
    [fail-ops-4 : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    vpgatherdd %ymm2, (%rdi,%ymm1,4), %ymm0\n"
        false
        state)]
    (test.assert-true
      (and (not hi-byte.fail-closed?) (= hi-byte.gp 15) (= hi-byte.xmm 0))
      "%ah/%ch/%dh/%bh map to GP bits 0..3")
    (test.assert-true
      (and
        (not avx512-hi.fail-closed?)
        (= avx512-hi.gp 0)
        (= avx512-hi.xmm 32768))
      "zmm17/k3/%fs:0 ignored while zmm15{k1} records bit 15")
    (test.assert-true
      (and (not rep-ops.fail-closed?) (= rep-ops.gp 194))
      "rep movsb clobbers 194 and rep ret clobbers 0")
    (test.assert-true
      (and (not rep-stos.fail-closed?) (= rep-stos.gp 130))
      "rep stosq clobbers 130")
    (test.assert-true
      (and (not lock-xadd.fail-closed?) (= lock-xadd.gp 513))
      "lock xaddq %r9,(%rdi) + lock cmpxchgq %r10,(%rsi) clobber %r9 and %rax")
    (test.assert-true
      (and (not xchg-two.fail-closed?) (= xchg-two.gp 2304))
      "xchgq writes both operand registers")
    (test.assert-true
      (and (not cmpxchg16.fail-closed?) (= cmpxchg16.gp 5))
      "cmpxchg16b clobbers %rax and %rdx")
    (test.assert-true
      (and (not sign-ext.fail-closed?) (= sign-ext.gp 5))
      "cltq + cqto clobber %rax and %rdx")
    (test.assert-true
      (and
        fail-ops-1.fail-closed?
        fail-ops-2.fail-closed?
        fail-ops-3.fail-closed?
        fail-ops-4.fail-closed?)
      "cpuid, xgetbv, vzeroall, and vpgather* fail closed")))

(test
  mir-ipra-copy-thunk-prerecorded-xmm-mask
  (let
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [sym0 : String
      (be_scalar.compiler-backend-copy-thunk-register
        "64|%rax|%rdx|0|%xmm2"
        "    movups (%rax), %xmm2\n    movups %xmm2, (%rdx)\n"
        state)]
    [sym1 : String
      (be_scalar.compiler-backend-copy-thunk-register
        "48|%r10|%r11|8|%xmm11"
        "    movups (%r10), %xmm11\n    movups %xmm11, 8(%r11)\n"
        state)]
    [sym2 : String
      (be_scalar.compiler-backend-copy-thunk-register
        "24|%rax|%rdx|0|%xmm2-5"
        "    movups (%rax), %xmm2\n"
        state)]
    [sym3 : String
      (be_scalar.compiler-backend-copy-thunk-register
        "32|%rax|%rdx|0|%xmm2-5"
        "    movups (%rax), %xmm2\n"
        state)]
    [sym4 : String
      (be_scalar.compiler-backend-copy-thunk-register
        "48|%rax|%rdx|0|%xmm2-5"
        "    movups (%rax), %xmm2\n"
        state)]
    [sym5 : String
      (be_scalar.compiler-backend-copy-thunk-register
        "64|%rax|%rdx|0|%xmm2-5"
        "    movups (%rax), %xmm2\n"
        state)]
    [sym6 : String
      (be_scalar.compiler-backend-copy-thunk-register
        "bad|%rax|%rdx|0|%xmm2-5"
        "    movups (%rax), %xmm2\n"
        state)]
    [acc-ok : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    call tl_copy_chunks_0\n    call tl_copy_chunks_1\n    ret\n"
        false
        state)]
    [acc-rot-24 : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    call tl_copy_chunks_2\n    ret\n"
        false
        state)]
    [acc-rot-32 : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    call tl_copy_chunks_3\n    ret\n"
        false
        state)]
    [acc-rot-48 : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    call tl_copy_chunks_4\n    ret\n"
        false
        state)]
    [acc-rot-64 : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    call tl_copy_chunks_5\n    ret\n"
        false
        state)]
    [acc-rot-bad : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    call tl_copy_chunks_6\n    ret\n"
        false
        state)]
    [acc-oob : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    call tl_copy_chunks_99\n    ret\n"
        false
        state)]
    (test.assert-true
      (and
        (string.eq (& sym0) "tl_copy_chunks_0")
        (string.eq (& sym1) "tl_copy_chunks_1")
        (string.eq (& sym2) "tl_copy_chunks_2")
        (string.eq (& sym3) "tl_copy_chunks_3")
        (string.eq (& sym4) "tl_copy_chunks_4")
        (string.eq (& sym5) "tl_copy_chunks_5")
        (string.eq (& sym6) "tl_copy_chunks_6"))
      "copy-thunk registration names match sequential ids")
    (test.assert-true
      (and
        (not acc-ok.fail-closed?)
        (= acc-ok.gp 0)
        (= acc-ok.xmm (bit-or (shl 1 2) (shl 1 11))))
      "copy-thunk calls resolve exact pre-recorded XMM bitmasks with 0 GP clobbers")
    (test.assert-true
      (and
        (not acc-rot-24.fail-closed?)
        (= acc-rot-24.gp 0)
        (= acc-rot-24.xmm 4)
        (not acc-rot-32.fail-closed?)
        (= acc-rot-32.gp 0)
        (= acc-rot-32.xmm 12)
        (not acc-rot-48.fail-closed?)
        (= acc-rot-48.gp 0)
        (= acc-rot-48.xmm 28)
        (not acc-rot-64.fail-closed?)
        (= acc-rot-64.gp 0)
        (= acc-rot-64.xmm 60)
        acc-rot-bad.fail-closed?)
      "rotating %xmm2-5 copy-thunk keys resolve exact XMM bitmasks by byte count and fail closed on malformed size")
    (test.assert-true
      acc-oob.fail-closed?
      "unknown copy-thunk index fails closed")))

(test
  mir-ipra-fold-text-waves
  (let
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [asm : String
      "    .globl _tl_leaf_a\n_tl_leaf_a:\n    .cfi_startproc\n    # comment; ignored\n    movl $7, %eax\n    movq %r9, -8(%rsp)\n    xorps %xmm3, %xmm3\n    ret\n    .cfi_endproc\n    .globl _tl_caller_b\n_tl_caller_b:\n    pushq %rbx\n    call _tl_leaf_a\n    addq %rdi, %r10\n    popq %rbx\n    ret\n"]
    [sym-map : backend_string_i64_map.Map
      (backend_string_i64_map.with-capacity 4)]
    [_ins0 : unit
      (backend_string_i64_map.insert-ref! (&mut sym-map) "_tl_leaf_a" 0)]
    [_ins1 : unit
      (backend_string_i64_map.insert-ref! (&mut sym-map) "_tl_caller_b" 1)]
    [sym-cell : (__tl_dyn-array backend_string_i64_map.Map)
      (__tl_make-array sym-map)]
    [scc-id : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    [scc-needs : (__tl_dyn-array bool) (__tl_make-array bool 2)]
    [scc-gp : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    [scc-xmm : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    [scc-fail : (__tl_dyn-array bool) (__tl_make-array bool 2)]
    [fn-seen : (__tl_dyn-array bool) (__tl_make-array bool 2)]
    [has-tail : (__tl_dyn-array bool) (__tl_make-array bool 2)]
    [emitted-known : (__tl_dyn-array bool) (__tl_make-array bool 2)]
    [emitted-gp : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    [emitted-xmm : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    (set! (array-ref scc-id 0) 0)
    (set! (array-ref scc-id 1) 1)
    (set! (array-ref scc-needs 0) true)
    (set! (array-ref scc-needs 1) true)
    (let
      [ctx : i64
        (x64_ipra.mir-ipra-stream-fold-ctx-new
          (unsafe
            (__tl_array-data scc-needs))
          (unsafe
            (__tl_array-data scc-gp))
          (unsafe
            (__tl_array-data scc-xmm))
          (unsafe
            (__tl_array-data scc-fail))
          (unsafe
            (__tl_array-data fn-seen))
          (unsafe
            (__tl_array-data has-tail))
          (unsafe
            (__tl_array-data sym-cell))
          (unsafe
            (__tl_array-data scc-id))
          (unsafe
            (__tl_array-data emitted-known))
          (unsafe
            (__tl_array-data emitted-gp))
          (unsafe
            (__tl_array-data emitted-xmm)))]
      ;; Wave 0: fold `_tl_leaf_a` from the final text.
      (x64_ipra.mir-ipra-stream-fold-ctx-set-batch! ctx 0 1)
      (x64_ipra.mir-ipra-fold-text! ctx (& asm) state)
      (test.assert-true
        (and
          (array-ref fn-seen 0)
          (not (array-ref fn-seen 1))
          (not (array-ref scc-fail 0))
          (= (array-ref scc-gp 0) 1)
          (= (array-ref scc-xmm 0) 8))
        "text fold extracts exact _tl_leaf_a masks and skips out-of-batch functions")
      ;; Publish `_tl_leaf_a` emitted clobbers, then fold wave 1 (`_tl_caller_b`).
      (set! (array-ref emitted-known 0) true)
      (set! (array-ref emitted-gp 0) (array-ref scc-gp 0))
      (set! (array-ref emitted-xmm 0) (array-ref scc-xmm 0))
      (x64_ipra.mir-ipra-stream-fold-ctx-set-batch! ctx 1 2)
      (x64_ipra.mir-ipra-fold-text! ctx (& asm) state)
      (test.assert-true
        (and
          (array-ref fn-seen 1)
          (not (array-ref scc-fail 1))
          (= (array-ref scc-gp 1) (bit-or 1 (bit-or (shl 1 3) (shl 1 10))))
          (= (array-ref scc-xmm 1) 8))
        "text fold unions callee clobbers + caller writes across waves"))))

(test
  mir-ipra-fold-text-soundness-fail-closed
  (test.assert-true
    (mir-ipra-test-fold-single-fn-fails?
      "    je .Lok; movq $1, %r8\n    movq %rdi, %rax\n.Lok:\n")
    "streaming fold fails closed on multi-statement branch line")
  (test.assert-true
    (mir-ipra-test-fold-single-fn-fails? "    pushq %rbx; movq $1, %r8\n")
    "streaming fold fails closed on multi-statement push line")
  (test.assert-true
    (mir-ipra-test-fold-single-fn-fails? "    movq $1, %rax; movq $2, %r8\n")
    "streaming fold fails closed on multi-statement mov line")
  (test.assert-true
    (mir-ipra-test-fold-single-fn-fails? "foo: movq $1, %r8; bar:\n")
    "streaming fold fails closed on multi-statement label line")
  (test.assert-true
    (mir-ipra-test-fold-single-fn-fails?
      "    jfoo .Lok\n    movq %rdi, %rax\n.Lok:\n")
    "streaming fold fails closed on unknown j* mnemonic"))

(test
  mir-ipra-indirect-calls-and-sys-clobbers-fail-closed
  ;; Indirect calls report full caller-saved GP + XMM clobbers; mir-op-sys
  ;; reports exact implicit GP clobbers (syscall: rax/rcx/r11, cpuid:
  ;; rax/rbx/rcx/rdx, xgetbv: rax/rdx) and 0 XMM clobbers.
  (let
    [b-call-r (mir_obj.mir-fn-builder-new)]
    [b-call-m (mir_obj.mir-fn-builder-new)]
    [b-syscall (mir_obj.mir-fn-builder-new)]
    [b-cpuid (mir_obj.mir-fn-builder-new)]
    [b-xgetbv (mir_obj.mir-fn-builder-new)]
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b-call-r)
      mir_obj.mir-op-call-r
      8
      0
      0
      11
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b-call-m)
      mir_obj.mir-op-call-m
      8
      0
      0
      11
      mir_obj.mir-no-reg
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b-syscall)
      mir_obj.mir-op-sys
      0
      0
      0
      0
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b-cpuid)
      mir_obj.mir-op-sys
      0
      1
      0
      0
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b-xgetbv)
      mir_obj.mir-op-sys
      0
      2
      0
      0
      0
      0
      0
      0)
    (test.assert-i64-eq
      (clobber-gp (& b-call-r))
      0x0fc7
      "call-r clobbers all caller-saved GP regs")
    (test.assert-i64-eq
      (clobber-xmm (& b-call-r))
      0xffff
      "call-r clobbers all XMM regs")
    (test.assert-i64-eq
      (clobber-gp (& b-call-m))
      0x0fc7
      "call-m clobbers all caller-saved GP regs")
    (test.assert-i64-eq
      (clobber-xmm (& b-call-m))
      0xffff
      "call-m clobbers all XMM regs")
    (test.assert-i64-eq
      (clobber-gp (& b-syscall))
      0x0803
      "syscall clobbers rax/rcx/r11")
    (test.assert-i64-eq
      (clobber-xmm (& b-syscall))
      0
      "syscall clobbers 0 XMM regs")
    (test.assert-i64-eq
      (clobber-gp (& b-cpuid))
      0x000f
      "cpuid clobbers rax/rbx/rcx/rdx")
    (test.assert-i64-eq
      (clobber-gp (& b-xgetbv))
      0x0005
      "xgetbv clobbers rax/rdx"))
  ;; mir-op-sys cc=3 (TLS load) and cc=4 (TLS store) report exact GP clobbers
  ;; with 0 XMM clobbers, including shared-object %rax scratch.
  (let
    [b-tls-ld (mir_obj.mir-fn-builder-new)]
    [b-tls-st-lin (mir_obj.mir-fn-builder-new)]
    [b-tls-st-win (mir_obj.mir-fn-builder-new)]
    [b-tls-st-so (mir_obj.mir-fn-builder-new)]
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b-tls-ld)
      mir_obj.mir-op-sys
      8
      3
      0
      0
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b-tls-st-lin)
      mir_obj.mir-op-sys
      8
      4
      0
      7
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b-tls-st-win)
      mir_obj.mir-op-sys
      8
      4
      0
      1
      0
      0
      1
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b-tls-st-so)
      mir_obj.mir-op-sys
      8
      4
      0
      7
      0
      0
      4
      0)
    (test.assert-i64-eq
      (clobber-gp (& b-tls-ld))
      0x0001
      "TLS load clobbers only %rax")
    (test.assert-i64-eq
      (clobber-xmm (& b-tls-ld))
      0
      "TLS load clobbers 0 XMM regs")
    (test.assert-i64-eq
      (clobber-gp (& b-tls-st-lin))
      0x0880
      "Linux TLS store clobbers %r11 and %rdi")
    (test.assert-i64-eq
      (clobber-gp (& b-tls-st-win))
      0x0802
      "Win64 TLS store clobbers %r11 and %rcx")
    (test.assert-i64-eq
      (clobber-gp (& b-tls-st-so))
      0x0881
      "shared-object TLS store also clobbers %rax scratch")
    (test.assert-i64-eq
      (clobber-xmm (& b-tls-st-so))
      0
      "TLS store clobbers 0 XMM regs"))
  ;; rep-stosq and atomic ops report exact GP clobbers and 0 XMM clobbers.
  (let
    [b-stosq (mir_obj.mir-fn-builder-new)]
    [b-xchg (mir_obj.mir-fn-builder-new)]
    [b-ladd (mir_obj.mir-fn-builder-new)]
    [b-xadd (mir_obj.mir-fn-builder-new)]
    [b-cas (mir_obj.mir-fn-builder-new)]
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b-stosq)
      mir_obj.mir-op-rep-stosq
      0
      0
      0
      0
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b-xchg)
      mir_obj.mir-op-atomic
      8
      0
      6
      7
      mir_obj.mir-no-reg
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b-ladd)
      mir_obj.mir-op-atomic
      8
      1
      6
      7
      mir_obj.mir-no-reg
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b-xadd)
      mir_obj.mir-op-atomic
      8
      2
      0
      7
      mir_obj.mir-no-reg
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b-cas)
      mir_obj.mir-op-atomic
      8
      3
      8
      1
      mir_obj.mir-no-reg
      0
      0
      0)
    (test.assert-i64-eq
      (clobber-gp (& b-stosq))
      0x0082
      "rep stosq clobbers rcx/rdi")
    (test.assert-i64-eq
      (clobber-xmm (& b-stosq))
      0
      "rep stosq clobbers 0 XMM regs")
    (test.assert-i64-eq
      (clobber-gp (& b-xchg))
      0x0040
      "atomic xchg clobbers its reg operand")
    (test.assert-i64-eq
      (clobber-gp (& b-ladd))
      0
      "atomic lock add clobbers 0 GP regs")
    (test.assert-i64-eq
      (clobber-gp (& b-xadd))
      0x0001
      "atomic lock xadd clobbers its reg operand")
    (test.assert-i64-eq
      (clobber-gp (& b-cas))
      0x0001
      "atomic lock cmpxchg clobbers rax only")
    (test.assert-i64-eq
      (clobber-xmm (& b-cas))
      0
      "atomic ops clobber 0 XMM regs"))
  ;; Recording a fail-closed MIR summary marks scc-fail so callers fail closed.
  (let
    [sym-map : backend_string_i64_map.Map
      (backend_string_i64_map.with-capacity 2)]
    [_ins0 : unit
      (backend_string_i64_map.insert-ref! (&mut sym-map) "_tl_indirect_fn" 0)]
    [sym-cell : (__tl_dyn-array backend_string_i64_map.Map)
      (__tl_make-array sym-map)]
    [scc-id : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    [scc-needs : (__tl_dyn-array bool) (__tl_make-array bool 1)]
    [scc-gp : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    [scc-xmm : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    [scc-fail : (__tl_dyn-array bool) (__tl_make-array bool 1)]
    [fn-seen : (__tl_dyn-array bool) (__tl_make-array bool 1)]
    [has-tail : (__tl_dyn-array bool) (__tl_make-array bool 1)]
    [emitted-known : (__tl_dyn-array bool) (__tl_make-array bool 1)]
    [emitted-gp : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    [emitted-xmm : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (set! (array-ref scc-needs 0) true)
    (let
      [ctx : i64
        (x64_ipra.mir-ipra-stream-fold-ctx-new
          (unsafe
            (__tl_array-data scc-needs))
          (unsafe
            (__tl_array-data scc-gp))
          (unsafe
            (__tl_array-data scc-xmm))
          (unsafe
            (__tl_array-data scc-fail))
          (unsafe
            (__tl_array-data fn-seen))
          (unsafe
            (__tl_array-data has-tail))
          (unsafe
            (__tl_array-data sym-cell))
          (unsafe
            (__tl_array-data scc-id))
          (unsafe
            (__tl_array-data emitted-known))
          (unsafe
            (__tl_array-data emitted-gp))
          (unsafe
            (__tl_array-data emitted-xmm)))]
      (x64_ipra.mir-ipra-record-function-summary! ctx 0 0 0x0fc7 0xffff true)
      (test.assert-true
        (and
          (array-ref fn-seen 0)
          (array-ref scc-fail 0)
          (= (array-ref scc-gp 0) 0x0fc7)
          (= (array-ref scc-xmm 0) 0xffff)
          (=
            (x64_ipra.mir-ipra-lookup-callee-clobber ctx "_tl_indirect_fn" 1)
            -1))
        "fail-closed MIR summary marks scc-fail and refuses exact lookup"))))

(test
  mir-ipra-asm-scanner-soundness
  (let
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [leaf-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "_tl_leaf:\n    .cfi_startproc\n    movl $1, %eax\n    addq %rdi, %r10\n    xorps %xmm2, %xmm2\n    movq %r10, -8(%rsp)\n    ret\n    .cfi_endproc\n"
        false
        state)]
    [idiv-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    cqto\n    idivq %rcx\n    ret\n"
        false
        state)]
    [imul2-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    imulq %rdi, %rsi\n    ret\n" false state)]
    [imul1-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    imulq %rcx\n    ret\n" false state)]
    [abort-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    cmpq %rsi, %rdi\n    jb .Lok\n    call .L_tl_abort_tl_oob_abort_at\n.Lok:\n    movq %rdi, %rax\n    ret\n"
        false
        state)]
    [syscall-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    syscall\n    ret\n" false state)]
    [unknown-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    foobarq %rdi, %rax\n    ret\n" false state)]
    [vgather-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    vgatherdps %ymm2, (%rdi,%ymm1,4), %ymm0\n    ret\n"
        false
        state)]
    [switch-ok-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    jmp *(%r10)\n" false state)]
    [tail-ind-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    jmp *%r11\n" true state)]
    [movsq-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    movsq\n    ret\n" false state)]
    [movsb-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    movsb\n    ret\n" false state)]
    [movsbq-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    movsbq (%rdi), %r8\n    ret\n" false state)]
    [semi-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "    nop; movq $1, %r8\n    ret\n" false state)]
    [semi-label-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body "foo: movq $1, %r8; bar:\n    ret\n" false state)]
    [jcc-local-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    testq %rdi, %rdi\n    je .Ldone\n    jne 1f\n1:\n.Ldone:\n    ret\n"
        false
        state)]
    [jcc-nonlocal-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    testq %rdi, %rdi\n    je _tl_other\n    ret\n"
        false
        state)]
    [jcc-tail-merge-acc : x64_ipra.MirIpraClobberAcc
      (mir-ipra-test-scan-body
        "    testq %rdi, %rdi\n    jne .L_tl_tail_1\n    ret\n"
        false
        state)]
    (test.assert-true
      (and (not leaf-acc.fail-closed?) (= leaf-acc.gp 1025) (= leaf-acc.xmm 4))
      "leaf asm scanner extracts exact GP {rax,r10} and XMM {xmm2} masks")
    (test.assert-true
      (and (not idiv-acc.fail-closed?) (= idiv-acc.gp 5))
      "idivq clobbers implicit {rax,rdx}")
    (test.assert-true
      (and (not imul2-acc.fail-closed?) (= imul2-acc.gp 64))
      "2-op imulq writes only destination register")
    (test.assert-true
      (and (not imul1-acc.fail-closed?) (= imul1-acc.gp 5))
      "1-op imulq writes implicit {rax,rdx}")
    (test.assert-true
      (and (not abort-acc.fail-closed?) (= abort-acc.gp 1) (= abort-acc.xmm 0))
      "noreturn abort call does not fail closed")
    (test.assert-true
      (and
        syscall-acc.fail-closed?
        unknown-acc.fail-closed?
        vgather-acc.fail-closed?)
      "syscall, unrecognized mnemonics, and vgather fail closed")
    (test.assert-true
      (and (not switch-ok-acc.fail-closed?) tail-ind-acc.fail-closed?)
      "jmp * fails closed iff function contains TailCallIndirect")
    (test.assert-true
      (and
        (not movsq-acc.fail-closed?)
        (= movsq-acc.gp 192)
        (not movsb-acc.fail-closed?)
        (= movsb-acc.gp 192)
        (not movsbq-acc.fail-closed?)
        (= movsbq-acc.gp 256))
      "non-rep movsb/movsq clobber {rsi,rdi} while movsbq writes only dst")
    (test.assert-true
      (and semi-acc.fail-closed? semi-label-acc.fail-closed?)
      "semicolon statement separator fails closed anywhere on a non-comment line")
    (test.assert-true
      (and
        (not jcc-local-acc.fail-closed?)
        (= jcc-local-acc.gp 0)
        (= jcc-local-acc.xmm 0)
        jcc-nonlocal-acc.fail-closed?
        jcc-tail-merge-acc.fail-closed?)
      "conditional jumps require intra-function local target; non-local and .L_tl_tail_ fail closed")))