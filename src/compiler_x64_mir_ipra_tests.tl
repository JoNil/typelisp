;; compiler_x64_mir_ipra_tests.tl - Unit tests for the registers a function changes.
(import compiler_backend_copy_thunks as be_copy)
(import compiler_x64_mir_effects as fx)
(import compiler_x64_mir_ipra as x64_ipra)
(import compiler_x64_mir_object as mir_obj)
(import compiler_backend_state as be_state)
(import compiler_intern as ci)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as backend_string_i64_map)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.test)

(define (clobber-gp [b : (& mir_obj.MirFnBuilder)]) : i64
  (bit-and (fx.mir-clobbers b 0 b.instrs.len) 0xffff))

(define (clobber-xmm [b : (& mir_obj.MirFnBuilder)]) : i64
  (bit-and (shr (fx.mir-clobbers b 0 b.instrs.len) 16) 0xffff))

;; Register the thunk `key` as number `index` and compare the registers it changes.
(define (check-copy-thunk-mask
  [state : be_state.CompilerBackendState]
  [index : i64]
  [key : String]
  [mask : i64]) : unit
  (test.assert-true
    (string.eq
      (be_copy.compiler-backend-copy-thunk-register
        (string.copy (& key))
        "    movups (%rax), %xmm2\n"
        state)
      (str_cat.str-cat "tl_copy_chunks_" (string.int->string index)))
    "copy thunks are numbered in order")
  (test.assert-i64-eq
    (be_state.compiler-backend-state-copy-thunk-xmm-mask state index)
    mask
    key))

(test
  mir-ipra-copy-thunk-xmm-mask
  (let
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (check-copy-thunk-mask state 0 "64|%rax|%rdx|0|%xmm2" 4)
    (check-copy-thunk-mask state 1 "48|%r10|%r11|8|%xmm11" 2048)
    ;; A rotating key changes one register for each 16 bytes, at most four.
    (check-copy-thunk-mask state 2 "24|%rax|%rdx|0|%xmm2-5" 4)
    (check-copy-thunk-mask state 3 "32|%rax|%rdx|0|%xmm2-5" 12)
    (check-copy-thunk-mask state 4 "48|%rax|%rdx|0|%xmm2-5" 28)
    (check-copy-thunk-mask state 5 "64|%rax|%rdx|0|%xmm2-5" 60)
    ;; A size that is not a number has no known mask.
    (check-copy-thunk-mask state 6 "bad|%rax|%rdx|0|%xmm2-5" -1)
    (test.assert-i64-eq
      (be_state.compiler-backend-state-copy-thunk-xmm-mask state 99)
      -1
      "an unknown copy thunk has no known mask")))

(test
  mir-ipra-indirect-calls-and-sys-clobbers-fail-closed
  ;; Indirect calls report full caller-saved GP, XMM and opmask clobbers; mir-op-sys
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
      (shr (fx.mir-clobbers (& b-call-r) 0 1) 32)
      0xff
      "call-r clobbers all opmasks")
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
    [scc-gp : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    [scc-xmm : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    [scc-fail : (__tl_dyn-array bool) (__tl_make-array bool 1)]
    [fn-seen : (__tl_dyn-array bool) (__tl_make-array bool 1)]
    [emitted-known : (__tl_dyn-array bool) (__tl_make-array bool 1)]
    [emitted-gp : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    [emitted-xmm : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (let
      [ctx : i64
        (x64_ipra.mir-ipra-context-new
          (unsafe
            (__tl_array-data scc-gp))
          (unsafe
            (__tl_array-data scc-xmm))
          (unsafe
            (__tl_array-data scc-fail))
          (unsafe
            (__tl_array-data fn-seen))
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