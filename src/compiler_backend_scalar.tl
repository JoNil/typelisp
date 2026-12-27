;; compiler_backend_scalar.tl - Scalar operand, frame-slot, copy and cast emission.
(import compiler_backend_div_magic as be_div)
(import compiler_backend_operands as be_operand)
(import compiler_backend_program_facts as be_facts)
(import compiler_backend_state as be_state)
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.io)
(import stdlib.fs)
(import compiler_ir_types)
(import compiler_ast_types)
(import compiler_builtin_ids as cbi)
(import compiler_diagnostic)
(import compiler_optimize)
(import compiler_abi)
(import compiler_tli_types as tli)
(import compiler_regalloc)
(import compiler_liveness)
(import stdlib.text_buf)
(import compiler_machine_x64 as mx)
(import compiler_x64_mir_debug as mir_dbg)
(import compiler_x64_mir_object as mir_obj)
(import compiler_intern as ci)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as backend_string_i64_map)

;; Block labels are interned ids, so their maps are integer-keyed.
(import (hashmap.hashmap i64 i64) as backend_label_i64_map)
(import stdlib.string)
(import compiler_str_cat as str_cat)
(import stdlib.option)
(import (option.option i64) as option_i64)
(import compiler_owned_view as owned_view)

(define (asm1 [prefix : (& str)] [operand : (& str)]) : String
  (str_cat.str-cat prefix operand "\n"))

(define (asm2 [prefix : (& str)] [src : (& str)] [dst : (& str)]) : String
  (str_cat.str-cat prefix src ", " dst "\n"))

(define (asm2-op [op : (& str)] [src : (& str)] [dst : (& str)]) : String
  (str_cat.str-cat (str_cat.str-cat "    " op " ") src ", " dst "\n"))

(define (backend-err [message : String]) : be_state.ResultCompilerBackend
  (Err (box (compiler_diagnostic.compiler-diagnostic-at-start "" message))))

;; Emission and exclusion arrays sometimes need an owned spelling while the
;; caller still needs its register. GP ids have static spellings.
(define (compiler-backend-register-spelling [reg : (& str)]) : String
  (let
    [id : i64 (compiler_abi.compiler-abi-gp-register-id-from-spelling reg)]
    (if (= id compiler_abi.compiler-reg-id-invalid)
      (string.copy reg)
      (compiler_abi.compiler-abi-register-spelling id))))

;; Use the machine register table for the common wide forms. Keep the operand
;; helper's narrow widths and its diagnostics for unsupported registers and sizes.
(define (compiler-backend-register-part [reg : (& str)] [size : i64]) : String
  (let
    [id : i64 (compiler_abi.compiler-abi-gp-register-id-from-spelling reg)]
    (if (or
      (= id compiler_abi.compiler-reg-id-invalid)
      (= id compiler_abi.compiler-reg-id-rsp))
      (be_operand.compiler-backend-reg-part (string.copy reg) size)
      (cond
        [(= size 8) (compiler_abi.compiler-abi-register-spelling id)]
        [(= size 4) (mx.compiler-machine-x64-register-name (W32) id)]
        [else
          (be_operand.compiler-backend-reg-part
            (compiler_abi.compiler-abi-register-spelling id)
            size)]))))

;; Reserve enough space for either group-home mode. Functions with exposed
;; group addresses need the canonical pair region, with word0 at base and
;; word1 at base+8; without exposed groups only word1 leaves the var region, in
;; the compact map. Both regions are dense: one word per group var in the
;; compact map, two per group var in the canonical pair region, indexed by the
;; dense per-function group rank rather than by the raw var id.
(define (compiler-backend-frame-slots-with-groups
  [vars : i64]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [backend-state : be_state.CompilerBackendState]) : i64
  (+
    (be_operand.compiler-backend-frame-slots vars assignments backend-state)
    (compiler-backend-group-pair-reserve backend-state)))

(define (compiler-backend-win64-xmm-callee-slot-offset
  [backend-state : be_state.CompilerBackendState]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [vars : i64]
  [idx : i64]) : i64
  (-
    0
    (*
      8
      (+
        (be_operand.compiler-backend-round-up-even-slots
          (+
            vars
            (be_operand.compiler-backend-win64-gp-callee-save-prefix
              backend-state
              assignments)))
        (* 2 (+ idx 1))))))

(define (compiler-backend-win64-xmm-callee-slot
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [vars : i64]
  [idx : i64]
  [backend-state : be_state.CompilerBackendState]) : String
  (be_operand.compiler-backend-frame-offset-with-backend-state
    backend-state
    (compiler-backend-win64-xmm-callee-slot-offset
      backend-state
      assignments
      vars
      idx)))

;; Known entry producers mark large subtractions without another allocation.
;; The late record sink consumes the fact after ordinary subtraction analyses.
;; Unmarked/unknown decrements retain the conservative 4096-byte threshold.
(define (compiler-backend-emit-stack-sub
  [target-policy : be_state.CompilerBackendTargetPolicy]
  [frame : i64]) : String
  (if (= frame 0)
    ""
    (if target-policy.stack-probe
      (if (>= frame 4096)
        (str_cat.str-cat
          "    movl $"
          (string.int->string frame)
          ", %eax\n    callq __chkstk\n    subq %rax, %rsp\n")
        (str_cat.str-cat "    subq $" (string.int->string frame) ", %rsp\n"))
      (str_cat.str-cat
        (if (> frame 4096)
          "# tl-stack-entry\n    subq $"
          "    subq $")
        (string.int->string frame)
        ", %rsp\n"))))

(define (compiler-backend-emit-windows-seh-proc
  [target : be_state.CompilerBackendTarget]
  [symbol : (& symbol str)]) : String
  (if (be_state.compiler-backend-target-seh-unwind? target)
    (str_cat.str-cat ".seh_proc " symbol "\n")
    ""))

(define (compiler-backend-emit-windows-seh-push-rbp
  [target : be_state.CompilerBackendTarget]) : String
  (if (be_state.compiler-backend-target-seh-unwind? target)
    "    .seh_pushreg %rbp\n"
    ""))

(define (compiler-backend-emit-windows-seh-set-rbp
  [target : be_state.CompilerBackendTarget]) : String
  (if (be_state.compiler-backend-target-seh-unwind? target)
    "    .seh_setframe %rbp, 0\n"
    ""))

(define (compiler-backend-emit-win64-xmm-callee-regs-at
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [vars : i64]
  [frame : i64]
  [idx : i64]
  [step : i64]
  [saving : bool]
  [backend-state : be_state.CompilerBackendState]) : String
  (if (or
    (< idx 0)
    (>=
      idx
      (compiler_abi.compiler-abi-callee-saved-xmm-register-count
        (Windows)
        (Internal))))
    ""
    (let
      [reg-id : i64
        (compiler_abi.compiler-abi-callee-saved-xmm-register-id
          (Windows)
          (Internal)
          idx)]
      [reg : String (compiler_abi.compiler-abi-register-spelling reg-id)]
      [tail : String
        (compiler-backend-emit-win64-xmm-callee-regs-at
          assignments
          vars
          frame
          (+ idx step)
          step
          saving
          backend-state)]
      (if (be_operand.compiler-backend-callee-needs-save?
        backend-state
        assignments
        reg-id)
        (if saving
          (let
            [slot-offset : i64
              (compiler-backend-win64-xmm-callee-slot-offset
                backend-state
                assignments
                vars
                idx)]
            [unwind-offset : i64 (+ frame slot-offset)]
            [save-line : String
              (asm2
                "    movdqu "
                reg
                (&
                  (be_operand.compiler-backend-frame-offset-with-backend-state
                    backend-state
                    slot-offset)))]
            [unwind-line : String
              (asm2
                "    .seh_savexmm "
                reg
                (& (string.int->string unwind-offset)))]
            (str_cat.str-cat save-line unwind-line tail))
          (str_cat.str-cat
            "    movdqu "
            (compiler-backend-win64-xmm-callee-slot
              assignments
              vars
              idx
              backend-state)
            ", "
            reg
            "\n"
            tail))
        tail))))

(define (compiler-backend-emit-save-win64-xmm-callee-regs
  [target : be_state.CompilerBackendTarget]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [vars : i64]
  [frame : i64]
  [backend-state : be_state.CompilerBackendState]) : String
  (if (>
    (compiler_abi.compiler-abi-callee-saved-xmm-register-count
      (be_state.compiler-backend-target-abi target)
      (Internal))
    0)
    (compiler-backend-emit-win64-xmm-callee-regs-at
      assignments
      vars
      frame
      0
      1
      true
      backend-state)
    ""))

(define (compiler-backend-emit-windows-seh-prologue-tail
  [target : be_state.CompilerBackendTarget]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [vars : i64]
  [frame : i64]
  [end-prologue : bool]
  [backend-state : be_state.CompilerBackendState]) : String
  (if (be_state.compiler-backend-target-seh-unwind? target)
    (str_cat.str-cat
      (if (> frame 0)
        (asm1 "    .seh_stackalloc " (& (string.int->string frame)))
        "")
      (compiler-backend-emit-win64-xmm-callee-regs-at
        assignments
        vars
        frame
        0
        1
        true
        backend-state)
      (if end-prologue
        "    .seh_endprologue\n"
        ""))
    ""))

(define (compiler-backend-emit-function-entry
  [target-policy : be_state.CompilerBackendTargetPolicy]
  [symbol : (& str)]
  [frame : i64]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [vars : i64]
  [describe-saves : bool]
  [backend-state : be_state.CompilerBackendState]) : String
  (let
    [target : be_state.CompilerBackendTarget target-policy.target]
    (str_cat.str-cat
      (compiler-backend-emit-windows-seh-proc target symbol)
      symbol
      (if (and
        (be_state.compiler-backend-state-debug-info? backend-state)
        target-policy.linux)
        ":\n    .cfi_startproc\n    pushq %rbp\n    .cfi_def_cfa_offset 16\n    .cfi_offset %rbp, -16\n"
        ":\n    pushq %rbp\n")
      (compiler-backend-emit-windows-seh-push-rbp target)
      "    movq %rsp, %rbp\n"
      (if (and
        (be_state.compiler-backend-state-debug-info? backend-state)
        target-policy.linux)
        "    .cfi_def_cfa_register %rbp\n"
        "")
      ;; A described prologue names no frame register (see
      ;; compiler-backend-windows-framed-describe-saves?) and leaves its end
      ;; marker to compiler-backend-windows-framed-save-splice.
      (if describe-saves
        ""
        (compiler-backend-emit-windows-seh-set-rbp target))
      (compiler-backend-emit-stack-sub target-policy frame)
      (compiler-backend-emit-windows-seh-prologue-tail
        target
        assignments
        vars
        frame
        (not describe-saves)
        backend-state))))

;; True once a branch terminator has already emitted its emergency restore INLINE
;; (right after the flag-setting compare/test, before the conditional jumps) -- so
;; the per-instruction emergency-wrap must NOT append a trailing restore after the
;; branch. A trailing restore would land after the jumps (dead code when both edges
;; jump away, e.g. critical-edge phi blocks), leaving the scavenged register's
;; live-out value never restored. Owned by the active function and consumed by
;; emergency-wrap.
;; The clang-shaped signed-divmod SRC keeps %r10 as its normal free fallback,
;; but a saturated site must not emergency-borrow it.  %r10 is also the generic
;; staging fallback immediately after divmod; restoring an emergency-owned %r10
;; there makes the emitted restore target-dependent (Win64 and SysV have
;; different occupied pools) and leaves a redundant reload on Win64.  This flag
;; affects only the emergency tier -- a genuinely free %r10 remains the
;; preferred choice.
;; One emergency slot must preserve the widest physical register bank the
;; current backend can expose. GP saves use the first 8 bytes; XMM-family saves
;; use 16/32/64 bytes in scalar/AVX2/AVX-512 mode respectively.
(define (compiler-backend-emergency-slot-size) : i64
  64)

(define (compiler-backend-cycle-temp-use-slots!
  [function-state : be_state.CompilerBackendFunctionState]
  [count : i64]) : unit
  (if (>
    count
    (be_state.compiler-backend-function-scratch-i64
      function-state
      be_state.compiler-backend-scratch-i64-cycle-temp-used-count))
    (be_state.compiler-backend-function-scratch-set-i64!
      function-state
      be_state.compiler-backend-scratch-i64-cycle-temp-used-count
      count)
    unit))

(define (compiler-backend-cycle-temp-slot-offset
  [function-state : be_state.CompilerBackendFunctionState]
  [index : i64]) : i64
  (compiler-backend-cycle-temp-use-slots! function-state (+ index 1))
  (-
    (be_state.compiler-backend-function-scratch-i64
      function-state
      be_state.compiler-backend-scratch-i64-cycle-temp-base-offset)
    (* 8 index)))

(define (compiler-backend-cycle-temp-slot-with-backend-state
  [backend-state : be_state.CompilerBackendState]
  [index : i64]) : String
  (be_operand.compiler-backend-frame-offset-with-backend-state
    backend-state
    (compiler-backend-cycle-temp-slot-offset
      (be_state.compiler-backend-state-function-state backend-state)
      index)))

(define (compiler-backend-emergency-reg-offset
  [function-state : be_state.CompilerBackendFunctionState]
  [index : i64]) : i64
  (-
    (be_state.compiler-backend-function-scratch-i64
      function-state
      be_state.compiler-backend-scratch-i64-emergency-slot-offset)
    (* (compiler-backend-emergency-slot-size) index)))

;; ============================================================================
;; T1-6 (b): frame-free emergency scratch saves.
;;
;; The address/global-materialisation sites hand the scavenger a fixed
;; preferred scratch (`%r10` for a base, `%r9` for a length, ...). When the
;; occupancy at that point leaves NO free, non-excluded, caller-saved register,
;; the scavenger borrows an occupied one and `compiler-backend-emergency-wrap`
;; brackets the instruction with a save/restore. Saving to a 64-byte FRAME slot
;; names a frame slot, and naming a frame slot is exactly what forces a
;; function to have a frame at all: a call-free leaf would pay a `subq`/`addq`
;; of %rsp on every call for one `movq %r9,(%rsp)` pair.
;;
;; Park the value in a free XMM register instead. `movq %rGP, %xmmN` /
;; `movq %xmmN, %rGP` is the same two instructions, touches no memory, needs no
;; slot -- so the function keeps a dead slot region and (with T1-6 (a) or the
;; existing bare-frame rule) no stack adjustment at all.
;;
;; The park register must be provably untouched between the save and the
;; restore, which bracket ONE instruction's emission. Four conditions give that:
;;   * the pool is {%xmm4, %xmm5}. Those two spellings appear nowhere in the
;;     emitters except in the scavenge candidate pool, so the only ways they can
;;     reach the text are the register allocator's plan and the XMM scavenger;
;;   * the PLAN never homes a value in that family anywhere in this function
;;     (`scavenge-plan-reg-mask`, which folds vec ids onto their xmm sibling, so
;;     a ymm/zmm home is caught too) -- this rules out the allocator;
;;   * the bit is added to the instruction's RESERVED mask the moment it is
;;     picked, so a later XMM scavenge inside the same instruction cannot pick
;;     it -- this rules out the scavenger;
;;   * it is free in the occupancy mask at this point.
;; Scalar mode only: in AVX2/AVX-512 bodies a legacy-SSE `movq` next to VEX code
;; would pay an AVX/SSE transition, and those bodies have live wide registers
;; anyway. Win64 keeps the frame slot (its own callee-save discipline for
;; %xmm6.. is unrelated, but the parking pool is not worth two ABIs of proof).
(define compiler-backend-emergency-park-candidate-count : i64
  2)

(define (compiler-backend-emergency-park-candidate [index : i64]) : i64
  (if (= index 0)
    (compiler_abi.compiler-abi-xmm-register-id 4)
    (compiler_abi.compiler-abi-xmm-register-id 5)))

;; A borrowed register the bracketed text provably leaves alone.
;;
;; The scavenger enqueues the emergency save when it hands the register out,
;; before the instruction is emitted -- and the instruction often turns out not
;; to use the scratch at all (a fused address whose base already had a register
;; home, say), leaving a save/restore pair around text that never writes the
;; register. Three facts make dropping such a pair provable from the text alone:
;;
;;   * no spelling of the register appears in the text (for %rax..%rdx that
;;     includes the high-byte form);
;;   * the register is %r8..%r15, which no x86-64 instruction touches
;;     IMPLICITLY; or it is a legacy register (%rax/%rdx feed mul/div/cqto,
;;     %rcx/%rsi/%rdi the string, loop and %cl-less forms, %rbp leave/enter)
;;     and every line of the text is one compiler-backend-emergency-line-explicit?
;;     classifies as naming every register it touches. %rsp is never borrowed;
;;   * the text contains no `call` (the substring also covers `syscall`): a
;;     callee may clobber any caller-saved register without naming it.
;;
;; Then the value the wrap would have preserved is still there when the wrap
;; ends. Dropping the pair is strictly better than emitting it: two fewer
;; instructions, and no frame slot named for a save that was never needed.
(define (compiler-backend-emergency-reg-untouched-by-text?
  [text : (& text str)]
  [reg : i64]) : bool
  (and
    (compiler-backend-emergency-text-park-allowed? text)
    (>= reg compiler_abi.compiler-reg-id-rax)
    (<= reg compiler_abi.compiler-reg-id-r15)
    (not (= reg compiler_abi.compiler-reg-id-rsp))
    (let
      [name : String (compiler_abi.compiler-abi-register-spelling reg)]
      [high : String
        (cond
          [(= reg compiler_abi.compiler-reg-id-rax) "%ah"]
          [(= reg compiler_abi.compiler-reg-id-rbx) "%bh"]
          [(= reg compiler_abi.compiler-reg-id-rcx) "%ch"]
          [(= reg compiler_abi.compiler-reg-id-rdx) "%dh"]
          [else ""])]
      (and
        (not (be_operand.compiler-backend-string-contains? text name))
        (not
          (be_operand.compiler-backend-string-contains?
            text
            (compiler-backend-register-part name 4)))
        (not
          (be_operand.compiler-backend-string-contains?
            text
            (compiler-backend-register-part name 2)))
        (not
          (be_operand.compiler-backend-string-contains?
            text
            (compiler-backend-register-part name 1)))
        (or
          (string.eq high "")
          (not (be_operand.compiler-backend-string-contains? text high)))
        (or
          (>= reg compiler_abi.compiler-reg-id-r8)
          (compiler-backend-emergency-text-explicit? text))))))

;; Does every line of `text` name every general-purpose register it reads or
;; writes? Labels qualify; any other line must be an instruction
;; compiler-backend-emergency-line-explicit? accepts.
(define (compiler-backend-emergency-text-explicit? [text : (& text str)]) : bool
  (let
    [len : i64 (string.string-length text)]
    [start : i64 0]
    [ok : bool true]
    (while (and ok (< start len))
      (let
        [end : i64 start]
        (while (and (< end len) (not (= (string.string-ref text end) '\n')))
          (+= end 1))
        (set! ok (compiler-backend-emergency-line-explicit? text start end))
        (set! start (+ end 1))))
    ok))

;; Is the mnemonic at [start, start + len) ROOT, or ROOT plus one size suffix?
(define (compiler-backend-emergency-mnemonic-is?
  [text : (& text str)]
  [start : i64]
  [len : i64]
  [root : (& root str)]) : bool
  (let
    [root-len : i64 (string.string-length root)]
    (and
      (be_operand.compiler-backend-string-prefix-at? text root start)
      (or
        (= len root-len)
        (and
          (= len (+ root-len 1))
          (let
            [c : char (string.string-ref text (+ start root-len))]
            (or (= c 'b') (= c 'w') (= c 'l') (= c 'q'))))))))

;; One line of bracketed text whose register effects are all spelled out: blank,
;; a label, or an instruction from a fixed list none of whose forms has an
;; implicit general-purpose operand at the operand count it is written with.
;; Zero-operand forms (cqto, the string ops, leave, rdtsc, ...) and one-operand
;; mul/imul/div/idiv are absent, as are cmpxchg, mulx, xchg, loop, jrcxz and every
;; prefix (rep, lock): the line is then unclassified and the park is kept.
(define (compiler-backend-emergency-line-explicit?
  [text : (& text str)]
  [line-start : i64]
  [line-end : i64]) : bool
  (let
    [start : i64 line-start]
    (while (and
      (< start line-end)
      (or
        (= (string.string-ref text start) ' ')
        (= (string.string-ref text start) '\t')))
      (+= start 1))
    (let
      [end : i64 start]
      (while (and
        (< end line-end)
        (not (= (string.string-ref text end) ' '))
        (not (= (string.string-ref text end) '\t')))
        (+= end 1))
      (let
        [len : i64 (- end start)]
        ;; Operands: top-level commas plus one, or zero for a bare mnemonic.
        [operands : i64 0]
        [depth : i64 0]
        [i : i64 end]
        (while (< i line-end)
          (let
            [c : char (string.string-ref text i)]
            (cond
              [(= c '(') (+= depth 1)]
              [(= c ')') (-= depth 1)]
              [(and (= c ',') (= depth 0)) (+= operands 1)]
              [(and (= operands 0) (not (= c ' ')) (not (= c '\t')))
                (set! operands 1)]
              [else unit]))
          (+= i 1))
        (cond
          [(= len 0) true]
          [(= (string.string-ref text (- end 1)) ':') (= end line-end)]
          [(= operands 0) false]
          [(be_operand.compiler-backend-string-prefix-at? text "j" start)
            (not
              (or
                (be_operand.compiler-backend-string-prefix-at?
                  text
                  "jrcxz"
                  start)
                (be_operand.compiler-backend-string-prefix-at?
                  text
                  "jecxz"
                  start)
                (be_operand.compiler-backend-string-prefix-at?
                  text
                  "jcxz"
                  start)))]
          [(be_operand.compiler-backend-string-prefix-at? text "set" start)
            true]
          [(or
              (compiler-backend-emergency-mnemonic-is? text start len "inc")
              (compiler-backend-emergency-mnemonic-is? text start len "dec")
              (compiler-backend-emergency-mnemonic-is? text start len "neg")
              (compiler-backend-emergency-mnemonic-is? text start len "not")
              (compiler-backend-emergency-mnemonic-is? text start len "shl")
              (compiler-backend-emergency-mnemonic-is? text start len "shr")
              (compiler-backend-emergency-mnemonic-is? text start len "sar")
              (compiler-backend-emergency-mnemonic-is? text start len "sal")
              (compiler-backend-emergency-mnemonic-is? text start len "rol")
              (compiler-backend-emergency-mnemonic-is? text start len "ror"))
            true]
          [(< operands 2) false]
          [else
            (or
              (be_operand.compiler-backend-string-prefix-at? text "cmov" start)
              (compiler-backend-emergency-mnemonic-is? text start len "mov")
              (compiler-backend-emergency-mnemonic-is? text start len "movabs")
              (compiler-backend-emergency-mnemonic-is? text start len "movzb")
              (compiler-backend-emergency-mnemonic-is? text start len "movzw")
              (compiler-backend-emergency-mnemonic-is? text start len "movsb")
              (compiler-backend-emergency-mnemonic-is? text start len "movsw")
              (compiler-backend-emergency-mnemonic-is? text start len "movsl")
              (compiler-backend-emergency-mnemonic-is? text start len "movd")
              (compiler-backend-emergency-mnemonic-is? text start len "movsd")
              (compiler-backend-emergency-mnemonic-is? text start len "movss")
              (compiler-backend-emergency-mnemonic-is? text start len "lea")
              (compiler-backend-emergency-mnemonic-is? text start len "add")
              (compiler-backend-emergency-mnemonic-is? text start len "sub")
              (compiler-backend-emergency-mnemonic-is? text start len "adc")
              (compiler-backend-emergency-mnemonic-is? text start len "sbb")
              (compiler-backend-emergency-mnemonic-is? text start len "and")
              (compiler-backend-emergency-mnemonic-is? text start len "or")
              (compiler-backend-emergency-mnemonic-is? text start len "xor")
              (compiler-backend-emergency-mnemonic-is? text start len "cmp")
              (compiler-backend-emergency-mnemonic-is? text start len "test")
              (compiler-backend-emergency-mnemonic-is? text start len "imul")
              (compiler-backend-emergency-mnemonic-is? text start len "bt")
              (compiler-backend-emergency-mnemonic-is? text start len "bts")
              (compiler-backend-emergency-mnemonic-is? text start len "btr")
              (compiler-backend-emergency-mnemonic-is? text start len "btc"))])))))

;; Is `xmm` already parking another pending save in this wrap?
(define (compiler-backend-emergency-park-taken?
  [function-state : be_state.CompilerBackendFunctionState]
  [count : i64]
  [xmm : i64]) : bool
  (let
    [i : i64 0]
    [found : bool false]
    (while (and (< i count) (not found))
      (if (=
        (be_operand.compiler-backend-emergency-save-loc function-state i)
        xmm)
        (set! found true)
        unit)
      (set! i (+ i 1)))
    found))

;; Number of pending saves already charged a FRAME slot (their dense index).
(define (compiler-backend-emergency-slot-form-count
  [function-state : be_state.CompilerBackendFunctionState]
  [count : i64]) : i64
  (let
    [i : i64 0]
    [n : i64 0]
    (while (< i count)
      (if (be_operand.compiler-backend-emergency-loc-slot-form?
        (be_operand.compiler-backend-emergency-save-loc function-state i))
        (set! n (+ n 1))
        unit)
      (set! i (+ i 1)))
    n))

;; Does the bracketed text leave `xmm` alone? The three vector spellings of the
;; family are the ONLY ways a line can name it, so a text that mentions none of
;; them neither reads nor writes the register.
(define (compiler-backend-emergency-park-untouched-by-text?
  [text : (& text str)]
  [xmm : i64]) : bool
  (let
    [family : i64 (compiler_regalloc.compiler-reg-xmm-family-index xmm)]
    [digits : String (string.int->string family)]
    (and
      (not
        (be_operand.compiler-backend-string-contains?
          text
          (str_cat.str-cat "%xmm" digits)))
      (not
        (be_operand.compiler-backend-string-contains?
          text
          (str_cat.str-cat "%ymm" digits)))
      (not
        (be_operand.compiler-backend-string-contains?
          text
          (str_cat.str-cat "%zmm" digits))))))

;; The XMM register pending save `index` may park in, or -1 for a frame slot.
;; See the T1-6 (b) note above for the four conditions.
(define (compiler-backend-emergency-park-reg
  [function-state : be_state.CompilerBackendFunctionState]
  [reg : i64]
  [count : i64]
  [text : (& text str)]
  [park-allowed : bool]) : i64
  (if (or
    (not park-allowed)
    (be_state.compiler-backend-function-state-bool?
      function-state
      be_state.compiler-backend-function-bool-current-fn-win64)
    (>= (compiler_regalloc.compiler-reg-xmm-family-index reg) 0)
    (not
      (match (be_state.compiler-backend-function-state-current-mode
        function-state)
        [(Scalar) true]
        [_ false])))
    -1
    (let
      [plan-mask : i64
        (be_state.compiler-backend-function-scratch-i64
          function-state
          be_state.compiler-backend-scratch-i64-scavenge-plan-reg-mask)]
      [i : i64 0]
      [found : i64 -1]
      (while (and
        (< i compiler-backend-emergency-park-candidate-count)
        (< found 0))
        (let
          [xmm : i64 (compiler-backend-emergency-park-candidate i)]
          [bit : i64 (be_operand.compiler-backend-scavenge-reg-id-bit xmm)]
          (if (and
            (not (= bit 0))
            (= (bit-and plan-mask bit) 0)
            (not
              (compiler-backend-emergency-park-taken? function-state count xmm))
            (compiler-backend-emergency-park-untouched-by-text? text xmm))
            (set! found xmm)
            unit)
          (set! i (+ i 1))))
      found)))

;; Give every still-undecided pending save a park location. `text` is the
;; bracketed instruction text and `park-allowed` says whether an XMM park may be
;; considered at all -- false for the INLINE restore paths (a branch's
;; restore-before-jumps, the divmod address restore, the buffer-splice wrap),
;; which emit their restore before the bracketed text exists.
;; Charging a frame slot here rather than at scavenge time is what lets an
;; XMM-parked function keep a dead slot region: `emergency-used` and the slot
;; count are the frame's inputs and are read only after the whole body is
;; emitted.
(define (compiler-backend-emergency-commit-locs!
  [function-state : be_state.CompilerBackendFunctionState]
  [text : (& text str)]
  [have-text : bool]
  [park-allowed : bool]) : unit
  (let
    [count : i64
      (be_state.compiler-backend-function-scratch-i64
        function-state
        be_state.compiler-backend-scratch-i64-emergency-pending-count)]
    [i : i64 0]
    (while (< i count)
      (if (=
        (be_operand.compiler-backend-emergency-save-loc function-state i)
        be_operand.compiler-backend-emergency-loc-undecided)
        (let
          [reg : i64
            (array-ref
              (be_state.compiler-backend-function-scratch-i64-array
                function-state
                be_state.compiler-backend-scratch-i64-array-emergency-regs)
              i)]
          [untouched : bool
            (and
              have-text
              (compiler-backend-emergency-reg-untouched-by-text? text reg))]
          [park : i64
            (if untouched
              -1
              (compiler-backend-emergency-park-reg
                function-state
                reg
                count
                text
                park-allowed))]
          [slot-index : i64
            (compiler-backend-emergency-slot-form-count function-state count)]
          [loc : i64
            (if untouched
              be_operand.compiler-backend-emergency-loc-elided
              (if (>= park 0)
                park
                (- 0 (+ slot-index 1))))]
          [locs : (__tl_dyn-array i64)
            (be_state.compiler-backend-function-scratch-i64-array
              function-state
              be_state.compiler-backend-scratch-i64-array-emergency-save-locs)]
          (set! (array-ref locs i) loc)
          (be_state.compiler-backend-function-scratch-set-i64-array!
            function-state
            be_state.compiler-backend-scratch-i64-array-emergency-save-locs
            locs)
          (unless
            (or untouched (>= park 0))
            (be_state.compiler-backend-function-scratch-set-bool!
              function-state
              be_state.compiler-backend-scratch-bool-emergency-used
              true)
            (if (>
              (+ slot-index 1)
              (be_state.compiler-backend-function-scratch-i64
                function-state
                be_state.compiler-backend-scratch-i64-emergency-used-count))
              (be_state.compiler-backend-function-scratch-set-i64!
                function-state
                be_state.compiler-backend-scratch-i64-emergency-used-count
                (+ slot-index 1))
              unit)))
        unit)
      (set! i (+ i 1)))))

;; True when the bracketed text may leave the park register intact: a `call`
;; (the substring also covers `syscall`) hands control to code that is free to
;; clobber every caller-saved XMM register, so such a bracket keeps the frame
;; slot. Deliberately a plain substring test: a label that merely spells "call"
;; costs one frame slot, never correctness.
(define (compiler-backend-emergency-text-park-allowed? [text : (& text str)]) : bool
  (not (be_operand.compiler-backend-string-contains? text "call")))

;; The spelling an AVX2 emergency park saves and restores XMM-family REG under.
;; Only a function with the upper-state duty
;; (compiler-backend-function-bool-vzeroupper-calls) can hold a 256-bit value,
;; so only it parks the whole %ymm register; anywhere else the VEX-encoded
;; 128-bit form keeps the upper halves clean, and the function owes no
;; `vzeroupper`.
(define (compiler-backend-emergency-avx2-park-reg
  [backend-state : be_state.CompilerBackendState]
  [reg : i64]) : String
  (if (be_state.compiler-backend-function-state-bool?
    (be_state.compiler-backend-state-function-state backend-state)
    be_state.compiler-backend-function-bool-vzeroupper-calls)
    (be_operand.compiler-backend-vector-home-to-reg reg "ymm")
    (compiler_abi.compiler-abi-register-spelling reg)))

(define (compiler-backend-emergency-reg-save-asm
  [reg : i64]
  [offset : i64]
  [backend-state : be_state.CompilerBackendState]) : String
  (let
    [slot : String
      (be_operand.compiler-backend-frame-offset-with-backend-state
        backend-state
        offset)]
    [reg-name : String (compiler_abi.compiler-abi-register-spelling reg)]
    (if (>= (compiler_regalloc.compiler-reg-xmm-family-index reg) 0)
      (match (be_state.compiler-backend-function-state-current-mode
        (be_state.compiler-backend-state-function-state backend-state))
        [(or (Scalar) (Sse2)) (asm2 "    movdqu " reg-name slot)]
        [(Avx2)
          (asm2
            "    vmovdqu "
            (& (compiler-backend-emergency-avx2-park-reg backend-state reg))
            slot)]
        [(Avx512)
          (asm2
            "    vmovdqu64 "
            (& (be_operand.compiler-backend-vector-home-to-reg reg "zmm"))
            slot)])
      (asm2 "    movq " reg-name slot))))

(define (compiler-backend-emergency-reg-restore-asm
  [reg : i64]
  [offset : i64]
  [backend-state : be_state.CompilerBackendState]) : String
  (let
    [slot : String
      (be_operand.compiler-backend-frame-offset-with-backend-state
        backend-state
        offset)]
    [reg-name : String (compiler_abi.compiler-abi-register-spelling reg)]
    (if (>= (compiler_regalloc.compiler-reg-xmm-family-index reg) 0)
      (match (be_state.compiler-backend-function-state-current-mode
        (be_state.compiler-backend-state-function-state backend-state))
        [(or (Scalar) (Sse2)) (asm2 "    movdqu " slot reg-name)]
        [(Avx2)
          (asm2
            "    vmovdqu "
            slot
            (& (compiler-backend-emergency-avx2-park-reg backend-state reg)))]
        [(Avx512)
          (asm2
            "    vmovdqu64 "
            slot
            (& (be_operand.compiler-backend-vector-home-to-reg reg "zmm")))])
      (asm2 "    movq " slot reg-name))))

;; T1-6 (b): one pending save, at its recorded park location -- an XMM register
;; (frame-free) or the classic 64-byte frame slot.
(define (compiler-backend-emergency-entry-reg
  [function-state : be_state.CompilerBackendFunctionState]
  [index : i64]) : i64
  (array-ref
    (be_state.compiler-backend-function-scratch-i64-array
      function-state
      be_state.compiler-backend-scratch-i64-array-emergency-regs)
    index))

(define (compiler-backend-emergency-entry-save-asm
  [function-state : be_state.CompilerBackendFunctionState]
  [index : i64]
  [backend-state : be_state.CompilerBackendState]) : String
  (let
    [reg : i64 (compiler-backend-emergency-entry-reg function-state index)]
    [loc : i64
      (be_operand.compiler-backend-emergency-save-loc function-state index)]
    (cond
      [(= loc be_operand.compiler-backend-emergency-loc-elided) ""]
      [(>= loc 0)
        (asm2
          "    movq "
          (& (compiler_abi.compiler-abi-register-spelling reg))
          (& (compiler_abi.compiler-abi-register-spelling loc)))]
      [else
        (compiler-backend-emergency-reg-save-asm
          reg
          (compiler-backend-emergency-reg-offset function-state (- (- 0 loc) 1))
          backend-state)])))

(define (compiler-backend-emergency-entry-restore-asm
  [function-state : be_state.CompilerBackendFunctionState]
  [index : i64]
  [backend-state : be_state.CompilerBackendState]) : String
  (let
    [reg : i64 (compiler-backend-emergency-entry-reg function-state index)]
    [loc : i64
      (be_operand.compiler-backend-emergency-save-loc function-state index)]
    (cond
      [(= loc be_operand.compiler-backend-emergency-loc-elided) ""]
      [(>= loc 0)
        (asm2
          "    movq "
          (& (compiler_abi.compiler-abi-register-spelling loc))
          (& (compiler_abi.compiler-abi-register-spelling reg)))]
      [else
        (compiler-backend-emergency-reg-restore-asm
          reg
          (compiler-backend-emergency-reg-offset function-state (- (- 0 loc) 1))
          backend-state)])))

(define (compiler-backend-emergency-save-asm
  [function-state : be_state.CompilerBackendFunctionState]
  [index : i64]
  [count : i64]
  [backend-state : be_state.CompilerBackendState]) : String
  (if (>= index count)
    ""
    (str_cat.str-cat
      (compiler-backend-emergency-entry-save-asm
        function-state
        index
        backend-state)
      (compiler-backend-emergency-save-asm
        function-state
        (+ index 1)
        count
        backend-state))))

(define (compiler-backend-emergency-restore-asm
  [function-state : be_state.CompilerBackendFunctionState]
  [index : i64]
  [backend-state : be_state.CompilerBackendState]) : String
  (if (< index 0)
    ""
    (str_cat.str-cat
      (compiler-backend-emergency-entry-restore-asm
        function-state
        index
        backend-state)
      (compiler-backend-emergency-restore-asm
        function-state
        (- index 1)
        backend-state))))

(define (compiler-backend-emergency-wrap
  [head : String]
  [backend-state : be_state.CompilerBackendState]) : String
  (let
    [function-state : be_state.CompilerBackendFunctionState
      (be_state.compiler-backend-state-function-state backend-state)]
    (if (be_state.compiler-backend-function-scratch-bool?
      function-state
      be_state.compiler-backend-scratch-bool-emergency-pending)
      (let
        [_commit : unit
          (compiler-backend-emergency-commit-locs!
            function-state
            head
            true
            (compiler-backend-emergency-text-park-allowed? head))]
        [count : i64
          (be_state.compiler-backend-function-scratch-i64
            function-state
            be_state.compiler-backend-scratch-i64-emergency-pending-count)]
        [save-asm : String
          (compiler-backend-emergency-save-asm
            function-state
            0
            count
            backend-state)]
        [restore-asm : String
          (if (be_state.compiler-backend-function-scratch-bool?
            function-state
            be_state.compiler-backend-scratch-bool-emergency-restore-suppressed)
            ""
            (compiler-backend-emergency-restore-asm
              function-state
              (- count 1)
              backend-state))]
        (be_state.compiler-backend-function-scratch-set-bool!
          function-state
          be_state.compiler-backend-scratch-bool-emergency-pending
          false)
        (be_state.compiler-backend-function-scratch-set-i64!
          function-state
          be_state.compiler-backend-scratch-i64-emergency-pending-count
          0)
        (be_state.compiler-backend-function-scratch-set-bool!
          function-state
          be_state.compiler-backend-scratch-bool-emergency-restore-suppressed
          false)
        (str_cat.str-cat save-asm head restore-asm))
      (begin
        (be_state.compiler-backend-function-scratch-set-bool!
          function-state
          be_state.compiler-backend-scratch-bool-emergency-restore-suppressed
          false)
        head))))

(define (compiler-backend-function-readable-symbol
  [index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : String
  (let
    [name-text : String
      (be_state.compiler-backend-symbol-text-index index name)]
    (if (and
      (not
        (be_state.compiler-backend-state-library-object? index.backend-state))
      (be_operand.compiler-backend-compact-function-symbol? name-text)
      (not (be_operand.compiler-backend-index-extern-provided? index name)))
      (be_state.compiler-backend-user-symbol-uncached
        (be_operand.compiler-backend-symbol-leaf name-text))
      "")))

;; Resolve relative ELF source paths where the source was compiled. The
;; assembly may later be assembled from an unrelated working directory.
(define (compiler-backend-elf-debug-path
  [remap : (& compiler_ir_types.CompilerDebugPathRemap)]
  [path : String]
  [cwd : (& str)]) : String
  (string.replace
    (compiler_ir_types.compiler-debug-path-remap
      remap
      (if (or
        (fs.path-absolute? (& path))
        (string.is-string-prefix-at (& path) "embedded:" 0)
        (compiler_ir_types.compiler-debug-path-remap-matches? remap (& path)))
        path
        (fs.path-join cwd (& path))))
    "\\"
    "/"))

(define (compiler-backend-dwarf-unit?
  [target : be_state.CompilerBackendTarget]
  [index : (& be_state.CompilerBackendSourceSpanIndex)]) : bool
  (and
    (be_state.compiler-backend-target-elf? target)
    (be_state.compiler-backend-state-debug-info?
      (be_state.CompilerBackendState index.backend-state.address))
    (not
      (be_state.compiler-backend-state-library-object?
        (be_state.CompilerBackendState index.backend-state.address)))
    (be_state.compiler-backend-state-unoptimized?
      (be_state.CompilerBackendState index.backend-state.address))
    (match index.debug-files
      [(Files _ _ count) (> count 0)]
      [(No) false])))

(define (compiler-backend-dwarf-scalar-encoding [name : (& str)]) : i64
  (cond
    [(or
        (string.eq name "i8")
        (string.eq name "i16")
        (string.eq name "i32")
        (string.eq name "i64"))
      5]
    [(or
        (string.eq name "u8")
        (string.eq name "u16")
        (string.eq name "u32")
        (string.eq name "u64"))
      7]
    [(or (string.eq name "f32") (string.eq name "f64")) 4]
    [(string.eq name "bool") 2]
    [(string.eq name "char") 8]
    [else 0]))

;; Exclude formals whose incoming slots can be overwritten or exposed by
;; address. Copying a scalar value out of its slot leaves the home intact.
(define (compiler-backend-dwarf-uncertain-formals!
  [blocks : (& blocks compiler_ir_types.CompilerIrBlockList)]
  [uncertain : (&mut (__tl_dyn-array bool))]) : unit
  (match blocks
    [(Array seq)
      (for [b (iterator.range 0 seq.len)]
        (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
          [(Block _ instrs)
            (for [i (iterator.range 0 instrs.len)]
              (let
                [ins : (& blocks compiler_ir_types.CompilerIrInstr)
                  (compiler_ir_types.compiler-ir-instr-seq-borrow instrs i)]
                [var : i64
                  (match ins
                    [(or (AddrOf _ src _) (Lend _ (Var src) _)) src]
                    [_ (compiler_ir_types.compiler-ir-instr-dst-or ins -1)])]
                (when
                  (and (>= var 0) (< var (array-length uncertain)))
                  (set! (array-ref uncertain var) true))))]))]))

;; The debug type of formal `i`: -1 for a hidden parameter, -2 without one.
(define (compiler-backend-dwarf-parameter-type
  [types : (& (__tl_dyn-array i64))]
  [i : i64]
  [name : (& str)]) : i64
  (cond
    [(< i (array-length types)) (array-ref types i)]
    [(string.is-string-prefix-at name "$" 0) -1]
    [else -2]))

;; Whether a debugger can read a formal of debug type `type-id` from its home:
;; 0 for the value itself, 1 for an address of it, -1 for neither. `group?`
;; says its value takes two words.
(define (compiler-backend-dwarf-parameter-indirect
  [graph : (& graph compiler_ir_types.CompilerDebugTypeGraph)]
  [type-id : i64]
  [group? : bool]) : i64
  (let
    [node : (& graph compiler_ir_types.CompilerDebugTypeNode)
      (& (array-ref graph.nodes type-id))]
    [struct? (= node.kind compiler_ir_types.compiler-debug-type-struct)]
    [scalar?
      (and
        (= node.kind compiler_ir_types.compiler-debug-type-scalar)
        (> (compiler-backend-dwarf-scalar-encoding (& node.name)) 0))]
    [pointer?
      (and
        (= node.kind compiler_ir_types.compiler-debug-type-pointer)
        (let
          [target (& (array-ref graph.nodes node.target))]
          (=
            (if (= target.kind compiler_ir_types.compiler-debug-type-forward)
              (__tl-project-field (array-ref graph.nodes target.target) kind)
              target.kind)
            compiler_ir_types.compiler-debug-type-struct)))]
    (cond
      [(not (or scalar? pointer? (and struct? (> node.size 0)))) -1]
      [(!= group? (and struct? (= node.register-words 2))) -1]
      [(and struct? (= node.register-words 0)) 1]
      [else 0])))

(define (compiler-backend-record-dwarf-types!
  [debug-sink : mir_dbg.MirDebugSinkHandle]
  [graph : (& graph compiler_ir_types.CompilerDebugTypeGraph)]) : unit
  (for [i (iterator.range 0 graph.node-count)]
    (let
      [node : (& graph compiler_ir_types.CompilerDebugTypeNode)
        (& (array-ref graph.nodes i))]
      [encoding
        (if (= node.kind compiler_ir_types.compiler-debug-type-scalar)
          (compiler-backend-dwarf-scalar-encoding (& node.name))
          0)]
      [tag : i64
        (cond
          [(> encoding 0) 0x24]
          [(= node.kind compiler_ir_types.compiler-debug-type-struct) 0x13]
          [(= node.kind compiler_ir_types.compiler-debug-type-pointer) 0x0f]
          [(= node.kind compiler_ir_types.compiler-debug-type-forward) 0]
          [else 0x3b])]
      [operand : i64
        (if (> encoding 0)
          encoding
          node.target)]
      (mir_dbg.mir-debug-sink-push-dwarf-type!
        debug-sink
        tag
        node.size
        operand
        (& node.name))
      (when
        (= tag 0x13)
        (for [m
          (iterator.range
            node.first-member
            (+ node.first-member node.member-count))]
          (let
            [member : (& graph compiler_ir_types.CompilerDebugTypeMember)
              (& (array-ref graph.members m))]
            (mir_dbg.mir-debug-sink-push-dwarf-member!
              debug-sink
              member.type
              member.offset
              (& member.name))))))))

(define (compiler-backend-dwarf-unit-directive
  [target : be_state.CompilerBackendTarget]
  [index : (& be_state.CompilerBackendSourceSpanIndex)]
  [spans : (& compiler_ir_types.CompilerSourceSpans)]) : String
  (when
    (compiler-backend-dwarf-unit? target index)
    (let
      [backend-state : be_state.CompilerBackendState
        (be_state.CompilerBackendState index.backend-state.address)]
      [sink-addr : i64
        (be_state.compiler-backend-state-mir-data-sink-address backend-state)]
      (when
        (!= sink-addr 0)
        (let
          [debug-sink : mir_dbg.MirDebugSinkHandle
            (mir_obj.mir-data-sink-debug
              (mir_obj.mir-data-sink-from-address sink-addr))]
          [main-file
            (match (compiler_ir_types.compiler-source-spans-lookup-location
              spans
              (compiler_ir_types.compiler-ir-symbol-typed-id
                cbi.compiler-builtin-id-fix-main))
              [(Some (compiler_ir_types.CompilerSourceLocation path-id _))
                (be_state.compiler-backend-debug-file-number index path-id)]
              [(No) 0])]
          (mir_dbg.mir-debug-sink-set-dwarf-primary-file!
            debug-sink
            (if (> main-file 0)
              main-file
              1))
          (match (be_state.compiler-backend-state-debug-types backend-state)
            [(Graph graph)
              (compiler-backend-record-dwarf-types! debug-sink (& graph))]
            [(None) unit])
          (return "")))))
  "")

(define (compiler-backend-record-debug-files!
  [debug-sink : mir_dbg.MirDebugSinkHandle]
  [target : be_state.CompilerBackendTarget]
  [index : (& be_state.CompilerBackendSourceSpanIndex)]) : unit
  (let
    [backend-state : be_state.CompilerBackendState
      (be_state.CompilerBackendState index.backend-state.address)]
    (match (& index.debug-files)
      [(No) unit]
      [(Files _ paths count)
        (let
          [backend (be_state.compiler-backend-state-data backend-state)]
          [elf? (be_state.compiler-backend-target-elf? target)]
          [cwd : String
            (if elf?
              (fs.current-dir)
              "")]
          (for [path-index (iterator.range 0 count)]
            (let
              [path-id : i64 (array-ref paths path-index)]
              [source-path
                (ci.intern-compat-state-str
                  (be_state.compiler-backend-state-intern backend-state)
                  path-id)]
              [path : String
                (if elf?
                  (compiler-backend-elf-debug-path
                    (& backend.debug-path-remap)
                    source-path
                    (& cwd))
                  (compiler_ir_types.compiler-debug-path-remap
                    (& backend.debug-path-remap)
                    source-path))]
              (mir_dbg.mir-debug-sink-push-file! debug-sink (& path)))))])))

(define (compiler-backend-record-cv-function-ids!
  [debug-sink : mir_dbg.MirDebugSinkHandle]
  [functions : (& funcs compiler_ir_types.CompilerIrFunctionSeq)]
  [program-index : be_state.CompilerBackendProgramIndex]) : unit
  (for [index (iterator.range 0 functions.len)]
    (match (& (array-ref functions.slots index))
      [(Function name _ _ _ _ _ _)
        (match (be_operand.compiler-backend-index-function-slot
          program-index
          name)
          [(LookupFound function-id)
            (mir_dbg.mir-debug-sink-push-cv-function-id! debug-sink function-id)]
          [(LookupMissing) unit])])))

(define (compiler-backend-debug-prefix
  [target : be_state.CompilerBackendTarget]
  [functions : (& compiler_ir_types.CompilerIrFunctionSeq)]
  [program-index : be_state.CompilerBackendProgramIndex]
  [span-index : (& be_state.CompilerBackendSourceSpanIndex)]) : String
  (when
    (be_state.compiler-backend-state-debug-info? program-index.backend-state)
    (let
      [sink-addr : i64
        (be_state.compiler-backend-state-mir-data-sink-address
          program-index.backend-state)]
      (when
        (!= sink-addr 0)
        (let
          [debug-sink : mir_dbg.MirDebugSinkHandle
            (mir_obj.mir-data-sink-debug
              (mir_obj.mir-data-sink-from-address sink-addr))]
          (when
            (be_state.compiler-backend-target-coff? target)
            (mir_dbg.mir-debug-sink-set-cv-stringtable! debug-sink))
          (compiler-backend-record-debug-files! debug-sink target span-index)
          (when
            (be_state.compiler-backend-target-coff? target)
            (compiler-backend-record-cv-function-ids!
              debug-sink
              functions
              program-index))
          (return "")))))
  "")

(define (compiler-backend-debug-trailer
  [target : be_state.CompilerBackendTarget]
  [debug? : bool]
  [backend-state : be_state.CompilerBackendState]) : String
  (when
    (and debug? (be_state.compiler-backend-target-coff? target))
    (let
      [sink-addr : i64
        (be_state.compiler-backend-state-mir-data-sink-address backend-state)]
      (when
        (!= sink-addr 0)
        (mir_dbg.mir-debug-sink-set-cv-checksums!
          (mir_obj.mir-data-sink-debug
            (mir_obj.mir-data-sink-from-address sink-addr)))
        (return ""))))
  (if (not debug?)
    ""
    (if (be_state.compiler-backend-target-coff? target)
      "    .section .debug$S,\"dr\"\n    .cv_filechecksums\n    .text\n"
      "    .section .text.typelisp_runtime,\"ax\"\n")))

;; Allocation-free fatal backtraces use a deliberately small, target-neutral
;; map instead of teaching the runtime to parse DWARF, CodeView, or PDB files.
;; One fixed eight-word row names a final text range and its source function.
;; The source strings live in a separate read-only section, so the row section
;; remains densely indexable and corruption checks can reject a non-multiple of
;; 64 bytes before reading it. Non-debug builds emit neither rows nor accessors:
;; compiler-driver installs `compiler-backtrace` together with debug-info.
(define (compiler-backend-backtrace-map-section
  [target : be_state.CompilerBackendTarget]
  [function-section : (& function-section str)]
  [shared-object : bool]) : String
  (cond
    [(be_state.compiler-backend-target-coff? target)
      (if (string.eq function-section "")
        "    .section .rdata$TLBTM,\"dr\"\n"
        (asm1 "    .section .rdata$TLBTM,\"dr\",associative," function-section))]
    [shared-object
      "    .section .data.rel.ro.typelisp_backtrace,\"aw\",@progbits\n"]
    [else
      (let
        [text : String ".text"]
        (asm1
          "    .section tl_backtrace_map_data,\"ao\",@progbits,"
          (if (string.eq function-section "")
            (& text)
            function-section)))]))

;; The row travels with its call through speculative function emission and
;; cold-stub placement. Only an assembled row marks the table and its kind as
;; used. A row is 8 bytes: the return address, relative to its field, then
;; `line << 12 | column`. A path header `1, path - .` sets the path of the rows
;; after it (a row's return address is in another section, so it is never 1).
;; Each path's rows get their own section that starts with its header, so a
;; header is paid once per path, not per row. The path's NUL-terminated bytes
;; are defined by the first row naming it; on ELF they sit in a mergeable
;; string section, so the linker keeps one copy of each path across objects.
;; Every row of the image lands in one table that a single lookup scans, so no
;; object keeps a table of its own. A library object gives every function its
;; own section, and each row follows its function: an ELF SHF_LINK_ORDER
;; section, or a COFF associative COMDAT, is kept exactly when the function is.
;; An executable object keeps its functions in one section, so its rows follow
;; that section. A shared object is one closed object whose rows all share one
;; section, so its lookup scans that section alone (LOCAL-TABLE?): `ld -shared`
;; would put linker-defined `__start_`/`__stop_` symbols in the dynamic symbol
;; table. There, and in a COFF function's single associative section (which
;; bounds the object's section count), a function's first row in the text
;; heads its rows. Cold-stub placement reorders them, so a row of another path
;; is a self-contained `2, path - ., pc - ., location` instead.
(define (compiler-backend-abort-table-prefix
  [target : be_state.CompilerBackendTarget]
  [library? : bool]
  [local-table? : bool]) : String
  (let
    [windows? : bool (be_state.compiler-backend-target-coff? target)]
    [row-headers? : bool (or local-table? (and windows? library?))]
    ;; An ELF path section links to a label of its own in the function's
    ;; section (or `.text`), which keeps it apart from other paths' sections.
    [key : String
      (if library?
        "\\path\\fn"
        "\\path")]
    (str_cat.str-cat
      "    .macro .tl_abort_row fn, pc, path, text, location, kind\n    .ifndef \\path\n"
      (if windows?
        "    .pushsection .rdata,\"dr\"\n"
        "    .pushsection .rodata.str1.1,\"aMS\",@progbits,1\n")
      "\\path:\n    .asciz \"\\text\"\n    .popsection\n    .endif\n"
      (cond
        [(and windows? library?)
          "    .pushsection .rdata$TLAS,\"dr\",associative,\\fn\n"]
        [windows? "    .pushsection .rdata$TLAS\\path,\"dr\"\n"]
        [local-table?
          "    .pushsection tl_abort_sites,\"ao\",@progbits,.text\n"]
        [else
          (str_cat.str-cat
            "    .ifndef .L_tl_abort_key"
            key
            (if library?
              "\n"
              "\n    .pushsection .text\n")
            ".L_tl_abort_key"
            key
            (if library?
              ":\n    .endif\n"
              ":\n    .popsection\n    .endif\n")
            "    .pushsection tl_abort_sites,\"ao\",@progbits,.L_tl_abort_key"
            key
            "\n")])
      "    .balign 4\n    .ifndef .L_tl_abort_table\n.L_tl_abort_table:\n    .endif\n"
      (if row-headers?
        "    .ifndef .L_tl_abort_head\\fn\n.L_tl_abort_head\\fn:\n    .long 1, \\path - .\n    .set .L_tl_abort_is\\path\\fn, 1\n    .endif\n    .ifdef .L_tl_abort_is\\path\\fn\n    .long \\pc - ., \\location\n    .set .L_tl_abort_row\\pc, 1\n    .endif\n    .ifndef .L_tl_abort_row\\pc\n    .long 2, \\path - ., \\pc - ., \\location\n    .endif\n"
        (str_cat.str-cat
          "    .ifndef .L_tl_abort_head"
          key
          "\n.L_tl_abort_head"
          key
          ":\n    .long 1, \\path - .\n    .endif\n    .long \\pc - ., \\location\n"))
      "    .popsection\n    .set .L_tl_abort_used_\\kind, 1\n    .endm\n")))

;; The 20-bit line and 12-bit column of an abort row. A coordinate past its
;; field saturates instead of wrapping into the other one.
(define (compiler-backend-abort-row-location [line : i64] [column : i64]) : i64
  (let
    [line-max : i64 1048575]
    [column-max : i64 4095]
    (bit-or
      (shl (cond [(< line 0) 0] [(> line line-max) line-max] [else line]) 12)
      (cond [(< column 0) 0] [(> column column-max) column-max] [else column]))))

;; The private labels enclose complete branch fragments. The assembler drops
;; this block before relaxing the lookup unless it commits packed rows.
;; The descriptor temporarily holds path, PC, packed location + remaining
;; count, and the continuation. Save SysV's fourth (shift flag) argument in
;; the unused first argument register while %cl supplies the SLEB shift.
(define (compiler-backend-abort-delta-reader [windows? : bool] [site : (& str)]) : String
  (let
    [base
      (if windows?
        "32(%rsp)"
        "(%rsp)")]
    [pc
      (if windows?
        "40(%rsp)"
        "8(%rsp)")]
    [loc
      (if windows?
        "48(%rsp)"
        "16(%rsp)")]
    [left
      (if windows?
        "52(%rsp)"
        "20(%rsp)")]
    [saved
      (if windows?
        "56(%rsp)"
        "24(%rsp)")]
    [restore
      (str_cat.str-cat
        (if windows?
          ""
          "    movq %rdi, %rcx\n")
        "    movq "
        saved
        ", %r11\n")]
    ;; Negating the bit count gives the left shift modulo 64 that brings
    ;; the terminal sign bit to bit 63. Both deltas fit in five groups.
    [delta
      "    xorl %eax, %eax\n    xorl %ecx, %ecx\n9:\n    movzbq (%r10), %r11\n    incq %r10\n    andl $127, %r11d\n    shlq %cl, %r11\n    orq %r11, %rax\n    addl $7, %ecx\n    cmpb $0, -1(%r10)\n    js 9b\n    negl %ecx\n    shlq %cl, %rax\n    sarq %cl, %rax\n"]
    (str_cat.str-cat
      ".L_tl_abort_delta_v1:\n    cmpq $3, "
      site
      "\n    jne .L_tl_abort_delta_end\n"
      (if windows?
        ""
        "    movq %rcx, %rdi\n")
      "    movq %r11, "
      saved
      "\n    movslq (%r10), %rax\n    addq %r10, %rax\n    movq %rax, "
      base
      "\n    movslq 4(%r10), %rax\n    leaq 4(%r10,%rax), %rax\n    movq %rax, "
      pc
      "\n    movq 8(%r10), %rax\n    movq %rax, "
      loc
      "\n    addq $16, %r10\n.L_tl_abort_match:\n    movq 8(%rbp), %rax\n    cmpq %rax, "
      pc
      "\n    je .L_tl_abort_hit\n    subl $1, "
      left
      "\n    jb .L_tl_abort_next\n"
      delta
      "    addq %rax, "
      pc
      "\n"
      delta
      "    addl %eax, "
      loc
      "\n    jmp .L_tl_abort_match\n.L_tl_abort_next:\n"
      restore
      "    addq $3, %r10\n    andq $-4, %r10\n    jmp 2b\n.L_tl_abort_hit:\n"
      restore
      "    leaq "
      base
      ", "
      site
      "\n    movl 16("
      site
      "), %eax\n    andl $127, %eax\n    movq %rax, 24("
      site
      ")\n    movl 16("
      site
      "), %eax\n    shrl $7, %eax\n    movq %rax, 16("
      site
      ")\n    jmp .L_tl_abort_length\n.L_tl_abort_delta_end:\n")))

;; Each object that assembled a row defines the entry stub of every kind it
;; used and the lookup, all as deduplicated COMDATs: one copy of each reaches
;; the image, and none roots anything a surviving abort call does not (an
;; object's own five-byte jump to each used stub keeps only that stub). On ELF
;; each kind's jump has its own section, so a live jump to one kind keeps no
;; other kind's stub and handler. lld-link drops only COMDATs, and a COMDAT jump
;; could be discarded with another object's copy of its leader, so a COFF jump
;; stays in `.text`. A stub
;; passes its handler continuation in %r11; the lookup finds the row of the
;; return address and calls it with the four-word descriptor the runtime
;; readers expect. Only volatile scratch registers are touched before the
;; call. The frame pointer describes both incoming stack alignments (a SysV
;; abort-only leaf can call from its red zone), and Win64 gets its own outgoing
;; shadow space. A linker may pad between COFF contributions with zeros; a
;; real row's return-address field is never zero, so the scan steps over them.
;; MIR-KINDS marks the handlers (1 bounds, 2 div, 4 shift) whose rows MIR
;; functions emit after this text is read, so their stubs exist here.
(define (compiler-backend-abort-table-trailer
  [target : be_state.CompilerBackendTarget]
  [local-table? : bool]
  [site-count : i64]
  [mir-kinds : i64]
  [debug? : bool]
  [compact? : bool]) : String
  (when (and (= site-count 0) (= mir-kinds 0)) (return ""))
  (let
    [windows? : bool (be_state.compiler-backend-target-coff? target)]
    [site-reg : String
      (if windows?
        "%rcx"
        "%rdi")]
    [descriptor : String
      (if windows?
        "32"
        "0")]
    [table-begin : String
      (cond
        [windows? "tl_abort_rows_begin"]
        [local-table? ".L_tl_abort_table"]
        [else "__start_tl_abort_sites"])]
    [table-end : String
      (cond
        [windows? "tl_abort_rows_end"]
        [local-table? ".L_tl_abort_table_end"]
        [else "__stop_tl_abort_sites"])]
    (str_cat.str-cat
      (if (= mir-kinds 0)
        ""
        (str_cat.str-cat
          "    .ifndef .L_tl_abort_table\n    .set .L_tl_abort_table, 0\n    .endif\n"
          (if (!= (bit-and mir-kinds 1) 0)
            "    .set .L_tl_abort_used_tl_oob_abort_at, 1\n"
            "")
          (if (!= (bit-and mir-kinds 2) 0)
            "    .set .L_tl_abort_used_tl_div_abort_at, 1\n"
            "")
          (if (!= (bit-and mir-kinds 4) 0)
            "    .set .L_tl_abort_used_tl_shift_abort_at, 1\n"
            "")
          (if (!= (bit-and mir-kinds 8) 0)
            "    .set .L_tl_abort_used_tl_panic_at, 1\n"
            "")))
      "    .section .text\n    .ifdef .L_tl_abort_table\n"
      (if (and local-table? (not windows?))
        "    .pushsection tl_abort_sites,\"ao\",@progbits,.text\n.L_tl_abort_table_end:\n    .popsection\n"
        "")
      "    .irp kind, tl_oob_abort_at, tl_div_abort_at, tl_shift_abort_at, tl_panic_at\n"
      ;; An assembler resolves an alias of a symbol defined in the same
      ;; object to its section, which may be a discarded duplicate. The
      ;; object's own jump names the stub's symbol instead.
      "    .ifdef .L_tl_abort_used_\\kind\n"
      (if windows?
        "    .section .text\n"
        "    .section .text..L_tl_abort_\\kind,\"ax\",@progbits\n")
      ".L_tl_abort_\\kind:\n    jmp tl_site_\\kind\n"
      (if windows?
        "    .section .text,\"xr\",discard,tl_site_\\kind\n    .globl tl_site_\\kind\n"
        "    .section .text.tl_site_\\kind,\"axG\",@progbits,tl_site_\\kind,comdat\n    .globl tl_site_\\kind\n    .hidden tl_site_\\kind\n")
      "tl_site_\\kind:\n    leaq 1f(%rip), %r11\n    jmp tl_abort_lookup\n1:\n    jmp \\kind\n"
      "    .endif\n    .endr\n"
      (if windows?
        (str_cat.str-cat
          "    .section .rdata$TLAR,\"dr\",discard,tl_abort_rows_begin\n    .globl tl_abort_rows_begin\n    .balign 4\ntl_abort_rows_begin:\n    .long 0\n"
          "    .section .rdata$TLAZ,\"dr\",discard,tl_abort_rows_end\n    .globl tl_abort_rows_end\n    .balign 4\ntl_abort_rows_end:\n    .long 0\n"
          "    .section .text,\"xr\",discard,tl_abort_lookup\n    .globl tl_abort_lookup\n"
          "    .seh_proc tl_abort_lookup\ntl_abort_lookup:\n    pushq %rbp\n    .seh_pushreg %rbp\n    subq $64, %rsp\n    .seh_stackalloc 64\n    leaq 64(%rsp), %rbp\n    .seh_setframe %rbp, 64\n    .seh_endprologue\n    andq $-16, %rsp\n")
        (str_cat.str-cat
          "    .section .text.tl_abort_lookup,\"axG\",@progbits,tl_abort_lookup,comdat\n    .globl tl_abort_lookup\n    .hidden tl_abort_lookup\n"
          (if local-table?
            ""
            "    .hidden __start_tl_abort_sites\n    .hidden __stop_tl_abort_sites\n")
          (if debug?
            "tl_abort_lookup:\n    .cfi_startproc\n    pushq %rbp\n    .cfi_def_cfa_offset 16\n    .cfi_offset %rbp, -16\n    movq %rsp, %rbp\n    .cfi_def_cfa_register %rbp\n    andq $-16, %rsp\n    subq $32, %rsp\n"
            "tl_abort_lookup:\n    pushq %rbp\n    movq %rsp, %rbp\n    andq $-16, %rsp\n    subq $32, %rsp\n")))
      "    leaq "
      table-begin
      "(%rip), %r10\n    movq 8(%rbp), %rax\n2:\n    leaq "
      table-end
      "(%rip), "
      site-reg
      "\n    cmpq "
      site-reg
      ", %r10\n    jae 3f\n    movslq (%r10), "
      site-reg
      "\n    addq $4, %r10\n    cmpq $1, "
      site-reg
      ;; Zero is padding, 1 a path header (its path is saved in the
      ;; descriptor's first word) and 2 a row with its own path.
      "\n    jb 2b\n    je 5f\n    cmpq $2, "
      site-reg
      "\n    je 8f\n"
      (if compact?
        (compiler-backend-abort-delta-reader windows? (& site-reg))
        "")
      "    leaq -4(%r10,"
      site-reg
      "), "
      site-reg
      "\n    addq $4, %r10\n    cmpq %rax, "
      site-reg
      "\n    jne 2b\n4:\n    leaq "
      descriptor
      "(%rsp), "
      site-reg
      "\n    movl -4(%r10), %eax\n    shrl $12, %eax\n    movq %rax, 16("
      site-reg
      ")\n    movl -4(%r10), %eax\n    andl $4095, %eax\n    movq %rax, 24("
      site-reg
      ")\n"
      (if compact?
        ".L_tl_abort_length:\n"
        "")
      "    movq ("
      site-reg
      ;; The path's byte length, counted up to its NUL.
      "), %rax\n    movq %rax, %r10\n6:\n    cmpb $0, (%r10)\n    je 7f\n    incq %r10\n    jmp 6b\n7:\n    subq %rax, %r10\n    movq %r10, 8("
      site-reg
      ")\n    call *%r11\n    ud2\n8:\n    movslq 4(%r10), "
      site-reg
      "\n    leaq 4(%r10,"
      site-reg
      "), "
      site-reg
      "\n    addq $12, %r10\n    cmpq %rax, "
      site-reg
      "\n    jne 2b\n    movslq -12(%r10), %rax\n    leaq -12(%r10,%rax), %rax\n    movq %rax, "
      descriptor
      "(%rsp)\n    jmp 4b\n5:\n    movslq (%r10), "
      site-reg
      "\n    addq %r10, "
      site-reg
      "\n    movq "
      site-reg
      ", "
      descriptor
      "(%rsp)\n    addq $4, %r10\n    jmp 2b\n3:\n    ud2\n"
      (cond
        [(not debug?) ""]
        [windows? "    .globl tl_abort_lookup_end\ntl_abort_lookup_end:\n"]
        [else
          "    .globl tl_abort_lookup_end\n    .hidden tl_abort_lookup_end\ntl_abort_lookup_end:\n"])
      (cond
        [windows? "    .seh_endproc\n"]
        [debug? "    .cfi_endproc\n"]
        [else ""])
      (if debug?
        (str_cat.str-cat
          (compiler-backend-backtrace-map-section
            target
            "tl_abort_lookup"
            local-table?)
          "    .balign 8\n    .quad tl_abort_lookup\n    .quad tl_abort_lookup_end\n"
          "    .quad tl_backtrace_string_data_begin\n    .quad 0\n"
          "    .quad tl_backtrace_string_data_begin\n    .quad 0\n"
          ;; An empty name and line -1 mark the abort lookup frame, which
          ;; must not consume a slot in the runtime's backtrace frame budget.
          "    .quad -1\n    .quad 0\n")
        "")
      "    .text\n    .endif\n")))

(define (compiler-backend-backtrace-string-section
  [target : be_state.CompilerBackendTarget]) : String
  (if (be_state.compiler-backend-target-coff? target)
    "    .section .rdata$TLBSM,\"dr\"\n"
    "    .section tl_backtrace_string_data,\"a\",@progbits\n"))

;; COFF orders contributions by their $ suffix across objects and archives.
;; The base subsection names mark the start of each table, before M rows
;; and strings and Z end labels.
;; ELF linkers define the bounds for executable links. A shared object has its
;; own table and defines hidden bounds for it in the same assembly file.
(define (compiler-backend-backtrace-map-prefix
  [target : be_state.CompilerBackendTarget]
  [library-object : bool]
  [shared-object : bool]
  [debug? : bool]) : String
  (if (not debug?)
    ""
    (str_cat.str-cat
      (if (and
        (be_state.compiler-backend-target-coff? target)
        (not library-object))
        "    .section .rdata$TLBS,\"dr\"\n"
        (compiler-backend-backtrace-string-section target))
      (if shared-object
        ".hidden __start_tl_backtrace_string_data\n__start_tl_backtrace_string_data:\n"
        "")
      "tl_backtrace_string_data_begin:\n"
      (if (and
        (be_state.compiler-backend-target-coff? target)
        (not library-object))
        "    .section .rdata$TLBT,\"dr\"\n"
        (compiler-backend-backtrace-map-section target "" shared-object))
      "    .balign 8\n"
      (if shared-object
        ".hidden __start_tl_backtrace_map_data\n__start_tl_backtrace_map_data:\n"
        "")
      "tl_backtrace_map_data_begin:\n    .text\n")))

(define (compiler-backend-backtrace-map-trailer
  [target : be_state.CompilerBackendTarget]
  [library-object : bool]
  [shared-object : bool]
  [debug? : bool]) : String
  (cond
    [(not debug?) ""]
    [(and (be_state.compiler-backend-target-coff? target) (not library-object))
      "    .section .rdata$TLBTZ,\"dr\"\n    .balign 8\ntl_backtrace_map_data_end:
    .section .rdata$TLBSZ,\"dr\"\ntl_backtrace_string_data_end:
    .text\n"]
    [shared-object
      (str_cat.str-cat
        (compiler-backend-backtrace-map-section target "" shared-object)
        ".hidden __stop_tl_backtrace_map_data\n__stop_tl_backtrace_map_data:\n"
        (compiler-backend-backtrace-string-section target)
        ".hidden __stop_tl_backtrace_string_data\n__stop_tl_backtrace_string_data:\n    .text\n")]
    [else ""]))

;; Cold runtime-abort provenance for the instruction currently being emitted.
;; The descriptor itself is placed inline after the non-returning call; the
;; normal path branches over all argument setup and descriptor bytes.
(define (compiler-backend-stdlib-io-panic-name?
  [backend-state : be_state.CompilerBackendState]
  [name : i64]) : bool
  (let
    [text : String
      (be_state.compiler-backend-symbol-text-state backend-state name)]
    [leaf-start : i64 (- (string.string-length (& text)) 5)]
    (or
      (string.eq text "_tl_stdlib_io_stdlib_io_panic")
      (and
        (> leaf-start 0)
        (string.is-string-prefix-at (& text) "panic" leaf-start)
        (let
          [delimiter : char (string.string-ref (& text) (- leaf-start 1))]
          (or (= delimiter '/') (= delimiter ':')))
        (or
          (be_operand.compiler-backend-string-contains? text "stdlib/io.tl::")
          (be_operand.compiler-backend-string-contains? text "stdlib\\io.tl::")
          (be_operand.compiler-backend-string-contains? text "stdlib.io/"))))))

(define (compiler-backend-optional-runtime-function?
  [backend-state : be_state.CompilerBackendState]
  [name : i64]) : bool
  (or
    (be_operand.compiler-backend-stdlib-runtime-function-name?
      (& (be_state.compiler-backend-symbol-text-state backend-state name)))
    (compiler-backend-stdlib-io-panic-name? backend-state name)))

(define (compiler-backend-float-value-register
  [backend-state : be_state.CompilerBackendState]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [value : (& value compiler_ir_types.CompilerIrValue)]) : String
  (match value
    [(Var id)
      (match (be_operand.compiler-backend-emit-assignment-lookup
        backend-state
        assignments
        id)
        [(Some location)
          (match location
            [(Register home)
              (if (compiler_abi.compiler-abi-xmm-register-id? home)
                (compiler_abi.compiler-abi-register-spelling home)
                "")]
            [_ ""])]
        [(No) ""])]
    [_ ""]))

(define (compiler-backend-float-value-stack-address
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [value : compiler_ir_types.CompilerIrValue]
  [backend-state : be_state.CompilerBackendState]) : String
  (match value
    [(Var id)
      (match (be_operand.compiler-backend-emit-assignment-lookup
        backend-state
        assignments
        id)
        [(Some location)
          (match location
            [(Spill offset)
              (be_operand.compiler-backend-frame-offset-with-backend-state
                backend-state
                offset)]
            [_ ""])]
        [(No)
          (be_operand.compiler-backend-slot-with-backend-state backend-state id)])]
    [_ ""]))

(define (compiler-backend-float-memory-operand
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [value : (& compiler_ir_types.CompilerIrValue)]
  [ty : (& ty compiler_ast_types.AstType)]
  [backend-state : be_state.CompilerBackendState]) : String
  (match value
    [(Var id)
      (match (be_operand.compiler-backend-emit-assignment-lookup
        backend-state
        assignments
        id)
        [(Some (RematLoad name))
          (be_operand.compiler-backend-remat-load-operand backend-state name)]
        [_
          (compiler-backend-float-value-stack-address
            assignments
            (Var id)
            backend-state)])]
    [(F64 bits)
      (str_cat.str-cat
        (be_operand.compiler-backend-float-label ty bits)
        "(%rip)")]
    [_ ""]))

(define (compiler-backend-float-bits-gp-reg
  [type-segment-bases : i64]
  [reg : (& str)]
  [ty : (& compiler_ast_types.AstType)]) : String
  (if (= (be_operand.compiler-backend-type-size type-segment-bases ty) 8)
    (compiler-backend-register-spelling reg)
    (compiler-backend-register-part reg 4)))

(define (compiler-backend-float-bits-load-mnemonic
  [type-segment-bases : i64]
  [ty : (& compiler_ast_types.AstType)]) : String
  (if (= (be_operand.compiler-backend-type-size type-segment-bases ty) 8)
    "movq"
    "movl"))

(define (compiler-backend-float-bits-xmm-mnemonic
  [type-segment-bases : i64]
  [ty : (& compiler_ast_types.AstType)]) : String
  (if (= (be_operand.compiler-backend-type-size type-segment-bases ty) 8)
    "movq"
    "movd"))

(define (compiler-backend-emit-load-float-bits-to-gp
  [type-segment-bases : i64]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [value : compiler_ir_types.CompilerIrValue]
  [ty : (& compiler_ast_types.AstType)]
  [gp-reg : String]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (let
    [xmm-reg : String
      (compiler-backend-float-value-register backend-state assignments value)]
    [gp-part : String
      (compiler-backend-float-bits-gp-reg type-segment-bases gp-reg ty)]
    (if (not (string.eq xmm-reg ""))
      (Ok
        (asm2-op
          (& (compiler-backend-float-bits-xmm-mnemonic type-segment-bases ty))
          xmm-reg
          gp-part))
      (let
        [mem : String
          (compiler-backend-float-memory-operand
            assignments
            value
            ty
            backend-state)]
        (if (not (string.eq mem ""))
          (Ok
            (asm2-op
              (&
                (compiler-backend-float-bits-load-mnemonic
                  type-segment-bases
                  ty))
              mem
              gp-part))
          (backend-err "backend: unsupported float stack argument value"))))))

(define (compiler-backend-emit-load-float-memory
  [addr : (& addr str)]
  [reg : (& reg str)]
  [ty : (& ty compiler_ast_types.AstType)]) : String
  (asm2-op (& (be_operand.compiler-backend-float-move ty)) addr reg))

(define (compiler-backend-emit-load-memory-to-reg
  [type-segment-bases : i64]
  [addr : (& str)]
  [ty : (& compiler_ast_types.AstType)]
  [reg : (& str)]) : String
  (let
    [size : i64 (be_operand.compiler-backend-type-size type-segment-bases ty)]
    (cond
      [(= size 8) (asm2 "    movq " addr reg)]
      [(or (= size 4) (= size 2) (= size 1))
        (let
          [signed? : bool
            (be_facts.compiler-backend-type-signed? type-segment-bases ty)]
          [prefix : String
            (cond
              [(= size 4)
                (if signed?
                  "    movslq "
                  "    movl ")]
              [(= size 2)
                (if signed?
                  "    movswq "
                  "    movzwl ")]
              [else
                (if signed?
                  "    movsbq "
                  "    movzbl ")])]
          (if signed?
            (asm2 prefix addr reg)
            (asm2 prefix addr (& (compiler-backend-register-part reg 4)))))]
      [else ""])))

;; Backend emission for multi-word register-resident aggregate groups.
;; CompilerIrInstr.Pack/CompilerIrInstr.Word are only produced once the size-16 register-resident
;; gate is enabled (the enable step adds the register-allocator group location and
;; the word-marshalling here). Until then they are never emitted, so reaching this
;; path means a lowering/backend representation mismatch -- surface it loudly
;; rather than emit silently wrong code.
;; Build the two words into the destination group's homes. Non-immediate
;; words are loaded into scavenged scratch registers first and only then moved
;; into the group's homes; immediate words are stored directly after those loads.
;; That keeps reads from the source homes ahead of any destination overwrite.
(define (compiler-backend-emit-group-word-move
  [src : (& src str)]
  [dst : (& dst str)]
  [sse? : bool]) : String
  (if (string.eq src dst)
    ""
    (let
      [cross-gp? : bool
        (and
          sse?
          (or
            (and
              (be_operand.compiler-backend-peephole-register-operand? src)
              (not (string.is-string-prefix-at src "%xmm" 0)))
            (and
              (be_operand.compiler-backend-peephole-register-operand? dst)
              (not (string.is-string-prefix-at dst "%xmm" 0)))))]
      (asm2-op
        (&
          (if (and sse? (not cross-gp?))
            "movsd"
            "movq"))
        src
        dst))))

(define (compiler-backend-emit-group-word-copy
  [entry : (&mut entry be_state.CompilerBackendAsmBuf)]
  [target : be_state.CompilerBackendTarget]
  [src : String]
  [dst : String]
  [sse? : bool]
  [exclude : (& (__tl_dyn-array String))]
  [exclude-n : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (cond
    [(or
        (be_operand.compiler-backend-peephole-register-operand? src)
        (be_operand.compiler-backend-peephole-register-operand? dst))
      (Ok (compiler-backend-emit-group-word-move src dst sse?))]
    ;; An SSE word bound for a frame slot is an entry copy
    ;; (compiler-backend-param-entry-memory-copy): the XMM pool below would
    ;; fall back to a pinned parameter home.
    [sse?
      (be_state.compiler-backend-asm-append
        entry
        (compiler-backend-param-entry-memory-copy target src dst (& (F64))))
      (Ok "")]
    [else
      (let
        ;; Incoming parameter materialization runs before the emitted body.
        ;; The body's cursor is nevertheless left at its final instruction by
        ;; the time this text is assembled, so an ordinary `*-here` query
        ;; observes unrelated end-of-body pressure. Parameter homes are already
        ;; excluded by the caller; choose the remaining staging register
        ;; against the true pre-body occupancy (zero), as scalar stack
        ;; parameters do.
        [scratch : String
          (be_operand.compiler-backend-scavenge-pick-with-mask
            (be_state.compiler-backend-state-function-state backend-state)
            true
            0
            0
            exclude
            exclude-n
            "%r8")]
        (Ok
          (str_cat.str-cat
            (compiler-backend-emit-group-word-move src scratch false)
            (compiler-backend-emit-group-word-move scratch dst false))))]))

;; An ordinary group keeps word0 in its scalar var slot. Functions without
;; address-exposed groups can retain the compact second-word region. Once any
;; group exposes its address, every word1 must instead use the canonical pair
;; region: mixing the one-word and two-word strides aliases distinct values.
(define (compiler-backend-group-legacy-word0-slot [var : i64]) : i64
  (- 0 (* 8 (+ var 1))))

;; Precondition: the function's addressable-group bitmap has no storage. A
;; retained nonempty bitmap can conservatively select canonical pair slots;
;; only zero words prove that no exposed pair can overlap this compact map.
;; Both regions are dense (compiler-backend-group-rank), so the compact map
;; needs one word per group var, not one per var.
(define (compiler-backend-group-legacy-word1-slot
  [var : i64]
  [vars : i64]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [backend-state : be_state.CompilerBackendState]) : i64
  (-
    0
    (*
      8
      (+
        (be_operand.compiler-backend-frame-slots vars assignments backend-state)
        (+ (be_operand.compiler-backend-group-rank backend-state var) 1)))))

(define (compiler-backend-group-word1-slot
  [var : i64]
  [vars : i64]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [backend-state : be_state.CompilerBackendState]) : i64
  (+
    (be_operand.compiler-backend-group-word0-slot
      var
      vars
      assignments
      backend-state)
    8))

(define (compiler-backend-group-unassigned-word-offset
  [var : i64]
  [index : i64]
  [vars : i64]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [backend-state : be_state.CompilerBackendState]) : i64
  (if (= index 0)
    (if (be_operand.compiler-backend-addressable-group-var? backend-state var)
      (be_operand.compiler-backend-group-word0-slot
        var
        vars
        assignments
        backend-state)
      (compiler-backend-group-legacy-word0-slot var))
    (if (=
      (let
        [live-set
          (be_state.compiler-backend-function-state-live-set
            (be_state.compiler-backend-state-function-state backend-state)
            be_state.compiler-backend-function-live-set-addressable-group-vars)]
        (compiler_liveness.compiler-live-set-word-count live-set))
      0)
      (compiler-backend-group-legacy-word1-slot
        var
        vars
        assignments
        backend-state)
      (compiler-backend-group-word1-slot var vars assignments backend-state))))

;; The assembly operand (register name or memory slot) holding word `index`
;; of a register-group var, regardless of how the allocator homed it. Used by the
;; call/return/param ABI to move group words to/from the ABI registers.
(define (compiler-backend-group-word-operand-with-backend-state
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [var : i64]
  [index : i64]
  [vars : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (if (not (or (= index 0) (= index 1)))
    (backend-err "backend: register-group word index must be 0 or 1")
    (match (be_operand.compiler-backend-emit-assignment-lookup
      backend-state
      assignments
      var)
      [(Some location)
        (match location
          [(RegisterPair reg-a reg-b)
            (Ok
              (compiler_abi.compiler-abi-register-spelling
                (if (= index 0)
                  reg-a
                  reg-b)))]
          [(SpillPair off0 off1)
            (Ok
              (be_operand.compiler-backend-frame-offset-with-backend-state
                backend-state
                (if (= index 0)
                  off0
                  off1)))]
          [(Spill offset)
            (if (be_facts.compiler-backend-group-var? backend-state var)
              (Ok
                (be_operand.compiler-backend-frame-offset-with-backend-state
                  backend-state
                  (if (= index 0)
                    offset
                    (- offset 8))))
              (backend-err "backend: register-group var assigned spill slot"))]
          [(Register _)
            (backend-err
              "backend: register-group var assigned scalar register home")]
          [(or (Remat _) (RematLoad _))
            (backend-err "backend: register-group var rematerialised")])]
      [(No)
        (Ok
          (if (be_facts.compiler-backend-group-var? backend-state var)
            (be_operand.compiler-backend-frame-offset-with-backend-state
              backend-state
              (compiler-backend-group-unassigned-word-offset
                var
                index
                vars
                assignments
                backend-state))
            (be_operand.compiler-backend-slot-with-backend-state
              backend-state
              (+ var index))))])))

(define (compiler-backend-group-return-reg
  [type-segment-bases : i64]
  [program-index : be_state.CompilerBackendProgramIndex]
  [ty : (& compiler_ast_types.AstType)]
  [word-index : i64]) : String
  (if (be_facts.compiler-backend-group-word-sse?
    type-segment-bases
    program-index
    ty
    word-index)
    (if (and
      (= word-index 1)
      (be_facts.compiler-backend-group-word-sse?
        type-segment-bases
        program-index
        ty
        0))
      "%xmm1"
      "%xmm0")
    (if (and
      (= word-index 1)
      (not
        (be_facts.compiler-backend-group-word-sse?
          type-segment-bases
          program-index
          ty
          0)))
      "%rdx"
      "%rax")))

(define (compiler-backend-group-stack-exclude [operand : (& str)]) : (__tl_dyn-array
    String)
  (let
    [base : (__tl_dyn-array String)
      (compiler-backend-c-abi-stage-exclude-with "%r11")]
    (if (be_operand.compiler-backend-peephole-register-operand? operand)
      (be_operand.compiler-backend-scavenge-exclude-append
        base
        compiler-backend-c-abi-stage-exclude-count
        operand)
      base)))

(define (compiler-backend-group-stack-exclude-count [operand : (& operand str)]) : i64
  (if (be_operand.compiler-backend-peephole-register-operand? operand)
    (+ compiler-backend-c-abi-stage-exclude-count 1)
    compiler-backend-c-abi-stage-exclude-count))

(define (compiler-backend-outgoing-stack-arg-slot
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [stack-idx : i64]
  [backend-state : be_state.CompilerBackendState]) : String
  (str_cat.str-cat
    (string.int->string
      (be_facts.compiler-backend-outgoing-stack-arg-store-offset
        target
        convention
        stack-idx
        8
        backend-state))
    "(%rsp)"))

(define (compiler-backend-emit-group-stack-word-copy
  [operand : String]
  [scratch : (& scratch str)]
  [slot : String]) : String
  (str_cat.str-cat
    (compiler-backend-emit-group-word-move operand scratch false)
    (compiler-backend-emit-group-word-move scratch slot false)))

;; Push a group call-arg's two words to the outgoing stack frame at
;; consecutive slots (word0 -> stack-idx, word1 -> stack-idx+1), bit-copying
;; each eightbyte through a scavenged GP register so no in-flight arg is clobbered.
(define (compiler-backend-emit-const-pack-stack-word
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [word : (& compiler_ir_types.CompilerIrValue)]
  [scratch : String]
  [slot : String]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (match word
    [(I64 k)
      (match (be_operand.compiler-backend-immediate-i64 backend-state k)
        [(Some imm) (Ok (asm2 "    movq " imm slot))]
        [(No)
          (let
            [load
              (try
                (be_operand.compiler-backend-emit-load-value
                  assignments
                  word
                  (string.copy (& scratch))
                  backend-state))]
            (Ok
              (str_cat.str-cat
                (str_cat.str-cat load "    movq " scratch ", " slot)
                "\n")))])]
    [_
      (let
        [load
          (try
            (be_operand.compiler-backend-emit-load-value
              assignments
              word
              (string.copy (& scratch))
              backend-state))]
        (Ok
          (str_cat.str-cat
            (str_cat.str-cat load "    movq " scratch ", " slot)
            "\n")))]))

(define (compiler-backend-emit-group-stack-arg
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [value : compiler_ir_types.CompilerIrValue]
  [stack-idx : i64]
  [vars : i64]
  [_ty : compiler_ast_types.AstType]
  [_program-index : be_state.CompilerBackendProgramIndex]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (match value
    [(Var v)
      (match (be_facts.compiler-backend-const-pack-word backend-state v 0)
        [(Some w0)
          (match (be_facts.compiler-backend-const-pack-word backend-state v 1)
            [(Some w1)
              (let
                [scratch : String
                  (compiler-backend-stack-call-arg-stage backend-state)]
                [s0
                  (try
                    (compiler-backend-emit-const-pack-stack-word
                      assignments
                      (& w0)
                      (string.copy (& scratch))
                      (compiler-backend-outgoing-stack-arg-slot
                        target
                        convention
                        stack-idx
                        backend-state)
                      backend-state))]
                [s1
                  (try
                    (compiler-backend-emit-const-pack-stack-word
                      assignments
                      (& w1)
                      scratch
                      (compiler-backend-outgoing-stack-arg-slot
                        target
                        convention
                        (+ stack-idx 1)
                        backend-state)
                      backend-state))]
                (Ok (str_cat.str-cat s0 s1)))]
            [(No) (backend-err "backend: const-pack missing word 1")])]
        [(No)
          (let
            [word0
              (try
                (compiler-backend-group-word-operand-with-backend-state
                  assignments
                  v
                  0
                  vars
                  backend-state))]
            [word1
              (try
                (compiler-backend-group-word-operand-with-backend-state
                  assignments
                  v
                  1
                  vars
                  backend-state))]
            [scratch : String
              (be_operand.compiler-backend-scavenge-reg-here
                (compiler-backend-group-stack-exclude word1)
                (compiler-backend-group-stack-exclude-count word1)
                "%r10"
                backend-state)]
            (Ok
              (str_cat.str-cat
                (compiler-backend-emit-group-stack-word-copy
                  word0
                  scratch
                  (compiler-backend-outgoing-stack-arg-slot
                    target
                    convention
                    stack-idx
                    backend-state))
                (compiler-backend-emit-group-stack-word-copy
                  word1
                  scratch
                  (compiler-backend-outgoing-stack-arg-slot
                    target
                    convention
                    (+ stack-idx 1)
                    backend-state)))))])]
    [_
      (backend-err
        "backend: register-group stack argument requires var operand")]))

(define (compiler-backend-group-word-arg-reg
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [sse? : bool]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]) : be_state.ResultBackendReg
  (if sse?
    (be_facts.compiler-backend-target-float-arg-reg-for-banks
      target
      convention
      float-idx
      position)
    (be_facts.compiler-backend-target-arg-reg-for-banks
      target
      convention
      int-idx
      position)))

;; The staging register for one value written into an outgoing (or tail) stack
;; argument slot, and for an indirect call's final target load. Both follow
;; argument marshalling, so the pick must not clobber any placed argument: the
;; pooled caller-arg candidates stay unavailable and %r11 is kept for ABI and
;; runtime clobber semantics.
(define (compiler-backend-stack-call-arg-stage
  [backend-state : be_state.CompilerBackendState]) : String
  (be_operand.compiler-backend-scavenge-reg-here
    (compiler-backend-c-abi-stage-exclude-with "%r11")
    compiler-backend-c-abi-stage-exclude-count
    "%r10"
    backend-state))

;; Read-only peek of the register `compiler-backend-stack-call-arg-stage` will
;; pick at the current emission point, returned as its scavenge bitmask.
(define (compiler-backend-stack-call-arg-stage-peek-bit
  [backend-state : be_state.CompilerBackendState]) : i64
  (let
    [function-state : be_state.CompilerBackendFunctionState
      (be_state.compiler-backend-state-function-state backend-state)]
    [point : i64
      (be_state.compiler-backend-function-state-emission-point function-state)]
    [occupied : i64
      (be_operand.compiler-backend-scavenge-occupied-mask-at-point
        function-state
        point)]
    [reg : String
      (be_operand.compiler-backend-scavenge-pick-with-mask
        function-state
        false
        occupied
        occupied
        (& (compiler-backend-c-abi-stage-exclude-with "%r11"))
        compiler-backend-c-abi-stage-exclude-count
        "%r10")]
    (be_operand.compiler-backend-scavenge-reg-bit (& reg))))

(define (compiler-backend-emit-group-word-stack-arg
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [value : (& compiler_ir_types.CompilerIrValue)]
  [word-index : i64]
  [stack-idx : i64]
  [vars : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (match value
    [(Var v)
      (let
        [scratch : String (compiler-backend-stack-call-arg-stage backend-state)]
        (match (be_facts.compiler-backend-const-pack-word
          backend-state
          v
          word-index)
          [(Some word)
            (compiler-backend-emit-const-pack-stack-word
              assignments
              (& word)
              scratch
              (compiler-backend-outgoing-stack-arg-slot
                target
                convention
                stack-idx
                backend-state)
              backend-state)]
          [(No)
            (let
              [operand
                (try
                  (compiler-backend-group-word-operand-with-backend-state
                    assignments
                    v
                    word-index
                    vars
                    backend-state))]
              (Ok
                (compiler-backend-emit-group-stack-word-copy
                  operand
                  scratch
                  (compiler-backend-outgoing-stack-arg-slot
                    target
                    convention
                    stack-idx
                    backend-state))))]))]
    [_
      (backend-err "backend: register-group call argument requires var operand")]))

(define (compiler-backend-error-at-instruction
  [diag : (& compiler_diagnostic.CompilerDiagnostic)]
  [message : String]) : be_state.ResultCompilerBackend
  (Err
    (box (compiler_diagnostic.compiler-diagnostic-with-message diag message))))

(define (compiler-backend-emit-group-word-call-arg
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [value : (& compiler_ir_types.CompilerIrValue)]
  [word-index : i64]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]
  [stack-idx : i64]
  [vars : i64]
  [ty : (& compiler_ast_types.AstType)]
  [program-index : be_state.CompilerBackendProgramIndex]
  [func-diag : (& compiler_diagnostic.CompilerDiagnostic)]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (let
    [sse? : bool
      (be_facts.compiler-backend-group-word-sse?
        type-segment-bases
        program-index
        ty
        word-index)]
    (if (compiler-backend-stack-call-arg-for-banks?
      target
      convention
      sse?
      int-idx
      float-idx
      position)
      (compiler-backend-emit-group-word-stack-arg
        target
        convention
        assignments
        value
        word-index
        stack-idx
        vars
        backend-state)
      (match (compiler-backend-group-word-arg-reg
        target
        convention
        sse?
        int-idx
        float-idx
        position)
        [(Ok reg)
          (match value
            [(Var v)
              (match (be_facts.compiler-backend-const-pack-word
                backend-state
                v
                word-index)
                [(Some word)
                  (be_operand.compiler-backend-emit-load-value
                    assignments
                    (& word)
                    reg
                    backend-state)]
                [(No)
                  (let
                    [operand
                      (try
                        (compiler-backend-group-word-operand-with-backend-state
                          assignments
                          v
                          word-index
                          vars
                          backend-state))]
                    (Ok
                      (compiler-backend-emit-group-word-move operand reg sse?)))])]
            [_
              (compiler-backend-error-at-instruction
                func-diag
                "backend: register-group call argument requires var operand")])]
        [(Err message)
          (compiler-backend-error-at-instruction func-diag message)]))))

(define (compiler-backend-emit-group-word-store
  [type-segment-bases : i64]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [var : i64]
  [word-index : i64]
  [reg : String]
  [vars : i64]
  [ty : compiler_ast_types.AstType]
  [program-index : be_state.CompilerBackendProgramIndex]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (let
    [operand
      (try
        (compiler-backend-group-word-operand-with-backend-state
          assignments
          var
          word-index
          vars
          backend-state))]
    (Ok
      (compiler-backend-emit-group-word-move
        reg
        operand
        (be_facts.compiler-backend-group-word-sse?
          type-segment-bases
          program-index
          ty
          word-index)))))

(define (compiler-backend-emit-group-word-stack-param
  [entry : (&mut entry be_state.CompilerBackendAsmBuf)]
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [var : i64]
  [word-index : i64]
  [stack-idx : i64]
  [vars : i64]
  [ty : compiler_ast_types.AstType]
  [program-index : be_state.CompilerBackendProgramIndex]
  [exclude : (& (__tl_dyn-array String))]
  [exclude-n : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (let
    [incoming-offset : i64
      (be_facts.compiler-backend-incoming-stack-arg-offset target stack-idx)]
    [direct-home? : bool
      (match (be_operand.compiler-backend-emit-assignment-lookup
        backend-state
        assignments
        var)
        [(Some location)
          (match location
            [(SpillPair off0 off1)
              (=
                incoming-offset
                (if (= word-index 0)
                  off0
                  off1))]
            [_ false])]
        [(No) false])]
    [dst
      (if direct-home?
        ""
        (try
          (compiler-backend-group-word-operand-with-backend-state
            assignments
            var
            word-index
            vars
            backend-state)))]
    (if direct-home?
      (Ok "")
      (compiler-backend-emit-group-word-copy
        entry
        target
        (be_operand.compiler-backend-frame-offset-with-backend-state
          backend-state
          incoming-offset)
        dst
        (be_facts.compiler-backend-group-word-sse?
          type-segment-bases
          program-index
          ty
          word-index)
        exclude
        exclude-n
        backend-state))))

(define (compiler-backend-width-suffix [size : i64]) : String
  (cond [(= size 1) "b"] [(= size 2) "w"] [(= size 4) "l"] [else "q"]))

;; Test bit 63 directly instead of `(>= n 2^63)`. The unsigned compare against a
;; constant whose own bit 63 is set is miscompiled by the opt2 pipeline when this
;; helper is inlined into the magic-division codegen below: the opt2-built
;; compiler then treated `0x6666666666666667` (signed-/10 magic, bit 63 clear) as
;; high-bit-set and emitted a spurious "add dividend back" correction, corrupting
;; every constant `/`,`%` in the release self-build (garbled int formatting).
;; A bit-test (`!= 0`) is sign-agnostic and lowers identically at every
;; opt level, so it dodges the bad rewrite while staying provably equivalent.
(define (compiler-backend-u64-high-bit? [n : u64]) : bool
  (not (= (bit-and n (shl (cast 1 : u64) 63)) (cast 0 : u64))))

(define (compiler-backend-u64-power-of-two? [n : u64]) : bool
  (and (> n (cast 0 : u64)) (= (bit-and n (- n (cast 1 : u64))) (cast 0 : u64))))

(define (compiler-backend-u64-log2 [n : u64]) : i64
  (let
    [out : i64 0]
    [cursor : u64 n]
    (while (> cursor (cast 1 : u64))
      (set! cursor (shr cursor 1))
      (+= out 1))
    out))

;; Same, but at the current emit point (no dst -- tail-return position). The magic
;; register is scavenged at the return point, so a pooled %r8 live across the fused
;; return is not clobbered by the constant-divmod sequence.
(define (compiler-backend-shift-count-width
  [type-segment-bases : i64]
  [ty : (& compiler_ast_types.AstType)]) : i64
  (* (be_operand.compiler-backend-type-size type-segment-bases ty) 8))

(define (compiler-backend-shift-count-valid-typed?
  [type-segment-bases : i64]
  [count : i64]
  [count-ty : compiler_ast_types.AstType]
  [lhs-ty : (& compiler_ast_types.AstType)]) : bool
  (if (be_facts.compiler-backend-type-signed? type-segment-bases count-ty)
    (and
      (>= count 0)
      (< count (compiler-backend-shift-count-width type-segment-bases lhs-ty)))
    (match count-ty
      [(U64)
        (<
          (cast count : u64)
          (cast
            (compiler-backend-shift-count-width type-segment-bases lhs-ty)
            : u64))]
      [_
        (and
          (>= count 0)
          (<
            count
            (compiler-backend-shift-count-width type-segment-bases lhs-ty)))])))

;; Shift counts proven in range. `(shr x (bit-and n 63))` is the idiom for a
;; bit position, and its count can only be 0..63: a `bit_and` with a literal
;; `c >= 0` keeps no bit `c` lacks, so the result lies in [0, c]. A shift whose
;; count var is that bounded, below the shifted width, can neither abort, so its
;; guard is unreachable.
;;
;; The table is read off the blocks being EMITTED (after coloring, where one var
;; id may name several values), per var id: the largest `c` over its
;; definitions, plus one, when EVERY definition is such a `bit_and`; -1 when any
;; is not, when a parameter binds it, or when an `addr_of` takes its address (a
;; store through the address redefines it with no instruction naming it); 0 when
;; nothing defines it.
(define (compiler-backend-bit-and-literal-bound
  [lhs : (& compiler_ir_types.CompilerIrValue)]
  [rhs : (& compiler_ir_types.CompilerIrValue)]) : i64
  (match rhs
    [(I64 c) c]
    [_
      (match lhs
        [(I64 c) c]
        [_ -1])]))

(define (compiler-backend-shift-count-bounds-note!
  [bounds : (&mut bounds (__tl_dyn-array i64))]
  [var : i64]
  [bound : i64]) : unit
  (if (or (< var 0) (>= var (array-length bounds)))
    unit
    (let
      [current : i64 (array-ref bounds var)]
      (cond
        [(< current 0) unit]
        [(or (< bound 0) (>= bound 2147483647))
          (set! (array-ref bounds var) -1)]
        [(> (+ bound 1) current) (set! (array-ref bounds var) (+ bound 1))]
        [else unit]))))

(define (compiler-backend-shift-count-bounds-instr-seq!
  [bounds : (&mut bounds (__tl_dyn-array i64))]
  [cast-defined : (&mut cast-defined (__tl_dyn-array i64))]
  [instrs : (& compiler_ir_types.CompilerIrInstrSeq)]) : unit
  (for [index (iterator.range 0 instrs.len)]
    (let
      [instr (compiler_ir_types.compiler-ir-instr-seq-borrow instrs index)]
      (match instr
        [(BinOp dst (BitAnd) lhs rhs _)
          (compiler-backend-shift-count-bounds-note!
            bounds
            dst
            (compiler-backend-bit-and-literal-bound lhs rhs))]
        [(AddrOf dst src _storage-words)
          (compiler-backend-shift-count-bounds-note! bounds dst -1)
          (compiler-backend-shift-count-bounds-note! bounds src -1)]
        [_
          (let
            [dst : i64 (compiler_ir_types.compiler-ir-instr-dst instr)]
            ;; A same-width cast takes its source's bound once every block is
            ;; seen (compiler-backend-shift-count-bounds-casts!).
            (if (and
              (>= (compiler-backend-same-width-int-cast-src instr) 0)
              (>= dst 0)
              (< dst (array-length cast-defined)))
              (set! (array-ref cast-defined dst) 1)
              (compiler-backend-shift-count-bounds-note! bounds dst -1)))]))))

;; The source var of a cast between integer types of one width (64 or 32 bits),
;; or -1. The cast changes no bit of the value, so a bound on its source bounds
;; it too, and a shift masking its count masks either one the same way.
(define (compiler-backend-same-width-int-cast-src
  [instr : (& compiler_ir_types.CompilerIrInstr)]) : i64
  (match instr
    [(Cast _ (Var src) from-ty to-ty)
      (let
        [width : i64
          (compiler-backend-shift-count-mask-width
            (& (compiler_ir_types.ir-type-unpack from-ty)))]
        (if (and
          (> width 0)
          (=
            width
            (compiler-backend-shift-count-mask-width
              (& (compiler_ir_types.ir-type-unpack to-ty)))))
          src
          -1))]
    [_ -1]))

;; Each same-width cast's destination takes its source's bound. A source that a
;; cast itself defines may not have its final bound yet, so it gives none.
(define (compiler-backend-shift-count-bounds-casts!
  [bounds : (&mut bounds (__tl_dyn-array i64))]
  [cast-defined : (& cast-defined (__tl_dyn-array i64))]
  [instrs : (& compiler_ir_types.CompilerIrInstrSeq)]) : unit
  (for [index (iterator.range 0 instrs.len)]
    (let
      [instr (compiler_ir_types.compiler-ir-instr-seq-borrow instrs index)]
      [src : i64 (compiler-backend-same-width-int-cast-src instr)]
      (when
        (>= src 0)
        (compiler-backend-shift-count-bounds-note!
          bounds
          (compiler_ir_types.compiler-ir-instr-dst instr)
          (if (and
            (< src (array-length bounds))
            (= (array-ref cast-defined src) 0)
            (> (array-ref bounds src) 0))
            (- (array-ref bounds src) 1)
            -1))))))

(define (compiler-backend-shift-count-bounds
  [vars : i64]
  [params : (& compiler_ir_types.CompilerIrParamSeq)]
  [blocks : (& compiler_ir_types.CompilerIrBlockList)]) : (__tl_dyn-array i64)
  (let
    [bounds : (__tl_dyn-array i64)
      (__tl_make-array
        i64
        (if (< vars 0)
          0
          vars))]
    [cast-defined : (__tl_dyn-array i64)
      (__tl_make-array i64 (array-length bounds))]
    (for [position (iterator.range 0 params.len)]
      (match (compiler_ir_types.compiler-ir-param-seq-borrow params position)
        [(Param _ _ id)
          (compiler-backend-shift-count-bounds-note! (&mut bounds) id -1)]))
    (match blocks
      [(Array seq)
        (for [b (iterator.range 0 seq.len)]
          (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
            [(Block _ instrs)
              (compiler-backend-shift-count-bounds-instr-seq!
                (&mut bounds)
                (&mut cast-defined)
                instrs)]))
        (for [b (iterator.range 0 seq.len)]
          (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
            [(Block _ instrs)
              (compiler-backend-shift-count-bounds-casts!
                (&mut bounds)
                (& cast-defined)
                instrs)]))])
    bounds))

;; x86 masks a 32-bit shift's `%cl` count by 31 and a 64-bit one's by 63, so a
;; count defined as `bit_and c, 31` (`63`) and read ONLY by shifts of that width
;; computes the same result from `c` itself: the `and` emits as a move. An 8- or
;; 16-bit shift also masks by 31, not by its width minus one, so its `and` stays.
;; The table keeps the count's bound (compiler-backend-shift-count-bounds), so
;; the shift guard stays elided. Per var id over the emitted blocks: 1 when its
;; single definition is that `bit_and` over a var (not one a load or gep just
;; before defines, which the fusion cluster may leave without a home) and every
;; use counted in `use-counts` is such a shift count, or its one use is a
;; same-width cast (compiler-backend-same-width-int-cast-src) defined only there
;; whose every use is such a shift count; 0 otherwise.
(define (compiler-backend-shift-count-mask-width
  [ty : (& ty compiler_ast_types.AstType)]) : i64
  (match ty
    [(or (I64) (U64)) 64]
    [(or (I32) (U32)) 32]
    [_ 0]))

(define (compiler-backend-shift-count-mask-free
  [vars : i64]
  [blocks : (& blocks compiler_ir_types.CompilerIrBlockList)]
  [use-counts : (& use-counts (__tl_dyn-array i64))]) : (__tl_dyn-array i64)
  (let
    [n : i64
      (if (< vars 0)
        0
        vars)]
    [defs : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [masks : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [reads : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    ;; Per var, one plus the source of its same-width cast definition (0 for
    ;; none), and one plus the destination of a cast reading it.
    [cast-src : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [cast-of : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [seq (compiler_liveness.compiler-live-ir-block-list-to-seq blocks)]
    ;; Pass 0 records definitions, pass 1 the shift reads: block order need
    ;; not put a definition first.
    (for [pass (iterator.range 0 2)]
      (for [b
        (iterator.range 0 (compiler_ir_types.compiler-ir-block-seq-count seq))]
        (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
          [(Block _ instrs)
            (for [index
              (iterator.range
                0
                (compiler_ir_types.compiler-ir-instr-seq-count instrs))]
              (let
                [instr
                  (compiler_ir_types.compiler-ir-instr-seq-borrow instrs index)]
                [dst : i64 (compiler_ir_types.compiler-ir-instr-dst instr)]
                (if (= pass 0)
                  (begin
                    (when
                      (and (>= dst 0) (< dst n))
                      (set! (array-ref defs dst) (+ (array-ref defs dst) 1)))
                    (match instr
                      [(BinOp d (BitAnd) (Var src) (I64 m) _)
                        (when
                          (and
                            (>= d 0)
                            (< d n)
                            (or (= m 31) (= m 63))
                            ;; A load or gep right before may be pinned to fold
                            ;; into the `and` (no home of its own); keep it.
                            (not
                              (and
                                (> index 0)
                                (match (compiler_ir_types.compiler-ir-instr-seq-borrow
                                  instrs
                                  (- index 1))
                                  [(or (Load prev _ _) (Gep prev _ _ _))
                                    (= prev src)]
                                  [_ false]))))
                          (set! (array-ref masks d) (+ m 1)))]
                      [_
                        (let
                          [src : i64
                            (compiler-backend-same-width-int-cast-src instr)]
                          (when
                            (and (>= src 0) (< src n) (>= dst 0) (< dst n))
                            (set! (array-ref cast-src dst) (+ src 1))
                            (set! (array-ref cast-of src) (+ dst 1))))]))
                  (match instr
                    [(BinOp _ op _ (Var count) ty)
                      (when
                        (and
                          (compiler-backend-binop-shift-op? op)
                          (>= count 0)
                          (< count n))
                        ;; A width mismatch poisons the count for good. A cast
                        ;; count carries its source's mask.
                        (if (=
                          (if (> (array-ref cast-src count) 0)
                            (array-ref masks (- (array-ref cast-src count) 1))
                            (array-ref masks count))
                          (compiler-backend-shift-count-mask-width
                            (& (compiler_ir_types.ir-type-unpack ty))))
                          (set!
                            (array-ref reads count)
                            (+ (array-ref reads count) 1))
                          (set! (array-ref reads count) -1099511627776)))]
                    [_ unit]))))])))
    (for [v (iterator.range 0 n)]
      (when
        (and
          (= (array-ref defs v) 1)
          (> (array-ref masks v) 0)
          (< v (array-length use-counts))
          (or
            (and
              (> (array-ref reads v) 0)
              (= (array-ref use-counts v) (array-ref reads v)))
            (let
              [c : i64 (- (array-ref cast-of v) 1)]
              (and
                (>= c 0)
                (< c (array-length use-counts))
                (= (array-ref use-counts v) 1)
                (= (array-ref defs c) 1)
                (= (array-ref cast-src c) (+ v 1))
                (> (array-ref reads c) 0)
                (= (array-ref use-counts c) (array-ref reads c))))))
        (set! (array-ref out v) 1)))
    out))

(define (compiler-backend-binop-shift-op?
  [op : (& op compiler_ir_types.CompilerIrBinOp)]) : bool
  (match op
    [(Rotr) true]
    [_ (compiler_ir_types.compiler-ir-binop-shift? op)]))

;; The success label of a check that bounds_dom moved ahead of earlier ones says
;; how many checks its record holds. This finds a lost entry, not a wrong one: a
;; record with the entries out of order or with a wrong distance would pass.
(define (compiler-backend-bounds-record-whole? [label : i64] [earlier : i64]) : bool
  (= earlier (compiler_ir_types.compiler-ir-widened-label-count label)))

;; Without its whole record the abort could name the wrong access.
(define (compiler-backend-check-bounds-record! [label : i64] [earlier : i64]) : unit
  (unless
    (compiler-backend-bounds-record-whole? label earlier)
    (io.panic
      "internal compiler error: a widened bounds check lost part of its record")))

;; The shift count for a power-of-two scale > 1, or None. Scales are small
;; positive type sizes, so the scan is bounded.
(define (compiler-backend-power-of-two-shift [scale : i64]) : option_i64.Option
  (let
    [count : i64 0]
    [value : i64 scale]
    (while (and (> value 1) (= (% value 2) 0))
      (set! value (/ value 2))
      (+= count 1))
    (if (and (= value 1) (> count 0))
      (Some count)
      (None))))

;; `sibling-home` is the home of the other half of a fused load pair, or "": an
;; emergency bracket spans both loads, so the scratch must not be that home.
(define (compiler-backend-emit-load-float-address-to-var
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [dst : i64]
  [addr : String]
  [ty : (& compiler_ast_types.AstType)]
  [sibling-home : String]
  [backend-state : be_state.CompilerBackendState]) : String
  (let
    [dst-home : String
      (compiler-backend-var-register-home backend-state assignments dst)]
    [load-dst-home? : bool (string.eq dst-home "")]
    [load-reg : String
      (if load-dst-home?
        (be_operand.compiler-backend-scavenge-xmm-reg
          dst
          (be_operand.compiler-backend-one-exclude sibling-home)
          1
          "%xmm2"
          backend-state)
        dst-home)]
    (str_cat.str-cat
      (compiler-backend-emit-load-float-memory addr load-reg ty)
      (if load-dst-home?
        (be_operand.compiler-backend-emit-store-float-var
          assignments
          dst
          load-reg
          ty
          backend-state)
        ""))))

(define (compiler-backend-emit-load-scalar-address-to-var
  [type-segment-bases : i64]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [dst : i64]
  [addr : String]
  [ty : (& compiler_ast_types.AstType)]
  [exclude : (& (__tl_dyn-array String))]
  [exclude-n : i64]
  [planned-value : String]
  [backend-state : be_state.CompilerBackendState]) : String
  (let
    [dst-home : String
      (compiler-backend-var-register-home backend-state assignments dst)]
    (if (if (string.eq dst-home "")
      false
      (<= (be_operand.compiler-backend-type-size type-segment-bases ty) 8))
      (compiler-backend-emit-load-memory-to-reg
        type-segment-bases
        addr
        ty
        dst-home)
      (let
        [load-reg : String
          (if (string.eq planned-value "")
            ;; Callers that did not pick the load register scavenge one.
            (be_operand.compiler-backend-scavenge-reg-ref
              dst
              exclude
              exclude-n
              "%r8"
              backend-state)
            planned-value)]
        [seq : be_state.CompilerBackendAsmBuf
          (be_state.compiler-backend-asm-buf-with-capacity
            be_state.compiler-backend-asm-seq-capacity)]
        (be_state.compiler-backend-asm-append
          (&mut seq)
          (compiler-backend-emit-load-memory-to-reg
            type-segment-bases
            addr
            ty
            load-reg))
        (be_operand.compiler-backend-emit-store-var-into
          (&mut seq)
          assignments
          dst
          load-reg
          backend-state)
        (be_state.compiler-backend-asm-buf-finish (& seq))))))

(define (compiler-backend-param-register-exclude-count
  [backend-state : be_state.CompilerBackendState]
  [params : (& compiler_ir_types.CompilerIrParamSeq)]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]) : i64
  (let
    [count : i64 0]
    (for [position (iterator.range 0 params.len)]
      (match (compiler_ir_types.compiler-ir-param-seq-borrow params position)
        [(Param _ _ var-id)
          (match (be_operand.compiler-backend-emit-assignment-lookup
            backend-state
            assignments
            var-id)
            [(Some (Register _)) (+= count 1)]
            [(Some (RegisterPair _ _)) (+= count 2)]
            [_ unit])]))
    count))

(define (compiler-backend-param-register-exclude-fill-location
  [location : (& compiler_regalloc.CompilerRegLocation)]
  [out : (&mut (__tl_dyn-array String))]
  [index : i64]) : i64
  (match location
    [(Register reg)
      (set!
        (array-ref out index)
        (compiler_abi.compiler-abi-register-spelling reg))
      (+ index 1)]
    [(RegisterPair first second)
      (set!
        (array-ref out index)
        (compiler_abi.compiler-abi-register-spelling first))
      (set!
        (array-ref out (+ index 1))
        (compiler_abi.compiler-abi-register-spelling second))
      (+ index 2)]
    [_ index]))

(define (compiler-backend-param-register-exclude
  [backend-state : be_state.CompilerBackendState]
  [params : (& compiler_ir_types.CompilerIrParamSeq)]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]) : (__tl_dyn-array
    String)
  (let
    [n : i64
      (compiler-backend-param-register-exclude-count
        backend-state
        params
        assignments)]
    [out : (__tl_dyn-array String) (__tl_make-array String n)]
    [index : i64 0]
    (for [position (iterator.range 0 params.len)]
      (match (compiler_ir_types.compiler-ir-param-seq-borrow params position)
        [(Param _ _ var-id)
          (match (be_operand.compiler-backend-emit-assignment-lookup
            backend-state
            assignments
            var-id)
            [(Some location)
              (set!
                index
                (compiler-backend-param-register-exclude-fill-location
                  location
                  (&mut out)
                  index))]
            [(No) unit])]))
    out))

(define compiler-backend-c-abi-stage-exclude-count : i64
  8)

;; c-abi-stage-exclude plus one already-chosen scratch (so a 2nd scavenge differs).
(define (compiler-backend-c-abi-stage-exclude-with [extra : String]) : (__tl_dyn-array
    String)
  (let
    [a : (__tl_dyn-array String)
      (__tl_make-array String compiler-backend-c-abi-stage-exclude-count)]
    (set! (array-ref a 0) "%rax")
    (set! (array-ref a 1) "%rcx")
    (set! (array-ref a 2) "%rdx")
    (set! (array-ref a 3) "%r8")
    (set! (array-ref a 4) "%r9")
    (set! (array-ref a 5) "%rdi")
    (set! (array-ref a 6) "%rsi")
    (set! (array-ref a 7) extra)
    a))

(define (compiler-backend-copy-chunk-size [remaining : i64]) : i64
  (cond [(>= remaining 8) 8] [(>= remaining 4) 4] [(>= remaining 2) 2] [else 1]))

(define (compiler-backend-copy-chunk-type [chunk : i64]) : compiler_ast_types.AstType
  (cond [(= chunk 8) (U64)] [(= chunk 4) (U32)] [(= chunk 2) (U16)] [else (U8)]))

;; Provisioned thunk table size. Past it, copies stay inline: the cap keeps
;; the per-emission table a fixed allocation and the decision local.
(define compiler-backend-copy-thunk-capacity : i64
  8192)

(define (compiler-backend-state-copy-thunks
  [state : be_state.CompilerBackendState]) : backend_string_i64_map.Map
  (let
    [data : be_state.CompilerBackendStateData
      (be_state.compiler-backend-state-data state)]
    data.copy-thunks))

(define (compiler-backend-state-set-copy-thunks!
  [state : be_state.CompilerBackendState]
  [thunks : backend_string_i64_map.Map]) : unit
  (unsafe
    (set!
      (deref (be_state.compiler-backend-state-ptr state)).copy-thunks
      thunks)))

(define (compiler-backend-state-copy-thunk-bodies
  [state : be_state.CompilerBackendState]) : (__tl_dyn-array String)
  (let
    [data : be_state.CompilerBackendStateData
      (be_state.compiler-backend-state-data state)]
    data.copy-thunk-bodies))

(define (compiler-backend-state-set-copy-thunk-bodies!
  [state : be_state.CompilerBackendState]
  [bodies : (__tl_dyn-array String)]) : unit
  (unsafe
    (set!
      (deref (be_state.compiler-backend-state-ptr state)).copy-thunk-bodies
      bodies)))

(define (compiler-backend-state-copy-thunk-count
  [state : be_state.CompilerBackendState]) : i64
  (let
    [data : be_state.CompilerBackendStateData
      (be_state.compiler-backend-state-data state)]
    data.copy-thunk-count))

(define (compiler-backend-state-set-copy-thunk-count!
  [state : be_state.CompilerBackendState]
  [count : i64]) : unit
  (unsafe
    (set!
      (deref (be_state.compiler-backend-state-ptr state)).copy-thunk-count
      count)))

(define (compiler-backend-copy-thunk-size-count
  [state : be_state.CompilerBackendState]
  [bytes : i64]) : i64
  (let
    [data : be_state.CompilerBackendStateData
      (be_state.compiler-backend-state-data state)]
    [counts : (__tl_dyn-array i64) data.copy-thunk-size-counts]
    [len : i64 (array-length counts)]
    (if (= len 0)
      2
      (let
        [bucket : i64 (be_state.compiler-backend-copy-thunk-size-bucket bytes)]
        (if (and (>= bucket 0) (< bucket len))
          (array-ref counts bucket)
          0)))))

;; Arena for the registry's map and the keys and bodies it holds. It is
;; created on first use and rewound by `compiler-backend-copy-thunks-reset!`,
;; so nothing registered for one program survives that program's emission.
;; The emit-time arenas cannot host the registry (they are rewound around
;; program composition, underneath it) and the state's long-lived lazy arena
;; must not either: its pages are never reclaimed, so every thunk table and
;; body would still be live after the compile.
(define (compiler-backend-copy-thunk-arena-ensure!
  [state : be_state.CompilerBackendState]) : arena.Arena
  (let
    [data : (MutPtr be_state.CompilerBackendStateData)
      (be_state.compiler-backend-state-ptr state)]
    (unsafe
      (if (= (deref data).copy-thunk-arena 0)
        (let
          [home : arena.Arena (arena.current)]
          [owner : arena.Arena
            (unsafe
              (arena.from-raw-handle (arena.tl_arena_make_small)))]
          ;; lint-allow: raw-arena-op -- moved from the audited compiler_backend module.
          [_set-owner : unit (arena.set! owner)]
          [mark : arena.ArenaMark (arena.mark)]
          ;; lint-allow: raw-arena-op -- moved from the audited compiler_backend module.
          (arena.set! home)
          (set! (deref data).copy-thunk-arena (arena.raw-handle owner))
          (set! (deref data).copy-thunk-mark (arena.mark-raw-handle mark))
          owner)
        (unsafe
          (arena.from-raw-handle (deref data).copy-thunk-arena))))))

(define (compiler-backend-copy-thunk-registered?
  [key : (& str)]
  [backend-state : be_state.CompilerBackendState]) : bool
  (let
    [seen : backend_string_i64_map.Map
      (compiler-backend-state-copy-thunks backend-state)]
    (match (backend_string_i64_map.get-borrowed (& seen) key)
      [(LookupFound _) true]
      [(LookupMissing) false])))

;; Emit the body of a canonical thunk for `remaining` bytes (`remaining % 4 == 0`)
;; copying `0(src-reg)` -> `dst-bias(dst-reg)` using only `xmm-scratch`
;; (`movups`, `movsd`, `movss`). Neither `src-reg`, `dst-reg`, flags, nor any
;; other GP register is written.
(define (compiler-backend-emit-copy-bytes-chunks-canonical
  [dst-reg : (& str)]
  [src-reg : (& str)]
  [xmm-scratch : (& str)]
  [offset : i64]
  [remaining : i64]
  [dst-bias : i64]) : String
  (if (<= remaining 0)
    ""
    (let
      [src-disp : String
        (if (= offset 0)
          ""
          (string.int->string offset))]
      [dst-off : i64 (+ offset dst-bias)]
      [dst-disp : String
        (if (= dst-off 0)
          ""
          (string.int->string dst-off))]
      [chunk-xmm : String
        (if (string.eq xmm-scratch "%xmm2-5")
          (cond
            [(< remaining 16) "%xmm2"]
            [(= (bit-and (shr offset 4) 3) 0) "%xmm2"]
            [(= (bit-and (shr offset 4) 3) 1) "%xmm3"]
            [(= (bit-and (shr offset 4) 3) 2) "%xmm4"]
            [else "%xmm5"])
          (string.copy xmm-scratch))]
      (cond
        [(>= remaining 16)
          (str_cat.str-cat
            "    movups "
            src-disp
            "("
            src-reg
            "), "
            chunk-xmm
            "\n    movups "
            chunk-xmm
            ", "
            dst-disp
            "("
            dst-reg
            ")\n"
            (compiler-backend-emit-copy-bytes-chunks-canonical
              dst-reg
              src-reg
              xmm-scratch
              (+ offset 16)
              (- remaining 16)
              dst-bias))]
        [(>= remaining 8)
          (str_cat.str-cat
            "    movsd "
            src-disp
            "("
            src-reg
            "), "
            chunk-xmm
            "\n    movsd "
            chunk-xmm
            ", "
            dst-disp
            "("
            dst-reg
            ")\n"
            (compiler-backend-emit-copy-bytes-chunks-canonical
              dst-reg
              src-reg
              xmm-scratch
              (+ offset 8)
              (- remaining 8)
              dst-bias))]
        [else
          (str_cat.str-cat
            "    movss "
            src-disp
            "("
            src-reg
            "), "
            chunk-xmm
            "\n    movss "
            chunk-xmm
            ", "
            dst-disp
            "("
            dst-reg
            ")\n")]))))

;; Extract the exact XMM clobber bitmask (`1 << N` for `%xmmN`, rotating
;; `%xmm2-5` range by leading byte count, 0 for an empty body, or -1
;; fail-closed) from a canonical copy-thunk key (`bytes|src|dst|dst-bias|xmm`).
(define (compiler-backend-copy-thunk-key-xmm-mask
  [key : (& str)]
  [body : (& str)]) : i64
  (if (= (string.string-length body) 0)
    0
    (let
      [klen : i64 (string.string-length key)]
      [data : (Ptr u8)
        (unsafe
          (string-data key))]
      [bar : i64 (- klen 1)]
      (while (and
        (>= bar 0)
        (!= (be_state.compiler-backend-peephole-byte-at data bar) 124))
        (-= bar 1))
      (let
        [s : i64 (+ bar 1)]
        [len : i64 (- klen s)]
        (cond
          [(not
              (and
                (>= len 5)
                (= (be_state.compiler-backend-peephole-byte-at data s) 37)
                (=
                  (be_state.compiler-backend-peephole-byte-at data (+ s 1))
                  120)
                (=
                  (be_state.compiler-backend-peephole-byte-at data (+ s 2))
                  109)
                (=
                  (be_state.compiler-backend-peephole-byte-at data (+ s 3))
                  109)))
            -1]
          [(or (= len 5) (= len 6))
            (let
              [d0 : i64
                (be_state.compiler-backend-peephole-byte-at data (+ s 4))]
              (cond
                [(or (< d0 48) (> d0 57)) -1]
                [(= len 5) (shl 1 (- d0 48))]
                [else
                  (let
                    [d1 : i64
                      (be_state.compiler-backend-peephole-byte-at data (+ s 5))]
                    (if (or (< d1 48) (> d1 57))
                      -1
                      (let
                        [reg : i64 (+ (* (- d0 48) 10) (- d1 48))]
                        (if (< reg 16)
                          (shl 1 reg)
                          -1))))]))]
          [(and
              (= len 7)
              (= (be_state.compiler-backend-peephole-byte-at data (+ s 4)) 50)
              (= (be_state.compiler-backend-peephole-byte-at data (+ s 5)) 45)
              (= (be_state.compiler-backend-peephole-byte-at data (+ s 6)) 53))
            (let
              [i : i64 0]
              [bytes : i64 0]
              [ok : bool true]
              (while (and
                ok
                (< i bar)
                (!= (be_state.compiler-backend-peephole-byte-at data i) 124))
                (let
                  [ch : i64 (be_state.compiler-backend-peephole-byte-at data i)]
                  (if (and (>= ch 48) (<= ch 57))
                    (set!
                      bytes
                      (if (< bytes 64)
                        (+ (* bytes 10) (- ch 48))
                        64))
                    (set! ok false)))
                (+= i 1))
              (cond
                [(or
                    (not ok)
                    (= i 0)
                    (<= bytes 0)
                    (!= (be_state.compiler-backend-peephole-byte-at data i) 124))
                  -1]
                [(>= bytes 64) 60]
                [(>= bytes 48) 28]
                [(>= bytes 32) 12]
                [else 4]))]
          [else -1])))))

;; Register `key`'s thunk (its instruction text is `body`) and return the
;; symbol to call. The index is the registration order, so the symbols and the
;; emitted program text depend only on emission order.
(define (compiler-backend-copy-thunk-register
  [key : String]
  [body : String]
  [backend-state : be_state.CompilerBackendState]) : String
  (let
    [seen : backend_string_i64_map.Map
      (compiler-backend-state-copy-thunks backend-state)]
    (match (backend_string_i64_map.get-borrowed (& seen) (& key))
      [(LookupFound index)
        (str_cat.str-cat "tl_copy_chunks_" (string.int->string index))]
      [(LookupMissing)
        (let
          [index : i64 (compiler-backend-state-copy-thunk-count backend-state)]
          [bodies : (__tl_dyn-array String)
            (compiler-backend-state-copy-thunk-bodies backend-state)]
          [xmm-mask : i64
            (compiler-backend-copy-thunk-key-xmm-mask (& key) (& body))]
          [masks : (__tl_dyn-array i64)
            (be_state.compiler-backend-state-copy-thunk-xmm-masks backend-state)]
          (if (< index (array-length bodies))
            (set! (array-ref bodies index) body)
            (begin
              (__tl_array-push! bodies body)
              (compiler-backend-state-set-copy-thunk-bodies!
                backend-state
                bodies)))
          (if (< index (array-length masks))
            (set! (array-ref masks index) xmm-mask)
            (begin
              (__tl_array-push! masks xmm-mask)
              (be_state.compiler-backend-state-set-copy-thunk-xmm-masks!
                backend-state
                masks)))
          (backend_string_i64_map.insert-ref! (&mut seen) key index)
          (compiler-backend-state-set-copy-thunks! backend-state seen)
          (compiler-backend-state-set-copy-thunk-count!
            backend-state
            (+ index 1))
          (str_cat.str-cat "tl_copy_chunks_" (string.int->string index)))])))

;; The emission's thunk text, in registration order, as a run of leaf
;; functions in the ordinary executable section. Debug/backtrace emissions
;; never register a thunk (`compiler-backend-copy-thunk-applies?`), so no
;; `.cfi` or backtrace row describes code whose crash site has no source line.
(define (compiler-backend-copy-thunk-text
  [program-index : be_state.CompilerBackendProgramIndex]) : String
  (if (<=
    (compiler-backend-state-copy-thunk-count program-index.backend-state)
    0)
    ""
    (let
      [bodies : (__tl_dyn-array String)
        (compiler-backend-state-copy-thunk-bodies program-index.backend-state)]
      [buf : text_buf.TextBuf (text_buf.append (text_buf.empty) "    .text\n")]
      (for [index
        (iterator.range
          0
          (compiler-backend-state-copy-thunk-count program-index.backend-state))]
        (set!
          buf
          (text_buf.append
            (text_buf.append
              (text_buf.append
                (text_buf.append buf "tl_copy_chunks_")
                (string.int->string index))
              ":\n")
            (str_cat.str-cat
              (owned_view.compiler-owned-element-view (& bodies) index)
              "    ret\n"))))
      (text_buf.render buf))))

(define (compiler-backend-c-memory-stack-dst-address
  [base-offset : i64]
  [copy-offset : i64]) : String
  (str_cat.str-cat (string.int->string (+ base-offset copy-offset)) "(%rsp)"))

(define (compiler-backend-c-memory-stack-xmm-mnemonic [chunk : i64]) : String
  (if (>= chunk 8)
    "movq"
    "movd"))

(define (compiler-backend-emit-c-memory-stack-copy-chunks
  [type-segment-bases : i64]
  [dst-offset : i64]
  [src-reg : String]
  [xmm-scratch : String]
  [copy-offset : i64]
  [remaining : i64]) : String
  (if (<= remaining 0)
    ""
    (if (>= remaining 16)
      (str_cat.str-cat
        "    movups "
        (be_facts.compiler-backend-copy-address copy-offset src-reg)
        ", "
        xmm-scratch
        "\n    movups "
        xmm-scratch
        ", "
        (compiler-backend-c-memory-stack-dst-address dst-offset copy-offset)
        "\n"
        (compiler-backend-emit-c-memory-stack-copy-chunks
          type-segment-bases
          dst-offset
          src-reg
          xmm-scratch
          (+ copy-offset 16)
          (- remaining 16)))
      (let
        [chunk : i64 (compiler-backend-copy-chunk-size remaining)]
        (if (< chunk 4)
          ;; XMM `movd` is a four-byte transfer even when the logical tail is
          ;; one or two bytes.  Use the low GP sub-register of the source-stage
          ;; register (`src-reg`) for an exact tail transfer.  When a further
          ;; chunk follows, preserve and restore that stage pointer in
          ;; `xmm-scratch` so no additional GP scratch is needed.
          (let
            [chunk-ty : compiler_ast_types.AstType
              (compiler-backend-copy-chunk-type chunk)]
            [suffix : String
              (compiler-backend-width-suffix
                (be_operand.compiler-backend-type-size
                  type-segment-bases
                  chunk-ty))]
            [part : String
              (compiler-backend-register-part
                src-reg
                (be_operand.compiler-backend-type-size
                  type-segment-bases
                  chunk-ty))]
            [preserve? : bool (> remaining chunk)]
            (str_cat.str-cat
              (if preserve?
                (asm2 "    movq " src-reg xmm-scratch)
                "")
              "    mov"
              suffix
              " "
              (be_facts.compiler-backend-copy-address copy-offset src-reg)
              ", "
              part
              "\n    mov"
              suffix
              " "
              part
              ", "
              (compiler-backend-c-memory-stack-dst-address
                dst-offset
                copy-offset)
              "\n"
              (if preserve?
                (asm2 "    movq " xmm-scratch src-reg)
                "")
              (compiler-backend-emit-c-memory-stack-copy-chunks
                type-segment-bases
                dst-offset
                src-reg
                xmm-scratch
                (+ copy-offset chunk)
                (- remaining chunk))))
          (let
            [mnemonic : String
              (compiler-backend-c-memory-stack-xmm-mnemonic chunk)]
            (str_cat.str-cat
              "    "
              mnemonic
              " "
              (be_facts.compiler-backend-copy-address copy-offset src-reg)
              ", "
              xmm-scratch
              "\n    "
              mnemonic
              " "
              xmm-scratch
              ", "
              (compiler-backend-c-memory-stack-dst-address
                dst-offset
                copy-offset)
              "\n"
              (compiler-backend-emit-c-memory-stack-copy-chunks
                type-segment-bases
                dst-offset
                src-reg
                xmm-scratch
                (+ copy-offset chunk)
                (- remaining chunk)))))))))

(define (compiler-backend-emit-c-memory-stack-arg-with-regs
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [value : compiler_ir_types.CompilerIrValue]
  [stack-idx : i64]
  [size : i64]
  [src-reg : String]
  [copy-xmm : String]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (let
    [dst-offset : i64
      (be_facts.compiler-backend-outgoing-stack-arg-store-offset
        target
        convention
        stack-idx
        size
        backend-state)]
    [src-asm
      (try
        (be_operand.compiler-backend-emit-load-value
          assignments
          value
          (compiler-backend-register-spelling src-reg)
          backend-state))]
    (Ok
      (str_cat.str-cat
        src-asm
        (compiler-backend-emit-c-memory-stack-copy-chunks
          type-segment-bases
          dst-offset
          src-reg
          copy-xmm
          0
          size)))))

;; The copy of one by-value aggregate to the outgoing stack area, emitted while
;; other arguments of the call may already sit in their registers. Both scratch
;; registers must therefore be outside the argument banks: the stage register
;; excludes every GP argument register, and only System V copies an aggregate
;; here, where %xmm15 carries no argument and survives no call.
(define (compiler-backend-emit-c-memory-stack-arg
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [value : compiler_ir_types.CompilerIrValue]
  [stack-idx : i64]
  [size : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (compiler-backend-emit-c-memory-stack-arg-with-regs
    type-segment-bases
    target
    convention
    assignments
    value
    stack-idx
    size
    (compiler-backend-stack-call-arg-stage backend-state)
    "%xmm15"
    backend-state))

;; Whether the argument at the given bank indexes is passed on the stack.
;; Windows shares one positional slot bank (`position`); System V keeps
;; the integer and float banks independent, so an arg spills only once its own
;; bank is exhausted (rdi..r9 / xmm0..xmm7).
(define (compiler-backend-stack-call-arg-for-banks?
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [is-float : bool]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]) : bool
  (compiler_abi.compiler-abi-stack-call-arg-for-banks?
    (be_state.compiler-backend-target-abi target)
    convention
    is-float
    int-idx
    float-idx
    position))

(define (compiler-backend-group-pair-reserve
  [backend-state : be_state.CompilerBackendState]) : i64
  (be_state.compiler-backend-function-state-i64
    (be_state.compiler-backend-state-function-state backend-state)
    be_state.compiler-backend-function-i64-group-pair-reserve))

(define (compiler-backend-spmd-symbol-prefix?
  [backend-state : be_state.CompilerBackendState]
  [name : i64]
  [prefix : String]) : bool
  (be_operand.compiler-backend-string-prefix-at?
    (be_state.compiler-backend-symbol-text-state backend-state name)
    prefix
    0))

(define (compiler-backend-spmd-varying-return-function?
  [backend-state : be_state.CompilerBackendState]
  [name : i64]) : bool
  (compiler-backend-spmd-symbol-prefix?
    backend-state
    name
    "__tl_spmd_ret_varying_"))

(define (compiler-backend-spmd-mask-return-function?
  [backend-state : be_state.CompilerBackendState]
  [name : i64]) : bool
  (compiler-backend-spmd-symbol-prefix?
    backend-state
    name
    "__tl_spmd_ret_mask_"))

;; The destination's home register, or "" if it is spilled / has no home. Used to
;; load a move's source directly into the destination register (1 instr) instead
;; of routing through %rax and storing back (2 instrs).
(define (compiler-backend-var-register-home
  [backend-state : be_state.CompilerBackendState]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [var : i64]) : String
  (match (be_operand.compiler-backend-emit-assignment-lookup
    backend-state
    assignments
    var)
    [(Some location)
      (match location
        [(or (Register r) (RegisterPair r _))
          (compiler_abi.compiler-abi-register-spelling r)]
        [_ ""])]
    [_ ""]))

;; #8894: a float parameter word that arrives in the incoming stack area and
;; lives in a frame slot is copied memory to memory through a volatile register.
;; Picking that register at the word's place in the walk was unsound: the
;; earlier parameters already occupy their homes, the scavenger's occupancy
;; is the cursor the body left behind, and its XMM pool (%xmm2-%xmm5) runs
;; out when those four are pinned parameter homes, so the pick fell back to a
;; pinned register and overwrote that parameter. These copies are entry
;; copies instead: they run first, before any incoming register is written,
;; when only the incoming argument registers are live. Use the first XMM past
;; the argument bank only when it is volatile. Otherwise copy the bits through
;; RAX, which neither Internal convention uses for incoming arguments or the
;; private SPMD block pointer. In particular, Windows XMM0-5 are all arguments
;; and XMM6 must be preserved; choosing it would require a new callee save.
(define (compiler-backend-param-entry-memory-copy
  [target : be_state.CompilerBackendTarget]
  [src : (& src str)]
  [dst : (& dst str)]
  [ty : (& ty compiler_ast_types.AstType)]) : String
  (let
    [abi : compiler_abi.CompilerRegTargetAbi
      (be_state.compiler-backend-target-abi target)]
    [args : i64
      (compiler_abi.compiler-abi-float-arg-register-count abi (Internal))]
    [sse? : bool
      (<
        args
        (compiler_abi.compiler-abi-caller-saved-xmm-register-count
          abi
          (Internal)))]
    [f32? : bool
      (match ty
        [(F32) true]
        [_ false])]
    [mov : String
      (if sse?
        (be_operand.compiler-backend-float-move ty)
        (if f32?
          "movl"
          "movq"))]
    [stage : String
      (if sse?
        (compiler_abi.compiler-abi-register-spelling
          (compiler_abi.compiler-abi-xmm-register-id args))
        (if f32?
          "%eax"
          "%rax"))]
    (str_cat.str-cat (asm2-op mov src stage) (asm2-op mov stage dst))))