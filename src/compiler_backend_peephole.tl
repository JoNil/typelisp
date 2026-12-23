;; compiler_backend_peephole.tl - Legacy-text frame lowering, stack probes and Win64 unwind.
(import compiler_backend_operands as be_operand)
(import compiler_backend_state as be_state)
(import stdlib.comptime)
(import stdlib.iterator)
(import compiler_ir_types)
(import compiler_abi)
(import compiler_regalloc)
(import stdlib.text_buf)
(import stdlib.text_buf_borrowed)
(import stdlib.vector)
(import compiler_intern as ci)
(import stdlib.arena)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as backend_string_i64_map)

;; Block labels are interned ids, so their maps are integer-keyed.
(import (hashmap.hashmap i64 i64) as backend_label_i64_map)
(import stdlib.string)
(import compiler_str_cat as str_cat)

(define (has-bits? [flags : i64] [mask : i64]) : bool
  (!= (bit-and flags mask) 0))

(define (asm-byte [data : (Ptr u8)] [i : i64]) : i64
  (be_state.compiler-backend-peephole-byte-at data i))

(define (asm-u16 [data : (Ptr u8)] [i : i64]) : u16
  (unsafe
    (ptr-read (ptr-cast (ptr-offset data i) : (Ptr u16)))))

(define (asm-u32 [data : (Ptr u8)] [i : i64]) : u32
  (unsafe
    (ptr-read (ptr-cast (ptr-offset data i) : (Ptr u32)))))

(define (asm-i64 [data : (Ptr u8)] [i : i64]) : i64
  (unsafe
    (ptr-read (ptr-cast (ptr-offset data i) : (Ptr i64)))))

(define (asm-eq? [data : (Ptr u8)] [s : i64] [e : i64] [lit : (& str)]) : bool
  (be_operand.compiler-backend-peephole-range-eq? data s e lit))

(define (asm-byte-is? [data : (Ptr u8)] [pos : i64] [byte : i64]) : bool
  (= (asm-byte data pos) byte))

(define (asm-prefix? [data : (Ptr u8)] [s : i64] [e : i64] [lit : (& lit str)]) : bool
  (be_operand.compiler-backend-peephole-prefix-eq? data s e lit))

(defmacro (asm-any?
  [predicate : Expr]
  [data : Expr]
  [start : Expr]
  [end : Expr]
  [literals : Expr ...]) : bool
  (let
    [checks : comptime.ExprList (comptime.expr-list-empty)]
    [i : i64 (comptime.expr-list-length literals)]
    (while (> i 0)
      (-= i 1)
      (set!
        checks
        (comptime.expr-list-cons
          `(,predicate ,data ,start ,end ,(comptime.expr-list-nth literals i))
          checks)))
    `(or ,@checks)))

;; True when `label`'s entry carries phi copies: the block starts with a Phi, so
;; `compiler-backend-leading-phi-copies-seq` builds a (possibly empty) copy list
;; for every incoming edge and the emitter renders it on the way in.
(define (compiler-backend-phi-target?
  [function-state : be_state.CompilerBackendFunctionState]
  [label : i64]) : bool
  (if (=
    (be_state.compiler-backend-function-state-i64
      function-state
      be_state.compiler-backend-function-i64-current-phi-target-count)
    0)
    false
    (let
      [targets : be_state.BackendSymbolSeq
        (be_state.compiler-backend-function-state-phi-targets function-state)]
      (be_state.compiler-backend-symbol-list-contains-id? (& targets) label))))

(define (compiler-backend-branch-needs-phi-copies?
  [function-state : be_state.CompilerBackendFunctionState]
  [true-label : i64]
  [false-label : i64]) : bool
  (or
    (compiler-backend-phi-target? function-state true-label)
    (compiler-backend-phi-target? function-state false-label)))

;; Compact per-block deduplication state for `predcount-build-seq`, hoisted
;; across all blocks of a function and stamped with `stamp = b + 1` so common
;; 1-2 successor blocks allocate zero maps and Switches share one map.
(defstruct PredSeen
  (none i64)
  (s0 i64)
  (s1 i64)
  (stamp i64)
  (use-map? bool)
  (map-ready? bool)
  (seen backend_label_i64_map.Map))

;; Record one successor label for a block in `predcount-build-seq`, deduplicating
;; inline for the common 1-2 successor case and spilling to `seen` only on 3+.
(define (compiler-backend-peephole-predcount-note!
  [lbl : i64]
  [st : (&mut PredSeen)]
  [out : (&mut backend_label_i64_map.Map)]) : unit
  (let
    [fresh? : bool false]
    (if st.use-map?
      (when
        (!= (backend_label_i64_map.get-value-or (& st.seen) lbl 0) st.stamp)
        (backend_label_i64_map.insert-ref! (&mut st.seen) lbl st.stamp)
        (set! fresh? true))
      (when
        (and (!= lbl st.s0) (!= lbl st.s1))
        (cond
          [(= st.s0 st.none) (set! st.s0 lbl)]
          [(= st.s1 st.none) (set! st.s1 lbl)]
          [else
            (unless
              st.map-ready?
              (set! st.seen (backend_label_i64_map.with-capacity 16))
              (set! st.map-ready? true))
            (backend_label_i64_map.insert-ref! (&mut st.seen) st.s0 st.stamp)
            (backend_label_i64_map.insert-ref! (&mut st.seen) st.s1 st.stamp)
            (backend_label_i64_map.insert-ref! (&mut st.seen) lbl st.stamp)
            (set! st.use-map? true)])
        (set! fresh? true)))
    (when
      fresh?
      (let
        [prev : i64 (backend_label_i64_map.get-value-or out lbl 0)]
        (backend_label_i64_map.insert-ref! out lbl (+ 1 prev))))))

;; Count predecessors of every block from the AUTHORITATIVE CFG successor set
;; (explicit Jump / Branch / Switch targets PLUS the implicit fall-through to
;; the layout-next block). Single iterative pass with inline dedup for the
;; common 1-2 successor case and zero per-block map allocations.
(define (compiler-backend-peephole-predcount-build-seq
  [blocks : (& blocks compiler_ir_types.CompilerIrBlockSeq)]
  [index : i64]
  [counts : backend_label_i64_map.Map]) : backend_label_i64_map.Map
  (let
    [out : backend_label_i64_map.Map counts]
    [block-count : i64 (compiler_ir_types.compiler-ir-block-seq-count blocks)]
    [none : i64 (compiler_ir_types.compiler-ir-label-none)]
    [st : PredSeen
      (PredSeen
        none
        none
        none
        0
        false
        false
        (backend_label_i64_map.with-capacity 0))]
    (for [b (iterator.range index block-count)]
      (match (compiler_ir_types.compiler-ir-block-seq-borrow blocks b)
        [(Block _ instrs)
          (let
            [n : i64 instrs.len]
            [next-label : i64
              (if (< (+ b 1) block-count)
                (match (compiler_ir_types.compiler-ir-block-seq-borrow
                  blocks
                  (+ b 1))
                  [(Block nl _) nl])
                none)]
            (set! st.s0 none)
            (set! st.s1 none)
            (set! st.stamp (+ b 1))
            (set! st.use-map? false)
            (for [ii (iterator.range 0 n)]
              (match (compiler_ir_types.compiler-ir-instr-seq-borrow instrs ii)
                [(Jump lbl)
                  (compiler-backend-peephole-predcount-note!
                    lbl
                    (&mut st)
                    (&mut out))]
                [(or (Branch _ tl fl) (TotalEnumBranch _ tl fl))
                  (compiler-backend-peephole-predcount-note!
                    tl
                    (&mut st)
                    (&mut out))
                  (compiler-backend-peephole-predcount-note!
                    fl
                    (&mut st)
                    (&mut out))]
                [(or (Switch _ _ cases dl _) (TotalEnumSwitch _ _ cases dl _))
                  (compiler-backend-peephole-predcount-note!
                    dl
                    (&mut st)
                    (&mut out))
                  (for [ci (iterator.range 0 cases.len)]
                    (match (compiler_ir_types.compiler-ir-switch-case-seq-borrow
                      cases
                      ci)
                      [(Case _ cl)
                        (compiler-backend-peephole-predcount-note!
                          cl
                          (&mut st)
                          (&mut out))]))]
                [_ unit]))
            (when
              (and
                (compiler_ir_types.compiler-ir-label-some? next-label)
                (or
                  (= n 0)
                  (not
                    (compiler_ir_types.compiler-ir-instr-terminator?
                      (compiler_ir_types.compiler-ir-instr-seq-borrow
                        instrs
                        (- n 1))))))
              (compiler-backend-peephole-predcount-note!
                next-label
                (&mut st)
                (&mut out))))]))
    out))

;; ============================================================================
;; M-G3 stage 1: rsp-relative frame addressing (behavior-neutral rebase).
;;
;; Every frame slot is emitted rbp-relative (`-K(%rbp)`; prologue: pushq %rbp /
;; movq %rsp,%rbp / subq $frame,%rsp), so `-K(%rbp)` == `(frame-K)(%rsp)`
;; whenever %rsp still sits at its post-prologue value. The final frame constant
;; is only known AFTER the body is emitted (emergency-scavenge use grows the
;; callee-save area and appends extra slots), so the rebase runs as a
;; post-emission text pass over the function's post-prologue text -- this is the
;; single point where the per-function frame model (frame constant + rbp-or-rsp
;; choice) is applied; stage 2 (frame-pointer omission) changes only the
;; prologue/epilogue and the bias fed to this pass.
;;
;; The pass PROVES rsp-constancy line by line instead of assuming it:
;;   * `delta` tracks any in-body %rsp displacement (bytes pushed beyond the
;;     prologue sub), such as a runtime-abort tail's operand pushes or a
;;     conservative fallback emitter's window. (The SIMD staging sequences
;;     use a frame region instead, #7497.) All such windows are straight-line
;;     and balanced within one instruction emission; a label inside a
;;     nonzero-delta window, or a net-negative delta, fails the audit. C-ABI
;;     outgoing args and arg/phi cycle temps are pre-reserved frame uses and
;;     create no such dips.
;;   * `pushq MEM` computes its address BEFORE %rsp moves; `popq MEM` AFTER --
;;     the delta updates are ordered accordingly.
;;   * `leave` and any other %rsp write (`leaq slot,%rsp` pop-restore
;;     epilogues, the closure adapters' `movq %rbp,%rsp`) end rsp validity;
;;     validity resumes at the next label (labels are only reachable at
;;     delta 0). A frame reference while %rsp is unknown fails the audit.
;;   * POSITIVE rbp offsets (incoming stack args at 16+8k(%rbp) and tail-call
;;     final stack-arg stores into those same slots) are LEFT on rbp: %rbp is
;;     still materialized in stage 1, and those accesses stay valid regardless
;;     of %rsp motion. Stage 2 rebases them with its adjusted constant.
;;   * Indexed rbp forms (`(%rbp,...`), a bare `(%rbp)`, or a rewritten offset
;;     that would go negative fail the audit (none are emitted today).
;; On ANY audit failure the ORIGINAL text is returned unchanged -- that
;; function simply keeps rbp addressing (needs-rbp), preserving behavior.
(defstruct CompilerBackendRspRebaseResult
  (text String)
  (ok bool)
  ;; RG-1: the callee-saved registers some instruction of the body NAMES --
  ;; every line the pass did not classify as a CSR save/restore or as one of
  ;; the epilogue's own CSR pops. Zero on a failed audit and on the non-push
  ;; path, where nothing consumes it.
  (csr-ref-mask i64))

;; Per-function profitability facts collected during the initial FPO rebase
;; pass so the caller can decide whether a fixed `%rbp = %rsp + anchor` frame
;; base saves encoded bytes without touching register allocation.
(defstruct CompilerBackendRbpAnchorPlan
  (rbp-used bool)
  (epilogues i64)
  (save0 i64)
  (save112 i64)
  (save128 i64)
  (save240 i64))

(define (compiler-backend-rbp-anchor-plan-empty) : CompilerBackendRbpAnchorPlan
  (CompilerBackendRbpAnchorPlan false 0 0 0 0 0))

(defstruct CompilerBackendRspRebaseAnchoredResult
  (text String)
  (ok bool)
  (csr-ref-mask i64)
  (anchor-plan CompilerBackendRbpAnchorPlan))

;; Index of the first "(%rbp" occurrence in [start,end), or -1. Jumps between
;; '(' bytes a word at a time instead of stepping every byte.
(define (compiler-backend-rsp-rebase-find-rbp
  [data : (Ptr u8)]
  [start : i64]
  [end : i64]) : i64
  (let
    [stop : i64 (- end 4)]
    [i : i64 start]
    [found : i64 -1]
    [done : bool false]
    (while (and (not done) (<= (+ i 5) end))
      (let
        [pos : i64
          (be_operand.compiler-backend-peephole-scan-byte-range data i stop 40)]
        (if (>= pos stop)
          (set! done true)
          (if (and
            (asm-byte-is? data (+ pos 1) 37)
            (asm-byte-is? data (+ pos 2) 114)
            (asm-byte-is? data (+ pos 3) 98)
            (asm-byte-is? data (+ pos 4) 112))
            (begin
              (set! found pos)
              (set! done true))
            (set! i (+ pos 1))))))
    found))

;; Start index of the signed decimal immediately preceding `pos`, or -1 when
;; there is none (a bare/indexed form the audit must reject).
(define (compiler-backend-rsp-rebase-int-start
  [data : (Ptr u8)]
  [line-start : i64]
  [pos : i64]) : i64
  (let
    [j : i64 pos]
    (while (and
      (> j line-start)
      (let
        [b : i64 (asm-byte data (- j 1))]
        (and (>= b 48) (<= b 57))))
      (-= j 1))
    (if (= j pos)
      -1
      (if (and (> j line-start) (asm-byte-is? data (- j 1) 45))
        (- j 1)
        j))))

;; Parse the (optionally '-'-signed) decimal in [start,end).
(define (compiler-backend-rsp-rebase-parse-int
  [data : (Ptr u8)]
  [start : i64]
  [end : i64]) : i64
  (let
    [neg : bool (asm-byte-is? data start 45)]
    [v : i64 0]
    (for [j
      (iterator.range
        (if neg
          (+ start 1)
          start)
        end)]
      (set! v (+ (* v 10) (- (asm-byte data j) 48))))
    (if neg
      (- 0 v)
      v)))

;; ============================================================================
;; GAP1 / Win64 FPO: push-style CSR prologue saves.
;;
;; The mov-form CSR save/restore (`movq %rXX, -K(%rbp)` / `movq -K(%rbp), %rXX`
;; / the pop-run `leaq -K(%rbp), %rsp; popq ...`) is converted AT THE REBASE
;; SEAM into clang's push form: the caller's prologue becomes
;;     pushq %r12 [.. pushq %rbp]      (plan-saved CSRs, slot-idx order)
;;     subq $S, %rsp                   (S = frame + pad; pad keeps alignment)
;; and the pass (push mode = fpo AND push-count > 0):
;;   * DELETES the save/restore movq lines (their slots -- the callee-save
;;     reservation inside `frame` -- become dead pad; the frame constant is
;;     NOT shrunk because the reservation sits mid-frame between the var area
;;     and the group/outgoing/emergency regions, so the offset span is fixed),
;;   * rewrites the pop-run entry `leaq CSRSLOT(%rbp), %rsp` to
;;     `addq $(S+delta), %rsp` (rsp -> the pushed area; the existing popq run
;;     then restores the same registers in the same order: the pop-run pops
;;     lowest-address-slot first = highest slot idx = exactly reverse push
;;     order) and the trailing `leave` folds to NOTHING (rsp is already at
;;     the return address; the fold amount D+delta must be exactly 0),
;;   * rewrites a bare `leave` (mov-restore epilogues, whose restore movs were
;;     deleted) to `addq $(S+delta), %rsp` + the full popq run.
;; Frame model: total displacement D = 8*n + S with S = frame + (n odd ? 0 : 8)
;; so D % 16 == 8 exactly like the no-push subq $(frame+8) -- call alignment
;; holds.
;; The pushes occupy [entry_rsp-8n, entry_rsp-8), so local slots shift down 8n:
;;   negative K:  -K(%rbp) -> (S + delta - K)(%rsp)      (bias_neg = S)
;;   positive X:  +X(%rbp) -> (S + 8n - 8 + delta + X)(%rsp)  (bias_pos; the
;;     incoming-arg area is caller memory at fixed absolute addresses)
;; (n = 0 keeps the stage-2 single-bias formulas byte-identical.)
;; Soundness of the line classification: the ONLY emitters that reference the
;; callee-save slots (offset -(8*(slot-vars+idx+1)), idx in the plan-saved set)
;; are emit-save-callee-reg / emit-restore-callee-reg / the pop-run leaq --
;; group word1 slots start at frame-slots+1 (above every reserved CSR slot) and
;; emergency slots sit below frame-slots-emergency-max, so a saved-CSR-slot
;; offset is unambiguous. Any OTHER line shape referencing one fails the audit
;; (keep-rbp fallback on the ORIGINAL text stays correct: mov saves intact).
;; Win64 uses the same conversion, with every prologue push described by
;; `.seh_pushreg` and no `.seh_setframe`. Both Internal save maps use slots
;; 0..4 = r12..r15,rbx and 5 = rbp. "" = not saved.
(define (compiler-backend-rsp-rebase-make-push-regs) : (__tl_dyn-array String)
  (let
    [regs : (__tl_dyn-array String) (__tl_make-array String 8)]
    [idx : i64 0]
    (while (< idx (array-length regs))
      (set! (array-ref regs idx) "")
      (+= idx 1))
    regs))

;; Shared no-push array for the stage-1 / adapter / fallback call sites.
(define compiler-backend-rsp-rebase-no-push : (__tl_dyn-array String)
  (compiler-backend-rsp-rebase-make-push-regs))

;; ============================================================================
;; T1-6 (a): System V red-zone leaf frames.
;;
;; The SysV AMD64 ABI reserves the 128 bytes below %rsp -- the RED ZONE -- to
;; the running function: the kernel skips them when it builds a signal frame,
;; and nothing else (interrupt, debugger stub) may write there either. A
;; function that makes no RETURNING call therefore needs no stack pointer
;; adjustment at all: it can leave %rsp at its entry value and address every
;; frame slot at a NEGATIVE displacement. This is X86FrameLowering's red-zone
;; rule (SysV, no frame pointer, stack size <= 128) and it deletes both the
;; prologue `subq $N, %rsp` and the epilogue `addq`.
;;
;; Three facts make it sound here, and every one of them is checked:
;;
;;  1. NO RETURNING CALL. `compiler-backend-function-bool-call-align-needed` is
;;     the FINAL-TEXT census of calls that come back to this function. The
;;     out-of-line `never` handlers (tl_oob_abort*, tl_div_abort*,
;;     tl_shift_abort*, tl_panic_at, tl_oom_abort, tl_region_abort) are excluded
;;     from it for the alignment argument and are excluded from the red zone for
;;     the same reason: control never returns, so whatever the handler does to
;;     the stack below %rsp -- including the return address its `call` pushes --
;;     cannot be observed here, and by the time the `call` is reached every
;;     reported value already sits in an argument register. A tail `jmp` is not
;;     a call: the epilogue has already restored the entry %rsp (with a red-zone
;;     frame it never moved), so the tail target opens a fresh frame below it
;;     and our slots are dead. A `syscall` fails the FPO audit outright.
;;
;;  2. NOTHING WRITES BELOW %rsp WHILE A SLOT IS LIVE. The body's own stack
;;     motion -- abort-site argument staging (`pushq LEN; pushq IDX; ...; popq;
;;     popq`), c-ABI dip windows (`subq $X,%rsp ... addq $X,%rsp`), phi
;;     cycle-break pushes -- dips BELOW %rsp, exactly where red-zone slots
;;     would sit. (SIMD staging is a frame region, so it is one of those
;;     slots, #7497.) Instead of refusing those functions the slot region is
;;     anchored `guard` bytes LOWER, `guard` being the deepest dip the body
;;     reaches (compiler-backend-text-max-rsp-dip runs the rebase audit's own
;;     delta walk over the final text). Every transient
;;     push then lands strictly ABOVE every slot -- and still READS the slots it
;;     stages from correctly, because the rebase re-biases each reference by the
;;     running delta. This is the "push above the red-zone slots" resolution of
;;     the abort-site edge: no extra instruction is emitted at any abort site.
;;
;;  3. EVERYTHING FITS: `guard + frame <= 128`.
;;
;; Alignment: with no adjustment %rsp keeps its entry value, so `%rsp % 16 == 8`
;; at an abort `call` where a framed function would have had 0. That is exactly
;; the situation the dropped alignment pad already produces for a bare frame,
;; and the argument is the one recorded on call-align-needed: the abort chain
;; links no libc, prints through raw syscalls and never spills through a
;; 16-byte-aligned SSE move, so it inherits no alignment duty.
;;
;; Excluded: Windows (the x64 ABI has NO red zone -- the kernel may write below
;; %rsp freely, so :71008 and every Win64 path keep their frame), any function
;; with outgoing stack-argument space (those are POSITIVE `N(%rsp)` offsets and
;; would land on the return address once the prologue stops moving %rsp), and
;; shrink-wrapped functions (their prologue is spliced at an interior label,
;; outside this pass's displacement model).
(define compiler-backend-red-zone-limit : i64
  128)

(define (compiler-backend-red-zone-guard
  [backend-state : be_state.CompilerBackendState]) : i64
  (be_state.compiler-backend-function-state-i64
    (be_state.compiler-backend-state-function-state backend-state)
    be_state.compiler-backend-function-i64-red-zone-guard))

(defmacro (rsp-destination? [data : Expr] [start : Expr] [end : Expr]) : Expr
  `(and
    (>= (- ,end ,start) 6)
    (asm-byte-is? ,data (- ,end 1) 112)
    (asm-byte-is? ,data (- ,end 6) 44)
    (asm-byte-is? ,data (- ,end 5) 32)
    (asm-byte-is? ,data (- ,end 4) 37)
    (asm-byte-is? ,data (- ,end 3) 114)
    (asm-byte-is? ,data (- ,end 2) 115)))

(define (deepest-push
  [deepest : i64]
  [count : i64]
  [first : i64]
  [second : i64]) : i64
  (let
    [depth : i64 deepest]
    (when (and (>= count 1) (> first depth)) (set! depth first))
    (if (and (>= count 2) (> second depth))
      second
      depth)))

;; Deepest point BELOW the post-prologue %rsp that `text` reaches through its
;; own tracked stack motion, in bytes, or -1 when the walk cannot bound it.
;; Mirrors the rsp-rebase audit line for line: a label restores tracking and
;; resets the running delta (dip windows are straight-line), `pushq` costs 8,
;; `popq` gives 8 back, `subq $imm, %rsp` / `addq $imm, %rsp` move it by imm,
;; and any OTHER write to %rsp (an epilogue `leaq slot, %rsp`, `movq %rbp,%rsp`)
;; or a `leave` ends tracking until the next label -- an epilogue shape, where
;; no slot is live any more and a write below %rsp can hurt nothing. A `pushq`
;; taken while untracked is not boundable and refuses the red zone outright, as
;; does a delta that would go negative outside an epilogue.
;;
;; ABT-1: a dip taken ONLY on a never-returning path is not a dip this guard has
;; to pay for. The located runtime-abort tails (`tl_oob_abort_at`,
;; `tl_div_abort_at`, `tl_shift_abort_at`) save their two operands with `pushq`
;; before loading the descriptor pointer, and those pushes land exactly where a
;; red-zone body's local slots live -- but the path they are on ends in a call
;; that never returns to this function's own code, so no later read of a local
;; slot can observe the clobber. The pushed words themselves are read back only
;; by the tail's own two `popq`s, and the operands the pushes READ are safe by
;; construction: the first push happens while %rsp is still the body's own, and
;; the second one's operand is never memory (the bounds tail's index is a
;; register or an imm32, the shift tail's width is an immediate, and the div
;; tail's saves are registers, normalized through %r11 when narrow). Charging
;; the guard for them costs a body whose frame sits near the 128-byte limit its
;; red zone -- a real prologue and epilogue on every call -- to arm a
;; diagnostic on a path that cannot come back.
;;
;; So a push (or an `%rsp`-lowering `subq`) does not commit its depth at once:
;; it enters a two-slot pending window, and the third one displaces the oldest
;; into `deepest`. The `# tl_abort_operand_stage` that only a located abort
;; tail emits HOLDS the window's entries -- its own two pushes, and never more,
;; since nothing else is enqueued between them and it -- and the noreturn abort
;; call that follows DISCARDS them, which is the continuation that proves the
;; path never returns. Anything else -- a label, another push, the end of the
;; text -- commits the held entries instead, so a shape that is not an abort
;; tail is still counted in full. Every other dip (a c-ABI window, a phi
;; cycle-break push, a real `subq`) reaches `deepest` exactly as before.
(define (compiler-backend-text-max-rsp-dip [text : (& text str)]) : i64
  (let
    [n : i64 (string.string-length text)]
    [data : (Ptr u8)
      (unsafe
        (string-data text))]
    [i : i64 0]
    [delta : i64 0]
    [valid : bool true]
    [deepest : i64 0]
    [ok : bool true]
    ;; The pending window and the entries an abort-site marker is holding.
    [pend-count : i64 0]
    [pend0 : i64 0]
    [pend1 : i64 0]
    [held-count : i64 0]
    [held0 : i64 0]
    [held1 : i64 0]
    (while (and ok (< i n))
      (let
        [end : i64
          (be_operand.compiler-backend-peephole-scan-byte-range data i n 10)]
        [m : i64 (be_operand.compiler-backend-cold-line-first data i end)]
        (unless
          (>= m end)
          (if (asm-byte-is? data (- end 1) 58)
            (begin
              ;; A label ends the straight-line window: nothing after it can
              ;; be the continuation an abort tail's pushes were held for.
              (set! deepest (deepest-push deepest held-count held0 held1))
              (set! held-count 0)
              (set! deepest (deepest-push deepest pend-count pend0 pend1))
              (set! pend-count 0)
              (set! delta 0)
              (set! valid true))
            (let
              [tok : i64
                (- (be_operand.compiler-backend-cold-token-end data m end) m)]
              [te : i64 (+ m tok)]
              [kind : i64
                (be_operand.compiler-backend-control-mnemonic-kind data m tok)]
              [rsp-dst? : bool (rsp-destination? data i end)]
              (cond
                ;; The located abort tail's staging marker: hold the two
                ;; pushes in front of it until the continuation says whether
                ;; the path returns. Only reachable while something is
                ;; pending, so an ordinary line pays one integer compare.
                [(and
                  (> pend-count 0)
                  (<= (+ m 24) end)
                  (asm-eq? data m (+ m 24) "# tl_abort_operand_stage"))
                  (set! deepest (deepest-push deepest held-count held0 held1))
                  (set! held-count 0)
                  (set! held0 pend0)
                  (set! held1 pend1)
                  (set! held-count pend-count)
                  (set! pend-count 0)]
                ;; ...and the noreturn abort call is that continuation: the
                ;; held dip is on a path that never comes back, so no local
                ;; slot it reached can be read again.
                [(and
                    (> held-count 0)
                    (be_operand.compiler-backend-peephole-line-noreturn-abort?
                      data
                      m
                      end))
                  (set! held-count 0)]
                [(= kind be_operand.compiler-backend-control-mnemonic-push)
                  (if valid
                    (begin
                      (+= delta 8)
                      (set!
                        deepest
                        (deepest-push deepest held-count held0 held1))
                      (set! held-count 0)
                      (if (>= pend-count 2)
                        (begin
                          (when (> pend0 deepest) (set! deepest pend0))
                          (set! pend0 pend1)
                          (set! pend1 delta))
                        (if (= pend-count 1)
                          (begin
                            (set! pend1 delta)
                            (set! pend-count 2))
                          (begin
                            (set! pend0 delta)
                            (set! pend-count 1)))))
                    (set! ok false))]
                [(= kind be_operand.compiler-backend-control-mnemonic-pop)
                  (when valid (-= delta 8) (when (< delta 0) (set! ok false)))]
                [(= kind be_operand.compiler-backend-control-mnemonic-leave)
                  (set! valid false)]
                [rsp-dst?
                  (if (and
                    valid
                    (= kind be_operand.compiler-backend-control-mnemonic-subq)
                    (< (+ te 1) end)
                    (asm-byte-is? data (+ te 1) 36))
                    (begin
                      (+=
                        delta
                        (compiler-backend-rsp-rebase-parse-int
                          data
                          (+ te 2)
                          (- end 6)))
                      (set!
                        deepest
                        (deepest-push deepest held-count held0 held1))
                      (set! held-count 0)
                      (if (>= pend-count 2)
                        (begin
                          (when (> pend0 deepest) (set! deepest pend0))
                          (set! pend0 pend1)
                          (set! pend1 delta))
                        (if (= pend-count 1)
                          (begin
                            (set! pend1 delta)
                            (set! pend-count 2))
                          (begin
                            (set! pend0 delta)
                            (set! pend-count 1)))))
                    (if (and
                      valid
                      (= kind be_operand.compiler-backend-control-mnemonic-addq)
                      (< (+ te 1) end)
                      (asm-byte-is? data (+ te 1) 36))
                      (begin
                        (-=
                          delta
                          (compiler-backend-rsp-rebase-parse-int
                            data
                            (+ te 2)
                            (- end 6)))
                        (when (< delta 0) (set! ok false)))
                      (set! valid false)))]
                [else unit]))))
        (set!
          i
          (if (< end n)
            (+ end 1)
            end))))
    ;; The text ran out before any continuation: count everything still owed.
    (set! deepest (deepest-push deepest held-count held0 held1))
    (set! held-count 0)
    (set! deepest (deepest-push deepest pend-count pend0 pend1))
    (set! pend-count 0)
    (if ok
      deepest
      -1)))

;; Return the required red-zone guard, or -1 when a real frame is needed.
(define (compiler-backend-red-zone-guard-for
  [backend-state : be_state.CompilerBackendState]
  [text : (& text str)]
  [fpo-attempt : bool]
  [frame : i64]
  [outgoing : i64]
  [shrinkwrap-active? : bool]) : i64
  (let
    [function-state : be_state.CompilerBackendFunctionState
      (be_state.compiler-backend-state-function-state backend-state)]
    [eligible : bool
      (and
        fpo-attempt
        (be_state.compiler-backend-state-emission-target-policy backend-state).red-zone
        (not (be_state.compiler-backend-current-fn-win64? backend-state))
        (not shrinkwrap-active?)
        (> frame 0)
        (<= frame compiler-backend-red-zone-limit)
        (= outgoing 0)
        (not
          (be_state.compiler-backend-function-state-bool?
            function-state
            be_state.compiler-backend-function-bool-call-align-needed)))]
    [dip : i64
      (if eligible
        (compiler-backend-text-max-rsp-dip text)
        -1)]
    [guard : i64
      (if (< dip 0)
        -1
        (be_operand.compiler-backend-round-up-16 dip))]
    (if (and
      eligible
      (>= guard 0)
      (<= (+ guard frame) compiler-backend-red-zone-limit))
      guard
      -1)))

;; Always writes both facts, so an abandoned attempt cannot leave stale frame
;; state for the prologue, rebase or dead-frame-store sweep.
(define (compiler-backend-red-zone-decide!
  [backend-state : be_state.CompilerBackendState]
  [text : (& text str)]
  [fpo-attempt : bool]
  [frame : i64]
  [outgoing : i64]
  [shrinkwrap-active? : bool]) : unit
  (let
    [function-state : be_state.CompilerBackendFunctionState
      (be_state.compiler-backend-state-function-state backend-state)]
    [guard : i64
      (if (> frame 0)
        (compiler-backend-red-zone-guard-for
          backend-state
          text
          fpo-attempt
          frame
          outgoing
          shrinkwrap-active?)
        -1)]
    [accept : bool (and (> frame 0) (>= guard 0))]
    (be_state.compiler-backend-function-state-set-bool!
      function-state
      be_state.compiler-backend-function-bool-red-zone
      accept)
    (be_state.compiler-backend-function-state-set-i64!
      function-state
      be_state.compiler-backend-function-i64-red-zone-guard
      (if accept
        guard
        0))))

;; The two biases the rsp-rebase pass rewrites frame references with, shared
;; with the dead-frame-store sweep so both describe the SAME layout.
;;
;; `bias-pos` is the distance from the final %rsp up to the VIRTUAL %rbp the
;; positive (incoming stack argument, tail-call stack-arg store) offsets were
;; spelled against: `8n + S - 8`, the whole prologue displacement minus the
;; omitted `pushq %rbp`. `bias-neg` is the distance up to the LOCAL slot
;; region's anchor, which is not the same word: under pushes the locals sit
;; directly below the pushed CSRs (anchor `S`), without pushes they sit below
;; the omitted saved-rbp word (anchor `frame` = `S - 8`), and under the red zone
;; (`S = 0`) they are pushed a further `guard` bytes BELOW %rsp so a transient
;; push cannot land on a live slot.
;;
;; Both take the pass's own `fpo` flag: the stage-1 keep-rbp fallback re-runs
;; the SAME text with fpo=false after a failed audit, and there the prologue is
;; the ordinary `pushq %rbp; movq %rsp,%rbp; subq $frame` -- no pushes, no red
;; zone, bias `frame` in both directions.
(define (compiler-backend-frame-bias-neg
  [backend-state : be_state.CompilerBackendState]
  [fpo : bool]
  [frame : i64]
  [push-count : i64]) : i64
  (if (and fpo (be_operand.compiler-backend-red-zone? backend-state))
    (- 0 (compiler-backend-red-zone-guard backend-state))
    (if (and fpo (> push-count 0))
      (be_operand.compiler-backend-rsp-rebase-push-sub
        backend-state
        frame
        push-count)
      frame)))

(define (compiler-backend-frame-bias-pos
  [backend-state : be_state.CompilerBackendState]
  [fpo : bool]
  [frame : i64]
  [push-count : i64]) : i64
  ;; Under FPO there is no `pushq %rbp`, so total prologue %rsp motion is
  ;; `push-sub + 8*push-count` across all shapes (pushed CSRs, red zone,
  ;; zero-frame bare/no-call leaves where push-sub == 0 -> bias -8, and
  ;; ordinary no-push frames where push-sub == frame + 8 -> bias frame).
  (if fpo
    (-
      (+
        (be_operand.compiler-backend-rsp-rebase-push-sub
          backend-state
          frame
          push-count)
        (* push-count 8))
      8)
    frame))

;; The prologue subq constant S under n pushes: frame + pad where pad keeps
;; the total displacement (8n + S) % 16 == 8 (frame is a 16-multiple), i.e.
;; the same call alignment as the no-push `subq $(frame+8)`.
;;
;; The pad is bought for ONE purpose: a call in this body must see
;; %rsp % 16 == 0. A function that makes no RETURNING call
;; (compiler-backend-function-bool-call-align-needed, set from the final text
;; just before the rebase) has nothing to align for, so the pad is dead weight
;; and the whole stack adjustment disappears with it.
;;
;; Dropping it is gated on `frame == 0`, and that guard is load-bearing, not
;; conservatism: every frame reference is rebased off `%rsp` with a bias derived
;; from this same S. With frame > 0 the negative (local slot) bias is `S - 8n`
;; in push mode and `S - 8` without pushes, so shortening S by 8 would move
;; every slot. With frame == 0 there is no negative reference left to move --
;; the slot region is dead (or, in push mode, holds only callee-save slots the
;; rebase deletes) -- and the positive (incoming stack argument) bias
;; `S + 8n - 8` is computed from S and therefore follows it exactly.
;; ---------------------------------------------------------------------------
;; RG-1 fix B: a callee-saved register the BODY never names.
;;
;; The prologue saves exactly the callee-saved registers the allocator plan
;; homes a value in (compiler-backend-callee-needs-save?). That set is a
;; property of the PLAN, and emission can leave it behind: a value can lose its
;; last materialized reference between the plan and the text -- its defining
;; copy becomes a self-move inside a coalesce class and the peephole drops it,
;; its use folds into a memory operand, a rewrite remaps the region that
;; mentioned it. The register is then pushed in the prologue and popped in the
;; epilogue with nothing in between: two instructions per CALL of the function,
;; paid on the hot path for nothing.
;;
;; The question "does an instruction of this function name %r13" can only be
;; answered on the final text, and the rsp-rebase pass is where that text is
;; walked line by line WITH the save/restore lines already classified
;; (compiler-backend-rsp-rebase-csr-classify). So the mask is collected there,
;; and the trim is applied by re-running that same pass with a smaller push
;; set: the classification set stays the full one, so every save/restore movq
;; is still deleted, and the pushes and pops the pass synthesizes come from the
;; trimmed set. The frame adjustment follows automatically --
;; compiler-backend-rsp-rebase-push-sub derives the `subq` from the push count
;; and its parity, so a function that loses a push gains the 8-byte pad that
;; keeps `%rsp % 16 == 8` at every call, and the Windows `.seh_pushreg`
;; program is generated from the same trimmed array as the pushes.
;;
;; A trimmed run that fails the audit falls back to the untrimmed text, so the
;; trim can never cost a function its FPO frame.
;; The callee-saved register named at `pos` (which must be the '%' of a
;; register spelling), or `compiler_abi.compiler-reg-id-invalid`.
;;
;; `%rbp` immediately after '(' is a FRAME BASE, not a value reference: at this
;; seam every local is still spelled `-K(%rbp)` and the pass rewrites it to
;; %rsp, so counting it would report %rbp used by every framed function. The
;; converse -- a value homed in %rbp and dereferenced as `(%rbp)` -- cannot
;; occur, because this pass rewrites every `(%rbp)` as a frame reference and a
;; body that contained one would already be mis-rebased.
;;
;; EVERY width counts. A register named only through a narrow spelling --
;; `%ebx` for an i32 compare, `%bpl` for a bool store, `%r12d` for a widened
;; load -- is used exactly as much as one named through `%rbx`, and reading
;; only the 64-bit spellings makes the body look empty and trims a save the
;; function needs, clobbering the caller's register.
(define (compiler-backend-csr-spelling-reg
  [data : (Ptr u8)]
  [pos : i64]
  [prev : i64]
  [end : i64]) : i64
  (if (> (+ pos 2) end)
    compiler_abi.compiler-reg-id-invalid
    (let
      [b1 : i64 (asm-byte data (+ pos 1))]
      [b2 : i64 (asm-byte data (+ pos 2))]
      [b3 : i64
        (if (> (+ pos 3) end)
          0
          (asm-byte data (+ pos 3)))]
      (cond
        [(and (= b1 114) (= b2 49))
          (cond
            [(= b3 50) compiler_abi.compiler-reg-id-r12]
            [(= b3 51) compiler_abi.compiler-reg-id-r13]
            [(= b3 52) compiler_abi.compiler-reg-id-r14]
            [(= b3 53) compiler_abi.compiler-reg-id-r15]
            [else compiler_abi.compiler-reg-id-invalid])]
        [(or (= b1 114) (= b1 101))
          (cond
            [(and (= b2 98) (= b3 112))
              ;; Only the 64-bit spelling immediately after '(' names the frame base.
              (if (and (= b1 114) (= prev 40))
                compiler_abi.compiler-reg-id-invalid
                compiler_abi.compiler-reg-id-rbp)]
            [else
              (let
                [reg : i64 (legacy-gp-pair b2 b3)]
                (cond
                  [(= reg 3) compiler_abi.compiler-reg-id-rbx]
                  [(= reg 4) compiler_abi.compiler-reg-id-rsi]
                  [(= reg 5) compiler_abi.compiler-reg-id-rdi]
                  [else compiler_abi.compiler-reg-id-invalid]))])]
        [(and (= b1 98) (or (= b2 120) (= b2 108) (= b2 104)))
          compiler_abi.compiler-reg-id-rbx]
        [(and (= b1 98) (= b2 112)) compiler_abi.compiler-reg-id-rbp]
        [(and (= b1 115) (= b2 105)) compiler_abi.compiler-reg-id-rsi]
        [(and (= b1 100) (= b2 105)) compiler_abi.compiler-reg-id-rdi]
        [else compiler_abi.compiler-reg-id-invalid]))))

(define (compiler-backend-csr-line-mask
  [data : (Ptr u8)]
  [from : i64]
  [to : i64]
  [mask : i64]) : i64
  (let
    [out : i64 mask]
    (for [i (iterator.range from to)]
      (when
        (asm-byte-is? data i 37)
        (let
          [reg : i64
            (compiler-backend-csr-spelling-reg
              data
              i
              (if (> i from)
                (asm-byte data (- i 1))
                0)
              to)]
          (unless
            (= reg compiler_abi.compiler-reg-id-invalid)
            (set!
              out
              (bit-or out (be_operand.compiler-backend-plan-reg-id-bit reg)))))))
    out))

;; True iff [from, to) names %rbp / %ebp / %bp / %bpl as a value (including
;; spaced `( %rbp)` pool dereferences), ignoring `K(%rbp)` frame references.
(define (compiler-backend-line-uses-rbp-nonframe?
  [data : (Ptr u8)]
  [from : i64]
  [to : i64]) : bool
  (let
    [pos : i64 from]
    [used : bool false]
    (while (and (not used) (< pos to))
      (let
        [at : i64
          (be_operand.compiler-backend-peephole-scan-byte-range data pos to 37)]
        (if (>= at to)
          (set! pos to)
          (begin
            (when
              (=
                (compiler-backend-csr-spelling-reg
                  data
                  at
                  (if (> at from)
                    (asm-byte data (- at 1))
                    0)
                  to)
                compiler_abi.compiler-reg-id-rbp)
              (set! used true))
            (set! pos (+ at 1))))))
    used))

;; A copy of `push-regs` with every entry the body never names cleared. The
;; entries are register SPELLINGS in callee-save slot order, so the copy keeps
;; the slot indexing the pop run and the SEH program read.
(define (compiler-backend-csr-trimmed-push-regs
  [push-regs : (& push-regs (__tl_dyn-array String))]
  [ref-mask : i64]
  [backend-state : be_state.CompilerBackendState]) : (__tl_dyn-array String)
  (let
    [out : (__tl_dyn-array String) (compiler-backend-rsp-rebase-make-push-regs)]
    [idx : i64 0]
    (while (< idx (array-length out))
      (let
        [name : (& push-regs str) (& (array-ref push-regs idx))]
        [reg-id : i64
          (be_operand.compiler-backend-trace-csr-name-at backend-state idx)]
        (set!
          (array-ref out idx)
          (if (string.eq name "")
            ""
            (if (not
              (has-bits?
                ref-mask
                (be_operand.compiler-backend-plan-reg-id-bit reg-id)))
              ""
              (string.copy name)))))
      (+= idx 1))
    out))

(define (compiler-backend-csr-drop-mask
  [push-regs : (& p (__tl_dyn-array String))]
  [save-regs : (& s (__tl_dyn-array String))]
  [backend-state : be_state.CompilerBackendState]) : i64
  (let
    [out : i64 0]
    (for [idx (iterator.range 0 (array-length save-regs))]
      (when
        (and
          (not (string.eq (& (array-ref save-regs idx)) ""))
          (or
            (>= idx (array-length push-regs))
            (string.eq (& (array-ref push-regs idx)) "")))
        (set!
          out
          (bit-or
            out
            (be_operand.compiler-backend-plan-reg-id-bit
              (be_operand.compiler-backend-trace-csr-name-at backend-state idx))))))
    out))

(define (compiler-backend-csr-push-reg-mask
  [push-regs : (& p (__tl_dyn-array String))]
  [backend-state : be_state.CompilerBackendState]) : i64
  (let
    [out : i64 0]
    (for [idx (iterator.range 0 (array-length push-regs))]
      (unless
        (string.eq (& (array-ref push-regs idx)) "")
        (set!
          out
          (bit-or
            out
            (be_operand.compiler-backend-plan-reg-id-bit
              (be_operand.compiler-backend-trace-csr-name-at backend-state idx))))))
    out))

;; The popq run restoring the pushed CSRs: highest slot idx first (lowest
;; address = last pushed), matching the existing pop-run epilogue order.
;; Lines joined by newlines with NO trailing newline (append-line adds it).
(define (compiler-backend-rsp-rebase-pop-run
  [push-regs : (& p (__tl_dyn-array String))]) : String
  (let
    [idx : i64 (- (array-length push-regs) 1)]
    [acc : String ""]
    (while (>= idx 0)
      (unless
        (string.eq (& (array-ref push-regs idx)) "")
        (set!
          acc
          (str_cat.str-cat
            acc
            (if (string.eq acc "")
              ""
              "\n")
            "    popq "
            (string.copy (& (array-ref push-regs idx)))
            "")))
      (-= idx 1))
    acc))

;; Classify a line whose first frame ref hits a SAVED callee-save slot
;; (push mode only). Returns:
;;   0 = not a saved-CSR-slot line (normal handling)
;;   1 = CSR save/restore movq (delete)
;;   2 = pop-run entry `leaq CSRSLOT(%rbp), %rsp`
;;   3 = malformed saved-CSR-slot reference (fail the audit)
(define (compiler-backend-rsp-rebase-csr-classify
  [data : (Ptr u8)]
  [line-start : i64]
  [p : i64]
  [te : i64]
  [end : i64]
  [mnemonic-kind : i64]
  [push-regs : (& p (__tl_dyn-array String))]
  [slot-vars : i64]) : i64
  (if (or (< p 0) (>= (+ p 5) end) (not (asm-byte-is? data (+ p 5) 41)))
    0
    (let
      [ks : i64 (compiler-backend-rsp-rebase-int-start data line-start p)]
      (if (< ks 0)
        0
        (let
          [k : i64 (compiler-backend-rsp-rebase-parse-int data ks p)]
          (if (>= k 0)
            0
            (let
              [unit-idx : i64 (/ (- 0 k) 8)]
              (if (!= (* unit-idx 8) (- 0 k))
                0
                (let
                  [idx : i64 (- unit-idx (+ slot-vars 1))]
                  (if (or (< idx 0) (>= idx (array-length push-regs)))
                    0
                    (let
                      [reg : (& p str) (& (array-ref push-regs idx))]
                      (if (string.eq reg "")
                        0
                        (cond
                          [(=
                              mnemonic-kind
                              be_operand.compiler-backend-control-mnemonic-movq)
                            ;; restore: movq -K(%rbp), %rXX
                            (if (and
                              (= ks (+ te 1))
                              (= (+ p 12) end)
                              (asm-byte-is? data (+ p 6) 44)
                              (asm-byte-is? data (+ p 7) 32)
                              (asm-eq? data (+ p 8) (+ p 12) reg))
                              1
                              ;; save: movq %rXX, -K(%rbp)
                              (if (and
                                (= (+ p 6) end)
                                (asm-eq? data (+ te 1) (+ te 5) reg)
                                (asm-byte-is? data (+ te 5) 44)
                                (asm-byte-is? data (+ te 6) 32)
                                (= ks (+ te 7)))
                                1
                                3))]
                          [(=
                              mnemonic-kind
                              be_operand.compiler-backend-control-mnemonic-leaq)
                            ;; pop-run entry: leaq -K(%rbp), %rsp
                            (if (and
                              (= ks (+ te 1))
                              (= (+ p 12) end)
                              (asm-byte-is? data (+ p 6) 44)
                              (asm-byte-is? data (+ p 7) 32)
                              (asm-eq? data (+ p 8) (+ p 12) "%rsp"))
                              2
                              3)]
                          [else 3])))))))))))))

;; Rewrite one function's POST-PROLOGUE text to rsp-relative frame addressing
;; (`X(%rbp)` -> `(frame+delta+X)(%rsp)`); returns the ORIGINAL text when the
;; rsp-constancy audit fails (the function keeps rbp addressing).
;;
;; With `fpo = true` the function is emitted frame-pointer-free. A no-CSR
;; prologue uses `subq $(frame+8), %rsp`; a CSR plan uses push saves plus an
;; aligned sub-allocation. Win64 describes those operations with SEH unwind
;; codes. Differences from the stage-1 (behavior-neutral) mode:
;;   * POSITIVE rbp offsets (incoming stack args 16+8k(%rbp), tail-call final
;;     stack-arg stores) are rebased with the SAME formula -- the virtual rbp
;;     sits at rsp+frame post-prologue in both worlds.
;;   * `leave` becomes `addq $(frame+8+delta), %rsp` (there is no rbp frame to
;;     reset from). Requires a tracked rsp (valid); delta is normally 0.
;;   * the pop-restore epilogue `leaq slot,%rsp; popq CSR...` is TRACKED instead
;;     of ending validity: the leaq operand was just rebased on the same line
;;     (exactly one frame ref), so the new rsp is known (delta goes negative --
;;     the "epilogue tail"); the pops keep decrementing delta and the final
;;     `leave` rewrite folds the remainder. Negative delta stays a hard audit
;;     failure outside this recognized shape.
;;   * any OTHER rsp write (`movq %rbp,%rsp`, untracked leaq) FAILS the audit
;;     (stage 1 merely ended validity) -- without a frame pointer there is no
;;     way to re-establish rsp.
;; On audit failure the caller either re-runs in stage-1 mode (plan has no %rbp
;; home -> keep-rbp, byte-identical) or DEMOTES (re-plans the function without
;; %rbp in the pool and re-emits).
;;
;; #rbp-base invariant: in fpo mode every "(%rbp" occurrence is a frame
;; reference. Emitters structurally distinguish %rbp pool VALUES with a
;; spaced spelling `( %rbp)` where possible and otherwise stage through
;; a scratch (see address-base-filter); bare `%rbp` register operands also
;; contain no "(%rbp".
;; GAP1: 3-arg spelling for the stage-1 / adapter / fallback call sites (no
;; push mode).
(define (compiler-backend-rsp-rebase
  [text : String]
  [frame : i64]
  [fpo : bool]
  [backend-state : be_state.CompilerBackendState]) : String
  (compiler-backend-rsp-rebase-full
    text
    frame
    fpo
    (unsafe
      (ptr-read (ptr-addr-of compiler-backend-rsp-rebase-no-push)))
    0
    0
    backend-state))

(define (compiler-backend-rsp-rebase-full-result
  [text : String]
  [frame : i64]
  [fpo : bool]
  [push-regs : (__tl_dyn-array String)]
  [push-count : i64]
  [slot-vars : i64]
  [backend-state : be_state.CompilerBackendState]) : CompilerBackendRspRebaseResult
  (compiler-backend-rsp-rebase-full-result-squeezed
    text
    frame
    fpo
    push-regs
    push-count
    slot-vars
    0
    backend-state))

;; The ordinary push-mode rebase with an optional callee-save band squeeze
;; (see compiler-backend-rsp-rebase-full-result-with-saves-anchored).
(define (compiler-backend-rsp-rebase-full-result-squeezed
  [text : String]
  [frame : i64]
  [fpo : bool]
  [push-regs : (__tl_dyn-array String)]
  [push-count : i64]
  [slot-vars : i64]
  [squeeze : i64]
  [backend-state : be_state.CompilerBackendState]) : CompilerBackendRspRebaseResult
  (let
    [res : CompilerBackendRspRebaseAnchoredResult
      (compiler-backend-rsp-rebase-full-result-with-saves-anchored
        (& text)
        frame
        fpo
        (& push-regs)
        push-count
        (& push-regs)
        push-count
        slot-vars
        squeeze
        -2
        backend-state)]
    (CompilerBackendRspRebaseResult
      (if res.ok
        res.text
        text)
      res.ok
      res.csr-ref-mask)))

;; Copy the kept source bytes [start, end) of the rebase input to `out`.
(define (compiler-backend-rsp-rebase-copy-run!
  [out : (&mut out be_state.CompilerBackendAsmBuf)]
  [data : (Ptr u8)]
  [start : i64]
  [end : i64]) : unit
  (when
    (> end start)
    (let
      [off : i64 out.len]
      [count : i64 (- end start)]
      [need : i64 (+ off count)]
      (when
        (> need out.cap)
        (be_state.compiler-backend-asm-buf-reserve! out need))
      (unsafe
        (string.str-copy-bytes-into (ptr-offset data start) out.data off count))
      (set! out.len need))))

;; Start of the line after the one ending at `end` in a text of `n` bytes.
(define (compiler-backend-rsp-rebase-next-line [end : i64] [n : i64]) : i64
  (if (< end n)
    (+ end 1)
    end))

;; `NOFF(%rsp)`, the rewritten spelling of one frame reference (cold path).
(define (compiler-backend-rsp-rebase-rsp-ref!
  [out : (&mut out be_state.CompilerBackendAsmBuf)]
  [noff : i64]) : unit
  (be_state.compiler-backend-asm-append-decimal! out noff)
  (be_state.compiler-backend-asm-append out "(%rsp)"))

;; `NOFF(%rbp)`, the rewritten spelling of one frame reference when anchored
;; to a fixed `%rbp = %rsp + anchor`. Explicit `0(%rbp)` keeps every slot
;; reference uniform and assembles identically to `(%rbp)`.
(define (compiler-backend-rsp-rebase-rbp-ref!
  [out : (&mut out be_state.CompilerBackendAsmBuf)]
  [noff : i64]) : unit
  (be_state.compiler-backend-asm-append-decimal! out noff)
  (be_state.compiler-backend-asm-append out "(%rbp)"))

;; Copy `push-regs` and reserve slot 5 (`%rbp`) for a fixed frame anchor.
(define (compiler-backend-rsp-rebase-with-rbp-push
  [push-regs : (& p (__tl_dyn-array String))]) : (__tl_dyn-array String)
  (let
    [out : (__tl_dyn-array String) (compiler-backend-rsp-rebase-make-push-regs)]
    (for [idx (iterator.range 0 (array-length out))]
      (set!
        (array-ref out idx)
        (if (= idx 5)
          "%rbp"
          (string.copy (& (array-ref push-regs idx))))))
    out))

(define (compiler-backend-rsp-rebase-sub-bytes [amount : i64]) : i64
  (cond [(<= amount 0) 0] [(< amount 128) 4] [else 7]))

;; Choose the most profitable fixed `%rbp = %rsp + anchor` offset in
;; `{0, 112, 128, 240}` (all 16-byte multiples <= 240, valid for Win64
;; `UWOP_SET_FPREG`), or -1 when no anchor clears `min-savings` net bytes.
(define (compiler-backend-rsp-rebase-anchor-choose
  [plan : (& p CompilerBackendRbpAnchorPlan)]
  [backend-state : be_state.CompilerBackendState]
  [frame : i64]
  [push-count : i64]
  [min-savings : i64]) : i64
  (if (or plan.rbp-used (<= frame 0))
    -1
    (let
      [old-sub : i64
        (be_operand.compiler-backend-rsp-rebase-push-sub
          backend-state
          frame
          push-count)]
      [new-sub : i64
        (be_operand.compiler-backend-rsp-rebase-push-sub
          backend-state
          frame
          (+ push-count 1))]
      [sub-delta : i64
        (-
          (compiler-backend-rsp-rebase-sub-bytes new-sub)
          (compiler-backend-rsp-rebase-sub-bytes old-sub))]
      ;; pushq %rbp (1 B) + epilogues * popq %rbp (1 B) + sub/add immediate
      ;; width delta on prologue and every epilogue.
      [base-overhead : i64
        (+ 1 (+ plan.epilogues (* (+ 1 plan.epilogues) sub-delta)))]
      [best-anchor : i64 -1]
      [best-net : i64 (- min-savings 1)]
      [net0 : i64 (- plan.save0 (+ base-overhead 3))]
      [net112 : i64 (- plan.save112 (+ base-overhead 5))]
      [net128 : i64 (- plan.save128 (+ base-overhead 8))]
      [net240 : i64 (- plan.save240 (+ base-overhead 8))]
      (when (> net0 best-net) (set! best-net net0) (set! best-anchor 0))
      (when
        (and (>= new-sub 112) (> net112 best-net))
        (set! best-net net112)
        (set! best-anchor 112))
      (when
        (and (>= new-sub 128) (> net128 best-net))
        (set! best-net net128)
        (set! best-anchor 128))
      (when
        (and (>= new-sub 240) (> net240 best-net))
        (set! best-net net240)
        (set! best-anchor 240))
      best-anchor)))

;; `    addq $AMOUNT, %rsp`, newline-terminated when `newline`.
(define (compiler-backend-rsp-rebase-addq-line!
  [out : (&mut out be_state.CompilerBackendAsmBuf)]
  [amount : i64]
  [newline : bool]) : unit
  (be_state.compiler-backend-asm-append out "    addq $")
  (be_state.compiler-backend-asm-append-decimal! out amount)
  (be_state.compiler-backend-asm-append
    out
    (if newline
      ", %rsp\n"
      ", %rsp")))

(defstruct RspRebaseCfg
  (data (Ptr u8))
  (n i64)
  (fpo bool)
  (pm bool)
  (rz bool)
  (seh-fpo bool)
  (anchored? bool)
  (score-anchor? bool)
  (rbp-anchor i64)
  (sub-s i64)
  (disp i64)
  (bias-neg i64)
  (bias-pos i64)
  (score-bias-neg i64)
  (score-bias-pos i64)
  (noff-floor i64)
  (band-lo i64)
  (squeeze i64)
  (slot-vars i64)
  (csr-hi i64)
  (push-mask i64)
  (drop-mask i64))

(defstruct RspRebaseSlowState
  (run i64)
  (delta i64)
  (valid bool)
  (ok bool)
  (tail bool)
  (csr-mask i64)
  (rbp-used? bool)
  (epilogue-count i64)
  (save0 i64)
  (save112 i64)
  (save128 i64)
  (save240 i64))

(define peephole-digits2 : String
  "00010203040506070809101112131415161718192021222324252627282930313233343536373839404142434445464748495051525354555657585960616263646566676869707172737475767778798081828384858687888990919293949596979899")

;; Fast 6-reg-arg pure-leaf rewriter for a single `K(%rbp)` ref at `p` -> `N(%rsp)`.
(define (compiler-backend-rsp-rebase-fast-ref!
  [cfg : (& RspRebaseCfg)]
  [out : (&mut o be_state.CompilerBackendAsmBuf)]
  [run : i64]
  [delta : i64]
  [i : i64]
  [p : i64]) : bool
  (let
    [data : (Ptr u8) cfg.data]
    [lim : i64 (+ i 7)]
    [d0 : i64 (- (asm-byte data (- p 1)) 48)]
    [ks : i64 -1]
    [k : i64 0]
    (when (or (< d0 0) (> d0 9)) (return false))
    (let
      [d1 : i64 (- (asm-byte data (- p 2)) 48)]
      (cond
        [(and (= d1 -3) (> (- p 2) lim) (asm-byte-is? data (- p 3) 32))
          (set! ks (- p 2))
          (set! k (- 0 d0))]
        [(and
          (>= d1 0)
          (<= d1 9)
          (> (- p 3) lim)
          (asm-byte-is? data (- p 3) 45)
          (asm-byte-is? data (- p 4) 32))
          (set! ks (- p 3))
          (set! k (- 0 (+ (* d1 10) d0)))]
        [(and
          (>= d1 0)
          (<= d1 9)
          (> (- p 4) lim)
          (asm-byte-is? data (- p 4) 45)
          (asm-byte-is? data (- p 5) 32)
          (let
            [d2 : i64 (- (asm-byte data (- p 3)) 48)]
            (and (>= d2 0) (<= d2 9))))
          (set! ks (- p 4))
          (set!
            k
            (- 0 (+ (* (- (asm-byte data (- p 3)) 48) 100) (+ (* d1 10) d0))))]
        [else
          (let
            [digits : i64 (- p 1)]
            [mag : i64 d0]
            [scale : i64 10]
            [more? : bool true]
            (while (and more? (> digits lim))
              (let
                [db : i64 (- (asm-byte data (- digits 1)) 48)]
                (if (and (>= db 0) (<= db 9))
                  (begin
                    (-= digits 1)
                    (+= mag (* scale db))
                    (set! scale (* scale 10)))
                  (set! more? false))))
            (let
              [neg? : bool
                (and (> digits lim) (asm-byte-is? data (- digits 1) 45))]
              (set!
                ks
                (if neg?
                  (- digits 1)
                  digits))
              (set!
                k
                (if neg?
                  (- 0 mag)
                  mag))
              (unless (asm-byte-is? data (- ks 1) 32) (return false))))]))
    (unless
      (and (or (not cfg.pm) (> k cfg.csr-hi)) (or (< k 0) cfg.fpo))
      (return false))
    (let
      [band-offset : i64 (- k cfg.band-lo)]
      [adj-k : i64
        (if (< band-offset 0)
          (+ k cfg.squeeze)
          k)]
      [noff : i64
        (+
          (+
            (if (>= k 0)
              cfg.bias-pos
              cfg.bias-neg)
            adj-k)
          delta)]
      [copy-len : i64 (- ks run)]
      [ndigits : i64
        (cond [(< noff 10) 1] [(< noff 100) 2] [(< noff 1000) 3] [else 4])]
      [off : i64 out.len]
      [need : i64 (+ (+ off copy-len) (+ ndigits 6))]
      (when
        (or
          (< noff 0)
          (>= noff 10000)
          (< noff cfg.noff-floor)
          (< (cast band-offset : u64) (cast cfg.squeeze : u64))
          (> need out.cap))
        (return false))
      (let
        [dst : (MutPtr u8) out.data]
        [num-off : i64 (+ off copy-len)]
        [base : i64 (+ num-off ndigits)]
        [ci : i64 0]
        (while (<= (+ ci 8) copy-len)
          (unsafe
            (ptr-write!
              (ptr-cast (ptr-offset dst (+ off ci)) : (MutPtr i64))
              (asm-i64 data (+ run ci))))
          (+= ci 8))
        (while (< ci copy-len)
          (unsafe
            (ptr-write!
              (ptr-offset dst (+ off ci))
              (ptr-read (ptr-offset data (+ run ci)))))
          (+= ci 1))
        (let
          [d2 : (Ptr u8)
            (unsafe
              (string-data peephole-digits2))]
          (cond
            [(= ndigits 1)
              (unsafe
                (ptr-write! (ptr-offset dst num-off) (cast (+ 48 noff) : u8)))]
            [(= ndigits 2)
              (unsafe
                (ptr-write!
                  (ptr-cast (ptr-offset dst num-off) : (MutPtr u16))
                  (asm-u16 d2 (* noff 2))))]
            [else
              (let
                [hi : i64 (shr (* noff 5243) 19)]
                [lo : i64 (- noff (* hi 100))]
                (if (= ndigits 3)
                  (unsafe
                    (ptr-write! (ptr-offset dst num-off) (cast (+ 48 hi) : u8))
                    (ptr-write!
                      (ptr-cast (ptr-offset dst (+ num-off 1)) : (MutPtr u16))
                      (asm-u16 d2 (* lo 2))))
                  (unsafe
                    (ptr-write!
                      (ptr-cast (ptr-offset dst num-off) : (MutPtr u16))
                      (asm-u16 d2 (* hi 2)))
                    (ptr-write!
                      (ptr-cast (ptr-offset dst (+ num-off 2)) : (MutPtr u16))
                      (asm-u16 d2 (* lo 2))))))]))
        (unsafe
          (ptr-write!
            (ptr-cast (ptr-offset dst base) : (MutPtr u32))
            (cast 1936860456 : u32))
          (ptr-write!
            (ptr-cast (ptr-offset dst (+ base 4)) : (MutPtr u16))
            (cast 10608 : u16))))
      (set! out.len need)
      true)))

(define (rsp-rebase-anchor-cost [x : i64]) : i64
  (if (fits-disp8? x)
    2
    5))

;; Cold per-line handler for `rsp-rebase-full-result-with-saves-anchored` (~3%
;; of lines: `leave`, `push`/`pop`, `%rsp` writes, CSR save/restore, `syscall`,
;; anchored `%rbp`, anchor scoring, or uncommon frame-ref shapes). Passing one
;; `(& RspRebaseCfg)` keeps the call to 7 args instead of 28.
(define (compiler-backend-rsp-rebase-slow-line!
  [cfg : (& RspRebaseCfg)]
  [push-regs : (& p (__tl_dyn-array String))]
  [save-regs : (& s (__tl_dyn-array String))]
  [out : (&mut o be_state.CompilerBackendAsmBuf)]
  [st : (&mut RspRebaseSlowState)]
  [i : i64]
  [end : i64]) : unit
  (let
    [data : (Ptr u8) cfg.data]
    [n : i64 cfg.n]
    [nl : bool (< end n)]
    [m : i64 (be_operand.compiler-backend-cold-line-first data i end)]
    (when (>= m end) (return unit))
    (when
      (asm-byte-is? data (- end 1) 58)
      (when (and st.valid (!= st.delta 0)) (set! st.ok false))
      (set! st.delta 0)
      (set! st.valid true)
      (set! st.tail false)
      (return unit))
    (let
      [te : i64 (be_operand.compiler-backend-cold-token-end data m end)]
      [mnemonic-kind : i64
        (be_operand.compiler-backend-control-mnemonic-kind data m (- te m))]
      [push? : bool
        (= mnemonic-kind be_operand.compiler-backend-control-mnemonic-push)]
      [pop? : bool
        (= mnemonic-kind be_operand.compiler-backend-control-mnemonic-pop)]
      [leave? : bool
        (= mnemonic-kind be_operand.compiler-backend-control-mnemonic-leave)]
      [syscall? : bool
        (= mnemonic-kind be_operand.compiler-backend-control-mnemonic-syscall)]
      [rsp-dst? : bool
        (and (asm-byte-is? data (- end 1) 112) (rsp-destination? data i end))]
      [first-p : i64
        (if (< (+ te 1) end)
          (compiler-backend-rsp-rebase-find-rbp data (+ te 1) end)
          -1)]
      [csr-kind : i64
        (if (and
          cfg.pm
          st.valid
          (>= first-p 0)
          (< (+ first-p 5) end)
          (asm-byte-is? data (+ first-p 5) 41))
          (compiler-backend-rsp-rebase-csr-classify
            data
            i
            first-p
            te
            end
            mnemonic-kind
            save-regs
            cfg.slot-vars)
          0)]
      [drop-pop? : bool
        (and
          cfg.pm
          pop?
          st.tail
          (!= cfg.drop-mask 0)
          (has-bits?
            cfg.drop-mask
            (be_operand.compiler-backend-plan-reg-id-bit
              (compiler-backend-csr-spelling-reg data (+ te 1) 0 end))))]
      [last-noff : i64 -1]
      [ref-count : i64 0]
      (when
        (and
          cfg.rz
          (= (- end m) 24)
          (asm-eq? data m end "# tl_abort_operand_stage"))
        (compiler-backend-rsp-rebase-copy-run! out data st.run end)
        (be_state.compiler-backend-asm-append out " rz")
        (set! st.run end))
      (when syscall? (set! st.ok false))
      (when
        (and
          cfg.seh-fpo
          (or push? (and pop? (not st.tail)) (and rsp-dst? (!= csr-kind 2))))
        (set! st.ok false))
      (when
        (and
          cfg.pm
          (= csr-kind 0)
          (not (and pop? st.tail))
          (!= (bit-and st.csr-mask cfg.push-mask) cfg.push-mask))
        (set!
          st.csr-mask
          (compiler-backend-csr-line-mask data i end st.csr-mask)))
      (when
        (and
          cfg.score-anchor?
          (not st.rbp-used?)
          (= csr-kind 0)
          (not (and pop? st.tail))
          (compiler-backend-line-uses-rbp-nonframe? data i end))
        (set! st.rbp-used? true))
      (when
        (or (= csr-kind 1) drop-pop?)
        (compiler-backend-rsp-rebase-copy-run! out data st.run i)
        (set! st.run (compiler-backend-rsp-rebase-next-line end n))
        (return unit))
      (when
        (= csr-kind 2)
        (if st.tail
          (set! st.ok false)
          (begin
            (compiler-backend-rsp-rebase-copy-run! out data st.run i)
            (set! st.run (compiler-backend-rsp-rebase-next-line end n))
            (unless
              (= (+ cfg.sub-s st.delta) 0)
              (compiler-backend-rsp-rebase-addq-line!
                out
                (+ cfg.sub-s st.delta)
                (or nl cfg.anchored?)))
            (when
              cfg.anchored?
              (be_state.compiler-backend-asm-append
                out
                (if nl
                  "    popq %rbp\n"
                  "    popq %rbp")))
            (set! st.tail true)
            (set!
              st.delta
              (-
                (- 0 cfg.sub-s)
                (if cfg.anchored?
                  8
                  0)))))
        (return unit))
      (when (= csr-kind 3) (set! st.ok false) (return unit))
      (when
        (and st.valid pop?)
        (-= st.delta 8)
        (when
          (and (< st.delta 0) (not (and cfg.fpo st.tail)))
          (set! st.ok false)))
      (when
        (and cfg.fpo leave?)
        (+= st.epilogue-count 1)
        (compiler-backend-rsp-rebase-copy-run! out data st.run i)
        (set! st.run (compiler-backend-rsp-rebase-next-line end n))
        (cond
          [(not st.valid) (set! st.ok false)]
          [(and cfg.pm st.tail)
            (unless (= (+ cfg.disp st.delta) 0) (set! st.ok false))]
          [else
            (let
              [amount : i64 (+ cfg.sub-s st.delta)]
              (cond
                [(< amount 0) (set! st.ok false)]
                [cfg.pm
                  (unless
                    (= amount 0)
                    (compiler-backend-rsp-rebase-addq-line! out amount true))
                  (be_state.compiler-backend-asm-append
                    out
                    (compiler-backend-rsp-rebase-pop-run push-regs))
                  (when nl (be_state.compiler-backend-asm-append out "\n"))]
                [cfg.anchored?
                  (unless
                    (= amount 0)
                    (compiler-backend-rsp-rebase-addq-line! out amount true))
                  (be_state.compiler-backend-asm-append
                    out
                    (if nl
                      "    popq %rbp\n"
                      "    popq %rbp"))]
                [(= amount 0) unit]
                [else (compiler-backend-rsp-rebase-addq-line! out amount nl)]))])
        (set! st.valid false)
        (set! st.tail false)
        (return unit))
      (let
        [p : i64 first-p]
        (when
          (>= p 0)
          (if (not st.valid)
            (set! st.ok false)
            (while (and st.ok (>= p 0))
              (if (or (>= (+ p 5) end) (not (asm-byte-is? data (+ p 5) 41)))
                (if (and
                  compiler_regalloc.compiler-reg-rbp-pool-enabled
                  (< (+ p 5) end)
                  (asm-byte-is? data (+ p 5) 44))
                  (set! st.rbp-used? true)
                  (set! st.ok false))
                (let
                  [digits : i64 p]
                  [magnitude : i64 0]
                  [scale : i64 1]
                  (while (and
                    (> digits i)
                    (let
                      [b : i64 (asm-byte data (- digits 1))]
                      (and (>= b 48) (<= b 57))))
                    (-= digits 1)
                    (+= magnitude (* scale (- (asm-byte data digits) 48)))
                    (set! scale (* scale 10)))
                  (let
                    [neg? : bool
                      (and
                        (< digits p)
                        (> digits i)
                        (asm-byte-is? data (- digits 1) 45))]
                    [ks : i64
                      (cond [(= digits p) -1] [neg? (- digits 1)] [else digits])]
                    (if (< ks 0)
                      (set! st.ok false)
                      (let
                        [k : i64
                          (if neg?
                            (- 0 magnitude)
                            magnitude)]
                        (unless
                          (and (>= k 0) (not cfg.fpo))
                          (let
                            [band-offset : i64 (- k cfg.band-lo)]
                            [adj-k : i64
                              (if (< band-offset 0)
                                (+ k cfg.squeeze)
                                k)]
                            [noff-rsp0 : i64
                              (+
                                (if (>= k 0)
                                  cfg.bias-pos
                                  cfg.bias-neg)
                                adj-k)]
                            [noff : i64 (+ noff-rsp0 st.delta)]
                            (cond
                              [(or
                                  (< noff cfg.noff-floor)
                                  (and
                                    cfg.anchored?
                                    (< noff-rsp0 cfg.noff-floor))
                                  (<
                                    (cast band-offset : u64)
                                    (cast cfg.squeeze : u64)))
                                (set! st.ok false)]
                              [else
                                (when
                                  (and cfg.score-anchor? (not st.rbp-used?))
                                  (let
                                    [old-cost : i64
                                      (cond
                                        [(= noff 0) 2]
                                        [(fits-disp8? noff) 3]
                                        [else 6])]
                                    [sn : i64
                                      (+
                                        (if (>= k 0)
                                          cfg.score-bias-pos
                                          cfg.score-bias-neg)
                                        adj-k)]
                                    (+=
                                      st.save0
                                      (- old-cost (rsp-rebase-anchor-cost sn)))
                                    (+=
                                      st.save112
                                      (-
                                        old-cost
                                        (rsp-rebase-anchor-cost (- sn 112))))
                                    (+=
                                      st.save128
                                      (-
                                        old-cost
                                        (rsp-rebase-anchor-cost (- sn 128))))
                                    (+=
                                      st.save240
                                      (-
                                        old-cost
                                        (rsp-rebase-anchor-cost (- sn 240))))))
                                (compiler-backend-rsp-rebase-copy-run!
                                  out
                                  data
                                  st.run
                                  ks)
                                (if cfg.anchored?
                                  (compiler-backend-rsp-rebase-rbp-ref!
                                    out
                                    (- noff-rsp0 cfg.rbp-anchor))
                                  (compiler-backend-rsp-rebase-rsp-ref!
                                    out
                                    noff))
                                (set! last-noff noff)
                                (+= ref-count 1)
                                (set! st.run (+ p 6))]))))))))
              (set!
                p
                (if (and st.ok (<= (+ p 11) end))
                  (compiler-backend-rsp-rebase-find-rbp data (+ p 6) end)
                  -1))))))
      (when (and st.valid push?) (+= st.delta 8))
      (when
        (and rsp-dst? (not pop?))
        (cond
          [(and
              st.valid
              (=
                mnemonic-kind
                be_operand.compiler-backend-control-mnemonic-subq)
              (< (+ te 1) end)
              (asm-byte-is? data (+ te 1) 36))
            (+=
              st.delta
              (compiler-backend-rsp-rebase-parse-int data (+ te 2) (- end 6)))]
          [(and
            st.valid
            (= mnemonic-kind be_operand.compiler-backend-control-mnemonic-addq)
            (< (+ te 1) end)
            (asm-byte-is? data (+ te 1) 36))
            (-=
              st.delta
              (compiler-backend-rsp-rebase-parse-int data (+ te 2) (- end 6)))
            (when (< st.delta 0) (set! st.ok false))]
          [(not cfg.fpo) (set! st.valid false)]
          [(and
            st.valid
            (not st.tail)
            (not cfg.anchored?)
            (= ref-count 1)
            (= mnemonic-kind be_operand.compiler-backend-control-mnemonic-leaq))
            (set! st.tail true)
            (-= st.delta last-noff)]
          [else (set! st.ok false)]))
      (when leave? (set! st.valid false)))))

;; RG-1 fix B. `save-regs` is the set the PROLOGUE ORIGINALLY SAVED and is what
;; classifies (and so deletes) the save/restore movq lines and the pop-run
;; entry; `push-regs` is the set the pass EMITS pushes and pops for. They are
;; the same array on the ordinary call above. When fix B trims one, a register
;; in `save-regs` but not in `push-regs` has its save/restore deleted like any
;; other and its epilogue `popq` dropped with it, so the pass emits neither
;; half of a pair the body had no use for.
;;
;; `squeeze` > 0 removes the band of that many bytes just below the var
;; region, which is the start of the callee-save slot area. Push mode deletes
;; every save that names it, so it would otherwise stay as a hole between the
;; var slots and the bottom-of-frame regions. `frame` already excludes the
;; squeezed bytes. References above the band rebase as usual, and those below
;; it are lifted by `squeeze` so they keep their original %rsp offsets. Any
;; other frame reference into the band fails the audit, like an unrecognized
;; saved-CSR-slot reference. A failed pass returns its input whatever the
;; squeeze, so the caller's keep-rbp fallback is unchanged.
(define (compiler-backend-rsp-rebase-full-result-with-saves-anchored
  [text : (& t str)]
  [frame : i64]
  [fpo : bool]
  [push-regs : (& p (__tl_dyn-array String))]
  [push-count : i64]
  [save-regs : (& s (__tl_dyn-array String))]
  [save-count : i64]
  [slot-vars : i64]
  [squeeze : i64]
  [rbp-anchor : i64]
  [backend-state : be_state.CompilerBackendState]) : CompilerBackendRspRebaseAnchoredResult
  (let
    [n : i64 (string.string-length text)]
    [data : (Ptr u8)
      (unsafe
        (string-data text))]
    [out : be_state.CompilerBackendAsmBuf
      (be_state.compiler-backend-asm-buf-with-capacity (+ n (+ (/ n 8) 64)))]
    [anchored? : bool (and fpo (>= rbp-anchor 0))]
    [pm : bool (and fpo (> save-count 0))]
    [sub-s : i64
      (be_operand.compiler-backend-rsp-rebase-push-sub
        backend-state
        frame
        push-count)]
    [rz : bool (and fpo (be_operand.compiler-backend-red-zone? backend-state))]
    [score-anchor? : bool (and fpo (= rbp-anchor -1) (not rz) (> frame 0))]
    [score-sub-s : i64
      (if score-anchor?
        (be_operand.compiler-backend-rsp-rebase-push-sub
          backend-state
          frame
          (+ push-count 1))
        0)]
    [cfg : RspRebaseCfg
      (RspRebaseCfg
        data
        n
        fpo
        pm
        rz
        (and fpo (be_state.compiler-backend-current-fn-win64? backend-state))
        anchored?
        score-anchor?
        rbp-anchor
        sub-s
        (+ (* push-count 8) sub-s)
        (compiler-backend-frame-bias-neg backend-state fpo frame push-count)
        (compiler-backend-frame-bias-pos backend-state fpo frame push-count)
        score-sub-s
        (+ score-sub-s (* push-count 8))
        (if rz
          (- 0 compiler-backend-red-zone-limit)
          0)
        (- (* -8 slot-vars) squeeze)
        squeeze
        slot-vars
        (* -8 (+ slot-vars 1))
        (compiler-backend-csr-push-reg-mask push-regs backend-state)
        (compiler-backend-csr-drop-mask push-regs save-regs backend-state))]
    [st : RspRebaseSlowState
      (RspRebaseSlowState 0 0 true true false 0 false 0 0 0 0 0)]
    [fast-mode? : bool (and (not anchored?) (not score-anchor?))]
    [nl-low : i64 9187201950435737471]
    [nl-word : i64 723401728380766730]
    [run : i64 0]
    [delta : i64 0]
    [valid : bool true]
    [ok : bool true]
    [tail : bool false]
    [csr-mask : i64 0]
    [i : i64 0]
    (while (and ok (< i n))
      (let
        [end : i64 i]
        [sw : i64 i]
        [sw-lim : i64 (- n 8)]
        [sw-found : bool false]
        (while (and (not sw-found) (<= sw sw-lim))
          (let
            [x : i64 (bit-xor (asm-i64 data sw) nl-word)]
            [h : i64
              (bit-not (bit-or (bit-or (+ (bit-and x nl-low) nl-low) x) nl-low))]
            (if (!= h 0)
              (begin
                (set!
                  end
                  (+
                    sw
                    (shr
                      (*
                        (bit-and (shr (bit-and h (- 0 h)) 7) 144115188075855871)
                        283686952306183)
                      56)))
                (set! sw-found true))
              (+= sw 8))))
        (unless
          sw-found
          (set! end sw)
          (while (and (< end n) (!= (asm-byte data end) 10))
            (+= end 1)))
        (let
          [done? : bool false]
          (cond
            [(= i end) (set! done? true)]
            [(and (asm-byte-is? data (- end 1) 58) (!= (asm-byte data i) 32))
              (when (and valid (!= delta 0)) (set! ok false))
              (set! delta 0)
              (set! valid true)
              (set! tail false)
              (set! done? true)]
            [(and (< (+ i 4) end) (= (asm-u32 data i) 538976288))
              (let
                [b0 : i64 (asm-byte data (+ i 4))]
                [last-b : i64 (asm-byte data (- end 1))]
                (unless
                  (= b0 109)
                  (cond
                    [(= b0 106)
                      (when
                        (or
                          (and
                            (< (+ i 7) end)
                            (asm-byte-is? data (+ i 6) 32)
                            (asm-byte-is? data (+ i 7) 46))
                          (and
                            (< (+ i 8) end)
                            (asm-byte-is? data (+ i 7) 32)
                            (asm-byte-is? data (+ i 8) 46)))
                        (set! done? true))]
                    [(= b0 99)
                      (when
                        (and
                          (< (+ i 9) end)
                          (asm-byte-is? data (+ i 8) 32)
                          (= (asm-u32 data (+ i 4)) 1819042147)
                          (let
                            [op0 : i64 (asm-byte data (+ i 9))]
                            (and
                              (!= op0 42)
                              (!= op0 37)
                              (!= op0 40)
                              (!= op0 32)
                              (!= op0 9))))
                        (set! done? true))]
                    [(= b0 46) (set! done? true)]
                    [(= b0 35)
                      (when
                        (or (not rz) (!= (- end (+ i 4)) 24))
                        (set! done? true))]
                    [(and
                        (= b0 114)
                        (or
                          (= (- end (+ i 4)) 3)
                          (and
                            (= (- end (+ i 4)) 4)
                            (asm-byte-is? data (+ i 7) 113)))
                        (asm-byte-is? data (+ i 5) 101)
                        (asm-byte-is? data (+ i 6) 116))
                      (set! done? true)]
                    [else unit]))
                (when
                  (and
                    (not done?)
                    fast-mode?
                    valid
                    (!= last-b 112)
                    (!= b0 112)
                    (not (and (= b0 108) (= (- end i) 9)))
                    (not (and (= b0 115) (= (- end i) 11)))
                    (>= (- end i) 12))
                  (let
                    [cand-p : i64 -1]
                    [no-rbp? : bool false]
                    [sp8? : bool (asm-byte-is? data (+ i 8) 32)]
                    [op0 : i64 (asm-byte data (+ i 9))]
                    (if (= last-b 41)
                      (when
                        (and
                          sp8?
                          (or (= op0 37) (= op0 36))
                          (asm-byte-is? data (- end 6) 40))
                        (set! cand-p (- end 6)))
                      (cond
                        [(and
                            sp8?
                            (!= b0 105)
                            (!= b0 118)
                            (or (= op0 37) (= op0 36))
                            (not
                              (and
                                (= op0 37)
                                (< (+ i 12) end)
                                (asm-byte-is? data (+ i 12) 58))))
                          (set! no-rbp? true)]
                        [(and
                            (>= (- end i) 18)
                            (asm-byte-is? data (- end 6) 44))
                          (if (asm-byte-is? data (- end 7) 41)
                            (when
                              (asm-byte-is? data (- end 12) 40)
                              (set! cand-p (- end 12)))
                            (when
                              (and (!= b0 105) (!= b0 118))
                              (set! no-rbp? true)))]
                        [(and
                            (>= (- end i) 17)
                            (asm-byte-is? data (- end 5) 44))
                          (if (asm-byte-is? data (- end 6) 41)
                            (when
                              (asm-byte-is? data (- end 11) 40)
                              (set! cand-p (- end 11)))
                            (when
                              (and (!= b0 105) (!= b0 118))
                              (set! no-rbp? true)))]
                        [(and
                            (>= (- end i) 19)
                            (asm-byte-is? data (- end 7) 44)
                            (asm-byte-is? data (- end 8) 41)
                            (asm-byte-is? data (- end 13) 40))
                          (set! cand-p (- end 13))]
                        [else unit]))
                    (when
                      (>= cand-p (+ i 7))
                      (if (and
                        (= (asm-u32 data (+ cand-p 2)) 695231090)
                        (asm-byte-is? data (+ cand-p 1) 37))
                        (when
                          (compiler-backend-rsp-rebase-fast-ref!
                            (& cfg)
                            (&mut out)
                            run
                            delta
                            i
                            cand-p)
                          (set! run (+ cand-p 6))
                          (set! no-rbp? true))
                        (set! no-rbp? true)))
                    (when
                      no-rbp?
                      (when
                        (and
                          pm
                          (!= (bit-and csr-mask cfg.push-mask) cfg.push-mask))
                        (set!
                          csr-mask
                          (compiler-backend-csr-line-mask
                            data
                            (+ i 7)
                            end
                            csr-mask)))
                      (set! done? true)))))]
            [else unit])
          (unless
            done?
            (set! st.run run)
            (set! st.delta delta)
            (set! st.valid valid)
            (set! st.ok ok)
            (set! st.tail tail)
            (set! st.csr-mask csr-mask)
            (compiler-backend-rsp-rebase-slow-line!
              (& cfg)
              push-regs
              save-regs
              (&mut out)
              (&mut st)
              i
              end)
            (set! run st.run)
            (set! delta st.delta)
            (set! valid st.valid)
            (set! ok st.ok)
            (set! tail st.tail)
            (set! csr-mask st.csr-mask))
          (set!
            i
            (if (< end n)
              (+ end 1)
              end)))))
    (if ok
      (begin
        (cfg
          test
          (begin
            (be_state.compiler-backend-metric-set!
              backend-state
              be_state.compiler-backend-rsp-rebase-last-ok-metric
              1)
            (be_state.compiler-backend-metric-add!
              backend-state
              be_state.compiler-backend-rsp-rebase-ok-metric
              1))
          unit)
        (CompilerBackendRspRebaseAnchoredResult
          (begin
            (compiler-backend-rsp-rebase-copy-run! (&mut out) data run n)
            (be_state.compiler-backend-asm-buf-finish (& out)))
          true
          csr-mask
          (CompilerBackendRbpAnchorPlan
            st.rbp-used?
            st.epilogue-count
            st.save0
            st.save112
            st.save128
            st.save240)))
      (begin
        (cfg
          test
          (begin
            (be_state.compiler-backend-metric-set!
              backend-state
              be_state.compiler-backend-rsp-rebase-last-ok-metric
              0)
            (be_state.compiler-backend-metric-add!
              backend-state
              be_state.compiler-backend-rsp-rebase-keep-metric
              1))
          unit)
        (CompilerBackendRspRebaseAnchoredResult
          ""
          false
          0
          (compiler-backend-rbp-anchor-plan-empty))))))

(define (compiler-backend-rsp-rebase-full
  [text : String]
  [frame : i64]
  [fpo : bool]
  [push-regs : (__tl_dyn-array String)]
  [push-count : i64]
  [slot-vars : i64]
  [backend-state : be_state.CompilerBackendState]) : String
  (let
    [result : CompilerBackendRspRebaseResult
      (compiler-backend-rsp-rebase-full-result
        text
        frame
        fpo
        push-regs
        push-count
        slot-vars
        backend-state)]
    result.text))

(define (legacy-gp-index [letter : i64]) : i64
  (cond
    [(= letter 97) 0]
    [(= letter 99) 1]
    [(= letter 100) 2]
    [(= letter 98) 3]
    [else -1]))

(define (legacy-gp-pair [first : i64] [last : i64]) : i64
  (cond
    [(= last 120) (legacy-gp-index first)]
    [(and (= first 115) (= last 105)) 4]
    [(and (= first 100) (= last 105)) 5]
    [else -1]))

;; ---------------------------------------------------------------------------
;; Win64 unwind lowering: shared `.xdata` records and leaf omission.
;;
;; A `.seh_proc` function gets one UNWIND_INFO record from the assembler, and
;; most functions spell one of a few hundred prologues. On the group's final
;; text -- after the stack rebase and the save splice have placed every
;; prologue byte -- every prologue made of pushes,
;; register/XMM saves, a frame-pointer setup, a stack allocation and the
;; `__chkstk` probe is encoded here, byte for byte as the assembler encodes its
;; `.seh_*` directives, and interned per emission: the function keeps its
;; `.pdata` row (`.rva start, end, record`) and names the emission's single
;; copy of its record. A function whose record would hold no codes and whose
;; body neither calls nor moves %rsp is a Win64 leaf: the unwinder treats a
;; function without a `.pdata` row exactly so, and the row is dropped. Any
;; other prologue (unknown bytes or malformed directives) keeps its directives
;; for the assembler.
;; The UNWIND_INFO bytes of one encodable prologue: `info` is their `.byte`
;; operand text (the intern key), `record` the same bytes as `.byte` lines, one
;; per unwind code and named in its comment. `body` is the first byte after
;; `.seh_endprologue`, or -1 when the prologue is not encodable; `empty` marks
;; a record with no prologue bytes and no codes.
(defstruct CompilerBackendWin64Prologue
  (body i64)
  (info String)
  (record String)
  (empty bool))

;; The `.seh_endproc` line that closes a function body (-1 when the body holds
;; another `.seh_` directive or never closes), whether the body calls or moves
;; %rsp, and whether its last instruction is a `call` -- a call to a noreturn
;; callee, whose return address is the function's end.
(defstruct CompilerBackendWin64UnwindBody
  (close i64)
  (close-end i64)
  (stack? bool)
  (trailing-call? bool))

;; One span of the group text the lowering replaces.
(defstruct CompilerBackendWin64UnwindEdit
  (start i64)
  (end i64)
  (text String))

(import (vector.vector CompilerBackendWin64UnwindEdit core) as win64_unwind_edits)

(define (compiler-backend-win64-line-end
  [data : (Ptr u8)]
  [start : i64]
  [n : i64]) : i64
  (let
    [i : i64 start]
    (while (and (< i n) (not (asm-byte-is? data i 10)))
      (+= i 1))
    i))

;; Hardware number of the 64-bit GP register spelled in [s,e), or -1.
(define (compiler-backend-win64-unwind-reg
  [data : (Ptr u8)]
  [s : i64]
  [e : i64]) : i64
  (let
    [names : (Array String 16)
      (array
        "%rax"
        "%rcx"
        "%rdx"
        "%rbx"
        "%rsp"
        "%rbp"
        "%rsi"
        "%rdi"
        "%r8"
        "%r9"
        "%r10"
        "%r11"
        "%r12"
        "%r13"
        "%r14"
        "%r15")]
    [found : i64 -1]
    (for [r (iterator.range 0 16)]
      (when
        (and (< found 0) (asm-eq? data s e (& (array-ref names r))))
        (set! found r)))
    found))

;; Hardware number of the XMM register (%xmm0..%xmm15) spelled in [s,e), or -1.
(define (compiler-backend-win64-unwind-xmm
  [data : (Ptr u8)]
  [s : i64]
  [e : i64]) : i64
  (let
    [names : (Array String 16)
      (array
        "%xmm0"
        "%xmm1"
        "%xmm2"
        "%xmm3"
        "%xmm4"
        "%xmm5"
        "%xmm6"
        "%xmm7"
        "%xmm8"
        "%xmm9"
        "%xmm10"
        "%xmm11"
        "%xmm12"
        "%xmm13"
        "%xmm14"
        "%xmm15")]
    [found : i64 -1]
    (for [r (iterator.range 0 16)]
      (when
        (and (< found 0) (asm-eq? data s e (& (array-ref names r))))
        (set! found r)))
    found))

;; The unsigned decimal in [s,e) fitting in u32 (0..0xffffffff), or -1.
(define (compiler-backend-win64-unwind-u32
  [data : (Ptr u8)]
  [s : i64]
  [e : i64]) : i64
  (let
    [v : i64
      (if (< s e)
        0
        -1)]
    (for [j (iterator.range s e)]
      (let
        [b : i64 (asm-byte data j)]
        (if (and
          (>= v 0)
          (>= b 48)
          (<= b 57)
          (or (< v 429496729) (and (= v 429496729) (<= (- b 48) 5))))
          (set! v (+ (* v 10) (- b 48)))
          (set! v -1))))
    v))

;; Parse a base-displacement memory operand `DISP(%base)` in [s,e). Returns
;; (base-reg, sib+disp bytes), or (-1, -1) when [s,e) is not a valid operand.
(define (compiler-backend-win64-unwind-mem-size
  [data : (Ptr u8)]
  [s : i64]
  [e : i64]) : (Tuple i64 i64)
  (let
    [lparen : i64
      (be_operand.compiler-backend-peephole-scan-byte-range data s e 40)]
    (if (not (and (< lparen (- e 1)) (asm-byte-is? data (- e 1) 41)))
      (tuple -1 -1)
      (let
        [base : i64
          (compiler-backend-win64-unwind-reg data (+ lparen 1) (- e 1))]
        (if (< base 0)
          (tuple -1 -1)
          (let
            [neg? : bool (and (< s lparen) (asm-byte-is? data s 45))]
            [mag : i64
              (cond
                [(= s lparen) 0]
                [neg? (compiler-backend-win64-unwind-u32 data (+ s 1) lparen)]
                [else (compiler-backend-win64-unwind-u32 data s lparen)])]
            [valid? : bool
              (if neg?
                (and (>= mag 0) (<= mag 2147483648))
                (and (>= mag 0) (<= mag 2147483647)))]
            (if (not valid?)
              (tuple -1 -1)
              (let
                [disp : i64
                  (if neg?
                    (- 0 mag)
                    mag)]
                [sib-bytes : i64
                  (if (= (bit-and base 7) 4)
                    1
                    0)]
                [disp-bytes : i64
                  (cond
                    [(and (= disp 0) (not (= (bit-and base 7) 5))) 0]
                    [(and (>= disp -128) (<= disp 127)) 1]
                    [else 4])]
                (tuple base (+ sib-bytes disp-bytes))))))))))

;; The unsigned decimal in [s,e), or -1 when it is empty, not all digits, or
;; does not fit a 32-bit immediate.
(define (compiler-backend-win64-unwind-int
  [data : (Ptr u8)]
  [s : i64]
  [e : i64]) : i64
  (let
    [v : i64
      (if (< s e)
        0
        -1)]
    (for [j (iterator.range s e)]
      (let
        [b : i64 (asm-byte data j)]
        (if (and (>= v 0) (>= b 48) (<= b 57) (< v 214748364))
          (set! v (+ (* v 10) (- b 48)))
          (set! v -1))))
    v))

;; The immediate of `PREFIX$N, SUFFIX` spelled in [first,last), or -1.
(define (compiler-backend-win64-unwind-imm
  [data : (Ptr u8)]
  [first : i64]
  [last : i64]
  [prefix : String]
  [suffix : String]) : i64
  (let
    [p : i64 (string.string-length (& prefix))]
    [q : i64 (string.string-length (& suffix))]
    (if (and
      (<= (+ first p q) last)
      (asm-prefix? data first last prefix)
      (asm-eq? data (- last q) last (& suffix)))
      (compiler-backend-win64-unwind-int data (+ first p) (- last q))
      -1)))

;; Encoded size of the prologue instruction in [first,last), or -1 for any
;; instruction the lowering does not encode.
(define (compiler-backend-win64-unwind-instr-size
  [data : (Ptr u8)]
  [first : i64]
  [last : i64]) : i64
  (cond
    [(asm-prefix? data first last "pushq ")
      (let
        [reg : i64 (compiler-backend-win64-unwind-reg data (+ first 6) last)]
        (cond [(< reg 0) -1] [(>= reg 8) 2] [else 1]))]
    [(asm-prefix? data first last "movq ")
      (let
        [comma : i64
          (be_operand.compiler-backend-peephole-scan-byte-range
            data
            (+ first 5)
            last
            44)]
        (if (>= comma last)
          -1
          (let
            [src-end : i64
              (be_operand.compiler-backend-cold-line-last
                data
                (+ first 5)
                comma)]
            [src : i64
              (compiler-backend-win64-unwind-reg data (+ first 5) src-end)]
            [dst-start : i64
              (be_operand.compiler-backend-cold-line-first
                data
                (+ comma 1)
                last)]
            (cond
              [(< src 0) -1]
              [(>= (compiler-backend-win64-unwind-reg data dst-start last) 0) 3]
              [else
                (let
                  [mem : (Tuple i64 i64)
                    (compiler-backend-win64-unwind-mem-size data dst-start last)]
                  (if (< (tuple-ref mem 0) 0)
                    -1
                    (+ 3 (tuple-ref mem 1))))]))))]
    [(asm-prefix? data first last "movdqu ")
      (let
        [comma : i64
          (be_operand.compiler-backend-peephole-scan-byte-range
            data
            (+ first 7)
            last
            44)]
        (if (>= comma last)
          -1
          (let
            [src-end : i64
              (be_operand.compiler-backend-cold-line-last
                data
                (+ first 7)
                comma)]
            [src : i64
              (compiler-backend-win64-unwind-xmm data (+ first 7) src-end)]
            [dst-start : i64
              (be_operand.compiler-backend-cold-line-first
                data
                (+ comma 1)
                last)]
            (if (< src 0)
              -1
              (let
                [mem : (Tuple i64 i64)
                  (compiler-backend-win64-unwind-mem-size data dst-start last)]
                [base : i64 (tuple-ref mem 0)]
                (if (< base 0)
                  -1
                  (+
                    4
                    (if (or (>= src 8) (>= base 8))
                      1
                      0)
                    (tuple-ref mem 1))))))))]
    [(asm-eq? data first last "subq %rax, %rsp") 3]
    [(asm-any? asm-eq? data first last "callq __chkstk" "call __chkstk") 5]
    [(>=
        (compiler-backend-win64-unwind-imm data first last "movl $" ", %eax")
        0)
      5]
    [(asm-prefix? data first last "leaq ")
      (let
        [comma : i64
          (be_operand.compiler-backend-peephole-scan-byte-range
            data
            (+ first 5)
            last
            44)]
        (if (>= comma last)
          -1
          (let
            [src-end : i64
              (be_operand.compiler-backend-cold-line-last
                data
                (+ first 5)
                comma)]
            [dst-start : i64
              (be_operand.compiler-backend-cold-line-first
                data
                (+ comma 1)
                last)]
            [dst : i64 (compiler-backend-win64-unwind-reg data dst-start last)]
            (if (< dst 0)
              -1
              (let
                [mem : (Tuple i64 i64)
                  (compiler-backend-win64-unwind-mem-size
                    data
                    (+ first 5)
                    src-end)]
                (if (< (tuple-ref mem 0) 0)
                  -1
                  (+ 3 (tuple-ref mem 1))))))))]
    [else
      (let
        [amount : i64
          (compiler-backend-win64-unwind-imm data first last "subq $" ", %rsp")]
        (cond [(< amount 0) -1] [(< amount 128) 4] [else 7]))]))

(define (compiler-backend-win64-unwind-slot-text [slot : i64]) : String
  (str_cat.str-cat
    ", "
    (string.int->string (bit-and slot 255))
    ", "
    (string.int->string (shr slot 8))))

;; Record one unwind code of 1-3 slots and the comment that names it.
(define (compiler-backend-win64-unwind-code!
  [slots : (&mut slots (__tl_dyn-array i64))]
  [starts : (&mut starts (__tl_dyn-array i64))]
  [names : (&mut names (__tl_dyn-array String))]
  [first : i64]
  [second : i64]
  [third : i64]
  [name : String]) : unit
  (__tl_array-push! starts (array-length slots))
  (__tl_array-push! names name)
  (__tl_array-push! slots first)
  (when (>= second 0) (__tl_array-push! slots second))
  (when (>= third 0) (__tl_array-push! slots third)))

;; Parse the prologue of the `.seh_proc` line [proc-first,proc-end): the
;; function label must follow it, then only encodable instructions and
;; `.seh_pushreg`, `.seh_setframe`, `.seh_stackalloc`, `.seh_savereg`, or
;; `.seh_savexmm` up to `.seh_endprologue`. Codes are recorded as 16-bit slots
;; in prologue order, each at the offset just past the instruction it describes;
;; UNWIND_INFO lists them newest first.
(define (compiler-backend-win64-unwind-prologue
  [data : (Ptr u8)]
  [text : (& text str)]
  [proc-first : i64]
  [proc-end : i64]
  [n : i64]) : CompilerBackendWin64Prologue
  (let
    [fail : CompilerBackendWin64Prologue
      (CompilerBackendWin64Prologue -1 "" "" false)]
    [sym : i64 (+ proc-first 10)]
    [sym-end : i64
      (be_operand.compiler-backend-cold-line-last data sym proc-end)]
    [label : i64 (+ proc-end 1)]
    [label-end : i64 (compiler-backend-win64-line-end data label n)]
    (unless
      (and
        (< sym sym-end)
        (= (- label-end label) (+ (- sym-end sym) 1))
        (asm-byte-is? data (- label-end 1) 58)
        (let
          [same : bool true]
          (for [k (iterator.range 0 (- sym-end sym))]
            (unless
              (asm-byte-is? data (+ sym k) (asm-byte data (+ label k)))
              (set! same false)))
          same))
      (return fail))
    (let
      [slots : (__tl_dyn-array i64) (__tl_make-array i64 0)]
      [starts : (__tl_dyn-array i64) (__tl_make-array i64 0)]
      [names : (__tl_dyn-array String) (__tl_make-array String 0)]
      [offset : i64 0]
      [frame-byte : i64 0]
      [body : i64 -1]
      [ok : bool true]
      [i : i64 (+ label-end 1)]
      (while (and ok (< body 0) (< i n))
        (let
          [e : i64 (compiler-backend-win64-line-end data i n)]
          [first : i64 (be_operand.compiler-backend-cold-line-first data i e)]
          [last : i64 (be_operand.compiler-backend-cold-line-last data first e)]
          (cond
            [(or
                (= first last)
                (asm-byte-is? data first 35)
                (asm-any? asm-prefix? data first last ".loc " ".cv_loc "))
              unit]
            [(asm-prefix? data first last ".seh_endprologue")
              (set! body (+ e 1))]
            [(asm-prefix? data first last ".seh_pushreg ")
              (let
                [reg : i64
                  (compiler-backend-win64-unwind-reg data (+ first 13) last)]
                (if (< reg 0)
                  (set! ok false)
                  (compiler-backend-win64-unwind-code!
                    (&mut slots)
                    (&mut starts)
                    (&mut names)
                    (+ offset (shl reg 12))
                    -1
                    -1
                    (str_cat.str-cat
                      "UWOP_PUSH_NONVOL "
                      (string.substring text (+ first 13) (- last (+ first 13)))))))]
            [(asm-prefix? data first last ".seh_setframe ")
              (let
                [comma : i64
                  (be_operand.compiler-backend-peephole-scan-byte-range
                    data
                    (+ first 14)
                    last
                    44)]
                [reg-end : i64
                  (be_operand.compiler-backend-cold-line-last
                    data
                    (+ first 14)
                    comma)]
                [reg : i64
                  (compiler-backend-win64-unwind-reg data (+ first 14) reg-end)]
                [off-start : i64
                  (if (< comma last)
                    (be_operand.compiler-backend-cold-line-first
                      data
                      (+ comma 1)
                      last)
                    last)]
                [off : i64
                  (compiler-backend-win64-unwind-int data off-start last)]
                (if (and
                  (= frame-byte 0)
                  (< comma last)
                  (> reg 0)
                  (>= off 0)
                  (<= off 240)
                  (= (% off 16) 0))
                  (begin
                    (set! frame-byte (+ off reg))
                    (compiler-backend-win64-unwind-code!
                      (&mut slots)
                      (&mut starts)
                      (&mut names)
                      (+ offset (shl 3 8))
                      -1
                      -1
                      (str_cat.str-cat
                        "UWOP_SET_FPREG "
                        (string.substring
                          text
                          (+ first 14)
                          (- last (+ first 14))))))
                  (set! ok false)))]
            [(asm-any?
                asm-prefix?
                data
                first
                last
                ".seh_savereg "
                ".seh_savexmm ")
              (let
                [xmm? : bool (asm-prefix? data first last ".seh_savexmm ")]
                [scale : i64
                  (if xmm?
                    16
                    8)]
                [comma : i64
                  (be_operand.compiler-backend-peephole-scan-byte-range
                    data
                    (+ first 13)
                    last
                    44)]
                [reg-start : i64
                  (be_operand.compiler-backend-cold-line-first
                    data
                    (+ first 13)
                    comma)]
                [reg-end : i64
                  (be_operand.compiler-backend-cold-line-last
                    data
                    reg-start
                    comma)]
                [reg : i64
                  (if xmm?
                    (compiler-backend-win64-unwind-xmm data reg-start reg-end)
                    (compiler-backend-win64-unwind-reg data reg-start reg-end))]
                [off-start : i64
                  (if (< comma last)
                    (be_operand.compiler-backend-cold-line-first
                      data
                      (+ comma 1)
                      last)
                    last)]
                [off : i64
                  (compiler-backend-win64-unwind-u32 data off-start last)]
                (if (and
                  (< comma last)
                  (>= reg 0)
                  (>= off 0)
                  (= (% off scale) 0))
                  (let
                    [base-op : i64
                      (+
                        (shl reg 4)
                        (if xmm?
                          8
                          4))]
                    [operands : String
                      (string.substring text (+ first 13) (- last (+ first 13)))]
                    (if (<= (/ off scale) 65535)
                      (compiler-backend-win64-unwind-code!
                        (&mut slots)
                        (&mut starts)
                        (&mut names)
                        (+ offset (shl base-op 8))
                        (/ off scale)
                        -1
                        (str_cat.str-cat
                          (if xmm?
                            "UWOP_SAVE_XMM128 "
                            "UWOP_SAVE_NONVOL ")
                          operands))
                      (compiler-backend-win64-unwind-code!
                        (&mut slots)
                        (&mut starts)
                        (&mut names)
                        (+ offset (shl (+ base-op 1) 8))
                        (bit-and off 65535)
                        (shr off 16)
                        (str_cat.str-cat
                          (if xmm?
                            "UWOP_SAVE_XMM128_FAR "
                            "UWOP_SAVE_NONVOL_FAR ")
                          operands))))
                  (set! ok false)))]
            [(asm-prefix? data first last ".seh_stackalloc ")
              (let
                [size : i64
                  (compiler-backend-win64-unwind-u32 data (+ first 16) last)]
                [amount : String (string.int->string size)]
                (cond
                  [(or (<= size 0) (not (= (% size 8) 0))) (set! ok false)]
                  [(<= size 128)
                    (compiler-backend-win64-unwind-code!
                      (&mut slots)
                      (&mut starts)
                      (&mut names)
                      (+ offset (shl (+ 2 (shl (- (/ size 8) 1) 4)) 8))
                      -1
                      -1
                      (str_cat.str-cat "UWOP_ALLOC_SMALL " amount))]
                  [(<= size 524280)
                    (compiler-backend-win64-unwind-code!
                      (&mut slots)
                      (&mut starts)
                      (&mut names)
                      (+ offset (shl 1 8))
                      (/ size 8)
                      -1
                      (str_cat.str-cat "UWOP_ALLOC_LARGE " amount))]
                  [else
                    (compiler-backend-win64-unwind-code!
                      (&mut slots)
                      (&mut starts)
                      (&mut names)
                      (+ offset (shl 17 8))
                      (bit-and size 65535)
                      (shr size 16)
                      (str_cat.str-cat "UWOP_ALLOC_LARGE " amount))]))]
            [else
              (let
                [size : i64
                  (if (asm-prefix? data first last ".seh_")
                    -1
                    (compiler-backend-win64-unwind-instr-size data first last))]
                (if (< size 0)
                  (set! ok false)
                  (+= offset size)))])
          (set! i (+ e 1))))
      (let
        [count : i64 (array-length slots)]
        (if (or (not ok) (< body 0) (> offset 255) (> count 255))
          fail
          (let
            [header : String
              (str_cat.str-cat
                "1, "
                (string.int->string offset)
                ", "
                (string.int->string count)
                ", "
                (string.int->string frame-byte))]
            [info : String (string.copy (& header))]
            [record : String (str_cat.str-cat "    .byte " header "\n")]
            [code : i64 (- (array-length starts) 1)]
            (while (>= code 0)
              (let
                [lo : i64 (array-ref starts code)]
                [hi : i64
                  (if (= code (- (array-length starts) 1))
                    count
                    (array-ref starts (+ code 1)))]
                [line : String ""]
                (for [k (iterator.range lo hi)]
                  (set!
                    line
                    (str_cat.str-cat
                      line
                      (compiler-backend-win64-unwind-slot-text
                        (array-ref slots k)))))
                (set! info (str_cat.str-cat info line))
                ;; `line` starts with ", ": the record line drops that comma.
                (set!
                  record
                  (str_cat.str-cat
                    record
                    "    .byte "
                    (string.substring
                      (& line)
                      2
                      (- (string.string-length (& line)) 2))
                    "    # "
                    (string.copy (& (array-ref names code)))
                    "\n")))
              (-= code 1))
            ;; Even slot count; a record without codes still spans 8 bytes.
            (cond
              [(= count 0)
                (set! info (str_cat.str-cat info ", 0, 0, 0, 0"))
                (set! record (str_cat.str-cat record "    .byte 0, 0, 0, 0\n"))]
              [(= (% count 2) 1)
                (set! info (str_cat.str-cat info ", 0, 0"))
                (set! record (str_cat.str-cat record "    .byte 0, 0\n"))]
              [else unit])
            (CompilerBackendWin64Prologue
              body
              info
              record
              (and (= offset 0) (= count 0) (= frame-byte 0)))))))))

;; Scan the body from `start` to its `.seh_endproc` line; `leaf-check?` also
;; asks whether any line calls, pushes, pops or writes %rsp.
(define (compiler-backend-win64-unwind-body
  [data : (Ptr u8)]
  [start : i64]
  [n : i64]
  [leaf-check? : bool]) : CompilerBackendWin64UnwindBody
  (let
    [close : i64 -1]
    [close-end : i64 -1]
    [stack? : bool false]
    [trailing-call? : bool false]
    [done : bool false]
    [i : i64 start]
    (while (and (not done) (< i n))
      (let
        [e : i64 (compiler-backend-win64-line-end data i n)]
        [first : i64 (be_operand.compiler-backend-cold-line-first data i e)]
        (when
          (and
            (< first e)
            (not (asm-byte-is? data first 46))
            (not (asm-byte-is? data first 35))
            (not
              (asm-byte-is?
                data
                (- (be_operand.compiler-backend-cold-line-last data first e) 1)
                58)))
          (set! trailing-call? (asm-prefix? data first e "call")))
        (when
          (< first e)
          (if (asm-byte-is? data first 46)
            (when
              (asm-prefix? data first e ".seh_")
              (set! done true)
              (when
                (asm-prefix? data first e ".seh_endproc")
                (set! close i)
                (set!
                  close-end
                  (if (< e n)
                    (+ e 1)
                    n))))
            (when
              (and leaf-check? (not stack?))
              (let
                [last : i64
                  (be_operand.compiler-backend-cold-line-last data first e)]
                (when
                  (or
                    (asm-any?
                      asm-prefix?
                      data
                      first
                      last
                      "call"
                      "push"
                      "pop"
                      "leave"
                      "enter")
                    (and
                      (>= (- last first) 4)
                      (asm-eq? data (- last 4) last "%rsp")))
                  (set! stack? true))))))
        (set! i (+ e 1))))
    (CompilerBackendWin64UnwindBody close close-end stack? trailing-call?)))

;; The `.xdata` label of `info`, interning it in the emission's table on first
;; use when `publish?` is true; the returned flag says the record is new and
;; must be emitted. Conditional assembly blocks (`.ifdef`/`.ifndef`/`.if`) pass
;; `publish? = false` so they still reuse already-emitted unconditional records
;; without exposing a conditionally-defined label to later unconditional code.
;; A record first published by a COMDAT function (`comdat?`) is named by its
;; bytes and lives in a `discard` COMDAT of its own: the PE linker's section GC
;; keeps it exactly while a surviving `.pdata` row names it, and equal names
;; are equal records, so any copy may stand for another object's. Every other
;; record stays a local label in the plain `.xdata` section.
(define (compiler-backend-win64-unwind-intern!
  [stream : be_state.CompilerBackendStreamState]
  [info : String]
  [publish? : bool]
  [comdat? : bool]
  [home : arena.Arena]) : (Tuple String bool)
  (let
    [data : (MutPtr be_state.CompilerBackendStreamStateData)
      (be_state.compiler-backend-stream-state-ptr stream)]
    [ids : backend_string_i64_map.Map
      (unsafe
        (deref data).win64-xdata-ids)]
    [named? : bool (and publish? comdat?)]
    (match (backend_string_i64_map.get-borrowed (& ids) (& info))
      [(LookupFound id)
        (tuple (compiler-backend-win64-xdata-label (& info) id) false)]
      [(LookupMissing)
        (let
          [id : i64
            (unsafe
              (deref data).win64-xdata-count)]
          ;; A negative id marks a record named by its bytes.
          [key : i64
            (if named?
              (- -1 id)
              id)]
          (unsafe
            (when
              publish?
              (in-arena
                (arena.from-raw-handle (arena.raw-handle home))
                (backend_string_i64_map.insert-ref!
                  (&mut ids)
                  (string.copy (& info))
                  key))
              (set! (deref data).win64-xdata-ids ids))
            (set! (deref data).win64-xdata-count (+ id 1)))
          (tuple (compiler-backend-win64-xdata-label (& info) key) true))])))

;; The label of an interned record: `__tl_xdata_` and its bytes as two lowercase
;; hex digits each for a record named by them (negative KEY), otherwise its
;; local `.L_tl_xdata_` id. Fixed-width digits keep distinct records apart.
(define (compiler-backend-win64-xdata-label [info : (& str)] [key : i64]) : String
  (if (< key 0)
    (let
      [digits : String "0123456789abcdef"]
      [n : i64 (string.string-length info)]
      [label : String (string.copy "__tl_xdata_")]
      [value : i64 0]
      [i : i64 0]
      ;; INFO spells each byte in decimal, followed by ", " except the last.
      (while (<= i n)
        (let
          [c : char
            (if (< i n)
              (string.string-ref info i)
              ',')]
          (when
            (and (>= c '0') (<= c '9'))
            (set! value (+ (* value 10) (- (cast c : i64) 48))))
          (when
            (= c ',')
            (set!
              label
              (str_cat.str-cat
                label
                (string.substring (& digits) (/ value 16) 1)
                (string.substring (& digits) (% value 16) 1)))
            (set! value 0))
          (+= i 1)))
      label)
    (str_cat.str-cat ".L_tl_xdata_" (string.int->string key))))

;; The text that replaces a lowered function's `.seh_endproc` line: its end
;; label, the record on first use, and its `.pdata` row. A function in a
;; `one_only` or `discard` COMDAT (`comdat` non-empty) gets its row in a
;; `.pdata` section associative to that COMDAT, so the linker drops or folds
;; the row with the function, and the record it publishes first gets a COMDAT
;; of its own (see compiler-backend-win64-unwind-intern!).
(define (compiler-backend-win64-unwind-close-text
  [stream : be_state.CompilerBackendStreamState]
  [symbol : String]
  [comdat : (& str)]
  [publish-xdata? : bool]
  [pro : (& pro CompilerBackendWin64Prologue)]
  [home : arena.Arena]) : String
  (let
    [data : (MutPtr be_state.CompilerBackendStreamStateData)
      (be_state.compiler-backend-stream-state-ptr stream)]
    [end-id : i64
      (unsafe
        (deref data).win64-unwind-end-count)]
    [_count : unit
      (unsafe
        (set! (deref data).win64-unwind-end-count (+ end-id 1)))]
    [end : String
      (str_cat.str-cat ".L_tl_seh_end_" (string.int->string end-id))]
    [interned : (Tuple String bool)
      (compiler-backend-win64-unwind-intern!
        stream
        (string.copy (& pro.info))
        publish-xdata?
        (> (string.string-length comdat) 0)
        home)]
    [xdata : String (tuple-ref interned 0)]
    (str_cat.str-cat
      end
      ":\n"
      (cond
        [(not (tuple-ref interned 1)) ""]
        [(string.is-string-prefix-at (& xdata) "__tl_xdata_" 0)
          (str_cat.str-cat
            "    .pushsection .xdata,\"dr\",discard,"
            xdata
            "\n    .globl "
            xdata
            "\n    .p2align 2\n"
            xdata
            ":\n"
            (string.copy (& pro.record))
            "    .popsection\n")]
        [else
          (str_cat.str-cat
            "    .pushsection .xdata,\"dr\"\n    .p2align 2\n"
            xdata
            ":\n"
            (string.copy (& pro.record))
            "    .popsection\n")])
      "    .pushsection .pdata,\"dr\""
      (if (= (string.string-length comdat) 0)
        ""
        (str_cat.str-cat ",associative," comdat))
      "\n    .rva "
      symbol
      ", "
      end
      ", "
      xdata
      "\n    .popsection\n")))

;; Lower every encodable `.seh_proc` function of the rendered group `text`.
;; The edits are planned in the active (scratch) arena; the lowered group is
;; one allocation in `home`, written once.
(define (compiler-backend-win64-lower-unwind
  [stream : be_state.CompilerBackendStreamState]
  [text : String]
  [home : arena.Arena]) : String
  (let
    [data : (Ptr u8)
      (unsafe
        (string-data (& text)))]
    [n : i64 (string.string-length (& text))]
    [edits : win64_unwind_edits.Vec (win64_unwind_edits.new)]
    [delta : i64 0]
    ;; The `one_only` or `discard` COMDAT symbol of the active `.text` section,
    ;; or "".
    [comdat : String ""]
    ;; Nesting depth inside `.ifdef`/`.ifndef`/`.if` conditional assembly.
    [ifdef-depth : i64 0]
    [i : i64 0]
    (while (< i n)
      (let
        [e : i64 (compiler-backend-win64-line-end data i n)]
        [first : i64 (be_operand.compiler-backend-cold-line-first data i e)]
        [next : i64 (+ e 1)]
        (when
          (and (< first e) (asm-byte-is? data first 46))
          (cond
            [(asm-any? asm-prefix? data first e ".ifdef " ".ifndef " ".if ")
              (+= ifdef-depth 1)]
            [(asm-prefix? data first e ".endif")
              (when (> ifdef-depth 0) (-= ifdef-depth 1))]
            [(asm-any?
                asm-prefix?
                data
                first
                e
                ".section"
                ".text"
                ".data"
                ".bss")
              (set!
                comdat
                (cond
                  [(asm-prefix? data first e ".section .text,\"xr\",one_only,")
                    (string.substring
                      (& text)
                      (+ first 29)
                      (-
                        (be_operand.compiler-backend-cold-line-last
                          data
                          (+ first 29)
                          e)
                        (+ first 29)))]
                  [(asm-prefix? data first e ".section .text,\"xr\",discard,")
                    (string.substring
                      (& text)
                      (+ first 28)
                      (-
                        (be_operand.compiler-backend-cold-line-last
                          data
                          (+ first 28)
                          e)
                        (+ first 28)))]
                  [else ""]))]
            [else unit]))
        (when
          (and
            (< first e)
            (asm-byte-is? data first 46)
            (asm-prefix? data first e ".seh_proc "))
          (let
            [pro : CompilerBackendWin64Prologue
              (compiler-backend-win64-unwind-prologue data (& text) first e n)]
            (when
              (>= pro.body 0)
              (let
                [body : CompilerBackendWin64UnwindBody
                  (compiler-backend-win64-unwind-body data pro.body n pro.empty)]
                (when
                  (>= body.close 0)
                  (let
                    [symbol : String
                      (string.substring
                        (& text)
                        (+ first 10)
                        (-
                          (be_operand.compiler-backend-cold-line-last
                            data
                            (+ first 10)
                            e)
                          (+ first 10)))]
                    ;; A body that ends in a call to a noreturn callee gets a
                    ;; `ud2` after it, so the call's return address -- what
                    ;; RtlLookupFunctionEntry is given for this frame while the
                    ;; callee unwinds or captures a backtrace -- stays inside
                    ;; the function's `.pdata` range instead of at its end.
                    [close-text : String
                      (str_cat.str-cat
                        (if body.trailing-call?
                          "    ud2\n"
                          "")
                        (if (and pro.empty (not body.stack?))
                          ""
                          (compiler-backend-win64-unwind-close-text
                            stream
                            symbol
                            (& comdat)
                            (= ifdef-depth 0)
                            (& pro)
                            home)))]
                    [j : i64 i]
                    ;; Drop every `.seh_` line of the prologue.
                    (while (< j pro.body)
                      (let
                        [je : i64 (compiler-backend-win64-line-end data j n)]
                        [jf : i64
                          (be_operand.compiler-backend-cold-line-first
                            data
                            j
                            je)]
                        [jn : i64
                          (if (< je n)
                            (+ je 1)
                            n)]
                        (when
                          (asm-prefix? data jf je ".seh_")
                          (win64_unwind_edits.push-ref!
                            (&mut edits)
                            (CompilerBackendWin64UnwindEdit j jn ""))
                          (-= delta (- jn j)))
                        (set! j jn)))
                    (+=
                      delta
                      (-
                        (string.string-length (& close-text))
                        (- body.close-end body.close)))
                    (win64_unwind_edits.push-ref!
                      (&mut edits)
                      (CompilerBackendWin64UnwindEdit
                        body.close
                        body.close-end
                        close-text))
                    (set! next body.close-end)))))))
        (set! i next)))
    (unsafe
      (in-arena
        (arena.from-raw-handle (arena.raw-handle home))
        (let
          [total : i64 (+ n delta)]
          [out : (__tl_dyn-array u8)
            (__tl_make-array
              u8
              (if (< total 1)
                1
                total))]
          [dst : (MutPtr u8) (__tl_array-data out)]
          [from : i64 0]
          [pos : i64 0]
          [slots : (& edits (__tl_dyn-array CompilerBackendWin64UnwindEdit))
            (win64_unwind_edits.slots (& edits))]
          (for [k (iterator.range 0 edits.len)]
            (let
              [edit : (& edits CompilerBackendWin64UnwindEdit)
                (& (array-ref slots k))]
              [len : i64 (string.string-length (& edit.text))]
              (text_buf_borrowed.copy-byte-range-into
                data
                from
                (- edit.start from)
                dst
                pos)
              (+= pos (- edit.start from))
              (text_buf_borrowed.copy-byte-range-into
                (string-data (& edit.text))
                0
                len
                dst
                pos)
              (+= pos len)
              (set! from edit.end)))
          (text_buf_borrowed.copy-byte-range-into data from (- n from) dst pos)
          (string-from-bytes (ptr-cast dst : (Ptr u8)) total))))))

(define (fits-disp8? [offset : i64]) : bool
  (and (>= offset -128) (<= offset 127)))

;; A `subq $N, %rsp` allocating more than a page, or 0 for any other line.
(define (compiler-backend-stack-probe-amount
  [data : (Ptr u8)]
  [line : i64]
  [end : i64]) : i64
  (let
    [ms : i64 line]
    (while (and
      (< ms end)
      (or (asm-byte-is? data ms 32) (asm-byte-is? data ms 9)))
      (+= ms 1))
    (let
      [start : i64 (+ ms 6)]
      [stop : i64 (- end 6)]
      (if (and
        ;; Reject the common small immediates before inspecting their text.
        (>= (- stop start) 4)
        (or (> (- stop start) 4) (>= (asm-byte data start) 52))
        (> (- end ms) 12)
        (asm-eq? data ms (+ ms 4) "subq")
        (asm-byte-is? data (+ ms 4) 32)
        (asm-byte-is? data (- start 1) 36)
        (asm-eq? data stop end ", %rsp")
        (= (compiler-backend-rsp-rebase-int-start data start stop) start))
        (let
          [amount : i64 (compiler-backend-rsp-rebase-parse-int data start stop)]
          (if (> amount 4096)
            amount
            0))
        0))))

;; Stack probes of legacy-emitted text. A page-crossing stack allocation that
;; directly follows a `# tl-stack-entry` marker is a function's entry
;; allocation: the marker is dropped on every target, and Linux probes the
;; allocation only beyond 32 KiB, the guard gap its callers leave. Every other
;; page-crossing allocation is probed on Linux. Returns `text` itself when no
;; line changes.
(define (compiler-backend-expand-stack-probes [text : String] [linux? : bool]) : String
  (let
    [data : (Ptr u8)
      (unsafe
        (string-data (& text)))]
    [n : i64 (string.string-length (& text))]
    [out : text_buf.TextBuf (text_buf.empty)]
    [copied : i64 0]
    [prev : i64 -1]
    [prev-end : i64 -1]
    [i : i64 0]
    (while (< i n)
      (let
        [nl : i64
          (be_operand.compiler-backend-peephole-scan-byte-range data i n 10)]
        [amount : i64 (compiler-backend-stack-probe-amount data i nl)]
        (when
          (> amount 0)
          (let
            [entry? : bool
              (and
                (>= prev 0)
                (= (- prev-end prev) 16)
                (asm-eq? data prev prev-end "# tl-stack-entry"))]
            [expand? : bool (and linux? (or (not entry?) (> amount 32768)))]
            (when
              (or entry? expand?)
              (set!
                out
                (text_buf.append
                  out
                  (string.substring
                    (& text)
                    copied
                    (-
                      (if entry?
                        prev
                        i)
                      copied))))
              (if expand?
                (begin
                  (set!
                    out
                    (text_buf.append
                      out
                      (be_operand.compiler-backend-emit-stack-probe amount)))
                  (set!
                    copied
                    (if (< nl n)
                      (+ nl 1)
                      n)))
                (set! copied i)))))
        (set! prev i)
        (set! prev-end nl)
        (set! i (+ nl 1))))
    (if (= copied 0)
      text
      (text_buf.render
        (text_buf.append out (string.substring (& text) copied (- n copied)))))))

(cfg test (import stdlib.test))

(test
  peephole-fastpath-guard-edge-cases
  (let
    [be : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new (ci.intern-compat-state-new))]
    [empty-regs : (__tl_dyn-array String) (__tl_make-array String 0)]
    [seg-off : String "    movq %fs:-8(%rbp), %rax\n"]
    [seg-bare : String "    movq %fs:(%rbp), %rax\n"]
    [vpor-3op : String "    vpor %ymm0, -32(%rbp), %ymm1\n"]
    [call-sp : String "    call  *-8(%rbp)\n"]
    [trunc-ref : String "    movq -8(%rbp),(%rbp"]
    [r-seg-off : CompilerBackendRspRebaseAnchoredResult
      (compiler-backend-rsp-rebase-full-result-with-saves-anchored
        (& seg-off)
        32
        true
        (& empty-regs)
        0
        (& empty-regs)
        0
        4
        0
        -2
        be)]
    [r-seg-bare : CompilerBackendRspRebaseAnchoredResult
      (compiler-backend-rsp-rebase-full-result-with-saves-anchored
        (& seg-bare)
        32
        true
        (& empty-regs)
        0
        (& empty-regs)
        0
        4
        0
        -2
        be)]
    [r-vpor : CompilerBackendRspRebaseAnchoredResult
      (compiler-backend-rsp-rebase-full-result-with-saves-anchored
        (& vpor-3op)
        32
        true
        (& empty-regs)
        0
        (& empty-regs)
        0
        4
        0
        -2
        be)]
    [r-call-sp : CompilerBackendRspRebaseAnchoredResult
      (compiler-backend-rsp-rebase-full-result-with-saves-anchored
        (& call-sp)
        32
        true
        (& empty-regs)
        0
        (& empty-regs)
        0
        4
        0
        -2
        be)]
    [r-trunc : CompilerBackendRspRebaseAnchoredResult
      (compiler-backend-rsp-rebase-full-result-with-saves-anchored
        (& trunc-ref)
        32
        true
        (& empty-regs)
        0
        (& empty-regs)
        0
        4
        0
        -2
        be)]
    (test.assert-true
      (and
        r-seg-off.ok
        (string.contains (& r-seg-off.text) "%fs:")
        (string.contains (& r-seg-off.text) "(%rsp)")
        (not (string.contains (& r-seg-off.text) "(%rbp)")))
      "segment-prefixed %rbp offset is rebased instead of skipped")
    (test.assert-true
      (not r-seg-bare.ok)
      "segment-prefixed bare (%rbp) is rejected by rebase audit")
    (test.assert-true
      (and
        r-vpor.ok
        (string.contains (& r-vpor.text) "(%rsp)")
        (not (string.contains (& r-vpor.text) "(%rbp)")))
      "4-letter v* 3-operand %rbp memory source is rebased instead of skipped")
    (test.assert-true
      (and
        r-call-sp.ok
        (string.contains (& r-call-sp.text) "(%rsp)")
        (not (string.contains (& r-call-sp.text) "(%rbp)")))
      "double-spaced indirect call *disp(%rbp) is rebased instead of skipped")
    (test.assert-true
      (not r-trunc.ok)
      "truncated second (%rbp ref at end = p + 12 is caught by rebase audit")))