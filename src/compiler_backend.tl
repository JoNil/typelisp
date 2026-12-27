;; compiler_backend.tl - Selfhost CompilerIrProgram -> x86_64 .s emitter.
(import compiler_linux_asm_layout as asm)
(import compiler_linux_asm_reader as asm_reader)
(import compiler_linux_asm_resolve as asm_resolve)
(import compiler_linux_asm_symbols as asm_sym)
(import compiler_backend_calls as be_calls)
(import compiler_tli_types)
(import compiler_backend_scalar as be_scalar)
(import compiler_backend_peephole as be_peephole)
(import compiler_backend_simd as be_simd)
(import compiler_backend_program_data as be_data)
(import compiler_x64_mir_object as mir_obj)
(import compiler_x64_mir_leaf as mir_leaf)
(import compiler_x64_mir_print as mir_print)
(import compiler_x64_mir_shrink as mir_shrink)
(import compiler_backend_runtime_prune as runtime_prune)
(import compiler_backend_operands as be_operand)
(import compiler_backend_program_facts as be_facts)
(import compiler_backend_state as be_state)
(import compiler_x64_mir_ipra as x64_ipra)
(import stdlib.iterator)
(import compiler_lower)
(import compiler_ir_types)
(import compiler_ast_types)
(import compiler_builtin_ids as cbi)
(import compiler_diagnostic)
(import compiler_optimize)
(import compiler_abi)
(import compiler_regalloc)
(import compiler_liveness)
(import compiler_profile_state as profile_state)
(import compiler_backend_runtime_common as runtime_common)
(import stdlib.text_buf)
(import stdlib.text_buf_borrowed)
(import compiler_intern as ci)
(import stdlib.arena)
(import stdlib.clone)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as backend_string_i64_map)

;; Block labels are interned ids, so their maps are integer-keyed.
(import (hashmap.hashmap i64 i64) as backend_label_i64_map)
(import stdlib.string)
(import compiler_str_cat as str_cat)
(import stdlib.option)
(import (option.option i64) as option_i64)
(import compiler_owned_view as owned_view)

;; Complete results use emission-arena; these private tables have no result
;; consumer. Unpublish their views before retiring the one-shot backend state.
;; The caller retains its intern capability, metrics and advisory sink.
(define (compiler-backend-state-release-final-arenas!
  [state : be_state.CompilerBackendState]) : unit
  (unsafe
    (let
      [data : (MutPtr be_state.CompilerBackendStateData)
        (be_state.compiler-backend-state-ptr state)]
      [lazy-owner : i64 (deref data).lazy-table-arena]
      [copy-thunk-owner : i64 (deref data).copy-thunk-arena]
      [representation-owner : i64 (deref data).representation-arena]
      (set!
        (deref data).emission-symbols
        be_state.CompilerBackendEmissionSymbols.None)
      (set! (deref data).lazy-table-arena 0)
      (set! (deref data).slot-cache-values (__tl_make-array String 0))
      (set! (deref data).slot-cache-epochs (__tl_make-array i64 0))
      (set! (deref data).frame-offset-cache-values (__tl_make-array String 0))
      (set! (deref data).frame-offset-cache-epochs (__tl_make-array i64 0))
      (set! (deref data).immediate-cache-values (__tl_make-array String 0))
      (set! (deref data).immediate-cache-epochs (__tl_make-array i64 0))
      (set! (deref data).rsp-offset-cache-values (__tl_make-array String 0))
      (set! (deref data).rsp-offset-cache-epochs (__tl_make-array i64 0))
      (set! (deref data).copy-thunks (backend_string_i64_map.with-capacity 1))
      (set! (deref data).copy-thunk-bodies (__tl_make-array String 0))
      (set! (deref data).copy-thunk-xmm-masks (__tl_make-array i64 0))
      (set! (deref data).copy-thunk-count 0)
      (set! (deref data).copy-thunk-size-counts (__tl_make-array i64 0))
      (set! (deref data).copy-thunk-arena 0)
      (set! (deref data).copy-thunk-mark 0)
      (set! (deref data).function-state-address 0)
      (set! (deref data).stream-state-address 0)
      (set!
        (deref data).representations
        (compiler_ir_types.compiler-ir-representation-index-empty))
      (set! (deref data).has-representations false)
      (set!
        (deref data).representation-type-stamp
        (compiler_ast_types.AstMaybeTypePoolStamp.No))
      (set! (deref data).representation-arena 0)
      (set! (deref data).representation-mark 0)
      (set! (deref data).copy-thunk-arena 0)
      (set! (deref data).copy-thunk-mark 0)
      (if (> lazy-owner 0)
        (arena.tl_arena_destroy lazy-owner)
        unit)
      (if (> copy-thunk-owner 0)
        (arena.tl_arena_destroy copy-thunk-owner)
        unit)
      (if (and
        (> representation-owner 0)
        (not (= representation-owner lazy-owner)))
        (arena.tl_arena_destroy representation-owner)
        unit))))

(define (compiler-backend-state-prepare-representation-arena!
  [state : be_state.CompilerBackendState]) : arena.Arena
  (let
    [data : (MutPtr be_state.CompilerBackendStateData)
      (be_state.compiler-backend-state-ptr state)]
    [home : arena.Arena (arena.current)]
    (unsafe
      (if (= (deref data).representation-arena 0)
        (let
          [owner : arena.Arena
            (unsafe
              (arena.from-raw-handle (arena.tl_arena_make_small)))]
          [_set-owner : unit (arena.set! owner)]
          [mark : arena.ArenaMark (arena.mark)]
          (arena.set! home)
          (set! (deref data).representation-arena (arena.raw-handle owner))
          (set! (deref data).representation-mark (arena.mark-raw-handle mark))
          (set! (deref data).has-representations false)
          owner)
        (let
          [owner : arena.Arena
            (unsafe
              (arena.from-raw-handle (deref data).representation-arena))]
          [mark : arena.ArenaMark
            (arena.mark-from-raw-handle (deref data).representation-mark)]
          ;; Clear the validity bit before invalidating the old maps. The stale
          ;; carrier is overwritten immediately after the replacement build and
          ;; is never observed while `has-representations` is false.
          (set! (deref data).has-representations false)
          (arena.set! owner)
          (arena.rewind mark)
          (arena.set! home)
          owner)))))

;; This explicit live-owner entry runs before any per-function slot coloring.
;; Rebuild against this exact program revision and target, preserving the
;; separately retained nominal representation facts. The result is the
;; authority problem, empty when the program's evidence is valid. A stale or
;; malformed authority leaves no representation facts to consult, so emission
;; must stop rather than classify every nominal aggregate as Unknown.
(define (compiler-backend-state-authorize-return-storage!
  [state : be_state.CompilerBackendState]
  [pools : compiler_ast_types.AstNodePoolContext]
  [program : (& program compiler_ir_types.CompilerIrProgram)]
  [target : be_state.CompilerBackendTarget]) : String
  (let
    [data : be_state.CompilerBackendStateData
      (be_state.compiler-backend-state-data state)]
    [interns (& data.intern-state)]
    ;; Reuse the installed word counts and class masks only when they were
    ;; built from this program's type storage; otherwise rebuild all three.
    [reuse? : bool
      (be_state.compiler-backend-state-representations-for-pools?
        (& data)
        (& pools))]
    [owner : arena.Arena
      (if reuse?
        (unsafe
          (arena.from-raw-handle data.representation-arena))
        (compiler-backend-state-prepare-representation-arena! state))]
    [representation : compiler_ir_types.CompilerIrRepresentationIndex
      (in-arena
        owner
        (if reuse?
          (match program
            [(compiler_ir_types.CompilerIrProgram.Program
                _
                functions
                externs
                authority)
              (compiler_ir_types.CompilerIrRepresentationIndex
                data.representations.word-counts
                data.representations.class-masks
                data.representations.stable-word-masks
                data.representations.header-word-masks
                data.representations.header-free-word-masks
                (compiler_ir_types.compiler-ir-return-storage-index-authorized
                  pools
                  interns
                  (if (be_facts.compiler-backend-target-windows? target)
                    1
                    0)
                  functions
                  externs
                  authority)
                (Empty))])
          (compiler_ir_types.compiler-ir-representation-index-with-authority
            pools
            interns
            (if (be_facts.compiler-backend-target-windows? target)
              1
              0)
            program
            ;; Facts built for other pools are not reused; a missing package
            ;; layout then stays Unknown and admission rejects it (#8532).
            (compiler_ir_types.compiler-ir-representation-index-empty))))]
    [problem : String (string.copy representation.return-storage.problem)]
    (be_state.compiler-backend-state-set-representations-for-pools!
      state
      (& pools)
      representation)
    problem))

(define (compiler-backend-emit-windows-seh-endproc
  [target : be_state.CompilerBackendTarget]) : String
  (if (be_state.compiler-backend-target-seh-unwind? target)
    "    .seh_endproc\n"
    ""))

;; A fresh emission starts with no thunks: reclaim the previous emission's
;; map, keys and bodies with the program's emission, then drop every handle
;; into them so no later read can touch the rewound pages, and recreate both
;; tables in the arena, which now holds only them.
(define (compiler-backend-copy-thunks-reset!
  [state : be_state.CompilerBackendState]) : unit
  (let
    [data : (MutPtr be_state.CompilerBackendStateData)
      (be_state.compiler-backend-state-ptr state)]
    (unsafe
      (if (> (deref data).copy-thunk-arena 0)
        (let
          [home : arena.Arena (arena.current)]
          [owner : arena.Arena
            (unsafe
              (arena.from-raw-handle (deref data).copy-thunk-arena))]
          (unsafe
            (arena.set! owner)
            (arena.rewind
              (arena.mark-from-raw-handle (deref data).copy-thunk-mark))
            (arena.set! home)))
        unit)
      (in-arena
        (be_scalar.compiler-backend-copy-thunk-arena-ensure! state)
        (let
          [fresh : backend_string_i64_map.Map
            (backend_string_i64_map.with-capacity 1)]
          [bodies : (__tl_dyn-array String) (__tl_make-array String 0)]
          [xmm-masks : (__tl_dyn-array i64) (__tl_make-array i64 0)]
          [counts : (__tl_dyn-array i64)
            (__tl_make-array
              i64
              (+ be_state.compiler-backend-copy-thunk-size-bucket-max 1))]
          (set! (deref data).copy-thunks fresh)
          (set! (deref data).copy-thunk-bodies bodies)
          (set! (deref data).copy-thunk-xmm-masks xmm-masks)
          (set! (deref data).copy-thunk-size-counts counts)
          unit))
      (set! (deref data).copy-thunk-count 0))))

(define (compiler-backend-var-value-seq [count : i64] [idx : i64]) : compiler_ir_types.CompilerIrValueSeq
  (let
    [remaining : i64
      (if (< idx count)
        (- count idx)
        0)]
    [slots : (__tl_dyn-array compiler_ir_types.CompilerIrValue)
      (__tl_make-array compiler_ir_types.CompilerIrValue remaining)]
    (for [offset (iterator.range 0 remaining)]
      (set!
        (array-ref slots offset)
        (compiler_ir_types.CompilerIrValue.Var (+ idx offset))))
    (compiler_ir_types.CompilerIrValueSeq slots remaining)))

(define (compiler-backend-fuse-need-disable!
  [backend-state : be_state.CompilerBackendState]) : unit
  (be_state.compiler-backend-function-state-set-bool!
    (be_state.compiler-backend-state-function-state backend-state)
    be_state.compiler-backend-function-bool-fuse-need-ready
    false))

(define (compiler-backend-addr-of-forwarding-disable!
  [backend-state : be_state.CompilerBackendState]) : unit
  (be_state.compiler-backend-function-state-set-bool!
    (be_state.compiler-backend-state-function-state backend-state)
    be_state.compiler-backend-function-bool-addr-of-forwarding-enabled
    false))

(define (compiler-backend-append-located-instr
  [buf : text_buf.TextBuf]
  [location : String]
  [head : String]
  [backend-state : be_state.CompilerBackendState]) : text_buf.TextBuf
  ;; A .loc/.cv_loc directive is metadata, not an instruction. Keep the
  ;; emergency save/restore pending until the executable head is appended.
  (text_buf.append
    (text_buf.append buf location)
    (be_scalar.compiler-backend-emergency-wrap head backend-state)))

;; GAP8: fold a single-use fused-load result straight into the consuming ALU
;; op's memory operand -- `movq (b,i,8), %t; addq %t, %acc` becomes
;; `addq (b,i,8), %acc` -- one instruction and one register shorter, exactly
;; clang's selection for reduction loops. The probe is PURE (no scavenges, so
;; a rejected fold leaks no emergency-pending registers -- the M-D lesson);
;; the emitter mirrors emit-load-from-gep's two addressing arms and appends
;; the ALU line instead of the load. The non-loaded operand lands in the ALU
;; dst's home FIRST, so the probe rejects any dst-home that aliases an
;; address operand home, and every scavenge excludes dst-home.
(defenum CompilerBackendGepLoadAluFold
  (No)
  (Some String i64 compiler_ir_types.CompilerIrValue i64))

;; Two adjacent fused loads followed by a commutative ALU op can use the same
;; two-instruction shape as clang: load one memory operand straight into the
;; result home, then consume the other as the ALU memory operand. Keep this
;; direct-only (all address components and the result already register-homed),
;; so rejecting the fold has no scavenge or emergency-save side effects.
(defenum CompilerBackendGepLoadPairAluFold
  (No)
  (Some String i64 String String i64))

(defenum CompilerBackendMaybeGepLoadPairAluDivmodEmission
  (No)
  (Some be_state.ResultCompilerBackend))

(defenum CompilerBackendMaybeGepLoadPairAluDivmodStore
  (No)
  (Some
    i64
    compiler_ir_types.CompilerIrValue
    compiler_ir_types.CompilerIrValue
    compiler_ast_types.AstType
    compiler_ir_types.CompilerIrValue
    compiler_ast_types.AstType
    i64))

(defenum CompilerBackendMaybeGepLoadPairAluEmission
  (No)
  (Some be_state.ResultCompilerBackend))

;; Follow the fused load's value forward to the instruction that consumes it,
;; stepping over the width-preserving casts TL's typed surface leaves between a
;; `.len` load and the bounds check that uses it (`%17 = cast %15 : i64 to u64`
;; with `%16 = cast %0 : i64 to u64` for the index sitting beside it). Two kinds
;; of step are admitted, and BOTH emit nothing on the machine:
;;
;;   - a size-preserving non-float cast OF the tracked value whose destination
;;     is single-use: it renames the value and is folded away with the load;
;;   - a size-preserving non-float cast of some OTHER value whose source and
;;     destination already share one register home: the allocator has made it a
;;     self-move, so skipping it neither drops work nor writes any register --
;;     in particular it cannot clobber the address registers the folded compare
;;     now reads at the consumer instead of at the load.
;;
;; Anything else ends the walk at that instruction; `fuel` bounds the scan.
;; The result carries the tracked value var and the index it stopped at.
(defenum CompilerBackendCmpFoldWalk
  (No)
  (Some i64 i64))

;; M6-A: index register operand, ok-label, resume index.
(defenum CompilerBackendGepLoadBoundsFold
  (No)
  (Some String i64 i64))

;; BE-3: the sibling word of a staged bounds fold (see the fold site): the
;; load's assembly, read through the fold's staging register, when the two
;; instructions at `at` are that shape.
(defenum CompilerBackendBoundsSibling
  (No)
  (Some String))

;; M6-B/M6-C: compare asm, true jcc, false jcc, true label, false label,
;; resume index.
(defenum CompilerBackendGepLoadCmpBranchFold
  (No)
  (Some String String String i64 i64 i64))

;; --- M6-G: a narrow element load whose only reader is its widening cast ------
;;
;; `(cast (array-ref slots i) : i64)` lowers to `Load : u8` followed by
;; `Cast u8 to i64`, and the x86 load ALREADY performs that extension: `movzbq
;; addr, %r` leaves the whole 64-bit register holding the byte. When the loaded
;; value's single reader is a compare the M6-C arm above folds the pair into a
;; `cmpb` and neither instruction survives. When it has several readers -- a
;; lexer's dispatch byte, tested against a dozen literals -- M6-C declines and
;; the pair is emitted in full: one `movzbq addr, %rax` and one `movzbq %al,
;; %r12` re-extending a register that is already extended.
;;
;; The second instruction is the whole of what this arm removes, by giving the
;; LOAD the cast's own destination register. What makes that sound is the same
;; single-use condition M6 already demands of every fold in this cluster
;; (`compiler-backend-gep-load-cmp-fold-rest` refuses a multiply-read load
;; outright): the loaded var is read by the cast and by nothing else, so its own
;; home is never observed and need not be written. The cast's destination is
;; where the value was going to end up either way.
;;
;; Rails, each mirroring the M6-C arm that reads the load's extension out of
;; `load-ty`:
;;   * the cast's source is exactly the loaded var, so no size-preserving cast
;;     crossed on the way can have flipped the signedness the width table
;;     depends on;
;;   * the cast's source width equals the load's width and their signedness
;;     agrees, so the extension the load performs IS the extension the cast
;;     asks for;
;;   * the cast widens to a full word. A narrower target would need the
;;     upper bits left alone, which a widening load does not do;
;;   * no float on any side -- those move through the SSE path, not `movzbq`;
;;   * the cast's destination has a general-register home that is not `%rbp`.
;;     A spilled destination still needs the store the ordinary path emits, and
;;     writing it here would buy nothing.
;; The address operands are read before the destination is written within one
;; instruction, so a destination that also spells the address's base or index is
;; safe; and the destination register belongs to the cast, whose live range
;; starts here, so nothing live across the pair can be homed in it.
;;
;; The M6-D staged address is taken too, on the same terms the compare arms
;; take it: a base or index the SIB slots cannot spell is materialized into the
;; LOAD destination's own register home first, and the load then reads through
;; it. That register is dead the moment the fold retires the loaded var, so
;; staging into it costs the one `movq` the unfolded path was already paying to
;; scavenge a base -- and the pair still loses its re-extension.
;;
;; destination register spelling, resume index.
(defenum CompilerBackendGepLoadWidenFold
  (No)
  (Some String i64))

(defenum CompilerBackendMaybeGepLoadCmpEmission
  (No)
  (Some be_state.ResultCompilerBackend))

;; The operand that is NOT the folded load, or No when the load is not an
;; operand at all (or sits on the right of a non-commutative op).
(defenum CompilerBackendGepRmwOther
  (No)
  (Some compiler_ir_types.CompilerIrValue))

(defenum CompilerBackendMaybeGepRmwEmission
  (No)
  (Some be_state.ResultCompilerBackend))

;; ---------------------------------------------------------------------------
;; Constant-divmod adjacent value forwarding.
;;
;; The signed literal expansion owns one non-fixed SRC register.  When its
;; dividend is the single-use result of the immediately preceding scalar op,
;; steer that producer into SRC instead of first defining a fixed %rax/%rdx
;; home.  Independently, when the divmod result has one use in the direct
;; Gep+StorePtr shape, leave the result in SRC and let the store read it there.
;; The home overrides below exist only while the fused IR bundle is emitted;
;; allocator assignments, liveness, and the IR itself remain unchanged.
(defenum CompilerBackendMaybeDivmodPolish
  (No)
  (Some be_state.ResultCompilerBackend))

(defenum CompilerBackendMaybeBitTest
  (No)
  ;; mask, count var, true label, false label, index after the branch,
  ;; the shift's dst (the register the literal-mask materialization may borrow),
  ;; whether the shift-count guard is still owed, and the shift's own type
  ;; (on the `(bit-and c 63)` path the matched instruction is the `and`)
  (Some
    be_operand.CompilerBackendBitTestMask
    i64
    i64
    i64
    i64
    i64
    bool
    compiler_ast_types.AstType))

(defenum CompilerBackendMaybeFlagsBranch
  (No)
  ;; branch condition, true label, false label, index just past the branch
  (Some compiler_ir_types.CompilerIrValue i64 i64 i64))

(define (compiler-backend-emit-private-memory-param-address
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [all-params : (& compiler_ir_types.CompilerIrParamSeq)]
  [var-id : i64]
  [addr : String]
  [backend-state : be_state.CompilerBackendState]) : String
  (let
    [home : String
      (be_scalar.compiler-backend-var-register-home
        backend-state
        assignments
        var-id)]
    (if (string.eq home "")
      (let
        [exclude : (__tl_dyn-array String)
          (be_scalar.compiler-backend-param-register-exclude
            backend-state
            all-params
            assignments)]
        [exclude-n : i64
          (be_scalar.compiler-backend-param-register-exclude-count
            backend-state
            all-params
            assignments)]
        [scratch : String
          (be_operand.compiler-backend-scavenge-pick-with-mask
            (be_state.compiler-backend-state-function-state backend-state)
            true
            0
            0
            exclude
            exclude-n
            "%r8")]
        (str_cat.str-cat
          "    leaq "
          addr
          ", "
          scratch
          "\n"
          (be_operand.compiler-backend-emit-store-var
            assignments
            var-id
            scratch
            backend-state)))
      (str_cat.str-cat "    leaq " addr ", " home "\n"))))

;; Is this stack-passed parameter an entry copy: a float homed in a frame slot?
(define (compiler-backend-param-entry-float-copy?
  [is-float : bool]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [var-id : i64]
  [backend-state : be_state.CompilerBackendState]) : bool
  (and
    is-float
    (string.eq
      (be_scalar.compiler-backend-var-register-home
        backend-state
        assignments
        var-id)
      "")))

;; Is this stack-passed parameter an integer entry copy: at most eight bytes and
;; homed in a frame slot? Copied in Phase 3 it needs a staging register while
;; every earlier parameter already holds its home; when those homes take every
;; GP register the scavenger falls back to a pinned one and overwrites that
;; parameter. As an entry copy it is staged through RAX, which no incoming
;; argument uses (compiler-backend-param-entry-memory-copy), and the load
;; widens it the way a Phase 3 load would.
(define (compiler-backend-param-entry-int-copy?
  [type-segment-bases : i64]
  [is-float : bool]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [var-id : i64]
  [ty : (& compiler_ast_types.AstType)]
  [backend-state : be_state.CompilerBackendState]) : bool
  (and
    (not is-float)
    (<= (be_operand.compiler-backend-type-size type-segment-bases ty) 8)
    (string.eq
      (be_scalar.compiler-backend-var-register-home
        backend-state
        assignments
        var-id)
      "")))

;; Append the entry copy of the float parameter `var-id` from its incoming
;; stack slot `addr` to its frame home.
(define (compiler-backend-param-entry-float-copy!
  [entry : (&mut entry be_state.CompilerBackendAsmBuf)]
  [target : be_state.CompilerBackendTarget]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [var-id : i64]
  [addr : (& addr str)]
  [ty : (& compiler_ast_types.AstType)]
  [backend-state : be_state.CompilerBackendState]) : unit
  (let
    [dst : String
      (be_scalar.compiler-backend-float-value-stack-address
        assignments
        (Var var-id)
        backend-state)]
    (unless
      (string.eq dst "")
      (be_state.compiler-backend-asm-append
        entry
        (be_scalar.compiler-backend-param-entry-memory-copy
          target
          addr
          (& dst)
          ty)))))

(define (compiler-backend-emit-param-spills-collect-group-word!
  [entry : (&mut entry be_state.CompilerBackendAsmBuf)]
  [phase1 : (&mut phase1 be_state.CompilerBackendAsmBuf)]
  [phase2 : (&mut phase2 be_calls.CompilerBackendArgMoveSeq)]
  [phase3 : (&mut phase3 be_state.CompilerBackendAsmBuf)]
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [var-id : i64]
  [word-index : i64]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]
  [stack-idx : i64]
  [vars : i64]
  [ty : compiler_ast_types.AstType]
  [program-index : be_state.CompilerBackendProgramIndex]
  [param-exclude : (& (__tl_dyn-array String))]
  [param-exclude-n : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (let
    [sse? : bool
      (be_facts.compiler-backend-group-word-sse?
        type-segment-bases
        program-index
        (& ty)
        word-index)]
    (if (be_scalar.compiler-backend-stack-call-arg-for-banks?
      target
      (Internal)
      sse?
      int-idx
      float-idx
      position)
      (let
        [asm
          (try
            (be_scalar.compiler-backend-emit-group-word-stack-param
              entry
              type-segment-bases
              target
              assignments
              var-id
              word-index
              stack-idx
              vars
              ty
              program-index
              param-exclude
              param-exclude-n
              backend-state))]
        (be_state.compiler-backend-asm-append phase3 asm)
        (Ok ""))
      (let
        [src-reg : i64
          (if sse?
            (compiler_abi.compiler-abi-float-arg-register-id
              (be_state.compiler-backend-target-abi target)
              (Internal)
              (be_facts.compiler-backend-call-bank-index
                target
                (Internal)
                float-idx
                position))
            (compiler_abi.compiler-abi-gp-arg-register-id
              (be_state.compiler-backend-target-abi target)
              (Internal)
              (be_facts.compiler-backend-call-bank-index
                target
                (Internal)
                int-idx
                position)))]
        (if (= src-reg compiler_abi.compiler-reg-id-invalid)
          (Err
            (box
              (compiler_diagnostic.compiler-diagnostic-at-start
                ""
                "backend: too many params")))
          (let
            [dst-reg : i64
              (match (be_operand.compiler-backend-emit-assignment-lookup
                backend-state
                assignments
                var-id)
                [(Some location)
                  (match location
                    [(RegisterPair r0 r1)
                      (if (= word-index 0)
                        r0
                        r1)]
                    [_ compiler_abi.compiler-reg-id-invalid])]
                [(No) compiler_abi.compiler-reg-id-invalid])]
            (if (not (= dst-reg compiler_abi.compiler-reg-id-invalid))
              (begin
                (be_calls.compiler-backend-arg-move-push!
                  phase2
                  (be_calls.CompilerBackendArgMove.BackendArgMove
                    dst-reg
                    (be_calls.CompilerBackendArgMoveSource.BackendArgMoveReg
                      src-reg)))
                (Ok ""))
              (let
                [asm
                  (try
                    (be_scalar.compiler-backend-emit-group-word-store
                      type-segment-bases
                      assignments
                      var-id
                      word-index
                      (compiler_abi.compiler-abi-register-spelling src-reg)
                      vars
                      ty
                      program-index
                      backend-state))]
                (be_state.compiler-backend-asm-append phase1 asm)
                (Ok "")))))))))

(define (compiler-backend-bool-type?
  [type-segment-bases : i64]
  [ty : (& compiler_ast_types.AstType)]) : bool
  (match ty
    [(Bool) true]
    [(or (Region _ inner) (Invalidate _ inner))
      (let
        [inner-ty : compiler_ast_types.AstType
          (compiler_ast_types.ast-type-segment-bases-get
            type-segment-bases
            inner)]
        (compiler-backend-bool-type? type-segment-bases (& inner-ty)))]
    [_ false]))

(define (compiler-backend-emit-param-spills-from
  [entry : (&mut entry be_state.CompilerBackendAsmBuf)]
  [phase1 : (&mut phase1 be_state.CompilerBackendAsmBuf)]
  [phase2 : (&mut phase2 be_calls.CompilerBackendArgMoveSeq)]
  [phase3 : (&mut phase3 be_state.CompilerBackendAsmBuf)]
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [all-params : (& compiler_ir_types.CompilerIrParamSeq)]
  [params : (& compiler_ir_types.CompilerIrParamSeq)]
  [param-index : i64]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]
  [stack-idx : i64]
  [narrow-bool? : bool]
  [program-index : be_state.CompilerBackendProgramIndex]
  [vars : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (if (>= param-index params.len)
    (Ok "")
    (match (compiler_ir_types.compiler-ir-param-seq-borrow params param-index)
      [(Param _ ty var-id)
        (let
          [is-float : bool (be_operand.compiler-backend-float-type? (& ty))]
          [next-int : i64
            (if is-float
              int-idx
              (+ int-idx 1))]
          [next-float : i64
            (if is-float
              (+ float-idx 1)
              float-idx)]
          [private-memory-size : i64
            (be_facts.compiler-backend-abi-memory-size
              type-segment-bases
              (deref (& ty)))]
          (cond
            [(and
              (be_state.compiler-backend-target-sysv-aggregates?
                target
                (Internal))
              (> private-memory-size 0))
              (be_state.compiler-backend-asm-append
                phase3
                (compiler-backend-emit-private-memory-param-address
                  assignments
                  all-params
                  var-id
                  (be_operand.compiler-backend-frame-offset-with-backend-state
                    backend-state
                    (be_facts.compiler-backend-incoming-stack-arg-offset
                      target
                      stack-idx))
                  backend-state))
              (compiler-backend-emit-param-spills-from
                entry
                phase1
                phase2
                phase3
                type-segment-bases
                target
                assignments
                all-params
                params
                (+ param-index 1)
                int-idx
                float-idx
                (+ position 1)
                (+
                  stack-idx
                  (be_calls.compiler-backend-stack-slots-for-size
                    private-memory-size))
                narrow-bool?
                program-index
                vars
                backend-state)]
            [(be_facts.compiler-backend-group-type?
                type-segment-bases
                program-index
                (& ty))
              (let
                [linux-group-fits : bool
                  (be_calls.compiler-backend-linux-group-register-banks-fit?
                    type-segment-bases
                    target
                    (Internal)
                    program-index
                    (& (deref (& ty)))
                    int-idx
                    float-idx
                    position)]
                [param-exclude : (__tl_dyn-array String)
                  (be_scalar.compiler-backend-param-register-exclude
                    backend-state
                    all-params
                    assignments)]
                [param-exclude-n : i64
                  (be_scalar.compiler-backend-param-register-exclude-count
                    backend-state
                    all-params
                    assignments)]
                [w0-sse : bool
                  (be_facts.compiler-backend-group-word-sse?
                    type-segment-bases
                    program-index
                    (& ty)
                    0)]
                [w0-stack : bool
                  (be_scalar.compiler-backend-stack-call-arg-for-banks?
                    target
                    (Internal)
                    w0-sse
                    int-idx
                    float-idx
                    position)]
                [int1 : i64
                  (if w0-sse
                    int-idx
                    (+ int-idx 1))]
                [float1 : i64
                  (if w0-sse
                    (+ float-idx 1)
                    float-idx)]
                [stack1 : i64
                  (if w0-stack
                    (+ stack-idx 1)
                    stack-idx)]
                [w1-sse : bool
                  (be_facts.compiler-backend-group-word-sse?
                    type-segment-bases
                    program-index
                    (& ty)
                    1)]
                [w1-stack : bool
                  (be_scalar.compiler-backend-stack-call-arg-for-banks?
                    target
                    (Internal)
                    w1-sse
                    int1
                    float1
                    (+ position 1))]
                (if (and
                  (be_state.compiler-backend-target-sysv-aggregates?
                    target
                    (Internal))
                  (not linux-group-fits))
                  (let
                    [head0
                      (try
                        (be_scalar.compiler-backend-emit-group-word-stack-param
                          entry
                          type-segment-bases
                          target
                          assignments
                          var-id
                          0
                          stack-idx
                          vars
                          (deref (& ty))
                          program-index
                          (& param-exclude)
                          param-exclude-n
                          backend-state))]
                    [head1
                      (try
                        (be_scalar.compiler-backend-emit-group-word-stack-param
                          entry
                          type-segment-bases
                          target
                          assignments
                          var-id
                          1
                          (+ stack-idx 1)
                          vars
                          ty
                          program-index
                          param-exclude
                          param-exclude-n
                          backend-state))]
                    (be_state.compiler-backend-asm-append phase3 head0)
                    (be_state.compiler-backend-asm-append phase3 head1)
                    (compiler-backend-emit-param-spills-from
                      entry
                      phase1
                      phase2
                      phase3
                      type-segment-bases
                      target
                      assignments
                      all-params
                      params
                      (+ param-index 1)
                      int-idx
                      float-idx
                      (+ position 2)
                      (+ stack-idx 2)
                      narrow-bool?
                      program-index
                      vars
                      backend-state))
                  (let
                    [_w0
                      (try
                        (compiler-backend-emit-param-spills-collect-group-word!
                          entry
                          phase1
                          phase2
                          phase3
                          type-segment-bases
                          target
                          assignments
                          var-id
                          0
                          int-idx
                          float-idx
                          position
                          stack-idx
                          vars
                          (deref (& ty))
                          program-index
                          (& param-exclude)
                          param-exclude-n
                          backend-state))]
                    [_w1
                      (try
                        (compiler-backend-emit-param-spills-collect-group-word!
                          entry
                          phase1
                          phase2
                          phase3
                          type-segment-bases
                          target
                          assignments
                          var-id
                          1
                          int1
                          float1
                          (+ position 1)
                          stack1
                          vars
                          ty
                          program-index
                          param-exclude
                          param-exclude-n
                          backend-state))]
                    (compiler-backend-emit-param-spills-from
                      entry
                      phase1
                      phase2
                      phase3
                      type-segment-bases
                      target
                      assignments
                      all-params
                      params
                      (+ param-index 1)
                      (if w1-sse
                        int1
                        (+ int1 1))
                      (if w1-sse
                        (+ float1 1)
                        float1)
                      (+ position 2)
                      (if w1-stack
                        (+ stack1 1)
                        stack1)
                      narrow-bool?
                      program-index
                      vars
                      backend-state))))]
            [else
              (if (be_scalar.compiler-backend-stack-call-arg-for-banks?
                target
                (Internal)
                is-float
                int-idx
                float-idx
                position)
                (let
                  [incoming-offset : i64
                    (be_facts.compiler-backend-incoming-stack-arg-offset
                      target
                      stack-idx)]
                  [direct-home? : bool
                    (match (be_operand.compiler-backend-emit-assignment-lookup
                      backend-state
                      assignments
                      var-id)
                      [(Some location)
                        (match location
                          [(Spill offset) (= offset incoming-offset)]
                          [_ false])]
                      [(No) false])]
                  (if direct-home?
                    unit
                    (let
                      [addr : String
                        (be_operand.compiler-backend-frame-offset-with-backend-state
                          backend-state
                          incoming-offset)]
                      [entry-copy? : bool
                        (compiler-backend-param-entry-float-copy?
                          is-float
                          assignments
                          var-id
                          backend-state)]
                      (cond
                        [entry-copy?
                          (compiler-backend-param-entry-float-copy!
                            entry
                            target
                            assignments
                            var-id
                            addr
                            ty
                            backend-state)]
                        [(compiler-backend-param-entry-int-copy?
                          type-segment-bases
                          is-float
                          assignments
                          var-id
                          (& ty)
                          backend-state)
                          (be_state.compiler-backend-asm-append
                            entry
                            (be_scalar.compiler-backend-emit-load-memory-to-reg
                              type-segment-bases
                              addr
                              (& ty)
                              "%rax"))
                          (be_operand.compiler-backend-emit-store-var-into
                            entry
                            assignments
                            var-id
                            "%rax"
                            backend-state)]
                        [else
                          (let
                            [exclude-n : i64
                              (be_scalar.compiler-backend-param-register-exclude-count
                                backend-state
                                all-params
                                assignments)]
                            [exclude : (__tl_dyn-array String)
                              (be_scalar.compiler-backend-param-register-exclude
                                backend-state
                                all-params
                                assignments)]
                            (be_state.compiler-backend-asm-append
                              phase3
                              (if is-float
                                (be_scalar.compiler-backend-emit-load-float-address-to-var
                                  assignments
                                  var-id
                                  addr
                                  ty
                                  ""
                                  backend-state)
                                (be_scalar.compiler-backend-emit-load-scalar-address-to-var
                                  type-segment-bases
                                  assignments
                                  var-id
                                  addr
                                  ty
                                  (& exclude)
                                  exclude-n
                                  (be_operand.compiler-backend-scavenge-pick-with-mask
                                    (be_state.compiler-backend-state-function-state
                                      backend-state)
                                    true
                                    0
                                    0
                                    exclude
                                    exclude-n
                                    "%r8")
                                  backend-state))))])))
                  (compiler-backend-emit-param-spills-from
                    entry
                    phase1
                    phase2
                    phase3
                    type-segment-bases
                    target
                    assignments
                    all-params
                    params
                    (+ param-index 1)
                    next-int
                    next-float
                    (+ position 1)
                    (+ stack-idx 1)
                    narrow-bool?
                    program-index
                    vars
                    backend-state))
                (let
                  [src-reg : i64
                    (if is-float
                      (compiler_abi.compiler-abi-float-arg-register-id
                        (be_state.compiler-backend-target-abi target)
                        (Internal)
                        (be_facts.compiler-backend-call-bank-index
                          target
                          (Internal)
                          float-idx
                          position))
                      (compiler_abi.compiler-abi-gp-arg-register-id
                        (be_state.compiler-backend-target-abi target)
                        (Internal)
                        (be_facts.compiler-backend-call-bank-index
                          target
                          (Internal)
                          int-idx
                          position)))]
                  (if (= src-reg compiler_abi.compiler-reg-id-invalid)
                    (Err
                      (box
                        (compiler_diagnostic.compiler-diagnostic-at-start
                          ""
                          "backend: too many params")))
                    (let
                      [dst-reg : i64
                        (match (be_operand.compiler-backend-emit-assignment-lookup
                          backend-state
                          assignments
                          var-id)
                          [(Some location)
                            (match location
                              [(Register home) home]
                              [_ compiler_abi.compiler-reg-id-invalid])]
                          [(No) compiler_abi.compiler-reg-id-invalid])]
                      (when
                        (and
                          narrow-bool?
                          (compiler-backend-bool-type?
                            type-segment-bases
                            (& ty)))
                        (let
                          [src-spelling : String
                            (compiler_abi.compiler-abi-register-spelling
                              src-reg)]
                          (be_state.compiler-backend-asm-append
                            entry
                            (str_cat.str-cat
                              "    movzbl "
                              (be_scalar.compiler-backend-register-part
                                (& src-spelling)
                                1)
                              ", "
                              (be_scalar.compiler-backend-register-part
                                (& src-spelling)
                                4)
                              "\n"))))
                      (if (not (= dst-reg compiler_abi.compiler-reg-id-invalid))
                        (be_calls.compiler-backend-arg-move-push!
                          phase2
                          (be_calls.CompilerBackendArgMove.BackendArgMove
                            dst-reg
                            (be_calls.CompilerBackendArgMoveSource.BackendArgMoveReg
                              src-reg)))
                        (be_state.compiler-backend-asm-append
                          phase1
                          (be_operand.compiler-backend-emit-store-typed-var
                            assignments
                            var-id
                            (compiler_abi.compiler-abi-register-spelling
                              src-reg)
                            ty
                            backend-state)))
                      (compiler-backend-emit-param-spills-from
                        entry
                        phase1
                        phase2
                        phase3
                        type-segment-bases
                        target
                        assignments
                        all-params
                        params
                        (+ param-index 1)
                        next-int
                        next-float
                        (+ position 1)
                        stack-idx
                        narrow-bool?
                        program-index
                        vars
                        backend-state)))))]))])))

;; The moves of `moves` whose destination is an XMM register, or is not. Entry
;; moves never cross banks: only non-SSE groups get a GP pair.
(define (compiler-backend-arg-moves-to-bank
  [moves : (& be_calls.CompilerBackendArgMoveSeq)]
  [xmm? : bool]) : be_calls.CompilerBackendArgMoveSeq
  (let
    [out : be_calls.CompilerBackendArgMoveSeq
      (be_calls.compiler-backend-arg-move-seq-with-capacity moves.len)]
    (for [index (iterator.range 0 moves.len)]
      (match (& (array-ref moves.slots index))
        [(BackendArgMove dest _)
          (when
            (= xmm? (compiler_abi.compiler-abi-xmm-register-id? dest))
            (be_calls.compiler-backend-arg-move-push!
              (&mut out)
              (array-ref moves.slots index)))]))
    out))

;; Copy the incoming `params`, an in-order subset of `all-params` holding every
;; ordinary argument, to their homes. `before` runs ahead of the copies of
;; register arguments. A nonempty `special` runs once every frame and XMM home
;; is written and before any GP home is. The homes of `all-params` stay off
;; limits as staging registers.
(define (compiler-backend-emit-param-spills-around
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [all-params : (& compiler_ir_types.CompilerIrParamSeq)]
  [params : (& compiler_ir_types.CompilerIrParamSeq)]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]
  [stack-idx : i64]
  [narrow-bool? : bool]
  [special : (& str)]
  [program-index : be_state.CompilerBackendProgramIndex]
  [vars : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (let
    ;; The walk's entry copies (compiler-backend-param-entry-memory-copy) run
    ;; ahead of every other parameter copy. Then Phase 1 saves incoming register
    ;; params destined for memory slots, Phase 2 moves incoming register params
    ;; destined for registers/pairs via the parallel-move scheduler, and Phase 3
    ;; loads incoming stack params and private-memory param addresses.
    [entry : be_state.CompilerBackendAsmBuf
      (be_state.compiler-backend-asm-buf-with-capacity 0)]
    [phase1 : be_state.CompilerBackendAsmBuf
      (be_state.compiler-backend-asm-buf-with-capacity 0)]
    [phase2 : be_calls.CompilerBackendArgMoveSeq
      (be_calls.compiler-backend-arg-move-seq-with-capacity 0)]
    [phase3 : be_state.CompilerBackendAsmBuf
      (be_state.compiler-backend-asm-buf-with-capacity 0)]
    [_collected
      (try
        (compiler-backend-emit-param-spills-from
          (&mut entry)
          (&mut phase1)
          (&mut phase2)
          (&mut phase3)
          type-segment-bases
          target
          assignments
          all-params
          params
          0
          int-idx
          float-idx
          position
          stack-idx
          narrow-bool?
          program-index
          vars
          backend-state))]
    [split? : bool (not (string.eq special ""))]
    [xmm-asm
      (try
        (if split?
          (be_calls.compiler-backend-emit-entry-reg-moves
            assignments
            (compiler-backend-arg-moves-to-bank (& phase2) true)
            backend-state)
          (be_state.ResultCompilerBackend.Ok "")))]
    [phase2-asm
      (try
        (if (= phase2.len 0)
          (be_state.ResultCompilerBackend.Ok "")
          (be_calls.compiler-backend-emit-entry-reg-moves
            assignments
            (if split?
              (compiler-backend-arg-moves-to-bank (& phase2) false)
              phase2)
            backend-state)))]
    (Ok
      (str_cat.str-cat
        (be_state.compiler-backend-asm-buf-finish (& entry))
        (be_state.compiler-backend-asm-buf-finish (& phase1))
        xmm-asm
        special
        phase2-asm
        (be_state.compiler-backend-asm-buf-finish (& phase3))))))

(define (compiler-backend-emit-param-spills
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [assignments : compiler_regalloc.CompilerRegAssignmentTable]
  [params : (& compiler_ir_types.CompilerIrParamSeq)]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]
  [stack-idx : i64]
  [narrow-bool? : bool]
  [program-index : be_state.CompilerBackendProgramIndex]
  [vars : i64]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (compiler-backend-emit-param-spills-around
    type-segment-bases
    target
    assignments
    params
    params
    int-idx
    float-idx
    position
    stack-idx
    narrow-bool?
    ""
    program-index
    vars
    backend-state))

;; ============================================================================
;; GAP9: gep displacement folding (codegen phase 9 / P7a).
;;
;; The optimizer's affine rebase (phase 6) leaves unrolled loop bodies
;; addressing arrays with PARALLEL offset vars -- `i1 = i + 1; i2 = i + 2;
;; i3 = i + 3` -- each materialized as a leaq/addq and consumed as a Gep
;; index. clang folds the constant into the addressing displacement instead:
;; `addq 8(%rax,%r13,8), %r14`, no offset materialization at all.
;;
;; This pre-pass runs on the function's blocks BEFORE the register plan is
;; computed, so liveness and allocation see the folded program (the shared
;; base counter stays live through the folded uses; the offset vars vanish
;; and stop costing registers):
;;   * candidate: `dst = Add (Var j) (I64 k)` (either operand order) at
;;     64-bit int type, dst defined exactly once in the function, k != 0
;;     and |k| small;
;;   * every use of dst (function-wide use counts) must be the INDEX operand
;;     of a Gep in the SAME BLOCK after the add, whose own dst is single-def
;;     and whose byte displacement k*type-size stays small. Any other use --
;;     another block, a bounds check, a phi input, a store value, a gep
;;     BASE -- keeps the add;
;;   * no def of j between the add and the last folded gep (linear in-block
;;     execution then guarantees the gep reads the same j the add read), and
;;     j is not address-taken in the function (a store or call through &j
;;     redefines it without a direct def);
;;   * a candidate whose base j is ITSELF an elided candidate is dropped
;;     (its add is deleted, so the value would never exist).
;; The rewrite deletes the add, retargets the gep's index operand to j, and
;; records the byte displacement in the per-function ordinal-indexed side
;; table described below (walk order, one entry per Gep -- NOT keyed by gep
;; dst: the later register rewrites renumber vars). Emission threads the
;; displacement into the two bottom-most address builders, so every addressing
;; form -- SIB, staged non-SIB, spilled-operand fallbacks -- applies it exactly
;; once.
(defenum CompilerBackendMaybeVarImm
  (No)
  (Some i64 i64))

;; Everything the layout reads about one function: the CFG in index space, the
;; loop tree, and the order under construction.
(defstruct CompilerBackendPlacement
  (count i64)
  (term-kind (__tl_dyn-array i64))
  (succ-off (__tl_dyn-array i64))
  (succ-buf (__tl_dyn-array i64))
  ;; innermost loop header of each block, or -1: what keeps a rotation's cut
  ;; point out of a nested loop's run
  (inner (__tl_dyn-array i64))
  (order (__tl_dyn-array i64))
  (pos (__tl_dyn-array i64))
  (scratch (__tl_dyn-array i64))
  ;; one loop's blocks, header first, copied out of the nest's shared member
  ;; buffer before the next stamped walk overwrites it
  (members (__tl_dyn-array i64))
  ;; per block: `gather!` moved it into its loop's run from where the front
  ;; end left it, so rotation does not read its index as its original position
  (gathered (__tl_dyn-array bool))
  ;; Function-local dense slots for raw IR variable identities. Derived
  ;; symbols occupy a fixed high domain, so their raw values must never size or
  ;; index the stamp arrays below.
  (vars backend_label_i64_map.Map)
  ;; per-variable stamps for the trip-count admission
  (variant (__tl_dyn-array i64))
  (iv (__tl_dyn-array i64))
  (phis (__tl_dyn-array i64)))

(defenum CompilerBackendMaybePlacement
  (No)
  (Some CompilerBackendPlacement))

(define (compiler-backend-clear-function-emit-state!
  [backend-state : be_state.CompilerBackendState]) : unit
  ;; Scratch-backed function state is retired before the caller-global
  ;; sentinels below are cleared. Do not recreate a lazy compatibility state
  ;; in the long-lived caller arena merely to reset an already-retired owner.
  (when
    (be_state.compiler-backend-state-function-state-active? backend-state)
    (compiler-backend-addr-of-forwarding-disable! backend-state)
    (be_facts.compiler-backend-group-vars-disable! backend-state)
    (compiler-backend-fuse-need-disable! backend-state))
  (be_facts.compiler-backend-clear-function-owned-state! backend-state))

(define (compiler-backend-clear-scratch-escaped-emit-state!
  [backend-state : be_state.CompilerBackendState]) : unit
  (compiler-backend-clear-function-emit-state! backend-state)
  unit)

;; Program-wide cold callee set. Stays empty with zero allocations whenever a
;; program has no `is_cold` functions or externs.
(define compiler-backend-program-has-cold? : bool
  false)
(define compiler-backend-cold-callees : (__tl_dyn-array
    backend_label_i64_map.Map)
  (__tl_make-array (backend_label_i64_map.with-capacity 0)))

(define (compiler-backend-cold-callees-install!
  [functions : (& compiler_ir_types.CompilerIrFunctionSeq)]
  [externs : (& compiler_ir_types.CompilerIrExternSeq)]) : unit
  (let
    [out : backend_label_i64_map.Map
      (compiler_ir_types.compiler-ir-cold-callees-build functions externs)]
    (if (> (backend_label_i64_map.len (& out)) 0)
      (begin
        (set! compiler-backend-program-has-cold? true)
        (set! (array-ref compiler-backend-cold-callees 0) out))
      (set! compiler-backend-program-has-cold? false))))

(define (compiler-backend-cold-callees-clear!) : unit
  (when
    compiler-backend-program-has-cold?
    (set! compiler-backend-program-has-cold? false)
    (set!
      (array-ref compiler-backend-cold-callees 0)
      (backend_label_i64_map.with-capacity 0))))

(define (compiler-backend-cold-block-labels
  [blocks : (& compiler_ir_types.CompilerIrBlockList)]) : (__tl_dyn-array i64)
  (if (not compiler-backend-program-has-cold?)
    (__tl_make-array i64 0)
    (compiler_ir_types.compiler-ir-cold-block-labels
      blocks
      (& (array-ref compiler-backend-cold-callees 0)))))

;; ============================================================================
;; Bottom-up IPRA: Tarjan SCC emission order + 100%-sound final-text
;; physical GP/XMM clobber scanner + caller-side arg/ret/staging mask builder.
;; ============================================================================
(defstruct CompilerBackendIpraSccPlan
  (order (__tl_dyn-array i64))
  (scc-starts (__tl_dyn-array i64))
  (scc-ends (__tl_dyn-array i64))
  (scc-max-callee (__tl_dyn-array i64))
  (scc-count i64)
  (scc-id (__tl_dyn-array i64))
  (has-caller (__tl_dyn-array bool))
  (has-tail-indirect (__tl_dyn-array bool)))

(define (compiler-backend-ipra-build-scc
  [functions : (& functions compiler_ir_types.CompilerIrFunctionSeq)]) : CompilerBackendIpraSccPlan
  (let
    [n : i64 (compiler_ir_types.compiler-ir-function-seq-count functions)]
    (if (<= n 0)
      (CompilerBackendIpraSccPlan
        (__tl_make-array i64 0)
        (__tl_make-array i64 0)
        (__tl_make-array i64 0)
        (__tl_make-array i64 0)
        0
        (__tl_make-array i64 0)
        (__tl_make-array bool 0)
        (__tl_make-array bool 0))
      (let
        [name-to-idx : backend_label_i64_map.Map
          (backend_label_i64_map.with-capacity
            (if (< n 8)
              8
              n))]
        [has-caller : (__tl_dyn-array bool) (__tl_make-array bool n)]
        [has-tail-indirect : (__tl_dyn-array bool) (__tl_make-array bool n)]
        [fn-cold : (__tl_dyn-array bool) (__tl_make-array bool n)]
        [last-seen : (__tl_dyn-array i64) (__tl_make-array i64 n)]
        [edge-bucket : (__tl_dyn-array i64) (__tl_make-array i64 n)]
        [row : (__tl_dyn-array i64) (__tl_make-array i64 n)]
        (for [i (iterator.range 0 n)]
          (set! (array-ref last-seen i) -1)
          (match (& (array-ref functions.slots i))
            [(Function fname _ _ _ _ _ cold?)
              (backend_label_i64_map.insert-ref! (&mut name-to-idx) fname i)
              (set! (array-ref fn-cold i) cold?)]))
        (let
          [csr-start : (__tl_dyn-array i64) (__tl_make-array i64 (+ n 1))]
          [csr-cap : i64 (+ (* n 4) 16)]
          [csr-to : (__tl_dyn-array i64) (__tl_make-array i64 csr-cap)]
          [csr-len : i64 0]
          ;; Single-pass CSR ordered [cold, warm-once, warm-hot] per row.
          (for [u (iterator.range 0 n)]
            (set! (array-ref csr-start u) csr-len)
            (let
              [rlen : i64 0]
              [mark : arena.ArenaMark (arena.mark)]
              (match (& (array-ref functions.slots u))
                [(Function _ _ _ _ blocks _ _)
                  (match (& blocks)
                    [(Array bseq)
                      (let
                        [bc : i64
                          (compiler_ir_types.compiler-ir-block-seq-count bseq)]
                        [cl : (__tl_dyn-array i64)
                          (if (and (>= bc 2) (not (array-ref fn-cold u)))
                            (compiler-backend-cold-block-labels blocks)
                            (__tl_make-array i64 0))]
                        [clen : i64 (array-length (& cl))]
                        [dp : (__tl_dyn-array i64)
                          (if (>= bc 2)
                            (compiler_regalloc.compiler-reg-function-loop-depths
                              blocks)
                            (__tl_make-array i64 0))]
                        [dlen : i64 (array-length (& dp))]
                        [ci : i64 0]
                        (for [bi (iterator.range 0 bc)]
                          (match (compiler_ir_types.compiler-ir-block-seq-borrow
                            bseq
                            bi)
                            [(Block lbl iseq)
                              (when
                                (and
                                  (= bi 0)
                                  (> clen 0)
                                  (= (array-ref cl 0) lbl))
                                (set! clen 0))
                              (let
                                [bc? : bool
                                  (and (< ci clen) (= (array-ref cl ci) lbl))]
                                [bl? : bool
                                  (and (< bi dlen) (> (array-ref dp bi) 0))]
                                (when bc? (+= ci 1))
                                (for [ii (iterator.range 0 iseq.len)]
                                  (match (compiler_ir_types.compiler-ir-instr-seq-borrow
                                    iseq
                                    ii)
                                    [(or (Call _ callee _ _)
                                         (TailCall callee _ _))
                                      (let
                                        [v : i64
                                          (backend_label_i64_map.get-value-or
                                            (& name-to-idx)
                                            callee
                                            -1)]
                                        (when
                                          (>= v 0)
                                          (when
                                            (!= v u)
                                            (set! (array-ref has-caller v) true))
                                          (when
                                            (!= (array-ref last-seen v) u)
                                            (set! (array-ref last-seen v) u)
                                            (set! (array-ref row rlen) v)
                                            (+= rlen 1)
                                            (set! (array-ref edge-bucket v) 0))
                                          (+=
                                            (array-ref edge-bucket v)
                                            (cond
                                              [(or (array-ref fn-cold v) bc?) 0]
                                              [bl? 2]
                                              [else 1]))))]
                                    [(TailCallIndirect _ _ _)
                                      (set!
                                        (array-ref has-tail-indirect u)
                                        true)]
                                    [_ unit])))])))])])
              (unsafe
                (arena.rewind mark))
              (when
                (> (+ csr-len rlen) csr-cap)
                (while (< csr-cap (+ csr-len rlen))
                  (set! csr-cap (* csr-cap 2)))
                (let
                  [grown : (__tl_dyn-array i64) (__tl_make-array i64 csr-cap)]
                  (for [k (iterator.range 0 csr-len)]
                    (set! (array-ref grown k) (array-ref csr-to k)))
                  (set! csr-to grown)))
              (for [b (iterator.range 0 3)]
                (for [k (iterator.range 0 rlen)]
                  (let
                    [v : i64 (array-ref row k)]
                    (when
                      (if (= b 2)
                        (>= (array-ref edge-bucket v) 2)
                        (= (array-ref edge-bucket v) b))
                      (set! (array-ref csr-to csr-len) v)
                      (+= csr-len 1)))))))
          (set! (array-ref csr-start n) csr-len)
          ;; Iterative Tarjan SCC in deterministic 0..n-1 root & bucketed order.
          (let
            [disc : (__tl_dyn-array i64) (__tl_make-array i64 n)]
            [low : (__tl_dyn-array i64) (__tl_make-array i64 n)]
            [on-stack : (__tl_dyn-array bool) (__tl_make-array bool n)]
            [tstack : (__tl_dyn-array i64) (__tl_make-array i64 n)]
            [tstop : i64 0]
            [dfs-node : (__tl_dyn-array i64) (__tl_make-array i64 n)]
            [dfs-edge : (__tl_dyn-array i64) (__tl_make-array i64 n)]
            [dtop : i64 0]
            [timer : i64 0]
            [order : (__tl_dyn-array i64) (__tl_make-array i64 n)]
            [order-len : i64 0]
            [scc-starts : (__tl_dyn-array i64) (__tl_make-array i64 n)]
            [scc-ends : (__tl_dyn-array i64) (__tl_make-array i64 n)]
            [scc-id : (__tl_dyn-array i64) (__tl_make-array i64 n)]
            [scc-count : i64 0]
            (for [i (iterator.range 0 n)]
              (set! (array-ref disc i) -1)
              (set! (array-ref scc-id i) -1))
            ;; Warm-first Tarjan DFS roots in deterministic IR order so warm
            ;; call graphs stay contiguous with their callees before cold roots.
            (for [cold-pass (iterator.range 0 2)]
              (for [root (iterator.range 0 n)]
                (when
                  (and
                    (< (array-ref disc root) 0)
                    (or
                      (= cold-pass 1)
                      (match (& (array-ref functions.slots root))
                        [(Function _ _ _ _ _ _ cold?) (not cold?)])))
                  (set! (array-ref disc root) timer)
                  (set! (array-ref low root) timer)
                  (+= timer 1)
                  (set! (array-ref tstack tstop) root)
                  (+= tstop 1)
                  (set! (array-ref on-stack root) true)
                  (set! (array-ref dfs-node dtop) root)
                  (set! (array-ref dfs-edge dtop) (array-ref csr-start root))
                  (+= dtop 1)
                  (while (> dtop 0)
                    (let
                      [frame : i64 (- dtop 1)]
                      [u : i64 (array-ref dfs-node frame)]
                      [ei : i64 (array-ref dfs-edge frame)]
                      [eend : i64 (array-ref csr-start (+ u 1))]
                      (if (< ei eend)
                        (let
                          [v : i64 (array-ref csr-to ei)]
                          (set! (array-ref dfs-edge frame) (+ ei 1))
                          (if (< (array-ref disc v) 0)
                            (begin
                              (set! (array-ref disc v) timer)
                              (set! (array-ref low v) timer)
                              (+= timer 1)
                              (set! (array-ref tstack tstop) v)
                              (+= tstop 1)
                              (set! (array-ref on-stack v) true)
                              (set! (array-ref dfs-node dtop) v)
                              (set!
                                (array-ref dfs-edge dtop)
                                (array-ref csr-start v))
                              (+= dtop 1))
                            (when
                              (and
                                (array-ref on-stack v)
                                (< (array-ref disc v) (array-ref low u)))
                              (set! (array-ref low u) (array-ref disc v)))))
                        (begin
                          (-= dtop 1)
                          (when
                            (> dtop 0)
                            (let
                              [parent : i64 (array-ref dfs-node (- dtop 1))]
                              (when
                                (< (array-ref low u) (array-ref low parent))
                                (set! (array-ref low parent) (array-ref low u)))))
                          (when
                            (= (array-ref low u) (array-ref disc u))
                            (let
                              [s-start : i64 order-len]
                              (while true
                                (-= tstop 1)
                                (let
                                  [w : i64 (array-ref tstack tstop)]
                                  (set! (array-ref on-stack w) false)
                                  (set! (array-ref scc-id w) scc-count)
                                  (set! (array-ref order order-len) w)
                                  (+= order-len 1)
                                  (when (= w u) (break))))
                              (set! (array-ref scc-starts scc-count) s-start)
                              (set! (array-ref scc-ends scc-count) order-len)
                              (+= scc-count 1))))))))))
            ;; Tarjan DFS postorder already emits callees before callers (sv < s)
            ;; with call-graph locality. Record each SCC's highest cross-SCC
            ;; callee index so streaming batches can extend across independent
            ;; consecutive SCCs in O(1) per SCC.
            (let
              [scc-max-callee : (__tl_dyn-array i64)
                (__tl_make-array i64 scc-count)]
              (for [s (iterator.range 0 scc-count)]
                (let
                  [mc : i64 -1]
                  [lo : i64 (array-ref scc-starts s)]
                  [hi : i64 (array-ref scc-ends s)]
                  (for [pos (iterator.range lo hi)]
                    (let
                      [u : i64 (array-ref order pos)]
                      [eb : i64 (array-ref csr-start u)]
                      [ee : i64 (array-ref csr-start (+ u 1))]
                      (for [ei (iterator.range eb ee)]
                        (let
                          [sv : i64 (array-ref scc-id (array-ref csr-to ei))]
                          (when (and (!= sv s) (> sv mc)) (set! mc sv))))))
                  (set! (array-ref scc-max-callee s) mc)))
              (CompilerBackendIpraSccPlan
                order
                scc-starts
                scc-ends
                scc-max-callee
                scc-count
                scc-id
                has-caller
                has-tail-indirect))))))))

(define (compiler-backend-ipra-callee-eligible?
  [backend-state : be_state.CompilerBackendState]
  [program-index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : bool
  (and
    (compiler_abi.compiler-abi-internal?
      (compiler_regalloc.compiler-reg-direct-call-convention name))
    (not (be_operand.compiler-backend-index-c-export? program-index name))
    (not
      (be_scalar.compiler-backend-optional-runtime-function? backend-state name))
    (not (cbi.compiler-builtin-backend-tl-alloc-id? name))
    (!= name cbi.compiler-builtin-id-tl-alloc-global)
    (not (be_calls.compiler-backend-tls-current-arena-call-id? name))
    (let
      [sym : String
        (be_state.compiler-backend-symbol-text-index program-index name)]
      (and
        (not (string.eq (& sym) "main"))
        (not (string.eq (& sym) "tl_alloc"))
        (not (string.eq (& sym) "tl_alloc_global"))
        (not (string.eq (& sym) "tl_zero_bytes"))
        (string.eq
          (be_facts.compiler-backend-inline-memory-helper program-index name)
          "")))))

;; Compute caller-side callsite arg-marshalling + return + staging scratch
;; clobber mask packed as `(gp | (xmm << 16))` for an Internal callee.
;; Kept separate from callee body clobbers so unused arg registers stay free
;; when safe while staging scratch registers are never clobbered.
(define (compiler-backend-ipra-callee-callsite-mask
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [program-index : be_state.CompilerBackendProgramIndex]
  [func : (& func compiler_ir_types.CompilerIrFunction)]) : i64
  (let
    [policy : be_state.CompilerBackendTargetPolicy
      (be_state.compiler-backend-target-policy-new target)]
    [windows? : bool policy.windows]
    [abi : compiler_abi.CompilerRegTargetAbi policy.abi]
    [full-gp : i64 (compiler_regalloc.compiler-reg-abi-caller-saved-gp-mask)]
    [full-xmm : i64
      (compiler_regalloc.compiler-reg-abi-caller-saved-xmm-mask abi)]
    (match func
      [(Function _ params ret-ty _ _ _ _)
        (let
          ;; Reserve %rax (bit 0) at every callsite so the -O2 peephole's
          ;; dead-%rax-before-direct-_tl_-call fusion remains sound.
          [site-gp : i64 1]
          [site-xmm : i64 0]
          [int-idx : i64 0]
          [float-idx : i64 0]
          [abi-pos : i64 0]
          [has-stack-arg? : bool false]
          [has-mem-agg? : bool false]
          (for [pi (iterator.range 0 params.len)]
            (match (compiler_ir_types.compiler-ir-param-seq-borrow params pi)
              [(Param _ ty _)
                (cond
                  [(compiler_ir_types.compiler-ir-representation-internal-transport?
                      type-segment-bases
                      (& ty))
                    ;; Large/by-value memory aggregate transport: staging may
                    ;; use group-sysv-mem-step1 scratch GP/XMM or copy-thunk.
                    (set! has-mem-agg? true)]
                  [(be_facts.compiler-backend-group-type?
                      type-segment-bases
                      program-index
                      ty)
                    (let
                      [w0-sse : bool
                        (be_facts.compiler-backend-group-word-sse?
                          type-segment-bases
                          program-index
                          (& ty)
                          0)]
                      [w1-sse : bool
                        (be_facts.compiler-backend-group-word-sse?
                          type-segment-bases
                          program-index
                          (& ty)
                          1)]
                      [w0-stack : bool
                        (compiler_abi.compiler-abi-stack-call-arg-for-banks?
                          abi
                          (Internal)
                          w0-sse
                          int-idx
                          float-idx
                          abi-pos)]
                      [int1 : i64
                        (if w0-sse
                          int-idx
                          (+ int-idx 1))]
                      [float1 : i64
                        (if w0-sse
                          (+ float-idx 1)
                          float-idx)]
                      [w1-stack : bool
                        (compiler_abi.compiler-abi-stack-call-arg-for-banks?
                          abi
                          (Internal)
                          w1-sse
                          int1
                          float1
                          (+ abi-pos 1))]
                      [sysv-no-fit : bool
                        (and
                          (compiler_abi.compiler-abi-aggregate-eightbyte-classes?
                            abi
                            (Internal))
                          (or w0-stack w1-stack))]
                      (if sysv-no-fit
                        (set! has-stack-arg? true)
                        (begin
                          (if w0-stack
                            (set! has-stack-arg? true)
                            (if w0-sse
                              (let
                                [slot : i64
                                  (if windows?
                                    abi-pos
                                    float-idx)]
                                (when
                                  (and (>= slot 0) (< slot 16))
                                  (set! site-xmm (bit-or site-xmm (shl 1 slot)))))
                              (let
                                [rid : i64
                                  (compiler_abi.compiler-abi-gp-arg-register-id
                                    abi
                                    (Internal)
                                    (if windows?
                                      abi-pos
                                      int-idx))]
                                (when
                                  (and (>= rid 0) (< rid 16))
                                  (set! site-gp (bit-or site-gp (shl 1 rid)))))))
                          (if w1-stack
                            (set! has-stack-arg? true)
                            (if w1-sse
                              (let
                                [slot : i64
                                  (if windows?
                                    (+ abi-pos 1)
                                    float1)]
                                (when
                                  (and (>= slot 0) (< slot 16))
                                  (set! site-xmm (bit-or site-xmm (shl 1 slot)))))
                              (let
                                [rid : i64
                                  (compiler_abi.compiler-abi-gp-arg-register-id
                                    abi
                                    (Internal)
                                    (if windows?
                                      (+ abi-pos 1)
                                      int1))]
                                (when
                                  (and (>= rid 0) (< rid 16))
                                  (set! site-gp (bit-or site-gp (shl 1 rid)))))))
                          (set!
                            int-idx
                            (if w1-sse
                              int1
                              (+ int1 1)))
                          (set!
                            float-idx
                            (if w1-sse
                              (+ float1 1)
                              float1))))
                      (+= abi-pos 2))]
                  [(be_operand.compiler-backend-float-type? ty)
                    (if (compiler_abi.compiler-abi-stack-call-arg-for-banks?
                      abi
                      (Internal)
                      true
                      int-idx
                      float-idx
                      abi-pos)
                      (set! has-stack-arg? true)
                      (let
                        [slot : i64
                          (if windows?
                            abi-pos
                            float-idx)]
                        (when
                          (and (>= slot 0) (< slot 16))
                          (set! site-xmm (bit-or site-xmm (shl 1 slot))))))
                    (+= float-idx 1)
                    (+= abi-pos 1)]
                  [else
                    (if (compiler_abi.compiler-abi-stack-call-arg-for-banks?
                      abi
                      (Internal)
                      false
                      int-idx
                      float-idx
                      abi-pos)
                      (set! has-stack-arg? true)
                      (let
                        [rid : i64
                          (compiler_abi.compiler-abi-gp-arg-register-id
                            abi
                            (Internal)
                            (if windows?
                              abi-pos
                              int-idx))]
                        (when
                          (and (>= rid 0) (< rid 16))
                          (set! site-gp (bit-or site-gp (shl 1 rid))))))
                    (+= int-idx 1)
                    (+= abi-pos 1)])]))
          ;; Return register clobbers at the call site.
          (cond
            [(match (& ret-ty)
                [(Unit) true]
                [_ false])
              unit]
            [(be_facts.compiler-backend-group-type?
                type-segment-bases
                program-index
                ret-ty)
              (let
                [w0-sse : bool
                  (be_facts.compiler-backend-group-word-sse?
                    type-segment-bases
                    program-index
                    (& ret-ty)
                    0)]
                [w1-sse : bool
                  (be_facts.compiler-backend-group-word-sse?
                    type-segment-bases
                    program-index
                    (& ret-ty)
                    1)]
                (if w0-sse
                  (set! site-xmm (bit-or site-xmm 1))
                  (set! site-gp (bit-or site-gp 1)))
                (if w1-sse
                  (set!
                    site-xmm
                    (bit-or
                      site-xmm
                      (if w0-sse
                        2
                        1)))
                  (set!
                    site-gp
                    (bit-or
                      site-gp
                      (if (not w0-sse)
                        4
                        1)))))]
            [(be_operand.compiler-backend-float-type? ret-ty)
              (set! site-xmm (bit-or site-xmm 1))]
            [else (set! site-gp (bit-or site-gp 1))])
          ;; Caller-side staging scratches: fail closed on memory-aggregate
          ;; transport staging, and include %r10 on stack-arg staging fallback.
          (cond
            [has-mem-agg?
              (set! site-gp full-gp)
              (set! site-xmm full-xmm)]
            [has-stack-arg? (set! site-gp (bit-or site-gp (shl 1 10)))]
            [else unit])
          (bit-or
            (bit-and site-gp full-gp)
            (shl (bit-and site-xmm full-xmm) 16)))])))

(define (compiler-backend-ipra-record-scc!
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [program-index : be_state.CompilerBackendProgramIndex]
  [functions : (& functions compiler_ir_types.CompilerIrFunctionSeq)]
  [order : (& (__tl_dyn-array i64))]
  [s-lo : i64]
  [s-hi : i64]
  [eligible : (& (__tl_dyn-array bool))]
  [final-gp : i64]
  [final-xmm : i64]
  [emitted-known : (&mut emitted-known (__tl_dyn-array bool))]
  [emitted-gp : (&mut emitted-gp (__tl_dyn-array i64))]
  [emitted-xmm : (&mut emitted-xmm (__tl_dyn-array i64))]
  [ipra-arena-handle : i64]) : unit
  (for [pos (iterator.range s-lo s-hi)]
    (let
      [fidx : i64 (array-ref order pos)]
      (set! (array-ref emitted-gp fidx) final-gp)
      (set! (array-ref emitted-xmm fidx) final-xmm)
      (set! (array-ref emitted-known fidx) true)
      (when
        (array-ref eligible fidx)
        (match (& (array-ref functions.slots fidx))
          [(Function fname fparams _ _ _ _ _)
            (let
              [site-packed : i64
                (compiler-backend-ipra-callee-callsite-mask
                  type-segment-bases
                  target
                  program-index
                  (& (array-ref functions.slots fidx)))]
              (unsafe
                (in-arena
                  (arena.from-raw-handle ipra-arena-handle)
                  (compiler_regalloc.compiler-reg-ipra-record!
                    fname
                    final-gp
                    final-xmm
                    (bit-and site-packed 65535)
                    (bit-and (shr site-packed 16) 65535)
                    fparams.len))))])))))

;; The raw `syscall` instruction and its register ABI are Linux x86-64 only.
(define (compiler-backend-syscall-target-diagnostic)
  (:cold) : (Box compiler_diagnostic.CompilerDiagnostic)
  (box
    (compiler_diagnostic.compiler-diagnostic-emission
      (SyscallTarget)
      (compiler_diagnostic.compiler-diagnostic-at-start
        ""
        (be_state.compiler-backend-raw-syscall-diagnostic)))))

;; The file part of the display name of an imported function
;; (`file.tl::module/name`), else "", which stands for the root file. Lowering
;; records a function's file only for --debug.
(define (compiler-backend-imported-function-file [name : (& str)])
  (:cold) : String
  (let
    [colon : i64 (string.index-of-byte name 0 58)]
    (if (and (> colon 0) (> (string.index-of-byte name colon 47) (+ colon 2)))
      (string.substring name 0 colon)
      "")))

;; The error for `func`, which typed MIR refused: a bug of this compiler, whatever
;; the program does. It names the function, the instruction when one is to blame,
;; and the reason code, at the position of the function.
(define (compiler-backend-mir-refusal-diagnostic
  [backend-state : be_state.CompilerBackendState]
  [spans : (& compiler_ir_types.CompilerSourceSpans)]
  [span-index : (& be_state.CompilerBackendSourceSpanIndex)]
  [func : (& compiler_ir_types.CompilerIrFunction)])
  (:cold) : (Box compiler_diagnostic.CompilerDiagnostic)
  (let
    [refused : mir_obj.MirFallbackEntry
      (mir_obj.mir-sink-last-fallback
        (mir_obj.mir-data-sink-from-address
          (be_state.compiler-backend-state-mir-data-sink-address backend-state)))]
    [name : i64
      (match func
        [(Function id _ _ _ _ _ _) id])]
    [display : String
      (compiler_tli_types.tli-package-display-name
        (be_state.compiler-backend-symbol-text-state backend-state name))]
    [message : String
      (str_cat.str-cat
        "internal compiler error: no machine code for function `"
        (string.copy (& display))
        "` ("
        refused.reason
        ")")]
    [at : compiler_diagnostic.CompilerDiagnostic
      (match (be_state.compiler-backend-source-span-index-lookup-location
        spans
        span-index
        (compiler_ir_types.compiler-ir-symbol-typed-id name))
        [(Some (compiler_ir_types.CompilerSourceLocation path-id span))
          (compiler_diagnostic.compiler-diagnostic-from-ast-span
            (if (> path-id 0)
              (ci.intern-compat-state-str
                (be_state.compiler-backend-state-intern backend-state)
                path-id)
              (compiler-backend-imported-function-file (& display)))
            span
            "")]
        [(No) (compiler_diagnostic.compiler-diagnostic-at-start "" "")])]
    [diag : compiler_diagnostic.CompilerDiagnostic
      (compiler_diagnostic.compiler-diagnostic-with-primary-span
        (& (compiler_diagnostic.compiler-diagnostic-internal-at-start message))
        (compiler_diagnostic.compiler-diagnostic-primary-span (& at)))]
    [diag2 : compiler_diagnostic.CompilerDiagnostic
      (if (string.eq (& refused.instr) "")
        diag
        (compiler_diagnostic.compiler-diagnostic-with-note
          diag
          (str_cat.str-cat "refused instruction: " refused.instr)))]
    (box
      (compiler_diagnostic.compiler-diagnostic-emission
        (MirRefusal)
        (compiler_diagnostic.compiler-diagnostic-with-note
          diag2
          "this is a bug in the compiler, not in your program")))))

(define (compiler-backend-emit-function-seq-into
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]
  [functions : (&mut functions compiler_ir_types.CompilerIrFunctionSeq)]
  [globals : (& globals compiler_ir_types.CompilerIrGlobalSeq)]
  [externs : (& externs compiler_ir_types.CompilerIrExternSeq)]
  [plan : be_state.CompilerBackendRuntimePlan]
  [program-index : be_state.CompilerBackendProgramIndex]
  [spans : (& spans compiler_ir_types.CompilerSourceSpans)]
  [span-index : (& span-index be_state.CompilerBackendSourceSpanIndex)]
  [emit-entry : bool]
  [crt-entry : bool]
  [scratch : i64]
  [ipra-arena-handle : i64]
  [buf : text_buf.TextBuf]) : be_state.ResultCompilerBackendBuffer
  (let
    [backend-state : be_state.CompilerBackendState program-index.backend-state]
    [stream : be_state.CompilerBackendStreamState
      (be_state.compiler-backend-state-stream-state backend-state)]
    [streaming? (be_facts.compiler-backend-assembly-stream-active? stream)]
    [fn-count : i64
      (compiler_ir_types.compiler-ir-function-seq-count functions)]
    [ipra-enabled? : bool
      (and
        (be_state.compiler-backend-state-scalar-registers-enabled?
          backend-state)
        (> fn-count 1))]
    [mir-leaf-active? : bool (mir_leaf.mir-leaf-active? backend-state)]
    [abi : compiler_abi.CompilerRegTargetAbi
      (be_state.compiler-backend-target-policy-new target).abi]
    [full-gp : i64 (compiler_regalloc.compiler-reg-abi-caller-saved-gp-mask)]
    [full-xmm : i64
      (compiler_regalloc.compiler-reg-abi-caller-saved-xmm-mask abi)]
    [scc-plan : CompilerBackendIpraSccPlan
      (if ipra-enabled?
        (unsafe
          (in-arena
            (arena.from-raw-handle ipra-arena-handle)
            (compiler-backend-ipra-build-scc functions)))
        (CompilerBackendIpraSccPlan
          (__tl_make-array i64 0)
          (__tl_make-array i64 0)
          (__tl_make-array i64 0)
          (__tl_make-array i64 0)
          0
          (__tl_make-array i64 0)
          (__tl_make-array bool 0)
          (__tl_make-array bool 0)))]
    [sym-to-fn-cell : (__tl_dyn-array backend_string_i64_map.Map)
      (unsafe
        (in-arena
          (arena.from-raw-handle ipra-arena-handle)
          (if ipra-enabled?
            (let
              [m : backend_string_i64_map.Map
                (backend_string_i64_map.with-capacity fn-count)]
              (for [i (iterator.range 0 fn-count)]
                (match (& (array-ref functions.slots i))
                  [(Function fname _ _ _ _ _ _)
                    (backend_string_i64_map.insert-ref!
                      (&mut m)
                      (be_operand.compiler-backend-function-symbol-index
                        program-index
                        fname)
                      i)]))
              (__tl_make-array m))
            (__tl_make-array (backend_string_i64_map.with-capacity 0)))))]
    [eligible : (__tl_dyn-array bool)
      (unsafe
        (in-arena
          (arena.from-raw-handle ipra-arena-handle)
          (if ipra-enabled?
            (let
              [arr : (__tl_dyn-array bool) (__tl_make-array bool fn-count)]
              (for [i (iterator.range 0 fn-count)]
                (match (& (array-ref functions.slots i))
                  [(Function fname _ _ _ _ _ _)
                    (set!
                      (array-ref arr i)
                      (compiler-backend-ipra-callee-eligible?
                        backend-state
                        program-index
                        fname))]))
              arr)
            (__tl_make-array bool 0))))]
    [emitted-known : (__tl_dyn-array bool)
      (unsafe
        (in-arena
          (arena.from-raw-handle ipra-arena-handle)
          (__tl_make-array
            bool
            (if ipra-enabled?
              fn-count
              0))))]
    [emitted-gp : (__tl_dyn-array i64)
      (unsafe
        (in-arena
          (arena.from-raw-handle ipra-arena-handle)
          (__tl_make-array
            i64
            (if ipra-enabled?
              fn-count
              0))))]
    [emitted-xmm : (__tl_dyn-array i64)
      (unsafe
        (in-arena
          (arena.from-raw-handle ipra-arena-handle)
          (__tl_make-array
            i64
            (if ipra-enabled?
              fn-count
              0))))]
    [scc-total : i64
      (if ipra-enabled?
        scc-plan.scc-count
        fn-count)]
    [scc-needs-scan : (__tl_dyn-array bool)
      (unsafe
        (in-arena
          (arena.from-raw-handle ipra-arena-handle)
          (if ipra-enabled?
            (let
              [arr : (__tl_dyn-array bool) (__tl_make-array bool scc-total)]
              (for [si (iterator.range 0 scc-total)]
                (let
                  [s-lo : i64 (array-ref scc-plan.scc-starts si)]
                  [s-hi : i64 (array-ref scc-plan.scc-ends si)]
                  (for [pos (iterator.range s-lo s-hi)]
                    (let
                      [fidx : i64 (array-ref scc-plan.order pos)]
                      (when
                        (and
                          (array-ref scc-plan.has-caller fidx)
                          (array-ref eligible fidx))
                        (set! (array-ref arr si) true)
                        (break))))))
              arr)
            (__tl_make-array bool 0))))]
    [scc-gp : (__tl_dyn-array i64)
      (unsafe
        (in-arena
          (arena.from-raw-handle ipra-arena-handle)
          (__tl_make-array
            i64
            (if (and ipra-enabled? streaming?)
              scc-total
              0))))]
    [scc-xmm : (__tl_dyn-array i64)
      (unsafe
        (in-arena
          (arena.from-raw-handle ipra-arena-handle)
          (__tl_make-array
            i64
            (if (and ipra-enabled? streaming?)
              scc-total
              0))))]
    [scc-fail : (__tl_dyn-array bool)
      (unsafe
        (in-arena
          (arena.from-raw-handle ipra-arena-handle)
          (__tl_make-array
            bool
            (if (and ipra-enabled? streaming?)
              scc-total
              0))))]
    [fn-seen : (__tl_dyn-array bool)
      (unsafe
        (in-arena
          (arena.from-raw-handle ipra-arena-handle)
          (__tl_make-array
            bool
            (if (and ipra-enabled? streaming?)
              fn-count
              0))))]
    [batch-limit : i64
      (if streaming?
        be_state.compiler-backend-assembly-stream-batch-function-limit
        32)]
    [ipra-ctx-addr : i64
      (if (and ipra-enabled? streaming?)
        (unsafe
          (in-arena
            (arena.from-raw-handle ipra-arena-handle)
            (x64_ipra.mir-ipra-stream-fold-ctx-new
              (__tl_array-data scc-needs-scan)
              (__tl_array-data scc-gp)
              (__tl_array-data scc-xmm)
              (__tl_array-data scc-fail)
              (__tl_array-data fn-seen)
              (__tl_array-data scc-plan.has-tail-indirect)
              (__tl_array-data sym-to-fn-cell)
              (__tl_array-data scc-plan.scc-id)
              (__tl_array-data emitted-known)
              (__tl_array-data emitted-gp)
              (__tl_array-data emitted-xmm))))
        0)]
    [wave-arena : arena.Arena (arena.make)]
    [wave : mir_leaf.MirO2Wave
      (mir_leaf.MirO2Wave
        (if (and mir-leaf-active? ipra-enabled?)
          (arena.raw-handle wave-arena)
          0)
        0
        0
        (__tl_make-array mir_leaf.O2Plan 32))]
    [batch-s-lo : i64 0]
    (when
      ipra-enabled?
      (unsafe
        (in-arena
          (arena.from-raw-handle ipra-arena-handle)
          (compiler_regalloc.compiler-reg-ipra-begin! fn-count))))
    (while (< batch-s-lo scc-total)
      (let
        [wave-phase : arena.ArenaPhase (arena.phase wave-arena)]
        [batch-s-hi : i64 (+ batch-s-lo 1)]
        [batch-any-needs-scan? : bool false]
        ;; Extend the batch across consecutive SCCs while each added SCC has no
        ;; direct call edge into [batch-s-lo .. batch-s-hi) (sv < batch-s-lo
        ;; since Tarjan outputs callees before callers).
        (if (and ipra-enabled? (or streaming? mir-leaf-active?))
          (let
            [batch-fns : i64
              (-
                (array-ref scc-plan.scc-ends batch-s-lo)
                (array-ref scc-plan.scc-starts batch-s-lo))]
            (set! batch-any-needs-scan? (array-ref scc-needs-scan batch-s-lo))
            (while (and
              (< batch-s-hi scc-total)
              (< (array-ref scc-plan.scc-max-callee batch-s-hi) batch-s-lo))
              (let
                [next-fns : i64
                  (-
                    (array-ref scc-plan.scc-ends batch-s-hi)
                    (array-ref scc-plan.scc-starts batch-s-hi))]
                (if (<= (+ batch-fns next-fns) batch-limit)
                  (begin
                    (+= batch-fns next-fns)
                    (when
                      (array-ref scc-needs-scan batch-s-hi)
                      (set! batch-any-needs-scan? true))
                    (+= batch-s-hi 1))
                  (break))))
            (when
              (and streaming? batch-any-needs-scan?)
              (x64_ipra.mir-ipra-stream-fold-ctx-set-batch!
                ipra-ctx-addr
                batch-s-lo
                batch-s-hi)
              (be_state.compiler-backend-stream-set-ipra-fold-ctx!
                stream
                ipra-ctx-addr)))
          (when
            ipra-enabled?
            (set! batch-any-needs-scan? (array-ref scc-needs-scan batch-s-lo))))
        (for [si (iterator.range batch-s-lo batch-s-hi)]
          (let
            [s-lo : i64
              (if ipra-enabled?
                (array-ref scc-plan.scc-starts si)
                si)]
            [s-hi : i64
              (if ipra-enabled?
                (array-ref scc-plan.scc-ends si)
                (+ si 1))]
            [scc-needs-scan? : bool
              (and ipra-enabled? (array-ref scc-needs-scan si))]
            [scc-acc : x64_ipra.MirIpraClobberAcc
              (x64_ipra.MirIpraClobberAcc 0 0 false)]
            (for [pos (iterator.range s-lo s-hi)]
              (let
                [index : i64
                  (if ipra-enabled?
                    (array-ref scc-plan.order pos)
                    pos)]
                [caller-arena : arena.Arena (arena.current)]
                (when
                  mir-leaf-active?
                  (match (mir_leaf.mir-try-emit-leaf-function-for-mode!
                    (&mut wave)
                    functions
                    (& scc-plan.order)
                    pos
                    (if ipra-enabled?
                      (array-ref scc-plan.scc-ends (- batch-s-hi 1))
                      batch-s-hi)
                    type-segment-bases
                    target
                    (be_state.compiler-backend-mode-avx2? mode)
                    (be_state.compiler-backend-mode-sse2? mode)
                    (match mode
                      [(Avx512) true]
                      [_ false])
                    plan
                    program-index
                    (& (array-ref functions.slots index))
                    globals
                    emit-entry
                    crt-entry
                    scratch
                    ipra-ctx-addr
                    (if ipra-enabled?
                      si
                      -1)
                    (& spans)
                    span-index)
                    [(Some clobber)
                      (when
                        scc-needs-scan?
                        (let
                          [gp : i64 (bit-and clobber 0xffff)]
                          [xmm : i64 (bit-and (shr clobber 16) 0xffff)]
                          [fc? : bool (!= (bit-and (shr clobber 32) 1) 0)]
                          (if streaming?
                            (x64_ipra.mir-ipra-record-function-summary!
                              ipra-ctx-addr
                              index
                              si
                              gp
                              xmm
                              fc?)
                            (begin
                              (set! scc-acc.gp (bit-or scc-acc.gp gp))
                              (set! scc-acc.xmm (bit-or scc-acc.xmm xmm))
                              (when fc? (set! scc-acc.fail-closed? true))))))
                      (continue)]
                    [(None) unit]))
                (let
                  [body : compiler_ir_types.CompilerIrBlockList
                    (compiler_ir_types.compiler-ir-function-seq-take-blocks!
                      functions
                      index)]
                  [func (& (array-ref functions.slots index))]
                  [syscall? : bool
                    (and
                      (not
                        (be_state.compiler-backend-state-emission-target-policy
                          backend-state).linux-syscall)
                      (compiler_ir_types.compiler-ir-blocks-have-syscall?
                        (& body)))]
                  ;; MIR refuses a raw syscall for another target.
                  [refusal : (Box compiler_diagnostic.CompilerDiagnostic)
                    (if syscall?
                      (compiler-backend-syscall-target-diagnostic)
                      (compiler-backend-mir-refusal-diagnostic
                        backend-state
                        spans
                        span-index
                        func))]
                  (when
                    streaming?
                    (be_state.compiler-backend-stream-set-ipra-fold-ctx!
                      stream
                      0)
                    (unsafe
                      (arena.set! caller-arena)))
                  (arena.destroy-safe! wave-arena)
                  (return (Err refusal)))))
            (when
              (and (not streaming?) scc-needs-scan?)
              (compiler-backend-ipra-record-scc!
                type-segment-bases
                target
                program-index
                functions
                (& scc-plan.order)
                s-lo
                s-hi
                (& eligible)
                (if scc-acc.fail-closed?
                  full-gp
                  (bit-and scc-acc.gp full-gp))
                (if scc-acc.fail-closed?
                  full-xmm
                  (bit-and scc-acc.xmm full-xmm))
                (&mut emitted-known)
                (&mut emitted-gp)
                (&mut emitted-xmm)
                ipra-arena-handle))))
        (arena.rewind-safe! wave-phase)
        (set! wave.hi 0)
        (when
          (and ipra-enabled? streaming? batch-any-needs-scan?)
          (compiler-backend-assembly-stream-flush-batch! backend-state stream)
          (be_state.compiler-backend-stream-set-ipra-fold-ctx! stream 0)
          (for [si (iterator.range batch-s-lo batch-s-hi)]
            (when
              (array-ref scc-needs-scan si)
              (let
                [s-lo : i64 (array-ref scc-plan.scc-starts si)]
                [s-hi : i64 (array-ref scc-plan.scc-ends si)]
                [failed? : bool (array-ref scc-fail si)]
                (unless
                  failed?
                  (for [pos (iterator.range s-lo s-hi)]
                    (unless
                      (array-ref fn-seen (array-ref scc-plan.order pos))
                      (set! failed? true)
                      (break))))
                (compiler-backend-ipra-record-scc!
                  type-segment-bases
                  target
                  program-index
                  functions
                  (& scc-plan.order)
                  s-lo
                  s-hi
                  (& eligible)
                  (if failed?
                    full-gp
                    (bit-and (array-ref scc-gp si) full-gp))
                  (if failed?
                    full-xmm
                    (bit-and (array-ref scc-xmm si) full-xmm))
                  (&mut emitted-known)
                  (&mut emitted-gp)
                  (&mut emitted-xmm)
                  ipra-arena-handle)))))
        (set! batch-s-lo batch-s-hi)))
    (arena.destroy-safe! wave-arena)
    (Ok buf)))

(define (compiler-backend-emit-functions-buffer-into
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]
  [functions : (&mut functions compiler_ir_types.CompilerIrFunctionSeq)]
  [globals : (& globals compiler_ir_types.CompilerIrGlobalSeq)]
  [externs : (& externs compiler_ir_types.CompilerIrExternSeq)]
  [plan : be_state.CompilerBackendRuntimePlan]
  [program-index : be_state.CompilerBackendProgramIndex]
  [spans : compiler_ir_types.CompilerSourceSpans]
  [span-index : be_state.CompilerBackendSourceSpanIndex]
  [emit-entry : bool]
  [crt-entry : bool]
  [buf : text_buf.TextBuf]) : be_state.ResultCompilerBackendBuffer
  (let
    [with-c-entry : text_buf.TextBuf
      (if (be_facts.compiler-backend-c-entry-shared-needed?
        type-segment-bases
        target
        program-index
        functions)
        (begin
          (mir_leaf.mir-emit-c-entry-shared! program-index.backend-state)
          buf)
        buf)]
    [scratch : arena.Arena (arena.make)]
    [ipra-arena : arena.Arena (arena.make)]
    [result : be_state.ResultCompilerBackendBuffer
      (compiler-backend-emit-function-seq-into
        type-segment-bases
        target
        mode
        functions
        globals
        externs
        plan
        program-index
        spans
        span-index
        emit-entry
        crt-entry
        (arena.raw-handle scratch)
        (arena.raw-handle ipra-arena)
        with-c-entry)]
    (compiler_regalloc.compiler-reg-ipra-clear!)
    (arena.destroy-safe! ipra-arena)
    (arena.destroy-safe! scratch)
    result))

(define (compiler-backend-closure-adapter-outgoing-frame-space
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [args : (& compiler_ir_types.CompilerIrCallArgs)]
  [param-types : (& compiler_ast_types.AstTypeList)]
  [program-index : be_state.CompilerBackendProgramIndex]) : i64
  (be_operand.compiler-backend-round-up-16
    (match target
      ;; The adapter's forwarded call does not dip on Linux -> reserve
      ;; its actual outgoing space in the adapter frame.
      [(be_state.CompilerBackendTarget.Linux)
        (be_calls.compiler-backend-call-stack-arg-layout-space
          type-segment-bases
          target
          convention
          args
          param-types
          false
          program-index)]
      ;; Two positions per forwarded argument: Win64 passes wider aggregates by
      ;; reference, so a register group is the widest.
      [(be_state.CompilerBackendTarget.Windows)
        (+
          (be_facts.compiler-backend-outgoing-shadow-space target convention)
          (* 16 (compiler_ir_types.compiler-ir-call-args-count args)))])))

;; Where a closure entry adapter forwards each argument word. The Internal
;; closure call delivers a visible argument one ABI position after the hidden
;; environment (register position 0), and the target expects it at its own
;; convention's position, so the adapter only moves words; nothing passes
;; through a frame slot. Per word: SSE class, the incoming register or incoming
;; stack slot, and the outgoing register or outgoing stack slot (the unused
;; member of each pair is invalid / -1). `ok` is false for an argument the
;; plan does not place: an aggregate passed in memory or by reference.
(defstruct CompilerBackendAdapterWordPlan
  (ok bool)
  (len i64)
  (sse (__tl_dyn-array i64))
  (src-regs (__tl_dyn-array i64))
  (src-slots (__tl_dyn-array i64))
  (dst-regs (__tl_dyn-array i64))
  (dst-slots (__tl_dyn-array i64)))

(define (compiler-backend-adapter-word-reg
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [sse? : bool]
  [ints : i64]
  [floats : i64]
  [position : i64]) : i64
  (if sse?
    (compiler_abi.compiler-abi-float-arg-register-id
      (be_state.compiler-backend-target-abi target)
      convention
      (be_facts.compiler-backend-call-bank-index
        target
        convention
        floats
        position))
    (compiler_abi.compiler-abi-gp-arg-register-id
      (be_state.compiler-backend-target-abi target)
      convention
      (be_facts.compiler-backend-call-bank-index
        target
        convention
        ints
        position))))

;; Place one word on one side of an adapter. `state` holds that side's int
;; index, float index, position and stack index. A SysV register group that
;; does not fit its banks goes to the stack whole without consuming a register
;; index (`whole-stack?`); every other word takes the next register of its
;; class, or the next stack slot when its bank is exhausted -- the order of
;; compiler-backend-emit-param-spills-from and the call-argument emitters.
(define (compiler-backend-adapter-place-word!
  [state : (&mut state (__tl_dyn-array i64))]
  [regs : (&mut regs (__tl_dyn-array i64))]
  [slots : (&mut slots (__tl_dyn-array i64))]
  [len : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [sse? : bool]
  [whole-stack? : bool]) : unit
  (let
    [ints : i64 (array-ref state 0)]
    [floats : i64 (array-ref state 1)]
    [position : i64 (array-ref state 2)]
    [stack : i64 (array-ref state 3)]
    (if (or
      whole-stack?
      (be_scalar.compiler-backend-stack-call-arg-for-banks?
        target
        convention
        sse?
        ints
        floats
        position))
      (begin
        (set! (array-ref regs len) compiler_abi.compiler-reg-id-invalid)
        (set! (array-ref slots len) stack)
        (set! (array-ref state 3) (+ stack 1)))
      (begin
        (set!
          (array-ref regs len)
          (compiler-backend-adapter-word-reg
            target
            convention
            sse?
            ints
            floats
            position))
        (set! (array-ref slots len) -1)))
    (cond
      [whole-stack? unit]
      [sse? (set! (array-ref state 1) (+ floats 1))]
      [else (set! (array-ref state 0) (+ ints 1))])
    (set! (array-ref state 2) (+ position 1))))

(define (compiler-backend-adapter-group-whole-stack?
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [program-index : be_state.CompilerBackendProgramIndex]
  [ty : (& ty compiler_ast_types.AstType)]
  [state : (& state (__tl_dyn-array i64))]) : bool
  (and
    (be_state.compiler-backend-target-sysv-aggregates? target convention)
    (not
      (be_calls.compiler-backend-linux-group-register-banks-fit?
        type-segment-bases
        target
        convention
        program-index
        ty
        (array-ref state 0)
        (array-ref state 1)
        (array-ref state 2)))))

(define (compiler-backend-adapter-word-plan
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [param-types : (& param-types compiler_ast_types.AstTypeList)]
  [program-index : be_state.CompilerBackendProgramIndex]) : CompilerBackendAdapterWordPlan
  (let
    [count : i64 (be_facts.compiler-backend-type-list-count param-types)]
    [sse : (__tl_dyn-array i64) (__tl_make-array i64 (* 2 count))]
    [src-regs : (__tl_dyn-array i64) (__tl_make-array i64 (* 2 count))]
    [src-slots : (__tl_dyn-array i64) (__tl_make-array i64 (* 2 count))]
    [dst-regs : (__tl_dyn-array i64) (__tl_make-array i64 (* 2 count))]
    [dst-slots : (__tl_dyn-array i64) (__tl_make-array i64 (* 2 count))]
    ;; Incoming: Internal, after the hidden environment word.
    [in-state : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    [out-state : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    [ok : bool true]
    [len : i64 0]
    [index : i64 0]
    (set! (array-ref in-state 0) 1)
    (set! (array-ref in-state 2) 1)
    (while (and ok (< index count))
      (let
        [ty : compiler_ast_types.AstType
          (be_calls.compiler-backend-call-arg-type-at
            type-segment-bases
            param-types
            index)]
        [float? : bool (be_operand.compiler-backend-float-type? (& ty))]
        [group? : bool
          (and
            (not float?)
            (be_facts.compiler-backend-group-type?
              type-segment-bases
              program-index
              (& ty)))]
        [in-whole-stack? : bool
          (and
            group?
            (compiler-backend-adapter-group-whole-stack?
              type-segment-bases
              target
              (Internal)
              program-index
              (& ty)
              (& in-state)))]
        [out-whole-stack? : bool
          (and
            group?
            (compiler-backend-adapter-group-whole-stack?
              type-segment-bases
              target
              convention
              program-index
              (& ty)
              (& out-state)))]
        [words : i64
          (if group?
            2
            1)]
        [word : i64 0]
        (if (or
          float?
          group?
          (=
            (be_facts.compiler-backend-abi-memory-size type-segment-bases ty)
            0))
          unit
          (set! ok false))
        (while (and ok (< word words))
          (let
            [sse? : bool
              (if group?
                (be_facts.compiler-backend-group-word-sse?
                  type-segment-bases
                  program-index
                  (& ty)
                  word)
                float?)]
            (set!
              (array-ref sse len)
              (if sse?
                1
                0))
            (compiler-backend-adapter-place-word!
              (&mut in-state)
              (&mut src-regs)
              (&mut src-slots)
              len
              target
              (Internal)
              sse?
              in-whole-stack?)
            (compiler-backend-adapter-place-word!
              (&mut out-state)
              (&mut dst-regs)
              (&mut dst-slots)
              len
              target
              convention
              sse?
              out-whole-stack?)
            (when
              (or
                (and
                  (< (array-ref src-slots len) 0)
                  (=
                    (array-ref src-regs len)
                    compiler_abi.compiler-reg-id-invalid))
                (and
                  (< (array-ref dst-slots len) 0)
                  (=
                    (array-ref dst-regs len)
                    compiler_abi.compiler-reg-id-invalid)))
              (set! ok false))
            (set! len (+ len 1))
            (set! word (+ word 1))))
        (set! index (+ index 1))))
    (CompilerBackendAdapterWordPlan
      ok
      len
      sse
      src-regs
      src-slots
      dst-regs
      dst-slots)))

;; Can the register-to-register moves run in word order? Then no such move
;; writes a register a later one still reads, so the parallel move never needs a
;; cycle break (whose XMM temp is a frame slot). Moving each word one position
;; down always has this shape. Registers loaded from the stack are written
;; after every register read, so they never conflict.
(define (compiler-backend-adapter-moves-ordered?
  [plan : (& plan CompilerBackendAdapterWordPlan)]) : bool
  (for [k (iterator.range 0 plan.len)]
    (let
      [dst : i64 (array-ref plan.dst-regs k)]
      (when
        (and
          (!= dst compiler_abi.compiler-reg-id-invalid)
          (!= (array-ref plan.src-regs k) compiler_abi.compiler-reg-id-invalid))
        (for [j (iterator.range (+ k 1) plan.len)]
          (when
            (and
              (= (array-ref plan.src-regs j) dst)
              (!=
                (array-ref plan.dst-regs j)
                compiler_abi.compiler-reg-id-invalid))
            (return false))))))
  true)

;; A tail-jumping adapter never touches %rsp, so the target finds its stack
;; words in the slots the closure call reserved: each outgoing stack word must
;; come from an incoming stack slot above it, so copying in word order never
;; overwrites a slot that is still to be read.
(define (compiler-backend-adapter-stack-words-shift-down?
  [plan : (& plan CompilerBackendAdapterWordPlan)]) : bool
  (for [k (iterator.range 0 plan.len)]
    (let
      [dst-slot : i64 (array-ref plan.dst-slots k)]
      [src-slot : i64 (array-ref plan.src-slots k)]
      (when
        (and (>= dst-slot 0) (or (< src-slot 0) (<= src-slot dst-slot)))
        (return false))))
  true)

(define (compiler-backend-adapter-word-load
  [sse? : bool]
  [src : String]
  [dst : String]) : String
  (str_cat.str-cat
    (if sse?
      "    movsd "
      "    movq ")
    src
    ", "
    dst
    "\n"))

;; The forwarded words of a direct adapter, in an order no word clobbers a
;; source still to be read: stack words read from registers, then the register
;; words as one parallel move, then the register words read from incoming stack
;; slots. Stack-to-stack words go through %r11 (never an argument register):
;; first for a framed adapter, whose outgoing area is its own, and last for a
;; tail-jumping one, which shifts them down in the caller's area.
(define (compiler-backend-emit-adapter-words
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [plan : (& plan CompilerBackendAdapterWordPlan)]
  [tail? : bool]
  [backend-state : be_state.CompilerBackendState]) : be_state.ResultCompilerBackend
  (let
    [out : be_state.CompilerBackendAsmBuf
      (be_state.compiler-backend-asm-buf-with-capacity
        be_state.compiler-backend-asm-seq-capacity)]
    [moves : be_calls.CompilerBackendArgMoveSeq
      (be_calls.compiler-backend-arg-move-seq-with-capacity plan.len)]
    [stack-copies : be_state.CompilerBackendAsmBuf
      (be_state.compiler-backend-asm-buf-with-capacity 0)]
    [loads : be_state.CompilerBackendAsmBuf
      (be_state.compiler-backend-asm-buf-with-capacity 0)]
    (for [k (iterator.range 0 plan.len)]
      (let
        [sse? : bool (= (array-ref plan.sse k) 1)]
        [src-reg : i64 (array-ref plan.src-regs k)]
        [dst-reg : i64 (array-ref plan.dst-regs k)]
        [src-slot : i64 (array-ref plan.src-slots k)]
        [dst-slot : i64 (array-ref plan.dst-slots k)]
        ;; Incoming slots are read relative to the adapter's own %rbp, or to
        ;; the entry %rsp (one return address above it) without a frame.
        [src-addr : String
          (if (< src-slot 0)
            ""
            (str_cat.str-cat
              (string.int->string
                (if tail?
                  (-
                    (be_facts.compiler-backend-incoming-stack-arg-offset
                      target
                      src-slot)
                    8)
                  (be_facts.compiler-backend-incoming-stack-arg-offset
                    target
                    src-slot)))
              (if tail?
                "(%rsp)"
                "(%rbp)")))]
        [dst-addr : String
          (if (< dst-slot 0)
            ""
            (str_cat.str-cat
              (string.int->string
                (if tail?
                  (-
                    (be_facts.compiler-backend-incoming-stack-arg-offset
                      target
                      dst-slot)
                    8)
                  (be_facts.compiler-backend-outgoing-stack-arg-store-offset
                    target
                    convention
                    dst-slot
                    8
                    backend-state)))
              "(%rsp)"))]
        (cond
          [(and (>= dst-slot 0) (>= src-slot 0))
            (be_state.compiler-backend-asm-append
              (&mut stack-copies)
              (str_cat.str-cat
                "    movq "
                src-addr
                ", %r11\n    movq %r11, "
                dst-addr
                "\n"))]
          [(>= dst-slot 0)
            (be_state.compiler-backend-asm-append
              (&mut out)
              (compiler-backend-adapter-word-load
                sse?
                (compiler_abi.compiler-abi-register-spelling src-reg)
                dst-addr))]
          [(>= src-slot 0)
            (be_state.compiler-backend-asm-append
              (&mut loads)
              (compiler-backend-adapter-word-load
                sse?
                src-addr
                (compiler_abi.compiler-abi-register-spelling dst-reg)))]
          [else
            (be_calls.compiler-backend-arg-move-push!
              (&mut moves)
              (be_calls.CompilerBackendArgMove.BackendArgMove
                dst-reg
                (be_calls.CompilerBackendArgMoveSource.BackendArgMoveReg
                  src-reg)))])))
    (when
      (not tail?)
      (be_state.compiler-backend-asm-append
        (&mut out)
        (be_state.compiler-backend-asm-buf-finish (& stack-copies))))
    (be_state.compiler-backend-asm-append
      (&mut out)
      (try
        (be_calls.compiler-backend-emit-arg-move-list
          (compiler_regalloc.compiler-reg-assignment-table-empty)
          moves
          backend-state)))
    (be_state.compiler-backend-asm-append
      (&mut out)
      (be_state.compiler-backend-asm-buf-finish (& loads)))
    (when
      tail?
      (be_state.compiler-backend-asm-append
        (&mut out)
        (be_state.compiler-backend-asm-buf-finish (& stack-copies))))
    (Ok (be_state.compiler-backend-asm-buf-finish (& out)))))

;; An adapter whose words the plan places. Without a result to normalize, a
;; shadow area to reserve or stack words to place below the caller's, it jumps
;; to the target with the caller's frame: no frame of its own, no call, and on
;; Win64 no unwind record, because it never moves %rsp. Otherwise it calls the
;; target from a frame that holds only the outgoing area.
(define (compiler-backend-emit-closure-entry-adapter-direct
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [name : i64]
  [param-types : compiler_ast_types.AstTypeList]
  [ret-type : (& compiler_ast_types.AstType)]
  [convention : compiler_abi.CompilerCallConvention]
  [plan : (& plan CompilerBackendAdapterWordPlan)]
  [entry : String]
  [runtime-plan : be_state.CompilerBackendRuntimePlan]
  [program-index : be_state.CompilerBackendProgramIndex]) : be_state.ResultCompilerBackend
  (let
    [backend-state : be_state.CompilerBackendState program-index.backend-state]
    [extern-call-info : i64
      (be_operand.compiler-backend-index-extern-call-info program-index name)]
    [normalize : String
      (be_calls.compiler-backend-call-result-normalize
        (be_operand.compiler-backend-extern-call-info-c-abi? extern-call-info)
        "%rax"
        ret-type)]
    [shadow : i64
      (be_facts.compiler-backend-outgoing-shadow-space target convention)]
    [tail? : bool
      (and
        (= (string.string-length normalize) 0)
        (= shadow 0)
        (compiler-backend-adapter-stack-words-shift-down? plan))]
    [out-stack : i64 0]
    [_count : unit
      (for [k (iterator.range 0 plan.len)]
        (when
          (>= (array-ref plan.dst-slots k) 0)
          (set! out-stack (+ out-stack 1))))]
    [frame : i64
      (if tail?
        0
        (be_operand.compiler-backend-round-up-16 (+ shadow (* 8 out-stack))))]
    [words
      (try
        (compiler-backend-emit-adapter-words
          target
          convention
          plan
          tail?
          backend-state))]
    [cfi? : bool
      (and
        (be_state.compiler-backend-state-debug-info? backend-state)
        (be_state.compiler-backend-target-elf? target))]
    [pre-call : String
      (be_calls.compiler-backend-varargs-pre-call
        type-segment-bases
        target
        extern-call-info
        param-types)]
    [symbol : String
      (be_operand.compiler-backend-call-symbol-index
        name
        runtime-plan
        program-index)]
    (Ok
      (if tail?
        (str_cat.str-cat
          entry
          (if cfi?
            ":\n    .cfi_startproc\n"
            ":\n")
          words
          pre-call
          "    jmp "
          symbol
          (if cfi?
            "\n    .cfi_endproc\n\n"
            "\n\n"))
        (str_cat.str-cat
          (be_scalar.compiler-backend-emit-function-entry
            (be_state.compiler-backend-state-emission-target-policy
              backend-state)
            entry
            frame
            (compiler_regalloc.compiler-reg-assignment-table-empty)
            0
            false
            backend-state)
          words
          pre-call
          "    call "
          symbol
          "\n"
          normalize
          "    movq %rbp, %rsp\n    popq %rbp\n"
          (if cfi?
            "    .cfi_def_cfa_register %rsp\n    .cfi_def_cfa_offset 8\n    ret\n    .cfi_endproc\n"
            "    ret\n")
          (compiler-backend-emit-windows-seh-endproc target)
          "\n")))))

(define (compiler-backend-emit-closure-entry-adapter
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [name : i64]
  [param-types : compiler_ast_types.AstTypeList]
  [ret-type : (& compiler_ast_types.AstType)]
  [plan : be_state.CompilerBackendRuntimePlan]
  [program-index : be_state.CompilerBackendProgramIndex]) : be_state.ResultCompilerBackend
  (let
    ;; The adapter is entered as an Internal closure, then forwards with its
    ;; target's own convention: a C extern target receives a Platform call.
    [convention : compiler_abi.CompilerCallConvention
      (compiler_regalloc.compiler-reg-direct-call-convention name)]
    [words : CompilerBackendAdapterWordPlan
      (compiler-backend-adapter-word-plan
        type-segment-bases
        target
        convention
        (& param-types)
        program-index)]
    (if (and words.ok (compiler-backend-adapter-moves-ordered? (& words)))
      (let
        [entry : String
          (be_facts.compiler-backend-closure-entry-label
            (be_state.compiler-backend-symbol-text-index program-index name))]
        [section : String
          (if (be_state.compiler-backend-state-function-sections?
            program-index.backend-state
            target)
            (be_operand.compiler-backend-shared-function-section
              target
              (& entry))
            "")]
        [body
          (try
            (compiler-backend-emit-closure-entry-adapter-direct
              type-segment-bases
              target
              name
              param-types
              ret-type
              convention
              (& words)
              entry
              plan
              program-index))]
        (Ok (str_cat.str-cat section body)))
      (compiler-backend-emit-closure-entry-adapter-spilled
        type-segment-bases
        target
        name
        param-types
        ret-type
        plan
        program-index))))

;; An adapter with an aggregate passed in memory or by reference: its
;; parameters are spilled to frame slots and the call arguments marshalled from
;; them.
(define (compiler-backend-emit-closure-entry-adapter-spilled
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [name : i64]
  [param-types : compiler_ast_types.AstTypeList]
  [ret-type : (& compiler_ast_types.AstType)]
  [plan : be_state.CompilerBackendRuntimePlan]
  [program-index : be_state.CompilerBackendProgramIndex]) : be_state.ResultCompilerBackend
  (let
    [params : compiler_ir_types.CompilerIrParamSeq
      (be_calls.compiler-backend-param-list-from-types
        type-segment-bases
        param-types
        0)]
    [vars : i64 (be_facts.compiler-backend-type-list-count param-types)]
    [args : compiler_ir_types.CompilerIrCallArgs
      (compiler_ir_types.compiler-ir-call-args-from-seq
        (&
          (compiler-backend-var-value-seq
            (be_facts.compiler-backend-type-list-count param-types)
            0)))]
    [extern-call-info : i64
      (be_operand.compiler-backend-index-extern-call-info program-index name)]
    ;; The adapter is entered as an Internal closure, then forwards with its
    ;; target's own convention: a C extern target receives a Platform call.
    ;; `lower-c-extern-function-value` wraps an extern with an aggregate or a
    ;; narrow integer argument instead.
    [convention : compiler_abi.CompilerCallConvention
      (compiler_regalloc.compiler-reg-direct-call-convention name)]
    ;; Group params spill word1 at -(8*(vars+rank+1))(%rbp) in the compact map
    ;; (no exposed group here), so the frame must cover one word per group
    ;; param (no red zone on Windows -- the outgoing stack-arg area would
    ;; clobber them otherwise). The region is sized from the very set the
    ;; param spills index, so it is installed before the frame is computed.
    [groups : compiler_liveness.CompilerLiveI64Set
      (be_calls.compiler-backend-type-list-group-vars
        type-segment-bases
        param-types
        program-index)]
    [_groups : unit
      (begin
        (be_facts.compiler-backend-current-slot-vars-set!
          program-index.backend-state
          (be_facts.compiler-backend-type-list-count param-types))
        (be_facts.compiler-backend-group-vars-enable!
          program-index.backend-state
          groups
          (compiler_liveness.compiler-live-set-empty)
          (compiler_regalloc.compiler-reg-assignment-table-empty)))]
    [frame : i64
      (+
        (be_facts.compiler-backend-frame-size
          (be_scalar.compiler-backend-frame-slots-with-groups
            vars
            (compiler_regalloc.compiler-reg-assignment-table-empty)
            program-index.backend-state))
        (compiler-backend-closure-adapter-outgoing-frame-space
          type-segment-bases
          target
          convention
          args
          param-types
          program-index))]
    [call-space : i64
      (be_operand.compiler-backend-call-arg-space
        target
        args
        param-types
        false
        program-index)]
    [diag : compiler_diagnostic.CompilerDiagnostic
      (compiler_diagnostic.compiler-diagnostic-at-start "" "")]
    [spills
      (try
        (compiler-backend-emit-param-spills
          type-segment-bases
          target
          (compiler_regalloc.compiler-reg-assignment-table-empty)
          params
          1
          0
          1
          0
          false
          program-index
          vars
          program-index.backend-state))]
    [args-asm
      (try
        (be_calls.compiler-backend-emit-call-args
          type-segment-bases
          target
          convention
          (compiler_regalloc.compiler-reg-assignment-table-empty)
          args
          param-types
          false
          0
          0
          0
          0
          0
          diag
          program-index
          vars
          program-index.backend-state))]
    [entry : String
      (be_facts.compiler-backend-closure-entry-label
        (be_state.compiler-backend-symbol-text-index program-index name))]
    (Ok
      (str_cat.str-cat
        (if (be_state.compiler-backend-state-function-sections?
          program-index.backend-state
          target)
          (be_operand.compiler-backend-shared-function-section target (& entry))
          "")
        (be_scalar.compiler-backend-emit-function-entry
          (be_state.compiler-backend-state-emission-target-policy
            program-index.backend-state)
          entry
          frame
          (compiler_regalloc.compiler-reg-assignment-table-empty)
          vars
          false
          program-index.backend-state)
        ;; Adapters rebase frame references but keep the rbp prologue.
        ;; After the pop, rbp belongs to the caller again.
        (be_peephole.compiler-backend-rsp-rebase
          (str_cat.str-cat
            spills
            (be_operand.compiler-backend-emit-call-space-sub call-space)
            args-asm
            (be_calls.compiler-backend-varargs-pre-call
              type-segment-bases
              target
              extern-call-info
              param-types)
            "    call "
            (be_operand.compiler-backend-call-symbol-index
              name
              plan
              program-index)
            "\n"
            (be_calls.compiler-backend-call-result-normalize
              (be_operand.compiler-backend-extern-call-info-c-abi?
                extern-call-info)
              "%rax"
              ret-type)
            (be_operand.compiler-backend-emit-call-space-add call-space)
            "    movq %rbp, %rsp\n    popq %rbp\n"
            (if (and
              (be_state.compiler-backend-state-debug-info?
                program-index.backend-state)
              (be_state.compiler-backend-target-elf? target))
              "    .cfi_def_cfa_register %rsp\n    .cfi_def_cfa_offset 8\n    ret\n    .cfi_endproc\n"
              "    ret\n")
            (compiler-backend-emit-windows-seh-endproc target)
            "\n")
          frame
          false
          program-index.backend-state)))))

;; Closure entry adapters are emitted functions too: their argument shuffles can
;; scavenge and therefore must finish emergency wrapping before their scratch
;; owner is retired. Preserve a caller-installed owner for focused nested
;; fixtures, while production enters with no active function owner.
(define (compiler-backend-emit-closure-entry-adapter-owned
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [name : i64]
  [param-types : compiler_ast_types.AstTypeList]
  [ret-type : (& compiler_ast_types.AstType)]
  [plan : be_state.CompilerBackendRuntimePlan]
  [program-index : be_state.CompilerBackendProgramIndex]) : be_state.ResultCompilerBackend
  (let
    [backend-state : be_state.CompilerBackendState program-index.backend-state]
    [previous-address : i64
      (be_state.compiler-backend-state-function-state-address backend-state)]
    [function-state : be_state.CompilerBackendFunctionState
      (be_state.compiler-backend-function-state-new)]
    [_install : unit
      (be_state.compiler-backend-state-install-function-state!
        backend-state
        function-state)]
    [_abi : unit
      (be_state.compiler-backend-set-current-fn-abi!
        backend-state
        (be_state.compiler-backend-state-emission-target-policy backend-state).abi)]
    [emitted : be_state.ResultCompilerBackend
      (compiler-backend-emit-closure-entry-adapter
        type-segment-bases
        target
        name
        param-types
        ret-type
        plan
        program-index)]
    [wrapped : be_state.ResultCompilerBackend
      (match emitted
        [(Ok head)
          (Ok (be_scalar.compiler-backend-emergency-wrap head backend-state))]
        [(Err message) (Err message)])]
    (be_facts.compiler-backend-clear-function-owned-state! backend-state)
    (be_state.compiler-backend-state-set-function-state-address!
      backend-state
      previous-address)
    wrapped))

(define (compiler-backend-emit-closure-entry-adapters-buffer-into
  [type-segment-bases : i64]
  [target : be_state.CompilerBackendTarget]
  [names : be_state.BackendSymbolSeq]
  [plan : be_state.CompilerBackendRuntimePlan]
  [program-index : be_state.CompilerBackendProgramIndex]
  [buf : text_buf.TextBuf]) : be_state.ResultCompilerBackendBuffer
  (let
    [backend-state program-index.backend-state]
    [stream (be_state.compiler-backend-state-stream-state backend-state)]
    [streaming? (be_facts.compiler-backend-assembly-stream-active? stream)]
    (for [index (iterator.range 0 names.len)]
      (let
        [name (array-ref names.slots index)]
        (match (be_facts.compiler-backend-index-signature program-index name)
          [(Some param-types ret-type)
            (let
              [caller-arena (arena.current)]
              (when
                streaming?
                (compiler-backend-assembly-stream-begin-raw!
                  backend-state
                  stream))
              (match (compiler-backend-emit-closure-entry-adapter-owned
                type-segment-bases
                target
                name
                param-types
                (& ret-type)
                plan
                program-index)
                [(Ok head)
                  (if streaming?
                    (begin
                      (compiler-backend-assembly-stream-process-string!
                        head
                        backend-state
                        stream)
                      (compiler-backend-assembly-stream-rewind-raw! stream)
                      (unsafe
                        (arena.set! caller-arena))
                      unit)
                    (set! buf (text_buf.append buf head)))]
                [(Err message)
                  (when
                    streaming?
                    (unsafe
                      (arena.set! caller-arena)))
                  (return (Err message))]))]
          [(No) unit])))
    (Ok buf)))

;; --- Shared-object code model (#8257) ---------------------------------------
;; A Linux shared object needs object code with no text relocation, no
;; local-exec TLS and no exported internal symbol. The emission keeps the
;; executable code everywhere else, so the model is applied by one pass over
;; the finished assembly (`compiler-backend-shared-object-assembly`) plus
;; one emission change the pass cannot make: `tl_shared_object_init` takes
;; the place of the executable entry point.
(define (compiler-backend-shared-object-target-message
  [target : be_state.CompilerBackendTarget]) : String
  (str_cat.str-cat
    "backend: the shared-object code model needs an ELF target; "
    (be_state.compiler-backend-target-triple target)
    " has none"))

;; The shared object's one initializer: the program's global initializers,
;; which an executable runs from `_tl_start`. A host calls it once, through an
;; export shim, before any other entry; #8194's lifecycle child owns that
;; contract. The initializers only call ABI-conforming functions and copy
;; results into globals through %rax, %rdx, %r10 and %xmm0, so the wrapper only
;; realigns the stack for those calls.
(define (compiler-backend-shared-object-init [global-inits : String]) : String
  (str_cat.str-cat
    "    .text
    .globl tl_shared_object_init
    .type tl_shared_object_init,@function
tl_shared_object_init:
    subq $8, %rsp
"
    global-inits
    "    addq $8, %rsp
    ret
    .size tl_shared_object_init, . - tl_shared_object_init
"))

(define (compiler-backend-c-export?
  [externs : (& compiler_ir_types.CompilerIrExternSeq)])
  (:cold) : bool
  (for [i (iterator.range 0 externs.len)]
    (match (compiler_ir_types.compiler-ir-extern-seq-borrow externs i)
      [(Extern _ _ _ _ (C) _ _ provided _ _ _ _) (when provided (return true))]
      [_ unit]))
  false)

;; Run CALLS, the initializers of a library with a C export, when its image
;; loads (#12406); "" without either. The table slot, GCC priority 101 or MSVC
;; `init_seg(lib)`, precedes ordinary C and C++ constructors, which may already
;; call an export. `_tl_start` never ran, so the constructor saves `main`'s
;; arguments, which glibc passes to it, in cells that yield to an executable's own.
;; Only this object defines them: a library without a constructor that reads them
;; fails to link instead of finding none. Nothing reads the last two slots: only
;; glibc defines the first and only the startup files the second, so an ELF object
;; does not link where the constructor would not run. The loader always runs a
;; shared object's, so that model omits the second.
(define (compiler-backend-library-init
  [target : be_state.CompilerBackendTarget]
  [shared-object? : bool]
  [externs : (& compiler_ir_types.CompilerIrExternSeq)]
  [calls : (& str)])
  (:cold) : String
  (cond
    [(or (string.eq calls "") (not (compiler-backend-c-export? externs))) ""]
    [(be_state.compiler-backend-target-elf? target)
      (str_cat.str-cat
        "    .section .init_array.00101,\"aw\",@init_array\n    .balign 8\n    .quad tl_library_init\n    .section .bss.tl_host_args,\"aw\",@nobits\n    .balign 8\n    .weak __tl_argc\n__tl_argc:\n    .zero 8\n    .weak __tl_argv\n__tl_argv:\n    .zero 8\n    .weak __tl_envp\n__tl_envp:\n    .zero 8\n    .data\n    .balign 8\n.L_tl_library_init_host:\n    .quad __tl_argc, __tl_argv, __tl_envp, gnu_get_libc_version"
        (if shared-object?
          ""
          ", _init")
        "\n    .text\ntl_library_init:\n    subq $8, %rsp\n    movslq %edi, %rdi\n    movq .L_tl_library_init_host(%rip), %rax\n    movq %rdi, (%rax)\n    movq .L_tl_library_init_host+8(%rip), %rax\n    movq %rsi, (%rax)\n    movq .L_tl_library_init_host+16(%rip), %rax\n    movq %rdx, (%rax)\n"
        calls
        "    addq $8, %rsp\n    ret\n")]
    [else
      (str_cat.str-cat
        "    .section .rdata,\"dr\"\n    .balign 8\n    .quad __xc_a\n    .section .CRT$XCL,\"dr\"\n    .balign 8\n    .quad tl_library_init\n    .text\n.seh_proc tl_library_init\ntl_library_init:\n    pushq %rsi\n    .seh_pushreg %rsi\n    pushq %rdi\n    .seh_pushreg %rdi\n    subq $8, %rsp\n    .seh_stackalloc 8\n    .seh_endprologue\n"
        calls
        "    addq $8, %rsp\n    popq %rdi\n    popq %rsi\n    ret\n    .seh_endproc\n")]))

(define (compiler-backend-uses-raw-thread-init?
  [name : i64]
  [plan : be_state.CompilerBackendRuntimePlan]
  [index : be_state.CompilerBackendProgramIndex]
  [runtime-index : (& be_state.CompilerBackendRuntimeIndex)]
  [collections : (& be_state.CompilerBackendProgramCollections)]) : bool
  (let
    [kinds : i64
      (be_state.compiler-backend-program-reference-kinds collections name)]
    (or
      (and
        (or
          (be_data.compiler-backend-runtime-index-calls? runtime-index name)
          (and
            (backend_label_i64_map.contains?
              (& collections.functions.seen)
              name)
            (match (be_facts.compiler-backend-index-signature index name)
              [(Some _ _) true]
              [(No) false])))
        (be_operand.compiler-backend-shared-object-forbidden-thread-symbol?
          (& (be_operand.compiler-backend-call-symbol-index name plan index))))
      (and
        (!= (bit-and kinds be_state.compiler-backend-reference-data) 0)
        (be_operand.compiler-backend-shared-object-forbidden-thread-symbol?
          (& (be_operand.compiler-backend-global-symbol-index index name))))
      (and
        (!= (bit-and kinds be_state.compiler-backend-reference-address) 0)
        (be_operand.compiler-backend-shared-object-forbidden-thread-symbol?
          (&
            (be_operand.compiler-backend-function-or-global-addr-symbol
              index
              name)))))))

(define (compiler-backend-references-raw-thread-init?
  [externs : (& compiler_ir_types.CompilerIrExternSeq)]
  [plan : be_state.CompilerBackendRuntimePlan]
  [index : be_state.CompilerBackendProgramIndex]
  [runtime-index : (& be_state.CompilerBackendRuntimeIndex)]
  [collections : (& be_state.CompilerBackendProgramCollections)]) : bool
  (when
    (or
      (compiler-backend-uses-raw-thread-init?
        cbi.compiler-builtin-id-tl-thread-init
        plan
        index
        runtime-index
        collections)
      (compiler-backend-uses-raw-thread-init?
        cbi.compiler-builtin-id-tl-linux-clone
        plan
        index
        runtime-index
        collections))
    (return true))
  ;; The builtin can be called directly or reached through an extern's
  ;; logical, source, or linker identity.
  (for [i (iterator.range 0 externs.len)]
    (match (compiler_ir_types.compiler-ir-extern-seq-borrow externs i)
      [(Extern name source _ _ _ link _ _ _ _ _ _)
        (when
          (or
            (compiler-backend-uses-raw-thread-init?
              name
              plan
              index
              runtime-index
              collections)
            (and
              (!= source name)
              (compiler-backend-uses-raw-thread-init?
                source
                plan
                index
                runtime-index
                collections))
            (and
              (!= link name)
              (!= link source)
              (compiler-backend-uses-raw-thread-init?
                link
                plan
                index
                runtime-index
                collections)))
          (return true))]))
  false)

;; Source builds already exclude command-line and declared link inputs from
;; closed links. The compile-to-assembly route can opt into a closed image
;; independently, so also check the extern declarations and hydrated archives.
(define (compiler-backend-compact-abort-candidate?
  [state : be_state.CompilerBackendState]
  [policy : be_state.CompilerBackendTargetPolicy]
  [externs : (& compiler_ir_types.CompilerIrExternSeq)]) : bool
  (unless
    (and
      (be_state.compiler-backend-state-closed-executable? state)
      (not policy.shared-object)
      (not (be_state.compiler-backend-state-archive-runtime? state))
      (not
        (be_state.compiler-backend-state-function-sections? state policy.target))
      (>=
        (+
          (be_state.compiler-backend-state-abort-site-counter state)
          (mir_obj.mir-data-sink-abort-count
            (be_state.compiler-backend-state-mir-data-sink-address state)))
        (if (be_state.compiler-backend-target-coff? policy.target)
          128
          512)))
    (return false))
  (for [i (iterator.range 0 externs.len)]
    (match (compiler_ir_types.compiler-ir-extern-seq-borrow externs i)
      [(Extern _ _ _ _ _ _ links _ _ _ _ _)
        (when
          (> (compiler_ast_types.ast-extern-link-input-list-len links) 0)
          (return false))]))
  true)

(define (compiler-backend-emit-program-buffer-after-index
  [type-segment-bases : i64]
  [target-policy : be_state.CompilerBackendTargetPolicy]
  [mode : be_state.CompilerBackendMode]
  [functions : (&mut compiler_ir_types.CompilerIrFunctionSeq)]
  [globals : (& compiler_ir_types.CompilerIrGlobalSeq)]
  [externs : (& compiler_ir_types.CompilerIrExternSeq)]
  [plan : be_state.CompilerBackendRuntimePlan]
  [runtime-index : be_state.CompilerBackendRuntimeIndex]
  [program-index : be_state.CompilerBackendProgramIndex]
  [spans : compiler_ir_types.CompilerSourceSpans]
  [globals-buf : text_buf.TextBuf]
  [collections : be_state.CompilerBackendProgramCollections]
  [emit-entry : bool]
  [crt-entry : bool]) : be_state.ResultCompilerBackendBuffer
  ;; Check before lowering operands. Select fusion and rematerialization can
  ;; emit operands through routines that only return assembly text.
  (when
    (and
      target-policy.shared-object
      (compiler-backend-references-raw-thread-init?
        externs
        plan
        program-index
        (& runtime-index)
        (& collections)))
    (return (Err (be_operand.compiler-backend-shared-object-thread-diagnostic))))
  (let
    [target : be_state.CompilerBackendTarget target-policy.target]
    [backend-state program-index.backend-state]
    [stream (be_state.compiler-backend-state-stream-state backend-state)]
    [streaming? (be_facts.compiler-backend-assembly-stream-active? stream)]
    [sink (be_state.compiler-backend-state-mir-data-sink-address backend-state)]
    [archive-runtime?
      (be_state.compiler-backend-state-archive-runtime? backend-state)]
    [debug? : bool (be_state.compiler-backend-state-debug-info? backend-state)]
    [_nocapture-summary : unit
      (if (and
        (not debug?)
        (be_state.compiler-backend-state-scalar-registers-enabled?
          backend-state))
        (compiler_regalloc.compiler-reg-nocapture-build-program! functions)
        (compiler_regalloc.compiler-reg-nocapture-clear!))]
    [closure-names : be_state.BackendSymbolSeq collections.functions.items]
    [strings : be_state.BackendStringSeq collections.strings.items]
    [str-descs : be_state.BackendStringSeq collections.str-descs.items]
    [bytes : be_state.BackendStringSeq collections.bytes.items]
    [floats : be_state.BackendFloatSeq collections.floats.items]
    [uses-avx2-i64-lane-id : bool collections.uses-avx2-i64-lane-id]
    [uses-avx512-i64-lane-id : bool collections.uses-avx512-i64-lane-id]
    [uses-tail-mask-table : bool collections.uses-tail-mask-table]
    [uses-f64-neg : bool collections.uses-f64-neg]
    [uses-f32-neg : bool collections.uses-f32-neg]
    [span-index : be_state.CompilerBackendSourceSpanIndex
      (be_state.compiler-backend-source-span-index-build-with-backend-state
        backend-state
        (& spans))]
    [runtime-features : runtime_common.CompilerBackendRuntimeFeatures
      (be_data.compiler-backend-runtime-features-for-emission
        target
        plan
        backend-state
        runtime-index
        (& collections.references)
        externs
        emit-entry)]
    [runtime-member? : bool
      (be_state.compiler-backend-state-select-runtime-member!
        backend-state
        (and
          emit-entry
          target-policy.linux
          (not (or crt-entry target-policy.shared-object))
          (runtime_common.compiler-backend-runtime-default?
            (& runtime-features))))]
    [inline-runtime? : bool (and emit-entry (not runtime-member?))]
    [direct-tail? : bool
      (and
        inline-runtime?
        (!= sink 0)
        (not target-policy.shared-object)
        (not archive-runtime?)
        (unsafe
          (deref (be_state.compiler-backend-state-view backend-state)).opt1))]
    (begin
      (cfg
        compile-profile
        (be_state.compiler-backend-profile-finish
          program-index.profile-state
          "collect"))
      (cfg
        compile-profile
        (be_state.compiler-backend-profile-start program-index.profile-state))
      (let
        ;; Prefix composition (string/bytes/float rodata, closure descriptors,
        ;; switch tables, runtime data, externs, debug prefix and the rendered
        ;; prefix string) is pure output text. Once the streaming emitter has
        ;; copied those bytes into the home-owned output stream, nothing reads
        ;; them again, so they are rewound rather than left resident in the
        ;; backend emit arena for the whole per-function loop.
        ;; Prefix helpers share a few ABI/rendering utilities with function
        ;; emission. Give them an entry-owned function carrier explicitly;
        ;; otherwise the compatibility getter installs one in the backend
        ;; state's process-lived owner on every batch entry.
        [prefix-previous-function-state-address : i64
          (be_state.compiler-backend-state-function-state-address backend-state)]
        [prefix-function-state : be_state.CompilerBackendFunctionState
          (be_state.compiler-backend-function-state-new)]
        [_prefix-function-state-install : unit
          (be_state.compiler-backend-state-install-function-state!
            backend-state
            prefix-function-state)]
        ;; Preserve the carrier across the prefix rewind; everything allocated
        ;; after this mark is pure prefix output and may be released once the
        ;; stream has consumed it.
        [prefix-mark : arena.ArenaMark (arena.mark)]
        [base-prefix-buf : text_buf.TextBuf
          (be_data.compiler-backend-emit-program-prefix-buffer
            type-segment-bases
            target
            functions
            (& collections.switch-functions)
            externs
            plan
            runtime-features
            program-index
            runtime-index
            closure-names
            (& collections.references)
            strings
            str-descs
            bytes
            (& collections.bytes-descs)
            floats
            uses-avx2-i64-lane-id
            uses-avx512-i64-lane-id
            uses-tail-mask-table
            uses-f64-neg
            uses-f32-neg
            globals-buf
            emit-entry
            runtime-member?
            crt-entry)]
        [prefix-buf : text_buf.TextBuf
          (text_buf.append
            (text_buf.append
              base-prefix-buf
              (be_scalar.compiler-backend-debug-prefix
                target
                functions
                program-index
                (& span-index)))
            (str_cat.str-cat
              (be_scalar.compiler-backend-dwarf-unit-directive
                target
                (& span-index)
                (& spans))
              (be_scalar.compiler-backend-backtrace-map-prefix
                target
                (be_state.compiler-backend-state-library-object? backend-state)
                target-policy.shared-object
                debug?)
              (be_scalar.compiler-backend-abort-table-prefix
                target
                (be_state.compiler-backend-state-function-sections?
                  backend-state
                  target)
                target-policy.shared-object)))]
        [function-input : text_buf.TextBuf
          (if streaming?
            (begin
              (compiler-backend-assembly-stream-append-buffer!
                prefix-buf
                backend-state
                stream
                true
                false)
              ;; The prefix bytes now live in the flushed output stream, and the
              ;; per-function caches that could still name region-owned strings
              ;; are cleared before the region goes away.
              (be_state.compiler-backend-state-user-symbol-cache-reset!
                backend-state)
              (be_facts.compiler-backend-state-slot-cache-epoch-bump!
                backend-state)
              (unsafe
                (arena.rewind prefix-mark))
              (text_buf.empty))
            prefix-buf)]
        [_prefix-function-state-retire : unit
          (begin
            (be_facts.compiler-backend-clear-function-owned-state!
              backend-state)
            (be_state.compiler-backend-state-set-function-state-address!
              backend-state
              prefix-previous-function-state-address))]
        (begin
          ;; Report the prefix-composition window before the next start
          ;; overwrites it, so it shows in the phase breakdown.
          (cfg
            compile-profile
            (be_state.compiler-backend-profile-finish
              program-index.profile-state
              "prefix"))
          (cfg
            compile-profile
            (be_state.compiler-backend-profile-start
              program-index.profile-state))
          (compiler-backend-cold-callees-install! functions externs)
          (match (compiler-backend-emit-functions-buffer-into
            type-segment-bases
            target
            mode
            functions
            globals
            externs
            plan
            program-index
            spans
            span-index
            emit-entry
            crt-entry
            function-input)
            [(Ok with-functions)
              (begin
                (compiler-backend-cold-callees-clear!)
                (cfg
                  compile-profile
                  (be_state.compiler-backend-profile-finish
                    program-index.profile-state
                    "functions"))
                (cfg
                  compile-profile-summary
                  (be_state.compiler-backend-profile-summary-emit
                    program-index.profile-state))
                (cfg
                  compile-profile
                  (be_state.compiler-backend-profile-start
                    program-index.profile-state))
                (let
                  [prune-opt-mir? : bool
                    (and
                      (be_state.compiler-backend-state-closed-executable?
                        backend-state)
                      (not archive-runtime?)
                      (mir_obj.mir-data-sink-has-optional? sink))]
                  [defer-so-trailers? : bool
                    (and target-policy.shared-object (!= sink 0))]
                  [emit-trailers
                    (lambda () : String
                      (str_cat.str-cat
                        (if defer-so-trailers?
                          ""
                          (be_scalar.compiler-backend-abort-table-trailer
                            target
                            target-policy.shared-object
                            (be_state.compiler-backend-state-abort-site-counter
                              backend-state)
                            (mir_obj.mir-data-sink-abort-kinds sink)
                            debug?
                            (and
                              emit-entry
                              (not crt-entry)
                              (not debug?)
                              (compiler-backend-compact-abort-candidate?
                                backend-state
                                target-policy
                                externs))))
                        (if defer-so-trailers?
                          ""
                          (be_scalar.compiler-backend-backtrace-map-trailer
                            target
                            (be_state.compiler-backend-state-library-object?
                              backend-state)
                            target-policy.shared-object
                            debug?))
                        (be_scalar.compiler-backend-debug-trailer
                          target
                          debug?
                          backend-state)))]
                  (match (compiler-backend-emit-closure-entry-adapters-buffer-into
                    type-segment-bases
                    target
                    closure-names
                    plan
                    program-index
                    (if prune-opt-mir?
                      with-functions
                      (text_buf.append with-functions (emit-trailers))))
                    [(Ok with-adapters)
                      (begin
                        (cfg
                          compile-profile
                          (be_state.compiler-backend-profile-finish
                            program-index.profile-state
                            "adapters"))
                        (cfg
                          compile-profile
                          (be_state.compiler-backend-profile-start
                            program-index.profile-state))
                        (let
                          [buf : text_buf.TextBuf
                            (text_buf.append
                              (text_buf.append
                                with-adapters
                                (str_cat.str-cat
                                  (be_scalar.compiler-backend-copy-thunk-text
                                    program-index)
                                  (if inline-runtime?
                                    (be_data.compiler-backend-runtime-functions-for-target
                                      target
                                      runtime-features
                                      (and
                                        (be_state.compiler-backend-target-elf?
                                          target)
                                        (be_state.compiler-backend-state-closed-executable?
                                          backend-state))
                                      (be_state.compiler-backend-state-optimize-for-size?
                                        backend-state)
                                      ;; COFF skips the assembly-level runtime
                                      ;; prune, so each helper gets its own
                                      ;; COMDAT (with associative `.pdata`) for
                                      ;; the linker's section GC to drop.
                                      (or
                                        (be_state.compiler-backend-target-coff?
                                          target)
                                        archive-runtime?)
                                      (not
                                        (or
                                          crt-entry
                                          target-policy.shared-object)))
                                    "")))
                              (cond
                                ;; An archive member's globals belong to the
                                ;; wrappers among the startup symbols.
                                [(be_state.compiler-backend-state-library-object?
                                    backend-state)
                                  (compiler-backend-library-init
                                    target
                                    target-policy.shared-object
                                    externs
                                    (&
                                      (if (be_state.compiler-backend-state-no-entry?
                                        backend-state)
                                        (be_data.compiler-backend-global-initializers
                                          type-segment-bases
                                          target
                                          globals
                                          program-index)
                                        (be_data.compiler-backend-startup-init-calls
                                          backend-state))))]
                                [(not emit-entry) ""]
                                [target-policy.shared-object
                                  (compiler-backend-shared-object-init
                                    (be_data.compiler-backend-global-initializers
                                      type-segment-bases
                                      target
                                      globals
                                      program-index))]
                                [else
                                  (be_data.compiler-backend-entry-for-target-with-crt
                                    type-segment-bases
                                    target
                                    plan
                                    globals
                                    crt-entry
                                    program-index)]))]
                          (begin
                            (cfg
                              compile-profile
                              (be_state.compiler-backend-profile-finish
                                program-index.profile-state
                                "compose_tail"))
                            (Ok
                              (if streaming?
                                (begin
                                  (compiler-backend-assembly-stream-append-buffer!
                                    buf
                                    backend-state
                                    stream
                                    direct-tail?
                                    target-policy.seh-unwind)
                                  (when
                                    prune-opt-mir?
                                    (let
                                      [out-buf : text_buf.TextBuf
                                        (compiler-backend-assembly-stream-output
                                          stream)]
                                      (with-arena
                                        mir-prune-scratch
                                        (let
                                          [rendered : String
                                            (text_buf.render out-buf)]
                                          (mir_obj.mir-prune-optional-functions!
                                            sink
                                            (& rendered))))
                                      (compiler-backend-assembly-stream-append-buffer!
                                        (text_buf.append
                                          (text_buf.empty)
                                          (emit-trailers))
                                        backend-state
                                        stream
                                        direct-tail?
                                        target-policy.seh-unwind)))
                                  (compiler-backend-assembly-stream-output
                                    stream))
                                (if prune-opt-mir?
                                  (begin
                                    (with-arena
                                      mir-prune-scratch
                                      (let
                                        [rendered : String
                                          (text_buf.render
                                            (text_buf.clone-text-buf (& buf)))]
                                        (mir_obj.mir-prune-optional-functions!
                                          sink
                                          (& rendered))))
                                    (text_buf.append buf (emit-trailers)))
                                  buf))))))]
                    [(Err message)
                      (begin
                        (cfg
                          compile-profile
                          (be_state.compiler-backend-profile-finish
                            program-index.profile-state
                            "adapters"))
                        (Err message))])))]
            [(Err message)
              (begin
                (compiler-backend-cold-callees-clear!)
                (cfg
                  compile-profile
                  (be_state.compiler-backend-profile-finish
                    program-index.profile-state
                    "functions"))
                (cfg
                  compile-profile-summary
                  (be_state.compiler-backend-profile-summary-emit
                    program-index.profile-state))
                (Err message))]))))))

;; Capture only the link identities while the program index is live. The final
;; pass runs after the index's emission scratch has been retired.
(define (compiler-backend-fold-export-hashes
  [index : be_state.CompilerBackendProgramIndex]
  [externs : (& compiler_ir_types.CompilerIrExternSeq)]) : (__tl_dyn-array i64)
  (let
    [hashes : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    (for [slot (iterator.range 0 externs.len)]
      (match (compiler_ir_types.compiler-ir-extern-seq-borrow externs slot)
        [(Extern name _ _ _ _ _ _ provided _ _ _ _)
          (when
            provided
            (let
              [entry : String
                (be_operand.compiler-backend-index-extern-link-symbol
                  index
                  name)]
              [body : String
                (be_operand.compiler-backend-function-symbol-index index name)]
              (__tl_array-push!
                hashes
                (runtime_prune.fold-symbol-hash (& entry)))
              (unless
                (string.eq entry body)
                (__tl_array-push!
                  hashes
                  (runtime_prune.fold-symbol-hash (& body))))))]))
    hashes))

(define (compiler-backend-emit-program-target-with-mode-buffer-with-type-segment-bases-and-crt-and-profile-state-prepared-backend-state
  [backend-state : be_state.CompilerBackendState]
  [type-segment-bases : i64]
  [program : compiler_ir_types.CompilerIrProgram]
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]
  [spans : compiler_ir_types.CompilerSourceSpans]
  [emit-entry : bool]
  [crt-entry : bool]
  [pic-emit? : bool]
  [export-hashes : (&mut (__tl_dyn-array i64))]
  [profile-state : profile_state.CompilerProfileState]) : be_state.ResultCompilerBackendBuffer
  (begin
    (be_state.compiler-backend-state-set-debug-info!
      backend-state
      (compiler_ir_types.compiler-source-spans-debug? (& spans)))
    (when
      (and
        (be_state.compiler-backend-state-shared-object-code-model?
          backend-state)
        (not (be_state.compiler-backend-target-elf? target)))
      (return
        (Err
          (box
            (compiler_diagnostic.compiler-diagnostic-at-start
              ""
              (compiler-backend-shared-object-target-message target))))))
    ;; Nothing runs an initializer in a raw image, so its global would read 0.
    (when
      pic-emit?
      (match (& program)
        [(Program globals _ _ _)
          (for [i (iterator.range 0 globals.len)]
            (match (compiler_ir_types.compiler-ir-global-seq-borrow globals i)
              [(Global name _ (Runtime _) _)
                (return
                  (Err
                    (compiler-backend-pic-error
                      (str_cat.str-cat
                        "backend: --pic cannot initialize global `"
                        (compiler_ir_types.compiler-ir-symbol-text name)
                        "` at startup; give it a constant initializer"))))]
              [_ unit]))]))
    (be_state.compiler-backend-state-set-library-object!
      backend-state
      (and (not emit-entry) (not pic-emit?)))
    (be_state.compiler-backend-state-set-emission-target-policy!
      backend-state
      (be_state.compiler-backend-target-policy-for-code-model
        target
        (be_state.compiler-backend-state-shared-object-code-model?
          backend-state)))
    (be_state.compiler-backend-state-set-metrics!
      backend-state
      (profile_state.compiler-profile-state-metrics profile-state))
    (be_facts.compiler-backend-state-set-emission-symbols!
      backend-state
      be_state.CompilerBackendEmissionSymbols.None)
    (be_state.compiler-backend-state-user-symbol-cache-reset! backend-state)
    (be_facts.compiler-backend-state-slot-cache-reset! backend-state)
    (compiler-backend-copy-thunks-reset! backend-state)
    (be_state.compiler-backend-state-set-abort-site-counter! backend-state 0)
    ;; A 4-byte table entry holding an absolute case address needs a
    ;; 32-bit-absolute relocation, which only a non-PIC, non-shared ELF image
    ;; below 2 GiB can carry; every other model keeps the rip-relative table.
    (be_state.compiler-backend-state-set-absolute-switch-ok!
      backend-state
      (and
        (not pic-emit?)
        (not
          (be_state.compiler-backend-state-shared-object-code-model?
            backend-state))
        (be_state.compiler-backend-target-elf? target)))
    (cfg
      test
      (profile_state.compiler-profile-metrics-reset-range!
        (be_state.compiler-backend-state-metrics backend-state)
        be_state.compiler-backend-phi-xmm-cycle-register-metric
        be_state.compiler-backend-census-metric-end)
      unit)
    (cfg
      test
      (compiler_regalloc.compiler-reg-liveness-census-reset!
        (be_state.compiler-backend-state-metrics backend-state))
      unit)
    (cfg
      compile-profile
      (be_state.compiler-backend-profile-start profile-state))
    ;; Seed builtin/runtime ids before the index build and fused pre-emission
    ;; sweep so all runtime-plan id predicates are lookup-only in scratch arenas.
    (cbi.compiler-builtin-refresh!)
    (match program
      [(Program globals functions externs _authority)
        ;; Build the program index ONCE over the function list and share
        ;; it with globals and function emission. This also resets the
        ;; frozen-globals table before the fused pre-emission sweep populates
        ;; and publishes it.
        (let
          [program-index : be_state.CompilerBackendProgramIndex
            (be_facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
              backend-state
              type-segment-bases
              (& globals)
              (& functions)
              (& externs)
              profile-state)]
          (begin
            (be_state.compiler-backend-state-set-function-sections!
              backend-state
              (compiler_ir_types.compiler-ir-function-seq-count (& functions)))
            (when
              (and
                (not pic-emit?)
                (be_state.compiler-backend-state-closed-link? backend-state))
              (set!
                (deref export-hashes)
                (in-arena
                  (be_state.compiler-backend-state-ensure-emission-arena!
                    backend-state)
                  (compiler-backend-fold-export-hashes
                    program-index
                    (& externs)))))
            (cfg
              compile-profile
              (be_state.compiler-backend-profile-finish profile-state "index"))
            (cfg
              compile-profile
              (be_state.compiler-backend-profile-start profile-state))
            (let
              [preemit : be_data.CompilerBackendPreemitPlan
                (be_data.compiler-backend-preemit-plan-and-collections
                  backend-state
                  (& globals)
                  (&mut functions)
                  (& externs))]
              [plan : be_state.CompilerBackendRuntimePlan preemit.plan]
              [runtime-index : be_state.CompilerBackendRuntimeIndex
                preemit.index]
              [collections : be_state.CompilerBackendProgramCollections
                preemit.collections]
              (begin
                (cfg
                  compile-profile
                  (be_state.compiler-backend-profile-finish
                    profile-state
                    "runtime_plan"))
                (cfg
                  compile-profile
                  (be_state.compiler-backend-profile-start profile-state))
                (match (be_data.compiler-backend-emit-globals
                  type-segment-bases
                  target
                  (& globals)
                  (& externs)
                  program-index)
                  [(Ok globals-buf)
                    (begin
                      (cfg
                        compile-profile
                        (be_state.compiler-backend-profile-finish
                          profile-state
                          "globals"))
                      (cfg
                        compile-profile
                        (be_state.compiler-backend-profile-start profile-state))
                      (let
                        [_
                          (try
                            (be_facts.compiler-backend-validate-program
                              globals
                              functions
                              externs
                              plan
                              program-index
                              (& runtime-index)
                              (& collections)
                              emit-entry))]
                        [emitted : be_state.ResultCompilerBackendBuffer
                          (compiler-backend-emit-program-buffer-after-index
                            type-segment-bases
                            (be_state.compiler-backend-state-emission-target-policy
                              backend-state)
                            mode
                            (&mut functions)
                            globals
                            externs
                            plan
                            runtime-index
                            program-index
                            spans
                            globals-buf
                            collections
                            emit-entry
                            crt-entry)]
                        emitted))]
                  [(Err message)
                    (begin
                      (cfg
                        compile-profile
                        (be_state.compiler-backend-profile-finish
                          profile-state
                          "globals"))
                      (Err message))])))))])))

(define (compiler-backend-emit-program-target-with-mode-buffer-with-type-segment-bases-and-crt-and-profile-state-backend-state
  [backend-state : be_state.CompilerBackendState]
  [type-segment-bases : i64]
  [program : compiler_ir_types.CompilerIrProgram]
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]
  [spans : compiler_ir_types.CompilerSourceSpans]
  [emit-entry : bool]
  [crt-entry : bool]
  [pic-emit? : bool]
  [export-hashes : (&mut (__tl_dyn-array i64))]
  [profile-state : profile_state.CompilerProfileState]) : be_state.ResultCompilerBackendBuffer
  (let
    [_emission-arena : arena.Arena
      (be_state.compiler-backend-state-ensure-emission-arena! backend-state)]
    [result : be_state.ResultCompilerBackendBuffer
      (compiler-backend-emit-program-target-with-mode-buffer-with-type-segment-bases-and-crt-and-profile-state-prepared-backend-state
        backend-state
        type-segment-bases
        program
        target
        mode
        spans
        emit-entry
        crt-entry
        pic-emit?
        export-hashes
        profile-state)]
    (be_facts.compiler-backend-clear-function-owned-state! backend-state)
    (be_state.compiler-backend-state-retire-function-state! backend-state)
    (be_state.compiler-backend-state-clear-emission-arena! backend-state)
    result))

(define (compiler-backend-assembly-stream-carry-home-current!
  [stream : be_state.CompilerBackendStreamState]
  [home-arena : arena.Arena]) : unit
  ;; Rendering/appending the retained group can grow `home-arena`; its stable
  ;; root remains the owner used by every later flush.
  (unsafe
    (set!
      (deref (be_state.compiler-backend-stream-state-ptr stream)).assembly-home-arena
      home-arena)))

;; Flush one raw function group. `scratch` is active on entry and rewound before
;; return; only the group's final text escapes into `home`. Legacy-emitted text
;; is final as emitted apart from its stack probes and, on Win64, its unwind
;; records, so the group is rendered once: straight into `home`, or into scratch
;; for the unwind lowering to write the home copy.
(define (compiler-backend-assembly-stream-flush-group
  [backend-state : be_state.CompilerBackendState]
  [stream : be_state.CompilerBackendStreamState]
  [out : text_buf.TextBuf]
  [group : text_buf.TextBuf]
  [scratch-mark : arena.ArenaMark]
  [home-arena : arena.Arena]) : text_buf.TextBuf
  (let
    [policy : be_state.CompilerBackendTargetPolicy
      (be_state.compiler-backend-state-emission-target-policy backend-state)]
    [kept : String
      (if policy.seh-unwind
        (be_peephole.compiler-backend-win64-lower-unwind
          stream
          (be_peephole.compiler-backend-expand-stack-probes
            (text_buf.render group)
            policy.linux)
          home-arena)
        (unsafe
          ;; unsafe: a bare handle to the same home arena keeps an `in-arena`
          ;; result from naming a caller region; the text lives in that arena,
          ;; whose owner outlives every use of it
          (in-arena
            (arena.from-raw-handle (arena.raw-handle home-arena))
            (be_peephole.compiler-backend-expand-stack-probes
              (text_buf.render group)
              policy.linux))))]
    [ipra-ctx : i64 (be_state.compiler-backend-stream-ipra-fold-ctx stream)]
    [_ipra : unit
      (when
        (!= ipra-ctx 0)
        (x64_ipra.mir-ipra-fold-text! ipra-ctx (& kept) backend-state))]
    [finished : text_buf.TextBuf
      (unsafe
        (in-arena
          (arena.from-raw-handle (arena.raw-handle home-arena))
          (text_buf.append out kept)))]
    (compiler-backend-assembly-stream-carry-home-current! stream home-arena)
    (unsafe
      (arena.rewind scratch-mark))
    finished))

(define (compiler-backend-assembly-stream-start!
  [stream : be_state.CompilerBackendStreamState]
  [raw-arena : arena.Arena]
  [raw-mark : arena.ArenaMark]
  [peephole-arena : arena.Arena]
  [peephole-mark : arena.ArenaMark]
  [home-arena : arena.Arena]) : unit
  (let
    ;; unsafe: the stream state keeps these buffers while raw-arena and
    ;; home-arena live; a bare arena parameter's allocation cannot leave the call.
    [batch : text_buf.TextBuf
      (unsafe
        (in-arena
          (arena.from-raw-handle (arena.raw-handle raw-arena))
          (text_buf.empty)))]
    [data : (MutPtr be_state.CompilerBackendStreamStateData)
      (be_state.compiler-backend-stream-state-ptr stream)]
    (unsafe
      (set! (deref data).assembly-raw-arena raw-arena)
      (set! (deref data).assembly-raw-mark raw-mark)
      (set! (deref data).assembly-peephole-arena peephole-arena)
      (set! (deref data).assembly-peephole-mark peephole-mark)
      (set!
        (deref data).assembly-out
        (in-arena
          (arena.from-raw-handle (arena.raw-handle home-arena))
          (text_buf.empty)))
      (set!
        (deref data).win64-xdata-ids
        (in-arena
          (arena.from-raw-handle (arena.raw-handle home-arena))
          (backend_string_i64_map.with-capacity 16)))
      (set! (deref data).win64-xdata-count 0)
      (set! (deref data).win64-unwind-end-count 0)
      (set! (deref data).assembly-home-arena home-arena)
      (set! (deref data).assembly-batch batch)
      (set! (deref data).assembly-batch-count 0)
      (set! (deref data).assembly-raw-ready false)
      (set! (deref data).assembly-active true))))

;; The prefix and -O1 MIR executable tail have no probe-sized decrements or
;; entry markers. Flush pending functions/adapters before reading the home
;; handle. Win64 plans tail unwind edits in emission scratch and writes home.
(define (compiler-backend-assembly-stream-append-buffer!
  [raw : text_buf.TextBuf]
  [backend-state : be_state.CompilerBackendState]
  [stream : be_state.CompilerBackendStreamState]
  [passthrough? : bool]
  [unwind? : bool]) : unit
  (compiler-backend-assembly-stream-flush-batch! backend-state stream)
  (when (text_buf.empty? (& raw)) (return unit))
  (let
    [data (be_state.compiler-backend-stream-state-ptr stream)]
    (unless
      passthrough?
      ;; Flush the text as one batch, which also lowers its unwind.
      (unsafe
        (set! (deref data).assembly-batch raw)
        (set! (deref data).assembly-batch-count 1))
      (return
        (compiler-backend-assembly-stream-flush-batch! backend-state stream)))
    (unsafe
      (let
        [home (arena.raw-handle (deref data).assembly-home-arena)]
        [kept
          (if unwind?
            (be_peephole.compiler-backend-win64-lower-unwind
              stream
              (text_buf.render raw)
              (arena.from-raw-handle home))
            (in-arena (arena.from-raw-handle home) (text_buf.render raw)))]
        (in-arena
          (arena.from-raw-handle home)
          (set!
            (deref data).assembly-out
            (text_buf.append (deref data).assembly-out kept)))))))

(define (compiler-backend-assembly-stream-begin-raw!
  [backend-state : be_state.CompilerBackendState]
  [stream : be_state.CompilerBackendStreamState]) : unit
  (let
    [data : be_state.CompilerBackendStreamStateData
      (be_state.compiler-backend-stream-state-data stream)]
    (when
      data.assembly-active
      (unsafe
        (arena.set! data.assembly-raw-arena))
      (unless
        data.assembly-raw-ready
        (unsafe
          (arena.rewind data.assembly-raw-mark))
        (compiler-backend-clear-function-emit-state! backend-state)
        (set! data.assembly-raw-ready true)
        (be_state.compiler-backend-stream-state-data-set! stream data)))))

(define (compiler-backend-assembly-stream-rewind-raw!
  [_stream : be_state.CompilerBackendStreamState]) : unit
  ;; Raw function text stays until its bounded batch is flushed.
  unit)

;; Flush the current bounded raw batch, then reclaim its arena before the next
;; batch. The output and metadata cursor survive in the home-owned stream.
(define (compiler-backend-assembly-stream-flush-batch!
  [backend-state : be_state.CompilerBackendState]
  [stream : be_state.CompilerBackendStreamState]) : unit
  (let
    [data : be_state.CompilerBackendStreamStateData
      (be_state.compiler-backend-stream-state-data stream)]
    (unless
      (or (not data.assembly-active) (text_buf.empty? (& data.assembly-batch)))
      (let
        [source-arena : arena.Arena (arena.current)]
        (unsafe
          (arena.set! data.assembly-peephole-arena))
        (let
          [flushed : text_buf.TextBuf
            (compiler-backend-assembly-stream-flush-group
              backend-state
              stream
              data.assembly-out
              data.assembly-batch
              data.assembly-peephole-mark
              data.assembly-home-arena)]
          ;; The flush may carry a grown home-arena head and the Win64 unwind
          ;; intern tables. Reload every field it published before updating
          ;; the assembly half of the same aggregate.
          [current : be_state.CompilerBackendStreamStateData
            (be_state.compiler-backend-stream-state-data stream)]
          (set! current.assembly-out flushed)
          (set! current.assembly-batch-count 0)
          (unsafe
            (arena.set! current.assembly-raw-arena))
          (unsafe
            (arena.rewind current.assembly-raw-mark))
          (set! current.assembly-batch (text_buf.empty))
          (compiler-backend-clear-function-emit-state! backend-state)
          (set! current.assembly-raw-ready true)
          (be_state.compiler-backend-stream-state-data-set! stream current)
          (unsafe
            (arena.set! source-arena)))))))

;; Append one function/adapter emission to the bounded raw batch.
(define (compiler-backend-assembly-stream-process-string!
  [raw-asm : String]
  [backend-state : be_state.CompilerBackendState]
  [stream : be_state.CompilerBackendStreamState]) : unit
  (let
    [data : be_state.CompilerBackendStreamStateData
      (be_state.compiler-backend-stream-state-data stream)]
    (when
      data.assembly-active
      (set! data.assembly-batch (text_buf.append data.assembly-batch raw-asm))
      (+= data.assembly-batch-count 1)
      (let
        [flush? : bool
          (>=
            data.assembly-batch-count
            be_state.compiler-backend-assembly-stream-batch-function-limit)]
        (be_state.compiler-backend-stream-state-data-set! stream data)
        (when
          flush?
          (compiler-backend-assembly-stream-flush-batch! backend-state stream))))))

(define (compiler-backend-assembly-stream-output
  [stream : be_state.CompilerBackendStreamState]) : text_buf.TextBuf
  (let
    [data : (Ptr be_state.CompilerBackendStreamStateData)
      (be_state.compiler-backend-stream-state-view stream)]
    (unsafe
      (if (deref data).assembly-active
        (deref data).assembly-out
        (text_buf.empty)))))

(define (compiler-backend-assembly-stream-finish!
  [backend-state : be_state.CompilerBackendState]
  [stream : be_state.CompilerBackendStreamState]) : text_buf.TextBuf
  (compiler-backend-assembly-stream-flush-batch! backend-state stream)
  (let
    [out : text_buf.TextBuf (compiler-backend-assembly-stream-output stream)]
    [data : (MutPtr be_state.CompilerBackendStreamStateData)
      (be_state.compiler-backend-stream-state-ptr stream)]
    (unsafe
      (set! (deref data).assembly-active false)
      (set!
        (deref data).assembly-raw-arena
        (unsafe
          (arena.from-raw-handle 0)))
      (set! (deref data).assembly-raw-mark (arena.mark-from-raw-handle 0))
      (set!
        (deref data).assembly-peephole-arena
        (unsafe
          (arena.from-raw-handle 0)))
      (set! (deref data).assembly-peephole-mark (arena.mark-from-raw-handle 0))
      (set! (deref data).assembly-batch (text_buf.empty))
      (set! (deref data).assembly-batch-count 0)
      (set! (deref data).assembly-raw-ready false))
    out))

(define (compiler-backend-assembly-stream-abort!
  [stream : be_state.CompilerBackendStreamState]) : unit
  (let
    [data : (MutPtr be_state.CompilerBackendStreamStateData)
      (be_state.compiler-backend-stream-state-ptr stream)]
    (unsafe
      (set! (deref data).assembly-active false)
      (set!
        (deref data).assembly-raw-arena
        (unsafe
          (arena.from-raw-handle 0)))
      (set! (deref data).assembly-raw-mark (arena.mark-from-raw-handle 0))
      (set!
        (deref data).assembly-peephole-arena
        (unsafe
          (arena.from-raw-handle 0)))
      (set! (deref data).assembly-peephole-mark (arena.mark-from-raw-handle 0))
      (set!
        (deref data).assembly-home-arena
        (unsafe
          (arena.from-raw-handle 0)))
      (set! (deref data).assembly-out (text_buf.empty))
      (set! (deref data).assembly-batch (text_buf.empty))
      (set! (deref data).assembly-batch-count 0)
      (set! (deref data).assembly-raw-ready false))))

;; PIC emits the whole program as one text. MIR and legacy text are final as
;; emitted apart from the legacy stack probes, lowered here for the target.
(define (compiler-backend-whole-text-finish
  [asm : String]
  [target : be_state.CompilerBackendTarget]) : String
  (be_peephole.compiler-backend-expand-stack-probes
    asm
    (be_state.compiler-backend-target-policy-new target).linux))

(define (compiler-backend-emit-program-target-with-mode-final-buffer-with-type-segment-bases-and-crt-and-profile-state-backend-state
  [backend-state : be_state.CompilerBackendState]
  [type-segment-bases : i64]
  [program : compiler_ir_types.CompilerIrProgram]
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]
  [spans : compiler_ir_types.CompilerSourceSpans]
  [emit-entry : bool]
  [crt-entry : bool]
  [profile-state : profile_state.CompilerProfileState]) : be_state.ResultCompilerBackendBuffer
  ;; Stream functions and adapters to the output in bounded batches.
  ;; Each function's raw arena is rewound as soon as its final output chunk is
  ;; copied home, so the backend never retains the program's raw function text.
  (let
    [export-hashes : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [home-arena : arena.Arena (arena.current)]
    [stream : be_state.CompilerBackendStreamState
      (be_state.compiler-backend-state-stream-state backend-state)]
    [_set-emission-arena : unit
      (be_state.compiler-backend-state-set-emission-arena!
        backend-state
        home-arena)]
    [emit-arena : arena.Arena (arena.make)]
    [raw-arena : arena.Arena (arena.make)]
    [peephole-arena : arena.Arena (arena.make)]
    (unsafe
      (arena.set! raw-arena))
    (let
      [raw-mark : arena.ArenaMark (arena.mark)]
      (unsafe
        (arena.set! peephole-arena))
      (let
        [peephole-mark : arena.ArenaMark (arena.mark)]
        (unsafe
          (arena.set! emit-arena))
        (compiler-backend-assembly-stream-start!
          stream
          raw-arena
          raw-mark
          peephole-arena
          peephole-mark
          home-arena)
        (let
          [emitted : be_state.ResultCompilerBackendBuffer
            (compiler-backend-emit-program-target-with-mode-buffer-with-type-segment-bases-and-crt-and-profile-state-backend-state
              backend-state
              type-segment-bases
              program
              target
              mode
              spans
              emit-entry
              crt-entry
              false
              (&mut export-hashes)
              profile-state)]
          [stream-data : (MutPtr be_state.CompilerBackendStreamStateData)
            (be_state.compiler-backend-stream-state-ptr stream)]
          (match emitted
            [(Ok _)
              (let
                [final-home-arena : arena.Arena
                  (unsafe
                    (deref stream-data).assembly-home-arena)]
                [final : text_buf.TextBuf
                  (compiler-backend-assembly-stream-finish!
                    backend-state
                    stream)]
                (unsafe
                  (arena.destroy emit-arena))
                (unsafe
                  (arena.destroy raw-arena))
                (unsafe
                  (arena.set! final-home-arena))
                (unsafe
                  (arena.destroy peephole-arena))
                (compiler-backend-clear-scratch-escaped-emit-state!
                  backend-state)
                (compiler-backend-fold-mir-functions!
                  backend-state
                  (& export-hashes)
                  emit-entry)
                (cond
                  [(be_state.compiler-backend-state-emission-target-policy
                      backend-state).shared-object
                    (if (=
                      (be_state.compiler-backend-state-mir-data-sink-address
                        backend-state)
                      0)
                      (be_data.compiler-backend-shared-object-assembly
                        (text_buf.render final))
                      (Ok final))]
                  [(and
                      (be_state.compiler-backend-state-closed-executable?
                        backend-state)
                      (or
                        (be_state.compiler-backend-target-elf? target)
                        (be_state.compiler-backend-state-optimize-for-size?
                          backend-state)))
                    (Ok
                      (text_buf.append
                        (text_buf.empty)
                        (compiler-backend-closed-executable-finish
                          backend-state
                          target
                          (& export-hashes)
                          (text_buf.render final))))]
                  [(and
                      emit-entry
                      (be_state.compiler-backend-state-tail-merging-enabled?
                        backend-state)
                      (not
                        (be_state.compiler-backend-state-optimize-for-size?
                          backend-state))
                      (not
                        (be_state.compiler-backend-state-debug-info?
                          backend-state))
                      (be_state.compiler-backend-state-emission-target-policy
                        backend-state).windows)
                    (Ok
                      (text_buf.append
                        (text_buf.empty)
                        (compiler-backend-fold-closed-image
                          backend-state
                          target
                          (& export-hashes)
                          (text_buf.render final))))]
                  [else (Ok final)]))]
            [(Err message)
              (let
                [owned-message : (Box compiler_diagnostic.CompilerDiagnostic)
                  (in-arena
                    home-arena
                    (box
                      (compiler_diagnostic.compiler-diagnostic-copy
                        (deref message))))]
                (compiler-backend-assembly-stream-abort! stream)
                (unsafe
                  (arena.destroy emit-arena))
                (unsafe
                  (arena.destroy raw-arena))
                (unsafe
                  (arena.set! home-arena))
                (unsafe
                  (arena.destroy peephole-arena))
                (compiler-backend-cold-callees-clear!)
                (compiler-backend-clear-scratch-escaped-emit-state!
                  backend-state)
                (Err owned-message))]))))))

(define (compiler-backend-emit-program-target-with-mode-final-buffer-with-pools-and-crt-and-profile-state-backend-state
  [backend-state : be_state.CompilerBackendState]
  [pools : compiler_ast_types.AstNodePoolContext]
  [program : compiler_ir_types.CompilerIrProgram]
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]
  [spans : compiler_ir_types.CompilerSourceSpans]
  [emit-entry : bool]
  [crt-entry : bool]
  [profile-state : profile_state.CompilerProfileState]) : be_state.ResultCompilerBackendBuffer
  (let
    [problem : String
      (compiler-backend-state-authorize-return-storage!
        backend-state
        pools
        program
        target)]
    (if (> (string.string-length problem) 0)
      (be_state.ResultCompilerBackendBuffer.Err
        (be_state.compiler-backend-return-storage-authority-diagnostic problem))
      (compiler-backend-emit-program-target-with-mode-final-buffer-with-type-segment-bases-and-crt-and-profile-state-backend-state
        backend-state
        (compiler_ast_types.ast-node-pool-context-type-segment-bases pools)
        program
        target
        mode
        spans
        emit-entry
        crt-entry
        profile-state))))

(define (compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
  [backend-state : be_state.CompilerBackendState]
  [pools : compiler_ast_types.AstNodePoolContext]
  [program : compiler_ir_types.CompilerIrProgram]
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]
  [spans : compiler_ir_types.CompilerSourceSpans]
  [emit-entry : bool]
  [crt-entry : bool]
  [profile-state : profile_state.CompilerProfileState]) : mir_obj.ResultMirObjectUnit
  (let
    [sink (mir_obj.mir-data-sink-attach! backend-state target)]
    (mir_obj.mir-data-sink-detach-and-finish
      backend-state
      sink
      (compiler-backend-emit-program-target-with-mode-final-buffer-with-pools-and-crt-and-profile-state-backend-state
        backend-state
        pools
        program
        target
        mode
        spans
        emit-entry
        crt-entry
        profile-state))))

(define (compiler-backend-state-reset-stream-home-arena!
  [backend-state : be_state.CompilerBackendState]
  [home : arena.Arena]) : unit
  (let
    [stream : be_state.CompilerBackendStreamState
      (be_state.compiler-backend-state-stream-state backend-state)]
    [data : (MutPtr be_state.CompilerBackendStreamStateData)
      (be_state.compiler-backend-stream-state-ptr stream)]
    (unsafe
      (set! (deref data).assembly-home-arena home))))

(define (compiler-backend-shared-object-mir-trailers
  [backend-state : be_state.CompilerBackendState]
  [target : be_state.CompilerBackendTarget]
  [unit-out : (& mir_obj.MirObjectUnit)]) : String
  (let
    [debug? : bool (be_state.compiler-backend-state-debug-info? backend-state)]
    [sites : i64
      (+
        (be_state.compiler-backend-state-abort-site-counter backend-state)
        unit-out.fn-rows.len)]
    (str_cat.str-cat
      (be_scalar.compiler-backend-abort-table-trailer
        target
        true
        sites
        0
        debug?
        false)
      (be_scalar.compiler-backend-backtrace-map-trailer
        target
        (be_state.compiler-backend-state-library-object? backend-state)
        true
        debug?))))

(define (compiler-backend-print-mir-asm-buf
  [backend-state : be_state.CompilerBackendState]
  [target : be_state.CompilerBackendTarget]
  [unit-out : (& u mir_obj.MirObjectUnit)]) : be_state.ResultCompilerBackendBuffer
  (if (be_state.compiler-backend-state-shared-object-code-model? backend-state)
    (let
      [caller-arena : arena.Arena (arena.current)]
      [caller-handle : i64 (arena.raw-handle caller-arena)]
      [tmp : arena.Arena (arena.make)]
      [tmp-handle : i64 (arena.raw-handle tmp)]
      (unsafe
        (arena.set! tmp))
      (let
        [tb : text_buf.TextBuf
          (mir_print.mir-object-unit-print-asm-buf-with-mode unit-out true)]
        [trailers : String
          (compiler-backend-shared-object-mir-trailers
            backend-state
            target
            unit-out)]
        [res : be_state.ResultCompilerBackendBuffer
          (be_data.compiler-backend-shared-object-assembly
            (text_buf.render
              (if (> (string.string-length (& trailers)) 0)
                (text_buf.append tb trailers)
                tb)))]
        (unsafe
          (arena.set! caller-arena))
        (let
          [out : be_state.ResultCompilerBackendBuffer
            (match res
              [(Ok buf)
                (let
                  [rendered : String
                    (in-arena
                      (unsafe
                        (arena.from-raw-handle tmp-handle))
                      (text_buf.render buf))]
                  (be_state.ResultCompilerBackendBuffer.Ok
                    (text_buf.append
                      (text_buf.empty)
                      (string.copy (& rendered)))))]
              [(Err diag)
                (be_state.ResultCompilerBackendBuffer.Err
                  (in-arena
                    (unsafe
                      (arena.from-raw-handle caller-handle))
                    (box
                      (compiler_diagnostic.compiler-diagnostic-copy
                        (deref diag)))))])]
          (unsafe
            (arena.tl_arena_destroy tmp-handle))
          out)))
    (be_state.ResultCompilerBackendBuffer.Ok
      (mir_print.mir-object-unit-print-asm-buf unit-out))))

(define (compiler-backend-print-mir-asm
  [backend-state : be_state.CompilerBackendState]
  [target : be_state.CompilerBackendTarget]
  [unit-out : (& u mir_obj.MirObjectUnit)]) : be_state.ResultCompilerBackend
  (let
    [caller-arena : arena.Arena (arena.current)]
    [caller-handle : i64 (arena.raw-handle caller-arena)]
    [tmp : arena.Arena (arena.make)]
    [tmp-handle : i64 (arena.raw-handle tmp)]
    (unsafe
      (arena.set! tmp))
    (let
      [res : be_state.ResultCompilerBackend
        (match (compiler-backend-print-mir-asm-buf
          backend-state
          target
          unit-out)
          [(Ok buf) (be_state.ResultCompilerBackend.Ok (text_buf.render buf))]
          [(Err diag) (be_state.ResultCompilerBackend.Err diag)])]
      (unsafe
        (arena.set! caller-arena))
      (let
        [out : be_state.ResultCompilerBackend
          (match res
            [(Ok rendered)
              (be_state.ResultCompilerBackend.Ok (string.copy (& rendered)))]
            [(Err diag)
              (be_state.ResultCompilerBackend.Err
                (in-arena
                  (unsafe
                    (arena.from-raw-handle caller-handle))
                  (box
                    (compiler_diagnostic.compiler-diagnostic-copy (deref diag)))))])]
        (unsafe
          (arena.tl_arena_destroy tmp-handle))
        out))))

(define (compiler-backend-print-mir-pic
  [backend-state : be_state.CompilerBackendState]
  [target : be_state.CompilerBackendTarget]
  [unit-out : (& u mir_obj.MirObjectUnit)]) : be_state.ResultCompilerBackendPic
  (let
    [caller-arena : arena.Arena (arena.current)]
    [caller-handle : i64 (arena.raw-handle caller-arena)]
    [tmp : arena.Arena (arena.make)]
    [tmp-handle : i64 (arena.raw-handle tmp)]
    (unsafe
      (arena.set! tmp))
    (let
      [res : be_state.ResultCompilerBackend
        (match (compiler-backend-print-mir-asm-buf
          backend-state
          target
          unit-out)
          [(Ok buf) (be_state.ResultCompilerBackend.Ok (text_buf.render buf))]
          [(Err diag) (be_state.ResultCompilerBackend.Err diag)])]
      (unsafe
        (arena.set! caller-arena))
      (let
        [out : be_state.ResultCompilerBackendPic
          (match res
            [(Ok final-text) (compiler-backend-pic-asm (& final-text) target)]
            [(Err diag)
              (be_state.ResultCompilerBackendPic.Err
                (in-arena
                  (unsafe
                    (arena.from-raw-handle caller-handle))
                  (box
                    (compiler_diagnostic.compiler-diagnostic-copy (deref diag)))))])]
        (unsafe
          (arena.tl_arena_destroy tmp-handle))
        out))))

(define (compiler-backend-emit-program-mir-object-pic-with-pools-and-crt-and-profile-state-backend-state
  [backend-state : be_state.CompilerBackendState]
  [pools : compiler_ast_types.AstNodePoolContext]
  [program : compiler_ir_types.CompilerIrProgram]
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]
  [spans : compiler_ir_types.CompilerSourceSpans]
  [emit-entry : bool]
  [crt-entry : bool]
  [profile-state : profile_state.CompilerProfileState]) : mir_obj.ResultMirObjectUnit
  (let
    [problem : String
      (compiler-backend-state-authorize-return-storage!
        backend-state
        pools
        program
        target)]
    (if (> (string.string-length problem) 0)
      (mir_obj.ResultMirObjectUnit.Err
        (be_state.compiler-backend-return-storage-authority-diagnostic problem))
      (let
        [sink (mir_obj.mir-data-sink-attach! backend-state target)]
        [export-hashes : (__tl_dyn-array i64) (__tl_make-array i64 0)]
        [raw-res : be_state.ResultCompilerBackendBuffer
          (compiler-backend-emit-program-target-with-mode-buffer-with-type-segment-bases-and-crt-and-profile-state-backend-state
            backend-state
            (compiler_ast_types.ast-node-pool-context-type-segment-bases pools)
            program
            target
            mode
            spans
            emit-entry
            crt-entry
            true
            (&mut export-hashes)
            profile-state)]
        [peep-res : be_state.ResultCompilerBackendBuffer
          (match raw-res
            [(Ok buf)
              (compiler-backend-fold-mir-functions!
                backend-state
                (& export-hashes)
                emit-entry)
              (Ok
                (text_buf.append
                  (text_buf.empty)
                  (compiler-backend-whole-text-finish
                    (text_buf.render buf)
                    target)))]
            [(Err diag) (Err diag)])]
        (mir_obj.mir-data-sink-detach-and-finish backend-state sink peep-res)))))

(define (compiler-backend-emit-program-mir-asm-buf-with-pools-and-crt-and-profile-state-backend-state
  [backend-state : be_state.CompilerBackendState]
  [pools : compiler_ast_types.AstNodePoolContext]
  [program : compiler_ir_types.CompilerIrProgram]
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]
  [spans : compiler_ir_types.CompilerSourceSpans]
  [emit-entry : bool]
  [crt-entry : bool]
  [profile-state : profile_state.CompilerProfileState]) : be_state.ResultCompilerBackendBuffer
  (let
    [caller-arena : arena.Arena (arena.current)]
    [caller-handle : i64 (arena.raw-handle caller-arena)]
    [mir-arena : arena.Arena (arena.make)]
    [mir-handle : i64 (arena.raw-handle mir-arena)]
    (unsafe
      (arena.set! mir-arena))
    (let
      [emitted
        (compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
          backend-state
          pools
          program
          target
          mode
          spans
          emit-entry
          crt-entry
          profile-state)]
      (unsafe
        (arena.set! caller-arena))
      (compiler-backend-state-reset-stream-home-arena!
        backend-state
        caller-arena)
      (let
        [res : be_state.ResultCompilerBackendBuffer
          (match emitted
            [(Ok unit-out)
              (compiler-backend-print-mir-asm-buf
                backend-state
                target
                (& unit-out))]
            [(Err diagnostic)
              (be_state.ResultCompilerBackendBuffer.Err
                (in-arena
                  (unsafe
                    (arena.from-raw-handle caller-handle))
                  (box
                    (compiler_diagnostic.compiler-diagnostic-copy
                      (deref diagnostic)))))])]
        (unsafe
          (arena.tl_arena_destroy mir-handle))
        res))))

(define (compiler-backend-emit-program-mir-asm-with-pools-and-crt-and-profile-state-backend-state
  [backend-state : be_state.CompilerBackendState]
  [pools : compiler_ast_types.AstNodePoolContext]
  [program : compiler_ir_types.CompilerIrProgram]
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]
  [spans : compiler_ir_types.CompilerSourceSpans]
  [emit-entry : bool]
  [crt-entry : bool]
  [profile-state : profile_state.CompilerProfileState]) : be_state.ResultCompilerBackend
  (match (compiler-backend-emit-program-mir-asm-buf-with-pools-and-crt-and-profile-state-backend-state
    backend-state
    pools
    program
    target
    mode
    spans
    emit-entry
    crt-entry
    profile-state)
    [(Ok buf) (be_state.ResultCompilerBackend.Ok (text_buf.render buf))]
    [(Err diagnostic) (be_state.ResultCompilerBackend.Err diagnostic)]))

;; Last, over the final bodies of a closed image: identical functions share
;; one body (runtime_prune.fold-identical-functions).
;; Typed MIR functions are encoded after the closed-image text passes, so
;; they fold their identical bodies on their own (compiler_x64_mir_shrink), in
;; every complete native link without debug info, -O1 included. First, in
;; every compile, located abort calls share their argument staging through
;; abort thunks (mir_shrink.outline-abort-thunks!).
(define (compiler-backend-fold-mir-functions!
  [backend-state : be_state.CompilerBackendState]
  [export-hashes : (& (__tl_dyn-array i64))]
  [emit-entry : bool]) : unit
  (let
    [sink (be_state.compiler-backend-state-mir-data-sink-address backend-state)]
    [opt-size? : bool
      (be_state.compiler-backend-state-optimize-for-size? backend-state)]
    [o2? : bool
      (be_state.compiler-backend-state-scalar-registers-enabled? backend-state)]
    [closed-exec? : bool
      (be_state.compiler-backend-state-closed-executable? backend-state)]
    [debug? : bool (be_state.compiler-backend-state-debug-info? backend-state)]
    [policy : be_state.CompilerBackendTargetPolicy
      (be_state.compiler-backend-state-emission-target-policy backend-state)]
    [coff? : bool (be_state.compiler-backend-target-coff? policy.target)]
    [arg-entry-gate? : bool
      (and emit-entry o2? (not debug?) (not policy.shared-object))]
    (with
      ([shrink-arena (arena.make) arena.destroy-safe!])
      (in-arena
        shrink-arena
        (when
          (and (!= sink 0) (mir_shrink.outline-abort-thunks! sink true))
          unit)
        (when
          (be_state.compiler-backend-state-closed-link? backend-state)
          (mir_shrink.fold-identical-functions! sink export-hashes)
          (when
            closed-exec?
            (when
              arg-entry-gate?
              (mir_shrink.take-image-arg-entries! sink export-hashes))
            (cond
              [opt-size?
                (mir_shrink.merge-tails! sink true true)
                (unless debug? (mir_shrink.outline-runs! sink true))]
              [o2?
                (mir_shrink.outline-runs! sink false)
                (mir_shrink.merge-tails! sink false true)]
              [else unit])))
        (when
          (and (!= sink 0) (not closed-exec?) (or opt-size? o2?))
          (when
            (and arg-entry-gate? (not coff?))
            (mir_shrink.take-image-arg-entries! sink export-hashes))
          (mir_shrink.merge-tails! sink opt-size? false))))))

(define (compiler-backend-fold-closed-image
  [backend-state : be_state.CompilerBackendState]
  [target : be_state.CompilerBackendTarget]
  [export-hashes : (& (__tl_dyn-array i64))]
  [asm : String]) : String
  (if (and
    (be_state.compiler-backend-state-closed-executable? backend-state)
    (not (be_state.compiler-backend-state-debug-info? backend-state)))
    (runtime_prune.fold-identical-functions
      asm
      export-hashes
      (be_state.compiler-backend-target-coff? target))
    asm))

;; The closed program is the whole text, so only now are helper fragments
;; known dead.
;; A program linked against a prebuilt stdlib archive is not the whole text:
;; archive members call runtime entry points (`tl_alloc16`, `tl_array_zero`,
;; ...) this text never names, so every helper stays and the linker's section
;; GC drops what no object references.
(define (compiler-backend-closed-executable-finish
  [backend-state : be_state.CompilerBackendState]
  [target : be_state.CompilerBackendTarget]
  [export-hashes : (& (__tl_dyn-array i64))]
  [asm : String]) : String
  (let
    [coff? : bool (be_state.compiler-backend-target-coff? target)]
    ;; COFF retains its runtime fragments and unwind records here.
    [kept : String
      (if (or
        coff?
        (be_state.compiler-backend-state-archive-runtime? backend-state))
        asm
        (let
          [sink-addr : i64
            (be_state.compiler-backend-state-mir-data-sink-address
              backend-state)]
          ;; MIR functions reach helpers through object relocations, not text.
          [mir-roots (mir_obj.mir-data-sink-fn-syms-at sink-addr)]
          [empty-starts : (__tl_dyn-array i64) (__tl_make-array i64 0)]
          [empty-ends : (__tl_dyn-array i64) (__tl_make-array i64 0)]
          (runtime_prune.prune-with-ranges!
            asm
            0
            (&mut empty-starts)
            (&mut empty-ends)
            (& mir-roots))))]
    (compiler-backend-fold-closed-image backend-state target export-hashes kept)))

(define (compiler-backend-lower-mode-for-target
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]) : compiler_lower.CompilerLowerMode
  (match mode
    [(Sse2)
      (match target
        [(be_state.CompilerBackendTarget.Linux)
          (compiler_lower.CompilerLowerMode.LinuxSse2)]
        [(be_state.CompilerBackendTarget.Windows)
          (compiler_lower.CompilerLowerMode.WindowsSse2)])]
    [(Avx2)
      (match target
        [(be_state.CompilerBackendTarget.Linux)
          (compiler_lower.CompilerLowerMode.LinuxAvx2)]
        [(be_state.CompilerBackendTarget.Windows)
          (compiler_lower.CompilerLowerMode.WindowsAvx2)])]
    [(Avx512)
      (match target
        [(be_state.CompilerBackendTarget.Linux)
          (compiler_lower.CompilerLowerMode.LinuxAvx512)]
        [(be_state.CompilerBackendTarget.Windows)
          (compiler_lower.CompilerLowerMode.WindowsAvx512)])]
    [_
      (match target
        [(be_state.CompilerBackendTarget.Linux)
          (compiler_lower.CompilerLowerMode.LinuxScalar)]
        [(be_state.CompilerBackendTarget.Windows)
          (compiler_lower.CompilerLowerMode.WindowsScalar)])]))

(define (compiler-backend-lower-source-for-target
  [src : String]
  [target : be_state.CompilerBackendTarget]) : compiler_lower.ResultCompilerLower
  (when
    (compiler_lower.lower-resetting-entry-in-live-session?)
    (return
      (compiler_lower.lower-resetting-entry-live-session-error
        "compiler-backend-lower-source-for-target"
        "<source>")))
  (let
    [request : compiler_lower.CompilerLowerRequest
      (compiler_lower.compiler-lower-request
        (compiler-backend-lower-mode-for-target target (Scalar)))]
    (set! request.executable true)
    (compiler_lower.lower-compiler-source-with-request
      "<source>"
      src
      (& request))))

;; Additive jobs share the enclosing node/name owners and use private import
;; and typecheck request state; they never reset the enclosing session.
(define (compiler-backend-lower-source-for-target-in-session
  [src : String]
  [target : be_state.CompilerBackendTarget]) : compiler_lower.ResultCompilerLower
  (let
    [request : compiler_lower.CompilerLowerRequest
      (compiler_lower.compiler-lower-request
        (compiler-backend-lower-mode-for-target target (Scalar)))]
    (set! request.in-session true)
    (set! request.executable true)
    (compiler_lower.lower-compiler-source-with-request
      "<source>"
      src
      (& request))))

(define (compiler-backend-string-count
  [text : (& text str)]
  [needle : (& needle str)]) : i64
  (let
    [text-len : i64 (string.string-length text)]
    [needle-len : i64 (string.string-length needle)]
    (if (= needle-len 0)
      0
      (let
        [i : i64 0]
        [count : i64 0]
        (while (<= (+ i needle-len) text-len)
          (if (be_operand.compiler-backend-string-prefix-at? text needle i)
            (begin
              (+= count 1)
              (+= i needle-len))
            (+= i 1)))
        count))))

(define compiler-backend-pic-asm-prefix : String
  ".text\n.L_tl_pic_image_base:\n")

(define (compiler-backend-string-find-from
  [text : (& text str)]
  [needle : (& needle str)]
  [start : i64]) : i64
  (let
    [text-len : i64 (string.string-length text)]
    [needle-len : i64 (string.string-length needle)]
    (if (= needle-len 0)
      start
      (if (= needle-len 1)
        (string.index-of-byte
          (& text)
          start
          (cast (string.string-ref needle 0) : u8))
        (let
          [i : i64 start]
          [found : i64 -1]
          [done : bool false]
          (while (not done)
            (if (<= (+ i needle-len) text-len)
              (if (be_operand.compiler-backend-string-prefix-at? text needle i)
                (begin
                  (set! found i)
                  (set! done true))
                (+= i 1))
              (set! done true)))
          found)))))

(define compiler-backend-pic-extern-message : String
  "backend: --pic supports only internal references; extern symbols are not supported")
(define compiler-backend-pic-slot-message : String
  "backend: --pic could not map every absolute pointer fixup to an 8-byte data slot")

(define (compiler-backend-pic-section-name [name : (& str)]) : String
  (cond
    [(string.eq name ".data") "data"]
    [(or (string.eq name ".rdata") (string.eq name ".rodata")) "rodata"]
    [else ""]))

(defenum ResultCompilerBackendPicSlots
  (:must-use)
  (Ok i64)
  (Err String))

;; Resolve every section's relocations and count the absolute pointer slots in
;; data and rodata.
(define (compiler-backend-pic-slots!
  [image : (&mut img asm.Image)]
  [values : (&mut asm_resolve.Values)]) : ResultCompilerBackendPicSlots
  (let
    [count : i64 0]
    (for [id (iterator.range 0 image.items.len)]
      (let
        [bytes
          (asm.materialize!
            (&mut (array-ref image.items.slots id))
            id
            (& image.table))]
        (try (asm_resolve.apply-fields! image id values (&mut bytes))))
      (let
        [section : (& img asm.Section) (& (array-ref image.items.slots id))]
        [data?
          (not
            (string.eq (compiler-backend-pic-section-name (& section.name)) ""))]
        ;; The debug backtrace map belongs to the ordinary link, outside the
        ;; runtime-free image's data and rodata fixup table.
        [backtrace?
          (or
            (string.eq (& section.name) ".typelisp_backtrace")
            (string.eq (& section.name) ".rdata$TLBT"))]
        (for [i (iterator.range 0 section.relocations.len)]
          (let
            [reloc : (& img asm.Rela)
              (& (array-ref section.relocations.slots i))]
            (cond
              ;; Both object formats use type 1 for an absolute 64-bit field.
              [(= reloc.ty 1)
                (match (& reloc.target)
                  [(Named symbol)
                    (unless
                      (and
                        (or data? backtrace?)
                        (= reloc.addend 0)
                        (>= (array-ref values.items symbol).section 0)
                        (>= reloc.offset 0)
                        (<= (+ reloc.offset 8) section.size)
                        (= (% reloc.offset 8) 0))
                      (return
                        (Err
                          (string.copy (& compiler-backend-pic-slot-message)))))
                    (when data? (+= count 1))]
                  [_
                    (return
                      (Err (string.copy (& compiler-backend-pic-slot-message))))])]
              ;; Leave PC-relative references, Win64 RVAs, and ELF local-exec
              ;; TLS offsets in the assembly for its ordinary assembler.
              [(if image.coff
                  (or (= reloc.ty 3) (= reloc.ty 4))
                  (or
                    (= reloc.ty 2)
                    (= reloc.ty 4)
                    (= reloc.ty 13)
                    (= reloc.ty 15)
                    (= reloc.ty 23)
                    (= reloc.ty 24)))
                unit]
              [else
                (return
                  (Err (string.copy (& compiler-backend-pic-slot-message))))])))))
    (Ok count)))

;; An extern that the program refers to, or "".
(define (compiler-backend-pic-extern
  [text : (& str)]
  [table : (& asm_sym.Table)]
  [values : (& asm_resolve.Values)]) : String
  ;; The emitter declares the program's referenced externs explicitly.
  ;; Implicit references to runtime helpers and linker-defined symbols can
  ;; remain in runtime-free PIC assembly.
  (let
    [n (string.string-length text)]
    [start : i64 0]
    (while (< start n)
      (let
        [newline (string.index-of-byte text start 10)]
        [end
          (if (< newline 0)
            n
            newline)]
        (when
          (string.is-string-prefix-at text ".extern " start)
          (let
            [name : String
              (string.substring text (+ start 8) (- end (+ start 8)))]
            [symbol (asm_sym.lookup table (& name))]
            (when
              (and
                (>= symbol 0)
                (=
                  (array-ref values.items symbol).section
                  asm_resolve.undefined))
              (return name))))
        (set! start (+ end 1))))
    ""))

(defenum ResultCompilerBackendPicPatches
  (:must-use)
  (Ok (__tl_dyn-array i64) String)
  (ExternalSymbol String)
  (Err String))

(clone.gen-clone ResultCompilerBackendPicPatches)

;; Pair each pointer slot with the `.quad` line that emitted it. A section's
;; relocations follow the order of its lines, so a line can only be its
;; section's next slot, and must spell that slot's target. The slot's site is
;; the label that opens its run of `.quad` and `.byte` lines. Several slots of
;; one array share a site and differ in offset.
(define (compiler-backend-pic-patches
  [text : (& str)]
  [image : (& img asm.Image)]
  [values : (& asm_resolve.Values)]
  [count : i64]) : ResultCompilerBackendPicPatches
  (let
    [n (string.string-length text)]
    [start : i64 0]
    [label : i64 0]
    [label-end : i64 -1]
    [next (__tl_make-array i64 image.items.len)]
    [patches (__tl_make-array i64 (* count 2))]
    [remaining : i64 count]
    [rows (text_buf.append (text_buf.empty) "typelisp-pic-fixups v1\n")]
    (while (and (> remaining 0) (< start n))
      (let
        [line start]
        [newline (string.index-of-byte text start 10)]
        [end
          (if (< newline 0)
            n
            newline)]
        [operand (+ start 10)]
        (set! start (+ end 1))
        (when
          (not (string.is-string-prefix-at text "    .quad " line))
          (cond
            [(and (> end line) (= (string.string-ref text (- end 1)) ':'))
              (set! label line)
              (set! label-end (- end 1))]
            [(not (string.is-string-prefix-at text "    .byte " line))
              (set! label-end -1)]
            [else unit])
          (continue))
        (when (< label-end 0) (continue))
        (let
          [site
            (asm_sym.lookup
              (& image.table)
              (string.substring-view text label (- label-end label)))]
          (when (< site 0) (continue))
          (let
            [id (array-ref values.items site).section]
            (when (< id 0) (continue))
            (let
              [section : (& img asm.Section)
                (& (array-ref image.items.slots id))]
              [kind (compiler-backend-pic-section-name (& section.name))]
              [slot (array-ref next id)]
              (while (and
                (< slot section.relocations.len)
                (!= (array-ref section.relocations.slots slot).ty 1))
                (+= slot 1))
              (set! (array-ref next id) slot)
              (when
                (or (string.eq (& kind) "") (= slot section.relocations.len))
                (continue))
              (let
                [reloc : (& img asm.Rela)
                  (& (array-ref section.relocations.slots slot))]
                [symbol
                  (match reloc.target
                    [(Named symbol) symbol]
                    [_ (continue)])]
                [target : (& img str)
                  (& (array-ref image.table.entries.slots symbol).name)]
                [site-name : (& img str)
                  (& (array-ref image.table.entries.slots site).name)]
                (unless
                  (and
                    (= (string.string-length target) (- end operand))
                    (string.is-string-prefix-at text target operand))
                  (continue))
                (let
                  [patch (* (- count remaining) 2)]
                  (set! (array-ref patches patch) operand)
                  (set! (array-ref patches (+ patch 1)) end))
                (set!
                  rows
                  (text_buf.append
                    rows
                    (str_cat.str-cat
                      kind
                      " "
                      (string.int->string reloc.offset)
                      " "
                      site-name
                      " "
                      target
                      "\n")))
                (set! (array-ref next id) (+ slot 1))
                (-= remaining 1)))))))
    (unless
      (= remaining 0)
      (return (Err (string.copy (& compiler-backend-pic-slot-message)))))
    (Ok patches (text_buf.render rows))))

(define (compiler-backend-pic-plan
  [final-text : (& str)]
  [target : be_state.CompilerBackendTarget]) : ResultCompilerBackendPicPatches
  (let
    [parser
      (if (be_state.compiler-backend-target-elf? target)
        (asm_reader.new-reader)
        (asm_reader.new-windows-reader))]
    (match (asm_reader.parse-final! (&mut parser) final-text)
      [(Ok _) unit]
      [(Err reason) (return (Err reason))])
    (let
      [image (&mut parser.image)]
      (for [id (iterator.range 0 image.items.len)]
        (match (asm.relax!
          (&mut (array-ref image.items.slots id))
          id
          (& image.table))
          [(Ok _) unit]
          [(Err reason) (return (Err reason))]))
      (let
        [values
          (match (asm_resolve.resolve-all image)
            [(Ok resolved) resolved]
            [(Err reason) (return (Err reason))])]
        [symbol : String
          (compiler-backend-pic-extern final-text (& image.table) (& values))]
        (unless (string.eq symbol "") (return (ExternalSymbol symbol)))
        (match (compiler-backend-pic-slots! image (&mut values))
          [(Ok count)
            (compiler-backend-pic-patches final-text image (& values) count)]
          [(Err message) (Err message)])))))

(define (compiler-backend-pic-render
  [text : (& text str)]
  [patches : (& (__tl_dyn-array i64))]) : String
  (let
    [copied : i64 0]
    [out : (text_buf_borrowed.TextBufBorrowed text)
      (text_buf_borrowed.empty-like text)]
    (set!
      out
      (text_buf_borrowed.append-copy out (& compiler-backend-pic-asm-prefix)))
    (for [i (iterator.range 0 (/ (array-length patches) 2))]
      (let
        [operand (array-ref patches (* i 2))]
        (set!
          out
          (text_buf_borrowed.append-slice out text copied (- operand copied)))
        (set! out (text_buf_borrowed.append-char out '0'))
        (set! copied (array-ref patches (+ (* i 2) 1)))))
    (text_buf_borrowed.render
      (text_buf_borrowed.append-slice
        out
        text
        copied
        (- (string.string-length text) copied)))))

(define (compiler-backend-pic-error [message : String])
  (:cold) : (Box compiler_diagnostic.CompilerDiagnostic)
  (box
    (compiler_diagnostic.compiler-diagnostic-emission
      (PicExternal)
      (compiler_diagnostic.compiler-diagnostic-at-start "" message))))

(define (compiler-backend-pic-asm
  [final-text : (& str)]
  [target : be_state.CompilerBackendTarget]) : be_state.ResultCompilerBackendPic
  (match (with-scratch (compiler-backend-pic-plan final-text target))
    [(Ok patches rows)
      (Ok
        (be_state.CompilerBackendPicOutput
          (compiler-backend-pic-render final-text (& patches))
          rows))]
    [(ExternalSymbol symbol)
      (Err
        (compiler-backend-pic-error
          (str_cat.str-cat
            compiler-backend-pic-extern-message
            "; the image needs `"
            symbol
            "`")))]
    [(Err message)
      (Err
        (box
          (compiler_diagnostic.compiler-diagnostic-internal-at-start message)))]))

(define (compiler-backend-runtime-helper-program) : compiler_ir_types.CompilerIrProgram
  (Program
    (compiler_ir_types.compiler-ir-global-seq-empty)
    (compiler_ir_types.compiler-ir-function-seq-prepend
      (Function
        cbi.compiler-builtin-id-fix-main
        (compiler_ir_types.compiler-ir-param-seq-empty)
        (I64)
        4
        (compiler_ir_types.compiler-ir-blocks
          (compiler_ir_types.CompilerIrBlock.Block
            (compiler_ir_types.compiler-ir-label "entry")
            (compiler_ir_types.compiler-ir-instr-seq4
              (compiler_ir_types.ir-call
                0
                cbi.compiler-builtin-id-tl-alloc
                (One (I64 8))
                (I64))
              (compiler_ir_types.ir-call
                1
                cbi.compiler-builtin-id-tl-substring
                (compiler_ir_types.compiler-ir-call-args-from-seq
                  (&
                    (compiler_ir_types.compiler-ir-value-seq3
                      (I64 0)
                      (I64 0)
                      (I64 0))))
                (I64))
              (compiler_ir_types.ir-call
                2
                cbi.compiler-builtin-id-tl-string-concat
                (compiler_ir_types.compiler-ir-call-args-from-seq
                  (&
                    (compiler_ir_types.compiler-ir-value-seq4
                      (I64 0)
                      (I64 0)
                      (I64 0)
                      (I64 0))))
                (I64))
              (Return (Some (I64 42))))))
        Ordinary
        false)
      (compiler_ir_types.compiler-ir-function-seq-empty))
    (compiler_ir_types.compiler-ir-extern-seq4
      (compiler_ir_types.compiler-ir-extern-default-id
        cbi.compiler-builtin-id-tl-alloc
        "tl_alloc"
        (I64))
      (compiler_ir_types.compiler-ir-extern-default-id
        cbi.compiler-builtin-id-tl-substring
        "tl_substring"
        (I64))
      (compiler_ir_types.compiler-ir-extern-default-id
        cbi.compiler-builtin-id-tl-string-concat
        "tl_string_concat"
        (I64))
      (compiler_ir_types.compiler-ir-extern-default-id
        cbi.compiler-builtin-id-tl-int-to-string
        "tl_int_to_string"
        (String)))
    (compiler_ir_types.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-test-get-compiler-backend-rsp-rebase-no-push) : (__tl_dyn-array
    String)
  (unsafe
    (ptr-read (ptr-addr-of be_peephole.compiler-backend-rsp-rebase-no-push))))