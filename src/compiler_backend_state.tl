(import stdlib.clone as clone_gen)
(import stdlib.iterator)
(cfg compile-profile (import stdlib.io))
(cfg compile-profile (import stdlib.profile))
(cfg compile-profile (import compiler_profile_counters as counters))
(cfg compile-profile-summary (import compiler_profile_summary as cps))
(import compiler_ir_types)
(import compiler_ast_types)
(import compiler_diagnostic)
(import compiler_abi)
(import compiler_opt_level as opt_level)
(import compiler_profile_state as profile_state)
(import stdlib.text_buf)
(import stdlib.text_buf_borrowed)
(import compiler_intern as ci)
(import stdlib.arena)
(import stdlib.env)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as backend_string_i64_map)
(import (hashmap.hashmap i64 i64) as backend_i64_i64_map)
(import stdlib.string)
(import compiler_str_cat as str_cat)
(import compiler_owned_view as owned_view)

(define compiler-backend-phi-xmm-cycle-register-metric : i64
  147)
(define compiler-backend-census-metric-end : i64
  162)

;; Raw active-arena bytes for the assembly-text builder below -- the same
;; allocator `stdlib.string`'s concat helpers use for every String they build.
(unsafe
  (extern (compiler-backend-asm-buf-alloc [size : i64]) : (MutPtr u8) (:symbol "tl_alloc")))

(cfg
  compile-profile
  (counters.defslots
    compiler-backend-profile-starts
    28
    (compiler-backend-profile-start-ms-metric)
    (compiler-backend-profile-start-total-metric)
    (compiler-backend-profile-start-live-metric)))

(cfg
  compile-profile-summary
  (define (compiler-backend-profile-summary-reset!
    [state : profile_state.CompilerProfileState]) : unit
    ;; Optimizer and backend rows share one job table. The driver performs the
    ;; single reset before either phase begins.
    unit))

(cfg
  compile-profile-summary
  (define (compiler-backend-profile-summary-emit
    [state : profile_state.CompilerProfileState]) : unit
    (cps.compiler-profile-summary-emit
      state
      cps.compiler-profile-summary-backend-module
      "backend"
      "module")))

(cfg
  compile-profile
  (define (compiler-backend-profile-field [value : i64]) : String
    (str_cat.str-cat "|" (string.int->string value))))

(cfg
  compile-profile
  (define (compiler-backend-profile-start
    [state : profile_state.CompilerProfileState]) : unit
    (profile_state.compiler-profile-state-metric-set!
      state
      compiler-backend-profile-start-ms-metric
      (profile.now-ms))
    (profile_state.compiler-profile-state-metric-set!
      state
      compiler-backend-profile-start-total-metric
      (profile.alloc-total))
    (profile_state.compiler-profile-state-metric-set!
      state
      compiler-backend-profile-start-live-metric
      (profile.alloc-live))
    (profile_state.compiler-profile-state-peak-reset-runtime! state)))

(cfg
  compile-profile
  (define (compiler-backend-profile-finish
    [state : profile_state.CompilerProfileState]
    [phase : String]) : unit
    (let
      [end-ms : i64 (profile.now-ms)]
      [end-total : i64 (profile.alloc-total)]
      [end-live : i64 (profile.alloc-live)]
      [peak-delta : i64
        (-
          (profile.alloc-peak)
          (profile_state.compiler-profile-state-metric-value
            state
            compiler-backend-profile-start-live-metric))]
      (io.print-error
        (str_cat.str-cat
          "compile-profile|backend."
          phase
          (compiler-backend-profile-field
            (-
              end-ms
              (profile_state.compiler-profile-state-metric-value
                state
                compiler-backend-profile-start-ms-metric)))
          (compiler-backend-profile-field
            (-
              end-total
              (profile_state.compiler-profile-state-metric-value
                state
                compiler-backend-profile-start-total-metric)))
          (compiler-backend-profile-field
            (-
              end-live
              (profile_state.compiler-profile-state-metric-value
                state
                compiler-backend-profile-start-live-metric)))
          (compiler-backend-profile-field peak-delta)
          "\n")))))

;; All mutable state that belongs to one assembly emission stream.  The opaque
;; one-word carrier below is passed explicitly through the assembly stream
;; helpers; the backing cell is owned by its CompilerBackendState.
(defstruct CompilerBackendStreamStateData
  ;; Assembly stream (10 fields).
  (assembly-active bool)
  (assembly-raw-arena arena.Arena)
  (assembly-raw-mark arena.ArenaMark)
  (assembly-peephole-arena arena.Arena)
  (assembly-peephole-mark arena.ArenaMark)
  (assembly-home-arena arena.Arena)
  (assembly-out text_buf.TextBuf)
  (assembly-batch text_buf.TextBuf)
  (assembly-batch-count i64)
  (assembly-raw-ready bool)
  ;; Win64 unwind lowering (3 fields): the emission's interned UNWIND_INFO
  ;; records (`.byte` operand text -> `.L_tl_xdata_<id>`), their count, and
  ;; the count of `.L_tl_seh_end_<n>` function end labels. The table lives in
  ;; the emission's home arena and is recreated by `assembly-stream-start!`.
  (win64-xdata-ids backend_string_i64_map.Map)
  (win64-xdata-count i64)
  (win64-unwind-end-count i64))

(defstruct CompilerBackendStreamState
  (address i64))

(define compiler-backend-assembly-stream-batch-function-limit : i64
  64)

(defenum CompilerBackendMaybeSignature
  (No)
  (Some compiler_ast_types.AstTypeList compiler_ast_types.AstType))

(defenum ResultCompilerBackend
  (:must-use)
  (Ok String)
  (Err (Box compiler_diagnostic.CompilerDiagnostic)))

;; Append-only assembly text buffer.
;;
;; Only the prefix [0, len) is live. `finish` hands the live prefix out as a
;; String that ALIASES this storage, so a finished buffer is never appended to
;; or reused.
;;
;; Storage comes straight from the active-arena allocator the String
;; constructors already use (`tl_alloc`, exactly what `concat*` calls),
;; not from `make-array`: an assembly buffer is fully overwritten by the
;; appends, so the element zero-fill `make-array` emits would be pure waste,
;; and the raw allocation lets `finish` publish the live prefix with no copy.
(defstruct CompilerBackendAsmBuf
  (data (MutPtr u8))
  (cap i64)
  (len i64))

(define (compiler-backend-asm-buf-with-capacity [capacity : i64]) : CompilerBackendAsmBuf
  (let
    [cap : i64
      (if (< capacity 16)
        16
        capacity)]
    (CompilerBackendAsmBuf
      (unsafe
        (compiler-backend-asm-buf-alloc cap))
      cap
      0)))

(define (compiler-backend-asm-buf-grow!
  [buf : (&mut buf CompilerBackendAsmBuf)]
  [needed : i64]) : unit
  (let
    [doubled : i64 (* buf.cap 2)]
    [capacity : i64
      (if (< doubled needed)
        needed
        doubled)]
    [bigger : (MutPtr u8)
      (unsafe
        (compiler-backend-asm-buf-alloc capacity))]
    ;; The builder owns its initialized prefix and bigger is a fresh
    ;; allocation whose capacity covers that prefix.
    (unsafe
      (string.str-copy-bytes-into
        (ptr-cast buf.data : (Ptr u8))
        bigger
        0
        buf.len))
    (set! buf.data bigger)
    (set! buf.cap capacity)))

(define (compiler-backend-asm-buf-reserve!
  [buf : (&mut buf CompilerBackendAsmBuf)]
  [total : i64]) : unit
  (if (> total buf.cap)
    (compiler-backend-asm-buf-grow! buf total)
    unit))

;; Copy `n` bytes of `src` into `dst` at byte offset `off`, INLINE.
;;
;; Uses `string.string-bytes-copy!` (overlapping word/u32/u16/u8 moves) so short
;; assembly operands copy in 2 instructions instead of a signed division and
;; byte-by-byte tail loop.
(defmacro (compiler-backend-asm-copy-part!
  [dst : (MutPtr u8)]
  [off : i64]
  [src : String]
  [n : i64]) : unit
  `(unsafe
    (let
      [asm-copy-dp : (MutPtr u8) (ptr-offset ,dst ,off)]
      [asm-copy-sp : (Ptr u8) (string-data (& ,src))]
      (string.string-bytes-copy! asm-copy-dp asm-copy-sp ,n))))

(define (compiler-backend-asm-append
  [buf : (&mut buf CompilerBackendAsmBuf)]
  [part : String]) : unit
  (let
    [n : i64 (string.string-length part)]
    (if (= n 0)
      unit
      (let
        [off : i64 buf.len]
        [end-off : i64 (+ off n)]
        (compiler-backend-asm-buf-reserve! buf end-off)
        (let
          [dst : (MutPtr u8) buf.data]
          (compiler-backend-asm-copy-part! dst off part n))
        (set! buf.len end-off)))))

;; Hand the live prefix out as a String aliasing this buffer's storage. The
;; buffer is dead after this call.
(define (compiler-backend-asm-buf-finish [buf : (& buf CompilerBackendAsmBuf)]) : String
  (let
    [n : i64 buf.len]
    (if (= n 0)
      ""
      (unsafe
        (string-from-bytes (ptr-cast buf.data : (Ptr u8)) n)))))

(defstruct CompilerBackendPicOutput
  (asm String)
  (fixups String))

(defenum ResultCompilerBackendPic
  (:must-use)
  (Ok CompilerBackendPicOutput)
  (Err (Box compiler_diagnostic.CompilerDiagnostic)))

(defstruct CompilerBackendRuntimeTailPlan
  (profile bool)
  (tlci-macro-entry bool)
  (arena-debug bool)
  (startup-profile bool))

(defenum CompilerBackendRuntimeHelperOwner
  (Unknown)
  (Core)
  (StdlibFfi)
  (StdlibTypeLisp))

(defenum ResultCompilerBackendBuffer
  (:must-use)
  (Ok text_buf.TextBuf)
  (Err (Box compiler_diagnostic.CompilerDiagnostic)))

(defenum ResultCompilerBackendSymbolValidation
  (:must-use)
  (Ok backend_string_i64_map.Map)
  (Err (Box compiler_diagnostic.CompilerDiagnostic)))

(defenum CompilerBackendRuntimePlan
  (Plan bool bool bool bool bool bool bool CompilerBackendRuntimeTailPlan))

(defstruct CompilerBackendRuntimeIndex
  (defines backend_i64_i64_map.Map)
  (externs backend_i64_i64_map.Map)
  (calls backend_i64_i64_map.Map)
  (tlci-macro-entry-call-id i64)
  (startup-profile bool))

;; Immutable target/ABI decisions for one prepared backend emission.  The
;; backend owner itself remains reusable: each prepared text/object boundary
;; installs a fresh value before any prefix, function, block, or runtime work.
;; Keeping the canonical ABI and closed platform selections together prevents
;; hot shared emission from repeatedly deriving them from a raw target.
(defenum CompilerBackendTarget
  (Linux)
  (Windows))

(clone_gen.gen-clone CompilerBackendTarget)

(defenum CompilerBackendObjectFormatPolicy
  (Elf)
  (Coff))

(defstruct CompilerBackendTargetPolicy
  (target CompilerBackendTarget)
  (abi compiler_abi.CompilerRegTargetAbi)
  (linux bool)
  (windows bool)
  (seh-unwind bool)
  (linux-syscall bool)
  (object-format CompilerBackendObjectFormatPolicy)
  ;; The Linux shared-object code model (#8257): initial-exec TLS, hidden
  ;; internal symbols, relocated constants in `.data.rel.ro`, no absolute
  ;; switch dispatch and no program entry. False for every executable.
  (shared-object bool))

(define (compiler-backend-target-policy-new [target : CompilerBackendTarget]) : CompilerBackendTargetPolicy
  (let
    [abi : compiler_abi.CompilerRegTargetAbi
      (match target
        [(CompilerBackendTarget.Linux) Linux]
        [(CompilerBackendTarget.Windows) Windows])]
    [linux : bool (compiler_abi.compiler-abi-linux? abi)]
    [windows : bool (compiler_abi.compiler-abi-windows? abi)]
    (CompilerBackendTargetPolicy
      target
      abi
      linux
      windows
      windows
      linux
      (if linux
        Elf
        Coff)
      false)))

;; TARGET's policy under the code model SHARED-OBJECT selects. Only an ELF
;; target has a shared-object code model; the prepared boundaries reject the
;; request for any other before using this.
(define (compiler-backend-target-policy-for-code-model
  [target : CompilerBackendTarget]
  [shared-object : bool]) : CompilerBackendTargetPolicy
  (let
    [policy : CompilerBackendTargetPolicy
      (compiler-backend-target-policy-new target)]
    (CompilerBackendTargetPolicy
      policy.target
      policy.abi
      policy.linux
      policy.windows
      policy.seh-unwind
      policy.linux-syscall
      policy.object-format
      shared-object)))

;; Facts for code that holds only a raw target. Each reads the target's policy,
;; so `compiler-backend-target-policy-new` stays the one place a target is
;; mapped to its ABI, unwind, object format and runtime choices.
;; `scripts/check-codegen-target-dispatch.sh` keeps every other shared scope
;; free of Linux/Windows tests (src/TESTING.md, Cross-Target Codegen Parity).
(define (compiler-backend-target-object-format [target : CompilerBackendTarget]) : CompilerBackendObjectFormatPolicy
  (compiler-backend-target-policy-new target).object-format)

(define (compiler-backend-object-format-elf?
  [format : CompilerBackendObjectFormatPolicy]) : bool
  (match format
    [(Elf) true]
    [(Coff) false]))

(define (compiler-backend-target-elf? [target : CompilerBackendTarget]) : bool
  (compiler-backend-object-format-elf?
    (compiler-backend-target-object-format target)))

(define (compiler-backend-target-coff? [target : CompilerBackendTarget]) : bool
  (not (compiler-backend-target-elf? target)))

(define (compiler-backend-target-sysv-aggregates?
  [target : CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]) : bool
  (compiler_abi.compiler-abi-aggregate-eightbyte-classes?
    (compiler-backend-target-abi target)
    convention))

;; The target's name as diagnostics and fallback categories spell it.
(define (compiler-backend-target-triple [target : CompilerBackendTarget]) : String
  (match target
    [(CompilerBackendTarget.Linux) "linux-x86_64"]
    [(CompilerBackendTarget.Windows) "windows-x86_64"]))

;; Raw `syscall` instructions are admitted only on Linux; other targets report
;; this. A literal, so the diagnostic owns no allocation.
(define (compiler-backend-raw-syscall-diagnostic) : String
  "backend: syscall is only supported on the linux-x86_64 target")

(defenum CompilerBackendDebugTypes
  (None)
  (Graph compiler_ir_types.CompilerDebugTypeGraph))

;; A backend job owns one exact intern capability and the small mutable state
;; that is safe to share across its emission phases.  Keep the public carrier
;; opaque and one machine word; all mutable data lives in the owner arena cell
;; behind `address`, just like TcJobState.
(defstruct CompilerBackendStateData
  (intern-state ci.InternCompatState)
  (owner-arena i64)
  ;; Complete backend results retain transient strings in this explicit outer
  ;; emission owner, which may differ from the state owner in batch mode.
  (emission-arena i64)
  ;; Scalar register allocation is a per-job option.  Keep it alongside the
  ;; exact intern capability so concurrent backend jobs never consult a
  ;; process-global opt-level switch.
  (opt1 bool)
  (scalar-registers-enabled bool)
  ;; Hot-loop and function-entry alignment: set with the high-quality path and
  ;; read together with `optimize-for-size`.
  (loop-align-enabled bool)
  (optimize-for-size bool)
  (unoptimized bool)
  (user-symbol-cache-keys (__tl_dyn-array i64))
  (user-symbol-cache-values (__tl_dyn-array String))
  (user-symbol-cache-epochs (__tl_dyn-array i64))
  (user-symbol-cache-epoch i64)
  (user-symbol-cache-count i64)
  (user-symbol-cache-generation i64)
  (user-symbol-cache-table-id i64)
  (absolute-switch-ok bool)
  (abort-site-counter i64)
  ;; Lazily allocated stream owner.  The backing cell contains every mutable
  ;; assembly/peephole/sweep field and is never selected through global state.
  (stream-state-address i64)
  ;; Append-only state extension: hot backend accessors address earlier lanes
  ;; in place, so new job capabilities must not perturb their established
  ;; offsets. Production drivers install this once immediately after lowering;
  ;; compatibility entrypoints build an equivalent index at their boundary.
  (representations compiler_ir_types.CompilerIrRepresentationIndex)
  (has-representations bool)
  ;; Batch states outlive individual compile entries. Representation facts do
  ;; not: their maps are rebuilt from each entry's lowered program. Keep those
  ;; maps in a dedicated reusable arena so replacing the capability cannot grow
  ;; the persistent backend-state owner once per batch entry.
  (representation-arena i64)
  (representation-mark i64)
  ;; One-word view into the exact CompilerProfileState owned by this job.
  ;; It is installed at the explicit profile/backend emission boundary.
  (metrics profile_state.CompilerProfileMetrics)
  ;; Symbol id -> reserved cell bytes for every global (defined here or an
  ;; extern TypeLisp data symbol) whose IR storage is `Inline`: the symbol IS
  ;; the aggregate, so `&@g` is its address. Published from the
  ;; IR by `compiler-backend-publish-global-storage!` before emission.
  (inline-aggregate-globals backend_i64_i64_map.Map)
  ;; Append-only per-emission capability. Prepared entrypoints replace this
  ;; value before use, so a long-lived backend owner may emit another target.
  (emission-target-policy CompilerBackendTargetPolicy)
  ;; Shared with semantic/lowering/optimizer work by the owning driver. The
  ;; diagnostic module gives its payloads an independently resettable arena.
  (advisory-sink compiler_diagnostic.CompilerAdvisorySink)
  ;; The requested code model (#8257): true asks every later emission of this
  ;; owner for a Linux shared object. Prepared boundaries read it into the
  ;; emission policy.
  (shared-object-code-model bool)
  ;; The type storage `representations` was built from. Its word counts and
  ;; class masks describe that program's types only, so return-storage
  ;; authorization reuses them only while this stamp is valid for the pools of
  ;; the program being authorized; a batch entry never sees another entry's.
  (representation-type-stamp compiler_ast_types.AstMaybeTypePoolStamp)
  ;; Copy thunks: one table per emission. `copy-thunks` maps a chunk-run key to
  ;; its thunk index, so a second site of the same shape emits a call instead
  ;; of another inline sequence; `copy-thunk-bodies` holds that index's emitted
  ;; instruction text, allocated on the first registration, and
  ;; `copy-thunk-count` is the number of registered thunks and the next index.
  (copy-thunks backend_string_i64_map.Map)
  (copy-thunk-bodies (__tl_dyn-array String))
  (copy-thunk-xmm-masks (__tl_dyn-array i64))
  (copy-thunk-count i64)
  (copy-thunk-size-counts (__tl_dyn-array i64))
  ;; Per-program scratch for the registry: a dedicated arena (raw handle +
  ;; start mark) rewound by `compiler-backend-copy-thunks-reset!`, so no thunk
  ;; key, body or table outlives the emission that registered it.
  (copy-thunk-arena i64)
  (copy-thunk-mark i64)
  ;; The caller owns the complete native link of an entry program without a
  ;; CRT entry or debug info, and has supplied no foreign objects or link
  ;; options. Assembly and library requests leave this false.
  (closed-link bool)
  (debug-info bool)
  (archive-runtime bool)
  ;; Hydration is a link input. The selected provider is per emission.
  (stdlib-archive bool)
  (win64-runtime bool)
  (runtime-member bool)
  (library-object bool)
  (function-sections bool)
  (test-harness-entry bool)
  ;; A whole program compiled with `--no-entry`.
  (no-entry bool)
  (startup-init-symbols (__tl_dyn-array String))
  (debug-path-remap compiler_ir_types.CompilerDebugPathRemap)
  (debug-formals compiler_ir_types.CompilerDebugFormals)
  (debug-types CompilerBackendDebugTypes)
  (entry-span compiler_ir_types.CompilerMaybeSourceSpan)
  ;; Optional MirDataSinkHandle address for direct binary static data emission.
  (mir-data-sink-address i64))

(defstruct CompilerBackendState
  (address i64))

(define (compiler-backend-state-new-with-metrics
  [intern-state : ci.InternCompatState]
  [metrics : profile_state.CompilerProfileMetrics]
  [debug-path-remap : (& str)]) : CompilerBackendState
  (let
    [owner-arena : i64 (arena.tl_arena_current)]
    [intern-generation : i64 (ci.intern-compat-state-generation intern-state)]
    [intern-table-id : i64 (ci.intern-compat-state-table-id intern-state)]
    [cell : (__tl_dyn-array CompilerBackendStateData)
      (__tl_make-array CompilerBackendStateData 1)]
    (set!
      (array-ref cell 0)
      (CompilerBackendStateData
        intern-state
        owner-arena
        0
        false
        false
        false
        false
        false
        ;; User-symbol storage is deliberately lazy.  In particular, a
        ;; generated id near the high end of the intern lane must not force
        ;; an intern-capacity-sized allocation.
        (__tl_make-array i64 0)
        (__tl_make-array String 0)
        (__tl_make-array i64 0)
        1
        0
        intern-generation
        intern-table-id
        false
        0
        0
        (compiler_ir_types.compiler-ir-representation-index-empty)
        false
        0
        0
        metrics
        (backend_i64_i64_map.with-capacity 1)
        (compiler-backend-target-policy-new CompilerBackendTarget.Linux)
        (compiler_diagnostic.compiler-advisory-sink-new)
        false
        (compiler_ast_types.AstMaybeTypePoolStamp.No)
        (backend_string_i64_map.with-capacity 1)
        (__tl_make-array String 0)
        (__tl_make-array i64 0)
        0
        (__tl_make-array i64 0)
        0
        0
        false
        false
        false
        false
        false
        false
        false
        false
        false
        false
        (__tl_make-array String 0)
        (compiler_ir_types.compiler-debug-path-remap-parse debug-path-remap)
        compiler_ir_types.CompilerDebugFormals.None
        (CompilerBackendDebugTypes.None)
        compiler_ir_types.CompilerMaybeSourceSpan.No
        0))
    (CompilerBackendState
      (cast
        (unsafe
          (ptr->int
            (ptr-cast (__tl_array-data cell) : (Ptr CompilerBackendStateData))))
        : i64))))

(define (compiler-backend-state-new [intern-state : ci.InternCompatState]) : CompilerBackendState
  (compiler-backend-state-new-with-metrics
    intern-state
    (profile_state.compiler-profile-state-metrics
      (profile_state.compiler-profile-state-new))
    (& (env.var-value "TYPELISP_REMAP_PATH_PREFIX"))))

(define (compiler-backend-state-emission-target-policy
  [state : CompilerBackendState]) : CompilerBackendTargetPolicy
  (unsafe
    (deref (compiler-backend-state-view state)).emission-target-policy))

(define (compiler-backend-state-set-emission-target-policy!
  [state : CompilerBackendState]
  [policy : CompilerBackendTargetPolicy]) : unit
  (unsafe
    (set!
      (deref (compiler-backend-state-ptr state)).emission-target-policy
      policy)))

(define (compiler-backend-state-shared-object-code-model?
  [state : CompilerBackendState]) : bool
  (unsafe
    (deref (compiler-backend-state-view state)).shared-object-code-model))

;; A closed link above -O0 runs the closed-image passes that every optimized
;; level shares: typed MIR identical-function folding
;; (compiler_x64_mir_shrink). -O0 is the fast-compile path.
(define (compiler-backend-state-closed-link? [state : CompilerBackendState]) : bool
  (unsafe
    (and
      (deref (compiler-backend-state-view state)).closed-link
      (not (deref (compiler-backend-state-view state)).unoptimized))))

;; A closed link at full optimization (-O2/-Os, `opt_level.opt-level-full?`):
;; whole-image machine outlining, folding and layout.
(define (compiler-backend-state-closed-executable?
  [state : CompilerBackendState]) : bool
  (and
    (compiler-backend-state-closed-link? state)
    (unsafe
      (not (deref (compiler-backend-state-view state)).opt1))))

(define (compiler-backend-state-set-closed-link!
  [state : CompilerBackendState]
  [enabled : bool]) : unit
  (unsafe
    (set! (deref (compiler-backend-state-ptr state)).closed-link enabled)))

(define (compiler-backend-state-archive-runtime? [state : CompilerBackendState]) : bool
  (unsafe
    (deref (compiler-backend-state-view state)).archive-runtime))

(define (compiler-backend-state-set-archive-runtime!
  [state : CompilerBackendState]
  [enabled : bool]
  [stdlib : bool]) : unit
  (unsafe
    (set! (deref (compiler-backend-state-ptr state)).archive-runtime enabled)
    (set! (deref (compiler-backend-state-ptr state)).stdlib-archive stdlib)))

(define (compiler-backend-state-select-runtime-member!
  [state : CompilerBackendState]
  [eligible : bool]) : bool
  (unsafe
    (let
      [p (compiler-backend-state-ptr state)]
      (set! (deref p).runtime-member (and eligible (deref p).stdlib-archive))
      (set! (deref p).win64-runtime false)
      (deref p).runtime-member)))

(define (compiler-backend-state-external-runtime?
  [state : CompilerBackendState]) : bool
  (unsafe
    (or
      (deref (compiler-backend-state-view state)).runtime-member
      (deref (compiler-backend-state-view state)).library-object)))

(define (compiler-backend-state-host-arena? [state : CompilerBackendState]) : bool
  (and
    (compiler-backend-state-library-object? state)
    (compiler-backend-state-emission-target-policy state).windows))

(define (compiler-backend-state-library-object? [state : CompilerBackendState]) : bool
  (unsafe
    (deref (compiler-backend-state-view state)).library-object))

;; Whether each function gets its own section. A library object's members
;; let the linker keep only what it reaches. A COFF object puts each function
;; in a `one_only` COMDAT whose `.pdata`, abort rows, and backtrace rows are
;; associative, so the PE linker's section GC drops unreached code.
(define (compiler-backend-state-function-sections?
  [state : CompilerBackendState]
  [target : CompilerBackendTarget]) : bool
  (unsafe
    (or
      (deref (compiler-backend-state-view state)).library-object
      (and
        (compiler-backend-target-coff? target)
        (deref (compiler-backend-state-view state)).function-sections))))

;; The sections one function of a COMDAT program can add: its code COMDAT
;; (whose switch tables stay in it), one associative `.pdata` for all its
;; rows, a `discard` `.xdata` record for each of its three unwind units (the
;; body, its save region, and the C export entry that follows the body in its
;; COMDAT; compiler-backend-win64-unwind-close-text), and its
;; associative abort rows (`.rdata$TLAS`) and backtrace rows (`.rdata$TLBTM`).
(define compiler-backend-coff-sections-per-function : i64
  7)

;; The sections its closure entry adds: the `discard` code COMDAT, its `.pdata`
;; and its `.xdata` record. The entry has no abort or backtrace rows.
(define compiler-backend-coff-sections-per-closure-entry : i64
  3)

;; A regular COFF object numbers at most 32767 sections; 1024 stay for the
;; shared sections and the runtime helper and abort thunk COMDATs. A program
;; whose functions could need more keeps one `.text`.
(define compiler-backend-coff-function-section-limit : i64
  (/
    (- 32767 1024)
    (+
      compiler-backend-coff-sections-per-function
      compiler-backend-coff-sections-per-closure-entry)))

;; A closed executable image also keeps one `.text`: there the compiler owns
;; the whole text and folds identical functions into one body
;; (mir_shrink.fold-identical-functions!), which only ordinary `.text` can
;; share.
(define (compiler-backend-state-set-function-sections!
  [state : CompilerBackendState]
  [function-count : i64]) : unit
  (unsafe
    (set!
      (deref (compiler-backend-state-ptr state)).function-sections
      (and
        (not (compiler-backend-state-closed-executable? state))
        (<= function-count compiler-backend-coff-function-section-limit)))))

(define (compiler-backend-state-set-library-object!
  [state : CompilerBackendState]
  [enabled : bool]) : unit
  (unsafe
    (set! (deref (compiler-backend-state-ptr state)).library-object enabled)))

(define (compiler-backend-state-test-harness-entry?
  [state : CompilerBackendState]) : bool
  (unsafe
    (deref (compiler-backend-state-view state)).test-harness-entry))

(define (compiler-backend-state-enable-test-harness-entry!
  [state : CompilerBackendState]) : unit
  (unsafe
    (set! (deref (compiler-backend-state-ptr state)).test-harness-entry true)))

(define (compiler-backend-state-no-entry? [state : CompilerBackendState]) : bool
  (unsafe
    (deref (compiler-backend-state-view state)).no-entry))

(define (compiler-backend-state-set-no-entry!
  [state : CompilerBackendState]
  [enabled : bool]) : unit
  (unsafe
    (set! (deref (compiler-backend-state-ptr state)).no-entry enabled)))

(define (compiler-backend-state-startup-init-symbols
  [state : CompilerBackendState]) : (__tl_dyn-array String)
  (unsafe
    (deref (compiler-backend-state-view state)).startup-init-symbols))

(define (compiler-backend-state-set-startup-init-symbols!
  [state : CompilerBackendState]
  [symbols : (__tl_dyn-array String)]) : unit
  (unsafe
    (set!
      (deref (compiler-backend-state-ptr state)).startup-init-symbols
      symbols)))

(define (compiler-backend-state-set-shared-object-code-model!
  [state : CompilerBackendState]
  [shared-object : bool]) : unit
  (unsafe
    (set!
      (deref (compiler-backend-state-ptr state)).shared-object-code-model
      shared-object)))

;; Install representations built from `pools`, recording that type storage.
(define (compiler-backend-state-set-representations-for-pools!
  [state : CompilerBackendState]
  [pools : (& pools compiler_ast_types.AstNodePoolContext)]
  [representations : compiler_ir_types.CompilerIrRepresentationIndex]) : unit
  (let
    [data : CompilerBackendStateData (compiler-backend-state-data state)]
    (set! data.representations representations)
    (set! data.has-representations true)
    (set!
      data.representation-type-stamp
      (compiler_ast_types.ast-node-pool-context-type-stamp pools))
    (compiler-backend-state-data-set! state data)))

;; Whether the installed representations were built from `pools`' live type
;; storage (and so describe the types of the program being emitted).
(define (compiler-backend-state-representations-for-pools?
  [data : (& data CompilerBackendStateData)]
  [pools : (& pools compiler_ast_types.AstNodePoolContext)]) : bool
  (and
    data.has-representations
    (match data.representation-type-stamp
      [(compiler_ast_types.AstMaybeTypePoolStamp.Some stamp)
        (compiler_ast_types.ast-node-pool-context-type-stamp-valid?
          pools
          (& stamp))]
      [(compiler_ast_types.AstMaybeTypePoolStamp.No) false])))

(define (compiler-backend-state-representations
  [state : CompilerBackendState]
  [type-segment-bases : i64]
  [globals : (& compiler_ir_types.CompilerIrGlobalSeq)]
  [functions : (& compiler_ir_types.CompilerIrFunctionSeq)]
  [externs : (& compiler_ir_types.CompilerIrExternSeq)]) : compiler_ir_types.CompilerIrRepresentationIndex
  (let
    [data : (Ptr CompilerBackendStateData) (compiler-backend-state-view state)]
    [global-types : compiler_ir_types.CompilerIrGlobalTypes
      (compiler_ir_types.compiler-ir-global-types-build globals externs)]
    (if (unsafe
      (deref data).has-representations)
      ;; Nominal representation facts survive optimizer rewrites, but a
      ;; return-storage catalog is tied to the current declaration revision.
      ;; Rebuild that catalog at this program boundary rather than retaining
      ;; removed or replaced function declarations from an earlier stage.
      (let
        [retained : compiler_ir_types.CompilerIrRepresentationIndex
          (unsafe
            (deref data).representations)]
        (compiler_ir_types.CompilerIrRepresentationIndex
          retained.word-counts
          retained.class-masks
          retained.stable-word-masks
          retained.header-word-masks
          retained.header-free-word-masks
          (compiler_ir_types.compiler-ir-return-storage-index-reconcile
            type-segment-bases
            (compiler_ir_types.compiler-ir-return-storage-index-claims
              type-segment-bases
              retained.return-storage.type-count
              functions
              externs)
            retained.return-storage)
          global-types))
      (let
        [built : compiler_ir_types.CompilerIrRepresentationIndex
          (compiler_ir_types.compiler-ir-representation-index-build
            type-segment-bases
            (& (compiler_ir_types.compiler-ir-global-seq-empty))
            functions
            externs
            (compiler_ir_types.compiler-ir-representation-index-empty))]
        (set! built.global-types global-types)
        built))))

(define (compiler-backend-return-storage-authority-diagnostic
  [problem : String]) : (Box compiler_diagnostic.CompilerDiagnostic)
  (box
    (compiler_diagnostic.compiler-diagnostic-internal-at-start
      (str_cat.str-cat "backend: " problem))))

(define (compiler-backend-state-ptr [state : CompilerBackendState]) : (MutPtr
    CompilerBackendStateData)
  (unsafe
    (int->ptr (cast state.address : u64) : (MutPtr CompilerBackendStateData))))

(define (compiler-backend-state-view [state : CompilerBackendState]) : (Ptr
    CompilerBackendStateData)
  (unsafe
    (int->ptr (cast state.address : u64) : (Ptr CompilerBackendStateData))))

(define (compiler-backend-state-data [state : CompilerBackendState]) : CompilerBackendStateData
  (unsafe
    (ptr-read
      (int->ptr (cast state.address : u64) : (Ptr CompilerBackendStateData)))))

(define (compiler-backend-state-debug-info? [state : CompilerBackendState]) : bool
  (unsafe
    (deref (compiler-backend-state-view state)).debug-info))

(define (compiler-backend-state-set-debug-info!
  [state : CompilerBackendState]
  [enabled : bool]) : unit
  (unsafe
    (set! (deref (compiler-backend-state-ptr state)).debug-info enabled)))

;; The driver installs the lowering job's table for a single emission.
(define (compiler-backend-state-set-debug-formals!
  [state : CompilerBackendState]
  [formals : compiler_ir_types.CompilerDebugFormals]
  [types : CompilerBackendDebugTypes]) : unit
  (unsafe
    (let
      [data (compiler-backend-state-ptr state)]
      (set! (deref data).debug-formals formals)
      (set! (deref data).debug-types types))))

;; Where the program's `main` breaks the entry rules, if lowering knows.
(define (compiler-backend-state-set-entry-span!
  [state : CompilerBackendState]
  [span : compiler_ir_types.CompilerMaybeSourceSpan]) : unit
  (unsafe
    (set! (deref (compiler-backend-state-ptr state)).entry-span span)))

(define (compiler-backend-state-entry-span [state : CompilerBackendState]) : compiler_ir_types.CompilerMaybeSourceSpan
  (unsafe
    (deref (compiler-backend-state-view state)).entry-span))

(define (compiler-backend-state-debug-types [state : CompilerBackendState]) : CompilerBackendDebugTypes
  (unsafe
    (deref (compiler-backend-state-view state)).debug-types))

(define (compiler-backend-state-debug-formals
  [state : CompilerBackendState]
  [function : i64]) : (__tl_dyn-array i64)
  (let
    [formals : compiler_ir_types.CompilerDebugFormals
      (unsafe
        (deref (compiler-backend-state-view state)).debug-formals)]
    (compiler_ir_types.compiler-debug-formals-lookup (& formals) function)))

(define (compiler-backend-remap-debug-path
  [state : CompilerBackendState]
  [path : String]) : String
  (let
    [data : CompilerBackendStateData (compiler-backend-state-data state)]
    (compiler_ir_types.compiler-debug-path-remap (& data.debug-path-remap) path)))

(define (compiler-backend-state-data-set!
  [state : CompilerBackendState]
  [data : CompilerBackendStateData]) : unit
  (unsafe
    (ptr-write!
      (int->ptr (cast state.address : u64) : (MutPtr CompilerBackendStateData))
      data)))

(define (compiler-backend-state-metrics [state : CompilerBackendState]) : profile_state.CompilerProfileMetrics
  (unsafe
    (deref (compiler-backend-state-view state)).metrics))

(define (compiler-backend-state-advisory-sink [state : CompilerBackendState]) : compiler_diagnostic.CompilerAdvisorySink
  (unsafe
    (deref (compiler-backend-state-view state)).advisory-sink))

(define (compiler-backend-state-set-advisory-sink!
  [state : CompilerBackendState]
  [sink : compiler_diagnostic.CompilerAdvisorySink]) : unit
  (unsafe
    (set! (deref (compiler-backend-state-ptr state)).advisory-sink sink)))

(define (compiler-backend-state-set-metrics!
  [state : CompilerBackendState]
  [metrics : profile_state.CompilerProfileMetrics]) : unit
  (unsafe
    (set! (deref (compiler-backend-state-ptr state)).metrics metrics)))

(define (compiler-backend-state-inline-aggregate-globals
  [state : CompilerBackendState]) : backend_i64_i64_map.Map
  (unsafe
    (deref (compiler-backend-state-view state)).inline-aggregate-globals))

(define (compiler-backend-state-set-inline-aggregate-globals!
  [state : CompilerBackendState]
  [globals : backend_i64_i64_map.Map]) : unit
  (unsafe
    (set!
      (deref (compiler-backend-state-ptr state)).inline-aggregate-globals
      globals)))

;; The reserved byte size of `name`'s inline cell, or 0 for a word cell. This
;; is the ONE predicate every emission site consults.
(define (compiler-backend-inline-aggregate-global-size
  [state : CompilerBackendState]
  [name : i64]) : i64
  (let
    [table : backend_i64_i64_map.Map
      (compiler-backend-state-inline-aggregate-globals state)]
    (match (backend_i64_i64_map.get
      (& table)
      (compiler_ir_types.compiler-ir-symbol-id name))
      [(LookupFound size) size]
      [(LookupMissing) 0])))

(define (compiler-backend-inline-aggregate-global?
  [state : CompilerBackendState]
  [name : i64]) : bool
  (> (compiler-backend-inline-aggregate-global-size state name) 0))

(cfg
  test
  (define (compiler-backend-metric-set!
    [state : CompilerBackendState]
    [metric : i64]
    [value : i64]) : unit
    (profile_state.compiler-profile-metrics-set!
      (compiler-backend-state-metrics state)
      metric
      value)))

(cfg
  test
  (define (compiler-backend-metric-add!
    [state : CompilerBackendState]
    [metric : i64]
    [value : i64]) : unit
    (profile_state.compiler-profile-metrics-add!
      (compiler-backend-state-metrics state)
      metric
      value)))

(define (compiler-backend-state-mir-data-sink-address
  [state : CompilerBackendState]) : i64
  (unsafe
    (deref (compiler-backend-state-view state)).mir-data-sink-address))

(define (compiler-backend-state-set-mir-data-sink-address!
  [state : CompilerBackendState]
  [address : i64]) : unit
  (unsafe
    (set!
      (deref (compiler-backend-state-ptr state)).mir-data-sink-address
      address)))

(define (compiler-backend-stream-state-ptr [state : CompilerBackendStreamState]) : (MutPtr
    CompilerBackendStreamStateData)
  (unsafe
    (int->ptr
      (cast state.address : u64)
      : (MutPtr CompilerBackendStreamStateData))))

(define (compiler-backend-stream-state-view
  [state : CompilerBackendStreamState]) : (Ptr CompilerBackendStreamStateData)
  (unsafe
    (int->ptr (cast state.address : u64) : (Ptr CompilerBackendStreamStateData))))

(define (compiler-backend-stream-state-data
  [state : CompilerBackendStreamState]) : CompilerBackendStreamStateData
  (unsafe
    (ptr-read
      (int->ptr
        (cast state.address : u64)
        : (Ptr CompilerBackendStreamStateData)))))

(define (compiler-backend-stream-state-data-set!
  [state : CompilerBackendStreamState]
  [data : CompilerBackendStreamStateData]) : unit
  (unsafe
    (ptr-write!
      (int->ptr
        (cast state.address : u64)
        : (MutPtr CompilerBackendStreamStateData))
      data)))

(define (compiler-backend-stream-state-new) : CompilerBackendStreamState
  (let
    [cell : (__tl_dyn-array CompilerBackendStreamStateData)
      (__tl_make-array
        (CompilerBackendStreamStateData
          false
          (unsafe
            (arena.from-raw-handle 0))
          (unsafe
            (arena.mark-from-raw-handle 0))
          (unsafe
            (arena.from-raw-handle 0))
          (unsafe
            (arena.mark-from-raw-handle 0))
          (unsafe
            (arena.from-raw-handle 0))
          (text_buf.empty)
          (text_buf.empty)
          0
          false
          (backend_string_i64_map.with-capacity 1)
          0
          0))]
    (CompilerBackendStreamState
      (cast
        (unsafe
          (ptr->int
            (ptr-cast
              (__tl_array-data cell)
              : (Ptr CompilerBackendStreamStateData))))
        : i64))))

(define (compiler-backend-state-copy-thunk-xmm-masks
  [state : CompilerBackendState]) : (__tl_dyn-array i64)
  (unsafe
    (deref (compiler-backend-state-view state)).copy-thunk-xmm-masks))

(define (compiler-backend-state-set-copy-thunk-xmm-masks!
  [state : CompilerBackendState]
  [masks : (__tl_dyn-array i64)]) : unit
  (unsafe
    (set! (deref (compiler-backend-state-ptr state)).copy-thunk-xmm-masks masks)))

(define (compiler-backend-state-copy-thunk-xmm-mask
  [state : CompilerBackendState]
  [idx : i64]) : i64
  (let
    [data : (Ptr CompilerBackendStateData) (compiler-backend-state-view state)]
    [count : i64
      (unsafe
        (deref data).copy-thunk-count)]
    (if (or (< idx 0) (>= idx count))
      -1
      (let
        [masks : (__tl_dyn-array i64)
          (unsafe
            (deref data).copy-thunk-xmm-masks)]
        (if (< idx (array-length masks))
          (array-ref masks idx)
          -1)))))

(define (compiler-backend-state-stream-state
  [backend-state : CompilerBackendState]) : CompilerBackendStreamState
  (unsafe
    (let
      [data : (MutPtr CompilerBackendStateData)
        (compiler-backend-state-ptr backend-state)]
      [address : i64 (deref data).stream-state-address]
      (if (= address 0)
        (let
          [owner : arena.Arena
            (unsafe
              (arena.from-raw-handle
                (compiler-backend-state-owner-arena backend-state)))]
          [stream-state : CompilerBackendStreamState
            (in-arena owner (compiler-backend-stream-state-new))]
          (set! (deref data).stream-state-address stream-state.address)
          stream-state)
        (CompilerBackendStreamState address)))))

(define (compiler-backend-assembly-stream-home-arena-handle-value
  [stream : CompilerBackendStreamState]) : i64
  (arena.raw-handle
    (unsafe
      (deref (compiler-backend-stream-state-view stream)).assembly-home-arena)))

(define (compiler-backend-state-intern [state : CompilerBackendState]) : ci.InternCompatState
  (unsafe
    (deref (compiler-backend-state-view state)).intern-state))

(define (compiler-backend-state-owner-arena [state : CompilerBackendState]) : i64
  (unsafe
    (deref (compiler-backend-state-view state)).owner-arena))

(define (compiler-backend-state-emission-arena [state : CompilerBackendState]) : i64
  (unsafe
    (deref (compiler-backend-state-view state)).emission-arena))

(define (compiler-backend-state-set-emission-arena!
  [state : CompilerBackendState]
  [owner : arena.Arena]) : unit
  (unsafe
    (set!
      (deref (compiler-backend-state-ptr state)).emission-arena
      (arena.raw-handle owner))))

(define (compiler-backend-state-ensure-emission-arena!
  [state : CompilerBackendState]) : arena.Arena
  (unsafe
    (let
      [data : (MutPtr CompilerBackendStateData)
        (compiler-backend-state-ptr state)]
      [stored : i64 (deref data).emission-arena]
      (if (= stored 0)
        (let
          [current : arena.Arena (arena.current)]
          (set! (deref data).emission-arena (arena.raw-handle current))
          current)
        (arena.from-raw-handle stored)))))

(define (compiler-backend-state-clear-emission-arena!
  [state : CompilerBackendState]) : unit
  (unsafe
    (set! (deref (compiler-backend-state-ptr state)).emission-arena 0)))

(define (compiler-backend-state-current-emission-arena
  [state : CompilerBackendState]) : arena.Arena
  (let
    [stored : i64 (compiler-backend-state-emission-arena state)]
    (if (= stored 0)
      (arena.current)
      (unsafe
        (arena.from-raw-handle stored)))))

;; Whether scalar functions get full register allocation. Register allocation
;; makes the EMITTED binary faster but its planning + register-aware emission
;; cost more compile time than it saves on a single self-compile, so it is
;; reserved for full optimization. Lower opt levels stay on
;; cheap stack-only homing. The option is owned by each CompilerBackendState,
;; so a given job emits deterministically even when another job is active.
;; SIMD (Avx2/Avx512) functions always use register allocation regardless.
(define (compiler-backend-state-scalar-registers-enabled?
  [state : CompilerBackendState]) : bool
  (unsafe
    (deref (compiler-backend-state-view state)).scalar-registers-enabled))

(define (compiler-backend-state-set-scalar-registers-enabled!
  [state : CompilerBackendState]
  [enabled : bool]) : unit
  (unsafe
    (set!
      (deref (compiler-backend-state-ptr state)).scalar-registers-enabled
      enabled)))

;; Scalar register allocation is reserved for the high-quality path.
(define (compiler-backend-state-set-opt-level!
  [state : CompilerBackendState]
  [opt-level : i64]) : unit
  (let
    [high-quality? : bool (opt_level.opt-level-full? opt-level)]
    (compiler-backend-state-set-scalar-registers-enabled! state high-quality?)
    (unsafe
      (set! (deref (compiler-backend-state-ptr state)).opt1 (= opt-level 1))
      (set!
        (deref (compiler-backend-state-ptr state)).unoptimized
        (= opt-level 0))
      (set!
        (deref (compiler-backend-state-ptr state)).loop-align-enabled
        high-quality?))))

;; Loop tops and function entries are aligned on the full speed path only, as
;; GCC's -falign-functions/-falign-loops: `-Os` and opt-level < 2 emit no
;; padding at all. Without it a one-byte change anywhere earlier in `.text`
;; moves every later hot loop across fetch and uop-cache lines.
(define (compiler-backend-state-loop-align-enabled?
  [state : CompilerBackendState]) : bool
  (unsafe
    (and
      (deref (compiler-backend-state-view state)).loop-align-enabled
      (not (deref (compiler-backend-state-view state)).optimize-for-size))))

(define (compiler-backend-state-unoptimized? [state : CompilerBackendState]) : bool
  (unsafe
    (deref (compiler-backend-state-view state)).unoptimized))

(define (compiler-backend-state-optimize-for-size?
  [state : CompilerBackendState]) : bool
  (unsafe
    (deref (compiler-backend-state-view state)).optimize-for-size))

(define (compiler-backend-state-set-optimize-for-size!
  [state : CompilerBackendState]
  [enabled : bool]) : unit
  (unsafe
    (set! (deref (compiler-backend-state-ptr state)).optimize-for-size enabled)))

;; Borrow the job's intern state in place; a by-value read would copy the
;; whole capability for a single lane lookup.
(define (compiler-backend-state-intern-ref
  [state : (& state CompilerBackendState)]) : (& state ci.InternCompatState)
  (let
    [cell : (Array i64 1)
      (array
        (+
          state.address
          (comptime (offset-of (type CompilerBackendStateData) intern-state))))]
    (unsafe
      (ptr-read
        (ptr-cast (__tl_array-data cell) : (Ptr (& state ci.InternCompatState)))))))

(define (compiler-backend-state-intern-generation
  [state : CompilerBackendState]) : i64
  (ci.intern-compat-state-generation
    (compiler-backend-state-intern-ref (& state))))

(define (compiler-backend-state-intern-table-id [state : CompilerBackendState]) : i64
  (ci.intern-compat-state-table-id
    (compiler-backend-state-intern-ref (& state))))

(define (compiler-backend-state-absolute-switch-ok?
  [state : CompilerBackendState]) : bool
  (unsafe
    (deref (compiler-backend-state-view state)).absolute-switch-ok))

(define (compiler-backend-state-set-absolute-switch-ok!
  [state : CompilerBackendState]
  [ok : bool]) : unit
  (unsafe
    (set! (deref (compiler-backend-state-ptr state)).absolute-switch-ok ok)))

(define (compiler-backend-state-abort-site-counter
  [state : CompilerBackendState]) : i64
  (unsafe
    (deref (compiler-backend-state-view state)).abort-site-counter))

(define (compiler-backend-state-set-abort-site-counter!
  [state : CompilerBackendState]
  [value : i64]) : unit
  (unsafe
    (set! (deref (compiler-backend-state-ptr state)).abort-site-counter value)))

(define (compiler-backend-symbol-text-state
  [state : CompilerBackendState]
  [id : i64]) : String
  (if (compiler_ir_types.compiler-ir-symbol-owned? id)
    (compiler_ir_types.compiler-ir-symbol-text id)
    (if (compiler-backend-state-intern-id-valid? state id)
      (ci.intern-compat-state-str (compiler-backend-state-intern state) id)
      "")))

;; The program's function and extern lookup tables, built once per program in
;; the arena that is current when the index is built. `self` holds the
;; table's own address, so a borrow of it is one load (see
;; compiler-backend-program-tables). `representations` is read by offset, so it
;; stays ahead of the hashmap fields, whose comptime layout is not reliable in
;; every compilation root.
(defstruct CompilerBackendProgramTables
  ;; The tables' own address, written by the creator through raw memory: the
  ;; slot is storage, not a field any code reads.
  (self u64)
  ;; Shared pre-optimization nominal representation capability. It positively
  ;; distinguishes one-word handles, register groups, and unresolved forms.
  (representations compiler_ir_types.CompilerIrRepresentationIndex)
  (functions backend_i64_i64_map.Map)
  (function-names (__tl_dyn-array String))
  (function-symbols (__tl_dyn-array String))
  (function-signatures (__tl_dyn-array CompilerBackendMaybeSignature))
  (bool-returns (__tl_dyn-array bool))
  ;; By function slot: the hidden-argument index of an internal leading
  ;; return-storage function, which returns that argument as `u64` on every
  ;; path, or -1.
  (function-leading-sret (__tl_dyn-array i64))
  (extern-signatures backend_i64_i64_map.Map)
  (extern-signature-values (__tl_dyn-array CompilerBackendMaybeSignature))
  ;; Extern call classification, packed by extern slot: bit 0 is C ABI,
  ;; bit 1 has aggregate parameters, and the remaining bits encode the
  ;; C-varargs fixed-parameter count plus one. The reference index maps both
  ;; source names and link symbols to this same slot.
  (extern-call-infos (__tl_dyn-array i64))
  (extern-references backend_i64_i64_map.Map)
  (extern-link-references backend_i64_i64_map.Map)
  (extern-link-symbols (__tl_dyn-array i64))
  (extern-provided (__tl_dyn-array bool)))

;; A program index is a Copy handle: the address of its tables plus the
;; capabilities every emission path reads directly.
(defstruct CompilerBackendProgramIndex
  (tables u64)
  ;; Explicit type-reader handle for this backend job. It is snapshotted from
  ;; the job's pools once and then travels with the already-ubiquitous index.
  (type-segment-bases i64)
  ;; Profile hooks share this job-owned handle instead of selecting a global
  ;; timing/summary table.
  (profile-state profile_state.CompilerProfileState)
  ;; Exact backend job owner.  All emission paths use this capability rather
  ;; than consulting the active compatibility intern table.
  (backend-state CompilerBackendState))

(define (compiler-backend-program-tables
  [index : (& index CompilerBackendProgramIndex)]) : (&
    index
    CompilerBackendProgramTables)
  (unsafe
    (ptr-read
      (int->ptr index.tables : (Ptr (& index CompilerBackendProgramTables))))))

;; Borrowed view of the program representations without copying the struct.
(define (compiler-backend-program-index-representations-borrow
  [index : (& index CompilerBackendProgramIndex)]) : (&
    index
    compiler_ir_types.CompilerIrRepresentationIndex)
  (let
    [tables (compiler-backend-program-tables index)]
    (& tables.representations)))

;; By-value shallow view for the helpers that take the representations by value.
(define (compiler-backend-program-index-representations
  [index : CompilerBackendProgramIndex]) : compiler_ir_types.CompilerIrRepresentationIndex
  (unsafe
    (ptr-read
      (int->ptr
        (+
          index.tables
          (cast
            (comptime
              (offset-of (type CompilerBackendProgramTables) representations))
            : u64))
        : (Ptr compiler_ir_types.CompilerIrRepresentationIndex)))))

(define (compiler-backend-symbol-text-index
  [index : CompilerBackendProgramIndex]
  [id : i64]) : String
  (compiler-backend-symbol-text-state index.backend-state id))

(defenum CompilerBackendDebugFileIndex
  (No)
  ;; Sparse path-id -> deterministic one-based file number map, plus paths in
  ;; first-seen order.  This avoids allocating intern-capacity entries when a
  ;; program has only a handful of source files.
  (Files backend_i64_i64_map.Map (__tl_dyn-array i64) i64))

(defstruct CompilerBackendSourceSpanIndex
  (entries backend_i64_i64_map.Map)
  (values (__tl_dyn-array compiler_ir_types.CompilerMaybeSourceSpan))
  (debug-files CompilerBackendDebugFileIndex)
  (instructions CompilerBackendInstrSpanIndex)
  (backend-state CompilerBackendState))

(defenum CompilerBackendInstrSpanIndex
  (None)
  (Links backend_i64_i64_map.Map (__tl_dyn-array i64)))

(defstruct CompilerBackendDebugFileBuildState
  (numbers backend_i64_i64_map.Map)
  (paths (__tl_dyn-array i64))
  (count i64)
  (backend-state CompilerBackendState))

(define (compiler-backend-state-intern-id-valid?
  [state : CompilerBackendState]
  [id : i64]) : bool
  (let
    [intern-state (compiler-backend-state-intern-ref (& state))]
    (and
      (>= id 0)
      (or
        (< id (ci.intern-compat-state-pool-len intern-state))
        (ci.intern-compat-state-generated-id-active? intern-state id)))))

(define (compiler-backend-debug-file-add!
  [build : CompilerBackendDebugFileBuildState]
  [path-id : i64]) : CompilerBackendDebugFileBuildState
  (let
    [out : CompilerBackendDebugFileBuildState build]
    (if (or
      (<= path-id 0)
      (not (compiler-backend-state-intern-id-valid? out.backend-state path-id)))
      out
      (if (backend_i64_i64_map.contains? (& out.numbers) path-id)
        out
        (begin
          (backend_i64_i64_map.insert-ref!
            (&mut out.numbers)
            path-id
            (+ out.count 1))
          (set! (array-ref out.paths out.count) path-id)
          (+= out.count 1)
          out)))))

(define (compiler-backend-debug-files-from-function-entries
  [entries : (& entries compiler_ir_types.CompilerSourceSpansEntryList)]
  [index : i64]
  [build : CompilerBackendDebugFileBuildState]) : CompilerBackendDebugFileBuildState
  (if (>= index entries.len)
    build
    (let
      [span-entry : compiler_ir_types.CompilerSourceSpansEntry
        (array-ref entries.slots index)]
      [next : CompilerBackendDebugFileBuildState
        (compiler-backend-debug-file-add! build span-entry.path-id)]
      (compiler-backend-debug-files-from-function-entries
        entries
        (+ index 1)
        next))))

(define (compiler-backend-debug-files-from-instr-entries
  [entries : (& entries compiler_ir_types.CompilerSourceSpansInstrEntryList)]
  [index : i64]
  [build : CompilerBackendDebugFileBuildState]) : CompilerBackendDebugFileBuildState
  (if (>= index entries.len)
    build
    (let
      [span-entry : compiler_ir_types.CompilerSourceSpansInstrEntry
        (array-ref entries.slots index)]
      [next : CompilerBackendDebugFileBuildState
        (compiler-backend-debug-file-add! build span-entry.path-id)]
      (compiler-backend-debug-files-from-instr-entries entries (+ index 1) next))))

(define (compiler-backend-debug-file-index-build-with-backend-state
  [backend-state : CompilerBackendState]
  [spans : (& spans compiler_ir_types.CompilerSourceSpans)]) : CompilerBackendDebugFileIndex
  (if (compiler_ir_types.compiler-source-spans-debug? spans)
    (match spans
      [(Spans entries instr-entries _ _)
        (let
          [capacity : i64 (+ entries.len instr-entries.len)]
          [build : CompilerBackendDebugFileBuildState
            (in-arena
              (compiler-backend-state-current-emission-arena backend-state)
              (CompilerBackendDebugFileBuildState
                (backend_i64_i64_map.with-capacity 16)
                (__tl_make-array i64 capacity)
                0
                backend-state))]
          [after-functions : CompilerBackendDebugFileBuildState
            (compiler-backend-debug-files-from-function-entries entries 0 build)]
          [after-instrs : CompilerBackendDebugFileBuildState
            (compiler-backend-debug-files-from-instr-entries
              instr-entries
              0
              after-functions)]
          (Files after-instrs.numbers after-instrs.paths after-instrs.count))])
    (No)))

(define (compiler-backend-debug-file-number
  [index : (& CompilerBackendSourceSpanIndex)]
  [path-id : i64]) : i64
  (match index.debug-files
    [(No) 0]
    [(Files numbers _ _)
      (if (or
        (<= path-id 0)
        (not
          (compiler-backend-state-intern-id-valid?
            (CompilerBackendState index.backend-state.address)
            path-id)))
        0
        (match (backend_i64_i64_map.get (& numbers) path-id)
          [(LookupFound number) number]
          [(LookupMissing) 0]))]))

(define (compiler-backend-runtime-tail-profile?
  [tail : CompilerBackendRuntimeTailPlan]) : bool
  tail.profile)

(define (compiler-backend-runtime-tail-tlci-macro-entry?
  [tail : CompilerBackendRuntimeTailPlan]) : bool
  tail.tlci-macro-entry)

(define (compiler-backend-runtime-tail-arena-debug?
  [tail : CompilerBackendRuntimeTailPlan]) : bool
  tail.arena-debug)

(define (compiler-backend-runtime-tail-startup-profile?
  [tail : CompilerBackendRuntimeTailPlan]) : bool
  tail.startup-profile)

(define (compiler-backend-runtime-plan-tail [plan : CompilerBackendRuntimePlan]) : CompilerBackendRuntimeTailPlan
  (match plan
    [(Plan _ _ _ _ _ _ _ tail) tail]))

(define (compiler-backend-target-abi [target : CompilerBackendTarget]) : compiler_abi.CompilerRegTargetAbi
  (match target
    [(CompilerBackendTarget.Linux) Linux]
    [(CompilerBackendTarget.Windows) Windows]))

(defenum CompilerBackendMode
  (Scalar)
  (Sse2)
  (Avx2)
  (Avx512))

(clone_gen.gen-clone CompilerBackendMode)

(define (compiler-backend-mode-scalar? [mode : CompilerBackendMode]) : bool
  (match mode
    [(Scalar) true]
    [_ false]))

(define (compiler-backend-mode-sse2? [mode : CompilerBackendMode]) : bool
  (match mode
    [(Sse2) true]
    [_ false]))

(define (compiler-backend-mode-avx2? [mode : CompilerBackendMode]) : bool
  (match mode
    [(Avx2) true]
    [_ false]))

;; Per-emission user-symbol mangling is sparse and owned by CompilerBackendState.
;; The cache's key/value/epoch lanes live in the state owner and retain their
;; capacity, while each epoch's mangled String payload follows the explicit
;; outer emission owner. There are no no-owner cache adapters: every internal
;; route carries its exact backend state.
(define (compiler-backend-state-user-symbol-cache-reset!
  [state : CompilerBackendState]) : unit
  (let
    [data : (MutPtr CompilerBackendStateData)
      (compiler-backend-state-ptr state)]
    (unsafe
      (set!
        (deref data).user-symbol-cache-epoch
        (+ (deref data).user-symbol-cache-epoch 1))
      (set! (deref data).user-symbol-cache-count 0)
      (set!
        (deref data).user-symbol-cache-generation
        (compiler-backend-state-intern-generation state))
      (set!
        (deref data).user-symbol-cache-table-id
        (compiler-backend-state-intern-table-id state)))))

(define (compiler-backend-state-user-symbol-cache-ensure-current!
  [state : CompilerBackendState]) : unit
  (let
    [data : (Ptr CompilerBackendStateData) (compiler-backend-state-view state)]
    (unsafe
      (if (and
        (=
          (deref data).user-symbol-cache-generation
          (compiler-backend-state-intern-generation state))
        (=
          (deref data).user-symbol-cache-table-id
          (compiler-backend-state-intern-table-id state)))
        unit
        (compiler-backend-state-user-symbol-cache-reset! state)))))

(define (compiler-backend-state-user-symbol-cache-hash
  [id : i64]
  [capacity : i64]) : i64
  (let
    [raw : i64 (% (* id 6364136223846793005) capacity)]
    (if (< raw 0)
      (- 0 raw)
      raw)))

(define (compiler-backend-state-user-symbol-cache-allocate!
  [state : CompilerBackendState]
  [capacity : i64]) : unit
  (unsafe
    (let
      [data : (MutPtr CompilerBackendStateData)
        (compiler-backend-state-ptr state)]
      [owner : arena.Arena
        (unsafe
          (arena.from-raw-handle (deref data).owner-arena))]
      [keys : (__tl_dyn-array i64)
        (in-arena owner (__tl_make-array i64 capacity))]
      [values : (__tl_dyn-array String)
        (in-arena owner (__tl_make-array String capacity))]
      [epochs : (__tl_dyn-array i64)
        (in-arena owner (__tl_make-array i64 capacity))]
      (for [i (iterator.range 0 capacity)]
        (set! (array-ref keys i) -1)
        (set! (array-ref epochs i) 0))
      (set! (deref data).user-symbol-cache-keys keys)
      (set! (deref data).user-symbol-cache-values values)
      (set! (deref data).user-symbol-cache-epochs epochs))))

(define (compiler-backend-state-user-symbol-cache-rehash!
  [state : CompilerBackendState]
  [new-capacity : i64]) : unit
  (let
    [data : CompilerBackendStateData (compiler-backend-state-data state)]
    [old-keys : (__tl_dyn-array i64) data.user-symbol-cache-keys]
    [old-values : (__tl_dyn-array String) data.user-symbol-cache-values]
    [old-epochs : (__tl_dyn-array i64) data.user-symbol-cache-epochs]
    [old-capacity : i64 (array-length old-keys)]
    [owner : arena.Arena
      (unsafe
        (arena.from-raw-handle data.owner-arena))]
    [keys : (__tl_dyn-array i64)
      (in-arena owner (__tl_make-array i64 new-capacity))]
    [values : (__tl_dyn-array String)
      (in-arena owner (__tl_make-array String new-capacity))]
    [epochs : (__tl_dyn-array i64)
      (in-arena owner (__tl_make-array i64 new-capacity))]
    (for [i (iterator.range 0 new-capacity)]
      (set! (array-ref keys i) -1)
      (set! (array-ref epochs i) 0))
    (for [i (iterator.range 0 old-capacity)]
      (let
        [key : i64 (array-ref old-keys i)]
        (if (and
          (>= key 0)
          (= (array-ref old-epochs i) data.user-symbol-cache-epoch))
          (let
            [slot : i64
              (compiler-backend-state-user-symbol-cache-hash key new-capacity)]
            (while (>= (array-ref keys slot) 0)
              (set! slot (% (+ slot 1) new-capacity)))
            (set! (array-ref keys slot) key)
            (set!
              (array-ref values slot)
              (owned_view.compiler-owned-element-view old-values i))
            (set! (array-ref epochs slot) data.user-symbol-cache-epoch))
          unit)))
    (set! data.user-symbol-cache-keys keys)
    (set! data.user-symbol-cache-values values)
    (set! data.user-symbol-cache-epochs epochs)
    (compiler-backend-state-data-set! state data)))

(define (compiler-backend-state-user-symbol-id
  [state : CompilerBackendState]
  [name-id : i64]) : String
  (compiler-backend-state-user-symbol-cache-ensure-current! state)
  (if (not
    (or
      (compiler_ir_types.compiler-ir-symbol-owned? name-id)
      (compiler-backend-state-intern-id-valid? state name-id)))
    ""
    (let
      [data : (MutPtr CompilerBackendStateData)
        (compiler-backend-state-ptr state)]
      [keys : (__tl_dyn-array i64)
        (unsafe
          (deref data).user-symbol-cache-keys)]
      [capacity : i64 (array-length keys)]
      (if (= capacity 0)
        (begin
          (compiler-backend-state-user-symbol-cache-allocate! state 16)
          (compiler-backend-state-user-symbol-id state name-id))
        (let
          [values : (__tl_dyn-array String)
            (unsafe
              (deref data).user-symbol-cache-values)]
          [epochs : (__tl_dyn-array i64)
            (unsafe
              (deref data).user-symbol-cache-epochs)]
          [epoch : i64
            (unsafe
              (deref data).user-symbol-cache-epoch)]
          [count : i64
            (unsafe
              (deref data).user-symbol-cache-count)]
          [slot : i64
            (compiler-backend-state-user-symbol-cache-hash name-id capacity)]
          [steps : i64 0]
          [found : bool false]
          [insert-slot : i64 -1]
          (while (and (not found) (< steps capacity))
            (let
              [key : i64 (array-ref keys slot)]
              (if (or (< key 0) (not (= (array-ref epochs slot) epoch)))
                (begin
                  (set! insert-slot slot)
                  (set! found true))
                (if (= key name-id)
                  (begin
                    (set! insert-slot slot)
                    (set! found true))
                  (begin
                    (set! slot (% (+ slot 1) capacity))
                    (+= steps 1))))))
          (if (and
            (= insert-slot slot)
            (>= (array-ref keys insert-slot) 0)
            (= (array-ref epochs insert-slot) epoch)
            (= (array-ref keys insert-slot) name-id))
            (owned_view.compiler-owned-element-view values insert-slot)
            (if (> (* (+ count 1) 4) (* capacity 3))
              (begin
                (compiler-backend-state-user-symbol-cache-rehash!
                  state
                  (* capacity 2))
                (compiler-backend-state-user-symbol-id state name-id))
              (let
                [emission-owner : arena.Arena
                  (compiler-backend-state-current-emission-arena state)]
                [mangled : String
                  (in-arena
                    emission-owner
                    (compiler-backend-user-symbol-uncached
                      (compiler-backend-symbol-text-state state name-id)))]
                (set! (array-ref keys insert-slot) name-id)
                (set!
                  (array-ref values insert-slot)
                  (in-arena emission-owner (string.copy mangled)))
                (set! (array-ref epochs insert-slot) epoch)
                (unsafe
                  (set! (deref data).user-symbol-cache-count (+ count 1)))
                mangled))))))))

;; Compatibility adapter: capture the active exact intern view for this
;; synchronous operation.  Explicit backend paths call the state-taking twin.
(define (compiler-backend-user-symbol-id [name-id : i64]) : String
  (compiler-backend-state-user-symbol-id
    (compiler-backend-state-new (ci.intern-compat-state-capture-active))
    name-id))

(defenum ResultBackendRuntimePlan
  (:must-use)
  (Ok CompilerBackendRuntimePlan)
  (Err String))

(defstruct BackendStringSeq
  (slots (__tl_dyn-array String))
  (len i64))

(defstruct BackendSymbolSeq
  (slots (__tl_dyn-array i64))
  (len i64))

(defstruct BackendFloatEntry
  (ty compiler_ast_types.AstType)
  (bits u64))

(defstruct BackendFloatSeq
  (slots (__tl_dyn-array BackendFloatEntry))
  (len i64))

;; Capacity-doubling growth for the array-backed backend sequences (same shape as
;; compiler-ir-instr-builder-*): copy the live prefix into a doubled array.
(define (compiler-backend-seq-capacity [cap : i64]) : i64
  (if (< cap 1)
    4
    (* cap 2)))

(define (compiler-backend-string-copy-range!
  [dst : (&mut dst (__tl_dyn-array String))]
  [src : (& src (__tl_dyn-array String))]
  [count : i64]) : unit
  (for [index (iterator.range 0 count)]
    (set!
      (array-ref dst index)
      (owned_view.compiler-owned-element-view src index))))

(define (compiler-backend-string-push!
  [seq : (&mut seq BackendStringSeq)]
  [head : String]) : unit
  (if (< seq.len (array-length seq.slots))
    unit
    (let
      [bigger : (__tl_dyn-array String)
        (__tl_make-array
          String
          (compiler-backend-seq-capacity (array-length seq.slots)))]
      (compiler-backend-string-copy-range! (&mut bigger) (& seq.slots) seq.len)
      (set! seq.slots bigger)))
  (let
    [index : i64 seq.len]
    (set! (array-ref seq.slots index) head)
    (set! seq.len (+ index 1))))

(define (compiler-backend-symbol-copy-range!
  [dst : (&mut dst (__tl_dyn-array i64))]
  [src : (& src (__tl_dyn-array i64))]
  [count : i64]) : unit
  (for [index (iterator.range 0 count)]
    (set! (array-ref dst index) (array-ref src index))))

(define (compiler-backend-symbol-push!
  [seq : (&mut seq BackendSymbolSeq)]
  [head : i64]) : unit
  (if (< seq.len (array-length seq.slots))
    unit
    (let
      [bigger : (__tl_dyn-array i64)
        (__tl_make-array
          i64
          (compiler-backend-seq-capacity (array-length seq.slots)))]
      (compiler-backend-symbol-copy-range! (&mut bigger) (& seq.slots) seq.len)
      (set! seq.slots bigger)))
  (let
    [index : i64 seq.len]
    (set! (array-ref seq.slots index) head)
    (set! seq.len (+ index 1))))

(define (compiler-backend-float-copy-range!
  [dst : (&mut dst (__tl_dyn-array BackendFloatEntry))]
  [src : (& src (__tl_dyn-array BackendFloatEntry))]
  [count : i64]) : unit
  (for [index (iterator.range 0 count)]
    (set!
      (array-ref dst index)
      (owned_view.compiler-owned-element-view src index))))

(define (compiler-backend-float-push!
  [seq : (&mut seq BackendFloatSeq)]
  [entry : BackendFloatEntry]) : unit
  (if (< seq.len (array-length seq.slots))
    unit
    (let
      [bigger : (__tl_dyn-array BackendFloatEntry)
        (__tl_make-array
          BackendFloatEntry
          (compiler-backend-seq-capacity (array-length seq.slots)))]
      (compiler-backend-float-copy-range! (&mut bigger) (& seq.slots) seq.len)
      (set! seq.slots bigger)))
  (let
    [index : i64 seq.len]
    (set! (array-ref seq.slots index) entry)
    (set! seq.len (+ index 1))))

(define (compiler-backend-empty-label-seq) : BackendSymbolSeq
  (BackendSymbolSeq (__tl_make-array i64 0) 0))

(define (compiler-backend-symbol-list-contains-id?
  [items : (& items BackendSymbolSeq)]
  [needle-id : i64]) : bool
  (let
    [n : i64 items.len]
    (for [i (iterator.range 0 n)]
      (when
        (=
          (compiler_ir_types.compiler-ir-symbol-id (array-ref items.slots i))
          needle-id)
        (return true)))
    false))

(defstruct BackendStringSet
  (seen backend_string_i64_map.Map)
  (items BackendStringSeq))

(defstruct BackendSymbolSet
  (seen backend_i64_i64_map.Map)
  (items BackendSymbolSeq))

(defstruct BackendFloatSet
  (seen backend_string_i64_map.Map)
  (items BackendFloatSeq))

(define compiler-backend-copy-thunk-size-opt-min-bytes : i64
  32)

;; Buckets `0..127` count `CopyBytes` sizes `4*i` (`0..508 B`); bucket `128`
;; counts `>= 512 B`. Allocated inside `copy-thunk-arena` per program emission.
(define compiler-backend-copy-thunk-size-bucket-max : i64
  128)

(define (compiler-backend-copy-thunk-size-bucket [bytes : i64]) : i64
  (let
    [idx : i64 (/ bytes 4)]
    (if (> idx compiler-backend-copy-thunk-size-bucket-max)
      compiler-backend-copy-thunk-size-bucket-max
      idx)))

(defstruct CompilerBackendProgramCollections
  (functions BackendSymbolSet)
  (references BackendSymbolSet)
  (strings BackendStringSet)
  (str-descs BackendStringSet)
  (floats BackendFloatSet)
  (bytes BackendStringSet)
  ;; The members of `bytes` an instruction names: only these need a descriptor.
  (bytes-descs BackendStringSet)
  (uses-avx2-i64-lane-id bool)
  (uses-avx512-i64-lane-id bool)
  (uses-tail-mask-table bool)
  (uses-f64-neg bool)
  (uses-f32-neg bool)
  (has-spmd-private bool)
  (has-spmd-call bool)
  (switch-functions (__tl_dyn-array i64)))

(define (compiler-backend-string-set-new [capacity : i64]) : BackendStringSet
  (BackendStringSet
    (backend_string_i64_map.with-capacity capacity)
    (BackendStringSeq (__tl_make-array String 0) 0)))

(define (compiler-backend-symbol-set-new [capacity : i64]) : BackendSymbolSet
  (BackendSymbolSet
    (backend_i64_i64_map.with-capacity capacity)
    (BackendSymbolSeq (__tl_make-array i64 0) 0)))

(define (compiler-backend-float-payload-bits
  [ty : (& ty compiler_ast_types.AstType)]
  [bits : u64]) : u64
  (if (compiler-backend-f64-type? ty)
    bits
    (bit-and bits 0xffffffff)))

(define (compiler-backend-float-to-u64-threshold-bits
  [ty : (& ty compiler_ast_types.AstType)]) : u64
  (match ty
    ;; IEEE-754 encodings of 2^63 in the source precision.
    [(F32) 1593835520]
    [_ 4890909195324358656]))

(define (compiler-backend-float-key
  [ty : (& ty compiler_ast_types.AstType)]
  [bits : u64]) : String
  (str_cat.str-cat
    (match ty
      [(F32) "f32"]
      [_ "f64"])
    ":"
    (string.int->string
      (cast (compiler-backend-float-payload-bits ty bits) : i64))))

(define (compiler-backend-float-set-new [capacity : i64]) : BackendFloatSet
  (BackendFloatSet
    (backend_string_i64_map.with-capacity capacity)
    (BackendFloatSeq (__tl_make-array BackendFloatEntry 0) 0)))

(define (compiler-backend-string-set-add!
  [set : (&mut set BackendStringSet)]
  [text : String]) : unit
  (unless
    (backend_string_i64_map.contains-borrowed? (& set.seen) (& text))
    (backend_string_i64_map.insert-ref! (&mut set.seen) (string.copy text) 1)
    (compiler-backend-string-push! (&mut set.items) text)))

(define (compiler-backend-symbol-set-add!
  [set : (&mut set BackendSymbolSet)]
  [symbol : i64]
  [use-kind : i64]) : unit
  (let
    [id : i64 (compiler_ir_types.compiler-ir-symbol-id symbol)]
    (match (backend_i64_i64_map.get (& set.seen) id)
      [(LookupFound previous)
        (let
          [combined : i64 (bit-or previous use-kind)]
          (unless
            (= previous combined)
            (backend_i64_i64_map.insert-ref! (&mut set.seen) id combined)))]
      [(LookupMissing)
        (backend_i64_i64_map.insert-ref! (&mut set.seen) id use-kind)
        (compiler-backend-symbol-push! (&mut set.items) symbol)])))

;; The references set keeps all uses for runtime planning and extern emission.
;; Admission distinguishes the two reference forms it resolves before emission.
(define compiler-backend-reference-data : i64
  1)
(define compiler-backend-reference-address : i64
  2)

(define (compiler-backend-program-reference-kinds
  [collections : (& collections CompilerBackendProgramCollections)]
  [name : i64]) : i64
  (backend_i64_i64_map.get-value-or (& collections.references.seen) name 0))

(define (compiler-backend-float-set-add!
  [set : (&mut set BackendFloatSet)]
  [ty : compiler_ast_types.AstType]
  [bits : u64]) : unit
  (let
    [payload-bits : u64 (compiler-backend-float-payload-bits (& ty) bits)]
    [key : String (compiler-backend-float-key (& ty) payload-bits)]
    (unless
      (backend_string_i64_map.contains-borrowed? (& set.seen) (& key))
      (backend_string_i64_map.insert-ref! (&mut set.seen) key 1)
      (compiler-backend-float-push!
        (&mut set.items)
        (BackendFloatEntry ty payload-bits)))))

(define (compiler-backend-program-collections-new) : CompilerBackendProgramCollections
  (CompilerBackendProgramCollections
    (compiler-backend-symbol-set-new 256)
    (compiler-backend-symbol-set-new 256)
    (compiler-backend-string-set-new 256)
    (compiler-backend-string-set-new 64)
    (compiler-backend-float-set-new 256)
    (compiler-backend-string-set-new 64)
    (compiler-backend-string-set-new 64)
    false
    false
    false
    false
    false
    false
    false
    (__tl_make-array i64 0)))

;; The program walk records into one collections owner in place.
(define (compiler-backend-program-collections-add-function!
  [collections : (&mut collections CompilerBackendProgramCollections)]
  [name : i64]) : unit
  (compiler-backend-symbol-set-add! (&mut collections.functions) name 0)
  (compiler-backend-symbol-set-add! (&mut collections.references) name 0))

(define (compiler-backend-program-collections-add-reference!
  [collections : (&mut collections CompilerBackendProgramCollections)]
  [name : i64]
  [use-kind : i64]) : unit
  (compiler-backend-symbol-set-add! (&mut collections.references) name use-kind))

(define (compiler-backend-program-collections-add-string!
  [collections : (&mut collections CompilerBackendProgramCollections)]
  [text : String]) : unit
  (compiler-backend-string-set-add! (&mut collections.strings) text))

(define (compiler-backend-program-collections-add-str-desc!
  [collections : (&mut collections CompilerBackendProgramCollections)]
  [text : String]) : unit
  (unless
    (= (string.string-length (& text)) 0)
    (compiler-backend-string-set-add!
      (&mut collections.strings)
      (string.copy (& text))))
  (compiler-backend-string-set-add! (&mut collections.str-descs) text))

(define (compiler-backend-program-collections-add-float!
  [collections : (&mut collections CompilerBackendProgramCollections)]
  [ty : compiler_ast_types.AstType]
  [bits : u64]) : unit
  (compiler-backend-float-set-add! (&mut collections.floats) ty bits))

(define (compiler-backend-program-collections-add-bytes!
  [collections : (&mut collections CompilerBackendProgramCollections)]
  [text : String]) : unit
  (compiler-backend-string-set-add! (&mut collections.bytes) text))

(define (compiler-backend-program-collections-add-bytes-desc!
  [collections : (&mut collections CompilerBackendProgramCollections)]
  [text : String]) : unit
  (compiler-backend-program-collections-add-bytes!
    collections
    (string.copy (& text)))
  (compiler-backend-string-set-add! (&mut collections.bytes-descs) text))

(define (compiler-backend-string-set-contains?
  [set : (& BackendStringSet)]
  [text : (& str)]) : bool
  (backend_string_i64_map.contains-borrowed? (& set.seen) text))

(define (compiler-backend-program-collections-mark-avx2-i64-lane-id!
  [collections : (&mut collections CompilerBackendProgramCollections)]) : unit
  (set! collections.uses-avx2-i64-lane-id true))

(define (compiler-backend-program-collections-mark-avx512-i64-lane-id!
  [collections : (&mut collections CompilerBackendProgramCollections)]) : unit
  (set! collections.uses-avx512-i64-lane-id true))

(define (compiler-backend-program-collections-mark-tail-mask-table!
  [collections : (&mut collections CompilerBackendProgramCollections)]) : unit
  (set! collections.uses-tail-mask-table true))

(define (compiler-backend-program-collections-mark-f64-neg!
  [collections : (&mut collections CompilerBackendProgramCollections)]) : unit
  (set! collections.uses-f64-neg true))

(define (compiler-backend-program-collections-mark-f32-neg!
  [collections : (&mut collections CompilerBackendProgramCollections)]) : unit
  (set! collections.uses-f32-neg true))

(define (backend-or4 [a : bool] [b : bool] [c : bool] [d : bool]) : bool
  (or a b c d))

(define (backend-or8
  [a : bool]
  [b : bool]
  [c : bool]
  [d : bool]
  [e : bool]
  [f : bool]
  [g : bool]
  [h : bool]) : bool
  (or (backend-or4 a b c d) (backend-or4 e f g h)))

;; Best-available diagnostic for a backend error originating inside `function`.
;;
;; When the lowering provenance side table has a source span for the
;;
;; function, the diagnostic is stamped with that real line/column via
;;
;; `compiler-diagnostic-from-ast-span`; otherwise it falls back to the
;;
;; `path:1:1` location. `function` is the raw IR function name (the key used by
;;
;; the spans table), not the mangled assembly symbol.
(define (compiler-backend-source-span-index-fill
  [values
    : (&mut values (__tl_dyn-array compiler_ir_types.CompilerMaybeSourceSpan))]
  [index : i64]) : unit
  (unless
    (>= index (array-length values))
    (set!
      (array-ref values index)
      (compiler_ir_types.CompilerMaybeSourceSpan.No))
    (compiler-backend-source-span-index-fill values (+ index 1))))

(define (compiler-backend-source-span-index-add
  [entries : (& entries compiler_ir_types.CompilerSourceSpansEntryList)]
  [map : backend_i64_i64_map.Map]
  [values
    : (&mut values (__tl_dyn-array compiler_ir_types.CompilerMaybeSourceSpan))]) : backend_i64_i64_map.Map
  (compiler-backend-source-span-index-add-array
    entries.slots
    (- entries.len 1)
    map
    values))

(define (compiler-backend-source-span-index-add-array
  [slots
    : (& slots (__tl_dyn-array compiler_ir_types.CompilerSourceSpansEntry))]
  [index : i64]
  [map : backend_i64_i64_map.Map]
  [values
    : (&mut values (__tl_dyn-array compiler_ir_types.CompilerMaybeSourceSpan))]) : backend_i64_i64_map.Map
  (let
    [out : backend_i64_i64_map.Map map]
    (if (< index 0)
      out
      (let
        [span-entry : compiler_ir_types.CompilerSourceSpansEntry
          (array-ref slots index)]
        [name : compiler_ir_types.CompilerIrSymbolId span-entry.name]
        [span : compiler_ast_types.AstSourceSpan span-entry.span]
        (if (backend_i64_i64_map.contains?
          (& out)
          (compiler_ir_types.compiler-ir-symbol-id-value name))
          (compiler-backend-source-span-index-add-array
            slots
            (- index 1)
            out
            values)
          (begin
            (backend_i64_i64_map.insert-ref!
              (&mut out)
              (compiler_ir_types.compiler-ir-symbol-id-value name)
              index)
            (set!
              (array-ref values index)
              (compiler_ir_types.CompilerMaybeSourceSpan.Some span))
            (compiler-backend-source-span-index-add-array
              slots
              (- index 1)
              out
              values)))))))

(define (compiler-backend-source-span-index-build-with-backend-state
  [backend-state : CompilerBackendState]
  [spans : (& spans compiler_ir_types.CompilerSourceSpans)]) : CompilerBackendSourceSpanIndex
  (match spans
    [(Spans entries _ _ _)
      (let
        [count : i64 (compiler_ir_types.compiler-source-spans-count spans)]
        [values : (__tl_dyn-array compiler_ir_types.CompilerMaybeSourceSpan)
          (__tl_make-array compiler_ir_types.CompilerMaybeSourceSpan count)]
        [instructions : CompilerBackendInstrSpanIndex
          (compiler-backend-instr-span-index-build spans)]
        (compiler-backend-source-span-index-fill (&mut values) 0)
        (CompilerBackendSourceSpanIndex
          (compiler-backend-source-span-index-add
            entries
            (backend_i64_i64_map.with-capacity (+ (* count 2) 16))
            (&mut values))
          values
          (compiler-backend-debug-file-index-build-with-backend-state
            backend-state
            spans)
          instructions
          backend-state))]))

;; Preserve insertion order, including duplicate keys, while selecting only the
;; current function's instruction locations. Build once in the program arena;
;; pinning, remapping and instruction lookup then visit function-local entries.
(define (compiler-backend-instr-span-index-build
  [spans : (& spans compiler_ir_types.CompilerSourceSpans)]) : CompilerBackendInstrSpanIndex
  (match spans
    [(Spans entries instr-entries _ _)
      (if (= instr-entries.len 0)
        (None)
        (let
          [heads : backend_i64_i64_map.Map
            (backend_i64_i64_map.with-capacity (+ (* entries.len 2) 16))]
          [next : (__tl_dyn-array i64) (__tl_make-array i64 instr-entries.len)]
          [index : i64 instr-entries.len]
          (while (> index 0)
            (-= index 1)
            (let
              [entry : (& spans compiler_ir_types.CompilerSourceSpansInstrEntry)
                (& (array-ref instr-entries.slots index))]
              [name : i64 entry.function.value]
              (set!
                (array-ref next index)
                (match (backend_i64_i64_map.get (& heads) name)
                  [(LookupFound slot) slot]
                  [(LookupMissing) -1]))
              (backend_i64_i64_map.insert-ref! (&mut heads) name index)
              unit))
          (Links heads next)))]))

;; Whether `index` carries per-function instruction span links. `(None)` only
;; occurs when the indexed table had zero instruction entries.
(define (compiler-backend-instr-span-index-linked?
  [index : (& index CompilerBackendSourceSpanIndex)]) : bool
  (match index.instructions
    [(None) false]
    [(Links _ _) true]))

;; First slot in `index.instructions` for `function`, or `-1` if absent.
(define (compiler-backend-function-instr-span-head
  [index : (& index CompilerBackendSourceSpanIndex)]
  [function : i64]) : i64
  (match index.instructions
    [(None) -1]
    [(Links heads _)
      (match (backend_i64_i64_map.get (& heads) function)
        [(LookupFound found) found]
        [(LookupMissing) -1])]))

;; Collect `function`'s indexed instruction locations starting from `head`
;; (as returned by `compiler-backend-function-instr-span-head`), in program
;; order.
(define (compiler-backend-function-instr-spans-from-head
  [spans : (& spans compiler_ir_types.CompilerSourceSpans)]
  [index : (& index CompilerBackendSourceSpanIndex)]
  [head : i64]) : compiler_ir_types.CompilerSourceSpansInstrEntryList
  (match spans
    [(Spans _ instr-entries _ _)
      (match index.instructions
        [(None)
          (compiler_ir_types.compiler-source-spans-instr-entry-list-empty
            instr-entries.debug?)]
        [(Links _ next)
          (let
            [local : compiler_ir_types.CompilerSourceSpansInstrEntryList
              (compiler_ir_types.compiler-source-spans-instr-entry-list-empty
                instr-entries.debug?)]
            [slot : i64 head]
            (while (>= slot 0)
              (set!
                local
                (compiler_ir_types.compiler-source-spans-instr-entry-list-append
                  local
                  (array-ref instr-entries.slots slot)))
              (set! slot (array-ref next slot)))
            (compiler_ir_types.compiler-source-spans-instr-entry-list-index
              local))])]))

;; `name`'s source location through the index: the entry the backward
;; `compiler-source-spans-lookup-location` scan finds, without the scan.
(define (compiler-backend-source-span-index-lookup-location
  [spans : (& spans compiler_ir_types.CompilerSourceSpans)]
  [index : (& index CompilerBackendSourceSpanIndex)]
  [name : compiler_ir_types.CompilerIrSymbolId]) : compiler_ir_types.CompilerMaybeSourceLocation
  (match spans
    [(Spans entries _ _ _)
      (match (backend_i64_i64_map.get
        (& index.entries)
        (compiler_ir_types.compiler-ir-symbol-id-value name))
        [(LookupFound slot)
          (if (and
            (>= slot 0)
            (< slot entries.len)
            (compiler_ir_types.compiler-ir-symbol-id-eq?
              (array-ref entries.slots slot).name
              name))
            (Some
              (compiler_ir_types.CompilerSourceLocation
                (array-ref entries.slots slot).path-id
                (array-ref entries.slots slot).span))
            (compiler_ir_types.compiler-source-spans-lookup-location spans name))]
        [(LookupMissing) (No)])]))

(define (compiler-backend-char-code [c : char]) : i64
  (cast c : i64))

(define (compiler-backend-symbol-char
  [text : (& text str)]
  [idx : i64]
  [c : char]) : String
  (cond
    [(or
        (and (>= c 'A') (<= c 'Z'))
        (and (>= c 'a') (<= c 'z'))
        (and (>= c '0') (<= c '9'))
        (= c '_'))
      (string.substring text idx 1)]
    [(= c '-') "_"]
    [(= c '?') "_question"]
    [(= c '!') "_bang"]
    [(= c '+') "_plus"]
    [(= c '*') "_star"]
    [(= c '/') "_slash"]
    [(= c '=') "_eq"]
    [(= c '<') "_lt"]
    [(= c '>') "_gt"]
    [(= c ':') "_colon"]
    [else
      (str_cat.str-cat
        "_u"
        (compiler-backend-hex-byte (compiler-backend-char-code c)))]))

(define (compiler-backend-symbol-safe-char? [c : char]) : bool
  (or
    (and (>= c 'A') (<= c 'Z'))
    (and (>= c 'a') (<= c 'z'))
    (and (>= c '0') (<= c '9'))
    (= c '_')))

(define (compiler-backend-asm-safe-symbol-flush-run
  [name : (& name str)]
  [start : i64]
  [end : i64]
  [buf : (text_buf_borrowed.TextBufBorrowed name)]) : (text_buf_borrowed.TextBufBorrowed
    name)
  (if (> end start)
    (unsafe
      ;; The symbol scan proves 0 <= start < end <= string-length(name).
      (text_buf_borrowed.append-slice-unchecked
        buf
        (& name)
        start
        (- end start)))
    buf))

(define (compiler-backend-user-symbol-separator? [c : char]) : bool
  (or (= c '/') (= c '\\') (= c ':') (= c '.')))

(define (compiler-backend-user-symbol-tl-extension-at?
  [name : (& name str)]
  [idx : i64]) : bool
  (let
    [n : i64 (string.string-length name)]
    [after : i64 (+ idx 3)]
    (and
      (<= after n)
      (= (string.string-ref name idx) '.')
      (= (string.string-ref name (+ idx 1)) 't')
      (= (string.string-ref name (+ idx 2)) 'l')
      (or
        (= after n)
        (compiler-backend-user-symbol-separator? (string.string-ref name after))))))

(define (compiler-backend-asm-buf-push-byte!
  [buf : (&mut buf CompilerBackendAsmBuf)]
  [byte : i64]) : unit
  (let
    [off : i64 buf.len]
    (compiler-backend-asm-buf-reserve! buf (+ off 1))
    (unsafe
      (ptr-write! (ptr-offset buf.data off) (cast byte : u8)))
    (set! buf.len (+ off 1))))

;; Stream the assembly-safe spelling of `name` after the `_tl_` prefix: `.tl`
;; extensions drop, a separator run becomes one `_` before the next emitted
;; byte (never a leading one), safe bytes copy through, and every other byte
;; takes its `compiler-backend-symbol-char` spelling.
(define (compiler-backend-user-symbol-uncached [name : String]) : String
  (if (string.eq name "main")
    "main"
    (let
      [n : i64 (string.string-length name)]
      [data : (Ptr u8)
        (unsafe
          (string-data (& name)))]
      [buf : CompilerBackendAsmBuf
        (compiler-backend-asm-buf-with-capacity (+ n 8))]
      [i : i64 0]
      [pending-separator : bool false]
      (compiler-backend-asm-append (&mut buf) "_tl_")
      (while (< i n)
        (let
          [code : i64 (compiler-backend-peephole-byte-at data i)]
          [c : char (cast code : char)]
          (cond
            [(and
                (= code 46)
                (compiler-backend-user-symbol-tl-extension-at? name i))
              (+= i 3)]
            [(compiler-backend-user-symbol-separator? c)
              (when (> buf.len 4) (set! pending-separator true))
              (+= i 1)]
            [else
              (when
                pending-separator
                (compiler-backend-asm-buf-push-byte! (&mut buf) 95)
                (set! pending-separator false))
              (if (compiler-backend-symbol-safe-char? c)
                (compiler-backend-asm-buf-push-byte! (&mut buf) code)
                (compiler-backend-asm-append
                  (&mut buf)
                  (compiler-backend-symbol-char name i c)))
              (+= i 1)])))
      (compiler-backend-asm-buf-finish (& buf)))))

(define (compiler-backend-f64-type? [ty : (& ty compiler_ast_types.AstType)]) : bool
  (match ty
    [(F64) true]
    [_ false]))

(define (compiler-backend-hex-digit [n : i64]) : String
  (cond
    [(= n 0) "0"]
    [(= n 1) "1"]
    [(= n 2) "2"]
    [(= n 3) "3"]
    [(= n 4) "4"]
    [(= n 5) "5"]
    [(= n 6) "6"]
    [(= n 7) "7"]
    [(= n 8) "8"]
    [(= n 9) "9"]
    [(= n 10) "a"]
    [(= n 11) "b"]
    [(= n 12) "c"]
    [(= n 13) "d"]
    [(= n 14) "e"]
    [else "f"]))

(define (compiler-backend-hex-byte [n : i64]) : String
  (str_cat.str-cat
    (compiler-backend-hex-digit (/ n 16))
    (compiler-backend-hex-digit (% n 16))))

(define (compiler-backend-peephole-byte-at [data : (Ptr u8)] [index : i64]) : i64
  (cast
    (unsafe
      (ptr-read (ptr-offset data index)))
    : i64))