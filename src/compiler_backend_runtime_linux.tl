;; compiler_backend_runtime_linux.tl - Linux backend runtime leaf emitter.
(import compiler_backend_runtime_common as runtime_common)
(import compiler_x64_mir_object as mir_obj)

;; `tl_thread_init` maps a zeroed TLS block for the freestanding Linux entry
;; and each clone worker, then stores the null arena itself. Only a TLS block
;; that a CRT or the dynamic loader builds copies the `.tdata` initial value,
;; so a freestanding image keeps the arena word in `.tbss`. It then has no
;; `.tdata` and no RELRO page to pad for it.
;; `stdlib.thread` sizes a worker's block from `tl_thread_local_word`: the arena
;; slot is the word before it, and nothing the runtime uses lies lower.
;; The runtime MEMBER of a stdlib archive also serves C programs, where no TypeLisp
;; code starts a thread. Its slot therefore starts at a null arena that is complete
;; and read-only. A TypeLisp executable's own cells override these weak ones, which
;; have sections of their own so that the linker can drop them.
(define (compiler-backend-runtime-emit-arena-data!
  [sink : mir_obj.MirDataSinkHandle]
  [features : (& features runtime_common.CompilerBackendRuntimeFeatures)]
  [freestanding : bool]
  [member? : bool]) : unit
  (let
    [start : i64 (mir_obj.mir-data-sink-begin-unit sink)]
    [cell!
      (lambda ([name : (& str)]) : unit
        (if member?
          (begin
            (mir_obj.mir-data-sink-push-weak! sink name)
            (mir_obj.mir-data-sink-push-label! sink name))
          (runtime_common.compiler-backend-runtime-global-label! sink name)))]
    (mir_obj.mir-data-sink-push-align! sink 8)
    (cell! "tl_current_arena")
    (cond
      [member?
        (mir_obj.mir-data-sink-push-word-symbol! sink "__tl_null_arena" 0 8)]
      [freestanding (mir_obj.mir-data-sink-push-zero! sink 8)]
      [else
        (mir_obj.mir-data-sink-push-word-symbol! sink ".L_tl_null_arena" 0 8)])
    (cell! "tl_thread_local_word")
    (mir_obj.mir-data-sink-push-zero! sink 8)
    (when
      (and features.backtrace (not member?))
      (for [name (array "tl_backtrace_stack_low" "tl_backtrace_stack_high")]
        (cell! name)
        (mir_obj.mir-data-sink-push-zero! sink 8)))
    (when
      (and features.profile (not member?))
      (for [name
        (array
          "tl_profile_alloc_total_bytes"
          "tl_profile_alloc_live_bytes"
          "tl_profile_alloc_peak_bytes")]
        (cell! name)
        (mir_obj.mir-data-sink-push-zero! sink 8)))
    (runtime_common.compiler-backend-runtime-end-data!
      sink
      (Named
        (cond
          [member? ".tdata.tl_current_arena"]
          [freestanding ".tbss"]
          [else ".tdata"])
        (if (and freestanding (not member?))
          8
          1)
        1027
        "")
      start)
    (if member?
      (let
        [null : i64 (mir_obj.mir-data-sink-begin-unit sink)]
        (mir_obj.mir-data-sink-push-align! sink 8)
        (cell! "__tl_null_arena")
        (runtime_common.compiler-backend-runtime-null-arena-words!
          sink
          "__tl_null_arena")
        (runtime_common.compiler-backend-runtime-end-data!
          sink
          (Named ".data.rel.ro.tl_null_arena" 1 3 "")
          null))
      (runtime_common.compiler-backend-runtime-emit-null-arena!
        sink
        (and freestanding (not features.arena-debug))
        (not freestanding)))
    (runtime_common.compiler-backend-runtime-emit-poison-data! sink features)))

(define (compiler-backend-runtime-emit-data!
  [sink : mir_obj.MirDataSinkHandle]
  [features : (& features runtime_common.CompilerBackendRuntimeFeatures)]
  [freestanding : bool]
  [member? : bool]) : unit
  (compiler-backend-runtime-emit-arena-data! sink features freestanding member?)
  (runtime_common.compiler-backend-runtime-emit-common-data!
    sink
    features
    member?))
