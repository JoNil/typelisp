;; compiler_x64_mir_ipra.tl - The registers each function changes, recorded as
;; it is emitted and looked up by its callers.
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as backend_string_i64_map)

(defstruct MirIpraClobberAcc
  (gp i64)
  (xmm i64)
  (fail-closed? bool))

(defstruct MirIpraContext
  (scc-gp (MutPtr i64))
  (scc-xmm (MutPtr i64))
  (scc-fail (MutPtr bool))
  (fn-seen (MutPtr bool))
  (sym-to-fn (MutPtr backend_string_i64_map.Map))
  (scc-id (MutPtr i64))
  (emitted-known (MutPtr bool))
  (emitted-gp (MutPtr i64))
  (emitted-xmm (MutPtr i64)))

(define (mir-ipra-context-new
  [scc-gp : (MutPtr i64)]
  [scc-xmm : (MutPtr i64)]
  [scc-fail : (MutPtr bool)]
  [fn-seen : (MutPtr bool)]
  [syms : (MutPtr backend_string_i64_map.Map)]
  [scc-id : (MutPtr i64)]
  [known : (MutPtr bool)]
  [gp : (MutPtr i64)]
  [xmm : (MutPtr i64)]) : i64
  (let
    [cell : (__tl_dyn-array MirIpraContext)
      (__tl_make-array
        (MirIpraContext
          scc-gp
          scc-xmm
          scc-fail
          fn-seen
          syms
          scc-id
          known
          gp
          xmm))]
    (cast
      (unsafe
        (ptr->int (ptr-cast (__tl_array-data cell) : (Ptr MirIpraContext))))
      : i64)))

;; Record the exact clobber summary of a typed MIR function so bottom-up callers receive exact register clobber masks.
(define (mir-ipra-record-function-summary!
  [ctx-addr : i64]
  [fidx : i64]
  [scc : i64]
  [clobber-gp : i64]
  [clobber-xmm : i64]
  [fail-closed? : bool]) : unit
  (when
    (and (!= ctx-addr 0) (>= fidx 0) (>= scc 0))
    (unsafe
      (let
        [ctx : (Ptr MirIpraContext)
          (int->ptr (cast ctx-addr : u64) : (Ptr MirIpraContext))]
        (ptr-write! (ptr-offset (deref ctx).fn-seen fidx) true)
        (ptr-write!
          (ptr-offset (deref ctx).scc-gp scc)
          (bit-or (ptr-read (ptr-offset (deref ctx).scc-gp scc)) clobber-gp))
        (ptr-write!
          (ptr-offset (deref ctx).scc-xmm scc)
          (bit-or (ptr-read (ptr-offset (deref ctx).scc-xmm scc)) clobber-xmm))
        (when
          fail-closed?
          (ptr-write! (ptr-offset (deref ctx).scc-fail scc) true))))))

;; Look up a direct callee symbol's clobber mask. Returns -1 to fail closed, 0 for a same-SCC callee, or
;; bit-or(gp & 0xffff, (xmm & 0xffff) << 16).
(define (mir-ipra-lookup-callee-clobber
  [ctx-addr : i64]
  [sym : (& str)]
  [current-scc : i64]) : i64
  (when (= ctx-addr 0) (return -1))
  (unsafe
    (let
      [ctx : (Ptr MirIpraContext)
        (int->ptr (cast ctx-addr : u64) : (Ptr MirIpraContext))]
      [syms : backend_string_i64_map.Map (ptr-read (deref ctx).sym-to-fn)]
      (match (backend_string_i64_map.get-borrowed (& syms) sym)
        [(LookupFound ci)
          (cond
            [(and
                (>= current-scc 0)
                (= (ptr-read (ptr-offset (deref ctx).scc-id ci)) current-scc))
              0]
            [(ptr-read (ptr-offset (deref ctx).emitted-known ci))
              (bit-or
                (bit-and
                  (ptr-read (ptr-offset (deref ctx).emitted-gp ci))
                  65535)
                (shl
                  (bit-and
                    (ptr-read (ptr-offset (deref ctx).emitted-xmm ci))
                    65535)
                  16))]
            [else -1])]
        [(LookupMissing) -1]))))