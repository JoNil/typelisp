;; compiler_x64_mir_helpers.tl - The runtime functions that neither allocate nor
;; know arenas: the memory helpers, the calls into a compile-time image and the
;; readers of the profile counters, as typed MIR for both targets.
(import compiler_abi as abi)
(import compiler_backend_runtime_common as runtime_common)
(import compiler_str_cat as str_cat)
(import compiler_x64_encode_vector_forms as vf)
(import compiler_x64_mir_leaf as leaf)
(import compiler_x64_mir_object as mo)
(import stdlib.iterator)
(import stdlib.string)

(define rax : i64
  abi.compiler-reg-id-rax)
(define rcx : i64
  abi.compiler-reg-id-rcx)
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
(define r9 : i64
  abi.compiler-reg-id-r9)
(define r10 : i64
  abi.compiler-reg-id-r10)
(define r11 : i64
  abi.compiler-reg-id-r11)
(define r15 : i64
  abi.compiler-reg-id-r15)
(define no-reg : i64
  mo.mir-no-reg)

;; Condition codes.
(define below : i64
  2)
(define above-equal : i64
  3)
(define equal : i64
  4)
(define not-equal : i64
  5)
(define below-equal : i64
  6)
(define above : i64
  7)
(define less : i64
  12)
(define less-equal : i64
  14)
(define greater : i64
  15)

;; Where the functions go. A `host?` runtime is the Windows archive's: a C program
;; calls it, its current arena is in %r15, and each frame has unwind data.
(defstruct HelperTarget
  (windows? bool)
  (host? bool)
  (shared-object? bool)
  (sectioned? bool))

;; The register of integer argument `i`, below 4.
(define (argument [target : (& HelperTarget)] [i : i64]) : i64
  (abi.compiler-abi-gp-arg-register-id
    (if target.windows?
      (Windows)
      (Linux))
    (Platform)
    i))

(define (new-function) : mo.MirFnBuilder
  (let
    [b (mo.mir-fn-builder-with-capacity 32)]
    (mo.mir-fn-builder-begin-block! (&mut b))
    b))

;; Start a block that `jump!` reaches by `name`.
(define (label! [b : (&mut mo.MirFnBuilder)] [name : (& str)]) : unit
  (mo.mir-fn-builder-begin-block! b)
  (leaf.br!
    b
    mo.mir-op-blk-label
    0
    (bit-or
      (shl (mo.mir-fn-builder-intern-sym! b name) 20)
      (- b.block-starts.len 1))))

;; Until `commit!` a jump has the name of its target.
(define (jump! [b : (&mut mo.MirFnBuilder)] [cc : i64] [name : (& str)]) : unit
  (leaf.br! b mo.mir-op-jcc cc (mo.mir-fn-builder-intern-sym! b name))
  (mo.mir-fn-builder-begin-block! b))

(define (jump-always! [b : (&mut mo.MirFnBuilder)] [name : (& str)]) : unit
  (leaf.br! b mo.mir-op-jmp 0 (mo.mir-fn-builder-intern-sym! b name))
  (mo.mir-fn-builder-begin-block! b))

;; The block whose label has the name `name`, an index in `b.syms`, which holds one
;; entry per use.
(define (block-named [b : (& mo.MirFnBuilder)] [name : i64]) : i64
  (for [i (iterator.range 0 b.instrs.len)]
    (let
      [ins : mo.MirInstr (array-ref b.instrs.slots i)]
      (when
        (and
          (= (cast ins.op : i64) mo.mir-op-blk-label)
          (string.eq
            (& (array-ref b.syms.slots (shr ins.imm 20)))
            (& (array-ref b.syms.slots name))))
        (return (bit-and ins.imm 0xfffff)))))
  -1)

(define (commit!
  [sink : mo.MirDataSinkHandle]
  [symbol : (& str)]
  [target : (& HelperTarget)]
  [b : (&mut mo.MirFnBuilder)]) : unit
  (for [i (iterator.range 0 b.instrs.len)]
    (let
      [op : i64 (cast (array-ref b.instrs.slots i).op : i64)]
      (when
        (or (= op mo.mir-op-jcc) (= op mo.mir-op-jmp))
        (set!
          (array-ref b.instrs.slots i).imm
          (block-named (& (deref b)) (array-ref b.instrs.slots i).imm)))))
  (commit-blocks! sink symbol target.sectioned? b))

;; Commit a function whose jumps have block indices.
(define (commit-blocks!
  [sink : mo.MirDataSinkHandle]
  [symbol : (& str)]
  [sectioned? : bool]
  [b : (&mut mo.MirFnBuilder)]) : unit
  (set! b.keep-shape? true)
  (mo.mir-fn-builder-commit! sink symbol sectioned? false 1 (& (deref b))))

;; An instruction whose operand is the symbol `name`.
(define (symbol!
  [b : (&mut mo.MirFnBuilder)]
  [op : i64]
  [width : i64]
  [dst : i64]
  [name : (& str)]) : unit
  (leaf.mov! b op width dst 0 0 (mo.mir-fn-builder-intern-sym! b name)))

(define (ret! [b : (&mut mo.MirFnBuilder)]) : unit
  (leaf.br! b mo.mir-op-ret 0 0))

(define (add! [b : (&mut mo.MirFnBuilder)] [reg : i64] [value : i64]) : unit
  (leaf.alu! b mo.mir-op-alu-ri 8 mo.mir-alu-add reg 0 value))

(define (sub! [b : (&mut mo.MirFnBuilder)] [reg : i64] [value : i64]) : unit
  (leaf.alu! b mo.mir-op-alu-ri 8 mo.mir-alu-sub reg 0 value))

(define (add-reg! [b : (&mut mo.MirFnBuilder)] [reg : i64] [other : i64]) : unit
  (leaf.alu! b mo.mir-op-alu-rr 8 mo.mir-alu-add reg other 0))

(define (clear! [b : (&mut mo.MirFnBuilder)] [width : i64] [reg : i64]) : unit
  (leaf.alu! b mo.mir-op-alu-rr width mo.mir-alu-xor reg reg 0))

(define (compare! [b : (&mut mo.MirFnBuilder)] [reg : i64] [value : i64]) : unit
  (leaf.cmp! b mo.mir-op-cmp-ri 8 reg 0 value))

(define (test! [b : (&mut mo.MirFnBuilder)] [width : i64] [reg : i64]) : unit
  (leaf.cmp! b mo.mir-op-test-rr width reg reg 0))

;; Jump to `name` where `reg` has the relation `cc` to `value`.
(define (jump-if!
  [b : (&mut mo.MirFnBuilder)]
  [reg : i64]
  [cc : i64]
  [value : i64]
  [name : (& str)]) : unit
  (compare! b reg value)
  (jump! b cc name))

(define (jump-if-regs!
  [b : (&mut mo.MirFnBuilder)]
  [reg : i64]
  [cc : i64]
  [other : i64]
  [name : (& str)]) : unit
  (leaf.cmp! b mo.mir-op-cmp-rr 8 reg other 0)
  (jump! b cc name))

;; `mir-op-test-mi` has its index, here none, in `dst`.
(define (test-mem!
  [b : (&mut mo.MirFnBuilder)]
  [width : i64]
  [base : i64]
  [disp : i64]
  [bits : i64]) : unit
  (leaf.mem!
    b
    mo.mir-op-test-mi
    width
    no-reg
    base
    0
    0
    1
    (mo.mir-pack-disp-imm disp bits)))

;; The operand `disp(base,index)`; `index` may be absent. `width` 16 is a vector
;; register's.
(define (load!
  [b : (&mut mo.MirFnBuilder)]
  [width : i64]
  [dst : i64]
  [base : i64]
  [index : i64]
  [disp : i64]) : unit
  (leaf.mem!
    b
    (if (= width 16)
      mo.mir-op-load-xmm
      mo.mir-op-load)
    width
    dst
    base
    index
    0
    0
    disp))

(define (store!
  [b : (&mut mo.MirFnBuilder)]
  [width : i64]
  [src : i64]
  [base : i64]
  [index : i64]
  [disp : i64]) : unit
  (leaf.mem!
    b
    (if (= width 16)
      mo.mir-op-store-xmm
      mo.mir-op-store-r)
    width
    index
    base
    src
    0
    0
    disp))

(define (lea!
  [b : (&mut mo.MirFnBuilder)]
  [dst : i64]
  [base : i64]
  [index : i64]
  [scale : i64]
  [disp : i64]) : unit
  (leaf.mem! b mo.mir-op-lea-idx 8 dst base index scale 0 disp))

;; Copy `chunks` vectors at offset `index`, all loads before the first store.
(define (copy-vectors!
  [b : (&mut mo.MirFnBuilder)]
  [chunks : i64]
  [index : i64]) : unit
  (for [i (iterator.range 0 chunks)]
    (load! b 16 i rsi index (* 16 i)))
  (for [i (iterator.range 0 chunks)]
    (store! b 16 i rdi index (* 16 i))))

(define (string! [b : (&mut mo.MirFnBuilder)] [width : i64] [cc : i64]) : unit
  (mo.mir-fn-builder-push-instr! b mo.mir-op-rep-stosq width cc 0 0 0 0 0 0))

;; %rdi and %rsi are callee-saved on Win64. A helper that calls nothing keeps them
;; in volatile registers; a host's has a frame, whose range `begin-frame!` opens
;; in a block of its own. `end-frame!` returns, and without a frame places the label
;; `done`, unless it is empty, on the return.
(define (begin-frame!
  [b : (&mut mo.MirFnBuilder)]
  [host? : bool]
  [dst : i64]
  [src : i64]
  [count : i64]) : unit
  (if host?
    (begin
      (mo.mir-fn-builder-begin-block! b)
      (leaf.push-reg! b rdi)
      (leaf.push-reg! b rsi)
      (sub! b rsp 8)
      (mo.mir-fn-builder-set-seh! b 2 8 b.instrs.len))
    (begin
      (leaf.rr! b rax rdi)
      (leaf.rr! b r10 rsi)))
  (leaf.rr! b rdi dst)
  (leaf.rr! b rsi src)
  (leaf.rr! b rcx count))

(define (end-frame!
  [b : (&mut mo.MirFnBuilder)]
  [host? : bool]
  [done : (& str)]) : unit
  (if host?
    (begin
      (add! b rsp 8)
      (leaf.pop-reg! b rsi)
      (leaf.pop-reg! b rdi))
    (begin
      (leaf.rr! b rdi rax)
      (leaf.rr! b rsi r10)
      (when (> (string.string-length done) 0) (label! b done))))
  (ret! b))

;; Return at once unless `count` is positive: the string instructions take it as
;; unsigned. The return is at `done`, which `return-empty!` places, or for a host
;; ahead of the frame.
(define (leave-if-empty!
  [b : (&mut mo.MirFnBuilder)]
  [host? : bool]
  [count : i64]
  [done : (& str)]) : unit
  (test! b 8 count)
  (if host?
    (let
      [body : String (str_cat.str-cat (string.copy done) "_not")]
      (jump! b greater (& body))
      (ret! b)
      (label! b (& body)))
    (jump! b less-equal done)))

(define (return-empty!
  [b : (&mut mo.MirFnBuilder)]
  [host? : bool]
  [done : (& str)]) : unit
  (unless host? (label! b done) (ret! b)))

;; `tl_memcpy` is memmove: it copies BACKWARD when the destination overlaps and
;; sits above the source. `tl_memcpy_fresh`, a second entry of the same body, is
;; for ranges that are known to be disjoint. The 1-byte shortcut avoids dispatch
;; overhead for text-buffer appends. Counts up to 64 bytes go to size classes that
;; load their entire source before the first store, which preserves memmove
;; semantics; zero touches neither pointer.
(define (small-copy!
  [b : (&mut mo.MirFnBuilder)]
  [width : i64]
  [dst : i64]
  [src : i64]
  [count : i64]
  [low : i64]
  [high : i64]) : unit
  (load! b width low src no-reg 0)
  (load! b width high src count (- 0 width))
  (store! b width low dst no-reg 0)
  (store! b width high dst count (- 0 width))
  (ret! b))

(define (one-byte-copy! [b : (&mut mo.MirFnBuilder)] [dst : i64] [src : i64]) : unit
  (label! b ".Ltl_memcpy_one")
  (load! b 1 rax src no-reg 0)
  (store! b 1 rax dst no-reg 0)
  (label! b ".Ltl_memcpy_small_done")
  (ret! b))

;; 8 to 64 bytes, and the two sizes below on the way: each class ends in a return.
(define (small-classes!
  [b : (&mut mo.MirFnBuilder)]
  [dst : i64]
  [src : i64]
  [count : i64]
  [high : i64]) : unit
  (label! b ".Ltl_memcpy_small_8")
  (small-copy! b 4 dst src count rax high)
  (label! b ".Ltl_memcpy_small_16")
  (small-copy! b 8 dst src count rax high)
  (label! b ".Ltl_memcpy_small_32")
  (small-copy! b 16 dst src count 0 1)
  (label! b ".Ltl_memcpy_above_16")
  (jump-if! b count below-equal 32 ".Ltl_memcpy_small_32")
  (for [i (iterator.range 0 4)]
    (load!
      b
      16
      i
      src
      (if (< i 2)
        no-reg
        count)
      (if (< i 2)
        (* 16 i)
        (- (* 16 i) 64))))
  (for [i (iterator.range 0 4)]
    (store!
      b
      16
      i
      dst
      (if (< i 2)
        no-reg
        count)
      (if (< i 2)
        (* 16 i)
        (- (* 16 i) 64))))
  (ret! b))

;; Above 64 bytes a forward copy is `rep movsq`, one instruction for 8 bytes, and
;; a tail of 8 bytes read before it starts: where the destination is less than 8
;; bytes below the source, the copy overwrites those.
(define (bulk-forward! [b : (&mut mo.MirFnBuilder)]) : unit
  (load! b 8 r8 rsi rdx -8)
  (lea! b r9 rdi rdx 0 -8)
  (leaf.alu! b mo.mir-op-shift-imm 8 mo.mir-shift-shr rcx 0 3)
  (string! b 8 mo.mir-rep-movs)
  (store! b 8 r8 r9 no-reg 0)
  (ret! b))

(define (linux-memcpy! [b : (&mut mo.MirFnBuilder)]) : unit
  (let
    [size-dispatch!
      (lambda ([b : (&mut mo.MirFnBuilder)]) : unit
        (begin
          (jump-if! b rdx equal 1 ".Ltl_memcpy_one")
          (leaf.rr! b rcx rdx)
          (jump-if! b rcx below-equal 64 ".Ltl_memcpy_small")))]
    (size-dispatch! b)
    (leaf.rr! b rax rdi)
    (leaf.alu! b mo.mir-op-alu-rr 8 mo.mir-alu-sub rax rsi 0)
    (jump-if-regs! b rax below rcx ".Ltl_memcpy_overlap")
    (label! b ".Ltl_memcpy_fwd_bulk")
    (bulk-forward! b)
    (label! b ".Ltl_memcpy_overlap")
    (test! b 8 rax)
    (jump! b equal ".Ltl_memcpy_small_done")
    (lea! b rdi rdi rcx 0 -1)
    (lea! b rsi rsi rcx 0 -1)
    (string! b 1 mo.mir-rep-movs-down)
    (ret! b)
    (label! b ".Ltl_memcpy_small")
    (jump-if! b rcx above 16 ".Ltl_memcpy_above_16")
    (jump-if! b rcx above-equal 8 ".Ltl_memcpy_small_16")
    (jump-if! b rcx above-equal 4 ".Ltl_memcpy_small_8")
    (jump-if! b rcx above-equal 2 ".Ltl_memcpy_small_4")
    (test! b 8 rcx)
    (jump! b equal ".Ltl_memcpy_small_done")
    (one-byte-copy! b rdi rsi)
    (label! b ".Ltl_memcpy_small_4")
    (small-copy! b 2 rdi rsi rcx rax rdx)
    (small-classes! b rdi rsi rcx rdx)
    (second-entry! b "tl_memcpy_fresh")
    (size-dispatch! b)
    (jump-always! b ".Ltl_memcpy_fwd_bulk")))

(define (second-entry! [b : (&mut mo.MirFnBuilder)] [name : (& str)]) : unit
  (mo.mir-fn-builder-begin-block! b)
  (symbol! b mo.mir-op-label 0 0 name))

;; Below `size` bytes go to `next`, else copy one block: forward from the two
;; pointers, or the last one of the %rcx bytes that are left.
(define (copy-block!
  [b : (&mut mo.MirFnBuilder)]
  [size : i64]
  [backward? : bool]
  [next : (& str)]) : unit
  (jump-if! b rcx below size next)
  (if backward?
    (begin
      (sub! b rcx size)
      (copy-vectors! b (/ size 16) rcx))
    (begin
      (copy-vectors! b (/ size 16) no-reg)
      (add! b rsi size)
      (add! b rdi size)
      (sub! b rcx size))))

;; The forward copy of Win64: blocks of 64, 32 and 16 bytes, then the rest.
(define (windows-forward! [b : (&mut mo.MirFnBuilder)] [host? : bool]) : unit
  (label! b ".Ltl_memcpy_fwd_64")
  (copy-block! b 64 false ".Ltl_memcpy_fwd_32")
  (jump-always! b ".Ltl_memcpy_fwd_64")
  (label! b ".Ltl_memcpy_fwd_32")
  (copy-block! b 32 false ".Ltl_memcpy_fwd_16")
  (label! b ".Ltl_memcpy_fwd_16")
  (copy-block! b 16 false ".Ltl_memcpy_fwd_tail")
  (label! b ".Ltl_memcpy_fwd_tail")
  (string! b 1 mo.mir-rep-movs)
  (end-frame! b host? ""))

(define (windows-memcpy! [b : (&mut mo.MirFnBuilder)] [host? : bool]) : unit
  (let
    [small!
      (lambda ([b : (&mut mo.MirFnBuilder)]) : unit
        (begin
          (label! b ".Ltl_memcpy_small")
          (jump-if! b r8 equal 1 ".Ltl_memcpy_one")
          (jump-if! b r8 above 16 ".Ltl_memcpy_above_16")
          (jump-if! b r8 above-equal 8 ".Ltl_memcpy_small_16")
          (jump-if! b r8 above-equal 4 ".Ltl_memcpy_small_8")
          (jump-if! b r8 below 2 ".Ltl_memcpy_small_done")
          (small-copy! b 2 rcx rdx r8 rax r9)
          (one-byte-copy! b rcx rdx)
          (small-classes! b rcx rdx r8 r9)))]
    ;; The unwind range of a host's frame runs to the end of the function, so what
    ;; has no frame comes first, and both entries share it.
    (when host? (second-entry! b "tl_memcpy_fresh"))
    (compare! b r8 64)
    (if host?
      (begin
        (jump! b above ".Ltl_memcpy_setup")
        (small! b))
      (jump! b below-equal ".Ltl_memcpy_small"))
    (label! b ".Ltl_memcpy_setup")
    (begin-frame! b host? rcx rdx r8)
    (jump-if-regs! b rdi below-equal rsi ".Ltl_memcpy_fwd_64")
    (leaf.rr! b r9 rsi)
    (add-reg! b r9 rcx)
    (jump-if-regs! b rdi above-equal r9 ".Ltl_memcpy_fwd_64")
    (label! b ".Ltl_memcpy_bwd_64")
    (copy-block! b 64 true ".Ltl_memcpy_bwd_32")
    (jump-always! b ".Ltl_memcpy_bwd_64")
    (label! b ".Ltl_memcpy_bwd_32")
    (copy-block! b 32 true ".Ltl_memcpy_bwd_16")
    (label! b ".Ltl_memcpy_bwd_16")
    (copy-block! b 16 true ".Ltl_memcpy_bwd_tail")
    (label! b ".Ltl_memcpy_bwd_tail")
    (test! b 8 rcx)
    (jump! b equal ".Ltl_memcpy_done")
    (lea! b rdi rdi rcx 0 -1)
    (lea! b rsi rsi rcx 0 -1)
    (string! b 1 mo.mir-rep-movs-down)
    (label! b ".Ltl_memcpy_done")
    (end-frame! b host? "")
    (windows-forward! b host?)
    (unless
      host?
      (small! b)
      (second-entry! b "tl_memcpy_fresh")
      (jump-if! b r8 below-equal 64 ".Ltl_memcpy_small")
      (begin-frame! b false rcx rdx r8)
      (jump-always! b ".Ltl_memcpy_fwd_64"))))

;; `tl_mem_copy_fwd` and `tl_mem_copy8_fwd` are deliberately NOT memmove. Each is
;; the exact machine equivalent of the source-level forward loop
;; `for (i = 0; i < n; i += 1) dst[i] = src[i]`, over bytes or over 8-byte
;; elements, for EVERY argument triple, which is what licenses the copy_call
;; rewrite (compiler_optimize.tl) to replace such a loop with a call without
;; proving the ranges disjoint. The count is in elements. The three cases:
;;   * `dst <= src`: every read precedes the only write that could clobber it, and
;;     within a wide chunk all reads precede all writes, so a wide forward copy is
;;     byte for byte the loop's result.
;;   * `dst >= src + n`: the ranges are disjoint; likewise exact.
;;   * `src < dst < src + n`: the loop PROPAGATES (it reads again what it just
;;     wrote), which neither a wide copy nor memmove reproduces. `rep movsb` is
;;     forward and byte-granular, so for bytes it is that propagation exactly.
;;     8-byte elements move whole, which a copy by bytes does not reproduce unless
;;     `dst - src` is a multiple of eight, and the architecture does not promise it
;;     of `rep movsq` on overlapping ranges: a loop does it.
(define (commit-copy-fwd!
  [sink : mo.MirDataSinkHandle]
  [target : (& HelperTarget)]) : unit
  (let
    [b (new-function)]
    [done ".Ltl_mem_copy_fwd_done"]
    (if target.windows?
      (begin
        (leave-if-empty! (&mut b) target.host? r8 done)
        (jump-if-regs! (&mut b) rcx below-equal rdx ".Ltl_mem_copy_fwd_wide")
        (lea! (&mut b) rax rdx r8 0 0)
        (jump-if-regs! (&mut b) rcx below rax ".Ltl_mem_copy_fwd_bytes")
        ;; `tl_memcpy_fresh` copies forward, or a host's as memmove.
        (label! (&mut b) ".Ltl_mem_copy_fwd_wide")
        (symbol! (&mut b) mo.mir-op-jmp-sym 0 0 "tl_memcpy_fresh")
        (label! (&mut b) ".Ltl_mem_copy_fwd_bytes")
        (begin-frame! (&mut b) target.host? rcx rdx r8)
        (string! (&mut b) 1 mo.mir-rep-movs)
        (end-frame! (&mut b) target.host? done))
      (begin
        (leave-if-empty! (&mut b) false rdx done)
        (leaf.rr! (&mut b) rcx rdx)
        (jump-if-regs! (&mut b) rdi below-equal rsi ".Ltl_mem_copy_fwd_wide")
        (leaf.rr! (&mut b) rax rsi)
        (add-reg! (&mut b) rax rdx)
        (jump-if-regs! (&mut b) rdi above-equal rax ".Ltl_mem_copy_fwd_wide")
        (label! (&mut b) ".Ltl_mem_copy_fwd_bytes")
        (string! (&mut b) 1 mo.mir-rep-movs)
        (return-empty! (&mut b) false done)
        (label! (&mut b) ".Ltl_mem_copy_fwd_wide")
        (jump-if! (&mut b) rcx below 8 ".Ltl_mem_copy_fwd_bytes")
        (bulk-forward! (&mut b))))
    (commit! sink "tl_mem_copy_fwd" target (&mut b))))

(define (commit-copy8-fwd!
  [sink : mo.MirDataSinkHandle]
  [target : (& HelperTarget)]) : unit
  (let
    [b (new-function)]
    [done ".Ltl_mem_copy8_fwd_done"]
    [count : i64 (argument target 2)]
    [end : i64
      (if target.windows?
        rdx
        rax)]
    [word : i64
      (if target.windows?
        r9
        rax)]
    (leave-if-empty! (&mut b) target.host? count done)
    (if target.windows?
      (begin-frame! (&mut b) target.host? rcx rdx r8)
      (leaf.rr! (&mut b) rcx rdx))
    (jump-if-regs! (&mut b) rdi below-equal rsi ".Ltl_mem_copy8_fwd_wide")
    (lea! (&mut b) end rsi count 3 0)
    (jump-if-regs! (&mut b) rdi above-equal end ".Ltl_mem_copy8_fwd_wide")
    (label! (&mut b) ".Ltl_mem_copy8_fwd_loop")
    (load! (&mut b) 8 word rsi no-reg 0)
    (store! (&mut b) 8 word rdi no-reg 0)
    (add! (&mut b) rsi 8)
    (add! (&mut b) rdi 8)
    (sub! (&mut b) rcx 1)
    (jump! (&mut b) not-equal ".Ltl_mem_copy8_fwd_loop")
    (if target.windows?
      (jump-always! (&mut b) ".Ltl_mem_copy8_fwd_restore")
      (ret! (&mut b)))
    (label! (&mut b) ".Ltl_mem_copy8_fwd_wide")
    (string! (&mut b) 8 mo.mir-rep-movs)
    (if target.windows?
      (begin
        (label! (&mut b) ".Ltl_mem_copy8_fwd_restore")
        (end-frame! (&mut b) target.host? done))
      (return-empty! (&mut b) false done))
    (commit! sink "tl_mem_copy8_fwd" target (&mut b))))

;; `tl_memchr(data, count, byte)` is the index of the first match or -1. SSE2 and
;; these scratch registers are volatile on both ABIs. Every vector load has at
;; least 16 bytes remaining; the byte tail reads only the caller's range, including
;; at a page boundary. `pmovmskb` orders bits by byte address, so `bsf` selects the
;; first match even for NUL and high-bit bytes.
(define (commit-memchr!
  [sink : mo.MirDataSinkHandle]
  [target : (& HelperTarget)]) : unit
  (let
    [b (new-function)]
    [data : i64 (argument target 0)]
    [count : i64 (argument target 1)]
    [byte : i64 (argument target 2)]
    (test! (&mut b) 8 count)
    (jump! (&mut b) less-equal ".Ltl_memchr_not_found")
    (clear! (&mut b) 8 rax)
    (jump-if! (&mut b) count less 16 ".Ltl_memchr_loop")
    (leaf.mov! (&mut b) mo.mir-op-mov-zx 1 r9 byte 0 0)
    (leaf.fp-ins! (&mut b) 4 mo.mir-fp-g2x 0 r9 0 0 0 0)
    (leaf.vop! (&mut b) vf.punpcklbw 0 0)
    (leaf.vop! (&mut b) vf.punpcklwd 0 0)
    (leaf.vimm! (&mut b) vf.pshufd 0 0 0)
    (leaf.rr! (&mut b) r10 count)
    (label! (&mut b) ".Ltl_memchr_wide")
    (leaf.fp-ins! (&mut b) 8 mo.mir-fp-load 1 data rax 0 mo.mir-fp-vec-flag 0)
    (leaf.vop! (&mut b) vf.pcmpeqb 1 0)
    (leaf.fp-ins! (&mut b) 4 mo.mir-fp-x2g r9 1 0 0 mo.mir-fp-vec-flag 0)
    (test! (&mut b) 4 r9)
    (jump! (&mut b) not-equal ".Ltl_memchr_wide_found")
    (add! (&mut b) rax 16)
    (sub! (&mut b) r10 16)
    (jump-if! (&mut b) r10 above-equal 16 ".Ltl_memchr_wide")
    (test! (&mut b) 8 r10)
    (jump! (&mut b) equal ".Ltl_memchr_not_found")
    (label! (&mut b) ".Ltl_memchr_loop")
    (leaf.mem! (&mut b) mo.mir-op-cmp-mr 1 byte data rax 0 0 0)
    (jump! (&mut b) equal ".Ltl_memchr_found")
    (leaf.alu! (&mut b) mo.mir-op-inc 8 0 rax 0 0)
    (jump-if-regs! (&mut b) rax less count ".Ltl_memchr_loop")
    (label! (&mut b) ".Ltl_memchr_not_found")
    (leaf.mov! (&mut b) mo.mir-op-mov-ri 8 rax 0 0 -1)
    (label! (&mut b) ".Ltl_memchr_found")
    (ret! (&mut b))
    (label! (&mut b) ".Ltl_memchr_wide_found")
    (leaf.fp-ins! (&mut b) 4 mo.mir-fp-bsr r9 r9 0 0 mo.mir-fp-bsf-flag 0)
    (add-reg! (&mut b) rax r9)
    (ret! (&mut b))
    (commit! sink "tl_memchr" target (&mut b))))

;; %rdi, which a fill takes as the destination, is callee-saved on Win64.
(define (begin-fill! [b : (&mut mo.MirFnBuilder)] [target : (& HelperTarget)]) : unit
  (when
    target.windows?
    (when target.host? (mo.mir-fn-builder-begin-block! b))
    (leaf.push-reg! b rdi)
    (when target.host? (mo.mir-fn-builder-set-seh! b 1 0 b.instrs.len))
    (leaf.rr! b rdi rcx)))

(define (end-fill! [b : (&mut mo.MirFnBuilder)] [target : (& HelperTarget)]) : unit
  (when target.windows? (leaf.pop-reg! b rdi)))

;; `tl_mem_fill8(buf, count, value)` fills pointer-sized slots, one instruction
;; per slot under the deterministic instruction-count gate (`rep stosq` is one Ir
;; per iteration). Deliberately not `tl_array_zero` (no virgin-arena skip).
(define (commit-fill8!
  [sink : mo.MirDataSinkHandle]
  [target : (& HelperTarget)]) : unit
  (let
    [b (new-function)]
    [done ".Ltl_mem_fill8_done"]
    [count : i64 (argument target 1)]
    (leave-if-empty! (&mut b) target.host? count done)
    (begin-fill! (&mut b) target)
    (leaf.rr! (&mut b) rcx count)
    (leaf.rr! (&mut b) rax (argument target 2))
    (string! (&mut b) 8 mo.mir-rep-stos)
    (end-fill! (&mut b) target)
    (if target.host?
      (ret! (&mut b))
      (return-empty! (&mut b) false done))
    (commit! sink "tl_mem_fill8" target (&mut b))))

;; `tl_array_zero(buf, bytes)`. Arena pages arrive zeroed from the OS and bump
;; forward until `tl_region_reset` marks the arena reused (flags bit 2). While
;; virgin and non-atomic, fills of 64 bytes and more are a no-op; smaller fills
;; skip the check.
(define (commit-array-zero!
  [sink : mo.MirDataSinkHandle]
  [target : (& HelperTarget)]
  [optional? : bool]) : unit
  (let
    [b (new-function)]
    [fill ".Ltl_array_zero_fill"]
    [flags : i64 48]
    [segment : i64 56]
    [count : i64 (argument target 1)]
    (jump-if! (&mut b) count below 64 fill)
    (cond
      [target.host? (leaf.rr! (&mut b) r8 r15)]
      [target.windows? (load-gs! (&mut b) r8 no-reg 0x28)]
      [else (load-tls! (&mut b) target.shared-object? r8 "tl_current_arena")])
    (test! (&mut b) 8 r8)
    (jump! (&mut b) equal fill)
    (test-mem! (&mut b) 1 r8 flags 17)
    (jump! (&mut b) not-equal fill)
    (load! (&mut b) 8 r8 r8 no-reg segment)
    (test-mem! (&mut b) 8 r8 flags 5)
    (jump! (&mut b) not-equal fill)
    (ret! (&mut b))
    (label! (&mut b) fill)
    (begin-fill! (&mut b) target)
    (leaf.rr! (&mut b) rcx count)
    (leaf.alu! (&mut b) mo.mir-op-shift-imm 8 mo.mir-shift-shr rcx 0 3)
    (clear! (&mut b) 4 rax)
    (string! (&mut b) 8 mo.mir-rep-stos)
    (leaf.rr! (&mut b) rcx count)
    (leaf.alu! (&mut b) mo.mir-op-alu-ri 8 mo.mir-alu-and rcx 0 7)
    (string! (&mut b) 1 mo.mir-rep-stos)
    (end-fill! (&mut b) target)
    (ret! (&mut b))
    (set! b.optional optional?)
    (if target.host?
      (begin
        ;; A host enters with its own %r15 (`.L_tl_host_call`).
        (commit! sink ".L_tl_array_zero" target (&mut b))
        (let
          [entry (new-function)]
          (symbol! (&mut entry) mo.mir-op-lea-sym 8 r11 ".L_tl_array_zero")
          (symbol! (&mut entry) mo.mir-op-jmp-sym 0 0 ".L_tl_host_call")
          (commit! sink "tl_array_zero" target (&mut entry))))
      (commit! sink "tl_array_zero" target (&mut b)))))

;; `tl_tlci_call_image_entry(entry, a, b)` and `tl_tlci_call_macro_entry(entry, ...)`
;; call a function of a mapped compile-time image with the arguments after the
;; first.
(define (commit-tlci-entry!
  [sink : mo.MirDataSinkHandle]
  [target : (& HelperTarget)]
  [macro? : bool]) : unit
  (let
    [b (new-function)]
    [arguments : (Array i64 6)
      (if target.windows?
        (array rcx rdx r8 r9 no-reg no-reg)
        (array rdi rsi rdx rcx r8 r9))]
    [count : i64 (cond [(not macro?) 3] [target.windows? 4] [else 6])]
    [frame : i64 (cond [(not target.windows?) 8] [macro? 56] [else 40])]
    (when
      target.windows?
      (sub! (&mut b) rsp frame)
      (mo.mir-fn-builder-set-seh! (&mut b) 0 frame b.instrs.len))
    (leaf.rr! (&mut b) rax (array-ref arguments 0))
    (for [i (iterator.range 1 count)]
      (leaf.rr! (&mut b) (array-ref arguments (- i 1)) (array-ref arguments i)))
    ;; The image function takes its last arguments as the ABI has them: %r9, and on
    ;; Win64 two more above its shadow space.
    (cond
      [(and macro? target.windows?)
        (load! (&mut b) 8 r9 rsp no-reg (+ frame 40))
        (load! (&mut b) 8 r10 rsp no-reg (+ frame 48))
        (load! (&mut b) 8 r11 rsp no-reg (+ frame 56))
        (store! (&mut b) 8 r10 rsp no-reg 32)
        (store! (&mut b) 8 r11 rsp no-reg 40)]
      [macro? (load! (&mut b) 8 r9 rsp no-reg 8)]
      [else unit])
    (unless target.windows? (sub! (&mut b) rsp frame))
    (leaf.mem! (&mut b) mo.mir-op-call-r 8 0 rax 0 0 0 0)
    (add! (&mut b) rsp frame)
    (ret! (&mut b))
    (commit!
      sink
      (if macro?
        "tl_tlci_call_macro_entry"
        "tl_tlci_call_image_entry")
      target
      (&mut b))))

;; `movq %gs:disp(offset), dst`.
(define (load-gs!
  [b : (&mut mo.MirFnBuilder)]
  [dst : i64]
  [offset : i64]
  [disp : i64]) : unit
  (mo.mir-fn-builder-push-instr!
    b
    mo.mir-op-sys
    8
    mo.mir-sys-load-gs
    dst
    offset
    no-reg
    0
    1
    disp))

;; The `imm` of a `mir-rip-reg` operand `disp` bytes into `name`.
(define (sym-operand [b : (&mut mo.MirFnBuilder)] [name : (& str)] [disp : i64]) : i64
  (+ (shl (+ (mo.mir-fn-builder-intern-sym! b name) 1) 32) disp))

;; Load (5) or store (6) the ELF thread-local `name`. In a shared object a store
;; overwrites %rax.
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

;; The address of the thread's counters in %rcx, or a jump to `done` if it has
;; none.
(define (load-counters! [b : (&mut mo.MirFnBuilder)] [done : (& str)]) : unit
  (symbol! b mo.mir-op-load-sym 4 rcx "tl_profile_tls_offset")
  (test! b 4 rcx)
  (jump! b equal done)
  (load-gs! b rcx rcx 0)
  (test! b 8 rcx)
  (jump! b equal done))

(define (commit-profile-readers!
  [sink : mo.MirDataSinkHandle]
  [target : (& HelperTarget)]) : unit
  (let
    [live "tl_profile_alloc_live_bytes"]
    [peak "tl_profile_alloc_peak_bytes"]
    [names
      (array
        "tl_profile_alloc_total"
        "tl_profile_alloc_live"
        "tl_profile_alloc_peak")]
    (for [i (iterator.range 0 3)]
      (let
        [name (& (array-ref names i))]
        [b (new-function)]
        [done : String (str_cat.str-cat ".L_" (string.copy name) "_done")]
        (if target.windows?
          (begin
            (clear! (&mut b) 4 rax)
            (load-counters! (&mut b) (& done))
            (load! (&mut b) 8 rax rcx no-reg (* 8 i))
            (label! (&mut b) (& done)))
          (load-tls!
            (&mut b)
            target.shared-object?
            rax
            (& (str_cat.str-cat (string.copy name) "_bytes"))))
        (ret! (&mut b))
        (commit! sink name target (&mut b))))
    (let
      [b (new-function)]
      ;; What a shared object's store overwrites cannot be what it stores.
      [value : i64
        (if target.shared-object?
          rcx
          rax)]
      (if target.windows?
        (begin
          (load-counters! (&mut b) ".L_tl_profile_alloc_reset_peak_done")
          (load! (&mut b) 8 rax rcx no-reg 8)
          (store! (&mut b) 8 rax rcx no-reg 16)
          (label! (&mut b) ".L_tl_profile_alloc_reset_peak_done"))
        (begin
          (load-tls! (&mut b) target.shared-object? value live)
          (store-tls! (&mut b) target.shared-object? value peak)))
      (clear! (&mut b) 8 rax)
      (ret! (&mut b))
      (commit! sink "tl_profile_alloc_reset_peak" target (&mut b)))))

(define (commit-startup-tick!
  [sink : mo.MirDataSinkHandle]
  [target : (& HelperTarget)]) : unit
  (let
    [b (new-function)]
    (symbol!
      (&mut b)
      mo.mir-op-load-sym
      8
      rax
      ".L_tl_startup_profile_process_entry_tick")
    (ret! (&mut b))
    (commit! sink "tl_startup_profile_process_entry_tick" target (&mut b))))

;; The helpers of a runtime with `features`. An ELF one leaves out those no extern
;; asks for, and if it is `closed` keeps `tl_memcpy` and `tl_array_zero` only where
;; something reaches them; in a COFF one that is up to the linker.
(define (commit-runtime-helpers!
  [sink : mo.MirDataSinkHandle]
  [features : (& runtime_common.CompilerBackendRuntimeFeatures)]
  [target : (& HelperTarget)]
  [closed : bool]) : unit
  (let
    [wanted?
      (lambda ([bit : i64]) : bool
        (or
          target.windows?
          (runtime_common.compiler-backend-runtime-features-leaf? features bit)))]
    [memcpy (new-function)]
    (if target.windows?
      (windows-memcpy! (&mut memcpy) target.host?)
      (linux-memcpy! (&mut memcpy)))
    (set! memcpy.optional closed)
    (commit! sink "tl_memcpy" target (&mut memcpy))
    (when (wanted? 4) (commit-copy-fwd! sink target))
    (when (wanted? 8) (commit-copy8-fwd! sink target))
    (when (wanted? 1) (commit-memchr! sink target))
    (commit-array-zero! sink target closed)
    (when (wanted? 16) (commit-fill8! sink target))
    (when (wanted? 2) (commit-tlci-entry! sink target false))
    (when features.tlci-macro-entry (commit-tlci-entry! sink target true))
    (when features.profile (commit-profile-readers! sink target))
    (when features.startup-profile (commit-startup-tick! sink target))))