;; compiler_x64_mir_leaf_tests.tl - Unit, ELF64/COFF64 object, IPRA, and
;; end-to-end native execution parity tests for live typed x86-64 MIR leaf
;; functions (`compiler_x64_mir_leaf.tl`).
(import package_archive as pa)
(import compiler_abi as abi)
(import compiler_ast_types as ast)
(import compiler_backend as backend)
(import compiler_backend_program_facts as facts)
(import compiler_backend_debug_tables as be_debug)
(import compiler_backend_state as be_state)
(import compiler_backend_test_support as test_support)
(import compiler_builtin_ids as cbi)
(import compiler_diagnostic as cdiag)
(import compiler_intern as ci)
(import compiler_ir_text as irt)
(import compiler_ir_types as ir)
(import compiler_lower as lower)
(import compiler_object_layout as layout)
(import compiler_object_archive as archive)
(import compiler_optimize as opt)
(import compiler_profile_state as profile_state)
(import compiler_x64_encode_vector_forms as vf)
(import compiler_x64_mir_effects as fx)
(import compiler_x64_mir_ipra as mir_ipra)
(import compiler_x64_mir_leaf as mir_leaf)
(import compiler_x64_mir_object as mir_obj)
(import compiler_x64_mir_print as mir_print)
(import compiler_x64_mir_shrink as mir_shrink)
(import compiler_x64_mir_wrap as wrap)
(import linker_coff_object_reader as coff)
(import linker_coff_unwind_rows as unwind_rows)
(import linker_elf_object_reader as elf_reader)
(import linker_elf_static as elf_link)
(import linker_pe_manifest as manifest)
(import linker_pe_static as pe_link)
(import stdlib.arena)
(import stdlib.byte_buf as buf)
(import stdlib.cpu)
(import stdlib.fs)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as str_i64_map)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.process)
(import stdlib.format)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.test)
(import stdlib.text_buf)
(import stdlib.vector)
(import (hashmap.hashmap i64 i64) as lmap)
(import (vector.vector i64 core) as i64_vec)
(import (vector.vector mir_obj.MirInstr core) as mir_instrs)
(import (vector.vector mir_leaf.PhiTramp core) as phi_tramps)
(import (vector.vector mir_leaf.EarlierCheck core) as earlier_checks)

;; The general register that `ins` writes and its `dst` names, or -1.
(define (written-dst [ins : mir_obj.MirInstr]) : i64
  (let
    [d : i64 (cast ins.dst : i64)]
    (if (and
      (< d 16)
      (fx.mir-field-gp? (& ins) 2)
      (!= (bit-and (fx.mir-instr-writes (& ins)) (shl 1 d)) 0))
      d
      -1)))

(define (unwrap-object [res : archive.ResultObject]) : archive.Object
  (match res
    [(Ok obj) obj]
    [(Err reason) (io.panic reason)]))

(define (leaf-parity-program-source) : String
  "
(defenum Color
  (Red)
  (Green)
  (Blue))

(define g_cell : i64 41)
(define g_seed : i64 17)
(define g_buf : (Array u8 16) (make-array u8 16))

;; Single-block arithmetic, bitwise, unary, 64-bit immediates
(define (leaf_arith [a : i64] [b : i64]) : i64
  (let [x (+ (* a 3) (- b 7))]
    (let [y (bit-xor (bit-or (bit-and x 0x7fffffff) 0x100000000) (bit-not a))]
      (- (- 0 y) b))))

;; Multi-block diamond with signed/unsigned compares
(define (leaf_diamond [a : i64] [b : i64]) : i64
  (if (< a b)
    (+ (* a 2) b)
    (if (= a b)
      (+ a 99)
      (- a b))))

;; Multi-block loop with backedge and entry arg shuffle
(define (leaf_sum_loop [n : i64] [step : i64]) : i64
  (let [acc : i64 0]
       [i : i64 0]
    (while (< i n)
      (set! acc (+ acc (+ i step)))
      (set! i (+ i 1)))
    acc))

;; Exhaustive enum match (TotalEnumBranch)
(define (leaf_color_code [c : Color]) : i64
  (match c
    [(Red) 11]
    [(Green) 22]
    [(Blue) 33]))

;; Arg permutation / swap / 6-arg with unused param
(define (leaf_sub_swap [a : i64] [b : i64]) : i64
  (- b a))

(define (leaf_six_args [a : i64] [_unused : i64] [c : i64] [d : i64] [e : i64] [f : i64]) : i64
  (+ (- (+ a c) d) (* e f)))

;; Narrow signed and unsigned widths: i8, u8, i16, u16, i32, u32, bool, char
(define (leaf_narrow_i8 [a : i8] [b : i8]) : i8
  (+ (* a (cast 3 : i8)) (- b (cast 5 : i8))))

(define (leaf_narrow_u8_cmp [a : u8] [b : u8]) : bool
  (if (< a b) (not (= a (cast 0 : u8))) false))

(define (leaf_narrow_i16 [a : i16] [b : i16]) : i32
  (+ (cast a : i32) (cast b : i32)))

(define (leaf_narrow_u16 [a : u16] [b : u16]) : u32
  (if (>= a b)
    (cast (- a b) : u32)
    (cast (+ a b) : u32)))

(define (leaf_narrow_i32_u32 [a : i32] [b : u32]) : i64
  (+ (cast a : i64) (cast b : i64)))

(define (leaf_char_check [c : char]) : bool
  (if (>= c 'a') (<= c 'z') false))

(define (leaf_bool_logic [a : bool] [b : bool]) : bool
  (if a (not b) b))

;; Immediate shifts & proven-bounded variable shifts (bit-and mask)
(define (leaf_shifts_imm [x : i64] [u : u64]) : i64
  (let [s1 (shl x 3)]
       [s2 (shr x 2)]
       [s3 (cast (shr u (cast 4 : u64)) : i64)]
    (+ s1 (+ s2 s3))))

(define (leaf_shifts_var [x : i64] [k : i64]) : i64
  (+ (shl x (bit-and k 63)) (shr x (bit-and k 63))))

(define (leaf_shifts_u32 [x : u32] [k : u32]) : u32
  (bit-or
    (shl x (bit-and k (cast 31 : u32)))
    (shr x (bit-and k (cast 31 : u32)))))

;; Select / cmov patterns (branchless min/max/clamp)
(define (leaf_clamp [x : i64] [lo : i64] [hi : i64]) : i64
  (let [a (if (< x lo) lo x)]
    (if (> a hi) hi a)))

;; Load / StorePtr / Gep (const and dynamic index) + Unit mutator
(define (leaf_store_u8 [p : (MutPtr u8)] [idx : i64] [v : u8]) : unit
  (unsafe (ptr-write! (ptr-offset p idx) v)))

(define (leaf_load_u8 [p : (Ptr u8)] [idx : i64]) : u8
  (unsafe (ptr-read (ptr-offset p idx))))

(define (leaf_store_load_i32 [p : (MutPtr i32)] [v : i32]) : i32
  (unsafe
    (ptr-write! p v)
    (ptr-read p)))

;; GlobalAddr access via pointer & direct scalar Global read
(define (leaf_read_global_ptr) : (Ptr i64)
  (unsafe (ptr-cast (ptr-addr-of g_cell) : (Ptr i64))))

(define (leaf_add_global [delta : i64]) : i64
  (unsafe (+ (ptr-read (ptr-cast (ptr-addr-of g_cell) : (Ptr i64))) delta)))

(define (leaf_read_global_val) : i64
  (+ g_cell g_seed))

;; Narrow-int upper-bit soundness: bit-not / mul / narrowing, Select with
;; constant arms, and 2-const compares.
(define (leaf_not_u8_to_bool [x : u8]) : i64
  (if (!= (bit-not x) (cast 0 : u8)) 1 0))

(define (leaf_mul_u8_to_bool [a : u8] [b : u8]) : i64
  (if (!= (* a b) (cast 0 : u8)) 1 0))

(define (leaf_narrow_cast_chain [x : i64]) : i64
  (let [b8 : i8 (cast x : i8)]
       [u16v : u16 (cast b8 : u16)]
       [sel : i8 (if (!= b8 (cast 0 : i8)) (cast -3 : i8) (cast 7 : i8))]
    (+ (cast u16v : i64) (cast sel : i64))))

(define (leaf_const_cmp_and_sel [flag : bool]) : i64
  (let [c1 : i64 (if (= 256 0) 100 0)]
       [c2 : i64 (if (< 1000 2) 200 0)]
       [c3 : i64 (if (= 256 256) 5 0)]
       [s1 : u8 (if flag (cast 255 : u8) (cast 2 : u8))]
    (+ (+ c1 c2) (+ c3 (cast s1 : i64)))))

;; 1-block self-loop (must not crash OOB or jump over arg shuffle).
(define (leaf_spin_self_loop [a : i64] [b : i64]) : i64
  (while true
    (set! a (+ a b)))
  a)

;; Compacted-symbol (>16 char) function referenced by address (GlobalAddr).
(define (leaf_compact_target_function_addr [x : i64]) : i64
  (+ (* x 2) 3))

(define (leaf_take_compact_fn_addr [x : i64]) : i64
  (let [f leaf_compact_target_function_addr]
    (f x)))

;; Crypto-prefixed leaf functions now route through typed MIR while preserving
;; constant-time shape contracts.
(define (stdlib_crypto_leaf_excluded_fn [x : i64]) : i64
  (+ x 1))

;; Caller that exercises all leaf functions (and benefits from IPRA)
(define (main) : i64
  (let [s (unsafe (ptr-read (ptr-cast (ptr-addr-of g_seed) : (Ptr i64))))]
    (let [r1 (+ (leaf_arith s 29) (leaf_arith (+ s 1) 31))]
         [r2 (+ (leaf_diamond s 9) (+ (leaf_diamond s s) (leaf_diamond (+ s 12) 4)))]
         [r3 (+ (leaf_sum_loop 10 s) (leaf_sum_loop 12 (+ s 1)))]
         [r4 (+ (leaf_color_code (Red)) (+ (leaf_color_code (Green)) (leaf_color_code (Blue))))]
         [r5 (+ (leaf_sub_swap s 25) (+ (leaf_six_args s 999 2 3 4 5) (leaf_six_args 1 888 s 3 4 5)))]
         [r6 (cast (leaf_narrow_i8 (cast (- 0 s) : i8) (cast 10 : i8)) : i64)]
         [r7 : i64 (if (leaf_narrow_u8_cmp (cast (+ s 180) : u8) (cast 250 : u8))
                       (if (leaf_narrow_u8_cmp (cast 250 : u8) (cast (+ s 180) : u8)) 0 1)
                       0)]
         [r8 (cast (leaf_narrow_i16 (cast (- 0 300) : i16) (cast (+ s 1000) : i16)) : i64)]
         [r9 (cast (leaf_narrow_u16 (cast (+ s 50000) : u16) (cast 10000 : u16)) : i64)]
         [r10 (leaf_narrow_i32_u32 (cast (- 0 s) : i32) (cast 3000000000 : u32))]
         [r11 : i64 (if (leaf_char_check 'm')
                        (if (leaf_char_check 'Z')
                          0
                          (if (leaf_bool_logic true false) 7 0))
                        0)]
         [r12 (+ (leaf_shifts_imm (- 0 64) (cast (+ s 256) : u64)) (+ (leaf_shifts_var s 67) (cast (leaf_shifts_u32 (cast 0x12345678 : u32) (cast (+ s 18) : u32)) : i64)))]
         [r13 (+ (leaf_clamp (- 0 s) 0 10) (+ (leaf_clamp 5 0 10) (leaf_clamp (+ s 80) 0 10)))]
         [r14 (let [p : (MutPtr u8) (unsafe (ptr-cast (ptr-addr-of g_buf) : (MutPtr u8)))]
                (leaf_store_u8 p 3 (cast 0xab : u8))
                (cast (leaf_load_u8 (unsafe (ptr-cast p : (Ptr u8))) 3) : i64))]
         [r15 (let [slot : i32 (cast 0 : i32)]
                (cast (leaf_store_load_i32 (unsafe (ptr-addr-of slot)) (cast -12345 : i32)) : i64))]
         [r16 (+ (unsafe (ptr-read (leaf_read_global_ptr))) (+ (leaf_add_global s) (leaf_read_global_val)))]
         [r17 (+ (+ (leaf_not_u8_to_bool (cast 255 : u8)) (* (leaf_not_u8_to_bool (cast 254 : u8)) 11))
                 (+ (leaf_mul_u8_to_bool (cast 16 : u8) (cast 16 : u8))
                    (* (leaf_mul_u8_to_bool (cast 15 : u8) (cast 17 : u8)) 13)))]
         [r18 (+ (+ (leaf_narrow_cast_chain 256) (leaf_narrow_cast_chain (- 0 1)))
                 (+ (leaf_const_cmp_and_sel true) (leaf_const_cmp_and_sel false)))]
         [r19 (+ (leaf_take_compact_fn_addr s) (stdlib_crypto_leaf_excluded_fn s))]
      (when (= s 999999) (return (leaf_spin_self_loop s 1)))
      (let [sum (+ r1 (+ r2 (+ r3 (+ r4 (+ r5 (+ r6 (+ r7 (+ r8 (+ r9 (+ r10 (+ r11 (+ r12 (+ r13 (+ r14 (+ r15 (+ r16 (+ r17 (+ r18 r19))))))))))))))))))]
        (bit-and sum 127)))))
")

(define (run-and-exit-code [bin-path : (& str)]) : i64
  (match (process.run
    (process.command (string.copy bin-path) (process.args-empty)))
    [(OkProcessOutput out) out.status]
    [(ErrProcessOutput err) (io.panic (process.error-message err))]))

(define (entry-arg-moves!
  [b : (&mut mir_obj.MirFnBuilder)]
  [fn-abi : abi.CompilerRegTargetAbi]
  [params : (& ir.CompilerIrParamSeq)]
  [refs : (& (__tl_dyn-array bool))]
  [regs : (& (__tl_dyn-array i64))]) : bool
  (let
    [no-slots : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    (mir_leaf.emit-entry-moves-emerg!
      b
      fn-abi
      params
      refs
      regs
      (& no-slots)
      (& no-slots)
      (& no-slots)
      (& no-slots)
      0
      0
      mir_leaf.no-slot
      false)))

;; One parallel move `dst <- src`, kind 0 = GP reg, 1 = rsp slot offset, 2 = XMM
;; reg, 3 = 4-byte rsp slot offset.
(define (par-mv [dk : i64] [dv : i64] [sk : i64] [sv : i64]) : i64
  (bit-or (bit-or (shl dk 30) (shl dv 20)) (bit-or (shl sk 10) sv)))

;; Added to a value whose upper four bytes a move lost.
(define par-cut : i64
  100000)

(define (par-cell-at [cells : (& (__tl_dyn-array i64))] [kind : i64] [v : i64]) : i64
  (cond
    [(= kind 0) (array-ref cells v)]
    [(= kind 2) (array-ref cells (+ 16 v))]
    [else (array-ref cells (+ 32 (/ v 8)))]))

;; Runs a parallel move set through `emit-par-loc-moves-emerg!` and replays the
;; emitted MIR on a model machine: GP register `r` starts as `1000 + r`, XMM
;; register `x` as `3000 + x` and the stack slot at byte offset `o` as
;; `2000 + o`. Succeeds only when every destination ends with its source's
;; initial value, whole unless one of the two is a 4-byte slot, and when
;; nothing else changes but the registers of `free-mask`, XMM0, XMM1 and the
;; two slots at `emerg-off`.
(define (par-moves-correct?
  [moves : (& (__tl_dyn-array i64))]
  [cnt : i64]
  [free-mask : i64]
  [emerg-off : i64]) : bool
  (let
    [loc (__tl_make-array i64 (shl cnt 2))]
    [sk0 (__tl_make-array i64 cnt)]
    [cells (__tl_make-array i64 96)]
    [start (__tl_make-array i64 96)]
    [ours (__tl_make-array bool 96)]
    [b (mir_obj.mir-fn-builder-new)]
    (for [r (iterator.range 0 16)]
      (set! (array-ref start r) (+ 1000 r))
      (set! (array-ref start (+ 16 r)) (+ 3000 r))
      (set! (array-ref ours r) (!= (bit-and free-mask (shl 1 r)) 0))
      (set! (array-ref ours (+ 16 r)) (< r 2)))
    (for [o (iterator.range 0 64)]
      (set! (array-ref start (+ 32 o)) (+ 2000 (* o 8)))
      (set!
        (array-ref ours (+ 32 o))
        (or (= (* o 8) emerg-off) (= (* o 8) (+ emerg-off 8)))))
    (for [c (iterator.range 0 96)]
      (set! (array-ref cells c) (array-ref start c)))
    (for [i (iterator.range 0 cnt)]
      (let
        [m : i64 (array-ref moves i)]
        [bi : i64 (shl i 2)]
        [dk : i64 (shr m 30)]
        [dv : i64 (bit-and (shr m 20) 1023)]
        (set! (array-ref loc bi) dk)
        (set! (array-ref loc (+ bi 1)) dv)
        (set! (array-ref loc (+ bi 2)) (bit-and (shr m 10) 1023))
        (set! (array-ref sk0 i) (array-ref loc (+ bi 2)))
        (set! (array-ref loc (+ bi 3)) (bit-and m 1023))
        (cond
          [(= dk 0) (set! (array-ref ours dv) true)]
          [(= dk 2) (set! (array-ref ours (+ 16 dv)) true)]
          [else (set! (array-ref ours (+ 32 (/ dv 8))) true)])))
    (unless
      (mir_leaf.emit-par-loc-moves-emerg!
        (&mut b)
        cnt
        (&mut loc)
        free-mask
        emerg-off)
      (return false))
    (for [k (iterator.range 0 b.instrs.len)]
      (let
        [ins : mir_obj.MirInstr (array-ref b.instrs.slots k)]
        [op : i64 (cast ins.op : i64)]
        [cc : i64 (cast ins.cc : i64)]
        [d : i64 (cast ins.dst : i64)]
        [s1 : i64 (cast ins.src1 : i64)]
        [s2 : i64 (cast ins.src2 : i64)]
        [fp? : bool (= op mir_obj.mir-op-fp)]
        [rsp? : bool (= s1 abi.compiler-reg-id-rsp)]
        [slot : i64 (+ 32 (/ ins.imm 8))]
        [cut : i64
          (if (= (cast ins.width : i64) 4)
            par-cut
            0)]
        [from : i64 -1]
        [to : i64 -1]
        (cond
          [(= op mir_obj.mir-op-mov-rr)
            (set! from s1)
            (set! to d)]
          [(and (= op mir_obj.mir-op-load) rsp?)
            (set! from slot)
            (set! to d)]
          [(and (= op mir_obj.mir-op-store-r) rsp?)
            (set! from s2)
            (set! to slot)]
          ;; `movaps`, whatever the width.
          [(and fp? (= cc mir_obj.mir-fp-mov))
            (set! from (+ 16 s1))
            (set! to (+ 16 d))
            (set! cut 0)]
          [(and fp? (= cc mir_obj.mir-fp-g2x))
            (set! from s1)
            (set! to (+ 16 d))]
          [(and fp? (= cc mir_obj.mir-fp-x2g))
            (set! from (+ 16 s1))
            (set! to d)]
          [(and fp? rsp? (= cc mir_obj.mir-fp-load))
            (set! from slot)
            (set! to (+ 16 d))]
          [(and fp? rsp? (= cc mir_obj.mir-fp-store))
            (set! from (+ 16 s2))
            (set! to slot)]
          [else (return false)])
        (let
          [v : i64 (array-ref cells from)]
          (set!
            (array-ref cells to)
            (if (< v par-cut)
              (+ v cut)
              v)))))
    (for [i (iterator.range 0 cnt)]
      (let
        [bi : i64 (shl i 2)]
        [dk : i64 (array-ref loc bi)]
        [want : i64
          (par-cell-at (& start) (array-ref sk0 i) (array-ref loc (+ bi 3)))]
        [got : i64 (par-cell-at (& cells) dk (array-ref loc (+ bi 1)))]
        (when (or (= dk 3) (= (array-ref sk0 i) 3)) (set! got (% got par-cut)))
        (when (!= want got) (return false))))
    (for [c (iterator.range 0 96)]
      (unless
        (or (array-ref ours c) (= (array-ref cells c) (array-ref start c)))
        (return false)))
    true))

;; The next number of a fixed random sequence, below `n`.
(define (par-rand! [seed : (&mut i64)] [n : i64]) : i64
  (begin
    (set!
      (deref seed)
      (bit-and (+ (* (deref seed) 1103515245) 12345) 2147483647))
    (% (shr (deref seed) 8) n)))

(test
  mir-leaf-par-moves-mix-integers-and-floats
  ;; Random argument lists of up to fourteen integers, f64 and f32 values whose
  ;; homes are any registers and slots. Sources repeat, and may be
  ;; destinations of other moves, stack slots too, as in a tail call.
  (let
    [seed : i64 7]
    [gp-args : (Array i64 6) (array 7 6 2 1 8 9)]
    [gp-homes : (Array i64 14) (array 0 1 2 3 6 7 8 9 10 11 12 13 14 15)]
    (for [round (iterator.range 0 4000)]
      (let
        [n : i64 (+ 1 (par-rand! (&mut seed) 14))]
        [moves : (__tl_dyn-array i64) (__tl_make-array i64 n)]
        [gp : i64 0]
        [xmm : i64 0]
        [stk : i64 0]
        ;; Homes from few or from all registers: few make cycles likely.
        [spread : i64 (+ 4 (par-rand! (&mut seed) 11))]
        (for [i (iterator.range 0 n)]
          (let
            [f : i64 (par-rand! (&mut seed) 4)]
            [float? : bool (< f 2)]
            [slot-kind : i64
              (if (= f 1)
                3
                1)]
            [home-slot? : bool (= (par-rand! (&mut seed) 3) 0)]
            [sk : i64 (cond [home-slot? slot-kind] [float? 2] [else 0])]
            [sv : i64
              (cond
                [home-slot? (* 8 (par-rand! (&mut seed) 12))]
                [float? (+ 2 (% (par-rand! (&mut seed) spread) 12))]
                [else (array-ref gp-homes (par-rand! (&mut seed) spread))])]
            [reg? : bool
              (if float?
                (< xmm 8)
                (< gp 6))]
            [dk : i64 (cond [(not reg?) slot-kind] [float? 2] [else 0])]
            [dv : i64
              (cond
                [(not reg?) (* 8 stk)]
                [float? xmm]
                [else (array-ref gp-args gp)])]
            (cond [(not reg?) (+= stk 1)] [float? (+= xmm 1)] [else (+= gp 1)])
            (set! (array-ref moves i) (par-mv dk dv sk sv))))
        ;; Every caller-saved register is free, or %r11 alone.
        (test.assert-true
          (par-moves-correct?
            (& moves)
            n
            (if (= (% round 2) 0)
              0x0fc7
              0x0800)
            496)
          "every argument arrives whole")))))

(test
  mir-leaf-par-moves-scratch-never-clobbers-a-placed-destination
  ;; Call sites free every call-clobbered register, arg registers included.
  ;; rax=0 rcx=1 rdx=2 rbx=3 rsi=6 rdi=7 r8..r15=8..15.
  (let
    [linux-free : i64 0x0fc7]
    [win-free : i64 0x0f07]
    ;; (a) SysV 8-arg call: args 0-5 placed from callee-saved homes, arg 6
    ;; (rsp+0) from a spill slot needs a scratch while arg 7's source is rax;
    ;; the first scratch past busy rax is the already-placed rcx (arg 3).
    [linux-call : (__tl_dyn-array i64)
      (__tl_make-array
        (par-mv 0 7 0 3)
        (par-mv 0 6 0 12)
        (par-mv 0 2 0 13)
        (par-mv 0 1 0 14)
        (par-mv 0 8 0 15)
        (par-mv 0 9 0 10)
        (par-mv 1 0 1 48)
        (par-mv 1 8 0 0))]
    ;; (b) Direct tail call swapping two incoming stack params (a
    ;; stack<->stack cycle needs two scratches) while param 3 stays in rcx.
    [tail-swap : (__tl_dyn-array i64)
      (__tl_make-array (par-mv 0 1 0 1) (par-mv 1 40 1 48) (par-mv 1 48 1 40))]
    ;; (c) Win64 Platform call: arg 0 placed in rcx, arg 4 (rsp+32) from a
    ;; spill slot needs a scratch while arg 5's (rsp+40) source is rax.
    [win-call : (__tl_dyn-array i64)
      (__tl_make-array (par-mv 0 1 0 3) (par-mv 1 32 1 64) (par-mv 1 40 0 0))]
    (test.assert-true
      (par-moves-correct? (& linux-call) 8 linux-free mir_leaf.no-slot)
      "SysV call stack-arg scratch must not clobber placed arg register rcx")
    (test.assert-true
      (par-moves-correct? (& tail-swap) 3 linux-free mir_leaf.no-slot)
      "tail-call stack swap scratches must not clobber self-placed rcx")
    (test.assert-true
      (par-moves-correct? (& win-call) 3 win-free mir_leaf.no-slot)
      "Win64 stack-arg scratch must not clobber placed arg register rcx")))

;; Assembles one Win64 MIR function whose prologue comes from the live
;; `emit-prologue!` and returns its decoded UNWIND_INFO: version/flags,
;; prologue size, code-slot count, frame byte, then each 16-bit code slot.
(define (win64-prologue-unwind
  [saved : (& (Array i64 8))]
  [saved-cnt : i64]
  [sub-bytes : i64]) : i64_vec.Vec
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    [b (mir_obj.mir-fn-builder-new)]
    [out : i64_vec.Vec (i64_vec.new)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_leaf.emit-prologue! (&mut b) true saved saved-cnt false sub-bytes true)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-ret
      0
      0
      0
      0
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-commit! sink "seh_fn" false false 1 (& b))
    (let
      [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))]
      [bytes (& obj.bytes)]
      [x : i64 -1]
      (for [i (iterator.range 0 (layout.compiler-object-layout-u16-at bytes 2))]
        (when
          (string.is-string-prefix-at bytes ".xdata" (+ 20 (* i 40)))
          (set!
            x
            (layout.compiler-object-layout-u32-at bytes (+ 20 (+ (* i 40) 20))))))
      (test.assert-true (>= x 0) "Win64 MIR object must carry .xdata")
      (for [k (iterator.range 0 4)]
        (i64_vec.push-ref!
          (&mut out)
          (layout.compiler-object-layout-u8-at bytes (+ x k))))
      (for [k
        (iterator.range 0 (layout.compiler-object-layout-u8-at bytes (+ x 2)))]
        (i64_vec.push-ref!
          (&mut out)
          (layout.compiler-object-layout-u16-at bytes (+ x (+ 4 (* k 2))))))
      out)))

(define (assert-unwind
  [got : (& i64_vec.Vec)]
  [want : (& (__tl_dyn-array i64))]
  [cnt : i64]
  [what : (& str)]) : unit
  (test.assert-i64-eq (i64_vec.len got) cnt (string.copy what))
  (for [k (iterator.range 0 cnt)]
    (test.assert-i64-eq
      (i64_vec.get got k -1)
      (array-ref want k)
      (string.copy what))))

(test
  mir-leaf-win64-prologue-xdata-unwind-codes
  ;; Code slot = offset | (op | info << 4) << 8, in reverse prologue order.
  ;; UWOP_PUSH_NONVOL=0 (info=reg), UWOP_ALLOC_LARGE=1, UWOP_ALLOC_SMALL=2.
  (let
    [saved : (Array i64 8) (make-array i64 8)]
    (set! (array-ref saved 0) abi.compiler-reg-id-rbx)
    (set! (array-ref saved 1) abi.compiler-reg-id-r12)
    (set! (array-ref saved 2) abi.compiler-reg-id-rsi)
    ;; push rbx (1 byte) / push r12 (2) / push rsi (1) / sub $40,%rsp (4).
    (let
      [got (win64-prologue-unwind (& saved) 3 40)]
      [want : (__tl_dyn-array i64)
        (__tl_make-array
          1
          8
          4
          0
          (bit-or 8 (shl (bit-or 2 (shl 4 4)) 8))
          (bit-or 4 (shl (shl 6 4) 8))
          (bit-or 3 (shl (shl 12 4) 8))
          (bit-or 1 (shl (shl 3 4) 8)))]
      (assert-unwind
        (& got)
        (& want)
        8
        "Win64 pushes + small alloc unwind codes"))
    (set! (array-ref saved 1) abi.compiler-reg-id-r15)
    ;; push rbx (1) / push r15 (2) / movl $8192,%eax (5) / call __chkstk (5)
    ;; / sub %rax,%rsp (3): one ALLOC_LARGE (8192 / 8 in the next slot) at
    ;; the end of the 16-byte prologue.
    (let
      [got (win64-prologue-unwind (& saved) 2 8192)]
      [want : (__tl_dyn-array i64)
        (__tl_make-array
          1
          16
          4
          0
          (bit-or 16 (shl 1 8))
          1024
          (bit-or 3 (shl (shl 15 4) 8))
          (bit-or 1 (shl (shl 3 4) 8)))]
      (assert-unwind (& got) (& want) 8 "Win64 __chkstk unwind codes"))
    (set! (array-ref saved 2) abi.compiler-reg-id-rbp)
    ;; push rbx (1) / push r15 (2) / push rbp (1) / sub $40,%rsp (4): a
    ;; planned %rbp is a nonvolatile push like the others.
    (let
      [got (win64-prologue-unwind (& saved) 3 40)]
      [want : (__tl_dyn-array i64)
        (__tl_make-array
          1
          8
          4
          0
          (bit-or 8 (shl (bit-or 2 (shl 4 4)) 8))
          (bit-or 4 (shl (shl 5 4) 8))
          (bit-or 3 (shl (shl 15 4) 8))
          (bit-or 1 (shl (shl 3 4) 8)))]
      (assert-unwind (& got) (& want) 8 "Win64 %rbp push unwind codes"))
    ;; push rbp (1) / sub $160,%rsp (7) / leaq 112(%rsp),%rbp (5): anchored
    ;; frame emits FrameRegister=RBP(5), FrameOffset=7 (byte 117),
    ;; UWOP_SET_FPREG at 13, UWOP_ALLOC_LARGE 160 at 8, UWOP_PUSH_NONVOL rbp at 1.
    (let
      [sink (mir_obj.mir-data-sink-new true false)]
      [b (mir_obj.mir-fn-builder-new)]
      [got : i64_vec.Vec (i64_vec.new)]
      [only-rbp : (Array i64 8) (make-array i64 8)]
      (set! (array-ref only-rbp 0) abi.compiler-reg-id-rbp)
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_leaf.emit-prologue! (&mut b) true (& only-rbp) 1 false 160 true)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-lea-idx
        8
        0
        abi.compiler-reg-id-rbp
        abi.compiler-reg-id-rsp
        mir_obj.mir-no-reg
        0
        0
        112)
      (mir_obj.mir-fn-builder-set-seh! (&mut b) 1 160 b.instrs.len)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-ret
        0
        0
        0
        0
        0
        0
        0
        0)
      (mir_obj.mir-fn-builder-commit! sink "seh_anchored" false false 1 (& b))
      (let
        [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))]
        [bytes (& obj.bytes)]
        [x : i64 -1]
        (for [i
          (iterator.range 0 (layout.compiler-object-layout-u16-at bytes 2))]
          (when
            (string.is-string-prefix-at bytes ".xdata" (+ 20 (* i 40)))
            (set!
              x
              (layout.compiler-object-layout-u32-at
                bytes
                (+ 20 (+ (* i 40) 20))))))
        (test.assert-true
          (>= x 0)
          "Win64 anchored MIR object must carry .xdata")
        (for [k (iterator.range 0 4)]
          (i64_vec.push-ref!
            (&mut got)
            (layout.compiler-object-layout-u8-at bytes (+ x k))))
        (for [k
          (iterator.range 0 (layout.compiler-object-layout-u8-at bytes (+ x 2)))]
          (i64_vec.push-ref!
            (&mut got)
            (layout.compiler-object-layout-u16-at bytes (+ x (+ 4 (* k 2))))))
        (let
          [want : (__tl_dyn-array i64)
            (__tl_make-array
              1
              13
              4
              117
              (bit-or 13 (shl 3 8))
              (bit-or 8 (shl 1 8))
              20
              (bit-or 1 (shl (shl 5 4) 8)))]
          (assert-unwind
            (& got)
            (& want)
            8
            "Win64 anchored %rbp UWOP_SET_FPREG unwind codes"))))))

(test
  mir-leaf-entry-arg-move-cycles
  ;; 2-cycle: rdi(7) -> rsi(6), rsi(6) -> rdi(7)
  (let
    [params-arr (__tl_make-array ir.CompilerIrParam 2)]
    [refs (__tl_make-array bool 2)]
    [regs (__tl_make-array i64 2)]
    [b (mir_obj.mir-fn-builder-new)]
    (set!
      (array-ref params-arr 0)
      (ir.CompilerIrParam.Param "a" (ast.AstType.I64) 0))
    (set!
      (array-ref params-arr 1)
      (ir.CompilerIrParam.Param "b" (ast.AstType.I64) 1))
    (set! (array-ref refs 0) true)
    (set! (array-ref refs 1) true)
    (set! (array-ref regs 0) abi.compiler-reg-id-rsi)
    (set! (array-ref regs 1) abi.compiler-reg-id-rdi)
    (let
      [params (ir.CompilerIrParamSeq params-arr 2)]
      (test.assert-true
        (entry-arg-moves!
          (&mut b)
          (abi.CompilerRegTargetAbi.Linux)
          (& params)
          (& refs)
          (& regs))
        "2-cycle arg move must succeed")
      (test.assert-i64-eq
        b.instrs.len
        3
        "2-cycle must emit exactly 3 moves via a temp register")
      (let
        [clobber (fx.mir-clobbers (& b) 0 b.instrs.len)]
        (test.assert-true
          (!= (bit-and clobber (shl 1 abi.compiler-reg-id-rsi)) 0)
          "2-cycle clobber must include rsi")
        (test.assert-true
          (!= (bit-and clobber (shl 1 abi.compiler-reg-id-rdi)) 0)
          "2-cycle clobber must include rdi")
        (test.assert-true
          (!= (bit-and clobber (shl 1 abi.compiler-reg-id-rax)) 0)
          "2-cycle clobber must include temp reg rax"))))
  ;; 3-cycle: rdi(7) -> rsi(6), rsi(6) -> rdx(2), rdx(2) -> rdi(7)
  (let
    [params-arr (__tl_make-array ir.CompilerIrParam 3)]
    [refs (__tl_make-array bool 3)]
    [regs (__tl_make-array i64 3)]
    [b (mir_obj.mir-fn-builder-new)]
    (set!
      (array-ref params-arr 0)
      (ir.CompilerIrParam.Param "a" (ast.AstType.I64) 0))
    (set!
      (array-ref params-arr 1)
      (ir.CompilerIrParam.Param "b" (ast.AstType.I64) 1))
    (set!
      (array-ref params-arr 2)
      (ir.CompilerIrParam.Param "c" (ast.AstType.I64) 2))
    (set! (array-ref refs 0) true)
    (set! (array-ref refs 1) true)
    (set! (array-ref refs 2) true)
    (set! (array-ref regs 0) abi.compiler-reg-id-rsi)
    (set! (array-ref regs 1) abi.compiler-reg-id-rdx)
    (set! (array-ref regs 2) abi.compiler-reg-id-rdi)
    (let
      [params (ir.CompilerIrParamSeq params-arr 3)]
      (test.assert-true
        (entry-arg-moves!
          (&mut b)
          (abi.CompilerRegTargetAbi.Linux)
          (& params)
          (& refs)
          (& regs))
        "3-cycle arg move must succeed")
      (test.assert-i64-eq
        b.instrs.len
        4
        "3-cycle must emit exactly 4 moves via a temp register"))))

(test
  mir-leaf-ipra-summary-hook
  (let
    [scc-gp (__tl_make-array i64 1)]
    [scc-xmm (__tl_make-array i64 1)]
    [scc-fail (__tl_make-array bool 1)]
    [fn-seen (__tl_make-array bool 1)]
    [syms-cell (__tl_make-array (str_i64_map.with-capacity 2))]
    [scc-id (__tl_make-array i64 1)]
    [known (__tl_make-array bool 1)]
    [gp (__tl_make-array i64 1)]
    [xmm (__tl_make-array i64 1)]
    (let
      [ctx
        (unsafe
          (mir_ipra.mir-ipra-context-new
            (__tl_array-data scc-gp)
            (__tl_array-data scc-xmm)
            (__tl_array-data scc-fail)
            (__tl_array-data fn-seen)
            (__tl_array-data syms-cell)
            (__tl_array-data scc-id)
            (__tl_array-data known)
            (__tl_array-data gp)
            (__tl_array-data xmm)))]
      (mir_ipra.mir-ipra-record-function-summary! ctx 0 0 0x0041 0 false)
      (test.assert-true (array-ref fn-seen 0) "fn-seen must be marked true")
      (test.assert-i64-eq
        (array-ref scc-gp 0)
        0x0041
        "exact GP clobber mask must be recorded")
      (test.assert-i64-eq
        (array-ref scc-xmm 0)
        0
        "XMM clobber mask must stay 0")
      (test.assert-true
        (not (array-ref scc-fail 0))
        "fail-closed must stay false"))))

(test
  mir-leaf-linux-elf64-and-windows-coff64-object-and-execution-parity
  (let
    [src (leaf-parity-program-source)]
    ;; 1. Linux ELF64 build and native execution.
    (let
      [mir-elf-bytes : String ""]
      (match (test_support.compiler-backend-lower-source-for-target
        (string.copy (& src))
        (be_state.CompilerBackendTarget.Linux))
        [(Ok prog spans owner)
          (match (opt.optimize-program-with-spans-and-level (& prog) spans 2)
            [(Program opt-prog opt-spans)
              (let
                [pools (ast.ast-node-pool-reader-context-current)]
                [ps (profile_state.compiler-profile-state-new)]
                [bs-mir
                  (be_state.compiler-backend-state-new
                    (ci.intern-compat-state-capture-active))]
                (be_state.compiler-backend-state-set-opt-level! bs-mir 2)
                (be_state.compiler-backend-state-set-closed-link! bs-mir true)
                (let
                  [mir-out
                    (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                      bs-mir
                      pools
                      opt-prog
                      (be_state.CompilerBackendTarget.Linux)
                      (be_state.CompilerBackendMode.Scalar)
                      opt-spans
                      true
                      false
                      ps)
                      [(Ok u) u]
                      [(Err _) (io.panic "linux mir object emit failed")])]
                  [fn-count mir-out.fn-units.len]
                  [assembled
                    (unwrap-object
                      (mir_obj.mir-object-unit-assemble (& mir-out) false))]
                  (test.assert-true
                    (> fn-count 0)
                    "Linux -O2 MirObjectUnit must emit leaf functions directly via MIR")
                  ;; Verify ELF64 STT_FUNC + non-zero size for MIR-emitted leaf functions.
                  (let
                    [elf-arr
                      (buf.to-array
                        (buf.from-string (string.copy (& assembled.bytes))))]
                    [req
                      (elf_reader.ElfReadRequest
                        (elf_reader.ElfIdentity 1 2)
                        (elf_reader.default-limits))]
                    (match (elf_reader.read-object (& elf-arr) (& req))
                      [(ReadObject elf-obj)
                        (let
                          [found-func : i64 0]
                          (for [i
                            (iterator.range 0 (array-length elf-obj.symbols))]
                            (let
                              [sym (& (array-ref elf-obj.symbols i))]
                              [is-global?
                                (match (& sym.binding)
                                  [(Global) true]
                                  [_ false])]
                              [is-func?
                                (match (& sym.symbol-type)
                                  [(FunctionSymbol) true]
                                  [_ false])]
                              (when
                                (and
                                  is-global?
                                  is-func?
                                  (> sym.size (cast 0 : u64)))
                                (+= found-func 1))))
                          (test.assert-true
                            (>= found-func fn-count)
                            "ELF64 symbol table must carry STB_GLOBAL STT_FUNC non-zero sizes for MIR functions"))]
                      [(ReadFailed _) (io.panic "ELF64 object read failed")]))
                  (set! mir-elf-bytes assembled.bytes)
                  (lower.compiler-lower-arena-state-release!
                    (lower.compiler-lower-state-arenas owner))))])]
        [(Err diag) (io.panic (deref diag).message)])
      ;; Link both ELF64 objects to native executables and assert identical exit codes.
      (let
        [_mk (fs.mkdir-status "target")]
        [_mk2 (fs.mkdir-status "target/exp")]
        [_mk3 (fs.mkdir-status "target/exp/c260-live-mir-leaf")]
        [mir-obj-path "target/exp/c260-live-mir-leaf/leaf_parity_mir.o"]
        [mir-bin "target/exp/c260-live-mir-leaf/leaf_parity_mir.bin"]
        (match (io.try-write-file
          mir-obj-path
          (buf.str-as-bytes (& mir-elf-bytes)))
          [(OkIoUnit) unit]
          [(ErrIoUnit e) (io.panic (io.error-message e))])
        (match (elf_link.link
          mir-obj-path
          ""
          mir-bin
          (elf_link.compiler-link-origins)
          true)
          [(Linked) unit]
          [(Failed f) (io.panic f.message)])
        (when
          (cfg linux true false)
          (let
            [mir-rc (run-and-exit-code mir-bin)]
            (test.assert-i64-eq mir-rc 77 "exit code at -O2")))
        (let
          [_rm1 (fs.remove-file-status mir-bin)]
          [_rm3 (fs.remove-file-status mir-obj-path)]
          unit)))
    ;; 2. Windows COFF64 MIR build (both default .text and COMDAT function-sections).
    (for [fn-sec (iterator.range 0 2)]
      (match (test_support.compiler-backend-lower-source-for-target
        (string.copy (& src))
        (be_state.CompilerBackendTarget.Windows))
        [(Ok prog spans owner)
          (let
            [pools (ast.ast-node-pool-reader-context-current)]
            [ps (profile_state.compiler-profile-state-new)]
            [bs-win
              (be_state.compiler-backend-state-new
                (ci.intern-compat-state-capture-active))]
            (be_state.compiler-backend-state-set-opt-level! bs-win 2)
            (be_state.compiler-backend-state-set-function-sections!
              bs-win
              fn-sec)
            (let
              [win-out
                (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                  bs-win
                  pools
                  prog
                  (be_state.CompilerBackendTarget.Windows)
                  (be_state.CompilerBackendMode.Scalar)
                  spans
                  false
                  false
                  ps)
                  [(Ok u) u]
                  [(Err _) (io.panic "windows mir object emit failed")])]
              [fn-count win-out.fn-units.len]
              [assembled
                (unwrap-object
                  (mir_obj.mir-object-unit-assemble (& win-out) false))]
              (test.assert-true
                (>= fn-count 15)
                "Windows -O2 MirObjectUnit must emit leaf functions directly via MIR")
              (test.assert-true
                (> (string.string-length (& assembled.bytes)) 20)
                "Windows COFF64 object must be non-empty")
              ;; COFF header magic for AMD64 is 0x8664 little-endian: 0x64, 0x86.
              (test.assert-i64-eq
                (cast (string.string-ref (& assembled.bytes) 0) : i64)
                0x64
                "COFF64 machine low byte must be 0x64")
              (test.assert-i64-eq
                (cast (string.string-ref (& assembled.bytes) 1) : i64)
                0x86
                "COFF64 machine high byte must be 0x86")
              (lower.compiler-lower-arena-state-release!
                (lower.compiler-lower-state-arenas owner))))]
        [(Err _) (io.panic "windows mir lower failed")]))))

(test
  mir-leaf-1block-self-loop-and-o1-parity
  ;; 1. Direct 1-block MIR function ending in `Jmp 0` must assemble cleanly.
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [b (mir_obj.mir-fn-builder-new)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-alu-rr
      8
      mir_obj.mir-alu-add
      abi.compiler-reg-id-rdi
      abi.compiler-reg-id-rsi
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-jmp
      0
      0
      0
      0
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-commit!
      sink
      "_tl_self_loop_1blk"
      false
      false
      16
      (& b))
    (let
      [obj-unit (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      [assembled
        (unwrap-object (mir_obj.mir-object-unit-assemble (& obj-unit) false))]
      (test.assert-i64-eq
        obj-unit.fn-units.len
        1
        "1-block self-loop must commit 1 MIR function")
      (test.assert-true
        (> (string.string-length (& assembled.bytes)) 64)
        "1-block self-loop ELF64 object must assemble without OOB")))
  ;; 2. End-to-end `-O1` execution + crypto MIR routing + narrow Cast->bool.
  (let
    [src (leaf-parity-program-source)]
    [mir-elf-bytes : String ""]
    (match (test_support.compiler-backend-lower-source-for-target
      (string.copy (& src))
      (be_state.CompilerBackendTarget.Linux))
      [(Ok prog spans owner)
        (match (opt.optimize-program-with-spans-and-level (& prog) spans 1)
          [(Program opt-prog opt-spans)
            (let
              [pools (ast.ast-node-pool-reader-context-current)]
              [ps (profile_state.compiler-profile-state-new)]
              [bs-mir
                (be_state.compiler-backend-state-new
                  (ci.intern-compat-state-capture-active))]
              (be_state.compiler-backend-state-set-opt-level! bs-mir 1)
              (be_state.compiler-backend-state-set-closed-link! bs-mir true)
              (let
                [mir-out
                  (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                    bs-mir
                    pools
                    opt-prog
                    (be_state.CompilerBackendTarget.Linux)
                    (be_state.CompilerBackendMode.Scalar)
                    opt-spans
                    true
                    false
                    ps)
                    [(Ok u) u]
                    [(Err _) (io.panic "linux -O1 mir object emit failed")])]
                [fn-count mir-out.fn-units.len]
                [assembled
                  (unwrap-object
                    (mir_obj.mir-object-unit-assemble (& mir-out) false))]
                (test.assert-true
                  (>= fn-count 13)
                  "Linux -O1 MirObjectUnit must emit leaf functions directly via MIR")
                (test.assert-true
                  (not
                    (string.contains
                      (& mir-out.legacy-asm)
                      "leaf_not_u8_to_bool:"))
                  "leaf_not_u8_to_bool must route through MIR at -O1")
                (test.assert-true
                  (not
                    (string.contains
                      (& mir-out.legacy-asm)
                      "leaf_spin_self_loop:"))
                  "1-block self-loop must route through MIR cleanly at -O1")
                (test.assert-true
                  (not
                    (string.contains
                      (& mir-out.legacy-asm)
                      "stdlib_crypto_leaf_excluded_fn:"))
                  "crypto-prefixed leaf function must route through MIR at -O1")
                (set! mir-elf-bytes assembled.bytes)
                (lower.compiler-lower-arena-state-release!
                  (lower.compiler-lower-state-arenas owner))))])]
      [(Err diag) (io.panic (deref diag).message)])
    (let
      [_mk (fs.mkdir-status "target")]
      [_mk2 (fs.mkdir-status "target/exp")]
      [_mk3 (fs.mkdir-status "target/exp/c260-live-mir-leaf")]
      [mir-obj-path "target/exp/c260-live-mir-leaf/leaf_o1_mir.o"]
      [mir-bin "target/exp/c260-live-mir-leaf/leaf_o1_mir.bin"]
      (match (io.try-write-file
        mir-obj-path
        (buf.str-as-bytes (& mir-elf-bytes)))
        [(OkIoUnit) unit]
        [(ErrIoUnit e) (io.panic (io.error-message e))])
      (match (elf_link.link
        mir-obj-path
        ""
        mir-bin
        (elf_link.compiler-link-origins)
        true)
        [(Linked) unit]
        [(Failed f) (io.panic f.message)])
      (when
        (cfg linux true false)
        (let
          [mir-rc (run-and-exit-code mir-bin)]
          (test.assert-i64-eq mir-rc 77 "exit code at -O1")))
      (let
        [_rm1 (fs.remove-file-status mir-bin)]
        [_rm3 (fs.remove-file-status mir-obj-path)]
        unit))))

(test
  mir-leaf-ir-cast-to-bool-and-2const-cmp-and-1blk-loop
  ;; Build an IR program directly to exercise:
  ;; (a) `Cast (U8) (Bool)` after `UnOp BitNot` on `u8` (255 -> 0, 254 -> 1)
  ;; (b) 2-const `BinOp Eq (I64 256) (I64 0) (Bool)` (must use width 8, not width 1)
  ;; (c) `Select` with constant narrow arms
  ;; (d) 1-block self-loop with arg shuffle (`bcount` splits to 2 so `Jump` skips shuffle)
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [pools (ast.ast-node-pool-reader-context-current)]
    [ps (profile_state.compiler-profile-state-new)]
    [bs-mir
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (be_state.compiler-backend-state-set-opt-level! bs-mir 2)
    (let
      [f-cast-name (ci.intern "ir_cast_u8_bool")]
      [f-cmp-name (ci.intern "ir_two_const_cmp")]
      [f-loop-name (ci.intern "ir_1blk_shuffle_loop")]
      [f-main-name (ci.intern "main")]
      [l0 (ir.compiler-ir-label "entry")]
      [l1 (ir.compiler-ir-label "t")]
      [l2 (ir.compiler-ir-label "f")]
      ;; fn ir_cast_u8_bool(x: u8) -> i64:
      ;;   v1 = bit-not(v0) : u8
      ;;   v2 = cast(v1 : u8 -> bool)
      ;;   branch v2 ? t : f
      [pb1 (ir.compiler-ir-param-builder-with-capacity 1)]
      [ib1a (ir.compiler-ir-instr-builder-with-capacity 3)]
      [ib1b (ir.compiler-ir-instr-builder-with-capacity 1)]
      [ib1c (ir.compiler-ir-instr-builder-with-capacity 1)]
      [bb1 (ir.compiler-ir-block-builder-with-capacity 3)]
      ;; fn ir_two_const_cmp() -> i64:
      ;;   v0 = (256 == 0) : bool
      ;;   v1 = select(v0, 100, 7) : i64
      ;;   ret v1
      [ib2 (ir.compiler-ir-instr-builder-with-capacity 3)]
      [bb2 (ir.compiler-ir-block-builder-with-capacity 1)]
      ;; fn ir_1blk_shuffle_loop(a: i64, b: i64) -> i64:
      ;;   v2 = b - a; v0 = v2; jump entry
      [pb3 (ir.compiler-ir-param-builder-with-capacity 2)]
      [ib3 (ir.compiler-ir-instr-builder-with-capacity 3)]
      [bb3 (ir.compiler-ir-block-builder-with-capacity 1)]
      ;; fn main() -> i64: call ir_cast_u8_bool(255) + 10*ir_cast_u8_bool(254) + ir_two_const_cmp()
      ;; Expected: 0 + 10 + 7 = 17!
      [ib4 (ir.compiler-ir-instr-builder-with-capacity 7)]
      [bb4 (ir.compiler-ir-block-builder-with-capacity 1)]
      [fn-arr (__tl_make-array ir.CompilerIrFunction 4)]
      (ir.compiler-ir-param-builder-push!
        (&mut pb1)
        (ir.CompilerIrParam.Param "x" (ast.AstType.U8) 0))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib1a)
        (ir.CompilerIrInstr.UnOp
          1
          (ir.CompilerIrUnOp.BitNot)
          (ir.CompilerIrValue.Var 0)
          (ast.AstType.U8)))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib1a)
        (ir.ir-cast
          2
          (ir.CompilerIrValue.Var 1)
          (ast.AstType.U8)
          (ast.AstType.Bool)))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib1a)
        (ir.CompilerIrInstr.Branch (ir.CompilerIrValue.Var 2) l1 l2))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib1b)
        (ir.CompilerIrInstr.Return
          (ir.CompilerIrMaybeValue.Some (ir.CompilerIrValue.I64 1))))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib1c)
        (ir.CompilerIrInstr.Return
          (ir.CompilerIrMaybeValue.Some (ir.CompilerIrValue.I64 0))))
      (ir.compiler-ir-block-builder-push!
        (&mut bb1)
        (ir.CompilerIrBlock.Block l0 (ir.compiler-ir-instr-builder-to-seq ib1a)))
      (ir.compiler-ir-block-builder-push!
        (&mut bb1)
        (ir.CompilerIrBlock.Block l1 (ir.compiler-ir-instr-builder-to-seq ib1b)))
      (ir.compiler-ir-block-builder-push!
        (&mut bb1)
        (ir.CompilerIrBlock.Block l2 (ir.compiler-ir-instr-builder-to-seq ib1c)))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib2)
        (ir.ir-binop
          0
          (ir.CompilerIrBinOp.Eq)
          (ir.CompilerIrValue.I64 256)
          (ir.CompilerIrValue.I64 0)
          (ast.AstType.Bool)))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib2)
        (ir.ir-instr-select
          1
          (ir.CompilerIrValue.Var 0)
          (ir.CompilerIrValue.I64 100)
          (ir.CompilerIrValue.I64 7)
          0
          (ast.AstType.I64)))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib2)
        (ir.CompilerIrInstr.Return
          (ir.CompilerIrMaybeValue.Some (ir.CompilerIrValue.Var 1))))
      (ir.compiler-ir-block-builder-push!
        (&mut bb2)
        (ir.CompilerIrBlock.Block l0 (ir.compiler-ir-instr-builder-to-seq ib2)))
      (ir.compiler-ir-param-builder-push!
        (&mut pb3)
        (ir.CompilerIrParam.Param "a" (ast.AstType.I64) 0))
      (ir.compiler-ir-param-builder-push!
        (&mut pb3)
        (ir.CompilerIrParam.Param "b" (ast.AstType.I64) 1))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib3)
        (ir.ir-binop
          2
          (ir.CompilerIrBinOp.Sub)
          (ir.CompilerIrValue.Var 1)
          (ir.CompilerIrValue.Var 0)
          (ast.AstType.I64)))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib3)
        (ir.CompilerIrInstr.Mov 0 (ir.CompilerIrValue.Var 2) (ast.AstType.I64)))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib3)
        (ir.CompilerIrInstr.Jump l0))
      (ir.compiler-ir-block-builder-push!
        (&mut bb3)
        (ir.CompilerIrBlock.Block l0 (ir.compiler-ir-instr-builder-to-seq ib3)))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib4)
        (ir.ir-call
          0
          f-cast-name
          (ir.CompilerIrCallArgs.One (ir.CompilerIrValue.I64 255))
          (ast.AstType.I64)))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib4)
        (ir.ir-call
          1
          f-cast-name
          (ir.CompilerIrCallArgs.One (ir.CompilerIrValue.I64 254))
          (ast.AstType.I64)))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib4)
        (ir.ir-binop
          2
          (ir.CompilerIrBinOp.Mul)
          (ir.CompilerIrValue.Var 1)
          (ir.CompilerIrValue.I64 10)
          (ast.AstType.I64)))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib4)
        (ir.ir-call 3 f-cmp-name (ir.CompilerIrCallArgs.Nil) (ast.AstType.I64)))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib4)
        (ir.ir-binop
          4
          (ir.CompilerIrBinOp.Add)
          (ir.CompilerIrValue.Var 0)
          (ir.CompilerIrValue.Var 2)
          (ast.AstType.I64)))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib4)
        (ir.ir-binop
          5
          (ir.CompilerIrBinOp.Add)
          (ir.CompilerIrValue.Var 4)
          (ir.CompilerIrValue.Var 3)
          (ast.AstType.I64)))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib4)
        (ir.CompilerIrInstr.Return
          (ir.CompilerIrMaybeValue.Some (ir.CompilerIrValue.Var 5))))
      (ir.compiler-ir-block-builder-push!
        (&mut bb4)
        (ir.CompilerIrBlock.Block l0 (ir.compiler-ir-instr-builder-to-seq ib4)))
      (set!
        (array-ref fn-arr 0)
        (ir.CompilerIrFunction.Function
          f-cast-name
          (ir.compiler-ir-param-builder-to-seq pb1)
          (ast.AstType.I64)
          3
          (ir.compiler-ir-block-builder-to-list bb1)
          (ir.CompilerIrFunctionAbi.Ordinary)
          false))
      (set!
        (array-ref fn-arr 1)
        (ir.CompilerIrFunction.Function
          f-cmp-name
          (ir.compiler-ir-param-seq-empty)
          (ast.AstType.I64)
          2
          (ir.compiler-ir-block-builder-to-list bb2)
          (ir.CompilerIrFunctionAbi.Ordinary)
          false))
      (set!
        (array-ref fn-arr 2)
        (ir.CompilerIrFunction.Function
          f-loop-name
          (ir.compiler-ir-param-builder-to-seq pb3)
          (ast.AstType.I64)
          3
          (ir.compiler-ir-block-builder-to-list bb3)
          (ir.CompilerIrFunctionAbi.Ordinary)
          false))
      (set!
        (array-ref fn-arr 3)
        (ir.CompilerIrFunction.Function
          f-main-name
          (ir.compiler-ir-param-seq-empty)
          (ast.AstType.I64)
          6
          (ir.compiler-ir-block-builder-to-list bb4)
          (ir.CompilerIrFunctionAbi.Ordinary)
          false))
      (let
        [prog
          (ir.CompilerIrProgram.Program
            (ir.compiler-ir-global-seq-empty)
            (ir.CompilerIrFunctionSeq fn-arr 4)
            (ir.compiler-ir-extern-seq-empty)
            (ir.CompilerIrReturnStorageAuthority.None))]
        [mir-out
          (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
            bs-mir
            pools
            prog
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendMode.Scalar)
            (ir.compiler-source-spans-empty)
            true
            false
            ps)
            [(Ok u) u]
            [(Err _) (io.panic "direct IR mir emit failed")])]
        [assembled
          (unwrap-object (mir_obj.mir-object-unit-assemble (& mir-out) false))]
        (test.assert-i64-eq
          mir-out.fn-units.len
          10
          "all 3 leaf IR functions plus main, the entry, two memory helpers and three thread functions must emit via MIR")
        (let
          [_mk (fs.mkdir-status "target")]
          [_mk2 (fs.mkdir-status "target/exp")]
          [_mk3 (fs.mkdir-status "target/exp/c260-live-mir-leaf")]
          [obj-path "target/exp/c260-live-mir-leaf/leaf_ir_regress.o"]
          [bin-path "target/exp/c260-live-mir-leaf/leaf_ir_regress.bin"]
          (match (io.try-write-file
            obj-path
            (buf.str-as-bytes (& assembled.bytes)))
            [(OkIoUnit) unit]
            [(ErrIoUnit e) (io.panic (io.error-message e))])
          (match (elf_link.link
            obj-path
            ""
            bin-path
            (elf_link.compiler-link-origins)
            true)
            [(Linked) unit]
            [(Failed f) (io.panic f.message)])
          (when
            (cfg linux true false)
            (let
              [rc (run-and-exit-code bin-path)]
              (test.assert-i64-eq
                rc
                17
                "Cast u8->bool after bit-not (255->0, 254->1) + 2-const cmp (256==0 -> false) must yield 17")))
          (let
            [_rm1 (fs.remove-file-status bin-path)]
            [_rm2 (fs.remove-file-status obj-path)]
            unit))))))

(define (leaf-folding-program-source) : String
  "
(define g_seed : i64 17)
(define g_mask_a : i64 0x0f0f0f0f0f0f0f0f)
(define g_mask_b : i64 0x00ff00ff00ff00ff)
(define g_mask_c : i64 0x3333333333333333)

(defstruct FoldRec
  (a i32)
  (b u32)
  (c i64)
  (d i64)
  (e i64)
  (f i64)
  (g i32)
  (h i32))

;; Exercises Gep+Load+Cast, Gep+Load+Alu, BitAnd 0xffffffff/0xff/0xffff,
;; and redundant 32-bit extension elision.
(define (leaf_fold_fields [r : (& FoldRec)]) : i64
  (let [a : i64 (cast r.a : i64)]
       [b : i64 (cast (bit-and r.b (cast 0x1f : u32)) : i64)]
       [lo : i64 (bit-and r.c 0xffffffff)]
       [by : i64 (bit-and r.d 0xff)]
       [hw : i64 (bit-and r.e 0xffff)]
       [x : i64 (bit-xor a r.f)]
    (+ (+ (+ x b) lo) (+ by hw))))

;; Exercises Gep+Load+Cmp+Branch (both imm and reg, signed and unsigned).
(define (leaf_fold_cmp [r : (& FoldRec)] [lim : i32]) : i64
  (if (<= r.a (cast 0 : i32))
    1
    (if (>= r.g lim)
      2
      (if (< lim r.h)
        3
        4))))

;; Exercises Global scalar memory-operand ALU (`andq sym(%rip), %reg`).
(define (leaf_global_alu [x : i64] [y : i64]) : i64
  (let [a (bit-and x g_mask_a)]
       [b (bit-and y g_mask_b)]
       [c (bit-and (+ x y) g_mask_c)]
       [d (bit-xor (bit-and (shl x 3) g_mask_a) (bit-and (shr y 2) g_mask_b))]
    (+ (+ a b) (+ c d))))

;; Exercises SIB indexed Gep+Load and Gep+Store.
(define (leaf_sib_mem [p : (MutPtr i64)] [idx : i64] [v : i64]) : i64
  (unsafe
    (let [q (ptr-offset p idx)]
      (ptr-write! q (+ v 7))
      (let [v1 (ptr-read q)]
           [q2 (ptr-offset p (+ idx 1))]
        (ptr-write! q2 (+ v1 11))
        (+ v1 (ptr-read q2))))))

;; Exercises contiguous zero-store coalescing (48 bytes -> xorps + 3x movups).
(define (leaf_zero_rec) : FoldRec
  (FoldRec (cast 0 : i32) (cast 0 : u32) 0 0 0 0 (cast 0 : i32) (cast 0 : i32)))

(define (main) : i64
  (let [s (unsafe (ptr-read (ptr-cast (ptr-addr-of g_seed) : (Ptr i64))))]
    (when (= s 999999)
      (set! g_mask_a (+ g_mask_a 1))
      (set! g_mask_b (+ g_mask_b 1))
      (set! g_mask_c (+ g_mask_c 1)))
    (let [z : FoldRec (leaf_zero_rec)]
         [z2 : FoldRec (leaf_zero_rec)]
         [r : FoldRec (FoldRec (cast s : i32) (cast (+ s 38) : u32) (+ s 0x100000000) (+ s 0x1234) (+ s 0x10002) (+ s 10) (cast 3 : i32) (cast 9 : i32))]
         [buf : (Array i64 8) (make-array i64 8)]
         [p : (MutPtr i64) (unsafe (ptr-cast (__tl_array-data buf) : (MutPtr i64)))]
         [f1 (+ (leaf_fold_fields (& r)) (leaf_fold_fields (& z2)))]
         [f2 (+ (leaf_fold_cmp (& r) (cast 4 : i32)) (leaf_fold_cmp (& z) (cast 4 : i32)))]
         [f4 (+ (leaf_global_alu (+ s 0x11111111) (+ s 0x22222222))
                (leaf_global_alu (+ s 0x33333333) (+ s 0x44444444)))]
         [f5 (+ (leaf_sib_mem p 1 (+ s 15)) (leaf_sib_mem p 3 (+ s 25)))]
         [zsum (+ (+ (cast z.a : i64) z.c) (+ z.d (+ z.e (+ z.f (+ (cast z.g : i64) (cast z.h : i64))))))]
      (bit-and (+ (+ f1 f2) (+ (+ f4 f5) zsum)) 127))))
")

(test
  mir-leaf-codegen-folding-and-zero-coalesce-parity
  ;; Verify mir-pack-disp-imm / unpack round-trip and clobber-xmm tracking.
  (let
    [packed-neg (mir_obj.mir-pack-disp-imm -16 -1)]
    [packed-pos (mir_obj.mir-pack-disp-imm 0x128 0)]
    (test.assert-i64-eq
      (mir_obj.mir-unpack-disp packed-neg)
      -16
      "negative disp unpack")
    (test.assert-i64-eq
      (mir_obj.mir-unpack-imm packed-neg 8)
      -1
      "negative imm64 unpack")
    (test.assert-i64-eq
      (mir_obj.mir-unpack-disp packed-pos)
      0x128
      "positive disp unpack")
    (test.assert-i64-eq
      (mir_obj.mir-unpack-imm packed-pos 4)
      0
      "zero imm32 unpack"))
  (let
    [b (mir_obj.mir-fn-builder-new)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-xorps-zero
      16
      0
      4
      0
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-store-xmm
      16
      0
      0
      7
      4
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-ret
      0
      0
      0
      0
      0
      0
      0
      0)
    (test.assert-i64-eq
      (bit-and (fx.mir-clobbers (& b) 0 b.instrs.len) 0x0fc7)
      0
      "xorps+movups must not clobber GP")
    (test.assert-i64-eq
      (shr (fx.mir-clobbers (& b) 0 b.instrs.len) 16)
      16
      "xorps %xmm4 must report xmm4 clobber bit"))
  ;; End-to-end compile (Linux ELF64 + Windows COFF64) and execution.
  (let
    [src (leaf-folding-program-source)]
    [mir-elf-bytes : String ""]
    (match (test_support.compiler-backend-lower-source-for-target
      (string.copy (& src))
      (be_state.CompilerBackendTarget.Linux))
      [(Ok prog spans owner)
        (match (opt.optimize-program-with-spans-and-level (& prog) spans 2)
          [(Program opt-prog opt-spans)
            (let
              [pools (ast.ast-node-pool-reader-context-current)]
              [ps (profile_state.compiler-profile-state-new)]
              [bs-mir
                (be_state.compiler-backend-state-new
                  (ci.intern-compat-state-capture-active))]
              (be_state.compiler-backend-state-set-opt-level! bs-mir 2)
              (be_state.compiler-backend-state-set-closed-link! bs-mir true)
              (let
                [mir-lin
                  (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                    bs-mir
                    pools
                    opt-prog
                    (be_state.CompilerBackendTarget.Linux)
                    (be_state.CompilerBackendMode.Scalar)
                    opt-spans
                    true
                    false
                    ps)
                    [(Ok u) u]
                    [(Err _) (io.panic "linux mir folding emit failed")])]
                [fn-cnt mir-lin.fn-units.len]
                [obj-lin
                  (unwrap-object
                    (mir_obj.mir-object-unit-assemble (& mir-lin) false))]
                (test.assert-true
                  (>= fn-cnt 6)
                  "all 5 leaf folding/coalesce functions must emit via MIR")
                (let
                  [has-xorps : bool false]
                  [has-alu-sym : bool false]
                  [has-cmp-m : bool false]
                  (for [i (iterator.range 0 mir-lin.fn-instrs.len)]
                    (let
                      [op : i64
                        (cast (array-ref mir-lin.fn-instrs.slots i).op : i64)]
                      (when
                        (= op mir_obj.mir-op-xorps-zero)
                        (set! has-xorps true))
                      (when
                        (= op mir_obj.mir-op-alu-rm-sym)
                        (set! has-alu-sym true))
                      (when
                        (or
                          (= op mir_obj.mir-op-cmp-mr)
                          (= op mir_obj.mir-op-cmp-mi))
                        (set! has-cmp-m true))))
                  (test.assert-true
                    has-xorps
                    "leaf_zero_rec must trigger SSE zero-store coalescing")
                  (test.assert-true
                    has-alu-sym
                    "leaf_global_alu must trigger Global memory-operand ALU")
                  (test.assert-true
                    has-cmp-m
                    "leaf_fold_cmp must trigger Gep+Load+Cmp folding"))
                (set! mir-elf-bytes obj-lin.bytes)
                (lower.compiler-lower-arena-state-release!
                  (lower.compiler-lower-state-arenas owner))))])]
      [(Err diag) (io.panic (deref diag).message)])
    (match (test_support.compiler-backend-lower-source-for-target
      (string.copy (& src))
      (be_state.CompilerBackendTarget.Windows))
      [(Ok prog spans owner)
        (match (opt.optimize-program-with-spans-and-level (& prog) spans 2)
          [(Program opt-prog opt-spans)
            (let
              [pools (ast.ast-node-pool-reader-context-current)]
              [ps (profile_state.compiler-profile-state-new)]
              [bs-win
                (be_state.compiler-backend-state-new
                  (ci.intern-compat-state-capture-active))]
              (be_state.compiler-backend-state-set-opt-level! bs-win 2)
              (let
                [mir-win
                  (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                    bs-win
                    pools
                    opt-prog
                    (be_state.CompilerBackendTarget.Windows)
                    (be_state.CompilerBackendMode.Scalar)
                    opt-spans
                    true
                    false
                    ps)
                    [(Ok u) u]
                    [(Err _) (io.panic "windows mir folding emit failed")])]
                [obj-win
                  (unwrap-object
                    (mir_obj.mir-object-unit-assemble (& mir-win) false))]
                (test.assert-true
                  (> (string.string-length (& obj-win.bytes)) 64)
                  "Windows COFF64 object with folding+xorps/movups must assemble")
                (lower.compiler-lower-arena-state-release!
                  (lower.compiler-lower-state-arenas owner))))])]
      [(Err diag) (io.panic (deref diag).message)])
    (let
      [_mk (fs.mkdir-status "target")]
      [_mk2 (fs.mkdir-status "target/exp")]
      [_mk3 (fs.mkdir-status "target/exp/c260-live-mir-leaf")]
      [mir-obj-path "target/exp/c260-live-mir-leaf/leaf_fold_mir.o"]
      [mir-bin "target/exp/c260-live-mir-leaf/leaf_fold_mir.bin"]
      (match (io.try-write-file
        mir-obj-path
        (buf.str-as-bytes (& mir-elf-bytes)))
        [(OkIoUnit) unit]
        [(ErrIoUnit e) (io.panic (io.error-message e))])
      (match (elf_link.link
        mir-obj-path
        ""
        mir-bin
        (elf_link.compiler-link-origins)
        true)
        [(Linked) unit]
        [(Failed f) (io.panic f.message)])
      (when
        (cfg linux true false)
        (let
          [mir-rc (run-and-exit-code mir-bin)]
          (test.assert-i64-eq mir-rc 37 "exit code at -O2")))
      (let
        [_rm1 (fs.remove-file-status mir-bin)]
        [_rm3 (fs.remove-file-status mir-obj-path)]
        unit))))

(test
  mir-framed-calls-phi-alloc-tailcall-and-win64-seh-parity
  (let
    [src
      "(define g_counter : i64 5)
(define (cold-helper [x : i64]) (:cold) : i64
  (set! g_counter (+ g_counter x))
  (+ g_counter 1))
(define (sum8 [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64] [h : i64]) (:cold) : i64
  (+ (+ (+ a b) (+ c d)) (+ (+ e f) (+ g h))))
(define (tail-swap8 [n : i64] [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64]) : i64
  (if (<= n 0)
    (sum8 a b c d e f g 3)
    (tail-swap8 (- n 1) b c d e f g a)))
(define (phi-loop [n : i64]) (:cold) : i64
  (let [a : i64 1] [b : i64 2] [i : i64 0]
    (while (< i n)
      (let [na : i64 b] [nb : i64 (+ a b)]
        (set! a na)
        (set! b nb)
        (set! i (+ i 1))))
    (if (= (bit-and a 1) 0) (+ a 3) (+ b 1))))
(define (mutate-ptr [p : (&mut i64)] [delta : i64]) (:cold) : i64
  (let [cur : i64 (deref p)]
    (set! (deref p) (+ cur delta))
    (deref p)))
(define (alloc-and-call [x : i64]) (:cold) : i64
  (let [local : i64 x]
    (let [r : i64 (mutate-ptr (&mut local) 7)]
      (+ r local))))
(define (seven) (:cold) : i64 7)
(define (call-thunk [f : (-> i64)] [x : i64]) (:cold) : i64 (+ (f) x))
(define (pass-fn [x : i64]) (:cold) : i64 (call-thunk seven x))
(define (live-across-calls [x : i64]) : i64
  (let [a : i64 (+ x 1)]
    [b : i64 (+ x 2)]
    [c : i64 (+ x 3)]
    [d : i64 (+ x 4)]
    [e : i64 (+ x 5)]
    [f : i64 (+ x 6)]
    [r1 : i64 (cold-helper a)]
    [r2 : i64 (tail-swap8 3 a b c d e f r1)]
    [r3 : i64 (phi-loop 6)]
    [r4 : i64 (alloc-and-call b)]
    [r5 : i64 (pass-fn c)]
    (bit-and (+ r1 (+ r2 (+ r3 (+ r4 (+ r5 (+ c (+ d (+ e f)))))))) 127)))
(define (main) : i64
  (live-across-calls 4))
"]
    (for [opt-lvl (iterator.range 1 3)]
      (let
        [mir-elf-bytes : String ""]
        (match (test_support.compiler-backend-lower-source-for-target
          (string.copy (& src))
          (be_state.CompilerBackendTarget.Linux))
          [(Ok prog spans owner)
            (match (opt.optimize-program-with-spans-and-level
              (& prog)
              spans
              opt-lvl)
              [(Program opt-prog opt-spans)
                (let
                  [pools (ast.ast-node-pool-reader-context-current)]
                  [ps (profile_state.compiler-profile-state-new)]
                  [bs-mir
                    (be_state.compiler-backend-state-new
                      (ci.intern-compat-state-capture-active))]
                  (be_state.compiler-backend-state-set-opt-level!
                    bs-mir
                    opt-lvl)
                  (let
                    [mir-lin
                      (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                        bs-mir
                        pools
                        opt-prog
                        (be_state.CompilerBackendTarget.Linux)
                        (be_state.CompilerBackendMode.Scalar)
                        opt-spans
                        true
                        false
                        ps)
                        [(Ok u) u]
                        [(Err _) (io.panic "linux mir framed emit failed")])]
                    [fn-cnt mir-lin.fn-units.len]
                    [obj-mir
                      (unwrap-object
                        (mir_obj.mir-object-unit-assemble (& mir-lin) false))]
                    (if (= opt-lvl 1)
                      (test.assert-true
                        (>= fn-cnt 14)
                        "framed/calling/phi/alloc/tailcall/indirect functions plus main, the entry and two memory helpers must route through -O1 MIR")
                      (test.assert-i64-eq
                        fn-cnt
                        16
                        "-O2 routes the framed, indirect-call functions, the entry of `seven` as a value, main, the program entry, two memory helpers and three thread functions through MIR"))
                    (set! mir-elf-bytes obj-mir.bytes)
                    (lower.compiler-lower-arena-state-release!
                      (lower.compiler-lower-state-arenas owner))))])]
          [(Err diag) (io.panic (deref diag).message)])
        (match (test_support.compiler-backend-lower-source-for-target
          (string.copy (& src))
          (be_state.CompilerBackendTarget.Windows))
          [(Ok prog spans owner)
            (match (opt.optimize-program-with-spans-and-level
              (& prog)
              spans
              opt-lvl)
              [(Program opt-prog opt-spans)
                (let
                  [pools (ast.ast-node-pool-reader-context-current)]
                  [ps (profile_state.compiler-profile-state-new)]
                  [bs-win
                    (be_state.compiler-backend-state-new
                      (ci.intern-compat-state-capture-active))]
                  (be_state.compiler-backend-state-set-opt-level!
                    bs-win
                    opt-lvl)
                  (let
                    [mir-win
                      (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                        bs-win
                        pools
                        opt-prog
                        (be_state.CompilerBackendTarget.Windows)
                        (be_state.CompilerBackendMode.Scalar)
                        opt-spans
                        true
                        false
                        ps)
                        [(Ok u) u]
                        [(Err _) (io.panic "windows mir framed emit failed")])]
                    [win-cnt mir-win.fn-units.len]
                    [obj-win
                      (unwrap-object
                        (mir_obj.mir-object-unit-assemble (& mir-win) false))]
                    (test.assert-true
                      (if (= opt-lvl 1)
                        (>= win-cnt 16)
                        (= win-cnt 18))
                      "Win64 -O2 routes the framed, indirect-call functions, the entry of `seven` as a value, main, seven helpers and the stack probe through MIR")
                    (test.assert-true
                      (string.contains (& obj-win.bytes) ".pdata")
                      "Win64 framed COFF64 must emit .pdata")
                    (test.assert-true
                      (string.contains (& obj-win.bytes) ".xdata")
                      "Win64 framed COFF64 must emit .xdata")
                    (lower.compiler-lower-arena-state-release!
                      (lower.compiler-lower-state-arenas owner))))])]
          [(Err diag) (io.panic (deref diag).message)])
        (when
          (cfg linux true false)
          (let
            [_mk (fs.mkdir-status "target")]
            [_mk2 (fs.mkdir-status "target/exp")]
            [_mk3 (fs.mkdir-status "target/exp/c288")]
            [mir-o "target/exp/c288/framed_mir.o"]
            [mir-bin "target/exp/c288/framed_mir.bin"]
            (match (io.try-write-file
              mir-o
              (buf.str-as-bytes (& mir-elf-bytes)))
              [(OkIoUnit) unit]
              [(ErrIoUnit e) (io.panic (io.error-message e))])
            (match (elf_link.link
              mir-o
              ""
              mir-bin
              (elf_link.compiler-link-origins)
              true)
              [(Linked) unit]
              [(Failed f) (io.panic f.message)])
            (let
              [mir-rc (run-and-exit-code mir-bin)]
              (test.assert-i64-eq mir-rc 51 "exit code"))
            (let
              [_r1 (fs.remove-file-status mir-bin)]
              [_r3 (fs.remove-file-status mir-o)]
              unit)))))))

(defstruct MirFnShape
  (found bool)
  (jmp-only-blocks i64)
  (addr-arith i64)
  (calls i64)
  (pushes i64)
  (tail-jmps i64))

;; Describe the MIR function of `u` whose symbol contains `needle`: its blocks
;; that only `jmp`, its add/lea instructions, its direct calls, its pushes and
;; its direct tail jumps.
(define (unit-fn-shape [u : (& mir_obj.MirObjectUnit)] [needle : (& str)]) : MirFnShape
  (let
    [shape : MirFnShape (MirFnShape false 0 0 0 0 0)]
    (for [fi (iterator.range 0 u.fn-units.len)]
      (let
        [bstart : i64 (array-ref u.fn-units.slots fi).block-start]
        [bcount : i64 (array-ref u.fn-units.slots fi).block-count]
        [istart : i64 (array-ref u.fn-units.slots fi).instr-start]
        [ilen : i64 (array-ref u.fn-units.slots fi).instr-len]
        (when
          (string.contains (& (array-ref u.fn-units.slots fi).symbol) needle)
          (set! shape.found true)
          (for [bi (iterator.range 0 bcount)]
            (let
              [k : i64 (+ bstart bi)]
              [lo : i64 (array-ref u.fn-block-starts.slots k)]
              [hi : i64
                (if (< (+ bi 1) bcount)
                  (array-ref u.fn-block-starts.slots (+ k 1))
                  (+ istart ilen))]
              (when
                (and
                  (= (- hi lo) 1)
                  (=
                    (cast (array-ref u.fn-instrs.slots lo).op : i64)
                    mir_obj.mir-op-jmp))
                (+= shape.jmp-only-blocks 1))))
          (for [ii (iterator.range istart (+ istart ilen))]
            (let
              [op : i64 (cast (array-ref u.fn-instrs.slots ii).op : i64)]
              (when
                (or
                  (= op mir_obj.mir-op-alu-ri)
                  (= op mir_obj.mir-op-alu-rr)
                  (= op mir_obj.mir-op-lea-idx))
                (+= shape.addr-arith 1))
              (when (= op mir_obj.mir-op-call-sym) (+= shape.calls 1))
              (when (= op mir_obj.mir-op-push-r) (+= shape.pushes 1))
              (when (= op mir_obj.mir-op-jmp-sym) (+= shape.tail-jmps 1)))))))
    shape))

;; The shape of function `needle` of `src`, built for Linux at `opt-lvl`.
(define (src-fn-shape [src : (& str)] [opt-lvl : i64] [needle : (& str)]) : MirFnShape
  (match (test_support.compiler-backend-lower-source-for-target
    (string.copy src)
    (be_state.CompilerBackendTarget.Linux))
    [(Ok prog spans owner)
      (match (opt.optimize-program-with-spans-and-level (& prog) spans opt-lvl)
        [(Program opt-prog opt-spans)
          (let
            [pools (ast.ast-node-pool-reader-context-current)]
            [ps (profile_state.compiler-profile-state-new)]
            [bs-mir
              (be_state.compiler-backend-state-new
                (ci.intern-compat-state-capture-active))]
            (be_state.compiler-backend-state-set-opt-level! bs-mir opt-lvl)
            (let
              [u
                (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                  bs-mir
                  pools
                  opt-prog
                  (be_state.CompilerBackendTarget.Linux)
                  (be_state.CompilerBackendMode.Scalar)
                  opt-spans
                  true
                  false
                  ps)
                  [(Ok u) u]
                  [(Err _) (io.panic "mir emit failed")])]
              [shape : MirFnShape (unit-fn-shape (& u) needle)]
              (lower.compiler-lower-arena-state-release!
                (lower.compiler-lower-state-arenas owner))
              shape))])]
    [(Err diag) (io.panic (deref diag).message)]))

(test
  mir-add-index-folds-into-gep-displacement
  ;; `(+ i 3)` used only as the Gep index becomes the load displacement
  ;; (`movzbl 3(%rdi,%rsi)`): no add or lea is left in the function.
  (let
    [src
      "(define g_buf : (Array u8 16) (make-array u8 16))
(define g_seed : i64 3)
(define (gep_add_disp [p : (Ptr u8)] [i : i64]) : u8
  (unsafe (ptr-read (ptr-offset p (+ i 3)))))
(define (apply_gep [f : (-> (Ptr u8) i64 u8)] [p : (Ptr u8)] [i : i64]) (:cold) : u8
  (f p i))
(define (main) : i64
  (let [s (unsafe (ptr-read (ptr-cast (ptr-addr-of g_seed) : (Ptr i64))))]
       [p : (Ptr u8) (unsafe (ptr-cast (ptr-addr-of g_buf) : (Ptr u8)))]
    (cast (apply_gep gep_add_disp p s) : i64)))
"]
    (for [opt-lvl (iterator.range 1 3)]
      (let
        [shape : MirFnShape (src-fn-shape src opt-lvl "gep_add_disp")]
        (test.assert-true shape.found "gep_add_disp must emit via MIR")
        (test.assert-i64-eq
          shape.addr-arith
          0
          "add+gep must fold into the access displacement")))))

(test
  mir-frame-addresses-keep-tail-calls-and-skip-saves
  ;; `pick_r`: the sret temp of the `match` arm escapes only to its own call,
  ;; which no path takes to the other arm, so that arm still forwards this
  ;; frame's result pointer as a tail `jmp`. `neg_tail`: the address `bump`
  ;; gets reaches the later tail call, which keeps its frame (call, ret).
  ;; `depth_r`: the temp's address, live across the self call, is formed off
  ;; %rsp again instead of taking a callee-saved register of its own.
  (let
    [src
      "(defenum R
  (Ok i64 i64 i64)
  (Err i64))
(define g_n : i64 3)
(define (leaf_r [n : i64]) (:cold) : R
  (if (< n 0) (Err n) (Ok n (+ n 1) (+ n 2))))
(define (side [x : i64]) (:cold) : i64 (* x 3))
(define (bump [p : (&mut i64)]) (:cold) : unit (set! (deref p) (+ (deref p) 1)))
(define (pick_r [k : i64] [n : i64]) (:cold) : R
  (if (= k 0)
    (leaf_r n)
    (match (leaf_r n)
      [(Ok a b c) (Ok (side c) b a)]
      [(Err e) (Err e)])))
(define (neg_tail [x : i64]) : i64
  (let [local : i64 x]
    (bump (&mut local))
    (side local)))
(define (depth_r [n : i64]) : R
  (if (<= n 0)
    (Ok n 2 3)
    (match (depth_r (- n 1))
      [(Ok a b c) (Ok c b (+ a 1))]
      [(Err e) (Err e)])))
(define (main) : i64
  (let [r : R (pick_r g_n 4)] [s : R (depth_r g_n)]
    (+ (neg_tail g_n)
       (+ (match r [(Ok a _ _) a] [(Err e) e]) (match s [(Ok a _ _) a] [(Err e) e])))))
"]
    [pick : MirFnShape (src-fn-shape src 2 "pick_r")]
    [neg : MirFnShape (src-fn-shape src 2 "neg_tail")]
    [depth : MirFnShape (src-fn-shape src 2 "depth_r")]
    (test.assert-true
      (and pick.found neg.found depth.found)
      "all three emit via MIR")
    (test.assert-i64-eq pick.tail-jmps 1 "pick_r keeps its tail jmp")
    (test.assert-i64-eq
      neg.tail-jmps
      0
      "an escaped local keeps neg_tail's frame")
    (test.assert-i64-eq neg.calls 2 "neg_tail calls bump and side")
    (test.assert-i64-eq depth.pushes 1 "depth_r saves only the result pointer")))

;; One function with a mixed Phi and `main`. The entry must use the front end's
;; builtin symbol ID, which the IR text reader cannot express.
(define (mixed-phi-object
  [state : be_state.CompilerBackendState]
  [target : be_state.CompilerBackendTarget]) : mir_obj.MirObjectUnit
  (let
    [fns (__tl_make-array ir.CompilerIrFunction 2)]
    (set!
      (array-ref fns 0)
      (irt.func
        "function @ir_phi_edge(a=%0:i64, b=%1:i64) -> i64 vars 3 {
         entry:
           %2 = lt %0, %1 : i64
           branch %2, merge, other
         other:
           jump merge
         merge:
           %0 = phi [%0, entry], [%1, other] : i64
           return %0
         }"))
    (set!
      (array-ref fns 1)
      (ir.CompilerIrFunction.Function
        cbi.compiler-builtin-id-fix-main
        (ir.compiler-ir-param-seq-empty)
        (ast.AstType.I64)
        1
        (irt.blocks "entry:\n  return 0")
        (ir.CompilerIrFunctionAbi.Ordinary)
        false))
    (be_state.compiler-backend-state-set-opt-level! state 1)
    (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
      state
      (ast.ast-node-pool-reader-context-current)
      (ir.CompilerIrProgram.Program
        (ir.compiler-ir-global-seq-empty)
        (ir.CompilerIrFunctionSeq fns 2)
        (ir.compiler-ir-extern-seq-empty)
        (ir.CompilerIrReturnStorageAuthority.None))
      target
      (be_state.CompilerBackendMode.Scalar)
      (ir.compiler-source-spans-empty)
      true
      false
      (profile_state.compiler-profile-state-new))
      [(Ok u) u]
      [(Err diag) (io.panic (deref diag).message)])))

(test
  mir-coalesced-phi-edge-branches-without-trampoline
  ;; The entry -> merge edge moves nothing and branches directly to merge.
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [state
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [u (mixed-phi-object state (be_state.CompilerBackendTarget.Linux))]
    [shape (unit-fn-shape (& u) "ir_phi_edge")]
    (test.assert-true shape.found "ir_phi_edge must emit via -O1 MIR")
    (test.assert-i64-eq
      shape.jmp-only-blocks
      0
      "a coalesced phi edge must not get a jmp-only trampoline")
    (backend.compiler-backend-state-release-final-arenas! state)))

(test
  mir-o1-executable-tail-with-mir-main
  (cbi.compiler-builtin-initialize-for-parse!)
  (for [i (iterator.range 0 2)]
    (let
      [target : be_state.CompilerBackendTarget
        (if (= i 0)
          (be_state.CompilerBackendTarget.Linux)
          (be_state.CompilerBackendTarget.Windows))]
      [state
        (be_state.compiler-backend-state-new
          (ci.intern-compat-state-capture-active))]
      [_closed (be_state.compiler-backend-state-set-closed-link! state true)]
      [u (mixed-phi-object state target)]
      [asm (& u.legacy-asm)]
      (test.assert-i64-eq
        u.fn-units.len
        (if (= i 0)
          8
          10)
        "typed function, main, the runtime's helpers, and the Linux entry and thread functions or the Win64 stack probe")
      (test.assert-true
        (and
          (not (string.contains asm "\nmain:\n"))
          (>= (unit-find-fn (& u) "tl_memcpy") 0))
        "the runtime must survive the flush while main uses MIR")
      (match target
        [(be_state.CompilerBackendTarget.Linux)
          (test.assert-true
            (and
              (not (string.contains asm "_tl_start:"))
              (string.contains
                (& (mir_print.mir-object-unit-print-asm (& u)))
                "    movq %rax, %rsp\n    call main\n"))
            "Linux switches the stack before main")]
        [(be_state.CompilerBackendTarget.Windows)
          (test.assert-true
            (and
              (string.contains asm "\n_tl_start:\n")
              (string.contains asm "call ExitProcess\n    ud2\n.L_tl_seh_end_")
              (string.contains
                asm
                ".pdata,\"dr\",associative,_tl_start\n    .rva _tl_start, ")
              (string.contains asm ".rva .L_tl_main_fiber, ")
              (not (string.contains asm ".seh_proc _tl_start")))
            "Win64 lowers startup unwind records and covers noreturn calls")])
      (backend.compiler-backend-state-release-final-arenas! state))))

;; C288 PR2: checked ops, CopyBytes, Div/Mod and dense switches through MIR.
(define (checked-ops-program-source [oob? : bool]) : String
  (str_cat.str-cat
    "(define (stub-exit [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (stub-exit code))
(unsafe
  (define (stub-oob-at [site : (Ptr i64)] [i : i64] [n : i64])
    (:export-symbol \"tl_oob_abort_at\") : never
    (stub-exit (+ 100 (+ (* i 2) n)))))
(unsafe
  (define (stub-div-at [site : (Ptr i64)] [a : i64] [d : i64] [u? : bool])
    (:export-symbol \"tl_div_abort_at\") : never
    (stub-exit (bit-and (+ 50 (+ a d)) 127))))
(defstruct Rec (a i64) (b i64) (c i64) (d u8) (e u16))
(defenum Op (Add) (Sub) (Mul) (Neg) (Nop) (Dup) (Swap) (Halt))
(define (sum-upto [xs : (& (Array i64 16))] [n : i64]) (:cold) : i64
  (let [s : i64 0] [i : i64 0]
    (while (< i n) (set! s (+ s (array-ref (deref xs) i))) (set! i (+ i 1)))
    s))
(define (copy-rec [dst : (MutPtr Rec)] [src : (Ptr Rec)]) (:cold) : unit
  (unsafe (ptr-write! dst (ptr-read src))))
(define (run-ops [ops : (& (Array Op 8))] [n : i64] [a0 : i64]) (:cold) : i64
  (let [a : i64 a0] [k : i64 0]
    (while (< k n)
      (set! a (match (array-ref (deref ops) k)
        [(Add) (+ a k)] [(Sub) (- a k)] [(Mul) (* a k)] [(Neg) (- 0 a)]
        [(Nop) a] [(Dup) (* a 2)] [(Swap) k] [(Halt) 0]))
      (set! k (+ k 1)))
    a))
(define (divs [x : i64] [d : i64] [u : u32] [v : u32] [p : i8] [q : i8]) (:cold) : i64
  (+ (+ (* (/ x d) 1000) (% x d))
     (+ (cast (+ (/ u v) (% u v)) : i64)
        (+ (cast (/ p q) : i64)
           (+ (+ (/ x 7) (% x -7)) (+ (/ x 8) (cast (% (cast x : u64) (cast 10 : u64)) : i64)))))))
(define (main) : i64
  (let [xs : (Array i64 16) (make-array i64 16)] [k : i64 0]
       [ops : (Array Op 8) (array (Add) (Sub) (Mul) (Neg) (Nop) (Dup) (Swap) (Halt))]
       [r1 : Rec (Rec 1 2 3 (cast 4 : u8) (cast 5 : u16))]
       [r2 : Rec (Rec 0 0 0 (cast 0 : u8) (cast 0 : u16))]
    (while (< k 16) (set! (array-ref xs k) (* k 3)) (set! k (+ k 1)))
    (copy-rec (unsafe (ptr-addr-of r2)) (unsafe (ptr-cast (ptr-addr-of r1) : (Ptr Rec))))
    (bit-and (+ (sum-upto (& xs) "
    (if oob?
      "17"
      "16")
    ")
                (+ (+ r2.c (cast r2.e : i64))
                   (+ (run-ops (& ops) 7 5)
                      (divs -123456789 -3 (cast 4000000000 : u32) (cast 7 : u32) (cast -128 : i8) (cast 3 : i8)))))
             127)))
"))

;; Build SRC at LVL, link it, run it on Linux, and return the exit code with stderr appended after a `|`.
(define (checked-ops-build-run [src : (& str)] [lvl : i64] [min-fns : i64]) : String
  (let
    [bytes : String ""]
    [fns : i64 0]
    (match (test_support.compiler-backend-lower-source-for-target
      (string.copy src)
      (be_state.CompilerBackendTarget.Linux))
      [(Ok prog spans owner)
        (match (opt.optimize-program-with-spans-and-level (& prog) spans lvl)
          [(Program opt-prog opt-spans)
            (let
              [pools (ast.ast-node-pool-reader-context-current)]
              [ps (profile_state.compiler-profile-state-new)]
              [st
                (be_state.compiler-backend-state-new
                  (ci.intern-compat-state-capture-active))]
              (be_state.compiler-backend-state-set-opt-level! st lvl)
              (be_state.compiler-backend-state-set-closed-link! st true)
              (let
                [u
                  (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                    st
                    pools
                    opt-prog
                    (be_state.CompilerBackendTarget.Linux)
                    (be_state.CompilerBackendMode.Scalar)
                    opt-spans
                    true
                    false
                    ps)
                    [(Ok u) u]
                    [(Err _) (io.panic "checked-ops mir emit failed")])]
                (set! fns u.fn-units.len)
                (set!
                  bytes
                  (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false)).bytes))
              (lower.compiler-lower-arena-state-release!
                (lower.compiler-lower-state-arenas owner)))])]
      [(Err diag) (io.panic (deref diag).message)])
    (when
      (= lvl 1)
      (test.assert-true
        (>= fns (+ min-fns 3))
        "checked-op functions must route through -O1 MIR"))
    (link-run-object (& bytes))))

;; Link object `bytes`, run it on Linux, and return the exit code with stderr
;; appended after a `|`.
(define (link-run-object [bytes : (& str)]) : String
  (let
    [_mk (fs.mkdir-status "target")]
    [_mk2 (fs.mkdir-status "target/exp")]
    [_mk3 (fs.mkdir-status "target/exp/c288")]
    [obj "target/exp/c288/checked_ops.o"]
    [bin "target/exp/c288/checked_ops.bin"]
    [out : String ""]
    (match (io.try-write-file obj (buf.str-as-bytes bytes))
      [(OkIoUnit) unit]
      [(ErrIoUnit e) (io.panic (io.error-message e))])
    (match (elf_link.link obj "" bin (elf_link.compiler-link-origins) true)
      [(Linked) unit]
      [(Failed f) (io.panic f.message)])
    (when
      (cfg linux true false)
      (match (process.run
        (process.command (string.copy bin) (process.args-empty)))
        [(OkProcessOutput o)
          (set!
            out
            (str_cat.str-cat
              (string.int->string o.status)
              "|"
              (string.copy (& o.stderr))))]
        [(ErrProcessOutput err) (io.panic (process.error-message err))]))
    (let
      [_r1 (fs.remove-file-status bin)]
      [_r2 (fs.remove-file-status obj)]
      out)))

(test
  mir-checked-ops-copy-divmod-switch-execution-parity
  (for [oob (iterator.range 0 2)]
    (let
      [src (checked-ops-program-source (= oob 1))]
      (for [opt-lvl (iterator.range 1 3)]
        (let
          [mir-out (checked-ops-build-run (& src) opt-lvl 4)]
          (when
            (cfg linux true false)
            (test.assert-true
              (string.eq
                (& mir-out)
                (if (= oob 1)
                  "148|"
                  "26|"))
              "exit code; index 16 of 16 aborts")))))
    ;; Win64 COFF64 (plain and COMDAT function sections) must assemble.
    (for [fn-sec (iterator.range 0 2)]
      (match (test_support.compiler-backend-lower-source-for-target
        (checked-ops-program-source (= oob 1))
        (be_state.CompilerBackendTarget.Windows))
        [(Ok prog spans owner)
          (match (opt.optimize-program-with-spans-and-level (& prog) spans 2)
            [(Program opt-prog opt-spans)
              (let
                [pools (ast.ast-node-pool-reader-context-current)]
                [ps (profile_state.compiler-profile-state-new)]
                [st
                  (be_state.compiler-backend-state-new
                    (ci.intern-compat-state-capture-active))]
                (be_state.compiler-backend-state-set-opt-level! st 2)
                (be_state.compiler-backend-state-set-function-sections!
                  st
                  fn-sec)
                (let
                  [u
                    (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                      st
                      pools
                      opt-prog
                      (be_state.CompilerBackendTarget.Windows)
                      (be_state.CompilerBackendMode.Scalar)
                      opt-spans
                      true
                      false
                      ps)
                      [(Ok u) u]
                      [(Err _) (io.panic "checked-ops win64 mir emit failed")])]
                  [obj
                    (unwrap-object
                      (mir_obj.mir-object-unit-assemble (& u) false))]
                  (test.assert-true
                    (> (string.string-length (& obj.bytes)) 64)
                    "checked-ops Win64 COFF64 object must assemble")
                  (lower.compiler-lower-arena-state-release!
                    (lower.compiler-lower-state-arenas owner))))])]
        [(Err _) (io.panic "checked-ops win64 lower failed")]))))

;; Many -O1 functions, each with a signed variable divide after a chain of
;; spilled adds (whose reloads block compaction removes) and another divide in
;; a later block: the overflow-guard local labels must stay unique per object.
(define (local-label-program-source) : String
  (let
    [out : String
      "(define (stub-exit [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (stub-exit code))
(unsafe
  (define (stub-div-at [site : (Ptr i64)] [a : i64] [d : i64] [u? : bool])
    (:export-symbol \"tl_div_abort_at\") : never
    (stub-exit 77)))
(define (side [x : i64]) (:cold) : i64 (* x 3))
"]
    [calls : String ""]
    (for [m (iterator.range 6 30)]
      (for [k (iterator.range 0 3)]
        (let
          [name : String
            (str_cat.str-cat
              "g"
              (string.int->string m)
              "_"
              (string.int->string k))]
          [chain-a : String ""]
          [chain-b : String ""]
          (for [i (iterator.range 1 (+ m 1))]
            (set!
              chain-a
              (str_cat.str-cat
                chain-a
                " [a"
                (string.int->string i)
                " : i64 (+ a"
                (string.int->string (- i 1))
                " "
                (string.int->string i)
                ")]")))
          (for [i (iterator.range 1 (+ k 1))]
            (set!
              chain-b
              (str_cat.str-cat
                chain-b
                " [b"
                (string.int->string i)
                " : i64 (+ b"
                (string.int->string (- i 1))
                " "
                (string.int->string i)
                ")]")))
          (set!
            out
            (str_cat.str-cat
              out
              (str_cat.str-cat
                "(define ("
                (string.copy (& name))
                " [x : i64] [d : i64]) : i64\n  (let [a0 : i64 (side x)]"
                chain-a)
              (str_cat.str-cat
                " [q : i64 (/ a"
                (string.int->string m)
                " d)]\n    (if (> q 5)\n      (let [b0 : i64 (side q)]"
                chain-b)
              (str_cat.str-cat
                " (/ b"
                (string.int->string k)
                " (+ d 1)))\n      q)))\n")))
          (set!
            calls
            (str_cat.str-cat
              calls
              "    (set! s (+ s ("
              (string.copy (& name))
              " "
              (string.int->string (+ m k))
              " 3)))\n")))))
    (str_cat.str-cat
      out
      "(define (main) : i64\n  (let [s : i64 0]\n"
      calls
      "    (bit-and s 127)))\n")))

(test
  mir-local-labels-stay-unique-after-block-compaction
  (let
    [src (local-label-program-source)]
    [mir-out (checked-ops-build-run (& src) 1 4)]
    (when
      (cfg linux true false)
      (test.assert-true (string.eq (& mir-out) "111|") "program exit code"))))

(test
  mir-deferred-add-requires-a-64-bit-add
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [pi
      (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
        (be_state.compiler-backend-state-new
          (ci.intern-compat-state-capture-active))
        0
        (& (ir.compiler-ir-global-seq-empty))
        (& (ir.compiler-ir-function-seq-empty))
        (& (ir.compiler-ir-extern-seq-empty))
        (profile_state.compiler-profile-state-new))]
    [regs (__tl_make-array i64 3)]
    [da (__tl_make-array mir_leaf.MirAddr 3)]
    (set! (array-ref regs 1) abi.compiler-reg-id-rsi)
    (set! (array-ref regs 2) abi.compiler-reg-id-rdi)
    (for [v (iterator.range 0 3)]
      (set! (array-ref da v) (mir_leaf.no-addr)))
    (let
      [narrow
        (ir.ir-binop
          2
          (ir.CompilerIrBinOp.Add)
          (ir.CompilerIrValue.Var 1)
          (ir.CompilerIrValue.I64 1)
          (ast.AstType.U32))]
      [wide
        (ir.ir-binop
          2
          (ir.CompilerIrBinOp.Add)
          (ir.CompilerIrValue.Var 1)
          (ir.CompilerIrValue.I64 1)
          (ast.AstType.I64))]
      [no-gd : (__tl_dyn-array i64) (__tl_make-array i64 0)]
      (test.assert-true
        (not
          (mir_leaf.defer-cand
            (&mut b)
            pi
            0
            (& regs)
            (& da)
            (& no-gd)
            (& narrow)).ok)
        "a u32 add must not fold into a 64-bit address")
      (test.assert-true
        (mir_leaf.defer-cand (&mut b) pi 0 (& regs) (& da) (& no-gd) (& wide)).ok
        "an i64 add folds into the address"))))

(define (push-load!
  [b : (&mut mir_obj.MirFnBuilder)]
  [d : i64]
  [base : i64]
  [disp : i64]) : unit
  (mir_obj.mir-fn-builder-push-instr!
    b
    mir_obj.mir-op-load
    8
    0
    d
    base
    mir_leaf.no-reg
    0
    0
    disp))

(test
  mir-compact-block-reloads-a-slot-once-for-loads-through-it
  ;; `%rbx = [slot]; %rbx = [%rbx]; %r15 = [slot]; %r15 = [%r15 + 8]`: the
  ;; first reload goes to %r15 instead, which both loads then read.
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [tails (mir_leaf.tail-ends-new)]
    [rsp : i64 abi.compiler-reg-id-rsp]
    [rbx : i64 abi.compiler-reg-id-rbx]
    [r15 : i64 abi.compiler-reg-id-r15]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (push-load! (&mut b) rbx rsp 0x90)
    (push-load! (&mut b) rbx rbx 0)
    (push-load! (&mut b) r15 rsp 0x90)
    (push-load! (&mut b) r15 r15 8)
    (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut tails))
    (test.assert-i64-eq b.instrs.len 3 "the second slot reload is dropped")
    (let
      [ld : mir_obj.MirInstr (array-ref b.instrs.slots 0)]
      [l1 : mir_obj.MirInstr (array-ref b.instrs.slots 1)]
      [l2 : mir_obj.MirInstr (array-ref b.instrs.slots 2)]
      (test.assert-i64-eq (cast ld.dst : i64) r15 "the slot reloads into %r15")
      (test.assert-i64-eq (cast l1.dst : i64) rbx "the first load fills %rbx")
      (test.assert-i64-eq (cast l1.src1 : i64) r15 "through %r15")
      (test.assert-i64-eq (cast l2.src1 : i64) r15 "and so does the second"))))

(test
  mir-compact-block-keeps-both-reloads-when-the-later-register-is-read-between
  ;; `%rbx = [slot]; %rbx = [%rbx]; %rbx += %r15; %r15 = [slot]`: reloading
  ;; into %r15 first would clobber it before the add reads it.
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [tails (mir_leaf.tail-ends-new)]
    [rsp : i64 abi.compiler-reg-id-rsp]
    [rbx : i64 abi.compiler-reg-id-rbx]
    [r15 : i64 abi.compiler-reg-id-r15]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (push-load! (&mut b) rbx rsp 0x90)
    (push-load! (&mut b) rbx rbx 0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-alu-rr
      8
      mir_obj.mir-alu-add
      rbx
      r15
      0
      0
      0
      0)
    (push-load! (&mut b) r15 rsp 0x90)
    (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut tails))
    (test.assert-i64-eq b.instrs.len 4 "both slot reloads stay")
    (let
      [ld : mir_obj.MirInstr (array-ref b.instrs.slots 0)]
      [l1 : mir_obj.MirInstr (array-ref b.instrs.slots 1)]
      [l3 : mir_obj.MirInstr (array-ref b.instrs.slots 3)]
      (test.assert-i64-eq (cast ld.dst : i64) rbx "the first reload fills %rbx")
      (test.assert-i64-eq
        (cast l1.src1 : i64)
        rbx
        "the load reads through %rbx")
      (test.assert-i64-eq
        (cast l3.op : i64)
        mir_obj.mir-op-load
        "the later reload stays a load")
      (test.assert-i64-eq (cast l3.dst : i64) r15 "into %r15"))))

(test
  mir-compact-block-keeps-both-reloads-when-the-load-indexes-by-the-holder
  ;; `%rbx = [slot]; %rbx = [%rbx + %rbx]; %r15 = [slot]`: reloading into %r15
  ;; first would leave the index reading a stale %rbx.
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [tails (mir_leaf.tail-ends-new)]
    [rsp : i64 abi.compiler-reg-id-rsp]
    [rbx : i64 abi.compiler-reg-id-rbx]
    [r15 : i64 abi.compiler-reg-id-r15]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (push-load! (&mut b) rbx rsp 0x90)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-load
      8
      0
      rbx
      rbx
      rbx
      0
      0
      0)
    (push-load! (&mut b) r15 rsp 0x90)
    (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut tails))
    (test.assert-i64-eq b.instrs.len 3 "both slot reloads stay")
    (let
      [ld : mir_obj.MirInstr (array-ref b.instrs.slots 0)]
      [l1 : mir_obj.MirInstr (array-ref b.instrs.slots 1)]
      [l2 : mir_obj.MirInstr (array-ref b.instrs.slots 2)]
      (test.assert-i64-eq (cast ld.dst : i64) rbx "the first reload fills %rbx")
      (test.assert-i64-eq (cast l1.src1 : i64) rbx "the load base stays %rbx")
      (test.assert-i64-eq (cast l1.src2 : i64) rbx "and so does its index")
      (test.assert-i64-eq
        (cast l2.op : i64)
        mir_obj.mir-op-load
        "the later reload stays a load")
      (test.assert-i64-eq (cast l2.dst : i64) r15 "into %r15"))))

;; Unsigned constant divisors with bit 63 set take the hardware divide at -O1
;; (no multiply-high magic exists for them), with exact results.
(test
  mir-unsigned-high-bit-constant-divmod-parity
  (let
    [src
      "(define (stub-exit [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (stub-exit code))
(unsafe
  (define (stub-div-at [site : (Ptr i64)] [a : i64] [d : i64] [u? : bool])
    (:export-symbol \"tl_div_abort_at\") : never
    (stub-exit 77)))
(define (hb [u : u64] [mode : i64]) (:cold) : u64
  (if (= mode 1)
    (/ u (shl (cast 1 : u64) 63))
    (if (= mode 2)
      (% u (cast (- 0 5) : u64))
      (if (= mode 3)
        (/ u (cast (- 0 5) : u64))
        (if (= mode 4)
          (% u (cast (- 0 1) : u64))
          (/ u (cast (- 0 1) : u64)))))))
(define (main) : i64
  (let [u : u64 (cast (- 0 3) : u64)]
    (+
      (+ (if (= (hb u 2) (cast 2 : u64)) 1 0) (if (= (hb u 3) (cast 1 : u64)) 1 0))
      (+
        (+ (if (= (hb u 4) u) 1 0) (if (= (hb u 5) (cast 0 : u64)) 1 0))
        (+ (if (= (hb u 1) (cast 1 : u64)) 1 0) 37)))))
"]
    [mir-out (checked-ops-build-run (& src) 1 1)]
    (when
      (cfg linux true false)
      (test.assert-true
        (string.eq (& mir-out) "42|")
        "high-bit unsigned divmod results must be exact"))))

;; High word of the 128-bit product `a * b`.
(define (mul-high [a : i64] [b : i64] [sgn : bool]) : i64
  (let
    [half : u64 (cast 32 : u64)]
    [low : u64 (cast 0xffffffff : u64)]
    [ah : u64 (shr (cast a : u64) half)]
    [bh : u64 (shr (cast b : u64) half)]
    [al : u64 (bit-and (cast a : u64) low)]
    [bl : u64 (bit-and (cast b : u64) low)]
    [m1 : u64 (+ (* ah bl) (shr (* al bl) half))]
    [m2 : u64 (+ (bit-and m1 low) (* al bh))]
    [hi : i64 (cast (+ (+ (* ah bh) (shr m1 half)) (shr m2 half)) : i64)]
    (when (and sgn (< a 0)) (set! hi (- hi b)))
    (when (and sgn (< b 0)) (set! hi (- hi a)))
    hi))

;; `x` cut to the width of MIR type `t` and widened by its signedness.
(define (widen-to [x : i64] [t : i64]) : i64
  (let
    [sh : i64 (- 64 (* 8 (mir_leaf.ty-w t)))]
    [hi : i64 (shl x sh)]
    (if (= (mir_leaf.ty-s t) 1)
      (shr hi sh)
      (cast (shr (cast hi : u64) (cast sh : u64)) : i64))))

;; Replays straight-line division MIR on `r`; a `%rsp` load reads `slot`.
(define (replay-division!
  [b : (& mir_obj.MirFnBuilder)]
  [r : (&mut (__tl_dyn-array i64))]
  [slot : i64]) : unit
  (let
    [carry : i64 0]
    (for [i (iterator.range 0 b.instrs.len)]
      (let
        [ins : mir_obj.MirInstr (array-ref b.instrs.slots i)]
        [op : i64 (cast ins.op : i64)]
        [w : i64 (cast ins.width : i64)]
        [cc : i64 (cast ins.cc : i64)]
        [d : i64 (cast ins.dst : i64)]
        [s : i64 (cast ins.src1 : i64)]
        [a : i64 (array-ref r d)]
        [v : i64 (array-ref r s)]
        [z : i64 (mir_leaf.pick (= w 8) -1 0xffffffff)]
        (test.assert-true
          (or (mir_leaf.imm32? ins.imm) (= op mir_obj.mir-op-mov-ri))
          "division immediate does not encode")
        (cond
          [(or (= op mir_obj.mir-op-mov-rr) (= op mir_obj.mir-op-mov-zx))
            (set! (array-ref r d) (widen-to v w))]
          [(= op mir_obj.mir-op-mov-sx)
            (set! (array-ref r d) (widen-to v (+ w 16)))]
          [(= op mir_obj.mir-op-mov-ri) (set! (array-ref r d) ins.imm)]
          [(and (= op mir_obj.mir-op-load) (= s mir_leaf.r-rsp) (= w 8))
            (set! (array-ref r d) slot)]
          [(= op mir_obj.mir-op-lea-idx)
            (set! (array-ref r d) (+ v (array-ref r (cast ins.src2 : i64))))]
          [(= op mir_obj.mir-op-neg) (set! (array-ref r d) (- 0 a))]
          [(= op mir_obj.mir-op-imul-ri) (set! (array-ref r d) (* v ins.imm))]
          [(= op mir_obj.mir-op-imul-rr) (set! (array-ref r d) (* a v))]
          [(= op mir_obj.mir-op-shift-imm)
            (set!
              (array-ref r d)
              (cond
                [(= cc mir_obj.mir-shift-shl) (shl a ins.imm)]
                [(= cc mir_obj.mir-shift-sar) (shr a ins.imm)]
                [else
                  (cast
                    (shr (cast (bit-and a z) : u64) (cast ins.imm : u64))
                    : i64)]))]
          [(= op mir_obj.mir-op-muldiv)
            (let
              [x : i64 (array-ref r 0)]
              (set! (array-ref r 2) (mul-high x v (= cc 1)))
              (set! (array-ref r 0) (* x v)))]
          [(= op mir_obj.mir-op-cmp-ri)
            (set!
              carry
              (if (< (cast v : u64) (cast ins.imm : u64))
                1
                0))]
          [(= op mir_obj.mir-op-cmp-rr)
            (set!
              carry
              (if (<
                (cast v : u64)
                (cast (array-ref r (cast ins.src2 : i64)) : u64))
                1
                0))]
          [(= op mir_obj.mir-op-setcc)
            (test.assert-i64-eq cc 3 "unexpected division setcc")
            (set!
              (array-ref r d)
              (if (= carry 0)
                1
                0))]
          [(= op mir_obj.mir-op-cmovcc)
            (test.assert-i64-eq cc 2 "unexpected division cmovcc")
            (when (= carry 1) (set! (array-ref r d) v))]
          [(= cc mir_obj.mir-alu-and)
            (set! (array-ref r d) (bit-and a ins.imm))]
          [(= cc mir_obj.mir-alu-adc)
            (set! (array-ref r d) (+ a (+ ins.imm carry)))]
          [(and (= op mir_obj.mir-op-alu-ri) (= cc mir_obj.mir-alu-sub))
            (set! (array-ref r d) (- a ins.imm))
            (set!
              carry
              (if (< (cast a : u64) (cast ins.imm : u64))
                1
                0))]
          [(and (= op mir_obj.mir-op-alu-rr) (= cc mir_obj.mir-alu-sub))
            (set! (array-ref r d) (- a v))
            (set!
              carry
              (if (< (cast a : u64) (cast v : u64))
                1
                0))]
          [else
            (test.assert-i64-eq
              op
              mir_obj.mir-op-alu-rr
              "unmodelled division op")
            (test.assert-i64-eq
              cc
              mir_obj.mir-alu-add
              "unmodelled division alu")
            (set! (array-ref r d) (+ a v))
            (set!
              carry
              (if (< (cast (+ a v) : u64) (cast v : u64))
                1
                0))])))))

(define (no-vars) : (__tl_dyn-array i64)
  (__tl_make-array i64 1))

;; A lowering context that homes value 0 in `lr` and value 1 in `dr`, with
;; %r8 and %r9 as the function's scratch registers.
(define (division-ctx [lr : i64] [dr : i64]) : mir_leaf.LeafCtx
  (let
    [regs : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    (set! (array-ref regs 0) lr)
    (set! (array-ref regs 1) dr)
    (mir_leaf.LeafCtx
      0
      false
      regs
      (no-vars)
      (no-vars)
      (__tl_make-array ir.CompilerIrValue 1)
      (__tl_make-array ir.CompilerIrValue 1)
      (no-vars)
      (no-vars)
      (no-vars)
      (no-vars)
      (no-vars)
      (no-vars)
      (no-vars)
      (no-vars)
      (lmap.with-capacity 1)
      8
      0
      8
      9
      0
      0
      (array 0 0 0 0 0 0 0 0)
      0
      false
      0
      false
      (__tl_make-array bool 0)
      0
      0
      (lmap.with-capacity 1)
      false
      0
      false
      false
      (__tl_make-array mir_leaf.MirAddr 2)
      false
      (no-vars)
      (no-vars)
      (__tl_make-array i64 0)
      (wrap.wrap-new 0)
      (__tl_make-array i64 0)
      0
      (no-vars)
      -1
      0
      (array 0 0 0 0)
      (array 0 0 0 0)
      false
      mir_leaf.no-slot
      mir_leaf.no-slot
      false
      false
      0
      (make-array i64 10)
      0
      0
      0
      false
      (__tl_make-array i64 0)
      false
      true
      0
      (earlier_checks.new))))

;; Every home of the dividend and the result, shared ones included, against
;; every divisor shape: the result is exact, the dividend is read before its
;; register is overwritten, and nothing but %rax, %rdx, the two scratches and
;; the result's home changes.
(test
  mir-constant-division-every-register-sharing
  (let
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [pi
      (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
        st
        (ast.ast-node-pool-reader-type-segment-bases)
        (& (ir.compiler-ir-global-seq-empty))
        (& (ir.compiler-ir-function-seq-empty))
        (& (ir.compiler-ir-extern-seq-empty))
        (profile_state.compiler-profile-state-new))]
    ;; MIR types: width, 16 signed, 32 unsigned.
    [types : (Array i64 8) (array 24 40 20 36 18 34 17 33)]
    [divisors : (Array i64 30)
      (array
        1
        2
        4
        8
        128
        (shl 1 31)
        (shl 1 32)
        (shl 1 33)
        (shl 1 62)
        (shl 1 63)
        3
        5
        7
        10
        11
        100
        127
        255
        641
        1000003
        0x7fffffff
        0x80000001
        0x100000001
        0x7fffffffffffffff
        -2
        -4
        -3
        -7
        -10
        -1000003)]
    [values : (Array i64 18)
      (array
        0
        1
        -1
        2
        -2
        7
        -7
        9
        10
        127
        -128
        255
        0x7fffffff
        (- 0 (shl 1 31))
        0xffffffff
        0x123456789abcdef
        (shl 1 63)
        0x7fffffffffffffff)]
    ;; rax, rdx, rbx, r12, a spill slot, and for the result none at all.
    [homes : (Array i64 6) (array 0 2 3 12 -4 -1)]
    [v : ir.CompilerIrValue (ir.CompilerIrValue.Var 0)]
    [r : (__tl_dyn-array i64) (__tl_make-array i64 16)]
    (for [cfg-i (iterator.range 0 30)]
      (let
        [lr : i64 (array-ref homes (/ cfg-i 6))]
        [dr : i64 (array-ref homes (% cfg-i 6))]
        [ctx (division-ctx lr dr)]
        (for [k (iterator.range 0 (* 8 30))]
          (let
            [t : i64 (array-ref types (/ k 30))]
            [d : i64 (widen-to (array-ref divisors (% k 30)) t)]
            [sgn : bool (= (mir_leaf.ty-s t) 1)]
            (for [rem
              (iterator.range
                0
                (mir_leaf.pick (or (= d 0) (and sgn (= d -1))) 0 2))]
              (let
                [b (mir_obj.mir-fn-builder-new)]
                [res : i64
                  (mir_leaf.emit-const-divmod!
                    (&mut b)
                    (& ctx)
                    pi
                    (& v)
                    t
                    dr
                    (= rem 1)
                    d)]
                (if (< res 0)
                  (test.assert-true
                    (and (not sgn) (< d 0) (= res -2) (= b.instrs.len 0))
                    "only a divisor with bit 63 set takes the hardware divide")
                  (for [vi (iterator.range 0 18)]
                    (let
                      ;; Bits above the type's width are garbage in a home.
                      [raw : i64 (array-ref values vi)]
                      [x : i64 (widen-to raw t)]
                      [want : i64
                        (if sgn
                          (if (= rem 1)
                            (% x d)
                            (/ x d))
                          (if (= rem 1)
                            (cast (% (cast x : u64) (cast d : u64)) : i64)
                            (cast (/ (cast x : u64) (cast d : u64)) : i64)))]
                      (for [i (iterator.range 0 16)]
                        (set! (array-ref r i) (+ 0x5a5a5a5a5a5a5a00 i)))
                      (when (>= lr 0) (set! (array-ref r lr) raw))
                      (replay-division! (& b) (&mut r) raw)
                      (unless
                        (= (widen-to (array-ref r res) t) (widen-to want t))
                        (io.panic
                          (str_cat.str-cat
                            "constant division: homes "
                            (string.int->string lr)
                            " -> "
                            (string.int->string dr)
                            ", type "
                            (string.int->string t)
                            (if (= rem 1)
                              ", mod "
                              ", div ")
                            (string.int->string d)
                            " of "
                            (string.int->string x))))
                      (for [i (iterator.range 0 16)]
                        (unless
                          (or (= i 0) (= i 2) (= i 8) (= i 9) (= i dr))
                          (test.assert-i64-eq
                            (array-ref r i)
                            (if (= i lr)
                              raw
                              (+ 0x5a5a5a5a5a5a5a00 i))
                            "constant division wrote a live register"))))))))))))
    ;; No copy is left beside the multiply, shifts, adds and subtract: a
    ;; dividend that stays put is multiplied and corrected from its register,
    ;; and a shared home takes the result in place. (%rbx is 3, %r12 is 12.)
    (for [dr-i (iterator.range 0 2)]
      (let
        [ctx (division-ctx 3 (mir_leaf.pick (= dr-i 0) 3 12))]
        [lens : (Array i64 12) (array 9 8 6 9 5 6 7 6 5 6 9 6)]
        [kinds : (Array i64 12) (array 24 24 24 24 24 24 24 24 40 40 20 36)]
        [divs : (Array i64 12)
          (array 1000003 7 8 -1000003 3 -8 -7 -8 10 7 10 7)]
        (for [i (iterator.range 0 12)]
          (let
            [b (mir_obj.mir-fn-builder-new)]
            (mir_leaf.emit-const-divmod!
              (&mut b)
              (& ctx)
              pi
              (& v)
              (array-ref kinds i)
              (array-ref ctx.regs 1)
              (or (< i 4) (= i 7) (= i 8) (= i 10))
              (array-ref divs i))
            (test.assert-i64-eq
              b.instrs.len
              (array-ref lens i)
              "constant division instruction count")))))
    (let
      [ctx (division-ctx 0 3)]
      [b (mir_obj.mir-fn-builder-new)]
      (mir_leaf.emit-const-divmod! (&mut b) (& ctx) pi (& v) 40 3 false 10)
      (test.assert-i64-eq
        b.instrs.len
        3
        "a dividend in %rax is multiplied there"))
    (for [r (iterator.range 0 2)]
      (let
        [ctx (division-ctx (* r 3) (* r 3))]
        [b (mir_obj.mir-fn-builder-new)]
        (set! ctx.s2 -1)
        (test.assert-i64-eq
          (mir_leaf.emit-const-divmod!
            (&mut b)
            (& ctx)
            pi
            (& v)
            24
            (* r 3)
            true
            10)
          (* r 3)
          "constant remainder succeeds with a single scratch even when dividend is in %rax")))))

;; Lower + optimize `src`, then emit it through the MIR object unit. Returns the
;; object bytes; `fn-cnt` gets the number of functions.
(define (mir-group-emit-object
  [src : (& str)]
  [target : be_state.CompilerBackendTarget]
  [opt-lvl : i64]
  [fn-cnt : (&mut i64)]) : String
  (match (test_support.compiler-backend-lower-source-for-target
    (string.copy src)
    target)
    [(Ok prog spans owner)
      (match (opt.optimize-program-with-spans-and-level (& prog) spans opt-lvl)
        [(Program opt-prog opt-spans)
          (let
            [pools (ast.ast-node-pool-reader-context-current)]
            [ps (profile_state.compiler-profile-state-new)]
            [bst
              (be_state.compiler-backend-state-new
                (ci.intern-compat-state-capture-active))]
            (be_state.compiler-backend-state-set-opt-level! bst opt-lvl)
            (be_state.compiler-backend-state-set-optimize-for-size!
              bst
              (= opt-lvl 3))
            (let
              [bytes : String
                (let
                  [u
                    (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                      bst
                      pools
                      opt-prog
                      target
                      (be_state.CompilerBackendMode.Scalar)
                      opt-spans
                      true
                      false
                      ps)
                      [(Ok u) u]
                      [(Err _) (io.panic "mir group emit failed")])]
                  (set! (deref fn-cnt) u.fn-units.len)
                  (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false)).bytes)]
              (lower.compiler-lower-arena-state-release!
                (lower.compiler-lower-state-arenas owner))
              bytes))])]
    [(Err diag) (io.panic (deref diag).message)]))

(define (mir-group-link-run [obj : (& str)] [o : (& str)] [bin : (& str)]) : i64
  (match (io.try-write-file o (buf.str-as-bytes obj))
    [(OkIoUnit) unit]
    [(ErrIoUnit e) (io.panic (io.error-message e))])
  (match (elf_link.link o "" bin (elf_link.compiler-link-origins) true)
    [(Linked) unit]
    [(Failed f) (io.panic f.message)])
  (let
    [rc : i64 (run-and-exit-code bin)]
    [_r1 (fs.remove-file-status bin)]
    [_r2 (fs.remove-file-status o)]
    rc))

(test
  mir-two-word-groups-pairs-phi-sret-parity
  (let
    [src
      "(defstruct Pair (x i64) (y i64))
(defstruct Big (a i64) (b i64) (c i64))
(define (mk-pair [n : i64]) (:cold) : Pair
  (Pair n (* n 3)))
(define (swap [p : Pair]) (:cold) : Pair
  (Pair p.y p.x))
(define (pick-pair [c : bool] [a : Pair] [b : Pair]) (:cold) : Pair
  (if c a b))
(define (many [a : i64] [p : Pair] [b : i64] [q : Pair] [c : i64]) (:cold) : i64
  (+ a (+ (* 3 p.x) (+ (* 5 p.y) (+ (* 7 b) (+ (* 11 q.x) (+ (* 13 q.y) c)))))))
(define (mk-big [n : i64]) (:cold) : Big
  (Big n (+ n 1) (+ n 2)))
(define (use-big [n : i64]) (:cold) : i64
  (let [b : Big (mk-big n)] (+ b.a b.c)))
(define (fib-pair [n : i64]) (:cold) : Pair
  (let [acc : Pair (Pair 0 1)] [i : i64 0]
    (while (< i n)
      (set! acc (Pair acc.y (+ acc.x acc.y)))
      (set! i (+ i 1)))
    acc))
(define (store-pairs [a : (&mut Pair)] [b : (&mut Pair)] [n : i64]) (:cold) : i64
  (set! (deref a) (mk-pair n))
  (set! (deref b) (swap (deref a)))
  (+ (deref b).x (deref a).x))
(define (main) : i64
  (let [p : Pair (mk-pair 5)]
    [q : Pair (swap p)]
    [r : Pair (pick-pair (> p.y 3) q p)]
    [f : Pair (fib-pair 9)]
    [s1 : Pair (Pair 0 0)]
    [s2 : Pair (Pair 0 0)]
    (bit-and
      (+ r.x (+ (many 1 p 2 q 3) (+ (use-big 7) (+ f.y (store-pairs (&mut s1) (&mut s2) 9)))))
      255)))
"]
    (for [opt-lvl (iterator.range 1 3)]
      (let
        [cnt : i64 0]
        [wcnt : i64 0]
        [mir-obj : String
          (mir-group-emit-object
            (& src)
            (be_state.CompilerBackendTarget.Linux)
            opt-lvl
            (&mut cnt))]
        [_win : String
          (mir-group-emit-object
            (& src)
            (be_state.CompilerBackendTarget.Windows)
            opt-lvl
            (&mut wcnt))]
        (test.assert-true
          (or (> opt-lvl 1) (>= cnt 10))
          "-O1 pair params/returns, group phis, sret calls must route through MIR")
        (test.assert-true
          (or (> opt-lvl 1) (>= wcnt 7))
          "Win64 group functions must route through MIR")
        (when
          (cfg linux true false)
          (let
            [_mk (fs.mkdir-status "target")]
            [_mk2 (fs.mkdir-status "target/exp")]
            [_mk3 (fs.mkdir-status "target/exp/c288")]
            (test.assert-i64-eq
              (mir-group-link-run
                (& mir-obj)
                "target/exp/c288/group_mir.o"
                "target/exp/c288/group_mir.bin")
              204
              "program exit code")))))))

;; A constant Pack whose group is address-taken must keep its slot: the
;; storage is read through the pointer, so it never rematerializes.
(test
  mir-const-pack-remat-skips-address-taken-groups
  (let
    [ins (__tl_make-array ir.CompilerIrInstr 2)]
    [blocks (__tl_make-array ir.CompilerIrBlock 1)]
    [params
      (ir.compiler-ir-param-builder-to-seq
        (ir.compiler-ir-param-builder-with-capacity 0))]
    [tys (__tl_make-array i64 2)]
    (set!
      (array-ref ins 0)
      (ir.CompilerIrInstr.Pack
        0
        (ir.compiler-ir-value-seq2
          (ir.CompilerIrValue.I64 3)
          (ir.CompilerIrValue.I64 4))
        (ast.AstType.U64)))
    (set! (array-ref ins 1) (ir.CompilerIrInstr.AddrOf 1 0 1 (ast.AstType.U64)))
    (set!
      (array-ref blocks 0)
      (ir.CompilerIrBlock.Block 0 (ir.CompilerIrInstrSeq ins 2)))
    (set! (array-ref tys 0) mir_leaf.grp-t)
    (set! (array-ref tys 1) 8)
    (let
      [seq (ir.CompilerIrBlockSeq blocks 1)]
      (for [taken (iterator.range 0 2)]
        (let
          [fstack (__tl_make-array bool 2)]
          [regs (__tl_make-array i64 2)]
          [remats (__tl_make-array ir.CompilerIrValue 2)]
          [remats1 (__tl_make-array ir.CompilerIrValue 2)]
          (set! (array-ref fstack 0) (= taken 1))
          (set! (array-ref regs 0) mir_leaf.reg-spill)
          (set! (array-ref regs 1) mir_leaf.reg-spill)
          (mir_leaf.const-packs!
            (& seq)
            (& params)
            (& tys)
            (& fstack)
            (&mut regs)
            (&mut remats)
            (&mut remats1))
          (test.assert-i64-eq
            (array-ref regs 0)
            (if (= taken 1)
              mir_leaf.reg-spill
              mir_leaf.reg-remat)
            "only a non-address-taken constant Pack rematerializes"))))))

;; Review cases: a SysV group param past the register boundary (its caller,
;; stack words, later scalar backfills r9), a tail call whose words exceed the
;; registers while its arg count does not, an address-taken Pair written by a
;; callee, and string literal descriptors (Phi inputs, call args).
(define (mir-group-review-source) : String
  "(import stdlib.string as string)
(defstruct Pair (x i64) (y i64))
(define (straddle [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [p : Pair] [g : i64]) (:cold) : i64
  (+ (- a b) (+ (* c d) (+ e (+ (* 3 p.x) (+ (* 5 p.y) (* 7 g)))))))
(define (four [p : Pair] [q : Pair] [r : Pair] [k : i64]) (:cold) : i64
  (if (< k 0)
    (four q r p (+ k 1))
    (+ (* p.x q.y) (+ (* r.x k) (+ p.y (+ q.x r.y))))))
(define (tail-words [p : Pair] [q : Pair] [r : Pair]) (:cold) : i64
  (four p q r 7))
(define (keep-across [n : i64]) (:cold) : i64
  (let [k : i64 (* n 3)]
    [w : i64 (tail-words (Pair n 1) (Pair 2 3) (Pair 4 5))]
    (+ (* k 11) w)))
(define (bump-pair [p : (&mut Pair)] [n : i64]) (:cold) : unit
  (if (> n 0)
    (bump-pair p (- n 1))
    (set! (deref p) (Pair (+ (deref p).x 10) (+ (deref p).y 20)))))
(define (peek [p : (& Pair)] [n : i64]) (:cold) : i64
  (if (> n 0)
    (peek p (- n 1))
    (+ (deref p).x (* 2 (deref p).y))))
(define (addr-const [n : i64]) (:cold) : i64
  (let [p : Pair (Pair 3 4)]
    [before : i64 (peek (& p) n)]
    (bump-pair (&mut p) n)
    (+ before (+ (* 100 p.x) (+ p.y n)))))
(define (lit-pick [c : bool]) (:cold) : i64
  (let [s (if c \"yes\" \"nope!\")]
    (+ (string.string-length s) (string.string-length \"abcdefg\"))))
(define (main) : i64
  (let [w : i64 (+ (tail-words (Pair 1 2) (Pair 3 4) (Pair 5 6)) (keep-across 9))]
    [s : i64 (straddle 1 2 3 4 5 (Pair 6 7) 8)]
    [c : i64 (addr-const 1)]
    [l : i64 (+ (lit-pick true) (* 10 (lit-pick false)))]
    (bit-and (+ w (+ (* 3 s) (+ (* 5 c) (* 7 l)))) 255)))")

(test
  mir-two-word-review-cases-parity
  (for [opt-lvl (iterator.range 1 3)]
    (let
      [src : String (mir-group-review-source)]
      [cnt : i64 0]
      [wcnt : i64 0]
      [mir-obj : String
        (mir-group-emit-object
          (& src)
          (be_state.CompilerBackendTarget.Linux)
          opt-lvl
          (&mut cnt))]
      [_win : String
        (mir-group-emit-object
          (& src)
          (be_state.CompilerBackendTarget.Windows)
          opt-lvl
          (&mut wcnt))]
      (test.assert-true
        (or (> opt-lvl 1) (>= cnt 7))
        "review-case functions must route through MIR")
      (when
        (cfg linux true false)
        (let
          [_mk (fs.mkdir-status "target")]
          [_mk2 (fs.mkdir-status "target/exp")]
          [_mk3 (fs.mkdir-status "target/exp/c288")]
          (test.assert-i64-eq
            (mir-group-link-run
              (& mir-obj)
              "target/exp/c288/review_mir.o"
              "target/exp/c288/review_mir.bin")
            183
            "program exit code"))))))

;; Group words past the Internal argument registers: SysV moves a straddling
;; Pair wholly onto the stack and backfills r9 with the next scalar, Win64
;; splits it between rdi and the first stack slot. Covers stack-only group
;; params, a direct self tail call permuting stack groups in the incoming area,
;; a tail call whose stack words exceed the caller's (plain call fallback), and
;; callers/callees with floats on both sides of the boundary.
(define (mir-group-stack-source) : String
  "(defstruct Pair (x i64) (y i64))
(define (straddle [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [p : Pair] [g : i64]) (:cold) : i64
  (+ (- a b) (+ (* c d) (+ e (+ (* 3 p.x) (+ (* 5 p.y) (* 7 g)))))))
(define (deep [p : Pair] [q : Pair] [r : Pair] [s : Pair] [k : i64]) (:cold) : i64
  (+ (* p.x 2) (+ (* p.y 3) (+ (* q.x 5) (+ (* q.y 7) (+ (* r.x 11) (+ (* r.y 13) (+ (* s.x 17) (+ (* s.y 19) (* k 23))))))))))
(define (rot [p : Pair] [q : Pair] [r : Pair] [s : Pair] [k : i64]) (:cold) : i64
  (if (> k 0)
    (rot q r s p (- k 1))
    (deep p q r s 1)))
(define (grow [p : Pair] [k : i64]) (:cold) : i64
  (rot p (Pair k 1) p (Pair 2 k) 3))
(define (fdeep [a : i64] [p : Pair] [q : Pair] [r : Pair] [k : i64]) (:cold) : i64
  (+ (cast (* (cast a : f64) 1.5) : i64) (+ (* p.x q.y) (+ (* r.x k) (+ p.y (+ q.x r.y))))))
(define (to-legacy [a : i64] [p : Pair] [b : i64]) (:cold) : i64
  (+ (fdeep a p (Pair b a) p b) (straddle a b a b a p b)))
(define (from-legacy [a : i64] [p : Pair]) (:cold) : i64
  (+ (cast (* (cast a : f64) 0.5) : i64)
    (+ (straddle 1 a 3 a 5 p 8) (deep p (Pair a 2) p (Pair 3 a) a))))
(define (main) : i64
  (let [r1 : i64 (straddle 1 2 3 4 5 (Pair 6 7) 8)]
    [r2 : i64 (rot (Pair 1 2) (Pair 3 4) (Pair 5 6) (Pair 7 8) 5)]
    [r3 : i64 (grow (Pair 4 9) 6)]
    [r4 : i64 (to-legacy 3 (Pair 4 5) 6)]
    [r5 : i64 (from-legacy 7 (Pair 2 3))]
    (bit-and (+ r1 (+ (* 3 r2) (+ (* 5 r3) (+ (* 7 r4) (* 11 r5))))) 255)))")

(test
  mir-group-stack-words-parity
  (for [opt-lvl (iterator.range 1 3)]
    (let
      [src : String (mir-group-stack-source)]
      [cnt : i64 0]
      [wcnt : i64 0]
      [mir-obj : String
        (mir-group-emit-object
          (& src)
          (be_state.CompilerBackendTarget.Linux)
          opt-lvl
          (&mut cnt))]
      [_win : String
        (mir-group-emit-object
          (& src)
          (be_state.CompilerBackendTarget.Windows)
          opt-lvl
          (&mut wcnt))]
      (test.assert-true
        (or (> opt-lvl 1) (>= cnt 8))
        "-O1 stack-passed group params/args must route through MIR")
      (test.assert-true
        (or (> opt-lvl 1) (>= wcnt 5))
        "Win64 stack-passed group params/args must route through MIR")
      (when
        (cfg linux true false)
        (let
          [_mk (fs.mkdir-status "target")]
          [_mk2 (fs.mkdir-status "target/exp")]
          [_mk3 (fs.mkdir-status "target/exp/c293")]
          (test.assert-i64-eq
            (mir-group-link-run
              (& mir-obj)
              "target/exp/c293/stack_mir.o"
              "target/exp/c293/stack_mir.bin")
            210
            "program exit code"))))))

;; -Os and -O0 route framed and calling functions (groups included) through
;; MIR.
(test
  mir-os-routes-framed-functions
  (let
    [src
      "(defstruct Pair (x i64) (y i64))
(define (spin [n : i64] [p : Pair]) : Pair
  (if (> n 0)
    (spin (- n 1) (Pair p.y (+ p.x n)))
    p))
(define (outer [n : i64]) : i64
  (let [p : Pair (spin n (Pair n 1))]
    (+ p.x (* 3 p.y))))
(define (main) : i64
  (bit-and (outer 7) 255))
"]
    [cnt-os : i64 -1]
    [cnt-o0 : i64 -1]
    [_obj-os : String
      (mir-group-emit-object
        (& src)
        (be_state.CompilerBackendTarget.Linux)
        3
        (&mut cnt-os))]
    [_obj-o0 : String
      (mir-group-emit-object
        (& src)
        (be_state.CompilerBackendTarget.Linux)
        0
        (&mut cnt-o0))]
    (test.assert-true (>= cnt-os 2) "-Os emits framed MIR functions")
    (test.assert-true (>= cnt-o0 2) "-O0 emits framed MIR functions")))

(defstruct MirBackEdges
  (found bool)
  (jmp i64)
  (jcc i64)
  (cc i64)
  (moves i64))

;; Backward `jmp`s and `jcc`s (to a block at or above the branch) of the MIR
;; function of `u` whose symbol contains `needle`, the first `jcc`'s `cc` and how
;; many of them all enter a block of register moves only.
(define (unit-back-edges [u : (& mir_obj.MirObjectUnit)] [needle : (& str)]) : MirBackEdges
  (let
    [e : MirBackEdges (MirBackEdges false 0 0 -1 0)]
    (for [fi (iterator.range 0 u.fn-units.len)]
      (let
        [fu (& (array-ref u.fn-units.slots fi))]
        (when
          (string.contains (& fu.symbol) needle)
          (set! e.found true)
          (for [bi (iterator.range 0 fu.block-count)]
            (let
              [k : i64 (+ fu.block-start bi)]
              [lo : i64 (array-ref u.fn-block-starts.slots k)]
              [hi : i64
                (if (< (+ bi 1) fu.block-count)
                  (array-ref u.fn-block-starts.slots (+ k 1))
                  (+ fu.instr-start fu.instr-len))]
              (for [ii (iterator.range lo hi)]
                (let
                  [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots ii)]
                  [op : i64 (cast ins.op : i64)]
                  (when
                    (<= ins.imm bi)
                    (when
                      (and
                        (or (= op mir_obj.mir-op-jmp) (= op mir_obj.mir-op-jcc))
                        (>= ins.imm 0)
                        (< (+ ins.imm 1) fu.block-count))
                      (let
                        [t : i64 (+ fu.block-start ins.imm)]
                        [t0 : i64 (array-ref u.fn-block-starts.slots t)]
                        [t1 : i64 (array-ref u.fn-block-starts.slots (+ t 1))]
                        (when
                          (and
                            (< t0 t1)
                            (all? [k (iterator.range t0 t1)]
                              (=
                                (cast (array-ref u.fn-instrs.slots k).op : i64)
                                mir_obj.mir-op-mov-rr)))
                          (+= e.moves 1))))
                    (when (= op mir_obj.mir-op-jmp) (+= e.jmp 1))
                    (when
                      (= op mir_obj.mir-op-jcc)
                      (when (= e.jcc 0) (set! e.cc (cast ins.cc : i64)))
                      (+= e.jcc 1))))))))))
    e))

;; The loop function `needle` emits through MIR with only bottom tests, and
;; `jmps` other jumps back.
(define (assert-rotated
  [u : (& mir_obj.MirObjectUnit)]
  [needle : (& str)]
  [jmps : i64]) : unit
  (let
    [e : MirBackEdges (unit-back-edges u needle)]
    (test.assert-true e.found "loop function must emit via -O1 MIR")
    (test.assert-i64-eq
      e.jmp
      jmps
      "backward jmps differ from the expected layout")
    (test.assert-true (>= e.jcc 1) "a rotated loop's back edge is a jcc")))

(test
  mir-block-layout-rotates-loops-with-phi-edges
  ;; Every loop below is laid out bottom-tested: its back edge is a `jcc`.
  ;; `swap-fib` carries a Phi swap cycle around the back edge, `find-key` sinks
  ;; the return out of its loop, `nested` rotates both levels (the outer body
  ;; lies below the inner loop and jumps up into it, the only backward `jmp`),
  ;; and `two-test` moves its two-test exit chain to the bottom.
  (let
    [src
      "(define (die [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (die code))
(unsafe
  (define (stub-oob-at [site : (Ptr i64)] [i : i64] [n : i64])
    (:export-symbol \"tl_oob_abort_at\") : never
    (die (+ 100 i))))
(define (swap-fib [n : i64]) : i64
  (let [a : i64 0] [b : i64 1] [i : i64 0]
    (while (< i n)
      (let [t : i64 b]
        (set! b (bit-and (+ a b) 0xffff))
        (set! a t)
        (set! i (+ i 1))))
    (+ a (* b 3))))
(define (find-key [xs : (& (Array i64 8))] [k : i64]) : i64
  (let [i : i64 0]
    (while (< i 8)
      (when (= (array-ref (deref xs) i) k) (return (* i 10)))
      (set! i (+ i 1)))
    -1))
(define (nested [n : i64]) : i64
  (let [s : i64 0] [i : i64 0]
    (while (< i n)
      (let [j : i64 0]
        (while (< j i)
          (set! s (+ s (bit-xor i j)))
          (set! j (+ j 1))))
      (set! i (+ i 1)))
    s))
(define (two-test [n : i64]) : i64
  (let [s : i64 0] [i : i64 0]
    (while (if (< i n) (< s 300) false)
      (set! s (+ s i))
      (set! i (+ i 1)))
    s))
(define (main) : i64
  (let [xs : (Array i64 8) (array 5 3 9 1 7 2 8 4)]
    (bit-and
      (+ (swap-fib 19) (+ (find-key (& xs) 7) (+ (find-key (& xs) 6) (+ (nested 9) (two-test 30)))))
      127)))
"]
    (match (test_support.compiler-backend-lower-source-for-target
      (string.copy src)
      (be_state.CompilerBackendTarget.Linux))
      [(Ok prog spans owner)
        (match (opt.optimize-program-with-spans-and-level (& prog) spans 1)
          [(Program opt-prog opt-spans)
            (let
              [pools (ast.ast-node-pool-reader-context-current)]
              [ps (profile_state.compiler-profile-state-new)]
              [bst
                (be_state.compiler-backend-state-new
                  (ci.intern-compat-state-capture-active))]
              (be_state.compiler-backend-state-set-opt-level! bst 1)
              (let
                [u
                  (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                    bst
                    pools
                    opt-prog
                    (be_state.CompilerBackendTarget.Linux)
                    (be_state.CompilerBackendMode.Scalar)
                    opt-spans
                    true
                    false
                    ps)
                    [(Ok u) u]
                    [(Err _) (io.panic "layout mir emit failed")])]
                (assert-rotated (& u) "swap_fib" 0)
                (assert-rotated (& u) "find_key" 0)
                (assert-rotated (& u) "nested" 1)
                (assert-rotated (& u) "two_test" 0)
                (lower.compiler-lower-arena-state-release!
                  (lower.compiler-lower-state-arenas owner))))])]
      [(Err diag) (io.panic (deref diag).message)])
    (let
      [cnt : i64 0]
      [win : String
        (mir-group-emit-object
          src
          (be_state.CompilerBackendTarget.Windows)
          1
          (&mut cnt))]
      (test.assert-true (>= cnt 4) "Win64 loop functions route through MIR")
      (test.assert-true
        (string.contains (& win) ".pdata")
        "Win64 rotated-loop COFF64 must emit .pdata"))
    (when
      (cfg linux true false)
      (let
        [cnt : i64 0]
        [_mk (fs.mkdir-status "target")]
        [_mk2 (fs.mkdir-status "target/exp")]
        [_mk3 (fs.mkdir-status "target/exp/c293")]
        [mir-obj : String
          (mir-group-emit-object
            src
            (be_state.CompilerBackendTarget.Linux)
            1
            (&mut cnt))]
        (test.assert-i64-eq
          (mir-group-link-run
            (& mir-obj)
            "target/exp/c293/layout_mir.o"
            "target/exp/c293/layout_mir.bin")
          59
          "program exit code")))))

(test
  mir-block-layout-turns-probe-loops-in-cold-code
  ;; `probe` leaves from its header. From the second round on, a `jmp` into
  ;; the turned loop costs no more than the backward ones it replaces. A
  ;; `:cold` function keeps IR order, but its loops turn too.
  (let
    [src
      "(define (probe [xs : (& (Array i64 8))] [h : i64]) (:cold) : i64
  (let [i : i64 (bit-and h 7)]
    (while (!= (array-ref (deref xs) i) 0)
      (set! i (bit-and (+ i 1) 7)))
    i))
(define (main) : i64
  (let [xs : (Array i64 8) (array 5 3 0 1 7 2 8 4)]
    (probe (& xs) 6)))
"]
    (match (test_support.compiler-backend-lower-source-for-target
      (string.copy src)
      (be_state.CompilerBackendTarget.Linux))
      [(Ok prog spans owner)
        (match (opt.optimize-program-with-spans-and-level (& prog) spans 1)
          [(Program opt-prog opt-spans)
            (let
              [pools (ast.ast-node-pool-reader-context-current)]
              [ps (profile_state.compiler-profile-state-new)]
              [bst
                (be_state.compiler-backend-state-new
                  (ci.intern-compat-state-capture-active))]
              (be_state.compiler-backend-state-set-opt-level! bst 1)
              (let
                [u
                  (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                    bst
                    pools
                    opt-prog
                    (be_state.CompilerBackendTarget.Linux)
                    (be_state.CompilerBackendMode.Scalar)
                    opt-spans
                    true
                    false
                    ps)
                    [(Ok u) u]
                    [(Err _) (io.panic "probe mir emit failed")])]
                [e : MirBackEdges (unit-back-edges (& u) "probe")]
                (test.assert-true e.found "probe must emit via -O1 MIR")
                (test.assert-i64-eq e.jmp 0 "the probe loop has no back jmp")
                (test.assert-i64-eq e.jcc 1 "the probe loop has one back jcc")
                (lower.compiler-lower-arena-state-release!
                  (lower.compiler-lower-state-arenas owner))))])]
      [(Err diag) (io.panic (deref diag).message)])))

;; Loops of `src` after loop inversion (-O2 IR), each emitted through -O1 MIR
;; for `target`: a back edge with Phi moves branches to a copy block laid
;; out just before its header, which falls into it, instead of to a copy at
;; the end that jumps back up. The object bytes.
(define (assert-head-edges
  [src : (& str)]
  [target : be_state.CompilerBackendTarget]) : String
  (match (test_support.compiler-backend-lower-source-for-target
    (string.copy src)
    target)
    [(Ok prog spans owner)
      (match (opt.optimize-program-with-spans-and-level (& prog) spans 2)
        [(Program opt-prog opt-spans)
          (let
            [pools (ast.ast-node-pool-reader-context-current)]
            [ps (profile_state.compiler-profile-state-new)]
            [bst
              (be_state.compiler-backend-state-new
                (ci.intern-compat-state-capture-active))]
            (be_state.compiler-backend-state-set-opt-level! bst 1)
            (let
              [u
                (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                  bst
                  pools
                  opt-prog
                  target
                  (be_state.CompilerBackendMode.Scalar)
                  opt-spans
                  true
                  false
                  ps)
                  [(Ok u) u]
                  [(Err _) (io.panic "head-edge mir emit failed")])]
              (for [k (iterator.range 0 3)]
                (let
                  [e : MirBackEdges
                    (unit-back-edges
                      (& u)
                      (match k
                        [0 "carry_odd"]
                        [1 "swap_carry"]
                        [_ "wrapped_carry"]))]
                  (test.assert-true e.found "loop function must emit via MIR")
                  (test.assert-true
                    (>= e.jcc 1)
                    "a back edge with copies is a jcc to its copy block")
                  (test.assert-true
                    (<= e.jmp 1)
                    "only the zero-trip path jumps back, to the exit")))
              (let
                [bytes : String
                  (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false)).bytes]
                (lower.compiler-lower-arena-state-release!
                  (lower.compiler-lower-state-arenas owner))
                bytes)))])]
    [(Err diag) (io.panic (deref diag).message)]))

(test
  mir-block-layout-falls-back-edge-copies-into-header
  ;; `carry-odd` reads the old counter next to the new one, so its back edge
  ;; copies; `swap-carry` swaps two Phis around it; `wrapped-carry` loops
  ;; with the frame of a shrink-wrapped function.
  (let
    [src
      "(define (die [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (die code))
(define (carry-odd [n : i64]) : i64
  (let [i : i64 0] [s : i64 0]
    (while (< i n)
      (let [ni : i64 (+ i 1)]
        (if (= (bit-and i 1) 0)
          (set! s (+ s ni))
          (set! s (+ s i)))
        (set! i ni)))
    s))
(define (swap-carry [n : i64]) : i64
  (let [a : i64 1] [b : i64 2] [i : i64 0]
    (while (< i n)
      (let [t : i64 a]
        (set! a b)
        (set! b t)
        (set! i (+ i (bit-and (+ a i) 3) 1))))
    (+ a (* b 3))))
(define (wrapped-carry [n : i64]) : i64
  (if (< n 0)
    0
    (let [i : i64 0] [s : i64 0]
      (while (< i n)
        (let [ni : i64 (+ i 1)]
          (set! s (+ s (carry-odd i)))
          (set! s (+ s i))
          (set! i ni)))
      s)))
(define (apply1 [f : (-> i64 i64)] [x : i64]) (:cold) : i64 (f x))
(define (main) : i64
  (bit-and
    (+ (apply1 carry-odd 19) (+ (apply1 swap-carry 23) (apply1 wrapped-carry 9)))
    127))
"]
    (assert-head-edges src (be_state.CompilerBackendTarget.Windows))
    (let
      [mir-obj : String
        (assert-head-edges src (be_state.CompilerBackendTarget.Linux))]
      (when
        (cfg linux true false)
        (let
          [_mk (fs.mkdir-status "target")]
          [_mk2 (fs.mkdir-status "target/exp")]
          [_mk3 (fs.mkdir-status "target/exp/c359")]
          (test.assert-i64-eq
            (mir-group-link-run
              (& mir-obj)
              "target/exp/c359/head_mir.o"
              "target/exp/c359/head_mir.bin")
            70
            "program exit code"))))))

(test
  mir-block-layout-moves-a-back-jump-before-its-target
  ;; `edge` only jumps back to `join`, after `join` jumps on and before the
  ;; loop latch that jumps past `join`: it moves in between, falling into
  ;; `join`, which then falls into `done`.
  (let
    [blocks : ir.CompilerIrBlockList
      (irt.blocks
        "entry:\n  jump head\nhead:\n  branch %0, found, test\nfound:\n  jump join\ntest:\n  branch %1, edge, latch\nlatch:\n  jump head\njoin:\n  jump done\nedge:\n  jump join\ndone:\n  return %2")]
    [lbls : lmap.Map (lmap.with-capacity 8)]
    [order : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    [pos : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (match (& blocks)
      [(Array seq)
        (for [bi (iterator.range 0 8)]
          (match (& (array-ref seq.slots bi))
            [(Block l _) (lmap.insert-ref! (&mut lbls) l bi)]))
        (mir_leaf.layout-blocks-core!
          seq
          (& (__tl_make-array i64 0))
          -1
          (& lbls)
          (& (__tl_make-array bool 0))
          (& (__tl_make-array bool 0))
          false
          (&mut order)
          (&mut pos))])
    (test.assert-i64-eq
      (array-ref pos 6)
      (- (array-ref pos 5) 1)
      "edge is laid out just before join")
    (test.assert-i64-eq
      (array-ref pos 7)
      (+ (array-ref pos 5) 1)
      "join is laid out just before done")))

(test
  mir-block-layout-keeps-a-one-instruction-arm-in-line
  ;; `arm` is a little less likely than `skip`. Out of line it would be jumped
  ;; to and jump back, so with one instruction it stays in line where `skip`
  ;; is an empty block; a longer arm sinks, as does one next to real code.
  (for [k (iterator.range 0 3)]
    (let
      [blocks : ir.CompilerIrBlockList
        (irt.blocks
          (str_cat.str-cat
            "entry:\n  jump head\nhead:\n  %1 = phi [0, entry], [%9, latch] : i64\n  %2 = eq %1, 5 : i64\n  branch %2, side, main\nside:\n  %3 = ge %1, 9 : i64\n  branch %3, arm, skip\narm:\n  %4 = add %1, 7 : i64\n"
            (if (= k 2)
              "  %5 = mul %4, %4 : i64\n"
              "")
            "  jump join\nskip:\n  jump join\njoin:\n  %6 = phi [%4, arm], [%1, skip] : i64\n  %7 = add %6, 1 : i64\n  jump latch\nmain:\n  jump latch\nlatch:\n  %8 = phi [%7, join], [%1, main] : i64\n  %9 = add %8, 1 : i64\n  %10 = lt %9, %0 : i64\n  branch %10, head, done\ndone:\n  return %9"))]
      [lbls : lmap.Map (lmap.with-capacity 8)]
      [void : (__tl_dyn-array bool) (__tl_make-array bool 9)]
      [order : (__tl_dyn-array i64) (__tl_make-array i64 9)]
      [pos : (__tl_dyn-array i64) (__tl_make-array i64 9)]
      (for [bi (iterator.range 0 9)]
        (set! (array-ref void bi) (and (= bi 4) (> k 0))))
      (match (& blocks)
        [(Array seq)
          (for [bi (iterator.range 0 9)]
            (match (& (array-ref seq.slots bi))
              [(Block l _) (lmap.insert-ref! (&mut lbls) l bi)]))
          (mir_leaf.layout-blocks-core!
            seq
            (& (__tl_make-array i64 0))
            -1
            (& lbls)
            (& (__tl_make-array bool 0))
            (& void)
            false
            (&mut order)
            (&mut pos))])
      (test.assert-i64-eq
        (array-ref order (+ (array-ref pos 2) 1))
        (mir_leaf.pick (= k 1) 3 4)
        "only a short arm next to an empty one follows the test")
      (test.assert-i64-eq
        (array-ref pos 5)
        (+ (array-ref pos 4) 1)
        "the likelier arm falls into the join"))))

(test
  mir-block-layout-ir-order-keeps-frameless-blocks-first
  ;; Blocks 1 and 3 run with the frame, entered at 3; 0, 2 and 4 without it.
  (let
    [order : (__tl_dyn-array i64) (__tl_make-array i64 5)]
    [pos : (__tl_dyn-array i64) (__tl_make-array i64 5)]
    [group : (__tl_dyn-array i64) (__tl_make-array i64 5)]
    [want : (Array i64 5) (array 0 2 4 3 1)]
    (for [b (iterator.range 0 5)]
      (set! (array-ref group b) (% b 2)))
    (mir_leaf.ir-order! (& group) 3 (&mut order) (&mut pos))
    (for [p (iterator.range 0 5)]
      (test.assert-i64-eq (array-ref order p) (array-ref want p) "region order")
      (test.assert-i64-eq
        (array-ref pos (array-ref order p))
        p
        "pos is the inverse of order"))))

(test
  mir-block-layout-takes-labels-that-name-no-block
  ;; Emission reports such a label, so the layout must get past it: at each kind
  ;; of terminator, in a loop and as the only edge of a block without code.
  (for [k (iterator.range 0 4)]
    (let
      [lbls : lmap.Map (lmap.with-capacity 6)]
      [blocks : ir.CompilerIrBlockList
        (irt.blocks
          (str_cat.str-cat
            "entry:\n  jump head\nhead:\n  branch %0, "
            (if (= k 0)
              "gone, side"
              (if (= k 1)
                "side, gone"
                "side, done"))
            "\nside:\n  "
            (if (= k 2)
              "jump gone"
              "branch %1, head, back")
            "\nback:\n  "
            (if (= k 3)
              "branch %1, gone, away"
              "jump head")
            "\ndone:\n  return %2"))]
      [order : (__tl_dyn-array i64) (__tl_make-array i64 5)]
      [pos : (__tl_dyn-array i64) (__tl_make-array i64 5)]
      [void : (__tl_dyn-array bool) (__tl_make-array bool 5)]
      (for [bi (iterator.range 0 5)]
        (set! (array-ref void bi) (and (= bi 2) (= k 2))))
      (match (& blocks)
        [(Array seq)
          (for [bi (iterator.range 0 5)]
            (match (& (array-ref seq.slots bi))
              [(Block l _) (lmap.insert-ref! (&mut lbls) l bi)]))
          (mir_leaf.layout-blocks-core!
            seq
            (& (__tl_make-array i64 0))
            -1
            (& lbls)
            (& (__tl_make-array bool 0))
            (& void)
            false
            (&mut order)
            (&mut pos))])
      (for [p (iterator.range 0 5)]
        (test.assert-i64-eq
          (array-ref pos (array-ref order p))
          p
          "every block is laid out once")))))

;; Where the layout puts block `a` next to where it puts block `b` of `src`.
(define (layout-distance [src : String] [a : i64] [b : i64]) : i64
  (let
    [blocks : ir.CompilerIrBlockList (irt.blocks src)]
    (match (& blocks)
      [(Array seq)
        (let
          [lbls : lmap.Map (lmap.with-capacity seq.len)]
          [order : (__tl_dyn-array i64) (__tl_make-array i64 seq.len)]
          [pos : (__tl_dyn-array i64) (__tl_make-array i64 seq.len)]
          (for [bi (iterator.range 0 seq.len)]
            (match (& (array-ref seq.slots bi))
              [(Block l _) (lmap.insert-ref! (&mut lbls) l bi)]))
          (mir_leaf.layout-blocks-core!
            seq
            (& (__tl_make-array i64 0))
            -1
            (& lbls)
            (& (__tl_make-array bool 0))
            (& (__tl_make-array bool 0))
            false
            (&mut order)
            (&mut pos))
          (- (array-ref pos b) (array-ref pos a)))])))

(test
  mir-block-layout-turns-a-loop-behind-many-early-exits
  ;; Each test before the loop halves its frequency. The loop still ends in its
  ;; own test, without a `jmp` at its bottom.
  (for [n (iterator.range 0 81)]
    (let
      [src : String ""]
      (for [k (iterator.range 0 n)]
        (set!
          src
          (str_cat.str-cat
            src
            (if (= k 0)
              "entry"
              (format.format "t{}" k))
            ":\n  %1 = eq %0, 7 : i64\n  branch %1, "
            (format.format "out{}, t{}\nout{}:\n  return %0\n" k (+ k 1) k))))
      (set!
        src
        (str_cat.str-cat
          src
          (if (= n 0)
            "entry"
            (format.format "t{}" n))
          ":\n  jump head\nhead:\n  branch %2, body, done\nbody:\n  jump head\ndone:\n  return %0"))
      (test.assert-i64-eq
        (layout-distance src (+ (* 2 n) 2) (+ (* 2 n) 1))
        1
        "the loop test follows the body"))))

(test
  mir-block-layout-turns-the-inner-loop-of-a-deep-nest
  ;; Every loop runs about ten times per entry; the innermost one still ends in
  ;; its own test, not in a `jmp`. Block 2k - 1 enters loop k, 2k is its header.
  (for [n (iterator.range 1 13)]
    (let
      [src : String "entry:\n  jump p1\n"]
      (for [k (iterator.range 1 (+ n 1))]
        (set!
          src
          (str_cat.str-cat
            src
            (format.format "p{}:\n  jump h{}\nh{}:\n  branch %0, " k k k)
            (if (= k n)
              "body"
              (format.format "p{}" (+ k 1)))
            (format.format ", x{}\n" k))))
      (set! src (str_cat.str-cat src (format.format "body:\n  jump h{}\n" n)))
      (for [k (iterator.range 0 n)]
        (set!
          src
          (str_cat.str-cat
            src
            (format.format "x{}:\n  " (- n k))
            (if (= (- n k) 1)
              "return %0\n"
              (format.format "jump h{}\n" (- (- n k) 1))))))
      (test.assert-i64-eq
        (layout-distance src (+ (* 2 n) 1) (* 2 n))
        1
        "the innermost test follows the body"))))

(test
  mir-block-layout-sinks-noreturn-block
  ;; A loop body ending in a `never` call branches nowhere: it is terminated,
  ;; so the function is laid out, and the cold block sinks to the end.
  (let
    [lbls : lmap.Map (lmap.with-capacity 5)]
    [blocks : ir.CompilerIrBlockList
      (irt.blocks
        "entry:
           jump head
         exit:
           return %1
         head:
           branch %2, body, exit
         body:
           %1 = call stop(%0) : never
         latch:
           jump head")]
    [order : (__tl_dyn-array i64) (__tl_make-array i64 5)]
    [pos : (__tl_dyn-array i64) (__tl_make-array i64 5)]
    (match (& blocks)
      [(Array seq)
        (for [bi (iterator.range 0 5)]
          (match (& (array-ref seq.slots bi))
            [(Block l _) (lmap.insert-ref! (&mut lbls) l bi)]))
        (mir_leaf.layout-blocks-core!
          seq
          (& (__tl_make-array i64 0))
          -1
          (& lbls)
          (& (__tl_make-array bool 0))
          (& (__tl_make-array bool 0))
          false
          (&mut order)
          (&mut pos))])
    (test.assert-i64-eq (array-ref order 4) 3 "the noreturn block sinks last")
    (test.assert-i64-eq (array-ref pos 3) 4 "pos is the inverse of order")))

;; C293: noreturn block ends, Global Gep offsets and fixed-size `tl_alloc` bump
;; stubs through -O1 MIR. `(:cold)` keeps each shape out of line.
(define (noreturn-gep-alloc-program-source [die? : bool]) : String
  (str_cat.str-cat
    "(define (stub-exit [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (stub-exit code))
(define (stub-oom) (:export-symbol \"tl_oom_abort\") : never
  (stub-exit 99))
(defstruct Box2 (a i64) (b i64))
(define g_slot : i64 2)
(define (die_if_neg [x : i64]) (:cold) : i64
  (if (< x 0) (stub-exit 77) (+ x 1)))
(define (slot_read [p : (Ptr i64)]) (:cold) : i64
  (unsafe (ptr-read (ptr-offset p g_slot))))
(define (mk_box [a : i64]) (:cold) : (Box Box2)
  (box (Box2 a 5)))
(define (main) : i64
  (let [ns : (Array i64 4) (array 10 20 30 40)]
       [bx : (Box Box2) (mk_box 9)]
    (+ (die_if_neg (- (deref bx).b "
    (if die?
      "6"
      "3")
    "))
       (+ (slot_read (unsafe (ptr-cast (ptr-addr-of ns) : (Ptr i64))))
          (deref bx).a))))
"))

;; MIR opcode `op` count in the function of `u` whose symbol contains `needle`,
;; or -1 when no MIR function matches.
(define (unit-fn-op-count
  [u : (& mir_obj.MirObjectUnit)]
  [needle : (& str)]
  [op : i64]) : i64
  (for [fi (iterator.range 0 u.fn-units.len)]
    (when
      (string.contains (& (array-ref u.fn-units.slots fi).symbol) needle)
      (let
        [istart : i64 (array-ref u.fn-units.slots fi).instr-start]
        [ilen : i64 (array-ref u.fn-units.slots fi).instr-len]
        [n : i64 0]
        (for [ii (iterator.range istart (+ istart ilen))]
          (when
            (= (cast (array-ref u.fn-instrs.slots ii).op : i64) op)
            (+= n 1)))
        (return n))))
  -1)

;; The first `cmovcc` condition of function `needle`, or -1.
(define (unit-fn-cmov-cc [u : (& mir_obj.MirObjectUnit)] [needle : (& str)]) : i64
  (for [fi (iterator.range 0 u.fn-units.len)]
    (when
      (string.contains (& (array-ref u.fn-units.slots fi).symbol) needle)
      (let
        [istart : i64 (array-ref u.fn-units.slots fi).instr-start]
        [ilen : i64 (array-ref u.fn-units.slots fi).instr-len]
        (for [ii (iterator.range istart (+ istart ilen))]
          (let
            [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots ii)]
            (when
              (= (cast ins.op : i64) mir_obj.mir-op-cmovcc)
              (return (cast ins.cc : i64))))))))
  -1)

;; The first condition code of MIR opcode `op` in function `needle`, or -1.
(define (unit-fn-cc
  [u : (& mir_obj.MirObjectUnit)]
  [needle : (& str)]
  [op : i64]) : i64
  (for [fi (iterator.range 0 u.fn-units.len)]
    (when
      (string.contains (& (array-ref u.fn-units.slots fi).symbol) needle)
      (let
        [istart : i64 (array-ref u.fn-units.slots fi).instr-start]
        [ilen : i64 (array-ref u.fn-units.slots fi).instr-len]
        (for [ii (iterator.range istart (+ istart ilen))]
          (let
            [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots ii)]
            (when (= (cast ins.op : i64) op) (return (cast ins.cc : i64))))))))
  -1)

;; Every `mov $0` of function `needle` avoids the flag-clobbering `xor` form:
;; -1 without one, 1 if any would encode as `xor`, else 0.
(define (unit-fn-zero-mov-ok [u : (& mir_obj.MirObjectUnit)] [needle : (& str)]) : i64
  (for [fi (iterator.range 0 u.fn-units.len)]
    (when
      (string.contains (& (array-ref u.fn-units.slots fi).symbol) needle)
      (let
        [istart : i64 (array-ref u.fn-units.slots fi).instr-start]
        [ilen : i64 (array-ref u.fn-units.slots fi).instr-len]
        [seen : i64 0]
        [bad : i64 0]
        (for [ii (iterator.range istart (+ istart ilen))]
          (let
            [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots ii)]
            (when
              (and (= (cast ins.op : i64) mir_obj.mir-op-mov-ri) (= ins.imm 0))
              (+= seen 1)
              (when (= (cast ins.flags : i64) 0) (+= bad 1)))))
        (return (cond [(= seen 0) -1] [(= bad 0) 0] [else 1])))))
  -1)

(test
  mir-noreturn-global-gep-fast-alloc-o1-parity
  (let
    [src (noreturn-gep-alloc-program-source false)]
    (match (test_support.compiler-backend-lower-source-for-target
      (string.copy (& src))
      (be_state.CompilerBackendTarget.Linux))
      [(Ok prog spans owner)
        (match (opt.optimize-program-with-spans-and-level (& prog) spans 1)
          [(Program opt-prog opt-spans)
            (let
              [pools (ast.ast-node-pool-reader-context-current)]
              [ps (profile_state.compiler-profile-state-new)]
              [bs-mir
                (be_state.compiler-backend-state-new
                  (ci.intern-compat-state-capture-active))]
              (be_state.compiler-backend-state-set-opt-level! bs-mir 1)
              (let
                [u
                  (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                    bs-mir
                    pools
                    opt-prog
                    (be_state.CompilerBackendTarget.Linux)
                    (be_state.CompilerBackendMode.Scalar)
                    opt-spans
                    true
                    false
                    ps)
                    [(Ok u) u]
                    [(Err _) (io.panic "noreturn/gep/alloc mir emit failed")])]
                ;; The noreturn arm ends in its call: no jmp or ret follows it.
                (test.assert-true
                  (>=
                    (unit-fn-op-count
                      (& u)
                      "die_if_neg"
                      mir_obj.mir-op-call-sym)
                    1)
                  "a block ending in a noreturn call must emit via -O1 MIR")
                (test.assert-true
                  (string.contains
                    (& (mir_print.mir-object-unit-print-asm (& u)))
                    "g_slot(%rip), %r")
                  "a Gep offset read from a global must load from its symbol")
                (test.assert-i64-eq
                  (unit-fn-op-count (& u) "mk_box" mir_obj.mir-op-call-sym)
                  1
                  "a fixed-size tl_alloc must call its bump stub from MIR")
                (lower.compiler-lower-arena-state-release!
                  (lower.compiler-lower-state-arenas owner))))])]
      [(Err diag) (io.panic (deref diag).message)]))
  (for [die (iterator.range 0 2)]
    (let
      [src (noreturn-gep-alloc-program-source (= die 1))]
      [mir-out (checked-ops-build-run (& src) 1 3)]
      (when
        (cfg linux true false)
        (test.assert-true
          (string.is-string-prefix-at
            (& mir-out)
            (if (= die 1)
              "77|"
              "42|")
            0)
          "noreturn/gep/alloc program exit code")))))

(test
  mir-string-stride-gep-shifts-staged-index
  ;; fn ir_str_gep(p, i): %2 = gep %0, %1 : String; return %2
  ;; The 16-byte stride is no SIB scale: MIR stages `i`, shifts it by 4 and
  ;; adds it to `p`, as legacy does.
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [pools (ast.ast-node-pool-reader-context-current)]
    [ps (profile_state.compiler-profile-state-new)]
    [bs-mir
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (be_state.compiler-backend-state-set-opt-level! bs-mir 1)
    (let
      [f-name (ci.intern "ir_str_gep")]
      [f-main-name (ci.intern "main")]
      [l0 (ir.compiler-ir-label "entry")]
      [pb (ir.compiler-ir-param-builder-with-capacity 2)]
      [ib0 (ir.compiler-ir-instr-builder-with-capacity 2)]
      [ibm (ir.compiler-ir-instr-builder-with-capacity 1)]
      [bb (ir.compiler-ir-block-builder-with-capacity 1)]
      [bbm (ir.compiler-ir-block-builder-with-capacity 1)]
      [fn-arr (__tl_make-array ir.CompilerIrFunction 2)]
      (ir.compiler-ir-param-builder-push!
        (&mut pb)
        (ir.CompilerIrParam.Param "p" (ast.AstType.I64) 0))
      (ir.compiler-ir-param-builder-push!
        (&mut pb)
        (ir.CompilerIrParam.Param "i" (ast.AstType.I64) 1))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib0)
        (ir.ir-gep
          2
          (ir.CompilerIrValue.Var 0)
          (ir.CompilerIrValue.Var 1)
          (ast.AstType.String)))
      (ir.compiler-ir-instr-builder-push!
        (&mut ib0)
        (ir.CompilerIrInstr.Return
          (ir.CompilerIrMaybeValue.Some (ir.CompilerIrValue.Var 2))))
      (ir.compiler-ir-block-builder-push!
        (&mut bb)
        (ir.CompilerIrBlock.Block l0 (ir.compiler-ir-instr-builder-to-seq ib0)))
      (ir.compiler-ir-instr-builder-push!
        (&mut ibm)
        (ir.CompilerIrInstr.Return
          (ir.CompilerIrMaybeValue.Some (ir.CompilerIrValue.I64 0))))
      (ir.compiler-ir-block-builder-push!
        (&mut bbm)
        (ir.CompilerIrBlock.Block l0 (ir.compiler-ir-instr-builder-to-seq ibm)))
      (set!
        (array-ref fn-arr 0)
        (ir.CompilerIrFunction.Function
          f-name
          (ir.compiler-ir-param-builder-to-seq pb)
          (ast.AstType.I64)
          3
          (ir.compiler-ir-block-builder-to-list bb)
          (ir.CompilerIrFunctionAbi.Ordinary)
          false))
      (set!
        (array-ref fn-arr 1)
        (ir.CompilerIrFunction.Function
          f-main-name
          (ir.compiler-ir-param-seq-empty)
          (ast.AstType.I64)
          1
          (ir.compiler-ir-block-builder-to-list bbm)
          (ir.CompilerIrFunctionAbi.Ordinary)
          false))
      (let
        [prog
          (ir.CompilerIrProgram.Program
            (ir.compiler-ir-global-seq-empty)
            (ir.CompilerIrFunctionSeq fn-arr 2)
            (ir.compiler-ir-extern-seq-empty)
            (ir.CompilerIrReturnStorageAuthority.None))]
        [u
          (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
            bs-mir
            pools
            prog
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendMode.Scalar)
            (ir.compiler-source-spans-empty)
            true
            false
            ps)
            [(Ok u) u]
            [(Err _) (io.panic "string stride gep mir emit failed")])]
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "ir_str_gep" mir_obj.mir-op-shift-imm)
          1
          "a 16-byte Gep stride must shift a staged index in -O1 MIR")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "ir_str_gep" mir_obj.mir-op-lea-idx)
          1
          "the shifted index must be added with one lea")))))

;; The rsp stores at displacement `disp` left in `b`.
(define (rsp-stores-at [b : (& mir_obj.MirFnBuilder)] [disp : i64]) : i64
  (let
    [n : i64 0]
    (for [i (iterator.range 0 b.instrs.len)]
      (let
        [ins : mir_obj.MirInstr (array-ref b.instrs.slots i)]
        [op : i64 (cast ins.op : i64)]
        (when
          (and
            (or (= op mir_obj.mir-op-store-r) (= op mir_obj.mir-op-store-i))
            (= (cast ins.src1 : i64) mir_leaf.r-rsp)
            (= (mir_obj.mir-instr-disp ins) disp))
          (+= n 1))))
    n))

(test
  mir-leaf-vector-slot-accesses-cover-their-whole-width
  ;; A 16-, 32- or 64-byte access reads every spill word under it: of 15
  ;; stored words, one zmm, one ymm and one xmm load read 14, and only the
  ;; store to the last goes. A ymm store ends the reuse of a word it covers.
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [cand : (__tl_dyn-array bool) (__tl_make-array bool 15)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (for [k (iterator.range 0 15)]
      (set! (array-ref cand k) true)
      (mir_leaf.rsp-store-r! (&mut b) mir_leaf.r-rax (* k 8)))
    (mir_leaf.vec-mem!
      (&mut b)
      64
      vf.vmovdqu64-z-load
      2
      0
      (mir_leaf.rsp-addr 0))
    (mir_leaf.vec-mem! (&mut b) 32 vf.vmovdqu-load 3 0 (mir_leaf.rsp-addr 64))
    (mir_leaf.vec-slot-load! (&mut b) mir_leaf.ty-vi 4 96)
    (let
      [ends (mir_leaf.tail-ends-new)]
      [ds (mir_leaf.DseSlots 0 cand)]
      (mir_leaf.drop-dead-spill-stores! (&mut b) (&mut ds) (&mut ends) false))
    (for [k (iterator.range 0 15)]
      (test.assert-i64-eq
        (rsp-stores-at (& b) (* k 8))
        (if (< k 14)
          1
          0)
        "a store under a vector load stays")))
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [ends (mir_leaf.tail-ends-new)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_leaf.rsp-store-r! (&mut b) mir_leaf.r-rax 16)
    (mir_leaf.vec-mem! (&mut b) 32 vf.vmovdqu-store 2 0 (mir_leaf.rsp-addr 0))
    (mir_leaf.rsp-load! (&mut b) mir_leaf.r-rcx 16)
    (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut ends))
    (test.assert-i64-eq
      (cast (array-ref b.instrs.slots 2).op : i64)
      mir_obj.mir-op-load
      "the word a vector store covers is loaded again")))

(test
  mir-leaf-dead-spill-store-elimination-keeps-read-slots
  ;; Six spill words at rsp+16.. : word 0 read by a lea, word 1 by a 4-byte
  ;; load of its upper half, word 2 by an alu-mr, word 3 (a packed-disp
  ;; store-i) by a packed-disp cmp-mi; words 4 and 5 are never read. The line
  ;; rows (packed 1..3) move with the instructions they start at.
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [cand : (__tl_dyn-array bool) (__tl_make-array bool 6)]
    [rsp : i64 mir_leaf.r-rsp]
    [rax : i64 mir_leaf.r-rax]
    [rcx : i64 mir_leaf.r-rcx]
    (for [k (iterator.range 0 6)]
      (set! (array-ref cand k) true))
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_leaf.rsp-store-r! (&mut b) rax 16)
    (mir_leaf.rsp-store-r! (&mut b) rax 24)
    (mir_leaf.rsp-store-r! (&mut b) rax 32)
    (mir_leaf.rsp-store-i! (&mut b) 7 40)
    (mir_obj.mir-fn-builder-note-loc! (&mut b) 1)
    (mir_leaf.rsp-store-r! (&mut b) rax 48)
    (mir_leaf.rsp-store-i! (&mut b) 9 56)
    (mir_obj.mir-fn-builder-note-loc! (&mut b) 2)
    (mir_leaf.mem!
      (&mut b)
      mir_obj.mir-op-lea-idx
      8
      rcx
      rsp
      mir_leaf.no-reg
      0
      0
      16)
    (mir_leaf.mem!
      (&mut b)
      mir_obj.mir-op-load
      4
      rcx
      rsp
      mir_leaf.no-reg
      0
      0
      28)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-alu-mr
      8
      mir_obj.mir-alu-add
      rcx
      rsp
      mir_leaf.no-reg
      0
      0
      32)
    (mir_leaf.mem-imm!
      (&mut b)
      mir_obj.mir-op-cmp-mi
      4
      mir_leaf.r-rsp
      mir_obj.mir-no-reg
      0
      40
      0)
    (mir_obj.mir-fn-builder-note-loc! (&mut b) 3)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-ret
      0
      0
      0
      0
      0
      0
      0
      0)
    (let
      [ends (mir_leaf.tail-ends-new)]
      [ds (mir_leaf.DseSlots 16 cand)]
      (mir_leaf.drop-dead-spill-stores! (&mut b) (&mut ds) (&mut ends) false))
    (test.assert-i64-eq b.instrs.len 9 "only the two unread stores go")
    (for [d (iterator.range 0 4)]
      (test.assert-i64-eq
        (rsp-stores-at (& b) (+ 16 (* d 8)))
        1
        "a store to a read spill word stays"))
    (test.assert-i64-eq (rsp-stores-at (& b) 48) 0 "unread store-r is dropped")
    (test.assert-i64-eq (rsp-stores-at (& b) 56) 0 "unread store-i is dropped")
    (test.assert-i64-eq b.locs.len 6 "every line row stays")
    (test.assert-i64-eq
      (array-ref b.locs.slots 0)
      4
      "a dropped store's row moves to the next kept instruction")
    (test.assert-i64-eq
      (array-ref b.locs.slots 2)
      4
      "a row after the dropped stores follows its instruction")
    (test.assert-i64-eq
      (array-ref b.locs.slots 4)
      8
      "the last row still starts at the ret")))

(test
  mir-dead-spill-stores-go-beside-xmm-registers
  ;; The zero register %xmm4 shares its number with %rsp. A 16-byte access
  ;; keeps both words it covers; the store to word 2 goes.
  (for [k (iterator.range 0 5)]
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [cand : (__tl_dyn-array bool) (__tl_make-array bool 3)]
      [rsp : i64 mir_leaf.r-rsp]
      [none : i64 mir_leaf.no-reg]
      (for [w (iterator.range 0 3)]
        (set! (array-ref cand w) true))
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (for [w (iterator.range 0 3)]
        (mir_leaf.rsp-store-r! (&mut b) mir_leaf.r-rax (* w 8)))
      (push-ins! (&mut b) mir_obj.mir-op-xorps-zero 16 4 0 0 0)
      (cond
        [(= k 0) (push-ins! (&mut b) mir_obj.mir-op-store-xmm 16 none rsp 4 0)]
        [(= k 1) (push-ins! (&mut b) mir_obj.mir-op-load-xmm 16 4 rsp none 0)]
        ;; Setting a frame's %rbp reads no word; a value homed there reads one.
        [(>= k 3)
          (push-ins!
            (&mut b)
            mir_obj.mir-op-lea-idx
            8
            mir_leaf.r-rbp
            rsp
            none
            0)]
        ;; A copy of %rsp itself may reach any slot.
        [else
          (push-ins! (&mut b) mir_obj.mir-op-mov-rr 8 mir_leaf.r-rcx rsp 0 0)])
      (push-ins! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0)
      (let
        [ends (mir_leaf.tail-ends-new)]
        [ds (mir_leaf.DseSlots 0 cand)]
        (mir_leaf.drop-dead-spill-stores!
          (&mut b)
          (&mut ds)
          (&mut ends)
          (= k 3)))
      (for [w (iterator.range 0 3)]
        (test.assert-i64-eq
          (rsp-stores-at (& b) (* w 8))
          (if (or (= k 3) (and (= w 2) (< k 2)) (and (= k 4) (> w 0)))
            0
            1)
          "only the unread word's store goes")))))

;; Values that share a slot have one home. An object of two words (%1) and a
;; pair (%2) rule out their words, though lone words %3 and %4 live there too.
(test
  mir-dead-spill-stores-skip-words-of-objects
  (let
    [none : (__tl_dyn-array i64) (__tl_make-array -1 -1 -1 -1 -1)]
    [spill : (__tl_dyn-array i64) (__tl_make-array i64 5)]
    [scan
      (mir_leaf.ScanInfo
        true
        0
        (__tl_make-array bool 0)
        (__tl_make-array bool 0)
        (__tl_make-array i64 0)
        (__tl_make-array 8 8 256 8 8)
        (__tl_make-array false true false false false)
        (__tl_make-array 0 2 0 0 0)
        (__tl_make-array i64 0)
        (lmap.with-capacity 1)
        false
        false
        false
        false
        false
        false
        false
        false
        (__tl_make-array bool 0)
        false
        0
        false
        (__tl_make-array i64 0)
        0
        false)]
    (for [v (iterator.range 0 5)]
      (set! (array-ref spill v) mir_leaf.reg-spill))
    (let
      [ds
        (mir_leaf.dse-slots
          5
          (& spill)
          (& (__tl_make-array 32 0 16 8 24))
          (& none)
          (& scan)
          0
          40)]
      (for [w (iterator.range 0 5)]
        (test.assert-true
          (= (array-ref ds.cand w) (= w 4))
          "only a lone word's own slot may lose its stores")))))

(define (push-ins!
  [b : (&mut mir_obj.MirFnBuilder)]
  [op : i64]
  [w : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]
  [imm : i64]) : unit
  (mir_obj.mir-fn-builder-push-instr! b op w 0 d s1 s2 0 0 imm))

(define (count-ops [b : (& mir_obj.MirFnBuilder)] [op : i64]) : i64
  (let
    [n : i64 0]
    (for [i (iterator.range 0 b.instrs.len)]
      (when (= (cast (array-ref b.instrs.slots i).op : i64) op) (+= n 1)))
    n))

;; Two framed returns: block 0 tests %rdi and returns `v0` unless the `jcc`
;; skips to block 1, which returns 2; each through its own
;; `add $16, %rsp; pop %rbx; ret`.
(define (two-return-fn [v0 : i64]) : mir_obj.MirFnBuilder
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [rsp : i64 abi.compiler-reg-id-rsp]
    [rbx : i64 abi.compiler-reg-id-rbx]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (push-ins! (&mut b) mir_obj.mir-op-push-r 8 0 rbx 0 0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-alu-ri
      8
      mir_obj.mir-alu-sub
      rsp
      0
      0
      0
      0
      16)
    (push-ins! (&mut b) mir_obj.mir-op-cmp-ri 8 0 abi.compiler-reg-id-rdi 0 0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-jcc
      0
      5
      0
      0
      0
      0
      0
      1)
    (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 0 0 0 v0)
    (for [k (iterator.range 0 2)]
      (when
        (= k 1)
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 0 0 0 2))
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-alu-ri
        8
        mir_obj.mir-alu-add
        rsp
        0
        0
        0
        0
        16)
      (push-ins! (&mut b) mir_obj.mir-op-pop-r 8 rbx 0 0 0)
      (push-ins! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0))
    b))

;; The `ret`s of `b`, as `compact-block-xmm!` records them.
(define (tail-ends-of [b : (& mir_obj.MirFnBuilder)]) : mir_leaf.TailEnds
  (let
    [t (mir_leaf.tail-ends-new)]
    [bi : i64 0]
    (for [i (iterator.range 0 b.instrs.len)]
      (while (and
        (< (+ bi 1) b.block-starts.len)
        (<= (array-ref b.block-starts.slots (+ bi 1)) i))
        (+= bi 1))
      (when
        (= (cast (array-ref b.instrs.slots i).op : i64) mir_obj.mir-op-ret)
        (i64_vec.push-ref! (&mut t.at) i)
        (i64_vec.push-ref! (&mut t.lo) (array-ref b.block-starts.slots bi))))
    t))

(test
  mir-tail-merge-folds-a-skipped-copy-into-its-jcc
  (let
    [same (two-return-fn 2)]
    [split (two-return-fn 1)]
    (let
      [same-ends (tail-ends-of (& same))]
      [split-ends (tail-ends-of (& split))]
      (mir_leaf.merge-tails! (&mut same) (& same-ends))
      (mir_leaf.merge-tails! (&mut split) (& split-ends)))
    (test.assert-i64-eq
      (count-ops (& same) mir_obj.mir-op-ret)
      1
      "the skipped copy of `mov $2; add; pop; ret` is dropped")
    (test.assert-i64-eq
      (count-ops (& same) mir_obj.mir-op-jcc)
      0
      "its `jcc` is gone")
    (test.assert-i64-eq
      (count-ops (& same) mir_obj.mir-op-jcc-local)
      1
      "an inverted `jcc` jumps to the kept copy instead")
    (test.assert-i64-eq
      (count-ops (& same) mir_obj.mir-op-local)
      1
      "the kept copy gets one local label")
    (test.assert-i64-eq
      (array-ref same.instrs.slots (+ (array-ref same.block-starts.slots 1) 1)).imm
      2
      "block 1 starts at that label, then its own `mov $2, %eax`")
    (test.assert-i64-eq
      (count-ops (& split) mir_obj.mir-op-ret)
      2
      "a shared epilogue after different results would cost a `jmp`: kept")))

(test
  mir-dead-store-drop-then-tail-merge-keeps-a-noreturn-end
  ;; A last block that stores a dead and a read spill word, then ends in a
  ;; `never` call: it records no tail, and Win64 closes on its final call.
  (let
    [b (two-return-fn 2)]
    [cand : (__tl_dyn-array bool) (__tl_make-array bool 2)]
    (set! (array-ref cand 0) true)
    (set! (array-ref cand 1) true)
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_leaf.rsp-store-r! (&mut b) mir_leaf.r-rax 0)
    (mir_leaf.rsp-store-r! (&mut b) mir_leaf.r-rax 8)
    (mir_leaf.mem-imm!
      (&mut b)
      mir_obj.mir-op-cmp-mi
      4
      mir_leaf.r-rsp
      mir_obj.mir-no-reg
      0
      8
      0)
    (push-ins! (&mut b) mir_obj.mir-op-call-sym 0 0 0 0 0)
    (let
      [ends (tail-ends-of (& b))]
      [ds (mir_leaf.DseSlots 0 cand)]
      (mir_leaf.drop-dead-spill-stores! (&mut b) (&mut ds) (&mut ends) false)
      (mir_leaf.merge-tails! (&mut b) (& ends)))
    (test.assert-i64-eq
      (count-ops (& b) mir_obj.mir-op-ret)
      1
      "the skipped epilogue copy still folds")
    (test.assert-i64-eq (rsp-stores-at (& b) 0) 0 "the unread store is dropped")
    (test.assert-i64-eq (rsp-stores-at (& b) 8) 1 "the read store stays")
    (test.assert-i64-eq
      (cast (array-ref b.instrs.slots (- b.instrs.len 1)).op : i64)
      mir_obj.mir-op-call-sym
      "the function still ends in its call")
    (test.assert-i64-eq
      (- b.instrs.len (array-ref b.block-starts.slots 2))
      3
      "block 2 starts at its kept store")))

;; `two-return-fn` with --debug line rows and a dead spill store before its
;; `cmp` and between each `mov $2` and its epilogue. Block 1 starts at row 7, or
;; on the row its skipped copy left (6).
(define (two-return-fn-with-rows [own-row? : bool]) : mir_obj.MirFnBuilder
  (let
    [src (two-return-fn 2)]
    [b (mir_obj.mir-fn-builder-new)]
    [row-at : (Array i64 12)
      (array
        1
        0
        3
        0
        5
        0
        6
        0
        (if own-row?
          7
          0)
        0
        0
        9)]
    [store-row : (Array i64 12) (array 0 0 2 0 0 0 0 0 0 8 0 0)]
    (for [i (iterator.range 0 src.instrs.len)]
      (let
        [ins (array-ref src.instrs.slots i)]
        (when
          (or (= i 0) (= i 8))
          (mir_obj.mir-fn-builder-begin-block! (&mut b)))
        (when
          (or (= i 2) (= i 5) (= i 9))
          (mir_obj.mir-fn-builder-note-loc! (&mut b) (array-ref store-row i))
          (mir_leaf.rsp-store-r! (&mut b) mir_leaf.r-rax 0))
        (mir_obj.mir-fn-builder-note-loc! (&mut b) (array-ref row-at i))
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b)
          (cast ins.op : i64)
          (cast ins.width : i64)
          (cast ins.cc : i64)
          (cast ins.dst : i64)
          (cast ins.src1 : i64)
          (cast ins.src2 : i64)
          (cast ins.scale : i64)
          (cast ins.flags : i64)
          ins.imm)))
    b))

(test
  mir-line-rows-follow-dead-store-drop-and-tail-merge
  (for [own (iterator.range 0 2)]
    (let
      [b (two-return-fn-with-rows (= own 1))]
      [cand : (__tl_dyn-array bool) (__tl_make-array bool 1)]
      [ends (tail-ends-of (& b))]
      ;; (instruction, row) pairs: the dropped copy's rows 5 and 6 go; row 6
      ;; stays only where block 1 relied on it.
      [want : (Array i64 12)
        (array
          0
          1
          2
          2
          2
          3
          4
          (if (= own 1)
            7
            6)
          6
          8
          8
          9)]
      (set! (array-ref cand 0) true)
      (let
        [ds (mir_leaf.DseSlots 0 cand)]
        (mir_leaf.drop-dead-spill-stores! (&mut b) (&mut ds) (&mut ends) false))
      (test.assert-i64-eq (rsp-stores-at (& b) 0) 0 "the dead stores go")
      (mir_leaf.merge-tails! (&mut b) (& ends))
      (test.assert-i64-eq
        (count-ops (& b) mir_obj.mir-op-ret)
        1
        "the copies match once their dead stores are gone")
      (test.assert-i64-eq b.instrs.len 9 "the kept copy ends the function")
      (test.assert-i64-eq b.locs.len 12 "rows of the dropped copy go")
      (for [k (iterator.range 0 12)]
        (test.assert-i64-eq
          (array-ref b.locs.slots k)
          (array-ref want k)
          "each row starts at its own instruction")))))

;; The same function behind a page-probing prologue (row 20; its loop is block
;; 1), with the dead spill word above the one each page touch reads.
(define (page-probed-fn) : mir_obj.MirFnBuilder
  (let
    [src (two-return-fn-with-rows true)]
    [b (mir_obj.mir-fn-builder-new)]
    [none : (Array i64 8) (array 0 0 0 0 0 0 0 0)]
    [lc : i64 0]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-note-loc! (&mut b) 20)
    (mir_leaf.emit-prologue! (&mut b) false (& none) 0 false 12304 false)
    (for [i (iterator.range 0 src.instrs.len)]
      (let
        [ins (array-ref src.instrs.slots i)]
        [op : i64 (cast ins.op : i64)]
        (for [bi (iterator.range 0 src.block-starts.len)]
          (when
            (= (array-ref src.block-starts.slots bi) i)
            (mir_obj.mir-fn-builder-begin-block! (&mut b))))
        (when
          (and (< lc src.locs.len) (= (array-ref src.locs.slots lc) i))
          (mir_obj.mir-fn-builder-note-loc!
            (&mut b)
            (array-ref src.locs.slots (+ lc 1)))
          (+= lc 2))
        (if (= op mir_obj.mir-op-store-r)
          (mir_leaf.rsp-store-r! (&mut b) mir_leaf.r-rax 8)
          (mir_obj.mir-fn-builder-push-instr!
            (&mut b)
            op
            (cast ins.width : i64)
            (cast ins.cc : i64)
            (cast ins.dst : i64)
            (cast ins.src1 : i64)
            (cast ins.src2 : i64)
            (cast ins.scale : i64)
            (cast ins.flags : i64)
            (if (= op mir_obj.mir-op-jcc)
              (+ ins.imm 3)
              ins.imm)))))
    b))

(test
  mir-dead-store-drop-and-tail-merge-behind-a-page-probe
  (let
    [b (page-probed-fn)]
    [cand : (__tl_dyn-array bool) (__tl_make-array bool 2)]
    [ends (tail-ends-of (& b))]
    [probe : i64 (array-ref b.block-starts.slots 3)]
    [want : (Array i64 12) (array 0 1 2 2 2 3 4 7 6 8 8 9)]
    (set! (array-ref cand 0) true)
    (set! (array-ref cand 1) true)
    (test.assert-i64-eq
      (count-ops (& b) mir_obj.mir-op-cmp-rr)
      1
      "the prologue probes its pages in a loop")
    (let
      [ds (mir_leaf.DseSlots 0 cand)]
      (mir_leaf.drop-dead-spill-stores! (&mut b) (&mut ds) (&mut ends) false))
    (test.assert-i64-eq (rsp-stores-at (& b) 8) 0 "the dead stores go")
    (mir_leaf.merge-tails! (&mut b) (& ends))
    (test.assert-i64-eq
      (count-ops (& b) mir_obj.mir-op-ret)
      1
      "the recorded tails still name the returns")
    (test.assert-i64-eq
      (count-ops (& b) mir_obj.mir-op-jcc)
      1
      "only the probe loop's `jcc` is left")
    (test.assert-i64-eq
      (array-ref b.block-starts.slots 1)
      1
      "the probe loop still starts after its bound")
    (test.assert-i64-eq
      (array-ref b.block-starts.slots 3)
      probe
      "the body still starts after the probe")
    (test.assert-i64-eq b.instrs.len (+ probe 9) "the kept copy ends the code")
    (test.assert-i64-eq (array-ref b.locs.slots 1) 20 "the prologue's row")
    (test.assert-i64-eq b.locs.len 14 "rows of the dropped copy go")
    (for [k (iterator.range 0 6)]
      (test.assert-i64-eq
        (array-ref b.locs.slots (+ (* k 2) 2))
        (+ probe (array-ref want (* k 2)))
        "each row starts at its own instruction")
      (test.assert-i64-eq
        (array-ref b.locs.slots (+ (* k 2) 3))
        (array-ref want (+ (* k 2) 1))
        "rows keep their order"))))

(test
  mir-tail-merge-matches-calls-by-symbol-past-dead-stores
  ;; Each copy of `(g a b)` interns `g` anew and stores its result to a dead
  ;; spill word of its own.
  (let
    [src
      "(define (g [a : i64] [b : i64]) (:cold) : i64
  (if (> a b) (- a b) (+ (* a 3) b)))
(define (f [a : i64] [b : i64]) (:cold) : i64
  (if (> a b) (- a 1) (+ (* a 5) b)))
(define (same_callee [a : i64] [b : i64]) (:cold) : i64
  (when (= a 5) (return (g a b)))
  (when (= b 9) (return (g a b)))
  (g a b))
(define (two_callees [a : i64] [b : i64]) (:cold) : i64
  (when (= a 5) (return (g a b)))
  (when (= b 9) (return (f a b)))
  (g a b))
(define (main) : i64
  (bit-and
    (+ (+ (same_callee 5 2) (same_callee 1 9))
       (+ (two_callees 5 2) (two_callees 1 9)))
    127))
"]
    [same : MirFnShape (src-fn-shape src 1 "same_callee")]
    [two : MirFnShape (src-fn-shape src 1 "two_callees")]
    (test.assert-true (and same.found two.found) "both emit via MIR")
    (test.assert-i64-eq same.calls 1 "the two early calls of `g` share a copy")
    (test.assert-i64-eq two.calls 2 "calls of different functions stay apart")))

(test
  mir-tail-merge-shares-runtime-abort-guards-at-o2-only
  (let
    [src
      "(unsafe (extern (tl_oob_abort) : never (:safe)))
(define (guarded [n : i64]) (:cold) : i64
  (when (< n 0) (tl_oob_abort))
  (when (< n 4) (tl_oob_abort))
  n)
(define (main) : i64 (guarded 7))
"]
    [o1 : MirFnShape (src-fn-shape src 1 "guarded")]
    [o2 : MirFnShape (src-fn-shape src 2 "guarded")]
    (test.assert-true (and o1.found o2.found) "both opt levels emit via MIR")
    (test.assert-i64-eq
      o1.calls
      2
      "o1 keeps each explicit abort guard separate")
    (test.assert-i64-eq o2.calls 1 "o2 merges identical unlocated abort guards")))

(test
  mir-tail-merge-runs
  ;; Several framed returns that share result stores and epilogues, at
  ;; -O1.
  (let
    [src
      "(defstruct Pair (a i64) (b i64))
(define (mk [x : i64]) (:cold) : Pair
  (Pair (* x 3) (+ x 7)))
(define (pick3 [x : i64] [y : i64] [z : i64]) (:cold) : Pair
  (let [p : Pair (mk x)] [q : Pair (mk y)]
    (when (< x 0) (return (Pair (+ p.a z) q.b)))
    (when (= y 3) (return (Pair (+ q.b p.b) z)))
    (when (> z 10) (return (Pair (- p.a q.a) z)))
    (Pair (+ (+ p.a q.b) z) (+ p.b 1))))
(define (sum3 [x : i64] [y : i64] [z : i64]) (:cold) : i64
  (let [r : Pair (pick3 x y z)]
    (when (= r.a 0) (return (+ r.b 5)))
    (when (= r.b 0) (return (+ r.a 9)))
    (+ (* r.a 2) r.b)))
(define (sum3_of [x : i64] [y : i64]) (:cold) : i64
  (when (= x 5) (return (sum3 x y 2)))
  (when (= y 9) (return (sum3 x y 2)))
  (sum3 x y 2))
(define (main) : i64
  (bit-and
    (+
      (+ (sum3 -2 4 1) (+ (sum3 2 3 4) (+ (sum3 5 6 20) (sum3 1 2 3))))
      (+ (sum3_of 5 3) (+ (sum3_of 4 9) (* (sum3_of 2 8) 3))))
    127))
"]
    (when
      (cfg linux true false)
      (let
        [cnt : i64 0]
        [_mk (fs.mkdir-status "target")]
        [_mk2 (fs.mkdir-status "target/exp")]
        [_mk3 (fs.mkdir-status "target/exp/c293")]
        [mir-obj : String
          (mir-group-emit-object
            src
            (be_state.CompilerBackendTarget.Linux)
            1
            (&mut cnt))]
        (test.assert-true (>= cnt 6) "the test functions route through MIR")
        (test.assert-i64-eq
          (mir-group-link-run
            (& mir-obj)
            "target/exp/c293/tails_mir.o"
            "target/exp/c293/tails_mir.bin")
          126
          "program exit code")))))

;; C293: the remaining common -O1 fallbacks: a Global branch condition,
;; unproven shift counts (guarded, also from a Global), String words to a
;; Platform callee, function descriptors, a tag compare on a word group and a
;; copy whose tail has no free GP register. `(:cold)` keeps each out of line.
(define (coverage-tail-program-source [mode : i64]) : String
  (str_cat.str-cat
    "(define (stub-exit [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (stub-exit code))
(unsafe
  (define (stub-shift-at [site : (Ptr i64)] [n : i64] [w : i64] [u? : bool])
    (:export-symbol \"tl_shift_abort_at\") : never
    (stub-exit (bit-and (+ (+ (* n 3) w) (if u? 100 0)) 255))))
(defenum MaybeI (Nothing) (Just i64))
(defstruct Rec3 (a i64) (b i64) (c i64))
(defenum Holder (Wrap i64 MaybeI) (Flat i64 i64 i64))
(define g_on : bool false)
(define g_cnt : i64 3)
(define g_cnt8 : u8 (cast 2 : u8))
(define (set_globals [n : i64]) (:cold) : unit
  (set! g_on (> n 0))
  (set! g_cnt n))
(define (flag_branch [x : i64]) (:cold) : i64
  (if g_on (+ x 1) (- x 1)))
(define (shift_global [x : i64] [y : u32]) (:cold) : i64
  (+ (shl x g_cnt) (cast (shr y g_cnt8) : i64)))
(define (shift_i64 [x : i64] [n : i64]) (:cold) : i64
  (bit-xor (shl x n) (shr x n)))
(define (shift_i32 [x : i32] [n : i32]) (:cold) : i32
  (shl x n))
(define (shift_u64 [x : u64] [n : u64]) (:cold) : u64
  (shr x n))
(define (fn_inc [x : i64]) (:cold) : i64 (+ x 1))
(define (fn_dec [x : i64]) (:cold) : i64 (- x 1))
(define (fn_pick [c : bool]) (:cold) : (-> i64 i64)
  (if c fn_inc fn_dec))
(define (tag_compare [h : (& Holder)]) (:cold) : i64
  (match (deref h) [(Wrap k (Just v)) (+ k v)] [(Wrap k (Nothing)) (* k 5)] [(Flat a b c) (+ a (* b c))]))
(unsafe
  (define (copy_no_gp [pp : (Ptr (MutPtr Rec3))] [w : (Ptr i64)]) (:cold) : i64
    (unsafe
      (let
        [a : i64 (ptr-read w)] [b : i64 (ptr-read (ptr-offset w 1))]
        [c : i64 (ptr-read (ptr-offset w 2))] [d : i64 (ptr-read (ptr-offset w 3))]
        [e : i64 (* a b)] [f : i64 (* c d)] [g : i64 (* a c)] [h : i64 (* b d)]
        [i : i64 (* a d)] [j : i64 (* b c)]
        [dst : (MutPtr Rec3) (ptr-read pp)] [src : (MutPtr Rec3) (ptr-read (ptr-offset pp 1))]
        (ptr-write! dst (ptr-read src))
        (+ (+ (+ e f) (+ g h)) (+ (+ i j) (+ (+ a b) (+ c d))))))))
(define (main) : i64
  (let
    [mode : i64 "
    (string.int->string mode)
    "]
    [h1 : Holder (Wrap 1 (Just 7))] [h2 : Holder (Flat 2 3 4)]
    [h3 : Holder (Wrap 3 (Nothing))]
    [r1 : Rec3 (Rec3 4 5 6)] [r2 : Rec3 (Rec3 0 0 0)]
    [ws : (Array i64 4) (array 1 2 3 4)]
    [ps : (Array (MutPtr Rec3) 2) (array (unsafe (ptr-addr-of r2)) (unsafe (ptr-addr-of r1)))]
    [ov : (Array i32 7) (array 10 11 12 13 14 15 16)]
    [ovp : (Ptr i32) (unsafe (ptr-cast (ptr-addr-of ov) : (Ptr i32)))]
    [ops : (Array (Ptr i32) 2) (array ovp (unsafe (ptr-offset ovp 1)))]
    [s : i64 0]
    (set_globals 0)
    (set! s (+ s (flag_branch 10)))
    (set_globals 4)
    (set! s (+ s (+ (flag_branch 10) (shift_global 3 (cast 40 : u32)))))
    (set! s (+ s (+ (shift_i64 -77 5) (cast (shift_i32 (cast 3 : i32) (cast 31 : i32)) : i64))))
    (set! s (+ s (cast (shift_u64 (cast -1 : u64) (cast 60 : u64)) : i64)))
    (set! s (+ s (+ ((fn_pick true) 100) (* 3 ((fn_pick false) 100)))))
    (set! s (+ s (+ (tag_compare (& h1)) (+ (tag_compare (& h2)) (tag_compare (& h3))))))
    (set! s (+ s (unsafe (copy_no_gp (ptr-cast (ptr-addr-of ps) : (Ptr (MutPtr Rec3)))
                                     (ptr-cast (ptr-addr-of ws) : (Ptr i64))))))
    (set! s (+ s (+ r2.a (+ (* r2.b 2) (* r2.c 3)))))
    ;; An overlapping copy to a lower address must not reload stored bytes.
    (set! s (+ s (unsafe (copy_no_gp (ptr-cast (ptr-addr-of ops) : (Ptr (MutPtr Rec3)))
                                     (ptr-cast (ptr-addr-of ws) : (Ptr i64))))))
    (let [k : i64 0]
      (while (< k 7) (set! s (+ s (* k (cast (unsafe (ptr-read (ptr-offset ovp k))) : i64)))) (set! k (+ k 1))))
    (when (= mode 1) (set! s (shift_i64 s (- 0 mode))))
    (when (= mode 2) (set! s (shift_i64 s (* mode 33))))
    (when (= mode 3) (set! s (cast (shift_i32 (cast s : i32) (cast (+ mode 30) : i32)) : i64)))
    (when (= mode 4) (set! s (cast (shift_u64 (cast s : u64) (cast (- 0 mode) : u64)) : i64)))
    (when (= mode 5) (set_globals 65) (set! s (shift_global s (cast 1 : u32))))
    (bit-and s 127)))
"))

(test
  mir-coverage-tail-shapes-run
  (let
    [src0 (coverage-tail-program-source 0)]
    (match (test_support.compiler-backend-lower-source-for-target
      (string.copy (& src0))
      (be_state.CompilerBackendTarget.Linux))
      [(Ok prog spans owner)
        (match (opt.optimize-program-with-spans-and-level (& prog) spans 1)
          [(Program opt-prog opt-spans)
            (let
              [pools (ast.ast-node-pool-reader-context-current)]
              [ps (profile_state.compiler-profile-state-new)]
              [st
                (be_state.compiler-backend-state-new
                  (ci.intern-compat-state-capture-active))]
              (be_state.compiler-backend-state-set-opt-level! st 1)
              (be_state.compiler-backend-state-set-closed-link! st true)
              (let
                [u
                  (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                    st
                    pools
                    opt-prog
                    (be_state.CompilerBackendTarget.Linux)
                    (be_state.CompilerBackendMode.Scalar)
                    opt-spans
                    true
                    false
                    ps)
                    [(Ok u) u]
                    [(Err e) (io.panic (deref e).message)])]
                [shifts : (Array String 4)
                  (array "shift_global" "shift_i64" "shift_i32" "shift_u64")]
                [plain : (Array String 4)
                  (array "flag_branch" "fn_pick" "tag_compare" "copy_no_gp")]
                (for [k (iterator.range 0 4)]
                  (test.assert-true
                    (and
                      (>=
                        (unit-fn-op-count
                          (& u)
                          (& (array-ref shifts k))
                          mir_obj.mir-op-shift-cl)
                        1)
                      (>=
                        (unit-fn-op-count
                          (& u)
                          (& (array-ref shifts k))
                          mir_obj.mir-op-call-sym)
                        1))
                    (str_cat.str-cat
                      "a guarded shift must emit via -O1 MIR: "
                      (string.copy (& (array-ref shifts k))))))
                (for [k (iterator.range 0 4)]
                  (test.assert-true
                    (>=
                      (unit-fn-op-count
                        (& u)
                        (& (array-ref plain k))
                        mir_obj.mir-op-ret)
                      0)
                    (str_cat.str-cat
                      "must emit via -O1 MIR: "
                      (string.copy (& (array-ref plain k))))))
                (lower.compiler-lower-arena-state-release!
                  (lower.compiler-lower-state-arenas owner))))])]
      [(Err diag) (io.panic (deref diag).message)]))
  (let
    ;; Mode 0 exits with the folded results; every other one aborts in a shift
    ;; guard whose handler exits with `count * 3 + width` (+ 100 if unsigned).
    [codes : (Array i64 6) (array 99 61 6 131 152 3)]
    (for [mode (iterator.range 0 6)]
      (let
        [src (coverage-tail-program-source mode)]
        [mir-out (checked-ops-build-run (& src) 1 9)]
        (when
          (cfg linux true false)
          (test.assert-true
            (string.is-string-prefix-at
              (& mir-out)
              (&
                (str_cat.str-cat
                  (string.int->string (array-ref codes mode))
                  "|"))
              0)
            "exit code; a rejected count reaches the handler with its width and sign"))))))

(test
  mir-platform-call-passes-string-words
  ;; The sixth argument's two words do not fit in %r9, so both go to the stack
  ;; and the seventh argument takes %r9, as the legacy bank walk places them.
  (match (test_support.compiler-backend-lower-source-for-target
    "(unsafe (extern (str-sink [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [m : String] [g : i64]) : i64
  (:symbol \"str_sink_c\")))
(define (str_platform [m : String] [k : i64]) (:cold) : i64
  (unsafe (str-sink 1 2 3 4 5 m k)))
(define (main) : i64 (str_platform \"abc\" 7))
"
    (be_state.CompilerBackendTarget.Linux))
    [(Ok prog spans owner)
      (match (opt.optimize-program-with-spans-and-level (& prog) spans 1)
        [(Program opt-prog opt-spans)
          (let
            [pools (ast.ast-node-pool-reader-context-current)]
            [ps (profile_state.compiler-profile-state-new)]
            [st
              (be_state.compiler-backend-state-new
                (ci.intern-compat-state-capture-active))]
            (be_state.compiler-backend-state-set-opt-level! st 1)
            (be_state.compiler-backend-state-set-closed-link! st true)
            (let
              [u
                (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                  st
                  pools
                  opt-prog
                  (be_state.CompilerBackendTarget.Linux)
                  (be_state.CompilerBackendMode.Scalar)
                  opt-spans
                  true
                  false
                  ps)
                  [(Ok u) u]
                  [(Err e) (io.panic (deref e).message)])]
              [words : i64 0]
              [last-reg : bool false]
              (for [fi (iterator.range 0 u.fn-units.len)]
                (when
                  (string.contains
                    (& (array-ref u.fn-units.slots fi).symbol)
                    "str_platform")
                  (let
                    [start : i64 (array-ref u.fn-units.slots fi).instr-start]
                    [len : i64 (array-ref u.fn-units.slots fi).instr-len]
                    (for [ii (iterator.range start (+ start len))]
                      (let
                        [ins : mir_obj.MirInstr
                          (array-ref u.fn-instrs.slots ii)]
                        [op : i64 (cast ins.op : i64)]
                        (when (= op mir_obj.mir-op-call-sym) (break))
                        (when
                          (and
                            (= op mir_obj.mir-op-store-r)
                            (= (cast ins.src1 : i64) mir_leaf.r-rsp)
                            (or (= ins.imm 0) (= ins.imm 8)))
                          (set! words (bit-or words (+ 1 (shr ins.imm 3)))))
                        (when
                          (and
                            (or
                              (= op mir_obj.mir-op-mov-rr)
                              (= op mir_obj.mir-op-load))
                            (= (cast ins.dst : i64) 9))
                          (set! last-reg true)))))))
              (test.assert-i64-eq words 3 "both String words are stack slots")
              (test.assert-true last-reg "the next argument takes %r9")
              (lower.compiler-lower-arena-state-release!
                (lower.compiler-lower-state-arenas owner))))])]
    [(Err diag) (io.panic (deref diag).message)]))

;; IR text symbols never carry a builtin id, so `@guard` stands in for the
;; runtime entry that lowering and devirtualization call by its fixed id.
(define (bind-runtime-guard-callees!
  [fns : (&mut fns ir.CompilerIrFunctionSeq)]) : unit
  (match (ir.compiler-ir-function-seq-take! fns 0)
    [(Function name params ret vars (Array blocks) abi cold?)
      (for [b (iterator.range 0 blocks.len)]
        (match (ir.compiler-ir-block-seq-take! (&mut blocks) b)
          [(Block label instrs)
            (for [i (iterator.range 0 instrs.len)]
              (let
                [instr (ir.compiler-ir-instr-seq-take! (&mut instrs) i)]
                [mode : i64
                  (match (& instr)
                    [(Call _ name _ _)
                      (if (string.eq (ir.compiler-ir-symbol-text name) "guard")
                        1
                        0)]
                    [(TailCall name _ _)
                      (if (string.eq (ir.compiler-ir-symbol-text name) "guard")
                        2
                        0)]
                    [_ 0])]
                (cond
                  [(= mode 1)
                    (match instr
                      [(Call dst _ args ty)
                        (set!
                          (array-ref instrs.slots i)
                          (Call
                            dst
                            cbi.compiler-builtin-id-tl-oob-abort
                            args
                            ty))]
                      [_ unit])]
                  [(= mode 2)
                    (match instr
                      [(TailCall _ args ty)
                        (set!
                          (array-ref instrs.slots i)
                          (TailCall
                            cbi.compiler-builtin-id-tl-oob-abort
                            args
                            ty))]
                      [_ unit])]
                  [else (set! (array-ref instrs.slots i) instr)])))
            (set!
              (array-ref blocks.slots b)
              (ir.CompilerIrBlock.Block label instrs))]))
      (set!
        (array-ref fns.slots 0)
        (ir.CompilerIrFunction.Function
          name
          params
          ret
          vars
          (Array blocks)
          abi
          cold?))]))

;; Small COFF programs admit plain guards in function sections. Located
;; ones use MIR above the section limit. Pass the count directly to the
;; production policy so both cases need only one fixture function.
(define (win64-abort-unit
  [check : (& str)]
  [caller? : bool]
  [located? : bool]
  [lvl : i64]) : mir_obj.MirObjectUnit
  (let
    [target (be_state.CompilerBackendTarget.Windows)]
    [prog
      (irt.program
        (str_cat.str-cat
          "extern @tl_oob_abort symbol \"six\" : (-> u64 u64 u64 u64 u64 u64 u64) abi c
extern @tl_div_abort symbol \"wrong_div\" : (-> u64) abi c
extern @tl_shift_abort symbol \"wrong_shift\" : (-> u64) abi c
function @probe(x=%0:u64, n=%1:u64) -> u64 vars 4 cold {
entry:
  "
          (if caller?
            "%2 = call tl_oob_abort(%0, %1, 3, 4, 5, 6) : u64\n  "
            "")
          (string.copy check)
          (if (string.contains check "guard()")
            "\n}"
            "\n  return %0\n}")))]
    [spans (ir.compiler-source-spans-empty)]
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [bases (ast.ast-node-pool-reader-type-segment-bases)]
    [scratch (arena.make)]
    [sink (mir_obj.mir-data-sink-attach! st target)]
    (be_state.compiler-backend-state-set-opt-level! st lvl)
    (be_state.compiler-backend-state-set-emission-target-policy!
      st
      (be_state.compiler-backend-target-policy-new target))
    (be_state.compiler-backend-state-set-function-sections!
      st
      (if located?
        (+ 1 be_state.compiler-backend-coff-function-section-limit)
        1))
    (when
      located?
      (set!
        spans
        (ir.compiler-source-spans-insert-instr-located
          spans
          (ir.compiler-ir-symbol-typed-id (ir.compiler-ir-test-symbol "probe"))
          (& (irt.instr (string.copy check)))
          (ci.intern "probe.tl")
          (ast.ast-source-span 2 3 2 4))))
    (match (ir.compiler-ir-clone-program-shell
      (ast.ast-node-pool-reader-context-current)
      (& prog))
      [(Program _ fns exts _)
        ;; IR text gives both identities IR symbols. Source lowering keeps
        ;; the parsed spelling as the source id, where the alias can collide
        ;; with a fixed fault builtin.
        (for [i (iterator.range 0 exts.len)]
          (match (ir.compiler-ir-extern-seq-take! (&mut exts) i)
            [(Extern
                id
                _
                name
                ty
                abi
                link
                inputs
                provided
                storage
                data?
                global
                cold?)
              (set!
                (array-ref exts.slots i)
                (ir.CompilerIrExtern.Extern
                  id
                  (ci.intern (ir.compiler-ir-symbol-text id))
                  name
                  ty
                  abi
                  link
                  inputs
                  provided
                  storage
                  data?
                  global
                  cold?))]))
        (bind-runtime-guard-callees! (&mut fns))
        (let
          [func
            (ir.clone-compiler-ir-function
              (ir.compiler-ir-function-seq-borrow (& fns) 0))]
          [plan
            (match (test_support.compiler-backend-runtime-plan-with-backend-state
              st
              prog)
              [(Ok p) p]
              [(Err _) (io.panic "abort plan")])]
          [pi
            (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
              st
              bases
              (& (ir.compiler-ir-global-seq-empty))
              (& fns)
              (& exts)
              (profile_state.compiler-profile-state-new))]
          [idx
            (be_state.compiler-backend-source-span-index-build-with-backend-state
              st
              (& (ir.compiler-source-spans-empty)))]
          [wave : mir_leaf.MirO2Wave
            (mir_leaf.MirO2Wave 0 0 0 (__tl_make-array mir_leaf.O2Plan 0))]
          [efns : ir.CompilerIrFunctionSeq
            (ir.CompilerIrFunctionSeq
              (__tl_make-array ir.CompilerIrFunction 0)
              0)]
          [eord : (__tl_dyn-array i64) (__tl_make-array i64 0)]
          (match (mir_leaf.mir-try-emit-leaf-function-for-mode!
            (&mut wave)
            (& efns)
            (& eord)
            0
            0
            bases
            target
            false
            false
            false
            plan
            pi
            (& func)
            (& (ir.compiler-ir-global-seq-empty))
            true
            false
            (arena.raw-handle scratch)
            0
            -1
            (& spans)
            (& idx))
            [(Some _) unit]
            [(None)
              (io.panic
                (str_cat.str-cat
                  "Win64 abort probe missed MIR at -O"
                  (string.int->string lvl)
                  ": "
                  (string.copy check)))]))])
    (arena.destroy-safe! scratch)
    (be_debug.compiler-backend-emit-abort-bounds! sink target false)
    (mir_obj.mir-data-sink-finish
      sink
      (text_buf.append
        (text_buf.empty)
        (be_debug.compiler-backend-abort-table-trailer
          target
          false
          (mir_obj.mir-data-sink-abort-kinds sink.address)
          false
          false
          false)))))

;; Follow the guard's taken edge. The successful return's stack restores
;; precede the cold stub in layout but never execute on this path.
(define (abort-call-depth [u : (& mir_obj.MirObjectUnit)] [caller? : bool]) : i64
  (let
    [depth : i64 0]
    [args : i64 0]
    [cold? false]
    [i : i64 0]
    (while (< i u.fn-instrs.len)
      (let
        [ins (array-ref u.fn-instrs.slots i)]
        [op (cast ins.op : i64)]
        (+= i 1)
        (cond
          [(= op mir_obj.mir-op-jcc)
            (set! cold? true)
            (set! i (array-ref u.fn-block-starts.slots ins.imm))]
          [(= op mir_obj.mir-op-push-r) (+= depth 8)]
          [(= (written-dst ins) mir_leaf.r-rsp)
            (test.assert-true
              (and
                (= op mir_obj.mir-op-alu-ri)
                (= (cast ins.cc : i64) mir_obj.mir-alu-sub))
              "unexpected stack adjustment")
            (+= depth ins.imm)]
          [(and
              (= op mir_obj.mir-op-store-i)
              (= (cast ins.src1 : i64) mir_leaf.r-rsp))
            (let
              [off (mir_obj.mir-instr-disp ins)]
              (when (= off 32) (set! args (bit-or args 1)))
              (when (= off 40) (set! args (bit-or args 2))))]
          [(= op mir_obj.mir-op-call-sym)
            (if (not cold?)
              (begin
                (test.assert-true
                  (string.eq (& (array-ref u.fn-syms.slots ins.imm)) "six")
                  "explicit calls retain the extern alias")
                (test.assert-i64-eq
                  args
                  3
                  "Win64 arguments 5 and 6 follow the home area"))
              (begin
                (test.assert-i64-eq
                  args
                  (if caller?
                    3
                    0)
                  "outgoing stack arguments")
                (return depth)))]
          [else unit])))
    (io.panic "missing MIR abort call")))

;; The probe ends in call + ud2. Resolve its own .text and unwind record
;; since the lookup stub also has a .text COMDAT and a .pdata record.
(define (abort-unwind-depth
  [bytes : (& str)]
  [located? : bool]
  [handler : (& str)]) : i64
  (let
    [raw (buf.to-array (buf.from-string (string.copy bytes)))]
    [o
      (match (coff.read (& raw) (& (coff.default-limits)))
        [(Object obj) obj]
        [_ (io.panic "invalid abort COFF")])]
    [section : i64 0]
    (for [i (iterator.range 0 o.symbols.len)]
      (let
        [s (& (array-ref o.symbols.slots i))]
        (when (string.eq (& s.name) "_tl_probe") (set! section s.section))))
    (when (= section 0) (io.panic "missing probe symbol"))
    (let
      [code (& (array-ref o.sections.slots (- section 1)))]
      [pc (- code.size 2)]
      [at (+ code.offset pc)]
      [depth : i64 0]
      [row? : bool false]
      [target : String ""]
      ;; The located call reaches a local jump at .text+0. Plain calls
      ;; relocate the call operand itself, even with a same-named extern.
      (for [r
        (iterator.range
          code.first-relocation
          (+ code.first-relocation code.relocation-count))]
        (let
          [rel (& (array-ref o.relocations.slots r))]
          (when
            (=
              rel.offset
              (if located?
                1
                (- pc 4)))
            (set!
              target
              (let
                [sym (coff.slot-symbol (& o) rel.symbol)]
                (string.copy (& sym.name)))))))
      (test.assert-owned-string-eq
        target
        (if located?
          (str_cat.str-cat "tl_site_" (string.copy handler) "_at")
          (string.copy handler))
        "implicit guard relocation must name the runtime")
      (test.assert-i64-eq
        (layout.compiler-object-layout-u8-at bytes (- at 5))
        0xe8
        "abort call")
      (test.assert-i64-eq
        (layout.compiler-object-layout-u16-at bytes at)
        0x0b0f
        "abort return PC")
      (for [i (iterator.range 0 o.sections.len)]
        (let
          [s (& (array-ref o.sections.slots i))]
          (when
            (string.is-string-prefix-at (& s.name) ".rdata$TLAS" 0)
            ;; REL32's base is four bytes beyond the row field.
            (test.assert-i64-eq
              (layout.compiler-object-layout-u32-at bytes (+ s.offset 8))
              (+ pc 4)
              "abort row PC")
            (set! row? true))
          (when
            (string.eq (& s.name) ".pdata")
            (let
              [r s.first-relocation]
              [fn
                (coff.slot-symbol
                  (& o)
                  (array-ref o.relocations.slots r).symbol)]
              (when
                (= fn.section section)
                (let
                  [x
                    (coff.slot-symbol
                      (& o)
                      (array-ref o.relocations.slots (+ r 2)).symbol)]
                  [base
                    (+
                      (array-ref o.sections.slots (- x.section 1)).offset
                      (layout.compiler-object-layout-u32-at
                        bytes
                        (+ s.offset 8)))]
                  [start (layout.compiler-object-layout-u32-at bytes s.offset)]
                  [end
                    (layout.compiler-object-layout-u32-at bytes (+ s.offset 4))]
                  (test.assert-true
                    (and (<= start pc) (< pc end))
                    "SEH must cover the abort return PC")
                  (for [k
                    (iterator.range
                      0
                      (layout.compiler-object-layout-u8-at bytes (+ base 2)))]
                    (let
                      [op
                        (layout.compiler-object-layout-u8-at
                          bytes
                          (+ base (+ 5 (* k 2))))]
                      (match (bit-and op 15)
                        [0 (+= depth 8)] ;; PUSH_NONVOL
                        [2 (+= depth (* 8 (+ 1 (shr op 4))))] ;; ALLOC_SMALL
                        [_ (io.panic "unexpected probe unwind opcode")])))))))))
      (test.assert-true (= row? located?) "only located calls have packed rows")
      depth)))

(test
  mir-win64-abort-unwind
  (cbi.compiler-builtin-initialize-for-parse!)
  ;; A trap only at the end of the function lets a returning provider
  ;; fall through from the first guard into the next one.
  (let
    [u
      (win64-abort-unit
        "bounds_check %0, %1 message \"ok\"\n  %3 = div %0, %1 : u64"
        false
        false
        1)]
    [calls : i64 0]
    (for [i (iterator.range 0 u.fn-instrs.len)]
      (when
        (=
          (cast (array-ref u.fn-instrs.slots i).op : i64)
          mir_obj.mir-op-call-sym)
        (+= calls 1)
        (test.assert-i64-eq
          (cast (array-ref u.fn-instrs.slots (+ i 1)).op : i64)
          mir_obj.mir-op-ud2
          "every plain abort call must trap on return")))
    (test.assert-i64-eq calls 2 "both implicit abort stubs must be present"))
  (let
    [safe
      (array
        "%3 = div %0, 7 : u64"
        "%3 = div %0, -9223372036854775808 : u64"
        "%3 = div %0, -9223372036854775807 : u64"
        "%2 = bit_and %1, 63 : u64\n  %3 = shl %0, %2 : u64")]
    (for [check (& safe)]
      (let
        [u (win64-abort-unit check false false 1)]
        (test.assert-i64-eq
          (array-ref u.fn-units.slots 0).seh-push-count
          -1
          "guard-free leaves stay frameless"))))
  (let
    [cases
      (array
        "bounds_check %0, %1 message \"ok\""
        "%3 = div %0, %1 : u64"
        "%3 = shl %0, %1 : u64")]
    [handlers (array "tl_oob_abort" "tl_div_abort" "tl_shift_abort")]
    ;; The probe is cold and straight-line, so -O2 lowers it framed as well; a
    ;; function without machine code panics in `win64-abort-unit`.
    (for [i (iterator.range 0 (array-length cases))]
      ;; The -O2 plan homes the shifted value in %rcx, which MIR declines.
      (for [mode
        (iterator.range
          0
          (if (= i 2)
            4
            8))]
        (let
          [caller? (< (% mode 4) 2)]
          [located? (= (% mode 2) 1)]
          [u
            (win64-abort-unit
              (& (array-ref cases i))
              caller?
              located?
              (+ 1 (/ mode 4)))]
          [live (abort-call-depth (& u) caller?)]
          [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
          (test.assert-i64-eq
            live
            (abort-unwind-depth
              (& obj.bytes)
              located?
              (& (array-ref handlers i)))
            "abort stack vs SEH")
          (test.assert-i64-eq (% live 16) 8 "aligned Win64 abort call")
          (unless
            caller?
            (test.assert-i64-eq
              live
              (if located?
                8
                40)
              "only the plain external call also needs caller home space")))))))

;; An implicit guard call is often the function's only outgoing call, and no
;; extern declares its callee. It still owes the provider 32 bytes of home
;; space, and no call form may continue past it. The unit form is the total
;; switch's trap block.
(test
  mir-win64-runtime-guard-calls
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [forms
      (array
        "%2 = call guard() : never"
        "tailcall guard() : u64"
        "%2 = call guard() : unit\n  jump entry"
        "%2 = call guard() : u64\n  return %2")]
    (for [k (iterator.range 0 (* 2 (length forms)))]
      (let
        [f (/ k 2)]
        [u (win64-abort-unit (array-ref forms f) false false (+ 1 (% k 2)))]
        [depth : i64 0]
        [i : i64 0]
        (while (!=
          (cast (array-ref u.fn-instrs.slots i).op : i64)
          mir_obj.mir-op-call-sym)
          (let
            [ins (array-ref u.fn-instrs.slots i)]
            (cond
              [(= (cast ins.op : i64) mir_obj.mir-op-push-r) (+= depth 8)]
              [(= (written-dst ins) mir_leaf.r-rsp) (+= depth ins.imm)]
              [else unit]))
          (+= i 1))
        (test.assert-i64-eq depth 40 "home space and alignment at the guard")
        (test.assert-i64-eq
          (cast (array-ref u.fn-instrs.slots (+ i 1)).op : i64)
          mir_obj.mir-op-ud2
          "a returning provider must trap")
        ;; The unwind reader expects the trap to end the function.
        (when
          (< f 2)
          (let
            [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
            (test.assert-i64-eq
              (abort-unwind-depth (& obj.bytes) false "tl_oob_abort")
              depth
              "SEH at the guard's return PC")))))))

(define (linux-abort-span-index-unit
  [spans : (& ir.CompilerSourceSpans)]
  [index-spans : ir.CompilerSourceSpans]
  [debug? : bool]) : mir_obj.MirObjectUnit
  (let
    [target (be_state.CompilerBackendTarget.Linux)]
    [prog
      (irt.program
        "function @probe(x=%0:u64, n=%1:u64) -> u64 vars 5 {
entry:
  bounds_check %0, %1 message \"ok\"
  %3 = div %0, %1 : u64
  %4 = shl %3, %1 : u64
  return %4
}")]
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [bases (ast.ast-node-pool-reader-type-segment-bases)]
    [scratch (arena.make)]
    [sink (mir_obj.mir-data-sink-attach! st target)]
    (be_state.compiler-backend-state-set-opt-level! st 1)
    (be_state.compiler-backend-state-set-debug-info! st debug?)
    (be_state.compiler-backend-state-set-emission-target-policy!
      st
      (be_state.compiler-backend-target-policy-new target))
    (match (ir.compiler-ir-clone-program-shell
      (ast.ast-node-pool-reader-context-current)
      (& prog))
      [(Program _ fns exts _)
        (let
          [func
            (ir.clone-compiler-ir-function
              (ir.compiler-ir-function-seq-borrow (& fns) 0))]
          [plan
            (match (test_support.compiler-backend-runtime-plan-with-backend-state
              st
              prog)
              [(Ok p) p]
              [(Err _) (io.panic "abort span index plan")])]
          [pi
            (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
              st
              bases
              (& (ir.compiler-ir-global-seq-empty))
              (& fns)
              (& exts)
              (profile_state.compiler-profile-state-new))]
          [idx
            (be_state.compiler-backend-source-span-index-build-with-backend-state
              st
              (& index-spans))]
          [wave : mir_leaf.MirO2Wave
            (mir_leaf.MirO2Wave 0 0 0 (__tl_make-array mir_leaf.O2Plan 0))]
          [efns : ir.CompilerIrFunctionSeq
            (ir.CompilerIrFunctionSeq
              (__tl_make-array ir.CompilerIrFunction 0)
              0)]
          [eord : (__tl_dyn-array i64) (__tl_make-array i64 0)]
          (match (mir_leaf.mir-try-emit-leaf-function-for-mode!
            (&mut wave)
            (& efns)
            (& eord)
            0
            0
            bases
            target
            false
            false
            false
            plan
            pi
            (& func)
            (& (ir.compiler-ir-global-seq-empty))
            true
            false
            (arena.raw-handle scratch)
            0
            -1
            spans
            (& idx))
            [(Some _) unit]
            [(None) (io.panic "Linux abort span-index probe missed MIR")]))])
    (arena.destroy-safe! scratch)
    (be_debug.compiler-backend-emit-abort-bounds! sink target false)
    (mir_obj.mir-data-sink-finish
      sink
      (text_buf.append
        (text_buf.empty)
        (be_debug.compiler-backend-abort-table-trailer
          target
          false
          (mir_obj.mir-data-sink-abort-kinds sink.address)
          false
          false
          false)))))

(define (assert-abort-rows-eq
  [actual : (& mir_obj.MirObjectUnit)]
  [expected : (& mir_obj.MirObjectUnit)]
  [label : (& str)]) : unit
  (test.assert-i64-eq
    actual.fn-rows.len
    expected.fn-rows.len
    (string.copy label))
  (for [i (iterator.range 0 actual.fn-rows.len)]
    (let
      [a (& (array-ref actual.fn-rows.slots i))]
      [e (& (array-ref expected.fn-rows.slots i))]
      (test.assert-i64-eq a.kind e.kind (string.copy label))
      (test.assert-i64-eq a.loc e.loc (string.copy label))
      (test.assert-owned-string-eq
        (string.copy (& a.text))
        (string.copy (& e.text))
        (string.copy label)))))

(test
  mir-abort-sites-span-index
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [probe-sym
      (ir.compiler-ir-symbol-typed-id (ir.compiler-ir-test-symbol "probe"))]
    [other-sym
      (ir.compiler-ir-symbol-typed-id (ir.compiler-ir-test-symbol "other"))]
    [bounds-ins (irt.instr "bounds_check %0, %1 message \"ok\"")]
    [div-ins (irt.instr "%3 = div %0, %1 : u64")]
    [path-id (ci.intern "probe.tl")]
    [other-spans
      (ir.compiler-source-spans-insert-instr-located
        (ir.compiler-source-spans-empty)
        other-sym
        (& div-ins)
        path-id
        (ast.ast-source-span 5 2 5 9))]
    ;; 1. Absent function with linked index: 0 rows in non-debug and debug.
    [absent-nd
      (linux-abort-span-index-unit
        (& other-spans)
        (ir.compiler-source-spans-escape (& other-spans))
        false)]
    [absent-dbg
      (linux-abort-span-index-unit
        (& other-spans)
        (ir.compiler-source-spans-escape (& other-spans))
        true)]
    (test.assert-i64-eq absent-nd.fn-rows.len 0 "absent non-debug has no rows")
    (test.assert-i64-eq absent-dbg.fn-rows.len 0 "absent debug has no rows")
    ;; 2. Present function with duplicate keys (newest wins) + unlocated shift:
    ;; non-debug indexed, debug indexed, and unindexed (None) fallback all match.
    (let
      [present-spans
        (ir.compiler-source-spans-insert-instr-located
          (ir.compiler-source-spans-insert-instr-located
            (ir.compiler-source-spans-insert-instr-located
              (ir.compiler-source-spans-escape (& other-spans))
              probe-sym
              (& bounds-ins)
              path-id
              (ast.ast-source-span 20 5 20 12))
            probe-sym
            (& div-ins)
            path-id
            (ast.ast-source-span 10 1 10 8))
          probe-sym
          (& div-ins)
          path-id
          (ast.ast-source-span 42 7 42 15))]
      [nd-indexed
        (linux-abort-span-index-unit
          (& present-spans)
          (ir.compiler-source-spans-escape (& present-spans))
          false)]
      [dbg-indexed
        (linux-abort-span-index-unit
          (& present-spans)
          (ir.compiler-source-spans-escape (& present-spans))
          true)]
      [nd-fallback
        (linux-abort-span-index-unit
          (& present-spans)
          (ir.compiler-source-spans-empty)
          false)]
      ;; 3. Linked index without `probe` must never fall back to scanning `spans`.
      [stale-linked
        (linux-abort-span-index-unit
          (& present-spans)
          (ir.compiler-source-spans-escape (& other-spans))
          false)]
      (test.assert-i64-eq nd-indexed.fn-rows.len 2 "bounds + div located")
      (test.assert-i64-eq
        (array-ref nd-indexed.fn-rows.slots 0).kind
        1
        "bounds kind")
      (test.assert-i64-eq
        (array-ref nd-indexed.fn-rows.slots 0).loc
        (be_debug.compiler-backend-abort-row-location 20 5)
        "bounds location")
      (test.assert-i64-eq
        (array-ref nd-indexed.fn-rows.slots 1).kind
        2
        "div kind")
      (test.assert-i64-eq
        (array-ref nd-indexed.fn-rows.slots 1).loc
        (be_debug.compiler-backend-abort-row-location 42 7)
        "duplicate key newest-wins location")
      (assert-abort-rows-eq
        (& nd-indexed)
        (& dbg-indexed)
        "non-debug vs debug parity")
      (assert-abort-rows-eq
        (& nd-indexed)
        (& nd-fallback)
        "indexed vs (None) fallback parity")
      (test.assert-i64-eq
        stale-linked.fn-rows.len
        0
        "linked index absent key must not scan whole-program spans"))))

;; IR text parsed as a program; imported arrays get 16 MiB of storage.
(define (ir-text-program [text : (& str)] [main? : bool]) : ir.CompilerIrProgram
  (match (irt.program (string.copy text))
    [(Program globals fns exts auth)
      (for [i (iterator.range 0 exts.len)]
        (match (ir.compiler-ir-extern-seq-take! (&mut exts) i)
          [(Extern
              id
              source
              name
              ty
              abi
              link
              inputs
              provided
              storage
              data?
              _
              cold?)
            (set!
              (array-ref exts.slots i)
              (ir.CompilerIrExtern.Extern
                id
                source
                name
                ty
                abi
                link
                inputs
                provided
                storage
                data?
                (match (& ty)
                  [(Array _ _) (ir.CompilerIrGlobalStorage.Inline 16777216 8)]
                  [_ (ir.CompilerIrGlobalStorage.Word)])
                cold?))]))
      (if main?
        (let
          [main-fn
            (ir.CompilerIrFunction.Function
              cbi.compiler-builtin-id-fix-main
              (ir.compiler-ir-param-seq-empty)
              (ast.AstType.I64)
              1
              (irt.blocks "entry:\n  return 0")
              (ir.CompilerIrFunctionAbi.Ordinary)
              false)]
          (ir.CompilerIrProgram.Program
            globals
            (ir.compiler-ir-function-seq-prepend main-fn fns)
            exts
            auth))
        (ir.CompilerIrProgram.Program globals fns exts auth))]))

;; IR text emitted as one object without an entry.
(define (ir-unit
  [text : (& str)]
  [target : be_state.CompilerBackendTarget]
  [lvl : i64]
  [closed? : bool]) : mir_obj.MirObjectUnit
  (ir-debug-unit text target lvl closed? false))

;; IR text emitted as one closed executable image with a synthetic `main`, so
;; switches are not disabled by library-object or COFF function sections.
(define (ir-exec-unit
  [text : (& str)]
  [target : be_state.CompilerBackendTarget]
  [lvl : i64]) : mir_obj.MirObjectUnit
  (let
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [prog (ir-text-program text true)]
    (be_state.compiler-backend-state-set-opt-level! st lvl)
    (be_state.compiler-backend-state-set-closed-link! st true)
    (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
      st
      (ast.ast-node-pool-reader-context-current)
      prog
      target
      (be_state.CompilerBackendMode.Scalar)
      (ir.compiler-source-spans-empty)
      true
      false
      (profile_state.compiler-profile-state-new))
      [(Ok u) u]
      [(Err d) (io.panic (deref d).message)])))

(define (ir-debug-unit
  [text : (& str)]
  [target : be_state.CompilerBackendTarget]
  [lvl : i64]
  [closed? : bool]
  [debug? : bool]) : mir_obj.MirObjectUnit
  (ir-mode-unit
    text
    target
    lvl
    closed?
    debug?
    (be_state.CompilerBackendMode.Scalar)))

(define (ir-mode-unit
  [text : (& str)]
  [target : be_state.CompilerBackendTarget]
  [lvl : i64]
  [closed? : bool]
  [debug? : bool]
  [mode : be_state.CompilerBackendMode]) : mir_obj.MirObjectUnit
  (let
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [prog (ir-text-program text false)]
    (be_state.compiler-backend-state-set-opt-level! st lvl)
    (be_state.compiler-backend-state-set-optimize-for-size! st (= lvl 3))
    (be_state.compiler-backend-state-set-closed-link! st closed?)
    (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
      st
      (ast.ast-node-pool-reader-context-current)
      prog
      target
      mode
      (ir.compiler-source-spans-empty-with-debug debug?)
      false
      false
      (profile_state.compiler-profile-state-new))
      [(Ok u) u]
      [(Err d) (io.panic (deref d).message)])))

;; The internal error, notes and all, that ends the emission of a program with a
;; function typed MIR refuses; "" when it takes them all.
(define (ir-refusal
  [text : (& str)]
  [target : be_state.CompilerBackendTarget]
  [lvl : i64]
  [mode : be_state.CompilerBackendMode]) : String
  (let
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [prog (ir-text-program text false)]
    (be_state.compiler-backend-state-set-opt-level! st lvl)
    (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
      st
      (ast.ast-node-pool-reader-context-current)
      prog
      target
      mode
      (ir.compiler-source-spans-empty)
      false
      false
      (profile_state.compiler-profile-state-new))
      [(Ok _) ""]
      [(Err d)
        (str_cat.str-cat
          (cdiag.compiler-diagnostic-code-or-empty (& (deref d)))
          " "
          (cdiag.compiler-diagnostic-render (deref d)))])))

;; Asserts that both targets refuse `text`'s function `name` for `reason` at every
;; level.
(define (assert-refused
  [text : (& str)]
  [mode : be_state.CompilerBackendMode]
  [name : (& str)]
  [reason : (& str)]
  [instr : (& str)]) : unit
  (for [k (iterator.range 0 8)]
    (let
      [got
        (ir-refusal
          text
          (if (< k 4)
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendTarget.Windows))
          (% k 4)
          mode)]
      [want
        (str_cat.str-cat
          "E0726 :1:1: internal compiler error: no machine code for function `"
          (string.copy name)
          "` ("
          (string.copy reason)
          ")")]
      (unless
        (and
          (string.contains (& got) (& want))
          (string.contains (& got) instr)
          (string.contains
            (& got)
            "note: this is a bug in the compiler, not in your program"))
        (io.panic (str_cat.str-cat "expected " want ", got: " got))))))

;; The instructions of `needle` with opcode `op` and width `w`, or -1.
(define (unit-fn-width-count
  [u : (& mir_obj.MirObjectUnit)]
  [needle : (& str)]
  [op : i64]
  [w : i64]) : i64
  (for [fi (iterator.range 0 u.fn-units.len)]
    (when
      (string.contains (& (array-ref u.fn-units.slots fi).symbol) needle)
      (let
        [start : i64 (array-ref u.fn-units.slots fi).instr-start]
        [len : i64 (array-ref u.fn-units.slots fi).instr-len]
        [n : i64 0]
        (for [ii (iterator.range start (+ start len))]
          (let
            [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots ii)]
            (when
              (and (= (cast ins.op : i64) op) (= (cast ins.width : i64) w))
              (+= n 1))))
        (return n))))
  -1)

;; The stack argument words `needle` copies into its frame before its first
;; call: 8-byte stores to %rsp whose register was just loaded from above it.
(define (param-copies [u : (& mir_obj.MirObjectUnit)] [needle : (& str)]) : i64
  (for [fi (iterator.range 0 u.fn-units.len)]
    (when
      (string.contains (& (array-ref u.fn-units.slots fi).symbol) needle)
      (let
        [start : i64 (array-ref u.fn-units.slots fi).instr-start]
        [len : i64 (array-ref u.fn-units.slots fi).instr-len]
        [frame : i64 (unit-fn-frame u needle)]
        [n : i64 0]
        (for [ii (iterator.range start (- (+ start len) 1))]
          (let
            [ld : mir_obj.MirInstr (array-ref u.fn-instrs.slots ii)]
            [st : mir_obj.MirInstr (array-ref u.fn-instrs.slots (+ ii 1))]
            (when (= (cast ld.op : i64) mir_obj.mir-op-call-sym) (return n))
            (when
              (and
                (= (cast ld.op : i64) mir_obj.mir-op-load)
                (= (cast ld.src1 : i64) mir_leaf.r-rsp)
                (> (mir_obj.mir-instr-disp ld) frame)
                (= (cast st.op : i64) mir_obj.mir-op-store-r)
                (= (cast st.src1 : i64) mir_leaf.r-rsp)
                (= (cast st.src2 : i64) (cast ld.dst : i64)))
              (+= n 1))))
        (return n))))
  -1)

;; The bytes `needle` subtracts from %rsp after its pushes, or -1.
(define (unit-fn-frame [u : (& mir_obj.MirObjectUnit)] [needle : (& str)]) : i64
  (for [fi (iterator.range 0 u.fn-units.len)]
    (when
      (string.contains (& (array-ref u.fn-units.slots fi).symbol) needle)
      (let
        [start : i64 (array-ref u.fn-units.slots fi).instr-start]
        [len : i64 (array-ref u.fn-units.slots fi).instr-len]
        (for [ii (iterator.range start (+ start len))]
          (let
            [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots ii)]
            (when
              (and
                (= (cast ins.op : i64) mir_obj.mir-op-alu-ri)
                (= (cast ins.dst : i64) mir_leaf.r-rsp))
              (return ins.imm))))
        (return 0))))
  -1)

;; Whether `needle`'s MIR frame is addressed off %rbp = %rsp + 112.
(define (anchored-frame? [u : (& mir_obj.MirObjectUnit)] [needle : (& str)]) : bool
  (for [fi (iterator.range 0 u.fn-units.len)]
    (let
      [fu (& (array-ref u.fn-units.slots fi))]
      (when
        (string.contains (& fu.symbol) needle)
        (for [i (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
          (let
            [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
            (when
              (and
                (= (cast ins.op : i64) mir_obj.mir-op-lea-idx)
                (= (cast ins.dst : i64) mir_leaf.r-rbp)
                (= (cast ins.src1 : i64) mir_leaf.r-rsp)
                (= ins.imm 112))
              (return true)))))))
  false)

;; Source emitted as one closed executable object; level 3 is -Os.
(define (src-unit
  [src : (& str)]
  [target : be_state.CompilerBackendTarget]
  [lvl : i64]) : mir_obj.MirObjectUnit
  (match (test_support.compiler-backend-lower-source-for-target
    (string.copy src)
    target)
    [(Ok prog spans owner)
      (match (opt.optimize-program-with-spans-and-level (& prog) spans lvl)
        [(Program opt-prog opt-spans)
          (let
            [st
              (be_state.compiler-backend-state-new
                (ci.intern-compat-state-capture-active))]
            (be_state.compiler-backend-state-set-opt-level! st lvl)
            (be_state.compiler-backend-state-set-optimize-for-size!
              st
              (= lvl 3))
            (be_state.compiler-backend-state-set-closed-link! st true)
            (let
              [u
                (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                  st
                  (ast.ast-node-pool-reader-context-current)
                  opt-prog
                  target
                  (be_state.CompilerBackendMode.Scalar)
                  opt-spans
                  true
                  false
                  (profile_state.compiler-profile-state-new))
                  [(Ok u) u]
                  [(Err d) (io.panic (deref d).message)])]
              (lower.compiler-lower-arena-state-release!
                (lower.compiler-lower-state-arenas owner))
              u))])]
    [(Err d) (io.panic (deref d).message)]))

(test
  mir-cold-functions-are-framed-at-o2
  ;; A guarded caller, a guarded leaf, a caller with a stack argument and
  ;; branching self-recursion, all cold, have machine code at -O2, as warm
  ;; code has.
  (let
    [src
      "(define (add [x : i64]) (:cold) : i64
  (if (= x 0) 3 (+ x (add (- x 1)))))
(define (idx_call [a : (& (Array i64 2))] [i : i64]) (:cold) : i64
  (let [n (add i)] (+ (array-ref (deref a) i) n)))
(define (idx_leaf [a : (& (Array i64 2))] [i : i64]) (:cold) : i64
  (+ (array-ref (deref a) i) 1))
(define (pick [n : i64] [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64]) (:cold) : i64
  (if (= n 0) (+ a (+ b (+ c (+ d (+ e f))))) (+ n (pick (- n 1) b c d e f n))))
(define (stack_call [x : i64]) (:cold) : i64 (+ (pick x x x x x x x) x))
(define (main) : i64
  (let [a : (Array i64 2) (array 7 11)]
    (+ (idx_call (& a) 1) (+ (idx_leaf (& a) 0) (stack_call 2)))))
"]
    (for [k (iterator.range 0 2)]
      (let
        [u
          (src-unit
            (& src)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            2)]
        (for [name (array "idx_call" "idx_leaf" "stack_call" "_add" "_pick")]
          (test.assert-true
            (>= (unit-fn-frame (& u) (& name)) 0)
            (str_cat.str-cat "must emit via -O2 MIR: " (string.copy (& name)))))
        (test.assert-true
          (>= (unit-fn-frame (& u) "main") 0)
          "main also emits via -O2 MIR")))))

;; A plain abort handler is the program's own to replace, and one that returns
;; must not fall into the unchecked operation. On Win64 it also owns 32 bytes
;; of home space below its return address.
(test
  mir-cold-o2-plain-abort-calls
  (cbi.compiler-builtin-initialize-for-parse!)
  (for [k (iterator.range 0 2)]
    (let
      [u
        (ir-unit
          "extern @next symbol \"next\" : (-> i64 i64) abi typelisp
function @leaf_oob(x=%0:i64, n=%1:i64) -> i64 vars 2 cold {
entry:
  bounds_check %0, %1 message \"ok\"
  return %0
}
function @leaf_div(x=%0:i64, n=%1:i64) -> i64 vars 3 cold {
entry:
  %2 = div %0, %1 : i64
  return %2
}
function @call_oob(x=%0:i64, n=%1:i64) -> i64 vars 4 cold {
entry:
  %2 = call next(%0) : i64
  bounds_check %2, %1 message \"ok\"
  %3 = add %0, %2 : i64
  return %3
}"
          (if (= k 0)
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendTarget.Windows))
          2
          true)]
      (for [name (array "leaf_oob" "leaf_div" "call_oob")]
        (let
          [aborts : i64 0]
          [depth : i64 0]
          [entry? : bool true]
          (for [fi (iterator.range 0 u.fn-units.len)]
            (when
              (string.contains (& (array-ref u.fn-units.slots fi).symbol) name)
              (let
                [start : i64 (array-ref u.fn-units.slots fi).instr-start]
                [end : i64 (+ start (array-ref u.fn-units.slots fi).instr-len)]
                (for [i (iterator.range start end)]
                  (let
                    [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
                    [op : i64 (cast ins.op : i64)]
                    (cond
                      ;; The prologue ends at the guard or the first call.
                      [(or
                          (= op mir_obj.mir-op-jcc)
                          (= op mir_obj.mir-op-call-sym))
                        (set! entry? false)]
                      [(and entry? (= op mir_obj.mir-op-push-r)) (+= depth 8)]
                      [(and
                          entry?
                          (= op mir_obj.mir-op-alu-ri)
                          (= (cast ins.dst : i64) mir_leaf.r-rsp))
                        (+= depth ins.imm)]
                      [else unit])
                    (when
                      (and
                        (= op mir_obj.mir-op-call-sym)
                        (string.contains
                          (& (array-ref u.fn-syms.slots ins.imm))
                          "_abort"))
                      (+= aborts 1)
                      (test.assert-true
                        (and
                          (< (+ i 1) end)
                          (=
                            (cast
                              (array-ref u.fn-instrs.slots (+ i 1)).op
                              : i64)
                            mir_obj.mir-op-ud2))
                        "a plain abort call must trap on return")))))))
          (test.assert-true
            (> aborts 0)
            (str_cat.str-cat "no -O2 MIR abort call in " (string.copy name)))
          (when
            (= k 1)
            (test.assert-i64-eq (% depth 16) 8 "aligned Win64 abort call")
            (test.assert-true
              (>= (unit-fn-frame (& u) name) 32)
              "Win64 home space below the abort call")))))))

;; A larger cold frame with a call is addressed off %rbp = %rsp + 112 once the
;; prologue is done. Other frames stay on %rsp and leave %rbp alone.
(test
  mir-larger-cold-frames-are-addressed-off-rbp
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @see symbol \"see\" : (-> (Ptr i64) i64) abi c
function @large(x=%0:i64) -> i64 vars 15 cold {
entry:
  %11 = addr_of %10 storage 10 : i64
  store_ptr %11, %0 : i64
  %12 = call see(%11) : i64
  %13 = load %11 : i64
  %14 = add %12, %13 : i64
  return %14
}
function @little(x=%0:i64) -> i64 vars 11 cold {
entry:
  %7 = addr_of %6 storage 6 : i64
  store_ptr %7, %0 : i64
  %8 = call see(%7) : i64
  %9 = load %7 : i64
  %10 = add %8, %9 : i64
  return %10
}
function @bare(x=%0:i64) -> i64 vars 13 cold {
entry:
  %11 = addr_of %10 storage 10 : i64
  store_ptr %11, %0 : i64
  %12 = load %11 : i64
  return %12
}
function @warm(x=%0:i64) -> i64 vars 15 {
entry:
  %11 = addr_of %10 storage 10 : i64
  store_ptr %11, %0 : i64
  %12 = call see(%11) : i64
  %13 = load %11 : i64
  %14 = add %12, %13 : i64
  return %14
}"]
    ;; -O1, -O2 and -O1 with debug info, each for both targets. Only -O1 frames
    ;; warm functions; a debug frame's %rbp chains to its caller's.
    (for [k (iterator.range 0 6)]
      (let
        [u
          (ir-debug-unit
            (& text)
            (if (= (% k 2) 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            (if (= (/ k 2) 1)
              2
              1)
            true
            (>= k 4))]
        (for [fi (iterator.range 0 u.fn-units.len)]
          (let
            [fu (& (array-ref u.fn-units.slots fi))]
            [large? (and (< k 4) (string.contains (& fu.symbol) "large"))]
            [anchor : i64 -1]
            [uses : i64 0]
            (for [i
              (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
              (let
                [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
                [op : i64 (cast ins.op : i64)]
                [base : i64 (cast ins.src1 : i64)]
                (cond
                  [(and
                    (= op mir_obj.mir-op-lea-idx)
                    (= (cast ins.dst : i64) mir_leaf.r-rbp))
                    (test.assert-true
                      (and
                        (= base mir_leaf.r-rsp)
                        (= ins.imm 112)
                        (= anchor -1)
                        (if (= (% k 2) 0)
                          (= fu.seh-prolog-end 0)
                          (= (- i fu.instr-start) (- fu.seh-prolog-end 1))))
                      "%rbp is set once, closing the Win64 SEH prologue")
                    (set! anchor i)]
                  [(fx.mir-instr-mem? (& ins))
                    (when (= base mir_leaf.r-rbp) (+= uses 1))
                    (test.assert-true
                      (or (= anchor -1) (!= base mir_leaf.r-rsp))
                      "an anchored frame has no %rsp operand left")]
                  [else unit])))
            (test.assert-true
              (= (and (>= anchor 0) (> uses 0)) large?)
              (str_cat.str-cat "frame base of " (string.copy fu.symbol)))))
        (test.assert-true
          (>= (unit-fn-frame (& u) "large") 80)
          "the larger frame comes from MIR")))))

(define (warm-anchor-ir [name : (& str)] [words : i64]) : String
  (let
    [text : String
      (str_cat.str-cat
        "function @"
        name
        "(x=%0:i64) -> i64 vars "
        (string.int->string (+ words 5))
        " {
entry:
")]
    (let
      [a : i64 (+ words 1)]
      [c : i64 (+ words 2)]
      [l : i64 (+ words 3)]
      [n : i64 (+ words 4)]
      (set!
        text
        (str_cat.str-cat
          text
          "  %"
          (string.int->string a)
          " = addr_of %"
          (string.int->string words)
          " storage "
          (string.int->string words)
          " : i64
"))
      (set!
        text
        (str_cat.str-cat
          text
          "  store_ptr %"
          (string.int->string a)
          ", %0 : i64
  %"
          (string.int->string c)
          " = call see(%"
          (string.int->string a)
          ") : i64
  %"
          (string.int->string l)
          " = load %"
          (string.int->string a)
          " : i64
  %"
          (string.int->string n)
          " = add %"
          (string.int->string c)
          ", %"
          (string.int->string l)
          " : i64
  return %"
          (string.int->string n)
          "
}
"))
      text)))

(define (warm-rbp-ir [words : i64]) : String
  (let
    [text : String
      (str_cat.str-cat
        "function @warm_planned(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64) -> i64 vars "
        (string.int->string (+ words 28))
        " {
entry:
")]
    (let
      [a : i64 (+ words 6)]
      [c : i64 (+ words 7)]
      [l : i64 (+ words 8)]
      [r : i64 (+ words 9)]
      (set!
        text
        (str_cat.str-cat
          text
          "  %"
          (string.int->string a)
          " = addr_of %"
          (string.int->string (- a 1))
          " storage "
          (string.int->string words)
          " : i64
  store_ptr %"
          (string.int->string a)
          ", %0 : i64
  %"
          (string.int->string c)
          " = call see(%"
          (string.int->string a)
          ") : i64
  %"
          (string.int->string l)
          " = load %"
          (string.int->string a)
          " : i64
"))
      (for [k (iterator.range 0 19)]
        (let
          [prev : i64
            (if (= k 0)
              c
              (+ r (- k 1)))]
          [src : i64
            (if (= k 18)
              l
              (/ k 3))]
          (set!
            text
            (str_cat.str-cat
              text
              "  %"
              (string.int->string (+ r k))
              " = add %"
              (string.int->string prev)
              ", %"
              (string.int->string src)
              " : i64
"))))
      (str_cat.str-cat text "  return %" (string.int->string (+ r 18)) "
}
"))))

;; Warm frames use legacy's 1024-byte anchor threshold at -O2, never at -O1;
;; a planned %rbp home excludes the anchor.
(test
  mir-warm-anchor-rule
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text : String
      (str_cat.str-cat
        "extern @see symbol \"see\" : (-> (Ptr i64) i64) abi c
"
        (warm-anchor-ir "warm_anchor_big" 132)
        (warm-anchor-ir "warm_anchor_small" 120))]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u2 (ir-unit (& text) target 2 true)]
        (test.assert-true
          (< (unit-fn-frame (& u2) "warm_anchor_small") 1024)
          "the small warm frame is below 1024 B")
        (test.assert-true
          (>= (unit-fn-frame (& u2) "warm_anchor_big") 1024)
          "the large warm frame is at least 1024 B")
        (test.assert-true
          (not (anchored-frame? (& u2) "warm_anchor_small"))
          "a small warm frame stays on %rsp")
        (test.assert-true
          (anchored-frame? (& u2) "warm_anchor_big")
          "a warm frame of at least 1024 B anchors at -O2")
        (let
          [u1 (ir-unit (& text) target 1 true)]
          (test.assert-true
            (not (anchored-frame? (& u1) "warm_anchor_big"))
            "-O1 keeps warm frames on %rsp"))))
    (let
      [text : String
        (str_cat.str-cat
          "extern @see symbol \"see\" : (-> (Ptr i64) i64) abi c
"
          (warm-rbp-ir 132))]
      (for [target
        (array
          (be_state.CompilerBackendTarget.Linux)
          (be_state.CompilerBackendTarget.Windows))]
        (let
          [u (ir-unit (& text) target 2 true)]
          [saved? : bool false]
          (test.assert-true
            (>= (unit-fn-frame (& u) "warm_planned") 1024)
            "planned %rbp has a frame of at least 1024 B")
          (for [fi (iterator.range 0 u.fn-units.len)]
            (let
              [fu (& (array-ref u.fn-units.slots fi))]
              (when
                (string.contains (& fu.symbol) "warm_planned")
                (for [i
                  (iterator.range
                    fu.instr-start
                    (+ fu.instr-start fu.instr-len))]
                  (let
                    [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
                    (when
                      (and
                        (= (cast ins.op : i64) mir_obj.mir-op-push-r)
                        (= (cast ins.src1 : i64) mir_leaf.r-rbp))
                      (set! saved? true)))))))
          (test.assert-true saved? "the plan saves %rbp")
          (test.assert-true
            (not (anchored-frame? (& u) "warm_planned"))
            "a planned %rbp home excludes the anchor"))))))

;; In `rbp_loop` seven values live across the call, so one takes %rbp. It is
;; read once per iteration, not once per call: it stays in %rbp, saved by a
;; push, rather than going to a slot that each iteration reloads.
(test
  mir-loop-keeps-a-value-in-rbp
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @see symbol \"see\" : (-> i64 i64) abi c
function @rbp_loop(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64) -> i64 vars 17 {
entry:
  jump head
head:
  %6 = phi [%0, entry], [%15, body] : i64
  %7 = phi [0, entry], [%16, body] : i64
  %8 = lt %7, 50 : i64
  branch %8, body, out
body:
  %9 = call see(%7) : i64
  %10 = add %9, %1 : i64
  %11 = add %10, %2 : i64
  %12 = add %11, %3 : i64
  %13 = add %12, %4 : i64
  %14 = add %13, %5 : i64
  %15 = add %6, %14 : i64
  %16 = add %7, 1 : i64
  jump head
out:
  return %6
}"]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    [pushed? : bool false]
    (for [fi (iterator.range 0 u.fn-units.len)]
      (let
        [fu (& (array-ref u.fn-units.slots fi))]
        (when
          (string.contains (& fu.symbol) "rbp_loop")
          (for [i
            (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
            (let
              [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
              (when
                (and
                  (= (cast ins.op : i64) mir_obj.mir-op-push-r)
                  (= (cast ins.src1 : i64) mir_leaf.r-rbp))
                (set! pushed? true)))))))
    (test.assert-true pushed? "the loop keeps a value in %rbp")))

;; A Linux frame over a page touches each page off %rsp before %rbp is set.
(test
  mir-anchored-frame-probes-pages-off-rsp
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text : String
      "extern @see symbol \"see\" : (-> (Ptr i64) i64) abi c
function @paged(x=%0:i64) -> i64 vars 605 cold {
entry:
"]
    (set!
      text
      (str_cat.str-cat
        text
        "  %601 = addr_of %600 storage 600 : (Array i64 600)
  store_ptr %601, %0 : i64
  %602 = call see(%601) : i64
  %603 = load %601 : i64
  %604 = add %602, %603 : i64
  return %604
}"))
    (let
      [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
      [touched : i64 0]
      (for [i (iterator.range 0 u.fn-instrs.len)]
        (let
          [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
          [op : i64 (cast ins.op : i64)]
          (when
            (and
              (= op mir_obj.mir-op-lea-idx)
              (= (cast ins.dst : i64) mir_leaf.r-rbp))
            (break))
          (when
            (fx.mir-instr-mem? (& ins))
            (test.assert-i64-eq
              (cast ins.src1 : i64)
              mir_leaf.r-rsp
              "a probe stays off %rsp")
            (+= touched 1))))
      ;; The loop's end, its touch, and the touch of the last part of a page.
      (test.assert-i64-eq touched 3 "probe accesses before %rbp is set"))))

;; Six scalars fill the argument registers, so both pairs arrive on the stack.
(define (stack-pair-source) : String
  "(defstruct Pair (x i64) (y i64))
(define seen : i64 0)
(define (note [k : i64]) (:cold) : i64 (set! seen (+ (* seen 3) k)) seen)
(define (set_y [p : (&mut Pair)] [k : i64]) (:cold) : i64 (set! p.y (+ p.x k)) 1)
(define (pair_read [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [s : Pair] [t : Pair]) (:cold) : i64
  (let [k : i64 (note a)]
    (+ k (+ (* 3 s.x) (+ (* 5 s.y) (+ (* 7 t.x) (+ (* 11 t.y) (+ b (+ c (+ d (+ e f))))))))))) 
(define (pair_swap [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [s : Pair] [t : Pair]) (:cold) : i64
  (if (= a 0) (pair_read b c d e f a t s) (begin (note s.x) (pair_read f e d c b a (Pair s.y s.x) t))))
(define (pair_pass [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [s : Pair] [t : Pair]) (:cold) : i64
  (+ (pair_read a b c d e f (Pair t.x t.y) (Pair s.x s.y)) (+ (* 13 s.x) (+ (* 17 s.y) (+ (* 19 t.x) t.y)))))
(define (pair_write [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [s : Pair] [t : Pair]) (:cold) : i64
  (let [k : i64 (note a)]
    (when (> b 0) (set! s (Pair k 4)))
    (+ (note s.x) (+ (* 3 s.y) (+ (* 5 t.x) t.y)))))
(define (pair_addr [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [s : Pair] [t : Pair]) (:cold) : i64
  (let [k : i64 (set_y (&mut s) a)]
    (+ k (+ (* 3 s.x) (+ (* 5 s.y) (+ (* 7 t.x) t.y))))))
(define (main) : i64
  (let [r : i64 (pair_read 1 2 3 4 5 6 (Pair 17 19) (Pair 23 29))]
    (set! r (+ (* r 3) (pair_swap 0 2 3 4 5 6 (Pair 17 19) (Pair 23 29))))
    (set! r (+ (* r 3) (pair_swap 1 2 3 4 5 6 (Pair 17 19) (Pair 23 29))))
    (set! r (+ (* r 3) (pair_pass 1 2 3 4 5 6 (Pair 17 19) (Pair 23 29))))
    (set! r (+ (* r 3) (pair_write 1 2 3 4 5 6 (Pair 17 19) (Pair 23 29))))
    (set! r (+ (* r 3) (pair_write 1 0 3 4 5 6 (Pair 17 19) (Pair 23 29))))
    (set! r (+ (* r 3) (pair_addr 1 2 3 4 5 6 (Pair 17 19) (Pair 23 29))))
    (% r 251)))
")

(test
  mir-stack-pairs-are-read-in-place
  ;; A pair that is only read stays in the caller's argument area, also as the
  ;; source of a call or of a tail call that writes the same area (a
  ;; four-word cycle). A written or addressed one is copied.
  (let
    [src (stack-pair-source)]
    (for [lvl (iterator.range 1 3)]
      (let
        [mir-out (checked-ops-build-run (& src) lvl 7)]
        (when
          (cfg linux true false)
          (test.assert-true
            (string.eq (& mir-out) "62|")
            "stack pair program exit code")))))
  (let
    [u
      (ir-unit
        "function @take(x=%0:i64) -> i64 vars 1 cold {
entry:
  return %0
}
function @see(x=%0:(Ptr String)) -> i64 vars 2 cold {
entry:
  %1 = load %0 : i64
  return %1
}
function @reads(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64, s=%6:String) -> i64 vars 10 cold {
entry:
  %7 = call take(1) : i64
  %8 = word %6, 1 : i64
  return %8
}
function @writes(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64, s=%6:String) -> i64 vars 10 cold {
entry:
  %7 = call take(1) : i64
  %8 = word %6, 1 : i64
  %6 = pack [%7, %8] : String
  %9 = word %6, 0 : i64
  return %9
}
function @shows(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64, s=%6:String) -> i64 vars 10 cold {
entry:
  %7 = lend %6 : String
  %8 = call see(%7) : i64
  return %8
}"
        (be_state.CompilerBackendTarget.Linux)
        1
        false)]
    (test.assert-i64-eq
      (param-copies (& u) "reads")
      0
      "a read-only stack pair is not copied")
    (test.assert-i64-eq
      (param-copies (& u) "writes")
      2
      "a written stack pair is copied")
    (test.assert-i64-eq
      (param-copies (& u) "shows")
      2
      "an addressed stack pair is copied")))

(test
  mir-call-result-pair-stays-only-until-its-next-use
  ;; %1 is each function's two-word call result. It keeps %rax, %rdx when the
  ;; next instructions take it whole or word 0 before word 1, and nothing else
  ;; reads it.
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [bases (ast.ast-node-pool-reader-type-segment-bases)]
    [rdx : i64 abi.compiler-reg-id-rdx]
    [kept : i64 4]
    [why
      (array
        "returned whole"
        "moved whole"
        "read word by word"
        "one word read"
        "word 0's home is %rdx"
        "word 1 read first"
        "a call between the words"
        "a third read"
        "used after another instruction"
        "used in the next block"
        "its address taken")]
    [prog
      (irt.program
        "extern @mk symbol \"mk\" : (-> i64 String) abi typelisp
function @whole(x=%0:i64) -> String vars 2 cold {
entry:
  %1 = call mk(%0) : String
  return %1
}
function @moved(x=%0:i64) -> String vars 4 cold {
entry:
  %1 = call mk(%0) : String
  %2 = mov %1 : String
  %3 = call mk(%0) : String
  return %2
}
function @words(x=%0:i64) -> i64 vars 5 cold {
entry:
  %1 = call mk(%0) : String
  %2 = word %1, 0 : i64
  %3 = word %1, 1 : i64
  %4 = add %2, %3 : i64
  return %4
}
function @second(x=%0:i64) -> i64 vars 3 cold {
entry:
  %1 = call mk(%0) : String
  %2 = word %1, 1 : i64
  return %2
}
function @clobbered(x=%0:i64) -> i64 vars 5 cold {
entry:
  %1 = call mk(%0) : String
  %2 = word %1, 0 : i64
  %3 = word %1, 1 : i64
  %4 = add %2, %3 : i64
  return %4
}
function @reversed(x=%0:i64) -> i64 vars 5 cold {
entry:
  %1 = call mk(%0) : String
  %2 = word %1, 1 : i64
  %3 = word %1, 0 : i64
  %4 = add %2, %3 : i64
  return %4
}
function @apart(x=%0:i64) -> i64 vars 5 cold {
entry:
  %1 = call mk(%0) : String
  %2 = word %1, 0 : i64
  %3 = call mk(%2) : String
  %4 = word %1, 1 : i64
  return %4
}
function @again(x=%0:i64) -> i64 vars 5 cold {
entry:
  %1 = call mk(%0) : String
  %2 = word %1, 0 : i64
  %3 = word %1, 1 : i64
  %4 = word %1, 0 : i64
  return %4
}
function @later(x=%0:i64) -> String vars 3 cold {
entry:
  %1 = call mk(%0) : String
  %2 = mul %0, %0 : i64
  return %1
}
function @next(x=%0:i64) -> String vars 2 cold {
entry:
  %1 = call mk(%0) : String
  jump out
out:
  return %1
}
function @taken(x=%0:i64) -> String vars 5 cold {
entry:
  %1 = call mk(%0) : String
  %2 = mov %1 : String
  %3 = lend %1 : String
  %4 = load %3 : String
  return %4
}")]
    (be_state.compiler-backend-state-set-opt-level! st 1)
    (match (& prog)
      [(Program _ fns exts _)
        (let
          [pi
            (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
              st
              bases
              (& (ir.compiler-ir-global-seq-empty))
              fns
              exts
              (profile_state.compiler-profile-state-new))]
          (test.assert-i64-eq fns.len (array-length why) "one function a case")
          (for [f (iterator.range 0 fns.len)]
            (match (ir.compiler-ir-function-seq-borrow fns f)
              [(Function _ params ret vars (Array seq) _ _)
                (let
                  [scan
                    (mir_leaf.scan-fn-with-tail
                      0
                      bases
                      (be_state.compiler-backend-target-policy-new
                        (be_state.CompilerBackendTarget.Linux))
                      pi
                      vars
                      params
                      (& (mir_leaf.VecAbi 0 (__tl_make-array i64 0) 0))
                      (mir_leaf.ty-of bases pi (& ret) true)
                      false
                      seq)]
                  [regs : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
                  [regs1 : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
                  (test.assert-true scan.ok (string.copy (& (array-ref why f))))
                  (for [v (iterator.range 0 vars)]
                    (set! (array-ref regs v) mir_leaf.reg-spill))
                  (when (= f kept) (set! (array-ref regs 2) rdx))
                  (mir_leaf.call-pair-homes!
                    seq
                    (& scan)
                    (&mut regs)
                    (&mut regs1))
                  (test.assert-i64-eq
                    (array-ref regs 1)
                    (if (< f kept)
                      mir_leaf.r-rax
                      mir_leaf.reg-spill)
                    (string.copy (& (array-ref why f))))
                  (when
                    (< f kept)
                    (test.assert-i64-eq
                      (array-ref regs1 1)
                      rdx
                      (string.copy (& (array-ref why f))))))])))])))

(test
  mir-call-result-pair-code
  ;; A returned call result never reaches the frame, on either ABI, and a
  ;; swap of %rax, %rdx takes its scratch elsewhere.
  (cbi.compiler-builtin-initialize-for-parse!)
  (for [k (iterator.range 0 2)]
    (let
      [u
        (ir-unit
          "extern @mk symbol \"mk\" : (-> i64 String) abi typelisp
function @whole(x=%0:i64) -> String vars 2 cold {
entry:
  %1 = call mk(%0) : String
  return %1
}
function @words(x=%0:i64) -> i64 vars 6 cold {
entry:
  %1 = call mk(%0) : String
  %2 = word %1, 0 : i64
  %3 = word %1, 1 : i64
  %4 = mul %2, %3 : i64
  %5 = add %2, %4 : i64
  return %5
}"
          (if (= k 0)
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendTarget.Windows))
          1
          true)]
      (test.assert-i64-eq
        (unit-fn-op-count (& u) "whole" mir_obj.mir-op-store-r)
        0
        "a returned call result is not stored")
      (test.assert-i64-eq
        (unit-fn-op-count (& u) "words" mir_obj.mir-op-store-r)
        2
        "the pair is not stored, nor the value its one reload finds in a register")))
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [rax : i64 mir_leaf.r-rax]
    [rdx : i64 abi.compiler-reg-id-rdx]
    [loc : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    [val : (Array i64 16) (array 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15)]
    (set! (array-ref loc 1) rdx)
    (set! (array-ref loc 3) rax)
    (set! (array-ref loc 5) rax)
    (set! (array-ref loc 7) rdx)
    (test.assert-true
      (mir_leaf.emit-par-loc-moves-emerg!
        (&mut b)
        2
        (&mut loc)
        mir_leaf.caller-gp-mask
        mir_leaf.no-slot)
      "a free scratch breaks the cycle")
    (for [i (iterator.range 0 b.instrs.len)]
      (let
        [ins : mir_obj.MirInstr (array-ref b.instrs.slots i)]
        (test.assert-i64-eq
          (cast ins.op : i64)
          mir_obj.mir-op-mov-rr
          "moves only: the flags survive")
        (set!
          (array-ref val (cast ins.dst : i64))
          (array-ref val (cast ins.src1 : i64)))))
    (test.assert-i64-eq (array-ref val rax) rdx "%rax holds the old %rdx")
    (test.assert-i64-eq (array-ref val rdx) rax "%rdx holds the old %rax")))

(test
  mir-call-result-pairs-run
  (let
    [src
      "(defstruct Pair (x i64) (y i64))
(define seen : i64 0)
(define (note [k : i64]) (:cold) : i64 (set! seen (% (+ (* seen 3) k) 1000003)) seen)
(define (mk [x : i64]) (:cold) : Pair (Pair (note x) (+ (* x 10) 1)))
(define (whole [x : i64]) (:cold) : Pair (mk (+ x 1)))
(define (flip [p : Pair]) (:cold) : Pair (Pair p.y p.x))
(define (flipped [x : i64]) (:cold) : Pair (let [p : Pair (mk x)] (Pair p.y p.x)))
(define (nested [x : i64]) (:cold) : Pair (flip (flip (flip (whole x)))))
(define (words [x : i64]) (:cold) : i64 (let [p : Pair (mk x)] (- (* p.x 3) p.y)))
(define (second [x : i64]) (:cold) : i64 (let [p : Pair (mk x)] p.y))
(define (across [x : i64]) (:cold) : i64
  (let [p : Pair (mk x)] [a : i64 p.x] [q : Pair (mk a)] [b : i64 p.y]
    (+ (* 3 a) (+ (* 5 b) (+ (* 7 q.x) q.y)))))
(define (mix [a : i64] [p : Pair] [b : i64] [q : Pair] [c : i64]) (:cold) : i64
  (+ a (+ (* 3 p.x) (+ (* 5 p.y) (+ (* 7 b) (+ (* 11 q.x) (+ (* 13 q.y) (* 17 c))))))))
(define (args [x : i64]) (:cold) : i64 (mix x (mk x) 4 (flipped (+ x 2)) 5))
(define (again [n : i64]) (:cold) : Pair
  (let [p : Pair (Pair 1 n)] [i : i64 0]
    (while (< i n)
      (set! p (if (> p.x p.y) (mk i) (flip p)))
      (set! i (+ i 1)))
    p))
(define (main) : i64
  (let [r : i64 (+ (words 5) (+ (second 6) (+ (across 7) (args 8))))] [p : Pair (nested 9)] [q : Pair (again 6)]
    (% (+ (* 3 r) (+ p.x (+ (* 5 p.y) (+ (* 7 q.x) q.y)))) 251)))
"]
    (for [lvl (iterator.range 1 3)]
      (let
        [mir-out (checked-ops-build-run (& src) lvl 12)]
        (when
          (cfg linux true false)
          (test.assert-true
            (string.eq (& mir-out) "221|")
            "two-word call result program exit code"))))))

(test
  mir-static-image-symbol-address-is-imm32
  ;; `movl $sym` needs the address below 4 GiB: only a symbol the object
  ;; defines, in a closed ELF link. Elsewhere, and for an import, the address
  ;; stays %rip-relative.
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "global @table : (Array i64 4) = 0 inline 32 8
extern @imported symbol \"imported_table\" : (Array i64 4) abi typelisp
function @defined() -> (Ptr i64) vars 2 cold {
entry:
  %0 = gep &@table, 1 : i64
  return %0
}
function @foreign() -> (Ptr i64) vars 2 cold {
entry:
  %0 = gep &@imported, 1 : i64
  return %0
}"]
    [op : i64 mir_obj.mir-op-lea-sym]
    (for [k (iterator.range 0 3)]
      (let
        [u
          (ir-unit
            (& text)
            (if (= k 2)
              (be_state.CompilerBackendTarget.Windows)
              (be_state.CompilerBackendTarget.Linux))
            1
            (!= k 1))]
        (test.assert-i64-eq
          (unit-fn-width-count (& u) "defined" op 4)
          (if (= k 0)
            1
            0)
          "only a closed ELF link takes an absolute address")
        (test.assert-i64-eq
          (unit-fn-width-count (& u) "defined" op 8)
          (if (= k 0)
            0
            1)
          "an open link and Win64 keep %rip addressing")
        (test.assert-i64-eq
          (unit-fn-width-count (& u) "foreign" op 4)
          0
          "an import never takes an absolute address")
        (when
          (= k 0)
          (let
            [object
              (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
            [bytes
              (buf.to-array (buf.from-string (string.copy (& object.bytes))))]
            [req
              (elf_reader.ElfReadRequest
                (elf_reader.ElfIdentity 1 2)
                (elf_reader.default-limits))]
            [abs : i64 0]
            (match (elf_reader.read-object (& bytes) (& req))
              [(ReadObject obj)
                (for [i (iterator.range 0 (array-length obj.relocations))]
                  (match (& (array-ref obj.relocations i).kind)
                    [(Abs32) (+= abs 1)]
                    [(Abs32Signed)
                      (io.panic "movl zero-extends: R_X86_64_32S is wrong")]
                    [_ unit]))]
              [_ (io.panic "the object must read back")])
            (test.assert-i64-eq abs 1 "movl $sym takes one R_X86_64_32"))))))
  ;; Linked and run: the address of a global struct and a function descriptor.
  (let
    [src
      "(defstruct Table (a i64) (b i64) (c i64))
(define table : Table (Table 3 5 7))
(define (third [t : (& Table)]) (:cold) : i64 t.c)
(define (twice [x : i64]) (:cold) : i64 (* x 2))
(define (apply1 [f : (-> i64 i64)] [x : i64]) (:cold) : i64 (f x))
(define (pick [k : i64]) (:cold) : (-> i64 i64) (if (= k 0) twice (lambda ([x : i64]) : i64 (+ x 1))))
(define (main) : i64 (+ (third (& table)) (apply1 (pick 0) 20)))
"]
    (for [lvl (iterator.range 1 3)]
      (let
        [mir-out (checked-ops-build-run (& src) lvl 4)]
        (when
          (cfg linux true false)
          (test.assert-true
            (string.eq (& mir-out) "47|")
            "absolute address program exit code"))))))

;; The instructions of `needle` with opcode `op` that address a symbol.
(define (unit-fn-rip-count
  [u : (& mir_obj.MirObjectUnit)]
  [needle : (& str)]
  [op : i64]) : i64
  (for [fu (& u.fn-units)]
    (when
      (string.contains (& fu.symbol) needle)
      (let
        [n : i64 0]
        (for [i (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
          (let
            [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
            (when
              (and
                (= (cast ins.op : i64) op)
                (= (cast ins.src1 : i64) mir_obj.mir-rip-reg))
              (+= n 1))))
        (return n))))
  -1)

(test
  mir-global-operands-need-no-address-register
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "global @cell : i64 = 7
global @small : i8 = 7
global @buf : (Array i64 4) = 0 inline 32 8
global @words : (Array i32 4) = 0 inline 16 8
function @unaligned() -> i64 vars 1 cold {
entry:
  %0 = gep &@words, 1 : i32
  store_ptr %0, 9 : i32
  return 0
}
function @reused(x=%0:i64) -> i64 vars 6 cold {
entry:
  %1 = gep &@buf, 1 : i64
  %2 = gep %1, %0 : i64
  %3 = load %2 : i64
  %4 = load %1 : i64
  %5 = sub %3, %4 : i64
  return %5
}
function @update(x=%0:i64) -> i64 vars 9 cold {
entry:
  %6 = load &@cell : i64
  %1 = add %6, 1 : i64
  store @cell, %1 : i64
  %7 = load &@cell : i64
  %2 = sub %7, %0 : i64
  store @cell, %2 : i64
  %8 = load &@small : i8
  %3 = add %8, -5 : i8
  store @small, %3 : i8
  store @cell, 5 : i64
  return 0
}
function @chained() -> i64 vars 5 cold {
entry:
  %0 = gep &@buf, 0 : i64
  %1 = gep %0, 3 : i64
  %2 = load %1 : i64
  %3 = load %0 : i64
  %4 = sub %2, %3 : i64
  return %4
}
function @fixed(x=%0:i64) -> i64 vars 4 cold {
entry:
  store_ptr &@cell, -1 : i64
  %1 = gep &@buf, 1 : i64
  store_ptr %1, %0 : i64
  %2 = gep &@buf, 3 : i64
  %3 = load %2 : i64
  return %3
}
function @constant() -> i64 vars 2 cold {
entry:
  %0 = gep &@buf, 2 : i64
  store_ptr %0, 0 : i64
  store_ptr &@cell, 2147483648 : i64
  return 0
}
function @zeros() -> i64 vars 4 cold {
entry:
  store_ptr &@cell, 0 : i64
  %0 = gep &@buf, 1 : i64
  store_ptr %0, 0 : i64
  %1 = gep &@buf, 2 : i64
  store_ptr %1, 0 : i64
  %2 = gep &@buf, 3 : i64
  store_ptr %2, 0 : i64
  return 0
}
function @outside() -> i64 vars 2 cold {
entry:
  %0 = gep &@buf, 2097152 : i64
  %1 = load %0 : i64
  return %1
}
function @below() -> i64 vars 2 cold {
entry:
  %0 = gep &@cell, -1 : i64
  %1 = load %0 : i64
  return %1
}
function @indexed(x=%0:i64) -> i64 vars 3 cold {
entry:
  %1 = gep &@buf, %0 : i64
  %2 = load %1 : i64
  return %2
}
function @less(x=%0:i64) -> bool vars 5 cold {
entry:
  %4 = load &@cell : i64
  %1 = lt %0, %4 : i64
  return %1
}
function @less_than_five() -> bool vars 6 cold {
entry:
  %5 = load &@cell : i64
  %0 = lt %5, 5 : i64
  return %0
}"]
    (for [lvl (iterator.range 1 3)]
      (for [win? (array false true)]
        (let
          [u
            (ir-unit
              (& text)
              (if win?
                (be_state.CompilerBackendTarget.Windows)
                (be_state.CompilerBackendTarget.Linux))
              lvl
              true)]
          (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))
          (for [name
            (array
              "fixed"
              "constant"
              "less"
              "less_than_five"
              "update"
              "chained")]
            (test.assert-i64-eq
              (unit-fn-op-count (& u) name mir_obj.mir-op-lea-sym)
              0
              name))
          (for [name (array "outside" "below" "indexed")]
            (test.assert-i64-eq
              (unit-fn-op-count (& u) name mir_obj.mir-op-lea-sym)
              1
              name))
          (test.assert-i64-eq
            (unit-fn-rip-count (& u) "fixed" mir_obj.mir-op-store-i)
            1
            "a constant into a cell")
          (test.assert-i64-eq
            (unit-fn-rip-count (& u) "fixed" mir_obj.mir-op-store-r)
            1
            "a register into a field")
          (test.assert-i64-eq
            (unit-fn-rip-count (& u) "fixed" mir_obj.mir-op-load)
            1
            "a field")
          (test.assert-i64-eq
            (unit-fn-rip-count (& u) "constant" mir_obj.mir-op-store-i)
            1
            "a constant into a field beside its offset")
          (test.assert-i64-eq
            (unit-fn-rip-count (& u) "constant" mir_obj.mir-op-store-r)
            1
            "no imm32 holds 2^31 at 8 bytes")
          (test.assert-i64-eq
            (unit-fn-rip-count (& u) "unaligned" mir_obj.mir-op-store-r)
            1
            "only a multiple of 8 fits beside an immediate")
          (test.assert-i64-eq
            (unit-fn-rip-count (& u) "reused" mir_obj.mir-op-lea-idx)
            0
            "an indexed address is formed once, in a register")
          (test.assert-i64-eq
            (unit-fn-rip-count (& u) "update" mir_obj.mir-op-alu-mi)
            2
            "a constant added in place")
          (test.assert-i64-eq
            (unit-fn-rip-count (& u) "update" mir_obj.mir-op-alu-mr)
            1
            "a register subtracted in place")
          (test.assert-i64-eq
            (unit-fn-rip-count (& u) "update" mir_obj.mir-op-store-i)
            1
            "a constant stored")
          (test.assert-i64-eq
            (+
              (unit-fn-rip-count (& u) "chained" mir_obj.mir-op-load)
              (unit-fn-rip-count (& u) "chained" mir_obj.mir-op-alu-rm))
            2
            "fields of one address")
          (test.assert-i64-eq
            (unit-fn-rip-count (& u) "zeros" mir_obj.mir-op-store-i)
            4
            "offsets that follow each other in two symbols are no run")
          (for [i (iterator.range 0 u.fn-instrs.len)]
            (let
              [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
              [op : i64 (cast ins.op : i64)]
              (when
                (= (cast ins.src1 : i64) mir_obj.mir-rip-reg)
                (cond
                  [(= op mir_obj.mir-op-cmp-mr)
                    (test.assert-i64-eq
                      (cast (array-ref u.fn-instrs.slots (+ i 1)).cc : i64)
                      15
                      "register < memory is memory > register")]
                  [(= op mir_obj.mir-op-cmp-mi)
                    (test.assert-i64-eq
                      (cast (array-ref u.fn-instrs.slots (+ i 1)).cc : i64)
                      12
                      "memory < constant")]
                  [(= op mir_obj.mir-op-load)
                    (test.assert-true
                      (or
                        (= (mir_obj.mir-instr-disp ins) 24)
                        (= (mir_obj.mir-instr-disp ins) 0))
                      "the field's offset")]
                  [(= op mir_obj.mir-op-store-i)
                    (test.assert-true
                      (or
                        (= (mir_obj.mir-unpack-imm ins.imm 8) 0)
                        (= (mir_obj.mir-instr-disp ins) 0))
                      "the stored cell's offset")]
                  [else unit])))))))))

;; An import's address may be absolute and as far as `lea` reaches, so an offset
;; off it must stay off a register. Nothing here reads the import.
(test
  mir-imports-are-no-memory-operands
  (cbi.compiler-builtin-initialize-for-parse!)
  (fs.mkdir-status "target")
  (fs.mkdir-status "target/exp")
  (fs.mkdir-status "target/exp/mir-import-operands")
  (let
    [text
      "extern @buffer symbol \"imported_buffer\" : (Array i64 4) abi typelisp
extern @word symbol \"imported_word\" : i64 abi typelisp
function @guarded(x=%0:i64) -> i64 vars 10 {
entry:
  %1 = lt %0, 0 : i64
  branch %1, far, ok
far:
  %2 = gep &@buffer, 1048576 : i64
  %3 = load %2 : i64
  %4 = gep &@buffer, 1048577 : i64
  store_ptr %4, %3 : i64
  %5 = load &@word : i64
  %6 = add %5, %3 : i64
  %9 = load &@word : i64
  %7 = lt %6, %9 : i64
  %8 = cast %7 : bool to i64
  return %8
ok:
  return 42
}"]
    [defs ".globl imported_buffer
.globl imported_word
"]
    [call "    call _tl_guarded\n"]
    (for [lvl (iterator.range 1 3)]
      (for [win? (array false true)]
        (let
          [target
            (if win?
              (be_state.CompilerBackendTarget.Windows)
              (be_state.CompilerBackendTarget.Linux))]
          [u (ir-unit (& text) target lvl true)]
          [stem
            (str_cat.str-cat
              "target/exp/mir-import-operands/"
              (string.int->string lvl)
              (if win?
                "w"
                "l"))]
          [obj (str_cat.str-cat (& stem) ".o")]
          [bin (str_cat.str-cat (& stem) ".bin")]
          (for [i (iterator.range 0 u.fn-instrs.len)]
            (let
              [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
              (when
                (= (cast ins.src1 : i64) mir_obj.mir-rip-reg)
                (test.assert-true
                  (<= (mir_obj.mir-instr-disp ins) 65536)
                  "large-offset import must not fold into RIP+disp"))))
          (set!
            u.legacy-asm
            (if win?
              (str_cat.str-cat
                ".text\n.globl _tl_start\n_tl_start:\n"
                (& call)
                "    ret\n.data\n"
                (& defs)
                "imported_buffer:\n    .zero 16\nimported_word:\n    .zero 8\n")
              (str_cat.str-cat
                ".text\n.globl _tl_start\n_tl_start:\n    xorl %edi, %edi\n"
                (& call)
                "    movq %rax, %rdi\n    movl $60, %eax\n    syscall\n"
                (& defs)
                ".set imported_buffer, 0x7ffffff8\n.set imported_word, 0x7ffffff8\n")))
          (let
            [o (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
            (match (io.try-write-file (& obj) (buf.str-as-bytes (& o.bytes)))
              [(OkIoUnit) unit]
              [(ErrIoUnit e) (io.panic (io.error-message e))]))
          (if win?
            (match (pe_link.link
              (& (pa.empty))
              (& obj)
              (__tl_make-array u8 0)
              (& (process.args-empty))
              (& (process.args-empty))
              (& (manifest.default))
              false
              false
              "imports.exe").result
              [(Linked _) unit]
              [(Failed f) (io.panic f.message)])
            (begin
              (match (elf_link.link
                (& obj)
                ""
                (& bin)
                (elf_link.compiler-link-origins)
                true)
                [(Linked) unit]
                [(Failed f) (io.panic f.message)])
              (when
                (cfg linux true false)
                (test.assert-i64-eq
                  (run-and-exit-code (& bin))
                  42
                  "the linked program runs"))
              (fs.remove-file-status (& bin))
              unit))
          (fs.remove-file-status (& obj))
          unit)))))

;; The lowest %rsp displacement `needle` loads from. Fails unless %rsp stands at
;; the prologue's depth at each %rsp access, and is never an index.
(define (lowest-frame-load [u : (& mir_obj.MirObjectUnit)] [needle : (& str)]) : i64
  (let
    [frame : i64 (unit-fn-frame u needle)]
    [low : i64 1000000]
    [depth : i64 0]
    (for [fi (iterator.range 0 u.fn-units.len)]
      (when
        (string.contains (& (array-ref u.fn-units.slots fi).symbol) needle)
        (let
          [start : i64 (array-ref u.fn-units.slots fi).instr-start]
          [len : i64 (array-ref u.fn-units.slots fi).instr-len]
          (for [ii (iterator.range start (+ start len))]
            (let
              [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots ii)]
              [op : i64 (cast ins.op : i64)]
              (cond
                [(= (cast ins.dst : i64) mir_leaf.r-rsp)
                  (test.assert-i64-eq
                    op
                    mir_obj.mir-op-alu-ri
                    "only the prologue and epilogue move %rsp")
                  (set! depth (- frame depth))]
                [(and
                  (fx.mir-instr-mem? (& ins))
                  (= (cast ins.src1 : i64) mir_leaf.r-rsp))
                  (test.assert-i64-eq depth frame "an access inside the frame")
                  (when
                    (and
                      (= op mir_obj.mir-op-load)
                      (< (mir_obj.mir-instr-disp ins) low))
                    (set! low (mir_obj.mir-instr-disp ins)))]
                [else unit])
              (test.assert-true
                (or
                  (!= (cast ins.src2 : i64) mir_leaf.r-rsp)
                  (= op mir_obj.mir-op-mov-rr))
                "%rsp is no index register"))))))
    low))

;; `stacked` receives as many stack words as `ct` takes for its struct, so only
;; the declared struct forbids the jump: copying it there first would overwrite
;; `%x`, `%y` and `%z`, which are still to be read.
(test
  mir-c-tail-call-refuses-a-struct-in-memory
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @ct symbol \"ct\" : (-> __tl_internal_abi_mem_s24__Words i64 i64 i64 i64) abi c
extern @plain symbol \"plain\" : (-> i64 i64 i64 i64 i64) abi c
function @stacked(p=%0:(Ptr i64), b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64, x=%6:i64, y=%7:i64, z=%8:i64) -> i64 vars 9 {
entry:
  tailcall ct(%0, %6, %7, %8) : i64
}
function @words(p=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64, x=%6:i64, y=%7:i64, z=%8:i64) -> i64 vars 9 {
entry:
  tailcall plain(%0, %6, %7, %8) : i64
}"]
    (for [lvl (iterator.range 0 3)]
      (let
        [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) lvl true)]
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "stacked" mir_obj.mir-op-jmp-sym)
          0
          "a struct argument in memory needs a call")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "stacked" mir_obj.mir-op-call-sym)
          1
          "a struct argument in memory needs a call")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "words" mir_obj.mir-op-jmp-sym)
          1
          "words alone allow the jump")))))

(test
  mir-frame-object-addresses-need-no-slot
  ;; Every value of these functions spills (a call, and no register parameter
  ;; is an address). An address inside the two-word object %1..%2 takes no
  ;; slot: its uses go off %rsp, also after a call and as a call argument.
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @see symbol \"see\" : (-> (Ptr i64) i64) abi c
extern @nine symbol \"nine\" : (-> i64 i64 i64 i64 i64 i64 i64 (Ptr i64) i64 i64) abi c
function @inside(x=%0:i64) -> i64 vars 7 cold {
entry:
  %3 = addr_of %2 storage 2 : i64
  %4 = gep %3, 1 : i64
  store_ptr %3, %0 : i64
  %5 = call see(%3) : i64
  store_ptr %4, %5 : i64
  %6 = load %4 : i64
  return %6
}
function @stacked(x=%0:i64) -> i64 vars 7 cold {
entry:
  %3 = addr_of %2 storage 2 : i64
  %4 = gep %3, 1 : i64
  store_ptr %4, %0 : i64
  %5 = call nine(1, 2, 3, 4, 5, 6, 7, %4, 9) : i64
  %6 = load %4 : i64
  return %6
}
function @outside(x=%0:i64) -> i64 vars 7 cold {
entry:
  %3 = addr_of %2 storage 2 : i64
  %4 = gep %3, 3 : i64
  store_ptr %3, %0 : i64
  %5 = call see(%3) : i64
  %6 = gep %4, -3 : i64
  %5 = load %6 : i64
  return %5
}
function @twice(x=%0:i64) -> i64 vars 6 cold {
entry:
  %3 = addr_of %1 storage 1 : i64
  store_ptr %3, %0 : i64
  %4 = call see(%3) : i64
  %3 = addr_of %2 storage 1 : i64
  store_ptr %3, %4 : i64
  %5 = load %3 : i64
  return %5
}
function @param(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, p=%5:(Ptr i64)) -> i64 vars 10 cold {
entry:
  %7 = call nine(%0, %1, %2, %3, %4, 6, 7, %0, 9) : i64
  %8 = load %5 : i64
  %5 = addr_of %6 storage 1 : i64
  store_ptr %5, %8 : i64
  %9 = load %5 : i64
  return %9
}
function @offset(x=%0:i64) -> i64 vars 6 cold {
entry:
  %2 = addr_of %1 storage 1 : i64
  %3 = call see(%2) : i64
  %4 = gep %0, %2 : i64
  %5 = load %4 : i64
  return %5
}
function @copies(p=%0:(Ptr i64)) -> i64 vars 12 cold {
entry:
  %9 = addr_of %8 storage 8 : i64
  %10 = call see(%9) : i64
  copy_bytes %0, %9, 64
  %11 = call see(%9) : i64
  copy_bytes %9, %0, 64
  return %11
}"]
    (for [k (iterator.range 0 2)]
      (let
        [u
          (ir-unit
            (& text)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            1
            true)]
        ;; The callee's home area, then its stack arguments, lie at %rsp.
        [home : i64
          (if (= k 0)
            0
            32)]
        [args : i64
          (if (= k 0)
            24
            40)]
        [lea : i64 mir_obj.mir-op-lea-idx]
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "inside" lea)
          1
          "only the call argument materializes an address")
        (test.assert-true
          (>= (lowest-frame-load (& u) "inside") home)
          "the object lies above the callee's home area")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "stacked" lea)
          1
          "only the stack argument materializes an address")
        (test.assert-true
          (>= (lowest-frame-load (& u) "stacked") (+ home args))
          "the object lies above the stack arguments")
        (lowest-frame-load (& u) "outside")
        ;; The call argument and `%4` in one `lea` off %rsp each; the load
        ;; of `%6` goes off `%4` reloaded.
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "outside" lea)
          2
          "an offset outside the object is computed, not addressed off %rsp")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "twice" lea)
          2
          "a reassigned address keeps its slot")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "param" lea)
          1
          "a parameter holds its own value before it holds an address")
        (lowest-frame-load (& u) "offset")
        ;; One more sets this larger frame's %rbp.
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "copies" lea)
          5
          "a copy thunk, called at another %rsp, takes the object in a register")))))

(test
  mir-frame-object-addresses-run
  ;; Addresses of frame objects that escape (stored, passed, in a Phi, in a
  ;; recursive chain), that are live across calls, that index a frame array,
  ;; and that feed a copy thunk, whose call moves %rsp.
  (let
    [src
      "(define (die [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (die code))
(unsafe
  (define (stub-oob-at [site : (Ptr i64)] [i : i64] [n : i64])
    (:export-symbol \"tl_oob_abort_at\") : never
    (die (+ 100 i))))
(defstruct Pair (x i64) (y i64))
(defstruct Link (val i64) (up (MutPtr i64)))
(defstruct Big (a i64) (b i64) (c i64) (d i64) (e i64) (f i64) (g i64) (h i64) (i i64) (j i64))
(define seen : i64 0)
(define (note [k : i64]) (:cold) : i64 (set! seen (% (+ (* seen 3) k) 1000003)) seen)
(define (bump [p : (&mut Pair)] [k : i64]) (:cold) : i64 (set! p.y (+ p.x k)) (note p.y))
(define (total [b : (& Big)]) (:cold) : i64 (+ b.a (+ (* 3 b.c) (+ (* 5 b.h) (* 7 b.j)))))
(define (mk [k : i64]) (:cold) : Big (Big k 2 (+ k 3) 4 5 6 7 (* k 8) 9 (- k 10)))
(define (across [a : i64]) (:cold) : i64
  (let [p : Pair (Pair a 2)] [q : Pair (Pair 3 a)]
    (let [r : i64 (+ (bump (&mut p) 5) (bump (&mut q) 7))]
      (set! p.x (+ p.x (bump (&mut q) r)))
      (+ (* 3 p.x) (+ (* 5 p.y) (+ (* 7 q.x) q.y))))))
(define (either [c : bool] [k : i64]) (:cold) : i64
  (let [x : i64 (note k)] [y : i64 (note 13)] [i : i64 0] [sum : i64 0]
    (while (< i 3)
      (let [at : (MutPtr i64) (if (= c (= i 1)) (unsafe (ptr-addr-of x)) (unsafe (ptr-addr-of y)))]
        (set! sum (+ (* sum 5) (+ (note i) (unsafe (ptr-read at)))))
        (set! x (+ x sum))
        (set! i (+ i 1))))
    (+ sum (+ x y))))
(define (many [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [p : (&mut Pair)] [g : i64] [q : (&mut Pair)]) (:cold) : i64
  (set! p.x (+ a (+ b (+ c q.x)))) (set! q.y (+ d (+ e (+ f g)))) (note (+ p.y q.y)))
(define (args [k : i64]) (:cold) : i64
  (let [p : Pair (Pair k 2)] [q : Pair (Pair 3 k)]
    (let [r : i64 (many 1 2 3 4 5 6 (&mut p) 7 (&mut q))]
      (+ r (+ (* 3 p.x) (+ p.y (+ (* 5 q.x) q.y)))))))
(define (chain [n : i64] [up : (MutPtr i64)]) (:cold) : i64
  (let [here : i64 (note n)] [l : Link (Link n (unsafe (ptr-addr-of here)))]
    (if (= n 0)
      (unsafe (ptr-read up))
      (+ (chain (- n 1) l.up) (+ here (* 3 l.val))))))
(define (copies [k : i64]) (:cold) : i64
  (let [a : Big (mk k)] [b : Big (mk (+ k 1))]
    (let [c : Big a]
      (set! a b) (set! b c) (set! c.j (note (total (& a))))
      (set! a.c c.j)
      (let [d : Big c] [e : Big a]
        (set! c e) (set! e d)
        (+ (total (& a)) (+ (* 3 (total (& b))) (+ (* 5 (total (& c))) (total (& e)))))))))
(define (indexed [n : i64]) (:cold) : i64
  (let [xs : (Array i64 9) (array 1 2 3 4 5 6 7 8 9)]
    (let [i : i64 0]
      (while (< i 9)
        (set! (array-ref xs i) (+ (array-ref xs (% (* i n) 9)) (note i)))
        (set! i (+ i 1))))
    (+ (array-ref xs 0) (+ (* 3 (array-ref xs 4)) (array-ref xs (% n 9))))))
(define (main) : i64
  (let [r : i64 (across 5)]
    (set! r (+ (* r 3) (either true 4)))
    (set! r (+ (* r 3) (either false 4)))
    (set! r (+ (* r 3) (args 9)))
    (set! r (+ (* r 3) (chain 4 (unsafe (ptr-addr-of r)))))
    (set! r (+ (* r 3) (copies 6)))
    (set! r (+ (* r 3) (indexed 7)))
    (% r 251)))
"]
    (for [lvl (iterator.range 1 3)]
      (let
        [mir-out (checked-ops-build-run (& src) lvl 11)]
        (when
          (cfg linux true false)
          (test.assert-true
            (string.eq (& mir-out) "125|")
            "frame object program exit code"))))))

(test
  mir-gep-base-reload-keeps-the-index
  ;; `j` dies in `(array-ref a (+ j 1))`, so the element address takes its
  ;; register, and `a` lives in the frame, as the indirect call in `note` leaves
  ;; no caller-saved register: reloading `a` there first would lose `j`.
  (let
    [src
      "(define seen : i64 1)
(define (same [k : i64]) : i64 k)
(define hook : (-> i64 i64) same)
(define (note [k : i64]) (:cold) : i64
  (begin
    (set! seen (+ seen (hook k)))
    seen))
(define (put [a : (&mut (Array i64 12))] [p : i64] [q : i64] [r : i64] [s : i64]) (:cold) : i64
  (let
    [x : i64 (note p)] [y : i64 (note q)] [z : i64 (note r)] [w : i64 (note s)]
    [j : i64 (bit-and (note 0) 7)]
    (set! (array-ref a (+ j 1)) y)
    (+ x (+ y (+ z (+ w (+ p (+ q (+ r s)))))))))
(define (main) : i64
  (let
    [a : (Array i64 12) (array 0 0 0 0 0 0 0 0 0 0 0 0)]
    [t : i64 (put (&mut a) 1 1 1 1)]
    (+ (* 10 t) (array-ref a 6))))
"]
    [mir-out (checked-ops-build-run (& src) 2 2)]
    (when
      (cfg linux true false)
      (test.assert-true
        (string.eq (& mir-out) "183|")
        "a spilled base with a folded index exit code"))))

;; Walk `needle` with symbolic values along one path: the five low bits of
;; `path`, over and over, say which conditional jumps are taken. `call gD` returns the next value of kind D (a digit);
;; `call uDE..` must get the newest value among the kinds it names in its first
;; argument register, wherever that value was kept since. Returns the number of
;; `u` calls reached, or -1 if MIR did not emit the function.
(define (kept-values-checked
  [u : (& mir_obj.MirObjectUnit)]
  [needle : (& str)]
  [path : i64]) : i64
  (for [fi (iterator.range 0 u.fn-units.len)]
    (when
      (string.contains (& (array-ref u.fn-units.slots fi).symbol) needle)
      (let
        [first : i64 (array-ref u.fn-units.slots fi).instr-start]
        [blocks : i64 (array-ref u.fn-units.slots fi).block-start]
        [regs : (Array i64 16) (array 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)]
        [mem : (__tl_dyn-array i64) (__tl_make-array i64 256)]
        [newest : (Array i64 10) (array 0 0 0 0 0 0 0 0 0 0)]
        [made : i64 0]
        [checked : i64 0]
        [jumps : i64 0]
        [at : i64 first]
        (for [s (iterator.range 0 256)]
          (set! (array-ref mem s) 0))
        (for [_step (iterator.range 0 2000)]
          (let
            [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots at)]
            [op : i64 (cast ins.op : i64)]
            [dst : i64 (cast ins.dst : i64)]
            [base : i64 (cast ins.src1 : i64)]
            ;; An anchored frame's %rbp is %rsp + 112.
            [slot : i64
              (if (and
                (fx.mir-instr-mem? (& ins))
                (or (= base mir_leaf.r-rsp) (= base mir_leaf.r-rbp)))
                (/
                  (+
                    (mir_obj.mir-instr-disp ins)
                    (if (= base mir_leaf.r-rbp)
                      112
                      0))
                  8)
                -1)]
            [to : i64
              (if (or (= op mir_obj.mir-op-jmp) (= op mir_obj.mir-op-jcc))
                (array-ref u.fn-block-starts.slots (+ blocks ins.imm))
                -1)]
            (+= at 1)
            (cond
              [(= op mir_obj.mir-op-ret) (return checked)]
              [(= op mir_obj.mir-op-jmp) (set! at to)]
              [(= op mir_obj.mir-op-jcc)
                (when (= (bit-and (shr path (% jumps 5)) 1) 1) (set! at to))
                (+= jumps 1)]
              [(= op mir_obj.mir-op-mov-rr)
                (set! (array-ref regs dst) (array-ref regs base))]
              [(and (= op mir_obj.mir-op-store-r) (>= slot 0))
                (set!
                  (array-ref mem slot)
                  (array-ref regs (cast ins.src2 : i64)))]
              [(and (= op mir_obj.mir-op-load) (>= slot 0))
                (set! (array-ref regs dst) (array-ref mem slot))]
              [(= op mir_obj.mir-op-call-sym)
                (let
                  [sym : String
                    (string.copy (& (array-ref u.fn-syms.slots ins.imm)))]
                  [make? : bool (= (string.string-ref (& sym) 0) 'g')]
                  [want : i64 0]
                  (for [i (iterator.range 1 (string.string-length (& sym)))]
                    (let
                      [kind : i64
                        (- (cast (string.string-ref (& sym) i) : i64) 48)]
                      (when
                        make?
                        (+= made 1)
                        (set! (array-ref newest kind) made))
                      (when
                        (> (array-ref newest kind) want)
                        (set! want (array-ref newest kind)))))
                  (unless
                    make?
                    (+= checked 1)
                    (test.assert-i64-eq
                      (array-ref
                        regs
                        (if u.coff
                          1
                          7))
                      want
                      (str_cat.str-cat
                        (string.copy needle)
                        ": wrong value at "
                        (string.copy (& sym)))))
                  (for [r (array 1 2 8 9 10 11)]
                    (set! (array-ref regs r) 0))
                  (unless
                    u.coff
                    (set! (array-ref regs 6) 0)
                    (set! (array-ref regs 7) 0))
                  (set!
                    (array-ref regs 0)
                    (if make?
                      made
                      0)))]
              [(and (>= dst 0) (< dst 16) (!= dst mir_leaf.r-rsp))
                (set! (array-ref regs dst) 0)]
              [else unit])))
        (io.panic "symbolic walk did not return"))))
  -1)

;; Seven values made and used twice over: each half keeps some in the frame
;; across calls, in the same slots. A debug build saves %rbp there too.
(test
  mir-cold-spills-share-slots-of-dead-values
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @g1 symbol \"g1\" : (-> i64) abi c
extern @g2 symbol \"g2\" : (-> i64) abi c
extern @g3 symbol \"g3\" : (-> i64) abi c
extern @g4 symbol \"g4\" : (-> i64) abi c
extern @g5 symbol \"g5\" : (-> i64) abi c
extern @g6 symbol \"g6\" : (-> i64) abi c
extern @g7 symbol \"g7\" : (-> i64) abi c
extern @u1 symbol \"u1\" : (-> i64 unit) abi c
extern @u2 symbol \"u2\" : (-> i64 unit) abi c
extern @u3 symbol \"u3\" : (-> i64 unit) abi c
extern @u4 symbol \"u4\" : (-> i64 unit) abi c
extern @u5 symbol \"u5\" : (-> i64 unit) abi c
extern @u6 symbol \"u6\" : (-> i64 unit) abi c
extern @u7 symbol \"u7\" : (-> i64 unit) abi c
function @halves() -> i64 vars 15 cold {
entry:
  %1 = call g1() : i64
  %2 = call g2() : i64
  %3 = call g3() : i64
  %4 = call g4() : i64
  %5 = call g5() : i64
  %6 = call g6() : i64
  %7 = call g7() : i64
  %0 = call u1(%1) : unit
  %0 = call u2(%2) : unit
  %0 = call u3(%3) : unit
  %0 = call u4(%4) : unit
  %0 = call u5(%5) : unit
  %0 = call u6(%6) : unit
  %0 = call u7(%7) : unit
  %8 = call g1() : i64
  %9 = call g2() : i64
  %10 = call g3() : i64
  %11 = call g4() : i64
  %12 = call g5() : i64
  %13 = call g6() : i64
  %14 = call g7() : i64
  %0 = call u1(%8) : unit
  %0 = call u2(%9) : unit
  %0 = call u3(%10) : unit
  %0 = call u4(%11) : unit
  %0 = call u5(%12) : unit
  %0 = call u6(%13) : unit
  %0 = call u7(%14) : unit
  return 0
}"]
    [frames : (Array i64 4) (array 16 48 24 48)]
    (for [k (iterator.range 0 4)]
      (let
        [u
          (ir-debug-unit
            (& text)
            (if (= (% k 2) 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            2
            true
            (>= k 2))]
        (test.assert-i64-eq
          (kept-values-checked (& u) "halves" 0)
          14
          "every use is reached")
        (test.assert-i64-eq
          (unit-fn-frame (& u) "halves")
          (array-ref frames k)
          "the second half takes the first half's slots")))))

;; Cold copies whose addresses are spilled reload them right into the pair
;; every cold thunk takes, and share its one body.
(test
  mir-cold-copy-thunks-take-one-register-pair
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @g symbol \"g\" : (-> i64) abi c
function @out(p=%0:(Ptr i64), q=%1:(Ptr i64)) -> i64 vars 18 cold {
entry:
  %2 = call g() : i64
  %3 = call g() : i64
  %4 = call g() : i64
  %5 = call g() : i64
  %6 = call g() : i64
  %7 = call g() : i64
  %8 = call g() : i64
  copy_bytes %0, %1, 64
  %9 = add %2, %3 : i64
  %10 = add %9, %4 : i64
  %11 = add %10, %5 : i64
  %12 = add %11, %6 : i64
  %13 = add %12, %7 : i64
  %14 = add %13, %8 : i64
  return %14
}
function @back(p=%0:(Ptr i64), q=%1:(Ptr i64)) -> i64 vars 18 cold {
entry:
  %2 = call g() : i64
  %3 = call g() : i64
  %4 = call g() : i64
  %5 = call g() : i64
  %6 = call g() : i64
  %7 = call g() : i64
  %8 = call g() : i64
  copy_bytes %1, %0, 64
  %9 = add %2, %3 : i64
  %10 = add %9, %4 : i64
  %11 = add %10, %5 : i64
  %12 = add %11, %6 : i64
  %13 = add %12, %7 : i64
  %14 = add %13, %8 : i64
  return %14
}"]
    (for [k (iterator.range 0 2)]
      (let
        [u
          (ir-unit
            (& text)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            2
            true)]
        [thunks : i64 0]
        (for [i (iterator.range 0 u.fn-instrs.len)]
          (let
            [call : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
            (when
              (and
                (= (cast call.op : i64) mir_obj.mir-op-call-sym)
                (string.eq
                  (& (array-ref u.fn-syms.slots call.imm))
                  "tl_copy_chunks_0"))
              (+= thunks 1)
              (for [back (iterator.range 1 3)]
                (let
                  [arg : mir_obj.MirInstr
                    (array-ref u.fn-instrs.slots (- i back))]
                  (test.assert-true
                    (and
                      (= (cast arg.op : i64) mir_obj.mir-op-load)
                      (or
                        (= (cast arg.dst : i64) 10)
                        (= (cast arg.dst : i64) 11)))
                    "an address is reloaded into the thunk's own register"))))))
        (test.assert-i64-eq thunks 2 "both copies call one thunk body")))))

;; Values that live over a join, around a loop and through a Phi keep their
;; slots apart on every path.
(test
  mir-cold-spills-keep-slots-over-joins-and-loops
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @g0 symbol \"g0\" : (-> i64) abi c
extern @g1 symbol \"g1\" : (-> i64) abi c
extern @g2 symbol \"g2\" : (-> i64) abi c
extern @g3 symbol \"g3\" : (-> i64) abi c
extern @g4 symbol \"g4\" : (-> i64) abi c
extern @g5 symbol \"g5\" : (-> i64) abi c
extern @g6 symbol \"g6\" : (-> i64) abi c
extern @g7 symbol \"g7\" : (-> i64) abi c
extern @g8 symbol \"g8\" : (-> i64) abi c
extern @g9 symbol \"g9\" : (-> i64) abi c
extern @u0 symbol \"u0\" : (-> i64 unit) abi c
extern @u1 symbol \"u1\" : (-> i64 unit) abi c
extern @u2 symbol \"u2\" : (-> i64 unit) abi c
extern @u3 symbol \"u3\" : (-> i64 unit) abi c
extern @u4 symbol \"u4\" : (-> i64 unit) abi c
extern @u5 symbol \"u5\" : (-> i64 unit) abi c
extern @u6 symbol \"u6\" : (-> i64 unit) abi c
extern @u7 symbol \"u7\" : (-> i64 unit) abi c
extern @u89 symbol \"u89\" : (-> i64 unit) abi c
function @joined() -> i64 vars 13 cold {
entry:
  %1 = call g1() : i64
  %2 = call g2() : i64
  %3 = call g3() : i64
  %4 = call g4() : i64
  %5 = call g5() : i64
  %6 = call g6() : i64
  %7 = call g7() : i64
  %8 = call g0() : i64
  %12 = eq %8, 0 : i64
  branch %12, left, right
left:
  %9 = call g8() : i64
  %0 = call u0(%8) : unit
  jump join
right:
  %10 = call g9() : i64
  %0 = call u1(%1) : unit
  jump join
join:
  %11 = phi [%9, left], [%10, right] : i64
  %0 = call u1(%1) : unit
  %0 = call u2(%2) : unit
  %0 = call u3(%3) : unit
  %0 = call u4(%4) : unit
  %0 = call u5(%5) : unit
  %0 = call u6(%6) : unit
  %0 = call u7(%7) : unit
  %0 = call u89(%11) : unit
  return 0
}
function @looped() -> i64 vars 14 cold {
entry:
  %1 = call g1() : i64
  %2 = call g2() : i64
  %3 = call g3() : i64
  %4 = call g4() : i64
  %5 = call g5() : i64
  %6 = call g6() : i64
  %7 = call g7() : i64
  %8 = call g8() : i64
  jump head
head:
  %9 = phi [%8, entry], [%12, body] : i64
  %0 = call u1(%1) : unit
  %0 = call u89(%9) : unit
  %10 = call g0() : i64
  %13 = eq %10, 0 : i64
  branch %13, out, body
body:
  %11 = call g0() : i64
  %12 = call g9() : i64
  %0 = call u2(%2) : unit
  %0 = call u0(%11) : unit
  jump head
out:
  %0 = call u1(%1) : unit
  %0 = call u2(%2) : unit
  %0 = call u3(%3) : unit
  %0 = call u4(%4) : unit
  %0 = call u5(%5) : unit
  %0 = call u6(%6) : unit
  %0 = call u7(%7) : unit
  %0 = call u89(%9) : unit
  return 0
}"]
    (for [k (iterator.range 0 4)]
      (let
        [u
          (ir-debug-unit
            (& text)
            (if (= (% k 2) 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            2
            true
            (>= k 2))]
        (for [path (iterator.range 1 31)]
          (test.assert-i64-eq
            (kept-values-checked (& u) "joined" path)
            9
            "both arms reach the join")
          (test.assert-true
            (>= (kept-values-checked (& u) "looped" path) 10)
            "the loop is left again"))
        (test.assert-true
          (>= (unit-fn-frame (& u) "looped") 16)
          "values are spilled around the loop")))))

;; MIR callers that keep an argument over a call share the entry of a cold
;; callee, and each still passes its own value.
(test
  mir-cold-argument-entries-run
  (let
    [src
      "(define seen : i64 0)
(define (note [k : i64]) (:cold) : i64
  (let [a : i64 (bit-xor k seen)] [b : i64 (+ 1 (* a k))] [c : i64 (bit-xor (* b a) 2)] [d : i64 (+ 3 (* c b))]
       [e : i64 (bit-xor (* d c) 5)] [f : i64 (+ 7 (* e d))] [g : i64 (bit-xor (* f e) 9)] [h : i64 (+ 11 (* g f))]
    (set! seen (bit-and (bit-xor (* a h) (+ (* b g) (bit-xor (* c f) (+ (* d e) k)))) 65535))
    (+ seen (bit-and (+ (* a b) (bit-xor (* c d) (+ (* e f) (* g h)))) 255))))
(define (one [x : i64]) (:cold) : i64 (+ (note x) (* 3 x)))
(define (two [x : i64] [y : i64]) (:cold) : i64
  (let [r : i64 0]
    (while (< r y) (set! r (+ r (+ (note x) 1))))
    (+ r (+ (note y) x))))
(define (warm [n : i64]) : i64
  (let [i : i64 0] [sum : i64 0]
    (while (< i n)
      (set! sum (+ (* sum 3) (+ (note i) (one i))))
      (set! i (+ i 1)))
    sum))
(define (crypto-txt [n : i64]) (:cold) : i64
  (let [i : i64 0] [sum : i64 0]
    (while (< i n)
      (set! sum (+ (* sum 3) (+ (note i) 1)))
      (set! i (+ i 1)))
    sum))
(define (main) : i64 (% (+ (one 7) (+ (two 3 40) (+ (warm 9) (crypto-txt 4)))) 251))
"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    [calls : i64 0]
    [entries : i64 0]
    (for [f (iterator.range 0 u.fn-units.len)]
      (when
        (> (string.string-length (& (array-ref u.fn-units.slots f).entry)) 0)
        (+= entries 1)))
    (for [k (iterator.range 0 u.fn-instrs.len)]
      (let
        [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots k)]
        (when
          (and
            (= (cast ins.op : i64) mir_obj.mir-op-call-sym)
            (string.contains
              (& (array-ref u.fn-syms.slots ins.imm))
              "__tl_arg_entry:"))
          (+= calls 1))))
    (test.assert-i64-eq entries 1 "note has an entry")
    (test.assert-true (>= calls 1) "a MIR caller takes it")
    (test.assert-true
      (not (string.contains (& u.legacy-asm) "    call \"__tl_arg_entry:"))
      "only MIR callers take it")
    (let
      [mir-out (checked-ops-build-run (& src) 2 2)]
      (when
        (cfg linux true false)
        (test.assert-true (string.eq (& mir-out) "50|") "program exit code")))))

;; `walk` calls itself through its entry, and `hook` holds its own address: the
;; entry lies ahead of the function, which starts where it did.
(test
  mir-warm-argument-entries-run
  (let
    [src
      "(define seen : i64 1)
(define (walk [n : i64] [x : i64]) : i64
  (if (< n 1)
    (begin (set! seen (% (+ (* seen 3) x) 1000003)) seen)
    (let [a : i64 (walk (- n 1) x)] [b : i64 (walk (- n 2) x)]
      (% (+ (* a 5) (+ b x)) 1000003))))
(define hook : (-> i64 i64 i64) walk)
(define (main) : i64
  (let [k : i64 (walk 5 2)]
    (% (+ k (+ (hook 4 3) (walk 3 k))) 251)))
"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    [calls : i64 0]
    [entries : i64 0]
    (for [f (iterator.range 0 u.fn-units.len)]
      (let
        [fu (& (array-ref u.fn-units.slots f))]
        (when
          (string.contains (& fu.symbol) "walk")
          (test.assert-true (not fu.cold?) "walk is warm")
          (when (> (string.string-length (& fu.entry)) 0) (+= entries 1))
          (for [k
            (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
            (let
              [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots k)]
              (when
                (and
                  (= (cast ins.op : i64) mir_obj.mir-op-call-sym)
                  (string.eq
                    (& (array-ref u.fn-syms.slots ins.imm))
                    (& fu.entry)))
                (+= calls 1)))))))
    (test.assert-i64-eq entries 1 "walk has an entry")
    (test.assert-i64-eq calls 2 "walk calls it")
    (assert-exit-code (& src) "157|")))

;; Build `src` at -O2 and run it.
(define (assert-exit-code [src : (& str)] [want : (& str)]) : unit
  (let
    [mir-out (checked-ops-build-run src 2 0)]
    (when
      (cfg linux true false)
      (test.assert-true (string.eq (& mir-out) want) "program exit code"))))

;; Two arms of `route` end in the same call and go on to different blocks.
(test
  mir-cold-arms-keep-the-block-they-go-on-to
  (assert-exit-code
    "(define seen : i64 0)
(define (note [k : i64]) (:cold) : i64 (set! seen (% (+ (* seen 3) k) 1000003)) seen)
(define (route [a : i64] [b : i64]) (:cold) : i64
  (let [r : i64 (note 1)]
    (if (= a 1) (begin (note 5) (note 777)) (begin (note 6) (note 9)))
    (set! r (+ r seen))
    (if (if (= b 1) (< seen 100000) false) (begin (note 7) (note 777)) (begin (note 8) (note 11)))
    (+ r seen)))
(define (main) : i64 (% (+ (route 1 1) (+ (route 2 1) (route 1 2))) 251))
"
    "104|"))

;; Each String of `mix` has its address taken and lives in two slots.
(test
  mir-cold-frame-pairs-own-both-slots
  (let
    [src
      "(import stdlib.string as str)
(define seen : i64 0)
(define (note [k : i64]) (:cold) : i64 (set! seen (% (+ (* seen 3) k) 1000003)) seen)
(define (pick [k : i64]) (:cold) : String (match (bit-and (note k) 3) [0 \"a\"] [1 \"bcd\"] [2 \"xy\"] [_ \"efghijk\"]))
(define (size [s : (& str)] [k : i64]) (:cold) : i64 (+ (* k (str.string-length s)) (cast (str.string-ref s 0) : i64)))
(define (mix [n : i64]) (:cold) : i64
  (let [a : String (pick n)] [b : String (pick (+ n 1))] [c : String (pick (+ n 2))]
    (let [r : i64 (+ (size (& a) 4) (+ (size (& b) 6) (size (& c) 9)))]
      (set! a (pick r))
      (+ r (+ (size (& a) 3) (+ (size (& b) 5) (size (& c) 7)))))))
(define (main) : i64 (% (+ (mix 5) (* 3 (mix 8))) 251))
"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    (test.assert-true
      (>= (unit-fn-frame (& u) "mix") 48)
      "the frame holds three pairs")
    (assert-exit-code (& src) "188|")))

;; `left` and `right` have one body. Folding runs before argument entries, so the
;; folded twins stay interchangeable and neither takes an entry.
(test
  mir-cold-argument-entries-skip-folded-twins
  (let
    [src
      "(define (left [k : i64]) (:cold) : i64
  (let [a : i64 (* k 7)] [b : i64 (+ 1 (* a k))] [c : i64 (bit-xor (* b a) 2)] [d : i64 (+ 3 (* c b))]
       [e : i64 (bit-xor (* d c) 5)] [f : i64 (+ 7 (* e d))] [g : i64 (bit-xor (* f e) 9)] [h : i64 (+ 11 (* g f))]
    (bit-xor (bit-xor (* a h) (+ (* b g) (bit-xor (* c f) (+ (* d e) k)))) (+ (* a b) (bit-xor (* c d) (+ (* e f) (* g h)))))))
(define (right [k : u64]) (:cold) : u64
  (let [a : u64 (* k 7)] [b : u64 (+ 1 (* a k))] [c : u64 (bit-xor (* b a) 2)] [d : u64 (+ 3 (* c b))]
       [e : u64 (bit-xor (* d c) 5)] [f : u64 (+ 7 (* e d))] [g : u64 (bit-xor (* f e) 9)] [h : u64 (+ 11 (* g f))]
    (bit-xor (bit-xor (* a h) (+ (* b g) (bit-xor (* c f) (+ (* d e) k)))) (+ (* a b) (bit-xor (* c d) (+ (* e f) (* g h)))))))
(define (one [x : i64]) (:cold) : i64 (+ (left x) (* 3 x)))
(define (two [x : i64]) (:cold) : i64 (+ (left x) (* 5 x)))
(define (three [x : u64]) (:cold) : u64 (+ (right x) (* 7 x)))
(define (four [x : u64]) (:cold) : u64 (+ (right x) (* 9 x)))
(define (main) : i64 (bit-and (+ (one 7) (+ (two 3) (cast (+ (three 4) (four 5)) : i64))) 127))
"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    [lens : (Array i64 2) (array 0 0)]
    [seen : i64 0]
    [folded : i64 0]
    [entries : i64 0]
    (for [f (iterator.range 0 u.fn-units.len)]
      (let
        [fu (& (array-ref u.fn-units.slots f))]
        (when
          (or
            (string.eq (& fu.symbol) "_tl_left")
            (string.eq (& fu.symbol) "_tl_right"))
          (set! (array-ref lens seen) fu.instr-len)
          (+= seen 1)
          (when
            (< f u.fn-fold.len)
            (when (>= (array-ref u.fn-fold.slots f) 0) (+= folded 1)))
          (when (> (string.string-length (& fu.entry)) 0) (+= entries 1)))))
    (test.assert-i64-eq seen 2 "both twins are present")
    (test.assert-i64-eq folded 1 "right folds into left")
    (test.assert-i64-eq entries 0 "folded twins take no entry")
    (test.assert-i64-eq
      (array-ref lens 0)
      (array-ref lens 1)
      "the bodies match")
    (assert-exit-code (& src) "20|")))

;; `busy` has more live values than registers: emergency scratch borrow routes
;; `busy` through MIR with a prologue-allocated save slot (no mid-body push/pop)
;; and runs right on Linux and Win64.
(test
  mir-cold-function-without-free-scratch-stays-on-text
  (let
    [src
      "(define seen : i64 0)
(define (note [k : i64]) (:cold) : i64 (set! seen (% (+ (* seen 3) k) 1000003)) seen)
(define (fill [p : (&mut (Array i64 12))] [k : i64]) (:cold) : i64 (set! (array-ref p (bit-and k 7)) (+ k 1)) (note k))
(define (busy [p : (& (Array i64 14))]) (:cold) : i64
  (let [xs : (Array i64 12) (array 1 2 3 4 5 6 7 8 9 10 11 12)] [t : i64 (fill (&mut xs) 3)]
       [a : i64 (array-ref p 0)] [b : i64 (array-ref p 1)] [c : i64 (array-ref p 2)] [d : i64 (array-ref p 3)]
       [e : i64 (array-ref p 4)] [f : i64 (array-ref p 5)] [g : i64 (array-ref p 6)] [h : i64 (array-ref p 7)]
       [i : i64 (array-ref p 8)] [j : i64 (array-ref p 9)] [k : i64 (array-ref p 10)] [l : i64 (array-ref p 11)]
       [m : i64 (array-ref p 12)] [n : i64 (array-ref p 13)]
    (set! a (bit-xor a b)) (set! b (bit-xor b c)) (set! c (bit-xor c d)) (set! d (bit-xor d e)) (set! e (bit-xor e f))
    (set! f (bit-xor f g)) (set! g (bit-xor g h)) (set! h (bit-xor h i)) (set! i (bit-xor i j)) (set! j (bit-xor j k))
    (set! k (bit-xor k l)) (set! l (bit-xor l m)) (set! m (bit-xor m n)) (set! n (bit-xor n a))
    (let [r : i64 a]
      (set! r (+ (* 3 r) b)) (set! r (+ (* 3 r) c)) (set! r (+ (* 3 r) d)) (set! r (+ (* 3 r) e)) (set! r (+ (* 3 r) f))
      (set! r (+ (* 3 r) g)) (set! r (+ (* 3 r) h)) (set! r (+ (* 3 r) i)) (set! r (+ (* 3 r) j)) (set! r (+ (* 3 r) k))
      (set! r (+ (* 3 r) l)) (set! r (+ (* 3 r) m)) (set! r (+ (* 3 r) n))
      (+ r (+ (fill (&mut xs) 4) (+ (array-ref xs 3) (array-ref xs 4)))))))
(define (main) : i64
  (let [p : (Array i64 14) (array 3 1 4 1 5 9 2 6 5 3 5 8 9 7)]
    (bit-and (+ (busy (& p)) seen) 127)))
"]
    (for [k (iterator.range 0 2)]
      (let
        [u
          (src-unit
            (& src)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            2)]
        (test.assert-true
          (>= (unit-fn-frame (& u) "busy") 0)
          "busy routes through MIR with emergency scratch borrow")
        (when
          (= k 1)
          (for [fi (iterator.range 0 u.fn-units.len)]
            (let
              [fu (& (array-ref u.fn-units.slots fi))]
              (when
                (string.contains (& fu.symbol) "busy")
                (test.assert-i64-eq
                  fu.seh-push-count
                  (unit-fn-op-count (& u) "busy" mir_obj.mir-op-push-r)
                  "Win64 busy has zero mid-body pushes")))))
        (test.assert-true (>= (unit-fn-frame (& u) "fill") 0) "fill is on MIR")))
    (assert-exit-code (& src) "126|")))

;; Both words of `p` are live while `e` to `g` add 64-bit immediates through a
;; scratch register: no word of `p` is one.
(test
  mir-scratch-keeps-both-words-of-a-live-pair
  (let
    [src
      "(defstruct P (x i64) (y i64))
(define seen : i64 0)
(define (note [k : i64]) (:cold) : i64 (set! seen (% (+ (* seen 3) k) 1000003)) seen)
(define (mk [k : i64]) (:cold) : P (if (> k 1000) (mk (- k 999)) (P (note k) (+ (* k 10) (note 1)))))
(define (hold [a : i64] [b : i64] [c : i64] [d : i64]) (:cold) : i64
  (let [p : P (mk a)] [e : i64 (* a 7)] [f : i64 (* b 11)] [g : i64 (* c 13)] [h : i64 (* d 17)]
    (set! e (+ e 0x111111111)) (set! f (+ f 0x222222222)) (set! g (+ g 0x333333333))
    (+ (* p.y 5) (+ a (+ b (+ c (+ d (+ h (+ g (+ f (+ e p.x)))))))))))
(define (main) : i64 (bit-and (+ (hold 1 2 3 4) (hold 5 6 7 8)) 127))
"]
    (assert-exit-code (& src) "22|")))

;; At -O2 `twofold` gives one register to values never live together: a register
;; stays busy while any value it holds is live.
(test
  mir-scratch-keeps-a-shared-o2-home
  (let
    [src
      "(define (twofold [a : i64] [b : i64] [c : i64] [d : i64]) : i64
  (let [e : i64 (* a 7)] [f : i64 (* b 11)] [g : i64 (* c 13)] [h : i64 (* d 17)]
       [i : i64 (bit-xor a b)] [j : i64 (bit-xor c d)] [k : i64 (+ a d)] [l : i64 (+ b c)]
    (let [r : i64 (+ e (+ f (+ g (+ h (+ i (+ j (+ k (+ l 0x123456789ab))))))))]
      (let [s : i64 (* r 3)] [t : i64 (* r 5)] [u : i64 (bit-xor r 0x3456789abcd)] [v : i64 (bit-xor r 77)]
        (+ s (+ t (+ u (+ v 0x23456789abc))))))))
(define (main) : i64 (bit-and (+ (twofold 1 2 3 4) (twofold 5 6 7 8)) 127))
"]
    (for [k (iterator.range 0 2)]
      (let
        [u
          (src-unit
            (& src)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            2)]
        (test.assert-true
          (>= (unit-fn-frame (& u) "twofold") 0)
          "twofold is on MIR")))
    (assert-exit-code (& src) "96|")))

;; `/` holds %rax and %rdx and `shl` holds %rcx: none is scratch for them.
(test
  mir-scratch-keeps-div-and-shift-registers
  (let
    [src
      "(define (dvsh [a0 : i64] [b0 : i64] [c0 : i64] [d0 : i64]) (:cold) : i64
  (let [e : i64 (* a0 7)] [f : i64 (* b0 11)] [g : i64 (* c0 13)] [h : i64 (* d0 17)]
       [k : i64 (bit-xor a0 b0)] [l : i64 (bit-xor c0 d0)] [m : i64 (+ a0 d0)] [o : i64 (+ b0 c0)]
       [x : i64 (+ e (+ f (+ g (+ h (+ k (+ l (+ m (+ o 0x123456789ab))))))))]
       [y : i64 (bit-xor e 99)]
    (let [p : i64 (/ x (+ (bit-and y 15) 1))] [r : i64 (shl x (bit-and y 7))]
      (bit-xor p (+ r (+ x y))))))
(define (main) : i64 (bit-and (+ (dvsh 1 2 3 4) (dvsh 50 60 70 80)) 127))
"]
    (test.assert-true
      (>=
        (unit-fn-frame
          (& (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2))
          "dvsh")
        0)
      "dvsh is on MIR")
    (assert-exit-code (& src) "1|")))

;; `shb` homes the value of `d` in %rcx while it shifts by `b`: %rcx waits in
;; a free register around the shift, before the division. `shc` gives the count
;; and the result one -O2 home in %rcx: the result ends what it held.
(test
  mir-scratch-moves-a-value-out-of-rcx-for-a-shift
  (let
    [src
      "(define (shb [a : i64] [b : i64] [c : i64] [d : i64]) (:cold) : i64
  (let [x : i64 (+ d (* c 3))] [y : i64 (shl a (bit-and b 63))] [q : i64 (/ y (+ (bit-and c 7) 1))]
    (+ x (bit-xor y q))))
(define (shc [a : i64] [b : i64] [c : i64] [d : i64]) (:cold) : i64
  (let [e : i64 (* a 7)] [f : i64 (* b 11)] [g : i64 (* c 13)] [h : i64 (* d 17)]
       [k : i64 (bit-xor a b)] [l : i64 (bit-xor c d)] [m : i64 (+ a d)] [o : i64 (+ b c)]
       [x : i64 (+ e (+ f (+ g (+ h (+ k (+ l (+ m (+ o 0x123456789ab))))))))]
       [y : i64 (bit-xor e 99)]
    (let [r : i64 (shr (+ x y) (bit-and y 31))] [p : i64 (/ x (+ (bit-and y 15) 1))]
      (bit-xor p (+ r (+ x (+ y (+ k l))))))))
(define (main) : i64 (bit-and (+ (shb 9 3 5 7) (shc 1 2 3 4)) 127))
"]
    (for [k (iterator.range 0 2)]
      (let
        [u
          (src-unit
            (& src)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            2)]
        (test.assert-true (>= (unit-fn-frame (& u) "shb") 0) "shb is on MIR")
        (test.assert-true (>= (unit-fn-frame (& u) "shc") 0) "shc is on MIR")))
    (assert-exit-code (& src) "120|")))

;; Out of range, the count of `shb` aborts from %rcx after the value there has
;; moved out, before the shift: the stub exits with count plus width.
(test
  mir-scratch-shift-guard-reads-the-count-from-rcx
  (let
    [src
      "(define (stub-exit [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (stub-exit code))
(unsafe
  (define (stub-shift-at [site : (Ptr i64)] [c : i64] [w : i64] [s : i64])
    (:export-symbol \"tl_shift_abort_at\") : never
    (stub-exit (+ c w))))
(define (shb [a : i64] [b : i64] [c : i64] [d : i64]) (:cold) : i64
  (let [x : i64 (+ d (* c 3))] [y : i64 (shl a b)] [q : i64 (/ y (+ (bit-and c 7) 1))]
    (+ x (bit-xor y q))))
(define (main) : i64 (bit-and (+ (shb 9 3 5 7) (shb 1 70 2 3)) 127))
"]
    (test.assert-true
      (>=
        (unit-fn-frame
          (& (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2))
          "shb")
        0)
      "shb is on MIR")
    (assert-exit-code (& src) "134|")))

(test
  mir-switch-in-a-loop-keeps-its-index
  ;; `outer` and `tagged` compute the index before the loop: its one use runs
  ;; several times. `fresh` computes it in the block and may overwrite it.
  (let
    [src
      "(defenum Op (A) (B) (C) (D) (E) (F))
(define (outer [k : i64] [n : i64]) (:cold) : i64
  (let [i : i64 0] [s : i64 0]
    (while (< i n)
      (set! s (+ (* s 3) (match k [1 5] [2 7] [3 11] [4 13] [5 17] [6 19] [_ 1])))
      (set! i (+ i 1)))
    s))
(define (tagged [k : (& Op)] [n : i64]) (:cold) : i64
  (let [i : i64 0] [s : i64 0]
    (while (< i n)
      (set! s (+ (* s 3) (match k [(A) 5] [(B) 7] [(C) 11] [(D) 13] [(E) 17] [(F) 19])))
      (set! i (+ i 1)))
    s))
(define (fresh [k : i64] [n : i64]) (:cold) : i64
  (let [i : i64 0] [s : i64 0]
    (while (< i n)
      (set! s (+ (* s 3) (match (bit-and (+ k i) 7) [0 5] [1 7] [2 11] [3 13] [4 17] [5 19] [_ 1])))
      (set! i (+ i 1)))
    s))
(define (main) : i64
  (let [d : Op (D)]
    (% (+ (outer 4 3) (+ (* 5 (tagged (& d) 3)) (* 7 (fresh 2 4)))) 251)))
"]
    (for [lvl (iterator.range 1 3)]
      (let
        [mir-out (checked-ops-build-run (& src) lvl 3)]
        (when
          (cfg linux true false)
          (test.assert-true (string.eq (& mir-out) "135|") "program exit code"))))))

;; A wide switch index is rebased in place unless a value read after the
;; switch shares its register: `cast_ix` and `param_ix` give theirs up, while
;; `kept` and `again` read `k` again, which a 64-bit Cast index shares a
;; register with (the review repros of #11968).
(test
  mir-switch-rebases-an-index-nothing-reads-after
  (let
    [src
      "(define (cast_ix [k : i32]) (:cold) : i64
  (match (cast k : i64) [1 5] [2 7] [3 11] [4 13] [5 17] [6 19] [_ 1]))
(define (param_ix [k : i64]) (:cold) : i64
  (match k [1 5] [2 7] [3 11] [4 13] [5 17] [6 19] [_ 1]))
(define (kept [k : i64]) (:cold) : i64
  (let [u : u64 (cast k : u64)]
    (let [r : i64 (match u [1 5] [2 7] [3 11] [4 13] [5 17] [6 19] [_ 1])]
      (+ (* r k) (+ (* k 7) (- r 3))))))
(define (again [k : i64] [c : i64]) (:cold) : i64
  (let [u : u64 (cast k : u64)]
    (if (= c (cast (+ u 1) : i64)) 77
      (let [r : i64 (match u [1 5] [2 7] [3 11] [4 13] [5 17] [6 19] [_ 1])]
        (+ (* r k) (+ (* k 7) (- r 3)))))))
(define (main) : i64
  (% (+ (+ (cast_ix 3) (param_ix 6)) (+ (+ (kept 3) (kept 100)) (+ (again 5 1) (again 100 2)))) 251))
"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (src-unit (& src) target 2)]
        (for [name (array "cast_ix" "param_ix")]
          (test.assert-i64-eq
            (unit-fn-width-count (& u) name mir_obj.mir-op-mov-rr 8)
            0
            "the index is rebased in its own register"))))
    (assert-exit-code (& src) "65|")))

;; Prologues of the function named by `needle`, or 0 if one opens it. On Win64
;; one starts the unwind range, and no jump leaves that range.
(define (late-prologues [u : (& mir_obj.MirObjectUnit)] [needle : (& str)]) : i64
  (let
    [found : i64 0]
    (for [f (iterator.range 0 u.fn-units.len)]
      (let
        [fu (& (array-ref u.fn-units.slots f))]
        [run? : bool false]
        (when
          (string.contains (& fu.symbol) needle)
          (for [b (iterator.range 0 fu.block-count)]
            (for [i
              (iterator.range
                (array-ref u.fn-block-starts.slots (+ fu.block-start b))
                (if (< (+ b 1) fu.block-count)
                  (array-ref u.fn-block-starts.slots (+ fu.block-start (+ b 1)))
                  (+ fu.instr-start fu.instr-len)))]
              (let
                [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
                [op : i64 (cast ins.op : i64)]
                [range : i64 (mir_obj.mir-seh-range fu b)]
                [setup? : bool
                  (or
                    (= op mir_obj.mir-op-push-r)
                    (and
                      (= op mir_obj.mir-op-alu-ri)
                      (= (cast ins.dst : i64) mir_leaf.r-rsp)
                      (= (cast ins.cc : i64) mir_obj.mir-alu-sub)))]
                (when
                  (and setup? (not run?))
                  (when (= i fu.instr-start) (return 0))
                  (+= found 1)
                  (when
                    (>= fu.seh-push-count 0)
                    (test.assert-i64-eq range b "a prologue opens its range")))
                (set! run? setup?)
                (when
                  (and
                    (= op mir_obj.mir-op-jmp)
                    (>= fu.seh-push-count 0)
                    (>= range 0))
                  (test.assert-i64-eq
                    (mir_obj.mir-seh-range fu ins.imm)
                    range
                    "a jump stays in its unwind range"))))))))
    found))

(test
  mir-cold-early-exits-run-without-the-frame
  ;; `guard`: one way around. `routed`: two arms would need a prologue each.
  ;; `looped`: the prologue stands before the loop, not in it. `crossed`: its
  ;; first result lives where an argument still waits. `stacked`:
  ;; the exit reads a stack argument. `shared`: both sides end in one return.
  (let
    [src
      "(define seen : i64 1)
(define runs : i64 0)
(define (note [k : i64]) (:cold) : i64 (set! seen (% (+ (* seen 3) k) 1000003)) seen)
(define (guard [a : i64] [b : i64]) (:cold) : i64 (if (< a 0) b (+ (note a) b)))
(define (routed [k : i64] [a : i64] [b : i64]) (:cold) : i64
  (match k
    [0 (guard b a)]
    [1 (+ (note a) (* 2 (+ (note b) a)))]
    [2 (- a b)]
    [3 (guard a b)]
    [4 (* (note b) (+ (note a) b))]
    [_ b]))
(define (looped [n : i64] [a : i64]) (:cold) : i64
  (if (<= n 0)
    a
    (let [i : i64 0] [s : i64 a]
      (while (< i n) (set! s (+ s (note (+ s i)))) (set! i (+ i 1)))
      s)))
(define (crossed [a : i64] [b : i64] [c : i64] [d : i64]) (:cold) : i64
  (let [x : i64 (bit-xor (+ a b) d)]
    (if (< x c) (- (+ x c) (* d b)) (+ (note x) (+ (* a 3) (+ (* b 5) (+ c d)))))))
(define (stacked [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64] [h : i64]) (:cold) : i64
  (if (= a 0) (- h g) (+ (note (+ g b)) (+ (* h 3) (+ c (+ d (+ e f)))))))
(define (shared [a : i64] [b : i64]) (:cold) : i64
  (begin
    (when (> a 3) (set! runs (+ runs (note b))) (when (> b 5) (set! runs (+ runs (note a)))))
    b))
(define (main) : i64
  (let [t : i64 0] [i : i64 -2]
    (while (< i 7)
      (set! t (% (+ (* t 7) (+ (guard i 4) (+ (routed i 9 5) (+ (looped i 3) (+ (crossed i 2 8 1) (+ (stacked i 1 2 3 4 5 6 7) (shared i 6))))))) 1000003))
      (set! i (+ i 1)))
    (bit-and (+ t (+ runs seen)) 127)))
"]
    (for [k (iterator.range 0 2)]
      (let
        [u
          (src-unit
            (& src)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            2)]
        (for [name (array "guard" "looped" "stacked" "shared")]
          (test.assert-i64-eq (late-prologues (& u) name) 1 name))
        (test.assert-i64-eq
          (late-prologues (& u) "crossed")
          0
          "a frameless result would overwrite an argument")
        (test.assert-i64-eq
          (late-prologues (& u) "routed")
          0
          "one prologue cannot serve both calling arms")))
    (assert-exit-code (& src) "37|")))

;; The prologue of `gate` heads the block both frameless arms jump to, which
;; only jumps on into its loop. A jump from an arm runs that prologue first.
(test
  mir-cold-jumps-into-the-wrap-entry-run-its-prologue
  (let
    [src
      "(define seen : i64 1)
(define flip : i64 0)
(define (note [k : i64]) (:cold) : i64
  (if (> k 1000) (note (- k 1000)) (begin (set! seen (% (+ (* seen 3) k) 1000003)) seen)))
(define (gate [a : i64] [b : i64]) (:cold) : i64
  (if (< a 0)
    b
    (begin
      (if (> b 2) (set! flip (+ flip b)) (set! flip (- flip a)))
      (while (< (note a) 500000) (set! flip (+ flip 1)))
      (+ flip b))))
(define (main) : i64
  (let [t : i64 0] [i : i64 -2]
    (while (< i 7)
      (set! t (% (+ (* t 7) (gate i (- 5 i))) 1000003))
      (set! i (+ i 1)))
    (bit-and (+ t seen) 127)))
"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (src-unit (& src) target 2)]
        (test.assert-i64-eq (late-prologues (& u) "gate") 1 "gate is wrapped")))
    (assert-exit-code (& src) "2|")))

(test
  mir-warm-frames-home-a-value-in-rbp
  ;; `busy` keeps more values across its calls than there are other
  ;; callee-saved registers: one lives in %rbp, saved once like them and read
  ;; after a call. Its early exit still runs before the prologue. `light`
  ;; reads its sixth value twice: cheaper in a slot than a push and a pop.
  (let
    [src
      "(define seen : i64 0)
(define (note [k : i64]) : i64 (set! seen (% (+ (* seen 3) k) 1000003)) seen)
(define (busy [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64]) : i64
  (if (< a -5)
    b
    (let [t : i64 (if (> a 0) (busy (- a 1) (+ b 1) c d e f) (note b))]
      (let [u : i64 (if (> b 3) (busy (- a 2) (- b 1) d c f e) (note c))]
        (+ (* a 3) (+ (* b 5) (+ (* c 7) (+ (* d 11) (+ (* e 13) (+ (* f 17) (+ t u)))))))))))
(define (light [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64]) : i64
  (if (< a 0) f (let [t : i64 (pong a b c d e)] (+ t (light (- a 1) b c d e f)))))
(define (pong [a : i64] [b : i64] [c : i64] [d : i64] [e : i64]) : i64
  (if (> a 2) (light (- a 2) e d c b a) (note (+ a (* b (+ c (* d e)))))))
(define (main) : i64 (bit-and (+ (busy 3 2 3 4 5 6) (+ (busy -9 2 3 4 5 6) (+ (light 5 2 3 4 5 6) seen))) 127))
"]
    (for [k (iterator.range 0 2)]
      (let
        [u
          (src-unit
            (& src)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            2)]
        [rbp : i64 mir_leaf.r-rbp]
        [pushes : i64 0]
        [saved : i64 0]
        [reads : i64 0]
        [light : i64 0]
        [called? : bool false]
        (test.assert-i64-eq
          (late-prologues (& u) "busy")
          1
          "the early exit runs without the frame")
        (for [fu (& u.fn-units)]
          (when
            (string.contains (& fu.symbol) "light")
            (for [i
              (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
              (when
                (= (cast (array-ref u.fn-instrs.slots i).src1 : i64) rbp)
                (+= light 1))))
          (when
            (string.contains (& fu.symbol) "busy")
            (for [i
              (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
              (let
                [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
                [op : i64 (cast ins.op : i64)]
                (cond
                  [(= op mir_obj.mir-op-push-r)
                    (+= pushes 1)
                    (when (= (cast ins.src1 : i64) rbp) (+= saved 1))]
                  [(= op mir_obj.mir-op-call-sym) (set! called? true)]
                  [(and
                      called?
                      (!= op mir_obj.mir-op-pop-r)
                      (or
                        (= (cast ins.src1 : i64) rbp)
                        (= (cast ins.src2 : i64) rbp)))
                    (+= reads 1)]
                  [else unit])))
            (when
              (= k 1)
              (test.assert-i64-eq
                fu.seh-push-count
                pushes
                "Win64 describes every push"))))
        (test.assert-i64-eq saved 1 "%rbp is saved once")
        (test.assert-true (> reads 0) "%rbp holds a value across a call")
        (test.assert-i64-eq light 0 "a value read twice keeps its slot")))
    (assert-exit-code (& src) "42|")))

;; Walk `needle` in order, with the %rsp offset of the frame address each
;; register and slot holds. `call seeD` must get the address of word D of the
;; object, and a store of the constant 7000 + D must write that word. Returns
;; the calls seen, plus 100 for each frame address stored.
(define (frame-addresses-checked
  [u : (& mir_obj.MirObjectUnit)]
  [needle : (& str)]) : i64
  (let
    [found : i64 0]
    [object : i64 -1]
    [regs : (Array i64 16) (make-array i64 16)]
    [mem : (__tl_dyn-array i64) (__tl_make-array i64 4096)]
    (for [r (iterator.range 0 16)]
      (set! (array-ref regs r) -1))
    (for [s (iterator.range 0 4096)]
      (set! (array-ref mem s) -1))
    (for [fu (& u.fn-units)]
      (when
        (string.contains (& fu.symbol) needle)
        (for [k (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
          (let
            [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots k)]
            [op : i64 (cast ins.op : i64)]
            [dst : i64 (written-dst ins)]
            [base : i64 (cast ins.src1 : i64)]
            [at : i64
              (cond
                [(or (not (fx.mir-instr-mem? (& ins))) (>= base 16)) -1]
                [(= base mir_leaf.r-rsp) (mir_obj.mir-instr-disp ins)]
                [(>= (array-ref regs base) 0)
                  (+ (array-ref regs base) (mir_obj.mir-instr-disp ins))]
                [else -1])]
            [value : i64 -1]
            (cond
              [(= op mir_obj.mir-op-lea-idx) (set! value at)]
              [(= op mir_obj.mir-op-mov-rr) (set! value (array-ref regs base))]
              [(and (= op mir_obj.mir-op-load) (>= at 0))
                (set! value (array-ref mem (/ at 8)))]
              [(and (= op mir_obj.mir-op-store-r) (>= at 0))
                (let
                  [src : i64 (array-ref regs (cast ins.src2 : i64))]
                  (set! (array-ref mem (/ at 8)) src)
                  (when (>= src 0) (+= found 100)))]
              [(= op mir_obj.mir-op-store-i)
                (let
                  [word : i64
                    (-
                      (mir_obj.mir-unpack-imm ins.imm (cast ins.width : i64))
                      7000)]
                  (when
                    (and (>= word 0) (< word 1000))
                    (when (< object 0) (set! object (- at (* 8 word))))
                    (test.assert-i64-eq
                      at
                      (+ object (* 8 word))
                      "a store to another word of the frame")))]
              [(= op mir_obj.mir-op-call-sym)
                (let
                  [sym : String
                    (string.copy (& (array-ref u.fn-syms.slots ins.imm)))]
                  (when
                    (string.contains (& sym) "see")
                    (+= found 1)
                    (test.assert-i64-eq
                      (array-ref
                        regs
                        (if u.coff
                          1
                          7))
                      (+
                        object
                        (*
                          8
                          (-
                            (cast
                              (string.string-ref
                                (& sym)
                                (- (string.string-length (& sym)) 1))
                              : i64)
                            48)))
                      "a call with another address"))
                  (for [r (array 0 1 2 8 9 10 11)]
                    (set! (array-ref regs r) -1))
                  (unless
                    u.coff
                    (set! (array-ref regs 6) -1)
                    (set! (array-ref regs 7) -1)))]
              [else unit])
            (when
              (and
                (>= dst 0)
                (< dst 16)
                (!= dst mir_leaf.r-rsp)
                (!= op mir_obj.mir-op-pop-r))
              (set! (array-ref regs dst) value))))))
    found))

;; `name` keeps the addresses of words 0 and 2 of an object of `words` words
;; across calls that clobber each register a caller saves. It may return ahead
;; of its frame.
(define (kept-address-function [name : (& str)] [words : i64] [mark : (& str)]) : String
  (let
    [text : String
      (str_cat.str-cat
        "function @"
        name
        "(a=%0:i64) -> i64 vars "
        (string.int->string (+ 20 words))
        mark
        " {
entry:
  %7 = lt %0, 0 : i64
  branch %7, early, body
early:
  return %0
body:
")]
    (str_cat.str-cat
      text
      "  %1 = addr_of %"
      (string.int->string (+ 19 words))
      " storage "
      (string.int->string words)
      " : i64
  %2 = gep %1, 2 : i64
  store_ptr %1, 7000 : i64
  store_ptr %1, 7000 : i64
  %8 = call see0(%1) : i64
  store_ptr %2, 7002 : i64
  store_ptr %2, 7002 : i64
  store_ptr %1, 7000 : i64
  store_ptr %1, 7000 : i64
  %9 = call see2(%2) : i64
  store_ptr %1, 7000 : i64
  store_ptr %1, 7000 : i64
  store_ptr %2, 7002 : i64
  store_ptr %2, 7002 : i64
  %10 = add %8, %9 : i64
  return %10
}
")))

(test
  mir-frame-addresses-are-formed-anew-behind-calls
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      (str_cat.str-cat
        "extern @see0 symbol \"see0\" : (-> (Ptr i64) i64) abi c
extern @see2 symbol \"see2\" : (-> (Ptr i64) i64) abi c
"
        (kept-address-function "small" 6 "")
        (kept-address-function "anchored" 12 " cold")
        (kept-address-function "paged" 600 ""))]
    (for [k (iterator.range 0 2)]
      (let
        [u
          (ir-unit
            (& text)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            2
            true)]
        (for [name (array "small" "anchored" "paged")]
          ;; A frame that takes a stack probe is set up at the start.
          (unless
            (string.eq name "paged")
            (test.assert-i64-eq (late-prologues (& u) name) 1 "a late prologue"))
          (test.assert-i64-eq (frame-addresses-checked (& u) name) 2 name))))))

;; `%5` holds `%4` over a call in `copied` alone: in the others it gets the other
;; address as well, or only that one, and `%4` takes it from there.
(test
  mir-frame-address-copies-with-two-sources-keep-their-slots
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @see0 symbol \"see0\" : (-> (Ptr i64) i64) abi c
extern @see2 symbol \"see2\" : (-> (Ptr i64) i64) abi c
function @copied(a=%0:i64) -> i64 vars 22 {
entry:
  %1 = addr_of %21 storage 6 : i64
  %2 = gep %1, 2 : i64
  %4 = gep %1, 0 : i64
  store_ptr %1, 7000 : i64
  %5 = mov %4 : (Ptr i64)
  %8 = call see0(%4) : i64
  %4 = mov %5 : (Ptr i64)
  %9 = call see0(%4) : i64
  %10 = add %8, %9 : i64
  return %10
}
function @refilled(a=%0:i64) -> i64 vars 22 {
entry:
  %1 = addr_of %21 storage 6 : i64
  %2 = gep %1, 2 : i64
  %4 = gep %1, 0 : i64
  store_ptr %1, 7000 : i64
  %5 = mov %4 : (Ptr i64)
  %8 = call see0(%4) : i64
  %5 = gep %1, 2 : i64
  %4 = mov %5 : (Ptr i64)
  %9 = call see2(%4) : i64
  %10 = add %8, %9 : i64
  return %10
}
function @chained(a=%0:i64) -> i64 vars 22 {
entry:
  %1 = addr_of %21 storage 6 : i64
  %2 = gep %1, 2 : i64
  %4 = gep %1, 0 : i64
  store_ptr %1, 7000 : i64
  %5 = mov %2 : (Ptr i64)
  %8 = call see0(%4) : i64
  %4 = mov %5 : (Ptr i64)
  %9 = call see2(%4) : i64
  %10 = add %8, %9 : i64
  return %10
}
function @swapped(a=%0:i64) -> i64 vars 22 {
entry:
  %1 = addr_of %21 storage 6 : i64
  %2 = gep %1, 2 : i64
  %4 = gep %1, 0 : i64
  store_ptr %1, 7000 : i64
  %5 = mov %4 : (Ptr i64)
  %8 = call see0(%4) : i64
  %5 = mov %2 : (Ptr i64)
  %4 = mov %5 : (Ptr i64)
  %9 = call see2(%4) : i64
  %5 = mov %4 : (Ptr i64)
  %10 = add %8, %9 : i64
  return %10
}
"]
    (for [k (iterator.range 0 4)]
      (let
        [u
          (ir-unit
            (& text)
            (if (= (% k 2) 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            (+ 1 (/ k 2))
            true)]
        (test.assert-i64-eq
          (frame-addresses-checked (& u) "copied")
          2
          "no slot holds the address")
        (for [name (array "refilled" "chained" "swapped")]
          (test.assert-i64-eq
            (% (frame-addresses-checked (& u) name) 100)
            2
            name))))))

;; The base of a load of 72(%rsp) behind an instruction, when `reg` got the
;; address 72(%rsp) ahead of it; the load still reads that word. `shape` 1 adds
;; %rax to the address, 2 begins a block behind the instruction, 3 a block that
;; something jumps to. -1 if a load ahead of the instruction has another base.
(define (frame-base-behind
  [reg : i64]
  [shape : i64]
  [keep : i64]
  [ins : mir_obj.MirInstr]) : i64
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [none : i64 mir_leaf.no-reg]
    [rsp : i64 mir_leaf.r-rsp]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (when
      (= shape 3)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-jcc
        0
        4
        0
        0
        0
        0
        0
        1))
    (push-ins!
      (&mut b)
      mir_obj.mir-op-lea-idx
      8
      reg
      rsp
      (if (= shape 1)
        0
        none)
      72)
    (push-ins! (&mut b) mir_obj.mir-op-load 8 10 rsp none 72)
    (mir_instrs.push-ref! (&mut b.instrs) ins)
    (when (>= shape 2) (mir_obj.mir-fn-builder-begin-block! (&mut b)))
    (push-ins! (&mut b) mir_obj.mir-op-load 8 10 rsp none 72)
    (push-ins! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0)
    (mir_leaf.reuse-bases! (&mut b) keep false 0)
    (let
      [n : i64 b.instrs.len]
      [ahead : mir_obj.MirInstr (array-ref b.instrs.slots (- n 4))]
      [behind : mir_obj.MirInstr (array-ref b.instrs.slots (- n 2))]
      [base : i64 (cast behind.src1 : i64)]
      (test.assert-i64-eq
        (mir_obj.mir-instr-disp behind)
        (if (= base rsp)
          72
          0)
        "the same word")
      (if (=
        (cast ahead.src1 : i64)
        (if (= shape 1)
          rsp
          reg))
        base
        -1))))

;; A register stops standing for a frame address at any write to it, also of
;; one byte; a copy and the result of a call that returns its result address
;; start to. %xmm numbers are no registers, and a store leaves the address be.
(test
  mir-frame-bases-end-where-the-register-changes
  (let
    [none : i64 mir_leaf.no-reg]
    [rsp : i64 mir_leaf.r-rsp]
    ;; Register, then the instruction's op, width, cc, dst, src1, src2 and imm,
    ;; then the base expected behind it.
    [rows : (Array (Array i64 9) 31)
      (array
        (array 3 mir_obj.mir-op-cmp-rr 8 0 3 3 0 0 3)
        (array 3 mir_obj.mir-op-store-r 8 0 none 3 3 0 3)
        (array 3 mir_obj.mir-op-xorps-zero 16 0 3 0 0 0 3)
        (array 3 mir_obj.mir-op-load-xmm 16 0 3 0 none 0 3)
        (array 3 mir_obj.mir-op-mov-rr 8 0 6 3 0 0 3)
        (array 3 mir_obj.mir-op-mov-ri 8 0 3 0 0 5 rsp)
        (array 3 mir_obj.mir-op-mov-ri 1 0 3 0 0 5 rsp)
        (array 3 mir_obj.mir-op-setcc 1 4 3 0 0 0 rsp)
        (array 3 mir_obj.mir-op-cmovcc 8 4 3 1 0 0 rsp)
        (array 3 mir_obj.mir-op-mov-rr 8 0 3 1 0 0 rsp)
        (array 3 mir_obj.mir-op-mov-rr 4 0 3 3 0 0 rsp)
        (array 3 mir_obj.mir-op-mov-zx 1 0 3 1 0 0 rsp)
        (array 3 mir_obj.mir-op-load 8 0 3 0 none 0 rsp)
        (array 3 mir_obj.mir-op-alu-ri 8 0 3 0 0 8 rsp)
        (array 3 mir_obj.mir-op-inc 8 0 3 0 0 0 rsp)
        (array 1 mir_obj.mir-op-call-sym 0 0 0 0 0 0 rsp)
        (array 3 mir_obj.mir-op-call-sym 0 0 0 0 0 0 3)
        (array 7 mir_obj.mir-op-call-sym 0 0 0 0 0 0 rsp)
        (array 7 mir_obj.mir-op-call-sym 0 7 0 0 0 0 0)
        (array 1 mir_obj.mir-op-call-sym 0 7 0 0 0 0 rsp)
        (array 1 mir_obj.mir-op-call-sym 0 1 0 0 0 0 0)
        (array 7 mir_obj.mir-op-call-sym 0 1 0 0 0 0 rsp)
        (array 1 mir_obj.mir-op-muldiv 8 0 0 6 0 0 1)
        (array 0 mir_obj.mir-op-muldiv 8 0 0 6 0 0 rsp)
        (array 2 mir_obj.mir-op-muldiv 8 0 0 6 0 0 rsp)
        (array 2 mir_obj.mir-op-cxt 8 0 2 0 0 0 rsp)
        (array 3 mir_obj.mir-op-push-r 8 0 0 1 0 0 rsp)
        (array 3 mir_obj.mir-op-pop-r 8 0 1 0 0 0 rsp)
        (array 3 mir_obj.mir-op-alu-ri 8 mir_obj.mir-alu-sub rsp 0 0 8 rsp)
        (array 3 mir_obj.mir-op-mov-rr 8 0 rsp 3 0 0 rsp)
        (array 3 mir_obj.mir-op-local 0 0 0 0 0 0 rsp))]
    (for [k (iterator.range 0 31)]
      (let
        [row : (Array i64 9) (array-ref rows k)]
        (test.assert-i64-eq
          (frame-base-behind
            (array-ref row 0)
            0
            0
            (mir_obj.MirInstr
              (cast (array-ref row 1) : u8)
              (cast (array-ref row 2) : u8)
              (cast (array-ref row 3) : u8)
              (cast (array-ref row 4) : u8)
              (cast (array-ref row 5) : u8)
              (cast (array-ref row 6) : u8)
              (cast 0 : u8)
              (cast 0 : u8)
              (array-ref row 7)))
          (array-ref row 8)
          (str_cat.str-cat "row " (string.int->string k)))))
    (let
      [cmp (mir_leaf.mk-ins mir_obj.mir-op-cmp-rr 8 3 3 0 0 0)]
      [call (mir_leaf.mk-ins mir_obj.mir-op-call-sym 0 0 0 0 0 0)]
      (test.assert-i64-eq
        (frame-base-behind 6 1 0 cmp)
        rsp
        "an address with an index is another one")
      (test.assert-i64-eq
        (frame-base-behind 3 2 0 cmp)
        3
        "a block entered from above")
      (test.assert-i64-eq
        (frame-base-behind 3 3 0 cmp)
        rsp
        "a block something jumps to")
      ;; The anchor holds in every block, and nothing else does.
      (test.assert-i64-eq (frame-base-behind 5 3 32 cmp) 5 "the anchor")
      (test.assert-i64-eq (frame-base-behind 5 0 32 call) 5 "the anchor")
      (test.assert-i64-eq
        (frame-base-behind
          5
          0
          32
          (mir_leaf.mk-ins mir_obj.mir-op-alu-ri 8 rsp 0 0 0 8))
        5
        "a block behind an epilogue has the anchor")
      (test.assert-i64-eq (frame-base-behind 3 3 32 cmp) rsp "not the anchor"))))

;; A call says which register held the result address it returns: the first
;; argument's of the target. A later argument, or a C function, says none.
(test
  mir-calls-name-the-result-address-they-return
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @cmk symbol \"cmk\" : (-> (Ptr i64) i64 i64) abi c
function @mk(p=%0:(Ptr i64), a=%1:i64) -> i64 vars 2 cold {
entry:
  store_ptr %0, %1 : i64
  return %1
}
function @late(a=%0:i64, p=%1:(Ptr i64)) -> i64 vars 2 cold {
entry:
  store_ptr %1, %0 : i64
  return %0
}
function @first(x=%0:i64, p=%1:(Ptr i64)) -> i64 vars 5 cold {
entry:
  %2 = call mk([sret arg 0] %1, %0) : i64
  %3 = add %2, %0 : i64
  return %3
}
function @second(x=%0:i64, p=%1:(Ptr i64)) -> i64 vars 5 cold {
entry:
  %2 = call late([sret arg 1] %0, %1) : i64
  %3 = add %2, %0 : i64
  return %3
}
function @plain(x=%0:i64, p=%1:(Ptr i64)) -> i64 vars 5 cold {
entry:
  %2 = call mk(%1, %0) : i64
  %3 = add %2, %0 : i64
  return %3
}
function @outer(x=%0:i64, p=%1:(Ptr i64)) -> i64 vars 5 cold {
entry:
  %2 = call cmk([sret arg 0] %1, %0) : i64
  %3 = add %2, %0 : i64
  return %3
}"]
    (for [win? (array false true)]
      (let
        [u
          (ir-unit
            (& text)
            (if win?
              (be_state.CompilerBackendTarget.Windows)
              (be_state.CompilerBackendTarget.Linux))
            2
            true)]
        [calls : i64 0]
        (for [fu (& u.fn-units)]
          (for [k
            (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
            (let
              [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots k)]
              (when
                (= (cast ins.op : i64) mir_obj.mir-op-call-sym)
                (+= calls 1)
                (test.assert-i64-eq
                  (cast ins.cc : i64)
                  (if (string.contains (& fu.symbol) "first")
                    (if win?
                      1
                      7)
                    0)
                  (string.copy fu.symbol))))))
        (test.assert-i64-eq calls 4 "four calls")))))

;; The work per frame access does not grow with the block: one that did would
;; run into the test's deadline.
(test
  mir-frame-bases-of-a-large-block-take-linear-time
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [none : i64 mir_leaf.no-reg]
    [n : i64 400000]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (for [r (iterator.range 0 10)]
      (unless
        (or (= r mir_leaf.r-rsp) (= r mir_leaf.r-rbp))
        (push-ins!
          (&mut b)
          mir_obj.mir-op-lea-idx
          8
          r
          mir_leaf.r-rsp
          none
          (+ 4096 (* 256 r)))))
    (for [k (iterator.range 0 n)]
      (push-ins!
        (&mut b)
        mir_obj.mir-op-load
        8
        10
        mir_leaf.r-rsp
        none
        (+ 4096 (* 8 (% k 64)))))
    (mir_leaf.reuse-bases! (&mut b) 0 false 0)
    (for [k (iterator.range 0 n)]
      (let
        [ins : mir_obj.MirInstr (array-ref b.instrs.slots (+ 8 k))]
        (unless
          (and
            (!= (cast ins.src1 : i64) mir_leaf.r-rsp)
            (=
              (+ (* 256 (cast ins.src1 : i64)) (mir_obj.mir-instr-disp ins))
              (* 8 (% k 64))))
          (io.panic "a load of another word"))))))

;; The saves of `needle` that no other instruction names, plus 100 if %rsp is
;; off the ABI's alignment at a call that is not `tl_oob_abort`; -1 without MIR.
(define (idle-saves [u : (& mir_obj.MirObjectUnit)] [needle : (& str)]) : i64
  (for [fu (& u.fn-units)]
    (when
      (string.contains (& fu.symbol) needle)
      (let
        [saved : i64 0]
        [named : i64 0]
        [depth : i64 8]
        [off : i64 0]
        (for [k (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
          (let
            [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots k)]
            [op : i64 (cast ins.op : i64)]
            (cond
              [(= op mir_obj.mir-op-push-r)
                (set! saved (bit-or saved (shl 1 (cast ins.src1 : i64))))
                (+= depth 8)]
              [(= op mir_obj.mir-op-pop-r) unit]
              [else
                (when
                  (and
                    (= op mir_obj.mir-op-alu-ri)
                    (= (cast ins.dst : i64) mir_leaf.r-rsp)
                    (= (cast ins.cc : i64) mir_obj.mir-alu-sub))
                  (+= depth ins.imm))
                (when
                  (and
                    (= op mir_obj.mir-op-call-sym)
                    (!= (% depth 16) 0)
                    (not
                      (string.eq
                        (& (array-ref u.fn-syms.slots ins.imm))
                        "tl_oob_abort")))
                  (set! off 100))
                (for [r (array ins.dst ins.src1 ins.src2)]
                  (when
                    (< r 16)
                    (set! named (bit-or named (shl 1 (cast r : i64))))))])))
        (for [r (iterator.range 0 16)]
          (when
            (!= (bit-and (bit-and saved (bit-not named)) (shl 1 r)) 0)
            (+= off 1)))
        (return off))))
  -1)

;; `@name` stores the `n` words at %1 to %0, or runs `call` and returns %4 over
;; a Phi: more values than the registers a caller saves, but none spilled.
(define (many-values-function
  [name : (& str)]
  [params : (& str)]
  [n : i64]
  [call : (& str)]) : String
  (let
    [text : String
      (str_cat.str-cat
        "function @"
        name
        "("
        params
        ") -> i64 vars 60 {
entry:
  %2 = load %1 : i64
  %3 = lt %2, 0 : i64
  branch %3, less, more
less:
"
        call
        "  jump join
more:
")]
    (for [k (iterator.range 0 n)]
      (let
        [at : String (string.int->string (+ 20 k))]
        [to : String (string.int->string (+ 32 k))]
        (set!
          text
          (str_cat.str-cat
            text
            "  %"
            (& at)
            " = gep %1, "
            (string.int->string k)
            " : i64\n  %"
            (& to)
            " = load %"
            (& at)
            " : i64\n"))))
    (for [k (iterator.range 0 n)]
      (let
        [to : String (string.int->string (+ 44 k))]
        (set!
          text
          (str_cat.str-cat
            text
            "  %"
            (& to)
            " = gep %0, "
            (string.int->string k)
            " : i64\n  store_ptr %"
            (& to)
            ", %"
            (string.int->string (+ 32 k))
            " : i64\n"))))
    (str_cat.str-cat
      text
      "  jump join
join:
  %7 = phi [%4, less], [%33, more] : i64
  return %7
}
")))

;; Without a stack area the saves align %rsp for calls. An odd number of idle
;; ones stays where a function is called, goes ahead of `tl_oob_abort` alone, and
;; stays where an argument on the stack is read past them. Nor is %rsp padded
;; to align it for `tl_oob_abort` alone (`pad9`, `pad11`).
(test
  mir-idle-saves-go-without-a-stack-area
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [two "d=%0:(Ptr i64), s=%1:(Ptr i64)"]
    [seven
      "d=%0:(Ptr i64), s=%1:(Ptr i64), a=%8:i64, b=%9:i64, c=%10:i64, e=%11:i64, f=%12:i64"]
    [calls "  %5 = call g(%2) : i64
  %4 = add %5, %2 : i64
"]
    [aborts "  %5 = call tl_oob_abort() : unit
  %4 = add %2, 1 : i64
"]
    [reads "  %4 = add %2, %12 : i64
"]
    [text
      (str_cat.str-cat
        "extern @tl_oob_abort symbol \"tl_oob_abort\" : (-> unit) abi c
extern @g symbol \"g\" : (-> i64 i64) abi c
"
        (many-values-function "even" two 8 calls)
        (many-values-function "odd" two 10 calls)
        (many-values-function "aborts" two 10 aborts)
        (many-values-function "pad9" two 9 aborts)
        (many-values-function "pad11" two 11 aborts)
        (many-values-function "reads" seven 8 reads))]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    (for [name (array "even" "odd" "aborts" "pad9" "pad11" "reads")]
      (test.assert-i64-eq (unit-fn-frame (& u) name) 0 "no stack area"))
    (test.assert-i64-eq (idle-saves (& u) "even") 0 "two idle saves go")
    (test.assert-i64-eq (idle-saves (& u) "odd") 1 "one would misalign a call")
    (test.assert-i64-eq (idle-saves (& u) "aborts") 0 "an abort takes any %rsp")
    (test.assert-true
      (> (idle-saves (& u) "reads") 0)
      "a stack argument is read past the saves")))

;; A zero extension goes behind the same one in the same block, also from another
;; register; behind another instruction or width it stays.
(test
  mir-repeated-zero-extensions-go
  (for [k (iterator.range 0 6)]
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [ends (mir_leaf.tail-ends-new)]
      ;; Two equal `add`s are both needed.
      [op : i64
        (if (= k 5)
          mir_obj.mir-op-alu-ri
          mir_obj.mir-op-mov-zx)]
      [src : i64
        (if (= k 1)
          1
          0)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-ins! (&mut b) op 1 0 src 0 0)
      (when (= k 2) (push-ins! (&mut b) mir_obj.mir-op-setcc 1 0 0 0 0))
      (let
        [start : i64
          (if (= k 3)
            1
            0)]
        (when (= k 3) (mir_obj.mir-fn-builder-begin-block! (&mut b)))
        (push-ins!
          (&mut b)
          op
          (if (= k 4)
            2
            1)
          0
          src
          0
          0)
        (push-ins! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0)
        (mir_leaf.compact-block-xmm! (&mut b) start start 0 false (&mut ends)))
      (test.assert-i64-eq
        (count-ops (& b) op)
        (if (< k 2)
          1
          2)
        (str_cat.str-cat "case " (string.int->string k))))))

;; Zero stores of 16 adjacent bytes become one store of %xmm4, which a call
;; clobbers and the function then reports as clobbered; fewer bytes, a gap,
;; another base or another value stay as they are.
(test
  mir-zero-pairs-are-stored-by-one-xmm-store
  (let
    ;; Width and displacement of up to three stores, the base and the value of
    ;; the second, whether a call stands ahead of the last, then the `xorps`,
    ;; `movups` and stores of a constant left.
    [rows : (Array (Array i64 12) 10)
      (array
        (array 8 0 8 8 0 0 3 0 0 1 1 0)
        (array 8 0 8 8 8 16 3 0 0 1 1 1)
        (array 8 0 4 8 4 12 3 0 0 1 1 0)
        (array 8 0 0 0 0 0 3 0 0 0 0 1)
        (array 8 0 4 8 0 0 3 0 0 0 0 2)
        (array 4 0 4 4 0 0 3 0 0 0 0 1)
        (array 8 0 8 16 0 0 3 0 0 0 0 2)
        (array 8 0 8 8 0 0 6 0 0 0 0 2)
        (array 8 0 8 8 0 0 3 1 0 0 0 2)
        (array 8 0 8 8 0 0 3 0 1 0 0 2))]
    (for [k (iterator.range 0 10)]
      (let
        [row : (Array i64 12) (array-ref rows k)]
        [b (mir_obj.mir-fn-builder-new)]
        [ends (mir_leaf.tail-ends-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (for [i (iterator.range 0 3)]
          (when
            (> (array-ref row (* 2 i)) 0)
            (when
              (and (= i 1) (= (array-ref row 8) 1))
              (push-ins! (&mut b) mir_obj.mir-op-call-sym 0 0 0 0 0))
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b)
              mir_obj.mir-op-store-i
              (array-ref row (* 2 i))
              0
              mir_leaf.no-reg
              (if (= i 1)
                (array-ref row 6)
                3)
              0
              0
              1
              (mir_obj.mir-pack-disp-imm
                (array-ref row (+ 1 (* 2 i)))
                (if (= i 1)
                  (array-ref row 7)
                  0)))))
        (push-ins! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0)
        (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut ends))
        (for [i (iterator.range 0 3)]
          (test.assert-i64-eq
            (count-ops
              (& b)
              (array-ref
                (array
                  mir_obj.mir-op-xorps-zero
                  mir_obj.mir-op-store-xmm
                  mir_obj.mir-op-store-i)
                i))
            (array-ref row (+ 9 i))
            (str_cat.str-cat "row " (string.int->string k))))
        (test.assert-i64-eq
          (shr (fx.mir-clobbers (& b) 0 b.instrs.len) 16)
          (* 16 (array-ref row 9))
          "only a function that zeroes %xmm4 clobbers it")))
    ;; Two pairs take one zeroed register, unless a call stands between them.
    (for [call? (array false true)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        [ends (mir_leaf.tail-ends-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (for [i (iterator.range 0 4)]
          (when
            (and call? (= i 2))
            (push-ins! (&mut b) mir_obj.mir-op-call-sym 0 0 0 0 0))
          (mir_obj.mir-fn-builder-push-instr!
            (&mut b)
            mir_obj.mir-op-store-i
            8
            0
            mir_leaf.no-reg
            3
            0
            0
            1
            (mir_obj.mir-pack-disp-imm (+ (* 8 i) (* 16 (/ i 2))) 0)))
        (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut ends))
        (test.assert-i64-eq
          (count-ops (& b) mir_obj.mir-op-store-xmm)
          2
          "two pairs")
        (test.assert-i64-eq
          (count-ops (& b) mir_obj.mir-op-xorps-zero)
          (if call?
            2
            1)
          "a call ends the zero")))))

;; `name`'s first compare with memory as `w << 40 | imm << 8 | cc`, the
;; condition being the one the next instruction reads; -1 without one.
(define (mem-cmp [u : (& mir_obj.MirObjectUnit)] [name : (& str)]) : i64
  (for [fu (& u.fn-units)]
    (when
      (string.contains (& fu.symbol) name)
      (for [i (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
        (let
          [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
          [w : i64 (cast ins.width : i64)]
          (when
            (= (cast ins.op : i64) mir_obj.mir-op-cmp-mi)
            (return
              (bit-or
                (shl w 40)
                (bit-or
                  (shl (mir_obj.mir-unpack-imm ins.imm w) 8)
                  (cast (array-ref u.fn-instrs.slots (+ i 1)).cc : i64)))))))))
  -1)

(test
  mir-plans-index-load-casts-and-select-before-reloads
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [pi
      (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
        st
        (ast.ast-node-pool-reader-type-segment-bases)
        (& (ir.compiler-ir-global-seq-empty))
        (& (ir.compiler-ir-function-seq-empty))
        (& (ir.compiler-ir-extern-seq-empty))
        (profile_state.compiler-profile-state-new))]
    [blocks
      (irt.blocks
        "entry:
  %3 = add %1, 7 : i64
  %4 = gep %0, %3 : u8
  %5 = load %4 : u8
  %6 = cast %5 : u8 to i64
  %7 = cast %2 : u64 to i64
  %8 = lt %6, 12 : i64
  %9 = select %8, 42, %7 lanes 0 : i64
  return %9
symbol:
  %10 = gep &@field_data, 1 : i64
  %11 = load %10 : i64
  %12 = eq %11, 0 : i64
  %13 = select %12, 42, %2 lanes 0 : i64
  return %13")]
    [ctx (division-ctx 0 0)]
    [b (mir_obj.mir-fn-builder-new)]
    [g (mir_leaf.scalar-group 0)]
    [regs (__tl_make-array i64 14)]
    [slots (__tl_make-array i64 14)]
    [uses (__tl_make-array i64 14)]
    (for [i (iterator.range 0 14)]
      (set! (array-ref uses i) 1)
      (set! (array-ref regs i) abi.compiler-reg-id-rdi))
    (set! (array-ref regs 0) mir_leaf.reg-spill)
    (set! (array-ref regs 1) mir_leaf.reg-spill)
    (set! (array-ref regs 2) abi.compiler-reg-id-rax)
    (set! (array-ref regs 7) abi.compiler-reg-id-rax)
    (set! (array-ref regs 9) mir_leaf.reg-spill)
    (set! (array-ref regs 13) mir_leaf.reg-spill)
    (set! (array-ref slots 13) 48)
    (set! (array-ref slots 0) 24)
    (set! (array-ref slots 1) 32)
    (set! (array-ref slots 9) 40)
    (set! ctx.regs regs)
    (set! ctx.uses uses)
    (set! ctx.slots slots)
    (set! ctx.tys (__tl_make-array i64 14))
    (set! ctx.daddr (__tl_make-array mir_leaf.MirAddr 14))
    (match (& blocks)
      [(Array seq)
        (let
          [ins (mir_leaf.blk-instrs seq 0)]
          [live (__tl_make-array i64 ins.len)]
          [busy (mir_leaf.Busy (__tl_make-array (__tl_dyn-array i64) 2) 0)]
          (test.assert-true
            (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi ins 0)
            "both address reloads and the select fit one group")
          (test.assert-i64-eq
            g.end
            7
            "the flags reach past both casts to the select")
          (test.assert-i64-eq
            g.scratch
            2
            "the select needs a result and a constant register")
          (test.assert-i64-eq g.addr.disp 7 "the index add is the displacement")
          (test.assert-i64-eq g.pre 24 "base reload slot")
          (test.assert-i64-eq g.ipre 32 "index reload slot")
          (set! (array-ref live 6) (bit-or 1 (shl 2 16)))
          (set! (array-ref live 7) 4)
          (set! (array-ref busy.regs 0) live)
          (let
            [ou : i64 ctx.used]
            [os1 : i64 ctx.s1]
            [os2 : i64 ctx.s2]
            (test.assert-true
              (mir_leaf.reserve-scalar! (&mut g) (& ctx) pi seq (& busy) 0 true)
              "reserve the exact group")
            (test.assert-i64-eq
              ctx.used
              ou
              "reserve-scalar! leaves ctx.used unchanged")
            (test.assert-i64-eq
              ctx.s1
              os1
              "reserve-scalar! leaves ctx.s1 unchanged")
            (test.assert-i64-eq
              ctx.s2
              os2
              "reserve-scalar! leaves ctx.s2 unchanged")
            (test.assert-i64-eq
              g.s1
              abi.compiler-reg-id-rdx
              "planned s1 recorded on ScalarGroup"))
          (test.assert-i64-eq
            g.addr.base
            abi.compiler-reg-id-rdi
            "base uses the folded load home")
          (test.assert-i64-eq
            g.addr.idx
            abi.compiler-reg-id-rdx
            "index avoids the select's live and fixed registers, ignoring the return")
          (let
            [symbols (mir_leaf.blk-instrs seq 1)]
            [all-busy (__tl_make-array i64 symbols.len)]
            (test.assert-true
              (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi symbols 0)
              "select from a RIP-relative compare")
            (test.assert-i64-eq g.addr.base mir_obj.mir-rip-reg "symbolic base")
            (test.assert-i64-eq g.addr.disp 8 "no symbol index allocated")
            (set! (array-ref all-busy 3) 0xffff)
            (set! (array-ref busy.regs 1) all-busy)
            (test.assert-true
              (not
                (mir_leaf.reserve-scalar!
                  (&mut g)
                  (& ctx)
                  pi
                  seq
                  (& busy)
                  1
                  true))
              "reject the spilled select before committing a symbol or reload")
            (test.assert-true
              (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi ins 0)
              "reuse the record after failed reservation")
            (test.assert-i64-eq g.scratch 2 "discard the rejected request")
            (test.assert-i64-eq g.end 7 "replace the aborted span"))
          (test.assert-i64-eq b.instrs.len 0 "planning emits no reloads")
          (test.assert-i64-eq b.syms.len 0 "planning interns no symbols"))])))

(test
  mir-mask-and-not-width-and-order
  (cbi.compiler-builtin-initialize-for-parse!)
  (for [i (iterator.range 0 4)]
    (let
      [tail (str_cat.str-cat " lanes " (string.int->string (shl 8 i)) "\n")]
      [row (array-ref (array vf.kandnb vf.kandnw vf.kandnd vf.kandnq) i)]
      (for [args (array "%2, %3" "%3, %2")]
        (let
          [text
            (str_cat.str-cat
              "function @both(n=%0:i64) -> bool vars 6 {\nentry:\n"
              "  %1 = tail_mask 0, 3"
              (& tail)
              "  %2 = tail_mask 0, %0"
              (& tail)
              "  %3 = mask_not %1"
              (& tail)
              "  %4 = mask_and "
              args
              (& tail)
              "  %5 = mask_reduce_any %4"
              (& tail)
              "  return %5\n}")]
          (for [target
            (array
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))]
            (let
              [u (ir-mode-unit (& text) target 2 true false (Avx512))]
              [src : i64 -1]
              [count : i64 0]
              (test.assert-i64-eq u.fn-fallbacks.len 0 "typed mask lowering")
              (for [j (iterator.range 0 u.fn-instrs.len)]
                (let
                  [ins (& (array-ref u.fn-instrs.slots j))]
                  (when
                    (and
                      (= (cast ins.op : i64) mir_obj.mir-op-fp)
                      (= (cast ins.cc : i64) mir_obj.mir-fp-vec))
                    (let
                      [k (mir_obj.mir-vec-row ins)]
                      (test.assert-false
                        (or
                          (= k vf.kandq)
                          (and (>= k vf.knotb) (<= k vf.knotw)))
                        "no separate inversion or and")
                      (when
                        (and (< src 0) (or (= k vf.kmovw-gk) (= k vf.kmovq-gk)))
                        (set! src (cast ins.dst : i64)))
                      (when
                        (= k row)
                        (test.assert-i64-eq
                          (cast ins.src1 : i64)
                          src
                          "complement the first tail mask")
                        (+= count 1))))))
              (test.assert-i64-eq count 1 "one width-matched kandn"))))))))

(test
  mir-mask-and-not-preflight
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [pi
      (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
        (be_state.compiler-backend-state-new
          (ci.intern-compat-state-capture-active))
        (ast.ast-node-pool-reader-type-segment-bases)
        (& (ir.compiler-ir-global-seq-empty))
        (& (ir.compiler-ir-function-seq-empty))
        (& (ir.compiler-ir-extern-seq-empty))
        (profile_state.compiler-profile-state-new))]
    [ctx (division-ctx 0 0)]
    [g (mir_leaf.scalar-group 7)]
    [b (mir_obj.mir-fn-builder-new)]
    [pair (irt.instrs "%2 = mask_not %0 lanes 8\n%3 = mask_and %1, %2 lanes 8")]
    [t (mir_leaf.mask-ty 8 64)]
    (set! ctx.regs (__tl_make-array i64 4))
    (set! ctx.tys (__tl_make-array i64 4))
    (set! ctx.uses (__tl_make-array i64 4))
    (for [i (iterator.range 0 4)]
      (set! (array-ref ctx.tys i) t)
      (set! (array-ref ctx.regs i) (+ 49 i)))
    (set! (array-ref ctx.uses 2) 1)
    (for [op
      (array
        "mask_or %2, %1 lanes 8"
        "mask_and %2, %1 lanes 16"
        "mask_and %2, %2 lanes 8"
        "mask_and %0, %1 lanes 8")]
      (let
        [ins
          (irt.instrs
            (str_cat.str-cat "%2 = mask_not %0 lanes 8\n%3 = " (& op)))]
        (test.assert-false
          (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi (& ins) 0)
          op)))
    (for [i (iterator.range 0 4)]
      (set! (array-ref ctx.regs i) mir_leaf.reg-spill)
      (test.assert-false
        (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi (& pair) 0)
        "a spilled mask needs standalone lowering")
      (set! (array-ref ctx.regs i) (+ 49 i))
      (set! (array-ref ctx.tys i) (mir_leaf.mask-ty 8 32))
      (test.assert-false
        (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi (& pair) 0)
        "every home must hold an opmask")
      (set! (array-ref ctx.tys i) t))
    (set! (array-ref ctx.uses 2) 2)
    (test.assert-false
      (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi (& pair) 0)
      "another user needs the inversion")
    (set! (array-ref ctx.uses 2) 1)
    (set! (array-ref ctx.regs 2) 50)
    (test.assert-false
      (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi (& pair) 0)
      "the inversion overwrites the other input")
    (set! (array-ref ctx.regs 2) 49)
    (set! g.addr (mir_leaf.rsp-addr 16))
    (set! g.pre 24)
    (set! g.scratch 1)
    (for [dst (iterator.range 49 51)]
      (set! (array-ref ctx.regs 3) dst)
      (test.assert-true
        (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi (& pair) 0)
        "the result may reuse either input")
      (test.assert-i64-eq g.end 2 "consume the pair")
      (test.assert-false g.addr.ok "no stale address")
      (test.assert-i64-eq g.pre mir_leaf.no-slot "no stale reload")
      (test.assert-i64-eq g.scratch 0 "registers only")
      (match (& g.op)
        [(MaskAndNot _ kd a other)
          (test.assert-i64-eq kd (- dst 48) "in-place result")
          (test.assert-i64-eq a 1 "complemented input")
          (test.assert-i64-eq other 2 "unmodified input")]
        [_ (io.panic "expected kandn")]))
    (test.assert-i64-eq b.instrs.len 0 "planning emitted nothing")))

(test
  mir-vector-plan-preflights-both-addresses
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [blocks
      (irt.blocks
        "entry:
  %3 = vector_load &@data_a, 2 lanes 4 : i64
  %4 = vector_load %0, %1 lanes 4 : i64
  %5 = vector_add %4, %3 lanes 4 : i64
  %6 = vector_add %2, %5 lanes 4 : i64
  %7 = vector_load &@data_b, %1 lanes 4 : i64
  %8 = vector_add %7, %6 lanes 4 : i64
  return")]
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [pi
      (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
        st
        (ast.ast-node-pool-reader-type-segment-bases)
        (& (ir.compiler-ir-global-seq-empty))
        (& (ir.compiler-ir-function-seq-empty))
        (& (ir.compiler-ir-extern-seq-empty))
        (profile_state.compiler-profile-state-new))]
    [ctx (division-ctx 0 0)]
    [b (mir_obj.mir-fn-builder-new)]
    [g (mir_leaf.scalar-group 0)]
    [tramps (phi_tramps.new)]
    [busy (mir_leaf.Busy (__tl_make-array (__tl_dyn-array i64) 1) 0)]
    (set! ctx.regs (__tl_make-array i64 9))
    (set! ctx.slots (__tl_make-array i64 9))
    (set! ctx.uses (__tl_make-array i64 9))
    (set! ctx.tys (__tl_make-array i64 9))
    (set! ctx.daddr (__tl_make-array mir_leaf.MirAddr 9))
    (set! ctx.s1 -1)
    (set! ctx.s2 -1)
    (set! ctx.emerg-off 64)
    (for [i (iterator.range 0 9)]
      (set! (array-ref ctx.uses i) 1)
      (set!
        (array-ref ctx.regs i)
        (if (< i 2)
          mir_leaf.reg-spill
          (+ 32 i)))
      (set! (array-ref ctx.slots i) (+ 16 (* i 8)))
      (set! (array-ref ctx.tys i) (bit-or mir_leaf.ty-vi mir_leaf.ty-vy)))
    (match (& blocks)
      [(Array seq)
        (let
          [ins (mir_leaf.blk-instrs seq 0)]
          (set! (array-ref busy.regs 0) (__tl_make-array i64 ins.len))
          (set! (array-ref (array-ref busy.regs 0) 3) 0xfffe)
          (set! (array-ref (array-ref busy.regs 0) 6) 0xffff)
          (test.assert-true
            (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi ins 0)
            "reassociate both single-use loads")
          (test.assert-i64-eq g.end 4 "both adds belong to the group")
          (test.assert-i64-eq
            g.scratch
            2
            "the second address needs two reloads")
          (test.assert-i64-eq g.addr.disp 16 "symbol is still unbound")
          (test.assert-false
            (mir_leaf.reserve-scalar! (&mut g) (& ctx) pi seq (& busy) 0 true)
            "the last add leaves only one free register")
          (test.assert-false
            (mir_leaf.reserve-scalar!
              (&mut g)
              (& ctx)
              pi
              seq
              (& (mir_leaf.busy-none))
              0
              false)
            "the group cannot borrow live registers")
          (set! (array-ref ctx.regs 0) mir_leaf.reg-remat-load)
          (test.assert-false
            (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi ins 0)
            "a materialized second base requires standalone lowering")
          (set! (array-ref ctx.regs 0) mir_leaf.reg-spill)
          (test.assert-true
            (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi ins 4)
            "a global with a spilled index needs a base register")
          (test.assert-i64-eq g.end 6 "load and commuted add only")
          (test.assert-i64-eq g.scratch 2 "one global address and one index")
          (test.assert-true
            (mir_leaf.reserve-scalar! (&mut g) (& ctx) pi seq (& busy) 0 true)
            "ignore the busy instruction after the group")
          (test.assert-i64-eq ctx.s1 -1 "no first scratch leaked")
          (test.assert-i64-eq ctx.s2 -1 "no second scratch leaked")
          (test.assert-i64-eq ctx.used 0 "the caller still owns its homes")
          (set! (array-ref ctx.regs 8) mir_leaf.reg-spill)
          (test.assert-false
            (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi ins 4)
            "a spilled result needs the standalone store")
          (set! (array-ref ctx.regs 8) mir_leaf.reg-dead)
          (test.assert-true
            (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi ins 4)
            "drop the dead pair")
          (test.assert-false g.addr.ok "no stale address")
          (mir_leaf.emit-scalar!
            (&mut b)
            (& ctx)
            pi
            seq
            (&mut tramps)
            0
            0
            (& g))
          (test.assert-i64-eq
            b.instrs.len
            0
            "no stale reload or speculative code")
          (test.assert-i64-eq b.syms.len 0 "no speculative symbols")
          (set! (array-ref (array-ref busy.regs 0) 3) 0xfffc)
          (test.assert-true
            (and
              (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi ins 0)
              (mir_leaf.reserve-scalar! (&mut g) (& ctx) pi seq (& busy) 0 true))
            "two free registers suffice")
          (mir_leaf.emit-scalar!
            (&mut b)
            (& ctx)
            pi
            seq
            (&mut tramps)
            0
            0
            (& g))
          (test.assert-i64-eq b.syms.len 1 "bind the first symbol once")
          (test.assert-i64-eq
            b.instrs.len
            4
            "two memory adds around two reloads")
          (let
            [a (& (array-ref b.instrs.slots 0))]
            [z (& (array-ref b.instrs.slots 3))]
            (test.assert-i64-eq
              (cast a.src1 : i64)
              mir_obj.mir-rip-reg
              "first base")
            (test.assert-i64-eq
              (mir_obj.mir-vec-operand a 1 3)
              2
              "start with the accumulator")
            (test.assert-i64-eq
              (mir_obj.mir-vec-operand z 1 3)
              6
              "continue with the first sum")
            (test.assert-i64-eq
              (cast z.src1 : i64)
              g.s1
              "reload the second base")
            (test.assert-i64-eq
              (cast z.src2 : i64)
              g.s2
              "reload the second index")))])))

(test
  mir-vector-plan-constant-addresses
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [blocks
      (irt.blocks
        "entry:
  %1 = vector_load 4294967328, -4 lanes 4 : i64
  %2 = vector_load -4611686018427387936, 4 lanes 4 : i64
  %3 = vector_add %1, %2 lanes 4 : i64
  %4 = vector_add %0, %3 lanes 4 : i64
  %5 = vector_load 0, 268435456 lanes 4 : i64
  %6 = vector_add %4, %5 lanes 4 : i64
  return")]
    [pi
      (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
        (be_state.compiler-backend-state-new
          (ci.intern-compat-state-capture-active))
        (ast.ast-node-pool-reader-type-segment-bases)
        (& (ir.compiler-ir-global-seq-empty))
        (& (ir.compiler-ir-function-seq-empty))
        (& (ir.compiler-ir-extern-seq-empty))
        (profile_state.compiler-profile-state-new))]
    [ctx (division-ctx 0 0)]
    [g (mir_leaf.scalar-group 0)]
    [tramps (phi_tramps.new)]
    [busy (mir_leaf.busy-none)]
    (set! ctx.regs (__tl_make-array i64 7))
    (set! ctx.uses (__tl_make-array i64 7))
    (set! ctx.tys (__tl_make-array i64 7))
    (set! ctx.s2 -1)
    (for [i (iterator.range 0 7)]
      (set! (array-ref ctx.uses i) 1)
      (set! (array-ref ctx.regs i) (+ 38 i))
      (set! (array-ref ctx.tys i) (bit-or mir_leaf.ty-vi mir_leaf.ty-vy)))
    (match (& blocks)
      [(Array seq)
        (let
          [ins (mir_leaf.blk-instrs seq 0)]
          (for [start (iterator.range 0 2)]
            (let
              [b (mir_obj.mir-fn-builder-new)]
              [count : i64 (- 2 start)]
              (set! ctx.s1 -1)
              (test.assert-true
                (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi ins start)
                "match constant vector addresses")
              (test.assert-i64-eq g.scratch 1 "reuse one address register")
              (test.assert-false
                (mir_leaf.reserve-scalar!
                  (&mut g)
                  (& ctx)
                  pi
                  seq
                  (& busy)
                  0
                  false)
                "no free register for the address")
              (test.assert-i64-eq
                b.instrs.len
                0
                "no speculative materialization")
              (set! ctx.s1 mir_leaf.r-r9)
              (test.assert-true
                (mir_leaf.reserve-scalar!
                  (&mut g)
                  (& ctx)
                  pi
                  seq
                  (& busy)
                  0
                  false)
                "one register suffices")
              (mir_leaf.emit-scalar!
                (&mut b)
                (& ctx)
                pi
                seq
                (&mut tramps)
                0
                0
                (& g))
              (test.assert-i64-eq b.syms.len 0 "constants are not symbols")
              (test.assert-i64-eq b.instrs.len (* 2 count) "one move per add")
              (for [i (iterator.range 0 count)]
                (let
                  [mov (& (array-ref b.instrs.slots (* 2 i)))]
                  [add (& (array-ref b.instrs.slots (+ (* 2 i) 1)))]
                  (test.assert-i64-eq
                    (cast mov.op : i64)
                    mir_obj.mir-op-mov-ri
                    "literal")
                  (test.assert-i64-eq
                    (cast mov.dst : i64)
                    ctx.s1
                    "reserved scratch")
                  (test.assert-i64-eq
                    mov.imm
                    (if (= (+ start i) 0)
                      4294967296
                      mir_leaf.addr-slot-base)
                    "the full address includes the scaled displacement")
                  (test.assert-i64-eq
                    (mir_obj.mir-vec-row add)
                    vf.vpaddq
                    "folded add")
                  (test.assert-i64-eq
                    (cast add.src1 : i64)
                    ctx.s1
                    "address base")
                  (test.assert-i64-eq add.imm 0 "no remaining displacement")))
              (test.assert-false
                (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi ins 4)
                "an oversized displacement stays standalone"))))])))

(test
  mir-vector-plan-emits-memory-operands
  (cbi.compiler-builtin-initialize-for-parse!)
  (for [lanes (array (cast 2 : i64) 4 8)]
    (let
      [tail (str_cat.str-cat " lanes " (string.int->string lanes) " : i64\n")]
      [text
        (str_cat.str-cat
          "function @adds(p=%0:u64, out=%1:u64) -> unit vars 9 {\nentry:\n"
          "  %2 = splat 3"
          (& tail)
          "  %3 = vector_load %0, 1"
          (& tail)
          "  %4 = vector_add %2, %3"
          (& tail)
          "  %5 = vector_load %0, 2"
          (& tail)
          "  %6 = vector_load %0, 3"
          (& tail)
          "  %7 = vector_add %5, %6"
          (& tail)
          "  %8 = vector_add %7, %4"
          (& tail)
          "  vector_store %1, 0, %8"
          (& tail)
          "  return\n}\nfunction @roots(p=%0:u64, out=%1:u64) -> unit vars 4 {\nentry:\n"
          "  %2 = vector_load %0, 0 lanes "
          (string.int->string lanes)
          " : f64\n"
          "  %3 = vector_sqrt %2 lanes "
          (string.int->string lanes)
          " : f64\n"
          "  vector_store %1, 0, %3 lanes "
          (string.int->string lanes)
          " : f64\n  return\n}")]
      (for [target
        (array
          (be_state.CompilerBackendTarget.Linux)
          (be_state.CompilerBackendTarget.Windows))]
        (for [level (iterator.range 0 4)]
          (let
            [u (ir-unit (& text) target level true)]
            [adds : i64 0]
            [roots : i64 0]
            [loads : i64 0]
            (for [i (iterator.range 0 u.fn-instrs.len)]
              (let
                [ins (& (array-ref u.fn-instrs.slots i))]
                [cc (cast ins.cc : i64)]
                (when
                  (= (cast ins.op : i64) mir_obj.mir-op-fp)
                  (cond
                    [(and
                        (= lanes 2)
                        (= cc mir_obj.mir-fp-load)
                        (= (cast ins.flags : i64) mir_obj.mir-fp-vec-flag))
                      (+= loads 1)]
                    [(and
                        (= cc mir_obj.mir-fp-vec-mem)
                        (=
                          (mir_obj.mir-vec-row ins)
                          (if (= lanes 4)
                            vf.vsqrtpd
                            vf.vsqrtpd-z)))
                      (+= roots 1)]
                    [(and
                      (= cc mir_obj.mir-fp-vec-mem)
                      (=
                        (mir_obj.mir-vec-row ins)
                        (if (= lanes 4)
                          vf.vpaddq
                          vf.vpaddq-z)))
                      (+= adds 1)
                      (test.assert-i64-eq
                        ins.imm
                        (* 8 adds)
                        "each folded address appears once, in order")]
                    [else unit]))))
            (test.assert-i64-eq
              adds
              (if (= lanes 2)
                0
                3)
              "wide adds fold one load then two")
            (test.assert-i64-eq
              roots
              (if (= lanes 2)
                0
                1)
              "wide sqrt folds its load")
            (test.assert-i64-eq
              loads
              (if (= lanes 2)
                4
                0)
              "SSE2 keeps its unaligned loads")))))))

(test
  mir-reserve-scalar-scopes-borrowed-scratch
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [pi
      (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
        st
        (ast.ast-node-pool-reader-type-segment-bases)
        (& (ir.compiler-ir-global-seq-empty))
        (& (ir.compiler-ir-function-seq-empty))
        (& (ir.compiler-ir-extern-seq-empty))
        (profile_state.compiler-profile-state-new))]
    [blocks
      (irt.blocks
        "one:
  %2 = addr_of %0 storage 1 : i64
  store_ptr %2, 4294967299 : i64
  return %0
two:
  %3 = gep %0, 1 : i64
  store_ptr %3, 4294967299 : i64
  return %0
mixed:
  %4 = gep %0, %1 : i64
  store_ptr %4, 4294967299 : i64
  return %0")]
    [b (mir_obj.mir-fn-builder-new)]
    [g (mir_leaf.scalar-group 0)]
    (match (& blocks)
      [(Array seq)
        (for [local? (array false true)]
          (let
            [ctx (division-ctx 0 0)]
            [regs (__tl_make-array i64 6)]
            [slots (__tl_make-array i64 6)]
            [uses (__tl_make-array i64 6)]
            [busy (mir_leaf.Busy (__tl_make-array (__tl_dyn-array i64) 3) 0)]
            (for [i (iterator.range 0 6)]
              (set! (array-ref uses i) 1)
              (set! (array-ref regs i) mir_leaf.reg-spill)
              (set! (array-ref slots i) (* (+ i 1) 8)))
            (set! ctx.regs regs)
            (set! ctx.regs1 (__tl_make-array i64 6))
            (set! ctx.uses uses)
            (set! ctx.slots slots)
            (set! ctx.tys (__tl_make-array i64 6))
            (set! ctx.daddr (__tl_make-array mir_leaf.MirAddr 6))
            (set! ctx.emerg-off 16)
            (set! ctx.s1 -1)
            (set! ctx.s2 -1)
            (set! ctx.used 0x555)
            (for [bi (iterator.range 0 3)]
              (let
                [ins (mir_leaf.blk-instrs seq bi)]
                [live (__tl_make-array i64 ins.len)]
                (for [k (iterator.range 0 ins.len)]
                  (set! (array-ref live k) 0xffff))
                (set! (array-ref busy.regs bi) live)))
            ;; 1 borrowed register (AddrOf + StorePtr wide imm).
            (let
              [ins (mir_leaf.blk-instrs seq 0)]
              (test.assert-true
                (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi ins 0)
                "match 1-scratch store group")
              (test.assert-i64-eq g.scratch 1 "wide store needs 1 scratch")
              (test.assert-true
                (mir_leaf.reserve-scalar!
                  (&mut g)
                  (& ctx)
                  pi
                  seq
                  (& busy)
                  0
                  local?)
                "borrow 1 register for store group")
              (test.assert-true (>= g.s1 0) "planned s1 allocated")
              (test.assert-i64-eq g.s2 -1 "planned s2 unused")
              (test.assert-i64-eq g.save (shl 1 g.s1) "save mask records s1")
              (test.assert-i64-eq
                ctx.s1
                -1
                "ctx.s1 unchanged after 1-reg borrow")
              (test.assert-i64-eq
                ctx.s2
                -1
                "ctx.s2 unchanged after 1-reg borrow")
              (test.assert-i64-eq
                ctx.used
                0x555
                "ctx.used unchanged after 1-reg borrow"))
            ;; 2 borrowed registers (Gep with spilled base + StorePtr wide imm).
            (let
              [ins (mir_leaf.blk-instrs seq 1)]
              (test.assert-true
                (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi ins 0)
                "match 2-scratch gep+store group")
              (test.assert-i64-eq
                g.scratch
                2
                "spilled base + wide store needs 2 scratches")
              (test.assert-true
                (mir_leaf.reserve-scalar!
                  (&mut g)
                  (& ctx)
                  pi
                  seq
                  (& busy)
                  1
                  local?)
                "borrow 2 registers for gep+store group")
              (test.assert-true (>= g.s1 0) "planned s1 allocated for 2-borrow")
              (test.assert-true (>= g.s2 0) "planned s2 allocated for 2-borrow")
              (test.assert-true (!= g.s1 g.s2) "two borrowed regs are distinct")
              (test.assert-i64-eq
                g.addr.base
                g.s1
                "reloaded base binds planned s1")
              (test.assert-i64-eq
                g.save
                (bit-or (shl 1 g.s1) (shl 1 g.s2))
                "save mask records both borrowed regs")
              (test.assert-i64-eq
                ctx.s1
                -1
                "ctx.s1 unchanged after 2-reg borrow")
              (test.assert-i64-eq
                ctx.s2
                -1
                "ctx.s2 unchanged after 2-reg borrow")
              (test.assert-i64-eq
                ctx.used
                0x555
                "ctx.used unchanged after 2-reg borrow"))
            ;; 1 free + 1 borrowed register (Gep with reg base, spilled idx + wide store).
            (set! (array-ref ctx.regs 0) abi.compiler-reg-id-rdi)
            (set! (array-ref ctx.regs 1) mir_leaf.reg-spill)
            (set! ctx.s1 abi.compiler-reg-id-rcx)
            (set! ctx.s2 -1)
            (let
              [ins (mir_leaf.blk-instrs seq 2)]
              [live (__tl_make-array i64 ins.len)]
              (for [k (iterator.range 0 ins.len)]
                (set!
                  (array-ref live k)
                  (bit-and 0xffff (bit-not (shl 1 abi.compiler-reg-id-rcx)))))
              (set! (array-ref busy.regs 2) live)
              (test.assert-true
                (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi ins 0)
                "match mixed 1-free 1-borrowed gep+store group")
              (test.assert-i64-eq
                g.scratch
                2
                "spilled idx + wide store needs 2 scratches")
              (test.assert-true
                (mir_leaf.reserve-scalar!
                  (&mut g)
                  (& ctx)
                  pi
                  seq
                  (& busy)
                  2
                  local?)
                "keep free s1 and borrow s2")
              (test.assert-i64-eq
                g.s1
                abi.compiler-reg-id-rcx
                "free s1 preserved")
              (test.assert-true
                (and (>= g.s2 0) (!= g.s2 abi.compiler-reg-id-rcx))
                "borrowed s2 distinct from free s1")
              (test.assert-i64-eq
                g.addr.idx
                abi.compiler-reg-id-rcx
                "idx uses free s1")
              (test.assert-i64-eq g.save (shl 1 g.s2) "only borrowed s2 saved")
              (test.assert-i64-eq
                ctx.s1
                abi.compiler-reg-id-rcx
                "ctx.s1 unchanged after mixed borrow")
              (test.assert-i64-eq
                ctx.s2
                -1
                "ctx.s2 unchanged after mixed borrow")
              (test.assert-i64-eq
                ctx.used
                0x555
                "ctx.used unchanged after mixed borrow"))))])))

(define (wide-borrow-ir [n : i64] [two-borrows? : bool] [vector? : bool]) : String
  (let
    [tb : text_buf.TextBuf (text_buf.empty)]
    [mvars : i64 (- (* 2 n) 1)]
    [slot-id : i64 (+ n 1)]
    [p0-id : i64 (+ n 2)]
    [p1-id : i64 (+ n 3)]
    [ld-id : i64 (+ n 4)]
    [mul-id : i64 (+ n 5)]
    [call-id : i64 (+ n 6)]
    [sum-id : i64 (+ n 7)]
    [g-id : i64 (+ n 8)]
    [bptr-id : i64 (+ n 9)]
    [pcell-id : i64 (+ n 10)]
    [cp0-id : i64 (+ n 11)]
    [cp1-id : i64 (+ n 12)]
    [wvars : i64
      (if vector?
        96
        (+ n 13))]
    ;; Helper `many` summing `n` i64 parameters (64 keeps per-ins liveness, 65 disables it).
    (text_buf.append! tb "function @many(")
    (for [i (iterator.range 0 n)]
      (when (> i 0) (text_buf.append! tb ", "))
      (text_buf.append! tb "a")
      (text_buf.append-int! tb (+ i 1))
      (text_buf.append! tb "=%")
      (text_buf.append-int! tb i)
      (text_buf.append! tb ":i64"))
    (text_buf.append! tb ") -> i64 vars ")
    (text_buf.append-int! tb mvars)
    (text_buf.append! tb " {\nentry:\n")
    (for [i (iterator.range 1 n)]
      (let
        [dst : i64 (+ n (- i 1))]
        [prev : i64
          (if (= i 1)
            0
            (- dst 1))]
        (text_buf.append! tb "  %")
        (text_buf.append-int! tb dst)
        (text_buf.append! tb " = add %")
        (text_buf.append-int! tb prev)
        (text_buf.append! tb ", %")
        (text_buf.append-int! tb i)
        (text_buf.append! tb " : i64\n")))
    (text_buf.append! tb "  return %")
    (text_buf.append-int! tb (- mvars 1))
    (text_buf.append! tb "\n}\n\nfunction @wide(x=%0:i64")
    (when vector? (text_buf.append! tb ", p=%90:u64, i=%91:i64"))
    (text_buf.append! tb ") -> i64 vars ")
    (text_buf.append-int! tb wvars)
    (text_buf.append! tb " {\nentry:\n")
    (for [i (iterator.range 1 (+ n 1))]
      (text_buf.append! tb "  %")
      (text_buf.append-int! tb i)
      (text_buf.append! tb " = mul %0, ")
      (text_buf.append-int! tb (+ 50 i))
      (text_buf.append! tb " : i64\n"))
    (if two-borrows?
      (begin
        ;; Materialize a spilled pointer in a local slot and gep it with wide store (2 borrows).
        (text_buf.append! tb "  %")
        (text_buf.append-int! tb p0-id)
        (text_buf.append! tb " = addr_of %")
        (text_buf.append-int! tb slot-id)
        (text_buf.append! tb " storage 1 : i64\n  %")
        (text_buf.append-int! tb cp0-id)
        (text_buf.append! tb " = addr_of %")
        (text_buf.append-int! tb pcell-id)
        (text_buf.append! tb " storage 1 : i64\n  store_ptr %")
        (text_buf.append-int! tb cp0-id)
        (text_buf.append! tb ", %")
        (text_buf.append-int! tb p0-id)
        (text_buf.append! tb " : ptr\n  %")
        (text_buf.append-int! tb cp1-id)
        (text_buf.append! tb " = addr_of %")
        (text_buf.append-int! tb pcell-id)
        (text_buf.append! tb " storage 1 : i64\n  %")
        (text_buf.append-int! tb bptr-id)
        (text_buf.append! tb " = load %")
        (text_buf.append-int! tb cp1-id)
        (text_buf.append! tb " : ptr\n  %")
        (text_buf.append-int! tb g-id)
        (text_buf.append! tb " = gep %")
        (text_buf.append-int! tb bptr-id)
        (text_buf.append! tb ", 0 : i64\n  store_ptr %")
        (text_buf.append-int! tb g-id)
        (text_buf.append! tb ", 4294967299 : i64\n  %")
        (text_buf.append-int! tb ld-id)
        (text_buf.append! tb " = load %")
        (text_buf.append-int! tb bptr-id)
        (text_buf.append! tb " : i64\n"))
      (begin
        ;; Exact addr_of + wide store_ptr (1 borrow) followed by addr_of + load.
        (text_buf.append! tb "  %")
        (text_buf.append-int! tb p0-id)
        (text_buf.append! tb " = addr_of %")
        (text_buf.append-int! tb slot-id)
        (text_buf.append! tb " storage 1 : i64\n  store_ptr %")
        (text_buf.append-int! tb p0-id)
        (text_buf.append! tb ", 4294967299 : i64\n  %")
        (text_buf.append-int! tb p1-id)
        (text_buf.append! tb " = addr_of %")
        (text_buf.append-int! tb slot-id)
        (text_buf.append! tb " storage 1 : i64\n  %")
        (text_buf.append-int! tb ld-id)
        (text_buf.append! tb " = load %")
        (text_buf.append-int! tb p1-id)
        (text_buf.append! tb " : i64\n")))
    (when
      vector?
      (text_buf.append!
        tb
        "  %92 = splat 7 lanes 4 : i64\n  %93 = vector_load %90, ")
      (text_buf.append!
        tb
        (if two-borrows?
          "%91"
          "0"))
      (text_buf.append!
        tb
        " lanes 4 : i64
  %94 = vector_add %93, %92 lanes 4 : i64
  %95 = vector_reduce_sum %94 lanes 4 : i64
"))
    (text_buf.append! tb "  %")
    (text_buf.append-int! tb mul-id)
    (text_buf.append! tb " = mul %")
    (text_buf.append-int! tb ld-id)
    (text_buf.append!
      tb
      (if vector?
        ", %95 : i64\n  %"
        ", 73 : i64\n  %"))
    (text_buf.append-int! tb call-id)
    (text_buf.append! tb " = call many(")
    (for [i (iterator.range 1 (+ n 1))]
      (when (> i 1) (text_buf.append! tb ", "))
      (text_buf.append! tb "%")
      (text_buf.append-int! tb i))
    (text_buf.append! tb ") : i64\n  %")
    (text_buf.append-int! tb sum-id)
    (text_buf.append! tb " = add %")
    (text_buf.append-int! tb call-id)
    (text_buf.append! tb ", %")
    (text_buf.append-int! tb mul-id)
    (text_buf.append! tb " : i64\n  return %")
    (text_buf.append-int! tb sum-id)
    (text_buf.append! tb "\n}\n")
    (text_buf.render tb)))

(test
  mir-borrowed-store-scratch-preserves-live-regs-at-64-and-65-operands
  (cbi.compiler-builtin-initialize-for-parse!)
  (for [n (array (cast 64 : i64) (cast 65 : i64))]
    (let
      [expected
        (if (= n 64)
          "313532618107"
          "313532618222")]
      [driver
        (str_cat.str-cat
          "entry:
  %0 = call wide(1) : i64
  %1 = eq %0, "
          expected
          " : i64
  %2 = select %1, 42, 1 lanes 0 : i64
  return %2")]
      (for [two-borrows? (array false true)]
        (let
          [text (wide-borrow-ir n two-borrows? false)]
          (for [target
            (array
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))]
            (let
              [u (ir-unit (& text) target 2 true)]
              (test.assert-true
                (> (unit-fn-op-count (& u) "wide" mir_obj.mir-op-store-r) 0)
                "wide lowers cleanly with borrowed scratch on Linux and Windows")))
          (when
            (cfg linux true false)
            (test.assert-string-eq
              (ir-build-run (& text) (string.copy (& driver)))
              "42|"
              "live registers and rax survive borrowed scratch at 64 and 65 operands")))))))

(test
  mir-vector-plan-standalone-borrows-under-pressure
  (cbi.compiler-builtin-initialize-for-parse!)
  (for [n (array (cast 64 : i64) (cast 65 : i64))]
    (for [two? (array false true)]
      (let
        [text (wide-borrow-ir n two? true)]
        [expected
          (+
            (/ (* n (+ 101 n)) 2)
            (*
              4294967299
              (if two?
                48
                36)))]
        [driver
          (str_cat.str-cat
            "entry:
  %1 = addr_of %0 storage 8 : (Array i64 8)
  %2 = splat 2 lanes 4 : i64
  %3 = splat 5 lanes 4 : i64
  vector_store %1, 0, %2 lanes 4 : i64
  vector_store %1, 4, %3 lanes 4 : i64
  %4 = call wide(1, %1, 4) : i64
  %5 = eq %4, "
            (string.int->string expected)
            " : i64
  %6 = select %5, 42, 1 lanes 0 : i64
  return %6")]
        (for [target
          (array
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendTarget.Windows))]
          (let
            [u (ir-unit (& text) target 2 true)]
            [restores : i64 0]
            (for [i (iterator.range 0 u.fn-instrs.len)]
              (let
                [ld (& (array-ref u.fn-instrs.slots i))]
                (when
                  (and
                    (= (cast ld.op : i64) mir_obj.mir-op-fp)
                    (= (cast ld.cc : i64) mir_obj.mir-fp-vec-mem)
                    (= (mir_obj.mir-vec-row ld) vf.vmovdqu-load))
                  (for [j
                    (iterator.range
                      1
                      (if two?
                        3
                        2))]
                    (let
                      [r (& (array-ref u.fn-instrs.slots (+ i j)))]
                      (when
                        (and
                          (= (cast r.op : i64) mir_obj.mir-op-load)
                          (= (cast r.src1 : i64) mir_leaf.r-rsp)
                          (=
                            r.dst
                            (if (and two? (= j 1))
                              ld.src2
                              ld.src1)))
                        (+= restores 1)))))))
            (test.assert-i64-eq
              restores
              (if two?
                2
                1)
              "the load restores its borrowed address registers")))
        (when
          (and (cfg linux true false) (cpu.runs-avx2?))
          (test.assert-string-eq
            (ir-build-run (& text) (& driver))
            "42|"
            "the vector sum and every live operand survive borrowing"))))))

(test
  mir-scratch-span-phi-copies-and-cycles
  (let
    [pm (mir_leaf.par-new 8)]
    (mir_leaf.par-add-loc! (&mut pm) 3 0 1 0)
    (mir_leaf.par-add-loc! (&mut pm) 2 0 0 0)
    (mir_leaf.par-add-loc! (&mut pm) 0 1 0 0)
    (test.assert-i64-eq
      (mir_leaf.phi-loc-scratch (& pm))
      0
      "slot widths alias and the two register files are distinct")
    (mir_leaf.par-add-loc! (&mut pm) 0 0 0 1)
    (test.assert-i64-eq
      (mir_leaf.phi-loc-scratch (& pm))
      1
      "two readers of a register in a swap need one scratch")
    (mir_leaf.par-add-loc! (&mut pm) 1 8 3 16)
    (mir_leaf.par-add-loc! (&mut pm) 1 16 0 2)
    (mir_leaf.par-add-loc! (&mut pm) 0 2 3 16)
    (test.assert-i64-eq
      (mir_leaf.phi-loc-scratch (& pm))
      1
      "a slot copy leading into a cycle finishes before the cycle"))
  (let
    [n : i64 2048]
    [pm (mir_leaf.par-new (+ n 1))]
    (for [i (iterator.range 0 n)]
      (mir_leaf.par-add-loc! (&mut pm) 1 (* i 8) 3 (* (+ i 1) 8)))
    (test.assert-i64-eq
      (mir_leaf.phi-loc-scratch (& pm))
      1
      "an acyclic chain reuses the same scratch")
    (mir_leaf.par-add-loc! (&mut pm) 1 (* n 8) 3 0)
    (test.assert-i64-eq
      (mir_leaf.phi-loc-scratch (& pm))
      2
      "closing the slot cycle needs a second scratch for copies")))

(test
  mir-scratch-span-keeps-both-sums-of-a-shift
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @shift_sums(x=%0:i64) -> i64 vars 20 {
entry:
  %1 = mul %0, 51 : i64
  %2 = mul %0, 52 : i64
  %3 = mul %0, 53 : i64
  %4 = mul %0, 54 : i64
  %5 = mul %0, 55 : i64
  %6 = mul %0, 56 : i64
  %7 = shl %0, 1 : i64
  %8 = add %7, 11 : i64
  %9 = add %7, 23 : i64
  %10 = addr_of %9 storage 1 : i64
  %11 = load %10 : i64
  %12 = add %8, %11 : i64
  %13 = add %12, %0 : i64
  %14 = add %13, %1 : i64
  %15 = add %14, %2 : i64
  %16 = add %15, %3 : i64
  %17 = add %16, %4 : i64
  %18 = add %17, %5 : i64
  %19 = add %18, %6 : i64
  return %19
}"]
    (when
      (cfg linux true false)
      (test.assert-string-eq
        (ir-build-run
          (& text)
          "entry:
  %0 = call shift_sums(0) : i64
  return %0")
        "34|"
        "the spilled second sum preserves the first sum"))
    (test.assert-i64-eq
      (run-unit-windows
        "shift_sums"
        (ir-unit (& text) (be_state.CompilerBackendTarget.Windows) 2 true)
        ".text
.globl _tl_start
_tl_start:
    subq $40, %rsp
    xorl %ecx, %ecx
    call _tl_shift_sums
    addq $40, %rsp
    ret
")
      (if (cfg windows true false)
        34
        42)
      "the first sum also survives the spill on Windows")))

(test
  mir-scratch-span-float-branch-reuses-the-loop-phi-swap
  (cbi.compiler-builtin-initialize-for-parse!)
  (for [eq? (array true false)]
    (let
      [text
        (str_cat.str-cat
          "function @swap_loop(a=%0:f64, b=%1:f64, x=%2:i64) -> i64 vars 19 {
entry:
  %3 = mul %2, 51 : i64
  %4 = mul %2, 52 : i64
  %5 = mul %2, 53 : i64
  %6 = mul %2, 54 : i64
  jump loop
loop:
  %7 = phi [11, entry], [%8, loop] : i64
  %8 = phi [23, entry], [%7, loop] : i64
  %9 = phi [%0, entry], [%1, loop] : f64
  %10 = "
          (if eq?
            "eq"
            "ne")
          " %9, %1 : f64
  %11 = not %10 : bool
  branch %11, "
          (if eq?
            "loop, exit"
            "exit, loop")
          "
exit:
  %12 = phi [5, loop] : i64
  %13 = add %7, %12 : i64
  %14 = add %13, %2 : i64
  %15 = add %14, %3 : i64
  %16 = add %15, %4 : i64
  %17 = add %16, %5 : i64
  %18 = add %17, %6 : i64
  return %18
}")]
      (for [target
        (array
          (be_state.CompilerBackendTarget.Linux)
          (be_state.CompilerBackendTarget.Windows))]
        (let
          [u (ir-unit (& text) target 2 true)]
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "swap_loop" mir_obj.mir-op-mov-rr)
            3
            "only the loop head needs a scratch register for the swap")))
      (when
        (cfg linux true false)
        (test.assert-string-eq
          (ir-build-run
            (& text)
            "entry:
  %0 = call swap_loop(float-bits:9221120237041090560, float-bits:0, 0) : i64
  %1 = call swap_loop(float-bits:0, float-bits:0, 0) : i64
  %2 = sub %0, %1 : i64
  return %2")
          "12|"
          "only unordered input takes the swap before exiting")))))

(test
  mir-float-negated-equality-keeps-unordered-branch-and-phi
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @different(a=%0:f64, b=%1:f64) -> i64 vars 6 cold {
entry:
  %2 = eq %0, %1 : f64
  %3 = not %2 : bool
  branch %3, join, equal
equal:
  %4 = mov 3 : i64
  jump join
join:
  %5 = phi [7, entry], [%4, equal] : i64
  return %5
}"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (for [lvl (array (cast 0 : i64) (cast 2 : i64))]
        (let
          [u (ir-debug-unit (& text) target lvl true (= lvl 0))]
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "different" mir_obj.mir-op-setcc)
            0
            "the parity and equality flags feed the branch directly"))))
    (when
      (cfg linux true false)
      (let
        [out
          (ir-build-run
            (& text)
            "entry:
  %0 = call different(float-bits:9221120237041090560, float-bits:0) : i64
  %1 = call different(float-bits:0, float-bits:0) : i64
  %2 = mul %0, 10 : i64
  %3 = add %2, %1 : i64
  return %3")]
        (test.assert-string-eq
          out
          "73|"
          "unordered takes the negated edge and equal falls through")))))

;; A narrow load widened only to be compared with a constant is compared in
;; memory when the constant is the widening of its own low bytes: zero
;; extension compares unsigned, sign extension keeps the compare's own order.
;; A compare that does not read the widened value leaves it alone.
(test
  mir-narrow-loads-compare-in-memory
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @sel symbol \"sel\" : (-> i64 bool i64) abi typelisp
function @nc_zx_lt(p=%0:(Ptr u8)) -> bool vars 4 cold {
entry:
  %1 = load %0 : u8
  %2 = cast %1 : u8 to i64
  %3 = lt %2, 200 : i64
  return %3
}
function @nc_sx_gt(p=%0:(Ptr i8)) -> bool vars 4 cold {
entry:
  %1 = load %0 : i8
  %2 = cast %1 : i8 to i32
  %3 = gt -1, %2 : i32
  return %3
}
function @nc_sx_below(p=%0:(Ptr i16)) -> bool vars 4 cold {
entry:
  %1 = load %0 : i16
  %2 = cast %1 : i16 to u64
  %3 = lt %2, -32768 : u64
  return %3
}
function @nc_zx_wide(p=%0:(Ptr u8)) -> bool vars 4 cold {
entry:
  %1 = load %0 : u8
  %2 = cast %1 : u8 to i64
  %3 = lt %2, 256 : i64
  return %3
}
function @nc_sx_wide(p=%0:(Ptr i32)) -> bool vars 4 cold {
entry:
  %1 = load %0 : i32
  %2 = cast %1 : i32 to i64
  %3 = ge %2, 2147483648 : i64
  return %3
}
function @nc_twice(p=%0:(Ptr u16)) -> i64 vars 4 cold {
entry:
  %1 = load %0 : u16
  %2 = cast %1 : u16 to i64
  %3 = ne %2, 9 : i64
  branch %3, other, nine
other:
  return %2
nine:
  return 0
}
function @nc_flag(p=%0:(Ptr bool)) -> i64 vars 2 cold {
entry:
  %1 = load %0 : bool
  branch %1, yes, no
yes:
  return 3
no:
  return 4
}
function @nc_other_br(p=%0:(Ptr u8), z=%1:i64) -> i64 vars 5 cold {
entry:
  %2 = load %0 : u8
  %3 = cast %2 : u8 to i64
  %4 = lt 5, %1 : i64
  branch %4, one, two
one:
  return %3
two:
  return 1
}
function @nc_other_arg(p=%0:(Ptr u8), z=%1:i64) -> i64 vars 6 cold {
entry:
  %2 = load %0 : u8
  %3 = cast %2 : u8 to i64
  %4 = lt 5, %1 : i64
  %5 = call sel(%3, %4) : i64
  return %5
}"]
    (for [lvl (iterator.range 1 3)]
      (let
        [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) lvl true)]
        (test.assert-i64-eq
          (mem-cmp (& u) "nc_zx_lt")
          (bit-or (shl 1 40) (bit-or (shl 200 8) 2))
          "zero extension compares below")
        (test.assert-i64-eq
          (mem-cmp (& u) "nc_sx_gt")
          (bit-or (shl 1 40) (bit-or (shl 255 8) 12))
          "-1 > x is a signed x < -1")
        (test.assert-i64-eq
          (mem-cmp (& u) "nc_sx_below")
          (bit-or (shl 2 40) (bit-or (shl 32768 8) 2))
          "sign extension keeps the unsigned order")
        (test.assert-i64-eq
          (shr (mem-cmp (& u) "nc_flag") 8)
          (shl 1 32)
          "a flag is tested in memory")
        (for [k
          (array
            "nc_zx_wide"
            "nc_sx_wide"
            "nc_twice"
            "nc_other_br"
            "nc_other_arg")]
          (test.assert-i64-eq (mem-cmp (& u) k) -1 k))))))

;; Under a register plan a two-word parameter only read by word arrives as two
;; scalars, so only the word live across the call takes a callee-saved
;; register; one also used whole stays a group.
(test
  mir-word-read-pairs-split-at-entry
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @next symbol \"next\" : (-> i64 i64) abi typelisp
extern @take symbol \"take\" : (-> String i64) abi typelisp
function @ew_len(s=%0:String, k=%1:i64) -> i64 vars 5 cold {
entry:
  %2 = word %0, 1 : i64
  %3 = call next(%1) : i64
  %4 = add %3, %2 : i64
  return %4
}
function @ew_whole(s=%0:String, k=%1:i64) -> i64 vars 6 cold {
entry:
  %2 = word %0, 1 : i64
  %3 = call next(%1) : i64
  %4 = call take(%0) : i64
  %5 = add %3, %2 : i64
  return %5
}"]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "ew_len" mir_obj.mir-op-push-r)
      1
      "only the length is saved")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "ew_whole" mir_obj.mir-op-push-r)
      2
      "a string used whole keeps both words")))

;; At -O2 and -Os a warm function that calls uses MIR as at -O1, with or
;; without a loop, which may be a block that branches to itself.
(test
  mir-warm-functions-use-framed-mir
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @g symbol \"g\" : (-> i64 i64) abi c
function @straight(x=%0 : i64) -> i64 vars 2 {
entry:
  %1 = call g(%0) : i64
  return %1
}
function @joined(x=%0 : i64) -> i64 vars 5 {
entry:
  %1 = eq %0, 0 : i64
  branch %1, left, right
left:
  %2 = call g(1) : i64
  jump join
right:
  %3 = call g(%0) : i64
  jump join
join:
  %4 = phi [%2, left], [%3, right] : i64
  return %4
}
function @looped(x=%0 : i64) -> i64 vars 4 {
entry:
  jump head
head:
  %1 = phi [%0, entry], [%2, body] : i64
  %3 = eq %1, 0 : i64
  branch %3, out, body
body:
  %2 = call g(%1) : i64
  jump head
out:
  return %1
}
function @selfish(x=%0 : i64) -> i64 vars 4 {
entry:
  jump head
head:
  %1 = phi [%0, entry], [%2, head] : i64
  %2 = call g(%1) : i64
  %3 = eq %2, 0 : i64
  branch %3, out, head
out:
  return %2
}
function @switched(x=%0 : i64) -> i64 vars 3 {
entry:
  switch %0 base 0 [0:one, 1:two] default other : i64
one:
  %1 = call g(1) : i64
  return %1
two:
  %2 = call g(%0) : i64
  return %2
other:
  return 0
}
function @swcase(x=%0 : i64) -> i64 vars 3 {
entry:
  jump head
head:
  %1 = phi [%0, entry], [%2, head] : i64
  %2 = call g(%1) : i64
  switch %2 base 0 [0:out, 1:head] default out : i64
out:
  return %2
}
function @swdefault(x=%0 : i64) -> i64 vars 3 {
entry:
  jump head
head:
  %1 = phi [%0, entry], [%2, head] : i64
  %2 = call g(%1) : i64
  switch %2 base 0 [0:out] default head : i64
out:
  return %2
}"]
    [src
      "(define (warm_pick [k : i64] [n : i64]) : i64
  (match k [1 5] [2 (* n 7)] [3 (+ 1 (warm_pick (- n 1) k))] [4 (bit-xor n 13)] [5 17] [6 (* n n)] [_ 1]))
(define (cold_pick [k : i64] [n : i64]) (:cold) : i64
  (match k [1 5] [2 (* n 7)] [3 (+ 1 (cold_pick (- n 1) k))] [4 (bit-xor n 13)] [5 17] [6 (* n n)] [_ 1]))
(define (main) : i64 (bit-and (+ (warm_pick 3 5) (cold_pick 3 6)) 127))
"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [o2 (ir-exec-unit (& text) target 2)]
        [o1 (ir-exec-unit (& text) target 1)]
        [sw (src-unit (& src) target 2)]
        [sw-os (src-unit (& src) target 3)]
        (test.assert-true
          (>= (unit-fn-frame (& sw) "warm_pick") 0)
          "a warm switch uses MIR")
        (test.assert-true
          (>= (unit-fn-frame (& sw-os) "warm_pick") 0)
          "-Os routes a warm switch through framed MIR")
        (test.assert-true
          (>= (unit-fn-frame (& sw) "cold_pick") 0)
          "a cold switch uses MIR")
        (for [name
          (array
            "straight"
            "joined"
            "switched"
            "looped"
            "selfish"
            "swcase"
            "swdefault")]
          (test.assert-true (>= (unit-fn-frame (& o2) name) 0) "-O2 uses MIR"))
        (for [name (array "looped" "selfish" "swcase" "swdefault")]
          (test.assert-true (>= (unit-fn-frame (& o1) name) 0) "-O1 uses MIR"))))))

;; `guarded` returns 0 without its frame. The block that goes on to the
;; framed code is laid out just before it, after the frameless return, so the
;; entry branch takes the `jcc` straight there and nothing jumps.
(test
  mir-frameless-block-falls-into-the-prologue
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @see symbol \"see\" : (-> i64 i64) abi c
function @guarded(a=%0:i64, b=%1:i64) -> i64 vars 5 {
entry:
  %2 = eq %0, %1 : i64
  branch %2, then, other
then:
  jump work
work:
  %3 = call see(%0) : i64
  %4 = add %3, %1 : i64
  return %4
other:
  return 0
}"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (ir-unit (& text) target 2 true)]
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "guarded" mir_obj.mir-op-jmp)
          0
          "no jmp")))))

;; A pair that a function makes only to return takes no register of its own.
(test
  mir-returned-pack-is-built-in-the-return-registers
  (let
    [src
      "(defstruct Pair (a i64) (b i64))
(define seen : i64 0)
(define (note [k : i64]) (:cold) : i64 (set! seen (+ (* seen 3) k)) seen)
(define (swapped [x : i64] [y : i64]) (:cold) : Pair (Pair y x))
(define (noted [x : i64] [y : i64]) (:cold) : Pair
  (let [k : i64 (note x)] (Pair (+ y k) 7)))
(define (main) : i64
  (let [p : Pair (swapped 3 5)] [q : Pair (noted p.a p.b)]
    (bit-and (+ (* 10 p.a) (+ p.b (* 3 (+ q.a q.b)))) 127)))
"]
    (for [lvl (iterator.range 1 3)]
      (let
        [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) lvl)]
        (test.assert-i64-eq
          (unit-fn-width-count (& u) "swapped" mir_obj.mir-op-mov-rr 8)
          2
          "each word moves once")))
    (assert-exit-code (& src) "98|")))

;; A compare whose only use is the next instruction's Select keeps its flags:
;; each condition lowers to one direct `cmovcc`, and a zero arm moves instead
;; of xor-zeroing the flags away.
(test
  mir-compare-flags-follow-into-select
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @cs_lt_s(a=%0:i64, b=%1:i64, x=%2:i64, y=%3:i64) -> i64 vars 6 cold {
entry:
  %4 = lt %0, %1 : i64
  %5 = select %4, %2, %3 lanes 0 : i64
  return %5
}
function @cs_lt_u(a=%0:u64, b=%1:u64, x=%2:u64, y=%3:u64) -> u64 vars 6 cold {
entry:
  %4 = lt %0, %1 : u64
  %5 = select %4, %2, %3 lanes 0 : u64
  return %5
}
function @cs_eq(a=%0:i64, b=%1:i64, x=%2:i64, y=%3:i64) -> i64 vars 6 cold {
entry:
  %4 = eq %0, %1 : i64
  %5 = select %4, %2, %3 lanes 0 : i64
  return %5
}
function @cs_ne(a=%0:i64, b=%1:i64, x=%2:i64, y=%3:i64) -> i64 vars 6 cold {
entry:
  %4 = ne %0, %1 : i64
  %5 = select %4, %2, %3 lanes 0 : i64
  return %5
}
function @cs_zero(a=%0:i64, b=%1:i64, x=%2:i64) -> i64 vars 5 cold {
entry:
  %3 = lt %0, %1 : i64
  %4 = select %3, 0, %2 lanes 0 : i64
  return %4
}"]
    [names : (Array String 5)
      (array "cs_lt_s" "cs_lt_u" "cs_eq" "cs_ne" "cs_zero")]
    [ccs : (Array i64 5) (array 12 2 4 5 12)]
    (for [lvl (iterator.range 1 3)]
      (let
        [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) lvl true)]
        (for [k (iterator.range 0 5)]
          (let
            [name : String (string.copy (& (array-ref names k)))]
            [cc : i64 (array-ref ccs k)]
            (test.assert-i64-eq
              (unit-fn-op-count (& u) (& name) mir_obj.mir-op-setcc)
              0
              (str_cat.str-cat "no materialized bool: " (string.copy (& name))))
            (test.assert-i64-eq
              (unit-fn-cmov-cc (& u) (& name))
              cc
              (str_cat.str-cat
                "the compare's own condition: "
                (string.copy (& name))))))
        (test.assert-i64-eq
          (unit-fn-zero-mov-ok (& u) "cs_zero")
          0
          "the zero arm keeps the compare flags")))))

(test
  mir-compare-select-signed-unsigned-eq-run
  (let
    [src
      "(define (pick_lt [a : i64] [b : i64] [x : i64] [y : i64]) (:cold) : i64
  (let [r : i64 (if (< a b) x y)] r))
(define (pick_ult [a : u64] [b : u64] [x : u64] [y : u64]) (:cold) : u64
  (let [r : u64 (if (< a b) x y)] r))
(define (pick_eq [a : i64] [b : i64] [x : i64] [y : i64]) (:cold) : i64
  (let [r : i64 (if (= a b) x y)] r))
(define (main) : i64
  (let [s : i64 0]
    (set! s (+ s (pick_lt -1 0 10 20)))
    (set! s (+ s (pick_lt 5 2 10 20)))
    (set! s (+ s (cast (pick_ult (cast -1 : u64) (cast 0 : u64) (cast 30 : u64) (cast 40 : u64)) : i64)))
    (set! s (+ s (cast (pick_ult 3 9 (cast 30 : u64) (cast 40 : u64)) : i64)))
    (set! s (+ s (pick_eq 7 7 50 60)))
    (set! s (+ s (pick_eq 7 8 50 60)))
    (% s 251)))
"]
    (assert-exit-code (& src) "210|")))

(test
  mir-select-direct-cmov-shares-a-compare-operand
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [pi
      (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
        st
        (ast.ast-node-pool-reader-type-segment-bases)
        (& (ir.compiler-ir-global-seq-empty))
        (& (ir.compiler-ir-function-seq-empty))
        (& (ir.compiler-ir-extern-seq-empty))
        (profile_state.compiler-profile-state-new))]
    ;; Var0 (the compare lhs) and the Select destination share %rdi.
    [ctx (division-ctx abi.compiler-reg-id-rdi abi.compiler-reg-id-rsi)]
    [b (mir_obj.mir-fn-builder-new)]
    [lt : ir.CompilerIrBinOp (ir.CompilerIrBinOp.Lt)]
    [lhs : ir.CompilerIrValue (ir.CompilerIrValue.Var 0)]
    [rhs : ir.CompilerIrValue (ir.CompilerIrValue.Var 1)]
    [zero : ir.CompilerIrValue (ir.CompilerIrValue.I64 0)]
    [cc : i64
      (mir_leaf.emit-cmp! (&mut b) (& ctx) pi (& lt) (& lhs) (& rhs) 24)]
    [arms
      (mir_leaf.select-arms (& ctx) abi.compiler-reg-id-rdi (& rhs) (& zero))]
    (test.assert-i64-eq cc 12 "signed lt uses cc 12")
    (test.assert-true
      (mir_leaf.emit-select-arms!
        (&mut b)
        (& ctx)
        pi
        abi.compiler-reg-id-rdi
        ctx.s1
        24
        (& rhs)
        (& arms)
        cc)
      "the select emits off the compare flags")
    (test.assert-i64-eq b.instrs.len 3 "compare, zero arm, cmov only")
    (let
      [i0 : mir_obj.MirInstr (array-ref b.instrs.slots 0)]
      [i1 : mir_obj.MirInstr (array-ref b.instrs.slots 1)]
      [i2 : mir_obj.MirInstr (array-ref b.instrs.slots 2)]
      (test.assert-i64-eq
        (cast i0.op : i64)
        mir_obj.mir-op-cmp-rr
        "the compare reads %rdi before anything writes its shared home")
      (test.assert-i64-eq
        (cast i1.op : i64)
        mir_obj.mir-op-mov-ri
        "the zero arm is a move")
      (test.assert-i64-eq i1.imm 0 "zero arm")
      (test.assert-true
        (!= (cast i1.flags : i64) 0)
        "the zero move keeps the compare flags, not xor")
      (test.assert-i64-eq
        (cast i1.dst : i64)
        abi.compiler-reg-id-rdi
        "the shared destination")
      (test.assert-i64-eq
        (cast i2.op : i64)
        mir_obj.mir-op-cmovcc
        "direct cmov")
      (test.assert-i64-eq (cast i2.cc : i64) 12 "the compare's condition")
      (test.assert-i64-eq
        (cast i2.dst : i64)
        abi.compiler-reg-id-rdi
        "shared home")
      (test.assert-i64-eq
        (cast i2.src1 : i64)
        abi.compiler-reg-id-rsi
        "true arm"))))

;; A select whose destination holds the true arm moves the false arm in on
;; the inverse condition: no scratch round trip.
(test
  mir-select-into-the-true-arm-moves-the-false-arm
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [pi
      (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
        st
        (ast.ast-node-pool-reader-type-segment-bases)
        (& (ir.compiler-ir-global-seq-empty))
        (& (ir.compiler-ir-function-seq-empty))
        (& (ir.compiler-ir-extern-seq-empty))
        (profile_state.compiler-profile-state-new))]
    [ctx (division-ctx abi.compiler-reg-id-rdi abi.compiler-reg-id-rsi)]
    [b (mir_obj.mir-fn-builder-new)]
    [lt : ir.CompilerIrBinOp (ir.CompilerIrBinOp.Lt)]
    [lhs : ir.CompilerIrValue (ir.CompilerIrValue.Var 0)]
    [rhs : ir.CompilerIrValue (ir.CompilerIrValue.Var 1)]
    [cc : i64
      (mir_leaf.emit-cmp! (&mut b) (& ctx) pi (& lt) (& lhs) (& rhs) 24)]
    [arms
      (mir_leaf.select-arms (& ctx) abi.compiler-reg-id-rdi (& lhs) (& rhs))]
    (test.assert-true
      (mir_leaf.emit-select-arms!
        (&mut b)
        (& ctx)
        pi
        abi.compiler-reg-id-rdi
        ctx.s1
        24
        (& lhs)
        (& arms)
        cc)
      "the select emits off the compare flags")
    (test.assert-i64-eq b.instrs.len 2 "compare and cmov only")
    (let
      [i1 : mir_obj.MirInstr (array-ref b.instrs.slots 1)]
      (test.assert-i64-eq (cast i1.op : i64) mir_obj.mir-op-cmovcc "cmov")
      (test.assert-i64-eq (cast i1.cc : i64) 13 "the inverse condition")
      (test.assert-i64-eq
        (cast i1.dst : i64)
        abi.compiler-reg-id-rdi
        "into the true arm")
      (test.assert-i64-eq
        (cast i1.src1 : i64)
        abi.compiler-reg-id-rsi
        "the false arm"))))

;; The packed clobber summary of @probe, the only function of `text`.
(define (probe-clobber [text : (& str)]) : i64
  (let
    [target (be_state.CompilerBackendTarget.Linux)]
    [prog (irt.program (string.copy text))]
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [bases (ast.ast-node-pool-reader-type-segment-bases)]
    [scratch (arena.make)]
    [out : i64 -1]
    (mir_obj.mir-data-sink-attach! st target)
    (be_state.compiler-backend-state-set-opt-level! st 2)
    (be_state.compiler-backend-state-set-emission-target-policy!
      st
      (be_state.compiler-backend-target-policy-new target))
    (match (ir.compiler-ir-clone-program-shell
      (ast.ast-node-pool-reader-context-current)
      (& prog))
      [(Program _ fns exts _)
        (let
          [func
            (ir.clone-compiler-ir-function
              (ir.compiler-ir-function-seq-borrow (& fns) 0))]
          [plan
            (match (test_support.compiler-backend-runtime-plan-with-backend-state
              st
              prog)
              [(Ok p) p]
              [(Err _) (io.panic "probe plan")])]
          [pi
            (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
              st
              bases
              (& (ir.compiler-ir-global-seq-empty))
              (& fns)
              (& exts)
              (profile_state.compiler-profile-state-new))]
          [idx
            (be_state.compiler-backend-source-span-index-build-with-backend-state
              st
              (& (ir.compiler-source-spans-empty)))]
          [wave : mir_leaf.MirO2Wave
            (mir_leaf.MirO2Wave 0 0 0 (__tl_make-array mir_leaf.O2Plan 0))]
          [efns : ir.CompilerIrFunctionSeq
            (ir.CompilerIrFunctionSeq
              (__tl_make-array ir.CompilerIrFunction 0)
              0)]
          [eord : (__tl_dyn-array i64) (__tl_make-array i64 0)]
          (match (mir_leaf.mir-try-emit-leaf-function-for-mode!
            (&mut wave)
            (& efns)
            (& eord)
            0
            0
            bases
            target
            false
            false
            false
            plan
            pi
            (& func)
            (& (ir.compiler-ir-global-seq-empty))
            true
            false
            (arena.raw-handle scratch)
            0
            -1
            (& (ir.compiler-source-spans-empty))
            (& idx))
            [(Some c) (set! out c)]
            [(None) unit]))])
    (arena.destroy-safe! scratch)
    out))

;; Callers see nothing of what a runtime abort writes, as it never returns. An
;; unknown callee that returns may write every caller-saved register.
(test
  mir-abort-call-clobbers-nothing-for-callers
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [head
      "extern @die symbol \"tl_oob_abort\" : (-> unit) abi c
function @probe(x=%0:i64) -> i64 vars 3 {
entry:
  %1 = lt %0, 8 : i64
  branch %1, good, bad
bad:
  "]
    [tail "
good:
  return %0
}"]
    [aborts
      (probe-clobber
        (&
          (string.concat3-borrowed
            head
            "%2 = call die() : unit
  return 0"
            tail)))]
    [calls
      (probe-clobber
        (&
          (string.concat3-borrowed
            head
            "%2 = call other() : unit
  return 0"
            tail)))]
    (test.assert-true (>= aborts 0) "the abort path uses MIR")
    (test.assert-i64-eq (shr aborts 16) 0 "no %xmm register is written")
    (test.assert-i64-eq (shr calls 32) 1 "an unknown callee may write any")))

;; One abort stub block: copy `src` to %rsi, then call `sym`, with a row at
;; source column `loc` when `loc >= 0` (else `ud2`), and an optional --debug
;; line row at its start; returns the block `share-abort-stub!` picks.
(define (abort-stub-block!
  [b : (&mut mir_obj.MirFnBuilder)]
  [seen : (&mut lmap.Map)]
  [src : i64]
  [sym : (& str)]
  [loc : i64]
  [line? : bool]) : i64
  (let
    [row : i64 b.rows.len]
    (mir_obj.mir-fn-builder-begin-block! b)
    (when line? (mir_obj.mir-fn-builder-note-loc! b (+ 70 b.block-starts.len)))
    (mir_obj.mir-fn-builder-push-instr!
      b
      mir_obj.mir-op-mov-rr
      8
      0
      6
      src
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      b
      mir_obj.mir-op-call-sym
      0
      0
      0
      0
      0
      0
      0
      (mir_obj.mir-fn-builder-intern-sym! b sym))
    (if (>= loc 0)
      (mir_obj.mir-fn-builder-add-abort-row! b 1 loc "p.tl" "p.tl")
      (mir_obj.mir-fn-builder-push-instr! b mir_obj.mir-op-ud2 0 0 0 0 0 0 0 0))
    (mir_leaf.share-abort-stub! b seen (- b.block-starts.len 1) row 0)))

(test
  mir-identical-abort-stubs-share-their-block
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [seen (lmap.with-capacity 4)]
    [oob "tl_oob_abort"]
    [div "tl_div_abort"]
    [at "tl_oob_abort_at"]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    ;; Unlocated: the second oob stub shares the first; a div stub does not.
    (test.assert-i64-eq
      (abort-stub-block! (&mut b) (&mut seen) 0 oob -1 false)
      1
      "first stub")
    (test.assert-i64-eq
      (abort-stub-block! (&mut b) (&mut seen) 0 oob -1 false)
      1
      "same stub")
    (test.assert-i64-eq
      (abort-stub-block! (&mut b) (&mut seen) 0 div -1 false)
      3
      "other call")
    (test.assert-i64-eq
      (abort-stub-block! (&mut b) (&mut seen) 0 oob -1 false)
      1
      "still shared")
    (test.assert-i64-eq b.instrs.len 6 "a shared stub leaves no code")
    ;; Located: equal rows share; another row, or other staging, does not.
    (test.assert-i64-eq
      (abort-stub-block! (&mut b) (&mut seen) 0 at 5 false)
      5
      "row 5")
    (test.assert-i64-eq
      (abort-stub-block! (&mut b) (&mut seen) 0 at 5 false)
      5
      "row 5 again")
    (test.assert-i64-eq
      (abort-stub-block! (&mut b) (&mut seen) 0 at 9 false)
      7
      "row 9")
    (test.assert-i64-eq
      (abort-stub-block! (&mut b) (&mut seen) 1 at 5 false)
      8
      "other staging")
    (test.assert-i64-eq b.rows.len 3 "a shared stub leaves no row")
    ;; A stub that holds a --debug line row keeps its own code.
    (test.assert-i64-eq
      (abort-stub-block! (&mut b) (&mut seen) 0 at 9 true)
      9
      "line row")
    (test.assert-i64-eq
      (abort-stub-block! (&mut b) (&mut seen) 0 oob -1 true)
      10
      "line row")
    (test.assert-i64-eq b.rows.len 4 "rows kept")))

(define (push-dbg-nop! [b : (&mut mir_obj.MirFnBuilder)]) : unit
  (mir_obj.mir-fn-builder-push-instr! b mir_obj.mir-op-ud2 0 0 0 0 0 0 0 0))

(test
  mir-dbg-stub-loc-at-lookup
  (let
    [b (mir_obj.mir-fn-builder-new)]
    ;; Empty b.locs.
    (test.assert-i64-eq (mir_leaf.dbg-stub-loc-at (& b) 0) 0 "empty at 0")
    (test.assert-i64-eq (mir_leaf.dbg-stub-loc-at (& b) 5) 0 "empty at 5")
    ;; Only a mir-debug-loc-home marker at index 2.
    (push-dbg-nop! (&mut b))
    (push-dbg-nop! (&mut b))
    (mir_obj.mir-fn-builder-note-home! (&mut b))
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 1)
      0
      "before first home row")
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 2)
      0
      "only home row on fast path")
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 5)
      0
      "after only home row on fast path")
    ;; Duplicate instr indices at 3 ending with mir-debug-loc-home.
    (push-dbg-nop! (&mut b))
    (mir_obj.mir-fn-builder-note-loc! (&mut b) 101)
    (mir_obj.mir-fn-builder-note-loc! (&mut b) 102)
    (mir_obj.mir-fn-builder-note-home! (&mut b))
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 1)
      0
      "before first row via binary search")
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 2)
      0
      "home-only prefix via binary search")
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 3)
      102
      "fast path skips trailing home at duplicate index")
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 4)
      102
      "fast path after trailing home")
    ;; More duplicate instr indices at 5, a row + home at 8, and a row at 10.
    (push-dbg-nop! (&mut b))
    (push-dbg-nop! (&mut b))
    (mir_obj.mir-fn-builder-note-loc! (&mut b) 201)
    (mir_obj.mir-fn-builder-note-loc! (&mut b) 202)
    (mir_obj.mir-fn-builder-note-loc! (&mut b) 203)
    (push-dbg-nop! (&mut b))
    (push-dbg-nop! (&mut b))
    (push-dbg-nop! (&mut b))
    (mir_obj.mir-fn-builder-note-loc! (&mut b) 301)
    (mir_obj.mir-fn-builder-note-home! (&mut b))
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 8)
      301
      "fast path skips home at 8")
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 12)
      301
      "fast path after home at 8")
    (push-dbg-nop! (&mut b))
    (push-dbg-nop! (&mut b))
    (mir_obj.mir-fn-builder-note-loc! (&mut b) 401)
    ;; Verify before-first-row, binary search across duplicates & home, and fast path.
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 0)
      0
      "before first at 0")
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 1)
      0
      "before first at 1")
    (test.assert-i64-eq (mir_leaf.dbg-stub-loc-at (& b) 2) 0 "home only at 2")
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 3)
      102
      "binary search duplicate + home at 3")
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 4)
      102
      "binary search between 3 and 5")
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 5)
      203
      "binary search last of triple duplicate at 5")
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 7)
      203
      "binary search between 5 and 8")
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 8)
      301
      "binary search skips home at 8")
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 9)
      301
      "binary search after home at 8")
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 10)
      401
      "fast path exact at 10")
    (test.assert-i64-eq
      (mir_leaf.dbg-stub-loc-at (& b) 99)
      401
      "fast path past last row")))

(define (debug-abort-stub-block!
  [b : (&mut mir_obj.MirFnBuilder)]
  [seen : (&mut lmap.Map)]
  [row-loc : i64]
  [dwarf-loc : i64]) : i64
  (let
    [row : i64 b.rows.len]
    (mir_obj.mir-fn-builder-begin-block! b)
    (let
      [blk : i64 (- b.block-starts.len 1)]
      [at : i64 (array-ref b.block-starts.slots blk)]
      (mir_obj.mir-fn-builder-push-instr!
        b
        mir_obj.mir-op-mov-rr
        8
        0
        6
        0
        0
        0
        0
        0)
      (mir_obj.mir-fn-builder-push-instr!
        b
        mir_obj.mir-op-call-sym
        0
        0
        0
        0
        0
        0
        0
        (mir_obj.mir-fn-builder-intern-sym! b "tl_oob_abort_at"))
      (mir_obj.mir-fn-builder-add-abort-row! b 1 row-loc "p.tl" "p.tl")
      (let
        [shared : i64 (mir_leaf.share-abort-stub! b seen blk row dwarf-loc)]
        (when (= shared blk) (mir_leaf.dbg-note-stub! b at dwarf-loc))
        shared))))

(test
  mir-share-abort-stub-distinguishes-24bit-dwarf-locs
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [seen (lmap.with-capacity 4)]
    [row1 (be_debug.compiler-backend-abort-row-location 1048580 7)]
    [row2 (be_debug.compiler-backend-abort-row-location 1048582 7)]
    [loc1 : i64 (bit-or (shl 1 40) (bit-or (shl 1048580 16) 7))]
    [loc2 : i64 (bit-or (shl 1 40) (bit-or (shl 1048582 16) 7))]
    [loc3 : i64 (bit-or (shl 1 40) (bit-or (shl 1048584 16) 7))]
    (test.assert-i64-eq row1 row2 "20-bit runtime rows collide past 1048575")
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (test.assert-i64-eq
      (debug-abort-stub-block! (&mut b) (&mut seen) row1 loc1)
      1
      "first 24-bit DWARF loc kept")
    (test.assert-i64-eq
      (debug-abort-stub-block! (&mut b) (&mut seen) row2 loc2)
      2
      "distinct 24-bit DWARF loc does not share colliding 20-bit row")
    (test.assert-i64-eq
      (debug-abort-stub-block! (&mut b) (&mut seen) row1 loc1)
      1
      "matching 24-bit DWARF loc shares block 1")
    (test.assert-i64-eq
      (debug-abort-stub-block! (&mut b) (&mut seen) row2 loc2)
      2
      "matching 24-bit DWARF loc shares block 2")
    ;; Force a hash collision in `seen` pointing loc3's hash at block 1 to
    ;; verify the `(= loc (dbg-stub-loc-at b y))` equality check rejects it.
    (let
      [at1 : i64 (array-ref b.block-starts.slots 1)]
      [h3 : i64
        (mir_shrink.mix
          (mir_shrink.token-hash (& b.syms) (array-ref b.instrs.slots at1))
          loc3)]
      (lmap.insert-ref! (&mut seen) h3 1)
      (test.assert-i64-eq
        (debug-abort-stub-block! (&mut b) (&mut seen) row1 loc3)
        5
        "hash-colliding 24-bit DWARF loc rejected by dbg-stub-loc-at check"))
    (test.assert-i64-eq b.rows.len 3 "three distinct DWARF locs kept")))

;; #12658: the stub of a widened check reruns the checks of its record between
;; its staging and its call. One at the same position as a plain check, or with
;; another record, keeps its own code, whichever comes first.
(define (widened-stub-block!
  [b : (&mut mir_obj.MirFnBuilder)]
  [seen : (&mut lmap.Map)]
  [offset : i64]
  [target : i64]) : i64
  (let
    [row : i64 b.rows.len]
    [mov : i64 mir_obj.mir-op-mov-rr]
    (mir_obj.mir-fn-builder-begin-block! b)
    (mir_obj.mir-fn-builder-push-instr! b mov 8 0 6 0 0 0 0 0)
    (when
      (!= offset 0)
      (mir_obj.mir-fn-builder-push-instr!
        b
        mir_obj.mir-op-lea-idx
        8
        0
        6
        6
        mir_obj.mir-no-reg
        0
        0
        offset)
      (mir_obj.mir-fn-builder-push-instr!
        b
        mir_obj.mir-op-cmp-rr
        8
        0
        0
        6
        2
        0
        0
        0)
      (mir_obj.mir-fn-builder-push-instr!
        b
        mir_obj.mir-op-jcc
        0
        3
        0
        0
        0
        0
        0
        target))
    (mir_obj.mir-fn-builder-push-instr!
      b
      mir_obj.mir-op-call-sym
      0
      0
      0
      0
      0
      0
      0
      (mir_obj.mir-fn-builder-intern-sym! b "tl_oob_abort_at"))
    (mir_obj.mir-fn-builder-add-abort-row! b 1 5 "p.tl" "p.tl")
    (mir_leaf.share-abort-stub! b seen (- b.block-starts.len 1) row 0)))

(test
  mir-widened-abort-stub-shares-only-its-own-record
  (for [plain-first? (array true false)]
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [seen (lmap.with-capacity 4)]
      [first : i64
        (if plain-first?
          0
          -2)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (test.assert-i64-eq
        (widened-stub-block! (&mut b) (&mut seen) first 9)
        1
        "first stub at the position")
      (test.assert-i64-eq
        (widened-stub-block! (&mut b) (&mut seen) (- -2 first) 9)
        2
        "a plain check and a widened check never share")
      (test.assert-i64-eq
        (widened-stub-block! (&mut b) (&mut seen) -1 9)
        3
        "another distance")
      (test.assert-i64-eq
        (widened-stub-block! (&mut b) (&mut seen) -2 8)
        4
        "another earlier check")
      (test.assert-i64-eq
        (widened-stub-block! (&mut b) (&mut seen) first 9)
        1
        "the same code and record")
      (test.assert-i64-eq b.rows.len 4 "every kept stub has its row"))))

;; The entries of one check are counted alone: those of the next check follow.
(test
  mir-earlier-checks-are-counted-per-check
  (let
    [earlier : earlier_checks.Vec (earlier_checks.new)]
    (for [key (array 4 4 8)]
      (earlier_checks.push-ref!
        (&mut earlier)
        (mir_leaf.EarlierCheck (cast key : i64) -1 -1 0)))
    (for [row (array 402 801 600)]
      (let
        [key : i64 (/ (cast row : i64) 100)]
        (test.assert-i64-eq
          (mir_leaf.earlier-count
            (& earlier)
            key
            (mir_leaf.earlier-start (& earlier) key))
          (% (cast row : i64) 100)
          "entries of one key")))))

;; #12450: whatever form enters an emptied stub's block goes to the shared one,
;; a `jmp` as well as a `jcc`; the same number elsewhere is no block and stays.
(test
  mir-every-entry-of-a-shared-abort-stub-moves
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [seen (lmap.with-capacity 4)]
    [tramps (phi_tramps.new)]
    [first : i64 3]
    [oob "tl_oob_abort"]
    [ops
      (array
        mir_obj.mir-op-jcc
        mir_obj.mir-op-jmp
        mir_obj.mir-op-blk-label
        mir_obj.mir-op-jcc-local
        mir_obj.mir-op-mov-ri)]
    ;; Body blocks 0..2, all code in block 0: each form names block 2, the
    ;; kept stub 3 and the emptied stub 4.
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (for [k (iterator.range 0 5)]
      (for [t (iterator.range 2 5)]
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b)
          (array-ref ops k)
          8
          0
          0
          0
          0
          0
          0
          (if (= k 2)
            (bit-or (shl 7 20) t)
            t))))
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (for [k (iterator.range 0 2)]
      (phi_tramps.push-ref!
        (&mut tramps)
        (mir_leaf.PhiTramp
          0
          0
          (abort-stub-block! (&mut b) (&mut seen) 0 oob -1 false)
          true
          0
          0)))
    (test.assert-i64-eq
      (array-ref tramps.slots 1).mir-blk
      first
      "stub 4 shares stub 3")
    (mir_leaf.enter-shared-stubs! (&mut b) first (& tramps))
    (for [k (iterator.range 0 5)]
      (let
        [at : i64 (* k 3)]
        [high : i64
          (if (= k 2)
            (shl 7 20)
            0)]
        (test.assert-i64-eq
          (array-ref b.instrs.slots at).imm
          (+ high 2)
          "a body block stays")
        (test.assert-i64-eq
          (array-ref b.instrs.slots (+ at 1)).imm
          (+ high 3)
          "the kept stub stays")
        (test.assert-i64-eq
          (array-ref b.instrs.slots (+ at 2)).imm
          (if (< k 3)
            (+ high 3)
            4)
          "only a block operand moves to the kept stub")))
    (let
      [hit (mir_leaf.blk-targets (& b) b.block-starts.len)]
      (test.assert-true (array-ref hit 3) "the kept stub is entered")
      (test.assert-true (not (array-ref hit 4)) "the emptied block is not"))))

(define (encode-len [ins : (& mir_obj.MirInstr)]) : i64
  (let
    [code (mir_obj.mir-code-new)]
    (mir_obj.mir-encode-instr! (&mut code) ins)
    (if code.valid
      code.len
      -1)))

;; Constant `shl $1` at width 8 uses one 3-address `lea (%lr,%lr,1), %tr` when
;; `lhs` is live in a GP register `lr != tr` (other than `%rsp`, illegal as a
;; SIB index); `lr == tr`, `c == 0/2/3`, width 4, `shr`, and deferred addresses
;; keep their shift encoding. Every emitted instruction encodes validly.
(test
  mir-shift-left-one-three-address-lea-and-edge-regs
  (let
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [pi
      (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
        st
        (ast.ast-node-pool-reader-type-segment-bases)
        (& (ir.compiler-ir-global-seq-empty))
        (& (ir.compiler-ir-function-seq-empty))
        (& (ir.compiler-ir-extern-seq-empty))
        (profile_state.compiler-profile-state-new))]
    [tramps (phi_tramps.new)]
    [lhs (ir.CompilerIrValue.Var 0)]
    [ty-i64 (ast.AstType.I64)]
    [ty-u64 (ast.AstType.U64)]
    [ty-i32 (ast.AstType.I32)]
    [ty-u32 (ast.AstType.U32)]
    [op-shl64 (ir.CompilerIrBinOp.ShlI64)]
    [op-shlu64 (ir.CompilerIrBinOp.ShlU64)]
    [op-shl32 (ir.CompilerIrBinOp.ShlI32)]
    [op-shlu32 (ir.CompilerIrBinOp.ShlU32)]
    [op-shr64 (ir.CompilerIrBinOp.ShrU64)]
    [c1 (ir.CompilerIrValue.I64 1)]
    [lrs : (Array i64 4) (array 0 5 12 13)]
    [inplaces : (Array i64 2) (array 0 5)]
    ;; 3-address `shl $1` across normal, rbp/r13 (disp8=0), and r12 (REX.X/B).
    (for [lr lrs]
      (for [sgn (iterator.range 0 2)]
        (let
          [b (mir_obj.mir-fn-builder-new)]
          [ctx (division-ctx lr 3)]
          [res : i64
            (mir_leaf.emit-shift!
              (&mut b)
              (& ctx)
              pi
              (&mut tramps)
              0
              0
              (if (= sgn 0)
                (& op-shl64)
                (& op-shlu64))
              (if (= sgn 0)
                (& ty-i64)
                (& ty-u64))
              (if (= sgn 0)
                24
                40)
              3
              (& lhs)
              (& c1))]
          (test.assert-i64-eq res 3 "3-address shift returns dst")
          (test.assert-i64-eq b.instrs.len 1 "single lea emitted")
          (let
            [ins : mir_obj.MirInstr (array-ref b.instrs.slots 0)]
            (test.assert-i64-eq
              (cast ins.op : i64)
              mir_obj.mir-op-lea-idx
              "shl $1 uses lea-idx")
            (test.assert-i64-eq (cast ins.dst : i64) 3 "lea dst")
            (test.assert-i64-eq (cast ins.src1 : i64) lr "lea base")
            (test.assert-i64-eq (cast ins.src2 : i64) lr "lea index")
            (test.assert-i64-eq (cast ins.scale : i64) 0 "lea scale 1")
            (test.assert-i64-eq ins.imm 0 "lea disp 0")
            (test.assert-i64-eq
              (encode-len (& ins))
              (if (= (bit-and lr 7) 5)
                5
                4)
              "lea encodes validly at expected length")))))
    ;; `%rsp` cannot be a SIB index: must fall back to `mov; shl $1`.
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [ctx (division-ctx mir_leaf.r-rsp 0)]
      [res : i64
        (mir_leaf.emit-shift!
          (&mut b)
          (& ctx)
          pi
          (&mut tramps)
          0
          0
          (& op-shl64)
          (& ty-i64)
          24
          0
          (& lhs)
          (& c1))]
      (test.assert-i64-eq res 0 "rsp lhs still lowers")
      (test.assert-i64-eq b.instrs.len 2 "rsp lhs emits mov + shl")
      (test.assert-i64-eq
        (count-ops (& b) mir_obj.mir-op-lea-idx)
        0
        "rsp never becomes SIB index")
      (test.assert-i64-eq
        (count-ops (& b) mir_obj.mir-op-shift-imm)
        1
        "rsp falls back to shift-imm")
      (test.assert-true
        (> (encode-len (& (array-ref b.instrs.slots 0))) 0)
        "rsp mov encodes")
      (test.assert-true
        (> (encode-len (& (array-ref b.instrs.slots 1))) 0)
        "rsp shl encodes"))
    ;; In-place `lr == dr` stays 3-byte `shl $1`.
    (for [r inplaces]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        [ctx (division-ctx r r)]
        [res : i64
          (mir_leaf.emit-shift!
            (&mut b)
            (& ctx)
            pi
            (&mut tramps)
            0
            0
            (& op-shl64)
            (& ty-i64)
            24
            r
            (& lhs)
            (& c1))]
        (test.assert-i64-eq res r "in-place returns r")
        (test.assert-i64-eq b.instrs.len 1 "in-place is one instruction")
        (test.assert-i64-eq
          (cast (array-ref b.instrs.slots 0).op : i64)
          mir_obj.mir-op-shift-imm
          "in-place stays shift-imm")
        (test.assert-i64-eq
          (encode-len (& (array-ref b.instrs.slots 0)))
          3
          "in-place shl $1 is 3 bytes")))
    ;; `w == 4` (i32/u32), `c == 0/2/3`, and `shr $1` must never emit `lea`.
    (for [k (iterator.range 0 7)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        [ctx (division-ctx 7 0)]
        [cnt : i64
          (cond [(or (= k 0) (= k 1)) 0] [(= k 4) 2] [(= k 5) 3] [else 1])]
        [rhs (ir.CompilerIrValue.I64 cnt)]
        [res : i64
          (mir_leaf.emit-shift!
            (&mut b)
            (& ctx)
            pi
            (&mut tramps)
            0
            0
            (cond
              [(or (= k 1) (= k 2)) (& op-shl32)]
              [(= k 3) (& op-shlu32)]
              [(= k 6) (& op-shr64)]
              [else (& op-shl64)])
            (cond
              [(or (= k 1) (= k 2)) (& ty-i32)]
              [(= k 3) (& ty-u32)]
              [(= k 6) (& ty-u64)]
              [else (& ty-i64)])
            (cond [(or (= k 1) (= k 2)) 20] [(= k 3) 36] [(= k 6) 40] [else 24])
            0
            (& lhs)
            (& rhs))]
        (test.assert-i64-eq res 0 "non-lea shift returns dst")
        (test.assert-i64-eq
          (count-ops (& b) mir_obj.mir-op-lea-idx)
          0
          "non-eligible shift emits no lea")
        (test.assert-i64-eq
          (count-ops (& b) mir_obj.mir-op-shift-imm)
          (if (= k 0)
            0
            1)
          "non-eligible shift keeps shift-imm")))
    ;; A deferred address in `ctx.daddr` must materialize before shifting.
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [ctx (division-ctx 7 0)]
      (set!
        (array-ref ctx.daddr 0)
        (mir_leaf.MirAddr true false 7 mir_leaf.no-reg 0 16))
      (test.assert-i64-eq
        (mir_leaf.emit-shift!
          (&mut b)
          (& ctx)
          pi
          (&mut tramps)
          0
          0
          (& op-shl64)
          (& ty-i64)
          24
          0
          (& lhs)
          (& c1))
        0
        "deferred lhs shifts")
      (test.assert-i64-eq b.instrs.len 2 "deferred lhs emits lea-addr + shl")
      (test.assert-i64-eq
        (array-ref b.instrs.slots 0).imm
        16
        "deferred address displacement preserved")
      (test.assert-i64-eq
        (cast (array-ref b.instrs.slots 1).op : i64)
        mir_obj.mir-op-shift-imm
        "deferred lhs shifts materialized value"))))

;; `compact-block-xmm!` deletes redundant same-register `mov-ri` loads (preserving
;; flags), reuses another register holding a large 64-bit constant as a 3-byte
;; `movq`, propagates constants across 64-bit `mov-rr`, and invalidates across
;; labels, branches, calls, register writes, implicit mul/div/cxt clobbers,
;; 32-bit/narrow writes, stack ops, and block boundaries.
(test
  mir-compact-block-dedups-and-reuses-const-regs
  (let
    [c-big : i64 0x3333333333333333]
    [c-other : i64 0x5555555555555555]
    [c-neg : i64 (- 0 0x123456789abcdef0)]
    [c-hi32 : i64 0x100000005]
    [imms : (Array i64 7)
      (array 0 42 0xffffffff -7 (- 0 2147483648) c-big c-neg)]
    ;; Same-register dedup across all immediate encodings and non-writing ops.
    (for [k (iterator.range 0 7)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        [ends (mir_leaf.tail-ends-new)]
        [imm : i64 (array-ref imms k)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 11 0 0 imm)
        (push-ins! (&mut b) mir_obj.mir-op-alu-rr 8 0 11 0 0)
        (push-ins! (&mut b) mir_obj.mir-op-cmp-rr 8 0 0 11 0)
        (push-ins! (&mut b) mir_obj.mir-op-test-rr 8 0 11 11 0)
        (push-ins! (&mut b) mir_obj.mir-op-store-r 8 mir_leaf.no-reg 7 11 0)
        (push-ins! (&mut b) mir_obj.mir-op-xorps-zero 16 11 0 0 0)
        (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 11 0 0 imm)
        (push-ins! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0)
        (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut ends))
        (test.assert-i64-eq
          (count-ops (& b) mir_obj.mir-op-mov-ri)
          1
          "same-reg mov-ri deduped")))
    ;; Keep-flags `mov-ri` (flags=1) is deduped safely too; different imm kept.
    (for [same? (array true false)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        [ends (mir_leaf.tail-ends-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 11 0 0 c-big)
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b)
          mir_obj.mir-op-mov-ri
          8
          0
          11
          0
          0
          0
          1
          (if same?
            c-big
            c-other))
        (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut ends))
        (test.assert-i64-eq
          (count-ops (& b) mir_obj.mir-op-mov-ri)
          (if same?
            1
            2)
          "same vs different mov-ri")))
    ;; 64-bit `mov-rr` propagates known constant to the destination register.
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [ends (mir_leaf.tail-ends-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 11 0 0 c-big)
      (push-ins! (&mut b) mir_obj.mir-op-mov-rr 8 10 11 0 0)
      (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 10 0 0 c-big)
      (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut ends))
      (test.assert-i64-eq
        (count-ops (& b) mir_obj.mir-op-mov-ri)
        1
        "mov-rr 8 propagates constant"))
    ;; Invalidation matrix: reg, op, width, dst, src1, src2, imm (must keep 2).
    (let
      [rows : (Array (Array i64 7) 23)
        (array
          (array 11 mir_obj.mir-op-local 0 0 0 0 1)
          (array 11 mir_obj.mir-op-label 0 0 0 0 0)
          (array 11 mir_obj.mir-op-blk-label 0 0 0 0 0)
          (array 11 mir_obj.mir-op-jcc 0 0 0 0 1)
          (array 11 mir_obj.mir-op-jmp 0 0 0 0 1)
          (array 11 mir_obj.mir-op-jcc-local 0 0 0 0 1)
          (array 11 mir_obj.mir-op-call-sym 0 0 0 0 0)
          (array 11 mir_obj.mir-op-call-helper 0 0 0 0 0)
          (array 11 mir_obj.mir-op-alu-ri 8 11 0 0 1)
          (array 11 mir_obj.mir-op-load 8 11 7 mir_leaf.no-reg 0)
          (array 11 mir_obj.mir-op-lea-idx 8 11 7 mir_leaf.no-reg 8)
          (array 11 mir_obj.mir-op-cmovcc 8 11 7 0 0)
          (array 11 mir_obj.mir-op-inc 8 11 0 0 0)
          (array 2 mir_obj.mir-op-muldiv 8 0 7 0 0)
          (array 0 mir_obj.mir-op-muldiv 8 0 7 0 0)
          (array 2 mir_obj.mir-op-cxt 8 2 0 0 0)
          (array 11 mir_obj.mir-op-mov-rr 4 11 11 0 0)
          (array 11 mir_obj.mir-op-alu-ri 4 11 0 0 0)
          (array 11 mir_obj.mir-op-mov-zx 1 11 11 0 0)
          (array 11 mir_obj.mir-op-setcc 1 11 0 0 0)
          (array 11 mir_obj.mir-op-push-r 8 0 3 0 0)
          (array 11 mir_obj.mir-op-pop-r 8 3 0 0 0)
          (array 11 mir_obj.mir-op-leave 0 0 0 0 0))]
      (for [k (iterator.range 0 23)]
        (let
          [row : (Array i64 7) (array-ref rows k)]
          [reg : i64 (array-ref row 0)]
          [b (mir_obj.mir-fn-builder-new)]
          [ends (mir_leaf.tail-ends-new)]
          (mir_obj.mir-fn-builder-begin-block! (&mut b))
          (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 reg 0 0 c-hi32)
          (push-ins!
            (&mut b)
            (array-ref row 1)
            (array-ref row 2)
            (array-ref row 3)
            (array-ref row 4)
            (array-ref row 5)
            (array-ref row 6))
          (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 reg 0 0 c-hi32)
          (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut ends))
          (test.assert-i64-eq
            (count-ops (& b) mir_obj.mir-op-mov-ri)
            2
            (str_cat.str-cat "invalidation row " (string.int->string k))))))
    ;; 32-bit ALU write also invalidates a small constant; separate block too.
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [ends (mir_leaf.tail-ends-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 11 0 0 5)
      (push-ins! (&mut b) mir_obj.mir-op-alu-ri 4 11 0 0 0)
      (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 11 0 0 5)
      (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut ends))
      (test.assert-i64-eq
        (count-ops (& b) mir_obj.mir-op-mov-ri)
        2
        "32-bit write invalidates small const"))
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [ends (mir_leaf.tail-ends-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 11 0 0 c-big)
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 11 0 0 c-big)
      (mir_leaf.compact-block-xmm! (&mut b) 1 1 0 false (&mut ends))
      (test.assert-i64-eq
        (count-ops (& b) mir_obj.mir-op-mov-ri)
        2
        "new block starts with empty const state"))
    ;; Multi-reg large-imm reuse: 10B `movabs` -> 3B `movq`, then deduped.
    (for [imm (array c-big (- 0 4294967297))]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        [ends (mir_leaf.tail-ends-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 11 0 0 imm)
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b)
          mir_obj.mir-op-mov-ri
          8
          0
          10
          0
          0
          0
          1
          imm)
        (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 10 0 0 imm)
        (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut ends))
        (test.assert-i64-eq b.instrs.len 2 "third mov-ri dropped")
        (test.assert-i64-eq
          (cast (array-ref b.instrs.slots 0).op : i64)
          mir_obj.mir-op-mov-ri
          "first stays mov-ri")
        (let
          [m : mir_obj.MirInstr (array-ref b.instrs.slots 1)]
          (test.assert-i64-eq
            (cast m.op : i64)
            mir_obj.mir-op-mov-rr
            "second rewrites to mov-rr")
          (test.assert-i64-eq (cast m.width : i64) 8 "64-bit movq")
          (test.assert-i64-eq (cast m.dst : i64) 10 "dst reg")
          (test.assert-i64-eq (cast m.src1 : i64) 11 "src reg")
          (test.assert-i64-eq (cast m.flags : i64) 0 "clean flags")
          (test.assert-i64-eq (encode-len (& m)) 3 "movq is 3 bytes"))))
    ;; Small/imm32/u32 constants do not rewrite across registers; overwritten
    ;; source and `%rsp` are never reused.
    (let
      [smalls : (Array i64 4) (array 0 42 0xffffffff (- 0 2147483648))]
      (for [k (iterator.range 0 4)]
        (let
          [imm : i64 (array-ref smalls k)]
          [b (mir_obj.mir-fn-builder-new)]
          [ends (mir_leaf.tail-ends-new)]
          (mir_obj.mir-fn-builder-begin-block! (&mut b))
          (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 11 0 0 imm)
          (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 10 0 0 imm)
          (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut ends))
          (test.assert-i64-eq
            (count-ops (& b) mir_obj.mir-op-mov-ri)
            2
            "small imm stays mov-ri")
          (test.assert-i64-eq
            (count-ops (& b) mir_obj.mir-op-mov-rr)
            0
            "small imm does not copy across regs"))))
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [ends (mir_leaf.tail-ends-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 11 0 0 c-big)
      (push-ins! (&mut b) mir_obj.mir-op-inc 8 11 0 0 0)
      (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 10 0 0 c-big)
      (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut ends))
      (test.assert-i64-eq
        (count-ops (& b) mir_obj.mir-op-mov-ri)
        2
        "clobbered source not reused"))
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [ends (mir_leaf.tail-ends-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 mir_leaf.r-rsp 0 0 c-big)
      (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 mir_leaf.r-rsp 0 0 c-big)
      (push-ins! (&mut b) mir_obj.mir-op-mov-ri 8 10 0 0 c-big)
      (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut ends))
      (test.assert-i64-eq
        (count-ops (& b) mir_obj.mir-op-mov-ri)
        3
        "rsp is never tracked or reused"))))

;; End-to-end MIR lowering and execution parity on Linux and Win64 for
;; 3-address `shl $1 -> lea` (64-bit only) and block-local `movabs` dedup.
(test
  mir-const-shift-and-movabs-dedup-linux-and-windows-parity
  (let
    [src
      "(define (shl1_i64 [x : i64]) (:cold) : i64 (bit-xor x (shl x 1)))
(define (shl1_u64 [x : u64]) (:cold) : u64 (bit-xor x (shl x 1)))
(define (shl1_i32 [x : i32]) (:cold) : i32 (bit-xor x (shl x 1)))
(define (shl1_u32_raw [x : u32]) (:cold) : u64
  (bit-xor (cast (shl x 1) : u64) (cast x : u64)))
(define (shl2_i64 [x : i64]) (:cold) : i64 (bit-xor x (shl x 2)))
(define (shl3_i64 [x : i64]) (:cold) : i64 (bit-xor x (shl x 3)))
(define (mir_popcnt [x : u64]) (:cold) : i64
  (let
    [a : u64 (- x (bit-and (shr x 1) 0x5555555555555555))]
    [b : u64 (+ (bit-and a 0x3333333333333333) (bit-and (shr a 2) 0x3333333333333333))]
    [c : u64 (bit-and (+ b (shr b 4)) 0x0f0f0f0f0f0f0f0f)]
    (cast (shr (* c 0x0101010101010101) 56) : i64)))
(define (main) : i64
  (if (!= (shl1_i64 19) 53) 1
  (if (!= (shl1_i64 -1) 1) 2
  (if (!= (shl1_i64 0x4000000000000000) (- 0 4611686018427387904)) 3
  (if (!= (shl1_u64 0x8000000000000005) 0x800000000000000f) 4
  (if (!= (cast (shl1_i32 (cast -1 : i32)) : i64) 1) 5
  (if (!= (cast (shl1_i32 (cast (- 0 2147483647) : i32)) : i64) (- 0 2147483645)) 6
  (if (!= (shl1_u32_raw (cast 0x80000005 : u32)) 0x8000000f) 7
  (if (!= (shl2_i64 13) 57) 8
  (if (!= (shl3_i64 13) 101) 9
  (if (!= (mir_popcnt 0) 0) 10
  (if (!= (mir_popcnt 0xffffffffffffffff) 64) 11
  (if (!= (mir_popcnt 0x5555555555555555) 32) 12
  (if (!= (mir_popcnt 0x123456789abcdef0) 32) 13
  0))))))))))))))
"]
    (for [k (iterator.range 0 2)]
      (let
        [u
          (src-unit
            (& src)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            2)]
        (for [name (array "shl1_i64" "shl1_u64")]
          (test.assert-true (>= (unit-fn-frame (& u) name) 0) "on MIR")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) name mir_obj.mir-op-lea-idx)
            1
            "64-bit 3-addr shl $1 uses lea")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) name mir_obj.mir-op-shift-imm)
            0
            "64-bit 3-addr shl $1 drops shift-imm"))
        (for [name (array "shl1_i32" "shl1_u32_raw" "shl2_i64" "shl3_i64")]
          (test.assert-true (>= (unit-fn-frame (& u) name) 0) "on MIR")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) name mir_obj.mir-op-lea-idx)
            0
            "32-bit or c>1 shift does not emit lea")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) name mir_obj.mir-op-shift-imm)
            1
            "32-bit or c>1 shift stays shift-imm"))
        (test.assert-true
          (>= (unit-fn-frame (& u) "mir_popcnt") 0)
          "mir_popcnt on MIR")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "mir_popcnt" mir_obj.mir-op-mov-ri)
          1
          "distinct-dst 0x3333... uses 1 movabs while tied wide ops fold to literal pool")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "mir_popcnt" mir_obj.mir-op-alu-rm-sym)
          3
          "tied wide masks fold to alu-rm-sym")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "mir_popcnt" mir_obj.mir-op-imul-rm-sym)
          1
          "tied wide multiply folds to imul-rm-sym")))
    (assert-exit-code (& src) "0|")))

;; C346: `bump` adds to its field in place though the store forms the address
;; again; `keep` copies the call result back to %rax from nothing but the
;; register it was just copied to.
(test
  mir-combine-copies-and-updates-in-place
  (let
    [src
      "(defstruct Tally (seen i64) (count i64))
(define seen : i64 0)
(define (note [k : i64]) (:cold) : i64 (set! seen (% (+ (* seen 3) k) 1000003)) seen)
(define (bump [t : (&mut Tally)]) (:cold) : unit
  (set! t.count (+ t.count 1)))
(define (keep [x : i64]) (:cold) : i64
  (let [r : i64 (note x)] [t : i64 (bit-and (shr r 4) 15)]
    (if (< t 4) (+ (note t) r) t)))
(define (main) : i64
  (let [t : Tally (Tally 1 2)]
    (bump (&mut t))
    (% (+ t.count (keep 100)) 251)))
"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "bump" mir_obj.mir-op-alu-mi)
      1
      "an increment in place")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "bump" mir_obj.mir-op-load)
      0
      "no load of the field")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "keep" mir_obj.mir-op-mov-rr)
      3
      "no copy back")
    (assert-exit-code (& src) "9|")))

;; C346: `orin` reads its second word first and ors it into the first in place,
;; `addin` adds in place with the field as the right operand, and `spin` bumps
;; its spilled outer counter in its slot.
(test
  mir-updates-memory-in-place-from-a-load-either-operand-or-a-slot
  (let
    [src
      "(defstruct Tally (seen i64) (count i64))
(define seen : i64 0)
(define (note [k : i64]) (:cold) : i64 (set! seen (% (+ (* seen 3) k) 1000003)) seen)
(define (orin [p : (&mut (Array i64 8))] [i : i64]) (:cold) : unit
  (let [k : i64 (bit-and i 3)] (set! (array-ref p k) (bit-or (array-ref p k) (array-ref p (+ k 4))))))
(define (addin [t : (&mut Tally)] [k : i64]) (:cold) : unit (set! t.seen (+ k t.seen)))
(define (spin [n : i64]) (:cold) : i64
  (let [r : i64 0] [acc : i64 0]
    (while (< r n)
      (let [k : i64 0] [a : i64 0] [b : i64 1] [c : i64 2] [d : i64 3] [e : i64 4] [f : i64 5] [g : i64 6] [h : i64 7] [i : i64 8] [j : i64 9]
        (while (< k n)
          (set! a (+ a (note k))) (set! b (+ b (note k))) (set! c (+ c (note k))) (set! d (+ d (note k))) (set! e (+ e (note k)))
          (set! f (+ f (note k))) (set! g (+ g (note k))) (set! h (+ h (note k))) (set! i (+ i (note k))) (set! j (+ j (note k)))
          (set! k (+ k 1)))
        (set! acc (+ acc a b c d e f g h i j)))
      (set! r (+ r 1)))
    acc))
(define (main) : i64
  (let [t : Tally (Tally 6 9)] [p : (Array i64 8) (make-array i64 8)]
    (set! (array-ref p 5) 12)
    (orin (&mut p) 1)
    (addin (&mut t) 5)
    (% (+ (array-ref p 1) t.count (* t.seen 7) (spin 9)) 251)))
"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "orin" mir_obj.mir-op-alu-mr)
      1
      "an or in place")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "orin" mir_obj.mir-op-load)
      1
      "only the second word loaded")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "addin" mir_obj.mir-op-alu-mr)
      1
      "an add in place")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "spin" mir_obj.mir-op-alu-mi)
      1
      "the outer counter bumped in its slot")
    (assert-exit-code (& src) "37|")))

;; C346: `((mask >> d) & 1)` compared to zero feeding a Branch/Select lowers
;; to `bt`; variable counts keep the shift-range guard.
(test
  mir-bit-test-branch-fusion-variable-constant-guard
  (let
    [src
      "(define (stub-exit [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (stub-exit code))
(unsafe
  (define (stub-shift-at [site : (Ptr i64)] [c : i64] [w : i64] [s : i64])
    (:export-symbol \"tl_shift_abort_at\") : never
    (stub-exit (+ c w))))
(define (bt_var_ne [m : u64] [d : i64]) (:cold) : i64
  (if (!= (bit-and (shr m (cast (bit-and d 63) : u64)) 1) 0) 10 20))
(define (bt_var_eq [m : u64] [d : i64]) (:cold) : i64
  (if (= (bit-and (shr m (cast (bit-and d 63) : u64)) 1) 0) 10 20))
(define (bt_const_ne [m : u64]) (:cold) : i64
  (if (!= (bit-and (shr m 16) 1) 0) 10 20))
(define (bt_const_eq [m : u64]) (:cold) : i64
  (if (= (bit-and (shr m 5) 1) 0) 10 20))
(define (bt_guard_ne [m : u64] [d : u64]) (:cold) : i64
  (if (!= (bit-and (shr m d) 1) 0) 10 20))
(define (bt_guard_eq [m : u64] [d : u64]) (:cold) : i64
  (if (= (bit-and (shr m d) 1) 0) 10 20))
(define (main) : i64
  (let [m : u64 0x8000000000000001] [bad : i64 0]
    (if (!= (bt_var_ne m 63) 10) (set! bad (+ bad 1)) unit)
    (if (!= (bt_var_ne m 1) 20) (set! bad (+ bad 1)) unit)
    (if (!= (bt_var_ne m 0) 10) (set! bad (+ bad 1)) unit)
    (if (!= (bt_var_ne m 70) 20) (set! bad (+ bad 1)) unit)
    (if (!= (bt_var_eq m 1) 10) (set! bad (+ bad 1)) unit)
    (if (!= (bt_var_eq m 0) 20) (set! bad (+ bad 1)) unit)
    (if (!= (bt_const_ne m) 20) (set! bad (+ bad 1)) unit)
    (if (!= (bt_const_eq m) 10) (set! bad (+ bad 1)) unit)
    (if (!= (bt_guard_ne m 63) 10) (set! bad (+ bad 1)) unit)
    (if (!= (bt_guard_ne m 5) 20) (set! bad (+ bad 1)) unit)
    (if (!= (bt_guard_eq m 5) 10) (set! bad (+ bad 1)) unit)
    (if (!= (bt_guard_eq m 63) 20) (set! bad (+ bad 1)) unit)
    bad))
"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    (for [name
      (array
        "bt_var_ne"
        "bt_var_eq"
        "bt_const_ne"
        "bt_const_eq"
        "bt_guard_ne"
        "bt_guard_eq")]
      (test.assert-i64-eq
        (unit-fn-op-count (& u) name mir_obj.mir-op-bt)
        1
        (str_cat.str-cat "one bt: " (string.copy (& name))))
      (test.assert-i64-eq
        (unit-fn-op-count (& u) name mir_obj.mir-op-shift-cl)
        0
        (str_cat.str-cat "no %cl shift: " (string.copy (& name)))))
    (for [name (array "bt_const_ne" "bt_const_eq")]
      (test.assert-i64-eq
        (unit-fn-op-count (& u) name mir_obj.mir-op-shift-imm)
        0
        (str_cat.str-cat "no constant shift: " (string.copy (& name)))))
    (for [name (array "bt_guard_ne" "bt_guard_eq")]
      (test.assert-i64-eq
        (unit-fn-op-count (& u) name mir_obj.mir-op-cmp-ri)
        1
        (str_cat.str-cat "range guard kept: " (string.copy (& name)))))
    (assert-exit-code (& src) "0|")))

;; Select consumers (the compare's mask is used only by the Select).
(test
  mir-bit-test-select-fusion-constant-variable-eq-ne
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @sel_const_ne(m=%0:u64, x=%1:i64, y=%2:i64) -> i64 vars 6 cold {
entry:
  %3 = shr %0, 5 : u64
  %4 = bit_test_ne %3, 1 : u64
  %5 = select %4, %1, %2 lanes 0 : i64
  return %5
}
function @sel_const_eq(m=%0:u64, x=%1:i64, y=%2:i64) -> i64 vars 6 cold {
entry:
  %3 = shr %0, 41 : u64
  %4 = bit_test_eq %3, 1 : u64
  %5 = select %4, %1, %2 lanes 0 : i64
  return %5
}
function @sel_var_ne(m=%0:u64, d=%1:u64, x=%2:i64, y=%3:i64) -> i64 vars 7 cold {
entry:
  %4 = shr %0, %1 : u64
  %5 = bit_test_ne %4, 1 : u64
  %6 = select %5, %2, %3 lanes 0 : i64
  return %6
}
function @sel_var_eq(m=%0:u64, d=%1:u64, x=%2:i64, y=%3:i64) -> i64 vars 7 cold {
entry:
  %4 = shr %0, %1 : u64
  %5 = bit_test_eq %4, 1 : u64
  %6 = select %5, %2, %3 lanes 0 : i64
  return %6
}"]
    [names : (Array String 4)
      (array "sel_const_ne" "sel_const_eq" "sel_var_ne" "sel_var_eq")]
    [ccs : (Array i64 4) (array 2 3 2 3)]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    (for [k (iterator.range 0 4)]
      (let
        [name : String (string.copy (& (array-ref names k)))]
        (test.assert-i64-eq
          (unit-fn-op-count (& u) (& name) mir_obj.mir-op-bt)
          1
          (str_cat.str-cat "one bt: " (string.copy (& name))))
        (test.assert-i64-eq
          (unit-fn-op-count (& u) (& name) mir_obj.mir-op-shift-cl)
          0
          (str_cat.str-cat "no %cl shift: " (string.copy (& name))))
        (test.assert-i64-eq
          (unit-fn-op-count (& u) (& name) mir_obj.mir-op-cmovcc)
          1
          (str_cat.str-cat "one cmov: " (string.copy (& name))))
        (test.assert-i64-eq
          (unit-fn-cmov-cc (& u) (& name))
          (array-ref ccs k)
          (str_cat.str-cat "flag cc: " (string.copy (& name))))))
    (for [name (array "sel_const_ne" "sel_const_eq")]
      (test.assert-i64-eq
        (unit-fn-op-count (& u) name mir_obj.mir-op-shift-imm)
        0
        "constant shift folded"))
    (for [name (array "sel_var_ne" "sel_var_eq")]
      (test.assert-i64-eq
        (unit-fn-op-count (& u) name mir_obj.mir-op-cmp-ri)
        1
        "variable shift guard kept"))))

;; C346: cc mapping (Ne=b/2, Eq=ae/3), both branch layouts, Select, setcc
;; materialization, and the raw And1+compare shape.
(test
  mir-bit-test-cc-branch-layouts-select-setcc-and-and-shape
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @br_ne_t(m=%0:u64) -> i64 vars 4 cold {
entry:
  %2 = shr %0, 5 : u64
  %3 = bit_test_ne %2, 1 : u64
  branch %3, yes, no
yes:
  return 10
no:
  return 20
}
function @br_ne_f(m=%0:u64) -> i64 vars 5 cold {
entry:
  %2 = shr %0, 5 : u64
  %3 = bit_test_ne %2, 1 : u64
  branch %3, yes, no
no:
  return 20
yes:
  %4 = add %0, 10 : u64
  return %4
}
function @br_eq_t(m=%0:u64) -> i64 vars 4 cold {
entry:
  %2 = shr %0, 5 : u64
  %3 = bit_test_eq %2, 1 : u64
  branch %3, yes, no
yes:
  return 10
no:
  return 20
}
function @br_eq_f(m=%0:u64) -> i64 vars 5 cold {
entry:
  %2 = shr %0, 5 : u64
  %3 = bit_test_eq %2, 1 : u64
  branch %3, yes, no
no:
  return 20
yes:
  %4 = add %0, 10 : u64
  return %4
}
function @set_ne(m=%0:u64, d=%1:u64, x=%2:i64, y=%3:i64) -> i64 vars 10 cold {
entry:
  %4 = shr %0, %1 : u64
  %5 = bit_test_ne %4, 1 : u64
  %6 = select %5, %2, %3 lanes 0 : i64
  %7 = select %5, %3, %2 lanes 0 : i64
  %8 = add %6, %7 : i64
  return %8
}
function @set_eq(m=%0:u64, d=%1:u64, x=%2:i64, y=%3:i64) -> i64 vars 10 cold {
entry:
  %4 = shr %0, %1 : u64
  %5 = bit_test_eq %4, 1 : u64
  %6 = select %5, %2, %3 lanes 0 : i64
  %7 = select %5, %3, %2 lanes 0 : i64
  %8 = add %6, %7 : i64
  return %8
}
function @and_ne(m=%0:u64, x=%1:i64, y=%2:i64) -> i64 vars 7 cold {
entry:
  %3 = shr %0, 5 : u64
  %4 = bit_and %3, 1 : u64
  %5 = ne %4, 0 : u64
  %6 = select %5, %1, %2 lanes 0 : i64
  return %6
}
function @and_eq(m=%0:u64, x=%1:i64, y=%2:i64) -> i64 vars 7 cold {
entry:
  %3 = shr %0, 41 : u64
  %4 = bit_and %3, 1 : u64
  %5 = eq %4, 0 : u64
  %6 = select %5, %1, %2 lanes 0 : i64
  return %6
}"]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    (for [name (array "br_ne_t" "br_ne_f" "br_eq_t" "br_eq_f")]
      (test.assert-i64-eq
        (unit-fn-op-count (& u) name mir_obj.mir-op-bt)
        1
        "branch bit test folded"))
    (test.assert-i64-eq
      (unit-fn-cc (& u) "br_ne_t" mir_obj.mir-op-jcc)
      3
      "Ne true-first layout inverts to jae")
    (test.assert-i64-eq
      (unit-fn-cc (& u) "br_ne_f" mir_obj.mir-op-jcc)
      2
      "Ne non-return true layout keeps jb")
    (test.assert-i64-eq
      (unit-fn-cc (& u) "br_eq_t" mir_obj.mir-op-jcc)
      2
      "Eq return true layout inverts to jb")
    (test.assert-i64-eq
      (unit-fn-cc (& u) "br_eq_f" mir_obj.mir-op-jcc)
      3
      "Eq non-return true layout keeps jae")
    (for [k (iterator.range 0 2)]
      (let
        [name : String
          (if (= k 0)
            "set_ne"
            "set_eq")]
        (test.assert-i64-eq
          (unit-fn-op-count (& u) (& name) mir_obj.mir-op-bt)
          1
          "setcc bit test folded")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) (& name) mir_obj.mir-op-shift-cl)
          0
          "setcc path no %cl shift")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) (& name) mir_obj.mir-op-setcc)
          1
          "multi-use test materializes setcc")
        (test.assert-i64-eq
          (unit-fn-cc (& u) (& name) mir_obj.mir-op-setcc)
          (if (= k 0)
            2
            3)
          "setcc cc matches bit polarity")))
    (for [k (iterator.range 0 2)]
      (let
        [name : String
          (if (= k 0)
            "and_ne"
            "and_eq")]
        (test.assert-i64-eq
          (unit-fn-op-count (& u) (& name) mir_obj.mir-op-bt)
          1
          "And1 shape folds to bt")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) (& name) mir_obj.mir-op-shift-imm)
          0
          "And1 shape drops constant shift")
        (test.assert-i64-eq
          (unit-fn-cmov-cc (& u) (& name))
          (if (= k 0)
            2
            3)
          "And1 Select cc matches polarity")))))

;; C346: narrow masks may carry garbage in upper register bits; only the low
;; w*8 bits are read.
(test
  mir-bit-test-narrow-masks-ignore-upper-register-bits
  (let
    [src
      "(define (bt_i8_hi [x : i64] [d : i64]) (:cold) : i64
  (if (!= (bit-and (shr (cast x : i8) (cast (bit-and d 7) : u8)) 1) 0) 10 20))
(define (bt_i32_hi [x : i64] [d : i64]) (:cold) : i64
  (if (!= (bit-and (shr (cast x : i32) (cast (bit-and d 31) : u32)) 1) 0) 10 20))
(define (bt_u16_hi [x : i64] [d : i64]) (:cold) : i64
  (if (= (bit-and (shr (cast x : u16) (cast (bit-and d 15) : u16)) 1) 0) 10 20))
(define (main) : i64
  (let [x8 : i64 0x7fffffff000000a5] [x32 : i64 0x12345678fffffff1]
       [bad : i64 0]
    (if (!= (bt_i8_hi x8 0) 10) (set! bad (+ bad 1)) unit)
    (if (!= (bt_i8_hi x8 1) 20) (set! bad (+ bad 1)) unit)
    (if (!= (bt_i8_hi x8 2) 10) (set! bad (+ bad 1)) unit)
    (if (!= (bt_i8_hi x8 10) 10) (set! bad (+ bad 1)) unit)
    (if (!= (bt_i32_hi x32 0) 10) (set! bad (+ bad 1)) unit)
    (if (!= (bt_i32_hi x32 1) 20) (set! bad (+ bad 1)) unit)
    (if (!= (bt_i32_hi x32 4) 10) (set! bad (+ bad 1)) unit)
    (if (!= (bt_i32_hi x32 31) 10) (set! bad (+ bad 1)) unit)
    (if (!= (bt_i32_hi x32 36) 10) (set! bad (+ bad 1)) unit)
    (if (!= (bt_u16_hi x32 0) 20) (set! bad (+ bad 1)) unit)
    (if (!= (bt_u16_hi x32 4) 20) (set! bad (+ bad 1)) unit)
    (if (!= (bt_u16_hi x32 31) 20) (set! bad (+ bad 1)) unit)
    bad))
"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    (for [name (array "bt_i8_hi" "bt_i32_hi" "bt_u16_hi")]
      (test.assert-i64-eq
        (unit-fn-op-count (& u) name mir_obj.mir-op-bt)
        1
        "narrow bit test folded")
      (test.assert-i64-eq
        (unit-fn-op-count (& u) name mir_obj.mir-op-shift-cl)
        0
        "narrow bit test has no %cl shift"))
    (assert-exit-code (& src) "0|")))

;; C359: `ah_run` adds 1..3 to the index before its loads; the adds become
;; address displacements, so the registers the plan gave them stay free and
;; each argument is loaded straight into its argument register: no copy
;; before the call, with SysV and Win64 argument registers alike.
(test
  mir-call-argument-loads-take-their-argument-registers
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @ah_callee symbol \"ah_callee\" : (-> i64 i64 i64 i64 i64) abi typelisp
function @ah_run(p=%0:u64, i=%1:i64) -> i64 vars 17 {
entry:
  %2 = add %1, 1 : i64
  %3 = add %1, 2 : i64
  %4 = add %1, 3 : i64
  %5 = gep %0, %1 : i64
  %6 = load %5 : i64
  %7 = gep %0, %2 : i64
  %8 = load %7 : i64
  %9 = gep %0, %3 : i64
  %10 = load %9 : i64
  %11 = gep %0, %4 : i64
  %12 = load %11 : i64
  %13 = call ah_callee(%6, %8, %10, %12) : i64
  %14 = add %13, %1 : i64
  %15 = load %0 : i64
  %16 = add %14, %15 : i64
  return %16
}"]
    (for [win? (array false true)]
      (let
        [u
          (ir-unit
            (& text)
            (if win?
              (be_state.CompilerBackendTarget.Windows)
              (be_state.CompilerBackendTarget.Linux))
            2
            true)]
        ;; Only the entry copies of `p` and `i` to their preserved homes.
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "ah_run" mir_obj.mir-op-mov-rr)
          2
          (if win?
            "no argument copy (Win64)"
            "no argument copy")))))
  (assert-exit-code
    "(define toks : (Array i64 8) (array 3 5 7 11 13 17 19 23))
(define (mix [a : i64] [b : i64] [c : i64] [d : i64]) (:cold) : i64
  (- (* a b) (* c (+ d 1))))
(define (run [i : i64]) : i64
  (+ (+ (mix (array-ref toks 4) (array-ref toks 5) (array-ref toks 6)
        (array-ref toks 7))
      i)
    (array-ref toks 0)))
(define (main) : i64 (% (+ (run 0) (run 4)) 251))
"
    "47|"))

;; C359: an argument load keeps off its argument register while another value
;; homed there is still to be read. `aa_run` passes `q`, which arrives in the
;; second argument register, as the first argument; `ab_run` reads `q` between
;; the load and the call. Loading `*p` into that register first would clobber
;; `q`.
(test
  mir-call-argument-loads-leave-a-register-still-read
  (let
    [text
      "global @cell : i64 = 7
function @aa_callee(a=%0:i64, b=%1:i64) -> i64 vars 3 cold {
entry:
  %2 = mul %0, 10 : i64
  %2 = add %2, %1 : i64
  return %2
}
function @aa_run(p=%0:u64, q=%1:i64) -> i64 vars 4 {
entry:
  %2 = load %0 : i64
  %3 = call aa_callee(%1, %2) : i64
  return %3
}
function @ab_run(p=%0:u64, q=%1:i64) -> i64 vars 5 {
entry:
  %2 = load %0 : i64
  %3 = add %1, 3 : i64
  %4 = call aa_callee(%3, %2) : i64
  return %4
}"]
    [bodies
      (array
        "entry:\n  %0 = call aa_run(&@cell, 4) : i64\n  return %0"
        "entry:\n  %0 = call ab_run(&@cell, 4) : i64\n  return %0")]
    [wants (array "47|" "77|")]
    (for [k (iterator.range 0 2)]
      (let
        [mir-out (ir-build-run (& text) (array-ref bodies k))]
        (when
          (cfg linux true false)
          (test.assert-true
            (string.eq (& mir-out) (array-ref wants k))
            "program exit code"))))))

;; C359: the arm that takes a copy of the branch of `join` tests the register
;; it has just set to its Phi's constant: the copy jumps straight to the arm
;; it takes, and only `join` itself keeps its `test`.
(test
  mir-known-test-decides-its-branch
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @kb(x=%0:i64, y=%1:i64) -> i64 vars 4 {
entry:
  %2 = lt %0, %1 : i64
  branch %2, a, b
a:
  jump join
b:
  jump join
join:
  %3 = phi [true, a], [false, b] : bool
  branch %3, yes, no
yes:
  return 1
no:
  return 2
}"]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    [bodies
      (array
        "entry:\n  %0 = call kb(3, 5) : i64\n  return %0"
        "entry:\n  %0 = call kb(5, 3) : i64\n  return %0")]
    [wants (array "1|" "2|")]
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "kb" mir_obj.mir-op-test-rr)
      1
      "one test")
    (for [k (iterator.range 0 2)]
      (let
        [mir-out (ir-build-run (& text) (array-ref bodies k))]
        (when
          (cfg linux true false)
          (test.assert-true
            (string.eq (& mir-out) (array-ref wants k))
            "program exit code"))))))

;; C359: only a `je` or `jne` after the `test` of a register known to hold 0
;; or 1 is decided by it. The copy of the branch of `join` that `head` takes
;; with `%3` set to 10 still tests it for its `jle`: 10 is not `<= 0`, though
;; it equals `jle`'s condition code less 4.
(test
  mir-known-test-leaves-other-branches-alone
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @ks(x=%0:i64, y=%1:i64) -> i64 vars 14 {
entry:
  jump head
head:
  %8 = phi [%0, entry], [%9, latch] : i64
  %10 = phi [0, entry], [%11, latch] : i64
  %2 = lt %8, %1 : i64
  branch %2, join, b
b:
  %5 = mul %8, %1 : i64
  jump join
join:
  %3 = phi [10, head], [%5, b] : i64
  %4 = le %3, 0 : i64
  branch %4, yes, no
yes:
  %6 = add %3, 3 : i64
  jump latch
no:
  %7 = sub %3, 7 : i64
  jump latch
latch:
  %12 = phi [%6, yes], [%7, no] : i64
  %11 = add %10, %12 : i64
  %9 = add %8, 5 : i64
  %13 = lt %9, 5 : i64
  branch %13, head, out
out:
  return %11
}"]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    [bodies
      (array
        "entry:\n  %0 = call ks(0, 1) : i64\n  return %0"
        "entry:\n  %0 = call ks(5, 1) : i64\n  return %0")]
    [wants (array "3|" "254|")]
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "ks" mir_obj.mir-op-test-rr)
      2
      "the copy of the branch keeps its test")
    (for [k (iterator.range 0 2)]
      (let
        [mir-out (ir-build-run (& text) (array-ref bodies k))]
        (when
          (cfg linux true false)
          (test.assert-true
            (string.eq (& mir-out) (array-ref wants k))
            "program exit code")))))
  (assert-exit-code
    "(import stdlib.io as io)
(define (pick-s [j : i64] [n : i64]) : i64
  (let [s : i64 (if (< j n) 10 (* j n))] (if (<= s 0) (+ s 3) (- s 7))))
(define (main) : i64
  (let [a : i64 (io.arg-count)]
    (bit-and (+ (pick-s 0 a) (* 16 (pick-s 5 a))) 255)))
"
    "227|"))

;; C359: each `% 1000000007` of `mg_run` multiplies by the same 64-bit magic.
;; Its dividend is in %rax, so the magic goes to a scratch register that the
;; multiply leaves alone, and the next site finds it there: one `movabs`.
(test
  mir-divisor-magic-stays-in-its-register-across-the-block
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @mg_run(x=%0:u64, p=%1:u64) -> u64 vars 11 {
entry:
  %2 = mul %0, 131 : u64
  %3 = add %2, %1 : u64
  %4 = safe_mod %3, 1000000007 : u64
  %5 = mul %4, 131 : u64
  %6 = add %5, %1 : u64
  %7 = safe_mod %6, 1000000007 : u64
  %8 = mul %7, 131 : u64
  %9 = add %8, %1 : u64
  %10 = safe_mod %9, 1000000007 : u64
  return %10
}"]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    [wide : i64 0]
    (for [fi (iterator.range 0 u.fn-units.len)]
      (let
        [fu (& (array-ref u.fn-units.slots fi))]
        (when
          (string.contains (& fu.symbol) "mg_run")
          (for [ii
            (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
            (let
              [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots ii)]
              (when
                (and
                  (= (cast ins.op : i64) mir_obj.mir-op-mov-ri)
                  (or (< ins.imm -2147483648) (> ins.imm 0xffffffff)))
                (+= wide 1)))))))
    (test.assert-i64-eq wide 1 "one magic load"))
  (assert-exit-code
    "(define (mg [x : u64] [p : u64]) (:cold) : u64
  (let [h : u64 (% (+ (* x 131) p) 1000000007)]
    (set! h (% (+ (* h 131) p) 1000000007))
    (% (+ (* h 131) p) 1000000007)))
(define (main) : i64
  (cast (% (+ (mg 0xffffffffffff 99) (mg 77 0xfffffffffff)) 251) : i64))
"
    "11|"))

;; C359: on Win64 `span_bt` and `span_guard` keep few scratch registers, so
;; each instruction takes what nothing near it holds, and the Phi of `out` is
;; homed where nothing at the shift lives. A bit test takes the scratch of its
;; whole span up to its Branch: `span_bt` folds to `bt`; `span_guard` would
;; stage its count in that busy register, so its shift alone lowers through
;; `emit-shift!`, the guard kept. Neither leaves MIR.
(test
  mir-bit-test-takes-the-scratch-of-its-whole-span
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @span_bt(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, m=%4:u64, s=%5:u64) -> i64 vars 25 cold {
entry:
  %6 = mul %0, 7 : i64
  %7 = mul %1, 11 : i64
  %8 = mul %2, 13 : i64
  %9 = mul %3, 17 : i64
  %10 = bit_xor %0, %1 : i64
  %11 = bit_xor %2, %3 : i64
  %12 = add %0, %3 : i64
  %13 = bit_and %5, 63 : u64
  %14 = shr %4, %13 : u64
  %15 = bit_test_ne %14, 1 : u64
  branch %15, yes, out
yes:
  %16 = add %6, 1 : i64
  jump out
out:
  %17 = phi [%16, yes], [7, entry] : i64
  %18 = add %17, %6 : i64
  %19 = add %18, %7 : i64
  %20 = add %19, %8 : i64
  %21 = add %20, %9 : i64
  %22 = add %21, %10 : i64
  %23 = add %22, %11 : i64
  %24 = add %23, %12 : i64
  return %24
}
function @span_guard(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, m=%4:u64, s=%5:u64) -> i64 vars 24 cold {
entry:
  %6 = mul %0, 7 : i64
  %7 = mul %1, 11 : i64
  %8 = mul %2, 13 : i64
  %9 = mul %3, 17 : i64
  %10 = bit_xor %0, %1 : i64
  %11 = bit_xor %2, %3 : i64
  %12 = add %0, %3 : i64
  %13 = shr %4, %5 : u64
  %14 = bit_test_ne %13, 1 : u64
  branch %14, yes, out
yes:
  %15 = add %6, 1 : i64
  jump out
out:
  %16 = phi [%15, yes], [7, entry] : i64
  %17 = add %16, %6 : i64
  %18 = add %17, %7 : i64
  %19 = add %18, %8 : i64
  %20 = add %19, %9 : i64
  %21 = add %20, %10 : i64
  %22 = add %21, %11 : i64
  %23 = add %22, %12 : i64
  return %23
}"]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Windows) 2 true)]
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "span_bt" mir_obj.mir-op-bt)
      1
      "one bt on MIR")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "span_guard" mir_obj.mir-op-bt)
      0
      "the count stays out of a busy %rcx")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "span_guard" mir_obj.mir-op-shift-cl)
      1
      "the shift lowers alone on MIR")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "span_guard" mir_obj.mir-op-cmp-ri)
      1
      "the shift guard kept")))

;; The ops of function `needle` in `u`, in order.
(define (unit-fn-ops [u : (& mir_obj.MirObjectUnit)] [needle : (& str)]) : (__tl_dyn-array
    i64)
  (for [fi (iterator.range 0 u.fn-units.len)]
    (let
      [fu (& (array-ref u.fn-units.slots fi))]
      (when
        (string.contains (& fu.symbol) needle)
        (let
          [ops : (__tl_dyn-array i64) (__tl_make-array i64 fu.instr-len)]
          (for [k (iterator.range 0 fu.instr-len)]
            (set!
              (array-ref ops k)
              (cast (array-ref u.fn-instrs.slots (+ fu.instr-start k)).op : i64)))
          (return ops)))))
  (__tl_make-array i64 0))

;; Whether some `jmp` of function `needle` lands on another `jmp`.
(define (unit-fn-jmp-onto-jmp?
  [u : (& mir_obj.MirObjectUnit)]
  [needle : (& str)]) : bool
  (for [fi (iterator.range 0 u.fn-units.len)]
    (let
      [fu (& (array-ref u.fn-units.slots fi))]
      (when
        (string.contains (& fu.symbol) needle)
        (for [k (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
          (let
            [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots k)]
            (when
              (= (cast ins.op : i64) mir_obj.mir-op-jmp)
              (let
                [at : i64
                  (array-ref u.fn-block-starts.slots (+ fu.block-start ins.imm))]
                (when
                  (=
                    (cast (array-ref u.fn-instrs.slots at).op : i64)
                    mir_obj.mir-op-jmp)
                  (return true)))))))))
  false)

;; Warm -O2 code copies 32-47 bytes inline, and requires >= 8 sites for 48-55 B
;; copies (>= 2 sites for >= 56 B).
(test
  mir-warm-short-copies-stay-inline
  (cbi.compiler-builtin-initialize-for-parse!)
  (for [size (array (cast 40 : i64) 48 56)]
    (let
      [n : String (string.int->string size)]
      [text
        (str_cat.str-cat
          "extern @g symbol \"g\" : (-> i64) abi c
function @out(p=%0:(Ptr i64), q=%1:(Ptr i64)) -> i64 vars 3 {
entry:
  %2 = call g() : i64
  copy_bytes %0, %1, "
          (& n)
          "
  return %2
}
function @back(p=%0:(Ptr i64), q=%1:(Ptr i64)) -> i64 vars 3 {
entry:
  %2 = call g() : i64
  copy_bytes %1, %0, "
          (& n)
          "
  return %2
}")]
      [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
      (test.assert-i64-eq
        (+
          (unit-fn-op-count (& u) "out" mir_obj.mir-op-call-sym)
          (unit-fn-op-count (& u) "back" mir_obj.mir-op-call-sym))
        (if (< size 56)
          2
          4)
        "with 2 sites, warm copies below 56 bytes stay inline while >= 56 bytes call a thunk"))))

;; An edge into a Phi join that only returns returns in place, and a jump
;; into a join that only jumps on, with nothing to move, goes straight on.
(test
  mir-edges-skip-joins-that-only-return-or-jump
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @g symbol \"g\" : (-> i64 i64) abi c
function @joined(x=%0 : i64) -> i64 vars 5 {
entry:
  %1 = eq %0, 0 : i64
  branch %1, left, right
left:
  %2 = call g(1) : i64
  jump join
right:
  %3 = call g(%0) : i64
  jump join
join:
  %4 = phi [%2, left], [%3, right] : i64
  return %4
}
function @chained(x=%0 : i64) -> i64 vars 9 {
entry:
  %1 = eq %0, 0 : i64
  branch %1, inner, left
inner:
  %2 = eq %0, 1 : i64
  branch %2, mid, right
mid:
  %3 = call g(2) : i64
  jump j2
right:
  %4 = call g(%0) : i64
  jump j2
j2:
  %5 = phi [%3, mid], [%4, right] : i64
  jump j1
left:
  %6 = call g(1) : i64
  jump j1
j1:
  %7 = phi [%5, j2], [%6, left] : i64
  %8 = call g(%7) : i64
  return %8
}"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (ir-exec-unit (& text) target 2)]
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "joined" mir_obj.mir-op-ret)
          2
          "each arm returns")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "joined" mir_obj.mir-op-jmp)
          0
          "no arm jumps to the join")
        (test.assert-true
          (not (unit-fn-jmp-onto-jmp? (& u) "chained"))
          "no jump lands on a jump")))))

(define (first-op [ops : (& (__tl_dyn-array i64))] [op : i64]) : i64
  (for [k (iterator.range 0 (array-length ops))]
    (when (= (array-ref ops k) op) (return k)))
  -1)

;; A Phi arm that only supplies a literal sinks out of line when the other arm
;; is the likelier, which then falls into the join; a likelier literal arm
;; stays in place and the other one sinks.
(test
  mir-literal-phi-arms-sink
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @g symbol \"g\" : (-> i64 i64) abi c
function @below(i=%0 : i64, n=%1 : i64) -> i64 vars 6 {
entry:
  %2 = lt %0, %1 : i64
  branch %2, hot, none
hot:
  %3 = call g(%0) : i64
  jump join
none:
  jump join
join:
  %4 = phi [%3, hot], [-1, none] : i64
  %5 = call g(%4) : i64
  return %5
}
function @equal(i=%0 : i64, n=%1 : i64) -> i64 vars 6 {
entry:
  %2 = eq %0, %1 : i64
  branch %2, hot, none
hot:
  %3 = call g(%0) : i64
  jump join
none:
  jump join
join:
  %4 = phi [%3, hot], [-1, none] : i64
  %5 = call g(%4) : i64
  return %5
}"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (ir-exec-unit (& text) target 2)]
        [below : (__tl_dyn-array i64) (unit-fn-ops (& u) "below")]
        [equal : (__tl_dyn-array i64) (unit-fn-ops (& u) "equal")]
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "below" mir_obj.mir-op-jmp)
          1
          "the literal arm jumps back")
        (test.assert-i64-eq
          (array-ref below (- (array-length below) 1))
          mir_obj.mir-op-jmp
          "the literal arm ends the function")
        (test.assert-true
          (>
            (first-op (& below) mir_obj.mir-op-mov-ri)
            (first-op (& below) mir_obj.mir-op-ret))
          "the literal arm follows the join")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "equal" mir_obj.mir-op-jmp)
          1
          "only the call arm jumps back")
        (test.assert-true
          (<
            (first-op (& equal) mir_obj.mir-op-mov-ri)
            (first-op (& equal) mir_obj.mir-op-ret))
          "a predicted-taken literal arm stays in place")))))

;; C359: `sum7` keeps some array pointers in the frame across `hook`, and each
;; access reloads its pointer and indexes off it, with no `lea`. `scale`
;; multiplies by 3, 5 and 9 with one `lea` each; `kids` forms `2i+1`, `2i+2`
;; and `y+4i` as one `lea` each and never `2i` or `4i`; `tail` passes
;; `p + (i+3)*8` as one `lea`.
(test
  mir-composes-spilled-bases-scaled-sums-and-deferred-indexes
  (let
    [src
      "(define (same [k : i64]) : i64 (+ k 1))
(define hook : (-> i64 i64) same)
(define (note [k : i64]) (:cold) : i64 (hook k))
(define (at [p : (Ptr i64)] [i : i64]) : i64 (unsafe (ptr-read (ptr-offset p i))))
(define (sum7 [a : (Ptr i64)] [b : (Ptr i64)] [c : (Ptr i64)] [d : (Ptr i64)] [e : (Ptr i64)] [f : (Ptr i64)] [g : (Ptr i64)] [i : i64]) (:cold) : i64
  (let [j : i64 (bit-and (note i) 7)]
    (+ (at a j) (at b j) (at c j) (at d j) (at e j) (at f j) (at g j) (note j))))
(define (scale [x : i64]) (:cold) : i64 (bit-xor (* x 3) (bit-xor (* x 5) (* x 9))))
(define (kids [i : i64] [y : i64]) (:cold) : i64
  (let [l : i64 (+ (* i 2) 1)] [r : i64 (+ (* i 2) 2)] (bit-xor (bit-xor l r) (+ y (* i 4)))))
(define (see [p : (Ptr i64)]) (:cold) : i64 (if (= (note 0) 99) (see p) (unsafe (ptr-read p))))
(define (tail [p : (Ptr i64)] [i : i64]) (:cold) : i64 (see (unsafe (ptr-offset p (+ i 3)))))
(define (main) : i64
  (let [p : (Array i64 8) (array 3 1 4 1 5 9 2 6)]
       [q : (Ptr i64) (unsafe (ptr-cast (ptr-addr-of p) : (Ptr i64)))]
    (%
      (+
        (sum7 q q q q q q q 8)
        (scale (hook 6))
        (kids (hook 2) (hook 4))
        (tail q (hook 0)))
      251)))
"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "sum7" mir_obj.mir-op-lea-idx)
      0
      "every access indexes off its base")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "scale" mir_obj.mir-op-imul-ri)
      0
      "3, 5 and 9 need no imul")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "scale" mir_obj.mir-op-lea-idx)
      3
      "one lea per factor")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "kids" mir_obj.mir-op-imul-ri)
      0
      "no product is formed")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "kids" mir_obj.mir-op-lea-idx)
      3
      "one lea per sum")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "kids" mir_obj.mir-op-alu-ri)
      0
      "no add of a constant")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "_tail" mir_obj.mir-op-lea-idx)
      1
      "the argument is one lea")
    (assert-exit-code (& src) "53|")))

;; Spilled bases and indexes reload into the access (`mix`); `shl x, 1` and
;; `add x, c` feed a next `add` as one `lea` (`pair`).
(test
  mir-reloads-spilled-indexes-and-folds-shifted-and-offset-sums
  (let
    [src
      "(define (same [k : i64]) : i64 (+ k 1))
(define hook : (-> i64 i64) same)
(define (note [k : i64]) (:cold) : i64 (hook k))
(define (at [p : (Ptr i64)] [i : i64]) : i64 (unsafe (ptr-read (ptr-offset p i))))
(define (mix [a : (Ptr i64)] [b : (Ptr i64)] [i : i64]) (:cold) : i64
  (let [j1 : i64 (note i)] [j2 : i64 (note j1)] [j3 : i64 (note j2)] [j4 : i64 (note j3)] [j5 : i64 (note j4)] [j6 : i64 (note j5)]
    (+ (at a j1) (at b j2) (at a j3) (at b j4) (at a j5) (at b j6) (note 0))))
(define (pair [x : i64] [y : i64]) (:cold) : i64
  (bit-xor (+ (shl x 1) 1) (+ y (+ x 5))))
(define (main) : i64
  (let [p : (Array i64 8) (array 3 1 4 1 5 9 2 6)]
       [q : (Ptr i64) (unsafe (ptr-cast (ptr-addr-of p) : (Ptr i64)))]
    (% (+ (mix q q (hook -1)) (pair (hook 6) (hook 9))) 251)))
"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "_mix" mir_obj.mir-op-lea-idx)
      0
      "every access indexes off its reloaded base and index")
    (test.assert-i64-eq
      (+
        (unit-fn-op-count (& u) "_pair" mir_obj.mir-op-alu-ri)
        (unit-fn-op-count (& u) "_pair" mir_obj.mir-op-inc))
      0
      "no add of a constant")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "_pair" mir_obj.mir-op-lea-idx)
      2
      "one lea per sum")
    (assert-exit-code (& src) "48|")))

;; `rr_run` spills `p` and `i` across its call: the first access reloads them
;; into its own home and a scratch register, the second finds `i` still in the
;; scratch and reloads only `p`.
(test
  mir-reuses-a-reloaded-spill-slot
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @rr_id symbol \"rr_id\" : (-> i64 i64) abi typelisp
function @rr_run(p=%0:u64, i=%1:i64, x=%2:i64) -> i64 vars 24 cold {
entry:
  %3 = add %2, 1 : i64
  %4 = add %2, 2 : i64
  %5 = add %2, 3 : i64
  %6 = add %2, 4 : i64
  %7 = add %2, 5 : i64
  %8 = call rr_id(%2) : i64
  %9 = gep %0, %1 : i64
  %10 = load %9 : i64
  %11 = gep %0, %1 : i64
  %12 = load %11 : i64
  %13 = mul %3, %4 : i64
  %14 = mul %5, %6 : i64
  %15 = mul %7, %3 : i64
  %16 = mul %4, %5 : i64
  %17 = mul %6, %7 : i64
  %18 = add %13, %14 : i64
  %19 = add %15, %16 : i64
  %20 = add %17, %10 : i64
  %21 = add %18, %19 : i64
  %22 = add %20, %12 : i64
  %23 = add %21, %22 : i64
  return %23
}"]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "rr_run" mir_obj.mir-op-load)
      5
      "three reloads and two loads")))

;; A length loaded from a global is the bounds check's memory operand, which
;; the abort stub reloads from the same `sym+8(%rip)`: `rd(9)` aborts with
;; length 4 (exit 100 + 2*9 + 4).
(test
  mir-bounds-check-compares-a-global-length-in-memory
  (let
    [src
      "(define (stub-exit [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (stub-exit code))
(define (stub-oom) (:export-symbol \"tl_oom_abort\") : never (stub-exit 99))
(unsafe
  (define (stub-oob-at [site : (Ptr i64)] [i : i64] [n : i64])
    (:export-symbol \"tl_oob_abort_at\") : never
    (stub-exit (+ 100 (+ (* i 2) n)))))
(define tb : (__tl_dyn-array i64) (__tl_make-array i64 4))
(define (rd [i : i64]) (:cold) : i64 (array-ref tb i))
(define (main) : i64 (begin (set! (array-ref tb 2) 9) (rd (rd 2))))
"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    [cmp-imm : i64 -1]
    [reloads : i64 0]
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "_rd" mir_obj.mir-op-cmp-mr)
      1
      "the length is compared in memory")
    (for [fu (& u.fn-units)]
      (when
        (string.contains (& fu.symbol) "_rd")
        (for [pass (iterator.range 0 2)]
          (for [ii
            (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
            (let
              [ins (& (array-ref u.fn-instrs.slots ii))]
              [op : i64 (cast ins.op : i64)]
              (when
                (= (cast ins.src1 : i64) mir_obj.mir-rip-reg)
                (when
                  (and (= pass 0) (= op mir_obj.mir-op-cmp-mr))
                  (set! cmp-imm ins.imm))
                (when
                  (and
                    (= pass 1)
                    (= op mir_obj.mir-op-load)
                    (= ins.imm cmp-imm))
                  (+= reloads 1))))))))
    (test.assert-i64-eq reloads 1 "the stub reloads the compared length")
    (assert-exit-code (& src) "122|")))

;; Build the functions of IR `text` and a `main` of one var running `body` at
;; -O2, link them, run them on Linux, and return the exit code with stderr
;; appended after a `|`. The entry is the front end's `main`, which the IR text
;; reader cannot name.
(define (ir-build-run [text : (& str)] [body : (& str)]) : String
  (let
    [prog
      (match (irt.program (string.copy text))
        [(Program globals fns exts auth)
          (let
            [all (__tl_make-array ir.CompilerIrFunction (+ fns.len 1))]
            (for [i (iterator.range 0 fns.len)]
              (set!
                (array-ref all i)
                (ir.compiler-ir-function-seq-take! (&mut fns) i)))
            (set!
              (array-ref all fns.len)
              (ir.CompilerIrFunction.Function
                cbi.compiler-builtin-id-fix-main
                (ir.compiler-ir-param-seq-empty)
                (ast.AstType.I64)
                64
                (irt.blocks (string.copy body))
                (ir.CompilerIrFunctionAbi.Ordinary)
                false))
            (ir.CompilerIrProgram.Program
              globals
              (ir.CompilerIrFunctionSeq all (+ fns.len 1))
              exts
              auth))])]
    [pools (ast.ast-node-pool-reader-context-current)]
    [ps (profile_state.compiler-profile-state-new)]
    [spans (ir.compiler-source-spans-empty)]
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (be_state.compiler-backend-state-set-opt-level! st 2)
    (be_state.compiler-backend-state-set-closed-link! st true)
    (link-run-object
      (&
        (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
          st
          pools
          prog
          (be_state.CompilerBackendTarget.Linux)
          (be_state.CompilerBackendMode.Scalar)
          spans
          true
          false
          ps)
          [(Ok u)
            (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false)).bytes]
          [(Err d) (io.panic (deref d).message)])))))

;; Both wide operands of `mixwide` can start in their result registers while
;; x stays live. Subtraction keeps its order, the xor in `guards` overwrites
;; its input, and the low 32 bits still need only a move.
(test
  mir-wide-immediates-use-a-distinct-destination
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @mixwide(x=%0:i64) -> i64 vars 5 cold {
entry:
  %1 = add %0, 2147483651 : i64
  %2 = mul %0, -4294967293 : i64
  %3 = bit_xor %1, %2 : i64
  %4 = bit_xor %3, %0 : i64
  return %4
}
function @repeatwide(x=%0:i64) -> i64 vars 3 cold {
entry:
  %0 = mul %0, 2147483651 : i64
  %1 = bit_xor %0, 2147483651 : i64
  %2 = add %1, %0 : i64
  return %2
}
function @guards(x=%0:i64) -> i64 vars 4 cold {
entry:
  %1 = sub %0, 4294967301 : i64
  %2 = bit_and %0, 4294967295 : i64
  %1 = bit_xor %1, 8589934599 : i64
  %3 = add %1, %2 : i64
  %2 = shr %3, 32 : i64
  %3 = bit_xor %3, %2 : i64
  return %3
}"]
    [body
      "entry:
  %0 = call mixwide(11) : i64
  %0 = call guards(%0) : i64
  return %0"]
    [u (ir-exec-unit (& text) (be_state.CompilerBackendTarget.Linux) 2)]
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "mixwide" mir_obj.mir-op-mov-rr)
      0
      "no copies of the live input")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "repeatwide" mir_obj.mir-op-mov-ri)
      1
      "reuse the constant already loaded by the tied multiply")
    (test.assert-i64-eq
      (unit-fn-width-count (& u) "guards" mir_obj.mir-op-mov-rr 4)
      1
      "zero-extend the low 32 bits")
    (when
      (cfg linux true false)
      (test.assert-true
        (string.eq (& (ir-build-run (& text) (& body))) "203|")
        "wide arithmetic, including tied and noncommutative operands"))))

;; `%3 = mul x, 2` is reassigned by the first sum, which the second reads, so
;; the pair is not folded into two `lea`s off `x`: `f` is `y + 2x + 1`.
(test
  mir-mul-add-fold-keeps-a-reassigned-product
  (let
    [text
      "function @f(x=%0:i64, y=%1:i64) -> i64 vars 8 cold {
entry:
  %3 = mul %0, 2 : i64
  %3 = add %3, 1 : i64
  %7 = add %3, %1 : i64
  return %7
}"]
    [body "entry:\n  %0 = call f(5, 3) : i64\n  return %0"]
    [mir-out (ir-build-run (& text) (& body))]
    (when
      (cfg linux true false)
      (test.assert-true (string.eq (& mir-out) "14|") "program exit code"))))

;; C359: `dz_run` forms `i + 5` and `i - 1` before the load of `i`, after
;; which `i` would die; both sums sink to their Gep before allocation, so `i`
;; stays live into the accesses and each sum is a load displacement (`sub` as
;; a negative one): no `lea`, add or sub of a constant. In `dz_bump` the sunk
;; sum sits between the increment and its store, which still fuse into one
;; memory add.
(test
  mir-sinks-offset-sums-into-access-displacements
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "global @dz_tab : (Array i64 8) = 0 inline 64 8
function @dz_run(p=%0:u64, i=%1:i64) -> i64 vars 13 {
entry:
  %2 = add %1, 5 : i64
  %3 = sub %1, 1 : i64
  %4 = gep %0, %1 : i64
  %5 = load %4 : i64
  %6 = mul %5, 7 : i64
  %7 = gep %0, %2 : i64
  %8 = load %7 : i64
  %9 = gep %0, %3 : i64
  %10 = load %9 : i64
  %11 = add %6, %8 : i64
  %12 = add %11, %10 : i64
  return %12
}
function @dz_bump(p=%0:u64, i=%1:i64) -> i64 vars 8 {
entry:
  %2 = add %1, 2 : i64
  %3 = gep %0, %1 : i64
  %4 = gep %3, 2 : i64
  %5 = load %4 : i64
  %6 = add %5, 1 : i64
  %7 = gep %0, %2 : i64
  store_ptr %7, %6 : i64
  return %1
}
function @dz_main(i=%0:i64) -> i64 vars 7 cold {
entry:
  %1 = gep &@dz_tab, 0 : i64
  %2 = gep &@dz_tab, 2 : i64
  store_ptr %2, 3 : i64
  %3 = gep &@dz_tab, 7 : i64
  store_ptr %3, 11 : i64
  %4 = gep &@dz_tab, 1 : i64
  store_ptr %4, 4 : i64
  %5 = call dz_bump(%1, 0) : i64
  %6 = call dz_run(%1, %0) : i64
  return %6
}"]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    [body "entry:\n  %0 = call dz_main(2) : i64\n  return %0"]
    (test.assert-i64-eq
      (+
        (unit-fn-op-count (& u) "dz_run" mir_obj.mir-op-lea-idx)
        (unit-fn-op-count (& u) "dz_run" mir_obj.mir-op-alu-ri))
      0
      "each sum is a displacement")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "dz_bump" mir_obj.mir-op-alu-mi)
      1
      "one memory add")
    (when
      (cfg linux true false)
      (test.assert-true
        (string.eq (& (ir-build-run (& text) (& body))) "43|")
        "program exit code"))))

;; A `bit_and` count mask whose every use is a shift of its width emits as a
;; move: the shift masks `%cl` itself. Through a same-width cast too; a mask
;; with another use stays. A 32-bit bit test takes its count modulo 32 (`btl`).
(test
  mir-shift-count-mask-left-to-the-shift
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @mf_shl(x=%0:u64, i=%1:i64) -> u64 vars 5 cold {
entry:
  %2 = bit_and %1, 63 : i64
  %3 = cast %2 : i64 to u64
  %4 = shl %0, %3 : u64
  return %4
}
function @mf_shr32(x=%0:u32, i=%1:u32) -> u32 vars 4 cold {
entry:
  %2 = bit_and %1, 31 : u32
  %3 = shr %0, %2 : u32
  return %3
}
function @mf_kept(x=%0:u64, i=%1:u64) -> u64 vars 5 cold {
entry:
  %2 = bit_and %1, 63 : u64
  %3 = shl %0, %2 : u64
  %4 = add %3, %2 : u64
  return %4
}
function @mf_bt32(m=%0:u32, d=%1:u32) -> bool vars 5 cold {
entry:
  %2 = bit_and %1, 31 : u32
  %3 = shr %0, %2 : u32
  %4 = bit_test_ne %3, 1 : u32
  return %4
}"]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    (for [name (array "mf_shl" "mf_shr32" "mf_kept")]
      (test.assert-i64-eq
        (unit-fn-op-count (& u) name mir_obj.mir-op-shift-cl)
        1
        (str_cat.str-cat "one %cl shift: " (string.copy (& name))))
      (test.assert-i64-eq
        (unit-fn-op-count (& u) name mir_obj.mir-op-cmp-ri)
        0
        (str_cat.str-cat "no shift guard: " (string.copy (& name)))))
    (for [name (array "mf_shl" "mf_shr32" "mf_bt32")]
      (test.assert-i64-eq
        (unit-fn-op-count (& u) name mir_obj.mir-op-alu-ri)
        0
        (str_cat.str-cat "mask left to the shift: " (string.copy (& name)))))
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "mf_kept" mir_obj.mir-op-alu-ri)
      1
      "a mask with another use stays")
    (test.assert-i64-eq
      (unit-fn-width-count (& u) "mf_bt32" mir_obj.mir-op-bt 4)
      1
      "32-bit bt"))
  (assert-exit-code
    "(define (mf_shl [x : u64] [i : i64]) (:cold) : u64
  (shl x (cast (bit-and i 63) : u64)))
(define (mf_shr32 [x : u32] [i : u32]) (:cold) : u32
  (shr x (bit-and i 31)))
(define (mf_bt32 [m : u32] [d : u32]) (:cold) : i64
  (if (!= (bit-and (shr m (bit-and d 31)) 1) 0) 10 20))
(define (main) : i64
  (let [bad : i64 0]
    (if (!= (mf_shl 1 70) 64) (set! bad (+ bad 1)) unit)
    (if (!= (mf_shl 1 -1) 0x8000000000000000) (set! bad (+ bad 1)) unit)
    (if (!= (mf_shr32 0x80000000 33) 0x40000000) (set! bad (+ bad 1)) unit)
    (if (!= (mf_bt32 2 33) 10) (set! bad (+ bad 1)) unit)
    (if (!= (mf_bt32 2 34) 20) (set! bad (+ bad 1)) unit)
    bad))
"
    "0|"))

;; One comparison feeds both branches on fallthrough, as in limits and sign. In
;; order that is lost: the layout lets the likelier `less` follow the first
;; branch and jumps to `next`, where the second branch compares again although
;; the flags still answer it. The path through `next` takes one compare more
;; than when `next` followed. In bypass the second
;; comparison can also be reached with the flags of the entry test. In
;; dispatch a switch enters via an empty block at the second comparison.
(test
  mir-compare-reuses-flags-across-fallthrough
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @order(a=%0:i64, b=%1:i64) -> i64 vars 4 {
entry:
  %2 = lt %0, %1 : i64
  branch %2, less, next
next:
  %3 = eq %0, %1 : i64
  branch %3, same, more
more:
  return 3
same:
  return 2
less:
  return 1
}
function @bypass(a=%0:i64, b=%1:i64) -> i64 vars 5 {
entry:
  %4 = eq %0, 5 : i64
  branch %4, next, first
first:
  %2 = lt %0, %1 : i64
  branch %2, less, next
next:
  %3 = eq %0, %1 : i64
  branch %3, same, more
more:
  return 3
same:
  return 2
less:
  return 1
}
function @dispatch(a=%0:i64, b=%1:i64, k=%2:i64) -> i64 vars 5 {
entry:
  switch %2 base 0 [0:first, 1:middle, 2:less] default more : i64
first:
  %3 = lt %0, %1 : i64
  branch %3, less, middle
middle:
  jump next
next:
  %4 = eq %0, %1 : i64
  branch %4, same, more
more:
  return 3
same:
  return 2
less:
  return 1
}
function @limits(x=%0:i64) -> i64 vars 5 {
entry:
  %1 = lt %0, 7 : i64
  branch %1, out, low
low:
  %2 = eq %0, 7 : i64
  branch %2, exact, high
high:
  %3 = gt %0, 19 : i64
  branch %3, out, last
last:
  %4 = eq %0, 19 : i64
  branch %4, exact, between
between:
  return 3
exact:
  return 2
out:
  return 1
}
function @sign(x=%0:i64) -> i64 vars 5 {
entry:
  %1 = lt %0, 0 : i64
  branch %1, neg, next
next:
  %2 = eq %0, 0 : i64
  branch %2, zero, pos
pos:
  %3 = bit_test_eq %0, 7 : i64
  branch %3, zero, masked
masked:
  %4 = bit_test_ne %0, 7 : i64
  branch %4, more, neg
neg:
  return 1
more:
  return 3
zero:
  return 2
}
function @reread(p=%0:(Ptr i64)) -> i64 vars 5 {
entry:
  %1 = load %0 : i64
  %2 = lt %1, 7 : i64
  branch %2, less, next
next:
  %3 = load %0 : i64
  %4 = eq %3, 7 : i64
  branch %4, same, more
more:
  return 3
same:
  return 2
less:
  return 1
}
function @check_flags() -> i64 vars 13 {
entry:
  %0 = call order(1, 2) : i64
  %1 = call order(2, 2) : i64
  %2 = call order(3, 2) : i64
  %3 = call bypass(5, 9) : i64
  %4 = call limits(19) : i64
  %5 = call sign(0) : i64
  %6 = add %0, %1 : i64
  %7 = add %2, %3 : i64
  %8 = add %4, %5 : i64
  %9 = add %6, %7 : i64
  %10 = add %9, %8 : i64
  %11 = call dispatch(7, 7, 1) : i64
  %12 = add %10, %11 : i64
  return %12
}"]
    [body "entry:
  %0 = call check_flags() : i64
  return %0"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (ir-exec-unit (& text) target 2)]
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "order" mir_obj.mir-op-cmp-rr)
          2
          "lost: one register compare was enough")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "order" mir_obj.mir-op-jcc)
          2
          "both branches")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "bypass" mir_obj.mir-op-cmp-rr)
          2
          "alternate entry")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "dispatch" mir_obj.mir-op-cmp-rr)
          2
          "switch table entry")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "limits" mir_obj.mir-op-cmp-ri)
          2
          "one compare per immediate")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "sign" mir_obj.mir-op-test-rr)
          1
          "one zero test")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "sign" mir_obj.mir-op-test-ri)
          1
          "one mask test")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "reread" mir_obj.mir-op-cmp-mi)
          2
          "both memory reads")))
    (when
      (cfg linux true false)
      (test.assert-true
        (string.eq (& (ir-build-run (& text) (& body))) "15|")
        "fallthrough and alternate entry"))))

;; A compare right after `d = sub a, b` of its operands branches on the sub's
;; flags (those of `cmp a, b`), swapped operands too; `d ==/!= 0` after a `dec`
;; branches on its ZF and a signed `d >= 0` on its SF, overflow or not. Any
;; other instruction between keeps the compare.
(test
  mir-compare-reuses-the-flags-of-the-sub-before-it
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @fr_uge(a=%0:u64, b=%1:u64) -> u64 vars 4 cold {
entry:
  %2 = sub %0, %1 : u64
  %3 = le %1, %0 : u64
  branch %3, yes, no
yes:
  return %2
no:
  return 7
}
function @fr_slt(a=%0:i64, b=%1:i64) -> i64 vars 4 cold {
entry:
  %2 = sub %0, %1 : i64
  %3 = lt %0, %1 : i64
  branch %3, yes, no
yes:
  return %2
no:
  return 7
}
function @fr_dec(n=%0:i32, x=%1:i32) -> i32 vars 4 cold {
entry:
  %2 = sub %0, 1 : i32
  %3 = ne %2, 0 : i32
  branch %3, yes, no
yes:
  return %2
no:
  return %1
}
function @fr_sf(n=%0:i32, x=%1:i32) -> i32 vars 4 cold {
entry:
  %2 = sub %0, 1 : i32
  %3 = ge %2, 0 : i32
  branch %3, yes, no
yes:
  return %2
no:
  return %1
}
function @fr_sf_set(a=%0:i32, b=%1:i32) -> bool vars 4 cold {
entry:
  %2 = add %0, %1 : i32
  %3 = lt %2, 0 : i32
  return %3
}
function @fr_kept(a=%0:u64, b=%1:u64) -> u64 vars 5 cold {
entry:
  %2 = sub %0, %1 : u64
  %3 = mul %2, 3 : u64
  %4 = lt %0, %1 : u64
  branch %4, yes, no
yes:
  return %3
no:
  return 7
}"]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    (for [name (array "fr_uge" "fr_slt" "fr_dec" "fr_sf" "fr_sf_set")]
      (for [op
        (array
          mir_obj.mir-op-cmp-rr
          mir_obj.mir-op-cmp-ri
          mir_obj.mir-op-test-rr)]
        (test.assert-i64-eq
          (unit-fn-op-count (& u) name op)
          0
          (str_cat.str-cat "flags of the sub: " (string.copy (& name))))))
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "fr_dec" mir_obj.mir-op-dec)
      1
      "one dec")
    (test.assert-i64-eq
      (unit-fn-cc (& u) "fr_sf_set" mir_obj.mir-op-setcc)
      8
      "sets on SF")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "fr_kept" mir_obj.mir-op-cmp-rr)
      1
      "a mul between keeps the compare"))
  (assert-exit-code
    "(define (fr_uge [a : u64] [b : u64]) (:cold) : u64
  (let [d : u64 (- a b)] (if (<= b a) d 7)))
(define (fr_slt [a : i64] [b : i64]) (:cold) : i64
  (let [d : i64 (- a b)] (if (< a b) d 7)))
(define (fr_dec [n : i32] [x : i32]) (:cold) : i32
  (let [d : i32 (- n 1)] (if (!= d 0) d x)))
(define (fr_sf [n : i32] [x : i32]) (:cold) : i32
  (let [d : i32 (- n 1)] (if (>= d 0) d x)))
(define (fr_sf_set [a : i32] [b : i32]) (:cold) : bool
  (< (+ a b) 0))
(define (main) : i64
  (let [bad : i64 0] [lo : i64 -9223372036854775808] [lo32 : i32 -2147483648]
    (if (!= (fr_sf 0 9) 9) (set! bad (+ bad 1)) unit)
    (if (!= (fr_sf 1 9) 0) (set! bad (+ bad 1)) unit)
    (if (!= (fr_sf lo32 9) 2147483647) (set! bad (+ bad 1)) unit)
    (if (fr_sf_set 2147483647 1) unit (set! bad (+ bad 1)))
    (if (fr_sf_set lo32 -1) (set! bad (+ bad 1)) unit)
    (if (fr_sf_set 3 4) (set! bad (+ bad 1)) unit)
    (if (fr_sf_set -3 1) unit (set! bad (+ bad 1)))
    (if (!= (fr_uge 5 3) 2) (set! bad (+ bad 1)) unit)
    (if (!= (fr_uge 3 3) 0) (set! bad (+ bad 1)) unit)
    (if (!= (fr_uge 3 5) 7) (set! bad (+ bad 1)) unit)
    (if (!= (fr_uge 1 0xffffffffffffffff) 7) (set! bad (+ bad 1)) unit)
    (if (!= (fr_slt 3 5) -2) (set! bad (+ bad 1)) unit)
    (if (!= (fr_slt 5 3) 7) (set! bad (+ bad 1)) unit)
    (if (!= (fr_slt lo 1) 9223372036854775807) (set! bad (+ bad 1)) unit)
    (if (!= (fr_slt 1 lo) 7) (set! bad (+ bad 1)) unit)
    (if (!= (fr_dec 1 9) 9) (set! bad (+ bad 1)) unit)
    (if (!= (fr_dec 0 9) -1) (set! bad (+ bad 1)) unit)
    (if (!= (fr_dec 5 9) 4) (set! bad (+ bad 1)) unit)
    bad))
"
    "0|"))

(test
  mir-zero-flags-use-the-last-instruction-of-this-block
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [pi
      (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
        st
        (ast.ast-node-pool-reader-type-segment-bases)
        (& (ir.compiler-ir-global-seq-empty))
        (& (ir.compiler-ir-function-seq-empty))
        (& (ir.compiler-ir-extern-seq-empty))
        (profile_state.compiler-profile-state-new))]
    [ctx (division-ctx 7 6)]
    [zero (ir.CompilerIrValue.I64 0)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (for [mode (iterator.range 0 2)]
      (be_state.compiler-backend-state-set-opt-level!
        st
        (if (= mode 0)
          1
          2))
      (mir_leaf.alu! (&mut b) mir_obj.mir-op-dec 8 0 7 0 0)
      (let
        [cc
          (mir_leaf.emit-cmp!
            (&mut b)
            (& ctx)
            pi
            (& (ir.CompilerIrBinOp.Lt))
            (& (ir.CompilerIrValue.Var 0))
            (& zero)
            24)]
        (test.assert-i64-eq
          cc
          (if (= mode 1)
            8
            12)
          "only opt-level 2 uses SF")))
    (test.assert-i64-eq
      (count-ops (& b) mir_obj.mir-op-test-rr)
      1
      "one explicit test")
    (for [cc (array 2 3 6 7 14 15)]
      (test.assert-i64-eq
        (mir_leaf.last-zero-cc (& b) 7 8 (cast cc : i64))
        -1
        "needs other flags"))
    (test.assert-i64-eq
      (mir_leaf.last-zero-cc (& b) 6 8 4)
      -1
      "different register")
    (test.assert-i64-eq
      (mir_leaf.last-zero-cc (& b) 7 4 4)
      -1
      "different width")
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (test.assert-i64-eq
      (mir_leaf.last-zero-cc (& b) 7 8 4)
      -1
      "empty block at entry")
    (for [op
      (array mir_obj.mir-op-local mir_obj.mir-op-label mir_obj.mir-op-jcc)]
      (mir_leaf.alu! (&mut b) mir_obj.mir-op-neg 8 0 7 0 0)
      (mir_leaf.br! (&mut b) op 0 0)
      (test.assert-i64-eq
        (mir_leaf.last-zero-cc (& b) 7 8 4)
        -1
        "label or branch"))
    (for [op
      (array
        mir_obj.mir-op-shift-imm
        mir_obj.mir-op-shift-cl
        mir_obj.mir-op-imul-rr
        mir_obj.mir-op-alu-mr
        mir_obj.mir-op-not)]
      (mir_leaf.alu! (&mut b) op 8 0 7 6 0)
      (test.assert-i64-eq (mir_leaf.last-zero-cc (& b) 7 8 4) -1 "no result ZF"))
    (mir_leaf.alu! (&mut b) mir_obj.mir-op-alu-rm 8 mir_obj.mir-alu-imul 7 6 0)
    (test.assert-i64-eq
      (mir_leaf.last-zero-cc (& b) 7 8 12)
      -1
      "imul from memory")))

(test
  mir-zero-flags-after-negation-and-decrement
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @nz_set(x=%0:i32) -> bool vars 3 cold {
entry:
  %1 = sub %0, 1 : i32
  %2 = le 0, %1 : i32
  return %2
}
function @nz_pick(x=%0:i64, y=%1:i64) -> i64 vars 5 cold {
entry:
  %2 = neg %0 : i64
  %3 = ne %2, 0 : i64
  %4 = select %3, %1, 0 lanes 0 : i64
  return %4
}
function @nz_branch(x=%0:i64) -> i64 vars 3 cold {
entry:
  %1 = neg %0 : i64
  %2 = ne %1, 0 : i64
  branch %2, yes, no
yes:
  return %1
no:
  return 7
}
function @nz_eq(x=%0:i64) -> bool vars 3 cold {
entry:
  %1 = neg %0 : i64
  %2 = eq %1, 0 : i64
  return %2
}
function @nz_small(x=%0:i32) -> bool vars 3 cold {
entry:
  %1 = neg %0 : i32
  %2 = eq %1, 0 : i32
  return %2
}
function @nz_sign(x=%0:i64) -> i64 vars 3 cold {
entry:
  %1 = neg %0 : i64
  %2 = ge %1, 0 : i64
  branch %2, yes, no
yes:
  return %1
no:
  return 7
}
function @nz_join(x=%0:i32, take=%1:bool) -> bool vars 5 cold {
entry:
  branch %1, flip, join
flip:
  %2 = sub %0, 1 : i32
  jump join
join:
  %3 = phi [%0, entry], [%2, flip] : i32
  %4 = lt %3, 0 : i32
  return %4
}
function @nz_loop(n=%0:i64) -> i64 vars 6 {
entry:
  jump head
head:
  %1 = phi [%0, entry], [%4, latch] : i64
  %2 = ge %1, 0 : i64
  branch %2, body, done
body:
  %3 = eq %1, 7 : i64
  branch %3, esc, latch
esc:
  jump done
latch:
  %4 = sub %1, 1 : i64
  jump head
done:
  %5 = phi [%1, head], [100, esc] : i64
  return %5
}"]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    (for [name (array "nz_pick" "nz_branch" "nz_eq")]
      (test.assert-i64-eq
        (unit-fn-op-count (& u) name mir_obj.mir-op-neg)
        1
        "neg")
      (test.assert-i64-eq
        (unit-fn-op-count (& u) name mir_obj.mir-op-test-rr)
        0
        "uses neg flags"))
    (test.assert-i64-eq
      (unit-fn-cc (& u) "nz_set" mir_obj.mir-op-setcc)
      9
      "swapped >= uses NS")
    (test.assert-i64-eq (unit-fn-cc (& u) "nz_eq" mir_obj.mir-op-setcc) 4 "ZF")
    (test.assert-i64-eq
      (unit-fn-zero-mov-ok (& u) "nz_pick")
      0
      "select preserves ZF")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "nz_small" mir_obj.mir-op-test-rr)
      1
      "negq cannot supply a narrow zero test")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "nz_sign" mir_obj.mir-op-test-rr)
      1
      "keep the signed test after neg")
    (test.assert-i64-eq
      (unit-fn-cc (& u) "nz_join" mir_obj.mir-op-setcc)
      12
      "join tests its own value")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "nz_loop" mir_obj.mir-op-dec)
      1
      "decrement on back edge")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "nz_loop" mir_obj.mir-op-test-rr)
      1
      "entry tests n, duplicated compare uses SF"))
  (assert-exit-code
    "(define (flip [x : i64]) (:cold) : bool (>= (neg x) 0))
(define (pick [x : i64] [y : i64]) (:cold) : i64 (if (!= (neg x) 0) y 0))
(define (below [x : i64]) (:cold) : bool (< (- x 1) 0))
(define (join [x : i64] [take : bool]) (:cold) : bool
  (< (if take (neg x) x) 0))
(define (scan [n : i64]) : i64
  (let [i : i64 n]
    (while (>= i 0)
      (if (= i 7) (return 100) unit)
      (set! i (- i 1)))
    i))
(define (main) : i64
  (let [lo : i64 -9223372036854775808]
    (if (flip lo) (return 1) unit)
    (if (flip 0) unit (return 2))
    (if (flip -1) unit (return 3))
    (if (flip 1) (return 4) unit)
    (if (!= (pick lo 7) 7) (return 5) unit)
    (if (!= (pick 0 7) 0) (return 6) unit)
    (if (join lo true) unit (return 7))
    (if (join -1 false) unit (return 8))
    (if (join -1 true) (return 9) unit)
    (if (join 1 false) (return 10) unit)
    (if (join 1 true) unit (return 11))
    (if (!= (scan 2) -1) (return 12) unit)
    (if (!= (scan 9) 100) (return 13) unit)
    (if (!= (scan lo) lo) (return 14) unit)
    (if (below lo) (return 15) unit)
    (if (below 0) unit (return 16))
    0))
"
    "0|"))

;; The values live through a lone call that clobbers every caller-saved GP
;; register, on a side path before a loop, are carried through stack temps on
;; that path alone: the loop keeps them in caller-saved registers, with no
;; callee-saved pushes, and the call's block stores and reloads each.
(test
  mir-cold-call-carries-values-on-its-own-edge
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @grow symbol \"grow\" : (-> unit) abi c
function @cc_ins(k=%0:i64, v=%1:i64, w=%2:i64) -> i64 vars 9 cold {
entry:
  %3 = lt %0, 3 : i64
  branch %3, slow, bypass
slow:
  %4 = call grow() : unit
  jump join
bypass:
  jump join
join:
  %5 = add %1, %2 : i64
  jump loop
loop:
  %6 = phi [0, join], [%7, loop] : i64
  %7 = add %6, %5 : i64
  %8 = lt %7, %0 : i64
  branch %8, loop, exit
exit:
  return %7
}"]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    [shape : MirFnShape (unit-fn-shape (& u) "cc_ins")]
    (test.assert-true shape.found "cc_ins emits via MIR")
    (test.assert-i64-eq shape.pushes 0 "no callee-saved homes")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "cc_ins" mir_obj.mir-op-store-r)
      3
      "k, v and w stored on the call's edge")))

;; `spin` swaps two values around its back edge, and its exit `out` lies above
;; it: neither arm of its test follows it. Whichever arm takes the `jmp`, the
;; back edge must enter the block that makes the swap's moves, not the loop's
;; head below them. The moves lie before the head, so nothing else shows it.
(test
  mir-back-edge-jump-keeps-its-phi-moves
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @note(x=%0:i64) -> i64 vars 3 cold {
entry:
  %1 = mul %0, 3 : i64
  %2 = bit_xor %1, 5 : i64
  return %2
}
function @spin(n=%0:i64, p=%1:i64, q=%2:i64) -> i64 vars 20 {
entry:
  %3 = lt 0, %0 : i64
  branch %3, pre, out
pre:
  jump loop
loop:
  %4 = phi [%1, pre], [%5, loop] : i64
  %5 = phi [%2, pre], [%9, loop] : i64
  %6 = phi [0, pre], [%10, loop] : i64
  %7 = phi [0, pre], [%11, loop] : i64
  %8 = call note(%4) : i64
  %9 = add %4, %5 : i64
  %10 = add %6, %8 : i64
  %11 = add %7, 1 : i64
  %12 = lt %11, %0 : i64
  branch %12, loop, out
out:
  %13 = phi [0, entry], [%10, loop] : i64
  %14 = add %13, 1000 : i64
  %15 = gt %0, 3 : i64
  branch %15, big, small
big:
  %16 = mul %14, 7 : i64
  jump join
small:
  %17 = add %14, 11 : i64
  jump join
join:
  %18 = phi [%16, big], [%17, small] : i64
  %19 = add %18, %0 : i64
  return %19
}"]
    [body
      "entry:
  %0 = call spin(9, 0, 1) : i64
  %1 = mod %0, 251 : i64
  return %1"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (ir-exec-unit (& text) target 2)]
        (test.assert-i64-eq
          (unit-back-edges (& u) "spin").moves
          1
          "the back edge enters at its moves")))
    (when
      (cfg linux true false)
      (test.assert-true
        (string.eq (& (ir-build-run (& text) (& body))) "118|")
        "the values swap on every trip"))))

;; A `jmp` into a block of at most a comparison or an add and its branch or
;; jump lowers that block again in its place, and a back edge that falls
;; nowhere takes the `jcc`: either way no `jmp` goes back. `scan` cannot rotate
;; (`esc` leaves from inside it), so its latch tests again; `seek` rotates
;; to a bottom test whose exit `out` does not follow it. `last` is a loss, not a
;; matter of order: neither arm of `body` follows it, so besides the `jcc` of
;; the likelier arm, straight to `merge`, its rare arm with a move takes one
;; `jmp` back. A copy of `merge` in its place had none.
(test
  mir-copies-small-jump-targets-and-branches-back
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @scan(n=%0 : i64) -> i64 vars 9 {
entry:
  jump head
head:
  %1 = phi [0, entry], [%6, latch] : i64
  %2 = phi [0, entry], [%7, latch] : i64
  %3 = lt %1, %0 : i64
  branch %3, body, done
body:
  %4 = eq %1, 7 : i64
  branch %4, esc, latch
esc:
  %5 = add %2, 100 : i64
  jump done
latch:
  %6 = add %1, 1 : i64
  %7 = add %2, %1 : i64
  jump head
done:
  %8 = phi [%2, head], [%5, esc] : i64
  return %8
}
function @seek(n=%0 : i64) -> i64 vars 7 {
entry:
  %1 = lt %0, 0 : i64
  branch %1, mid, head
head:
  %2 = phi [0, entry], [%4, body] : i64
  %3 = eq %2, %0 : i64
  branch %3, out, body
body:
  %4 = add %2, 1 : i64
  jump head
mid:
  %5 = add %0, 9 : i64
  return %5
out:
  %6 = add %2, 3 : i64
  return %6
}
function @last(n=%0 : i64) -> i64 vars 7 {
entry:
  jump body
body:
  %1 = phi [0, entry], [%5, merge] : i64
  %2 = phi [-1, entry], [%4, merge] : i64
  %3 = eq %1, %0 : i64
  branch %3, merge, skip
skip:
  jump merge
merge:
  %4 = phi [%1, body], [%2, skip] : i64
  %5 = add %1, 1 : i64
  %6 = lt %5, 9 : i64
  branch %6, body, out
out:
  return %4
}"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (ir-exec-unit (& text) target 1)]
        (for [name (array "scan" "seek" "last")]
          (let
            [e : MirBackEdges (unit-back-edges (& u) name)]
            (test.assert-true e.found "the loop function emits via -O1 MIR")
            (test.assert-i64-eq
              e.jmp
              (if (string.eq name "last")
                1
                0)
              "a jmp goes back only from the rare arm of last")
            (test.assert-true (>= e.jcc 1) "the back edge is a jcc")))
        (test.assert-i64-eq
          (unit-back-edges (& u) "last").cc
          5
          "the likelier arm takes the jcc back")))))

;; A load read once through a same-width Cast is the `xor` operand in memory.
(test
  mir-alu-takes-a-cast-load-in-memory
  (let
    [src
      "(define (mix [h : u64] [v : u64]) : u64 (* (bit-xor h v) 1099511628211))
(define (at [p : (Ptr i64)] [i : i64]) : i64 (unsafe (ptr-read (ptr-offset p i))))
(define (sum [ks : (Ptr i64)] [vs : (Ptr i64)] [n : i64] [acc : u64]) (:cold) : u64
  (let [i : i64 0] [h : u64 acc]
    (while (< i n)
      (set! h (mix h (cast (at ks i) : u64)))
      (set! h (mix h (cast (at vs i) : u64)))
      (set! i (+ i 1)))
    h))
(define (main) : i64
  (let [p : (Array i64 8) (array 3 1 4 1 5 9 2 6)]
       [q : (Ptr i64) (unsafe (ptr-cast (ptr-addr-of p) : (Ptr i64)))]
    (cast (% (sum q q 8 7) 251) : i64)))
"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    (test.assert-true (>= (unit-fn-frame (& u) "_sum") 0) "sum uses MIR")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "_sum" mir_obj.mir-op-alu-rm)
      2
      "each xor reads its operand in memory")
    (assert-exit-code (& src) "234|")))

;; A bool constant moved into the return register for a copied return needs
;; no `movzbl`: it fits in the low byte.
(test
  mir-bool-return-skips-a-known-zero-extension
  (let
    [text
      "function @flag(x=%0 : i64, n=%1 : i64) -> bool vars 7 cold {
entry:
  jump head
head:
  %2 = phi [0, entry], [%4, next] : i64
  %3 = eq %2, %0 : i64
  branch %3, out, next
next:
  %4 = add %2, 1 : i64
  %5 = lt %4, %1 : i64
  branch %5, head, out
out:
  %6 = phi [false, head], [true, next] : bool
  return %6
}"]
    [body
      "entry:
  %0 = call flag(3, 2) : bool
  %1 = call flag(3, 9) : bool
  %2 = cast %0 : bool to i64
  %3 = cast %1 : bool to i64
  %4 = mul %3, 2 : i64
  %5 = add %2, %4 : i64
  return %5"]
    [u (ir-exec-unit (& text) (be_state.CompilerBackendTarget.Linux) 2)]
    [mir-out (ir-build-run (& text) (& body))]
    (test.assert-true (>= (unit-fn-frame (& u) "flag") 0) "flag uses MIR")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "flag" mir_obj.mir-op-mov-zx)
      0
      "no movzbl")
    (when
      (cfg linux true false)
      (test.assert-true (string.eq (& mir-out) "1|") "program exit code"))))

;; The switch index `%4` is set again each round before the loop reads it, so
;; nothing reads its register after the dispatch, which rebases it in place
;; (`dec`) rather than in a copy.
(test
  mir-switch-rebases-an-index-dead-around-the-loop
  (let
    [text
      "function @hop(x=%0 : i64, n=%1 : i64) -> i64 vars 12 cold {
entry:
  jump head
head:
  %2 = phi [0, entry], [%9, next] : i64
  %3 = phi [0, entry], [%8, next] : i64
  %4 = add %2, %0 : i64
  %5 = lt %2, %1 : i64
  branch %5, body, out
body:
  switch %4 base 1 [1:a, 2:b, 3:c] default d : i64
a:
  %6 = add %3, 3 : i64
  jump next
b:
  %7 = mul %3, 5 : i64
  jump next
c:
  %10 = sub %3, 7 : i64
  jump next
d:
  %11 = add %3, 1 : i64
  jump next
next:
  %8 = phi [%6, a], [%7, b], [%10, c], [%11, d] : i64
  %9 = add %2, 1 : i64
  jump head
out:
  return %3
}"]
    [body "entry:\n  %0 = call hop(1, 9) : i64\n  return %0"]
    [u (ir-exec-unit (& text) (be_state.CompilerBackendTarget.Linux) 2)]
    [mir-out (ir-build-run (& text) (& body))]
    (test.assert-true (>= (unit-fn-frame (& u) "hop") 0) "hop uses MIR")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "hop" mir_obj.mir-op-mov-rr)
      1
      "the only copy is the result into %rax, not the index")
    (when
      (cfg linux true false)
      (test.assert-true (string.eq (& mir-out) "14|") "program exit code"))))

;; A bounds check compares the loaded length in memory past a Cast of the
;; index that keeps its register.
(test
  mir-bounds-check-compares-a-cast-length-in-memory
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @rd(s=%0:(Ptr i64), i=%1:i64) -> u8 vars 9 cold {
entry:
  %2 = gep %0, 1 : i64
  %3 = load %0 : u64
  %4 = load %2 : i64
  %5 = cast %1 : i64 to u64
  %6 = cast %4 : i64 to u64
  bounds_check %5, %6 message \"ok\"
  %7 = gep %3, %1 : u8
  %8 = load %7 : u8
  return %8
}"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (ir-exec-unit (& text) target 2)]
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "rd" mir_obj.mir-op-cmp-mr)
          1
          "the length is compared in memory")))))

;; A one-use bool `not` feeding a branch or a select is folded into the
;; inverted condition: `test` the bool and `je`/`cmove`, no `xor $1`.
(test
  mir-bool-not-folds-into-branch-and-select
  (let
    [text
      "function @flip(f=%0 : bool, x=%1 : i64, y=%2 : i64) -> i64 vars 7 cold {
entry:
  %3 = not %0 : bool
  branch %3, a, b
a:
  %4 = sub %1, %2 : i64
  return %4
b:
  %5 = not %0 : bool
  %6 = select %5, %1, %2 lanes 0 : i64
  return %6
}"]
    [body
      "entry:
  %0 = call flip(true, 9, 4) : i64
  %1 = call flip(false, 9, 4) : i64
  %2 = mul %1, 10 : i64
  %3 = add %0, %2 : i64
  return %3"]
    [u (ir-exec-unit (& text) (be_state.CompilerBackendTarget.Linux) 2)]
    [mir-out (ir-build-run (& text) (& body))]
    (test.assert-true (>= (unit-fn-frame (& u) "flip") 0) "flip uses MIR")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "flip" mir_obj.mir-op-alu-ri)
      0
      "no `xor $1` materialises a `not`")
    (when
      (cfg linux true false)
      (test.assert-true (string.eq (& mir-out) "54|") "program exit code"))))

;; A spilled result is computed in the register of an operand that dies
;; there, not in a scratch copy of it: every register holds a load, and `%3`
;; lives across the call in the frame while `%0` dies at it.
(test
  mir-spilled-result-reuses-a-dying-operand-register
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @g symbol \"g\" : (-> i64 i64) abi c
function @mix(a=%0 : i64, p=%1 : (Ptr i64)) -> i64 vars 100 cold {
entry:
  %10 = gep %1, 0 : i64
  %30 = load %10 : i64
  %11 = gep %1, 1 : i64
  %31 = load %11 : i64
  %12 = gep %1, 2 : i64
  %32 = load %12 : i64
  %13 = gep %1, 3 : i64
  %33 = load %13 : i64
  %14 = gep %1, 4 : i64
  %34 = load %14 : i64
  %15 = gep %1, 5 : i64
  %35 = load %15 : i64
  %16 = gep %1, 6 : i64
  %36 = load %16 : i64
  %17 = gep %1, 7 : i64
  %37 = load %17 : i64
  %18 = gep %1, 8 : i64
  %38 = load %18 : i64
  %19 = gep %1, 9 : i64
  %39 = load %19 : i64
  %20 = gep %1, 10 : i64
  %40 = load %20 : i64
  %21 = gep %1, 11 : i64
  %41 = load %21 : i64
  %51 = mul %30, %31 : i64
  %52 = mul %51, %32 : i64
  %53 = mul %52, %33 : i64
  %54 = mul %53, %34 : i64
  %55 = mul %54, %35 : i64
  %56 = mul %55, %36 : i64
  %57 = mul %56, %37 : i64
  %58 = mul %57, %38 : i64
  %59 = mul %58, %39 : i64
  %60 = mul %59, %40 : i64
  %61 = mul %60, %41 : i64
  %2 = shr %0, 29 : i64
  %3 = bit_xor %0, %2 : i64
  %5 = call g(%61) : i64
  %4 = add %5, %3 : i64
  %80 = add %4, %30 : i64
  %81 = add %80, %31 : i64
  %82 = add %81, %32 : i64
  %83 = add %82, %33 : i64
  return %83
}"]
    [u (ir-exec-unit (& text) (be_state.CompilerBackendTarget.Linux) 2)]
    (test.assert-true (>= (unit-fn-frame (& u) "mix") 0) "mix uses MIR")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "mix" mir_obj.mir-op-mov-rr)
      3
      "no scratch copy of the dying operand")))

;; A value a load or a mask already extended is not extended again: the u32
;; load `%2` is read by a Cast in a later block, and the 31-bit mask `%5` by
;; an i32 Cast.
(test
  mir-skips-extending-loaded-and-masked-values
  (let
    [text
      "function @ext(p=%0 : (Ptr u32), n=%1 : i64) -> i64 vars 10 cold {
entry:
  %2 = load %0 : u32
  %3 = eq %2, 7 : u32
  branch %3, a, b
a:
  %4 = cast %2 : u32 to u64
  %9 = cast %4 : u64 to i64
  %5 = bit_and %9, 1023 : i64
  %6 = cast %5 : i32 to i64
  %7 = add %6, %1 : i64
  return %7
b:
  return %1
}"]
    [u (ir-exec-unit (& text) (be_state.CompilerBackendTarget.Linux) 2)]
    (test.assert-true (>= (unit-fn-frame (& u) "ext") 0) "ext uses MIR")
    (test.assert-i64-eq
      (unit-fn-width-count (& u) "ext" mir_obj.mir-op-mov-rr 4)
      0
      "no `movl` zero extension")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "ext" mir_obj.mir-op-mov-sx)
      0
      "no `movslq` sign extension")))

;; A length compared through a same-width Cast past a Cast of the other side
;; into its own register is the memory operand of the compare.
(test
  mir-compare-reads-a-cast-load-past-a-free-cast
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @fits(s=%0 : (Ptr i64), n=%1 : i64) -> i64 vars 7 cold {
entry:
  %2 = gep %0, 1 : i64
  %3 = load %2 : i64
  %4 = cast %3 : i64 to u64
  %5 = cast %1 : i64 to u64
  %6 = le %5, %4 : u64
  branch %6, ok, bad
ok:
  return 1
bad:
  return 0
}"]
    [u (ir-exec-unit (& text) (be_state.CompilerBackendTarget.Linux) 2)]
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "fits" mir_obj.mir-op-cmp-mr)
      1
      "the length is compared in memory")))

;; A load folded past two free Casts would end its select past `fuse-span`:
;; the scratch of `[load, select)` is `%75`'s home, which only the select
;; writes, so its constant arms share one register and `sel` falls back. The
;; second free Cast lowers on its own, and so does the select.
(test
  mir-load-fold-stays-within-the-scratch-span
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @g symbol \"g\" : (-> i64 i64 i64 i64 i64 i64 i64) abi c
function @sel(p=%0 : (Ptr i64), q=%1 : (Ptr u32), a=%2 : i64, c=%3 : i64) -> i64 vars 100 cold {
entry:
  %10 = gep %0, 0 : i64
  %30 = load %10 : i64
  %11 = gep %0, 1 : i64
  %31 = load %11 : i64
  %12 = gep %0, 2 : i64
  %32 = load %12 : i64
  %13 = gep %0, 3 : i64
  %33 = load %13 : i64
  %14 = gep %0, 4 : i64
  %34 = load %14 : i64
  %15 = gep %0, 5 : i64
  %35 = load %15 : i64
  %16 = gep %0, 6 : i64
  %36 = load %16 : i64
  %37 = mul %35, %36 : i64
  store_ptr %0, %37 : i64
  %70 = load %1 : u32
  %71 = cast %2 : i64 to u64
  %72 = cast %70 : u32 to u64
  %73 = cast %3 : i64 to u64
  %74 = lt %72, 7 : u64
  %75 = select %74, 3, 5 lanes 0 : i64
  %95 = call g(%30, %31, %32, %75, %33, %34) : i64
  %76 = cast %71 : u64 to i64
  %77 = cast %73 : u64 to i64
  %80 = add %76, %77 : i64
  %91 = load %1 : u32
  %92 = cast %91 : u32 to i64
  %93 = add %80, %92 : i64
  %94 = add %93, %95 : i64
  return %94
}"]
    [u (ir-exec-unit (& text) (be_state.CompilerBackendTarget.Linux) 2)]
    (test.assert-true (>= (unit-fn-frame (& u) "sel") 0) "sel uses MIR")))

;; Jumps and branches into the block that returns of the MIR function of `u`
;; whose symbol contains `needle`: backward ones in `jmp`, forward ones in
;; `jcc`.
(define (unit-ret-entries [u : (& mir_obj.MirObjectUnit)] [needle : (& str)]) : MirBackEdges
  (let
    [e : MirBackEdges (MirBackEdges false 0 0 -1 0)]
    (for [fi (iterator.range 0 u.fn-units.len)]
      (let
        [fu (& (array-ref u.fn-units.slots fi))]
        [rb : i64 -1]
        (when
          (string.contains (& fu.symbol) needle)
          (set! e.found true)
          (for [pass (iterator.range 0 2)]
            (for [bi (iterator.range 0 fu.block-count)]
              (let
                [k : i64 (+ fu.block-start bi)]
                [lo : i64 (array-ref u.fn-block-starts.slots k)]
                [hi : i64
                  (if (< (+ bi 1) fu.block-count)
                    (array-ref u.fn-block-starts.slots (+ k 1))
                    (+ fu.instr-start fu.instr-len))]
                (for [ii (iterator.range lo hi)]
                  (let
                    [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots ii)]
                    [op : i64 (cast ins.op : i64)]
                    (when
                      (and (= pass 0) (= op mir_obj.mir-op-ret))
                      (set! rb bi))
                    (when
                      (and
                        (= pass 1)
                        (or (= op mir_obj.mir-op-jmp) (= op mir_obj.mir-op-jcc))
                        (= ins.imm rb))
                      (if (<= ins.imm bi)
                        (+= e.jmp 1)
                        (+= e.jcc 1)))))))))))
    e))

;; Placement after a branch: `alt`'s first loop exits past the second, which
;; moves out of line, so the first falls into `done` and only the second's
;; exit jumps there (back). `scan`'s loop test copies into its latch past its
;; Phis and a `mov`. `pick`'s skip edge into `exit` keeps its move in line and
;; copies `exit`'s test instead of a trampoline that jumps back.
(test
  mir-places-alternate-loops-and-copies-tests
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @alt(n=%0 : i64, f=%1 : i64) -> i64 vars 10 {
entry:
  %2 = lt %1, 1 : i64
  branch %2, fast, slow
fast:
  %3 = phi [0, entry], [%4, fast] : i64
  %4 = add %3, 1 : i64
  %5 = lt %4, %0 : i64
  branch %5, fast, done
slow:
  %6 = phi [0, entry], [%7, slow] : i64
  %7 = add %6, 2 : i64
  %8 = lt %7, %0 : i64
  branch %8, slow, done
done:
  %9 = mul %0, 3 : i64
  return %9
}
function @scan(n=%0 : i64, k=%1 : i64) -> i64 vars 11 {
entry:
  jump head
head:
  %2 = phi [0, entry], [%7, latch] : i64
  %3 = phi [0, entry], [%8, latch] : i64
  %4 = mov %0 : i64
  %5 = lt %2, %4 : i64
  branch %5, body, done
body:
  %6 = eq %2, %1 : i64
  branch %6, esc, latch
esc:
  %9 = add %3, 100 : i64
  jump done
latch:
  %7 = add %2, 1 : i64
  %8 = add %3, %2 : i64
  jump head
done:
  %10 = phi [%3, head], [%9, esc] : i64
  return %10
}
function @pick(n=%0 : i64, k=%1 : i64) -> i64 vars 10 {
entry:
  %2 = lt 0, %0 : i64
  branch %2, pre, exit
pre:
  jump loop
loop:
  %3 = phi [0, pre], [%4, loop] : i64
  %4 = add %3, 8 : i64
  %5 = lt %4, %0 : i64
  branch %5, loop, exit
exit:
  %6 = phi [0, entry], [%4, loop] : i64
  %7 = lt %6, %1 : i64
  branch %7, tail, out
tail:
  %8 = mul %6, %1 : i64
  return %8
out:
  return %6
}"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (ir-exec-unit (& text) target 1)]
        [alt : MirBackEdges (unit-ret-entries (& u) "alt")]
        [scan : MirBackEdges (unit-back-edges (& u) "scan")]
        [pick : MirBackEdges (unit-back-edges (& u) "pick")]
        (test.assert-true alt.found "alt emits via -O1 MIR")
        (test.assert-i64-eq alt.jcc 0 "the first loop falls into done")
        (test.assert-i64-eq alt.jmp 1 "the second loop jumps back to done")
        (test.assert-true scan.found "scan emits via -O1 MIR")
        (test.assert-i64-eq scan.jmp 0 "scan's latch tests again itself")
        (test.assert-true pick.found "pick emits via -O1 MIR")
        (test.assert-i64-eq pick.jmp 0 "no trampoline jumps back into exit")))))

;; The two comparisons leave on opposite arms. Both exits set the flag
;; before its test, and the store and return still need the same flag.
(test
  mir-literal-phi-exits-keep-loop-fallthrough
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @scan(a=%0:i64, b=%1:i64, n=%2:i64, out=%3:(Ptr bool), end=%4:bool) -> bool vars 11 {
entry:
  jump head
head:
  %5 = phi [0, entry], [%8, latch] : i64
  %6 = eq %5, %0 : i64
  branch %6, exit, next
next:
  %7 = ne %5, %1 : i64
  branch %7, latch, exit
latch:
  %8 = add %5, 1 : i64
  %9 = lt %8, %2 : i64
  branch %9, head, exit
exit:
  %10 = phi [true, head], [true, next], [false, latch] : bool
  branch %10, hit, done
hit:
  store_ptr %3, %10 : bool
  jump done
done:
  return %10
}"]
    [dynamic (string.replace (string.copy (& text)) "false, latch" "%4, latch")]
    [cold (string.replace (string.copy (& text)) "vars 11 {" "vars 11 cold {")]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (ir-unit (& text) target 2 true)]
        [exits : i64 0]
        (test.assert-i64-eq u.fn-units.len 1 "scan uses MIR")
        (for [ins (& u.fn-instrs)]
          (when
            (= (cast ins.op : i64) mir_obj.mir-op-jcc)
            (test.assert-i64-eq
              (cast ins.cc : i64)
              4
              "only equality leaves the loop")
            (let
              [at : i64 (array-ref u.fn-block-starts.slots ins.imm)]
              [move (& (array-ref u.fn-instrs.slots at))]
              (test.assert-i64-eq
                (cast move.op : i64)
                mir_obj.mir-op-mov-ri
                "exit sets its Phi")
              (test.assert-i64-eq move.imm 1 "each hit sets true")
              (test.assert-true
                (any? [use (& u.fn-instrs)]
                  (and
                    (= (cast use.op : i64) mir_obj.mir-op-store-r)
                    (= (cast use.width : i64) 1)
                    (= use.src2 move.dst)))
                "the store after the test reads the exit flag"))
            (+= exits 1)
            (when (= exits 2) (break))))
        (test.assert-i64-eq exits 2 "both tests branch to exit moves"))
      (test.assert-i64-eq
        (unit-fn-cc
          (& (ir-unit (& dynamic) target 2 true))
          "scan"
          mir_obj.mir-op-jcc)
        5
        "a nonliteral Phi input keeps the exit inline")
      (test.assert-i64-eq
        (unit-fn-cc
          (& (ir-unit (& cold) target 2 true))
          "scan"
          mir_obj.mir-op-jcc)
        5
        "cold functions retain inline moves")
      (test.assert-i64-eq
        (unit-fn-cc
          (& (ir-unit (& text) target 3 true))
          "scan"
          mir_obj.mir-op-jcc)
        5
        "-Os retains inline moves")
      (test.assert-i64-eq
        (unit-fn-cc
          (& (ir-debug-unit (& text) target 2 true true))
          "scan"
          mir_obj.mir-op-jcc)
        5
        "debug moves stay with their source row"))))

;; Follow both paths through the single-function MIR. Distinct block numbers
;; can name the same instruction, including the trampoline's own first move.
(define (check-phi-return
  [text : (& str)]
  [win? : bool]
  [on-false : i64]
  [on-true : i64]
  [safe? : bool]) : unit
  (let
    [target
      (if win?
        (be_state.CompilerBackendTarget.Windows)
        (be_state.CompilerBackendTarget.Linux))]
    [u (ir-unit text target 2 true)]
    [arg (mir_leaf.pick win? mir_leaf.r-rcx abi.compiler-reg-id-rdi)]
    (test.assert-i64-eq u.fn-units.len 1 "expected one MIR function")
    (for [c (iterator.range 0 2)]
      (let
        [regs (make-array i64 16)]
        [pc : i64 0]
        [stored : i64 -1]
        [zero? false]
        [tests : i64 0]
        [result : i64 -1]
        (set! (array-ref regs arg) c)
        (for [_ (iterator.range 0 u.fn-instrs.len)]
          (let
            [ins (& (array-ref u.fn-instrs.slots pc))]
            [op (cast ins.op : i64)]
            [cc (cast ins.cc : i64)]
            (+= pc 1)
            (cond
              [(= op mir_obj.mir-op-mov-ri)
                (set! (array-ref regs (cast ins.dst : i64)) ins.imm)]
              [(= op mir_obj.mir-op-store-r)
                (set! stored (array-ref regs (cast ins.src2 : i64)))]
              [(= op mir_obj.mir-op-test-rr)
                (+= tests 1)
                (let
                  [a (array-ref regs (cast ins.src1 : i64))]
                  [b (array-ref regs (cast ins.src2 : i64))]
                  (set! zero? (= (bit-and a b) 0)))]
              [(= op mir_obj.mir-op-jcc)
                (test.assert-true
                  (or (= cc 4) (= cc 5))
                  "expected equality test")
                (when
                  (= zero? (= cc 4))
                  (set! pc (array-ref u.fn-block-starts.slots ins.imm)))]
              [(= op mir_obj.mir-op-jmp)
                (set! pc (array-ref u.fn-block-starts.slots ins.imm))]
              [(= op mir_obj.mir-op-ret)
                (set! result (array-ref regs mir_leaf.r-rax))
                (break)]
              [else (io.panic "unexpected Phi return instruction")])))
        (test.assert-i64-eq result (- 1 c) "Phi edge must reach its return")
        (test.assert-i64-eq
          stored
          (mir_leaf.pick (= c 1) on-true on-false)
          "Phi edge store")
        (when
          (and safe? (= c 1))
          (test.assert-i64-eq
            tests
            2
            "lost: the edge no longer decides the test of a join outside loops"))))))

(test
  mir-literal-phi-trampolines-reach-emitted-returns
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @check(c=%0:bool, p=%1:(Ptr bool)) -> i64 vars 4 {
entry:
  branch %0, join, next
next:
  store_ptr %1, %0 : bool
  jump join
join:
  %2 = phi [false, entry], [true, next] : bool
  branch %2, yes, via
via:
  jump no
yes:
  return 1
no:
  return 0
}"]
    ;; With moves on both arms even the original layout needs a trampoline.
    [both
      (string.replace
        (string.copy (& text))
        "store_ptr %1, %0"
        "%3 = phi [true, entry] : bool\n  store_ptr %1, %3")]
    ;; The store prevents threading past the first copy to the second.
    [nested
      (string.replace
        (string.copy (& both))
        "branch %2"
        "store_ptr %1, %2 : bool\n  jump inner\ninner:\n  branch %2")]
    [safe
      (string.replace
        (string.copy (& text))
        "yes:\n  return 1\nno:\n  return 0"
        "no:\n  return 0\nyes:\n  return 1")]
    (for [win? (array false true)]
      (check-phi-return (& text) win? 0 -1 false)
      (check-phi-return (& both) win? 1 -1 false)
      (check-phi-return (& nested) win? 1 0 false)
      (check-phi-return (& safe) win? 0 -1 true))))

;; A frame address every use of which is the address of a load or constant
;; `gep` is no register value: each address is taken again in each block, and
;; reads off %rsp need no `lea`. Only the call argument takes one.
(test
  mir-frame-addresses-only-loads-take-need-no-lea
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @see symbol \"see\" : (-> (Ptr i64) i64) abi c
function @reread(x=%0:i64) -> i64 vars 12 {
entry:
  %3 = addr_of %2 storage 2 : i64
  store_ptr %3, %0 : i64
  %4 = call see(%3) : i64
  %5 = addr_of %2 storage 2 : i64
  %6 = gep %5, 1 : i64
  %7 = load %6 : i64
  %8 = lt 0, %7 : i64
  branch %8, more, done
more:
  %9 = addr_of %2 storage 2 : i64
  %10 = load %9 : i64
  return %10
done:
  return %4
}"]
    [u (ir-exec-unit (& text) (be_state.CompilerBackendTarget.Linux) 2)]
    (test.assert-true (>= (unit-fn-frame (& u) "reread") 0) "reread uses MIR")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "reread" mir_obj.mir-op-lea-idx)
      1
      "only the call argument takes a `lea`")))

;; S1c: Gep on String, StrDesc, Bytes, Function, I64 and GlobalAddr bases
;; (const & Var offsets, closed/open ELF and Win64 COFF, plus runtime parity).
(test
  mir-gep-literal-const-and-global-bases
  (cbi.compiler-builtin-initialize-for-parse!)
  ;; Part A: I64 const, GlobalAddr Var-offset, and Function bases via IR text.
  (let
    [text
      "global @cell : i64 = 7
function @callee(x=%0:i64) -> i64 vars 2 cold {
entry:
  return %0
}
function @gep_i64_const() -> (Ptr u8) vars 2 cold {
entry:
  %0 = gep 0, 5 : u8
  return %0
}
function @gep_i64_var(i=%0:i64) -> (Ptr u8) vars 3 cold {
entry:
  %1 = gep 64, %0 : u8
  return %1
}
function @gep_gaddr_var(i=%0:i64) -> (Ptr i64) vars 3 cold {
entry:
  %1 = gep &@cell, %0 : i64
  return %1
}
function @gep_gaddr_load(i=%0:i64) -> i64 vars 4 cold {
entry:
  %1 = gep &@cell, %0 : i64
  %2 = load %1 : i64
  return %2
}
function @gep_fn_const() -> (Ptr u8) vars 2 cold {
entry:
  %0 = gep fn@callee, 8 : u8
  return %0
}
function @gep_fn_var(i=%0:i64) -> (Ptr u8) vars 3 cold {
entry:
  %1 = gep fn@callee, %0 : u8
  return %1
}"]
    [lea-sym : i64 mir_obj.mir-op-lea-sym]
    (for [lvl (iterator.range 1 3)]
      (for [k (iterator.range 0 3)]
        (let
          [u
            (ir-unit
              (& text)
              (if (= k 2)
                (be_state.CompilerBackendTarget.Windows)
                (be_state.CompilerBackendTarget.Linux))
              lvl
              (!= k 1))]
          [w4 : i64
            (if (= k 0)
              1
              0)]
          [w8 : i64
            (if (= k 0)
              0
              1)]
          (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))
          (for [name (array "gep_i64_const" "gep_i64_var")]
            (test.assert-i64-eq
              (unit-fn-op-count (& u) name lea-sym)
              0
              "I64 Gep base materializes with mov-ri, not lea-sym"))
          (for [name (array "gep_gaddr_var" "gep_fn_const" "gep_fn_var")]
            (test.assert-i64-eq
              (unit-fn-width-count (& u) name lea-sym 4)
              w4
              "closed ELF uses 4-byte lea-sym")
            (test.assert-i64-eq
              (unit-fn-width-count (& u) name lea-sym 8)
              w8
              "open ELF and Win64 use 8-byte lea-sym"))))))
  ;; Part B: String (non-empty & empty), StrDesc, and Bytes bases via IR builder.
  (let
    [pools (ast.ast-node-pool-reader-context-current)]
    [ps (profile_state.compiler-profile-state-new)]
    [hello-id (ir.compiler-ir-payload "hello")]
    [empty-id (ir.compiler-ir-payload "")]
    [bytes-id (ir.compiler-ir-payload "abcd")]
    [l0 (ir.compiler-ir-label "entry")]
    [mk-fn
      (lambda ([name : (& str)]
        [has-idx? : bool]
        [base : ir.CompilerIrValue]
        [off : ir.CompilerIrValue]
        [load? : bool]) : ir.CompilerIrFunction
        (let
          [pb
            (ir.compiler-ir-param-builder-with-capacity
              (if has-idx?
                1
                0))]
          [ib (ir.compiler-ir-instr-builder-with-capacity 3)]
          [bb (ir.compiler-ir-block-builder-with-capacity 1)]
          [gd : i64
            (if has-idx?
              1
              0)]
          (when
            has-idx?
            (ir.compiler-ir-param-builder-push!
              (&mut pb)
              (ir.CompilerIrParam.Param "i" (ast.AstType.I64) 0)))
          (ir.compiler-ir-instr-builder-push!
            (&mut ib)
            (ir.ir-gep gd base off (ast.AstType.U8)))
          (if load?
            (begin
              (ir.compiler-ir-instr-builder-push!
                (&mut ib)
                (ir.CompilerIrInstr.Load
                  (+ gd 1)
                  (ir.CompilerIrValue.Var gd)
                  (ast.AstType.U8)))
              (ir.compiler-ir-instr-builder-push!
                (&mut ib)
                (ir.CompilerIrInstr.Return
                  (ir.CompilerIrMaybeValue.Some
                    (ir.CompilerIrValue.Var (+ gd 1))))))
            (ir.compiler-ir-instr-builder-push!
              (&mut ib)
              (ir.CompilerIrInstr.Return
                (ir.CompilerIrMaybeValue.Some (ir.CompilerIrValue.Var gd)))))
          (ir.compiler-ir-block-builder-push!
            (&mut bb)
            (ir.CompilerIrBlock.Block
              l0
              (ir.compiler-ir-instr-builder-to-seq ib)))
          (ir.CompilerIrFunction.Function
            (ci.intern (string.copy name))
            (ir.compiler-ir-param-builder-to-seq pb)
            (if load?
              (ast.AstType.U8)
              (ast.AstType.I64))
            (+ gd 2)
            (ir.compiler-ir-block-builder-to-list bb)
            (ir.CompilerIrFunctionAbi.Ordinary)
            false)))]
    (for [k (iterator.range 0 3)]
      (let
        [fn-arr (__tl_make-array ir.CompilerIrFunction 8)]
        [target
          (if (= k 2)
            (be_state.CompilerBackendTarget.Windows)
            (be_state.CompilerBackendTarget.Linux))]
        [w4 : i64
          (if (= k 0)
            1
            0)]
        [w8 : i64
          (if (= k 0)
            0
            1)]
        (set!
          (array-ref fn-arr 0)
          (mk-fn
            "gep_str_const"
            false
            (ir.CompilerIrValue.String hello-id)
            (ir.CompilerIrValue.I64 2)
            false))
        (set!
          (array-ref fn-arr 1)
          (mk-fn
            "gep_str_load"
            false
            (ir.CompilerIrValue.String hello-id)
            (ir.CompilerIrValue.I64 1)
            true))
        (set!
          (array-ref fn-arr 2)
          (mk-fn
            "gep_str_var"
            true
            (ir.CompilerIrValue.String hello-id)
            (ir.CompilerIrValue.Var 0)
            false))
        (set!
          (array-ref fn-arr 3)
          (mk-fn
            "gep_empty_const"
            false
            (ir.CompilerIrValue.String empty-id)
            (ir.CompilerIrValue.I64 3)
            false))
        (set!
          (array-ref fn-arr 4)
          (mk-fn
            "gep_empty_var"
            true
            (ir.CompilerIrValue.String empty-id)
            (ir.CompilerIrValue.Var 0)
            false))
        (set!
          (array-ref fn-arr 5)
          (mk-fn
            "gep_sdesc_const"
            false
            (ir.CompilerIrValue.StrDesc hello-id)
            (ir.CompilerIrValue.I64 8)
            false))
        (set!
          (array-ref fn-arr 6)
          (mk-fn
            "gep_bytes_var"
            true
            (ir.CompilerIrValue.Bytes bytes-id)
            (ir.CompilerIrValue.Var 0)
            false))
        (set!
          (array-ref fn-arr 7)
          (mk-fn
            "main"
            false
            (ir.CompilerIrValue.I64 0)
            (ir.CompilerIrValue.I64 0)
            false))
        (let
          [bs-mir
            (be_state.compiler-backend-state-new
              (ci.intern-compat-state-capture-active))]
          [prog
            (ir.CompilerIrProgram.Program
              (ir.compiler-ir-global-seq-empty)
              (ir.CompilerIrFunctionSeq fn-arr 8)
              (ir.compiler-ir-extern-seq-empty)
              (ir.CompilerIrReturnStorageAuthority.None))]
          (be_state.compiler-backend-state-set-opt-level! bs-mir 2)
          (be_state.compiler-backend-state-set-closed-link! bs-mir (!= k 1))
          (let
            [u
              (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                bs-mir
                pools
                prog
                target
                (be_state.CompilerBackendMode.Scalar)
                (ir.compiler-source-spans-empty)
                true
                false
                ps)
                [(Ok u) u]
                [(Err _) (io.panic "literal gep mir emit failed")])]
            (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))
            (for [name
              (array
                "gep_str_const"
                "gep_str_var"
                "gep_sdesc_const"
                "gep_bytes_var")]
              (test.assert-i64-eq
                (unit-fn-width-count (& u) (& name) mir_obj.mir-op-lea-sym 4)
                w4
                (str_cat.str-cat (& name) ":w4"))
              (test.assert-i64-eq
                (unit-fn-width-count (& u) (& name) mir_obj.mir-op-lea-sym 8)
                w8
                (str_cat.str-cat (& name) ":w8")))
            (test.assert-i64-eq
              (unit-fn-op-count (& u) "gep_str_load" mir_obj.mir-op-lea-sym)
              0
              "fused String Gep+Load folds into RIP-relative load")
            (test.assert-i64-eq
              (unit-fn-rip-count (& u) "gep_str_load" mir_obj.mir-op-load)
              1
              "fused String Gep+Load emits one RIP-relative load")
            (for [name (array "gep_empty_const" "gep_empty_var")]
              (test.assert-i64-eq
                (unit-fn-op-count (& u) name mir_obj.mir-op-lea-sym)
                0
                "empty string Gep base uses mov-ri 0, not lea-sym")))))))
  ;; Part C: End-to-end build & run parity for Gep on I64 const & GlobalAddr.
  (let
    [run-text
      "global @cell : i64 = 7
function @gep_i64_const() -> i64 vars 2 cold {
entry:
  %0 = gep 0, 5 : u8
  return %0
}
function @gep_i64_var(i=%0:i64) -> i64 vars 3 cold {
entry:
  %1 = gep 64, %0 : u8
  return %1
}
function @gep_gaddr_load(i=%0:i64) -> i64 vars 4 cold {
entry:
  %1 = gep &@cell, %0 : i64
  %2 = load %1 : i64
  return %2
}"]
    [run-body
      "entry:
  %0 = call gep_i64_const() : i64
  %1 = call gep_i64_var(3) : i64
  %2 = call gep_gaddr_load(0) : i64
  %3 = add %0, %1 : i64
  %4 = add %3, %2 : i64
  return %4"]
    [mir-out (ir-build-run (& run-text) (& run-body))]
    (when
      (cfg linux true false)
      (test.assert-true
        (string.eq (& mir-out) "79|")
        "const/GlobalAddr Gep exit code"))))

;; S1d: dense switches whose arms jump to small Phi branch/return joins or
;; target small Phi merge blocks emit through MIR. Only in a loop do the arms
;; take copies of such a join. Outside loops that is a loss: `sw_ret` and
;; `sw_merge` had a copy with its own `ret` per arm (4 or more) and now `jmp`
;; to the one join, which saves space and costs each call that jump.
(test
  mir-switch-join-duplication-branch-return-merge
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @sw_branch(x=%0:i64, k=%1:i64) -> i64 vars 12 {
entry:
  switch %0 base 0 [0:a0, 1:a1, 2:a2, 3:a3] default def : i64
a0:
  %2 = add %1, 1 : i64
  jump join
a1:
  %3 = add %1, 2 : i64
  jump join
a2:
  %4 = add %1, 3 : i64
  jump join
a3:
  %5 = add %1, 4 : i64
  jump join
def:
  %6 = add %1, 5 : i64
  jump join
join:
  %7 = phi [%2, a0], [%3, a1], [%4, a2], [%5, a3], [%6, def] : i64
  %8 = lt %7, 10 : i64
  branch %8, small, big
small:
  %9 = mul %7, 2 : i64
  return %9
big:
  %10 = sub %7, 1 : i64
  return %10
}
function @sw_ret(x=%0:i64, k=%1:i64) -> i64 vars 10 {
entry:
  switch %0 base 0 [0:a0, 1:a1, 2:a2, 3:a3] default def : i64
a0:
  %2 = mul %1, 2 : i64
  jump join
a1:
  %3 = mul %1, 3 : i64
  jump join
a2:
  %4 = mul %1, 4 : i64
  jump join
a3:
  %5 = mul %1, 5 : i64
  jump join
def:
  %6 = mul %1, 6 : i64
  jump join
join:
  %7 = phi [%2, a0], [%3, a1], [%4, a2], [%5, a3], [%6, def] : i64
  %8 = add %7, 1 : i64
  return %8
}
function @sw_merge(x=%0:i64, k=%1:i64) -> i64 vars 12 {
entry:
  switch %0 base 0 [0:m0, 1:m1, 2:m2, 3:m3] default def : i64
m0:
  %2 = phi [10, entry] : i64
  %3 = add %2, %1 : i64
  jump join
m1:
  %4 = phi [20, entry] : i64
  %5 = add %4, %1 : i64
  jump join
m2:
  %6 = phi [30, entry] : i64
  %7 = add %6, %1 : i64
  jump join
m3:
  %8 = phi [40, entry] : i64
  %9 = add %8, %1 : i64
  jump join
def:
  jump join
join:
  %10 = phi [%3, m0], [%5, m1], [%7, m2], [%9, m3], [5, def] : i64
  %11 = add %10, 1 : i64
  return %11
}
function @sw_loop(x=%0:i64, k=%1:i64) -> i64 vars 12 {
entry:
  jump head
head:
  %2 = phi [%0, entry], [%9, join] : i64
  %3 = bit_and %2, 3 : i64
  switch %3 base 0 [0:a0, 1:a1, 2:a2, 3:a3] default def : i64
a0:
  %4 = mul %2, 3 : i64
  jump join
a1:
  %5 = mul %2, 5 : i64
  jump join
a2:
  %6 = mul %2, 7 : i64
  jump join
a3:
  %7 = mul %2, 9 : i64
  jump join
def:
  jump join
join:
  %8 = phi [%4, a0], [%5, a1], [%6, a2], [%7, a3], [%2, def] : i64
  %9 = add %8, 1 : i64
  %10 = lt %9, %1 : i64
  branch %10, head, out
out:
  return %9
}"]
    [body
      "entry:
  %0 = call sw_branch(0, 4) : i64
  %1 = call sw_branch(3, 8) : i64
  %2 = call sw_ret(2, 3) : i64
  %3 = call sw_ret(9, 2) : i64
  %4 = call sw_merge(1, 2) : i64
  %5 = call sw_merge(7, 2) : i64
  %6 = add %0, %1 : i64
  %7 = add %6, %2 : i64
  %8 = add %7, %3 : i64
  %9 = add %8, %4 : i64
  %10 = add %9, %5 : i64
  return %10"]
    (for [cfg-i (iterator.range 0 3)]
      (let
        [target
          (if (= cfg-i 2)
            (be_state.CompilerBackendTarget.Windows)
            (be_state.CompilerBackendTarget.Linux))]
        [lvl : i64
          (if (= cfg-i 0)
            1
            2)]
        [u (ir-exec-unit (& text) target lvl)]
        (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))
        (for [name (array "sw_branch" "sw_ret" "sw_merge" "sw_loop")]
          (test.assert-true
            (>= (unit-fn-frame (& u) (& name)) 0)
            "switch join functions must emit via MIR"))
        (test.assert-true
          (>= (unit-fn-op-count (& u) "sw_loop" mir_obj.mir-op-jcc) 5)
          "sw_loop duplicates its small Phi latch into switch arms")
        (for [name (array "sw_ret" "sw_merge")]
          (test.assert-i64-eq
            (unit-fn-op-count (& u) (& name) mir_obj.mir-op-ret)
            1
            "a join outside loops is not copied"))))
    (let
      [mir-out (ir-build-run (& text) (& body))]
      (when
        (cfg linux true false)
        (test.assert-true
          (string.eq (& mir-out) "76|")
          "switch join duplication exit code")))))

;; S1d: high register pressure at a dense switch (`sw-no-s1`), both with a
;; narrow dying index and with all usable GP registers live across the switch.
(test
  mir-switch-high-register-pressure-no-s1
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @sw_narrow_dead(tag=%0:i32, a=%1:i64, b=%2:i64, c=%3:i64, d=%4:i64, e=%5:i64) -> i64 vars 24 {
entry:
  %6 = add %1, 1 : i64
  %7 = add %2, 2 : i64
  %8 = add %3, 3 : i64
  %9 = add %4, 4 : i64
  %10 = add %5, 5 : i64
  %11 = add %6, %7 : i64
  %12 = add %8, %9 : i64
  %13 = add %10, %1 : i64
  switch %0 base 0 [0:c0, 1:c1, 2:c2, 3:c3] default def : i64
c0:
  %14 = add %6, %7 : i64
  jump done
c1:
  %15 = add %8, %9 : i64
  jump done
c2:
  %16 = add %10, %11 : i64
  jump done
c3:
  %17 = add %12, %13 : i64
  jump done
def:
  %18 = add %1, %5 : i64
  jump done
done:
  %19 = phi [%14, c0], [%15, c1], [%16, c2], [%17, c3], [%18, def] : i64
  %20 = add %19, %6 : i64
  %21 = add %20, %7 : i64
  %22 = add %21, %8 : i64
  %23 = add %22, %9 : i64
  return %23
}
function @sw_sat_live(tag=%0:i64, a=%1:i64, b=%2:i64, c=%3:i64, d=%4:i64, e=%5:i64) -> i64 vars 28 {
entry:
  %6 = add %1, 1 : i64
  %7 = add %2, 2 : i64
  %8 = add %3, 3 : i64
  %9 = add %4, 4 : i64
  %10 = add %5, 5 : i64
  %11 = add %6, 6 : i64
  %12 = add %7, 7 : i64
  %13 = add %8, 8 : i64
  switch %0 base 0 [0:c0, 1:c1, 2:c2, 3:c3] default def : i64
c0:
  %14 = add %0, %6 : i64
  jump done
c1:
  %15 = add %0, %7 : i64
  jump done
c2:
  %16 = add %0, %8 : i64
  jump done
c3:
  %17 = add %0, %9 : i64
  jump done
def:
  %18 = add %0, %10 : i64
  jump done
done:
  %19 = phi [%14, c0], [%15, c1], [%16, c2], [%17, c3], [%18, def] : i64
  %20 = add %19, %1 : i64
  %21 = add %20, %2 : i64
  %22 = add %21, %3 : i64
  %23 = add %22, %4 : i64
  %24 = add %23, %5 : i64
  %25 = add %24, %11 : i64
  %26 = add %25, %12 : i64
  %27 = add %26, %13 : i64
  return %27
}"]
    [body
      "entry:
  %0 = call sw_narrow_dead(2, 1, 2, 3, 4, 5) : i64
  %1 = call sw_sat_live(3, 1, 2, 3, 4, 5) : i64
  %2 = call sw_sat_live(9, 1, 2, 3, 4, 5) : i64
  %3 = add %0, %1 : i64
  %4 = add %3, %2 : i64
  %5 = mod %4, 200 : i64
  return %5"]
    (for [cfg-i (iterator.range 0 3)]
      (let
        [target
          (if (= cfg-i 2)
            (be_state.CompilerBackendTarget.Windows)
            (be_state.CompilerBackendTarget.Linux))]
        [lvl : i64
          (if (= cfg-i 0)
            1
            2)]
        [u (ir-exec-unit (& text) target lvl)]
        (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))
        (test.assert-true
          (>= (unit-fn-frame (& u) "sw_narrow_dead") 0)
          "sw_narrow_dead emits via MIR")
        (test.assert-true
          (>= (unit-fn-frame (& u) "sw_sat_live") 0)
          "sw_sat_live emits via MIR")))
    (let
      [mir-out (ir-build-run (& text) (& body))]
      (when
        (cfg linux true false)
        (test.assert-true (string.eq (& mir-out) "162|") "program exit code")))))

;; The `width`-byte label differences of the unit's data: switch table entries.
(define (table-entry-count [u : (& mir_obj.MirObjectUnit)] [width : i64]) : i64
  (let
    [count : i64 0]
    (for [i (iterator.range 0 u.items.len)]
      (match (& (array-ref u.items.slots i))
        [(WordDiff _ _ entry-width) (when (= entry-width width) (+= count 1))]
        [_ unit]))
    count))

;; Win64 regression: compact 16-bit vs 32-bit switch table selection must use
;; the raw IR blocks (matching `compiler-backend-emit-switch-tables!`),
;; not the post-`fuse-alloc-zero-blocks` blocks whose lower byte bound could
;; flip `compact?` from false to true and emit `movswq` against a `.long` table.
(test
  mir-win64-switch-compact-uses-raw-blocks
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [buf : text_buf.TextBuf
      (text_buf.append
        (text_buf.empty)
        "function @sw_win64_az(x=%0:i64, k=%1:i64) -> i64 vars 560 {
entry:
  %2 = call __tl_alloc(64) : *u8
  %3 = call __tl_array_zero(%2, 64) : unit
  %4 = add %1, 1 : i64\n")]
    (for [i (iterator.range 0 544)]
      (set!
        buf
        (text_buf.append
          buf
          (str_cat.str-cat
            "  %"
            (string.int->string (+ 5 i))
            (str_cat.str-cat
              " = add %"
              (string.int->string (+ 4 i))
              ", 1 : i64\n")))))
    (set!
      buf
      (text_buf.append
        buf
        "  switch %0 base 0 [0:a0, 1:a1, 2:a2, 3:a3] default def : i64
a0:
  %550 = add %548, 1 : i64
  jump join
a1:
  %551 = add %548, 2 : i64
  jump join
a2:
  %552 = add %548, 3 : i64
  jump join
a3:
  %553 = add %548, 4 : i64
  jump join
def:
  %554 = add %548, 5 : i64
  jump join
join:
  %555 = phi [%550, a0], [%551, a1], [%552, a2], [%553, a3], [%554, def] : i64
  %556 = add %555, 1 : i64
  return %556
}"))
    (let
      [text : String (text_buf.render buf)]
      [u (ir-exec-unit (& text) (be_state.CompilerBackendTarget.Windows) 2)]
      [load-w : i64 -1]
      (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))
      (test.assert-true
        (>= (unit-fn-frame (& u) "sw_win64_az") 0)
        "sw_win64_az emits via MIR on Win64")
      (test.assert-i64-eq
        (table-entry-count (& u) 4)
        4
        "raw-block bound exceeds compact threshold, emitting a 32-bit table")
      (test.assert-i64-eq
        (table-entry-count (& u) 2)
        0
        "prefix must not emit a compact 16-bit table")
      (test.assert-i64-eq
        (unit-fn-op-count (& u) "sw_win64_az" mir_obj.mir-op-label)
        0
        "non-compact Win64 switch must not emit compact _switch_base label")
      (for [fi (iterator.range 0 u.fn-units.len)]
        (when
          (string.contains
            (& (array-ref u.fn-units.slots fi).symbol)
            "sw_win64_az")
          (let
            [istart : i64 (array-ref u.fn-units.slots fi).instr-start]
            [ilen : i64 (array-ref u.fn-units.slots fi).instr-len]
            (for [ii (iterator.range istart (+ istart ilen))]
              (when
                (=
                  (cast (array-ref u.fn-instrs.slots ii).op : i64)
                  mir_obj.mir-op-jmp-r)
                (for [k (iterator.range istart ii)]
                  (when
                    (=
                      (cast (array-ref u.fn-instrs.slots k).op : i64)
                      mir_obj.mir-op-load)
                    (set!
                      load-w
                      (cast (array-ref u.fn-instrs.slots k).width : i64)))))))))
      (test.assert-i64-eq
        load-w
        4
        "MIR must load 4-byte .long table entry (movslq), not 2-byte movswq"))))

(test
  mir-indirect-calls-and-tail-indirect-linux-and-win64
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @known_add(a=%0:i64, b=%1:i64) -> i64 vars 4 {
entry:
  %2 = add %0, %1 : i64
  return %2
}
function @call_clo(f=%0:(-> i64 i64 i64), a=%1:i64, b=%2:i64) -> i64 vars 6 {
entry:
  %3 = call* %0(%1, %2) : i64 abi (-> i64 i64 i64)
  return %3
}
function @call_clo_stack(f=%0:(-> i64 i64 i64 i64 i64 i64 i64), a=%1:i64, b=%2:i64, c=%3:i64, d=%4:i64, e=%5:i64, g=%6:i64) -> i64 vars 10 {
entry:
  %7 = call* %0(%1, %2, %3, %4, %5, %6) : i64 abi (-> i64 i64 i64 i64 i64 i64 i64)
  return %7
}
function @call_known(a=%0:i64, b=%1:i64) -> i64 vars 6 {
entry:
  %2 = call* fn@known_add(%0, %1) : i64 abi (-> i64 i64 i64)
  return %2
}
function @tail_clo(f=%0:(-> i64 i64 i64), a=%1:i64, b=%2:i64) -> i64 vars 6 {
entry:
  tailcall* %0(%1, %2) : (-> i64 i64 i64)
}
function @tail_clo_stack(f=%0:(-> i64 i64 i64 i64 i64 i64 i64), a=%1:i64, b=%2:i64, c=%3:i64, d=%4:i64, e=%5:i64, g=%6:i64) -> i64 vars 10 {
entry:
  tailcall* %0(%1, %2, %3, %4, %5, %6) : (-> i64 i64 i64 i64 i64 i64 i64)
}
function @call_c_bool(f=%0:(Ptr u8), a=%1:i64, b=%2:i64, c=%3:i64, d=%4:i64, e=%5:i64) -> bool vars 8 {
entry:
  %6 = call_c* %0(%1, %2, %3, %4, %5) : (-> i64 i64 i64 i64 i64 bool)
  return %6
}
function @call_c_store(f=%0:(Ptr u8), dst=%1:(MutPtr i64), a=%2:i64, b=%3:i64) -> i64 vars 8 {
entry:
  call_c_store* %0(%2, %3) -> %1 [i64 @ 0, i64 @ 8] abi (-> i64 i64 unit)
  %4 = load %1 : i64
  return %4
}
function @call_c_float(f=%0:(Ptr u8), dst=%1:(MutPtr i64), a=%2:i64) -> i64 vars 6 {
entry:
  call_c_store* %0(%2) -> %1 [f64 @ 0] abi (-> i64 unit)
  %3 = load %1 : i64
  return %3
}"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (for [opt-lvl (iterator.range 1 3)]
        (let
          [u (ir-exec-unit (& text) target opt-lvl)]
          [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
          [printed (mir_print.mir-object-unit-print-asm (& u))]
          (test.assert-true
            (> (string.string-length (& obj.bytes)) 0)
            "assembles")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "call_clo" mir_obj.mir-op-call-m)
            1
            "call_clo emits call *(%r11)")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "call_clo_stack" mir_obj.mir-op-call-m)
            1
            "call_clo_stack emits call *(%r11)")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "call_known" mir_obj.mir-op-call-sym)
            1
            "call_known emits direct call to closure entry")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "tail_clo" mir_obj.mir-op-jmp-r)
            1
            "tail_clo emits indirect tail jump")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "tail_clo_stack" mir_obj.mir-op-call-m)
            1
            "tail_clo_stack falls back to call-m + ret")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "call_c_bool" mir_obj.mir-op-call-r)
            1
            "call_c_bool emits call-r")
          (test.assert-true
            (>= (unit-fn-op-count (& u) "call_c_bool" mir_obj.mir-op-mov-zx) 1)
            "call_c_bool zero-extends bool result")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "call_c_store" mir_obj.mir-op-call-r)
            1
            "call_c_store emits call-r")
          (test.assert-true
            (>=
              (unit-fn-op-count (& u) "call_c_store" mir_obj.mir-op-store-r)
              2)
            "call_c_store stores both GP return slots")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "call_c_float" mir_obj.mir-op-call-r)
            1
            "call_c_float emits call-r")
          (test.assert-i64-eq
            (fn-asm-count (& printed) "call_c_float" "movsd %xmm0, 0(")
            1
            "call_c_float stores the float return slot")
          (when
            (be_state.compiler-backend-target-coff? target)
            (test.assert-true
              (>= (unit-fn-frame (& u) "call_c_bool") 40)
              "Win64 call_c_bool reserves shadow space + 5th stack arg")
            (test.assert-true
              (>= (unit-fn-frame (& u) "call_c_store") 48)
              "Win64 call_c_store reserves shadow space + base save")))))))

(test
  mir-syscall-entry-cpuid-xgetbv-linux-and-win64
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @read_entry() -> i64 vars 6 {
entry:
  %0 = entry_argc
  %1 = entry_argv
  %2 = entry_envp
  %3 = cast %1 : (Ptr (Ptr u8)) to i64
  %4 = cast %2 : (Ptr (Ptr u8)) to i64
  %5 = add %0, %3 : i64
  return %5
}
function @do_cpuid(leaf=%0:i64, sub=%1:i64) -> i64 vars 6 {
entry:
  %2 = cpuid %0, %1 word 1
  return %2
}
function @do_xgetbv(idx=%0:i64) -> i64 vars 4 {
entry:
  %1 = xgetbv %0
  return %1
}
function @do_syscall(n=%0:i64, a=%1:i64, b=%2:i64) -> i64 vars 6 {
entry:
  %3 = syscall(%0, %1, %2)
  return %3
}"]
    ;; Linux emits all four via MIR.
    (for [opt-lvl (iterator.range 1 3)]
      (let
        [u
          (ir-exec-unit (& text) (be_state.CompilerBackendTarget.Linux) opt-lvl)]
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
        (test.assert-true
          (> (string.string-length (& obj.bytes)) 0)
          "ELF assembles")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "read_entry" mir_obj.mir-op-load-sym)
          3
          "read_entry loads argc/argv/envp via load-sym")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "do_cpuid" mir_obj.mir-op-sys)
          1
          "do_cpuid emits mir-op-sys")
        (when
          (= opt-lvl 2)
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "do_cpuid" mir_obj.mir-op-push-r)
            0
            "-O2 do_cpuid preserves rbx in r11 with zero pushes"))
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "do_xgetbv" mir_obj.mir-op-sys)
          1
          "do_xgetbv emits mir-op-sys")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "do_syscall" mir_obj.mir-op-sys)
          1
          "do_syscall emits mir-op-sys on Linux")))
    ;; Windows emits entry, cpuid (no mid-body push/pop for SEH!), xgetbv, and rejects syscall.
    (let
      [win-text
        "function @read_entry() -> i64 vars 4 {
entry:
  %0 = entry_argc
  return %0
}
function @do_cpuid(leaf=%0:i64, sub=%1:i64) -> i64 vars 6 {
entry:
  %2 = cpuid %0, %1 word 1
  return %2
}
function @do_xgetbv(idx=%0:i64) -> i64 vars 4 {
entry:
  %1 = xgetbv %0
  return %1
}"]
      (for [opt-lvl (iterator.range 1 3)]
        (let
          [u
            (ir-exec-unit
              (& win-text)
              (be_state.CompilerBackendTarget.Windows)
              opt-lvl)]
          [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
          (test.assert-true
            (> (string.string-length (& obj.bytes)) 0)
            "COFF assembles")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "read_entry" mir_obj.mir-op-load-sym)
            1
            "Win64 read_entry uses load-sym")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "do_cpuid" mir_obj.mir-op-sys)
            1
            "Win64 do_cpuid uses mir-op-sys")
          ;; Every push in Win64 do_cpuid must be a prologue push described by
          ;; SEH (0 pushes at -O2, prologue-only pushes at -O1; never mid-body).
          (let
            [pushes (unit-fn-op-count (& u) "do_cpuid" mir_obj.mir-op-push-r)]
            [pops (unit-fn-op-count (& u) "do_cpuid" mir_obj.mir-op-pop-r)]
            (test.assert-i64-eq pushes pops "Win64 do_cpuid pushes match pops")
            (if (= opt-lvl 2)
              (test.assert-i64-eq pushes 0 "Win64 -O2 do_cpuid has 0 pushes")
              (for [fi (iterator.range 0 u.fn-units.len)]
                (let
                  [fu (& (array-ref u.fn-units.slots fi))]
                  (when
                    (string.contains (& fu.symbol) "do_cpuid")
                    (test.assert-i64-eq
                      fu.seh-push-count
                      pushes
                      "Win64 -O1 do_cpuid pushes are all SEH prologue pushes"))))))
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "do_xgetbv" mir_obj.mir-op-sys)
            1
            "Win64 do_xgetbv uses mir-op-sys"))))))

(define (unit-fn-atomic-cc-width-count
  [u : (& mir_obj.MirObjectUnit)]
  [needle : (& str)]
  [cc : i64]
  [width : i64]) : i64
  (for [fi (iterator.range 0 u.fn-units.len)]
    (let
      [fu (& (array-ref u.fn-units.slots fi))]
      (when
        (string.contains (& fu.symbol) needle)
        (let
          [n : i64 0]
          (for [k
            (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
            (let
              [ins (array-ref u.fn-instrs.slots k)]
              (when
                (and
                  (= (cast ins.op : i64) mir_obj.mir-op-atomic)
                  (= (cast ins.cc : i64) cc)
                  (= (cast ins.width : i64) width))
                (+= n 1))))
          (return n)))))
  -1)

(test
  mir-located-io-panic-linux-and-win64
  (let
    [src
      "(import stdlib.io as io)
(define flag : i64 41)
(define (boom [x : i64]) (:cold) : i64
  (if (= x 0)
    (io.panic \"boom\")
    (+ x 1)))
(define (main) : i64
  (boom flag))
"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [win? (be_state.compiler-backend-target-coff? target)]
        (for [lvl (iterator.range 1 3)]
          (let
            [u (src-unit (& src) target lvl)]
            [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
            (test.assert-true
              (> (string.string-length (& obj.bytes)) 0)
              "located io-panic object assembles")
            (let
              [fsec? win?]
              [want-callee
                (if fsec?
                  "tl_abort_thunk.p.at"
                  ".L_tl_abort_tl_panic_at")]
              [panic-row? false]
              [panic-call? false]
              [last-op : i64 -1]
              (test.assert-true
                (>= (unit-fn-frame (& u) "boom") 0)
                "boom lowers through MIR")
              (test.assert-true
                (string.contains (& u.legacy-asm) ".L_tl_abort_tl_panic_at:\n")
                "trailer defines the panic stub for MIR kind 8")
              (for [r (iterator.range 0 u.fn-rows.len)]
                (when
                  (= (array-ref u.fn-rows.slots r).kind 8)
                  (set! panic-row? true)))
              (test.assert-true panic-row? "MIR records kind-8 panic abort row")
              (for [fi (iterator.range 0 u.fn-units.len)]
                (let
                  [fu (& (array-ref u.fn-units.slots fi))]
                  (when
                    (string.contains (& fu.symbol) "boom")
                    (for [k
                      (iterator.range
                        fu.instr-start
                        (+ fu.instr-start fu.instr-len))]
                      (let
                        [ins (array-ref u.fn-instrs.slots k)]
                        (set! last-op (cast ins.op : i64))
                        (when
                          (and
                            (= (cast ins.op : i64) mir_obj.mir-op-call-sym)
                            (= (cast ins.flags : i64) 1)
                            (string.eq
                              (& (array-ref u.fn-syms.slots ins.imm))
                              want-callee))
                          (set! panic-call? true)))))))
              (test.assert-true
                panic-call?
                "boom calls expected panic abort entry with abort-row flag")
              (when
                win?
                (test.assert-true
                  (!= last-op mir_obj.mir-op-call-sym)
                  "Win64 body must not end in bare call without ud2")
                (when
                  (= lvl 2)
                  (test.assert-i64-eq
                    last-op
                    mir_obj.mir-op-ud2
                    "Win64 -O2 body ending in noreturn panic call keeps trailing ud2"))))))))
    (assert-exit-code (& src) "42|")))

(test
  mir-fixed-zero-fill-linux-and-win64
  ;; The loops that sum an array keep a bounds check, so the program defines the
  ;; abort helper the check calls.
  (let
    [src
      "(define (die [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (die code))
(unsafe
  (define (stub-oob-at [site : (Ptr i64)] [i : i64] [n : i64])
    (:export-symbol \"tl_oob_abort_at\") : never
    (die (+ 100 i))))
(define (zero-small [n : i64]) : i64
  (let
    [buf : (Array i32 64) (make-array i32 64)]
    [i : i64 0]
    [sum : i64 n]
    (while (< i 64)
      (set! sum (+ sum (cast (array-ref buf i) : i64)))
      (set! i (+ i 1)))
    sum))
(define (zero-small-cold) (:cold) : i64
  (let
    [buf : (Array i32 64) (make-array i32 64)]
    (unsafe (cast (ptr-read (ptr-cast (ptr-addr-of buf) : (Ptr i32))) : i64))))
(define (zero-odd [n : i64]) : i64
  (let
    [buf : (Array i32 26) (make-array i32 26)]
    [i : i64 0]
    [sum : i64 n]
    (while (< i 26)
      (set! sum (+ sum (cast (array-ref buf i) : i64)))
      (set! i (+ i 1)))
    sum))
(define (zero-large [n : i64]) : i64
  (let
    [buf : (Array i32 128) (make-array i32 128)]
    [i : i64 0]
    [sum : i64 n]
    (while (< i 128)
      (set! sum (+ sum (cast (array-ref buf i) : i64)))
      (set! i (+ i 1)))
    sum))
(define (zero-large-flat) (:cold) : i64
  (let
    [buf : (Array i64 40) (make-array i64 40)]
    (unsafe (ptr-read (ptr-cast (ptr-addr-of buf) : (Ptr i64))))))
(define (refill-sum) : i64
  (let
    [round : i64 0]
    [sum : i64 0]
    (while (< round 3)
      (let
        [buf : (Array i32 128) (make-array i32 128)]
        [j : i64 0]
        (while (< j 128)
          (set! sum (+ sum (cast (array-ref buf j) : i64)))
          (set! (array-ref buf j) (cast (+ 100 round) : i32))
          (set! j (+ j 1))))
      (set! round (+ round 1)))
    sum))
(define (main) : i64
  (if (=
    (+
      (+ (zero-small 0) (zero-small 0))
      (+
        (zero-small-cold)
        (+
          (+ (zero-odd 0) (zero-odd 0))
          (+ (+ (zero-large 0) (zero-large 0)) (+ (zero-large-flat) (refill-sum))))))
    0)
    42
    1))
"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [win? (be_state.compiler-backend-target-coff? target)]
        (for [lvl (iterator.range 1 3)]
          (let
            [u (src-unit (& src) target lvl)]
            [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
            (test.assert-true
              (> (string.string-length (& obj.bytes)) 0)
              "zero-fill object assembles")
            ;; `zero-large-flat` has no bounds check, so it lowers via MIR at both -O1 and -O2
            ;; on Linux and Windows.
            (test.assert-i64-eq
              (unit-fn-op-count
                (& u)
                "zero_large_flat"
                mir_obj.mir-op-rep-stosq)
              1
              "zero-large-flat emits rep stosq")
            (test.assert-i64-eq
              (unit-fn-op-count (& u) "zero_large_flat" mir_obj.mir-op-call-sym)
              0
              "zero-large-flat inlines tl_mem_fill8")
            (when
              (= lvl 2)
              ;; Its only call is the bounds check's abort.
              (let
                [small : i64 (unit-find-fn (& u) "_tl_zero_small")]
                (test.assert-true (>= small 0) "zero-small lowers through MIR")
                (test.assert-i64-eq
                  (unit-fn-op-count (& u) "zero_small" mir_obj.mir-op-call-sym)
                  1
                  "zero-small calls one symbol")
                (test.assert-true
                  (if win?
                    (unit-fn-has-abort-sym? (& u) small "tl_abort_thunk.o.at")
                    (unit-fn-has-sym? (& u) small ".L_tl_abort_tl_oob_abort_at"))
                  "zero-small calls the bounds abort")
                (test.assert-true
                  (not (unit-fn-has-sym? (& u) small "tl_mem_fill8"))
                  "zero-small inlines tl_mem_fill8"))
              (test.assert-i64-eq
                (unit-fn-op-count (& u) "zero_small" mir_obj.mir-op-store-xmm)
                16
                "zero-small emits 16 movups")
              (test.assert-i64-eq
                (unit-fn-op-count (& u) "zero_small" mir_obj.mir-op-rep-stosq)
                0
                "zero-small emits no rep stosq")
              ;; Cold -O2 functions are size-optimized and use rep stosq even for <= 32 slots.
              (test.assert-i64-eq
                (unit-fn-op-count
                  (& u)
                  "zero_small_cold"
                  mir_obj.mir-op-rep-stosq)
                1
                "cold -O2 zero-small uses rep stosq")
              (test.assert-i64-eq
                (unit-fn-op-count
                  (& u)
                  "zero_small_cold"
                  mir_obj.mir-op-store-xmm)
                0
                "cold -O2 zero-small emits no movups")
              (test.assert-i64-eq
                (unit-fn-op-count (& u) "zero_odd" mir_obj.mir-op-store-xmm)
                6
                "zero-odd emits 6 movups")
              (test.assert-i64-eq
                (unit-fn-op-count (& u) "zero_odd" mir_obj.mir-op-rep-stosq)
                0
                "zero-odd emits no rep stosq")
              (test.assert-i64-eq
                (unit-fn-op-count (& u) "zero_large" mir_obj.mir-op-rep-stosq)
                1
                "zero-large emits rep stosq")
              (test.assert-i64-eq
                (unit-fn-op-count (& u) "zero_large" mir_obj.mir-op-store-xmm)
                0
                "zero-large emits no movups"))
            (when
              win?
              (for [fi (iterator.range 0 u.fn-units.len)]
                (let
                  [fu (& (array-ref u.fn-units.slots fi))]
                  (when
                    (string.contains (& fu.symbol) "zero_large_flat")
                    (let
                      [save-at : i64 -1]
                      [stos-at : i64 -1]
                      [rest-at : i64 -1]
                      [pushes : i64 0]
                      (for [k
                        (iterator.range
                          fu.instr-start
                          (+ fu.instr-start fu.instr-len))]
                        (let
                          [ins (array-ref u.fn-instrs.slots k)]
                          [op (cast ins.op : i64)]
                          (when (= op mir_obj.mir-op-push-r) (+= pushes 1))
                          (when
                            (and
                              (= op mir_obj.mir-op-mov-rr)
                              (= (cast ins.dst : i64) 11)
                              (= (cast ins.src1 : i64) 7))
                            (set! save-at k))
                          (when
                            (= op mir_obj.mir-op-call-helper)
                            (for [hi (iterator.range 0 u.fn-units.len)]
                              (let
                                [hu (& (array-ref u.fn-units.slots hi))]
                                (when
                                  (= hu.helper ins.imm)
                                  (for [hk
                                    (iterator.range
                                      hu.instr-start
                                      (+ hu.instr-start hu.instr-len))]
                                    (let
                                      [hins (array-ref u.fn-instrs.slots hk)]
                                      (when
                                        (and
                                          (=
                                            (cast hins.op : i64)
                                            mir_obj.mir-op-mov-rr)
                                          (= (cast hins.dst : i64) 11)
                                          (= (cast hins.src1 : i64) 7))
                                        (set! save-at k))))))))
                          (when
                            (= op mir_obj.mir-op-rep-stosq)
                            (set! stos-at k))
                          (when
                            (and
                              (= op mir_obj.mir-op-mov-rr)
                              (= (cast ins.dst : i64) 7)
                              (= (cast ins.src1 : i64) 11))
                            (set! rest-at k))))
                      (test.assert-true
                        (and
                          (>= save-at 0)
                          (< save-at stos-at)
                          (< stos-at rest-at))
                        "Win64 rep stosq saves %rdi in %r11 before and restores after")
                      (test.assert-i64-eq
                        fu.seh-push-count
                        pushes
                        "Win64 rep stosq adds zero mid-body pushes"))))))))))
    (assert-exit-code (& src) "42|")))

(test
  mir-inline-atomic-and-volatile-helpers-linux-and-win64
  (let
    [src
      "(define (aload64 [p : (MutPtr i64)]) (:cold) : i64
  (unsafe (atomic-load p)))
(define (astore64 [p : (MutPtr i64)] [v : i64]) (:cold) : unit
  (unsafe (atomic-store! p v)))
(define (aadd64 [p : (MutPtr i64)] [v : i64]) (:cold) : unit
  (unsafe (atomic-add! p v)))
(define (afetch64 [p : (MutPtr i64)] [v : i64]) (:cold) : i64
  (unsafe (atomic-fetch-add! p v)))
(define (acas64 [p : (MutPtr i64)] [exp : i64] [des : i64]) (:cold) : i64
  (unsafe (atomic-cas! p exp des)))
(define (aload32 [p : (MutPtr u32)]) (:cold) : u32
  (unsafe (atomic-load p)))
(define (astore32 [p : (MutPtr u32)] [v : u32]) (:cold) : unit
  (unsafe (atomic-store! p v)))
(define (aadd32 [p : (MutPtr u32)] [v : u32]) (:cold) : unit
  (unsafe (atomic-add! p v)))
(define (afetch32 [p : (MutPtr u32)] [v : u32]) (:cold) : u32
  (unsafe (atomic-fetch-add! p v)))
(define (acas32 [p : (MutPtr u32)] [exp : u32] [des : u32]) (:cold) : u32
  (unsafe (atomic-cas! p exp des)))
(define (vload64 [p : (Ptr i64)]) (:cold) : i64
  (unsafe (volatile-load p)))
(define (vstore64 [p : (MutPtr i64)] [v : i64]) (:cold) : unit
  (unsafe (volatile-store! p v)))
(define (vload32 [p : (Ptr u32)]) (:cold) : u32
  (unsafe (volatile-load p)))
(define (vstore32 [p : (MutPtr u32)] [v : u32]) (:cold) : unit
  (unsafe (volatile-store! p v)))
(define (exercise [seed : i64]) : i64
  (let
    [c64 : i64 0]
    [c32 : u32 (cast 0 : u32)]
    [p64 : (MutPtr i64) (unsafe (ptr-addr-of c64))]
    [p32 : (MutPtr u32) (unsafe (ptr-addr-of c32))]
    [keep : i64 (+ seed 10)]
    (unsafe (atomic-store! p64 5))
    (unsafe (atomic-add! p64 7))
    (let
      [old64 : i64 (unsafe (atomic-fetch-add! p64 3))]
      [cas-ok64 : i64 (unsafe (atomic-cas! p64 15 20))]
      [cas-fail64 : i64 (unsafe (atomic-cas! p64 99 100))]
      [cur64 : i64 (unsafe (atomic-load p64))]
      (unsafe (volatile-store! p64 (+ cur64 1)))
      (let
        [vcur64 : i64 (unsafe (volatile-load (unsafe (ptr-cast p64 : (Ptr i64)))))]
        (unsafe (atomic-store! p32 (cast 4 : u32)))
        (unsafe (atomic-add! p32 (cast 6 : u32)))
        (let
          [old32 : i64 (cast (unsafe (atomic-fetch-add! p32 (cast 2 : u32))) : i64)]
          [cas-ok32 : i64 (cast (unsafe (atomic-cas! p32 (cast 12 : u32) (cast 18 : u32))) : i64)]
          [cas-fail32 : i64 (cast (unsafe (atomic-cas! p32 (cast 7 : u32) (cast 9 : u32))) : i64)]
          [cur32 : i64 (cast (unsafe (atomic-load p32)) : i64)]
          (unsafe (volatile-store! p32 (cast (+ cur32 1) : u32)))
          (let
            [vcur32 : i64 (cast (unsafe (volatile-load (unsafe (ptr-cast p32 : (Ptr u32))))) : i64)]
            (+
              keep
              (+
                (+ old64 (+ cas-ok64 (+ cas-fail64 vcur64)))
                (+ old32 (+ cas-ok32 (+ cas-fail32 vcur32)))))))))))
(define (main) : i64
  (let
    [c64 : i64 0]
    [c32 : u32 (cast 0 : u32)]
    [p64 : (MutPtr i64) (unsafe (ptr-addr-of c64))]
    [p32 : (MutPtr u32) (unsafe (ptr-addr-of c32))]
    (astore64 p64 1)
    (aadd64 p64 2)
    (let
      [a : i64 (+ (afetch64 p64 3) (acas64 p64 6 8))]
      [b : i64 (aload64 p64)]
      (vstore64 p64 9)
      (let
        [c : i64 (vload64 (unsafe (ptr-cast p64 : (Ptr i64))))]
        (astore32 p32 (cast 1 : u32))
        (aadd32 p32 (cast 2 : u32))
        (let
          [d : i64
            (+
              (cast (afetch32 p32 (cast 3 : u32)) : i64)
              (cast (acas32 p32 (cast 6 : u32) (cast 8 : u32)) : i64))]
          [e : i64 (cast (aload32 p32) : i64)]
          (vstore32 p32 (cast 9 : u32))
          (let
            [f : i64 (cast (vload32 (unsafe (ptr-cast p32 : (Ptr u32)))) : i64)]
            (% (+ (exercise 7) (+ (+ a (+ b c)) (+ d (+ e f)))) 251)))))))
"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (for [lvl (iterator.range 1 3)]
        (let
          [u (src-unit (& src) target lvl)]
          [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
          (test.assert-true
            (> (string.string-length (& obj.bytes)) 0)
            "atomic/volatile object assembles")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "exercise" mir_obj.mir-op-call-sym)
            0
            "exercise inlines all atomic/volatile calls with zero call-sym")
          (test.assert-i64-eq
            (unit-fn-atomic-cc-width-count (& u) "exercise" 0 8)
            1
            "exercise emits 64-bit xchg")
          (test.assert-i64-eq
            (unit-fn-atomic-cc-width-count (& u) "exercise" 0 4)
            1
            "exercise emits 32-bit xchg")
          (test.assert-i64-eq
            (unit-fn-atomic-cc-width-count (& u) "exercise" 1 8)
            1
            "exercise emits 64-bit lock add")
          (test.assert-i64-eq
            (unit-fn-atomic-cc-width-count (& u) "exercise" 1 4)
            1
            "exercise emits 32-bit lock add")
          (test.assert-i64-eq
            (unit-fn-atomic-cc-width-count (& u) "exercise" 2 8)
            1
            "exercise emits 64-bit lock xadd")
          (test.assert-i64-eq
            (unit-fn-atomic-cc-width-count (& u) "exercise" 2 4)
            1
            "exercise emits 32-bit lock xadd")
          (test.assert-i64-eq
            (unit-fn-atomic-cc-width-count (& u) "exercise" 3 8)
            2
            "exercise emits 64-bit lock cmpxchg")
          (test.assert-i64-eq
            (unit-fn-atomic-cc-width-count (& u) "exercise" 3 4)
            2
            "exercise emits 32-bit lock cmpxchg")
          (test.assert-i64-eq
            (unit-fn-atomic-cc-width-count (& u) "astore64" 0 8)
            1
            "astore64 emits 64-bit xchg")
          (test.assert-i64-eq
            (unit-fn-atomic-cc-width-count (& u) "astore32" 0 4)
            1
            "astore32 emits 32-bit xchg")
          (test.assert-i64-eq
            (unit-fn-atomic-cc-width-count (& u) "aadd64" 1 8)
            1
            "aadd64 emits 64-bit lock add")
          (test.assert-i64-eq
            (unit-fn-atomic-cc-width-count (& u) "aadd32" 1 4)
            1
            "aadd32 emits 32-bit lock add")
          (test.assert-i64-eq
            (unit-fn-atomic-cc-width-count (& u) "afetch64" 2 8)
            1
            "afetch64 emits 64-bit lock xadd")
          (test.assert-i64-eq
            (unit-fn-atomic-cc-width-count (& u) "afetch32" 2 4)
            1
            "afetch32 emits 32-bit lock xadd")
          (test.assert-i64-eq
            (unit-fn-atomic-cc-width-count (& u) "acas64" 3 8)
            1
            "acas64 emits 64-bit lock cmpxchg")
          (test.assert-i64-eq
            (unit-fn-atomic-cc-width-count (& u) "acas32" 3 4)
            1
            "acas32 emits 32-bit lock cmpxchg")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "aload64" mir_obj.mir-op-call-sym)
            0
            "aload64 inlines without call-sym")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "aload32" mir_obj.mir-op-call-sym)
            0
            "aload32 inlines without call-sym")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "vload64" mir_obj.mir-op-call-sym)
            0
            "vload64 inlines without call-sym")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "vstore64" mir_obj.mir-op-call-sym)
            0
            "vstore64 inlines without call-sym")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "vload32" mir_obj.mir-op-call-sym)
            0
            "vload32 inlines without call-sym")
          (test.assert-i64-eq
            (unit-fn-op-count (& u) "vstore32" mir_obj.mir-op-call-sym)
            0
            "vstore32 inlines without call-sym"))))
    ;; exercise(7): keep=17; c64: old64=12, cas-ok64=15, cas-fail64=20, vcur64=21 (sum=68);
    ;; c32: old32=10, cas-ok32=12, cas-fail32=18, vcur32=19 (sum=59) -> exercise=144.
    ;; main wrappers: a=9, b=8, c=9 (26) + d=9, e=8, f=9 (26) = 52; 144+52 = 196.
    (assert-exit-code (& src) "196|")))

;; A vector SPMD helper's entry loads vectors from the block at %r10. Neither a
;; parameter homed in %r10 nor a stack-to-stack move that needs a scratch register
;; may take %r10 before the last of those loads.
(test
  mir-entry-moves-keep-the-block-address
  (let
    [r10 : i64 abi.compiler-reg-id-r10]
    ;; Cells of an XMM, a YMM and a ZMM vector.
    [types
      (array
        mir_leaf.ty-vi
        (bit-or mir_leaf.ty-vi mir_leaf.ty-vy)
        (bit-or mir_leaf.ty-vf mir_leaf.ty-vz))]
    (for [k (iterator.range 0 3)]
      (for [in-r10 (iterator.range 0 2)]
        (let
          [t : i64 (array-ref types k)]
          [cell : i64 (+ mir_leaf.loc-cell (* t 8))]
          ;; Two loads around the other move: `%rdi` to %r10, or the stack word
          ;; at 16 to the one at 8.
          [loc : (__tl_dyn-array i64)
            (if (= in-r10 1)
              (__tl_make-array
                0
                r10
                0
                abi.compiler-reg-id-rdi
                2
                2
                cell
                64
                2
                3
                cell
                128)
              (__tl_make-array 1 8 1 16 2 2 cell 64 2 3 cell 128))]
          [b (mir_obj.mir-fn-builder-new)]
          [free : i64 (shl 1 r10)]
          [loads : i64 0]
          ;; Whether %r10 holds the block's address, and whether the frame does.
          [address? : bool true]
          [saved? : bool false]
          (test.assert-true
            (mir_leaf.emit-par-loc-moves-emerg! (&mut b) 3 (&mut loc) free 400)
            "the entry moves resolve")
          (for [i (iterator.range 0 b.instrs.len)]
            (let
              [ins : mir_obj.MirInstr (array-ref b.instrs.slots i)]
              [op : i64 (cast ins.op : i64)]
              (cond
                [(= op mir_obj.mir-op-fp)
                  (test.assert-i64-eq
                    (cast ins.src1 : i64)
                    r10
                    "a cell load reads the block")
                  (test.assert-true
                    address?
                    "%r10 holds the block's address at a cell load")
                  (+= loads 1)]
                [(and
                    (= op mir_obj.mir-op-store-r)
                    (= (cast ins.src2 : i64) r10)
                    (= ins.imm 400))
                  (set! saved? address?)]
                [(= (cast ins.dst : i64) r10)
                  (set!
                    address?
                    (and saved? (= op mir_obj.mir-op-load) (= ins.imm 400)))]
                [else unit])))
          (test.assert-i64-eq loads 2 "both cells are loaded")
          (test.assert-true
            (= address? (= in-r10 0))
            "%r10 ends as its own parameter or unchanged"))))))

;; S1e: emergency scratch borrow under zero free GP scratches across
;; load/store/divmod/arith/shift/gep and stack<->stack parallel move cycles,
;; preserving Win64 SEH (zero mid-body push/pop) and Linux execution parity.
(test
  mir-s1e-emergency-scratch-borrow-and-locmove-cycles
  ;; Part A: zero-free-register parallel loc moves (stack<->stack move,
  ;; stack<->stack swap cycle, mixed reg<->stack cycle, and reg<->reg cycle)
  ;; via `emit-par-loc-moves-emerg!` using only prologue-allocated slots.
  (let
    [check-emerg
      (lambda ([moves : (& (__tl_dyn-array i64))] [cnt : i64]) : bool
        (let
          [loc (__tl_make-array i64 (shl cnt 2))]
          [sk0 (__tl_make-array i64 cnt)]
          [dst-reg-mask : i64 0]
          [regs (__tl_make-array i64 16)]
          [slots (__tl_make-array i64 64)]
          [b (mir_obj.mir-fn-builder-new)]
          (for [i (iterator.range 0 cnt)]
            (let
              [m : i64 (array-ref moves i)]
              [bi : i64 (shl i 2)]
              [dk : i64 (shr m 30)]
              [dv : i64 (bit-and (shr m 20) 1023)]
              (when
                (= dk 0)
                (set! dst-reg-mask (bit-or dst-reg-mask (shl 1 dv))))
              (set! (array-ref loc bi) dk)
              (set! (array-ref loc (+ bi 1)) dv)
              (set! (array-ref loc (+ bi 2)) (bit-and (shr m 10) 1023))
              (set! (array-ref sk0 i) (array-ref loc (+ bi 2)))
              (set! (array-ref loc (+ bi 3)) (bit-and m 1023))))
          (for [r (iterator.range 0 16)]
            (set! (array-ref regs r) (+ 1000 r)))
          (for [o (iterator.range 0 64)]
            (set! (array-ref slots o) (+ 2000 (* o 8))))
          (unless
            (mir_leaf.emit-par-loc-moves-emerg! (&mut b) cnt (&mut loc) 0 400)
            (return false))
          (for [k (iterator.range 0 b.instrs.len)]
            (let
              [ins : mir_obj.MirInstr (array-ref b.instrs.slots k)]
              [op : i64 (cast ins.op : i64)]
              [d : i64 (cast ins.dst : i64)]
              [s1 : i64 (cast ins.src1 : i64)]
              [s2 : i64 (cast ins.src2 : i64)]
              (cond
                [(= op mir_obj.mir-op-mov-rr)
                  (set! (array-ref regs d) (array-ref regs s1))]
                [(and (= op mir_obj.mir-op-load) (= s1 abi.compiler-reg-id-rsp))
                  (set! (array-ref regs d) (array-ref slots (/ ins.imm 8)))]
                [(and
                    (= op mir_obj.mir-op-store-r)
                    (= s1 abi.compiler-reg-id-rsp))
                  (set! (array-ref slots (/ ins.imm 8)) (array-ref regs s2))]
                [else (return false)])))
          (for [i (iterator.range 0 cnt)]
            (let
              [bi : i64 (shl i 2)]
              [want : i64
                (if (= (array-ref sk0 i) 0)
                  (+ 1000 (array-ref loc (+ bi 3)))
                  (+ 2000 (array-ref loc (+ bi 3))))]
              [got : i64
                (if (= (array-ref loc bi) 0)
                  (array-ref regs (array-ref loc (+ bi 1)))
                  (array-ref slots (/ (array-ref loc (+ bi 1)) 8)))]
              (when (!= want got) (return false))))
          ;; Non-destination GP registers (including borrowed r10/r11) must be restored.
          (for [r (iterator.range 0 16)]
            (when
              (and
                (= (bit-and dst-reg-mask (shl 1 r)) 0)
                (!= (array-ref regs r) (+ 1000 r)))
              (return false)))
          true))]
    [ss-cycle : (__tl_dyn-array i64)
      (__tl_make-array (par-mv 1 16 1 24) (par-mv 1 24 1 32) (par-mv 1 32 1 16))]
    [mixed-cycle : (__tl_dyn-array i64)
      (__tl_make-array (par-mv 0 10 1 16) (par-mv 1 16 0 11) (par-mv 0 11 0 10))]
    [reg-cycle : (__tl_dyn-array i64)
      (__tl_make-array (par-mv 0 0 0 1) (par-mv 0 1 0 2) (par-mv 0 2 0 0))]
    (test.assert-true
      (check-emerg (& ss-cycle) 3)
      "zero-free-reg stack<->stack 3-cycle preserves all registers")
    (test.assert-true
      (check-emerg (& mixed-cycle) 3)
      "zero-free-reg mixed reg/stack cycle preserves non-dst registers")
    (test.assert-true
      (check-emerg (& reg-cycle) 3)
      "zero-free-reg reg<->reg cycle breaks through emergency slot"))
  ;; Part B: end-to-end high-pressure function exercising spilled load, store,
  ;; constant div/mod, 3-operand arith, variable shift, compare, and gep on
  ;; Linux ELF64 and Win64 COFF64 with zero mid-body push/pop.
  (let
    [src
      "(define (pressure [p : (&mut (Array i64 16))] [sh : i64] [idx : i64]) (:cold) : i64
  (let [v0 : i64 (array-ref p 0)] [v1 : i64 (array-ref p 1)]
       [v2 : i64 (array-ref p 2)] [v3 : i64 (array-ref p 3)]
       [v4 : i64 (array-ref p 4)] [v5 : i64 (array-ref p 5)]
       [v6 : i64 (array-ref p 6)] [v7 : i64 (array-ref p 7)]
       [v8 : i64 (array-ref p 8)] [v9 : i64 (array-ref p 9)]
       [v10 : i64 (array-ref p 10)] [v11 : i64 (array-ref p 11)]
       [v12 : i64 (array-ref p 12)] [v13 : i64 (array-ref p 13)]
       [v14 : i64 (array-ref p 14)] [v15 : i64 (array-ref p 15)]
       [q1 : i64 (/ (+ v13 97) 7)]
       [m1 : i64 (% (+ v14 53) 11)]
       [s1 : i64 (shl v15 (bit-and sh 7))]
       [g1 : i64 (array-ref p (bit-and (+ idx 3) 15))]
       [c1 : i64 (if (< v12 v15) (+ v13 v14) (- v14 v13))]
    (set! (array-ref p (bit-and idx 15)) (+ q1 (+ m1 (+ s1 (+ g1 c1)))))
    (+ v0 (+ v1 (+ v2 (+ v3 (+ v4 (+ v5 (+ v6 (+ v7
      (+ v8 (+ v9 (+ v10 (+ v11 (+ v12 (+ v13 (+ v14 (+ v15 (array-ref p (bit-and idx 15))))))))))))))))))))
(define (main) : i64
  (let [a : (Array i64 16) (array 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16)]
    (bit-and (pressure (&mut a) 3 5) 127)))
"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (src-unit (& src) target 2)]
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
        (test.assert-true
          (> (string.string-length (& obj.bytes)) 0)
          "high-pressure object assembles")
        (test.assert-true
          (>= (unit-fn-frame (& u) "pressure") 0)
          "pressure routes through MIR")
        (when
          (be_state.compiler-backend-target-coff? target)
          (for [fi (iterator.range 0 u.fn-units.len)]
            (let
              [fu (& (array-ref u.fn-units.slots fi))]
              (when
                (string.contains (& fu.symbol) "pressure")
                (let
                  [pushes
                    (unit-fn-op-count (& u) "pressure" mir_obj.mir-op-push-r)]
                  [pops
                    (unit-fn-op-count (& u) "pressure" mir_obj.mir-op-pop-r)]
                  (test.assert-i64-eq
                    fu.seh-push-count
                    pushes
                    "Win64 pressure pushes are all SEH prologue pushes")
                  (test.assert-i64-eq
                    pushes
                    pops
                    "Win64 pressure pushes match pops"))))))))
    (assert-exit-code (& src) "63|")))

;; S1e: fixed-size `tl_alloc` inside a loop routes through MIR fast-alloc bump
;; stub at both -O1 and -O2 on Linux and Win64, plus copy-thunk under pressure
;; and literal/const `load-ptr!`.
(test
  mir-s1e-fast-alloc-loop-copy-thunk-and-load-ptr-literal
  (cbi.compiler-builtin-initialize-for-parse!)
  ;; Part A: fast-alloc inside a loop (`lo-call-fastalloc-loop`).
  (let
    [src
      "(define (stub-exit [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (stub-exit code))
(define (stub-oom) (:export-symbol \"tl_oom_abort\") : never
  (stub-exit 99))
(defstruct Node (a i64) (b i64) (c i64))
(define (sink-node [p : (& Node)]) (:cold) : i64 (+ p.a (+ p.b p.c)))
(define (alloc-loop [n : i64]) (:cold) : i64
  (let [i : i64 0] [acc : i64 0]
    (while (< i n)
      (let [p : (Box Node) (box (Node i (+ i 1) (+ i 2)))]
        (set! acc (+ acc (sink-node (& (deref p)))))
        (set! i (+ i 1))))
    acc))
(define (main) : i64
  (bit-and (alloc-loop 12) 127))
"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (for [opt-lvl (iterator.range 1 3)]
        (let
          [u (src-unit (& src) target opt-lvl)]
          [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
          (test.assert-true
            (> (string.string-length (& obj.bytes)) 0)
            "alloc-loop object assembles")
          (test.assert-true
            (>= (unit-fn-frame (& u) "alloc_loop") 0)
            "alloc-loop routes through MIR at -O1 and -O2")
          (test.assert-true
            (>= (unit-fn-op-count (& u) "alloc_loop" mir_obj.mir-op-call-sym) 1)
            "alloc-loop emits fast-alloc bump stub call"))))
    (let
      [mir-out (checked-ops-build-run (& src) 2 1)]
      (when
        (cfg linux true false)
        (test.assert-true
          (string.is-string-prefix-at (& mir-out) "106|" 0)
          "alloc-loop exit code"))))
  ;; Part B: copy-thunk under high register pressure (`lo-copythunk-src`).
  (let
    [src
      "(defstruct Big (a i64) (b i64) (c i64) (d i64) (e i64) (f i64) (g i64) (h i64))
(define (touch [p : (& Big)]) (:cold) : i64 (+ p.a (+ p.d p.h)))
(define (copy-busy [p : (& (Array i64 12))] [src0 : (& Big)] [src1 : (& Big)]) (:cold) : i64
  (let [v0 : i64 (array-ref p 0)] [v1 : i64 (array-ref p 1)]
       [v2 : i64 (array-ref p 2)] [v3 : i64 (array-ref p 3)]
       [v4 : i64 (array-ref p 4)] [v5 : i64 (array-ref p 5)]
       [v6 : i64 (array-ref p 6)] [v7 : i64 (array-ref p 7)]
       [v8 : i64 (array-ref p 8)] [v9 : i64 (array-ref p 9)]
       [v10 : i64 (array-ref p 10)] [v11 : i64 (array-ref p 11)]
       [c0 : Big (deref src0)]
       [c1 : Big (deref src1)]
       [c2 : Big c0]
       [r0 : i64 (touch (& c1))]
       [r1 : i64 (touch (& c2))]
    (+ r0 (+ r1 (+ v0 (+ v1 (+ v2 (+ v3 (+ v4 (+ v5 (+ v6 (+ v7 (+ v8 (+ v9 (+ v10 v11)))))))))))))))
(define (main) : i64
  (let [a : (Array i64 12) (array 1 2 3 4 5 6 7 8 9 10 11 12)]
       [b0 : Big (Big 1 2 3 4 5 6 7 8)]
       [b1 : Big (Big 9 10 11 12 13 14 15 16)]
    (bit-and (copy-busy (& a) (& b0) (& b1)) 127)))
"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (src-unit (& src) target 2)]
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
        (test.assert-true
          (> (string.string-length (& obj.bytes)) 0)
          "copy-busy assembles")
        (test.assert-true
          (>= (unit-fn-frame (& u) "copy_busy") 0)
          "copy-busy routes through MIR")))
    (assert-exit-code (& src) "0|"))
  ;; Part C: literal/const `load-ptr!` (`I64`, `Function`, `GlobalAddr`, `String`, `Bytes`, `StrDesc`).
  (let
    [text
      "global @gcell : i64 = 11
function @fn_tgt(x=%0:i64) -> i64 vars 2 cold {
entry:
  return %0
}
function @load_i64_ptr() -> i64 vars 3 cold {
entry:
  %0 = load 4096 : i64
  return %0
}
function @load_fn_ptr() -> i64 vars 3 cold {
entry:
  %0 = load fn@fn_tgt : i64
  return %0
}
function @load_gaddr_ptr() -> i64 vars 3 cold {
entry:
  %0 = load &@gcell : i64
  return %0
}"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (for [opt-lvl (iterator.range 1 3)]
        (let
          [u (ir-exec-unit (& text) target opt-lvl)]
          [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
          (test.assert-true
            (> (string.string-length (& obj.bytes)) 0)
            "literal load-ptr object assembles")
          (for [name (array "load_i64_ptr" "load_fn_ptr" "load_gaddr_ptr")]
            (test.assert-true
              (>= (unit-fn-frame (& u) name) 0)
              "literal/const load-ptr routes through MIR")))))))

;; Regression for R1 finding 1: when `ii-1` ends with an emergency restore of
;; `e1` (`load e1, emerg-off(%rsp)`) and `ii` fails `t=0` (`b1=e1, b2=-1`) after
;; emitting >=1 instruction into `e1` before succeeding on `t=1` (`b1=e1, b2=e2`),
;; rollback must not resurrect the aborted instruction at `i0-1` or overwrite
;; the saved original `e1`.
(test
  mir-s1e-emerg-retry-rollback-preserves-coalesced-restore
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "global @er_out : i64 = 0
global @er_ptr : i64 = 0
global @er_val : i64 = 19
global @er_v0 : i64 = 101
global @er_v1 : i64 = 102
global @er_v2 : i64 = 103
global @er_v3 : i64 = 104
global @er_v4 : i64 = 105
global @er_v5 : i64 = 106
global @er_v6 : i64 = 107
global @er_v7 : i64 = 108
global @er_v8 : i64 = 109
global @er_v9 : i64 = 110
global @er_v10 : i64 = 111
global @er_v11 : i64 = 112
global @er_v12 : i64 = 113
global @er_v13 : i64 = 114
global @er_v14 : i64 = 115
function @emerg_retry() -> i64 vars 52 cold {
entry:
  %0 = load &@er_v0 : i64
  %1 = load &@er_v1 : i64
  %2 = load &@er_v2 : i64
  %3 = load &@er_v3 : i64
  %4 = load &@er_v4 : i64
  %5 = load &@er_v5 : i64
  %6 = load &@er_v6 : i64
  %7 = load &@er_v7 : i64
  %8 = load &@er_v8 : i64
  %9 = load &@er_v9 : i64
  %10 = load &@er_v10 : i64
  %11 = load &@er_v11 : i64
  %12 = load &@er_v12 : i64
  %13 = load &@er_v13 : i64
  %14 = load &@er_v14 : i64
  %15 = load &@er_ptr : i64
  %16 = load &@er_val : i64
  %17 = load &@er_ptr : i64
  store_ptr %15, 5 : i64
  store_ptr %17, %16 : i64
  %18 = add %0, %1 : i64
  %19 = add %18, %2 : i64
  %20 = add %19, %3 : i64
  %21 = add %20, %4 : i64
  %22 = add %21, %5 : i64
  %23 = add %22, %6 : i64
  %24 = add %23, %7 : i64
  %25 = add %24, %8 : i64
  %26 = add %25, %9 : i64
  %27 = add %26, %10 : i64
  %28 = add %27, %11 : i64
  %29 = add %28, %12 : i64
  %30 = add %29, %13 : i64
  %31 = add %30, %14 : i64
  %32 = add %31, %0 : i64
  %33 = add %32, %1 : i64
  %34 = add %33, %2 : i64
  %35 = add %34, %3 : i64
  %36 = add %35, %4 : i64
  %37 = add %36, %5 : i64
  %38 = add %37, %6 : i64
  %39 = add %38, %7 : i64
  %40 = add %39, %8 : i64
  %41 = add %40, %9 : i64
  %42 = add %41, %10 : i64
  %43 = add %42, %11 : i64
  %44 = add %43, %12 : i64
  %45 = add %44, %13 : i64
  %46 = add %45, %14 : i64
  %47 = load &@er_out : i64
  %48 = add %46, %47 : i64
  %49 = eq %48, 3259 : i64
  branch %49, ok, bad
ok:
  return 42
bad:
  return 1
}"]
    [body
      "entry:\n  store @er_ptr, &@er_out : i64\n  %0 = call emerg_retry() : i64\n  return %0"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (ir-exec-unit (& text) target 2)]
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
        (test.assert-true
          (> (string.string-length (& obj.bytes)) 0)
          "emerg_retry object assembles")
        (test.assert-true
          (>= (unit-fn-frame (& u) "emerg_retry") 0)
          "emerg_retry routes through MIR")
        ;; Structural check: between `ii-1` (`store_ptr %15, 5`) and `ii`
        ;; (`store_ptr %17, %16`), both borrow the same `e1`, `e1`'s restore+save
        ;; coalesced with zero resurrected re-save of `e1`, and `e2 != e1` was
        ;; saved for `t=1`.
        (for [fi (iterator.range 0 u.fn-units.len)]
          (let
            [fu (& (array-ref u.fn-units.slots fi))]
            (when
              (string.contains (& fu.symbol) "emerg_retry")
              (let
                [end (+ fu.instr-start fu.instr-len)]
                [ii1-at : i64 -1]
                [e1 : i64 -1]
                (for [k (iterator.range fu.instr-start end)]
                  (let
                    [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots k)]
                    (when
                      (and
                        (= (cast ins.op : i64) mir_obj.mir-op-store-i)
                        (= ins.imm 5))
                      (set! ii1-at k)
                      (set! e1 (cast ins.src1 : i64))
                      (break))))
                (test.assert-true
                  (and (>= ii1-at 0) (>= e1 0))
                  "emerg_retry emits store_ptr %15, 5 via borrowed e1")
                (let
                  [ii2-at : i64 -1]
                  [ii2-base : i64 -1]
                  [resaved-e1 : i64 0]
                  [saved-e2 : i64 0]
                  (for [k (iterator.range (+ ii1-at 1) end)]
                    (let
                      [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots k)]
                      (when
                        (= (cast ins.op : i64) mir_obj.mir-op-store-r)
                        (if (= (cast ins.src1 : i64) abi.compiler-reg-id-rsp)
                          (if (= (cast ins.src2 : i64) e1)
                            (+= resaved-e1 1)
                            (+= saved-e2 1))
                          (begin
                            (set! ii2-at k)
                            (set! ii2-base (cast ins.src1 : i64))
                            (break))))))
                  (test.assert-true
                    (>= ii2-at 0)
                    "emerg_retry emits store_ptr %17, %16 after ii-1")
                  (test.assert-i64-eq
                    ii2-base
                    e1
                    "ii borrows the same e1 as ii-1")
                  (test.assert-i64-eq
                    resaved-e1
                    0
                    "aborted t=0 must not resurrect i0-1 or re-save corrupted e1")
                  (test.assert-true
                    (>= saved-e2 1)
                    "ii must fall through t=0 and save a second borrow e2 on t=1"))))))))
    (let
      [mir-out (ir-build-run (& text) (& body))]
      (when
        (cfg linux true false)
        (test.assert-true
          (string.eq (& mir-out) "42|")
          "emerg_retry must preserve all live GP registers and store 19")))))

(define (src-unit-with-crt
  [src : (& str)]
  [target : be_state.CompilerBackendTarget]
  [lvl : i64]
  [crt? : bool]) : mir_obj.MirObjectUnit
  (match (test_support.compiler-backend-lower-source-for-target
    (string.copy src)
    target)
    [(Ok prog spans owner)
      (match (opt.optimize-program-with-spans-and-level (& prog) spans lvl)
        [(Program opt-prog opt-spans)
          (let
            [st
              (be_state.compiler-backend-state-new
                (ci.intern-compat-state-capture-active))]
            (be_state.compiler-backend-state-set-opt-level! st lvl)
            (be_state.compiler-backend-state-set-closed-link! st true)
            (let
              [u
                (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                  st
                  (ast.ast-node-pool-reader-context-current)
                  opt-prog
                  target
                  (be_state.CompilerBackendMode.Scalar)
                  opt-spans
                  true
                  crt?
                  (profile_state.compiler-profile-state-new))
                  [(Ok out) out]
                  [(Err _) (io.panic "src-unit-with-crt emit failed")])]
              (lower.compiler-lower-arena-state-release!
                (lower.compiler-lower-state-arenas owner))
              u))])]
    [(Err _) (io.panic "src-unit-with-crt lower failed")]))

(define (unit-find-fn [u : (& mir_obj.MirObjectUnit)] [exact : (& str)]) : i64
  (for [fi (iterator.range 0 u.fn-units.len)]
    (when
      (string.eq
        (&
          (mir_obj.mir-unquote-symbol
            (& (array-ref u.fn-units.slots fi).symbol)))
        exact)
      (return fi)))
  -1)

(define (unit-fn-has-sym?
  [u : (& mir_obj.MirObjectUnit)]
  [fi : i64]
  [sym : (& str)]) : bool
  (let
    [fu (& (array-ref u.fn-units.slots fi))]
    (for [k (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
      (let
        [s : i64 (mir_obj.mir-instr-sym (& (array-ref u.fn-instrs.slots k)))]
        (when
          (and (>= s 0) (string.eq (& (array-ref u.fn-syms.slots s)) sym))
          (return true))))
    false))

;; True when function `fi` references `sym` or a COMDAT abort staging thunk
;; derived from it (`<sym>.<hex>`).
(define (unit-fn-has-abort-sym?
  [u : (& mir_obj.MirObjectUnit)]
  [fi : i64]
  [sym : (& str)]) : bool
  (let
    [fu (& (array-ref u.fn-units.slots fi))]
    [prefix (str_cat.str-cat sym ".")]
    (for [k (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
      (let
        [s : i64 (mir_obj.mir-instr-sym (& (array-ref u.fn-instrs.slots k)))]
        (when
          (and
            (>= s 0)
            (or
              (string.eq (& (array-ref u.fn-syms.slots s)) sym)
              (string.is-string-prefix-at
                (& (array-ref u.fn-syms.slots s))
                (& prefix)
                0)))
          (return true))))
    false))

;; C371 S1f: C-ABI exports (`<=4`-word stub + `__tl$c_entry`, `>4`-word GP SEH
;; wrapper, and Bool param narrowing) emit directly via MIR on Linux & Win64.
(test
  mir-c-export-linux-and-win64-stubs-wrappers-and-bool-narrow
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [src : String
      "(define (add2 [a : i64] [b : i64]) (:export-symbol \"tl_test_add2\") : i64 (+ a b))
(define (sum6 [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64]) (:export-symbol \"tl_test_sum6\") : i64 (+ a (+ b (+ c (+ d (+ e f))))))
(define (sum8 [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64] [h : i64]) (:export-symbol \"tl_test_sum8\") : i64 (+ a (+ b (+ c (+ d (+ e (+ f (+ g h))))))))
(define (bnarrow [x : bool]) (:export-symbol \"tl_test_bnarrow\") : i64 (if x 11 22))
(define (main) : i64 (+ (add2 1 2) (+ (sum6 1 2 3 4 5 6) (+ (sum8 1 2 3 4 5 6 7 8) (bnarrow true)))))
"]
    (let
      [ulin (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
      (for [nm
        (array
          "tl_test_add2"
          "tl_test_sum6"
          "tl_test_sum8"
          "tl_test_bnarrow"
          "main")]
        (test.assert-true
          (>= (unit-find-fn (& ulin) (& nm)) 0)
          (str_cat.str-cat
            "Linux MIR emits c-export/main: "
            (string.copy (& nm)))))
      (test.assert-i64-eq
        (unit-find-fn (& ulin) "__tl$c_entry")
        -1
        "Linux emits no Win64 __tl$c_entry"))
    (let
      [uwin (src-unit (& src) (be_state.CompilerBackendTarget.Windows) 2)]
      [shared : i64 (unit-find-fn (& uwin) "__tl$c_entry")]
      [add2-entry : i64 (unit-find-fn (& uwin) "tl_test_add2")]
      [add2-body : i64 (unit-find-fn (& uwin) "tl_test_add2$typelisp")]
      [sum6-entry : i64 (unit-find-fn (& uwin) "tl_test_sum6")]
      [sum8-entry : i64 (unit-find-fn (& uwin) "tl_test_sum8")]
      [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& uwin) false))]
      (test.assert-true (>= shared 0) "Win64 MIR emits __tl$c_entry")
      (test.assert-i64-eq
        (array-ref uwin.fn-units.slots shared).seh-push-count
        2
        "__tl$c_entry saves rsi/rdi in SEH")
      (test.assert-i64-eq
        (array-ref uwin.fn-units.slots shared).seh-stack-alloc
        8
        "__tl$c_entry allocates 8 bytes in SEH")
      (test.assert-true
        (and (>= add2-entry 0) (>= add2-body 0))
        "Win64 <=4-word c-export emits both stub and $typelisp body via MIR")
      (test.assert-i64-eq
        (array-ref uwin.fn-units.slots add2-entry).seh-push-count
        -1
        "Win64 <=4-word stub is leaf tail-jump without SEH proc")
      (test.assert-true
        (and
          (unit-fn-has-sym? (& uwin) add2-entry "tl_test_add2$typelisp")
          (unit-fn-has-sym? (& uwin) add2-entry "__tl$c_entry"))
        "Win64 <=4-word stub references body and __tl$c_entry")
      (test.assert-true
        (>= sum6-entry 0)
        "Win64 6-arg c-export emits wrapper via MIR")
      (test.assert-i64-eq
        (array-ref uwin.fn-units.slots sum6-entry).seh-push-count
        2
        "Win64 6-arg wrapper records 2 SEH pushes")
      (test.assert-i64-eq
        (array-ref uwin.fn-units.slots sum6-entry).seh-stack-alloc
        8
        "Win64 6-arg wrapper records 8-byte SEH stackalloc")
      (test.assert-true
        (>= sum8-entry 0)
        "Win64 8-arg c-export emits wrapper via MIR")
      (test.assert-i64-eq
        (array-ref uwin.fn-units.slots sum8-entry).seh-stack-alloc
        24
        "Win64 8-arg wrapper records 24-byte SEH stackalloc")
      (test.assert-true
        (string.contains (& obj.bytes) ".pdata")
        "Win64 COFF64 object carries .pdata for c-export wrappers"))
    (assert-exit-code (& src) "71|")))

;; C371 S1f: `main` lowers via MIR with unit return -> xorl %eax, %eax,
;; argc/argv/envp capture, and runtime global initializers.
(test
  mir-main-unit-return-and-argv-capture-linux-and-win64
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [unit-src : String
      "(define (bump [x : i64]) : i64 (+ x 1))
(define (noop) : unit (let [_ : i64 (bump 7)] unit))
(define (main) : unit (noop))
"]
    [glob-src : String
      "(define (seed) : i64 41)
(define g : i64 (seed))
(define (main) : i64 (+ g 1))
"]
    (let
      [ulin (src-unit (& unit-src) (be_state.CompilerBackendTarget.Linux) 2)]
      [m (unit-find-fn (& ulin) "main")]
      (test.assert-true (>= m 0) "Linux unit main emits via MIR"))
    (assert-exit-code (& unit-src) "0|")
    (let
      [uwin (src-unit (& glob-src) (be_state.CompilerBackendTarget.Windows) 2)]
      [m (unit-find-fn (& uwin) "main")]
      [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& uwin) false))]
      (test.assert-true (>= m 0) "Windows freestanding main emits via MIR")
      (test.assert-true
        (and
          (unit-fn-has-sym? (& uwin) m ".L_tl_argc")
          (unit-fn-has-sym? (& uwin) m ".L_tl_argv"))
        "Windows freestanding MIR main captures .L_tl_argc and .L_tl_argv")
      (test.assert-true
        (> (string.string-length (& obj.bytes)) 0)
        "Windows freestanding MIR main with global init assembles cleanly"))
    (let
      [ulcrt
        (src-unit-with-crt
          (& glob-src)
          (be_state.CompilerBackendTarget.Linux)
          2
          true)]
      [m (unit-find-fn (& ulcrt) "main")]
      (test.assert-true (>= m 0) "Linux CRT main emits via MIR")
      (test.assert-true
        (and
          (unit-fn-has-sym? (& ulcrt) m ".L_tl_argc")
          (unit-fn-has-sym? (& ulcrt) m ".L_tl_argv")
          (unit-fn-has-sym? (& ulcrt) m ".L_tl_envp"))
        "Linux CRT MIR main captures argc, argv, and envp"))))

;; C371 S1f: end-to-end optional-runtime MIR pruning keeps live runtime helpers
;; in MIR and drops dead ones (and their abort rows) on both Linux & Windows.
(test
  mir-optional-runtime-end-to-end-pruning-linux-and-win64
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [min-src : String "(import stdlib.runtime)
(define (main) : i64 42)
"]
    [use-src : String
      "(import stdlib.runtime)
(define idx : i64 1)
(define (bump) (:cold) : unit (set! idx (+ idx 1)))
(define (pick [a : (& (Array i64 4))] [i : i64]) (:cold) : i64 (array-ref a i))
(define (main) : i64 (let [a : (Array i64 4) (array 10 20 30 40)] (bump) (pick (& a) idx)))
"]
    (for [k (iterator.range 0 2)]
      (let
        [target
          (if (= k 0)
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendTarget.Windows))]
        [umin (src-unit (& min-src) target 2)]
        [uuse (src-unit (& use-src) target 2)]
        (test.assert-true
          (>= (unit-find-fn (& umin) "main") 0)
          "minimal main in MIR")
        (test.assert-i64-eq
          (unit-find-fn (& umin) "tl_oob_abort_at")
          -1
          "unused optional tl_oob_abort_at pruned from MIR")
        (test.assert-i64-eq
          (unit-find-fn (& umin) "tl_div_abort_at")
          -1
          "unused optional tl_div_abort_at pruned from MIR")
        (test.assert-true
          (>= (unit-find-fn (& uuse) "tl_oob_abort_at") 0)
          "live optional tl_oob_abort_at kept in MIR")
        (test.assert-i64-eq
          (unit-find-fn (& uuse) "tl_div_abort_at")
          -1
          "unused sibling optional tl_div_abort_at pruned from MIR")))
    (assert-exit-code (& use-src) "30|")))

;; R1 finding 1: 7+ arg c-export stack-passed bool params disable `dparam` and
;; narrow spilled stack bools with 1-byte `mov-zx` + 8-byte store at -O1 and -O2.
(test
  mir-c-export-stack-bool-param-narrowing
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [src : String
      "(define (helper [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64]) (:cold) : i64
  (+ a (+ b (+ c (+ d (+ e f))))))
(define (sbool-dparam [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [flag : bool])
  (:export-symbol \"tl_test_sbool_dparam\") : i64
  (+ a (if flag 11 22)))
(define (sbool-spill [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [flag : bool])
  (:export-symbol \"tl_test_sbool_spill\") : i64
  (let
    [ab : i64 (+ a b)]
    [cd : i64 (+ c d)]
    [ef : i64 (+ e f)]
    [s : i64 (helper a b c d e f)]
    (+ s (+ (+ a a) (+ (+ b b) (+ (+ c c) (+ (+ d d) (+ (+ e e) (+ (+ f f) (+ (+ ab ab) (+ (+ cd cd) (+ (+ ef ef) (if flag 11 22)))))))))))))
(define (main) : i64
  (+ (sbool-dparam 1 2 3 4 5 6 false)
     (+ (sbool-dparam 1 2 3 4 5 6 true)
        (+ (sbool-spill 1 0 0 0 0 0 false)
           (sbool-spill 1 0 0 0 0 0 true)))))
"]
    (for [lvl (iterator.range 1 3)]
      (let
        [ulin (src-unit (& src) (be_state.CompilerBackendTarget.Linux) lvl)]
        (for [nm (array "tl_test_sbool_dparam" "tl_test_sbool_spill")]
          (let
            [fi : i64 (unit-find-fn (& ulin) (& nm))]
            [zxs : i64 0]
            [zx-store? : bool false]
            (test.assert-true
              (>= fi 0)
              (str_cat.str-cat
                "Linux MIR emits c-export stack-bool: "
                (string.copy (& nm))))
            (let
              [fu (& (array-ref ulin.fn-units.slots fi))]
              [end : i64 (+ fu.instr-start fu.instr-len)]
              (for [k (iterator.range fu.instr-start end)]
                (let
                  [ins (& (array-ref ulin.fn-instrs.slots k))]
                  (when
                    (and
                      (= (cast ins.op : i64) mir_obj.mir-op-mov-zx)
                      (= (cast ins.width : i64) 1))
                    (+= zxs 1)
                    (let
                      [zreg : i64 (cast ins.dst : i64)]
                      (for [m (iterator.range (+ k 1) end)]
                        (let
                          [nxt (& (array-ref ulin.fn-instrs.slots m))]
                          (when
                            (and
                              (= (cast nxt.op : i64) mir_obj.mir-op-store-r)
                              (= (cast nxt.width : i64) 8)
                              (= (cast nxt.src1 : i64) mir_leaf.r-rsp)
                              (= (cast nxt.src2 : i64) zreg))
                            (set! zx-store? true)
                            (break))
                          (when (= (written-dst (deref nxt)) zreg) (break)))))))))
            (test.assert-true
              (>= zxs 1)
              (str_cat.str-cat
                "c-export stack-bool emits 1-byte mov-zx: "
                (string.copy (& nm))))
            (when
              (or (= lvl 1) (string.eq (& nm) "tl_test_sbool_spill"))
              (test.assert-true
                zx-store?
                (str_cat.str-cat
                  "spilled c-export stack-bool narrows with mov-zx 1 + 8-byte rsp store: "
                  (string.copy (& nm)))))))))
    ;; Verify `emit-entry-moves-emerg!` spilled stack-bool narrowing both with a
    ;; free caller scratch and via the `emerg-off` spill fallback.
    (let
      [pslots : (__tl_dyn-array ir.CompilerIrParam)
        (__tl_make-array ir.CompilerIrParam 7)]
      [refs : (__tl_dyn-array bool) (__tl_make-array bool 7)]
      [regs : (__tl_dyn-array i64) (__tl_make-array i64 7)]
      [slots : (__tl_dyn-array i64) (__tl_make-array i64 7)]
      [regs1 : (__tl_dyn-array i64) (__tl_make-array i64 7)]
      [tys : (__tl_dyn-array i64) (__tl_make-array i64 7)]
      [ppos : (__tl_dyn-array i64) (__tl_make-array i64 7)]
      (for [i (iterator.range 0 7)]
        (set!
          (array-ref pslots i)
          (ir.CompilerIrParam.Param
            ""
            (if (= i 6)
              (ast.AstType.Bool)
              (ast.AstType.I64))
            i))
        (set! (array-ref refs i) (= i 6))
        (set!
          (array-ref regs i)
          (if (= i 6)
            mir_leaf.reg-spill
            0))
        (set!
          (array-ref slots i)
          (if (= i 6)
            16
            -1))
        (set! (array-ref regs1 i) -1)
        (set!
          (array-ref tys i)
          (if (= i 6)
            65
            8))
        (set! (array-ref ppos i) i))
      (let
        [params (ir.CompilerIrParamSeq pslots 7)]
        [fn-abi (abi.CompilerRegTargetAbi.Linux)]
        [b1 (mir_obj.mir-fn-builder-new)]
        [b2 (mir_obj.mir-fn-builder-new)]
        [b3 (mir_obj.mir-fn-builder-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b1))
        (test.assert-true
          (mir_leaf.emit-entry-moves-emerg!
            (&mut b1)
            fn-abi
            (& params)
            (& refs)
            (& regs)
            (& slots)
            (& regs1)
            (& tys)
            (& ppos)
            64
            0
            mir_leaf.no-slot
            true)
          "spilled stack bool narrows using free caller reg")
        (test.assert-i64-eq b1.instrs.len 3 "load + mov-zx 1 + store-r 8")
        (test.assert-i64-eq
          (cast (array-ref b1.instrs.slots 1).op : i64)
          mir_obj.mir-op-mov-zx
          "middle op is mov-zx")
        (test.assert-i64-eq
          (cast (array-ref b1.instrs.slots 1).width : i64)
          1
          "mov-zx width is 1")
        (test.assert-i64-eq
          (cast (array-ref b1.instrs.slots 2).op : i64)
          mir_obj.mir-op-store-r
          "final op is store-r")
        (test.assert-i64-eq
          (cast (array-ref b1.instrs.slots 2).width : i64)
          8
          "store-r width is 8")
        (mir_obj.mir-fn-builder-begin-block! (&mut b2))
        (test.assert-true
          (not
            (mir_leaf.emit-entry-moves-emerg!
              (&mut b2)
              fn-abi
              (& params)
              (& refs)
              (& regs)
              (& slots)
              (& regs1)
              (& tys)
              (& ppos)
              64
              mir_leaf.caller-gp-mask
              mir_leaf.no-slot
              true))
          "spilled stack bool requests emerg retry when no caller reg free")
        (mir_obj.mir-fn-builder-begin-block! (&mut b3))
        (test.assert-true
          (mir_leaf.emit-entry-moves-emerg!
            (&mut b3)
            fn-abi
            (& params)
            (& refs)
            (& regs)
            (& slots)
            (& regs1)
            (& tys)
            (& ppos)
            64
            mir_leaf.caller-gp-mask
            32
            true)
          "spilled stack bool narrows via emerg-off when all caller regs busy")
        (test.assert-i64-eq
          b3.instrs.len
          5
          "save r10 + load + mov-zx 1 + store-r 8 + restore r10")))
    ;; dparam(false)=23, dparam(true)=12,
    ;; spill(false)=1+2+2+22=27, spill(true)=1+2+2+11=16 -> 23+12+27+16=78.
    (assert-exit-code (& src) "78|")))

;; R1 finding 2: `: unit` `main` tail-calling an inline memory helper clears
;; `%rax` with a 4-byte `mov-ri 0` (`xorl %eax, %eax`) before returning.
(test
  mir-unit-main-tail-call-inline-mem-helper-zeroes-rax
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [src : String
      "(define g-slot : i64 0)
(define (dirty) (:cold) : i64 42)
(define (main) : unit
  (let [v : i64 (dirty)]
    (unsafe (volatile-store! (ptr-addr-of g-slot) v))))
"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (src-unit (& src) target 2)]
        [m : i64 (unit-find-fn (& u) "main")]
        [zero-rax? : bool false]
        (test.assert-true
          (>= m 0)
          "unit main tail-calling inline mem helper uses MIR")
        (test.assert-true
          (not (unit-fn-has-sym? (& u) m "tl_volatile_i64_store_ptr"))
          "volatile-store! lowers inline in main")
        (let
          [fu (& (array-ref u.fn-units.slots m))]
          (for [k
            (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
            (let
              [ins (& (array-ref u.fn-instrs.slots k))]
              (when
                (and
                  (= (cast ins.op : i64) mir_obj.mir-op-mov-ri)
                  (= (cast ins.width : i64) 4)
                  (= (cast ins.dst : i64) mir_leaf.r-rax)
                  (= ins.imm 0))
                (set! zero-rax? true)))))
        (test.assert-true
          zero-rax?
          "unit main tail-calling inline mem helper emits 4-byte mov-ri 0 to %rax")))
    (assert-exit-code (& src) "0|")))

;; R1 finding 3: `pack-arg-home!` must not rehome a 2-word local with >1 def
;; (earlier Pack or Param) into call-arg regs, which would clobber live args.
(test
  mir-pack-arg-home-skips-multi-def-group
  (let
    [text : String
      "function @consume(p=%0:String, k=%1:i64) -> i64 vars 5 cold {
entry:
  %2 = word %0, 0 : i64
  %3 = word %0, 1 : i64
  %4 = add %2, %3 : i64
  %4 = add %4, %1 : i64
  return %4
}
function @redef_local(a=%0:i64, b=%1:i64) -> i64 vars 6 {
entry:
  %2 = pack [100, 200] : String
  %3 = add %0, %1 : i64
  %4 = add %3, 1 : i64
  %2 = pack [%3, %4] : String
  %5 = call consume(%2, %4) : i64
  return %5
}
function @redef_param(p=%0:String, a=%1:i64, b=%2:i64) -> i64 vars 6 {
entry:
  %3 = add %1, %2 : i64
  %4 = add %3, 2 : i64
  %0 = pack [%3, %4] : String
  %5 = call consume(%0, %4) : i64
  return %5
}"]
    [body : String
      "entry:
  %0 = call redef_local(3, 4) : i64
  %1 = pack [1, 2] : String
  %2 = call redef_param(%1, 5, 6) : i64
  %3 = add %0, %2 : i64
  return %3"]
    [u (ir-exec-unit (& text) (be_state.CompilerBackendTarget.Linux) 2)]
    [mir-out (ir-build-run (& text) (& body))]
    (test.assert-true
      (>= (unit-fn-frame (& u) "redef_local") 0)
      "redef_local uses MIR")
    (test.assert-true
      (>= (unit-fn-frame (& u) "redef_param") 0)
      "redef_param uses MIR")
    (when
      (cfg linux true false)
      (test.assert-true
        (string.eq (& mir-out) "60|")
        "multi-def Pack+Call preserves live arg regs"))))

;; R1 finding 4: `hoist-loop-consts!` under `per-ins?` pins hoisted caller-saved
;; regs in both low and high 16 bits of `busy.regs[bi]` so `ctx-free-mask` in
;; `emit-phi-edge!` cannot pick and clobber them.
(test
  mir-hoist-loop-consts-per-ins-pins-low-16-bits
  (let
    [blks
      (irt.blocks
        "entry:
  jump loop
loop:
  %2 = phi [%0, entry], [%4, loop] : i64
  %3 = phi [0, entry], [%5, loop] : i64
  %4 = add %2, 4294967297 : i64
  %5 = add %3, 1 : i64
  %6 = lt %5, %1 : i64
  branch %6, loop, exit
exit:
  return %4")]
    [regs : (__tl_dyn-array i64) (__tl_make-array i64 7)]
    [tys : (__tl_dyn-array i64) (__tl_make-array i64 7)]
    (for [i (iterator.range 0 7)]
      (set! (array-ref regs i) 0)
      (set! (array-ref tys i) 8))
    (let
      [ctx : mir_leaf.LeafCtx
        (mir_leaf.LeafCtx
          0
          false
          regs
          (no-vars)
          (no-vars)
          (__tl_make-array ir.CompilerIrValue 7)
          (__tl_make-array ir.CompilerIrValue 7)
          (no-vars)
          tys
          (no-vars)
          (no-vars)
          (no-vars)
          (no-vars)
          (no-vars)
          (no-vars)
          (lmap.with-capacity 1)
          8
          0
          -1
          -1
          0
          0
          (array 0 0 0 0 0 0 0 0)
          0
          false
          0
          false
          (__tl_make-array bool 0)
          0
          0
          (lmap.with-capacity 1)
          false
          0
          false
          false
          (__tl_make-array mir_leaf.MirAddr 7)
          false
          (no-vars)
          (no-vars)
          (__tl_make-array i64 0)
          (wrap.wrap-new 0)
          (__tl_make-array i64 0)
          0
          (no-vars)
          -1
          0
          (array 0 0 0 0)
          (array 0 0 0 0)
          false
          mir_leaf.no-slot
          mir_leaf.no-slot
          false
          false
          0
          (make-array i64 10)
          0
          0
          0
          false
          (__tl_make-array i64 0)
          false
          true
          0
          (earlier_checks.new))]
      [bregs : (__tl_dyn-array (__tl_dyn-array i64))
        (__tl_make-array (__tl_dyn-array i64) 3)]
      ;; Leave only rax (0), rcx (1), and r11 (11) free in loop so s1/s2 take
      ;; rax/rcx and hoisting picks caller-saved r11.
      [loop-busy : i64
        (bit-and
          mir_leaf.caller-gp-mask
          (bit-not (bit-or (shl 1 0) (bit-or (shl 1 1) (shl 1 11)))))]
      [b0 : (__tl_dyn-array i64) (__tl_make-array i64 1)]
      [b1 : (__tl_dyn-array i64) (__tl_make-array i64 6)]
      [b2 : (__tl_dyn-array i64) (__tl_make-array i64 1)]
      (for [k (iterator.range 0 6)]
        (set! (array-ref b1 k) loop-busy))
      (set! (array-ref bregs 0) b0)
      (set! (array-ref bregs 1) b1)
      (set! (array-ref bregs 2) b2)
      (let
        [busy : mir_leaf.Busy (mir_leaf.Busy bregs mir_leaf.caller-gp-mask)]
        (match (& blks)
          [(Array seq)
            (mir_leaf.hoist-loop-consts! (&mut ctx) (&mut busy) seq)
            (test.assert-i64-eq ctx.hoist-loop 1 "hoists from loop block 1")
            (test.assert-i64-eq ctx.hoist-cnt 1 "hoists one wide immediate")
            (let
              [hr : i64 (array-ref ctx.hoist-regs 0)]
              [hbit : i64 (shl 1 hr)]
              (test.assert-i64-eq hr 11 "hoisted reg is caller-saved r11")
              (for [k (iterator.range 0 6)]
                (let
                  [entry : i64 (array-ref (array-ref busy.regs 1) k)]
                  (test.assert-true
                    (!= (bit-and entry hbit) 0)
                    "hoisted reg is pinned in busy.regs low 16 bits")
                  (test.assert-true
                    (!= (bit-and entry (shl hbit 16)) 0)
                    "hoisted reg is pinned in busy.regs high 16 bits")))
              (mir_leaf.scratch-at! (&mut ctx) (& busy) 1 5 6)
              (test.assert-true
                (!= (bit-and ctx.used hbit) 0)
                "scratch-at! preserves hoisted reg in ctx.used")
              (test.assert-i64-eq
                (bit-and (mir_leaf.ctx-free-mask (& ctx)) hbit)
                0
                "ctx-free-mask excludes hoisted caller-saved reg for emit-phi-edge!"))])))))

;; Regression for PR #12233 (`cvp_range_divmod_wrap_overflow_opt2`):
;; `hoist-loop-consts!` without `per-ins?` (`busy-none`) must still exclude
;; `fixed-regs` of loop instructions (e.g. %rax/%rdx for div/mod) so hoisted
;; wide immediates are not clobbered by the loop body.
(test
  mir-hoist-loop-consts-non-per-ins-excludes-fixed-regs
  (let
    [blks
      (irt.blocks
        "entry:
  jump loop
loop:
  %2 = phi [%0, entry], [%5, loop] : i64
  %3 = phi [0, entry], [%6, loop] : i64
  %4 = mul %3, 100000000000000000 : i64
  %5 = mod %4, 1000000007 : i64
  %6 = add %3, 1 : i64
  %7 = lt %6, %1 : i64
  branch %7, loop, exit
exit:
  return %5")]
    [regs : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    [tys : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (for [i (iterator.range 0 8)]
      (set! (array-ref regs i) 6)
      (set! (array-ref tys i) 8))
    ;; Mark rsi(6), rdi(7), r8(8), r9(9) used; s1=rcx(1), s2=r10(10).
    ;; Only rax(0), rdx(2), and r11(11) remain unused in caller-gp-mask.
    (let
      [used-mask : i64
        (bit-or (bit-or (shl 1 6) (shl 1 7)) (bit-or (shl 1 8) (shl 1 9)))]
      [ctx : mir_leaf.LeafCtx
        (mir_leaf.LeafCtx
          0
          false
          regs
          (no-vars)
          (no-vars)
          (__tl_make-array ir.CompilerIrValue 8)
          (__tl_make-array ir.CompilerIrValue 8)
          (no-vars)
          tys
          (no-vars)
          (no-vars)
          (no-vars)
          (no-vars)
          (no-vars)
          (no-vars)
          (lmap.with-capacity 1)
          8
          used-mask
          1
          10
          0
          0
          (array 0 0 0 0 0 0 0 0)
          0
          false
          0
          false
          (__tl_make-array bool 0)
          0
          0
          (lmap.with-capacity 1)
          false
          0
          false
          false
          (__tl_make-array mir_leaf.MirAddr 8)
          false
          (no-vars)
          (no-vars)
          (__tl_make-array i64 0)
          (wrap.wrap-new 0)
          (__tl_make-array i64 0)
          0
          (no-vars)
          -1
          0
          (array 0 0 0 0)
          (array 0 0 0 0)
          false
          mir_leaf.no-slot
          mir_leaf.no-slot
          false
          false
          0
          (make-array i64 10)
          0
          0
          0
          false
          (__tl_make-array i64 0)
          false
          true
          0
          (earlier_checks.new))]
      [busy : mir_leaf.Busy (mir_leaf.busy-none)]
      (match (& blks)
        [(Array seq)
          (mir_leaf.hoist-loop-consts! (&mut ctx) (&mut busy) seq)
          (test.assert-i64-eq ctx.hoist-loop 1 "hoists from loop block 1")
          (test.assert-i64-eq ctx.hoist-cnt 1 "hoists one wide immediate")
          (test.assert-i64-eq
            (array-ref ctx.hoist-regs 0)
            11
            "skips fixed div/mod regs rax/rdx and picks r11")
          (test.assert-true
            (!= (bit-and ctx.used (shl 1 11)) 0)
            "pins hoisted reg in ctx.used")]))))

;; Group A items 1 & 2: extern RIP+disp field/compare fold (with >64KiB cap),
;; empty-base SIB for power-of-two mul+add, colliding-dest mul-add swap, and
;; mul-40 (5*8) GEP decomposition.
(test
  mir-group-a-extern-rip-disp-and-lea-scaling
  (cbi.compiler-builtin-initialize-for-parse!)
  ;; Item 1: extern RIP+disp field load & compare fold + >65536 cap.
  (let
    [text
      "extern @ext_word symbol \"ext_word\" : i64 abi c
extern @ext_pair symbol \"ext_pair\" : (Array i32 2) abi c
extern @ext_huge symbol \"ext_huge\" : (Array u8 1048576) abi c
function @cmp_ext(x=%0:i64) -> i64 vars 4 {
entry:
  %3 = load &@ext_word : i64
  %1 = lt %0, %3 : i64
  branch %1, t, f
t:
  return 1
f:
  return 0
}
function @field_ext() -> i64 vars 4 {
entry:
  %0 = gep &@ext_pair, 1 : i32
  %1 = load %0 : i32
  %2 = cast %1 : i32 to i64
  return %2
}
function @huge_ext() -> i64 vars 4 {
entry:
  %0 = gep &@ext_huge, 131072 : u8
  %1 = load %0 : i64
  return %1
}
function @chained_huge_ext() -> i64 vars 4 {
entry:
  %0 = gep &@ext_huge, 65536 : u8
  %1 = gep %0, 8388608 : u8
  %2 = load %1 : i64
  return %2
}
function @chained_over_cap_ext() -> i64 vars 4 {
entry:
  %0 = gep &@ext_huge, 65536 : u8
  %1 = gep %0, 1 : u8
  %2 = load %1 : i64
  return %2
}
function @chained_in_cap_ext() -> i64 vars 4 {
entry:
  %0 = gep &@ext_huge, 32768 : u8
  %1 = gep %0, 32768 : u8
  %2 = load %1 : i64
  return %2
}
function @chained_neg_ext() -> i64 vars 4 {
entry:
  %0 = gep &@ext_huge, 16 : u8
  %1 = gep %0, -32 : u8
  %2 = load %1 : i64
  return %2
}"]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    [u0 (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 0 true)]
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "cmp_ext" mir_obj.mir-op-lea-sym)
      0
      "extern compare folds without lea-sym")
    (test.assert-true
      (>= (unit-fn-rip-count (& u) "cmp_ext" mir_obj.mir-op-cmp-mr) 1)
      "extern compare emits RIP-relative memory compare")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "field_ext" mir_obj.mir-op-lea-sym)
      0
      "extern +4 field load folds without lea-sym")
    (test.assert-true
      (>= (unit-fn-rip-count (& u) "field_ext" mir_obj.mir-op-load) 1)
      "extern +4 field load emits RIP+disp load")
    (test.assert-true
      (>= (unit-fn-op-count (& u) "huge_ext" mir_obj.mir-op-lea-sym) 1)
      "extern >64KiB offset stays off RIP+disp to avoid PC32 overflow")
    ;; Chained GEPs from extern globals must preserve extern provenance and
    ;; keep every RIP+disp offset within [0, 65536] at both -O2 and -O0.
    (test.assert-i64-eq
      (unit-fn-rip-count (& u) "chained_huge_ext" mir_obj.mir-op-load)
      0
      "chained extern GEP 65536+8388608 must not fold into RIP+disp load")
    (test.assert-i64-eq
      (unit-fn-rip-count (& u) "chained_over_cap_ext" mir_obj.mir-op-load)
      0
      "chained extern GEP 65536+1 must not fold into RIP+disp load")
    (test.assert-true
      (>= (unit-fn-rip-count (& u) "chained_in_cap_ext" mir_obj.mir-op-load) 1)
      "chained extern GEP 32768+32768 still folds within 64KiB cap")
    (test.assert-i64-eq
      (unit-fn-rip-count (& u) "chained_neg_ext" mir_obj.mir-op-load)
      0
      "chained extern GEP 16-32 must not fold negative RIP+disp load")
    (for [pass (iterator.range 0 2)]
      (let
        [uu
          (if (= pass 0)
            (& u)
            (& u0))]
        (for [i (iterator.range 0 uu.fn-instrs.len)]
          (let
            [ins : mir_obj.MirInstr (array-ref uu.fn-instrs.slots i)]
            (when
              (= (cast ins.src1 : i64) mir_obj.mir-rip-reg)
              (let
                [d : i64 (mir_obj.mir-instr-disp ins)]
                (test.assert-true
                  (and (>= d 0) (<= d 65536))
                  "all extern RIP+disp operands stay in [0, 65536]"))))))))
  ;; Item 2: power-of-two empty-base SIB, colliding-dest swap, and 40=5*8 GEP.
  (let
    [src
      "(define (shl4_add3 [x : i64]) (:export-symbol \"_shl4_add3\") : i64 (+ (shl x 2) 3))
(define (heap_children [i : i64]) (:export-symbol \"_heap_children\") : i64
  (let [l (+ (* i 2) 1)]
       [r (+ (* i 2) 2)]
    (bit-xor l r)))
(define (slot40 [p : (Ptr u8)] [idx : i64]) (:export-symbol \"_slot40\") : (Ptr u8)
  (unsafe (ptr-offset p (* idx 40))))
(define (main) : i64
  (let [buf : (Array i64 16) (array 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15)]
       [p : (Ptr u8) (unsafe (ptr-cast (ptr-addr-of buf) : (Ptr u8)))]
       [q : (Ptr i64) (unsafe (ptr-cast (slot40 p 2) : (Ptr i64)))]
    (+ (+ (shl4_add3 5) (heap_children 7)) (unsafe (ptr-read q)))))"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    ;; shl4_add3 uses empty-base SIB lea-idx (src1 == mir-no-reg) and 0 shifts.
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "_shl4_add3" mir_obj.mir-op-shift-imm)
      0
      "shl4_add3 folds (shl x 2)+3 into empty-base SIB lea without shift")
    (let
      [found-empty-base : bool false]
      (for [fi (iterator.range 0 u.fn-units.len)]
        (let
          [fu (& (array-ref u.fn-units.slots fi))]
          (when
            (string.contains (& fu.symbol) "_shl4_add3")
            (for [k
              (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
              (let
                [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots k)]
                (when
                  (and
                    (= (cast ins.op : i64) mir_obj.mir-op-lea-idx)
                    (= (cast ins.src1 : i64) mir_obj.mir-no-reg)
                    (= (cast ins.scale : i64) 2)
                    (= ins.imm 3))
                  (set! found-empty-base true)))))))
      (test.assert-true
        found-empty-base
        "shl4_add3 emits lea-idx 3(,%idx,4) with empty base"))
    ;; heap_children emits two lea-idx without extra add-ri.
    (test.assert-true
      (>= (unit-fn-op-count (& u) "_heap_children" mir_obj.mir-op-lea-idx) 2)
      "heap_children schedules colliding-dest mul-add into two lea-idx")
    ;; slot40 decomposes *40 into lea (5x) + scale-8 load/lea with 0 imul.
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "_slot40" mir_obj.mir-op-imul-ri)
      0
      "slot40 decomposes mul-40 GEP without imul-ri")
    (test.assert-true
      (>= (unit-fn-op-count (& u) "_slot40" mir_obj.mir-op-lea-idx) 1)
      "slot40 uses lea-idx for 5x factor")
    (assert-exit-code (& src) "64|")))

;; Group A items 3, 4, 5, 6, 7, 8: cold divmod + warm high-bit u64, result-live
;; global RMW fold+reload, volatile-store indexed address, extended compact-block
;; spill look-back, sub-flags across spill store, and constant-index abort thunk.
(test
  mir-group-a-divmod-rmw-volatile-spill-subflags-abort
  (cbi.compiler-builtin-initialize-for-parse!)
  ;; Item 3: cold compact idiv/div (0 movabsq) & warm high-bit u64 (0 div).
  (let
    [src
      "(define (cold_sdiv [x : i64]) (:export-symbol \"_cold_sdiv\") (:cold) : i64 (/ x 10))
(define (cold_urem [x : u64]) (:export-symbol \"_cold_urem\") (:cold) : u64 (% x (cast 10 : u64)))
(define (warm_hidiv [x : u64]) (:export-symbol \"_warm_hidiv\") : u64 (/ x (cast 10000000000000000000 : u64)))
(define (warm_hirem [x : u64]) (:export-symbol \"_warm_hirem\") : u64 (% x (cast 10000000000000000000 : u64)))
(define (main) : i64
  (+ (+ (cold_sdiv 73) (cast (cold_urem (cast 73 : u64)) : i64))
     (+ (cast (warm_hidiv (cast 10000000000000000005 : u64)) : i64)
        (cast (warm_hirem (cast 10000000000000000005 : u64)) : i64))))"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "_cold_sdiv" mir_obj.mir-op-muldiv)
      1
      "cold signed const div uses compact muldiv")
    (test.assert-i64-eq
      (unit-fn-cc (& u) "_cold_sdiv" mir_obj.mir-op-muldiv)
      3
      "cold signed const div emits idiv (cc=3), not magic imul")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "_cold_urem" mir_obj.mir-op-muldiv)
      1
      "cold unsigned const rem uses compact muldiv")
    (test.assert-i64-eq
      (unit-fn-cc (& u) "_cold_urem" mir_obj.mir-op-muldiv)
      2
      "cold unsigned const rem emits div (cc=2)")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "_warm_hidiv" mir_obj.mir-op-muldiv)
      0
      "warm high-bit u64 div uses cmp/setae with zero div")
    (test.assert-true
      (>= (unit-fn-op-count (& u) "_warm_hidiv" mir_obj.mir-op-setcc) 1)
      "warm high-bit u64 div emits setcc")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "_warm_hirem" mir_obj.mir-op-muldiv)
      0
      "warm high-bit u64 rem uses sub/cmovb with zero div")
    (test.assert-true
      (>= (unit-fn-op-count (& u) "_warm_hirem" mir_obj.mir-op-cmovcc) 1)
      "warm high-bit u64 rem emits cmovcc")
    (assert-exit-code (& src) "16|"))
  ;; Item 4: result-live global RMW folds into alu-mr + reload.
  (let
    [src
      "(define g_cnt : i64 0)
(define (bump_and_use [d : i64] [acc : i64]) (:export-symbol \"_bump_and_use\") : i64
  (let [nv (+ g_cnt d)]
    (set! g_cnt nv)
    (+ acc nv)))
(define (main) : i64
  (bump_and_use 5 10))"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "_bump_and_use" mir_obj.mir-op-alu-mr)
      1
      "result-live global RMW emits folded memory-dest alu-mr")
    (assert-exit-code (& src) "15|"))
  ;; Item 5: volatile-store indexed address emits store-r directly without lea.
  (let
    [src
      "(unsafe (extern (vstore32 [p : (MutPtr i32)] [v : i32]) : unit (:symbol \"tl_volatile_i32_store_ptr\")))
(define (wipe_idx [buf : (MutPtr u8)] [n : i64]) (:cold) : unit
  (let [i : i64 0]
    (while (< i n)
      (unsafe (vstore32 (ptr-cast (ptr-offset buf i) : (MutPtr i32)) (cast 0 : i32)))
      (set! i (+ i 4)))))
(define (main) : i64
  (let [a : (Array u8 16) (array 9 9 9 9 9 9 9 9 9 9 9 9 9 9 9 9)]
    (unsafe (wipe_idx (ptr-cast (ptr-addr-of a) : (MutPtr u8)) 16))
    (+ 42 (cast (array-ref a 0) : i64))))"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "_wipe_idx" mir_obj.mir-op-lea-idx)
      0
      "volatile store folds indexed address without lea-idx")
    (test.assert-true
      (>= (unit-fn-op-count (& u) "_wipe_idx" mir_obj.mir-op-store-r) 1)
      "volatile store emits direct indexed store-r"))
  ;; Item 6: compact-block-xmm! look-back > 5 past disjoint rsp stores and mov-ri.
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [tails (mir_leaf.tail-ends-new)]
    [rsp : i64 abi.compiler-reg-id-rsp]
    [rax : i64 abi.compiler-reg-id-rax]
    [r9 : i64 9]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    ;; Store %rax -> 48(%rsp), then 6 non-clobbering instructions, then reload 48(%rsp) -> %r9.
    (mir_leaf.rsp-store-r! (&mut b) rax 48)
    (for [k (iterator.range 0 6)]
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-mov-ri
        8
        0
        (+ 10 (% k 2))
        0
        0
        0
        0
        (+ k 1)))
    (push-load! (&mut b) r9 rsp 48)
    (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut tails))
    (let
      [last : mir_obj.MirInstr (array-ref b.instrs.slots (- b.instrs.len 1))]
      (test.assert-i64-eq
        (cast last.op : i64)
        mir_obj.mir-op-mov-rr
        "spill reload 7 instrs after store forwards to mov-rr")
      (test.assert-i64-eq (cast last.dst : i64) r9 "forwarded dst is %r9")
      (test.assert-i64-eq (cast last.src1 : i64) rax "forwarded src is %rax")))
  ;; Item 7: sub-flags-cc skips trailing spill store-r and drops redundant cmp.
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [regs : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    [slots : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    [tys : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    (for [k (iterator.range 0 4)]
      (set! (array-ref regs k) -1)
      (set! (array-ref slots k) mir_leaf.no-slot)
      (set! (array-ref tys k) 40))
    ;; %0 in rdi (7), %1 in rsi (6), %2 = sub %0, %1 spilled to slot 24.
    (set! (array-ref regs 0) 7)
    (set! (array-ref regs 1) 6)
    (set! (array-ref regs 2) mir_leaf.reg-spill)
    (set! (array-ref slots 2) 24)
    (let
      [blks
        (irt.blocks
          "entry:
  %2 = sub %0, %1 : u64
  %3 = lt %0, %1 : u64
  branch %3, a, b
a:
  return %2
b:
  return %0")]
      [ctx : mir_leaf.LeafCtx
        (mir_leaf.LeafCtx
          0
          true
          regs
          (no-vars)
          slots
          (__tl_make-array ir.CompilerIrValue 4)
          (__tl_make-array ir.CompilerIrValue 4)
          (no-vars)
          tys
          (no-vars)
          (no-vars)
          (no-vars)
          (no-vars)
          (no-vars)
          (no-vars)
          (lmap.with-capacity 1)
          8
          0
          -1
          -1
          0
          0
          (array 0 0 0 0 0 0 0 0)
          0
          false
          0
          false
          (__tl_make-array bool 0)
          0
          0
          (lmap.with-capacity 1)
          false
          0
          false
          false
          (__tl_make-array mir_leaf.MirAddr 4)
          false
          (no-vars)
          (no-vars)
          (__tl_make-array i64 0)
          (wrap.wrap-new 0)
          (__tl_make-array i64 0)
          0
          (no-vars)
          -1
          0
          (array 0 0 0 0)
          (array 0 0 0 0)
          false
          mir_leaf.no-slot
          mir_leaf.no-slot
          false
          false
          0
          (make-array i64 10)
          0
          0
          0
          false
          (__tl_make-array i64 0)
          false
          true
          0
          (earlier_checks.new))]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      ;; Emit `mov %rdi,%r8; sub %rsi,%r8; mov %r8,24(%rsp)` matching spilled sub.
      (mir_leaf.rr! (&mut b) 8 7)
      (mir_leaf.alu! (&mut b) mir_obj.mir-op-alu-rr 8 mir_obj.mir-alu-sub 8 6 0)
      (mir_leaf.rsp-store-r! (&mut b) 8 24)
      (match (& blks)
        [(Array seq)
          (let
            [ins (mir_leaf.blk-instrs seq 0)]
            [cc : i64
              (mir_leaf.sub-flags-cc
                (& b)
                (& ctx)
                ins
                1
                (& (ir.CompilerIrBinOp.Lt))
                (& (ir.CompilerIrValue.Var 0))
                (& (ir.CompilerIrValue.Var 1))
                40)]
            (test.assert-i64-eq
              cc
              2
              "sub-flags-cc reuses CF (jb=2) across trailing spill store-r"))])))
  ;; Item 8: constant-index bounds abort calls COMDAT thunk `tl_abort_thunk.o.I2_*`.
  (let
    [src
      "(define (get2 [xs : (__tl_dyn-array i64)] [poke : i64]) : i64
  (if (< poke 0)
    (get2 xs (+ poke 1))
    (array-ref xs 2)))
(define (main) : i64
  (let [xs : (__tl_dyn-array i64) (__tl_make-array i64 5)]
    (set! (array-ref xs 2) 42)
    (get2 xs 0)))"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    (let
      [calls-thunk : bool false]
      [has-thunk-unit : bool false]
      (for [fi (iterator.range 0 u.fn-units.len)]
        (let
          [sym (& (array-ref u.fn-units.slots fi).symbol)]
          (when
            (and
              (string.contains sym "_get2")
              (unit-fn-has-sym? (& u) fi "tl_abort_thunk.o.I2_rsi"))
            (set! calls-thunk true))
          (when
            (string.eq sym "tl_abort_thunk.o.I2_rsi")
            (set! has-thunk-unit true))))
      (test.assert-true
        calls-thunk
        "constant-index bounds abort calls COMDAT immediate-index thunk")
      (test.assert-true
        has-thunk-unit
        "unit commits the COMDAT tl_abort_thunk.o.I2_rsi function"))
    (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))
    unit))

;; Group A item 9: layout sinking of loop-internal sentinel arms and cold-callee
;; arms behind hot fallthrough/returns.
(test
  mir-group-a-layout-sink-sentinel-and-cold-callee
  (cbi.compiler-builtin-initialize-for-parse!)
  ;; Cold callee arm sinks behind hot return.
  (let
    [src
      "(define (cold_helper [x : i64]) (:cold) : i64
  (let [a (+ (* x 3) 7)]
       [b (+ (* a 5) 11)]
    (bit-xor a b)))
(define (warm_dispatch [flag : i64] [x : i64]) : i64
  (let [v : i64
          (if (= flag 0)
            (cold_helper x)
            (+ x 5))]
    (+ v 1)))
(define (main) : i64
  (+ (warm_dispatch 1 10) (warm_dispatch 0 2)))"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
    ;; warm_dispatch: hot ret appears before the cold call-sym block.
    (let
      [ret-pos : i64 -1]
      [call-pos : i64 -1]
      (for [fi (iterator.range 0 u.fn-units.len)]
        (let
          [fu (& (array-ref u.fn-units.slots fi))]
          (when
            (string.contains (& fu.symbol) "_warm_dispatch")
            (for [k (iterator.range 0 fu.instr-len)]
              (let
                [ins : mir_obj.MirInstr
                  (array-ref u.fn-instrs.slots (+ fu.instr-start k))]
                [op : i64 (cast ins.op : i64)]
                (when
                  (and (= op mir_obj.mir-op-ret) (< ret-pos 0))
                  (set! ret-pos k))
                (when
                  (and (= op mir_obj.mir-op-call-sym) (< call-pos 0))
                  (set! call-pos k)))))))
      (test.assert-true
        (and (>= ret-pos 0) (> call-pos ret-pos))
        "warm_dispatch sinks cold-callee arm behind hot return"))
    (assert-exit-code (& src) "82|"))
  ;; Direct layout-blocks-core! test: sentinel arm inside a loop sinks behind
  ;; the loop latch.
  (let
    [blks
      (irt.blocks
        "entry:
  jump loop
loop:
  %1 = phi [0, entry], [%5, merge] : i64
  %2 = phi [0, entry], [%6, merge] : i64
  %3 = lt %1, 10 : i64
  branch %3, hot, sent
hot:
  %4 = add %1, 100 : i64
  jump merge
sent:
  jump merge
merge:
  %7 = phi [%4, hot], [-1, sent] : i64
  %5 = add %1, 1 : i64
  %6 = add %2, %7 : i64
  %8 = lt %5, %0 : i64
  branch %8, loop, exit
exit:
  return %6")]
    (match (& blks)
      [(Array seq)
        (let
          [lbls : lmap.Map (lmap.with-capacity 8)]
          [order : (__tl_dyn-array i64) (__tl_make-array i64 seq.len)]
          [pos : (__tl_dyn-array i64) (__tl_make-array i64 seq.len)]
          (for [bi (iterator.range 0 seq.len)]
            (match (& (array-ref seq.slots bi))
              [(Block l _) (lmap.insert! lbls l bi)]))
          (mir_leaf.layout-blocks-core!
            seq
            (& (__tl_make-array i64 0))
            0
            (& lbls)
            (& (__tl_make-array bool 0))
            (& (__tl_make-array bool 0))
            false
            (&mut order)
            (&mut pos))
          ;; sent is block 3, merge is block 4: sent (-1) must sink past merge.
          (test.assert-true
            (> (array-ref pos 3) (array-ref pos 4))
            "loop-internal -1 sentinel arm sinks past loop merge/latch"))]))
  ;; So does a positive literal arm: the likelier arm falls into the merge.
  (let
    [blks
      (irt.blocks
        "entry:
  jump loop
loop:
  %1 = phi [0, entry], [%5, merge] : i64
  %2 = phi [0, entry], [%6, merge] : i64
  %3 = lt %1, 10 : i64
  branch %3, hot, clamp
hot:
  %4 = add %1, 100 : i64
  jump merge
clamp:
  jump merge
merge:
  %7 = phi [%4, hot], [2, clamp] : i64
  %5 = add %1, 1 : i64
  %6 = add %2, %7 : i64
  %8 = lt %5, %0 : i64
  branch %8, loop, exit
exit:
  return %6")]
    (match (& blks)
      [(Array seq)
        (let
          [lbls : lmap.Map (lmap.with-capacity 8)]
          [order : (__tl_dyn-array i64) (__tl_make-array i64 seq.len)]
          [pos : (__tl_dyn-array i64) (__tl_make-array i64 seq.len)]
          (for [bi (iterator.range 0 seq.len)]
            (match (& (array-ref seq.slots bi))
              [(Block l _) (lmap.insert! lbls l bi)]))
          (mir_leaf.layout-blocks-core!
            seq
            (& (__tl_make-array i64 0))
            0
            (& lbls)
            (& (__tl_make-array bool 0))
            (& (__tl_make-array bool 0))
            false
            (&mut order)
            (&mut pos))
          (test.assert-i64-eq
            (array-ref pos 4)
            (+ (array-ref pos 2) 1)
            "the likelier arm falls into the merge")
          (test.assert-i64-eq
            (array-ref pos 1)
            (+ (array-ref pos 4) 1)
            "the merge falls into the loop test")
          (test.assert-true
            (> (array-ref pos 3) (array-ref pos 4))
            "the clamp arm sinks past the merge"))])))

(test
  mir-win64-indirect-c-call-global-float-args-use-xmm
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [src
      "(defstruct Words24 (:repr c) (a i64) (b i64) (c i64))
(define global-f64 : f64 9.0)
(define global-f32 : f32 (cast 8.0 : f32))
(unsafe (extern words-f64 (:symbol \"tl_cabi_gf_words_f64\") : (CFunc non-null (-> Words24 f64 i64))))
(unsafe (extern words-f32 (:symbol \"tl_cabi_gf_words_f32\") : (CFunc non-null (-> Words24 f32 i64))))
(define (pointer-f64) (:cold) : i64 ((unsafe words-f64) (Words24 1 2 3) global-f64))
(define (pointer-f32) (:cold) : i64 ((unsafe words-f32) (Words24 1 2 3) global-f32))
(define (main) : i64 (+ (pointer-f64) (pointer-f32)))"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Windows) 2)]
    [printed (mir_print.mir-object-unit-print-asm (& u))]
    [saw-f64 : bool false]
    [saw-f32 : bool false]
    (for [fi (iterator.range 0 u.fn-units.len)]
      (let
        [sym (& (array-ref u.fn-units.slots fi).symbol)]
        (when (string.contains sym "_pointer_f64") (set! saw-f64 true))
        (when (string.contains sym "_pointer_f32") (set! saw-f32 true))))
    (test.assert-true
      (and saw-f64 saw-f32)
      "Win64 CallIndirectC with float global args lowers through MIR")
    (test.assert-true
      (string.contains (& printed) "global_f64(%rip), %xmm1")
      "MIR loads global-f64 with movsd into %xmm1")
    (test.assert-true
      (string.contains (& printed) "global_f32(%rip), %xmm1")
      "MIR loads global-f32 with movss into %xmm1")))

;; Warm -O2 copies with non-zero displacement canonicalize into one shared
;; thunk rather than minting one-shot (size, sr, dr, bias) bodies.
(test
  mir-warm-copy-thunks-canonicalize-to-shared-thunk
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @g symbol \"g\" : (-> i64) abi c
function @w1(a=%0:(Ptr i64), b=%1:(Ptr i64), c=%2:(Ptr i64)) -> i64 vars 12 {
entry:
  %3 = call g() : i64
  %4 = gep %0, 1 : (Ptr i64)
  %5 = gep %2, 2 : (Ptr i64)
  copy_bytes %4, %1, 64
  copy_bytes %5, %0, 64
  return %3
}
function @w2(a=%0:(Ptr i64), b=%1:(Ptr i64), c=%2:(Ptr i64)) -> i64 vars 12 {
entry:
  %3 = call g() : i64
  %4 = gep %1, 3 : (Ptr i64)
  copy_bytes %4, %2, 64
  return %3
}"]
    (for [k (iterator.range 0 2)]
      (let
        [u
          (ir-unit
            (& text)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            2
            true)]
        [calls : i64 0]
        (for [i (iterator.range 0 u.fn-instrs.len)]
          (let
            [call : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
            (when
              (and
                (= (cast call.op : i64) mir_obj.mir-op-call-sym)
                (string.is-string-prefix-at
                  (& (array-ref u.fn-syms.slots call.imm))
                  "tl_copy_chunks_"
                  0))
              (test.assert-true
                (string.eq
                  (& (array-ref u.fn-syms.slots call.imm))
                  "tl_copy_chunks_0")
                "all warm displaced 64B sites share canonical tl_copy_chunks_0")
              (+= calls 1))))
        (test.assert-i64-eq
          calls
          3
          "all three warm copies call one shared thunk")))))

(test
  mir-shared-object-precheck-and-extern-global-got
  ;; Under the shared-object code model, MIR admits ordinary functions and
  ;; materializes extern global addresses via width-8 `mir-op-lea-sym` instead
  ;; of direct RIP-relative symbol loads/stores/ALU, which the finished unit
  ;; takes from `@GOTPCREL(%rip)`.
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @ext_val symbol \"ext_val\" : i64 abi typelisp
extern @ext_i32 symbol \"ext_i32\" : i32 abi typelisp
function @so_use_ext(x=%0:i64) -> i64 vars 5 {
entry:
  %1 = load &@ext_val : i64
  %4 = load &@ext_val : i64
  %2 = add %0, %4 : i64
  %3 = add %1, %2 : i64
  store @ext_val, %3 : i64
  return %3
}
function @so_read_ext_i32() -> i32 vars 1 {
entry:
  %0 = load &@ext_i32 : i32
  return %0
}
function @so_addr_ext() -> (Ptr i64) vars 1 {
entry:
  %0 = mov &@ext_val : (Ptr i64)
  return %0
}"]
    [prog (ir-text-program (& text) false)]
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (be_state.compiler-backend-state-set-opt-level! st 2)
    (be_state.compiler-backend-state-set-shared-object-code-model! st true)
    (let
      [u
        (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
          st
          (ast.ast-node-pool-reader-context-current)
          prog
          (be_state.CompilerBackendTarget.Linux)
          (be_state.CompilerBackendMode.Scalar)
          (ir.compiler-source-spans-empty)
          false
          false
          (profile_state.compiler-profile-state-new))
          [(Ok u) u]
          [(Err d) (io.panic (deref d).message)])]
      [saw-use? : bool false]
      [saw-addr? : bool false]
      [lea-ext-count : i64 0]
      (for [fi (iterator.range 0 u.fn-units.len)]
        (let
          [sym (& (array-ref u.fn-units.slots fi).symbol)]
          (when (string.contains sym "so_use_ext") (set! saw-use? true))
          (when (string.contains sym "so_addr_ext") (set! saw-addr? true))))
      (test.assert-true
        saw-use?
        "shared-object precheck admits function reading/writing extern globals")
      (test.assert-true
        saw-addr?
        "shared-object precheck admits function taking extern global address")
      (for [i (iterator.range 0 u.fn-instrs.len)]
        (let
          [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
          [op : i64 (cast ins.op : i64)]
          [w : i64 (cast ins.width : i64)]
          (when
            (or
              (= op mir_obj.mir-op-lea-sym)
              (= op mir_obj.mir-op-load-sym)
              (= op mir_obj.mir-op-store-sym)
              (= op mir_obj.mir-op-alu-rm-sym)
              (= op mir_obj.mir-op-imul-rm-sym))
            (let
              [sym (& (array-ref u.fn-syms.slots ins.imm))]
              (when
                (or (string.eq sym "ext_val") (string.eq sym "ext_i32"))
                (test.assert-i64-eq
                  op
                  mir_obj.mir-op-lea-sym
                  "shared-object extern global access uses mir-op-lea-sym only")
                (test.assert-i64-eq
                  w
                  8
                  "shared-object extern global lea-sym uses width 8")
                (+= lea-ext-count 1))))))
      (test.assert-true
        (>= lea-ext-count 3)
        "shared-object extern global loads/stores/addrof materialize via lea-sym")
      (let
        [asm : String (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-true
          (string.contains (& asm) "ext_val@GOTPCREL(%rip)")
          "a shared object takes the address of ext_val from the GOT")
        (test.assert-true
          (string.contains (& asm) "ext_i32@GOTPCREL(%rip)")
          "a shared object takes the address of ext_i32 from the GOT")
        (test.assert-true
          (not (string.contains (& asm) "ext_val(%rip)"))
          "a shared object has no RIP-relative access to ext_val")
        (test.assert-true
          (not (string.contains (& asm) "ext_i32(%rip)"))
          "a shared object has no RIP-relative access to ext_i32")))))

;; Wide-stride Gep (16-byte String): in-place shift for dying/dest-home index,
;; deferred stack AddrOf base fold into `lea`, and live-index preservation.
(test
  mir-wide-stride-gep-in-place-and-live-index
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [dead-idx-ir
      "extern @mk symbol \"mk\" : (-> i64) abi c
function @gep_dead() -> i64 vars 8 {
entry:
  %1 = addr_of %0 storage 1 : (Array String 4)
  %2 = call mk() : i64
  %3 = gep %1, %2 : String
  %4 = load %3 : i64
  return %4
}"]
    [u (ir-unit (& dead-idx-ir) (be_state.CompilerBackendTarget.Linux) 2 true)]
    [shl-cnt : i64 0]
    [lea-fold? : bool false]
    [mov-before-shl? : bool false]
    (for [i (iterator.range 0 u.fn-instrs.len)]
      (let
        [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
        [op : i64 (cast ins.op : i64)]
        (when
          (and
            (= op mir_obj.mir-op-shift-imm)
            (= (cast ins.cc : i64) mir_obj.mir-shift-shl)
            (= ins.imm 4))
          (+= shl-cnt 1)
          (when
            (> i 0)
            (let
              [prev : mir_obj.MirInstr (array-ref u.fn-instrs.slots (- i 1))]
              (when
                (and
                  (= (cast prev.op : i64) mir_obj.mir-op-mov-rr)
                  (= prev.dst ins.dst))
                (set! mov-before-shl? true)))))
        (when
          (and
            (= op mir_obj.mir-op-lea-idx)
            (= (cast ins.src1 : i64) 4)
            (!= (cast ins.src2 : i64) mir_obj.mir-no-reg))
          (set! lea-fold? true))))
    (test.assert-i64-eq shl-cnt 1 "wide-stride Gep emits one shl 4")
    (test.assert-false
      mov-before-shl?
      "dying wide-stride Gep index shifts in place without staged copy")
    (test.assert-true
      lea-fold?
      "deferred stack AddrOf base folds directly into [rsp + idx + disp] lea"))
  ;; Live index must be staged so the value returned after the Gep is intact.
  (let
    [live-idx-ir
      "function @gep_live(base=%0:(Ptr String), idx=%1:i64) -> i64 vars 6 {
entry:
  %2 = gep %0, %1 : String
  %3 = load %2 : i64
  %4 = add %3, %1 : i64
  return %4
}"]
    [u (ir-unit (& live-idx-ir) (be_state.CompilerBackendTarget.Linux) 2 true)]
    [shl-dst : i64 -1]
    (for [i (iterator.range 0 u.fn-instrs.len)]
      (let
        [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
        (when
          (and
            (= (cast ins.op : i64) mir_obj.mir-op-shift-imm)
            (= (cast ins.cc : i64) mir_obj.mir-shift-shl)
            (= ins.imm 4))
          (set! shl-dst (cast ins.dst : i64)))))
    (test.assert-true (>= shl-dst 0) "live-index wide Gep emits shl 4")
    (test.assert-true
      (!= shl-dst 6)
      "live index in %rsi is staged to a scratch rather than shifted in place")))

(test
  mir-compact-block-reload-forwarding-extensions
  (let
    [rsp : i64 abi.compiler-reg-id-rsp]
    [rax : i64 abi.compiler-reg-id-rax]
    [rdx : i64 abi.compiler-reg-id-rdx]
    [rdi : i64 abi.compiler-reg-id-rdi]
    [rbx : i64 abi.compiler-reg-id-rbx]
    [r9 : i64 9]
    [r10 : i64 10]
    [r11 : i64 11]
    [r12 : i64 12]
    ;; 1a. Prologue parameter-spill visibility (scan-start < start): first block
    ;; instruction forwards from a spill store in [scan-start, start).
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [tails (mir_leaf.tail-ends-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_leaf.rsp-store-r! (&mut b) rdi 32)
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-load! (&mut b) r9 rsp 32)
      (mir_leaf.compact-block-xmm! (&mut b) 1 0 0 false (&mut tails))
      (let
        [ins : mir_obj.MirInstr (array-ref b.instrs.slots 1)]
        (test.assert-i64-eq
          (cast ins.op : i64)
          mir_obj.mir-op-mov-rr
          "block-0 first reload forwards from prologue spill store")
        (test.assert-i64-eq (cast ins.dst : i64) r9 "forwarded dst is %r9")
        (test.assert-i64-eq (cast ins.src1 : i64) rdi "forwarded src is %rdi")))
    ;; 1b. Second branch must NEVER mutate prologue instructions (p < start).
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [tails (mir_leaf.tail-ends-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-load! (&mut b) rbx rsp 0x90)
      (push-load! (&mut b) rbx rbx 0)
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-load! (&mut b) r12 rsp 0x90)
      (mir_leaf.compact-block-xmm! (&mut b) 2 0 0 false (&mut tails))
      (let
        [h : mir_obj.MirInstr (array-ref b.instrs.slots 0)]
        [ld : mir_obj.MirInstr (array-ref b.instrs.slots 2)]
        (test.assert-i64-eq
          (cast h.dst : i64)
          rbx
          "prologue load dst must not be mutated by second branch")
        (test.assert-i64-eq
          (cast ld.op : i64)
          mir_obj.mir-op-load
          "reload stays load when only pre-start holder was overwritten")))
    ;; 2a. Forwarding across alu-rm, cmp-mr, muldiv (non-rax/rdx holder) and >16 window.
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [tails (mir_leaf.tail-ends-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_leaf.rsp-store-r! (&mut b) r12 40)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-alu-rm
        8
        mir_obj.mir-alu-add
        r10
        rdi
        mir_obj.mir-no-reg
        0
        0
        8)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-cmp-mr
        8
        0
        r10
        rdi
        mir_obj.mir-no-reg
        0
        0
        16)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-muldiv
        8
        0
        rax
        r10
        0
        0
        0
        0)
      (for [k (iterator.range 0 20)]
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b)
          mir_obj.mir-op-mov-ri
          8
          0
          r11
          0
          0
          0
          0
          (+ k 1)))
      (push-load! (&mut b) r9 rsp 40)
      (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut tails))
      (let
        [last : mir_obj.MirInstr (array-ref b.instrs.slots (- b.instrs.len 1))]
        (test.assert-i64-eq
          (cast last.op : i64)
          mir_obj.mir-op-mov-rr
          "reload forwards across alu-rm, cmp-mr, muldiv, and >16 window")
        (test.assert-i64-eq
          (cast last.src1 : i64)
          r12
          "holder %r12 survives muldiv")))
    ;; 2b. Refuses forwarding across muldiv when holder is %rax or %rdx.
    (for [holder (iterator.range 0 2)]
      (let
        [hr : i64
          (if (= holder 0)
            rax
            rdx)]
        [b (mir_obj.mir-fn-builder-new)]
        [tails (mir_leaf.tail-ends-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (mir_leaf.rsp-store-r! (&mut b) hr 48)
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b)
          mir_obj.mir-op-muldiv
          8
          0
          rax
          r10
          0
          0
          0
          0)
        (push-load! (&mut b) r9 rsp 48)
        (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut tails))
        (let
          [last : mir_obj.MirInstr
            (array-ref b.instrs.slots (- b.instrs.len 1))]
          (test.assert-i64-eq
            (cast last.op : i64)
            mir_obj.mir-op-load
            "must refuse forwarding rax/rdx holder across muldiv"))))
    ;; 3. Aliasing safety: refuses forwarding across non-rsp store-r.
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [tails (mir_leaf.tail-ends-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_leaf.rsp-store-r! (&mut b) r12 56)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-store-r
        8
        0
        mir_obj.mir-no-reg
        rdi
        r10
        0
        0
        0)
      (push-load! (&mut b) r9 rsp 56)
      (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut tails))
      (let
        [last : mir_obj.MirInstr (array-ref b.instrs.slots (- b.instrs.len 1))]
        (test.assert-i64-eq
          (cast last.op : i64)
          mir_obj.mir-op-load
          "must refuse forwarding across non-rsp store-r")))
    ;; 4a. Address-use base folding: reload into r9 followed by load r9,[r9+16]
    ;; folds to load r9,[r12+16] and drops the forwarded mov.
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [tails (mir_leaf.tail-ends-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_leaf.rsp-store-r! (&mut b) r12 64)
      (push-load! (&mut b) r9 rsp 64)
      (push-load! (&mut b) r9 r9 16)
      (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut tails))
      (test.assert-i64-eq
        b.instrs.len
        2
        "forwarded mov is dropped after base fold")
      (let
        [use-ins : mir_obj.MirInstr (array-ref b.instrs.slots 1)]
        (test.assert-i64-eq
          (cast use-ins.op : i64)
          mir_obj.mir-op-load
          "load kept")
        (test.assert-i64-eq (cast use-ins.dst : i64) r9 "load dst stays %r9")
        (test.assert-i64-eq
          (cast use-ins.src1 : i64)
          r12
          "load base folded to %r12")))
    ;; 4b. Address-use base folding: alu-rm dst,[d+8] folds when dst != d and d dead,
    ;; but refuses when dst == d (because alu-rm reads dst).
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [tails (mir_leaf.tail-ends-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_leaf.rsp-store-r! (&mut b) r12 72)
      (push-load! (&mut b) r9 rsp 72)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-alu-rm
        8
        mir_obj.mir-alu-add
        r10
        r9
        mir_obj.mir-no-reg
        0
        0
        8)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-mov-ri
        8
        0
        r9
        0
        0
        0
        0
        0)
      (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut tails))
      (test.assert-i64-eq
        b.instrs.len
        3
        "dead-after alu-rm base fold drops mov")
      (test.assert-i64-eq
        (cast (array-ref b.instrs.slots 1).src1 : i64)
        r12
        "alu-rm base folded to %r12"))
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [tails (mir_leaf.tail-ends-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_leaf.rsp-store-r! (&mut b) r12 80)
      (push-load! (&mut b) r9 rsp 80)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-alu-rm
        8
        mir_obj.mir-alu-add
        r9
        r9
        mir_obj.mir-no-reg
        0
        0
        8)
      (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut tails))
      (test.assert-i64-eq
        b.instrs.len
        3
        "alu-rm with dst == d must keep forwarded mov")
      (test.assert-i64-eq
        (cast (array-ref b.instrs.slots 1).op : i64)
        mir_obj.mir-op-mov-rr
        "forwarded mov preserved before alu-rm reading d"))))

(test
  mir-frame-addrs-skips-alloc-without-addrof
  (let
    [scan : mir_leaf.ScanInfo
      (mir_leaf.ScanInfo
        true
        0
        (__tl_make-array bool 0)
        (__tl_make-array bool 0)
        (__tl_make-array i64 0)
        (__tl_make-array i64 0)
        (__tl_make-array bool 0)
        (__tl_make-array i64 0)
        (__tl_make-array i64 0)
        (lmap.with-capacity 1)
        false
        false
        false
        false
        false
        false
        false
        false
        (__tl_make-array bool 0)
        false
        0
        false
        (__tl_make-array i64 0)
        0
        false)]
    [params : ir.CompilerIrParamSeq (ir.compiler-ir-param-seq-empty)]
    [blocks : ir.CompilerIrBlockList (ir.compiler-ir-block-list-empty)]
    [regs : (__tl_dyn-array i64) (__tl_make-array -1 -1 -1)]
    [regs1 : (__tl_dyn-array i64) (__tl_make-array -1 -1 -1)]
    [used : i64 0]
    (match (& blocks)
      [(Array seq)
        (let
          [fa
            (mir_leaf.frame-addrs!
              0
              (& params)
              seq
              (& scan)
              false
              (&mut regs)
              (& regs1)
              (&mut used))]
          (test.assert-i64-eq
            (array-length fa)
            0
            "frame-addrs! returns empty array when has-addrof? is false"))])))

(test
  mir-wide-literal-pool-alu-imul-cmp-and-flag-reuse
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @lit_ops(x=%0:i64) -> i64 vars 3 cold {
entry:
  %0 = mul %0, 2654435761 : i64
  %0 = bit_xor %0, 4294967301 : i64
  %0 = sub %0, 8589934599 : i64
  %1 = eq %0, 0 : bool
  branch %1, zero, nz
zero:
  return 1
nz:
  %2 = lt %0, 2654435761 : bool
  branch %2, lt_b, ge_b
lt_b:
  return 2
ge_b:
  return 3
}
function @lit_sub_copy(x=%0:i64) -> i64 vars 3 cold {
entry:
  %1 = sub %0, 8589934599 : i64
  %2 = add %1, %0 : i64
  return %2
}
function @lit_loop_hoist(n=%0:i64, x=%1:i64) -> i64 vars 6 {
entry:
  jump loop
loop:
  %2 = phi [%0, entry], [%3, loop] : i64
  %4 = phi [%1, entry], [%4, loop] : i64
  %4 = bit_xor %4, 4294967301 : i64
  %3 = sub %2, 1 : i64
  %5 = gt %3, 0 : bool
  branch %5, loop, done
done:
  return %4
}"]
    [body
      "entry:
  %0 = call lit_ops(3) : i64
  %1 = call lit_ops(-1) : i64
  %2 = call lit_sub_copy(8589934605) : i64
  %3 = bit_and %2, 255 : i64
  %4 = call lit_loop_hoist(3, 5) : i64
  %5 = bit_and %4, 255 : i64
  %6 = add %0, %1 : i64
  %6 = add %6, %3 : i64
  %6 = add %6, %5 : i64
  return %6"]
    (for [k (iterator.range 0 2)]
      (let
        [u
          (ir-unit
            (& text)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            2
            true)]
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "lit_ops" mir_obj.mir-op-imul-rm-sym)
          1
          "tied wide imul folds to imul-rm-sym")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "lit_ops" mir_obj.mir-op-alu-rm-sym)
          2
          "tied wide xor and sub fold to alu-rm-sym")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "lit_ops" mir_obj.mir-op-cmp-mr)
          1
          "wide constant compare folds to cmp-mr with rip base")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "lit_ops" mir_obj.mir-op-test-rr)
          0
          "alu-rm-sym sub reuses ZF for adjacent zero compare")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "lit_sub_copy" mir_obj.mir-op-alu-rm-sym)
          1
          "non-commutative wide sub folds even when lhs != dst")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "lit_loop_hoist" mir_obj.mir-op-alu-rm-sym)
          0
          "hoisted single-block loop constant stays in a register")
        (test.assert-i64-eq
          u.units.len
          1
          "shared wide literals deduplicate into one Rodata unit")))
    (when
      (cfg linux true false)
      (let
        [mir-out (ir-build-run (& text) (& body))]
        (when
          (cfg linux true false)
          (test.assert-true (string.eq (& mir-out) "23|") "program exit code"))))))

(test
  mir-scalar-fp-nan-u64-cast-bitlength-and-mixed-group-parity
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [src
      "(defstruct PairIF (tag i64) (val f64))
(define (make-pair [t : i64] [v : f64]) (:cold) : PairIF (PairIF t v))
(define (use-pair [p : PairIF]) (:cold) : f64 (+ (cast p.tag : f64) p.val))
(define (fp-nan-checks [a : f64] [b : f64]) (:cold) : i64
  (let
    [nan : f64 (/ a a)]
    [eq-n : bool (= nan nan)]
    [ne-n : bool (!= nan nan)]
    [lt-n : bool (< nan b)]
    [le-n : bool (<= nan b)]
    [gt-n : bool (> nan b)]
    [ge-n : bool (>= nan b)]
    [ok-br : i64 (if (< nan b) 100 1)]
    [ok-ne : i64 (if (!= nan b) 2 200)]
    [ok-eq : i64 (if (= nan b) 300 4)]
    (if eq-n -1
      (if (not ne-n) -2
        (if lt-n -3
          (if le-n -4
            (if gt-n -5
              (if ge-n -6
                (+ ok-br (+ ok-ne ok-eq))))))))))
(define (fp-u64-casts [hi : u64] [lo : u64] [big : f64]) (:cold) : i64
  (let
    [f-hi : f64 (cast hi : f64)]
    [f-lo : f64 (cast lo : f64)]
    [s-hi : f32 (cast hi : f32)]
    [u-big : u64 (cast big : u64)]
    [u-s : u64 (cast s-hi : u64)]
    (if (> f-hi 9223372036854775000.0)
      (if (= f-lo 42.0)
        (if (= u-big (cast 9223372036854775808 : u64))
          (if (>= u-s (cast 9223372036854775808 : u64)) 1 0)
          0)
        0)
      0)))
(define (fp-arith-and-select [x : f32] [y : f32] [flag : bool]) (:cold) : f32
  (let
    [mn : f32 (if (< x y) x y)]
    [mx : f32 (if (> x y) x y)]
    [bl : f32 (if (<= x y) (- (cast 0.0 : f32) x) (+ y (cast 1.0 : f32)))]
    [fl : f32 (if flag mn mx)]
    (+ (+ fl bl) (/ (cast 6.0 : f32) (cast 2.0 : f32)))))
(define (bitlen-checks [a : i64] [b : u64]) (:cold) : i64
  (let
    [pa : i64 a]
    [ba : i64 0]
    [pb : u64 b]
    [bb : u64 (cast 0 : u64)]
    (while (> pa 0)
      (set! ba (+ ba 1))
      (set! pa (shr pa 1)))
    (while (> pb (cast 0 : u64))
      (set! bb (+ bb (cast 1 : u64)))
      (set! pb (shr pb (cast 1 : u64))))
    (+ ba (cast bb : i64))))
(define (main) : i64
  (let
    [nan-r : i64 (fp-nan-checks 0.0 1.0)]
    [u64-r : i64
      (fp-u64-casts
        (cast 9223372036854775809 : u64)
        (cast 42 : u64)
        9223372036854775808.0)]
    [p : PairIF (make-pair 10 3.5)]
    [pv : f64 (use-pair p)]
    [sv : f32 (fp-arith-and-select (cast 2.0 : f32) (cast 5.0 : f32) true)]
    [bl : i64 (bitlen-checks 8 (cast 9223372036854775808 : u64))]
    (if (= nan-r 7)
      (if (= u64-r 1)
        (if (= pv 13.5)
          (if (= sv (cast 3.0 : f32))
            (if (= bl 68) 42 5)
            4)
          3)
        2)
      1)))"]
    (for [k (iterator.range 0 2)]
      (let
        [tgt
          (if (= k 0)
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendTarget.Windows))]
        [u (src-unit (& src) tgt 2)]
        [assembled
          (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
        (test.assert-true
          (not (string.contains (& u.legacy-asm) "fp_nan_checks:"))
          "fp_nan_checks lowers via MIR")
        (test.assert-true
          (not (string.contains (& u.legacy-asm) "fp_u64_casts:"))
          "fp_u64_casts lowers via MIR")
        (test.assert-true
          (not (string.contains (& u.legacy-asm) "fp_arith_and_select:"))
          "fp_arith_and_select lowers via MIR")
        (test.assert-true
          (not (string.contains (& u.legacy-asm) "bitlen_checks:"))
          "bitlen_checks lowers via MIR")
        (test.assert-true
          (not (string.contains (& u.legacy-asm) "make_pair:"))
          "mixed-class RegisterGroup make_pair lowers via MIR")
        (test.assert-true
          (not (string.contains (& u.legacy-asm) "use_pair:"))
          "mixed-class RegisterGroup use_pair lowers via MIR")
        (match (mir_print.mir-object-unit-verify-print-parity
          (& u)
          false
          (& assembled.bytes))
          [(Ok _) unit]
          [(Err msg) (io.panic msg)])
        (when
          (and (= k 0) (cfg linux true false))
          (let
            [_mk1 (fs.mkdir-status "target")]
            [_mk2 (fs.mkdir-status "target/exp")]
            [_mk3 (fs.mkdir-status "target/exp/c392-fp-mir-test")]
            [obj-path "target/exp/c392-fp-mir-test/fp_parity.o"]
            [bin-path "target/exp/c392-fp-mir-test/fp_parity.bin"]
            [_pre1 (fs.remove-file-status bin-path)]
            [_pre2 (fs.remove-file-status obj-path)]
            (match (io.try-write-file
              obj-path
              (buf.str-as-bytes (& assembled.bytes)))
              [(OkIoUnit) unit]
              [(ErrIoUnit e) (io.panic (io.error-message e))])
            (match (elf_link.link
              obj-path
              ""
              bin-path
              (elf_link.compiler-link-origins)
              true)
              [(Linked) unit]
              [(Failed f) (io.panic f.message)])
            (test.assert-i64-eq
              (run-and-exit-code bin-path)
              42
              "scalar FP NaN/u64-cast/BitLength/mixed-group binary exits 42")
            (let
              [_rm1 (fs.remove-file-status bin-path)]
              [_rm2 (fs.remove-file-status obj-path)]
              unit)))))))

(test
  mir-win64-xmm-callee-save-and-seh-unwind
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [src
      "(define (bump [x : f64] [y : i64]) (:cold) : f64 (+ x (cast y : f64)))
(define (fpo-xmm-save [a : f64] [b : f64] [n : i64]) (:cold) : f64
  (let
    [r1 : f64 (bump a n)]
    [r2 : f64 (bump b (+ n 1))]
    (+ (+ a b) (+ r1 r2))))
(define (framed-xmm-save [a : f64] [b : f64] [x : i64] [y : i64]) (:cold) : f64
  (let
    [r1 : f64 (bump a x)]
    [r2 : f64 (bump b y)]
    (+ (+ r1 r2) (+ (+ a b) (cast (+ x y) : f64)))))
(define (main) : i64
  (let
    [v1 : f64 (fpo-xmm-save 1.5 2.5 3)]
    [v2 : f64 (framed-xmm-save 1.5 2.5 4 5)]
    (cast (+ v1 v2) : i64)))"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Windows) 2)]
    [printed (mir_print.mir-object-unit-print-asm (& u))]
    [assembled (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
    (test.assert-true
      (not (string.contains (& u.legacy-asm) "fpo_xmm_save:"))
      "Win64 fpo_xmm_save lowers via MIR")
    (test.assert-true
      (not (string.contains (& u.legacy-asm) "framed_xmm_save:"))
      "Win64 framed_xmm_save lowers via MIR")
    (test.assert-true
      (string.contains (& printed) "UWOP_SAVE_XMM128 %xmm6")
      "Win64 MIR emits UWOP_SAVE_XMM128 for callee-saved XMM6")
    (test.assert-true
      (string.contains (& printed) "movups %xmm6,")
      "Win64 MIR emits 16-byte XMM6 callee-save store")
    (match (mir_print.mir-object-unit-verify-print-parity
      (& u)
      false
      (& assembled.bytes))
      [(Ok _) unit]
      [(Err msg) (io.panic msg)])))

(test
  mir-crypto-routes-and-preserves-constant-time-shape
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @stdlib_crypto_mix(x=%0:i64, y=%1:i64) -> i64 vars 4 {
entry:
  %2 = bit_xor %0, 4294967301 : i64
  %3 = add %2, %1 : i64
  return %3
}"]
    (for [k (iterator.range 0 2)]
      (let
        [u
          (ir-unit
            (& text)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            2
            true)]
        (test.assert-i64-eq
          u.fn-units.len
          1
          "crypto function compiles directly via typed MIR")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "stdlib_crypto_mix" mir_obj.mir-op-alu-rm-sym)
          0
          "crypto function does not fold wide immediates to RIP-relative .rodata")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "stdlib_crypto_mix" mir_obj.mir-op-lea-idx)
          0
          "crypto function does not lower add via indexed lea")
        (test.assert-i64-eq
          u.units.len
          0
          "crypto function emits no literal pool Rodata unit")))))

;; Regression: `crypto-o1-atomic?` slot reversal must not corrupt 16-byte
;; spilled `grp?` pairs or multi-word `AddrOf` stack objects at -O1.
(test
  mir-crypto-o1-atomic-pair-and-addrof-slots
  (let
    [src
      "(defstruct Pair (a i64) (b i64))
(defstruct Tri (x i64) (y i64) (z i64))
(define (crypto_pair [p : (MutPtr i64)] [pair : Pair] [k : i64]) (:cold) : i64
  (let [old : i64 (unsafe (atomic-fetch-add! p pair.a))]
    (+ old (+ (* pair.a 3) (+ (* pair.b 7) k)))))
(define (crypto_addrof [p : (MutPtr i64)] [a : i64] [b : i64] [c : i64]) (:cold) : i64
  (let [t : Tri (Tri a b c)]
       [tp : (Ptr i64) (unsafe (ptr-cast (ptr-addr-of t) : (Ptr i64)))]
       [old : i64 (unsafe (atomic-fetch-add! p 1))]
       [w0 : i64 (unsafe (ptr-read tp))]
       [w1 : i64 (unsafe (ptr-read (ptr-offset tp 1)))]
       [w2 : i64 (unsafe (ptr-read (ptr-offset tp 2)))]
    (+ old (+ w0 (+ (* w1 5) (* w2 11))))))
(define (main) : i64
  (let [cnt : i64 10]
       [cp : (MutPtr i64) (unsafe (ptr-addr-of cnt))]
       [r1 : i64 (crypto_pair cp (Pair 4 9) 2)]
       [r2 : i64 (crypto_addrof cp 3 6 8)]
    (% (+ r1 (+ r2 cnt)) 251)))
"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 1)]
    (test.assert-true
      (>= (unit-fn-frame (& u) "crypto_pair") 0)
      "crypto_pair compiles through MIR at -O1")
    (test.assert-true
      (>= (unit-fn-frame (& u) "crypto_addrof") 0)
      "crypto_addrof compiles through MIR at -O1")
    (let
      [mir-out (checked-ops-build-run (& src) 1 0)]
      (when
        (cfg linux true false)
        (test.assert-true
          (string.eq (& mir-out) "237|")
          "crypto -O1 atomic pair and multi-word AddrOf return exact value")))))

;; Regression: Linux -O1 `crypto-o1-atomic?` red-zone frames must not emit
;; `call tl_copy_chunks_*`, which would push a return address into `-8(%rsp)`
;; and clobber spilled red-zone locals.
(test
  mir-crypto-o1-atomic-redzone-no-copy-thunk-call
  (let
    [src
      "(defstruct Blk64 (a i64) (b i64) (c i64) (d i64) (e i64) (f i64) (g i64) (h i64))
(define (crypto_copy_rz
  [p : (MutPtr i64)]
  [dst1 : (&mut Blk64)]
  [src1 : (& Blk64)]
  [dst2 : (&mut Blk64)]
  [src2 : (& Blk64)]
  [seed : i64]) (:cold) : i64
  (let [v0 : i64 (+ seed 1)]
       [v1 : i64 (+ seed 2)]
       [old : i64 (unsafe (atomic-fetch-add! p 1))]
    (set! (deref dst1) (deref src1))
    (set! (deref dst2) (deref src2))
    (+ old (+ (+ v0 v1) (+ (deref dst1).h (deref dst2).a)))))
(define (main) : i64
  (let [cnt : i64 5]
       [s1 : Blk64 (Blk64 1 2 3 4 5 6 7 11)]
       [s2 : Blk64 (Blk64 13 14 15 16 17 18 19 20)]
       [d1 : Blk64 (Blk64 0 0 0 0 0 0 0 0)]
       [d2 : Blk64 (Blk64 0 0 0 0 0 0 0 0)]
       [r : i64
         (crypto_copy_rz
           (unsafe (ptr-addr-of cnt))
           (&mut d1)
           (& s1)
           (&mut d2)
           (& s2)
           10)]
    (% (+ r (+ d1.c (+ d2.g cnt))) 251)))
"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 1)]
    (test.assert-i64-eq
      (unit-fn-frame (& u) "crypto_copy_rz")
      0
      "crypto_copy_rz uses a Linux red-zone frame")
    (test.assert-i64-eq
      (unit-fn-op-count (& u) "crypto_copy_rz" mir_obj.mir-op-call-sym)
      0
      "red-zone crypto -O1 atomic function must not call tl_copy_chunks_*")
    (let
      [mir-out (checked-ops-build-run (& src) 1 0)]
      (when
        (cfg linux true false)
        (test.assert-true
          (string.eq (& mir-out) "80|")
          "crypto -O1 atomic red-zone copy returns exact value")))))

(test
  mir-nonfp-residuals-group-store-tls-inline-agg-platform-group
  (cbi.compiler-builtin-initialize-for-parse!)
  ;; 1. 16-byte all-GP group global Store (String + 4xi32 span struct:
  ;;    RegisterPair, spilled across call, and const Pack remat) +
  ;;    Platform 2-word all-GP group return (`:export-symbol`) +
  ;;    inline aggregate global passed directly to `tl_memcpy` +
  ;;    extern `tl_tls_current_arena_load` / `tl_tls_current_arena_store`.
  (let
    [src
      "(defstruct Span4 (a i32) (b i32) (c i32) (d i32))
(defstruct BigBuf (w0 i64) (w1 i64) (w2 i64) (w3 i64))
(define g-str : String \"\")
(define g-span : Span4 (Span4 0 0 0 0))
(define g-big : BigBuf (BigBuf 11 22 33 44))
(define g-seed : i64 7)
(define (bump [x : i64]) (:cold) : i64 (+ x 1))
(define (make-pair [a : i64] [b : i64]) (:cold) (:export-symbol \"tl_test_pair_ret\") : Span4
  (Span4 (cast a : i32) (cast b : i32) (cast (+ a b) : i32) (cast (- b a) : i32)))
(define (store-str-reg [s : String]) (:cold) : i64
  (set! g-str s)
  (bump 1))
(define (store-str-const) (:cold) : i64
  (set! g-str \"hello-mir\")
  2)
(define (store-span-spill [x : i64] [y : i64]) (:cold) (:export-symbol \"tl_test_store_span_spill\") : i64
  (let [sp : Span4 (make-pair x y)]
    (let [k : i64 (bump x)]
      (set! g-span sp)
      k)))
(define (call-platform-tail [a : i64] [b : i64]) (:cold) (:export-symbol \"tl_test_call_platform_tail\") : Span4
  (make-pair a b))
(define (copy-big-global [dst : (&mut BigBuf)]) (:cold) : i64
  (set! (deref dst) g-big)
  (+ (deref dst).w0 (deref dst).w3))
(define (tls-roundtrip) (:cold) : i64
  (let [h : i64 (tls-current-arena)]
    (unsafe (tls-current-arena-set! h))
    (if (= h (tls-current-arena)) 5 0)))
(define (tls-tail-load) (:cold) : i64
  (tls-current-arena))
(define (main) : i64
  (let [r1 : i64 (store-str-const)]
    [r2a : i64 (store-span-spill (- g-seed 2) (+ g-seed 4))]
    [r2 : i64 (store-span-spill g-seed (+ g-seed 12))]
    [p1 : Span4 (call-platform-tail (- g-seed 6) (- g-seed 5))]
    [p : Span4 (call-platform-tail (- g-seed 4) (+ g-seed 2))]
    [dst : BigBuf (BigBuf 0 0 0 0)]
    [r3 : i64 (copy-big-global (&mut dst))]
    [r4 : i64 (tls-roundtrip)]
    [r5 : i64 (if (= (tls-tail-load) (tls-current-arena)) 1 0)]
    (store-str-reg \"param-str\")
    (+ (+ (+ (+ (+ r1 r2a) r2) (+ (+ (cast g-span.c : i64) (cast p1.d : i64)) (cast p.d : i64))) r3) (+ r4 r5))))"]
    (for [k (iterator.range 0 2)]
      (let
        [target : be_state.CompilerBackendTarget
          (if (= k 0)
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendTarget.Windows))]
        [u (src-unit (& src) target 2)]
        (for [nm
          (array
            "store_str_reg"
            "store_str_const"
            "tl_test_store_span_spill"
            "tl_test_call_platform_tail"
            "copy_big_global"
            "tls_roundtrip"
            "tls_tail_load"
            "main")]
          (test.assert-true
            (>= (unit-fn-frame (& u) nm) 0)
            (str_cat.str-cat nm " admitted on MIR (Linux & Win64)")))
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "tls_roundtrip" mir_obj.mir-op-sys)
          3
          "tls_roundtrip emits 3 inline mir-op-sys ops (no call)")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "tls_roundtrip" mir_obj.mir-op-call-sym)
          0
          "tls_roundtrip emits zero call-sym instructions")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "tls_tail_load" mir_obj.mir-op-sys)
          1
          "tls_tail_load emits 1 inline mir-op-sys op")))
    ;; Shared-object / PIC check for real source TLS load/store + group store.
    (match (test_support.compiler-backend-lower-source-for-target
      (string.copy (& src))
      (be_state.CompilerBackendTarget.Linux))
      [(Ok prog spans owner)
        (match (opt.optimize-program-with-spans-and-level (& prog) spans 2)
          [(Program opt-prog opt-spans)
            (let
              [st
                (be_state.compiler-backend-state-new
                  (ci.intern-compat-state-capture-active))]
              (be_state.compiler-backend-state-set-opt-level! st 2)
              (be_state.compiler-backend-state-set-shared-object-code-model!
                st
                true)
              (let
                [u
                  (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                    st
                    (ast.ast-node-pool-reader-context-current)
                    opt-prog
                    (be_state.CompilerBackendTarget.Linux)
                    (be_state.CompilerBackendMode.Scalar)
                    opt-spans
                    false
                    false
                    (profile_state.compiler-profile-state-new))
                    [(Ok u) u]
                    [(Err d) (io.panic (deref d).message)])]
                [so-asm (mir_print.mir-object-unit-print-asm (& u))]
                (test.assert-true
                  (>= (unit-fn-frame (& u) "tls_roundtrip") 0)
                  "shared-object admits MIR tls_roundtrip")
                (test.assert-true
                  (string.contains (& so-asm) "tl_current_arena@gottpoff(%rip)")
                  "shared-object rewrites MIR TLS load/store to @gottpoff(%rip)")
                (test.assert-true
                  (not (string.contains (& so-asm) "@tpoff"))
                  "shared-object output contains no local-exec @tpoff"))
              (lower.compiler-lower-arena-state-release!
                (lower.compiler-lower-state-arenas owner)))])]
      [(Err d) (io.panic (deref d).message)])
    ;; Exit code on Linux (2 + 6 + 8 + 26 + 1 + 6 + 55 + 5 + 1 = 110).
    (assert-exit-code (& src) "110|"))
  ;; Direct IR tests for:
  ;; (a) 16B String global store (const Pack + param RegisterPair),
  ;; (b) inline aggregate global passed directly to `tl_memcpy` (no ptypes),
  ;; (c) shared-object extern String global Store via GOT.
  (let
    [ir-text
      "global @g_str : String = 0
global @g_str_pad : i64 = 0
global @g_agg : (Array i64 4) = 0 inline 32 8
global @g_src : (Array i64 4) = 0 inline 32 8
function @store_const_str() -> i64 vars 3 cold {
entry:
  %0 = pack [17, 3] : String
  store @g_str, %0 : String
  %1 = mov &@g_str : (Ptr i64)
  %2 = load %1 : i64
  return %2
}
function @store_param_str(s=%0:String) -> i64 vars 4 cold {
entry:
  store @g_str, %0 : String
  %1 = mov &@g_str : (Ptr u8)
  %2 = gep %1, 8 : u8
  %3 = load %2 : i64
  return %3
}
function @copy_inline_agg(src=%0:(Ptr i64)) -> i64 vars 4 cold {
entry:
  %1 = call tl_memcpy(&@g_agg, %0, 8) : unit
  %3 = mov &@g_agg : (Ptr i64)
  %2 = load %3 : i64
  return %2
}
function @run_all() -> i64 vars 6 cold {
entry:
  %0 = call store_const_str() : i64
  %1 = pack [42, 5] : String
  %2 = call store_param_str(%1) : i64
  %3 = mov &@g_src : (Ptr i64)
  store_ptr %3, 9 : i64
  %4 = call copy_inline_agg(%3) : i64
  %5 = add %0, %2 : i64
  %5 = add %5, %4 : i64
  return %5
}"]
    [body "entry:
  %0 = call run_all() : i64
  return %0"]
    (for [k (iterator.range 0 2)]
      (let
        [target : be_state.CompilerBackendTarget
          (if (= k 0)
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendTarget.Windows))]
        [u (ir-unit (& ir-text) target 2 true)]
        (test.assert-true
          (>= (unit-fn-frame (& u) "store_const_str") 0)
          "const Pack String global store admitted on MIR")
        (test.assert-true
          (>= (unit-fn-frame (& u) "store_param_str") 0)
          "param RegisterPair String global store admitted on MIR")
        (test.assert-true
          (>= (unit-fn-frame (& u) "copy_inline_agg") 0)
          "inline aggregate global call arg to tl_memcpy admitted on MIR")))
    ;; Shared-object / PIC check for extern group global store via GOT.
    (let
      [so-text
        "global @g_agg : (Array i64 4) = 0 inline 32 8
extern @ext_str symbol \"ext_str\" : String abi typelisp
function @so_store_ext_str(s=%0:String) -> i64 vars 2 cold {
entry:
  store @ext_str, %0 : String
  %1 = word %0, 1 : i64
  return %1
}
function @so_addr_ext_str() -> (Ptr String) vars 1 cold {
entry:
  %0 = mov &@ext_str : (Ptr String)
  return %0
}
function @so_agg_memcpy(src=%0:(Ptr i64)) -> i64 vars 2 cold {
entry:
  %1 = call tl_memcpy(&@g_agg, %0, 32) : unit
  return 1
}"]
      [prog (ir-text-program (& so-text) false)]
      [st
        (be_state.compiler-backend-state-new
          (ci.intern-compat-state-capture-active))]
      (be_state.compiler-backend-state-set-opt-level! st 2)
      (be_state.compiler-backend-state-set-shared-object-code-model! st true)
      (let
        [u
          (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
            st
            (ast.ast-node-pool-reader-context-current)
            prog
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendMode.Scalar)
            (ir.compiler-source-spans-empty)
            false
            false
            (profile_state.compiler-profile-state-new))
            [(Ok u) u]
            [(Err d) (io.panic (deref d).message)])]
        [so-asm (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-true
          (>= (unit-fn-frame (& u) "so_store_ext_str") 0)
          "shared-object admits extern String global Store")
        (test.assert-true
          (>= (unit-fn-frame (& u) "so_agg_memcpy") 0)
          "shared-object admits inline aggregate global call arg")
        (test.assert-true
          (string.contains (& so-asm) "ext_str@GOTPCREL(%rip)")
          "shared-object extern String global Store routes through GOT")))
    (when
      (cfg linux true false)
      (let
        [mir-out (ir-build-run (& ir-text) (& body))]
        (test.assert-true
          (string.eq (& mir-out) "31|")
          "group global Store + inline-agg tl_memcpy produce exact sum 17+5+9=31")))))

(test
  mir-reuse-bases-drops-redundant-rsp-lea
  ;; When `reuse-bases!` tracks a callee-saved register already holding
  ;; `disp(%rsp)`, a subsequent `leaq disp(%rsp), reg` is a pure no-op and
  ;; must be dropped rather than rewritten to `leaq (%reg), %reg` or
  ;; `leaq (%rax), %reg`.
  (let
    [src
      "(defstruct Big3 (a i64) (b i64) (c i64))
(define g0 : Big3 (Big3 0 0 0))
(define g1 : Big3 (Big3 0 0 0))
(define g2 : Big3 (Big3 0 0 0))
(define (make-big [x : i64]) : Big3
  (Big3 x (+ x 1) (+ x 2)))
(define (fill-all [x : i64]) : i64
  (set! g0 (make-big x))
  (set! g1 (make-big (+ x 10)))
  (set! g2 (make-big (+ x 20)))
  (+ g0.a (+ g1.b g2.c)))
(define (main) : i64
  (fill-all 5))"]
    (match (test_support.compiler-backend-lower-source-for-target
      (string.copy (& src))
      (be_state.CompilerBackendTarget.Linux))
      [(Ok prog spans owner)
        (match (opt.optimize-program-with-spans-and-level (& prog) spans 2)
          [(Program opt-prog opt-spans)
            (let
              [st
                (be_state.compiler-backend-state-new
                  (ci.intern-compat-state-capture-active))]
              (be_state.compiler-backend-state-set-opt-level! st 2)
              (let
                [u
                  (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                    st
                    (ast.ast-node-pool-reader-context-current)
                    opt-prog
                    (be_state.CompilerBackendTarget.Linux)
                    (be_state.CompilerBackendMode.Scalar)
                    opt-spans
                    false
                    false
                    (profile_state.compiler-profile-state-new))
                    [(Ok u) u]
                    [(Err d) (io.panic (deref d).message)])]
                [asm (mir_print.mir-object-unit-print-asm (& u))]
                (test.assert-true
                  (>= (unit-fn-frame (& u) "fill_all") 0)
                  "fill_all emitted via MIR")
                (test.assert-true
                  (not (string.contains (& asm) "leaq (%r12), %r12"))
                  "reuse-bases! drops redundant leaq (%r12), %r12")
                (test.assert-true
                  (not (string.contains (& asm) "leaq (%r15), %r15"))
                  "reuse-bases! drops redundant leaq (%r15), %r15")
                (test.assert-true
                  (not (string.contains (& asm) "leaq (%rax), %r12"))
                  "reuse-bases! drops redundant leaq (%rax), %r12")
                (test.assert-true
                  (not (string.contains (& asm) "leaq (%rax), %r15"))
                  "reuse-bases! drops redundant leaq (%rax), %r15"))
              (lower.compiler-lower-arena-state-release!
                (lower.compiler-lower-state-arenas owner)))])]
      [(Err d) (io.panic (deref d).message)])
    (assert-exit-code (& src) "48|")))

(test
  mir-pic-extern-fp-select-cmp-store-no-s1-clobber
  ;; Under the shared-object (PIC) code model, extern FP globals materialize via
  ;; `mir-op-lea-sym` (rewritten to @GOTPCREL). Verify that the register for that
  ;; address holds nothing live in FP Select, spilled FP Eq/Ne, or extern->extern
  ;; FP Store.
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @ext_fa symbol \"ext_fa\" : f64 abi typelisp
extern @ext_fb symbol \"ext_fb\" : f64 abi typelisp
extern @ext_sink symbol \"ext_sink\" : (-> i64) abi c
function @so_fp_sel(c=%0:bool) -> f64 vars 21 {
entry:
  %19 = load &@ext_fa : f64
  %20 = load &@ext_fb : f64
  %1 = select %0, %19, %20 lanes 0 : f64
  return %1
}
function @so_fp_cmp_spill(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64) -> i64 vars 25 {
entry:
  %21 = load &@ext_fa : f64
  %22 = load &@ext_fb : f64
  %6 = eq %21, %22 : bool
  %23 = load &@ext_fa : f64
  %24 = load &@ext_fb : f64
  %7 = ne %23, %24 : bool
  %8 = call @ext_sink() : i64
  %9 = cast %6 : bool to i64
  %10 = cast %7 : bool to i64
  %11 = add %0, %1 : i64
  %12 = add %11, %2 : i64
  %13 = add %12, %3 : i64
  %14 = add %13, %4 : i64
  %15 = add %14, %5 : i64
  %16 = add %15, %8 : i64
  %17 = add %16, %9 : i64
  %18 = add %17, %10 : i64
  return %18
}
function @so_fp_store() -> i64 vars 1 {
entry:
  %0 = load &@ext_fa : f64
  store @ext_fb, %0 : f64
  return 0
}"]
    [prog (ir-text-program (& text) false)]
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (be_state.compiler-backend-state-set-opt-level! st 2)
    (be_state.compiler-backend-state-set-shared-object-code-model! st true)
    (let
      [u
        (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
          st
          (ast.ast-node-pool-reader-context-current)
          prog
          (be_state.CompilerBackendTarget.Linux)
          (be_state.CompilerBackendMode.Scalar)
          (ir.compiler-source-spans-empty)
          false
          false
          (profile_state.compiler-profile-state-new))
          [(Ok u) u]
          [(Err d) (io.panic (deref d).message)])]
      [saw-sel? : bool false]
      [saw-cmp? : bool false]
      [saw-store? : bool false]
      (for [fi (iterator.range 0 u.fn-units.len)]
        (let
          [fu (& (array-ref u.fn-units.slots fi))]
          [sym (& fu.symbol)]
          [lo : i64 fu.instr-start]
          [hi : i64 (+ fu.instr-start fu.instr-len)]
          (when
            (string.contains sym "so_fp_sel")
            (set! saw-sel? true)
            (let
              [cond-written? : bool false]
              [g2x-pos : i64 -1]
              (for [i (iterator.range lo hi)]
                (let
                  [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
                  [op : i64 (cast ins.op : i64)]
                  ;; The condition arrives in %rdi.
                  (when
                    (and
                      (= op mir_obj.mir-op-lea-sym)
                      (< g2x-pos 0)
                      (= (cast ins.dst : i64) 7))
                    (set! cond-written? true))
                  (when
                    (and
                      (= op mir_obj.mir-op-fp)
                      (= (cast ins.cc : i64) mir_obj.mir-fp-g2x)
                      (= (cast ins.dst : i64) 1))
                    (set! g2x-pos i))))
              (test.assert-true
                (and (>= g2x-pos 0) (not cond-written?))
                "no GOT address overwrites the PIC FP Select condition")))
          (when
            (string.contains sym "so_fp_cmp_spill")
            (set! saw-cmp? true)
            (let
              [cmp-seqs : i64 0]
              (for [i (iterator.range lo hi)]
                (let
                  [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
                  (when
                    (and
                      (= (cast ins.op : i64) mir_obj.mir-op-jcc-local)
                      (= (cast ins.cc : i64) 10)
                      (< (+ i 1) hi))
                    (let
                      [setcc : mir_obj.MirInstr
                        (array-ref u.fn-instrs.slots (+ i 1))]
                      [dr : i64 (cast setcc.dst : i64)]
                      (test.assert-i64-eq
                        (cast setcc.op : i64)
                        mir_obj.mir-op-setcc
                        "FP Eq/Ne jp is followed by setcc")
                      (+= cmp-seqs 1)
                      (let
                        [k : i64 (- i 1)]
                        (while (>= k lo)
                          (let
                            [p : mir_obj.MirInstr
                              (array-ref u.fn-instrs.slots k)]
                            [pop : i64 (cast p.op : i64)]
                            (when
                              (and
                                (= pop mir_obj.mir-op-mov-ri)
                                (= (cast p.dst : i64) dr))
                              (break))
                            (when
                              (= pop mir_obj.mir-op-lea-sym)
                              (test.assert-true
                                (!= (cast p.dst : i64) dr)
                                "PIC FP Eq/Ne GOT lea-sym must not clobber bool dst reg"))
                            (-= k 1))))))))
              (test.assert-i64-eq
                cmp-seqs
                2
                "so_fp_cmp_spill checks both Eq and Ne sequences")))
          (when
            (string.contains sym "so_fp_store")
            (set! saw-store? true)
            (let
              [accesses : i64 0]
              (for [i (iterator.range lo (- hi 1))]
                (let
                  [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
                  [next : mir_obj.MirInstr
                    (array-ref u.fn-instrs.slots (+ i 1))]
                  (when
                    (= (cast ins.op : i64) mir_obj.mir-op-lea-sym)
                    (test.assert-true
                      (and
                        (= (cast next.op : i64) mir_obj.mir-op-fp)
                        (= (cast next.src1 : i64) (cast ins.dst : i64)))
                      "each GOT address is used before its register is written")
                    (+= accesses 1))))
              (test.assert-i64-eq
                accesses
                2
                "PIC extern->extern FP Store reads one cell and writes the other")))))
      (test.assert-true saw-sel? "so_fp_sel lowered via MIR")
      (test.assert-true saw-cmp? "so_fp_cmp_spill lowered via MIR")
      (test.assert-true saw-store? "so_fp_store lowered via MIR")
      (let
        [asm : String (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-true
          (string.contains (& asm) "ext_fa@GOTPCREL(%rip)")
          "PIC FP extern ext_fa rewrites to GOTPCREL")
        (test.assert-true
          (string.contains (& asm) "ext_fb@GOTPCREL(%rip)")
          "PIC FP extern ext_fb rewrites to GOTPCREL")
        (test.assert-true
          (not (string.contains (& asm) "ext_fa(%rip)"))
          "no raw RIP-relative ext_fa survives PIC rewrite")
        (test.assert-true
          (not (string.contains (& asm) "ext_fb(%rip)"))
          "no raw RIP-relative ext_fb survives PIC rewrite")))))

(test
  mir-compact-block-unsigned-dword-high-bits
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @dword_sum(p=%0:(Ptr i32), x=%1:i32) -> i64 vars 8 cold {
entry:
  %2 = load %0 : i32
  %3 = cast %2 : i32 to i64
  %4 = bit_and %3, 4294967295 : i64
  %5 = cast %1 : i32 to i64
  %6 = bit_and %5, 4294967295 : i64
  %7 = add %4, %6 : i64
  return %7
}
function @check_sum() -> i64 vars 4 {
entry:
  %0 = mov -2147483648 : i32
  %1 = addr_of %0 storage 1 : (Array String 4)
  %2 = call dword_sum(%1, -1) : i64
  %3 = eq %2, 6442450943 : i64
  branch %3, good, bad
good:
  return 42
bad:
  return 1
}"]
    [body "entry:\n  %0 = call check_sum() : i64\n  return %0"]
    (for [tgt
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (ir-exec-unit (& text) tgt 2)]
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
        (test.assert-i64-eq
          (unit-fn-width-count (& u) "dword_sum" mir_obj.mir-op-load 4)
          1
          "read exactly one dword")
        (test.assert-i64-eq
          (unit-fn-op-count (& u) "dword_sum" mir_obj.mir-op-mov-sx)
          0
          "register dword needs no sign extension")
        (match (mir_print.mir-object-unit-verify-print-parity
          (& u)
          false
          (& obj.bytes))
          [(Ok _) unit]
          [(Err msg) (io.panic msg)])))
    (when
      (cfg linux true false)
      (test.assert-true
        (string.eq (& (ir-build-run (& text) (& body))) "42|")
        "0x80000000 and 0xffffffff both reach the sum with zero high bits"))))

(test
  mir-compact-block-unsigned-dword
  (let
    [rr mir_obj.mir-op-mov-rr]
    [sx mir_obj.mir-op-mov-sx]
    [ld mir_obj.mir-op-load]
    [sym mir_obj.mir-op-load-sym]
    [b (mir_obj.mir-fn-builder-new)]
    [tails (mir_leaf.tail-ends-new)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-note-loc! (&mut b) 10)
    (mir_leaf.mem! (&mut b) ld 4 9 7 9 2 1 -16)
    (mir_obj.mir-fn-builder-note-loc! (&mut b) 20)
    (push-ins! (&mut b) rr 4 9 9 0 0)
    ;; Already zero extended. Both instructions can now disappear.
    (mir_obj.mir-fn-builder-note-loc! (&mut b) 30)
    (push-ins! (&mut b) sx 4 9 9 0 0)
    (push-ins! (&mut b) rr 4 9 9 0 0)
    (mir_obj.mir-fn-builder-note-loc! (&mut b) 40)
    (mir_leaf.mov! (&mut b) sym 4 10 0 1 17)
    (push-ins! (&mut b) rr 4 10 10 0 0)
    (push-ins! (&mut b) sx 4 11 8 0 0)
    (push-ins! (&mut b) rr 4 11 11 0 0)
    (push-ins! (&mut b) sx 4 1 1 0 0)
    (push-ins! (&mut b) rr 4 1 1 0 0)
    ;; The new writes establish z32 alone. A later sign extension must run once.
    (for [d (array (cast 9 : i64) 10 11 1)]
      (push-ins! (&mut b) rr 4 d d 0 0)
      (push-ins! (&mut b) sx 4 d d 0 0)
      (push-ins! (&mut b) sx 4 d d 0 0))
    (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut tails))
    (mir_obj.mir-fn-builder-unique-locs! (&mut b) 0)
    (test.assert-i64-eq
      b.instrs.len
      8
      "four dword writes and four sign extensions")
    (test.assert-i64-eq b.locs.len 4 "two surviving line rows")
    (test.assert-i64-eq (array-ref b.locs.slots 1) 10 "load keeps its location")
    (test.assert-i64-eq
      (array-ref b.locs.slots 2)
      1
      "next row follows removed copies")
    (test.assert-i64-eq
      (array-ref b.locs.slots 3)
      40
      "next load keeps its location")
    (let
      [x (& (array-ref b.instrs.slots 0))]
      [y (& (array-ref b.instrs.slots 1))]
      (test.assert-true
        (and
          (= (cast x.op : i64) ld)
          (= x.width 4)
          (= x.flags 0)
          (= x.dst 9)
          (= x.src1 7)
          (= x.src2 9)
          (= x.scale 2)
          (= x.imm -16))
        "unsigned indexed load keeps its full address")
      (test.assert-true
        (and
          (= (cast y.op : i64) sym)
          (= y.width 4)
          (= y.flags 0)
          (= y.dst 10)
          (= y.imm 17))
        "unsigned symbol load keeps its symbol"))
    (for [i (iterator.range 2 4)]
      (let
        [ins (& (array-ref b.instrs.slots i))]
        (test.assert-true
          (and
            (= (cast ins.op : i64) rr)
            (= ins.width 4)
            (if (= i 2)
              (and (= ins.dst 11) (= ins.src1 8))
              (and (= ins.dst 1) (= ins.src1 1))))
          "dword copy keeps the original register pair")))
    (test.assert-i64-eq
      (count-ops (& b) sx)
      4
      "s32 follows each remaining movslq")))

(test
  mir-compact-block-unsigned-dword-guards
  (let
    [rr mir_obj.mir-op-mov-rr]
    [sx mir_obj.mir-op-mov-sx]
    [ld mir_obj.mir-op-load]
    [nr mir_obj.mir-no-reg]
    ;; Producer op, width, dst, src1, src2, then copy width, dst, src.
    [rows
      (array
        (array ld 1 9 7 nr 4 9 9)
        (array ld 2 9 7 nr 4 9 9)
        (array ld 8 9 7 nr 4 9 9)
        (array sx 1 9 7 0 4 9 9)
        (array sx 2 9 7 0 4 9 9)
        (array sx 4 9 7 0 8 9 9)
        (array ld 4 9 7 nr 4 8 8)
        (array sx 4 9 7 0 4 9 8)
        (array sx 4 9 7 0 4 8 9)
        (array ld 4 4 7 nr 4 4 4)
        (array sx 4 nr 7 0 4 nr nr)
        (array sx 4 9 32 0 4 9 9)
        (array ld 4 9 32 nr 4 9 9)
        (array ld 4 9 7 4 4 9 9))]
    (for [row (& rows)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        [tails (mir_leaf.tail-ends-new)]
        [op (array-ref row 0)]
        [flags : i64
          (if (= op ld)
            1
            0)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (mir_leaf.mem!
          (&mut b)
          op
          (array-ref row 1)
          (array-ref row 2)
          (array-ref row 3)
          (array-ref row 4)
          0
          flags
          0)
        (push-ins!
          (&mut b)
          rr
          (array-ref row 5)
          (array-ref row 6)
          (array-ref row 7)
          0
          0)
        (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut tails))
        ;; A 64-bit self-copy is a no-op compaction drops; any other copy
        ;; stays beside its producer.
        (test.assert-i64-eq
          b.instrs.len
          (if (and
            (= (array-ref row 5) 8)
            (= (array-ref row 6) (array-ref row 7)))
            1
            2)
          "nonmatching pair remains")
        (test.assert-i64-eq (count-ops (& b) op) 1 "producer opcode unchanged")
        (test.assert-i64-eq
          (cast (array-ref b.instrs.slots 0).flags : i64)
          flags
          "load signedness unchanged")))
    (for [op
      (array
        mir_obj.mir-op-local
        mir_obj.mir-op-label
        mir_obj.mir-op-blk-label
        mir_obj.mir-op-test-rr)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        [tails (mir_leaf.tail-ends-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-ins! (&mut b) sx 4 9 7 0 0)
        (if (= op mir_obj.mir-op-test-rr)
          (push-ins! (&mut b) op 8 0 9 9 0)
          (mir_leaf.br! (&mut b) op 0 0))
        (push-ins! (&mut b) rr 4 9 9 0 0)
        (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut tails))
        (test.assert-i64-eq b.instrs.len 3 "no fold across a label or use")
        (test.assert-i64-eq
          (count-ops (& b) sx)
          1
          "signed value remains available")))))

(test
  mir-compact-block-local-label-resets-z32-s32
  ;; A 32-bit zero/sign-extending write inside one arm of a local branch must
  ;; not let `compact-block-xmm!` elide a width extension after the `mir-op-local`
  ;; merge label.
  (let
    [rax : i64 abi.compiler-reg-id-rax]
    [rdx : i64 abi.compiler-reg-id-rdx]
    [rdi : i64 abi.compiler-reg-id-rdi]
    [rsi : i64 abi.compiler-reg-id-rsi]
    [b (mir_obj.mir-fn-builder-new)]
    [tails (mir_leaf.tail-ends-new)]
    [l-z : i64 (mir_obj.mir-fn-builder-new-label! (&mut b))]
    [l-s : i64 (mir_obj.mir-fn-builder-new-label! (&mut b))]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    ;; Arm 1 writes full 64-bit %rax, branches to merge `l-z`; arm 2 writes
    ;; 32-bit zero-extended %rax; post-merge `movl %eax, %eax` must survive.
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-mov-rr
      8
      0
      rax
      rsi
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-jcc-local
      0
      4
      0
      0
      0
      0
      0
      l-z)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-mov-rr
      4
      0
      rax
      rdi
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-local
      0
      0
      0
      0
      0
      0
      0
      l-z)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-mov-rr
      4
      0
      rax
      rax
      0
      0
      0
      0)
    ;; Arm 1 writes full 64-bit %rdx, branches to merge `l-s`; arm 2 writes
    ;; 32-bit sign-extended %rdx; post-merge `movslq %edx, %rdx` must survive.
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-mov-rr
      8
      0
      rdx
      rsi
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-jcc-local
      0
      4
      0
      0
      0
      0
      0
      l-s)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-mov-sx
      4
      0
      rdx
      rdi
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-local
      0
      0
      0
      0
      0
      0
      0
      l-s)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-mov-sx
      4
      0
      rdx
      rdx
      0
      0
      0
      0)
    (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut tails))
    (let
      [saw-zext? : bool false]
      [saw-sext? : bool false]
      (for [i (iterator.range 0 b.instrs.len)]
        (let
          [ins : mir_obj.MirInstr (array-ref b.instrs.slots i)]
          (when
            (and
              (= (cast ins.op : i64) mir_obj.mir-op-mov-rr)
              (= (cast ins.width : i64) 4)
              (= (cast ins.dst : i64) rax)
              (= (cast ins.src1 : i64) rax))
            (set! saw-zext? true))
          (when
            (and
              (= (cast ins.op : i64) mir_obj.mir-op-mov-sx)
              (= (cast ins.width : i64) 4)
              (= (cast ins.dst : i64) rdx)
              (= (cast ins.src1 : i64) rdx))
            (set! saw-sext? true))))
      (test.assert-true
        saw-zext?
        "mir-op-local resets z32 so post-merge 32-bit zero-extension survives")
      (test.assert-true
        saw-sext?
        "mir-op-local resets s32 so post-merge 32-bit sign-extension survives")))
  ;; Straight-line `movd %xmm2, %eax` (mir-fp-x2g width 4) zero-extends %rax,
  ;; so an immediately following `movl %eax, %eax` is elided.
  (let
    [rax : i64 abi.compiler-reg-id-rax]
    [b (mir_obj.mir-fn-builder-new)]
    [tails (mir_leaf.tail-ends-new)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-fp
      4
      mir_obj.mir-fp-x2g
      rax
      2
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-mov-rr
      4
      0
      rax
      rax
      0
      0
      0
      0)
    (mir_leaf.compact-block-xmm! (&mut b) 0 0 0 false (&mut tails))
    (test.assert-i64-eq
      b.instrs.len
      1
      "mir-fp-x2g width-4 sets z32 and elides redundant 32-bit zero-extension")))

(test
  mir-leaf-route-metrics
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [mixed-ir
      "extern @ext_fn symbol \"ext_fn\" : (i64 -> i64) abi c
function @leaf_add(a=%0:i64, b=%1:i64) -> i64 vars 4 {
entry:
  %2 = add %0, %1 : i64
  return %2
}
function @framed_caller(x=%0:i64) -> i64 vars 4 {
entry:
  %1 = call ext_fn(%0) : i64
  %2 = add %1, 1 : i64
  return %2
}"]
    ;; Verify both Linux ELF64 and Windows COFF64 at -O2: leaf_add and
    ;; framed_caller have accurate frame/code bytes.
    (for [t (iterator.range 0 2)]
      (let
        [target
          (if (= t 0)
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendTarget.Windows))]
        [u (ir-unit (& mixed-ir) target 2 true)]
        [metrics (mir_obj.mir-object-unit-code-bytes (& u))]
        [leaf-idx : i64 -1]
        [framed-idx : i64 -1]
        (test.assert-true
          metrics.valid
          "MIR code-byte metrics succeed on Linux and Windows")
        (for [i (iterator.range 0 u.fn-units.len)]
          (let
            [sym (& (array-ref u.fn-units.slots i).symbol)]
            (when (string.contains sym "leaf_add") (set! leaf-idx i))
            (when (string.contains sym "framed_caller") (set! framed-idx i))))
        (test.assert-true (>= leaf-idx 0) "leaf_add emitted as MIR")
        (test.assert-true (>= framed-idx 0) "framed_caller emitted as MIR")
        (test.assert-i64-eq
          (mir_obj.mir-fn-frame-bytes
            (& u)
            (& (array-ref u.fn-units.slots leaf-idx)))
          0
          "frameless leaf_add has 0 frame bytes")
        (test.assert-true
          (>
            (mir_obj.mir-fn-frame-bytes
              (& u)
              (& (array-ref u.fn-units.slots framed-idx)))
            0)
          "framed_caller has positive frame bytes")
        (test.assert-true
          (> (array-ref metrics.fn-code-bytes leaf-idx) 0)
          "leaf_add has positive code bytes")
        (test.assert-true
          (> (array-ref metrics.fn-code-bytes framed-idx) 0)
          "framed_caller has positive code bytes")))))

;; What typed MIR refuses ends the emission with an internal error that names the
;; function, the reason and the instruction. Only hand-written IR gets there.
(test
  mir-refusal-is-an-internal-error
  (cbi.compiler-builtin-initialize-for-parse!)
  (assert-refused
    "function @leaf_add(a=%0:i64, b=%1:i64) -> i64 vars 4 {
entry:
  %2 = add %0, %1 : i64
  return %2
}
function @__tl_spmd_ret_uniform_fb(a=%0:i64, b=%1:i64) -> i64 vars 4 {
entry:
  %2 = add %0, %1 : i64
  return %2
}"
    (be_state.CompilerBackendMode.Scalar)
    "__tl_spmd_ret_uniform_fb"
    "precheck:sym-runtime"
    "")
  ;; A phi after another instruction.
  (assert-refused
    "function @late_phi(x=%0:i64) -> i64 vars 3 {
entry:
  jump done
done:
  %1 = add %0, 1 : i64
  %2 = phi [%0, entry] : i64
  return %2
}"
    (be_state.CompilerBackendMode.Scalar)
    "late_phi"
    "precheck:empty-or-phi"
    "")
  ;; A sum of lanes this narrow has no form.
  (assert-refused
    "function @narrow_sum(a=%0:i8) -> i8 vars 3 {
entry:
  %1 = splat %0 lanes 32 : i8
  %2 = vector_reduce_sum %1 lanes 32 : i8
  return %2
}"
    (be_state.CompilerBackendMode.Avx2)
    "narrow_sum"
    "precheck:instr-ok"
    "note: refused instruction: %2 = vector_reduce_sum %1 lanes 32 : i8"))

;; Assemble a Linux IR unit at LVL with a `_tl_start` stub, verify print parity,
;; link, run, and return the process exit code.
(define (run-ir-linux-at
  [stem : (& str)]
  [text : (& str)]
  [stub : (& str)]
  [must-be-mir : (& (__tl_dyn-array String))]
  [lvl : i64]) : i64
  (run-unit-linux
    stem
    (ir-unit text (be_state.CompilerBackendTarget.Linux) lvl true)
    stub
    must-be-mir))

(define (run-unit-linux
  [stem : (& str)]
  [unit0 : mir_obj.MirObjectUnit]
  [stub : (& str)]
  [must-be-mir : (& (__tl_dyn-array String))]) : i64
  (let
    [u : mir_obj.MirObjectUnit unit0]
    (for [i (iterator.range 0 (array-length must-be-mir))]
      (let
        [fn-name (& (array-ref must-be-mir i))]
        (test.assert-true
          (not (string.contains (& u.legacy-asm) (str_cat.str-cat fn-name ":")))
          (str_cat.str-cat fn-name " lowers via MIR"))))
    (set! u.legacy-asm (str_cat.str-cat (& u.legacy-asm) stub))
    (let
      [assembled (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
      (match (mir_print.mir-object-unit-verify-print-parity
        (& u)
        false
        (& assembled.bytes))
        [(Ok _) unit]
        [(Err msg) (io.panic msg)])
      (if (cfg linux true false)
        (let
          [_mk1 (fs.mkdir-status "target")]
          [_mk2 (fs.mkdir-status "target/exp")]
          [_mk3 (fs.mkdir-status "target/exp/c392-fold-gep-tests")]
          [obj-path
            (str_cat.str-cat "target/exp/c392-fold-gep-tests/" stem ".o")]
          [bin-path
            (str_cat.str-cat "target/exp/c392-fold-gep-tests/" stem ".bin")]
          [_pre1 (fs.remove-file-status (& bin-path))]
          [_pre2 (fs.remove-file-status (& obj-path))]
          (match (io.try-write-file
            (& obj-path)
            (buf.str-as-bytes (& assembled.bytes)))
            [(OkIoUnit) unit]
            [(ErrIoUnit e) (io.panic (io.error-message e))])
          (match (elf_link.link
            (& obj-path)
            ""
            (& bin-path)
            (elf_link.compiler-link-origins)
            true)
            [(Linked) unit]
            [(Failed f) (io.panic f.message)])
          (let
            [code : i64 (run-and-exit-code (& bin-path))]
            [_rm1 (fs.remove-file-status (& bin-path))]
            [_rm2 (fs.remove-file-status (& obj-path))]
            code))
        42))))

(define (run-ir-o2-linux
  [stem : (& str)]
  [text : (& str)]
  [stub : (& str)]
  [must-be-mir : (& (__tl_dyn-array String))]) : i64
  (run-ir-linux-at stem text stub must-be-mir 2))

(define (run-ir-o1-linux
  [stem : (& str)]
  [text : (& str)]
  [stub : (& str)]
  [must-be-mir : (& (__tl_dyn-array String))]) : i64
  (run-ir-linux-at stem text stub must-be-mir 1))

;; Whether function `f` of `text` keeps the -O2 plan made after
;; `fold-gep-offsets`: only that plan records Gep displacements. `vw` is the
;; function's vector width in bytes, or 0.
(define (o2-keeps-gep-folds? [text : (& str)] [f : i64] [vw : i64]) : bool
  (let
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [bases (ast.ast-node-pool-reader-type-segment-bases)]
    [prog (ir-text-program text false)]
    (be_state.compiler-backend-state-set-opt-level! st 2)
    (be_state.compiler-backend-state-set-closed-link! st true)
    (match (& prog)
      [(Program _ fns exts _)
        (let
          [pi
            (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
              st
              bases
              (& (ir.compiler-ir-global-seq-empty))
              fns
              exts
              (profile_state.compiler-profile-state-new))]
          [plan
            (mir_leaf.prepare-o2-plan
              vw
              bases
              (be_state.CompilerBackendTarget.Linux)
              pi
              (ir.compiler-ir-function-seq-borrow fns f)
              0
              0)]
          (> (array-length plan.gep-disp) 0))])))

;; A function under register pressure whose Geps share the foldable `%2`, in a
;; loop that `latch` may enclose in a second one. `attrs` may mark it cold;
;; `simd?` trades one of the live values for a vector load.
(define (gep-loop-text [attrs : (& str)] [simd? : bool] [latch : (& str)]) : String
  (str_cat.str-cat
    "function @gep_loop(base=%0:(Ptr f64), x=%1:i64) -> i64 vars 46 "
    attrs
    "{
entry:
  jump outer
outer:
  jump body
body:
  %10 = add %1, 2 : i64
  %11 = add %1, 3 : i64
  %12 = add %1, 4 : i64
  %13 = add %1, 5 : i64
  %14 = add %1, 6 : i64
  %15 = add %1, 7 : i64
  %16 = add %1, 8 : i64
  %17 = add %1, 9 : i64
  %18 = add %1, 10 : i64
  %19 = add %1, 11 : i64
  %20 = add %1, 12 : i64
"
    (if simd?
      ""
      "  %21 = add %1, 13 : i64
")
    "  %2 = add %1, 1 : i64
  %3 = gep %0, %2 : f64
  %4 = load %3 : f64
  %5 = gep %0, %2 : f64
  %6 = load %5 : f64
  %7 = gep %0, %2 : f64
  %8 = load %7 : f64
  %22 = add %4, %6 : f64
  %23 = add %22, %8 : f64
  %24 = cast %23 : f64 to i64
  %25 = add %10, %11 : i64
  %26 = add %12, %13 : i64
  %27 = add %14, %15 : i64
  %28 = add %16, %17 : i64
  %29 = add %18, %19 : i64
"
    (if simd?
      "  %21 = vector_load %0, 0 lanes 2 : f64
  %30 = add %20, 13 : i64
"
      "  %30 = add %20, %21 : i64
")
    "  %31 = add %25, %26 : i64
  %32 = add %27, %28 : i64
  %33 = add %29, %30 : i64
  %34 = add %31, %32 : i64
  %35 = add %34, %33 : i64
  %36 = add %35, %24 : i64
  %37 = lt %1, 0 : i64
  branch %37, body, latch
latch:
  %38 = lt %1, 0 : i64
"
    latch
    "
done:
  return %36
}"))

;; The second plan costs a whole register allocation, so only a fold in a
;; nested loop of a function that is not cold buys it. The SIMD plan knows no
;; loop depths, so there any fold does.
(test
  mir-fold-gep-offsets-needs-nested-loop
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [once (gep-loop-text "" false "  jump done")]
    [nested (gep-loop-text "" false "  branch %38, outer, done")]
    [cold (gep-loop-text "cold " false "  branch %38, outer, done")]
    [simd (gep-loop-text "" true "  jump done")]
    [cold-simd (gep-loop-text "cold " true "  jump done")]
    (test.assert-true
      (not (o2-keeps-gep-folds? (& once) 0 0))
      "a fold at loop depth 1 does not plan again")
    (test.assert-true
      (o2-keeps-gep-folds? (& nested) 0 0)
      "a fold at loop depth 2 plans again and keeps the folded plan")
    (test.assert-true
      (not (o2-keeps-gep-folds? (& cold) 0 0))
      "a cold function does not plan again")
    (test.assert-true
      (o2-keeps-gep-folds? (& simd) 0 16)
      "a SIMD function plans again whatever the loop depth")
    (test.assert-true
      (o2-keeps-gep-folds? (& cold-simd) 0 16)
      "a cold SIMD function plans again too")))

;; Regression (Bug 1): when `plan-o2` caller-save/loop shadow rewrites remap
;; `(Gep g base (Var x) f64)` to `(Gep w base' (Var x') f64)` (`w >= orig-vars`),
;; the pre-regalloc folded displacement `gep-disp[g]` must propagate to `w`
;; across both direct (`dst-arena == 0`) and wave-tiled (`dst-arena != 0`) O2
;; planning paths.
(test
  mir-fold-gep-offsets-shadow-var-remap
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @ext_clobber symbol \"ext_clobber\" : (-> i64 i64 i64 i64 i64 i64 i64) abi c
function @shadow_gep_sibling(a=%0:i64) -> i64 vars 2 {
entry:
  %1 = add %0, 1 : i64
  return %1
}
function @shadow_gep_wave(base=%0:(Ptr f64), x=%1:i64, a0=%2:i64, a1=%3:i64, a2=%4:i64, a3=%5:i64, a4=%6:i64, a5=%7:i64) -> i64 vars 67 {
entry:
  jump outer
outer:
  jump inner
inner:
  %8 = add %1, 2 : i64
  %9 = add %1, 3 : i64
  %10 = add %1, 4 : i64
  %11 = add %1, 5 : i64
  %12 = add %1, 6 : i64
  %13 = add %1, 7 : i64
  %14 = add %1, 8 : i64
  %15 = add %1, 9 : i64
  %16 = add %1, 1 : i64
  %17 = gep %0, %16 : f64
  %18 = load %17 : f64
  %19 = gep %0, %16 : f64
  %20 = load %19 : f64
  %21 = gep %0, %16 : f64
  %22 = load %21 : f64
  %23 = sub %18, %20 : f64
  %24 = sub %22, %18 : f64
  %25 = add %23, %24 : f64
  %26 = add %8, %9 : i64
  %27 = add %10, %11 : i64
  %28 = add %12, %13 : i64
  %29 = add %14, %15 : i64
  %30 = add %26, %27 : i64
  %31 = add %28, %29 : i64
  %32 = add %30, %31 : i64
  %33 = add %1, 1 : i64
  %34 = gep %0, %33 : f64
  %35 = load %34 : f64
  %36 = add %35, %35 : f64
  %37 = add %36, %25 : f64
  store_ptr %34, %37 : f64
  %38 = load %34 : f64
  %39 = call ext_clobber(%2, %3, %4, %5, %6, %7) : i64
  %40 = call ext_clobber(%2, %3, %4, %5, %6, %7) : i64
  %41 = call ext_clobber(%2, %3, %4, %5, %6, %7) : i64
  %42 = call ext_clobber(%2, %3, %4, %5, %6, %7) : i64
  %43 = call ext_clobber(%2, %3, %4, %5, %6, %7) : i64
  %44 = call ext_clobber(%2, %3, %4, %5, %6, %7) : i64
  %45 = load %34 : f64
  %46 = add %38, %45 : f64
  %47 = cast %46 : f64 to i64
  %48 = add %47, %39 : i64
  %49 = add %48, %40 : i64
  %50 = add %49, %41 : i64
  %51 = add %50, %42 : i64
  %52 = add %51, %43 : i64
  %53 = add %52, %44 : i64
  %54 = add %53, %32 : i64
  jump hot
hot:
  %56 = phi [%54, inner], [%62, hot] : i64
  %57 = add %56, %2 : i64
  %58 = add %57, %3 : i64
  %59 = add %58, %4 : i64
  %60 = add %59, %5 : i64
  %61 = add %60, %6 : i64
  %62 = add %61, %7 : i64
  %63 = lt %1, 0 : i64
  branch %63, hot, tail
tail:
  %64 = sub %62, 50 : i64
  %65 = lt %1, 0 : i64
  branch %65, inner, latch
latch:
  %66 = lt %1, 0 : i64
  branch %66, outer, done
done:
  return %64
}
function @shadow_gep_direct(base=%0:(Ptr f64), x=%1:i64, a0=%2:i64, a1=%3:i64, a2=%4:i64, a3=%5:i64, a4=%6:i64, a5=%7:i64) -> i64 vars 69 {
entry:
  %8 = call shadow_gep_wave(%0, %1, %2, %3, %4, %5, %6, %7) : i64
  jump outer
outer:
  jump inner
inner:
  %9 = add %1, 2 : i64
  %10 = add %1, 3 : i64
  %11 = add %1, 4 : i64
  %12 = add %1, 5 : i64
  %13 = add %1, 6 : i64
  %14 = add %1, 7 : i64
  %15 = add %1, 8 : i64
  %16 = add %1, 9 : i64
  %17 = add %1, 1 : i64
  %18 = gep %0, %17 : f64
  %19 = load %18 : f64
  %20 = gep %0, %17 : f64
  %21 = load %20 : f64
  %22 = gep %0, %17 : f64
  %23 = load %22 : f64
  %24 = sub %19, %21 : f64
  %25 = sub %23, %19 : f64
  %26 = add %24, %25 : f64
  %27 = add %9, %10 : i64
  %28 = add %11, %12 : i64
  %29 = add %13, %14 : i64
  %30 = add %15, %16 : i64
  %31 = add %27, %28 : i64
  %32 = add %29, %30 : i64
  %33 = add %31, %32 : i64
  %34 = add %1, 1 : i64
  %35 = gep %0, %34 : f64
  %36 = load %35 : f64
  %37 = add %36, %36 : f64
  %38 = add %37, %26 : f64
  store_ptr %35, %38 : f64
  %39 = load %35 : f64
  %40 = call ext_clobber(%2, %3, %4, %5, %6, %7) : i64
  %41 = call ext_clobber(%2, %3, %4, %5, %6, %7) : i64
  %42 = call ext_clobber(%2, %3, %4, %5, %6, %7) : i64
  %43 = call ext_clobber(%2, %3, %4, %5, %6, %7) : i64
  %44 = call ext_clobber(%2, %3, %4, %5, %6, %7) : i64
  %45 = call ext_clobber(%2, %3, %4, %5, %6, %7) : i64
  %46 = load %35 : f64
  %47 = add %39, %46 : f64
  %48 = cast %47 : f64 to i64
  %49 = add %48, %40 : i64
  %50 = add %49, %41 : i64
  %51 = add %50, %42 : i64
  %52 = add %51, %43 : i64
  %53 = add %52, %44 : i64
  %54 = add %53, %45 : i64
  %55 = add %54, %33 : i64
  jump hot
hot:
  %57 = phi [%55, inner], [%63, hot] : i64
  %58 = add %57, %2 : i64
  %59 = add %58, %3 : i64
  %60 = add %59, %4 : i64
  %61 = add %60, %5 : i64
  %62 = add %61, %6 : i64
  %63 = add %62, %7 : i64
  %64 = lt %1, 0 : i64
  branch %64, hot, tail
tail:
  %65 = sub %63, 50 : i64
  %66 = lt %1, 0 : i64
  branch %66, inner, latch
latch:
  %67 = lt %1, 0 : i64
  branch %67, outer, done
done:
  %68 = add %65, %8 : i64
  return %68
}
function @test_shadow_gep() -> i64 vars 12 {
entry:
  %4 = addr_of %3 storage 4 : f64
  %5 = gep %4, 0 : f64
  %6 = gep %4, 1 : f64
  %7 = cast 1 : i64 to f64
  %8 = cast 5 : i64 to f64
  store_ptr %5, %7 : f64
  store_ptr %6, %8 : f64
  %9 = call shadow_gep_direct(%4, 0, 1, 1, 1, 1, 1, 1) : i64
  return %9
}"]
    ;; buf[0] = 1.0, buf[1] = 5.0; x = 0 so gep(base, x+1) targets buf[1].
    ;; The 8 sums add 2 + 3 + .. + 9 = 44 and `hot` adds a0 + .. + a5 = 6,
    ;; cancelled by `sub _, 50`. The sums, %0, %1 and the six arguments leave no
    ;; register for the offset that three Geps share in the nested loop, so
    ;; folding it eliminates spills and the folded plan is kept. The Gep that
    ;; the arguments keep on the stack across 6 calls gets an M-G2b shadow var
    ;; `w >= orig-vars` before them.
    ;; shadow_gep_wave doubles buf[1] (5 -> 10) and returns 10 + 10 = 20.
    ;; shadow_gep_direct doubles buf[1] (10 -> 20) and returns 20 + 20 + 20 = 60.
    [stub
      ".text
.globl ext_clobber
ext_clobber:
    xorl %eax, %eax
    ret
.globl _tl_start
_tl_start:
    call _tl_test_shadow_gep
    movq %rax, %rdi
    movl $60, %eax
    syscall
"]
    [fns (__tl_make-array String 2)]
    (set! (array-ref fns 0) "_tl_shadow_gep_wave")
    (set! (array-ref fns 1) "_tl_shadow_gep_direct")
    (for [f (iterator.range 1 3)]
      (test.assert-true
        (o2-keeps-gep-folds? (& text) f 0)
        "the folded plan is the one emitted"))
    (let
      [got : i64 (run-ir-o2-linux "shadow_gep" (& text) (& stub) (& fns))]
      (test.assert-i64-eq
        got
        (if (cfg linux true false)
          60
          42)
        "caller-save shadow remapping preserves folded GEP displacement"))))

;; Regression: `fold-gep-offsets` (and downstream `defer-scan` / single-use
;; fusions) must not delete `t = add x, c` when a `Lend` gives the address of
;; `t`'s stack slot.
(test
  mir-fold-gep-offsets-addrof-temp-not-deleted
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "extern @ext_sink symbol \"ext_sink\" : (-> (Ptr i64) i64) abi c
function @dirty_stack() -> i64 vars 36 {
entry:
  %16 = addr_of %15 storage 16 : i64
  %17 = gep %16, 0 : i64
  %18 = gep %16, 1 : i64
  %19 = gep %16, 2 : i64
  %20 = gep %16, 3 : i64
  %21 = gep %16, 4 : i64
  %22 = gep %16, 5 : i64
  %23 = gep %16, 6 : i64
  %24 = gep %16, 7 : i64
  %25 = gep %16, 8 : i64
  %26 = gep %16, 9 : i64
  %27 = gep %16, 10 : i64
  %28 = gep %16, 11 : i64
  %29 = gep %16, 12 : i64
  %30 = gep %16, 13 : i64
  %31 = gep %16, 14 : i64
  %32 = gep %16, 15 : i64
  store_ptr %17, 77 : i64
  store_ptr %18, 77 : i64
  store_ptr %19, 77 : i64
  store_ptr %20, 77 : i64
  store_ptr %21, 77 : i64
  store_ptr %22, 77 : i64
  store_ptr %23, 77 : i64
  store_ptr %24, 77 : i64
  store_ptr %25, 77 : i64
  store_ptr %26, 77 : i64
  store_ptr %27, 77 : i64
  store_ptr %28, 77 : i64
  store_ptr %29, 77 : i64
  store_ptr %30, 77 : i64
  store_ptr %31, 77 : i64
  store_ptr %32, 77 : i64
  %33 = call ext_sink(%16) : i64
  return %33
}
function @gep_addrof_tmp(base=%0:(Ptr i64), x=%1:i64) -> i64 vars 62 {
entry:
  jump outer
outer:
  jump inner
inner:
  %10 = add %1, 2 : i64
  %11 = add %1, 3 : i64
  %12 = add %1, 4 : i64
  %13 = add %1, 5 : i64
  %14 = add %1, 6 : i64
  %15 = add %1, 7 : i64
  %16 = add %1, 8 : i64
  %17 = add %1, 9 : i64
  %18 = add %1, 10 : i64
  %19 = add %1, 11 : i64
  %48 = add %1, 12 : i64
  %50 = add %1, 13 : i64
  %22 = add %1, 1 : i64
  %34 = gep %0, %22 : f64
  %35 = load %34 : f64
  %40 = gep %0, %22 : f64
  %42 = load %40 : f64
  %41 = gep %0, %22 : f64
  %43 = load %41 : f64
  %44 = sub %35, %42 : f64
  %45 = sub %43, %35 : f64
  %46 = add %44, %45 : f64
  %23 = add %10, %11 : i64
  %24 = add %12, %13 : i64
  %25 = add %14, %15 : i64
  %26 = add %16, %17 : i64
  %27 = add %18, %19 : i64
  %29 = add %23, %24 : i64
  %30 = add %25, %26 : i64
  %32 = add %29, %30 : i64
  %49 = add %32, %27 : i64
  %51 = add %49, %48 : i64
  %33 = add %51, %50 : i64
  %2 = add %1, 1 : i64
  %3 = lend %2 : i64
  %4 = gep %0, %2 : i64
  %5 = load %4 : i64
  %6 = load %3 : i64
  %7 = add %5, %6 : i64
  %47 = cast %46 : f64 to i64
  %36 = add %7, %33 : i64
  %37 = sub %36, %33 : i64
  %38 = add %37, %47 : i64
  %60 = lt %1, 0 : i64
  branch %60, inner, latch
latch:
  %61 = lt %1, 0 : i64
  branch %61, outer, tail
tail:
  return %38
}
function @test_addrof_tmp() -> i64 vars 16 {
entry:
  %4 = addr_of %3 storage 4 : i64
  %5 = gep %4, 0 : i64
  %6 = gep %4, 1 : i64
  %7 = gep %4, 2 : i64
  %8 = gep %4, 3 : i64
  store_ptr %5, 10 : i64
  store_ptr %6, 15 : i64
  store_ptr %7, 19 : i64
  store_ptr %8, 25 : i64
  %9 = call dirty_stack() : i64
  %10 = call gep_addrof_tmp(%4, 1) : i64
  return %10
}"]
    ;; x = 1 -> %2 = 2 -> buf[2] = 19, *(&%2) = 2 -> 21.
    ;; Sibling `%22` reduces spills so `fold-gep-offsets` is adopted for the
    ;; function while `%2` stays protected by `lent` and `force-stack`.
    [stub
      ".text
.globl ext_sink
ext_sink:
    movq (%rdi), %rax
    ret
.globl _tl_start
_tl_start:
    call _tl_test_addrof_tmp
    movq %rax, %rdi
    movl $60, %eax
    syscall
"]
    [fns (__tl_make-array String 1)]
    (set! (array-ref fns 0) "_tl_gep_addrof_tmp")
    (test.assert-true
      (o2-keeps-gep-folds? (& text) 1 0)
      "the folded plan is the one emitted")
    (let
      [got : i64 (run-ir-o2-linux "addrof_tmp" (& text) (& stub) (& fns))]
      (test.assert-i64-eq
        got
        (if (cfg linux true false)
          21
          42)
        "AddrOf on folded BinOp temp preserves its stack slot definition"))))

;; What lies between the first `from` in `text` and the next `to`, or "".
(define (text-between [text : (& str)] [from : (& str)] [to : (& str)]) : String
  (let
    [start : i64 -1]
    (for [p (iterator.range 0 (string.string-length text))]
      (cond
        [(and (< start 0) (string.is-string-prefix-at text from p))
          (set! start (+ p (string.string-length from)))]
        [(and (>= start 0) (>= p start) (string.is-string-prefix-at text to p))
          (return (string.substring text start (- p start)))]
        [else unit]))
    ""))

(test
  mir-win64-copy-bytes-preserves-live-xmm-homes
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [src
      "(defstruct Words24 (:repr c) (a i64) (b i64) (c i64))
(defstruct Words40 (:repr c) (head Words24) (d f64) (e f64))
(defstruct Bytes3 (:repr c) (a u8) (b u8) (c u8))
(defstruct Bytes9 (:repr c) (a Bytes3) (b Bytes3) (c Bytes3))
(defstruct Bytes27 (:repr c) (a Bytes9) (b Bytes9) (c Bytes9))
(unsafe (extern (f3-w24 [a : f64] [b : f64] [c : f64] [t : Words24]) : i64 (:symbol \"tl_cabi_stack_f3_w24\")))
(unsafe (extern (f4-b27 [a : f32] [b : f64] [c : f32] [d : f64] [t : Bytes27]) : i64 (:symbol \"tl_cabi_stack_f4_b27\")))
(unsafe (extern (full [a : f64] [b : f64] [c : f64] [d : f64] [e : f64] [f : f64] [g : f64] [h : f64] [i : i64] [t : Words24] [u : Words40]) : i64 (:symbol \"tl_cabi_stack_full\")))
(unsafe (extern (two [a : f64] [b : f64] [t : Words40]) : i64 (:symbol \"tl_cabi_stack_two\")))
(define (call-two [a : f64] [b : f64] [t : Words40]) (:cold) : i64
  (unsafe (two b a t)))
(define (call-f3 [a : f64] [b : f64] [c : f64] [t : Words24]) (:cold) : i64
  (unsafe (f3-w24 a b c t)))
(define (call-f4 [a : f32] [b : f64] [c : f32] [d : f64] [t : Bytes27]) (:cold) : i64
  (unsafe (f4-b27 a b c d t)))
(define (call-full [a : f64] [b : f64] [c : f64] [d : f64] [e : f64] [f : f64] [g : f64] [h : f64] [i : i64] [t : Words24] [u : Words40]) (:cold) : i64
  (unsafe (full a b c d e f g h i t u)))
(define (copy40-extra [u : Words40]) (:cold) : i64
  (let
    [u2 : Words40 u]
    (let [t (Words24 1 2 3)] (unsafe (full 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 9 t u2)))))
(define (main) : i64
  (let
    [w24 : Words24 (Words24 10 11 12)]
    [w40 : Words40 (Words40 w24 23.0 24.0)]
    [b3 : Bytes3 (Bytes3 (cast 1 : u8) (cast 2 : u8) (cast 3 : u8))]
    [b9 : Bytes9 (Bytes9 b3 b3 b3)]
    [b27 : Bytes27 (Bytes27 b9 b9 b9)]
    (+ (+ (call-two 1.0 2.0 w40) (call-f3 1.0 2.0 3.0 w24) (call-f4 (cast 1.0 : f32) 2.0 (cast 3.0 : f32) 4.0 b27))
       (+ (call-full 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 9 w24 w40)
          (copy40-extra w40)))))"]
    [u (src-unit (& src) (be_state.CompilerBackendTarget.Windows) 2)]
    [assembled (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
    [printed (mir_print.mir-object-unit-print-asm (& u))]
    [names (array "%xmm2" "%xmm3" "%xmm4" "%xmm5")]
    [seen : i64 0]
    (for [fi (iterator.range 0 u.fn-units.len)]
      (let
        [fu (& (array-ref u.fn-units.slots fi))]
        [sym (& fu.symbol)]
        [lo : i64 fu.instr-start]
        [hi : i64 (+ fu.instr-start fu.instr-len)]
        [full? : bool (string.contains sym "_call_full")]
        [two? : bool (string.contains sym "_call_two")]
        [loads : i64 0]
        [thunks : i64 0]
        [read : i64 0]
        (unless
          (or
            full?
            two?
            (string.contains sym "_call_f3")
            (string.contains sym "_call_f4"))
          (continue))
        (+= seen 1)
        ;; Backwards: the XMM registers that later argument moves read.
        (for [back (iterator.range 0 (- hi lo))]
          (let
            [ins : mir_obj.MirInstr
              (array-ref u.fn-instrs.slots (- (- hi 1) back))]
            [op : i64 (cast ins.op : i64)]
            [cc : i64 (cast ins.cc : i64)]
            [d : i64 (cast ins.dst : i64)]
            (cond
              [(and (= op mir_obj.mir-op-fp) (= cc mir_obj.mir-fp-mov))
                (set!
                  read
                  (bit-or
                    (bit-and read (bit-not (shl 1 d)))
                    (shl 1 (cast ins.src1 : i64))))]
              [(and
                  (= op mir_obj.mir-op-fp)
                  (= cc mir_obj.mir-fp-store)
                  (!= read 0))
                (set! read (bit-or read (shl 1 (cast ins.src2 : i64))))]
              ;; Off %rsp are the registers saved for the caller.
              [(and
                (= op mir_obj.mir-op-load-xmm)
                (!= (cast ins.src1 : i64) mir_leaf.r-rsp))
                (+= loads 1)
                (test.assert-true
                  (and (!= read 0) (= (bit-and read (shl 1 d)) 0) (< d 6))
                  "an inline copy writes no float argument and no callee-saved register")]
              [(and
                (= op mir_obj.mir-op-call-sym)
                (string.is-string-prefix-at
                  (& (array-ref u.fn-syms.slots ins.imm))
                  "tl_copy_chunks_"
                  0))
                (+= thunks 1)
                (let
                  [hdr
                    (str_cat.str-cat
                      (& (array-ref u.fn-syms.slots ins.imm))
                      ":\n")]
                  [body (text-between (& printed) (& hdr) "    ret\n")]
                  (test.assert-true
                    (> (string.string-length (& body)) 0)
                    "the copy thunk body is emitted")
                  (for [x (iterator.range 0 4)]
                    (when
                      (!= (bit-and read (shl 4 x)) 0)
                      (test.assert-true
                        (not (string.contains (& body) (array-ref names x)))
                        "a copy thunk writes no float argument"))))]
              [else unit])))
        (test.assert-true
          (if two?
            (> thunks 0)
            (> loads 0))
          "the struct is copied inline or by a thunk")))
    (test.assert-i64-eq seen 4 "every caller is lowered")
    (match (mir_print.mir-object-unit-verify-print-parity
      (& u)
      false
      (& assembled.bytes))
      [(Ok _) unit]
      [(Err msg) (io.panic msg)]))
  ;; When all four volatile allocatable XMM homes (%xmm2..%xmm5) are live
  ;; across a CopyBytes on Win64, inline copy falls back to reserved %xmm0
  ;; (never touching callee-saved %xmm6..%xmm15) and declines %xmm2-5 thunks.
  (let
    [ir-text
      "extern @g symbol \"g\" : (-> i64) abi c
function @copy_all4_xmm(dst=%0:(Ptr i64), src=%1:(Ptr i64), a=%2:f64, b=%3:f64, c=%4:f64, d=%5:f64) -> f64 vars 20 {
entry:
  %6 = add %2, %3 : f64
  %7 = sub %4, %5 : f64
  %8 = mul %2, %4 : f64
  %9 = add %3, %5 : f64
  copy_bytes %0, %1, 64
  copy_bytes %0, %1, 24
  %10 = add %6, %7 : f64
  %11 = add %8, %9 : f64
  %12 = add %10, %11 : f64
  %13 = eq %0, %1 : bool
  branch %13, slow, done
slow:
  %14 = call g() : i64
  jump done
done:
  return %12
}
function @copy_all4_site2(dst=%0:(Ptr i64), src=%1:(Ptr i64)) -> i64 vars 6 {
entry:
  %2 = call g() : i64
  copy_bytes %0, %1, 64
  return %2
}"]
    [u (ir-unit (& ir-text) (be_state.CompilerBackendTarget.Windows) 2 true)]
    [fu (& (array-ref u.fn-units.slots 0))]
    [lo : i64 fu.instr-start]
    [hi : i64 (+ fu.instr-start fu.instr-len)]
    [loads : i64 0]
    (for [k (iterator.range lo hi)]
      (let
        [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots k)]
        [op : i64 (cast ins.op : i64)]
        (when
          (and (= op mir_obj.mir-op-load-xmm) (!= (cast ins.src1 : i64) 4))
          (+= loads 1)
          (test.assert-i64-eq
            (cast ins.dst : i64)
            0
            "Win64 CopyBytes with %xmm2..%xmm5 live falls back to volatile %xmm0"))
        (when
          (= op mir_obj.mir-op-call-sym)
          (test.assert-true
            (not
              (string.is-string-prefix-at
                (& (array-ref u.fn-syms.slots ins.imm))
                "tl_copy_chunks_"
                0))
            "Win64 CopyBytes with %xmm2..%xmm5 live declines %xmm2-5 copy thunk"))))
    (test.assert-true
      (>= loads 5)
      "Win64 copy_all4_xmm emits inline 16-byte movups for 64B + 24B copies")))

;; C392 residual: a fused shl/add rejected by the busy window when the shift
;; fixes %rcx must retry narrowed to the shift alone instead of falling back.
(test
  mir-lower-scratch-guard-busy-rejection-retry
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [src
      "(define (scratch_guard_fixture [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64] [h : i64] [i : i64] [j : i64]) (:export-symbol \"tl_scratch_guard_fixture\") : i64
  (let [x : i64 (+ a 1073741824)]
    (let [t : i64 (shl x 2)]
      (let [u : i64 (+ t 4)]
        (let [q : i64 (/ b 3)]
          (let [s : i64 (+ (+ a b) (+ (+ c d) (+ (+ e f) (+ g h))))]
            (let [r : i64 (+ s (+ i j))]
              (+ (+ q u) (+ (+ x r) 7)))))))))
(define (main) : i64
  (bit-and (scratch_guard_fixture 1 2 3 4 5 6 7 8 9 10) 127))"]
    (for [k (iterator.range 0 2)]
      (let
        [u
          (src-unit
            (& src)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            2)]
        (test.assert-true
          (>= (unit-fn-frame (& u) "scratch_guard_fixture") 0)
          "scratch-guard fusion rejection retries without fusion at -O2")
        (test.assert-i64-eq
          u.fn-fallbacks.len
          0
          "scratch-guard fixture lowers via MIR at -O2 on Linux and Windows")))
    (assert-exit-code (& src) "71|")))

;; C392 residual: a dead Move to a Unit destination is a no-op, allowed by
;; precheck, skipped by the scan, and emitted as nothing by lowering.
(test
  mir-mov-unit-destination-noop
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @unit_mov_fixture(a=%0:i64) -> i64 vars 3 {
entry:
  %1 = mov unit : unit
  %2 = add %0, 1 : i64
  return %2
}"]
    (for [k (iterator.range 0 2)]
      (for [lvl (iterator.range 1 3)]
        (let
          [u
            (ir-unit
              (& text)
              (if (= k 0)
                (be_state.CompilerBackendTarget.Linux)
                (be_state.CompilerBackendTarget.Windows))
              lvl
              true)]
          (test.assert-true
            (>= (unit-fn-frame (& u) "unit_mov_fixture") 0)
            "unit Mov lowers via MIR as a no-op at -O1 and -O2")
          (test.assert-i64-eq
            u.fn-fallbacks.len
            0
            "unit Mov records no fallback"))))
    (let
      [stub
        ".text
.globl _tl_start
_tl_start:
    movq $41, %rdi
    call _tl_unit_mov_fixture
    movq %rax, %rdi
    movl $60, %eax
    syscall
"]
      [fns (__tl_make-array String 1)]
      (set! (array-ref fns 0) "_tl_unit_mov_fixture")
      (test.assert-i64-eq
        (run-ir-o2-linux "unit_mov" (& text) (& stub) (& fns))
        42
        "unit Mov fixture executes as MIR with the same result"))))

;; C392 residual: a Cast whose source is a function descriptor loads its
;; symbol address rather than falling back at precheck.
(test
  mir-cast-function-descriptor-source-lowers
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [src
      "(define (cast_target_a [x : i64]) : i64 (+ x 1))
(define (cast_target_b [x : i64]) : i64 (- x 1))
(define (cast_fn_fixture) (:export-symbol \"tl_cast_fn_fixture\") : i64
  (if (unsafe (!= (cast cast_target_a : u64) (cast cast_target_b : u64))) 42 1))
(define (main) : i64 (cast_fn_fixture))"]
    (for [k (iterator.range 0 2)]
      (let
        [u
          (src-unit
            (& src)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            2)]
        (test.assert-true
          (>= (unit-fn-frame (& u) "cast_fn_fixture") 0)
          "Cast of a function descriptor lowers via MIR at -O2")
        (test.assert-i64-eq
          u.fn-fallbacks.len
          0
          "function-descriptor Cast records no fallback")))
    (assert-exit-code (& src) "42|")))

;; C392: non-crypto functions under `ctx.fsec?` (ELF --no-entry / library-object
;; and Windows open COFF) lower located bounds/div/shift/panic aborts (via
;; `tl_abort_thunk.{o,d,s,p}.at`) and dense switches through typed MIR with
;; zero new MIR opcodes (`mir-op-count == 63`). A call may name its entry's
;; setup thunk (`tl_abort_thunk.o.at.<body>`, mir_shrink.outline-abort-thunks!).
(test
  mir-fsec-located-abort-and-switch-elf-and-coff
  (test.assert-i64-eq
    mir_obj.mir-op-count
    63
    "fsec MIR generalization adds zero MIR opcodes")
  (let
    [src
      "(import stdlib.io as io)
(defenum Op (A) (B) (C) (D) (E))
(define (fsec-bounds [xs : (& (Array i64 4))] [i : i64]) (:cold) : i64
  (array-ref xs i))
(define (fsec-div [a : i64] [b : i64]) (:cold) : i64
  (/ a b))
(define (fsec-shift [a : i64] [k : i64]) (:cold) : i64
  (shl a k))
(define (fsec-panic [x : i64]) (:cold) : i64
  (if (= x 0)
    (io.panic \"fsec boom\")
    (+ x 7)))
(define (fsec-switch [op : Op] [x : i64]) (:cold) : i64
  (match op
    [(A) (+ x 1)]
    [(B) (+ x 3)]
    [(C) (* x 5)]
    [(D) (- x 7)]
    [(E) (+ x 11)]))
(define (main) : i64
  (let [xs : (Array i64 4) (array 10 20 30 40)]
    (+ (+ (fsec-bounds (& xs) 2) (fsec-div 40 5))
       (+ (fsec-shift 3 2) (+ (fsec-panic 1) (fsec-switch (C) 4))))))
"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [win? (be_state.compiler-backend-target-coff? target)]
        (for [lvl (iterator.range 1 3)]
          (match (test_support.compiler-backend-lower-source-for-target
            (string.copy (& src))
            target)
            [(Ok prog spans owner)
              (match (opt.optimize-program-with-spans-and-level
                (& prog)
                spans
                lvl)
                [(Program opt-prog opt-spans)
                  (let
                    [st
                      (be_state.compiler-backend-state-new
                        (ci.intern-compat-state-capture-active))]
                    (be_state.compiler-backend-state-set-opt-level! st lvl)
                    (be_state.compiler-backend-state-set-closed-link! st false)
                    (unless
                      win?
                      (be_state.compiler-backend-state-set-library-object!
                        st
                        true))
                    (let
                      [u
                        (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                          st
                          (ast.ast-node-pool-reader-context-current)
                          opt-prog
                          target
                          (be_state.CompilerBackendMode.Scalar)
                          opt-spans
                          false
                          false
                          (profile_state.compiler-profile-state-new))
                          [(Ok u) u]
                          [(Err d) (io.panic (deref d).message)])]
                      [obj
                        (unwrap-object
                          (mir_obj.mir-object-unit-assemble (& u) false))]
                      [printed (mir_print.mir-object-unit-print-asm (& u))]
                      [seen-o false]
                      [seen-d false]
                      [seen-s false]
                      [seen-p false]
                      (lower.compiler-lower-arena-state-release!
                        (lower.compiler-lower-state-arenas owner))
                      (test.assert-true
                        (>= (unit-fn-frame (& u) "fsec_bounds") 0)
                        "fsec_bounds lowers through MIR")
                      (test.assert-true
                        (>= (unit-fn-frame (& u) "fsec_div") 0)
                        "fsec_div lowers through MIR")
                      (test.assert-true
                        (>= (unit-fn-frame (& u) "fsec_shift") 0)
                        "fsec_shift lowers through MIR")
                      (test.assert-true
                        (>= (unit-fn-frame (& u) "fsec_panic") 0)
                        "fsec_panic lowers through MIR")
                      (test.assert-true
                        (>= (unit-fn-frame (& u) "fsec_switch") 0)
                        "fsec_switch lowers through MIR")
                      (for [fi (iterator.range 0 u.fn-units.len)]
                        (let
                          [fu (& (array-ref u.fn-units.slots fi))]
                          (for [k
                            (iterator.range
                              fu.instr-start
                              (+ fu.instr-start fu.instr-len))]
                            (let
                              [ins (array-ref u.fn-instrs.slots k)]
                              (when
                                (and
                                  (=
                                    (cast ins.op : i64)
                                    mir_obj.mir-op-call-sym)
                                  (= (cast ins.flags : i64) 1))
                                (let
                                  [csym (& (array-ref u.fn-syms.slots ins.imm))]
                                  (when
                                    (string.is-string-prefix-at
                                      csym
                                      "tl_abort_thunk.o.at"
                                      0)
                                    (set! seen-o true))
                                  (when
                                    (string.is-string-prefix-at
                                      csym
                                      "tl_abort_thunk.d.at"
                                      0)
                                    (set! seen-d true))
                                  (when
                                    (string.is-string-prefix-at
                                      csym
                                      "tl_abort_thunk.s.at"
                                      0)
                                    (set! seen-s true))
                                  (when
                                    (string.is-string-prefix-at
                                      csym
                                      "tl_abort_thunk.p.at"
                                      0)
                                    (set! seen-p true))))))))
                      (test.assert-true
                        (and seen-o seen-d seen-s seen-p)
                        "fsec MIR located aborts emit tl_abort_thunk.{o,d,s,p}.at")
                      (test.assert-true
                        (string.contains (& printed) ".tl_abort_row")
                        "fsec MIR print emits .tl_abort_row entries")
                      (test.assert-true
                        (string.contains (& printed) "tl_abort_thunk.")
                        "fsec MIR print emits abort jump thunks")
                      (match (mir_print.mir-object-unit-verify-print-parity
                        (& u)
                        false
                        (& obj.bytes))
                        [(Ok _) unit]
                        [(Err msg) (io.panic msg)])
                      (let
                        [raw
                          (buf.to-array
                            (buf.from-string (string.copy (& obj.bytes))))]
                        (if win?
                          (match (coff.read (& raw) (& (coff.default-limits)))
                            [(Object parsed)
                              (let
                                [has-tlas false]
                                [has-pdata false]
                                (for [si (iterator.range 0 parsed.sections.len)]
                                  (let
                                    [sn
                                      (&
                                        (array-ref parsed.sections.slots si).name)]
                                    (when
                                      (string.eq sn ".rdata$TLAS")
                                      (set! has-tlas true))
                                    (when
                                      (string.eq sn ".pdata")
                                      (set! has-pdata true))))
                                (test.assert-true
                                  (and has-tlas has-pdata)
                                  "COFF fsec MIR emits associative .rdata$TLAS and .pdata"))]
                            [_ (io.panic "invalid fsec COFF")])
                          (let
                            [req
                              (elf_reader.ElfReadRequest
                                (elf_reader.ElfIdentity 1 2)
                                (elf_reader.default-limits))]
                            (match (elf_reader.read-object (& raw) (& req))
                              [(ReadObject parsed)
                                (let
                                  [has-sites false]
                                  (for [si
                                    (iterator.range
                                      0
                                      (array-length parsed.sections))]
                                    (let
                                      [ns (array-ref parsed.sections si).name]
                                      (when
                                        (string.eq
                                          (&
                                            (string.substring
                                              (& obj.bytes)
                                              ns.offset
                                              ns.size))
                                          "tl_abort_sites")
                                        (set! has-sites true))))
                                  (test.assert-true
                                    has-sites
                                    "ELF fsec MIR emits tl_abort_sites link-order rows"))]
                              [_ (io.panic "invalid fsec ELF")]))))))])]
            [(Err d) (io.panic (deref d).message)]))))))

;; C392: SysV >16B private-memory transport parameters (`__tl_internal_abi_mem_s*`)
;; lower through typed MIR on both caller and callee sides (24B tuple, 32B/48B/64B
;; arrays, non-4-multiple 19B array, mixed GP/FP/stack args, nested calls, live
;; XMM homes across calls, tail-position guard, and spilled-home entry `leaq`).
(test
  mir-sysv-private-memory-transport-params
  (let
    [src
      "(define g-seed : i64 3)

(define (sum-tup24 [k : (Tuple i64 i64 i64)]) (:cold) : i64
  (+ (tuple-ref k 0) (+ (* (tuple-ref k 1) 2) (* (tuple-ref k 2) 3))))

(define (sum-arr32 [a : (Array u8 32)]) (:cold) : i64
  (+ (cast (array-ref a 0) : i64)
     (+ (cast (array-ref a 15) : i64)
        (+ (cast (array-ref a 16) : i64) (cast (array-ref a 31) : i64)))))

(define (sum-arr19 [a : (Array u8 19)]) (:cold) : i64
  (+ (cast (array-ref a 0) : i64)
     (+ (cast (array-ref a 16) : i64)
        (+ (cast (array-ref a 17) : i64) (cast (array-ref a 18) : i64)))))

(define (mix-banks
  [a0 : i64]
  [a1 : i64]
  [m1 : (Tuple i64 i64 i64)]
  [a2 : i64]
  [f0 : f64]
  [a3 : i64]
  [m2 : (Array i64 6)]
  [a4 : i64]
  [a5 : i64]
  [a6 : i64]
  [f1 : f64]) (:cold) : i64
  (+ (+ (+ a0 a1) (+ a2 a3))
     (+ (+ a4 (+ a5 a6))
        (+ (+ (cast (+ f0 f1) : i64) (sum-tup24 m1))
           (+ (array-ref m2 0) (array-ref m2 5))))))

(define (sum-arr64 [w : (Array u64 8)] [k : i64]) (:cold) : i64
  (+ (cast (array-ref w 0) : i64)
     (+ (cast (array-ref w 7) : i64) k)))

(define (tail-forward [w : (Array u64 8)] [k : i64]) (:cold) : i64
  (sum-arr64 w (+ k 5)))

(define (call-with-live-fp [x : f64] [y : f64]) (:cold) : i64
  (let
    [z1 : f64 (+ x y)]
    [z2 : f64 (* x 2.0)]
    [xi : i64 (cast x : i64)]
    [t : (Tuple i64 i64 i64) (tuple xi 5 7)]
    [a19 : (Array u8 19)
      (array
        (cast 1 : u8) (cast 0 : u8) (cast 0 : u8) (cast 0 : u8)
        (cast 0 : u8) (cast 0 : u8) (cast 0 : u8) (cast 0 : u8)
        (cast 0 : u8) (cast 0 : u8) (cast 0 : u8) (cast 0 : u8)
        (cast 0 : u8) (cast 0 : u8) (cast 0 : u8) (cast 0 : u8)
        (cast 2 : u8) (cast 4 : u8) (cast 8 : u8))]
    [a32 : (Array u8 32) (make-array u8 32)]
    [a48 : (Array i64 6) (array 10 20 30 40 50 60)]
    [a64 : (Array u64 8)
      (array
        (cast 2 : u64) (cast 0 : u64) (cast 0 : u64) (cast 0 : u64)
        (cast 0 : u64) (cast 0 : u64) (cast 0 : u64) (cast 9 : u64))]
    (set! (array-ref a19 0) (cast (- xi 2) : u8))
    (set! (array-ref a32 0) (cast xi : u8))
    (set! (array-ref a32 15) (cast 4 : u8))
    (set! (array-ref a32 16) (cast 5 : u8))
    (set! (array-ref a32 31) (cast 6 : u8))
    (+ (+ (sum-tup24 t) (sum-arr19 a19))
       (+ (+ (sum-arr32 a32) (tail-forward a64 1))
          (+ (mix-banks 1 2 t 3 z1 4 a48 5 6 7 z2)
             (cast (+ z1 z2) : i64))))))

(define (main) : i64
  (% (+ (call-with-live-fp 3.0 4.0) (call-with-live-fp 2.0 3.0)) 127))
"]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (for [lvl (iterator.range 1 3)]
        (let
          [u (src-unit (& src) target lvl)]
          [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
          (test.assert-i64-eq
            u.fn-fallbacks.len
            0
            "private-memory transport program has zero MIR fallbacks")
          (test.assert-true
            (>= (unit-fn-frame (& u) "sum_tup24") 0)
            "sum_tup24 lowers through MIR")
          (unless
            (be_state.compiler-backend-target-coff? target)
            (test.assert-true
              (>= (unit-fn-frame (& u) "sum_arr32") 0)
              "sum_arr32 lowers through MIR")
            (test.assert-true
              (>= (unit-fn-frame (& u) "sum_arr19") 0)
              "sum_arr19 lowers through MIR"))
          (test.assert-true
            (>= (unit-fn-frame (& u) "mix_banks") 0)
            "mix_banks lowers through MIR")
          (test.assert-true
            (>= (unit-fn-frame (& u) "tail_forward") 0)
            "tail_forward lowers through MIR")
          (test.assert-true
            (>= (unit-fn-frame (& u) "main") 0)
            "main lowers through MIR")
          ;; On Linux SysV, tail_forward passes a 64B private-memory arg and
          ;; must not emit a direct `jmp` tail transfer.
          (unless
            (be_state.compiler-backend-target-coff? target)
            (for [fi (iterator.range 0 u.fn-units.len)]
              (let
                [fu (& (array-ref u.fn-units.slots fi))]
                (when
                  (string.contains (& fu.symbol) "tail_forward")
                  (for [k
                    (iterator.range
                      fu.instr-start
                      (+ fu.instr-start fu.instr-len))]
                    (let
                      [ins (array-ref u.fn-instrs.slots k)]
                      (test.assert-true
                        (!= (cast ins.op : i64) mir_obj.mir-op-jmp-sym)
                        "private-memory tail call must not emit direct jmp-sym")))))))
          (match (mir_print.mir-object-unit-verify-print-parity
            (& u)
            false
            (& obj.bytes))
            [(Ok _) unit]
            [(Err msg) (io.panic msg)]))))
    ;; The exit code on Linux.
    (assert-exit-code (& src) "91|"))
  ;; Direct unit test of `emit-entry-moves-emerg!` for SysV private-memory
  ;; params: GP home (`leaq`), spilled home with free scratch, and spilled home
  ;; requiring `emerg-off` when all caller GP regs are busy.
  (let
    [pslots : (__tl_dyn-array ir.CompilerIrParam)
      (__tl_make-array ir.CompilerIrParam 2)]
    [refs : (__tl_dyn-array bool) (__tl_make-array bool 2)]
    [regs-gp : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    [regs-spill : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    [slots : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    [regs1 : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    [tys : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    [ppos : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    (set!
      (array-ref pslots 0)
      (ir.CompilerIrParam.Param "" (ast.AstType.I64) 0))
    (set!
      (array-ref pslots 1)
      (ir.CompilerIrParam.Param "" (ast.AstType.I64) 1))
    (set! (array-ref refs 0) true)
    (set! (array-ref refs 1) true)
    (set! (array-ref regs-gp 0) 3)
    (set! (array-ref regs-gp 1) 6)
    (set! (array-ref regs-spill 0) mir_leaf.reg-spill)
    (set! (array-ref regs-spill 1) 6)
    (set! (array-ref slots 0) 24)
    (set! (array-ref slots 1) 0)
    (set! (array-ref regs1 0) -1)
    (set! (array-ref regs1 1) -1)
    (set! (array-ref tys 0) 8)
    (set! (array-ref tys 1) 24)
    ;; Param 0: private-memory at stack slot 2 (`pos-mem-code 2 = -4`);
    ;; Param 1: GP arg 0 (`%rdi`, code 0).
    (set! (array-ref ppos 0) (mir_leaf.pos-mem-code 2))
    (set! (array-ref ppos 1) (mir_leaf.pos-mem-code 2))
    (set! (array-ref ppos 2) 0)
    (set! (array-ref ppos 3) 0)
    (let
      [pseq (ir.CompilerIrParamSeq pslots 2)]
      [b1 : mir_obj.MirFnBuilder (mir_obj.mir-fn-builder-new)]
      [b2 : mir_obj.MirFnBuilder (mir_obj.mir-fn-builder-new)]
      [b3 : mir_obj.MirFnBuilder (mir_obj.mir-fn-builder-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b1))
      (test.assert-true
        (mir_leaf.emit-entry-moves-emerg!
          (&mut b1)
          (abi.CompilerRegTargetAbi.Linux)
          (& pseq)
          (& refs)
          (& regs-gp)
          (& slots)
          (& regs1)
          (& tys)
          (& ppos)
          32
          (bit-or (shl 1 3) (shl 1 6))
          mir_leaf.no-slot
          false)
        "GP-homed private-memory param emits leaq into home")
      (let
        [saw-lea false]
        (for [i (iterator.range 0 b1.instrs.len)]
          (let
            [ins (array-ref b1.instrs.slots i)]
            (when
              (and
                (= (cast ins.op : i64) mir_obj.mir-op-lea-idx)
                (= (cast ins.dst : i64) 3)
                (= (cast ins.src1 : i64) 4)
                (= ins.imm 48))
              (set! saw-lea true))))
        (test.assert-true
          saw-lea
          "GP-homed private-memory param emits leaq 48(%rsp), %rbx"))
      (mir_obj.mir-fn-builder-begin-block! (&mut b2))
      (test.assert-true
        (not
          (mir_leaf.emit-entry-moves-emerg!
            (&mut b2)
            (abi.CompilerRegTargetAbi.Linux)
            (& pseq)
            (& refs)
            (& regs-spill)
            (& slots)
            (& regs1)
            (& tys)
            (& ppos)
            32
            mir_leaf.caller-gp-mask
            mir_leaf.no-slot
            false))
        "spilled private-memory param without free GP or emerg-off requests retry")
      (mir_obj.mir-fn-builder-begin-block! (&mut b3))
      (test.assert-true
        (mir_leaf.emit-entry-moves-emerg!
          (&mut b3)
          (abi.CompilerRegTargetAbi.Linux)
          (& pseq)
          (& refs)
          (& regs-spill)
          (& slots)
          (& regs1)
          (& tys)
          (& ppos)
          32
          mir_leaf.caller-gp-mask
          64
          false)
        "spilled private-memory param with emerg-off succeeds via save/lea/store/restore"))))

;; C392 residual follow-up: a Unit Mov whose destination is subsequently used
;; (returned as unit) must still lower as a no-op at -O1 and execute safely.
(test
  mir-mov-unit-destination-used-at-o1
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @unit_mov_used() -> unit vars 1 {
entry:
  %0 = mov unit : unit
  return %0
}
function @test_unit_mov_used() -> i64 vars 3 {
entry:
  %0 = call unit_mov_used() : unit
  %1 = add 41, 1 : i64
  return %1
}"]
    (for [k (iterator.range 0 2)]
      (let
        [u
          (ir-unit
            (& text)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            1
            true)]
        (test.assert-true
          (>= (unit-fn-frame (& u) "unit_mov_used") 0)
          "used Unit Mov lowers via MIR at -O1")
        (test.assert-i64-eq
          u.fn-fallbacks.len
          0
          "used Unit Mov records no fallback at -O1")))
    (let
      [stub
        ".text
.globl _tl_start
_tl_start:
    call _tl_test_unit_mov_used
    movq %rax, %rdi
    movl $60, %eax
    syscall
"]
      [fns (__tl_make-array String 2)]
      (set! (array-ref fns 0) "_tl_unit_mov_used")
      (set! (array-ref fns 1) "_tl_test_unit_mov_used")
      (test.assert-i64-eq
        (run-ir-o1-linux "unit_mov_used" (& text) (& stub) (& fns))
        42
        "used Unit Mov fixture executes safely as MIR at -O1"))))

;; C392: SSE2 SPMD kernels (i64x2 splat/load/store/add/sub/mul/reduce-sum and
;; f32x4 splat/add/sub/mul) lower through typed MIR at -O2, with 128-bit XMM
;; homes from the SIMD plan and no new MIR opcode, and run like the scalar
;; loops they replace.
(define (spmd-vector-program-source) : String
  "(define (stub-exit [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (stub-exit code))
(unsafe
  (define (stub-oob-at [site : (Ptr i64)] [i : i64] [n : i64])
    (:export-symbol \"tl_oob_abort_at\") : never
    (stub-exit 99)))
(define (stub-oob) (:export-symbol \"tl_oob_abort\") : never
  (stub-exit 98))
(define (vk-i64 [a : (& (Slice i64))] [b : (& (Slice i64))] [out : (&mut (Slice i64))] [r : i64]) : unit
  (foreach ([i : i64 0 37])
    (set! (array-ref out i) (+ (* (array-ref a i) (array-ref b i)) (- (array-ref a i) r)))))
(define (vk-sum [a : (& (Slice i64))] [r : i64]) : i64
  (spmd-reduce sum ([i : i64 0 37]) 0 (+ (array-ref a i) r)))
(define (vk-f32 [a : (& (Slice f32))] [out : (&mut (Slice f32))] [k : f32]) : unit
  (let [w : f32 (ann 0.5 : f32)]
    (foreach ([i : i64 0 37])
      (set! (array-ref out i) (+ (* w (array-ref a i)) (- (array-ref a i) (* (array-ref a i) k)))))))
(define (main) : i64
  (let [a : (Array i64 40) (make-array i64 40)]
       [b : (Array i64 40) (make-array i64 40)]
       [o : (Array i64 40) (make-array i64 40)]
       [fa : (Array f32 40) (make-array f32 40)]
       [fo : (Array f32 40) (make-array f32 40)]
       [bad : i64 0]
       [i : i64 0]
    (while (< i 40)
      (set! (array-ref a i) (- (* i 3000000017) 77))
      (set! (array-ref b i) (+ (* i i) 0x100000007))
      (set! (array-ref fa i) (* (cast (+ i 1) : f32) (ann 0.75 : f32)))
      (set! i (+ i 1)))
    (vk-i64 (& a) (& b) (&mut o) 5)
    (vk-f32 (& fa) (&mut fo) (ann 1.25 : f32))
    (set! i 0)
    (while (< i 37)
      (let [x : i64 (array-ref a i)] [y : i64 (array-ref b i)] [fx : f32 (array-ref fa i)]
        (when (!= (array-ref o i) (+ (* x y) (- x 5))) (set! bad (+ bad 1)))
        (when (!= (array-ref fo i) (+ (* (ann 0.5 : f32) fx) (- fx (* fx (ann 1.25 : f32)))))
          (set! bad (+ bad 2))))
      (set! i (+ i 1)))
    (let [s : i64 (vk-sum (& a) 3)] [t : i64 0]
      (set! i 0)
      (while (< i 37) (set! t (+ t (+ (array-ref a i) 3))) (set! i (+ i 1)))
      (when (!= s t) (set! bad (+ bad 4))))
    (if (= bad 0) 42 (bit-and bad 127))))
")

(define (spmd-vector-unit
  [src : (& str)]
  [target : be_state.CompilerBackendTarget]) : mir_obj.MirObjectUnit
  (spmd-vector-unit-mode src target (be_state.CompilerBackendMode.Sse2)))

(define (spmd-vector-unit-mode
  [src : (& str)]
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]) : mir_obj.MirObjectUnit
  (match (let
    [request : lower.CompilerLowerRequest
      (lower.compiler-lower-request
        (backend.compiler-backend-lower-mode-for-target
          target
          (be_state.clone-compiler-backend-mode (& mode))))]
    (set! request.executable true)
    (lower.lower-compiler-source-with-request
      "<source>"
      (string.copy src)
      (& request)))
    [(Ok prog spans owner)
      (match (opt.optimize-program-with-spans-and-level (& prog) spans 2)
        [(Program opt-prog opt-spans)
          (let
            [st
              (be_state.compiler-backend-state-new
                (ci.intern-compat-state-capture-active))]
            (be_state.compiler-backend-state-set-opt-level! st 2)
            (be_state.compiler-backend-state-set-closed-link! st true)
            (let
              [u
                (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                  st
                  (ast.ast-node-pool-reader-context-current)
                  opt-prog
                  target
                  mode
                  opt-spans
                  true
                  false
                  (profile_state.compiler-profile-state-new))
                  [(Ok u) u]
                  [(Err d) (io.panic (deref d).message)])]
              (lower.compiler-lower-arena-state-release!
                (lower.compiler-lower-state-arenas owner))
              u))])]
    [(Err d) (io.panic (deref d).message)]))

(test
  mir-sse2-spmd-vector-kernels-lower-and-run
  (test.assert-i64-eq
    mir_obj.mir-op-count
    63
    "SSE2 vectors add zero MIR opcodes")
  (let
    [src (spmd-vector-program-source)]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (spmd-vector-unit (& src) target)]
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-i64-eq
          u.fn-fallbacks.len
          0
          "SSE2 vector program has zero MIR fallbacks")
        (test.assert-true
          (>= (unit-fn-frame (& u) "vk_i64") 0)
          "vk_i64 lowers through MIR")
        (test.assert-true
          (>= (unit-fn-frame (& u) "vk_sum") 0)
          "vk_sum lowers through MIR")
        (test.assert-true
          (>= (unit-fn-frame (& u) "vk_f32") 0)
          "vk_f32 lowers through MIR")
        (for [m
          (array
            "movdqu"
            "punpcklqdq"
            "paddq"
            "psubq"
            "pmuludq"
            "psrlq $32"
            "psllq $32"
            "psrldq $8"
            "movups"
            "shufps $0"
            "mulps"
            "addps"
            "subps")]
          (test.assert-true
            (string.contains (& printed) m)
            (str_cat.str-cat "SSE2 vector MIR prints " m)))
        (match (mir_print.mir-object-unit-verify-print-parity
          (& u)
          false
          (& obj.bytes))
          [(Ok _) unit]
          [(Err msg) (io.panic msg)])
        (unless
          (be_state.compiler-backend-target-coff? target)
          (test.assert-true
            (string.eq (& (link-run-object (& obj.bytes))) (pick-run "42|"))
            "SSE2 vector kernels match their scalar loops"))))))

(define (pick-run [want : (& str)]) : String
  (if (cfg linux true false)
    (string.copy want)
    ""))

;; C392: SSE2 i64x2 masked kernels -- sign-bit plan compares (bits 0, 2 and
;; 33, both polarities) with select-add/sub factoring, a plain lane compare,
;; and a varying `while` with its mask test and the 37-lane trip's tail mask,
;; mask and, and predicated load/store -- lower through typed MIR at -O2 and run
;; like their scalar loops, leaving the elements past the trip untouched. The
;; other kernels run their odd tail in the scalar loop.
(define (spmd-mask-program-source) : String
  "(define (stub-exit [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (stub-exit code))
(unsafe
  (define (stub-oob-at [site : (Ptr i64)] [i : i64] [n : i64])
    (:export-symbol \"tl_oob_abort_at\") : never
    (stub-exit 99)))
(define (stub-oob) (:export-symbol \"tl_oob_abort\") : never
  (stub-exit 98))
(define (mk-odd [a : (& (Slice i64))] [out : (&mut (Slice i64))] [r : i64]) : unit
  (foreach ([i : i64 0 37])
    (set! (array-ref out i)
      (if (= (bit-and (array-ref a i) 1) 1) (+ (array-ref a i) r) (- (array-ref a i) r)))))
(define (mk-zero [a : (& (Slice i64))] [out : (&mut (Slice i64))] [r : i64]) : unit
  (foreach ([i : i64 0 37])
    (set! (array-ref out i)
      (if (= (bit-and (array-ref a i) 4) 0) (- (array-ref a i) r) (+ (array-ref a i) r)))))
(define (mk-hi [a : (& (Slice i64))] [out : (&mut (Slice i64))] [r : i64]) : unit
  (foreach ([i : i64 0 37])
    (set! (array-ref out i)
      (if (= (bit-and (array-ref a i) 0x200000000) 0x200000000) (array-ref a i) r))))
(define (mk-eq [a : (& (Slice i64))] [b : (& (Slice i64))] [out : (&mut (Slice i64))] [r : i64]) : unit
  (foreach ([i : i64 0 37])
    (set! (array-ref out i) (if (= (array-ref a i) (array-ref b i)) r (array-ref b i)))))
(define (mk-while [w : (&mut (Slice i64))] [out : (&mut (Slice i64))]) : unit
  (foreach ([i : i64 0 37])
    (if (> (array-ref w i) 0)
      (while (> (array-ref w i) 0)
        (set! (array-ref out i) (+ (array-ref out i) 2))
        (set! (array-ref w i) (+ (array-ref w i) -1)))
      (set! (array-ref out i) -1))))
(define (want [k : i64] [x : i64] [y : i64]) : i64
  (if (= k 0) (if (= (bit-and x 1) 1) (+ x 5) (- x 5))
    (if (= k 1) (if (= (bit-and x 4) 0) (- x 5) (+ x 5))
      (if (= k 2) (if (= (bit-and x 0x200000000) 0x200000000) x 5)
        (if (= x y) 5 y)))))
(define (main) : i64
  (let [a : (Array i64 40) (make-array i64 40)]
       [b : (Array i64 40) (make-array i64 40)]
       [o : (Array i64 40) (make-array i64 40)]
       [w : (Array i64 40) (make-array i64 40)]
       [bad : i64 0]
       [i : i64 0]
       [k : i64 0]
    (while (< i 40)
      (set! (array-ref a i) (- (* i 3000000017) 77))
      (set! (array-ref b i)
        (if (= (% i 3) 0) (array-ref a i)
          (if (= (% i 3) 1) (+ (array-ref a i) 0x100000000) (+ (array-ref a i) 1))))
      (set! i (+ i 1)))
    (while (< k 4)
      (set! i 0)
      (while (< i 40) (set! (array-ref o i) -555) (set! i (+ i 1)))
      (if (= k 0) (mk-odd (& a) (&mut o) 5)
        (if (= k 1) (mk-zero (& a) (&mut o) 5)
          (if (= k 2) (mk-hi (& a) (&mut o) 5) (mk-eq (& a) (& b) (&mut o) 5))))
      (set! i 0)
      (while (< i 40)
        (if (!= (array-ref o i)
              (if (>= i 37) -555 (want k (array-ref a i) (array-ref b i))))
          (set! bad (bit-or bad (shl 1 k)))
          unit)
        (set! i (+ i 1)))
      (set! k (+ k 1)))
    (set! i 0)
    (while (< i 40)
      (set! (array-ref w i) (- (% i 5) 1))
      (set! (array-ref o i) -555)
      (set! i (+ i 1)))
    (mk-while (&mut w) (&mut o))
    (set! i 0)
    (while (< i 40)
      (if (!= (array-ref o i)
            (if (>= i 37) -555 (if (> (% i 5) 1) (+ -555 (* 2 (- (% i 5) 1))) -1)))
        (set! bad (bit-or bad 16))
        unit)
      (set! i (+ i 1)))
    (if (= bad 0) 42 bad)))
")

(test
  mir-sse2-spmd-mask-kernels-lower-and-run
  (let
    [src (spmd-mask-program-source)]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (spmd-vector-unit (& src) target)]
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-i64-eq
          u.fn-fallbacks.len
          0
          "SSE2 mask program has zero MIR fallbacks")
        (for [f (array "mk_odd" "mk_zero" "mk_hi" "mk_eq" "mk_while")]
          (test.assert-true
            (>= (unit-fn-frame (& u) f) 0)
            (str_cat.str-cat f " lowers through MIR")))
        (for [m
          (array
            "pshufd $160"
            "pshufd $245"
            "pslld $31"
            "pslld $29"
            "pslld $30"
            "psrad $31"
            "pcmpeqd"
            "pshufd $177"
            "pandn"
            "por"
            "pmovmskb"
            "cmova"
            ".L_tl_tail_mask_bytes")]
          (test.assert-true
            (string.contains (& printed) m)
            (str_cat.str-cat "SSE2 mask MIR prints " m)))
        (match (mir_print.mir-object-unit-verify-print-parity
          (& u)
          false
          (& obj.bytes))
          [(Ok _) unit]
          [(Err msg) (io.panic msg)])
        (unless
          (be_state.compiler-backend-target-coff? target)
          (test.assert-true
            (string.eq (& (link-run-object (& obj.bytes))) (pick-run "42|"))
            "SSE2 mask kernels match their scalar loops"))))))

;; A scalar loop and the helper it calls lower through typed MIR, with
;; stack-passed uniforms and a call as another call's argument.
(test
  mir-scalar-spmd-helper-calls-lower-and-run
  (for [target
    (array
      (be_state.CompilerBackendTarget.Linux)
      (be_state.CompilerBackendTarget.Windows))]
    (let
      [src
        "(define (stub-exit [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (stub-exit code))
(define (nine [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64] [h : i64] [v : i64]) (:cold) : i64
  (+ a (+ (* b 2) (+ (* c 3) (+ (* d 5) (+ (* e 7) (+ (* f 11) (+ (* g 13) (+ (* h 17) (* v 19))))))))))
(define (main) : i64
  (let [out : (Array i64 16) (make-array i64 16)] [s : i64 9]
    (foreach ([i : i64 0 16])
      (set! (array-ref out i) (nine s 2 3 4 5 6 7 8 (nine 1 2 3 4 5 6 7 s i))))
    (stub-exit (if (= (array-ref out 0) 7571) (if (= (array-ref out 8) 10459) 42 1) 1))))
"]
      [u
        (spmd-vector-unit-mode
          (& src)
          target
          (be_state.CompilerBackendMode.Scalar))]
      [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
      (test.assert-i64-eq
        u.fn-fallbacks.len
        0
        "a scalar loop and its helper have zero MIR fallbacks")
      (test.assert-true
        (>= (unit-fn-frame (& u) "nine") 0)
        "the helper stays out of line")
      (match (mir_print.mir-object-unit-verify-print-parity
        (& u)
        false
        (& obj.bytes))
        [(Ok _) unit]
        [(Err msg) (io.panic msg)])
      (unless
        (be_state.compiler-backend-target-coff? target)
        (test.assert-true
          (string.eq (& (link-run-object (& obj.bytes))) (pick-run "42|"))
          "a scalar loop passes its helper every argument")))))

;; C392: a Win64 SSE2 kernel homing vectors in callee-saved XMM6..13 saves each
;; at `xmm-save-off + 16i(%rsp)` in XMM order, restores it from that %rsp slot
;; on every exit, and its UWOP_SAVE_XMM128 code names the same slot.
(test
  mir-win64-vector-xmm-saves-match-unwind
  (let
    [src
      "(define (many [a : (& (Slice i64))] [out : (&mut (Slice i64))] [p1 : i64] [p2 : i64] [p3 : i64] [p4 : i64] [p5 : i64] [p6 : i64] [p7 : i64] [p8 : i64] [p9 : i64] [p10 : i64] [p11 : i64]) : unit
  (foreach ([i : i64 0 64])
    (set! (array-ref out i)
      (+ (* (+ (* (+ (* (+ (* (+ (* (+ (array-ref a i) p1) p2) p3) p4) p5) p6) p7) p8) p9) p10) p11))))
(define (main) : i64
  (let [a : (Array i64 64) (make-array i64 64)] [o : (Array i64 64) (make-array i64 64)]
    (many (& a) (&mut o) 1 2 3 4 5 6 7 8 9 10 11)
    (array-ref o 3)))
"]
    [u (spmd-vector-unit (& src) (be_state.CompilerBackendTarget.Windows))]
    [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
    [printed (mir_print.mir-object-unit-print-asm (& u))]
    [slot : (Array i64 16) (make-array i64 16)]
    [first : i64 -1]
    [saves : i64 0]
    [restores : i64 0]
    (test.assert-true
      (>= (unit-fn-frame (& u) "many") 0)
      "Win64 XMM-heavy vector kernel lowers through MIR")
    (for [fi (iterator.range 0 u.fn-units.len)]
      (let
        [fu (& (array-ref u.fn-units.slots fi))]
        (when
          (string.contains (& fu.symbol) "many")
          (for [ii
            (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
            (let
              [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots ii)]
              [op : i64 (cast ins.op : i64)]
              (cond
                [(= op mir_obj.mir-op-store-xmm)
                  (let
                    [x : i64 (cast ins.src2 : i64)]
                    (when (< first 0) (set! first ins.imm))
                    (test.assert-i64-eq
                      (cast ins.src1 : i64)
                      mir_leaf.r-rsp
                      "Win64 XMM save is %rsp-based")
                    (test.assert-i64-eq
                      x
                      (+ 6 saves)
                      "Win64 saves XMM6.. in order")
                    (test.assert-i64-eq
                      ins.imm
                      (+ first (* 16 saves))
                      "Win64 XMM save sits at xmm-save-off + 16i")
                    (set! (array-ref slot x) (+ ins.imm 1))
                    (+= saves 1))]
                [(= op mir_obj.mir-op-load-xmm)
                  (let
                    [x : i64 (cast ins.dst : i64)]
                    (test.assert-i64-eq
                      (cast ins.src1 : i64)
                      mir_leaf.r-rsp
                      "Win64 XMM restore is %rsp-based")
                    (test.assert-i64-eq
                      (+ ins.imm 1)
                      (array-ref slot x)
                      "Win64 XMM restore reads its save slot")
                    (+= restores 1))]
                [else unit]))))))
    (test.assert-i64-eq saves 8 "Win64 kernel saves XMM6..13")
    (test.assert-true
      (and (> restores 0) (= (% restores 8) 0))
      "every Win64 exit restores XMM6..13")
    (for [k (iterator.range 0 8)]
      (test.assert-true
        (string.contains
          (& printed)
          (str_cat.str-cat
            "UWOP_SAVE_XMM128 %xmm"
            (string.int->string (+ 6 k))
            ", "
            (string.int->string (+ first (* 16 k)))))
        "Win64 UWOP_SAVE_XMM128 names the save slot"))
    (match (mir_print.mir-object-unit-verify-print-parity
      (& u)
      false
      (& obj.bytes))
      [(Ok _) unit]
      [(Err msg) (io.panic msg)])))

;; C392: packed f32 `sqrtps`/`divps` and a `subps` whose result takes its
;; dying right operand's register (so it computes into XMM0) run on NaN lanes,
;; keeping the left operand's payload as the scalar ops do.
(test
  mir-sse2-f32x4-div-sqrt-sub-nan-lanes-run
  (let
    [text
      "function @c392_fdiv(a=%0:u64, b=%1:u64, o=%2:u64) -> unit vars 8 {
entry:
  %3 = vector_load %0, 0 lanes 4 : f32
  %4 = vector_load %1, 0 lanes 4 : f32
  %5 = vector_sqrt %3 lanes 4 : f32
  %6 = vector_div %5, %4 lanes 4 : f32
  vector_store %2, 0, %6 lanes 4 : f32
  return
}
function @c392_fsub(a=%0:u64, b=%1:u64, o=%2:u64) -> unit vars 8 {
entry:
  %3 = vector_load %0, 0 lanes 4 : f32
  %4 = vector_load %1, 0 lanes 4 : f32
  %5 = vector_mul %4, %4 lanes 4 : f32
  %6 = vector_sub %3, %5 lanes 4 : f32
  vector_store %2, 0, %6 lanes 4 : f32
  vector_store %2, 4, %3 lanes 4 : f32
  return
}"]
    ;; a = [4, NaN 0x7fc0aaaa, 9, NaN 0x7fc0aaaa], b = [2, NaN 0xffc05555,
    ;; NaN 0x7fc01234, 3]: sqrt(a) / b = [1, a1, b2, a3] and
    ;; a - b * b = [0, a1, b2, a3], then a itself.
    [stub
      ".data
c392_a:
    .quad 0x7fc0aaaa40800000, 0x7fc0aaaa41100000
c392_b:
    .quad 0xffc0555540000000, 0x404000007fc01234
c392_o:
    .quad 0, 0, 0, 0
.text
.globl _tl_start
_tl_start:
    leaq c392_a(%rip), %rdi
    leaq c392_b(%rip), %rsi
    leaq c392_o(%rip), %rdx
    call _tl_c392_fdiv
    movl $1, %edi
    movabsq $0x7fc0aaaa3f800000, %rax
    cmpq c392_o(%rip), %rax
    jne c392_exit
    movabsq $0x7fc0aaaa7fc01234, %rax
    cmpq c392_o+8(%rip), %rax
    jne c392_exit
    leaq c392_a(%rip), %rdi
    leaq c392_b(%rip), %rsi
    leaq c392_o(%rip), %rdx
    call _tl_c392_fsub
    movl $2, %edi
    movabsq $0x7fc0aaaa00000000, %rax
    cmpq c392_o(%rip), %rax
    jne c392_exit
    movabsq $0x7fc0aaaa7fc01234, %rax
    cmpq c392_o+8(%rip), %rax
    jne c392_exit
    movabsq $0x7fc0aaaa40800000, %rax
    cmpq c392_o+16(%rip), %rax
    jne c392_exit
    movl $42, %edi
c392_exit:
    movl $60, %eax
    syscall
"]
    [fns (__tl_make-array String 2)]
    [u
      (ir-mode-unit
        (& text)
        (be_state.CompilerBackendTarget.Linux)
        2
        true
        false
        (be_state.CompilerBackendMode.Sse2))]
    [printed (mir_print.mir-object-unit-print-asm (& u))]
    (set! (array-ref fns 0) "_tl_c392_fdiv")
    (set! (array-ref fns 1) "_tl_c392_fsub")
    (for [m (array "sqrtps" "divps" "mulps")]
      (test.assert-true
        (string.contains (& printed) m)
        (str_cat.str-cat "SSE2 f32x4 MIR prints " m)))
    (test.assert-true
      (string.contains (& printed) ", %xmm0\n    subps %xmm")
      "the dying-rhs subps computes in XMM0 from its left operand")
    (test.assert-i64-eq
      (run-unit-linux "c392_f32x4_nan" u (& stub) (& fns))
      42
      "packed f32 div/sqrt/sub keep the scalar NaN lane results")))

;; C392 PR10a: the AVX2 forms of the SPMD vector program (i64x4 / f32x8 VEX
;; ops, the pmuludq multiply, reduce-sum, the tail mask with vpmaskmovq /
;; vmaskmovps, a lane prefix scan) plus a kernel that calls out after its loop
;; lower through typed MIR on Linux and Win64 with zero fallbacks and still add
;; no MIR opcode; Linux runs them against their scalar loops.
;; C442: a splat of a cell that nothing writes, held by no register, reads the
;; cell again. Source code no longer gets here: a `let` copies the value it reads, and
;; the copy has a slot. So the loads are written in IR, more than there are registers.
(define (cell-splat-program [cells : i64]) : ir.CompilerIrProgram
  (let
    [globals ""]
    [loads ""]
    [splats ""]
    [sums ""]
    [last : i64 1]
    (for [k (iterator.range 0 cells)]
      (let
        [loaded : i64 (+ 2 k)]
        [vector : i64 (+ 2 (+ cells k))]
        [sum : i64 (+ 2 (+ (* 2 cells) k))]
        (set!
          globals
          (str_cat.str-cat
            globals
            "global @cell_"
            (string.int->string k)
            " : i64 = 7\n"))
        (set!
          loads
          (str_cat.str-cat
            loads
            "%"
            (string.int->string loaded)
            " = load &@cell_"
            (string.int->string k)
            " : i64\n"))
        (set!
          splats
          (str_cat.str-cat
            splats
            "%"
            (string.int->string vector)
            " = splat %"
            (string.int->string loaded)
            " lanes 4 : i64\nvector_store %0, "
            (string.int->string (* 4 k))
            ", %"
            (string.int->string vector)
            " lanes 4 : i64\n"))
        (set!
          sums
          (str_cat.str-cat
            sums
            "%"
            (string.int->string sum)
            " = add %"
            (string.int->string last)
            ", %"
            (string.int->string loaded)
            " : i64\n"))
        (set! last sum)))
    (irt.program
      (str_cat.str-cat
        globals
        "function @main(out=%0:(MutPtr i64), seed=%1:i64) -> i64 vars "
        (string.int->string (+ last 1))
        " {\nentry:\n"
        loads
        splats
        sums
        "return %"
        (string.int->string last)
        "\n}"))))

(test
  mir-splat-reads-a-cell-without-a-register
  (let
    [st
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (be_state.compiler-backend-state-set-opt-level! st 0)
    (be_state.compiler-backend-state-set-closed-link! st true)
    (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
      st
      (ast.ast-node-pool-reader-context-current)
      (cell-splat-program 18)
      (be_state.CompilerBackendTarget.Linux)
      (be_state.CompilerBackendMode.Avx2)
      (ir.compiler-source-spans-empty)
      false
      false
      (profile_state.compiler-profile-state-new))
      [(Ok u)
        (let
          [printed (mir_print.mir-object-unit-print-asm (& u))]
          [reads : i64 0]
          (for [cell (iterator.range 0 18)]
            (when
              (string.contains
                (& printed)
                (str_cat.str-cat
                  "movq _tl_cell_"
                  (string.int->string cell)
                  "(%rip), %rax\n    vmovq %rax, %xmm"))
              (+= reads 1)))
          (test.assert-i64-eq u.fn-fallbacks.len 0 "no fallback")
          (test.assert-true (> reads 0) printed))]
      [(Err d) (io.panic (deref d).message)])))

(define (avx2-vector-program-source) : String
  "(define (stub-exit [code : i64]) : never
  (cfg windows unit (unsafe (syscall 231 code)))
  (stub-exit code))
(unsafe
  (define (stub-oob-at [site : (Ptr i64)] [i : i64] [n : i64])
    (:export-symbol \"tl_oob_abort_at\") : never
    (stub-exit 99)))
(define (stub-oob) (:export-symbol \"tl_oob_abort\") : never
  (stub-exit 98))
(define (vk-i64 [a : (& (Slice i64))] [b : (& (Slice i64))] [out : (&mut (Slice i64))] [r : i64]) : unit
  (foreach ([i : i64 0 37])
    (set! (array-ref out i) (+ (* (array-ref a i) (array-ref b i)) (- (array-ref a i) r)))))
(define (vk-sum [a : (& (Slice i64))] [r : i64]) : i64
  (spmd-reduce sum ([i : i64 0 37]) 0 (+ (array-ref a i) r)))
(define (vk-f32 [a : (& (Slice f32))] [out : (&mut (Slice f32))] [k : f32]) : unit
  (let [w : f32 (ann 0.5 : f32)]
    (foreach ([i : i64 0 37])
      (set! (array-ref out i) (+ (* w (array-ref a i)) (- (array-ref a i) (* (array-ref a i) k)))))))
(define (note [x : i64]) (:cold) : i64
  (+ x 1))
(define (vk-call [a : (& (Slice i64))] [out : (&mut (Slice i64))] [r : i64]) : i64
  (foreach ([i : i64 0 37])
    (set! (array-ref out i) (+ (array-ref a i) r)))
  (* (note (array-ref out 3)) 2))
(define (vk-scan [a : (& (Slice i64))] [out : (&mut (Slice i64))] [r : i64]) : unit
  (spmd-scan sum ([i : i64 0 37] [prefix : i64 r]) (array-ref a i)
    (set! (array-ref out i) prefix)))
(define (main) : i64
  (let [a : (Array i64 40) (make-array i64 40)]
       [b : (Array i64 40) (make-array i64 40)]
       [o : (Array i64 40) (make-array i64 40)]
       [c : (Array i64 40) (make-array i64 40)]
       [p : (Array i64 40) (make-array i64 40)]
       [fa : (Array f32 40) (make-array f32 40)]
       [fo : (Array f32 40) (make-array f32 40)]
       [bad : i64 0]
       [i : i64 0]
    (while (< i 40)
      (set! (array-ref a i) (- (* i 3000000017) 77))
      (set! (array-ref b i) (+ (* i i) 0x100000007))
      (set! (array-ref fa i) (* (cast (+ i 1) : f32) (ann 0.75 : f32)))
      (set! (array-ref c i) 7)
      (set! (array-ref p i) 9)
      (set! i (+ i 1)))
    (vk-i64 (& a) (& b) (&mut o) 5)
    (vk-f32 (& fa) (&mut fo) (ann 1.25 : f32))
    (when (!= (vk-call (& a) (&mut c) 11) (* (+ (+ (array-ref a 3) 11) 1) 2))
      (set! bad (+ bad 8)))
    (vk-scan (& a) (&mut p) 13)
    (set! i 0)
    (let [run : i64 13]
      (while (< i 37)
        (let [x : i64 (array-ref a i)] [y : i64 (array-ref b i)] [fx : f32 (array-ref fa i)]
          (when (!= (array-ref o i) (+ (* x y) (- x 5))) (set! bad (+ bad 1)))
          (when (!= (array-ref fo i) (+ (* (ann 0.5 : f32) fx) (- fx (* fx (ann 1.25 : f32)))))
            (set! bad (+ bad 2)))
          (when (!= (array-ref c i) (+ x 11)) (set! bad (+ bad 16)))
          (set! run (+ run x))
          (when (!= (array-ref p i) run) (set! bad (+ bad 32))))
        (set! i (+ i 1))))
    (when (!= (array-ref c 37) 7) (set! bad (+ bad 64)))
    (when (!= (array-ref p 37) 9) (set! bad (+ bad 64)))
    (let [s : i64 (vk-sum (& a) 3)] [t : i64 0]
      (set! i 0)
      (while (< i 37) (set! t (+ t (+ (array-ref a i) 3))) (set! i (+ i 1)))
      (when (!= s t) (set! bad (+ bad 4))))
    (if (= bad 0) 42 (bit-and bad 127))))
")

;; Whether every non-abort `call` in function `name` of `printed` directly
;; follows a `vzeroupper` and every `ret` follows one with no YMM or ZMM register
;; named since, with at least one of each.
(define (vzeroupper-duty-ok? [printed : (& str)] [name : (& str)]) : bool
  (let
    [n : i64 (string.string-length printed)]
    [pos : i64 0]
    [inside : bool false]
    [prev-vz : bool false]
    [clean : bool true]
    [calls : i64 0]
    [rets : i64 0]
    [ok : bool true]
    (while (< pos n)
      (let
        [nl : i64 (string.index-of-byte printed pos (cast 10 : u8))]
        [end : i64
          (if (< nl 0)
            n
            nl)]
        [line : String (string.substring printed pos (- end pos))]
        (set! pos (+ end 1))
        (cond
          [(and
              (> (string.string-length (& line)) 0)
              (not (string.contains (& line) " "))
              (not (string.contains (& line) ".L"))
              (string.contains (& line) ":"))
            (set! inside (string.contains (& line) name))]
          [(not inside) unit]
          [(string.contains (& line) "vzeroupper")
            (set! prev-vz true)
            (set! clean true)]
          [else
            (when
              (or
                (string.contains (& line) "%ymm")
                (string.contains (& line) "%zmm"))
              (set! clean false))
            (when
              (and
                (string.contains (& line) "    call ")
                (not (string.contains (& line) "abort")))
              (+= calls 1)
              (unless prev-vz (set! ok false)))
            (when
              (string.eq (& line) "    ret")
              (+= rets 1)
              (unless clean (set! ok false)))
            (unless
              (string.is-string-prefix-at (& line) "." 0)
              (set! prev-vz false))])))
    (and ok (> calls 0) (> rets 0))))

(test
  mir-avx2-spmd-vector-kernels-lower-and-run
  (test.assert-i64-eq
    mir_obj.mir-op-count
    63
    "AVX2 vectors add zero MIR opcodes")
  (let
    [src (avx2-vector-program-source)]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u
          (spmd-vector-unit-mode
            (& src)
            target
            (be_state.CompilerBackendMode.Avx2))]
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-i64-eq
          u.fn-fallbacks.len
          0
          "AVX2 vector program has zero MIR fallbacks")
        (for [f (array "vk_i64" "vk_sum" "vk_f32" "vk_call" "vk_scan")]
          (test.assert-true
            (>= (unit-fn-frame (& u) f) 0)
            (str_cat.str-cat f " lowers through MIR")))
        (for [m
          (array
            "vmovdqu"
            "vpbroadcastq"
            "vpaddq"
            "vpsubq"
            "vpmuludq"
            "vpsrlq $32, %ymm"
            "vpsllq $32, %ymm"
            "vextracti128 $1, %ymm"
            "vpmaskmovq"
            "vmaskmovps"
            "vbroadcastss"
            "vmulps"
            "vaddps"
            "vsubps"
            "vpslldq $8, %ymm"
            "vperm2i128 $8, %ymm"
            "vpermq $255, %ymm"
            "vzeroupper")]
          (test.assert-true
            (string.contains (& printed) m)
            (str_cat.str-cat "AVX2 vector MIR prints " m)))
        (test.assert-true
          (vzeroupper-duty-ok? (& printed) "vk_call")
          "vk_call clears the YMM upper halves before its call and its ret")
        ;; Win64: the YMM homes XMM6+ save their low halves (callee-saved)
        ;; in the prologue, restored after the epilogue's vzeroupper.
        (when
          (be_state.compiler-backend-target-coff? target)
          (test.assert-true
            (string.contains (& printed) "vmovups %xmm6, ")
            "Win64 AVX2 kernel saves XMM6")
          (test.assert-true
            (string.contains (& printed) "vzeroupper\n    vmovups ")
            "Win64 AVX2 kernel restores XMM6+ after vzeroupper"))
        (match (mir_print.mir-object-unit-verify-print-parity
          (& u)
          false
          (& obj.bytes))
          [(Ok _) unit]
          [(Err msg) (io.panic msg)])
        (unless
          (be_state.compiler-backend-target-coff? target)
          (test.assert-true
            (string.eq (& (link-run-object (& obj.bytes))) (pick-run "42|"))
            "AVX2 vector kernels match their scalar loops"))))))

;; C392 PR10b: the AVX-512 forms of the SPMD vector program (i64x8 / f32x16
;; EVEX ops, `vpmullq`, reduce-sum, the opmask tail mask with masked moves, a
;; lane prefix scan with its carry) and of the masked kernels (`vpcmpq` into
;; an opmask, `kandq`, opmask-merged selects) lower through typed MIR on Linux
;; and Win64 with zero fallbacks and no new MIR opcode; Win64
;; saves the low halves of the XMM6+ homes. A Linux host with AVX-512 (F, BW,
;; DQ, OS zmm state) runs them against their scalar loops; the lowering, shape
;; and print-parity checks run on every host.
(test
  mir-avx512-spmd-vector-kernels-lower-and-run
  (test.assert-i64-eq
    mir_obj.mir-op-count
    63
    "AVX-512 vectors add zero MIR opcodes")
  (for [prog (array (avx2-vector-program-source) (spmd-mask-program-source))]
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u
          (spmd-vector-unit-mode
            (& prog)
            target
            (be_state.CompilerBackendMode.Avx512))]
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        [masked? : bool (string.contains (& prog) "mk-odd")]
        (test.assert-i64-eq
          u.fn-fallbacks.len
          0
          "AVX-512 vector program has zero MIR fallbacks")
        (for [f
          (if masked?
            (array "mk_odd" "mk_zero" "mk_hi" "mk_eq" "mk_eq")
            (array "vk_i64" "vk_sum" "vk_f32" "vk_call" "vk_scan"))]
          (test.assert-true
            (>= (unit-fn-frame (& u) f) 0)
            (str_cat.str-cat f " lowers through MIR")))
        (for [m
          (if masked?
            (array
              "vpcmpq $0, %zmm"
              "kandq %k"
              "{%k1}{z}"
              "vpmovmskb %xmm0"
              "kmovw %"
              "vpandq"
              "vmovdqu64 %zmm"
              "vpbroadcastq %r"
              "vmovdqu64 (%"
              "%zmm6{%k"
              "cmova"
              ".L_tl_tail_mask_bytes")
            (array
              "vmovdqu64"
              "vpbroadcastq %r"
              "vpaddq"
              "vpsubq"
              "vpmullq"
              "vextracti64x4 $1, %zmm"
              "valignq $7, %zmm"
              "vmovups"
              "vbroadcastss %xmm"
              "vmulps"
              "vaddps"
              "vsubps"))]
          (test.assert-true
            (string.contains (& printed) m)
            (str_cat.str-cat "AVX-512 vector MIR prints " m)))
        (when
          (not masked?)
          (test.assert-true
            (vzeroupper-duty-ok? (& printed) "vk_call")
            "vk_call clears the ZMM upper halves before its call and its ret"))
        (when
          (and (be_state.compiler-backend-target-coff? target) (not masked?))
          (test.assert-true
            (string.contains (& printed) "vmovups %xmm6, ")
            "Win64 AVX-512 kernel saves the low half of XMM6"))
        (match (mir_print.mir-object-unit-verify-print-parity
          (& u)
          false
          (& obj.bytes))
          [(Ok _) unit]
          [(Err msg) (io.panic msg)])
        (unless
          (or
            (be_state.compiler-backend-target-coff? target)
            (not (cpu.runs-avx512?)))
          (test.assert-true
            (string.eq (& (link-run-object (& obj.bytes))) (pick-run "42|"))
            "AVX-512 vector kernels match their scalar loops"))))))

;; Lines of function `name` in `printed` containing `needle`; -1 when no
;; function label names `name`.
(define (fn-asm-count [printed : (& str)] [name : (& str)] [needle : (& str)]) : i64
  (let
    [n : i64 (string.string-length printed)]
    [pos : i64 0]
    [inside : bool false]
    [found : bool false]
    [hits : i64 0]
    (while (< pos n)
      (let
        [nl : i64 (string.index-of-byte printed pos (cast 10 : u8))]
        [end : i64
          (if (< nl 0)
            n
            nl)]
        [line : String (string.substring printed pos (- end pos))]
        (set! pos (+ end 1))
        (cond
          [(and
            (> (string.string-length (& line)) 0)
            (not (string.contains (& line) " "))
            (not (string.contains (& line) ".L"))
            (string.contains (& line) ":"))
            (set! inside (string.contains (& line) name))
            (when inside (set! found true))]
          [(and inside (string.contains (& line) needle)) (+= hits 1)]
          [else unit])))
    (if found
      hits
      -1)))

;; -O0 forwards a literal divisor temp into its division only when the temp
;; has that one literal move, earlier in the dividing block, and no address;
;; a forwarded division emits no `idivq`. Each row's function is MIR-lowered.
(test
  mir-o0-forwards-only-single-def-same-block-literal-divisors
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @fwd_pos(x=%0:i64) -> i64 vars 3 {
entry:
  %1 = mov 32 : i64
  %2 = div %0, %1 : i64
  return %2
}
function @fwd_redef(x=%0:i64) -> i64 vars 3 {
entry:
  %1 = mov 32 : i64
  %1 = add %1, 1 : i64
  %2 = div %0, %1 : i64
  return %2
}
function @fwd_pred(x=%0:i64) -> i64 vars 3 {
entry:
  %1 = mov 32 : i64
  jump next
next:
  %2 = div %0, %1 : i64
  return %2
}
function @fwd_loop(x=%0:i64, n=%1:i64) -> i64 vars 5 {
entry:
  jump loop
loop:
  %3 = mod %0, %2 : i64
  %2 = mov 32 : i64
  %4 = lt %3, %1 : bool
  branch %4, loop, done
done:
  return %3
}
function @fwd_addr(x=%0:i64) -> i64 vars 4 {
entry:
  %1 = mov 32 : i64
  %3 = lend %1 : i64
  %2 = div %0, %1 : i64
  return %2
}
function @fwd_zero(x=%0:i64) -> i64 vars 3 {
entry:
  %1 = mov 0 : i64
  %2 = div %0, %1 : i64
  return %2
}
function @fwd_float(x=%0:f64) -> f64 vars 3 {
entry:
  %1 = mov float-bits:4611686018427387904 : f64
  %2 = div %0, %1 : f64
  return %2
}"]
    [u (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 0 true)]
    [printed (mir_print.mir-object-unit-print-asm (& u))]
    (test.assert-i64-eq u.fn-fallbacks.len 0 "every row lowers through MIR")
    (test.assert-i64-eq
      (fn-asm-count (& printed) "fwd_pos" "idiv")
      0
      "a single-def same-block literal divisor is forwarded")
    (test.assert-true
      (> (fn-asm-count (& printed) "fwd_pos" "sarq") 0)
      "the forwarded power-of-two divisor lowers to shifts")
    (test.assert-i64-eq
      (fn-asm-count (& printed) "fwd_redef" "idiv")
      1
      "a temp redefined after its literal move is not forwarded")
    (test.assert-i64-eq
      (fn-asm-count (& printed) "fwd_pred" "idiv")
      1
      "a literal moved in a predecessor block is not forwarded")
    (test.assert-i64-eq
      (fn-asm-count (& printed) "fwd_loop" "idiv")
      1
      "a self-loop moving the literal after its use is not forwarded")
    (test.assert-i64-eq
      (fn-asm-count (& printed) "fwd_addr" "idiv")
      1
      "an address-taken temp is not forwarded")
    ;; As at -O1, a literal 0 divisor jumps straight to the trap: no zero
    ;; test of a register divisor is left.
    (test.assert-i64-eq
      (fn-asm-count (& printed) "fwd_zero" "testq")
      0
      "a literal 0 divisor is forwarded")
    (test.assert-true
      (> (fn-asm-count (& printed) "fwd_zero" "call tl_div_abort") 0)
      "a forwarded literal 0 divisor keeps the division trap")
    (test.assert-true
      (> (fn-asm-count (& printed) "fwd_redef" "testq") 0)
      "an unforwarded divisor keeps its zero test")
    (test.assert-i64-eq
      (fn-asm-count (& printed) "fwd_float" "divsd")
      1
      "a float division keeps its divsd")))

;; Asserts that no function of `src` leaves typed MIR on either target at any
;; level.
(define (assert-all-mir [src : (& str)] [what : (& str)]) : unit
  (for [k (iterator.range 0 8)]
    (let
      [u
        (src-unit
          src
          (if (< k 4)
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendTarget.Windows))
          (% k 4))]
      (test.assert-true (> u.fn-units.len 0) "the program has functions")
      (when
        (> u.fn-fallbacks.len 0)
        (let
          [fb (& (array-ref u.fn-fallbacks.slots 0))]
          (io.panic
            (str_cat.str-cat
              (string.copy what)
              ": "
              (string.copy (& fb.symbol))
              " "
              (string.copy (& fb.reason)))))))))

;; The join after an if or match whose arms all leave is unreachable; at -O0
;; too no block of it is left for the backend.
(test
  mir-joins-nothing-reaches-lower
  (cbi.compiler-builtin-initialize-for-parse!)
  (assert-all-mir
    (&
      "(defenum Pick (A) (B i64))
(define (by-if [n : i64]) (:cold) : i64
  (begin (if (> n 3) (return 1) (return 2)) 3))
(define (by-match [p : Pick]) (:cold) : i64
  (begin (match p [(A) (return 4)] [(B n) (return n)]) 5))
(define (main) : i64 (+ (by-if 5) (+ (by-match (A)) (by-match (B 6)))))")
    "leaving arms"))

(test
  mir-unit-values-lower
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [src
      "(define seen : i64 0)
(define mark : unit unit)
(define (note [n : i64]) (:cold) : unit (set! seen (+ seen n)))
(define (mix [a : i64] [u : unit] [b : f64] [v : unit] [c : i64]) (:cold) : i64
  (begin u v (+ a (cast b : i64) c)))
(define (loop [u : unit] [n : i64]) (:cold) : unit (if (= n 0) u (loop u (- n 1))))
(define (apply [f : (-> unit i64 i64)] [n : i64]) (:cold) : i64 (f unit n))
(define (main) : i64
  (let
    [cells : (Array unit 3) (make-array unit 3)]
    [k : i64 seen]
    (set! (array-ref cells 1) (note 1))
    (set! mark (array-ref cells 2))
    (loop mark 3)
    (+ (mix 1 (note 2) 2.0 mark 3) (apply (lambda ([_u : unit] [n : i64]) : i64 (+ n k)) 4))))"]
    (assert-all-mir (& src) "unit")))

(test
  mir-c-memory-and-variadic-calls-lower
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [src
      "(defstruct Pair (:repr c) (a i64) (b f64))
(defstruct Words (:repr c) (a i64) (b i64) (c i64))
(unsafe (extern (take [k : i64] [w : Words] [p : Pair]) : i64 (:symbol \"t_take\")))
(unsafe (extern (give [k : i64]) : Pair (:symbol \"t_give\")))
(unsafe (extern (vary [k : i32] ...) : i32 (:symbol \"t_vary\")))
(unsafe (extern take-ptr (:symbol \"t_take_ptr\") : (CFunc non-null (-> i64 Words Pair i64))))
(define (direct [k : i64]) (:cold) : i64 (let [w (Words 1 2 3)] [p (Pair 4 5.0)] (unsafe (take k w p))))
(define (through [k : i64]) (:cold) : i64 ((unsafe take-ptr) k (Words 1 2 3) (Pair 4 5.0)))
(define (result [k : i64]) (:cold) : i64 (let [p : Pair (unsafe (give k))] (+ p.a (cast p.b : i64))))
(define (many [k : i32] [x : f64]) (:cold) : i32 (unsafe (vary k x k x)))
(define (main) : i64
  (+ (direct 1) (through 2) (result 3) (cast (many 4 1.5) : i64)))"]
    (assert-all-mir (& src) "C call")
    (let
      [elf (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
      [coff (src-unit (& src) (be_state.CompilerBackendTarget.Windows) 2)]
      [on-elf (mir_print.mir-object-unit-print-asm (& elf))]
      [on-coff (mir_print.mir-object-unit-print-asm (& coff))]
      (test.assert-i64-eq
        (fn-asm-count (& on-elf) "_many:" "movl $2, %eax")
        1
        "a SysV variadic call counts its two XMM arguments in %al")
      (test.assert-i64-eq
        (fn-asm-count (& on-coff) "_many:" "movq %xmm1, %rdx")
        1
        "a Win64 variadic float is in its position's GP register")
      (test.assert-i64-eq
        (fn-asm-count (& on-coff) "_many:" "movq %xmm3, %r9")
        1
        "so is a later one")
      (test.assert-i64-eq
        (fn-asm-count (& on-elf) "_many:" "%rdx, %xmm")
        0
        "SysV has no such copy"))))

(test
  mir-literal-operands-wide-offsets-and-trapping-shifts-lower
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [src
      "(import stdlib.string)
(unsafe (extern (text [k : i64]) : String (:symbol \"t_text\")))
(define (inc [x : i64]) (:cold) : i64 (+ x 1))
(define (dec [x : i64]) (:cold) : i64 (- x 1))
(define (choose [c : bool]) (:cold) : (-> i64 i64) (if c inc dec))
(define (word [c : bool]) (:cold) : String (if c \"yes\" \"none\"))
(define (far [p : (Ptr i64)]) (:cold) : i64 (unsafe (ptr-read (ptr-offset p 536870912))))
(define (over [x : i32]) (:cold) : i32 (shl x 40))
(define (under [x : u64]) (:cold) : u64 (shr x 64))
(define (main) : i64
  (+
    ((choose true) 1)
    (string.string-length (word false))
    (string.string-length (unsafe (text 1)))
    (far (unsafe (int->ptr (cast 8 : u64) : (Ptr i64))))
    (cast (over 1) : i64)
    (cast (under 1) : i64)))"]
    (assert-all-mir (& src) "operand")
    (let
      [u (src-unit (& src) (be_state.CompilerBackendTarget.Linux) 2)]
      [printed (mir_print.mir-object-unit-print-asm (& u))]
      (test.assert-true
        (>= (fn-asm-count (& printed) "_far:" "4294967296") 1)
        "the offset goes through a register")
      (test.assert-true
        (>= (fn-asm-count (& printed) "_over:" "jae") 1)
        "a constant count above the width takes the shift guard"))))

(test
  mir-win64-large-export-entry-lowers
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [words : i64 560]
    [src : String
      "(define cell : (Box i64) (box 3))
(define (main) : i64 (deref cell))
(define (wide"]
    (for [k (iterator.range 0 words)]
      (set! src (str_cat.str-cat src " [p" (string.int->string k) " : i64]")))
    (set!
      src
      (str_cat.str-cat src ") (:export-symbol \"t_wide\") : i64 (+ p0 p559))"))
    (assert-all-mir (& src) "entry")
    (let
      [u (src-unit (& src) (be_state.CompilerBackendTarget.Windows) 2)]
      [printed (mir_print.mir-object-unit-print-asm (& u))]
      (test.assert-i64-eq
        (fn-asm-count (& printed) "t_wide:" "call __chkstk")
        1
        "an entry frame above a page probes the stack"))))

(test
  mir-atomic-helper-definitions-are-their-inline-form
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [src
      "(import stdlib.runtime)
(define (main) : i64
  (unsafe
    (let
      [p : (MutPtr i64) (int->ptr (cast 4096 : u64) : (MutPtr i64))]
      (runtime.atomic-i64-cas-ptr! p 1 2))))"]
    (assert-all-mir (& src) "atomic")
    (for [k (iterator.range 0 2)]
      (let
        [u
          (src-unit
            (& src)
            (if (= k 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))
            0)]
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-i64-eq
          (fn-asm-count (& printed) "tl_atomic_i64_cas_ptr" "lock cmpxchgq")
          (+ k 1)
          "Win64 has the helper under its C name too, without a bridge")
        (test.assert-i64-eq
          (fn-asm-count (& printed) "tl_atomic_i64_cas_ptr" "%rsp")
          0
          "the helper takes no stack")))))

;; A constant shift that traps needs what any guard needs: its stub reads the
;; instruction of the block that jumps there, so no copy of a join holds it,
;; and it aborts in the framed code, which the unwind range covers.
(test
  mir-constant-shift-traps-stay-in-one-framed-block
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [joins
      "(define (h [x : i64]) (:cold) : i64 (+ x 3))
(define (left [x : i64] [y : i64] [c : i64]) (:export-symbol \"t_left\") : i64
  (shl (if (< c 5) x y) 64))
(define (calls [x : i64] [c : bool]) (:export-symbol \"t_calls\") : i64
  (shr (if c 5 (begin (h x) (h (h x)))) 65))
(define (divides [x : i64] [y : i64] [c : bool]) (:export-symbol \"t_divides\") : i64
  (shr (if c (/ x y) (% x y)) -1))
(define (narrow [x : u32] [y : u32] [c : bool]) (:export-symbol \"t_narrow\") : u32
  (shl (if c (/ x y) (+ (/ y x) y)) 32))
(define (main) : i64
  (let [c : bool (= (h 1) 4)]
    (+ (left 1 2 3) (calls 1 c) (divides 3 (h 1) c) (cast (narrow 3 4 c) : i64))))"]
    [arm
      "(define (h [x : i64]) (:cold) : i64 (if (< x 0) 0 (+ x (* 3 (h (- x 1))))))
(define (gate [x : i64] [y : i64] [c : bool]) (:cold) : i64
  (if c (shl (+ x y) 64) (let [a (h x)] [b (h y)] (+ (* a b) (+ (h (+ a b)) a)))))
(define (good [x : i64] [y : i64] [c : bool]) (:cold) : i64
  (if c (shl (+ x y) 63) (let [a (h x)] [b (h y)] (+ (* a b) (+ (h (+ a b)) a)))))
(define (main) : i64
  (let [c : bool (= (h 1) 1)] (+ (gate 30 (h 1) c) (good 30 (h 1) c))))"]
    (assert-all-mir (& joins) "shift at a join")
    (assert-all-mir (& arm) "shift on an arm")
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u (src-unit (& arm) target 2)]
        (test.assert-i64-eq
          (late-prologues (& u) "gate")
          0
          "the arm that traps has the frame")
        (test.assert-i64-eq
          (late-prologues (& u) "good")
          1
          "the arm that cannot goes without")))))

;; A gather whose element pointer and indexes wait in the frame, as they do at
;; -O2 in a loop with enough other values: sixteen loaded words are read more
;; often after the gather than the pointer and the indexes are by it.
(define (spilled-operands-gather [lanes : i64]) : String
  (let
    [text : String
      "function @pick(a=%0:(Ptr i64), off=%1:(Ptr i64), from=%2:(Ptr i64)) -> i64 vars 280 cold {
entry:
"]
    [width (string.int->string lanes)]
    (for [k (iterator.range 0 16)]
      (let
        [ptr (string.int->string (+ k 3))]
        (set!
          text
          (str_cat.str-cat
            text
            "%"
            (& ptr)
            " = gep %0, "
            (string.int->string k)
            " : i64\n%"
            (string.int->string (+ k 20))
            " = load %"
            (& ptr)
            " : i64\n"))))
    (for [k (iterator.range 0 lanes)]
      (let
        [at (string.int->string (+ k 80))]
        [index (string.int->string (+ k 90))]
        (set!
          text
          (str_cat.str-cat
            text
            "%"
            (& at)
            " = gep %1, "
            (string.int->string k)
            " : i64\n%"
            (& index)
            " = load %"
            (& at)
            " : i64\n"))))
    (for [k (iterator.range 0 lanes)]
      (set!
        text
        (str_cat.str-cat
          text
          "%"
          (string.int->string (+ k 100))
          " = gather_load %2, "
          (if (= k 0)
            "unit"
            (str_cat.str-cat "%" (string.int->string (+ k 99))))
          ", %"
          (string.int->string (+ k 90))
          " lane "
          (string.int->string k)
          " lanes "
          (& width)
          " : i64\n")))
    (set!
      text
      (str_cat.str-cat
        text
        "%39 = vector_reduce_sum %"
        (string.int->string (+ lanes 99))
        " lanes "
        (& width)
        " : i64\n"))
    (for [k (iterator.range 0 (* 16 (+ lanes 2)))]
      (set!
        text
        (str_cat.str-cat
          text
          "%"
          (string.int->string (+ k 120))
          " = add %"
          (string.int->string
            (if (= k 0)
              39
              (+ k 119)))
          ", %"
          (string.int->string (+ 20 (% k 16)))
          " : i64\n")))
    (str_cat.str-cat
      text
      "return %"
      (string.int->string (+ 119 (* 16 (+ lanes 2))))
      "\n}")))

(test
  mir-gather-reads-a-spilled-pointer-and-index
  (cbi.compiler-builtin-initialize-for-parse!)
  ;; Words 0 to 15 are the squares. The indexes 5, 3, 9 and 6 take words that sum
  ;; to 151, and six times the sum of all is 7440.
  (let
    [stub
      ".text
.globl _tl_start
_tl_start:
    leaq words(%rip), %rdi
    leaq offsets(%rip), %rsi
    movq %rdi, %rdx
    call _tl_pick
    leaq -7440(%rax), %rdi
    movl $60, %eax
    syscall
.section .rodata
words:
    .quad 0, 1, 4, 9, 16, 25, 36, 49, 64, 81, 100, 121, 144, 169, 196, 225
offsets:
    .quad 5, 3, 9, 6
"]
    [fns (__tl_make-array String 1)]
    (set! (array-ref fns 0) "_tl_pick")
    (for [mode
      (array
        (be_state.CompilerBackendMode.Avx2)
        (be_state.CompilerBackendMode.Avx512))]
      (for [target
        (array
          (be_state.CompilerBackendTarget.Linux)
          (be_state.CompilerBackendTarget.Windows))]
        (let
          [avx2? : bool
            (match mode
              [(Avx2) true]
              [_ false])]
          [lanes : i64
            (if avx2?
              4
              8)]
          [text (spilled-operands-gather lanes)]
          [u (ir-mode-unit (& text) target 2 true false mode)]
          [printed (mir_print.mir-object-unit-print-asm (& u))]
          (test.assert-i64-eq u.fn-fallbacks.len 0 "the gather lowers in MIR")
          (test.assert-true
            (string.contains (& printed) "vpbroadcastq (%rcx,%rax,8), %ymm")
            "the pointer and the index are read from their slots")
          (when
            (and avx2? (not (be_state.compiler-backend-target-coff? target)))
            (test.assert-i64-eq
              (run-unit-linux "spilled_operands_gather" u stub (& fns))
              (if (cfg linux true false)
                151
                42)
              "each lane reads the word its index names")))))))

;; The bits of the `i`-th source lane of `spilled-scan-program`; for `bool` 0 or 1,
;; and rarely the one that decides `op`.
(define (scan-lane [op : (& str)] [i : i64]) : i64
  (let
    [h : i64 (% (* (+ i 3) 7919) 1009)]
    (cond
      [(string.eq op "any")
        (if (= (% h 61) 0)
          1
          0)]
      [(string.eq op "all")
        (if (= (% h 61) 0)
          0
          1)]
      [else (- h 500)])))

(define (scan-step [op : (& str)] [a : i64] [b : i64]) : i64
  (cond
    [(string.eq op "sum") (+ a b)]
    [(or (string.eq op "min") (string.eq op "all"))
      (if (< a b)
        a
        b)]
    [else
      (if (> a b)
        a
        b)]))

;; `n` vectors loaded from `src`, then scan `i` of vector `i` with the carry of
;; vector `i + 1`, and only then the stores: the scans' results, then the vectors.
;; All of them live at once, so most operands and results are in the frame.
(define (spilled-scan-program
  [ty : (& str)]
  [op : (& str)]
  [lanes : i64]
  [n : i64]) : String
  (let
    [bool? : bool (string.eq ty "bool")]
    [tail (str_cat.str-cat " lanes " (string.int->string lanes) " : " ty "\n")]
    [mask
      (if bool?
        " mask %2"
        "")]
    [text
      (str_cat.str-cat
        "function @scans(dst=%0:(Ptr "
        ty
        "), src=%1:(Ptr "
        ty
        ")) -> i64 vars "
        (string.int->string (+ 3 (* 2 n)))
        " {\nentry:\n")]
    (when
      bool?
      (set!
        text
        (str_cat.str-cat
          text
          "  %2 = tail_mask 0, "
          (string.int->string lanes)
          " lanes "
          (string.int->string lanes)
          "\n")))
    (for [i (iterator.range 0 n)]
      (set!
        text
        (str_cat.str-cat
          text
          "  %"
          (string.int->string (+ 3 i))
          (if bool?
            " = predicated_load %1, "
            " = vector_load %1, ")
          (string.int->string (* i lanes))
          (& mask)
          (& tail))))
    (for [i (iterator.range 0 n)]
      (set!
        text
        (str_cat.str-cat
          text
          "  %"
          (string.int->string (+ 3 (+ n i)))
          " = vector_prefix_"
          op
          " %"
          (string.int->string (+ 3 i))
          ", carry %"
          (string.int->string (+ 3 (% (+ i 1) n)))
          (& tail))))
    (for [i (iterator.range 0 (* 2 n))]
      (set!
        text
        (str_cat.str-cat
          text
          (if bool?
            "  predicated_store %0, "
            "  vector_store %0, ")
          (string.int->string (* i lanes))
          ", %"
          (string.int->string (+ 3 (% (+ i n) (* 2 n))))
          (& mask)
          (& tail))))
    (str_cat.str-cat text "  return 0\n}")))

;; Startup code that runs the program on its lanes and exits with 42 when it
;; stored what a scalar loop computes.
(define (spilled-scan-stub [op : (& str)] [size : i64] [lanes : i64] [n : i64]) : String
  (let
    [row
      (cond
        [(= size 8) "    .quad "]
        [(= size 4) "    .long "]
        [else "    .byte "])]
    [src : String ""]
    [want : String ""]
    (for [i (iterator.range 0 (* n lanes))]
      (set!
        src
        (str_cat.str-cat src (& row) (string.int->string (scan-lane op i)) "\n")))
    (for [i (iterator.range 0 n)]
      (let
        [acc : i64 (scan-lane op (- (* (+ (% (+ i 1) n) 1) lanes) 1))]
        (for [l (iterator.range 0 lanes)]
          (set! acc (scan-step op acc (scan-lane op (+ (* i lanes) l))))
          (set!
            want
            (str_cat.str-cat want (& row) (string.int->string acc) "\n")))))
    (str_cat.str-cat
      ".data\nscan_src:\n"
      (& src)
      "scan_want:\n"
      (& want)
      (& src)
      "scan_dst:\n    .zero "
      (string.int->string (* (* 2 size) (* n lanes)))
      "\n.text
.globl _tl_start
_tl_start:
    leaq scan_dst(%rip), %rdi
    leaq scan_src(%rip), %rsi
    call _tl_scans
    leaq scan_dst(%rip), %rsi
    leaq scan_want(%rip), %rdx
    xorl %ecx, %ecx
    movl $1, %edi
scan_next:
    movzbl (%rsi,%rcx,1), %eax
    cmpb (%rdx,%rcx,1), %al
    jne scan_exit
    incq %rcx
    cmpq $"
      (string.int->string (* (* 2 size) (* n lanes)))
      ", %rcx
    jne scan_next
    movl $42, %edi
scan_exit:
    movl $60, %eax
    syscall
")))

;; What `trace-scans` knows of a register or slot: source vector `v` is `v`, and
;; what came of reading `a` and then `b` is this.
(define (scan-of [a : i64] [b : i64]) : i64
  (+ 1000 (+ (* a 64) b)))

(define (trace-key [operand : (& str)]) : String
  (let
    [brace : i64 (string.index-of-byte operand 0 (cast 123 : u8))]
    [bare
      (if (< brace 0)
        (string.copy operand)
        (string.substring operand 0 brace))]
    (if (string.is-string-prefix-at (& bare) "%xmm" 0)
      (str_cat.str-cat
        "%zmm"
        (string.substring (& bare) 4 (- (string.string-length (& bare)) 4)))
      bare)))

;; The displacement of `operand` over the vector size, or -1 when its base is not
;; `base`.
(define (trace-vector [operand : (& str)] [base : (& str)]) : i64
  (let
    [paren : i64 (string.index-of-byte operand 0 (cast 40 : u8))]
    (cond
      [(not (string.contains operand base)) -1]
      [(= paren 0) 0]
      [else (/ (string.>int (string.substring operand 0 paren)) 64)])))

;; Follows each vector of `spilled-scan-program` through the registers and slots
;; of its AVX-512 code. The stores that get the vector, or the scan of the two
;; vectors, that the program names; every one of its `2 * n` when all is well.
(define (trace-scans [printed : (& str)] [bool? : bool] [n : i64]) : i64
  (let
    [tags (str_i64_map.with-capacity 128)]
    [prev : i64 -1]
    [last : i64 -1]
    [good : i64 0]
    [pos : i64 0]
    [size : i64 (string.string-length printed)]
    (while (< pos size)
      (let
        [nl : i64 (string.index-of-byte printed pos (cast 10 : u8))]
        [end : i64
          (if (< nl 0)
            size
            nl)]
        [line : String
          (string.trim (& (string.substring printed pos (- end pos))))]
        [space : i64 (string.index-of-byte (& line) 0 (cast 32 : u8))]
        (set! pos (+ end 1))
        (when (< space 0) (continue))
        (let
          [op (string.substring (& line) 0 space)]
          [operands : (Array String 4) (array "" "" "" "")]
          [count : i64 0]
          [at : i64 (+ space 1)]
          (when
            (not
              (or
                (string.contains (& line) "mm")
                (or
                  (string.contains (& line) "%k")
                  (string.contains (& line) "%r"))))
            (continue))
          (while (and (< at (string.string-length (& line))) (< count 4))
            (let
              [comma : i64 (string.index-of-byte (& line) at (cast 44 : u8))]
              [stop : i64
                (if (< comma 0)
                  (string.string-length (& line))
                  comma)]
              (set!
                (array-ref operands count)
                (string.trim (& (string.substring (& line) at (- stop at)))))
              (+= count 1)
              (set! at (+ stop 1))))
          (when (< count 2) (continue))
          (let
            [dst (& (array-ref operands (- count 1)))]
            [move? : bool
              (or
                (string.is-string-prefix-at (& op) "vmov" 0)
                (or
                  (string.is-string-prefix-at (& op) "kmov" 0)
                  (string.eq (& op) "movq")))]
            [tag : i64 -1]
            [from : i64
              (cond
                [move? 0]
                ;; A byte vector becomes a mask, and a mask a byte vector.
                [(string.eq (& op) "vpcmpub") 2]
                [else -1])]
            (cond
              [(>= from 0)
                (let
                  [src (& (array-ref operands from))]
                  (set! tag (trace-vector src "(%rsi)"))
                  (when
                    (< tag 0)
                    (set!
                      tag
                      (str_i64_map.get-value-or (& tags) (trace-key src) -1))))]
              [(string.eq (& op) "vpabsb")
                (let
                  [open : i64 (string.index-of-byte dst 0 (cast 123 : u8))]
                  [close : i64 (string.index-of-byte dst 0 (cast 125 : u8))]
                  (set!
                    tag
                    (str_i64_map.get-value-or
                      (& tags)
                      (string.substring dst (+ open 1) (- (- close open) 1))
                      -1)))]
              ;; Zeros and ones, whatever the register had.
              [(or
                  (string.eq (& op) "vpxord")
                  (or
                    (string.eq (& op) "vpternlogd")
                    (string.eq (& op) "kxnorw")))
                unit]
              [else
                (for [k (iterator.range 0 count)]
                  (when
                    (or (< k (- count 1)) (= count 2))
                    (let
                      [t : i64
                        (str_i64_map.get-value-or
                          (& tags)
                          (trace-key (& (array-ref operands k)))
                          -1)]
                      (when
                        (and (and (>= t 0) (< t 1000)) (!= t last))
                        (set! prev last)
                        (set! last t)))))
                (set! tag (scan-of prev last))])
            (let
              [slot : i64 (trace-vector dst "(%rdi)")]
              (if (>= slot 0)
                (when
                  (=
                    tag
                    (cond
                      [(>= slot n) (- slot n)]
                      [bool? (scan-of slot (% (+ slot 1) n))]
                      [else (scan-of (% (+ slot 1) n) slot)]))
                  (+= good 1))
                (str_i64_map.insert-or-update-ref!
                  (&mut tags)
                  (trace-key dst)
                  tag)))))))
    good))

;; Whether `printed` loads a word of the frame into register `reg`.
(define (reloads? [printed : (& str)] [reg : (& str)]) : bool
  (or
    (string.contains printed (str_cat.str-cat "(%rsp), " reg "\n"))
    (string.contains printed (str_cat.str-cat "(%rbp), " reg "\n"))))

;; A scan of a program is vector code only between a load and a store, with every
;; register free. SSE2 has none, and no type has one but these.
(test
  mir-scans-read-spilled-operands
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [fns (__tl_make-array String 1)]
    [names : (Array String 8)
      (array "sum" "min" "max" "sum" "min" "max" "any" "all")]
    (set! (array-ref fns 0) "_tl_scans")
    (for [wide? (array false true)]
      (for [k (iterator.range 0 8)]
        (let
          [op (& (array-ref names k))]
          [bool? : bool (>= k 6)]
          [size : i64 (cond [(< k 3) 8] [(< k 6) 4] [else 1])]
          [ty (cond [(< k 3) "i64"] [(< k 6) "i32"] [else "bool"])]
          [lanes : i64
            (/
              (if wide?
                64
                32)
              size)]
          [n : i64
            (if (and wide? (not bool?))
              40
              20)]
          [text (spilled-scan-program (& ty) op lanes n)]
          [u
            (ir-mode-unit
              (& text)
              (be_state.CompilerBackendTarget.Linux)
              2
              true
              false
              (if wide?
                (be_state.CompilerBackendMode.Avx512)
                (be_state.CompilerBackendMode.Avx2)))]
          [printed (mir_print.mir-object-unit-print-asm (& u))]
          [what (str_cat.str-cat (& ty) " " op)]
          (test.assert-true
            (if (and wide? bool?)
              (and (reloads? (& printed) "%k7") (reloads? (& printed) "%k0"))
              (and
                (reloads?
                  (& printed)
                  (if wide?
                    "%zmm14"
                    "%ymm14"))
                (reloads?
                  (& printed)
                  (if wide?
                    "%zmm15"
                    "%ymm15"))))
            (str_cat.str-cat "source and carry come from the frame: " (& what)))
          (when
            wide?
            (test.assert-i64-eq
              (trace-scans (& printed) bool? n)
              (* 2 n)
              (str_cat.str-cat "every AVX-512 store has its scan: " (& what))))
          (when
            (if wide?
              (cpu.runs-avx512?)
              (cpu.runs-avx2?))
            (test.assert-i64-eq
              (run-unit-linux
                "spilled_scans"
                u
                (& (spilled-scan-stub op size lanes n))
                (& fns))
              42
              (str_cat.str-cat "the scans match a scalar loop: " (& what)))))))))

;; One `vector_convert` in vectors of `width` bytes, over 256 patterns of its
;; source lanes: every one of 8 lanes or fewer. The function returns 1 if a result
;; lane was wrong in any of them. A mask comes from a compare and is read through
;; a select, so each byte of its lanes counts. A widened half is also joined with
;; itself, which shows a bit past its lanes. `half` is -1 to narrow a mask and -2
;; to narrow `i64` lanes. With many `copies` of the sources some of them wait for
;; their conversion in the frame.
(define (convert-program
  [width : i64]
  [lanes : i64]
  [half : i64]
  [copies : i64]) : String
  (let
    [narrow? : bool (< half 0)]
    [value? : bool (= half -2)]
    [n : i64
      (if narrow?
        (/ lanes 2)
        (* lanes 2))]
    [sources : i64
      (if narrow?
        lanes
        n)]
    [from (convert-int-type (/ width n))]
    [to (convert-int-type (/ width lanes))]
    [of-from (str_cat.str-cat " lanes " (string.int->string n) " : " (& from))]
    [of-to (str_cat.str-cat " lanes " (string.int->string lanes) " : " (& to))]
    [text
      (str_cat.str-cat
        "  %9 = mul %3, -7046029254386353131 : i64
  %10 = shr %9, 29 : i64
  %11 = bit_xor %9, %10 : i64
  %12 = eq %3, 255 : i64
  %13 = select %12, -1, %11 lanes 0 : i64
  %14 = splat 0"
        (& of-from)
        "\n  %15 = splat 0"
        (& of-to)
        "\n  %16 = splat -1"
        (& of-to)
        "\n  %17 = splat 0"
        (& of-from)
        "\n  %18 = splat -1"
        (& of-from)
        "\n")]
    [pattern
      (if (<= sources 8)
        "%3"
        "%13")]
    [at : i64 20]
    [bad : i64 4]
    ;; Source lanes: 0 or 1 by the pattern's bit, or words that differ in both
    ;; halves.
    (for [i (iterator.range 0 sources)]
      (set!
        text
        (str_cat.str-cat
          text
          (convert-line at "gep %0, " i (& from))
          (if value?
            (convert-line (+ at 1) "mul %11, " (+ (* i 2) 1) "i64")
            (str_cat.str-cat
              (convert-line
                (+ at 2)
                (& (str_cat.str-cat "shr " (& pattern) ", "))
                i
                "i64")
              (convert-line
                (+ at 1)
                (&
                  (str_cat.str-cat
                    "bit_and %"
                    (string.int->string (+ at 2))
                    ", "))
                1
                "i64")))
          (convert-line
            (+ at 3)
            (&
              (str_cat.str-cat
                "cast %"
                (string.int->string (+ at 1))
                " : i64 to "))
            -1
            (& from))
          "  store_ptr %"
          (string.int->string at)
          ", %"
          (string.int->string (+ at 3))
          " : "
          (& from)
          "\n"))
      (+= at 4))
    ;; `copies` times both sources, all made before the first conversion.
    (let
      [parts : i64 (* 2 copies)]
      [loaded : i64 at]
      [masks : i64 (+ at parts)]
      [read : i64
        (if value?
          loaded
          masks)]
      [results : i64
        (if narrow?
          copies
          parts)]
      [first : i64 (+ masks parts)]
      [result : i64 first]
      (for [i (iterator.range 0 parts)]
        (set!
          text
          (str_cat.str-cat
            text
            "  %"
            (string.int->string (+ loaded i))
            " = vector_load %0, "
            (string.int->string (* (% i 2) (- sources n)))
            (& of-from)
            "\n")))
      (unless
        value?
        (for [i (iterator.range 0 parts)]
          (set!
            text
            (str_cat.str-cat
              text
              "  %"
              (string.int->string (+ masks i))
              " = vector_compare_ne %"
              (string.int->string (+ loaded i))
              ", %14"
              (& of-from)
              "\n"))))
      (for [i (iterator.range 0 results)]
        (set!
          text
          (str_cat.str-cat
            text
            "  %"
            (string.int->string (+ first i))
            " = vector_convert %"
            (if narrow?
              (str_cat.str-cat
                (string.int->string (+ read (* 2 i)))
                ", %"
                (string.int->string (+ read (+ (* 2 i) 1))))
              (str_cat.str-cat
                (string.int->string (+ read i))
                " half "
                (string.int->string half)))
            " lanes "
            (string.int->string lanes)
            " : "
            (if value?
              "i64 to i32"
              "bool to bool")
            "\n")))
      ;; All results are the same, so `or` shows a lane too many and `and` a lane
      ;; that is missing.
      (set! at (+ first results))
      (for [i (iterator.range 1 results)]
        (set!
          text
          (str_cat.str-cat
            text
            "  %"
            (string.int->string at)
            (cond
              [(and value? (= (% i 2) 0)) " = vector_bit_and %"]
              [value? " = vector_bit_or %"]
              [(= (% i 2) 0) " = mask_and %"]
              [else " = mask_or %"])
            (string.int->string result)
            ", %"
            (string.int->string (+ first i))
            (if value?
              (string.copy (& of-to))
              (str_cat.str-cat " lanes " (string.int->string lanes)))
            "\n"))
        (set! result at)
        (+= at 1))
      (let
        [stored : i64
          (if value?
            result
            at)]
        (unless
          value?
          (set!
            text
            (str_cat.str-cat
              text
              "  %"
              (string.int->string at)
              " = select %"
              (string.int->string result)
              ", %16, %15"
              (& of-to)
              "\n")))
        (+= at 1)
        (set!
          text
          (str_cat.str-cat
            text
            "  vector_store %1, 0, %"
            (string.int->string stored)
            (& of-to)
            "\n")))
      (unless
        narrow?
        (set!
          text
          (str_cat.str-cat
            text
            "  %"
            (string.int->string at)
            " = vector_convert %"
            (string.int->string result)
            ", %"
            (string.int->string result)
            " lanes "
            (string.int->string n)
            " : bool to bool\n  %"
            (string.int->string (+ at 1))
            " = select %"
            (string.int->string at)
            ", %18, %17"
            (& of-from)
            "\n  vector_store %2, 0, %"
            (string.int->string (+ at 1))
            (& of-from)
            "\n"))
        (+= at 2)))
    ;; Every lane of the result, then of the join.
    (for [i
      (iterator.range
        0
        (if narrow?
          lanes
          (+ lanes n)))]
      (let
        [joined? : bool (>= i lanes)]
        [lane : i64
          (if joined?
            (- i lanes)
            i)]
        [ty
          (if joined?
            (string.copy (& from))
            (string.copy (& to)))]
        [source : i64
          (if narrow?
            i
            (+ (% i lanes) (* half lanes)))]
        [var-of-at (str_cat.str-cat "%" (string.int->string at))]
        (set!
          text
          (str_cat.str-cat
            text
            (convert-line
              at
              (if joined?
                "gep %2, "
                "gep %1, ")
              lane
              (& ty))
            (convert-line
              (+ at 1)
              (& (str_cat.str-cat "load " (& var-of-at)))
              -1
              (& ty))
            (if value?
              (str_cat.str-cat
                (convert-line (+ at 2) "mul %11, " (+ (* source 2) 1) "i64")
                (convert-line
                  (+ at 3)
                  (&
                    (str_cat.str-cat
                      "cast %"
                      (string.int->string (+ at 2))
                      " : i64 to "))
                  -1
                  "i32"))
              (str_cat.str-cat
                (convert-line
                  (+ at 2)
                  (& (str_cat.str-cat "shr " (& pattern) ", "))
                  source
                  "i64")
                (convert-line
                  (+ at 5)
                  (&
                    (str_cat.str-cat
                      "bit_and %"
                      (string.int->string (+ at 2))
                      ", "))
                  1
                  "i64")
                (convert-line
                  (+ at 6)
                  (& (str_cat.str-cat "sub 0, %" (string.int->string (+ at 5))))
                  -1
                  "i64")
                (convert-line
                  (+ at 3)
                  (&
                    (str_cat.str-cat
                      "cast %"
                      (string.int->string (+ at 6))
                      " : i64 to "))
                  -1
                  (& ty))))
            "  %"
            (string.int->string (+ at 4))
            " = ne %"
            (string.int->string (+ at 1))
            ", %"
            (string.int->string (+ at 3))
            " : "
            (& ty)
            "\n  %"
            (string.int->string (+ at 7))
            " = cast %"
            (string.int->string (+ at 4))
            " : bool to i64\n  %"
            (string.int->string (+ at 8))
            " = bit_or %"
            (string.int->string bad)
            ", %"
            (string.int->string (+ at 7))
            " : i64\n"))
        (set! bad (+ at 8))
        (+= at 9)))
    (str_cat.str-cat
      (str_cat.str-cat
        "function @converts(in=%0:(Ptr "
        (& from)
        "), out=%1:(Ptr "
        (& to)
        "), joined=%2:(Ptr "
        (& from)
        ")) -> i64 vars "
        (string.int->string (+ at 2))
        " {\nentry:\n  jump loop\nloop:\n  %3 = phi [0, entry], [%"
        (string.int->string at)
        ", loop] : i64\n  %4 = phi [0, entry], [%"
        (string.int->string bad)
        ", loop] : i64\n")
      (& text)
      (str_cat.str-cat
        "  %"
        (string.int->string at)
        " = add %3, 1 : i64\n  %"
        (string.int->string (+ at 1))
        " = lt %"
        (string.int->string at)
        ", 256 : i64\n  branch %"
        (string.int->string (+ at 1))
        ", loop, done\ndone:\n  return %"
        (string.int->string bad)
        "\n}"))))

(define (convert-int-type [bytes : i64]) : String
  (cond [(= bytes 8) "i64"] [(= bytes 4) "i32"] [(= bytes 2) "i16"] [else "i8"]))

;; `%dst = OP N : TY`, without N if it is -1 and with a cast's own type at the end
;; of `op`.
(define (convert-line [dst : i64] [op : (& str)] [n : i64] [ty : (& str)]) : String
  (str_cat.str-cat
    "  %"
    (string.int->string dst)
    " = "
    op
    (if (= n -1)
      ""
      (string.int->string n))
    (if (string.is-string-prefix-at op "cast " 0)
      ""
      " : ")
    ty
    "\n"))

(define (assert-converts
  [width : i64]
  [lanes : i64]
  [half : i64]
  [copies : i64]) : unit
  (let
    [stub
      ".bss
convert_in:
    .zero 512
convert_out:
    .zero 64
convert_joined:
    .zero 64
.text
.globl _tl_start
_tl_start:
    leaq convert_in(%rip), %rdi
    leaq convert_out(%rip), %rsi
    leaq convert_joined(%rip), %rdx
    call _tl_converts
    leaq 42(%rax), %rdi
    movl $60, %eax
    syscall
"]
    [fns (__tl_make-array String 1)]
    [text (convert-program width lanes half copies)]
    [what
      (str_cat.str-cat
        "width "
        (string.int->string width)
        " lanes "
        (string.int->string lanes)
        " half "
        (string.int->string half)
        " copies "
        (string.int->string copies))]
    (set! (array-ref fns 0) "_tl_converts")
    (for [target
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
      (let
        [u
          (ir-mode-unit
            (& text)
            target
            2
            true
            false
            (cond [(= width 16) (Sse2)] [(= width 32) (Avx2)] [else (Avx512)]))]
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-i64-eq u.fn-fallbacks.len 0 (string.copy (& what)))
        (when
          (> copies 1)
          (test.assert-true
            (cond
              [(and (= width 64) (!= half -2)) (reloads? (& printed) "%k7")]
              [(= width 64) (reloads? (& printed) "%zmm14")]
              [(= width 32) (reloads? (& printed) "%ymm14")]
              [else (reloads? (& printed) "%xmm14")])
            (str_cat.str-cat "an operand comes from the frame: " (& what))))
        (when
          (and
            (not (be_state.compiler-backend-target-coff? target))
            (cond
              [(= width 16) true]
              [(= width 32) (cpu.runs-avx2?)]
              [else (cpu.runs-avx512?)]))
          (test.assert-i64-eq
            (run-unit-linux "vector_convert" u (& stub) (& fns))
            42
            (string.copy (& what))))))))

(test
  mir-vector-convert-moves-every-lane
  (cbi.compiler-builtin-initialize-for-parse!)
  (for [copies (array (cast 1 : i64) 20)]
    (for [width (array (cast 16 : i64) 32 64)]
      ;; Result lanes of 4, 2 and 1 bytes to narrow, of 8, 4 and 2 to widen.
      (for [step (iterator.range 0 3)]
        (assert-converts width (shl (/ width 4) step) -1 copies)
        (assert-converts width (shl (/ width 8) step) 0 copies)
        (assert-converts width (shl (/ width 8) step) 1 copies))
      (assert-converts width (/ width 4) -2 copies))))

;; Nine pairs of loop variables. On the back edge `s` takes `q` and `q` a constant.
;; Every `q` is read in the loop and wants a register, so an `s` or two of them
;; stay in the frame.
(define (edge-pairs-program [want : i64]) : String
  (let
    [heads : String ""]
    [reads : String ""]
    [acc : i64 1]
    [at : i64 40]
    (for [j (iterator.range 0 9)]
      (let
        [q (string.int->string (+ 10 j))]
        [s (string.int->string (+ 20 j))]
        (set!
          heads
          (str_cat.str-cat
            heads
            (str_cat.str-cat
              "  %"
              (& q)
              " = phi [%"
              (string.int->string (+ 30 j))
              ", entry], ["
              (string.int->string (+ 201 j))
              ", loop] : i64\n")
            (str_cat.str-cat
              "  %"
              (& s)
              " = phi [%0, entry], [%"
              (& q)
              ", loop] : i64\n")))
        ;; acc = ((acc * 3 + q) ^ q) + s
        (for [part (iterator.range 0 4)]
          (set!
            reads
            (str_cat.str-cat
              reads
              "  %"
              (string.int->string at)
              (cond
                [(= part 0) " = mul %"]
                [(= part 2) " = bit_xor %"]
                [else " = add %"])
              (string.int->string acc)
              ", "
              (cond
                [(= part 0) "3"]
                [(= part 3) (str_cat.str-cat "%" (& s))]
                [else (str_cat.str-cat "%" (& q))])
              " : i64\n"))
          (set! acc at)
          (+= at 1))))
    (let
      [starts : String ""]
      (for [j (iterator.range 0 9)]
        (set!
          starts
          (str_cat.str-cat
            starts
            "  %"
            (string.int->string (+ 30 j))
            " = mul %0, "
            (string.int->string (+ 11 (* 2 j)))
            " : i64\n")))
      (str_cat.str-cat
        (str_cat.str-cat
          "function @edges(x=%0:i64) -> i64 vars 90 {\nentry:\n"
          (& starts)
          "  jump loop\nloop:\n  %1 = phi [7, entry], [%")
        (string.int->string acc)
        ", loop] : i64\n  %2 = phi [3, entry], [%80, loop] : i64\n"
        (& heads)
        (& reads)
        (str_cat.str-cat
          "  %80 = sub %2, 1 : i64\n  %81 = gt %80, 0 : bool\n  branch %81, loop, done\ndone:\n  %82 = eq %"
          (string.int->string acc)
          ", "
          (string.int->string want)
          " : bool\n  branch %82, same, other\nsame:\n  return 42\nother:\n  return 1\n}")))))

;; What the loop of `edge-pairs-program` computes from `x`.
(define (edge-pairs-value [x : i64]) : i64
  (let
    [acc : i64 7]
    [q : (Array i64 9) (make-array i64 9)]
    [s : (Array i64 9) (make-array i64 9)]
    (for [j (iterator.range 0 9)]
      (set! (array-ref q j) (* x (+ 11 (* 2 j))))
      (set! (array-ref s j) x))
    (for [_ (iterator.range 0 3)]
      (for [j (iterator.range 0 9)]
        (set!
          acc
          (+
            (bit-xor (+ (* acc 3) (array-ref q j)) (array-ref q j))
            (array-ref s j)))
        (set! (array-ref s j) (array-ref q j))
        (set! (array-ref q j) (+ 201 j))))
    acc))

;; The registers `edges` stores to the frame and then sets to one of the loop's
;; constants with no jump or label between.
(define (saved-then-set [u : (& mir_obj.MirObjectUnit)]) : i64
  (let
    [stored : i64 0]
    [n : i64 0]
    (for [i (iterator.range 0 u.fn-instrs.len)]
      (let
        [ins : mir_obj.MirInstr (array-ref u.fn-instrs.slots i)]
        [op : i64 (cast ins.op : i64)]
        (cond
          [(and
              (= op mir_obj.mir-op-store-r)
              (= (cast ins.src1 : i64) mir_leaf.r-rsp))
            (set! stored (bit-or stored (shl 1 (cast ins.src2 : i64))))]
          [(and
              (= op mir_obj.mir-op-mov-ri)
              (and (> ins.imm 200) (< ins.imm 210)))
            (when (!= (bit-and stored (shl 1 (cast ins.dst : i64))) 0) (+= n 1))]
          [(or
              (= op mir_obj.mir-op-label)
              (or (= op mir_obj.mir-op-jcc) (= op mir_obj.mir-op-jmp)))
            (set! stored 0)]
          [else unit])))
    n))

(test
  mir-edge-saves-a-register-before-its-constant
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text (edge-pairs-program (edge-pairs-value 5))]
    [fns (__tl_make-array String 1)]
    [linux (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    [windows (ir-unit (& text) (be_state.CompilerBackendTarget.Windows) 2 true)]
    (set! (array-ref fns 0) "_tl_edges")
    (for [u (array (& linux) (& windows))]
      (let
        [printed (mir_print.mir-object-unit-print-asm (deref u))]
        (test.assert-true
          (> (saved-then-set (deref u)) 0)
          "a slot takes a register that then gets a constant")
        (for [reg
          (array
            "%rax"
            "%rbx"
            "%rcx"
            "%rdx"
            "%rsi"
            "%rdi"
            "%rbp"
            "%r8"
            "%r9"
            "%r10"
            "%r11"
            "%r12"
            "%r13"
            "%r14"
            "%r15")]
          (test.assert-true
            (> (fn-asm-count (& printed) "edges" reg) 0)
            (str_cat.str-cat "the loop needs " reg)))))
    (test.assert-i64-eq
      (run-unit-linux
        "edge_pairs"
        linux
        ".text
.globl _tl_start
_tl_start:
    movl $5, %edi
    call _tl_edges
    movq %rax, %rdi
    movl $60, %eax
    syscall
"
        (& fns))
      42
      "the loop computes its value on Linux")
    (test.assert-i64-eq
      (run-unit-windows
        "edge_pairs"
        windows
        ".text
.globl _tl_start
_tl_start:
    subq $40, %rsp
    movl $5, %ecx
    call _tl_edges
    addq $40, %rsp
    ret
")
      42
      "and on Windows")))

(test
  mir-bit-test-preserves-live-rcx-and-spilled-lhs
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @bt_live_rcx(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, m=%4:u64, s=%5:u64) -> i64 vars 24 cold {
entry:
  %6 = mul %0, 3 : i64
  %7 = mul %1, 5 : i64
  %8 = mul %2, 7 : i64
  %9 = mul %3, 11 : i64
  %10 = bit_xor %0, %1 : i64
  %11 = bit_xor %2, %3 : i64
  %12 = add %0, %3 : i64
  %13 = shr %4, %5 : u64
  %14 = bit_test_ne %13, 1 : u64
  branch %14, hit, done
hit:
  %15 = add %6, 1 : i64
  jump done
done:
  %16 = phi [%15, hit], [7, entry] : i64
  %17 = add %16, %6 : i64
  %18 = add %17, %7 : i64
  %19 = add %18, %8 : i64
  %20 = add %19, %9 : i64
  %21 = add %20, %10 : i64
  %22 = add %21, %11 : i64
  %23 = add %22, %12 : i64
  return %23
}
function @bt_spilled_lhs(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, m=%4:u64, s=%5:u64) -> i64 vars 26 cold {
entry:
  %6 = mul %0, 3 : i64
  %7 = mul %1, 5 : i64
  %8 = mul %2, 7 : i64
  %9 = mul %3, 11 : i64
  %10 = add %0, %1 : i64
  %11 = add %2, %3 : i64
  %12 = bit_xor %0, %2 : i64
  %13 = bit_xor %1, %3 : i64
  %14 = sub %0, %3 : i64
  %15 = bit_and %5, 63 : u64
  %16 = shr %4, %15 : u64
  %17 = bit_test_ne %16, 1 : u64
  branch %17, yes, no
yes:
  %18 = add %6, 10 : i64
  jump out
no:
  %19 = add %6, 2 : i64
  jump out
out:
  %20 = phi [%18, yes], [%19, no] : i64
  %21 = add %20, %7 : i64
  %22 = add %21, %8 : i64
  %23 = add %22, %9 : i64
  %24 = add %23, %10 : i64
  %25 = add %24, %11 : i64
  return %25
}"]
    [linux (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    [windows (ir-unit (& text) (be_state.CompilerBackendTarget.Windows) 2 true)]
    [fns (__tl_make-array String 2)]
    (set! (array-ref fns 0) "_tl_bt_live_rcx")
    (set! (array-ref fns 1) "_tl_bt_spilled_lhs")
    (test.assert-i64-eq
      (unit-fn-op-count (& windows) "bt_live_rcx" mir_obj.mir-op-bt)
      0
      "guarded bit-test rejects busy %rcx on Windows")
    (for [u (array (& linux) (& windows))]
      (test.assert-true
        (>= (unit-fn-op-count (deref u) "bt_spilled_lhs" mir_obj.mir-op-bt) 1)
        "spilled lhs bit-test lowers via bt without aliasing count reg"))
    ;; Direct reserve-scalar! check: required %rcx busy -> reject; %rcx free +
    ;; spilled lhs -> s1 allocated and distinct from %rcx.
    (let
      [st
        (be_state.compiler-backend-state-new
          (ci.intern-compat-state-capture-active))]
      [pi
        (facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
          st
          (ast.ast-node-pool-reader-type-segment-bases)
          (& (ir.compiler-ir-global-seq-empty))
          (& (ir.compiler-ir-function-seq-empty))
          (& (ir.compiler-ir-extern-seq-empty))
          (profile_state.compiler-profile-state-new))]
      [blocks
        (irt.blocks
          "entry:
  %2 = shr %0, %1 : u64
  %3 = bit_test_ne %2, 1 : u64
  return %3")]
      [b (mir_obj.mir-fn-builder-new)]
      [g (mir_leaf.scalar-group 0)]
      (match (& blocks)
        [(Array seq)
          (let
            [ins (mir_leaf.blk-instrs seq 0)]
            [ctx (division-ctx mir_leaf.reg-spill abi.compiler-reg-id-rsi)]
            [regs (__tl_make-array i64 4)]
            [slots (__tl_make-array i64 4)]
            [uses (__tl_make-array i64 4)]
            [tys (__tl_make-array i64 4)]
            [busy (mir_leaf.Busy (__tl_make-array (__tl_dyn-array i64) 1) 0)]
            [live (__tl_make-array i64 ins.len)]
            (set! (array-ref regs 0) mir_leaf.reg-spill)
            (set! (array-ref regs 1) abi.compiler-reg-id-rsi)
            (set! (array-ref regs 2) abi.compiler-reg-id-rax)
            (set! (array-ref regs 3) abi.compiler-reg-id-rdi)
            (set! (array-ref slots 0) 8)
            (set! (array-ref uses 2) 1)
            (set! (array-ref uses 3) 1)
            (set! (array-ref tys 0) 40)
            (set! (array-ref tys 1) 40)
            (set! (array-ref tys 2) 40)
            (set! (array-ref tys 3) 1)
            (set! ctx.regs regs)
            (set! ctx.regs1 (__tl_make-array i64 4))
            (set! ctx.uses uses)
            (set! ctx.slots slots)
            (set! ctx.tys tys)
            (set! ctx.daddr (__tl_make-array mir_leaf.MirAddr 4))
            (set! ctx.used (shl 1 abi.compiler-reg-id-rcx))
            (set! ctx.s1 abi.compiler-reg-id-r8)
            (set! ctx.s2 -1)
            (for [k (iterator.range 0 ins.len)]
              (set!
                (array-ref live k)
                (bit-or
                  (shl 1 abi.compiler-reg-id-rcx)
                  (shl 1 abi.compiler-reg-id-rsi))))
            (set! (array-ref busy.regs 0) live)
            (test.assert-true
              (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi ins 0)
              "match guarded spilled-lhs bit-test")
            (test.assert-true
              (not
                (mir_leaf.reserve-scalar!
                  (&mut g)
                  (& ctx)
                  pi
                  seq
                  (& busy)
                  0
                  true))
              "reserve-scalar! rejects when required %rcx is busy")
            (let
              [live2 (__tl_make-array i64 ins.len)]
              (for [k (iterator.range 0 ins.len)]
                (set!
                  (array-ref live2 k)
                  (bit-and
                    0xffff
                    (bit-not
                      (bit-or
                        (shl 1 abi.compiler-reg-id-rcx)
                        (shl 1 abi.compiler-reg-id-r8))))))
              (set! (array-ref busy.regs 0) live2))
            (test.assert-true
              (mir_leaf.match-scalar! (&mut g) (& b) (& ctx) pi ins 0)
              "rematch guarded spilled-lhs bit-test")
            (test.assert-true
              (mir_leaf.reserve-scalar! (&mut g) (& ctx) pi seq (& busy) 0 true)
              "reserve-scalar! succeeds when %rcx and scratch are free")
            (test.assert-i64-eq
              g.s1
              abi.compiler-reg-id-r8
              "spilled lhs scratch excludes %rcx and count reg"))]))
    (test.assert-i64-eq
      (run-unit-linux
        "bt_rcx_spill"
        linux
        ".text
.globl _tl_start
_tl_start:
    movl $1, %edi
    movl $2, %esi
    movl $3, %edx
    movl $4, %ecx
    movl $8, %r8d
    movl $3, %r9d
    call _tl_bt_live_rcx
    movq %rax, %r12
    movl $1, %edi
    movl $2, %esi
    movl $3, %edx
    movl $4, %ecx
    movl $16, %r8d
    movl $4, %r9d
    call _tl_bt_spilled_lhs
    addq %r12, %rax
    movq %rax, %rdi
    movl $60, %eax
    syscall
.globl tl_shift_abort
tl_shift_abort:
    ud2
"
        (& fns))
      (if (cfg linux true false)
        195
        42)
      "live %rcx and spilled lhs bit-test produce exact results on Linux")))

(test
  mir-mul-add-swaps-and-spills-correctly
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "function @mul_add_swap(x=%0:i64, y=%1:i64, z=%2:i64) -> i64 vars 7 cold {
entry:
  %3 = mul %0, 4 : i64
  %4 = add %3, %1 : i64
  %5 = add %3, %2 : i64
  %6 = add %4, %5 : i64
  return %6
}
function @mul_add_spill(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64) -> i64 vars 24 cold {
entry:
  %6 = mul %0, 4 : i64
  %7 = add %6, %1 : i64
  %8 = add %6, %2 : i64
  %9 = add %0, %3 : i64
  %10 = add %1, %4 : i64
  %11 = add %2, %5 : i64
  %12 = add %3, %4 : i64
  %13 = add %4, %5 : i64
  %14 = add %0, %5 : i64
  %15 = add %1, %3 : i64
  %16 = add %2, %4 : i64
  %17 = add %7, %8 : i64
  %18 = add %17, %9 : i64
  %19 = add %18, %10 : i64
  %20 = add %19, %11 : i64
  %21 = add %20, %12 : i64
  %22 = add %21, %13 : i64
  %23 = add %22, %14 : i64
  return %23
}"]
    [linux (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    [windows (ir-unit (& text) (be_state.CompilerBackendTarget.Windows) 2 true)]
    [fns (__tl_make-array String 2)]
    (set! (array-ref fns 0) "_tl_mul_add_swap")
    (set! (array-ref fns 1) "_tl_mul_add_spill")
    (for [u (array (& linux) (& windows))]
      (test.assert-true
        (>=
          (unit-fn-op-count (deref u) "mul_add_swap" mir_obj.mir-op-lea-idx)
          2)
        "2-add mul-add folds to leas")
      (test.assert-true
        (>=
          (unit-fn-op-count (deref u) "mul_add_spill" mir_obj.mir-op-lea-idx)
          2)
        "spilled 2-add mul-add folds to leas"))
    (test.assert-i64-eq
      (run-unit-linux
        "mul_add_swap_spill"
        linux
        ".text
.globl _tl_start
_tl_start:
    movl $4, %edi
    movl $5, %esi
    movl $6, %edx
    call _tl_mul_add_swap
    movq %rax, %r12
    movl $1, %edi
    movl $2, %esi
    movl $3, %edx
    movl $4, %ecx
    movl $5, %r8d
    movl $6, %r9d
    call _tl_mul_add_spill
    addq %r12, %rax
    movq %rax, %rdi
    movl $60, %eax
    syscall
"
        (& fns))
      (if (cfg linux true false)
        104
        42)
      "mul-add swap and spill compute exact results on Linux")))

(test
  mir-cell-rmw-reloads-live-result
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [text
      "global @rmw_cell : i64 = 10
function @rmw_live(x=%0:i64) -> i64 vars 5 cold {
entry:
  %1 = load &@rmw_cell : i64
  %2 = add %1, %0 : i64
  store @rmw_cell, %2 : i64
  %3 = load &@rmw_cell : i64
  %4 = add %2, %3 : i64
  return %4
}
function @rmw_spill(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64) -> i64 vars 24 cold {
entry:
  %6 = load &@rmw_cell : i64
  %7 = add %6, %0 : i64
  store @rmw_cell, %7 : i64
  %8 = add %0, %1 : i64
  %9 = add %1, %2 : i64
  %10 = add %2, %3 : i64
  %11 = add %3, %4 : i64
  %12 = add %4, %5 : i64
  %13 = add %0, %3 : i64
  %14 = add %1, %4 : i64
  %15 = add %2, %5 : i64
  %16 = add %8, %9 : i64
  %17 = add %16, %10 : i64
  %18 = add %17, %11 : i64
  %19 = add %18, %12 : i64
  %20 = add %19, %13 : i64
  %21 = add %20, %14 : i64
  %22 = add %21, %15 : i64
  %23 = add %22, %7 : i64
  return %23
}"]
    [linux (ir-unit (& text) (be_state.CompilerBackendTarget.Linux) 2 true)]
    [windows (ir-unit (& text) (be_state.CompilerBackendTarget.Windows) 2 true)]
    [fns (__tl_make-array String 2)]
    (set! (array-ref fns 0) "_tl_rmw_live")
    (set! (array-ref fns 1) "_tl_rmw_spill")
    (for [u (array (& linux) (& windows))]
      (test.assert-true
        (>= (unit-fn-op-count (deref u) "rmw_live" mir_obj.mir-op-alu-mr) 1)
        "cell rmw folds to memory alu")
      (test.assert-true
        (>= (unit-fn-op-count (deref u) "rmw_spill" mir_obj.mir-op-alu-mr) 1)
        "spilled live cell rmw folds to memory alu"))
    (test.assert-i64-eq
      (run-unit-linux
        "cell_rmw_reload"
        linux
        ".text
.globl _tl_start
_tl_start:
    movl $5, %edi
    call _tl_rmw_live
    movq %rax, %r12
    movl $3, %edi
    movl $1, %esi
    movl $1, %edx
    movl $1, %ecx
    movl $1, %r8d
    movl $1, %r9d
    call _tl_rmw_spill
    addq %r12, %rax
    movq %rax, %rdi
    movl $60, %eax
    syscall
"
        (& fns))
      (if (cfg linux true false)
        68
        42)
      "cell rmw updates global and reloads live result")))

(test
  mir-return-pack-swaps-under-pressure
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [src
      "(defstruct GP2 (a i64) (b i64))
(defstruct FP2 (x f64) (y f64))
(define (make-gp [a : i64] [b : i64]) (:cold) : GP2 (GP2 a b))
(define (swap-gp [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64]) (:cold) : GP2
  (let
    [p : GP2 (make-gp a b)]
    [s : i64 (+ (+ (+ c d) (+ e f)) 0)]
    (GP2 (+ p.b (- s s)) p.a)))
(define (make-fp [x : f64] [y : f64]) (:cold) : FP2 (FP2 x y))
(define (swap-fp [x : f64] [y : f64] [z : f64] [w : f64]) (:cold) : FP2
  (let
    [p : FP2 (make-fp x y)]
    [k : f64 (- (+ z w) (+ z w))]
    (FP2 (+ p.y k) p.x)))
(define (main) : i64
  (let
    [g : GP2 (swap-gp 7 13 1 2 3 4)]
    [f : FP2 (swap-fp 2.5 9.5 1.0 2.0)]
    (+ (+ (* g.a 2) g.b) (cast (+ (* f.x 2.0) f.y) : i64))))"]
    (for [k (iterator.range 0 2)]
      (let
        [tgt
          (if (= k 0)
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendTarget.Windows))]
        [u (src-unit (& src) tgt 2)]
        [assembled
          (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
        (test.assert-true
          (not (string.contains (& u.legacy-asm) "swap_gp:"))
          "swap-gp lowers via MIR")
        (test.assert-true
          (not (string.contains (& u.legacy-asm) "swap_fp:"))
          "swap-fp lowers via MIR")
        (match (mir_print.mir-object-unit-verify-print-parity
          (& u)
          false
          (& assembled.bytes))
          [(Ok _) unit]
          [(Err msg) (io.panic msg)])))
    (assert-exit-code (& src) "54|")))

(test
  mir-plan-mul-add-out-of-range-const-shift
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [src
      "(define (shl-oob-hi [x : i64] [y : i64]) (:cold) : i64 (+ (shl x 64) y))
(define (shl-oob-neg [x : i64] [y : i64]) (:cold) : i64 (+ (shl x -1) y))
(define (shl-ok [x : i64] [y : i64]) (:cold) : i64 (+ (shl x 2) y))
(define (main) : i64
  (let
    [ok : i64 (shl-ok 9 6)]
    (if (= ok 0)
      (+ (shl-oob-hi ok 1) (shl-oob-neg ok 2))
      ok)))"]
    (assert-all-mir (& src) "out-of-range const shift followed by add")
    (for [k (iterator.range 0 2)]
      (let
        [tgt
          (if (= k 0)
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendTarget.Windows))]
        [win? (be_state.compiler-backend-target-coff? tgt)]
        [u (src-unit (& src) tgt 2)]
        [assembled
          (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
        [hi-fi : i64 (unit-find-fn (& u) "_tl_shl_oob_hi")]
        [neg-fi : i64 (unit-find-fn (& u) "_tl_shl_oob_neg")]
        (test.assert-true
          (>= (unit-fn-op-count (& u) "shl_ok" mir_obj.mir-op-lea-idx) 1)
          "in-range const shift + add still folds to lea")
        (test.assert-true
          (and
            (>= hi-fi 0)
            (if win?
              (unit-fn-has-abort-sym? (& u) hi-fi "tl_abort_thunk.s.at")
              (unit-fn-has-sym? (& u) hi-fi ".L_tl_abort_tl_shift_abort_at")))
          "shl x 64 lowers to shift abort without compiler trap")
        (test.assert-true
          (and
            (>= neg-fi 0)
            (if win?
              (unit-fn-has-abort-sym? (& u) neg-fi "tl_abort_thunk.s.at")
              (unit-fn-has-sym? (& u) neg-fi ".L_tl_abort_tl_shift_abort_at")))
          "shl x -1 lowers to shift abort without compiler trap")
        (match (mir_print.mir-object-unit-verify-print-parity
          (& u)
          false
          (& assembled.bytes))
          [(Ok _) unit]
          [(Err msg) (io.panic msg)])))))

;; As `run-unit-linux`, for a unit and startup code of the Windows target, which
;; runs only there.
(define (run-unit-windows
  [stem : (& str)]
  [unit0 : mir_obj.MirObjectUnit]
  [stub : (& str)]) : i64
  (let
    [u : mir_obj.MirObjectUnit unit0]
    [obj-path (str_cat.str-cat "target/exp/c392-fold-gep-tests/" stem ".obj")]
    [bin-path (str_cat.str-cat "target/exp/c392-fold-gep-tests/" stem ".exe")]
    [_mk1 (fs.mkdir-status "target")]
    [_mk2 (fs.mkdir-status "target/exp")]
    [_mk3 (fs.mkdir-status "target/exp/c392-fold-gep-tests")]
    (set! u.legacy-asm (str_cat.str-cat (& u.legacy-asm) stub))
    (let
      [assembled (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
      (write-test-file (& obj-path) (buf.str-as-bytes (& assembled.bytes))))
    (match (pe_link.link
      (& (pa.empty))
      (& obj-path)
      (__tl_make-array u8 0)
      (& (process.args-empty))
      (& (process.args-empty))
      (& (manifest.default))
      false
      false
      (& bin-path)).result
      [(Linked image)
        (write-test-file (& bin-path) (buf.as-bytes (& image.bytes)))]
      [(Failed f) (io.panic f.message)])
    (let
      [code : i64
        (if (cfg windows true false)
          (run-and-exit-code (& bin-path))
          42)]
      [_rm1 (fs.remove-file-status (& bin-path))]
      [_rm2 (fs.remove-file-status (& obj-path))]
      code)))

(define (write-test-file [path : (& str)] [bytes : (& bytes)]) : unit
  (match (io.try-write-file path bytes)
    [(OkIoUnit) unit]
    [(ErrIoUnit e) (io.panic (io.error-message e))]))

;; One `.pdata` holds the unwind rows of typed functions and of the runtime that
;; is still text, which lies ahead of them.
(test
  mir-windows-unwind-rows-ascend
  (let
    [src
      "(import stdlib.io as io)
(define (sum [a : i64] [b : i64]) (:cold) : i64
  (+ (io.arg-count) (+ a b)))
(define (main) : i64
  (begin
    (io.println \"sum\")
    (sum 20 21)))
"]
    (for [lvl (iterator.range 0 4)]
      (let
        [u (src-unit (& src) (be_state.CompilerBackendTarget.Windows) lvl)]
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
        [framed : i64 0]
        (for [i (iterator.range 0 u.fn-units.len)]
          (when
            (>= (array-ref u.fn-units.slots i).seh-push-count 0)
            (+= framed 1)))
        (test.assert-true (> framed 0) "typed functions with a frame")
        (test.assert-true
          (string.contains (& u.legacy-asm) ".pushsection .pdata")
          "text functions with a frame")
        (test.assert-true
          (string.eq (& (unwind_rows.problem (& obj.bytes))) "")
          "the rows ascend")))))