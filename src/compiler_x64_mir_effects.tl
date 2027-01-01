;; compiler_x64_mir_effects.tl - What each typed x86-64 MIR instruction does with
;; registers, flags, memory and opmasks: the one place that says so, from all the
;; bytes `mir-emit-instr!` emits for it and the x86 manual. For a vector
;; instruction its row of `forms.vector-forms` does.
;;
;; A set of registers is a mask with bit r for general register r, 16 + r for
;; vector register r and 32 + r for opmask r. What a callee or the kernel does
;; is not in it, but for the registers a system call takes and overwrites.
(import compiler_x64_encode_vector_forms as forms)
(import compiler_x64_mir_object as mo)
(import stdlib.iterator as it)
(import stdlib.string)

;; Roles of an operand: bit 0 reads it, 1 writes it, 2 has it (read) as the base
;; or index of an address. 3 is for a vector register, 4 for an opmask.
(define no : i64
  0)
(define rd : i64
  1)
(define wr : i64
  2)
(define rw : i64
  3)
(define ad : i64
  5)
(define vrd : i64
  9)
(define vwr : i64
  10)
(define vrw : i64
  11)

;; Flags, at their places in RFLAGS. DF, which the ABI keeps clear, is left out.
(define cf : i64
  0x001)
(define pf : i64
  0x004)
(define af : i64
  0x010)
(define zf : i64
  0x040)
(define sf : i64
  0x080)
(define of : i64
  0x800)
(define all-flags : i64
  0x8d5)

;; How an opcode treats the flags; `mir-instr-flags` spells each out.
(defenum FlagEffect
  (Keep)
  (Arith)
  (Step)
  (Logic)
  (Multiply)
  (Muldiv)
  (Spoil)
  (Bit)
  (Scan)
  (Alu)
  (Zero)
  (Shift)
  (ShiftCl)
  (Cond))

;; `dst`, `src1` and `src2` are the roles of the registers those fields name;
;; `reads` and `writes` the implicit general registers. `mem` is the role of its
;; memory, wherever that is, and `bytes` its size: 0 for `width`, -1 for any or
;; for several places.
(defstruct OpRow
  (op i64)
  (dst i64)
  (src1 i64)
  (src2 i64)
  (reads i64)
  (writes i64)
  (flags FlagEffect)
  (mem i64)
  (bytes i64))

;; By opcode; then the sub-ops of `sys` (to 7), `atomic` and `fp` by `cc`, whose
;; own rows and those of the vector sub-ops say nothing; then the rows that
;; `row-of` names.
(define op-rows : (Array OpRow 97)
  (array
    (OpRow mo.mir-op-mov-rr wr rd no 0 0 (Keep) no 0)
    (OpRow mo.mir-op-mov-ri wr no no 0 0 (Zero) no 0)
    (OpRow mo.mir-op-mov-zx wr rd no 0 0 (Keep) no 0)
    (OpRow mo.mir-op-mov-sx wr rd no 0 0 (Keep) no 0)
    (OpRow mo.mir-op-load wr ad ad 0 0 (Keep) rd 0)
    (OpRow mo.mir-op-store-r ad ad rd 0 0 (Keep) wr 0)
    (OpRow mo.mir-op-store-i ad ad no 0 0 (Keep) wr 0)
    (OpRow mo.mir-op-lea-sym wr no no 0 0 (Keep) no 0)
    (OpRow mo.mir-op-lea-idx wr ad ad 0 0 (Keep) no 0)
    (OpRow mo.mir-op-alu-rr rw rd no 0 0 (Alu) no 0)
    (OpRow mo.mir-op-alu-ri rw no no 0 0 (Alu) no 0)
    (OpRow mo.mir-op-imul-rr rw rd no 0 0 (Multiply) no 0)
    (OpRow mo.mir-op-imul-ri wr rd no 0 0 (Multiply) no 0)
    (OpRow mo.mir-op-shift-imm rw no no 0 0 (Shift) no 0)
    (OpRow mo.mir-op-shift-cl rw no no 0x2 0 (ShiftCl) no 0)
    (OpRow mo.mir-op-neg rw no no 0 0 (Arith) no 0)
    (OpRow mo.mir-op-not rw no no 0 0 (Keep) no 0)
    (OpRow mo.mir-op-cmp-rr no rd rd 0 0 (Arith) no 0)
    (OpRow mo.mir-op-cmp-ri no rd no 0 0 (Arith) no 0)
    (OpRow mo.mir-op-test-rr no rd rd 0 0 (Logic) no 0)
    (OpRow mo.mir-op-test-ri no rd no 0 0 (Logic) no 0)
    (OpRow mo.mir-op-setcc wr no no 0 0 (Cond) no 0)
    (OpRow mo.mir-op-cmovcc rw rd no 0 0 (Cond) no 0)
    (OpRow mo.mir-op-jmp no no no 0 0 (Keep) no 0)
    (OpRow mo.mir-op-jcc no no no 0 0 (Cond) no 0)
    (OpRow mo.mir-op-ret no no no 0x10 0x10 (Keep) rd 8)
    (OpRow mo.mir-op-load-sym wr no no 0 0 (Keep) rd 0)
    (OpRow mo.mir-op-alu-rm rw ad ad 0 0 (Alu) rd 0)
    (OpRow mo.mir-op-alu-rm-sym rw no no 0 0 (Alu) rd 0)
    (OpRow mo.mir-op-cmp-mr rd ad ad 0 0 (Arith) rd 0)
    (OpRow mo.mir-op-cmp-mi no ad ad 0 0 (Arith) rd 0)
    (OpRow mo.mir-op-xorps-zero vwr no no 0 0 (Keep) no 0)
    (OpRow mo.mir-op-store-xmm ad ad vrd 0 0 (Keep) wr 16)
    (OpRow mo.mir-op-push-r no rd no 0x10 0x10 (Keep) wr 8)
    (OpRow mo.mir-op-pop-r wr no no 0x10 0x10 (Keep) rd 8)
    (OpRow mo.mir-op-leave no no no 0x20 0x30 (Keep) rd 8)
    ;; %rsp is as before once a call returns.
    (OpRow mo.mir-op-call-sym no no no 0x10 0 (Spoil) wr 8)
    (OpRow mo.mir-op-jmp-sym no no no 0 0 (Keep) no 0)
    (OpRow mo.mir-op-inc rw no no 0 0 (Step) no 0)
    (OpRow mo.mir-op-dec rw no no 0 0 (Step) no 0)
    (OpRow mo.mir-op-store-sym no no rd 0 0 (Keep) wr 0)
    (OpRow mo.mir-op-test-mi ad ad no 0 0 (Logic) rd 0)
    (OpRow mo.mir-op-load-xmm vwr ad ad 0 0 (Keep) rd 16)
    (OpRow mo.mir-op-jmp-r no rd no 0 0 (Keep) no 0)
    (OpRow mo.mir-op-label no no no 0 0 (Keep) no 0)
    (OpRow mo.mir-op-blk-label no no no 0 0 (Keep) no 0)
    (OpRow mo.mir-op-load-sym-idx wr no ad 0 0 (Keep) rd 0)
    ;; Only a divide reads the high half, %rdx.
    (OpRow mo.mir-op-muldiv no rd no 0x5 0x5 (Muldiv) no 0)
    (OpRow mo.mir-op-cxt no no no 0x1 0x4 (Keep) no 0)
    (OpRow mo.mir-op-jcc-local no no no 0 0 (Cond) no 0)
    (OpRow mo.mir-op-local no no no 0 0 (Keep) no 0)
    (OpRow mo.mir-op-imul-rm-sym rw no no 0 0 (Multiply) rd 0)
    (OpRow mo.mir-op-alu-mi no ad ad 0 0 (Alu) rw 0)
    (OpRow mo.mir-op-alu-mr rd ad ad 0 0 (Alu) rw 0)
    (OpRow mo.mir-op-ud2 no no no 0 0 (Keep) no 0)
    (OpRow mo.mir-op-call-helper no no no 0x10 0 (Spoil) wr 8)
    (OpRow mo.mir-op-bt rd rd no 0 0 (Bit) no 0)
    (OpRow mo.mir-op-call-r no rd no 0x10 0 (Spoil) wr 8)
    ;; The memory is the target's, not the return address's.
    (OpRow mo.mir-op-call-m no ad ad 0x10 0 (Spoil) rd 8)
    (OpRow mo.mir-op-sys no no no 0 0 (Keep) no 0)
    ;; %rcx elements at (%rdi), for `mir-rep-stos`.
    (OpRow mo.mir-op-rep-stosq no no no 0x83 0x82 (Keep) wr -1)
    (OpRow mo.mir-op-atomic no no no 0 0 (Keep) no 0)
    (OpRow mo.mir-op-fp no no no 0 0 (Keep) no 0)
    ;; syscall, cpuid, xgetbv, and load and store of the current arena in %fs.
    ;; The load reads the variable, then a flag (`testb`) and the root word of the
    ;; arena it names, then that root's own; the last read faults if the arena is
    ;; destroyed, so no pass may drop the load. The store replaces a null `src1`.
    (OpRow 0 no no no 0x7c5 0x803 (Spoil) no 0)
    (OpRow 1 no no no 0x3 0xf (Keep) no 0)
    (OpRow 2 no no no 0x2 0x5 (Keep) no 0)
    (OpRow 3 no no no 0 0x1 (Logic) rd -1)
    (OpRow 4 no rw no 0 0x800 (Logic) wr 8)
    ;; Load, store and address of a thread-local variable.
    (OpRow 5 wr no no 0 0 (Keep) rd 8)
    ;; After the store `dst` holds nothing of use. In an executable the bytes leave
    ;; it alone; it is a write there too, so that both forms have one row.
    (OpRow 6 wr no rd 0 0 (Keep) wr 8)
    (OpRow 7 wr no no 0 0 (Arith) rd 8)
    ;; xchg, lock add, lock xadd, lock cmpxchg.
    (OpRow 0 rw ad ad 0 0 (Keep) rw 0)
    (OpRow 1 rd ad ad 0 0 (Arith) rw 0)
    (OpRow 2 rw ad ad 0 0 (Arith) rw 0)
    (OpRow 3 rd ad ad 0x1 0x1 (Arith) rw 0)
    ;; The register form, if there are two: see `fp-memory-flag`.
    (OpRow mo.mir-fp-load vwr ad ad 0 0 (Keep) rd 0)
    (OpRow mo.mir-fp-store ad ad vrd 0 0 (Keep) wr 0)
    (OpRow mo.mir-fp-mov vwr vrd no 0 0 (Keep) no 0)
    (OpRow mo.mir-fp-arith vrw vrd no 0 0 (Keep) rd 0)
    (OpRow mo.mir-fp-sqrt vwr vrd no 0 0 (Keep) rd 0)
    ;; `xorps` of a sign mask.
    (OpRow mo.mir-fp-neg vrw ad ad 0 0 (Keep) rd 16)
    (OpRow mo.mir-fp-cmp vrd vrd no 0 0 (Arith) rd 0)
    (OpRow mo.mir-fp-cvt-ff vwr vrd no 0 0 (Keep) rd 0)
    (OpRow mo.mir-fp-cvt-i2f vwr rd no 0 0 (Keep) rd 0)
    (OpRow mo.mir-fp-cvt-f2i wr vrd no 0 0 (Keep) no 0)
    (OpRow mo.mir-fp-g2x vwr rd no 0 0 (Keep) no 0)
    (OpRow mo.mir-fp-x2g wr vrd no 0 0 (Keep) no 0)
    (OpRow mo.mir-fp-logic vrw vrd no 0 0 (Keep) no 0)
    (OpRow mo.mir-fp-minmax vrw vrd no 0 0 (Keep) rd 0)
    (OpRow mo.mir-fp-cmps vrw vrd no 0 0 (Keep) no 0)
    ;; Of zero undefined, not the old value.
    (OpRow mo.mir-fp-bsr wr rd no 0 0 (Scan) no 0)
    (OpRow mo.mir-fp-bts-ri rw no no 0 0 (Bit) no 0)
    (OpRow mo.mir-fp-vec no no no 0 0 (Keep) no 0)
    (OpRow mo.mir-fp-vec-mem no no no 0 0 (Keep) no 0)
    ;; Clears bits 128 and up of all sixteen vector registers, which no field here
    ;; can say: no 256-bit value survives it.
    (OpRow mo.mir-fp-vzeroupper no no no 0 0 (Keep) no 0)
    ;; `rep movs`, either way: %rcx elements from (%rsi) to (%rdi).
    (OpRow mo.mir-rep-movs no no no 0xc2 0xc2 (Keep) rw -1)
    ;; `src1` is an offset into the %gs segment, not an address.
    (OpRow mo.mir-sys-load-gs wr rd no 0 0 (Keep) rd 8)))
(define copy-row : i64
  95)
(define load-gs-row : i64
  96)

;; The `flags` bits of `fp` sub-op `cc` that make its source memory, its address
;; in `src1` and `src2`: 0 if it has one form.
(define (fp-memory-flag [cc : i64]) : i64
  (cond
    [(= cc mo.mir-fp-arith) 4]
    [(or (= cc mo.mir-fp-cvt-i2f) (= cc mo.mir-fp-minmax)) 2]
    [(or (= cc mo.mir-fp-sqrt) (= cc mo.mir-fp-cmp) (= cc mo.mir-fp-cvt-ff)) 1]
    [else 0]))

(define (vec? [ins : (& mo.MirInstr)]) : bool
  (and
    (= (cast ins.op : i64) mo.mir-op-fp)
    (or
      (= (cast ins.cc : i64) mo.mir-fp-vec)
      (= (cast ins.cc : i64) mo.mir-fp-vec-mem))))

;; The row of `ins`, which is no `vec?`.
(define (row-of [ins : (& mo.MirInstr)]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    [cc : i64 (cast ins.cc : i64)]
    (cond
      [(< op mo.mir-op-sys) op]
      [(= op mo.mir-op-fp) (+ (+ mo.mir-op-count 12) cc)]
      [(= op mo.mir-op-atomic) (+ (+ mo.mir-op-count 8) cc)]
      [(= op mo.mir-op-sys)
        (if (= cc mo.mir-sys-load-gs)
          load-gs-row
          (+ mo.mir-op-count cc))]
      [(= cc mo.mir-rep-stos) op]
      [else copy-row])))

;; Whether `ins`, an `fp` sub-op, has its memory form where there are two.
(define (memory-form? [ins : (& mo.MirInstr)]) : bool
  (!= (bit-and (cast ins.flags : i64) (fp-memory-flag (cast ins.cc : i64))) 0))

(define (row-role [row : (& OpRow)] [field : i64]) : i64
  (match field
    [0 row.src2]
    [1 row.src1]
    [2 row.dst]
    [_ no]))

;; The role of field `field` of `ins`: 0 to 2 for `src2`, `src1` and `dst`. A
;; `dst` it reads and writes is a source that must be in the same register. One
;; it only writes keeps the bytes that `setcc`, a `movss` between registers and
;; the others `mir-instr-reads` lists do not write.
;;
;; These fields are not all the registers of a vector instruction: the vvvv
;; register of a memory form is in `scale` and an /is4 register in `imm`. The
;; masks below include both; what renames registers field by field misses them.
(define (mir-field-role [ins : (& mo.MirInstr)] [field : i64]) : i64
  (cond
    [(< (cast ins.op : i64) mo.mir-op-sys)
      (row-role (& (array-ref op-rows (cast ins.op : i64))) field)]
    [(vec? ins)
      (let
        [form (& (array-ref forms.vector-forms (mo.mir-vec-row ins)))]
        [mem? : bool (= (cast ins.cc : i64) mo.mir-fp-vec-mem)]
        [sig : mo.MirVecSignature (vec-signature ins)]
        (cond
          [(and mem? (< field 2)) ad]
          [else
            (form-role
              form
              sig.start
              sig.count
              (if mem?
                (cast form.fields.reg : i64)
                (+ (- sig.count 3) field))
              (mir-instr-opmask ins))]))]
    [(and (< field 2) (= (cast ins.op : i64) mo.mir-op-fp) (memory-form? ins))
      ad]
    [else (row-role (& (array-ref op-rows (row-of ins))) field)]))

;; Whether field `field`, 0 to 2, of `ins` names a general register.
(define (mir-field-gp? [ins : (& mo.MirInstr)] [field : i64]) : bool
  (let
    [role : i64 (mir-field-role ins field)]
    (and (!= role no) (< role 8))))

;; Register `reg` of a field with role `role`, if that has a bit of `want`: none
;; for an absent one or %rip.
(define (role-bit [role : i64] [want : i64] [reg : i64]) : i64
  (if (or (= (bit-and role want) 0) (> reg 15))
    0
    (shl 1 (+ reg (* 2 (bit-and role 24))))))

;; The registers `ins` writes, all or in part, but for `vzeroupper`: that has
;; none here although it clears bits 128 and up of every vector register, so what
;; keeps a 256-bit value across instructions must look for it by itself. Several
;; passes ask about every instruction, so the common ones take the first arm.
(define (mir-instr-writes [ins : (& mo.MirInstr)]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    (cond
      [(< op mo.mir-op-sys)
        (let
          [row (& (array-ref op-rows op))]
          (bit-or row.writes (role-bit row.dst wr (cast ins.dst : i64))))]
      [(vec? ins) (vec-regs ins wr)]
      [else
        (bit-or
          (mir-fixed-writes ins)
          (bit-or
            (role-bit
              (array-ref op-rows (row-of ins)).dst
              wr
              (cast ins.dst : i64))
            ;; Of the arena store.
            (role-bit
              (array-ref op-rows (row-of ins)).src1
              wr
              (cast ins.src1 : i64))))])))

;; The registers `ins` reads and writes that no field of it names, such as a shift
;; count's %rcx: an operand there must be in that one.
(define (mir-fixed-reads [ins : (& mo.MirInstr)]) : i64
  (cond
    [(and (= (cast ins.op : i64) mo.mir-op-muldiv) (< (cast ins.cc : i64) 2))
      0x1]
    [(< (cast ins.op : i64) mo.mir-op-sys)
      (array-ref op-rows (cast ins.op : i64)).reads]
    [(vec? ins)
      ;; `vmaskmovdqu` stores at (%rdi).
      (if (=
        (cast
          (array-ref forms.vector-forms (mo.mir-vec-row ins)).fields.effect
          : i64)
        forms.effect-store)
        0x80
        0)]
    [else (array-ref op-rows (row-of ins)).reads]))

(define (mir-fixed-writes [ins : (& mo.MirInstr)]) : i64
  (bit-or
    (array-ref op-rows (row-of ins)).writes
    ;; In a shared object the store of the arena finds the variable by %rax
    ;; (`mir-tls-code`).
    (if (and (= (cast ins.op : i64) mo.mir-op-sys) (= (cast ins.cc : i64) 4))
      (shr (bit-and (cast ins.flags : i64) 4) 2)
      0)))

;; The registers whose value `ins` takes: also of a zero idiom its source, and of
;; a merging opmask the old result. Not `dst` where it writes only some of its
;; bytes and keeps the others: `setcc`, and between registers `movss`, `movsd`,
;; `sqrtss`, `sqrtsd`, `cvtss2sd`, `cvtsd2ss` and `cvtsi2s*`, the last five from
;; memory too; the VEX forms name those bytes' register as a source.
(define (mir-instr-reads [ins : (& mo.MirInstr)]) : i64
  (if (vec? ins)
    (vec-regs ins rd)
    (let
      [row (& (array-ref op-rows (row-of ins)))]
      [address? : bool
        (and (= (cast ins.op : i64) mo.mir-op-fp) (memory-form? ins))]
      (bit-or
        (mir-fixed-reads ins)
        (bit-or
          (role-bit row.dst rd (cast ins.dst : i64))
          (bit-or
            (role-bit
              (if address?
                ad
                row.src1)
              rd
              (cast ins.src1 : i64))
            (role-bit
              (if address?
                ad
                row.src2)
              rd
              (cast ins.src2 : i64))))))))

;; The registers `ins` reads or writes.
(define (mir-instr-uses [ins : (& mo.MirInstr)]) : i64
  (if (vec? ins)
    (vec-regs ins rw)
    (bit-or (mir-instr-writes ins) (mir-instr-reads ins))))

;; What an instruction does with the flags: those it reads, those it leaves with
;; a value the manual gives, and those it leaves undefined. The others keep
;; theirs.
(defstruct MirFlags
  (reads i64)
  (sets i64)
  (spoils i64))

(define (setting [sets : i64] [spoils : i64]) : MirFlags
  (MirFlags 0 sets spoils))

(define (mir-instr-flags [ins : (& mo.MirInstr)]) : MirFlags
  (let
    [op : i64 (cast ins.op : i64)]
    [cc : i64 (cast ins.cc : i64)]
    [effect : FlagEffect
      (cond
        [(not (vec? ins)) (array-ref op-rows (row-of ins)).flags]
        [(=
            (cast
              (array-ref forms.vector-forms (mo.mir-vec-row ins)).fields.effect
              : i64)
            forms.effect-flags)
          (Arith)]
        [else (Keep)])]
    (match effect
      [(Keep) (setting 0 0)]
      [(Arith) (setting all-flags 0)]
      [(Step) (setting (- all-flags cf) 0)]
      [(Logic) (setting (- all-flags af) af)]
      [(Multiply) (setting (+ cf of) (- all-flags (+ cf of)))]
      [(Muldiv)
        (if (< cc 2)
          (setting (+ cf of) (- all-flags (+ cf of)))
          (setting 0 all-flags))]
      [(Spoil) (setting 0 all-flags)]
      [(Bit) (setting cf (- all-flags (+ cf zf)))]
      [(Scan) (setting zf (- all-flags zf))]
      [(Alu)
        (cond
          [(or (= cc mo.mir-alu-adc) (= cc mo.mir-alu-sbb))
            (MirFlags cf all-flags 0)]
          [(= cc mo.mir-alu-imul) (setting (+ cf of) (- all-flags (+ cf of)))]
          [(or (= cc mo.mir-alu-add) (= cc mo.mir-alu-sub))
            (setting all-flags 0)]
          [else (setting (- all-flags af) af)])]
      ;; `mov $0` is an `xor`, unless `flags` asks for the move.
      [(Zero)
        (if (and (= ins.imm 0) (= (cast ins.flags : i64) 0))
          (setting (- all-flags af) af)
          (setting 0 0))]
      [(Shift) (shift-flags cc (cast ins.width : i64) ins.imm)]
      ;; A count of 0 keeps them all: what was there may still be.
      [(ShiftCl)
        (let
          [changed : i64
            (if (= cc mo.mir-shift-ror)
              (+ cf of)
              all-flags)]
          (MirFlags changed 0 changed))]
      [(Cond)
        (MirFlags
          (condition-flags
            (if (or (= op mo.mir-op-setcc) (= op mo.mir-op-cmovcc))
              (mo.mir-condition cc)
              cc))
          0
          0)])))

;; A shift or rotation `kind` of `width` bytes by `imm`.
(define (shift-flags [kind : i64] [width : i64] [imm : i64]) : MirFlags
  (let
    [count : i64
      (bit-and
        imm
        (if (= width 8)
          63
          31))]
    [overflow : i64
      (if (= count 1)
        of
        0)]
    (cond
      [(= count 0) (setting 0 0)]
      [(= kind mo.mir-shift-ror) (setting (+ cf overflow) (- of overflow))]
      ;; All bits are gone, and then some.
      [(and (>= count (* 8 width)) (!= kind mo.mir-shift-sar))
        (setting (+ pf (+ zf sf)) (+ cf (+ af of)))]
      [else
        (setting (+ (+ cf overflow) (+ pf (+ zf sf))) (+ af (- of overflow)))])))

;; The flags condition code `cc` depends on: none for an unconditional jump.
(define (condition-flags [cc : i64]) : i64
  (match (shr cc 1)
    [0 of]
    [1 cf]
    [2 zf]
    [3 (+ cf zf)]
    [4 sf]
    [5 pf]
    [6 (+ sf of)]
    [7 (+ zf (+ sf of))]
    [_ 0]))

;; Whether `ins` has a memory operand, or `lea` its address, based on `src1`.
(define (mir-instr-mem? [ins : (& mo.MirInstr)]) : bool
  (cond
    [(< (cast ins.op : i64) mo.mir-op-sys)
      (= (array-ref op-rows (cast ins.op : i64)).src1 ad)]
    [(vec? ins) (= (cast ins.cc : i64) mo.mir-fp-vec-mem)]
    [else (= (mir-field-role ins 1) ad)]))

;; The index field of that operand: a store has it in `dst`.
(define (mir-instr-index [ins : (& mo.MirInstr)]) : i64
  (if (and (not (vec? ins)) (= (array-ref op-rows (row-of ins)).dst ad))
    (cast ins.dst : i64)
    (cast ins.src2 : i64)))

;; Whether `ins` reads (`rd`), writes (`wr`) or updates (`rw`) memory: its operand,
;; a global's cell, the stack, the arena variable, a word of the thread block, or
;; for `rep stos`, `rep movs` and `vmaskmovdqu` what %rdi and %rsi point to.
;; `call-m` reports the read of its target, not the push of the return address.
;; The words through which a shared object finds a symbol are left out: only the
;; loader writes them.
(define (mir-instr-mem-access [ins : (& mo.MirInstr)]) : i64
  (cond
    [(vec? ins)
      (let
        [sig : mo.MirVecSignature (vec-signature ins)]
        (form-mem-access
          (& (array-ref forms.vector-forms (mo.mir-vec-row ins)))
          sig.start
          sig.count))]
    [(and
        (= (cast ins.op : i64) mo.mir-op-fp)
        (!= (fp-memory-flag (cast ins.cc : i64)) 0)
        (not (memory-form? ins)))
      no]
    [else (array-ref op-rows (row-of ins)).mem]))

;; The most bytes that memory access covers, whatever an opmask leaves out: 0 for
;; none, -1 for any number or for several places.
(define (mir-instr-mem-bytes [ins : (& mo.MirInstr)]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    [cc : i64 (cast ins.cc : i64)]
    [w : i64 (cast ins.width : i64)]
    [row (& (array-ref op-rows (row-of ins)))]
    (cond
      [(=
          (if (= op mo.mir-op-fp)
            (mir-instr-mem-access ins)
            row.mem)
          no)
        0]
      [(vec? ins)
        (form-mem-bytes
          (& (array-ref forms.vector-forms (mo.mir-vec-row ins)))
          (if (< w mo.mir-fp-evex-width)
            w
            mo.mir-fp-evex-width))]
      [(!= row.bytes 0) row.bytes]
      [(and
          (= op mo.mir-op-alu-mi)
          (or (= cc mo.mir-alu-adc) (= cc mo.mir-alu-sbb)))
        8]
      [(= op mo.mir-op-load-sym-idx)
        (if (= w 4)
          4
          2)]
      [(!= op mo.mir-op-fp) (mo.mir-store-width w)]
      [(and
          (<= cc mo.mir-fp-store)
          (!= (bit-and (cast ins.flags : i64) mo.mir-fp-vec-flag) 0))
        16]
      ;; The width is the result's.
      [(= cc mo.mir-fp-cvt-ff) (- 12 w)]
      [(= cc mo.mir-fp-cvt-i2f) (+ 4 (* 4 (bit-and (cast ins.flags : i64) 1)))]
      [else w])))

;; The opmask that predicates `ins`, and 8 more if it clears what that leaves out
;; and does not keep it: 0 for none.
(define (mir-instr-opmask [ins : (& mo.MirInstr)]) : i64
  (if (and (vec? ins) (> (cast ins.width : i64) mo.mir-fp-evex-width))
    (- (cast ins.width : i64) mo.mir-fp-evex-width)
    0))

;; The registers instructions [lo, hi) of `b` write, as `mir-instr-writes`. An
;; indirect call may write every caller-saved one; the lowering of a direct call
;; notes what its callee does.
(define (mir-clobbers [b : (& mo.MirFnBuilder)] [lo : i64] [hi : i64]) : i64
  (let
    [mask : i64 0]
    (for [i (it.range lo hi)]
      (let
        [ins (& (array-ref b.instrs.slots i))]
        [op : i64 (cast ins.op : i64)]
        (set! mask (bit-or mask (mir-instr-writes ins)))
        (when
          (or (= op mo.mir-op-call-r) (= op mo.mir-op-call-m))
          (set! mask (bit-or mask 0xffffff0fc7)))))
    mask))

;; The operands of a vector instruction: those of its row's signature that has
;; its width and form.
(define (vec-signature [ins : (& mo.MirInstr)]) : mo.MirVecSignature
  (mo.mir-vec-signature
    (& (array-ref forms.vector-forms (mo.mir-vec-row ins)))
    (cast ins.width : i64)
    (= (cast ins.cc : i64) mo.mir-fp-vec-mem)))

;; The registers of vector instruction `ins` in a role that has a bit of `want`.
(define (vec-regs [ins : (& mo.MirInstr)] [want : i64]) : i64
  (let
    [form (& (array-ref forms.vector-forms (mo.mir-vec-row ins)))]
    [sig : mo.MirVecSignature (vec-signature ins)]
    [mask : i64 (mir-instr-opmask ins)]
    [regs : i64
      (role-bit (form-predicate-role form mask) want (bit-and mask 7))]
    (if (= (cast ins.cc : i64) mo.mir-fp-vec-mem)
      (set!
        regs
        (bit-or
          regs
          (bit-or
            (role-bit ad want (cast ins.src1 : i64))
            (role-bit ad want (cast ins.src2 : i64)))))
      (when
        (!= (bit-and want rd) 0)
        (set! regs (bit-or regs (mir-fixed-reads ins)))))
    (for [at (it.range 0 sig.count)]
      (set!
        regs
        (bit-or
          regs
          (role-bit
            (form-role form sig.start sig.count at mask)
            want
            (mo.mir-vec-operand ins at sig.count)))))
    regs))

;; What a row of `forms.vector-forms` says of an instruction whose `count`
;; operands have their classes at `start` in its signatures. `mask` is as from
;; `mir-instr-opmask`.
(define (class-at [form : (& forms.Form)] [at : i64]) : char
  (string.string-ref (& form.signatures) at))

(define (memory-class? [class : char]) : bool
  (or (= class 'm') (and (>= class 's') (<= class 'u'))))

;; The role of operand `at`: 0 for an immediate, for memory (its registers have
;; `ad`, a gather's index vector too) and for an operand there is not.
(define (form-role
  [form : (& forms.Form)]
  [start : i64]
  [count : i64]
  [at : i64]
  [mask : i64]) : i64
  (when (or (< at 0) (>= at count)) (return no))
  (let
    [class : char (class-at form (+ start at))]
    [effect : i64 (cast form.fields.effect : i64)]
    [last? : bool (= at (- count 1))]
    [gather? : bool (= effect forms.effect-gather)]
    [file : i64
      (cond [(= class 'k') 16] [(or (= class 'd') (= class 'q')) 0] [else 8])]
    [kept? : bool (and (!= mask 0) (< mask 8) (!= class 'k'))]
    (cond
      [(or (= class 'i') (memory-class? class)) no]
      [(or (= effect forms.effect-flags) (= effect forms.effect-store))
        (+ file rd)]
      ;; A gather clears its mask as it goes.
      [(and gather? (= at (cast form.fields.vvvv : i64))) (+ file rw)]
      [(not last?) (+ file rd)]
      [(or kept? gather? (= effect forms.effect-update)) (+ file rw)]
      [else (+ file wr)])))

;; The role of the predicate, opmask `mask & 7`.
(define (form-predicate-role [form : (& forms.Form)] [mask : i64]) : i64
  (cond
    [(= mask 0) no]
    [(= (cast form.fields.effect : i64) forms.effect-gather) (+ 16 rw)]
    [else (+ 16 rd)]))

(define (form-mem-access [form : (& forms.Form)] [start : i64] [count : i64]) : i64
  (when (= (cast form.fields.effect : i64) forms.effect-store) (return wr))
  (for [at (it.range 0 count)]
    (when
      (memory-class? (class-at form (+ start at)))
      (return
        (if (= at (- count 1))
          wr
          rd))))
  no)

;; The bytes of that access by vectors of `width` bytes: for a gather, of each
;; of its elements.
(define (form-mem-bytes [form : (& forms.Form)] [width : i64]) : i64
  (let
    [memory : i64 (cast form.fields.memory : i64)]
    (if (< memory 0)
      (shr width (- -1 memory))
      memory)))