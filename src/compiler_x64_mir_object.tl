;; compiler_x64_mir_object.tl - Direct binary object unit and static data sink
;; for Linux ELF64 and Windows COFF64 assembly without .ascii/.byte/.quad text
;; serialization round-trips.
(import compiler_abi as abi)
(import compiler_assemble_linux_x64 as linux_asm)
(import compiler_assemble_windows_x64 as windows_asm)
(import compiler_backend_state as be_state)
(import compiler_coff_asm_codeview as cv)
(import compiler_coff_asm_unwind as unwind)
(import compiler_diagnostic)
(import compiler_linux_asm_debug as dbg)
(import compiler_linux_asm_layout as asm)
(import compiler_linux_asm_reader as reader)
(import compiler_linux_asm_symbols as sym)
(import compiler_object_archive as archive)
(import compiler_x64_encode_bytes as enc)
(import compiler_x64_mir_debug as mir_dbg)
(import stdlib.arena)
(import stdlib.byte_buf)
(import stdlib.byte_buf_core as buf)
(import stdlib.hashmap)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.text_buf)
(import stdlib.vector)
(import (hashmap.hashmap i64 i64) as sym_map)
(import (hashmap.hashmap String i64) as xdata_map)

;; Target-neutral section identity for direct static data units.
(defenum MirSectionSpec
  (Data)
  (Rodata)
  (ElfSectionedRodata String)
  (ElfSectionedData String)
  (ElfSectionedBss String)
  (CoffComdatRdata String)
  (CoffComdatData String)
  (CoffComdatBss String)
  (NoSection))

;; Compact data emission operations stored in one flat vector per object unit.
(defenum MirDataItem
  (Align i64)
  (Label String)
  (Alias String String i64)
  (Global String)
  (TypeObject String)
  (Common String i64 i64)
  (Bytes i64 i64)
  (Zero i64)
  (WordConst i64 i64)
  (WordSymbol String i64 i64))

(import (vector.vector MirDataItem core) as data_items)

;; optional-tier:
;;   0 = root data (globals, bytes, floats, sign bits; always emitted)
;;   1 = optional string descriptor (pruned in closed-ELF if unreferenced)
;;   2 = optional string literal bytes (pruned in closed-ELF if unreferenced)
(defstruct MirDataUnit
  (section MirSectionSpec)
  (optional-tier i64)
  (item-start i64)
  (item-len i64))

(import (vector.vector MirDataUnit core) as data_units)

;; Compact 16-byte typed x86-64 MIR instruction for direct binary emission.
;; Every opcode below is live-constructed by `compiler_x64_mir_leaf` and
;; live-encoded by `mir-emit-instr!`.
(define mir-op-mov-rr : i64
  0)
(define mir-op-mov-ri : i64
  1)
(define mir-op-mov-zx : i64
  2)
(define mir-op-mov-sx : i64
  3)
(define mir-op-load : i64
  4)
(define mir-op-store-r : i64
  5)
(define mir-op-store-i : i64
  6)
(define mir-op-lea-sym : i64
  7)
(define mir-op-lea-idx : i64
  8)
(define mir-op-alu-rr : i64
  9)
(define mir-op-alu-ri : i64
  10)
(define mir-op-imul-rr : i64
  11)
(define mir-op-imul-ri : i64
  12)
(define mir-op-shift-imm : i64
  13)
(define mir-op-shift-cl : i64
  14)
(define mir-op-neg : i64
  15)
(define mir-op-not : i64
  16)
(define mir-op-cmp-rr : i64
  17)
(define mir-op-cmp-ri : i64
  18)
(define mir-op-test-rr : i64
  19)
(define mir-op-test-ri : i64
  20)
(define mir-op-setcc : i64
  21)
(define mir-op-cmovcc : i64
  22)
(define mir-op-jmp : i64
  23)
(define mir-op-jcc : i64
  24)
(define mir-op-ret : i64
  25)
(define mir-op-load-sym : i64
  26)
(define mir-op-alu-rm : i64
  27)
(define mir-op-alu-rm-sym : i64
  28)
(define mir-op-cmp-mr : i64
  29)
(define mir-op-cmp-mi : i64
  30)
(define mir-op-xorps-zero : i64
  31)
(define mir-op-store-xmm : i64
  32)
(define mir-op-push-r : i64
  33)
(define mir-op-pop-r : i64
  34)
(define mir-op-leave : i64
  35)
(define mir-op-call-sym : i64
  36)
(define mir-op-jmp-sym : i64
  37)
(define mir-op-inc : i64
  38)
(define mir-op-dec : i64
  39)
(define mir-op-store-sym : i64
  40)
(define mir-op-test-mi : i64
  41)
(define mir-op-load-xmm : i64
  42)

;; `jmp *src1`.
(define mir-op-jmp-r : i64
  43)

;; Define symbol `imm` at this point of the instruction stream.
(define mir-op-label : i64
  44)

;; Name block `imm & 0xfffff` with symbol `imm >> 20` (no code).
(define mir-op-blk-label : i64
  45)

;; Table load `sym(,src2,1<<scale)`: `movl` (width 4) or `movswq` (width 2).
(define mir-op-load-sym-idx : i64
  46)

;; One-operand `src1` multiply/divide of %rax (cc: 0 mul, 1 imul, 2 div,
;; 3 idiv); writes %rax and %rdx.
(define mir-op-muldiv : i64
  47)

;; Sign-extend %rax into %rdx at `width` (cwd/cdq/cqto); dst is %rdx.
(define mir-op-cxt : i64
  48)

;; `jcc` (cc) to / definition of function-local label `imm`.
(define mir-op-jcc-local : i64
  49)
(define mir-op-local : i64
  50)

;; `imul sym(%rip), dst` (width 2, 4 or 8).
(define mir-op-imul-rm-sym : i64
  51)

;; Memory-destination ALU `cc` at `width` on `disp(src1,src2,scale)`: an
;; immediate packed as `mir-pack-disp-imm` (alu-mi), or register `dst` with
;; `imm` the displacement (alu-mr).
(define mir-op-alu-mi : i64
  52)
(define mir-op-alu-mr : i64
  53)

;; `ud2`: closes a Win64 body that ends in a noreturn call, so the call's
;; return address stays inside the function's `.pdata` range.
(define mir-op-ud2 : i64
  54)

;; Private, post-lowering call. Its immediate indexes anonymous assembler
;; labels, separate from every named function, extern and relocation.
(define mir-op-call-helper : i64
  55)
(define mir-op-bt : i64
  56)

;; `call *src1` and `call *disp(src1, src2, 1<<scale)`.
(define mir-op-call-r : i64
  57)
(define mir-op-call-m : i64
  58)

;; System / special instructions: cc 0 = syscall, 1 = cpuid, 2 = xgetbv.
(define mir-op-sys : i64
  59)

;; `rep stosq`: fills %rcx qwords at (%rdi) with %rax; writes %rcx and %rdi.
(define mir-op-rep-stosq : i64
  60)

;; Atomic memory-destination RMW at `width` (4 or 8) on `disp(src1,src2,scale)`
;; with register operand `dst`; cc: 0 = xchg (implicit lock), 1 = lock add,
;; 2 = lock xadd, 3 = lock cmpxchg (implicit %rax/%eax in/out).
(define mir-op-atomic : i64
  61)

;; Generalized scalar floating-point / scalar-helper opcode.
;; `cc` selects the sub-op (`mir-fp-*`), `width` is 4 (f32/32-bit) or
;; 8 (f64/64-bit), and `flags` selects sub-op variants and memory form.
(define mir-op-fp : i64
  62)

;; One past the last opcode (kept < 64 so every opcode fits in an i64 bitmask).
(define mir-op-count : i64
  63)

;; Sub-ops (`cc`) of `mir-op-fp`:
(define mir-fp-load : i64
  0)
(define mir-fp-store : i64
  1)
(define mir-fp-mov : i64
  2)
(define mir-fp-arith : i64
  3)
(define mir-fp-sqrt : i64
  4)
(define mir-fp-neg : i64
  5)
(define mir-fp-cmp : i64
  6)
(define mir-fp-cvt-ff : i64
  7)
(define mir-fp-cvt-i2f : i64
  8)
(define mir-fp-cvt-f2i : i64
  9)
(define mir-fp-g2x : i64
  10)

;; `dst` GP from XMM `src1`; width 4 with `mir-fp-vec-flag` is `pmovmskb`.
(define mir-fp-x2g : i64
  11)
(define mir-fp-logic : i64
  12)
(define mir-fp-minmax : i64
  13)
(define mir-fp-cmps : i64
  14)
(define mir-fp-bsr : i64
  15)
(define mir-fp-bts-ri : i64
  16)

;; 128-bit packed SSE2 register op `dst = dst op src1`; `flags` indexes
;; `mir-fp-vop-code`.
(define mir-fp-vop : i64
  17)

;; 128-bit packed SSE2 immediate op; `flags` indexes `mir-fp-vimm-code`.
;; Shuffles write `dst` from `src1`, shifts shift `dst` (`src1` = `dst`).
(define mir-fp-vimm : i64
  18)
(define mir-fp-subop-count : i64
  19)

;; `flags` of `mir-fp-load`, `mir-fp-store`, `mir-fp-mov` and `mir-fp-x2g` selecting the
;; whole 128-bit register: width 4 is the float domain (`movups`/`movaps`),
;; width 8 the integer domain (`movdqu`/`movdqa`).
(define mir-fp-vec-flag : i64
  2)

;; `mir-fp-vop` operations.
(define mir-vop-paddq : i64
  0)
(define mir-vop-psubq : i64
  1)
(define mir-vop-pmuludq : i64
  2)
(define mir-vop-pand : i64
  3)
(define mir-vop-pandn : i64
  4)
(define mir-vop-por : i64
  5)
(define mir-vop-pxor : i64
  6)
(define mir-vop-pcmpeqd : i64
  7)
(define mir-vop-punpcklqdq : i64
  8)
(define mir-vop-addps : i64
  9)
(define mir-vop-subps : i64
  10)
(define mir-vop-mulps : i64
  11)
(define mir-vop-divps : i64
  12)
(define mir-vop-sqrtps : i64
  13)
(define mir-vop-count : i64
  14)

;; AVX2 operations, VEX-encoded only (`mir-fp-vop-vex-code`).
(define mir-vop-vpbroadcastq : i64
  14)
(define mir-vop-vbroadcastss : i64
  15)
(define mir-vop-vpcmpeqq : i64
  16)
(define mir-vop-vpcmpgtq : i64
  17)
(define mir-vop-vpmaskmovq-load : i64
  18)
(define mir-vop-vpmaskmovq-store : i64
  19)
(define mir-vop-vmaskmovps-load : i64
  20)
(define mir-vop-vmaskmovps-store : i64
  21)
(define mir-vop-vzeroupper : i64
  22)

;; `dst = mask(imm) sign ? src2 : src1` per 64-bit lane (`/is4`, register
;; forms only).
(define mir-vop-vblendvpd : i64
  23)
(define mir-vop-vpunpckhqdq : i64
  24)
(define mir-vop-vex-count : i64
  25)

;; `width` of a VEX-encoded `mir-fp-vop` / `mir-fp-vimm` / 256-bit
;; load/store/mov: the YMM register, VEX.L = 1. Its three-operand register
;; form is `dst = src1 op src2` (`src1` in VEX.vvvv); a two-operand one reads
;; `src1`. `mir-vex-l0-flag` in `flags` selects the XMM form (VEX.L = 0).
(define mir-fp-vex-width : i64
  32)
(define mir-vex-l0-flag : i64
  64)

;; `flags` bit of a VEX `mir-fp-vop` whose last operand is memory
;; `imm(src1,src2,1<<(scale & 3))`; VEX.vvvv is then `(scale >> 3) & 15`.
(define mir-vop-mem-flag : i64
  128)

;; `flags` of a 256-bit load/store/mov: integer (`vmovdqu`) or float
;; (`vmovups`) domain.
(define mir-fp-vec-int-flag : i64
  2)
(define mir-fp-vec-float-flag : i64
  3)

;; `flags` bit of `mir-fp-g2x` / `mir-fp-x2g` selecting the VEX.128 `vmovq`.
(define mir-fp-vex-movq-flag : i64
  16)

;; `(two-operand << 24) | (W << 20) | (map << 16) | (pp << 8) | opcode` of the
;; VEX form of `mir-fp-vop` operation `k`, or -1.
(define (mir-fp-vop-vex-code [k : i64]) : i64
  (cond
    [(= k mir-vop-paddq) 0x101d4]
    [(= k mir-vop-psubq) 0x101fb]
    [(= k mir-vop-pmuludq) 0x101f4]
    [(= k mir-vop-pand) 0x101db]
    [(= k mir-vop-pandn) 0x101df]
    [(= k mir-vop-por) 0x101eb]
    [(= k mir-vop-pxor) 0x101ef]
    [(= k mir-vop-pcmpeqd) 0x10176]
    [(= k mir-vop-addps) 0x10058]
    [(= k mir-vop-subps) 0x1005c]
    [(= k mir-vop-mulps) 0x10059]
    [(= k mir-vop-sqrtps) 0x1010051]
    [(= k mir-vop-vpbroadcastq) 0x1020159]
    [(= k mir-vop-vbroadcastss) 0x1020118]
    [(= k mir-vop-vpcmpeqq) 0x20129]
    [(= k mir-vop-vpcmpgtq) 0x20137]
    [(= k mir-vop-vpmaskmovq-load) 0x12018c]
    [(= k mir-vop-vpmaskmovq-store) 0x12018e]
    [(= k mir-vop-vmaskmovps-load) 0x2012c]
    [(= k mir-vop-vmaskmovps-store) 0x2012e]
    [(= k mir-vop-vblendvpd) 0x3014b]
    [(= k mir-vop-vpunpckhqdq) 0x1016d]
    [else -1]))

;; Whether VEX `mir-fp-vop` operation `k` only has a memory form and reads
;; its `dst` register (a masked store's value).
(define (mir-vop-mask-store? [k : i64]) : bool
  (or (= k mir-vop-vpmaskmovq-store) (= k mir-vop-vmaskmovps-store)))

(define (mir-vop-mem-only? [k : i64]) : bool
  (or
    (= k mir-vop-vpmaskmovq-load)
    (= k mir-vop-vmaskmovps-load)
    (mir-vop-mask-store? k)))

;; `(pp << 8) | opcode` of 0F-map `mir-fp-vop` operation `k`, or -1.
(define (mir-fp-vop-code [k : i64]) : i64
  (cond
    [(= k mir-vop-paddq) 0x1d4]
    [(= k mir-vop-psubq) 0x1fb]
    [(= k mir-vop-pmuludq) 0x1f4]
    [(= k mir-vop-pand) 0x1db]
    [(= k mir-vop-pandn) 0x1df]
    [(= k mir-vop-por) 0x1eb]
    [(= k mir-vop-pxor) 0x1ef]
    [(= k mir-vop-pcmpeqd) 0x176]
    [(= k mir-vop-punpcklqdq) 0x16c]
    [(= k mir-vop-addps) 0x58]
    [(= k mir-vop-subps) 0x5c]
    [(= k mir-vop-mulps) 0x59]
    [(= k mir-vop-divps) 0x5e]
    [(= k mir-vop-sqrtps) 0x51]
    [else -1]))

;; `mir-fp-vimm` operations.
(define mir-vimm-pshufd : i64
  0)
(define mir-vimm-shufps : i64
  1)
(define mir-vimm-psrlq : i64
  2)
(define mir-vimm-psllq : i64
  3)
(define mir-vimm-psrldq : i64
  4)
(define mir-vimm-pslld : i64
  5)
(define mir-vimm-psrad : i64
  6)
(define mir-vimm-count : i64
  7)

;; `(pp << 16) | (digit << 8) | opcode` of `mir-fp-vimm` operation `k`, with
;; digit 8 for a `/r` form, or -1.
(define (mir-fp-vimm-code [k : i64]) : i64
  (cond
    [(= k mir-vimm-pshufd) 0x10870]
    [(= k mir-vimm-shufps) 0x8c6]
    [(= k mir-vimm-psrlq) 0x10273]
    [(= k mir-vimm-psllq) 0x10673]
    [(= k mir-vimm-psrldq) 0x10373]
    [(= k mir-vimm-pslld) 0x10672]
    [(= k mir-vimm-psrad) 0x10472]
    [else -1]))

;; `mir-fp-vimm` operations with a VEX form (`mir-fp-vex-width`): the shifts
;; but `vpsrad` (`dst` in VEX.vvvv, `src1` the shifted register) and `vpshufd`.
(define (mir-fp-vimm-vex? [k : i64]) : bool
  (and (>= (mir-fp-vimm-code k) 0) (!= k mir-vimm-shufps) (!= k mir-vimm-psrad)))

;; VEX-only `mir-fp-vimm` operations: `vextracti128 $imm, %ymm(src1),
;; %xmm(dst)`, the byte shift `vpslldq` (`dst` in VEX.vvvv), `vpermq $imm,
;; %ymm(src1), %ymm(dst)` and `vperm2i128 $imm, %ymm(src1), %ymm(src2),
;; %ymm(dst)` (`src2` in VEX.vvvv).
(define mir-vimm-vextracti128 : i64
  7)
(define mir-vimm-pslldq : i64
  8)
(define mir-vimm-vpermq : i64
  9)
(define mir-vimm-vperm2i128 : i64
  10)
(define mir-vimm-vex-count : i64
  11)

;; `width` of an EVEX-encoded AVX-512 `mir-op-fp` (512-bit ZMM, EVEX.L'L =
;; 2), plus `mask-k + 8 * zeroing` for an opmask-predicated one: `width` 64
;; to 79.
(define mir-fp-evex-width : i64
  64)

(define (mir-fp-evex? [width : i64]) : bool
  (and (>= width mir-fp-evex-width) (< width (+ mir-fp-evex-width 16))))

;; AVX-512 `mir-fp-vop` operations beside the VEX kinds that also have an
;; EVEX form (`mir-fp-vop-evex-code`). `vpbroadcastq-gp` reads 64-bit GP
;; `src1`; `vpcmpeqq-k` (`vpcmpq $0`) writes opmask `dst`; the opmask ops
;; (VEX encoded) `kandw dst = src1 & src2`, `kmovw` from 32-bit GP `src1`
;; and between opmasks read and write opmask registers only.
(define mir-vop-vpmullq : i64
  25)
(define mir-vop-vpbroadcastq-gp : i64
  26)
(define mir-vop-vpcmpeqq-k : i64
  27)
(define mir-vop-kandw : i64
  28)
(define mir-vop-kmovw-g2k : i64
  29)
(define mir-vop-kmovw-k2k : i64
  30)
(define mir-vop-evex-count : i64
  31)

;; AVX-512 `mir-fp-vimm` operations: `valignq $imm, %zmm(src2), %zmm(src1),
;; %zmm(dst)` (`src1` in EVEX.vvvv) and `vextracti64x4 $imm, %zmm(src1),
;; %ymm(dst)`.
(define mir-vimm-valignq : i64
  11)
(define mir-vimm-vextracti64x4 : i64
  12)
(define mir-vimm-evex-count : i64
  13)

;; Whether EVEX `mir-fp-vop` operation `k` writes an opmask `dst`.
(define (mir-vop-k-dst? [k : i64]) : bool
  (or
    (= k mir-vop-vpcmpeqq-k)
    (= k mir-vop-kandw)
    (= k mir-vop-kmovw-g2k)
    (= k mir-vop-kmovw-k2k)))

;; `(disp8 scale log2 << 28) | (two-operand << 24) | (W << 20) | (map << 16)
;; | (pp << 8) | opcode` of the EVEX.512 form of `mir-fp-vop` operation `k`,
;; or -1. The scale is the full 64 bytes but for the broadcasts' element.
(define (mir-fp-vop-evex-code [k : i64]) : i64
  (cond
    [(= k mir-vop-paddq) 0x601101d4]
    [(= k mir-vop-psubq) 0x601101fb]
    [(= k mir-vop-pand) 0x601101db]
    [(= k mir-vop-pandn) 0x601101df]
    [(= k mir-vop-por) 0x601101eb]
    [(= k mir-vop-pxor) 0x600101ef]
    [(= k mir-vop-addps) 0x60010058]
    [(= k mir-vop-subps) 0x6001005c]
    [(= k mir-vop-mulps) 0x60010059]
    [(= k mir-vop-sqrtps) 0x61010051]
    [(= k mir-vop-vpbroadcastq) 0x31120159]
    [(= k mir-vop-vbroadcastss) 0x21020118]
    [(= k mir-vop-vpmullq) 0x60120140]
    [(= k mir-vop-vpbroadcastq-gp) 0x6112017c]
    [(= k mir-vop-vpcmpeqq-k) 0x6013011f]
    [else -1]))

;; Unconditional local jump pseudo-cc for `mir-op-jcc-local`.
(define mir-cc-jmp-local : i64
  16)
(define mir-alu-add : i64
  0)
(define mir-alu-sub : i64
  1)
(define mir-alu-and : i64
  2)
(define mir-alu-or : i64
  3)
(define mir-alu-xor : i64
  4)
(define mir-alu-adc : i64
  5)
(define mir-alu-imul : i64
  6)
(define mir-alu-sbb : i64
  7)
(define mir-shift-shl : i64
  0)
(define mir-shift-shr : i64
  1)
(define mir-shift-sar : i64
  2)
(define mir-shift-ror : i64
  3)
(define mir-no-reg : i64
  255)

;; `src1` of the operand `sym+off(%rip)`: the high half of `imm` is the symbol's
;; index plus one, which no disp32 check takes for a displacement. The low half
;; is `off`, or the immediate of an instruction that has one: `scale` is then
;; `off` / 8.
(define mir-rip-reg : i64
  254)

(defstruct MirInstr
  (op u8)
  (width u8)
  (cc u8)
  (dst u8)
  (src1 u8)
  (src2 u8)
  (scale u8)
  (flags u8)
  (imm i64))

(import (vector.vector MirInstr core) as mir_instrs)
(import (vector.vector mir_instrs.Vec core) as mir_instr_chunks)
(import (vector.vector i64 core) as mir_i64s)
(import (vector.vector String core) as mir_strings)

;; One located runtime abort site, in the order of the function's `call-sym`
;; instructions flagged 1, whose return address is the row's pc. `kind` is the
;; handler bit (1 bounds, 2 div); `path` names the source-path string `text`.
(defstruct MirAbortRow
  (kind i64)
  (loc i64)
  (path String)
  (text String))

(import (vector.vector MirAbortRow core) as mir_rows)

(defstruct MirFunctionUnit
  (symbol String)
  (readable-symbol String)
  (helper i64)
  (function-section bool)
  (cold? bool)
  (align i64)
  (instr-start i64)
  (instr-len i64)
  (block-start i64)
  (block-count i64)
  (seh-push-count i64)
  (seh-stack-alloc i64)
  ;; In instructions from its block.
  (seh-prolog-end i64)
  (seh-at i64)
  (row-start i64)
  (row-count i64)
  (debug-fn i64)
  ;; `movq` (src * 16 + dst) that runs on into the body, named for the text
  ;; calls that take it, or no name.
  (entry String)
  (entry-move i64)
  (optional bool)
  ;; Constant-time (crypto) code: size passes leave its shape alone.
  (crypto? bool))

(import (vector.vector MirFunctionUnit core) as mir_fn_units)

;; One function that fell back from typed MIR to the legacy text backend.
(defstruct MirFallbackEntry
  (symbol String)
  (reason String))

(import (vector.vector MirFallbackEntry core) as mir_fallbacks)

(defstruct MirDataSinkData
  (home-arena i64)
  (coff bool)
  (prune-optional-literals bool)
  (has-default-data-global bool)
  (raw-bytes buf.ByteBufBuilder)
  (items data_items.Vec)
  (units data_units.Vec)
  (fn-instrs mir_instrs.Vec)
  (fn-instr-chunk-arena i64)
  (fn-instr-chunks mir_instr_chunks.Vec)
  (fn-instr-count i64)
  (fn-block-starts mir_i64s.Vec)
  (fn-block-labels mir_i64s.Vec)
  (fn-syms mir_strings.Vec)
  (fn-units mir_fn_units.Vec)
  (fn-fallbacks mir_fallbacks.Vec)
  (fn-rows mir_rows.Vec)
  (fn-fold mir_i64s.Vec)
  (fn-tail mir_i64s.Vec)
  (abort-kinds i64)
  (label-base i64)
  (pruned bool)
  (cold-syms sym_map.Map)
  (abort-thunks sym_map.Map)
  (lit-syms sym_map.Map)
  (lit-unit-index i64)
  (debug mir_dbg.MirDebugSinkHandle))

(defstruct MirDataSinkHandle
  (address i64))

(defstruct MirObjectUnit
  (coff bool)
  (prune-optional-literals bool)
  (cold-text bool)
  (legacy-asm String)
  (raw-bytes buf.ByteBufBuilder)
  (items data_items.Vec)
  (units data_units.Vec)
  (fn-instrs mir_instrs.Vec)
  (fn-block-starts mir_i64s.Vec)
  (fn-block-labels mir_i64s.Vec)
  (fn-syms mir_strings.Vec)
  (fn-units mir_fn_units.Vec)
  (fn-fallbacks mir_fallbacks.Vec)
  (fn-rows mir_rows.Vec)
  (fn-fold mir_i64s.Vec)
  (fn-tail mir_i64s.Vec)
  (debug mir_dbg.MirDebugUnit))

;; Exact relaxed emitted code bytes per MIR function unit in `MirObjectUnit`.
(defstruct MirObjectCodeMetrics
  (valid bool)
  (error String)
  (fn-code-bytes (__tl_dyn-array i64))
  (total-code-bytes i64))

(defenum ResultMirObjectUnit
  (:must-use)
  (Ok MirObjectUnit)
  (Err (Box compiler_diagnostic.CompilerDiagnostic)))

(defenum ResultMirObjectEmit
  (:must-use)
  (Ok MirObjectUnit)
  (Err String))

(defenum ResultMirObjectWrite
  (:must-use)
  (Ok)
  (Err String))

(define (clone-result-mir-object-write [value : (& ResultMirObjectWrite)]) : ResultMirObjectWrite
  (match value
    [(Ok) (Ok)]
    [(Err message) (Err (string.copy message))]))

(define (mir-data-sink-ptr [handle : MirDataSinkHandle]) : (MutPtr
    MirDataSinkData)
  (unsafe
    (int->ptr (cast handle.address : u64) : (MutPtr MirDataSinkData))))

(define (mir-data-sink-from-address [address : i64]) : MirDataSinkHandle
  (MirDataSinkHandle address))

(define (mir-data-sink-new [coff : bool] [prune-optional-literals : bool]) : MirDataSinkHandle
  (let
    [home : i64 (arena.raw-handle (arena.current))]
    [cell : (__tl_dyn-array MirDataSinkData)
      (__tl_make-array MirDataSinkData 1)]
    (set!
      (array-ref cell 0)
      (MirDataSinkData
        home
        coff
        prune-optional-literals
        false
        (buf.byte-buf-builder-with-capacity 4096)
        (data_items.new)
        (data_units.new)
        (mir_instrs.new)
        0
        (mir_instr_chunks.new)
        0
        (mir_i64s.new)
        (mir_i64s.new)
        (mir_strings.new)
        (mir_fn_units.new)
        (mir_fallbacks.new)
        (mir_rows.new)
        (mir_i64s.new)
        (mir_i64s.new)
        0
        0
        false
        (sym_map.with-capacity 8)
        (sym_map.with-capacity 8)
        (sym_map.with-capacity 16)
        -1
        (mir_dbg.mir-debug-sink-new home)))
    (MirDataSinkHandle
      (cast
        (unsafe
          (ptr->int (ptr-cast (__tl_array-data cell) : (Ptr MirDataSinkData))))
        : i64))))

(define (mir-data-sink-new-for-backend-state
  [backend-state : be_state.CompilerBackendState]
  [target : be_state.CompilerBackendTarget]) : MirDataSinkHandle
  (mir-data-sink-new
    (be_state.compiler-backend-target-coff? target)
    (and
      (be_state.compiler-backend-state-closed-executable? backend-state)
      (be_state.compiler-backend-target-elf? target)
      (not (be_state.compiler-backend-state-archive-runtime? backend-state)))))

(define (mir-data-sink-attach!
  [backend-state : be_state.CompilerBackendState]
  [target : be_state.CompilerBackendTarget]) : MirDataSinkHandle
  (let
    [sink : MirDataSinkHandle
      (mir-data-sink-new-for-backend-state backend-state target)]
    (be_state.compiler-backend-state-set-mir-data-sink-address!
      backend-state
      sink.address)
    sink))

(define (mir-data-sink-chunk-capacity [chunk-index : i64]) : i64
  (cond
    [(= chunk-index 0) 1024]
    [(= chunk-index 1) 4096]
    [(= chunk-index 2) 16384]
    [else 65536]))

(define (mir-data-sink-destroy-chunks! [ptr : (MutPtr MirDataSinkData)]) : unit
  (unsafe
    (let
      [chunk-arena : i64 (deref ptr).fn-instr-chunk-arena]
      (when
        (!= chunk-arena 0)
        (set! (deref ptr).fn-instr-chunk-arena 0)
        (set! (deref ptr).fn-instr-count 0)
        (set!
          (deref ptr).fn-instr-chunks
          (in-arena (mir-data-sink-home-arena ptr) (mir_instr_chunks.new)))
        ;; lint-allow: raw-arena-op
        (arena.tl_arena_destroy chunk-arena)))))

;; Materialize chunked instruction buffers into one exact-sized `fn-instrs`
;; vector in `home-arena` and immediately destroy the temporary chunk arena so
;; large compilations avoid 2x vector doubling waste in `mir-arena`.
(define (mir-data-sink-materialize-instrs! [ptr : (MutPtr MirDataSinkData)]) : unit
  (unsafe
    (let
      [total : i64 (deref ptr).fn-instr-count]
      (when (= total 0) (mir-data-sink-destroy-chunks! ptr) (return unit))
      (let
        [chunks : mir_instr_chunks.Vec (deref ptr).fn-instr-chunks]
        [dst : mir_instrs.Vec
          (in-arena
            (mir-data-sink-home-arena ptr)
            (mir_instrs.with-capacity total))]
        [wp : i64 0]
        (for [c (iterator.range 0 chunks.len)]
          (let
            [chunk (& (array-ref chunks.slots c))]
            (for [i (iterator.range 0 chunk.len)]
              (set! (array-ref dst.slots wp) (array-ref chunk.slots i))
              (+= wp 1))))
        (set! dst.len wp)
        (set! (deref ptr).fn-instrs dst)
        (mir-data-sink-destroy-chunks! ptr)))))

(define (mir-data-sink-detach-and-finish
  [backend-state : be_state.CompilerBackendState]
  [sink : MirDataSinkHandle]
  [emitted : be_state.ResultCompilerBackendBuffer]) : ResultMirObjectUnit
  (be_state.compiler-backend-state-set-mir-data-sink-address! backend-state 0)
  (match emitted
    [(Ok legacy-buf)
      (let
        [policy
          (be_state.compiler-backend-state-emission-target-policy backend-state)]
        [out (mir-data-sink-finish sink legacy-buf)]
        (set!
          out.cold-text
          (and
            policy.linux
            (not policy.shared-object)
            (be_state.compiler-backend-state-closed-executable? backend-state)
            (be_state.compiler-backend-state-absolute-switch-ok? backend-state)
            (not
              (be_state.compiler-backend-state-function-sections?
                backend-state
                policy.target))
            (not (be_state.compiler-backend-state-debug-info? backend-state))
            (not
              (be_state.compiler-backend-state-optimize-for-size? backend-state))))
        (Ok out))]
    [(Err diagnostic)
      (mir-data-sink-destroy-chunks! (mir-data-sink-ptr sink))
      (Err diagnostic)]))

(define (mir-data-sink-home-arena [ptr : (MutPtr MirDataSinkData)]) : arena.Arena
  (unsafe
    (arena.from-raw-handle (deref ptr).home-arena)))

(define (mir-data-sink-raw-len [handle : MirDataSinkHandle]) : i64
  (unsafe
    (deref (mir-data-sink-ptr handle)).raw-bytes.len))

(define (mir-data-sink-debug [handle : MirDataSinkHandle]) : mir_dbg.MirDebugSinkHandle
  (unsafe
    (deref (mir-data-sink-ptr handle)).debug))

(define (mir-sink-record-fallback!
  [handle : MirDataSinkHandle]
  [symbol : (& str)]
  [reason : (& str)]) : unit
  (when (= handle.address 0) (return unit))
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [home : arena.Arena (mir-data-sink-home-arena ptr)]
    (in-arena
      home
      (unsafe
        (let
          [fallbacks : mir_fallbacks.Vec (deref ptr).fn-fallbacks]
          (mir_fallbacks.push-ref!
            (&mut fallbacks)
            (MirFallbackEntry (string.copy symbol) (string.copy reason)))
          (set! (deref ptr).fn-fallbacks fallbacks))))))

(define (mir-data-sink-append-raw-str-range!
  [handle : MirDataSinkHandle]
  [text : (& str)]
  [start : i64]
  [count : i64]) : i64
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [home : arena.Arena (mir-data-sink-home-arena ptr)]
    (in-arena
      home
      (unsafe
        (let
          [raw : buf.ByteBufBuilder (deref ptr).raw-bytes]
          [offset : i64 raw.len]
          (when
            (> count 0)
            (buf.byte-buf-builder-reserve (&mut raw) count)
            (string.str-copy-bytes-into
              (ptr-offset (string-data text) start)
              (ptr-cast (__tl_array-data raw.slots) : (MutPtr u8))
              offset
              count)
            (set! raw.len (+ offset count))
            (set! (deref ptr).raw-bytes raw))
          offset)))))

(define (mir-data-sink-append-raw-str!
  [handle : MirDataSinkHandle]
  [text : (& str)]) : i64
  (mir-data-sink-append-raw-str-range!
    handle
    text
    0
    (string.string-length text)))

(define (mir-data-sink-begin-unit [handle : MirDataSinkHandle]) : i64
  (unsafe
    (deref (mir-data-sink-ptr handle)).items.len))

(define (mir-data-sink-push-item-in-home!
  [ptr : (MutPtr MirDataSinkData)]
  [item : MirDataItem]) : unit
  (unsafe
    (let
      [items : data_items.Vec (deref ptr).items]
      (data_items.push-ref! (&mut items) item)
      (set! (deref ptr).items items))))

(define (mir-data-sink-push-align!
  [handle : MirDataSinkHandle]
  [alignment : i64]) : unit
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [home : arena.Arena (mir-data-sink-home-arena ptr)]
    (in-arena home (mir-data-sink-push-item-in-home! ptr (Align alignment)))))

(define (mir-data-sink-push-label!
  [handle : MirDataSinkHandle]
  [name : (& str)]) : unit
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [home : arena.Arena (mir-data-sink-home-arena ptr)]
    (in-arena
      home
      (mir-data-sink-push-item-in-home! ptr (Label (string.copy name))))))

(define (mir-data-sink-push-alias!
  [handle : MirDataSinkHandle]
  [alias-name : (& str)]
  [base-name : (& str)]
  [offset : i64]) : unit
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [home : arena.Arena (mir-data-sink-home-arena ptr)]
    (in-arena
      home
      (mir-data-sink-push-item-in-home!
        ptr
        (Alias (string.copy alias-name) (string.copy base-name) offset)))))

(define (mir-data-sink-push-global!
  [handle : MirDataSinkHandle]
  [name : (& str)]) : unit
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [home : arena.Arena (mir-data-sink-home-arena ptr)]
    (in-arena
      home
      (mir-data-sink-push-item-in-home! ptr (Global (string.copy name))))))

(define (mir-data-sink-push-type-object!
  [handle : MirDataSinkHandle]
  [name : (& str)]) : unit
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [home : arena.Arena (mir-data-sink-home-arena ptr)]
    (in-arena
      home
      (mir-data-sink-push-item-in-home! ptr (TypeObject (string.copy name))))))

(define (mir-data-sink-push-common!
  [handle : MirDataSinkHandle]
  [name : (& str)]
  [size : i64]
  [alignment : i64]) : unit
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [home : arena.Arena (mir-data-sink-home-arena ptr)]
    (in-arena
      home
      (mir-data-sink-push-item-in-home!
        ptr
        (Common (string.copy name) size alignment)))))

(define (mir-data-sink-push-bytes!
  [handle : MirDataSinkHandle]
  [raw-start : i64]
  [raw-len : i64]) : unit
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [home : arena.Arena (mir-data-sink-home-arena ptr)]
    (in-arena
      home
      (mir-data-sink-push-item-in-home! ptr (Bytes raw-start raw-len)))))

(define (mir-data-sink-push-zero! [handle : MirDataSinkHandle] [size : i64]) : unit
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [home : arena.Arena (mir-data-sink-home-arena ptr)]
    (in-arena home (mir-data-sink-push-item-in-home! ptr (Zero size)))))

(define (mir-data-sink-push-word-const!
  [handle : MirDataSinkHandle]
  [value : i64]
  [width : i64]) : unit
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [home : arena.Arena (mir-data-sink-home-arena ptr)]
    (in-arena
      home
      (mir-data-sink-push-item-in-home! ptr (WordConst value width)))))

(define (mir-int-lit-label [v : i64]) : String
  (let
    [hex (buf.byte-buf-builder-with-capacity 16)]
    [shift : i64 56]
    (while (>= shift 0)
      (mir-win64-push-hex! (&mut hex) (bit-and (shr v shift) 0xff))
      (-= shift 8))
    (str_cat.str-cat ".L_tl_lit_" (buf.byte-buf-builder-finish-string (& hex)))))

(define (mir-data-sink-int-literal! [handle : MirDataSinkHandle] [v : i64]) : String
  (let
    [label : String (mir-int-lit-label v)]
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [present? : bool
      (unsafe
        (let
          [ls : sym_map.Map (deref ptr).lit-syms]
          (!= (sym_map.get-value-or (& ls) v 0) 0)))]
    (unless
      present?
      (let
        [home : arena.Arena (mir-data-sink-home-arena ptr)]
        (in-arena
          home
          (unsafe
            (let
              [ls : sym_map.Map (deref ptr).lit-syms]
              [items : data_items.Vec (deref ptr).items]
              [units : data_units.Vec (deref ptr).units]
              [u-idx : i64 (deref ptr).lit-unit-index]
              [extend? : bool
                (and
                  (>= u-idx 0)
                  (= u-idx (- units.len 1))
                  (=
                    (+
                      (array-ref units.slots u-idx).item-start
                      (array-ref units.slots u-idx).item-len)
                    items.len))]
              (sym_map.insert-ref! (&mut ls) v 1)
              (set! (deref ptr).lit-syms ls)
              (if extend?
                (begin
                  (data_items.push-ref!
                    (&mut items)
                    (Label (string.copy (& label))))
                  (data_items.push-ref! (&mut items) (WordConst v 8))
                  (set!
                    (array-ref units.slots u-idx).item-len
                    (+ (array-ref units.slots u-idx).item-len 2)))
                (let
                  [item-start : i64 items.len]
                  (data_items.push-ref! (&mut items) (Align 8))
                  (data_items.push-ref!
                    (&mut items)
                    (Label (string.copy (& label))))
                  (data_items.push-ref! (&mut items) (WordConst v 8))
                  (data_units.push-ref!
                    (&mut units)
                    (MirDataUnit (Rodata) 0 item-start 3))
                  (set! (deref ptr).lit-unit-index (- units.len 1))))
              (set! (deref ptr).items items)
              (set! (deref ptr).units units))))))
    label))

(define (mir-data-sink-push-word-symbol!
  [handle : MirDataSinkHandle]
  [name : (& str)]
  [addend : i64]
  [width : i64]) : unit
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [home : arena.Arena (mir-data-sink-home-arena ptr)]
    (in-arena
      home
      (mir-data-sink-push-item-in-home!
        ptr
        (WordSymbol (string.copy name) addend width)))))

(define (mir-data-sink-end-unit!
  [handle : MirDataSinkHandle]
  [section : (& MirSectionSpec)]
  [optional-tier : i64]
  [item-start : i64]) : unit
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [home : arena.Arena (mir-data-sink-home-arena ptr)]
    [count : i64
      (-
        (unsafe
          (deref ptr).items.len)
        item-start)]
    (when
      (> count 0)
      (in-arena
        home
        (let
          [copied-section : MirSectionSpec
            (match section
              [(Data) (Data)]
              [(Rodata) (Rodata)]
              [(ElfSectionedRodata name)
                (ElfSectionedRodata (string.copy name))]
              [(ElfSectionedData name) (ElfSectionedData (string.copy name))]
              [(ElfSectionedBss name) (ElfSectionedBss (string.copy name))]
              [(CoffComdatRdata key) (CoffComdatRdata (string.copy key))]
              [(CoffComdatData key) (CoffComdatData (string.copy key))]
              [(CoffComdatBss key) (CoffComdatBss (string.copy key))]
              [(NoSection) (NoSection)])]
          (unsafe
            (let
              [units : data_units.Vec (deref ptr).units]
              (data_units.push-ref!
                (&mut units)
                (MirDataUnit copied-section optional-tier item-start count))
              (set! (deref ptr).units units))))))))

(define (mir-data-sink-take-default-data-global-first!
  [handle : MirDataSinkHandle]) : bool
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    (unsafe
      (if (deref ptr).has-default-data-global
        false
        (begin
          (set! (deref ptr).has-default-data-global true)
          true)))))

(defstruct MirFnBuilder
  (instrs mir_instrs.Vec)
  (block-starts mir_i64s.Vec)
  (block-labels mir_i64s.Vec)
  (syms mir_strings.Vec)
  (rows mir_rows.Vec)
  (seh-push-count i64)
  (seh-stack-alloc i64)
  (seh-prolog-end i64)
  (seh-at i64)
  (labels i64)
  (thunk-keys mir_strings.Vec)
  (thunk-bodies mir_strings.Vec)
  (locs mir_i64s.Vec)
  (debug-fn i64)
  (optional bool)
  (readable-symbol String)
  (crypto? bool)
  ;; The function writes YMM registers: every call it makes clears their
  ;; upper halves first (`mir-fn-builder-push-instr!`).
  (vzeroupper? bool))

(define (mir-fn-builder-new) : MirFnBuilder
  (mir-fn-builder-with-capacity 4))

;; A builder sized for `capacity` instructions up front, so lowering a whole
;; function does not regrow and recopy its instruction vector.
(define (mir-fn-builder-with-capacity [capacity : i64]) : MirFnBuilder
  (MirFnBuilder
    (mir_instrs.with-capacity capacity)
    (mir_i64s.new)
    (mir_i64s.new)
    (mir_strings.new)
    (mir_rows.new)
    -1
    0
    0
    0
    0
    (mir_strings.new)
    (mir_strings.new)
    (mir_i64s.new)
    -1
    false
    ""
    false
    false))

;; Queue a copy thunk for registration when the function commits.
(define (mir-fn-builder-add-thunk!
  [b : (&mut MirFnBuilder)]
  [key : (& str)]
  [body : (& str)]) : unit
  (mir_strings.push-ref! (&mut b.thunk-keys) (string.copy key))
  (mir_strings.push-ref! (&mut b.thunk-bodies) (string.copy body)))

;; A fresh function-local label id: a counter, never an instruction index,
;; since block compaction moves instructions after a label is taken.
(define (mir-fn-builder-new-label! [b : (&mut MirFnBuilder)]) : i64
  (let
    [k : i64 b.labels]
    (set! b.labels (+ k 1))
    k))

;; Encode `(ir-label, cold?)` into a positive i64 (`0` means unnamed, so
;; label id 0 — typically `"entry"` — encodes as 2 or 3).
(define (mir-encode-block-label [ir-lbl : i64] [cold? : bool]) : i64
  (if (< ir-lbl 0)
    0
    (+
      (shl (+ ir-lbl 1) 1)
      (if cold?
        1
        0))))

;; Record an encoded IR block label for block `blk` (`0` for unnamed).
;; Zero-cost when never called.
(define (mir-fn-builder-set-block-label!
  [b : (&mut MirFnBuilder)]
  [blk : i64]
  [encoded : i64]) : unit
  (when
    (>= blk 0)
    (while (<= b.block-labels.len blk)
      (mir_i64s.push-ref! (&mut b.block-labels) 0))
    (set! (array-ref b.block-labels.slots blk) encoded)))

;; Attach an abort row to the `call` just pushed.
(define (mir-fn-builder-add-abort-row!
  [b : (&mut MirFnBuilder)]
  [kind : i64]
  [loc : i64]
  [path : (& str)]
  [text : (& str)]) : unit
  (set! (array-ref b.instrs.slots (- b.instrs.len 1)).flags (cast 1 : u8))
  (mir_rows.push-ref!
    (&mut b.rows)
    (MirAbortRow kind loc (string.copy path) (string.copy text))))

;; The block just begun opens with the prologue, now emitted: it starts the
;; unwind range.
(define (mir-fn-builder-set-seh!
  [b : (&mut MirFnBuilder)]
  [push-count : i64]
  [stack-alloc : i64]
  [prolog-end : i64]) : unit
  (let
    [at : i64 (- b.block-starts.len 1)]
    (set! b.seh-at at)
    (set! b.seh-push-count push-count)
    (set! b.seh-stack-alloc stack-alloc)
    (set! b.seh-prolog-end (- prolog-end (array-ref b.block-starts.slots at)))))

;; Whether only jumps enter block `b` of `fu`: what comes before it leaves, or
;; jumps elsewhere.
(define (mir-block-jumped-to?
  [instrs : (& mir_instrs.Vec)]
  [blocks : (& mir_i64s.Vec)]
  [fu : (& MirFunctionUnit)]
  [b : i64]) : bool
  (let
    [lo : i64 (array-ref blocks.slots (+ fu.block-start b))]
    (and
      (> lo fu.instr-start)
      (let
        [ins : MirInstr (array-ref instrs.slots (- lo 1))]
        [op : i64 (cast ins.op : i64)]
        (or
          (= op mir-op-ret)
          (= op mir-op-jmp-sym)
          (= op mir-op-jmp-r)
          (= op mir-op-ud2)
          (and
            (= op mir-op-jmp)
            (!= (array-ref blocks.slots (+ fu.block-start ins.imm)) lo)))))))

;; The shared-tail anchor that stands for all of block `b`, or -1: the plan
;; cuts the block at its start and lets its labels move (anchor mark 2), and
;; only jumps enter it.
(define (mir-rebound-anchor
  [object-unit : (& MirObjectUnit)]
  [fu : (& MirFunctionUnit)]
  [b : i64]) : i64
  (let
    [k : i64 (array-ref object-unit.fn-block-starts.slots (+ fu.block-start b))]
    [at : i64
      (if (and
        (< k object-unit.fn-tail.len)
        (< k (+ fu.instr-start fu.instr-len)))
        (- -2 (array-ref object-unit.fn-tail.slots k))
        -1)]
    (if (and
      (>= at 0)
      (= (array-ref object-unit.fn-tail.slots at) 2)
      (mir-block-jumped-to?
        (& object-unit.fn-instrs)
        (& object-unit.fn-block-starts)
        fu
        b))
      at
      -1)))

;; The first block of the unwind range that block `b` of `fu` lies in, or -1
;; ahead of the prologue.
(define (mir-seh-range [fu : (& MirFunctionUnit)] [b : i64]) : i64
  (if (>= b fu.seh-at)
    fu.seh-at
    -1))

(define (mir-fn-builder-push-vzeroupper! [b : (&mut MirFnBuilder)]) : unit
  (mir_instrs.push-ref!
    (&mut b.instrs)
    (MirInstr
      (cast mir-op-fp : u8)
      (cast mir-fp-vex-width : u8)
      (cast mir-fp-vop : u8)
      0
      0
      0
      0
      (cast mir-vop-vzeroupper : u8)
      0)))

(define (mir-fn-builder-push-instr!
  [b : (&mut MirFnBuilder)]
  [op : i64]
  [width : i64]
  [cc : i64]
  [dst : i64]
  [src1 : i64]
  [src2 : i64]
  [scale : i64]
  [flags : i64]
  [imm : i64]) : unit
  (when
    (and
      b.vzeroupper?
      (or (= op mir-op-call-sym) (= op mir-op-call-r) (= op mir-op-call-m)))
    (mir-fn-builder-push-vzeroupper! b))
  (mir_instrs.push-ref!
    (&mut b.instrs)
    (MirInstr
      (cast op : u8)
      (cast width : u8)
      (cast cc : u8)
      (cast dst : u8)
      (cast src1 : u8)
      (cast src2 : u8)
      (cast scale : u8)
      (cast flags : u8)
      imm)))

(define (mir-branch [op : i64] [cc : i64] [imm : i64]) : MirInstr
  (MirInstr
    (cast op : u8)
    (cast 0 : u8)
    (cast cc : u8)
    (cast 0 : u8)
    (cast 0 : u8)
    (cast 0 : u8)
    (cast 0 : u8)
    (cast 0 : u8)
    imm))

(define (mir-fn-builder-begin-block! [b : (&mut MirFnBuilder)]) : unit
  (mir_i64s.push-ref! (&mut b.block-starts) b.instrs.len))

;; --debug line rows: (instruction index, packed location) pairs, one per
;; location change; a later location at the same index replaces it.
(define (mir-fn-builder-note-loc! [b : (&mut MirFnBuilder)] [packed : i64]) : unit
  (let
    [n : i64 b.locs.len]
    (cond
      ;; The line before the home row still holds after it.
      [(and
          (> n 2)
          (= (array-ref b.locs.slots (- n 1)) mir_dbg.mir-debug-loc-home)
          (= (array-ref b.locs.slots (- n 3)) packed))
        unit]
      [(= packed 0) unit]
      [(and (> n 0) (= (array-ref b.locs.slots (- n 1)) packed)) unit]
      [(and (> n 0) (= b.instrs.len 0) (= (array-ref b.locs.slots (- n 2)) 0))
        (set! (array-ref b.locs.slots (- n 1)) packed)]
      [else
        (mir_i64s.push-ref! (&mut b.locs) b.instrs.len)
        (mir_i64s.push-ref! (&mut b.locs) packed)])))

;; Whether the last row, noted since the row list had length `mark`, still
;; waits for its first instruction.
(define (mir-fn-builder-loc-open? [b : (& MirFnBuilder)] [mark : i64]) : bool
  (let
    [n : i64 b.locs.len]
    (and
      (> n mark)
      (= (array-ref b.locs.slots (- n 2)) b.instrs.len)
      (!= (array-ref b.locs.slots (- n 1)) mir_dbg.mir-debug-loc-home))))

;; Give the code from instruction `at` on, noted as `from` or not at all since
;; the last row, the location `packed`.
(define (mir-fn-builder-relocate!
  [b : (&mut MirFnBuilder)]
  [at : i64]
  [from : i64]
  [packed : i64]) : unit
  (let
    [n : i64 b.locs.len]
    (cond
      [(<= b.instrs.len at) unit]
      [(or
        (= n 0)
        (< (array-ref b.locs.slots (- n 2)) at)
        (= (array-ref b.locs.slots (- n 1)) mir_dbg.mir-debug-loc-home))
        (mir_i64s.push-ref! (&mut b.locs) at)
        (mir_i64s.push-ref! (&mut b.locs) packed)]
      [(= (array-ref b.locs.slots (- n 1)) from)
        (set! (array-ref b.locs.slots (- n 1)) packed)]
      [else unit])))

;; The parameters are in their homes from the next instruction on.
(define (mir-fn-builder-note-home! [b : (&mut MirFnBuilder)]) : unit
  (mir_i64s.push-ref! (&mut b.locs) b.instrs.len)
  (mir_i64s.push-ref! (&mut b.locs) mir_dbg.mir-debug-loc-home))

;; The first line row at an instruction index >= `start`.
(define (mir-fn-builder-loc-cursor [b : (& MirFnBuilder)] [start : i64]) : i64
  (let
    [k : i64 b.locs.len]
    (while (and (>= k 2) (>= (array-ref b.locs.slots (- k 2)) start))
      (-= k 2))
    k))

;; Compaction moved instructions: rows from cursor `k` at indexes <= `i` now
;; sit at `wp`. Returns the cursor past them.
(define (mir-fn-builder-remap-locs!
  [b : (&mut MirFnBuilder)]
  [k : i64]
  [i : i64]
  [wp : i64]) : i64
  (let
    [c : i64 k]
    (while (and (< c b.locs.len) (<= (array-ref b.locs.slots c) i))
      (set! (array-ref b.locs.slots c) wp)
      (+= c 2))
    c))

;; Keep the last line row of each instruction index, from cursor `k` on: the
;; others cover no code. The home row stays too.
(define (mir-fn-builder-unique-locs! [b : (&mut MirFnBuilder)] [k : i64]) : unit
  (let
    [w : i64 k]
    [c : i64 k]
    (while (< c b.locs.len)
      (when
        (or
          (= (array-ref b.locs.slots (+ c 1)) mir_dbg.mir-debug-loc-home)
          (let
            [next : i64
              (if (and
                (< (+ c 2) b.locs.len)
                (= (array-ref b.locs.slots (+ c 3)) mir_dbg.mir-debug-loc-home))
                (+ c 4)
                (+ c 2))]
            (or
              (= next b.locs.len)
              (!= (array-ref b.locs.slots next) (array-ref b.locs.slots c)))))
        (set! (array-ref b.locs.slots w) (array-ref b.locs.slots c))
        (set! (array-ref b.locs.slots (+ w 1)) (array-ref b.locs.slots (+ c 1)))
        (+= w 2))
      (+= c 2))
    (set! b.locs.len w)))

(define (mir-fn-builder-intern-sym! [b : (&mut MirFnBuilder)] [name : (& str)]) : i64
  (let
    [idx : i64 b.syms.len]
    (mir_strings.push-ref! (&mut b.syms) (string.copy name))
    idx))

(define (mir-pack-disp-imm [disp : i64] [val : i64]) : i64
  (bit-or (shl disp 32) (bit-and val 0xffffffff)))

(define (mir-unpack-disp [packed : i64]) : i64
  (cast (cast (shr packed 32) : i32) : i64))

(define (mir-unpack-imm [packed : i64] [width : i64]) : i64
  (let
    [lo : i64 (bit-and packed 0xffffffff)]
    (if (= width 8)
      (cast (cast lo : i32) : i64)
      lo)))

;; Memory operands `disp(src1,..)` whose `imm` holds an immediate, beside a
;; packed displacement when `flags` is set.
(define (mir-op-imm-mem? [op : i64]) : bool
  (or
    (= op mir-op-store-i)
    (= op mir-op-cmp-mi)
    (= op mir-op-test-mi)
    (= op mir-op-alu-mi)))

;; Opcodes with a memory operand based on `src1`.
(define (mir-op-mem? [op : i64]) : bool
  (or
    (mir-op-imm-mem? op)
    (= op mir-op-load)
    (= op mir-op-store-r)
    (= op mir-op-lea-idx)
    (= op mir-op-alu-rm)
    (= op mir-op-alu-mr)
    (= op mir-op-cmp-mr)
    (= op mir-op-load-xmm)
    (= op mir-op-store-xmm)
    (= op mir-op-call-m)
    (= op mir-op-atomic)))

;; Whether a `mir-op-fp` instruction has a memory operand based on `src1`.
(define (mir-fp-mem? [cc : i64] [flags : i64]) : bool
  (cond
    [(or (= cc mir-fp-load) (= cc mir-fp-store) (= cc mir-fp-neg)) true]
    [(= cc mir-fp-vop) (!= (bit-and flags mir-vop-mem-flag) 0)]
    [(= cc mir-fp-arith) (!= (bit-and flags 4) 0)]
    [(or (= cc mir-fp-sqrt) (= cc mir-fp-cmp) (= cc mir-fp-cvt-ff))
      (!= (bit-and flags 1) 0)]
    [(or (= cc mir-fp-cvt-i2f) (= cc mir-fp-minmax)) (!= (bit-and flags 2) 0)]
    [else false]))

;; Whether `ins` has a memory operand based on `src1` (sub-op aware for `mir-op-fp`).
(define (mir-instr-mem? [ins : MirInstr]) : bool
  (let
    [op : i64 (cast ins.op : i64)]
    (if (= op mir-op-fp)
      (mir-fp-mem? (cast ins.cc : i64) (cast ins.flags : i64))
      (mir-op-mem? op))))

;; Whether a `mir-op-fp` instruction's `dst` field names a GP register (or index).
(define (mir-fp-dst-gp? [ins : MirInstr]) : bool
  (let
    [cc : i64 (cast ins.cc : i64)]
    (or
      (= cc mir-fp-store)
      (= cc mir-fp-cvt-f2i)
      (= cc mir-fp-x2g)
      (= cc mir-fp-bsr)
      (= cc mir-fp-bts-ri))))

;; Whether a `mir-op-fp` instruction's `src1` field names a GP register (or base).
(define (mir-fp-src1-gp? [ins : MirInstr]) : bool
  (let
    [cc : i64 (cast ins.cc : i64)]
    [k : i64 (bit-and (cast ins.flags : i64) 63)]
    (or
      (mir-fp-mem? cc (cast ins.flags : i64))
      (= cc mir-fp-cvt-i2f)
      (= cc mir-fp-g2x)
      (= cc mir-fp-bsr)
      (and
        (= cc mir-fp-vop)
        (or (= k mir-vop-vpbroadcastq-gp) (= k mir-vop-kmovw-g2k))))))

;; Whether a `mir-op-fp` instruction's `src2` field names a GP register (index).
(define (mir-fp-src2-gp? [ins : MirInstr]) : bool
  (let
    [cc : i64 (cast ins.cc : i64)]
    (and (mir-fp-mem? cc (cast ins.flags : i64)) (!= cc mir-fp-store))))

;; The XMM register written by `ins` (0..15), or -1.
(define (mir-instr-written-xmm [ins : MirInstr]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    (cond
      [(or (= op mir-op-xorps-zero) (= op mir-op-load-xmm))
        (cast ins.dst : i64)]
      [(= op mir-op-fp)
        (let
          [cc : i64 (cast ins.cc : i64)]
          [k : i64 (bit-and (cast ins.flags : i64) 63)]
          (if (or
            (= cc mir-fp-store)
            (and
              (= cc mir-fp-vop)
              (or
                (= k mir-vop-vzeroupper)
                (mir-vop-mask-store? k)
                (mir-vop-k-dst? k)))
            (= cc mir-fp-cmp)
            (= cc mir-fp-cvt-f2i)
            (= cc mir-fp-x2g)
            (= cc mir-fp-bsr)
            (= cc mir-fp-bts-ri))
            -1
            (cast ins.dst : i64)))]
      [else -1])))

(define (mir-instr-disp [ins : MirInstr]) : i64
  (cond
    [(= (cast ins.src1 : i64) mir-rip-reg)
      (if (mir-op-imm-mem? (cast ins.op : i64))
        (* 8 (cast ins.scale : i64))
        (bit-and ins.imm 0xffffffff))]
    [(not (mir-op-imm-mem? (cast ins.op : i64))) ins.imm]
    [(or (= (cast ins.op : i64) mir-op-alu-mi) (!= (cast ins.flags : i64) 0))
      (mir-unpack-disp ins.imm)]
    [else 0]))

;; The memory instruction `ins` at `delta` bytes more off register `base`.
(define (mir-instr-rebase [ins : MirInstr] [base : i64] [delta : i64]) : MirInstr
  (let
    [out : MirInstr ins]
    [disp : i64 (+ (mir-instr-disp ins) delta)]
    (set! out.src1 (cast base : u8))
    (if (mir-op-imm-mem? (cast ins.op : i64))
      (begin
        (set! out.imm (mir-pack-disp-imm disp (bit-and ins.imm 0xffffffff)))
        (set! out.flags (cast 1 : u8)))
      (set! out.imm disp))
    out))

(define (mir-instr-written-reg [ins : MirInstr]) : i64
  (let
    [opcode : i64 (cast ins.op : i64)]
    (cond
      ;; The most frequent ones first: register moves and loads.
      [(<= opcode mir-op-load) (cast ins.dst : i64)]
      [(or
          (= opcode mir-op-store-r)
          (= opcode mir-op-store-i)
          (= opcode mir-op-store-sym)
          (= opcode mir-op-cmp-rr)
          (= opcode mir-op-cmp-ri)
          (= opcode mir-op-cmp-mr)
          (= opcode mir-op-cmp-mi)
          (= opcode mir-op-test-rr)
          (= opcode mir-op-test-ri)
          (= opcode mir-op-test-mi)
          (= opcode mir-op-xorps-zero)
          (= opcode mir-op-load-xmm)
          (= opcode mir-op-store-xmm)
          (= opcode mir-op-jmp-r)
          (= opcode mir-op-label)
          (= opcode mir-op-blk-label)
          (= opcode mir-op-jcc-local)
          (= opcode mir-op-local)
          (= opcode mir-op-alu-mi)
          (= opcode mir-op-alu-mr)
          (= opcode mir-op-bt)
          (= opcode mir-op-push-r)
          (= opcode mir-op-call-sym)
          (= opcode mir-op-call-helper)
          (= opcode mir-op-call-r)
          (= opcode mir-op-call-m)
          (= opcode mir-op-rep-stosq)
          (= opcode mir-op-jmp-sym)
          (= opcode mir-op-jmp)
          (= opcode mir-op-jcc)
          (= opcode mir-op-ret)
          (= opcode mir-op-ud2))
        -1]
      [(= opcode mir-op-sys)
        (if (= (cast ins.cc : i64) 3)
          abi.compiler-reg-id-rax
          -1)]
      [(= opcode mir-op-atomic)
        (let
          [cc : i64 (cast ins.cc : i64)]
          (cond
            [(or (= cc 0) (= cc 2)) (cast ins.dst : i64)]
            [(= cc 3) abi.compiler-reg-id-rax]
            [else -1]))]
      [(= opcode mir-op-fp)
        (let
          [cc : i64 (cast ins.cc : i64)]
          (if (or
            (= cc mir-fp-cvt-f2i)
            (= cc mir-fp-x2g)
            (= cc mir-fp-bsr)
            (= cc mir-fp-bts-ri))
            (cast ins.dst : i64)
            -1))]
      [(= opcode mir-op-leave) abi.compiler-reg-id-rbp]
      [else (cast ins.dst : i64)])))

(define (mir-fn-builder-clobber-gp [b : (& MirFnBuilder)]) : i64
  (mir-fn-builder-clobber-gp-in b 0 b.instrs.len))

;; GP registers written by instructions [lo, hi).
(define (mir-fn-builder-clobber-gp-in
  [b : (& MirFnBuilder)]
  [lo : i64]
  [hi : i64]) : i64
  (let
    [mask : i64 0]
    (for [i (iterator.range lo hi)]
      (let
        [ins : MirInstr (array-ref b.instrs.slots i)]
        [op : i64 (cast ins.op : i64)]
        [r : i64 (mir-instr-written-reg ins)]
        (when (and (>= r 0) (< r 16)) (set! mask (bit-or mask (shl 1 r))))
        (cond
          [(= op mir-op-muldiv) (set! mask (bit-or mask 5))]
          [(or (= op mir-op-call-r) (= op mir-op-call-m))
            (set! mask (bit-or mask 0x0fc7))]
          [(= op mir-op-sys)
            (let
              [cc : i64 (cast ins.cc : i64)]
              (set!
                mask
                (bit-or
                  mask
                  (cond
                    [(= cc 0) 0x0803]
                    [(= cc 1) 0x000f]
                    [(= cc 2) 0x0005]
                    [(= cc 3) 0x0001]
                    [(= cc 4)
                      (let
                        [arg : i64 (cast ins.src1 : i64)]
                        [base : i64
                          (if (!= (bit-and (cast ins.flags : i64) 4) 0)
                            0x0801
                            0x0800)]
                        (if (and (>= arg 0) (< arg 16))
                          (bit-or base (shl 1 arg))
                          (bit-or base 0x0fc7)))]
                    [else 0x0fc7]))))]
          [(= op mir-op-rep-stosq) (set! mask (bit-or mask 0x0082))]
          [else unit])))
    mask))

(define (mir-fn-builder-clobber-xmm [b : (& MirFnBuilder)]) : i64
  (let
    [mask : i64 0]
    (for [i (iterator.range 0 b.instrs.len)]
      (let
        [ins : MirInstr (array-ref b.instrs.slots i)]
        [op : i64 (cast ins.op : i64)]
        [xr : i64 (mir-instr-written-xmm ins)]
        (when (and (>= xr 0) (< xr 16)) (set! mask (bit-or mask (shl 1 xr))))
        (when (or (= op mir-op-call-r) (= op mir-op-call-m)) (set! mask 0xffff))))
    mask))

;; Opcodes whose `imm` indexes the function's interned symbols.
(define sym-ref-ops : i64
  (bit-or
    (bit-or
      (bit-or (shl 1 mir-op-lea-sym) (shl 1 mir-op-load-sym))
      (bit-or (shl 1 mir-op-alu-rm-sym) (shl 1 mir-op-store-sym)))
    (bit-or
      (bit-or (shl 1 mir-op-call-sym) (shl 1 mir-op-jmp-sym))
      (bit-or
        (bit-or (shl 1 mir-op-load-sym-idx) (shl 1 mir-op-imul-rm-sym))
        (shl 1 mir-op-label)))))

(define (mir-op-sym-ref? [op : i64]) : bool
  (!= (bit-and sym-ref-ops (shl 1 op)) 0))

;; The index of the symbol `ins` names, or -1.
(define (mir-instr-sym [ins : (& MirInstr)]) : i64
  (cond
    [(= (cast ins.src1 : i64) mir-rip-reg) (- (shr ins.imm 32) 1)]
    [(mir-op-sym-ref? (cast ins.op : i64)) ins.imm]
    [else -1]))

;; The part of `imm` that is no symbol index.
(define (mir-instr-number [ins : (& MirInstr)]) : i64
  (cond
    [(= (cast ins.src1 : i64) mir-rip-reg) (bit-and ins.imm 0xffffffff)]
    [(mir-op-sym-ref? (cast ins.op : i64)) 0]
    [else ins.imm]))

;; Whether two instructions alike but for `imm` encode alike: each use of a
;; symbol has its own index.
(define (mir-same-imm?
  [syms : (& mir_strings.Vec)]
  [x : (& MirInstr)]
  [y : (& MirInstr)]) : bool
  (let
    [sx : i64 (mir-instr-sym x)]
    (and
      (= (mir-instr-number x) (mir-instr-number y))
      (or
        (< sx 0)
        (string.eq
          (& (array-ref syms.slots sx))
          (& (array-ref syms.slots (mir-instr-sym y))))))))

(define (mir-fn-builder-commit!
  [handle : MirDataSinkHandle]
  [symbol : (& str)]
  [function-section : bool]
  [cold? : bool]
  [align : i64]
  [b : (& MirFnBuilder)]) : unit
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [home : arena.Arena (mir-data-sink-home-arena ptr)]
    (in-arena
      home
      (unsafe
        (let
          [dst-instrs : mir_instrs.Vec (deref ptr).fn-instrs]
          [dst-blocks : mir_i64s.Vec (deref ptr).fn-block-starts]
          [dst-block-labels : mir_i64s.Vec (deref ptr).fn-block-labels]
          [dst-syms : mir_strings.Vec (deref ptr).fn-syms]
          [dst-units : mir_fn_units.Vec (deref ptr).fn-units]
          [unit-idx : i64 dst-units.len]
          [dst-rows : mir_rows.Vec (deref ptr).fn-rows]
          [row-base : i64 dst-rows.len]
          [kinds : i64 (deref ptr).abort-kinds]
          [label-base : i64 (deref ptr).label-base]
          [materialized? : bool (> dst-instrs.len 0)]
          [instr-base : i64
            (if materialized?
              dst-instrs.len
              (deref ptr).fn-instr-count)]
          [block-base : i64 dst-blocks.len]
          [sym-base : i64 dst-syms.len]
          [fn-sym : String (string.copy symbol)]
          [readable-sym : String
            (if (> (string.string-length (& b.readable-symbol)) 0)
              (string.copy (& b.readable-symbol))
              "")]
          (for [i (iterator.range 0 b.syms.len)]
            (mir_strings.push-ref!
              (&mut dst-syms)
              (string.copy (& (array-ref b.syms.slots i)))))
          (for [i (iterator.range 0 b.block-starts.len)]
            (mir_i64s.push-ref!
              (&mut dst-blocks)
              (+ instr-base (array-ref b.block-starts.slots i))))
          (when
            (or (> b.block-labels.len 0) (> dst-block-labels.len 0))
            (while (< dst-block-labels.len block-base)
              (mir_i64s.push-ref! (&mut dst-block-labels) 0))
            (for [i (iterator.range 0 b.block-starts.len)]
              (mir_i64s.push-ref!
                (&mut dst-block-labels)
                (if (< i b.block-labels.len)
                  (array-ref b.block-labels.slots i)
                  0))))
          (if materialized?
            (for [i (iterator.range 0 b.instrs.len)]
              (let
                [ins : MirInstr (array-ref b.instrs.slots i)]
                (when
                  (mir-op-sym-ref? (cast ins.op : i64))
                  (set! ins.imm (+ sym-base ins.imm)))
                (when
                  (= (cast ins.src1 : i64) mir-rip-reg)
                  (set! ins.imm (+ (shl sym-base 32) ins.imm)))
                (when
                  (= (cast ins.op : i64) mir-op-blk-label)
                  (set! ins.imm (+ (shl sym-base 20) ins.imm)))
                (when
                  (or
                    (= (cast ins.op : i64) mir-op-jcc-local)
                    (= (cast ins.op : i64) mir-op-local))
                  (set! ins.imm (+ label-base ins.imm)))
                (mir_instrs.push-ref! (&mut dst-instrs) ins)))
            (when
              (> b.instrs.len 0)
              (let
                [chunk-arena : i64
                  (if (= (deref ptr).fn-instr-chunk-arena 0)
                    (let
                      [created : i64 (arena.tl_arena_make)]
                      (set! (deref ptr).fn-instr-chunk-arena created)
                      (set!
                        (deref ptr).fn-instr-chunks
                        (in-arena
                          (arena.from-raw-handle created)
                          (mir_instr_chunks.with-capacity 16)))
                      created)
                    (deref ptr).fn-instr-chunk-arena)]
                (in-arena
                  (arena.from-raw-handle chunk-arena)
                  (let
                    [chunks : mir_instr_chunks.Vec (deref ptr).fn-instr-chunks]
                    (for [i (iterator.range 0 b.instrs.len)]
                      (let
                        [ins : MirInstr (array-ref b.instrs.slots i)]
                        (when
                          (mir-op-sym-ref? (cast ins.op : i64))
                          (set! ins.imm (+ sym-base ins.imm)))
                        (when
                          (= (cast ins.src1 : i64) mir-rip-reg)
                          (set! ins.imm (+ (shl sym-base 32) ins.imm)))
                        (when
                          (= (cast ins.op : i64) mir-op-blk-label)
                          (set! ins.imm (+ (shl sym-base 20) ins.imm)))
                        (when
                          (or
                            (= (cast ins.op : i64) mir-op-jcc-local)
                            (= (cast ins.op : i64) mir-op-local))
                          (set! ins.imm (+ label-base ins.imm)))
                        (when
                          (or
                            (= chunks.len 0)
                            (>=
                              (array-ref chunks.slots (- chunks.len 1)).len
                              (array-length
                                (array-ref chunks.slots (- chunks.len 1)).slots)))
                          (mir_instr_chunks.push-ref!
                            (&mut chunks)
                            (mir_instrs.with-capacity
                              (mir-data-sink-chunk-capacity chunks.len))))
                        (let
                          [last-idx : i64 (- chunks.len 1)]
                          [pos : i64 (array-ref chunks.slots last-idx).len]
                          (set!
                            (array-ref
                              (array-ref chunks.slots last-idx).slots
                              pos)
                            ins)
                          (set! (array-ref chunks.slots last-idx).len (+ pos 1)))))
                    (set! (deref ptr).fn-instr-chunks chunks)
                    (set!
                      (deref ptr).fn-instr-count
                      (+ instr-base b.instrs.len)))))))
          (for [i (iterator.range 0 b.rows.len)]
            (set! kinds (bit-or kinds (array-ref b.rows.slots i).kind))
            (mir_rows.push-ref!
              (&mut dst-rows)
              (MirAbortRow
                (array-ref b.rows.slots i).kind
                (array-ref b.rows.slots i).loc
                (string.copy (& (array-ref b.rows.slots i).path))
                (string.copy (& (array-ref b.rows.slots i).text)))))
          (mir_fn_units.push-ref!
            (&mut dst-units)
            (MirFunctionUnit
              fn-sym
              readable-sym
              -1
              function-section
              cold?
              align
              instr-base
              b.instrs.len
              block-base
              b.block-starts.len
              b.seh-push-count
              b.seh-stack-alloc
              b.seh-prolog-end
              b.seh-at
              row-base
              b.rows.len
              b.debug-fn
              ""
              0
              b.optional
              b.crypto?))
          (when
            (>= b.debug-fn 0)
            (mir_dbg.mir-debug-sink-set-fn-locs!
              (deref ptr).debug
              b.debug-fn
              (& b.locs)))
          (set! (deref ptr).fn-rows dst-rows)
          (set! (deref ptr).abort-kinds kinds)
          (set! (deref ptr).label-base (+ label-base b.labels))
          (set! (deref ptr).fn-instrs dst-instrs)
          (set! (deref ptr).fn-block-starts dst-blocks)
          (set! (deref ptr).fn-block-labels dst-block-labels)
          (set! (deref ptr).fn-syms dst-syms)
          (set! (deref ptr).fn-units dst-units)
          (when
            (and
              cold?
              (not (string.is-string-prefix-at symbol "tl_abort_thunk." 0)))
            (let
              [cs : sym_map.Map (deref ptr).cold-syms]
              (sym_map.insert-ref!
                (&mut cs)
                (mir-prune-sym-hash symbol)
                unit-idx)
              (set! (deref ptr).cold-syms cs))))))))

;; Whether the MIR data sink has recorded any `:cold` function unit.
(define (mir-data-sink-has-cold? [address : i64]) : bool
  (if (= address 0)
    false
    (unsafe
      (>
        (deref (mir-data-sink-ptr (MirDataSinkHandle address))).cold-syms.len
        0))))

;; Whether `sym` was committed to the MIR data sink as a `:cold` function.
(define (mir-data-sink-cold-symbol? [address : i64] [sym : (& str)]) : bool
  (if (= address 0)
    false
    (unsafe
      (let
        [ptr : (MutPtr MirDataSinkData)
          (mir-data-sink-ptr (MirDataSinkHandle address))]
        [cs : sym_map.Map (deref ptr).cold-syms]
        [units : mir_fn_units.Vec (deref ptr).fn-units]
        (if (= cs.len 0)
          false
          (let
            [idx : i64
              (sym_map.get-value-or (& cs) (mir-prune-sym-hash sym) -1)]
            (and
              (>= idx 0)
              (< idx units.len)
              (string.eq (& (array-ref units.slots idx).symbol) sym))))))))

;; Ensure a shared COMDAT immediate-index bounds-abort thunk `sym` exists in
;; `handle`, staging `imm` into `reg` and tail-jumping to `tl_site_tl_oob_abort_at`.
(define (mir-data-sink-ensure-oob-const-thunk!
  [handle : MirDataSinkHandle]
  [sym : (& str)]
  [reg : i64]
  [imm : i64]) : unit
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [home : arena.Arena (mir-data-sink-home-arena ptr)]
    [h : i64 (mir-prune-sym-hash sym)]
    (unsafe
      (let
        [at : sym_map.Map (deref ptr).abort-thunks]
        [units : mir_fn_units.Vec (deref ptr).fn-units]
        [existing : i64 (sym_map.get-value-or (& at) h -1)]
        (when
          (>= existing 0)
          (when
            (and
              (< existing units.len)
              (string.eq (& (array-ref units.slots existing).symbol) sym))
            (return unit))
          (for [i (iterator.range 0 units.len)]
            (when
              (string.eq (& (array-ref units.slots i).symbol) sym)
              (return unit))))))
    (in-arena
      home
      (let
        [tb : MirFnBuilder (mir-fn-builder-with-capacity 2)]
        [unit-idx : i64
          (unsafe
            (deref ptr).fn-units.len)]
        (mir-fn-builder-begin-block! (&mut tb))
        (mir-fn-builder-push-instr! (&mut tb) mir-op-mov-ri 8 0 reg 0 0 0 0 imm)
        (let
          [target-sym : i64
            (mir-fn-builder-intern-sym! (&mut tb) "tl_site_tl_oob_abort_at")]
          (mir-fn-builder-push-instr!
            (&mut tb)
            mir-op-jmp-sym
            0
            0
            0
            0
            0
            0
            0
            target-sym))
        (set! tb.optional true)
        (mir-fn-builder-commit! handle sym true true 1 (& tb))
        (unsafe
          (let
            [at : sym_map.Map (deref ptr).abort-thunks]
            (sym_map.insert-ref! (&mut at) h unit-idx)
            (set! (deref ptr).abort-thunks at)))))))

;; Ensure a deduplicated optional COMDAT abort thunk `sym` exists in `handle`,
;; tail-jumping to `target` (e.g. `tl_site_tl_oob_abort_at`).
(define (mir-data-sink-ensure-abort-jmp-thunk!
  [handle : MirDataSinkHandle]
  [sym : (& str)]
  [target : (& str)]) : unit
  (mir-data-sink-ensure-abort-staging-thunk!
    handle
    sym
    target
    (& (mir_instrs.new))
    0
    0))

;; Ensure a deduplicated optional COMDAT abort thunk `sym` exists in `handle`:
;; the `count` staging moves of `moves` from `from`, then a tail jump to
;; `target`.
(define (mir-data-sink-ensure-abort-staging-thunk!
  [handle : MirDataSinkHandle]
  [sym : (& str)]
  [target : (& str)]
  [moves : (& mir_instrs.Vec)]
  [from : i64]
  [count : i64]) : unit
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [home : arena.Arena (mir-data-sink-home-arena ptr)]
    [h : i64 (mir-prune-sym-hash sym)]
    (unsafe
      (let
        [at : sym_map.Map (deref ptr).abort-thunks]
        [units : mir_fn_units.Vec (deref ptr).fn-units]
        [existing : i64 (sym_map.get-value-or (& at) h -1)]
        (when
          (>= existing 0)
          (when
            (and
              (< existing units.len)
              (string.eq (& (array-ref units.slots existing).symbol) sym))
            (return unit))
          (for [i (iterator.range 0 units.len)]
            (when
              (string.eq (& (array-ref units.slots i).symbol) sym)
              (return unit))))))
    (in-arena
      home
      (let
        [tb : MirFnBuilder (mir-fn-builder-with-capacity (+ count 1))]
        [unit-idx : i64
          (unsafe
            (deref ptr).fn-units.len)]
        (mir-fn-builder-begin-block! (&mut tb))
        (for [i (iterator.range from (+ from count))]
          (mir_instrs.push-ref! (&mut tb.instrs) (array-ref moves.slots i)))
        (let
          [target-sym : i64 (mir-fn-builder-intern-sym! (&mut tb) target)]
          (mir-fn-builder-push-instr!
            (&mut tb)
            mir-op-jmp-sym
            0
            0
            0
            0
            0
            0
            0
            target-sym))
        (set! tb.optional true)
        (mir-fn-builder-commit! handle sym true true 1 (& tb))
        (unsafe
          (let
            [at : sym_map.Map (deref ptr).abort-thunks]
            (sym_map.insert-ref! (&mut at) h unit-idx)
            (set! (deref ptr).abort-thunks at)))))))

;; Abort handler kinds (1 bounds, 2 div, 4 shift, 8 panic) whose rows MIR
;; functions record; the legacy abort trailer defines their entry stubs.
(define (mir-data-sink-abort-kinds [address : i64]) : i64
  (if (= address 0)
    0
    (unsafe
      (deref (mir-data-sink-ptr (MirDataSinkHandle address))).abort-kinds)))

(define (mir-data-sink-has-optional? [address : i64]) : bool
  (when (= address 0) (return false))
  (unsafe
    (let
      [units : mir_fn_units.Vec
        (deref (mir-data-sink-ptr (MirDataSinkHandle address))).fn-units]
      (for [i (iterator.range 0 units.len)]
        (when (array-ref units.slots i).optional (return true)))
      false)))

(define (mir-data-sink-abort-count [address : i64]) : i64
  (if (= address 0)
    0
    (unsafe
      (let
        [units : mir_fn_units.Vec
          (deref (mir-data-sink-ptr (MirDataSinkHandle address))).fn-units]
        [total : i64 0]
        (for [i (iterator.range 0 units.len)]
          (+= total (array-ref units.slots i).row-count))
        total))))

;; Every symbol the surviving committed MIR functions of the sink at `address`
;; (0: no sink) reference: explicit roots for closed-executable runtime pruning.
(define (mir-data-sink-fn-syms-at [address : i64]) : mir_strings.Vec
  (if (= address 0)
    (mir_strings.new)
    (unsafe
      (let
        [ptr : (MutPtr MirDataSinkData)
          (mir-data-sink-ptr (MirDataSinkHandle address))]
        (if (not (deref ptr).pruned)
          (deref ptr).fn-syms
          (let
            [units : mir_fn_units.Vec (deref ptr).fn-units]
            [instrs : mir_instrs.Vec (deref ptr).fn-instrs]
            [syms : mir_strings.Vec (deref ptr).fn-syms]
            [seen : (__tl_dyn-array bool) (__tl_make-array bool syms.len)]
            [out : mir_strings.Vec (mir_strings.with-capacity syms.len)]
            (for [u (iterator.range 0 units.len)]
              (let
                [fu (& (array-ref units.slots u))]
                (for [k
                  (iterator.range
                    fu.instr-start
                    (+ fu.instr-start fu.instr-len))]
                  (let
                    [s : i64 (mir-instr-sym (& (array-ref instrs.slots k)))]
                    (when
                      (and (>= s 0) (< s syms.len) (not (array-ref seen s)))
                      (set! (array-ref seen s) true)
                      (mir_strings.push-ref!
                        (&mut out)
                        (string.copy (& (array-ref syms.slots s)))))))))
            out))))))

(define (mir-prune-sym-byte? [byte : u8]) : bool
  (or
    (and (>= byte 65) (<= byte 90))
    (and (>= byte 97) (<= byte 122))
    (and (>= byte 48) (<= byte 57))
    (= byte 95)
    (= byte 46)
    (= byte 36)))

(define (mir-prune-sym-hash [name : (& str)]) : i64
  (let
    [n : i64 (string.string-length name)]
    [lo : i64
      (if (and
        (> n 2)
        (= (string.string-ref name 0) '"')
        (= (string.string-ref name (- n 1)) '"'))
        1
        0)]
    [hi : i64 (- n lo)]
    [h : i64 0]
    (unsafe
      (let
        [bytes : (Ptr u8) (string-data name)]
        (for [i (iterator.range lo hi)]
          (set! h (+ (* h 131) (cast (ptr-read (ptr-offset bytes i)) : i64))))))
    h))

(define (mir-prune-line-end [data : (Ptr u8)] [pos : i64] [limit : i64]) : i64
  (let
    [end : i64 pos]
    (unsafe
      (while (and (< end limit) (!= (ptr-read (ptr-offset data end)) 10))
        (+= end 1)))
    (if (< end limit)
      (+ end 1)
      limit)))

(define (mir-prune-has-prefix?
  [data : (Ptr u8)]
  [pos : i64]
  [limit : i64]
  [prefix : (& str)]) : bool
  (let
    [n : i64 (string.string-length prefix)]
    (when (> n (- limit pos)) (return false))
    (unsafe
      (let
        [bytes : (Ptr u8) (string-data prefix)]
        (for [i (iterator.range 0 n)]
          (when
            (!=
              (ptr-read (ptr-offset data (+ pos i)))
              (ptr-read (ptr-offset bytes i)))
            (return false)))))
    true))

(define (mir-prune-token [data : (Ptr u8)] [start : i64] [limit : i64]) : (Tuple
    i64
    i64)
  (unsafe
    (let
      [quoted : bool (= (ptr-read (ptr-offset data start)) 34)]
      [pos : i64
        (if quoted
          (+ start 1)
          start)]
      [h : i64 0]
      (while (and
        (< pos limit)
        (if quoted
          (!= (ptr-read (ptr-offset data pos)) 34)
          (mir-prune-sym-byte? (ptr-read (ptr-offset data pos)))))
        (set! h (+ (* h 131) (cast (ptr-read (ptr-offset data pos)) : i64)))
        (+= pos 1))
      (tuple
        h
        (if (and quoted (< pos limit))
          (+ pos 1)
          pos)))))

(define (mir-prune-mark-hash!
  [h : i64]
  [labels : (& sym_map.Map)]
  [owners : (& mir_i64s.Vec)]
  [next : (& mir_i64s.Vec)]
  [live : (&mut (__tl_dyn-array bool))]
  [work : (&mut mir_i64s.Vec)]) : unit
  (let
    [entry : i64 (sym_map.get-value-or labels h 0)]
    (while (> entry 0)
      (let
        [node : i64 (array-ref owners.slots (- entry 1))]
        (when
          (not (array-ref live node))
          (set! (array-ref live node) true)
          (mir_i64s.push-ref! work node))
        (set! entry (array-ref next.slots (- entry 1)))))))

(define (mir-prune-scan-text!
  [data : (Ptr u8)]
  [start : i64]
  [limit : i64]
  [labels : (& sym_map.Map)]
  [owners : (& mir_i64s.Vec)]
  [next : (& mir_i64s.Vec)]
  [live : (&mut (__tl_dyn-array bool))]
  [work : (&mut mir_i64s.Vec)]) : unit
  (unsafe
    (let
      [pos : i64 start]
      (while (< pos limit)
        (let
          [end : i64 (mir-prune-line-end data pos limit)]
          [cur : i64 pos]
          (while (and (< cur end) (<= (ptr-read (ptr-offset data cur)) 32))
            (+= cur 1))
          (unless
            (or
              (mir-prune-has-prefix? data cur end ".extern ")
              (mir-prune-has-prefix? data cur end ".globl ")
              (mir-prune-has-prefix? data cur end ".type ")
              (mir-prune-has-prefix? data cur end ".size ")
              (mir-prune-has-prefix? data cur end ".irp "))
            (while (< cur end)
              (let
                [b : u8 (ptr-read (ptr-offset data cur))]
                (cond
                  [(= b 35) (set! cur end)]
                  [(or (= b 34) (and (!= b 36) (mir-prune-sym-byte? b)))
                    (let
                      [tok : (Tuple i64 i64) (mir-prune-token data cur end)]
                      (mir-prune-mark-hash!
                        (tuple-ref tok 0)
                        labels
                        owners
                        next
                        live
                        work)
                      (set! cur (tuple-ref tok 1)))]
                  [else (+= cur 1)]))))
          (set! pos end))))))

(define (mir-prune-scan-unit!
  [fu : (& MirFunctionUnit)]
  [instrs : (& mir_instrs.Vec)]
  [syms : (& mir_strings.Vec)]
  [labels : (& sym_map.Map)]
  [owners : (& mir_i64s.Vec)]
  [next : (& mir_i64s.Vec)]
  [live : (&mut (__tl_dyn-array bool))]
  [work : (&mut mir_i64s.Vec)]) : unit
  (for [k (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
    (let
      [s : i64 (mir-instr-sym (& (array-ref instrs.slots k)))]
      (when
        (and (>= s 0) (< s syms.len))
        (mir-prune-mark-hash!
          (mir-prune-sym-hash (& (array-ref syms.slots s)))
          labels
          owners
          next
          live
          work)))))

(define (mir-prune-bundle-entry? [data : (Ptr u8)] [start : i64] [end : i64]) : bool
  (or
    (mir-prune-has-prefix? data start end "    .globl ")
    (mir-prune-has-prefix? data start end ".L_tl_alloc_win_commit_to:")
    (and
      (or (= (- end start) 14) (= (- end start) 15))
      (mir-prune-has-prefix? data start end ".L_tl_alloc")
      (unsafe
        (let
          [d : u8 (ptr-read (ptr-offset data (- end 3)))]
          (and
            (>= d 48)
            (<= d 57)
            (= (ptr-read (ptr-offset data (- end 2))) 58)))))))

(define (mir-prune-index-hash!
  [h : i64]
  [node : i64]
  [labels : (&mut sym_map.Map)]
  [owners : (&mut mir_i64s.Vec)]
  [next : (&mut mir_i64s.Vec)]) : unit
  (mir_i64s.push-ref! owners node)
  (mir_i64s.push-ref! next (sym_map.get-value-or (& (deref labels)) h 0))
  (sym_map.insert-ref! labels h owners.len))

;; Transitive dead-function pruning for `optional` MIR units in a closed
;; executable: roots are non-optional MIR functions, root static data items
;; (optional-tier == 0), and non-optional legacy text. Surviving units stay in
;; place; dead optional units are removed, `abort-kinds` is recomputed over
;; live units only, and `mir-data-sink-fn-syms-at` excludes dropped units.
(define (mir-prune-optional-functions! [address : i64] [legacy-asm : (& str)]) : unit
  (when (not (mir-data-sink-has-optional? address)) (return unit))
  (let
    [ptr : (MutPtr MirDataSinkData)
      (mir-data-sink-ptr (MirDataSinkHandle address))]
    (mir-data-sink-materialize-instrs! ptr)
    (unsafe
      (let
        [units : mir_fn_units.Vec (deref ptr).fn-units]
        [instrs : mir_instrs.Vec (deref ptr).fn-instrs]
        [syms : mir_strings.Vec (deref ptr).fn-syms]
        [rows : mir_rows.Vec (deref ptr).fn-rows]
        [dunits : data_units.Vec (deref ptr).units]
        [ditems : data_items.Vec (deref ptr).items]
        [n : i64 units.len]
        [data : (Ptr u8) (string-data legacy-asm)]
        [length : i64 (string.string-length legacy-asm)]
        ;; Collect skip ranges (optional, bundle, literal) in `legacy-asm` and
        ;; record optional + bundle fragment ranges so mixed legacy+MIR chains
        ;; stay transitively live.
        [skip-starts : mir_i64s.Vec (mir_i64s.new)]
        [skip-ends : mir_i64s.Vec (mir_i64s.new)]
        [opt-starts : mir_i64s.Vec (mir_i64s.new)]
        [opt-ends : mir_i64s.Vec (mir_i64s.new)]
        [pos : i64 0]
        [open-kind : i64 0]
        [open-start : i64 -1]
        [bundle-start : i64 -1]
        (while (< pos length)
          (let
            [end : i64 (mir-prune-line-end data pos length)]
            (cond
              [(and
                (= open-kind 0)
                (mir-prune-has-prefix?
                  data
                  pos
                  end
                  "# typelisp optional runtime begin\n"))
                (set! open-kind 1)
                (set! open-start pos)]
              [(and
                (= open-kind 1)
                (mir-prune-has-prefix?
                  data
                  pos
                  end
                  "# typelisp optional runtime end\n"))
                (mir_i64s.push-ref! (&mut skip-starts) open-start)
                (mir_i64s.push-ref! (&mut skip-ends) end)
                (mir_i64s.push-ref! (&mut opt-starts) open-start)
                (mir_i64s.push-ref! (&mut opt-ends) end)
                (set! open-kind 0)
                (set! open-start -1)]
              [(and
                (= open-kind 0)
                (mir-prune-has-prefix?
                  data
                  pos
                  end
                  "# typelisp runtime bundle begin\n"))
                (set! open-kind 2)
                (set! open-start pos)
                (set! bundle-start -1)]
              [(and
                (= open-kind 2)
                (mir-prune-has-prefix?
                  data
                  pos
                  end
                  "# typelisp runtime bundle end\n"))
                (when
                  (>= bundle-start 0)
                  (mir_i64s.push-ref! (&mut opt-starts) bundle-start)
                  (mir_i64s.push-ref! (&mut opt-ends) end))
                (mir_i64s.push-ref! (&mut skip-starts) open-start)
                (mir_i64s.push-ref! (&mut skip-ends) end)
                (set! open-kind 0)
                (set! open-start -1)
                (set! bundle-start -1)]
              [(and (= open-kind 2) (mir-prune-bundle-entry? data pos end))
                (when
                  (>= bundle-start 0)
                  (mir_i64s.push-ref! (&mut opt-starts) bundle-start)
                  (mir_i64s.push-ref! (&mut opt-ends) pos))
                (set! bundle-start pos)]
              [(and
                (= open-kind 0)
                (mir-prune-has-prefix?
                  data
                  pos
                  end
                  "# typelisp literal bundle begin\n"))
                (set! open-kind 3)
                (set! open-start pos)]
              [(and
                (= open-kind 3)
                (mir-prune-has-prefix?
                  data
                  pos
                  end
                  "# typelisp literal bundle end\n"))
                (mir_i64s.push-ref! (&mut skip-starts) open-start)
                (mir_i64s.push-ref! (&mut skip-ends) end)
                (set! open-kind 0)
                (set! open-start -1)]
              [else unit])
            (set! pos end)))
        (when (!= open-kind 0) (return unit))
        (let
          [opt-count : i64 opt-starts.len]
          [labels : sym_map.Map
            (sym_map.with-capacity (+ (* n 2) (* opt-count 2)))]
          [owners : mir_i64s.Vec (mir_i64s.with-capacity (+ n opt-count))]
          [next : mir_i64s.Vec (mir_i64s.with-capacity (+ n opt-count))]
          [live : (__tl_dyn-array bool) (__tl_make-array bool (+ n opt-count))]
          [work : mir_i64s.Vec (mir_i64s.with-capacity (+ n opt-count))]
          (for [i (iterator.range 0 n)]
            (let
              [fu (& (array-ref units.slots i))]
              (if fu.optional
                (begin
                  (mir-prune-index-hash!
                    (mir-prune-sym-hash (& fu.symbol))
                    i
                    (&mut labels)
                    (&mut owners)
                    (&mut next))
                  (when
                    (or
                      (string.eq (& fu.symbol) "tl_oob_abort_at")
                      (string.eq (& fu.symbol) "tl_div_abort_at")
                      (string.eq (& fu.symbol) "tl_shift_abort_at")
                      (string.eq (& fu.symbol) "tl_panic_at"))
                    (let
                      [stub : String
                        (str_cat.str-cat
                          ".L_tl_abort_"
                          (string.copy (& fu.symbol)))]
                      [site : String
                        (str_cat.str-cat "tl_site_" (string.copy (& fu.symbol)))]
                      (mir-prune-index-hash!
                        (mir-prune-sym-hash (& stub))
                        i
                        (&mut labels)
                        (&mut owners)
                        (&mut next))
                      (mir-prune-index-hash!
                        (mir-prune-sym-hash (& site))
                        i
                        (&mut labels)
                        (&mut owners)
                        (&mut next)))))
                (set! (array-ref live i) true))))
          (for [f (iterator.range 0 opt-count)]
            (let
              [fp : i64 (array-ref opt-starts.slots f)]
              [fe : i64 (array-ref opt-ends.slots f)]
              (while (< fp fe)
                (let
                  [le : i64 (mir-prune-line-end data fp fe)]
                  (when
                    (and
                      (> (- le fp) 2)
                      (= (ptr-read (ptr-offset data (- le 2))) 58))
                    (let
                      [tok : (Tuple i64 i64) (mir-prune-token data fp le)]
                      (when
                        (= (tuple-ref tok 1) (- le 2))
                        (mir-prune-index-hash!
                          (tuple-ref tok 0)
                          (+ n f)
                          (&mut labels)
                          (&mut owners)
                          (&mut next)))))
                  (set! fp le)))))
          ;; Root 1: non-optional MIR functions.
          (for [i (iterator.range 0 n)]
            (when
              (array-ref live i)
              (mir-prune-scan-unit!
                (& (array-ref units.slots i))
                (& instrs)
                (& syms)
                (& labels)
                (& owners)
                (& next)
                (&mut live)
                (&mut work))))
          ;; Root 2: root static data relocations (optional-tier == 0).
          (for [di (iterator.range 0 dunits.len)]
            (let
              [du (& (array-ref dunits.slots di))]
              (when
                (= du.optional-tier 0)
                (for [ii
                  (iterator.range du.item-start (+ du.item-start du.item-len))]
                  (match (& (array-ref ditems.slots ii))
                    [(WordSymbol s _ _)
                      (mir-prune-mark-hash!
                        (mir-prune-sym-hash s)
                        (& labels)
                        (& owners)
                        (& next)
                        (&mut live)
                        (&mut work))]
                    [(Alias _ base _)
                      (mir-prune-mark-hash!
                        (mir-prune-sym-hash base)
                        (& labels)
                        (& owners)
                        (& next)
                        (&mut live)
                        (&mut work))]
                    [_ unit])))))
          ;; Root 3: non-optional legacy text.
          (let
            [cur : i64 0]
            (for [si (iterator.range 0 skip-starts.len)]
              (let
                [ss : i64 (array-ref skip-starts.slots si)]
                [se : i64 (array-ref skip-ends.slots si)]
                (when
                  (< cur ss)
                  (mir-prune-scan-text!
                    data
                    cur
                    ss
                    (& labels)
                    (& owners)
                    (& next)
                    (&mut live)
                    (&mut work)))
                (set! cur se)))
            (when
              (< cur length)
              (mir-prune-scan-text!
                data
                cur
                length
                (& labels)
                (& owners)
                (& next)
                (&mut live)
                (&mut work))))
          ;; Transitive closure over optional MIR units and optional legacy fragments.
          (while (> work.len 0)
            (set! work.len (- work.len 1))
            (let
              [node : i64 (array-ref work.slots work.len)]
              (if (< node n)
                (mir-prune-scan-unit!
                  (& (array-ref units.slots node))
                  (& instrs)
                  (& syms)
                  (& labels)
                  (& owners)
                  (& next)
                  (&mut live)
                  (&mut work))
                (let
                  [f : i64 (- node n)]
                  (mir-prune-scan-text!
                    data
                    (array-ref opt-starts.slots f)
                    (array-ref opt-ends.slots f)
                    (& labels)
                    (& owners)
                    (& next)
                    (&mut live)
                    (&mut work))))))
          ;; Compact surviving units in place and recompute live abort-kinds.
          (let
            [wp : i64 0]
            [kinds : i64 0]
            (for [i (iterator.range 0 n)]
              (when
                (array-ref live i)
                (let
                  [rs : i64 (array-ref units.slots i).row-start]
                  [rc : i64 (array-ref units.slots i).row-count]
                  (for [r (iterator.range rs (+ rs rc))]
                    (set! kinds (bit-or kinds (array-ref rows.slots r).kind)))
                  (when
                    (!= wp i)
                    (ptr-write!
                      (ptr-offset (__tl_array-data units.slots) wp)
                      (ptr-read (ptr-offset (__tl_array-data units.slots) i))))
                  (+= wp 1))))
            (when
              (< wp n)
              (set! units.len wp)
              (set! (deref ptr).fn-units units)
              (set! (deref ptr).abort-kinds kinds)
              (set! (deref ptr).pruned true))))))))

(define (mir-data-sink-finish
  [handle : MirDataSinkHandle]
  [legacy-buf : text_buf.TextBuf]) : MirObjectUnit
  (let
    [ptr : (MutPtr MirDataSinkData) (mir-data-sink-ptr handle)]
    [legacy-text : String (text_buf.render legacy-buf)]
    (mir-data-sink-materialize-instrs! ptr)
    (unsafe
      (let
        [raw : buf.ByteBufBuilder (deref ptr).raw-bytes]
        [items : data_items.Vec (deref ptr).items]
        [units : data_units.Vec (deref ptr).units]
        [fn-instrs : mir_instrs.Vec (deref ptr).fn-instrs]
        [fn-block-starts : mir_i64s.Vec (deref ptr).fn-block-starts]
        [fn-block-labels : mir_i64s.Vec (deref ptr).fn-block-labels]
        [fn-syms : mir_strings.Vec (deref ptr).fn-syms]
        [fn-units : mir_fn_units.Vec (deref ptr).fn-units]
        [fn-fallbacks : mir_fallbacks.Vec (deref ptr).fn-fallbacks]
        [fn-rows : mir_rows.Vec (deref ptr).fn-rows]
        [fn-fold : mir_i64s.Vec (deref ptr).fn-fold]
        [fn-tail : mir_i64s.Vec (deref ptr).fn-tail]
        [debug : mir_dbg.MirDebugUnit
          (mir_dbg.mir-debug-sink-finish (deref ptr).debug)]
        (set! (deref ptr).raw-bytes (buf.byte-buf-builder-new))
        (set! (deref ptr).items (data_items.new))
        (set! (deref ptr).units (data_units.new))
        (set! (deref ptr).fn-instrs (mir_instrs.new))
        (set! (deref ptr).fn-block-starts (mir_i64s.new))
        (set! (deref ptr).fn-block-labels (mir_i64s.new))
        (set! (deref ptr).fn-syms (mir_strings.new))
        (set! (deref ptr).fn-units (mir_fn_units.new))
        (set! (deref ptr).fn-fallbacks (mir_fallbacks.new))
        (set! (deref ptr).fn-rows (mir_rows.new))
        (set! (deref ptr).fn-fold (mir_i64s.new))
        (set! (deref ptr).fn-tail (mir_i64s.new))
        (set! (deref ptr).abort-kinds 0)
        (set! (deref ptr).label-base 0)
        (set! (deref ptr).pruned false)
        (set!
          (deref ptr).lit-syms
          (in-arena (mir-data-sink-home-arena ptr) (sym_map.with-capacity 16)))
        (set! (deref ptr).lit-unit-index -1)
        (MirObjectUnit
          (deref ptr).coff
          (deref ptr).prune-optional-literals
          false
          legacy-text
          raw
          items
          units
          fn-instrs
          fn-block-starts
          fn-block-labels
          fn-syms
          fn-units
          fn-fallbacks
          fn-rows
          fn-fold
          fn-tail
          debug)))))

(define (mir-object-unit-from-legacy-text [coff : bool] [legacy-asm : String]) : MirObjectUnit
  (MirObjectUnit
    coff
    false
    false
    legacy-asm
    (buf.byte-buf-builder-new)
    (data_items.new)
    (data_units.new)
    (mir_instrs.new)
    (mir_i64s.new)
    (mir_i64s.new)
    (mir_strings.new)
    (mir_fn_units.new)
    (mir_fallbacks.new)
    (mir_rows.new)
    (mir_i64s.new)
    (mir_i64s.new)
    (mir_dbg.mir-debug-unit-empty)))

(define (mir-object-unit-function-count [object-unit : (& MirObjectUnit)]) : i64
  object-unit.fn-units.len)

(define (from-legacy-target
  [target : be_state.CompilerBackendTarget]
  [legacy-asm : String]) : MirObjectUnit
  (mir-object-unit-from-legacy-text
    (be_state.compiler-backend-target-coff? target)
    legacy-asm))

(define (mir-unquote-symbol [symbol : (& str)]) : String
  (let
    [n : i64 (string.string-length symbol)]
    (if (and
      (> n 2)
      (= (string.string-ref symbol 0) '"')
      (= (string.string-ref symbol (- n 1)) '"'))
      (string.substring symbol 1 (- n 2))
      (string.copy symbol))))

(define (mir-select-section!
  [image : (&mut asm.Image)]
  [section : (& MirSectionSpec)]) : asm.Status
  (match section
    [(NoSection) (Ok unit)]
    [(Data)
      (if image.coff
        (asm.select-coff-section! image ".data" 1 1 0 -1)
        (asm.select-elf-section! image ".data" 0 0))]
    [(Rodata)
      (if image.coff
        (asm.select-coff-section! image ".rdata" 1 0 0 -1)
        (asm.select-elf-section! image ".rodata" 0 0))]
    [(ElfSectionedRodata symbol)
      (let
        [name : String (str_cat.str-cat ".rodata." (mir-unquote-symbol symbol))]
        (asm.select-elf-section! image (& name) 1 2))]
    [(ElfSectionedData symbol)
      (let
        [name : String (str_cat.str-cat ".data." (mir-unquote-symbol symbol))]
        (asm.select-elf-section! image (& name) 1 3))]
    [(ElfSectionedBss symbol)
      (let
        [name : String (str_cat.str-cat ".bss." (mir-unquote-symbol symbol))]
        (asm.select-elf-section! image (& name) 8 3))]
    [(CoffComdatRdata key)
      (let
        [key-id : i64 (sym.named! (&mut image.table) key)]
        (when (< key-id 0) (return (Err "missing COMDAT key")))
        (asm.select-coff-section! image ".rdata" 1 0 1 key-id))]
    [(CoffComdatData key)
      (let
        [key-id : i64 (sym.named! (&mut image.table) key)]
        (when (< key-id 0) (return (Err "missing COMDAT key")))
        (asm.select-coff-section! image ".data" 1 1 1 key-id))]
    [(CoffComdatBss key)
      (let
        [key-id : i64 (sym.named! (&mut image.table) key)]
        (when (< key-id 0) (return (Err "missing COMDAT key")))
        (asm.select-coff-section! image ".bss" 8 1 1 key-id))]))

(define (mir-unit-referenced?
  [image : (& asm.Image)]
  [items : (& data_items.Vec)]
  [data-unit : (& MirDataUnit)]) : bool
  (let
    [end : i64 (+ data-unit.item-start data-unit.item-len)]
    (for [j (iterator.range data-unit.item-start end)]
      (match (& (array-ref items.slots j))
        [(Label name)
          (when (>= (sym.lookup-named (& image.table) name) 0) (return true))]
        [(Alias alias-name _ _)
          (when
            (>= (sym.lookup-named (& image.table) alias-name) 0)
            (return true))]
        [_ unit]))
    false))

(define (mir-emit-unit!
  [image : (&mut asm.Image)]
  [raw-bytes : (& (__tl_dyn-array u8))]
  [items : (& data_items.Vec)]
  [data-unit : (& MirDataUnit)]) : asm.Status
  (try (mir-select-section! image (& data-unit.section)))
  (let
    [end : i64 (+ data-unit.item-start data-unit.item-len)]
    (for [j (iterator.range data-unit.item-start end)]
      (match (& (array-ref items.slots j))
        [(Align alignment) (try (asm.emit-align! image alignment))]
        [(Label name)
          (let
            [id : i64 (sym.named! (&mut image.table) name)]
            (try (asm.define-label-id! image id)))]
        [(Alias alias-name base-name offset)
          (let
            [aid : i64 (sym.named! (&mut image.table) alias-name)]
            [bid : i64 (sym.named! (&mut image.table) base-name)]
            (try (asm.define-alias-id! image aid bid offset)))]
        [(Global name)
          (let
            [id : i64 (sym.named! (&mut image.table) name)]
            (when (< id 0) (return (Err "invalid symbol name")))
            (sym.set-symbol-global! (&mut image.table) id))]
        [(TypeObject name)
          (let
            [id : i64 (sym.named! (&mut image.table) name)]
            (when (< id 0) (return (Err "invalid symbol name")))
            (sym.set-symbol-type! (&mut image.table) id 1))]
        [(Common name size alignment)
          (let
            [id : i64 (sym.named! (&mut image.table) name)]
            (try (asm.define-common-id! image id size alignment)))]
        [(Bytes start len)
          (try (asm.emit-data-bytes! image raw-bytes start len))]
        [(Zero size) (try (asm.emit-zero! image size))]
        [(WordConst value width) (try (asm.emit-data-le! image value width))]
        [(WordSymbol name addend width)
          (let
            [id : i64 (sym.named! (&mut image.table) name)]
            (when (< id 0) (return (Err "invalid assembly symbol")))
            (try (asm.emit-data-expr! image (sym.symbol-expr id addend) width)))])))
  (Ok unit))

(define (mir-emit-all-data!
  [image : (&mut img asm.Image)]
  [object-unit : (& u MirObjectUnit)]) : asm.Status
  (let
    [count : i64 object-unit.units.len]
    (if (not object-unit.prune-optional-literals)
      (for [i (iterator.range 0 count)]
        (try
          (mir-emit-unit!
            image
            (& object-unit.raw-bytes.slots)
            (& object-unit.items)
            (& (array-ref object-unit.units.slots i)))))
      (begin
        ;; Tier 0: root static data (globals, bytes, floats, sign bits).
        (for [i (iterator.range 0 count)]
          (let
            [entry : (& u MirDataUnit)
              (& (array-ref object-unit.units.slots i))]
            (when
              (= entry.optional-tier 0)
              (try
                (mir-emit-unit!
                  image
                  (& object-unit.raw-bytes.slots)
                  (& object-unit.items)
                  entry)))))
        ;; Tier 1: optional string descriptors; emitting a live descriptor
        ;; interns its backing string data label for Tier 2.
        (for [i (iterator.range 0 count)]
          (let
            [entry : (& u MirDataUnit)
              (& (array-ref object-unit.units.slots i))]
            (when
              (and
                (= entry.optional-tier 1)
                (mir-unit-referenced? image (& object-unit.items) entry))
              (try
                (mir-emit-unit!
                  image
                  (& object-unit.raw-bytes.slots)
                  (& object-unit.items)
                  entry)))))
        ;; Tier 2: optional string literal byte units.
        (for [i (iterator.range 0 count)]
          (let
            [entry : (& u MirDataUnit)
              (& (array-ref object-unit.units.slots i))]
            (when
              (and
                (= entry.optional-tier 2)
                (mir-unit-referenced? image (& object-unit.items) entry))
              (try
                (mir-emit-unit!
                  image
                  (& object-unit.raw-bytes.slots)
                  (& object-unit.items)
                  entry))))))))
  (Ok unit))

;; Direct x86-64 machine code for one MIR instruction, encoded from its typed
;; fields without mnemonic text or operand structs. `fixup-at` is the offset
;; of a trailing 32-bit field for symbol `fn-syms[imm]`, or -1, relocated as
;; `fixup`. Labels, direct branches and calls stay on the layout's label,
;; branch and rel32 APIs.
;; `compiler_x64_mir_encode_tests` checks every form against the AT&T text
;; encoder byte for byte.
(defstruct MirCode
  (bytes (Array u8 16))
  (len i64)
  (fixup-at i64)
  (fixup enc.X64RelocationIntent)
  (valid bool)
  (vex i64))

;; `MirCode.vex` of an EVEX.512 prefix: `mir-code-evex + (vvvv << 1) +
;; (aaa << 5) + (z << 8) + (log2 disp8-scale << 11)`.
(define mir-code-evex : i64
  1024)

(define (mir-code-evex-vex [vv : i64] [width : i64] [nlog : i64]) : i64
  (+
    mir-code-evex
    (+
      (* 2 vv)
      (+
        (* 32 (bit-and width 7))
        (+ (* 256 (bit-and (shr width 3) 1)) (* 2048 nlog))))))

(define (mir-code-new) : MirCode
  (MirCode (make-array u8 16) 0 -1 (PcRelative) true -1))

;; Empty `c` for the next instruction, keeping its byte buffer.
(define (mir-code-reset! [c : (&mut MirCode)]) : unit
  (set! c.len 0)
  (set! c.fixup-at -1)
  (set! c.fixup (PcRelative))
  (set! c.valid true)
  (set! c.vex -1))

(define (mir-code-byte! [c : (&mut MirCode)] [byte : i64]) : unit
  (set! (array-ref c.bytes c.len) (cast (bit-and byte 0xff) : u8))
  (+= c.len 1))

(define (mir-code-le! [c : (&mut MirCode)] [value : i64] [width : i64]) : unit
  (let
    [i : i64 0]
    (while (< i width)
      (mir-code-byte! c (shr value (* i 8)))
      (+= i 1))))

;; An immediate or displacement field that must fit `width` bytes, either as
;; a sign-extended value or as any bit pattern of the field.
(define (mir-code-field!
  [c : (&mut MirCode)]
  [value : i64]
  [width : i64]
  [signed : bool]) : unit
  (if (if signed
    (enc.signed-fit? value width)
    (enc.bit-pattern-fit? value width))
    (mir-code-le! c value width)
    (set! c.valid false)))

;; The operation-sized immediate: 64-bit operations sign-extend 32 bits.
(define (mir-code-imm! [c : (&mut MirCode)] [value : i64] [width : i64]) : unit
  (mir-code-field!
    c
    value
    (if (< width 4)
      width
      4)
    (= width 8)))

(define (mir-reg-bit [reg : i64]) : i64
  (bit-and (shr reg 3) 1))

;; Operand-size prefix, REX, the 0x0f escape and the opcode byte. `rex` holds
;; the R/X/B bits, width 8 adds REX.W, and `byte-rex` forces an empty REX for
;; the spl/bpl/sil/dil byte registers.
(define (mir-code-op!
  [c : (&mut MirCode)]
  [width : i64]
  [rex : i64]
  [byte-rex : bool]
  [map : i64]
  [opcode : i64]) : unit
  (let
    [r : i64
      (if (= width 8)
        (+ rex 8)
        rex)]
    (when (= width 2) (mir-code-byte! c 0x66))
    (when (or (> r 0) byte-rex) (mir-code-byte! c (+ 0x40 r)))
    (when (> map 0) (mir-code-byte! c 0x0f))
    (mir-code-byte! c opcode)))

;; Opcode with the register in its low three bits.
(define (mir-code-plus-r!
  [c : (&mut MirCode)]
  [width : i64]
  [opcode : i64]
  [reg : i64]) : unit
  (when (> reg 15) (set! c.valid false))
  (mir-code-op! c width (mir-reg-bit reg) false 0 (+ opcode (bit-and reg 7))))

;; Register-direct ModRM. `reg` is a register or an opcode-extension digit;
;; `reg-byte` / `rm-byte` mark width-1 register operands. Register numbers
;; above 15 have no legacy encoding.
(define (mir-code-rr!
  [c : (&mut MirCode)]
  [width : i64]
  [map : i64]
  [opcode : i64]
  [reg : i64]
  [reg-byte : bool]
  [rm : i64]
  [rm-byte : bool]) : unit
  (when (or (> reg 15) (> rm 15)) (set! c.valid false))
  (mir-code-op!
    c
    width
    (+ (* 4 (mir-reg-bit reg)) (mir-reg-bit rm))
    (or (and reg-byte (>= reg 4)) (and rm-byte (>= rm 4)))
    map
    opcode)
  (mir-code-byte! c (+ 0xc0 (+ (* (bit-and reg 7) 8) (bit-and rm 7)))))

;; Memory ModRM for `disp(base,idx,1<<scale)`. `idx` = `mir-no-reg` has no
;; index (%rsp cannot be one); `base` = `mir-no-reg` is empty-base SIB
;; `disp(,idx,1<<scale)` with a 32-bit signed displacement. Base -1 or 254
;; selects `sym(%rip)` and base -2 the absolute `sym(,idx,1<<scale)`, each with
;; a 32-bit symbol field. Register numbers above 15 have no legacy encoding.
(define (mir-code-mem!
  [c : (&mut MirCode)]
  [width : i64]
  [map : i64]
  [opcode : i64]
  [reg : i64]
  [reg-byte : bool]
  [base : i64]
  [idx : i64]
  [scale : i64]
  [disp : i64]) : unit
  (when (> reg 15) (set! c.valid false))
  (let
    [rex-r : i64 (* 4 (mir-reg-bit reg))]
    [byte-rex : bool (and reg-byte (>= reg 4))]
    [reg-field : i64 (* (bit-and reg 7) 8)]
    (cond
      [(or (= base -1) (= base mir-rip-reg))
        (when (!= idx mir-no-reg) (set! c.valid false))
        (mir-code-op! c width rex-r byte-rex map opcode)
        (mir-code-byte! c (+ reg-field 5))
        (set! c.fixup-at c.len)
        (mir-code-le! c 0 4)]
      [(< base 0)
        (when (or (= idx 4) (> idx 15)) (set! c.valid false))
        (mir-code-op!
          c
          width
          (+ rex-r (* 2 (mir-reg-bit idx)))
          byte-rex
          map
          opcode)
        (mir-code-byte! c (+ reg-field 4))
        (mir-code-byte! c (+ (* scale 64) (+ (* (bit-and idx 7) 8) 5)))
        (set! c.fixup-at c.len)
        (set! c.fixup (SignedAbsolute))
        (mir-code-le! c 0 4)]
      [(= base mir-no-reg)
        (when
          (or (= idx mir-no-reg) (= idx 4) (> idx 15) (< scale 0) (> scale 3))
          (set! c.valid false))
        (mir-code-op!
          c
          width
          (+ rex-r (* 2 (mir-reg-bit idx)))
          byte-rex
          map
          opcode)
        (mir-code-byte! c (+ reg-field 4))
        (mir-code-byte! c (+ (* scale 64) (+ (* (bit-and idx 7) 8) 5)))
        (mir-code-field! c disp 4 true)]
      [else
        (let
          [b : i64 (bit-and base 7)]
          [has-idx : bool (!= idx mir-no-reg)]
          [use-sib : bool (or has-idx (= b 4))]
          [disp-width : i64
            (cond
              [(and (= disp 0) (!= b 5)) 0]
              [(enc.signed-fit? disp 1) 1]
              [else 4])]
          (when
            (or (> base 15) (= idx 4) (and has-idx (> idx 15)))
            (set! c.valid false))
          (mir-code-op!
            c
            width
            (+
              rex-r
              (+
                (if has-idx
                  (* 2 (mir-reg-bit idx))
                  0)
                (mir-reg-bit base)))
            byte-rex
            map
            opcode)
          (mir-code-byte!
            c
            (+
              (*
                (if (= disp-width 4)
                  2
                  disp-width)
                64)
              (+
                reg-field
                (if use-sib
                  4
                  b))))
          (when
            use-sib
            (mir-code-byte!
              c
              (if has-idx
                (+ (* scale 64) (+ (* (bit-and idx 7) 8) b))
                (+ 0x20 b))))
          (cond
            [(= disp-width 1) (mir-code-byte! c disp)]
            [(= disp-width 4) (mir-code-field! c disp 4 true)]
            [else (begin)]))])))

;; Mandatory prefix `pp` (0 none, 1 0x66, 2 0xf3, 3 0xf2), REX (`rex-w` sets
;; REX.W), 0x0f escape when `map > 0`, and opcode byte. With `c.vex` set
;; (`L | (vvvv << 1)`) the same fields go into a VEX prefix instead, `map` 1,
;; 2 and 3 selecting 0F, 0F38 and 0F3A. A `c.vex` of `mir-code-evex` and
;; up (`mir-code-evex-vex`) selects an EVEX.512 prefix.
(define (mir-code-pfx-op!
  [c : (&mut MirCode)]
  [pp : i64]
  [rex-w : bool]
  [rex : i64]
  [map : i64]
  [opcode : i64]) : unit
  (when
    (>= c.vex mir-code-evex)
    (let
      [e : i64 (- c.vex mir-code-evex)]
      (mir-code-byte! c 0x62)
      ;; R X B R' 0 0 m m: the high register bits inverted, R' (ModRM.reg
      ;; bit 4) clear for XMM0-15 and opmasks.
      (mir-code-byte!
        c
        (+
          (* 128 (- 1 (bit-and (shr rex 2) 1)))
          (+
            (* 64 (- 1 (bit-and (shr rex 1) 1)))
            (+ (* 32 (- 1 (bit-and rex 1))) (+ 16 map)))))
      ;; W vvvv(inverted) 1 pp.
      (mir-code-byte!
        c
        (+
          (if rex-w
            128
            0)
          (+ (* 8 (bit-xor (bit-and (shr e 1) 15) 15)) (+ 4 pp))))
      ;; z L'L=2 b=0 V'(inverted)=1 aaa.
      (mir-code-byte!
        c
        (+ (* 128 (bit-and (shr e 8) 1)) (+ 64 (+ 8 (bit-and (shr e 5) 7)))))
      (mir-code-byte! c opcode)
      (return unit)))
  (when
    (>= c.vex 0)
    (let
      [lpp : i64 (+ (* 4 (bit-and c.vex 1)) pp)]
      [nv : i64 (* 8 (bit-xor (bit-and (shr c.vex 1) 15) 15))]
      [nr : i64 (* 128 (- 1 (bit-and (shr rex 2) 1)))]
      (if (and (= (bit-and rex 3) 0) (not rex-w) (= map 1))
        (begin
          (mir-code-byte! c 0xc5)
          (mir-code-byte! c (+ nr (+ nv lpp))))
        (begin
          (mir-code-byte! c 0xc4)
          (mir-code-byte!
            c
            (+
              nr
              (+
                (* 64 (- 1 (bit-and (shr rex 1) 1)))
                (+ (* 32 (- 1 (bit-and rex 1))) map))))
          (mir-code-byte!
            c
            (+
              (if rex-w
                128
                0)
              (+ nv lpp)))))
      (mir-code-byte! c opcode)
      (return unit)))
  (cond
    [(= pp 1) (mir-code-byte! c 0x66)]
    [(= pp 2) (mir-code-byte! c 0xf3)]
    [(= pp 3) (mir-code-byte! c 0xf2)]
    [else unit])
  (let
    [r : i64
      (if rex-w
        (+ rex 8)
        rex)]
    (when (> r 0) (mir-code-byte! c (+ 0x40 r)))
    (when (> map 0) (mir-code-byte! c 0x0f))
    (mir-code-byte! c opcode)))

(define (mir-code-pfx-rr!
  [c : (&mut MirCode)]
  [pp : i64]
  [rex-w : bool]
  [map : i64]
  [opcode : i64]
  [reg : i64]
  [rm : i64]) : unit
  (when (or (> reg 15) (> rm 15)) (set! c.valid false))
  (mir-code-pfx-op!
    c
    pp
    rex-w
    (+ (* 4 (mir-reg-bit reg)) (mir-reg-bit rm))
    map
    opcode)
  (mir-code-byte! c (+ 0xc0 (+ (* (bit-and reg 7) 8) (bit-and rm 7)))))

(define (mir-code-pfx-mem!
  [c : (&mut MirCode)]
  [pp : i64]
  [rex-w : bool]
  [map : i64]
  [opcode : i64]
  [reg : i64]
  [base : i64]
  [idx : i64]
  [scale : i64]
  [disp : i64]) : unit
  (when (> reg 15) (set! c.valid false))
  (let
    [rex-r : i64 (* 4 (mir-reg-bit reg))]
    [reg-field : i64 (* (bit-and reg 7) 8)]
    (cond
      [(or (= base -1) (= base mir-rip-reg))
        (when (!= idx mir-no-reg) (set! c.valid false))
        (mir-code-pfx-op! c pp rex-w rex-r map opcode)
        (mir-code-byte! c (+ reg-field 5))
        (set! c.fixup-at c.len)
        (mir-code-le! c 0 4)]
      [(< base 0)
        (when (or (= idx 4) (> idx 15)) (set! c.valid false))
        (mir-code-pfx-op!
          c
          pp
          rex-w
          (+ rex-r (* 2 (mir-reg-bit idx)))
          map
          opcode)
        (mir-code-byte! c (+ reg-field 4))
        (mir-code-byte! c (+ (* scale 64) (+ (* (bit-and idx 7) 8) 5)))
        (set! c.fixup-at c.len)
        (set! c.fixup (SignedAbsolute))
        (mir-code-le! c 0 4)]
      [(= base mir-no-reg)
        (when
          (or (= idx mir-no-reg) (= idx 4) (> idx 15) (< scale 0) (> scale 3))
          (set! c.valid false))
        (mir-code-pfx-op!
          c
          pp
          rex-w
          (+ rex-r (* 2 (mir-reg-bit idx)))
          map
          opcode)
        (mir-code-byte! c (+ reg-field 4))
        (mir-code-byte! c (+ (* scale 64) (+ (* (bit-and idx 7) 8) 5)))
        (mir-code-field! c disp 4 true)]
      [else
        (let
          [b : i64 (bit-and base 7)]
          [has-idx : bool (!= idx mir-no-reg)]
          [use-sib : bool (or has-idx (= b 4))]
          ;; EVEX compresses an 8-bit displacement by the access size `n`.
          [n : i64
            (if (>= c.vex mir-code-evex)
              (shl 1 (bit-and (shr (- c.vex mir-code-evex) 11) 7))
              1)]
          [disp-width : i64
            (cond
              [(and (= disp 0) (!= b 5)) 0]
              [(and (= (% disp n) 0) (enc.signed-fit? (/ disp n) 1)) 1]
              [else 4])]
          (when
            (or (> base 15) (= idx 4) (and has-idx (> idx 15)))
            (set! c.valid false))
          (mir-code-pfx-op!
            c
            pp
            rex-w
            (+
              rex-r
              (+
                (if has-idx
                  (* 2 (mir-reg-bit idx))
                  0)
                (mir-reg-bit base)))
            map
            opcode)
          (mir-code-byte!
            c
            (+
              (*
                (if (= disp-width 4)
                  2
                  disp-width)
                64)
              (+
                reg-field
                (if use-sib
                  4
                  b))))
          (when
            use-sib
            (mir-code-byte!
              c
              (if has-idx
                (+ (* scale 64) (+ (* (bit-and idx 7) 8) b))
                (+ 0x20 b))))
          (cond
            [(= disp-width 1) (mir-code-byte! c (/ disp n))]
            [(= disp-width 4) (mir-code-field! c disp 4 true)]
            [else (begin)]))])))

;; The VEX forms of `mir-op-fp` (`width` = `mir-fp-vex-width`): 256-bit
;; load/store/mov, `mir-fp-vop` and `mir-fp-vimm`.
(define (mir-encode-vex!
  [c : (&mut MirCode)]
  [cc : i64]
  [dst : i64]
  [src1 : i64]
  [src2 : i64]
  [scale : i64]
  [flags : i64]
  [imm : i64]) : unit
  (let
    [float? : bool (= flags mir-fp-vec-float-flag)]
    [vec? : bool (or float? (= flags mir-fp-vec-int-flag))]
    (cond
      [(and (= cc mir-fp-load) vec?)
        (set! c.vex 1)
        (if float?
          (mir-code-pfx-mem! c 0 false 1 0x10 dst src1 src2 scale imm)
          (mir-code-pfx-mem! c 2 false 1 0x6f dst src1 src2 scale imm))]
      [(and (= cc mir-fp-store) vec?)
        (set! c.vex 1)
        (if float?
          (mir-code-pfx-mem! c 0 false 1 0x11 src2 src1 dst scale imm)
          (mir-code-pfx-mem! c 2 false 1 0x7f src2 src1 dst scale imm))]
      [(and (= cc mir-fp-mov) vec?)
        (set! c.vex 1)
        (if float?
          (mir-code-pfx-rr! c 0 false 1 0x10 dst src1)
          (mir-code-pfx-rr! c 2 false 1 0x6f dst src1))]
      [(= cc mir-fp-vop)
        (let
          [k : i64 (bit-and flags 63)]
          [mem? : bool (!= (bit-and flags mir-vop-mem-flag) 0)]
          [l : i64
            (if (= (bit-and flags mir-vex-l0-flag) 0)
              1
              0)]
          [code : i64 (mir-fp-vop-vex-code k)]
          [two? : bool (!= (bit-and (shr code 24) 1) 0)]
          [vv : i64
            (cond [two? 0] [mem? (bit-and (shr scale 3) 15)] [else src1])]
          (cond
            [(and (= k mir-vop-vzeroupper) (not mem?) (= l 1))
              (mir-code-byte! c 0xc5)
              (mir-code-byte! c 0xf8)
              (mir-code-byte! c 0x77)]
            [(or
                (< code 0)
                (> vv 15)
                (and (mir-vop-mem-only? k) (not mem?))
                (and (= k mir-vop-vblendvpd) (or mem? (< imm 0) (> imm 15))))
              (set! c.valid false)]
            [else
              (set! c.vex (+ l (* 2 vv)))
              (if mem?
                (mir-code-pfx-mem!
                  c
                  (bit-and (shr code 8) 3)
                  (!= (bit-and (shr code 20) 1) 0)
                  (bit-and (shr code 16) 15)
                  (bit-and code 0xff)
                  dst
                  src1
                  src2
                  (bit-and scale 3)
                  imm)
                (mir-code-pfx-rr!
                  c
                  (bit-and (shr code 8) 3)
                  (!= (bit-and (shr code 20) 1) 0)
                  (bit-and (shr code 16) 15)
                  (bit-and code 0xff)
                  dst
                  (if two?
                    src1
                    src2)))
              (when (= k mir-vop-vblendvpd) (mir-code-byte! c (* imm 16)))]))]
      [(= cc mir-fp-vimm)
        (let
          [k : i64 (bit-and flags 63)]
          [l : i64
            (if (= (bit-and flags mir-vex-l0-flag) 0)
              1
              0)]
          [code : i64 (mir-fp-vimm-code k)]
          [digit : i64 (bit-and (shr code 8) 0xff)]
          (cond
            [(or (< imm 0) (> imm 255) (> dst 15) (> src1 15))
              (set! c.valid false)]
            [(and (= k mir-vimm-vextracti128) (= l 1))
              (set! c.vex 1)
              (mir-code-pfx-rr! c 1 false 3 0x39 src1 dst)
              (mir-code-field! c imm 1 false)]
            [(= k mir-vimm-pslldq)
              (set! c.vex (+ l (* 2 dst)))
              (mir-code-pfx-rr! c 1 false 1 0x73 7 src1)
              (mir-code-field! c imm 1 false)]
            [(and (= k mir-vimm-vpermq) (= l 1))
              (set! c.vex 1)
              (mir-code-pfx-rr! c 1 true 3 0x00 dst src1)
              (mir-code-field! c imm 1 false)]
            [(and (= k mir-vimm-vperm2i128) (= l 1) (<= src2 15))
              (set! c.vex (+ 1 (* 2 src2)))
              (mir-code-pfx-rr! c 1 false 3 0x46 dst src1)
              (mir-code-field! c imm 1 false)]
            [(not (mir-fp-vimm-vex? k)) (set! c.valid false)]
            [(= digit 8)
              (set! c.vex l)
              (mir-code-pfx-rr!
                c
                (shr code 16)
                false
                1
                (bit-and code 0xff)
                dst
                src1)
              (mir-code-field! c imm 1 false)]
            [else
              (set! c.vex (+ l (* 2 dst)))
              (mir-code-pfx-rr!
                c
                (shr code 16)
                false
                1
                (bit-and code 0xff)
                digit
                src1)
              (mir-code-field! c imm 1 false)]))]
      [else (set! c.valid false)])))

;; The EVEX.512 forms of `mir-op-fp` (`mir-fp-evex?` widths, opmask
;; `width & 7`, zeroing `width & 8`): ZMM load/store/move in both domains,
;; `mir-fp-vop` (memory operands as the VEX ones, displacement compressed by
;; the access size) and `mir-fp-vimm`; the opmask operations are VEX encoded.
(define (mir-encode-evex!
  [c : (&mut MirCode)]
  [width : i64]
  [cc : i64]
  [dst : i64]
  [src1 : i64]
  [src2 : i64]
  [scale : i64]
  [flags : i64]
  [imm : i64]) : unit
  (let
    [m : i64 (- width mir-fp-evex-width)]
    [float? : bool (= flags mir-fp-vec-float-flag)]
    [vec? : bool (or float? (= flags mir-fp-vec-int-flag))]
    [vex-m : i64 (mir-code-evex-vex 0 m 6)]
    (cond
      ;; Zeroing without an opmask (`{k0}{z}`) raises #UD.
      [(= m 8) (set! c.valid false)]
      [(and (= cc mir-fp-load) vec?)
        (set! c.vex vex-m)
        (if float?
          (mir-code-pfx-mem! c 0 false 1 0x10 dst src1 src2 scale imm)
          (mir-code-pfx-mem! c 2 true 1 0x6f dst src1 src2 scale imm))]
      [(and (= cc mir-fp-store) vec? (< m 8))
        (set! c.vex vex-m)
        (if float?
          (mir-code-pfx-mem! c 0 false 1 0x11 src2 src1 dst scale imm)
          (mir-code-pfx-mem! c 2 true 1 0x7f src2 src1 dst scale imm))]
      [(and (= cc mir-fp-mov) vec?)
        (set! c.vex vex-m)
        (if float?
          (mir-code-pfx-rr! c 0 false 1 0x10 dst src1)
          (mir-code-pfx-rr! c 2 true 1 0x6f dst src1))]
      [(= cc mir-fp-vop)
        (let
          [k : i64 (bit-and flags 63)]
          [mem? : bool (!= (bit-and flags mir-vop-mem-flag) 0)]
          [code : i64 (mir-fp-vop-evex-code k)]
          [two? : bool (!= (bit-and (shr code 24) 1) 0)]
          [vv : i64
            (cond [two? 0] [mem? (bit-and (shr scale 3) 15)] [else src1])]
          (cond
            [(and
                (or
                  (= k mir-vop-kandw)
                  (= k mir-vop-kmovw-g2k)
                  (= k mir-vop-kmovw-k2k))
                (or mem? (!= m 0) (> dst 7)))
              (set! c.valid false)]
            [(= k mir-vop-kandw)
              (when (or (> src1 7) (> src2 7)) (set! c.valid false))
              (set! c.vex (+ 1 (* 2 src1)))
              (mir-code-pfx-rr! c 0 false 1 0x41 dst src2)]
            [(= k mir-vop-kmovw-g2k)
              (set! c.vex 0)
              (mir-code-pfx-rr! c 0 false 1 0x92 dst src1)]
            [(= k mir-vop-kmovw-k2k)
              (when (> src1 7) (set! c.valid false))
              (set! c.vex 0)
              (mir-code-pfx-rr! c 0 false 1 0x90 dst src1)]
            [(or
                (< code 0)
                (> vv 15)
                (and mem? (= k mir-vop-vpbroadcastq-gp))
                (and (mir-vop-k-dst? k) (or (!= m 0) (> dst 7))))
              (set! c.valid false)]
            [else
              (set! c.vex (mir-code-evex-vex vv m (bit-and (shr code 28) 7)))
              (if mem?
                (mir-code-pfx-mem!
                  c
                  (bit-and (shr code 8) 3)
                  (!= (bit-and (shr code 20) 1) 0)
                  (bit-and (shr code 16) 15)
                  (bit-and code 0xff)
                  dst
                  src1
                  src2
                  (bit-and scale 3)
                  imm)
                (mir-code-pfx-rr!
                  c
                  (bit-and (shr code 8) 3)
                  (!= (bit-and (shr code 20) 1) 0)
                  (bit-and (shr code 16) 15)
                  (bit-and code 0xff)
                  dst
                  (if two?
                    src1
                    src2)))
              (when (= k mir-vop-vpcmpeqq-k) (mir-code-byte! c 0))]))]
      [(= cc mir-fp-vimm)
        (let
          [k : i64 (bit-and flags 63)]
          (cond
            [(or (< imm 0) (> imm 255) (> dst 15) (> src1 15) (> src2 15))
              (set! c.valid false)]
            [(= k mir-vimm-valignq)
              (set! c.vex (mir-code-evex-vex src1 m 6))
              (mir-code-pfx-rr! c 1 true 3 0x03 dst src2)
              (mir-code-field! c imm 1 false)]
            [(and (= k mir-vimm-vextracti64x4) (= m 0))
              (set! c.vex vex-m)
              (mir-code-pfx-rr! c 1 true 3 0x3b src1 dst)
              (mir-code-field! c imm 1 false)]
            [else (set! c.valid false)]))]
      [else (set! c.valid false)])))

(define (mir-encode-fp!
  [c : (&mut MirCode)]
  [width : i64]
  [cc : i64]
  [dst : i64]
  [src1 : i64]
  [src2 : i64]
  [scale : i64]
  [flags : i64]
  [imm : i64]) : unit
  (let
    [w48? : bool (or (= width 4) (= width 8))]
    [ss-pp : i64
      (if (= width 4)
        2
        3)]
    [ps-pp : i64
      (if (= width 4)
        0
        1)]
    (when
      (= width mir-fp-vex-width)
      (mir-encode-vex! c cc dst src1 src2 scale flags imm)
      (return unit))
    (when
      (mir-fp-evex? width)
      (mir-encode-evex! c width cc dst src1 src2 scale flags imm)
      (return unit))
    (cond
      [(= cc mir-fp-load)
        (cond
          [(and w48? (= flags 0))
            (mir-code-pfx-mem! c ss-pp false 1 0x10 dst src1 src2 scale imm)]
          [(and w48? (= flags mir-fp-vec-flag))
            (if (= width 4)
              (mir-code-pfx-mem! c 0 false 1 0x10 dst src1 src2 scale imm)
              (mir-code-pfx-mem! c 2 false 1 0x6f dst src1 src2 scale imm))]
          [else (set! c.valid false)])]
      [(= cc mir-fp-store)
        (cond
          [(and w48? (= flags 0))
            (mir-code-pfx-mem! c ss-pp false 1 0x11 src2 src1 dst scale imm)]
          [(and w48? (= flags mir-fp-vec-flag))
            (if (= width 4)
              (mir-code-pfx-mem! c 0 false 1 0x11 src2 src1 dst scale imm)
              (mir-code-pfx-mem! c 2 false 1 0x7f src2 src1 dst scale imm))]
          [else (set! c.valid false)])]
      [(= cc mir-fp-mov)
        (cond
          [(and w48? (= flags 0))
            (mir-code-pfx-rr! c ps-pp false 1 0x28 dst src1)]
          [(and w48? (= flags 1))
            (mir-code-pfx-rr! c ss-pp false 1 0x10 dst src1)]
          [(and (= width 8) (= flags mir-fp-vec-flag))
            (mir-code-pfx-rr! c 1 false 1 0x6f dst src1)]
          [else (set! c.valid false)])]
      [(= cc mir-fp-vop)
        (let
          [code : i64 (mir-fp-vop-code flags)]
          (if (and (or w48? (= width 16)) (>= code 0))
            (mir-code-pfx-rr!
              c
              (shr code 8)
              false
              1
              (bit-and code 0xff)
              dst
              src1)
            (set! c.valid false)))]
      [(= cc mir-fp-vimm)
        (let
          [code : i64 (mir-fp-vimm-code flags)]
          [digit : i64 (bit-and (shr code 8) 0xff)]
          (if (and (or w48? (= width 16)) (>= code 0) (>= imm 0) (<= imm 255))
            (begin
              (if (= digit 8)
                (mir-code-pfx-rr!
                  c
                  (shr code 16)
                  false
                  1
                  (bit-and code 0xff)
                  dst
                  src1)
                (mir-code-pfx-rr!
                  c
                  (shr code 16)
                  false
                  1
                  (bit-and code 0xff)
                  digit
                  dst))
              (mir-code-field! c imm 1 false))
            (set! c.valid false)))]
      [(= cc mir-fp-arith)
        (if (and w48? (= (bit-and flags (bit-not 7)) 0))
          (let
            [kind : i64 (bit-and flags 3)]
            [op : i64
              (cond
                [(= kind 0) 0x58]
                [(= kind 1) 0x5c]
                [(= kind 2) 0x59]
                [else 0x5e])]
            (if (!= (bit-and flags 4) 0)
              (mir-code-pfx-mem! c ss-pp false 1 op dst src1 src2 scale imm)
              (mir-code-pfx-rr! c ss-pp false 1 op dst src1)))
          (set! c.valid false))]
      [(= cc mir-fp-sqrt)
        (if (and w48? (= (bit-and flags (bit-not 1)) 0))
          (if (!= (bit-and flags 1) 0)
            (mir-code-pfx-mem! c ss-pp false 1 0x51 dst src1 src2 scale imm)
            (mir-code-pfx-rr! c ss-pp false 1 0x51 dst src1))
          (set! c.valid false))]
      [(= cc mir-fp-neg)
        (if (and w48? (= flags 0))
          (mir-code-pfx-mem! c ps-pp false 1 0x57 dst src1 src2 scale imm)
          (set! c.valid false))]
      [(= cc mir-fp-cmp)
        (if (and w48? (= (bit-and flags (bit-not 1)) 0))
          (if (!= (bit-and flags 1) 0)
            (mir-code-pfx-mem! c ps-pp false 1 0x2e dst src1 src2 scale imm)
            (mir-code-pfx-rr! c ps-pp false 1 0x2e dst src1))
          (set! c.valid false))]
      [(= cc mir-fp-cvt-ff)
        (if (and w48? (= (bit-and flags (bit-not 1)) 0))
          (let
            [pp : i64
              (if (= width 4)
                3
                2)]
            (if (!= (bit-and flags 1) 0)
              (mir-code-pfx-mem! c pp false 1 0x5a dst src1 src2 scale imm)
              (mir-code-pfx-rr! c pp false 1 0x5a dst src1)))
          (set! c.valid false))]
      [(= cc mir-fp-cvt-i2f)
        (if (and w48? (= (bit-and flags (bit-not 3)) 0))
          (let
            [rw : bool (!= (bit-and flags 1) 0)]
            (if (!= (bit-and flags 2) 0)
              (mir-code-pfx-mem! c ss-pp rw 1 0x2a dst src1 src2 scale imm)
              (mir-code-pfx-rr! c ss-pp rw 1 0x2a dst src1)))
          (set! c.valid false))]
      [(= cc mir-fp-cvt-f2i)
        (if (and w48? (= flags 0))
          (mir-code-pfx-rr! c ss-pp true 1 0x2c dst src1)
          (set! c.valid false))]
      [(= cc mir-fp-g2x)
        (cond
          [(and w48? (= flags 0))
            (mir-code-pfx-rr! c 1 (= width 8) 1 0x6e dst src1)]
          [(and (= width 8) (= flags mir-fp-vex-movq-flag))
            (set! c.vex 0)
            (mir-code-pfx-rr! c 1 true 1 0x6e dst src1)]
          [else (set! c.valid false)])]
      [(= cc mir-fp-x2g)
        (cond
          [(and w48? (= flags 0))
            (mir-code-pfx-rr! c 1 (= width 8) 1 0x7e src1 dst)]
          [(and (= width 8) (= flags mir-fp-vex-movq-flag))
            (set! c.vex 0)
            (mir-code-pfx-rr! c 1 true 1 0x7e src1 dst)]
          [(and (= width 4) (= flags mir-fp-vec-flag))
            (mir-code-pfx-rr! c 1 false 1 0xd7 dst src1)]
          [else (set! c.valid false)])]
      [(= cc mir-fp-logic)
        (if (and w48? (or (= flags 0) (= flags 1)))
          (let
            [op : i64
              (if (= flags 0)
                0x57
                0x54)]
            (mir-code-pfx-rr! c ps-pp false 1 op dst src1))
          (set! c.valid false))]
      [(= cc mir-fp-minmax)
        (if (and w48? (= (bit-and flags (bit-not 3)) 0))
          (let
            [op : i64
              (if (!= (bit-and flags 1) 0)
                0x5f
                0x5d)]
            (if (!= (bit-and flags 2) 0)
              (mir-code-pfx-mem! c ss-pp false 1 op dst src1 src2 scale imm)
              (mir-code-pfx-rr! c ss-pp false 1 op dst src1)))
          (set! c.valid false))]
      [(= cc mir-fp-cmps)
        (if (and w48? (= flags 0) (>= imm 0) (<= imm 7))
          (begin
            (mir-code-pfx-rr! c ss-pp false 1 0xc2 dst src1)
            (mir-code-field! c imm 1 false))
          (set! c.valid false))]
      [(= cc mir-fp-bsr)
        (if (and (= width 8) (= flags 0))
          (mir-code-pfx-rr! c 0 true 1 0xbd dst src1)
          (set! c.valid false))]
      [(= cc mir-fp-bts-ri)
        (if (and (= width 8) (= flags 0) (>= imm 0) (<= imm 63))
          (begin
            (mir-code-pfx-rr! c 0 true 1 0xba 5 dst)
            (mir-code-field! c imm 1 false))
          (set! c.valid false))]
      [else (set! c.valid false)])))

;; The sign-extended imm8 form of the 0x83 group, also for 16/32-bit
;; immediates that only differ in their high ones.
(define (mir-short-imm? [imm : i64] [width : i64]) : bool
  (and
    (> width 1)
    (or
      (enc.signed-fit? imm 1)
      (and
        (< width 8)
        (let
          [limit : i64 (shl (cast 1 : i64) (* width 8))]
          (and (>= imm (- limit 128)) (< imm limit)))))))

(define (mir-group-imm-opcode [width : i64] [short : bool]) : i64
  (cond [(= width 1) 0x80] [short 0x83] [else 0x81]))

(define (mir-code-group-imm!
  [c : (&mut MirCode)]
  [short : bool]
  [imm : i64]
  [width : i64]) : unit
  (if short
    (mir-code-byte! c imm)
    (mir-code-imm! c imm width)))

;; `op $imm, %reg` of the 0x80 group, with the short accumulator form.
(define (mir-code-group-imm-reg!
  [c : (&mut MirCode)]
  [width : i64]
  [group : i64]
  [imm : i64]
  [reg : i64]) : unit
  (let
    [short : bool (mir-short-imm? imm width)]
    (if (and (not short) (= reg 0))
      (mir-code-op!
        c
        width
        0
        false
        0
        (+
          (* group 8)
          (if (= width 1)
            4
            5)))
      (mir-code-rr!
        c
        width
        0
        (mir-group-imm-opcode width short)
        group
        false
        reg
        (= width 1)))
    (mir-code-group-imm! c short imm width)))

(define (mir-code-group-imm-mem!
  [c : (&mut MirCode)]
  [width : i64]
  [group : i64]
  [imm : i64]
  [base : i64]
  [idx : i64]
  [scale : i64]
  [disp : i64]) : unit
  (let
    [short : bool (mir-short-imm? imm width)]
    (mir-code-mem!
      c
      width
      0
      (mir-group-imm-opcode width short)
      group
      false
      base
      idx
      scale
      disp)
    (mir-code-group-imm! c short imm width)))

(define (mir-code-load!
  [c : (&mut MirCode)]
  [width : i64]
  [signed : bool]
  [dst : i64]
  [base : i64]
  [idx : i64]
  [scale : i64]
  [disp : i64]) : unit
  (cond
    [(= width 8) (mir-code-mem! c 8 0 0x8b dst false base idx scale disp)]
    [(= width 4)
      (if signed
        (mir-code-mem! c 8 0 0x63 dst false base idx scale disp)
        (mir-code-mem! c 4 0 0x8b dst false base idx scale disp))]
    [(= width 2)
      (if signed
        (mir-code-mem! c 8 1 0xbf dst false base idx scale disp)
        (mir-code-mem! c 4 1 0xb7 dst false base idx scale disp))]
    [signed (mir-code-mem! c 8 1 0xbe dst false base idx scale disp)]
    [else (mir-code-mem! c 4 1 0xb6 dst false base idx scale disp)]))

;; Byte stores and moves for widths other than 2, 4 and 8.
(define (mir-store-width [width : i64]) : i64
  (if (or (= width 8) (= width 4) (= width 2))
    width
    1))

(define (mir-code-store-reg!
  [c : (&mut MirCode)]
  [width : i64]
  [src : i64]
  [base : i64]
  [idx : i64]
  [scale : i64]
  [disp : i64]) : unit
  (let
    [w : i64 (mir-store-width width)]
    (mir-code-mem!
      c
      w
      0
      (if (= w 1)
        0x88
        0x89)
      src
      (= w 1)
      base
      idx
      scale
      disp)))

(define (mir-alu-group [alu : i64]) : i64
  (cond
    [(= alu mir-alu-add) 0]
    [(= alu mir-alu-sub) 5]
    [(= alu mir-alu-and) 4]
    [(= alu mir-alu-or) 1]
    [(= alu mir-alu-adc) 2]
    [(= alu mir-alu-sbb) 3]
    [else 6]))

(define (mir-shift-group [kind : i64]) : i64
  (cond
    [(= kind mir-shift-shl) 4]
    [(= kind mir-shift-shr) 5]
    [(= kind mir-shift-sar) 7]
    [else 1]))

;; Condition codes outside b/ae/e/ne/be/a/s/ns/l/ge/le select g.
(define (mir-condition [cc : i64]) : i64
  (if (or (and (>= cc 2) (<= cc 9)) (and (>= cc 12) (<= cc 14)))
    cc
    15))

(define (mir-byte-lane [width : i64]) : i64
  (if (= width 1)
    0
    1))

;; Encode every non-branch MIR opcode; anything else leaves `c` invalid.
(define (mir-encode-instr! [c : (&mut MirCode)] [ins : (& MirInstr)]) : unit
  (let
    [opcode : i64 (cast ins.op : i64)]
    [width : i64 (cast ins.width : i64)]
    [cc : i64 (cast ins.cc : i64)]
    [dst : i64 (cast ins.dst : i64)]
    [src1 : i64 (cast ins.src1 : i64)]
    [src2 : i64 (cast ins.src2 : i64)]
    [scale : i64 (cast ins.scale : i64)]
    [flags : i64 (cast ins.flags : i64)]
    [imm : i64 ins.imm]
    [byte : bool (= width 1)]
    [lane : i64 (mir-byte-lane width)]
    ;; store-i / cmp-mi / test-mi pack a displacement beside the immediate.
    [disp : i64
      (if (!= flags 0)
        (mir-unpack-disp imm)
        0)]
    [val : i64
      (if (!= flags 0)
        (mir-unpack-imm imm width)
        imm)]
    (cond
      ;; `adc`/`sbb` are spelled `adcq`/`sbbq`: their register operands must be 64-bit.
      [(and
          (or
            (= opcode mir-op-alu-rr)
            (= opcode mir-op-alu-ri)
            (= opcode mir-op-alu-rm)
            (= opcode mir-op-alu-rm-sym)
            (= opcode mir-op-alu-mr))
          (or (= cc mir-alu-adc) (= cc mir-alu-sbb))
          (!= width 8))
        (set! c.valid false)]
      [(and
          (or
            (= opcode mir-op-alu-rr)
            (= opcode mir-op-alu-ri)
            (= opcode mir-op-alu-rm-sym)
            (= opcode mir-op-alu-mr)
            (= opcode mir-op-alu-mi))
          (= cc mir-alu-imul))
        (set! c.valid false)]
      [(= opcode mir-op-mov-rr)
        (mir-code-rr!
          c
          (if (= width 4)
            4
            8)
          0
          0x89
          src1
          false
          dst
          false)]
      [(= opcode mir-op-mov-ri)
        (cond
          [(and (= imm 0) (= flags 0))
            (mir-code-rr! c 4 0 0x31 dst false dst false)]
          [(and (>= imm 0) (<= imm 4294967295))
            (mir-code-plus-r! c 4 0xb8 dst)
            (mir-code-le! c imm 4)]
          [(enc.signed-fit? imm 4)
            (mir-code-rr! c 8 0 0xc7 0 false dst false)
            (mir-code-le! c imm 4)]
          [else
            (mir-code-plus-r! c 8 0xb8 dst)
            (mir-code-le! c imm 8)])]
      [(= opcode mir-op-mov-zx)
        (if byte
          (mir-code-rr! c 4 1 0xb6 dst false src1 true)
          (mir-code-rr! c 4 1 0xb7 dst false src1 false))]
      [(= opcode mir-op-mov-sx)
        (cond
          [byte (mir-code-rr! c 8 1 0xbe dst false src1 true)]
          [(= width 2) (mir-code-rr! c 8 1 0xbf dst false src1 false)]
          [else (mir-code-rr! c 8 0 0x63 dst false src1 false)])]
      [(= opcode mir-op-load)
        (mir-code-load! c width (!= flags 0) dst src1 src2 scale imm)]
      [(= opcode mir-op-load-sym)
        (mir-code-load! c width (!= flags 0) dst -1 mir-no-reg 0 0)]
      [(= opcode mir-op-store-r)
        (mir-code-store-reg! c width src2 src1 dst scale imm)]
      [(= opcode mir-op-store-sym)
        (mir-code-store-reg! c width src2 -1 mir-no-reg 0 0)]
      [(= opcode mir-op-store-i)
        (let
          [w : i64 (mir-store-width width)]
          (mir-code-mem!
            c
            w
            0
            (if (= w 1)
              0xc6
              0xc7)
            0
            false
            src1
            dst
            scale
            disp)
          (mir-code-imm! c val w))]
      [(and (= opcode mir-op-lea-sym) (= width 4))
        (mir-code-plus-r! c 4 0xb8 dst)
        (set! c.fixup-at c.len)
        (set! c.fixup (Absolute))
        (mir-code-le! c 0 4)]
      [(= opcode mir-op-lea-sym)
        (mir-code-mem! c 8 0 0x8d dst false -1 mir-no-reg 0 0)]
      [(= opcode mir-op-lea-idx)
        (mir-code-mem!
          c
          (if (= width 4)
            4
            8)
          0
          0x8d
          dst
          false
          src1
          src2
          scale
          imm)]
      [(= opcode mir-op-alu-rr)
        (mir-code-rr!
          c
          width
          0
          (+ (* (mir-alu-group cc) 8) lane)
          src1
          byte
          dst
          byte)]
      [(= opcode mir-op-alu-ri)
        (mir-code-group-imm-reg! c width (mir-alu-group cc) imm dst)]
      [(= opcode mir-op-alu-rm)
        (if (= cc mir-alu-imul)
          (if byte
            (set! c.valid false)
            (mir-code-mem! c width 1 0xaf dst false src1 src2 scale imm))
          (mir-code-mem!
            c
            width
            0
            (+ (* (mir-alu-group cc) 8) (+ lane 2))
            dst
            byte
            src1
            src2
            scale
            imm))]
      [(= opcode mir-op-alu-rm-sym)
        (mir-code-mem!
          c
          width
          0
          (+ (* (mir-alu-group cc) 8) (+ lane 2))
          dst
          byte
          -1
          mir-no-reg
          0
          0)]
      [(= opcode mir-op-alu-mr)
        (mir-code-mem!
          c
          width
          0
          (+ (* (mir-alu-group cc) 8) lane)
          dst
          byte
          src1
          src2
          scale
          imm)]
      [(= opcode mir-op-alu-mi)
        (mir-code-group-imm-mem!
          c
          (if (or (= cc mir-alu-adc) (= cc mir-alu-sbb))
            8
            width)
          (mir-alu-group cc)
          (mir-unpack-imm imm width)
          src1
          src2
          scale
          (mir-unpack-disp imm))]
      [(= opcode mir-op-imul-rm-sym)
        (if byte
          (set! c.valid false)
          (mir-code-mem! c width 1 0xaf dst false -1 mir-no-reg 0 0))]
      [(= opcode mir-op-muldiv)
        (if (or (= width 4) (= width 8))
          (mir-code-rr!
            c
            width
            0
            0xf7
            (if (< cc 3)
              (+ 4 cc)
              7)
            false
            src1
            false)
          (set! c.valid false))]
      [(= opcode mir-op-cxt)
        (when (= width 8) (mir-code-byte! c 0x48))
        (mir-code-byte! c 0x99)]
      [(= opcode mir-op-load-sym-idx)
        (if (= width 4)
          (mir-code-mem! c 4 0 0x8b dst false -2 src2 scale 0)
          (mir-code-mem! c 8 1 0xbf dst false -2 src2 scale 0))]
      [(= opcode mir-op-jmp-r) (mir-code-rr! c 4 0 0xff 4 false src1 false)]
      [(= opcode mir-op-call-r) (mir-code-rr! c 4 0 0xff 2 false src1 false)]
      [(= opcode mir-op-call-m)
        (mir-code-mem! c 4 0 0xff 2 false src1 src2 scale imm)]
      [(= opcode mir-op-sys)
        (cond
          [(= cc 0)
            (mir-code-byte! c 0x0f)
            (mir-code-byte! c 0x05)]
          [(= cc 1)
            (mir-code-byte! c 0x0f)
            (mir-code-byte! c 0xa2)]
          [(= cc 2)
            (mir-code-byte! c 0x0f)
            (mir-code-byte! c 0x01)
            (mir-code-byte! c 0xd0)]
          [else (set! c.valid false)])]
      [(= opcode mir-op-rep-stosq)
        (mir-code-byte! c 0xf3)
        (mir-code-byte! c 0x48)
        (mir-code-byte! c 0xab)]
      [(= opcode mir-op-atomic)
        (if (and (or (= width 4) (= width 8)) (<= cc 3))
          (cond
            [(= cc 0)
              (mir-code-mem! c width 0 0x87 dst false src1 src2 scale imm)]
            [(= cc 1)
              (mir-code-byte! c 0xf0)
              (mir-code-mem! c width 0 0x01 dst false src1 src2 scale imm)]
            [(= cc 2)
              (mir-code-byte! c 0xf0)
              (mir-code-mem! c width 1 0xc1 dst false src1 src2 scale imm)]
            [else
              (mir-code-byte! c 0xf0)
              (mir-code-mem! c width 1 0xb1 dst false src1 src2 scale imm)])
          (set! c.valid false))]
      [(= opcode mir-op-imul-rr)
        (if byte
          (set! c.valid false)
          (mir-code-rr! c width 1 0xaf dst false src1 false))]
      [(= opcode mir-op-imul-ri)
        (if byte
          (set! c.valid false)
          (let
            [short : bool (mir-short-imm? imm width)]
            (mir-code-rr!
              c
              width
              0
              (if short
                0x6b
                0x69)
              dst
              false
              src1
              false)
            (mir-code-group-imm! c short imm width)))]
      [(= opcode mir-op-shift-imm)
        (cond
          [(and (= cc mir-shift-ror) (< width 4)) (set! c.valid false)]
          [(= imm 1)
            (mir-code-rr!
              c
              width
              0
              (+ 0xd0 lane)
              (mir-shift-group cc)
              false
              dst
              byte)]
          [else
            (mir-code-rr!
              c
              width
              0
              (+ 0xc0 lane)
              (mir-shift-group cc)
              false
              dst
              byte)
            (mir-code-field! c imm 1 false)])]
      [(= opcode mir-op-shift-cl)
        (if (and (= cc mir-shift-ror) (< width 4))
          (set! c.valid false)
          (mir-code-rr!
            c
            width
            0
            (+ 0xd2 lane)
            (mir-shift-group cc)
            false
            dst
            byte))]
      [(= opcode mir-op-neg) (mir-code-rr! c 8 0 0xf7 3 false dst false)]
      [(= opcode mir-op-not) (mir-code-rr! c 8 0 0xf7 2 false dst false)]
      [(= opcode mir-op-inc)
        (mir-code-rr! c width 0 (+ 0xfe lane) 0 false dst byte)]
      [(= opcode mir-op-dec)
        (mir-code-rr! c width 0 (+ 0xfe lane) 1 false dst byte)]
      [(= opcode mir-op-cmp-rr)
        (mir-code-rr! c width 0 (+ 0x38 lane) src2 byte src1 byte)]
      [(= opcode mir-op-cmp-ri) (mir-code-group-imm-reg! c width 7 imm src1)]
      [(= opcode mir-op-cmp-mr)
        (mir-code-mem!
          c
          width
          0
          (+
            (if (!= cc 0)
              0x3a
              0x38)
            lane)
          dst
          byte
          src1
          src2
          scale
          imm)]
      [(= opcode mir-op-cmp-mi)
        (mir-code-group-imm-mem! c width 7 val src1 src2 scale disp)]
      [(= opcode mir-op-test-rr)
        (mir-code-rr! c width 0 (+ 0x84 lane) src2 byte src1 byte)]
      [(= opcode mir-op-test-ri)
        (if (= src1 0)
          (mir-code-op! c width 0 false 0 (+ 0xa8 lane))
          (mir-code-rr! c width 0 (+ 0xf6 lane) 0 false src1 byte))
        (mir-code-imm! c imm width)]
      [(= opcode mir-op-test-mi)
        (mir-code-mem! c width 0 (+ 0xf6 lane) 0 false src1 dst scale disp)
        (mir-code-imm! c val width)]
      [(= opcode mir-op-setcc)
        (mir-code-rr! c 1 1 (+ 0x90 (mir-condition cc)) 0 false dst true)]
      [(= opcode mir-op-cmovcc)
        (mir-code-rr! c 8 1 (+ 0x40 (mir-condition cc)) dst false src1 false)]
      ;; `btl` at width 4 takes its offset modulo 32, else `btq`.
      [(= opcode mir-op-bt)
        (let
          [bw : i64
            (if (= width 4)
              4
              8)]
          (if (= src1 mir-no-reg)
            (begin
              (mir-code-rr! c bw 1 0xba 4 false dst false)
              (mir-code-field! c imm 1 false))
            (mir-code-rr! c bw 1 0xa3 src1 false dst false)))]
      [(= opcode mir-op-xorps-zero)
        (mir-code-rr! c 16 1 0x57 dst false dst false)]
      [(= opcode mir-op-load-xmm)
        (mir-code-mem! c 16 1 0x10 dst false src1 src2 scale imm)]
      [(= opcode mir-op-store-xmm)
        (mir-code-mem! c 16 1 0x11 src2 false src1 dst scale imm)]
      [(= opcode mir-op-push-r) (mir-code-plus-r! c 4 0x50 src1)]
      [(= opcode mir-op-pop-r) (mir-code-plus-r! c 4 0x58 dst)]
      [(= opcode mir-op-ret) (mir-code-byte! c 0xc3)]
      [(= opcode mir-op-leave) (mir-code-byte! c 0xc9)]
      [(= opcode mir-op-ud2)
        (mir-code-byte! c 0x0f)
        (mir-code-byte! c 0x0b)]
      [(= opcode mir-op-fp)
        (mir-encode-fp! c width cc dst src1 src2 scale flags imm)]
      [else (set! c.valid false)])))

;; The end of block `b`'s instructions.
(define (mir-block-end
  [object-unit : (& MirObjectUnit)]
  [fu : (& MirFunctionUnit)]
  [b : i64]) : i64
  (if (< (+ b 1) fu.block-count)
    (array-ref object-unit.fn-block-starts.slots (+ fu.block-start (+ b 1)))
    (+ fu.instr-start fu.instr-len)))

;; The MIR block that `ins` names: the target of a `jmp` or `jcc`, or the block
;; a switch entry's label stands for. -1 for every other instruction. Every
;; pass that asks which blocks are entered, or moves an entry to another
;; block, goes through here, so none can miss a form.
(define (mir-instr-block [ins : (& MirInstr)]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    (cond
      [(or (= op mir-op-jmp) (= op mir-op-jcc)) ins.imm]
      [(= op mir-op-blk-label) (bit-and ins.imm 0xfffff)]
      [else -1])))

;; Make `ins`, which names a block (`mir-instr-block`), name `blk`.
(define (mir-instr-set-block! [ins : (&mut MirInstr)] [blk : i64]) : unit
  (set!
    ins.imm
    (if (= (cast ins.op : i64) mir-op-blk-label)
      (bit-or (shl (shr ins.imm 20) 20) blk)
      blk)))

;; Whether `ins`, ending block `b`, is a `jmp` to a later block that the code
;; after it already starts (`lands`, per block, the first that emits code).
(define (mir-jmp-lands?
  [ins : (& MirInstr)]
  [b : i64]
  [lands : (& (__tl_dyn-array i64))]) : bool
  (and
    (= (cast ins.op : i64) mir-op-jmp)
    (> ins.imm b)
    (< ins.imm (- (array-length lands) 1))
    (>= (array-ref lands (+ b 1)) ins.imm)))

;; Encoded size of `ins` in bytes: direct calls and tail jumps take a rel32,
;; labels nothing, and block/local jumps are sized by the layout (0 here).
(define (mir-instr-bytes [ins : (& MirInstr)]) : i64
  (let
    [opcode : i64 (cast ins.op : i64)]
    (cond
      [(or
          (= opcode mir-op-call-sym)
          (= opcode mir-op-jmp-sym)
          (= opcode mir-op-call-helper))
        5]
      [(and (= opcode mir-op-sys) (= (cast ins.cc : i64) 3)) 21]
      [(and (= opcode mir-op-sys) (= (cast ins.cc : i64) 4)) 23]
      [(or
          (= opcode mir-op-jmp)
          (= opcode mir-op-jcc)
          (= opcode mir-op-jcc-local)
          (= opcode mir-op-label)
          (= opcode mir-op-blk-label)
          (= opcode mir-op-local))
        0]
      [else
        (let
          [code (mir-code-new)]
          (mir-encode-instr! (&mut code) ins)
          code.len)])))

;; Local label `k` (rebased to a unit-wide label count at commit).
(define (mir-local-name [k : i64]) : String
  (str_cat.str-cat ".Lmir_l" (string.int->string k)))

;; Emit inline `tl_tls_current_arena_load` (cc=3) or `store` (cc=4).
;; `flags` bit 0 selects Win64 (`%gs:0x28`) vs Linux (`%fs:tl_current_arena@tpoff`),
;; and bit 1 selects `__tl_null_arena` (`external-runtime?`) vs `.L_tl_null_arena`.
(define (mir-emit-tls-arena! [image : (&mut asm.Image)] [ins : (& MirInstr)]) : asm.Status
  (let
    [cc : i64 (cast ins.cc : i64)]
    [src1 : i64 (cast ins.src1 : i64)]
    [flags : i64 (cast ins.flags : i64)]
    [win64? : bool (!= (bit-and flags 1) 0)]
    [null-sym : String
      (if (!= (bit-and flags 2) 0)
        "__tl_null_arena"
        ".L_tl_null_arena")]
    (when
      (!= win64? image.coff)
      (return (Err "mir: tls current arena target mismatch")))
    (when
      (and (= cc 4) (or (< src1 0) (> src1 15)))
      (return (Err "mir: invalid tls current arena register")))
    (let
      [c (mir-code-new)]
      (if (= cc 3)
        (begin
          ;; movq %fs:tl_current_arena@tpoff, %rax  /  movq %gs:0x28, %rax
          (mir-code-byte!
            (&mut c)
            (if win64?
              0x65
              0x64))
          (mir-code-byte! (&mut c) 0x48)
          (mir-code-byte! (&mut c) 0x8b)
          (mir-code-byte! (&mut c) 0x04)
          (mir-code-byte! (&mut c) 0x25)
          (mir-code-le!
            (&mut c)
            (if win64?
              0x28
              0)
            4)
          (if win64?
            (try (asm.emit-code! image (& c.bytes) c.len -1 (PcRelative) -1 0))
            (let
              [tls-id : i64 (sym.named! (&mut image.table) "tl_current_arena")]
              (when (< tls-id 0) (return (Err "mir: invalid tls arena symbol")))
              (try
                (asm.emit-code-modified!
                  image
                  (& c.bytes)
                  c.len
                  5
                  (SignedAbsolute)
                  tls-id
                  0
                  "TPOFF"))))
          ;; testb $16, 48(%rax)
          (mir-code-reset! (&mut c))
          (mir-code-byte! (&mut c) 0xf6)
          (mir-code-byte! (&mut c) 0x40)
          (mir-code-byte! (&mut c) 0x30)
          (mir-code-byte! (&mut c) 0x10)
          (try (asm.emit-code! image (& c.bytes) c.len -1 (PcRelative) -1 0))
          ;; cmovnzq null_sym(%rip), %rax
          (let
            [null-id : i64 (sym.named! (&mut image.table) (& null-sym))]
            (when (< null-id 0) (return (Err "mir: invalid null arena symbol")))
            (mir-code-reset! (&mut c))
            (mir-code-byte! (&mut c) 0x48)
            (mir-code-byte! (&mut c) 0x0f)
            (mir-code-byte! (&mut c) 0x45)
            (mir-code-byte! (&mut c) 0x05)
            (mir-code-le! (&mut c) 0 4)
            (asm.emit-code! image (& c.bytes) c.len 4 (PcRelative) null-id 0)))
        (begin
          ;; leaq null_sym(%rip), %r11
          (let
            [null-id : i64 (sym.named! (&mut image.table) (& null-sym))]
            (when (< null-id 0) (return (Err "mir: invalid null arena symbol")))
            (mir-code-byte! (&mut c) 0x4c)
            (mir-code-byte! (&mut c) 0x8d)
            (mir-code-byte! (&mut c) 0x1d)
            (mir-code-le! (&mut c) 0 4)
            (try
              (asm.emit-code! image (& c.bytes) c.len 3 (PcRelative) null-id 0)))
          ;; testq src1, src1
          (mir-code-reset! (&mut c))
          (mir-code-rr! (&mut c) 8 0 0x85 src1 false src1 false)
          (try (asm.emit-code! image (& c.bytes) c.len -1 (PcRelative) -1 0))
          ;; cmovzq %r11, src1
          (mir-code-reset! (&mut c))
          (mir-code-rr! (&mut c) 8 1 0x44 src1 false 11 false)
          (try (asm.emit-code! image (& c.bytes) c.len -1 (PcRelative) -1 0))
          ;; movq src1, %fs:tl_current_arena@tpoff  /  movq src1, %gs:0x28
          (mir-code-reset! (&mut c))
          (mir-code-byte!
            (&mut c)
            (if win64?
              0x65
              0x64))
          (mir-code-byte! (&mut c) (+ 0x48 (* 4 (mir-reg-bit src1))))
          (mir-code-byte! (&mut c) 0x89)
          (mir-code-byte! (&mut c) (+ 0x04 (* (bit-and src1 7) 8)))
          (mir-code-byte! (&mut c) 0x25)
          (mir-code-le!
            (&mut c)
            (if win64?
              0x28
              0)
            4)
          (if win64?
            (asm.emit-code! image (& c.bytes) c.len -1 (PcRelative) -1 0)
            (let
              [tls-id : i64 (sym.named! (&mut image.table) "tl_current_arena")]
              (when (< tls-id 0) (return (Err "mir: invalid tls arena symbol")))
              (asm.emit-code-modified!
                image
                (& c.bytes)
                c.len
                5
                (SignedAbsolute)
                tls-id
                0
                "TPOFF"))))))))

(define (mir-emit-instr!
  [image : (&mut asm.Image)]
  [ins : (& MirInstr)]
  [block-labels : (& (__tl_dyn-array i64))]
  [helpers : (& (__tl_dyn-array i64))]
  [fn-syms : (& mir_strings.Vec)]) : asm.Status
  (let
    [opcode : i64 (cast ins.op : i64)]
    (cond
      [(and
          (= opcode mir-op-sys)
          (or (= (cast ins.cc : i64) 3) (= (cast ins.cc : i64) 4)))
        (mir-emit-tls-arena! image ins)]
      [(= opcode mir-op-jmp)
        (asm.emit-branch-direct! image 0xeb (array-ref block-labels ins.imm))]
      [(= opcode mir-op-label)
        (asm.define-label-id!
          image
          (sym.named! (&mut image.table) (& (array-ref fn-syms.slots ins.imm))))]
      [(= opcode mir-op-blk-label) (Ok unit)]
      [(= opcode mir-op-jcc-local)
        (asm.emit-branch-direct!
          image
          (if (= (cast ins.cc : i64) mir-cc-jmp-local)
            0xeb
            (+ 0x70 (cast ins.cc : i64)))
          (sym.intern! (&mut image.table) (& (mir-local-name ins.imm))))]
      [(= opcode mir-op-local)
        (asm.define-label-id!
          image
          (sym.intern! (&mut image.table) (& (mir-local-name ins.imm))))]
      [(= opcode mir-op-jcc)
        (asm.emit-branch-direct!
          image
          (+ 0x70 (cast ins.cc : i64))
          (array-ref block-labels ins.imm))]
      [(= opcode mir-op-call-helper)
        (asm.emit-call-direct! image (array-ref helpers ins.imm))]
      [(= opcode mir-op-call-sym)
        (asm.emit-call-direct!
          image
          (sym.named! (&mut image.table) (& (array-ref fn-syms.slots ins.imm))))]
      [(= opcode mir-op-jmp-sym)
        (asm.emit-branch-direct!
          image
          0xeb
          (sym.named! (&mut image.table) (& (array-ref fn-syms.slots ins.imm))))]
      [else
        (let
          [code (mir-code-new)]
          (mir-encode-instr! (&mut code) ins)
          (unless
            code.valid
            (return
              (Err
                (str_cat.str-cat
                  "mir: unencodable instruction opcode "
                  (string.int->string opcode)))))
          (asm.emit-code!
            image
            (& code.bytes)
            code.len
            code.fixup-at
            code.fixup
            (if (< code.fixup-at 0)
              -1
              (sym.named!
                (&mut image.table)
                (& (array-ref fn-syms.slots (mir-instr-sym ins)))))
            (if (= (cast ins.src1 : i64) mir-rip-reg)
              (mir-instr-disp (deref ins))
              0)))])))

(define (mir-function-cold-section?
  [object-unit : (& MirObjectUnit)]
  [fn-unit : (& MirFunctionUnit)]) : bool
  (and
    object-unit.cold-text
    (not object-unit.coff)
    fn-unit.cold?
    (not fn-unit.function-section)))

(define (mir-select-function-section!
  [image : (&mut asm.Image)]
  [object-unit : (& MirObjectUnit)]
  [fn-unit : (& MirFunctionUnit)]) : asm.Status
  (cond
    [(string.is-string-prefix-at (& fn-unit.symbol) "tl_abort_thunk." 0)
      (if image.coff
        (let
          [key-id : i64 (sym.named! (&mut image.table) (& fn-unit.symbol))]
          (when (< key-id 0) (return (Err "missing COMDAT key")))
          (asm.select-coff-section! image ".text" 1 4 2 key-id))
        (let
          [name : String
            (str_cat.str-cat ".text." (string.copy (& fn-unit.symbol)))]
          [group : i64 (sym.intern! (&mut image.table) (& fn-unit.symbol))]
          (asm.select-section! image (& name) 1 518 0 group "")))]
    [(mir-function-cold-section? object-unit fn-unit)
      (asm.select-elf-section! image ".text.cold" 1 6)]
    [(not fn-unit.function-section)
      (asm.select-section! image ".text" 0 0 0 -1 "")]
    [image.coff
      (let
        [key-id : i64 (sym.named! (&mut image.table) (& fn-unit.symbol))]
        (when (< key-id 0) (return (Err "missing COMDAT key")))
        (asm.select-coff-section! image ".text" 1 4 1 key-id))]
    [else
      (let
        [name : String
          (str_cat.str-cat ".text." (mir-unquote-symbol (& fn-unit.symbol)))]
        (asm.select-elf-section! image (& name) 1 6))]))

(define (mir-defined? [image : (& asm.Image)] [name : (& str)]) : bool
  (let
    [id : i64 (sym.lookup-named (& image.table) name)]
    (and
      (>= id 0)
      (>= (array-ref image.table.entries.slots id).position.section 0))))

;; Define `name` at the current position unless it is already defined.
(define (mir-define-once! [image : (&mut asm.Image)] [name : (& str)]) : i64
  (let
    [id : i64 (sym.named! (&mut image.table) name)]
    (when
      (and
        (>= id 0)
        (< (array-ref image.table.entries.slots id).position.section 0))
      (match (asm.define-label-id! image id)
        [(Ok _) unit]
        [(Err _) (return -1)]))
    id))

;; The `.tl_abort_row` record of an executable or function-section object:
;; the shared path string, its head and the `pc - ., location` row in the
;; path's row section (ELF: linked to a `.text` or per-function key;
;; COFF: `.rdata$TLAS<path>` or associative `.rdata$TLAS` per function).
(define (mir-emit-abort-row!
  [image : (&mut asm.Image)]
  [row : (& MirAbortRow)]
  [pc : i64]
  [fsec? : bool]
  [fn-sym : (& str)]
  [fn-id : i64]
  [fn-sec : i64]) : asm.Status
  (let
    [pid : i64 (sym.named! (&mut image.table) (& row.path))]
    [key-sfx : String
      (if fsec?
        (str_cat.str-cat (string.copy (& row.path)) (string.copy fn-sym))
        (string.copy (& row.path)))]
    [key : String (str_cat.str-cat ".L_tl_abort_key" (string.copy (& key-sfx)))]
    [head : String
      (if (and image.coff fsec?)
        (str_cat.str-cat ".L_tl_abort_head" (string.copy fn-sym))
        (str_cat.str-cat ".L_tl_abort_head" (string.copy (& key-sfx))))]
    (when (< pid 0) (return (Err "invalid abort path")))
    (when
      (< (array-ref image.table.entries.slots pid).position.section 0)
      (try
        (if image.coff
          (asm.select-coff-section! image ".rdata" 1 0 0 -1)
          (asm.select-section! image ".rodata.str1.1" 1 50 1 -1 "")))
      (try (asm.define-label-id! image pid))
      (for [i (iterator.range 0 (string.string-length (& row.text)))]
        (try
          (asm.emit-data-le!
            image
            (cast (string.string-ref (& row.text) i) : i64)
            1)))
      (try (asm.emit-data-le! image 0 1)))
    (if image.coff
      (if fsec?
        (try (asm.select-coff-section! image ".rdata$TLAS" 1 0 5 fn-id))
        (try
          (asm.select-coff-section!
            image
            (& (str_cat.str-cat ".rdata$TLAS" (string.copy (& row.path))))
            1
            0
            0
            -1)))
      (begin
        (when
          (not (mir-defined? image (& key)))
          (if fsec?
            (set! image.current fn-sec)
            (try (asm.select-section! image ".text" 0 0 0 -1 "")))
          (when
            (< (mir-define-once! image (& key)) 0)
            (return (Err "abort key"))))
        (try (asm.select-section! image "tl_abort_sites" 1 130 0 -1 (& key)))))
    (try (asm.emit-align! image 4))
    (when
      (< (mir-define-once! image ".L_tl_abort_table") 0)
      (return (Err "abort table")))
    (if (and image.coff fsec?)
      (let
        [is-path : String
          (str_cat.str-cat ".L_tl_abort_is" (string.copy (& key-sfx)))]
        (when
          (not (mir-defined? image (& head)))
          (when
            (< (mir-define-once! image (& head)) 0)
            (return (Err "abort head")))
          (try (asm.emit-data-le! image 1 4))
          (try (asm.emit-data-expr! image (sym.Expression pid -2 0 "") 4))
          (when
            (< (mir-define-once! image (& is-path)) 0)
            (return (Err "abort head path"))))
        (if (mir-defined? image (& is-path))
          (begin
            (try (asm.emit-data-expr! image (sym.Expression pc -2 0 "") 4))
            (asm.emit-data-le! image row.loc 4))
          (begin
            (try (asm.emit-data-le! image 2 4))
            (try (asm.emit-data-expr! image (sym.Expression pid -2 0 "") 4))
            (try (asm.emit-data-expr! image (sym.Expression pc -2 0 "") 4))
            (asm.emit-data-le! image row.loc 4))))
      (begin
        (when
          (not (mir-defined? image (& head)))
          (when
            (< (mir-define-once! image (& head)) 0)
            (return (Err "abort head")))
          (try (asm.emit-data-le! image 1 4))
          (try (asm.emit-data-expr! image (sym.Expression pid -2 0 "") 4)))
        (try (asm.emit-data-expr! image (sym.Expression pc -2 0 "") 4))
        (asm.emit-data-le! image row.loc 4)))))

;; The label of shared-tail anchor instruction `k` (compiler_x64_mir_shrink).
(define (mir-anchor-id!
  [image : (&mut asm.Image)]
  [anchors : (&mut (__tl_dyn-array i64))]
  [k : i64]) : i64
  (when
    (< (array-ref anchors k) 0)
    (set! (array-ref anchors k) (sym.temporary! (&mut image.table))))
  (array-ref anchors k))

(define (mir-debug-kind [ins : (& MirInstr)]) : i64
  (let
    [opcode : i64 (cast ins.op : i64)]
    (cond
      [(= opcode mir-op-push-r) mir_dbg.mir-debug-kind-push]
      [(and
          (= opcode mir-op-mov-rr)
          (= (cast ins.dst : i64) abi.compiler-reg-id-rbp)
          (= (cast ins.src1 : i64) abi.compiler-reg-id-rsp))
        mir_dbg.mir-debug-kind-frame]
      [(and
          (= opcode mir-op-pop-r)
          (= (cast ins.dst : i64) abi.compiler-reg-id-rbp))
        mir_dbg.mir-debug-kind-leave]
      [(and
          (= opcode mir-op-alu-ri)
          (= (cast ins.cc : i64) mir-alu-add)
          (= (cast ins.dst : i64) abi.compiler-reg-id-rsp))
        mir_dbg.mir-debug-kind-free]
      [(or
          (= opcode mir-op-ret)
          (= opcode mir-op-jmp-sym)
          (= opcode mir-op-jmp-r))
        mir_dbg.mir-debug-kind-exit]
      [else mir_dbg.mir-debug-kind-other])))

;; One Win64 UNWIND_CODE entry computed from a MIR prologue (`kind`: 0 push,
;; 1 alloc_small, 2 alloc_large u16, 3 alloc_large u32, 4 set_fpreg,
;; 5 save_xmm128, 6 save_xmm128_far, 7 save_nonvol, 8 save_nonvol_far).
(defstruct MirWin64UnwindCode
  (offset i64)
  (opcode i64)
  (operand i64)
  (extra i64)
  (kind i64)
  (value i64))

(import (vector.vector MirWin64UnwindCode core) as mir_unwind_codes)

(defstruct MirWin64UnwindInfo
  (valid bool)
  (prolog-size i64)
  (slots i64)
  (frame-byte i64)
  (bytes buf.ByteBufBuilder)
  (hex String)
  (codes mir_unwind_codes.Vec))

(define (mir-win64-push-hex! [out : (&mut buf.ByteBufBuilder)] [v : i64]) : unit
  (let
    [hi : i64 (bit-and (shr v 4) 15)]
    [lo : i64 (bit-and v 15)]
    (buf.byte-buf-builder-push
      out
      (cast
        (if (< hi 10)
          (+ 48 hi)
          (+ 87 hi))
        : u8))
    (buf.byte-buf-builder-push
      out
      (cast
        (if (< lo 10)
          (+ 48 lo)
          (+ 87 lo))
        : u8))))

(define (mir-win64-push-u8!
  [raw : (&mut buf.ByteBufBuilder)]
  [hex : (&mut buf.ByteBufBuilder)]
  [v : i64]) : unit
  (let
    [b : i64 (bit-and v 0xff)]
    (buf.byte-buf-builder-push raw (cast b : u8))
    (mir-win64-push-hex! hex b)))

;; Build the exact Win64 UNWIND_INFO byte sequence and reverse-ordered codes
;; for a MIR function with `seh-push-count >= 0`. Shared by direct COFF
;; assembly (`mir-emit-function!`) and the AT&T printer (`compiler_x64_mir_print`).
(define (mir-win64-build-unwind
  [object-unit : (& MirObjectUnit)]
  [fn-unit : (& MirFunctionUnit)]) : MirWin64UnwindInfo
  (let
    [fwd (mir_unwind_codes.new)]
    [rev (mir_unwind_codes.new)]
    [raw (buf.byte-buf-builder-with-capacity 16)]
    [hex (buf.byte-buf-builder-with-capacity 32)]
    [b : i64 fn-unit.seh-at]
    [lo : i64
      (if (and (>= b 0) (< b fn-unit.block-count))
        (array-ref object-unit.fn-block-starts.slots (+ fn-unit.block-start b))
        fn-unit.instr-start)]
    [prolog-size : i64 0]
    [slots : i64 0]
    [ok? : bool true]
    [fpreg-off : i64
      (if (and
        (> fn-unit.seh-prolog-end fn-unit.seh-push-count)
        (< (+ lo (- fn-unit.seh-prolog-end 1)) object-unit.fn-instrs.len))
        (let
          [last : MirInstr
            (array-ref
              object-unit.fn-instrs.slots
              (+ lo (- fn-unit.seh-prolog-end 1)))]
          (if (and
            (= (cast last.op : i64) mir-op-lea-idx)
            (= (cast last.width : i64) 8)
            (= (cast last.dst : i64) 5)
            (= (cast last.src1 : i64) 4)
            (= (cast last.src2 : i64) mir-no-reg)
            (= (cast last.scale : i64) 0)
            (>= last.imm 0)
            (<= last.imm 240)
            (= (% last.imm 16) 0))
            last.imm
            -1))
        -1)]
    [alloc-end : i64
      (if (>= fpreg-off 0)
        (- fn-unit.seh-prolog-end 1)
        fn-unit.seh-prolog-end)]
    [frame-byte : i64
      (if (>= fpreg-off 0)
        (+ fpreg-off 5)
        0)]
    [alloc-done? : bool false]
    (for [rel (iterator.range 0 fn-unit.seh-prolog-end)]
      (let
        [ins : MirInstr (array-ref object-unit.fn-instrs.slots (+ lo rel))]
        [op : i64 (cast ins.op : i64)]
        [ilen : i64
          (if (= op mir-op-call-sym)
            5
            (let
              [code (mir-code-new)]
              (mir-encode-instr! (&mut code) (& ins))
              (if code.valid
                code.len
                -1)))]
        (if (< ilen 0)
          (set! ok? false)
          (begin
            (+= prolog-size ilen)
            (when
              (< rel fn-unit.seh-push-count)
              (let
                [reg : i64 (cast ins.src1 : i64)]
                (when (> prolog-size 255) (set! ok? false))
                (mir_unwind_codes.push-ref!
                  (&mut fwd)
                  (MirWin64UnwindCode prolog-size (shl reg 4) 0 0 0 reg))
                (+= slots 1)))
            (when
              (and
                (not alloc-done?)
                (> fn-unit.seh-stack-alloc 0)
                (>= rel fn-unit.seh-push-count)
                (or
                  (and
                    (= (cast ins.dst : i64) 4)
                    (= (cast ins.cc : i64) mir-alu-sub)
                    (or (= op mir-op-alu-ri) (= op mir-op-alu-rr)))
                  (= (+ rel 1) alloc-end)))
              (set! alloc-done? true)
              (let
                [n : i64 fn-unit.seh-stack-alloc]
                (when
                  (or (> prolog-size 255) (!= (% n 8) 0) (> n 0xffffffff))
                  (set! ok? false))
                (cond
                  [(<= n 128)
                    (mir_unwind_codes.push-ref!
                      (&mut fwd)
                      (MirWin64UnwindCode
                        prolog-size
                        (+ 2 (shl (- (/ n 8) 1) 4))
                        0
                        0
                        1
                        n))
                    (+= slots 1)]
                  [(<= n 524280)
                    (mir_unwind_codes.push-ref!
                      (&mut fwd)
                      (MirWin64UnwindCode prolog-size 1 (/ n 8) 1 2 n))
                    (+= slots 2)]
                  [else
                    (mir_unwind_codes.push-ref!
                      (&mut fwd)
                      (MirWin64UnwindCode prolog-size 17 n 2 3 n))
                    (+= slots 3)])))
            (when
              (and
                (>= rel fn-unit.seh-push-count)
                (= op mir-op-store-xmm)
                (= (cast ins.src1 : i64) 4)
                (= (cast ins.dst : i64) mir-no-reg))
              (let
                [xmm : i64 (cast ins.src2 : i64)]
                [off : i64 ins.imm]
                (when
                  (or
                    (> prolog-size 255)
                    (< xmm 6)
                    (>= xmm 16)
                    (< off 0)
                    (!= (% off 16) 0)
                    (> off 0xffffffff))
                  (set! ok? false))
                (if (<= (/ off 16) 65535)
                  (begin
                    (mir_unwind_codes.push-ref!
                      (&mut fwd)
                      (MirWin64UnwindCode
                        prolog-size
                        (+ (shl xmm 4) 8)
                        (/ off 16)
                        1
                        5
                        off))
                    (+= slots 2))
                  (begin
                    (mir_unwind_codes.push-ref!
                      (&mut fwd)
                      (MirWin64UnwindCode
                        prolog-size
                        (+ (shl xmm 4) 9)
                        off
                        2
                        6
                        off))
                    (+= slots 3)))))
            (when
              (and
                (>= rel fn-unit.seh-push-count)
                (= op mir-op-store-r)
                (= (cast ins.width : i64) 8)
                (= (cast ins.src1 : i64) 4)
                (= (cast ins.dst : i64) mir-no-reg))
              (let
                [reg : i64 (cast ins.src2 : i64)]
                [off : i64 ins.imm]
                (when
                  (or
                    (> prolog-size 255)
                    (< reg 0)
                    (>= reg 16)
                    (< off 0)
                    (!= (% off 8) 0)
                    (> off 0xffffffff))
                  (set! ok? false))
                (if (<= (/ off 8) 65535)
                  (begin
                    (mir_unwind_codes.push-ref!
                      (&mut fwd)
                      (MirWin64UnwindCode
                        prolog-size
                        (+ (shl reg 4) 4)
                        (/ off 8)
                        1
                        7
                        off))
                    (+= slots 2))
                  (begin
                    (mir_unwind_codes.push-ref!
                      (&mut fwd)
                      (MirWin64UnwindCode
                        prolog-size
                        (+ (shl reg 4) 5)
                        off
                        2
                        8
                        off))
                    (+= slots 3)))))
            (when
              (and (>= fpreg-off 0) (= (+ rel 1) fn-unit.seh-prolog-end))
              (when (> prolog-size 255) (set! ok? false))
              (mir_unwind_codes.push-ref!
                (&mut fwd)
                (MirWin64UnwindCode prolog-size 3 0 0 4 fpreg-off))
              (+= slots 1))))))
    (when (or (> prolog-size 255) (> slots 255)) (set! ok? false))
    (when
      ok?
      (mir-win64-push-u8! (&mut raw) (&mut hex) 1)
      (mir-win64-push-u8! (&mut raw) (&mut hex) prolog-size)
      (mir-win64-push-u8! (&mut raw) (&mut hex) slots)
      (mir-win64-push-u8! (&mut raw) (&mut hex) frame-byte)
      (for [j (iterator.range 0 fwd.len)]
        (let
          [c : MirWin64UnwindCode (array-ref fwd.slots (- (- fwd.len 1) j))]
          (mir_unwind_codes.push-ref! (&mut rev) c)
          (mir-win64-push-u8! (&mut raw) (&mut hex) c.offset)
          (mir-win64-push-u8! (&mut raw) (&mut hex) c.opcode)
          (when
            (>= c.extra 1)
            (mir-win64-push-u8! (&mut raw) (&mut hex) c.operand)
            (mir-win64-push-u8! (&mut raw) (&mut hex) (shr c.operand 8)))
          (when
            (>= c.extra 2)
            (mir-win64-push-u8! (&mut raw) (&mut hex) (shr c.operand 16))
            (mir-win64-push-u8! (&mut raw) (&mut hex) (shr c.operand 24)))))
      (cond
        [(= slots 0)
          (for [_ (iterator.range 0 4)]
            (mir-win64-push-u8! (&mut raw) (&mut hex) 0))]
        [(= (% slots 2) 1)
          (mir-win64-push-u8! (&mut raw) (&mut hex) 0)
          (mir-win64-push-u8! (&mut raw) (&mut hex) 0)]
        [else unit]))
    (MirWin64UnwindInfo
      ok?
      prolog-size
      slots
      frame-byte
      raw
      (buf.byte-buf-builder-finish-string (& hex))
      rev)))

(define (mir-emit-win64-unwind!
  [image : (&mut asm.Image)]
  [object-unit : (& MirObjectUnit)]
  [fn-unit : (& MirFunctionUnit)]
  [fn-id : i64]
  [seh-start-id : i64]
  [xdata-ids : (&mut xdata_map.Map)]) : asm.Status
  (let
    [info (mir-win64-build-unwind object-unit fn-unit)]
    (unless info.valid (return (Err "invalid Win64 SEH unwind info")))
    (let
      [seh-end-id : i64 (sym.temporary! (&mut image.table))]
      [cur-sec : i64 image.current]
      [comdat? : bool fn-unit.function-section]
      [xid : i64
        (xdata_map.lookup-value-or
          (xdata_map.get-borrowed xdata-ids (& info.hex))
          -1)]
      (try (asm.define-label-id! image seh-end-id))
      (when
        (< xid 0)
        (if comdat?
          (let
            [xname : String
              (str_cat.str-cat "__tl_xdata_" (string.copy (& info.hex)))]
            [existing : i64 (sym.lookup (& image.table) (& xname))]
            (if (and
              (>= existing 0)
              (>=
                (array-ref image.table.entries.slots existing).position.section
                0))
              (set! xid existing)
              (begin
                (set! xid (sym.named! (&mut image.table) (& xname)))
                (when (< xid 0) (return (Err "invalid xdata symbol")))
                (try (asm.select-coff-section! image ".xdata" 1 0 2 xid))
                (sym.set-symbol-global! (&mut image.table) xid)
                (try (asm.emit-align! image 4))
                (try (asm.define-label-id! image xid))
                (for [i (iterator.range 0 info.bytes.len)]
                  (try
                    (asm.emit-data-le!
                      image
                      (cast (array-ref info.bytes.slots i) : i64)
                      1)))
                (set! image.current cur-sec))))
          (begin
            (set! xid (sym.temporary! (&mut image.table)))
            (try (asm.select-coff-section! image ".xdata" 1 0 0 -1))
            (try (asm.emit-align! image 4))
            (try (asm.define-label-id! image xid))
            (for [i (iterator.range 0 info.bytes.len)]
              (try
                (asm.emit-data-le!
                  image
                  (cast (array-ref info.bytes.slots i) : i64)
                  1)))
            (set! image.current cur-sec)))
        (xdata_map.insert-ref! xdata-ids (string.copy (& info.hex)) xid))
      (if comdat?
        (try (asm.select-coff-section! image ".pdata" 1 0 5 fn-id))
        (try (asm.select-coff-section! image ".pdata" 1 0 0 -1)))
      (try
        (asm.emit-data-expr!
          image
          (sym.Expression seh-start-id -1 0 "IMGREL")
          4))
      (try
        (asm.emit-data-expr! image (sym.Expression seh-end-id -1 0 "IMGREL") 4))
      (try (asm.emit-data-expr! image (sym.Expression xid -1 0 "IMGREL") 4))
      (set! image.current cur-sec)
      (Ok unit))))

;; Total stack frame bytes reserved by `fn-unit`'s prologue: pushed
;; callee-saved registers (8 bytes each) plus `%rsp` subtraction (from
;; `seh-stack-alloc` on Win64 SEH frames, or prologue `sub $imm, %rsp` and
;; Linux `>4096` stack-probe loops otherwise).
(define (mir-fn-frame-bytes
  [object-unit : (& MirObjectUnit)]
  [fn-unit : (& MirFunctionUnit)]) : i64
  (when
    (>= fn-unit.seh-push-count 0)
    (return (+ (* fn-unit.seh-push-count 8) fn-unit.seh-stack-alloc)))
  (let
    [start : i64 fn-unit.instr-start]
    [end : i64 (+ fn-unit.instr-start fn-unit.instr-len)]
    [push-bytes : i64 0]
    [sub-bytes : i64 0]
    [i : i64 start]
    (while (< i end)
      (let
        [ins : MirInstr (array-ref object-unit.fn-instrs.slots i)]
        [op : i64 (cast ins.op : i64)]
        (cond
          [(and
              (= op mir-op-push-r)
              (< (+ i 2) end)
              (=
                (cast (array-ref object-unit.fn-instrs.slots (+ i 1)).op : i64)
                mir-op-call-helper)
              (let
                [pop-ins : MirInstr
                  (array-ref object-unit.fn-instrs.slots (+ i 2))]
                (and
                  (= (cast pop-ins.op : i64) mir-op-pop-r)
                  (= (cast pop-ins.dst : i64) (cast ins.src1 : i64)))))
            (+= i 2)]
          [(= op mir-op-push-r) (+= push-bytes 8)]
          [(and
            (= op mir-op-lea-idx)
            (= (cast ins.dst : i64) abi.compiler-reg-id-r11)
            (= (cast ins.src1 : i64) abi.compiler-reg-id-rsp)
            (= (cast ins.src2 : i64) mir-no-reg)
            (< ins.imm 0)
            (< (+ i 1) end)
            (let
              [nxt : MirInstr (array-ref object-unit.fn-instrs.slots (+ i 1))]
              (and
                (= (cast nxt.op : i64) mir-op-alu-ri)
                (= (cast nxt.cc : i64) mir-alu-sub)
                (= (cast nxt.dst : i64) abi.compiler-reg-id-rsp)
                (= nxt.imm 4096))))
            (+= sub-bytes (- 0 ins.imm))
            (+= i 1)]
          [(and
              (= op mir-op-alu-ri)
              (= (cast ins.cc : i64) mir-alu-sub)
              (= (cast ins.dst : i64) abi.compiler-reg-id-rsp)
              (> ins.imm 0))
            (+= sub-bytes ins.imm)]
          [else unit]))
      (+= i 1))
    (+ push-bytes sub-bytes)))

(define (mir-emit-function!
  [image : (&mut asm.Image)]
  [debug : (&mut dbg.Debug)]
  [codeview : (&mut cv.Debug)]
  [object-unit : (& u MirObjectUnit)]
  [fn-unit : (& MirFunctionUnit)]
  [fn-idx : i64]
  [helpers : (& (__tl_dyn-array i64))]
  [anchors : (&mut (__tl_dyn-array i64))]
  [inline-folds : (& mir_i64s.Vec)]
  [xdata-ids : (&mut xdata_map.Map)]
  [fn-starts : (&mut (__tl_dyn-array sym.Position))]
  [fn-ends : (&mut (__tl_dyn-array sym.Position))]) : asm.Status
  (try (mir-select-function-section! image object-unit fn-unit))
  (when (> fn-unit.align 1) (try (asm.emit-align! image fn-unit.align)))
  (let
    [fn-id : i64
      (if (< fn-unit.helper 0)
        (sym.named! (&mut image.table) (& fn-unit.symbol))
        (array-ref helpers fn-unit.helper))]
    [fold-ids : (__tl_dyn-array i64) (__tl_make-array i64 inline-folds.len)]
    [dbg? : bool (>= fn-unit.debug-fn 0)]
    [dst : mir_dbg.MirDebugEmit (mir_dbg.mir-debug-emit-none)]
    [seh? : bool (and image.coff (>= fn-unit.seh-push-count 0))]
    [seh-start-id : i64 fn-id]
    [ri : i64 fn-unit.row-start]
    [row-end : i64 (+ fn-unit.row-start fn-unit.row-count)]
    (when (< fn-id 0) (return (Err "invalid function symbol")))
    (when
      (and
        (< fn-unit.helper 0)
        (not (string.eq (& fn-unit.symbol) "__tl$c_entry")))
      (sym.set-symbol-global! (&mut image.table) fn-id)
      (when
        (and
          (not image.coff)
          (string.is-string-prefix-at (& fn-unit.symbol) "tl_abort_thunk." 0))
        (set! (array-ref image.table.entries.slots fn-id).visibility 2)))
    (unless image.coff (sym.set-symbol-type! (&mut image.table) fn-id 2))
    (for [fi-pos (iterator.range 0 inline-folds.len)]
      (let
        [fi : i64 (array-ref inline-folds.slots fi-pos)]
        [fsym (& (array-ref object-unit.fn-units.slots fi).symbol)]
        [fid : i64 (sym.named! (&mut image.table) fsym)]
        (when (< fid 0) (return (Err "mir: invalid folded function symbol")))
        (sym.set-symbol-global! (&mut image.table) fid)
        (unless image.coff (sym.set-symbol-type! (&mut image.table) fid 2))
        (set! (array-ref fold-ids fi-pos) fid)))
    (when
      (> (string.string-length (& fn-unit.entry)) 0)
      (let
        [id : i64 (sym.named! (&mut image.table) (& fn-unit.entry))]
        (when (< id 0) (return (Err "invalid function entry")))
        (unless image.coff (sym.set-symbol-type! (&mut image.table) id 2))
        (try (asm.define-label-id! image id))
        (try
          (mir-emit-instr!
            image
            (&
              (MirInstr
                (cast mir-op-mov-rr : u8)
                (cast 8 : u8)
                (cast 0 : u8)
                (cast (bit-and fn-unit.entry-move 15) : u8)
                (cast (shr fn-unit.entry-move 4) : u8)
                (cast 0 : u8)
                (cast 0 : u8)
                (cast 0 : u8)
                0))
            (& (__tl_make-array i64 0))
            helpers
            (& object-unit.fn-syms)))
        (unless
          image.coff
          (sym.set-symbol-size!
            (&mut image.table)
            id
            (asm.current-position image)))))
    (try (asm.define-label-id! image fn-id))
    (when
      (< fn-idx (array-length fn-starts))
      (set! (array-ref fn-starts fn-idx) (asm.current-position image)))
    (for [fi-pos (iterator.range 0 inline-folds.len)]
      (try (asm.define-label-id! image (array-ref fold-ids fi-pos))))
    (when
      dbg?
      (set!
        dst
        (mir_dbg.mir-debug-emit-begin!
          debug
          image
          (& object-unit.debug)
          fn-unit.debug-fn)))
    (let
      [bcount : i64 fn-unit.block-count]
      [i-end : i64 (+ fn-unit.instr-start fn-unit.instr-len)]
      [block-labels : (__tl_dyn-array i64)
        (__tl_make-array
          i64
          (if (> bcount 0)
            bcount
            0))]
      [lands : (__tl_dyn-array i64)
        (__tl_make-array
          i64
          (if (> bcount 0)
            (+ bcount 1)
            0))]
      (when
        (> bcount 0)
        (for [b (iterator.range 0 bcount)]
          (set! (array-ref block-labels b) -1))
        (for [k (iterator.range fn-unit.instr-start i-end)]
          (let
            [ins : MirInstr (array-ref object-unit.fn-instrs.slots k)]
            (when
              (= (cast ins.op : i64) mir-op-blk-label)
              (let
                [target : i64 (bit-and ins.imm 0xfffff)]
                [lid : i64
                  (sym.named!
                    (&mut image.table)
                    (& (array-ref object-unit.fn-syms.slots (shr ins.imm 20))))]
                (when
                  (or (< target 0) (>= target bcount) (< lid 0))
                  (return (Err "mir: invalid named block")))
                (when
                  (and
                    (>= (array-ref block-labels target) 0)
                    (!= (array-ref block-labels target) lid))
                  (return (Err "mir: block named twice")))
                (set! (array-ref block-labels target) lid)))))
        (for [b (iterator.range 0 bcount)]
          (let
            [at : i64 (mir-rebound-anchor object-unit fn-unit b)]
            (when
              (and
                (>= at 0)
                (< (array-ref block-labels b) 0)
                ;; Empty blocks ahead run on into this one, and one is named.
                (or
                  (!=
                    (array-ref
                      object-unit.fn-block-starts.slots
                      (+ fn-unit.block-start (- b 1)))
                    (array-ref
                      object-unit.fn-block-starts.slots
                      (+ fn-unit.block-start b)))
                  (=
                    (array-ref block-labels (- b 1))
                    (mir-anchor-id! image anchors at))))
              (set!
                (array-ref block-labels b)
                (mir-anchor-id! image anchors at)))))
        (for [k (iterator.range fn-unit.instr-start i-end)]
          (let
            [ins : MirInstr (array-ref object-unit.fn-instrs.slots k)]
            [op-code : i64 (cast ins.op : i64)]
            (when
              (or (= op-code mir-op-jmp) (= op-code mir-op-jcc))
              (let
                [target : i64 ins.imm]
                (when
                  (or (< target 0) (>= target bcount))
                  (return (Err "mir: invalid branch block target")))
                (when
                  (< (array-ref block-labels target) 0)
                  (set!
                    (array-ref block-labels target)
                    (sym.temporary! (&mut image.table)))))))))
      ;; Per block, the first block from it on that emits code: an empty one
      ;; emits none, nor does a lone `jmp` past only such blocks.
      (set! (array-ref lands bcount) bcount)
      (for [j (iterator.range 0 bcount)]
        (let
          [b : i64 (- (- bcount 1) j)]
          [lo : i64
            (array-ref
              object-unit.fn-block-starts.slots
              (+ fn-unit.block-start b))]
          [hi : i64 (mir-block-end object-unit fn-unit b)]
          (set!
            (array-ref lands b)
            (if (or
              (= lo hi)
              (and
                (= hi (+ lo 1))
                (or
                  (= (array-length anchors) 0)
                  (>= (array-ref object-unit.fn-tail.slots lo) 0))
                (mir-jmp-lands?
                  (& (array-ref object-unit.fn-instrs.slots lo))
                  b
                  (& lands))))
              (array-ref lands (+ b 1))
              b))))
      (for [b (iterator.range 0 bcount)]
        (let
          [at : i64 (mir-rebound-anchor object-unit fn-unit b)]
          (when
            (and
              (>= at 0)
              (= (array-ref block-labels b) (array-ref anchors at)))
            (continue)))
        (when
          (>= (array-ref block-labels b) 0)
          (try (asm.define-label-id! image (array-ref block-labels b))))
        (when
          (and seh? (> b 0) (= (mir-seh-range fn-unit b) b))
          (set! seh-start-id (sym.temporary! (&mut image.table)))
          (try (asm.define-label-id! image seh-start-id)))
        (let
          [lo : i64
            (array-ref
              object-unit.fn-block-starts.slots
              (+ fn-unit.block-start b))]
          [hi : i64 (mir-block-end object-unit fn-unit b)]
          [cut? : bool false]
          (for [k (iterator.range lo hi)]
            (let
              [ins : MirInstr (array-ref object-unit.fn-instrs.slots k)]
              [tail : i64
                (if (> (array-length anchors) 0)
                  (array-ref object-unit.fn-tail.slots k)
                  0)]
              [dkind : i64
                (if dbg?
                  (mir-debug-kind (& ins))
                  0)]
              (when cut? (continue))
              (when
                (> tail 0)
                (try
                  (asm.define-label-id! image (mir-anchor-id! image anchors k))))
              (when
                (< tail 0)
                (try
                  (asm.emit-branch-direct!
                    image
                    0xeb
                    (mir-anchor-id! image anchors (- -2 tail))))
                (set! cut? true)
                (continue))
              (when
                dbg?
                (mir_dbg.mir-debug-emit-before!
                  (&mut dst)
                  debug
                  codeview
                  image
                  (& object-unit.debug)
                  (- k fn-unit.instr-start)))
              (when
                (and (= (+ k 1) hi) (mir-jmp-lands? (& ins) b (& lands)))
                (continue))
              (try
                (mir-emit-instr!
                  image
                  (& ins)
                  (& block-labels)
                  helpers
                  (& object-unit.fn-syms)))
              (when
                dbg?
                (mir_dbg.mir-debug-emit-after!
                  (&mut dst)
                  debug
                  image
                  dkind
                  (cast ins.src1 : i64)))
              (when
                (and
                  (= (cast ins.op : i64) mir-op-call-sym)
                  (!= (cast ins.flags : i64) 0))
                (when
                  (>= ri row-end)
                  (return (Err "mir: abort call without row")))
                (let
                  [lid : i64 (sym.temporary! (&mut image.table))]
                  [saved-sec : i64 image.current]
                  (try (asm.define-label-id! image lid))
                  (try
                    (mir-emit-abort-row!
                      image
                      (& (array-ref object-unit.fn-rows.slots ri))
                      lid
                      fn-unit.function-section
                      (& fn-unit.symbol)
                      fn-id
                      saved-sec))
                  (set! image.current saved-sec)
                  (+= ri 1))))))))
    (let
      [end-id : i64
        (if (< dst.fn 0)
          -1
          (sym.temporary! (&mut image.table)))]
      (when
        (>= end-id 0)
        (try (asm.define-label-id! image end-id))
        (try
          (mir_dbg.mir-debug-emit-end!
            (&mut dst)
            debug
            codeview
            image
            (& object-unit.debug)
            fn-unit.instr-len
            fn-id
            end-id)))
      (when
        (< fn-idx (array-length fn-ends))
        (set! (array-ref fn-ends fn-idx) (asm.current-position image)))
      (when
        seh?
        (try
          (mir-emit-win64-unwind!
            image
            object-unit
            fn-unit
            fn-id
            seh-start-id
            xdata-ids)))
      (unless
        image.coff
        (sym.set-symbol-size!
          (&mut image.table)
          fn-id
          (asm.current-position image))
        (for [fi-pos (iterator.range 0 inline-folds.len)]
          (sym.set-symbol-size!
            (&mut image.table)
            (array-ref fold-ids fi-pos)
            (asm.current-position image))))
      (when (!= ri row-end) (return (Err "mir: abort row without call")))
      (if (< dst.fn 0)
        (Ok unit)
        (let
          [cold-sec? : bool (mir-function-cold-section? object-unit fn-unit)]
          [bt-link : String
            (if cold-sec?
              ".text.cold"
              (mir-unquote-symbol (& fn-unit.symbol)))]
          (mir_dbg.mir-debug-emit-backtrace-row!
            image
            (& dst)
            (& object-unit.debug)
            fn-id
            end-id
            (& bt-link)
            (or fn-unit.function-section cold-sec?)))))))

;; Symbols a non-branch field or an alias of the image names: their address
;; is observable, so such a function keeps its own body.
(define (mir-address-taken-ids [image : (& asm.Image)]) : (__tl_dyn-array bool)
  (let
    [count : i64 image.table.entries.len]
    [taken : (__tl_dyn-array bool) (__tl_make-array bool count)]
    (for [si (iterator.range 0 image.items.len)]
      (let
        [fixups (& (array-ref image.items.slots si).fixups)]
        (for [fi (iterator.range 0 fixups.len)]
          (let
            [field (& (array-ref fixups.slots fi))]
            (match field.intent
              [(BranchRelative) unit]
              [_ (mir-mark-expression! (&mut taken) (& field.expression))])))))
    (for [id (iterator.range 0 count)]
      (let
        [entry (& (array-ref image.table.entries.slots id))]
        (when
          entry.is-alias
          (mir-mark-expression! (&mut taken) (& entry.alias)))))
    taken))

(define (mir-mark-expression!
  [taken : (&mut (__tl_dyn-array bool))]
  [expression : (& sym.Expression)]) : unit
  (when
    (and
      (>= expression.positive 0)
      (< expression.positive (array-length taken)))
    (set! (array-ref taken expression.positive) true))
  (when
    (and
      (>= expression.negative 0)
      (< expression.negative (array-length taken)))
    (set! (array-ref taken expression.negative) true)))

;; `fn-fold` (compiler_x64_mir_shrink) names an earlier identical function
;; per folded function; the legacy text may still take its address.
(define (mir-emit-all-functions-tracked!
  [image : (&mut img asm.Image)]
  [_unwind-state : (&mut unwind.Unwind)]
  [debug : (&mut dbg.Debug)]
  [codeview : (&mut cv.Debug)]
  [object-unit : (& u MirObjectUnit)]
  [fn-starts : (&mut (__tl_dyn-array sym.Position))]
  [fn-ends : (&mut (__tl_dyn-array sym.Position))]) : asm.Status
  (let
    [folds? : bool (> object-unit.fn-fold.len 0)]
    [taken : (__tl_dyn-array bool)
      (if folds?
        (mir-address-taken-ids image)
        (__tl_make-array bool 0))]
    [anchors : (__tl_dyn-array i64)
      (__tl_make-array i64 object-unit.fn-tail.len)]
    ;; The outliner appends consecutive helpers after all named functions.
    [n : i64 object-unit.fn-units.len]
    [is-fold : (__tl_dyn-array bool) (__tl_make-array bool n)]
    [inline-folds : (__tl_dyn-array mir_i64s.Vec)
      (__tl_make-array mir_i64s.Vec n)]
    [xdata-ids : xdata_map.Map (xdata_map.new)]
    [helpers : (__tl_dyn-array i64)
      (__tl_make-array
        i64
        (if (= n 0)
          0
          (+ 1 (array-ref object-unit.fn-units.slots (- n 1)).helper)))]
    (for [i (iterator.range 0 n)]
      (set! (array-ref inline-folds i) (mir_i64s.new)))
    (when
      folds?
      (for [i (iterator.range 0 n)]
        (let
          [fn-unit : (& u MirFunctionUnit)
            (& (array-ref object-unit.fn-units.slots i))]
          [into : i64 (array-ref object-unit.fn-fold.slots i)]
          [id : i64
            (if (>= into 0)
              (sym.lookup-named (& image.table) (& fn-unit.symbol))
              -1)]
          (when
            (and
              (>= into 0)
              (or
                (< id 0)
                (>= id (array-length taken))
                (not (array-ref taken id))))
            (set! (array-ref is-fold i) true)
            (mir_i64s.push-ref! (&mut (array-ref inline-folds into)) i)))))
    (for [h (iterator.range 0 (array-length helpers))]
      (set! (array-ref helpers h) (sym.temporary! (&mut image.table))))
    (for [k (iterator.range 0 object-unit.fn-tail.len)]
      (set! (array-ref anchors k) -1))
    ;; Emit warm functions first, then cold functions (each emitting its folded
    ;; aliases inline as adjacent labels), then outliner helpers.
    (for [pass (iterator.range 0 3)]
      (for [i (iterator.range 0 n)]
        (when (array-ref is-fold i) (continue))
        (let
          [fn-unit : (& u MirFunctionUnit)
            (& (array-ref object-unit.fn-units.slots i))]
          [bucket : i64
            (cond [(>= fn-unit.helper 0) 2] [fn-unit.cold? 1] [else 0])]
          (when
            (= bucket pass)
            (try
              (mir-emit-function!
                image
                debug
                codeview
                object-unit
                fn-unit
                i
                (& helpers)
                (&mut anchors)
                (& (array-ref inline-folds i))
                (&mut xdata-ids)
                fn-starts
                fn-ends))))))
    (Ok unit)))

(define (mir-emit-all-functions!
  [image : (&mut img asm.Image)]
  [unwind-state : (&mut unwind.Unwind)]
  [debug : (&mut dbg.Debug)]
  [codeview : (&mut cv.Debug)]
  [object-unit : (& u MirObjectUnit)]) : asm.Status
  (let
    [empty-starts : (__tl_dyn-array sym.Position)
      (__tl_make-array sym.Position 0)]
    [empty-ends : (__tl_dyn-array sym.Position)
      (__tl_make-array sym.Position 0)]
    (mir-emit-all-functions-tracked!
      image
      unwind-state
      debug
      codeview
      object-unit
      (&mut empty-starts)
      (&mut empty-ends))))

(define (mir-object-new-reader [object-unit : (& MirObjectUnit)]) : reader.Reader
  (if object-unit.coff
    (reader.new-windows-reader)
    (reader.new-reader)))

;; Object writers and mapped images need the same symbol table before
;; optional data is pruned. Finish both sources of code references first.
(define (mir-object-populate-reader-tracked!
  [parser : (&mut reader.Reader)]
  [object-unit : (& MirObjectUnit)]
  [fn-starts : (&mut (__tl_dyn-array sym.Position))]
  [fn-ends : (&mut (__tl_dyn-array sym.Position))]) : asm.Status
  (if parser.image.coff
    (try
      (mir_dbg.apply-pre-parse-windows!
        (&mut parser.image)
        (&mut parser.codeview)
        (& object-unit.debug)))
    (try
      (mir_dbg.apply-pre-parse-linux! (&mut parser.debug) (& object-unit.debug))))
  (when
    (> (string.string-length (& object-unit.legacy-asm)) 0)
    (try (reader.parse-final! parser (& object-unit.legacy-asm))))
  (try
    (mir-emit-all-functions-tracked!
      (&mut parser.image)
      (&mut parser.unwind)
      (&mut parser.debug)
      (&mut parser.codeview)
      object-unit
      fn-starts
      fn-ends))
  (when
    parser.image.coff
    (try
      (mir_dbg.apply-post-parse-windows!
        (&mut parser.codeview)
        (& object-unit.debug))))
  (mir-emit-all-data! (&mut parser.image) object-unit))

(define (mir-object-populate-reader!
  [parser : (&mut reader.Reader)]
  [object-unit : (& MirObjectUnit)]) : asm.Status
  (let
    [empty-starts : (__tl_dyn-array sym.Position)
      (__tl_make-array sym.Position 0)]
    [empty-ends : (__tl_dyn-array sym.Position)
      (__tl_make-array sym.Position 0)]
    (mir-object-populate-reader-tracked!
      parser
      object-unit
      (&mut empty-starts)
      (&mut empty-ends))))

;; Compute exact relaxed emitted machine-code byte counts per `fn-units` entry
;; for both Linux ELF64 (including `.text.cold` and function sections) and
;; Windows COFF64 using the real `MirCode` encoder and assembler relaxation.
(define (mir-object-unit-code-bytes [object-unit : (& MirObjectUnit)]) : MirObjectCodeMetrics
  (let
    [n : i64 object-unit.fn-units.len]
    (when
      (= n 0)
      (return (MirObjectCodeMetrics true "" (__tl_make-array i64 0) 0)))
    (let
      [parser (mir-object-new-reader object-unit)]
      [fn-starts : (__tl_dyn-array sym.Position)
        (__tl_make-array sym.Position n)]
      [fn-ends : (__tl_dyn-array sym.Position) (__tl_make-array sym.Position n)]
      (for [i (iterator.range 0 n)]
        (set! (array-ref fn-starts i) (sym.Position -1 0 0))
        (set! (array-ref fn-ends i) (sym.Position -1 0 0)))
      (match (mir-object-populate-reader-tracked!
        (&mut parser)
        object-unit
        (&mut fn-starts)
        (&mut fn-ends))
        [(Ok _) unit]
        [(Err message)
          (return
            (MirObjectCodeMetrics false message (__tl_make-array i64 0) 0))])
      (for [i (iterator.range 0 parser.image.items.len)]
        (match (asm.relax!
          (&mut (array-ref parser.image.items.slots i))
          i
          (& parser.image.table))
          [(Ok _) unit]
          [(Err message)
            (return
              (MirObjectCodeMetrics false message (__tl_make-array i64 0) 0))]))
      (let
        [bytes : (__tl_dyn-array i64) (__tl_make-array i64 n)]
        [total : i64 0]
        (for [i (iterator.range 0 n)]
          (let
            [s : sym.Position (array-ref fn-starts i)]
            [e : sym.Position (array-ref fn-ends i)]
            (if (and (>= s.section 0) (= s.section e.section))
              (let
                [sec (& (array-ref parser.image.items.slots s.section))]
                [len : i64
                  (-
                    (asm.label-address sec (& e))
                    (asm.label-address sec (& s)))]
                (set! (array-ref bytes i) len)
                (+= total len))
              (set! (array-ref bytes i) 0))))
        (MirObjectCodeMetrics true "" bytes total)))))

(define (mir-object-unit-assemble
  [object-unit : (& MirObjectUnit)]
  [archive? : bool]) : archive.ResultObject
  (let
    [parser (mir-object-new-reader object-unit)]
    (try (mir-object-populate-reader! (&mut parser) object-unit))
    (when
      object-unit.coff
      (return
        (windows_asm.assemble-windows-image
          (&mut parser.image)
          (& parser.unwind)
          (& parser.codeview)
          archive?)))
    (try
      (asm.select-section! (&mut parser.image) ".note.GNU-stack" 0 0 0 -1 ""))
    (linux_asm.assemble-image (&mut parser.image) (& parser.debug) archive?)))

(define (emit-obj
  [object-unit : (& MirObjectUnit)]
  [target : be_state.CompilerBackendTarget]
  [asm-path : (& str)]
  [obj-path : (& str)]) : ResultMirObjectWrite
  (match (mir-object-unit-assemble object-unit false)
    [(Err message)
      (Err
        (compiler_diagnostic.compiler-diagnostic-render-tool-source
          (&
            (compiler_diagnostic.compiler-diagnostic-object-assembly
              (string.copy asm-path)
              (be_state.compiler-backend-target-triple target)
              message))))]
    [(Ok object)
      (match (io.try-write-file
        obj-path
        (byte_buf.str-as-bytes (& object.bytes)))
        [(OkIoUnit) (Ok)]
        [(ErrIoUnit error)
          (Err
            (str_cat.str-cat
              (compiler_diagnostic.compiler-diagnostic-tool-message
                (ToolWrite)
                (&
                  (str_cat.str-cat
                    "cannot write object "
                    (string.copy obj-path))))
              ": "
              (io.error-message error)))])]))

;; ---- Cold MIR route inspection TSV report & legacy-asm fallback crosscheck ----
(defstruct MirRouteReportRow
  (symbol String)
  (route String)
  (reason String)
  (cold i64)
  (frame-bytes i64)
  (mir-instrs i64)
  (code-bytes i64))

(import (vector.vector MirRouteReportRow core) as mir_route_rows)

(define (mir-route-sym-set-has? [set : (& xdata_map.Map)] [symbol : (& str)])
  (:cold) : bool
  (!= (xdata_map.lookup-value-or (xdata_map.get-borrowed set symbol) 0) 0))

(define (mir-route-unquote-view [symbol : (& s str)])
  (:cold) : (& s str)
  (let
    [n : i64 (string.string-length symbol)]
    (if (and
      (> n 2)
      (= (string.string-ref symbol 0) '"')
      (= (string.string-ref symbol (- n 1)) '"'))
      (string.substring-view symbol 1 (- n 2))
      symbol)))

(define (mir-route-fallback-recorded?
  [fb-set : (& xdata_map.Map)]
  [symbol : (& str)])
  (:cold) : bool
  (or
    (mir-route-sym-set-has? fb-set symbol)
    (mir-route-sym-set-has? fb-set (mir-route-unquote-view symbol))))

(define (mir-route-legacy-runtime-symbol? [sym : (& str)])
  (:cold) : bool
  (let
    [u (mir-route-unquote-view sym)]
    (or
      (string.eq u "_tl_start")
      (string.eq u "_start")
      (string.eq u "tl_shared_object_init")
      (string.eq u "__chkstk")
      (string.is-string-prefix-at u "tl_" 0)
      (string.is-string-prefix-at u "__tl_" 0)
      (string.is-string-prefix-at u "__tl$" 0))))

(define (mir-route-section-is-text? [trimmed : (& str)])
  (:cold) : bool
  (or
    (string.eq trimmed ".text")
    (string.is-string-prefix-at trimmed ".text " 0)
    (string.is-string-prefix-at trimmed ".text\t" 0)
    (string.is-string-prefix-at trimmed ".section .text" 0)
    (string.is-string-prefix-at trimmed ".section \".text" 0)))

(define (mir-route-section-is-non-text? [trimmed : (& str)])
  (:cold) : bool
  (or
    (string.eq trimmed ".data")
    (string.is-string-prefix-at trimmed ".data " 0)
    (string.is-string-prefix-at trimmed ".data\t" 0)
    (string.eq trimmed ".bss")
    (string.is-string-prefix-at trimmed ".bss " 0)
    (string.is-string-prefix-at trimmed ".bss\t" 0)
    (string.eq trimmed ".rodata")
    (string.is-string-prefix-at trimmed ".rodata " 0)
    (string.is-string-prefix-at trimmed ".rodata\t" 0)
    (string.eq trimmed ".rdata")
    (string.is-string-prefix-at trimmed ".rdata " 0)
    (string.is-string-prefix-at trimmed ".rdata\t" 0)
    (and
      (string.is-string-prefix-at trimmed ".section " 0)
      (not (mir-route-section-is-text? trimmed)))))

(define (mir-route-crosscheck-legacy-line
  [fb-set : (& xdata_map.Map)]
  [line : (& str)]
  [in-text : (&mut bool)]
  [in-macro : (&mut bool)])
  (:cold) : ResultMirObjectWrite
  (let
    [line-len : i64 (string.string-length line)]
    [trimmed (string.trim-view line)]
    (cond
      [(string.is-string-prefix-at trimmed ".macro " 0)
        (set! (deref in-macro) true)]
      [(or
          (string.eq trimmed ".endm")
          (string.is-string-prefix-at trimmed ".endm " 0))
        (set! (deref in-macro) false)]
      [(deref in-macro) unit]
      [(mir-route-section-is-text? trimmed) (set! (deref in-text) true)]
      [(mir-route-section-is-non-text? trimmed) (set! (deref in-text) false)]
      [(and
          (deref in-text)
          (>= line-len 2)
          (= (string.string-ref line (- line-len 1)) ':')
          (let
            [c0 : char (string.string-ref line 0)]
            [b0 : i64 (cast c0 : i64)]
            (and
              (not (string.is-char-whitespace c0))
              (!= c0 '.')
              (!= c0 '#')
              (!= c0 '/')
              (!= c0 '\\')
              (or (< b0 48) (> b0 57)))))
        (let
          [sym (string.substring-view line 0 (- line-len 1))]
          (unless
            (or
              (mir-route-legacy-runtime-symbol? sym)
              (mir-route-fallback-recorded? fb-set sym))
            (return
              (Err
                (str_cat.str-cat
                  "mir-route-report: unrecorded fallback function in legacy-asm: "
                  (string.copy sym))))))]
      [else unit])
    (Ok)))

(define (mir-route-crosscheck-legacy-fallbacks [u : (& MirObjectUnit)])
  (:cold) : ResultMirObjectWrite
  (let
    [mir-set : xdata_map.Map (xdata_map.with-capacity (+ u.fn-units.len 1))]
    [fb-set : xdata_map.Map
      (xdata_map.with-capacity (+ (* u.fn-fallbacks.len 2) 1))]
    (for [i (iterator.range 0 u.fn-units.len)]
      (let
        [sym (& (array-ref u.fn-units.slots i).symbol)]
        (when
          (> (string.string-length sym) 0)
          (xdata_map.insert-ref! (&mut mir-set) (string.copy sym) 1))))
    (for [i (iterator.range 0 u.fn-fallbacks.len)]
      (let
        [sym (& (array-ref u.fn-fallbacks.slots i).symbol)]
        [unquoted (mir-route-unquote-view sym)]
        [ulen : i64 (string.string-length unquoted)]
        (when
          (mir-route-sym-set-has? (& mir-set) sym)
          (return
            (Err
              (str_cat.str-cat
                "mir-route-report: symbol recorded as both MIR and fallback: "
                (string.copy sym)))))
        (xdata_map.insert-ref! (&mut fb-set) (string.copy sym) 1)
        (when
          (!= ulen (string.string-length sym))
          (xdata_map.insert-ref! (&mut fb-set) (string.copy unquoted) 1))
        (when
          (and
            (> ulen 9)
            (string.is-string-prefix-at unquoted "$typelisp" (- ulen 9)))
          (xdata_map.insert-ref!
            (&mut fb-set)
            (string.substring unquoted 0 (- ulen 9))
            1))))
    (let
      [asm (& u.legacy-asm)]
      [n : i64 (string.string-length asm)]
      [pos : i64 0]
      [in-text? : bool true]
      [in-macro? : bool false]
      (while (< pos n)
        (let
          [nl : i64 (string.index-of-byte asm pos (cast 10 : u8))]
          [end : i64
            (if (< nl 0)
              n
              nl)]
          [trim-end : i64
            (if (and
              (> end pos)
              (= (cast (string.string-ref asm (- end 1)) : i64) 13))
              (- end 1)
              end)]
          [line-len : i64 (- trim-end pos)]
          (when
            (> line-len 0)
            (match (mir-route-crosscheck-legacy-line
              (& fb-set)
              (string.substring-view asm pos line-len)
              (&mut in-text?)
              (&mut in-macro?))
              [(Ok) unit]
              [(Err message) (return (Err message))]))
          (set!
            pos
            (if (< nl 0)
              n
              (+ nl 1)))))
      (Ok))))

(define (mir-route-str-cmp [a : (& str)] [b : (& str)])
  (:cold) : i64
  (let
    [la : i64 (string.string-length a)]
    [lb : i64 (string.string-length b)]
    [lim : i64
      (if (< la lb)
        la
        lb)]
    (for [i (iterator.range 0 lim)]
      (let
        [ca : i64 (cast (string.string-ref a i) : i64)]
        [cb : i64 (cast (string.string-ref b i) : i64)]
        (when (!= ca cb) (return (- ca cb)))))
    (- la lb)))

(define (mir-route-row-greater?
  [rows : (& mir_route_rows.Vec)]
  [ia : i64]
  [ib : i64])
  (:cold) : bool
  (let
    [a (& (array-ref rows.slots ia))]
    [b (& (array-ref rows.slots ib))]
    [c : i64 (mir-route-str-cmp (& a.symbol) (& b.symbol))]
    (if (!= c 0)
      (> c 0)
      (> (mir-route-str-cmp (& a.route) (& b.route)) 0))))

(define (mir-route-sift-down!
  [rows : (& mir_route_rows.Vec)]
  [order : (&mut (__tl_dyn-array i64))]
  [start : i64]
  [end : i64])
  (:cold) : unit
  (let
    [root : i64 start]
    (while (<= (+ (* root 2) 1) end)
      (let
        [child : i64 (+ (* root 2) 1)]
        [swap-idx : i64 root]
        (when
          (mir-route-row-greater?
            rows
            (array-ref order child)
            (array-ref order swap-idx))
          (set! swap-idx child))
        (when
          (and
            (<= (+ child 1) end)
            (mir-route-row-greater?
              rows
              (array-ref order (+ child 1))
              (array-ref order swap-idx)))
          (set! swap-idx (+ child 1)))
        (when (= swap-idx root) (return unit))
        (let
          [tmp : i64 (array-ref order root)]
          (set! (array-ref order root) (array-ref order swap-idx))
          (set! (array-ref order swap-idx) tmp)
          (set! root swap-idx))))))

(define (mir-route-sort-row-order [rows : (& mir_route_rows.Vec)])
  (:cold) : (__tl_dyn-array i64)
  (let
    [n : i64 rows.len]
    [order : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    (for [i (iterator.range 0 n)]
      (set! (array-ref order i) i))
    (when (<= n 1) (return order))
    (let
      [start : i64 (/ (- n 2) 2)]
      (while (>= start 0)
        (mir-route-sift-down! rows (&mut order) start (- n 1))
        (-= start 1)))
    (let
      [end : i64 (- n 1)]
      (while (> end 0)
        (let
          [tmp : i64 (array-ref order end)]
          (set! (array-ref order end) (array-ref order 0))
          (set! (array-ref order 0) tmp)
          (-= end 1)
          (mir-route-sift-down! rows (&mut order) 0 end))))
    order))

(define (mir-route-render-tsv
  [u : (& MirObjectUnit)]
  [metrics : (& MirObjectCodeMetrics)])
  (:cold) : String
  (let
    [rows : mir_route_rows.Vec (mir_route_rows.new)]
    [cold-fns : i64 0]
    (for [i (iterator.range 0 u.fn-units.len)]
      (let
        [fu (& (array-ref u.fn-units.slots i))]
        [sym : String
          (if (>= fu.helper 0)
            (str_cat.str-cat ".Lmir_helper_" (string.int->string fu.helper))
            (string.copy (& fu.symbol)))]
        (when fu.cold? (+= cold-fns 1))
        (mir_route_rows.push-ref!
          (&mut rows)
          (MirRouteReportRow
            sym
            "mir"
            "-"
            (if fu.cold?
              1
              0)
            (mir-fn-frame-bytes u fu)
            fu.instr-len
            (array-ref metrics.fn-code-bytes i)))))
    (for [i (iterator.range 0 u.fn-fallbacks.len)]
      (let
        [fb (& (array-ref u.fn-fallbacks.slots i))]
        (mir_route_rows.push-ref!
          (&mut rows)
          (MirRouteReportRow
            (string.copy (& fb.symbol))
            "fallback"
            (string.copy (& fb.reason))
            0
            0
            0
            0))))
    (let
      [order : (__tl_dyn-array i64) (mir-route-sort-row-order (& rows))]
      [mir-fns : i64 u.fn-units.len]
      [fallback-fns : i64 u.fn-fallbacks.len]
      [eligible-fns : i64 (+ mir-fns fallback-fns)]
      [legacy-asm-bytes : i64 (string.string-length (& u.legacy-asm))]
      [out : text_buf.TextBuf (text_buf.empty)]
      (text_buf.append!
        out
        "summary\teligible_fns\tmir_fns\tfallback_fns\tcold_fns\ttotal_code_bytes\tlegacy_asm_bytes\n")
      (text_buf.append! out "summary\t")
      (text_buf.append! out (string.int->string eligible-fns))
      (text_buf.append! out "\t")
      (text_buf.append! out (string.int->string mir-fns))
      (text_buf.append! out "\t")
      (text_buf.append! out (string.int->string fallback-fns))
      (text_buf.append! out "\t")
      (text_buf.append! out (string.int->string cold-fns))
      (text_buf.append! out "\t")
      (text_buf.append! out (string.int->string metrics.total-code-bytes))
      (text_buf.append! out "\t")
      (text_buf.append! out (string.int->string legacy-asm-bytes))
      (text_buf.append! out "\n")
      (text_buf.append!
        out
        "fn\tsymbol\troute\treason\tcold\tframe_bytes\tmir_instrs\tcode_bytes\n")
      (for [k (iterator.range 0 rows.len)]
        (let
          [r (& (array-ref rows.slots (array-ref order k)))]
          (text_buf.append! out "fn\t")
          (text_buf.append! out (string.copy (& r.symbol)))
          (text_buf.append! out "\t")
          (text_buf.append! out (string.copy (& r.route)))
          (text_buf.append! out "\t")
          (text_buf.append! out (string.copy (& r.reason)))
          (text_buf.append! out "\t")
          (text_buf.append! out (string.int->string r.cold))
          (text_buf.append! out "\t")
          (text_buf.append! out (string.int->string r.frame-bytes))
          (text_buf.append! out "\t")
          (text_buf.append! out (string.int->string r.mir-instrs))
          (text_buf.append! out "\t")
          (text_buf.append! out (string.int->string r.code-bytes))
          (text_buf.append! out "\n")))
      (text_buf.render out))))

(define (mir-object-unit-write-route-report-inner
  [object-unit : (& MirObjectUnit)]
  [report-path : (& str)])
  (:cold) : ResultMirObjectWrite
  (match (mir-route-crosscheck-legacy-fallbacks object-unit)
    [(Ok) unit]
    [(Err message) (return (Err message))])
  (let
    [metrics : MirObjectCodeMetrics (mir-object-unit-code-bytes object-unit)]
    (unless
      metrics.valid
      (return
        (Err
          (str_cat.str-cat
            "mir-route-report: code-byte inspection failed: "
            (string.copy (& metrics.error))))))
    (let
      [tsv : String (mir-route-render-tsv object-unit (& metrics))]
      (match (io.try-write-file report-path (byte_buf.str-as-bytes (& tsv)))
        [(OkIoUnit) (Ok)]
        [(ErrIoUnit error)
          (Err
            (str_cat.str-cat
              "mir-route-report: cannot write report "
              (string.copy report-path)
              ": "
              (io.error-message error)))]))))

;; Verify legacy-asm fallback accounting, measure exact relaxed MIR code bytes,
;; and write the deterministic route-inspection TSV report in a temporary arena.
(define (mir-object-unit-write-route-report
  [object-unit : (& MirObjectUnit)]
  [report-path : (& str)])
  (:cold) : ResultMirObjectWrite
  (let
    [scratch : arena.Arena (arena.make)]
    [res : ResultMirObjectWrite
      (in-arena
        scratch
        (mir-object-unit-write-route-report-inner object-unit report-path))]
    [out : ResultMirObjectWrite
      (match res
        [(Ok) (Ok)]
        [(Err message) (Err (string.copy (& message)))])]
    (arena.destroy-safe! scratch)
    out))