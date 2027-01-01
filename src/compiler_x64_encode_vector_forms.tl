;; Opcode forms for the final AT&T vector dialect. Rows are sorted by
;; mnemonic, with VEX forms preceding their EVEX equivalents.
;;
;; Operand signatures are in AT&T order: x/y/z are 128/256/512-bit vector
;; registers, d/q are 32/64-bit GPRs, k is an opmask register, i is an imm8,
;; m is ordinary memory, and s/t/u are memory with a 128/256/512-bit VSIB index.
;; Each row shares one opcode, map, mandatory prefix (0/66/F3/F2), and W bit.
;; `fields` selects operand positions (zero-based) for ModRM.reg, ModRM.r/m,
;; and vvvv. A negative reg position means /digit (-1 is /0). A vvvv of -1
;; leaves the reserved prefix bits set. The immediate is -1 for absent, 0
;; for an imm8 at operand zero, or a positive one-based /is4 register slot.
;; L of -1 follows the widest vector operand or VSIB index. Mask modes are
;; none, merge, merge or zero, and required merge (gather), respectively.
;;
;; `memory` and `effect` say what an instruction does. `memory` is the bytes it
;; reads or writes there, for an EVEX form also the scale of its 8-bit
;; displacement: -1 the full vector width, -2 half and -3 a quarter of it, for a
;; gather one element, and 1 without a memory form. The last operand is the
;; result, but see `effect`.
;;
;; A result that is overwritten may keep some of its bytes, which `effect` does
;; not say: register `movss` and `movsd`, and `sqrtss`, `sqrtsd`, `cvtss2sd`,
;; `cvtsd2ss` and `cvtsi2s*`, write only the low 4 or 8, and no legacy form writes
;; bits 128 and up.
(defenum VectorPrefix
  (Legacy)
  (Vex)
  (Evex))

(defstruct Ops
  (reg i8)
  (rm i8)
  (vvvv i8)
  (immediate i8)
  (length i8)
  (memory i8)
  (mask i8)
  (effect i8))

;; What becomes of the last operand: it is overwritten; read and overwritten;
;; read like the others, for the flags; read and overwritten where the mask says,
;; which is cleared (gather); or read like the others, to store at (%rdi).
(define effect-write : i64
  0)
(define effect-update : i64
  1)
(define effect-flags : i64
  2)
(define effect-gather : i64
  3)
(define effect-store : i64
  4)

;; Fields are the narrowest types that hold their values: the table is static
;; data, so every byte saved per row is saved 495 times.
(defstruct Form
  (name String)
  (signatures String)
  (kind VectorPrefix)
  (map i8)
  (pp i8)
  (w i8)
  (opcode u8)
  (fields Ops))

(define vector-forms : (Array Form 495)
  (array
    (Form "addpd" "mx xx" (Legacy) 1 1 0 0x58 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "addps" "mx xx" (Legacy) 1 0 0 0x58 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "addsd" "mx xx" (Legacy) 1 3 0 0x58 (Ops 1 0 -1 -1 0 8 0 1))
    (Form "addss" "mx xx" (Legacy) 1 2 0 0x58 (Ops 1 0 -1 -1 0 4 0 1))
    (Form "andpd" "mx xx" (Legacy) 1 1 0 0x54 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "andps" "mx xx" (Legacy) 1 0 0 0x54 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "cmppd" "imx ixx" (Legacy) 1 1 0 0xc2 (Ops 2 1 -1 0 0 -1 0 1))
    (Form "cmpps" "imx ixx" (Legacy) 1 0 0 0xc2 (Ops 2 1 -1 0 0 -1 0 1))
    (Form "cmpsd" "imx ixx" (Legacy) 1 3 0 0xc2 (Ops 2 1 -1 0 0 8 0 1))
    (Form "cmpss" "imx ixx" (Legacy) 1 2 0 0xc2 (Ops 2 1 -1 0 0 4 0 1))
    (Form "comiss" "mx xx" (Legacy) 1 0 0 0x2f (Ops 1 0 -1 -1 0 4 0 2))
    (Form "cvtsd2ss" "mx xx" (Legacy) 1 3 0 0x5a (Ops 1 0 -1 -1 0 8 0 0))
    (Form "cvtsi2sd" "dx mx" (Legacy) 1 3 0 0x2a (Ops 1 0 -1 -1 0 4 0 0))
    (Form "cvtsi2sd" "qx" (Legacy) 1 3 1 0x2a (Ops 1 0 -1 -1 0 1 0 0))
    (Form "cvtsi2sdl" "dx mx" (Legacy) 1 3 0 0x2a (Ops 1 0 -1 -1 0 4 0 0))
    (Form "cvtsi2sdq" "mx qx" (Legacy) 1 3 1 0x2a (Ops 1 0 -1 -1 0 8 0 0))
    (Form "cvtsi2ss" "dx mx" (Legacy) 1 2 0 0x2a (Ops 1 0 -1 -1 0 4 0 0))
    (Form "cvtsi2ss" "qx" (Legacy) 1 2 1 0x2a (Ops 1 0 -1 -1 0 1 0 0))
    (Form "cvtsi2ssl" "dx mx" (Legacy) 1 2 0 0x2a (Ops 1 0 -1 -1 0 4 0 0))
    (Form "cvtsi2ssq" "mx qx" (Legacy) 1 2 1 0x2a (Ops 1 0 -1 -1 0 8 0 0))
    (Form "cvtss2sd" "mx xx" (Legacy) 1 2 0 0x5a (Ops 1 0 -1 -1 0 4 0 0))
    (Form "cvttsd2si" "xd" (Legacy) 1 3 0 0x2c (Ops 1 0 -1 -1 0 1 0 0))
    (Form "cvttsd2si" "xq" (Legacy) 1 3 1 0x2c (Ops 1 0 -1 -1 0 1 0 0))
    (Form "cvttsd2sil" "xd" (Legacy) 1 3 0 0x2c (Ops 1 0 -1 -1 0 1 0 0))
    (Form "cvttsd2siq" "xq" (Legacy) 1 3 1 0x2c (Ops 1 0 -1 -1 0 1 0 0))
    (Form "cvttss2si" "xd" (Legacy) 1 2 0 0x2c (Ops 1 0 -1 -1 0 1 0 0))
    (Form "cvttss2si" "xq" (Legacy) 1 2 1 0x2c (Ops 1 0 -1 -1 0 1 0 0))
    (Form "cvttss2sil" "xd" (Legacy) 1 2 0 0x2c (Ops 1 0 -1 -1 0 1 0 0))
    (Form "cvttss2siq" "xq" (Legacy) 1 2 1 0x2c (Ops 1 0 -1 -1 0 1 0 0))
    (Form "divpd" "mx xx" (Legacy) 1 1 0 0x5e (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "divps" "mx xx" (Legacy) 1 0 0 0x5e (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "divsd" "mx xx" (Legacy) 1 3 0 0x5e (Ops 1 0 -1 -1 0 8 0 1))
    (Form "divss" "mx xx" (Legacy) 1 2 0 0x5e (Ops 1 0 -1 -1 0 4 0 1))
    (Form "kandb" "kkk" (Vex) 1 1 0 0x41 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kandd" "kkk" (Vex) 1 1 1 0x41 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kandnb" "kkk" (Vex) 1 1 0 0x42 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kandnd" "kkk" (Vex) 1 1 1 0x42 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kandnq" "kkk" (Vex) 1 0 1 0x42 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kandnw" "kkk" (Vex) 1 0 0 0x42 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kandq" "kkk" (Vex) 1 0 1 0x41 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kandw" "kkk" (Vex) 1 0 0 0x41 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kmovb" "kk mk" (Vex) 1 1 0 0x90 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "kmovb" "km" (Vex) 1 1 0 0x91 (Ops 0 1 -1 -1 0 1 0 0))
    (Form "kmovb" "dk" (Vex) 1 1 0 0x92 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "kmovb" "kd" (Vex) 1 1 0 0x93 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "kmovd" "kk mk" (Vex) 1 1 1 0x90 (Ops 1 0 -1 -1 0 4 0 0))
    (Form "kmovd" "km" (Vex) 1 1 1 0x91 (Ops 0 1 -1 -1 0 4 0 0))
    (Form "kmovd" "dk" (Vex) 1 3 0 0x92 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "kmovd" "kd" (Vex) 1 3 0 0x93 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "kmovq" "kk mk" (Vex) 1 0 1 0x90 (Ops 1 0 -1 -1 0 8 0 0))
    (Form "kmovq" "km" (Vex) 1 0 1 0x91 (Ops 0 1 -1 -1 0 8 0 0))
    (Form "kmovq" "qk" (Vex) 1 3 1 0x92 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "kmovq" "kq" (Vex) 1 3 1 0x93 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "kmovw" "kk mk" (Vex) 1 0 0 0x90 (Ops 1 0 -1 -1 0 2 0 0))
    (Form "kmovw" "km" (Vex) 1 0 0 0x91 (Ops 0 1 -1 -1 0 2 0 0))
    (Form "kmovw" "dk" (Vex) 1 0 0 0x92 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "kmovw" "kd" (Vex) 1 0 0 0x93 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "knotb" "kk" (Vex) 1 1 0 0x44 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "knotd" "kk" (Vex) 1 1 1 0x44 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "knotq" "kk" (Vex) 1 0 1 0x44 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "knotw" "kk" (Vex) 1 0 0 0x44 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "korb" "kkk" (Vex) 1 1 0 0x45 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kord" "kkk" (Vex) 1 1 1 0x45 (Ops 2 0 1 -1 1 1 0 0))
    (Form "korq" "kkk" (Vex) 1 0 1 0x45 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kortestb" "kk" (Vex) 1 1 0 0x98 (Ops 1 0 -1 -1 0 1 0 2))
    (Form "kortestd" "kk" (Vex) 1 1 1 0x98 (Ops 1 0 -1 -1 0 1 0 2))
    (Form "kortestq" "kk" (Vex) 1 0 1 0x98 (Ops 1 0 -1 -1 0 1 0 2))
    (Form "kortestw" "kk" (Vex) 1 0 0 0x98 (Ops 1 0 -1 -1 0 1 0 2))
    (Form "korw" "kkk" (Vex) 1 0 0 0x45 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kshiftlb" "ikk" (Vex) 3 1 0 0x32 (Ops 2 1 -1 0 0 1 0 0))
    (Form "kshiftld" "ikk" (Vex) 3 1 0 0x33 (Ops 2 1 -1 0 0 1 0 0))
    (Form "kshiftlq" "ikk" (Vex) 3 1 1 0x33 (Ops 2 1 -1 0 0 1 0 0))
    (Form "kshiftlw" "ikk" (Vex) 3 1 1 0x32 (Ops 2 1 -1 0 0 1 0 0))
    (Form "kshiftrb" "ikk" (Vex) 3 1 0 0x30 (Ops 2 1 -1 0 0 1 0 0))
    (Form "kshiftrd" "ikk" (Vex) 3 1 0 0x31 (Ops 2 1 -1 0 0 1 0 0))
    (Form "kshiftrq" "ikk" (Vex) 3 1 1 0x31 (Ops 2 1 -1 0 0 1 0 0))
    (Form "kshiftrw" "ikk" (Vex) 3 1 1 0x30 (Ops 2 1 -1 0 0 1 0 0))
    (Form "ktestb" "kk" (Vex) 1 1 0 0x99 (Ops 1 0 -1 -1 0 1 0 2))
    (Form "ktestd" "kk" (Vex) 1 1 1 0x99 (Ops 1 0 -1 -1 0 1 0 2))
    (Form "ktestq" "kk" (Vex) 1 0 1 0x99 (Ops 1 0 -1 -1 0 1 0 2))
    (Form "ktestw" "kk" (Vex) 1 0 0 0x99 (Ops 1 0 -1 -1 0 1 0 2))
    (Form "kxnorb" "kkk" (Vex) 1 1 0 0x46 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kxnord" "kkk" (Vex) 1 1 1 0x46 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kxnorq" "kkk" (Vex) 1 0 1 0x46 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kxnorw" "kkk" (Vex) 1 0 0 0x46 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kxorb" "kkk" (Vex) 1 1 0 0x47 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kxord" "kkk" (Vex) 1 1 1 0x47 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kxorq" "kkk" (Vex) 1 0 1 0x47 (Ops 2 0 1 -1 1 1 0 0))
    (Form "kxorw" "kkk" (Vex) 1 0 0 0x47 (Ops 2 0 1 -1 1 1 0 0))
    (Form "maxps" "mx xx" (Legacy) 1 0 0 0x5f (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "maxsd" "mx xx" (Legacy) 1 3 0 0x5f (Ops 1 0 -1 -1 0 8 0 1))
    (Form "maxss" "mx xx" (Legacy) 1 2 0 0x5f (Ops 1 0 -1 -1 0 4 0 1))
    (Form "minps" "mx xx" (Legacy) 1 0 0 0x5d (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "minsd" "mx xx" (Legacy) 1 3 0 0x5d (Ops 1 0 -1 -1 0 8 0 1))
    (Form "minss" "mx xx" (Legacy) 1 2 0 0x5d (Ops 1 0 -1 -1 0 4 0 1))
    (Form "movapd" "mx xx" (Legacy) 1 1 0 0x28 (Ops 1 0 -1 -1 0 -1 0 0))
    (Form "movapd" "xm" (Legacy) 1 1 0 0x29 (Ops 0 1 -1 -1 0 -1 0 0))
    (Form "movaps" "mx xx" (Legacy) 1 0 0 0x28 (Ops 1 0 -1 -1 0 -1 0 0))
    (Form "movaps" "xm" (Legacy) 1 0 0 0x29 (Ops 0 1 -1 -1 0 -1 0 0))
    (Form "movd" "dx mx" (Legacy) 1 1 0 0x6e (Ops 1 0 -1 -1 0 4 0 0))
    (Form "movd" "xd xm" (Legacy) 1 1 0 0x7e (Ops 0 1 -1 -1 0 4 0 0))
    (Form "movd" "qx" (Legacy) 1 1 1 0x6e (Ops 1 0 -1 -1 0 1 0 0))
    (Form "movd" "xq" (Legacy) 1 1 1 0x7e (Ops 0 1 -1 -1 0 1 0 0))
    (Form "movdqa" "mx xx" (Legacy) 1 1 0 0x6f (Ops 1 0 -1 -1 0 -1 0 0))
    (Form "movdqa" "xm" (Legacy) 1 1 0 0x7f (Ops 0 1 -1 -1 0 -1 0 0))
    (Form "movdqu" "mx xx" (Legacy) 1 2 0 0x6f (Ops 1 0 -1 -1 0 -1 0 0))
    (Form "movdqu" "xm" (Legacy) 1 2 0 0x7f (Ops 0 1 -1 -1 0 -1 0 0))
    (Form "movmskpd" "xd xq" (Legacy) 1 1 0 0x50 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "movmskps" "xd xq" (Legacy) 1 0 0 0x50 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "movq" "xm" (Legacy) 1 1 0 0xd6 (Ops 0 1 -1 -1 0 8 0 0))
    (Form "movq" "qx" (Legacy) 1 1 1 0x6e (Ops 1 0 -1 -1 0 1 0 0))
    (Form "movq" "xq" (Legacy) 1 1 1 0x7e (Ops 0 1 -1 -1 0 1 0 0))
    (Form "movq" "mx xx" (Legacy) 1 2 0 0x7e (Ops 1 0 -1 -1 0 8 0 0))
    (Form "movsd" "mx xx" (Legacy) 1 3 0 0x10 (Ops 1 0 -1 -1 0 8 0 0))
    (Form "movsd" "xm" (Legacy) 1 3 0 0x11 (Ops 0 1 -1 -1 0 8 0 0))
    (Form "movss" "mx xx" (Legacy) 1 2 0 0x10 (Ops 1 0 -1 -1 0 4 0 0))
    (Form "movss" "xm" (Legacy) 1 2 0 0x11 (Ops 0 1 -1 -1 0 4 0 0))
    (Form "movupd" "mx xx" (Legacy) 1 1 0 0x10 (Ops 1 0 -1 -1 0 -1 0 0))
    (Form "movupd" "xm" (Legacy) 1 1 0 0x11 (Ops 0 1 -1 -1 0 -1 0 0))
    (Form "movups" "mx xx" (Legacy) 1 0 0 0x10 (Ops 1 0 -1 -1 0 -1 0 0))
    (Form "movups" "xm" (Legacy) 1 0 0 0x11 (Ops 0 1 -1 -1 0 -1 0 0))
    (Form "mulpd" "mx xx" (Legacy) 1 1 0 0x59 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "mulps" "mx xx" (Legacy) 1 0 0 0x59 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "mulsd" "mx xx" (Legacy) 1 3 0 0x59 (Ops 1 0 -1 -1 0 8 0 1))
    (Form "mulss" "mx xx" (Legacy) 1 2 0 0x59 (Ops 1 0 -1 -1 0 4 0 1))
    (Form "packsswb" "mx xx" (Legacy) 1 1 0 0x63 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "packuswb" "mx xx" (Legacy) 1 1 0 0x67 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "paddb" "mx xx" (Legacy) 1 1 0 0xfc (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "paddd" "mx xx" (Legacy) 1 1 0 0xfe (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "paddq" "mx xx" (Legacy) 1 1 0 0xd4 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "paddw" "mx xx" (Legacy) 1 1 0 0xfd (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "pand" "mx xx" (Legacy) 1 1 0 0xdb (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "pandn" "mx xx" (Legacy) 1 1 0 0xdf (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "pcmpeqb" "mx xx" (Legacy) 1 1 0 0x74 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "pcmpeqd" "mx xx" (Legacy) 1 1 0 0x76 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "pcmpeqw" "mx xx" (Legacy) 1 1 0 0x75 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "pcmpgtb" "mx xx" (Legacy) 1 1 0 0x64 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "pcmpgtd" "mx xx" (Legacy) 1 1 0 0x66 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "pcmpgtw" "mx xx" (Legacy) 1 1 0 0x65 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "pextrb" "ixd ixm ixq" (Legacy) 3 1 0 0x14 (Ops 1 2 -1 0 0 1 0 0))
    (Form "pextrd" "ixd ixm" (Legacy) 3 1 0 0x16 (Ops 1 2 -1 0 0 4 0 0))
    (Form "pextrq" "ixm ixq" (Legacy) 3 1 1 0x16 (Ops 1 2 -1 0 0 8 0 0))
    (Form "pextrw" "ixd ixq" (Legacy) 1 1 0 0xc5 (Ops 2 1 -1 0 0 1 0 0))
    (Form "pextrw" "ixm" (Legacy) 3 1 0 0x15 (Ops 1 2 -1 0 0 2 0 0))
    (Form "pinsrb" "idx imx iqx" (Legacy) 3 1 0 0x20 (Ops 2 1 -1 0 0 1 0 1))
    (Form "pinsrd" "idx imx" (Legacy) 3 1 0 0x22 (Ops 2 1 -1 0 0 4 0 1))
    (Form "pinsrq" "imx iqx" (Legacy) 3 1 1 0x22 (Ops 2 1 -1 0 0 8 0 1))
    (Form "pinsrw" "idx imx iqx" (Legacy) 1 1 0 0xc4 (Ops 2 1 -1 0 0 2 0 1))
    (Form "pmovmskb" "xd xq" (Legacy) 1 1 0 0xd7 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "pmovsxbd" "mx xx" (Legacy) 2 1 0 0x21 (Ops 1 0 -1 -1 0 -3 0 0))
    (Form "pmovsxbw" "mx xx" (Legacy) 2 1 0 0x20 (Ops 1 0 -1 -1 0 -2 0 0))
    (Form "pmovzxbd" "mx xx" (Legacy) 2 1 0 0x31 (Ops 1 0 -1 -1 0 -3 0 0))
    (Form "pmovzxbw" "mx xx" (Legacy) 2 1 0 0x30 (Ops 1 0 -1 -1 0 -2 0 0))
    (Form "pmullw" "mx xx" (Legacy) 1 1 0 0xd5 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "pmuludq" "mx xx" (Legacy) 1 1 0 0xf4 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "por" "mx xx" (Legacy) 1 1 0 0xeb (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "pshufb" "mx xx" (Legacy) 2 1 0 0x00 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "pshufd" "imx ixx" (Legacy) 1 1 0 0x70 (Ops 2 1 -1 0 0 -1 0 0))
    (Form "pslld" "ix" (Legacy) 1 1 0 0x72 (Ops -7 1 -1 0 0 1 0 1))
    (Form "pslld" "mx xx" (Legacy) 1 1 0 0xf2 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "pslldq" "ix" (Legacy) 1 1 0 0x73 (Ops -8 1 -1 0 0 1 0 1))
    (Form "psllq" "ix" (Legacy) 1 1 0 0x73 (Ops -7 1 -1 0 0 1 0 1))
    (Form "psllq" "mx xx" (Legacy) 1 1 0 0xf3 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "psllw" "ix" (Legacy) 1 1 0 0x71 (Ops -7 1 -1 0 0 1 0 1))
    (Form "psllw" "mx xx" (Legacy) 1 1 0 0xf1 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "psrad" "ix" (Legacy) 1 1 0 0x72 (Ops -5 1 -1 0 0 1 0 1))
    (Form "psrad" "mx xx" (Legacy) 1 1 0 0xe2 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "psraw" "ix" (Legacy) 1 1 0 0x71 (Ops -5 1 -1 0 0 1 0 1))
    (Form "psraw" "mx xx" (Legacy) 1 1 0 0xe1 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "psrld" "ix" (Legacy) 1 1 0 0x72 (Ops -3 1 -1 0 0 1 0 1))
    (Form "psrld" "mx xx" (Legacy) 1 1 0 0xd2 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "psrldq" "ix" (Legacy) 1 1 0 0x73 (Ops -4 1 -1 0 0 1 0 1))
    (Form "psrlq" "ix" (Legacy) 1 1 0 0x73 (Ops -3 1 -1 0 0 1 0 1))
    (Form "psrlq" "mx xx" (Legacy) 1 1 0 0xd3 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "psrlw" "ix" (Legacy) 1 1 0 0x71 (Ops -3 1 -1 0 0 1 0 1))
    (Form "psrlw" "mx xx" (Legacy) 1 1 0 0xd1 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "psubb" "mx xx" (Legacy) 1 1 0 0xf8 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "psubd" "mx xx" (Legacy) 1 1 0 0xfa (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "psubq" "mx xx" (Legacy) 1 1 0 0xfb (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "psubw" "mx xx" (Legacy) 1 1 0 0xf9 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "ptest" "mx xx" (Legacy) 2 1 0 0x17 (Ops 1 0 -1 -1 0 -1 0 2))
    (Form "punpckhbw" "mx xx" (Legacy) 1 1 0 0x68 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "punpcklbw" "mx xx" (Legacy) 1 1 0 0x60 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "punpckldq" "mx xx" (Legacy) 1 1 0 0x62 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "punpcklqdq" "mx xx" (Legacy) 1 1 0 0x6c (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "punpcklwd" "mx xx" (Legacy) 1 1 0 0x61 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "pxor" "mx xx" (Legacy) 1 1 0 0xef (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "shufps" "imx ixx" (Legacy) 1 0 0 0xc6 (Ops 2 1 -1 0 0 -1 0 1))
    (Form "sqrtpd" "mx xx" (Legacy) 1 1 0 0x51 (Ops 1 0 -1 -1 0 -1 0 0))
    (Form "sqrtps" "mx xx" (Legacy) 1 0 0 0x51 (Ops 1 0 -1 -1 0 -1 0 0))
    (Form "sqrtsd" "mx xx" (Legacy) 1 3 0 0x51 (Ops 1 0 -1 -1 0 8 0 0))
    (Form "sqrtss" "mx xx" (Legacy) 1 2 0 0x51 (Ops 1 0 -1 -1 0 4 0 0))
    (Form "subpd" "mx xx" (Legacy) 1 1 0 0x5c (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "subps" "mx xx" (Legacy) 1 0 0 0x5c (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "subsd" "mx xx" (Legacy) 1 3 0 0x5c (Ops 1 0 -1 -1 0 8 0 1))
    (Form "subss" "mx xx" (Legacy) 1 2 0 0x5c (Ops 1 0 -1 -1 0 4 0 1))
    (Form "ucomisd" "mx xx" (Legacy) 1 1 0 0x2e (Ops 1 0 -1 -1 0 8 0 2))
    (Form "ucomiss" "mx xx" (Legacy) 1 0 0 0x2e (Ops 1 0 -1 -1 0 4 0 2))
    (Form "unpckhpd" "mx xx" (Legacy) 1 1 0 0x15 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "unpckhps" "mx xx" (Legacy) 1 0 0 0x15 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "unpcklpd" "mx xx" (Legacy) 1 1 0 0x14 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "unpcklps" "mx xx" (Legacy) 1 0 0 0x14 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "vaddpd" "mxx myy xxx yyy" (Vex) 1 1 0 0x58 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vaddpd"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      1
      0x58
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vaddps" "mxx myy xxx yyy" (Vex) 1 0 0 0x58 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vaddps"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      0
      0
      0x58
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vaddsd" "mxx xxx" (Vex) 1 3 0 0x58 (Ops 2 0 1 -1 -1 8 0 0))
    (Form "vaddsd" "mxx xxx" (Evex) 1 3 1 0x58 (Ops 2 0 1 -1 -1 8 2 0))
    (Form "vaddss" "mxx xxx" (Vex) 1 2 0 0x58 (Ops 2 0 1 -1 -1 4 0 0))
    (Form "vaddss" "mxx xxx" (Evex) 1 2 0 0x58 (Ops 2 0 1 -1 -1 4 2 0))
    (Form
      "valignd"
      "imxx imyy imzz ixxx iyyy izzz"
      (Evex)
      3
      1
      0
      0x03
      (Ops 3 1 2 0 -1 -1 2 0))
    (Form
      "valignq"
      "imxx imyy imzz ixxx iyyy izzz"
      (Evex)
      3
      1
      1
      0x03
      (Ops 3 1 2 0 -1 -1 2 0))
    (Form
      "vblendvpd"
      "xmxx xxxx ymyy yyyy"
      (Vex)
      3
      1
      0
      0x4b
      (Ops 3 1 2 1 -1 -1 0 0))
    (Form "vbroadcastf128" "my" (Vex) 2 1 0 0x1a (Ops 1 0 -1 -1 -1 16 0 0))
    (Form "vbroadcasti128" "my" (Vex) 2 1 0 0x5a (Ops 1 0 -1 -1 -1 16 0 0))
    (Form "vbroadcastsd" "my xy" (Vex) 2 1 0 0x19 (Ops 1 0 -1 -1 -1 8 0 0))
    (Form
      "vbroadcastsd"
      "my mz xy xz"
      (Evex)
      2
      1
      1
      0x19
      (Ops 1 0 -1 -1 -1 8 2 0))
    (Form
      "vbroadcastss"
      "mx my xx xy"
      (Vex)
      2
      1
      0
      0x18
      (Ops 1 0 -1 -1 -1 4 0 0))
    (Form
      "vbroadcastss"
      "mx my mz xx xy xz"
      (Evex)
      2
      1
      0
      0x18
      (Ops 1 0 -1 -1 -1 4 2 0))
    (Form
      "vcmppd"
      "imxx imyy ixxx iyyy"
      (Vex)
      1
      1
      0
      0xc2
      (Ops 3 1 2 0 -1 -1 0 0))
    (Form
      "vcmppd"
      "imxk imyk imzk ixxk iyyk izzk"
      (Evex)
      1
      1
      1
      0xc2
      (Ops 3 1 2 0 -1 -1 1 0))
    (Form
      "vcmpps"
      "imxx imyy ixxx iyyy"
      (Vex)
      1
      0
      0
      0xc2
      (Ops 3 1 2 0 -1 -1 0 0))
    (Form
      "vcmpps"
      "imxk imyk imzk ixxk iyyk izzk"
      (Evex)
      1
      0
      0
      0xc2
      (Ops 3 1 2 0 -1 -1 1 0))
    (Form "vextractf128" "iym iyx" (Vex) 3 1 0 0x19 (Ops 1 2 -1 0 -1 16 0 0))
    (Form "vextractf32x8" "izm" (Evex) 3 1 0 0x1b (Ops 1 2 -1 0 -1 32 1 0))
    (Form "vextractf32x8" "izy" (Evex) 3 1 0 0x1b (Ops 1 2 -1 0 -1 1 2 0))
    (Form "vextractf64x4" "izm" (Evex) 3 1 1 0x1b (Ops 1 2 -1 0 -1 32 1 0))
    (Form "vextractf64x4" "izy" (Evex) 3 1 1 0x1b (Ops 1 2 -1 0 -1 1 2 0))
    (Form "vextracti128" "iym iyx" (Vex) 3 1 0 0x39 (Ops 1 2 -1 0 -1 16 0 0))
    (Form "vextracti32x4" "iym izm" (Evex) 3 1 0 0x39 (Ops 1 2 -1 0 -1 16 1 0))
    (Form "vextracti32x4" "iyx izx" (Evex) 3 1 0 0x39 (Ops 1 2 -1 0 -1 1 2 0))
    (Form "vextracti64x4" "izm" (Evex) 3 1 1 0x3b (Ops 1 2 -1 0 -1 32 1 0))
    (Form "vextracti64x4" "izy" (Evex) 3 1 1 0x3b (Ops 1 2 -1 0 -1 1 2 0))
    (Form "vfmadd132sd" "mxx xxx" (Vex) 2 1 1 0x99 (Ops 2 0 1 -1 0 8 0 1))
    (Form "vfmadd132sd" "mxx xxx" (Evex) 2 1 1 0x99 (Ops 2 0 1 -1 0 8 2 1))
    (Form "vfmadd132ss" "mxx xxx" (Vex) 2 1 0 0x99 (Ops 2 0 1 -1 0 4 0 1))
    (Form "vfmadd132ss" "mxx xxx" (Evex) 2 1 0 0x99 (Ops 2 0 1 -1 0 4 2 1))
    (Form "vfmadd213sd" "mxx xxx" (Vex) 2 1 1 0xa9 (Ops 2 0 1 -1 0 8 0 1))
    (Form "vfmadd213sd" "mxx xxx" (Evex) 2 1 1 0xa9 (Ops 2 0 1 -1 0 8 2 1))
    (Form "vfmadd213ss" "mxx xxx" (Vex) 2 1 0 0xa9 (Ops 2 0 1 -1 0 4 0 1))
    (Form "vfmadd213ss" "mxx xxx" (Evex) 2 1 0 0xa9 (Ops 2 0 1 -1 0 4 2 1))
    (Form "vfmadd231sd" "mxx xxx" (Vex) 2 1 1 0xb9 (Ops 2 0 1 -1 0 8 0 1))
    (Form "vfmadd231sd" "mxx xxx" (Evex) 2 1 1 0xb9 (Ops 2 0 1 -1 0 8 2 1))
    (Form "vfmadd231ss" "mxx xxx" (Vex) 2 1 0 0xb9 (Ops 2 0 1 -1 0 4 0 1))
    (Form "vfmadd231ss" "mxx xxx" (Evex) 2 1 0 0xb9 (Ops 2 0 1 -1 0 4 2 1))
    (Form "vgatherqpd" "xsx yty" (Vex) 2 1 1 0x93 (Ops 2 1 0 -1 -1 8 0 3))
    (Form "vgatherqpd" "sx ty uz" (Evex) 2 1 1 0x93 (Ops 1 0 -1 -1 -1 8 3 3))
    (Form "vgatherqps" "xsx xtx" (Vex) 2 1 0 0x93 (Ops 2 1 0 -1 -1 4 0 3))
    (Form "vgatherqps" "sx tx uy" (Evex) 2 1 0 0x93 (Ops 1 0 -1 -1 -1 4 3 3))
    (Form "vinserti64x4" "imzz iyzz" (Evex) 3 1 1 0x3a (Ops 3 1 2 0 -1 32 2 0))
    (Form "vmaskmovdqu" "xx" (Vex) 1 1 0 0xf7 (Ops 1 0 -1 -1 -1 -1 0 4))
    (Form "vmaskmovpd" "mxx myy" (Vex) 2 1 0 0x2d (Ops 2 0 1 -1 -1 -1 0 0))
    (Form "vmaskmovpd" "xxm yym" (Vex) 2 1 0 0x2f (Ops 0 2 1 -1 -1 -1 0 0))
    (Form "vmaskmovps" "mxx myy" (Vex) 2 1 0 0x2c (Ops 2 0 1 -1 -1 -1 0 0))
    (Form "vmaskmovps" "xxm yym" (Vex) 2 1 0 0x2e (Ops 0 2 1 -1 -1 -1 0 0))
    (Form "vmovd" "dx mx" (Vex) 1 1 0 0x6e (Ops 1 0 -1 -1 -1 4 0 0))
    (Form "vmovd" "xd xm" (Vex) 1 1 0 0x7e (Ops 0 1 -1 -1 -1 4 0 0))
    (Form "vmovd" "qx" (Vex) 1 1 1 0x6e (Ops 1 0 -1 -1 -1 1 0 0))
    (Form "vmovd" "xq" (Vex) 1 1 1 0x7e (Ops 0 1 -1 -1 -1 1 0 0))
    (Form "vmovd" "dx mx" (Evex) 1 1 0 0x6e (Ops 1 0 -1 -1 -1 4 0 0))
    (Form "vmovd" "xd xm" (Evex) 1 1 0 0x7e (Ops 0 1 -1 -1 -1 4 0 0))
    (Form "vmovd" "xx" (Evex) 1 2 0 0x7e (Ops 1 0 -1 -1 -1 1 0 0))
    (Form "vmovdqa" "mx my xx yy" (Vex) 1 1 0 0x6f (Ops 1 0 -1 -1 -1 -1 0 0))
    (Form "vmovdqa" "xm ym" (Vex) 1 1 0 0x7f (Ops 0 1 -1 -1 -1 -1 0 0))
    (Form
      "vmovdqa64"
      "mx my mz xx yy zz"
      (Evex)
      1
      1
      1
      0x6f
      (Ops 1 0 -1 -1 -1 -1 2 0))
    (Form "vmovdqa64" "xm ym zm" (Evex) 1 1 1 0x7f (Ops 0 1 -1 -1 -1 -1 1 0))
    (Form "vmovdqu" "mx my xx yy" (Vex) 1 2 0 0x6f (Ops 1 0 -1 -1 -1 -1 0 0))
    (Form "vmovdqu" "xm ym" (Vex) 1 2 0 0x7f (Ops 0 1 -1 -1 -1 -1 0 0))
    (Form
      "vmovdqu16"
      "mx my mz xx yy zz"
      (Evex)
      1
      3
      1
      0x6f
      (Ops 1 0 -1 -1 -1 -1 2 0))
    (Form "vmovdqu16" "xm ym zm" (Evex) 1 3 1 0x7f (Ops 0 1 -1 -1 -1 -1 1 0))
    (Form
      "vmovdqu32"
      "mx my mz xx yy zz"
      (Evex)
      1
      2
      0
      0x6f
      (Ops 1 0 -1 -1 -1 -1 2 0))
    (Form "vmovdqu32" "xm ym zm" (Evex) 1 2 0 0x7f (Ops 0 1 -1 -1 -1 -1 1 0))
    (Form
      "vmovdqu64"
      "mx my mz xx yy zz"
      (Evex)
      1
      2
      1
      0x6f
      (Ops 1 0 -1 -1 -1 -1 2 0))
    (Form "vmovdqu64" "xm ym zm" (Evex) 1 2 1 0x7f (Ops 0 1 -1 -1 -1 -1 1 0))
    (Form
      "vmovdqu8"
      "mx my mz xx yy zz"
      (Evex)
      1
      3
      0
      0x6f
      (Ops 1 0 -1 -1 -1 -1 2 0))
    (Form "vmovdqu8" "xm ym zm" (Evex) 1 3 0 0x7f (Ops 0 1 -1 -1 -1 -1 1 0))
    (Form "vmovq" "xm" (Vex) 1 1 0 0xd6 (Ops 0 1 -1 -1 -1 8 0 0))
    (Form "vmovq" "qx" (Vex) 1 1 1 0x6e (Ops 1 0 -1 -1 -1 1 0 0))
    (Form "vmovq" "xq" (Vex) 1 1 1 0x7e (Ops 0 1 -1 -1 -1 1 0 0))
    (Form "vmovq" "mx xx" (Vex) 1 2 0 0x7e (Ops 1 0 -1 -1 -1 8 0 0))
    (Form "vmovq" "mx qx" (Evex) 1 1 1 0x6e (Ops 1 0 -1 -1 -1 8 0 0))
    (Form "vmovq" "xm xq" (Evex) 1 1 1 0x7e (Ops 0 1 -1 -1 -1 8 0 0))
    (Form "vmovq" "xx" (Evex) 1 2 1 0x7e (Ops 1 0 -1 -1 -1 1 0 0))
    (Form "vmovupd" "mx my xx yy" (Vex) 1 1 0 0x10 (Ops 1 0 -1 -1 -1 -1 0 0))
    (Form "vmovupd" "xm ym" (Vex) 1 1 0 0x11 (Ops 0 1 -1 -1 -1 -1 0 0))
    (Form
      "vmovupd"
      "mx my mz xx yy zz"
      (Evex)
      1
      1
      1
      0x10
      (Ops 1 0 -1 -1 -1 -1 2 0))
    (Form "vmovupd" "xm ym zm" (Evex) 1 1 1 0x11 (Ops 0 1 -1 -1 -1 -1 1 0))
    (Form "vmovups" "mx my xx yy" (Vex) 1 0 0 0x10 (Ops 1 0 -1 -1 -1 -1 0 0))
    (Form "vmovups" "xm ym" (Vex) 1 0 0 0x11 (Ops 0 1 -1 -1 -1 -1 0 0))
    (Form
      "vmovups"
      "mx my mz xx yy zz"
      (Evex)
      1
      0
      0
      0x10
      (Ops 1 0 -1 -1 -1 -1 2 0))
    (Form "vmovups" "xm ym zm" (Evex) 1 0 0 0x11 (Ops 0 1 -1 -1 -1 -1 1 0))
    (Form "vmulpd" "mxx myy xxx yyy" (Vex) 1 1 0 0x59 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vmulpd"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      1
      0x59
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vmulps" "mxx myy xxx yyy" (Vex) 1 0 0 0x59 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vmulps"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      0
      0
      0x59
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpabsb" "mx my xx yy" (Vex) 2 1 0 0x1c (Ops 1 0 -1 -1 -1 -1 0 0))
    (Form
      "vpabsb"
      "mx my mz xx yy zz"
      (Evex)
      2
      1
      0
      0x1c
      (Ops 1 0 -1 -1 -1 -1 2 0))
    (Form
      "vpacksswb"
      "mxx myy xxx yyy"
      (Vex)
      1
      1
      0
      0x63
      (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpackusdw"
      "mxx myy xxx yyy"
      (Vex)
      2
      1
      0
      0x2b
      (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpackusdw"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      0
      0x2b
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vpackuswb"
      "mxx myy xxx yyy"
      (Vex)
      1
      1
      0
      0x67
      (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpackuswb"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      0
      0x67
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpaddb" "mxx myy xxx yyy" (Vex) 1 1 0 0xfc (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpaddb"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      0
      0xfc
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpaddd" "mxx myy xxx yyy" (Vex) 1 1 0 0xfe (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpaddd"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      0
      0xfe
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpaddq" "mxx myy xxx yyy" (Vex) 1 1 0 0xd4 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpaddq"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      1
      0xd4
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpaddw" "mxx myy xxx yyy" (Vex) 1 1 0 0xfd (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpaddw"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      0
      0xfd
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpand" "mxx myy xxx yyy" (Vex) 1 1 0 0xdb (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpandd"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      0
      0xdb
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpandn" "mxx myy xxx yyy" (Vex) 1 1 0 0xdf (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpandnd"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      0
      0xdf
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vpandnq"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      1
      0xdf
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vpandq"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      1
      0xdb
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vpblendd"
      "imxx imyy ixxx iyyy"
      (Vex)
      3
      1
      0
      0x02
      (Ops 3 1 2 0 -1 -1 0 0))
    (Form
      "vpblendvb"
      "xmxx xxxx ymyy yyyy"
      (Vex)
      3
      1
      0
      0x4c
      (Ops 3 1 2 1 -1 -1 0 0))
    (Form
      "vpbroadcastb"
      "mx my xx xy"
      (Vex)
      2
      1
      0
      0x78
      (Ops 1 0 -1 -1 -1 1 0 0))
    (Form
      "vpbroadcastb"
      "mx my mz xx xy xz"
      (Evex)
      2
      1
      0
      0x78
      (Ops 1 0 -1 -1 -1 1 2 0))
    (Form "vpbroadcastb" "dx dy dz" (Evex) 2 1 0 0x7a (Ops 1 0 -1 -1 -1 1 2 0))
    (Form
      "vpbroadcastd"
      "mx my xx xy"
      (Vex)
      2
      1
      0
      0x58
      (Ops 1 0 -1 -1 -1 4 0 0))
    (Form
      "vpbroadcastd"
      "mx my mz xx xy xz"
      (Evex)
      2
      1
      0
      0x58
      (Ops 1 0 -1 -1 -1 4 2 0))
    (Form "vpbroadcastd" "dx dy dz" (Evex) 2 1 0 0x7c (Ops 1 0 -1 -1 -1 1 2 0))
    (Form
      "vpbroadcastq"
      "mx my xx xy"
      (Vex)
      2
      1
      0
      0x59
      (Ops 1 0 -1 -1 -1 8 0 0))
    (Form
      "vpbroadcastq"
      "mx my mz xx xy xz"
      (Evex)
      2
      1
      1
      0x59
      (Ops 1 0 -1 -1 -1 8 2 0))
    (Form "vpbroadcastq" "qx qy qz" (Evex) 2 1 1 0x7c (Ops 1 0 -1 -1 -1 1 2 0))
    (Form
      "vpbroadcastw"
      "mx my xx xy"
      (Vex)
      2
      1
      0
      0x79
      (Ops 1 0 -1 -1 -1 2 0 0))
    (Form
      "vpbroadcastw"
      "mx my mz xx xy xz"
      (Evex)
      2
      1
      0
      0x79
      (Ops 1 0 -1 -1 -1 2 2 0))
    (Form "vpbroadcastw" "dx dy dz" (Evex) 2 1 0 0x7b (Ops 1 0 -1 -1 -1 1 2 0))
    (Form
      "vpcmpb"
      "imxk imyk imzk ixxk iyyk izzk"
      (Evex)
      3
      1
      0
      0x3f
      (Ops 3 1 2 0 -1 -1 1 0))
    (Form
      "vpcmpd"
      "imxk imyk imzk ixxk iyyk izzk"
      (Evex)
      3
      1
      0
      0x1f
      (Ops 3 1 2 0 -1 -1 1 0))
    (Form
      "vpcmpeqb"
      "mxx myy xxx yyy"
      (Vex)
      1
      1
      0
      0x74
      (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpcmpeqb"
      "mxk myk mzk xxk yyk zzk"
      (Evex)
      1
      1
      0
      0x74
      (Ops 2 0 1 -1 -1 -1 1 0))
    (Form
      "vpcmpeqd"
      "mxx myy xxx yyy"
      (Vex)
      1
      1
      0
      0x76
      (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpcmpeqd"
      "mxk myk mzk xxk yyk zzk"
      (Evex)
      1
      1
      0
      0x76
      (Ops 2 0 1 -1 -1 -1 1 0))
    (Form
      "vpcmpeqq"
      "mxx myy xxx yyy"
      (Vex)
      2
      1
      0
      0x29
      (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpcmpeqq"
      "mxk myk mzk xxk yyk zzk"
      (Evex)
      2
      1
      1
      0x29
      (Ops 2 0 1 -1 -1 -1 1 0))
    (Form
      "vpcmpeqw"
      "mxx myy xxx yyy"
      (Vex)
      1
      1
      0
      0x75
      (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpcmpeqw"
      "mxk myk mzk xxk yyk zzk"
      (Evex)
      1
      1
      0
      0x75
      (Ops 2 0 1 -1 -1 -1 1 0))
    (Form
      "vpcmpgtb"
      "mxx myy xxx yyy"
      (Vex)
      1
      1
      0
      0x64
      (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpcmpgtb"
      "mxk myk mzk xxk yyk zzk"
      (Evex)
      1
      1
      0
      0x64
      (Ops 2 0 1 -1 -1 -1 1 0))
    (Form
      "vpcmpgtd"
      "mxx myy xxx yyy"
      (Vex)
      1
      1
      0
      0x66
      (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpcmpgtd"
      "mxk myk mzk xxk yyk zzk"
      (Evex)
      1
      1
      0
      0x66
      (Ops 2 0 1 -1 -1 -1 1 0))
    (Form
      "vpcmpgtq"
      "mxx myy xxx yyy"
      (Vex)
      2
      1
      0
      0x37
      (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpcmpgtq"
      "mxk myk mzk xxk yyk zzk"
      (Evex)
      2
      1
      1
      0x37
      (Ops 2 0 1 -1 -1 -1 1 0))
    (Form
      "vpcmpgtw"
      "mxx myy xxx yyy"
      (Vex)
      1
      1
      0
      0x65
      (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpcmpgtw"
      "mxk myk mzk xxk yyk zzk"
      (Evex)
      1
      1
      0
      0x65
      (Ops 2 0 1 -1 -1 -1 1 0))
    (Form
      "vpcmpq"
      "imxk imyk imzk ixxk iyyk izzk"
      (Evex)
      3
      1
      1
      0x1f
      (Ops 3 1 2 0 -1 -1 1 0))
    (Form
      "vpcmpub"
      "imxk imyk imzk ixxk iyyk izzk"
      (Evex)
      3
      1
      0
      0x3e
      (Ops 3 1 2 0 -1 -1 1 0))
    (Form
      "vpcmpud"
      "imxk imyk imzk ixxk iyyk izzk"
      (Evex)
      3
      1
      0
      0x1e
      (Ops 3 1 2 0 -1 -1 1 0))
    (Form
      "vpcmpuq"
      "imxk imyk imzk ixxk iyyk izzk"
      (Evex)
      3
      1
      1
      0x1e
      (Ops 3 1 2 0 -1 -1 1 0))
    (Form
      "vpcmpuw"
      "imxk imyk imzk ixxk iyyk izzk"
      (Evex)
      3
      1
      1
      0x3e
      (Ops 3 1 2 0 -1 -1 1 0))
    (Form
      "vpcmpw"
      "imxk imyk imzk ixxk iyyk izzk"
      (Evex)
      3
      1
      1
      0x3f
      (Ops 3 1 2 0 -1 -1 1 0))
    (Form "vperm2i128" "imyy iyyy" (Vex) 3 1 0 0x46 (Ops 3 1 2 0 -1 -1 0 0))
    (Form "vpermd" "myy yyy" (Vex) 2 1 0 0x36 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form "vpermd" "myy mzz yyy zzz" (Evex) 2 1 0 0x36 (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpermq" "imy iyy" (Vex) 3 1 1 0x00 (Ops 2 1 -1 0 -1 -1 0 0))
    (Form "vpermq" "myy mzz yyy zzz" (Evex) 2 1 1 0x36 (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpermq" "imy imz iyy izz" (Evex) 3 1 1 0x00 (Ops 2 1 -1 0 -1 -1 2 0))
    (Form "vpextrd" "ixd ixm" (Vex) 3 1 0 0x16 (Ops 1 2 -1 0 -1 4 0 0))
    (Form "vpextrd" "ixd ixm" (Evex) 3 1 0 0x16 (Ops 1 2 -1 0 -1 4 0 0))
    (Form "vpextrq" "ixm ixq" (Vex) 3 1 1 0x16 (Ops 1 2 -1 0 -1 8 0 0))
    (Form "vpextrq" "ixm ixq" (Evex) 3 1 1 0x16 (Ops 1 2 -1 0 -1 8 0 0))
    (Form "vpgatherqd" "xsx xtx" (Vex) 2 1 0 0x91 (Ops 2 1 0 -1 -1 4 0 3))
    (Form "vpgatherqd" "sx tx uy" (Evex) 2 1 0 0x91 (Ops 1 0 -1 -1 -1 4 3 3))
    (Form "vpgatherqq" "xsx yty" (Vex) 2 1 1 0x91 (Ops 2 1 0 -1 -1 8 0 3))
    (Form "vpgatherqq" "sx ty uz" (Evex) 2 1 1 0x91 (Ops 1 0 -1 -1 -1 8 3 3))
    (Form "vpmaskmovd" "mxx myy" (Vex) 2 1 0 0x8c (Ops 2 0 1 -1 -1 -1 0 0))
    (Form "vpmaskmovd" "xxm yym" (Vex) 2 1 0 0x8e (Ops 0 2 1 -1 -1 -1 0 0))
    (Form "vpmaskmovq" "mxx myy" (Vex) 2 1 1 0x8c (Ops 2 0 1 -1 -1 -1 0 0))
    (Form "vpmaskmovq" "xxm yym" (Vex) 2 1 1 0x8e (Ops 0 2 1 -1 -1 -1 0 0))
    (Form "vpmaxsd" "mxx myy xxx yyy" (Vex) 2 1 0 0x3d (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpmaxsd"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      0
      0x3d
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vpmaxsq"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      1
      0x3d
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpminsb" "mxx myy xxx yyy" (Vex) 2 1 0 0x38 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpminsb"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      0
      0x38
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpminsd" "mxx myy xxx yyy" (Vex) 2 1 0 0x39 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpminsd"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      0
      0x39
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vpminsq"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      1
      0x39
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpminsw" "mxx myy xxx yyy" (Vex) 1 1 0 0xea (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpminsw"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      0
      0xea
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpminub" "mxx myy xxx yyy" (Vex) 1 1 0 0xda (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpminub"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      0
      0xda
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpminuw" "mxx myy xxx yyy" (Vex) 2 1 0 0x3a (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpminuw"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      0
      0x3a
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpmovmskb" "xd xq yd yq" (Vex) 1 1 0 0xd7 (Ops 1 0 -1 -1 -1 1 0 0))
    (Form "vpmovqd" "zy" (Evex) 2 2 0 0x35 (Ops 0 1 -1 -1 -1 1 2 0))
    (Form "vpmovsxbd" "mx my xx xy" (Vex) 2 1 0 0x21 (Ops 1 0 -1 -1 -1 -3 0 0))
    (Form "vpmovsxbd" "mx xx xy xz" (Evex) 2 1 0 0x21 (Ops 1 0 -1 -1 -1 4 2 0))
    (Form "vpmovsxbd" "my" (Evex) 2 1 0 0x21 (Ops 1 0 -1 -1 -1 8 2 0))
    (Form "vpmovsxbd" "mz" (Evex) 2 1 0 0x21 (Ops 1 0 -1 -1 -1 16 2 0))
    (Form "vpmovsxbw" "mx my xx xy" (Vex) 2 1 0 0x20 (Ops 1 0 -1 -1 -1 -2 0 0))
    (Form "vpmovsxwd" "mx my xx xy" (Vex) 2 1 0 0x23 (Ops 1 0 -1 -1 -1 -2 0 0))
    (Form "vpmovsxwd" "mx xx xy yz" (Evex) 2 1 0 0x23 (Ops 1 0 -1 -1 -1 8 2 0))
    (Form "vpmovsxwd" "my" (Evex) 2 1 0 0x23 (Ops 1 0 -1 -1 -1 16 2 0))
    (Form "vpmovsxwd" "mz" (Evex) 2 1 0 0x23 (Ops 1 0 -1 -1 -1 32 2 0))
    (Form "vpmovzxbd" "mx my xx xy" (Vex) 2 1 0 0x31 (Ops 1 0 -1 -1 -1 -3 0 0))
    (Form "vpmovzxbd" "mx xx xy xz" (Evex) 2 1 0 0x31 (Ops 1 0 -1 -1 -1 4 2 0))
    (Form "vpmovzxbd" "my" (Evex) 2 1 0 0x31 (Ops 1 0 -1 -1 -1 8 2 0))
    (Form "vpmovzxbd" "mz" (Evex) 2 1 0 0x31 (Ops 1 0 -1 -1 -1 16 2 0))
    (Form "vpmovzxwd" "mx my xx xy" (Vex) 2 1 0 0x33 (Ops 1 0 -1 -1 -1 -2 0 0))
    (Form "vpmovzxwd" "mx xx xy yz" (Evex) 2 1 0 0x33 (Ops 1 0 -1 -1 -1 8 2 0))
    (Form "vpmovzxwd" "my" (Evex) 2 1 0 0x33 (Ops 1 0 -1 -1 -1 16 2 0))
    (Form "vpmovzxwd" "mz" (Evex) 2 1 0 0x33 (Ops 1 0 -1 -1 -1 32 2 0))
    (Form "vpmulld" "mxx myy xxx yyy" (Vex) 2 1 0 0x40 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpmulld"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      0
      0x40
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vpmullq"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      1
      0x40
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpmullw" "mxx myy xxx yyy" (Vex) 1 1 0 0xd5 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpmullw"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      0
      0xd5
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vpmuludq"
      "mxx myy xxx yyy"
      (Vex)
      1
      1
      0
      0xf4
      (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpmuludq"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      1
      0xf4
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpor" "mxx myy xxx yyy" (Vex) 1 1 0 0xeb (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpord"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      0
      0xeb
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vporq"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      1
      0xeb
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpshufb" "mxx myy xxx yyy" (Vex) 2 1 0 0x00 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpshufb"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      0
      0x00
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpshufd" "imx imy ixx iyy" (Vex) 1 1 0 0x70 (Ops 2 1 -1 0 -1 -1 0 0))
    (Form
      "vpshufd"
      "imx imy imz ixx iyy izz"
      (Evex)
      1
      1
      0
      0x70
      (Ops 2 1 -1 0 -1 -1 2 0))
    (Form "vpslld" "ixx iyy" (Vex) 1 1 0 0x72 (Ops -7 1 2 0 -1 1 0 0))
    (Form "vpslld" "mxx myy xxx xyy" (Vex) 1 1 0 0xf2 (Ops 2 0 1 -1 -1 16 0 0))
    (Form
      "vpslld"
      "imx imy imz ixx iyy izz"
      (Evex)
      1
      1
      0
      0x72
      (Ops -7 1 2 0 -1 -1 2 0))
    (Form "vpslld" "mxx xxx xyy xzz" (Evex) 1 1 0 0xf2 (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpslld" "myy mzz" (Evex) 1 1 0 0xf2 (Ops 2 0 1 -1 -1 16 2 0))
    (Form "vpslldq" "ixx iyy" (Vex) 1 1 0 0x73 (Ops -8 1 2 0 -1 1 0 0))
    (Form
      "vpslldq"
      "imx imy imz ixx iyy izz"
      (Evex)
      1
      1
      0
      0x73
      (Ops -8 1 2 0 -1 -1 0 0))
    (Form "vpsllq" "ixx iyy" (Vex) 1 1 0 0x73 (Ops -7 1 2 0 -1 1 0 0))
    (Form "vpsllq" "mxx myy xxx xyy" (Vex) 1 1 0 0xf3 (Ops 2 0 1 -1 -1 16 0 0))
    (Form
      "vpsllq"
      "imx imy imz ixx iyy izz"
      (Evex)
      1
      1
      1
      0x73
      (Ops -7 1 2 0 -1 -1 2 0))
    (Form "vpsllq" "mxx xxx xyy xzz" (Evex) 1 1 1 0xf3 (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpsllq" "myy mzz" (Evex) 1 1 1 0xf3 (Ops 2 0 1 -1 -1 16 2 0))
    (Form "vpsllvd" "mxx myy xxx yyy" (Vex) 2 1 0 0x47 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpsllvd"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      0
      0x47
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpsllvq" "mxx myy xxx yyy" (Vex) 2 1 1 0x47 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpsllvq"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      1
      0x47
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vpsllvw"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      1
      0x12
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpsllw" "ixx iyy" (Vex) 1 1 0 0x71 (Ops -7 1 2 0 -1 1 0 0))
    (Form "vpsllw" "mxx myy xxx xyy" (Vex) 1 1 0 0xf1 (Ops 2 0 1 -1 -1 16 0 0))
    (Form
      "vpsllw"
      "imx imy imz ixx iyy izz"
      (Evex)
      1
      1
      0
      0x71
      (Ops -7 1 2 0 -1 -1 2 0))
    (Form "vpsllw" "mxx xxx xyy xzz" (Evex) 1 1 0 0xf1 (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpsllw" "myy mzz" (Evex) 1 1 0 0xf1 (Ops 2 0 1 -1 -1 16 2 0))
    (Form "vpsravd" "mxx myy xxx yyy" (Vex) 2 1 0 0x46 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpsravd"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      0
      0x46
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vpsravq"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      1
      0x46
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vpsravw"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      1
      0x11
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpsrld" "ixx iyy" (Vex) 1 1 0 0x72 (Ops -3 1 2 0 -1 1 0 0))
    (Form "vpsrld" "mxx myy xxx xyy" (Vex) 1 1 0 0xd2 (Ops 2 0 1 -1 -1 16 0 0))
    (Form
      "vpsrld"
      "imx imy imz ixx iyy izz"
      (Evex)
      1
      1
      0
      0x72
      (Ops -3 1 2 0 -1 -1 2 0))
    (Form "vpsrld" "mxx xxx xyy xzz" (Evex) 1 1 0 0xd2 (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpsrld" "myy mzz" (Evex) 1 1 0 0xd2 (Ops 2 0 1 -1 -1 16 2 0))
    (Form "vpsrldq" "ixx iyy" (Vex) 1 1 0 0x73 (Ops -4 1 2 0 -1 1 0 0))
    (Form
      "vpsrldq"
      "imx imy imz ixx iyy izz"
      (Evex)
      1
      1
      0
      0x73
      (Ops -4 1 2 0 -1 -1 0 0))
    (Form "vpsrlq" "ixx iyy" (Vex) 1 1 0 0x73 (Ops -3 1 2 0 -1 1 0 0))
    (Form "vpsrlq" "mxx myy xxx xyy" (Vex) 1 1 0 0xd3 (Ops 2 0 1 -1 -1 16 0 0))
    (Form
      "vpsrlq"
      "imx imy imz ixx iyy izz"
      (Evex)
      1
      1
      1
      0x73
      (Ops -3 1 2 0 -1 -1 2 0))
    (Form "vpsrlq" "mxx xxx xyy xzz" (Evex) 1 1 1 0xd3 (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpsrlq" "myy mzz" (Evex) 1 1 1 0xd3 (Ops 2 0 1 -1 -1 16 2 0))
    (Form "vpsrlvd" "mxx myy xxx yyy" (Vex) 2 1 0 0x45 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpsrlvd"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      0
      0x45
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpsrlvq" "mxx myy xxx yyy" (Vex) 2 1 1 0x45 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpsrlvq"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      1
      0x45
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vpsrlvw"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      2
      1
      1
      0x10
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpsrlw" "ixx iyy" (Vex) 1 1 0 0x71 (Ops -3 1 2 0 -1 1 0 0))
    (Form "vpsrlw" "mxx myy xxx xyy" (Vex) 1 1 0 0xd1 (Ops 2 0 1 -1 -1 16 0 0))
    (Form
      "vpsrlw"
      "imx imy imz ixx iyy izz"
      (Evex)
      1
      1
      0
      0x71
      (Ops -3 1 2 0 -1 -1 2 0))
    (Form "vpsrlw" "mxx xxx xyy xzz" (Evex) 1 1 0 0xd1 (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpsrlw" "myy mzz" (Evex) 1 1 0 0xd1 (Ops 2 0 1 -1 -1 16 2 0))
    (Form "vpsubb" "mxx myy xxx yyy" (Vex) 1 1 0 0xf8 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpsubb"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      0
      0xf8
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpsubd" "mxx myy xxx yyy" (Vex) 1 1 0 0xfa (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpsubd"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      0
      0xfa
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpsubq" "mxx myy xxx yyy" (Vex) 1 1 0 0xfb (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpsubq"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      1
      0xfb
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpsubw" "mxx myy xxx yyy" (Vex) 1 1 0 0xf9 (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpsubw"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      0
      0xf9
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vpternlogd"
      "imxx imyy imzz ixxx iyyy izzz"
      (Evex)
      3
      1
      0
      0x25
      (Ops 3 1 2 0 -1 -1 2 1))
    (Form
      "vpunpckhqdq"
      "mxx myy xxx yyy"
      (Vex)
      1
      1
      0
      0x6d
      (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpunpckhqdq"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      1
      0x6d
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vpxor" "mxx myy xxx yyy" (Vex) 1 1 0 0xef (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vpxord"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      0
      0xef
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vpxorq"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      1
      0xef
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vshufps"
      "imxx imyy ixxx iyyy"
      (Vex)
      1
      0
      0
      0xc6
      (Ops 3 1 2 0 -1 -1 0 0))
    (Form
      "vshufps"
      "imxx imyy imzz ixxx iyyy izzz"
      (Evex)
      1
      0
      0
      0xc6
      (Ops 3 1 2 0 -1 -1 2 0))
    (Form "vsqrtpd" "mx my xx yy" (Vex) 1 1 0 0x51 (Ops 1 0 -1 -1 -1 -1 0 0))
    (Form
      "vsqrtpd"
      "mx my mz xx yy zz"
      (Evex)
      1
      1
      1
      0x51
      (Ops 1 0 -1 -1 -1 -1 2 0))
    (Form "vsqrtps" "mx my xx yy" (Vex) 1 0 0 0x51 (Ops 1 0 -1 -1 -1 -1 0 0))
    (Form
      "vsqrtps"
      "mx my mz xx yy zz"
      (Evex)
      1
      0
      0
      0x51
      (Ops 1 0 -1 -1 -1 -1 2 0))
    (Form "vsubpd" "mxx myy xxx yyy" (Vex) 1 1 0 0x5c (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vsubpd"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      1
      0x5c
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "vsubps" "mxx myy xxx yyy" (Vex) 1 0 0 0x5c (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vsubps"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      0
      0
      0x5c
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form
      "vunpckhpd"
      "mxx myy xxx yyy"
      (Vex)
      1
      1
      0
      0x15
      (Ops 2 0 1 -1 -1 -1 0 0))
    (Form
      "vunpckhpd"
      "mxx myy mzz xxx yyy zzz"
      (Evex)
      1
      1
      1
      0x15
      (Ops 2 0 1 -1 -1 -1 2 0))
    (Form "xorpd" "mx xx" (Legacy) 1 1 0 0x57 (Ops 1 0 -1 -1 0 -1 0 1))
    (Form "xorps" "mx xx" (Legacy) 1 0 0 0x57 (Ops 1 0 -1 -1 0 -1 0 1))))

;; Rows of `vector-forms` that MIR vector instructions name. A row added to the
;; table moves the ones after it; `x64-mir-vector-row-numbers` pins each number
;; to its mnemonic and signatures. `-z` is the 512-bit EVEX form, `-i` a shift
;; or permutation by an immediate, `-gk` and `-g` a GP source, `-kg` a
;; GP result.
(define addpd : i64
  0)
(define addps : i64
  1)
(define cmppd : i64
  6)
(define cmpps : i64
  7)
(define divpd : i64
  29)
(define divps : i64
  30)
(define kandnb : i64
  35)
(define kandnd : i64
  36)
(define kandnq : i64
  37)
(define kandnw : i64
  38)
(define kandq : i64
  39)
(define kmovb-kk : i64
  41)
(define kmovd-kk : i64
  45)
(define kmovq-kk : i64
  49)
(define kmovq-store : i64
  50)
(define kmovq-gk : i64
  51)
(define kmovq-kg : i64
  52)
(define kmovw-kk : i64
  53)
(define kmovw-gk : i64
  55)
(define knotb : i64
  57)
(define knotd : i64
  58)
(define knotq : i64
  59)
(define knotw : i64
  60)
(define korq : i64
  63)
(define kortestb : i64
  64)
(define kortestd : i64
  65)
(define kortestq : i64
  66)
(define kortestw : i64
  67)
(define kshiftlq : i64
  71)
(define kshiftlw : i64
  72)
(define kshiftrq : i64
  75)
(define kxnorw : i64
  84)
(define kxorq : i64
  87)
(define mulpd : i64
  121)
(define mulps : i64
  122)
(define packsswb : i64
  125)
(define packuswb : i64
  126)
(define paddb : i64
  127)
(define paddd : i64
  128)
(define paddq : i64
  129)
(define paddw : i64
  130)
(define pand : i64
  131)
(define pandn : i64
  132)
(define pcmpeqb : i64
  133)
(define pcmpeqd : i64
  134)
(define pcmpeqw : i64
  135)
(define pcmpgtb : i64
  136)
(define pcmpgtd : i64
  137)
(define pcmpgtw : i64
  138)
(define pinsrw-i : i64
  147)
(define pmullw : i64
  153)
(define pmuludq : i64
  154)
(define por : i64
  155)
(define pshufd : i64
  157)
(define pslld-i : i64
  158)
(define pslldq-i : i64
  160)
(define psllq-i : i64
  161)
(define psllw-i : i64
  163)
(define psrad-i : i64
  165)
(define psrld-i : i64
  169)
(define psrldq-i : i64
  171)
(define psrlq-i : i64
  172)
(define psrlw-i : i64
  174)
(define psubb : i64
  176)
(define psubd : i64
  177)
(define psubq : i64
  178)
(define psubw : i64
  179)
(define punpckhbw : i64
  181)
(define punpcklbw : i64
  182)
(define punpckldq : i64
  183)
(define punpcklqdq : i64
  184)
(define punpcklwd : i64
  185)
(define pxor : i64
  186)
(define shufps : i64
  187)
(define sqrtpd : i64
  188)
(define sqrtps : i64
  189)
(define subpd : i64
  192)
(define subps : i64
  193)
(define vaddpd : i64
  202)
(define vaddpd-z : i64
  203)
(define vaddps : i64
  204)
(define vaddps-z : i64
  205)
(define valignd-z : i64
  210)
(define valignq-z : i64
  211)
(define vblendvpd : i64
  212)
(define vbroadcastsd : i64
  215)
(define vbroadcastsd-z : i64
  216)
(define vbroadcastss : i64
  217)
(define vbroadcastss-z : i64
  218)
(define vcmppd : i64
  219)
(define vcmppd-z : i64
  220)
(define vcmpps : i64
  221)
(define vcmpps-z : i64
  222)
(define vextracti128 : i64
  228)
(define vextracti64x4-z : i64
  232)
(define vfmadd213sd : i64
  237)
(define vfmadd213ss : i64
  239)
(define vfmadd231sd : i64
  241)
(define vfmadd231ss : i64
  243)
(define vinserti64x4-z-i : i64
  249)
(define vmaskmovps-load : i64
  253)
(define vmaskmovps-store : i64
  254)
(define vmovdqu-load : i64
  266)
(define vmovdqu-store : i64
  267)
(define vmovdqu16-z-load : i64
  268)
(define vmovdqu16-z-store : i64
  269)
(define vmovdqu64-z-load : i64
  272)
(define vmovdqu64-z-store : i64
  273)
(define vmovdqu8-z-load : i64
  274)
(define vmovdqu8-z-store : i64
  275)
(define vmovups-load : i64
  287)
(define vmovups-store : i64
  288)
(define vmovups-z-load : i64
  289)
(define vmovups-z-store : i64
  290)
(define vmulpd : i64
  291)
(define vmulpd-z : i64
  292)
(define vmulps : i64
  293)
(define vmulps-z : i64
  294)
(define vpabsb-z : i64
  296)
(define vpacksswb : i64
  297)
(define vpackuswb : i64
  300)
(define vpaddb : i64
  302)
(define vpaddb-z : i64
  303)
(define vpaddd : i64
  304)
(define vpaddd-z : i64
  305)
(define vpaddq : i64
  306)
(define vpaddq-z : i64
  307)
(define vpaddw : i64
  308)
(define vpaddw-z : i64
  309)
(define vpand : i64
  310)
(define vpandq-z : i64
  315)
(define vpblendd-i : i64
  316)
(define vpblendvb : i64
  317)
(define vpbroadcastb : i64
  318)
(define vpbroadcastb-z : i64
  319)
(define vpbroadcastb-z-g : i64
  320)
(define vpbroadcastd : i64
  321)
(define vpbroadcastd-z : i64
  322)
(define vpbroadcastd-z-g : i64
  323)
(define vpbroadcastq : i64
  324)
(define vpbroadcastq-z : i64
  325)
(define vpbroadcastq-z-g : i64
  326)
(define vpbroadcastw : i64
  327)
(define vpbroadcastw-z : i64
  328)
(define vpbroadcastw-z-g : i64
  329)
(define vpcmpb-z : i64
  330)
(define vpcmpd-z : i64
  331)
(define vpcmpeqb : i64
  332)
(define vpcmpeqd : i64
  334)
(define vpcmpeqq : i64
  336)
(define vpcmpeqw : i64
  338)
(define vpcmpgtb : i64
  340)
(define vpcmpgtd : i64
  342)
(define vpcmpgtq : i64
  344)
(define vpcmpgtw : i64
  346)
(define vpcmpq-z : i64
  348)
(define vpcmpub-z : i64
  349)
(define vpcmpud-z : i64
  350)
(define vpcmpuq-z : i64
  351)
(define vpcmpuw-z : i64
  352)
(define vpcmpw-z : i64
  353)
(define vperm2i128 : i64
  354)
(define vpermd : i64
  355)
(define vpermd-z : i64
  356)
(define vpermq-i : i64
  357)
(define vpermq-z : i64
  358)
(define vpmaskmovq-load : i64
  370)
(define vpmaskmovq-store : i64
  371)
(define vpmaxsd : i64
  372)
(define vpmaxsd-z : i64
  373)
(define vpmaxsq-z : i64
  374)
(define vpminsd : i64
  377)
(define vpminsd-z : i64
  378)
(define vpminsq-z : i64
  379)
(define vpmovmskb : i64
  386)
(define vpmovqd-z : i64
  387)
(define vpmovsxbw : i64
  392)
(define vpmulld : i64
  405)
(define vpmulld-z : i64
  406)
(define vpmullq-z : i64
  407)
(define vpmullw : i64
  408)
(define vpmullw-z : i64
  409)
(define vpmuludq : i64
  410)
(define vpor : i64
  412)
(define vporq-z : i64
  414)
(define vpshufd-i : i64
  417)
(define vpslld-i : i64
  419)
(define vpslld-z-i : i64
  421)
(define vpslldq-i : i64
  424)
(define vpsllq-i : i64
  426)
(define vpsllq-z-i : i64
  428)
(define vpsllvd : i64
  431)
(define vpsllvd-z : i64
  432)
(define vpsllvq : i64
  433)
(define vpsllvq-z : i64
  434)
(define vpsllvw-z : i64
  435)
(define vpsllw-i : i64
  436)
(define vpsllw-z-i : i64
  438)
(define vpsravd : i64
  441)
(define vpsravd-z : i64
  442)
(define vpsravq-z : i64
  443)
(define vpsravw-z : i64
  444)
(define vpsrld-i : i64
  445)
(define vpsrld-z-i : i64
  447)
(define vpsrldq-i : i64
  450)
(define vpsrlq-i : i64
  452)
(define vpsrlq-z-i : i64
  454)
(define vpsrlvd : i64
  457)
(define vpsrlvd-z : i64
  458)
(define vpsrlvq : i64
  459)
(define vpsrlvq-z : i64
  460)
(define vpsrlvw-z : i64
  461)
(define vpsrlw-i : i64
  462)
(define vpsrlw-z-i : i64
  464)
(define vpsubb : i64
  467)
(define vpsubb-z : i64
  468)
(define vpsubd : i64
  469)
(define vpsubd-z : i64
  470)
(define vpsubq : i64
  471)
(define vpsubq-z : i64
  472)
(define vpsubw : i64
  473)
(define vpsubw-z : i64
  474)
(define vpternlogd-z : i64
  475)
(define vpxor : i64
  478)
(define vpxord-z : i64
  479)
(define vpxorq-z : i64
  480)
(define vshufps-i : i64
  481)
(define vsqrtpd : i64
  483)
(define vsqrtpd-z : i64
  484)
(define vsqrtps : i64
  485)
(define vsqrtps-z : i64
  486)
(define vsubpd : i64
  487)
(define vsubpd-z : i64
  488)
(define vsubps : i64
  489)
(define vsubps-z : i64
  490)

;; The VEX forms of the scalar instructions: `mir-op-fp` writes these by its
;; sub-op, not by row, so they take none of the row numbers of `vector-forms`.
(define vex-scalar-forms : (Array Form 36)
  (array
    (Form "vandpd" "mxx xxx" (Vex) 1 1 0 0x54 (Ops 2 0 1 -1 0 -1 0 0))
    (Form "vandps" "mxx xxx" (Vex) 1 0 0 0x54 (Ops 2 0 1 -1 0 -1 0 0))
    (Form "vcmpsd" "imxx ixxx" (Vex) 1 3 0 0xc2 (Ops 3 1 2 0 0 8 0 0))
    (Form "vcmpss" "imxx ixxx" (Vex) 1 2 0 0xc2 (Ops 3 1 2 0 0 4 0 0))
    (Form "vcvtsd2ss" "mxx xxx" (Vex) 1 3 0 0x5a (Ops 2 0 1 -1 0 8 0 0))
    (Form "vcvtsi2sdl" "mxx dxx" (Vex) 1 3 0 0x2a (Ops 2 0 1 -1 0 4 0 0))
    (Form "vcvtsi2sdq" "mxx qxx" (Vex) 1 3 1 0x2a (Ops 2 0 1 -1 0 8 0 0))
    (Form "vcvtsi2ssl" "mxx dxx" (Vex) 1 2 0 0x2a (Ops 2 0 1 -1 0 4 0 0))
    (Form "vcvtsi2ssq" "mxx qxx" (Vex) 1 2 1 0x2a (Ops 2 0 1 -1 0 8 0 0))
    (Form "vcvtss2sd" "mxx xxx" (Vex) 1 2 0 0x5a (Ops 2 0 1 -1 0 4 0 0))
    (Form "vcvttsd2siq" "xq" (Vex) 1 3 1 0x2c (Ops 1 0 -1 -1 0 1 0 0))
    (Form "vcvttss2siq" "xq" (Vex) 1 2 1 0x2c (Ops 1 0 -1 -1 0 1 0 0))
    (Form "vdivsd" "mxx xxx" (Vex) 1 3 0 0x5e (Ops 2 0 1 -1 0 8 0 0))
    (Form "vdivss" "mxx xxx" (Vex) 1 2 0 0x5e (Ops 2 0 1 -1 0 4 0 0))
    (Form "vmaxsd" "mxx xxx" (Vex) 1 3 0 0x5f (Ops 2 0 1 -1 0 8 0 0))
    (Form "vmaxss" "mxx xxx" (Vex) 1 2 0 0x5f (Ops 2 0 1 -1 0 4 0 0))
    (Form "vminsd" "mxx xxx" (Vex) 1 3 0 0x5d (Ops 2 0 1 -1 0 8 0 0))
    (Form "vminss" "mxx xxx" (Vex) 1 2 0 0x5d (Ops 2 0 1 -1 0 4 0 0))
    (Form "vmovapd" "xx" (Vex) 1 1 0 0x28 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "vmovaps" "xx" (Vex) 1 0 0 0x28 (Ops 1 0 -1 -1 0 1 0 0))
    (Form "vmovsd" "mx" (Vex) 1 3 0 0x10 (Ops 1 0 -1 -1 0 8 0 0))
    (Form "vmovsd" "xm" (Vex) 1 3 0 0x11 (Ops 0 1 -1 -1 0 8 0 0))
    (Form "vmovsd" "xxx" (Vex) 1 3 0 0x10 (Ops 2 0 1 -1 0 1 0 0))
    (Form "vmovss" "mx" (Vex) 1 2 0 0x10 (Ops 1 0 -1 -1 0 4 0 0))
    (Form "vmovss" "xm" (Vex) 1 2 0 0x11 (Ops 0 1 -1 -1 0 4 0 0))
    (Form "vmovss" "xxx" (Vex) 1 2 0 0x10 (Ops 2 0 1 -1 0 1 0 0))
    (Form "vmulsd" "mxx xxx" (Vex) 1 3 0 0x59 (Ops 2 0 1 -1 0 8 0 0))
    (Form "vmulss" "mxx xxx" (Vex) 1 2 0 0x59 (Ops 2 0 1 -1 0 4 0 0))
    (Form "vsqrtsd" "mxx xxx" (Vex) 1 3 0 0x51 (Ops 2 0 1 -1 0 8 0 0))
    (Form "vsqrtss" "mxx xxx" (Vex) 1 2 0 0x51 (Ops 2 0 1 -1 0 4 0 0))
    (Form "vsubsd" "mxx xxx" (Vex) 1 3 0 0x5c (Ops 2 0 1 -1 0 8 0 0))
    (Form "vsubss" "mxx xxx" (Vex) 1 2 0 0x5c (Ops 2 0 1 -1 0 4 0 0))
    (Form "vucomisd" "mx xx" (Vex) 1 1 0 0x2e (Ops 1 0 -1 -1 0 8 0 2))
    (Form "vucomiss" "mx xx" (Vex) 1 0 0 0x2e (Ops 1 0 -1 -1 0 4 0 2))
    (Form "vxorpd" "mxx xxx" (Vex) 1 1 0 0x57 (Ops 2 0 1 -1 0 -1 0 0))
    (Form "vxorps" "mxx xxx" (Vex) 1 0 0 0x57 (Ops 2 0 1 -1 0 -1 0 0))))