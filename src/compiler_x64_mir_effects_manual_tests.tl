;; What each typed MIR instruction does, by `compiler_x64_mir_effects`, against a
;; second source: all the bytes emitted for it, taken apart here, and what the
;; Intel manual (volume 2, "Instruction Operand Encoding" and "Flags Affected")
;; says of each opcode in them. Neither MIR's opcodes nor the rows of the vector
;; form table are.
(import compiler_linux_asm_layout as asm)
(import compiler_linux_asm_reader as reader)
(import compiler_linux_asm_symbols as sym)
(import compiler_x64_encode_bytes as enc)
(import compiler_x64_encode_operands as op)
(import compiler_x64_encode_vector as vector)
(import compiler_x64_encode_vector_forms as forms)
(import compiler_x64_mir_effects as fx)
(import compiler_x64_mir_object as mo)
(import compiler_x64_mir_print as mir_print)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.test)
(import stdlib.vector as vec)
(import (vec.vector String core) as strings)
(import (vec.vector i64 core) as ints)

;; An instruction taken apart. `kind` is 'L' (legacy), 'V' (VEX) or 'E' (EVEX);
;; `pp` is 0 to 3 for no prefix, 66, F3 and F2; `mod` is -1 without a ModRM byte,
;; and `base` and `index` are -1 without a register. `end` is where the next one
;; starts.
(defstruct Decoded
  (kind char)
  (pp i64)
  (map i64)
  (w i64)
  (opcode i64)
  (mod i64)
  (reg i64)
  (rm i64)
  (base i64)
  (index i64)
  (vvvv i64)
  (length i64)
  (mask i64)
  (last i64)
  (end i64))

(define (bit [value : i64] [n : i64]) : i64
  (bit-and (shr value n) 1))

(define (inverted [value : i64] [n : i64]) : i64
  (- 1 (bit value n)))

;; Whether opcode `opcode` of `map` has a ModRM byte in legacy code.
(define (modrm? [map : i64] [opcode : i64]) : bool
  (if (= map 0)
    (not
      (or
        (and (< opcode 0x40) (>= (bit-and opcode 7) 4))
        (or
          (and (>= opcode 0x50) (< opcode 0x60))
          (or
            (and (>= opcode 0xa8) (< opcode 0xc0))
            (any? [other
              (array
                (cast 0x99 : i64)
                0xa4
                0xa5
                0xc3
                0xc9
                0xe8
                0xe9
                0xeb
                0xfc
                0xfd)]
              (= opcode other))))
        (= (shr opcode 4) 7)))
    (not
      (and
        (= map 1)
        (or
          (= (shr opcode 4) 8)
          (any? [other (array (cast 0x05 : i64) 0x0b 0xa2)]
            (= opcode other)))))))

;; The bytes of immediate or branch offset that follow the operands.
(define (immediate-bytes [d : (& Decoded)]) : i64
  (let
    [o : i64 d.opcode]
    [wide : i64
      (if (and (= d.pp 1) (= d.w 0))
        2
        4)]
    (match d.map
      [0
        (cond
          [(< o 0x40)
            (match (bit-and o 7)
              [4 1]
              [5 wide]
              [_ 0])]
          [(or (= (shr o 4) 7) (= o 0xeb)) 1]
          [(or (= o 0xe8) (= o 0xe9)) 4]
          [(any? [byte (array (cast 0x6b : i64) 0x80 0x83 0xa8 0xc0 0xc1 0xc6)]
              (= o byte))
            1]
          [(any? [full (array (cast 0x69 : i64) 0x81 0xa9 0xc7)]
              (= o full))
            wide]
          [(= (shr o 3) 0x17)
            (if (= d.w 1)
              8
              wide)]
          ;; Only `test` of this group has one.
          [(and (or (= o 0xf6) (= o 0xf7)) (= (bit-and d.reg 7) 0))
            (if (= o 0xf6)
              1
              wide)]
          [else 0])]
      [1
        (cond
          [(and (= d.kind 'L') (= (shr o 4) 8)) 4]
          [(any? [byte
              (array (cast 0x70 : i64) 0x71 0x72 0x73 0xba 0xc2 0xc4 0xc5 0xc6)]
              (= o byte))
            1]
          [else 0])]
      [3 1]
      [_ 0])))

(define (byte-at [code : (& (Slice u8))] [at : i64]) : i64
  (if (< at (length code))
    (cast (array-ref code at) : i64)
    0))

;; The instruction at `start`.
(define (decode [code : (& (Slice u8))] [start : i64]) : Decoded
  (let
    [d : Decoded (Decoded 'L' 0 0 0 0 -1 0 0 -1 -1 0 0 0 0 0)]
    [i : i64 start]
    [r : i64 0]
    [x : i64 0]
    [b : i64 0]
    (while (let
      [c : i64 (byte-at code i)]
      ;; 64 and 65 are %fs and %gs.
      (any? [prefix (array (cast 0x64 : i64) 0x65 0x66 0xf0 0xf2 0xf3)]
        (= c prefix)))
      (match (byte-at code i)
        [0x66 (set! d.pp 1)]
        [0xf3 (set! d.pp 2)]
        [0xf2 (set! d.pp 3)]
        [_ unit])
      (+= i 1))
    (let
      [c : i64 (byte-at code i)]
      [p1 : i64 (byte-at code (+ i 1))]
      (cond
        [(= c 0xc5)
          (set! d.kind 'V')
          (set! d.map 1)
          (set! d.pp (bit-and p1 3))
          (set! d.length (bit p1 2))
          (set! d.vvvv (bit-xor (bit-and (shr p1 3) 15) 15))
          (set! r (inverted p1 7))
          (+= i 2)]
        [(or (= c 0xc4) (= c 0x62))
          (let
            [p2 : i64 (byte-at code (+ i 2))]
            (set! d.map (bit-and p1 7))
            (set! d.pp (bit-and p2 3))
            (set! d.w (bit p2 7))
            (set! d.vvvv (bit-xor (bit-and (shr p2 3) 15) 15))
            (set! r (inverted p1 7))
            (set! x (inverted p1 6))
            (set! b (inverted p1 5))
            (if (= c 0xc4)
              (begin
                (set! d.kind 'V')
                (set! d.length (bit p2 2))
                (+= i 3))
              (let
                [p3 : i64 (byte-at code (+ i 3))]
                (set! d.kind 'E')
                (set! d.length (bit-and (shr p3 5) 3))
                (set! d.mask (+ (bit-and p3 7) (* 8 (bit p3 7))))
                (+= i 4))))]
        [else
          (when
            (= (shr c 4) 4)
            (set! d.w (bit c 3))
            (set! r (bit c 2))
            (set! x (bit c 1))
            (set! b (bit c 0))
            (+= i 1))
          (when
            (= (byte-at code i) 0x0f)
            (+= i 1)
            (match (byte-at code i)
              [0x38
                (set! d.map 2)
                (+= i 1)]
              [0x3a
                (set! d.map 3)
                (+= i 1)]
              [_ (set! d.map 1)]))]))
    (set! d.opcode (byte-at code i))
    (+= i 1)
    (set! d.rm (+ (bit-and d.opcode 7) (* 8 b)))
    (when
      (if (= d.kind 'L')
        (modrm? d.map d.opcode)
        ;; vzeroupper.
        (not (and (= d.map 1) (= d.opcode 0x77))))
      (let
        [m : i64 (byte-at code i)]
        (set! d.mod (shr m 6))
        (set! d.reg (+ (bit-and (shr m 3) 7) (* 8 r)))
        (set! d.rm (+ (bit-and m 7) (* 8 b)))
        (+= i 1)
        (cond
          [(= d.mod 3) unit]
          [(= (bit-and m 7) 4)
            (let
              [sib : i64 (byte-at code i)]
              [index : i64 (+ (bit-and (shr sib 3) 7) (* 8 x))]
              (+= i 1)
              (when (!= index 4) (set! d.index index))
              (if (and (= d.mod 0) (= (bit-and sib 7) 5))
                (+= i 4)
                (set! d.base (+ (bit-and sib 7) (* 8 b)))))]
          [(and (= d.mod 0) (= (bit-and m 7) 5)) (+= i 4)]
          [else (set! d.base d.rm)])
        (match d.mod
          [1 (+= i 1)]
          [2 (+= i 4)]
          [_ unit])))
    (set! d.end (+ i (immediate-bytes (& d))))
    (set! d.last (byte-at code (- d.end 1)))
    d))

;; Vector and opmask opcodes. `kinds` and `pps` list the encodings and prefixes
;; that `opcodes`, a map digit and a byte each, have here. `roles` is what becomes
;; of the ModRM.reg, vvvv and ModRM.r/m operand: r read, w written, u both, of an
;; x vector, k opmask or g general register. `memory` is the size of an r/m in
;; memory: v the vector, h half and q a quarter of it, s a scalar by prefix (F3 4,
;; F2 8), p one by prefix (none 4, 66 8), w 4 or 8 by W, k an opmask, or a digit
;; (6 for 16, 3 for 32).
(defstruct Manual
  (kinds String)
  (pps String)
  (opcodes String)
  (roles String)
  (memory char))

(define manual : (Array Manual 93)
  (array
    (Manual
      "L"
      "01"
      " 114 115 154 157 158 159 15c 15d 15e 15f 1c6 1c2 "
      "ux--rx"
      'v')
    (Manual "L" "01" " 151 110 128 " "wx--rx" 'v')
    (Manual "L" "01" " 111 129 " "rx--wx" 'v')
    (Manual "L" "23" " 158 159 15c 15d 15e 15f 1c2 " "ux--rx" 's')
    (Manual "L" "23" " 151 " "wx--rx" 's')
    (Manual "L" "23" " 15a " "wx--rx" 's')
    (Manual "L" "23" " 12a " "wx--rg" 'w')
    (Manual "L" "23" " 12c " "wg--rx" 's')
    (Manual "L" "01" " 12e 12f " "rx--rx" 'p')
    (Manual "L" "23" " 110 " "wx--rx" 's')
    (Manual "L" "23" " 111 " "rx--wx" 's')
    (Manual "L" "12" " 16f " "wx--rx" 'v')
    (Manual "L" "12" " 17f " "rx--wx" 'v')
    (Manual "L" "1" " 16e " "wx--rg" 'w')
    (Manual "L" "1" " 17e " "rx--wg" 'w')
    (Manual "L" "2" " 17e " "wx--rx" '8')
    (Manual "L" "1" " 1d6 " "rx--wx" '8')
    (Manual "L" "01" " 150 " "wg--rx" 'v')
    (Manual "L" "1" " 1d7 1c5 " "wg--rx" 'v')
    (Manual
      "L"
      "1"
      " 160 161 162 163 164 165 166 167 168 16c 174 175 176 "
      "ux--rx"
      'v')
    (Manual
      "L"
      "1"
      " 1d1 1d2 1d3 1d4 1d5 1db 1df 1e1 1e2 1eb 1ef "
      "ux--rx"
      'v')
    (Manual
      "L"
      "1"
      " 1f1 1f2 1f3 1f4 1f8 1f9 1fa 1fb 1fc 1fd 1fe 200 "
      "ux--rx"
      'v')
    (Manual "L" "1" " 170 " "wx--rx" 'v')
    (Manual "L" "1" " 171 172 173 " "----ux" 'v')
    (Manual "L" "1" " 1c4 " "ux--rg" '2')
    (Manual "L" "1" " 217 " "rx--rx" 'v')
    (Manual "L" "1" " 220 230 " "wx--rx" 'h')
    (Manual "L" "1" " 221 231 " "wx--rx" 'q')
    (Manual "L" "1" " 314 " "rx--wg" '1')
    (Manual "L" "1" " 315 " "rx--wg" '2')
    (Manual "LVE" "1" " 316 " "rx--wg" 'w')
    (Manual "L" "1" " 320 " "ux--rg" '1')
    (Manual "L" "1" " 322 " "ux--rg" 'w')
    ;; VEX and EVEX.
    (Manual
      "VE"
      "01"
      " 114 115 154 157 158 159 15c 15d 15e 15f 1c6 "
      "wxrxrx"
      'v')
    (Manual "V" "01" " 1c2 " "wxrxrx" 'v')
    (Manual "E" "01" " 1c2 " "wkrxrx" 'v')
    (Manual "VE" "01" " 151 110 128 " "wx--rx" 'v')
    (Manual "VE" "01" " 111 " "rx--wx" 'v')
    (Manual "V" "23" " 111 " "rx--wx" 's')
    (Manual "VE" "23" " 158 " "wxrxrx" 's')
    (Manual "V" "23" " 159 15c 15d 15e 15f 1c2 " "wxrxrx" 's')
    ;; The bytes these keep come from vvvv, here always the result's register:
    ;; `mir-instr-reads` does not count them.
    (Manual "V" "23" " 110 151 15a " "wx--rx" 's')
    (Manual "V" "23" " 12a " "wx--rg" 'w')
    (Manual "V" "23" " 12c " "wg--rx" 's')
    (Manual "V" "01" " 12e " "rx--rx" 'p')
    (Manual "VE" "123" " 16f " "wx--rx" 'v')
    (Manual "VE" "123" " 17f " "rx--wx" 'v')
    (Manual "VE" "1" " 16e " "wx--rg" 'w')
    (Manual "VE" "1" " 17e " "rx--wg" 'w')
    (Manual "V" "2" " 17e " "wx--rx" '8')
    (Manual "E" "2" " 17e " "wx--rx" 'w')
    (Manual "V" "1" " 1d6 " "rx--wx" '8')
    (Manual "V" "1" " 1d7 " "wg--rx" 'v')
    (Manual "V" "1" " 164 165 166 174 175 176 229 237 " "wxrxrx" 'v')
    (Manual "E" "1" " 164 165 166 174 175 176 229 237 " "wkrxrx" 'v')
    (Manual
      "VE"
      "1"
      " 163 167 16d 1d4 1d5 1da 1db 1df 1ea 1eb 1ef 1f4 "
      "wxrxrx"
      'v')
    (Manual "VE" "1" " 1f8 1f9 1fa 1fb 1fc 1fd 1fe " "wxrxrx" 'v')
    ;; The count is in an xmm register or 16 bytes.
    (Manual "VE" "1" " 1d1 1d2 1d3 1e1 1e2 1f1 1f2 1f3 " "wxrxrx" '6')
    (Manual "VE" "1" " 170 21c " "wx--rx" 'v')
    (Manual "VE" "1" " 171 172 173 " "--wxrx" 'v')
    (Manual "V" "1" " 1f7 " "rx--rx" 'v')
    ;; Opmasks: kandX to kxorX, knotX, kmovX, kortestX, ktestX and kshiftX.
    (Manual "V" "01" " 141 142 145 146 147 " "wkrkrk" 'v')
    (Manual "V" "01" " 144 " "wk--rk" 'v')
    (Manual "V" "01" " 190 " "wk--rk" 'k')
    (Manual "V" "01" " 191 " "rk--wk" 'k')
    (Manual "V" "013" " 192 " "wk--rg" 'v')
    (Manual "V" "013" " 193 " "wg--rk" 'v')
    (Manual "V" "01" " 198 199 " "rk--rk" 'v')
    (Manual "V" "1" " 330 331 332 333 " "wk--rk" 'v')
    (Manual
      "VE"
      "1"
      " 200 22b 236 238 239 23a 23d 240 245 246 247 "
      "wxrxrx"
      'v')
    (Manual "E" "1" " 210 211 212 " "wxrxrx" 'v')
    (Manual "VE" "1" " 218 258 " "wx--rx" '4')
    (Manual "VE" "1" " 219 259 " "wx--rx" '8')
    (Manual "V" "1" " 21a 25a " "wx--rx" '6')
    (Manual "VE" "1" " 278 " "wx--rx" '1')
    (Manual "VE" "1" " 279 " "wx--rx" '2')
    (Manual "E" "1" " 27a 27b 27c " "wx--rg" 'v')
    ;; Loads and stores under a vector mask, in vvvv.
    (Manual "V" "1" " 22c 22d 28c " "wxrxrx" 'v')
    (Manual "V" "1" " 22e 22f 28e " "rxrxwx" 'v')
    (Manual "VE" "1" " 221 231 " "wx--rx" 'q')
    (Manual "VE" "1" " 220 223 233 " "wx--rx" 'h')
    (Manual "E" "2" " 235 " "rx--wx" 'h')
    ;; A gather merges into its result and clears its mask.
    (Manual "V" "1" " 291 293 " "uxuxrx" 'w')
    (Manual "E" "1" " 291 293 " "ux--rx" 'w')
    (Manual "VE" "1" " 299 2a9 2b9 " "uxrxrx" 'w')
    (Manual "VE" "1" " 300 " "wx--rx" 'v')
    (Manual "V" "1" " 302 346 34b 34c " "wxrxrx" 'v')
    (Manual "E" "1" " 303 " "wxrxrx" 'v')
    (Manual "VE" "1" " 319 339 " "rx--wx" '6')
    (Manual "E" "1" " 31b 33b " "rx--wx" '3')
    (Manual "E" "1" " 33a " "wxrxrx" '3')
    (Manual "E" "1" " 31e 31f 33e 33f " "wkrxrx" 'v')
    (Manual "E" "1" " 325 " "uxrxrx" 'v')))

;; What an instruction does, as the module under test says it, with `access` 1
;; for a load, 2 for a store and 3 for both.
(defstruct Facts
  (reads i64)
  (writes i64)
  (flag-reads i64)
  (flag-sets i64)
  (flag-spoils i64)
  (access i64)
  (bytes i64))

(define (hex-char [n : i64]) : String
  (string.substring "0123456789abcdef" n 1))

(define (manual-row [d : (& Decoded)]) : i64
  (let
    [name : String
      (str_cat.str-cat
        " "
        (hex-char d.map)
        (hex-char (shr d.opcode 4))
        (hex-char (bit-and d.opcode 15))
        " ")]
    (for [i (iterator.range 0 (length manual))]
      (let
        [row (& (array-ref manual i))]
        (when
          (and
            (string.contains (& row.opcodes) (& name))
            (and
              (string.contains (& row.pps) (& (hex-char d.pp)))
              (any? [k (iterator.range 0 (string.string-length (& row.kinds)))]
                (= (string.string-ref (& row.kinds) k) d.kind))))
          (return i))))
    -1))

(define (general [reg : i64]) : i64
  (if (< reg 0)
    0
    (shl 1 reg)))

;; The register an operand with role `roles[at]` names, if the role has one of
;; the letters of `want`.
(define (role-reg [roles : (& str)] [at : i64] [want : (& str)] [reg : i64]) : i64
  (if (string.contains want (& (string.substring roles at 1)))
    (shl
      1
      (match (string.string-ref roles (+ at 1))
        ['x' (+ reg 16)]
        ['k' (+ (bit-and reg 7) 32)]
        [_ reg]))
    0))

(define (scalar-bytes [pp : i64]) : i64
  (if (= pp 2)
    4
    8))

(define (memory-bytes [d : (& Decoded)] [rule : char]) : i64
  (let
    [vector : i64 (shl 16 d.length)]
    (match rule
      ['v' vector]
      ['h' (/ vector 2)]
      ['q' (/ vector 4)]
      ['s' (scalar-bytes d.pp)]
      ['p' (+ 4 (* 4 d.pp))]
      ['w' (+ 4 (* 4 d.w))]
      ;; kmovw and kmovq have no prefix, kmovb and kmovd 66.
      ['k'
        (match (+ (* 2 d.w) d.pp)
          [0 2]
          [1 1]
          [2 8]
          [_ 4])]
      ['6' 16]
      ['3' 32]
      [_ (- (cast rule : i64) 48)])))

(define all-flags : i64
  0x8d5)

(define (vector-facts [d : (& Decoded)] [row : (& Manual)]) : Facts
  (let
    [roles (& row.roles)]
    [mem? : bool (!= d.mod 3)]
    [k : i64 (bit-and d.mask 7)]
    [name : i64 (+ (* 256 d.map) d.opcode)]
    [gather? : bool (or (= name 0x291) (= name 0x293))]
    [f : Facts (Facts 0 0 0 0 0 0 0)]
    [regs : (Array i64 3) (array d.reg d.vvvv d.rm)]
    (for [i (iterator.range 0 3)]
      (unless
        (and mem? (= i 2))
        (set!
          f.reads
          (bit-or f.reads (role-reg roles (* 2 i) "ru" (array-ref regs i))))
        (set!
          f.writes
          (bit-or f.writes (role-reg roles (* 2 i) "wu" (array-ref regs i))))))
    ;; Bits 7 to 4 of the immediate name a fourth register.
    (when
      (and (= d.kind 'V') (or (= name 0x34b) (= name 0x34c)))
      (set! f.reads (bit-or f.reads (shl 1 (+ 16 (shr d.last 4))))))
    (when
      (> k 0)
      (set! f.reads (bit-or f.reads (shl 1 (+ 32 k))))
      ;; Merging keeps elements of a vector result; an opmask's are cleared.
      (when
        (< d.mask 8)
        (set! f.reads (bit-or f.reads (bit-and f.writes 0xffff0000))))
      (when gather? (set! f.writes (bit-or f.writes (shl 1 (+ 32 k))))))
    (when
      mem?
      (set!
        f.reads
        (bit-or
          f.reads
          (bit-or
            (general d.base)
            (if gather?
              (shl 1 (+ 16 d.index))
              (general d.index)))))
      (set!
        f.access
        (if (= (string.string-ref roles 4) 'w')
          2
          1))
      (set! f.bytes (memory-bytes d row.memory)))
    ;; maskmovdqu stores at (%rdi).
    (when
      (= name 0x1f7)
      (set! f.reads (bit-or f.reads 0x80))
      (set! f.access 2)
      (set! f.bytes 16))
    (when
      (or
        (= name 0x12e)
        (or
          (= name 0x12f)
          (or
            (= name 0x217)
            (and (= d.kind 'V') (or (= name 0x198) (= name 0x199))))))
      (set! f.flag-sets all-flags))
    f))

;; CF 1, PF 4, AF 10, ZF 40, SF 80 and OF 800, as in RFLAGS.
(define (flags! [f : (&mut Facts)] [reads : i64] [sets : i64] [spoils : i64]) : unit
  (set! f.flag-reads reads)
  (set! f.flag-sets sets)
  (set! f.flag-spoils spoils))

;; ALU operation `n` of the opcodes below 0x40 and the 0x80 group: add, or, adc,
;; sbb, and, sub, xor, cmp.
(define (alu-flags! [f : (&mut Facts)] [n : i64]) : unit
  (cond
    [(or (= n 2) (= n 3)) (flags! f 0x1 all-flags 0)]
    [(or (= n 1) (or (= n 4) (= n 6))) (flags! f 0 0x8c5 0x10)]
    [else (flags! f 0 all-flags 0)]))

;; Jcc, SETcc and CMOVcc by the low four bits of the opcode.
(define (condition-reads [cc : i64]) : i64
  (array-ref
    (array (cast 0x800 : i64) 0x1 0x40 0x41 0x80 0x4 0x880 0x8c0)
    (/ cc 2)))

;; Shift `n` of the 0xc0 group, 4 shl, 5 shr, 7 sar and 1 ror, of `size` bytes by
;; the immediate `count`, or by %cl if that is -1.
(define (shift-manual! [f : (&mut Facts)] [n : i64] [size : i64] [count : i64]) : unit
  (let
    [masked : i64
      (if (= size 8)
        (% count 64)
        (% count 32))]
    (cond
      ;; Unchanged if %cl is 0, else changed.
      [(and (< count 0) (= n 1)) (flags! f 0x801 0 0x801)]
      [(< count 0) (flags! f all-flags 0 all-flags)]
      [(= masked 0) unit]
      [(= n 1)
        (if (= masked 1)
          (flags! f 0 0x801 0)
          (flags! f 0 0x001 0x800))]
      [(= masked 1) (flags! f 0 0x8c5 0x010)]
      [(and (!= n 7) (>= masked (* 8 size))) (flags! f 0 0x0c4 0x811)]
      [else (flags! f 0 0x0c5 0x810)])))

;; The r/m operand: read (1), written (2) or both (3), of `size` bytes.
(define (use-rm! [f : (&mut Facts)] [d : (& Decoded)] [how : i64] [size : i64]) : unit
  (if (= d.mod 3)
    (use-reg! f d.rm how)
    (begin
      (set! f.access how)
      (set! f.bytes size))))

(define (use-reg! [f : (&mut Facts)] [reg : i64] [how : i64]) : unit
  (when (!= (bit-and how 1) 0) (set! f.reads (bit-or f.reads (shl 1 reg))))
  (when (!= (bit-and how 2) 0) (set! f.writes (bit-or f.writes (shl 1 reg)))))

;; The general instructions; `f.access` is -1 for an opcode not listed.
(define (general-facts [d : (& Decoded)]) : Facts
  (let
    [f : Facts (Facts 0 0 0 0 0 0 0)]
    [o : i64 d.opcode]
    [digit : i64 (bit-and d.reg 7)]
    [wide : i64 (cond [(= d.w 1) 8] [(= d.pp 1) 2] [else 4])]
    [size : i64
      (if (= (bit-and o 1) 0)
        1
        wide)]
    (when
      (and (>= d.mod 0) (!= d.mod 3))
      (set! f.reads (bit-or (general d.base) (general d.index))))
    (cond
      [(and (= d.map 0) (< o 0x40))
        (let
          [n : i64 (shr o 3)]
          [how : i64
            (if (= n 7)
              1
              3)]
          (cond
            [(< (bit-and o 7) 2)
              (use-reg! (&mut f) d.reg 1)
              (use-rm! (&mut f) d how size)]
            [(< (bit-and o 7) 4)
              (use-rm! (&mut f) d 1 size)
              (use-reg! (&mut f) d.reg how)]
            [else (use-reg! (&mut f) 0 how)])
          (alu-flags! (&mut f) n))]
      [(= d.map 0)
        (match o
          ;; push, pop.
          [(or 0x50 0x51 0x52 0x53 0x54 0x55 0x56 0x57)
            (set! f (Facts (bit-or 0x10 (shl 1 d.rm)) 0x10 0 0 0 2 8))]
          [(or 0x58 0x59 0x5a 0x5b 0x5c 0x5d 0x5e 0x5f)
            (set! f (Facts 0x10 (bit-or 0x10 (shl 1 d.rm)) 0 0 0 1 8))]
          ;; movslq.
          [0x63
            (use-rm! (&mut f) d 1 4)
            (use-reg! (&mut f) d.reg 2)]
          [(or 0x69 0x6b)
            (use-rm! (&mut f) d 1 wide)
            (use-reg! (&mut f) d.reg 2)
            (flags! (&mut f) 0 0x801 0x0d4)]
          [(or 0x80 0x81 0x83)
            (use-rm!
              (&mut f)
              d
              (if (= digit 7)
                1
                3)
              size)
            (alu-flags! (&mut f) digit)]
          [(or 0x84 0x85)
            (use-reg! (&mut f) d.reg 1)
            (use-rm! (&mut f) d 1 size)
            (flags! (&mut f) 0 0x8c5 0x10)]
          [0x87
            (use-reg! (&mut f) d.reg 3)
            (use-rm! (&mut f) d 3 size)]
          [(or 0x88 0x89)
            (use-reg! (&mut f) d.reg 1)
            (use-rm! (&mut f) d 2 size)]
          [(or 0x8a 0x8b)
            (use-rm! (&mut f) d 1 size)
            (use-reg! (&mut f) d.reg 2)]
          [0x8d (use-reg! (&mut f) d.reg 2)]
          ;; cltd, cqto.
          [0x99 (set! f (Facts 0x1 0x4 0 0 0 0 0))]
          [(or 0xa8 0xa9)
            (use-reg! (&mut f) 0 1)
            (flags! (&mut f) 0 0x8c5 0x10)]
          ;; rep movs, rep stos.
          [(or 0xa4 0xa5) (set! f (Facts 0xc2 0xc2 0 0 0 3 -1))]
          [(or 0xaa 0xab) (set! f (Facts 0x83 0x82 0 0 0 2 -1))]
          ;; cld, std: the masks leave out the direction flag, which is clear again
          ;; after each MIR instruction.
          [(or 0xfc 0xfd) unit]
          [(or 0xb8 0xb9 0xba 0xbb 0xbc 0xbd 0xbe 0xbf)
            (use-reg! (&mut f) d.rm 2)]
          [(or 0xc0 0xc1)
            (use-rm! (&mut f) d 3 size)
            (shift-manual! (&mut f) digit size d.last)]
          [(or 0xd0 0xd1)
            (use-rm! (&mut f) d 3 size)
            (shift-manual! (&mut f) digit size 1)]
          [(or 0xd2 0xd3)
            (use-rm! (&mut f) d 3 size)
            (use-reg! (&mut f) 1 1)
            (shift-manual! (&mut f) digit size -1)]
          [0xc3 (set! f (Facts 0x10 0x10 0 0 0 1 8))]
          ;; A call stores its return address; %rsp is as before after it, and a
          ;; callee may leave any flags.
          [0xe8 (set! f (Facts 0x10 0 0 0 all-flags 2 8))]
          [(or 0xe9 0xeb) unit]
          [(or 0x70 0x71 0x72 0x73 0x74 0x75 0x76 0x77 0x78 0x79 0x7a 0x7b 0x7c
               0x7d 0x7e 0x7f)
            (set! f.flag-reads (condition-reads (bit-and o 15)))]
          [(or 0xc6 0xc7) (use-rm! (&mut f) d 2 size)]
          ;; leave: %rbp to %rsp, then pop %rbp.
          [0xc9 (set! f (Facts 0x20 0x30 0 0 0 1 8))]
          [(or 0xf6 0xf7)
            (match digit
              [0
                (use-rm! (&mut f) d 1 size)
                (flags! (&mut f) 0 0x8c5 0x10)]
              [2 (use-rm! (&mut f) d 3 size)]
              [3
                (use-rm! (&mut f) d 3 size)
                (flags! (&mut f) 0 all-flags 0)]
              ;; mul and imul take %rax, div and idiv %rdx too; both write both.
              [_
                (use-rm! (&mut f) d 1 size)
                (use-reg! (&mut f) 0 3)
                (use-reg!
                  (&mut f)
                  2
                  (if (< digit 6)
                    2
                    3))
                (if (< digit 6)
                  (flags! (&mut f) 0 0x801 0x0d4)
                  (flags! (&mut f) 0 0 all-flags))])]
          [(or 0xfe 0xff)
            (match digit
              ;; inc and dec leave CF alone.
              [(or 0 1)
                (use-rm! (&mut f) d 3 size)
                (flags! (&mut f) 0 0x8d4 0)]
              ;; An indirect call: a callee may leave any flags.
              [2
                (use-rm! (&mut f) d 1 8)
                (set! f.reads (bit-or f.reads 0x10))
                (when (= d.mod 3) (set! f.access 2) (set! f.bytes 8))
                (flags! (&mut f) 0 0 all-flags)]
              [4 (use-rm! (&mut f) d 1 8)]
              [_ (set! f.access -1)])]
          [_ (set! f.access -1)])]
      [(!= d.map 1) (set! f.access -1)]
      [(= (shr o 4) 4)
        (use-rm! (&mut f) d 1 wide)
        (use-reg! (&mut f) d.reg 3)
        (set! f.flag-reads (condition-reads (bit-and o 15)))]
      [(= (shr o 4) 8) (set! f.flag-reads (condition-reads (bit-and o 15)))]
      [(= (shr o 4) 9)
        (use-rm! (&mut f) d 2 1)
        (set! f.flag-reads (condition-reads (bit-and o 15)))]
      [else
        (match o
          ;; xgetbv, the one instruction here with this opcode.
          [0x01 (set! f (Facts 0x2 0x5 0 0 0 0 0))]
          ;; syscall: Linux takes the number in %rax and arguments in %rdi, %rsi,
          ;; %rdx, %r10, %r8 and %r9; %rcx and %r11 hold %rip and RFLAGS.
          [0x05 (set! f (Facts 0x7c5 0x803 0 0 all-flags 0 0))]
          [0x0b unit]
          [0xa2 (set! f (Facts 0x3 0xf 0 0 0 0 0))]
          ;; bt; bt and bts by an immediate: CF is the bit, ZF stays.
          [0xa3
            (use-reg! (&mut f) d.reg 1)
            (use-rm! (&mut f) d 1 wide)
            (flags! (&mut f) 0 0x1 0x894)]
          [0xba
            (use-rm!
              (&mut f)
              d
              (if (= digit 4)
                1
                3)
              wide)
            (flags! (&mut f) 0 0x1 0x894)]
          [0xaf
            (use-rm! (&mut f) d 1 wide)
            (use-reg! (&mut f) d.reg 3)
            (flags! (&mut f) 0 0x801 0x0d4)]
          ;; cmpxchg.
          [0xb1
            (use-reg! (&mut f) 0 3)
            (use-reg! (&mut f) d.reg 1)
            (use-rm! (&mut f) d 3 wide)
            (flags! (&mut f) 0 all-flags 0)]
          [(or 0xb6 0xbe)
            (use-rm! (&mut f) d 1 1)
            (use-reg! (&mut f) d.reg 2)]
          [(or 0xb7 0xbf)
            (use-rm! (&mut f) d 1 2)
            (use-reg! (&mut f) d.reg 2)]
          ;; bsf, bsr: ZF tells a source of 0.
          [(or 0xbc 0xbd)
            (use-rm! (&mut f) d 1 wide)
            (use-reg! (&mut f) d.reg 2)
            (flags! (&mut f) 0 0x40 0x895)]
          ;; xadd.
          [0xc1
            (use-reg! (&mut f) d.reg 3)
            (use-rm! (&mut f) d 3 wide)
            (flags! (&mut f) 0 all-flags 0)]
          [_ (set! f.access -1)])])
    f))

(define (decoded-facts [d : (& Decoded)]) : Facts
  (let
    [row : i64 (manual-row d)]
    (cond
      [(>= row 0) (vector-facts d (& (array-ref manual row)))]
      [(= d.kind 'L') (general-facts d)]
      ;; vzeroupper only clears what no mask counts, the upper halves.
      [(and (= d.map 1) (= d.opcode 0x77)) (Facts 0 0 0 0 0 0 0)]
      [else (Facts 0 0 0 0 0 -1 0)])))

;; `f`, and after it `next`: a register or flag that `f` has given a value is no
;; input any more, and two memory operands have no one size.
(define (then! [f : (&mut Facts)] [next : (& Facts)]) : unit
  (let
    [changed : i64 (bit-or f.flag-sets f.flag-spoils)]
    [kept : i64 (bit-not (bit-or next.flag-sets next.flag-spoils))]
    (set! f.reads (bit-or f.reads (bit-and next.reads (bit-not f.writes))))
    (set! f.writes (bit-or f.writes next.writes))
    (set!
      f.flag-reads
      (bit-or f.flag-reads (bit-and next.flag-reads (bit-not changed))))
    (set! f.flag-sets (bit-or (bit-and f.flag-sets kept) next.flag-sets))
    (set! f.flag-spoils (bit-or (bit-and f.flag-spoils kept) next.flag-spoils))
    (cond
      [(= next.access 0) unit]
      [(= f.access 0)
        (set! f.access next.access)
        (set! f.bytes next.bytes)]
      ;; Not bits: -1 is an unknown opcode.
      [(or (< f.access 0) (< next.access 0)) (set! f.access -1)]
      [else
        (set! f.access (bit-or f.access next.access))
        (set! f.bytes -1)])))

;; What the instructions in the first `size` bytes of `code` do, one after the
;; other. `loader-words` are the offsets of fields that name a word only the
;; loader writes: reading it does not count.
(define (sequence-facts
  [code : (& (Slice u8))]
  [size : i64]
  [loader-words : (& ints.Vec)]) : Facts
  (let
    [f : Facts (Facts 0 0 0 0 0 0 0)]
    [at : i64 0]
    (while (< at size)
      (let
        [d : Decoded (decode code at)]
        [next : Facts (decoded-facts (& d))]
        (when
          (any? [i (iterator.range 0 loader-words.len)]
            (let
              [field : i64 (array-ref loader-words.slots i)]
              (and (>= field at) (< field d.end))))
          (set! next.access 0)
          (set! next.bytes 0))
        (then! (&mut f) (& next))
        (set! at d.end)))
    ;; The last one ends where the code does, or its length is wrong here.
    (when (!= at size) (set! f.access -1))
    f))

(define (manual-facts [code : (& (Slice u8))] [size : i64]) : Facts
  (sequence-facts code size (& (ints.new))))

(define (show-facts [f : (& Facts)]) : String
  (str_cat.str-cat
    " reads "
    (string.int->string f.reads)
    " writes "
    (string.int->string f.writes)
    " flags "
    (string.int->string f.flag-reads)
    "/"
    (string.int->string f.flag-sets)
    "/"
    (string.int->string f.flag-spoils)
    " memory "
    (string.int->string f.access)
    ":"
    (string.int->string f.bytes)))

;; "", or how what the table says differs from the manual.
(define (difference [name : String] [table : (& Facts)] [right : (& Facts)]) : String
  (let
    [said : String (show-facts table)]
    [wanted : String (show-facts right)]
    (if (string.eq (& said) (& wanted))
      ""
      (str_cat.str-cat name ":" said "\n  not" wanted "\n"))))

(define (table-facts [ins : (& mo.MirInstr)]) : Facts
  (let
    [flags : fx.MirFlags (fx.mir-instr-flags ins)]
    (Facts
      (fx.mir-instr-reads ins)
      (fx.mir-instr-writes ins)
      flags.reads
      flags.sets
      flags.spoils
      (fx.mir-instr-mem-access ins)
      (fx.mir-instr-mem-bytes ins))))

(define (mk
  [op : i64]
  [w : i64]
  [cc : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]
  [scale : i64]
  [flags : i64]
  [imm : i64]) : mo.MirInstr
  (mo.MirInstr
    (cast op : u8)
    (cast w : u8)
    (cast cc : u8)
    (cast d : u8)
    (cast s1 : u8)
    (cast s2 : u8)
    (cast scale : u8)
    (cast flags : u8)
    imm))

;; How the table is wrong about `ins`, if the encoder takes that; `seen` counts.
(define (check-instr [ins : (& mo.MirInstr)] [seen : (&mut i64)]) : String
  (let
    [code (mo.mir-code-new)]
    (mo.mir-encode-instr! (&mut code) ins)
    (unless code.valid (return ""))
    (set! (deref seen) (+ (deref seen) 1))
    (let
      [right : Facts (manual-facts (& code.bytes) code.len)]
      ;; A zero idiom: the source does not matter.
      (when
        (or
          (= (cast ins.op : i64) mo.mir-op-mov-ri)
          (= (cast ins.op : i64) mo.mir-op-xorps-zero))
        (set! right.reads 0))
      (difference
        (mir_print.format-non-layout-instr ins "sym" 0)
        (& (table-facts ins))
        (& right)))))

;; The operations or conditions (`cc`) of opcode `op`, or some more.
(define (sub-ops [op : i64]) : i64
  (cond
    [(= op mo.mir-op-fp) mo.mir-fp-count]
    [(any? [four
        (array
          mo.mir-op-shift-imm
          mo.mir-op-shift-cl
          mo.mir-op-muldiv
          mo.mir-op-atomic)]
        (= op four))
      4]
    [(or (= op mo.mir-op-setcc) (= op mo.mir-op-cmovcc)) 16]
    [else 9]))

(test
  x64-mir-effects-scalar-forms-match-manual
  ;; Every opcode, sub-op, width and `flags` the encoder takes, with registers,
  ;; memory, a global's cell and shift counts of 0, 1 and more than the width.
  (let
    [regs : (Array (Array i64 3) 8)
      (array
        (array 1 2 3)
        (array 8 9 10)
        (array 0 12 13)
        (array 13 5 255)
        (array 6 mo.mir-rip-reg 255)
        (array 255 mo.mir-rip-reg 7)
        (array 255 4 11)
        (array 7 7 7))]
    [missing : String ""]
    [report : String ""]
    (for [op (iterator.range 0 mo.mir-op-count)]
      (let
        [seen : i64 0]
        (for [cc (iterator.range 0 (sub-ops op))]
          (unless
            (and
              (= op mo.mir-op-fp)
              (or (= cc mo.mir-fp-vec) (= cc mo.mir-fp-vec-mem)))
            (for [w (array (cast 1 : i64) 2 4 8)]
              (for [flags (iterator.range 0 (+ mo.mir-vex-flag 8))]
                (for [r regs]
                  (for [imm
                    (array (cast 0 : i64) 1 7 9 31 32 64 -16 0x800000010)]
                    (when
                      (< (string.string-length (& report)) 2000)
                      (set!
                        report
                        (str_cat.str-cat
                          report
                          (check-instr
                            (&
                              (mk
                                op
                                w
                                cc
                                (array-ref r 0)
                                (array-ref r 1)
                                (array-ref r 2)
                                0
                                flags
                                imm))
                            (&mut seen)))))))))))
        (when
          (= seen 0)
          (set! missing (str_cat.str-cat missing (string.int->string op) " ")))))
    (test.assert-string-eq report "" "facts")
    ;; Labels, direct branches and calls, which the layout encodes: see below.
    (test.assert-string-eq
      missing
      "23 24 36 37 44 45 49 50 55 "
      "opcodes without an encoding of their own")))

;; What the code of the first section of `image` does.
(define (image-facts [image : (&mut asm.Image)]) : Facts
  (let
    [table (& image.table)]
    [section (&mut (array-ref image.items.slots 0))]
    [words : ints.Vec (ints.new)]
    (match (asm.relax! section 0 table)
      [(Ok _) unit]
      [(Err reason) (test.assert-string-eq reason "" "layout")])
    (let
      [code (asm.materialize! section 0 table)]
      [bytes : (Array u8 64) (make-array u8 64)]
      (for [i (iterator.range 0 code.len)]
        (set! (array-ref bytes i) (array-ref code.slots i)))
      (for [i (iterator.range 0 section.fixups.len)]
        (let
          [field (& (array-ref section.fixups.slots i))]
          [modifier (& field.expression.modifier)]
          (when
            (or (string.eq modifier "GOTPCREL") (string.eq modifier "GOTTPOFF"))
            (ints.push-ref!
              (&mut words)
              (+
                (array-ref section.runs.slots field.fragment).address
                field.delta)))))
      (sequence-facts (& bytes) code.len (& words)))))

;; What the object writer emits for `ins`, whose block, helper, symbol or local
;; label is number 0. A `near?` one is defined just before, so that a branch to it
;; is short.
(define (direct-facts [ins : (& mo.MirInstr)] [coff? : bool] [near? : bool]) : Facts
  (let
    [image : asm.Image
      (if coff?
        (asm.new-coff-image)
        (asm.new-image))]
    [label : i64
      (if (= (cast ins.op : i64) mo.mir-op-jcc-local)
        (sym.intern! (&mut image.table) (& (mo.mir-local-name 0)))
        (sym.named! (&mut image.table) "sym"))]
    [names : strings.Vec (strings.new)]
    [ids (__tl_make-array i64 1)]
    (strings.push-ref! (&mut names) "sym")
    (set! (array-ref ids 0) label)
    (when
      near?
      (match (asm.define-label-id! (&mut image) label)
        [(Ok _) unit]
        [(Err reason) (test.assert-string-eq reason "" "label")]))
    (match (mo.mir-emit-instr! (&mut image) ins (& ids) (& ids) (& names))
      [(Ok _) unit]
      [(Err reason) (test.assert-string-eq reason "" "emit")])
    (image-facts (&mut image))))

;; What the text printed for `ins` assembles to.
(define (text-facts [ins : (& mo.MirInstr)] [coff? : bool]) : Facts
  (let
    [text : String
      (str_cat.str-cat
        "    .extern sym\nprobe:\n    "
        (mir_print.format-non-layout-instr ins "sym" 0)
        "\n")]
    [source : reader.Reader
      (if coff?
        (reader.new-windows-reader)
        (reader.new-reader))]
    (match (reader.parse-final! (&mut source) (& text))
      [(Ok _) unit]
      [(Err reason) (test.assert-string-eq reason "" "assemble")])
    (image-facts (&mut source.image))))

(define (assert-facts [ins : (& mo.MirInstr)] [right : Facts] [what : String]) : unit
  (test.assert-string-eq
    (show-facts (& (table-facts ins)))
    (show-facts (& right))
    what))

(test
  x64-mir-effects-layout-forms-match-manual
  ;; Labels, and branches and calls, short and long.
  (for [op
    (array
      mo.mir-op-jmp
      mo.mir-op-jcc
      mo.mir-op-call-sym
      mo.mir-op-jmp-sym
      mo.mir-op-label
      mo.mir-op-blk-label
      mo.mir-op-jcc-local
      mo.mir-op-local
      mo.mir-op-call-helper)]
    (for [cc (iterator.range 0 17)]
      (for [coff? (array false true)]
        (for [near? (array false true)]
          (when
            (and
              (or (< cc 16) (= op mo.mir-op-jcc-local))
              (not (and near? (= op mo.mir-op-label))))
            (let
              [ins : mo.MirInstr (mk op 8 cc 1 2 3 0 0 0)]
              (assert-facts
                (& ins)
                (direct-facts (& ins) coff? near?)
                (str_cat.str-cat
                  (string.int->string op)
                  "/"
                  (string.int->string cc))))))))))

(test
  x64-mir-effects-arena-sequences-match-manual
  ;; The load and store of the current arena take several instructions, others on
  ;; Windows (`flags` 1) and in a shared object (4); 2 names another null arena.
  ;; The store's register is an argument's: not %r11, nor %rax, which it borrows.
  (for [flags (iterator.range 0 8)]
    (let
      [windows? : bool (!= (bit-and flags 1) 0)]
      [shared? : bool (!= (bit-and flags 4) 0)]
      (unless
        (and windows? shared?)
        (for [reg (array (cast 1 : i64) 2 6 7 8 9)]
          (for [cc (array (cast 3 : i64) 4)]
            (let
              [ins : mo.MirInstr (mk mo.mir-op-sys 8 cc 0 reg 0 0 flags 0)]
              [name : String
                (str_cat.str-cat
                  (if (= cc 3)
                    "arena load, flags "
                    "arena store, flags ")
                  (string.int->string flags))]
              (assert-facts
                (& ins)
                (text-facts (& ins) windows?)
                (str_cat.str-cat (string.copy (& name)) ", text"))
              (assert-facts (& ins) (direct-facts (& ins) windows? false) name))))))))

;; The table says that the store of a thread-local writes its `dst` in an
;; executable too, where the bytes don't name it.
(define (facts-and-scratch [ins : (& mo.MirInstr)] [facts : Facts]) : Facts
  (when
    (and
      (= (cast ins.op : i64) mo.mir-op-sys)
      (and (= (cast ins.cc : i64) 6) (= (cast ins.flags : i64) 0)))
    (let
      [scratch : i64 (shl 1 (cast ins.dst : i64))]
      (test.assert-i64-eq (bit-and facts.writes scratch) 0 "the bytes write it")
      (set! facts.writes (bit-or facts.writes scratch))))
  facts)

(test
  x64-mir-effects-symbol-accesses-match-manual
  ;; A shared object (`flags` 4) finds an import and a thread-local by a word of
  ;; the loader's: one MIR instruction can be two.
  (for [shared (array (cast 0 : i64) 4)]
    (for [reg (array (cast 1 : i64) 3 7 12 13)]
      (for [ins
        (array
          (mk mo.mir-op-lea-sym 8 0 reg 0 0 0 shared 0)
          (mk mo.mir-op-load-sym 8 0 reg 0 0 0 shared 0)
          (mk mo.mir-op-lea-idx 8 0 reg mo.mir-rip-reg mo.mir-no-reg 0 shared 0)
          (mk mo.mir-op-load 8 0 reg mo.mir-rip-reg mo.mir-no-reg 0 shared 0)
          (mk mo.mir-op-sys 8 5 reg mo.mir-rip-reg 0 0 shared 0)
          (mk mo.mir-op-sys 8 6 2 mo.mir-rip-reg reg 0 shared 0)
          (mk mo.mir-op-sys 8 7 reg mo.mir-rip-reg 0 0 shared 0))]
        (let
          [text : String (mir_print.format-non-layout-instr (& ins) "sym" 0)]
          ;; `sym` is the first symbol: index 0 in `imm`, or plus one above a
          ;; displacement.
          (when
            (= (cast ins.src1 : i64) mo.mir-rip-reg)
            (set! ins.imm (shl 1 32)))
          (assert-facts
            (& ins)
            (facts-and-scratch (& ins) (text-facts (& ins) false))
            (str_cat.str-cat (string.copy (& text)) ", text"))
          (assert-facts
            (& ins)
            (facts-and-scratch (& ins) (direct-facts (& ins) false false))
            text))))))

(test
  x64-mir-effects-string-copies-match-manual
  ;; The copy from the last byte is three instructions in one.
  (for [form
    (array
      (array mo.mir-rep-stos 1)
      (array mo.mir-rep-stos 8)
      (array mo.mir-rep-movs 1)
      (array mo.mir-rep-movs 8)
      (array mo.mir-rep-movs-down 1))]
    (let
      [ins : mo.MirInstr
        (mk
          mo.mir-op-rep-stosq
          (array-ref form 1)
          (array-ref form 0)
          0
          0
          0
          0
          0
          0)]
      [text : String (mir_print.format-non-layout-instr (& ins) "sym" 0)]
      (for [coff? (array false true)]
        (assert-facts (& ins) (text-facts (& ins) coff?) (string.copy (& text)))
        (assert-facts
          (& ins)
          (direct-facts (& ins) coff? false)
          (string.copy (& text)))))))

(test
  x64-mir-effects-thread-block-load-matches-manual
  (for [offset (array mo.mir-no-reg 0 1 5 12 13 15)]
    (for [dst (array (cast 1 : i64) 8)]
      (let
        [ins : mo.MirInstr
          (mk
            mo.mir-op-sys
            8
            mo.mir-sys-load-gs
            dst
            offset
            mo.mir-no-reg
            0
            1
            0x28)]
        [text : String (mir_print.format-non-layout-instr (& ins) "sym" 0)]
        (assert-facts (& ins) (text-facts (& ins) true) (string.copy (& text)))
        (assert-facts (& ins) (direct-facts (& ins) true false) text)))))

(test
  x64-mir-effects-flags-a-branch-can-reuse
  ;; What may stand between a compare and the branch on it, and what may not.
  (for [ins
    (array
      (mk mo.mir-op-setcc 1 4 3 0 0 0 0 0)
      (mk mo.mir-op-mov-zx 1 0 3 3 0 0 0 0)
      (mk mo.mir-op-mov-sx 4 0 3 3 0 0 0 0)
      (mk mo.mir-op-mov-rr 8 0 3 1 0 0 0 0)
      (mk mo.mir-op-mov-ri 8 0 3 0 0 0 0 7)
      (mk mo.mir-op-mov-ri 8 0 3 0 0 0 1 0)
      (mk mo.mir-op-load 8 0 3 4 255 0 0 8)
      (mk mo.mir-op-store-r 8 0 255 4 3 0 0 8)
      (mk mo.mir-op-lea-idx 8 0 3 1 2 0 0 8)
      (mk mo.mir-op-lea-sym 8 0 3 0 0 0 0 0)
      (mk mo.mir-op-cmovcc 8 4 3 1 0 0 0 0)
      (mk mo.mir-op-not 8 0 3 0 0 0 0 0))]
    (let
      [flags : fx.MirFlags (fx.mir-instr-flags (& ins))]
      (test.assert-i64-eq
        (bit-or flags.sets flags.spoils)
        0
        (mir_print.format-non-layout-instr (& ins) "sym" 0))))
  ;; `mov $0` is an `xor`.
  (test.assert-i64-eq
    (fx.mir-instr-flags (& (mk mo.mir-op-mov-ri 8 0 3 0 0 0 0 0))).sets
    0x8c5
    "xor")
  (for [ins
    (array
      (mk mo.mir-op-setcc 1 4 3 0 0 0 0 0)
      (mk mo.mir-op-cmovcc 8 4 3 1 0 0 0 0)
      (mk mo.mir-op-jcc 0 4 0 0 0 0 0 1))]
    (test.assert-i64-eq (fx.mir-instr-flags (& ins)).reads 0x40 "reads ZF"))
  (for [cc (array mo.mir-alu-adc mo.mir-alu-sbb)]
    (for [op
      (array
        mo.mir-op-alu-rr
        mo.mir-op-alu-ri
        mo.mir-op-alu-rm
        mo.mir-op-alu-rm-sym
        mo.mir-op-alu-mr
        mo.mir-op-alu-mi)]
      (test.assert-i64-eq
        (fx.mir-instr-flags (& (mk op 8 cc 3 1 2 0 0 0))).reads
        1
        "reads CF"))))

(define (vector-bytes [class : char]) : i64
  (match class
    ['x' 16]
    ['y' 32]
    ['z' 64]
    ['s' 16]
    ['t' 32]
    ['u' 64]
    [_ 0]))

;; Operand `at` of class `class`: register 1, 3, 5 or 7 by its place, immediate
;; 0x90, which as a register is 9, or 4096(%r8,I), with %r10 or a vector as I.
(define (operand-of [class : char] [at : i64] [mask : i64]) : op.Operand
  (let
    [none : op.RegisterInfo (op.RegisterInfo -1 0 false)]
    [reg : op.RegisterInfo
      (op.RegisterInfo
        (+ 1 (* 2 at))
        (match class
          ['k' 0]
          ['d' 4]
          ['q' 8]
          [_ (vector-bytes class)])
        false)]
    (cond
      [(= class 'i')
        (op.Operand
          (Immediate)
          none
          -1
          (op.RegisterInfo -1 0 false)
          0
          false
          false
          0
          false
          0x90
          ""
          0
          false)]
      [(memory? class)
        (op.Operand
          (Memory)
          none
          8
          (op.RegisterInfo
            10
            (if (= class 'm')
              8
              (vector-bytes class))
            false)
          0
          false
          false
          0
          false
          4096
          ""
          (bit-and mask 7)
          (>= mask 8))]
      [else
        (op.Operand
          (Register)
          reg
          -1
          none
          0
          false
          false
          0
          false
          0
          ""
          (bit-and mask 7)
          (>= mask 8))])))

(define (memory? [class : char]) : bool
  (or (= class 'm') (and (>= class 's') (<= class 'u'))))

;; Row `row` with the operands its signature from `start` on lists, under `mask`:
;; what the table says operand by operand, against the encoded bytes.
(define (check-form [row : i64] [start : i64] [count : i64] [mask : i64]) : String
  (let
    [form (& (array-ref forms.vector-forms row))]
    [encoder (enc.new-encoding)]
    [none : op.Operand (operand-of 'x' 0 0)]
    [ops : (Array op.Operand 4)
      (array
        none
        (operand-of 'x' 0 0)
        (operand-of 'x' 0 0)
        (operand-of 'x' 0 0))]
    [width : i64 0]
    [regs : i64 0]
    [table : Facts (Facts 0 0 0 0 0 0 0)]
    (for [at (iterator.range 0 count)]
      (let
        [class : char (string.string-ref (& form.signatures) (+ start at))]
        [role : i64 (fx.form-role form start count at mask)]
        [bit : i64
          (cond
            [(= class 'k') (shl 1 (+ 33 (* 2 at)))]
            [(or (= class 'd') (= class 'q')) (shl 1 (+ 1 (* 2 at)))]
            [else (shl 1 (+ 17 (* 2 at)))])]
        (when (> (vector-bytes class) width) (set! width (vector-bytes class)))
        (when
          (!= (bit-and role 1) 0)
          (set! table.reads (bit-or table.reads bit)))
        (when
          (!= (bit-and role 2) 0)
          (set! table.writes (bit-or table.writes bit)))
        (when
          (memory? class)
          (set!
            regs
            (if (= class 'm')
              0x500
              (bit-or 0x100 (shl 1 26)))))
        (set!
          (array-ref ops at)
          (operand-of
            class
            at
            (if (= at (- count 1))
              mask
              0)))))
    (unless
      (vector.emit-form!
        (&mut encoder)
        form
        (& ops)
        (vector.VectorOperands
          0
          count
          (match width
            [32 1]
            [64 2]
            [_ 0])
          false
          (bit-and mask 7)
          (>= mask 8)))
      (return
        (str_cat.str-cat "no encoding: " (string.copy (& form.name)) "\n")))
    (let
      [effect : i64 (cast form.fields.effect : i64)]
      [predicate : i64 (fx.form-predicate-role form mask)]
      [k : i64 (shl 1 (+ 32 (bit-and mask 7)))]
      [right : Facts (manual-facts (& encoder.bytes) encoder.length)]
      (set! table.reads (bit-or table.reads regs))
      (when
        (= effect forms.effect-store)
        (set! table.reads (bit-or table.reads 0x80)))
      (when
        (!= (bit-and predicate 1) 0)
        (set! table.reads (bit-or table.reads k)))
      (when
        (!= (bit-and predicate 2) 0)
        (set! table.writes (bit-or table.writes k)))
      (set! table.access (fx.form-mem-access form start count))
      (when
        (!= table.access 0)
        (set!
          table.bytes
          (fx.form-mem-bytes
            form
            (if (= width 0)
              16
              width))))
      (when (= effect forms.effect-flags) (set! table.flag-sets all-flags))
      (difference
        (str_cat.str-cat
          (string.copy (& form.name))
          " "
          (string.substring (& form.signatures) start count)
          " mask "
          (string.int->string mask))
        (& table)
        (& right)))))

(test
  x64-mir-effects-vector-forms-match-manual
  ;; Every signature of every row, also those MIR does not use yet, at every
  ;; masking it has: none, merging or zeroing under %k2.
  (let
    [checked : i64 0]
    [report : String ""]
    (for [row (iterator.range 0 (length forms.vector-forms))]
      (let
        [form (& (array-ref forms.vector-forms row))]
        [masks : i64 (cast form.fields.mask : i64)]
        [n : i64 (string.string-length (& form.signatures))]
        [start : i64 0]
        (for [i (iterator.range 0 (+ n 1))]
          (when
            (or (= i n) (= (string.string-ref (& form.signatures) i) ' '))
            (for [mask (array (cast 0 : i64) 2 10)]
              (when
                (and
                  (< (string.string-length (& report)) 2000)
                  (match mask
                    [0 (< masks 3)]
                    [2 (> masks 0)]
                    [_ (= masks 2)]))
                (+= checked 1)
                (set!
                  report
                  (str_cat.str-cat
                    report
                    (check-form row start (- i start) mask)))))
            (set! start (+ i 1))))))
    (test.assert-string-eq report "" "facts")
    (test.assert-true (> checked 2000) "forms checked")))

(test
  x64-mir-effects-vector-instructions-match-manual
  ;; The same of MIR instructions: which field names which operand.
  (let
    [seen : i64 0]
    [report : String ""]
    (for [row (iterator.range 0 (length forms.vector-forms))]
      (for [w (array (cast 16 : i64) 32 64 66 74)]
        (for [cc (array mo.mir-fp-vec mo.mir-fp-vec-mem)]
          (for [r
            (array
              (array (cast 5 : i64) 6 3)
              (array 1 4 mo.mir-no-reg)
              (array 7 mo.mir-rip-reg mo.mir-no-reg))]
            (when
              (< (string.string-length (& report)) 2000)
              (set!
                report
                (str_cat.str-cat
                  report
                  (check-instr
                    (&
                      (mk
                        mo.mir-op-fp
                        w
                        cc
                        (array-ref r 0)
                        (array-ref r 1)
                        (array-ref r 2)
                        ;; The vvvv operand is register 4.
                        (+ 32 (* 128 (/ row 256)))
                        (% row 256)
                        2))
                    (&mut seen)))))))))
    (test.assert-string-eq report "" "facts")
    (test.assert-true (> seen 1500) "instructions checked")))

(test
  x64-mir-effects-opmasks
  ;; Two opmasks in, one out, and nothing else.
  (for [row
    (array
      forms.kandnb
      forms.kandnd
      forms.kandnq
      forms.kandnw
      forms.kandq
      forms.korq
      forms.kxorq)]
    (let
      [ins : mo.MirInstr (mk mo.mir-op-fp 64 mo.mir-fp-vec 3 2 1 0 row 0)]
      (test.assert-string-eq
        (show-facts (& (table-facts (& ins))))
        (show-facts (& (Facts 0x600000000 0x800000000 0 0 0 0 0)))
        (mir_print.format-non-layout-instr (& ins) "sym" 0))
      (test.assert-i64-eq (fx.mir-field-role (& ins) 0) 17 "reads src2")
      (test.assert-i64-eq (fx.mir-field-role (& ins) 1) 17 "reads src1")
      (test.assert-i64-eq (fx.mir-field-role (& ins) 2) 18 "writes dst")))
  ;; The predicate, and whether what it leaves out is cleared.
  (for [case
    (array (array (cast 64 : i64) 0) (array 66 2) (array 74 10) (array 32 0))]
    (test.assert-i64-eq
      (fx.mir-instr-opmask
        (&
          (mk
            mo.mir-op-fp
            (array-ref case 0)
            mo.mir-fp-vec
            3
            2
            1
            (* 128 (/ forms.vpaddq-z 256))
            (% forms.vpaddq-z 256)
            0)))
      (array-ref case 1)
      "predicate")))