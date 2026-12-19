;; compiler_x64_mir_print.tl - Typed x86-64 MIR -> AT&T assembly printer
;; for Linux ELF64 and Windows COFF64 object units.
;;
;; Prints a complete MirObjectUnit in deterministic AT&T assembly text accepted
;; by the in-process ELF64 and COFF64 assemblers, mirroring
;; `mir-object-populate-reader!` so that assembling the printed text produces
;; byte-identical objects to direct `mir-object-unit-assemble`.
(import compiler_abi as abi)
(import compiler_assemble_linux_x64 as linux_asm)
(import compiler_assemble_windows_x64 as windows_asm)
(import compiler_backend_state as be_state)
(import compiler_diagnostic)
(import compiler_linux_asm_layout as asm)
(import compiler_linux_asm_reader as reader)
(import compiler_object_archive as archive)
(import compiler_x64_encode_bytes as enc)
(import compiler_x64_mir_debug as mir_dbg)
(import compiler_x64_mir_object as mir_obj)
(import stdlib.byte_buf)
(import stdlib.byte_buf_core as buf)
(import stdlib.env)
(import stdlib.hashmap)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.vector)
(import (hashmap.hashmap String i64) as name_map)
(import (vector.vector i64 core) as i64_vec)

;; ---- Low-level byte buffer helpers ----------------------------------------
(define (push-byte! [out : (&mut buf.ByteBufBuilder)] [b : i64]) : unit
  (buf.byte-buf-builder-push out (cast (bit-and b 0xff) : u8)))

(define (push-char! [out : (&mut buf.ByteBufBuilder)] [c : char]) : unit
  (buf.byte-buf-builder-push out (cast c : u8)))

(define (push-nl! [out : (&mut buf.ByteBufBuilder)]) : unit
  (buf.byte-buf-builder-push out (cast 10 : u8)))

(define (push-str! [out : (&mut buf.ByteBufBuilder)] [text : (& str)]) : unit
  (let
    [count : i64 (string.string-length text)]
    (when
      (> count 0)
      (buf.byte-buf-builder-reserve out count)
      (unsafe
        (string.str-copy-bytes-into
          (string-data text)
          (ptr-cast (__tl_array-data out.slots) : (MutPtr u8))
          out.len
          count))
      (set! out.len (+ out.len count)))))

(define (push-i64! [out : (&mut buf.ByteBufBuilder)] [value : i64]) : unit
  (push-str! out (& (string.int->string value))))

(define (push-octal-byte! [out : (&mut buf.ByteBufBuilder)] [v : i64]) : unit
  (push-char! out '\\')
  (push-byte! out (+ 48 (bit-and (shr v 6) 7)))
  (push-byte! out (+ 48 (bit-and (shr v 3) 7)))
  (push-byte! out (+ 48 (bit-and v 7))))

(define (push-escaped-byte! [out : (&mut buf.ByteBufBuilder)] [v : i64]) : unit
  (cond
    [(= v 10) (push-str! out "\\n")]
    [(= v 13) (push-str! out "\\r")]
    [(= v 9) (push-str! out "\\t")]
    [(= v 34) (push-str! out "\\\"")]
    [(= v 92) (push-str! out "\\\\")]
    [(and (>= v 32) (<= v 126)) (push-byte! out v)]
    [else (push-octal-byte! out v)]))

(define (push-quoted-str! [out : (&mut buf.ByteBufBuilder)] [text : (& str)]) : unit
  (push-char! out '"')
  (let
    [n : i64 (string.string-length text)]
    (for [i (iterator.range 0 n)]
      (push-escaped-byte! out (cast (string.string-ref text i) : i64))))
  (push-char! out '"'))

(define (push-quoted-bytes!
  [out : (&mut buf.ByteBufBuilder)]
  [raw : (& (__tl_dyn-array u8))]
  [start : i64]
  [count : i64]) : unit
  (push-char! out '"')
  (for [i (iterator.range 0 count)]
    (push-escaped-byte! out (cast (array-ref raw (+ start i)) : i64)))
  (push-char! out '"'))

(define (push-sym-offset!
  [out : (&mut buf.ByteBufBuilder)]
  [name : (& str)]
  [offset : i64]) : unit
  (push-str! out name)
  (cond
    [(= offset 0) unit]
    [(> offset 0)
      (push-str! out " + ")
      (push-i64! out offset)]
    [(= offset -9223372036854775808) (push-str! out " - 9223372036854775808")]
    [else
      (push-str! out " - ")
      (push-i64! out (- 0 offset))]))

(define (temporary-name? [name : (& str)]) : bool
  (let
    [n : i64 (string.string-length name)]
    (and
      (>= n 2)
      (= (string.string-ref name 0) '.')
      (= (string.string-ref name 1) 'L'))))

(define (name-map-has? [m : (& name_map.Map)] [key : (& str)]) : bool
  (>= (name_map.lookup-value-or (name_map.get-borrowed m key) -1) 0))

(define (name-map-mark! [m : (&mut name_map.Map)] [key : (& str)]) : unit
  (unless (name-map-has? m key) (name_map.insert-ref! m (string.copy key) 1)))

(define (mark-symbol-name! [m : (&mut name_map.Map)] [raw : (& str)]) : unit
  (let
    [u : String (mir_obj.mir-unquote-symbol raw)]
    (name-map-mark! m (& u))))

(define (has-symbol-name? [m : (& name_map.Map)] [raw : (& str)]) : bool
  (let
    [u : String (mir_obj.mir-unquote-symbol raw)]
    (name-map-has? m (& u))))

;; ---- Register, mnemonic and operand formatting ----------------------------
(define (reg-name [reg : i64] [width : i64]) : String
  (cond
    [(or (< reg 0) (> reg 15)) ""]
    [(= width 16) (str_cat.str-cat "%xmm" (string.int->string reg))]
    [(>= reg 8)
      (str_cat.str-cat
        "%r"
        (string.int->string reg)
        (cond [(= width 1) "b"] [(= width 2) "w"] [(= width 4) "d"] [else ""]))]
    [else
      (let
        [stem : String
          (match reg
            [0 "ax"]
            [1 "cx"]
            [2 "dx"]
            [3 "bx"]
            [4 "sp"]
            [5 "bp"]
            [6 "si"]
            [_ "di"])]
        (cond
          [(= width 1)
            (if (< reg 4)
              (str_cat.str-cat "%" (string.substring (& stem) 0 1) "l")
              (str_cat.str-cat "%" stem "l"))]
          [(= width 2) (str_cat.str-cat "%" stem)]
          [(= width 4) (str_cat.str-cat "%e" stem)]
          [else (str_cat.str-cat "%r" stem)]))]))

(define (width-suffix [width : i64]) : String
  (cond [(= width 1) "b"] [(= width 2) "w"] [(= width 4) "l"] [else "q"]))

(define (store-width [width : i64]) : i64
  (if (or (= width 8) (= width 4) (= width 2))
    width
    1))

(define (imul-name [width : i64]) : String
  (str_cat.str-cat
    "imul"
    (if (= width 1)
      "q"
      (width-suffix width))))

(define (alu-name [alu : i64] [width : i64]) : String
  (cond
    [(= alu mir_obj.mir-alu-add) (str_cat.str-cat "add" (width-suffix width))]
    [(= alu mir_obj.mir-alu-sub) (str_cat.str-cat "sub" (width-suffix width))]
    [(= alu mir_obj.mir-alu-and) (str_cat.str-cat "and" (width-suffix width))]
    [(= alu mir_obj.mir-alu-or) (str_cat.str-cat "or" (width-suffix width))]
    [(= alu mir_obj.mir-alu-adc) "adcq"]
    [(= alu mir_obj.mir-alu-imul) (imul-name width)]
    [else (str_cat.str-cat "xor" (width-suffix width))]))

(define (shift-name [kind : i64] [width : i64]) : String
  (cond
    [(= kind mir_obj.mir-shift-shl)
      (str_cat.str-cat "shl" (width-suffix width))]
    [(= kind mir_obj.mir-shift-shr)
      (str_cat.str-cat "shr" (width-suffix width))]
    [(= kind mir_obj.mir-shift-sar)
      (str_cat.str-cat "sar" (width-suffix width))]
    [(= width 4) "rorl"]
    [else "rorq"]))

;; Condition code spelling for setcc / cmovcc (mirrors `mir-condition`).
(define (cc-name [cc : i64]) : String
  (match cc
    [2 "b"]
    [3 "ae"]
    [4 "e"]
    [5 "ne"]
    [6 "be"]
    [7 "a"]
    [8 "s"]
    [9 "ns"]
    [12 "l"]
    [13 "ge"]
    [14 "le"]
    [_ "g"]))

;; Raw 0..15 condition code spelling for `jcc` / `jcc-local`.
(define (raw-cc-name [cc : i64]) : String
  (match cc
    [0 "o"]
    [1 "no"]
    [2 "b"]
    [3 "ae"]
    [4 "e"]
    [5 "ne"]
    [6 "be"]
    [7 "a"]
    [8 "s"]
    [9 "ns"]
    [10 "p"]
    [11 "np"]
    [12 "l"]
    [13 "ge"]
    [14 "le"]
    [_ "g"]))

(define (imm-text [value : i64]) : String
  (str_cat.str-cat "$" (string.int->string value)))

(define (rip-text [sym-name : (& str)] [disp : i64]) : String
  (cond
    [(= disp 0) (str_cat.str-cat (string.copy sym-name) "(%rip)")]
    [(> disp 0)
      (str_cat.str-cat
        (string.copy sym-name)
        "+"
        (string.int->string disp)
        "(%rip)")]
    [else
      (str_cat.str-cat
        (string.copy sym-name)
        (string.int->string disp)
        "(%rip)")]))

(define (mem-text
  [base : i64]
  [idx : i64]
  [scale : i64]
  [disp : i64]
  [sym-name : (& str)]
  [rip-disp : i64]) : String
  (when
    (= base mir_obj.mir-rip-reg)
    (return
      (if (= idx mir_obj.mir-no-reg)
        (rip-text sym-name rip-disp)
        (str_cat.str-cat (string.copy sym-name) "(%rip,%rax,1)"))))
  (when
    (= base mir_obj.mir-no-reg)
    (when (= idx mir_obj.mir-no-reg) (return ""))
    (let
      [iname : String (reg-name idx 8)]
      (when (= (string.string-length (& iname)) 0) (return ""))
      (return
        (if (= disp 0)
          (str_cat.str-cat
            "(,"
            iname
            ","
            (string.int->string (shl (cast 1 : i64) scale))
            ")")
          (str_cat.str-cat
            (string.int->string disp)
            "(,"
            iname
            ","
            (string.int->string (shl (cast 1 : i64) scale))
            ")")))))
  (let
    [bname : String (reg-name base 8)]
    (when (= (string.string-length (& bname)) 0) (return ""))
    (if (= idx mir_obj.mir-no-reg)
      (if (= disp 0)
        (str_cat.str-cat "(" bname ")")
        (str_cat.str-cat (string.int->string disp) "(" bname ")"))
      (let
        [iname : String (reg-name idx 8)]
        (when (= (string.string-length (& iname)) 0) (return ""))
        (if (= disp 0)
          (str_cat.str-cat
            "("
            bname
            ","
            iname
            ","
            (string.int->string (shl (cast 1 : i64) scale))
            ")")
          (str_cat.str-cat
            (string.int->string disp)
            "("
            bname
            ","
            iname
            ","
            (string.int->string (shl (cast 1 : i64) scale))
            ")"))))))

(define (line2 [name : String] [a : String] [b : String]) : String
  (if (or (= (string.string-length (& a)) 0) (= (string.string-length (& b)) 0))
    ""
    (str_cat.str-cat name " " a ", " b)))

(define (line1 [name : String] [a : String]) : String
  (if (= (string.string-length (& a)) 0)
    ""
    (str_cat.str-cat name " " a)))

(define (load-text [mem : String] [dst : i64] [width : i64] [signed : bool]) : String
  (cond
    [(= width 8) (line2 "movq" mem (reg-name dst 8))]
    [(= width 4)
      (if signed
        (line2 "movslq" mem (reg-name dst 8))
        (line2 "movl" mem (reg-name dst 4)))]
    [(= width 2)
      (if signed
        (line2 "movswq" mem (reg-name dst 8))
        (line2 "movzwl" mem (reg-name dst 4)))]
    [signed (line2 "movsbq" mem (reg-name dst 8))]
    [else (line2 "movzbl" mem (reg-name dst 4))]))

;; Format one non-layout MIR instruction using explicit symbol name `sym-name`
;; and RIP displacement `rip-disp`. Returns "" when a register field does not
;; name a valid register or the opcode is a layout op.
(define (format-non-layout-instr
  [ins : (& mir_obj.MirInstr)]
  [sym-name : (& str)]
  [rip-disp : i64]) : String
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
    [disp : i64
      (if (!= flags 0)
        (mir_obj.mir-unpack-disp imm)
        0)]
    [val : i64
      (if (!= flags 0)
        (mir_obj.mir-unpack-imm imm width)
        imm)]
    [sw : i64 (store-width width)]
    (cond
      [(= opcode mir_obj.mir-op-mov-rr)
        (if (= width 4)
          (line2 "movl" (reg-name src1 4) (reg-name dst 4))
          (line2 "movq" (reg-name src1 8) (reg-name dst 8)))]
      [(= opcode mir_obj.mir-op-mov-ri)
        (cond
          [(and (= imm 0) (= flags 0))
            (line2 "xorl" (reg-name dst 4) (reg-name dst 4))]
          [(and (>= imm 0) (<= imm 4294967295))
            (line2 "movl" (imm-text imm) (reg-name dst 4))]
          [(enc.signed-fit? imm 4)
            (line2 "movq" (imm-text imm) (reg-name dst 8))]
          [else (line2 "movabsq" (imm-text imm) (reg-name dst 8))])]
      [(= opcode mir_obj.mir-op-mov-zx)
        (if (= width 1)
          (line2 "movzbl" (reg-name src1 1) (reg-name dst 4))
          (line2 "movzwl" (reg-name src1 2) (reg-name dst 4)))]
      [(= opcode mir_obj.mir-op-mov-sx)
        (cond
          [(= width 1) (line2 "movsbq" (reg-name src1 1) (reg-name dst 8))]
          [(= width 2) (line2 "movswq" (reg-name src1 2) (reg-name dst 8))]
          [else (line2 "movslq" (reg-name src1 4) (reg-name dst 8))])]
      [(= opcode mir_obj.mir-op-load)
        (load-text
          (mem-text src1 src2 scale imm sym-name rip-disp)
          dst
          width
          (!= flags 0))]
      [(= opcode mir_obj.mir-op-load-sym)
        (load-text (rip-text sym-name 0) dst width (!= flags 0))]
      [(= opcode mir_obj.mir-op-store-r)
        (line2
          (str_cat.str-cat "mov" (width-suffix sw))
          (reg-name src2 sw)
          (mem-text src1 dst scale imm sym-name rip-disp))]
      [(= opcode mir_obj.mir-op-store-sym)
        (line2
          (str_cat.str-cat "mov" (width-suffix sw))
          (reg-name src2 sw)
          (rip-text sym-name 0))]
      [(= opcode mir_obj.mir-op-store-i)
        (line2
          (str_cat.str-cat "mov" (width-suffix sw))
          (imm-text val)
          (mem-text src1 dst scale disp sym-name rip-disp))]
      [(and (= opcode mir_obj.mir-op-lea-sym) (= width 4))
        (line2
          "movl"
          (str_cat.str-cat "$" (string.copy sym-name))
          (reg-name dst 4))]
      [(= opcode mir_obj.mir-op-lea-sym)
        (line2 "leaq" (rip-text sym-name 0) (reg-name dst 8))]
      [(= opcode mir_obj.mir-op-lea-idx)
        (let
          [w : i64
            (if (= width 4)
              4
              8)]
          (line2
            (if (= w 4)
              "leal"
              "leaq")
            (mem-text src1 src2 scale imm sym-name rip-disp)
            (reg-name dst w)))]
      [(= opcode mir_obj.mir-op-alu-rr)
        (line2 (alu-name cc width) (reg-name src1 width) (reg-name dst width))]
      [(= opcode mir_obj.mir-op-alu-ri)
        (line2 (alu-name cc width) (imm-text imm) (reg-name dst width))]
      [(= opcode mir_obj.mir-op-alu-rm)
        (line2
          (alu-name cc width)
          (mem-text src1 src2 scale imm sym-name rip-disp)
          (reg-name dst width))]
      [(= opcode mir_obj.mir-op-alu-rm-sym)
        (line2 (alu-name cc width) (rip-text sym-name 0) (reg-name dst width))]
      [(= opcode mir_obj.mir-op-imul-rr)
        (line2 (imul-name width) (reg-name src1 width) (reg-name dst width))]
      [(= opcode mir_obj.mir-op-imul-ri)
        (let
          [src : String (reg-name src1 width)]
          (line2
            (str_cat.str-cat (imul-name width) " " (imm-text imm) ",")
            src
            (reg-name dst width)))]
      [(= opcode mir_obj.mir-op-shift-imm)
        (line2 (shift-name cc width) (imm-text imm) (reg-name dst width))]
      [(= opcode mir_obj.mir-op-shift-cl)
        (line2 (shift-name cc width) "%cl" (reg-name dst width))]
      [(= opcode mir_obj.mir-op-neg) (line1 "negq" (reg-name dst 8))]
      [(= opcode mir_obj.mir-op-not) (line1 "notq" (reg-name dst 8))]
      [(= opcode mir_obj.mir-op-inc)
        (line1
          (str_cat.str-cat "inc" (width-suffix width))
          (reg-name dst width))]
      [(= opcode mir_obj.mir-op-dec)
        (line1
          (str_cat.str-cat "dec" (width-suffix width))
          (reg-name dst width))]
      [(= opcode mir_obj.mir-op-cmp-rr)
        (line2
          (str_cat.str-cat "cmp" (width-suffix width))
          (reg-name src2 width)
          (reg-name src1 width))]
      [(= opcode mir_obj.mir-op-cmp-ri)
        (line2
          (str_cat.str-cat "cmp" (width-suffix width))
          (imm-text imm)
          (reg-name src1 width))]
      [(= opcode mir_obj.mir-op-cmp-mr)
        (line2
          (str_cat.str-cat "cmp" (width-suffix width))
          (reg-name dst width)
          (mem-text src1 src2 scale imm sym-name rip-disp))]
      [(= opcode mir_obj.mir-op-cmp-mi)
        (line2
          (str_cat.str-cat "cmp" (width-suffix width))
          (imm-text val)
          (mem-text src1 src2 scale disp sym-name rip-disp))]
      [(= opcode mir_obj.mir-op-test-rr)
        (line2
          (str_cat.str-cat "test" (width-suffix width))
          (reg-name src2 width)
          (reg-name src1 width))]
      [(= opcode mir_obj.mir-op-test-ri)
        (line2
          (str_cat.str-cat "test" (width-suffix width))
          (imm-text imm)
          (reg-name src1 width))]
      [(= opcode mir_obj.mir-op-test-mi)
        (line2
          (str_cat.str-cat "test" (width-suffix width))
          (imm-text val)
          (mem-text src1 dst scale disp sym-name rip-disp))]
      [(= opcode mir_obj.mir-op-setcc)
        (line1 (str_cat.str-cat "set" (cc-name cc)) (reg-name dst 1))]
      [(= opcode mir_obj.mir-op-cmovcc)
        (line2
          (str_cat.str-cat "cmov" (cc-name cc) "q")
          (reg-name src1 8)
          (reg-name dst 8))]
      [(= opcode mir_obj.mir-op-bt)
        (let
          [bw : i64
            (if (= width 4)
              4
              8)]
          (if (= src1 mir_obj.mir-no-reg)
            (line2
              (str_cat.str-cat "bt" (width-suffix bw))
              (imm-text imm)
              (reg-name dst bw))
            (line2
              (str_cat.str-cat "bt" (width-suffix bw))
              (reg-name src1 bw)
              (reg-name dst bw))))]
      [(= opcode mir_obj.mir-op-xorps-zero)
        (line2 "xorps" (reg-name dst 16) (reg-name dst 16))]
      [(= opcode mir_obj.mir-op-store-xmm)
        (line2
          "movups"
          (reg-name src2 16)
          (mem-text src1 dst scale imm sym-name rip-disp))]
      [(= opcode mir_obj.mir-op-load-xmm)
        (line2
          "movups"
          (mem-text src1 src2 scale imm sym-name rip-disp)
          (reg-name dst 16))]
      [(= opcode mir_obj.mir-op-alu-mi)
        (line2
          (alu-name cc width)
          (imm-text (mir_obj.mir-unpack-imm imm width))
          (mem-text
            src1
            src2
            scale
            (mir_obj.mir-unpack-disp imm)
            sym-name
            rip-disp))]
      [(= opcode mir_obj.mir-op-alu-mr)
        (line2
          (alu-name cc width)
          (reg-name dst width)
          (mem-text src1 src2 scale imm sym-name rip-disp))]
      [(= opcode mir_obj.mir-op-imul-rm-sym)
        (line2 (imul-name width) (rip-text sym-name 0) (reg-name dst width))]
      [(= opcode mir_obj.mir-op-muldiv)
        (line1
          (str_cat.str-cat
            (cond
              [(= cc 0) "mul"]
              [(= cc 1) "imul"]
              [(= cc 2) "div"]
              [else "idiv"])
            (if (= width 8)
              "q"
              "l"))
          (reg-name src1 width))]
      [(= opcode mir_obj.mir-op-cxt)
        (if (= width 8)
          "cqto"
          "cltd")]
      [(= opcode mir_obj.mir-op-jmp-r)
        (let
          [target : String (reg-name src1 8)]
          (if (= (string.string-length (& target)) 0)
            ""
            (str_cat.str-cat "jmp *" target)))]
      [(= opcode mir_obj.mir-op-call-r)
        (let
          [target : String (reg-name src1 8)]
          (if (= (string.string-length (& target)) 0)
            ""
            (str_cat.str-cat "call *" target)))]
      [(= opcode mir_obj.mir-op-call-m)
        (let
          [mem : String (mem-text src1 src2 scale imm sym-name rip-disp)]
          (if (= (string.string-length (& mem)) 0)
            ""
            (str_cat.str-cat "call *" mem)))]
      [(= opcode mir_obj.mir-op-sys)
        (cond
          [(= cc 0) "syscall"]
          [(= cc 1) "cpuid"]
          [(= cc 2) "xgetbv"]
          [else ""])]
      [(= opcode mir_obj.mir-op-rep-stosq) "rep stosq"]
      [(= opcode mir_obj.mir-op-atomic)
        (if (and (or (= width 4) (= width 8)) (<= cc 3))
          (let
            [op-name : String
              (cond
                [(= cc 0) (str_cat.str-cat "xchg" (width-suffix width))]
                [(= cc 1) (str_cat.str-cat "lock add" (width-suffix width))]
                [(= cc 2) (str_cat.str-cat "lock xadd" (width-suffix width))]
                [else (str_cat.str-cat "lock cmpxchg" (width-suffix width))])]
            (line2
              op-name
              (reg-name dst width)
              (mem-text src1 src2 scale imm sym-name rip-disp)))
          "")]
      [(= opcode mir_obj.mir-op-load-sym-idx)
        (let
          [idx : String (reg-name src2 8)]
          [mem : String
            (if (= (string.string-length (& idx)) 0)
              ""
              (str_cat.str-cat
                (string.copy sym-name)
                "(,"
                idx
                ","
                (string.int->string (shl (cast 1 : i64) scale))
                ")"))]
          (if (= width 4)
            (line2 "movl" mem (reg-name dst 4))
            (line2 "movswq" mem (reg-name dst 8))))]
      [(= opcode mir_obj.mir-op-push-r) (line1 "pushq" (reg-name src1 8))]
      [(= opcode mir_obj.mir-op-pop-r) (line1 "popq" (reg-name dst 8))]
      [(= opcode mir_obj.mir-op-ret) "ret"]
      [(= opcode mir_obj.mir-op-leave) "leave"]
      [(= opcode mir_obj.mir-op-ud2) "ud2"]
      [else ""])))

;; Public single-instruction formatter using `"sym"` as placeholder symbol,
;; shared with `compiler_x64_mir_encode_tests`.
(define (mir-instr-format-placeholder [ins : (& mir_obj.MirInstr)]) : String
  (format-non-layout-instr ins "sym" 0))

;; ---- Pre-scan of legacy assembly & object-level analysis ------------------
(defstruct LegacyFacts
  (interned name_map.Map)
  (taken name_map.Map)
  (local-defined name_map.Map)
  (cv-fn-count i64))

(define (analyze-legacy [object-unit : (& mir_obj.MirObjectUnit)]) : LegacyFacts
  (let
    [interned (name_map.new)]
    [taken (name_map.new)]
    [local-defined (name_map.new)]
    [cv-fn-count : i64 object-unit.debug.cv-function-ids.len]
    (when
      (> (string.string-length (& object-unit.legacy-asm)) 0)
      (let
        [parser (mir_obj.mir-object-new-reader object-unit)]
        [pre-ok : bool
          (match (if parser.image.coff
            (mir_dbg.apply-pre-parse-windows!
              (&mut parser.image)
              (&mut parser.codeview)
              (& object-unit.debug))
            (mir_dbg.apply-pre-parse-linux!
              (&mut parser.debug)
              (& object-unit.debug)))
            [(Ok _) true]
            [(Err _) false])]
        [parse-ok : bool
          (and
            pre-ok
            (match (reader.parse-final!
              (&mut parser)
              (& object-unit.legacy-asm))
              [(Ok _) true]
              [(Err _) false]))]
        (when
          parse-ok
          (set! cv-fn-count parser.codeview.functions.len)
          (let
            [entries (& parser.image.table.entries)]
            [count : i64 entries.len]
            (for [id (iterator.range 0 count)]
              (let
                [entry (& (array-ref entries.slots id))]
                [nm (& entry.name)]
                (when
                  (> (string.string-length nm) 0)
                  (name-map-mark! (&mut interned) nm)
                  (when
                    (and
                      (not object-unit.coff)
                      (<= entry.binding 0)
                      (or
                        (and (not entry.is-alias) (>= entry.position.section 0))
                        (and
                          entry.is-alias
                          (>= entry.alias.positive 0)
                          (< entry.alias.positive count)
                          (>=
                            (array-ref entries.slots entry.alias.positive).position.section
                            0))))
                    (name-map-mark! (&mut local-defined) nm)))))
            (when
              (> object-unit.fn-fold.len 0)
              (let
                [taken-ids (mir_obj.mir-address-taken-ids (& parser.image))]
                (for [id (iterator.range 0 count)]
                  (when
                    (array-ref taken-ids id)
                    (let
                      [nm (& (array-ref entries.slots id).name)]
                      (when
                        (> (string.string-length nm) 0)
                        (name-map-mark! (&mut taken) nm)))))))))))
    (LegacyFacts interned taken local-defined cv-fn-count)))

;; Compute the set of all symbols that will resolve as ELF-local (`binding <= 0`
;; and defined) in the final object, so ELF `jmp-sym` chooses `jmp sym@PLT` for
;; global/external targets and `.byte 0xe9; .long sym - . - 4` for local ones.
(define (compute-elf-local-defined
  [object-unit : (& mir_obj.MirObjectUnit)]
  [legacy-local : (& name_map.Map)]) : name_map.Map
  (let
    [locals (name_map.new)]
    [globals (name_map.new)]
    (when object-unit.coff (return locals))
    ;; Global definitions from MIR functions and data units override localness.
    (for [i (iterator.range 0 object-unit.fn-units.len)]
      (let
        [fu (& (array-ref object-unit.fn-units.slots i))]
        (when
          (and (< fu.helper 0) (not (string.eq (& fu.symbol) "__tl$c_entry")))
          (mark-symbol-name! (&mut globals) (& fu.symbol)))))
    (for [i (iterator.range 0 object-unit.items.len)]
      (match (& (array-ref object-unit.items.slots i))
        [(Global name) (mark-symbol-name! (&mut globals) name)]
        [_ unit]))
    ;; Seed from legacy local definitions unless made global later.
    (for [i (iterator.range 0 object-unit.fn-syms.len)]
      (let
        [nm (& (array-ref object-unit.fn-syms.slots i))]
        (when
          (and
            (has-symbol-name? legacy-local nm)
            (not (has-symbol-name? (& globals) nm)))
          (mark-symbol-name! (&mut locals) nm))))
    ;; Local definitions inside MIR functions (`__tl$c_entry`, `entry`, `label`, `blk-label`).
    (for [i (iterator.range 0 object-unit.fn-units.len)]
      (let
        [fu (& (array-ref object-unit.fn-units.slots i))]
        (when
          (and
            (< fu.helper 0)
            (string.eq (& fu.symbol) "__tl$c_entry")
            (not (has-symbol-name? (& globals) (& fu.symbol))))
          (mark-symbol-name! (&mut locals) (& fu.symbol)))
        (when
          (and
            (> (string.string-length (& fu.entry)) 0)
            (not (has-symbol-name? (& globals) (& fu.entry))))
          (mark-symbol-name! (&mut locals) (& fu.entry)))
        (let
          [i-end : i64 (+ fu.instr-start fu.instr-len)]
          (for [k (iterator.range fu.instr-start i-end)]
            (let
              [ins : mir_obj.MirInstr (array-ref object-unit.fn-instrs.slots k)]
              [op : i64 (cast ins.op : i64)]
              (cond
                [(= op mir_obj.mir-op-label)
                  (let
                    [nm (& (array-ref object-unit.fn-syms.slots ins.imm))]
                    (unless
                      (has-symbol-name? (& globals) nm)
                      (mark-symbol-name! (&mut locals) nm)))]
                [(= op mir_obj.mir-op-blk-label)
                  (let
                    [nm
                      (& (array-ref object-unit.fn-syms.slots (shr ins.imm 20)))]
                    (unless
                      (has-symbol-name? (& globals) nm)
                      (mark-symbol-name! (&mut locals) nm)))]
                [else unit]))))))
    ;; Local definitions in data units (`Label` / `Alias` without `Global`).
    (for [i (iterator.range 0 object-unit.items.len)]
      (match (& (array-ref object-unit.items.slots i))
        [(Label name)
          (unless
            (has-symbol-name? (& globals) name)
            (mark-symbol-name! (&mut locals) name))]
        [(Alias alias-name _ _)
          (unless
            (has-symbol-name? (& globals) alias-name)
            (mark-symbol-name! (&mut locals) alias-name))]
        [_ unit]))
    locals))

;; ---- Pre-debug & post-debug printing --------------------------------------
(define (print-pre-debug-linux!
  [out : (&mut buf.ByteBufBuilder)]
  [dbg-unit : (& mir_dbg.MirDebugUnit)]) : unit
  (for [i (iterator.range 0 dbg-unit.files.len)]
    (push-str! out ".file ")
    (push-i64! out (+ i 1))
    (push-char! out ' ')
    (push-quoted-str! out (& (array-ref dbg-unit.files.slots i)))
    (push-nl! out))
  (when
    (!= dbg-unit.dwarf-primary-file 0)
    (push-str! out ".tl_dwarf_unit ")
    (push-i64! out dbg-unit.dwarf-primary-file)
    (push-nl! out))
  (for [i (iterator.range 0 dbg-unit.dwarf-types.len)]
    (let
      [ty (& (array-ref dbg-unit.dwarf-types.slots i))]
      (push-str! out ".tl_dwarf_type ")
      (push-i64! out ty.tag)
      (push-str! out ", ")
      (push-i64! out ty.size)
      (push-str! out ", ")
      (push-i64! out ty.operand)
      (push-str! out ", ")
      (push-quoted-str! out (& ty.name))
      (push-nl! out)
      (for [m
        (iterator.range ty.first-member (+ ty.first-member ty.member-count))]
        (let
          [mem (& (array-ref dbg-unit.dwarf-members.slots m))]
          (push-str! out ".tl_dwarf_member ")
          (push-i64! out mem.type)
          (push-str! out ", ")
          (push-i64! out mem.offset)
          (push-str! out ", ")
          (push-quoted-str! out (& mem.name))
          (push-nl! out))))))

(define (print-pre-debug-windows!
  [out : (&mut buf.ByteBufBuilder)]
  [dbg-unit : (& mir_dbg.MirDebugUnit)]) : unit
  (when
    dbg-unit.cv-stringtable
    (push-str! out ".pushsection .debug$S,\"dr\"\n")
    (push-str! out ".long 4\n")
    (push-str! out ".cv_stringtable\n")
    (push-str! out ".popsection\n"))
  (for [i (iterator.range 0 dbg-unit.files.len)]
    (push-str! out ".cv_file ")
    (push-i64! out (+ i 1))
    (push-char! out ' ')
    (push-quoted-str! out (& (array-ref dbg-unit.files.slots i)))
    (push-nl! out))
  (for [i (iterator.range 0 dbg-unit.cv-function-ids.len)]
    (push-str! out ".cv_func_id ")
    (push-i64! out (array-ref dbg-unit.cv-function-ids.slots i))
    (push-nl! out)))

(define (print-post-debug-windows!
  [out : (&mut buf.ByteBufBuilder)]
  [dbg-unit : (& mir_dbg.MirDebugUnit)]) : unit
  (when
    dbg-unit.cv-checksums
    (push-str! out ".pushsection .debug$S,\"dr\"\n")
    (push-str! out ".cv_filechecksums\n")
    (push-str! out ".popsection\n")))

;; ---- Per-function debug, CFI, SEH, abort & backtrace printing -------------
(define (print-loc-row!
  [out : (&mut buf.ByteBufBuilder)]
  [coff : bool]
  [function-id : i64]
  [cv-fn-count : i64]
  [packed : i64]) : unit
  (let
    [file : i64 (shr packed 40)]
    [line : i64 (bit-and (shr packed 16) 0xffffff)]
    [col : i64 (bit-and packed 0xffff)]
    (if coff
      (when
        (and (>= function-id 0) (< function-id cv-fn-count))
        (push-str! out ".cv_loc ")
        (push-i64! out function-id)
        (push-char! out ' ')
        (push-i64! out file)
        (push-char! out ' ')
        (push-i64! out line)
        (push-char! out ' ')
        (push-i64! out col)
        (push-nl! out))
      (begin
        (push-str! out ".loc ")
        (push-i64! out file)
        (push-char! out ' ')
        (push-i64! out line)
        (push-char! out ' ')
        (push-i64! out col)
        (push-nl! out)))))

(define (print-loc-rows-through!
  [out : (&mut buf.ByteBufBuilder)]
  [coff : bool]
  [cv-fn-count : i64]
  [st : (&mut mir_dbg.MirDebugEmit)]
  [dbg-unit : (& mir_dbg.MirDebugUnit)]
  [rel : i64]) : unit
  (let
    [function-id : i64 (array-ref dbg-unit.fns.slots st.fn).function-id]
    (while (and
      (< st.loc st.loc-end)
      (<= (array-ref dbg-unit.locs.slots st.loc) rel))
      (print-loc-row!
        out
        coff
        function-id
        cv-fn-count
        (array-ref dbg-unit.locs.slots (+ st.loc 1)))
      (+= st.loc 2))))

(define (print-debug-before!
  [out : (&mut buf.ByteBufBuilder)]
  [coff : bool]
  [cv-fn-count : i64]
  [st : (&mut mir_dbg.MirDebugEmit)]
  [dbg-unit : (& mir_dbg.MirDebugUnit)]
  [rel : i64]) : unit
  (when (< st.fn 0) (return unit))
  (when
    (= st.epilogue 2)
    (push-str! out ".cfi_def_cfa_register %rbp\n")
    (push-str! out ".cfi_def_cfa_offset 16\n")
    (set! st.epilogue 0))
  (print-loc-rows-through! out coff cv-fn-count st dbg-unit rel))

(define (print-debug-after!
  [out : (&mut buf.ByteBufBuilder)]
  [st : (&mut mir_dbg.MirDebugEmit)]
  [kind : i64]
  [reg : i64]) : unit
  (unless (>= st.fn 0) (return unit))
  (cond
    [st.prologue?
      (cond
        [(and (= kind mir_dbg.mir-debug-kind-push) (= st.pushes 0))
          (push-str! out ".cfi_def_cfa_offset 16\n")
          (push-str! out ".cfi_offset %rbp, -16\n")
          (set! st.pushes 1)]
        [(= kind mir_dbg.mir-debug-kind-frame)
          (push-str! out ".cfi_def_cfa_register %rbp\n")]
        [(= kind mir_dbg.mir-debug-kind-push)
          (push-str! out ".cfi_offset ")
          (push-str! out (& (reg-name reg 8)))
          (push-str! out ", -")
          (push-i64! out (* (+ st.pushes 2) 8))
          (push-nl! out)
          (+= st.pushes 1)]
        [else (when (> st.pushes 0) (set! st.prologue? false))])]
    [(< st.pushes 1) unit]
    [(= kind mir_dbg.mir-debug-kind-leave)
      (push-str! out ".cfi_def_cfa_register %rsp\n")
      (push-str! out ".cfi_def_cfa_offset 8\n")
      (set! st.epilogue 1)]
    [(and (= st.epilogue 1) (= kind mir_dbg.mir-debug-kind-exit))
      (set! st.epilogue 2)]
    [else unit]))

(define (print-abort-row!
  [out : (&mut buf.ByteBufBuilder)]
  [coff : bool]
  [row : (& mir_obj.MirAbortRow)]
  [site-idx : i64]) : unit
  (let
    [path (& row.path)]
    (push-str! out ".ifndef ")
    (push-str! out path)
    (push-nl! out)
    (if coff
      (push-str! out ".section .rdata,\"dr\"\n")
      (push-str! out ".section .rodata.str1.1,\"aMS\",@progbits,1\n"))
    (push-str! out path)
    (push-str! out ":\n")
    (push-str! out ".asciz ")
    (push-quoted-str! out (& row.text))
    (push-nl! out)
    (push-str! out ".endif\n")
    (if coff
      (begin
        (push-str! out ".section .rdata$TLAS")
        (push-str! out path)
        (push-str! out ",\"dr\"\n"))
      (begin
        (push-str! out ".ifndef .L_tl_abort_key")
        (push-str! out path)
        (push-nl! out)
        (push-str! out ".text\n")
        (push-str! out ".L_tl_abort_key")
        (push-str! out path)
        (push-str! out ":\n")
        (push-str! out ".endif\n")
        (push-str!
          out
          ".section tl_abort_sites,\"ao\",@progbits,.L_tl_abort_key")
        (push-str! out path)
        (push-nl! out)))
    (push-str! out ".balign 4\n")
    (push-str! out ".ifndef .L_tl_abort_table\n")
    (push-str! out ".L_tl_abort_table:\n")
    (push-str! out ".endif\n")
    (push-str! out ".ifndef .L_tl_abort_head")
    (push-str! out path)
    (push-nl! out)
    (push-str! out ".L_tl_abort_head")
    (push-str! out path)
    (push-str! out ":\n")
    (push-str! out ".long 1\n")
    (push-str! out ".long ")
    (push-str! out path)
    (push-str! out " - .\n")
    (push-str! out ".endif\n")
    (push-str! out ".long .L_tl_abort_site_mir_")
    (push-i64! out site-idx)
    (push-str! out " - .\n")
    (push-str! out ".long ")
    (push-i64! out row.loc)
    (push-nl! out)))

(define (print-backtrace-row!
  [out : (&mut buf.ByteBufBuilder)]
  [coff : bool]
  [dbg-unit : (& mir_dbg.MirDebugUnit)]
  [st : (& mir_dbg.MirDebugEmit)]
  [fn-idx : i64]
  [fn-sym : (& str)]
  [function-section : bool]) : unit
  (when
    (or (< st.fn 0) (= (array-ref dbg-unit.fns.slots st.fn).function-id -1))
    (return unit))
  (let
    [f (& (array-ref dbg-unit.fns.slots st.fn))]
    (if coff
      (push-str! out ".section .rdata$TLBSM,\"dr\"\n")
      (push-str! out ".section tl_backtrace_string_data,\"a\",@progbits\n"))
    (push-str! out ".Lmir_bt_name_")
    (push-i64! out fn-idx)
    (push-str! out ":\n")
    (push-str! out ".ascii ")
    (push-quoted-str! out (& f.bt-name))
    (push-nl! out)
    (push-str! out ".Lmir_bt_path_")
    (push-i64! out fn-idx)
    (push-str! out ":\n")
    (push-str! out ".ascii ")
    (push-quoted-str! out (& f.bt-path))
    (push-nl! out)
    (cond
      [(and coff function-section)
        (push-str! out ".section .rdata$TLBTM,\"dr\",associative,")
        (push-str! out fn-sym)
        (push-nl! out)]
      [coff (push-str! out ".section .rdata$TLBTM,\"dr\"\n")]
      [function-section
        (push-str! out ".section tl_backtrace_map_data,\"ao\",@progbits,")
        (push-str! out (& (mir_obj.mir-unquote-symbol fn-sym)))
        (push-nl! out)]
      [else
        (push-str!
          out
          ".section tl_backtrace_map_data,\"ao\",@progbits,.text\n")])
    (push-str! out ".balign 8\n")
    (push-str! out ".quad ")
    (push-str! out fn-sym)
    (push-nl! out)
    (push-str! out ".quad .Lmir_fn_end_")
    (push-i64! out fn-idx)
    (push-nl! out)
    (push-str! out ".quad .Lmir_bt_name_")
    (push-i64! out fn-idx)
    (push-nl! out)
    (push-str! out ".quad ")
    (push-i64! out (string.string-length (& f.bt-name)))
    (push-nl! out)
    (push-str! out ".quad .Lmir_bt_path_")
    (push-i64! out fn-idx)
    (push-nl! out)
    (push-str! out ".quad ")
    (push-i64! out (string.string-length (& f.bt-path)))
    (push-nl! out)
    (push-str! out ".quad ")
    (push-i64! out f.line)
    (push-nl! out)
    (push-str! out ".quad ")
    (push-i64! out f.column)
    (push-nl! out)))

;; ---- Function printing ----------------------------------------------------
(define (anchor-label-name [k : i64]) : String
  (str_cat.str-cat ".Lmir_tail_" (string.int->string k)))

(define (block-label-name [fn-idx : i64] [b : i64]) : String
  (str_cat.str-cat
    ".Lmir_f"
    (string.int->string fn-idx)
    "_b"
    (string.int->string b)))

(define (print-function-section!
  [out : (&mut buf.ByteBufBuilder)]
  [coff : bool]
  [fn-unit : (& mir_obj.MirFunctionUnit)]
  [interned : (&mut name_map.Map)]) : unit
  (cond
    [(string.is-string-prefix-at (& fn-unit.symbol) "tl_abort_thunk." 0)
      (mark-symbol-name! interned (& fn-unit.symbol))
      (if coff
        (begin
          (push-str! out ".section .text,\"xr\",discard,")
          (push-str! out (& fn-unit.symbol))
          (push-nl! out))
        (begin
          (push-str! out ".section .text.")
          (push-str! out (& fn-unit.symbol))
          (push-str! out ",\"axG\",@progbits,")
          (push-str! out (& fn-unit.symbol))
          (push-str! out ",comdat\n")))]
    [(not fn-unit.function-section) (push-str! out ".text\n")]
    [coff
      (mark-symbol-name! interned (& fn-unit.symbol))
      (push-str! out ".section .text,\"xr\",one_only,")
      (push-str! out (& fn-unit.symbol))
      (push-nl! out)]
    [else
      (push-str! out ".section \".text.")
      (push-str! out (& (mir_obj.mir-unquote-symbol (& fn-unit.symbol))))
      (push-str! out "\",\"ax\",@progbits\n")]))

(define (print-mir-instr!
  [out : (&mut buf.ByteBufBuilder)]
  [coff : bool]
  [ins : (& mir_obj.MirInstr)]
  [block-labels : (& (__tl_dyn-array String))]
  [object-unit : (& mir_obj.MirObjectUnit)]
  [elf-locals : (& name_map.Map)]
  [interned : (&mut name_map.Map)]) : unit
  (let
    [opcode : i64 (cast ins.op : i64)]
    (cond
      [(= opcode mir_obj.mir-op-jmp)
        (push-str! out "jmp ")
        (push-str! out (& (array-ref block-labels ins.imm)))
        (push-nl! out)]
      [(= opcode mir_obj.mir-op-jcc)
        (push-char! out 'j')
        (push-str! out (& (raw-cc-name (cast ins.cc : i64))))
        (push-char! out ' ')
        (push-str! out (& (array-ref block-labels ins.imm)))
        (push-nl! out)]
      [(= opcode mir_obj.mir-op-label)
        (let
          [nm (& (array-ref object-unit.fn-syms.slots ins.imm))]
          (mark-symbol-name! interned nm)
          (push-str! out nm)
          (push-str! out ":\n"))]
      [(= opcode mir_obj.mir-op-blk-label) unit]
      [(= opcode mir_obj.mir-op-jcc-local)
        (push-char! out 'j')
        (push-str! out (& (raw-cc-name (cast ins.cc : i64))))
        (push-str! out " .Lmir_l")
        (push-i64! out ins.imm)
        (push-nl! out)]
      [(= opcode mir_obj.mir-op-local)
        (push-str! out ".Lmir_l")
        (push-i64! out ins.imm)
        (push-str! out ":\n")]
      [(= opcode mir_obj.mir-op-call-helper)
        (push-str! out "call .Lmir_helper_")
        (push-i64! out ins.imm)
        (push-nl! out)]
      [(= opcode mir_obj.mir-op-call-sym)
        (let
          [nm (& (array-ref object-unit.fn-syms.slots ins.imm))]
          (mark-symbol-name! interned nm)
          (push-str! out "call ")
          (push-str! out nm)
          (push-nl! out))]
      [(= opcode mir_obj.mir-op-jmp-sym)
        (let
          [nm (& (array-ref object-unit.fn-syms.slots ins.imm))]
          (mark-symbol-name! interned nm)
          (if (or coff (has-symbol-name? elf-locals nm))
            (begin
              (push-str! out ".byte 0xe9\n.long ")
              (push-str! out nm)
              (push-str! out " - . - 4\n"))
            (begin
              (push-str! out "jmp ")
              (push-str! out nm)
              (push-str! out "@PLT\n"))))]
      [else
        (let
          [sym-idx : i64 (mir_obj.mir-instr-sym ins)]
          [sym-name : String
            (if (>= sym-idx 0)
              (let
                [nm (& (array-ref object-unit.fn-syms.slots sym-idx))]
                (mark-symbol-name! interned nm)
                (string.copy nm))
              "")]
          [rip-disp : i64
            (if (= (cast ins.src1 : i64) mir_obj.mir-rip-reg)
              (mir_obj.mir-instr-disp (deref ins))
              0)]
          [text : String (format-non-layout-instr ins (& sym-name) rip-disp)]
          (push-str! out (& text))
          (push-nl! out))])))

(define (print-function!
  [out : (&mut buf.ByteBufBuilder)]
  [object-unit : (& u mir_obj.MirObjectUnit)]
  [fn-idx : i64]
  [fn-unit : (& mir_obj.MirFunctionUnit)]
  [cv-fn-count : i64]
  [elf-locals : (& name_map.Map)]
  [interned : (&mut name_map.Map)]
  [inline-folds : (& i64_vec.Vec)]
  [needs-fold-end : bool]) : unit
  (let
    [coff : bool object-unit.coff]
    (print-function-section! out coff fn-unit interned)
    (when
      (> fn-unit.align 1)
      (push-str! out ".balign ")
      (push-i64! out fn-unit.align)
      (push-nl! out))
    (when
      (> (string.string-length (& fn-unit.entry)) 0)
      (mark-symbol-name! interned (& fn-unit.entry))
      (unless
        coff
        (push-str! out ".type ")
        (push-str! out (& fn-unit.entry))
        (push-str! out ", @function\n"))
      (push-str! out (& fn-unit.entry))
      (push-str! out ":\n")
      (push-str! out "movq ")
      (push-str! out (& (reg-name (shr fn-unit.entry-move 4) 8)))
      (push-str! out ", ")
      (push-str! out (& (reg-name (bit-and fn-unit.entry-move 15) 8)))
      (push-nl! out)
      (unless
        coff
        (push-str! out ".size ")
        (push-str! out (& fn-unit.entry))
        (push-str! out ", . - ")
        (push-str! out (& fn-unit.entry))
        (push-nl! out)))
    (let
      [helper? : bool (>= fn-unit.helper 0)]
      [fn-sym : String
        (if helper?
          (str_cat.str-cat ".Lmir_helper_" (string.int->string fn-unit.helper))
          (string.copy (& fn-unit.symbol)))]
      [dbg? : bool (>= fn-unit.debug-fn 0)]
      [dst : mir_dbg.MirDebugEmit (mir_dbg.mir-debug-emit-none)]
      [seh? : bool (and coff (>= fn-unit.seh-push-count 0))]
      [ri : i64 fn-unit.row-start]
      (unless
        helper?
        (mark-symbol-name! interned (& fn-sym))
        (when
          (not (string.eq (& fn-sym) "__tl$c_entry"))
          (push-str! out ".globl ")
          (push-str! out (& fn-sym))
          (push-nl! out)
          (when
            (and
              (not coff)
              (string.is-string-prefix-at (& fn-sym) "tl_abort_thunk." 0))
            (push-str! out ".hidden ")
            (push-str! out (& fn-sym))
            (push-nl! out)))
        (unless
          coff
          (push-str! out ".type ")
          (push-str! out (& fn-sym))
          (push-str! out ", @function\n")))
      (push-str! out (& fn-sym))
      (push-str! out ":\n")
      ;; Inline folded aliases that were already interned in legacy-asm so
      ;; their `is-alias` stays false and their interning order is unchanged.
      (for [fi-pos (iterator.range 0 inline-folds.len)]
        (let
          [fi : i64 (array-ref inline-folds.slots fi-pos)]
          [fsym (& (array-ref object-unit.fn-units.slots fi).symbol)]
          (push-str! out ".globl ")
          (push-str! out fsym)
          (push-nl! out)
          (unless
            coff
            (push-str! out ".type ")
            (push-str! out fsym)
            (push-str! out ", @function\n"))
          (push-str! out fsym)
          (push-str! out ":\n")))
      (when
        (and
          dbg?
          (>= fn-unit.debug-fn 0)
          (< fn-unit.debug-fn object-unit.debug.fns.len))
        (let
          [df : (& u mir_dbg.MirDebugFn)
            (& (array-ref object-unit.debug.fns.slots fn-unit.debug-fn))]
          [frame? : bool (and df.frame? (not coff))]
          (when frame? (push-str! out ".cfi_startproc\n"))
          (set!
            dst
            (mir_dbg.MirDebugEmit
              fn-unit.debug-fn
              (* df.loc-start 2)
              (* (+ df.loc-start df.loc-count) 2)
              frame?
              0
              0))
          unit))
      (let
        [bcount : i64 fn-unit.block-count]
        [i-end : i64 (+ fn-unit.instr-start fn-unit.instr-len)]
        [has-tail? : bool (> object-unit.fn-tail.len 0)]
        [block-labels : (__tl_dyn-array String)
          (__tl_make-array
            String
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
            (set! (array-ref block-labels b) ""))
          ;; Pre-intern blk-label symbols in exact pass order.
          (for [k (iterator.range fn-unit.instr-start i-end)]
            (let
              [ins : mir_obj.MirInstr (array-ref object-unit.fn-instrs.slots k)]
              (when
                (= (cast ins.op : i64) mir_obj.mir-op-blk-label)
                (let
                  [target : i64 (bit-and ins.imm 0xfffff)]
                  [nm
                    (& (array-ref object-unit.fn-syms.slots (shr ins.imm 20)))]
                  (when
                    (and
                      (not (temporary-name? nm))
                      (not (has-symbol-name? interned nm)))
                    (push-str! out ".local ")
                    (push-str! out nm)
                    (push-nl! out))
                  (mark-symbol-name! interned nm)
                  (set! (array-ref block-labels target) (string.copy nm))))))
          ;; Rebound shared-tail blocks.
          (for [b (iterator.range 0 bcount)]
            (let
              [at : i64 (mir_obj.mir-rebound-anchor object-unit fn-unit b)]
              (when
                (and
                  (>= at 0)
                  (= (string.string-length (& (array-ref block-labels b))) 0)
                  (or
                    (!=
                      (array-ref
                        object-unit.fn-block-starts.slots
                        (+ fn-unit.block-start (- b 1)))
                      (array-ref
                        object-unit.fn-block-starts.slots
                        (+ fn-unit.block-start b)))
                    (string.eq
                      (& (array-ref block-labels (- b 1)))
                      (& (anchor-label-name at)))))
                (set! (array-ref block-labels b) (anchor-label-name at)))))
          ;; Anonymous block labels for internal jmp/jcc targets.
          (for [k (iterator.range fn-unit.instr-start i-end)]
            (let
              [ins : mir_obj.MirInstr (array-ref object-unit.fn-instrs.slots k)]
              [op-code : i64 (cast ins.op : i64)]
              (when
                (or
                  (= op-code mir_obj.mir-op-jmp)
                  (= op-code mir_obj.mir-op-jcc))
                (let
                  [target : i64 ins.imm]
                  (when
                    (=
                      (string.string-length (& (array-ref block-labels target)))
                      0)
                    (set!
                      (array-ref block-labels target)
                      (block-label-name fn-idx target)))))))
          ;; Compute `lands` for fallthrough jmp skipping.
          (set! (array-ref lands bcount) bcount)
          (for [j (iterator.range 0 bcount)]
            (let
              [b : i64 (- (- bcount 1) j)]
              [lo : i64
                (array-ref
                  object-unit.fn-block-starts.slots
                  (+ fn-unit.block-start b))]
              [hi : i64 (mir_obj.mir-block-end object-unit fn-unit b)]
              (set!
                (array-ref lands b)
                (if (or
                  (= lo hi)
                  (and
                    (= hi (+ lo 1))
                    (or
                      (not has-tail?)
                      (>= (array-ref object-unit.fn-tail.slots lo) 0))
                    (mir_obj.mir-jmp-lands?
                      (& (array-ref object-unit.fn-instrs.slots lo))
                      b
                      (& lands))))
                  (array-ref lands (+ b 1))
                  b))))
          ;; Emit blocks.
          (for [b (iterator.range 0 bcount)]
            (let
              [at : i64 (mir_obj.mir-rebound-anchor object-unit fn-unit b)]
              (when
                (and
                  (>= at 0)
                  (string.eq
                    (& (array-ref block-labels b))
                    (& (anchor-label-name at))))
                (continue)))
            (when
              (> (string.string-length (& (array-ref block-labels b))) 0)
              (push-str! out (& (array-ref block-labels b)))
              (push-str! out ":\n"))
            (when
              (and seh? (= (mir_obj.mir-seh-range fn-unit b) b))
              (if (= b 0)
                (begin
                  (push-str! out ".seh_proc ")
                  (push-str! out (& fn-sym))
                  (push-nl! out))
                (begin
                  (push-str! out ".Lmir_seh_")
                  (push-i64! out fn-idx)
                  (push-str! out ":\n.seh_proc .Lmir_seh_")
                  (push-i64! out fn-idx)
                  (push-nl! out)))
              (when
                (= fn-unit.seh-prolog-end 0)
                (push-str! out ".seh_endprologue\n")))
            (let
              [lo : i64
                (array-ref
                  object-unit.fn-block-starts.slots
                  (+ fn-unit.block-start b))]
              [hi : i64 (mir_obj.mir-block-end object-unit fn-unit b)]
              [cut? : bool false]
              (for [k (iterator.range lo hi)]
                (let
                  [ins : mir_obj.MirInstr
                    (array-ref object-unit.fn-instrs.slots k)]
                  [tail : i64
                    (if has-tail?
                      (array-ref object-unit.fn-tail.slots k)
                      0)]
                  [dkind : i64
                    (if dbg?
                      (mir_obj.mir-debug-kind (& ins))
                      0)]
                  (when cut? (continue))
                  (when
                    (> tail 0)
                    (push-str! out ".Lmir_tail_")
                    (push-i64! out k)
                    (push-str! out ":\n"))
                  (when
                    (< tail 0)
                    (push-str! out "jmp .Lmir_tail_")
                    (push-i64! out (- -2 tail))
                    (push-nl! out)
                    (set! cut? true)
                    (continue))
                  (when
                    dbg?
                    (print-debug-before!
                      out
                      coff
                      cv-fn-count
                      (&mut dst)
                      (& object-unit.debug)
                      (- k fn-unit.instr-start)))
                  (when
                    (and
                      (= (+ k 1) hi)
                      (mir_obj.mir-jmp-lands? (& ins) b (& lands)))
                    (continue))
                  (print-mir-instr!
                    out
                    coff
                    (& ins)
                    (& block-labels)
                    object-unit
                    elf-locals
                    interned)
                  (when
                    dbg?
                    (print-debug-after!
                      out
                      (&mut dst)
                      dkind
                      (cast ins.src1 : i64)))
                  (when
                    (and
                      (= (cast ins.op : i64) mir_obj.mir-op-call-sym)
                      (!= (cast ins.flags : i64) 0))
                    (push-str! out ".L_tl_abort_site_mir_")
                    (push-i64! out ri)
                    (push-str! out ":\n")
                    (+= ri 1))
                  (when
                    (and seh? (= (mir_obj.mir-seh-range fn-unit b) b))
                    (let
                      [rel : i64 (- k lo)]
                      (when
                        (< rel fn-unit.seh-prolog-end)
                        (when
                          (< rel fn-unit.seh-push-count)
                          (push-str! out ".seh_pushreg ")
                          (push-str!
                            out
                            (&
                              (abi.compiler-abi-register-spelling
                                (cast ins.src1 : i64))))
                          (push-nl! out))
                        (when
                          (and
                            (> fn-unit.seh-stack-alloc 0)
                            (= (+ rel 1) fn-unit.seh-prolog-end))
                          (push-str! out ".seh_stackalloc ")
                          (push-i64! out fn-unit.seh-stack-alloc)
                          (push-nl! out))
                        (when
                          (= (+ rel 1) fn-unit.seh-prolog-end)
                          (push-str! out ".seh_endprologue\n")))))))))))
      ;; Function end: debug end, SEH endproc, ELF .size, abort rows, backtrace.
      (when
        (>= dst.fn 0)
        (push-str! out ".Lmir_fn_end_")
        (push-i64! out fn-idx)
        (push-str! out ":\n")
        (print-loc-rows-through!
          out
          coff
          cv-fn-count
          (&mut dst)
          (& object-unit.debug)
          fn-unit.instr-len)
        (let
          [df (& (array-ref object-unit.debug.fns.slots dst.fn))]
          (if coff
            (when
              (and (>= df.function-id 0) (< df.function-id cv-fn-count))
              (push-str! out ".pushsection .debug$S,\"dr\"\n")
              (push-str! out ".cv_linetable ")
              (push-i64! out df.function-id)
              (push-str! out ", ")
              (push-str! out (& fn-sym))
              (push-str! out ", .Lmir_fn_end_")
              (push-i64! out fn-idx)
              (push-nl! out)
              (push-str! out ".popsection\n"))
            (when df.frame? (push-str! out ".cfi_endproc\n")))))
      (when seh? (push-str! out ".seh_endproc\n"))
      (unless
        coff
        (when
          needs-fold-end
          (push-str! out ".Lmir_fold_end_")
          (push-i64! out fn-idx)
          (push-str! out ":\n"))
        (unless
          helper?
          (push-str! out ".size ")
          (push-str! out (& fn-sym))
          (push-str! out ", . - ")
          (push-str! out (& fn-sym))
          (push-nl! out))
        (for [fi-pos (iterator.range 0 inline-folds.len)]
          (let
            [fi : i64 (array-ref inline-folds.slots fi-pos)]
            [fsym (& (array-ref object-unit.fn-units.slots fi).symbol)]
            (push-str! out ".size ")
            (push-str! out fsym)
            (push-str! out ", . - ")
            (push-str! out fsym)
            (push-nl! out))))
      (for [r (iterator.range 0 fn-unit.row-count)]
        (let
          [row-idx : i64 (+ fn-unit.row-start r)]
          (print-abort-row!
            out
            coff
            (& (array-ref object-unit.fn-rows.slots row-idx))
            row-idx)))
      (when
        (>= dst.fn 0)
        (print-backtrace-row!
          out
          coff
          (& object-unit.debug)
          (& dst)
          fn-idx
          (& fn-sym)
          fn-unit.function-section)))))

(define (print-all-functions!
  [out : (&mut buf.ByteBufBuilder)]
  [object-unit : (& u mir_obj.MirObjectUnit)]
  [legacy : (& LegacyFacts)]
  [elf-locals : (& name_map.Map)]
  [interned : (&mut name_map.Map)]) : unit
  (let
    [n : i64 object-unit.fn-units.len]
    [folds? : bool (> object-unit.fn-fold.len 0)]
    [is-fold : (__tl_dyn-array bool) (__tl_make-array bool n)]
    [is-inline-fold : (__tl_dyn-array bool) (__tl_make-array bool n)]
    [needs-fold-end : (__tl_dyn-array bool) (__tl_make-array bool n)]
    [inline-folds : (__tl_dyn-array i64_vec.Vec)
      (__tl_make-array i64_vec.Vec n)]
    (for [i (iterator.range 0 n)]
      (set! (array-ref inline-folds i) (i64_vec.new)))
    ;; Pre-classify folded functions matching `mir-emit-all-functions!`.
    (when
      folds?
      (for [i (iterator.range 0 n)]
        (let
          [into : i64 (array-ref object-unit.fn-fold.slots i)]
          [fu : (& u mir_obj.MirFunctionUnit)
            (& (array-ref object-unit.fn-units.slots i))]
          (when
            (and
              (>= into 0)
              (not (has-symbol-name? (& legacy.taken) (& fu.symbol))))
            (set! (array-ref is-fold i) true)
            (if (has-symbol-name? (& legacy.interned) (& fu.symbol))
              (begin
                (set! (array-ref is-inline-fold i) true)
                (i64_vec.push-ref! (&mut (array-ref inline-folds into)) i))
              (set! (array-ref needs-fold-end into) true)))
          unit)))
    ;; Pass 0: warm, Pass 1: cold, Pass 2: anonymous helpers.
    (for [pass (iterator.range 0 3)]
      (for [i (iterator.range 0 n)]
        (let
          [fu : (& u mir_obj.MirFunctionUnit)
            (& (array-ref object-unit.fn-units.slots i))]
          [fold? : bool (array-ref is-fold i)]
          [into : i64
            (if fold?
              (array-ref object-unit.fn-fold.slots i)
              -1)]
          [bucket : i64
            (cond
              [(>= fu.helper 0) 2]
              [fold?
                (if (array-ref object-unit.fn-units.slots into).cold?
                  1
                  0)]
              [fu.cold? 1]
              [else 0])]
          (when
            (= bucket pass)
            (if fold?
              (unless
                (array-ref is-inline-fold i)
                (let
                  [kept : (& u mir_obj.MirFunctionUnit)
                    (& (array-ref object-unit.fn-units.slots into))]
                  (mark-symbol-name! interned (& fu.symbol))
                  (push-str! out ".pushsection .text\n")
                  (push-str! out ".globl ")
                  (push-str! out (& fu.symbol))
                  (push-nl! out)
                  (push-str! out ".set ")
                  (push-str! out (& fu.symbol))
                  (push-str! out ", ")
                  (push-str! out (& kept.symbol))
                  (push-nl! out)
                  (unless
                    object-unit.coff
                    (push-str! out ".type ")
                    (push-str! out (& fu.symbol))
                    (push-str! out ", @function\n")
                    (push-str! out ".size ")
                    (push-str! out (& fu.symbol))
                    (push-str! out ", .Lmir_fold_end_")
                    (push-i64! out into)
                    (push-str! out " - ")
                    (push-str! out (& kept.symbol))
                    (push-nl! out))
                  (push-str! out ".popsection\n")))
              (print-function!
                out
                object-unit
                i
                fu
                legacy.cv-fn-count
                elf-locals
                interned
                (& (array-ref inline-folds i))
                (array-ref needs-fold-end i)))))))))

;; ---- Static data section & item printing ----------------------------------
(define (align-log2 [alignment : i64]) : i64
  (let
    [a : i64 alignment]
    [e : i64 0]
    (while (> a 1)
      (set! a (shr a 1))
      (+= e 1))
    e))

(define (word-directive [width : i64]) : String
  (cond
    [(= width 1) ".byte "]
    [(= width 2) ".short "]
    [(= width 4) ".long "]
    [else ".quad "]))

(define (print-data-section!
  [out : (&mut buf.ByteBufBuilder)]
  [coff : bool]
  [section : (& mir_obj.MirSectionSpec)]
  [interned : (&mut name_map.Map)]) : unit
  (match section
    [(NoSection) unit]
    [(Data) (push-str! out ".data\n")]
    [(Rodata)
      (if coff
        (push-str! out ".section .rdata,\"dr\"\n")
        (push-str! out ".rodata\n"))]
    [(ElfSectionedRodata symbol)
      (push-str! out ".section \".rodata.")
      (push-str! out (& (mir_obj.mir-unquote-symbol symbol)))
      (push-str! out "\",\"a\",@progbits\n")]
    [(ElfSectionedData symbol)
      (push-str! out ".section \".data.")
      (push-str! out (& (mir_obj.mir-unquote-symbol symbol)))
      (push-str! out "\",\"aw\",@progbits\n")]
    [(ElfSectionedBss symbol)
      (push-str! out ".section \".bss.")
      (push-str! out (& (mir_obj.mir-unquote-symbol symbol)))
      (push-str! out "\",\"aw\",@nobits\n")]
    [(CoffComdatRdata key)
      (mark-symbol-name! interned key)
      (push-str! out ".section .rdata,\"dr\",one_only,")
      (push-str! out key)
      (push-nl! out)]
    [(CoffComdatData key)
      (mark-symbol-name! interned key)
      (push-str! out ".section .data,\"dw\",one_only,")
      (push-str! out key)
      (push-nl! out)]
    [(CoffComdatBss key)
      (mark-symbol-name! interned key)
      (push-str! out ".section .bss,\"bw\",one_only,")
      (push-str! out key)
      (push-nl! out)]))

(define (data-unit-referenced?
  [interned : (& name_map.Map)]
  [object-unit : (& mir_obj.MirObjectUnit)]
  [data-unit : (& mir_obj.MirDataUnit)]) : bool
  (let
    [end : i64 (+ data-unit.item-start data-unit.item-len)]
    (for [j (iterator.range data-unit.item-start end)]
      (match (& (array-ref object-unit.items.slots j))
        [(Label name) (when (has-symbol-name? interned name) (return true))]
        [(Alias alias-name _ _)
          (when (has-symbol-name? interned alias-name) (return true))]
        [_ unit]))
    false))

(define (print-data-unit!
  [out : (&mut buf.ByteBufBuilder)]
  [coff : bool]
  [object-unit : (& mir_obj.MirObjectUnit)]
  [data-unit : (& mir_obj.MirDataUnit)]
  [interned : (&mut name_map.Map)]) : unit
  (print-data-section! out coff (& data-unit.section) interned)
  (let
    [end : i64 (+ data-unit.item-start data-unit.item-len)]
    (for [j (iterator.range data-unit.item-start end)]
      (match (& (array-ref object-unit.items.slots j))
        [(Align alignment)
          (push-str! out ".balign ")
          (push-i64! out alignment)
          (push-nl! out)]
        [(Label name)
          (mark-symbol-name! interned name)
          (push-str! out name)
          (push-str! out ":\n")]
        [(Alias alias-name base-name offset)
          (mark-symbol-name! interned alias-name)
          (mark-symbol-name! interned base-name)
          (push-str! out ".set ")
          (push-str! out alias-name)
          (push-str! out ", ")
          (push-sym-offset! out base-name offset)
          (push-nl! out)]
        [(Global name)
          (mark-symbol-name! interned name)
          (push-str! out ".globl ")
          (push-str! out name)
          (push-nl! out)]
        [(TypeObject name)
          (mark-symbol-name! interned name)
          (push-str! out ".type ")
          (push-str! out name)
          (push-str! out ", @object\n")]
        [(Common name size alignment)
          (mark-symbol-name! interned name)
          (push-str! out ".comm ")
          (push-str! out name)
          (push-str! out ", ")
          (push-i64! out size)
          (push-str! out ", ")
          (push-i64!
            out
            (if coff
              (align-log2 alignment)
              alignment))
          (push-nl! out)]
        [(Bytes start len)
          (let
            [pos : i64 0]
            (while (< pos len)
              (let
                [rem : i64 (- len pos)]
                [chunk : i64
                  (if (> rem 256)
                    256
                    rem)]
                (push-str! out ".ascii ")
                (push-quoted-bytes!
                  out
                  (& object-unit.raw-bytes.slots)
                  (+ start pos)
                  chunk)
                (push-nl! out)
                (+= pos chunk))))]
        [(Zero size)
          (push-str! out ".zero ")
          (push-i64! out size)
          (push-nl! out)]
        [(WordConst value width)
          (push-str! out (& (word-directive width)))
          (push-i64! out value)
          (push-nl! out)]
        [(WordSymbol name addend width)
          (mark-symbol-name! interned name)
          (push-str! out (& (word-directive width)))
          (push-sym-offset! out name addend)
          (push-nl! out)]))))

(define (print-all-data!
  [out : (&mut buf.ByteBufBuilder)]
  [object-unit : (& mir_obj.MirObjectUnit)]
  [interned : (&mut name_map.Map)]) : unit
  (let
    [count : i64 object-unit.units.len]
    [coff : bool object-unit.coff]
    (if (not object-unit.prune-optional-literals)
      (for [i (iterator.range 0 count)]
        (print-data-unit!
          out
          coff
          object-unit
          (& (array-ref object-unit.units.slots i))
          interned))
      (begin
        ;; Tier 0: root static data (always emitted).
        (for [i (iterator.range 0 count)]
          (let
            [entry (& (array-ref object-unit.units.slots i))]
            (when
              (= entry.optional-tier 0)
              (print-data-unit! out coff object-unit entry interned))))
        ;; Tier 1: live optional string descriptors.
        (for [i (iterator.range 0 count)]
          (let
            [entry (& (array-ref object-unit.units.slots i))]
            (when
              (and
                (= entry.optional-tier 1)
                (data-unit-referenced? interned object-unit entry))
              (print-data-unit! out coff object-unit entry interned))))
        ;; Tier 2: live optional string literal byte units.
        (for [i (iterator.range 0 count)]
          (let
            [entry (& (array-ref object-unit.units.slots i))]
            (when
              (and
                (= entry.optional-tier 2)
                (data-unit-referenced? interned object-unit entry))
              (print-data-unit! out coff object-unit entry interned))))))))

;; ---- Top-level entry point ------------------------------------------------
;; Print `object-unit` to deterministic AT&T assembly text mirroring
;; `mir-object-populate-reader!`: pre-debug -> legacy-asm -> MIR functions
;; (warm, cold, helpers) -> post-debug -> 3-tier pruned data units.
(define (mir-object-unit-print-asm [object-unit : (& u mir_obj.MirObjectUnit)]) : String
  (let
    [out (buf.byte-buf-builder-with-capacity 16384)]
    [legacy (analyze-legacy object-unit)]
    [elf-locals
      (compute-elf-local-defined object-unit (& legacy.local-defined))]
    [interned (name_map.new)]
    ;; Seed `interned` from `legacy.interned` for 3-tier pruning & blk-label.
    (when
      (> (string.string-length (& object-unit.legacy-asm)) 0)
      (for [i (iterator.range 0 object-unit.items.len)]
        (match (& (array-ref object-unit.items.slots i))
          [(Label name)
            (when
              (has-symbol-name? (& legacy.interned) name)
              (mark-symbol-name! (&mut interned) name))]
          [(Alias alias-name _ _)
            (when
              (has-symbol-name? (& legacy.interned) alias-name)
              (mark-symbol-name! (&mut interned) alias-name))]
          [_ unit]))
      (for [i (iterator.range 0 object-unit.fn-syms.len)]
        (let
          [nm : (& u str) (& (array-ref object-unit.fn-syms.slots i))]
          (when
            (has-symbol-name? (& legacy.interned) nm)
            (mark-symbol-name! (&mut interned) nm))
          unit)))
    ;; 1. Pre-debug directives.
    (if object-unit.coff
      (print-pre-debug-windows! (&mut out) (& object-unit.debug))
      (print-pre-debug-linux! (&mut out) (& object-unit.debug)))
    ;; 2. Verbatim legacy assembly prefix.
    (let
      [legacy-len : i64 (string.string-length (& object-unit.legacy-asm))]
      (when
        (> legacy-len 0)
        (push-str! (&mut out) (& object-unit.legacy-asm))
        (unless
          (=
            (string.string-ref (& object-unit.legacy-asm) (- legacy-len 1))
            '\n')
          (push-nl! (&mut out)))))
    ;; 3. MIR functions (pass 0 warm, pass 1 cold, pass 2 helpers).
    (print-all-functions!
      (&mut out)
      object-unit
      (& legacy)
      (& elf-locals)
      (&mut interned))
    ;; 4. Post-debug directives (Windows CodeView checksums).
    (when
      object-unit.coff
      (print-post-debug-windows! (&mut out) (& object-unit.debug)))
    ;; 5. Static data units (with optional 3-tier pruning).
    (print-all-data! (&mut out) object-unit (&mut interned))
    (buf.byte-buf-builder-finish-string (& out))))

;; ---- Opt-in TYPELISP_VERIFY_MIR_PRINT=1 verification hook -----------------
(define (mir-verify-print-enabled?) : bool
  (and
    (env.var-exists? "TYPELISP_VERIFY_MIR_PRINT")
    (string.eq (& (env.var-value "TYPELISP_VERIFY_MIR_PRINT")) "1")))

(define (mir-verify-print-diff
  [coff : bool]
  [direct : (& str)]
  [printed : (& str)]) : String
  (let
    [dlen : i64 (string.string-length direct)]
    [plen : i64 (string.string-length printed)]
    [common : i64
      (if (< dlen plen)
        dlen
        plen)]
    [first : i64 -1]
    (for [i (iterator.range 0 common)]
      (when
        (!= (string.string-ref direct i) (string.string-ref printed i))
        (set! first i)
        (break)))
    (when (and (= dlen plen) (< first 0)) (return ""))
    (let
      [kind : String
        (if coff
          "COFF"
          "ELF")]
      [pos : i64
        (if (>= first 0)
          first
          common)]
      (if (>= first 0)
        (str_cat.str-cat
          "TYPELISP_VERIFY_MIR_PRINT ("
          kind
          "): object bytes differ (direct="
          (string.int->string dlen)
          " printed="
          (string.int->string plen)
          " first-diff="
          (string.int->string pos)
          " direct-byte="
          (string.int->string (cast (string.string-ref direct pos) : i64))
          " printed-byte="
          (string.int->string (cast (string.string-ref printed pos) : i64))
          ")")
        (str_cat.str-cat
          "TYPELISP_VERIFY_MIR_PRINT ("
          kind
          "): object length differs (direct="
          (string.int->string dlen)
          " printed="
          (string.int->string plen)
          " first-diff="
          (string.int->string pos)
          ")")))))

(define (mir-object-unit-verify-print-parity
  [object-unit : (& u mir_obj.MirObjectUnit)]
  [archive? : bool]
  [direct-bytes : (& str)]) : asm.Status
  (let
    [text : String (mir-object-unit-print-asm object-unit)]
    [assembled : archive.ResultObject
      (if object-unit.coff
        (windows_asm.assemble-windows-x64-object (& text) archive?)
        (linux_asm.assemble-linux-x64-object (& text) archive?))]
    (match assembled
      [(Err reason)
        (Err
          (str_cat.str-cat
            "TYPELISP_VERIFY_MIR_PRINT: printed assembly failed to assemble: "
            reason))]
      [(Ok printed-obj)
        (let
          [diff : String
            (mir-verify-print-diff
              object-unit.coff
              direct-bytes
              (& printed-obj.bytes))]
          (if (> (string.string-length (& diff)) 0)
            (Err diff)
            (Ok unit)))])))

;; Assemble `object-unit` directly and, when `TYPELISP_VERIFY_MIR_PRINT=1`,
;; prove byte-identity against `assemble(print(object-unit))`.
(define (mir-object-unit-assemble-verified
  [object-unit : (& u mir_obj.MirObjectUnit)]
  [archive? : bool]) : archive.ResultObject
  (let
    [obj (try (mir_obj.mir-object-unit-assemble object-unit archive?))]
    (when
      (mir-verify-print-enabled?)
      (try
        (mir-object-unit-verify-print-parity object-unit archive? (& obj.bytes))))
    (Ok obj)))

;; Emit `object-unit` to `obj-path`, running the opt-in
;; `TYPELISP_VERIFY_MIR_PRINT=1` byte-identity check at zero cost when unset.
(define (emit-obj
  [object-unit : (& u mir_obj.MirObjectUnit)]
  [target : be_state.CompilerBackendTarget]
  [asm-path : (& str)]
  [obj-path : (& str)]) : mir_obj.ResultMirObjectWrite
  (match (mir-object-unit-assemble-verified object-unit false)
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