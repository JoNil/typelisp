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
(import compiler_backend_debug_tables as be_debug)
(import compiler_backend_state as be_state)
(import compiler_diagnostic)
(import compiler_ir_types as ir_types)
(import compiler_linux_asm_layout as asm)
(import compiler_object_archive as archive)
(import compiler_x64_encode_bytes as enc)
(import compiler_x64_encode_vector_forms as forms)
(import compiler_x64_mir_debug as mir_dbg)
(import compiler_x64_mir_object as mir_obj)
(import stdlib.arena)
(import stdlib.byte_buf)
(import stdlib.byte_buf_core as buf)
(import stdlib.env)
(import stdlib.hashmap)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.text_buf)
(import stdlib.vector)
(import (hashmap.hashmap String i64) as name_map)
(import (hashmap.hashmap String String) as str_map)
(import (vector.vector i64 core) as i64_vec)
(import (vector.vector String core) as str_vec)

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
  (cond
    [(= value 0) (push-char! out '0')]
    [(= value -9223372036854775808) (push-str! out "-9223372036854775808")]
    [else
      (let
        [v : i64
          (if (< value 0)
            (begin
              (push-char! out '-')
              (- 0 value))
            value)]
        [digits : (Array u8 20) (array 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)]
        [n : i64 0]
        (while (> v 0)
          (set! (array-ref digits n) (cast (+ 48 (% v 10)) : u8))
          (set! v (/ v 10))
          (+= n 1))
        (while (> n 0)
          (-= n 1)
          (buf.byte-buf-builder-push out (array-ref digits n))))]))

(define (flush-chunk!
  [out : (&mut buf.ByteBufBuilder)]
  [chunks : (&mut str_vec.Vec)]
  [out-arena : arena.Arena]) : unit
  (when
    (> out.len 0)
    (let
      [n : i64 out.len]
      [prev : arena.Arena (arena.current)]
      [view : String
        (unsafe
          (string-from-bytes
            (ptr-cast (__tl_array-data out.slots) : (Ptr u8))
            n))]
      (unsafe
        ;; lint-allow: raw-arena-op
        (arena.set! out-arena))
      (let
        [chunk : String (string.copy (& view))]
        (str_vec.push-ref! chunks chunk))
      (unsafe
        ;; lint-allow: raw-arena-op
        (arena.set! prev)))
    (set! out.len 0)))

(define (maybe-flush-chunk!
  [out : (&mut buf.ByteBufBuilder)]
  [chunks : (&mut str_vec.Vec)]
  [out-arena : arena.Arena]) : unit
  (when (>= out.len 524288) (flush-chunk! out chunks out-arena)))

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

(define (push-byte-directives!
  [out : (&mut buf.ByteBufBuilder)]
  [raw : (& (__tl_dyn-array u8))]
  [start : i64]
  [count : i64]) : unit
  (let
    [i : i64 0]
    [col : i64 0]
    (while (< i count)
      (if (= col 0)
        (push-str! out "    .byte ")
        (push-char! out ','))
      (push-i64! out (cast (array-ref raw (+ start i)) : i64))
      (+= i 1)
      (+= col 1)
      (when (or (= col 16) (= i count)) (push-nl! out) (set! col 0)))))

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

(define (quoted-symbol? [raw : (& str)]) : bool
  (let
    [n : i64 (string.string-length raw)]
    (and
      (> n 2)
      (= (string.string-ref raw 0) '"')
      (= (string.string-ref raw (- n 1)) '"'))))

(define (push-unquoted-sym! [out : (&mut buf.ByteBufBuilder)] [raw : (& str)]) : unit
  (if (quoted-symbol? raw)
    (let
      [n : i64 (string.string-length raw)]
      (for [i (iterator.range 1 (- n 1))]
        (push-byte! out (cast (string.string-ref raw i) : i64))))
    (push-str! out raw)))

(define (mark-symbol-name! [m : (&mut name_map.Map)] [raw : (& str)]) : unit
  (if (quoted-symbol? raw)
    (let
      [u : String (mir_obj.mir-unquote-symbol raw)]
      (name-map-mark! m (& u)))
    (name-map-mark! m raw)))

(define (has-symbol-name? [m : (& name_map.Map)] [raw : (& str)]) : bool
  (if (quoted-symbol? raw)
    (let
      [u : String (mir_obj.mir-unquote-symbol raw)]
      (name-map-has? m (& u)))
    (name-map-has? m raw)))

;; ---- Register, mnemonic and operand formatting ----------------------------
(define (reg-name [reg : i64] [width : i64]) : String
  (cond
    [(or (< reg 0) (> reg 15)) ""]
    [(= width 16) (str_cat.str-cat "%xmm" (string.int->string reg))]
    [(= width 32) (str_cat.str-cat "%ymm" (string.int->string reg))]
    [(= width 64) (str_cat.str-cat "%zmm" (string.int->string reg))]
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
    [(= alu mir_obj.mir-alu-sbb) "sbbq"]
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

(define (mem-text-ext
  [base : i64]
  [idx : i64]
  [scale : i64]
  [disp : i64]
  [sym-name : (& str)]
  [rip-disp : i64]
  [force-zero-disp? : bool]
  [space-rbp? : bool]) : String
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
      (cond
        [(and (= disp 0) (or (= base 4) force-zero-disp?))
          (str_cat.str-cat "0(" bname ")")]
        [(= disp 0) (str_cat.str-cat "(" bname ")")]
        [(and space-rbp? (= base 5))
          (str_cat.str-cat (string.int->string disp) "( " bname ")")]
        [else (str_cat.str-cat (string.int->string disp) "(" bname ")")])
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

(define (mem-text
  [base : i64]
  [idx : i64]
  [scale : i64]
  [disp : i64]
  [sym-name : (& str)]
  [rip-disp : i64]) : String
  (mem-text-ext base idx scale disp sym-name rip-disp false false))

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

;; Opmask register `k` (0..7), or "".
(define (k-name [k : i64]) : String
  (if (and (>= k 0) (< k 8))
    (str_cat.str-cat "%k" (string.int->string k))
    ""))

;; The opmask suffix of vector `width`: "", `{%kN}` or `{%kN}{z}`.
(define (mask-suffix [width : i64]) : String
  (let
    [m : i64 (- width mir_obj.mir-fp-evex-width)]
    (cond
      [(<= m 0) ""]
      [(>= m 8) (str_cat.str-cat "{" (k-name (bit-and m 7)) "}{z}")]
      [else (str_cat.str-cat "{" (k-name m) "}")])))

;; Format a `mir-fp-vec` or `mir-fp-vec-mem` from its table row.
(define (format-vec-instr
  [ins : (& mir_obj.MirInstr)]
  [sym-name : (& str)]
  [rip-disp : i64]) : String
  (let
    [form (& (array-ref forms.vector-forms (mir_obj.mir-vec-row ins)))]
    [width : i64 (cast ins.width : i64)]
    [sig : mir_obj.MirVecSignature
      (mir_obj.mir-vec-signature
        form
        width
        (= (cast ins.cc : i64) mir_obj.mir-fp-vec-mem))]
    [out : String (string.copy (& form.name))]
    ;; Zeroing without an opmask has no spelling.
    (when
      (or (< sig.start 0) (= width (+ mir_obj.mir-fp-evex-width 8)))
      (return ""))
    (for [at (iterator.range 0 sig.count)]
      (let
        [class : char (string.string-ref (& form.signatures) (+ sig.start at))]
        [reg : i64 (mir_obj.mir-vec-operand ins at sig.count)]
        [text : String
          (match class
            ['i'
              (if (and (>= ins.imm 0) (<= ins.imm 255))
                (imm-text ins.imm)
                "")]
            ;; A plain store spells a zero displacement, as every store does.
            ['m'
              (mem-text-ext
                (cast ins.src1 : i64)
                (cast ins.src2 : i64)
                (bit-and (cast ins.scale : i64) 3)
                ins.imm
                sym-name
                rip-disp
                (and (= at 1) (= sig.count 2))
                false)]
            ['k' (k-name reg)]
            ['d' (reg-name reg 4)]
            ['q' (reg-name reg 8)]
            ['x' (reg-name reg 16)]
            ['y' (reg-name reg 32)]
            [_ (reg-name reg 64)])]
        (when (= (string.string-length (& text)) 0) (return ""))
        (set!
          out
          (str_cat.str-cat
            out
            (if (= at 0)
              " "
              ", ")
            text))))
    (str_cat.str-cat out (mask-suffix width))))

;; Format one `mir-op-fp` instruction but a vector table one.
(define (format-fp-instr
  [width : i64]
  [cc : i64]
  [dst : i64]
  [src1 : i64]
  [src2 : i64]
  [scale : i64]
  [flags : i64]
  [imm : i64]
  [sym-name : (& str)]
  [rip-disp : i64]) : String
  (let
    [w48? : bool (or (= width 4) (= width 8))]
    [ss : String
      (if (= width 4)
        "ss"
        "sd")]
    [ps : String
      (if (= width 4)
        "ps"
        "pd")]
    (cond
      [(= cc mir_obj.mir-fp-load)
        (if (and w48? (or (= flags 0) (= flags mir_obj.mir-fp-vec-flag)))
          (line2
            (cond
              [(= flags 0) (str_cat.str-cat "mov" (& ss))]
              [(= width 4) "movups"]
              [else "movdqu"])
            (mem-text src1 src2 scale imm sym-name rip-disp)
            (reg-name dst 16))
          "")]
      [(= cc mir_obj.mir-fp-store)
        (if (and w48? (or (= flags 0) (= flags mir_obj.mir-fp-vec-flag)))
          (line2
            (cond
              [(= flags 0) (str_cat.str-cat "mov" (& ss))]
              [(= width 4) "movups"]
              [else "movdqu"])
            (reg-name src2 16)
            (mem-text-ext src1 dst scale imm sym-name rip-disp true false))
          "")]
      [(= cc mir_obj.mir-fp-mov)
        (cond
          [(and w48? (= flags 0))
            (line2
              (str_cat.str-cat "mova" (& ps))
              (reg-name src1 16)
              (reg-name dst 16))]
          [(and w48? (= flags 1))
            (line2
              (str_cat.str-cat "mov" (& ss))
              (reg-name src1 16)
              (reg-name dst 16))]
          [(and (= width 8) (= flags mir_obj.mir-fp-vec-flag))
            (line2 "movdqa" (reg-name src1 16) (reg-name dst 16))]
          [else ""])]
      [(= cc mir_obj.mir-fp-arith)
        (if (and w48? (= (bit-and flags (bit-not 7)) 0))
          (let
            [kind : i64 (bit-and flags 3)]
            [stem : String
              (cond
                [(= kind 0) "add"]
                [(= kind 1) "sub"]
                [(= kind 2) "mul"]
                [else "div"])]
            [op-text : String (str_cat.str-cat (& stem) (& ss))]
            [rhs : String
              (if (!= (bit-and flags 4) 0)
                (mem-text src1 src2 scale imm sym-name rip-disp)
                (reg-name src1 16))]
            (line2 op-text rhs (reg-name dst 16)))
          "")]
      [(= cc mir_obj.mir-fp-sqrt)
        (if (and w48? (= (bit-and flags (bit-not 1)) 0))
          (let
            [op-text : String (str_cat.str-cat "sqrt" (& ss))]
            [rhs : String
              (if (!= (bit-and flags 1) 0)
                (mem-text src1 src2 scale imm sym-name rip-disp)
                (reg-name src1 16))]
            (line2 op-text rhs (reg-name dst 16)))
          "")]
      [(= cc mir_obj.mir-fp-neg)
        (if (and w48? (= flags 0))
          (line2
            (str_cat.str-cat "xor" (& ps))
            (mem-text src1 src2 scale imm sym-name rip-disp)
            (reg-name dst 16))
          "")]
      [(= cc mir_obj.mir-fp-cmp)
        (if (and w48? (= (bit-and flags (bit-not 1)) 0))
          (let
            [op-text : String (str_cat.str-cat "ucomi" (& ss))]
            [rhs : String
              (if (!= (bit-and flags 1) 0)
                (mem-text src1 src2 scale imm sym-name rip-disp)
                (reg-name src1 16))]
            (line2 op-text rhs (reg-name dst 16)))
          "")]
      [(= cc mir_obj.mir-fp-cvt-ff)
        (if (and w48? (= (bit-and flags (bit-not 1)) 0))
          (let
            [op-text : String
              (if (= width 4)
                "cvtsd2ss"
                "cvtss2sd")]
            [rhs : String
              (if (!= (bit-and flags 1) 0)
                (mem-text src1 src2 scale imm sym-name rip-disp)
                (reg-name src1 16))]
            (line2 op-text rhs (reg-name dst 16)))
          "")]
      [(= cc mir_obj.mir-fp-cvt-i2f)
        (if (and w48? (= (bit-and flags (bit-not 3)) 0))
          (let
            [q? : bool (!= (bit-and flags 1) 0)]
            [op-text : String
              (str_cat.str-cat
                "cvtsi2"
                (& ss)
                (if q?
                  "q"
                  "l"))]
            [rhs : String
              (if (!= (bit-and flags 2) 0)
                (mem-text src1 src2 scale imm sym-name rip-disp)
                (reg-name
                  src1
                  (if q?
                    8
                    4)))]
            (line2 op-text rhs (reg-name dst 16)))
          "")]
      [(= cc mir_obj.mir-fp-cvt-f2i)
        (if (and w48? (= flags 0))
          (line2
            (str_cat.str-cat "cvtt" (& ss) "2siq")
            (reg-name src1 16)
            (reg-name dst 8))
          "")]
      [(= cc mir_obj.mir-fp-g2x)
        (cond
          [(and w48? (= flags 0))
            (line2
              (if (= width 4)
                "movd"
                "movq")
              (reg-name src1 width)
              (reg-name dst 16))]
          [else ""])]
      [(= cc mir_obj.mir-fp-x2g)
        (cond
          [(and w48? (= flags 0))
            (line2
              (if (= width 4)
                "movd"
                "movq")
              (reg-name src1 16)
              (reg-name dst width))]
          [(and (= width 4) (= flags mir_obj.mir-fp-vec-flag))
            (line2 "pmovmskb" (reg-name src1 16) (reg-name dst 4))]
          [else ""])]
      [(= cc mir_obj.mir-fp-logic)
        (if (and w48? (or (= flags 0) (= flags 1)))
          (line2
            (str_cat.str-cat
              (if (= flags 0)
                "xor"
                "and")
              (& ps))
            (reg-name src1 16)
            (reg-name dst 16))
          "")]
      [(= cc mir_obj.mir-fp-minmax)
        (if (and w48? (= (bit-and flags (bit-not 3)) 0))
          (let
            [op-text : String
              (str_cat.str-cat
                (if (!= (bit-and flags 1) 0)
                  "max"
                  "min")
                (& ss))]
            [rhs : String
              (if (!= (bit-and flags 2) 0)
                (mem-text src1 src2 scale imm sym-name rip-disp)
                (reg-name src1 16))]
            (line2 op-text rhs (reg-name dst 16)))
          "")]
      [(= cc mir_obj.mir-fp-cmps)
        (if (and w48? (= flags 0) (>= imm 0) (<= imm 7))
          (let
            [r1 : String (reg-name src1 16)]
            [r0 : String (reg-name dst 16)]
            (if (or
              (= (string.string-length (& r1)) 0)
              (= (string.string-length (& r0)) 0))
              ""
              (str_cat.str-cat "cmp" (& ss) " " (imm-text imm) ", " r1 ", " r0)))
          "")]
      [(= cc mir_obj.mir-fp-bsr)
        (if (or
          (and (= width 8) (= flags 0))
          (and w48? (= flags mir_obj.mir-fp-bsf-flag)))
          (line2
            (cond [(= flags 0) "bsrq"] [(= width 8) "bsfq"] [else "bsfl"])
            (reg-name src1 width)
            (reg-name dst width))
          "")]
      [(= cc mir_obj.mir-fp-bts-ri)
        (if (and (= width 8) (= flags 0) (>= imm 0) (<= imm 63))
          (line2 "btsq" (imm-text imm) (reg-name dst 8))
          "")]
      [else ""])))

;; `text`, a legacy SSE instruction, as its VEX form if `flags` has
;; `mir-vex-flag`. `also` is the destination again, if that is a source too.
(define (vex-text [text : (& str)] [flags : i64] [also : (& str)]) : String
  (cond
    [(or
        (= (bit-and flags mir_obj.mir-vex-flag) 0)
        (= (string.string-length text) 0))
      (string.copy text)]
    [(= (string.string-length also) 0) (str_cat.str-cat "v" text)]
    [else (str_cat.str-cat "v" text ", " also)]))

;; The text of `mir-tls-code` for register `reg`.
(define (tls-text [cc : i64] [flags : i64] [reg : i64] [symbol : (& str)]) : String
  (let
    [store? : bool (or (= cc 4) (= cc 6))]
    [shared? : bool (!= (bit-and flags 4) 0)]
    [win64? : bool (and (< cc 5) (!= (bit-and flags 1) 0))]
    [name : String (reg-name reg 8)]
    [base : String
      (if store?
        "%rax"
        (string.copy (& name)))]
    [word : String
      (str_cat.str-cat
        symbol
        (if shared?
          "@gottpoff(%rip)"
          "@tpoff"))]
    [place : String
      (if win64?
        "%gs:0x28"
        (str_cat.str-cat "%fs:" (& word)))]
    (cond
      [(or
          (string.eq name "")
          (> cc 7)
          (and shared? win64?)
          (and shared? store? (string.eq name "%rax")))
        ""]
      [(= cc 7)
        (str_cat.str-cat
          "movq %fs:0, "
          (& name)
          (if shared?
            "\n    addq "
            "\n    addq $")
          word
          ", "
          (& name))]
      [shared?
        (str_cat.str-cat
          "movq "
          word
          ", "
          (& base)
          "\n    "
          (if store?
            (line2 "movq" name "%fs:(%rax)")
            (line2 "movq" (str_cat.str-cat "%fs:(" base ")") name)))]
      [store? (line2 "movq" name place)]
      [else (line2 "movq" place name)])))

;; The text of `mir-got-code`.
(define (got-text [ins : (& mir_obj.MirInstr)] [symbol : (& str)]) : String
  (let
    [op : i64 (cast ins.op : i64)]
    [name : String (reg-name (cast ins.dst : i64) 8)]
    (str_cat.str-cat
      "movq "
      symbol
      "@GOTPCREL(%rip), "
      (& name)
      (if (or (= op mir_obj.mir-op-load-sym) (= op mir_obj.mir-op-load))
        (str_cat.str-cat "\n    movq (" (& name) "), " (& name))
        ""))))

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
      [(mir_obj.mir-got-access? ins) (got-text ins sym-name)]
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
            (mem-text-ext src1 src2 scale imm sym-name rip-disp false true)
            (reg-name dst w)))]
      [(= opcode mir_obj.mir-op-alu-rr)
        (if (or
          (= cc mir_obj.mir-alu-imul)
          (and
            (or (= cc mir_obj.mir-alu-adc) (= cc mir_obj.mir-alu-sbb))
            (!= width 8)))
          ""
          (line2 (alu-name cc width) (reg-name src1 width) (reg-name dst width)))]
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
        (if (!= cc 0)
          (line2
            (str_cat.str-cat "cmp" (width-suffix width))
            (mem-text src1 src2 scale imm sym-name rip-disp)
            (reg-name dst width))
          (line2
            (str_cat.str-cat "cmp" (width-suffix width))
            (reg-name dst width)
            (mem-text src1 src2 scale imm sym-name rip-disp)))]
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
          (str_cat.str-cat "cmov" (cc-name cc))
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
        (vex-text
          (& (line2 "xorps" (reg-name dst 16) (reg-name dst 16)))
          flags
          (& (reg-name dst 16)))]
      [(= opcode mir_obj.mir-op-store-xmm)
        (vex-text
          (&
            (line2
              "movups"
              (reg-name src2 16)
              (if (and (= src1 4) (= dst mir_obj.mir-no-reg) (= imm 0))
                (string.copy "(%rsp)")
                (mem-text-ext src1 dst scale imm sym-name rip-disp true false))))
          flags
          "")]
      [(= opcode mir_obj.mir-op-load-xmm)
        (vex-text
          (&
            (line2
              "movups"
              (mem-text src1 src2 scale imm sym-name rip-disp)
              (reg-name dst 16)))
          flags
          "")]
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
          [(= cc 3)
            (let
              [load : String (tls-text cc flags 0 "tl_current_arena")]
              (if (string.eq load "")
                ""
                (str_cat.str-cat
                  load
                  "\n    testb $16, 48(%rax)\n    cmovzq 40(%rax), %rax\n    movq 40(%rax), %rax")))]
          [(= cc 4)
            (let
              [store : String (tls-text cc flags src1 "tl_current_arena")]
              [reg : String (reg-name src1 8)]
              (if (= (string.string-length (& store)) 0)
                ""
                (str_cat.str-cat
                  "leaq "
                  (if (!= (bit-and flags 2) 0)
                    "__tl_null_arena"
                    ".L_tl_null_arena")
                  "(%rip), %r11\n    testq "
                  (string.copy (& reg))
                  ", "
                  (string.copy (& reg))
                  "\n    cmovzq %r11, "
                  reg
                  "\n    "
                  store)))]
          [(= cc 6) (tls-text cc flags src2 sym-name)]
          [(or (= cc 5) (= cc 7)) (tls-text cc flags dst sym-name)]
          [(and (= cc mir_obj.mir-sys-load-gs) (mir_obj.mir-load-gs-valid? ins))
            (line2
              "movq"
              (str_cat.str-cat
                "%gs:"
                (if (and (= imm 0) (!= src1 mir_obj.mir-no-reg))
                  ""
                  (string.int->string imm))
                (if (= src1 mir_obj.mir-no-reg)
                  ""
                  (str_cat.str-cat "(" (reg-name src1 8) ")")))
              (reg-name dst 8))]
          [else ""])]
      [(= opcode mir_obj.mir-op-rep-stosq)
        (let
          [quads? : bool (= width 8)]
          [bytes? : bool (= width 1)]
          (cond
            [(and (= cc mir_obj.mir-rep-stos) (or quads? (= width 0)))
              "rep stosq"]
            [(and (= cc mir_obj.mir-rep-stos) bytes?) "rep stosb"]
            [(and (= cc mir_obj.mir-rep-movs) quads?) "rep movsq"]
            [(and (= cc mir_obj.mir-rep-movs) bytes?) "rep movsb"]
            [(and (= cc mir_obj.mir-rep-movs-down) bytes?)
              "std\n    rep movsb\n    cld"]
            [else ""]))]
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
      [(= opcode mir_obj.mir-op-fp)
        (cond
          [(or (= cc mir_obj.mir-fp-vec) (= cc mir_obj.mir-fp-vec-mem))
            (format-vec-instr ins sym-name rip-disp)]
          [(= cc mir_obj.mir-fp-vzeroupper) "vzeroupper"]
          [(mir_obj.mir-sse? ins)
            (vex-text
              (&
                (format-fp-instr
                  width
                  cc
                  dst
                  src1
                  src2
                  scale
                  (bit-and flags (bit-not mir_obj.mir-vex-flag))
                  imm
                  sym-name
                  rip-disp))
              flags
              (&
                (if (mir_obj.mir-fp-dst-source? cc flags)
                  (reg-name dst 16)
                  "")))]
          [else
            (format-fp-instr
              width
              cc
              dst
              src1
              src2
              scale
              flags
              imm
              sym-name
              rip-disp)])]
      [else ""])))

;; ---- Pre-scan of legacy assembly & object-level analysis ------------------
(define (parse-suffix-nonneg [s : (& str)] [prefix : (& str)]) : i64
  (let
    [plen : i64 (string.string-length prefix)]
    [slen : i64 (string.string-length s)]
    (when
      (or (<= slen plen) (not (string.is-string-prefix-at s prefix 0)))
      (return -1))
    (let
      [val : i64 0]
      (for [i (iterator.range plen slen)]
        (let
          [c : char (string.string-ref s i)]
          (unless (and (>= c '0') (<= c '9')) (return -1))
          (set! val (+ (* val 10) (- (cast c : i64) 48)))))
      val)))

(define (parse-prefix-int-before [s : (& str)] [prefix : (& str)] [sep : char]) : i64
  (let
    [plen : i64 (string.string-length prefix)]
    [slen : i64 (string.string-length s)]
    (when
      (or (<= slen (+ plen 1)) (not (string.is-string-prefix-at s prefix 0)))
      (return -1))
    (let
      [val : i64 0]
      [digits : i64 0]
      (for [i (iterator.range plen slen)]
        (let
          [c : char (string.string-ref s i)]
          (cond
            [(and (>= c '0') (<= c '9'))
              (set! val (+ (* val 10) (- (cast c : i64) 48)))
              (+= digits 1)]
            [(and (= c sep) (> digits 0)) (return val)]
            [else (return -1)])))
      -1)))

(defstruct LegacyFacts
  (interned name_map.Map)
  (taken name_map.Map)
  (defined-xdata name_map.Map)
  (cv-fn-count i64)
  (next-seh-end i64)
  (next-xdata-id i64)
  (next-abort-site i64)
  (next-fn-id i64))

(define (analyze-legacy [object-unit : (& mir_obj.MirObjectUnit)]) : LegacyFacts
  (let
    [interned (name_map.new)]
    [taken (name_map.new)]
    [defined-xdata (name_map.new)]
    [cv-fn-count : i64 object-unit.debug.cv-function-ids.len]
    [next-seh-end : i64 0]
    [next-xdata-id : i64 0]
    [next-abort-site : i64 1]
    [next-fn-id : i64 0]
    (let
      [parser (mir_obj.mir-object-new-reader object-unit)]
      [parse-ok : bool
        (match (mir_obj.mir-object-populate-leading! (&mut parser) object-unit)
          [(Ok _) true]
          [(Err _) false])]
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
                (let
                  [ab-n : i64
                    (parse-prefix-int-before nm ".L_tl_abort_site_" '_')]
                  [fn-n : i64 (parse-prefix-int-before nm ".Lf" '_')]
                  (when
                    (>= ab-n next-abort-site)
                    (set! next-abort-site (+ ab-n 1)))
                  (when (>= fn-n next-fn-id) (set! next-fn-id (+ fn-n 1))))
                (when
                  (and
                    object-unit.coff
                    (>= entry.position.section 0)
                    (string.is-string-prefix-at nm "__tl_xdata_" 0))
                  (name-map-mark! (&mut defined-xdata) nm))
                (when
                  object-unit.coff
                  (let
                    [end-n : i64 (parse-suffix-nonneg nm ".L_tl_seh_end_")]
                    [xd-n : i64 (parse-suffix-nonneg nm ".L_tl_xdata_")]
                    (when
                      (>= end-n next-seh-end)
                      (set! next-seh-end (+ end-n 1)))
                    (when
                      (>= xd-n next-xdata-id)
                      (set! next-xdata-id (+ xd-n 1))))))))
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
                      (name-map-mark! (&mut taken) nm))))))))))
    (LegacyFacts
      interned
      taken
      defined-xdata
      cv-fn-count
      next-seh-end
      next-xdata-id
      next-abort-site
      next-fn-id)))

;; ---- Pre-debug & post-debug printing --------------------------------------
(define (print-pre-debug-linux!
  [out : (&mut buf.ByteBufBuilder)]
  [dbg-unit : (& mir_dbg.MirDebugUnit)]) : unit
  (for [i (iterator.range 0 dbg-unit.files.len)]
    (push-str! out "    .file ")
    (push-i64! out (+ i 1))
    (push-char! out ' ')
    (push-quoted-str! out (& (array-ref dbg-unit.files.slots i)))
    (push-nl! out))
  (when
    (!= dbg-unit.dwarf-primary-file 0)
    (push-str! out (& (mir_dbg.mir-debug-dwarf-macros)))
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
    (push-str! out "    .cv_file ")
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
  [is-stmt : (&mut bool)]
  [packed : i64]) : unit
  (let
    [nostmt? : bool (!= (bit-and packed mir_dbg.mir-debug-loc-nostmt) 0)]
    [file : i64 (bit-and (shr packed 40) 0x3fffff)]
    [line : i64 (bit-and (shr packed 16) 0xffffff)]
    [col : i64 (bit-and packed 0xffff)]
    (cond
      [coff
        (when
          (and (> packed 0) (>= function-id 0) (< function-id cv-fn-count))
          (push-str! out "    .cv_loc ")
          (push-i64! out function-id)
          (push-char! out ' ')
          (push-i64! out file)
          (push-char! out ' ')
          (push-i64! out line)
          (push-char! out ' ')
          (push-i64! out col)
          (push-nl! out))]
      [(= packed mir_dbg.mir-debug-loc-home)
        (push-str! out "    .tl_dwarf_home\n")]
      [(< packed -1)
        (let
          [kind : i64 (mir_dbg.mir-debug-marker-kind packed)]
          [id : i64 (mir_dbg.mir-debug-marker-id packed)]
          (cond
            [(= kind mir_dbg.mir-debug-marker-scope-begin)
              (push-str! out "    .tl_dwarf_scope_begin ")]
            [(= kind mir_dbg.mir-debug-marker-scope-end)
              (push-str! out "    .tl_dwarf_scope_end ")]
            [(= kind mir_dbg.mir-debug-marker-var-live)
              (push-str! out "    .tl_dwarf_var_live ")]
            [else (push-str! out "    .tl_dwarf_var_dead ")])
          (push-i64! out id)
          (push-nl! out))]
      [else
        (push-str! out "    .loc ")
        (push-i64! out file)
        (push-char! out ' ')
        (push-i64! out line)
        (push-char! out ' ')
        (push-i64! out col)
        (cond
          [(and nostmt? (deref is-stmt))
            (push-str! out " is_stmt 0")
            (set! (deref is-stmt) false)]
          [(and (not nostmt?) (not (deref is-stmt)))
            (push-str! out " is_stmt 1")
            (set! (deref is-stmt) true)]
          [else unit])
        (push-nl! out)])))

;; The DWARF5 subprogram, formals, scopes and locals of framed function `f`,
;; around its `.cfi_startproc`.
(define (print-frame-start!
  [out : (&mut buf.ByteBufBuilder)]
  [dbg-unit : (& u mir_dbg.MirDebugUnit)]
  [f : (& mir_dbg.MirDebugFn)]) : unit
  (when
    (> f.decl-file 0)
    (push-str! out "    .tl_dwarf_function ")
    (push-i64! out f.decl-file)
    (push-str! out ", ")
    (push-quoted-str! out (& f.decl-name))
    (push-nl! out))
  (push-str! out "    .cfi_startproc\n")
  (for [i (iterator.range f.param-start (+ f.param-start f.param-count))]
    (let
      [p : (& u mir_dbg.MirDebugParam) (& (array-ref dbg-unit.params.slots i))]
      (push-str! out "    .tl_dwarf_parameter ")
      (push-i64! out p.type)
      (push-str! out ", ")
      (push-i64! out p.first)
      (push-str! out ", ")
      (push-i64! out p.second)
      (push-str! out ", ")
      (push-i64! out p.indirect)
      (push-str! out ", ")
      (push-quoted-str! out (& p.name))
      (push-nl! out)))
  (for [i (iterator.range f.scope-start (+ f.scope-start f.scope-count))]
    (let
      [sc : (& u mir_dbg.MirDebugScope) (& (array-ref dbg-unit.scopes.slots i))]
      (push-str! out "    .tl_dwarf_scope ")
      (push-i64! out sc.parent)
      (push-nl! out)))
  (for [i (iterator.range f.var-start (+ f.var-start f.var-count))]
    (let
      [v : (& u mir_dbg.MirDebugVar) (& (array-ref dbg-unit.vars.slots i))]
      (push-str! out "    .tl_dwarf_variable ")
      (push-i64! out v.scope)
      (push-str! out ", ")
      (push-i64! out v.type)
      (push-str! out ", ")
      (push-i64! out v.decl-file)
      (push-str! out ", ")
      (push-i64! out v.decl-line)
      (push-str! out ", ")
      (push-i64! out v.first)
      (push-str! out ", ")
      (push-i64! out v.second)
      (push-str! out ", ")
      (push-i64! out v.indirect)
      (push-str! out ", ")
      (push-quoted-str! out (& v.name))
      (push-nl! out))))

(define (print-loc-rows-through!
  [out : (&mut buf.ByteBufBuilder)]
  [coff : bool]
  [cv-fn-count : i64]
  [is-stmt : (&mut bool)]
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
        is-stmt
        (array-ref dbg-unit.locs.slots (+ st.loc 1)))
      (+= st.loc 2))))

(define (print-debug-before!
  [out : (&mut buf.ByteBufBuilder)]
  [coff : bool]
  [cv-fn-count : i64]
  [is-stmt : (&mut bool)]
  [st : (&mut mir_dbg.MirDebugEmit)]
  [dbg-unit : (& mir_dbg.MirDebugUnit)]
  [rel : i64]) : unit
  (when (< st.fn 0) (return unit))
  (when
    (= st.epilogue 2)
    (push-str! out "    .cfi_def_cfa_register %rbp\n")
    (push-str! out "    .cfi_def_cfa_offset 16\n")
    (set! st.epilogue 0))
  (print-loc-rows-through! out coff cv-fn-count is-stmt st dbg-unit rel))

(define (print-debug-after!
  [out : (&mut buf.ByteBufBuilder)]
  [st : (&mut mir_dbg.MirDebugEmit)]
  [kind : i64]
  [reg : i64]) : unit
  (unless (>= st.fn 0) (return unit))
  (mir_dbg.mir-debug-end-prologue! st kind)
  (cond
    [st.prologue?
      (cond
        [(and (= kind mir_dbg.mir-debug-kind-push) (= st.pushes 0))
          (push-str! out "    .cfi_def_cfa_offset 16\n")
          (push-str! out "    .cfi_offset %rbp, -16\n")
          (set! st.pushes 1)]
        [(= kind mir_dbg.mir-debug-kind-frame)
          (push-str! out "    .cfi_def_cfa_register %rbp\n")]
        [(= kind mir_dbg.mir-debug-kind-push)
          (push-str! out "    .cfi_offset ")
          (push-str! out (& (reg-name reg 8)))
          (push-str! out ", -")
          (push-i64! out (* (+ st.pushes 2) 8))
          (push-nl! out)
          (+= st.pushes 1)]
        [else unit])]
    [(< st.pushes 1) unit]
    [(= kind mir_dbg.mir-debug-kind-free)
      (when st.homes? (push-str! out "    .tl_dwarf_home_end\n"))]
    [(= kind mir_dbg.mir-debug-kind-leave)
      (push-str! out "    .cfi_def_cfa_register %rsp\n")
      (push-str! out "    .cfi_def_cfa_offset 8\n")
      (set! st.epilogue 1)]
    [(and (= st.epilogue 1) (= kind mir_dbg.mir-debug-kind-exit))
      (set! st.epilogue 2)]
    [else unit]))

(define (abort-site-suffix [kind : i64]) : String
  (cond
    [(= kind 1) "bounds"]
    [(= kind 2) "div_zero"]
    [(= kind 4) "shift"]
    [else "panic"]))

(define (print-inline-abort-site!
  [out : (&mut buf.ByteBufBuilder)]
  [fn-sym : (& str)]
  [row : (& mir_obj.MirAbortRow)]
  [site-num : i64]) : unit
  (let
    [suffix : String (abort-site-suffix row.kind)]
    (push-str! out ".L_tl_abort_site_")
    (push-i64! out site-num)
    (push-char! out '_')
    (push-str! out (& suffix))
    (push-str! out ":\n    .tl_abort_row ")
    (push-str! out fn-sym)
    (push-str! out ", .L_tl_abort_site_")
    (push-i64! out site-num)
    (push-char! out '_')
    (push-str! out (& suffix))
    (push-str! out ", ")
    (push-str! out (& row.path))
    (push-str! out ", ")
    (push-quoted-str! out (& row.text))
    (push-str! out ", ")
    (push-i64! out row.loc)
    (push-str! out ", ")
    (push-str! out (& (be_debug.compiler-backend-abort-handler row.kind)))
    (push-nl! out)))

(defstruct Win64UnwindPrintState
  (xdata-names str_map.Map)
  (next-seh-end i64)
  (next-xdata-id i64))

(define (print-win64-unwind-bytes!
  [out : (&mut buf.ByteBufBuilder)]
  [info : (& mir_obj.MirWin64UnwindInfo)]) : unit
  (push-str! out "    .byte 1, ")
  (push-i64! out info.prolog-size)
  (push-str! out ", ")
  (push-i64! out info.slots)
  (push-str! out ", ")
  (push-i64! out info.frame-byte)
  (push-nl! out)
  (for [i (iterator.range 0 info.codes.len)]
    (let
      [c : mir_obj.MirWin64UnwindCode (array-ref info.codes.slots i)]
      (push-str! out "    .byte ")
      (push-i64! out c.offset)
      (push-str! out ", ")
      (push-i64! out c.opcode)
      (when
        (>= c.extra 1)
        (push-str! out ", ")
        (push-i64! out (bit-and c.operand 0xff))
        (push-str! out ", ")
        (push-i64! out (bit-and (shr c.operand 8) 0xff)))
      (when
        (>= c.extra 2)
        (push-str! out ", ")
        (push-i64! out (bit-and (shr c.operand 16) 0xff))
        (push-str! out ", ")
        (push-i64! out (bit-and (shr c.operand 24) 0xff)))
      (cond
        [(= c.kind 0)
          (push-str! out "    # UWOP_PUSH_NONVOL ")
          (push-str! out (& (abi.compiler-abi-register-spelling c.value)))]
        [(= c.kind 1)
          (push-str! out "    # UWOP_ALLOC_SMALL ")
          (push-i64! out c.value)]
        [(= c.kind 4)
          (push-str! out "    # UWOP_SET_FPREG %rbp, ")
          (push-i64! out c.value)]
        [(= c.kind 5)
          (push-str! out "    # UWOP_SAVE_XMM128 %xmm")
          (push-i64! out (shr c.opcode 4))
          (push-str! out ", ")
          (push-i64! out c.value)]
        [(= c.kind 6)
          (push-str! out "    # UWOP_SAVE_XMM128_FAR %xmm")
          (push-i64! out (shr c.opcode 4))
          (push-str! out ", ")
          (push-i64! out c.value)]
        [(= c.kind 7)
          (push-str! out "    # UWOP_SAVE_NONVOL ")
          (push-str!
            out
            (& (abi.compiler-abi-register-spelling (shr c.opcode 4))))
          (push-str! out ", ")
          (push-i64! out c.value)]
        [(= c.kind 8)
          (push-str! out "    # UWOP_SAVE_NONVOL_FAR ")
          (push-str!
            out
            (& (abi.compiler-abi-register-spelling (shr c.opcode 4))))
          (push-str! out ", ")
          (push-i64! out c.value)]
        [else
          (push-str! out "    # UWOP_ALLOC_LARGE ")
          (push-i64! out c.value)])
      (push-nl! out)))
  (cond
    [(= info.slots 0) (push-str! out "    .byte 0, 0, 0, 0\n")]
    [(= (% info.slots 2) 1) (push-str! out "    .byte 0, 0\n")]
    [else unit]))

(define (print-win64-unwind!
  [out : (&mut buf.ByteBufBuilder)]
  [object-unit : (& mir_obj.MirObjectUnit)]
  [fn-unit : (& mir_obj.MirFunctionUnit)]
  [fn-sym : (& str)]
  [seh-start-sym : (& str)]
  [legacy : (& LegacyFacts)]
  [uw : (&mut Win64UnwindPrintState)]) : unit
  (let
    [info (mir_obj.mir-win64-build-unwind object-unit fn-unit)]
    (unless info.valid (return unit))
    (let
      [end-id : i64 uw.next-seh-end]
      [end-label : String
        (str_cat.str-cat ".L_tl_seh_end_" (string.int->string end-id))]
      [comdat? : bool fn-unit.function-section]
      [xdata-name : String ""]
      (+= uw.next-seh-end 1)
      (push-str! out (& end-label))
      (push-str! out ":\n")
      (match (str_map.get-borrowed (& uw.xdata-names) (& info.hex))
        [(LookupFound existing) (set! xdata-name (string.copy existing))]
        [(LookupMissing)
          (if comdat?
            (begin
              (set!
                xdata-name
                (str_cat.str-cat "__tl_xdata_" (string.copy (& info.hex))))
              (unless
                (has-symbol-name? (& legacy.defined-xdata) (& xdata-name))
                (push-str! out "    .pushsection .xdata,\"dr\",discard,")
                (push-str! out (& xdata-name))
                (push-str! out "\n    .globl ")
                (push-str! out (& xdata-name))
                (push-str! out "\n    .p2align 2\n")
                (push-str! out (& xdata-name))
                (push-str! out ":\n")
                (print-win64-unwind-bytes! out (& info))
                (push-str! out "    .popsection\n")))
            (let
              [xid : i64 uw.next-xdata-id]
              (+= uw.next-xdata-id 1)
              (set!
                xdata-name
                (str_cat.str-cat ".L_tl_xdata_" (string.int->string xid)))
              (push-str! out "    .pushsection .xdata,\"dr\"\n    .p2align 2\n")
              (push-str! out (& xdata-name))
              (push-str! out ":\n")
              (print-win64-unwind-bytes! out (& info))
              (push-str! out "    .popsection\n")))
          (str_map.insert-ref!
            (&mut uw.xdata-names)
            (string.copy (& info.hex))
            (string.copy (& xdata-name)))])
      (push-str! out "    .pushsection .pdata,\"dr\"")
      (when comdat? (push-str! out ",associative,") (push-str! out fn-sym))
      (push-str! out "\n    .rva ")
      (push-str! out seh-start-sym)
      (push-str! out ", ")
      (push-str! out (& end-label))
      (push-str! out ", ")
      (push-str! out (& xdata-name))
      (push-str! out "\n    .popsection\n"))))

(define (print-backtrace-row!
  [out : (&mut buf.ByteBufBuilder)]
  [coff : bool]
  [shared-object? : bool]
  [dbg-unit : (& mir_dbg.MirDebugUnit)]
  [st : (& mir_dbg.MirDebugEmit)]
  [fn-idx : i64]
  [fn-sym : (& str)]
  [function-section : bool]
  [cold-section? : bool]) : unit
  (unless (mir_dbg.mir-debug-has-backtrace-row? dbg-unit st.fn) (return unit))
  (let
    [f (& (array-ref dbg-unit.fns.slots st.fn))]
    (if coff
      (push-str! out ".section .rdata$TLBSM,\"dr\"\n")
      (push-str! out ".section tl_backtrace_string_data,\"a\",@progbits\n"))
    (push-str! out ".Lmir_bt_name_")
    (push-i64! out fn-idx)
    (push-str! out ":\n")
    (push-str! out "    .ascii ")
    (push-quoted-str! out (& f.bt-name))
    (push-nl! out)
    (push-str! out ".Lmir_bt_path_")
    (push-i64! out fn-idx)
    (push-str! out ":\n")
    (push-str! out "    .ascii ")
    (push-quoted-str! out (& f.bt-path))
    (push-nl! out)
    (cond
      [(and coff function-section)
        (push-str! out ".section .rdata$TLBTM,\"dr\",associative,")
        (push-str! out fn-sym)
        (push-nl! out)]
      [coff (push-str! out ".section .rdata$TLBTM,\"dr\"\n")]
      [shared-object?
        (push-str!
          out
          "    .section .data.rel.ro.typelisp_backtrace,\"aw\",@progbits\n")]
      [function-section
        (push-str! out ".section tl_backtrace_map_data,\"ao\",@progbits,")
        (push-unquoted-sym! out fn-sym)
        (push-nl! out)]
      [cold-section?
        (push-str!
          out
          ".section tl_backtrace_map_data,\"ao\",@progbits,.text.cold\n")]
      [else
        (push-str!
          out
          ".section tl_backtrace_map_data,\"ao\",@progbits,.text\n")])
    (push-str! out "    .balign 8\n")
    (push-str! out "    .quad ")
    (push-str! out fn-sym)
    (push-nl! out)
    (push-str! out "    .quad .Lmir_fn_end_")
    (push-i64! out fn-idx)
    (push-nl! out)
    (push-str! out "    .quad .Lmir_bt_name_")
    (push-i64! out fn-idx)
    (push-nl! out)
    (push-str! out "    .quad ")
    (push-i64! out (string.string-length (& f.bt-name)))
    (push-nl! out)
    (push-str! out "    .quad .Lmir_bt_path_")
    (push-i64! out fn-idx)
    (push-nl! out)
    (push-str! out "    .quad ")
    (push-i64! out (string.string-length (& f.bt-path)))
    (push-nl! out)
    (push-str! out "    .quad ")
    (push-i64! out f.line)
    (push-nl! out)
    (push-str! out "    .quad ")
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

(define (unique-ir-block-label-name
  [fn-idx : i64]
  [encoded : i64]
  [used : (&mut name_map.Map)]) : String
  (let
    [cold? : bool (= (bit-and encoded 1) 1)]
    [base : String
      (str_cat.str-cat
        ".Lf"
        (string.int->string fn-idx)
        "_"
        (ir_types.compiler-ir-label-text (- (shr encoded 1) 1)))]
    [cand : String
      (if cold?
        (str_cat.str-cat (string.copy (& base)) ".cold")
        (string.copy (& base)))]
    (if (not (name-map-has? used (& cand)))
      (begin
        (name-map-mark! used (& cand))
        cand)
      (let
        [n : i64 2]
        (while true
          (let
            [next : String
              (if cold?
                (str_cat.str-cat
                  (string.copy (& base))
                  "."
                  (string.int->string n)
                  ".cold")
                (str_cat.str-cat
                  (string.copy (& base))
                  "."
                  (string.int->string n)))]
            (unless
              (name-map-has? used (& next))
              (name-map-mark! used (& next))
              (return next))
            (+= n 1)))
        cand))))

(define (print-function-section!
  [out : (&mut buf.ByteBufBuilder)]
  [coff : bool]
  [fn-unit : (& mir_obj.MirFunctionUnit)]
  [cold-section? : bool]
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
    [cold-section? (push-str! out ".section .text.cold,\"ax\",@progbits\n")]
    [(not fn-unit.function-section) (push-str! out ".text\n")]
    [coff
      (mark-symbol-name! interned (& fn-unit.symbol))
      (push-str!
        out
        (if fn-unit.local?
          ".section .text,\"xr\",discard,"
          ".section .text,\"xr\",one_only,"))
      (push-str! out (& fn-unit.symbol))
      (push-nl! out)]
    [else
      (push-str! out ".section \".text.")
      (push-unquoted-sym! out (& fn-unit.symbol))
      (push-str! out "\",\"ax\",@progbits\n")]))

;; Print `ins`, or return false if it has no text: no instruction encodes so.
(define (print-mir-instr!
  [out : (&mut buf.ByteBufBuilder)]
  [ins : (& mir_obj.MirInstr)]
  [object-unit : (& mir_obj.MirObjectUnit)]
  [interned : (&mut name_map.Map)]
  [fmt-arena : arena.Arena]) : bool
  (let
    [opcode : i64 (cast ins.op : i64)]
    (cond
      [(= opcode mir_obj.mir-op-label)
        (let
          [nm (& (array-ref object-unit.fn-syms.slots ins.imm))]
          (mark-symbol-name! interned nm)
          (push-str! out nm)
          (push-str! out ":\n"))]
      [(= opcode mir_obj.mir-op-blk-label) unit]
      [(= opcode mir_obj.mir-op-jcc-local)
        (let
          [fl : i64 (cast ins.flags : i64)]
          [pfx : String
            (cond
              [(= fl 1) ".Lmir_cast_u64_float_"]
              [(= fl 2) ".Lmir_cast_float_u64_"]
              [else ".Lmir_l"])]
          (if (= (cast ins.cc : i64) mir_obj.mir-cc-jmp-local)
            (push-str! out "    jmp ")
            (begin
              (push-str! out "    j")
              (push-str! out (& (raw-cc-name (cast ins.cc : i64))))
              (push-str! out " ")))
          (push-str! out (& pfx))
          (push-i64! out ins.imm)
          (push-nl! out))]
      [(= opcode mir_obj.mir-op-local)
        (let
          [fl : i64 (cast ins.flags : i64)]
          (push-str!
            out
            (cond
              [(= fl 1) ".Lmir_cast_u64_float_"]
              [(= fl 2) ".Lmir_cast_float_u64_"]
              [else ".Lmir_l"]))
          (push-i64! out ins.imm)
          (push-str! out ":\n"))]
      [(= opcode mir_obj.mir-op-call-helper)
        (push-str! out "    call .Lmir_helper_")
        (push-i64! out ins.imm)
        (push-nl! out)]
      [(= opcode mir_obj.mir-op-call-sym)
        (let
          [nm (& (array-ref object-unit.fn-syms.slots ins.imm))]
          (mark-symbol-name! interned nm)
          (push-str! out "    call ")
          (push-str! out nm)
          (push-nl! out))]
      [(= opcode mir_obj.mir-op-jmp-sym)
        (let
          [nm (& (array-ref object-unit.fn-syms.slots ins.imm))]
          (mark-symbol-name! interned nm)
          (push-str! out "    jmp ")
          (push-str! out nm)
          (push-nl! out))]
      [(and
          (= opcode mir_obj.mir-op-sys)
          (= (cast ins.cc : i64) mir_obj.mir-sys-load-gs)
          (not object-unit.coff))
        (return false)]
      [else
        (let
          [sym-idx : i64 (mir_obj.mir-instr-sym ins)]
          [rip-disp : i64
            (if (= (cast ins.src1 : i64) mir_obj.mir-rip-reg)
              (mir_obj.mir-instr-disp (deref ins))
              0)]
          (when
            (>= sym-idx 0)
            (mark-symbol-name!
              interned
              (& (array-ref object-unit.fn-syms.slots sym-idx))))
          (let
            [text : String
              (in-arena
                fmt-arena
                (let
                  [sym-name : String
                    (if (>= sym-idx 0)
                      (string.copy
                        (& (array-ref object-unit.fn-syms.slots sym-idx)))
                      "")]
                  (format-non-layout-instr ins (& sym-name) rip-disp)))]
            (when (string.eq text "") (return false))
            (push-str! out "    ")
            (push-str! out (& text))
            (push-nl! out)))])
    true))

;; Returns the index of the first instruction that has no text, or -1.
(define (print-function!
  [out : (&mut buf.ByteBufBuilder)]
  [object-unit : (& u mir_obj.MirObjectUnit)]
  [fn-idx : i64]
  [fn-unit : (& mir_obj.MirFunctionUnit)]
  [legacy : (& LegacyFacts)]
  [interned : (&mut name_map.Map)]
  [inline-folds : (& i64_vec.Vec)]
  [uw : (&mut Win64UnwindPrintState)]
  [is-stmt : (&mut bool)]
  [fmt : arena.Arena]) : i64
  (let
    [coff : bool object-unit.coff]
    [cold-sec? : bool (mir_obj.mir-function-cold-section? object-unit fn-unit)]
    [cv-fn-count : i64 legacy.cv-fn-count]
    [refused : i64 -1]
    (print-function-section! out coff fn-unit cold-sec? interned)
    (when
      (> fn-unit.align 1)
      (push-str! out "    .balign ")
      (push-i64! out fn-unit.align)
      (push-nl! out))
    (when
      (mir_obj.mir-function-line-0? object-unit fn-unit)
      (push-str! out "    .loc 1 0 0\n"))
    (let
      [helper? : bool (>= fn-unit.helper 0)]
      [fn-sym : String
        (if helper?
          (str_cat.str-cat ".Lmir_helper_" (string.int->string fn-unit.helper))
          (string.copy (& fn-unit.symbol)))]
      [dbg? : bool (>= fn-unit.debug-fn 0)]
      [dst : mir_dbg.MirDebugEmit (mir_dbg.mir-debug-emit-none)]
      [seh? : bool (and coff (>= fn-unit.seh-push-count 0))]
      [seh-start-sym : String (string.copy (& fn-sym))]
      [ri : i64 fn-unit.row-start]
      ;; Emit .globl/.type for the function and its inline folded twins BEFORE
      ;; any arg-entry stub, so `.size "__tl_arg_entry:N"` is immediately
      ;; followed by `<fn-sym>:` and adjacent folded labels.
      (unless
        helper?
        (mark-symbol-name! interned (& fn-sym))
        (when
          (> (string.string-length (& fn-unit.readable-symbol)) 0)
          (push-str! out "#t ")
          (push-str! out (& fn-sym))
          (push-char! out ' ')
          (push-str! out (& fn-unit.readable-symbol))
          (push-nl! out))
        (when
          (not fn-unit.local?)
          (push-str! out ".globl ")
          (push-str! out (& fn-sym))
          (push-nl! out)
          (when
            (and
              (not coff)
              (or
                object-unit.shared-object
                (string.is-string-prefix-at (& fn-sym) "tl_abort_thunk." 0)))
            (push-str! out ".hidden ")
            (push-str! out (& fn-sym))
            (push-nl! out)))
        (unless
          coff
          (push-str! out "    .type ")
          (push-str! out (& fn-sym))
          (push-str! out ",@function\n")))
      (for [fi-pos (iterator.range 0 inline-folds.len)]
        (let
          [fi : i64 (array-ref inline-folds.slots fi-pos)]
          [fu-fold (& (array-ref object-unit.fn-units.slots fi))]
          [fsym (& fu-fold.symbol)]
          (mark-symbol-name! interned fsym)
          (when
            (> (string.string-length (& fu-fold.readable-symbol)) 0)
            (push-str! out "#t ")
            (push-str! out fsym)
            (push-char! out ' ')
            (push-str! out (& fu-fold.readable-symbol))
            (push-nl! out))
          (push-str! out ".globl ")
          (push-str! out fsym)
          (push-nl! out)
          (when
            object-unit.shared-object
            (push-str! out ".hidden ")
            (push-str! out fsym)
            (push-nl! out))
          (unless
            coff
            (push-str! out "    .type ")
            (push-str! out fsym)
            (push-str! out ",@function\n"))))
      (let
        [entry : i64
          (mir_obj.mir-second-entry
            fn-unit
            (& object-unit.fn-block-starts)
            (& object-unit.fn-instrs)
            (& object-unit.fn-syms))]
        (when
          (>= entry 0)
          (let
            [name (& (array-ref object-unit.fn-syms.slots entry))]
            (mark-symbol-name! interned name)
            (unless
              fn-unit.local?
              (push-str! out ".globl ")
              (push-str! out name)
              (push-nl! out)
              (when
                (and (not coff) object-unit.shared-object)
                (push-str! out ".hidden ")
                (push-str! out name)
                (push-nl! out)))
            (unless
              coff
              (push-str! out "    .type ")
              (push-str! out name)
              (push-str! out ",@function\n")))))
      (when
        (> (string.string-length (& fn-unit.entry)) 0)
        (mark-symbol-name! interned (& fn-unit.entry))
        (unless
          coff
          (push-str! out "    .local ")
          (push-str! out (& fn-unit.entry))
          (push-nl! out)
          (push-str! out "    .type ")
          (push-str! out (& fn-unit.entry))
          (push-str! out ",@function\n"))
        (push-str! out (& fn-unit.entry))
        (push-str! out ":\n    movq ")
        (push-str! out (& (reg-name (shr fn-unit.entry-move 4) 8)))
        (push-str! out ", ")
        (push-str! out (& (reg-name (bit-and fn-unit.entry-move 15) 8)))
        (push-nl! out)
        (unless
          coff
          (push-str! out "    .size ")
          (push-str! out (& fn-unit.entry))
          (push-str! out ", . - ")
          (push-str! out (& fn-unit.entry))
          (push-nl! out)))
      (push-str! out (& fn-sym))
      (push-str! out ":\n")
      (for [fi-pos (iterator.range 0 inline-folds.len)]
        (let
          [fi : i64 (array-ref inline-folds.slots fi-pos)]
          [fsym (& (array-ref object-unit.fn-units.slots fi).symbol)]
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
          (when frame? (print-frame-start! out (& object-unit.debug) df))
          (set! dst (mir_dbg.mir-debug-emit-new fn-unit.debug-fn df frame?))
          unit))
      (let
        [bcount : i64 fn-unit.block-count]
        [i-end : i64 (+ fn-unit.instr-start fn-unit.instr-len)]
        [has-tail? : bool (> object-unit.fn-tail.len 0)]
        ;; Pre-intern blk-label symbols in exact pass order (updates `out` and
        ;; `interned` in the outer scratch arena before entering `fmt`).
        (when
          (> bcount 0)
          (for [k (iterator.range fn-unit.instr-start i-end)]
            (let
              [ins : mir_obj.MirInstr (array-ref object-unit.fn-instrs.slots k)]
              (when
                (= (cast ins.op : i64) mir_obj.mir-op-blk-label)
                (let
                  [nm
                    (& (array-ref object-unit.fn-syms.slots (shr ins.imm 20)))]
                  (when
                    (and
                      (not (temporary-name? nm))
                      (not (has-symbol-name? interned nm)))
                    (push-str! out "    .local ")
                    (push-str! out nm)
                    (push-nl! out))
                  (mark-symbol-name! interned nm))))))
        (let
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
            (let
              [used-labels (name_map.new)]
              (for [b (iterator.range 0 bcount)]
                (set! (array-ref block-labels b) ""))
              (for [k (iterator.range fn-unit.instr-start i-end)]
                (let
                  [ins : mir_obj.MirInstr
                    (array-ref object-unit.fn-instrs.slots k)]
                  (when
                    (= (cast ins.op : i64) mir_obj.mir-op-blk-label)
                    (let
                      [target : i64 (bit-and ins.imm 0xfffff)]
                      [nm
                        (&
                          (array-ref object-unit.fn-syms.slots (shr ins.imm 20)))]
                      (name-map-mark! (&mut used-labels) nm)
                      (set! (array-ref block-labels target) (string.copy nm))))))
              ;; Rebound shared-tail blocks.
              (for [b (iterator.range 0 bcount)]
                (let
                  [at : i64 (mir_obj.mir-rebound-anchor object-unit fn-unit b)]
                  (when
                    (and
                      (>= at 0)
                      (=
                        (string.string-length (& (array-ref block-labels b)))
                        0)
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
              ;; IR block label names (`.Lf<fn>_<ir-label>`).
              (when
                (> object-unit.fn-block-labels.len 0)
                (for [b (iterator.range 0 bcount)]
                  (let
                    [idx : i64 (+ fn-unit.block-start b)]
                    (when
                      (and
                        (< idx object-unit.fn-block-labels.len)
                        (=
                          (string.string-length (& (array-ref block-labels b)))
                          0))
                      (let
                        [enc-lbl : i64
                          (array-ref object-unit.fn-block-labels.slots idx)]
                        (when
                          (> enc-lbl 0)
                          (set!
                            (array-ref block-labels b)
                            (unique-ir-block-label-name
                              (+ legacy.next-fn-id fn-idx)
                              enc-lbl
                              (&mut used-labels)))))))))
              ;; Anonymous block labels for remaining jmp/jcc targets.
              (for [k (iterator.range fn-unit.instr-start i-end)]
                (let
                  [ins : mir_obj.MirInstr
                    (array-ref object-unit.fn-instrs.slots k)]
                  [op-code : i64 (cast ins.op : i64)]
                  (when
                    (or
                      (= op-code mir_obj.mir-op-jmp)
                      (= op-code mir_obj.mir-op-jcc))
                    (let
                      [target : i64 ins.imm]
                      (when
                        (=
                          (string.string-length
                            (& (array-ref block-labels target)))
                          0)
                        (set!
                          (array-ref block-labels target)
                          (block-label-name fn-idx target))))))))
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
                (and seh? (> b 0) (= (mir_obj.mir-seh-range fn-unit b) b))
                (set!
                  seh-start-sym
                  (str_cat.str-cat ".Lmir_seh_" (string.int->string fn-idx)))
                (push-str! out (& seh-start-sym))
                (push-str! out ":\n"))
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
                      (push-str! out "    jmp .Lmir_tail_")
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
                        is-stmt
                        (&mut dst)
                        (& object-unit.debug)
                        (- k fn-unit.instr-start)))
                    (when
                      (and
                        (= (+ k 1) hi)
                        (mir_obj.mir-jmp-lands? (& ins) b (& lands)))
                      (continue))
                    (let
                      [op-code : i64 (cast ins.op : i64)]
                      (cond
                        [(= op-code mir_obj.mir-op-jmp)
                          (push-str! out "    jmp ")
                          (push-str! out (& (array-ref block-labels ins.imm)))
                          (push-nl! out)]
                        [(= op-code mir_obj.mir-op-jcc)
                          (push-str! out "    j")
                          (push-str! out (& (raw-cc-name (cast ins.cc : i64))))
                          (push-char! out ' ')
                          (push-str! out (& (array-ref block-labels ins.imm)))
                          (push-nl! out)]
                        [else
                          (unless
                            (print-mir-instr!
                              out
                              (& ins)
                              object-unit
                              interned
                              fmt)
                            (when (< refused 0) (set! refused k)))]))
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
                      (print-inline-abort-site!
                        out
                        (& fn-sym)
                        (& (array-ref object-unit.fn-rows.slots ri))
                        (+ legacy.next-abort-site ri))
                      (+= ri 1)))))))))
      ;; Function end: debug end, Win64 lowered .pdata/.xdata, ELF .size, backtrace.
      (when
        (>= dst.fn 0)
        (push-str! out ".Lmir_fn_end_")
        (push-i64! out fn-idx)
        (push-str! out ":\n")
        (print-loc-rows-through!
          out
          coff
          cv-fn-count
          is-stmt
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
            (when df.frame? (push-str! out "    .cfi_endproc\n")))))
      (when
        seh?
        (print-win64-unwind!
          out
          object-unit
          fn-unit
          (& fn-sym)
          (& seh-start-sym)
          legacy
          uw))
      (unless
        coff
        (unless
          helper?
          (push-str! out "    .size ")
          (push-str! out (& fn-sym))
          (push-str! out ", . - ")
          (push-str! out (& fn-sym))
          (push-nl! out))
        (for [fi-pos (iterator.range 0 inline-folds.len)]
          (let
            [fi : i64 (array-ref inline-folds.slots fi-pos)]
            [fsym (& (array-ref object-unit.fn-units.slots fi).symbol)]
            (push-str! out "    .size ")
            (push-str! out fsym)
            (push-str! out ", . - ")
            (push-str! out fsym)
            (push-nl! out))))
      (when
        (>= dst.fn 0)
        (print-backtrace-row!
          out
          coff
          object-unit.shared-object
          (& object-unit.debug)
          (& dst)
          fn-idx
          (& fn-sym)
          fn-unit.function-section
          cold-sec?)))
    refused))

;; Returns what `print-function!` does.
(define (print-all-functions!
  [out : (&mut buf.ByteBufBuilder)]
  [chunks : (&mut str_vec.Vec)]
  [out-arena : arena.Arena]
  [object-unit : (& u mir_obj.MirObjectUnit)]
  [legacy : (& LegacyFacts)]
  [interned : (&mut name_map.Map)]) : i64
  (let
    [refused : i64 -1]
    [n : i64 object-unit.fn-units.len]
    [folds? : bool (> object-unit.fn-fold.len 0)]
    [is-fold : (__tl_dyn-array bool) (__tl_make-array bool n)]
    [inline-folds : (__tl_dyn-array i64_vec.Vec)
      (__tl_make-array i64_vec.Vec n)]
    [uw : Win64UnwindPrintState
      (Win64UnwindPrintState
        (str_map.new)
        legacy.next-seh-end
        legacy.next-xdata-id)]
    (when
      (> object-unit.fn-rows.len 0)
      (let
        [fsec-rows? : bool false]
        (for [i (iterator.range 0 n)]
          (let
            [fu (& (array-ref object-unit.fn-units.slots i))]
            (when
              (and fu.function-section (> fu.row-count 0))
              (set! fsec-rows? true)
              (break))))
        (push-str!
          out
          (&
            (be_debug.compiler-backend-abort-table-prefix
              (if object-unit.coff
                (be_state.CompilerBackendTarget.Windows)
                (be_state.CompilerBackendTarget.Linux))
              fsec-rows?
              object-unit.shared-object)))))
    (for [i (iterator.range 0 n)]
      (set! (array-ref inline-folds i) (i64_vec.new)))
    ;; Pre-classify folded functions matching `mir-emit-all-functions-tracked!`.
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
            (i64_vec.push-ref! (&mut (array-ref inline-folds into)) i))
          unit)))
    ;; Pass 0: warm, Pass 1: cold, Pass 2: anonymous helpers.
    (with
      ([fmt (arena.make) arena.destroy-safe!])
      (let
        [is-stmt : bool true]
        (for [pass (iterator.range 0 3)]
          (for [i (iterator.range 0 n)]
            (when (array-ref is-fold i) (continue))
            (let
              [fu : (& u mir_obj.MirFunctionUnit)
                (& (array-ref object-unit.fn-units.slots i))]
              [bucket : i64 (cond [(>= fu.helper 0) 2] [fu.cold? 1] [else 0])]
              (when
                (= bucket pass)
                (let
                  [phase (arena.phase fmt)]
                  [at : i64
                    (print-function!
                      out
                      object-unit
                      i
                      fu
                      legacy
                      interned
                      (& (array-ref inline-folds i))
                      (&mut uw)
                      (&mut is-stmt)
                      fmt)]
                  (when (< refused 0) (set! refused at))
                  (arena.rewind-safe! phase))
                (maybe-flush-chunk! out chunks out-arena)))))))
    refused))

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
    [(= width 1) "    .byte "]
    [(= width 2) "    .short "]
    [(= width 4) "    .long "]
    [else "    .quad "]))

(define (print-data-section!
  [out : (&mut buf.ByteBufBuilder)]
  [coff : bool]
  [section : (& mir_obj.MirSectionSpec)]
  [interned : (&mut name_map.Map)]) : unit
  (match section
    [(NoSection) unit]
    [(Text) (push-str! out ".text\n")]
    [(Data) (push-str! out ".data\n")]
    [(Bss)
      (if coff
        (push-str! out ".section .bss,\"bw\"\n")
        (push-str! out ".section .bss\n"))]
    [(Rodata)
      (if coff
        (push-str! out ".section .rdata,\"dr\"\n")
        (push-str! out ".section .rodata\n"))]
    [(ElfSectionedText symbol)
      (push-str! out ".section \".text.")
      (push-unquoted-sym! out symbol)
      (push-str! out "\",\"ax\",@progbits\n")]
    [(ElfSectionedRodata symbol)
      (push-str! out ".section \".rodata.")
      (push-unquoted-sym! out symbol)
      (push-str! out "\",\"a\",@progbits\n")]
    [(ElfSectionedData symbol)
      (push-str! out ".section \".data.")
      (push-unquoted-sym! out symbol)
      (push-str! out "\",\"aw\",@progbits\n")]
    [(ElfSectionedBss symbol)
      (push-str! out ".section \".bss.")
      (push-unquoted-sym! out symbol)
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
      (push-nl! out)]
    [(CoffComdatText key)
      (mark-symbol-name! interned key)
      (push-str! out ".section .text,\"xr\",one_only,")
      (push-str! out key)
      (push-nl! out)]
    [(Named name ty flags link)
      (push-str! out ".section ")
      (push-str! out name)
      (push-str! out ",\"")
      (if coff
        (push-str!
          out
          (if (= flags 0)
            "dr"
            "dw"))
        (begin
          (push-char! out 'a')
          (when (!= (bit-and flags 1) 0) (push-char! out 'w'))
          (when (!= (bit-and flags 128) 0) (push-char! out 'o'))
          (when (!= (bit-and flags 1024) 0) (push-char! out 'T'))))
      (push-char! out '"')
      (unless
        coff
        (push-str!
          out
          (cond
            [(= ty 8) ",@nobits"]
            [(= ty 14) ",@init_array"]
            [else ",@progbits"])))
      (when
        (> (string.string-length link) 0)
        (push-str!
          out
          (if coff
            ",discard,"
            ","))
        (push-str! out link))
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
          (push-str! out "    .balign ")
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
          (push-nl! out)
          (when
            object-unit.shared-object
            (push-str! out ".hidden ")
            (push-str! out name)
            (push-nl! out))]
        [(Weak name)
          (mark-symbol-name! interned name)
          (push-str! out ".weak ")
          (push-str! out name)
          (push-nl! out)]
        [(Hidden name)
          (mark-symbol-name! interned name)
          (push-str! out ".hidden ")
          (push-str! out name)
          (push-nl! out)]
        [(Extern name)
          (push-str! out ".extern ")
          (push-str! out name)
          (push-nl! out)]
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
          (if (= data-unit.optional-tier 2)
            (let
              [pos : i64 0]
              (while (< pos len)
                (let
                  [rem : i64 (- len pos)]
                  [chunk : i64
                    (if (> rem 256)
                      256
                      rem)]
                  (push-str! out "    .ascii ")
                  (push-quoted-bytes!
                    out
                    (& object-unit.raw-bytes.slots)
                    (+ start pos)
                    chunk)
                  (push-nl! out)
                  (+= pos chunk))))
            (push-byte-directives!
              out
              (& object-unit.raw-bytes.slots)
              start
              len))]
        [(Zero size)
          (push-str! out "    .zero ")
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
          (push-nl! out)]
        [(WordDiff name base width)
          (mark-symbol-name! interned name)
          (mark-symbol-name! interned base)
          (push-str! out (& (word-directive width)))
          (push-str! out name)
          (push-str! out " - ")
          (push-str! out base)
          (push-nl! out)]))))

(define (print-all-data!
  [out : (&mut buf.ByteBufBuilder)]
  [chunks : (&mut str_vec.Vec)]
  [out-arena : arena.Arena]
  [object-unit : (& mir_obj.MirObjectUnit)]
  [interned : (&mut name_map.Map)]) : unit
  (let
    [count : i64 object-unit.units.len]
    [coff : bool object-unit.coff]
    (if (not object-unit.prune-optional-literals)
      (for [i (iterator.range 0 count)]
        (when
          (>= (array-ref object-unit.units.slots i).optional-tier 0)
          (print-data-unit!
            out
            coff
            object-unit
            (& (array-ref object-unit.units.slots i))
            interned)
          (maybe-flush-chunk! out chunks out-arena)))
      (begin
        ;; Tier 0: root static data (always emitted).
        (for [i (iterator.range 0 count)]
          (let
            [entry (& (array-ref object-unit.units.slots i))]
            (when
              (= entry.optional-tier 0)
              (print-data-unit! out coff object-unit entry interned)
              (maybe-flush-chunk! out chunks out-arena))))
        ;; Tier 1: live optional string descriptors.
        (for [i (iterator.range 0 count)]
          (let
            [entry (& (array-ref object-unit.units.slots i))]
            (when
              (and
                (= entry.optional-tier 1)
                (data-unit-referenced? interned object-unit entry))
              (print-data-unit! out coff object-unit entry interned)
              (maybe-flush-chunk! out chunks out-arena))))
        ;; Tier 2: live optional string literal byte units.
        (for [i (iterator.range 0 count)]
          (let
            [entry (& (array-ref object-unit.units.slots i))]
            (when
              (and
                (= entry.optional-tier 2)
                (data-unit-referenced? interned object-unit entry))
              (print-data-unit! out coff object-unit entry interned)
              (maybe-flush-chunk! out chunks out-arena))))))))

;; ---- Top-level entry point ------------------------------------------------
;; Print `object-unit` to deterministic AT&T assembly chunks mirroring
;; `mir-object-populate-reader!`: pre-debug -> leading data -> legacy-asm ->
;; MIR functions (warm, cold, helpers) -> post-debug -> 3-tier pruned data
;; units.
;; Printer temporaries live in a short-lived scratch arena; only flushed
;; 512 KiB chunks and the returned `TextBuf` enter the caller arena.
;; An instruction that has no encoding has no text either: an error, as for an
;; object.
(define (mir-object-unit-print-asm-buf
  [object-unit : (& u mir_obj.MirObjectUnit)]) : be_state.ResultCompilerBackendBuffer
  (let
    [refused : i64 -1]
    [caller-arena : arena.Arena (arena.current)]
    [chunks : str_vec.Vec (str_vec.new)]
    [print-arena : arena.Arena (arena.make)]
    (unsafe
      ;; lint-allow: raw-arena-op
      (arena.set! print-arena))
    (let
      [legacy-len : i64 (string.string-length (& object-unit.legacy-asm))]
      [out (buf.byte-buf-builder-with-capacity 1048576)]
      [legacy (analyze-legacy object-unit)]
      [interned (name_map.new)]
      ;; Seed `interned` from `legacy.interned` for 3-tier pruning & blk-label.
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
          unit))
      ;; 1. Pre-debug directives.
      (if object-unit.coff
        (print-pre-debug-windows! (&mut out) (& object-unit.debug))
        (print-pre-debug-linux! (&mut out) (& object-unit.debug)))
      ;; 2. Leading data units, then the verbatim legacy assembly.
      (for [i (iterator.range 0 object-unit.units.len)]
        (when
          (< (array-ref object-unit.units.slots i).optional-tier 0)
          (print-data-unit!
            (&mut out)
            object-unit.coff
            object-unit
            (& (array-ref object-unit.units.slots i))
            (&mut interned))
          (maybe-flush-chunk! (&mut out) (&mut chunks) caller-arena)))
      (when
        (> legacy-len 0)
        (flush-chunk! (&mut out) (&mut chunks) caller-arena)
        (unsafe
          ;; lint-allow: raw-arena-op
          (arena.set! caller-arena))
        (str_vec.push-ref!
          (&mut chunks)
          (string.copy (& object-unit.legacy-asm)))
        (unsafe
          ;; lint-allow: raw-arena-op
          (arena.set! print-arena))
        (unless
          (=
            (string.string-ref (& object-unit.legacy-asm) (- legacy-len 1))
            '\n')
          (push-nl! (&mut out))))
      ;; 3. MIR functions (pass 0 warm, pass 1 cold, pass 2 helpers).
      (set!
        refused
        (print-all-functions!
          (&mut out)
          (&mut chunks)
          caller-arena
          object-unit
          (& legacy)
          (&mut interned)))
      ;; 4. Post-debug directives (Windows CodeView checksums).
      (when
        object-unit.coff
        (print-post-debug-windows! (&mut out) (& object-unit.debug)))
      ;; 5. Static data units (with optional 3-tier pruning).
      (print-all-data!
        (&mut out)
        (&mut chunks)
        caller-arena
        object-unit
        (&mut interned))
      (flush-chunk! (&mut out) (&mut chunks) caller-arena))
    (unsafe
      ;; lint-allow: raw-arena-op
      (arena.set! caller-arena))
    (arena.destroy-safe! print-arena)
    (when
      (>= refused 0)
      (let
        [op : i64
          (cast (array-ref object-unit.fn-instrs.slots refused).op : i64)]
        (return
          (Err
            (box
              (compiler_diagnostic.compiler-diagnostic-at-start
                ""
                (if (= op mir_obj.mir-op-sys)
                  "mir: unencodable symbol access"
                  (str_cat.str-cat
                    "mir: unencodable instruction opcode "
                    (string.int->string op)))))))))
    (let
      [tb : text_buf.TextBuf (text_buf.empty)]
      (for [i (iterator.range 0 chunks.len)]
        (set! tb (text_buf.append tb (replace! (array-ref chunks.slots i) ""))))
      (Ok tb))))

;; The assembly of a unit that an object was made of, so it has text.
(define (mir-object-unit-print-asm [object-unit : (& u mir_obj.MirObjectUnit)]) : String
  (let
    [caller-arena : arena.Arena (arena.current)]
    (with
      ([tmp (arena.make) arena.destroy-safe!])
      (let
        [rendered : String
          (in-arena
            tmp
            (match (mir-object-unit-print-asm-buf object-unit)
              [(Ok output) (text_buf.render output)]
              [(Err diagnostic) (io.panic (deref diagnostic).message)]))]
        (in-arena caller-arena (string.copy (& rendered)))))))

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

;; The archive-member form of `mir-object-unit-assemble-verified`. The printed
;; text has no build reference, so the check compares the object without one.
(define (mir-object-unit-assemble-member-verified
  [object-unit : (& u mir_obj.MirObjectUnit)]
  [line-tables? : bool]
  [build-ref : (& str)]) : archive.ResultObject
  (when
    (mir-verify-print-enabled?)
    (let
      [_checked (try (mir-object-unit-assemble-verified object-unit true))]
      unit))
  (mir_obj.mir-object-unit-assemble-member
    object-unit
    true
    line-tables?
    build-ref))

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