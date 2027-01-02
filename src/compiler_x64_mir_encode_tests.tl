;; The direct MIR encoder (`mir_obj.mir-encode-instr!`) must stay
;; byte-identical to the AT&T text encoder. Every non-branch MIR opcode form is
;; rendered as the text the MIR path once emitted and encoded both ways.
(import compiler_abi as abi)
(import compiler_x64_encode as x64)
(import compiler_x64_encode_bytes as enc)
(import compiler_x64_encode_vector_forms as forms)
(import compiler_x64_mir_object as mir_obj)
(import compiler_x64_mir_print as mir_print)
(import stdlib.arena)
(import stdlib.byte_buf_core)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.test)
(import stdlib.text_buf)

;; Labels, direct branches and calls go through the layout, not the encoder.
(define (layout-opcode? [opcode : i64]) : bool
  (or
    (= opcode mir_obj.mir-op-jmp)
    (= opcode mir_obj.mir-op-jcc)
    (= opcode mir_obj.mir-op-call-sym)
    (= opcode mir_obj.mir-op-call-helper)
    (= opcode mir_obj.mir-op-jmp-sym)
    (= opcode mir_obj.mir-op-label)
    (= opcode mir_obj.mir-op-blk-label)
    (= opcode mir_obj.mir-op-jcc-local)
    (= opcode mir_obj.mir-op-local)))

(define (intent-tag [intent : (& enc.X64RelocationIntent)]) : i64
  (match intent
    [(Absolute) 0]
    [(SignedAbsolute) 1]
    [(PcRelative) 2]
    [(BranchRelative) 3]))

(define (pack [disp : i64] [val : i64]) : i64
  (+ (shl disp 32) (bit-and val 0xffffffff)))

;; Encode one form both ways and describe a mismatch; `accepted` counts the
;; forms the text encoder accepts.
(define (check-form!
  [ins : mir_obj.MirInstr]
  [scratch : arena.Arena]
  [accepted : (&mut i64)]) : String
  (let
    [line : String (mir_print.format-non-layout-instr (& ins) "sym" 0)]
    ;; A form the printer cannot spell must not encode either.
    (when
      (= (string.string-length (& line)) 0)
      (let
        [code (mir_obj.mir-code-new)]
        (mir_obj.mir-encode-instr! (&mut code) (& ins))
        (return
          (if code.valid
            "encodes without text: an unprintable form\n"
            ""))))
    (let
      [code (mir_obj.mir-code-new)]
      [out (byte_buf_core.byte-buf-builder-new)]
      [text-ok : bool false]
      [same : bool false]
      (mir_obj.mir-encode-instr! (&mut code) (& ins))
      (match (x64.x64-encode-instruction! (&mut out) (& line) (Near) scratch)
        [(Err _) (set! same (not code.valid))]
        [(Ok encoded)
          (set! text-ok true)
          (set!
            same
            (and
              code.valid
              (= code.len out.len)
              (if (= encoded.fixup-count 0)
                (= code.fixup-at -1)
                (and
                  (= encoded.fixup-count 1)
                  (= code.fixup-at (array-ref encoded.fixups 0).field-offset)
                  (= (array-ref encoded.fixups 0).instruction-end code.len)
                  (=
                    (intent-tag (& code.fixup))
                    (intent-tag (& (array-ref encoded.fixups 0).intent)))))))
          (let
            [i : i64 0]
            (while (and same (< i code.len))
              (unless
                (= (array-ref code.bytes i) (array-ref out.slots i))
                (set! same false))
              (+= i 1)))])
      (when text-ok (set! (deref accepted) (+ (deref accepted) 1)))
      (if same
        ""
        (str_cat.str-cat
          (if text-ok
            "differs: "
            "text rejects: ")
          line
          "\n")))))

(test
  x64-mir-direct-encoder-matches-text-encoder
  (let
    [scratch (arena.make)]
    [widths : (Array i64 4) (array 1 2 4 8)]
    [regs : (Array (Array i64 3) 8)
      (array
        (array 0 1 2)
        (array 4 5 6)
        (array 7 12 13)
        (array 8 4 5)
        (array 13 0 12)
        (array 15 7 255)
        (array 1 mir_obj.mir-rip-reg 255)
        (array 255 mir_obj.mir-rip-reg 9))]
    [imms : (Array i64 18)
      (array
        0
        1
        -1
        127
        128
        -128
        -129
        255
        65535
        2147483647
        2147483648
        -2147483648
        4294967295
        4294967296
        0x123456789a
        (pack 8 -1)
        (pack -16 200)
        (pack 4096 0x12345678))]
    [accepted : i64 0]
    [failures : i64 0]
    [report : String ""]
    (for [opcode (iterator.range 0 mir_obj.mir-op-count)]
      (unless
        (layout-opcode? opcode)
        (let
          [before : i64 accepted]
          [cc-count : i64
            (cond
              [(= opcode mir_obj.mir-op-alu-rm) 7]
              [(= opcode mir_obj.mir-op-alu-rr) 8]
              [(or
                  (= opcode mir_obj.mir-op-alu-ri)
                  (= opcode mir_obj.mir-op-alu-rm-sym)
                  (= opcode mir_obj.mir-op-alu-mi)
                  (= opcode mir_obj.mir-op-alu-mr))
                6]
              [(= opcode mir_obj.mir-op-muldiv) 5]
              [(= opcode mir_obj.mir-op-sys) (+ mir_obj.mir-sys-load-gs 1)]
              ;; `mir-rep-movs-down` is more than one line.
              [(= opcode mir_obj.mir-op-rep-stosq) mir_obj.mir-rep-movs-down]
              [(= opcode mir_obj.mir-op-atomic) 4]
              [(= opcode mir_obj.mir-op-fp) mir_obj.mir-fp-count]
              [(or
                  (= opcode mir_obj.mir-op-shift-imm)
                  (= opcode mir_obj.mir-op-shift-cl))
                4]
              [(or
                  (= opcode mir_obj.mir-op-setcc)
                  (= opcode mir_obj.mir-op-cmovcc))
                16]
              [else 1])]
          (for [w (iterator.range 0 4)]
            (for [cc (iterator.range 0 cc-count)]
              (for [r (iterator.range 0 8)]
                (for [k (iterator.range 0 18)]
                  (for [variant (iterator.range 0 4)]
                    (let
                      [triple (array-ref regs r)]
                      [ins
                        (mir_obj.MirInstr
                          (cast opcode : u8)
                          (cast (array-ref widths w) : u8)
                          (cast cc : u8)
                          (cast (array-ref triple 0) : u8)
                          (cast (array-ref triple 1) : u8)
                          (cast (array-ref triple 2) : u8)
                          (cast
                            (if (< variant 2)
                              0
                              3)
                            : u8)
                          (cast (% variant 2) : u8)
                          (array-ref imms k))]
                      (when
                        (and
                          (< failures 12)
                          ;; A thread-local's code is `mir-tls-code`.
                          (not (mir_obj.mir-thread-local? (& ins))))
                        (let
                          [failure (check-form! ins scratch (&mut accepted))]
                          (when
                            (> (string.string-length (& failure)) 0)
                            (+= failures 1)
                            (set! report (str_cat.str-cat report failure)))))))))))
          ;; A form the text encoder never accepts would hide drift.
          (when
            (= accepted before)
            (+= failures 1)
            (set!
              report
              (str_cat.str-cat
                report
                "no accepted form for opcode "
                (string.int->string opcode)
                "\n"))))))
    (arena.destroy-safe! scratch)
    (test.assert-i64-eq failures 0 report)))

(define (direct-valid? [ins : mir_obj.MirInstr]) : bool
  (let
    [code (mir_obj.mir-code-new)]
    (mir_obj.mir-encode-instr! (&mut code) (& ins))
    code.valid))

(test
  x64-mir-direct-encoder-rejects-wide-register-numbers
  ;; Register fields above 15 have no legacy encoding; the direct encoder
  ;; fails instead of masking them into another register.
  (let
    [mov-rr (cast mir_obj.mir-op-mov-rr : u8)]
    [load (cast mir_obj.mir-op-load : u8)]
    [store (cast mir_obj.mir-op-store-r : u8)]
    [push (cast mir_obj.mir-op-push-r : u8)]
    [no-reg (cast mir_obj.mir-no-reg : u8)]
    (test.assert-true
      (direct-valid? (mir_obj.MirInstr mov-rr 8 0 3 15 0 0 0 0))
      "mov %r15, %rbx encodes")
    (test.assert-false
      (direct-valid? (mir_obj.MirInstr mov-rr 8 0 16 1 0 0 0 0))
      "mov dst 16")
    (test.assert-false
      (direct-valid? (mir_obj.MirInstr mov-rr 8 0 1 16 0 0 0 0))
      "mov src 16")
    (test.assert-false
      (direct-valid? (mir_obj.MirInstr load 8 0 20 1 no-reg 0 0 8))
      "load dst 20")
    (test.assert-false
      (direct-valid? (mir_obj.MirInstr load 8 0 1 20 no-reg 0 0 8))
      "load base 20")
    (test.assert-false
      (direct-valid? (mir_obj.MirInstr load 8 0 1 2 17 0 0 8))
      "load index 17")
    (test.assert-false
      (direct-valid? (mir_obj.MirInstr store 8 0 no-reg 1 18 0 0 8))
      "store source 18")
    (test.assert-false
      (direct-valid? (mir_obj.MirInstr push 8 0 0 16 0 0 0 0))
      "push 16")))

(define (bt-ins [mask : i64] [count : i64] [imm : i64]) : mir_obj.MirInstr
  (mir_obj.MirInstr
    (cast mir_obj.mir-op-bt : u8)
    8
    0
    (cast mask : u8)
    (cast count : u8)
    0
    0
    0
    imm))

(define (bt-bytes-ok
  [ins : mir_obj.MirInstr]
  [exp : (& (Array i64 8))]
  [n : i64]
  [what : String]) : unit
  (let
    [c (mir_obj.mir-code-new)]
    (mir_obj.mir-encode-instr! (&mut c) (& ins))
    (test.assert-true c.valid (string.copy (& what)))
    (test.assert-i64-eq c.len n (string.copy (& what)))
    (for [i (iterator.range 0 n)]
      (test.assert-i64-eq
        (cast (array-ref c.bytes i) : i64)
        (array-ref exp i)
        (string.copy (& what))))))

(test
  x64-mir-bt-low-high-registers-and-imm8-encodings
  (bt-bytes-ok
    (bt-ins 7 0 0)
    (& (array 0x48 0x0f 0xa3 0xc7 0 0 0 0))
    4
    "bt %rax, %rdi")
  (bt-bytes-ok
    (bt-ins 7 8 0)
    (& (array 0x4c 0x0f 0xa3 0xc7 0 0 0 0))
    4
    "bt %r8, %rdi (REX.R)")
  (bt-bytes-ok
    (bt-ins 15 0 0)
    (& (array 0x49 0x0f 0xa3 0xc7 0 0 0 0))
    4
    "bt %rax, %r15 (REX.B)")
  (bt-bytes-ok
    (bt-ins 12 13 0)
    (& (array 0x4d 0x0f 0xa3 0xec 0 0 0 0))
    4
    "bt %r13, %r12 (REX.R/REX.B)")
  (bt-bytes-ok
    (bt-ins 5 12 0)
    (& (array 0x4c 0x0f 0xa3 0xe5 0 0 0 0))
    4
    "bt %r12, %rbp")
  (bt-bytes-ok
    (bt-ins 4 13 0)
    (& (array 0x4c 0x0f 0xa3 0xec 0 0 0 0))
    4
    "bt %r13, %rsp")
  (bt-bytes-ok
    (bt-ins 7 255 5)
    (& (array 0x48 0x0f 0xba 0xe7 0x05 0 0 0))
    5
    "bt $5, %rdi")
  (bt-bytes-ok
    (bt-ins 12 255 63)
    (& (array 0x49 0x0f 0xba 0xe4 0x3f 0 0 0))
    5
    "bt $63, %r12 (REX.B)")
  (bt-bytes-ok
    (bt-ins 4 255 0)
    (& (array 0x48 0x0f 0xba 0xe4 0x00 0 0 0))
    5
    "bt $0, %rsp")
  (bt-bytes-ok
    (bt-ins 13 255 5)
    (& (array 0x49 0x0f 0xba 0xe5 0x05 0 0 0))
    5
    "bt $5, %r13 (REX.B)")
  (let
    [ins (bt-ins 7 8 0)]
    (set! ins.width 4)
    (bt-bytes-ok ins (& (array 0x44 0x0f 0xa3 0xc7 0 0 0 0)) 4 "btl %r8d, %edi"))
  (test.assert-false (direct-valid? (bt-ins 7 255 256)) "bt imm8 rejects 256")
  (test.assert-false (direct-valid? (bt-ins 16 0 0)) "bt rejects mask 16")
  (test.assert-false (direct-valid? (bt-ins 7 16 0)) "bt rejects count 16"))

(test
  x64-mir-indirect-call-and-sys-encodings
  (let
    [no-reg (cast mir_obj.mir-no-reg : u8)]
    (bt-bytes-ok
      (mir_obj.MirInstr (cast mir_obj.mir-op-call-r : u8) 0 0 0 0 0 0 0 0)
      (& (array 0xff 0xd0 0 0 0 0 0 0))
      2
      "call *%rax")
    (bt-bytes-ok
      (mir_obj.MirInstr (cast mir_obj.mir-op-call-r : u8) 0 0 0 11 0 0 0 0)
      (& (array 0x41 0xff 0xd3 0 0 0 0 0))
      3
      "call *%r11")
    (bt-bytes-ok
      (mir_obj.MirInstr (cast mir_obj.mir-op-call-m : u8) 8 0 0 11 no-reg 0 0 0)
      (& (array 0x41 0xff 0x13 0 0 0 0 0))
      3
      "call *(%r11)")
    (bt-bytes-ok
      (mir_obj.MirInstr (cast mir_obj.mir-op-call-m : u8) 8 0 0 5 no-reg 0 0 8)
      (& (array 0xff 0x55 0x08 0 0 0 0 0))
      3
      "call *8(%rbp)")
    (bt-bytes-ok
      (mir_obj.MirInstr (cast mir_obj.mir-op-sys : u8) 0 0 0 0 0 0 0 0)
      (& (array 0x0f 0x05 0 0 0 0 0 0))
      2
      "syscall")
    (bt-bytes-ok
      (mir_obj.MirInstr (cast mir_obj.mir-op-sys : u8) 0 1 0 0 0 0 0 0)
      (& (array 0x0f 0xa2 0 0 0 0 0 0))
      2
      "cpuid")
    (bt-bytes-ok
      (mir_obj.MirInstr (cast mir_obj.mir-op-sys : u8) 0 2 0 0 0 0 0 0)
      (& (array 0x0f 0x01 0xd0 0 0 0 0 0))
      3
      "xgetbv")
    (test.assert-false
      (direct-valid?
        (mir_obj.MirInstr (cast mir_obj.mir-op-call-r : u8) 0 0 0 16 0 0 0 0))
      "call-r rejects reg 16")
    (test.assert-false
      (direct-valid?
        (mir_obj.MirInstr (cast mir_obj.mir-op-sys : u8) 0 3 0 0 0 0 0 0))
      "sys rejects unknown cc 3")))

(define (load-gs [dst : i64] [offset : i64] [imm : i64]) : mir_obj.MirInstr
  (mir_obj.MirInstr
    (cast mir_obj.mir-op-sys : u8)
    8
    (cast mir_obj.mir-sys-load-gs : u8)
    (cast dst : u8)
    (cast offset : u8)
    (cast mir_obj.mir-no-reg : u8)
    0
    1
    imm))

;; Whether `ins` alone makes an object. The printer has a text just then.
(define (emits? [ins : mir_obj.MirInstr] [coff? : bool]) : bool
  (let
    [sink (mir_obj.mir-data-sink-new coff? false)]
    [b (mir_obj.mir-fn-builder-new)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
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
      ins.imm)
    (mir_obj.mir-fn-builder-commit! sink "probe" false false 1 (& b))
    (let
      [unit-out (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      [encodes? : bool
        (match (mir_obj.mir-object-unit-assemble (& unit-out) false)
          [(Ok _) true]
          [(Err _) false])]
      (test.assert-true
        (=
          (match (mir_print.mir-object-unit-print-asm-buf (& unit-out))
            [(Ok _) true]
            [(Err _) false])
          encodes?)
        "the printer and the encoder disagree")
      encodes?)))

(test
  x64-mir-thread-block-load-encodings
  (for [case
    (array
      (tuple (load-gs 8 mir_obj.mir-no-reg 0x28) "40, %r8" "654c8b042528000000")
      (tuple (load-gs 1 1 0) "(%rcx), %rcx" "65488b09")
      (tuple (load-gs 0 5 0) "(%rbp), %rax" "65488b4500")
      (tuple (load-gs 0 12 0) "(%r12), %rax" "65498b0424")
      (tuple (load-gs 9 13 -8) "-8(%r13), %r9" "654d8b4df8")
      (tuple (load-gs 2 15 0x1000) "4096(%r15), %rdx" "65498b9700100000"))]
    (let
      [ins : mir_obj.MirInstr (tuple-ref case 0)]
      [text : String (str_cat.str-cat "movq %gs:" (tuple-ref case 1))]
      [code (mir_obj.mir-code-new)]
      [hex : String ""]
      (mir_obj.mir-encode-instr! (&mut code) (& ins))
      (for [i (iterator.range 0 code.len)]
        (let
          [byte : i64 (cast (array-ref code.bytes i) : i64)]
          (for [digit (array (shr byte 4) (bit-and byte 15))]
            (set!
              hex
              (str_cat.str-cat
                hex
                (string.substring "0123456789abcdef" digit 1))))))
      (test.assert-string-eq hex (tuple-ref case 2) (string.copy (& text)))
      (test.assert-i64-eq
        (mir_obj.mir-instr-bytes (& ins))
        code.len
        (string.copy (& text)))
      (test.assert-string-eq
        (mir_print.format-non-layout-instr (& ins) "sym" 0)
        text
        "text")
      (test.assert-i64-eq (mir_obj.mir-instr-sym (& ins)) -1 "names a symbol")
      (test.assert-false
        (mir_obj.mir-thread-local? (& ins))
        "takes the way of a thread-local variable")
      (test.assert-true (and code.valid (emits? ins true)) "Win64")
      (test.assert-false (emits? ins false) "ELF")))
  ;; One field wrong at a time.
  (for [field (iterator.range 0 8)]
    (let
      [ins : mir_obj.MirInstr (load-gs 1 1 0)]
      (match field
        [0 (set! ins.src1 (cast abi.compiler-reg-id-rsp : u8))]
        [1 (set! ins.src1 (cast mir_obj.mir-rip-reg : u8))]
        [2 (set! ins.src1 16)]
        [3 (set! ins.src2 2)]
        [4 (set! ins.scale 1)]
        [5 (set! ins.width 4)]
        [6 (set! ins.imm 0x80000000)]
        [_ (set! ins.dst 16)])
      (test.assert-false
        (or (direct-valid? ins) (emits? ins true))
        (string.int->string field))))
  (for [flags (array (cast 0 : i64) 2 3 4 5 9)]
    (let
      [ins : mir_obj.MirInstr (load-gs 1 1 0)]
      (set! ins.flags (cast flags : u8))
      (test.assert-false
        (or (direct-valid? ins) (emits? ins true))
        "one value of flags"))))

(test
  x64-mir-rep-stosq-and-atomic-encodings
  (let
    [no-reg (cast mir_obj.mir-no-reg : u8)]
    [at (cast mir_obj.mir-op-atomic : u8)]
    (bt-bytes-ok
      (mir_obj.MirInstr (cast mir_obj.mir-op-rep-stosq : u8) 0 0 0 0 0 0 0 0)
      (& (array 0xf3 0x48 0xab 0 0 0 0 0))
      3
      "rep stosq")
    ;; Every `cc` and width; 0 bytes is a refusal.
    (for [cc (iterator.range 0 4)]
      (for [width (array (cast 0 : i64) 1 2 4 8 16)]
        (let
          [ins
            (mir_obj.MirInstr
              (cast mir_obj.mir-op-rep-stosq : u8)
              (cast width : u8)
              (cast cc : u8)
              0
              0
              0
              0
              0
              0)]
          [what
            (str_cat.str-cat
              "rep "
              (string.int->string cc)
              ", width "
              (string.int->string width))]
          [bytes : (Array i64 8)
            (match (+ (* cc 100) width)
              [(or 0 8) (array 0xf3 0x48 0xab 0 0 0 0 0)]
              [1 (array 0xf3 0xaa 0 0 0 0 0 0)]
              [101 (array 0xf3 0xa4 0 0 0 0 0 0)]
              [108 (array 0xf3 0x48 0xa5 0 0 0 0 0)]
              [201 (array 0xfd 0xf3 0xa4 0xfc 0 0 0 0)]
              [_ (array 0 0 0 0 0 0 0 0)])]
          [count : i64 0]
          (while (!= (array-ref bytes count) 0)
            (+= count 1))
          (if (> count 0)
            (bt-bytes-ok ins (& bytes) count what)
            (begin
              (test.assert-false (direct-valid? ins) (string.copy (& what)))
              (test.assert-string-eq
                (mir_print.format-non-layout-instr (& ins) "sym" 0)
                ""
                what))))))
    ;; cc 0: xchg (implicit lock)
    (bt-bytes-ok
      (mir_obj.MirInstr at 4 0 6 7 no-reg 0 0 0)
      (& (array 0x87 0x37 0 0 0 0 0 0))
      2
      "xchgl %esi, (%rdi)")
    (bt-bytes-ok
      (mir_obj.MirInstr at 8 0 6 7 no-reg 0 0 0)
      (& (array 0x48 0x87 0x37 0 0 0 0 0))
      3
      "xchgq %rsi, (%rdi)")
    (bt-bytes-ok
      (mir_obj.MirInstr at 8 0 8 9 no-reg 0 0 16)
      (& (array 0x4d 0x87 0x41 0x10 0 0 0 0))
      4
      "xchgq %r8, 16(%r9)")
    ;; cc 1: lock add
    (bt-bytes-ok
      (mir_obj.MirInstr at 4 1 6 7 no-reg 0 0 0)
      (& (array 0xf0 0x01 0x37 0 0 0 0 0))
      3
      "lock addl %esi, (%rdi)")
    (bt-bytes-ok
      (mir_obj.MirInstr at 8 1 6 7 no-reg 0 0 0)
      (& (array 0xf0 0x48 0x01 0x37 0 0 0 0))
      4
      "lock addq %rsi, (%rdi)")
    (bt-bytes-ok
      (mir_obj.MirInstr at 4 1 10 12 no-reg 0 0 8)
      (& (array 0xf0 0x45 0x01 0x54 0x24 0x08 0 0))
      6
      "lock addl %r10d, 8(%r12)")
    ;; cc 2: lock xadd
    (bt-bytes-ok
      (mir_obj.MirInstr at 4 2 0 7 no-reg 0 0 0)
      (& (array 0xf0 0x0f 0xc1 0x07 0 0 0 0))
      4
      "lock xaddl %eax, (%rdi)")
    (bt-bytes-ok
      (mir_obj.MirInstr at 8 2 0 1 no-reg 0 0 0)
      (& (array 0xf0 0x48 0x0f 0xc1 0x01 0 0 0))
      5
      "lock xaddq %rax, (%rcx)")
    ;; cc 3: lock cmpxchg
    (bt-bytes-ok
      (mir_obj.MirInstr at 4 3 2 7 no-reg 0 0 0)
      (& (array 0xf0 0x0f 0xb1 0x17 0 0 0 0))
      4
      "lock cmpxchgl %edx, (%rdi)")
    (bt-bytes-ok
      (mir_obj.MirInstr at 8 3 8 1 no-reg 0 0 0)
      (& (array 0xf0 0x4c 0x0f 0xb1 0x01 0 0 0))
      5
      "lock cmpxchgq %r8, (%rcx)")
    (bt-bytes-ok
      (mir_obj.MirInstr at 8 3 15 13 no-reg 0 0 0)
      (& (array 0xf0 0x4d 0x0f 0xb1 0x7d 0x00 0 0))
      6
      "lock cmpxchgq %r15, 0(%r13)")
    ;; Reject invalid width / cc / register
    (test.assert-false
      (direct-valid? (mir_obj.MirInstr at 1 0 0 7 no-reg 0 0 0))
      "atomic rejects width 1")
    (test.assert-false
      (direct-valid? (mir_obj.MirInstr at 2 0 0 7 no-reg 0 0 0))
      "atomic rejects width 2")
    (test.assert-false
      (direct-valid? (mir_obj.MirInstr at 8 4 0 7 no-reg 0 0 0))
      "atomic rejects cc 4")
    (test.assert-false
      (direct-valid? (mir_obj.MirInstr at 8 0 16 7 no-reg 0 0 0))
      "atomic rejects dst 16")))

(defstruct VexCase
  (op i64)
  (width i64)
  (cc i64)
  (dst i64)
  (src1 i64)
  (src2 i64)
  (flags i64)
  (text String)
  (bytes String))

(test
  x64-mir-fp-all-subops-match-text-encoder
  ;; Exhaustive byte-exact + relocation parity for every mir-op-fp sub-op
  ;; (0..18), both f32/f64 widths, reg/mem/RIP-relative/extended-register
  ;; forms, and all flag combinations, legacy and VEX.
  (let
    [scratch (arena.make)]
    [op (cast mir_obj.mir-op-fp : u8)]
    [no-reg (cast mir_obj.mir-no-reg : u8)]
    [rip : i64 mir_obj.mir-rip-reg]
    [widths : (Array i64 2) (array 4 8)]
    [regs : (Array (Array i64 3) 6)
      (array
        (array 0 1 255)
        (array 6 13 255)
        (array 12 4 255)
        (array 255 4 11)
        (array 3 rip 255)
        (array 255 rip 9))]
    [imms : (Array i64 5) (array 0 1 7 63 -16)]
    [accepted : i64 0]
    [failures : i64 0]
    [report : String ""]
    (for [cc (iterator.range 0 mir_obj.mir-fp-vec)]
      (let
        [before : i64 accepted]
        (for [w (iterator.range 0 2)]
          (for [fl (iterator.range 0 (+ mir_obj.mir-vex-flag 8))]
            (for [r (iterator.range 0 6)]
              (for [k (iterator.range 0 5)]
                (let
                  [triple (array-ref regs r)]
                  [ins
                    (mir_obj.MirInstr
                      op
                      (cast (array-ref widths w) : u8)
                      (cast cc : u8)
                      (cast (array-ref triple 0) : u8)
                      (cast (array-ref triple 1) : u8)
                      (cast (array-ref triple 2) : u8)
                      (cast 0 : u8)
                      (cast fl : u8)
                      (array-ref imms k))]
                  (when
                    (< failures 12)
                    (let
                      [failure (check-form! ins scratch (&mut accepted))]
                      (when
                        (> (string.string-length (& failure)) 0)
                        (+= failures 1)
                        (set! report (str_cat.str-cat report failure))))))))))
        (when
          (= accepted before)
          (+= failures 1)
          (set!
            report
            (str_cat.str-cat
              report
              "no accepted form for mir-op-fp cc "
              (string.int->string cc)
              "\n")))))
    (arena.destroy-safe! scratch)
    (test.assert-i64-eq failures 0 report)
    ;; Reject invalid sub-op / width / flags / immediate.
    (test.assert-false
      (direct-valid?
        (mir_obj.MirInstr
          op
          8
          (cast mir_obj.mir-fp-count : u8)
          0
          1
          no-reg
          0
          0
          0))
      "fp rejects unknown cc")
    (test.assert-false
      (direct-valid?
        (mir_obj.MirInstr op 2 (cast mir_obj.mir-fp-mov : u8) 0 1 no-reg 0 0 0))
      "fp rejects width 2")
    (test.assert-false
      (direct-valid?
        (mir_obj.MirInstr op 4 (cast mir_obj.mir-fp-bsr : u8) 0 1 no-reg 0 0 0))
      "bsrq rejects width 4")
    (for [flags (iterator.range 1 256)]
      (test.assert-true
        (=
          (direct-valid?
            (mir_obj.MirInstr
              op
              4
              (cast mir_obj.mir-fp-bsr : u8)
              0
              1
              no-reg
              0
              (cast flags : u8)
              0))
          (= flags mir_obj.mir-fp-bsf-flag))
        "bsf has one flag"))
    (test.assert-false
      (direct-valid?
        (mir_obj.MirInstr op 8 (cast mir_obj.mir-fp-cmps : u8) 0 1 no-reg 0 0 8))
      "cmpsd rejects imm > 7")
    (test.assert-false
      (direct-valid?
        (mir_obj.MirInstr
          op
          8
          (cast mir_obj.mir-fp-bts-ri : u8)
          0
          0
          no-reg
          0
          0
          64))
      "btsq rejects imm > 63")
    (test.assert-false
      (direct-valid?
        (mir_obj.MirInstr op 8 (cast mir_obj.mir-fp-mov : u8) 16 1 no-reg 0 0 0))
      "fp rejects xmm16")))

(test
  x64-mir-vex-scalar-forms
  ;; The VEX form of what a function with wide vectors does with XMM registers.
  ;; The bytes are those of GNU as 2.47 for the text, not our encoder's.
  (let
    [none : i64 mir_obj.mir-no-reg]
    [fp : i64 mir_obj.mir-op-fp]
    [v : i64 mir_obj.mir-vex-flag]
    [cases : (Array VexCase 14)
      (array
        (VexCase
          fp
          8
          mir_obj.mir-fp-arith
          12
          9
          0
          0
          "vaddsd %xmm9, %xmm12, %xmm12"
          "c4411b58e1")
        (VexCase
          fp
          4
          mir_obj.mir-fp-arith
          2
          1
          none
          6
          "vmulss 8(%rcx), %xmm2, %xmm2"
          "c5ea595108")
        (VexCase
          fp
          8
          mir_obj.mir-fp-sqrt
          3
          1
          0
          0
          "vsqrtsd %xmm1, %xmm3, %xmm3"
          "c5e351d9")
        (VexCase
          fp
          8
          mir_obj.mir-fp-cvt-i2f
          3
          9
          0
          1
          "vcvtsi2sdq %r9, %xmm3, %xmm3"
          "c4c1e32ad9")
        (VexCase
          fp
          8
          mir_obj.mir-fp-cvt-f2i
          12
          9
          0
          0
          "vcvttsd2siq %xmm9, %r12"
          "c441fb2ce1")
        (VexCase
          fp
          4
          mir_obj.mir-fp-cvt-ff
          3
          1
          0
          0
          "vcvtsd2ss %xmm1, %xmm3, %xmm3"
          "c5e35ad9")
        (VexCase
          fp
          8
          mir_obj.mir-fp-cmp
          1
          9
          0
          0
          "vucomisd %xmm9, %xmm1"
          "c4c1792ec9")
        (VexCase
          fp
          4
          mir_obj.mir-fp-mov
          12
          1
          0
          0
          "vmovaps %xmm1, %xmm12"
          "c57828e1")
        (VexCase
          fp
          8
          mir_obj.mir-fp-load
          9
          1
          none
          0
          "vmovsd 8(%rcx), %xmm9"
          "c57b104908")
        (VexCase
          fp
          4
          mir_obj.mir-fp-logic
          2
          9
          0
          1
          "vandps %xmm9, %xmm2, %xmm2"
          "c4c16854d1")
        (VexCase
          fp
          4
          mir_obj.mir-fp-x2g
          0
          9
          0
          2
          "vpmovmskb %xmm9, %eax"
          "c4c179d7c1")
        (VexCase
          mir_obj.mir-op-xorps-zero
          16
          0
          12
          0
          0
          0
          "vxorps %xmm12, %xmm12, %xmm12"
          "c4411857e4")
        (VexCase
          mir_obj.mir-op-load-xmm
          16
          0
          6
          1
          none
          0
          "vmovups 8(%rcx), %xmm6"
          "c5f8107108")
        (VexCase
          mir_obj.mir-op-store-xmm
          16
          0
          none
          1
          6
          0
          "vmovups %xmm6, 8(%rcx)"
          "c5f8117108"))]
    (for [k cases]
      (let
        [ins
          (mir_obj.MirInstr
            (cast k.op : u8)
            (cast k.width : u8)
            (cast k.cc : u8)
            (cast k.dst : u8)
            (cast k.src1 : u8)
            (cast k.src2 : u8)
            0
            (cast (+ k.flags v) : u8)
            8)]
        (test.assert-string-eq
          (mir_print.format-non-layout-instr (& ins) "sym" 0)
          k.text
          "spelling")
        (test.assert-string-eq (direct-hex ins) k.bytes k.text)))))

(test
  x64-mir-fp-sse2-vector-moves-match-text-encoder
  ;; C392: the 128-bit (`mir-fp-vec-flag`) load/store/move forms, `pmovmskb`
  ;; and the VEX.128 `vmovq`, low and extended registers, byte-exact against
  ;; the text encoder.
  (let
    [scratch (arena.make)]
    [op (cast mir_obj.mir-op-fp : u8)]
    [pairs : (Array (Array i64 2) 4)
      (array (array 2 7) (array 9 0) (array 13 14) (array 6 6))]
    [accepted : i64 0]
    [failures : i64 0]
    [report : String ""]
    (for [p (iterator.range 0 4)]
      (let
        [d : i64 (array-ref (array-ref pairs p) 0)]
        [s : i64 (array-ref (array-ref pairs p) 1)]
        (for [w (array 4 8)]
          (for [cc
            (array mir_obj.mir-fp-load mir_obj.mir-fp-store mir_obj.mir-fp-mov)]
            (let
              [failure
                (check-form!
                  (mir_obj.MirInstr
                    op
                    (cast w : u8)
                    (cast cc : u8)
                    (cast d : u8)
                    (cast s : u8)
                    (cast
                      (if (= cc mir_obj.mir-fp-mov)
                        0
                        (+ d 1))
                      : u8)
                    3
                    (cast mir_obj.mir-fp-vec-flag : u8)
                    40)
                  scratch
                  (&mut accepted))]
              (when
                (> (string.string-length (& failure)) 0)
                (+= failures 1)
                (set! report (str_cat.str-cat report failure))))))
        (for [form
          (array
            (array (cast 4 : i64) mir_obj.mir-fp-x2g mir_obj.mir-fp-vec-flag)
            (array 8 mir_obj.mir-fp-x2g mir_obj.mir-vex-flag)
            (array 8 mir_obj.mir-fp-g2x mir_obj.mir-vex-flag))]
          (let
            [failure
              (check-form!
                (mir_obj.MirInstr
                  op
                  (cast (array-ref form 0) : u8)
                  (cast (array-ref form 1) : u8)
                  (cast d : u8)
                  (cast s : u8)
                  0
                  0
                  (cast (array-ref form 2) : u8)
                  0)
                scratch
                (&mut accepted))]
            (when
              (> (string.string-length (& failure)) 0)
              (+= failures 1)
              (set! report (str_cat.str-cat report failure)))))))
    (arena.destroy-safe! scratch)
    (test.assert-i64-eq failures 0 report)
    ;; 5 vector moves (no f32 `movdqa`), `pmovmskb` and two `vmovq` per pair.
    (test.assert-i64-eq accepted (* 4 (+ 5 3)) "vector forms accepted")))

(define (vec-form!
  [scratch : arena.Arena]
  [accepted : (&mut i64)]
  [width : i64]
  [cc : i64]
  [row : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]
  [scale : i64]
  [imm : i64]) : String
  (check-form! (vec-ins width cc row d s1 s2 scale imm) scratch accepted))

(define (vec-ins
  [width : i64]
  [cc : i64]
  [row : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]
  [scale : i64]
  [imm : i64]) : mir_obj.MirInstr
  (mir_obj.MirInstr
    (cast mir_obj.mir-op-fp : u8)
    (cast width : u8)
    (cast cc : u8)
    (cast d : u8)
    (cast s1 : u8)
    (cast s2 : u8)
    (cast (+ scale (* 128 (/ row 256))) : u8)
    (cast (% row 256) : u8)
    imm))

(defstruct NamedRow
  (row i64)
  (width i64)
  (text String)
  (bytes String))

;; The bytes of `ins` in hex, or "" if it does not encode.
(define (direct-hex [ins : mir_obj.MirInstr]) : String
  (let
    [code (mir_obj.mir-code-new)]
    [digits : String "0123456789abcdef"]
    [out : String ""]
    (mir_obj.mir-encode-instr! (&mut code) (& ins))
    (unless code.valid (return ""))
    (for [i (iterator.range 0 code.len)]
      (let
        [byte : i64 (cast (array-ref code.bytes i) : i64)]
        (set!
          out
          (str_cat.str-cat
            out
            (string.substring (& digits) (/ byte 16) 1)
            (string.substring (& digits) (% byte 16) 1)))))
    out))

(test
  x64-mir-vector-row-numbers
  ;; Each row number MIR names is still the row of that instruction, and fits
  ;; the 9 bits an instruction holds. The bytes are those of GNU as 2.47 for
  ;; the text, not our encoder's.
  (for [named
    (array
      (NamedRow forms.addpd 16 "addpd %xmm10, %xmm9" "66450f58ca")
      (NamedRow forms.addps 16 "addps %xmm10, %xmm9" "450f58ca")
      (NamedRow forms.cmppd 16 "cmppd $156, %xmm10, %xmm9" "66450fc2ca9c")
      (NamedRow forms.cmpps 16 "cmpps $156, %xmm10, %xmm9" "450fc2ca9c")
      (NamedRow forms.divpd 16 "divpd %xmm10, %xmm9" "66450f5eca")
      (NamedRow forms.divps 16 "divps %xmm10, %xmm9" "450f5eca")
      (NamedRow forms.kandnb 64 "kandnb %k3, %k2, %k1" "c5ed42cb")
      (NamedRow forms.kandnd 64 "kandnd %k3, %k2, %k1" "c4e1ed42cb")
      (NamedRow forms.kandnq 64 "kandnq %k3, %k2, %k1" "c4e1ec42cb")
      (NamedRow forms.kandnw 64 "kandnw %k3, %k2, %k1" "c5ec42cb")
      (NamedRow forms.kandq 64 "kandq %k3, %k2, %k1" "c4e1ec41cb")
      (NamedRow forms.kmovb-kk 64 "kmovb %k2, %k1" "c5f990ca")
      (NamedRow forms.kmovd-kk 64 "kmovd %k2, %k1" "c4e1f990ca")
      (NamedRow forms.kmovw-kk 64 "kmovw %k2, %k1" "c5f890ca")
      (NamedRow forms.kmovq-kk 64 "kmovq %k2, %k1" "c4e1f890ca")
      (NamedRow
        forms.kmovq-store
        64
        "kmovq %k1, 448(%r13,%r14,8)"
        "c481f8918cf5c0010000")
      (NamedRow forms.kmovq-gk 64 "kmovq %r10, %k1" "c4c1fb92ca")
      (NamedRow forms.kmovq-kg 64 "kmovq %k2, %r9" "c461fb93ca")
      (NamedRow forms.kmovw-gk 64 "kmovw %r10d, %k1" "c4c17892ca")
      (NamedRow forms.knotb 64 "knotb %k2, %k1" "c5f944ca")
      (NamedRow forms.knotd 64 "knotd %k2, %k1" "c4e1f944ca")
      (NamedRow forms.knotq 64 "knotq %k2, %k1" "c4e1f844ca")
      (NamedRow forms.knotw 64 "knotw %k2, %k1" "c5f844ca")
      (NamedRow forms.korq 64 "korq %k3, %k2, %k1" "c4e1ec45cb")
      (NamedRow forms.kortestb 64 "kortestb %k2, %k1" "c5f998ca")
      (NamedRow forms.kortestd 64 "kortestd %k2, %k1" "c4e1f998ca")
      (NamedRow forms.kortestq 64 "kortestq %k2, %k1" "c4e1f898ca")
      (NamedRow forms.kortestw 64 "kortestw %k2, %k1" "c5f898ca")
      (NamedRow forms.kshiftlq 64 "kshiftlq $156, %k2, %k1" "c4e3f933ca9c")
      (NamedRow forms.kshiftrq 64 "kshiftrq $156, %k2, %k1" "c4e3f931ca9c")
      (NamedRow forms.kshiftlw 64 "kshiftlw $156, %k2, %k1" "c4e3f932ca9c")
      (NamedRow forms.kxnorw 64 "kxnorw %k3, %k2, %k1" "c5ec46cb")
      (NamedRow forms.kxorq 64 "kxorq %k3, %k2, %k1" "c4e1ec47cb")
      (NamedRow forms.mulpd 16 "mulpd %xmm10, %xmm9" "66450f59ca")
      (NamedRow forms.mulps 16 "mulps %xmm10, %xmm9" "450f59ca")
      (NamedRow forms.packsswb 16 "packsswb %xmm10, %xmm9" "66450f63ca")
      (NamedRow forms.packuswb 16 "packuswb %xmm10, %xmm9" "66450f67ca")
      (NamedRow forms.paddb 16 "paddb %xmm10, %xmm9" "66450ffcca")
      (NamedRow forms.paddd 16 "paddd %xmm10, %xmm9" "66450ffeca")
      (NamedRow forms.paddq 16 "paddq %xmm10, %xmm9" "66450fd4ca")
      (NamedRow forms.paddw 16 "paddw %xmm10, %xmm9" "66450ffdca")
      (NamedRow forms.pand 16 "pand %xmm10, %xmm9" "66450fdbca")
      (NamedRow forms.pandn 16 "pandn %xmm10, %xmm9" "66450fdfca")
      (NamedRow forms.pcmpeqb 16 "pcmpeqb %xmm10, %xmm9" "66450f74ca")
      (NamedRow forms.pcmpeqd 16 "pcmpeqd %xmm10, %xmm9" "66450f76ca")
      (NamedRow forms.pcmpeqw 16 "pcmpeqw %xmm10, %xmm9" "66450f75ca")
      (NamedRow forms.pcmpgtb 16 "pcmpgtb %xmm10, %xmm9" "66450f64ca")
      (NamedRow forms.pcmpgtd 16 "pcmpgtd %xmm10, %xmm9" "66450f66ca")
      (NamedRow forms.pcmpgtw 16 "pcmpgtw %xmm10, %xmm9" "66450f65ca")
      (NamedRow forms.pmullw 16 "pmullw %xmm10, %xmm9" "66450fd5ca")
      (NamedRow forms.pmuludq 16 "pmuludq %xmm10, %xmm9" "66450ff4ca")
      (NamedRow forms.por 16 "por %xmm10, %xmm9" "66450febca")
      (NamedRow forms.pshufd 16 "pshufd $156, %xmm10, %xmm9" "66450f70ca9c")
      (NamedRow forms.pslld-i 16 "pslld $156, %xmm9" "66410f72f19c")
      (NamedRow forms.pslldq-i 16 "pslldq $156, %xmm9" "66410f73f99c")
      (NamedRow forms.psllq-i 16 "psllq $156, %xmm9" "66410f73f19c")
      (NamedRow forms.psllw-i 16 "psllw $156, %xmm9" "66410f71f19c")
      (NamedRow forms.psrad-i 16 "psrad $156, %xmm9" "66410f72e19c")
      (NamedRow forms.psrld-i 16 "psrld $156, %xmm9" "66410f72d19c")
      (NamedRow forms.psrldq-i 16 "psrldq $156, %xmm9" "66410f73d99c")
      (NamedRow forms.psrlq-i 16 "psrlq $156, %xmm9" "66410f73d19c")
      (NamedRow forms.psrlw-i 16 "psrlw $156, %xmm9" "66410f71d19c")
      (NamedRow forms.psubb 16 "psubb %xmm10, %xmm9" "66450ff8ca")
      (NamedRow forms.psubd 16 "psubd %xmm10, %xmm9" "66450ffaca")
      (NamedRow forms.psubq 16 "psubq %xmm10, %xmm9" "66450ffbca")
      (NamedRow forms.psubw 16 "psubw %xmm10, %xmm9" "66450ff9ca")
      (NamedRow forms.punpckhbw 16 "punpckhbw %xmm10, %xmm9" "66450f68ca")
      (NamedRow forms.punpcklbw 16 "punpcklbw %xmm10, %xmm9" "66450f60ca")
      (NamedRow forms.punpckldq 16 "punpckldq %xmm10, %xmm9" "66450f62ca")
      (NamedRow forms.punpcklqdq 16 "punpcklqdq %xmm10, %xmm9" "66450f6cca")
      (NamedRow forms.punpcklwd 16 "punpcklwd %xmm10, %xmm9" "66450f61ca")
      (NamedRow forms.pxor 16 "pxor %xmm10, %xmm9" "66450fefca")
      (NamedRow forms.shufps 16 "shufps $156, %xmm10, %xmm9" "450fc6ca9c")
      (NamedRow forms.sqrtpd 16 "sqrtpd %xmm10, %xmm9" "66450f51ca")
      (NamedRow forms.sqrtps 16 "sqrtps %xmm10, %xmm9" "450f51ca")
      (NamedRow forms.subpd 16 "subpd %xmm10, %xmm9" "66450f5cca")
      (NamedRow forms.subps 16 "subps %xmm10, %xmm9" "450f5cca")
      (NamedRow forms.vaddpd 32 "vaddpd %ymm3, %ymm10, %ymm9" "c52d58cb")
      (NamedRow forms.vaddpd-z 64 "vaddpd %zmm3, %zmm10, %zmm9" "6271ad4858cb")
      (NamedRow forms.vaddps 32 "vaddps %ymm3, %ymm10, %ymm9" "c52c58cb")
      (NamedRow forms.vaddps-z 64 "vaddps %zmm3, %zmm10, %zmm9" "62712c4858cb")
      (NamedRow
        forms.valignd-z
        64
        "valignd $156, %zmm3, %zmm10, %zmm9"
        "62732d4803cb9c")
      (NamedRow
        forms.valignq-z
        64
        "valignq $156, %zmm3, %zmm10, %zmm9"
        "6273ad4803cb9c")
      (NamedRow
        forms.vblendvpd
        32
        "vblendvpd %ymm11, %ymm3, %ymm10, %ymm9"
        "c4632d4bcbb0")
      (NamedRow forms.vbroadcastsd 32 "vbroadcastsd %xmm10, %ymm9" "c4427d19ca")
      (NamedRow
        forms.vbroadcastsd-z
        64
        "vbroadcastsd %xmm10, %zmm9"
        "6252fd4819ca")
      (NamedRow forms.vbroadcastss 32 "vbroadcastss %xmm10, %ymm9" "c4427d18ca")
      (NamedRow
        forms.vbroadcastss-z
        64
        "vbroadcastss %xmm10, %zmm9"
        "62527d4818ca")
      (NamedRow
        forms.vcmppd
        32
        "vcmppd $156, %ymm3, %ymm10, %ymm9"
        "c52dc2cb9c")
      (NamedRow
        forms.vcmppd-z
        64
        "vcmppd $156, %zmm3, %zmm10, %k1"
        "62f1ad48c2cb9c")
      (NamedRow
        forms.vcmpps
        32
        "vcmpps $156, %ymm3, %ymm10, %ymm9"
        "c52cc2cb9c")
      (NamedRow
        forms.vcmpps-z
        64
        "vcmpps $156, %zmm3, %zmm10, %k1"
        "62f12c48c2cb9c")
      (NamedRow
        forms.vextracti128
        32
        "vextracti128 $156, %ymm10, %xmm9"
        "c4437d39d19c")
      (NamedRow
        forms.vextracti64x4-z
        64
        "vextracti64x4 $156, %zmm10, %ymm9"
        "6253fd483bd19c")
      (NamedRow
        forms.vfmadd213sd
        16
        "vfmadd213sd %xmm3, %xmm10, %xmm9"
        "c462a9a9cb")
      (NamedRow
        forms.vfmadd213ss
        16
        "vfmadd213ss %xmm3, %xmm10, %xmm9"
        "c46229a9cb")
      (NamedRow
        forms.vfmadd231sd
        16
        "vfmadd231sd %xmm3, %xmm10, %xmm9"
        "c462a9b9cb")
      (NamedRow
        forms.vfmadd231ss
        16
        "vfmadd231ss %xmm3, %xmm10, %xmm9"
        "c46229b9cb")
      (NamedRow
        forms.vinserti64x4-z-i
        64
        "vinserti64x4 $156, %ymm3, %zmm10, %zmm9"
        "6273ad483acb9c")
      (NamedRow
        forms.vmaskmovps-load
        32
        "vmaskmovps 448(%r13,%r14,8), %ymm10, %ymm9"
        "c4022d2c8cf5c0010000")
      (NamedRow
        forms.vmaskmovps-store
        32
        "vmaskmovps %ymm9, %ymm10, 448(%r13,%r14,8)"
        "c4022d2e8cf5c0010000")
      (NamedRow
        forms.vmovdqu-load
        32
        "vmovdqu 448(%r13,%r14,8), %ymm9"
        "c4017e6f8cf5c0010000")
      (NamedRow
        forms.vmovdqu-store
        32
        "vmovdqu %ymm9, 448(%r13,%r14,8)"
        "c4017e7f8cf5c0010000")
      (NamedRow
        forms.vmovdqu16-z-load
        64
        "vmovdqu16 448(%r13,%r14,8), %zmm9"
        "6211ff486f4cf507")
      (NamedRow
        forms.vmovdqu16-z-store
        64
        "vmovdqu16 %zmm9, 448(%r13,%r14,8)"
        "6211ff487f4cf507")
      (NamedRow
        forms.vmovdqu64-z-load
        64
        "vmovdqu64 448(%r13,%r14,8), %zmm9"
        "6211fe486f4cf507")
      (NamedRow
        forms.vmovdqu64-z-store
        64
        "vmovdqu64 %zmm9, 448(%r13,%r14,8)"
        "6211fe487f4cf507")
      (NamedRow
        forms.vmovdqu8-z-load
        64
        "vmovdqu8 448(%r13,%r14,8), %zmm9"
        "62117f486f4cf507")
      (NamedRow
        forms.vmovdqu8-z-store
        64
        "vmovdqu8 %zmm9, 448(%r13,%r14,8)"
        "62117f487f4cf507")
      (NamedRow
        forms.vmovups-load
        32
        "vmovups 448(%r13,%r14,8), %ymm9"
        "c4017c108cf5c0010000")
      (NamedRow
        forms.vmovups-store
        32
        "vmovups %ymm9, 448(%r13,%r14,8)"
        "c4017c118cf5c0010000")
      (NamedRow
        forms.vmovups-z-load
        64
        "vmovups 448(%r13,%r14,8), %zmm9"
        "62117c48104cf507")
      (NamedRow
        forms.vmovups-z-store
        64
        "vmovups %zmm9, 448(%r13,%r14,8)"
        "62117c48114cf507")
      (NamedRow forms.vmulpd 32 "vmulpd %ymm3, %ymm10, %ymm9" "c52d59cb")
      (NamedRow forms.vmulpd-z 64 "vmulpd %zmm3, %zmm10, %zmm9" "6271ad4859cb")
      (NamedRow forms.vmulps 32 "vmulps %ymm3, %ymm10, %ymm9" "c52c59cb")
      (NamedRow forms.vmulps-z 64 "vmulps %zmm3, %zmm10, %zmm9" "62712c4859cb")
      (NamedRow forms.vpabsb-z 64 "vpabsb %zmm10, %zmm9" "62527d481cca")
      (NamedRow forms.vpacksswb 32 "vpacksswb %ymm3, %ymm10, %ymm9" "c52d63cb")
      (NamedRow forms.vpackuswb 32 "vpackuswb %ymm3, %ymm10, %ymm9" "c52d67cb")
      (NamedRow forms.vpaddb 32 "vpaddb %ymm3, %ymm10, %ymm9" "c52dfccb")
      (NamedRow forms.vpaddb-z 64 "vpaddb %zmm3, %zmm10, %zmm9" "62712d48fccb")
      (NamedRow forms.vpaddd 32 "vpaddd %ymm3, %ymm10, %ymm9" "c52dfecb")
      (NamedRow forms.vpaddd-z 64 "vpaddd %zmm3, %zmm10, %zmm9" "62712d48fecb")
      (NamedRow forms.vpaddq 32 "vpaddq %ymm3, %ymm10, %ymm9" "c52dd4cb")
      (NamedRow forms.vpaddq-z 64 "vpaddq %zmm3, %zmm10, %zmm9" "6271ad48d4cb")
      (NamedRow forms.vpaddw 32 "vpaddw %ymm3, %ymm10, %ymm9" "c52dfdcb")
      (NamedRow forms.vpaddw-z 64 "vpaddw %zmm3, %zmm10, %zmm9" "62712d48fdcb")
      (NamedRow forms.vpand 32 "vpand %ymm3, %ymm10, %ymm9" "c52ddbcb")
      (NamedRow forms.vpandq-z 64 "vpandq %zmm3, %zmm10, %zmm9" "6271ad48dbcb")
      (NamedRow
        forms.vpblendd-i
        32
        "vpblendd $156, %ymm3, %ymm10, %ymm9"
        "c4632d02cb9c")
      (NamedRow
        forms.vpblendvb
        32
        "vpblendvb %ymm11, %ymm3, %ymm10, %ymm9"
        "c4632d4ccbb0")
      (NamedRow forms.vpbroadcastb 32 "vpbroadcastb %xmm10, %ymm9" "c4427d78ca")
      (NamedRow
        forms.vpbroadcastb-z
        64
        "vpbroadcastb %xmm10, %zmm9"
        "62527d4878ca")
      (NamedRow
        forms.vpbroadcastb-z-g
        64
        "vpbroadcastb %r10d, %zmm9"
        "62527d487aca")
      (NamedRow forms.vpbroadcastd 32 "vpbroadcastd %xmm10, %ymm9" "c4427d58ca")
      (NamedRow
        forms.vpbroadcastd-z
        64
        "vpbroadcastd %xmm10, %zmm9"
        "62527d4858ca")
      (NamedRow
        forms.vpbroadcastd-z-g
        64
        "vpbroadcastd %r10d, %zmm9"
        "62527d487cca")
      (NamedRow forms.vpbroadcastq 32 "vpbroadcastq %xmm10, %ymm9" "c4427d59ca")
      (NamedRow
        forms.vpbroadcastq-z
        64
        "vpbroadcastq %xmm10, %zmm9"
        "6252fd4859ca")
      (NamedRow
        forms.vpbroadcastq-z-g
        64
        "vpbroadcastq %r10, %zmm9"
        "6252fd487cca")
      (NamedRow forms.vpbroadcastw 32 "vpbroadcastw %xmm10, %ymm9" "c4427d79ca")
      (NamedRow
        forms.vpbroadcastw-z
        64
        "vpbroadcastw %xmm10, %zmm9"
        "62527d4879ca")
      (NamedRow
        forms.vpbroadcastw-z-g
        64
        "vpbroadcastw %r10d, %zmm9"
        "62527d487bca")
      (NamedRow
        forms.vpcmpb-z
        64
        "vpcmpb $156, %zmm3, %zmm10, %k1"
        "62f32d483fcb9c")
      (NamedRow
        forms.vpcmpd-z
        64
        "vpcmpd $156, %zmm3, %zmm10, %k1"
        "62f32d481fcb9c")
      (NamedRow forms.vpcmpeqb 32 "vpcmpeqb %ymm3, %ymm10, %ymm9" "c52d74cb")
      (NamedRow forms.vpcmpeqd 32 "vpcmpeqd %ymm3, %ymm10, %ymm9" "c52d76cb")
      (NamedRow forms.vpcmpeqq 32 "vpcmpeqq %ymm3, %ymm10, %ymm9" "c4622d29cb")
      (NamedRow forms.vpcmpeqw 32 "vpcmpeqw %ymm3, %ymm10, %ymm9" "c52d75cb")
      (NamedRow forms.vpcmpgtb 32 "vpcmpgtb %ymm3, %ymm10, %ymm9" "c52d64cb")
      (NamedRow forms.vpcmpgtd 32 "vpcmpgtd %ymm3, %ymm10, %ymm9" "c52d66cb")
      (NamedRow forms.vpcmpgtq 32 "vpcmpgtq %ymm3, %ymm10, %ymm9" "c4622d37cb")
      (NamedRow forms.vpcmpgtw 32 "vpcmpgtw %ymm3, %ymm10, %ymm9" "c52d65cb")
      (NamedRow
        forms.vpcmpq-z
        64
        "vpcmpq $156, %zmm3, %zmm10, %k1"
        "62f3ad481fcb9c")
      (NamedRow
        forms.vpcmpub-z
        64
        "vpcmpub $156, %zmm3, %zmm10, %k1"
        "62f32d483ecb9c")
      (NamedRow
        forms.vpcmpud-z
        64
        "vpcmpud $156, %zmm3, %zmm10, %k1"
        "62f32d481ecb9c")
      (NamedRow
        forms.vpcmpuq-z
        64
        "vpcmpuq $156, %zmm3, %zmm10, %k1"
        "62f3ad481ecb9c")
      (NamedRow
        forms.vpcmpuw-z
        64
        "vpcmpuw $156, %zmm3, %zmm10, %k1"
        "62f3ad483ecb9c")
      (NamedRow
        forms.vpcmpw-z
        64
        "vpcmpw $156, %zmm3, %zmm10, %k1"
        "62f3ad483fcb9c")
      (NamedRow
        forms.vperm2i128
        32
        "vperm2i128 $156, %ymm3, %ymm10, %ymm9"
        "c4632d46cb9c")
      (NamedRow forms.vpermd 32 "vpermd %ymm3, %ymm10, %ymm9" "c4622d36cb")
      (NamedRow forms.vpermd-z 64 "vpermd %zmm3, %zmm10, %zmm9" "62722d4836cb")
      (NamedRow forms.vpermq-i 32 "vpermq $156, %ymm10, %ymm9" "c443fd00ca9c")
      (NamedRow forms.vpermq-z 64 "vpermq %zmm3, %zmm10, %zmm9" "6272ad4836cb")
      (NamedRow
        forms.vpmaskmovq-load
        32
        "vpmaskmovq 448(%r13,%r14,8), %ymm10, %ymm9"
        "c402ad8c8cf5c0010000")
      (NamedRow
        forms.vpmaskmovq-store
        32
        "vpmaskmovq %ymm9, %ymm10, 448(%r13,%r14,8)"
        "c402ad8e8cf5c0010000")
      (NamedRow forms.vpmaxsd 32 "vpmaxsd %ymm3, %ymm10, %ymm9" "c4622d3dcb")
      (NamedRow
        forms.vpmaxsd-z
        64
        "vpmaxsd %zmm3, %zmm10, %zmm9"
        "62722d483dcb")
      (NamedRow
        forms.vpmaxsq-z
        64
        "vpmaxsq %zmm3, %zmm10, %zmm9"
        "6272ad483dcb")
      (NamedRow forms.vpminsd 32 "vpminsd %ymm3, %ymm10, %ymm9" "c4622d39cb")
      (NamedRow
        forms.vpminsd-z
        64
        "vpminsd %zmm3, %zmm10, %zmm9"
        "62722d4839cb")
      (NamedRow
        forms.vpminsq-z
        64
        "vpminsq %zmm3, %zmm10, %zmm9"
        "6272ad4839cb")
      (NamedRow forms.vpmovsxbw 32 "vpmovsxbw %xmm10, %ymm9" "c4427d20ca")
      (NamedRow forms.vpmovmskb 32 "vpmovmskb %ymm10, %r9d" "c4417dd7ca")
      (NamedRow forms.vpmovqd-z 64 "vpmovqd %zmm10, %ymm9" "62527e4835d1")
      (NamedRow forms.vpmulld 32 "vpmulld %ymm3, %ymm10, %ymm9" "c4622d40cb")
      (NamedRow
        forms.vpmulld-z
        64
        "vpmulld %zmm3, %zmm10, %zmm9"
        "62722d4840cb")
      (NamedRow
        forms.vpmullq-z
        64
        "vpmullq %zmm3, %zmm10, %zmm9"
        "6272ad4840cb")
      (NamedRow forms.vpmullw 32 "vpmullw %ymm3, %ymm10, %ymm9" "c52dd5cb")
      (NamedRow
        forms.vpmullw-z
        64
        "vpmullw %zmm3, %zmm10, %zmm9"
        "62712d48d5cb")
      (NamedRow forms.vpmuludq 32 "vpmuludq %ymm3, %ymm10, %ymm9" "c52df4cb")
      (NamedRow forms.vpor 32 "vpor %ymm3, %ymm10, %ymm9" "c52debcb")
      (NamedRow forms.vporq-z 64 "vporq %zmm3, %zmm10, %zmm9" "6271ad48ebcb")
      (NamedRow forms.vpshufd-i 32 "vpshufd $156, %ymm10, %ymm9" "c4417d70ca9c")
      (NamedRow forms.vpslld-i 32 "vpslld $156, %ymm10, %ymm9" "c4c13572f29c")
      (NamedRow
        forms.vpslld-z-i
        64
        "vpslld $156, %zmm10, %zmm9"
        "62d1354872f29c")
      (NamedRow forms.vpslldq-i 32 "vpslldq $156, %ymm10, %ymm9" "c4c13573fa9c")
      (NamedRow forms.vpsllq-i 32 "vpsllq $156, %ymm10, %ymm9" "c4c13573f29c")
      (NamedRow
        forms.vpsllq-z-i
        64
        "vpsllq $156, %zmm10, %zmm9"
        "62d1b54873f29c")
      (NamedRow forms.vpsllvd 32 "vpsllvd %ymm3, %ymm10, %ymm9" "c4622d47cb")
      (NamedRow
        forms.vpsllvd-z
        64
        "vpsllvd %zmm3, %zmm10, %zmm9"
        "62722d4847cb")
      (NamedRow forms.vpsllvq 32 "vpsllvq %ymm3, %ymm10, %ymm9" "c462ad47cb")
      (NamedRow
        forms.vpsllvq-z
        64
        "vpsllvq %zmm3, %zmm10, %zmm9"
        "6272ad4847cb")
      (NamedRow
        forms.vpsllvw-z
        64
        "vpsllvw %zmm3, %zmm10, %zmm9"
        "6272ad4812cb")
      (NamedRow forms.vpsllw-i 32 "vpsllw $156, %ymm10, %ymm9" "c4c13571f29c")
      (NamedRow
        forms.vpsllw-z-i
        64
        "vpsllw $156, %zmm10, %zmm9"
        "62d1354871f29c")
      (NamedRow forms.vpsravd 32 "vpsravd %ymm3, %ymm10, %ymm9" "c4622d46cb")
      (NamedRow
        forms.vpsravd-z
        64
        "vpsravd %zmm3, %zmm10, %zmm9"
        "62722d4846cb")
      (NamedRow
        forms.vpsravq-z
        64
        "vpsravq %zmm3, %zmm10, %zmm9"
        "6272ad4846cb")
      (NamedRow
        forms.vpsravw-z
        64
        "vpsravw %zmm3, %zmm10, %zmm9"
        "6272ad4811cb")
      (NamedRow forms.vpsrld-i 32 "vpsrld $156, %ymm10, %ymm9" "c4c13572d29c")
      (NamedRow
        forms.vpsrld-z-i
        64
        "vpsrld $156, %zmm10, %zmm9"
        "62d1354872d29c")
      (NamedRow forms.vpsrldq-i 32 "vpsrldq $156, %ymm10, %ymm9" "c4c13573da9c")
      (NamedRow forms.vpsrlq-i 32 "vpsrlq $156, %ymm10, %ymm9" "c4c13573d29c")
      (NamedRow
        forms.vpsrlq-z-i
        64
        "vpsrlq $156, %zmm10, %zmm9"
        "62d1b54873d29c")
      (NamedRow forms.vpsrlvd 32 "vpsrlvd %ymm3, %ymm10, %ymm9" "c4622d45cb")
      (NamedRow
        forms.vpsrlvd-z
        64
        "vpsrlvd %zmm3, %zmm10, %zmm9"
        "62722d4845cb")
      (NamedRow forms.vpsrlvq 32 "vpsrlvq %ymm3, %ymm10, %ymm9" "c462ad45cb")
      (NamedRow
        forms.vpsrlvq-z
        64
        "vpsrlvq %zmm3, %zmm10, %zmm9"
        "6272ad4845cb")
      (NamedRow
        forms.vpsrlvw-z
        64
        "vpsrlvw %zmm3, %zmm10, %zmm9"
        "6272ad4810cb")
      (NamedRow forms.vpsrlw-i 32 "vpsrlw $156, %ymm10, %ymm9" "c4c13571d29c")
      (NamedRow
        forms.vpsrlw-z-i
        64
        "vpsrlw $156, %zmm10, %zmm9"
        "62d1354871d29c")
      (NamedRow forms.vpsubb 32 "vpsubb %ymm3, %ymm10, %ymm9" "c52df8cb")
      (NamedRow forms.vpsubb-z 64 "vpsubb %zmm3, %zmm10, %zmm9" "62712d48f8cb")
      (NamedRow forms.vpsubd 32 "vpsubd %ymm3, %ymm10, %ymm9" "c52dfacb")
      (NamedRow forms.vpsubd-z 64 "vpsubd %zmm3, %zmm10, %zmm9" "62712d48facb")
      (NamedRow forms.vpsubq 32 "vpsubq %ymm3, %ymm10, %ymm9" "c52dfbcb")
      (NamedRow forms.vpsubq-z 64 "vpsubq %zmm3, %zmm10, %zmm9" "6271ad48fbcb")
      (NamedRow forms.vpsubw 32 "vpsubw %ymm3, %ymm10, %ymm9" "c52df9cb")
      (NamedRow forms.vpsubw-z 64 "vpsubw %zmm3, %zmm10, %zmm9" "62712d48f9cb")
      (NamedRow
        forms.vpternlogd-z
        64
        "vpternlogd $156, %zmm3, %zmm10, %zmm9"
        "62732d4825cb9c")
      (NamedRow forms.vpxor 32 "vpxor %ymm3, %ymm10, %ymm9" "c52defcb")
      (NamedRow forms.vpxord-z 64 "vpxord %zmm3, %zmm10, %zmm9" "62712d48efcb")
      (NamedRow forms.vpxorq-z 64 "vpxorq %zmm3, %zmm10, %zmm9" "6271ad48efcb")
      (NamedRow
        forms.vshufps-i
        32
        "vshufps $156, %ymm3, %ymm10, %ymm9"
        "c52cc6cb9c")
      (NamedRow forms.vsqrtpd 32 "vsqrtpd %ymm10, %ymm9" "c4417d51ca")
      (NamedRow forms.vsqrtpd-z 64 "vsqrtpd %zmm10, %zmm9" "6251fd4851ca")
      (NamedRow forms.vsqrtps 32 "vsqrtps %ymm10, %ymm9" "c4417c51ca")
      (NamedRow forms.vsqrtps-z 64 "vsqrtps %zmm10, %zmm9" "62517c4851ca")
      (NamedRow forms.vsubpd 32 "vsubpd %ymm3, %ymm10, %ymm9" "c52d5ccb")
      (NamedRow forms.vsubpd-z 64 "vsubpd %zmm3, %zmm10, %zmm9" "6271ad485ccb")
      (NamedRow forms.vsubps 32 "vsubps %ymm3, %ymm10, %ymm9" "c52c5ccb")
      (NamedRow forms.vsubps-z 64 "vsubps %zmm3, %zmm10, %zmm9" "62712c485ccb"))]
    (let
      [mem? : bool
        (>= (string.index-of-byte (& named.text) 0 (cast '(' : u8)) 0)]
      ;; `dst` 9, `src1` 10 and `src2` 3, or 448(%r13,%r14,8) with vvvv 10;
      ;; the opmask operands are those registers' low three bits.
      [k? : bool (string.is-string-prefix-at (& named.text) "k" 0)]
      [k-dst? : bool
        (or
          (and k? (!= named.row forms.kmovq-kg))
          (string.is-string-prefix-at
            (& named.text)
            "%k1"
            (- (string.string-length (& named.text)) 3)))]
      [ins : mir_obj.MirInstr
        (vec-ins
          named.width
          (if mem?
            mir_obj.mir-fp-vec-mem
            mir_obj.mir-fp-vec)
          named.row
          (if k-dst?
            1
            9)
          (cond
            [mem? 13]
            [(and
                k?
                (!= named.row forms.kmovw-gk)
                (!= named.row forms.kmovq-gk))
              2]
            [else 10])
          (if mem?
            14
            3)
          (if mem?
            (+ 3 (* 8 10))
            0)
          (cond
            [mem? 448]
            [(or (= named.row forms.vblendvpd) (= named.row forms.vpblendvb))
              11]
            [else 156]))]
      (test.assert-true (< named.row 512) "a row number fits 9 bits")
      (test.assert-string-eq
        (mir_print.format-non-layout-instr (& ins) "sym" 0)
        named.text
        "spelling")
      (test.assert-string-eq (direct-hex ins) named.bytes named.text)))
  (test.assert-string-eq
    (direct-hex (vec-ins 32 mir_obj.mir-fp-vzeroupper 0 0 0 0 0 0))
    "c5f877"
    "vzeroupper"))

(test
  x64-mir-vector-immediate-is-one-unsigned-byte
  (for [imm (array (cast -1 : i64) -128 256)]
    (for [form
      (array
        (array (cast 16 : i64) forms.pshufd)
        (array 16 forms.psrlq-i)
        (array 32 forms.vpermq-i)
        (array 32 forms.vblendvpd)
        (array 64 forms.valignq-z))]
      (test.assert-false
        (direct-valid?
          (vec-ins
            (array-ref form 0)
            mir_obj.mir-fp-vec
            (array-ref form 1)
            9
            10
            3
            0
            imm))
        "an immediate outside 0..255 has no encoding"))))

(test
  x64-mir-vector-table-rows-match-text-encoder
  ;; C421: every row of the vector form table as a register and a memory
  ;; instruction, at each vector width, without and with an opmask (merging and
  ;; zeroing), low and extended registers, byte-exact against the text encoder.
  ;; What the MIR encoder does not take must have no spelling either.
  (let
    [scratch (arena.make)]
    [triples : (Array (Array i64 3) 4)
      (array (array 2 7 3) (array 9 0 13) (array 13 14 8) (array 6 6 6))]
    [widths : (Array i64 6)
      (array
        16
        32
        mir_obj.mir-fp-evex-width
        (+ mir_obj.mir-fp-evex-width 1)
        (+ mir_obj.mir-fp-evex-width 8)
        (+ mir_obj.mir-fp-evex-width 15))]
    [accepted : i64 0]
    [report : String ""]
    (for [row (iterator.range 0 (length forms.vector-forms))]
      (for [width widths]
        (for [p (iterator.range 0 4)]
          (let
            [d : i64 (array-ref (array-ref triples p) 0)]
            [a : i64 (array-ref (array-ref triples p) 1)]
            [c : i64 (array-ref (array-ref triples p) 2)]
            [r1 : String
              (vec-form!
                scratch
                (&mut accepted)
                width
                mir_obj.mir-fp-vec
                row
                d
                a
                c
                0
                5)]
            [r2 : String
              (vec-form!
                scratch
                (&mut accepted)
                width
                mir_obj.mir-fp-vec-mem
                row
                d
                a
                c
                (+ 2 (* 8 c))
                96)]
            [r3 : String
              (vec-form!
                scratch
                (&mut accepted)
                width
                mir_obj.mir-fp-vec-mem
                row
                d
                a
                mir_obj.mir-no-reg
                (* 8 c)
                -8)]
            (when
              (< (string.string-length (& report)) 2000)
              (set! report (str_cat.str-cat report r1 r2 r3)))))))
    (arena.destroy-safe! scratch)
    (test.assert-i64-eq (string.string-length (& report)) 0 report)
    (test.assert-i64-eq accepted 7180 "vector table forms accepted")))

(test
  x64-mir-vector-memory-operands-match-text-encoder
  ;; C392 PR10b: memory operands on the bases with encoding quirks (%rsp and
  ;; %r12 need a SIB byte, %rbp and %r13 a zero 8-bit displacement) at
  ;; compressed (disp8 * N) and full displacements, VEX and EVEX.
  (let
    [scratch (arena.make)]
    [accepted : i64 0]
    [report : String ""]
    (for [form
      (array
        (array (cast 32 : i64) forms.vpaddq)
        (array 32 forms.vmovdqu-load)
        (array 32 forms.vmovups-store)
        (array 32 forms.vpmaskmovq-store)
        (array 64 forms.vpaddq-z)
        (array 64 forms.vmovups-z-load)
        (array 65 forms.vmovdqu64-z-store)
        (array 74 forms.vpbroadcastq-z)
        (array 64 forms.vbroadcastss-z))]
      (for [base (array (cast 4 : i64) 12 5 13 7)]
        (for [disp (array (cast 0 : i64) 8 64 96 -8 508 8128 -8192 8192)]
          (for [idx (array mir_obj.mir-no-reg 9)]
            (let
              [r : String
                (vec-form!
                  scratch
                  (&mut accepted)
                  (array-ref form 0)
                  mir_obj.mir-fp-vec-mem
                  (array-ref form 1)
                  11
                  base
                  idx
                  (+
                    (if (= idx mir_obj.mir-no-reg)
                      0
                      3)
                    (* 8 2))
                  disp)]
              (set! report (str_cat.str-cat report r)))))))
    (arena.destroy-safe! scratch)
    (test.assert-i64-eq (string.string-length (& report)) 0 report)
    (test.assert-i64-eq accepted 810 "vector memory forms accepted")))