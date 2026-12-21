;; The direct MIR encoder (`mir_obj.mir-encode-instr!`) must stay
;; byte-identical to the AT&T text encoder. Every non-branch MIR opcode form is
;; rendered as the text the MIR path once emitted and encoded both ways.
(import compiler_x64_encode as x64)
(import compiler_x64_encode_bytes as enc)
(import compiler_x64_mir_object as mir_obj)
(import compiler_x64_mir_print as mir_print)
(import stdlib.arena)
(import stdlib.byte_buf_core)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.test)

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
    [line : String (mir_print.mir-instr-format-placeholder (& ins))]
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
              [(= opcode mir_obj.mir-op-sys) 3]
              [(= opcode mir_obj.mir-op-atomic) 4]
              [(= opcode mir_obj.mir-op-fp) mir_obj.mir-fp-subop-count]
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
                        (< failures 12)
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

(test
  x64-mir-fp-all-subops-match-text-encoder
  ;; Exhaustive byte-exact + relocation parity for every mir-op-fp sub-op
  ;; (0..18), both f32/f64 widths, reg/mem/RIP-relative/extended-register
  ;; forms, and all flag combinations.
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
    (for [cc (iterator.range 0 mir_obj.mir-fp-subop-count)]
      (let
        [before : i64 accepted]
        (for [w (iterator.range 0 2)]
          (for [fl (iterator.range 0 8)]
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
          (cast mir_obj.mir-fp-subop-count : u8)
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
  x64-mir-fp-sse2-vector-subops-match-text-encoder
  ;; C392: every `mir-fp-vop` / `mir-fp-vimm` operation, the 128-bit
  ;; (`mir-fp-vec-flag`) load/store/move forms and `pmovmskb`, low and
  ;; extended registers, byte-exact against the text encoder.
  (let
    [scratch (arena.make)]
    [op (cast mir_obj.mir-op-fp : u8)]
    [pairs : (Array (Array i64 2) 4)
      (array (array 2 7) (array 9 0) (array 13 14) (array 6 6))]
    [imms : (Array i64 5) (array 0 1 32 238 255)]
    [accepted : i64 0]
    [failures : i64 0]
    [report : String ""]
    (for [p (iterator.range 0 4)]
      (let
        [d : i64 (array-ref (array-ref pairs p) 0)]
        [s : i64 (array-ref (array-ref pairs p) 1)]
        (for [k (iterator.range 0 mir_obj.mir-vop-count)]
          (let
            [failure
              (check-form!
                (mir_obj.MirInstr
                  op
                  16
                  (cast mir_obj.mir-fp-vop : u8)
                  (cast d : u8)
                  (cast s : u8)
                  0
                  0
                  (cast k : u8)
                  0)
                scratch
                (&mut accepted))]
            (when
              (> (string.string-length (& failure)) 0)
              (+= failures 1)
              (set! report (str_cat.str-cat report failure)))))
        (for [k (iterator.range 0 mir_obj.mir-vimm-count)]
          (for [m (iterator.range 0 5)]
            (let
              [failure
                (check-form!
                  (mir_obj.MirInstr
                    op
                    16
                    (cast mir_obj.mir-fp-vimm : u8)
                    (cast d : u8)
                    (cast s : u8)
                    0
                    0
                    (cast k : u8)
                    (array-ref imms m))
                  scratch
                  (&mut accepted))]
              (when
                (> (string.string-length (& failure)) 0)
                (+= failures 1)
                (set! report (str_cat.str-cat report failure))))))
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
        (let
          [failure
            (check-form!
              (mir_obj.MirInstr
                op
                4
                (cast mir_obj.mir-fp-x2g : u8)
                (cast d : u8)
                (cast s : u8)
                0
                0
                (cast mir_obj.mir-fp-vec-flag : u8)
                0)
              scratch
              (&mut accepted))]
          (when
            (> (string.string-length (& failure)) 0)
            (+= failures 1)
            (set! report (str_cat.str-cat report failure))))))
    (arena.destroy-safe! scratch)
    (test.assert-i64-eq failures 0 report)
    ;; 14 vops + 7x5 vimms + 5 vector moves (no f32 `movdqa`) + `pmovmskb`
    ;; per pair.
    (test.assert-i64-eq
      accepted
      (* 4 (+ 14 (+ 35 (+ 5 1))))
      "vector forms accepted")))

(define (vex-form!
  [scratch : arena.Arena]
  [accepted : (&mut i64)]
  [cc : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]
  [scale : i64]
  [flags : i64]
  [imm : i64]) : String
  (check-form!
    (mir_obj.MirInstr
      (cast mir_obj.mir-op-fp : u8)
      (cast mir_obj.mir-fp-vex-width : u8)
      (cast cc : u8)
      (cast d : u8)
      (cast s1 : u8)
      (cast s2 : u8)
      (cast scale : u8)
      (cast flags : u8)
      imm)
    scratch
    accepted))

(test
  x64-mir-fp-avx2-vex-forms-match-text-encoder
  ;; C392 PR10a: every VEX `mir-fp-vop` operation (YMM and the VEX.128 XMM
  ;; form, register and memory operands with VEX.vvvv in `scale`), the VEX
  ;; shifts / `vpshufd` / `vextracti128`, the 256-bit load/store/move in both
  ;; domains and `vmovq`, low and extended registers, byte-exact against the
  ;; text encoder.
  (let
    [scratch (arena.make)]
    [triples : (Array (Array i64 3) 4)
      (array (array 2 7 3) (array 9 0 13) (array 13 14 8) (array 6 6 6))]
    [accepted : i64 0]
    [report : String ""]
    (for [p (iterator.range 0 4)]
      (let
        [d : i64 (array-ref (array-ref triples p) 0)]
        [a : i64 (array-ref (array-ref triples p) 1)]
        [c : i64 (array-ref (array-ref triples p) 2)]
        [base : i64
          (if (= a 4)
            5
            a)]
        (for [k (iterator.range 0 mir_obj.mir-vop-vex-count)]
          (for [l0 (array (cast 0 : i64) mir_obj.mir-vex-l0-flag)]
            (let
              [fl : i64 (+ k l0)]
              [mfl : i64 (+ k (+ l0 mir_obj.mir-vop-mem-flag))]
              ;; Register form, `disp(base,idx,4)` and `disp(base)` with
              ;; VEX.vvvv = `c`.
              [r1 : String
                (vex-form!
                  scratch
                  (&mut accepted)
                  mir_obj.mir-fp-vop
                  d
                  a
                  c
                  0
                  fl
                  0)]
              [r2 : String
                (vex-form!
                  scratch
                  (&mut accepted)
                  mir_obj.mir-fp-vop
                  d
                  base
                  c
                  (+ 2 (* 8 c))
                  mfl
                  96)]
              [r3 : String
                (vex-form!
                  scratch
                  (&mut accepted)
                  mir_obj.mir-fp-vop
                  d
                  base
                  mir_obj.mir-no-reg
                  (* 8 c)
                  mfl
                  -8)]
              (set! report (str_cat.str-cat report r1 r2 r3)))))
        (for [k (iterator.range 0 mir_obj.mir-vimm-vex-count)]
          (for [l0 (array (cast 0 : i64) mir_obj.mir-vex-l0-flag)]
            (let
              [r : String
                (vex-form!
                  scratch
                  (&mut accepted)
                  mir_obj.mir-fp-vimm
                  d
                  a
                  c
                  0
                  (+ k l0)
                  (if (= k mir_obj.mir-vimm-pshufd)
                    177
                    32))]
              (set! report (str_cat.str-cat report r)))))
        (for [fl
          (array mir_obj.mir-fp-vec-int-flag mir_obj.mir-fp-vec-float-flag)]
          (let
            [r1 : String
              (vex-form!
                scratch
                (&mut accepted)
                mir_obj.mir-fp-load
                d
                base
                c
                3
                fl
                64)]
            [r2 : String
              (vex-form!
                scratch
                (&mut accepted)
                mir_obj.mir-fp-store
                c
                base
                d
                2
                fl
                -32)]
            [r3 : String
              (vex-form!
                scratch
                (&mut accepted)
                mir_obj.mir-fp-mov
                d
                a
                0
                0
                fl
                0)]
            (set! report (str_cat.str-cat report r1 r2 r3))))
        (for [cc (array mir_obj.mir-fp-g2x mir_obj.mir-fp-x2g)]
          (let
            [r : String
              (check-form!
                (mir_obj.MirInstr
                  (cast mir_obj.mir-op-fp : u8)
                  8
                  (cast cc : u8)
                  (cast d : u8)
                  (cast a : u8)
                  0
                  0
                  (cast mir_obj.mir-fp-vex-movq-flag : u8)
                  0)
                scratch
                (&mut accepted))]
            (set! report (str_cat.str-cat report r))))))
    (arena.destroy-safe! scratch)
    (test.assert-i64-eq (string.string-length (& report)) 0 report)
    (test.assert-true (> accepted 200) "VEX forms accepted")))

(test
  x64-mir-vex-written-xmm-for-ipra
  ;; C392 PR10a: `vzeroupper` keeps every XMM low half and a masked store
  ;; writes memory only, so neither records an XMM clobber; a YMM op records
  ;; its destination's XMM index.
  (let
    [op (cast mir_obj.mir-op-fp : u8)]
    [w (cast mir_obj.mir-fp-vex-width : u8)]
    [vop (cast mir_obj.mir-fp-vop : u8)]
    (test.assert-i64-eq
      (mir_obj.mir-instr-written-xmm
        (mir_obj.MirInstr
          op
          w
          vop
          0
          0
          0
          0
          (cast mir_obj.mir-vop-vzeroupper : u8)
          0))
      -1
      "vzeroupper writes no XMM")
    (test.assert-i64-eq
      (mir_obj.mir-instr-written-xmm
        (mir_obj.MirInstr
          op
          w
          vop
          7
          3
          (cast mir_obj.mir-no-reg : u8)
          (cast (* 8 6) : u8)
          (cast
            (+ mir_obj.mir-vop-vpmaskmovq-store mir_obj.mir-vop-mem-flag)
            : u8)
          0))
      -1
      "vpmaskmovq store writes no XMM")
    (test.assert-i64-eq
      (mir_obj.mir-instr-written-xmm
        (mir_obj.MirInstr op w vop 5 2 3 0 (cast mir_obj.mir-vop-paddq : u8) 0))
      5
      "vpaddq writes its destination")))

(test
  x64-mir-vex-sib-and-zero-disp-bases
  ;; C392 PR10b: VEX memory operands on the bases with encoding quirks: %rsp
  ;; and %r12 need a SIB byte, %rbp and %r13 a zero 8-bit displacement.
  (let
    [scratch (arena.make)]
    [accepted : i64 0]
    [report : String ""]
    (for [base (array (cast 4 : i64) 12 5 13)]
      (for [disp (array (cast 0 : i64) 32 -4096)]
        (for [idx (array mir_obj.mir-no-reg 9)]
          (let
            [sc : i64
              (if (= idx mir_obj.mir-no-reg)
                0
                3)]
            [r1 : String
              (vex-form!
                scratch
                (&mut accepted)
                mir_obj.mir-fp-vop
                11
                base
                idx
                (+ sc (* 8 2))
                (+ mir_obj.mir-vop-paddq mir_obj.mir-vop-mem-flag)
                disp)]
            [r2 : String
              (vex-form!
                scratch
                (&mut accepted)
                mir_obj.mir-fp-load
                3
                base
                idx
                sc
                mir_obj.mir-fp-vec-int-flag
                disp)]
            [r3 : String
              (vex-form!
                scratch
                (&mut accepted)
                mir_obj.mir-fp-store
                idx
                base
                12
                sc
                mir_obj.mir-fp-vec-float-flag
                disp)]
            (set! report (str_cat.str-cat report r1 r2 r3))))))
    (arena.destroy-safe! scratch)
    (test.assert-i64-eq (string.string-length (& report)) 0 report)
    (test.assert-i64-eq accepted 72 "VEX SIB / zero-disp forms accepted")))

(define (evex-form!
  [scratch : arena.Arena]
  [accepted : (&mut i64)]
  [width : i64]
  [cc : i64]
  [d : i64]
  [s1 : i64]
  [s2 : i64]
  [scale : i64]
  [flags : i64]
  [imm : i64]) : String
  (check-form!
    (mir_obj.MirInstr
      (cast mir_obj.mir-op-fp : u8)
      (cast width : u8)
      (cast cc : u8)
      (cast d : u8)
      (cast s1 : u8)
      (cast s2 : u8)
      (cast scale : u8)
      (cast flags : u8)
      imm)
    scratch
    accepted))

(test
  x64-mir-fp-avx512-evex-forms-match-text-encoder
  ;; C392 PR10b: every EVEX `mir-fp-vop` / `mir-fp-vimm` operation, the ZMM
  ;; load/store/move in both domains with and without an opmask (merging and
  ;; zeroing), the opmask operations, low and extended registers, and memory
  ;; operands on every base kind (%rsp/%r12 SIB, %rbp/%r13 zero displacement)
  ;; at compressed (disp8 * N) and full displacements, byte-exact against the
  ;; text encoder.
  (let
    [scratch (arena.make)]
    [triples : (Array (Array i64 3) 5)
      (array
        (array 2 7 3)
        (array 9 0 13)
        (array 13 14 8)
        (array 6 6 6)
        (array 1 12 5))]
    [disps : (Array i64 7) (array 0 64 96 -8 8128 -8192 8192)]
    [bases : (Array i64 4) (array 4 12 5 13)]
    [widths : (Array i64 4)
      (array
        mir_obj.mir-fp-evex-width
        (+ mir_obj.mir-fp-evex-width 1)
        (+ mir_obj.mir-fp-evex-width 7)
        (+ mir_obj.mir-fp-evex-width 10))]
    [accepted : i64 0]
    [report : String ""]
    (for [p (iterator.range 0 5)]
      (let
        [d : i64 (array-ref (array-ref triples p) 0)]
        [a : i64 (array-ref (array-ref triples p) 1)]
        [c : i64 (array-ref (array-ref triples p) 2)]
        (for [w widths]
          (for [k (iterator.range 0 mir_obj.mir-vop-evex-count)]
            (let
              [r1 : String
                (evex-form!
                  scratch
                  (&mut accepted)
                  w
                  mir_obj.mir-fp-vop
                  (pick-k k d)
                  (pick-k k a)
                  (pick-k k c)
                  0
                  k
                  0)]
              (set! report (str_cat.str-cat report r1))
              (for [base bases]
                (for [disp disps]
                  (let
                    [r2 : String
                      (evex-form!
                        scratch
                        (&mut accepted)
                        w
                        mir_obj.mir-fp-vop
                        (pick-k k d)
                        base
                        (if (= c 4)
                          mir_obj.mir-no-reg
                          c)
                        (+ 2 (* 8 a))
                        (+ k mir_obj.mir-vop-mem-flag)
                        disp)]
                    [r3 : String
                      (evex-form!
                        scratch
                        (&mut accepted)
                        w
                        mir_obj.mir-fp-vop
                        (pick-k k d)
                        base
                        mir_obj.mir-no-reg
                        (* 8 c)
                        (+ k mir_obj.mir-vop-mem-flag)
                        disp)]
                    (set! report (str_cat.str-cat report r2 r3)))))))
          (for [k
            (array mir_obj.mir-vimm-valignq mir_obj.mir-vimm-vextracti64x4)]
            (let
              [r : String
                (evex-form!
                  scratch
                  (&mut accepted)
                  w
                  mir_obj.mir-fp-vimm
                  d
                  a
                  c
                  0
                  k
                  5)]
              (set! report (str_cat.str-cat report r))))
          (for [fl
            (array mir_obj.mir-fp-vec-int-flag mir_obj.mir-fp-vec-float-flag)]
            (let
              [r3 : String
                (evex-form!
                  scratch
                  (&mut accepted)
                  w
                  mir_obj.mir-fp-mov
                  d
                  a
                  0
                  0
                  fl
                  0)]
              (set! report (str_cat.str-cat report r3))
              (for [base bases]
                (for [disp disps]
                  (let
                    [r1 : String
                      (evex-form!
                        scratch
                        (&mut accepted)
                        w
                        mir_obj.mir-fp-load
                        d
                        base
                        mir_obj.mir-no-reg
                        0
                        fl
                        disp)]
                    [r2 : String
                      (evex-form!
                        scratch
                        (&mut accepted)
                        w
                        mir_obj.mir-fp-store
                        (if (= a 4)
                          mir_obj.mir-no-reg
                          a)
                        base
                        d
                        3
                        fl
                        disp)]
                    (set! report (str_cat.str-cat report r1 r2))))))))))
    (arena.destroy-safe! scratch)
    (test.assert-i64-eq (string.string-length (& report)) 0 report)
    (test.assert-i64-eq accepted 17163 "EVEX forms accepted")))

;; An opmask operation's operands are opmask registers (k0..k7).
(define (pick-k [k : i64] [r : i64]) : i64
  (if (or
    (= k mir_obj.mir-vop-kandw)
    (= k mir_obj.mir-vop-kmovw-k2k)
    (= k mir_obj.mir-vop-vpcmpeqq-k))
    (bit-and r 7)
    r))

(test
  x64-mir-evex-written-xmm-for-ipra
  ;; C392 PR10b: an opmask write (compare, kandw, kmovw) records no XMM
  ;; clobber, a masked ZMM store none, and a ZMM op its destination's index.
  (let
    [op (cast mir_obj.mir-op-fp : u8)]
    [w (cast mir_obj.mir-fp-evex-width : u8)]
    [vop (cast mir_obj.mir-fp-vop : u8)]
    (for [k
      (array
        mir_obj.mir-vop-vpcmpeqq-k
        mir_obj.mir-vop-kandw
        mir_obj.mir-vop-kmovw-g2k
        mir_obj.mir-vop-kmovw-k2k)]
      (test.assert-i64-eq
        (mir_obj.mir-instr-written-xmm
          (mir_obj.MirInstr op w vop 3 1 2 0 (cast k : u8) 0))
        -1
        "an opmask write records no XMM"))
    (test.assert-i64-eq
      (mir_obj.mir-instr-written-xmm
        (mir_obj.MirInstr
          op
          (cast (+ mir_obj.mir-fp-evex-width 1) : u8)
          (cast mir_obj.mir-fp-store : u8)
          0
          7
          6
          0
          (cast mir_obj.mir-fp-vec-int-flag : u8)
          0))
      -1
      "a masked ZMM store writes no XMM")
    (test.assert-i64-eq
      (mir_obj.mir-instr-written-xmm
        (mir_obj.MirInstr
          op
          w
          vop
          9
          2
          3
          0
          (cast mir_obj.mir-vop-vpmullq : u8)
          0))
      9
      "vpmullq writes its destination")
    (test.assert-true
      (mir_obj.mir-fp-src1-gp?
        (mir_obj.MirInstr
          op
          w
          vop
          9
          3
          0
          0
          (cast mir_obj.mir-vop-vpbroadcastq-gp : u8)
          0))
      "vpbroadcastq from a GP reads GP src1")))