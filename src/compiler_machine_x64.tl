;; compiler_machine_x64.tl - typed post-register-allocation x86-64 machine
;; instructions and their assembly serializer (#7055).
;;
;; A record states its instruction completely: the opcode form, the operand
;; width, physical registers by encoding number, and the immediate. Registers
;; are `compiler_abi` register ids, whose general-purpose ids 0-15 are the
;; hardware encoding numbers rax..r15. The serializer reads only the record: it
;; never chooses a register, a width or a form.
;;
;; `compiler-machine-x64-check` decides whether a form can encode its operands.
;; `compiler-machine-x64-checked` is the construction boundary: an operand its
;; form cannot encode is a precise diagnostic, never a truncated immediate or an
;; inferred width.
;;
;; Extension rules. A new instruction enters as a variant with every operand
;; explicit, with an arm in each of `-check` and `-asm-line`, and with
;; assembler-derived golden text in compiler_machine_x64_tests. No variant
;; carries preformatted text or preencoded bytes; an instruction that has not
;; migrated stays backend text until its family does (#7022, #7028-#7031).
(import stdlib.byte_buf_core)
(import stdlib.io)
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(import compiler_abi)

(defenum MachineWidth
  (W32)
  (W64))

(defenum MachineInstr
  ;; `mov{l,q} %src, %dst` between general-purpose registers: width, dst, src.
  ;; The 32-bit form zero-extends into the destination's upper half.
  (MovRR MachineWidth i64 i64)
  ;; `mov{l,q} $imm, %dst`: width, dst, imm. `movl` zero-extends a 32-bit
  ;; immediate, 0 <= imm < 2^32; `movq` sign-extends one, -2^31 <= imm < 2^31.
  ;; A full-width immediate is a different form (#7022).
  (MovRI MachineWidth i64 i64))

(defenum MachineCheck
  (:must-use)
  (Ok)
  (Err String))

(define (compiler-machine-x64-gpr? [reg : i64]) : bool
  (and
    (>= reg compiler_abi.compiler-reg-id-rax)
    (<= reg compiler_abi.compiler-reg-id-r15)))

;; Whether `imm` is an immediate the `width` form of `mov $imm, %reg` encodes.
(define (compiler-machine-x64-mov-imm-fits? [width : MachineWidth] [imm : i64]) : bool
  (match width
    [(W32) (and (>= imm 0) (< imm 4294967296))]
    [(W64) (and (>= imm -2147483648) (< imm 2147483648))]))

(define (compiler-machine-x64-register-error [role : String] [reg : i64]) : MachineCheck
  (Err
    (str_cat.str-cat
      "machine: mov "
      role
      " "
      (string.int->string reg)
      " is not a general-purpose register")))

(define (compiler-machine-x64-check [instr : MachineInstr]) : MachineCheck
  (match instr
    [(MovRR _ dst src)
      (cond
        [(not (compiler-machine-x64-gpr? dst))
          (compiler-machine-x64-register-error "destination" dst)]
        [(not (compiler-machine-x64-gpr? src))
          (compiler-machine-x64-register-error "source" src)]
        [else (Ok)])]
    [(MovRI width dst imm)
      (cond
        [(not (compiler-machine-x64-gpr? dst))
          (compiler-machine-x64-register-error "destination" dst)]
        [(not (compiler-machine-x64-mov-imm-fits? width imm))
          (Err
            (str_cat.str-cat
              "machine: "
              (compiler-machine-x64-mnemonic width)
              " immediate "
              (string.int->string imm)
              " does not fit its 32-bit form"))]
        [else (Ok)])]))

;; `instr` itself, or an internal-error diagnostic naming why its form cannot
;; encode it.
(define (compiler-machine-x64-checked [instr : MachineInstr]) : MachineInstr
  (match (compiler-machine-x64-check instr)
    [(Ok) instr]
    [(Err message) (io.panic message)]))

(define (compiler-machine-x64-mnemonic [width : MachineWidth]) : String
  (match width
    [(W32) "movl"]
    [(W64) "movq"]))

(define (compiler-machine-x64-register-name [width : MachineWidth] [reg : i64]) : String
  (match width
    [(W64) (compiler_abi.compiler-abi-register-spelling reg)]
    [(W32)
      (cond
        [(= reg 0) "%eax"]
        [(= reg 1) "%ecx"]
        [(= reg 2) "%edx"]
        [(= reg 3) "%ebx"]
        [(= reg 4) "%esp"]
        [(= reg 5) "%ebp"]
        [(= reg 6) "%esi"]
        [(= reg 7) "%edi"]
        [(= reg 8) "%r8d"]
        [(= reg 9) "%r9d"]
        [(= reg 10) "%r10d"]
        [(= reg 11) "%r11d"]
        [(= reg 12) "%r12d"]
        [(= reg 13) "%r13d"]
        [(= reg 14) "%r14d"]
        [else "%r15d"])]))

;; An instruction's line of TypeLisp assembly is
;; `<head><source>, <destination>\n`, with the indent and mnemonic in `head`.
;; Consumers append the pieces to their own buffers, so a register move builds
;; no string.
(defstruct MachineAsmParts
  (head String)
  (source String)
  (destination String))

(define (compiler-machine-x64-asm-parts [instr : MachineInstr]) : MachineAsmParts
  (match instr
    [(MovRR width dst src)
      (MachineAsmParts
        (match width
          [(W32) "    movl "]
          [(W64) "    movq "])
        (compiler-machine-x64-register-name width src)
        (compiler-machine-x64-register-name width dst))]
    [(MovRI width dst imm)
      (MachineAsmParts
        (match width
          [(W32) "    movl $"]
          [(W64) "    movq $"])
        (string.int->string imm)
        (compiler-machine-x64-register-name width dst))]))

(define (compiler-machine-x64-push!
  [out : (&mut out byte_buf_core.ByteBufBuilder)]
  [value : i64]) : unit
  (byte_buf_core.byte-buf-builder-push out (cast (bit-and value 0xff) : u8)))

;; The instruction's line of TypeLisp assembly, with its indent and newline.
(define (compiler-machine-x64-asm-line [instr : MachineInstr]) : String
  (let
    [parts : MachineAsmParts (compiler-machine-x64-asm-parts instr)]
    (str_cat.str-cat parts.head parts.source ", " parts.destination "\n")))