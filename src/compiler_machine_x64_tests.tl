;; Golden assembly text for the typed x86-64 machine records (#7055).
;; Every line was accepted by GNU as: the serializer must print exactly it. The
;; cases cover every REX bit combination of both widths, the stack and frame
;; registers, and the imm32 boundaries of both immediate forms.
(import stdlib.iterator)
(import compiler_machine_x64 as mx)
(import compiler_abi)
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.test)

(define (mx-golden! [instr : mx.MachineInstr] [text : String]) : unit
  (let
    [parts : mx.MachineAsmParts (mx.compiler-machine-x64-asm-parts instr)]
    (test.assert-owned-string-eq
      (str_cat.str-cat parts.head parts.source ", " parts.destination)
      (str_cat.str-cat "    " (string.copy text))
      (str_cat.str-cat "machine x64 text: " (string.copy text)))))

(define (mx-rejects! [instr : mx.MachineInstr] [message : String]) : unit
  (match (mx.compiler-machine-x64-check instr)
    [(Ok) (test.assert-true false (str_cat.str-cat "accepted: " message))]
    [(Err actual)
      (test.assert-owned-string-eq actual message "machine x64 diagnostic")]))

(test
  machine-x64-mov-register-golden
  (mx-golden! (mx.MachineInstr.MovRR (W64) 3 0) "movq %rax, %rbx")
  (mx-golden! (mx.MachineInstr.MovRR (W64) 5 4) "movq %rsp, %rbp")
  (mx-golden! (mx.MachineInstr.MovRR (W64) 0 8) "movq %r8, %rax")
  (mx-golden! (mx.MachineInstr.MovRR (W64) 9 0) "movq %rax, %r9")
  (mx-golden! (mx.MachineInstr.MovRR (W64) 15 10) "movq %r10, %r15")
  (mx-golden! (mx.MachineInstr.MovRR (W32) 3 0) "movl %eax, %ebx")
  (mx-golden! (mx.MachineInstr.MovRR (W32) 0 8) "movl %r8d, %eax")
  (mx-golden! (mx.MachineInstr.MovRR (W32) 9 0) "movl %eax, %r9d")
  (mx-golden! (mx.MachineInstr.MovRR (W32) 15 10) "movl %r10d, %r15d"))

(test
  machine-x64-mov-immediate-golden
  (mx-golden! (mx.MachineInstr.MovRI (W32) 0 0) "movl $0, %eax")
  (mx-golden! (mx.MachineInstr.MovRI (W32) 1 1) "movl $1, %ecx")
  (mx-golden!
    (mx.MachineInstr.MovRI (W32) 7 2147483647)
    "movl $2147483647, %edi")
  (mx-golden!
    (mx.MachineInstr.MovRI (W32) 8 4294967295)
    "movl $4294967295, %r8d")
  (mx-golden! (mx.MachineInstr.MovRI (W64) 0 -1) "movq $-1, %rax")
  (mx-golden!
    (mx.MachineInstr.MovRI (W64) 2 -2147483648)
    "movq $-2147483648, %rdx")
  (mx-golden!
    (mx.MachineInstr.MovRI (W64) 6 2147483647)
    "movq $2147483647, %rsi")
  (mx-golden! (mx.MachineInstr.MovRI (W64) 15 0) "movq $0, %r15")
  (mx-golden! (mx.MachineInstr.MovRI (W64) 12 -7) "movq $-7, %r12"))

(test
  machine-x64-rejects-unencodable-operands
  (mx-rejects!
    (mx.MachineInstr.MovRI (W64) 0 2147483648)
    "machine: movq immediate 2147483648 does not fit its 32-bit form")
  (mx-rejects!
    (mx.MachineInstr.MovRI (W64) 0 -2147483649)
    "machine: movq immediate -2147483649 does not fit its 32-bit form")
  (mx-rejects!
    (mx.MachineInstr.MovRI (W32) 0 -1)
    "machine: movl immediate -1 does not fit its 32-bit form")
  (mx-rejects!
    (mx.MachineInstr.MovRI (W32) 0 4294967296)
    "machine: movl immediate 4294967296 does not fit its 32-bit form")
  (mx-rejects!
    (mx.MachineInstr.MovRR (W64) 32 0)
    "machine: mov destination 32 is not a general-purpose register")
  (mx-rejects!
    (mx.MachineInstr.MovRR (W32) 0 16)
    "machine: mov source 16 is not a general-purpose register")
  (mx-rejects!
    (mx.MachineInstr.MovRI (W64) -1 0)
    "machine: mov destination -1 is not a general-purpose register"))

;; The emission helpers that carry register spellings enter records through
;; `compiler-abi-register-id-from-spelling`: every general-purpose spelling
;; round-trips, and no other spelling decodes as one.
(test
  machine-x64-register-spelling-ingress
  (for [reg (iterator.range 0 16)]
    (test.assert-i64-eq
      (compiler_abi.compiler-abi-register-id-from-spelling
        (compiler_abi.compiler-abi-register-spelling reg))
      reg
      "general-purpose spelling round-trips"))
  (test.assert-i64-eq
    (compiler_abi.compiler-abi-register-id-from-spelling "%xmm3")
    (+ compiler_abi.compiler-reg-id-xmm-base 3)
    "xmm spelling keeps its class")
  (test.assert-i64-eq
    (compiler_abi.compiler-abi-gp-register-id-from-spelling "%r16")
    compiler_abi.compiler-reg-id-invalid
    "no r16")
  (test.assert-i64-eq
    (compiler_abi.compiler-abi-gp-register-id-from-spelling "%r1")
    compiler_abi.compiler-reg-id-invalid
    "no r1")
  (test.assert-i64-eq
    (compiler_abi.compiler-abi-gp-register-id-from-spelling "%rip")
    compiler_abi.compiler-reg-id-invalid
    "rip is not a general-purpose register")
  (test.assert-i64-eq
    (compiler_abi.compiler-abi-gp-register-id-from-spelling "%eax")
    compiler_abi.compiler-reg-id-invalid
    "a 32-bit spelling is not a 64-bit register id")
  (test.assert-i64-eq
    (compiler_abi.compiler-abi-gp-register-id-from-spelling "%xmm0")
    compiler_abi.compiler-reg-id-invalid
    "xmm is not general-purpose"))