;; Register spellings read back as canonical register ids.
(import compiler_abi)
(import stdlib.iterator)
(import stdlib.test)

(define (compiler-abi-caller-saved-gp-register?
  [abi : compiler_abi.CompilerRegTargetAbi]
  [convention : compiler_abi.CompilerCallConvention]
  [reg-id : i64]) : bool
  (or
    (= reg-id compiler_abi.compiler-reg-id-rax)
    (= reg-id compiler_abi.compiler-reg-id-rcx)
    (= reg-id compiler_abi.compiler-reg-id-rdx)
    (= reg-id compiler_abi.compiler-reg-id-r8)
    (= reg-id compiler_abi.compiler-reg-id-r9)
    (= reg-id compiler_abi.compiler-reg-id-r10)
    (= reg-id compiler_abi.compiler-reg-id-r11)
    (and
      (or
        (= reg-id compiler_abi.compiler-reg-id-rsi)
        (= reg-id compiler_abi.compiler-reg-id-rdi))
      (or
        (not (compiler_abi.compiler-abi-windows? abi))
        (compiler_abi.compiler-abi-internal? convention)))))

(define (compiler-abi-caller-saved-gp-register-id
  [abi : compiler_abi.CompilerRegTargetAbi]
  [convention : compiler_abi.CompilerCallConvention]
  [idx : i64]) : i64
  (match abi
    [(Linux)
      (cond
        [(= idx 0) compiler_abi.compiler-reg-id-rax]
        [(= idx 1) compiler_abi.compiler-reg-id-rcx]
        [(= idx 2) compiler_abi.compiler-reg-id-rdx]
        [(= idx 3) compiler_abi.compiler-reg-id-rsi]
        [(= idx 4) compiler_abi.compiler-reg-id-rdi]
        [(= idx 5) compiler_abi.compiler-reg-id-r8]
        [(= idx 6) compiler_abi.compiler-reg-id-r9]
        [(= idx 7) compiler_abi.compiler-reg-id-r10]
        [(= idx 8) compiler_abi.compiler-reg-id-r11]
        [else compiler_abi.compiler-reg-id-invalid])]
    [(Windows)
      (cond
        [(= idx 0) compiler_abi.compiler-reg-id-r9]
        [(= idx 1) compiler_abi.compiler-reg-id-rcx]
        [(= idx 2) compiler_abi.compiler-reg-id-rdx]
        [(= idx 3) compiler_abi.compiler-reg-id-rax]
        [(= idx 4) compiler_abi.compiler-reg-id-r8]
        [(= idx 5) compiler_abi.compiler-reg-id-r10]
        [(= idx 6) compiler_abi.compiler-reg-id-r11]
        [(not (compiler_abi.compiler-abi-internal? convention))
          compiler_abi.compiler-reg-id-invalid]
        [(= idx 7) compiler_abi.compiler-reg-id-rsi]
        [(= idx 8) compiler_abi.compiler-reg-id-rdi]
        [else compiler_abi.compiler-reg-id-invalid])]))

;; Every general-purpose spelling round-trips, and no other spelling decodes
;; as one.
(test
  register-spelling-ingress
  (for [reg (iterator.range 0 16)]
    (test.assert-i64-eq
      (compiler_abi.compiler-abi-gp-register-id-from-spelling
        (compiler_abi.compiler-abi-register-spelling reg))
      reg
      "general-purpose spelling round-trips"))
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