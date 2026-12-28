;; Register spellings read back as canonical register ids.
(import compiler_abi)
(import stdlib.iterator)
(import stdlib.test)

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