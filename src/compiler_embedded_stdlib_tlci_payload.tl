;; Production compiler build input, generated before each self-host stage.
;;
;; TLCH v2 stores the prelude and independently loadable native entries behind
;; one authenticated index and shared Huffman model. The runtime decodes only
;; requested frames; inspection reconstructs the exact ordinary `.tlci` image.
(import compiler_build_identity as build_identity)

(include-bin
  embedded-stdlib-tlci-bytes
  "../target/embedded-stdlib-tlci/stdlib.tlci.tlch")

;; A named static array, not a literal: see compiler_build_identity.
(include-str-comptime
  embedded-stdlib-tlci-source-hash-input
  "../target/embedded-stdlib-tlci/source-hash.txt")

(define embedded-stdlib-tlci-source-hash-bytes : (Array u8 40)
  (build_identity.compiler-build-hash-array
    (embedded-stdlib-tlci-source-hash-input)))

(define (embedded-stdlib-tlci-source-hash) : String
  (unsafe
    (string-from-bytes
      (ptr-cast
        (__tl_array-data embedded-stdlib-tlci-source-hash-bytes)
        : (Ptr u8))
      40)))