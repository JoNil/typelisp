;; compiler_x64_mir_object_tests.tl - Direct binary static data and ELF64/COFF64
;; parity tests for MirObjectUnit (#11277/#7055).
(import compiler_assemble_linux_x64 as linux_asm)
(import compiler_assemble_windows_x64 as windows_asm)
(import compiler_ast_types as ast)
(import compiler_backend as backend)
(import compiler_backend_runtime_prune as runtime_prune)
(import compiler_backend_state as be_state)
(import compiler_backend_test_support as test_support)
(import compiler_diagnostic as diagnostic)
(import compiler_intern as ci)
(import compiler_lower as lower)
(import compiler_object_archive as archive)
(import compiler_profile_state as profile_state)
(import compiler_linux_asm_layout as asm_layout)
(import compiler_linux_asm_reader as reader)
(import compiler_linux_asm_symbols as sym)
(import compiler_x64_mir_leaf as mir_leaf)
(import compiler_x64_mir_object as mir_obj)
(import compiler_x64_mir_print as mir_print)
(import compiler_x64_mir_shrink as mir_shrink)
(import linker_coff_object_reader as coff_reader)
(import linker_elf_object_reader as elf_reader)
(import stdlib.arena)
(import stdlib.byte_buf as buf)
(import stdlib.byte_buf_core as buf_core)
(import stdlib.fs)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as arg_symbols)
(import (hashmap.hashmap i64 i64) as tokens)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.test)
(import stdlib.text_buf)
(import stdlib.vector)
(import (vector.vector i64 core) as reps)

(unsafe
  (extern (tl_arena_poison_enable) : unit (:safe)))

(define (unwrap-object [res : archive.ResultObject]) : archive.Object
  (match res
    [(Ok obj) obj]
    [(Err reason) (io.panic reason)]))

(define (make-nasty-string) : String
  (let
    [b (buf_core.byte-buf-builder-new)]
    (buf_core.byte-buf-builder-push (&mut b) (cast 65 : u8))
    (buf_core.byte-buf-builder-push (&mut b) (cast 10 : u8))
    (buf_core.byte-buf-builder-push (&mut b) (cast 9 : u8))
    (buf_core.byte-buf-builder-push (&mut b) (cast 34 : u8))
    (buf_core.byte-buf-builder-push (&mut b) (cast 92 : u8))
    (buf_core.byte-buf-builder-push (&mut b) (cast 0 : u8))
    (buf_core.byte-buf-builder-push (&mut b) (cast 255 : u8))
    (buf_core.byte-buf-builder-push (&mut b) (cast 90 : u8))
    (buf_core.byte-buf-builder-finish-string (& b))))

;; The bytes up to the first -1.
(define (bytes-string [bytes : (& (Array i64 20))]) : String
  (let
    [b (buf_core.byte-buf-builder-new)]
    (for [k (iterator.range 0 20)]
      (when (< (array-ref bytes k) 0) (break))
      (buf_core.byte-buf-builder-push (&mut b) (cast (array-ref bytes k) : u8)))
    (buf_core.byte-buf-builder-finish-string (& b))))

(define (make-blob-bytes) : String
  (let
    [b (buf_core.byte-buf-builder-new)]
    (buf_core.byte-buf-builder-push (&mut b) (cast 0 : u8))
    (buf_core.byte-buf-builder-push (&mut b) (cast 1 : u8))
    (buf_core.byte-buf-builder-push (&mut b) (cast 127 : u8))
    (buf_core.byte-buf-builder-push (&mut b) (cast 128 : u8))
    (buf_core.byte-buf-builder-push (&mut b) (cast 255 : u8))
    (buf_core.byte-buf-builder-finish-string (& b))))

(define (build-shared-parity-sink [coff? : bool]) : mir_obj.MirObjectUnit
  (let
    [sink (mir_obj.mir-data-sink-new coff? false)]
    [nasty (make-nasty-string)]
    [blob (make-blob-bytes)]
    [data-sec (mir_obj.MirSectionSpec.Data)]
    [rodata-sec (mir_obj.MirSectionSpec.Rodata)]
    [no-sec (mir_obj.MirSectionSpec.NoSection)]
    ;; 1. Globals in .data and .comm
    (let
      [u0 (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-align! sink 8)
      (mir_obj.mir-data-sink-push-global! sink "g_init")
      (mir_obj.mir-data-sink-push-label! sink "g_init")
      (mir_obj.mir-data-sink-push-word-const! sink 42 8)
      (mir_obj.mir-data-sink-push-label! sink "g_priv")
      (mir_obj.mir-data-sink-push-word-symbol! sink ".L_str_0" 0 8)
      (mir_obj.mir-data-sink-push-word-const! sink 8 8)
      ;; StaticArray with raw bytes + string reloc + align 8
      (mir_obj.mir-data-sink-push-global! sink "g_arr")
      (mir_obj.mir-data-sink-push-label! sink "g_arr")
      (mir_obj.mir-data-sink-push-word-symbol!
        sink
        ".L_tl_array_data_g_arr"
        0
        8)
      (mir_obj.mir-data-sink-push-label! sink ".L_tl_array_data_g_arr")
      (let
        [r0 (mir_obj.mir-data-sink-append-raw-str! sink (& blob))]
        (mir_obj.mir-data-sink-push-bytes! sink r0 5))
      (mir_obj.mir-data-sink-push-word-symbol! sink ".L_str_alias" 0 8)
      (mir_obj.mir-data-sink-push-align! sink 8)
      (mir_obj.mir-data-sink-end-unit! sink (& data-sec) 0 u0))
    ;; .comm global
    (let
      [uc (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-global! sink "g_comm")
      (mir_obj.mir-data-sink-push-common! sink "g_comm" 24 8)
      (mir_obj.mir-data-sink-end-unit! sink (& no-sec) 0 uc))
    ;; 2. Byte blobs (non-empty + empty) in .data
    (let
      [ub (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-align! sink 8)
      (mir_obj.mir-data-sink-push-label! sink ".L_bytes_0")
      (let
        [rb (mir_obj.mir-data-sink-append-raw-str! sink (& blob))]
        (mir_obj.mir-data-sink-push-bytes! sink rb 5))
      (mir_obj.mir-data-sink-push-align! sink 8)
      (mir_obj.mir-data-sink-push-label! sink ".L_bytes_fat_0")
      (mir_obj.mir-data-sink-push-word-symbol! sink ".L_bytes_0" 0 8)
      (mir_obj.mir-data-sink-push-word-const! sink 5 8)
      (mir_obj.mir-data-sink-push-align! sink 8)
      (mir_obj.mir-data-sink-push-label! sink ".L_bytes_empty")
      (mir_obj.mir-data-sink-push-word-const! sink 0 1)
      (mir_obj.mir-data-sink-push-align! sink 8)
      (mir_obj.mir-data-sink-push-label! sink ".L_bytes_fat_empty")
      (mir_obj.mir-data-sink-push-word-symbol! sink ".L_bytes_empty" 0 8)
      (mir_obj.mir-data-sink-push-word-const! sink 0 8)
      (mir_obj.mir-data-sink-end-unit! sink (& data-sec) 0 ub))
    ;; 3. String literal with escapes/NULs + interior alias in .rodata/.rdata
    (let
      [us (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-label! sink ".L_str_0")
      (mir_obj.mir-data-sink-push-alias! sink ".L_str_alias" ".L_str_0" 3)
      (let
        [rs (mir_obj.mir-data-sink-append-raw-str! sink (& nasty))]
        (mir_obj.mir-data-sink-push-bytes! sink rs 8))
      (mir_obj.mir-data-sink-end-unit! sink (& rodata-sec) 2 us))
    ;; 4. String descriptor {ptr, len} in .rodata/.rdata
    (let
      [ud (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-align! sink 8)
      (mir_obj.mir-data-sink-push-label! sink ".L_str_desc_0")
      (mir_obj.mir-data-sink-push-word-symbol! sink ".L_str_0" 0 8)
      (mir_obj.mir-data-sink-push-word-const! sink 8 8)
      (mir_obj.mir-data-sink-end-unit! sink (& rodata-sec) 1 ud))
    ;; 5. Floats (f64 + f32 + sign bits) in .rodata/.rdata
    (let
      [uf (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-align! sink 8)
      (mir_obj.mir-data-sink-push-label! sink ".L_f64_0")
      (mir_obj.mir-data-sink-push-word-const! sink 4614256656552045848 8)
      (mir_obj.mir-data-sink-push-align! sink 4)
      (mir_obj.mir-data-sink-push-label! sink ".L_f32_0")
      (mir_obj.mir-data-sink-push-word-const! sink 1078530011 4)
      (mir_obj.mir-data-sink-push-align! sink 16)
      (mir_obj.mir-data-sink-push-label! sink ".L_f64_sign")
      (mir_obj.mir-data-sink-push-word-const! sink (shl (cast 1 : i64) 63) 8)
      (mir_obj.mir-data-sink-push-word-const! sink 0 8)
      (mir_obj.mir-data-sink-end-unit! sink (& rodata-sec) 0 uf))
    (mir_obj.mir-data-sink-finish
      sink
      (text_buf.append
        (text_buf.empty)
        ".text
    .globl entry_fn
entry_fn:
    leaq .L_str_desc_0(%rip), %rax
    leaq .L_bytes_fat_0(%rip), %rcx
    movsd .L_f64_0(%rip), %xmm0
    movss .L_f32_0(%rip), %xmm1
    xorpd .L_f64_sign(%rip), %xmm0
    movq g_init(%rip), %rdx
    movq g_comm(%rip), %rsi
    ret
"))))

(test
  mir-object-linux-elf64-static-data-byte-parity
  (let
    [unit-out (build-shared-parity-sink false)]
    [legacy-text
      ".text
    .globl entry_fn
entry_fn:
    leaq .L_str_desc_0(%rip), %rax
    leaq .L_bytes_fat_0(%rip), %rcx
    movsd .L_f64_0(%rip), %xmm0
    movss .L_f32_0(%rip), %xmm1
    xorpd .L_f64_sign(%rip), %xmm0
    movq g_init(%rip), %rdx
    movq g_comm(%rip), %rsi
    ret
    .data
    .balign 8
    .globl g_init
g_init:
    .quad 42
g_priv:
    .quad .L_str_0
    .quad 8
    .globl g_arr
g_arr:
    .quad .L_tl_array_data_g_arr
.L_tl_array_data_g_arr:
    .byte 0,1,127,128,255
    .quad .L_str_alias
    .balign 8
    .globl g_comm
    .comm g_comm, 24, 8
    .data
    .balign 8
.L_bytes_0:
    .byte 0,1,127,128,255
    .balign 8
.L_bytes_fat_0:
    .quad .L_bytes_0
    .quad 5
    .balign 8
.L_bytes_empty:
    .byte 0
    .balign 8
.L_bytes_fat_empty:
    .quad .L_bytes_empty
    .quad 0
    .section .rodata
.L_str_0:
    .set .L_str_alias, .L_str_0 + 3
    .ascii \"A\\n\\t\\\"\\\\\\000\\377Z\"
    .balign 8
.L_str_desc_0:
    .quad .L_str_0
    .quad 8
    .balign 8
.L_f64_0:
    .quad 4614256656552045848
    .balign 4
.L_f32_0:
    .long 1078530011
    .balign 16
.L_f64_sign:
    .quad 0x8000000000000000
    .quad 0
"]
    [direct
      (unwrap-object (mir_obj.mir-object-unit-assemble (& unit-out) false))]
    [legacy
      (unwrap-object
        (linux_asm.assemble-linux-x64-object (& legacy-text) false))]
    [direct-ar
      (unwrap-object (mir_obj.mir-object-unit-assemble (& unit-out) true))]
    [legacy-ar
      (unwrap-object (linux_asm.assemble-linux-x64-object (& legacy-text) true))]
    (test.assert-true
      (string.eq (& direct.bytes) (& legacy.bytes))
      "Linux ELF64 direct static data object must match the same input assembled from text byte-for-byte")
    (test.assert-true
      (string.eq (& direct-ar.bytes) (& legacy-ar.bytes))
      "Linux ELF64 archive direct object must match the same input assembled from text byte-for-byte")
    (test.assert-i64-eq
      direct-ar.exports.symbols.len
      legacy-ar.exports.symbols.len
      "Linux ELF64 archive export count must match")))

(test
  mir-object-windows-coff64-static-data-byte-parity
  (let
    [unit-out (build-shared-parity-sink true)]
    [legacy-text
      ".text
    .globl entry_fn
entry_fn:
    leaq .L_str_desc_0(%rip), %rax
    leaq .L_bytes_fat_0(%rip), %rcx
    movsd .L_f64_0(%rip), %xmm0
    movss .L_f32_0(%rip), %xmm1
    xorpd .L_f64_sign(%rip), %xmm0
    movq g_init(%rip), %rdx
    movq g_comm(%rip), %rsi
    ret
    .section .data,\"dw\"
    .balign 8
    .globl g_init
g_init:
    .quad 42
g_priv:
    .quad .L_str_0
    .quad 8
    .globl g_arr
g_arr:
    .quad .L_tl_array_data_g_arr
.L_tl_array_data_g_arr:
    .byte 0,1,127,128,255
    .quad .L_str_alias
    .balign 8
    .globl g_comm
    .comm g_comm, 24, 3
    .section .data,\"dw\"
    .balign 8
.L_bytes_0:
    .byte 0,1,127,128,255
    .balign 8
.L_bytes_fat_0:
    .quad .L_bytes_0
    .quad 5
    .balign 8
.L_bytes_empty:
    .byte 0
    .balign 8
.L_bytes_fat_empty:
    .quad .L_bytes_empty
    .quad 0
    .section .rdata,\"dr\"
.L_str_0:
    .set .L_str_alias, .L_str_0 + 3
    .ascii \"A\\n\\t\\\"\\\\\\000\\377Z\"
    .balign 8
.L_str_desc_0:
    .quad .L_str_0
    .quad 8
    .balign 8
.L_f64_0:
    .quad 4614256656552045848
    .balign 4
.L_f32_0:
    .long 1078530011
    .balign 16
.L_f64_sign:
    .quad 0x8000000000000000
    .quad 0
"]
    [direct
      (unwrap-object (mir_obj.mir-object-unit-assemble (& unit-out) false))]
    [legacy
      (unwrap-object
        (windows_asm.assemble-windows-x64-object (& legacy-text) false))]
    [direct-ar
      (unwrap-object (mir_obj.mir-object-unit-assemble (& unit-out) true))]
    [legacy-ar
      (unwrap-object
        (windows_asm.assemble-windows-x64-object (& legacy-text) true))]
    (test.assert-true
      (string.eq (& direct.bytes) (& legacy.bytes))
      "Windows COFF64 direct static data object must match the same input assembled from text byte-for-byte")
    (test.assert-true
      (string.eq (& direct-ar.bytes) (& legacy-ar.bytes))
      "Windows COFF64 archive direct object must match the same input assembled from text byte-for-byte")
    (test.assert-i64-eq
      direct-ar.exports.symbols.len
      legacy-ar.exports.symbols.len
      "Windows COFF64 archive export count must match")))

(test
  mir-object-sectioned-elf-and-comdat-coff-parity
  ;; ELF library sectioned rodata/data/bss
  (let
    [elf-sink (mir_obj.mir-data-sink-new false false)]
    (let
      [u1 (mir_obj.mir-data-sink-begin-unit elf-sink)]
      (mir_obj.mir-data-sink-push-align! elf-sink 8)
      (mir_obj.mir-data-sink-push-label! elf-sink "priv_ro")
      (mir_obj.mir-data-sink-push-word-const! elf-sink 7 8)
      (let
        [sec (mir_obj.MirSectionSpec.ElfSectionedRodata "priv_ro")]
        (mir_obj.mir-data-sink-end-unit! elf-sink (& sec) 0 u1)))
    (let
      [u2 (mir_obj.mir-data-sink-begin-unit elf-sink)]
      (mir_obj.mir-data-sink-push-align! elf-sink 8)
      (mir_obj.mir-data-sink-push-global! elf-sink "pub_data")
      (mir_obj.mir-data-sink-push-label! elf-sink "pub_data")
      (mir_obj.mir-data-sink-push-word-const! elf-sink 99 8)
      (let
        [sec (mir_obj.MirSectionSpec.ElfSectionedData "pub_data")]
        (mir_obj.mir-data-sink-end-unit! elf-sink (& sec) 0 u2)))
    (let
      [u3 (mir_obj.mir-data-sink-begin-unit elf-sink)]
      (mir_obj.mir-data-sink-push-align! elf-sink 16)
      (mir_obj.mir-data-sink-push-global! elf-sink "pub_bss")
      (mir_obj.mir-data-sink-push-label! elf-sink "pub_bss")
      (mir_obj.mir-data-sink-push-zero! elf-sink 32)
      (let
        [sec (mir_obj.MirSectionSpec.ElfSectionedBss "pub_bss")]
        (mir_obj.mir-data-sink-end-unit! elf-sink (& sec) 0 u3)))
    (let
      [elf-unit (mir_obj.mir-data-sink-finish elf-sink (text_buf.empty))]
      [elf-legacy
        ".section \".rodata.priv_ro\",\"a\",@progbits
    .balign 8
priv_ro:
    .quad 7
.section \".data.pub_data\",\"aw\",@progbits
    .balign 8
    .globl pub_data
pub_data:
    .quad 99
.section \".bss.pub_bss\",\"aw\",@nobits
    .balign 16
    .globl pub_bss
pub_bss:
    .zero 32
"]
      [direct
        (unwrap-object (mir_obj.mir-object-unit-assemble (& elf-unit) true))]
      [legacy
        (unwrap-object
          (linux_asm.assemble-linux-x64-object (& elf-legacy) true))]
      (test.assert-true
        (string.eq (& direct.bytes) (& legacy.bytes))
        "ELF sectioned rodata/data/bss must match the same input assembled from text byte-for-byte")))
  ;; Windows COFF COMDAT one_only rdata/data/bss
  (let
    [coff-sink (mir_obj.mir-data-sink-new true false)]
    (let
      [u1 (mir_obj.mir-data-sink-begin-unit coff-sink)]
      (mir_obj.mir-data-sink-push-align! coff-sink 8)
      (mir_obj.mir-data-sink-push-label! coff-sink "priv_ro")
      (mir_obj.mir-data-sink-push-word-const! coff-sink 7 8)
      (let
        [sec (mir_obj.MirSectionSpec.CoffComdatRdata "priv_ro")]
        (mir_obj.mir-data-sink-end-unit! coff-sink (& sec) 0 u1)))
    (let
      [u2 (mir_obj.mir-data-sink-begin-unit coff-sink)]
      (mir_obj.mir-data-sink-push-align! coff-sink 8)
      (mir_obj.mir-data-sink-push-global! coff-sink "pub_data")
      (mir_obj.mir-data-sink-push-label! coff-sink "pub_data")
      (mir_obj.mir-data-sink-push-word-const! coff-sink 99 8)
      (let
        [sec (mir_obj.MirSectionSpec.CoffComdatData "pub_data")]
        (mir_obj.mir-data-sink-end-unit! coff-sink (& sec) 0 u2)))
    (let
      [u3 (mir_obj.mir-data-sink-begin-unit coff-sink)]
      (mir_obj.mir-data-sink-push-align! coff-sink 16)
      (mir_obj.mir-data-sink-push-global! coff-sink "pub_bss")
      (mir_obj.mir-data-sink-push-label! coff-sink "pub_bss")
      (mir_obj.mir-data-sink-push-zero! coff-sink 32)
      (let
        [sec (mir_obj.MirSectionSpec.CoffComdatBss "pub_bss")]
        (mir_obj.mir-data-sink-end-unit! coff-sink (& sec) 0 u3)))
    (let
      [coff-unit (mir_obj.mir-data-sink-finish coff-sink (text_buf.empty))]
      [coff-legacy
        ".section .rdata,\"dr\",one_only,priv_ro
    .balign 8
priv_ro:
    .quad 7
.section .data,\"dw\",one_only,pub_data
    .balign 8
    .globl pub_data
pub_data:
    .quad 99
.section .bss,\"bw\",one_only,pub_bss
    .balign 16
    .globl pub_bss
pub_bss:
    .zero 32
"]
      [direct
        (unwrap-object (mir_obj.mir-object-unit-assemble (& coff-unit) true))]
      [legacy
        (unwrap-object
          (windows_asm.assemble-windows-x64-object (& coff-legacy) true))]
      (test.assert-true
        (string.eq (& direct.bytes) (& legacy.bytes))
        "Windows COFF COMDAT rdata/data/bss must match the same input assembled from text byte-for-byte"))))

(define (build-prune-test-unit [prune? : bool]) : mir_obj.MirObjectUnit
  (let
    [sink (mir_obj.mir-data-sink-new false prune?)]
    [data-sec (mir_obj.MirSectionSpec.Data)]
    [rodata-sec (mir_obj.MirSectionSpec.Rodata)]
    ;; Root global referencing .L_str_from_global
    (let
      [ug (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-align! sink 8)
      (mir_obj.mir-data-sink-push-global! sink "root_g")
      (mir_obj.mir-data-sink-push-label! sink "root_g")
      (mir_obj.mir-data-sink-push-word-symbol! sink ".L_str_from_global" 0 8)
      (mir_obj.mir-data-sink-end-unit! sink (& data-sec) 0 ug))
    ;; Tier 1 optional descriptors: one live, one dead
    (let
      [ud1 (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-align! sink 8)
      (mir_obj.mir-data-sink-push-label! sink ".L_str_desc_live")
      (mir_obj.mir-data-sink-push-word-symbol! sink ".L_str_from_desc" 0 8)
      (mir_obj.mir-data-sink-push-word-const! sink 12 8)
      (mir_obj.mir-data-sink-end-unit! sink (& rodata-sec) 1 ud1))
    (let
      [ud2 (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-align! sink 8)
      (mir_obj.mir-data-sink-push-label! sink ".L_str_desc_dead")
      (mir_obj.mir-data-sink-push-word-symbol! sink ".L_str_only_dead_desc" 0 8)
      (mir_obj.mir-data-sink-push-word-const! sink 22 8)
      (mir_obj.mir-data-sink-end-unit! sink (& rodata-sec) 1 ud2))
    ;; Tier 2 optional string byte units
    (let
      [us1 (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-label! sink ".L_str_from_desc")
      (let
        [r (mir_obj.mir-data-sink-append-raw-str! sink "LIVE_DESC_OK")]
        (mir_obj.mir-data-sink-push-bytes! sink r 12))
      (mir_obj.mir-data-sink-end-unit! sink (& rodata-sec) 2 us1))
    (let
      [us2 (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-label! sink ".L_str_alias_base")
      (mir_obj.mir-data-sink-push-alias!
        sink
        ".L_str_alias_hit"
        ".L_str_alias_base"
        5)
      (let
        [r (mir_obj.mir-data-sink-append-raw-str! sink "PREF_ALIAS_OK")]
        (mir_obj.mir-data-sink-push-bytes! sink r 13))
      (mir_obj.mir-data-sink-end-unit! sink (& rodata-sec) 2 us2))
    (let
      [us3 (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-label! sink ".L_str_from_global")
      (let
        [r (mir_obj.mir-data-sink-append-raw-str! sink "GLOBAL_LIVE")]
        (mir_obj.mir-data-sink-push-bytes! sink r 11))
      (mir_obj.mir-data-sink-end-unit! sink (& rodata-sec) 2 us3))
    (let
      [us4 (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-label! sink ".L_str_only_dead_desc")
      (let
        [r
          (mir_obj.mir-data-sink-append-raw-str! sink "DEAD_TRANSITIVE_STRING")]
        (mir_obj.mir-data-sink-push-bytes! sink r 22))
      (mir_obj.mir-data-sink-end-unit! sink (& rodata-sec) 2 us4))
    (let
      [us5 (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-label! sink ".L_str_completely_dead")
      (let
        [r (mir_obj.mir-data-sink-append-raw-str! sink "DEAD_DIRECT_STRING")]
        (mir_obj.mir-data-sink-push-bytes! sink r 18))
      (mir_obj.mir-data-sink-end-unit! sink (& rodata-sec) 2 us5))
    (mir_obj.mir-data-sink-finish
      sink
      (text_buf.append
        (text_buf.empty)
        ".text
    .globl entry_fn
entry_fn:
    leaq .L_str_desc_live(%rip), %rax
    leaq .L_str_alias_hit(%rip), %rcx
    ret
"))))

(test
  mir-object-closed-elf-optional-literal-pruning
  (let
    [pruned-unit (build-prune-test-unit true)]
    [kept-unit (build-prune-test-unit false)]
    [pruned-obj
      (unwrap-object (mir_obj.mir-object-unit-assemble (& pruned-unit) false))]
    [kept-obj
      (unwrap-object (mir_obj.mir-object-unit-assemble (& kept-unit) false))]
    [elf-bytes
      (buf.to-array (buf.from-string (string.copy (& pruned-obj.bytes))))]
    [req
      (elf_reader.ElfReadRequest
        (elf_reader.ElfIdentity 1 2)
        (elf_reader.default-limits))]
    (match (elf_reader.read-object (& elf-bytes) (& req))
      [(ReadFailed _)
        (test.assert-true false "pruned ELF64 object must parse cleanly")]
      [(ReadObject _) unit])
    (test.assert-true
      (string.contains (& pruned-obj.bytes) "LIVE_DESC_OK")
      "transitive string referenced by live descriptor must survive pruning")
    (test.assert-true
      (string.contains (& pruned-obj.bytes) "PREF_ALIAS_OK")
      "string unit referenced via interior .set alias must survive pruning")
    (test.assert-true
      (string.contains (& pruned-obj.bytes) "GLOBAL_LIVE")
      "string referenced by root global must survive pruning")
    (test.assert-true
      (not (string.contains (& pruned-obj.bytes) "DEAD_TRANSITIVE_STRING"))
      "string referenced only by pruned descriptor must be dropped")
    (test.assert-true
      (not (string.contains (& pruned-obj.bytes) "DEAD_DIRECT_STRING"))
      "unreferenced string literal must be dropped")
    (test.assert-true
      (string.contains (& kept-obj.bytes) "DEAD_DIRECT_STRING")
      "non-pruned build retains optional literals")))

(define (check-static-data-object!
  [source : (& str)]
  [target : be_state.CompilerBackendTarget]
  [closed-elf? : bool]) : unit
  (match (test_support.compiler-backend-lower-source-for-target
    (string.copy source)
    target)
    [(Ok prog spans owner)
      (let
        [pools (ast.ast-node-pool-reader-context-current)]
        [ps (profile_state.compiler-profile-state-new)]
        [bs-mir
          (be_state.compiler-backend-state-new
            (ci.intern-compat-state-capture-active))]
        (when
          closed-elf?
          (be_state.compiler-backend-state-set-closed-link! bs-mir true))
        (let
          [mir-out
            (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
              bs-mir
              pools
              prog
              target
              (be_state.CompilerBackendMode.Scalar)
              spans
              false
              false
              ps)
              [(Ok u) u]
              [(Err _) (io.panic "mir object emit failed")])]
          [mir-obj-bytes
            (unwrap-object (mir_obj.mir-object-unit-assemble (& mir-out) false))]
          (test.assert-true
            (> mir-out.units.len 0)
            "MirObjectUnit must contain direct static data units")
          (test.assert-true
            (> mir-out.raw-bytes.len 0)
            "MirObjectUnit must contain raw static data bytes")
          (test.assert-true
            (not
              (string.contains (& mir-out.legacy-asm) "DIRECT_BYPASS_SENTINEL"))
            "MirObjectUnit runtime text must not serialize user static string bytes")
          (test.assert-true
            (string.contains (& mir-obj-bytes.bytes) "DIRECT_BYPASS_SENTINEL")
            "Assembled MirObjectUnit binary must contain raw user string bytes")
          (lower.compiler-lower-arena-state-release!
            (lower.compiler-lower-state-arenas owner))))]
    [(Err _) (io.panic "lower failed in static data test")]))

(test
  mir-object-static-data-end-to-end-linux-and-windows
  (let
    [src
      "(define g_num : i64 123)
(define g_str : String \"DIRECT_BYPASS_SENTINEL\\n\\t\\\"\")
(define g_flt : f64 3.5)
(define g_arr : (Array String 2) (array \"ARR_STR_0\" \"ARR_STR_1\"))
(define (take-str [_s : (& str)]) : i64 7)
(define (main) : i64
  (let [f : f32 (cast 1.25 : f32)]
    (+ g_num (+ (cast f : i64) (+ (cast g_flt : i64) (take-str (& \"BORROWED_DESC_STR\")))))))
"]
    (check-static-data-object!
      (& src)
      (be_state.CompilerBackendTarget.Linux)
      false)
    (check-static-data-object!
      (& src)
      (be_state.CompilerBackendTarget.Linux)
      true)
    (check-static-data-object!
      (& src)
      (be_state.CompilerBackendTarget.Windows)
      false)))

(test
  mir-object-call-jmp-and-win64-seh-pdata-xdata
  (let
    [build-fn
      (lambda ([coff : bool] [big? : bool]) : mir_obj.MirObjectUnit
        (let
          [sink (mir_obj.mir-data-sink-new coff false)]
          [b (mir_obj.mir-fn-builder-new)]
          [cal-sid (mir_obj.mir-fn-builder-intern-sym! (&mut b) "ext_callee")]
          [tail-sid (mir_obj.mir-fn-builder-intern-sym! (&mut b) "ext_tail")]
          [frame : i64
            (if big?
              4104
              40)]
          (mir_obj.mir-fn-builder-begin-block! (&mut b))
          (mir_obj.mir-fn-builder-push-instr!
            (&mut b)
            mir_obj.mir-op-push-r
            8
            0
            0
            3
            0
            0
            0
            0)
          (if (and coff big?)
            (let
              [chk (mir_obj.mir-fn-builder-intern-sym! (&mut b) "__chkstk")]
              (mir_obj.mir-fn-builder-push-instr!
                (&mut b)
                mir_obj.mir-op-mov-ri
                8
                0
                0
                0
                0
                0
                0
                frame)
              (mir_obj.mir-fn-builder-push-instr!
                (&mut b)
                mir_obj.mir-op-call-sym
                0
                0
                0
                0
                0
                0
                0
                chk)
              (mir_obj.mir-fn-builder-push-instr!
                (&mut b)
                mir_obj.mir-op-alu-rr
                8
                mir_obj.mir-alu-sub
                4
                0
                0
                0
                0
                0))
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b)
              mir_obj.mir-op-alu-ri
              8
              mir_obj.mir-alu-sub
              4
              0
              0
              0
              0
              frame))
          (when
            coff
            (mir_obj.mir-fn-builder-set-seh! (&mut b) 1 frame b.instrs.len))
          (mir_obj.mir-fn-builder-push-instr!
            (&mut b)
            mir_obj.mir-op-call-sym
            0
            0
            0
            0
            0
            0
            0
            cal-sid)
          (mir_obj.mir-fn-builder-push-instr!
            (&mut b)
            mir_obj.mir-op-inc
            8
            0
            0
            0
            0
            0
            0
            0)
          (mir_obj.mir-fn-builder-push-instr!
            (&mut b)
            mir_obj.mir-op-dec
            8
            0
            0
            0
            0
            0
            0
            0)
          (mir_obj.mir-fn-builder-push-instr!
            (&mut b)
            mir_obj.mir-op-alu-ri
            8
            mir_obj.mir-alu-add
            4
            0
            0
            0
            0
            frame)
          (mir_obj.mir-fn-builder-push-instr!
            (&mut b)
            mir_obj.mir-op-pop-r
            8
            0
            3
            0
            0
            0
            0
            0)
          (mir_obj.mir-fn-builder-push-instr!
            (&mut b)
            mir_obj.mir-op-jmp-sym
            0
            0
            0
            0
            0
            0
            0
            tail-sid)
          (mir_obj.mir-fn-builder-commit! sink "mir_caller" false false 1 (& b))
          (mir_obj.mir-data-sink-finish sink (text_buf.empty))))]
    [lin-mir (build-fn false false)]
    [lin-obj
      (unwrap-object (mir_obj.mir-object-unit-assemble (& lin-mir) false))]
    [lin-ref-asm
      ".text\n.globl mir_caller\n.type mir_caller,@function\nmir_caller:\n    pushq %rbx\n    subq $40, %rsp\n    call ext_callee\n    incq %rax\n    decq %rax\n    addq $40, %rsp\n    popq %rbx\n    jmp ext_tail\n.size mir_caller, .-mir_caller\n"]
    [lin-ref
      (unwrap-object
        (linux_asm.assemble-linux-x64-object (& lin-ref-asm) false))]
    [win-sm (build-fn true false)]
    [win-sm-obj
      (unwrap-object (mir_obj.mir-object-unit-assemble (& win-sm) false))]
    [win-sm-ref-asm
      ".text\n.globl mir_caller\nmir_caller:\n    pushq %rbx\n    subq $40, %rsp\n    call ext_callee\n    incq %rax\n    decq %rax\n    addq $40, %rsp\n    popq %rbx\n    jmp ext_tail\n.L_tl_seh_end_0:\n    .pushsection .xdata,\"dr\"\n    .p2align 2\n.L_tl_xdata_0:\n    .byte 1, 5, 2, 0\n    .byte 5, 66\n    .byte 1, 48\n    .popsection\n    .pushsection .pdata,\"dr\"\n    .rva mir_caller, .L_tl_seh_end_0, .L_tl_xdata_0\n    .popsection\n"]
    [win-sm-ref
      (unwrap-object
        (windows_asm.assemble-windows-x64-object (& win-sm-ref-asm) false))]
    [win-big (build-fn true true)]
    [win-big-obj
      (unwrap-object (mir_obj.mir-object-unit-assemble (& win-big) false))]
    [win-big-ref-asm
      ".text\n.globl mir_caller\nmir_caller:\n    pushq %rbx\n    movl $4104, %eax\n    call __chkstk\n    subq %rax, %rsp\n    call ext_callee\n    incq %rax\n    decq %rax\n    addq $4104, %rsp\n    popq %rbx\n    jmp ext_tail\n.L_tl_seh_end_0:\n    .pushsection .xdata,\"dr\"\n    .p2align 2\n.L_tl_xdata_0:\n    .byte 1, 14, 3, 0\n    .byte 14, 1, 1, 2\n    .byte 1, 48\n    .byte 0, 0\n    .popsection\n    .pushsection .pdata,\"dr\"\n    .rva mir_caller, .L_tl_seh_end_0, .L_tl_xdata_0\n    .popsection\n"]
    [win-big-ref
      (unwrap-object
        (windows_asm.assemble-windows-x64-object (& win-big-ref-asm) false))]
    (test.assert-true
      (string.eq (& lin-obj.bytes) (& lin-ref.bytes))
      "Linux ELF64 call/jmp/push/pop/inc/dec MIR must match reference assembly byte-for-byte")
    (test.assert-true
      (string.eq (& win-sm-obj.bytes) (& win-sm-ref.bytes))
      "Windows COFF64 SEH (.pdata/.xdata) MIR must match reference assembly byte-for-byte")
    (test.assert-true
      (string.eq (& win-big-obj.bytes) (& win-big-ref.bytes))
      "Windows COFF64 __chkstk SEH MIR must match reference assembly byte-for-byte")))

;; The whole object against the text form: ELF addends and COFF REL32 fields, also
;; with an immediate after the relocated field.
(test
  mir-rip-operands-match-elf-and-coff
  (for [win? (array false true)]
    (let
      [sink (mir_obj.mir-data-sink-new win? false)]
      [b (mir_obj.mir-fn-builder-new)]
      [x : i64 (mir_leaf.sym-addr! (&mut b) "ext_x").disp]
      [y : i64 (mir_leaf.sym-addr! (&mut b) "ext_y").disp]
      [rip : i64 mir_obj.mir-rip-reg]
      [nr : i64 mir_obj.mir-no-reg]
      [body : String
        "    movsbq ext_x+7(%rip), %rax
    movq %r9, ext_y+16(%rip)
    cmpq %r9, ext_x+2147483640(%rip)
    addq ext_y+8(%rip), %rcx
    movups ext_x+24(%rip), %xmm2
    cmpq $-1, ext_x(%rip)
    cmpb $200, ext_y+2040(%rip)
    movl $4294967295, ext_y+8(%rip)
    movw $513, ext_x(%rip)
    leaq ext_x+3(%rip), %rdi
    ret
"]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_leaf.mem! (&mut b) mir_obj.mir-op-load 1 0 rip nr 0 1 (+ x 7))
      (mir_leaf.mem! (&mut b) mir_obj.mir-op-store-r 8 nr rip 9 0 0 (+ y 16))
      (mir_leaf.mem!
        (&mut b)
        mir_obj.mir-op-cmp-mr
        8
        9
        rip
        nr
        0
        0
        (+ x 2147483640))
      (mir_leaf.mem! (&mut b) mir_obj.mir-op-alu-rm 8 1 rip nr 0 0 (+ y 8))
      (mir_leaf.mem! (&mut b) mir_obj.mir-op-load-xmm 16 2 rip nr 0 0 (+ x 24))
      (mir_leaf.mem-imm! (&mut b) mir_obj.mir-op-cmp-mi 8 rip nr 0 x -1)
      (mir_leaf.mem-imm!
        (&mut b)
        mir_obj.mir-op-cmp-mi
        1
        rip
        nr
        0
        (+ y 2040)
        200)
      (mir_leaf.mem-imm!
        (&mut b)
        mir_obj.mir-op-store-i
        4
        rip
        nr
        0
        (+ y 8)
        4294967295)
      (mir_leaf.mem-imm! (&mut b) mir_obj.mir-op-store-i 2 rip nr 0 x 513)
      (mir_leaf.mem! (&mut b) mir_obj.mir-op-lea-idx 8 7 rip nr 0 0 (+ x 3))
      (mir_leaf.br! (&mut b) mir_obj.mir-op-ret 0 0)
      ;; A symbol index of another function's, so the commit moves the indexes.
      (let
        [other (mir_obj.mir-fn-builder-new)]
        (mir_obj.mir-fn-builder-intern-sym! (&mut other) "unused")
        (mir_obj.mir-fn-builder-begin-block! (&mut other))
        (mir_leaf.br! (&mut other) mir_obj.mir-op-ret 0 0)
        (mir_obj.mir-fn-builder-commit! sink "first" false false 1 (& other)))
      (mir_obj.mir-fn-builder-commit! sink "probe" false false 1 (& b))
      (let
        [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
        [reference
          (unwrap-object
            (if win?
              (windows_asm.assemble-windows-x64-object
                (&
                  (str_cat.str-cat
                    ".text\n.globl first\nfirst:\n    ret\n.globl probe\nprobe:\n"
                    (& body)))
                false)
              (linux_asm.assemble-linux-x64-object
                (&
                  (str_cat.str-cat
                    ".text\n.globl first\n.type first,@function\nfirst:\n    ret\n.size first, .-first\n.globl probe\n.type probe,@function\nprobe:\n"
                    (& body)
                    ".size probe, .-probe\n"))
                false)))]
        (test.assert-true
          (string.eq (& obj.bytes) (& reference.bytes))
          (if win?
            "COFF %rip operands"
            "ELF %rip operands"))))))

;; Folds and shared tails tell %rip operands apart by symbol name, offset and
;; immediate; the symbols' indexes always differ.
(test
  mir-shrink-compares-rip-operands
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [rip : i64 mir_obj.mir-rip-reg]
    [nr : i64 mir_obj.mir-no-reg]
    (for [i (iterator.range 0 6)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        [x : i64
          (mir_leaf.sym-addr!
            (&mut b)
            (if (= i 2)
              "y"
              "x")).disp]
        [z : i64 (mir_leaf.sym-addr! (&mut b) "z").disp]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (mir_leaf.mem!
          (&mut b)
          mir_obj.mir-op-load
          8
          0
          rip
          nr
          0
          0
          (+
            x
            (if (= i 3)
              16
              8)))
        (mir_leaf.mem-imm!
          (&mut b)
          mir_obj.mir-op-store-i
          8
          rip
          nr
          0
          (+
            z
            (if (= i 5)
              8
              0))
          (if (= i 4)
            1
            -1))
        (mir_leaf.br! (&mut b) mir_obj.mir-op-ret 0 0)
        (mir_obj.mir-fn-builder-commit!
          sink
          (& (str_cat.str-cat "f" (string.int->string i)))
          false
          false
          1
          (& b))))
    (mir_shrink.fold-identical-functions!
      sink.address
      (& (__tl_make-array i64 0)))
    (mir_shrink.merge-tails! sink.address true true)
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (test.assert-i64-eq u.fn-fold.len 6 "one pair folds")
      (for [i (iterator.range 0 6)]
        (test.assert-i64-eq
          (array-ref u.fn-fold.slots i)
          (if (= i 1)
            0
            -1)
          "only the same operands fold"))
      (test.assert-i64-eq u.fn-tail.len 18 "tails are shared")
      (for [i (iterator.range 2 6)]
        (test.assert-i64-eq
          (array-ref u.fn-tail.slots (* 3 i))
          0
          "the load differs")
        (test.assert-i64-eq
          (array-ref u.fn-tail.slots (+ (* 3 i) 1))
          (if (< i 4)
            -3
            0)
          "the store is shared when its offset and immediate match")))))

;; `head`, then a 10-byte tail: addq $9, %rax; call ext; ret. An `abort?`
;; call carries an abort row.
(define (shrink-test-commit!
  [sink : mir_obj.MirDataSinkHandle]
  [name : (& str)]
  [head : i64]
  [abort? : bool]) : unit
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [ext (mir_obj.mir-fn-builder-intern-sym! (&mut b) "ext")]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-mov-ri
      8
      0
      0
      0
      0
      0
      0
      head)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-alu-ri
      8
      mir_obj.mir-alu-add
      0
      0
      0
      0
      0
      9)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-call-sym
      0
      0
      0
      0
      0
      0
      0
      ext)
    (when
      abort?
      (mir_obj.mir-fn-builder-add-abort-row! (&mut b) 1 1 "shrink.tl" "abort"))
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-ret
      0
      0
      0
      0
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-commit! sink name false false 16 (& b))))

;; `fd`: leaq target(%rip), %rax; ret.
(define (shrink-test-commit-taker!
  [sink : mir_obj.MirDataSinkHandle]
  [target : (& str)]) : unit
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [t (mir_obj.mir-fn-builder-intern-sym! (&mut b) target)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-lea-sym
      8
      0
      0
      0
      0
      0
      0
      t)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-ret
      0
      0
      0
      0
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-commit! sink "fd" false false 16 (& b))))

;; The twins fa and fb, folded with `exports`: fb's fold, or -1.
(define (shrink-test-fold-fb
  [sink : mir_obj.MirDataSinkHandle]
  [exports : (& (__tl_dyn-array i64))]) : i64
  (mir_shrink.fold-identical-functions! sink.address exports)
  (let
    [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
    (if (> ou.fn-fold.len 1)
      (array-ref ou.fn-fold.slots 1)
      -1)))

(define (shrink-test-position [image : (& asm_layout.Image)] [name : (& str)]) : i64
  (let
    [id : i64 (sym.lookup-named (& image.table) name)]
    [pos (array-ref image.table.entries.slots id).position]
    (+ (* pos.section 1000000) (+ (* pos.fragment 1000) pos.delta))))

(test
  mir-shrink-folds-identical-functions-and-shares-tails
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [exports : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    (shrink-test-commit! sink "fa" 7 false)
    (shrink-test-commit! sink "fb" 7 false)
    (shrink-test-commit! sink "fc" 5 false)
    (mir_shrink.fold-identical-functions! sink.address (& exports))
    (mir_shrink.merge-tails! sink.address true true)
    (let
      [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      [parser (reader.new-reader)]
      (test.assert-true
        (and
          (= ou.fn-fold.len 3)
          (= (array-ref ou.fn-fold.slots 0) -1)
          (= (array-ref ou.fn-fold.slots 1) 0)
          (= (array-ref ou.fn-fold.slots 2) -1))
        "fb folds into its identical twin fa; fc keeps its body")
      (test.assert-true
        (and
          (= ou.fn-tail.len 12)
          (= (array-ref ou.fn-tail.slots 1) 1)
          (= (array-ref ou.fn-tail.slots 9) -3))
        "fc's 10-byte addq/call/ret tail jumps into fa's copy")
      (match (mir_obj.mir-emit-all-functions-tracked!
        (&mut parser.image)
        (&mut parser.unwind)
        (&mut parser.debug)
        (&mut parser.codeview)
        (& ou)
        (&mut (__tl_make-array sym.Position 0))
        (&mut (__tl_make-array sym.Position 0)))
        [(Ok _) unit]
        [(Err reason) (io.panic reason)])
      (test.assert-true
        (=
          (shrink-test-position (& parser.image) "fa")
          (shrink-test-position (& parser.image) "fb"))
        "the folded symbol is defined at its twin's body")
      (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))
      (set! ou.coff true)
      (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))
      unit)))

(test
  mir-shrink-keeps-observable-addresses-and-abort-calls
  (let
    [none : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [lea-sink (mir_obj.mir-data-sink-new false false)]
    [word-sink (mir_obj.mir-data-sink-new false false)]
    [export-sink (mir_obj.mir-data-sink-new false false)]
    [exports : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (set! (array-ref exports 0) (runtime_prune.fold-symbol-hash "fb"))
    (shrink-test-commit! lea-sink "fa" 7 false)
    (shrink-test-commit! lea-sink "fb" 7 false)
    (shrink-test-commit-taker! lea-sink "fb")
    (test.assert-i64-eq
      (shrink-test-fold-fb lea-sink (& none))
      -1
      "a leaq of fb keeps its own body")
    (shrink-test-commit! word-sink "fa" 7 false)
    (shrink-test-commit! word-sink "fb" 7 false)
    (mir_obj.mir-data-sink-push-word-symbol! word-sink "fb" 0 8)
    (test.assert-i64-eq
      (shrink-test-fold-fb word-sink (& none))
      -1
      "a data word holding fb keeps its own body")
    (shrink-test-commit! export-sink "fa" 7 false)
    (shrink-test-commit! export-sink "fb" 7 false)
    (test.assert-i64-eq
      (shrink-test-fold-fb export-sink (& exports))
      -1
      "an exported fb keeps its own body"))
  ;; The plan folds fb, but runtime text takes its address.
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [none : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    (shrink-test-commit! sink "fa" 7 false)
    (shrink-test-commit! sink "fb" 7 false)
    (mir_shrink.fold-identical-functions! sink.address (& none))
    (let
      [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      [parser (reader.new-reader)]
      (test.assert-true
        (and (= ou.fn-fold.len 2) (= (array-ref ou.fn-fold.slots 1) 0))
        "the MIR plan folds fb into fa")
      (match (reader.parse-final!
        (&mut parser)
        ".text\nuser:\n\tleaq fb(%rip), %rax\n\tret\n")
        [(Ok _) unit]
        [(Err reason) (io.panic reason)])
      (match (mir_obj.mir-emit-all-functions-tracked!
        (&mut parser.image)
        (&mut parser.unwind)
        (&mut parser.debug)
        (&mut parser.codeview)
        (& ou)
        (&mut (__tl_make-array sym.Position 0))
        (&mut (__tl_make-array sym.Position 0)))
        [(Ok _) unit]
        [(Err reason) (io.panic reason)])
      (test.assert-true
        (!=
          (shrink-test-position (& parser.image) "fa")
          (shrink-test-position (& parser.image) "fb"))
        "a runtime-text leaq of fb keeps its own body at encode")))
  ;; The 10-byte suffixes match, but their calls carry abort rows (keyed by
  ;; return pc): only the 1-byte `ret` could be shared.
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    (shrink-test-commit! sink "fa" 7 true)
    (shrink-test-commit! sink "fc" 5 true)
    (mir_shrink.merge-tails! sink.address true true)
    (let
      [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (test.assert-i64-eq
        ou.fn-tail.len
        0
        "a call with an abort row ends a shared tail")
      (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))
      unit)))

;; `movq %rbx, %rdi`, three `movq off(%rsp), %rax`-style loads from `base`,
;; `call callee`, ret.
(define (outline-test-commit!
  [sink : mir_obj.MirDataSinkHandle]
  [name : (& str)]
  [cold? : bool]) : unit
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [callee (mir_obj.mir-fn-builder-intern-sym! (&mut b) "callee")]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-mov-rr
      8
      0
      7
      3
      0
      0
      0
      0)
    (for [k (iterator.range 0 3)]
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-load
        8
        0
        k
        4
        mir_obj.mir-no-reg
        0
        0
        (+ 16 (* k 8))))
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-call-sym
      0
      0
      0
      0
      0
      0
      0
      callee)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-ret
      0
      0
      0
      0
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-commit! sink name false cold? 1 (& b))))

(test
  mir-shrink-outlines-cold-runs-only
  (for [cold (iterator.range 0 2)]
    (let
      [sink (mir_obj.mir-data-sink-new false false)]
      (outline-test-commit!
        sink
        (& (be_state.compiler-backend-user-symbol-uncached "mir.tl:outline_0"))
        (= cold 1))
      (outline-test-commit! sink "fb" (= cold 1))
      (outline-test-commit! sink "fc" (= cold 1))
      (mir_shrink.outline-runs! sink.address false)
      (let
        [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        (test.assert-i64-eq
          ou.fn-units.len
          (+ 3 cold)
          "one helper for cold functions, none for unaligned warm ones")
        (when
          (= cold 1)
          (test.assert-true
            (and
              (string.eq
                (& (array-ref ou.fn-units.slots 0).symbol)
                "_tl_mir_outline_0")
              (= (array-ref ou.fn-units.slots 3).helper 0)
              (=
                (cast (array-ref ou.fn-instrs.slots 0).op : i64)
                mir_obj.mir-op-call-helper)
              (= ou.fn-syms.len 3))
            "mir.tl's outline_0 keeps its symbol and the helper uses a private label")
          (test.assert-i64-eq
            (array-ref ou.fn-units.slots 0).instr-len
            3
            "the run becomes one call")
          (test.assert-i64-eq
            (array-ref
              ou.fn-instrs.slots
              (+ (array-ref ou.fn-units.slots 3).instr-start 1)).imm
            24
            "the helper reads 8 bytes past the caller's offset"))
        (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))
        (set! ou.coff true)
        (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))
        unit))))

(test
  mir-shrink-keeps-warm-call-free-returns-inline
  (for [mode (iterator.range 0 3)]
    (let
      [sink (mir_obj.mir-data-sink-new false false)]
      (for [i (iterator.range 0 2)]
        (let
          [b (mir_obj.mir-fn-builder-new)]
          [name : String
            (if (= i 0)
              "fa"
              "fb")]
          (mir_obj.mir-fn-builder-begin-block! (&mut b))
          (mir_obj.mir-fn-builder-push-instr!
            (&mut b)
            mir_obj.mir-op-mov-ri
            8
            0
            0
            0
            0
            0
            0
            i)
          ;; Five adds and a ret exceed the warm tail size threshold.
          (for [j (iterator.range 1 6)]
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b)
              mir_obj.mir-op-alu-ri
              8
              mir_obj.mir-alu-add
              0
              0
              0
              0
              0
              j))
          (mir_obj.mir-fn-builder-push-instr!
            (&mut b)
            mir_obj.mir-op-ret
            0
            0
            0
            0
            0
            0
            0
            0)
          (mir_obj.mir-fn-builder-commit!
            sink
            (& name)
            false
            (= mode 1)
            1
            (& b))))
      (mir_shrink.merge-tails! sink.address (= mode 2) true)
      (let
        [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        (if (= mode 0)
          (test.assert-i64-eq
            ou.fn-tail.len
            0
            "a warm leaf pays no new jump at -O2")
          (test.assert-i64-eq
            (array-ref ou.fn-tail.slots 8)
            -3
            "cold and size-mode tails still share"))
        (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))
        unit))))

(test
  mir-shrink-rejects-unsafe-stack-and-unwind-sites
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    (outline-test-commit! sink "fa" true)
    (let
      [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      [fu (& (array-ref ou.fn-units.slots 0))]
      (for [disp (iterator.range 0 3)]
        (set!
          (array-ref ou.fn-instrs.slots 1).imm
          (cond [(= disp 0) -8] [(= disp 1) 2147483640] [else 16]))
        (when
          (= disp 2)
          (set! (array-ref ou.fn-instrs.slots 1).src2 (cast 3 : u8)))
        (test.assert-true
          (not (mir_shrink.outline-unit-check? (& ou.fn-instrs) fu false false))
          "red zone, overflowing disp32 and indexed stack access each veto the whole caller"))))
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    (outline-test-commit! sink "fa" true)
    (outline-test-commit! sink "fb" true)
    (outline-test-commit! sink "fc" true)
    (mir_shrink.outline-runs! sink.address false)
    (let
      [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (test.assert-i64-eq
        ou.fn-units.len
        3
        "COFF leaf unwind coverage stays unchanged"))))

;; A Win64 function with unwind data may call a helper, one without may not.
;; The helper is a leaf and gets no unwind data itself.
(test
  mir-shrink-outlines-coff-callers-with-unwind-data
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    [names (array "fa" "fb" "fc")]
    (for [i (iterator.range 0 3)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        ;; subq $40, %rsp
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-sub
          4
          0
          0
          0
          0
          40)
        (mir_obj.mir-fn-builder-set-seh! (&mut b) 0 40 1)
        (for [k (iterator.range 0 4)]
          (mir_obj.mir-fn-builder-push-instr!
            (&mut b)
            mir_obj.mir-op-load
            8
            0
            k
            4
            mir_obj.mir-no-reg
            0
            0
            (+ 32 (* k 8))))
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b)
          mir_obj.mir-op-ud2
          0
          0
          0
          0
          0
          0
          0
          0)
        (mir_obj.mir-fn-builder-commit!
          sink
          (& (array-ref names i))
          false
          true
          1
          (& b))))
    (mir_shrink.outline-runs! sink.address false)
    (let
      [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (test.assert-i64-eq ou.fn-units.len 4 "three callers share one helper")
      (for [f (iterator.range 0 3)]
        (let
          [fu (& (array-ref ou.fn-units.slots f))]
          (test.assert-i64-eq
            (cast (array-ref ou.fn-instrs.slots (+ fu.instr-start 1)).op : i64)
            mir_obj.mir-op-call-helper
            "the run after the prologue becomes a call")))
      (let
        [helper (& (array-ref ou.fn-units.slots 3))]
        (test.assert-i64-eq
          helper.seh-push-count
          -1
          "the helper has no unwind data")
        (test.assert-i64-eq
          (array-ref ou.fn-instrs.slots helper.instr-start).imm
          40
          "the helper reads past its return address"))
      (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))
      unit)))

(define (tail-test-push!
  [b : (&mut mir_obj.MirFnBuilder)]
  [op : i64]
  [dst : i64]
  [imm : i64]) : unit
  (mir_obj.mir-fn-builder-push-instr! b op 8 0 dst 0 0 0 0 imm))

;; `movl`s of 74 + from .. 74 + to - 1 into %r8 on and a `ret`: 6 bytes each.
(define (warm-test-suffix! [b : (&mut mir_obj.MirFnBuilder)] [movs : i64]) : unit
  (for [k (iterator.range (- 4 movs) 4)]
    (tail-test-push! b mir_obj.mir-op-mov-ri (+ 8 k) (+ 74 k)))
  (tail-test-push! b mir_obj.mir-op-ret 0 0))

;; Functions of blocks that return alike, by `k`. Two empty blocks and then the
;; copy `k` = 3 (block 4) are entered by jumps only, `k` = 5 (block 6) by a jump
;; to the next block, which is left out. `k` = 8 opens with a prologue. 11 to 16
;; end in pops, 14 and 15 one more, and an epilogue starts ahead of them in all
;; but 14 and 16, in 12 for another frame size. A table names block `named`,
;; unless that is 0.
(define (warm-test-commit!
  [sink : mir_obj.MirDataSinkHandle]
  [name : (& str)]
  [coff? : bool]
  [named : i64]) : unit
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [case (mir_obj.mir-fn-builder-intern-sym! (&mut b) ".Lwarm_case")]
    (for [k (iterator.range 0 17)]
      (when (= k 2) (mir_obj.mir-fn-builder-begin-block! (&mut b)))
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (when
        (= k 8)
        ;; subq $40, %rsp
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-sub
          4
          0
          0
          0
          0
          40)
        (when
          coff?
          (mir_obj.mir-fn-builder-set-seh! (&mut b) 0 40 b.instrs.len)))
      (cond
        [(= k 0)
          (when
            (> named 0)
            (tail-test-push!
              (&mut b)
              mir_obj.mir-op-blk-label
              0
              (bit-or (shl case 20) named)))
          (mir_obj.mir-fn-builder-push-instr!
            (&mut b)
            mir_obj.mir-op-jcc
            0
            4
            0
            0
            0
            0
            0
            2)]
        [(= k 2) unit]
        [(= k 3) (warm-test-suffix! (&mut b) 1)]
        [(= k 4)
          (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 3 k)
          (tail-test-push! (&mut b) mir_obj.mir-op-jmp 0 6)]
        [(= k 5) (warm-test-suffix! (&mut b) 1)]
        [(>= k 11)
          (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 3 k)
          (when
            (and (!= k 14) (!= k 16))
            (tail-test-push!
              (&mut b)
              mir_obj.mir-op-alu-ri
              4
              (if (= k 12)
                48
                40)))
          (when
            (or (= k 14) (= k 15))
            (tail-test-push! (&mut b) mir_obj.mir-op-pop-r 3 0))
          (for [r (iterator.range 8 16)]
            (tail-test-push! (&mut b) mir_obj.mir-op-pop-r r 0))
          (tail-test-push! (&mut b) mir_obj.mir-op-ret 0 0)]
        [else
          (when (!= k 8) (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 3 k))
          (warm-test-suffix!
            (&mut b)
            (if (= k 7)
              1
              2))]))
    (mir_obj.mir-fn-builder-commit! sink name false false 1 (& b))))

(test
  mir-shrink-shares-only-whole-jumped-warm-blocks
  (for [mode (iterator.range 0 6)]
    (let
      [coff? : bool (= (% mode 2) 1)]
      ;; The copy, or the first of the empty ones that run on into it.
      [named : i64 (cond [(< mode 2) 0] [(< mode 4) 4] [else 2])]
      [named? : bool (> named 0)]
      [sink (mir_obj.mir-data-sink-new coff? false)]
      (warm-test-commit! sink "fa" coff? named)
      (warm-test-commit! sink "fb" coff? 0)
      (mir_shrink.merge-tails! sink.address false true)
      (let
        [ou
          (mir_obj.mir-data-sink-finish
            sink
            (text_buf.append
              (text_buf.empty)
              (if named?
                ".data
    .quad .Lwarm_case
"
                "")))]
        ;; What the instructions of a function jump to instead.
        [want : (Array i64 96) (make-array i64 96)]
        (for [k (iterator.range 0 96)]
          (set! (array-ref want k) -1))
        ;; A whole block only jumps enter. A suffix that code runs on into
        ;; stays: a jump to it is one more instruction to run.
        (set! (array-ref want 5) 3)
        (for [f (iterator.range 0 2)]
          (let
            [start : i64 (array-ref ou.fn-units.slots f).instr-start]
            [skip : i64
              (if (and named? (= f 0))
                1
                0)]
            (for [k (iterator.range 0 96)]
              (let
                [tail : i64 (array-ref ou.fn-tail.slots (+ start (+ skip k)))]
                (test.assert-i64-eq
                  (if (< tail 0)
                    (- (- -2 tail) (+ start skip))
                    -1)
                  (array-ref want k)
                  (str_cat.str-cat
                    "the jump of instruction "
                    (string.int->string k)))))))
        (let
          [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))]
          ;; je to the second movl of block 1; block 3 is gone, or a jmp that
          ;; keeps its name; then blocks 4 and 5 with no jump between.
          (test.assert-true
            (string.contains
              (& obj.bytes)
              (&
                (bytes-string
                  (&
                    (array
                      0x74
                      0x0b
                      0xbb
                      1
                      0
                      0
                      0
                      0x41
                      0xba
                      76
                      0
                      0
                      0
                      0x41
                      0xbb
                      77
                      0
                      0
                      0
                      0xc3)))))
            "a jump to the dropped copy goes to the kept one")
          (test.assert-true
            (=
              (string.contains
                (& obj.bytes)
                (&
                  (bytes-string
                    (&
                      (array
                        0xc3
                        0xeb
                        0xf7
                        0xbb
                        4
                        0
                        0
                        0
                        0x41
                        0xbb
                        77
                        0
                        0
                        0
                        0xc3
                        0xbb
                        6
                        0
                        0
                        0)))))
              named?)
            "a block a table names keeps its label"))))))

;; At -Os an anchor leaves the labels of other blocks alone. Warm ELF and COFF
;; functions both share intra-function tails; only ELF shares cross-function.
(test
  mir-shrink-keeps-block-labels-at-os
  (for [mode (iterator.range 0 2)]
    (let
      [coff? : bool (= mode 1)]
      [sink (mir_obj.mir-data-sink-new coff? false)]
      (warm-test-commit! sink "fa" coff? 0)
      (warm-test-commit! sink "fb" coff? 0)
      (mir_shrink.merge-tails! sink.address true true)
      (let
        [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))]
        [fb (& (array-ref ou.fn-units.slots 1))]
        (test.assert-true (> ou.fn-tail.len 0) "ELF and warm COFF tails share")
        (for [k (iterator.range fb.instr-start (+ fb.instr-start fb.instr-len))]
          (let
            [t : i64 (array-ref ou.fn-tail.slots k)]
            (when
              (and coff? (< t 0))
              (let
                [anchor : i64 (- -2 t)]
                (test.assert-true
                  (and
                    (>= anchor fb.instr-start)
                    (< anchor (+ fb.instr-start fb.instr-len)))
                  "COFF warm tail cut stays inside its own function")))))
        (test.assert-true
          (string.contains
            (& obj.bytes)
            (&
              (bytes-string
                (&
                  (array
                    0xc3
                    0xeb
                    0xf7
                    0xbb
                    4
                    0
                    0
                    0
                    0xeb
                    -1
                    0
                    0
                    0
                    0
                    0
                    0
                    0
                    0
                    0
                    0)))))
          "block 3 is a jmp")))))

;; A framed function: three blocks end alike and go on to one return, the last
;; by falling into it; two blocks return. The last of them leaves another frame size, so
;; only the pops match.
(define (tail-test-commit!
  [sink : mir_obj.MirDataSinkHandle]
  [name : (& str)]
  [seed : i64]) : unit
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [callee (mir_obj.mir-fn-builder-intern-sym! (&mut b) "callee")]
    (for [k (iterator.range 0 5)]
      ;; The last of the three reaches the return through an empty block.
      (when (= k 3) (mir_obj.mir-fn-builder-begin-block! (&mut b)))
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (when
        (= k 0)
        ;; subq $40, %rsp
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-sub
          4
          0
          0
          0
          0
          40)
        (mir_obj.mir-fn-builder-set-seh! (&mut b) 0 40 1))
      (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 0 (+ seed k))
      (if (< k 3)
        (begin
          (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 1 77)
          (tail-test-push! (&mut b) mir_obj.mir-op-call-sym 0 callee)
          (when (< k 2) (tail-test-push! (&mut b) mir_obj.mir-op-jmp 0 4)))
        (begin
          (tail-test-push! (&mut b) mir_obj.mir-op-alu-ri 4 (+ 37 k))
          (for [r (iterator.range 8 16)]
            (tail-test-push! (&mut b) mir_obj.mir-op-pop-r r 0))
          (tail-test-push! (&mut b) mir_obj.mir-op-ret 0 0))))
    (mir_obj.mir-fn-builder-commit! sink name false true 1 (& b))))

(test
  mir-shrink-shares-cold-tails-inside-a-function
  (for [mode (iterator.range 0 2)]
    (let
      [coff? : bool (= mode 1)]
      [sink (mir_obj.mir-data-sink-new coff? false)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        ;; An empty block may start the sink.
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (tail-test-push! (&mut b) mir_obj.mir-op-ret 0 0)
        (mir_obj.mir-fn-builder-commit! sink "f0" false true 1 (& b)))
      (tail-test-commit! sink "fa" 10)
      (tail-test-commit! sink "fb" 20)
      (mir_shrink.merge-tails! sink.address false true)
      (let
        [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [cuts : i64 0]
        (for [f (iterator.range 1 3)]
          (let
            [fu (& (array-ref ou.fn-units.slots f))]
            (for [k
              (iterator.range
                fu.instr-start
                (if (= ou.fn-tail.len 0)
                  fu.instr-start
                  (+ fu.instr-start fu.instr-len)))]
              (let
                [anchor : i64 (- -2 (array-ref ou.fn-tail.slots k))]
                (when
                  (>= anchor 0)
                  (+= cuts 1)
                  (test.assert-true
                    (or
                      (not coff?)
                      (and
                        (>= anchor fu.instr-start)
                        (<
                          anchor
                          (array-ref
                            ou.fn-block-starts.slots
                            (+ fu.block-start 3)))))
                    "a Win64 jump stays under its function's unwind row and off its epilogues"))))))
        (test.assert-i64-eq
          cuts
          (if coff?
            4
            7)
          "arms share within a cold function; only ELF shares returns")
        (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))
        unit))))

;; Two arms end alike. A jump into the first one's copy goes on as it does, so
;; the second may take it only if both go on to one block.
(test
  mir-shrink-keeps-cold-tails-that-go-on-to-two-blocks
  (for [mode (iterator.range 0 4)]
    (let
      [coff? : bool (= (% mode 2) 1)]
      [one? : bool (< mode 2)]
      [sink (mir_obj.mir-data-sink-new coff? false)]
      [b (mir_obj.mir-fn-builder-new)]
      [callee (mir_obj.mir-fn-builder-intern-sym! (&mut b) "callee")]
      (for [k (iterator.range 0 4)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 0 (+ 10 k))
        (if (< k 2)
          (begin
            (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 1 77)
            (tail-test-push! (&mut b) mir_obj.mir-op-call-sym 0 callee)
            (tail-test-push!
              (&mut b)
              mir_obj.mir-op-jmp
              0
              (if (and (= k 1) one?)
                3
                (- 3 k))))
          (tail-test-push! (&mut b) mir_obj.mir-op-ret 0 0)))
      (mir_obj.mir-fn-builder-commit! sink "fa" false true 1 (& b))
      (mir_shrink.merge-tails! sink.address false true)
      (let
        [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        (test.assert-true
          (= (> ou.fn-tail.len 0) one?)
          "arms share a tail only on the way to one block")
        (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))
        unit))))

;; The line and call-frame rows of a debug build describe each function's own
;; code, on Linux as `.debug_frame` deltas from its start.
(test
  mir-shrink-keeps-the-tails-of-debug-functions
  ;; Cold and warm at -O2, then both at -Os.
  (for [mode (iterator.range 0 4)]
    (let
      [sink (mir_obj.mir-data-sink-new false false)]
      (warm-test-commit! sink "fa" false 0)
      (unsafe
        (let
          [units (deref (mir_obj.mir-data-sink-ptr sink)).fn-units]
          (set! (array-ref units.slots 0).debug-fn 0)
          (set! (array-ref units.slots 0).cold? (= (% mode 2) 0))))
      (mir_shrink.merge-tails! sink.address (>= mode 2) true)
      (test.assert-i64-eq
        (mir_obj.mir-data-sink-finish sink (text_buf.empty)).fn-tail.len
        0
        "a function with call-frame rows keeps every instruction"))))

;; `name` copies r12 to rdi in one of seven settings, then calls "callee".
(define (entry-test-commit!
  [sink : mir_obj.MirDataSinkHandle]
  [name : (& str)]
  [shape : i64]) : unit
  (let
    [b (mir_obj.mir-fn-builder-new)]
    [callee (mir_obj.mir-fn-builder-intern-sym! (&mut b) "callee")]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-mov-rr
      8
      0
      7
      12
      mir_obj.mir-no-reg
      0
      0
      0)
    (cond
      ;; Two calls whose copy can run last.
      [(< shape 2) (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 6 5)]
      ;; The copy is read, or its source or result replaced, before the call.
      [(= shape 2)
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b)
          mir_obj.mir-op-lea-idx
          8
          0
          6
          7
          mir_obj.mir-no-reg
          0
          0
          8)]
      [(= shape 3) (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 12 5)]
      [(= shape 4) (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 7 5)]
      ;; Not only a register set; another block.
      [(= shape 5)
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b)
          mir_obj.mir-op-store-r
          8
          0
          mir_obj.mir-no-reg
          4
          3
          0
          0
          8)]
      [else (mir_obj.mir-fn-builder-begin-block! (&mut b))])
    (tail-test-push! (&mut b) mir_obj.mir-op-call-sym 0 callee)
    (tail-test-push! (&mut b) mir_obj.mir-op-ret 0 0)
    (mir_obj.mir-fn-builder-commit! sink name false true 1 (& b))))

(test
  mir-shrink-gives-callees-an-argument-entry
  ;; Cold or (mode 3) warm. One text call counts too, one call alone does not.
  (for [mode (iterator.range 0 4)]
    (let
      [sink (mir_obj.mir-data-sink-new false false)]
      [symbols (arg_symbols.with-capacity 4)]
      [counts : (__tl_dyn-array u16) (__tl_make-array u16 60)]
      [best : (__tl_dyn-array i64) (__tl_make-array i64 2)]
      [defined : (__tl_dyn-array bool) (__tl_make-array bool 2)]
      [names (array "f0" "f1" "f2" "f3" "f4" "f5" "f6")]
      [entry? : bool (!= mode 2)]
      (arg_symbols.insert! symbols "callee" 1)
      (for [k (iterator.range 0 60)]
        (set! (array-ref counts k) (cast 0 : u16)))
      (for [i (iterator.range 0 2)]
        (set! (array-ref best i) 0)
        (set! (array-ref defined i) false))
      ;; r12 to rdi is pair 9.
      (when
        (= mode 1)
        (mir_shrink.count-arg-entry! (&mut counts) (&mut best) 1 9))
      (for [i
        (iterator.range
          (if (or (= mode 1) (= mode 2))
            1
            0)
          7)]
        (entry-test-commit! sink (& (array-ref names i)) i))
      (shrink-test-commit! sink "callee" 7 false)
      (unsafe
        (let
          [units (deref (mir_obj.mir-data-sink-ptr sink)).fn-units]
          (set! (array-ref units.slots (- units.len 1)).cold? (!= mode 3))))
      (mir_shrink.take-arg-entries!
        sink.address
        (& symbols)
        (&mut counts)
        (&mut best)
        (&mut defined))
      (let
        [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [taken : i64 0]
        (test.assert-true
          (= (array-ref defined 1) entry?)
          "two like calls of a function give it an entry")
        (for [f (iterator.range 0 (- ou.fn-units.len 1))]
          (let
            [fu (& (array-ref ou.fn-units.slots f))]
            [call : mir_obj.MirInstr
              (array-ref
                ou.fn-instrs.slots
                (+ fu.instr-start (- fu.instr-len 2)))]
            [entry : bool
              (string.eq
                (& (array-ref ou.fn-syms.slots call.imm))
                "\"__tl_arg_entry:1\"")]
            [early? : bool
              (or (string.eq (& fu.symbol) "f0") (string.eq (& fu.symbol) "f1"))]
            (when entry (+= taken 1))
            (test.assert-true
              (= entry (and entry? early?))
              "only a copy that can run last moves into the entry")
            (test.assert-true
              (=
                (=
                  (cast (array-ref ou.fn-instrs.slots fu.instr-start).dst : i64)
                  7)
                (not entry))
              "the moved copy is gone, any other stays")))
        (test.assert-i64-eq
          taken
          (cond [(= mode 1) 1] [(= mode 2) 0] [else 2])
          "calls of the entry")
        (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))
        unit))))

;; The carry into the helper crosses push/call, the carry out crosses ret/pop.
;; The two adds and ret are already shared before the prefix shrinks.
(test
  mir-shrink-size-calls-preserve-carry-and-shared-tail
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    (for [i (iterator.range 1 3)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (mir_leaf.cmp! (&mut b) mir_obj.mir-op-cmp-ri 8 7 0 i)
        (mir_leaf.mem! (&mut b) mir_obj.mir-op-lea-idx 8 0 7 6 2 0 8192)
        (mir_leaf.mov! (&mut b) mir_obj.mir-op-mov-zx 1 8 6 0 0)
        (mir_leaf.rr! (&mut b) 1 2)
        (mir_leaf.alu!
          (&mut b)
          mir_obj.mir-op-alu-rr
          8
          mir_obj.mir-alu-adc
          0
          8
          0)
        (mir_leaf.alu!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-adc
          0
          0
          i)
        (tail-test-push! (&mut b) mir_obj.mir-op-alu-ri 0 7)
        (tail-test-push! (&mut b) mir_obj.mir-op-alu-ri 0 8)
        (mir_leaf.br! (&mut b) mir_obj.mir-op-ret 0 0)
        (mir_obj.mir-fn-builder-commit!
          sink
          (if (= i 1)
            "fa"
            "fb")
          false
          false
          1
          (& b))))
    (mir_shrink.merge-tails! sink.address true true)
    (mir_shrink.outline-runs! sink.address true)
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (test.assert-i64-eq u.fn-units.len 3 "one private helper")
      (test.assert-i64-eq
        u.fn-tail.len
        u.fn-instrs.len
        "tail indices include the helper")
      (test.assert-i64-eq (array-ref u.fn-tail.slots 5) 1 "shifted anchor")
      (test.assert-true (< (array-ref u.fn-tail.slots 13) 0) "shifted cut")
      (let
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
        [reference
          (unwrap-object
            (linux_asm.assemble-linux-x64-object
              ".text
.globl fa
.type fa,@function
fa:
    cmpq $1, %rdi
    pushq %rbx
    call .Lrun
    popq %rbx
    adcq $1, %rax
.Ltail:
    addq $7, %rax
    addq $8, %rax
    ret
.size fa, .-fa
.globl fb
.type fb,@function
fb:
    cmpq $2, %rdi
    pushq %rbx
    call .Lrun
    popq %rbx
    adcq $2, %rax
    jmp .Ltail
.size fb, .-fb
.Lrun:
    leaq 8192(%rdi,%rsi,4), %rax
    movzbl %sil, %r8d
    movq %rdx, %rcx
    adcq %r8, %rax
    ret
"
              false))]
        (test.assert-true
          (string.eq (& obj.bytes) (& reference.bytes))
          "aligned calls, exact widths, private target and relocated jump")))))

(test
  mir-shrink-size-charges-every-site-and-the-return
  (for [mode (iterator.range 0 5)]
    (let
      [sink (mir_obj.mir-data-sink-new (= mode 4) false)]
      (for [i (iterator.range 1 3)]
        (let
          [b (mir_obj.mir-fn-builder-new)]
          (mir_obj.mir-fn-builder-begin-block! (&mut b))
          ;; Two movabs need another slot. Three low moves cost 15 bytes:
          ;; twice 7 plus 15 plus ret breaks even. A REX prefix tips it.
          (cond
            [(= mode 0)
              (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 0 4294967296)
              (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 1 4294967297)]
            [(= mode 3)
              ;; Overlapping 4-grams have only one independent occurrence.
              (for [_ (iterator.range 0 7)]
                (tail-test-push! (&mut b) mir_obj.mir-op-alu-ri 0 4660))]
            [else
              (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 0 10)
              (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 1 11)
              (tail-test-push!
                (&mut b)
                mir_obj.mir-op-mov-ri
                (if (= mode 1)
                  2
                  8)
                12)])
          (tail-test-push! (&mut b) mir_obj.mir-op-alu-ri 0 i)
          (mir_leaf.br! (&mut b) mir_obj.mir-op-ret 0 0)
          (mir_obj.mir-fn-builder-commit!
            sink
            (if (= i 1)
              "fa"
              "fb")
            false
            false
            1
            (& b)))
        (when (= mode 3) (break)))
      (mir_shrink.outline-runs! sink.address true)
      (let
        [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        (test.assert-i64-eq
          u.fn-units.len
          (if (= mode 2)
            3
            2)
          "only net savings")
        (when
          (= mode 3)
          (test.assert-i64-eq
            (array-ref u.fn-units.slots 1).instr-len
            4
            "two disjoint triples"))
        (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))
        unit))))

;; The first two leaves save just one byte by outlining. The resulting
;; pushq %rbx hashes like the movabs in the other two leaves' shared tail.
(define (collision-sink [outline? : bool]) : mir_obj.MirDataSinkHandle
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [names (array "fa" "fb" "fc" "fd")]
    (for [i (iterator.range 0 4)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        [n (+ 1 (% i 2))]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (if (< i 2)
          (begin
            (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 0 10)
            (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 1 11)
            (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 8 12)
            (tail-test-push! (&mut b) mir_obj.mir-op-alu-ri 0 n))
          (begin
            (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 1 n)
            (tail-test-push!
              (&mut b)
              mir_obj.mir-op-mov-ri
              0
              0x6000000519000000)
            (mir_leaf.alu!
              (&mut b)
              mir_obj.mir-op-alu-rr
              8
              mir_obj.mir-alu-add
              0
              1
              0)))
        (mir_leaf.br! (&mut b) mir_obj.mir-op-ret 0 0)
        (mir_obj.mir-fn-builder-commit!
          sink
          (& (array-ref names i))
          false
          false
          1
          (& b))))
    (mir_shrink.merge-tails! sink.address true true)
    (when outline? (mir_shrink.outline-runs! sink.address true))
    sink))

(test
  mir-shrink-interns-distinct-colliding-instructions
  (let
    [sink (collision-sink true)]
    [view (mir_shrink.shrink-view (mir_obj.mir-data-sink-ptr sink))]
    [first (reps.new)]
    [ids (tokens.new)]
    [indices : (Array i64 4) (array 0 11 5 15)]
    (for [i (iterator.range 0 4)]
      (let
        [k (array-ref indices i)]
        (test.assert-i64-eq
          (mir_shrink.token-hash (& view.syms) (array-ref view.instrs.slots k))
          0x624808a97b000000
          "push and movabs collide")
        (test.assert-i64-eq
          (mir_shrink.tail-token! (& view) (&mut first) (&mut ids) k)
          (% i 2)
          "each exact instruction reuses its own token")))))

(test
  mir-shrink-size-keeps-colliding-tail-after-outlining
  (for [i (iterator.range 0 2)]
    (let
      [sink (collision-sink (= i 1))]
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      [parser (reader.new-reader)]
      (test.assert-i64-eq u.fn-units.len (+ 4 i) "one new helper")
      (match (mir_obj.mir-object-populate-reader! (&mut parser) (& u))
        [(Ok _) unit]
        [(Err reason) (io.panic reason)])
      (unwrap-object
        (linux_asm.assemble-image (&mut parser.image) (& parser.debug) false))
      (test.assert-i64-eq
        (array-ref parser.image.items.slots 0).size
        (- 68 i)
        "the helper still saves one byte with the 14-byte tail shared")
      (test.assert-i64-eq u.fn-tail.len u.fn-instrs.len "tail plan retained")
      (test.assert-i64-eq (array-ref u.fn-tail.slots 11) 1 "movabs anchor")
      (test.assert-i64-eq (array-ref u.fn-tail.slots 15) -13 "jump to movabs"))))

;; Two different prefixes end in a profitable repeated run. Even a
;; profitable run belongs to the tail if its first instruction is an anchor.
(test
  mir-shrink-size-reserves-shared-suffixes-and-skips-folds
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [names (array "fa" "fb" "fc")]
    (for [i (iterator.range 0 3)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 0 (% i 2))
        (for [k (iterator.range 1 5)]
          (tail-test-push! (&mut b) mir_obj.mir-op-alu-ri 0 (+ 1024 k)))
        (mir_leaf.br! (&mut b) mir_obj.mir-op-ret 0 0)
        (mir_obj.mir-fn-builder-commit!
          sink
          (& (array-ref names i))
          false
          false
          1
          (& b))))
    (mir_shrink.fold-identical-functions!
      sink.address
      (& (__tl_make-array i64 0)))
    (mir_shrink.merge-tails! sink.address true true)
    (mir_shrink.outline-runs! sink.address true)
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (test.assert-i64-eq
        u.fn-units.len
        3
        "no savings from code already shared")
      (test.assert-i64-eq (array-ref u.fn-fold.slots 2) 0 "fold kept")
      (test.assert-i64-eq (array-ref u.fn-tail.slots 1) 1 "anchor kept")
      (test.assert-true (< (array-ref u.fn-tail.slots 7) 0) "cut kept")
      (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))
      unit)))

(test
  mir-shrink-size-discards-stale-tail-when-no-cut-remains
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [ptr (mir_obj.mir-data-sink-ptr sink)]
    (for [i (iterator.range 1 3)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (for [j (iterator.range 0 4)]
          (tail-test-push! (&mut b) mir_obj.mir-op-alu-ri 0 (+ j 1024)))
        (tail-test-push! (&mut b) mir_obj.mir-op-alu-ri 0 i)
        (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 1 100)
        (mir_leaf.br! (&mut b) mir_obj.mir-op-ret 0 0)
        (mir_obj.mir-fn-builder-commit!
          sink
          (if (= i 1)
            "fa"
            "fb")
          false
          false
          1
          (& b))))
    (mir_shrink.merge-tails! sink.address true true)
    ;; Make the last move distinct after planning to force an empty replan.
    (unsafe
      (test.assert-i64-eq (deref ptr).fn-tail.len 14 "first plan has a cut")
      (set! (array-ref (deref ptr).fn-instrs.slots 12).imm 101))
    (mir_shrink.outline-runs! sink.address true)
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (test.assert-i64-eq u.fn-units.len 3 "one helper")
      (test.assert-i64-eq u.fn-tail.len 0 "no stale plan")
      (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))
      unit)))

(test
  mir-shrink-size-vetoes-unsafe-callers-and-ops
  ;; Runtime/crypto prefixes, ELF function-sections, COFF discard COMDATs,
  ;; debug units, red-zone units, and unaligned or no-.pdata COFF functions
  ;; are never outlined at -Os.
  (for [coff? (array false true)]
    (let
      [sink (mir_obj.mir-data-sink-new coff? false)]
      [names
        (array
          "_tl_stdlib_crypto_a"
          "_tl_stdlib_crypto_b"
          "tl_rt_a"
          "tl_rt_b"
          "sec_a"
          "sec_b"
          "dbg_a"
          "dbg_b"
          "rz_a"
          "rz_b")]
      (for [i (iterator.range 0 10)]
        (let
          [b (mir_obj.mir-fn-builder-new)]
          (mir_obj.mir-fn-builder-begin-block! (&mut b))
          (mir_leaf.push-reg! (&mut b) 3)
          (mir_leaf.alu!
            (&mut b)
            mir_obj.mir-op-alu-ri
            8
            mir_obj.mir-alu-sub
            4
            0
            32)
          (when
            coff?
            (mir_obj.mir-fn-builder-set-seh! (&mut b) 1 32 b.instrs.len))
          (when
            (>= i 8)
            (mir_leaf.mem! (&mut b) mir_obj.mir-op-load 8 0 4 255 0 0 -8))
          (for [j (iterator.range 0 4)]
            (tail-test-push! (&mut b) mir_obj.mir-op-alu-ri 0 (+ 1024 j)))
          (tail-test-push! (&mut b) mir_obj.mir-op-alu-ri 0 (+ i 1))
          (mir_leaf.alu!
            (&mut b)
            mir_obj.mir-op-alu-ri
            8
            mir_obj.mir-alu-add
            4
            0
            32)
          (mir_leaf.pop-reg! (&mut b) 3)
          (mir_leaf.br! (&mut b) mir_obj.mir-op-ret 0 0)
          (set! b.keep-shape? (< i 2))
          (when (and coff? (>= i 4) (< i 6)) (set! b.local? true))
          (when (and (>= i 6) (< i 8)) (set! b.debug-fn 0))
          (mir_obj.mir-fn-builder-commit!
            sink
            (& (array-ref names i))
            (and (>= i 4) (< i 6))
            false
            1
            (& b))))
      ;; On COFF also add two misaligned push-only units (2 pushes, 0 alloc ->
      ;; 16 mod 16, not 8 mod 16).
      (when
        coff?
        (for [i (iterator.range 0 2)]
          (let
            [b (mir_obj.mir-fn-builder-new)]
            (mir_obj.mir-fn-builder-begin-block! (&mut b))
            (mir_leaf.push-reg! (&mut b) 3)
            (mir_leaf.push-reg! (&mut b) 12)
            (mir_obj.mir-fn-builder-set-seh! (&mut b) 2 0 b.instrs.len)
            (for [j (iterator.range 0 4)]
              (tail-test-push! (&mut b) mir_obj.mir-op-alu-ri 0 (+ 1024 j)))
            (tail-test-push! (&mut b) mir_obj.mir-op-alu-ri 0 (+ i 1))
            (mir_leaf.pop-reg! (&mut b) 12)
            (mir_leaf.pop-reg! (&mut b) 3)
            (mir_leaf.br! (&mut b) mir_obj.mir-op-ret 0 0)
            (mir_obj.mir-fn-builder-commit!
              sink
              (if (= i 0)
                "mis_a"
                "mis_b")
              false
              false
              1
              (& b)))))
      (mir_shrink.merge-tails! sink.address true true)
      (mir_shrink.outline-runs! sink.address true)
      (let
        [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        (test.assert-i64-eq
          u.fn-units.len
          (if coff?
            12
            10)
          "no excluded caller is outlined")
        ;; Crypto functions also keep their own tails (never merged).
        (when
          (> u.fn-tail.len 0)
          (let
            [c0 (& (array-ref u.fn-units.slots 0))]
            [c1 (& (array-ref u.fn-units.slots 1))]
            (for [k
              (iterator.range c0.instr-start (+ c0.instr-start c0.instr-len))]
              (test.assert-i64-eq
                (array-ref u.fn-tail.slots k)
                0
                "crypto_a keeps tail"))
            (for [k
              (iterator.range c1.instr-start (+ c1.instr-start c1.instr-len))]
              (test.assert-i64-eq
                (array-ref u.fn-tail.slots k)
                0
                "crypto_b keeps tail")))))))
  ;; Opcode audit: XMM4 zero-fill ops are outlinable (register 4 is %xmm4, not
  ;; %rsp), while GP %rsp writes/reads, calls, push/pop/leave/ret/sys/atomic
  ;; are rejected, and 7B leaf wraps also reject %rsp bases and %rbx writes.
  (let
    [xor-xmm4
      (mir_obj.MirInstr (cast mir_obj.mir-op-xorps-zero : u8) 16 0 4 0 0 0 0 0)]
    [sto-xmm4
      (mir_obj.MirInstr
        (cast mir_obj.mir-op-store-xmm : u8)
        16
        0
        255
        4
        4
        0
        0
        16)]
    [sto-xmm4-rdi
      (mir_obj.MirInstr
        (cast mir_obj.mir-op-store-xmm : u8)
        16
        0
        255
        7
        4
        0
        0
        16)]
    [mov-rbx
      (mir_obj.MirInstr (cast mir_obj.mir-op-mov-ri : u8) 8 0 3 0 0 0 0 7)]
    [add-rsp
      (mir_obj.MirInstr (cast mir_obj.mir-op-alu-ri : u8) 8 0 4 0 0 0 0 16)]
    [mov-from-rsp
      (mir_obj.MirInstr (cast mir_obj.mir-op-mov-rr : u8) 8 0 0 4 0 0 0 0)]
    (test.assert-true
      (mir_shrink.outlinable? xor-xmm4)
      "xorps %xmm4 is outlinable")
    (test.assert-true
      (mir_shrink.outlinable? sto-xmm4)
      "movups %xmm4, 16(%rsp) is outlinable")
    (test.assert-true
      (mir_shrink.leaf-wrap-op? xor-xmm4)
      "xorps %xmm4 ok in leaf wrap")
    (test.assert-true
      (mir_shrink.leaf-wrap-op? sto-xmm4-rdi)
      "movups %xmm4, 16(%rdi) ok in leaf wrap")
    (test.assert-true
      (not (mir_shrink.leaf-wrap-op? sto-xmm4))
      "leaf wrap rejects %rsp base")
    (test.assert-true
      (not (mir_shrink.leaf-wrap-op? mov-rbx))
      "leaf wrap rejects %rbx write")
    (test.assert-true
      (not (mir_shrink.outlinable? add-rsp))
      "add %rsp is not outlinable")
    (test.assert-true
      (not (mir_shrink.outlinable? mov-from-rsp))
      "mov %rsp, %rax is not outlinable")))

;; Framed multi-block outlining at -Os on both ELF and COFF:
;; - Direct 5B `call` (not 7B push/call/pop) for framed sites.
;; - `%rsp` memory operands (including packed `store-i` and `movups %xmm4`)
;;   rebase by +8 in the helper and charge the rebased helper size.
;; - COFF helpers stay private (`seh-push-count = -1`, 1 block, 0 rows, no
;;   debug), never touch pre-prologue blocks (`b < seh-at`), `seh-prolog-end`,
;;   or epilogues, and never outline no-.pdata leaves.
(test
  mir-shrink-size-outlines-framed-multiblock-and-coff-helpers
  (for [coff? (array false true)]
    (let
      [sink (mir_obj.mir-data-sink-new coff? false)]
      (for [i (iterator.range 0 2)]
        (let
          [b (mir_obj.mir-fn-builder-new)]
          ;; Block 0: early exit (frameless on COFF/ELF) before late prologue.
          (mir_obj.mir-fn-builder-begin-block! (&mut b))
          (mir_leaf.cmp! (&mut b) mir_obj.mir-op-cmp-ri 8 7 0 0)
          (mir_leaf.br! (&mut b) mir_obj.mir-op-jcc 4 2)
          ;; Block 1: late prologue (push %rbx; sub $48, %rsp -> 56 == 8 mod 16)
          ;; followed by a repeated %rsp-rebasing zero-fill + packed store-i run.
          (mir_obj.mir-fn-builder-begin-block! (&mut b))
          (mir_leaf.push-reg! (&mut b) 3)
          (mir_leaf.alu!
            (&mut b)
            mir_obj.mir-op-alu-ri
            8
            mir_obj.mir-alu-sub
            4
            0
            48)
          (when
            coff?
            (mir_obj.mir-fn-builder-set-seh! (&mut b) 1 48 b.instrs.len))
          (mir_leaf.mem! (&mut b) mir_obj.mir-op-xorps-zero 16 4 0 0 0 0 0)
          (mir_leaf.mem! (&mut b) mir_obj.mir-op-store-xmm 16 255 4 4 0 0 0)
          (mir_leaf.mem! (&mut b) mir_obj.mir-op-store-xmm 16 255 4 4 0 0 16)
          (mir_leaf.mem! (&mut b) mir_obj.mir-op-store-i 8 255 4 0 0 0 42)
          (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 0 (+ 10 i))
          (mir_leaf.alu!
            (&mut b)
            mir_obj.mir-op-alu-ri
            8
            mir_obj.mir-alu-add
            4
            0
            48)
          (mir_leaf.pop-reg! (&mut b) 3)
          (mir_leaf.br! (&mut b) mir_obj.mir-op-ret 0 0)
          ;; Block 2: early return.
          (mir_obj.mir-fn-builder-begin-block! (&mut b))
          (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 0 0)
          (mir_leaf.br! (&mut b) mir_obj.mir-op-ret 0 0)
          (mir_obj.mir-fn-builder-commit!
            sink
            (if (= i 0)
              "framed_a"
              "framed_b")
            false
            false
            1
            (& b))))
      ;; On COFF, a no-.pdata leaf with an identical body must NOT be touched.
      (when
        coff?
        (let
          [b (mir_obj.mir-fn-builder-new)]
          (mir_obj.mir-fn-builder-begin-block! (&mut b))
          (for [j (iterator.range 0 4)]
            (tail-test-push! (&mut b) mir_obj.mir-op-alu-ri 0 (+ 2048 j)))
          (mir_leaf.br! (&mut b) mir_obj.mir-op-ret 0 0)
          (mir_obj.mir-fn-builder-commit! sink "leaf_a" false false 1 (& b))
          (mir_obj.mir-fn-builder-commit! sink "leaf_b" false false 1 (& b))))
      (mir_shrink.merge-tails! sink.address true true)
      (mir_shrink.outline-runs! sink.address true)
      (let
        [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [hidx (- u.fn-units.len 1)]
        [hu (& (array-ref u.fn-units.slots hidx))]
        [f0 (& (array-ref u.fn-units.slots 0))]
        (test.assert-i64-eq
          u.fn-units.len
          (if coff?
            5
            3)
          "exactly one framed helper emitted; COFF no-.pdata leaves untouched")
        (test.assert-i64-eq hu.helper 0 "private helper id 0")
        (test.assert-i64-eq hu.block-count 1 "helper is 1 block")
        (test.assert-i64-eq hu.seh-push-count -1 "helper has no .seh/.pdata")
        (test.assert-i64-eq hu.row-count 0 "helper has no abort rows")
        (test.assert-i64-eq hu.debug-fn -1 "helper has no debug fn")
        ;; Helper body: xorps %xmm4; movups %xmm4, 8(%rsp); movups %xmm4, 24(%rsp);
        ;; movq $42, 8(%rsp) (flags=1); ret.
        (test.assert-i64-eq hu.instr-len 5 "helper holds 4 rebased ops + ret")
        (let
          [h1 (array-ref u.fn-instrs.slots (+ hu.instr-start 1))]
          [h2 (array-ref u.fn-instrs.slots (+ hu.instr-start 2))]
          [h3 (array-ref u.fn-instrs.slots (+ hu.instr-start 3))]
          (test.assert-i64-eq h1.imm 8 "0(%rsp) movups rebased to 8(%rsp)")
          (test.assert-i64-eq h2.imm 24 "16(%rsp) movups rebased to 24(%rsp)")
          (test.assert-i64-eq
            (cast h3.flags : i64)
            1
            "packed store-i sets flags=1")
          (test.assert-i64-eq
            (mir_obj.mir-instr-disp h3)
            8
            "store-i disp rebased +8"))
        ;; Caller framed_a keeps its prologue intact and emits a direct 5B
        ;; `call-helper` right after `push %rbx; sub $48, %rsp` (no extra push/pop).
        (let
          [b1-start (array-ref u.fn-block-starts.slots (+ f0.block-start 1))]
          [call-ins (array-ref u.fn-instrs.slots (+ b1-start 2))]
          (test.assert-i64-eq
            (cast (array-ref u.fn-instrs.slots b1-start).op : i64)
            mir_obj.mir-op-push-r
            "prologue push intact")
          (test.assert-i64-eq
            (cast (array-ref u.fn-instrs.slots (+ b1-start 1)).op : i64)
            mir_obj.mir-op-alu-ri
            "prologue sub %rsp intact")
          (test.assert-i64-eq
            (cast call-ins.op : i64)
            mir_obj.mir-op-call-helper
            "framed site uses direct 5B call-helper"))
        (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))
        unit))))

;; Located abort stubs (`.L_tl_abort_*`, flagged 1) share repeated setup runs
;; through leaf `tl_mir_athunk_N` tail-jump thunks (no `.pdata` on COFF), while
;; preserving the caller's flagged call and abort row.
(test
  mir-shrink-size-outlines-located-abort-thunks-elf-and-coff
  (for [coff? (array false true)]
    (let
      [sink (mir_obj.mir-data-sink-new coff? false)]
      (for [i (iterator.range 0 2)]
        (let
          [b (mir_obj.mir-fn-builder-new)]
          [abort-sym
            (mir_obj.mir-fn-builder-intern-sym!
              (&mut b)
              ".L_tl_abort_tl_oob_abort_at")]
          ;; Block 0: aligned prologue + branch to abort stub.
          (mir_obj.mir-fn-builder-begin-block! (&mut b))
          (mir_leaf.push-reg! (&mut b) 3)
          (mir_leaf.alu!
            (&mut b)
            mir_obj.mir-op-alu-ri
            8
            mir_obj.mir-alu-sub
            4
            0
            32)
          (when
            coff?
            (mir_obj.mir-fn-builder-set-seh! (&mut b) 1 32 b.instrs.len))
          (mir_leaf.cmp! (&mut b) mir_obj.mir-op-cmp-ri 8 7 0 0)
          (mir_leaf.br! (&mut b) mir_obj.mir-op-jcc 4 2)
          ;; Block 1: normal return.
          (mir_obj.mir-fn-builder-begin-block! (&mut b))
          (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 0 i)
          (mir_leaf.alu!
            (&mut b)
            mir_obj.mir-op-alu-ri
            8
            mir_obj.mir-alu-add
            4
            0
            32)
          (mir_leaf.pop-reg! (&mut b) 3)
          (mir_leaf.br! (&mut b) mir_obj.mir-op-ret 0 0)
          ;; Block 2: located abort stub with repeated 14B setup + flagged call.
          (mir_obj.mir-fn-builder-begin-block! (&mut b))
          (mir_leaf.mem! (&mut b) mir_obj.mir-op-load 8 6 4 255 0 0 16)
          (mir_leaf.mem! (&mut b) mir_obj.mir-op-load 8 2 4 255 0 0 24)
          (mir_obj.mir-fn-builder-push-instr!
            (&mut b)
            mir_obj.mir-op-call-sym
            0
            0
            0
            0
            0
            0
            1
            abort-sym)
          (mir_obj.mir-fn-builder-add-abort-row!
            (&mut b)
            1
            (+ 4096 i)
            ".L_tl_abort_path_t"
            "t.tl")
          (when coff? (mir_leaf.br! (&mut b) mir_obj.mir-op-ud2 0 0))
          (mir_obj.mir-fn-builder-commit!
            sink
            (if (= i 0)
              "ab_a"
              "ab_b")
            false
            false
            1
            (& b))))
      (mir_shrink.merge-tails! sink.address true true)
      (mir_shrink.outline-runs! sink.address true)
      (let
        [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [th (& (array-ref u.fn-units.slots (- u.fn-units.len 1)))]
        (test.assert-i64-eq u.fn-units.len 3 "two callers + one abort thunk")
        (test.assert-true
          (string.eq (& th.symbol) "tl_mir_athunk_0")
          "abort thunk symbol")
        (test.assert-i64-eq th.seh-push-count -1 "abort thunk has no .pdata")
        (test.assert-i64-eq th.instr-len 3 "two rebased loads + jmp-sym")
        (test.assert-i64-eq
          (array-ref u.fn-instrs.slots th.instr-start).imm
          24
          "first abort load rebased +8")
        (test.assert-i64-eq
          (array-ref u.fn-instrs.slots (+ th.instr-start 1)).imm
          32
          "second abort load rebased +8")
        (test.assert-i64-eq
          (cast (array-ref u.fn-instrs.slots (+ th.instr-start 2)).op : i64)
          mir_obj.mir-op-jmp-sym
          "abort thunk tail-jumps to abort entry")
        ;; Both callers keep flagged call-sym to tl_mir_athunk_0.
        (for [f (iterator.range 0 2)]
          (let
            [fu (& (array-ref u.fn-units.slots f))]
            [b2 (array-ref u.fn-block-starts.slots (+ fu.block-start 2))]
            [cins (array-ref u.fn-instrs.slots b2)]
            (test.assert-i64-eq
              (cast cins.op : i64)
              mir_obj.mir-op-call-sym
              "caller stub starts with call-sym")
            (test.assert-i64-eq (cast cins.flags : i64) 1 "abort row flag kept")
            (test.assert-true
              (string.eq
                (& (array-ref u.fn-syms.slots cins.imm))
                "tl_mir_athunk_0")
              "caller invokes shared abort thunk")))))))

;; Linux >4 KiB stack-probe prologues (`lea -pages(%rsp), %r11` + probe loop)
;; are recognized as framed rather than vetoed as red-zone accesses.
(test
  mir-shrink-size-outlines-linux-probed-frame
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    (for [i (iterator.range 0 2)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        ;; Block 0: push %rbx; lea -4096(%rsp), %r11
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (mir_leaf.push-reg! (&mut b) 3)
        (mir_leaf.mem! (&mut b) mir_obj.mir-op-lea-idx 8 11 4 255 0 0 -4096)
        ;; Block 1: probe loop
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (mir_leaf.alu!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-sub
          4
          0
          4096)
        (mir_leaf.mem! (&mut b) mir_obj.mir-op-test-mi 1 255 4 0 0 0 0)
        (mir_leaf.cmp! (&mut b) mir_obj.mir-op-cmp-rr 8 4 11 0)
        (mir_leaf.br! (&mut b) mir_obj.mir-op-jcc 5 1)
        ;; Block 2: tail alloc + repeated body
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (mir_leaf.alu!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-sub
          4
          0
          64)
        (mir_leaf.mem! (&mut b) mir_obj.mir-op-test-mi 1 255 4 0 0 0 0)
        (mir_leaf.mem! (&mut b) mir_obj.mir-op-xorps-zero 16 4 0 0 0 0 0)
        (mir_leaf.mem! (&mut b) mir_obj.mir-op-store-xmm 16 255 4 4 0 0 16)
        (mir_leaf.mem! (&mut b) mir_obj.mir-op-store-xmm 16 255 4 4 0 0 32)
        (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 0 i)
        (mir_leaf.alu!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-add
          4
          0
          4160)
        (mir_leaf.pop-reg! (&mut b) 3)
        (mir_leaf.br! (&mut b) mir_obj.mir-op-ret 0 0)
        (mir_obj.mir-fn-builder-commit!
          sink
          (if (= i 0)
            "probe_a"
            "probe_b")
          false
          false
          1
          (& b))))
    (mir_shrink.merge-tails! sink.address true true)
    (mir_shrink.outline-runs! sink.address true)
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (test.assert-i64-eq
        u.fn-units.len
        3
        "probed Linux frames share one helper")
      (let
        [f0 (& (array-ref u.fn-units.slots 0))]
        [b2 (array-ref u.fn-block-starts.slots (+ f0.block-start 2))]
        (test.assert-i64-eq
          (cast (array-ref u.fn-instrs.slots (+ b2 2)).op : i64)
          mir_obj.mir-op-call-helper
          "helper call placed right after probe tail alloc+touch"))
      (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))
      unit)))

;; A `jmp` to a later block that the code after it starts emits nothing, also
;; past blocks that hold only such a `jmp`: block 0's `jmp` past block 1's to
;; block 3 goes with it, while block 3's `jmp` past block 4's code stays.
(test
  mir-object-drops-jumps-past-jumps-that-land
  (for [coff? (array false true)]
    (let
      [sink (mir_obj.mir-data-sink-new coff? false)]
      [b (mir_obj.mir-fn-builder-new)]
      (for [k (iterator.range 0 6)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (when
          (or (= k 0) (= k 3) (= k 4))
          (tail-test-push! (&mut b) mir_obj.mir-op-mov-ri 3 (+ k 1)))
        (cond
          [(< k 2) (tail-test-push! (&mut b) mir_obj.mir-op-jmp 0 3)]
          [(= k 3) (tail-test-push! (&mut b) mir_obj.mir-op-jmp 0 5)]
          [(>= k 4) (tail-test-push! (&mut b) mir_obj.mir-op-ret 0 0)]
          [else unit]))
      (mir_obj.mir-fn-builder-commit! sink "fa" false false 1 (& b))
      (let
        [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))]
        (test.assert-true
          (string.contains
            (& obj.bytes)
            (&
              (bytes-string
                (&
                  (array
                    0xbb
                    1
                    0
                    0
                    0
                    0xbb
                    4
                    0
                    0
                    0
                    0xeb
                    6
                    0xbb
                    5
                    0
                    0
                    0
                    0xc3
                    0xc3
                    -1)))))
          "only the jump past code stays")))))

(test
  mir-object-optional-runtime-pruning-and-abort-rows
  (for [c (iterator.range 0 2)]
    (let
      [coff? : bool (= c 1)]
      [sink (mir_obj.mir-data-sink-new coff? (not coff?))]
      [push-fn!
        (lambda ([name : (& str)]
          [callee : (& str)]
          [opt? : bool]
          [abort-kind : i64]) : unit
          (let
            [b (mir_obj.mir-fn-builder-new)]
            (set! b.optional opt?)
            (mir_obj.mir-fn-builder-begin-block! (&mut b))
            (when
              (> (string.string-length callee) 0)
              (let
                [csid : i64
                  (mir_obj.mir-fn-builder-intern-sym! (&mut b) callee)]
                (mir_obj.mir-fn-builder-push-instr!
                  (&mut b)
                  mir_obj.mir-op-call-sym
                  0
                  0
                  0
                  0
                  0
                  0
                  0
                  csid)
                (when
                  (> abort-kind 0)
                  (mir_obj.mir-fn-builder-add-abort-row!
                    (&mut b)
                    abort-kind
                    4097
                    ".L_tl_abort_path_test"
                    "test.tl"))))
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b)
              mir_obj.mir-op-ret
              0
              0
              0
              0
              0
              0
              0
              0)
            (mir_obj.mir-fn-builder-commit! sink name false false 1 (& b))))]
      (push-fn! "root_fn" "opt_live" false 0)
      (push-fn! "opt_live" "opt_chain" true 1)
      (push-fn! "opt_chain" "helper_kept" true 0)
      (push-fn! "opt_dead" "helper_dropped" true 2)
      (push-fn! "opt_dead_panic" "helper_dropped_p" true 8)
      (push-fn! "opt_data_live" "" true 0)
      (push-fn! "opt_leading_live" "helper_leading" true 0)
      (push-fn! "opt_legacy_live" "" true 0)
      (push-fn! "opt_dead_via_frag" "" true 0)
      ;; Root static data relocation keeps `opt_data_live` alive.
      (let
        [du : i64 (mir_obj.mir-data-sink-begin-unit sink)]
        [data-sec : mir_obj.MirSectionSpec (mir_obj.MirSectionSpec.Data)]
        (mir_obj.mir-data-sink-push-label! sink "root_tbl")
        (mir_obj.mir-data-sink-push-word-symbol! sink "opt_data_live" 0 8)
        (mir_obj.mir-data-sink-end-unit! sink (& data-sec) 0 du))
      ;; So does leading data, such as a closure descriptor.
      (let
        [du : i64 (mir_obj.mir-data-sink-begin-unit sink)]
        [data-sec : mir_obj.MirSectionSpec (mir_obj.MirSectionSpec.Rodata)]
        (mir_obj.mir-data-sink-push-label! sink "leading_tbl")
        (mir_obj.mir-data-sink-push-word-symbol! sink "opt_leading_live" 0 8)
        (mir_obj.mir-data-sink-end-unit! sink (& data-sec) -1 du))
      (test.assert-true
        (mir_obj.mir-data-sink-has-optional? sink.address)
        "sink reports optional MIR functions before pruning")
      (test.assert-i64-eq
        (mir_obj.mir-data-sink-abort-kinds sink.address)
        11
        "pre-prune abort-kinds includes live + dead optional kinds")
      (test.assert-i64-eq
        (mir_obj.mir-data-sink-abort-count sink.address)
        3
        "pre-prune abort-count includes live + dead optional rows")
      (let
        [legacy : String
          (str_cat.str-cat
            "    .text\n    .globl legacy_root\nlegacy_root:\n    call opt_legacy_live\n    ret\n"
            "# typelisp runtime bundle begin\n"
            "    .globl dead_frag\ndead_frag:\n    call opt_dead_via_frag\n    ret\n"
            "# typelisp runtime bundle end\n")]
        (mir_obj.mir-prune-optional-functions! sink.address (& legacy))
        (test.assert-i64-eq
          (mir_obj.mir-data-sink-abort-kinds sink.address)
          1
          "pruning drops dead optional abort kinds and keeps live bounds kind")
        (test.assert-i64-eq
          (mir_obj.mir-data-sink-abort-count sink.address)
          1
          "pruning drops dead optional abort rows and keeps live row count")
        (let
          [syms (mir_obj.mir-data-sink-fn-syms-at sink.address)]
          [has-kept : bool false]
          [has-leading : bool false]
          [has-dropped : bool false]
          (for [i (iterator.range 0 syms.len)]
            (let
              [s (& (array-ref syms.slots i))]
              (when (string.eq s "helper_kept") (set! has-kept true))
              (when (string.eq s "helper_leading") (set! has-leading true))
              (when
                (or
                  (string.eq s "helper_dropped")
                  (string.eq s "helper_dropped_p"))
                (set! has-dropped true))))
          (test.assert-true
            has-kept
            "live optional callee symbol stays in roots")
          (test.assert-true
            has-leading
            "leading data keeps the optional function it names")
          (test.assert-true
            (not has-dropped)
            "dead optional callee symbols are excluded from roots"))
        (let
          [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
          [names : String ""]
          (test.assert-i64-eq
            ou.fn-units.len
            6
            "exactly 6 live units survive optional pruning")
          (for [i (iterator.range 0 ou.fn-units.len)]
            (set!
              names
              (str_cat.str-cat
                names
                "|"
                (string.copy (& (array-ref ou.fn-units.slots i).symbol)))))
          (test.assert-true
            (and
              (string.contains (& names) "|root_fn")
              (string.contains (& names) "|opt_live")
              (string.contains (& names) "|opt_chain")
              (string.contains (& names) "|opt_data_live")
              (string.contains (& names) "|opt_legacy_live")
              (not (string.contains (& names) "|opt_dead"))
              (not (string.contains (& names) "|opt_dead_via_frag")))
            "surviving optional unit set matches exact transitive closure")
          (let
            [obj
              (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))]
            (test.assert-true
              (> (string.string-length (& obj.bytes)) 0)
              "pruned MirObjectUnit assembles cleanly on ELF64 and COFF64")))))))

(test
  mir-object-empty-base-sib-encoding-and-op-budget
  (test.assert-i64-eq
    mir_obj.mir-op-count
    63
    "MIR opcode budget stays at 63 < 64")
  (for [c (iterator.range 0 2)]
    (let
      [coff? : bool (= c 1)]
      [sink (mir_obj.mir-data-sink-new coff? false)]
      [b (mir_obj.mir-fn-builder-new)]
      [no-reg : i64 mir_obj.mir-no-reg]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      ;; leaq 3(,%rdi,4), %rax
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-lea-idx
        8
        0
        0
        no-reg
        7
        2
        0
        3)
      ;; leaq (,%r12,8), %r11 -> 4e 8d 1c e5 00 00 00 00
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-lea-idx
        8
        0
        11
        no-reg
        12
        3
        0
        0)
      ;; leaq -16(,%r8,2), %r9
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-lea-idx
        8
        0
        9
        no-reg
        8
        1
        0
        -16)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-ret
        0
        0
        0
        0
        0
        0
        0
        0)
      (mir_obj.mir-fn-builder-commit! sink "sib_empty_base" false false 1 (& b))
      (let
        [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))]
        (test.assert-true
          (string.contains
            (& obj.bytes)
            (&
              (bytes-string
                (&
                  (array
                    0x4e
                    0x8d
                    0x1c
                    0xe5
                    0x00
                    0x00
                    0x00
                    0x00
                    -1
                    -1
                    -1
                    -1
                    -1
                    -1
                    -1
                    -1
                    -1
                    -1
                    -1
                    -1)))))
          "empty-base SIB encodes leaq (,%r12,8), %r11 with mod=00 rm=4 base=5 disp32")
        (unless
          coff?
          (let
            [reference
              (unwrap-object
                (linux_asm.assemble-linux-x64-object
                  ".text
.globl sib_empty_base
.type sib_empty_base,@function
sib_empty_base:
    leaq 3(,%rdi,4), %rax
    leaq (,%r12,8), %r11
    leaq -16(,%r8,2), %r9
    ret
.size sib_empty_base, .-sib_empty_base
"
                  false))]
            (test.assert-true
              (string.eq (& obj.bytes) (& reference.bytes))
              "ELF empty-base SIB bytes match assembler byte-for-byte")))))))

(test
  mir-object-comdat-oob-abort-thunk-and-pruning
  (for [c (iterator.range 0 2)]
    (let
      [coff? : bool (= c 1)]
      [sink (mir_obj.mir-data-sink-new coff? false)]
      [b-root (mir_obj.mir-fn-builder-new)]
      [b-oob (mir_obj.mir-fn-builder-new)]
      [s-thunk
        (mir_obj.mir-fn-builder-intern-sym!
          (&mut b-root)
          "tl_abort_thunk.o.I2_rsi")]
      (mir_obj.mir-fn-builder-begin-block! (&mut b-root))
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b-root)
        mir_obj.mir-op-call-sym
        0
        0
        0
        0
        0
        0
        0
        s-thunk)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b-root)
        mir_obj.mir-op-ret
        0
        0
        0
        0
        0
        0
        0
        0)
      (mir_obj.mir-fn-builder-commit!
        sink
        "root_caller"
        false
        false
        1
        (& b-root))
      ;; Idempotent COMDAT thunk registration.
      (mir_obj.mir-data-sink-ensure-oob-const-thunk!
        sink
        "tl_abort_thunk.o.I2_rsi"
        6
        2)
      (mir_obj.mir-data-sink-ensure-oob-const-thunk!
        sink
        "tl_abort_thunk.o.I2_rsi"
        6
        2)
      ;; Optional `tl_oob_abort_at` must survive pruning via `tl_site_tl_oob_abort_at`.
      (set! b-oob.optional true)
      (mir_obj.mir-fn-builder-begin-block! (&mut b-oob))
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b-oob)
        mir_obj.mir-op-ret
        0
        0
        0
        0
        0
        0
        0
        0)
      (mir_obj.mir-fn-builder-commit!
        sink
        "tl_oob_abort_at"
        false
        true
        1
        (& b-oob))
      (test.assert-true
        (mir_obj.mir-data-sink-cold-symbol? sink.address "tl_oob_abort_at")
        "cold symbol table records committed cold function")
      (mir_obj.mir-prune-optional-functions! sink.address "")
      (let
        [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        (test.assert-i64-eq
          ou.fn-units.len
          3
          "root + deduped COMDAT thunk + live tl_oob_abort_at survive pruning")
        (let
          [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))]
          (test.assert-true
            (> (string.string-length (& obj.bytes)) 0)
            "COMDAT abort thunk assembles cleanly on ELF64 and COFF64"))))))

;; With `cross-fn? = false` (non-closed compiles), ELF merges identical tails
;; strictly within each function and never jumps into another function's body.
(test
  mir-shrink-non-closed-tail-merge-stays-intra-function
  (for [size? (array false true)]
    (let
      [sink (mir_obj.mir-data-sink-new false false)]
      (tail-test-commit! sink "fa" 10)
      (tail-test-commit! sink "fb" 20)
      (mir_shrink.merge-tails! sink.address size? false)
      (let
        [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [cuts : i64 0]
        (test.assert-true (> ou.fn-tail.len 0) "intra-function tails merge")
        (for [f (iterator.range 0 2)]
          (let
            [fu (& (array-ref ou.fn-units.slots f))]
            [lo : i64 fu.instr-start]
            [hi : i64 (+ fu.instr-start fu.instr-len)]
            (for [k (iterator.range lo hi)]
              (let
                [t : i64 (array-ref ou.fn-tail.slots k)]
                (when
                  (< t 0)
                  (let
                    [anchor : i64 (- -2 t)]
                    (+= cuts 1)
                    (test.assert-true
                      (and (>= anchor lo) (< anchor hi))
                      "non-closed tail cut stays inside its own function")))))))
        (test.assert-i64-eq
          cuts
          6
          "each function merges its own arms and returns without crossing to the other")
        (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))
        unit))))

;; Identical unlocated `call tl_oob_abort; ud2` blocks merge strictly inside
;; their own function (even when `cross-fn? = true`, on ELF and COFF, warm and
;; cold), while located abort calls (`flags != 0`) stay distinct.
(test
  mir-shrink-merges-unlocated-ud2-tails-intra-function-only
  (for [coff? (array false true)]
    (for [cross? (array false true)]
      (let
        [sink (mir_obj.mir-data-sink-new coff? false)]
        (for [f (iterator.range 0 2)]
          (let
            [b (mir_obj.mir-fn-builder-new)]
            [sym (mir_obj.mir-fn-builder-intern-sym! (&mut b) "tl_oob_abort")]
            (mir_obj.mir-fn-builder-begin-block! (&mut b))
            (when
              coff?
              (mir_obj.mir-fn-builder-push-instr!
                (&mut b)
                mir_obj.mir-op-alu-ri
                8
                mir_obj.mir-alu-sub
                4
                0
                0
                0
                0
                40)
              (mir_obj.mir-fn-builder-set-seh! (&mut b) 0 40 b.instrs.len))
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b)
              mir_obj.mir-op-jcc
              0
              12
              0
              0
              0
              0
              0
              1)
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b)
              mir_obj.mir-op-jcc
              0
              4
              0
              0
              0
              0
              0
              2)
            (when
              coff?
              (mir_obj.mir-fn-builder-push-instr!
                (&mut b)
                mir_obj.mir-op-alu-ri
                8
                mir_obj.mir-alu-add
                4
                0
                0
                0
                0
                40))
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b)
              mir_obj.mir-op-ret
              0
              0
              0
              0
              0
              0
              0
              0)
            (for [_ (iterator.range 0 2)]
              (mir_obj.mir-fn-builder-begin-block! (&mut b))
              (mir_obj.mir-fn-builder-push-instr!
                (&mut b)
                mir_obj.mir-op-call-sym
                0
                0
                0
                0
                0
                0
                0
                sym)
              (mir_obj.mir-fn-builder-push-instr!
                (&mut b)
                mir_obj.mir-op-ud2
                0
                0
                0
                0
                0
                0
                0
                0))
            (mir_obj.mir-fn-builder-commit!
              sink
              (if (= f 0)
                "fa"
                "fb")
              false
              false
              1
              (& b))))
        (mir_shrink.merge-tails! sink.address false cross?)
        (let
          [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
          [cuts : i64 0]
          (test.assert-true
            (> ou.fn-tail.len 0)
            "unlocated ud2 abort tails merge")
          (for [f (iterator.range 0 2)]
            (let
              [fu (& (array-ref ou.fn-units.slots f))]
              [lo : i64 fu.instr-start]
              [hi : i64 (+ fu.instr-start fu.instr-len)]
              (for [k (iterator.range lo hi)]
                (let
                  [t : i64 (array-ref ou.fn-tail.slots k)]
                  (when
                    (< t 0)
                    (let
                      [anchor : i64 (- -2 t)]
                      (+= cuts 1)
                      (test.assert-true
                        (and (>= anchor lo) (< anchor hi))
                        "ud2 abort tail stays inside its own function")))))))
          (test.assert-i64-eq
            cuts
            2
            "each function deduplicates its own pair of abort tails")
          (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) coff?))
          unit))))
  ;; Located abort calls (`flags != 0`) must not share a `ud2` tail.
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [b (mir_obj.mir-fn-builder-new)]
    [sym
      (mir_obj.mir-fn-builder-intern-sym!
        (&mut b)
        ".L_tl_abort_tl_oob_abort_at")]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-jcc
      0
      12
      0
      0
      0
      0
      0
      1)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-jcc
      0
      4
      0
      0
      0
      0
      0
      2)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-ret
      0
      0
      0
      0
      0
      0
      0
      0)
    (for [row (iterator.range 0 2)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-call-sym
        0
        0
        0
        0
        0
        0
        0
        sym)
      (mir_obj.mir-fn-builder-add-abort-row! (&mut b) 1 (+ 10 row) "a.tl" "oob")
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-ud2
        0
        0
        0
        0
        0
        0
        0
        0))
    (mir_obj.mir-fn-builder-commit! sink "floc" false false 1 (& b))
    (mir_shrink.merge-tails! sink.address true true)
    (let
      [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (test.assert-i64-eq
        ou.fn-tail.len
        0
        "located abort calls with abort rows stay distinct")
      (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))
      unit)))

(test
  mir-object-cold-text-section-placement-and-policy
  ;; ELF cold-text = true routes non-function-section cold functions (and cold
  ;; outliner helpers) into `.text.cold` while keeping warm functions in `.text`,
  ;; function-section functions in `.text.<sym>`, and abort thunks in COMDAT.
  ;; ELF cold-text = false (-Os / non-closed) and Windows COFF keep `.text`.
  (for [mode (iterator.range 0 3)]
    (let
      [coff? : bool (= mode 2)]
      [cold-text? : bool (!= mode 1)]
      [sink (mir_obj.mir-data-sink-new coff? false)]
      [bw (mir_obj.mir-fn-builder-new)]
      [bc (mir_obj.mir-fn-builder-new)]
      [bf (mir_obj.mir-fn-builder-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut bw))
      (mir_obj.mir-fn-builder-push-instr!
        (&mut bw)
        mir_obj.mir-op-mov-ri
        8
        0
        0
        0
        0
        0
        0
        1)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut bw)
        mir_obj.mir-op-ret
        0
        0
        0
        0
        0
        0
        0
        0)
      (mir_obj.mir-fn-builder-commit! sink "warm_fn" false false 16 (& bw))
      (mir_obj.mir-fn-builder-begin-block! (&mut bc))
      (let
        [ab-sym
          (mir_obj.mir-fn-builder-intern-sym! (&mut bc) "tl_oob_abort_at")]
        (mir_obj.mir-fn-builder-push-instr!
          (&mut bc)
          mir_obj.mir-op-call-sym
          0
          0
          0
          0
          0
          0
          1
          ab-sym))
      (mir_obj.mir-fn-builder-add-abort-row!
        (&mut bc)
        1
        4097
        ".L_tl_abort_path_l1_cold"
        "cold.tl")
      (mir_obj.mir-fn-builder-push-instr!
        (&mut bc)
        mir_obj.mir-op-ud2
        0
        0
        0
        0
        0
        0
        0
        0)
      (mir_obj.mir-fn-builder-commit! sink "cold_fn" false true 1 (& bc))
      (mir_obj.mir-fn-builder-begin-block! (&mut bf))
      (mir_obj.mir-fn-builder-push-instr!
        (&mut bf)
        mir_obj.mir-op-ret
        0
        0
        0
        0
        0
        0
        0
        0)
      (mir_obj.mir-fn-builder-commit! sink "cold_fsec_fn" true true 1 (& bf))
      (mir_obj.mir-data-sink-ensure-oob-const-thunk!
        sink
        "tl_abort_thunk.oob.3"
        6
        3)
      (let
        [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        (set! ou.cold-text cold-text?)
        (let
          [parser (mir_obj.mir-object-new-reader (& ou))]
          (match (mir_obj.mir-object-populate-reader! (&mut parser) (& ou))
            [(Ok _) unit]
            [(Err reason) (io.panic reason)])
          (let
            [text-sec (asm_layout.section-index (& parser.image) ".text")]
            [cold-sec (asm_layout.section-index (& parser.image) ".text.cold")]
            [warm-id (sym.lookup-named (& parser.image.table) "warm_fn")]
            [cold-id (sym.lookup-named (& parser.image.table) "cold_fn")]
            [fsec-id (sym.lookup-named (& parser.image.table) "cold_fsec_fn")]
            (test.assert-true (>= text-sec 0) ".text section exists")
            (test.assert-i64-eq
              (array-ref parser.image.table.entries.slots warm-id).position.section
              text-sec
              "warm function stays in .text")
            (if (= mode 0)
              (begin
                (test.assert-true
                  (>= cold-sec 0)
                  "ELF cold-text=true creates .text.cold")
                (test.assert-i64-eq
                  (array-ref parser.image.items.slots cold-sec).flags
                  6
                  ".text.cold has SHF_ALLOC|SHF_EXECINSTR")
                (test.assert-i64-eq
                  (array-ref parser.image.table.entries.slots cold-id).position.section
                  cold-sec
                  "ELF cold function lands in .text.cold")
                (test.assert-true
                  (!=
                    (array-ref parser.image.table.entries.slots fsec-id).position.section
                    cold-sec)
                  "function-section cold function stays in its own section"))
              (begin
                (test.assert-i64-eq
                  cold-sec
                  -1
                  "ELF cold-text=false and COFF do not create .text.cold")
                (test.assert-i64-eq
                  (array-ref parser.image.table.entries.slots cold-id).position.section
                  text-sec
                  "cold function stays in .text when cold-text is disabled or COFF")))
            (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))
            unit))))))

(test
  mir-object-detach-cold-text-policy-flags
  ;; mir-data-sink-detach-and-finish places cold code in its own section
  ;; only for closed Linux ELF -O2 (non-Os, non-debug, non-shared, non-PIC).
  (for [c (iterator.range 0 6)]
    (let
      [target
        (if (= c 5)
          (be_state.CompilerBackendTarget.Windows)
          (be_state.CompilerBackendTarget.Linux))]
      [st
        (be_state.compiler-backend-state-new
          (ci.intern-compat-state-capture-active))]
      [sink (mir_obj.mir-data-sink-attach! st target)]
      (be_state.compiler-backend-state-set-opt-level! st 2)
      (be_state.compiler-backend-state-set-closed-link! st true)
      (be_state.compiler-backend-state-set-optimize-for-size! st (= c 1))
      (be_state.compiler-backend-state-set-debug-info! st (= c 2))
      (be_state.compiler-backend-state-set-emission-target-policy!
        st
        (be_state.compiler-backend-target-policy-for-code-model target (= c 3)))
      (be_state.compiler-backend-state-set-absolute-switch-ok!
        st
        (and (!= c 3) (!= c 4) (!= c 5)))
      (match (mir_obj.mir-data-sink-detach-and-finish
        st
        sink
        (be_state.ResultCompilerBackendBuffer.Ok (text_buf.empty)))
        [(Err _) (io.panic "unexpected detach error")]
        [(Ok ou)
          (test.assert-true
            (= ou.cold-text (= c 0))
            "cold-text enabled iff closed Linux ELF -O2 non-Os non-debug non-shared non-PIC")]))))

(test
  mir-object-fallback-recording-and-metrics
  ;; Verify explicit fallback recording across scratch rewind, per-function
  ;; frame-byte computation (Linux push+sub, Linux >4096 probe, Win64 SEH), and
  ;; exact relaxed code-byte inspection on ELF64 (.text + .text.cold) and COFF64.
  (for [mode (iterator.range 0 2)]
    (with-scratch
      (let
        [coff? : bool (= mode 1)]
        [sink (mir_obj.mir-data-sink-new coff? false)]
        [b-warm (mir_obj.mir-fn-builder-new)]
        [b-cold (mir_obj.mir-fn-builder-new)]
        [b-probe (mir_obj.mir-fn-builder-new)]
        ;; Warm function: push rbx (1) + sub $32, rsp (4) + add $32, rsp (4) + pop rbx (1) + ret (1) = 11 bytes.
        (mir_obj.mir-fn-builder-begin-block! (&mut b-warm))
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b-warm)
          mir_obj.mir-op-push-r
          8
          0
          0
          3
          0
          0
          0
          0)
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b-warm)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-sub
          4
          0
          0
          0
          0
          32)
        (when coff? (mir_obj.mir-fn-builder-set-seh! (&mut b-warm) 1 32 2))
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b-warm)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-add
          4
          0
          0
          0
          0
          32)
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b-warm)
          mir_obj.mir-op-pop-r
          8
          0
          3
          0
          0
          0
          0
          0)
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b-warm)
          mir_obj.mir-op-ret
          0
          0
          0
          0
          0
          0
          0
          0)
        (mir_obj.mir-fn-builder-commit!
          sink
          "warm_fn"
          false
          false
          16
          (& b-warm))
        ;; Cold function with short forward jcc (2) + ret (1) + ret (1) = 4 bytes.
        (mir_obj.mir-fn-builder-begin-block! (&mut b-cold))
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b-cold)
          mir_obj.mir-op-jcc
          0
          4
          0
          0
          0
          0
          0
          1)
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b-cold)
          mir_obj.mir-op-ret
          0
          0
          0
          0
          0
          0
          0
          0)
        (mir_obj.mir-fn-builder-begin-block! (&mut b-cold))
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b-cold)
          mir_obj.mir-op-ret
          0
          0
          0
          0
          0
          0
          0
          0)
        (mir_obj.mir-fn-builder-commit! sink "cold_fn" false true 1 (& b-cold))
        ;; Large frame function: Linux probe loop (8 + 8192 + 64 = 8264) or Win64 SEH (16 + 4128 = 4144).
        (mir_obj.mir-fn-builder-begin-block! (&mut b-probe))
        (if coff?
          (begin
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-push-r
              8
              0
              0
              3
              0
              0
              0
              0)
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-push-r
              8
              0
              0
              6
              0
              0
              0
              0)
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-mov-ri
              8
              0
              0
              0
              0
              0
              0
              4128)
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-alu-rr
              8
              mir_obj.mir-alu-sub
              4
              0
              0
              0
              0
              0)
            (mir_obj.mir-fn-builder-set-seh! (&mut b-probe) 2 4128 4)
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-alu-ri
              8
              mir_obj.mir-alu-add
              4
              0
              0
              0
              0
              4128)
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-pop-r
              8
              0
              6
              0
              0
              0
              0
              0)
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-pop-r
              8
              0
              3
              0
              0
              0
              0
              0)
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-ret
              0
              0
              0
              0
              0
              0
              0
              0))
          (begin
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-push-r
              8
              0
              0
              3
              0
              0
              0
              0)
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-lea-idx
              8
              0
              11
              4
              mir_obj.mir-no-reg
              0
              0
              -8192)
            (mir_obj.mir-fn-builder-begin-block! (&mut b-probe))
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-alu-ri
              8
              mir_obj.mir-alu-sub
              4
              0
              0
              0
              0
              4096)
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-cmp-rr
              8
              0
              4
              11
              0
              0
              0
              0)
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-jcc
              0
              5
              0
              0
              0
              0
              0
              1)
            (mir_obj.mir-fn-builder-begin-block! (&mut b-probe))
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-alu-ri
              8
              mir_obj.mir-alu-sub
              4
              0
              0
              0
              0
              64)
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-alu-ri
              8
              mir_obj.mir-alu-add
              4
              0
              0
              0
              0
              8256)
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-pop-r
              8
              0
              3
              0
              0
              0
              0
              0)
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-probe)
              mir_obj.mir-op-ret
              0
              0
              0
              0
              0
              0
              0
              0)))
        (mir_obj.mir-fn-builder-commit!
          sink
          "probe_fn"
          false
          false
          1
          (& b-probe))
        ;; Frameless -Os leaf with two wrapped outliner calls (`push %rbx; call-helper; pop %rbx`):
        ;; frame bytes must stay 0 (wrapper pushes are temporary alignment/clobber guards, not prologue).
        (let
          [b-wrap (mir_obj.mir-fn-builder-new)]
          [b-helper (mir_obj.mir-fn-builder-new)]
          (mir_obj.mir-fn-builder-begin-block! (&mut b-wrap))
          (for [_ (iterator.range 0 2)]
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-wrap)
              mir_obj.mir-op-push-r
              8
              0
              0
              3
              0
              0
              0
              0)
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-wrap)
              mir_obj.mir-op-call-helper
              0
              0
              0
              0
              0
              0
              0
              0)
            (mir_obj.mir-fn-builder-push-instr!
              (&mut b-wrap)
              mir_obj.mir-op-pop-r
              8
              0
              3
              0
              0
              0
              0
              0))
          (mir_obj.mir-fn-builder-push-instr!
            (&mut b-wrap)
            mir_obj.mir-op-ret
            0
            0
            0
            0
            0
            0
            0
            0)
          (mir_obj.mir-fn-builder-commit!
            sink
            "wrapped_os_leaf"
            false
            false
            1
            (& b-wrap))
          (mir_obj.mir-fn-builder-begin-block! (&mut b-helper))
          (mir_obj.mir-fn-builder-push-instr!
            (&mut b-helper)
            mir_obj.mir-op-ret
            0
            0
            0
            0
            0
            0
            0
            0)
          (mir_obj.mir-fn-builder-commit! sink "" false true 1 (& b-helper)))
        ;; Record a fallback inside a scratch arena to verify home-arena ownership.
        (with-scratch
          (mir_obj.mir-sink-record-fallback!
            sink
            "__tl_spmd_ret_uniform_block"
            "precheck:sym-runtime"
            "%2 = add %0, %1 : i64"))
        (let
          [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
          (set! ou.cold-text (not coff?))
          (set! (array-ref ou.fn-units.slots 4).helper 0)
          (test.assert-i64-eq
            ou.fn-fallbacks.len
            1
            "recorded fallback survives scratch rewind and sink finish")
          (test.assert-true
            (string.eq
              (& (array-ref ou.fn-fallbacks.slots 0).symbol)
              "__tl_spmd_ret_uniform_block")
            "fallback symbol preserved")
          (test.assert-true
            (string.eq
              (& (array-ref ou.fn-fallbacks.slots 0).reason)
              "precheck:sym-runtime")
            "fallback reason preserved")
          (test.assert-true
            (string.eq
              (& (array-ref ou.fn-fallbacks.slots 0).instr)
              "%2 = add %0, %1 : i64")
            "refused instruction preserved")
          (test.assert-i64-eq
            (mir_obj.mir-fn-frame-bytes
              (& ou)
              (& (array-ref ou.fn-units.slots 0)))
            40
            "warm function frame bytes = push(8) + sub(32)")
          (test.assert-i64-eq
            (mir_obj.mir-fn-frame-bytes
              (& ou)
              (& (array-ref ou.fn-units.slots 1)))
            0
            "frameless cold function frame bytes = 0")
          (test.assert-i64-eq
            (mir_obj.mir-fn-frame-bytes
              (& ou)
              (& (array-ref ou.fn-units.slots 2)))
            (if coff?
              4144
              8264)
            "large frame function computes exact frame bytes on ELF and COFF")
          (test.assert-i64-eq
            (mir_obj.mir-fn-frame-bytes
              (& ou)
              (& (array-ref ou.fn-units.slots 3)))
            0
            "wrapped -Os frameless leaf ignores push/call-helper/pop wrapper triples")
          (let
            [metrics (mir_obj.mir-object-unit-code-bytes (& ou))]
            (test.assert-true metrics.valid "code-bytes inspection succeeds")
            (test.assert-i64-eq
              (array-ref metrics.fn-code-bytes 0)
              11
              "warm_fn exact encoded bytes = 11")
            (test.assert-i64-eq
              (array-ref metrics.fn-code-bytes 1)
              4
              "cold_fn exact relaxed bytes = 4 (in .text.cold on ELF, .text on COFF)")
            (test.assert-true
              (> (array-ref metrics.fn-code-bytes 2) 0)
              "probe_fn has positive emitted code bytes")
            (test.assert-i64-eq
              (array-ref metrics.fn-code-bytes 3)
              15
              "wrapped_os_leaf exact encoded bytes = 2*(1+5+1) + 1 = 15")
            (test.assert-i64-eq
              (array-ref metrics.fn-code-bytes 4)
              1
              "outliner helper exact encoded bytes = 1")
            (test.assert-i64-eq
              metrics.total-code-bytes
              (+
                (+
                  (+
                    (array-ref metrics.fn-code-bytes 0)
                    (array-ref metrics.fn-code-bytes 1))
                  (array-ref metrics.fn-code-bytes 2))
                (+
                  (array-ref metrics.fn-code-bytes 3)
                  (array-ref metrics.fn-code-bytes 4)))
              "total-code-bytes equals sum of per-function code bytes")))))))

(define (check-wave-tiled-refusal!
  [source : (& str)]
  [target : be_state.CompilerBackendTarget]) : unit
  (match (test_support.compiler-backend-lower-source-for-target
    (string.copy source)
    target)
    [(Ok prog spans owner)
      (let
        [pools (ast.ast-node-pool-reader-context-current)]
        [ps (profile_state.compiler-profile-state-new)]
        [bs
          (be_state.compiler-backend-state-new
            (ci.intern-compat-state-capture-active))]
        (be_state.compiler-backend-state-set-opt-level! bs 2)
        (be_state.compiler-backend-state-set-scalar-registers-enabled! bs true)
        (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
          bs
          pools
          prog
          target
          (be_state.CompilerBackendMode.Scalar)
          spans
          false
          false
          ps)
          [(Ok _) (io.panic "wave-tiled O2 MIR took a refused function")]
          [(Err d)
            (test.assert-true
              (string.contains
                (& (deref d).message)
                "__tl_spmd_ret_uniform_wave1` (precheck:sym-runtime)")
              "a refusal in the second wave ends the emission")])
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas owner)))]
    [(Err _) (io.panic "lower failed in wave-tiled fallback test")]))

(test
  mir-wave-tiled-refusal-linux-win64
  ;; Exercise wave-tiled O2 MIR (>32 IPRA-independent functions crossing B=32)
  ;; when one inside wave 1 fails precheck (`sym-runtime`): the error names it,
  ;; after a full wave of planned functions.
  (let
    [source : String
      (with-scratch
        (let
          [sb : text_buf.TextBuf (text_buf.empty)]
          (for [i (iterator.range 0 34)]
            (let
              [s : String (string.int->string i)]
              [fname : String
                (cond
                  [(= i 33) "__tl_spmd_ret_uniform_wave1"]
                  [else (str_cat.str-cat "wave_leaf_" (& s))])]
              (set!
                sb
                (text_buf.append
                  sb
                  (str_cat.str-cat
                    (str_cat.str-cat "(define (" (& fname))
                    (str_cat.str-cat
                      " [x : i64]) : i64 (+ (* x 5) "
                      (str_cat.str-cat (& s) "))\n")))))))
          (set!
            sb
            (text_buf.append
              sb
              "(define (wave_fb_caller [a : i64]) : i64\n  (let\n    [acc : i64 a]"))
          (for [i (iterator.range 0 34)]
            (when
              (!= i 33)
              (let
                [s : String (string.int->string i)]
                [fname : String (str_cat.str-cat "wave_leaf_" (& s))]
                (set!
                  sb
                  (text_buf.append
                    sb
                    (str_cat.str-cat
                      (str_cat.str-cat "\n    (set! acc (+ acc (" (& fname))
                      " a)))"))))))
          (set! sb (text_buf.append sb "\n    acc))\n"))
          (text_buf.render sb)))]
    (for [ti (iterator.range 0 2)]
      (let
        [iter-arena (arena.make)]
        [target
          (if (= ti 0)
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendTarget.Windows))]
        (in-arena
          iter-arena
          (unsafe
            ;; unsafe: standalone lowering and emission use persistent interner/AST
            ;; arenas and clear transient globals before returning; per-target IR
            ;; and MIR allocations are released before `iter-arena` is destroyed.
            (check-wave-tiled-refusal! (& source) target)))
        (arena.destroy-safe! iter-arena)))))

(test
  mir-object-unit-write-route-report-and-crosscheck
  ;; The route report is written, and refused when runtime text defines a
  ;; function that is not a runtime helper.
  (let
    [dir : String
      (match (fs.try-create-temp-dir "mir-route-report-test")
        [(OkIoString p) p]
        [(ErrIoString e) (io.panic (io.error-message e))])]
    [report-path : String (str_cat.str-cat (& dir) "/report.tsv")]
    [ok-unit : mir_obj.MirObjectUnit
      (mir_obj.mir-object-unit-from-legacy-text
        false
        ".text\ntl_runtime_helper:\n  ret\n")]
    (match (mir_obj.mir-object-unit-write-route-report
      (& ok-unit)
      (& report-path))
      [(Ok) unit]
      [(Err message) (test.assert-true false message)])
    (let
      [content : String
        (match (io.try-read-file (& report-path))
          [(OkIoBytes raw) (buf.to-string raw)]
          [(ErrIoBytes e) (io.panic (io.error-message e))])]
      (test.assert-true
        (string.contains
          (& content)
          "summary\teligible_fns\tmir_fns\tfallback_fns\tcold_fns\ttotal_code_bytes\tlegacy_asm_bytes\n")
        "route report includes summary header")
      (test.assert-true
        (string.contains (& content) "summary\t0\t0\t0\t0\t0\t")
        "route report records zero MIR/fallback summary counts"))
    (let
      [bad-unit : mir_obj.MirObjectUnit
        (mir_obj.mir-object-unit-from-legacy-text
          false
          ".text\n_tl_unrecorded_fn:\n  ret\n")]
      (match (mir_obj.mir-object-unit-write-route-report
        (& bad-unit)
        (& report-path))
        [(Ok)
          (test.assert-true
            false
            "a function label in runtime text must fail the crosscheck")]
        [(Err message)
          (test.assert-true
            (string.contains
              (& message)
              "unrecorded fallback function in legacy-asm: _tl_unrecorded_fn")
            "the crosscheck error names the runtime-text label")]))
    (match (fs.try-remove-file-if-exists (& report-path))
      [(OkIoUnit) unit]
      [(ErrIoUnit _) unit])
    (match (fs.try-remove-dir-if-exists (& dir))
      [(OkIoUnit) unit]
      [(ErrIoUnit _) unit])))

(test
  mir-wave-tiled-regalloc-emission-linux-win64-poison
  ;; Exercise >32 IPRA-independent functions (crossing B=32 wave boundary) with
  ;; entry-word params, alloc-zero, mutual recursion, and cross-wave IPRA calls
  ;; on Linux ELF64 and Win64 COFF64 under active arena poisoning.
  (tl_arena_poison_enable)
  (let
    [sb : text_buf.TextBuf
      (text_buf.append (text_buf.empty) "(defstruct Pair (a i64) (b i64))\n")]
    (for [i (iterator.range 0 54)]
      (let
        [s : String (string.int->string i)]
        (set!
          sb
          (text_buf.append
            sb
            (cond
              [(= (% i 3) 0)
                (str_cat.str-cat
                  (str_cat.str-cat "(define (leaf_" (& s))
                  (str_cat.str-cat
                    " [x : i64]) : i64 (+ (* x 3) "
                    (str_cat.str-cat (& s) "))\n")))]
              [(= (% i 3) 1)
                (str_cat.str-cat
                  (str_cat.str-cat "(define (leaf_" (& s))
                  (str_cat.str-cat
                    " [p : Pair]) : i64 (+ p.a (+ p.b "
                    (str_cat.str-cat (& s) ")))\n")))]
              [else
                (str_cat.str-cat
                  (str_cat.str-cat "(define (leaf_" (& s))
                  (str_cat.str-cat
                    " [x : i64]) : i64 (let [a : (Array i64 4) (array 0 0 0 0)] (set! (array-ref a 1) (+ x "
                    (str_cat.str-cat (& s) ")) (array-ref a 1)))\n")))])))))
    (set!
      sb
      (text_buf.append
        sb
        "(define (cyc_a [n : i64]) : i64 (if (<= n 0) 1 (+ 1 (cyc_b (- n 1)))))
(define (cyc_b [n : i64]) : i64 (if (<= n 0) 2 (+ 2 (cyc_a (- n 1)))))
(define (wave_caller [a : i64] [b : i64]) : i64
  (let
    [acc : i64 (+ b (cyc_a 3))]"))
    (for [i (iterator.range 0 54)]
      (let
        [s : String (string.int->string i)]
        (set!
          sb
          (text_buf.append
            sb
            (if (= (% i 3) 1)
              (str_cat.str-cat
                (str_cat.str-cat "\n    (set! acc (+ acc (leaf_" (& s))
                " (Pair a b))))")
              (str_cat.str-cat
                (str_cat.str-cat "\n    (set! acc (+ acc (leaf_" (& s))
                " a)))"))))))
    (set! sb (text_buf.append sb "\n    (+ acc b)))\n"))
    (let
      [source : String (text_buf.render sb)]
      (for [ti (iterator.range 0 2)]
        (let
          [target
            (if (= ti 0)
              (be_state.CompilerBackendTarget.Linux)
              (be_state.CompilerBackendTarget.Windows))]
          (match (test_support.compiler-backend-lower-source-for-target
            (string.copy (& source))
            target)
            [(Ok prog spans owner)
              (let
                [pools (ast.ast-node-pool-reader-context-current)]
                [ps (profile_state.compiler-profile-state-new)]
                [bs
                  (be_state.compiler-backend-state-new
                    (ci.intern-compat-state-capture-active))]
                (be_state.compiler-backend-state-set-opt-level! bs 2)
                (be_state.compiler-backend-state-set-scalar-registers-enabled!
                  bs
                  true)
                (let
                  [ou
                    (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                      bs
                      pools
                      prog
                      target
                      (be_state.CompilerBackendMode.Scalar)
                      spans
                      false
                      false
                      ps)
                      [(Ok u) u]
                      [(Err _) (io.panic "wave-tiled O2 MIR emit failed")])]
                  [obj
                    (unwrap-object
                      (mir_obj.mir-object-unit-assemble (& ou) false))]
                  [asm-text (mir_print.mir-object-unit-print-asm (& ou))]
                  (test.assert-true
                    (>= ou.fn-units.len 39)
                    "wave-tiled O2 MIR emitted >32 functions across wave boundary")
                  (test.assert-true
                    (> (string.string-length (& obj.bytes)) 0)
                    "wave-tiled O2 MIR object assembled cleanly")
                  (test.assert-true
                    (string.contains (& asm-text) "_tl_wave_caller:")
                    "wave_caller emitted cleanly")
                  (lower.compiler-lower-arena-state-release!
                    (lower.compiler-lower-state-arenas owner))))]
            [(Err _) (io.panic "lower failed in wave-tiled test")]))))))

(test
  mir-object-int-literal-pool-dedup-and-elf-coff
  (for [c (iterator.range 0 2)]
    (let
      [coff? : bool (= c 1)]
      [sink (mir_obj.mir-data-sink-new coff? true)]
      [v1 : i64 2654435761]
      [v2 : i64 (- 0 7046029254386353131)]
      [v3 : i64 (shl 1 63)]
      [l1a : String (mir_obj.mir-data-sink-int-literal! sink v1)]
      [l1b : String (mir_obj.mir-data-sink-int-literal! sink v1)]
      [l2 : String (mir_obj.mir-data-sink-int-literal! sink v2)]
      [l3 : String (mir_obj.mir-data-sink-int-literal! sink v3)]
      [b (mir_obj.mir-fn-builder-new)]
      [s1 (mir_obj.mir-fn-builder-intern-sym! (&mut b) (& l1a))]
      [s2 (mir_obj.mir-fn-builder-intern-sym! (&mut b) (& l2))]
      [s3 (mir_obj.mir-fn-builder-intern-sym! (&mut b) (& l3))]
      (test.assert-true
        (string.eq (& l1a) ".L_tl_lit_000000009e3779b1")
        "positive wide literal label uses 16 lowercase hex digits")
      (test.assert-true
        (string.eq (& l1a) (& l1b))
        "duplicate literal returns identical label")
      (test.assert-true
        (string.eq (& l3) ".L_tl_lit_8000000000000000")
        "i64::MIN literal formats without sign prefix")
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-imul-rm-sym
        8
        0
        0
        0
        0
        0
        0
        s1)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-alu-rm-sym
        8
        mir_obj.mir-alu-xor
        0
        0
        0
        0
        0
        s2)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-cmp-mr
        8
        0
        0
        mir_obj.mir-rip-reg
        mir_obj.mir-no-reg
        0
        0
        (shl (+ s3 1) 32))
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-ret
        0
        0
        0
        0
        0
        0
        0
        0)
      (mir_obj.mir-fn-builder-commit! sink "lit_pool_fn" false false 16 (& b))
      (let
        [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        (test.assert-i64-eq
          ou.units.len
          1
          "deduped literals pack into one tier-0 Rodata unit")
        (test.assert-i64-eq
          (array-ref ou.units.slots 0).optional-tier
          0
          "literal pool unit is tier 0 so pruning never drops it")
        (test.assert-i64-eq
          (array-ref ou.units.slots 0).item-len
          7
          "one Align 8 plus three (Label, WordConst) pairs")
        (let
          [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))]
          (test.assert-true
            (> (string.string-length (& obj.bytes)) 0)
            "literal pool object assembles cleanly on ELF64 and COFF64"))))))

(test
  mir-object-win64-unwind-save-xmm128-and-nonvol
  ;; Verify UWOP_SAVE_XMM128 (opcode 8) and UWOP_SAVE_NONVOL (opcode 4)
  ;; emitted by mir-win64-build-unwind for framed and FPO Win64 prologues.
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    [b (mir_obj.mir-fn-builder-new)]
    [no-reg : i64 mir_obj.mir-no-reg]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    ;; pushq %rbp; movq %rsp, %rbp; subq $64, %rsp;
    ;; movdqu %xmm6, 0(%rsp); movq %r14, 32(%rsp); movq %r15, 24(%rsp)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-push-r
      8
      0
      0
      5
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-mov-rr
      8
      0
      5
      4
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-alu-ri
      8
      mir_obj.mir-alu-sub
      4
      0
      0
      0
      0
      64)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-store-xmm
      16
      0
      no-reg
      4
      6
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-store-r
      8
      0
      no-reg
      4
      14
      0
      0
      32)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-store-r
      8
      0
      no-reg
      4
      15
      0
      0
      24)
    (mir_obj.mir-fn-builder-set-seh! (&mut b) 1 64 b.instrs.len)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-load-xmm
      16
      0
      6
      4
      no-reg
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-load
      8
      0
      15
      4
      no-reg
      0
      0
      24)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-load
      8
      0
      14
      4
      no-reg
      0
      0
      32)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-leave
      0
      0
      0
      0
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-ret
      0
      0
      0
      0
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-commit!
      sink
      "win64_xmm_seh_fn"
      false
      false
      16
      (& b))
    (let
      [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      [fu (& (array-ref ou.fn-units.slots 0))]
      [uw (mir_obj.mir-win64-build-unwind (& ou) fu)]
      (test.assert-true uw.valid "Win64 XMM+GP save unwind info is valid")
      (test.assert-i64-eq
        uw.slots
        8
        "1 push + 1 alloc + 2 xmm + 2 gp + 2 gp = 8 slots")
      (test.assert-i64-eq uw.codes.len 5 "5 reverse-ordered unwind codes")
      ;; Reverse order: r15 save, r14 save, xmm6 save, alloc 64, push rbp.
      (test.assert-i64-eq
        (array-ref uw.codes.slots 0).kind
        7
        "code 0 is SAVE_NONVOL")
      (test.assert-i64-eq
        (array-ref uw.codes.slots 0).opcode
        (+ (shl 15 4) 4)
        "r15 opcode")
      (test.assert-i64-eq (array-ref uw.codes.slots 0).operand 3 "24 / 8 = 3")
      (test.assert-i64-eq
        (array-ref uw.codes.slots 1).kind
        7
        "code 1 is SAVE_NONVOL")
      (test.assert-i64-eq
        (array-ref uw.codes.slots 1).opcode
        (+ (shl 14 4) 4)
        "r14 opcode")
      (test.assert-i64-eq (array-ref uw.codes.slots 1).operand 4 "32 / 8 = 4")
      (test.assert-i64-eq
        (array-ref uw.codes.slots 2).kind
        5
        "code 2 is SAVE_XMM128")
      (test.assert-i64-eq
        (array-ref uw.codes.slots 2).opcode
        (+ (shl 6 4) 8)
        "xmm6 opcode")
      (test.assert-i64-eq (array-ref uw.codes.slots 2).operand 0 "0 / 16 = 0")
      (test.assert-i64-eq
        (array-ref uw.codes.slots 3).kind
        1
        "code 3 is ALLOC_SMALL")
      (test.assert-i64-eq
        (array-ref uw.codes.slots 4).kind
        0
        "code 4 is PUSH_NONVOL")
      (let
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))]
        (test.assert-true
          (> (string.string-length (& obj.bytes)) 0)
          "COFF64 object with UWOP_SAVE_XMM128 assembles cleanly")))))

(test
  mir-object-tls-current-arena-elf-tpoff-and-win64-gs
  (test.assert-i64-eq
    mir_obj.mir-op-count
    63
    "TLS current-arena sub-ops add zero MIR opcodes (mir-op-count stays 63)")
  (test.assert-i64-eq
    (mir_obj.mir-instr-bytes
      (& (mir_obj.MirInstr (cast mir_obj.mir-op-sys : u8) 8 3 0 0 0 0 0 0)))
    22
    "mir-op-sys cc=3 encodes 22 bytes")
  (test.assert-i64-eq
    (mir_obj.mir-instr-bytes
      (& (mir_obj.MirInstr (cast mir_obj.mir-op-sys : u8) 8 4 0 7 0 0 0 0)))
    23
    "mir-op-sys cc=4 encodes 23 bytes")
  ;; Linux ELF64: verify exact R_X86_64_TPOFF32 (23) and R_X86_64_PC32 (2)
  ;; relocations and exact instruction bytes for load (cc=3) and store (cc=4).
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [b (mir_obj.mir-fn-builder-new)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    ;; Load (flags=0).
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-sys
      8
      3
      0
      0
      0
      0
      0
      0)
    ;; Store %rdi with external __tl_null_arena (flags=2).
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-sys
      8
      4
      0
      7
      0
      0
      2
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-ret
      0
      0
      0
      0
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-commit! sink "tls_elf_fn" false false 16 (& b))
    (let
      [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))]
      [elf-bytes (buf.to-array (buf.from-string (string.copy (& obj.bytes))))]
      [req
        (elf_reader.ElfReadRequest
          (elf_reader.ElfIdentity 1 2)
          (elf_reader.default-limits))]
      (match (elf_reader.read-object (& elf-bytes) (& req))
        [(ReadFailed _)
          (test.assert-true false "TLS ELF64 object must parse cleanly")]
        [(ReadObject parsed)
          (let
            [tpoff-count : i64 0]
            [pc32-count : i64 0]
            [tpoff-off0 : i64 -1]
            [tpoff-off1 : i64 -1]
            (for [ri (iterator.range 0 (array-length (& parsed.relocations)))]
              (let
                [rel (& (array-ref parsed.relocations ri))]
                (when
                  (= rel.number 23)
                  (if (= tpoff-count 0)
                    (set! tpoff-off0 (cast rel.offset : i64))
                    (set! tpoff-off1 (cast rel.offset : i64)))
                  (+= tpoff-count 1))
                (when (= rel.number 2) (+= pc32-count 1))))
            (test.assert-i64-eq
              tpoff-count
              2
              "ELF TLS load+store emit two R_X86_64_TPOFF32 relocations")
            (test.assert-i64-eq
              tpoff-off0
              5
              "TLS load R_X86_64_TPOFF32 sits at +5")
            (test.assert-i64-eq
              tpoff-off1
              41
              "TLS store R_X86_64_TPOFF32 sits at 22+7+3+4+5=41")
            (test.assert-i64-eq
              pc32-count
              1
              "ELF TLS store emits one R_X86_64_PC32 null-arena relocation"))])))
  ;; Win64 COFF64: verify exact %gs:0x28 bytes (load and store %rcx) and
  ;; target-mismatch / invalid-register error rejection.
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    [b (mir_obj.mir-fn-builder-new)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    ;; Load Win64 (flags=1).
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-sys
      8
      3
      0
      0
      0
      0
      1
      0)
    ;; Store Win64 %rcx external __tl_null_arena (flags=3).
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-sys
      8
      4
      0
      1
      0
      0
      3
      0)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-ret
      0
      0
      0
      0
      0
      0
      0
      0)
    (mir_obj.mir-fn-builder-commit! sink "tls_win_fn" false false 16 (& b))
    (let
      [ou
        (mir_obj.mir-data-sink-finish
          sink
          (text_buf.append
            (text_buf.empty)
            "    .section .rdata,\"dr\"\n.L_tl_null_arena:\n    .zero 64\n"))]
      [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))]
      [bytes (buf.to-array (buf.from-string (string.copy (& obj.bytes))))]
      [n : i64 (array-length (& bytes))]
      [found-load? : bool false]
      [found-store? : bool false]
      (for [i (iterator.range 0 (- n 9))]
        (when
          (and
            (= (cast (array-ref bytes i) : i64) 0x65)
            (= (cast (array-ref bytes (+ i 1)) : i64) 0x48)
            (= (cast (array-ref bytes (+ i 2)) : i64) 0x8b)
            (= (cast (array-ref bytes (+ i 3)) : i64) 0x04)
            (= (cast (array-ref bytes (+ i 4)) : i64) 0x25)
            (= (cast (array-ref bytes (+ i 5)) : i64) 0x28)
            (= (cast (array-ref bytes (+ i 6)) : i64) 0x00)
            (= (cast (array-ref bytes (+ i 7)) : i64) 0x00)
            (= (cast (array-ref bytes (+ i 8)) : i64) 0x00))
          (set! found-load? true))
        (when
          (and
            (= (cast (array-ref bytes i) : i64) 0x65)
            (= (cast (array-ref bytes (+ i 1)) : i64) 0x48)
            (= (cast (array-ref bytes (+ i 2)) : i64) 0x89)
            (= (cast (array-ref bytes (+ i 3)) : i64) 0x0c)
            (= (cast (array-ref bytes (+ i 4)) : i64) 0x25)
            (= (cast (array-ref bytes (+ i 5)) : i64) 0x28)
            (= (cast (array-ref bytes (+ i 6)) : i64) 0x00)
            (= (cast (array-ref bytes (+ i 7)) : i64) 0x00)
            (= (cast (array-ref bytes (+ i 8)) : i64) 0x00))
          (set! found-store? true)))
      (test.assert-true
        found-load?
        "Win64 COFF TLS load emits exact `movq %gs:0x28, %rax` bytes")
      (test.assert-true
        found-store?
        "Win64 COFF TLS store emits exact `movq %rcx, %gs:0x28` bytes")))
  ;; Target mismatch fails closed.
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [b (mir_obj.mir-fn-builder-new)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-sys
      8
      3
      0
      0
      0
      0
      1
      0)
    (mir_obj.mir-fn-builder-commit! sink "tls_bad_target" false false 16 (& b))
    (let
      [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (match (mir_obj.mir-object-unit-assemble (& ou) false)
        [(Ok _) (test.assert-true false "Win64 TLS flag on ELF must fail")]
        [(Err _) unit]))))

;; C392: an open abort thunk's COMDAT name spells each body instruction in
;; fixed-width hex, so even an INT64_MIN constant names a valid symbol.
(test
  mir-abort-thunk-name-spells-any-constant
  (let
    [b (mir_obj.mir-fn-builder-new)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-mov-ri
      8
      0
      2
      0
      0
      0
      0
      (- (- 0 9223372036854775807) 1))
    (let
      [name
        (mir_shrink.abort-thunk-name "tl_abort_thunk.o.at" (& b.instrs) 0 1)]
      (test.assert-true
        (string.eq
          (& name)
          "tl_abort_thunk.o.at.01080002000000008000000000000000")
        "INT64_MIN staging constant spells as unsigned hex")
      (test.assert-true
        (not (string.contains (& name) "-"))
        "abort thunk names carry no sign"))))

;; An inner direct-object emission Err stays fatal and detaches the MIR data
;; sink instead of producing a partial MirObjectUnit or falling back.
(test
  mir-data-sink-detach-and-finish-propagates-error
  (let
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [sink : mir_obj.MirDataSinkHandle
      (mir_obj.mir-data-sink-attach!
        state
        (be_state.CompilerBackendTarget.Linux))]
    [diag : diagnostic.CompilerDiagnostic
      (diagnostic.compiler-diagnostic-at-start
        "input.tl"
        "direct object failed")]
    [result : mir_obj.ResultMirObjectUnit
      (mir_obj.mir-data-sink-detach-and-finish
        state
        sink
        (be_state.ResultCompilerBackendBuffer.Err (box diag)))]
    [detached : bool
      (= (be_state.compiler-backend-state-mir-data-sink-address state) 0)]
    [failed : bool
      (match result
        [(Ok _) false]
        [(Err kept)
          (string.eq
            (diagnostic.compiler-diagnostic-message (& (deref kept)))
            "direct object failed")])]
    (backend.compiler-backend-state-release-final-arenas! state)
    (test.assert-true
      detached
      "mir-data-sink-detach-and-finish must detach the MIR data sink on Err")
    (test.assert-true
      failed
      "mir-data-sink-detach-and-finish must propagate the Err diagnostic")))

;; Over-aligned non-library globals on Windows COFF emit `.data` and `.bss`
;; with `.balign 64` / `.balign 4096` and encode matching COFF section
;; alignment flags, matching the same data assembled from text byte for byte.
(test
  mir-data-sink-coff-overaligned-data-and-bss
  (let
    [coff-sink (mir_obj.mir-data-sink-new true false)]
    (let
      [u1 (mir_obj.mir-data-sink-begin-unit coff-sink)]
      (mir_obj.mir-data-sink-push-align! coff-sink 64)
      (mir_obj.mir-data-sink-push-global! coff-sink "aligned_data_64")
      (mir_obj.mir-data-sink-push-label! coff-sink "aligned_data_64")
      (mir_obj.mir-data-sink-push-zero! coff-sink 64)
      (let
        [sec (mir_obj.MirSectionSpec.Data)]
        (mir_obj.mir-data-sink-end-unit! coff-sink (& sec) 0 u1)))
    (let
      [u2 (mir_obj.mir-data-sink-begin-unit coff-sink)]
      (mir_obj.mir-data-sink-push-align! coff-sink 4096)
      (mir_obj.mir-data-sink-push-global! coff-sink "aligned_bss_4096")
      (mir_obj.mir-data-sink-push-label! coff-sink "aligned_bss_4096")
      (mir_obj.mir-data-sink-push-zero! coff-sink 4096)
      (let
        [sec (mir_obj.MirSectionSpec.Bss)]
        (mir_obj.mir-data-sink-end-unit! coff-sink (& sec) 0 u2)))
    (let
      [coff-unit (mir_obj.mir-data-sink-finish coff-sink (text_buf.empty))]
      [coff-legacy
        ".data
    .balign 64
    .globl aligned_data_64
aligned_data_64:
    .zero 64
.section .bss,\"bw\"
    .balign 4096
    .globl aligned_bss_4096
aligned_bss_4096:
    .zero 4096
"]
      [direct
        (unwrap-object (mir_obj.mir-object-unit-assemble (& coff-unit) true))]
      [legacy
        (unwrap-object
          (windows_asm.assemble-windows-x64-object (& coff-legacy) true))]
      (test.assert-true
        (string.eq (& direct.bytes) (& legacy.bytes))
        "COFF over-aligned .data (64) and .bss (4096) match the same data assembled from text"))))

;; Commit a framed Win64 COMDAT function with optional abort row for COFF
;; folding/capping tests.
(define (commit-coff-comdat-fn!
  [sink : mir_obj.MirDataSinkHandle]
  [name : (& str)]
  [imm : i64]
  [local? : bool]
  [abort? : bool]) : unit
  (let
    [b (mir_obj.mir-fn-builder-new)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-alu-ri
      8
      mir_obj.mir-alu-sub
      4
      0
      0
      0
      0
      40)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-mov-ri
      8
      0
      0
      0
      0
      0
      0
      imm)
    (when
      abort?
      (let
        [ab (mir_obj.mir-fn-builder-intern-sym! (&mut b) "tl_abort_thunk.o.at")]
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b)
          mir_obj.mir-op-call-sym
          0
          0
          0
          0
          0
          0
          1
          ab)
        (mir_obj.mir-fn-builder-add-abort-row!
          (&mut b)
          1
          4097
          ".L_tl_abort_path_c0"
          "src/comdat_test.tl")))
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-alu-ri
      8
      mir_obj.mir-alu-add
      4
      0
      0
      0
      0
      40)
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-ret
      0
      0
      0
      0
      0
      0
      0
      0)
    (set! b.seh-push-count 0)
    (set! b.seh-stack-alloc 40)
    (set! b.seh-prolog-end 1)
    (set! b.seh-at 0)
    (set! b.local? local?)
    (mir_obj.mir-fn-builder-commit! sink name true false 16 (& b))))

(test
  mir-shrink-coff-comdat-folding-and-key-offset
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    [exports : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    (commit-coff-comdat-fn! sink "twin_a" 42 false true)
    (commit-coff-comdat-fn! sink "twin_b" 42 false true)
    (commit-coff-comdat-fn! sink "local_c" 42 true true)
    (commit-coff-comdat-fn! sink "tl_abort_thunk.0" 42 false true)
    (commit-coff-comdat-fn! sink "hot_callee" 99 false false)
    ;; Repeated preserved-to-arg copy before calls to twin_a (folded, skipped)
    ;; and hot_callee (reachable non-folded, takes arg-entry stub and moves to
    ;; plain `.text` so every remaining COMDAT keeps its key at offset 0).
    (let
      [caller (mir_obj.mir-fn-builder-new)]
      [ta (mir_obj.mir-fn-builder-intern-sym! (&mut caller) "twin_a")]
      [tb (mir_obj.mir-fn-builder-intern-sym! (&mut caller) "twin_b")]
      [hc (mir_obj.mir-fn-builder-intern-sym! (&mut caller) "hot_callee")]
      (mir_obj.mir-fn-builder-begin-block! (&mut caller))
      (mir_obj.mir-fn-builder-push-instr!
        (&mut caller)
        mir_obj.mir-op-mov-rr
        8
        0
        1
        3
        0
        0
        0
        0)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut caller)
        mir_obj.mir-op-call-sym
        0
        0
        0
        0
        0
        0
        0
        ta)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut caller)
        mir_obj.mir-op-mov-rr
        8
        0
        1
        3
        0
        0
        0
        0)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut caller)
        mir_obj.mir-op-call-sym
        0
        0
        0
        0
        0
        0
        0
        ta)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut caller)
        mir_obj.mir-op-mov-rr
        8
        0
        1
        3
        0
        0
        0
        0)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut caller)
        mir_obj.mir-op-call-sym
        0
        0
        0
        0
        0
        0
        0
        hc)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut caller)
        mir_obj.mir-op-mov-rr
        8
        0
        1
        3
        0
        0
        0
        0)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut caller)
        mir_obj.mir-op-call-sym
        0
        0
        0
        0
        0
        0
        0
        hc)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut caller)
        mir_obj.mir-op-call-sym
        0
        0
        0
        0
        0
        0
        0
        tb)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut caller)
        mir_obj.mir-op-ret
        0
        0
        0
        0
        0
        0
        0
        0)
      (mir_obj.mir-fn-builder-commit! sink "_tl_start" true false 16 (& caller)))
    (mir_shrink.fold-identical-functions! sink.address (& exports))
    (mir_shrink.take-image-arg-entries! sink.address (& exports))
    (mir_shrink.cap-coff-function-sections! sink.address (& exports))
    (let
      [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (test.assert-i64-eq
        (array-ref ou.fn-fold.slots 1)
        0
        "one_only twin_b folds into one_only twin_a")
      (test.assert-i64-eq
        (array-ref ou.fn-fold.slots 2)
        -1
        "local discard COMDAT never folds into one_only COMDAT")
      (test.assert-i64-eq
        (array-ref ou.fn-fold.slots 3)
        -1
        "tl_abort_thunk.* discard COMDAT never folds into one_only COMDAT")
      (test.assert-string-eq
        (& (array-ref ou.fn-units.slots 0).entry)
        ""
        "folded COFF COMDAT skips arg-entry stub so COMDAT key stays at offset 0")
      (test.assert-true
        (> (string.string-length (& (array-ref ou.fn-units.slots 4).entry)) 0)
        "reachable multi-caller hot_callee receives an arg-entry stub")
      (test.assert-false
        (array-ref ou.fn-units.slots 4).function-section
        "arg-entry callee moves to plain .text so no COMDAT key has nonzero offset")
      (let
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))]
        [raw (buf.to-array (buf.from-bytes (buf.str-as-bytes (& obj.bytes))))]
        [parsed
          (match (coff_reader.read (& raw) (& (coff_reader.default-limits)))
            [(Object o) o]
            [_ (io.panic "COFF object failed to parse")])]
        [twin-a-sec : i64 -1]
        [twin-b-sec : i64 -1]
        [pdata-count : i64 0]
        (for [si (iterator.range 0 parsed.sections.len)]
          (when
            (string.eq (& (array-ref parsed.sections.slots si).name) ".pdata")
            (+= pdata-count 1)))
        ;; twin_a (with folded twin_b), local_c, tl_abort_thunk.0 -> 3 COMDAT
        ;; .pdata sections + 1 plain .pdata for hot_callee = 4 .pdata sections
        ;; (zero orphan .pdata for dropped twin_b).
        (test.assert-i64-eq
          pdata-count
          4
          "folded twin drops its .pdata so zero orphan .pdata sections remain")
        (for [j (iterator.range 0 parsed.symbols.len)]
          (let
            [s (& (array-ref parsed.symbols.slots j))]
            (when (string.eq (& s.name) "twin_a") (set! twin-a-sec s.section))
            (when
              (string.eq (& s.name) "twin_b")
              (set! twin-b-sec s.section)
              (test.assert-i64-eq
                s.storage
                2
                "folded twin_b stays an external COFF symbol")
              (test.assert-i64-eq
                s.value
                0
                "folded twin_b sits at offset 0 of twin_a's COMDAT"))
            (when
              (and (= s.storage 3) (= s.aux-count 1))
              (let
                [def (coff_reader.section-definition (& parsed) j)]
                (when
                  (and
                    (or (= def.selection 1) (= def.selection 2))
                    (< (+ j 1) parsed.symbols.len))
                  (let
                    [k (& (array-ref parsed.symbols.slots (+ j 1)))]
                    (test.assert-i64-eq
                      k.value
                      0
                      "every keyed COFF COMDAT selection symbol has Value == 0")))))))
        (test.assert-true
          (and (> twin-a-sec 0) (= twin-a-sec twin-b-sec))
          "twin_a and folded twin_b share one COFF COMDAT section")))))

(test
  mir-shrink-coff-section-cap-spills-and-rewrites-switch-tables
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    [exports : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    ;; _tl_start calls live_a (with switch table); dead_fn is unreachable;
    ;; local_entry is a discard COMDAT.
    (let
      [entry (mir_obj.mir-fn-builder-new)]
      [la (mir_obj.mir-fn-builder-intern-sym! (&mut entry) "live_a")]
      (mir_obj.mir-fn-builder-begin-block! (&mut entry))
      (mir_obj.mir-fn-builder-push-instr!
        (&mut entry)
        mir_obj.mir-op-call-sym
        0
        0
        0
        0
        0
        0
        0
        la)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut entry)
        mir_obj.mir-op-ret
        0
        0
        0
        0
        0
        0
        0
        0)
      (mir_obj.mir-fn-builder-commit! sink "_tl_start" true false 16 (& entry)))
    (commit-coff-comdat-fn! sink "live_a" 11 false true)
    (commit-coff-comdat-fn! sink "dead_fn" 22 false true)
    (commit-coff-comdat-fn! sink "local_entry" 33 true false)
    ;; Switch table targeting live_a's COMDAT.
    (let
      [st (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-align! sink 4)
      (mir_obj.mir-data-sink-push-label! sink ".Lsw_live_a")
      (mir_obj.mir-data-sink-push-word-const! sink 0 4)
      (mir_obj.mir-data-sink-end-unit!
        sink
        (& (mir_obj.MirSectionSpec.CoffComdatText "live_a"))
        0
        st))
    ;; Fixed reserve=1024, unique_xdata=1, unique_paths=1 -> fixed=1026.
    ;; Budget=5 fits local_entry (cost 2) + dead_fn (cost 3) = 5, spilling
    ;; reachable _tl_start and live_a to plain `.text`.
    (mir_shrink.cap-coff-function-sections-with-limit!
      sink.address
      (& exports)
      1031)
    (let
      [ou (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (test.assert-false
        (array-ref ou.fn-units.slots 0).function-section
        "reachable _tl_start spills to plain .text under tight cap")
      (test.assert-false
        (array-ref ou.fn-units.slots 1).function-section
        "reachable live_a spills to plain .text under tight cap")
      (test.assert-true
        (array-ref ou.fn-units.slots 2).function-section
        "unreachable dead_fn keeps COMDAT priority for linker GC")
      (test.assert-true
        (array-ref ou.fn-units.slots 3).function-section
        "local discard COMDAT keeps COMDAT priority")
      (let
        [sw-spilled? : bool
          (match (& (array-ref ou.units.slots 0).section)
            [(Text) true]
            [_ false])]
        (test.assert-true
          sw-spilled?
          "spilled function's CoffComdatText switch table rewrites to plain .text"))
      (let
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& ou) false))]
        (test.assert-true
          (> (string.string-length (& obj.bytes)) 64)
          "mixed COMDAT + spilled plain-.text COFF object assembles cleanly")))))

(test
  mir-shrink-coff-comdat-outlines-one-only-and-vetoes-discard
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    [names (array "one_a" "one_b" "disc_a" "disc_b")]
    (for [i (iterator.range 0 4)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (mir_leaf.push-reg! (&mut b) 3)
        (mir_leaf.alu!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-sub
          4
          0
          32)
        (mir_obj.mir-fn-builder-set-seh! (&mut b) 1 32 b.instrs.len)
        (for [j (iterator.range 0 4)]
          (tail-test-push!
            (&mut b)
            mir_obj.mir-op-alu-ri
            0
            (+
              (if (< i 2)
                2048
                3072)
              j)))
        (tail-test-push! (&mut b) mir_obj.mir-op-alu-ri 0 (+ i 1))
        (mir_leaf.alu!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-add
          4
          0
          32)
        (mir_leaf.pop-reg! (&mut b) 3)
        (mir_leaf.br! (&mut b) mir_obj.mir-op-ret 0 0)
        (set! b.local? (>= i 2))
        (mir_obj.mir-fn-builder-commit!
          sink
          (& (array-ref names i))
          true
          false
          1
          (& b))))
    (mir_shrink.merge-tails! sink.address true true)
    (mir_shrink.outline-runs! sink.address true)
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (test.assert-i64-eq
        u.fn-units.len
        5
        "one_only COFF COMDATs share one helper while discard COMDATs stay unoutlined")
      (test.assert-true
        (< (array-ref u.fn-units.slots 0).instr-len 11)
        "one_a calls shared helper")
      (test.assert-i64-eq
        (array-ref u.fn-units.slots 2).instr-len
        10
        "disc_a stays unoutlined")
      (let
        [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& u) false))]
        (test.assert-true
          (> (string.string-length (& obj.bytes)) 64)
          "outlined COFF COMDAT object assembles cleanly")))))