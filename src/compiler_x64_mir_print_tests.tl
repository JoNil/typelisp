;; compiler_x64_mir_print_tests.tl - Byte-identical assembly round-trip tests
;; for `compiler_x64_mir_print` across ELF64 and COFF64.
(import compiler_abi as abi)
(import compiler_assemble_linux_x64 as linux_asm)
(import compiler_assemble_windows_x64 as windows_asm)
(import compiler_ir_types as ir_types)
(import compiler_object_archive as archive)
(import compiler_x64_mir_debug as mir_dbg)
(import compiler_x64_mir_object as mir_obj)
(import compiler_x64_mir_print as mir_print)
(import compiler_x64_mir_shrink as mir_shrink)
(import stdlib.byte_buf_core as buf)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.test)
(import stdlib.text_buf)

(define (unwrap-object [res : archive.ResultObject]) : archive.Object
  (match res
    [(Ok obj) obj]
    [(Err msg)
      (test.assert-true false (str_cat.str-cat "assembly failed: " msg))
      (archive.Object "" (archive.empty-summary))]))

(define (assert-roundtrip-identical!
  [unit-in : (& mir_obj.MirObjectUnit)]
  [archive? : bool]
  [label : (& str)]) : unit
  (let
    [direct (unwrap-object (mir_obj.mir-object-unit-assemble unit-in archive?))]
    [printed-asm : String (mir_print.mir-object-unit-print-asm unit-in)]
    [assembled : archive.ResultObject
      (if unit-in.coff
        (windows_asm.assemble-windows-x64-object (& printed-asm) archive?)
        (linux_asm.assemble-linux-x64-object (& printed-asm) archive?))]
    (match assembled
      [(Err msg)
        (test.assert-true
          false
          (str_cat.str-cat
            (string.copy label)
            ": printed asm failed to assemble: "
            msg))]
      [(Ok printed)
        (let
          [diff : String
            (mir_print.mir-verify-print-diff
              unit-in.coff
              (& direct.bytes)
              (& printed.bytes))]
          (test.assert-true
            (= (string.string-length (& diff)) 0)
            (str_cat.str-cat (string.copy label) ": " diff)))])))

(define (push-op!
  [b : (&mut mir_obj.MirFnBuilder)]
  [op : i64]
  [width : i64]
  [cc : i64]
  [dst : i64]
  [src1 : i64]
  [src2 : i64]
  [scale : i64]
  [flags : i64]
  [imm : i64]) : unit
  (mir_obj.mir-fn-builder-push-instr!
    b
    op
    width
    cc
    dst
    src1
    src2
    scale
    flags
    imm))

(define (build-all-opcodes-unit [coff : bool]) : mir_obj.MirObjectUnit
  (let
    [sink (mir_obj.mir-data-sink-new coff false)]
    [b (mir_obj.mir-fn-builder-new)]
    [no-reg : i64 mir_obj.mir-no-reg]
    [rip : i64 mir_obj.mir-rip-reg]
    [s-glob (mir_obj.mir-fn-builder-intern-sym! (&mut b) "g_var")]
    [s-tbl (mir_obj.mir-fn-builder-intern-sym! (&mut b) "g_tbl")]
    [s-ext (mir_obj.mir-fn-builder-intern-sym! (&mut b) "ext_callee")]
    [s-loc (mir_obj.mir-fn-builder-intern-sym! (&mut b) ".Lmid_lbl")]
    [s-blk (mir_obj.mir-fn-builder-intern-sym! (&mut b) "named_blk_sym")]
    [s-fin (mir_obj.mir-fn-builder-intern-sym! (&mut b) "tail_callee")]
    [loc0 (mir_obj.mir-fn-builder-new-label! (&mut b))]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    ;; Pre-interned non-.L blk-label on block 2.
    (push-op!
      (&mut b)
      mir_obj.mir-op-blk-label
      0
      0
      0
      0
      0
      0
      0
      (bit-or (shl s-blk 20) 2))
    ;; mov-rr (4 & 8), mov-ri (all 4 forms incl. flags=1 imm=0).
    (push-op! (&mut b) mir_obj.mir-op-mov-rr 4 0 0 1 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-mov-rr 8 0 0 1 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 1 0)
    (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 1 0 0 0 0 42)
    (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 2 0 0 0 0 -17)
    (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 3 0 0 0 0 0x123456789abcdef)
    ;; mov-zx, mov-sx, load/store/lea.
    (push-op! (&mut b) mir_obj.mir-op-mov-zx 1 0 0 1 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-mov-zx 2 0 0 1 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-mov-sx 1 0 0 1 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-mov-sx 2 0 0 1 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-mov-sx 4 0 0 1 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-load 8 0 0 5 no-reg 0 0 -8)
    (push-op! (&mut b) mir_obj.mir-op-load 4 0 0 5 1 2 1 16)
    (push-op! (&mut b) mir_obj.mir-op-load-sym 8 0 0 0 0 0 0 s-glob)
    (push-op! (&mut b) mir_obj.mir-op-store-r 8 0 no-reg 5 0 0 0 -16)
    (push-op! (&mut b) mir_obj.mir-op-store-sym 8 0 0 0 0 0 0 s-glob)
    (push-op!
      (&mut b)
      mir_obj.mir-op-store-i
      4
      0
      no-reg
      5
      0
      0
      1
      (mir_obj.mir-pack-disp-imm -24 99))
    ;; RIP-relative mem ops (non-imm-mem with offset and imm-mem with scale*8).
    (push-op!
      (&mut b)
      mir_obj.mir-op-load
      8
      0
      0
      rip
      no-reg
      0
      0
      (bit-or (shl (+ s-glob 1) 32) 8))
    (push-op!
      (&mut b)
      mir_obj.mir-op-store-i
      8
      0
      no-reg
      rip
      0
      2
      1
      (bit-or (shl (+ s-glob 1) 32) (bit-and -5 0xffffffff)))
    (push-op!
      (&mut b)
      mir_obj.mir-op-alu-mi
      8
      mir_obj.mir-alu-add
      0
      rip
      no-reg
      1
      1
      (bit-or (shl (+ s-glob 1) 32) 7))
    ;; lea-sym width 4 & 8, lea-idx, load-sym-idx 2 & 4.
    (push-op! (&mut b) mir_obj.mir-op-lea-sym 4 0 0 0 0 0 0 s-glob)
    (push-op! (&mut b) mir_obj.mir-op-lea-sym 8 0 1 0 0 0 0 s-glob)
    (push-op! (&mut b) mir_obj.mir-op-lea-idx 8 0 0 5 1 3 0 24)
    (push-op! (&mut b) mir_obj.mir-op-load-sym-idx 4 0 0 0 1 2 0 s-tbl)
    (push-op! (&mut b) mir_obj.mir-op-load-sym-idx 2 0 0 0 1 1 0 s-tbl)
    ;; alu ops including adc and alu-rm with mir-alu-imul.
    (push-op! (&mut b) mir_obj.mir-op-alu-rr 8 mir_obj.mir-alu-adc 0 1 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-alu-ri 8 mir_obj.mir-alu-xor 0 0 0 0 0 5)
    (push-op!
      (&mut b)
      mir_obj.mir-op-alu-rm
      8
      mir_obj.mir-alu-imul
      0
      5
      no-reg
      0
      0
      -8)
    (push-op!
      (&mut b)
      mir_obj.mir-op-alu-rm-sym
      8
      mir_obj.mir-alu-add
      0
      0
      0
      0
      0
      s-glob)
    (push-op!
      (&mut b)
      mir_obj.mir-op-alu-mi
      8
      mir_obj.mir-alu-sub
      0
      5
      no-reg
      0
      1
      (mir_obj.mir-pack-disp-imm -8 3))
    (push-op!
      (&mut b)
      mir_obj.mir-op-alu-mr
      8
      mir_obj.mir-alu-or
      1
      5
      no-reg
      0
      0
      -8)
    (push-op! (&mut b) mir_obj.mir-op-imul-rr 8 0 0 1 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-imul-ri 8 0 0 1 0 0 0 9)
    (push-op! (&mut b) mir_obj.mir-op-imul-rm-sym 8 0 0 0 0 0 0 s-glob)
    ;; Shifts, unary, cmp, test, setcc, cmovcc, bt, muldiv, cxt.
    (push-op!
      (&mut b)
      mir_obj.mir-op-shift-imm
      8
      mir_obj.mir-shift-ror
      0
      0
      0
      0
      0
      3)
    (push-op!
      (&mut b)
      mir_obj.mir-op-shift-cl
      4
      mir_obj.mir-shift-sar
      0
      0
      0
      0
      0
      0)
    (push-op! (&mut b) mir_obj.mir-op-neg 8 0 0 0 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-not 8 0 0 0 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-inc 8 0 0 0 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-dec 4 0 0 0 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-cmp-rr 8 0 0 0 1 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-cmp-ri 8 0 0 0 0 0 0 10)
    (push-op! (&mut b) mir_obj.mir-op-cmp-mr 8 0 1 5 no-reg 0 0 -8)
    (push-op!
      (&mut b)
      mir_obj.mir-op-cmp-mi
      8
      0
      0
      5
      no-reg
      0
      1
      (mir_obj.mir-pack-disp-imm -8 12))
    (push-op! (&mut b) mir_obj.mir-op-test-rr 8 0 0 0 1 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-test-ri 8 0 0 0 0 0 0 7)
    (push-op!
      (&mut b)
      mir_obj.mir-op-test-mi
      4
      0
      no-reg
      5
      0
      0
      1
      (mir_obj.mir-pack-disp-imm -8 3))
    (push-op! (&mut b) mir_obj.mir-op-setcc 1 4 0 0 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-cmovcc 8 12 0 1 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-bt 8 0 0 1 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-bt 4 0 0 no-reg 0 0 0 5)
    (push-op! (&mut b) mir_obj.mir-op-muldiv 8 3 0 1 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-muldiv 4 0 0 1 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-cxt 8 0 2 0 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-cxt 4 0 2 0 0 0 0 0)
    ;; XMM, stack, indirect calls, sys, rep stosq, atomics.
    (push-op! (&mut b) mir_obj.mir-op-xorps-zero 16 0 0 0 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-load-xmm 16 0 1 5 no-reg 0 0 -32)
    (push-op! (&mut b) mir_obj.mir-op-store-xmm 16 0 no-reg 5 1 0 0 -48)
    (push-op! (&mut b) mir_obj.mir-op-push-r 8 0 0 3 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-pop-r 8 0 3 0 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-call-sym 0 0 0 0 0 0 0 s-ext)
    (push-op! (&mut b) mir_obj.mir-op-call-r 0 0 0 11 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-call-m 8 0 0 5 no-reg 0 0 -8)
    (push-op! (&mut b) mir_obj.mir-op-sys 0 0 0 0 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-sys 0 1 0 0 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-sys 0 2 0 0 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-rep-stosq 0 0 0 0 0 0 0 0)
    (for [form
      (array
        (array mir_obj.mir-rep-stos 1)
        (array mir_obj.mir-rep-stos 8)
        (array mir_obj.mir-rep-movs 1)
        (array mir_obj.mir-rep-movs 8)
        (array mir_obj.mir-rep-movs-down 1))]
      (push-op!
        (&mut b)
        mir_obj.mir-op-rep-stosq
        (array-ref form 1)
        (array-ref form 0)
        0
        0
        0
        0
        0
        0))
    (when
      coff
      (for [offset (array no-reg 1 5 12 13)]
        (push-op!
          (&mut b)
          mir_obj.mir-op-sys
          8
          mir_obj.mir-sys-load-gs
          8
          offset
          no-reg
          0
          1
          0x28)))
    (for [cc (iterator.range 0 4)]
      (push-op! (&mut b) mir_obj.mir-op-atomic 4 cc 6 7 no-reg 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-atomic 8 cc 8 9 no-reg 0 0 16))
    ;; Raw jcc 0..15 and jcc-local + label + local.
    (for [cc (iterator.range 0 16)]
      (push-op! (&mut b) mir_obj.mir-op-jcc 0 cc 0 0 0 0 0 1))
    (push-op! (&mut b) mir_obj.mir-op-jcc-local 0 10 0 0 0 0 0 loc0)
    (push-op! (&mut b) mir_obj.mir-op-label 0 0 0 0 0 0 0 s-loc)
    (push-op! (&mut b) mir_obj.mir-op-local 0 0 0 0 0 0 0 loc0)
    (push-op! (&mut b) mir_obj.mir-op-jmp 0 0 0 0 0 0 0 1)
    ;; Block 1: jmp-r + ud2.
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (push-op! (&mut b) mir_obj.mir-op-jmp-r 0 0 0 11 0 0 0 0)
    (push-op! (&mut b) mir_obj.mir-op-ud2 0 0 0 0 0 0 0 0)
    ;; Block 2 (named_blk_sym): jmp-sym to global in same section.
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (push-op! (&mut b) mir_obj.mir-op-jmp-sym 0 0 0 0 0 0 0 s-fin)
    (mir_obj.mir-fn-builder-commit! sink "all_ops_fn" false false 16 (& b))
    ;; Second function: tail_callee (same section, short distance from jmp-sym!).
    (let
      [b2 (mir_obj.mir-fn-builder-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b2))
      (push-op! (&mut b2) mir_obj.mir-op-leave 0 0 0 0 0 0 0 0)
      (push-op! (&mut b2) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (mir_obj.mir-fn-builder-commit! sink "tail_callee" false false 1 (& b2)))
    ;; Data definitions for g_var and g_tbl.
    (let
      [start (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-align! sink 8)
      (mir_obj.mir-data-sink-push-label! sink "g_var")
      (mir_obj.mir-data-sink-push-zero! sink 32)
      (mir_obj.mir-data-sink-push-label! sink "g_tbl")
      (mir_obj.mir-data-sink-push-word-const! sink 0 4)
      (mir_obj.mir-data-sink-push-word-const! sink -9223372036854775808 8)
      (mir_obj.mir-data-sink-end-unit! sink (& (mir_obj.Data)) 0 start))
    (mir_obj.mir-data-sink-finish sink (text_buf.empty))))

(test
  mir-print-all-62-opcodes-elf-and-coff-byte-parity
  (let
    [elf-unit (build-all-opcodes-unit false)]
    [coff-unit (build-all-opcodes-unit true)]
    (assert-roundtrip-identical! (& elf-unit) false "all-opcodes-elf")
    (assert-roundtrip-identical! (& coff-unit) false "all-opcodes-coff")))

;; Others enter a function that keeps its shape at a label of its body, too: as
;; global as the function's own.
(test
  mir-print-second-entry-parity
  (for [variant (iterator.range 0 3)]
    (let
      [coff? : bool (= variant 1)]
      [shared? : bool (= variant 2)]
      [sink (mir_obj.mir-data-sink-new coff? false)]
      [b (mir_obj.mir-fn-builder-new)]
      [second : i64 (mir_obj.mir-fn-builder-intern-sym! (&mut b) "second")]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-op! (&mut b) mir_obj.mir-op-label 0 0 0 0 0 0 0 second)
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (set! b.keep-shape? true)
      (mir_obj.mir-fn-builder-commit! sink "first" false false 1 (& b))
      (let
        [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [_ (set! u.shared-object shared?)]
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-true
          (string.contains (& printed) ".globl second\n")
          "a second entry is global")
        (test.assert-true
          (= (string.contains (& printed) ".hidden second\n") shared?)
          "and hidden in a shared object")
        ;; The object has none either: the round trip compares them.
        (test.assert-false
          (string.contains (& printed) ".size second,")
          "a second entry has no size")
        (assert-roundtrip-identical! (& u) false "second-entry")))))

(define (build-fold-and-entry-unit [coff : bool]) : mir_obj.MirObjectUnit
  (let
    [sink (mir_obj.mir-data-sink-new coff false)]
    [legacy
      (str_cat.str-cat
        ".text\n"
        ".globl legacy_caller\n"
        "legacy_caller:\n"
        "jmp fold_via_legacy\n"
        "leaq fold_taken(%rip), %rax\n"
        "ret\n")]
    ;; Four identical bodies: kept, fold_via_legacy (referenced by legacy jmp),
    ;; fold_taken (address taken by legacy leaq -> NOT folded),
    ;; fold_fresh (not in legacy -> .set alias + .size).
    [names : (Array String 4)
      (array "fold_kept" "fold_via_legacy" "fold_taken" "fold_fresh")]
    (for [i (iterator.range 0 4)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-op!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-add
          0
          0
          0
          0
          0
          7)
        (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
        (mir_obj.mir-fn-builder-commit!
          sink
          (& (array-ref names i))
          false
          false
          16
          (& b)))
      ;; Interleave a function with an abort row right before `fold_fresh` so
      ;; the folded `.set` runs right after an abort section switch.
      (when
        (= i 2)
        (let
          [ba (mir_obj.mir-fn-builder-new)]
          [sa
            (mir_obj.mir-fn-builder-intern-sym! (&mut ba) "__tl_abort_bounds")]
          (mir_obj.mir-fn-builder-begin-block! (&mut ba))
          (push-op! (&mut ba) mir_obj.mir-op-call-sym 0 0 0 0 0 0 0 sa)
          (mir_obj.mir-fn-builder-add-abort-row!
            (&mut ba)
            1
            (+ (shl 5 12) 1)
            ".L_tl_abort_path_l9"
            "src/fold.tl")
          (push-op! (&mut ba) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
          (mir_obj.mir-fn-builder-commit!
            sink
            "abort_before_fold"
            false
            false
            16
            (& ba)))))
    ;; Run real mir-shrink fold pass + add a local `entry` function jumped to
    ;; via `jmp-sym` (testing ELF local jmp-sym vs global/external jmp-sym).
    (let
      [b-callee (mir_obj.mir-fn-builder-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b-callee))
      (push-op! (&mut b-callee) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 0 123)
      (push-op! (&mut b-callee) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (mir_obj.mir-fn-builder-commit!
        sink
        "with_entry"
        false
        false
        16
        (& b-callee)))
    (let
      [b-jmp (mir_obj.mir-fn-builder-new)]
      [s-ent
        (mir_obj.mir-fn-builder-intern-sym! (&mut b-jmp) "\"__tl_arg_entry:1\"")]
      (mir_obj.mir-fn-builder-begin-block! (&mut b-jmp))
      (push-op! (&mut b-jmp) mir_obj.mir-op-jmp-sym 0 0 0 0 0 0 0 s-ent)
      (mir_obj.mir-fn-builder-commit!
        sink
        "jmp_local_entry"
        false
        false
        1
        (& b-jmp)))
    (mir_shrink.fold-identical-functions!
      sink.address
      (& (__tl_make-array i64 0)))
    (let
      [u
        (mir_obj.mir-data-sink-finish
          sink
          (text_buf.append (text_buf.empty) legacy))]
      (set! (array-ref u.fn-units.slots 5).entry "\"__tl_arg_entry:1\"")
      (set! (array-ref u.fn-units.slots 5).entry-move (+ (* 16 3) 7))
      u)))

(test
  mir-print-fold-address-taken-and-entry-elf-and-coff-byte-parity
  (let
    [elf-u (build-fold-and-entry-unit false)]
    [coff-u (build-fold-and-entry-unit true)]
    (assert-roundtrip-identical! (& elf-u) false "fold-entry-elf")
    (assert-roundtrip-identical! (& coff-u) false "fold-entry-coff")))

(define (build-abort-and-data-unit [coff : bool] [prune : bool]) : mir_obj.MirObjectUnit
  (let
    [sink (mir_obj.mir-data-sink-new coff prune)]
    ;; Function with two abort-flagged calls (shared path + distinct path) and
    ;; references to one Tier-1 string descriptor.
    [b (mir_obj.mir-fn-builder-new)]
    [s-abort (mir_obj.mir-fn-builder-intern-sym! (&mut b) "__tl_abort_bounds")]
    [s-live (mir_obj.mir-fn-builder-intern-sym! (&mut b) ".Lstr_desc_live")]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (push-op! (&mut b) mir_obj.mir-op-lea-sym 8 0 0 0 0 0 0 s-live)
    (push-op! (&mut b) mir_obj.mir-op-call-sym 0 0 0 0 0 0 0 s-abort)
    (mir_obj.mir-fn-builder-add-abort-row!
      (&mut b)
      1
      (+ (shl 10 12) 3)
      ".L_tl_abort_path_l0"
      "src/a.tl")
    (push-op! (&mut b) mir_obj.mir-op-call-sym 0 0 0 0 0 0 0 s-abort)
    (mir_obj.mir-fn-builder-add-abort-row!
      (&mut b)
      1
      (+ (shl 20 12) 5)
      ".L_tl_abort_path_l0"
      "src/a.tl")
    (push-op! (&mut b) mir_obj.mir-op-call-sym 0 0 0 0 0 0 0 s-abort)
    (mir_obj.mir-fn-builder-add-abort-row!
      (&mut b)
      2
      (+ (shl 30 12) 7)
      ".L_tl_abort_path_l1"
      "src/b.tl")
    (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
    (mir_obj.mir-fn-builder-commit! sink "abort_caller" false false 16 (& b))
    ;; Tier 0: root data with bytes (incl. NUL, octal followed by digit, quotes,
    ;; backslashes, high bytes), alias with +/- offset, global, type object,
    ;; common with alignments 1/2/4/8/16/32 (COFF log2).
    (let
      [raw-b (buf.byte-buf-builder-new)]
      [sample : (Array u8 14) (array 97 0 49 50 51 7 55 34 92 10 13 9 127 255)]
      (for [k (iterator.range 0 14)]
        (buf.byte-buf-builder-push (&mut raw-b) (array-ref sample k)))
      (let
        [raw-all : String (buf.byte-buf-builder-finish-string (& raw-b))]
        [off (mir_obj.mir-data-sink-append-raw-str! sink (& raw-all))]
        [st (mir_obj.mir-data-sink-begin-unit sink)]
        (mir_obj.mir-data-sink-push-align! sink 8)
        (mir_obj.mir-data-sink-push-global! sink "root_blob")
        (mir_obj.mir-data-sink-push-label! sink "root_blob")
        (mir_obj.mir-data-sink-push-bytes!
          sink
          off
          (string.string-length (& raw-all)))
        (mir_obj.mir-data-sink-push-alias! sink "root_alias_pos" "root_blob" 4)
        (mir_obj.mir-data-sink-push-alias! sink "root_alias_neg" "root_blob" -2)
        (mir_obj.mir-data-sink-push-word-const! sink 1 1)
        (mir_obj.mir-data-sink-push-word-const! sink 513 2)
        (mir_obj.mir-data-sink-push-word-symbol! sink "root_blob" 8 8)
        (mir_obj.mir-data-sink-push-word-symbol! sink "root_blob" -4 8)
        (mir_obj.mir-data-sink-push-common! sink "comm_a1" 1 1)
        (mir_obj.mir-data-sink-push-common! sink "comm_a8" 24 8)
        (mir_obj.mir-data-sink-push-common! sink "comm_a32" 64 32)
        (mir_obj.mir-data-sink-end-unit! sink (& (mir_obj.Data)) 0 st)))
    ;; Tier 1 live descriptor -> references Tier 2 live bytes.
    (let
      [st (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-align! sink 8)
      (mir_obj.mir-data-sink-push-label! sink ".Lstr_desc_live")
      (mir_obj.mir-data-sink-push-word-symbol! sink ".Lstr_bytes_live" 0 8)
      (mir_obj.mir-data-sink-push-word-const! sink 4 8)
      (mir_obj.mir-data-sink-end-unit! sink (& (mir_obj.Rodata)) 1 st))
    ;; Tier 1 dead descriptor -> references Tier 2 dead bytes.
    (let
      [st (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-align! sink 8)
      (mir_obj.mir-data-sink-push-label! sink ".Lstr_desc_dead")
      (mir_obj.mir-data-sink-push-word-symbol! sink ".Lstr_bytes_dead" 0 8)
      (mir_obj.mir-data-sink-push-word-const! sink 4 8)
      (mir_obj.mir-data-sink-end-unit! sink (& (mir_obj.Rodata)) 1 st))
    ;; Tier 2 live bytes.
    (let
      [off (mir_obj.mir-data-sink-append-raw-str! sink "live")]
      [st (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-label! sink ".Lstr_bytes_live")
      (mir_obj.mir-data-sink-push-bytes! sink off 4)
      (mir_obj.mir-data-sink-end-unit! sink (& (mir_obj.Rodata)) 2 st))
    ;; Tier 2 dead bytes.
    (let
      [off (mir_obj.mir-data-sink-append-raw-str! sink "dead")]
      [st (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-label! sink ".Lstr_bytes_dead")
      (mir_obj.mir-data-sink-push-bytes! sink off 4)
      (mir_obj.mir-data-sink-end-unit! sink (& (mir_obj.Rodata)) 2 st))
    (mir_obj.mir-data-sink-finish sink (text_buf.empty))))

(test
  mir-print-abort-rows-comm-and-3-tier-pruning-byte-parity
  (let
    [elf-pruned (build-abort-and-data-unit false true)]
    [elf-full (build-abort-and-data-unit false false)]
    [coff-full (build-abort-and-data-unit true false)]
    (assert-roundtrip-identical! (& elf-pruned) false "abort-data-elf-pruned")
    (assert-roundtrip-identical! (& elf-full) false "abort-data-elf-full")
    (assert-roundtrip-identical! (& coff-full) false "abort-data-coff-full")))

(test
  mir-print-linux-dwarf-cfi-leave-resume-and-win64-shrink-wrapped-seh-parity
  ;; Linux: framed function with push %rbp, mov %rsp,%rbp, push %rbx, push %r12,
  ;; early pop %rbp + ret (Leave), then second block (Resume) + pop %rbp + ret,
  ;; plus DWARF types/members, .loc, and function-section backtrace row.
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [ds (mir_obj.mir-data-sink-debug sink)]
    [b (mir_obj.mir-fn-builder-new)]
    (mir_dbg.mir-debug-sink-push-file! ds "src/demo.tl")
    (mir_dbg.mir-debug-sink-set-dwarf-primary-file! ds 1)
    (mir_dbg.mir-debug-sink-push-dwarf-type! ds 0x24 8 5 "i64")
    (mir_dbg.mir-debug-sink-push-dwarf-type! ds 0x13 8 0 "Boxed")
    (mir_dbg.mir-debug-sink-push-dwarf-member! ds 0 0 "val")
    (let
      [df-idx
        (mir_dbg.mir-debug-sink-push-fn!
          ds
          (&
            (mir_dbg.MirDebugFn
              0
              "demo::fn"
              "src/demo.tl"
              10
              2
              true
              0
              0
              0
              ""
              0
              0)))]
      (set! b.debug-fn df-idx)
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_obj.mir-fn-builder-note-loc!
        (&mut b)
        (bit-or (shl 1 40) (bit-or (shl 10 16) 2)))
      (push-op!
        (&mut b)
        mir_obj.mir-op-push-r
        8
        0
        0
        abi.compiler-reg-id-rbp
        0
        0
        0
        0)
      (push-op!
        (&mut b)
        mir_obj.mir-op-mov-rr
        8
        0
        abi.compiler-reg-id-rbp
        abi.compiler-reg-id-rsp
        0
        0
        0
        0)
      (push-op!
        (&mut b)
        mir_obj.mir-op-push-r
        8
        0
        0
        abi.compiler-reg-id-rbx
        0
        0
        0
        0)
      (push-op! (&mut b) mir_obj.mir-op-push-r 8 0 0 12 0 0 0 0)
      (mir_obj.mir-fn-builder-note-loc!
        (&mut b)
        (bit-or (shl 1 40) (bit-or (shl 12 16) 4)))
      (push-op! (&mut b) mir_obj.mir-op-test-rr 8 0 0 7 7 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-jcc 0 4 0 0 0 0 0 1)
      (push-op! (&mut b) mir_obj.mir-op-pop-r 8 0 12 0 0 0 0 0)
      (push-op!
        (&mut b)
        mir_obj.mir-op-pop-r
        8
        0
        abi.compiler-reg-id-rbx
        0
        0
        0
        0
        0)
      (push-op!
        (&mut b)
        mir_obj.mir-op-pop-r
        8
        0
        abi.compiler-reg-id-rbp
        0
        0
        0
        0
        0)
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      ;; Block 1: triggers Resume before first instruction.
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_obj.mir-fn-builder-note-loc!
        (&mut b)
        (bit-or (shl 1 40) (bit-or (shl 15 16) 6)))
      (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 0 1)
      (push-op! (&mut b) mir_obj.mir-op-pop-r 8 0 12 0 0 0 0 0)
      (push-op!
        (&mut b)
        mir_obj.mir-op-pop-r
        8
        0
        abi.compiler-reg-id-rbx
        0
        0
        0
        0
        0)
      (push-op!
        (&mut b)
        mir_obj.mir-op-pop-r
        8
        0
        abi.compiler-reg-id-rbp
        0
        0
        0
        0
        0)
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (mir_obj.mir-fn-builder-commit! sink "demo_fn" true false 16 (& b)))
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (assert-roundtrip-identical! (& u) false "linux-dwarf-cfi-leave-resume")))
  ;; Windows: shrink-wrapped SEH (seh-at = 1, fast-path block 0 before prologue)
  ;; + CodeView stringtable/file/func_id/loc/linetable/checksums + COMDAT
  ;; associative backtrace row.
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    [ds (mir_obj.mir-data-sink-debug sink)]
    [b (mir_obj.mir-fn-builder-new)]
    (mir_dbg.mir-debug-sink-set-cv-stringtable! ds)
    (mir_dbg.mir-debug-sink-push-file! ds "src\\demo.tl")
    (mir_dbg.mir-debug-sink-push-cv-function-id! ds 0)
    (mir_dbg.mir-debug-sink-set-cv-checksums! ds)
    (let
      [df-idx
        (mir_dbg.mir-debug-sink-push-fn!
          ds
          (&
            (mir_dbg.MirDebugFn
              0
              "demo::win"
              "src\\demo.tl"
              20
              3
              false
              0
              0
              0
              ""
              0
              0)))]
      (set! b.debug-fn df-idx)
      ;; Block 0: leaf fast-path ahead of SEH range.
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_obj.mir-fn-builder-note-loc!
        (&mut b)
        (bit-or (shl 1 40) (bit-or (shl 20 16) 3)))
      (push-op! (&mut b) mir_obj.mir-op-test-rr 8 0 0 1 1 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-jcc 0 5 0 0 0 0 0 1)
      (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      ;; Block 1: shrink-wrapped SEH prologue (`seh-at = 1`).
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-op!
        (&mut b)
        mir_obj.mir-op-push-r
        8
        0
        0
        abi.compiler-reg-id-rbx
        0
        0
        0
        0)
      (push-op!
        (&mut b)
        mir_obj.mir-op-alu-ri
        8
        mir_obj.mir-alu-sub
        abi.compiler-reg-id-rsp
        0
        0
        0
        0
        40)
      (mir_obj.mir-fn-builder-set-seh! (&mut b) 1 40 b.instrs.len)
      (mir_obj.mir-fn-builder-note-loc!
        (&mut b)
        (bit-or (shl 1 40) (bit-or (shl 24 16) 5)))
      (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 0 42)
      (push-op!
        (&mut b)
        mir_obj.mir-op-alu-ri
        8
        mir_obj.mir-alu-add
        abi.compiler-reg-id-rsp
        0
        0
        0
        0
        40)
      (push-op!
        (&mut b)
        mir_obj.mir-op-pop-r
        8
        0
        abi.compiler-reg-id-rbx
        0
        0
        0
        0
        0)
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (mir_obj.mir-fn-builder-commit! sink "demo_win" true false 16 (& b)))
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (assert-roundtrip-identical! (& u) false "win64-shrink-wrapped-seh-cv"))))

(define (build-tails-helpers-and-sections-unit [coff : bool]) : mir_obj.MirObjectUnit
  (let
    [sink (mir_obj.mir-data-sink-new coff false)]
    ;; Two cold functions sharing an identical straight-line run (outlined to a
    ;; helper) and two warm blocks sharing an identical tail (merged via
    ;; fn-tail) plus a fallthrough jmp skipped by mir-jmp-lands?.
    (for [f (iterator.range 0 2)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-op! (&mut b) mir_obj.mir-op-test-rr 8 0 0 7 7 0 0 0)
        (push-op! (&mut b) mir_obj.mir-op-jcc 0 4 0 0 0 0 0 2)
        (push-op! (&mut b) mir_obj.mir-op-jmp 0 0 0 0 0 0 0 1)
        ;; Block 1: shared tail A.
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 0 (+ f 10))
        (push-op!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-add
          0
          0
          0
          0
          0
          100)
        (push-op!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-xor
          0
          0
          0
          0
          0
          55)
        (push-op!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-add
          0
          0
          0
          0
          0
          999)
        (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
        ;; Block 2: shared tail B (identical suffix).
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 0 (+ f 20))
        (push-op!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-add
          0
          0
          0
          0
          0
          100)
        (push-op!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-xor
          0
          0
          0
          0
          0
          55)
        (push-op!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-add
          0
          0
          0
          0
          0
          999)
        (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
        (mir_obj.mir-fn-builder-commit!
          sink
          (& (str_cat.str-cat "cold_fn_" (string.int->string f)))
          false
          true
          16
          (& b))))
    (mir_shrink.merge-tails! sink.address true true)
    (mir_shrink.outline-runs! sink.address true)
    ;; Sectioned ELF data or COMDAT COFF data.
    (let
      [off (mir_obj.mir-data-sink-append-raw-str! sink "secdata")]
      [st1 (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-global! sink "sec_ro")
      (mir_obj.mir-data-sink-push-label! sink "sec_ro")
      (mir_obj.mir-data-sink-push-bytes! sink off 7)
      (mir_obj.mir-data-sink-end-unit!
        sink
        (&
          (if coff
            (mir_obj.CoffComdatRdata "sec_ro")
            (mir_obj.ElfSectionedRodata "sec_ro")))
        0
        st1)
      (let
        [st2 (mir_obj.mir-data-sink-begin-unit sink)]
        (mir_obj.mir-data-sink-push-global! sink "sec_rw")
        (mir_obj.mir-data-sink-push-label! sink "sec_rw")
        (mir_obj.mir-data-sink-push-word-const! sink 77 8)
        (mir_obj.mir-data-sink-end-unit!
          sink
          (&
            (if coff
              (mir_obj.CoffComdatData "sec_rw")
              (mir_obj.ElfSectionedData "sec_rw")))
          0
          st2))
      (let
        [st3 (mir_obj.mir-data-sink-begin-unit sink)]
        (mir_obj.mir-data-sink-push-global! sink "sec_bss")
        (mir_obj.mir-data-sink-push-label! sink "sec_bss")
        (mir_obj.mir-data-sink-push-zero! sink 16)
        (mir_obj.mir-data-sink-end-unit!
          sink
          (&
            (if coff
              (mir_obj.CoffComdatBss "sec_bss")
              (mir_obj.ElfSectionedBss "sec_bss")))
          0
          st3)))
    (mir_obj.mir-data-sink-finish sink (text_buf.empty))))

(test
  mir-print-tails-helpers-and-sectioned-comdat-data-parity
  (let
    [elf-u (build-tails-helpers-and-sections-unit false)]
    [coff-u (build-tails-helpers-and-sections-unit true)]
    (assert-roundtrip-identical! (& elf-u) false "tails-helpers-elf")
    (assert-roundtrip-identical! (& coff-u) false "tails-helpers-coff")))

(test
  mir-print-verify-diff-reports-mismatch
  (test.assert-true
    (=
      (string.string-length
        (& (mir_print.mir-verify-print-diff false "abc" "abc")))
      0)
    "identical bytes produce empty diff")
  (let
    [d1 (mir_print.mir-verify-print-diff false "abc" "axc")]
    [d2 (mir_print.mir-verify-print-diff true "abc" "abcd")]
    (test.assert-true
      (string.contains (& d1) "first-diff=1")
      "byte mismatch reports offset")
    (test.assert-true
      (string.contains (& d2) "object length differs")
      "length mismatch reports lengths")))

(test
  mir-print-c-entry-local-and-neg2-backtrace-parity
  ;; Windows COFF: `__tl$c_entry` stays local (COFF STATIC, no `.globl`) and
  ;; `function-id == -2` still emits its `.rdata$TLBTM` backtrace row under
  ;; `--debug` without emitting a `.cv_linetable` entry.
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    [ds (mir_obj.mir-data-sink-debug sink)]
    (mir_dbg.mir-debug-sink-set-cv-stringtable! ds)
    (mir_dbg.mir-debug-sink-push-file! ds "src\\c_entry.tl")
    (mir_dbg.mir-debug-sink-push-cv-function-id! ds 0)
    (mir_dbg.mir-debug-sink-set-cv-checksums! ds)
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [df-idx
        (mir_dbg.mir-debug-sink-push-fn!
          ds
          (& (mir_dbg.MirDebugFn -2 "" "" 0 0 false 0 0 0 "" 0 0)))]
      (set! b.debug-fn df-idx)
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-op!
        (&mut b)
        mir_obj.mir-op-push-r
        8
        0
        0
        abi.compiler-reg-id-rsi
        0
        0
        0
        0)
      (push-op!
        (&mut b)
        mir_obj.mir-op-push-r
        8
        0
        0
        abi.compiler-reg-id-rdi
        0
        0
        0
        0)
      (push-op!
        (&mut b)
        mir_obj.mir-op-alu-ri
        8
        mir_obj.mir-alu-sub
        abi.compiler-reg-id-rsp
        0
        0
        0
        0
        8)
      (mir_obj.mir-fn-builder-set-seh! (&mut b) 2 8 b.instrs.len)
      (push-op! (&mut b) mir_obj.mir-op-call-r 8 0 11 0 0 0 0 0)
      (push-op!
        (&mut b)
        mir_obj.mir-op-alu-ri
        8
        mir_obj.mir-alu-add
        abi.compiler-reg-id-rsp
        0
        0
        0
        0
        8)
      (push-op!
        (&mut b)
        mir_obj.mir-op-pop-r
        8
        0
        abi.compiler-reg-id-rdi
        0
        0
        0
        0
        0)
      (push-op!
        (&mut b)
        mir_obj.mir-op-pop-r
        8
        0
        abi.compiler-reg-id-rsi
        0
        0
        0
        0
        0)
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (set! b.local? true)
      (mir_obj.mir-fn-builder-commit! sink "__tl$c_entry" false false 1 (& b)))
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [df-idx
        (mir_dbg.mir-debug-sink-push-fn!
          ds
          (& (mir_dbg.MirDebugFn -2 "" "" 0 0 false 0 0 0 "" 0 0)))]
      [s-entry (mir_obj.mir-fn-builder-intern-sym! (&mut b) "__tl$c_entry")]
      (set! b.debug-fn df-idx)
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-op! (&mut b) mir_obj.mir-op-jmp-sym 0 0 0 0 0 0 0 s-entry)
      (mir_obj.mir-fn-builder-commit!
        sink
        "c_export_wrapper"
        false
        false
        1
        (& b)))
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      [printed (mir_print.mir-object-unit-print-asm (& u))]
      (test.assert-true
        (not (string.contains (& printed) ".globl __tl$c_entry"))
        "COFF __tl$c_entry must remain local (no .globl)")
      (test.assert-true
        (string.contains (& printed) ".globl c_export_wrapper")
        "COFF c_export_wrapper remains global")
      (test.assert-true
        (string.contains (& printed) ".rdata$TLBTM")
        "COFF function-id == -2 emits backtrace map row")
      (test.assert-true
        (not (string.contains (& printed) ".cv_linetable"))
        "COFF function-id == -2 does not emit CodeView linetable")
      (assert-roundtrip-identical! (& u) false "coff-c-entry-local-neg2-bt")))
  ;; Linux ELF: `__tl$c_entry` is classified as local in
  ;; `compute-elf-local-defined` (so `jmp-sym` avoids `@PLT`, while `.type` and
  ;; `.size` still match `mir_obj`) and `function-id == -2` emits its
  ;; `tl_backtrace_map_data` row.
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [ds (mir_obj.mir-data-sink-debug sink)]
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [df-idx
        (mir_dbg.mir-debug-sink-push-fn!
          ds
          (& (mir_dbg.MirDebugFn -2 "" "" 0 0 false 0 0 0 "" 0 0)))]
      (set! b.debug-fn df-idx)
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (set! b.local? true)
      (mir_obj.mir-fn-builder-commit! sink "__tl$c_entry" false false 1 (& b)))
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [s-entry (mir_obj.mir-fn-builder-intern-sym! (&mut b) "__tl$c_entry")]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-op! (&mut b) mir_obj.mir-op-jmp-sym 0 0 0 0 0 0 0 s-entry)
      (mir_obj.mir-fn-builder-commit!
        sink
        "elf_c_entry_caller"
        false
        false
        1
        (& b)))
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      [printed (mir_print.mir-object-unit-print-asm (& u))]
      (test.assert-true
        (not (string.contains (& printed) ".globl __tl$c_entry"))
        "ELF __tl$c_entry must remain local (no .globl)")
      (test.assert-true
        (string.contains (& printed) "    .type __tl$c_entry,@function\n")
        "ELF __tl$c_entry keeps @function type")
      (test.assert-true
        (string.contains (& printed) "    jmp __tl$c_entry\n")
        "ELF jmp-sym to local __tl$c_entry prints plain jmp")
      (test.assert-true
        (not (string.contains (& printed) "__tl$c_entry@PLT"))
        "ELF jmp-sym to local __tl$c_entry avoids @PLT")
      (test.assert-true
        (string.contains (& printed) "tl_backtrace_map_data")
        "ELF function-id == -2 emits backtrace map row")
      (assert-roundtrip-identical! (& u) false "elf-c-entry-local-neg2-bt"))))

(test
  mir-print-s2b-formatting-arg-entry-icf-ir-labels-and-win64-unwind
  ;; 1. ELF: `.type ,@function` (no space), arg-entry stub order (`.globl`/`.type`
  ;;    preceding `"__tl_arg_entry:N":` and `.size` immediately before target),
  ;;    ICF adjacent labels (no `.set`), IR block-label emission (`.LfN_entry:`,
  ;;    `.LfN_while_body.1:`, `.LfN__i1.bounds_ok.2.cold:`), inline `.tl_abort_row`,
  ;;    `cmov<cc>`, `0(%rsp)`, `0(%rdi)` for `movups`, `31( %rbp)` for `leaq`,
  ;;    `.section .rodata`, and plain `jmp sym` (no `@PLT`/`.byte 0xe9`).
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [lbl-entry (ir_types.compiler-ir-label "entry")]
    [lbl-body (ir_types.compiler-ir-label "while_body.1")]
    [lbl-bounds (ir_types.compiler-ir-label "_i1.bounds_ok.2")]
    ;; Data unit in .rodata to verify `.section .rodata`.
    (let
      [ro-st (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-label! sink "ro_item")
      (mir_obj.mir-data-sink-push-word-const! sink 7 8)
      (mir_obj.mir-data-sink-end-unit! sink (& (mir_obj.Rodata)) 0 ro-st))
    ;; Function 0: target with IR block labels, abort row, cmov, zero-disp, leaq ( %rbp), jmp-sym.
    (let
      [b (mir_obj.mir-fn-builder-new)]
      [s-abort
        (mir_obj.mir-fn-builder-intern-sym!
          (&mut b)
          ".L_tl_abort_tl_oob_abort_at")]
      [s-tail (mir_obj.mir-fn-builder-intern-sym! (&mut b) "ext_tail")]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_obj.mir-fn-builder-set-block-label!
        (&mut b)
        0
        (mir_obj.mir-encode-block-label lbl-entry false))
      ;; movq %rax, 0(%rsp)
      (push-op!
        (&mut b)
        mir_obj.mir-op-store-r
        8
        0
        mir_obj.mir-no-reg
        4
        0
        0
        0
        0)
      ;; movups %xmm0, 0(%rdi)
      (push-op!
        (&mut b)
        mir_obj.mir-op-store-xmm
        16
        0
        mir_obj.mir-no-reg
        7
        0
        0
        0
        0)
      ;; leaq 31( %rbp), %rax
      (push-op!
        (&mut b)
        mir_obj.mir-op-lea-idx
        8
        0
        0
        5
        mir_obj.mir-no-reg
        0
        0
        31)
      ;; cmovl %rsi, %rax
      (push-op! (&mut b) mir_obj.mir-op-cmovcc 8 12 0 6 0 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-jcc 0 3 0 0 0 0 0 2)
      ;; Block 1: while_body.1
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_obj.mir-fn-builder-set-block-label!
        (&mut b)
        1
        (mir_obj.mir-encode-block-label lbl-body false))
      (push-op! (&mut b) mir_obj.mir-op-jmp-sym 0 0 0 0 0 0 0 s-tail)
      ;; Block 2: _i1.bounds_ok.2.cold (abort stub)
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_obj.mir-fn-builder-set-block-label!
        (&mut b)
        2
        (mir_obj.mir-encode-block-label lbl-bounds true))
      (push-op! (&mut b) mir_obj.mir-op-call-sym 0 0 0 0 0 0 0 s-abort)
      (mir_obj.mir-fn-builder-add-abort-row!
        (&mut b)
        1
        4097
        ".L_tl_abort_path_demo"
        "src/demo.tl")
      (mir_obj.mir-fn-builder-commit! sink "fn_main_shape" false false 1 (& b)))
    ;; Functions 1 & 2: identical twins that fold via ICF into adjacent labels.
    (for [nm (array "twin_a" "twin_b")]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 0 11)
        (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
        (mir_obj.mir-fn-builder-commit! sink (& nm) false false 1 (& b))))
    ;; Function 3: callee with arg-entry stub.
    (let
      [b (mir_obj.mir-fn-builder-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-op! (&mut b) mir_obj.mir-op-mov-rr 8 0 0 7 0 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (mir_obj.mir-fn-builder-commit! sink "arg_callee" false false 1 (& b)))
    (mir_shrink.fold-identical-functions!
      sink.address
      (& (__tl_make-array i64 0)))
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (set! (array-ref u.fn-units.slots 3).entry "\"__tl_arg_entry:7\"")
      (set! (array-ref u.fn-units.slots 3).entry-move (+ (* 15 16) 7))
      (let
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-true
          (string.contains (& printed) ".section .rodata\n")
          "ELF rodata uses .section .rodata")
        (test.assert-true
          (string.contains (& printed) "    movq %rax, 0(%rsp)\n")
          "stack zero-disp prints 0(%rsp)")
        (test.assert-true
          (string.contains (& printed) "    movups %xmm0, 0(%rdi)\n")
          "movups store zero-disp prints 0(%rdi)")
        (test.assert-true
          (string.contains (& printed) "    leaq 31( %rbp), %rax\n")
          "leaq disp(%rbp) uses legacy space before %rbp")
        (test.assert-true
          (string.contains (& printed) "    cmovl %rsi, %rax\n")
          "cmov omits q suffix")
        (test.assert-true
          (string.contains (& printed) "    jmp ext_tail\n")
          "jmp-sym prints plain jmp without @PLT")
        (test.assert-true
          (not (string.contains (& printed) "@PLT"))
          "no @PLT suffix emitted")
        (test.assert-true
          (string.contains (& printed) ".Lf0_entry:\n")
          "IR entry block label emitted")
        (test.assert-true
          (string.contains (& printed) ".Lf0_while_body.1:\n")
          "IR while_body block label emitted")
        (test.assert-true
          (string.contains (& printed) "    jae .Lf0__i1.bounds_ok.2.cold\n")
          "branch targets IR .cold abort stub label")
        (test.assert-true
          (string.contains (& printed) ".Lf0__i1.bounds_ok.2.cold:\n")
          "IR .cold abort stub label defined")
        (test.assert-true
          (string.contains
            (& printed)
            ".L_tl_abort_site_1_bounds:\n    .tl_abort_row fn_main_shape, .L_tl_abort_site_1_bounds, .L_tl_abort_path_demo, \"src/demo.tl\", 4097, tl_oob_abort_at\n")
          "inline .tl_abort_row and .L_tl_abort_site_1_bounds emitted")
        (test.assert-true
          (string.contains
            (& printed)
            ".globl twin_a\n    .type twin_a,@function\n.globl twin_b\n    .type twin_b,@function\ntwin_a:\ntwin_b:\n")
          "ICF folded twin emitted as adjacent label without .set")
        (test.assert-true
          (not (string.contains (& printed) ".set twin_b"))
          "ICF does not emit .set alias")
        (test.assert-true
          (string.contains
            (& printed)
            ".globl arg_callee\n    .type arg_callee,@function\n    .local \"__tl_arg_entry:7\"\n    .type \"__tl_arg_entry:7\",@function\n\"__tl_arg_entry:7\":\n    movq %r15, %rdi\n    .size \"__tl_arg_entry:7\", . - \"__tl_arg_entry:7\"\narg_callee:\n")
          "ELF arg-entry stub sits after .globl/.type and directly before target label")
        (assert-roundtrip-identical!
          (& u)
          false
          "elf-s2b-format-icf-arg-ir-labels"))))
  ;; 2. Win64 COFF: lowered .xdata/.pdata (.rva ... __tl_xdata_<hex> for COMDAT
  ;;    with dedup & reuse of legacy __tl_xdata_<hex>, and .L_tl_xdata_<N> for
  ;;    non-COMDAT without colliding with legacy .L_tl_seh_end_0 / .L_tl_xdata_0),
  ;;    plus 4-line COFF arg-entry stub order.
  (let
    [legacy-comdat
      (str_cat.str-cat
        ".section .text,\"xr\",one_only,leg_fn\n.globl leg_fn\nleg_fn:\n    subq $40, %rsp\n    addq $40, %rsp\n    ret\n.L_tl_seh_end_0:\n"
        "    .pushsection .xdata,\"dr\",discard,__tl_xdata_0104010004420000\n    .globl __tl_xdata_0104010004420000\n    .p2align 2\n__tl_xdata_0104010004420000:\n    .byte 1, 4, 1, 0\n    .byte 4, 66\n    .byte 0, 0\n    .popsection\n"
        "    .pushsection .pdata,\"dr\",associative,leg_fn\n    .rva leg_fn, .L_tl_seh_end_0, __tl_xdata_0104010004420000\n    .popsection\n")]
    [sink (mir_obj.mir-data-sink-new true false)]
    ;; Function 0 (COMDAT): reuses legacy __tl_xdata_0104010004420000 without redefining it.
    (let
      [b (mir_obj.mir-fn-builder-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-op!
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
      (mir_obj.mir-fn-builder-set-seh! (&mut b) 0 40 b.instrs.len)
      (push-op!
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
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (mir_obj.mir-fn-builder-commit! sink "mir_reuse" true false 1 (& b)))
    ;; Functions 1 & 2 (COMDAT): fresh push %rbx + subq $40 -> deduplicated __tl_xdata_<hex>.
    (for [nm (array "mir_new_a" "mir_new_b")]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-op! (&mut b) mir_obj.mir-op-push-r 8 0 0 3 0 0 0 0)
        (push-op!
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
        (mir_obj.mir-fn-builder-set-seh! (&mut b) 1 40 b.instrs.len)
        (push-op!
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
        (push-op! (&mut b) mir_obj.mir-op-pop-r 8 0 3 0 0 0 0 0)
        (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
        (mir_obj.mir-fn-builder-commit! sink (& nm) true false 1 (& b))))
    (let
      [u
        (mir_obj.mir-data-sink-finish
          sink
          (text_buf.append (text_buf.empty) legacy-comdat))]
      [printed (mir_print.mir-object-unit-print-asm (& u))]
      (test.assert-true
        (not (string.contains (& printed) ".seh_"))
        "Win64 lowered unwind emits no .seh_ directives")
      (test.assert-true
        (string.contains
          (& printed)
          "    .rva mir_reuse, .L_tl_seh_end_1, __tl_xdata_0104010004420000\n")
        "Win64 COMDAT reuses legacy __tl_xdata_ record and advances .L_tl_seh_end_ id")
      (test.assert-true
        (string.contains (& printed) "    # UWOP_PUSH_NONVOL %rbx\n")
        "Win64 .xdata emits UWOP_PUSH_NONVOL comment")
      (test.assert-true
        (string.contains (& printed) "    # UWOP_ALLOC_SMALL 40\n")
        "Win64 .xdata emits UWOP_ALLOC_SMALL comment")
      (test.assert-true
        (string.contains
          (& printed)
          "    .rva mir_new_a, .L_tl_seh_end_2, __tl_xdata_0105020005420130\n")
        "Win64 COMDAT emits __tl_xdata_<hex> for mir_new_a")
      (test.assert-true
        (string.contains
          (& printed)
          "    .rva mir_new_b, .L_tl_seh_end_3, __tl_xdata_0105020005420130\n")
        "Win64 COMDAT deduplicates __tl_xdata_<hex> for mir_new_b")
      (assert-roundtrip-identical! (& u) false "coff-s2b-lowered-comdat-unwind")))
  ;; 3. Win64 COFF closed executable (non-COMDAT): `.L_tl_xdata_N` + 4-line arg-entry.
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    (let
      [b (mir_obj.mir-fn-builder-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-op! (&mut b) mir_obj.mir-op-push-r 8 0 0 3 0 0 0 0)
      (push-op!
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
      (mir_obj.mir-fn-builder-set-seh! (&mut b) 1 40 b.instrs.len)
      (push-op!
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
      (push-op! (&mut b) mir_obj.mir-op-pop-r 8 0 3 0 0 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (mir_obj.mir-fn-builder-commit! sink "closed_rec" false false 1 (& b)))
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (set! (array-ref u.fn-units.slots 0).entry "\"__tl_arg_entry:3\"")
      (set! (array-ref u.fn-units.slots 0).entry-move (+ (* 12 16) 1))
      (let
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-true
          (string.contains
            (& printed)
            ".globl closed_rec\n\"__tl_arg_entry:3\":\n    movq %r12, %rcx\nclosed_rec:\n    pushq %rbx\n")
          "Win64 closed arg-entry has 4-line header and pushq directly after label")
        (test.assert-true
          (string.contains
            (& printed)
            "    .rva closed_rec, .L_tl_seh_end_0, .L_tl_xdata_0\n")
          "Win64 non-COMDAT uses .L_tl_xdata_0")
        (assert-roundtrip-identical!
          (& u)
          false
          "coff-s2b-closed-arg-entry-unwind"))))
  ;; 4. Win64 COFF anchored %rbp prologue: emits UWOP_SET_FPREG + frame-byte 117.
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    (let
      [b (mir_obj.mir-fn-builder-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-op! (&mut b) mir_obj.mir-op-push-r 8 0 0 5 0 0 0 0)
      (push-op!
        (&mut b)
        mir_obj.mir-op-alu-ri
        8
        mir_obj.mir-alu-sub
        4
        0
        0
        0
        0
        160)
      (push-op!
        (&mut b)
        mir_obj.mir-op-lea-idx
        8
        0
        5
        4
        mir_obj.mir-no-reg
        0
        0
        112)
      (mir_obj.mir-fn-builder-set-seh! (&mut b) 1 160 b.instrs.len)
      (push-op!
        (&mut b)
        mir_obj.mir-op-alu-ri
        8
        mir_obj.mir-alu-add
        4
        0
        0
        0
        0
        160)
      (push-op! (&mut b) mir_obj.mir-op-pop-r 8 0 5 0 0 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (mir_obj.mir-fn-builder-commit! sink "anchored_fn" true true 1 (& b)))
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      [printed (mir_print.mir-object-unit-print-asm (& u))]
      (test.assert-true
        (string.contains (& printed) "    .byte 1, 13, 4, 117\n")
        "Win64 anchored .xdata header encodes FrameRegister=RBP FrameOffset=7 (117)")
      (test.assert-true
        (string.contains
          (& printed)
          "    .byte 13, 3    # UWOP_SET_FPREG %rbp, 112\n")
        "Win64 anchored .xdata emits UWOP_SET_FPREG %rbp, 112")
      (assert-roundtrip-identical! (& u) false "coff-s2b-anchored-set-fpreg"))))

(define (build-framed-os-shrink-unit [coff : bool]) : mir_obj.MirObjectUnit
  (let
    [sink (mir_obj.mir-data-sink-new coff false)]
    (for [f (iterator.range 0 2)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        ;; Block 0: prologue (`push %rbx; sub $48, %rsp`) + branch.
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-op! (&mut b) mir_obj.mir-op-push-r 8 0 0 3 0 0 0 0)
        (push-op!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-sub
          4
          0
          0
          0
          0
          48)
        (when coff (mir_obj.mir-fn-builder-set-seh! (&mut b) 1 48 b.instrs.len))
        (push-op! (&mut b) mir_obj.mir-op-cmp-ri 8 0 0 7 0 0 0 0)
        (push-op! (&mut b) mir_obj.mir-op-jcc 0 4 0 0 0 0 0 2)
        ;; Block 1: shared zero-fill + packed store-i run, then epilogue + ret.
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-op! (&mut b) mir_obj.mir-op-xorps-zero 16 0 4 0 0 0 0 0)
        (push-op! (&mut b) mir_obj.mir-op-store-xmm 16 0 255 4 4 0 0 0)
        (push-op! (&mut b) mir_obj.mir-op-store-xmm 16 0 255 4 4 0 0 16)
        (push-op! (&mut b) mir_obj.mir-op-store-i 8 0 255 4 0 0 0 99)
        (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 0 (+ 10 f))
        (push-op!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-add
          4
          0
          0
          0
          0
          48)
        (push-op! (&mut b) mir_obj.mir-op-pop-r 8 0 3 0 0 0 0 0)
        (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
        ;; Block 2: intra-function warm tail matching Block 1's epilogue + ret.
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 0 (+ 20 f))
        (push-op!
          (&mut b)
          mir_obj.mir-op-alu-ri
          8
          mir_obj.mir-alu-add
          4
          0
          0
          0
          0
          48)
        (push-op! (&mut b) mir_obj.mir-op-pop-r 8 0 3 0 0 0 0 0)
        (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
        (mir_obj.mir-fn-builder-commit!
          sink
          (& (str_cat.str-cat "framed_os_" (string.int->string f)))
          false
          false
          16
          (& b))))
    (mir_shrink.merge-tails! sink.address true true)
    (mir_shrink.outline-runs! sink.address true)
    (mir_obj.mir-data-sink-finish sink (text_buf.empty))))

(test
  mir-print-framed-multiblock-and-coff-helper-tail-parity
  (for [coff (array false true)]
    (let
      [u (build-framed-os-shrink-unit coff)]
      [printed (mir_print.mir-object-unit-print-asm (& u))]
      (test.assert-i64-eq u.fn-units.len 3 "two framed functions + one helper")
      (test.assert-true (> u.fn-tail.len 0) "warm tails shared in ELF and COFF")
      (test.assert-true
        (string.contains (& printed) "call .Lmir_helper_0")
        "printed asm calls private helper")
      (assert-roundtrip-identical!
        (& u)
        false
        (if coff
          "framed-os-shrink-coff"
          "framed-os-shrink-elf")))))

(test
  mir-print-located-abort-thunk-parity-elf-and-coff
  (for [coff (array false true)]
    (let
      [sink (mir_obj.mir-data-sink-new coff false)]
      (for [f (iterator.range 0 2)]
        (let
          [b (mir_obj.mir-fn-builder-new)]
          [abort-sym
            (mir_obj.mir-fn-builder-intern-sym!
              (&mut b)
              ".L_tl_abort_tl_oob_abort_at")]
          (mir_obj.mir-fn-builder-begin-block! (&mut b))
          (push-op! (&mut b) mir_obj.mir-op-push-r 8 0 0 3 0 0 0 0)
          (push-op!
            (&mut b)
            mir_obj.mir-op-alu-ri
            8
            mir_obj.mir-alu-sub
            4
            0
            0
            0
            0
            32)
          (when
            coff
            (mir_obj.mir-fn-builder-set-seh! (&mut b) 1 32 b.instrs.len))
          (push-op! (&mut b) mir_obj.mir-op-cmp-ri 8 0 0 7 0 0 0 0)
          (push-op! (&mut b) mir_obj.mir-op-jcc 0 4 0 0 0 0 0 2)
          (mir_obj.mir-fn-builder-begin-block! (&mut b))
          (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 0 f)
          (push-op!
            (&mut b)
            mir_obj.mir-op-alu-ri
            8
            mir_obj.mir-alu-add
            4
            0
            0
            0
            0
            32)
          (push-op! (&mut b) mir_obj.mir-op-pop-r 8 0 3 0 0 0 0 0)
          (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
          (mir_obj.mir-fn-builder-begin-block! (&mut b))
          (push-op! (&mut b) mir_obj.mir-op-load 8 0 6 4 255 0 0 16)
          (push-op! (&mut b) mir_obj.mir-op-load 8 0 2 4 255 0 0 24)
          (push-op! (&mut b) mir_obj.mir-op-call-sym 0 0 0 0 0 0 1 abort-sym)
          (mir_obj.mir-fn-builder-add-abort-row!
            (&mut b)
            1
            (+ 4096 f)
            ".L_tl_abort_path_t"
            "t.tl")
          (when coff (push-op! (&mut b) mir_obj.mir-op-ud2 0 0 0 0 0 0 0 0))
          (mir_obj.mir-fn-builder-commit!
            sink
            (& (str_cat.str-cat "ab_print_" (string.int->string f)))
            false
            false
            16
            (& b))))
      (mir_shrink.merge-tails! sink.address true true)
      (mir_shrink.outline-runs! sink.address true)
      (let
        [legacy
          (text_buf.append
            (text_buf.empty)
            ".text\n.L_tl_abort_tl_oob_abort_at:\n    ret\n")]
        [u (mir_obj.mir-data-sink-finish sink legacy)]
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-i64-eq u.fn-units.len 3 "two callers + one abort thunk")
        (test.assert-true
          (string.contains (& printed) "call tl_mir_athunk_0")
          "printed asm calls shared abort thunk")
        (assert-roundtrip-identical!
          (& u)
          false
          (if coff
            "abort-thunk-coff"
            "abort-thunk-elf"))))))

(test
  mir-print-empty-base-sib-and-comdat-abort-thunk-parity
  (for [c (iterator.range 0 2)]
    (let
      [coff? : bool (= c 1)]
      [sink (mir_obj.mir-data-sink-new coff? false)]
      [b (mir_obj.mir-fn-builder-new)]
      [no-reg : i64 mir_obj.mir-no-reg]
      [thunk-name : String
        (if coff?
          "tl_abort_thunk.o.I2_rdx"
          "tl_abort_thunk.o.I2_rsi")]
      [arg1-reg : i64
        (if coff?
          2
          6)]
      [s-thunk (mir_obj.mir-fn-builder-intern-sym! (&mut b) (& thunk-name))]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      ;; Empty-base SIB with zero, positive, and negative disp + low/high regs.
      (push-op! (&mut b) mir_obj.mir-op-lea-idx 8 0 0 no-reg 7 2 0 3)
      (push-op! (&mut b) mir_obj.mir-op-lea-idx 8 0 11 no-reg 12 3 0 0)
      (push-op! (&mut b) mir_obj.mir-op-lea-idx 8 0 9 no-reg 8 1 0 -16)
      (push-op! (&mut b) mir_obj.mir-op-call-sym 0 0 0 0 0 0 0 s-thunk)
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (mir_obj.mir-fn-builder-commit!
        sink
        "sib_and_thunk_fn"
        false
        false
        16
        (& b))
      (mir_obj.mir-data-sink-ensure-oob-const-thunk!
        sink
        (& thunk-name)
        arg1-reg
        2)
      (let
        [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-true
          (string.contains (& printed) "3(,%rdi,4)")
          "empty-base SIB prints disp(,%idx,scale)")
        (test.assert-true
          (string.contains (& printed) "(,%r12,8)")
          "zero-disp empty-base SIB prints (,%idx,scale)")
        (test.assert-true
          (string.contains (& printed) "-16(,%r8,2)")
          "negative-disp empty-base SIB prints -disp(,%idx,scale)")
        (test.assert-true
          (string.contains (& printed) (& thunk-name))
          "COMDAT abort thunk symbol is printed")
        (assert-roundtrip-identical!
          (& u)
          false
          (if coff?
            "empty-base-sib-comdat-coff"
            "empty-base-sib-comdat-elf"))))))

(test
  mir-print-static-bytes-emit-byte-directives-and-strings-emit-ascii
  (for [c (iterator.range 0 2)]
    (let
      [coff? : bool (= c 1)]
      [sink (mir_obj.mir-data-sink-new coff? false)]
      [raw-b (buf.byte-buf-builder-with-capacity 20)]
      [b (mir_obj.mir-fn-builder-new)]
      (let
        [word : (Array u8 18)
          (array 0 0 0 0 0 160 246 63 61 136 175 74 237 113 245 63 7 8)]
        (for [k (iterator.range 0 18)]
          (buf.byte-buf-builder-push (&mut raw-b) (array-ref word k))))
      (let
        [raw-str : String (buf.byte-buf-builder-finish-string (& raw-b))]
        [off-data (mir_obj.mir-data-sink-append-raw-str! sink (& raw-str))]
        [st-data (mir_obj.mir-data-sink-begin-unit sink)]
        (mir_obj.mir-data-sink-push-global! sink "tbl_data")
        (mir_obj.mir-data-sink-push-label! sink "tbl_data")
        (mir_obj.mir-data-sink-push-bytes! sink off-data 18)
        (mir_obj.mir-data-sink-end-unit! sink (& (mir_obj.Data)) 0 st-data))
      (let
        [off-str (mir_obj.mir-data-sink-append-raw-str! sink "hello")]
        [st-str (mir_obj.mir-data-sink-begin-unit sink)]
        (mir_obj.mir-data-sink-push-label! sink ".L_str_hello")
        (mir_obj.mir-data-sink-push-bytes! sink off-str 5)
        (mir_obj.mir-data-sink-end-unit! sink (& (mir_obj.Rodata)) 2 st-str))
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (let
        [s-str (mir_obj.mir-fn-builder-intern-sym! (&mut b) ".L_str_hello")]
        (push-op! (&mut b) mir_obj.mir-op-lea-sym 8 0 0 0 0 0 0 s-str)
        (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0))
      (mir_obj.mir-fn-builder-commit! sink "use_str" false false 16 (& b))
      (let
        [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-true
          (string.contains
            (& printed)
            "    .byte 0,0,0,0,0,160,246,63,61,136,175,74,237,113,245,63\n    .byte 7,8\n")
          "tier-0 binary bytes print as 16-per-line decimal .byte directives")
        (test.assert-true
          (string.contains (& printed) "    .ascii \"hello\"\n")
          "tier-2 string bytes print as .ascii directives")
        (assert-roundtrip-identical!
          (& u)
          false
          (if coff?
            "static-byte-directives-coff"
            "static-byte-directives-elf"))))))

(test
  mir-print-compact-symbol-map-comments-and-folded-twins
  (for [c (iterator.range 0 2)]
    (let
      [coff? : bool (= c 1)]
      [sink (mir_obj.mir-data-sink-new coff? false)]
      [b1 (mir_obj.mir-fn-builder-new)]
      [b2 (mir_obj.mir-fn-builder-new)]
      [exports : (__tl_dyn-array i64) (__tl_make-array i64 0)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b1))
      (push-op! (&mut b1) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 0 7)
      (push-op! (&mut b1) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (set! b1.readable-symbol "_tl___tl_specialized_alloc_type_i64_none")
      (mir_obj.mir-fn-builder-commit! sink "_tl_f0" true false 1 (& b1))
      (mir_obj.mir-fn-builder-begin-block! (&mut b2))
      (push-op! (&mut b2) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 0 7)
      (push-op! (&mut b2) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (set! b2.readable-symbol "_tl___tl_specialized_alloc_type_u64_none")
      (mir_obj.mir-fn-builder-commit! sink "_tl_f1" true false 1 (& b2))
      (mir_shrink.fold-identical-functions! sink.address (& exports))
      (let
        [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-true
          (string.contains
            (& printed)
            "#t _tl_f0 _tl___tl_specialized_alloc_type_i64_none\n.globl _tl_f0\n")
          "primary compacted MIR function prints #t symbol-map comment")
        (test.assert-true
          (string.contains
            (& printed)
            "#t _tl_f1 _tl___tl_specialized_alloc_type_u64_none\n.globl _tl_f1\n")
          "folded twin compacted MIR function prints #t symbol-map comment")
        (assert-roundtrip-identical!
          (& u)
          false
          (if coff?
            "compact-symbol-map-coff"
            "compact-symbol-map-elf"))))))

(test
  mir-print-cold-text-section-and-backtrace-parity
  ;; Verify byte-identical assembly parity between direct MIR object emission
  ;; and printed assembly for `.text.cold`, abort rows, outliner helpers, and
  ;; `tl_backtrace_map_data` SHF_LINK_ORDER across ELF cold-text on/off & COFF.
  (for [mode (iterator.range 0 3)]
    (let
      [coff? : bool (= mode 2)]
      [cold-text? : bool (!= mode 1)]
      [sink (mir_obj.mir-data-sink-new coff? false)]
      [ds (mir_obj.mir-data-sink-debug sink)]
      [bw (mir_obj.mir-fn-builder-new)]
      [bf (mir_obj.mir-fn-builder-new)]
      (mir_dbg.mir-debug-sink-push-file! ds "src/cold_demo.tl")
      (let
        [dw
          (mir_dbg.mir-debug-sink-push-fn!
            ds
            (&
              (mir_dbg.MirDebugFn
                0
                "demo::warm"
                "src/cold_demo.tl"
                5
                1
                false
                0
                0
                0
                ""
                0
                0)))]
        [dc
          (mir_dbg.mir-debug-sink-push-fn!
            ds
            (&
              (mir_dbg.MirDebugFn
                1
                "demo::cold"
                "src/cold_demo.tl"
                20
                1
                false
                0
                0
                0
                ""
                0
                0)))]
        (set! bw.debug-fn dw)
        (mir_obj.mir-fn-builder-begin-block! (&mut bw))
        (push-op! (&mut bw) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 0 42)
        (push-op! (&mut bw) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
        (mir_obj.mir-fn-builder-commit! sink "warm_bt_fn" false false 16 (& bw))
        ;; Two cold functions sharing an outlinable run so -O2 outlining creates
        ;; a Pass 2 anonymous helper as well, plus an inline abort row on ci=0.
        (for [ci (iterator.range 0 2)]
          (let
            [b (mir_obj.mir-fn-builder-new)]
            (when (= ci 0) (set! b.debug-fn dc))
            (mir_obj.mir-fn-builder-begin-block! (&mut b))
            (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 0 11)
            (push-op! (&mut b) mir_obj.mir-op-alu-ri 8 0 0 0 0 0 0 3)
            (push-op! (&mut b) mir_obj.mir-op-alu-ri 8 0 0 0 0 0 0 5)
            (push-op! (&mut b) mir_obj.mir-op-alu-ri 8 0 0 0 0 0 0 7)
            (if (= ci 0)
              (let
                [ab
                  (mir_obj.mir-fn-builder-intern-sym!
                    (&mut b)
                    "tl_oob_abort_at")]
                (push-op! (&mut b) mir_obj.mir-op-call-sym 0 0 0 0 0 0 1 ab)
                (mir_obj.mir-fn-builder-add-abort-row!
                  (&mut b)
                  1
                  8193
                  ".L_tl_abort_path_l1_demo"
                  "src/cold_demo.tl")
                (push-op! (&mut b) mir_obj.mir-op-ud2 0 0 0 0 0 0 0 0))
              (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0))
            (mir_obj.mir-fn-builder-commit!
              sink
              (if (= ci 0)
                "cold_bt_fn"
                "cold_twin_fn")
              false
              true
              1
              (& b))))
        (mir_obj.mir-fn-builder-begin-block! (&mut bf))
        (push-op! (&mut bf) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
        (mir_obj.mir-fn-builder-commit! sink "fsec_cold_fn" true true 1 (& bf))
        (mir_shrink.outline-runs! sink.address false)
        (let
          [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
          (set! u.cold-text cold-text?)
          (let
            [printed (mir_print.mir-object-unit-print-asm (& u))]
            (if (= mode 0)
              (begin
                (test.assert-true
                  (string.contains
                    (& printed)
                    ".section .text.cold,\"ax\",@progbits\n")
                  "ELF cold-text=true prints .section .text.cold")
                (test.assert-true
                  (string.contains
                    (& printed)
                    ".section tl_backtrace_map_data,\"ao\",@progbits,.text.cold\n")
                  "ELF cold backtrace row links to .text.cold")
                (test.assert-true
                  (string.contains
                    (& printed)
                    ".section tl_backtrace_map_data,\"ao\",@progbits,.text\n")
                  "ELF warm backtrace row links to .text"))
              (test.assert-true
                (not (string.contains (& printed) ".text.cold"))
                "ELF cold-text=false and COFF never print .text.cold"))
            (assert-roundtrip-identical!
              (& u)
              false
              (cond
                [(= mode 0) "cold-text-elf-on"]
                [(= mode 1) "cold-text-elf-off"]
                [else "cold-text-coff"]))))))))

(test
  mir-print-shared-object-backtrace-section
  ;; Under shared-object mode, ELF MIR backtrace rows must land in writable
  ;; `.data.rel.ro.typelisp_backtrace,"aw",@progbits` (both with and without
  ;; per-function sections) while strings stay in `tl_backtrace_string_data`.
  (test.assert-i64-eq
    mir_obj.mir-op-count
    63
    "MIR opcode budget stays at 63 < 64")
  (for [fs (iterator.range 0 2)]
    (let
      [fn-sec? : bool (= fs 1)]
      [sink (mir_obj.mir-data-sink-new false false)]
      [ds (mir_obj.mir-data-sink-debug sink)]
      [b (mir_obj.mir-fn-builder-new)]
      [df-idx
        (mir_dbg.mir-debug-sink-push-fn!
          ds
          (&
            (mir_dbg.MirDebugFn
              0
              "dso::fault"
              "src/dso.tl"
              7
              3
              false
              0
              0
              0
              ""
              0
              0)))]
      (set! b.debug-fn df-idx)
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (mir_obj.mir-fn-builder-commit! sink "dso_fault" fn-sec? false 1 (& b))
      (let
        [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [exe-asm (mir_print.mir-object-unit-print-asm (& u))]
        [_shared : unit (set! u.shared-object true)]
        [so-asm (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-true
          (string.contains
            (& so-asm)
            "    .section .data.rel.ro.typelisp_backtrace,\"aw\",@progbits\n")
          "shared-object printer emits writable RELRO backtrace map section")
        (test.assert-true
          (not (string.contains (& so-asm) "tl_backtrace_map_data"))
          "shared-object printer avoids read-only tl_backtrace_map_data")
        (test.assert-true
          (string.contains
            (& so-asm)
            ".section tl_backtrace_string_data,\"a\",@progbits\n")
          "shared-object printer keeps read-only backtrace string section")
        (test.assert-true
          (string.contains (& exe-asm) "tl_backtrace_map_data")
          "executable printer keeps tl_backtrace_map_data")
        (assert-roundtrip-identical! (& u) false "shared-object-backtrace")))))

(test
  mir-print-int-literal-pool-roundtrip-parity
  (for [c (iterator.range 0 2)]
    (let
      [coff? : bool (= c 1)]
      [sink (mir_obj.mir-data-sink-new coff? true)]
      [l1 : String (mir_obj.mir-data-sink-int-literal! sink 2654435761)]
      [l2 : String
        (mir_obj.mir-data-sink-int-literal! sink (- 0 7046029254386353131))]
      [l1-dup : String (mir_obj.mir-data-sink-int-literal! sink 2654435761)]
      [b (mir_obj.mir-fn-builder-new)]
      [s1 (mir_obj.mir-fn-builder-intern-sym! (&mut b) (& l1))]
      [s2 (mir_obj.mir-fn-builder-intern-sym! (&mut b) (& l2))]
      (test.assert-true (string.eq (& l1) (& l1-dup)) "deduped label matches")
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-op! (&mut b) mir_obj.mir-op-imul-rm-sym 8 0 0 0 0 0 0 s1)
      (push-op!
        (&mut b)
        mir_obj.mir-op-alu-rm-sym
        8
        mir_obj.mir-alu-sub
        0
        0
        0
        0
        0
        s2)
      (push-op!
        (&mut b)
        mir_obj.mir-op-cmp-mr
        8
        0
        0
        mir_obj.mir-rip-reg
        mir_obj.mir-no-reg
        0
        0
        (shl (+ s1 1) 32))
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (mir_obj.mir-fn-builder-commit! sink "lit_print_fn" false false 16 (& b))
      (let
        [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-true
          (string.contains
            (& printed)
            (if coff?
              ".section .rdata,\"dr\"\n"
              ".section .rodata\n"))
          "literal pool prints in target read-only section")
        (test.assert-true
          (string.contains
            (& printed)
            "    imulq .L_tl_lit_000000009e3779b1(%rip), %rax\n")
          "imul-rm-sym prints RIP-relative literal operand")
        (test.assert-true
          (string.contains
            (& printed)
            "    cmpq %rax, .L_tl_lit_000000009e3779b1(%rip)\n")
          "cmp-mr with rip base prints RIP-relative literal operand")
        (assert-roundtrip-identical!
          (& u)
          false
          (if coff?
            "int-lit-pool-coff"
            "int-lit-pool-elf"))))))

(test
  mir-print-fp-subops-and-win64-xmm-unwind-roundtrip
  ;; Every mir-op-fp sub-op + local unconditional jump + Win64 XMM/GP SEH unwind
  ;; prints cleanly and round-trips byte-identically through the assembler.
  (for [c (iterator.range 0 2)]
    (let
      [coff? : bool (= c 1)]
      [sink (mir_obj.mir-data-sink-new coff? false)]
      [b (mir_obj.mir-fn-builder-new)]
      [no-reg : i64 mir_obj.mir-no-reg]
      [rip : i64 mir_obj.mir-rip-reg]
      [s-f64 : i64
        (mir_obj.mir-fn-builder-intern-sym! (&mut b) ".L_tl_f64_sign_bit")]
      [s-f32 : i64
        (mir_obj.mir-fn-builder-intern-sym! (&mut b) ".L_tl_f32_sign_bit")]
      [l0 : i64 (mir_obj.mir-fn-builder-new-label! (&mut b))]
      [st (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-align! sink 16)
      (mir_obj.mir-data-sink-push-label! sink ".L_tl_f64_sign_bit")
      (mir_obj.mir-data-sink-push-word-const! sink -9223372036854775808 8)
      (mir_obj.mir-data-sink-push-word-const! sink 0 8)
      (mir_obj.mir-data-sink-push-label! sink ".L_tl_f32_sign_bit")
      (mir_obj.mir-data-sink-push-word-const! sink 2147483648 8)
      (mir_obj.mir-data-sink-push-word-const! sink 0 8)
      (mir_obj.mir-data-sink-end-unit! sink (& (mir_obj.Rodata)) 0 st)
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (when
        coff?
        (push-op! (&mut b) mir_obj.mir-op-push-r 8 0 0 5 0 0 0 0)
        (push-op! (&mut b) mir_obj.mir-op-mov-rr 8 0 5 4 0 0 0 0)
        (push-op!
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
        (push-op! (&mut b) mir_obj.mir-op-store-xmm 16 0 no-reg 4 6 0 0 0)
        (push-op! (&mut b) mir_obj.mir-op-store-r 8 0 no-reg 4 14 0 0 32)
        (mir_obj.mir-fn-builder-set-seh! (&mut b) 1 64 b.instrs.len))
      ;; FP_LOAD / FP_STORE (f32/f64, rsp & rip)
      (push-op!
        (&mut b)
        mir_obj.mir-op-fp
        8
        mir_obj.mir-fp-load
        0
        rip
        no-reg
        0
        0
        (shl (+ s-f64 1) 32))
      (push-op!
        (&mut b)
        mir_obj.mir-op-fp
        4
        mir_obj.mir-fp-load
        1
        4
        no-reg
        0
        0
        16)
      (push-op!
        (&mut b)
        mir_obj.mir-op-fp
        8
        mir_obj.mir-fp-store
        no-reg
        4
        0
        0
        0
        16)
      (push-op!
        (&mut b)
        mir_obj.mir-op-fp
        4
        mir_obj.mir-fp-store
        no-reg
        4
        1
        0
        0
        24)
      ;; FP_MOV (movapd/movaps & movsd/movss)
      (push-op! (&mut b) mir_obj.mir-op-fp 8 mir_obj.mir-fp-mov 2 0 0 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-fp 4 mir_obj.mir-fp-mov 3 1 0 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-fp 8 mir_obj.mir-fp-mov 2 0 0 0 1 0)
      ;; FP_ARITH (reg & mem)
      (push-op! (&mut b) mir_obj.mir-op-fp 8 mir_obj.mir-fp-arith 2 0 0 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-fp 8 mir_obj.mir-fp-arith 2 0 0 0 1 0)
      (push-op! (&mut b) mir_obj.mir-op-fp 4 mir_obj.mir-fp-arith 3 1 0 0 2 0)
      (push-op!
        (&mut b)
        mir_obj.mir-op-fp
        8
        mir_obj.mir-fp-arith
        2
        4
        no-reg
        0
        7
        16)
      ;; FP_SQRT, FP_NEG, FP_CMP
      (push-op! (&mut b) mir_obj.mir-op-fp 8 mir_obj.mir-fp-sqrt 2 2 0 0 0 0)
      (push-op!
        (&mut b)
        mir_obj.mir-op-fp
        8
        mir_obj.mir-fp-neg
        2
        rip
        no-reg
        0
        0
        (shl (+ s-f64 1) 32))
      (push-op!
        (&mut b)
        mir_obj.mir-op-fp
        4
        mir_obj.mir-fp-neg
        3
        rip
        no-reg
        0
        0
        (shl (+ s-f32 1) 32))
      (push-op! (&mut b) mir_obj.mir-op-fp 8 mir_obj.mir-fp-cmp 2 0 0 0 0 0)
      ;; FP_CVT_FF, FP_CVT_I2F, FP_CVT_F2I, FP_G2X, FP_X2G
      (push-op! (&mut b) mir_obj.mir-op-fp 4 mir_obj.mir-fp-cvt-ff 3 2 0 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-fp 8 mir_obj.mir-fp-cvt-ff 2 3 0 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-fp 8 mir_obj.mir-fp-cvt-i2f 2 8 0 0 1 0)
      (push-op! (&mut b) mir_obj.mir-op-fp 4 mir_obj.mir-fp-cvt-i2f 3 0 0 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-fp 8 mir_obj.mir-fp-cvt-f2i 0 2 0 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-fp 8 mir_obj.mir-fp-g2x 2 0 0 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-fp 4 mir_obj.mir-fp-x2g 0 3 0 0 0 0)
      ;; FP_LOGIC, FP_MINMAX, FP_CMPS, BSR_Q, BTS_RI, jmp-local
      (push-op! (&mut b) mir_obj.mir-op-fp 8 mir_obj.mir-fp-logic 2 0 0 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-fp 4 mir_obj.mir-fp-logic 3 1 0 0 1 0)
      (push-op! (&mut b) mir_obj.mir-op-fp 8 mir_obj.mir-fp-minmax 2 0 0 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-fp 4 mir_obj.mir-fp-minmax 3 1 0 0 1 0)
      (push-op! (&mut b) mir_obj.mir-op-fp 8 mir_obj.mir-fp-cmps 2 0 0 0 0 1)
      (push-op! (&mut b) mir_obj.mir-op-fp 8 mir_obj.mir-fp-bsr 0 8 0 0 0 0)
      (for [width (array (cast 4 : i64) 8)]
        (push-op!
          (&mut b)
          mir_obj.mir-op-fp
          width
          mir_obj.mir-fp-bsr
          0
          8
          0
          0
          mir_obj.mir-fp-bsf-flag
          0))
      (push-op! (&mut b) mir_obj.mir-op-fp 8 mir_obj.mir-fp-bts-ri 0 0 0 0 0 63)
      (push-op!
        (&mut b)
        mir_obj.mir-op-jcc-local
        0
        mir_obj.mir-cc-jmp-local
        0
        0
        0
        0
        0
        l0)
      (push-op! (&mut b) mir_obj.mir-op-local 0 0 0 0 0 0 0 l0)
      (when
        coff?
        (push-op! (&mut b) mir_obj.mir-op-load-xmm 16 0 6 4 no-reg 0 0 0)
        (push-op! (&mut b) mir_obj.mir-op-load 8 0 14 4 no-reg 0 0 32)
        (push-op! (&mut b) mir_obj.mir-op-leave 0 0 0 0 0 0 0 0))
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (mir_obj.mir-fn-builder-commit! sink "fp_subops_fn" false false 16 (& b))
      (let
        [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-true
          (string.contains
            (& printed)
            "    xorpd .L_tl_f64_sign_bit(%rip), %xmm2\n")
          "xorpd sign bit prints")
        (test.assert-true
          (string.contains
            (& printed)
            "    xorps .L_tl_f32_sign_bit(%rip), %xmm3\n")
          "xorps sign bit prints")
        (test.assert-true
          (string.contains (& printed) "    bsrq %r8, %rax\n")
          "bsrq prints")
        (test.assert-true
          (string.contains
            (& printed)
            "    bsfl %r8d, %eax\n    bsfq %r8, %rax\n")
          "bsfl and bsfq print")
        (test.assert-true
          (string.contains (& printed) "    btsq $63, %rax\n")
          "btsq prints")
        (test.assert-true
          (string.contains (& printed) "    jmp .Lmir_l")
          "unconditional local jump prints")
        (when
          coff?
          (test.assert-true
            (string.contains (& printed) "# UWOP_SAVE_XMM128 %xmm6, 0\n")
            "Win64 printer emits UWOP_SAVE_XMM128 comment")
          (test.assert-true
            (string.contains (& printed) "# UWOP_SAVE_NONVOL %r14, 32\n")
            "Win64 printer emits UWOP_SAVE_NONVOL comment"))
        (assert-roundtrip-identical!
          (& u)
          false
          (if coff?
            "fp-subops-coff"
            "fp-subops-elf"))))))

(test
  mir-print-cmp-mr-reg-mem-roundtrip-parity
  (for [ci (iterator.range 0 2)]
    (let
      [coff? : bool (= ci 1)]
      [sink (mir_obj.mir-data-sink-new coff? true)]
      [b (mir_obj.mir-fn-builder-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-op!
        (&mut b)
        mir_obj.mir-op-cmp-mr
        8
        1
        9
        4
        mir_obj.mir-no-reg
        0
        0
        320)
      (push-op!
        (&mut b)
        mir_obj.mir-op-cmp-mr
        8
        1
        12
        4
        mir_obj.mir-no-reg
        0
        0
        320)
      (push-op!
        (&mut b)
        mir_obj.mir-op-cmp-mr
        4
        1
        0
        5
        mir_obj.mir-no-reg
        0
        0
        -8)
      (push-op! (&mut b) mir_obj.mir-op-cmp-mr 1 1 1 7 mir_obj.mir-no-reg 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (mir_obj.mir-fn-builder-commit! sink "cmp_rm_fn" false false 16 (& b))
      (let
        [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        (test.assert-true
          (string.contains (& printed) "    cmpq 320(%rsp), %r9\n")
          "cmp-mr cc=1 prints mem, reg order for %r9")
        (test.assert-true
          (string.contains (& printed) "    cmpq 320(%rsp), %r12\n")
          "cmp-mr cc=1 prints mem, reg order for %r12")
        (test.assert-true
          (string.contains (& printed) "    cmpl -8(%rbp), %eax\n")
          "cmp-mr cc=1 prints 32-bit mem, reg")
        (test.assert-true
          (string.contains (& printed) "    cmpb (%rdi), %cl\n")
          "cmp-mr cc=1 prints 8-bit mem, reg")
        (assert-roundtrip-identical!
          (& u)
          false
          (if coff?
            "cmp-mr-reg-mem-coff"
            "cmp-mr-reg-mem-elf"))))))

(test
  mir-print-tls-current-arena-roundtrip
  (for [c (iterator.range 0 2)]
    (let
      [coff? : bool (= c 1)]
      [sink (mir_obj.mir-data-sink-new coff? false)]
      [b (mir_obj.mir-fn-builder-new)]
      [arg-reg : i64
        (if coff?
          1
          7)]
      [f-local : i64
        (if coff?
          1
          0)]
      [f-ext : i64
        (if coff?
          3
          2)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-op! (&mut b) mir_obj.mir-op-sys 8 3 0 0 0 0 f-local 0)
      (push-op! (&mut b) mir_obj.mir-op-sys 8 3 0 0 0 0 f-ext 0)
      (push-op! (&mut b) mir_obj.mir-op-sys 8 4 0 arg-reg 0 0 f-local 0)
      (push-op! (&mut b) mir_obj.mir-op-sys 8 4 0 arg-reg 0 0 f-ext 0)
      (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
      (mir_obj.mir-fn-builder-commit!
        sink
        "_tl_user_tls_roundtrip"
        false
        false
        16
        (& b))
      (let
        [u
          (mir_obj.mir-data-sink-finish
            sink
            (text_buf.append
              (text_buf.empty)
              (if coff?
                "    .section .rdata,\"dr\"\n.L_tl_null_arena:\n    .zero 64\n"
                "    .section .rodata\n.L_tl_null_arena:\n    .zero 64\n")))]
        [printed (mir_print.mir-object-unit-print-asm (& u))]
        (if coff?
          (begin
            (test.assert-true
              (string.contains
                (& printed)
                "    movq %gs:0x28, %rax\n    testb $16, 48(%rax)\n    cmovzq 40(%rax), %rax\n    movq 40(%rax), %rax\n")
              "Win64 TLS load prints exact %gs:0x28 local-runtime sequence")
            (test.assert-true
              (string.contains
                (& printed)
                "    leaq __tl_null_arena(%rip), %r11\n    testq %rcx, %rcx\n    cmovzq %r11, %rcx\n    movq %rcx, %gs:0x28\n")
              "Win64 TLS store prints exact %gs:0x28 external-runtime sequence"))
          (begin
            (test.assert-true
              (string.contains
                (& printed)
                "    movq %fs:tl_current_arena@tpoff, %rax\n    testb $16, 48(%rax)\n    cmovzq 40(%rax), %rax\n    movq 40(%rax), %rax\n")
              "Linux TLS load prints exact @tpoff local-runtime sequence")
            (test.assert-true
              (string.contains
                (& printed)
                "    leaq __tl_null_arena(%rip), %r11\n    testq %rdi, %rdi\n    cmovzq %r11, %rdi\n    movq %rdi, %fs:tl_current_arena@tpoff\n")
              "Linux TLS store prints exact @tpoff external-runtime sequence")))
        (assert-roundtrip-identical!
          (& u)
          false
          (if coff?
            "tls-arena-coff"
            "tls-arena-elf"))))))

;; The access to a thread-local by name, whose registers need every prefix.
(define (tls-unit [coff : bool] [offset : i64]) : mir_obj.MirObjectUnit
  (let
    [sink (mir_obj.mir-data-sink-new coff false)]
    [b (mir_obj.mir-fn-builder-new)]
    [no-reg : i64 mir_obj.mir-no-reg]
    [name : i64 (mir_obj.mir-fn-builder-intern-sym! (&mut b) "tl_tls_var")]
    [imm : i64 (+ (shl (+ name 1) 32) offset)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (for [reg (array (cast 0 : i64) 3 4 5 9 12 13)]
      (for [access
        (array
          (array (cast 5 : i64) reg no-reg)
          (array
            6
            (if (= reg 0)
              1
              0)
            reg)
          (array 7 reg no-reg))]
        (push-op!
          (&mut b)
          mir_obj.mir-op-sys
          8
          (array-ref access 0)
          (array-ref access 1)
          mir_obj.mir-rip-reg
          (array-ref access 2)
          0
          0
          imm)))
    (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
    (mir_obj.mir-fn-builder-commit! sink "tls_access" false false 16 (& b))
    (mir_obj.mir-data-sink-finish sink (text_buf.empty))))

(test
  mir-print-thread-local-symbol-parity
  (assert-roundtrip-identical! (& (tls-unit false 0)) false "tls-symbol")
  ;; An offset and a COFF object have no such form.
  (for [bad (array (tls-unit false 8) (tls-unit true 0))]
    (match (mir_obj.mir-object-unit-assemble (& bad) false)
      [(Ok _) (test.assert-true false "takes no such access")]
      [(Err _) unit])))

(test
  mir-print-weak-symbol-and-init-array-parity
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [cell (mir_obj.mir-data-sink-begin-unit sink)]
    (mir_obj.mir-data-sink-push-align! sink 8)
    (mir_obj.mir-data-sink-push-weak! sink "weak_cell")
    (mir_obj.mir-data-sink-push-label! sink "weak_cell")
    (mir_obj.mir-data-sink-push-zero! sink 8)
    (mir_obj.mir-data-sink-end-unit! sink (& (mir_obj.Data)) 0 cell)
    (let
      [slot (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-align! sink 8)
      (mir_obj.mir-data-sink-push-word-symbol! sink "weak_cell" 0 8)
      (mir_obj.mir-data-sink-end-unit!
        sink
        (& (mir_obj.MirSectionSpec.Named ".init_array.00101" 14 3 ""))
        0
        slot))
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      [printed (mir_print.mir-object-unit-print-asm (& u))]
      (test.assert-true
        (string.contains (& printed) ".weak weak_cell\n")
        "weak")
      (test.assert-true
        (string.contains
          (& printed)
          ".section .init_array.00101,\"aw\",@init_array\n")
        "section type")
      (assert-roundtrip-identical! (& u) false "weak-init-array"))))

(test
  mir-merge-tails-leaves-kept-shape
  ;; Two blocks with one tail merge, but not where the function keeps its shape.
  (for [keep? (array false true)]
    (let
      [sink (mir_obj.mir-data-sink-new false false)]
      [b (mir_obj.mir-fn-builder-new)]
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (push-op! (&mut b) mir_obj.mir-op-cmp-ri 8 0 0 7 0 0 0 0)
      (push-op! (&mut b) mir_obj.mir-op-jcc 0 4 0 0 0 0 0 2)
      (for [arm (iterator.range 0 2)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 0 0 0 0 0 (+ 10 arm))
        (for [reg (array (cast 1 : i64) 2 6 8 9)]
          (push-op! (&mut b) mir_obj.mir-op-mov-ri 8 0 reg 0 0 0 0 0x12345678))
        (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0))
      (set! b.keep-shape? keep?)
      (mir_obj.mir-fn-builder-commit! sink "two_tails" false false 16 (& b))
      (mir_shrink.merge-tails! sink.address true true)
      (let
        [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
        (test.assert-bool-eq (> u.fn-tail.len 0) (not keep?) "tails merge")))))

(test
  mir-print-coff-comdat-fold-and-mixed-spill-byte-parity
  ;; Direct COFF object emission and printed `.s` replay must match byte for
  ;; byte when folded `one_only` COMDAT twins (with SEH + associative abort
  ;; rows) coexist with a spilled plain-`.text` function (with SEH + plain
  ;; `.rdata$TLAS<path>` abort row).
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    [exports : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    (for [idx (iterator.range 0 3)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        [ab (mir_obj.mir-fn-builder-intern-sym! (&mut b) "tl_abort_thunk.o.at")]
        [fsec? : bool (< idx 2)]
        [name : String
          (cond
            [(= idx 0) "comdat_twin_a"]
            [(= idx 1) "comdat_twin_b"]
            [else "spilled_plain"])]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-op!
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
        (push-op!
          (&mut b)
          mir_obj.mir-op-mov-ri
          8
          0
          0
          0
          0
          0
          0
          (if fsec?
            77
            99))
        (push-op! (&mut b) mir_obj.mir-op-call-sym 0 0 0 0 0 0 1 ab)
        (mir_obj.mir-fn-builder-add-abort-row!
          (&mut b)
          1
          (if fsec?
            4096
            4098)
          ".L_tl_abort_path_mix"
          "src/mixed.tl")
        (push-op!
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
        (push-op! (&mut b) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
        (set! b.seh-push-count 0)
        (set! b.seh-stack-alloc 40)
        (set! b.seh-prolog-end 1)
        (set! b.seh-at 0)
        (mir_obj.mir-fn-builder-commit! sink (& name) fsec? false 16 (& b))))
    (mir_shrink.fold-identical-functions! sink.address (& exports))
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      [printed (mir_print.mir-object-unit-print-asm (& u))]
      (test.assert-i64-eq u.fn-fold.len 3 "fold table covers all 3 functions")
      (test.assert-i64-eq
        (array-ref u.fn-fold.slots 1)
        0
        "COFF COMDAT twins fold")
      (test.assert-true
        (string.contains (& printed) "comdat_twin_a:\ncomdat_twin_b:\n")
        "folded twin label sits beside keeper inside COMDAT")
      (test.assert-true
        (string.contains (& printed) ".macro .tl_abort_row_plain ")
        "mixed COFF object prints plain abort-row macro for spilled units")
      (assert-roundtrip-identical! (& u) false "coff-comdat-fold-mixed"))))

(test
  mir-print-coff-tier0-switch-label-id-no-collision
  ;; A function whose switch table lives at tier 0 (CoffComdatText) reserves
  ;; its `.Lf<N>_` prefix in `fn-syms` via `mir-op-blk-label`; another MIR
  ;; function's IR block label must never reuse `.Lf<N>_`.
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    [b0 (mir_obj.mir-fn-builder-new)]
    [lbl (mir_obj.mir-fn-builder-intern-sym! (&mut b0) ".Lf1_entry")]
    [b1 (mir_obj.mir-fn-builder-new)]
    (mir_obj.mir-fn-builder-begin-block! (&mut b0))
    (push-op! (&mut b0) mir_obj.mir-op-blk-label 0 0 0 0 0 0 0 (shl lbl 20))
    (push-op! (&mut b0) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
    (mir_obj.mir-fn-builder-commit! sink "sw_owner" true false 16 (& b0))
    (mir_obj.mir-fn-builder-begin-block! (&mut b1))
    (mir_obj.mir-fn-builder-set-block-label!
      (&mut b1)
      0
      (mir_obj.mir-encode-block-label 0 false))
    (push-op! (&mut b1) mir_obj.mir-op-ret 0 0 0 0 0 0 0 0)
    (mir_obj.mir-fn-builder-commit! sink "other_fn" true false 16 (& b1))
    (let
      [st (mir_obj.mir-data-sink-begin-unit sink)]
      (mir_obj.mir-data-sink-push-align! sink 4)
      (mir_obj.mir-data-sink-push-label! sink ".Lf1_entry_switch_table")
      (mir_obj.mir-data-sink-push-word-diff!
        sink
        ".Lf1_entry"
        ".Lf1_entry_switch_table"
        4)
      (mir_obj.mir-data-sink-end-unit!
        sink
        (& (mir_obj.MirSectionSpec.CoffComdatText "sw_owner"))
        0
        st))
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (assert-roundtrip-identical! (& u) false "coff-tier0-sw-label"))))