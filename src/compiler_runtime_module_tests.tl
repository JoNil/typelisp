;; The Linux allocator and arena runtime as a compiled module: its fast paths,
;; what it may refer to, and an image that can't be used.
(import compiler_backend_test_support as test_support)
(import compiler_runtime_module as runtime_module)
(import compiler_str_cat as str_cat)
(import compiler_x64_mir_effects as fx)
(import compiler_x64_mir_object as mo)
(import compiler_x64_mir_print as mir_print)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.test)
(import stdlib.text_buf)

(define (all-roots) : runtime_module.Roots
  (runtime_module.Roots true true true true))

;; Variant `v` in an object of its own, as an executable holds it.
(define (object-of [v : i64] [roots : (& runtime_module.Roots)]) : mo.MirObjectUnit
  (test_support.need-runtime-module!)
  (let
    [sink (mo.mir-data-sink-new false false)]
    (runtime_module.commit-variant!
      v
      roots
      (& (runtime_module.Placement false false false ".L_tl_null_arena"))
      sink)
    (mo.mir-data-sink-finish sink (text_buf.empty))))

(define (text-of [v : i64]) : String
  (mir_print.mir-object-unit-print-asm (& (object-of v (& (all-roots))))))

;; Where the line LINE of TEXT starts.
(define (line-start [text : (& str)] [line : (& str)]) : i64
  (let
    [at : i64 0]
    (while (< at (string.string-length text))
      (when (string.is-string-prefix-at text line at) (return at))
      (set! at (+ (string.index-of-byte text at 10) 1)))
    (test.assert-true false (str_cat.str-cat "the runtime has the line " line))
    0))

(define (runtime-function-text [text : (& str)] [name : (& str)]) : String
  (let
    [start : i64 (line-start text (& (str_cat.str-cat name ":
")))]
    [end : i64 (line-start text (& (str_cat.str-cat "    .size " name ",")))]
    (string.substring text start (- end start))))

;; How many instructions the function at LABEL runs up to its first return if it
;; takes no branch.
(define (straight-instructions [text : (& str)] [label : (& str)]) : i64
  (let
    [at : i64 (line-start text label)]
    [count : i64 0]
    (while true
      (let
        [next : i64 (+ (string.index-of-byte text at 10) 1)]
        (when (string.is-string-prefix-at text "    " next) (+= count 1))
        (when (string.is-string-prefix-at text "    ret" next) (return count))
        (set! at next)))
    0))

(test
  runtime-module-fast-paths
  (let
    [text : String (text-of 0)]
    (for [size (iterator.range 1 9)]
      (test.assert-i64-eq
        (straight-instructions
          (& text)
          (&
            (str_cat.str-cat
              ".L_tl_alloc"
              (string.int->string (* 8 size))
              ":\n")))
        8
        "a size class bumps the arena in eight instructions"))
    (test.assert-i64-eq
      (straight-instructions (& text) "tl_alloc:\n")
      12
      "tl_alloc bumps the arena in twelve instructions")
    ;; A request of 2 GiB or more can land in a rewound segment too.
    (test.assert-false
      (string.contains
        (& (runtime-function-text (& text) "tl_alloc_zeroed"))
        "alloc_slow")
      "every way out of tl_alloc_zeroed clears a dirty segment"))
  (for [v (iterator.range 0 runtime_module.variant-count)]
    (let
      [text : String (text-of v)]
      (for [name (array "linux_arena" "rt_current" "rt_profile" "@GOT")]
        (test.assert-false
          (string.contains (& text) name)
          "the runtime module's own names stay inside it")))))

(define (defines? [object-unit : (& mo.MirObjectUnit)] [name : (& str)]) : bool
  (for [f (iterator.range 0 object-unit.fn-units.len)]
    (when
      (string.eq (& (array-ref object-unit.fn-units.slots f).symbol) name)
      (return true)))
  false)

(define (refers? [object-unit : (& mo.MirObjectUnit)] [name : (& str)]) : bool
  (for [k (iterator.range 0 object-unit.fn-instrs.len)]
    (let
      [symbol : i64
        (mo.mir-instr-sym (& (array-ref object-unit.fn-instrs.slots k)))]
      (when
        (>= symbol 0)
        (when
          (string.eq (& (array-ref object-unit.fn-syms.slots symbol)) name)
          (return true)))))
  false)

;; What the object refers to and doesn't define, in the order of `names`. Any
;; other name fails the test.
(define (open-names
  [object-unit : (& mo.MirObjectUnit)]
  [names : (& (Array String 16))]) : String
  (let
    [out : String ""]
    (for [name names]
      (when
        (refers? object-unit name)
        (set! out (str_cat.str-cat out name " "))))
    (for [k (iterator.range 0 object-unit.fn-instrs.len)]
      (let
        [symbol : i64
          (mo.mir-instr-sym (& (array-ref object-unit.fn-instrs.slots k)))]
        (when
          (>= symbol 0)
          (let
            [name : String
              (string.copy (& (array-ref object-unit.fn-syms.slots symbol)))]
            (unless
              (or
                (defines? object-unit (& name))
                (string.contains (& out) (& (str_cat.str-cat name " "))))
              (test.assert-true
                false
                (str_cat.str-cat "the runtime module needs " name)))))))
    out))

;; A program links with the module only if its runtime defines these, so a new
;; name here is a new demand on every program.
(test
  runtime-module-names-it-leaves-open
  (let
    [names : (Array String 16)
      (array
        "tl_current_arena"
        ".L_tl_null_arena"
        ".L_tl_arena_spare"
        ".L_tl_global_aggregate_arena"
        "tl_oom_abort"
        "tl_region_abort"
        "tl_mem_fill8"
        "tl_profile_alloc_total_bytes"
        "tl_profile_alloc_live_bytes"
        "tl_profile_alloc_peak_bytes"
        ".L_tl_arena_poison_enabled"
        ".L_tl_arena_debug_roots"
        "tl_arena_debug_protect_abort"
        "tl_arena_debug_pool_install_abort"
        "tl_arena_debug_destroy_abort"
        "tl_arena_debug_reset_abort")]
    (for [v (iterator.range 0 runtime_module.variant-count)]
      (let
        [found : String
          (open-names (& (object-of v (& (all-roots)))) (& names))]
        (test.assert-true
          (string.eq (& found) (& (expected-open-names v)))
          (str_cat.str-cat
            "variant "
            (string.int->string v)
            " leaves open "
            found))))))

(define (expected-open-names [v : i64]) : String
  (str_cat.str-cat
    "tl_current_arena .L_tl_null_arena .L_tl_arena_spare .L_tl_global_aggregate_arena tl_oom_abort tl_region_abort tl_mem_fill8 "
    (if (!= (bit-and v 1) 0)
      "tl_profile_alloc_total_bytes tl_profile_alloc_live_bytes tl_profile_alloc_peak_bytes "
      "")
    ".L_tl_arena_poison_enabled "
    (if (!= (bit-and v 4) 0)
      ".L_tl_arena_debug_roots tl_arena_debug_protect_abort tl_arena_debug_pool_install_abort tl_arena_debug_destroy_abort tl_arena_debug_reset_abort "
      "")))

;; Whatever a program leaves out, no kept function refers to a missing one, and no
;; internal function is kept for nobody: a program that does not allocate needs no
;; `tl_oom_abort` either.
(test
  runtime-module-selection-is-closed
  (for [v (iterator.range 0 runtime_module.variant-count)]
    (for [mask (iterator.range 0 16)]
      (let
        [alloc : bool (!= (bit-and mask 1) 0)]
        [object-unit : mo.MirObjectUnit
          (object-of
            v
            (&
              (runtime_module.Roots
                alloc
                (!= (bit-and mask 2) 0)
                (!= (bit-and mask 4) 0)
                (!= (bit-and mask 8) 0))))]
        ;; The sanitizer aborts that way too when it can't quarantine.
        (when
          (and (not alloc) (= (bit-and v 2) 0))
          (test.assert-false
            (refers? (& object-unit) "tl_oom_abort")
            "only an allocator can run out of memory"))
        (test.assert-true
          (= (defines? (& object-unit) "tl_alloc") alloc)
          "tl_alloc is there if the program allocates")
        (for [k (iterator.range 0 object-unit.fn-instrs.len)]
          (let
            [symbol : i64
              (mo.mir-instr-sym (& (array-ref object-unit.fn-instrs.slots k)))]
            (when
              (>= symbol 0)
              (let
                [name (& (array-ref object-unit.fn-syms.slots symbol))]
                (when
                  (string.is-string-prefix-at name ".L_rt_" 0)
                  (test.assert-true
                    (defines? (& object-unit) name)
                    "a kept function calls one that was left out"))))))
        (for [f (iterator.range 0 object-unit.fn-units.len)]
          (let
            [name (& (array-ref object-unit.fn-units.slots f).symbol)]
            (when
              (string.is-string-prefix-at name ".L_rt_" 0)
              (test.assert-true
                (refers? (& object-unit) name)
                "an internal function nobody calls"))))))))

(define (image-copy) : (__tl_dyn-array u8)
  (test_support.need-runtime-module!)
  (let
    [length : i64 (array-length runtime_module.installed)]
    [image : (__tl_dyn-array u8) (__tl_make-array u8 length)]
    (for [i (iterator.range 0 length)]
      (set! (array-ref image i) (array-ref runtime_module.installed i)))
    image))

;; What committing variant `v` of the first `length` bytes of `image` answers.
(define (answer [image : (& (__tl_dyn-array u8))] [length : i64] [v : i64]) : String
  (runtime_module.commit-from!
    (__tl_bytes-view image 0 length)
    v
    (& (all-roots))
    (& (runtime_module.Placement false false false ".L_tl_null_arena"))
    (mo.mir-data-sink-new false false)))

(define (assert-answer
  [image : (& (__tl_dyn-array u8))]
  [length : i64]
  [v : i64]
  [wanted : (& str)]) : unit
  (let
    [message : String (answer image length v)]
    (test.assert-true
      (string.eq (& message) wanted)
      (str_cat.str-cat "wanted `" wanted "`, got `" message "`"))))

(define (flip! [image : (&mut (__tl_dyn-array u8))] [at : i64] [bits : i64]) : unit
  (set!
    (array-ref image at)
    (cast (bit-xor (cast (array-ref image at) : i64) bits) : u8)))

(test
  runtime-module-unusable-images
  (let
    [image : (__tl_dyn-array u8) (image-copy)]
    [length : i64 (array-length image)]
    [last : i64 (- runtime_module.variant-count 1)]
    [cuts : (Array i64 5)
      (array
        1
        15
        (- runtime_module.header-bytes 1)
        runtime_module.header-bytes
        (- length 1))]
    [checked : (Array i64 2) (array 20 runtime_module.header-bytes)]
    (assert-answer (& image) length 0 "")
    (assert-answer (& image) length last "")
    (for [cut cuts]
      (assert-answer
        (& image)
        cut
        last
        "the image of the runtime module is damaged"))
    (flip! (&mut image) 7 3)
    (assert-answer
      (& image)
      length
      0
      "the image of the runtime module has another format")
    (flip! (&mut image) 7 3)
    (flip! (&mut image) 8 1)
    (assert-answer
      (& image)
      length
      0
      "the image of the runtime module is of other sources than this compiler")
    (flip! (&mut image) 8 1)
    (for [at checked]
      (flip! (&mut image) at 16)
      (assert-answer
        (& image)
        length
        0
        "the image of the runtime module is damaged")
      (flip! (&mut image) at 16))
    (assert-answer (& image) 0 0 "the runtime module was not compiled")
    ;; A variant that was not compiled has no bytes.
    (for [i (iterator.range 16 28)]
      (set! (array-ref image i) (cast 0 : u8)))
    (assert-answer (& image) length 0 "the runtime module was not compiled")))

;; The checksum catches every such image; without it, the reader still answers
;; and stays inside the body.
(test
  runtime-module-reader-stays-inside-a-body
  (let
    [image : (__tl_dyn-array u8) (image-copy)]
    [length : i64 (array-length image)]
    [count : i64 (runtime_module.read-le (__tl_bytes-view image 0 length) 16 4)]
    [start : i64 runtime_module.header-bytes]
    [refused : i64 0]
    (for [step (iterator.range 0 400)]
      (let
        ;; The first bytes are counts and names, so most steps go there.
        [at : i64
          (+
            start
            (if (< step 200)
              step
              (% (* step 7919) count)))]
        [bits : i64
          (if (= (% step 2) 0)
            255
            128)]
        (flip! (&mut image) at bits)
        (set-checksum! (&mut image) start count)
        (let
          [message : String (answer (& image) length 0)]
          (if (string.eq
            (& message)
            "the image of the runtime module is damaged")
            (+= refused 1)
            (test.assert-true
              (string.eq (& message) "")
              "a changed body is damaged or still has the form")))
        (flip! (&mut image) at bits)))
    (test.assert-true (> refused 40) "most changes to the counts are seen")
    (set-checksum! (&mut image) start count)
    (assert-answer (& image) length 0 "")))

(define (set-checksum!
  [image : (&mut (__tl_dyn-array u8))]
  [start : i64]
  [count : i64]) : unit
  (let
    [sum : i64
      (runtime_module.checksum
        (__tl_bytes-view image 0 (array-length image))
        start
        count)]
    (for [i (iterator.range 0 8)]
      (set!
        (array-ref image (+ 20 i))
        (cast (bit-and (shr sum (* 8 i)) 255) : u8)))))

(test
  runtime-module-image-of-its-definitions
  (let
    [base : i64
      (runtime_module.hash-of-definitions
        "module m"
        "(define mir-op-mov-rr 1) (defstruct MirInstr (op u8)) (defstruct MirFunctionUnit (symbol String)) (defstruct MirFnBuilder (labels i64)) ;; ----------------")]
    (test.assert-true
      (!=
        base
        (runtime_module.hash-of-definitions
          "module n"
          "(define mir-op-mov-rr 1) (defstruct MirInstr (op u8)) (defstruct MirFunctionUnit (symbol String)) (defstruct MirFnBuilder (labels i64)) ;; ----------------"))
      "the module's source is in the hash")
    (test.assert-true
      (!=
        base
        (runtime_module.hash-of-definitions
          "module m"
          "(define mir-op-mov-rr 2) (defstruct MirInstr (op u8)) (defstruct MirFunctionUnit (symbol String)) (defstruct MirFnBuilder (labels i64)) ;; ----------------"))
      "an opcode is in the hash")
    (test.assert-true
      (!=
        base
        (runtime_module.hash-of-definitions
          "module m"
          "(define mir-op-mov-rr 1) (defstruct MirInstr (op u8) (new u8)) (defstruct MirFunctionUnit (symbol String)) (defstruct MirFnBuilder (labels i64)) ;; ----------------"))
      "a field of an instruction is in the hash")
    (test.assert-true
      (!=
        base
        (runtime_module.hash-of-definitions
          "module m"
          "(define mir-op-mov-rr 1) (defstruct MirInstr (op u8)) (defstruct MirFunctionUnit (symbol String) (one-copy? bool)) (defstruct MirFnBuilder (labels i64)) ;; ----------------"))
      "a field of a function is in the hash")
    (test.assert-true
      (!=
        base
        (runtime_module.hash-of-definitions
          "module m"
          "(define mir-op-mov-rr 1) (defstruct MirInstr (op u8)) (defstruct MirFunctionUnit (symbol String)) (defstruct MirFnBuilder (labels i64) (one-copy? bool)) ;; ----------------"))
      "a field of a function's builder is in the hash")))

(test
  runtime-module-thread-stores-have-a-free-scratch
  ;; `sys` 6 writes `dst` before it reads `src2`. The register the lowering picks
  ;; is another one, also where the stored value dies at the store, and nothing
  ;; reads it before the next write.
  (let
    [stores : i64 0]
    [last-uses : i64 0]
    (for [v (array (cast 0 : i64) 1 2 3)]
      (let
        [object : mo.MirObjectUnit (object-of v (& (all-roots)))]
        (for [f (iterator.range 0 object.fn-units.len)]
          (let
            [fu (& (array-ref object.fn-units.slots f))]
            [end : i64 (+ fu.instr-start fu.instr-len)]
            (for [k (iterator.range fu.instr-start end)]
              (let
                [ins (& (array-ref object.fn-instrs.slots k))]
                [dst : i64 (cast ins.dst : i64)]
                [src : i64 (cast ins.src2 : i64)]
                (when
                  (and
                    (= (cast ins.op : i64) mo.mir-op-sys)
                    (= (cast ins.cc : i64) 6))
                  (+= stores 1)
                  ;; A caller keeps nothing in `dst`, whichever form it sees.
                  (test.assert-true
                    (!= (bit-and (clobbers (& object) fu) (shl 1 dst)) 0)
                    (string.copy (& fu.symbol)))
                  (test.assert-true
                    (and (< dst 16) (!= dst src))
                    (string.copy (& fu.symbol)))
                  (test.assert-false
                    (read-next? (& object) (+ k 1) end dst)
                    (string.copy (& fu.symbol)))
                  (unless
                    (read-next? (& object) (+ k 1) end src)
                    (+= last-uses 1)))))))))
    (test.assert-true (> stores 0) "profile variants store thread words")
    (test.assert-true (> last-uses 0) "a stored value dies at its store")))

;; Whether an instruction from `at` on reads `reg` before one writes it, in the
;; order of the code.
(define (read-next?
  [object : (& mo.MirObjectUnit)]
  [at : i64]
  [end : i64]
  [reg : i64]) : bool
  (for [k (iterator.range at end)]
    (let
      [ins (& (array-ref object.fn-instrs.slots k))]
      (when (!= (bit-and (fx.mir-instr-reads ins) (shl 1 reg)) 0) (return true))
      (when
        (or
          (!= (bit-and (fx.mir-instr-writes ins) (shl 1 reg)) 0)
          (= (cast ins.op : i64) mo.mir-op-ret))
        (return false))))
  false)

;; What the allocation of registers across calls takes `fu` to change, but for
;; what the functions it calls do.
(define (clobbers [object : (& mo.MirObjectUnit)] [fu : (& mo.MirFunctionUnit)]) : i64
  (let
    [b : mo.MirFnBuilder (mo.mir-fn-builder-new)]
    (for [k (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
      (let
        [ins (& (array-ref object.fn-instrs.slots k))]
        (mo.mir-fn-builder-push-instr!
          (&mut b)
          (cast ins.op : i64)
          (cast ins.width : i64)
          (cast ins.cc : i64)
          (cast ins.dst : i64)
          (cast ins.src1 : i64)
          (cast ins.src2 : i64)
          (cast ins.scale : i64)
          (cast ins.flags : i64)
          ins.imm)))
    (fx.mir-clobbers (& b) 0 b.instrs.len)))