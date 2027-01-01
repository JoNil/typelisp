;; The Linux allocator and arena runtime (`runtime/linux_arena.tl`) as typed MIR.
;;
;; The module is compiled by itself, at -O2 and without debug, profile or
;; verification flags, once per variant; `compiler-driver-prepare-runtime-module!`
;; does that. `capture` turns the object of such a compile into a byte string:
;; its functions, with the symbols and instructions of each. `commit-variant!`
;; puts the functions a program wants into the program's own object, where they
;; are functions like any other: pruned, printed and encoded by the same code.
;;
;; A released compiler embeds the image of all its variants, which
;; `tools/embedded-stdlib-tlci/build.tl` writes before the compiler is built. Any
;; other compiler, stage1 for one, makes the same image in memory before its
;; first program. There is no other route.
(import compiler_str_cat as str_cat)
(import compiler_x64_mir_effects as fx)
(import compiler_x64_mir_object as mo)
(import stdlib.arena)
(import stdlib.byte_buf)
(import stdlib.byte_buf_core as buf)
(import stdlib.byte_le)
(import stdlib.comptime)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector i64 core) as i64s)
(import (vector.vector String core) as strings)

(include-str source-text "runtime/linux_arena.tl")

(include-str-comptime module-definition "runtime/linux_arena.tl")

(include-str-comptime object-definition "compiler_x64_mir_object.tl")

(cfg
  embedded-stdlib-tlci
  (include-bin
    embedded-image
    "../target/embedded-stdlib-tlci/stdlib.tlci.runtime"))

(define (source) : String
  (string.copy (& source-text)))

;; A variant is a set of bits: 1 profile, 2 sanitize, 4 arena-debug; or 8, the
;; plain runtime at -Os.
(define variant-count : i64
  9)

(define (variant [profile : bool] [sanitize? : bool] [arena-debug : bool]) : i64
  (+
    (if profile
      1
      0)
    (+
      (if sanitize?
        2
        0)
      (if arena-debug
        4
        0))))

;; The variants a compiler can be asked for. Only a compiler that checks arena
;; protection emits the arena-debug ones.
(define (variant-reachable? [v : i64]) : bool
  (or (< v 4) (= v 8) (cfg (any compiler-arena-debug test) true false)))

(define (variant-cfg-name [bit : i64]) : String
  (cond
    [(= bit 0) "runtime-profile"]
    [(= bit 1) "runtime-sanitize"]
    [(= bit 2) "runtime-arena-debug"]
    [else "runtime-compact"]))

;; Whether the module itself is being compiled: nothing asks for it again, the
;; compiler adds no call to an allocation function, the thread's words are
;; thread-locals, and a report the environment names is left to the user's
;; program.
(define compiling : bool
  false)

(define (compiling?) : bool
  compiling)

(define (set-compiling! [on? : bool]) : unit
  (set! compiling on?))

;; --- The installed image ------------------------------------------------------
(define installed : (__tl_dyn-array u8)
  (__tl_make-array u8 0))

;; Whether every variant this compiler can be asked for is embedded in it.
(define (embedded?) : bool
  (cfg
    embedded-stdlib-tlci
    (cfg (any compiler-arena-debug test) false true)
    false))

(define (ready?) : bool
  (or (embedded?) (> (array-length installed) 0)))

;; Keep the image of `bodies`, one for each variant, for the rest of the process.
(define (install! [bodies : (& (__tl_dyn-array (__tl_dyn-array u8)))]) : unit
  (let
    [caller : arena.Arena (arena.current)]
    (unsafe
      ;; unsafe: this arena is never destroyed
      (arena.set! (arena.make)))
    (set! installed (image-of bodies))
    (unsafe
      (arena.set! caller))))

;; What a released compiler embeds: the image a compiler without one has made.
(define (write-image! [path : (& str)]) : unit
  (io.write-file path (__tl_bytes-view installed 0 (array-length installed))))

;; --- The form -----------------------------------------------------------------
;; An image is the 8 bytes of `magic`, the 8 of `definition-hash`, for each
;; variant the length of its body (4) and the body's `checksum` (8), and then the
;; bodies. A body of length 0 is a variant that the compiler can't be asked for.
;;
;; In a body every number is a LEB128 one. It starts with the count of functions
;; and of names, and the names, each a length and its bytes: first those of the
;; functions, then those a program has to define. For each function follow its
;; `public-function` and `size-class` bits, the count of symbols it refers to and
;; their indexes among the names, and the length of its code. The code is the
;; count of blocks, the length of each, and the instructions: the opcode, a mask
;; of the fields that aren't 0 (bit 0 `width` ... bit 6 `flags`, bit 7 `imm`),
;; and those. `imm` is a signed number (`zigzag`); of an instruction that names a
;; symbol it is two numbers, the symbol's index in the function and the rest. The
;; labels inside a function's blocks count from 0.
(define magic : String
  "TLRT0001")
(define header-bytes : i64
  (+ 16 (* 12 variant-count)))
(define public-function : i64
  1)

;; `tl_alloc8` ... `tl_alloc64`: a program that has its own runtime calls them by
;; the local label `.L_tl_alloc8`.
(define size-class : i64
  2)

;; A hash of what an image depends on: the module's source, and the definitions
;; an image is made of and read into, comments and all: the opcodes, `MirInstr`,
;; `MirFunctionUnit` and `MirFnBuilder`, up to the line of dashes after them. It
;; is of the sources this compiler is built from, so a compiler never takes an
;; image made from others.
;;
;; Every step of an evaluation at compile time costs the compiler's own compile
;; memory, so a step takes 8 characters, and a text's last 7 at most are left
;; out: both texts end with what an image doesn't depend on.
(defmacro (hash-of-definitions
  [module : comptime.Expr]
  [definitions : comptime.Expr]) : comptime.Expr
  (let
    [text : String (comptime.expr-string-value module)]
    [last : i64 (- (string.string-length text) 8)]
    [hash : i64 7]
    [at : i64 0]
    (while (<= at last)
      (set!
        hash
        (+
          (*
            (+
              (*
                (+
                  (*
                    (+
                      (*
                        (+
                          (*
                            (+
                              (*
                                (+
                                  (*
                                    (+
                                      (* hash 131)
                                      (cast (string.string-ref text at) : i64))
                                    131)
                                  (cast (string.string-ref text (+ at 1)) : i64))
                                131)
                              (cast (string.string-ref text (+ at 2)) : i64))
                            131)
                          (cast (string.string-ref text (+ at 3)) : i64))
                        131)
                      (cast (string.string-ref text (+ at 4)) : i64))
                    131)
                  (cast (string.string-ref text (+ at 5)) : i64))
                131)
              (cast (string.string-ref text (+ at 6)) : i64))
            131)
          (cast (string.string-ref text (+ at 7)) : i64)))
      (set! at (+ at 8)))
    (set! text (comptime.expr-string-value definitions))
    (set! last (- (string.string-length text) 8))
    (set! at 0)
    (while (not (string.eq (comptime.string-slice text at 8) "--------"))
      (set!
        hash
        (+
          (*
            (+
              (*
                (+
                  (*
                    (+
                      (*
                        (+
                          (*
                            (+
                              (*
                                (+
                                  (*
                                    (+
                                      (* hash 131)
                                      (cast (string.string-ref text at) : i64))
                                    131)
                                  (cast (string.string-ref text (+ at 1)) : i64))
                                131)
                              (cast (string.string-ref text (+ at 2)) : i64))
                            131)
                          (cast (string.string-ref text (+ at 3)) : i64))
                        131)
                      (cast (string.string-ref text (+ at 4)) : i64))
                    131)
                  (cast (string.string-ref text (+ at 5)) : i64))
                131)
              (cast (string.string-ref text (+ at 6)) : i64))
            131)
          (cast (string.string-ref text (+ at 7)) : i64)))
      (set! at (+ at 8))
      (if (> at last)
        (comptime.comptime-error
          "the definitions that an image depends on have no end")
        unit))
    (comptime.expr-int hash)))

(define definition-hash : i64
  (hash-of-definitions (module-definition) (object-definition)))

(define (checksum [file : (& bytes)] [start : i64] [count : i64]) : i64
  (let
    [sum : u64 (cast 7 : u64)]
    (for [i (iterator.range start (+ start count))]
      (set!
        sum
        (bit-xor
          (* sum (cast 1099511628211 : u64))
          (cast (byte_buf.bytes-ref file i) : u64))))
    (cast sum : i64)))

(define (image-of [bodies : (& (__tl_dyn-array (__tl_dyn-array u8)))]) : (__tl_dyn-array
    u8)
  (let
    [out : buf.ByteBufBuilder (buf.byte-buf-builder-new)]
    (for [i (iterator.range 0 (string.string-length (& magic)))]
      (buf.byte-buf-builder-push
        (&mut out)
        (cast (string.string-ref (& magic) i) : u8)))
    (byte_le.push-u64! (&mut out) definition-hash)
    (for [v (iterator.range 0 variant-count)]
      (let
        [count : i64 (array-length (array-ref bodies v))]
        (byte_le.push-u32! (&mut out) count)
        (byte_le.push-u64!
          (&mut out)
          (checksum (__tl_bytes-view (array-ref bodies v) 0 count) 0 count))))
    (for [v (iterator.range 0 variant-count)]
      (for [i (iterator.range 0 (array-length (array-ref bodies v)))]
        (buf.byte-buf-builder-push
          (&mut out)
          (array-ref (array-ref bodies v) i))))
    (buf.byte-buf-builder-finish-array (& out))))

(define (push-number! [out : (&mut buf.ByteBufBuilder)] [value : i64]) : unit
  (let
    [rest : u64 (cast value : u64)]
    (while (>= rest (cast 128 : u64))
      (buf.byte-buf-builder-push
        out
        (cast (bit-or (bit-and rest (cast 127 : u64)) (cast 128 : u64)) : u8))
      (set! rest (shr rest (cast 7 : u64))))
    (buf.byte-buf-builder-push out (cast rest : u8))))

(define (zigzag [value : i64]) : i64
  (bit-xor (shl value 1) (shr value 63)))

(define (unzigzag [value : i64]) : i64
  (bit-xor
    (cast (shr (cast value : u64) (cast 1 : u64)) : i64)
    (- 0 (bit-and value 1))))

;; --- From the compiled module to its body -------------------------------------
(define (reject [what : String] [name : (& str)]) : never
  (io.panic (str_cat.str-cat "compiler: runtime module: " what ": " name "\n")))

(define (rest-of [text : (& str)] [from : i64]) : String
  (string.substring text from (- (string.string-length text) from)))

(define (size-class? [name : (& str)]) : bool
  (let
    [length : i64 (string.string-length name)]
    (and
      (or (= length 9) (= length 10))
      (string.is-string-prefix-at name "tl_alloc" 0)
      (<= (string.string-ref name 8) '9')
      (>= (string.string-ref name 8) '0'))))

(define module-prefix : String
  "_tl_linux_arena_linux_arena_")

;; The name in a program of the module's function `symbol`. A function that isn't
;; exported gets a local label, which no user program can define.
(define (function-name [symbol : (& str)]) : String
  (cond
    [(string.is-string-prefix-at symbol "rt_" 0)
      (str_cat.str-cat "tl_" (rest-of symbol 3))]
    [(string.is-string-prefix-at symbol (& module-prefix) 0)
      (str_cat.str-cat
        ".L_rt_"
        (rest-of symbol (string.string-length (& module-prefix))))]
    [else (reject "unknown function" symbol)]))

;; The names a runtime supplies to the module: its data, the handlers of
;; `stdlib/runtime.tl`, and one helper that only fills memory. A name that is not
;; here fails the build, so the module can't come to depend on the allocator
;; through code the compiler adds.
(define (runtime-name [symbol : (& str)]) : String
  (cond
    [(string.eq symbol "rt_oom_abort") "tl_oom_abort"]
    [(string.eq symbol "rt_region_abort") "tl_region_abort"]
    [(string.eq symbol "rt_mem_fill8") "tl_mem_fill8"]
    [(string.eq symbol "rt_arena_spare") ".L_tl_arena_spare"]
    [(string.eq symbol "rt_arena_poison_enabled") ".L_tl_arena_poison_enabled"]
    [(string.eq symbol "rt_null_arena") (string.copy (& null-arena-name))]
    [(string.eq symbol "rt_global_aggregate_arena")
      ".L_tl_global_aggregate_arena"]
    [(string.eq symbol "rt_arena_debug_roots") ".L_tl_arena_debug_roots"]
    [(string.eq symbol "rt_arena_debug_protect_abort")
      "tl_arena_debug_protect_abort"]
    [(string.eq symbol "rt_arena_debug_pool_install_abort")
      "tl_arena_debug_pool_install_abort"]
    [(string.eq symbol "rt_arena_debug_destroy_abort")
      "tl_arena_debug_destroy_abort"]
    [(string.eq symbol "rt_arena_debug_reset_abort")
      "tl_arena_debug_reset_abort"]
    [else ""]))

(define null-arena-name : String
  ".L_tl_null_arena")

;; The thread's words, which the module sees as plain globals. Lowering makes
;; every access to one a thread-local `sys` instruction by this name.
(define (thread-name [symbol : (& str)]) : String
  (cond
    [(string.eq symbol "rt_current_arena") "tl_current_arena"]
    [(string.eq symbol "rt_profile_total") "tl_profile_alloc_total_bytes"]
    [(string.eq symbol "rt_profile_live") "tl_profile_alloc_live_bytes"]
    [(string.eq symbol "rt_profile_peak") "tl_profile_alloc_peak_bytes"]
    [else ""]))

(define (thread-access? [ins : (& mo.MirInstr)]) : bool
  (and (= (cast ins.op : i64) mo.mir-op-sys) (> (cast ins.cc : i64) 4)))

(define (find-name [names : (& strings.Vec)] [name : (& str)]) : i64
  (for [i (iterator.range 0 names.len)]
    (when (string.eq (& (array-ref names.slots i)) name) (return i)))
  -1)

;; The name in a program of what `ins` refers to as `symbol`.
(define (referred-name [ins : (& mo.MirInstr)] [symbol : (& str)]) : String
  (if (thread-access? ins)
    (string.copy symbol)
    (let
      [data : String (runtime-name symbol)]
      (cond
        [(> (string.string-length (& data)) 0) data]
        [(> (string.string-length (& (thread-name symbol))) 0)
          (reject "address of a thread word" symbol)]
        [else (function-name symbol)]))))

;; Instructions that another table than the hashed definition gives a meaning, or
;; whose `imm` is an index into something an image doesn't carry.
(define (portable? [ins : (& mo.MirInstr)]) : bool
  (let
    [op : i64 (cast ins.op : i64)]
    (not
      (or
        (= op mo.mir-op-label)
        (= op mo.mir-op-blk-label)
        (= op mo.mir-op-call-helper)
        (and
          (= op mo.mir-op-sys)
          (or (= (cast ins.cc : i64) 3) (= (cast ins.cc : i64) 4)))
        (and
          (= op mo.mir-op-fp)
          (or
            (= (cast ins.cc : i64) mo.mir-fp-vec)
            (= (cast ins.cc : i64) mo.mir-fp-vec-mem)))))))

(define (local-label? [op : i64]) : bool
  (or (= op mo.mir-op-jcc-local) (= op mo.mir-op-local)))

;; The labels of the unit's functions count on from each other.
(define (first-local-label
  [object-unit : (& mo.MirObjectUnit)]
  [fu : (& mo.MirFunctionUnit)]) : i64
  (let
    [first : i64 0x7fffffffffffffff]
    (for [k (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
      (let
        [ins (& (array-ref object-unit.fn-instrs.slots k))]
        (when
          (and (local-label? (cast ins.op : i64)) (< ins.imm first))
          (set! first ins.imm))))
    first))

(define (calls? [ins : (& mo.MirInstr)]) : bool
  (let
    [op : i64 (cast ins.op : i64)]
    (or
      (= op mo.mir-op-call-sym)
      (= op mo.mir-op-call-r)
      (= op mo.mir-op-call-m))))

(define (check-unit [object-unit : (& mo.MirObjectUnit)]) : unit
  (let
    [nothing : String ""]
    (when
      (> object-unit.fn-fallbacks.len 0)
      (let
        [name : String
          (string.copy (& (array-ref object-unit.fn-fallbacks.slots 0).symbol))]
        [reason : String
          (string.copy (& (array-ref object-unit.fn-fallbacks.slots 0).reason))]
        (reject (str_cat.str-cat "typed MIR refused (" reason ")") (& name))))
    (when
      (> (string.string-length (& object-unit.legacy-asm)) 0)
      (reject "assembly text" (& object-unit.legacy-asm)))
    (for [i (iterator.range 0 object-unit.units.len)]
      (match (& (array-ref object-unit.units.slots i).section)
        [(NoSection) unit]
        [_ (reject "data" (& nothing))]))
    (when
      (or
        (> object-unit.fn-rows.len 0)
        (> object-unit.fn-fold.len 0)
        (> object-unit.fn-tail.len 0))
      (reject "abort rows or shared code" (& nothing)))))

;; The functions of the module's compile, size classes first, then `tl_alloc`.
(define (function-order [object-unit : (& mo.MirObjectUnit)]) : i64s.Vec
  (let
    [out : i64s.Vec (i64s.with-capacity object-unit.fn-units.len)]
    (for [pass (iterator.range 0 3)]
      (for [f (iterator.range 0 object-unit.fn-units.len)]
        (let
          [name : String
            (function-name (& (array-ref object-unit.fn-units.slots f).symbol))]
          (when
            (=
              pass
              (cond
                [(size-class? (& name)) 0]
                [(string.eq (& name) "tl_alloc") 1]
                [else 2]))
            (i64s.push-ref! (&mut out) f)))))
    out))

(define (capture [object-unit : (& mo.MirObjectUnit)]) : (__tl_dyn-array u8)
  (check-unit object-unit)
  (let
    [out : buf.ByteBufBuilder (buf.byte-buf-builder-new)]
    [functions : buf.ByteBufBuilder (buf.byte-buf-builder-new)]
    [names : strings.Vec (strings.with-capacity 96)]
    [order : i64s.Vec (function-order object-unit)]
    (for [i (iterator.range 0 order.len)]
      (strings.push-ref!
        (&mut names)
        (function-name
          (&
            (array-ref object-unit.fn-units.slots (array-ref order.slots i)).symbol))))
    (for [i (iterator.range 0 order.len)]
      (capture-function!
        object-unit
        (& (array-ref object-unit.fn-units.slots (array-ref order.slots i)))
        (& (string.copy (& (array-ref names.slots i))))
        (&mut names)
        (&mut functions)))
    (push-number! (&mut out) order.len)
    (push-number! (&mut out) names.len)
    (for [i (iterator.range 0 names.len)]
      (let
        [name (& (array-ref names.slots i))]
        (push-number! (&mut out) (string.string-length name))
        (for [c (iterator.range 0 (string.string-length name))]
          (buf.byte-buf-builder-push
            (&mut out)
            (cast (string.string-ref name c) : u8)))))
    (append! (&mut out) (& functions))
    (buf.byte-buf-builder-finish-array (& out))))

(define (append!
  [out : (&mut buf.ByteBufBuilder)]
  [more : (& buf.ByteBufBuilder)]) : unit
  (for [i (iterator.range 0 more.len)]
    (buf.byte-buf-builder-push out (array-ref more.slots i))))

(define (capture-function!
  [object-unit : (& mo.MirObjectUnit)]
  [fu : (& mo.MirFunctionUnit)]
  [name : (& str)]
  [names : (&mut strings.Vec)]
  [out : (&mut buf.ByteBufBuilder)]) : unit
  (let
    [code : buf.ByteBufBuilder (buf.byte-buf-builder-new)]
    ;; Indexes of `names`.
    [symbols : i64s.Vec (i64s.new)]
    [end : i64 (+ fu.instr-start fu.instr-len)]
    [label : i64 (first-local-label object-unit fu)]
    [used : i64 0]
    [call? : bool false]
    (when
      (or
        (>= fu.helper 0)
        (>= fu.seh-push-count 0)
        (>= fu.debug-fn 0)
        (> (string.string-length (& fu.entry)) 0))
      (reject "function form" name))
    (push-number! (&mut code) fu.block-count)
    (for [b (iterator.range fu.block-start (+ fu.block-start fu.block-count))]
      (push-number!
        (&mut code)
        (-
          (if (< (+ b 1) (+ fu.block-start fu.block-count))
            (array-ref object-unit.fn-block-starts.slots (+ b 1))
            end)
          (array-ref object-unit.fn-block-starts.slots b))))
    (for [k (iterator.range fu.instr-start end)]
      (let
        [ins (& (array-ref object-unit.fn-instrs.slots k))]
        [symbol : i64 (mo.mir-instr-sym ins)]
        (unless
          (portable? ins)
          (reject
            (str_cat.str-cat
              "opcode "
              (string.int->string (cast ins.op : i64))
              "."
              (string.int->string (cast ins.cc : i64))
              " in an image")
            name))
        (set!
          used
          (bit-or
            used
            (bit-or (fx.mir-instr-uses ins) (fx.mir-instr-writes ins))))
        (when (calls? ins) (set! call? true))
        (when
          (>= symbol 0)
          (let
            [target : String
              (referred-name
                ins
                (& (array-ref object-unit.fn-syms.slots symbol)))]
            [index : i64 (find-name (& (deref names)) (& target))]
            (when
              (< index 0)
              (when
                (and
                  (not (thread-access? ins))
                  (=
                    (string.string-length
                      (&
                        (runtime-name
                          (& (array-ref object-unit.fn-syms.slots symbol)))))
                    0))
                (reject "undefined symbol" (& target)))
              (set! index names.len)
              (strings.push-ref! names target))
            (set! symbol (index-among! (&mut symbols) index))))
        (push-instr!
          (&mut code)
          ins
          symbol
          (if (local-label? (cast ins.op : i64))
            (- ins.imm label)
            ins.imm))))
    ;; A backtrace from an abort follows %rbp out of the allocator.
    (when
      (and call? (!= (bit-and used 0x20) 0))
      (reject "frame pointer lost across a call" name))
    (push-number!
      out
      (cond
        [(size-class? name) (bit-or public-function size-class)]
        [(string.is-string-prefix-at name "tl_" 0) public-function]
        [else 0]))
    (push-number! out symbols.len)
    (for [i (iterator.range 0 symbols.len)]
      (push-number! out (array-ref symbols.slots i)))
    (push-number! out code.len)
    (append! out (& code))))

(define (index-among! [items : (&mut i64s.Vec)] [item : i64]) : i64
  (for [i (iterator.range 0 items.len)]
    (when (= (array-ref items.slots i) item) (return i)))
  (i64s.push-ref! items item)
  (- items.len 1))

(define (push-instr!
  [out : (&mut buf.ByteBufBuilder)]
  [ins : (& mo.MirInstr)]
  [symbol : i64]
  [imm : i64]) : unit
  (let
    [fields : (Array u8 7)
      (array ins.width ins.cc ins.dst ins.src1 ins.src2 ins.scale ins.flags)]
    [mask : i64
      (if (or (>= symbol 0) (!= imm 0))
        128
        0)]
    (for [i (iterator.range 0 7)]
      (when
        (!= (cast (array-ref fields i) : i64) 0)
        (set! mask (bit-or mask (shl 1 i)))))
    (buf.byte-buf-builder-push out ins.op)
    (buf.byte-buf-builder-push out (cast mask : u8))
    (for [i (iterator.range 0 7)]
      (when
        (!= (bit-and mask (shl 1 i)) 0)
        (buf.byte-buf-builder-push out (array-ref fields i))))
    (cond
      [(>= symbol 0)
        (push-number! out symbol)
        (push-number! out (mo.mir-instr-number ins))]
      [(!= imm 0) (push-number! out (zigzag imm))]
      [else unit])))

;; --- From a body to a program's object ----------------------------------------
;; What a program needs beyond the functions that every runtime has.
(defstruct Roots
  (alloc bool)
  (global bool)
  (mark bool)
  (reset bool))

;; How a program holds the functions. In sections of their own, for a linker to
;; drop, all but the internal ones are global. `null-arena` is the name of the
;; null arena there.
(defstruct Placement
  (optional? bool)
  (shared-object? bool)
  (sectioned? bool)
  (null-arena String))

;; A read past `end` gives 0 and sets `failed?`.
(defstruct Reader
  (at i64)
  (end i64)
  (failed? bool))

(define (take-byte! [file : (& bytes)] [r : (&mut Reader)]) : i64
  (if (>= r.at r.end)
    (begin
      (set! r.failed? true)
      0)
    (let
      [value : i64 (cast (byte_buf.bytes-ref file r.at) : i64)]
      (+= r.at 1)
      value)))

(define (take-number! [file : (& bytes)] [r : (&mut Reader)]) : i64
  (let
    [value : i64 0]
    [shift : i64 0]
    (while (< shift 64)
      (let
        [byte : i64 (take-byte! file r)]
        (set! value (bit-or value (shl (bit-and byte 127) shift)))
        (when (< byte 128) (return value))
        (+= shift 7)))
    (set! r.failed? true)
    0))

;; A number that must be below `limit`; 0 if it isn't.
(define (take-below! [file : (& bytes)] [r : (&mut Reader)] [limit : i64]) : i64
  (let
    [value : i64 (take-number! file r)]
    (if (and (>= value 0) (< value limit))
      value
      (begin
        (set! r.failed? true)
        0))))

;; The start of `count` bytes that the reader passes over.
(define (take-range! [r : (&mut Reader)] [count : i64]) : i64
  (let
    [start : i64 r.at]
    (if (or (< count 0) (> count (- r.end start)))
      (set! r.failed? true)
      (set! r.at (+ start count)))
    start))

(define (read-le [file : (& bytes)] [at : i64] [count : i64]) : i64
  (let
    [value : i64 0]
    (for [i (iterator.range 0 count)]
      (set!
        value
        (bit-or
          value
          (shl (cast (byte_buf.bytes-ref file (+ at i)) : i64) (* 8 i)))))
    value))

(define absent : String
  "the runtime module was not compiled")
(define damaged : String
  "the image of the runtime module is damaged")

;; The body of variant `v` in `file`, or why it can't be used.
(defenum Body
  (:must-use)
  (At i64 i64)
  (Unusable String))

(define (find-body [file : (& bytes)] [v : i64]) : Body
  (let
    [length : i64 (byte_buf.bytes-length file)]
    [start : i64 header-bytes]
    (when (= length 0) (return (Unusable (string.copy (& absent)))))
    (when (< length header-bytes) (return (Unusable (string.copy (& damaged)))))
    (for [i (iterator.range 0 (string.string-length (& magic)))]
      (when
        (!=
          (cast (byte_buf.bytes-ref file i) : i64)
          (cast (string.string-ref (& magic) i) : i64))
        (return (Unusable "the image of the runtime module has another format"))))
    (when
      (!= (read-le file 8 8) definition-hash)
      (return
        (Unusable
          "the image of the runtime module is of other sources than this compiler")))
    (for [i (iterator.range 0 v)]
      (+= start (read-le file (+ 16 (* 12 i)) 4)))
    (let
      [count : i64 (read-le file (+ 16 (* 12 v)) 4)]
      (cond
        [(= count 0) (Unusable (string.copy (& absent)))]
        [(or
            (> (+ start count) length)
            (!= (read-le file (+ 20 (* 12 v)) 8) (checksum file start count)))
          (Unusable (string.copy (& damaged)))]
        [else (At start count)]))))

;; A function of a body: where its symbols' indexes are in the reader's list, and
;; its code.
(defstruct Function
  (bits i64)
  (symbols i64)
  (symbol-count i64)
  (code i64)
  (code-bytes i64)
  (wanted? bool))

(define (root? [name : (& str)] [bits : i64] [roots : (& Roots)]) : bool
  (cond
    [(= (bit-and bits public-function) 0) false]
    [(string.eq name "tl_alloc_global") (and roots.alloc roots.global)]
    [(string.is-string-prefix-at name "tl_alloc" 0) roots.alloc]
    [(string.eq name "tl_region_mark") roots.mark]
    [(string.eq name "tl_region_reset") roots.reset]
    [else true]))

;; Commit the functions of variant `v` in `file` that `roots` want, and those
;; that they refer to. The answer is "", or what is wrong with the image; the
;; object may hold some functions then.
(define (commit-from!
  [file : (& bytes)]
  [v : i64]
  [roots : (& Roots)]
  [placement : (& Placement)]
  [sink : mo.MirDataSinkHandle]) : String
  (match (find-body file v)
    [(Unusable message) message]
    [(At start count)
      (let
        [r : Reader (Reader start (+ start count) false)]
        [function-count : i64 (take-below! file (&mut r) 4096)]
        [name-count : i64 (take-below! file (&mut r) 4096)]
        [names : strings.Vec (strings.with-capacity name-count)]
        [functions : (__tl_dyn-array Function)
          (__tl_make-array Function function-count)]
        [symbols : i64s.Vec (i64s.with-capacity 256)]
        [pending : i64s.Vec (i64s.with-capacity function-count)]
        (when (> function-count name-count) (set! r.failed? true))
        (for [i (iterator.range 0 name-count)]
          (let
            [length : i64 (take-number! file (&mut r))]
            [at : i64 (take-range! (&mut r) length)]
            (when r.failed? (return (string.copy (& damaged))))
            (strings.push-ref!
              (&mut names)
              (byte_buf.bytes-to-string
                (byte_buf.bytes-slice-view file at length)))))
        (for [i (iterator.range 0 function-count)]
          (let
            [bits : i64 (take-below! file (&mut r) 4)]
            [symbol-count : i64 (take-below! file (&mut r) 4096)]
            [first : i64 symbols.len]
            (for [_s (iterator.range 0 symbol-count)]
              (i64s.push-ref!
                (&mut symbols)
                (take-below! file (&mut r) name-count)))
            (let
              [bytes : i64 (take-number! file (&mut r))]
              [code : i64 (take-range! (&mut r) bytes)]
              [wanted? : bool (root? (& (array-ref names.slots i)) bits roots)]
              (when r.failed? (return (string.copy (& damaged))))
              (when wanted? (i64s.push-ref! (&mut pending) i))
              (set!
                (array-ref functions i)
                (Function bits first symbol-count code bytes wanted?)))))
        (when (!= r.at r.end) (return (string.copy (& damaged))))
        (while (> pending.len 0)
          (let
            [f
              (&
                (array-ref
                  functions
                  (array-ref pending.slots (- pending.len 1))))]
            [first : i64 f.symbols]
            [symbol-count : i64 f.symbol-count]
            (-= pending.len 1)
            (for [s (iterator.range first (+ first symbol-count))]
              (let
                [target : i64 (array-ref symbols.slots s)]
                (when
                  (and
                    (< target function-count)
                    (not (array-ref functions target).wanted?))
                  (set! (array-ref functions target).wanted? true)
                  (i64s.push-ref! (&mut pending) target))))))
        (for [i (iterator.range 0 name-count)]
          (when
            (if (< i function-count)
              (and
                (not placement.sectioned?)
                (!= (bit-and (array-ref functions i).bits size-class) 0))
              false)
            (set!
              (array-ref names.slots i)
              (str_cat.str-cat ".L_" (& (array-ref names.slots i)))))
          (when
            (string.eq (& (array-ref names.slots i)) (& null-arena-name))
            (set!
              (array-ref names.slots i)
              (string.copy (& placement.null-arena)))))
        (for [i (iterator.range 0 function-count)]
          (when
            (and
              (array-ref functions i).wanted?
              (not
                (commit-function!
                  file
                  (& (array-ref functions i))
                  (& (array-ref names.slots i))
                  (& names)
                  (& symbols)
                  placement
                  sink)))
            (return (string.copy (& damaged)))))
        "")]))

(define (commit-installed!
  [v : i64]
  [roots : (& Roots)]
  [placement : (& Placement)]
  [sink : mo.MirDataSinkHandle]) : String
  (commit-from!
    (__tl_bytes-view installed 0 (array-length installed))
    v
    roots
    placement
    sink))

(define (commit-variant!
  [v : i64]
  [roots : (& Roots)]
  [placement : (& Placement)]
  [sink : mo.MirDataSinkHandle]) : unit
  (let
    [message : String
      (cfg
        embedded-stdlib-tlci
        (if (embedded?)
          (commit-from!
            (__tl_bytes-view embedded-image 0 (array-length embedded-image))
            v
            roots
            placement
            sink)
          (commit-installed! v roots placement sink))
        (commit-installed! v roots placement sink))]
    (when
      (> (string.string-length (& message)) 0)
      (io.panic (str_cat.str-cat "compiler: " message "\n")))))

(define (commit-function!
  [file : (& bytes)]
  [f : (& Function)]
  [name : (& str)]
  [names : (& strings.Vec)]
  [symbols : (& i64s.Vec)]
  [placement : (& Placement)]
  [sink : mo.MirDataSinkHandle]) : bool
  (let
    [r : Reader (Reader f.code (+ f.code f.code-bytes) false)]
    ;; An instruction takes two bytes at least.
    [b : mo.MirFnBuilder (mo.mir-fn-builder-with-capacity (/ f.code-bytes 2))]
    [block-count : i64 (take-below! file (&mut r) f.code-bytes)]
    [lengths : i64s.Vec (i64s.with-capacity block-count)]
    (for [s (iterator.range f.symbols (+ f.symbols f.symbol-count))]
      (mo.mir-fn-builder-intern-sym!
        (&mut b)
        (& (array-ref names.slots (array-ref symbols.slots s)))))
    (for [_b (iterator.range 0 block-count)]
      (i64s.push-ref! (&mut lengths) (take-below! file (&mut r) f.code-bytes)))
    (for [k (iterator.range 0 block-count)]
      (mo.mir-fn-builder-begin-block! (&mut b))
      (when
        (and (= k 0) placement.sectioned? (!= (bit-and f.bits size-class) 0))
        ;; For the program's own calls.
        (let
          [symbol : i64
            (mo.mir-fn-builder-intern-sym!
              (&mut b)
              (& (str_cat.str-cat ".L_" name)))]
          (mo.mir-fn-builder-push-instr!
            (&mut b)
            mo.mir-op-label
            0
            0
            0
            0
            0
            0
            0
            symbol)))
      (for [_i (iterator.range 0 (array-ref lengths.slots k))]
        (take-instr!
          file
          (&mut r)
          f.symbol-count
          block-count
          placement.shared-object?
          (&mut b))
        (when r.failed? (return false))))
    (when (or r.failed? (!= r.at r.end)) (return false))
    (set! b.optional placement.optional?)
    (set! b.keep-shape? true)
    (mo.mir-fn-builder-commit! sink name placement.sectioned? false 1 (& b))
    true))

(define (take-instr!
  [file : (& bytes)]
  [r : (&mut Reader)]
  [symbol-count : i64]
  [block-count : i64]
  [shared-object? : bool]
  [b : (&mut mo.MirFnBuilder)]) : unit
  (let
    [op : i64 (take-byte! file r)]
    [mask : i64 (take-byte! file r)]
    [fields : (Array i64 7) (array 0 0 0 0 0 0 0)]
    [imm : i64 0]
    (for [i (iterator.range 0 7)]
      (when
        (!= (bit-and mask (shl 1 i)) 0)
        (set! (array-ref fields i) (take-byte! file r))))
    (cond
      [(>= op mo.mir-op-count) (set! r.failed? true)]
      [(= (array-ref fields 3) mo.mir-rip-reg)
        (let
          [symbol : i64 (take-below! file r symbol-count)]
          (set!
            imm
            (bit-or (shl (+ symbol 1) 32) (take-below! file r 0x100000000))))]
      [(mo.mir-op-sym-ref? op)
        (set! imm (take-below! file r symbol-count))
        (when (!= (take-number! file r) 0) (set! r.failed? true))]
      [(!= (bit-and mask 128) 0) (set! imm (unzigzag (take-number! file r)))]
      [else unit])
    (when
      (and
        (or (= op mo.mir-op-jmp) (= op mo.mir-op-jcc))
        (or (< imm 0) (>= imm block-count)))
      (set! r.failed? true))
    (when
      (local-label? op)
      (if (and (>= imm 0) (< imm 0x10000))
        (when (>= imm b.labels) (set! b.labels (+ imm 1)))
        (set! r.failed? true)))
    (when
      (and shared-object? (= op mo.mir-op-sys) (> (array-ref fields 1) 4))
      (set! (array-ref fields 6) (bit-or (array-ref fields 6) 4)))
    (unless
      r.failed?
      (mo.mir-fn-builder-push-instr!
        b
        op
        (array-ref fields 0)
        (array-ref fields 1)
        (array-ref fields 2)
        (array-ref fields 3)
        (array-ref fields 4)
        (array-ref fields 5)
        (array-ref fields 6)
        imm))))