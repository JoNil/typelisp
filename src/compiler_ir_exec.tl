;; compiler_ir_exec.tl - Runs optimizer IR before and after every pass.
;;
;; Diagnostic build only (`--cfg ir-exec`), switched on by the environment
;; variable TYPELISP_IR_EXEC. Each version of a function the optimizer shows to
;; `compiler-opt-debug-observe-function!` is decoded into flat code this module
;; owns, run on generated inputs next to the version before it, and the two logs
;; are compared. A difference names the pass:
;;   ir-exec|ALARM|function|pass before|pass after|input|before|after
;;
;; The module keeps its own arithmetic, sizes and effect scan. Asking the
;; optimizer for a fact would hide the mistakes this is meant to find. Where the
;; scan is unsure it assumes the callee does less, which can miss a wrong pass
;; but never blames a right one.
;;
;; Values. A var holds two words and a mask with one bit per defined byte. An
;; address is (slot + address-base) << 32 plus an offset, so address arithmetic is plain
;; arithmetic and an access names its object. Slots below `local-base` are input
;; objects; they are interned by what they are (a parameter, a global, the
;; pointer found at an address, a call result), so both versions agree on them.
;; Slots above it are the frame and heap objects of the current run.
(import compiler_ast_types as ast)
(import compiler_float as cfloat)
(import compiler_ir_types as ir)
(import stdlib.arena)
(import stdlib.comptime)
(import stdlib.env)
(import stdlib.hashmap)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.math)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import (hashmap.hashmap i64 i64) as imap)

(defmacro (numbered [names : Expr ...]) : Decls
  (let
    [decls : ExprList (comptime.expr-list-empty)]
    (for [i (iterator.range 0 (comptime.expr-list-length names))]
      (set!
        decls
        (comptime.expr-list-cons
          `(define ,(comptime.expr-list-nth names i) : i64
            ,(comptime.expr-int i))
          decls)))
    `(begin
      ,@decls)))

;; --- type codes: the width in bytes (0..16) plus these flags ---
(define t-signed : i64
  32)
(define t-float : i64
  64)
(define t-bool : i64
  128)
(define t-ptr : i64
  256)

;; The pointee starts with a {data, length} pair.
(define t-desc : i64
  512)

;; A two-word value that is itself a {data, length} pair.
(define t-pair : i64
  1024)

;; A nominal value of one or two words: a pointer or the fields themselves.
(define t-nominal : i64
  2048)
(define t-mut : i64
  4096)
(define t-never : i64
  8192)
(define t-inline-cell : i64
  16384)

;; A parameter that points at the memory for the result.
(define t-output : i64
  32768)

;; Bits 16 and up: the pointee's size when it is a scalar.
;; The mask of a word nobody computed; the word is the address of the input
;; word it is. It turns into a value when something uses it, and only then is it
;; known whether it has to be a pointer. Low bits, if any, are the defined bytes
;; of a word copied in part.
(define m-input : i64
  65536)

;; A record of flat code is [op, next pc, dst, type, n, n operands, extras]; an
;; operand is [kind, payload]. Extras are named at the decoder.
(numbered k-var k-const k-cell k-text)

(numbered
  op-block
  op-copy
  op-cast
  op-alloc
  op-addr
  op-gep
  op-load
  op-store
  op-store-cell
  op-copy-bytes
  op-check
  op-jump
  op-branch
  op-switch
  op-return
  op-phi
  op-select
  op-pack
  op-word
  op-call
  op-trap
  op-input
  op-unsupported
  op-heap
  op-zero
  op-fill8
  op-move
  op-copy1
  op-copy8
  op-view
  op-skip
  op-not
  op-neg
  op-bit-not
  op-bit-length
  op-add
  op-sub
  op-mul
  op-div
  op-mod
  op-and
  op-or
  op-xor
  op-shl
  op-shr
  op-rotr
  op-eq
  op-ne
  op-lt
  op-le
  op-gt
  op-ge
  op-bit-test-eq
  op-bit-test-ne)

;; How a run ends. `end-wild` is an access through an integer that names no
;; object, `end-bounds` one outside its object.
(numbered
  end-none
  end-return
  end-trap
  end-undefined
  end-bounds
  end-wild
  end-unknown
  end-steps)

(numbered trap-bounds trap-div trap-shift trap-abort)

(numbered rec-call rec-value rec-word rec-memory rec-return)

;; `obj-output` is the memory a function's result goes to: visible like an input
;; object, but undefined at first.
(numbered obj-input obj-static obj-local obj-function obj-output)

(define local-base : i64
  65536)

;; The upper half of slot 0's address: no small number, no pair of them packed
;; into a word and no float near one looks like it.
(define address-base : i64
  0x2b5a0000)
(define slot-count : i64
  131072)
(define memory-size : i64
  65536)
(define record-count : i64
  32768)
(define step-limit : i64
  4000)

;; Every pair runs on `seed-least` inputs, and on up to `seed-most` as long as
;; both versions together take fewer than `work-limit` steps.
(define seed-least : i64
  24)
(define seed-most : i64
  200)
(define work-limit : i64
  60000)
(define no-offset : i64
  -1)
(define root-local : i64
  4611686018427387904)
(define open-size : i64
  2147483648)

(defstruct ExecFn
  (name i64)
  (vars i64)
  (ret i64)
  (pass String)
  (code (__tl_dyn-array i64))
  ;; var, type pairs
  (params (__tl_dyn-array i64))
  (types (__tl_dyn-array i64))
  ;; bytes of the frame home of a var whose address is taken, else 0
  (homes (__tl_dyn-array i64))
  (consts (__tl_dyn-array i64)))

;; What calling a function can do, from this module's own scan.
(defstruct ExecCallee
  (name i64)
  (ret i64)
  (params (__tl_dyn-array i64))
  ;; The argument that names the memory the result goes to, or -1. Which memory
  ;; that is, the callee cannot tell.
  (output i64)
  ;; Writes memory the caller sees, or reaches code without a body.
  (event bool)
  (allocates bool)
  (address-taken bool)
  ;; 0 none yet, i + 1 parameter i plus ret-offset, -slot - 10 a global's
  ;; address, -1 mixed, -2 a value of its own
  (ret-root i64)
  (ret-offset i64)
  ;; [write?, root, offset or -1, size or -1], roots as in `ret-root`
  (effects (__tl_dyn-array i64))
  (effect-count i64))

(defstruct ExecLog
  ;; [tag, key, value, mask, initial value, initial mask]
  (records (__tl_dyn-array i64))
  (count i64)
  (end i64)
  (info i64))

(defstruct Exec
  (bases i64)
  (reps ir.CompilerIrRepresentationIndex)
  (forms (__tl_dyn-array ExecFn))
  (form-count i64)
  (form-index imap.Map)
  (callees (__tl_dyn-array ExecCallee))
  (callee-count i64)
  (callee-index imap.Map)
  (links imap.Map)
  ;; decoder output and scratch
  (buf (__tl_dyn-array i64))
  (len i64)
  (open i64)
  (fixes (__tl_dyn-array i64))
  (fix-count i64)
  (consts (__tl_dyn-array i64))
  (const-count i64)
  (var-types (__tl_dyn-array i64))
  (homes (__tl_dyn-array i64))
  ;; objects
  (ids imap.Map)
  (obj-count i64)
  (local-count i64)
  (obj-kind (__tl_dyn-array i64))
  (obj-size (__tl_dyn-array i64))
  ;; a global's type code, t-desc for a descriptor, 1 for a var's frame home
  (obj-type (__tl_dyn-array i64))
  (obj-name (__tl_dyn-array i64))
  (obj-text (__tl_dyn-array i64))
  (obj-gen (__tl_dyn-array i64))
  ;; the input memory a call put into the whole object, and the run it did so
  (obj-source (__tl_dyn-array i64))
  (obj-run (__tl_dyn-array i64))
  ;; a local's number once it is visible; 1 for a global no function reads
  (obj-canon (__tl_dyn-array i64))
  (canon (__tl_dyn-array i64))
  (canon-count i64)
  (texts (__tl_dyn-array String))
  (text-count i64)
  ;; words of static objects that are not text, and what input words hold
  (fixed imap.Map)
  (hints imap.Map)
  (hints-changed bool)
  (pool (__tl_dyn-array i64))
  (pool-count i64)
  ;; memory of the current run, an open-addressed table of words
  (mem-key (__tl_dyn-array i64))
  (mem-val (__tl_dyn-array i64))
  (mem-mask (__tl_dyn-array i64))
  (mem-gen (__tl_dyn-array i64))
  (mem-used (__tl_dyn-array i64))
  (mem-count i64)
  ;; vars of the current run
  (lo (__tl_dyn-array i64))
  (hi (__tl_dyn-array i64))
  (mask (__tl_dyn-array i64))
  (home (__tl_dyn-array i64))
  (tmp (__tl_dyn-array i64))
  (args (__tl_dyn-array i64))
  (arg-hi (__tl_dyn-array i64))
  (arg-mask (__tl_dyn-array i64))
  (found (__tl_dyn-array i64))
  ;; second word and mask of the value a helper just returned
  (rhi i64)
  (rmask i64)
  (run i64)
  (seed i64)
  (work i64)
  (events i64)
  (quiet imap.Map)
  (fault i64)
  (info i64)
  ;; report
  (reasons (__tl_dyn-array String))
  (reason-hits (__tl_dyn-array i64))
  (reason-count i64)
  (comparisons i64)
  (inputs i64)
  (unknown i64)
  (alarms i64)
  (seen imap.Map)
  (partial imap.Map)
  (last-text String))

(define (words [n : i64]) : (__tl_dyn-array i64)
  (__tl_make-array i64 n))

(define (exec-new) : Exec
  (Exec
    0
    (ir.compiler-ir-representation-index-empty)
    (__tl_make-array ExecFn 0)
    0
    (imap.new)
    (__tl_make-array ExecCallee 0)
    0
    (imap.new)
    (imap.new)
    (words 1024)
    0
    -1
    (words 256)
    0
    (words 32)
    0
    (words 0)
    (words 0)
    (imap.new)
    0
    0
    (words slot-count)
    (words slot-count)
    (words slot-count)
    (words slot-count)
    (words slot-count)
    (words slot-count)
    (words slot-count)
    (words slot-count)
    (words slot-count)
    (words slot-count)
    0
    (__tl_make-array String 256)
    0
    (imap.new)
    (imap.new)
    false
    (words 96)
    0
    (words memory-size)
    (words memory-size)
    (words memory-size)
    (words memory-size)
    (words memory-size)
    0
    (words 0)
    (words 0)
    (words 0)
    (words 0)
    (words 1024)
    (words 64)
    (words 64)
    (words 64)
    (words memory-size)
    0
    0
    0
    0
    0
    0
    (imap.new)
    0
    0
    (__tl_make-array String 128)
    (words 128)
    0
    0
    0
    0
    0
    (imap.new)
    (imap.new)
    ""))

(define (log-new) : ExecLog
  (ExecLog (words (* 6 record-count)) 0 0 0))

(define (mix [a : i64] [b : i64]) : i64
  (let
    [h : u64
      (*
        (bit-xor (cast a : u64) (* (cast (+ b 1) : u64) 11400714819323198485))
        13787848793156543929)]
    (set! h (* (bit-xor h (shr h 29)) 10723151780598845931))
    (cast (bit-xor h (shr h 32)) : i64)))

;; A nonnegative index below `n`.
(define (pick [h : i64] [n : i64]) : i64
  (cast (% (shr (cast h : u64) 8) (cast n : u64)) : i64))

(define (width [ty : i64]) : i64
  (bit-and ty 31))

(define (has? [ty : i64] [flag : i64]) : bool
  (!= (bit-and ty flag) 0))

;; Bits of the low `n` bytes, for n in 0..8.
(define (byte-bits [n : i64]) : i64
  (if (>= n 8)
    -1
    (- (shl 1 (* 8 n)) 1)))

(define (ushr [v : i64] [n : i64]) : i64
  (cast (shr (cast v : u64) n) : i64))

(define (norm [v : i64] [ty : i64]) : i64
  (let
    [w (width ty)]
    (if (or (= w 0) (>= w 8))
      v
      (if (has? ty t-signed)
        (shr (shl v (- 64 (* 8 w))) (- 64 (* 8 w)))
        (bit-and v (byte-bits w))))))

;; A narrow value whose own bytes are defined is defined as a word.
(define (norm-mask [m : i64] [ty : i64]) : i64
  (let
    [w (width ty)]
    (if (or (= w 0) (>= w 8))
      m
      (let
        [all : i64 (- (shl 1 w) 1)]
        (if (= (bit-and m all) all)
          255
          (bit-and m all))))))

(define (reason! [x : (&mut Exec)] [text : String]) : i64
  (for [i (iterator.range 0 x.reason-count)]
    (when (string.eq (& (array-ref x.reasons i)) (& text)) (return i)))
  (let
    [id x.reason-count]
    (when (>= id 128) (return 0))
    (set! (array-ref x.reasons id) text)
    (set! x.reason-count (+ id 1))
    id))

(define (fail! [x : (&mut Exec)] [end : i64] [info : i64]) : unit
  (when (= x.fault end-none) (set! x.fault end) (set! x.info info)))

;; --- types ------------------------------------------------------------------
(define (type-code [x : (& Exec)] [ty : (& ast.AstType)]) : i64
  (match ty
    [(I64) (+ 8 t-signed)]
    [(I32) (+ 4 t-signed)]
    [(I16) (+ 2 t-signed)]
    [(I8) (+ 1 t-signed)]
    [(U64) 8]
    [(U32) 4]
    [(U16) 2]
    [(or (U8) (Char)) 1]
    [(F64) (+ 8 t-float)]
    [(F32) (+ 4 t-float)]
    [(Bool) (+ 1 t-bool)]
    [(or (String) (Bytes) (Slice _)) (+ 16 (+ t-ptr t-pair))]
    [(or (Unit) (Expr) (ExprList)) 0]
    [(Never) t-never]
    [(or (Ref _ inner) (Ptr inner) (Box inner))
      (pointer-code x inner (ref-type? ty) 0)]
    [(or (MutRef _ inner) (MutPtr inner))
      (pointer-code x inner (ref-type? ty) t-mut)]
    [(DynArray _) (+ 8 (+ t-ptr (+ t-desc t-mut)))]
    [(or (Region _ inner) (Invalidate _ inner))
      (type-code x (& (ast.ast-type-segment-bases-get x.bases inner)))]
    [(or (Struct _) (StructArgs _ _) (Enum _) (EnumArgs _ _))
      (match (ir.compiler-ir-representation-index-kind x.bases (& x.reps) ty)
        [(RegisterGroup _ _) (+ 16 t-nominal)]
        [_ (+ 8 t-nominal)])]
    [(or (Func _ _) (CFunc _ _) (Tuple _) (Array _ _) (Str)) (+ 8 t-ptr)]
    [(or (Var _) (VarArgs _ _)) (+ 8 t-nominal)]))

(define (ref-type? [ty : (& ast.AstType)]) : bool
  (match ty
    [(or (Ref _ _) (MutRef _ _)) true]
    [_ false]))

(define (pointer-code [x : (& Exec)] [inner : i64] [ref? : bool] [mut : i64]) : i64
  (let
    [ty (ast.ast-type-segment-bases-get x.bases inner)]
    [code (type-code x (& ty))]
    (match ty
      [(or (Slice _) (Bytes)) (when ref? (return (+ mut code)))]
      [(Str) (return (+ 8 (+ t-ptr (+ t-desc mut))))]
      [_ unit])
    (+
      (+ 8 (+ t-ptr mut))
      (if (or (has? code t-pair) (has? code t-desc))
        t-desc
        (if (has? code (+ t-nominal t-ptr))
          0
          (shl (width code) 16))))))

;; --- objects ----------------------------------------------------------------
(define (slot-address [slot : i64]) : i64
  (shl (+ slot address-base) 32))

(define (address-slot [address : i64]) : i64
  (- (shr address 32) address-base))

(define (address-offset [address : i64]) : i64
  (bit-and address 4294967295))

(define (object! [x : (&mut Exec)] [id : i64] [kind : i64] [size : i64]) : i64
  (let
    [found (imap.get-value-or (& x.ids) id -1)]
    (if (>= found 0)
      found
      (let
        [slot x.obj-count]
        (when
          (>= slot local-base)
          (fail! x end-unknown (reason! x "too many objects"))
          (return 0))
        (set! x.obj-count (+ slot 1))
        (imap.insert-ref! (&mut x.ids) id slot)
        (set! (array-ref x.obj-kind slot) kind)
        (set! (array-ref x.obj-size slot) size)
        (set! (array-ref x.obj-text slot) -1)
        slot))))

(define (global! [x : (&mut Exec)] [name : i64]) : i64
  (let
    [before x.obj-count]
    [slot (object! x (mix 1 name) obj-input open-size)]
    (when
      (= slot before)
      (set! (array-ref x.obj-name slot) (+ name 1))
      (set! (array-ref x.obj-type slot) (+ 8 t-signed)))
    slot))

(define (function! [x : (&mut Exec)] [name : i64]) : i64
  (let
    [slot (object! x (mix 2 name) obj-function 1)]
    (set! (array-ref x.obj-name slot) (+ name 1))
    slot))

(define (add-text! [x : (&mut Exec)] [text : String]) : i64
  (let
    [id x.text-count]
    (when
      (>= id (array-length x.texts))
      (let
        [bigger (__tl_make-array String (* 2 id))]
        (for [i (iterator.range 0 id)]
          (set! (array-ref bigger i) (string.copy (& (array-ref x.texts i)))))
        (set! x.texts bigger)))
    (set! (array-ref x.texts id) text)
    (set! x.text-count (+ id 1))
    id))

(define (text! [x : (&mut Exec)] [payload : i64]) : i64
  (let
    [before x.obj-count]
    [size (ir.compiler-ir-payload-length payload)]
    [slot (object! x (mix 3 payload) obj-static size)]
    (when
      (= slot before)
      (set!
        (array-ref x.obj-text slot)
        (add-text! x (ir.compiler-ir-payload-text payload))))
    slot))

;; The static {data, length} pair of a borrowed literal.
(define (descriptor! [x : (&mut Exec)] [payload : i64]) : i64
  (let
    [text (text! x payload)]
    [slot (object! x (mix 4 payload) obj-static 16)]
    [at (slot-address slot)]
    (imap.insert-ref! (&mut x.fixed) at (slot-address text))
    (imap.insert-ref! (&mut x.fixed) (+ at 8) (array-ref x.obj-size text))
    slot))

(define (pointer! [x : (&mut Exec)] [id : i64] [desc? : bool]) : i64
  (let
    [slot (object! x id obj-input open-size)]
    (when desc? (set! (array-ref x.obj-type slot) t-desc))
    (slot-address slot)))

(define (local! [x : (&mut Exec)] [size : i64]) : i64
  (let
    [slot (+ local-base x.local-count)]
    (when
      (or (>= slot slot-count) (or (< size 0) (>= size open-size)))
      (fail! x end-unknown (reason! x "allocation size or count"))
      (return 0))
    (+= x.local-count 1)
    (set! (array-ref x.obj-kind slot) obj-local)
    (set! (array-ref x.obj-size slot) size)
    (forget! x slot)
    (set! (array-ref x.obj-run slot) 0)
    (set! (array-ref x.obj-canon slot) 0)
    (set! (array-ref x.obj-type slot) 0)
    (slot-address slot)))

(define (live-slot? [x : (& Exec)] [slot : i64]) : bool
  (or
    (and (>= slot 0) (< slot x.obj-count))
    (and (>= slot local-base) (< slot (+ local-base x.local-count)))))

(define (local-address? [x : (& Exec)] [v : i64]) : bool
  (let
    [slot (address-slot v)]
    (and (>= slot local-base) (live-slot? x slot))))

;; An address as both versions see it: a local object is known by the order in
;; which such objects first became visible, not by when it was made.
(define (canonical! [x : (&mut Exec)] [v : i64]) : i64
  (if (not (local-address? x v))
    v
    (let
      [slot (address-slot v)]
      (when
        (= (array-ref x.obj-canon slot) 0)
        (set! (array-ref x.canon x.canon-count) slot)
        (+= x.canon-count 1)
        (set! (array-ref x.obj-canon slot) x.canon-count))
      (+
        (slot-address (+ slot-count (array-ref x.obj-canon slot)))
        (address-offset v)))))

;; --- generated values -------------------------------------------------------
(define (small-values! [x : (&mut Exec)] [consts : (& (__tl_dyn-array i64))]) : unit
  (let
    [base : (Array i64 28)
      (array
        0
        1
        2
        3
        4
        5
        6
        7
        8
        9
        12
        16
        17
        20
        33
        40
        0
        -1
        -2
        -3
        -5
        -8
        255
        65535
        4294967295
        9223372036854775807
        9223372036854775801
        -9223372036854775807)]
    (set! x.pool-count 0)
    (for [i (iterator.range 0 28)]
      (set! (array-ref x.pool i) (array-ref base i)))
    (set! x.pool-count 28)
    (for [i (iterator.range 0 (array-length consts))]
      (set! (array-ref x.pool x.pool-count) (array-ref consts i))
      (set! (array-ref x.pool (+ x.pool-count 1)) (+ (array-ref consts i) 1))
      (+= x.pool-count 2))))

(define (pooled [x : (& Exec)] [h : i64]) : i64
  (array-ref x.pool (pick h x.pool-count)))

(define (some-length [h : i64]) : i64
  (let
    [lengths : (Array i64 10) (array 0 1 2 3 4 6 9 17 33 40)]
    (array-ref lengths (pick h 10))))

;; What the loads seen so far say an input word holds. Bits 0..3: 0 any word,
;; 1 pointer, 2 pointer to a descriptor, 3 length, 4 to 6 parts of 1, 2 or 4
;; bytes. Bits 8..15 mark the bytes that are bools.
(define (hint! [x : (&mut Exec)] [address : i64] [ty : i64] [second? : bool]) : unit
  (let
    [word (bit-and address -8)]
    [old (imap.get-value-or (& x.hints) word 0)]
    [kind : i64
      (cond
        [(and second? (has? ty t-pair)) 3]
        [(and (has? ty t-ptr) (not second?))
          (if (has? ty t-desc)
            2
            1)]
        [(= (width ty) 1) 4]
        [(= (width ty) 2) 5]
        [(= (width ty) 4) 6]
        [else 0])]
    [was (bit-and old 15)]
    [new : i64 old]
    (when
      (or
        (= was 0)
        (and (>= was 3) (< 0 kind) (< kind 3))
        (and (>= was 4) (= kind 3)))
      (set! new (+ (- old was) kind)))
    (when
      (has? ty t-bool)
      (set! new (bit-or new (shl 256 (bit-and address 7)))))
    (when
      (!= new old)
      (imap.insert-ref! (&mut x.hints) word new)
      (set! x.hints-changed true))))

(define (generated-word! [x : (&mut Exec)] [address : i64]) : i64
  (let
    [hint (imap.get-value-or (& x.hints) address 0)]
    [h (mix address x.seed)]
    [desc? (= (array-ref x.obj-type (address-slot address)) t-desc)]
    [kind : i64
      (cond
        [(and desc? (= (address-offset address) 0)) 1]
        [(and desc? (= (address-offset address) 8)) 3]
        [else (bit-and hint 15)])]
    [v : i64 0]
    (cond
      [(= kind 0) (set! v (pooled x h))]
      [(< kind 3) (set! v (pointer! x (mix 5 address) (= kind 2)))]
      [(= kind 3) (set! v (some-length h))]
      [else
        (let
          [bytes (shl 1 (- kind 4))]
          (for [part (iterator.range 0 (/ 8 bytes))]
            (set!
              v
              (bit-or
                v
                (shl
                  (bit-and (pooled x (mix h part)) (byte-bits bytes))
                  (* 8 (* bytes part)))))))])
    (for [byte (iterator.range 0 8)]
      (when
        (has? hint (shl 256 byte))
        (set!
          v
          (bit-or
            (bit-and v (bit-not (shl 255 (* 8 byte))))
            (shl (bit-and (shr h byte) 1) (* 8 byte))))))
    v))

;; A value of type `ty` nobody computed: a parameter, a call result.
(define (input-value! [x : (&mut Exec)] [ty : i64] [id : i64]) : i64
  (let
    [h (mix id x.seed)]
    (set! x.rhi 0)
    (set! x.rmask 255)
    (cond
      [(= (width ty) 0) 0]
      [(has? ty t-pair)
        (set! x.rhi (some-length h))
        (set! x.rmask 65535)
        (pointer! x (mix 6 id) false)]
      [(has? ty t-output)
        (slot-address (object! x (mix 16 id) obj-output open-size))]
      [(has? ty t-ptr) (pointer! x (mix 6 id) (has? ty t-desc))]
      [(and (= (width ty) 8) (has? ty t-nominal))
        (if (= (bit-and x.seed 1) 0)
          (pointer! x (mix 6 id) false)
          (pooled x h))]
      [(= (width ty) 16)
        (set! x.rhi (pooled x (mix h 1)))
        (set! x.rmask 65535)
        (pooled x h)]
      [(has? ty t-bool) (bit-and (shr h 9) 1)]
      [else (norm (pooled x h) ty)])))

;; --- memory -----------------------------------------------------------------
(define (memory-at [x : (& Exec)] [address : i64]) : i64
  (let
    [key (+ (shr address 3) 1)]
    [at (pick (mix key 0) memory-size)]
    (while (and
      (!= (array-ref x.mem-key at) 0)
      (!= (array-ref x.mem-key at) key))
      (set! at (bit-and (+ at 1) (- memory-size 1))))
    at))

(define (written? [x : (& Exec)] [at : i64] [slot : i64]) : bool
  (and
    (!= (array-ref x.mem-key at) 0)
    (= (array-ref x.mem-gen at) (array-ref x.obj-gen slot))))

;; The word at an aligned address before the function writes it.
(define (initial-word! [x : (&mut Exec)] [address : i64]) : i64
  (let
    [slot (address-slot address)]
    [kind (array-ref x.obj-kind slot)]
    (set! x.rmask m-input)
    (cond
      [(= (array-ref x.obj-run slot) x.run)
        (+ (array-ref x.obj-source slot) (address-offset address))]
      [(= kind obj-static)
        (set! x.rmask 255)
        (static-word x slot address)]
      [(or (= kind obj-local) (= kind obj-output))
        (set! x.rmask 0)
        0]
      [else address])))

(define (static-word [x : (& Exec)] [slot : i64] [address : i64]) : i64
  (match (imap.get (& x.fixed) address)
    [(LookupFound value) value]
    [(LookupMissing)
      (let
        [text (array-ref x.obj-text slot)]
        [offset (address-offset address)]
        [v : i64 0]
        (when
          (>= text 0)
          (for [byte (iterator.range 0 8)]
            (when
              (<
                (+ offset byte)
                (string.string-length (& (array-ref x.texts text))))
              (set!
                v
                (bit-or
                  v
                  (shl
                    (cast
                      (string.string-ref
                        (& (array-ref x.texts text))
                        (+ offset byte))
                      : i64)
                    (* 8 byte)))))))
        v)]))

;; The word at an address as it is stored, which can be `m-input`.
(define (raw-word! [x : (&mut Exec)] [address : i64]) : i64
  (let
    [at (memory-at x address)]
    (if (written? x at (address-slot address))
      (begin
        (set! x.rmask (array-ref x.mem-mask at))
        (array-ref x.mem-val at))
      (initial-word! x (bit-and address -8)))))

;; `v` with the mask in `rmask`, but with an input word replaced by its value.
(define (resolved! [x : (&mut Exec)] [v : i64]) : i64
  (if (has? x.rmask m-input)
    (begin
      (set!
        x.rmask
        (if (= x.rmask m-input)
          255
          (- x.rmask m-input)))
      (generated-word! x v))
    v))

(define (word! [x : (&mut Exec)] [address : i64]) : i64
  (let
    [v (raw-word! x address)]
    (resolved! x v)))

(define (set-word! [x : (&mut Exec)] [address : i64] [v : i64] [mask : i64]) : unit
  (let
    [at (memory-at x address)]
    (when
      (= (array-ref x.mem-key at) 0)
      (when
        (> x.mem-count (/ memory-size 2))
        (fail! x end-unknown (reason! x "memory limit"))
        (return unit))
      (set! (array-ref x.mem-key at) (+ (shr address 3) 1))
      (set! (array-ref x.mem-used x.mem-count) at)
      (+= x.mem-count 1))
    (set! (array-ref x.mem-gen at) (array-ref x.obj-gen (address-slot address)))
    (set! (array-ref x.mem-val at) v)
    (set! (array-ref x.mem-mask at) mask)))

;; Up to 8 bytes inside one object; the caller has checked the range.
(define (read! [x : (&mut Exec)] [address : i64] [n : i64]) : i64
  (let
    [skip (bit-and address 7)]
    [first (word! x address)]
    [mask x.rmask]
    [v : i64 first]
    (when
      (> skip 0)
      (set! v (ushr first (* 8 skip)))
      (set! mask (shr mask skip))
      (when
        (> (+ skip n) 8)
        (set! v (bit-or v (shl (word! x (+ address 8)) (* 8 (- 8 skip)))))
        (set! mask (bit-or mask (shl x.rmask (- 8 skip))))))
    (set! x.rmask (bit-and mask (- (shl 1 n) 1)))
    (bit-and v (byte-bits n))))

(define (write!
  [x : (&mut Exec)]
  [address : i64]
  [n : i64]
  [v : i64]
  [mask : i64]) : unit
  (let
    [skip (bit-and address 7)]
    [here : i64
      (if (> (+ skip n) 8)
        (- 8 skip)
        n)]
    (if (= here 8)
      (set-word! x address v mask)
      (let
        [old (word! x address)]
        [bits (shl (byte-bits here) (* 8 skip))]
        [bytes (shl (- (shl 1 here) 1) skip)]
        (set-word!
          x
          address
          (bit-or
            (bit-and old (bit-not bits))
            (bit-and (shl v (* 8 skip)) bits))
          (bit-or
            (bit-and x.rmask (bit-not bytes))
            (bit-and (shl mask skip) bytes)))))
    (when
      (< here n)
      (write! x (+ address here) (- n here) (ushr v (* 8 here)) (shr mask here)))))

;; Whether `n` bytes at the value just read as an address lie in one object.
(define (access! [x : (&mut Exec)] [address : i64] [mask : i64] [n : i64]) : bool
  (let
    [slot (address-slot address)]
    (cond
      [(!= (bit-and mask 255) 255) (fail! x end-undefined 0)]
      [(not (live-slot? x slot))
        (fail! x end-wild (reason! x "integer used as an address"))]
      [(> (+ (address-offset address) n) (array-ref x.obj-size slot))
        (fail! x end-bounds 0)]
      [else (return true)])
    false))

(define (load! [x : (&mut Exec)] [address : i64] [mask : i64] [ty : i64]) : i64
  (let
    [w (width ty)]
    [plain? (and (= w 8) (= (bit-and ty (+ t-ptr t-nominal)) 0))]
    (unless (access! x address mask w) (return 0))
    (set! x.rhi 0)
    (when (and plain? (= (bit-and address 7) 0)) (return (raw-word! x address)))
    (hint-at! x address ty false)
    (when (> w 8) (hint-at! x (+ address 8) ty true))
    (let
      [v (norm (read! x address (smaller w 8)) ty)]
      [m : i64 (norm-mask x.rmask ty)]
      (when
        (> w 8)
        (set! x.rhi (read! x (+ address 8) 8))
        (set! m (+ m (shl x.rmask 8))))
      (set! x.rmask m)
      v)))

(define (hint-at! [x : (&mut Exec)] [address : i64] [ty : i64] [second? : bool]) : unit
  (let
    [v (raw-word! x address)]
    (when (= x.rmask m-input) (hint! x (+ v (bit-and address 7)) ty second?))))

;; `v` with the mask in `rmask`, about to be used as a `ty`.
(define (used-as! [x : (&mut Exec)] [v : i64] [ty : i64]) : i64
  (when (has? x.rmask m-input) (hint! x v ty false))
  (resolved! x v))

(define (store!
  [x : (&mut Exec)]
  [address : i64]
  [amask : i64]
  [ty : i64]
  [v : i64]
  [hi : i64]
  [mask : i64]) : unit
  (let
    [w (width ty)]
    (when
      (and (> w 0) (access! x address amask w))
      (if (= (array-ref x.obj-kind (address-slot address)) obj-static)
        (fail! x end-unknown (reason! x "write to a constant"))
        (begin
          (write!
            x
            address
            (if (> w 8)
              8
              w)
            v
            mask)
          (when (> w 8) (write! x (+ address 8) 8 hi (shr mask 8))))))))

;; `step` is the unit the copy moves at a time; overlap shows for the forward
;; copies, which are the loops they replace.
(define (copy!
  [x : (&mut Exec)]
  [dst : i64]
  [src : i64]
  [n : i64]
  [step : i64]
  [forward? : bool]) : unit
  (when
    (> n 0)
    (when
      (> n 65536)
      (fail! x end-unknown (reason! x "large copy"))
      (return unit))
    (when
      (and (access! x dst 255 n) (access! x src 255 n))
      (let
        [backward? (and (not forward?) (and (> dst src) (< dst (+ src n))))]
        [done : i64 0]
        (while (< done n)
          (let
            [part
              (if (< (- n done) step)
                (- n done)
                step)]
            [at
              (if backward?
                (- (- n done) part)
                done)]
            [aligned?
              (and (> step 1) (= (bit-and (bit-or (+ src at) (+ dst at)) 7) 0))]
            [v
              (if aligned?
                (raw-word! x (+ src at))
                0)]
            (cond
              [(and aligned? (= part 8)) (write! x (+ dst at) 8 v x.rmask)]
              [(and
                  aligned?
                  (and (= x.rmask m-input) (untouched? x (+ dst at))))
                (set-word! x (+ dst at) v (+ m-input (- (shl 1 part) 1)))]
              [else
                (let
                  [v (read! x (+ src at) part)]
                  (write! x (+ dst at) part v x.rmask))])
            (+= done part)))))))

(define (untouched? [x : (&mut Exec)] [address : i64]) : bool
  (raw-word! x address)
  (= x.rmask 0))

;; Drop what the run wrote to an object.
(define (forget! [x : (&mut Exec)] [slot : i64]) : unit
  (set! (array-ref x.obj-gen slot) (+ (array-ref x.obj-gen slot) 1)))

;; Replace `n` bytes at `address`, or all bytes to the end of its object when
;; `n` is negative, by the input memory at `source`.
(define (havoc! [x : (&mut Exec)] [address : i64] [n : i64] [source : i64]) : unit
  (let
    [slot (address-slot address)]
    [offset (address-offset address)]
    [size (array-ref x.obj-size slot)]
    (if (and (= offset 0) (or (< n 0) (>= n size)))
      (begin
        (forget! x slot)
        (set! (array-ref x.obj-source slot) source)
        (set! (array-ref x.obj-run slot) x.run))
      (let
        [bytes
          (if (or (< n 0) (> n 4096))
            (smaller 4096 (- size offset))
            n)]
        [at : i64 0]
        (while (< at bytes)
          (let
            [skip (bit-and (+ address at) 7)]
            [part (smaller (- bytes at) (- 8 skip))]
            [word (+ source (bit-and at -8))]
            (if (= part 8)
              (write! x (+ address at) 8 word m-input)
              (write! x (+ address at) part (generated-word! x word) 255))
            (+= at part)))))))

(define (smaller [a : i64] [b : i64]) : i64
  (if (< a b)
    a
    b))

;; --- decoding ---------------------------------------------------------------
(define (put! [x : (&mut Exec)] [v : i64]) : unit
  (when
    (>= x.len (array-length x.buf))
    (let
      [bigger (words (* 2 x.len))]
      (for [i (iterator.range 0 x.len)]
        (set! (array-ref bigger i) (array-ref x.buf i)))
      (set! x.buf bigger)))
  (set! (array-ref x.buf x.len) v)
  (+= x.len 1))

(define (record! [x : (&mut Exec)] [op : i64] [dst : i64] [ty : i64] [n : i64]) : unit
  (when (>= x.open 0) (set! (array-ref x.buf (+ x.open 1)) x.len))
  (set! x.open x.len)
  (when
    (and (>= dst 0) (< dst (array-length x.var-types)))
    (set! (array-ref x.var-types dst) ty))
  (put! x op)
  (put! x 0)
  (put! x dst)
  (put! x ty)
  (put! x n))

;; A block label, replaced by the block's pc when the function is complete.
(define (label! [x : (&mut Exec)] [label : i64]) : unit
  (when
    (>= x.fix-count (array-length x.fixes))
    (let
      [bigger (words (* 2 x.fix-count))]
      (for [i (iterator.range 0 x.fix-count)]
        (set! (array-ref bigger i) (array-ref x.fixes i)))
      (set! x.fixes bigger)))
  (set! (array-ref x.fixes x.fix-count) x.len)
  (+= x.fix-count 1)
  (put! x label))

(define (const! [x : (&mut Exec)] [v : i64]) : unit
  (put! x k-const)
  (put! x v))

(define (operand! [x : (&mut Exec)] [value : (& ir.CompilerIrValue)] [ty : i64]) : unit
  (match value
    [(Var id)
      (put! x k-var)
      (put! x id)]
    [(Global name)
      (let
        [slot (global! x name)]
        (if (has? (array-ref x.obj-type slot) t-inline-cell)
          (const! x (slot-address slot))
          (begin
            (put! x k-cell)
            (put! x slot))))]
    [(GlobalAddr name) (const! x (slot-address (global! x name)))]
    [(Function name) (const! x (slot-address (function! x name)))]
    [(I64 v)
      (when
        (< x.const-count 32)
        (set! (array-ref x.consts x.const-count) v)
        (+= x.const-count 1))
      (const! x v)]
    [(F64 bits)
      (const!
        x
        (if (and (has? ty t-float) (= (width ty) 4))
          (cast
            (cfloat.compiler-float-f32-bits-from-f64 (math.f64-from-bits bits))
            : i64)
          (cast bits : i64)))]
    [(Bool b)
      (const!
        x
        (if b
          1
          0))]
    [(Char c) (const! x (cast c : i64))]
    [(or (String payload) (Bytes payload))
      (put! x k-text)
      (put! x (text! x payload))]
    [(StrDesc payload) (const! x (slot-address (descriptor! x payload)))]
    [(or (Unit) (RuntimeGlobal _) (StaticArray _)) (const! x 0)]))

(define (unsupported! [x : (&mut Exec)] [dst : i64] [reason : String]) : unit
  (record! x op-unsupported dst 0 0)
  (put! x (reason! x reason)))

(define (one!
  [x : (&mut Exec)]
  [op : i64]
  [dst : i64]
  [ty : i64]
  [value : (& ir.CompilerIrValue)]) : unit
  (record! x op dst ty 1)
  (operand! x value ty))

(define (two!
  [x : (&mut Exec)]
  [op : i64]
  [dst : i64]
  [ty : i64]
  [a : (& ir.CompilerIrValue)]
  [b : (& ir.CompilerIrValue)]) : unit
  (record! x op dst ty 2)
  (operand! x a ty)
  (operand! x b ty))

(define (binary-op [op : (& ir.CompilerIrBinOp)]) : i64
  (match op
    [(Add) op-add]
    [(Sub) op-sub]
    [(Mul) op-mul]
    [(or (Div) (SafeDiv)) op-div]
    [(or (Mod) (SafeMod)) op-mod]
    [(or (And) (BitAnd)) op-and]
    [(or (Or) (BitOr)) op-or]
    [(BitXor) op-xor]
    [(Rotr) op-rotr]
    [(Eq) op-eq]
    [(Ne) op-ne]
    [(Lt) op-lt]
    [(Le) op-le]
    [(Gt) op-gt]
    [(Ge) op-ge]
    [(BitTestEq) op-bit-test-eq]
    [(BitTestNe) op-bit-test-ne]
    [(or (ShlI8) (ShlI16) (ShlI32) (ShlI64) (ShlU8) (ShlU16) (ShlU32) (ShlU64)
         (ShlOther))
      op-shl]
    [(or (ShrI8) (ShrI16) (ShrI32) (ShrI64) (ShrU8) (ShrU16) (ShrU32) (ShrU64)
         (ShrOther))
      op-shr]))

(define (call-arg [args : (& ir.CompilerIrCallArgs)] [i : i64]) : ir.CompilerIrValue
  (match args
    [(Nil) (Unit)]
    [(One a) a]
    [(Two two)
      (if (= i 0)
        two.first
        two.second)]
    [(Array values) (array-ref values i)]
    [(Sret sret) (array-ref sret.values i)]))

;; The runtime routines with a meaning of their own, by link name: the op, or
;; the kind of an abort as -1 - kind, or -100 for an ordinary call.
(define (runtime-op [name : (& str)]) : i64
  (match name
    [(or "tl_alloc" "tl_alloc_tail") op-heap]
    ["tl_array_zero" op-zero]
    ["tl_mem_fill8" op-fill8]
    [(or "tl_memcpy" "tl_memcpy_fresh") op-move]
    ["tl_mem_copy_fwd" op-copy1]
    ["tl_mem_copy8_fwd" op-copy8]
    ["tl_str_view" op-view]
    [(or "tl_region_mark" "tl_region_reset") op-skip]
    ["tl_oob_abort" (- -1 trap-bounds)]
    ["tl_div_abort" (- -1 trap-div)]
    ["tl_shift_abort" (- -1 trap-shift)]
    [_ -100]))

(define (link-name [x : (& Exec)] [name : i64]) : String
  (ir.compiler-ir-symbol-text (imap.get-value-or (& x.links) name name)))

;; op-call: operands are the callee when it is a value, then the arguments;
;; extras are the symbol, the callee's index or -1, the output argument or -1,
;; then the type of each argument.
(define (call!
  [x : (&mut Exec)]
  [dst : i64]
  [name : i64]
  [callee : (& ir.CompilerIrValue)]
  [args : (& ir.CompilerIrCallArgs)]
  [ty : i64]
  [signature : i64]) : unit
  (let
    [n (ir.compiler-ir-call-args-count args)]
    [index (imap.get-value-or (& x.callee-index) name -1)]
    [special
      (if (and (>= name 0) (or (< index 0) (not (has-body? x index))))
        (runtime-op (& (link-name x name)))
        -100)]
    (cond
      [(> n 60)
        (unsupported! x dst "many arguments")
        (return unit)]
      [(and (< special 0) (> special -100))
        (record! x op-trap -1 0 0)
        (put! x (- -1 special))
        (return unit)]
      [(>= special 0) (record! x special dst ty n)]
      [else
        (record! x op-call dst ty (+ n 1))
        (operand! x callee 8)])
    (for [i (iterator.range 0 n)]
      (let
        [arg (call-arg args i)]
        (operand! x (& arg) (parameter-type x index signature i))))
    (when
      (< special 0)
      (put! x name)
      (put! x index)
      (put!
        x
        (match args
          [(Sret sret) sret.index]
          [_ -1]))
      (for [i (iterator.range 0 n)]
        (put! x (parameter-type x index signature i))))))

;; Argument `i` of a known callee, or of an indirect call's signature.
(define (parameter-type
  [x : (& Exec)]
  [index : i64]
  [signature : i64]
  [i : i64]) : i64
  (cond
    [(>= index 0)
      (if (< i (array-length (array-ref x.callees index).params))
        (array-ref (array-ref x.callees index).params i)
        0)]
    [(< signature 0) 0]
    [else (listed-type x signature i)]))

(define (has-body? [x : (& Exec)] [index : i64]) : bool
  (contains-form? x (array-ref x.callees index).name))

(define (contains-form? [x : (& Exec)] [name : i64]) : bool
  (imap.contains? (& x.form-index) name))

(define (listed-type [x : (& Exec)] [list : i64] [i : i64]) : i64
  (if (< i (ast.ast-type-list-store-len x.bases list))
    (type-code
      x
      (&
        (ast.ast-type-segment-bases-get
          x.bases
          (ast.ast-type-list-store-get x.bases list i))))
    0))

(define (parameter-list [ty : (& ast.AstType)]) : i64
  (match ty
    [(Func params _) params]
    [_ -1]))

(define (float-cast? [from : i64] [to : i64]) : bool
  (and (!= from to) (or (has? from t-float) (has? to t-float))))

(define (instruction!
  [x : (&mut Exec)]
  [instr : (& ir.CompilerIrInstr)]
  [vars : i64]) : unit
  (match instr
    [(Mov dst value ty) (one! x op-copy dst (type-code x (& ty)) (& value))]
    [(Alloc dst ty) (record! x op-alloc dst (type-code x (& ty)) 0)]
    [(AddrOf dst src _)
      (record! x op-addr dst (+ 8 t-ptr) 0)
      (put! x src)]
    ;; extra: the element size
    [(Gep dst base offset ty)
      (two! x op-gep dst (+ 8 t-ptr) (& base) (& offset))
      (put! x (width (type-code x (& (ir.ir-type-unpack ty)))))]
    [(Load dst source ty) (one! x op-load dst (type-code x (& ty)) (& source))]
    ;; extra: the source type
    [(or (Cast dst value from to) (Bitcast dst value from to))
      (let
        [from (type-code x (& (ir.ir-type-unpack from)))]
        [to (type-code x (& (ir.ir-type-unpack to)))]
        (if (and
          (float-cast? from to)
          (match instr
            [(Cast _ _ _ _) true]
            [_ false]))
          (unsupported! x dst "float cast")
          (begin
            (one! x op-cast dst to (& value))
            (put! x from))))]
    ;; extra: for a shift the type of its count, else 1 when a guard proved it
    [(BinOp dst op a b ty)
      (let
        [ty (type-code x (& (ir.ir-type-unpack ty)))]
        [code (binary-op (& op))]
        (if (or (has? ty t-float) (> (width ty) 8))
          (unsupported! x dst "float arithmetic")
          (begin
            (record! x code dst ty 2)
            (operand! x (& a) ty)
            (operand! x (& b) ty)
            (when
              (>= code op-eq)
              (set! (array-ref x.var-types dst) (+ 1 t-bool)))
            (put!
              x
              (match op
                [(or (SafeDiv) (SafeMod)) 1]
                [_
                  (type-code
                    x
                    (& (ir.compiler-ir-binop-shift-count-type (& op))))])))))]
    [(UnOp dst op value ty)
      (let
        [ty (type-code x (& ty))]
        (if (has? ty t-float)
          (unsupported! x dst "float arithmetic")
          (match op
            [(Neg) (one! x op-neg dst ty (& value))]
            [(Not) (one! x op-not dst ty (& value))]
            [(BitNot) (one! x op-bit-not dst ty (& value))]
            [(BitLength) (one! x op-bit-length dst ty (& value))]
            [(Sqrt) (unsupported! x dst "float arithmetic")])))]
    ;; extra: which of the program's three entry values
    [(EntryArgc dst)
      (record! x op-input dst (+ 8 t-signed) 0)
      (put! x 0)]
    [(EntryArgv dst)
      (record! x op-input dst (+ 8 t-ptr) 0)
      (put! x 1)]
    [(EntryEnvp dst)
      (record! x op-input dst (+ 8 t-ptr) 0)
      (put! x 2)]
    [(Syscall dst args) (call! x dst -1 (& (Unit)) args (+ 8 t-signed) -1)]
    [(Call dst name args ty)
      (call!
        x
        dst
        name
        (& (Unit))
        args
        (type-code x (& (ir.ir-type-unpack ty)))
        -1)]
    ;; extras: the block of each input
    [(Phi dst inputs ty)
      (let
        [n (cast inputs.len : i64)]
        [ty (type-code x (& ty))]
        (record! x op-phi dst ty n)
        (for [i (iterator.range 0 n)]
          (let
            [input (ir.compiler-ir-phi-input-seq-ref (& inputs) i)]
            (operand! x (& input.value) ty)))
        (for [i (iterator.range 0 n)]
          (label! x (ir.compiler-ir-phi-input-seq-ref (& inputs) i).label)))]
    [(Pack dst values ty)
      (if (!= values.len 2)
        (unsupported! x dst "wide pack")
        (two!
          x
          op-pack
          dst
          (+ 16 (bit-and (type-code x (& ty)) (+ t-ptr (+ t-pair t-nominal))))
          (& (array-ref values.slots 0))
          (& (array-ref values.slots 1))))]
    ;; extra: which word
    [(Word dst value index ty)
      (one! x op-word dst (type-code x (& ty)) (& value))
      (put! x index)]
    [(or (StoreOwned pointer value ty) (StorePtr pointer value ty))
      (two! x op-store -1 (type-code x (& ty)) (& pointer) (& value))]
    [(CopyBytes dst src n)
      (two! x op-copy-bytes -1 0 (& dst) (& src))
      (put! x n)]
    [(BoundsCheck index length _) (two! x op-check -1 0 (& index) (& length))]
    [(TailCall name args ty)
      (call! x vars name (& (Unit)) args (type-code x (& ty)) -1)
      (one! x op-return -1 (type-code x (& ty)) (& (Var vars)))]
    [(TailCallIndirect callee args ty)
      (let
        [signature (ir.ir-type-unpack ty)]
        [result (type-code x (& (ir.compiler-ir-signature-result signature)))]
        (call! x vars -2 (& callee) args result (parameter-list (& signature)))
        (one! x op-return -1 result (& (Var vars))))]
    ;; extra: the global
    [(Store name value ty)
      (one! x op-store-cell -1 (type-code x (& ty)) (& value))
      (put! x (global! x name))]
    [(Jump label)
      (record! x op-jump -1 0 0)
      (label! x label)]
    [(or (Branch condition yes no) (TotalEnumBranch condition yes no))
      (one! x op-branch -1 (+ 1 t-bool) (& condition))
      (label! x yes)
      (label! x no)]
    [(Return value)
      (let
        [ty (array-ref x.var-types vars)]
        (match value
          [(No) (one! x op-return -1 0 (& (Unit)))]
          [(Some v) (one! x op-return -1 ty (& v))]))]
    [(Switch value _ cases default) (switch! x (& value) default (& cases) 0)]
    ;; Until the default is the abort block, the last enum case takes it.
    [(TotalEnumSwitch value _ cases default trap)
      (switch!
        x
        (& value)
        default
        (& cases)
        (if (< trap 0)
          0
          1))]
    [(Select payload)
      (if (= payload.lanes 0)
        (let
          [ty (type-code x (& payload.ty))]
          (record! x op-select payload.dst ty 3)
          (operand! x (& payload.mask) (+ 1 t-bool))
          (operand! x (& payload.on-true) ty)
          (operand! x (& payload.on-false) ty))
        (unsupported! x payload.dst "vector"))]
    [(CallIndirect payload)
      (call!
        x
        payload.dst
        -2
        (& payload.callee)
        (& payload.args)
        (type-code x (& payload.ty))
        (parameter-list (& payload.signature)))]
    [(CallIndirectC payload)
      (call!
        x
        payload.dst
        -2
        (& payload.callee)
        (& payload.args)
        (type-code x (& payload.ty))
        -1)]
    [(or (CallCAbiStoreResult _) (CallIndirectCAbiStoreResult _))
      (unsupported! x -1 "C aggregate result")]
    [(or (CpuId dst _ _ _) (Xgetbv dst _)) (unsupported! x dst "cpu probe")]
    [(or (LaneId dst _ _) (Splat dst _ _ _) (VectorReduce dst _ _ _ _)
         (MaskBinOp dst _ _ _ _) (MaskNot dst _ _) (MaskReduce dst _ _ _)
         (VectorLoad dst _ _ _ _) (TailMask dst _ _ _))
      (unsupported! x dst "vector")]
    [(FloatMulAdd payload) (unsupported! x payload.dst "float arithmetic")]
    [(or (VectorStore _) (PredicatedStore _) (VectorBinOp _) (VectorUnOp _)
         (VectorPrefix _) (VectorCompare _) (PredicatedLoad _) (GatherLoad _)
         (VectorShuffle _) (SpmdCall _))
      (unsupported! x -1 "vector")]))

;; extras: whether the cases are all values an enum has, the default, the
;; number of cases, then value and label of each.
(define (switch!
  [x : (&mut Exec)]
  [value : (& ir.CompilerIrValue)]
  [default : i64]
  [cases : (& ir.CompilerIrSwitchCaseSeq)]
  [total : i64]) : unit
  (one! x op-switch -1 0 value)
  (put! x total)
  (label! x default)
  (put! x cases.len)
  (for [i (iterator.range 0 cases.len)]
    (match (ir.compiler-ir-switch-case-seq-borrow cases i)
      [(Case v label)
        (put! x v)
        (label! x label)])))

;; Leaves the function's flat code in `buf`, and its var types and homes. The
;; var past the last one holds a tail call's result.
(define (decode! [x : (&mut Exec)] [func : (& ir.CompilerIrFunction)]) : unit
  (match func
    [(Function _ params ret vars blocks _ _)
      (let
        [starts : imap.Map (imap.new)]
        (when
          (<= (array-length x.var-types) vars)
          (set! x.var-types (words (* 2 (+ vars 1))))
          (set! x.homes (words (* 2 (+ vars 1)))))
        (for [var (iterator.range 0 vars)]
          (set! (array-ref x.var-types var) 0)
          (set! (array-ref x.homes var) 0))
        (set! (array-ref x.var-types vars) (type-code x (& ret)))
        (set! x.len 0)
        (set! x.open -1)
        (set! x.fix-count 0)
        (set! x.const-count 0)
        (for [i (iterator.range 0 params.len)]
          (match (ir.compiler-ir-param-seq-borrow (& params) i)
            [(Param _ ty var)
              (set! (array-ref x.var-types var) (type-code x (& ty)))]))
        (for [block (ir.compiler-ir-block-list-view (& blocks))]
          (match block
            [(Block label instrs)
              (imap.insert-ref! (&mut starts) label x.len)
              (record! x op-block -1 0 0)
              (for [i (iterator.range 0 instrs.len)]
                (let
                  [instr (& (array-ref instrs.slots i))]
                  (match instr
                    [(AddrOf _ src storage)
                      (set!
                        (array-ref x.homes src)
                        (larger
                          (array-ref x.homes src)
                          (* 8 (larger storage 1))))]
                    [_ unit])
                  (instruction! x instr vars)))]))
        (when (>= x.open 0) (set! (array-ref x.buf (+ x.open 1)) x.len))
        (for [i (iterator.range 0 x.fix-count)]
          (let
            [at (array-ref x.fixes i)]
            (set!
              (array-ref x.buf at)
              (imap.get-value-or (& starts) (array-ref x.buf at) -1))))
        (for [var (iterator.range 0 vars)]
          (when
            (and
              (> (array-ref x.homes var) 0)
              (> (width (array-ref x.var-types var)) (array-ref x.homes var)))
            (set! (array-ref x.homes var) 16))))]))

(define (larger [a : i64] [b : i64]) : i64
  (if (> a b)
    a
    b))

(define (first-words [from : (& (__tl_dyn-array i64))] [n : i64]) : (__tl_dyn-array
    i64)
  (let
    [out (words n)]
    (for [i (iterator.range 0 n)]
      (set! (array-ref out i) (array-ref from i)))
    out))

;; The function `decode!` just read, as a form that can be kept.
;; The parameter that points at the memory for the result, or -1.
(define (output-index [abi : (& ir.CompilerIrFunctionAbi)]) : i64
  (match abi
    [(ReturnStorage storage) storage.index]
    [_ -1]))

(define (form [x : (& Exec)] [func : (& ir.CompilerIrFunction)] [pass : String]) : ExecFn
  (match func
    [(Function name params _ vars _ abi _)
      (let
        [list (words (* 2 params.len))]
        [output (output-index (& abi))]
        (for [i (iterator.range 0 params.len)]
          (match (ir.compiler-ir-param-seq-borrow (& params) i)
            [(Param _ _ var)
              (set! (array-ref list (* 2 i)) var)
              (set!
                (array-ref list (+ (* 2 i) 1))
                (if (= i output)
                  (+ 8 (+ t-ptr t-output))
                  (array-ref x.var-types var)))]))
        (ExecFn
          name
          (+ vars 1)
          (array-ref x.var-types vars)
          pass
          (first-words (& x.buf) x.len)
          list
          (first-words (& x.var-types) (+ vars 1))
          (first-words (& x.homes) (+ vars 1))
          (first-words (& x.consts) x.const-count)))]))

;; --- what a call can do -----------------------------------------------------
(define (operand-root
  [x : (& Exec)]
  [f : (& ExecFn)]
  [roots : (& (__tl_dyn-array i64))]
  [at : i64]) : i64
  (let
    [v (array-ref f.code (+ at 1))]
    (cond
      [(= (array-ref f.code at) k-var) (array-ref roots (* 2 v))]
      [(and
          (= (array-ref f.code at) k-const)
          (and
            (live-slot? x (address-slot v))
            (global-slot? x (address-slot v))))
        (- -10 (address-slot v))]
      [else 0])))

(define (operand-offset
  [f : (& ExecFn)]
  [roots : (& (__tl_dyn-array i64))]
  [at : i64]) : i64
  (let
    [v (array-ref f.code (+ at 1))]
    (if (= (array-ref f.code at) k-var)
      (array-ref roots (+ (* 2 v) 1))
      (address-offset v))))

(define (global-slot? [x : (& Exec)] [slot : i64]) : bool
  (and
    (!= (array-ref x.obj-name slot) 0)
    (!= (array-ref x.obj-kind slot) obj-function)))

;; Merge a root into what is known of `var`: another root is no root, another
;; offset of the same root is an unknown offset.
(define (note-root!
  [roots : (&mut (__tl_dyn-array i64))]
  [var : i64]
  [root : i64]
  [offset : i64]) : unit
  (let
    [at (* 2 var)]
    [old (array-ref roots at)]
    (cond
      [(= root 0) unit]
      [(= old 0)
        (set! (array-ref roots at) root)
        (set! (array-ref roots (+ at 1)) offset)]
      [(!= old root) (set! (array-ref roots at) root-local)]
      [(!= (array-ref roots (+ at 1)) offset)
        (set! (array-ref roots (+ at 1)) no-offset)]
      [else unit])))

(define (add-effect!
  [callee : (&mut ExecCallee)]
  [write : i64]
  [root : i64]
  [offset : i64]
  [size : i64]) : bool
  (when (= root root-local) (return false))
  (when
    (= root 0)
    (let
      [new? (and (= write 1) (not callee.event))]
      (when new? (set! callee.event true))
      (return new?)))
  (for [i (iterator.range 0 callee.effect-count)]
    (when
      (and
        (= (array-ref callee.effects (* 4 i)) write)
        (= (array-ref callee.effects (+ (* 4 i) 1)) root)
        (= (array-ref callee.effects (+ (* 4 i) 2)) offset)
        (= (array-ref callee.effects (+ (* 4 i) 3)) size))
      (return false)))
  (when (= write 1) (set! callee.event true))
  (let
    [at (* 4 callee.effect-count)]
    (when
      (>= at (array-length callee.effects))
      (let
        [new? (not callee.event)]
        (set! callee.event true)
        (return new?)))
    (set! (array-ref callee.effects at) write)
    (set! (array-ref callee.effects (+ at 1)) root)
    (set! (array-ref callee.effects (+ at 2)) offset)
    (set! (array-ref callee.effects (+ at 3)) size)
    (+= callee.effect-count 1)
    true))

(define (joined-offset [a : i64] [b : i64]) : i64
  (if (or (< a 0) (< b 0))
    no-offset
    (+ a b)))

;; One round over function `index`; whether its summary grew.
(define (scan! [x : (&mut Exec)] [index : i64]) : bool
  (let
    [f (& (array-ref x.forms index))]
    [roots (words (* 2 f.vars))]
    [own (replace! (array-ref x.callees index) (callee-new f.name f.ret))]
    [changed? : bool false]
    (set! own.ret-root 0)
    (for [i (iterator.range 0 (/ (array-length f.params) 2))]
      (set! (array-ref roots (* 2 (array-ref f.params (* 2 i)))) (+ i 1)))
    (for [round (iterator.range 0 3)]
      (let
        [last? (= round 2)]
        [pc : i64 0]
        (while (< pc (array-length f.code))
          (let
            [op (array-ref f.code pc)]
            [dst (array-ref f.code (+ pc 2))]
            [w (width (array-ref f.code (+ pc 3)))]
            [n (array-ref f.code (+ pc 4))]
            [o (+ pc 5)]
            [e (+ o (* 2 n))]
            [root
              (if (> n 0)
                (operand-root x f (& roots) o)
                0)]
            [offset
              (if (> n 0)
                (operand-offset f (& roots) o)
                0)]
            (when
              last?
              (for [i (iterator.range 0 n)]
                (when
                  (= (array-ref f.code (+ o (* 2 i))) k-cell)
                  (when
                    (add-effect!
                      (&mut own)
                      0
                      (- -10 (array-ref f.code (+ (+ o (* 2 i)) 1)))
                      0
                      -1)
                    (set! changed? true)))))
            (cond
              [(or (= op op-copy) (= op op-cast))
                (note-root! (&mut roots) dst root offset)]
              [(or (= op op-addr) (= op op-heap))
                (when (= op op-heap) (set! own.allocates true))
                (note-root! (&mut roots) dst root-local 0)]
              [(= op op-gep)
                (note-root!
                  (&mut roots)
                  dst
                  root
                  (if (= (array-ref f.code (+ o 2)) k-const)
                    (joined-offset
                      offset
                      (* (array-ref f.code e) (array-ref f.code (+ o 3))))
                    no-offset))]
              [(or (= op op-phi) (or (= op op-select) (= op op-pack)))
                (for [i (iterator.range 0 n)]
                  (let
                    [at (+ o (* 2 i))]
                    (note-root!
                      (&mut roots)
                      dst
                      (operand-root x f (& roots) at)
                      (operand-offset f (& roots) at))))]
              [(and (= op op-word) (= (array-ref f.code e) 0))
                (note-root! (&mut roots) dst root offset)]
              [(= op op-call)
                (when
                  (scan-call! x f (&mut own) (&mut roots) pc last?)
                  (set! changed? true))]
              [(not last?) unit]
              [(= op op-load)
                (when
                  (and (!= root 0) (add-effect! (&mut own) 0 root offset w))
                  (set! changed? true))]
              [(= op op-store)
                (when
                  (add-effect! (&mut own) 1 root offset w)
                  (set! changed? true))]
              [(= op op-store-cell)
                (when
                  (add-effect! (&mut own) 1 (- -10 (array-ref f.code e)) 0 w)
                  (set! changed? true))]
              [(or (= op op-copy-bytes) (and (>= op op-zero) (<= op op-copy8)))
                (let
                  [size
                    (if (= op op-copy-bytes)
                      (array-ref f.code e)
                      -1)]
                  [from (operand-root x f (& roots) (+ o 2))]
                  (when
                    (add-effect! (&mut own) 1 root offset size)
                    (set! changed? true))
                  (when
                    (and (!= op op-zero) (and (!= op op-fill8) (!= from 0)))
                    (when
                      (add-effect!
                        (&mut own)
                        0
                        from
                        (operand-offset f (& roots) (+ o 2))
                        size)
                      (set! changed? true))))]
              [(= op op-unsupported)
                (unless own.event (set! changed? true))
                (set! own.event true)]
              [(= op op-return) (note-result! (&mut own) root offset)]
              [else unit])
            (set! pc (array-ref f.code (+ pc 1)))))))
    (set! (array-ref x.callees index) own)
    changed?))

(define (note-result! [own : (&mut ExecCallee)] [root : i64] [offset : i64]) : unit
  (let
    [root
      (if (or (= root 0) (= root root-local))
        -2
        root)]
    (cond
      [(= own.ret-root 0)
        (set! own.ret-root root)
        (set! own.ret-offset offset)]
      [(or (!= own.ret-root root) (and (!= root -2) (!= own.ret-offset offset)))
        (set! own.ret-root -1)]
      [else unit])
    (when
      (and (!= own.ret-root -2) (< own.ret-offset 0))
      (set! own.ret-root -1))))

(define (import-effects!
  [x : (& Exec)]
  [f : (& ExecFn)]
  [own : (&mut ExecCallee)]
  [roots : (& (__tl_dyn-array i64))]
  [args : i64]
  [n : i64]
  [callee : (& ExecCallee)]) : bool
  (let
    [changed? : bool
      (or
        (and callee.allocates (not own.allocates))
        (and callee.event (not own.event)))]
    (when callee.allocates (set! own.allocates true))
    (when callee.event (set! own.event true))
    (for [i (iterator.range 0 callee.effect-count)]
      (let
        [write (array-ref callee.effects (* 4 i))]
        [root (array-ref callee.effects (+ (* 4 i) 1))]
        [offset (array-ref callee.effects (+ (* 4 i) 2))]
        [size (array-ref callee.effects (+ (* 4 i) 3))]
        [at (+ args (* 2 (- root 1)))]
        (when
          (cond
            [(< root 0) (add-effect! own write root offset size)]
            [(> root n) false]
            [(and (= write 0) (= (operand-root x f roots at) 0)) false]
            [else
              (add-effect!
                own
                write
                (operand-root x f roots at)
                (joined-offset (operand-offset f roots at) offset)
                size)])
          (set! changed? true))))
    changed?))

(define (scan-call!
  [x : (& Exec)]
  [f : (& ExecFn)]
  [own : (&mut ExecCallee)]
  [roots : (&mut (__tl_dyn-array i64))]
  [pc : i64]
  [last? : bool]) : bool
  (let
    [n (- (array-ref f.code (+ pc 4)) 1)]
    [args (+ pc 7)]
    [e (+ args (* 2 n))]
    [dst (array-ref f.code (+ pc 2))]
    [index (array-ref f.code (+ e 1))]
    [sret (array-ref f.code (+ e 2))]
    [changed? : bool false]
    [known? (and (>= index 0) (has-body? x index))]
    (when
      (>= sret 0)
      (note-root! roots dst (operand-root x f roots (+ args (* 2 sret))) 0))
    (when
      known?
      (let
        [ret-root (array-ref x.callees index).ret-root]
        [at (+ args (* 2 (- ret-root 1)))]
        (when
          (and (> ret-root 0) (<= ret-root n))
          (note-root!
            roots
            dst
            (operand-root x f roots at)
            (joined-offset
              (operand-offset f roots at)
              (array-ref x.callees index).ret-offset)))))
    (unless last? (return false))
    (when
      known?
      (return
        (import-effects! x f own roots args n (& (array-ref x.callees index)))))
    ;; Code without a body can read and write what its arguments point at.
    (unless own.event (set! changed? true))
    (set! own.event true)
    (for [i (iterator.range 0 n)]
      (let
        [root (operand-root x f roots (+ args (* 2 i)))]
        [offset (operand-offset f roots (+ args (* 2 i)))]
        (when
          (!= root 0)
          (when (add-effect! own 0 root offset -1) (set! changed? true))
          (when
            (has? (array-ref f.code (+ (+ e 3) i)) t-mut)
            (when (add-effect! own 1 root offset -1) (set! changed? true))))))
    changed?))

(define (callee-new [name : i64] [ret : i64]) : ExecCallee
  (ExecCallee name ret (words 0) -1 false false false 0 0 (words 192) 0))

;; --- running ----------------------------------------------------------------
;; The operand at `at`; its second word and mask are left in `rhi` and `rmask`.
(define (raw-value! [x : (&mut Exec)] [f : (& ExecFn)] [at : i64]) : i64
  (let
    [kind (array-ref f.code at)]
    [v (array-ref f.code (+ at 1))]
    (set! x.rhi 0)
    (set! x.rmask 255)
    (cond
      [(= kind k-const) v]
      [(= kind k-var)
        (let
          [home (array-ref x.home v)]
          (if (= home 0)
            (begin
              (set! x.rhi (array-ref x.hi v))
              (set! x.rmask (array-ref x.mask v))
              (array-ref x.lo v))
            (load! x home 255 (word-type (array-ref f.types v)))))]
      [(= kind k-cell) (load! x (slot-address v) 255 (array-ref x.obj-type v))]
      [else
        (set! x.rhi (array-ref x.obj-size v))
        (set! x.rmask 65535)
        (slot-address v)])))

(define (word-type [ty : i64]) : i64
  (if (= (width ty) 0)
    8
    ty))

(define (value! [x : (&mut Exec)] [f : (& ExecFn)] [at : i64]) : i64
  (let
    [v (raw-value! x f at)]
    (resolved! x v)))

(define (typed! [x : (&mut Exec)] [f : (& ExecFn)] [at : i64] [ty : i64]) : i64
  (let
    [v (raw-value! x f at)]
    (norm (used-as! x v ty) ty)))

(define (define!
  [x : (&mut Exec)]
  [var : i64]
  [ty : i64]
  [v : i64]
  [hi : i64]
  [mask : i64]) : unit
  (when
    (>= var 0)
    (let
      [home (array-ref x.home var)]
      (if (= home 0)
        (begin
          (set! (array-ref x.lo var) v)
          (set! (array-ref x.hi var) hi)
          (set! (array-ref x.mask var) mask))
        (store!
          x
          home
          255
          (if (> (width ty) 8)
            ty
            8)
          v
          hi
          mask)))))

;; The mask of `a and b`: a zero byte decides the result alone. For `or`, pass
;; the complements.
(define (and-mask [a : i64] [am : i64] [b : i64] [bm : i64]) : i64
  (let
    [out : i64 (bit-and am bm)]
    (unless
      (= out 255)
      (for [i (iterator.range 0 8)]
        (when
          (or
            (and (has? am (shl 1 i)) (= (bit-and (ushr a (* 8 i)) 255) 0))
            (and (has? bm (shl 1 i)) (= (bit-and (ushr b (* 8 i)) 255) 0)))
          (set! out (bit-or out (shl 1 i))))))
    out))

(define (below? [a : i64] [b : i64] [ty : i64]) : bool
  (if (has? ty t-signed)
    (< a b)
    (< (cast a : u64) (cast b : u64))))

(define (truth [b : bool]) : i64
  (if b
    1
    0))

(define (minimum [ty : i64]) : i64
  (shl -1 (- (* 8 (width ty)) 1)))

(define (binary! [x : (&mut Exec)] [f : (& ExecFn)] [pc : i64]) : unit
  (let
    [op (array-ref f.code pc)]
    [dst (array-ref f.code (+ pc 2))]
    [ty (array-ref f.code (+ pc 3))]
    [extra (array-ref f.code (+ pc 9))]
    [shift? (or (= op op-shl) (or (= op op-shr) (= op op-rotr)))]
    [bits (* 8 (width ty))]
    [a (norm (value! x f (+ pc 5)) ty)]
    [am (norm-mask (bit-and x.rmask 255) ty)]
    [b0 (value! x f (+ pc 7))]
    [b
      (norm
        b0
        (if shift?
          extra
          ty))]
    [bm (norm-mask (bit-and x.rmask 255) ty)]
    [mask : i64
      (if (= (bit-and am bm) 255)
        255
        0)]
    [out : i64 0]
    (cond
      [(= op op-add) (set! out (+ a b))]
      [(= op op-sub) (set! out (- a b))]
      [(= op op-mul) (set! out (* a b))]
      [(= op op-and)
        (set! out (bit-and a b))
        (set! mask (and-mask a am b bm))]
      [(= op op-or)
        (set! out (bit-or a b))
        (set! mask (and-mask (bit-not a) am (bit-not b) bm))]
      [(= op op-xor)
        (set! out (bit-xor a b))
        (set! mask (bit-and am bm))]
      [shift?
        (cond
          [(!= bm 255) (fail! x end-undefined 0)]
          [(or (< b 0) (>= b bits)) (fail! x end-trap trap-shift)]
          [(= op op-shl)
            (set! out (shl a b))
            (when
              (= (bit-and b 7) 0)
              (set!
                mask
                (bit-and
                  255
                  (bit-or (shl am (shr b 3)) (- (shl 1 (shr b 3)) 1)))))]
          [(= op op-rotr)
            (set! out (bit-or (ushr a b) (shl a (bit-and (- bits b) 63))))]
          [(has? ty t-signed) (set! out (shr a b))]
          [else
            (set! out (ushr a b))
            (when
              (= (bit-and b 7) 0)
              (set! mask (shr (bit-or am 65280) (shr b 3)))
              (set! mask (bit-and mask 255)))])]
      [(or (= op op-div) (= op op-mod))
        (cond
          [(!= bm 255) (fail! x end-undefined 0)]
          [(or
              (= b 0)
              (and (has? ty t-signed) (and (= b -1) (= a (minimum ty)))))
            (fail!
              x
              (if (= extra 1)
                end-undefined
                end-trap)
              trap-div)]
          [(has? ty t-signed)
            (set!
              out
              (if (= op op-div)
                (/ a b)
                (% a b)))]
          [else
            (set!
              out
              (cast
                (if (= op op-div)
                  (/ (cast a : u64) (cast b : u64))
                  (% (cast a : u64) (cast b : u64)))
                : i64))])]
      [(or (= op op-bit-test-eq) (= op op-bit-test-ne))
        (set! out (truth (= (= (bit-and a b) 0) (= op op-bit-test-eq))))
        (set!
          mask
          (if (= (and-mask a am b bm) 255)
            255
            0))]
      [else
        (set!
          out
          (truth
            (cond
              [(= op op-eq) (= a b)]
              [(= op op-ne) (!= a b)]
              [(= op op-lt) (below? a b ty)]
              [(= op op-le) (not (below? b a ty))]
              [(= op op-gt) (below? b a ty)]
              [else (not (below? a b ty))])))])
    (define! x dst ty (norm out ty) 0 (norm-mask mask ty))))

(define (record-log!
  [x : (&mut Exec)]
  [log : (&mut ExecLog)]
  [tag : i64]
  [key : i64]
  [v : i64]
  [mask : i64]
  [initial : i64]
  [initial-mask : i64]) : unit
  (when
    (>= log.count record-count)
    (fail! x end-unknown (reason! x "log limit"))
    (return unit))
  (let
    [at (* 6 log.count)]
    (set! (array-ref log.records at) tag)
    (set! (array-ref log.records (+ at 1)) key)
    (set! (array-ref log.records (+ at 2)) v)
    (set! (array-ref log.records (+ at 3)) mask)
    (set! (array-ref log.records (+ at 4)) initial)
    (set! (array-ref log.records (+ at 5)) initial-mask)
    (+= log.count 1)))

(define (log-value!
  [x : (&mut Exec)]
  [log : (&mut ExecLog)]
  [tag : i64]
  [key : i64]
  [v : i64]
  [mask : i64]) : unit
  (let
    [seen
      (if (= (bit-and mask 255) 255)
        (canonical! x v)
        v)]
    (record-log! x log tag key seen (bit-and mask 255) 0 0)))

;; Log `n` bytes as the callee will read them.
(define (log-range!
  [x : (&mut Exec)]
  [log : (&mut ExecLog)]
  [key : i64]
  [address : i64]
  [n : i64]) : unit
  (let
    [slot (address-slot address)]
    [at : i64 0]
    (when
      (and
        (live-slot? x slot)
        (<= (+ (address-offset address) n) (array-ref x.obj-size slot)))
      (while (< at n)
        (let
          [part
            (if (< (- n at) 8)
              (- n at)
              8)]
          [v (read! x (+ address at) part)]
          (log-value! x log rec-word (+ key at) v (norm-mask x.rmask part))
          (+= at part))))))

;; Log the words that differ from the object's initial contents, by address.
;; `slot` -1 stands for every input object something can still read.
(define (log-object!
  [x : (&mut Exec)]
  [log : (&mut ExecLog)]
  [slot : i64]
  [from : i64]) : unit
  (let
    [count : i64 0]
    (for [i (iterator.range 0 x.mem-count)]
      (let
        [at (array-ref x.mem-used i)]
        [address (shl (- (array-ref x.mem-key at) 1) 3)]
        [owner (address-slot address)]
        (when
          (and
            (= (array-ref x.mem-gen at) (array-ref x.obj-gen owner))
            (if (< slot 0)
              (and
                (or
                  (= (array-ref x.obj-kind owner) obj-input)
                  (= (array-ref x.obj-kind owner) obj-output))
                (not (unread? x owner)))
              (and (= owner slot) (> (+ (address-offset address) 8) from))))
          (set! (array-ref x.found count) address)
          (+= count 1))))
    (sort! (&mut x.found) count)
    (for [i (iterator.range 0 count)]
      (let
        [address (array-ref x.found i)]
        [raw (initial-word! x address)]
        [initial (resolved! x raw)]
        [initial-mask x.rmask]
        [v (word! x address)]
        [mask x.rmask]
        (unless
          (and (= v initial) (= mask initial-mask))
          (record-log!
            x
            log
            rec-memory
            (canonical! x address)
            (if (= mask 255)
              (canonical! x v)
              v)
            mask
            initial
            initial-mask))))))

(define (sort! [items : (&mut (__tl_dyn-array i64))] [count : i64]) : unit
  (let
    [gap : i64 (/ count 2)]
    (while (> gap 0)
      (for [i (iterator.range gap count)]
        (let
          [item (array-ref items i)]
          [at : i64 i]
          (while (and (>= at gap) (> (array-ref items (- at gap)) item))
            (set! (array-ref items at) (array-ref items (- at gap)))
            (-= at gap))
          (set! (array-ref items at) item)))
      (set! gap (/ gap 2)))))

;; A global no function reads: stores to it may go.
(define (unread? [x : (& Exec)] [slot : i64]) : bool
  (= (array-ref x.obj-canon slot) 1))

;; The contents of the local objects numbered from `from` on, and of those they
;; lead to. After a return the frame is gone and only heap objects matter.
(define (log-escaped!
  [x : (&mut Exec)]
  [log : (&mut ExecLog)]
  [from : i64]
  [heap? : bool]) : unit
  (let
    [i : i64 from]
    (while (and (< i x.canon-count) (= x.fault end-none))
      (let
        [slot (array-ref x.canon i)]
        (unless
          (and heap? (= (array-ref x.obj-type slot) 1))
          (log-object! x log slot 0))
        (+= i 1)))))

(define (argument-type [f : (& ExecFn)] [e : i64] [i : i64]) : i64
  (array-ref f.code (+ (+ e 3) i)))

;; What `size` bytes hold, or everything from `address` on when the size is not
;; known, as one number. An unchanged copy of input memory gives the number that
;; memory itself gives.
(define (contents! [x : (&mut Exec)] [address : i64] [size : i64]) : i64
  (let
    [slot (address-slot address)]
    [source (raw-word! x (bit-and address -8))]
    [input? (has? x.rmask m-input)]
    [sum : i64 0]
    (if (and (> size 0) (<= size 256))
      (for [i (iterator.range 0 size)]
        (when
          (< (+ (address-offset address) i) (array-ref x.obj-size slot))
          (let
            [v (read! x (+ address i) 1)]
            (when (= x.rmask 1) (+= sum (mix v i))))))
      (begin
        (set!
          sum
          (cond
            [input? (mix source (bit-and address 7))]
            [(local-address? x address) 0]
            [else address]))
        (for [i (iterator.range 0 x.mem-count)]
          (let
            [at (array-ref x.mem-used i)]
            [word (shl (- (array-ref x.mem-key at) 1) 3)]
            [from (- word (bit-and address -8))]
            (when
              (and
                (= (address-slot word) slot)
                (and (>= from 0) (written? x at slot)))
              (let
                [raw (raw-word! x word)]
                (unless
                  (and
                    input?
                    (and (has? x.rmask m-input) (= raw (+ source from))))
                  (let
                    [v (resolved! x raw)]
                    (when (= x.rmask 255) (+= sum (mix v from)))))))))))
    sum))

(define (run-call!
  [x : (&mut Exec)]
  [f : (& ExecFn)]
  [pc : i64]
  [log : (&mut ExecLog)]) : unit
  (let
    [n (- (array-ref f.code (+ pc 4)) 1)]
    [e (+ pc (+ 7 (* 2 n)))]
    [dst (array-ref f.code (+ pc 2))]
    [ty (array-ref f.code (+ pc 3))]
    [name : i64 (array-ref f.code e)]
    [index : i64 (array-ref f.code (+ e 1))]
    [marked (array-ref f.code (+ e 2))]
    [target (value! x f (+ pc 5))]
    (when
      (= name -2)
      (when (!= x.rmask 255) (fail! x end-undefined 0))
      (when
        (and
          (live-slot? x (address-slot target))
          (= (array-ref x.obj-kind (address-slot target)) obj-function))
        (set! name (- (array-ref x.obj-name (address-slot target)) 1))
        (set! index (imap.get-value-or (& x.callee-index) name -1))))
    (for [i (iterator.range 0 n)]
      (let
        [ty (argument-type f e i)]
        (set! (array-ref x.args i) (typed! x f (+ pc (+ 7 (* 2 i))) ty))
        (set! (array-ref x.arg-hi i) x.rhi)
        (set!
          (array-ref x.arg-mask i)
          (bit-or (norm-mask (bit-and x.rmask 255) ty) (bit-and x.rmask 65280)))))
    (when (!= x.fault end-none) (return unit))
    (let
      [known? (and (>= index 0) (has-body? x index))]
      [quiet? (and known? (not (array-ref x.callees index).event))]
      [sret
        (if (and (< marked 0) (>= index 0))
          (array-ref x.callees index).output
          marked)]
      [id : i64 (mix 9 name)]
      (if quiet?
        (begin
          (for [i (iterator.range 0 n)]
            (unless
              (or
                (hidden? x index i sret)
                (local-address? x (array-ref x.args i)))
              (set!
                id
                (mix id (mix (array-ref x.args i) (array-ref x.arg-hi i))))))
          (for [i (iterator.range 0 (array-ref x.callees index).effect-count)]
            (match (effect-range x index i n)
              [(Range address size)
                (set! id (mix id (contents! x address size)))]
              [(None) unit]))
          (when
            (array-ref x.callees index).allocates
            (let
              [count (imap.get-value-or (& x.quiet) id 0)]
              (imap.insert-ref! (&mut x.quiet) id (+ count 1))
              (set! id (mix id count)))))
        (begin
          (+= x.events 1)
          (set! id (mix id x.events))
          (record-log! x log rec-call name n 255 0 0)
          (for [i (iterator.range 0 n)]
            (unless
              (hidden? x index i sret)
              (log-value!
                x
                log
                rec-value
                i
                (array-ref x.args i)
                (array-ref x.arg-mask i)))
            (when
              (> (width (argument-type f e i)) 8)
              (log-value!
                x
                log
                rec-value
                i
                (array-ref x.arg-hi i)
                (shr (array-ref x.arg-mask i) 8))))
          (if known?
            (for [write (iterator.range 0 2)]
              (for [i
                (iterator.range 0 (array-ref x.callees index).effect-count)]
                (when
                  (=
                    (array-ref (array-ref x.callees index).effects (* 4 i))
                    write)
                  (match (effect-range x index i n)
                    [(Range address size)
                      (cond
                        [(= write 1)
                          (havoc! x address size (effect-source! x index i id))]
                        [(and (> size 0) (<= size 4096))
                          (log-range! x log (shl i 32) address size)]
                        [else
                          (record-log!
                            x
                            log
                            rec-word
                            (shl i 32)
                            (contents! x address size)
                            255
                            0
                            0)])]
                    [(None) unit]))))
            (opaque-call! x f e n sret (= name -2) log))))
      ;; 60 and 231 are Linux's two exit system calls.
      (when
        (or
          (has? ty t-never)
          (and
            (= name -1)
            (or (= (array-ref x.args 0) 60) (= (array-ref x.args 0) 231))))
        (fail! x end-trap trap-abort)
        (return unit))
      (let
        [root
          (if known?
            (array-ref x.callees index).ret-root
            -2)]
        [v : i64 0]
        (set! x.rhi 0)
        (set! x.rmask 255)
        (cond
          [(>= sret 0) (set! v (array-ref x.args sret))]
          [(and (> root 0) (<= root n))
            (set!
              v
              (+
                (array-ref x.args (- root 1))
                (array-ref x.callees index).ret-offset))]
          [(< root -9)
            (set!
              v
              (+
                (slot-address (- -10 root))
                (array-ref x.callees index).ret-offset))]
          [(= root -1)
            (fail! x end-unknown (reason! x "call returns one of its pointers"))]
          [else (set! v (input-value! x ty id))])
        (define! x dst ty v x.rhi x.rmask)))))

;; Whether the callee cannot tell which address argument `i` is: it returns its
;; result there, or it only reads and writes through it. What it finds there is
;; compared instead.
(define (hidden? [x : (& Exec)] [index : i64] [i : i64] [sret : i64]) : bool
  (when (= i sret) (return true))
  (when (or (< index 0) (not (has-body? x index))) (return false))
  (when (not (live-slot? x (address-slot (array-ref x.args i)))) (return false))
  (let
    [callee (& (array-ref x.callees index))]
    (any? [k (iterator.range 0 callee.effect-count)]
      (= (array-ref callee.effects (+ (* 4 k) 1)) (+ i 1)))))

(defenum ExecRange
  (None)
  (Range i64 i64))

;; The input memory that effect `i` of call `id` leaves behind: what a callee
;; stores depends on neither the caller's addresses nor its layout.
(define (effect-source! [x : (&mut Exec)] [index : i64] [i : i64] [id : i64]) : i64
  (let
    [effects (& (array-ref x.callees index).effects)]
    [root (array-ref effects (+ (* 4 i) 1))]
    [offset (array-ref effects (+ (* 4 i) 2))]
    (+ (pointer! x (mix (mix 14 id) root) false) (larger 0 (bit-and offset -8)))))

;; Where effect `i` of a callee lands for these arguments.
(define (effect-range [x : (& Exec)] [index : i64] [i : i64] [n : i64]) : ExecRange
  (let
    [callee (& (array-ref x.callees index))]
    [root (array-ref callee.effects (+ (* 4 i) 1))]
    [offset (array-ref callee.effects (+ (* 4 i) 2))]
    [size (array-ref callee.effects (+ (* 4 i) 3))]
    [base
      (cond
        [(< root 0) (slot-address (- -10 root))]
        [(<= root n) (array-ref x.args (- root 1))]
        [else 0])]
    [slot (address-slot base)]
    (cond
      [(not (live-slot? x slot)) (None)]
      ;; What the result's memory held before is nobody's business.
      [(and
          (= root (+ callee.output 1))
          (= (array-ref callee.effects (* 4 i)) 0))
        (None)]
      [(!= (array-ref x.obj-kind slot) obj-static)
        (if (< offset 0)
          (Range base -1)
          (if (<
            (+ (address-offset base) (+ offset 1))
            (array-ref x.obj-size slot))
            (Range (+ base offset) size)
            (None)))]
      [else (None)])))

;; A call to code this module cannot see: it reads all its arguments lead to and
;; may write through the mutable ones. Through a function value it can also be
;; any function whose address the program takes.
(define (opaque-call!
  [x : (&mut Exec)]
  [f : (& ExecFn)]
  [e : i64]
  [n : i64]
  [sret : i64]
  [indirect? : bool]
  [log : (&mut ExecLog)]) : unit
  (let
    [first x.canon-count]
    (for [i (iterator.range 0 n)]
      (let
        [v (array-ref x.args i)]
        (when
          (and (!= i sret) (live-slot? x (address-slot v)))
          (log-object! x log (address-slot v) 0))))
    (log-escaped! x log first false)
    (when
      indirect?
      (for [write (iterator.range 0 2)]
        (for [index (iterator.range 0 x.callee-count)]
          (when
            (array-ref x.callees index).address-taken
            (for [i (iterator.range 0 (array-ref x.callees index).effect-count)]
              (let
                [kind (array-ref (array-ref x.callees index).effects (* 4 i))]
                [root
                  (array-ref (array-ref x.callees index).effects (+ (* 4 i) 1))]
                (when
                  (and (= kind write) (< root 0))
                  (if (= write 0)
                    (log-object! x log (- -10 root) 0)
                    (havoc!
                      x
                      (slot-address (- -10 root))
                      -1
                      (pointer! x (mix (mix 15 x.events) root) false))))))))))
    (for [i (iterator.range 0 n)]
      (let
        [ty (argument-type f e i)]
        [v (array-ref x.args i)]
        [size (shr ty 16)]
        (when
          (and (live-slot? x (address-slot v)) (or (= i sret) (has? ty t-mut)))
          (havoc!
            x
            v
            (if (> size 0)
              size
              -1)
            (pointer! x (mix (mix 14 x.events) i) false)))))))

;; The second word of a pair of type `ty`.
(define (length! [x : (&mut Exec)] [f : (& ExecFn)] [at : i64] [ty : i64]) : i64
  (let
    [v (raw-value! x f at)]
    (when (has? x.rmask m-input) (hint! x v (bit-and ty t-pair) true))
    (resolved! x v)))

;; Define a var by a value that is only moved, which may be an input word.
(define (define-as!
  [x : (&mut Exec)]
  [var : i64]
  [ty : i64]
  [v : i64]
  [hi : i64]
  [mask : i64]) : unit
  (set! x.rmask mask)
  (if (and
    (= mask m-input)
    (and (= (bit-and ty (+ t-ptr t-nominal)) 0) (= (width (word-type ty)) 8)))
    (define! x var ty v hi mask)
    (let
      [v (used-as! x v ty)]
      (define! x var ty (norm v ty) hi (norm-mask x.rmask ty)))))

(define (goto [x : (&mut Exec)] [condition : i64] [yes : i64] [no : i64]) : i64
  (when (!= (bit-and x.rmask 1) 1) (fail! x end-undefined 0))
  (if (!= condition 0)
    yes
    no))

;; Run `f` on input `x.seed`.
(define (run! [x : (&mut Exec)] [f : (& ExecFn)] [log : (&mut ExecLog)]) : unit
  (let
    [pc : i64 0]
    [block : i64 0]
    [from : i64 -1]
    [steps : i64 0]
    (for [i (iterator.range 0 x.mem-count)]
      (set! (array-ref x.mem-key (array-ref x.mem-used i)) 0))
    (set! x.mem-count 0)
    (set! x.local-count 0)
    (set! x.canon-count 0)
    (set! x.events 0)
    (set! x.fault end-none)
    (set! x.info 0)
    (+= x.run 1)
    (imap.clear-ref! (&mut x.quiet))
    (set! log.count 0)
    (when
      (< (array-length x.lo) f.vars)
      (set! x.lo (words (* 2 f.vars)))
      (set! x.hi (words (* 2 f.vars)))
      (set! x.mask (words (* 2 f.vars)))
      (set! x.home (words (* 2 f.vars))))
    (for [var (iterator.range 0 f.vars)]
      (set! (array-ref x.mask var) 0)
      (set! (array-ref x.home var) 0)
      (when
        (> (array-ref f.homes var) 0)
        (set! (array-ref x.home var) (local! x (array-ref f.homes var)))
        (set! (array-ref x.obj-type (address-slot (array-ref x.home var))) 1)))
    (for [i (iterator.range 0 (/ (array-length f.params) 2))]
      (let
        [ty (array-ref f.params (+ (* 2 i) 1))]
        [v (input-value! x ty (mix (mix 8 f.name) i))]
        (define! x (array-ref f.params (* 2 i)) ty v x.rhi x.rmask)))
    (while (= x.fault end-none)
      (let
        [op (array-ref f.code pc)]
        [next : i64 (array-ref f.code (+ pc 1))]
        [dst (array-ref f.code (+ pc 2))]
        [ty (array-ref f.code (+ pc 3))]
        [o (+ pc 5)]
        [e (+ o (* 2 (array-ref f.code (+ pc 4))))]
        (+= steps 1)
        (when (> steps step-limit) (fail! x end-steps 0))
        (cond
          [(>= op op-add) (binary! x f pc)]
          [(= op op-copy)
            (let
              [v (raw-value! x f o)]
              (define-as! x dst ty v x.rhi x.rmask))]
          [(= op op-block)
            (set! from block)
            (set! block pc)]
          [(= op op-phi) (set! next (run-phis! x f pc from))]
          [(= op op-jump) (set! next (array-ref f.code e))]
          [(= op op-branch)
            (let
              [v (value! x f o)]
              (set!
                next
                (goto
                  x
                  (bit-and v 255)
                  (array-ref f.code e)
                  (array-ref f.code (+ e 1)))))]
          [(= op op-load)
            (let
              [address (typed! x f o t-ptr)]
              [v (load! x address x.rmask ty)]
              (define! x dst ty v x.rhi x.rmask))]
          [(= op op-store)
            (let
              [address (typed! x f o t-ptr)]
              [amask x.rmask]
              [v (raw-value! x f (+ o 2))]
              (store! x address amask ty v x.rhi x.rmask))]
          [(= op op-gep)
            (let
              [base (typed! x f o t-ptr)]
              [mask x.rmask]
              [index (value! x f (+ o 2))]
              (define!
                x
                dst
                ty
                (+ base (* index (array-ref f.code e)))
                0
                (if (= (bit-and (bit-and mask x.rmask) 255) 255)
                  255
                  0)))]
          [(= op op-check)
            (let
              [index (value! x f o)]
              [mask x.rmask]
              [length (value! x f (+ o 2))]
              (when
                (!= (bit-and (bit-and mask x.rmask) 255) 255)
                (fail! x end-undefined 0))
              (when
                (>= (cast index : u64) (cast length : u64))
                (fail! x end-trap trap-bounds)))]
          [(= op op-return) (run-return! x f o ty log)]
          [(= op op-call)
            (if (self-tail-call? f pc)
              (when (restart! x f pc) (set! next 0))
              (run-call! x f pc log))]
          [(= op op-cast)
            (let
              [from (array-ref f.code e)]
              [v (norm (typed! x f o (bit-and ty t-ptr)) from)]
              [mask x.rmask]
              (define!
                x
                dst
                ty
                (norm v ty)
                (if (> (width ty) 8)
                  x.rhi
                  0)
                (if (> (width ty) 8)
                  mask
                  (norm-mask (norm-mask (bit-and mask 255) from) ty))))]
          [(= op op-pack)
            (let
              [a (typed! x f o (bit-and ty t-ptr))]
              [mask (bit-and x.rmask 255)]
              [b (length! x f (+ o 2) ty)]
              (define! x dst ty a b (bit-or mask (shl (bit-and x.rmask 255) 8))))]
          [(= op op-word)
            (let
              [a (value! x f o)]
              [second? (= (array-ref f.code e) 1)]
              [v
                (if second?
                  x.rhi
                  a)]
              [mask
                (if second?
                  (shr x.rmask 8)
                  (bit-and x.rmask 255))]
              (define! x dst ty (norm v ty) 0 (norm-mask mask ty)))]
          [(= op op-select)
            (let
              [condition (value! x f o)]
              [at (goto x (bit-and condition 255) (+ o 2) (+ o 4))]
              [v (raw-value! x f at)]
              (define-as! x dst ty v x.rhi x.rmask))]
          [(= op op-alloc)
            (let
              [home (array-ref x.home dst)]
              (if (= home 0)
                (set! (array-ref x.mask dst) 0)
                (forget! x (address-slot home))))]
          [(= op op-addr)
            (define! x dst ty (array-ref x.home (array-ref f.code e)) 0 255)]
          [(= op op-store-cell)
            (let
              [v (value! x f o)]
              (store!
                x
                (slot-address (array-ref f.code e))
                255
                ty
                v
                x.rhi
                x.rmask))]
          [(= op op-switch)
            (let
              [v (value! x f o)]
              (when (!= (bit-and x.rmask 255) 255) (fail! x end-undefined 0))
              (set! next -1)
              (for [i (iterator.range 0 (array-ref f.code (+ e 2)))]
                (when
                  (= v (array-ref f.code (+ (+ e 3) (* 2 i))))
                  (set! next (array-ref f.code (+ (+ e 4) (* 2 i))))))
              (when
                (< next 0)
                (set! next (array-ref f.code (+ e 1)))
                (when
                  (= (array-ref f.code e) 1)
                  (fail! x end-unknown (reason! x "input is no enum tag")))))]
          [(= op op-trap) (fail! x end-trap (array-ref f.code e))]
          [(= op op-input)
            (let
              [which (array-ref f.code e)]
              (if (= which 0)
                (define! x dst ty (+ 1 (pick (mix 3 x.seed) 5)) 0 255)
                (define! x dst ty (pointer! x (mix 10 which) false) 0 255)))]
          [(= op op-unsupported) (fail! x end-unknown (array-ref f.code e))]
          [(and (>= op op-not) (<= op op-bit-length))
            (let
              [v (norm (value! x f o) ty)]
              [mask (norm-mask (bit-and x.rmask 255) ty)]
              [out
                (cond
                  [(= op op-neg) (- 0 v)]
                  [(= op op-bit-not) (bit-not v)]
                  [(= op op-not) (truth (= v 0))]
                  [else (bit-length v (has? ty t-signed))])]
              (define!
                x
                dst
                ty
                (norm out ty)
                0
                (if (or (= mask 255) (= op op-bit-not))
                  mask
                  0)))]
          [else (run-memory-routine! x op dst ty (+ pc 5) f)])
        (set! pc next)
        (when
          (and (< pc 0) (= x.fault end-none))
          (fail! x end-unknown (reason! x "jump to a missing block")))))
    (+= x.work steps)
    (set! log.end x.fault)
    (set! log.info x.info)))

;; A call of the function itself whose result it returns. The compiler turns it
;; into a jump, so it runs as one in every version.
(define (self-tail-call? [f : (& ExecFn)] [pc : i64]) : bool
  (let
    [e (+ pc (+ 5 (* 2 (array-ref f.code (+ pc 4)))))]
    [next (array-ref f.code (+ pc 1))]
    (and
      (= (array-ref f.code e) f.name)
      (and
        (= (array-ref f.code next) op-return)
        (or
          (= (width f.ret) 0)
          (and
            (= (array-ref f.code (+ next 5)) k-var)
            (= (array-ref f.code (+ next 6)) (array-ref f.code (+ pc 2)))))))))

(define (restart! [x : (&mut Exec)] [f : (& ExecFn)] [pc : i64]) : bool
  (let
    [n (/ (array-length f.params) 2)]
    (for [i (iterator.range 0 n)]
      (set!
        (array-ref x.args i)
        (typed! x f (+ pc (+ 7 (* 2 i))) (array-ref f.params (+ (* 2 i) 1))))
      (set! (array-ref x.arg-hi i) x.rhi)
      (set! (array-ref x.arg-mask i) x.rmask))
    (for [var (iterator.range 0 f.vars)]
      (set! (array-ref x.mask var) 0)
      (when
        (!= (array-ref x.home var) 0)
        (forget! x (address-slot (array-ref x.home var)))))
    (for [i (iterator.range 0 n)]
      (define!
        x
        (array-ref f.params (* 2 i))
        (array-ref f.params (+ (* 2 i) 1))
        (array-ref x.args i)
        (array-ref x.arg-hi i)
        (array-ref x.arg-mask i)))
    (= x.fault end-none)))

(define (bit-length [v : i64] [signed? : bool]) : i64
  (let
    [left : i64
      (if (and signed? (< v 0))
        0
        v)]
    [n : i64 0]
    (while (!= left 0)
      (set! left (ushr left 1))
      (+= n 1))
    n))

;; All phis of a block read their inputs before any is written.
(define (run-phis!
  [x : (&mut Exec)]
  [f : (& ExecFn)]
  [first : i64]
  [from : i64]) : i64
  (let
    [pc : i64 first]
    [count : i64 0]
    (while (= (array-ref f.code pc) op-phi)
      (let
        [n (array-ref f.code (+ pc 4))]
        [e (+ pc (+ 5 (* 2 n)))]
        (when
          (>= (+ count 4) (array-length x.tmp))
          (fail! x end-unknown (reason! x "too many phis"))
          (return pc))
        (set! (array-ref x.tmp (+ count 2)) 0)
        (for [i (iterator.range 0 n)]
          (when
            (= (array-ref f.code (+ e i)) from)
            (set! (array-ref x.tmp count) (raw-value! x f (+ pc (+ 5 (* 2 i)))))
            (set! (array-ref x.tmp (+ count 1)) x.rhi)
            (set! (array-ref x.tmp (+ count 2)) x.rmask)))
        (+= count 3)
        (set! pc (array-ref f.code (+ pc 1)))))
    (let
      [at : i64 first]
      [i : i64 0]
      (while (< at pc)
        (let
          [ty (array-ref f.code (+ at 3))]
          (define-as!
            x
            (array-ref f.code (+ at 2))
            ty
            (array-ref x.tmp i)
            (array-ref x.tmp (+ i 1))
            (array-ref x.tmp (+ i 2)))
          (+= i 3)
          (set! at (array-ref f.code (+ at 1))))))
    pc))

(define (run-return!
  [x : (&mut Exec)]
  [f : (& ExecFn)]
  [o : i64]
  [ty : i64]
  [log : (&mut ExecLog)]) : unit
  (let
    [v (typed! x f o ty)]
    [hi x.rhi]
    [mask x.rmask]
    (when
      (!= (width ty) 0)
      (log-value! x log rec-return 0 v (norm-mask (bit-and mask 255) ty))
      (when (> (width ty) 8) (log-value! x log rec-return 1 hi (shr mask 8))))
    (log-object! x log -1 0)
    (log-escaped! x log 0 true)
    (fail! x end-return 0)))

(define (run-memory-routine!
  [x : (&mut Exec)]
  [op : i64]
  [dst : i64]
  [ty : i64]
  [o : i64]
  [f : (& ExecFn)]) : unit
  (let
    [n (array-ref f.code (- o 1))]
    [a
      (if (> n 0)
        (typed!
          x
          f
          o
          (if (= op op-heap)
            0
            t-ptr))
        0)]
    [am : i64 x.rmask]
    [b
      (if (> n 1)
        (typed!
          x
          f
          (+ o 2)
          (if (or
            (= op op-move)
            (or (= op op-copy1) (or (= op op-copy8) (= op op-copy-bytes))))
            t-ptr
            0))
        0)]
    [bm : i64 x.rmask]
    [c
      (if (> n 2)
        (value! x f (+ o 4))
        0)]
    [cm x.rmask]
    [out : i64 0]
    (when
      (and (!= op op-skip) (!= (bit-and (bit-and am bm) 255) 255))
      (fail! x end-undefined 0))
    (cond
      [(= op op-heap) (set! out (local! x a))]
      [(= op op-zero) (fill! x a b 0 255)]
      [(= op op-fill8) (fill! x a (* 8 b) c cm)]
      [(= op op-copy-bytes) (copy! x a b (array-ref f.code (+ o 4)) 8 false)]
      [(= op op-move) (copy! x a b c 8 false)]
      [(= op op-copy1) (copy! x a b c 1 true)]
      [(= op op-copy8) (copy! x a b (* 8 c) 8 true)]
      ;; A fresh {data + start, length} pair.
      [(= op op-view)
        (let
          [data (load! x a 255 (+ 8 t-ptr))]
          (set! out (local! x 16))
          (store! x out 255 8 (+ data b) 0 255)
          (store! x (+ out 8) 255 8 c 0 cm))]
      [else unit])
    (define!
      x
      dst
      ty
      (if (or (= op op-move) (= op op-zero))
        a
        out)
      0
      255)))

(define (fill!
  [x : (&mut Exec)]
  [address : i64]
  [n : i64]
  [v : i64]
  [mask : i64]) : unit
  (when
    (> n 65536)
    (fail! x end-unknown (reason! x "large copy"))
    (return unit))
  (when
    (and (> n 0) (access! x address 255 n))
    (for [i (iterator.range 0 (/ n 8))]
      (write! x (+ address (* 8 i)) 8 v mask))
    (when (> (% n 8) 0) (write! x (+ address (- n (% n 8))) (% n 8) v mask))))

;; --- comparing --------------------------------------------------------------
;; Whether the later version may leave `b` where the earlier one left `a`: an
;; undefined byte may become anything, a defined one must stay as it was.
(define (kept? [a : i64] [am : i64] [b : i64] [bm : i64]) : bool
  (for [i (iterator.range 0 8)]
    (when
      (and
        (has? am (shl 1 i))
        (or
          (not (has? bm (shl 1 i)))
          (!= (bit-and (ushr a (* 8 i)) 255) (bit-and (ushr b (* 8 i)) 255))))
      (return false)))
  true)

(define (cell [log : (& ExecLog)] [i : i64] [field : i64]) : i64
  (array-ref log.records (+ (* 6 i) field)))

(numbered verdict-same verdict-alarm verdict-unknown)

(define (fine-end? [end : i64]) : bool
  (or (= end end-return) (= end end-trap)))

(define (alarm!
  [x : (&mut Exec)]
  [a : (& ExecLog)]
  [i : i64]
  [b : (& ExecLog)]
  [j : i64]) : i64
  (set!
    x.last-text
    (str_cat.str-cat (record-text x a i) "|" (record-text x b j)))
  verdict-alarm)

(define (compare! [x : (&mut Exec)] [a : (& ExecLog)] [b : (& ExecLog)]) : i64
  (let
    [i : i64 0]
    [j : i64 0]
    (while (or (< i a.count) (< j b.count))
      (let
        [a-memory? (and (< i a.count) (= (cell a i 0) rec-memory))]
        [b-memory? (and (< j b.count) (= (cell b j 0) rec-memory))]
        ;; A word only one side changed still holds its initial value on the
        ;; other.
        (cond
          [(and a-memory? (or (not b-memory?) (< (cell a i 1) (cell b j 1))))
            (when (and (>= j b.count) (!= b.end end-return)) (break))
            (unless
              (kept? (cell a i 2) (cell a i 3) (cell a i 4) (cell a i 5))
              (return (alarm! x a i b b.count)))
            (+= i 1)]
          [(and b-memory? (or (not a-memory?) (< (cell b j 1) (cell a i 1))))
            (when (and (>= i a.count) (!= a.end end-return)) (break))
            (unless
              (kept? (cell b j 4) (cell b j 5) (cell b j 2) (cell b j 3))
              (return (alarm! x a a.count b j)))
            (+= j 1)]
          [(or (>= i a.count) (>= j b.count)) (break)]
          [(and
            (= (cell a i 0) (cell b j 0))
            (and
              (= (cell a i 1) (cell b j 1))
              (kept? (cell a i 2) (cell a i 3) (cell b j 2) (cell b j 3))))
            (+= i 1)
            (+= j 1)]
          [else (return (alarm! x a i b j))])))
    (let
      [more-a? (< i a.count)]
      [more-b? (< j b.count)]
      [wrong?
        (cond
          [(or
              (= b.end end-unknown)
              (or (= a.end end-unknown) (= a.end end-wild)))
            (return verdict-unknown)]
          ;; After a fault nothing checks, anything goes.
          [(not (or (fine-end? a.end) (= a.end end-steps)))
            (and more-a? (fine-end? b.end))]
          [(= a.end end-steps)
            (unless (and more-a? (fine-end? b.end)) (return verdict-unknown))
            true]
          [(= b.end end-steps)
            (unless more-b? (return verdict-unknown))
            true]
          [else
            (or
              (or more-a? more-b?)
              (or (!= a.end b.end) (and (= a.end end-trap) (!= a.info b.info))))])]
      (if wrong?
        (alarm! x a i b j)
        verdict-same))))

;; --- reporting --------------------------------------------------------------
(define (value-text [x : (& Exec)] [v : i64]) : String
  (let
    [slot (address-slot v)]
    [offset (string.int->string (address-offset v))]
    (cond
      [(and (> slot slot-count) (<= slot (+ slot-count x.canon-count)))
        (str_cat.str-cat
          "local"
          (string.int->string (- slot slot-count))
          "+"
          offset)]
      [(or (< slot 0) (>= slot x.obj-count)) (string.int->string v)]
      [(!= (array-ref x.obj-name slot) 0)
        (str_cat.str-cat
          "@"
          (ir.compiler-ir-symbol-text (- (array-ref x.obj-name slot) 1))
          "+"
          offset)]
      [else (str_cat.str-cat "object" (string.int->string slot) "+" offset)])))

(define (record-text [x : (& Exec)] [log : (& ExecLog)] [i : i64]) : String
  (if (>= i log.count)
    (end-text x log)
    (let
      [tag (cell log i 0)]
      [key (cell log i 1)]
      [value
        (cond
          [(= (cell log i 3) 0) "undefined"]
          [(= (cell log i 3) 255) (value-text x (cell log i 2))]
          [else
            (str_cat.str-cat (value-text x (cell log i 2)) " partly undefined")])]
      (cond
        [(= tag rec-call)
          (str_cat.str-cat "call " (ir.compiler-ir-symbol-text key))]
        [(= tag rec-value)
          (str_cat.str-cat "argument " (string.int->string key) " = " value)]
        [(= tag rec-return) (str_cat.str-cat "return " value)]
        [(= tag rec-word) (str_cat.str-cat "callee reads " value)]
        [else (str_cat.str-cat (value-text x key) " = " value)]))))

(define (end-text [x : (& Exec)] [log : (& ExecLog)]) : String
  (cond
    [(= log.end end-return) "end"]
    [(= log.end end-trap)
      (match log.info
        [0 "trap bounds"]
        [1 "trap division"]
        [2 "trap shift"]
        [_ "trap abort"])]
    [(= log.end end-undefined) "undefined value used"]
    [(= log.end end-bounds) "access outside its object"]
    [(= log.end end-steps) "still running"]
    [else (str_cat.str-cat "stopped: " (& (array-ref x.reasons log.info)))]))

(define (input-text! [x : (&mut Exec)] [f : (& ExecFn)]) : String
  (let
    [text : String (str_cat.str-cat "seed " (string.int->string x.seed))]
    (for [i (iterator.range 0 (/ (array-length f.params) 2))]
      (let
        [ty (array-ref f.params (+ (* 2 i) 1))]
        [v (input-value! x ty (mix (mix 8 f.name) i))]
        (set!
          text
          (str_cat.str-cat
            text
            " %"
            (string.int->string (array-ref f.params (* 2 i)))
            "="
            (value-text x v)
            (if (> (width ty) 8)
              (str_cat.str-cat ":" (string.int->string x.rhi))
              "")))))
    text))

;; Run both versions on every input. The first difference is the finding.
(define (check!
  [x : (&mut Exec)]
  [before : (& ExecFn)]
  [after : (& ExecFn)]
  [a : (&mut ExecLog)]
  [b : (&mut ExecLog)]) : i64
  (let
    [result : i64 verdict-same]
    (small-values! x (& before.consts))
    (+= x.comparisons 1)
    (set! x.work 0)
    (for [seed (iterator.range 0 seed-most)]
      (when (and (>= seed seed-least) (> x.work work-limit)) (break))
      (set! x.seed seed)
      ;; A load can reveal that an input word is a pointer. Then both versions
      ;; start again, so that they agree on the input.
      (for [round (iterator.range 0 8)]
        (set! x.hints-changed false)
        (run! x before a)
        (run! x after b)
        (unless x.hints-changed (break)))
      (+= x.inputs 1)
      (let
        [verdict (compare! x a b)]
        (when
          (= verdict verdict-unknown)
          (+= x.unknown 1)
          (note-unknown! x a b)
          (when (= result verdict-same) (set! result verdict-unknown)))
        (when
          (= verdict verdict-alarm)
          (let
            [found (string.copy (& x.last-text))]
            (set!
              x.last-text
              (str_cat.str-cat (input-text! x before) "|" found)))
          (return verdict-alarm))))
    result))

(define (note-unknown! [x : (&mut Exec)] [a : (& ExecLog)] [b : (& ExecLog)]) : unit
  (let
    [reason
      (cond
        [(or (= a.end end-unknown) (= a.end end-wild)) a.info]
        [(or (= a.end end-steps) (= b.end end-steps)) (reason! x "step limit")]
        [else b.info])]
    (+= (array-ref x.reason-hits reason) 1)))

;; --- the compiler's side ----------------------------------------------------
(define (append-form! [x : (&mut Exec)] [f : ExecFn]) : unit
  (when
    (>= x.form-count (array-length x.forms))
    (let
      [bigger (__tl_make-array ExecFn (+ 64 (* 2 x.form-count)))]
      (for [i (iterator.range 0 x.form-count)]
        (set!
          (array-ref bigger i)
          (replace! (array-ref x.forms i) (form-empty))))
      (set! x.forms bigger)))
  (imap.insert-ref! (&mut x.form-index) f.name x.form-count)
  (set! (array-ref x.forms x.form-count) f)
  (+= x.form-count 1))

(define (form-empty) : ExecFn
  (ExecFn -1 0 0 "" (words 0) (words 0) (words 0) (words 0) (words 0)))

(define (add-callee! [x : (&mut Exec)] [callee : ExecCallee]) : unit
  (imap.insert-ref! (&mut x.callee-index) callee.name x.callee-count)
  (set! (array-ref x.callees x.callee-count) callee)
  (+= x.callee-count 1))

(define (add-global!
  [x : (&mut Exec)]
  [name : i64]
  [ty : (& ast.AstType)]
  [storage : (& ir.CompilerIrGlobalStorage)]
  [value : (& ir.CompilerIrValue)]) : unit
  (let
    [slot (global! x name)]
    [at (slot-address slot)]
    [code (type-code x ty)]
    (set! (array-ref x.obj-kind slot) obj-static)
    (match storage
      [(Word)
        (set! (array-ref x.obj-type slot) code)
        (set! (array-ref x.obj-size slot) (larger 8 (width code)))]
      [(Inline size _)
        (set! (array-ref x.obj-type slot) (+ t-inline-cell code))
        (set! (array-ref x.obj-size slot) size)])
    (match value
      [(RuntimeGlobal _) (set! (array-ref x.obj-kind slot) obj-input)]
      [(StaticArray payload)
        (let
          [text (ir.compiler-ir-payload-text payload)]
          [relocs (ir.compiler-ir-static-data-relocs (& text))]
          [size (ir.compiler-ir-static-data-size (& text))]
          (for [i (iterator.range 0 (array-length relocs))]
            (let
              [text-id
                (add-text! x (string.copy (& (array-ref relocs i).text)))]
              [target
                (object!
                  x
                  (mix (mix 12 name) i)
                  obj-static
                  (string.string-length (& (array-ref relocs i).text)))]
              (set! (array-ref x.obj-text target) text-id)
              (imap.insert-ref!
                (&mut x.fixed)
                (+ at (array-ref relocs i).offset)
                (slot-address target))))
          (set! (array-ref x.obj-size slot) size)
          (set!
            (array-ref x.obj-text slot)
            (add-text! x (string.substring (& text) 0 size))))]
      [_
        (set! x.len 0)
        (operand! x value code)
        (let
          [v (array-ref x.buf 1)]
          [kind (array-ref x.buf 0)]
          (cond
            [(= kind k-const) (imap.insert-ref! (&mut x.fixed) at v)]
            [(= kind k-text)
              (imap.insert-ref! (&mut x.fixed) at (slot-address v))
              (imap.insert-ref!
                (&mut x.fixed)
                (+ at 8)
                (array-ref x.obj-size v))]
            [else (set! (array-ref x.obj-kind slot) obj-input)]))])))

(define (signature-params [x : (& Exec)] [list : i64]) : (__tl_dyn-array i64)
  (let
    [n (ast.ast-type-list-store-len x.bases list)]
    [out (words n)]
    (for [i (iterator.range 0 n)]
      (set! (array-ref out i) (listed-type x list i)))
    out))

;; Take over a whole program: its globals, the bodies the next passes start
;; from, and what every call can do.
(define (program!
  [x : (&mut Exec)]
  [bases : i64]
  [globals : (& ir.CompilerIrGlobalSeq)]
  [functions : (& ir.CompilerIrFunctionSeq)]
  [externs : (& ir.CompilerIrExternSeq)]) : unit
  (set! x.bases bases)
  (set! x.fault end-none)
  (set! x.form-count 0)
  (set! x.callee-count 0)
  (imap.clear-ref! (&mut x.form-index))
  (imap.clear-ref! (&mut x.callee-index))
  (set! x.callees (__tl_make-array ExecCallee (+ functions.len externs.len)))
  (for [i (iterator.range 0 globals.len)]
    (match (& (array-ref globals.slots i))
      [(Global name ty value storage)
        (add-global! x name (& ty) (& storage) (& value))]))
  (for [i (iterator.range 0 functions.len)]
    (match (& (array-ref functions.slots i))
      [(Function name params ret _ _ abi _)
        (let
          [callee (callee-new name (type-code x (& ret)))]
          (set! callee.output (output-index (& abi)))
          (set! callee.params (words params.len))
          (for [p (iterator.range 0 params.len)]
            (match (ir.compiler-ir-param-seq-borrow (& params) p)
              [(Param _ ty _)
                (set! (array-ref callee.params p) (type-code x (& ty)))]))
          (add-callee! x callee)
          (imap.insert-ref! (&mut x.form-index) name i))]))
  (for [i (iterator.range 0 externs.len)]
    (match (& (array-ref externs.slots i))
      [(Extern name _ _ ty _ symbol _ _ result-storage _ storage _)
        (imap.insert-ref! (&mut x.links) name symbol)
        (match ty
          [(Func params result)
            (unless
              (imap.contains? (& x.callee-index) name)
              (let
                [callee (callee-new name (listed-result x result))]
                (set! callee.params (signature-params x params))
                (match result-storage
                  [(Some storage) (set! callee.output storage.index)]
                  [(None) unit])
                (add-callee! x callee)))]
          [_ (add-global! x name (& ty) (& storage) (& (RuntimeGlobal 0)))])]))
  (for [i (iterator.range 0 functions.len)]
    (let
      [func (& (array-ref functions.slots i))]
      (decode! x func)
      (append-form! x (form x func "input"))))
  (for [round (iterator.range 0 12)]
    (let
      [changed? : bool false]
      (for [i (iterator.range 0 x.form-count)]
        (when (scan! x i) (set! changed? true)))
      (unless changed? (break))))
  (note-uses! x))

(define (listed-result [x : (& Exec)] [result : i64]) : i64
  (type-code x (& (ast.ast-type-segment-bases-get x.bases result))))

;; Which globals the program writes, which it reads, and which functions it
;; uses as values.
(define (note-uses! [x : (&mut Exec)]) : unit
  (for [slot (iterator.range 0 x.obj-count)]
    (when (global-slot? x slot) (set! (array-ref x.obj-canon slot) 1)))
  (for [index (iterator.range 0 x.form-count)]
    (for [i (iterator.range 0 (array-ref x.callees index).effect-count)]
      (let
        [write (array-ref (array-ref x.callees index).effects (* 4 i))]
        [root (array-ref (array-ref x.callees index).effects (+ (* 4 i) 1))]
        (when
          (< root 0)
          (if (= write 1)
            (set! (array-ref x.obj-kind (- -10 root)) obj-input)
            (set! (array-ref x.obj-canon (- -10 root)) 0)))))
    (let
      [pc : i64 0]
      (while (< pc (array-length (array-ref x.forms index).code))
        (for [i
          (iterator.range 0 (array-ref (array-ref x.forms index).code (+ pc 4)))]
          (let
            [at (+ pc (+ 5 (* 2 i)))]
            [v (array-ref (array-ref x.forms index).code (+ at 1))]
            (when
              (and
                (= (array-ref (array-ref x.forms index).code at) k-const)
                (live-slot? x (address-slot v)))
              (when
                (= (array-ref x.obj-kind (address-slot v)) obj-function)
                (let
                  [taken
                    (imap.get-value-or
                      (& x.callee-index)
                      (- (array-ref x.obj-name (address-slot v)) 1)
                      -1)]
                  (when
                    (>= taken 0)
                    (set! (array-ref x.callees taken).address-taken true)))))))
        (set! pc (array-ref (array-ref x.forms index).code (+ pc 1)))))))

(define (same-code? [x : (& Exec)] [f : (& ExecFn)]) : bool
  (when (!= x.len (array-length f.code)) (return false))
  (for [i (iterator.range 0 x.len)]
    (when (!= (array-ref x.buf i) (array-ref f.code i)) (return false)))
  (for [var (iterator.range 0 (array-length f.homes))]
    (when (!= (array-ref x.homes var) (array-ref f.homes var)) (return false)))
  true)

;; `func` is what pass `pass` made of the last version shown under that name.
;; An alarm is returned as text, "" stands for none.
(define (pass!
  [x : (&mut Exec)]
  [bases : i64]
  [pass : (& str)]
  [func : (& ir.CompilerIrFunction)]
  [a : (&mut ExecLog)]
  [b : (&mut ExecLog)]) : String
  (let
    [name
      (match func
        [(Function name _ _ _ _ _ _) name])]
    [index (imap.get-value-or (& x.form-index) name -1)]
    (set! x.bases bases)
    (set! x.fault end-none)
    (decode! x func)
    (when
      (< index 0)
      (append-form! x (form x func (string.copy pass)))
      (return ""))
    (imap.insert-ref! (&mut x.seen) name 1)
    (when
      (same-code? x (& (array-ref x.forms index)))
      (set! (array-ref x.forms index).pass (string.copy pass))
      (return ""))
    (let
      [after (form x func (string.copy pass))]
      [before (replace! (array-ref x.forms index) (form-empty))]
      [verdict (check! x (& before) (& after) a b)]
      [text : String ""]
      (when
        (!= verdict verdict-same)
        (imap.insert-ref! (&mut x.partial) name 1))
      (when
        (= verdict verdict-alarm)
        (+= x.alarms 1)
        (set!
          text
          (str_cat.str-cat
            "ir-exec|ALARM|"
            (ir.compiler-ir-symbol-text name)
            "|"
            (& before.pass)
            "|"
            pass
            "|"
            (& x.last-text)
            "\n")))
      (set! (array-ref x.forms index) after)
      text)))

(define (summary-text [x : (& Exec)]) : String
  (let
    [text : String
      (str_cat.str-cat
        "ir-exec|SUMMARY|functions="
        (string.int->string (imap.len (& x.seen)))
        "|fully-run="
        (string.int->string (- (imap.len (& x.seen)) (imap.len (& x.partial))))
        "|comparisons="
        (string.int->string x.comparisons)
        "|inputs="
        (string.int->string x.inputs)
        "|unknown="
        (string.int->string x.unknown)
        "|alarms="
        (string.int->string x.alarms))]
    (for [i (iterator.range 0 x.reason-count)]
      (when
        (> (array-ref x.reason-hits i) 0)
        (set!
          text
          (str_cat.str-cat
            text
            "|"
            (& (array-ref x.reasons i))
            "="
            (string.int->string (array-ref x.reason-hits i))))))
    (str_cat.str-cat text "\n")))

;; The hooks run in this module's own arena, which lives for one program: the
;; optimizer resets its arenas between them.
(defstruct Hook
  ;; 0 not asked yet, 1 off, 2 on, 3 on and only report
  (state i64)
  (arena i64)
  (exec Exec)
  (before ExecLog)
  (after ExecLog))

(define hook : Hook
  (Hook 0 0 (exec-new) (log-new) (log-new)))

(define (enabled?) : bool
  (when
    (= hook.state 0)
    (set!
      hook.state
      (match (env.var-value "TYPELISP_IR_EXEC")
        ["" 1]
        ["report" 3]
        [_ 2])))
  (> hook.state 1))

;; Enter the module's arena; the arena to go back to.
(define (enter!) : i64
  (let
    [home (arena.tl_arena_current)]
    (unsafe
      (when
        (= hook.arena 0)
        (set! hook.arena (arena.tl_arena_make))
        (arena.tl_arena_set hook.arena)
        (set! hook.exec (exec-new)))
      (arena.tl_arena_set hook.arena))
    home))

(define (leave! [home : i64]) : unit
  (unsafe
    (arena.tl_arena_set home)))

(define (hook-program!
  [bases : i64]
  [globals : (& ir.CompilerIrGlobalSeq)]
  [functions : (& ir.CompilerIrFunctionSeq)]
  [externs : (& ir.CompilerIrExternSeq)]
  [representations : (& ir.CompilerIrRepresentationIndex)]) : unit
  (when
    (enabled?)
    (let
      [home (enter!)]
      (set! hook.exec.reps (own-representations representations))
      (program! (&mut hook.exec) bases globals functions externs)
      (leave! home))))

(define (own-representations [from : (& ir.CompilerIrRepresentationIndex)]) : ir.CompilerIrRepresentationIndex
  (let
    [own (ir.compiler-ir-representation-index-empty)]
    (set! own.word-counts (imap.clone-map (& from.word-counts)))
    (set!
      own.class-masks
      (first-words (& from.class-masks) (array-length from.class-masks)))
    own))

(define (hook-pass!
  [bases : i64]
  [pass : (& str)]
  [func : (& ir.CompilerIrFunction)]) : unit
  (when
    (enabled?)
    (let
      [home (enter!)]
      (io.print-error
        (pass!
          (&mut hook.exec)
          bases
          pass
          func
          (&mut hook.before)
          (&mut hook.after)))
      (leave! home))))

;; Ends the compile with exit status 3 when there was an alarm, unless the
;; variable's value is `report`.
(define (hook-finish!) : unit
  (when
    (enabled?)
    (let
      [home (enter!)]
      (io.print-error (summary-text (& hook.exec)))
      (when (and (= hook.state 2) (> hook.exec.alarms 0)) (io.platform-exit 3))
      (leave! home)
      ;; `enter!` makes a new state before anything looks at this one.
      (unsafe
        (arena.tl_arena_destroy hook.arena))
      (set! hook.arena 0))))