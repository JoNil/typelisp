;; compiler_ir_exec.tl - Runs optimizer IR before and after every pass.
;;
;; Diagnostic build only (`--cfg ir-exec`), switched on by the environment
;; variable TYPELISP_IR_EXEC. Each version of a function the optimizer shows to
;; `compiler-opt-debug-observe-function!` is decoded into flat code this module
;; owns, run on generated inputs next to the version before it, and the two logs
;; are compared. A difference names the pass:
;;   ir-exec|ALARM|function|pass before|pass after|input|before|after
;;
;; Build the compiler with `typelisp build src/main.tl --cfg ir-exec`, then
;; compile with TYPELISP_IR_EXEC=1. A compile with an alarm exits with status 3;
;; TYPELISP_IR_EXEC=report only reports, which suits `compile --batch`.
;; Owned by the C436 campaign. Delete it if that ends without a CI gate.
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

;; Bits 16 and up: the pointee's size when it is a scalar, or for a nominal value
;; of one word which type it is.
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

;; Frame homes are below it, what the run allocates is above.
(define heap-base : i64
  114688)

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

;; The limit once an input has shown that the function can go on that long. More
;; inputs then find more than more steps.
(define short-limit : i64
  400)

;; Where the earlier version ended, the later one may take this many times as
;; many steps before it counts as never ending.
(define step-margin : i64
  100)

;; Every pair runs on `seed-least` inputs, and on up to `seed-most` as long as
;; both versions together take fewer than `work-limit` steps.
(define seed-least : i64
  24)
(define seed-most : i64
  200)
(define work-limit : i64
  60000)

;; `obj-canon` of a global: nothing reads it; nothing but its initializer writes
;; it; every number the initializer puts there is known; it is an array, given as
;; {data, length}; and a third word counts at most that length (`settle!`).
(define unread : i64
  1)
(define unwritten : i64
  2)
(define settled : i64
  4)
(define array-cell : i64
  8)
(define counted : i64
  16)

;; `obj-type` of a var's frame home.
(define frame-home : i64
  1)

;; Call names without a symbol.
(define syscall : i64
  -1)
(define indirect : i64
  -2)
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
  (output-bytes i64)
  ;; Writes memory the caller sees, or reaches code without a body.
  (event bool)
  (allocates bool)
  (address-taken bool)
  ;; The place of its result, or -1 when that differs between returns.
  (result i64)
  ;; What each word of a small result is in every run: an address (-2), always
  ;; argument k (k), or neither (-1). For `note-lengths!`.
  (shape (__tl_dyn-array i64))
  ;; [write?, place, size or -1]
  (effects (__tl_dyn-array i64))
  (effect-count i64))

(defstruct ExecLog
  ;; [tag, key, value, mask, initial value, initial mask]
  (records (__tl_dyn-array i64))
  (count i64)
  (end i64)
  (info i64)
  (steps i64))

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
  ;; vars of the function that runs
  (vars i64)
  (obj-kind (__tl_dyn-array i64))
  (obj-size (__tl_dyn-array i64))
  ;; a global's type code, or t-desc for a descriptor
  (obj-type (__tl_dyn-array i64))
  (obj-name (__tl_dyn-array i64))
  (obj-text (__tl_dyn-array i64))
  (obj-gen (__tl_dyn-array i64))
  ;; the input memory a call put into the whole object, and the run it did so
  (obj-source (__tl_dyn-array i64))
  (obj-run (__tl_dyn-array i64))
  ;; a local's number once it is visible
  (obj-canon (__tl_dyn-array i64))
  ;; an array global's lengths in all runs of what writes them (`note-length!`)
  (obj-lengths (__tl_dyn-array i64))
  (canon (__tl_dyn-array i64))
  (canon-count i64)
  (texts (__tl_dyn-array String))
  (text-count i64)
  ;; words of static objects that are not text, and what input words hold
  (fixed imap.Map)
  (hints imap.Map)
  ;; nominal types whose values are addresses
  (handles imap.Map)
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
  (arg-types (__tl_dyn-array i64))
  (found (__tl_dyn-array i64))
  ;; second word and mask of the value a helper just returned
  (rhi i64)
  (rmask i64)
  ;; size of the effect a helper just returned
  (size i64)
  (run i64)
  (seed i64)
  (work i64)
  (limit i64)
  ;; two calls given the same return the same, new memory included
  (measuring? bool)
  (events i64)
  (quiet imap.Map)
  (before ExecLog)
  (log ExecLog)
  (fault i64)
  (info i64)
  ;; report
  (reasons (__tl_dyn-array String))
  (reason-hits (__tl_dyn-array i64))
  (reason-count i64)
  (comparisons i64)
  ;; steps left out, and whether the next one is (`hook-assumption!`)
  (not-judged i64)
  (assumed? bool)
  (inputs i64)
  (unknown i64)
  (alarms i64)
  (seen imap.Map)
  (partial imap.Map)
  (last-text String))

(define (words [n : i64]) : (__tl_dyn-array i64)
  (__tl_make-array i64 n))

;; One state, zero but for the storage of fixed size.
(define (exec-new) : (__tl_dyn-array Exec)
  (let
    [cell (__tl_make-array Exec 1)]
    [x (&mut (array-ref cell 0))]
    (set! x.limit step-limit)
    (set! x.form-index (imap.new))
    (set! x.callee-index (imap.new))
    (set! x.links (imap.new))
    (set! x.ids (imap.new))
    (set! x.fixed (imap.new))
    (set! x.hints (imap.new))
    (set! x.handles (imap.new))
    (set! x.quiet (imap.new))
    (set! x.seen (imap.new))
    (set! x.partial (imap.new))
    (set! x.buf (words 1024))
    (set! x.fixes (words 256))
    (set! x.consts (words 32))
    (set! x.pool (words 96))
    (set! x.tmp (words 1024))
    (set! x.args (words 64))
    (set! x.arg-hi (words 64))
    (set! x.arg-mask (words 64))
    (set! x.arg-types (words 64))
    (set! x.reason-hits (words 128))
    (set! x.obj-kind (words slot-count))
    (set! x.obj-size (words slot-count))
    (set! x.obj-type (words slot-count))
    (set! x.obj-name (words slot-count))
    (set! x.obj-text (words slot-count))
    (set! x.obj-gen (words slot-count))
    (set! x.obj-source (words slot-count))
    (set! x.obj-run (words slot-count))
    (set! x.obj-canon (words slot-count))
    (set! x.obj-lengths (words slot-count))
    (set! x.canon (words slot-count))
    (set! x.mem-key (words memory-size))
    (set! x.mem-val (words memory-size))
    (set! x.mem-mask (words memory-size))
    (set! x.mem-gen (words memory-size))
    (set! x.mem-used (words memory-size))
    (set! x.found (words memory-size))
    (set! x.texts (__tl_make-array String 256))
    (set! x.reasons (__tl_make-array String 128))
    (set! x.before.records (words (* 6 record-count)))
    (set! x.log.records (words (* 6 record-count)))
    cell))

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
        [_
          (match (ast.ast-aggregate-type-key x.bases ty)
            [(Some key) (+ (shl (+ key 1) 16) (+ 8 t-nominal))]
            [(None) (+ 8 t-nominal)])])]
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
    [slot (+ heap-base x.local-count)]
    (when
      (or (>= slot slot-count) (< size 0) (>= size open-size))
      (fail! x end-unknown (reason! x "allocation size or count"))
      (return 0))
    (+= x.local-count 1)
    (local-at! x slot size)))

;; The home of a var in the frame. Its slot follows from the var: a program can
;; compute with an address, and dropping one var must not move the others.
(define (home! [x : (&mut Exec)] [var : i64] [size : i64]) : i64
  (let
    [slot (+ local-base var)]
    (when
      (>= slot heap-base)
      (fail! x end-unknown (reason! x "too many vars"))
      (return 0))
    (local-at! x slot size)
    (set! (array-ref x.obj-type slot) frame-home)
    (slot-address slot)))

(define (local-at! [x : (&mut Exec)] [slot : i64] [size : i64]) : i64
  (set! (array-ref x.obj-kind slot) obj-local)
  (set! (array-ref x.obj-size slot) size)
  (forget! x slot)
  (set! (array-ref x.obj-run slot) 0)
  (set! (array-ref x.obj-canon slot) 0)
  (set! (array-ref x.obj-type slot) 0)
  (slot-address slot))

(define (live-slot? [x : (& Exec)] [slot : i64]) : bool
  (cond
    [(< slot 0) false]
    [(< slot local-base) (< slot x.obj-count)]
    [(< slot heap-base)
      (and
        (< (- slot local-base) x.vars)
        (!= (array-ref x.home (- slot local-base)) 0))]
    [else (< slot (+ heap-base x.local-count))]))

(define (local? [x : (& Exec)] [v : i64]) : bool
  (let
    [slot (address-slot v)]
    (and (>= slot local-base) (live-slot? x slot))))

;; An address as both versions see it: a local object is known by the order in
;; which such objects first became visible, not by when it was made.
(define (canonical! [x : (&mut Exec)] [v : i64]) : i64
  (if (not (local? x v))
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
        [(and (address-type? x ty) (not second?))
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
  (when
    (has? (array-ref x.obj-canon (address-slot address)) unwritten)
    (match (imap.get (& x.fixed) address)
      [(LookupFound value) (return value)]
      [(LookupMissing) unit]))
  (let
    [slot (address-slot address)]
    [offset (address-offset address)]
    [canon
      (if (< slot local-base)
        (array-ref x.obj-canon slot)
        0)]
    [length (some-length (mix (mix 77 (array-ref x.obj-lengths slot)) x.seed))]
    (when (and (= offset 8) (has? canon array-cell)) (return length))
    (when
      (and (= offset 16) (has? canon counted))
      (return
        (if (= (bit-and x.seed 1) 0)
          length
          (pick (mix address x.seed) (+ length 1))))))
  (let
    [hint (imap.get-value-or (& x.hints) address 0)]
    [h (mix address x.seed)]
    [desc? (= (array-ref x.obj-type (address-slot address)) t-desc)]
    [kind : i64
      (cond
        [(and desc? (= (address-offset address) 0)) 1]
        [(and desc? (= (address-offset address) 8)) 3]
        ;; A word behind a pointer is taken for its length, which is never
        ;; negative.
        [(and (= (bit-and hint 15) 0) (>= (address-offset address) 8))
          (let
            [before
              (bit-and (imap.get-value-or (& x.hints) (- address 8) 0) 15)]
            (if (or (= before 1) (= before 2))
              3
              0))]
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
        (if (or (address-type? x ty) (= (bit-and x.seed 1) 0))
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
  ;; Only a whole word can stay an input word.
  (when
    (and (has? mask m-input) (or (!= n 8) (!= (bit-and address 7) 0)))
    (set! x.rmask mask)
    (let
      [value (resolved! x v)]
      (return (write! x address n value x.rmask))))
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
  [v : i64]) : unit
  (let
    [w (width ty)]
    [hi x.rhi]
    [mask x.rmask]
    (cond
      [(or (= w 0) (not (access! x address amask w))) unit]
      [(= (array-ref x.obj-kind (address-slot address)) obj-static)
        (fail! x end-unknown (reason! x "write to a constant"))]
      [else
        (if (> w 8)
          (begin
            (write! x address 8 v (bit-and mask 255))
            (write! x (+ address 8) 8 hi (shr mask 8)))
          (write! x address w v mask))])))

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
        [backward? (and (not forward?) (> dst src) (< dst (+ src n)))]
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
              [(and aligned? (= x.rmask m-input) (untouched? x (+ dst at)))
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
    ;; An object without a known end gets its words one by one: the caller sees
    ;; them, and only words are logged.
    (if (and (= offset 0) (!= size open-size) (or (< n 0) (>= n size)))
      (begin
        (forget! x slot)
        (set! (array-ref x.obj-source slot) source)
        (set! (array-ref x.obj-run slot) x.run))
      (let
        [bytes
          (if (< n 0)
            (smaller 4096 (- size offset))
            (smaller 65536 n))]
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
(define (resized [from : (& (__tl_dyn-array i64))] [n : i64] [size : i64]) : (__tl_dyn-array
    i64)
  (let
    [out (words size)]
    (for [i (iterator.range 0 n)]
      (set! (array-ref out i) (array-ref from i)))
    out))

(define (put! [x : (&mut Exec)] [v : i64]) : unit
  (when
    (>= x.len (array-length x.buf))
    (set! x.buf (resized (& x.buf) x.len (* 2 x.len))))
  (set! (array-ref x.buf x.len) v)
  (+= x.len 1))

(define (pair! [x : (&mut Exec)] [kind : i64] [v : i64]) : unit
  (put! x kind)
  (put! x v))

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
    (set! x.fixes (resized (& x.fixes) x.fix-count (* 2 x.fix-count))))
  (set! (array-ref x.fixes x.fix-count) x.len)
  (+= x.fix-count 1)
  (put! x label))

(define (operand! [x : (&mut Exec)] [value : (& ir.CompilerIrValue)] [ty : i64]) : unit
  (match value
    [(Var id) (pair! x k-var id)]
    [(Global name)
      (let
        [slot (global! x name)]
        (if (has? (array-ref x.obj-type slot) t-inline-cell)
          (pair! x k-const (slot-address slot))
          (pair! x k-cell slot)))]
    [(GlobalAddr name) (pair! x k-const (slot-address (global! x name)))]
    [(Function name) (pair! x k-const (slot-address (function! x name)))]
    [(I64 v)
      (when
        (< x.const-count 32)
        (set! (array-ref x.consts x.const-count) v)
        (+= x.const-count 1))
      (pair! x k-const v)]
    [(F64 bits)
      (pair!
        x
        k-const
        (if (and (has? ty t-float) (= (width ty) 4))
          (cast
            (cfloat.compiler-float-f32-bits-from-f64 (math.f64-from-bits bits))
            : i64)
          (cast bits : i64)))]
    [(Bool b) (pair! x k-const (truth b))]
    [(Char c) (pair! x k-const (cast c : i64))]
    [(or (String payload) (Bytes payload))
      (let
        [slot (text! x payload)]
        (pair! x k-text slot))]
    [(StrDesc payload) (pair! x k-const (slot-address (descriptor! x payload)))]
    [(or (Unit) (RuntimeGlobal _) (StaticArray _)) (pair! x k-const 0)]))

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
      (if (and (>= name 0) (or (< index 0) (not (known? x index))))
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

(define (listed-type [x : (& Exec)] [list : i64] [i : i64]) : i64
  (if (< i (ast.ast-type-list-store-len x.bases list))
    (type-code
      x
      (&
        (ast.ast-type-segment-bases-get
          x.bases
          (ast.ast-type-list-store-get x.bases list i))))
    0))

;; Whether a one-word value of type `ty` is an address. For a nominal type that
;; is so if the program anywhere loads, stores or indexes through one.
(define (address-type? [x : (& Exec)] [ty : i64]) : bool
  (or
    (has? ty t-ptr)
    (and (has? ty t-nominal) (imap.contains? (& x.handles) (ushr ty 16)))))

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
            (record! x op-cast dst to 1)
            (operand! x (& value) from)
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
    [(Syscall dst args) (call! x dst syscall (& (Unit)) args (+ 8 t-signed) -1)]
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
            [input (ir.compiler-ir-phi-input-seq-ref inputs i)]
            (operand! x (& input.value) ty)))
        (for [i (iterator.range 0 n)]
          (label! x (ir.compiler-ir-phi-input-seq-ref inputs i).label)))]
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
        (call!
          x
          vars
          indirect
          (& callee)
          args
          result
          (parameter-list (& signature)))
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
        indirect
        (& payload.callee)
        (& payload.args)
        (type-code x (& payload.ty))
        (parameter-list (& payload.signature)))]
    [(CallIndirectC payload)
      (call!
        x
        payload.dst
        indirect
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
          (match (ir.compiler-ir-param-seq-borrow params i)
            [(Param _ ty var)
              (set! (array-ref x.var-types var) (type-code x (& ty)))]))
        (for [block (ir.compiler-ir-block-list-view blocks)]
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
        [output (output-index abi)]
        (for [i (iterator.range 0 params.len)]
          (match (ir.compiler-ir-param-seq-borrow params i)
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
          (resized (& x.buf) x.len x.len)
          list
          (resized (& x.var-types) (+ vars 1) (+ vars 1))
          (resized (& x.homes) (+ vars 1) (+ vars 1))
          (resized (& x.consts) x.const-count x.const-count)))]))

;; --- what a call can do -----------------------------------------------------
;; A place is what the scan knows of a pointer: 0 nothing, 1 memory of the
;; function's own, else an address. Slots from `param-slots` on stand for the
;; parameters, the offset `anywhere` for one that is not known.
(define param-slots : i64
  1048576)
(define anywhere : i64
  4294967295)

(define (moved [place : i64] [delta : i64]) : i64
  (cond
    [(<= place 1) place]
    [(or (< delta 0) (>= delta (- anywhere (address-offset place))))
      (bit-or place anywhere)]
    [else (+ place delta)]))

(define (merged [a : i64] [b : i64]) : i64
  (cond
    [(or (= b 0) (= a b)) a]
    [(= a 0) b]
    [(and (> a 1) (> b 1) (= (address-slot a) (address-slot b)))
      (bit-or a anywhere)]
    [else 1]))

(define (operand-place
  [x : (& Exec)]
  [f : (& ExecFn)]
  [places : (& (__tl_dyn-array i64))]
  [at : i64]) : i64
  (let
    [v (array-ref f.code (+ at 1))]
    [kind (array-ref f.code at)]
    (cond
      [(= kind k-var) (array-ref places v)]
      [(and
          (= kind k-const)
          (live-slot? x (address-slot v))
          (global? x (address-slot v)))
        v]
      [else 0])))

(define (global? [x : (& Exec)] [slot : i64]) : bool
  (and
    (!= (array-ref x.obj-name slot) 0)
    (!= (array-ref x.obj-kind slot) obj-function)))

(define (add-effect!
  [own : (&mut ExecCallee)]
  [write : i64]
  [place : i64]
  [size : i64]) : unit
  (when (or (= place 1) (and (= place 0) (= write 0))) (return unit))
  (when (= write 1) (set! own.event true))
  (for [i (iterator.range 0 own.effect-count)]
    (when
      (and
        (= (effect own i 0) write)
        (= (effect own i 1) place)
        (= (effect own i 2) size))
      (return unit)))
  (let
    [at (* 3 own.effect-count)]
    (if (or (= place 0) (>= at (array-length own.effects)))
      (set! own.event true)
      (begin
        (set! (array-ref own.effects at) write)
        (set! (array-ref own.effects (+ at 1)) place)
        (set! (array-ref own.effects (+ at 2)) size)
        (+= own.effect-count 1)))))

(define (effect [callee : (& ExecCallee)] [i : i64] [field : i64]) : i64
  (array-ref callee.effects (+ (* 3 i) field)))

;; One round over function `index`; whether its summary changed.
(define (scan! [x : (&mut Exec)] [index : i64]) : bool
  (let
    [f (& (array-ref x.forms index))]
    [places (words f.vars)]
    [own (replace! (array-ref x.callees index) (callee-new f.name f.ret))]
    [old (summary-key (& own))]
    (set! own.result 0)
    (for [i (iterator.range 0 (/ (array-length f.params) 2))]
      (set!
        (array-ref places (array-ref f.params (* 2 i)))
        (slot-address (+ param-slots i))))
    ;; Twice for the places a loop carries round, then once for the effects.
    (for [round (iterator.range 0 3)]
      (let
        [pc : i64 0]
        (while (< pc (array-length f.code))
          (scan-places! x f (&mut places) pc)
          (when (= round 2) (scan-effects! x f (&mut own) (& places) pc))
          (set! pc (array-ref f.code (+ pc 1))))))
    (let
      [changed? (!= old (summary-key (& own)))]
      (set! (array-ref x.callees index) own)
      changed?)))

(define (summary-key [own : (& ExecCallee)]) : i64
  (mix
    (mix own.effect-count own.result)
    (+ (truth own.event) (* 2 (truth own.allocates)))))

(define (scan-places!
  [x : (& Exec)]
  [f : (& ExecFn)]
  [places : (&mut (__tl_dyn-array i64))]
  [pc : i64]) : unit
  (let
    [op (array-ref f.code pc)]
    [dst (array-ref f.code (+ pc 2))]
    [n (array-ref f.code (+ pc 4))]
    [o (+ pc 5)]
    [e (+ o (* 2 n))]
    [first
      (if (> n 0)
        (operand-place x f places o)
        0)]
    [place : i64 0]
    (when (< dst 0) (return unit))
    (cond
      [(or (= op op-copy) (= op op-cast)) (set! place first)]
      [(or (= op op-addr) (= op op-heap)) (set! place 1)]
      [(= op op-gep)
        (set!
          place
          (moved
            first
            (if (= (array-ref f.code (+ o 2)) k-const)
              (* (array-ref f.code e) (array-ref f.code (+ o 3)))
              -1)))]
      [(or (= op op-phi) (= op op-select) (= op op-pack))
        (for [i (iterator.range 0 n)]
          (set! place (merged place (operand-place x f places (+ o (* 2 i))))))]
      [(and (= op op-word) (= (array-ref f.code e) 0)) (set! place first)]
      [(= op op-call)
        (let
          [index (array-ref f.code (+ e 1))]
          [sret (array-ref f.code (+ e 2))]
          (cond
            [(>= sret 0)
              (set! place (operand-place x f places (+ o (* 2 (+ sret 1)))))]
            [(and (>= index 0) (> (array-ref x.callees index).result 1))
              (set!
                place
                (in-caller x f places o n (array-ref x.callees index).result))]
            [else unit]))]
      [else unit])
    (set! (array-ref places dst) (merged (array-ref places dst) place))))

;; A place of a callee as its caller sees it, for the call with operands at `o`.
(define (in-caller
  [x : (& Exec)]
  [f : (& ExecFn)]
  [places : (& (__tl_dyn-array i64))]
  [o : i64]
  [n : i64]
  [place : i64]) : i64
  (let
    [i (- (address-slot place) param-slots)]
    [offset (address-offset place)]
    (cond
      [(< i 0) place]
      [(>= (+ i 1) n) 1]
      [else
        (moved
          (operand-place x f places (+ o (* 2 (+ i 1))))
          (if (= offset anywhere)
            -1
            offset))])))

(define (scan-effects!
  [x : (& Exec)]
  [f : (& ExecFn)]
  [own : (&mut ExecCallee)]
  [places : (& (__tl_dyn-array i64))]
  [pc : i64]) : unit
  (let
    [op (array-ref f.code pc)]
    [w (width (array-ref f.code (+ pc 3)))]
    [n (array-ref f.code (+ pc 4))]
    [o (+ pc 5)]
    [e (+ o (* 2 n))]
    [first
      (if (> n 0)
        (operand-place x f places o)
        0)]
    (for [i (iterator.range 0 n)]
      (when
        (= (array-ref f.code (+ o (* 2 i))) k-cell)
        (add-effect!
          own
          0
          (slot-address (array-ref f.code (+ (+ o (* 2 i)) 1)))
          -1)))
    (cond
      [(= op op-load) (add-effect! own 0 first w)]
      [(= op op-store) (add-effect! own 1 first w)]
      [(= op op-store-cell)
        (add-effect! own 1 (slot-address (array-ref f.code e)) w)]
      [(= op op-heap) (set! own.allocates true)]
      [(or (= op op-copy-bytes) (and (>= op op-zero) (<= op op-copy8)))
        (let
          [size
            (if (= op op-copy-bytes)
              (array-ref f.code e)
              -1)]
          (add-effect! own 1 first size)
          (when
            (>= op op-move)
            (add-effect! own 0 (operand-place x f places (+ o 2)) size))
          (when
            (= op op-copy-bytes)
            (add-effect! own 0 (operand-place x f places (+ o 2)) size)))]
      [(= op op-unsupported) (set! own.event true)]
      [(= op op-return)
        (let
          [place
            (if (= first 0)
              1
              first)]
          (cond
            [(= (bit-and place anywhere) anywhere) (set! own.result -1)]
            [(or (= own.result 0) (= own.result place)) (set! own.result place)]
            [else (set! own.result -1)]))]
      [(and (= op op-call) (known? x (array-ref f.code (+ e 1))))
        (let
          [callee (& (array-ref x.callees (array-ref f.code (+ e 1))))]
          (when callee.event (set! own.event true))
          (when callee.allocates (set! own.allocates true))
          (for [i (iterator.range 0 callee.effect-count)]
            (add-effect!
              own
              (effect callee i 0)
              (in-caller x f places o n (effect callee i 1))
              (effect callee i 2))))]
      ;; Code without a body can read and write what its arguments point at.
      [(= op op-call)
        (set! own.event true)
        (for [i (iterator.range 1 n)]
          (let
            [place (moved (operand-place x f places (+ o (* 2 i))) -1)]
            (add-effect! own 0 place -1)
            (when
              (has? (array-ref f.code (+ (+ e 2) i)) t-mut)
              (add-effect! own 1 place -1))))]
      [else unit])))

(define (known? [x : (& Exec)] [index : i64]) : bool
  (and
    (>= index 0)
    (imap.contains? (& x.form-index) (array-ref x.callees index).name)))

(define (callee-new [name : i64] [ret : i64]) : ExecCallee
  (ExecCallee
    name
    ret
    (words 0)
    -1
    -1
    false
    false
    false
    0
    (words 0)
    (words 144)
    0))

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
      [(= kind k-cell) (load! x (slot-address v) 255 (array-ref x.obj-type v))]
      [(= kind k-text)
        (set! x.rhi (array-ref x.obj-size v))
        (set! x.rmask 65535)
        (slot-address v)]
      [(!= (array-ref x.home v) 0)
        (load! x (array-ref x.home v) 255 (word-type (array-ref f.types v)))]
      [else
        (set! x.rhi (array-ref x.hi v))
        (set! x.rmask (array-ref x.mask v))
        (array-ref x.lo v)])))

(define (word-type [ty : i64]) : i64
  (if (= (width ty) 0)
    8
    ty))

(define (value! [x : (&mut Exec)] [f : (& ExecFn)] [at : i64]) : i64
  (let
    [v (raw-value! x f at)]
    (resolved! x v)))

(define (length! [x : (&mut Exec)] [f : (& ExecFn)] [at : i64]) : i64
  (let
    [v (raw-value! x f at)]
    (when (has? x.rmask m-input) (hint! x v t-pair true))
    (resolved! x v)))

;; An operand used as a `ty`.
(define (typed! [x : (&mut Exec)] [f : (& ExecFn)] [at : i64] [ty : i64]) : i64
  (let
    [v (raw-value! x f at)]
    (norm (used-as! x v ty) ty)))

;; Give a var the value `v`, whose second word and mask are in `rhi` and `rmask`.
(define (define! [x : (&mut Exec)] [var : i64] [ty : i64] [v : i64]) : unit
  (cond
    [(< var 0) unit]
    [(!= (array-ref x.home var) 0)
      (store! x (array-ref x.home var) 255 (larger 8 (bit-and (width ty) 16)) v)]
    [else
      (set! (array-ref x.lo var) v)
      (set! (array-ref x.hi var) x.rhi)
      (set! (array-ref x.mask var) x.rmask)]))

(define (define-word!
  [x : (&mut Exec)]
  [var : i64]
  [ty : i64]
  [v : i64]
  [mask : i64]) : unit
  (set! x.rhi 0)
  (set! x.rmask (norm-mask mask ty))
  (define! x var ty (norm v ty)))

;; Give a var a value that is only moved, which may be an input word.
(define (move! [x : (&mut Exec)] [var : i64] [ty : i64] [v : i64]) : unit
  (if (and
    (= x.rmask m-input)
    (= (bit-and ty (+ t-ptr t-nominal)) 0)
    (= (width (word-type ty)) 8))
    (define! x var ty v)
    (let
      [v (norm (used-as! x v ty) ty)]
      (set! x.rmask (norm-mask x.rmask ty))
      (define! x var ty v))))

;; Whether every byte of the value just read is defined; else the run ends.
(define (defined! [x : (&mut Exec)] [mask : i64]) : bool
  (when (!= (bit-and mask 255) 255) (fail! x end-undefined 0))
  (= (bit-and mask 255) 255))

;; The mask of `a and b`: a zero byte decides the result alone. For `or`, pass
;; the complements.
(define (and-mask [a : i64] [am : i64] [b : i64] [bm : i64]) : i64
  (let
    [out : i64 (bit-and am bm)]
    (for [i (iterator.range 0 8)]
      (when
        (or
          (and (has? am (shl 1 i)) (= (bit-and (ushr a (* 8 i)) 255) 0))
          (and (has? bm (shl 1 i)) (= (bit-and (ushr b (* 8 i)) 255) 0)))
        (set! out (bit-or out (shl 1 i)))))
    out))

(define (below? [a : i64] [b : i64] [ty : i64]) : bool
  (if (has? ty t-signed)
    (< a b)
    (< (cast a : u64) (cast b : u64))))

(define (truth [b : bool]) : i64
  (if b
    1
    0))

(define (binary! [x : (&mut Exec)] [f : (& ExecFn)] [pc : i64]) : unit
  (let
    [op (array-ref f.code pc)]
    [ty (array-ref f.code (+ pc 3))]
    [extra (array-ref f.code (+ pc 9))]
    [shift? (or (= op op-shl) (= op op-shr) (= op op-rotr))]
    [signed? (has? ty t-signed)]
    [a (norm (value! x f (+ pc 5)) ty)]
    [am (norm-mask (bit-and x.rmask 255) ty)]
    [raw (value! x f (+ pc 7))]
    [bm (norm-mask (bit-and x.rmask 255) ty)]
    [b
      (norm
        raw
        (if shift?
          extra
          ty))]
    [bytes (shr b 3)]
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
      [(or shift? (= op op-div) (= op op-mod))
        (cond
          [(not (defined! x bm)) unit]
          [(and shift? (or (< b 0) (>= b (* 8 (width ty)))))
            (fail! x end-trap trap-shift)]
          [(and
              (not shift?)
              (or
                (= b 0)
                (and
                  signed?
                  (= b -1)
                  (= a (norm (shl 1 (- (* 8 (width ty)) 1)) ty)))))
            ;; Without its guard the division is a fault nothing checks.
            (fail!
              x
              (if (= extra 1)
                end-undefined
                end-trap)
              trap-div)]
          [(= op op-shl)
            (set! out (shl a b))
            (when
              (= (bit-and b 7) 0)
              (set! mask (bit-and 255 (- (shl (+ am 1) bytes) 1))))]
          [(= op op-shr)
            (set!
              out
              (if signed?
                (shr a b)
                (ushr a b)))
            (when
              (and (not signed?) (= (bit-and b 7) 0))
              (set! mask (bit-and 255 (shr (bit-or am 65280) bytes))))]
          [(= op op-rotr)
            (set!
              out
              (bit-or (ushr a b) (shl a (bit-and (- (* 8 (width ty)) b) 63))))]
          [(= op op-div)
            (set!
              out
              (if signed?
                (/ a b)
                (cast (/ (cast a : u64) (cast b : u64)) : i64)))]
          [signed? (set! out (% a b))]
          [else (set! out (cast (% (cast a : u64) (cast b : u64)) : i64))])]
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
    (define-word! x (array-ref f.code (+ pc 2)) ty out mask)))

;; Log one record; `before` and its mask are what a memory word held at first.
(define (log-initial!
  [x : (&mut Exec)]
  [tag : i64]
  [key : i64]
  [v : i64]
  [mask : i64]
  [before : i64]
  [before-mask : i64]) : unit
  (when
    (>= x.log.count record-count)
    (fail! x end-unknown (reason! x "log limit"))
    (return unit))
  (let
    [seen
      (if (= mask 255)
        (canonical! x v)
        v)]
    [at (* 6 x.log.count)]
    (set! (array-ref x.log.records at) tag)
    (set! (array-ref x.log.records (+ at 1)) key)
    (set! (array-ref x.log.records (+ at 2)) seen)
    (set! (array-ref x.log.records (+ at 3)) mask)
    (set! (array-ref x.log.records (+ at 4)) before)
    (set! (array-ref x.log.records (+ at 5)) before-mask)
    (+= x.log.count 1)))

(define (log! [x : (&mut Exec)] [tag : i64] [key : i64] [v : i64] [mask : i64]) : unit
  (log-initial! x tag key v (bit-and mask 255) 0 0))

;; Log `n` bytes as the callee will read them.
(define (log-range! [x : (&mut Exec)] [key : i64] [address : i64] [n : i64]) : unit
  (let
    [at : i64 0]
    (when
      (<=
        (+ (address-offset address) n)
        (array-ref x.obj-size (address-slot address)))
      (while (< at n)
        (let
          [part (smaller 8 (- n at))]
          [v (read! x (+ address at) part)]
          (log! x rec-word (+ key at) v (norm-mask x.rmask part))
          (+= at part))))))

;; Leaves the addresses of the words the run wrote in `found`, in order: those of
;; object `slot` from `start` on, or for slot -1 those of every object the caller
;; sees and something can read.
(define (written! [x : (&mut Exec)] [slot : i64] [start : i64]) : i64
  (let
    [count : i64 0]
    (for [i (iterator.range 0 x.mem-count)]
      (let
        [at (array-ref x.mem-used i)]
        [address (shl (- (array-ref x.mem-key at) 1) 3)]
        [owner (address-slot address)]
        [kind (array-ref x.obj-kind owner)]
        (when
          (and
            (written? x at owner)
            (if (< slot 0)
              (and
                (or (= kind obj-input) (= kind obj-output))
                (not (has? (array-ref x.obj-canon owner) unread)))
              (and (= owner slot) (>= address start))))
          (set! (array-ref x.found count) address)
          (+= count 1))))
    (sort! (&mut x.found) count)
    count))

;; Log the words that differ from the object's initial contents, by address.
(define (log-object! [x : (&mut Exec)] [slot : i64]) : unit
  (for [i (iterator.range 0 (written! x slot 0))]
    (let
      [address (array-ref x.found i)]
      [raw (initial-word! x address)]
      [before (resolved! x raw)]
      [before-mask x.rmask]
      [v (word! x address)]
      (unless
        (and (= v before) (= x.rmask before-mask))
        (log-initial!
          x
          rec-memory
          (canonical! x address)
          v
          x.rmask
          before
          before-mask)))))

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

;; The contents of the local objects numbered from `from` on, and of those they
;; lead to. After a return the frame is gone and only heap objects matter.
(define (log-escaped! [x : (&mut Exec)] [from : i64] [returned? : bool]) : unit
  (let
    [i : i64 from]
    (while (and (< i x.canon-count) (= x.fault end-none))
      (unless
        (and
          returned?
          (= (array-ref x.obj-type (array-ref x.canon i)) frame-home))
        (log-object! x (array-ref x.canon i)))
      (+= i 1))))

;; The defined bytes of the word just read. A pointer to a local object counts by
;; its offset, because the object's number depends on what else is local.
(define (seen-word [x : (& Exec)] [v : i64]) : i64
  (let
    [bits : i64 0]
    (for [i (iterator.range 0 8)]
      (when
        (has? x.rmask (shl 1 i))
        (set! bits (bit-or bits (shl 255 (* 8 i))))))
    (if (local? x v)
      (address-offset v)
      (bit-and v bits))))

;; What `size` bytes hold, or everything from `address` on when the size is not
;; known, as one number: which input memory it is a copy of, if any, and the
;; words that differ from that. With a `key` they are also logged, because a pass
;; may put anything into an undefined word a callee can see.
(define (contents! [x : (&mut Exec)] [key : i64] [address : i64] [size : i64]) : i64
  (let
    [slot (address-slot address)]
    [start (bit-and address -8)]
    [source (raw-word! x start)]
    [copy? (has? x.rmask m-input)]
    [sum : i64 0]
    (when
      (and (> size 0) (<= size 256))
      (let
        [at : i64 0]
        [end
          (smaller
            size
            (- (array-ref x.obj-size slot) (address-offset address)))]
        (while (< at end)
          (let
            [v (read! x (+ address at) (smaller 8 (- end at)))]
            (+= sum (mix (seen-word x v) at))
            (+= at 8)))
        (return sum)))
    (cond
      [copy? (set! sum (mix source (bit-and address 7)))]
      ;; Memory for a result holds nothing yet, like a local.
      [(and
          (not (local? x address))
          (!= (array-ref x.obj-kind slot) obj-output))
        (set! sum address)]
      [else unit])
    (when (>= key 0) (log! x rec-word key sum 255))
    (for [i (iterator.range 0 (written! x slot start))]
      (let
        [word (array-ref x.found i)]
        [at (- word start)]
        [first
          (if copy?
            (+ source at)
            (initial-word! x word))]
        [_copied : unit (when copy? (set! x.rmask m-input))]
        [before (resolved! x first)]
        [before-mask x.rmask]
        [raw (raw-word! x word)]
        [same? (and copy? (has? x.rmask m-input) (= raw first))]
        [v (resolved! x raw)]
        [seen (seen-word x v)]
        (unless
          same?
          (when (= x.rmask 255) (+= sum (mix seen at)))
          (when
            (>= key 0)
            (log-initial!
              x
              rec-memory
              (+ key at)
              seen
              x.rmask
              before
              before-mask)))))
    sum))

;; --- calls ------------------------------------------------------------------
;; Read the arguments of the call at `pc` into `args`.
(define (arguments! [x : (&mut Exec)] [f : (& ExecFn)] [pc : i64]) : i64
  (let
    [n (- (array-ref f.code (+ pc 4)) 1)]
    [types (+ pc (+ 10 (* 2 n)))]
    (for [i (iterator.range 0 n)]
      (let
        [ty (array-ref f.code (+ types i))]
        [v (typed! x f (+ pc (+ 7 (* 2 i))) ty)]
        (set! (array-ref x.args i) v)
        (set! (array-ref x.arg-hi i) x.rhi)
        (set!
          (array-ref x.arg-mask i)
          (bit-or (norm-mask (bit-and x.rmask 255) ty) (bit-and x.rmask 65280)))
        (set! (array-ref x.arg-types i) ty)))
    n))

(define (run-call! [x : (&mut Exec)] [f : (& ExecFn)] [pc : i64]) : unit
  (let
    [target (value! x f (+ pc 5))]
    [n (arguments! x f pc)]
    [e (+ pc (+ 7 (* 2 n)))]
    [ty (array-ref f.code (+ pc 3))]
    [name : i64 (array-ref f.code e)]
    [index : i64 (array-ref f.code (+ e 1))]
    [marked (array-ref f.code (+ e 2))]
    (when (!= x.fault end-none) (return unit))
    ;; A function value may be known by now, just as a pass may find out.
    (when
      (and
        (= name indirect)
        (live-slot? x (address-slot target))
        (= (array-ref x.obj-kind (address-slot target)) obj-function))
      (set! name (- (array-ref x.obj-name (address-slot target)) 1))
      (set! index (imap.get-value-or (& x.callee-index) name -1)))
    (let
      [sret
        (if (and (< marked 0) (>= index 0))
          (array-ref x.callees index).output
          marked)]
      [id
        (if (and (known? x index) (not (array-ref x.callees index).event))
          (quiet-call! x name index n sret)
          (seen-call! x name index n sret))]
      [place
        (cond
          [(>= sret 0) (slot-address (+ param-slots sret))]
          [(known? x index) (array-ref x.callees index).result]
          [else 1])]
      ;; 60 and 231 are Linux's two exit system calls.
      (when
        (or
          (has? ty t-never)
          (and
            (= name syscall)
            (or (= (array-ref x.args 0) 60) (= (array-ref x.args 0) 231))))
        (fail! x end-trap trap-abort))
      (when
        (= place -1)
        (fail! x end-unknown (reason! x "call returns one of its pointers")))
      (let
        [v
          (if (> place 1)
            (landing x n place)
            (input-value! x ty id))]
        (when (> place 1) (set! x.rhi 0) (set! x.rmask 255))
        (define! x (array-ref f.code (+ pc 2)) ty v)))))

;; The address a callee's place is for the current arguments.
(define (landing [x : (& Exec)] [n : i64] [place : i64]) : i64
  (let
    [i (- (address-slot place) param-slots)]
    [offset
      (if (= (address-offset place) anywhere)
        0
        (address-offset place))]
    (cond
      [(< i 0) (+ (slot-address (address-slot place)) offset)]
      [(< i n) (+ (array-ref x.args i) offset)]
      [else 0])))

;; Whether the callee cannot tell which address argument `i` is: it returns its
;; result there, or it only reads and writes through it. What it finds there is
;; compared instead.
(define (hidden? [x : (& Exec)] [index : i64] [i : i64] [sret : i64]) : bool
  (or
    (= i sret)
    (and
      (known? x index)
      (live-slot? x (address-slot (array-ref x.args i)))
      (any? [k (iterator.range 0 (array-ref x.callees index).effect-count)]
        (=
          (address-slot (effect (& (array-ref x.callees index)) k 1))
          (+ param-slots i))))))

;; Where effect `i` lands, or 0 when that is no memory of the run. Its size goes
;; to `size`. What the memory for the result held before the call is no effect.
(define (effect-address! [x : (&mut Exec)] [index : i64] [i : i64] [n : i64]) : i64
  (let
    [callee (& (array-ref x.callees index))]
    [read? (= (effect callee i 0) 0)]
    [place (effect callee i 1)]
    [offset (address-offset place)]
    [known? (and (!= offset anywhere) (>= (effect callee i 2) 0))]
    [size
      (cond
        [known? (effect callee i 2)]
        [(!= (address-slot place) (+ param-slots callee.output)) -1]
        [(= offset anywhere) callee.output-bytes]
        [else (- callee.output-bytes offset)])]
    [address (landing x n place)]
    [slot (address-slot address)]
    [fine?
      (and
        (live-slot? x slot)
        (< (address-offset address) (array-ref x.obj-size slot))
        (if read?
          (!= (address-slot place) (+ param-slots callee.output))
          (!= (array-ref x.obj-kind slot) obj-static)))]
    (set! x.size size)
    (if fine?
      address
      0)))

;; A call that changes nothing its caller sees is no event: a pass may drop,
;; repeat or move it. Its result depends on what it is given and reads.
(define (quiet-call!
  [x : (&mut Exec)]
  [name : i64]
  [index : i64]
  [n : i64]
  [sret : i64]) : i64
  (let
    [id : i64 (mix 9 name)]
    (for [i (iterator.range 0 n)]
      (unless
        (or (hidden? x index i sret) (local? x (array-ref x.args i)))
        (set! id (mix id (mix (array-ref x.args i) (array-ref x.arg-hi i))))))
    (for [i (iterator.range 0 (array-ref x.callees index).effect-count)]
      (let
        [address (effect-address! x index i n)]
        (when (!= address 0) (set! id (mix id (contents! x -1 address x.size))))))
    (when
      (and (array-ref x.callees index).allocates (not x.measuring?))
      (let
        [count (imap.get-value-or (& x.quiet) id 0)]
        (imap.insert-ref! (&mut x.quiet) id (+ count 1))
        (set! id (mix id count))))
    id))

;; What a call is given, addresses of local memory aside, as one number.
(define (given [x : (& Exec)] [name : i64] [n : i64] [sret : i64]) : i64
  (let
    [id : i64 (mix 9 name)]
    (for [i (iterator.range 0 n)]
      (unless
        (or (= i sret) (local? x (array-ref x.args i)))
        (set! id (mix id (mix (array-ref x.args i) (array-ref x.arg-hi i))))))
    id))

(define (seen-call!
  [x : (&mut Exec)]
  [name : i64]
  [index : i64]
  [n : i64]
  [sret : i64]) : i64
  (+= x.events 1)
  (let
    [id
      (if x.measuring?
        (given x name n sret)
        (mix (mix 9 name) x.events))]
    (log! x rec-call name n 255)
    (for [i (iterator.range 0 n)]
      (unless
        (hidden? x index i sret)
        (log! x rec-value i (array-ref x.args i) (array-ref x.arg-mask i)))
      (when
        (> (width (array-ref x.arg-types i)) 8)
        (log!
          x
          rec-value
          i
          (array-ref x.arg-hi i)
          (shr (array-ref x.arg-mask i) 8))))
    (if (known? x index)
      (for [write (iterator.range 0 2)]
        (for [i (iterator.range 0 (array-ref x.callees index).effect-count)]
          (let
            [place (effect (& (array-ref x.callees index)) i 1)]
            [address (effect-address! x index i n)]
            (cond
              [(or
                  (= address 0)
                  (!= (effect (& (array-ref x.callees index)) i 0) write))
                unit]
              [(= write 1) (havoc! x address x.size (written-by! x id place))]
              [(and (> x.size 0) (<= x.size 4096))
                (log-range! x (shl i 32) address x.size)]
              [else
                (contents! x (shl i 32) address x.size)
                unit]))))
      (opaque-call! x name n sret id))
    (when
      (and x.measuring? (known? x index) (>= sret 0))
      (shape-result! x index sret id))
    id))

;; Put what `measure!` found out about a callee's result into the result of call
;; `id`.
(define (shape-result! [x : (&mut Exec)] [index : i64] [sret : i64] [id : i64]) : unit
  (for [i (iterator.range 0 (array-length (array-ref x.callees index).shape))]
    (let
      [kind (array-ref (array-ref x.callees index).shape i)]
      [address (+ (array-ref x.args sret) (* 8 i))]
      (cond
        [(or (= kind -1) (not (live-slot? x (address-slot address)))) unit]
        [(= kind -2)
          (let
            [target (pointer! x (mix (mix 15 id) i) false)]
            (write! x address 8 target 255))]
        [else (write! x address 8 (array-ref x.args kind) 255)]))))

;; The input memory call `id` leaves at `place`: what a callee stores depends on
;; neither the caller's addresses nor its layout.
(define (written-by! [x : (&mut Exec)] [id : i64] [place : i64]) : i64
  (+
    (pointer! x (mix (mix 14 id) (address-slot place)) false)
    (if (= (address-offset place) anywhere)
      0
      (bit-and (address-offset place) -8))))

;; A call to code this module cannot see: it reads all its arguments lead to and
;; may write through the mutable ones. Through a function value it can also be
;; any function whose address the program takes.
(define (opaque-call!
  [x : (&mut Exec)]
  [name : i64]
  [n : i64]
  [sret : i64]
  [id : i64]) : unit
  (let
    [first x.canon-count]
    (for [i (iterator.range 0 n)]
      (when
        (and (!= i sret) (live-slot? x (address-slot (array-ref x.args i))))
        (log-object! x (address-slot (array-ref x.args i)))))
    (log-escaped! x first false)
    (for [write (iterator.range 0 2)]
      (for [k (iterator.range 0 x.callee-count)]
        (when
          (and (= name indirect) (array-ref x.callees k).address-taken)
          (for [i (iterator.range 0 (array-ref x.callees k).effect-count)]
            (let
              [place (effect (& (array-ref x.callees k)) i 1)]
              [slot (address-slot place)]
              (cond
                [(or
                    (>= slot param-slots)
                    (!= (effect (& (array-ref x.callees k)) i 0) write))
                  unit]
                [(= write 0) (log-object! x slot)]
                [else
                  (havoc! x (slot-address slot) -1 (written-by! x id place))]))))))
    (for [i (iterator.range 0 n)]
      (let
        [ty (array-ref x.arg-types i)]
        [address (array-ref x.args i)]
        (when
          (and
            (live-slot? x (address-slot address))
            (or (= i sret) (has? ty t-mut)))
          (havoc!
            x
            address
            (if (>= ty 65536)
              (shr ty 16)
              -1)
            (written-by! x id (slot-address (+ param-slots i)))))))))

;; The parameter that names the memory for the result, or -1.
(define (output-parameter [f : (& ExecFn)]) : i64
  (for [i (iterator.range 0 (/ (array-length f.params) 2))]
    (when (has? (array-ref f.params (+ (* 2 i) 1)) t-output) (return i)))
  -1)

;; A call of the function itself whose result it returns, by value or by a copy
;; into the memory for its own result. The compiler turns it into a jump, so it
;; runs as one in every version, unless an argument points into the frame.
(define (self-tail-call? [x : (&mut Exec)] [f : (& ExecFn)] [pc : i64]) : bool
  (let
    [n (- (array-ref f.code (+ pc 4)) 1)]
    [e (+ pc (+ 7 (* 2 n)))]
    [name : i64 (array-ref f.code e)]
    [output (output-parameter f)]
    [next : i64 (array-ref f.code (+ pc 1))]
    [own : i64 0]
    (when
      (= name indirect)
      (let
        [slot (address-slot (raw-value! x f (+ pc 5)))]
        (when
          (and (live-slot? x slot) (= (array-ref x.obj-kind slot) obj-function))
          (set! name (- (array-ref x.obj-name slot) 1)))))
    (when (!= name f.name) (return false))
    (when
      (>= output 0)
      (set! own (parameter! x f output))
      (when
        (= (array-ref f.code next) op-copy-bytes)
        (unless
          (and
            (= (raw-value! x f (+ next 5)) own)
            (=
              (raw-value! x f (+ next 7))
              (raw-value! x f (+ pc (+ 7 (* 2 output)))))
            (= (array-ref f.code (+ next 9)) (output-bytes x f)))
          (return false))
        (set! next (array-ref f.code (+ next 1)))))
    (when (!= (array-ref f.code next) op-return) (return false))
    (unless
      (or
        (= (width f.ret) 0)
        (and
          (= (array-ref f.code (+ next 5)) k-var)
          (= (array-ref f.code (+ next 6)) (array-ref f.code (+ pc 2))))
        (and (>= output 0) (= (raw-value! x f (+ next 5)) own)))
      (return false))
    (not
      (any? [i (iterator.range 0 n)]
        (and
          (!= i output)
          (let
            [v (raw-value! x f (+ pc (+ 7 (* 2 i))))]
            (and
              (= (bit-and x.rmask 255) 255)
              (local? x v)
              (= (array-ref x.obj-type (address-slot v)) frame-home))))))))

(define (output-bytes [x : (& Exec)] [f : (& ExecFn)]) : i64
  (let
    [index (imap.get-value-or (& x.callee-index) f.name -1)]
    (if (< index 0)
      -1
      (array-ref x.callees index).output-bytes)))

(define (restart! [x : (&mut Exec)] [f : (& ExecFn)] [pc : i64]) : unit
  (let
    [n (arguments! x f pc)]
    [output (output-parameter f)]
    (when
      (>= output 0)
      (set! (array-ref x.args output) (parameter! x f output)))
    (for [var (iterator.range 0 f.vars)]
      (set! (array-ref x.mask var) 0)
      (when
        (!= (array-ref x.home var) 0)
        (forget! x (address-slot (array-ref x.home var)))))
    (for [i (iterator.range 0 n)]
      (set! x.rhi (array-ref x.arg-hi i))
      (set! x.rmask (array-ref x.arg-mask i))
      (define!
        x
        (array-ref f.params (* 2 i))
        (array-ref f.params (+ (* 2 i) 1))
        (array-ref x.args i)))))

;; --- one run ----------------------------------------------------------------
(define (goto! [x : (&mut Exec)] [condition : i64] [yes : i64] [no : i64]) : i64
  (when (not (has? x.rmask 1)) (fail! x end-undefined 0))
  (if (!= (bit-and condition 255) 0)
    yes
    no))

;; Parameter `i` for the current seed. Bugs in guards show when a counter, a limit
;; and a length meet, so a number is often next to an earlier parameter: to its
;; value or its length, or to minus that.
(define (parameter! [x : (&mut Exec)] [f : (& ExecFn)] [i : i64]) : i64
  (let
    [ty (array-ref f.params (+ (* 2 i) 1))]
    [id (mix (mix 8 f.name) i)]
    [h (mix (mix id 7) x.seed)]
    (when
      (or
        (= i 0)
        (= (pick h 2) 0)
        (< (width ty) 4)
        (> (width ty) 8)
        (has? ty (+ t-ptr (+ t-nominal (+ t-float t-output)))))
      (return (input-value! x ty id)))
    (let
      [other (pick (shr h 20) i)]
      [other-ty (array-ref f.params (+ (* 2 other) 1))]
      [v : i64 (parameter! x f other)]
      (cond
        [(has? other-ty t-pair) (set! v x.rhi)]
        [(has? other-ty t-desc) (set! v (generated-word! x (+ v 8)))]
        [(has? other-ty (+ t-ptr (+ t-nominal (+ t-float t-output))))
          (return (input-value! x ty id))]
        [else unit])
      (set! x.rhi 0)
      (set! x.rmask 255)
      (when (= (pick (shr h 30) 4) 0) (set! v (- 0 v)))
      (norm (+ v (- (pick (shr h 40) 3) 1)) ty))))

(define (start! [x : (&mut Exec)] [f : (& ExecFn)]) : unit
  (for [i (iterator.range 0 x.mem-count)]
    (set! (array-ref x.mem-key (array-ref x.mem-used i)) 0))
  (set! x.mem-count 0)
  (set! x.local-count 0)
  (set! x.canon-count 0)
  (set! x.events 0)
  (set! x.fault end-none)
  (set! x.info 0)
  (set! x.log.count 0)
  (+= x.run 1)
  (imap.clear-ref! (&mut x.quiet))
  (when
    (< (array-length x.lo) f.vars)
    (set! x.lo (words (* 2 f.vars)))
    (set! x.hi (words (* 2 f.vars)))
    (set! x.mask (words (* 2 f.vars)))
    (set! x.home (words (* 2 f.vars))))
  (set! x.vars f.vars)
  (for [var (iterator.range 0 f.vars)]
    (set! (array-ref x.mask var) 0)
    (set! (array-ref x.home var) 0)
    (when
      (> (array-ref f.homes var) 0)
      (let
        [home (home! x var (array-ref f.homes var))]
        (set! (array-ref x.home var) home))))
  (for [i (iterator.range 0 (/ (array-length f.params) 2))]
    (let
      [v (parameter! x f i)]
      (define!
        x
        (array-ref f.params (* 2 i))
        (array-ref f.params (+ (* 2 i) 1))
        v))))

;; Run `f` on input `x.seed` and log it.
(define (run! [x : (&mut Exec)] [f : (& ExecFn)]) : unit
  (start! x f)
  (let
    [pc : i64 0]
    [block : i64 0]
    [from : i64 -1]
    [steps : i64 0]
    (while (= x.fault end-none)
      (+= steps 1)
      (when (> steps x.limit) (fail! x end-steps 0))
      (let
        [op (array-ref f.code pc)]
        [next (array-ref f.code (+ pc 1))]
        [o (+ pc 5)]
        [e (+ o (* 2 (array-ref f.code (+ pc 4))))]
        (when (= op op-block) (set! from block) (set! block pc))
        (set!
          pc
          (cond
            [(>= op op-add)
              (binary! x f pc)
              next]
            [(= op op-block) next]
            [(= op op-phi) (run-phis! x f pc from)]
            [(= op op-jump) (array-ref f.code e)]
            [(= op op-branch)
              (let
                [v (value! x f o)]
                (goto! x v (array-ref f.code e) (array-ref f.code (+ e 1))))]
            [(= op op-switch) (run-switch! x f o)]
            [(= op op-call)
              (if (self-tail-call? x f pc)
                (begin
                  (restart! x f pc)
                  0)
                (begin
                  (run-call! x f pc)
                  next))]
            [else
              (step! x f pc)
              next])))
      (when
        (and (< pc 0) (= x.fault end-none))
        (fail! x end-unknown (reason! x "jump to a missing block"))))
    (+= x.work steps)
    (set! x.log.steps steps)
    (set! x.log.end x.fault)
    (set! x.log.info x.info)))

(define (run-switch! [x : (&mut Exec)] [f : (& ExecFn)] [o : i64]) : i64
  (let
    [v (value! x f o)]
    [e (+ o 2)]
    (defined! x x.rmask)
    (for [i (iterator.range 0 (array-ref f.code (+ e 2)))]
      (when
        (= v (array-ref f.code (+ (+ e 3) (* 2 i))))
        (return (array-ref f.code (+ (+ e 4) (* 2 i))))))
    (when
      (= (array-ref f.code e) 1)
      (fail! x end-unknown (reason! x "input is no enum tag")))
    (array-ref f.code (+ e 1))))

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
        (when
          (>= (+ count 3) (array-length x.tmp))
          (fail! x end-unknown (reason! x "too many phis"))
          (return pc))
        (set! (array-ref x.tmp (+ count 2)) 0)
        (for [i (iterator.range 0 n)]
          (when
            (= (array-ref f.code (+ (+ pc 5) (+ (* 2 n) i))) from)
            (set! (array-ref x.tmp count) (raw-value! x f (+ pc (+ 5 (* 2 i)))))
            (set! (array-ref x.tmp (+ count 1)) x.rhi)
            (set! (array-ref x.tmp (+ count 2)) x.rmask)))
        (+= count 3)
        (set! pc (array-ref f.code (+ pc 1)))))
    (set! pc first)
    (for [i (iterator.range 0 (/ count 3))]
      (set! x.rhi (array-ref x.tmp (+ (* 3 i) 1)))
      (set! x.rmask (array-ref x.tmp (+ (* 3 i) 2)))
      (move!
        x
        (array-ref f.code (+ pc 2))
        (array-ref f.code (+ pc 3))
        (array-ref x.tmp (* 3 i)))
      (set! pc (array-ref f.code (+ pc 1))))
    pc))

(define (run-return! [x : (&mut Exec)] [f : (& ExecFn)] [o : i64] [ty : i64]) : unit
  (let
    [v (typed! x f o ty)]
    [hi x.rhi]
    [mask x.rmask]
    (when
      (> (width ty) 0)
      (log! x rec-return 0 v (norm-mask (bit-and mask 255) ty)))
    (when (> (width ty) 8) (log! x rec-return 1 hi (shr mask 8)))
    (log-object! x -1)
    (log-escaped! x 0 true)
    (fail! x end-return 0)))

;; Every instruction that is neither control flow, a call nor arithmetic on two
;; operands.
(define (step! [x : (&mut Exec)] [f : (& ExecFn)] [pc : i64]) : unit
  (let
    [op (array-ref f.code pc)]
    [dst (array-ref f.code (+ pc 2))]
    [ty (array-ref f.code (+ pc 3))]
    [o (+ pc 5)]
    [e (+ o (* 2 (array-ref f.code (+ pc 4))))]
    (cond
      [(= op op-copy)
        (let
          [v (raw-value! x f o)]
          (move! x dst ty v))]
      [(= op op-load)
        (let
          [address (typed! x f o t-ptr)]
          [v (load! x address x.rmask ty)]
          (define! x dst ty v))]
      [(= op op-store)
        (let
          [address (typed! x f o t-ptr)]
          [mask x.rmask]
          [v (raw-value! x f (+ o 2))]
          (store! x address mask ty v))]
      [(= op op-store-cell)
        (let
          [v (raw-value! x f o)]
          (store! x (slot-address (array-ref f.code e)) 255 ty v))]
      [(= op op-gep)
        (let
          [base (typed! x f o t-ptr)]
          [mask x.rmask]
          [index (value! x f (+ o 2))]
          ;; `gep p, 1 : i64` is how the length of the pair at `p` is found, and
          ;; a length is never negative.
          (when
            (and
              (= (array-ref f.code (+ o 2)) k-const)
              (= index 1)
              (= (array-ref f.code e) 8)
              (= mask 255)
              (live-slot? x (address-slot base))
              (<=
                (+ (address-offset base) 16)
                (array-ref x.obj-size (address-slot base))))
            (hint-at! x (+ base 8) t-pair true)
            (set! x.rmask 255))
          (when
            (and
              (live-slot? x (address-slot base))
              (or (> index open-size) (< index (- 0 open-size))))
            (fail! x end-unknown (reason! x "offset no object has")))
          (define-word!
            x
            dst
            ty
            (+ base (* index (array-ref f.code e)))
            (if (= (bit-and (bit-and mask x.rmask) 255) 255)
              255
              0)))]
      [(= op op-check)
        (let
          [index (value! x f o)]
          [mask x.rmask]
          [length (length! x f (+ o 2))]
          (when
            (and
              (defined! x (bit-and mask x.rmask))
              (>= (cast index : u64) (cast length : u64)))
            (fail! x end-trap trap-bounds)))]
      [(= op op-return) (run-return! x f o ty)]
      [(= op op-cast)
        (let
          [from (array-ref f.code e)]
          [v (norm (typed! x f o (bit-and ty t-ptr)) from)]
          (if (> (width ty) 8)
            (define! x dst ty v)
            (define-word! x dst ty v (norm-mask (bit-and x.rmask 255) from))))]
      [(= op op-pack)
        (let
          [a (typed! x f o (bit-and ty t-ptr))]
          [mask (bit-and x.rmask 255)]
          [second
            (if (has? ty t-pair)
              (length! x f (+ o 2))
              (value! x f (+ o 2)))]
          (set! x.rhi second)
          (set! x.rmask (bit-or mask (shl (bit-and x.rmask 255) 8)))
          (define! x dst ty a))]
      [(= op op-word)
        (let
          [a (value! x f o)]
          (if (= (array-ref f.code e) 0)
            (define-word! x dst ty a (bit-and x.rmask 255))
            (define-word! x dst ty x.rhi (shr x.rmask 8))))]
      [(= op op-select)
        (let
          [condition (value! x f o)]
          [v (raw-value! x f (goto! x condition (+ o 2) (+ o 4)))]
          (move! x dst ty v))]
      [(= op op-alloc)
        (if (= (array-ref x.home dst) 0)
          (set! (array-ref x.mask dst) 0)
          (forget! x (address-slot (array-ref x.home dst))))]
      [(= op op-addr)
        (define-word! x dst ty (array-ref x.home (array-ref f.code e)) 255)]
      [(= op op-trap) (fail! x end-trap (array-ref f.code e))]
      [(= op op-unsupported) (fail! x end-unknown (array-ref f.code e))]
      [(= op op-input)
        (define-word!
          x
          dst
          ty
          (if (= (array-ref f.code e) 0)
            (+ 1 (pick (mix 3 x.seed) 5))
            (pointer! x (mix 10 (array-ref f.code e)) false))
          255)]
      [(and (>= op op-not) (<= op op-bit-length)) (unary! x f pc)]
      [else (memory-routine! x f pc)])))

(define (unary! [x : (&mut Exec)] [f : (& ExecFn)] [pc : i64]) : unit
  (let
    [op (array-ref f.code pc)]
    [ty (array-ref f.code (+ pc 3))]
    [v (norm (value! x f (+ pc 5)) ty)]
    [mask (norm-mask (bit-and x.rmask 255) ty)]
    (define-word!
      x
      (array-ref f.code (+ pc 2))
      ty
      (cond
        [(= op op-neg) (- 0 v)]
        [(= op op-bit-not) (bit-not v)]
        [(= op op-not) (truth (= v 0))]
        [(and (has? ty t-signed) (< v 0)) 0]
        [else (bit-length v)])
      (if (or (= mask 255) (= op op-bit-not))
        mask
        0))))

(define (bit-length [v : i64]) : i64
  (let
    [n : i64 0]
    (while (and (< n 64) (!= (ushr v n) 0))
      (+= n 1))
    n))

(define (memory-routine! [x : (&mut Exec)] [f : (& ExecFn)] [pc : i64]) : unit
  (let
    [op (array-ref f.code pc)]
    [n (array-ref f.code (+ pc 4))]
    [sources? (or (= op op-copy-bytes) (and (>= op op-move) (<= op op-copy8)))]
    [out : i64 0]
    (when
      (= op op-skip)
      (return
        (define-word!
          x
          (array-ref f.code (+ pc 2))
          (array-ref f.code (+ pc 3))
          0
          255)))
    ;; Destination, source or size, then size or value.
    (for [i (iterator.range 0 n)]
      (set!
        (array-ref x.args i)
        (typed!
          x
          f
          (+ (+ pc 5) (* 2 i))
          (if (or (and (= i 0) (!= op op-heap)) (and (= i 1) sources?))
            t-ptr
            0)))
      (when
        (and (or (< i 2) (!= op op-fill8)) (!= (bit-and x.rmask 255) 255))
        (fail! x end-undefined 0)))
    (let
      [mask x.rmask]
      [a (array-ref x.args 0)]
      [b (array-ref x.args 1)]
      [c (array-ref x.args 2)]
      (cond
        [(!= x.fault end-none) unit]
        [(= op op-heap) (set! out (local! x a))]
        [(= op op-zero) (fill! x a b 0 255)]
        [(= op op-fill8) (fill! x a (* 8 b) c mask)]
        [(= op op-copy-bytes) (copy! x a b (array-ref f.code (+ pc 9)) 8 false)]
        [(= op op-move) (copy! x a b c 8 false)]
        [(= op op-copy1) (copy! x a b c 1 true)]
        [(= op op-copy8) (copy! x a b (* 8 c) 8 true)]
        ;; tl_str_view: a fresh {data + start, length} pair.
        [else
          (let
            [data (load! x a 255 (+ 8 t-ptr))]
            [view (local! x 16)]
            (set! x.rhi c)
            (set! x.rmask 65535)
            (store!
              x
              view
              255
              16
              ;; An empty view has no address.
              (if (= c 0)
                0
                (+ data b)))
            (set! out view))]))
    (define-word!
      x
      (array-ref f.code (+ pc 2))
      (array-ref f.code (+ pc 3))
      out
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
    (for [i (iterator.range 0 (/ (+ n 7) 8))]
      (write! x (+ address (* 8 i)) (smaller 8 (- n (* 8 i))) v mask))))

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

(define (alarm! [x : (&mut Exec)] [i : i64] [j : i64]) : i64
  (set!
    x.last-text
    (str_cat.str-cat
      (record-text x (& x.before) i)
      "|"
      (record-text x (& x.log) j)))
  verdict-alarm)

(define (compare! [x : (&mut Exec)]) : i64
  (let
    [i : i64 0]
    [j : i64 0]
    (while (or (< i x.before.count) (< j x.log.count))
      (let
        [a-memory?
          (and (< i x.before.count) (= (cell (& x.before) i 0) rec-memory))]
        [b-memory? (and (< j x.log.count) (= (cell (& x.log) j 0) rec-memory))]
        ;; A word only one side changed still holds its initial value on the
        ;; other.
        (cond
          [(and
            a-memory?
            (or
              (not b-memory?)
              (< (cell (& x.before) i 1) (cell (& x.log) j 1))))
            (when (and (>= j x.log.count) (!= x.log.end end-return)) (break))
            (unless
              (kept?
                (cell (& x.before) i 2)
                (cell (& x.before) i 3)
                (cell (& x.before) i 4)
                (cell (& x.before) i 5))
              (return (alarm! x i x.log.count)))
            (+= i 1)]
          [(and
            b-memory?
            (or
              (not a-memory?)
              (< (cell (& x.log) j 1) (cell (& x.before) i 1))))
            (when
              (and (>= i x.before.count) (!= x.before.end end-return))
              (break))
            (unless
              (kept?
                (cell (& x.log) j 4)
                (cell (& x.log) j 5)
                (cell (& x.log) j 2)
                (cell (& x.log) j 3))
              (return (alarm! x x.before.count j)))
            (+= j 1)]
          [(or (>= i x.before.count) (>= j x.log.count)) (break)]
          [(and
            (= (cell (& x.before) i 0) (cell (& x.log) j 0))
            (= (cell (& x.before) i 1) (cell (& x.log) j 1))
            (kept?
              (cell (& x.before) i 2)
              (cell (& x.before) i 3)
              (cell (& x.log) j 2)
              (cell (& x.log) j 3)))
            (+= i 1)
            (+= j 1)]
          [else (return (alarm! x i j))])))
    (let
      [more-a? (< i x.before.count)]
      [more-b? (< j x.log.count)]
      [wrong?
        (cond
          [(or
              (= x.log.end end-unknown)
              (= x.before.end end-unknown)
              (= x.before.end end-wild))
            (return verdict-unknown)]
          ;; After a fault nothing checks, anything goes.
          [(not (or (fine-end? x.before.end) (= x.before.end end-steps)))
            (and more-a? (fine-end? x.log.end))]
          [(= x.before.end end-steps)
            (unless
              (and more-a? (fine-end? x.log.end))
              (return verdict-unknown))
            true]
          [else
            (or
              more-a?
              more-b?
              (!= x.before.end x.log.end)
              (and (= x.before.end end-trap) (!= x.before.info x.log.info)))])]
      (if wrong?
        (alarm! x i j)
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
        [(or (= tag rec-word) (< (address-slot key) 0))
          (str_cat.str-cat "callee reads " value)]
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
        [v (parameter! x f i)]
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

;; Run one version and keep its log as the earlier one.
(define (run-before! [x : (&mut Exec)] [f : (& ExecFn)]) : unit
  (run! x f)
  (let
    [log (replace! x.log (ExecLog (words 0) 0 0 0 0))]
    (set! x.log (replace! x.before log))))

;; Run both versions on every input. The first difference is the finding.
(define (check! [x : (&mut Exec)] [before : (& ExecFn)] [after : (& ExecFn)]) : i64
  (let
    [result : i64 verdict-same]
    (small-values! x (& before.consts))
    (+= x.comparisons 1)
    (set! x.work 0)
    (set! x.limit step-limit)
    (for [seed (iterator.range 0 seed-most)]
      (when (and (>= seed seed-least) (> x.work work-limit)) (break))
      (set! x.seed seed)
      ;; A load can reveal that an input word is a pointer. Then both versions
      ;; start again, so that they agree on the input.
      (for [round (iterator.range 0 8)]
        (set! x.hints-changed false)
        (run-before! x before)
        (run! x after)
        (when
          (and (= x.log.end end-steps) (fine-end? x.before.end))
          (let
            [limit x.limit]
            (set! x.limit (+ step-limit (* step-margin x.before.steps)))
            (run! x after)
            (set! x.limit limit)))
        (unless x.hints-changed (break)))
      (+= x.inputs 1)
      (when (= x.before.end end-steps) (set! x.limit short-limit))
      (let
        [verdict (compare! x)]
        (when
          (= verdict verdict-alarm)
          (let
            [input (input-text! x before)]
            (set! x.last-text (str_cat.str-cat input "|" (& x.last-text))))
          (return verdict-alarm))
        (when
          (= verdict verdict-unknown)
          (set! result verdict-unknown)
          (+= x.unknown 1)
          (note-unknown! x))))
    result))

(define (note-unknown! [x : (&mut Exec)]) : unit
  (let
    [reason
      (cond
        [(or (= x.before.end end-unknown) (= x.before.end end-wild))
          x.before.info]
        [(or (= x.before.end end-steps) (= x.log.end end-steps))
          (reason! x "step limit")]
        [else x.log.info])]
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
  (set! x.assumed? false)
  (set! x.limit step-limit)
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
          (set! callee.output (output-index abi))
          (match abi
            [(ReturnStorage storage) (set! callee.output-bytes storage.bytes)]
            [_ unit])
          (set! callee.params (words params.len))
          (for [p (iterator.range 0 params.len)]
            (match (ir.compiler-ir-param-seq-borrow params p)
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
                  [(Some storage)
                    (set! callee.output storage.index)
                    (set! callee.output-bytes storage.bytes)]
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
  (note-writes! x)
  (note-reads! x)
  (set! x.measuring? true)
  (for [index (iterator.range 0 x.form-count)]
    (when
      (and
        (>= (array-ref x.callees index).output 0)
        (<= (array-ref x.callees index).output-bytes 24))
      (measure! x index)))
  (for [i (iterator.range 0 globals.len)]
    (match (& (array-ref globals.slots i))
      [(Global name _ (RuntimeGlobal initializer) _)
        (settle! x name initializer)]
      [_ unit]))
  (note-lengths! x)
  (set! x.measuring? false))

(define (listed-result [x : (& Exec)] [result : i64]) : i64
  (type-code x (& (ast.ast-type-segment-bases-get x.bases result))))

;; Which globals the program writes.
(define (note-writes! [x : (&mut Exec)]) : unit
  (for [slot (iterator.range 0 x.obj-count)]
    (when (global? x slot) (set! (array-ref x.obj-canon slot) unwritten)))
  (for [index (iterator.range 0 x.form-count)]
    (for [i (iterator.range 0 (array-ref x.callees index).effect-count)]
      (let
        [callee (& (array-ref x.callees index))]
        [slot (address-slot (effect callee i 1))]
        (when
          (and (= (effect callee i 0) 1) (< slot param-slots))
          (note-written! x slot))))
    ;; The list above ends at some length, this one doesn't.
    (let
      [f (replace! (array-ref x.forms index) (form-empty))]
      [slots (written-globals x (& f))]
      (for [i (iterator.range 0 (array-length slots))]
        (note-written! x (array-ref slots i)))
      (set! (array-ref x.forms index) f))))

(define (note-written! [x : (&mut Exec)] [slot : i64]) : unit
  (set! (array-ref x.obj-kind slot) obj-input)
  (set! (array-ref x.obj-canon slot) 0))

;; Which globals the current bodies read, and which functions they use as
;; values. Whether a global was read before and no longer is.
(define (note-reads! [x : (&mut Exec)]) : bool
  (let
    [was (words x.obj-count)]
    [dropped? : bool false]
    (for [slot (iterator.range 0 (array-length was))]
      (when
        (global? x slot)
        (set! (array-ref was slot) (array-ref x.obj-canon slot))
        (set!
          (array-ref x.obj-canon slot)
          (bit-or (array-ref x.obj-canon slot) unread))))
    (for [index (iterator.range 0 x.form-count)]
      (let
        [f (replace! (array-ref x.forms index) (form-empty))]
        [pc : i64 0]
        (while (< pc (array-length f.code))
          (let
            [op (array-ref f.code pc)]
            (when
              (and
                (or (= op op-load) (= op op-store) (= op op-gep))
                (= (array-ref f.code (+ pc 5)) k-var))
              (let
                [ty (array-ref f.types (array-ref f.code (+ pc 6)))]
                (when
                  (has? ty t-nominal)
                  (imap.insert-ref! (&mut x.handles) (ushr ty 16) 1)))))
          (for [i (iterator.range 0 (array-ref f.code (+ pc 4)))]
            (let
              [at (+ pc (+ 5 (* 2 i)))]
              [kind (array-ref f.code at)]
              [v (array-ref f.code (+ at 1))]
              [slot
                (cond
                  [(= kind k-cell) v]
                  [(= kind k-const) (address-slot v)]
                  [else -1])]
              (cond
                [(not (live-slot? x slot)) unit]
                [(= (array-ref x.obj-kind slot) obj-function)
                  (let
                    [taken
                      (imap.get-value-or
                        (& x.callee-index)
                        (- (array-ref x.obj-name slot) 1)
                        -1)]
                    (when
                      (>= taken 0)
                      (set! (array-ref x.callees taken).address-taken true)))]
                [(global? x slot)
                  (set!
                    (array-ref x.obj-canon slot)
                    (bit-and (array-ref x.obj-canon slot) (bit-not unread)))]
                [else unit])))
          (set! pc (array-ref f.code (+ pc 1))))
        (set! (array-ref x.forms index) f)))
    (for [slot (iterator.range 0 (array-length was))]
      (when
        (and
          (global? x slot)
          (!= (array-ref was slot) (array-ref x.obj-canon slot))
          (has? (array-ref x.obj-canon slot) unread))
        (set! dropped? true)))
    dropped?))

;; Whether a value is an address, for the values an initializer or a constructor
;; leaves.
(define (address? [v : i64]) : bool
  (and (>= (address-slot v) 0) (< (address-slot v) (* 2 slot-count))))

;; Run a function that returns up to three words in memory, such as a vector's
;; constructor, and note what the words are.
(define (measure! [x : (&mut Exec)] [index : i64]) : unit
  (let
    [output (array-ref x.callees index).output]
    [n (/ (array-ref x.callees index).output-bytes 8)]
    [f (replace! (array-ref x.forms index) (form-empty))]
    [params (smaller 60 (/ (array-length f.params) 2))]
    ;; a bit for each argument it can be, bit 60 for an address
    [fits (words 3)]
    [runs : i64 0]
    (for [i (iterator.range 0 3)]
      (set! (array-ref fits i) -1))
    (small-values! x (& f.consts))
    (for [seed (iterator.range 0 16)]
      (set! x.seed seed)
      (run! x (& f))
      (when
        (= x.log.end end-return)
        (+= runs 1)
        (for [i (iterator.range 0 n)]
          (let
            [v (word! x (+ (parameter! x (& f) output) (* 8 i)))]
            [bits : i64
              (if (address? v)
                (shl 1 60)
                0)]
            [defined? (= x.rmask 255)]
            (for [k (iterator.range 0 params)]
              (when
                (= (parameter! x (& f) k) v)
                (set! bits (bit-or bits (shl 1 k)))))
            (set!
              (array-ref fits i)
              (if defined?
                (bit-and (array-ref fits i) bits)
                0))))))
    (set! x.fault end-none)
    (set! (array-ref x.forms index) f)
    (when
      (> runs 1)
      (let
        [shape (words n)]
        (for [i (iterator.range 0 n)]
          (set!
            (array-ref shape i)
            (cond
              [(has? (array-ref fits i) (shl 1 60)) -2]
              [(= (array-ref fits i) 0) -1]
              [else
                (-
                  (bit-length
                    (bit-and (array-ref fits i) (- 0 (array-ref fits i))))
                  1)])))
        (set! (array-ref x.callees index).shape shape)))))

;; Run the initializer of a global. If nothing else writes it, a word that comes
;; out the same for every input is what the global holds, such as the length of
;; an array; an address is only known to be one.
(define (settle! [x : (&mut Exec)] [name : i64] [initializer : i64]) : unit
  (let
    [slot (global! x name)]
    [index (imap.get-value-or (& x.form-index) initializer -1)]
    [n (/ (+ (array-ref x.obj-size slot) 7) 8)]
    [unwritten? (has? (array-ref x.obj-canon slot) unwritten)]
    [flags : i64 (+ settled counted)]
    (when (or (< index 0) (> n 64)) (return unit))
    (let
      [f (replace! (array-ref x.forms index) (form-empty))]
      [output (array-ref x.callees index).output]
      [values (words n)]
      ;; 1 for an address, 2 for a word that varies
      [kinds (words n)]
      (small-values! x (& f.consts))
      (for [seed (iterator.range 0 8)]
        (set! x.seed seed)
        (run! x (& f))
        (when (!= x.log.end end-return) (set! flags 0) (break))
        (for [i (iterator.range 0 n)]
          (let
            [v
              (if (>= output 0)
                (word! x (+ (parameter! x (& f) output) (* 8 i)))
                (returned! x i))]
            [was (array-ref values i)]
            (set! (array-ref values i) v)
            (cond
              [(!= x.rmask 255) (set! (array-ref kinds i) 2)]
              [(address? v)
                (set! (array-ref kinds i) (larger 1 (array-ref kinds i)))]
              [(and (> seed 0) (!= v was)) (set! (array-ref kinds i) 2)]
              [else unit])))
        (when (> n 1) (note-length! x slot (array-ref values 1)))
        (when
          (or
            (!= n 3)
            (< (array-ref values 2) 0)
            (> (array-ref values 2) (array-ref values 1)))
          (set! flags (bit-and flags settled))))
      (set! (array-ref x.forms index) f)
      (set! x.fault end-none)
      (when (= flags 0) (return unit))
      (when
        (and
          (> n 1)
          (= (array-ref kinds 0) 1)
          (!= (array-ref kinds 1) 1)
          (has? (array-ref x.obj-type slot) t-inline-cell))
        (set! flags (+ flags array-cell)))
      (for [i (iterator.range 0 n)]
        (when
          (= (array-ref kinds i) 2)
          (set! flags (bit-and flags (bit-not settled))))
        (when
          (and unwritten? (= (array-ref kinds i) 0))
          (imap.insert-ref!
            (&mut x.fixed)
            (+ (slot-address slot) (* 8 i))
            (array-ref values i))))
      (unless unwritten? (set! flags (bit-and flags (bit-not settled))))
      (unless
        (has? flags array-cell)
        (set! flags (bit-and flags (bit-not counted))))
      (set!
        (array-ref x.obj-canon slot)
        (bit-or (array-ref x.obj-canon slot) flags)))))

;; Two array globals get the same length for a seed exactly if every run of a
;; function that writes one left the same length in both. The compiler proves
;; such pairs from the code; if it is wrong about one, some run shows it.
(define (note-length! [x : (&mut Exec)] [slot : i64] [length : i64]) : unit
  (set!
    (array-ref x.obj-lengths slot)
    (mix (array-ref x.obj-lengths slot) length)))

;; Run every function that itself writes globals, and note the lengths it leaves.
(define (note-lengths! [x : (&mut Exec)]) : unit
  (for [index (iterator.range 0 x.form-count)]
    (let
      [f (replace! (array-ref x.forms index) (form-empty))]
      [slots (written-globals x (& f))]
      (when
        (> (array-length slots) 0)
        (small-values! x (& f.consts))
        (for [i (iterator.range 0 (array-length slots))]
          (note-length! x (array-ref slots i) f.name))
        (for [seed (iterator.range 0 32)]
          (set! x.seed seed)
          (run! x (& f))
          (when
            (= x.log.end end-return)
            (for [i (iterator.range 0 (array-length slots))]
              (let
                [slot (array-ref slots i)]
                [address (+ (slot-address slot) 8)]
                [length
                  (if (written? x (memory-at x address) slot)
                    (word! x address)
                    -1)]
                (note-length! x slot length)))))
        (set! x.fault end-none))
      (set! (array-ref x.forms index) f))))

;; The globals `f` writes itself, not through a call.
(define (written-globals [x : (&mut Exec)] [f : (& ExecFn)]) : (__tl_dyn-array
    i64)
  (let
    [places (words f.vars)]
    [count : i64 0]
    (for [round (iterator.range 0 3)]
      (let
        [pc : i64 0]
        (while (< pc (array-length f.code))
          (let
            [op (array-ref f.code pc)]
            [o (+ pc 5)]
            [e (+ o (* 2 (array-ref f.code (+ pc 4))))]
            [slot
              (cond
                [(= op op-store-cell) (array-ref f.code e)]
                [(or
                    (= op op-store)
                    (= op op-copy-bytes)
                    (and (>= op op-zero) (<= op op-copy8)))
                  (address-slot (operand-place x f (& places) o))]
                [else -1])]
            (scan-places! x f (&mut places) pc)
            (when
              (and
                (= round 2)
                (>= slot 0)
                (< slot x.obj-count)
                (global? x slot)
                (not
                  (any? [i (iterator.range 0 count)]
                    (= (array-ref x.found i) slot))))
              (set! (array-ref x.found count) slot)
              (+= count 1)))
          (set! pc (array-ref f.code (+ pc 1))))))
    (resized (& x.found) count count)))

;; Word `i` of the result the last run returned.
(define (returned! [x : (&mut Exec)] [i : i64]) : i64
  (set! x.rmask 0)
  (for [at (iterator.range 0 x.log.count)]
    (when
      (and (= (cell (& x.log) at 0) rec-return) (= (cell (& x.log) at 1) i))
      (set! x.rmask (cell (& x.log) at 3))
      (return (cell (& x.log) at 2))))
  0)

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
  [func : (& ir.CompilerIrFunction)]) : String
  (let
    [name
      (match func
        [(Function name _ _ _ _ _ _) name])]
    [index (imap.get-value-or (& x.form-index) name -1)]
    [assumed? (replace! x.assumed? false)]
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
    (when
      assumed?
      (+= x.not-judged 1)
      (imap.insert-ref! (&mut x.partial) name 1)
      (set! (array-ref x.forms index) (form x func (string.copy pass)))
      (return ""))
    (let
      [after : ExecFn (form x func (string.copy pass))]
      [before (replace! (array-ref x.forms index) (form-empty))]
      [verdict : i64 (check! x (& before) (& after))]
      [text : String ""]
      (when
        (= verdict verdict-alarm)
        ;; Since the program was taken over, passes may have removed the last
        ;; read of a global; then what it holds no longer matters.
        (set! (array-ref x.forms index) after)
        (let
          [dropped? (note-reads! x)]
          (set! after (replace! (array-ref x.forms index) (form-empty)))
          (when dropped? (set! verdict (check! x (& before) (& after))))))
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
        "|not-judged="
        (string.int->string x.not-judged)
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
  (arena arena.Arena)
  ;; one state while a program is compiled, else none
  (exec (__tl_dyn-array Exec)))

(define hook : Hook
  (Hook 0 (arena.make) (__tl_make-array Exec 0)))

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

(define (hook-program!
  [bases : i64]
  [globals : (& ir.CompilerIrGlobalSeq)]
  [functions : (& ir.CompilerIrFunctionSeq)]
  [externs : (& ir.CompilerIrExternSeq)]
  [representations : (& ir.CompilerIrRepresentationIndex)]) : unit
  (when
    (enabled?)
    (in-arena
      hook.arena
      (when (= (array-length hook.exec) 0) (set! hook.exec (exec-new)))
      (set! (array-ref hook.exec 0).reps (own-representations representations))
      (program! (&mut (array-ref hook.exec 0)) bases globals functions externs))))

(define (own-representations [from : (& ir.CompilerIrRepresentationIndex)]) : ir.CompilerIrRepresentationIndex
  (let
    [own (ir.compiler-ir-representation-index-empty)]
    [n (array-length from.class-masks)]
    (set! own.word-counts (imap.clone-map (& from.word-counts)))
    (set! own.class-masks (resized (& from.class-masks) n n))
    own))

(define (hook-pass!
  [bases : i64]
  [pass : (& str)]
  [func : (& ir.CompilerIrFunction)]) : unit
  (when
    (and (enabled?) (> (array-length hook.exec) 0))
    (in-arena
      hook.arena
      (io.print-error (pass! (&mut (array-ref hook.exec 0)) bases pass func)))))

;; The compiler used a fact that holds for every caller but not for a free input.
;; The next step is not judged if it changed the function: only a run of the
;; callers could tell. `name` is the global the fact is about, or -1; there is no
;; assumption if this module found the fact itself, which `known` stands for.
;; The facts, and where `compiler_optimize` uses them:
;;   the length in a vector global fits its array: `opt-len-eq-len-fits?`
;;   an array global always has one length: `opt-len-eq-constant`,
;;     `opt-cl-collect-gep`, `opt-descriptor-length-collect-var`
;;   a global is never negative: `opt-nonneg-global?`
;;   a parameter is the same global in every call: `opt-arg-global-of-value`
;; Two more need no entry, because this module finds them out by itself in any
;; case: what a callee does, and which array globals are equally long.
(define (hook-assumption! [name : i64] [known : i64]) : unit
  (when
    (> (array-length hook.exec) 0)
    (let
      [x (&mut (array-ref hook.exec 0))]
      [slot (imap.get-value-or (& x.ids) (mix 1 name) -1)]
      (unless
        (and (>= slot 0) (has? (array-ref x.obj-canon slot) known))
        (set! x.assumed? true)))))

;; Ends the compile with exit status 3 when there was an alarm, unless the
;; variable's value is `report`.
(define (hook-finish!) : unit
  (when
    (enabled?)
    (in-arena
      hook.arena
      (io.print-error (summary-text (& (array-ref hook.exec 0)))))
    (when
      (and (= hook.state 2) (> (array-ref hook.exec 0).alarms 0))
      (io.platform-exit 3))
    (set! hook.exec (__tl_make-array Exec 0))
    (unsafe
      ;; The state above was the only use of this arena.
      ;; lint-allow: raw-arena-op -- the owner is a field, not a local.
      (arena.destroy (replace! hook.arena (arena.make))))))