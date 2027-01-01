;; compiler_backend_copy_thunks.tl - Shared thunks for fixed-size memory
;; copies: their sizes, registry and code.
(import compiler_abi as abi)
(import compiler_backend_state as be_state)
(import compiler_x64_mir_object as mir_obj)
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as backend_string_i64_map)
(import stdlib.string)
(import compiler_str_cat as str_cat)

(define (compiler-backend-copy-chunk-size [remaining : i64]) : i64
  (cond [(>= remaining 8) 8] [(>= remaining 4) 4] [(>= remaining 2) 2] [else 1]))

;; Provisioned thunk table size. Past it, copies stay inline: the cap keeps
;; the per-emission table a fixed allocation and the decision local.
(define compiler-backend-copy-thunk-capacity : i64
  8192)

(define (compiler-backend-state-copy-thunks
  [state : be_state.CompilerBackendState]) : backend_string_i64_map.Map
  (let
    [data : be_state.CompilerBackendStateData
      (be_state.compiler-backend-state-data state)]
    data.copy-thunks))

(define (compiler-backend-state-set-copy-thunks!
  [state : be_state.CompilerBackendState]
  [thunks : backend_string_i64_map.Map]) : unit
  (unsafe
    (set!
      (deref (be_state.compiler-backend-state-ptr state)).copy-thunks
      thunks)))

(define (compiler-backend-state-copy-thunk-keys
  [state : be_state.CompilerBackendState]) : (__tl_dyn-array String)
  (let
    [data : be_state.CompilerBackendStateData
      (be_state.compiler-backend-state-data state)]
    data.copy-thunk-keys))

(define (compiler-backend-state-set-copy-thunk-keys!
  [state : be_state.CompilerBackendState]
  [keys : (__tl_dyn-array String)]) : unit
  (unsafe
    (set!
      (deref (be_state.compiler-backend-state-ptr state)).copy-thunk-keys
      keys)))

(define (compiler-backend-state-copy-thunk-count
  [state : be_state.CompilerBackendState]) : i64
  (let
    [data : be_state.CompilerBackendStateData
      (be_state.compiler-backend-state-data state)]
    data.copy-thunk-count))

(define (compiler-backend-state-set-copy-thunk-count!
  [state : be_state.CompilerBackendState]
  [count : i64]) : unit
  (unsafe
    (set!
      (deref (be_state.compiler-backend-state-ptr state)).copy-thunk-count
      count)))

(define (compiler-backend-copy-thunk-size-count
  [state : be_state.CompilerBackendState]
  [bytes : i64]) : i64
  (let
    [data : be_state.CompilerBackendStateData
      (be_state.compiler-backend-state-data state)]
    [counts : (__tl_dyn-array i64) data.copy-thunk-size-counts]
    [len : i64 (array-length counts)]
    (if (= len 0)
      2
      (let
        [bucket : i64 (be_state.compiler-backend-copy-thunk-size-bucket bytes)]
        (if (and (>= bucket 0) (< bucket len))
          (array-ref counts bucket)
          0)))))

;; Arena for the registry's map and the keys it holds. It is
;; created on first use and rewound by `compiler-backend-copy-thunks-reset!`,
;; so nothing registered for one program survives that program's emission.
;; The emit-time arenas cannot host the registry (they are rewound around
;; program composition, underneath it) and the state's long-lived lazy arena
;; must not either: its pages are never reclaimed, so every thunk table and
;; key would still be live after the compile.
(define (compiler-backend-copy-thunk-arena-ensure!
  [state : be_state.CompilerBackendState]) : arena.Arena
  (let
    [data : (MutPtr be_state.CompilerBackendStateData)
      (be_state.compiler-backend-state-ptr state)]
    (unsafe
      (if (= (deref data).copy-thunk-arena 0)
        (let
          [home : arena.Arena (arena.current)]
          [owner : arena.Arena
            (unsafe
              (arena.from-raw-handle (arena.tl_arena_make_small)))]
          ;; lint-allow: raw-arena-op -- moved from the audited compiler_backend module.
          [_set-owner : unit (arena.set! owner)]
          [mark : arena.ArenaMark (arena.mark)]
          ;; lint-allow: raw-arena-op -- moved from the audited compiler_backend module.
          (arena.set! home)
          (set! (deref data).copy-thunk-arena (arena.raw-handle owner))
          (set! (deref data).copy-thunk-mark (arena.mark-raw-handle mark))
          owner)
        (unsafe
          (arena.from-raw-handle (deref data).copy-thunk-arena))))))

(define (compiler-backend-copy-thunk-registered?
  [key : (& str)]
  [backend-state : be_state.CompilerBackendState]) : bool
  (let
    [seen : backend_string_i64_map.Map
      (compiler-backend-state-copy-thunks backend-state)]
    (match (backend_string_i64_map.get-borrowed (& seen) key)
      [(LookupFound _) true]
      [(LookupMissing) false])))

;; Extract the exact XMM clobber bitmask (`1 << N` for `%xmmN`, rotating
;; `%xmm2-5` range by leading byte count, or -1 fail-closed) from a canonical
;; copy-thunk key (`bytes|src|dst|dst-bias|xmm`).
(define (compiler-backend-copy-thunk-key-xmm-mask [key : (& str)]) : i64
  (let
    [klen : i64 (string.string-length key)]
    [data : (Ptr u8)
      (unsafe
        (string-data key))]
    [bar : i64 (- klen 1)]
    (while (and
      (>= bar 0)
      (!= (be_state.compiler-backend-peephole-byte-at data bar) 124))
      (-= bar 1))
    (let
      [s : i64 (+ bar 1)]
      [len : i64 (- klen s)]
      (cond
        [(not
            (and
              (>= len 5)
              (= (be_state.compiler-backend-peephole-byte-at data s) 37)
              (= (be_state.compiler-backend-peephole-byte-at data (+ s 1)) 120)
              (= (be_state.compiler-backend-peephole-byte-at data (+ s 2)) 109)
              (= (be_state.compiler-backend-peephole-byte-at data (+ s 3)) 109)))
          -1]
        [(or (= len 5) (= len 6))
          (let
            [d0 : i64 (be_state.compiler-backend-peephole-byte-at data (+ s 4))]
            (cond
              [(or (< d0 48) (> d0 57)) -1]
              [(= len 5) (shl 1 (- d0 48))]
              [else
                (let
                  [d1 : i64
                    (be_state.compiler-backend-peephole-byte-at data (+ s 5))]
                  (if (or (< d1 48) (> d1 57))
                    -1
                    (let
                      [reg : i64 (+ (* (- d0 48) 10) (- d1 48))]
                      (if (< reg 16)
                        (shl 1 reg)
                        -1))))]))]
        [(and
            (= len 7)
            (= (be_state.compiler-backend-peephole-byte-at data (+ s 4)) 50)
            (= (be_state.compiler-backend-peephole-byte-at data (+ s 5)) 45)
            (= (be_state.compiler-backend-peephole-byte-at data (+ s 6)) 53))
          (let
            [i : i64 0]
            [bytes : i64 0]
            [ok : bool true]
            (while (and
              ok
              (< i bar)
              (!= (be_state.compiler-backend-peephole-byte-at data i) 124))
              (let
                [ch : i64 (be_state.compiler-backend-peephole-byte-at data i)]
                (if (and (>= ch 48) (<= ch 57))
                  (set!
                    bytes
                    (if (< bytes 64)
                      (+ (* bytes 10) (- ch 48))
                      64))
                  (set! ok false)))
              (+= i 1))
            (cond
              [(or
                  (not ok)
                  (= i 0)
                  (<= bytes 0)
                  (!= (be_state.compiler-backend-peephole-byte-at data i) 124))
                -1]
              [(>= bytes 64) 60]
              [(>= bytes 48) 28]
              [(>= bytes 32) 12]
              [else 4]))]
        [else -1]))))

;; Register `key`'s thunk and return the symbol to call. The index is the
;; registration order, so the symbols and the emitted program depend only on
;; emission order.
(define (compiler-backend-copy-thunk-register
  [key : String]
  [backend-state : be_state.CompilerBackendState]) : String
  (let
    [seen : backend_string_i64_map.Map
      (compiler-backend-state-copy-thunks backend-state)]
    (match (backend_string_i64_map.get-borrowed (& seen) (& key))
      [(LookupFound index)
        (str_cat.str-cat "tl_copy_chunks_" (string.int->string index))]
      [(LookupMissing)
        (let
          [index : i64 (compiler-backend-state-copy-thunk-count backend-state)]
          [keys : (__tl_dyn-array String)
            (compiler-backend-state-copy-thunk-keys backend-state)]
          [xmm-mask : i64 (compiler-backend-copy-thunk-key-xmm-mask (& key))]
          [masks : (__tl_dyn-array i64)
            (be_state.compiler-backend-state-copy-thunk-xmm-masks backend-state)]
          (if (< index (array-length keys))
            (set! (array-ref keys index) (string.copy (& key)))
            (begin
              (__tl_array-push! keys (string.copy (& key)))
              (compiler-backend-state-set-copy-thunk-keys! backend-state keys)))
          (if (< index (array-length masks))
            (set! (array-ref masks index) xmm-mask)
            (begin
              (__tl_array-push! masks xmm-mask)
              (be_state.compiler-backend-state-set-copy-thunk-xmm-masks!
                backend-state
                masks)))
          (backend_string_i64_map.insert-ref! (&mut seen) key index)
          (compiler-backend-state-set-copy-thunks! backend-state seen)
          (compiler-backend-state-set-copy-thunk-count!
            backend-state
            (+ index 1))
          (str_cat.str-cat "tl_copy_chunks_" (string.int->string index)))])))

;; The integer that starts at `start` of `text`.
(define (parse-decimal [text : (& str)] [start : i64]) : i64
  (let
    [negative? : bool (= (string.string-ref text start) '-')]
    [at : i64 start]
    [value : i64 0]
    (when negative? (+= at 1))
    (while (and
      (< at (string.string-length text))
      (>= (string.string-ref text at) '0')
      (<= (string.string-ref text at) '9'))
      (set!
        value
        (+ (* value 10) (- (cast (string.string-ref text at) : i64) 48)))
      (+= at 1))
    (if negative?
      (- 0 value)
      value)))

;; Commit the leaf function `tl_copy_chunks_<index>` that `key` describes: it
;; copies 0(src) to bias(dst) in 16, 8 and 4 byte chunks and writes the
;; key's XMM registers only, neither another register nor the flags.
(define (commit-copy-thunk!
  [sink : mir_obj.MirDataSinkHandle]
  [index : i64]
  [key : (& str)]) : unit
  (let
    [src-at : i64 (+ (string.index-of-byte key 0 124) 1)]
    [dst-at : i64 (+ (string.index-of-byte key src-at 124) 1)]
    [bias-at : i64 (+ (string.index-of-byte key dst-at 124) 1)]
    [xmm-at : i64 (+ (string.index-of-byte key bias-at 124) 1)]
    [size : i64 (parse-decimal key 0)]
    ;; Owned text: a string view's header stays allocated for the whole process.
    [src : i64
      (abi.compiler-abi-gp-register-id-from-spelling
        (& (string.substring key src-at (- (- dst-at src-at) 1))))]
    [dst : i64
      (abi.compiler-abi-gp-register-id-from-spelling
        (& (string.substring key dst-at (- (- bias-at dst-at) 1))))]
    [bias : i64 (parse-decimal key bias-at)]
    ;; `%xmm2-5` rotates through four registers.
    [xmm : i64 (parse-decimal key (+ xmm-at 4))]
    [rotate? : bool (>= (string.index-of-byte key xmm-at 45) 0)]
    [b : mir_obj.MirFnBuilder
      (mir_obj.mir-fn-builder-with-capacity (+ (/ size 8) 4))]
    [offset : i64 0]
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (while (< offset size)
      (let
        [left : i64 (- size offset)]
        [chunk : i64 (cond [(>= left 16) 16] [(>= left 8) 8] [else 4])]
        [width : i64
          (if (= chunk 8)
            8
            4)]
        [flags : i64
          (if (= chunk 16)
            mir_obj.mir-fp-vec-flag
            0)]
        [reg : i64
          (if (and rotate? (= chunk 16))
            (+ xmm (bit-and (shr offset 4) 3))
            xmm)]
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b)
          mir_obj.mir-op-fp
          width
          mir_obj.mir-fp-load
          reg
          src
          mir_obj.mir-no-reg
          0
          flags
          offset)
        (mir_obj.mir-fn-builder-push-instr!
          (&mut b)
          mir_obj.mir-op-fp
          width
          mir_obj.mir-fp-store
          mir_obj.mir-no-reg
          dst
          reg
          0
          flags
          (+ offset bias))
        (+= offset chunk)))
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
    (set! b.local? true)
    (set! b.keep-shape? true)
    (mir_obj.mir-fn-builder-commit!
      sink
      (& (str_cat.str-cat "tl_copy_chunks_" (string.int->string index)))
      false
      false
      1
      (& b))))

;; Commit the emission's thunks, in registration order. They have no debug
;; function: under `--debug` an ELF thunk has only a line-0 row, without
;; `.cfi` or a backtrace row.
(define (compiler-backend-commit-copy-thunks!
  [state : be_state.CompilerBackendState]) : unit
  (let
    [keys : (__tl_dyn-array String)
      (compiler-backend-state-copy-thunk-keys state)]
    (for [index
      (iterator.range 0 (compiler-backend-state-copy-thunk-count state))]
      (commit-copy-thunk!
        (mir_obj.mir-data-sink-from-address
          (be_state.compiler-backend-state-mir-data-sink-address state))
        index
        (& (array-ref keys index))))))