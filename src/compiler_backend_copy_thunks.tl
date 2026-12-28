;; compiler_backend_copy_thunks.tl - Shared thunks for fixed-size memory
;; copies: their sizes, registry and text.
(import compiler_backend_state as be_state)
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.text_buf)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as backend_string_i64_map)
(import stdlib.string)
(import compiler_str_cat as str_cat)
(import compiler_owned_view as owned_view)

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

(define (compiler-backend-state-copy-thunk-bodies
  [state : be_state.CompilerBackendState]) : (__tl_dyn-array String)
  (let
    [data : be_state.CompilerBackendStateData
      (be_state.compiler-backend-state-data state)]
    data.copy-thunk-bodies))

(define (compiler-backend-state-set-copy-thunk-bodies!
  [state : be_state.CompilerBackendState]
  [bodies : (__tl_dyn-array String)]) : unit
  (unsafe
    (set!
      (deref (be_state.compiler-backend-state-ptr state)).copy-thunk-bodies
      bodies)))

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

;; Arena for the registry's map and the keys and bodies it holds. It is
;; created on first use and rewound by `compiler-backend-copy-thunks-reset!`,
;; so nothing registered for one program survives that program's emission.
;; The emit-time arenas cannot host the registry (they are rewound around
;; program composition, underneath it) and the state's long-lived lazy arena
;; must not either: its pages are never reclaimed, so every thunk table and
;; body would still be live after the compile.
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

;; Emit the body of a canonical thunk for `remaining` bytes (`remaining % 4 == 0`)
;; copying `0(src-reg)` -> `dst-bias(dst-reg)` using only `xmm-scratch`
;; (`movups`, `movsd`, `movss`). Neither `src-reg`, `dst-reg`, flags, nor any
;; other GP register is written.
(define (compiler-backend-emit-copy-bytes-chunks-canonical
  [dst-reg : (& str)]
  [src-reg : (& str)]
  [xmm-scratch : (& str)]
  [offset : i64]
  [remaining : i64]
  [dst-bias : i64]) : String
  (if (<= remaining 0)
    ""
    (let
      [src-disp : String
        (if (= offset 0)
          ""
          (string.int->string offset))]
      [dst-off : i64 (+ offset dst-bias)]
      [dst-disp : String
        (if (= dst-off 0)
          ""
          (string.int->string dst-off))]
      [chunk-xmm : String
        (if (string.eq xmm-scratch "%xmm2-5")
          (cond
            [(< remaining 16) "%xmm2"]
            [(= (bit-and (shr offset 4) 3) 0) "%xmm2"]
            [(= (bit-and (shr offset 4) 3) 1) "%xmm3"]
            [(= (bit-and (shr offset 4) 3) 2) "%xmm4"]
            [else "%xmm5"])
          (string.copy xmm-scratch))]
      (cond
        [(>= remaining 16)
          (str_cat.str-cat
            "    movups "
            src-disp
            "("
            src-reg
            "), "
            chunk-xmm
            "\n    movups "
            chunk-xmm
            ", "
            dst-disp
            "("
            dst-reg
            ")\n"
            (compiler-backend-emit-copy-bytes-chunks-canonical
              dst-reg
              src-reg
              xmm-scratch
              (+ offset 16)
              (- remaining 16)
              dst-bias))]
        [(>= remaining 8)
          (str_cat.str-cat
            "    movsd "
            src-disp
            "("
            src-reg
            "), "
            chunk-xmm
            "\n    movsd "
            chunk-xmm
            ", "
            dst-disp
            "("
            dst-reg
            ")\n"
            (compiler-backend-emit-copy-bytes-chunks-canonical
              dst-reg
              src-reg
              xmm-scratch
              (+ offset 8)
              (- remaining 8)
              dst-bias))]
        [else
          (str_cat.str-cat
            "    movss "
            src-disp
            "("
            src-reg
            "), "
            chunk-xmm
            "\n    movss "
            chunk-xmm
            ", "
            dst-disp
            "("
            dst-reg
            ")\n")]))))

;; Extract the exact XMM clobber bitmask (`1 << N` for `%xmmN`, rotating
;; `%xmm2-5` range by leading byte count, 0 for an empty body, or -1
;; fail-closed) from a canonical copy-thunk key (`bytes|src|dst|dst-bias|xmm`).
(define (compiler-backend-copy-thunk-key-xmm-mask
  [key : (& str)]
  [body : (& str)]) : i64
  (if (= (string.string-length body) 0)
    0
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
                (=
                  (be_state.compiler-backend-peephole-byte-at data (+ s 1))
                  120)
                (=
                  (be_state.compiler-backend-peephole-byte-at data (+ s 2))
                  109)
                (=
                  (be_state.compiler-backend-peephole-byte-at data (+ s 3))
                  109)))
            -1]
          [(or (= len 5) (= len 6))
            (let
              [d0 : i64
                (be_state.compiler-backend-peephole-byte-at data (+ s 4))]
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
          [else -1])))))

;; Register `key`'s thunk (its instruction text is `body`) and return the
;; symbol to call. The index is the registration order, so the symbols and the
;; emitted program text depend only on emission order.
(define (compiler-backend-copy-thunk-register
  [key : String]
  [body : String]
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
          [bodies : (__tl_dyn-array String)
            (compiler-backend-state-copy-thunk-bodies backend-state)]
          [xmm-mask : i64
            (compiler-backend-copy-thunk-key-xmm-mask (& key) (& body))]
          [masks : (__tl_dyn-array i64)
            (be_state.compiler-backend-state-copy-thunk-xmm-masks backend-state)]
          (if (< index (array-length bodies))
            (set! (array-ref bodies index) body)
            (begin
              (__tl_array-push! bodies body)
              (compiler-backend-state-set-copy-thunk-bodies!
                backend-state
                bodies)))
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

;; The emission's thunk text, in registration order, as a run of leaf
;; functions in the ordinary executable section. Debug/backtrace emissions
;; never register a thunk, so no `.cfi` or backtrace row describes code whose
;; crash site has no source line.
(define (compiler-backend-copy-thunk-text
  [program-index : be_state.CompilerBackendProgramIndex]) : String
  (if (<=
    (compiler-backend-state-copy-thunk-count program-index.backend-state)
    0)
    ""
    (let
      [bodies : (__tl_dyn-array String)
        (compiler-backend-state-copy-thunk-bodies program-index.backend-state)]
      [buf : text_buf.TextBuf (text_buf.append (text_buf.empty) "    .text\n")]
      (for [index
        (iterator.range
          0
          (compiler-backend-state-copy-thunk-count program-index.backend-state))]
        (set!
          buf
          (text_buf.append
            (text_buf.append
              (text_buf.append
                (text_buf.append buf "tl_copy_chunks_")
                (string.int->string index))
              ":\n")
            (str_cat.str-cat
              (owned_view.compiler-owned-element-view (& bodies) index)
              "    ret\n"))))
      (text_buf.render buf))))