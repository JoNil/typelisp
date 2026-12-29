;; A C function used as a function value still uses the target C ABI for its
;; aggregate arguments and results (#11657). The callers are cold, so each call
;; goes through the function value.
(import c_abi_extern_value_decoy as decoy)
(import c_abi_extern_value_dep as dep)

;; 16 bytes: two registers on SysV, by reference and through sret on Win64.
(defstruct Pair
  (:repr c)
  (a u64)
  (b u64))

;; 16 bytes: two SSE registers on SysV, memory on Win64.
(defstruct Doubles
  (:repr c)
  (a f64)
  (b f64))

;; 8 bytes: one SSE register on SysV, one integer register on Win64.
(defstruct Floats
  (:repr c)
  (a f32)
  (b f32))

;; 16 bytes: RAX and XMM0 on SysV, memory on Win64.
(defstruct Mixed
  (:repr c)
  (a i64)
  (b f64))

;; 12 bytes: two registers on SysV, memory on Win64.
(defstruct Words
  (:repr c)
  (a i32)
  (b i32)
  (c i32))

;; 3 bytes: one register on SysV, memory on Win64.
(defstruct Bytes
  (:repr c)
  (a u8)
  (b u8)
  (c u8))

(unsafe
  (extern (pair-make [n : i64]) : Pair (:symbol "cabi_value_pair_make")))

(unsafe
  (extern (pair-score [k : i64] [p : Pair] [m : i64]) : i64 (:symbol "cabi_value_pair_score")))

(unsafe
  (extern (doubles-make [n : i64]) : Doubles (:symbol "cabi_value_doubles_make")))

(unsafe
  (extern (doubles-score [k : i64] [p : Doubles] [m : i64]) : i64 (:symbol "cabi_value_doubles_score")))

(unsafe
  (extern (floats-make [n : i64]) : Floats (:symbol "cabi_value_floats_make")))

(unsafe
  (extern (floats-score [k : i64] [p : Floats] [m : i64]) : i64 (:symbol "cabi_value_floats_score")))

(unsafe
  (extern (mixed-make [n : i64]) : Mixed (:symbol "cabi_value_mixed_make")))

(unsafe
  (extern (mixed-score [k : i64] [p : Mixed] [m : i64]) : i64 (:symbol "cabi_value_mixed_score")))

(unsafe
  (extern (words-make [n : i64]) : Words (:symbol "cabi_value_words_make")))

(unsafe
  (extern (words-score [k : i64] [p : Words] [m : i64]) : i64 (:symbol "cabi_value_words_score")))

(unsafe
  (extern (bytes-make [n : i64]) : Bytes (:symbol "cabi_value_bytes_make")))

(unsafe
  (extern (bytes-score [k : i64] [p : Bytes] [m : i64]) : i64 (:symbol "cabi_value_bytes_score")))

;; A one-word float struct, with later floats past the last SSE argument register.
(defstruct Single
  (:repr c)
  (a f64))

(unsafe
  (extern (single-score
    [s : Single]
    [a : f64]
    [b : f64]
    [c : f64]
    [d : f64]
    [e : f64]
    [f : f64]
    [g : f64]
    [h : f64]
    [last : Single]) : i64 (:symbol "cabi_value_single_score")))

(define (score-single
  [score : (-> Single f64 f64 f64 f64 f64 f64 f64 f64 Single i64)]
  [value : Single])
  (:cold) : i64
  (score value 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 value))

(define (make-pair [make : (-> i64 Pair)])
  (:cold) : Pair
  (make 7))

(define (score-pair [score : (-> i64 Pair i64 i64)] [value : Pair])
  (:cold) : i64
  (score 3 value 2))

(define (make-doubles [make : (-> i64 Doubles)])
  (:cold) : Doubles
  (make 7))

(define (score-doubles [score : (-> i64 Doubles i64 i64)] [value : Doubles])
  (:cold) : i64
  (score 3 value 2))

(define (make-floats [make : (-> i64 Floats)])
  (:cold) : Floats
  (make 7))

(define (score-floats [score : (-> i64 Floats i64 i64)] [value : Floats])
  (:cold) : i64
  (score 3 value 2))

(define (make-mixed [make : (-> i64 Mixed)])
  (:cold) : Mixed
  (make 7))

(define (score-mixed [score : (-> i64 Mixed i64 i64)] [value : Mixed])
  (:cold) : i64
  (score 3 value 2))

(define (make-words [make : (-> i64 Words)])
  (:cold) : Words
  (make 7))

(define (score-words [score : (-> i64 Words i64 i64)] [value : Words])
  (:cold) : i64
  (score 3 value 2))

(define (make-bytes [make : (-> i64 Bytes)])
  (:cold) : Bytes
  (make 7))

(define (score-bytes [score : (-> i64 Bytes i64 i64)] [value : Bytes])
  (:cold) : i64
  (score 3 value 2))

;; 24 bytes: memory on both targets.
(define (make-triple [make : (-> i64 dep.Triple)])
  (:cold) : dep.Triple
  (make 7))

(define (score-triple
  [score : (-> i64 dep.Triple i64 i64)]
  [value : dep.Triple])
  (:cold) : i64
  (score 3 value 2))

(defstruct Handlers
  (make (-> i64 Pair))
  (score (-> i64 Pair i64 i64)))

(define (handlers)
  (:cold) : Handlers
  (Handlers
    (unsafe
      pair-make)
    (unsafe
      pair-score)))

(define global-make : (-> i64 Doubles)
  (unsafe
    doubles-make))

;; `early` runs at startup and calls through a global declared after it, which is
;; only safe because `late`, a C extern's function value, is static data.
(define (call-late)
  (:cold) : i64
  (late 3 (Pair (cast 4 : u64) (cast 5 : u64)) 2))

(define early : i64
  (call-late))
(define late : (-> i64 Pair i64 i64)
  (unsafe
    pair-score))

(define (choose [wide : bool])
  (:cold) : (-> i64 dep.Triple i64 i64)
  (if wide
    (unsafe
      dep.triple-score)
    (lambda ([_k : i64] [_t : dep.Triple] [_m : i64]) : i64
      0)))

;; A struct of two words goes wholly in registers or wholly on the stack (#11727).
;; Each call leaves it fewer registers than it needs.
(defstruct Flipped
  (:repr c)
  (a f64)
  (b i64))

(unsafe
  (extern (split-ints
    [i1 : i64]
    [i2 : i64]
    [i3 : i64]
    [i4 : i64]
    [i5 : i64]
    [s : Pair]
    [t : i64]) : i64 (:symbol "cabi_value_split_ints")))

(unsafe
  (extern (split-ints-pair
    [i1 : i64]
    [i2 : i64]
    [i3 : i64]
    [i4 : i64]
    [i5 : i64]
    [s : Pair]
    [t : i64]) : Pair (:symbol "cabi_value_split_ints_pair")))

(unsafe
  (extern (split-floats
    [d1 : f64]
    [d2 : f64]
    [d3 : f64]
    [d4 : f64]
    [d5 : f64]
    [d6 : f64]
    [d7 : f64]
    [s : Doubles]
    [t : f64]) : i64 (:symbol "cabi_value_split_floats")))

(unsafe
  (extern (mixed-no-ints
    [i1 : i64]
    [i2 : i64]
    [i3 : i64]
    [i4 : i64]
    [i5 : i64]
    [i6 : i64]
    [s : Mixed]
    [t : f64]
    [u : i64]) : i64 (:symbol "cabi_value_mixed_no_ints")))

(unsafe
  (extern (mixed-no-floats
    [d1 : f64]
    [d2 : f64]
    [d3 : f64]
    [d4 : f64]
    [d5 : f64]
    [d6 : f64]
    [d7 : f64]
    [d8 : f64]
    [s : Mixed]
    [t : f64]
    [u : i64]) : i64 (:symbol "cabi_value_mixed_no_floats")))

(unsafe
  (extern (flipped-no-ints
    [i1 : i64]
    [i2 : i64]
    [i3 : i64]
    [i4 : i64]
    [i5 : i64]
    [i6 : i64]
    [s : Flipped]
    [t : f64]
    [u : i64]) : i64 (:symbol "cabi_value_flipped_no_ints")))

(unsafe
  (extern (flipped-no-floats
    [d1 : f64]
    [d2 : f64]
    [d3 : f64]
    [d4 : f64]
    [d5 : f64]
    [d6 : f64]
    [d7 : f64]
    [d8 : f64]
    [s : Flipped]
    [t : f64]
    [u : i64]) : i64 (:symbol "cabi_value_flipped_no_floats")))

(unsafe
  (extern (ints-triple [i1 : i64] [i2 : i64] [i3 : i64]) : dep.Triple (:symbol "cabi_value_ints_triple")))

(unsafe
  (extern (pair-triple [i1 : i64] [i2 : i64] [s : Pair]) : dep.Triple (:symbol "cabi_value_pair_triple")))

(define (call-split-ints [f : (-> i64 i64 i64 i64 i64 Pair i64 i64)] [s : Pair])
  (:cold) : i64
  (f 1 2 3 4 5 s 8))

(define (call-split-ints-pair
  [f : (-> i64 i64 i64 i64 i64 Pair i64 Pair)]
  [s : Pair])
  (:cold) : Pair
  (f 1 2 3 4 5 s 8))

(define (call-split-floats
  [f : (-> f64 f64 f64 f64 f64 f64 f64 Doubles f64 i64)]
  [s : Doubles])
  (:cold) : i64
  (f 1.0 2.0 3.0 4.0 5.0 6.0 7.0 s 8.0))

(define (call-mixed-no-ints
  [f : (-> i64 i64 i64 i64 i64 i64 Mixed f64 i64 i64)]
  [s : Mixed])
  (:cold) : i64
  (f 1 2 3 4 5 6 s 8.0 9))

(define (call-mixed-no-floats
  [f : (-> f64 f64 f64 f64 f64 f64 f64 f64 Mixed f64 i64 i64)]
  [s : Mixed])
  (:cold) : i64
  (f 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 s 8.0 9))

(define (call-flipped-no-ints
  [f : (-> i64 i64 i64 i64 i64 i64 Flipped f64 i64 i64)]
  [s : Flipped])
  (:cold) : i64
  (f 1 2 3 4 5 6 s 8.0 9))

(define (call-flipped-no-floats
  [f : (-> f64 f64 f64 f64 f64 f64 f64 f64 Flipped f64 i64 i64)]
  [s : Flipped])
  (:cold) : i64
  (f 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 s 8.0 9))

(define (call-ints-triple [f : (-> i64 i64 i64 dep.Triple)])
  (:cold) : dep.Triple
  (f 1 2 3))

(define (call-pair-triple [f : (-> i64 i64 Pair dep.Triple)] [s : Pair])
  (:cold) : dep.Triple
  (f 1 2 s))

(define (split-args) : i64
  (let
    [pair : Pair (Pair (cast 6 : u64) (cast 7 : u64))]
    [mixed : Mixed (Mixed 6 7.0)]
    [flipped : Flipped (Flipped 6.0 7)]
    [result-pair : Pair
      (call-split-ints-pair
        (unsafe
          split-ints-pair)
        pair)]
    [ints : dep.Triple
      (call-ints-triple
        (unsafe
          ints-triple))]
    [paired : dep.Triple
      (call-pair-triple
        (unsafe
          pair-triple)
        pair)]
    (cond
      [(!=
          (call-split-ints
            (unsafe
              split-ints)
            pair)
          15678)
        22]
      [(or
          (!= result-pair.a (cast 1567 : u64))
          (!= result-pair.b (cast 8 : u64)))
        23]
      [(!=
          (call-split-floats
            (unsafe
              split-floats)
            (Doubles 6.0 7.0))
          28678)
        24]
      [(!=
          (call-mixed-no-ints
            (unsafe
              mixed-no-ints)
            mixed)
          216789)
        25]
      [(!=
          (call-mixed-no-floats
            (unsafe
              mixed-no-floats)
            mixed)
          366789)
        26]
      [(!=
          (call-flipped-no-ints
            (unsafe
              flipped-no-ints)
            flipped)
          216789)
        27]
      [(!=
          (call-flipped-no-floats
            (unsafe
              flipped-no-floats)
            flipped)
          366789)
        28]
      [(or (!= ints.a 1) (!= ints.b 2) (!= ints.c 3)) 29]
      [(or (!= paired.a 3) (!= paired.b 6) (!= paired.c 7)) 30]
      [else 42])))

(define (main) : i64
  (let
    [pair : Pair
      (make-pair
        (unsafe
          pair-make))]
    [doubles : Doubles
      (make-doubles
        (unsafe
          doubles-make))]
    [floats : Floats
      (make-floats
        (unsafe
          floats-make))]
    [mixed : Mixed
      (make-mixed
        (unsafe
          mixed-make))]
    [words : Words
      (make-words
        (unsafe
          words-make))]
    [bytes : Bytes
      (make-bytes
        (unsafe
          bytes-make))]
    [triple : dep.Triple
      (make-triple
        (unsafe
          dep.triple-make))]
    [returned : dep.Triple (make-triple (dep.maker))]
    [held : Handlers (handlers)]
    [field : Pair (make-pair held.make)]
    [global : Doubles (make-doubles global-make)]
    (cond
      [(or (!= pair.a (cast 8 : u64)) (!= pair.b (cast 14 : u64))) 1]
      [(!=
          (score-pair
            (unsafe
              pair-score)
            (Pair (cast 4 : u64) (cast 5 : u64)))
          3047)
        2]
      [(or (!= doubles.a 7.5) (!= doubles.b 14.0)) 3]
      [(!=
          (score-doubles
            (unsafe
              doubles-score)
            (Doubles 4.0 5.0))
          3047)
        4]
      [(or (!= floats.a (cast 7.5 : f32)) (!= floats.b (cast 14.0 : f32))) 5]
      [(!=
          (score-floats
            (unsafe
              floats-score)
            (Floats (cast 4.0 : f32) (cast 5.0 : f32)))
          3047)
        6]
      [(or (!= mixed.a 10) (!= mixed.b 3.5)) 7]
      [(!=
          (score-mixed
            (unsafe
              mixed-score)
            (Mixed 4 2.5))
          3047)
        8]
      [(or
          (!= words.a (cast 7 : i32))
          (!= words.b (cast -7 : i32))
          (!= words.c (cast 9 : i32)))
        9]
      [(!=
          (score-words
            (unsafe
              words-score)
            (Words (cast 4 : i32) (cast 5 : i32) (cast 6 : i32)))
          3458)
        10]
      [(or
          (!= bytes.a (cast 7 : u8))
          (!= bytes.b (cast 8 : u8))
          (!= bytes.c (cast 9 : u8)))
        11]
      [(!=
          (score-bytes
            (unsafe
              bytes-score)
            (Bytes (cast 4 : u8) (cast 5 : u8) (cast 6 : u8)))
          3458)
        12]
      [(or (!= triple.a 7) (!= triple.b 8) (!= triple.c 9)) 13]
      [(or (!= returned.a 7) (!= returned.b 8) (!= returned.c 9)) 14]
      [(!= (score-triple (choose true) (dep.Triple 4 5 6)) 3458) 15]
      [(or (!= field.a (cast 8 : u64)) (!= field.b (cast 14 : u64))) 16]
      [(!= (score-pair held.score (Pair (cast 4 : u64) (cast 5 : u64))) 3047)
        17]
      [(or (!= global.a 7.5) (!= global.b 14.0)) 18]
      [(!= early 3047) 19]
      [(!= decoy.triple-make 7) 20]
      [(!=
          (score-single
            (unsafe
              single-score)
            (Single 5.0))
          92045)
        21]
      [else (split-args)])))