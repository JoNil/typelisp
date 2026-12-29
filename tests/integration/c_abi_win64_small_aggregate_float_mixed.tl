(defstruct Vec2
  (:repr c)
  (x f32)
  (y f32))

(defstruct Mix8
  (:repr c)
  (tag u32)
  (value f32))

(unsafe
  (extern (vec2-score [arg : Vec2] [tag : u64]) : i64 (:symbol "tl_cabi_vec2_score")))

(unsafe
  (extern (vec2-make [tag : u64]) : Vec2 (:symbol "tl_cabi_vec2_make")))

(unsafe
  (extern vec2-maker (:symbol "tl_cabi_vec2_make_ptr") : (CFunc
    non-null
    (-> u64 Vec2))))

(unsafe
  (extern (mix8-score [arg : Mix8] [tag : u64]) : i64 (:symbol "tl_cabi_mix8_score")))

(unsafe
  (extern (mix8-make [tag : u32]) : Mix8 (:symbol "tl_cabi_mix8_make")))

(unsafe
  (extern mix8-maker (:symbol "tl_cabi_mix8_make_ptr") : (CFunc
    non-null
    (-> u32 Mix8))))

(define (main) : i64
  (let
    [direct-vec : Vec2 (Vec2 1.5 2.25)]
    [direct-vec-score : i64
      (let
        [tag : u64 (cast 7 : u64)]
        (unsafe
          (vec2-score direct-vec tag)))]
    [returned-vec : Vec2
      (let
        [tag : u64 (cast 3 : u64)]
        (unsafe
          (vec2-make tag)))]
    [returned-vec-score : i64
      (let
        [tag : u64 (cast 3 : u64)]
        (unsafe
          (vec2-score returned-vec tag)))]
    [indirect-vec : Vec2
      ((unsafe
          vec2-maker)
        (cast 5 : u64))]
    [indirect-vec-score : i64
      (let
        [tag : u64 (cast 5 : u64)]
        (unsafe
          (vec2-score indirect-vec tag)))]
    [direct-mix : Mix8 (Mix8 (cast 11 : u32) 6.5)]
    [direct-mix-score : i64
      (let
        [tag : u64 (cast 11 : u64)]
        (unsafe
          (mix8-score direct-mix tag)))]
    [returned-mix : Mix8
      (let
        [tag : u32 (cast 17 : u32)]
        (unsafe
          (mix8-make tag)))]
    [returned-mix-score : i64
      (let
        [tag : u64 (cast 17 : u64)]
        (unsafe
          (mix8-score returned-mix tag)))]
    [indirect-mix : Mix8
      ((unsafe
          mix8-maker)
        (cast 19 : u32))]
    [indirect-mix-score : i64
      (let
        [tag : u64 (cast 19 : u64)]
        (unsafe
          (mix8-score indirect-mix tag)))]
    (cond
      [(not (= direct-vec-score 11)) 1]
      [(not (= returned-vec-score 12)) 2]
      [(not (= indirect-vec-score 13)) 3]
      [(not (= direct-mix-score 14)) 4]
      [(not (= returned-mix-score 15)) 5]
      [(not (= indirect-mix-score 16)) 6]
      [else 42])))