(defstruct WideArg
  (:repr c)
  (a u64)
  (b f64))

(unsafe
  (extern (wide-arg-score [arg : WideArg] [tag : u64]) : i64 (:symbol "tl_cabi_wide_arg_score")))

(unsafe
  (extern wide-arg-scorer (:symbol "tl_cabi_wide_arg_score_ptr") : (CFunc
    non-null
    (-> WideArg u64 i64))))

(define (main) : i64
  (let
    [direct-arg : WideArg (WideArg (cast 10 : u64) 1.5)]
    [ptr-arg : WideArg (WideArg (cast 20 : u64) 2.5)]
    [direct : i64
      (let
        [tag : u64 (cast 7 : u64)]
        (unsafe
          (wide-arg-score direct-arg tag)))]
    [via-ptr : i64
      ((unsafe
          wide-arg-scorer)
        ptr-arg
        (cast 5 : u64))]
    (cond [(not (= direct 32)) 1] [(not (= via-ptr 75)) 2] [else 42])))