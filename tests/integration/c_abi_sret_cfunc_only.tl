;; Only the imported function-pointer value declares this foreign signature.
;; Its canonical sret contract must survive a local alias, a parameter relay and
;; a null check.
(defstruct SretOnly
  (:repr c)
  (a u64)
  (b u64)
  (c u64))

(unsafe
  (extern maker (:symbol "tl_cabi_sret_only_maker") : (CFunc
    non-null
    (-> u64 SretOnly))))

(unsafe
  (extern maybe-maker (:symbol "tl_cabi_sret_only_maybe_maker") : (CFunc
    nullable
    (-> u64 SretOnly))))

(define (invoke [f : (CFunc non-null (-> u64 SretOnly))] [seed : u64]) : SretOnly
  (f seed))

(define (invoke-checked [f : (CFunc nullable (-> u64 SretOnly))] [seed : u64])
  (:cold) : SretOnly
  ((c-fn-check f) seed))

(define (main) : i64
  (let
    [first : SretOnly
      ((unsafe
          maker)
        (cast 7 : u64))]
    [alias : (CFunc non-null (-> u64 SretOnly))
      (unsafe
        maker)]
    [second : SretOnly (invoke alias (cast 11 : u64))]
    [third : SretOnly
      ((c-fn-check
          (unsafe
            maybe-maker))
        (cast 13 : u64))]
    [fourth : SretOnly
      (invoke-checked
        (unsafe
          maybe-maker)
        (cast 17 : u64))]
    (cond
      [(not (= first.a (cast 7 : u64))) 1]
      [(not (= first.b (cast 17 : u64))) 2]
      [(not (= first.c (cast 27 : u64))) 3]
      [(not (= second.a (cast 11 : u64))) 4]
      [(not (= second.b (cast 21 : u64))) 5]
      [(not (= second.c (cast 31 : u64))) 6]
      [(not (= third.a (cast 13 : u64))) 7]
      [(not (= third.b (cast 23 : u64))) 8]
      [(not (= third.c (cast 33 : u64))) 9]
      [(not (= fourth.a (cast 17 : u64))) 10]
      [(not (= fourth.b (cast 27 : u64))) 11]
      [(not (= fourth.c (cast 37 : u64))) 12]
      [else 42])))