;; The checker's former marker names are ordinary names: fields, functions,
;; parameters and locals (#12591).
(defstruct Fields
  (__tl_active_region i64)
  (__tl_return_type i64)
  (__tl_loop_target i64)
  (__tl_hygiene_global_boundary i64)
  (__tl_unsafe_context i64)
  (__tl_cleanup_owner i64)
  (__tl_ordinary_arena_owner i64)
  (__tl_atomic_arena_owner i64))

(define (__tl_active_region [__tl_return_type : i64]) : (Box i64)
  (box __tl_return_type))

(define (__tl_return_type [__tl_active_region : i64]) : (Box i64)
  (return (box __tl_active_region)))

(define (__tl_loop_target [__tl_hygiene_global_boundary : i64]) : i64
  (+ __tl_hygiene_global_boundary 1))

(define (__tl_hygiene_global_boundary [__tl_loop_target : i64]) : i64
  (+= __tl_loop_target 1)
  __tl_loop_target)

(define (__tl_unsafe_context [__tl_cleanup_owner : i64]) : i64
  __tl_cleanup_owner)

(define (__tl_cleanup_owner [__tl_unsafe_context : i64]) : i64
  __tl_unsafe_context)

(define (__tl_ordinary_arena_owner [__tl_atomic_arena_owner : i64]) : i64
  __tl_atomic_arena_owner)

(define (__tl_atomic_arena_owner [__tl_ordinary_arena_owner : i64]) : i64
  __tl_ordinary_arena_owner)

(define (total [fields : Fields]) : i64
  (+
    (+
      (+ fields.__tl_active_region fields.__tl_return_type)
      (+ fields.__tl_loop_target fields.__tl_hygiene_global_boundary))
    (+
      (+ fields.__tl_unsafe_context fields.__tl_cleanup_owner)
      (+ fields.__tl_ordinary_arena_owner fields.__tl_atomic_arena_owner))))

(define (main) : i64
  (let
    [__tl_active_region : i64 (deref (__tl_active_region 1))]
    [__tl_return_type : i64 (deref (__tl_return_type 2))]
    [__tl_loop_target : i64 (__tl_loop_target 2)]
    [__tl_hygiene_global_boundary : i64 (__tl_hygiene_global_boundary 3)]
    [__tl_unsafe_context : i64 (__tl_unsafe_context 5)]
    [__tl_cleanup_owner : i64 (__tl_cleanup_owner 6)]
    [__tl_ordinary_arena_owner : i64 (__tl_ordinary_arena_owner 7)]
    [__tl_atomic_arena_owner : i64 (__tl_atomic_arena_owner 14)]
    (while true
      (break))
    (return
      (total
        (Fields
          __tl_active_region
          __tl_return_type
          __tl_loop_target
          __tl_hygiene_global_boundary
          __tl_unsafe_context
          __tl_cleanup_owner
          __tl_ordinary_arena_owner
          __tl_atomic_arena_owner)))))