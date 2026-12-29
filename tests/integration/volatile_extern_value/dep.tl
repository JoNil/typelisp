;; Externs of another module, one of them spelled like a helper that it does
;; not link to.
(unsafe
  (extern (peek [p : (MutPtr i64)]) : i64 (:symbol "tl_volatile_i64_load_ptr")))

(unsafe
  (extern (tl_volatile_i64_load_ptr [p : (MutPtr i64)]) : i64 (:symbol "tl_atomic_i64_load_ptr")))