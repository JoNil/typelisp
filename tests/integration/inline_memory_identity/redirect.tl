;; Externs spelled like the atomic and volatile pointer helpers, linked to C
;; functions instead.
(unsafe
  (extern (tl_atomic_i64_load_ptr [p : (MutPtr i64)]) : i64 (:symbol "my_atomic_i64_load")))

(unsafe
  (extern (tl_atomic_i64_store_ptr [p : (MutPtr i64)] [value : i64]) : unit (:symbol "my_atomic_i64_store")))

(unsafe
  (extern (tl_atomic_i64_add_ptr [p : (MutPtr i64)] [delta : i64]) : unit (:symbol "my_atomic_i64_add")))

(unsafe
  (extern (tl_atomic_i64_fetch_add_ptr [p : (MutPtr i64)] [delta : i64]) : i64 (:symbol "my_atomic_i64_fetch_add")))

(unsafe
  (extern (tl_atomic_i64_cas_ptr
    [p : (MutPtr i64)]
    [expected : i64]
    [new : i64]) : i64 (:symbol "my_atomic_i64_cas")))

(unsafe
  (extern (tl_atomic_i32_load_ptr [p : (MutPtr i32)]) : i32 (:symbol "my_atomic_i32_load")))

(unsafe
  (extern (tl_atomic_i32_store_ptr [p : (MutPtr i32)] [value : i32]) : unit (:symbol "my_atomic_i32_store")))

(unsafe
  (extern (tl_atomic_i32_add_ptr [p : (MutPtr i32)] [delta : i32]) : unit (:symbol "my_atomic_i32_add")))

(unsafe
  (extern (tl_atomic_i32_fetch_add_ptr [p : (MutPtr i32)] [delta : i32]) : i32 (:symbol "my_atomic_i32_fetch_add")))

(unsafe
  (extern (tl_atomic_i32_cas_ptr
    [p : (MutPtr i32)]
    [expected : i32]
    [new : i32]) : i32 (:symbol "my_atomic_i32_cas")))

(unsafe
  (extern (tl_volatile_i64_load_ptr [p : (MutPtr i64)]) : i64 (:symbol "my_volatile_i64_load")))

(unsafe
  (extern (tl_volatile_i64_store_ptr [p : (MutPtr i64)] [value : i64]) : unit (:symbol "my_volatile_i64_store")))

(unsafe
  (extern (tl_volatile_i32_load_ptr [p : (MutPtr i32)]) : i32 (:symbol "my_volatile_i32_load")))

(unsafe
  (extern (tl_volatile_i32_store_ptr [p : (MutPtr i32)] [value : i32]) : unit (:symbol "my_volatile_i32_store")))