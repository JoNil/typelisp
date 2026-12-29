(unsafe
  (extern (atomic-i64-load [a : i64] [b : i64]) : i64 (:symbol "my_load")))