;; The getter returns a callback that ignores its argument and returns 42.
(unsafe
  (extern (fetch) : (CFunc non-null (-> (Ptr u8) i64)) (:symbol "tl_callee_first")))