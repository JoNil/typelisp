(extern (tl_callee_first) : (CFunc non-null (-> (Ptr u8) i64)))

(import redirect)

(define (main) : i64
  (unsafe
    (let
      [p : (Ptr u8) (string-data "")]
      (if (and
        (= ((tl_callee_first) p) 42)
        (= ((redirect.tl_callee_first) p) 1))
        42
        1))))