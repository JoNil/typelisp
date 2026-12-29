;; #12284: borrows of a C function pointer place call the borrowed pointer.
(unsafe
  (extern (resolve) : (CFunc nullable (-> i64 i64)) (:symbol "tl_cfn_resolve")))

(defstruct Table
  (entry (CFunc non-null (-> i64 i64))))

(define (through-parameter [f : (& a (CFunc non-null (-> i64 i64)))]) : i64
  ((deref f) 9))

(define (main) : i64
  (let
    [f : (CFunc non-null (-> i64 i64))
      (c-fn-check
        (unsafe
          (resolve)))]
    [local (& f)]
    [table : Table (Table f)]
    [field (& table.entry)]
    (+
      (+ ((deref local) 9) ((deref field) 9))
      (+ (through-parameter (& table.entry)) 12))))