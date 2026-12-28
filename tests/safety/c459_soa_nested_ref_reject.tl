(import stdlib.soa)

(defstruct InnerRef
  (:lifetimes a)
  (r (& a i64)))

(defstruct Outer
  (inner (InnerRef static)))

(import (soa.soa Outer) as outer_soa)

(define (main) : i64
  0)