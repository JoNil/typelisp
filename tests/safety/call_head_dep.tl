;; Functions named like builtins, imported by the call_head_* cases.
(module call_head_dep)

(define (zero [_s : String]) : i64
  0)

(define (length [_s : String]) : i64
  0)