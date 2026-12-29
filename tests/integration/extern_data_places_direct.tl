(unsafe
  (extern foreign-word (:symbol "tl-data-word") : i64))

(unsafe
  (extern plain : i64))

(define (main) : i64
  (unsafe
    (set! foreign-word 40))
  (unsafe
    (set! plain 19))
  (+
    (unsafe
      (ptr-read (ptr-addr-of foreign-word)))
    (-
      (unsafe
        plain)
      17)))