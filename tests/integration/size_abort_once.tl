;; checked_size.size-abort evaluates its message once: the two words it passes
;; to the runtime come from one String. The first argument selects the message.
;; Each run exits 134 with exactly one message on stderr.
(import stdlib.checked_size)
(import stdlib.io)

(define calls : i64
  0)

;; A short String first. A second call would give a longer one.
(define (changing) : String
  (set! calls (+ calls 1))
  (if (= calls 1)
    "first\n"
    "a second, longer message\n"))

(define (announced) : String
  (io.print-error "effect\n")
  "after the effect\n")

(define (numbered [value : i64]) : String
  (if (= value 7)
    "caller m is 7\n"
    "wrong m\n"))

;; The macro binds a name of its own, so a caller may use any, of any type.
(define (abort-with-integer-m [m : i64]) : never
  (checked_size.size-abort (numbered m)))

(define (main) : i64
  (let
    [mode : i64 (io.arg-count)]
    [m : String "caller m\n"]
    (cond
      [(= mode 1) (checked_size.size-abort (changing))]
      [(= mode 2) (checked_size.size-abort (announced))]
      [(= mode 3) (checked_size.size-abort m)]
      [else (abort-with-integer-m 7)])))