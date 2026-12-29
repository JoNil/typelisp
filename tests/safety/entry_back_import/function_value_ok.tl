; #12929: a function of the root file, used as a value by a file that imports it,
; was read as a global: its code bytes became the address of the call.
(import function_value_user as user)

(define (answer) : i64
  42)

(define (main) : i64
  (user.run))