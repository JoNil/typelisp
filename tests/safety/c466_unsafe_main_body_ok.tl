;; Control (#12518): a safe `main` may wrap unsafe operations inside its body.
(define (main) : i64
  (let
    [x : i64 42]
    (unsafe
      (ptr-read (ptr-addr-of x)))))