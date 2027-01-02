;; Valid neighbor: writing an arena-allocated String through `(ptr-addr-of local)`
;; where `local` does not outlive `with-arena` is accepted.
(import stdlib.string)

(define (main) : i64
  (with-arena
    z
    (let
      [local : String "x"]
      (unsafe
        (ptr-write! (ptr-addr-of local) (string.append "aaaaaaaa" "bbbbbbbb")))
      (if (string.string=? local "aaaaaaaabbbbbbbb")
        42
        7))))