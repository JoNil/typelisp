;; A directory returned by portable rooted reopen-directory owns cleanup and
;; cannot be copied or moved out of its lexical cleanup scope.
(import stdlib.fs_rooted as rooted)

(define (main) : i64
  (with
    ([parent
        (rooted.open-root "." rooted.never-cancelled)
        rooted.drop-directory])
    (with
      ([child
          (rooted.reopen-directory (& parent) "child" rooted.never-cancelled)
          rooted.drop-directory])
      (with ([_copy child rooted.drop-directory]) 42))))