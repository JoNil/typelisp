;; Derived aggregate Debug formats structs, enums, arrays, tuples, Box, Option,
;; and Result byte-identically to Rust's derived Debug in compact, pretty, and
;; hex modes.
(import stdlib.debug)
(import stdlib.format)
(import stdlib.io)
(import stdlib.option)
(import stdlib.result)
(import (stdlib.option.option i64) as opt)
(import (stdlib.result.result i64 String) as res)

(defenum Tree
  (Nil)
  (Leaf i64)
  (Branch i64 (Box Tree) (Box Tree)))

(defstruct Aggregate
  (arr (Array i64 2))
  (pair (Tuple i64 bool))
  (single (Tuple i64))
  (label String)
  (boxed (Box i64))
  (option opt.Option)
  (result res.Result)
  (tree Tree))

(import (stdlib.debug.derive Aggregate) as aggregate-debug)

(define (main) : unit
  (let
    [a
      (Aggregate
        (array 10 11)
        (tuple 12 true)
        (tuple 7)
        "str"
        (box 13)
        (opt.Some 14)
        (res.Err "err")
        (Tree.Branch 15 (box Tree.Nil) (box (Tree.Leaf 16))))]
    (io.println "{}" (format.format "{0:?}\n{0:#?}\n{0:x?}\n{0:X?}" a))))