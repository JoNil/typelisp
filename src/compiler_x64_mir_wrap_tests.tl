;; Which parameter words the shrink-wrapping plan takes as still read from the
;; place the caller put them.
(import compiler_ir_text as irt)
(import compiler_ir_types as ir)
(import compiler_x64_mir_wrap as wrap)
(import stdlib.hashmap)
(import (hashmap.hashmap i64 i64) as lmap)
(import stdlib.iterator as it)
(import stdlib.test)

;; `used` of a plan without frame needs, where nothing has a register of its
;; own: the bits read from the entry on. Variable v below `words` has bit v.
(define (bits-read [blocks : ir.CompilerIrBlockList] [vars : i64] [words : i64]) : i64
  (match (& blocks)
    [(Array seq)
      (let
        [w : wrap.Wrap (wrap.wrap-new vars)]
        [lbls : lmap.Map (lmap.new)]
        [need : (__tl_dyn-array bool) (__tl_make-array bool seq.len)]
        [home : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
        (for [v (it.range 0 vars)]
          (set! (array-ref home v) 0)
          (when (< v words) (set! (array-ref w.args v) (shl 1 v))))
        (for [b (it.range 0 seq.len)]
          (match (& (array-ref seq.slots b))
            [(Block label _) (lmap.insert-ref! (&mut lbls) label b)]))
        (wrap.plan! (&mut w) seq (& lbls) (&mut need) (& home))
        (test.assert-i64-eq
          (array-length w.group)
          seq.len
          "the whole function is planned")
        w.used)]))

;; %0 and %1 swap on the back edge. The first phi writes %0, and the second one
;; still reads the old %0. %2 is written by a phi before anything reads it.
(test
  wrap-phis-read-before-they-write
  (test.assert-i64-eq
    (bits-read
      (irt.blocks
        "entry:
           jump head
         head:
           %0 = phi [%1, latch], [%3, entry] : i64
           %1 = phi [%0, latch], [%4, entry] : i64
           %2 = phi [%5, latch], [0, entry] : i64
           %6 = lt %2, 4 : i64
           branch %6, latch, exit
         latch:
           %5 = add %2, 1 : i64
           jump head
         exit:
           return %0")
      7
      3)
    3
    "both swapped words are read, the counter is not"))