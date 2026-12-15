;; compiler_x64_mir_wrap.tl - Shrink-wrapping for typed x86-64 MIR: which IR
;; blocks of a framed function run without its frame, decided on the IR and the
;; register plan before emission.
;;
;; A block that needs the frame is framed with every block reachable from it;
;; a prologue heads each block that only frameless ones lead to. No path leaves
;; a framed region, so none runs a prologue twice, loops included. With two
;; prologues the regions are disjoint: no jump leads from one into the other,
;; which the Win64 unwinder would take for a tail call behind an epilogue.
(import compiler_ir_types as ir)
(import compiler_liveness as live)
(import stdlib.hashmap)
(import (hashmap.hashmap i64 i64) as lmap)
(import stdlib.iterator as it)

;; `group`: per block 0 without the frame, else its region (empty: no wrap).
;; `entry`: the block at the head of each region, or -1. `ahead`: the `args`
;; bits read from there on, `used`: the registers frameless code holds.
;; `args`: one bit per word of a parameter, its register or 16 up for the stack.
(defstruct Wrap
  (group (__tl_dyn-array i64))
  (entry (Array i64 3))
  (ahead (Array i64 3))
  (used i64)
  (args (__tl_dyn-array i64)))

(define (zeros [n : i64]) : (__tl_dyn-array i64)
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    (for [i (it.range 0 n)]
      (set! (array-ref out i) 0))
    out))

;; No wrap yet; `args` for `vars` variables to fill in.
(define (wrap-new [vars : i64]) : Wrap
  (Wrap (zeros 0) (array -1 -1 -1) (array 0 0 0) 0 (zeros vars)))

(define (merge! [set : (&mut (__tl_dyn-array i64))] [i : i64] [bits : i64]) : unit
  (set! (array-ref set i) (bit-or (array-ref set i) bits)))

;; Merge the bits of each edge's source into its target, but for those the
;; target has in `stop`, until nothing changes. Edges go both ways in turn,
;; so a long chain settles in a few rounds whichever way it points.
(define (spread!
  [from : (& ir.CompilerIrIdList)]
  [to : (& ir.CompilerIrIdList)]
  [stop : (& (__tl_dyn-array i64))]
  [set : (&mut (__tl_dyn-array i64))]) : unit
  (let
    [again? : bool true]
    (while again?
      (set! again? false)
      (for [k (it.range 0 (* 2 to.len))]
        (let
          [e : i64
            (if (< k to.len)
              k
              (- (* 2 to.len) (+ k 1)))]
          [t : i64 (array-ref to.slots e)]
          [old : i64 (array-ref set t)]
          (merge!
            set
            t
            (bit-and
              (array-ref set (array-ref from.slots e))
              (bit-not (array-ref stop t))))
          (when (!= (array-ref set t) old) (set! again? true)))))))

;; Place the prologues in `w`, or leave it as it is. `need` marks the blocks
;; that use the frame whatever the plan; `home` has the registers of each
;; variable's frameless home, or -1. One epilogue takes `frame` bytes and a
;; prologue `setup`: the code must not grow.
(define (plan!
  [w : (&mut Wrap)]
  [seq : (& ir.CompilerIrBlockSeq)]
  [lbls : (& lmap.Map)]
  [need : (&mut (__tl_dyn-array bool))]
  [home : (& (__tl_dyn-array i64))]
  [frame : i64]
  [setup : i64]) : unit
  (let
    [n : i64 seq.len]
    [from : ir.CompilerIrIdList (ir.compiler-ir-id-list-new)]
    [to : ir.CompilerIrIdList (ir.compiler-ir-id-list-new)]
    ;; `args` bits read in a block, or later, and not written before that.
    ;; Others must not go to their homes, where the plan may have other values.
    [ahead : (__tl_dyn-array i64) (zeros n)]
    [written : (__tl_dyn-array i64) (zeros n)]
    [none : (__tl_dyn-array i64) (zeros n)]
    [phis? : (__tl_dyn-array bool) (__tl_make-array bool n)]
    ;; 1 leaves the function, 2 is only a `Return`, so that each side can have
    ;; its own, 3 ends in a switch, 4 branches to a Phi.
    [kind : (__tl_dyn-array i64) (zeros n)]
    [reg : (__tl_dyn-array i64) (zeros 0)]
    ;; Bit 0 for a branch from frameless code, 1 from framed code.
    [preds : (__tl_dyn-array i64) (zeros 0)]
    [entry : (Array i64 3) (array -1 -1 -1)]
    [k : i64 0]
    [rounds : i64 0]
    [used : i64 0]
    [at : i64 0]
    [framed? : bool false]
    (for [b (it.range 0 n)]
      (match (& (array-ref seq.slots b))
        [(Block _ ins)
          (for [i (it.range 0 ins.len)]
            (let
              [d : i64 (ir.compiler-ir-instr-dst (& (array-ref ins.slots i)))]
              [uses : i64
                (live.compiler-live-instr-use-ids! (& (array-ref ins.slots i)))]
              (when (< uses 0) (return unit))
              (for [u (it.range 0 uses)]
                (merge!
                  (&mut ahead)
                  b
                  (bit-and
                    (array-ref
                      w.args
                      (array-ref (live.compiler-live-instr-ids) u))
                    (bit-not (array-ref written b)))))
              (when (>= d 0) (merge! (&mut written) b (array-ref w.args d)))))
          (set!
            (array-ref phis? b)
            (match (& (array-ref ins.slots 0))
              [(Phi _ _ _) true]
              [_ false]))
          (let
            [last (& (array-ref ins.slots (- ins.len 1)))]
            (set!
              (array-ref kind b)
              (match last
                [(Return _)
                  (if (= ins.len 1)
                    2
                    1)]
                [(TailCall _ _ _) 1]
                [(or (Switch _ _ _ _) (TotalEnumSwitch _ _ _ _ _)) 3]
                [_ 0]))
            (ir.compiler-ir-instr-labels-into! last (&mut to)))
          (while (< from.len to.len)
            (ir.compiler-ir-id-push! (&mut from) b))]))
    (for [e (it.range 0 to.len)]
      (let
        [u : i64 (array-ref from.slots e)]
        [t : i64
          (lmap.lookup-value-or
            (lmap.get-borrowed lbls (array-ref to.slots e))
            0)]
        (set! (array-ref to.slots e) t)
        ;; A jump table names its targets, so they stay one block.
        (when
          (and (= (array-ref kind u) 3) (= (array-ref kind t) 2))
          (set! (array-ref kind t) 1))))
    ;; Two ways out, one to a Phi: that edge may need a block of its own, which
    ;; is laid out last, behind the framed regions.
    (for [e (it.range 1 to.len)]
      (when
        (and
          (= (array-ref from.slots e) (array-ref from.slots (- e 1)))
          (or
            (array-ref phis? (array-ref to.slots e))
            (array-ref phis? (array-ref to.slots (- e 1)))))
        (set! (array-ref kind (array-ref from.slots e)) 4)))
    (spread! (& to) (& from) (& written) (&mut ahead))
    (for [b (it.range 0 n)]
      (match (& (array-ref seq.slots b))
        [(Block _ ins)
          (let
            [later : i64 0]
            [writes : i64 0]
            [i : i64 (- ins.len 1)]
            (while (and (< at to.len) (= (array-ref from.slots at) b))
              (set!
                later
                (bit-or later (array-ref ahead (array-ref to.slots at))))
              (+= at 1))
            (while (and (>= i 0) (not (array-ref need b)))
              (let
                [in (& (array-ref ins.slots i))]
                [d : i64 (ir.compiler-ir-instr-dst in)]
                [regs : i64
                  (if (< d 0)
                    0
                    (array-ref home d))]
                ;; It must not overwrite a parameter read later. One read here may
                ;; give it its register, as in -O2 plans.
                (when
                  (or (< regs 0) (!= (bit-and regs later) 0))
                  (set! (array-ref need b) true))
                (set! writes (bit-or writes regs))
                (for [u
                  (it.range 0 (live.compiler-live-instr-use-ids-nophi! in))]
                  (set!
                    later
                    (bit-or
                      later
                      (array-ref
                        w.args
                        (array-ref (live.compiler-live-instr-ids) u)))))
                (-= i 1)))
            (if (array-ref need b)
              (begin
                (set! framed? true)
                (when (= (array-ref kind b) 2) (set! (array-ref kind b) 1)))
              (set! used (bit-or used writes))))])
      (when (array-ref need 0) (return unit)))
    (for [b (it.range 0 n)]
      (when
        (and framed? (= (array-ref kind b) 4))
        (set! (array-ref need b) true)))
    (while true
      (let
        [ok? : bool true]
        (set! k 0)
        (set! entry (array -1 -1 -1))
        (set! reg (zeros n))
        (for [b (it.range 0 n)]
          (when (array-ref need b) (set! (array-ref reg b) 1)))
        (spread! (& from) (& to) (& none) (&mut reg))
        (when (!= (array-ref reg 0) 0) (return unit))
        (set! preds (zeros n))
        (for [e (it.range 0 to.len)]
          (merge!
            (&mut preds)
            (array-ref to.slots e)
            (+ 1 (array-ref reg (array-ref from.slots e)))))
        (for [b (it.range 0 n)]
          (when
            (and
              (= (array-ref reg b) 1)
              (!= (array-ref kind b) 2)
              (!= (bit-and (array-ref preds b) 1) 0))
            (+= k 1)
            (if (or (>= k 3) (array-ref phis? b) (= (array-ref preds b) 3))
              (set! ok? false)
              (set! (array-ref entry k) b))))
        (when
          (and ok? (= k 2))
          (let
            [split : (__tl_dyn-array i64) (zeros n)]
            (set! (array-ref split (array-ref entry 1)) 1)
            (set! (array-ref split (array-ref entry 2)) 2)
            (spread! (& from) (& to) (& none) (&mut split))
            (for [b (it.range 0 n)]
              (when
                (and
                  (!= (array-ref reg b) 0)
                  (or
                    (= (array-ref split b) 0)
                    (and (= (array-ref split b) 3) (!= (array-ref kind b) 2))
                    (and (= (array-ref split b) 1) (= (array-ref kind b) 4))))
                (set! ok? false)))
            (when ok? (set! reg split))))
        (when ok? (break))
        ;; Each round moves the prologues one block up: a few must do.
        (+= rounds 1)
        (when (> rounds 8) (return unit))
        ;; No prologue fits there: start one block earlier on each way in.
        (for [e (it.range 0 to.len)]
          (let
            [u : i64 (array-ref from.slots e)]
            [t : i64 (array-ref to.slots e)]
            (when
              (and
                (= (array-ref reg u) 0)
                (!= (array-ref reg t) 0)
                (!= (array-ref kind t) 2))
              (set! (array-ref need u) true))))))
    ;; A lone return stays with the first group that reaches it.
    (let
      [exits : i64 0]
      (for [b (it.range 0 n)]
        (when
          (= (array-ref kind b) 2)
          (cond
            [(!= (bit-and (array-ref preds b) 1) 0) (set! (array-ref reg b) 0)]
            [(= (array-ref reg b) 3) (set! (array-ref reg b) 1)]
            [else unit]))
        (when
          (and
            (= (array-ref reg b) 0)
            (or (= (array-ref kind b) 1) (= (array-ref kind b) 2)))
          (+= exits 1)))
      (when
        (and (> exits 0) (or (< k 2) (<= setup (* exits frame))))
        (for [r (it.range 1 (+ k 1))]
          (set! (array-ref w.ahead r) (array-ref ahead (array-ref entry r))))
        (set! w.used (bit-or used (bit-and (array-ref ahead 0) 0xffff)))
        (set! w.entry entry)
        (set! w.group reg)))))