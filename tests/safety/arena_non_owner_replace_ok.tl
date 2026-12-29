;; Valid accepted neighbours: replace! on non-owner bare Arena locals, struct
;; fields, non-active phase parameters, and locals shadowing an arena owner.
(import stdlib.arena)

(defstruct ArenaSlot
  (handle arena.Arena))

(define (swap-phase-param [p : arena.ArenaPhase] [next : arena.ArenaPhase]) : i64
  (let
    [_ (replace! p next)]
    1))

(define (main) : i64
  (let
    [cur : arena.Arena (arena.current)]
    [alt : arena.Arena (arena.current)]
    [old-local (replace! cur alt)]
    [slot : ArenaSlot (ArenaSlot old-local)]
    [_ (replace! slot.handle cur)]
    [owner : arena.Arena (arena.make)]
    [p1 (arena.phase owner)]
    [p2 (arena.phase owner)]
    [p-score (swap-phase-param p1 p2)]
    [shadow-score
      (let
        [owner : i64 41]
        (replace! owner 99))]
    (begin
      (arena.destroy-safe! owner)
      (+ p-score shadow-score))))