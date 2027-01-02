;; Holding a descendant reborrow across a loop backedge must conflict on next iteration.
(defstruct Counter
  (n i64))

(defstruct State
  (:lifetimes v)
  (counter (&mut v Counter)))

(defstruct Holder
  (:lifetimes v)
  (state (State v)))

(define (holder-state [holder : (&mut h (Holder v))]) : (&mut h (State v))
  (&mut holder.state))

(define (increment! [counter : (&mut Counter)]) : unit
  (set! counter.n (+ counter.n 1)))

(define (run! [counter : (&mut v Counter)] [fallback : (&mut v Counter)]) : unit
  (let
    [holder (Holder (State counter))]
    [state (holder-state (&mut holder))]
    [saved : (&mut holder Counter) fallback]
    [i : i64 0]
    (while (< i 3)
      (let
        [inner (&mut (deref state))]
        (increment! saved)
        (set! saved (&mut (deref inner.counter))))
      (set! i (+ i 1)))
    (increment! saved)))