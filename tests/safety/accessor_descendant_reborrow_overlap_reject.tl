;; Overlapping descendant mutable reborrows through an accessor must be rejected.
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

(define (run! [counter : (&mut v Counter)]) : unit
  (let
    [holder (Holder (State counter))]
    [state (holder-state (&mut holder))]
    (let
      [inner (&mut (deref state))]
      [view (&mut (deref inner.counter))]
      (increment! inner.counter)
      (increment! view))))