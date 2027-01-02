;; Accepted sequential descendant reborrows through borrowed-field accessors.
(defstruct Counter
  (n i64))

(defstruct State
  (:lifetimes v)
  (counter (&mut v Counter))
  (other i64))

(defstruct Holder
  (:lifetimes v)
  (state (State v)))

(define (holder-state [holder : (&mut h (Holder v))]) : (&mut h (State v))
  (&mut holder.state))

(define (increment! [counter : (&mut Counter)]) : unit
  (set! counter.n (+ counter.n 1)))

;; Original #10408 repro: loop + sequential descendant reborrows.
(define (run-loop! [counter : (&mut v Counter)]) : unit
  (let
    [holder (Holder (State counter 10))]
    [state (holder-state (&mut holder))]
    (while (< state.counter.n 42)
      (let
        [inner (&mut (deref state))]
        (let
          [view (&mut (deref inner.counter))]
          (increment! view))
        (increment! inner.counter)))))

;; Loop-free nested reborrows + direct field write + disjoint sibling borrow.
(define (run-nested-and-sibling! [counter : (&mut v Counter)]) : i64
  (let
    [holder (Holder (State counter 7))]
    [state (holder-state (&mut holder))]
    [total : i64 0]
    (let
      [inner (&mut (deref state))]
      [inner2 (&mut (deref inner))]
      [sibling (& inner2.other)]
      (let
        [view (&mut (deref inner2.counter))]
        (increment! view))
      (set! inner2.counter.n (+ inner2.counter.n 2))
      (set! total (+ total (deref sibling))))
    ;; Direct access via `state` after `inner` ends.
    (set! state.counter.n (+ state.counter.n 1))
    (+ total state.counter.n)))

(define (main) : i64
  (let
    [c1 (Counter 38)]
    [c2 (Counter 1)]
    (run-loop! (&mut c1))
    (+ c1.n (run-nested-and-sibling! (&mut c2)))))