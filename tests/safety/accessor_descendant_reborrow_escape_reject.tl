;; Returning a descendant reborrow outliving local `holder` must be rejected.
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

(define (escape! [counter : (&mut v Counter)]) : (&mut v Counter)
  (let
    [holder (Holder (State counter))]
    [state (holder-state (&mut holder))]
    (let
      [inner (&mut (deref state))]
      (&mut (deref inner.counter)))))