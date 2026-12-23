;; A print whose value can reach a hook uses a formatter registry slot while it
;; runs. More open prints than the 256 slots still work, and they leave slots to
;; `format.format`, which cannot do without one.
(import stdlib.format)
(import stdlib.io)
(import stdlib.string)
(import stdlib.thread)
(import (thread.handle i64) as thread_i64)
(import stdlib.time)

(define open-prints : i64
  257)
(define arrived : i64
  0)
(define inner-ok? : bool
  false)

(defstruct Inner
  (value i64))

(defstruct Nested
  (depth i64))

(defstruct Waiting
  (value i64))

;; lint-allow: function-name-case -- exact nominal suffix is the protocol key.
(define (format-write-Inner
  [_inner : (& Inner)]
  [formatter : (&mut format.Formatter)]) : unit
  (format.formatter-write-string! formatter "inner"))

;: Print the next level from inside the hook. The innermost level formats a
;: String through the registry while every print is still open.
;; lint-allow: function-name-case -- exact nominal suffix is the protocol key.
(define (format-write-Nested
  [nested : (& Nested)]
  [formatter : (&mut format.Formatter)]) : unit
  (if (> nested.depth 1)
    (io.print "{}" (Nested (- nested.depth 1)))
    (set! inner-ok? (string.eq (format.format "{}" (Inner 1)) "inner")))
  (format.formatter-write-string! formatter "n"))

;: Hold the print open until every thread is inside its hook.
;; lint-allow: function-name-case -- exact nominal suffix is the protocol key.
(define (format-write-Waiting
  [_waiting : (& Waiting)]
  [formatter : (&mut format.Formatter)]) : unit
  (unsafe
    (atomic-add! (ptr-addr-of arrived) 1))
  (while (<
    (unsafe
      (atomic-load (ptr-addr-of arrived)))
    open-prints)
    (match (time.sleep-ms 1)
      [_ unit]))
  (format.formatter-write-string! formatter "t"))

;: Start `count` threads that print, and join them all. Returns the failures.
(define (print-in-threads [count : i64]) : i64
  (if (= count 0)
    0
    (match (thread_i64.spawn
      (lambda () : i64
        (begin
          (io.print "{}" (Waiting count))
          0)))
      [(thread_i64.I64SpawnErr _) 1]
      [(thread_i64.I64SpawnOk worker)
        (let
          [failures : i64 (print-in-threads (- count 1))]
          (match (thread_i64.join worker)
            [(thread_i64.I64JoinOk status) (+ failures status)]
            [(thread_i64.I64JoinErr _) (+ failures 1)]))])))

(define (main) : i64
  (io.println "{}" (Nested open-prints))
  (let
    [failures : i64 (print-in-threads open-prints)]
    (io.println)
    (cond [(not inner-ok?) 1] [(!= failures 0) 2] [else 42])))