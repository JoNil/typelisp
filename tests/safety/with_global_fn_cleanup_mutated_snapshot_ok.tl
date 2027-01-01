;; #12937: a mutable top-level function variable used as a `with` cleanup is
;; snapshotted on entry just like a local function variable, so mutating it in
;; the `with` body does not change the active cleanup; a subsequent `with`
;; observes the updated global. Direct declared-function and local function
;; variable cleanups remain accepted neighbors.
(define trace : i64
  0)

(define (close-first [n : i64]) : unit
  (set! trace (+ (* trace 10) n)))

(define (close-second [n : i64]) : unit
  (set! trace (+ (* trace 10) (+ n 5))))

(define (direct-close [n : i64]) : unit
  (set! trace (+ (* trace 10) n)))

(define closer : (-> i64 unit)
  close-first)

(define (main) : i64
  (let
    [local-closer : (-> i64 unit) close-first]
    (begin
      ;; Global fn var mutated in body: entry snapshot runs close-first (1).
      (with ([a 1 closer]) (set! closer close-second))
      ;; Subsequent `with` observes updated global close-second (2 + 5 = 7).
      (with ([b 2 closer]) unit)
      ;; Local fn var mutated in body: entry snapshot runs close-first (3).
      (with ([c 3 local-closer]) (set! local-closer close-second))
      ;; Direct declared function accepted neighbor (4).
      (with ([d 4 direct-close]) unit)
      (if (= trace 1734)
        42
        1))))