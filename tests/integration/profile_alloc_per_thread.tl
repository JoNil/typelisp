(import stdlib.profile)
(import stdlib.thread)

;; Verify per-thread isolation of runtime profile allocation counters across
;; concurrent `thread.spawn` workers and the main thread (#8278).
(define g-started : i64
  0)
(define g-allocated : i64
  0)
(define g-worker1-reset : i64
  0)
(define g-main-reset : i64
  0)

(define (atomic-inc! [cell : (MutPtr i64)]) : unit
  (unsafe
    (atomic-fetch-add! cell 1))
  unit)

(define (atomic-wait-ge [cell : (MutPtr i64)] [target : i64]) : unit
  (while (<
    (unsafe
      (atomic-load cell))
    target)
    unit))

(define (alloc-exact-in-arena
  [chunks : i64]
  [elems : i64]
  [base-total : i64]
  [base-live : i64]) : bool
  (let
    [expected : i64 (* chunks (* elems 8))]
    [i : i64 0]
    [sum : i64 0]
    (while (< i chunks)
      (let
        [buf : (__tl_dyn-array i64) (__tl_make-array i64 elems)]
        (set! (array-ref buf 0) (+ i 1))
        (set! (array-ref buf (- elems 1)) (+ i 2))
        (+= sum (+ (array-ref buf 0) (array-ref buf (- elems 1)))))
      (+= i 1))
    (let
      [mid-total : i64 (profile.alloc-total)]
      [mid-live : i64 (profile.alloc-live)]
      [mid-peak : i64 (profile.alloc-peak)]
      (and
        (> sum 0)
        (= (- mid-total base-total) expected)
        (= (- mid-live base-live) expected)
        (= (- mid-peak base-live) expected)))))

(define (worker-run [role : i64]) : i64
  (let
    [chunks : i64 64]
    [elems : i64
      (if (= role 1)
        128
        192)]
    [expected : i64 (* chunks (* elems 8))]
    [init-total : i64 (profile.alloc-total)]
    [init-live : i64 (profile.alloc-live)]
    [init-peak : i64 (profile.alloc-peak)]
    (atomic-inc!
      (unsafe
        (ptr-addr-of g-started)))
    (atomic-wait-ge
      (unsafe
        (ptr-addr-of g-started))
      3)
    (let
      [mid-ok : bool
        (with-arena scratch (alloc-exact-in-arena chunks elems 0 0))]
      [after-total : i64 (profile.alloc-total)]
      [after-live : i64 (profile.alloc-live)]
      [after-peak : i64 (profile.alloc-peak)]
      (atomic-inc!
        (unsafe
          (ptr-addr-of g-allocated)))
      (atomic-wait-ge
        (unsafe
          (ptr-addr-of g-allocated))
        3)
      (if (= role 1)
        (begin
          (profile.alloc-reset-peak)
          (let
            [reset-peak : i64 (profile.alloc-peak)]
            (unsafe
              (atomic-store! (ptr-addr-of g-worker1-reset) 1))
            (atomic-wait-ge
              (unsafe
                (ptr-addr-of g-main-reset))
              1)
            (if (and
              (= init-total 0)
              (= init-live 0)
              (= init-peak 0)
              mid-ok
              (= after-total expected)
              (= after-live 0)
              (= after-peak expected)
              (= reset-peak 0)
              (= (profile.alloc-total) expected)
              (= (profile.alloc-live) 0)
              (= (profile.alloc-peak) 0))
              42
              1)))
        (begin
          (atomic-wait-ge
            (unsafe
              (ptr-addr-of g-worker1-reset))
            1)
          (let
            [peak-after-w1-reset : i64 (profile.alloc-peak)]
            (atomic-wait-ge
              (unsafe
                (ptr-addr-of g-main-reset))
              1)
            (let
              [peak-after-main-reset : i64 (profile.alloc-peak)]
              (profile.alloc-reset-peak)
              (if (and
                (= init-total 0)
                (= init-live 0)
                (= init-peak 0)
                mid-ok
                (= after-total expected)
                (= after-live 0)
                (= after-peak expected)
                (= peak-after-w1-reset expected)
                (= peak-after-main-reset expected)
                (= (profile.alloc-peak) 0)
                (= (profile.alloc-total) expected)
                (= (profile.alloc-live) 0))
                42
                2))))))))

(define (join-thread [res : thread.ThreadSpawnResult]) : i64
  (let
    [t : thread.Thread
      (unsafe
        (thread.spawn-result-thread-or res (thread.Thread 0 0 0 "")))]
    (thread.join-result-value-or
      (unsafe
        (thread.join t))
      -1)))

(define (run-round) : bool
  (unsafe
    (atomic-store! (ptr-addr-of g-started) 0))
  (unsafe
    (atomic-store! (ptr-addr-of g-allocated) 0))
  (unsafe
    (atomic-store! (ptr-addr-of g-worker1-reset) 0))
  (unsafe
    (atomic-store! (ptr-addr-of g-main-reset) 0))
  (let
    [s1 : thread.ThreadSpawnResult
      (unsafe
        (thread.spawn worker-run 1))]
    (if (not (thread.spawn-result-ok? (& s1)))
      false
      (let
        [s2 : thread.ThreadSpawnResult
          (unsafe
            (thread.spawn worker-run 2))]
        (if (not (thread.spawn-result-ok? (& s2)))
          (begin
            (unsafe
              (atomic-store! (ptr-addr-of g-started) 3))
            (unsafe
              (atomic-store! (ptr-addr-of g-allocated) 3))
            (unsafe
              (atomic-store! (ptr-addr-of g-main-reset) 1))
            (join-thread s1)
            false)
          (begin
            (profile.alloc-reset-peak)
            (let
              [chunks : i64 64]
              [elems : i64 96]
              [expected : i64 (* chunks (* elems 8))]
              [base-total : i64 (profile.alloc-total)]
              [base-live : i64 (profile.alloc-live)]
              (atomic-inc!
                (unsafe
                  (ptr-addr-of g-started)))
              (atomic-wait-ge
                (unsafe
                  (ptr-addr-of g-started))
                3)
              (let
                [mid-ok : bool
                  (with-arena
                    scratch
                    (alloc-exact-in-arena chunks elems base-total base-live))]
                [after-total : i64 (profile.alloc-total)]
                [after-live : i64 (profile.alloc-live)]
                [after-peak : i64 (profile.alloc-peak)]
                (atomic-inc!
                  (unsafe
                    (ptr-addr-of g-allocated)))
                (atomic-wait-ge
                  (unsafe
                    (ptr-addr-of g-allocated))
                  3)
                (atomic-wait-ge
                  (unsafe
                    (ptr-addr-of g-worker1-reset))
                  1)
                (let
                  [peak-after-w1-reset : i64 (profile.alloc-peak)]
                  (profile.alloc-reset-peak)
                  (let
                    [peak-after-self-reset : i64 (profile.alloc-peak)]
                    (unsafe
                      (atomic-store! (ptr-addr-of g-main-reset) 1))
                    (let
                      [r1 : i64 (join-thread s1)]
                      [r2 : i64 (join-thread s2)]
                      (and
                        mid-ok
                        (= (- after-total base-total) expected)
                        (= after-live base-live)
                        (= (- after-peak base-live) expected)
                        (= (- peak-after-w1-reset base-live) expected)
                        (= peak-after-self-reset base-live)
                        (= r1 42)
                        (= r2 42)))))))))))))

(define (main) : i64
  (let
    [round : i64 0]
    [ok : bool true]
    (while (and ok (< round 6))
      (set! ok (run-round))
      (+= round 1))
    (if ok
      42
      1)))