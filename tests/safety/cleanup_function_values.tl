;; Each owner appends its own digit exactly once, including after scope exit.
(define closed : i64
  0)

(define (record [digit : i64]) : unit
  (set! closed (+ (* closed 10) digit)))

(defstruct Handle
  (:cleanup close-h)
  (digit i64 (:cleanup record)))

(defenum Entry
  (:cleanup close-entry)
  (Open i64 (:cleanup record))
  (Empty))

(defstruct Handler
  (run (-> Handle unit)))

(define (apply-close [f : (-> Handle unit)] [h : Handle]) : unit
  (f h))

(define (get-close) : (-> Handle unit)
  close-h)

(define (capture-close) : (-> Handle unit)
  (let
    [f close-h]
    (lambda ([h : Handle]) : unit
      (f h))))

;; The first initializer names code. The second reads a cell holding a function.
(define saved : (-> Handle unit)
  close-h)
(define copied : (-> Handle unit)
  saved)

(define (exercise) : unit
  (let
    [h (Handle 1)]
    [f close-h]
    (f h))
  (apply-close close-h (Handle 2))
  (let
    [entry (Open 3)]
    [f close-entry]
    (f entry))
  (let
    [handler (Handler close-h)]
    (apply-close handler.run (Handle 4)))
  (let
    [handlers (array close-h)]
    (apply-close (array-ref handlers 0) (Handle 5)))
  (let
    [f (get-close)]
    (f (Handle 6)))
  (let
    [f (capture-close)]
    (f (Handle 7)))
  (copied (Handle 8)))

(define (main) : i64
  (exercise)
  (if (= closed 12345678)
    42
    1))