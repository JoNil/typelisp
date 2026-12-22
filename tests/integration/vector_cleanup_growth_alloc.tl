;; #11384: pushing n elements into a cleanup-owning Vec allocates O(n) arena
;; bytes, also when the elements allocate between the pushes. Before the fix
;; every push copied the vector, so 16000 tokens cost 1.15 GB. The budgets are
;; exact arena totals, so they hold on every host and opt level.
(import stdlib.profile)
(import stdlib.vector)

(define (ignore [_value : i64]) : unit
  unit)

(defstruct Token
  (:cleanup drop-token)
  (value i64 (:cleanup ignore)))

(defstruct Boxed
  (:cleanup drop-boxed)
  (value i64 (:cleanup ignore))
  (item (Box i64)))

(import (vector.vector Token) as tokens)
(import (vector.vector Boxed) as boxes)

(define (token-bytes [n : i64]) : i64
  (let
    [before : i64 (profile.alloc-total)]
    [v : tokens.Vec (tokens.new)]
    [i : i64 0]
    (while (< i n)
      (tokens.push! v (Token i))
      (set! i (+ i 1)))
    (let
      [spent : i64 (- (profile.alloc-total) before)]
      (tokens.cleanup-vec v)
      spent)))

(define (boxed-bytes [n : i64]) : i64
  (let
    [before : i64 (profile.alloc-total)]
    [v : boxes.Vec (boxes.new)]
    [i : i64 0]
    (while (< i n)
      (boxes.push! v (Boxed i (box i)))
      (set! i (+ i 1)))
    (let
      [spent : i64 (- (profile.alloc-total) before)]
      (boxes.cleanup-vec v)
      spent)))

;; At most `per-push` bytes a push, and four times the pushes cost at most
;; five times the bytes.
(define (linear? [small : i64] [large : i64] [per-push : i64]) : bool
  (and (<= large (* per-push 16000)) (<= large (* 5 small))))

(define (main) : i64
  (cond
    [(not (linear? (token-bytes 4000) (token-bytes 16000) 32)) 1]
    [(not (linear? (boxed-bytes 4000) (boxed-bytes 16000) 64)) 2]
    ;; Short vectors stay small: the first block holds two elements.
    [(> (token-bytes 2) 24) 3]
    [else 42]))