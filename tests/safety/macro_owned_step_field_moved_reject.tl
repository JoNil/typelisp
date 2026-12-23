;; The item of a macro-built step over an owned array is a `let` owner.
(import stdlib.comptime)

(define closed : i64
  0)

(define (close-fd [fd : i64]) : unit
  (set! closed (+ closed fd)))

(defstruct Handle
  (:cleanup close-handle)
  (fd i64 (:cleanup close-fd)))

(defstruct Pair
  (:cleanup close-pair)
  (a Handle (:owned))
  (b Handle (:owned)))

(defmacro (first-item [items : Expr]) : Expr
  (let
    [src (comptime.expr-var (comptime.syntax-name-fresh "src"))]
    [idx (comptime.expr-var (comptime.syntax-name-fresh "idx"))]
    [item (comptime.expr-var (comptime.syntax-name-fresh "item"))]
    (comptime.expr-for-owned-state
      src
      idx
      items
      (comptime.expr-for-owned-step
        src
        idx
        item
        (comptime.expr-bool true)
        `(match ,item
          [(Pair a _) (close-handle a)])))))

(define (main) : i64
  (let
    [items : (Array Pair 1) (array (Pair (Handle 1) (Handle 10)))]
    (first-item items)
    closed))