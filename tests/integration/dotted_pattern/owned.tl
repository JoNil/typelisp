;; A dotted name over an owned payload matches like `(V)`: it neither moves the
;; payload nor binds it, so each owner is cleaned up exactly once (#11753).
(import stdlib.string)

(define cleaned : i64
  0)

(define (record [digit : i64]) : unit
  (set! cleaned (+ (* 10 cleaned) digit)))

(defstruct Tok
  (:cleanup tok-drop)
  (digit i64 (:cleanup record)))

(defenum M
  (:cleanup m-drop)
  (J Tok (:owned))
  (N))

(defenum W
  (:cleanup w-drop)
  (P M (:owned))
  (R))

(defenum E
  (A (Box i64))
  (B)
  (S String))

(defenum K
  (P E)
  (R))

;; Only nullary arms look at `w`, so it is still whole afterwards.
(define (peek [w : W]) : i64
  (let
    [r : i64
      (match w
        [(W.P M.N) 3]
        [W.R 4]
        [_ 5])]
    (w-drop w)
    r))

;; Through a borrow, the arms read the payload in place.
(define (look [w : W]) : i64
  (let
    [r : i64
      (match (& w)
        [(W.P M.N) 1]
        [(W.P (M.J t)) (+ 1 t.digit)]
        [_ 0])]
    (w-drop w)
    r))

(define (size [k : K]) : i64
  (let
    [first : i64
      (match k
        [(K.P E.B) 100]
        [_ 0])]
    (+
      first
      (match k
        [(K.P (E.A b)) (deref b)]
        [(K.P E.B) 1]
        [(K.P (E.S s)) (string.string-length (& s))]
        [K.R 0]))))

(define (main) : i64
  (let
    [seen : i64
      (+
        (peek (W.P (M.J (Tok 7))))
        (peek (W.P M.N))
        (peek W.R)
        (look (W.P (M.J (Tok 4))))
        (look (W.P M.N))
        (look W.R))]
    [sizes : i64
      (+
        (size (K.P (E.A (box 9))))
        (size (K.P E.B))
        (size (K.P (E.S (string.copy "abc"))))
        (size K.R))]
    ;; seen 18, sizes 113 and cleaned 74: 7 by `peek`, then 4 by `look`.
    (if (and (= seen 18) (= sizes 113) (= cleaned 74))
      42
      (+ 100 (% cleaned 100)))))