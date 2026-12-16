;; An owner with a cleanup hook and one with a Box, each held by a global that
;; the importers spell like an enum variant.
(define total : i64
  0)

(define (record [n : i64]) : unit
  (set! total (+ total n)))

(defenum Token
  (:cleanup cleanup-token)
  (None)
  (Some i64 (:cleanup record)))

(defenum Boxed
  (Empty)
  (Full (Box i64)))

;; lint-allow: global-name-case -- spells a variant
(define C : Token
  (Token.Some 5))

;; lint-allow: global-name-case -- spells a variant
(define B : Boxed
  (Boxed.Full (box 7)))

(define (open [b : Boxed]) : i64
  (match b
    [(Empty) 0]
    [(Full n) (deref n)]))

(define (peek [b : (& _ Boxed)]) : i64
  (match b
    [(Empty) 0]
    [(Full n) (deref n)]))