;; Owned values made, moved or dropped inside an operand of a condition.
;;
;; A cleanup appends the token's digit to `log`, so one number shows which
;; values were cleaned, in which order, and that each was cleaned once. An
;; operand appends its own digit too: 7, 8 and 9.
(import stdlib.io)
(import stdlib.string)

(define log : i64
  0)
(define opened : i64
  0)
(define closed : i64
  0)
(define failures : i64
  0)
(define checks : i64
  0)

(define (record-close [digit : i64]) : unit
  (+= closed 1)
  (set! log (+ (* log 10) digit)))

(defstruct Token
  (:cleanup close-token)
  (digit i64 (:cleanup record-close)))

(defenum MaybeToken
  (:cleanup close-maybe-token)
  (SomeToken Token (:owned))
  (NoToken))

(define (open-token [digit : i64]) : Token
  (+= opened 1)
  (Token digit))

(define (mark [digit : i64] [answer : bool]) : bool
  (set! log (+ (* log 10) digit))
  answer)

(define (odd? [token : (& Token)]) : bool
  (= (% token.digit 2) 1))

;; Take a token, clean it and answer.
(define (spend [token : Token] [answer : bool]) : bool
  (close-token token)
  answer)

(define (find-token [digit : i64]) : MaybeToken
  (if (= digit 0)
    (NoToken)
    (SomeToken (open-token digit))))

;; Made and cleaned inside the second operand.
(define (local-in-operand [a : bool] [b : bool] [c : bool]) : i64
  (if (and
    (mark 7 a)
    (let
      [token (open-token 1)]
      [answer : bool (mark 8 b)]
      (close-token token)
      answer)
    (mark 9 c))
    10
    20))

;; `with` cleans its token before the next operand runs.
(define (with-in-operand [a : bool] [b : bool] [c : bool]) : i64
  (if (or
    (with
      ([token (open-token 1) close-token])
      (and (odd? (& token)) (mark 7 a)))
    (not (with ([token (open-token 2) close-token]) (mark 8 b)))
    (mark 9 c))
    10
    20))

;; A borrowed temporary is cleaned when its call returns.
(define (temporary-in-operand [a : bool] [b : bool] [c : bool]) : i64
  (if (and
    (or (mark 7 a) (odd? (& (open-token 1))))
    (mark 8 b)
    (or (odd? (& (open-token 2))) (mark 9 c)))
    10
    20))

;; Moved in the operand that always runs.
(define (moved-in-first [a : bool] [b : bool] [c : bool]) : i64
  (let
    [token (open-token 1)]
    (if (and (spend token a) (or (mark 8 b) (mark 9 c)))
      10
      20)))

;; Moved in both arms of a nested condition, after another token.
(define (moved-in-arms [a : bool] [b : bool] [c : bool]) : i64
  (let
    [first (open-token 1)]
    [second (open-token 2)]
    (if (and
      (if (mark 7 a)
        (spend first b)
        (not (spend first b)))
      (spend (open-token 3) c))
      (begin
        (close-token second)
        10)
      (begin
        (close-token second)
        20))))

;; Made before the condition, read inside it and cleaned in one branch, moved
;; on in the other.
(define (cleaned-in-branch [a : bool] [b : bool] [c : bool]) : i64
  (let
    [token (open-token 1)]
    (if (and (odd? (& token)) (or (mark 7 a) (not (mark 8 b))) (mark 9 c))
      (begin
        (close-token token)
        10)
      (let
        [taken token]
        [other (open-token 2)]
        (close-token other)
        (close-token taken)
        20))))

;; The operand that moves the token leaves the function.
(define (moved-before-return [a : bool] [b : bool] [c : bool]) : i64
  (let
    [token (open-token 1)]
    (if (or
      (mark 7 a)
      (and
        (mark 8 b)
        (begin
          (close-token token)
          (return 30))))
      (begin
        (close-token token)
        10)
      (begin
        (mark 9 c)
        (close-token token)
        20))))

;; An early exit from an operand cleans the enclosing `with`.
(define (return-through-with [a : bool] [b : bool] [c : bool]) : i64
  (with
    ([outer (open-token 1) close-token])
    (if (and
      (mark 7 a)
      (with ([inner (open-token 2) close-token]) (or (mark 8 b) (return 30)))
      (mark 9 c))
      10
      20)))

;; Owned payloads matched inside a condition.
(define (matched-in-operand [a : bool] [b : bool] [c : bool]) : i64
  (if (or
    (and
      (mark 7 a)
      (match (find-token
        (if b
          1
          0))
        [(SomeToken token) (spend token c)]
        [(NoToken) (mark 8 c)]))
    (with ([token (open-token 2) close-token]) (mark 9 b)))
    10
    20))

;; Each trip's condition makes and cleans one token. `c` breaks out of the
;; second trip while a token of the body is live.
(define (loop-condition [a : bool] [b : bool] [c : bool]) : i64
  (let
    [trips : i64 0]
    (while (and
      (< trips 3)
      (with ([token (open-token (+ trips 1)) close-token]) (or a (= trips 0))))
      (+= trips 1)
      (with
        ([body (open-token 5) close-token])
        (when (and (= trips 2) (or (mark 7 c) (and b (continue)))) (break))
        (mark 8 true)
        unit))
    (+ 10 trips)))

;; A String has no cleanup duty, so one operand alone may move it.
(define (eat [text : String]) : i64
  (string.string-length (& text)))

(define (string-in-operand [a : bool] [b : bool] [c : bool]) : i64
  (let
    [text : String (string.int->string 12345)]
    [spare : String (string.int->string 678)]
    (if (and
      (mark 7 a)
      (= (eat text) 5)
      (or
        (mark 8 b)
        (begin
          (set! text (string.int->string 42))
          (mark 9 c))))
      (+ 10 (eat spare))
      (+ 20 (string.string-length (& spare))))))

(define (check
  [name : (& name str)]
  [run : (-> bool bool bool i64)]
  [mask : i64]
  [want : i64]
  [want-log : i64]) : unit
  (set! log 0)
  (set! opened 0)
  (set! closed 0)
  (let
    [got : i64
      (run (= (% mask 10) 1) (= (% (/ mask 10) 10) 1) (= (/ mask 100) 1))]
    (+= checks 1)
    (when
      (or (!= got want) (!= log want-log) (!= opened closed))
      (+= failures 1)
      (io.println
        "{} {}: got {} log {}, want {} log {}, opened {} closed {}"
        name
        mask
        got
        log
        want
        want-log
        opened
        closed))))

;; Inputs are written c, b, a: 110 is c and b true and a false.
(define (main) : i64
  (check "local-in-operand" local-in-operand 0 20 7)
  (check "local-in-operand" local-in-operand 1 20 781)
  (check "local-in-operand" local-in-operand 11 20 7819)
  (check "local-in-operand" local-in-operand 111 10 7819)
  (check "with-in-operand" with-in-operand 1 10 71)
  (check "with-in-operand" with-in-operand 0 10 7182)
  (check "with-in-operand" with-in-operand 10 20 71829)
  (check "with-in-operand" with-in-operand 110 10 71829)
  (check "temporary-in-operand" temporary-in-operand 0 20 718)
  (check "temporary-in-operand" temporary-in-operand 1 20 78)
  (check "temporary-in-operand" temporary-in-operand 11 20 7829)
  (check "temporary-in-operand" temporary-in-operand 110 10 71829)
  (check "moved-in-first" moved-in-first 0 20 1)
  (check "moved-in-first" moved-in-first 1 20 189)
  (check "moved-in-first" moved-in-first 11 10 18)
  (check "moved-in-first" moved-in-first 101 10 189)
  (check "moved-in-arms" moved-in-arms 0 20 7132)
  (check "moved-in-arms" moved-in-arms 1 20 712)
  (check "moved-in-arms" moved-in-arms 10 20 712)
  (check "moved-in-arms" moved-in-arms 100 10 7132)
  (check "moved-in-arms" moved-in-arms 111 10 7132)
  (check "cleaned-in-branch" cleaned-in-branch 0 20 78921)
  (check "cleaned-in-branch" cleaned-in-branch 1 20 7921)
  (check "cleaned-in-branch" cleaned-in-branch 10 20 7821)
  (check "cleaned-in-branch" cleaned-in-branch 100 10 7891)
  (check "cleaned-in-branch" cleaned-in-branch 101 10 791)
  (check "moved-before-return" moved-before-return 0 20 7891)
  (check "moved-before-return" moved-before-return 1 10 71)
  (check "moved-before-return" moved-before-return 10 30 781)
  (check "return-through-with" return-through-with 0 20 71)
  (check "return-through-with" return-through-with 1 30 7821)
  (check "return-through-with" return-through-with 11 20 78291)
  (check "return-through-with" return-through-with 111 10 78291)
  (check "matched-in-operand" matched-in-operand 0 20 792)
  (check "matched-in-operand" matched-in-operand 1 20 7892)
  (check "matched-in-operand" matched-in-operand 11 10 7192)
  (check "matched-in-operand" matched-in-operand 101 10 78)
  (check "matched-in-operand" matched-in-operand 111 10 71)
  (check "loop-condition" loop-condition 0 11 1852)
  (check "loop-condition" loop-condition 1 13 1852785385)
  (check "loop-condition" loop-condition 11 13 185275385)
  (check "loop-condition" loop-condition 101 12 185275)
  (check "string-in-operand" string-in-operand 0 23 7)
  (check "string-in-operand" string-in-operand 1 23 789)
  (check "string-in-operand" string-in-operand 11 13 78)
  (check "string-in-operand" string-in-operand 101 13 789)
  (io.println "{} checks, {} failures" checks failures)
  (if (= failures 0)
    0
    1))