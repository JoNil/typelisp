;; Nor does an own value, type or local (#12843).
(import stdlib.string)

(define string-append : i64
  7)

(defstruct string-concat ;; lint-allow: type-name-case -- the helper spelling under test
  (size i64))

(define (main) : i64
  (let
    [int->string : i64 11]
    [text : String (string.append "ab" (string.int->string 345))]
    [sized : string-concat (string-concat 4)]
    (+
      (* 2 (string.string-length (string.concat text "xyz1")))
      (+ string-append int->string sized.size 2))))