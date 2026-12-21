;; A parameter named `length` shadows the builtin for array, slice and string
;; receivers alike (#12380).
(define (with-array-length
  [length : (-> (Array i64 3) i64)]
  [values : (Array i64 3)]) : i64
  (length values))

(define (with-slice-length
  [length : (-> (& (Slice i64)) i64)]
  [values : (& (Slice i64))]) : i64
  (length values))

(define (with-string-length [length : (-> String i64)] [text : String]) : i64
  (length text))

(define (main) : i64
  (let
    [array-result : i64
      (with-array-length
        (lambda ([_values : (Array i64 3)]) : i64
          42)
        (array 1 2 3))]
    [slice-result : i64
      (let
        [values : (Array i64 3) (array 1 2 3)]
        (with-slice-length
          (lambda ([_values : (& (Slice i64))]) : i64
            42)
          (slice-view values 0 2)))]
    [string-result : i64
      (with-string-length
        (lambda ([_text : String]) : i64
          42)
        "abc")]
    (if (and (= array-result 42) (= slice-result 42) (= string-result 42))
      42
      1)))