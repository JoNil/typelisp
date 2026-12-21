;; A local `length` binding shadows the builtin for array, slice and string
;; receivers alike (#12380).
(define (main) : i64
  (let
    [array-result : i64
      (let
        [values : (Array i64 3) (array 1 2 3)]
        [length
          (lambda ([_values : (Array i64 3)]) : i64
            42)]
        (length values))]
    [slice-result : i64
      (let
        [values : (Array i64 3) (array 1 2 3)]
        [length
          (lambda ([_values : (& (Slice i64))]) : i64
            42)]
        (length (slice-view values 0 2)))]
    [string-result : i64
      (let
        [length
          (lambda ([_text : String]) : i64
            42)]
        (length "abc"))]
    (if (and (= array-result 42) (= slice-result 42) (= string-result 42))
      42
      1)))