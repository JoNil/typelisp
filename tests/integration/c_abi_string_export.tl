;; A C export takes and returns a String as `struct { const char *ptr;
;; int64_t len; }` by value, like a C extern. C calls each export by name, and
;; one through its address. Exits 42, or the number of the first failed check.
(import stdlib.string)

(defstruct Wide
  (:repr c)
  (a i64)
  (b i64)
  (c i64))

(define (digits [seed : i64] [s : String]) : i64
  (let
    [out : i64 seed]
    [i : i64 0]
    (while (< i (string.string-length s))
      (set! out (+ (* out 10) (- (cast (string.string-ref s i) : i64) 48)))
      (+= i 1))
    out))

(define (first-string [s : String] [y : i64] [z : f64])
  (:export-symbol "tl_string_export_first") : i64
  (+ (* (digits 0 s) 100) (* y 10) (cast z : i64)))

(define (fourth-string
  [a : i64]
  [b : f64]
  [c : i64]
  [s : String]
  [t : String]
  [d : i64])
  (:export-symbol "tl_string_export_fourth") : i64
  (+ (* (digits (digits (+ (* a 100) (* (cast b : i64) 10) c) s) t) 10) d))

(define (sixth-string
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [s : String]
  [y : i64]
  [z : f64])
  (:export-symbol "tl_string_export_sixth") : i64
  (+
    (* (digits (+ (* a 10000) (* b 1000) (* c 100) (* d 10) e) s) 100)
    (* y 10)
    (cast z : i64)))

(define (make [from : i64] [len : i64])
  (:export-symbol "tl_string_export_make") : String
  (string.substring "0123456789" from len))

(define (tail [from : i64] [x : f64] [s : String] [wide : Wide] [sum : i64])
  (:export-symbol "tl_string_export_tail") : String
  (if (and (= (cast x : i64) 1) (= (+ wide.a wide.b wide.c) sum))
    (string.substring s from (- (string.string-length s) from))
    ""))

(unsafe
  (extern tail-entry (:symbol "tl_string_export_tail") : u8))

(unsafe
  (extern (c-calls [tail : (MutPtr u8)]) : i64 (:symbol "tl_string_export_calls")))

(unsafe
  (extern (c-write [a : i64] [s : String] [t : String] [b : i64]) : i64 (:symbol "tl_string_export_write")))

(unsafe
  (extern (c-skip [s : String] [count : i64]) : String (:symbol "tl_string_export_skip")))

(define (call-write [s : String])
  (:cold) : i64
  (unsafe
    (c-write 1 s s 2)))

(define (call-skip [f : (-> String i64 String)] [s : String])
  (:cold) : String
  (f s 2))

(define (main) : i64
  (let
    [c-result : i64
      (unsafe
        (c-calls (ptr-addr-of tail-entry)))]
    [text : String (string.int->string 56789)]
    (cond
      [(!= c-result 0) c-result]
      [(!=
          (unsafe
            (c-write 1 text text 2))
          156789567892)
        11]
      [(not (string.eq text "56789")) 12]
      [(not
          (string.eq
            (unsafe
              (c-skip text 1))
            "6789"))
        13]
      [(not
          (string.eq
            (call-skip
              (unsafe
                c-skip)
              "56789")
            "789"))
        14]
      ;; A result goes straight back to C, and to an export called from here.
      [(!=
          (call-write
            (unsafe
              (c-skip "56789" 3)))
          189892)
        15]
      [(!=
          (first-string
            (unsafe
              (c-skip "56789" 3))
            4
            3.0)
          8943)
        16]
      [(not (string.eq (tail 2 1.0 "56789" (Wide 1 2 3) 6) "789")) 17]
      [else 42])))