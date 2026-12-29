;; The runtime's own `tl_` symbols take and return a `String` as two words on
;; both targets. An extern that links to one is called that way, directly and as
;; a function value. Exits 42 with no argument, or the number of the first wrong
;; check. An argument makes it abort with a message through `size-abort`.
(import stdlib.checked_size)
(import stdlib.io)
(import stdlib.string)

(unsafe
  (extern (concat [a : String] [b : String]) : String (:symbol "tl_string_concat")))

(unsafe
  (extern (concat3 [a : String] [b : String] [c : String]) : String (:symbol "tl_string_concat3")))

(unsafe
  (extern (digits [n : i64]) : String (:symbol "tl_int_to_string")))

(unsafe
  (extern (abort-with [message : String]) : never (:symbol "tl_abort_string") (:safe)))

(define global-message : String
  "global message\n")

(defstruct Held
  (number i64)
  (text String))

(define held-concat : (-> String String String)
  (unsafe
    concat))
(define held-abort : (-> String never)
  checked_size.size-abort)

(define (apply [f : (-> String String String)] [a : String] [b : String])
  (:cold) : String
  (f a b))

(define (fail [f : (-> String never)] [message : String])
  (:cold) : i64
  (f message))

(define (checks) : i64
  (let
    [held : Held
      (Held
        3
        (unsafe
          (concat "ab" "cd")))]
    (unsafe
      (concat "un" "used"))
    (cond
      [(not (string.eq held.text "abcd")) 1]
      [(not
          (string.eq
            (let
              [b : String
                (unsafe
                  (digits -57))]
              (unsafe
                (concat held.text b)))
            "abcd-57"))
        2]
      [(not
          (string.eq
            (unsafe
              (concat3 "a" held.text "z"))
            "aabcdz"))
        3]
      [(not
          (string.eq
            (apply
              (unsafe
                concat)
              "abcd"
              "ef")
            "abcdef"))
        4]
      [(not (string.eq (apply held-concat "x" "abcd") "xabcd")) 5]
      [(!= held.number 3) 6]
      [else 42])))

(define (main) : i64
  (let
    [mode : i64 (io.arg-count)]
    (cond
      [(= mode 1) (checks)]
      [(= mode 2) (checked_size.size-abort global-message)]
      [(= mode 3) (fail checked_size.size-abort (string.copy global-message))]
      [(= mode 4) (held-abort (string.copy global-message))]
      [else
        (abort-with
          (unsafe
            (concat "joined " global-message)))])))