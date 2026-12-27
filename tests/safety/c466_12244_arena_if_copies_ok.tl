;; #12244: branded-arena `if` choosing owned arrays of copied strings.
(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (copies
  [scratch : (& s (arena.Arena owner))]
  [w : (& a Wrapped)]
  [arg : (& v str)]
  [first : bool]) : (in owner (Array String 2))
  (in-arena
    scratch
    (let
      [t w.text]
      (if first
        (array (string.copy (& t)) (string.copy arg))
        (array (string.copy arg) (string.copy (& t)))))))

(define (encode-lengths [arr : (& (Array String 2))]) : i64
  (+
    (* 10 (cast (string-length (& (array-ref arr 0))) : i64))
    (cast (string-length (& (array-ref arr 1))) : i64)))

(define (main) : i64
  (let
    [a (arena.make)]
    [w (Wrapped "hello")]
    [arr-true (copies (& a) (& w) "world!" true)]
    [arr-false (copies (& a) (& w) "world!" false)]
    [code-true (encode-lengths (& arr-true))]
    [code-false (encode-lengths (& arr-false))]
    (arena.destroy-safe! a)
    (if (and (= code-true 56) (= code-false 65))
      42
      1)))