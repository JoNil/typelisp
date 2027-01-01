;; Two Module or Decls macro calls whose typed operands have equal values of one
;; form, both computed or both literals, give identical output in either order.
;; The compiler compares the outputs itself (E0503, E0703): the Module macro's
;; `Expr` parameter keeps its calls from being reused unseen. The operands are
;; random spellings of random values.
(import compiler_typecheck_api as tc_api)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(cfg test (import stdlib.test))

(define (next! [seed : (&mut i64)] [bound : i64]) : i64
  (set! (deref seed) (bit-and (+ (* (deref seed) 1103515245) 12345) 2147483647))
  (% (/ (deref seed) 256) bound))

(define (type-name [index : i64]) : String
  (match index
    [0 "i8"]
    [1 "u8"]
    [2 "i16"]
    [3 "u16"]
    [4 "i32"]
    [5 "u32"]
    [6 "i64"]
    [_ "u64"]))

;; A random computed spelling of VALUE, 0 to 99, as an integer of type TY.
(define (computed
  [seed : (&mut seed i64)]
  [value : i64]
  [ty : (& str)]
  [depth : i64]) : String
  (let
    [form : i64
      (if (= depth 0)
        0
        (next! seed 7))]
    [part : i64 (next! seed (+ value 1))]
    (match form
      [0 (str_cat.str-cat "(ann " (string.int->string value) " : " ty ")")]
      [1
        (str_cat.str-cat
          "(+ "
          (computed seed part ty (- depth 1))
          " "
          (computed seed (- value part) ty (- depth 1))
          ")")]
      [2
        (str_cat.str-cat
          "(- "
          (computed seed (+ value part) ty 0)
          " "
          (computed seed part ty (- depth 1))
          ")")]
      [3
        (str_cat.str-cat "(let [x " (computed seed value ty (- depth 1)) "] x)")]
      [4
        (str_cat.str-cat
          "(if (= 1 "
          (string.int->string (+ 1 (next! seed 2)))
          ") "
          (computed seed value ty (- depth 1))
          " "
          (computed seed value ty (- depth 1))
          ")")]
      [5
        (str_cat.str-cat "(comptime " (computed seed value ty (- depth 1)) ")")]
      [_
        (str_cat.str-cat
          "(cast "
          (computed seed value (& (type-name (next! seed 8))) (- depth 1))
          " : "
          ty
          ")")])))

;; VALUE as a decimal, hexadecimal or binary literal.
(define (literal [seed : (&mut seed i64)] [value : i64]) : String
  (let
    [base : i64
      (match (next! seed 3)
        [0 10]
        [1 16]
        [_ 2])]
    [digits : String ""]
    [rest : i64 value]
    (while (or (> rest 0) (= (string.string-length (& digits)) 0))
      (let
        [digit : i64 (% rest base)]
        (set!
          digits
          (str_cat.str-cat
            (string.substring "0123456789abcdef" digit 1)
            (& digits))))
      (set! rest (/ rest base)))
    (str_cat.str-cat
      (match base
        [10 ""]
        [16 "0x"]
        [_ "0b"])
      (& digits))))

(define (program-accepted? [source : String]) : bool
  (match (tc_api.typecheck-compiler-source source)
    [(Ok _) true]
    [(Err _) false]))

(define (calls [kind : i64] [first : (& str)] [second : (& str)]) : String
  (if (= kind 0)
    (str_cat.str-cat "(emit " first ")\n(emit " second ")\n")
    (str_cat.str-cat
      "(import (make 0 "
      first
      ") as a)\n(import (make 0 "
      second
      ") as b)\n")))

(define (pair-shares? [ty : (& str)] [first : (& str)] [second : (& str)]) : bool
  (let
    [macros : String
      (str_cat.str-cat
        "(defmacro (emit [n : "
        ty
        "]) : Decls `(define (answer) : "
        ty
        " ,n))\n(defmacro (make [_key : Expr] [n : "
        ty
        "]) : Module `(begin (module demo.made) (define (answer) : "
        ty
        " ,n)))\n")]
    [main : String "(define (main) : i64 0)"]
    [all? : bool true]
    (for [kind (iterator.range 0 2)]
      (set!
        all?
        (and
          all?
          (program-accepted?
            (str_cat.str-cat (& macros) (calls kind first second) (& main)))
          (program-accepted?
            (str_cat.str-cat (& macros) (calls kind second first) (& main))))))
    all?))

(test
  equal-operands-of-one-form-share-their-expansion
  (let
    [seed : i64 12411]
    (for [round (iterator.range 0 48)]
      (let
        [ty : String (type-name (% round 8))]
        [value : i64 (next! (&mut seed) 64)]
        [first : String (computed (&mut seed) value (& ty) 2)]
        [second : String (computed (&mut seed) value (& ty) 2)]
        (test.assert-true
          (pair-shares? (& ty) (& first) (& second))
          (str_cat.str-cat "computed: " (& first) " and " (& second)))
        (let
          [plain : String (literal (&mut seed) value)]
          [other : String (literal (&mut seed) value)]
          (test.assert-true
            (pair-shares? (& ty) (& plain) (& other))
            (str_cat.str-cat "literals: " (& plain) " and " (& other)))
          (test.assert-false
            (pair-shares? (& ty) (& first) (& plain))
            (str_cat.str-cat "both forms: " (& first) " and " (& plain))))))))