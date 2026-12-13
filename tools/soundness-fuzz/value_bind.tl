;; value_bind - soundness-fuzz family 7 (#11763): copyable values bound by
;; `match` and `let` while their source, and the binding, are written.
;;
;; Programs declare copyable locals (an i64, an f64 and structs of one or two
;; words), then mix whole-value and destructuring `match` bindings, `let`
;; copies, `match` on a branch result, `set!` of a field or a whole value,
;; `&mut` writes by a callee, and call arguments that write a variable an
;; earlier argument read, under nested `if` and counted `while`. Any variable
;; or binding in scope can be written at any point.
;;
;; A binding of a copyable value keeps the value it had when it was bound (SPEC
;; 4.7.2), so the model gives every binding slots of its own and runs the
;; recorded statements on them. It never asks the compiler.
(import gen)
(import stdlib.str_cat)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector i64) as ivec)

;; Variable kinds.
(define k-int : i64
  0)
(define k-float : i64
  1)
(define k-one : i64
  2)
(define k-outer : i64
  3)
(define k-real : i64
  4)
(define k-two : i64
  5)
(define kind-count : i64
  6)

;; Recorded statements. Each is `op-width` words: the op, then its operands. A
;; value expression is three operands: two variables (-1 for `k`) and a constant.
(define op-width : i64
  6)
(define op-new : i64
  0)
(define op-copy : i64
  1)
(define op-take : i64
  2)
(define op-choose : i64
  3)
(define op-set : i64
  4)
(define op-field : i64
  5)
(define op-read : i64
  6)
(define op-args : i64
  7)
(define op-if : i64
  8)
(define op-else : i64
  9)
(define op-loop : i64
  10)
(define op-end : i64
  11)
(define max-vars : i64
  64)
(define max-depth : i64
  4)

(defstruct Model
  (k i64)
  (kinds (Array i64 64))
  (open (Array bool 64))
  ;; Two value slots for each variable.
  (vals (Array i64 128))
  (vars i64)
  (budget i64)
  (ops ivec.Vec)
  (acc i64))

(defstruct Value
  (a i64)
  (b i64)
  (c i64))

(define (new-model [k : i64]) : Model
  (Model
    k
    (make-array i64 64)
    (make-array bool 64)
    (make-array i64 128)
    0
    22
    (ivec.new)
    0))

(define (line! [g : (&mut g gen.GenState)] [n : i64] [text : String]) : unit
  (let
    [out : String text]
    [i : i64 0]
    (while (< i n)
      (set! out (str_cat.str-cat "  " out))
      (+= i 1))
    (gen.emit! g out)))

(define (name [v : i64]) : String
  (str_cat.str-cat "v" (gen.num v)))

(define (kind-name [kind : i64]) : String
  (cond
    [(= kind k-int) "i64"]
    [(= kind k-float) "f64"]
    [(= kind k-one) "One"]
    [(= kind k-outer) "Outer"]
    [(= kind k-real) "Real"]
    [else "Two"]))

;; The i64 a variable reads as.
(define (read-text [m : (& m Model)] [v : i64]) : String
  (if (< v 0)
    "k"
    (let
      [kind : i64 (array-ref m.kinds v)]
      (cond
        [(= kind k-int) (name v)]
        [(= kind k-float) (str_cat.str-cat "(cast " (name v) " : i64)")]
        [(= kind k-one) (str_cat.str-cat (name v) ".x")]
        [(= kind k-outer) (str_cat.str-cat (name v) ".one.x")]
        [(= kind k-real) (str_cat.str-cat "(cast " (name v) ".x : i64)")]
        [else (str_cat.str-cat "(+ " (name v) ".x (* 2 " (name v) ".y))")]))))

(define (read-model [m : (& m Model)] [v : i64]) : i64
  (if (< v 0)
    m.k
    (let
      [x : i64 (array-ref m.vals (* 2 v))]
      (if (= (array-ref m.kinds v) k-two)
        (+ x (* 2 (array-ref m.vals (+ (* 2 v) 1))))
        x))))

(define (value-text [m : (& m Model)] [value : Value]) : String
  (str_cat.str-cat
    "(bit-and (+ "
    (read-text m value.a)
    " "
    (read-text m value.b)
    " "
    (gen.num value.c)
    ") 4095)"))

;; `value` as a whole variable of `kind`. A `Two` gets the constant as its second
;; field.
(define (build-text [m : (& m Model)] [kind : i64] [value : Value]) : String
  (let
    [text : String (value-text m value)]
    (cond
      [(= kind k-int) text]
      [(= kind k-float) (str_cat.str-cat "(cast " text " : f64)")]
      [(= kind k-one) (str_cat.str-cat "(One " text ")")]
      [(= kind k-outer) (str_cat.str-cat "(Outer (One " text "))")]
      [(= kind k-real) (str_cat.str-cat "(Real (cast " text " : f64))")]
      [else (str_cat.str-cat "(Two " text " " (gen.num value.c) ")")])))

;; ---------------------------------------------------------------------------
;; Draws
(define (add-var! [m : (&mut m Model)] [kind : i64]) : i64
  (let
    [v : i64 m.vars]
    (set! (array-ref m.kinds v) kind)
    (set! (array-ref m.open v) true)
    (+= m.vars 1)
    v))

;; Ends the scope of every variable from `mark` on.
(define (close-vars! [m : (&mut m Model)] [mark : i64]) : unit
  (let
    [v : i64 mark]
    (while (< v m.vars)
      (set! (array-ref m.open v) false)
      (+= v 1))))

;; A variable in scope, near the innermost one more often than not, of kind
;; `kind` when that is not negative; -1 when none is.
(define (pick-var! [g : (&mut g gen.GenState)] [m : (& m Model)] [kind : i64]) : i64
  (let
    [skip : i64 (gen.gen-range! g 0 4)]
    [found : i64 -1]
    [v : i64 (- m.vars 1)]
    (while (and (>= v 0) (>= skip 0))
      (when
        (and
          (array-ref m.open v)
          (or (< kind 0) (= (array-ref m.kinds v) kind)))
        (set! found v)
        (-= skip 1))
      (-= v 1))
    found))

(define (pick-value! [g : (&mut g gen.GenState)] [m : (& m Model)]) : Value
  (let
    [a : i64
      (if (< (gen.gen-range! g 0 4) 1)
        -1
        (pick-var! g m -1))]
    [b : i64
      (if (< (gen.gen-range! g 0 2) 1)
        -1
        (pick-var! g m -1))]
    (Value a b (gen.gen-range! g 1 100))))

(define (record!
  [m : (&mut m Model)]
  [op : i64]
  [dst : i64]
  [src : i64]
  [value : Value]) : i64
  (let
    [at : i64 (ivec.len (& m.ops))]
    (ivec.push-ref! (&mut m.ops) op)
    (ivec.push-ref! (&mut m.ops) dst)
    (ivec.push-ref! (&mut m.ops) src)
    (ivec.push-ref! (&mut m.ops) value.a)
    (ivec.push-ref! (&mut m.ops) value.b)
    (ivec.push-ref! (&mut m.ops) value.c)
    at))

(define (no-value) : Value
  (Value -1 -1 0))

;; ---------------------------------------------------------------------------
;; The model's run
(define (mix-acc! [m : (&mut m Model)] [x : i64]) : unit
  (set! m.acc (gen.mix m.acc x)))

(define (store! [m : (&mut m Model)] [v : i64] [x : i64] [y : i64]) : unit
  (set! (array-ref m.vals (* 2 v)) x)
  (set! (array-ref m.vals (+ (* 2 v) 1)) y))

(define (copy-var! [m : (&mut m Model)] [dst : i64] [src : i64]) : unit
  (store! m dst (array-ref m.vals (* 2 src)) (array-ref m.vals (+ (* 2 src) 1))))

(define (op-word [m : (& m Model)] [at : i64] [word : i64]) : i64
  (ivec.get (& m.ops) (+ at word) 0))

(define (value-model [m : (& m Model)] [at : i64]) : i64
  (bit-and
    (+
      (read-model m (op-word m at 3))
      (read-model m (op-word m at 4))
      (op-word m at 5))
    4095))

;; The position after the statement list that starts at `at`: its `op-else` or
;; `op-end`.
(define (list-end [m : (& m Model)] [start : i64]) : i64
  (let
    [at : i64 start]
    [depth : i64 0]
    (while true
      (let
        [op : i64 (op-word m at 0)]
        (cond
          [(or (= op op-if) (= op op-loop)) (+= depth 1)]
          [(and (= depth 0) (or (= op op-else) (= op op-end))) (return at)]
          [(= op op-end) (-= depth 1)]
          [else unit]))
      (+= at op-width))
    at))

(define (run! [m : (&mut m Model)] [start : i64] [end : i64]) : unit
  (let
    [at : i64 start]
    (while (< at end)
      (let
        [op : i64 (op-word m at 0)]
        [dst : i64 (op-word m at 1)]
        [src : i64 (op-word m at 2)]
        [c : i64 (op-word m at 5)]
        (cond
          [(or (= op op-new) (= op op-set)) (store! m dst (value-model m at) c)]
          [(= op op-copy) (copy-var! m dst src)]
          ;; A destructured struct: one binding for each word.
          [(= op op-take)
            (store! m dst (array-ref m.vals (* 2 src)) 0)
            (when
              (= (array-ref m.kinds src) k-two)
              (store! m (+ dst 1) (array-ref m.vals (+ (* 2 src) 1)) 0))]
          [(= op op-choose)
            (copy-var!
              m
              dst
              (if (< m.k c)
                src
                (op-word m at 3)))]
          [(= op op-field)
            (set! (array-ref m.vals (* 2 dst)) (value-model m at))]
          [(= op op-read) (mix-acc! m (read-model m src))]
          ;; `(args before (begin (set! dst value) 5) after)`
          [(= op op-args)
            (let
              [before : i64 (read-model m src)]
              (store! m dst (value-model m at) c)
              (mix-acc! m (+ before (+ 10 (* 3 (read-model m src))))))]
          [(= op op-if)
            (let
              [else-at : i64 (list-end m (+ at op-width))]
              [end-at : i64 (list-end m (+ else-at op-width))]
              (if (< (read-model m src) c)
                (run! m (+ at op-width) else-at)
                (run! m (+ else-at op-width) end-at))
              (set! at end-at))]
          [(= op op-loop)
            (let
              [end-at : i64 (list-end m (+ at op-width))]
              [i : i64 0]
              (while (< i c)
                (run! m (+ at op-width) end-at)
                (+= i 1))
              (set! at end-at))]
          [else unit]))
      (+= at op-width))))

;; ---------------------------------------------------------------------------
;; Statements
;;
;; The twin's injected line: a moved Box read after a `match` bound it.
(define (inject! [g : (&mut g gen.GenState)] [n : i64]) : unit
  (let
    [pad : String ""]
    [i : i64 0]
    (while (< i n)
      (set! pad (str_cat.str-cat "  " pad))
      (+= i 1))
    (gen.emit-bad!
      g
      (str_cat.str-cat
        pad
        "(let [owner : (Box i64) (box 1)] (match owner [taken (set! acc (+ (deref taken) (deref owner)))]))"))
    (set! g.viol-block -1)))

(define (statement-start! [g : (&mut g gen.GenState)] [n : i64]) : unit
  (cond
    [(< g.viol-block 0) unit]
    [(= g.viol-block 0) (inject! g n)]
    [else (-= g.viol-block 1)]))

(define (gen-body!
  [g : (&mut g gen.GenState)]
  [m : (&mut m Model)]
  [n : i64]
  [depth : i64]) : unit
  (let
    [mark : i64 m.vars]
    [count : i64 (gen.gen-range! g 1 5)]
    [i : i64 0]
    (while (< i count)
      (gen-statement! g m n depth)
      (+= i 1))
    (close-vars! m mark)))

;; A read of `v` closes every binding's scope, so its value is always observed.
(define (gen-read!
  [g : (&mut g gen.GenState)]
  [m : (&mut m Model)]
  [n : i64]
  [v : i64]) : unit
  (let
    [_at : i64 (record! m op-read -1 v (no-value))]
    (line! g n (str_cat.str-cat "(set! acc (mix acc " (read-text m v) "))"))))

(define (gen-write! [g : (&mut g gen.GenState)] [m : (&mut m Model)] [n : i64]) : unit
  (let
    [v : i64 (pick-var! g m -1)]
    [kind : i64 (array-ref m.kinds v)]
    [value : Value (pick-value! g m)]
    [form : i64 (gen.gen-range! g 0 5)]
    (cond
      [(and (< form 2) (>= kind k-one))
        (let
          [_at : i64 (record! m op-field v -1 value)]
          (line!
            g
            n
            (str_cat.str-cat
              "(set! "
              (name v)
              (if (= kind k-outer)
                ".one.x "
                ".x ")
              (if (= kind k-real)
                (str_cat.str-cat "(cast " (value-text m value) " : f64)")
                (value-text m value))
              ")")))]
      [(< form 4)
        (let
          [_at : i64 (record! m op-set v -1 value)]
          (line!
            g
            n
            (str_cat.str-cat
              "(set! "
              (name v)
              " "
              (build-text m kind value)
              ")")))]
      [else
        (let
          [_at : i64 (record! m op-set v -1 value)]
          (line!
            g
            n
            (str_cat.str-cat
              (str_cat.str-cat
                "(poke-"
                (kind-name kind)
                " "
                (build-text m kind value))
              " (&mut "
              (name v)
              "))")))])))

;; A later argument writes the variable the first one read.
(define (gen-args! [g : (&mut g gen.GenState)] [m : (&mut m Model)] [n : i64]) : unit
  (let
    [v : i64 (pick-var! g m -1)]
    [src : i64
      (if (< (gen.gen-range! g 0 3) 2)
        v
        (pick-var! g m -1))]
    [value : Value (pick-value! g m)]
    [_at : i64 (record! m op-args v src value)]
    (line!
      g
      n
      (str_cat.str-cat
        (str_cat.str-cat
          "(set! acc (mix acc (args "
          (read-text m src)
          " (begin (set! "
          (name v)
          " ")
        (build-text m (array-ref m.kinds v) value)
        ") 5) "
        (read-text m src)
        ")))"))))

;; The body of a binding, its closing read and its closing delimiters.
(define (gen-scope!
  [g : (&mut g gen.GenState)]
  [m : (&mut m Model)]
  [n : i64]
  [depth : i64]
  [v : i64]
  [close : String]) : unit
  (gen-body! g m (+ n 1) (+ depth 1))
  (gen-read! g m (+ n 1) v)
  (line! g (+ n 1) close)
  (close-vars! m v))

(define (gen-binding!
  [g : (&mut g gen.GenState)]
  [m : (&mut m Model)]
  [n : i64]
  [depth : i64]) : unit
  (let
    [src : i64 (pick-var! g m -1)]
    [kind : i64 (array-ref m.kinds src)]
    [other : i64 (pick-var! g m kind)]
    [bound : i64 (gen.gen-range! g 0 12)]
    [form : i64 (gen.gen-range! g 0 10)]
    (cond
      [(and (< form 5) (>= kind k-one))
        (let
          [v : i64
            (add-var!
              m
              (cond
                [(= kind k-outer) k-one]
                [(= kind k-real) k-float]
                [else k-int]))]
          [deep : bool (and (= kind k-outer) (< (gen.gen-range! g 0 2) 1))]
          (when deep (set! (array-ref m.kinds v) k-int))
          (when
            (= kind k-two)
            (let
              [_second : i64 (add-var! m k-int)]
              unit))
          (let
            [_at : i64 (record! m op-take v src (no-value))]
            (line!
              g
              n
              (str_cat.str-cat
                (str_cat.str-cat
                  "(match "
                  (name src)
                  " [("
                  (kind-name kind)
                  " ")
                (cond
                  [deep (str_cat.str-cat "(One " (name v) ")")]
                  [(= kind k-two) (str_cat.str-cat (name v) " " (name (+ v 1)))]
                  [else (name v)])
                ")"))
            (gen-scope! g m n depth v "])")))]
      [(< form 7)
        (let
          [v : i64 (add-var! m kind)]
          [_at : i64 (record! m op-copy v src (no-value))]
          (line! g n (str_cat.str-cat "(match " (name src) " [" (name v)))
          (gen-scope! g m n depth v "])"))]
      [(< form 8)
        (let
          [v : i64 (add-var! m kind)]
          [_at : i64 (record! m op-choose v src (Value other -1 bound))]
          (line!
            g
            n
            (str_cat.str-cat
              (str_cat.str-cat
                "(match (if (< k "
                (gen.num bound)
                ") "
                (name src)
                " ")
              (name other)
              ") ["
              (name v)))
          (gen-scope! g m n depth v "])"))]
      [(< form 9)
        (let
          [v : i64 (add-var! m kind)]
          [_at : i64 (record! m op-copy v src (no-value))]
          (line!
            g
            n
            (str_cat.str-cat
              (str_cat.str-cat "(let [" (name v) " : " (kind-name kind) " ")
              (name src)
              "]"))
          (gen-scope! g m n depth v ")"))]
      [else
        (let
          [value : Value (pick-value! g m)]
          [new-kind : i64 (gen.gen-range! g 0 kind-count)]
          [v : i64 m.vars]
          [_at : i64 (record! m op-new v -1 value)]
          (line!
            g
            n
            (str_cat.str-cat
              (str_cat.str-cat "(let [" (name v) " : " (kind-name new-kind) " ")
              (build-text m new-kind value)
              "]"))
          (let
            [_new : i64 (add-var! m new-kind)]
            unit)
          (gen-scope! g m n depth v ")"))])))

(define (gen-branch!
  [g : (&mut g gen.GenState)]
  [m : (&mut m Model)]
  [n : i64]
  [depth : i64]) : unit
  (let
    [src : i64 (pick-var! g m -1)]
    [bound : i64 (gen.gen-range! g 0 400)]
    [_if : i64 (record! m op-if -1 src (Value -1 -1 bound))]
    (line!
      g
      n
      (str_cat.str-cat "(if (< " (read-text m src) " " (gen.num bound) ")"))
    (line! g (+ n 1) "(begin")
    (gen-body! g m (+ n 2) (+ depth 1))
    (line! g (+ n 2) "unit)")
    (let
      [_else : i64 (record! m op-else -1 -1 (no-value))]
      unit)
    (line! g (+ n 1) "(begin")
    (gen-body! g m (+ n 2) (+ depth 1))
    (line! g (+ n 2) "unit))")
    (let
      [_end : i64 (record! m op-end -1 -1 (no-value))]
      unit)))

(define (gen-loop!
  [g : (&mut g gen.GenState)]
  [m : (&mut m Model)]
  [n : i64]
  [depth : i64]) : unit
  (let
    [count : i64 (gen.gen-range! g 1 5)]
    [at : i64 (record! m op-loop -1 -1 (Value -1 -1 count))]
    (line!
      g
      n
      (str_cat.str-cat
        (str_cat.str-cat "(let [i" (gen.num at) " : i64 0] (while (< i")
        (gen.num at)
        " "
        (gen.num count)
        ")"))
    (gen-body! g m (+ n 1) (+ depth 1))
    (line! g (+ n 1) (str_cat.str-cat "(+= i" (gen.num at) " 1)))"))
    (let
      [_end : i64 (record! m op-end -1 -1 (no-value))]
      unit)))

(define (gen-statement!
  [g : (&mut g gen.GenState)]
  [m : (&mut m Model)]
  [n : i64]
  [depth : i64]) : unit
  (statement-start! g n)
  (-= m.budget 1)
  (let
    [r : i64 (gen.gen-range! g 0 20)]
    [nest : bool
      (and (< depth max-depth) (> m.budget 0) (< (+ m.vars 2) max-vars))]
    (cond
      [(and nest (< r 8)) (gen-binding! g m n depth)]
      [(and nest (< r 10)) (gen-loop! g m n depth)]
      [(and nest (< r 11)) (gen-branch! g m n depth)]
      [(< r 13) (gen-args! g m n)]
      [(< r 15) (gen-read! g m n (pick-var! g m -1))]
      [else (gen-write! g m n)])))

;; ---------------------------------------------------------------------------
;; Programs
(define (emit-prelude! [g : (&mut g gen.GenState)]) : unit
  (gen.emit! g "(import stdlib.runtime)")
  (gen.emit-report-prelude! g)
  (gen.emit! g "(defstruct One (x i64))")
  (gen.emit! g "(defstruct Outer (one One))")
  (gen.emit! g "(defstruct Real (x f64))")
  (gen.emit! g "(defstruct Two (x i64) (y i64))")
  (gen.emit! g "")
  (gen.emit!
    g
    "(define (mix [a : i64] [x : i64]) : i64 (bit-and (+ (* a 3) x) 1048575))")
  (gen.emit!
    g
    "(define (args [a : i64] [b : i64] [c : i64]) (:cold) : i64 (+ a (+ (* 2 b) (* 3 c))))")
  (let
    [kind : i64 0]
    (while (< kind kind-count)
      (gen.emit!
        g
        (str_cat.str-cat
          (str_cat.str-cat
            "(define (poke-"
            (kind-name kind)
            " [v : "
            (kind-name kind))
          "] [r : (&mut "
          (kind-name kind)
          ")]) (:cold) : unit (set! (deref r) v))"))
      (+= kind 1)))
  (gen.emit! g ""))

;; Function `sc<index>`; returns its result for argument `k`.
(define (gen-function!
  [g : (&mut g gen.GenState)]
  [index : i64]
  [k : i64]
  [last? : bool]) : i64
  (let
    [m : Model (new-model k)]
    [count : i64 (gen.gen-range! g 2 5)]
    [statements : i64 (gen.gen-range! g 3 8)]
    [i : i64 0]
    (line!
      g
      0
      (str_cat.str-cat
        "(define (sc"
        (gen.num index)
        " [k : i64]) (:cold) : i64"))
    (line! g 1 "(let")
    (line! g 2 "[acc : i64 0]")
    (while (< i count)
      (let
        [kind : i64 (gen.gen-range! g 0 kind-count)]
        [value : Value (Value -1 -1 (gen.gen-range! g 1 100))]
        [_at : i64 (record! (&mut m) op-new i -1 value)]
        (line!
          g
          2
          (str_cat.str-cat
            (str_cat.str-cat "[" (name i) " : " (kind-name kind) " ")
            (build-text (& m) kind value)
            "]"))
        (let
          [_new : i64 (add-var! (&mut m) kind)]
          unit))
      (+= i 1))
    (set! i 0)
    (while (< i statements)
      (gen-statement! g (&mut m) 2 0)
      (+= i 1))
    (set! i 0)
    (while (< i count)
      (gen-read! g (&mut m) 2 i)
      (+= i 1))
    (when (and last? (>= g.viol-block 0)) (inject! g 2))
    (line! g 2 "acc))")
    (gen.emit! g "")
    (run! (&mut m) 0 (ivec.len (& m.ops)))
    m.acc))

(define (generate! [g : (&mut g gen.GenState)]) : String
  (let
    [functions : i64 (gen.gen-range! g 2 5)]
    [ks : (Array i64 6) (make-array i64 6)]
    [out : i64 0]
    [j : i64 0]
    (set! g.viol-scen 0)
    (set! g.viol-block (gen.gen-range! g 0 40))
    (emit-prelude! g)
    (while (< j functions)
      (let
        [k : i64 (gen.gen-range! g 0 10)]
        (set! (array-ref ks j) k)
        (set! out (gen.mix out (gen-function! g j k (= j (- functions 1))))))
      (+= j 1))
    (gen.emit-main! g (& ks) functions "0")
    (str_cat.str-cat "out=" (gen.num out) " hits=0")))

(define (generate [state : gen.GenState]) : gen.Case
  (let
    [g : gen.GenState state]
    [expect : String (generate! (&mut g))]
    (gen.finish (& g) "use-after-match-binding" "none" "E0208" expect)))