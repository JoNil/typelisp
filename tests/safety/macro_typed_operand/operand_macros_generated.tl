;; The macros of `operand_macros`, declared by a macro in a generated module.
(defmacro (make) : Module
  `(begin
    (module operand.generated.macros)
    (import stdlib.comptime)
    (defstruct Vault
      (number i64 (:opaque))
      (name String (:opaque)))
    (define (vault) : Vault
      (Vault 8 "eight"))
    (unsafe
      (define (raw-count) : i64
        6))
    (define (own-i64-value) : i64
      8)
    (define (own-string-value) : String
      "eight")
    (define (own-unit-value) : unit
      unit)
    (defmacro (drop-i64 [_v : i64]) : i64
      `(cast 1 : i64))
    (defmacro (dup-i64 [v : i64]) : i64
      `(let
        [a ,v]
        [b ,v]
        (cast 2 : i64)))
    (defmacro (retype-i64 [v : i64]) : i64
      `(let
        [t : i32 ,v]
        (cast t : i64)))
    (defmacro (lambda-i64 [v : i64]) : i64
      `(let
        [f : (-> i64)
          (lambda () : i64
            (let
              [t ,v]
              (cast 4 : i64)))]
        (f)))
    (defmacro (under-i64 [name : Expr] [init : Expr] [v : i64]) : i64
      (match name
        [(comptime.Expr.Var spelled)
          (comptime.expr-let-scope
            spelled
            init
            `(let
              [t ,v]
              (cast 3 : i64)))]
        [_ (comptime.comptime-error "expected a name")]))
    (defmacro (hide-i64 [v : i64]) : i64
      `(let
        [x (cast 7 : i64)]
        [t ,v]
        (cast 5 : i64)))
    (defmacro (unsafe-i64 [v : i64]) : i64
      `(unsafe
        (let
          [t ,v]
          (cast (raw-count) : i64))))
    (defmacro (own-i64 [v : i64]) : i64
      `(let
        [own (own-i64-value)]
        [t ,v]
        (own-i64-value)))
    (defmacro (drop-string [_v : String]) : i64
      `(cast 1 : i64))
    (defmacro (dup-string [v : String]) : i64
      `(let
        [a ,v]
        [b ,v]
        (cast 2 : i64)))
    (defmacro (retype-string [v : String]) : i64
      `(let
        [t : i64 ,v]
        (cast t : i64)))
    (defmacro (lambda-string [v : String]) : i64
      `(let
        [f : (-> i64)
          (lambda () : i64
            (let
              [t ,v]
              (cast 4 : i64)))]
        (f)))
    (defmacro (under-string [name : Expr] [init : Expr] [v : String]) : i64
      (match name
        [(comptime.Expr.Var spelled)
          (comptime.expr-let-scope
            spelled
            init
            `(let
              [t ,v]
              (cast 3 : i64)))]
        [_ (comptime.comptime-error "expected a name")]))
    (defmacro (hide-string [v : String]) : i64
      `(let
        [x "seven"]
        [t ,v]
        (cast 5 : i64)))
    (defmacro (unsafe-string [v : String]) : i64
      `(unsafe
        (let
          [t ,v]
          (cast (raw-count) : i64))))
    (defmacro (own-string [v : String]) : i64
      `(let
        [own (own-string-value)]
        [t ,v]
        (own-i64-value)))
    (defmacro (drop-unit [_v : unit]) : i64
      `(cast 1 : i64))
    (defmacro (dup-unit [v : unit]) : i64
      `(let
        [a ,v]
        [b ,v]
        (cast 2 : i64)))
    (defmacro (retype-unit [v : unit]) : i64
      `(let
        [t : i64 ,v]
        (cast t : i64)))
    (defmacro (lambda-unit [v : unit]) : i64
      `(let
        [f : (-> i64)
          (lambda () : i64
            (let
              [t ,v]
              (cast 4 : i64)))]
        (f)))
    (defmacro (under-unit [name : Expr] [init : Expr] [v : unit]) : i64
      (match name
        [(comptime.Expr.Var spelled)
          (comptime.expr-let-scope
            spelled
            init
            `(let
              [t ,v]
              (cast 3 : i64)))]
        [_ (comptime.comptime-error "expected a name")]))
    (defmacro (hide-unit [v : unit]) : i64
      `(let
        [x unit]
        [t ,v]
        (cast 5 : i64)))
    (defmacro (unsafe-unit [v : unit]) : i64
      `(unsafe
        (let
          [t ,v]
          (cast (raw-count) : i64))))
    (defmacro (own-unit [v : unit]) : i64
      `(let
        [own (own-unit-value)]
        [t ,v]
        (own-i64-value)))))