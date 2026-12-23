;; The macros of `operand_macros`, called from another macro's template with the caller's operand.
(import operand_macros)

(define (vault) : operand_macros.Vault
  (operand_macros.vault))

(defmacro (drop-i64 [v : Expr]) : i64
  `(operand_macros.drop-i64 ,v))

(defmacro (dup-i64 [v : Expr]) : i64
  `(operand_macros.dup-i64 ,v))

(defmacro (retype-i64 [v : Expr]) : i64
  `(operand_macros.retype-i64 ,v))

(defmacro (lambda-i64 [v : Expr]) : i64
  `(operand_macros.lambda-i64 ,v))

(defmacro (under-i64 [name : Expr] [init : Expr] [v : Expr]) : i64
  `(operand_macros.under-i64 ,name ,init ,v))

(defmacro (hide-i64 [v : Expr]) : i64
  `(operand_macros.hide-i64 ,v))

(defmacro (unsafe-i64 [v : Expr]) : i64
  `(operand_macros.unsafe-i64 ,v))

(defmacro (own-i64 [v : Expr]) : i64
  `(operand_macros.own-i64 ,v))

(defmacro (drop-string [v : Expr]) : i64
  `(operand_macros.drop-string ,v))

(defmacro (dup-string [v : Expr]) : i64
  `(operand_macros.dup-string ,v))

(defmacro (retype-string [v : Expr]) : i64
  `(operand_macros.retype-string ,v))

(defmacro (lambda-string [v : Expr]) : i64
  `(operand_macros.lambda-string ,v))

(defmacro (under-string [name : Expr] [init : Expr] [v : Expr]) : i64
  `(operand_macros.under-string ,name ,init ,v))

(defmacro (hide-string [v : Expr]) : i64
  `(operand_macros.hide-string ,v))

(defmacro (unsafe-string [v : Expr]) : i64
  `(operand_macros.unsafe-string ,v))

(defmacro (own-string [v : Expr]) : i64
  `(operand_macros.own-string ,v))

(defmacro (drop-unit [v : Expr]) : i64
  `(operand_macros.drop-unit ,v))

(defmacro (dup-unit [v : Expr]) : i64
  `(operand_macros.dup-unit ,v))

(defmacro (retype-unit [v : Expr]) : i64
  `(operand_macros.retype-unit ,v))

(defmacro (lambda-unit [v : Expr]) : i64
  `(operand_macros.lambda-unit ,v))

(defmacro (under-unit [name : Expr] [init : Expr] [v : Expr]) : i64
  `(operand_macros.under-unit ,name ,init ,v))

(defmacro (hide-unit [v : Expr]) : i64
  `(operand_macros.hide-unit ,v))

(defmacro (unsafe-unit [v : Expr]) : i64
  `(operand_macros.unsafe-unit ,v))

(defmacro (own-unit [v : Expr]) : i64
  `(operand_macros.own-unit ,v))