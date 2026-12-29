(module generic_provider)

(import stdlib.comptime)

(defmacro (extern-family [T : type]) : Module
  (let
    [module-name : Expr
      (expr-var
        (comptime.string-append "generic_provider.extern." (type-key T)))]
    `(begin
      (module ,module-name)
      (unsafe
        (extern (c-close [x : ,T]) : unit (:symbol "tl_arena_poison_enable")))
      (defstruct Boxed
        (:cleanup close-boxed)
        (v ,T (:cleanup c-close))))))

(defmacro (wrapper-family [T : type]) : Module
  (let
    [module-name : Expr
      (expr-var
        (comptime.string-append "generic_provider.wrapper." (type-key T)))]
    `(begin
      (module ,module-name)
      (unsafe
        (extern (c-close [x : ,T]) : unit (:symbol "tl_arena_poison_enable")))
      (unsafe
        (define (close [x : ,T]) : unit
          (unsafe
            (c-close x))))
      (defstruct Boxed
        (:cleanup close-boxed)
        (v ,T (:cleanup close)))
      (define (make [x : ,T]) : Boxed
        (Boxed x)))))