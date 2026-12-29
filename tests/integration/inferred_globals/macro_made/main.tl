;; A global without an annotation that a macro declares gets its type like a
;; written one, also when its initializer names what the macro's own module
;; declares or imports (#12280).
(import dep)
(import dep.made as renamed)
(import dep.remade)

(define (helper) : unit
  unit)

(define late-seed
  false)

(define (main) : i64
  (cond
    [(!= (dep.check) 0) (dep.check)]
    [(!= renamed 41) 11]
    [(!= remade 41) 12]
    [late-seed 13]
    [else
      (begin
        (helper)
        42)]))