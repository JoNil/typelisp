;; A template's name keeps the binding of the macro's module when the generated
;; module that holds it also imports that name (#12862).
(import stdlib.arena)
(import stdlib.string)
(import provider_macros)

(defstruct Owner
  (n i64))

(define (pick) : i64
  1)

(define picked : i64
  10)

(define (destroy-safe! [_owner : arena.Arena]) : unit
  unit)

(defmacro (user [_T : type]) : Module
  `(begin
    (module entry.generated.user)
    (import prov.*)
    (import prov as pv)
    (import stdlib.arena.*)
    (import stdlib.arena)
    (import stdlib.string)
    (define (use) : i64
      (+ (pick) picked (* 100 (+ (pv.pick) pv.picked))))
    (define (value) : i64
      (let
        [f : (-> i64) pick]
        (f)))
    ;; With `stdlib.arena`'s own function the text would be freed memory.
    (define (kept) : i64
      (let
        [owner (arena.make)]
        [text : String (in-arena owner (string.append "for" "ward"))]
        (destroy-safe! owner)
        (string.string-length (string.append text "x"))))))

(import (user Owner) as user)
(import (provider_macros.user Owner) as provided)

(define (main) : i64
  (cond
    [(!= (user.use) 2211) 1]
    [(!= (user.value) 1) 2]
    [(!= (user.kept) 8) 3]
    [(!= (provided.use) 2244) 4]
    [else 42]))