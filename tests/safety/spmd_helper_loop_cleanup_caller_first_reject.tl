;; An SPMD body calls a helper whose array loop leaves items to clean up, which
;; replaces the global that a view is of. The caller is far before the helper, so
;; the helper's own check comes after the caller's.
(import stdlib.iterator)

(defstruct Place
  (a i64)
  (b i64))

(define place : Place
  (Place 1 2))

(define (replace-place [n : i64]) : unit
  (set! place (Place n n)))

(defstruct Tok
  (:cleanup close-tok)
  (n i64 (:cleanup replace-place)))

(define (stop) : never
  (while true
    unit)
  (stop))

;; More functions than the compiler checks as one group, to put between the
;; caller and the helper.
(defmacro (far-apart) : Decls
  `(begin
    (define (far-0) : unit
      unit)
    (define (far-1) : unit
      unit)
    (define (far-2) : unit
      unit)
    (define (far-3) : unit
      unit)
    (define (far-4) : unit
      unit)
    (define (far-5) : unit
      unit)
    (define (far-6) : unit
      unit)
    (define (far-7) : unit
      unit)
    (define (far-8) : unit
      unit)
    (define (far-9) : unit
      unit)
    (define (far-10) : unit
      unit)
    (define (far-11) : unit
      unit)
    (define (far-12) : unit
      unit)
    (define (far-13) : unit
      unit)
    (define (far-14) : unit
      unit)
    (define (far-15) : unit
      unit)
    (define (far-16) : unit
      unit)
    (define (far-17) : unit
      unit)
    (define (far-18) : unit
      unit)
    (define (far-19) : unit
      unit)
    (define (far-20) : unit
      unit)
    (define (far-21) : unit
      unit)
    (define (far-22) : unit
      unit)
    (define (far-23) : unit
      unit)
    (define (far-24) : unit
      unit)
    (define (far-25) : unit
      unit)
    (define (far-26) : unit
      unit)
    (define (far-27) : unit
      unit)
    (define (far-28) : unit
      unit)
    (define (far-29) : unit
      unit)
    (define (far-30) : unit
      unit)
    (define (far-31) : unit
      unit)
    (define (far-32) : unit
      unit)
    (define (far-33) : unit
      unit)
    (define (far-34) : unit
      unit)
    (define (far-35) : unit
      unit)
    (define (far-36) : unit
      unit)
    (define (far-37) : unit
      unit)
    (define (far-38) : unit
      unit)
    (define (far-39) : unit
      unit)
    (define (far-40) : unit
      unit)
    (define (far-41) : unit
      unit)
    (define (far-42) : unit
      unit)
    (define (far-43) : unit
      unit)
    (define (far-44) : unit
      unit)
    (define (far-45) : unit
      unit)
    (define (far-46) : unit
      unit)
    (define (far-47) : unit
      unit)
    (define (far-48) : unit
      unit)
    (define (far-49) : unit
      unit)
    (define (far-50) : unit
      unit)
    (define (far-51) : unit
      unit)
    (define (far-52) : unit
      unit)
    (define (far-53) : unit
      unit)
    (define (far-54) : unit
      unit)
    (define (far-55) : unit
      unit)
    (define (far-56) : unit
      unit)
    (define (far-57) : unit
      unit)
    (define (far-58) : unit
      unit)
    (define (far-59) : unit
      unit)
    (define (far-60) : unit
      unit)
    (define (far-61) : unit
      unit)
    (define (far-62) : unit
      unit)
    (define (far-63) : unit
      unit)
    (define (far-64) : unit
      unit)
    (define (far-65) : unit
      unit)))

(define (read-after [view : (& r Place)] [out : (&mut (Slice i64))]) : i64
  (foreach ([i : i64 0 (length out)]) (set! (array-ref out i) (helper i)))
  view.a)

(define (main) : i64
  (let
    [out : (Array i64 4) (make-array i64 4)]
    (read-after (& place) (&mut out))))

(far-apart)

(define (helper [x : i64]) : i64
  (begin
    (for [_tok (array (Tok 7) (Tok 8))]
      [_i (iterator.range 0 0)]
      (stop))
    (+ x 1)))