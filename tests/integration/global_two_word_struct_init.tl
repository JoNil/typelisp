;; #11768: an initializer returns a struct of two words in the registers their
;; classes name, and startup stores those registers into the global. Exits 42, or
;; the number of the first wrong field.
(defstruct FF
  (a f64)
  (b f64))

(defstruct FI
  (a f64)
  (b i64))

(defstruct IF
  (a i64)
  (b f64))

(defstruct II
  (a i64)
  (b i64))

(defstruct SF
  (a f32)
  (b f32)
  (c f64))

(defstruct FS
  (a f64)
  (b f32))

(defenum E
  (N)
  (S f64))

(define two-floats : FF
  (FF 1.0 2.0))
(define float-int : FI
  (FI 3.0 4))
(define int-float : IF
  (IF 5 6.0))
(define two-ints : II
  (II 7 8))
(define small-floats : SF
  (SF (cast 9.0 : f32) (cast 10.0 : f32) 11.0))
(define float-small : FS
  (FS 12.0 (cast 13.0 : f32)))
(define e : E
  (E.S 18.0))
(define s : String
  "nineteen")

(define (main) : i64
  (cond
    [(!= (cast two-floats.a : i64) 1) 1]
    [(!= (cast two-floats.b : i64) 2) 2]
    [(!= (cast float-int.a : i64) 3) 3]
    [(!= float-int.b 4) 4]
    [(!= int-float.a 5) 5]
    [(!= (cast int-float.b : i64) 6) 6]
    [(!= two-ints.a 7) 7]
    [(!= two-ints.b 8) 8]
    [(!= (cast small-floats.a : i64) 9) 9]
    [(!= (cast small-floats.b : i64) 10) 10]
    [(!= (cast small-floats.c : i64) 11) 11]
    [(!= (cast float-small.a : i64) 12) 12]
    [(!= (cast float-small.b : i64) 13) 13]
    [(!=
        (match e
          [(S x) (cast x : i64)]
          [(N) 0])
        18)
      18]
    [(!= (length s) 8) 19]
    [else 42]))