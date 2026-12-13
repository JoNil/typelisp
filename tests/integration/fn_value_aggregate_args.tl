;; #11725, #11737: System V passes a tuple or array over 16 bytes by value on the
;; stack. A call through a function value must do that too when the aggregate
;; is built in the call, whose address is then the argument itself.
(defstruct Big
  (a i64)
  (b i64)
  (c i64))

(define (tuple-digits [t : (Tuple i64 i64 i64)] [x : i64])
  (:cold) : i64
  (+ x (+ (* 100 (tuple-ref t 0)) (+ (* 10 (tuple-ref t 1)) (tuple-ref t 2)))))

(define (array-digits [x : i64] [t : (Array i64 3)])
  (:cold) : i64
  (+ x (+ (* 100 (array-ref t 0)) (+ (* 10 (array-ref t 1)) (array-ref t 2)))))

(define (scaled [t : (Tuple i64 i64 i64)] [x : i64])
  (:cold) : (Tuple i64 i64 i64)
  (tuple (* x (tuple-ref t 0)) (* x (tuple-ref t 1)) (* x (tuple-ref t 2))))

(define (with-float [t : (Tuple i64 i64 i64)] [f : f32])
  (:cold) : i64
  (+ (tuple-ref t 1) (cast (* f (cast 2.0 : f32)) : i64)))

(define (call-tuple [f : (-> (Tuple i64 i64 i64) i64 i64)] [x : i64])
  (:cold) : i64
  (+ 0 (f (tuple 1 2 3) x)))

(define (call-array [f : (-> i64 (Array i64 3) i64)] [x : i64])
  (:cold) : i64
  (+ 0 (f x (array 1 2 3))))

;; The hidden result pointer goes before the tuple.
(define (call-scaled
  [f : (-> (Tuple i64 i64 i64) i64 (Tuple i64 i64 i64))]
  [x : i64])
  (:cold) : i64
  (tuple-digits (f (tuple 1 2 3) x) 0))

(define (call-with-float [f : (-> (Tuple i64 i64 i64) f32 i64)] [x : i64])
  (:cold) : i64
  (+ 0 (f (tuple 1 x 3) (cast 10.5 : f32))))

;; The array and a struct passed by address, in one call.
(define (with-struct [t : (Array i64 5)] [b : Big] [x : i64])
  (:cold) : i64
  (+ (* 100 b.a) (+ (* 10 b.c) (+ x (array-ref t 1)))))

(define (call-with-struct [f : (-> (Array i64 5) Big i64 i64)] [b : Big])
  (:cold) : i64
  (f (array 1 2 3 4 5) b 1))

(define (main) : i64
  (cond
    [(!= (call-tuple tuple-digits 4) 127) 1]
    [(!= (call-array array-digits 4) 127) 2]
    [(!= (call-scaled scaled 2) 246) 3]
    [(!= (call-with-float with-float 2) 23) 4]
    [(!= (call-with-struct with-struct (Big 7 8 9)) 793) 5]
    [else 42]))