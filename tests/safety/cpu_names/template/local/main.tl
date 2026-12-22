(import mac)

(define (with-array-length) : i64
  (let
    [array-length : i64 9]
    (mac.len (make-array i64 20))))

(define (with-cpuid) : i64
  (let
    [cpuid : i64 9]
    (- (mac.leaf) (mac.leaf))))

(define (with-when) : i64
  (let
    [when : i64 9]
    (mac.guarded)))

(define (main) : i64
  (+ 2 (+ (with-cpuid) (+ (with-array-length) (with-when)))))