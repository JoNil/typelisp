(module c431_private_element)

;; Two element types with a private field, without and with cleanup (#12626).
(defstruct Gauge
  (value i64)
  (raw i64 (:opaque)))

(define (gauge [value : i64]) : Gauge
  (Gauge value (* 2 value)))

(define cleaned : i64
  0)

(define (note! [value : i64]) : unit
  (set! cleaned (+ cleaned value)))

(defstruct Owner
  (:cleanup drop-owner)
  (raw i64 (:opaque) (:cleanup note!)))

(define (own [raw : i64]) : Owner
  (Owner raw))

(define (raw [owner : (& Owner)]) : i64
  owner.raw)

(define (count) : i64
  cleaned)