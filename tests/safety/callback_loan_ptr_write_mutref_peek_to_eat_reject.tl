(defstruct Token
  (:cleanup close-token)
  (id i64 (:cleanup drop-token)))

(define (drop-token [_t : i64]) : unit
  unit)

(defstruct Holder
  (:cleanup close-holder)
  (tok Token (:owned)))

(define (write-mut-peek
  [p : (MutPtr (&mut r (-> (& k Holder) Token i64)))]
  [m : (&mut r (-> (& k Holder) (in k Token) i64))]) : unit
  (unsafe
    (ptr-write! p m)))

(define (main) : i64
  0)