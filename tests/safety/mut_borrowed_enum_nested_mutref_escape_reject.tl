;; Reborrowing through a nested `&mut` payload cannot escape with inner lifetime `a` outliving `b`.
(defenum E
  (:lifetimes a)
  (Wrap (&mut a i64)))

(define (bad [e : (&mut b (E a))]) : (&mut a i64)
  (match e
    [(Wrap r) (&mut (deref (deref r)))]))