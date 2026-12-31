;; #12864: a `(in p (in y T))` view parameter is returned as the declared result in
;; every return form, and keeps both its arena and its loan at the caller.
(import stdlib.arena)

(defstruct BoxHolder
  (b (Box i64)))

(define (view [y : (& y BoxHolder)]) : (in y (Box i64))
  y.b)

(define (lend [o : (& (arena.Arena p))] [y : (& y BoxHolder)]) : (in
    p
    (in y (Box i64)))
  (in-arena o (view y)))

(define (id-y
  [_o : (& (arena.Arena p))]
  [_y : (& y BoxHolder)]
  [v : (in p (in y (Box i64)))]) : (in p (in y (Box i64)))
  v)

(define (id-return
  [_o : (& (arena.Arena p))]
  [_y : (& y BoxHolder)]
  [v : (in p (in y (Box i64)))]) : (in p (in y (Box i64)))
  (return v))

(define (id-early
  [_o : (& (arena.Arena p))]
  [_y : (& y BoxHolder)]
  [v : (in p (in y (Box i64)))]) : (in p (in y (Box i64)))
  (begin
    (when (> (deref v) 100) (return v))
    v))

(define (id-if
  [_o : (& (arena.Arena p))]
  [_y : (& y BoxHolder)]
  [c : bool]
  [v1 : (in p (in y (Box i64)))]
  [v2 : (in p (in y (Box i64)))]) : (in p (in y (Box i64)))
  (if c
    v1
    v2))

(define (id-match
  [_o : (& (arena.Arena p))]
  [_y : (& y BoxHolder)]
  [c : i64]
  [v1 : (in p (in y (Box i64)))]
  [v2 : (in p (in y (Box i64)))]) : (in p (in y (Box i64)))
  (match c
    [0 v1]
    [_ v2]))

(define (id-cond
  [_o : (& (arena.Arena p))]
  [_y : (& y BoxHolder)]
  [c : i64]
  [v1 : (in p (in y (Box i64)))]
  [v2 : (in p (in y (Box i64)))]) : (in p (in y (Box i64)))
  (cond [(= c 0) v1] [else v2]))

(define (id-let
  [_o : (& (arena.Arena p))]
  [_y : (& y BoxHolder)]
  [v : (in p (in y (Box i64)))]) : (in p (in y (Box i64)))
  (let
    [w v]
    w))

(define (id-three
  [_o : (& (arena.Arena p))]
  [_q : (& (arena.Arena q))]
  [_y : (& y BoxHolder)]
  [v : (in p (in q (in y (Box i64))))]) : (in p (in q (in y (Box i64))))
  v)

(define (lend-three
  [o : (& (arena.Arena p))]
  [q : (& (arena.Arena q))]
  [y : (& y BoxHolder)]) : (in p (in q (in y (Box i64))))
  (in-arena o (lend q y)))

(define (use-cb
  [f
    : (->
      (& (arena.Arena p))
      (& y BoxHolder)
      (in p (in y (Box i64)))
      (in p (in y (Box i64))))]
  [o : (& (arena.Arena a))]
  [h : (& b BoxHolder)]) : i64
  (deref (f o h (lend o h))))

(define (main) : i64
  (let
    [o (arena.make)]
    [q (arena.make)]
    [h (BoxHolder (box (cast 42 : i64)))]
    [g (BoxHolder (box (cast 1 : i64)))]
    [ph (arena.phase o)]
    [sum : i64
      (+
        (deref (id-y (& o) (& h) (lend (& o) (& h))))
        (+
          (deref (id-return (& o) (& h) (lend (& o) (& h))))
          (+
            (deref (id-early (& o) (& h) (lend (& o) (& h))))
            (+
              (deref
                (id-if (& o) (& h) true (lend (& o) (& h)) (lend (& o) (& h))))
              (+
                (deref
                  (id-match (& o) (& h) 1 (lend (& o) (& h)) (lend (& o) (& h))))
                (+
                  (deref
                    (id-cond
                      (& o)
                      (& h)
                      0
                      (lend (& o) (& h))
                      (lend (& o) (& h))))
                  (+
                    (deref (id-let (& o) (& h) (lend (& o) (& h))))
                    (+
                      (deref
                        (id-three
                          (& o)
                          (& q)
                          (& h)
                          (lend-three (& o) (& q) (& h))))
                      (use-cb id-y (& o) (& h))))))))))]
    (arena.rewind-safe! ph)
    (set! h.b (box (cast 2 : i64)))
    (if (and (= sum 378) (= (+ (deref h.b) (deref g.b)) 3))
      42
      1)))