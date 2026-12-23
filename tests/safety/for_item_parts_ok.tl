;; A `for` item or `with` owner is cleaned up once: each part it lost is put back
;; before the exit, or a call takes the whole item (#12698). Each check adds what
;; one form closes.
(define closed : i64
  0)

(define (close-fd [fd : i64]) : unit
  (set! closed (+ closed fd)))

(defstruct Handle
  (:cleanup close-handle)
  (fd i64 (:cleanup close-fd)))

(defstruct Pair
  (:cleanup close-pair)
  (a Handle (:owned))
  (b Handle (:owned)))

(defenum Step
  (:cleanup close-step)
  (Done)
  (Item Pair (:owned)))

(defstruct Items
  (left i64))

(define (into-iterator [items : Items]) : Items
  items)

(define (into-next [items : (&mut i Items)]) : Step
  (if (> items.left 0)
    (begin
      (set! items.left (- items.left 1))
      (Step.Item (Pair (Handle 1) (Handle 10))))
    (Step.Done)))

(define (count-of [pair : (& Pair)]) : i64
  pair.a.fd)

(define (run [form : i64]) : i64
  (begin
    (set! closed 0)
    (for [item (Items 2)]
      (cond
        [(= form 0)
          (begin
            (close-handle item.a)
            (set! item.a (Handle 100)))]
        [(= form 1) (close-handle (replace! item.b (Handle 100)))]
        [(= form 2)
          (when (= closed 0) (close-handle item.a) (set! item.a (Handle 100)))]
        [(= form 3)
          (begin
            (close-handle item.a)
            (set! item.a (Handle 100))
            (when (> closed 0) (continue))
            (set! closed 5000))]
        [(= form 4)
          (begin
            (close-handle item.a)
            (set! item.a (Handle 100))
            (break))]
        [(= form 5) (when (= closed 0) (close-pair item))]
        [(= form 6) (close-pair (ann item : Pair))]
        [(= form 7)
          (begin
            (close-pair item)
            (set! item (Pair (Handle 100) (Handle 1000))))]
        [(= form 8)
          (begin
            (close-pair item)
            (set! item (Pair (Handle 100) (Handle 1000)))
            (close-pair item))]
        [(= form 9)
          (match (& item)
            [(Pair a _) (when (= a.fd 1) (continue))])]
        [(= form 10)
          (for [inner (Items 1)]
            (begin
              (close-handle item.a)
              (set! item.a (Handle 100))
              (close-pair inner)))]
        [(= form 11)
          (begin
            (close-handle item.a)
            (set! item.a (Handle 100))
            (close-pair item))]
        [else (when (= (count-of (& item)) 1) (return closed))]))
    closed))

(define (with-back) : i64
  (begin
    (set! closed 0)
    (while (= closed 0)
      (with
        ([owner (Pair (Handle 1) (Handle 10)) close-pair])
        (begin
          (close-handle owner.a)
          (set! owner.a (Handle 100))
          (when (> closed 0) (break)))))
    closed))

(define (main) : i64
  (cond
    [(!= (run 0) 222) 100]
    [(!= (run 1) 222) 101]
    [(!= (run 2) 122) 102]
    [(!= (run 3) 222) 103]
    [(!= (run 4) 111) 104]
    [(!= (run 5) 22) 105]
    [(!= (run 6) 22) 106]
    [(!= (run 7) 2222) 107]
    [(!= (run 8) 2222) 108]
    [(!= (run 9) 22) 109]
    [(!= (run 10) 244) 110]
    [(!= (run 11) 222) 111]
    [(!=
        (begin
          (run 12)
          closed)
        11)
      112]
    [(!= (with-back) 111) 113]
    [else 42]))