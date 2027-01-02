;; Accepted mutable borrowed enum match patterns and in-place mutations.
(import stdlib.io)
(import stdlib.string)

(defstruct NonCopyBox
  (value i64)
  (label String))

(defstruct Token
  (:cleanup close-token!)
  (id i64))

(defenum RegEnum
  (Empty)
  (Boxed (Box i64)))

(defenum TokenEnum
  (:cleanup close-token-enum!)
  (Empty)
  (WithToken Token (:owned)))

(defenum MultiEnum
  (:lifetimes a)
  (Empty)
  (One NonCopyBox)
  (Two NonCopyBox NonCopyBox)
  (Text String)
  (Mixed i64 NonCopyBox)
  (WithRef (& a i64) NonCopyBox)
  (NestedMut (&mut a i64)))

(define (mutate-pair! [x : (&mut NonCopyBox)] [y : (&mut NonCopyBox)]) : unit
  (set! x.value (+ x.value 10))
  (set! y.value (+ y.value 20)))

(define (project-mut [e : (&mut m (MultiEnum a))]) : (&mut m NonCopyBox)
  (match e
    [(One b) b]
    [(Two a-box _) a-box]
    [(Mixed _ b) b]
    [(WithRef _ b) b]
    [_ (io.panic "expected box variant")]))

(define (bump-reg! [r : (&mut RegEnum)]) : unit
  (match r
    [(RegEnum.Boxed b) (set! (deref (deref b)) (+ (deref (deref b)) 5))]
    [RegEnum.Empty unit]))

(define (bump-nested! [x : (&mut a i64)]) : unit
  (let
    [e : (MultiEnum a) (MultiEnum.NestedMut x)]
    (match (&mut e)
      [(NestedMut r) (set! (deref (deref r)) (+ (deref (deref r)) 3))]
      [_ unit])))

(define (check-all!) : i64
  (let
    [n : i64 7]
    [m : i64 11]
    [reg : RegEnum (RegEnum.Boxed (box 37))]
    [e1 : (MultiEnum n)
      (MultiEnum.Two
        (NonCopyBox 1 (string.copy "a"))
        (NonCopyBox 2 (string.copy "b")))]
    [e2 : (MultiEnum n) (MultiEnum.Mixed 10 (NonCopyBox 3 (string.copy "c")))]
    [e3 : (MultiEnum n)
      (MultiEnum.WithRef (& n) (NonCopyBox 4 (string.copy "d")))]
    [e5 : (MultiEnum n) (MultiEnum.Text (string.copy "hi"))]
    [e6 : (MultiEnum n) (MultiEnum.One (NonCopyBox 5 (string.copy "e")))]
    [tok-enum : TokenEnum (TokenEnum.WithToken (Token 9))]
    [snap : i64 0]
    (bump-reg! (&mut reg))
    (bump-nested! (&mut m))
    ;; Disjoint sibling `&mut` payloads mutated simultaneously.
    (match (&mut e1)
      [(Two a b) (mutate-pair! a b)]
      [_ unit])
    ;; Mixed Copy + `&mut` with guarded condition reading payload before mutating.
    (match (&mut e2)
      [(Mixed c b)
        (when (> b.value 0) (set! b.value (+ b.value c)))
        (set! snap c)]
      [_ unit])
    ;; Copy-with-ref payload `(& a i64)` + `&mut` payload.
    (match (&mut e3)
      [(WithRef r b) (set! b.value (+ b.value (deref r)))]
      [_ unit])
    ;; String payload replaced in place via `&mut String`.
    (match (&mut e5)
      [(Text s) (set! (deref s) (string.copy "world"))]
      [_ unit])
    ;; Or-pattern binding same payload type across variants.
    (match (&mut e6)
      [(or (One b) (Mixed _ b)) (set! b.value (+ b.value 1))]
      [_ unit])
    ;; Returning `&mut` bounded by scrutinee lifetime.
    (let
      [p (project-mut (&mut e6))]
      (set! p.value (+ p.value 2)))
    ;; Cleanup-owning payload mutated in place without moving out.
    (match (&mut tok-enum)
      [(WithToken t) (set! t.id (+ t.id 1))]
      [_ unit])
    (match tok-enum
      [(WithToken t) (close-token! t)]
      [_ unit])
    (+ snap m)))