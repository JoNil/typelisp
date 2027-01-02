;; #6898: generated Deque logical-order Debug across circular histories,
;; move-only String fields without cloning, nested structural derive,
;; depth elision, writer errors, and static unsafe propagation.
(import stdlib.byte_buf)
(import stdlib.debug)
(import stdlib.format)
(import stdlib.queue)
(import stdlib.string)
(import stdlib.vector)

(define label-clones : i64
  0)
(define hook-calls : i64
  0)
(define write-calls : i64
  0)

(defstruct Label
  (text String))

(define (clone-label [value : (& Label)]) : Label
  (+= label-clones 1)
  (Label (string.copy (& value.text))))

(defstruct Counted
  (value i64))

(define (clone-counted [value : (& Counted)]) : Counted
  (Counted value.value))

;; lint-allow: function-name-case -- exact nominal suffix is the protocol key.
(define (debug-Counted
  [item : (& Counted)]
  [sink : (&mut sink format.Formatter)]
  [context : format.DebugContext]) : format.FormatResult
  (+= hook-calls 1)
  (format.debug-child! sink context item.value)
  (format.formatter-result sink))

(defstruct PtrWrap
  (p (Ptr i64)))

(define (clone-ptr-wrap [value : (& PtrWrap)]) : PtrWrap
  (PtrWrap value.p))

(import (stdlib.debug.derive PtrWrap) as ptr-wrap-debug)

(defstruct UnsafeHook
  (value i64))

(define (clone-unsafe-hook [value : (& UnsafeHook)]) : UnsafeHook
  (UnsafeHook value.value))

(unsafe
  ;; lint-allow: function-name-case -- exact nominal suffix is the protocol key.
  (define (debug-UnsafeHook
    [item : (& UnsafeHook)]
    [sink : (&mut sink format.Formatter)]
    [context : format.DebugContext]) : format.FormatResult
    (format.debug-child! sink context item.value)
    (format.formatter-result sink)))

;; `Item` is NOT separately derived: `Envelope` tests nested structural derive
;; discovering `Item` through `item-dq.Deque` in `stdlib/debug.tl`.
(defstruct Item
  (tag i64)
  (name String))

(define (clone-item [value : (& Item)]) : Item
  (Item value.tag (string.copy (& value.name))))

(import (queue.deque i64) as idq)
(import (queue.deque String) as sdq)
(import (queue.deque Label) as ldq)
(import (queue.deque Counted) as cdq)
(import (queue.deque PtrWrap) as pdq)
(import (queue.deque UnsafeHook) as udq)
(import (queue.deque Item) as item-dq)
(import (vector.vector i64) as ivec)
(import (queue.deque ivec.Vec) as dq-of-vec)
(import (stdlib.debug.derive Label) as label-debug)

(defstruct Envelope
  (title String)
  (items item-dq.Deque))

(import (stdlib.debug.derive Envelope) as envelope-debug)

(define (fail-after-two [_context : i64] [_data : String]) : i64
  (+= write-calls 1)
  (if (= write-calls 2)
    77
    0))

(define (render-idq-modes [q : (& q idq.Deque)]) : String
  (format.format "{:?}|{:x?}|{:X?}|{:#?}" q q q q))

(define (history-independence-ok?) : bool
  (let
    ;; head = 0, exact capacity
    [h0 (idq.with-capacity 4)]
    ;; head != 0, no wrap
    [hnonzero (idq.with-capacity 6)]
    ;; wrapped around physical buffer end
    [wrapped (idq.with-capacity 3)]
    ;; built from front + back pushes/pops
    [front-back (idq.with-capacity 4)]
    ;; drained then reused
    [reused (idq.with-capacity 3)]
    ;; grown before wrap
    [grown-before (idq.with-capacity 2)]
    ;; grown after wrap
    [grown-after (idq.with-capacity 3)]
    ;; empty
    [empty (idq.new)]
    ;; singleton
    [single (idq.with-capacity 2)]
    (idq.push-back! h0 10)
    (idq.push-back! h0 15)
    (idq.push-back! h0 255)
    (idq.push-back! hnonzero 99)
    (idq.push-back! hnonzero 10)
    (match (idq.pop-front! hnonzero)
      [_ unit])
    (idq.push-back! hnonzero 15)
    (idq.push-back! hnonzero 255)
    (idq.push-back! wrapped 1)
    (idq.push-back! wrapped 2)
    (match (idq.pop-front! wrapped)
      [_ unit])
    (match (idq.pop-front! wrapped)
      [_ unit])
    (idq.push-back! wrapped 10)
    (idq.push-back! wrapped 15)
    (idq.push-back! wrapped 255)
    (idq.push-back! front-back 15)
    (idq.push-front! front-back 10)
    (idq.push-back! front-back 255)
    (idq.push-back! front-back 999)
    (match (idq.pop-back! front-back)
      [_ unit])
    (idq.push-back! reused 77)
    (idq.push-back! reused 88)
    (match (idq.pop-front! reused)
      [_ unit])
    (match (idq.pop-back! reused)
      [_ unit])
    (idq.push-back! reused 10)
    (idq.push-back! reused 15)
    (idq.push-back! reused 255)
    (idq.push-back! grown-before 10)
    (idq.push-back! grown-before 15)
    (idq.push-back! grown-before 255)
    (idq.push-back! grown-after 1)
    (idq.push-back! grown-after 2)
    (idq.push-back! grown-after 10)
    (match (idq.pop-front! grown-after)
      [_ unit])
    (match (idq.pop-front! grown-after)
      [_ unit])
    (idq.push-back! grown-after 15)
    (idq.push-back! grown-after 255)
    (idq.push-back! grown-after 300)
    (match (idq.pop-back! grown-after)
      [_ unit])
    (idq.push-front! single 42)
    (let
      [expected
        "[10, 15, 255]|[a, f, ff]|[A, F, FF]|[\n    10,\n    15,\n    255,\n]"]
      [buf (byte_buf.with-capacity 64)]
      [wres
        (format.write!
          buf
          "{:?}|{:x?}|{:X?}|{:#?}"
          wrapped
          wrapped
          wrapped
          wrapped)]
      [writer-ok
        (match wres
          [(FormatOk) (string.eq (byte_buf.to-string buf) (& expected))]
          [(FormatErr _) false])]
      (and
        (string.eq (render-idq-modes (& h0)) (& expected))
        (string.eq (render-idq-modes (& hnonzero)) (& expected))
        (string.eq (render-idq-modes (& wrapped)) (& expected))
        (string.eq (render-idq-modes (& front-back)) (& expected))
        (string.eq (render-idq-modes (& reused)) (& expected))
        (string.eq (render-idq-modes (& grown-before)) (& expected))
        (string.eq (render-idq-modes (& grown-after)) (& expected))
        (string.eq (format.format "{:?}|{:#?}" empty empty) "[]|[]")
        (string.eq (format.format "{:?}" single) "[42]")
        writer-ok))))

(define (move-only-nested-and-unsafe-ok?) : bool
  (let
    [sq (sdq.with-capacity 2)]
    [lq (ldq.with-capacity 2)]
    [iq (item-dq.with-capacity 2)]
    [dqv (dq-of-vec.new)]
    [empty-pq (pdq.new)]
    [pq (pdq.new)]
    [empty-uq (udq.new)]
    [uq (udq.new)]
    [p : (Ptr i64)
      (unsafe
        (int->ptr 48 : (Ptr i64)))]
    (sdq.push-back! sq "two")
    (sdq.push-front! sq "one")
    (ldq.push-back! lq (Label "second"))
    (ldq.push-front! lq (Label "first"))
    (item-dq.push-back! iq (Item 2 "b"))
    (item-dq.push-front! iq (Item 1 "a"))
    (let
      [v (ivec.new)]
      (ivec.push! v 4)
      (ivec.push! v 5)
      (dq-of-vec.push-back! dqv v))
    (pdq.push-back! pq (PtrWrap p))
    (udq.push-back! uq (UnsafeHook 15))
    (set! label-clones 0)
    (let
      [env (Envelope "box" iq)]
      [lq-rendered (format.format "{:?}" lq)]
      [lq-again (format.format "{:#?}" lq)]
      [clones-during-debug label-clones]
      (and
        (string.eq (format.format "{:?}" sq) "[\"one\", \"two\"]")
        (string.eq
          (& lq-rendered)
          "[Label { text: \"first\" }, Label { text: \"second\" }]")
        (string.eq
          (& lq-again)
          "[\n    Label {\n        text: \"first\",\n    },\n    Label {\n        text: \"second\",\n    },\n]")
        (= clones-during-debug 0)
        (= (ldq.len (& lq)) 2)
        (string.eq
          (format.format "{:?}" env)
          "Envelope { title: \"box\", items: [Item { tag: 1, name: \"a\" }, Item { tag: 2, name: \"b\" }] }")
        (string.eq (format.format "{:?}" dqv) "[[4, 5]]")
        (string.eq
          (unsafe
            (format.format "{:?}" empty-pq))
          "[]")
        (string.eq
          (unsafe
            (format.format "{:?}" pq))
          "[PtrWrap { p: 0x30 }]")
        (string.eq
          (unsafe
            (format.format "{:?}" empty-uq))
          "[]")
        (string.eq
          (unsafe
            (format.format "{:X?}" uq))
          "[F]")))))

(define (depth-and-writer-error-ok?) : bool
  (let
    [cq (cdq.with-capacity 2)]
    (cdq.push-back! cq (Counted 1))
    (cdq.push-back! cq (Counted 2))
    (cdq.push-back! cq (Counted 3))
    (set! hook-calls 0)
    (let
      [options
        (format.DebugOptions
          (format.FormatOptions ' ' 0 0 false false 0 false 0)
          format.DebugDecimal)]
      [zero-ctx (format.DebugContext options 0 0 false)]
      [elided
        (format.format-materialize-at!
          format.format-debug-at!
          cdq.Deque
          cq
          zero-ctx
          0)]
      [hooks-after-elide hook-calls]
      (set! write-calls 0)
      (let
        [err-res
          (format.format-write-callback-dispatch
            "{:?}"
            (operands cq)
            0
            fail-after-two
            0)]
        (and
          (string.eq (& elided) "[..., ..., ...]")
          (= hooks-after-elide 0)
          (match err-res
            [(FormatErr status) (= status 77)]
            [_ false])
          (= hook-calls 1)
          (= write-calls 2))))))

(define (main) : i64
  (if (and
    (history-independence-ok?)
    (move-only-nested-and-unsafe-ok?)
    (depth-and-writer-error-ok?))
    42
    1))