;; #10308: retained unsafe Debug Arguments authorize at construction site and
;; replay safely across String, writer, and nested format routes with byte-exact
;; parity to immediate formatting.
(import stdlib.byte_buf)
(import stdlib.debug)
(import stdlib.format)
(import stdlib.queue)
(import stdlib.string)
(import stdlib.vector)

(defstruct UnsafeScalar
  (value i64))

(define (clone-unsafe-scalar [v : (& UnsafeScalar)]) : UnsafeScalar
  (UnsafeScalar v.value))

(unsafe
  ;; lint-allow: function-name-case -- exact nominal suffix is the protocol key.
  (define (debug-UnsafeScalar
    [item : (& UnsafeScalar)]
    [sink : (&mut sink format.Formatter)]
    [context : format.DebugContext]) : format.FormatResult
    (format.debug-child! sink context item.value)
    (format.formatter-result sink)))

(defstruct PtrNode
  (ptr (Ptr i64))
  (mut-ptr (MutPtr i64)))

(define (clone-ptr-node [v : (& PtrNode)]) : PtrNode
  (PtrNode v.ptr v.mut-ptr))

(import (stdlib.debug.derive PtrNode) as ptr-node-debug)
(import (vector.vector (Ptr i64) core) as pvec)
(import (queue.deque PtrNode) as pdq)
(import (queue.deque UnsafeScalar) as udq)

(define (writer-matches? [expected : (& str)] [actual : String]) : bool
  (string.eq (& actual) expected))

(define (main) : i64
  (let
    [p : (Ptr i64)
      (unsafe
        (int->ptr 64 : (Ptr i64)))]
    [mp : (MutPtr i64)
      (unsafe
        (int->ptr 128 : (MutPtr i64)))]
    [scalar (UnsafeScalar 255)]
    [node (PtrNode p mp)]
    [empty-vec (pvec.new)]
    [full-vec (pvec.new)]
    [empty-dq (pdq.new)]
    [full-dq (pdq.new)]
    [empty-udq (udq.new)]
    [safe-val : i64 42]
    (pvec.push! full-vec p)
    (pdq.push-back! full-dq node)
    (let
      ;; Case 1: raw pointer leaf (positional, named, implicit capture, :p)
      [a-ptr
        (unsafe
          (format.args
            "{:?}|{:#?}|{:p}|{p:?}|{named:?}"
            p
            p
            p
            (format.named named mp)))]
      ;; Case 2: unsafe owner hook (status 2)
      [a-hook
        (unsafe
          (format.args "{:?}|{:x?}|{:X?}|{:#?}" scalar scalar scalar scalar))]
      ;; Case 3: unsafe derived root (`debug-root-requires-unsafe`)
      [a-derived
        (unsafe
          (format.args "{:?}|{:#?}" node node))]
      ;; Empty & non-empty unsafe collections
      [a-empty-vec
        (unsafe
          (format.args "{:?}" empty-vec))]
      [a-full-vec
        (unsafe
          (format.args "{:?}" full-vec))]
      [a-empty-dq
        (unsafe
          (format.args "{:?}" empty-dq))]
      [a-full-dq
        (unsafe
          (format.args "{:?}" full-dq))]
      [a-empty-udq
        (unsafe
          (format.args "{:?}" empty-udq))]
      ;; Safe retained package remains usable without unsafe
      [a-safe (format.args "safe={:?}" safe-val)]
      ;; Immediate baselines for byte-exact parity
      [imm-ptr
        (unsafe
          (format.format
            "{:?}|{:#?}|{:p}|{p:?}|{named:?}"
            p
            p
            p
            (format.named named mp)))]
      [imm-hook
        (unsafe
          (format.format "{:?}|{:x?}|{:X?}|{:#?}" scalar scalar scalar scalar))]
      [imm-derived
        (unsafe
          (format.format "{:?}|{:#?}" node node))]
      [imm-full-vec
        (unsafe
          (format.format "{:?}" full-vec))]
      [imm-full-dq
        (unsafe
          (format.format "{:?}" full-dq))]
      ;; Safe deferred replay into caller-owned ByteBuf writers
      [w-ptr (byte_buf.with-capacity 64)]
      [w-hook (byte_buf.with-capacity 64)]
      [w-derived (byte_buf.with-capacity 64)]
      [r-ptr (format.write! w-ptr "{}" a-ptr)]
      [r-hook (format.write! w-hook "{}" a-hook)]
      [r-derived (format.write! w-derived "{}" a-derived)]
      (if (and
        (string.eq (format.format a-ptr) (& imm-ptr))
        (string.eq (format.format "{}" a-ptr) (& imm-ptr))
        (string.eq (format.format "{:?}" a-ptr) (& imm-ptr))
        (string.eq (format.format a-hook) (& imm-hook))
        (string.eq (format.format a-derived) (& imm-derived))
        (string.eq (format.format a-empty-vec) "[]")
        (string.eq (format.format a-full-vec) (& imm-full-vec))
        (string.eq (format.format a-empty-dq) "[]")
        (string.eq (format.format a-full-dq) (& imm-full-dq))
        (string.eq (format.format a-empty-udq) "[]")
        (string.eq (format.format a-safe) "safe=42")
        (match r-ptr
          [(FormatOk) (writer-matches? (& imm-ptr) (byte_buf.to-string w-ptr))]
          [(FormatErr _) false])
        (match r-hook
          [(FormatOk)
            (writer-matches? (& imm-hook) (byte_buf.to-string w-hook))]
          [(FormatErr _) false])
        (match r-derived
          [(FormatOk)
            (writer-matches? (& imm-derived) (byte_buf.to-string w-derived))]
          [(FormatErr _) false]))
        42
        1))))