;; Generated Deque Debug streams live elements in logical front-to-back order,
;; independent of circular head offset, wraparound, or growth history.
(import stdlib.debug)
(import stdlib.format)
(import stdlib.io)
(import stdlib.queue)

(defstruct Point
  (x i64)
  (y i64))

(define (clone-point [p : (& Point)]) : Point
  (Point p.x p.y))

(import (stdlib.debug.derive Point) as point-debug)
(import (queue.deque i64) as int-deque)
(import (queue.deque String) as text-deque)
(import (queue.deque Point) as point-deque)

(define (main) : unit
  (let
    [direct : int-deque.Deque (int-deque.with-capacity 8)]
    [wrapped : int-deque.Deque (int-deque.with-capacity 3)]
    [texts : text-deque.Deque (text-deque.with-capacity 2)]
    [points : point-deque.Deque (point-deque.new)]
    [empty : int-deque.Deque (int-deque.new)]
    (int-deque.push-back! direct 10)
    (int-deque.push-back! direct 15)
    (int-deque.push-back! direct 255)
    (int-deque.push-back! wrapped 1)
    (int-deque.push-back! wrapped 10)
    (match (int-deque.pop-front! wrapped)
      [_ unit])
    (int-deque.push-back! wrapped 15)
    (int-deque.push-back! wrapped 255)
    (text-deque.push-back! texts "b")
    (text-deque.push-front! texts "a")
    (point-deque.push-back! points (Point 1 2))
    (point-deque.push-back! points (Point 3 4))
    (io.println
      "{}"
      (format.format
        "{0:?}|{1:?}|{0:x?}|{0:X?}|{2:?}|{3:?}|{4:?}|{4:#?}\n{3:#?}"
        direct
        wrapped
        texts
        points
        empty))))