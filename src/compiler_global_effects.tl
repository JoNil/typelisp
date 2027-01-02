;; Global-write reachability over the checked program's call graph.
(import stdlib.vector)
(import stdlib.hashmap)
(import stdlib.iterator)
(import (hashmap.hashmap i64 i64) as ids)

;; Graph storage uses only construction, indexed reads and append.
(import (vector.vector i64 core) as words)

(defstruct Edge
  (node i64)
  (next i64))

(defstruct Graph
  ;; Reverse call edges let one query propagate a global's writers to every
  ;; caller. Cached witness successors always decrease the propagation depth,
  ;; including inside recursive SCCs; absence is published only at fixpoint.
  (callers (__tl_dyn-array i64))
  ;; Every nonempty reverse adjacency occurs once in this sparse index.
  (callee-nodes words.Vec)
  (links words.Vec)
  (writers ids.Map)
  (summaries ids.Map)
  ;; The first `summary-count` arrays are current. A forgotten one is reused
  ;; once the nodes its walk set (`summary-nodes`) are zeroed again.
  (summary-arrays (__tl_dyn-array (__tl_dyn-array i64)))
  (summary-nodes (__tl_dyn-array words.Vec))
  (summary-count i64)
  (indirect i64))

(define (new [node-count : i64]) : Graph
  (new-with-extra node-count 0))

;; A graph whose nodes past the indirect node `node-count` are `extra` more
;; union nodes of the caller's own.
(define (new-with-extra [node-count : i64] [extra : i64]) : Graph
  (Graph
    (__tl_make-array i64 (+ node-count (+ 1 extra)))
    (words.new)
    (words.with-capacity 8)
    (ids.with-capacity 0)
    (ids.with-capacity 0)
    (__tl_make-array (__tl_dyn-array i64) 0)
    (__tl_make-array words.Vec 0)
    0
    node-count))

;; An arena-store graph may discover another synthetic node during collection.
(define (reserve-node! [graph : (&mut graph Graph)] [node : i64]) : unit
  (let
    [old-size : i64 (array-length graph.callers)]
    (when
      (>= node old-size)
      (let
        [size : i64
          (if (>= node (* 2 old-size))
            (+ node 1)
            (* 2 old-size))]
        [grown : (__tl_dyn-array i64) (__tl_make-array i64 size)]
        (for [index (iterator.range 0 old-size)]
          (set! (array-ref grown index) (array-ref graph.callers index)))
        (set! graph.callers grown)))))

;; Retained edges never point into the source collector's scratch arena.
(define (append! [out : (&mut out Graph)] [source : (& source Graph)]) : unit
  (append-except! out source -1))

;; `append!` without the call edges into node `skip`.
(define (append-except!
  [out : (&mut out Graph)]
  [source : (& source Graph)]
  [skip : i64]) : unit
  (when (= (words.len (& source.links)) 0) (return unit))
  (for [index (iterator.range 0 (words.len (& source.callee-nodes)))]
    (let
      [callee : i64 (words.get (& source.callee-nodes) index 0)]
      [head : i64
        (if (= callee skip)
          0
          (array-ref source.callers callee))]
      (while (!= head 0)
        (let
          [edge : Edge (link-at (& source.links) (- head 1))]
          (add-call! out edge.node callee)
          (set! head edge.next)))))
  (for [index (iterator.range 0 (ids.iter-end (& source.writers)))]
    (match (ids.entry-at (& source.writers) index)
      [(EntrySome global head)
        (while (!= head 0)
          (let
            [edge : Edge (link-at (& source.links) (- head 1))]
            (add-write! out edge.node global)
            (set! head edge.next)))]
      [_ unit])))

;; Link handles are one-based logical indices; storage holds two full-width
;; words per link. Bounds are checked before doubling an arbitrary index.
(define (link-at [links : (& links words.Vec)] [index : i64]) : Edge
  (if (or (< index 0) (>= index (/ (words.len links) 2)))
    (Edge 0 0)
    (let
      [word : i64 (* index 2)]
      (Edge (words.get links word 0) (words.get links (+ word 1) 0)))))

(define (link! [graph : (&mut graph Graph)] [node : i64] [next : i64]) : i64
  (words.push-ref! (&mut graph.links) node)
  (words.push-ref! (&mut graph.links) next)
  (/ (words.len (& graph.links)) 2))

;; A new edge may change every summary.
(define (forget-summaries! [graph : (&mut graph Graph)]) : unit
  (unless
    (ids.is-empty? (& graph.summaries))
    (ids.clear-ref! (&mut graph.summaries))
    (set! graph.summary-count 0)))

(define (add-call! [graph : (&mut graph Graph)] [caller : i64] [callee : i64]) : unit
  (forget-summaries! graph)
  (let
    [head : i64 (array-ref graph.callers callee)]
    (when (= head 0) (words.push-ref! (&mut graph.callee-nodes) callee))
    (let
      [next : i64 (link! graph caller head)]
      (set! (array-ref graph.callers callee) next))))

(define (add-write!
  [graph : (&mut graph Graph)]
  [function : i64]
  [global : i64]) : unit
  (forget-summaries! graph)
  (let
    [head : i64 (ids.get-value-or (& graph.writers) global 0)]
    [next : i64 (link! graph function head)]
    (ids.insert-ref! (&mut graph.writers) global next)))

(define (summary-index! [graph : (&mut graph Graph)] [global : i64]) : i64
  (let
    [cached : i64 (ids.get-value-or (& graph.summaries) global 0)]
    (if (!= cached 0)
      (- cached 1)
      (let
        [slot : i64 graph.summary-count]
        [spare? : bool
          (and
            (< slot (array-length graph.summary-arrays))
            (=
              (array-length (array-ref graph.summary-arrays slot))
              (array-length graph.callers)))]
        [result : (__tl_dyn-array i64)
          (if spare?
            (replace!
              (array-ref graph.summary-arrays slot)
              (__tl_make-array i64 0))
            (__tl_make-array i64 (array-length graph.callers)))]
        (when
          spare?
          (let
            [stale : (& graph words.Vec)
              (& (array-ref graph.summary-nodes slot))]
            (for [at (iterator.range 0 (words.len stale))]
              (set! (array-ref result (words.get stale at 0)) 0))))
        (let
          [nodes : words.Vec (reach! graph global (&mut result))]
          (if (< slot (array-length graph.summary-arrays))
            (begin
              (set! (array-ref graph.summary-arrays slot) result)
              (set! (array-ref graph.summary-nodes slot) nodes))
            (begin
              (__tl_array-push! graph.summary-arrays result)
              (__tl_array-push! graph.summary-nodes nodes)))
          (set! graph.summary-count (+ slot 1))
          (ids.insert-ref! (&mut graph.summaries) global (+ slot 1))
          slot)))))

;; Set in `result` the witness successor of every node reaching `global` (-1
;; at a direct writer) and return those nodes. A node already set is taken as
;; reached and not followed. A caller reusing `result` zeroes the returned
;; nodes again, so a walk costs what it reaches, not the graph's size.
(define (reach!
  [graph : (& graph Graph)]
  [global : i64]
  [result : (&mut result (__tl_dyn-array i64))]) : words.Vec
  (let
    [queue : words.Vec (words.new)]
    [cursor : i64 (ids.get-value-or (& graph.writers) global 0)]
    (while (!= cursor 0)
      (let
        [edge : Edge (link-at (& graph.links) (- cursor 1))]
        [node : i64 edge.node]
        (when
          (= (array-ref (deref result) node) 0)
          ;; -1 ends the witness at a direct writer.
          (set! (array-ref (deref result) node) -1)
          (words.push-ref! (&mut queue) node))
        (set! cursor edge.next)))
    (let
      [index : i64 0]
      (while (< index (words.len (& queue)))
        (let
          [callee : i64 (words.get (& queue) index 0)]
          [head : i64 (array-ref graph.callers callee)]
          (while (!= head 0)
            (let
              [edge : Edge (link-at (& graph.links) (- head 1))]
              [caller : i64 edge.node]
              (when
                (= (array-ref (deref result) caller) 0)
                (set! (array-ref (deref result) caller) (+ callee 1))
                (words.push-ref! (&mut queue) caller))
              (set! head edge.next)))
          (+= index 1))))
    queue))

;; The first `count` nodes, each after those that call it unless they are in a
;; cycle.
(define (callers-first [graph : (& graph Graph)] [count : i64]) : words.Vec
  (let
    [order : words.Vec (words.new)]
    [path : words.Vec (words.new)]
    ;; One past the link to follow next from each node; 0 before its walk.
    [next : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    (for [root (iterator.range 0 count)]
      (let
        [node : i64 root]
        (while (or (>= node 0) (> path.len 0))
          (when
            (and (>= node 0) (= (array-ref next node) 0))
            (set! (array-ref next node) (+ (array-ref graph.callers node) 1))
            (words.push-ref! (&mut path) node))
          (set! node -1)
          (let
            [top : i64 (words.get (& path) (- path.len 1) -1)]
            (when
              (>= top 0)
              (let
                [link : i64 (- (array-ref next top) 1)]
                [edge : Edge (link-at (& graph.links) (- link 1))]
                (cond
                  [(= link 0)
                    (words.push-ref! (&mut order) top)
                    (-= path.len 1)]
                  [else
                    (set! (array-ref next top) (+ edge.next 1))
                    (when (< edge.node count) (set! node edge.node))])))))))
    order))

;; A copy the caller may keep: `summary-index!` reuses a forgotten array.
(define (summary! [graph : (&mut graph Graph)] [global : i64]) : (__tl_dyn-array
    i64)
  (let
    [slot : i64 (summary-index! graph global)]
    [out : (__tl_dyn-array i64)
      (__tl_make-array i64 (array-length graph.callers))]
    [nodes : (& graph words.Vec) (& (array-ref graph.summary-nodes slot))]
    (for [at (iterator.range 0 (words.len nodes))]
      (let
        [node : i64 (words.get nodes at 0)]
        (set!
          (array-ref out node)
          (array-ref (array-ref graph.summary-arrays slot) node))))
    out))

(define (witness! [graph : (&mut graph Graph)] [callee : i64] [global : i64]) : words.Vec
  ;; No call path can write a global without a direct writer. Recheck this
  ;; sparse index on every query so adding a writer still invalidates absence.
  (when
    (= (ids.get-value-or (& graph.writers) global 0) 0)
    (return (words.new)))
  (let
    [slot : i64 (summary-index! graph global)]
    [path : words.Vec (words.new)]
    [node : i64 callee]
    (while (and
      (>= node 0)
      (!= (array-ref (array-ref graph.summary-arrays slot) node) 0))
      (words.push-ref! (&mut path) node)
      (set! node (- (array-ref (array-ref graph.summary-arrays slot) node) 1)))
    path))

;; Whether `node` itself writes `key`, not only through a call.
(define (direct-writer? [graph : (& graph Graph)] [node : i64] [key : i64]) : bool
  (let
    [cursor : i64 (ids.get-value-or (& graph.writers) key 0)]
    [found : bool false]
    (while (and (not found) (!= cursor 0))
      (let
        [edge : Edge (link-at (& graph.links) (- cursor 1))]
        (when (= edge.node node) (set! found true))
        (set! cursor edge.next)))
    found))

;; Whether any function writes `key`.
(define (written? [graph : (& graph Graph)] [key : i64]) : bool
  (!= (ids.get-value-or (& graph.writers) key 0) 0))

;; Every key that has at least one direct writer in `graph`.
(define (written-keys [graph : (& graph Graph)]) : words.Vec
  (let
    [out : words.Vec (words.new)]
    (for [index (iterator.range 0 (ids.iter-end (& graph.writers)))]
      (match (ids.entry-at (& graph.writers) index)
        [(EntrySome key head)
          (when (!= head 0) (words.push-ref! (&mut out) key))]
        [_ unit]))
    out))

;; Register a signature-bucket union node between `indirect` and `wild`.
(define (reserve-bucket! [graph : (&mut graph Graph)] [node : i64] [wild : i64]) : unit
  (reserve-node! graph node)
  (add-call! graph graph.indirect node)
  (add-call! graph node wild))

;; Deterministic index into `keys` of the first reachable entry from `start`
;; (smallest `globals[i]`, breaking ties by smallest `kinds[i]`), or -1.
(define (first-reachable-index!
  [graph : (&mut graph Graph)]
  [start : i64]
  [keys : (& keys words.Vec)]
  [globals : (& globals words.Vec)]
  [kinds : (& kinds words.Vec)]) : i64
  (let
    [best : i64 -1]
    [best-global : i64 -1]
    [best-kind : i64 0]
    (for [i (iterator.range 0 (words.len keys))]
      (let
        [g : i64 (words.get globals i 0)]
        [k : i64 (words.get kinds i 0)]
        (when
          (or
            (< best 0)
            (< g best-global)
            (and (= g best-global) (< k best-kind)))
          (when
            (> (words.len (& (witness! graph start (words.get keys i 0)))) 0)
            (set! best i)
            (set! best-global g)
            (set! best-kind k)))))
    best))

;; Whether any root in `[start-base, start-base + start-count)` reaches `node`
;; via a fresh synthetic `marker-key`.
(define (any-reaches-marker!
  [graph : (&mut graph Graph)]
  [start-base : i64]
  [start-count : i64]
  [node : i64]
  [marker-key : i64]) : bool
  (add-write! graph node marker-key)
  (for [i (iterator.range 0 start-count)]
    (when
      (> (words.len (& (witness! graph (+ start-base i) marker-key))) 0)
      (return true)))
  false)

(define (node-count [graph : (& graph Graph)]) : i64
  (array-length graph.callers))

;; Mark every node in `graph` that can reach a direct writer of `key` with
;; `epoch`, reusing `reached` and `queue` across calls. Nodes already stamped
;; with `epoch` are skipped so sweeping a sequence of keys visits each node and
;; reverse edge at most once per epoch.
(define (mark-reaching!
  [graph : (& graph Graph)]
  [key : i64]
  [epoch : i64]
  [reached : (&mut reached (__tl_dyn-array i64))]
  [queue : (&mut queue words.Vec)]) : unit
  (let
    [cursor : i64 (ids.get-value-or (& graph.writers) key 0)]
    (when (= cursor 0) (return unit))
    (set! queue.len 0)
    (while (!= cursor 0)
      (let
        [edge : Edge (link-at (& graph.links) (- cursor 1))]
        [node : i64 edge.node]
        (when
          (!= (array-ref (deref reached) node) epoch)
          (set! (array-ref (deref reached) node) epoch)
          (words.push-ref! queue node))
        (set! cursor edge.next)))
    (let
      [index : i64 0]
      (while (< index (words.len (& (deref queue))))
        (let
          [callee : i64 (words.get (& (deref queue)) index 0)]
          [head : i64 (array-ref graph.callers callee)]
          (while (!= head 0)
            (let
              [edge : Edge (link-at (& graph.links) (- head 1))]
              [caller : i64 edge.node]
              (when
                (!= (array-ref (deref reached) caller) epoch)
                (set! (array-ref (deref reached) caller) epoch)
                (words.push-ref! queue caller))
              (set! head edge.next)))
          (+= index 1))))))

;; Forward adjacency view of `Graph`, built lazily only when a sweep detects a
;; reachable violation and needs the earliest target per root.
(defstruct ForwardGraph
  (callees (__tl_dyn-array i64))
  (links words.Vec))

(define (forward-empty) : ForwardGraph
  (ForwardGraph (__tl_make-array i64 0) (words.new)))

(define (forward-build [graph : (& graph Graph)]) : ForwardGraph
  (let
    [n : i64 (array-length graph.callers)]
    [callees : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [links : words.Vec (words.with-capacity (words.len (& graph.links)))]
    (for [index (iterator.range 0 (words.len (& graph.callee-nodes)))]
      (let
        [callee : i64 (words.get (& graph.callee-nodes) index 0)]
        [head : i64 (array-ref graph.callers callee)]
        (while (!= head 0)
          (let
            [edge : Edge (link-at (& graph.links) (- head 1))]
            [caller : i64 edge.node]
            [prev : i64 (array-ref callees caller)]
            (words.push-ref! (&mut links) callee)
            (words.push-ref! (&mut links) prev)
            (set! (array-ref callees caller) (/ (words.len (& links)) 2))
            (set! head edge.next)))))
    (ForwardGraph callees links)))

;; Attach `tag` to every direct writer of `key` in a caller-owned adjacency list.
(define (push-writers-tag!
  [graph : (& graph Graph)]
  [key : i64]
  [tag : i64]
  [heads : (&mut heads (__tl_dyn-array i64))]
  [links : (&mut links words.Vec)]) : unit
  (let
    [cursor : i64 (ids.get-value-or (& graph.writers) key 0)]
    (while (!= cursor 0)
      (let
        [edge : Edge (link-at (& graph.links) (- cursor 1))]
        [node : i64 edge.node]
        [prev : i64 (array-ref (deref heads) node)]
        (words.push-ref! links tag)
        (words.push-ref! links prev)
        (set!
          (array-ref (deref heads) node)
          (/ (words.len (& (deref links))) 2))
        (set! cursor edge.next)))))

;; Smallest target index `t >= min-index` with `roots[t] >= min-root` reachable
;; from `start` through `fwd`, restricted to nodes stamped `reach-epoch` in
;; `reached`, or -1 if none exists.
(define (first-reachable-tagged!
  [fwd : (& fwd ForwardGraph)]
  [reached : (& reached (__tl_dyn-array i64))]
  [reach-epoch : i64]
  [target-heads : (& target-heads (__tl_dyn-array i64))]
  [target-links : (& target-links words.Vec)]
  [roots : (& roots (__tl_dyn-array i64))]
  [start : i64]
  [min-index : i64]
  [min-root : i64]
  [visited : (&mut visited (__tl_dyn-array i64))]
  [visit-epoch : i64]
  [queue : (&mut queue words.Vec)]) : i64
  (set! queue.len 0)
  (let
    [best : i64 -1]
    (when
      (= (array-ref reached start) reach-epoch)
      (set! (array-ref (deref visited) start) visit-epoch)
      (words.push-ref! queue start))
    (let
      [index : i64 0]
      (while (< index (words.len (& (deref queue))))
        (let
          [node : i64 (words.get (& (deref queue)) index 0)]
          [t-head : i64 (array-ref target-heads node)]
          (while (!= t-head 0)
            (let
              [entry : Edge (link-at target-links (- t-head 1))]
              [t : i64 entry.node]
              (when
                (and
                  (>= t min-index)
                  (>= (array-ref roots t) min-root)
                  (or (< best 0) (< t best)))
                (set! best t))
              (set! t-head entry.next)))
          (let
            [c-head : i64 (array-ref fwd.callees node)]
            (while (!= c-head 0)
              (let
                [edge : Edge (link-at (& fwd.links) (- c-head 1))]
                [callee : i64 edge.node]
                (when
                  (and
                    (= (array-ref reached callee) reach-epoch)
                    (!= (array-ref (deref visited) callee) visit-epoch))
                  (set! (array-ref (deref visited) callee) visit-epoch)
                  (words.push-ref! queue callee))
                (set! c-head edge.next))))
          (+= index 1))))
    best))