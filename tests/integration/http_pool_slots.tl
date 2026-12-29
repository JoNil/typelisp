;; The pool stores an idle connection in an empty slot before it grows its
;; table: returning leases costs the pool's arena no bytes once its connections
;; exist, and a lease taken from a slot keeps its own connection after another
;; one is stored there (#11384).
(import net_resolver as dns)
(import stdlib.arena)
(import stdlib.byte_buf)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.net)
(import stdlib.net.http_pool as pool)
(import stdlib.net.resolver)
(import stdlib.net.resolver_query as query)
(import stdlib.net.url)

;; Sockets are numbered from 1 in connect order.
(define creates : i64
  0)
(define closes : i64
  0)
(define last-closed : i64
  0)

(define (expect [ok? : bool] [message : (& str)]) : unit
  (unless ok? (io.panic message)))

(define (now [_ctx : i64]) : i64
  5)

(define (canceled) : bool
  false)

(define (dispatch
  [_ctx : i64]
  [req : net.NetRequest]
  [buffer : byte_buf.ByteBuf]) : net.NetReply
  (match req.operation
    [(Create)
      (+= creates 1)
      (net.NetReply (net.Created creates) buffer 1)]
    [(Peek) (net.NetReply (net.Blocked) buffer 1)]
    [(Close)
      (+= closes 1)
      (set! last-closed req.token)
      (net.NetReply (net.Complete) buffer 1)]
    [_ (io.panic "unexpected socket operation")]))

(define (caps) : query.Capabilities
  (query.Capabilities (net.NetAdapter 0 now dispatch) dns.entropy canceled))

(define (make-resolver) : resolver.Resolver
  (dns.open "127.0.0.1 a.test\n" "nameserver 192.0.2.1\n" 0))

(define (origin [text : (& str)]) : url.HttpOrigin
  (match (url.parse-http-url text (url.default-url-limits))
    [(HttpUrlOk parsed) (url.http-url-origin (& parsed))]
    [(HttpUrlErr _) (io.panic "bad test URL")]))

(define (make-pool) : pool.HttpPool
  (let
    [base (pool.default-pool-config)]
    (match (pool.pool-new
      (pool.HttpPoolConfig
        8
        4
        8
        4
        60000
        300000
        1000000
        base.connector
        base.exchange))
      [(HttpPoolOk p) p]
      [(HttpPoolErr _) (io.panic "bad test config")])))

(define (checkout!
  [p : (&mut pool.HttpPool)]
  [state : (&mut resolver.Resolver)]
  [target : (& url.HttpOrigin)]) : pool.HttpPoolLease
  (match (pool.pool-checkout-origin! p state target (caps))
    [(HttpPoolLeased lease) lease]
    [(HttpPoolCheckoutErr _) (io.panic "checkout failed")]))

;; Hold `depth` leases at once, then return all of them.
(define (cycle!
  [p : (&mut pool.HttpPool)]
  [state : (&mut resolver.Resolver)]
  [target : (& url.HttpOrigin)]
  [depth : i64]) : unit
  (when
    (> depth 0)
    (let
      [lease (checkout! p state target)]
      (cycle! p state target (- depth 1))
      (expect (pool.pool-return! p lease 5) "lease returned"))))

;; Run `cycles` cycles in `work`, so the pool alone allocates in its own arena,
;; the active one. A scoped arena is rejected: the pool may keep what it is given.
(define (cycles-in!
  [work : arena.Arena]
  [p : (&mut pool.HttpPool)]
  [state : (&mut resolver.Resolver)]
  [target : (& url.HttpOrigin)]
  [depth : i64]
  [cycles : i64]) : unit
  (let
    [home : arena.Arena (arena.current)]
    (unsafe
      ;; lint-allow: raw-arena-op
      (arena.set! work))
    (for [_i (iterator.range 0 cycles)]
      (cycle! p state target depth))
    (unsafe
      ;; lint-allow: raw-arena-op
      (arena.set! home))))

(define (test-no-growth [depth : i64]) : unit
  (let
    [work : arena.Arena (arena.make)]
    [state (make-resolver)]
    [target (origin "http://192.0.2.7/")]
    [p (make-pool)]
    [connected : i64 creates]
    (cycles-in! work (&mut p) (&mut state) (& target) depth 1)
    (let
      [before : arena.ArenaMark (arena.mark)]
      (cycles-in! work (&mut p) (&mut state) (& target) depth 1000)
      (expect (arena.mark-eq? before (arena.mark)) "1000 cycles keep 0 bytes")
      (cycles-in! work (&mut p) (&mut state) (& target) depth 4000)
      (expect (arena.mark-eq? before (arena.mark)) "5000 cycles keep 0 bytes"))
    (expect (= (- creates connected) depth) "connections are reused")
    (let
      [stats (pool.pool-close! p)]
      (expect (= stats.connects depth) "connects")
      (expect (= stats.reuses (* depth 5000)) "reuses")
      (expect (= stats.closes depth) "closes"))
    (expect (= closes creates) "every socket closed once")))

(define (test-stale-lease) : unit
  (let
    [state (make-resolver)]
    [a (origin "http://192.0.2.7/")]
    [b (origin "http://192.0.2.8/")]
    [p (make-pool)]
    [other (make-pool)]
    [base : i64 creates]
    ;; Socket 1 leaves slot 0 with `old`; socket 2 is then stored there.
    [first (checkout! (&mut p) (&mut state) (& a))]
    (expect (pool.pool-return! (&mut p) first 5) "a stored")
    (let
      [old (checkout! (&mut p) (&mut state) (& a))]
      [fresh (checkout! (&mut p) (&mut state) (& b))]
      (expect (pool.lease-reused? (& old)) "a reused")
      (expect (pool.pool-return! (&mut p) fresh 5) "b stored")
      ;; Closing the old lease closes socket 1 and leaves socket 2 pooled.
      (pool.pool-discard! (&mut p) old)
      (expect (= last-closed (+ base 1)) "old lease closes its own socket")
      (expect (= (pool.pool-stats (& p)).idle 1) "b still pooled"))
    ;; Another pool's lease has the same origin index and generation.
    (let
      [foreign (checkout! (&mut other) (&mut state) (& a))]
      (expect (not (pool.pool-return! (&mut p) foreign 5)) "foreign refused")
      (expect (= last-closed (+ base 3)) "foreign lease closes its own socket")
      (expect (= (pool.pool-stats (& p)).idle 1) "b survives a foreign lease"))
    ;; The freed origin entry is reused too, and its generation keeps b out of a.
    (let
      [again (checkout! (&mut p) (&mut state) (& a))]
      (expect (not (pool.lease-reused? (& again))) "a cannot take b")
      (expect (pool.pool-return! (&mut p) again 5) "a stored again"))
    (let
      [kept (checkout! (&mut p) (&mut state) (& b))]
      (expect (pool.lease-reused? (& kept)) "b reused")
      (pool.pool-discard! (&mut p) kept)
      (expect (= last-closed (+ base 2)) "b kept socket 2"))
    (pool.close-pool p)
    (pool.close-pool other)
    (expect (= closes creates) "every socket closed once")))

(define (main) : i64
  (test-no-growth 1)
  (test-no-growth 4)
  (test-stale-lease)
  42)