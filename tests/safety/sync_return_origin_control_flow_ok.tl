(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)
(import (sync.mutex String) as cell)

(defenum ParseInt
  (Ok i64)
  (Err i64))

(defenum MsgResult
  (Ok String)
  (Err i64))

(define (static-helper [n : i64]) : String
  (cond [(< n 0) (return "neg")] [(= n 0) "zero"] [else "pos"]))

(define (fresh-control-flow [n : i64]) : String
  (when (< n 0) (return "neg"))
  (for [i (iterator.range 0 n)]
    (when (= i 3) (return (string.append "hit-" (string.int->string i)))))
  (match n
    [0 "zero"]
    [1 (string.copy "one")]
    [_ (string.int->string n)]))

(define (parse-nonneg [n : i64]) : ParseInt
  (if (< n 0)
    (Err -1)
    (Ok n)))

(define (build-try-msg [n : i64]) : MsgResult
  (let
    [v : i64 (try (parse-nonneg n))]
    (Ok (string.append "v=" (string.int->string v)))))

(define (main) : i64
  (let
    [owner : arena.Arena (arena.make-atomic)]
    (match (texts.create 8)
      [(texts.CreateErr _) 1]
      [(texts.CreateOk ch-owned)
        (with
          ([ch ch-owned texts.release])
          (let
            [ok : bool true]
            ;; Static helper needs no atomic arena wrapper.
            (unless
              (match (texts.send (& ch) (static-helper -1))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "neg")]
                    [_ false])]
                [_ false])
              (set! ok false))
            ;; Fresh helper with early return, for-loop, and match.
            (unless
              (match (texts.send (& ch) (in-arena owner (fresh-control-flow 5)))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "hit-3")]
                    [_ false])]
                [_ false])
              (set! ok false))
            ;; Try/? helper returning Result<String, i64> matched by value.
            (unless
              (match (in-arena owner (build-try-msg 7))
                [(Ok msg)
                  (match (texts.send (& ch) msg)
                    [(texts.SendOk)
                      (match (texts.recv (& ch))
                        [(texts.RecvOk got) (string.eq (& got) "v=7")]
                        [_ false])]
                    [_ false])]
                [(Err _) false])
              (set! ok false))
            ;; Mutex create-initial-ok? with fresh helper.
            (unless
              (cell.create-initial-ok? (in-arena owner (fresh-control-flow 1)))
              (set! ok false))
            (if ok
              42
              2)))])))