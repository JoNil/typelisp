(import stdlib.arena)
(import stdlib.io)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)

(define (local-static [n : i64]) : String
  "static")

(define (local-fresh [n : i64]) : String
  (string.int->string n))

(define (local-never [n : i64]) : String
  (io.panic "boom"))

(defdispatch disp-hydrated-fresh (scalar string.int->string) (avx2 local-fresh))

(defdispatch disp-never-static (scalar local-static) (avx2 local-never))

(defdispatch disp-never-fresh (scalar local-fresh) (avx2 local-never))

(define (check-never-dispatches [ch : (& ch texts.Channel)] [run? : bool]) : bool
  (let
    [owner : arena.Arena (arena.make-atomic)]
    (if (not run?)
      true
      (and
        (match (texts.send ch (disp-never-static 1))
          [(texts.SendOk) true]
          [_ false])
        (match (texts.send ch (in-arena owner (disp-never-fresh 9)))
          [(texts.SendOk) true]
          [_ false])))))

(define (main) : i64
  (let
    [owner : arena.Arena (arena.make-atomic)]
    (match (texts.create 8)
      [(texts.CreateErr _) 1]
      [(texts.CreateOk ch-owned)
        (with
          ([ch ch-owned texts.release])
          (let
            [ok : bool (check-never-dispatches (& ch) false)]
            (unless
              (match (texts.send
                (& ch)
                (in-arena owner (disp-hydrated-fresh 7)))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "7")]
                    [_ false])]
                [_ false])
              (set! ok false))
            (if ok
              42
              2)))])))