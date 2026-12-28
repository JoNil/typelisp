(import stdlib.arena)
(import stdlib.format)
(import stdlib.string)
(import stdlib.sync)
(import (sync.channel String) as texts)
(import (sync.mutex String) as cell)

;; Exercises all 10 formerly-allowlisted stdlib.string functions plus copy,
;; substring, trim, and stdlib.format under an atomic arena.
(define (main) : i64
  (let
    [owner : arena.Arena (arena.make-atomic)]
    [src : String "  hello  "]
    [parts : (Array String 3) (array "a" "b" "c")]
    (match (texts.create 16)
      [(texts.CreateErr _) 1]
      [(texts.CreateOk ch-owned)
        (with
          ([ch ch-owned texts.release])
          (let
            [ok : bool true]
            (unless
              (match (texts.send
                (& ch)
                (in-arena owner (string.append "a" "b")))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "ab")]
                    [_ false])]
                [_ false])
              (set! ok false))
            (unless
              (match (texts.send
                (& ch)
                (in-arena owner (string.concat "c" "d")))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "cd")]
                    [_ false])]
                [_ false])
              (set! ok false))
            (unless
              (match (texts.send
                (& ch)
                (in-arena owner (string.concat-all (& parts))))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "abc")]
                    [_ false])]
                [_ false])
              (set! ok false))
            (unless
              (match (texts.send
                (& ch)
                (in-arena owner (string.concat3 "1" "2" "3")))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "123")]
                    [_ false])]
                [_ false])
              (set! ok false))
            (unless
              (match (texts.send
                (& ch)
                (in-arena owner (string.concat4 "1" "2" "3" "4")))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "1234")]
                    [_ false])]
                [_ false])
              (set! ok false))
            (unless
              (match (texts.send
                (& ch)
                (in-arena owner (string.concat5 "1" "2" "3" "4" "5")))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "12345")]
                    [_ false])]
                [_ false])
              (set! ok false))
            (unless
              (match (texts.send
                (& ch)
                (in-arena owner (string.concat3-borrowed "x" "y" "z")))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "xyz")]
                    [_ false])]
                [_ false])
              (set! ok false))
            (unless
              (match (texts.send
                (& ch)
                (in-arena owner (string.concat4-borrowed "w" "x" "y" "z")))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "wxyz")]
                    [_ false])]
                [_ false])
              (set! ok false))
            (unless
              (match (texts.send
                (& ch)
                (in-arena owner (string.concat5-borrowed "v" "w" "x" "y" "z")))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "vwxyz")]
                    [_ false])]
                [_ false])
              (set! ok false))
            (unless
              (match (texts.send
                (& ch)
                (in-arena owner (string.int->string 42)))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "42")]
                    [_ false])]
                [_ false])
              (set! ok false))
            (unless
              (match (texts.send (& ch) (in-arena owner (string.copy (& src))))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "  hello  ")]
                    [_ false])]
                [_ false])
              (set! ok false))
            (unless
              (match (texts.send
                (& ch)
                (in-arena owner (string.substring (& src) 2 5)))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "hello")]
                    [_ false])]
                [_ false])
              (set! ok false))
            (unless
              (match (texts.send (& ch) (in-arena owner (string.trim (& src))))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "hello")]
                    [_ false])]
                [_ false])
              (set! ok false))
            (unless
              (match (texts.send
                (& ch)
                (in-arena owner (format.format-u64-core (cast 99 : u64))))
                [(texts.SendOk)
                  (match (texts.recv (& ch))
                    [(texts.RecvOk got) (string.eq (& got) "99")]
                    [_ false])]
                [_ false])
              (set! ok false))
            (unless
              (cell.create-initial-ok? (in-arena owner (string.copy (& src))))
              (set! ok false))
            (if ok
              42
              2)))])))