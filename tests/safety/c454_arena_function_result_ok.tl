;; `c454_arena_function_result_reject` with the handle in a global.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(defstruct Buf
  (home arena.Arena)
  (n i64))

(defstruct Factory
  (make (-> Buf))
  (n i64))

(define (new-buf) : Buf
  (Buf (arena.current) 0))

(define (flush [b : (& Buf)]) : unit
  (in-arena home (keep)))

(define (job-with [f : (& Factory)]) : unit
  (let
    [b (f.make)]
    (flush (& b))))

(define (job) : unit
  (let
    [f (Factory new-buf 1)]
    (job-with (& f))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))