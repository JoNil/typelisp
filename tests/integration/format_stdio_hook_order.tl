;; What a Display hook prints itself comes out before the line that runs the
;; hook, and that line stays in one piece.
(import stdlib.format)
(import stdlib.io)

(defstruct Noisy
  (value i64))

(define (format-write [noisy : (& Noisy)] [formatter : (&mut format.Formatter)]) : unit
  (format.formatter-write-string! formatter "<")
  (io.println "hook {}" noisy.value)
  (io.print "and ")
  (format.formatter-write-string! formatter ">"))

(define (main) : i64
  (io.println "a {} b {} c" (Noisy 1) (Noisy 2))
  (io.println "{}" (Noisy 3))
  0)