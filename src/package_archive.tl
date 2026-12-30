(import stdlib.clone)
(import stdlib.fs)
(import stdlib.iterator)
(import stdlib.json)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as paths)
(import stdlib.string)
(import stdlib.vector)

(defstruct Archive
  (path String)
  (head String)
  (interface String)
  (file String)
  (size i64)
  (digest String))

(clone.gen-clone Archive)

(import (vector.vector Archive core) as entries)

(define (unbound [path : String]) : Archive
  (Archive path "" "" "" 0 ""))

;: A direct/user archive whose full-file SHA-256 content identity has been
;: admitted without a package generation record.
(define (content-only [path : String] [size : i64] [digest : String]) : Archive
  (Archive path "" "" "" size digest))

(defstruct Selections
  (items entries.Vec)
  (index paths.Map)
  (conflict String))

(define (empty) : Selections
  (Selections (entries.new) (paths.new) ""))

(define (find [archives : (& Selections)] [path : (& str)]) : i64
  (match (paths.get-borrowed (& archives.index) path)
    [(LookupMissing) -1]
    [(LookupFound i) i]))

(define (add! [archives : (&mut Selections)] [item : Archive]) : unit
  (let
    [i (find archives (& item.path))]
    (if (< i 0)
      (begin
        (paths.insert-ref!
          (&mut archives.index)
          (string.copy (& item.path))
          archives.items.len)
        (entries.push-ref! (&mut archives.items) item))
      (unless
        (string.eq (& item.head) (& (array-ref archives.items.slots i).head))
        (set! archives.conflict item.path)))))

(define (extend! [out : (&mut Selections)] [from : (& Selections)]) : unit
  (for [item (& from.items)]
    (add! out (clone-archive item)))
  (unless
    (string.eq (& from.conflict) "")
    (set! out.conflict (string.copy (& from.conflict)))))

(define (under-path-dir? [item : (& Archive)]) : bool
  (let
    [dir (fs.dirname (& item.path))]
    [dir-len (string.string-length (& dir))]
    (and
      (> (string.string-length (& item.file)) (+ dir-len 1))
      (string.is-string-prefix-at (& item.file) (& dir) 0)
      (let
        [sep (string.string-ref (& item.file) dir-len)]
        (or (= sep '/') (= sep '\\'))))))

(define (relative [item : (& Archive)]) : String
  (let
    [offset (+ 1 (string.string-length (& (fs.dirname (& item.path)))))]
    [part
      (string.substring
        (& item.file)
        offset
        (- (string.string-length (& item.file)) offset))]
    (cfg windows (string.replace (string.replace part "\\" "/") "\\" "/") part)))

(define (sha256 [item : (& Archive)]) : (Array u8 32)
  (let
    [bytes (make-array u8 32)]
    (for [i (iterator.range 0 32)]
      (set!
        (array-ref bytes i)
        (cast
          (+
            (* 16 (json.hex-value (string.string-ref (& item.digest) (* i 2))))
            (json.hex-value (string.string-ref (& item.digest) (+ (* i 2) 1))))
          : u8)))
    bytes))