;; Joined elements keep their moves, while the result owns the copied text.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.str_cat)

(define (direct [scratch : (& s (arena.Arena owner))] [a : (& a str)]) : (in
    owner
    String)
  (in-arena
    scratch
    (let
      [t : String "core"]
      (string.concat-all (& (array t (string.copy a)))))))

(define (reversed [scratch : (& s (arena.Arena owner))] [a : (& a str)]) : (in
    owner
    String)
  (in-arena
    scratch
    (let
      [t : String "core"]
      (string.concat-all (& (array (string.copy a) t))))))

(define (long [scratch : (& s (arena.Arena owner))] [a : (& a str)]) : (in
    owner
    String)
  (in-arena
    scratch
    (let
      [t : String "core"]
      [u : String "ok"]
      [h : String "0000"]
      (str_cat.str-cat t "\t" a "\t" u "\t" h "\n"))))

(define (helper [scratch : (& s (arena.Arena owner))] [t : (& t str)]) : (in
    owner
    String)
  (in-arena scratch (string.copy t)))

(define (caller [scratch : (& s (arena.Arena owner))]) : i64
  (in-arena
    scratch
    (let
      [local-s : (in owner String) (in-arena scratch (string.copy "abc"))]
      [out : (in owner String) (helper scratch (& local-s))]
      (string.string-length (& out)))))

(define (main) : i64
  (let
    [owner (arena.make)]
    [joined (direct (& owner) "test")]
    [backwards (reversed (& owner) "test")]
    [line (long (& owner) "test")]
    [ok
      (and
        (string.eq (& joined) "coretest")
        (string.eq (& backwards) "testcore")
        (string.eq (& line) "core\ttest\tok\t0000\n")
        (= (caller (& owner)) 3))]
    (arena.destroy-safe! owner)
    (if ok
      42
      1)))