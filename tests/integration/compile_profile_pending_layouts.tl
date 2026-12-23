;; Layouts that wait for a type which only a later macro call declares. Each is
;; computed when first asked for and once more when its type arrives: neither
;; nesting nor the calls in between may multiply that (#12679). `Late` is waited
;; for by its bare name and through the alias of a generated module.
(import stdlib.comptime)

(defmacro (byte-size [T : type]) : i64
  (comptime.expr-int (size-of T)))

(defmacro (emit-late) : Decls
  `(defstruct Late
    (a i64)
    (b i64)))

(defmacro (emit-late-module) : Module
  `(begin
    (module generated.pending_layout)
    (defstruct Late
      (a i64)
      (b i64))))

(defmacro (emit-other [name : Expr]) : Decls
  `(defstruct ,name
    (a i64)))

;; Builds the comptime metadata before any `Late` exists.
(define word-size : i64
  (byte-size i64))

(defstruct BareNest0
  (a Late)
  (b Late))

(defstruct BareNest1
  (a BareNest0)
  (b BareNest0))

(defstruct BareNest2
  (a BareNest1)
  (b BareNest1))

(defstruct BareNest3
  (a BareNest2)
  (b BareNest2))

(defstruct BareNest4
  (a BareNest3)
  (b BareNest3))

(defstruct BareNest5
  (a BareNest4)
  (b BareNest4))

(defstruct BareNest6
  (a BareNest5)
  (b BareNest5))

(defstruct BareNest7
  (a BareNest6)
  (b BareNest6))

(defstruct BareNest8
  (a BareNest7)
  (b BareNest7))

(defstruct BareFlat0
  (a Late)
  (b i64))

(defstruct BareFlat1
  (a Late)
  (b i64))

(defstruct BareFlat2
  (a Late)
  (b i64))

(defstruct BareFlat3
  (a Late)
  (b i64))

(defstruct BareFlat4
  (a Late)
  (b i64))

(defstruct BareFlat5
  (a Late)
  (b i64))

(defstruct BareFlat6
  (a Late)
  (b i64))

(defstruct BareFlat7
  (a Late)
  (b i64))

(defstruct BareFlat8
  (a Late)
  (b i64))

(defstruct BareFlat9
  (a Late)
  (b i64))

(defstruct BareFlat10
  (a Late)
  (b i64))

(defstruct BareFlat11
  (a Late)
  (b i64))

(defstruct QualifiedNest0
  (a late.Late)
  (b late.Late))

(defstruct QualifiedNest1
  (a QualifiedNest0)
  (b QualifiedNest0))

(defstruct QualifiedNest2
  (a QualifiedNest1)
  (b QualifiedNest1))

(defstruct QualifiedNest3
  (a QualifiedNest2)
  (b QualifiedNest2))

(defstruct QualifiedNest4
  (a QualifiedNest3)
  (b QualifiedNest3))

(defstruct QualifiedNest5
  (a QualifiedNest4)
  (b QualifiedNest4))

(defstruct QualifiedNest6
  (a QualifiedNest5)
  (b QualifiedNest5))

(defstruct QualifiedNest7
  (a QualifiedNest6)
  (b QualifiedNest6))

(defstruct QualifiedNest8
  (a QualifiedNest7)
  (b QualifiedNest7))

(defstruct QualifiedFlat0
  (a late.Late)
  (b i64))

(defstruct QualifiedFlat1
  (a late.Late)
  (b i64))

(defstruct QualifiedFlat2
  (a late.Late)
  (b i64))

(defstruct QualifiedFlat3
  (a late.Late)
  (b i64))

(defstruct QualifiedFlat4
  (a late.Late)
  (b i64))

(defstruct QualifiedFlat5
  (a late.Late)
  (b i64))

(defstruct QualifiedFlat6
  (a late.Late)
  (b i64))

(defstruct QualifiedFlat7
  (a late.Late)
  (b i64))

(defstruct QualifiedFlat8
  (a late.Late)
  (b i64))

(defstruct QualifiedFlat9
  (a late.Late)
  (b i64))

(defstruct QualifiedFlat10
  (a late.Late)
  (b i64))

(defstruct QualifiedFlat11
  (a late.Late)
  (b i64))

(emit-other Other0)

(emit-other Other1)

(emit-other Other2)

(emit-other Other3)

(emit-other Other4)

(emit-other Other5)

(emit-other Other6)

(emit-other Other7)

(emit-other Other8)

(emit-other Other9)

(emit-other Other10)

(emit-other Other11)

(emit-other Other12)

(emit-other Other13)

(emit-other Other14)

(emit-other Other15)

(emit-late)

(import (emit-late-module) as late)

;; 16 << 9 = 8192 bytes each, and 24 for a flat one.
(define (main) : i64
  (if (and
    (= (byte-size BareNest8) 8192)
    (= (byte-size QualifiedNest8) 8192)
    (= (byte-size BareFlat11) 24)
    (= (byte-size QualifiedFlat11) 24)
    (= word-size 8))
    42
    1))