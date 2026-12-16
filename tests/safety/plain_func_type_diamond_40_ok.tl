;; Regression for #11925: the plain-function by-value walk shares one visited
;; set, so a 40-level diamond of enum payloads checks in linear time.
(defenum E0
  (A0 E1)
  (B0 E1))

(defenum E1
  (A1 E2)
  (B1 E2))

(defenum E2
  (A2 E3)
  (B2 E3))

(defenum E3
  (A3 E4)
  (B3 E4))

(defenum E4
  (A4 E5)
  (B4 E5))

(defenum E5
  (A5 E6)
  (B5 E6))

(defenum E6
  (A6 E7)
  (B6 E7))

(defenum E7
  (A7 E8)
  (B7 E8))

(defenum E8
  (A8 E9)
  (B8 E9))

(defenum E9
  (A9 E10)
  (B9 E10))

(defenum E10
  (A10 E11)
  (B10 E11))

(defenum E11
  (A11 E12)
  (B11 E12))

(defenum E12
  (A12 E13)
  (B12 E13))

(defenum E13
  (A13 E14)
  (B13 E14))

(defenum E14
  (A14 E15)
  (B14 E15))

(defenum E15
  (A15 E16)
  (B15 E16))

(defenum E16
  (A16 E17)
  (B16 E17))

(defenum E17
  (A17 E18)
  (B17 E18))

(defenum E18
  (A18 E19)
  (B18 E19))

(defenum E19
  (A19 E20)
  (B19 E20))

(defenum E20
  (A20 E21)
  (B20 E21))

(defenum E21
  (A21 E22)
  (B21 E22))

(defenum E22
  (A22 E23)
  (B22 E23))

(defenum E23
  (A23 E24)
  (B23 E24))

(defenum E24
  (A24 E25)
  (B24 E25))

(defenum E25
  (A25 E26)
  (B25 E26))

(defenum E26
  (A26 E27)
  (B26 E27))

(defenum E27
  (A27 E28)
  (B27 E28))

(defenum E28
  (A28 E29)
  (B28 E29))

(defenum E29
  (A29 E30)
  (B29 E30))

(defenum E30
  (A30 E31)
  (B30 E31))

(defenum E31
  (A31 E32)
  (B31 E32))

(defenum E32
  (A32 E33)
  (B32 E33))

(defenum E33
  (A33 E34)
  (B33 E34))

(defenum E34
  (A34 E35)
  (B34 E35))

(defenum E35
  (A35 E36)
  (B35 E36))

(defenum E36
  (A36 E37)
  (B36 E37))

(defenum E37
  (A37 E38)
  (B37 E38))

(defenum E38
  (A38 E39)
  (B38 E39))

(defenum E39
  (A39 E40)
  (B39 E40))

(defenum E40
  (Leaf i64))

(define (f [e : E0])
  (:export-symbol "f") : i64
  0)