(import stdlib.cpu)
(import stdlib.cpu.cpuid)
(import stdlib.cpu.cpuid as read-cpu)

(define (main) : i64
  (let
    [f : (-> i64 i64 (Tuple i32 i32 i32 i32)) cpuid]
    [g : (-> i64 i64 (Tuple i32 i32 i32 i32)) read-cpu]
    [h : (-> i64 i64 (Tuple i32 i32 i32 i32)) cpu.cpuid]
    (+
      (cast (tuple-ref (f 0 0) 0) : i64)
      (cast (tuple-ref (g 0 0) 1) : i64)
      (cast (tuple-ref (h 0 0) 2) : i64))))