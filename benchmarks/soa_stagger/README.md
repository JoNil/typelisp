# SoA cache-set stagger benchmark

Freestanding TypeLisp microbenchmark for `stdlib.soa` column-staggering
(Part 2 of #12940). It times 4-field (`Vec4`) and 16-field (`Vec16`) `f32`
SPMD `foreach` update loops across L1D-resident (`512` records, capacity `1024`,
`1,000,000` rounds), L2/L3 (`60,000` records, capacity `65536`, `8,000` rounds),
and `new`-grown 16-field tables (`513` -> cap `1024` and `60,000` -> cap
`65536`).

From the repository root:

```sh
target/stage0/typelisp build benchmarks/soa_stagger/soa_stagger.tl \
  --opt-level 2 --stdlib-root "$PWD/stdlib" -o target/exp/soa_stagger/after
target/exp/soa_stagger/after
```

Each line prints `<case> <ms> <checksum>`. Compare `before` (compiled against a
baseline `stdlib/soa.tl`) and `after` in alternating pairs; checksums must match
exactly across both binaries.

## Olivia (AMD Ryzen 9 5950X, Zen 3) results

5 alternating AB/BA pairs (`-O2`, `nice -n 19`), all checksums identical:

| Case | Before med (ms) | After med (ms) | Med delta | Before min (ms) | After min (ms) | Min delta | Checksum |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `4f_512` | 71.900 | 75.704 | +5.3% | 71.071 | 71.670 | +0.8% | `33649206` |
| `4f_60k` | 94.109 | 88.949 | -5.5% | 91.695 | 87.573 | -4.5% | `61403622` |
| `16f_512` | 1310.122 | 432.522 | -67.0% | 1298.833 | 426.742 | -67.1% | `57105326` |
| `16f_60k` | 1426.563 | 567.289 | -60.2% | 1378.267 | 563.311 | -59.1% | `83461877` |
| `16f_grow_512` | 1350.624 | 437.456 | -67.6% | 1326.751 | 429.945 | -67.6% | `57105326` |
| `16f_grow_60k` | 1420.343 | 562.746 | -60.4% | 1388.493 | 556.474 | -59.9% | `83461877` |
