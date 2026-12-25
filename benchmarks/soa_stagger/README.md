# SoA cache-set stagger benchmark

Freestanding TypeLisp microbenchmark for `stdlib.soa` column-staggering
(Part 2 of #12940). Narrow records (`< 8` fields, such as `Vec4`) and small
tables (`<= 4096` raw bytes) pack columns tightly at 8-byte offsets, while
larger wide tables (`>= 8` fields and `> 4096` raw bytes, such as `Vec16`)
64-byte-align the base and stagger column offsets across distinct L1D cache
sets. The benchmark times 4-field (`Vec4`) and 16-field (`Vec16`) `f32`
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

Pinned 15 alternating AB/BA pairs of standalone `4f_512` (`-O2`, `nice -n 19`,
`taskset -c 10`, `perf stat`, checksum `33649206` identical across all runs):

| Metric | Before med [min, max] | After med [min, max] | Med delta |
| --- | ---: | ---: | ---: |
| Wall (ms) | `72.089` [`71.353`, `77.114`] | `70.801` [`69.450`, `112.537`] | `-1.79%` |
| `cycles:u` | `288,657,791` [`287,471,601`, `309,217,418`] | `283,775,026` [`278,314,507`, `444,534,496`] | `-1.69%` |
| `instructions:u` | `1,509,075,112` [`1,509,075,072`, `1,509,075,122`] | `1,504,059,931` [`1,504,059,885`, `1,504,059,974`] | `-0.33%` |
| `L1-dcache-loads:u` | `674,032,078` [`674,029,336`, `674,067,571`] | `668,030,496` [`668,022,767`, `668,250,604`] | `-0.89%` |

5 alternating AB/BA pairs of full suite (`-O2`, `nice -n 19`, `taskset -c 10`),
all 6 checksums identical:

| Case | Before med (ms) | After med (ms) | Med delta | Before min (ms) | After min (ms) | Min delta | Checksum |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `4f_512` | 70.426 | 70.157 | -0.4% | 69.366 | 68.826 | -0.8% | `33649206` |
| `4f_60k` | 93.001 | 91.431 | -1.7% | 83.138 | 88.866 | +6.9% | `61403622` |
| `16f_512` | 1306.125 | 437.419 | -66.5% | 1292.966 | 433.302 | -66.5% | `57105326` |
| `16f_60k` | 1389.850 | 580.875 | -58.2% | 1375.262 | 571.208 | -58.5% | `83461877` |
| `16f_grow_512` | 1330.570 | 470.133 | -64.7% | 1326.259 | 441.642 | -66.7% | `57105326` |
| `16f_grow_60k` | 2247.671 | 574.534 | -74.4% | 2228.568 | 568.771 | -74.5% | `83461877` |

## Zen 5 (busy machine) results

14 alternating pairs pinned to one core on a busy Zen 5 machine (load ~105),
with identical checksums across all 28 runs (16-field cases only):

| Case | Delta (busy machine) |
| --- | ---: |
| `16f_512` | `-48.1%` |
| `16f_60k` | `-53.9%` |
| `16f_grow_512` | `-55.4%` |
| `16f_grow_60k` | `-56.5%` |
