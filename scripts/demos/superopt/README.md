# Verified rewrites the compiler cannot do

`village.mcaml` has four helpers written as loops, and `quest`, which calls
them all. `rewrites/` replaces their generated files:

| Function | Rewrite | Why the compiler can't |
|---|---|---|
| `xp_for` | sum of `5k + 20` as a formula, for levels 0 to 1000 | needs an induction over the loop, and the range where nothing overflows |
| `time_of_day` | repeated `- 24000` as one `%`, for `t >= 0` | needs an induction |
| `bill` | repeated `+ price` as one `*`, for `n >= 0` | needs an induction |
| `hailstone` | no formula exists: a cheaper loop, two steps per call | relies on constants the caller set, and unrolls a loop of unknown length |

Outside those ranges the original loop runs. `verify/accept.py` proves each
rewrite equal to the compiler's output for every input, then rebuilds:

```
python3 verify/accept.py scripts/demos/superopt/village.mcaml \\
    scripts/demos/superopt/rewrites -o OUT --budget 20
python3 scripts/demos/superopt/measure.py OUT
```

The proofs take about 4 minutes. The `#!` lines and `.sum` files are hints for
the proof: see "Hints" in `verify/README.md`.

## Measured

Commands as vanilla counts them against its command limit, in `sim/sim.py`,
default build with the scheduler, every tick of a run included. Results are
the same before and after.

| call | commands before | after | saved | times fewer | ticks before | after |
|---|--:|--:|--:|--:|--:|--:|
| `xp_for(30, 0)` | 836 | 17 | 98.0% | 49.2 | 1 | 1 |
| `xp_for(100, 0)` | 2,710 | 17 | 99.4% | 159.4 | 1 | 1 |
| `xp_for(1000, 0)` | 26,785 | 17 | 99.9% | 1,575.6 | 1 | 1 |
| `time_of_day(240005)` | 140 | 7 | 95.0% | 20.0 | 1 | 1 |
| `time_of_day(8760005)` | 4,312 | 7 | 99.8% | 616.0 | 1 | 1 |
| `time_of_day(2000000000)` | 980,610 | 7 | 100.0% | 140,087.1 | 26 | 1 |
| `bill(64, 12, 0)` | 1,423 | 11 | 99.2% | 129.4 | 1 | 1 |
| `bill(2304, 12, 0)` | 50,205 | 11 | 100.0% | 4,564.1 | 2 | 1 |
| `bill(100000, 12, 0)` | 2,177,928 | 11 | 100.0% | 197,993.5 | 47 | 1 |
| `hailstone(27, 0)` | 5,716 | 991 | 82.7% | 5.8 | 1 | 1 |
| `hailstone(97, 0)` | 6,079 | 1,052 | 82.7% | 5.8 | 1 | 1 |
| `hailstone(77031, 0)` | 17,893 | 3,081 | 82.8% | 5.8 | 1 | 1 |
| `quest(30, 8760005, 64)` | 12,050 | 1,024 | 91.5% | 11.8 | 1 | 1 |
| `quest(100, 2000000000, 2304)` | 1,034,948 | 314 | 100.0% | 3,296.0 | 27 | 1 |
| `xp_for(-1, 7)` | 35 | 37 | -5.7% | 0.9 | 1 | 1 |
| `xp_for(1001, 0)` | 26,811 | 26,813 | -0.0% | 1.0 | 1 | 1 |
| `bill(-1, 12, 5)` | 31 | 33 | -6.5% | 0.9 | 1 | 1 |
| `time_of_day(5)` | 24 | 7 | 70.8% | 3.4 | 1 | 1 |

The savings of the formulas grow with the input because a loop costs per
iteration and a formula does not. `hailstone` stays a loop, so its saving is
a constant factor. The last four rows show the price: when the loop runs
anyway, the test in front of it costs 2 commands.

The rewrites here were written by hand, to show what the checker accepts.
