# Input schema

Real research inputs are not distributed in this repository. Run
`Rscript R/generate_synthetic_inputs.R` to create deterministic test fixtures.

## `actions.csv`

The file is semicolon-delimited and must contain one row for every combination
of hour and the three agents' actions.

Required columns:

| Column | Meaning |
|---|---|
| `time` | Hour label such as `t_1` through `t_24` |
| `A1` | Action label for agent A |
| `A2` | Action label for agent B |
| `Ar` | Action label for agent R |
| `price` | Market price for the joint action |
| `profit1` | Agent A's one-period payoff |
| `profit2` | Agent B's one-period payoff |
| `profitr` | Agent R's one-period payoff |
| `welfare_tot` | Total welfare diagnostic |

The number and ordering of action labels must agree with the configured action
step. With `step = 1/4`, nine ordered labels map to action fractions from `-1`
to `1`.

## Benchmark lines

`input/benchmarks/benchmark_lines_by_state.csv` is optional and is used for
plot annotations only. It contains `init_state`, `PPC`, `Cournot`, and `Cartel`
columns, plus compatibility columns `terminal_rule` and `delta`. The current
model accepts a row only when `terminal_rule` is `physical_cycle` and its
`delta` equals the run configuration. This prevents legacy finite-day or
discounted lines from appearing in new figures. Missing or incompatible
benchmark data do not alter Q-learning updates.
