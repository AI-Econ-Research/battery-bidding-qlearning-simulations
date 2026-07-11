# Model and code map

## Daily decision problem

One learning episode represents a 24-hour day. Agents A, B, and R select an
ordered action from charge to discharge in every hour. The payoff table maps
the hour and joint action to price, three profits, and total welfare.

The Q array for each agent is indexed as:

```text
Q[hour, previous own action, previous price cluster,
  current inventory, information-weight index, current action]
```

Inventory feasibility is checked after action selection. Infeasible actions
receive the configured penalty. At hour 24, the Bellman continuation state is
the next day's initial inventory, idle previous action, and initial price state.
Learned information weights can be selected again at the new day's first hour.

## Discounting

Both realized and counterfactual updates use:

```text
Q <- (1 - alpha) * Q + alpha * (profit + delta * future_value)
```

The default `delta = 0.9991585747` satisfies `delta^24` approximately equal to
`0.98`. With the day-end transition, `delta < 1` also makes the Bellman operator
a contraction in the finite discounted model.

## Information experiments

The generated configurations cross:

- fixed versus endogenously selected information weights;
- current opponent inventory versus previous opponent action heuristics;
- empty, half, full, and asymmetric initial inventories;
- counterfactual updates on or off for learned-weight runs.

The heuristic changes action scores through `Q + lambda * heuristic`. It does
not alter the realized payoff table. In learned-weight runs, each agent chooses
a `(lambda, action)` pair at hour 1 and holds that lambda for the day.

## Counterfactual update

The counterfactual routine finds alternative feasible actions whose payoffs can
be inferred under the configured monotonicity and sign restrictions. It returns
only the linear Q indices and replacement values. This avoids copying a complete
multidimensional array for every inferred action.

## Main functions

| Function | Responsibility |
|---|---|
| `build_market()` | Convert the long payoff table to dense arrays and price clusters |
| `make_q_tables()` | Allocate one Q table per agent |
| `initial_state()` | Construct the repeated daily starting state |
| `choose_lambda_action_pair()` | Select information weight and first-hour action |
| `counterfactual_updates()` | Compute affected counterfactual cells |
| `standardized_erreur()` | Measure numerical Q-table change |
| `simulate_policy_fast()` | Evaluate the current greedy policy |
| `run_learning_fast()` | Run learning, diagnostics, output, resume, and stopping |

## Output and stopping

Formal configurations do not stop before 1.5 million episodes. After that
point, `erreur` is a numerical stability diagnostic used by the configured
patience rule. It is not, by itself, a proof of Nash equilibrium. Checkpoints
store the full Q state and random-number state for exact continuation under the
same model specification.
