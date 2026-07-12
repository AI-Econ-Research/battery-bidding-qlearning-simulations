# Model and code map

## Finite daily decision problem

One learning episode is a 24-hour day. Agents A, B, and R select an ordered
action from charge to discharge each hour. The payoff table maps hour and the
three executed actions to price, three profits, and total welfare.

Each agent's Q array is indexed as:

```text
Q[hour, previous submitted own action, previous price cluster,
  current inventory, information-weight index, current action]
```

The day-start inventory is a known terminal target. Before hour 24, the action
map retains only submissions whose clipped next inventory has some continuation
to that target. At hour 24, the submitted action must be physically feasible and
land exactly on day-start inventory. The closing action's market payoff is
included, and `future = 0` after it.

With `delta = 1`, the realized update is therefore a finite-horizon recursion:

```text
Q_h <- (1 - alpha) Q_h + alpha (profit_h + future_h),  h < 24
Q_24 <- (1 - alpha) Q_24 + alpha profit_24
```

There is no Bellman link from hour 24 to the next training episode. Numerical
convergence still depends on learning dynamics, but it is not undermined by an
undiscounted reward cycle.

## Submitted and executed actions

`update_level()` preserves both representations of an action:

| Representation | Used for |
|---|---|
| submitted | chosen Q coordinate, boundary penalty, next-hour previous-action information |
| executed | clipped inventory movement, market lookup, price, profit, welfare, next price state |

This distinction lets the model retain economically meaningful information
about an attempted violation without asking the market or battery to execute an
impossible movement.

## Counterfactual rules

The realized Q update is applied first. Counterfactual treatment then depends on
the submitting agent's boundary status.

### Violating submission

1. The chosen submitted Q cell receives the boundary penalty.
2. Same-direction, more-extreme alternatives that also violate receive the same
   deterministic penalty.
3. The violating agent receives no profit counterfactual for other actions.
4. Nonviolating agents still use the realized executed-action price for their
   own counterfactual updates.

### Feasible submission

1. Counterfactual alternatives known to violate the physical boundary receive
   the penalty immediately.
2. Remaining feasible alternatives use the complete monotone sign-aware bound.
3. A supply-increasing alternative is paired with compatible weakly lower price
   states; a supply-decreasing alternative is paired with compatible weakly
   higher price states.
4. Continuation bounds retain every compatible price state and every
   terminal-reachable next action.
5. Only Q values that violate the implied one-sided bound are updated.

At hour 24, the counterfactual continuation is also zero.

## Equivalent computational acceleration

The optimized kernel does not reduce the model. It precomputes deterministic
objects that otherwise repeat in every episode:

- inventory/action feasibility, violation direction, and next level;
- terminal-reachable action sets;
- compatible-price and next-action linear Q-index offsets.

The training hot loop then reads each small Q slice once and writes affected Q
cells directly. This avoids R copy-on-modify duplication of the complete Q
array. Continuation row maxima use the same base-R C implementation and
first-tie rule as `max.col(..., ties.method = "first")`; the semantics test
checks exact equality.

## Main functions

| Function | Responsibility |
|---|---|
| `build_market()` | Convert the long payoff table to dense arrays and ordered price-label sets |
| `make_q_tables()` | Allocate one Q table per agent |
| `update_level()` | Separate submitted and physically executed actions |
| `make_terminal_action_map()` | Precompute exact terminal reachability |
| `make_cf_transition_map()` | Precompute deterministic CF physical transitions and penalties |
| `make_cf_future_offset_map()` | Precompute compatible-price/action Q-index offsets |
| `continuation_value()` | Apply finite-day continuation semantics |
| `counterfactual_updates()` | Tested sparse reference for the CF update rule |
| `simulate_policy_fast()` | Evaluate the current greedy policy |
| `run_learning_fast()` | Run optimized learning, diagnostics, outputs, and resume |

## Formal design and stopping

`R/make_configs.R` generates 66 fixed-information-weight experiments across:

- no counterfactual versus monotone sign-aware counterfactual learning;
- empty, half, and full initial inventories;
- no-information lambda-zero baselines;
- previous-action and current-inventory heuristics at five positive weights.

Formal runs use a fixed 1,500,000-episode budget. `erreur` is a numerical-change
diagnostic, not by itself a proof of Nash equilibrium. Transition semantics
version 10 rejects older checkpoints because terminal continuation, executed
settlement, boundary inference, and counterfactual ordering affect learned Q
values.
