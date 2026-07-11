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

Inventory feasibility is checked after action selection. A submitted action
determines the current payoff-table lookup. If it crosses an inventory bound,
its Q cell receives the configured penalty and inventory is clipped. Inventory
therefore follows the **executed** physical movement, but the next state's
previous-action coordinate and the public previous-action signal both retain
the **submitted** action. A violation is treated as observed conduct, not
silently relabeled as idle or a smaller action.

The initial inventory is a known terminal target. At every hour, agents choose
only among actions whose clipped next inventory can still reach that target in
the remaining hours. At hour 24, only a physically feasible action that lands
exactly on initial inventory is admissible. Its price, profit, welfare, and Q
update are included normally. Only after this physical closure does the Bellman
continuation reset previous action, previous-action signal, and price to the
next day's initial coordinates. Learned information weights can then be selected
again.

## Discounting

Both realized and counterfactual updates use:

```text
Q <- (1 - alpha) * Q + alpha * (profit + delta * future_value)
```

The requested trial uses `delta = 1`, so current and continuation rewards are
not discounted. This is computationally executable, but the hour-24 link back
to hour 1 makes the process cyclic. The ordinary Bellman operator is then not a
contraction, and positive reward around a recurrent daily cycle generally rules
out a finite Q fixed point. For that reason, tolerance-based early stopping is
disabled automatically at `delta = 1`; `erreur` remains a numerical diagnostic
only. A formal undiscounted infinite-horizon version would require an
average-reward/differential-Q formulation, while any `delta < 1` restores the
standard discounted contraction argument.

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

Counterfactual inference runs after every realized update when its configured
mode is not `none`. A violating chosen action first receives its own penalty;
the routine then updates eligible alternative actions. One agent's violation
does not suppress another agent's counterfactual inference. This ordering keeps
the realized-action penalty intact because the counterfactual candidate set
excludes the chosen action.

## Main functions

| Function | Responsibility |
|---|---|
| `build_market()` | Convert the long payoff table to dense arrays and price clusters |
| `make_q_tables()` | Allocate one Q table per agent |
| `initial_state()` | Construct the repeated daily starting state |
| `update_level()` | Separate submitted and physically executed actions |
| `make_terminal_action_map()` | Precompute terminal-reachable actions by hour and inventory |
| `advance_observed_state()` | Apply the shared within-day and day-end transition |
| `continuation_value()` | Read the within-day or reset Bellman continuation |
| `choose_lambda_action_pair()` | Select information weight and first-hour action |
| `counterfactual_updates()` | Compute affected counterfactual cells |
| `standardized_erreur()` | Measure numerical Q-table change |
| `simulate_policy_fast()` | Evaluate the current greedy policy |
| `run_learning_fast()` | Run learning, diagnostics, output, resume, and stopping |

## Output and stopping

During the `delta = 1` trial, formal configurations use their fixed iteration
limit and do not apply the patience stopping rule. `erreur` is retained as a
descriptive numerical-change diagnostic; it is neither a valid contraction
residual nor proof of Nash equilibrium. Checkpoints store the full Q state and
random-number state for exact continuation under the same model specification.

Transition version 4 deliberately rejects older checkpoints because the known
terminal-cycle action set changes Bellman maxima and learned Q values. Affected
formal runs must start from fresh Q tables. Greedy hourly-policy tables retain
`action_*` for submissions and add `executed_action_*` for physical execution.
`level_*_after` is clipped post-action inventory, while `level_*_next_state` is
the state read by the next decision. At hour 24 both inventory columns equal the
configured initial level; the latter also reflects the reset of other state
coordinates.
