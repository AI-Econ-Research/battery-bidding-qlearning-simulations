# Battery Bidding with Multi-Agent Q-Learning

This repository contains a base-R implementation of a finite-day multi-agent
Q-learning model for battery bidding. The formal design compares two public
information heuristics, fixed information weights, three initial inventory
states, and counterfactual updating on or off.

Only code, configurations, and visibly synthetic fixtures belong in this public
repository. Research inputs, simulation results, checkpoints, logs, and
manuscript outputs are intentionally excluded.

## Model at a glance

Each episode is one 24-hour day. Three storage agents choose charge, idle, or
discharge actions. A Q state contains hour, previous submitted own action,
previous price cluster, current inventory, information-weight index, and current
action.

Agents know that the hour-24 physical action must return inventory to its own
day-start level. That closing action earns its current market profit, while its
Bellman continuation is exactly zero. Thus `delta = 1` means no discounting
within a finite day; it does not create an undiscounted cross-day value cycle.

The implementation distinguishes:

- **submitted action**: identifies the learned or penalized Q cell and becomes
  the following hour's previous-action information;
- **executed action**: the boundary-clipped physical movement used for
  inventory, market price, profit, welfare, and the next price state.

If a submission violates an inventory boundary, its chosen Q cell is penalized
and same-direction, more-extreme violating alternatives inherit that penalty.
That agent receives no profit counterfactual for its remaining alternatives.
Other nonviolating agents still perform their regular counterfactual updates.
When the submitted action is feasible, counterfactual alternatives known to be
physically infeasible receive the known penalty immediately.

The full monotone counterfactual calculation is retained. Deterministic storage
transitions and compatible-price Q offsets are precomputed once, and the hot
loop writes only affected Q cells. No action, price state, or Q dimension is
removed for speed.

## Requirements

- R 4.4.3 for the pinned research environment
- Base R only; no additional R packages are required
- GNU Make for the unified development commands

Create the Conda environment when Conda is available:

```bash
conda env create --file environment.yml
conda activate battery-bidding-qlearning
```

## Quick start with synthetic data

Run from the repository root:

```bash
Rscript R/generate_synthetic_inputs.R
Rscript R/run_experiment.R configs/smoke_test.R
```

The synthetic generator creates the required payoff-table schema. Its values
are test fixtures, not research estimates. Generated inputs and outputs are
ignored by Git.

Run all repository checks before a pull request:

```bash
make ci
```

## Formal experiment grid

The generator creates 66 fixed-weight configurations:

```text
2 learning rules (no CF / monotone sign-aware CF)
x 3 initial inventories (empty / half / full)
x [1 lambda-zero baseline + 2 information modes x 5 positive lambdas]
= 66 configurations
```

Regenerate them and their five cloud task lists with:

```bash
Rscript R/make_configs.R
```

Run one formal configuration:

```bash
Rscript R/run_experiment.R \
  configs/generated/BASE_half_lam0_cf_seed001.R
```

Formal configurations use 1,500,000 episodes, `delta = 1`, fixed iteration
stopping, 10,000-episode monitoring intervals, and resumable checkpoints.
Checkpoints from older transition semantics are rejected.

After generating synthetic inputs, measure counterfactual kernel speed without
changing the formal model:

```bash
Rscript tests/benchmark_counterfactual_speed.R 10000
```

Short timing runs may not produce a converged greedy policy; the script measures
computation only and does not treat those outcomes as economic results.

## Repository layout

```text
R/                         learning kernel and entry points
configs/generated/         66 formal configurations
configs/groups/            complete list and five cloud task lists
configs/smoke_test.R       short synthetic verification run
input/README.md            public input schema and data boundary
scripts/                   validation and execution helpers
tests/model_semantics_test.R transition and counterfactual assertions
tests/smoke_test.R         end-to-end synthetic assertions
docs/MODEL_AND_CODE.md     model-to-code map
docs/RESEARCH_WORKFLOW.md  collaboration workflow
environment.yml            pinned R environment
Makefile                   unified setup and verification commands
```

## Collaboration and data boundary

Use the experiment issue template before changing a formal comparison, and use
a pull request for code or configuration changes. See
[`CONTRIBUTING.md`](CONTRIBUTING.md).

Never commit original or derived research data, row-level results, model
outputs, checkpoints, logs, credentials, private identifiers, or workstation
paths. The public synthetic generator verifies software behavior but cannot
reproduce private research estimates.

## License

MIT. See [`LICENSE`](LICENSE).
