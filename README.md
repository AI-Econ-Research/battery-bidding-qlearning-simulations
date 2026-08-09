# Battery Bidding with Multi-Agent Q-Learning

This repository contains a base-R implementation of a multi-agent Q-learning
model for repeated battery bidding. It supports fixed or learned information
weights, two public-information heuristics, four initial inventory states, and
optional counterfactual Q updates.

The public repository contains code and visibly synthetic fixtures only. The
research input tables, simulation outputs, checkpoints, logs, and manuscript
results are intentionally excluded.

## Model at a glance

Each episode is a 24-hour day. Three storage agents choose charge, idle, or
discharge actions. Their state includes hour, previous own action, previous
price cluster, current inventory, information-weight index, and current action.
Agents know that hour-24 physical inventory must equal the day's initial
inventory. Their available actions are restricted before the terminal hour so
the target remains reachable, and the closing hour's charging or discharging
profit is included in the daily return. The discount factor is currently set to
`delta = 1` for the requested undiscounted trial.

An infeasible submission is penalized and clipped at the inventory boundary.
Inventory follows the clipped physical movement, while the following state's
previous-action information continues to report the submitted action. After a
realized penalty, configured counterfactual updates still run for all agents.

The counterfactual implementation updates only the affected Q cells. This
preserves the model rule while avoiding repeated copies of the full Q arrays.

## Requirements

- R 4.4.3 for the pinned research environment
- Base R only; no additional packages are required
- GNU Make for the unified development commands

Create the pinned Conda environment when Conda is available:

```bash
conda env create --file environment.yml
conda activate battery-bidding-qlearning
```

## Quick start with synthetic data

Run these commands from the repository root:

```bash
Rscript R/generate_synthetic_inputs.R
Rscript R/run_experiment.R configs/smoke_test.R
```

The first command creates a deterministic synthetic payoff table with the same
schema required by the model. The second performs a short run that exercises
learned information weights and counterfactual updating. Generated files are
written under `input/` and `outputs/` and are ignored by Git.

The automated smoke test adds basic assertions:

```bash
make smoke
```

Run every required repository check before a pull request:

```bash
make ci
```

## Full experiment grid

Generate or refresh the 64 formal configuration files:

```bash
Rscript R/make_configs.R
```

Run one configuration:

```bash
Rscript R/run_experiment.R \
  configs/generated/LL_level_empty_lam0-15000_cf_seed001.R
```

Run every listed configuration sequentially:

```bash
bash scripts/run_all_formal_sequential.sh
```

The formal configurations use up to five million episodes and are designed for
long jobs. Replace the synthetic payoff table with an independently prepared
table only after reviewing the schema in [`input/README.md`](input/README.md).
Do not resume checkpoints created under a different transition or discount
specification.

With `delta = 1` and day-end continuation back to hour 1, training is an
undiscounted cyclic experiment rather than a contraction-mapping Q-learning
problem. The code therefore disables tolerance-based early stopping and runs to
the configured iteration limit. Numerical stabilization of `erreur` is not a
proof that finite Q values exist; use a discount below one or an average-reward
algorithm for a convergence-based formal specification.

## Repository layout

```text
R/                         learning kernel and entry points
configs/generated/         64 full experiment configurations
configs/smoke_test.R       short synthetic verification run
input/README.md            public input schema and data boundary
scripts/                   shell entry points
tests/model_semantics_test.R boundary and terminal-cycle assertions
tests/smoke_test.R         end-to-end synthetic assertions
docs/MODEL_AND_CODE.md     model-to-code map and experiment design
docs/RESEARCH_WORKFLOW.md  issue-to-run research workflow
docs/REVIEW_ACTION_PLAN_7_17.md  manuscript-review action routing
environment.yml            pinned cross-platform R environment
Makefile                   unified setup, validation, and test commands
```

## Collaboration

Use the Experiment issue template to define comparisons before changing formal
configurations. Submit code and configuration changes through a pull request and
follow [`CONTRIBUTING.md`](CONTRIBUTING.md). The public repository records code,
configuration, and qualitative reasoning; restricted inputs and generated
research outputs remain in approved private storage.

## Reproducibility boundary

The synthetic generator is for code verification, not for reproducing research
estimates. Research users must provide a payoff table for every combination of
hour and three-agent actions. Outputs can be large because Q tables and
checkpoints retain the complete model state.

## License

MIT. See [`LICENSE`](LICENSE).
