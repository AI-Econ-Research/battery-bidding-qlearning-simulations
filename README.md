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
After hour 24, the continuation state returns to the next day's initial state.
The hourly discount factor is `0.9991585747`, so the implied daily factor is
approximately `0.98`.

The counterfactual implementation updates only the affected Q cells. This
preserves the model rule while avoiding repeated copies of the full Q arrays.

## Requirements

- R 4.1 or newer
- Base R only; no additional packages are required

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
bash scripts/run_smoke_test.sh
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

## Repository layout

```text
R/                         learning kernel and entry points
configs/generated/         64 full experiment configurations
configs/smoke_test.R       short synthetic verification run
input/README.md            public input schema and data boundary
scripts/                   shell entry points
tests/smoke_test.R         executable assertions
docs/MODEL_AND_CODE.md     model-to-code map and experiment design
```

## Reproducibility boundary

The synthetic generator is for code verification, not for reproducing research
estimates. Research users must provide a payoff table for every combination of
hour and three-agent actions. Outputs can be large because Q tables and
checkpoints retain the complete model state.

## License

MIT. See [`LICENSE`](LICENSE).
