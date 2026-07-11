# Contributing

## Working agreement

1. Open an issue for a bug, proposed experiment, or change in model logic.
2. Create a short branch from the current `main` branch.
3. Keep model changes separate from documentation or infrastructure changes.
4. Run `make ci` before opening a pull request.
5. Use a pull request so the exact code and configuration diff can be reviewed.

## Research-data boundary

Never commit original or derived research data, row-level results, simulation
outputs, checkpoints, logs, credentials, private identifiers, or workstation
paths. Public fixtures must be visibly synthetic and documented as such.

Results should be stored in the project's approved private storage. A GitHub
issue may record the run ID, commit SHA, configuration filename, seed plan, and
interpretation, but it must not attach restricted data or generated outputs.

## Experiment changes

An experiment pull request should identify:

- the economic question and baseline configuration;
- the single intended treatment or information change;
- seeds, iteration budget, and stopping rule;
- expected output checks;
- whether old checkpoints are incompatible.

Changes to transitions, discounting, state variables, action sets, payoff
construction, counterfactual rules, or stopping criteria must be called out as
model changes. Do not describe them as implementation-only optimizations.

## Code review

Reviewers should check model equivalence, random-number behavior, dimensions,
checkpoint compatibility, and test coverage before style. Numerical stability
diagnostics are not by themselves equilibrium proofs.
