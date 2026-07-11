# Research workflow

## 1. Record the question

Create an Experiment issue before changing a formal configuration. State the
economic comparison, baseline, treatment, information set, initial inventory,
lambda design, counterfactual mode, seed plan, and compute budget.

## 2. Work from an immutable code version

Use a branch and record its commit SHA in every private run manifest. Generate
the formal configuration files with `make configs`, then verify the repository
with `make ci`. A clean `configs-check` means generated configurations agree
with the checked-in generator.

## 3. Separate verification from research runs

The synthetic smoke test verifies code paths only. Formal research runs require
approved private input tables and should execute outside GitHub Actions. Do not
interpret synthetic profits or benchmark annotations as research findings.

## 4. Preserve provenance outside the public repository

For each formal run, retain the following in approved private storage:

- public repository commit SHA;
- exact configuration filename and any private overrides;
- input-data version identifier;
- seed or seed range;
- start and completion times;
- software and machine summary;
- output checksum and run status.

Do not commit the manifest if it contains private paths, hosts, identifiers, or
result locations.

## 5. Review before interpretation

Use a pull request for code and configuration changes. Use the Experiment issue
to record qualitative conclusions only after checking convergence diagnostics,
seed sensitivity, checkpoint compatibility, and consistency with the economic
mechanism. Link the issue and pull request to keep the reasoning auditable.
