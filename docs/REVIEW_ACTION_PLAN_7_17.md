# Review Action Plan: 7.17 Comments

## Purpose

This document routes the manuscript review comments into writing, analysis,
diagnostic, and simulation tasks. It keeps presentation changes separate from
model-logic changes and defines the evidence required before a code change can
alter the learning rule.

The public repository contains source code, tests, synthetic fixtures, and
documentation only. Research inputs, simulation outputs, checkpoints, logs,
figures, and manuscript result files remain outside the repository.

## Decision rule

Use the lightest action that fully addresses each comment:

1. Revise manuscript text when the issue is terminology, literature
   positioning, contribution framing, interpretation, or structure.
2. Revise analysis or plotting code when the existing runs contain the needed
   evidence but the paper does not display it clearly.
3. Add evaluation-only diagnostics when a mechanism claim requires direct
   support from states, actions, inventories, or Q values.
4. Add targeted robustness runs when the claim depends on training-path or
   benchmark stability.
5. Modify the learning rule only when a test demonstrates that implemented
   behavior differs from the stated model.

## Workstream 1: comment-to-action matrix

Create a review matrix with one row per comment and these fields:

| Field | Required content |
|---|---|
| Comment ID | Stable identifier linked to the annotated draft |
| Manuscript location | Section, paragraph, table, figure, or appendix |
| Action type | Writing, re-analysis, diagnostic, robustness run, or model logic |
| Repository files | Exact source or test files affected, when applicable |
| Run requirement | None, existing-output rebuild, targeted run, or full grid |
| Acceptance check | Concrete evidence that resolves the comment |
| Status | Pending, implemented, verified, or blocked |

No comment is closed because a sentence or file changed. Close it only after
the acceptance check passes and all affected manuscript locations agree.

## Workstream 2: model-to-code audit

Treat the following as model-semantic invariants:

- hour 24 follows the declared terminal specification;
- the closing action's current profit is included;
- submitted and executed actions have distinct documented roles;
- market price, profit, welfare, and inventory use executed actions;
- the previous-action signal uses the submitted action;
- boundary penalties and counterfactual updates follow the declared
  information assumptions;
- chosen-action and counterfactual TD targets use the same discount and
  continuation convention.

Map each invariant to a focused test. A terminology change in the manuscript
does not trigger a model change when these tests pass.

PR #4 contains the candidate finite-day implementation and should be reviewed
as the semantic baseline before related work is merged. PR #3 remains a
historical comparison and is not the target for further implementation.

## Workstream 3: analysis and display code

Add reproducible scripts that compute or display:

- final-policy outcomes;
- tail-window means and standard deviations;
- final-minus-tail gaps;
- matched information-content comparisons;
- matched counterfactual-minus-realized-action-only comparisons;
- welfare changes in levels and normalized units;
- initial-inventory heterogeneity;
- throughput, effective price spread, and inventory-path mechanisms;
- unclipped views when negative or extreme values are economically relevant.

These scripts read run outputs and write generated artifacts to ignored output
directories. They do not alter action selection, Q updates, or checkpoints.

## Workstream 4: evaluation-only diagnostics

Add optional diagnostics for:

- state and action visitation;
- residence at lower and upper inventory boundaries;
- idle-hour frequency;
- selected Q-value gaps used in mechanism claims;
- terminal-inventory and physical-feasibility checks.

Diagnostics must be disabled by default or collected outside the training hot
loop when possible. Enabling them must not change random-number consumption,
selected actions, Q updates, or final policies under the same synthetic test.

## Workstream 5: targeted robustness

Prepare a small documented group of additional configurations covering:

- a matched no-signal reference;
- a low-reliance treatment;
- selected high-reliance treatments highlighted by the review;
- multiple seeds for training-path stability;
- a benchmark restricted to the learner's discrete action grid.

Keep the continuous-action benchmark as a separate economic reference. Label
continuous and discrete benchmarks explicitly and do not replace one with the
other.

## Execution order

1. Freeze the current baseline commit and verify the existing synthetic tests.
2. Build the comment-to-action matrix.
3. Complete manuscript-only revisions using verified existing evidence.
4. Add analysis and plotting scripts and rebuild tables and figures locally.
5. Add evaluation-only diagnostics and equivalence tests.
6. Run the targeted robustness group.
7. Integrate verified evidence into the manuscript.
8. Audit terminology, numbers, table and figure references, citations, and
   conclusion scope across the full paper and appendices.

## Pull request acceptance criteria

A code pull request addressing this plan must:

- identify the review comment IDs it addresses;
- state whether model logic changes;
- include focused semantic or numerical-equivalence tests;
- keep generated research outputs out of Git;
- pass `make ci`;
- pass the public-content audit;
- document any checkpoint incompatibility;
- leave unresolved comments open in the review matrix.
