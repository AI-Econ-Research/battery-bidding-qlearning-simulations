R_SCRIPT ?= Rscript

.PHONY: help environment synthetic parse configs configs-check model-test smoke benchmark ci

help:
	@printf '%s\n' \
	  'make environment   Create the pinned Conda environment' \
	  'make synthetic     Generate public synthetic inputs' \
	  'make parse         Parse every R source and configuration file' \
	  'make configs       Regenerate all 66 formal configurations and task lists' \
	  'make configs-check Verify generated configurations are current' \
	  'make model-test    Verify finite-day, action, and CF semantics' \
	  'make smoke         Run the end-to-end synthetic smoke test' \
	  'make benchmark     Time 10,000 CF episodes for three initial states' \
	  'make ci            Run every required repository check'

environment:
	conda env create --file environment.yml

synthetic:
	$(R_SCRIPT) R/generate_synthetic_inputs.R

parse:
	$(R_SCRIPT) scripts/validate_repository.R

configs:
	$(R_SCRIPT) R/make_configs.R

configs-check: configs
	git diff --exit-code -- configs/generated configs/groups

model-test:
	$(R_SCRIPT) tests/model_semantics_test.R

smoke: synthetic
	$(R_SCRIPT) tests/smoke_test.R

benchmark: synthetic
	$(R_SCRIPT) tests/benchmark_counterfactual_speed.R 10000

ci: parse configs-check model-test smoke
