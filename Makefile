R_SCRIPT ?= Rscript

.PHONY: help environment synthetic parse configs configs-check model-test smoke ci

help:
	@printf '%s\n' \
	  'make environment   Create the pinned Conda environment' \
	  'make synthetic     Generate public synthetic inputs' \
	  'make parse         Parse every R source and configuration file' \
	  'make configs       Regenerate all 64 formal configurations' \
	  'make configs-check Verify generated configurations are current' \
	  'make model-test    Verify boundary and cyclic state semantics' \
	  'make smoke         Run the end-to-end synthetic smoke test' \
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
	git diff --exit-code -- configs/generated

model-test:
	$(R_SCRIPT) tests/model_semantics_test.R

smoke: synthetic
	$(R_SCRIPT) tests/smoke_test.R

ci: parse configs-check model-test smoke
