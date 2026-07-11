options(warn = 2)

root <- normalizePath(getwd(), mustWork = TRUE)
if (!file.exists(file.path(root, "R", "fast_qlearning_core_revised.R"))) {
  stop("Run tests/smoke_test.R from the repository root.")
}

source(file.path(root, "R", "generate_synthetic_inputs.R"))
source(file.path(root, "R", "fast_qlearning_core_revised.R"))

project_root <- root
source(file.path(root, "configs", "smoke_test.R"))
config$output_root <- tempfile("battery_qlearning_smoke_")
on.exit(unlink(config$output_root, recursive = TRUE, force = TRUE), add = TRUE)

result <- run_learning_fast(config)

stopifnot(is.list(result))
stopifnot(identical(as.integer(result$iter_completed), config$iterations))
stopifnot(abs(config$delta^24 - 0.98) < 1e-8)
stopifnot(file.exists(file.path(
  config$output_root,
  config$run_id,
  "checkpoints",
  "checkpoint_final.rds"
)))

cat("Smoke test passed.\n")
