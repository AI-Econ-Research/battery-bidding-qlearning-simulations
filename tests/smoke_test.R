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
stopifnot(identical(as.numeric(config$delta), 1))
stopifnot(identical(result$config$transition_semantics_version, TRANSITION_SEMANTICS_VERSION))
stopifnot(identical(result$last_sim$final_next_state, result$last_sim$day_start_state))
last_hour <- nrow(result$last_sim$hourly_policy)
stopifnot(all(result$last_sim$hourly_policy[last_hour, c(
  "level_A_after", "level_B_after", "level_R_after"
)] == 1))
stopifnot(all(result$last_sim$hourly_policy[last_hour, c(
  "level_A_next_state", "level_B_next_state", "level_R_next_state"
)] == 1))
stopifnot(all(result$last_sim$hourly_policy[last_hour, c(
  "violate_A", "violate_B", "violate_R"
)] == 0L))
stopifnot(file.exists(file.path(
  config$output_root,
  config$run_id,
  "checkpoints",
  "checkpoint_final.rds"
)))

cat("Smoke test passed.\n")
